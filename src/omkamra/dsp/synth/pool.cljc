(ns omkamra.dsp.synth.pool
  "Preallocated voices, deterministic allocation and stealing (P10).

  A pool is N independent kernel voices over one compiled artifact, plus the
  metadata needed to decide which voice plays which note. It owns no DSP code: it
  writes a voice's controls, runs the voice, and mixes the result, through the
  `Kernel` protocol below, so the same pool drives a JVM artifact, the reference
  interpreter, or a browser kernel object.

  **Determinism.** Allocation and stealing are fully determined by the sequence
  of events and the pool's declaration, never by iteration order or by timing:

  * a free voice is the **lowest-index** free voice;
  * when every voice is busy, the pool prefers a **releasing** voice over a
    sounding one — a note the player has already let go is the one expected to
    be lost — and then applies the declared `:stealing` key (oldest note-on,
    lowest note, or highest note) from `omkamra.dsp.synth`;
  * the **lowest voice index** breaks any remaining tie;
  * **stealing resets the voice**, so a stolen voice is indistinguishable from a
    fresh one and the output of a sequence does not depend on when the steal
    happened.

  **Total steady state.** `note-on!`, `note-off!`, `all-notes-off!`, `render!`,
  and the per-voice setters do not throw, allocate, lock, or log, and
  `pool-stats`/`voice-snapshot` read a destroyed pool rather than refusing.
  Steady-state misuse — a call on a destroyed pool, a voice index that does not
  exist, a block longer than the declared maximum — is a counted no-op
  (`:closed-calls`, `:invalid-indices`, `:clamped-blocks`), and `render!` returns
  nothing rather than overrunning a scratch buffer. A `:strict?` key on the
  runtime config restores the structured `:dsp/error` throw for a caller that
  wants misuse to be fatal (Locked Decision #6, `D139`). What stays throwing even
  by default is *setup and naming*: the constructors, an unmapped control or
  lane name, a lane written in the wrong scope, and a bad channel. Note and
  velocity *ranges* are the event vocabulary's producer-side check (see
  `omkamra.dsp.event`), so the pool trusts them rather than re-validating in the
  audio callback.

  **Voice lifetime.** A voice is free, active, or releasing, and P10a frees a
  voice only through `reset-pool!` or by stealing it. That is not a shortcut: a
  released voice is exactly the voice stealing prefers, so a pool of capacity C
  behaves correctly under any number of notes. *Tail-aware* release (P10c) is
  implemented on top of that: a voice that declares the builtin `:activity`
  special is freed as soon as its activity reaches zero, so its slot returns to
  the free list without waiting to be stolen; a voice that declares no activity
  signal keeps the P10a lifetime.

  **Allocation.** Every array is allocated by `voice-pool`, before audio starts.
  The control values of a note-on are resolved into one preallocated double array
  in ABI order, so no control write boxes a number and no plan map is walked in
  the audio path."
  (:require [omkamra.dsp.render-target :as render-target]
            [omkamra.dsp.synth :as synth]))

;; ---------------------------------------------------------------------------
;; The kernel seam
;; ---------------------------------------------------------------------------

(defprotocol Kernel
  "What a pool needs from a target. A `voice` is a target-specific handle, opaque
  here: this is the boundary `PLAN.md` describes as \"target-specific handles
  without leaking them into portable IR\"."
  (create-voice [kernel max-block-frames]
    "Allocate one voice handle, with its control storage and mixing scratch.")
  (instance-key [kernel voice]
    "Any value identifying the kernel *instance* a voice handle lives in.

    The whole contract is equality: two handles of one instance return equal keys,
    and handles of different instances return different ones. A plain kernel gives
    every voice its own instance; a *fused* kernel gives S voice handles one
    instance and one key, which is what lets a pool mix that instance once per
    block instead of once per slot (M6).

    Keys need not be dense or numeric, because a pool numbers the instances *it*
    created from them: two pools may share one kernel, so a kernel-wide counter
    would leave the second pool's keys outside any array it sized for itself.")
  (destroy-voice! [kernel voice]
    "Release a voice handle.")
  (reset-voice! [kernel voice]
    "Return a voice to its initial state (a fresh envelope, zeroed history).")
  (write-voice-controls! [kernel voice values]
    "Publish `values`, a double array in ABI order, as the voice's controls.")
  (write-voice-lane! [kernel voice lane values]
    "Publish `values` — one real per frame of the next block — as `lane` of
    `voice`'s own lane region (D28).

    Every voice has its own region, so a `:shared` parameter's lane is written
    once per voice by `pool/set-shared-lane!`, a `:per-voice` one for a single voice by
    `pool/set-voice-lane!`, and a per-channel one for one channel's voices by
    `pool/set-channel-lane!`. `lane` may be spelled as a symbol, a keyword, or a
    string; a name the process does not declare is an error.

    `values` are what the *kernel* reads, not the source units a scalar is
    published in: a scalar `:bend` is a normalized wheel the pool scales by
    `:bend-range`, while a lane is passed through, so a bend lane is in cents
    (D69). The pool never interprets a curve.")
  (write-shared! [kernel control values]
    "Publish `values` — one real per frame of the next block — as shared
    `control`, the pool-wide region every voice reads (M5).

    This is not a voice's storage: the region belongs to the *kernel*, so one
    call serves the whole pool, and a value a broadcasting host writes once is
    read by every instance. `control` may be spelled as a symbol, a keyword, or
    a string; a name the process does not declare is an error.")
  (clear-output! [kernel output frames]
    "Zero `frames` samples of the output block.")
  (mix-voice! [kernel voice output frames sample-rate]
    "Run the voice for `frames` samples and add it into the output block.

    Returns true when the kernel contained a non-finite voice (the `:reset`
    policy), so the pool can count it. The `:off` and `:sanitize` policies
    return false.")
  (read-specials! [kernel voice target]
    "Write this voice's builtin special-slot values into `target`, a preallocated
    double array, one entry per declared special in ascending-bit order (D39).
    No-op when the definition declares none. Writing into a preallocated array
    keeps the audio path from allocating."))

;; ---------------------------------------------------------------------------
;; Preallocated mutable state
;; ---------------------------------------------------------------------------

(def ^:private voice-free 0)

(def ^:private activity-bit
  "The fixed bit of the builtin `:activity` special in the ABI special mask
  (D39). Specials occupy the low state slots in ascending-bit order, so this
  bit's readback position is the number of lower set bits."
  0)
(def ^:private voice-active 1)
(def ^:private voice-releasing 2)

;; Voice-mode codes, mirroring `omkamra.dsp.synth/mode-codes`. The pool reads the
;; keyword once, at construction, and the audio path compares numbers.
(def ^:private mode-poly 0)
(def ^:private mode-mono 1)

;; Storage kinds, mirroring `omkamra.dsp.synth/storage-kinds`. The pool reads a
;; plan once, at construction, and the audio path compares numbers.
(def ^:private storage-runtime 0)
(def ^:private storage-per-voice 1)
(def ^:private storage-shared 2)

;; Runtime storage codes, mirroring `omkamra.dsp.synth/runtime-parameters`.
(def ^:private runtime-gate 0)
(def ^:private runtime-note 1)
(def ^:private runtime-velocity 2)
(def ^:private runtime-frequency 3)
(def ^:private runtime-bend 4)
(def ^:private runtime-detune 5)
(def ^:private runtime-pan 6)

(def ^:private stat-note-ons 0)
(def ^:private stat-note-offs 1)
(def ^:private stat-released 2)
(def ^:private stat-steals 3)
(def ^:private stat-high-water 4)
(def ^:private stat-frames 5)
(def ^:private stat-activations 6)
(def ^:private stat-containment 7)
;; Steady-state misuse counters (Locked Decision #6): a destroyed pool, a voice
;; index that does not exist, and a block clamped to the declared maximum. They
;; are the observable half of the non-throwing contract.
(def ^:private stat-closed-calls 8)
(def ^:private stat-invalid-indices 9)
(def ^:private stat-clamped-blocks 10)
(def ^:private stat-count 11)

;; The global source bank is indexed by MIDI channel.
(def ^:private channel-count 16)

(defn make-longs
  "A fresh integer-valued array of `length`, portable across hosts.

  The one place the target's array representation is chosen, so a host that keeps
  its own per-voice state (a modulation layer, say) does not repeat the branch:
  a JVM `long-array`, a ClojureScript `Float64Array`."
  [length]
  #?(:clj (long-array length)
     :cljs (js/Float64Array. length)))

(defn make-doubles
  "A fresh float-valued array of `length`, portable across hosts.

  A JVM `double-array`, a ClojureScript `Float64Array`; see `make-longs`."
  [length]
  #?(:clj (double-array length)
     :cljs (js/Float64Array. length)))

(defn- make-handles
  [length]
  #?(:clj (object-array length)
     :cljs (object-array length)))

(defn- value-count
  "How many values a host-supplied real sequence holds.

  A host hands over a primitive real array — a typed array on the browser — but a
  test or a slow host may hand over an ordinary sequence, so the pool accepts
  both where it copies one (the channel-curve banks)."
  [values]
  #?(:clj (count values)
     :cljs (if (some? (.-length values))
             (.-length values)
             (clojure.core/count values))))

(defn- value-at
  "One value of a host-supplied real sequence, however it is stored."
  [values index]
  #?(:clj (nth values index)
     :cljs (if (some? (.-length values))
             (aget values index)
             (nth values index))))

(defn- copy-values!
  "Copy `values` into `target`, up to whichever is shorter.

  The tail of a slice is left as it was, which is what a later, shorter block
  wants: it reads only its own frames."
  [^doubles target values]
  (let [length (min (long (value-count values)) (long (alength target)))]
    (dotimes [index length]
      (aset target index (double (value-at values index))))
    target))

;; A hinted array read and write are direct: with the array's type known and a
;; primitive index, `aget`/`aset` compile to the primitive overload, which is
;; what keeps a counter off the reflective path (see `omkamra.dsp.event`).
(defn- stat-bump!
  [^longs stats position]
  (let [position (long position)
        value (inc (aget stats position))]
    (aset stats position value)
    value))

(defn- stat-add!
  [^longs stats position amount]
  (let [position (long position)
        value (+ (aget stats position) (long amount))]
    (aset stats position value)
    value))

(defn- stat-value
  [^longs stats position]
  (aget stats (long position)))

;; ---------------------------------------------------------------------------
;; The pool
;; ---------------------------------------------------------------------------

(deftype VoicePool
         [config kernel capacity max-block-frames handles states notes channels ages
          velocities frequencies kinds indices values stats mode
          stack? retrigger?
          per-voice-params pv-count shared-params parameter-slots lane-scopes
          channel-lane-names channel-lane-banks
          shared-controls slot-owner instance-mixed
          held-notes held-channels held-depth
          detunes bends pans bend-range special-mask activity-position special-values live? strict?])

(defn- lane-scope
  "The delivery scope of one lane: `:shared` (one curve every voice reads) or
  `:per-voice` (a curve per voice).

  A lane belongs to a *control* (D46), and the control's storage decides whose
  values those are: a `:shared` parameter's lane is shared, a `:per-voice` one is
  per voice, and a runtime control resolved from a *per-channel* source
  (`:bend`) is per channel — one curve each, so a voice reads the curve for the
  channel it is on, exactly as it reads that channel's bend.

  A lane-only (`:lane`) control leaves the ABI's scalar list, so it has no plan
  entry at all; its scope comes from its own parameter declaration, and an
  undeclared one is per voice — the same inference an unbound ABI control gets.
  A lane-only parameter has no scalar cell, so declaring one does not allocate
  storage, it only says whose curve a host is writing."
  [config lane]
  (let [name (:name lane)
        entry (some (fn [entry] (when (= (:control entry) name) entry))
                    (:control-plan config))]
    (cond
      (nil? entry)
      (if (= :shared (:scope (get (:parameters config) (keyword name))))
        :shared
        :per-voice)

      (= :runtime (:kind (:storage entry)))
      (if (= :bend (:parameter entry)) :channel :per-voice)

      (= :shared (:kind (:storage entry))) :shared
      :else :per-voice)))

(defn voice-pool
  "Build a pool of `capacity` voices for a runtime configuration and a kernel.

  `config` is `omkamra.dsp.synth/runtime-config` output; `kernel` is a `Kernel`
  implementation, typically from `omkamra.dsp.hosts.jvm` (`compile-synth`).
  Every voice handle, array, and scratch buffer is allocated here, so no later
  operation allocates."
  [config kernel]
  (when-not (map? config)
    (synth/fail "a synth runtime configuration must be a map" {:value config}))
  (let [capacity (long (:capacity config))
        max-block-frames (long (:max-block-frames config))
        mode (get synth/mode-codes (:mode config))
        _ (when-not mode
            (synth/fail "a synth runtime configuration has no encodable voice mode"
                        {:mode (:mode config)
                         :supported (vec (sort (keys synth/mode-codes)))}))
        ;; `:held-notes` 0 disables the fallback stack (N17); a positive value is
        ;; its capacity. `:retrigger?` only matters when the stack exists.
        held-capacity (long (or (:held-notes config) 0))
        stack? (pos? held-capacity)
        retrigger? (not (false? (:retrigger? config)))
        bend-range (double (or (:bend-range config) synth/default-bend-range))
        plan (vec (:control-plan config))
        ;; Every voice has its own lane region, so a lane's *scope* decides how a
        ;; host writes it: a `:shared` one is one curve every voice reads, a
        ;; `:per-voice` one is a curve per voice. Both are delivery, so the pool
        ;; resolves the scope here rather than refusing either (M4c).
        lane-scopes (into {}
                          (map (fn [lane] [(:name lane) (lane-scope config lane)]))
                          (:lanes config))
        ;; A lane on a *per-channel* source (`:bend`) is a curve per channel, not
        ;; per voice — the source it sits beside is one value per channel, and a
        ;; voice reads its own channel's. So the pool keeps one curve bank per
        ;; such lane (`channel-lane-count` channels of `lane-stride` frames) and
        ;; delivers the channel's curve into each voice that is on it: when a host
        ;; writes one, and again whenever a voice starts, because a voice's
        ;; channel can change and the curve it must read is the one for the
        ;; channel it is on now.
        channel-lanes (vec (filter (fn [lane]
                                     (= :channel (get lane-scopes (:name lane))))
                                   (:lanes config)))
        channel-lane-names (make-handles (count channel-lanes))
        channel-lane-banks (make-handles (* (count channel-lanes) channel-count))
        lane-stride (long (or (:lane-stride config) max-block-frames))
        ;; A `:shared` control reads the pool-wide region the kernel owns, so the
        ;; pool remembers which *parameter* fills which control, and keeps one
        ;; buffer for writing a broadcast value into the whole slice (M5).
        shared-plan (vec (:shared-plan config))
        shared-controls (into {}
                              (map (fn [entry]
                                     [(:parameter entry) (:control entry)]))
                              shared-plan)
        slot-owner (make-longs capacity)
        controls (count plan)
        parameters (or (:parameters config) {})
        pv-names (vec (or (:per-voice-parameters config) []))
        sh-names (vec (or (:shared-parameters config) []))
        pv-count (long (count pv-names))
        sh-count (long (count sh-names))
        states (make-longs capacity)
        values (make-doubles controls)
        kinds (make-longs controls)
        indices (make-longs controls)
        per-voice-params (make-doubles (* capacity (max 1 pv-count)))
        shared-params (make-doubles (max 1 sh-count))
        parameter-slots (into {}
                              (concat
                               (map-indexed (fn [index name]
                                              [name {:scope :per-voice :index (long index)}])
                                            pv-names)
                               (map-indexed (fn [index name]
                                              [name {:scope :shared :index (long index)}])
                                            sh-names)))
        handles (make-handles capacity)
        special-mask (long (or (:special-mask config) 0))
        ;; `:activity` is bit 0, the lowest special, so when it is declared it is
        ;; always the first readback slot; higher specials, if any, follow.
        activity-position (long (if (bit-test special-mask activity-bit) 0 -1))
        special-values (make-doubles (max 1 (long (or (:special-count config) 0))))]
    ;; One voice handle per index, created here so that no note-on ever allocates
    ;; a kernel instance, a control array, or a mixing buffer.
    (dotimes [index capacity]
      (aset ^objects handles index (create-voice kernel max-block-frames)))
    ;; A kernel says which of *its* voices share an instance; the pool turns that
    ;; into a dense owner per slot, so a mark can be one small array of its own —
    ;; independent of how many voices the kernel has ever made, and correct when
    ;; two pools share one kernel (M6).
    (let [key-of (clojure.core/fn [index]
                   (instance-key kernel (aget ^objects handles (long index))))]
      (dotimes [index capacity]
        (let [key (key-of index)
              twin (first (keep (clojure.core/fn [earlier]
                                  (when (= key (key-of earlier)) earlier))
                                (range index)))]
          (aset ^longs slot-owner index (long (or twin index))))))
    (doseq [[index entry] (map-indexed vector plan)]
      (let [storage (:storage entry)
            kind (get synth/storage-kinds (:kind storage))]
        (when-not kind
          (synth/fail "a synth control plan entry has no encodable storage"
                      {:entry entry :supported (vec (sort (keys synth/storage-kinds)))}))
        (aset ^longs kinds (long index) (long kind))
        (aset ^longs indices (long index) (long (or (:index storage) 0)))))
    ;; Every parameter starts at its declared default. A per-voice parameter is
    ;; replicated to every voice slot and persists across notes; a shared one is
    ;; a single cell every voice reads.
    (dotimes [position pv-count]
      (let [default (double (:default (get parameters (nth pv-names position)) 0.0))]
        (dotimes [voice capacity]
          (aset ^doubles per-voice-params (+ (* voice pv-count) position) default))))
    (dotimes [position sh-count]
      (aset ^doubles shared-params position
            (double (:default (get parameters (nth sh-names position)) 0.0))))
    ;; A voice never writes a shared control: the pool writes the kernel's region
    ;; once, so the declared defaults have to be there before the first block.
    (doseq [[parameter control] shared-controls]
      (write-shared! kernel control
                     (double (:default (get parameters parameter) 0.0))))
    ;; The channel banks are allocated once, here, like every other array the
    ;; pool owns: a curve is copied in, never allocated on the audio path.
    (dotimes [index (count channel-lanes)]
      (aset ^objects channel-lane-names index (:name (nth channel-lanes index)))
      (dotimes [channel channel-count]
        (aset ^objects channel-lane-banks (+ (* index channel-count) channel)
              (make-doubles lane-stride))))
    (VoicePool. config kernel capacity max-block-frames
                handles
                states (make-longs capacity) (make-longs capacity) (make-longs capacity)
                (make-doubles capacity) (make-doubles capacity)
                kinds indices values (make-longs stat-count)
                (long mode)
                stack? retrigger?
                per-voice-params pv-count shared-params parameter-slots lane-scopes
                channel-lane-names channel-lane-banks
                shared-controls slot-owner
                ;; One "already mixed this block" mark per *owner slot*.
                (make-longs capacity)
                (make-longs held-capacity) (make-longs held-capacity) (make-longs 1)
                (make-doubles capacity) (make-doubles channel-count) (make-doubles capacity)
                bend-range
                special-mask activity-position special-values
                #?(:clj (atom true) :cljs (atom true))
                ;; `:strict?` is a host policy on the runtime config, not a DSP
                ;; definition property: the default is the non-throwing contract.
                (boolean (:strict? config)))))

(defn pool-capacity [^VoicePool pool] (.-capacity pool))
(defn pool-config [^VoicePool pool] (.-config pool))
(defn pool-max-block-frames [^VoicePool pool] (.-max-block-frames pool))

(defn control-count
  "How many controls the pool's plan addresses — the ABI control count.

  A host that computes control values itself (a modulation layer, say) allocates
  one `double` array of this length and reuses it for every voice and block."
  [^VoicePool pool]
  (alength ^doubles (.-values pool)))

(defn- ensure-live!
  "True when `pool` is usable.

  A destroyed pool is a programming error, but it can also be a late call in a
  teardown race, so the default contract is a counted no-op (`:closed-calls`);
  `:strict?` restores the throw. Note/velocity ranges and control names are still
  validated elsewhere, and the constructors still throw."
  [^VoicePool pool]
  (if (deref (.-live? pool))
    true
    (do (stat-add! (.-stats pool) stat-closed-calls 1)
        (when (.-strict? pool)
          (synth/fail "this voice pool has been destroyed" {}))
        false)))

(defn- ensure-index!
  "True when `index` names a voice in `pool`.

  A bad index is a counted no-op (`:invalid-indices`), or a throw under
  `:strict?`."
  [^VoicePool pool index]
  (if (and (>= (long index) 0) (< (long index) (.-capacity pool)))
    true
    (do (stat-add! (.-stats pool) stat-invalid-indices 1)
        (when (.-strict? pool)
          (synth/fail "a voice pool has no voice at that index"
                      {:index index :capacity (.-capacity pool)}))
        false)))

(defn- clamp-frames!
  "`frames`, clamped to `[0, max-block-frames]`.

  A block longer than the declared maximum would overrun the pool's scratch, so
  the default contract clamps and counts (`:clamped-blocks`); `:strict?` restores
  the throw. A negative count clamps to `0`."
  [^VoicePool pool frames]
  (let [frames (long frames)
        maximum (.-max-block-frames pool)]
    (cond
      (neg? frames)
      (do (stat-add! (.-stats pool) stat-clamped-blocks 1)
          (when (.-strict? pool)
            (synth/fail "a voice pool cannot render a negative number of frames"
                        {:frames frames}))
          0)

      (> frames maximum)
      (do (stat-add! (.-stats pool) stat-clamped-blocks 1)
          (when (.-strict? pool)
            (synth/fail
             "a voice pool was asked for a block larger than its declared maximum"
             {:frames frames :max-block-frames maximum}))
          maximum)

      :else frames)))

;; ---------------------------------------------------------------------------
;; Allocation
;; ---------------------------------------------------------------------------

(defn- free-index
  "The lowest-index free voice, or -1."
  [^VoicePool pool]
  (let [capacity (.-capacity pool)
        ^longs states (.-states pool)]
    (loop [index 0]
      (cond
        (>= index capacity) -1
        (zero? (aget states index)) index
        :else (recur (inc index))))))

(defn- steal-key
  "The comparison key for the declared policy. Every policy prefers a *smaller*
  key, so `:highest-note` negates its note rather than reversing the comparison.

  The `^long` return hint is load-bearing: without it the loop in `steal-index`
  takes a boxed number for its `best-key`, which the compiler reports as an
  auto-boxed loop argument."
  ^long [^VoicePool pool index]
  (let [^longs notes (.-notes pool)
        ^longs ages (.-ages pool)]
    (case (:stealing (.-config pool))
      :oldest (aget ages index)
      :lowest-note (aget notes index)
      :highest-note (- (aget notes index)))))

(defn- steal-index
  "The voice the declared policy gives up, or -1 for an empty pool.

  Releasing voices are considered before sounding ones — that is the first and
  strongest part of the rule — and a smaller key wins within a class. The
  comparison is strict, so the lowest index breaks a tie."
  [^VoicePool pool]
  (let [capacity (.-capacity pool)
        ^longs states (.-states pool)]
    (loop [index 0 best -1 best-class 2 best-key 0]
      (if (>= index capacity)
        best
        (let [class (if (= voice-releasing (aget states index)) 0 1)
              key (steal-key pool index)]
          (if (or (neg? best)
                  (< class best-class)
                  (and (= class best-class) (< key best-key)))
            (recur (inc index) index class key)
            (recur (inc index) best best-class best-key)))))))

(defn- alloc-index
  "The voice the next note-on takes: a free voice, else the stolen one."
  [^VoicePool pool]
  (let [free (free-index pool)]
    (if (neg? free)
      (steal-index pool)
      free)))

;; ---------------------------------------------------------------------------
;; Writing controls
;; ---------------------------------------------------------------------------

(defn- resolve-controls!
  "Fill `values` with the plan's value for voice `index`, with `gate` as the gate.

  The one place a plan becomes numbers. `write-controls!` publishes the result to
  the kernel; `read-controls!` hands it back to a host."
  [^VoicePool pool index ^double gate ^doubles values]
  (let [^longs kinds (.-kinds pool)
        ^longs indices (.-indices pool)
        ^longs notes (.-notes pool)
        ^longs channels (.-channels pool)
        ^doubles velocities (.-velocities pool)
        ^doubles frequencies (.-frequencies pool)
        ^doubles detunes (.-detunes pool)
        ^doubles bends (.-bends pool)
        ^doubles pans (.-pans pool)
        ^doubles per-voice-params (.-per-voice-params pool)
        ^doubles shared-params (.-shared-params pool)
        base (long (* index (long (.-pv-count pool))))
        bend-range (.-bend-range pool)
        controls (alength values)]
    (loop [position 0]
      (when (< position controls)
        (let [kind (aget kinds position)
              slot (aget indices position)
              ;; The `double` is load-bearing, not decoration: it is what makes
              ;; the compiler infer a primitive here. Without it `aset` is a
              ;; *reflective* `RT.aset` call -- about 24 KB each, once per
              ;; control, per note -- and the compiler says so when reflection
              ;; warnings are on.
              value (double
                     (cond
                       (== kind storage-runtime)
                       (cond
                         (== slot runtime-gate) gate
                         (== slot runtime-note) (double (aget notes index))
                         (== slot runtime-velocity) (aget velocities index)
                         (== slot runtime-frequency) (aget frequencies index)
                         (== slot runtime-bend) (* bend-range (aget bends (aget channels index)))
                         (== slot runtime-detune) (aget detunes index)
                         (== slot runtime-pan) (aget pans index)
                         :else 0.0)
                       (== kind storage-per-voice) (aget per-voice-params (+ base (long slot)))
                       (== kind storage-shared) (aget shared-params (long slot))
                       :else 0.0))]
          (aset values position value)
          (recur (inc position)))))
    values))

(defn- write-controls!
  "Resolve the plan for voice `index` into the pool's scratch and publish it.

  `gate` is the one control whose value changes over a voice's life: every other
  source is fixed by the note-on, so a note-off rewrites the same values with the
  gate down rather than remembering them."
  [^VoicePool pool index ^double gate]
  (write-voice-controls! (.-kernel pool) (aget ^objects (.-handles pool) index)
                         (resolve-controls! pool index gate (.-values pool))))

;; ---------------------------------------------------------------------------
;; Channel-scoped lanes
;; ---------------------------------------------------------------------------

(defn- channel-lane-index
  "The bank index of a channel-scoped `lane`, or -1.

  Resolved by a short scan at the host's write, never on the audio path: the pool
  keeps at most a few channel lanes (`:bend` is the only per-channel runtime
  source the plan can produce)."
  [^VoicePool pool lane]
  (let [key (if (string? lane) lane (clojure.core/name lane))
        ^objects names (.-channel-lane-names pool)]
    (loop [index 0]
      (if (>= index (alength names))
        -1
        (if (= key (aget names index)) index (recur (inc index)))))))

(defn- channel-lane-bank
  "The pool's own copy of `channel`'s curve for the channel lane at `index`."
  [^VoicePool pool index channel]
  (aget ^objects (.-channel-lane-banks pool)
        (+ (* (long index) channel-count) (long channel))))

(defn- deliver-channel-lanes!
  "Write every channel-scoped lane's curve for `channel` into `voice`.

  A voice reads the curves of the channel it is on, so this runs when a host
  writes one and when a voice starts: a voice may have last sounded on another
  channel, and its region still holds that channel's curve."
  [^VoicePool pool voice channel]
  (let [^objects names (.-channel-lane-names pool)
        lanes (alength names)
        channel (long channel)]
    (dotimes [index lanes]
      (write-voice-lane! (.-kernel pool) voice (aget names index)
                         (channel-lane-bank pool index channel)))
    nil))

;; ---------------------------------------------------------------------------
;; Host control delivery
;; ---------------------------------------------------------------------------

(defn set-voice-controls!
  "Publish `values`, a `double` array in ABI order, as voice `index`'s controls.

  This is the pool's *delivery* channel for a host that computes control values
  itself, such as a modulation layer: it replaces the plan's own value and says
  nothing about how the new one was computed, so a host can compose with the
  plan, override it, or ignore it. It is deliberately the only such affordance,
  and the pool keeps no opinion about routing (see `DECISIONS.md` D34).

  `values` must have `control-count` entries. The pool copies what it needs, so
  the caller allocates once and reuses the array. A voice index the pool does not
  have is counted (`:invalid-indices`) and is a no-op, as is a call on a
  destroyed pool (`:closed-calls`); `:strict?` makes either throw (Locked
  Decision #6). Nothing else here allocates."
  [^VoicePool pool index values]
  (when (ensure-live! pool)
    (let [index (long index)]
      (when (ensure-index! pool index)
        (write-voice-controls! (.-kernel pool)
                               (aget ^objects (.-handles pool) index)
                               values))))
  nil)

(defn read-controls!
  "Fill `target` with the control values the plan resolves for voice `index` now.

  The gate is read from the voice's state — open while it is active, closed while
  it is releasing or free — so this is the read half of a read/modify/write:
  `read-controls!`, change what you mean to, `set-voice-controls!`. `target` must
  have `control-count` entries; nothing is allocated here."
  [^VoicePool pool index target]
  (when (ensure-live! pool)
    (let [index (long index)]
      (when (ensure-index! pool index)
        (let [^longs states (.-states pool)
              gate (if (= voice-active (aget states index)) 1.0 0.0)]
          (resolve-controls! pool index gate target)))))
  nil)

(defn set-pitch-bend!
  "Set channel `channel`'s pitch bend to `value` in -1..1.

  This is the pool's global source bank for bend: a `:bend` control resolves to
  the player's bend scaled by the description's `:bend-range`, so the kernel
  receives cents rather than a normalized value. It applies to every voice on the
  channel the next time that voice's controls are resolved; a bad channel is a
  programming error."
  [^VoicePool pool channel value]
  (when (ensure-live! pool)
    (let [channel (long channel)]
      (when-not (and (>= channel 0) (< channel channel-count))
        (synth/fail "a voice pool has no such channel"
                    {:channel channel :channels channel-count}))
      (aset ^doubles (.-bends pool) channel (double value))))
  nil)

(defn set-detune!
  "Set voice `index`'s detune to `value` cents.

  A `:detune` control resolves to this per-voice offset, so it is the per-voice
  fine-tune counterpart of the per-channel `:bend`. A fresh voice starts in tune
  (`sound-voice!`), so a host sets this after `note-on!` returns the index; a
  steal resets it."
  [^VoicePool pool index value]
  (when (ensure-live! pool)
    (let [index (long index)]
      (when (ensure-index! pool index)
        (aset ^doubles (.-detunes pool) index (double value))
        (let [state (aget ^longs (.-states pool) index)]
          (when-not (zero? state)
            (write-controls! pool index
                             (if (== state voice-active) 1.0 0.0)))))))
  nil)

(defn set-pan!
  "Set voice `index`'s pan to `value` in -1..1 (left..right; 0 is centre).

  A `:pan` control resolves to this per-voice value, so a stereo voice can map it
  to its two channels. A voice that does not bind a `:pan` control is untouched
  and pans inside its own DSP. A fresh voice starts centred (`sound-voice!`), so
  a host sets this after `note-on!` returns the index; a steal resets it.

  Unlike `set-detune!`, this re-resolves the voice's controls when it is
  sounding, so the new pan reaches the kernel on the next render without a
  separate re-write."
  [^VoicePool pool index value]
  (when (ensure-live! pool)
    (let [index (long index)]
      (when (ensure-index! pool index)
        (aset ^doubles (.-pans pool) index (double value))
        (let [state (aget ^longs (.-states pool) index)]
          (when-not (zero? state)
            (write-controls! pool index
                             (if (== state voice-active) 1.0 0.0)))))))
  nil)

;; ---------------------------------------------------------------------------
;; Host parameter delivery
;; ---------------------------------------------------------------------------

(defn- parameter-name
  [x]
  (cond
    (keyword? x) x
    (symbol? x) (if-let [ns (namespace x)]
                  (keyword ns (name x))
                  (keyword (name x)))
    (string? x) (keyword x)
    :else x))

(defn- parameter-slot!
  [^VoicePool pool name]
  (let [name (parameter-name name)
        slot (get (.-parameter-slots pool) name)]
    (or slot
        (synth/fail "this voice pool has no such parameter"
                    {:parameter name
                     :parameters (vec (sort (keys (.-parameter-slots pool))))}))))

(defn parameter-slot
  "The storage slot for parameter `name`: `{:scope :per-voice|:shared :index n}`,
  or nil. A host that runs a post-mix bus reads a shared parameter's slot to wire
  its own control."
  [^VoicePool pool name]
  (get (.-parameter-slots pool) (parameter-name name)))

(defn shared-parameter-values
  "The pool's shared parameter array, one cell per `:shared` parameter, indexed
  by `:index` in `parameter-slot`. A host that runs a bus reads it."
  [^VoicePool pool]
  (.-shared-params pool))

(defn per-voice-parameter-values
  "The pool's per-voice parameter array: `per-voice-parameter-count` cells per
  voice, indexed by `:index` in `parameter-slot`. A host that walks many
  parameters reads it directly rather than through `voice-parameter-value`."
  [^VoicePool pool]
  (.-per-voice-params pool))

(defn per-voice-parameter-count
  "The number of cells one voice's parameter block holds."
  ^long [^VoicePool pool]
  (.-pv-count pool))

(defn runtime-code
  "The storage code of runtime source `name`, or nil when `name` is not one.

  A host that evaluates modulation sources resolves each name once here, rather
  than per control step (N11)."
  [name]
  (get synth/runtime-parameters
       (if (keyword? name) name (keyword (clojure.core/name name)))))

(defn runtime-reader
  "How a host reads runtime source `code` for one voice **without a call**.

  A function cannot return a primitive when one of its arguments is a reference,
  so routing one read per voice per step through `runtime-value` would box a
  `double` every time (N11) — which the allocation budget measures. A host that
  walks a source for every voice therefore reads the pool's own array, and this
  says which array and in what shape:

  * `{:kind :double :array a}` — `a[voice]`, as a `double`;
  * `{:kind :long :array a}` — `a[voice]`, as a `double`;
  * `{:kind :gate :array states}` — 1 while the voice is active, else 0;
  * `{:kind :bend :array bends :channels cs :range cents}` —
    `cents x bends[cs[voice]]`.

  Returns nil for a code that is not a runtime source."
  [^VoicePool pool code]
  (let [slot (long code)]
    (cond
      (== slot runtime-gate) {:kind :gate :array (.-states pool)
                              :active voice-active}
      (== slot runtime-note) {:kind :long :array (.-notes pool)}
      (== slot runtime-velocity) {:kind :double :array (.-velocities pool)}
      (== slot runtime-frequency) {:kind :double :array (.-frequencies pool)}
      (== slot runtime-bend) {:kind :bend :array (.-bends pool)
                              :channels (.-channels pool)
                              :range (.-bend-range pool)}
      (== slot runtime-detune) {:kind :double :array (.-detunes pool)}
      (== slot runtime-pan) {:kind :double :array (.-pans pool)}
      :else nil)))

(defn runtime-value
  "The current value of runtime source `code` for voice `index`, as a double.

  This reads the pool's own arrays rather than the voice's resolved controls, so
  a host can evaluate a source the voice never declares (N11). The values are the
  same ones a `:runtime` control resolves to: `:gate` is 1 while the voice is
  active and 0 otherwise, `:bend` is the voice's channel bend scaled by the
  declared range, and the rest are the per-voice cells a note-on wrote."
  ^double [^VoicePool pool ^long index ^long code]
  (let [slot code]
    (cond
      (== slot runtime-gate)
      (if (= voice-active (aget ^longs (.-states pool) index)) 1.0 0.0)
      (== slot runtime-note) (double (aget ^longs (.-notes pool) index))
      (== slot runtime-velocity) (aget ^doubles (.-velocities pool) index)
      (== slot runtime-frequency) (aget ^doubles (.-frequencies pool) index)
      (== slot runtime-bend)
      (* (double (.-bend-range pool))
         (aget ^doubles (.-bends pool) (aget ^longs (.-channels pool) index)))
      (== slot runtime-detune) (aget ^doubles (.-detunes pool) index)
      (== slot runtime-pan) (aget ^doubles (.-pans pool) index)
      :else 0.0)))

(defn set-voice-parameter!
  "Set a `:per-voice` parameter for voice `index`.

  A voice that is sounding re-resolves its controls immediately, so the change
  reaches the kernel on the next render. A `:shared` parameter belongs to
  `set-shared-parameter!`."
  [^VoicePool pool index name value]
  (when (ensure-live! pool)
    (let [slot (parameter-slot! pool name)
          scope (:scope slot)
          voice (long index)
          storage (long (:index slot))]
      (when-not (= :per-voice scope)
        (synth/fail "this parameter is not per voice"
                    {:parameter name :scope scope}))
      (when (ensure-index! pool voice)
        (aset ^doubles (.-per-voice-params pool)
              (+ (* voice (long (.-pv-count pool))) storage)
              (double value))
        (let [state (aget ^longs (.-states pool) voice)]
          (when-not (zero? state)
            (write-controls! pool voice (if (== state voice-active) 1.0 0.0)))))))
  nil)

(defn set-shared-parameter!
  "Set a `:shared` parameter: one value every voice reads.

  A parameter bound to a `:shared` *control* is written once into the pool-wide
  region the kernel owns, and no voice is touched at all — that is the point of
  the region (M5). A shared parameter bound to an ordinary control still fans out:
  every sounding voice re-resolves its controls immediately, and a host that also
  drives a post-mix bus refreshes its own controls from
  `shared-parameter-values`. A `:per-voice` parameter belongs to
  `set-voice-parameter!`."
  [^VoicePool pool name value]
  (when (ensure-live! pool)
    (let [slot (parameter-slot! pool name)
          scope (:scope slot)]
      (when-not (= :shared scope)
        (synth/fail "this parameter is not shared"
                    {:parameter name :scope scope}))
      (aset ^doubles (.-shared-params pool) (long (:index slot)) (double value))
      (if-let [control (get (.-shared-controls pool) (parameter-name name))]
        (write-shared! (.-kernel pool) control value)
        (let [^longs states (.-states pool)
              capacity (.-capacity pool)]
          (dotimes [index capacity]
            (when-not (zero? (aget states index))
              (write-controls! pool index
                               (if (== voice-active (aget states index)) 1.0 0.0))))))))
  nil)

(defn voice-parameter-value
  "The current value of a `:per-voice` parameter for voice `index`."
  [^VoicePool pool index name]
  (let [slot (parameter-slot! pool name)]
    (when-not (= :per-voice (:scope slot))
      (synth/fail "this parameter is not per voice"
                  {:parameter name :scope (:scope slot)}))
    (aget ^doubles (.-per-voice-params pool)
          (+ (* (long index) (long (.-pv-count pool))) (long (:index slot))))))

(defn shared-parameter-value
  "The current value of a `:shared` parameter."
  [^VoicePool pool name]
  (let [slot (parameter-slot! pool name)]
    (when-not (= :shared (:scope slot))
      (synth/fail "this parameter is not shared"
                  {:parameter name :scope (:scope slot)}))
    (aget ^doubles (.-shared-params pool) (long (:index slot)))))

;; ---------------------------------------------------------------------------
;; Starting and stopping one voice
;; ---------------------------------------------------------------------------

(defn- sound-voice!
  "Point voice `index` at `note`/`channel`, set its velocity and `frequency`,
  and open its gate.

  `reset?` restarts the voice's own state, which is what both a steal and a
  retrigger do. Counting it as a *steal* is left to the caller: a monophonic
  retrigger resets the voice without being a steal in the allocation sense. A
  fresh voice is in tune — its detune starts at zero and the host sets it with
  `set-detune!` — and `frequency` is a parameter rather than derived here so the
  legacy `:frequency` source keeps working."
  [^VoicePool pool index note channel velocity frequency reset?]
  (let [^objects handles (.-handles pool)
        ^longs states (.-states pool)
        ^longs notes (.-notes pool)
        ^longs channels (.-channels pool)
        ^longs ages (.-ages pool)
        ^doubles velocities (.-velocities pool)
        ^doubles frequencies (.-frequencies pool)
        ^doubles detunes (.-detunes pool)
        ^doubles pans (.-pans pool)
        ^longs stats (.-stats pool)
        handle (aget handles index)]
    (when reset?
      (reset-voice! (.-kernel pool) handle))
    (aset notes index (long note))
    (aset channels index (long channel))
    (aset velocities index (double velocity))
    (aset frequencies index (double frequency))
    (aset detunes index 0.0)
    (aset pans index 0.0)
    (aset ages index (long (stat-bump! stats stat-activations)))
    (aset states index (long voice-active))
    (write-controls! pool index 1.0)
    ;; A voice reads its channel's curves, and the channel it is on may have
    ;; changed since that voice last sounded, so the delivery is (re)done here
    ;; rather than relying on whatever its region happens to hold.
    (deliver-channel-lanes! pool handle channel)
    index))

(defn- update-high-water!
  "Track how many voices sound at once, for the diagnostics."
  [^VoicePool pool]
  (let [^longs states (.-states pool)
        ^longs stats (.-stats pool)
        capacity (.-capacity pool)]
    (loop [index 0
           active 0]
      (if (>= index capacity)
        (when (> active (stat-value stats stat-high-water))
          (aset stats (long stat-high-water) (long active)))
        (recur (inc index)
               (if (zero? (aget states index)) active (inc active)))))))

;; ---------------------------------------------------------------------------
;; The held-note stack (`:mono` with a positive `:held-notes`)
;; ---------------------------------------------------------------------------
;;
;; A monophonic synth that falls back to the previously held note needs to
;; remember which notes are down, in order. The stack is bounded by the
;; description's `:held-notes` capacity and lives in primitive arrays, so
;; pushing, removing, and reading the top allocate nothing. A zero capacity means
;; no stack: `:mono` is then plain last-note wins (N17).

(defn- stack-depth
  [^VoicePool pool]
  (aget ^longs (.-held-depth pool) 0))

(defn- stack-find
  "The stack position of `note` on `channel`, or -1."
  [^VoicePool pool note channel]
  (let [^longs notes (.-held-notes pool)
        ^longs channels (.-held-channels pool)
        depth (long (stack-depth pool))]
    (loop [index 0]
      (cond
        (>= index depth) -1
        (and (= (long note) (aget notes index))
             (= (long channel) (aget channels index))) index
        :else (recur (inc index))))))

(defn- stack-shift-down!
  "Move entries `[from, depth)` down one slot, closing the hole at `from`."
  [^longs notes ^longs channels ^long from ^long depth]
  (loop [index from]
    (when (< index (dec depth))
      (aset notes index (aget notes (inc index)))
      (aset channels index (aget channels (inc index)))
      (recur (inc index)))))

(defn- stack-push!
  "Hold `note`/`channel` at the top of the stack.

  A note already held moves to the top, since the newest press is the one that
  sounds. A full stack forgets its oldest held note rather than refusing the new
  one: the work stays bounded, and it matches the ingress queue's drop-oldest
  discipline."
  [^VoicePool pool note channel]
  (let [^longs notes (.-held-notes pool)
        ^longs channels (.-held-channels pool)
        ^longs depth-cell (.-held-depth pool)
        capacity (alength notes)
        depth (long (aget depth-cell 0))
        found (long (stack-find pool note channel))
        depth (if (neg? found)
                depth
                (do (stack-shift-down! notes channels found depth) (dec depth)))
        depth (if (>= depth capacity)
                (do (stack-shift-down! notes channels 0 depth) (dec depth))
                depth)]
    (aset notes depth (long note))
    (aset channels depth (long channel))
    (aset depth-cell 0 (long (inc depth)))))

(defn- stack-remove!
  "Forget `note`/`channel`, returning true when it was the top of the stack (the
  sounding note), so the caller knows whether the pitch must fall back."
  [^VoicePool pool note channel]
  (let [^longs notes (.-held-notes pool)
        ^longs channels (.-held-channels pool)
        ^longs depth-cell (.-held-depth pool)
        depth (long (aget depth-cell 0))
        found (long (stack-find pool note channel))]
    (if (neg? found)
      false
      (do
        (stack-shift-down! notes channels found depth)
        (aset depth-cell 0 (long (dec depth)))
        (= found (dec depth))))))

(defn- stack-top
  "The note at the top of the held stack, or -1."
  [^VoicePool pool]
  (let [depth (long (stack-depth pool))]
    (if (pos? depth)
      (aget ^longs (.-held-notes pool) (dec depth))
      -1)))

;; ---------------------------------------------------------------------------
;; The note lifecycle
;; ---------------------------------------------------------------------------

(defn- poly-note-on!
  "A note-on in `:poly`: the lowest free voice, or the stolen one, reset when
  stolen so the result does not depend on which voice it was."
  [^VoicePool pool note velocity channel]
  (let [index (long (alloc-index pool))]
    (when (neg? index)
      (synth/fail "a voice pool with no voices cannot start a note" {}))
    (let [^longs states (.-states pool)
          ^longs stats (.-stats pool)
          stolen? (not= voice-free (aget states index))]
      (stat-bump! stats stat-note-ons)
      (when stolen?
        (stat-bump! stats stat-steals))
      (sound-voice! pool index note channel velocity
                    (synth/note->frequency note (get (.-config pool) :tuning))
                    stolen?)
      (update-high-water! pool)
      index)))

(defn- mono-note-on!
  "A note-on in `:mono`: one voice, last note wins, every note-on retriggers, and
  there is no fallback — a note-off of anything but the sounding note is ignored."
  [^VoicePool pool note velocity channel]
  (let [^longs states (.-states pool)
        ^longs stats (.-stats pool)
        busy? (not= voice-free (aget states 0))]
    (stat-bump! stats stat-note-ons)
    (when busy? (stat-bump! stats stat-steals))
    (sound-voice! pool 0 note channel velocity
                  (synth/note->frequency note (get (.-config pool) :tuning))
                  busy?)
    (update-high-water! pool)
    0))

(defn- stack-note-on!
  "A note-on in `:mono` with a held-note stack. The stack remembers held notes so
  a release falls back to the previous one; `retrigger?` says whether an
  *overlapping* note-on restarts the voice, or takes over the pitch legato."
  [^VoicePool pool note velocity channel retrigger?]
  (let [^longs states (.-states pool)
        ^longs stats (.-stats pool)
        sounding? (= voice-active (aget states 0))
        overlap? (and sounding? (pos? (long (stack-depth pool))))
        hold? (and (not retrigger?) overlap?)]
    (stat-bump! stats stat-note-ons)
    (stack-push! pool note channel)
    (if hold?
      ;; Legato: the new note takes over the pitch and the envelope keeps its
      ;; level, so only the note-dependent controls are rewritten.
      (let [frequency (synth/note->frequency note (get (.-config pool) :tuning))]
        (aset ^longs (.-notes pool) 0 (long note))
        (aset ^doubles (.-frequencies pool) 0 frequency)
        (write-controls! pool 0 1.0))
      (let [busy? (not= voice-free (aget states 0))]
        (when busy? (stat-bump! stats stat-steals))
        (sound-voice! pool 0 note channel velocity
                      (synth/note->frequency note (get (.-config pool) :tuning))
                      busy?)))
    (update-high-water! pool)
    0))

(defn- poly-note-off!
  "Release every active voice sounding `note` on `channel` (the `:poly`
  behaviour)."
  [^VoicePool pool note channel]
  (let [^longs states (.-states pool)
        ^longs notes (.-notes pool)
        ^longs channels (.-channels pool)
        ^longs stats (.-stats pool)
        capacity (.-capacity pool)]
    (stat-bump! stats stat-note-offs)
    (loop [index 0
           released 0]
      (if (>= index capacity)
        (do (stat-add! stats stat-released released)
            released)
        (if (and (= voice-active (aget states index))
                 (= (long note) (aget notes index))
                 (= (long channel) (aget channels index)))
          (do (aset states index (long voice-releasing))
              (write-controls! pool index 0.0)
              (recur (inc index) (inc released)))
          (recur (inc index) released))))))

(defn- mono-note-off!
  "Release the single voice when the released note is the sounding one. There is
  no fallback in `:mono`, so a note-off for any other note is ignored."
  [^VoicePool pool note channel]
  (let [^longs states (.-states pool)
        ^longs notes (.-notes pool)
        ^longs channels (.-channels pool)
        ^longs stats (.-stats pool)]
    (stat-bump! stats stat-note-offs)
    (if (and (= voice-active (aget states 0))
             (= (long note) (aget notes 0))
             (= (long channel) (aget channels 0)))
      (do (aset states 0 (long voice-releasing))
          (write-controls! pool 0 0.0)
          (stat-add! stats stat-released 1)
          1)
      0)))

(defn- stack-note-off!
  "Release `note` when a held-note stack is kept. A release of the sounding note
  falls back to the previously held one, changing pitch without retriggering the
  envelope; releasing the last held note releases the voice."
  [^VoicePool pool note channel]
  (let [^longs states (.-states pool)
        ^longs notes (.-notes pool)
        ^doubles frequencies (.-frequencies pool)
        ^longs stats (.-stats pool)]
    (stat-bump! stats stat-note-offs)
    (if-not (stack-remove! pool note channel)
      0
      (if (zero? (long (stack-depth pool)))
        (do (aset states 0 (long voice-releasing))
            (write-controls! pool 0 0.0)
            (stat-add! stats stat-released 1)
            1)
        (let [note (long (stack-top pool))
              frequency (synth/note->frequency note (get (.-config pool) :tuning))]
          (aset notes 0 note)
          (aset frequencies 0 frequency)
          (write-controls! pool 0 1.0)
          0)))))

(defn note-on!
  "Start `note` on a voice. Returns the voice index.

  `velocity` is the note-on velocity (0..1) and `channel` defaults to 0. What
  the call means depends on the pool's declared mode: `:poly` takes the lowest
  free voice (or the stolen one), and `:mono` uses the one voice, consulting the
  held-note stack and `:retrigger?` when one is kept (N17). Whichever it is, a
  voice that was not free is reset first, so the result never depends on which
  voice happened to be taken.

  Everything that can fail was checked when the pool was built, so this never
  throws, allocates, locks, or logs. A call on a destroyed pool is counted
  (`:closed-calls`) and returns `-1`; `:strict?` makes it throw (Locked Decision
  #6)."
  ([^VoicePool pool note] (note-on! pool note 1.0 0))
  ([^VoicePool pool note velocity] (note-on! pool note velocity 0))
  ([^VoicePool pool note velocity channel]
   ;; A destroyed pool returns `-1` and counts the call (`:closed-calls`);
   ;; `:strict?` restores the throw (Locked Decision #6).
   (if-not (ensure-live! pool)
     -1
     (let [mode (.-mode pool)]
       (cond
         (== mode mode-poly) (poly-note-on! pool note velocity channel)
         ;; `:mono` with a held-note stack falls back on release and consults
         ;; `:retrigger?` on an overlap; without the stack it is plain last-note
         ;; wins (N17).
         (.-stack? pool) (stack-note-on! pool note velocity channel (.-retrigger? pool))
         :else (mono-note-on! pool note velocity channel))))))

(defn note-off!
  "Release `note` on `channel`. Returns how many voices began releasing.

  In `:poly` every voice sounding the note releases, which is what makes a
  repeated note-on followed by one note-off behave as a player expects.
  In `:mono` with a held-note stack the release may instead fall back to a
  previously held note; without one it releases only when the sounding note is
  the one released. A note-off for a note no voice is playing is ignored, not an
  error:
  it is a legitimate race in a stream of events."
  ([^VoicePool pool note] (note-off! pool note 0))
  ([^VoicePool pool note channel]
   (if-not (ensure-live! pool)
     0
     (let [mode (.-mode pool)]
       (cond
         (== mode mode-poly) (poly-note-off! pool note channel)
         (.-stack? pool) (stack-note-off! pool note channel)
         :else (mono-note-off! pool note channel))))))

(defn all-notes-off!
  "Release every sounding voice. Returns how many."
  [^VoicePool pool]
  (if-not (ensure-live! pool)
    0
    (let [^longs states (.-states pool)
          ^longs stats (.-stats pool)
          mode (.-mode pool)
          capacity (.-capacity pool)]
      (if (== mode mode-mono)
        (do (aset ^longs (.-held-depth pool) 0 0)
            (if (= voice-active (aget states 0))
              (do (aset states 0 (long voice-releasing))
                  (write-controls! pool 0 0.0)
                  (stat-add! stats stat-released 1)
                  1)
              0))
        (loop [index 0
               released 0]
          (if (>= index capacity)
            (do (stat-add! stats stat-released released)
                released)
            (if (= voice-active (aget states index))
              (do (aset states index (long voice-releasing))
                  (write-controls! pool index 0.0)
                  (recur (inc index) (inc released)))
              (recur (inc index) released))))))))

;; ---------------------------------------------------------------------------
;; Rendering
;; ---------------------------------------------------------------------------

(defn- lane-scope!
  "The declared scope of `lane`, or a failure.

  A name the pool does not declare is refused here rather than publishing
  silence, the same way the kernel refuses it — but here the pool can also say
  whose values the lane wants, which is what the two setters disagree about."
  [^VoicePool pool lane]
  (let [key (if (string? lane) lane (clojure.core/name lane))
        scopes (.-lane-scopes pool)
        scope (get scopes key)]
    (or scope
        (synth/fail "this voice pool declares no such lane"
                    {:lane lane :lanes (vec (sort (keys scopes)))}))))

(defn set-shared-lane!
  "Publish `values`, one real per frame of the next block, as the pool's `lane`.

  This is for a `:shared` lane: one curve every voice reads. Every voice has its
  own lane region (M4c), so the curve is written into each voice's region — a
  voice that is silent now and starts later still reads it, which is the property
  one shared region used to give for free.

  `values` is a primitive real array or any sequence of the block's frames; a
  real-time host writes the region directly instead (M4). A name the process does
  not declare, or a `:per-voice` one, is refused here: the latter belongs to
  `set-voice-lane!`, and a per-channel one to `set-channel-lane!`."
  [^VoicePool pool lane values]
  (when (ensure-live! pool)
    (let [scope (lane-scope! pool lane)]
      (when-not (= :shared scope)
        (synth/fail (if (= :channel scope)
                      "this lane is per channel, not shared: write it for the channel"
                      "this lane is not shared: write it per voice")
                    {:lane lane :scope scope}))
      (let [kernel (.-kernel pool)
            capacity (long (.-capacity pool))
            ^objects handles (.-handles pool)]
        (dotimes [index capacity]
          (write-voice-lane! kernel (aget handles index) lane values)))))
  nil)

(defn set-voice-lane!
  "Publish `values`, one real per frame of the next block, as voice `index`'s
  `lane`.

  `:per-voice` is the scope a control has by default, so this is the setter for
  most lanes: each voice gets its own curve, and an unsounding voice keeps the
  values it was given until it sounds. A `:shared` lane belongs to
  `set-shared-lane!`, and a per-channel one (`:bend`) to `set-channel-lane!`."
  [^VoicePool pool index lane values]
  (when (ensure-live! pool)
    (let [scope (lane-scope! pool lane)
          voice (long index)]
      (when-not (= :per-voice scope)
        (synth/fail (if (= :shared scope)
                      "this lane is shared: write it for the whole pool"
                      "this lane is per channel: write it for the channel")
                    {:lane lane :scope scope}))
      (when (ensure-index! pool voice)
        (write-voice-lane! (.-kernel pool)
                           (aget ^objects (.-handles pool) voice) lane values))))
  nil)

(defn set-channel-lane!
  "Publish `values`, one real per frame of the next block, as `channel`'s `lane`.

  This is the per-channel scope, the one a lane beside a per-channel source has:
  `:bend` is the pool's global source bank indexed by *channel*, so its lane is a
  curve per channel and every voice on that channel reads it — exactly as the
  voices on a channel share that channel's bend.

  The pool keeps its own copy, because a voice that starts on the channel later,
  or moves to it, has to read the curve the host published, and the host may
  reuse its buffer. The voices already on the channel are written at once, and
  every voice that starts on it is written as it starts — a voice never reads the
  channel it was last on.

  `values` is a primitive real array or any sequence of the block's frames, in the
  units the kernel reads: a bend lane is cents, not the normalized wheel a scalar
  `:bend` is published as (D69). A name the process does not declare, or a lane
  whose scope is not `:channel`, is refused here."
  [^VoicePool pool channel lane values]
  (when (ensure-live! pool)
    (let [scope (lane-scope! pool lane)
          channel (long channel)]
      (when-not (= :channel scope)
        (synth/fail "this lane is not per channel: write it per voice or for the pool"
                    {:lane lane :scope scope}))
      (when-not (and (>= channel 0) (< channel channel-count))
        (synth/fail "a voice pool has no such channel"
                    {:channel channel :channels channel-count}))
      (let [index (long (channel-lane-index pool lane))
            bank (channel-lane-bank pool index channel)
            ^objects handles (.-handles pool)
            ^longs channels (.-channels pool)
            capacity (long (.-capacity pool))]
        (copy-values! bank values)
        (dotimes [voice capacity]
          (when (== channel (aget channels voice))
            (write-voice-lane! (.-kernel pool) (aget handles voice) lane bank))))))
  nil)

(defn- instance-already-mixed?
  "True when this block has already mixed `voice`'s kernel instance, marking it.

  A fused instance holds S slots and must run once per block, so the first sounding
  slot of an instance mixes it and the rest of its slots are no-ops. With one
  instance per voice — every kernel today — the answer is always false and this
  costs a mark (M6)."
  [^VoicePool pool index]
  (let [owner (long (aget ^longs (.-slot-owner pool) (long index)))
        ^longs mixed (.-instance-mixed pool)]
    (if (zero? (aget mixed owner))
      (do (aset mixed owner 1) false)
      true)))

(defn render!
  "Render `frames` samples of every sounding voice, mixed, into `output`.

  `output` is a preallocated mono array of at least the rendered frames. A block
  longer than the pool's declared maximum is clamped to it and counted
  (`:clamped-blocks`), so it can never overrun a scratch buffer; a negative count
  clamps to `0`, and `:strict?` makes either a throw (Locked Decision #6)."
  [^VoicePool pool output frames sample-rate]
  ;; A destroyed pool renders nothing; a bad frame count is clamped and counted
  ;; (`:clamped-blocks`), or throws under `:strict?` (Locked Decision #6).
  (when (ensure-live! pool)
    (let [frames (clamp-frames! pool frames)]
      (when (pos? frames)
        (let [kernel (.-kernel pool)
              capacity (.-capacity pool)
              ^longs states (.-states pool)
              ^objects handles (.-handles pool)
              activity-position (long (.-activity-position pool))
              ^doubles special-values (.-special-values pool)]
          (clear-output! kernel output frames)
        ;; This block's instance marks (M6). Clearing them is what makes them per
        ;; block; with one instance per voice they never suppress a mix.
          (let [^longs mixed (.-instance-mixed pool)]
            (dotimes [index (alength mixed)]
              (aset mixed index 0)))
          (loop [index 0]
            (when (< index capacity)
              (when-not (zero? (aget states index))
                (when (and (not (instance-already-mixed? pool index))
                           (mix-voice! kernel (aget handles index) output frames
                                       sample-rate))
                  (stat-add! (.-stats pool) stat-containment 1))
              ;; A released voice that declares its activity is freed as soon as
              ;; the voice says it is finished (D39). No declaration keeps it
              ;; until it is stolen, which is the safe default.
                (when (and (= voice-releasing (aget states index))
                           (>= activity-position 0))
                  (read-specials! kernel (aget handles index) special-values)
                  (when (<= (aget special-values activity-position) 0.0)
                    (reset-voice! kernel (aget handles index))
                    (aset states index (long voice-free)))))
              (recur (inc index))))
          (stat-add! (.-stats pool) stat-frames frames)))))
  nil)

;; ---------------------------------------------------------------------------
;; Lifecycle and diagnostics
;; ---------------------------------------------------------------------------

(defn reset-pool!
  "Return every voice to its initial state and free the whole pool."
  [^VoicePool pool]
  (when (ensure-live! pool)
    (let [^longs states (.-states pool)
          capacity (.-capacity pool)]
      (dotimes [index capacity]
        (reset-voice! (.-kernel pool) (aget ^objects (.-handles pool) index))
        (aset states index (long voice-free)))
      (aset ^longs (.-held-depth pool) 0 0)))
  nil)

(defn destroy-pool!
  "Release every voice's state. The pool must not be used afterwards."
  [^VoicePool pool]
  (when (deref (.-live? pool))
    (dotimes [index (.-capacity pool)]
      (destroy-voice! (.-kernel pool) (aget ^objects (.-handles pool) index)))
    (reset! (.-live? pool) false))
  nil)

(defn voice-snapshot
  "A diagnostic view of the pool: one map per non-free voice, in index order.

  This allocates and is meant for tests, tools, and the control thread — never
  for the audio path. It reads a destroyed pool rather than refusing, so a
  teardown can still see the final state (Locked Decision #6)."
  [^VoicePool pool]
  (let [^longs states (.-states pool)
        ^longs notes (.-notes pool)
        ^longs channels (.-channels pool)
        ^longs ages (.-ages pool)
        ^doubles velocities (.-velocities pool)
        ^doubles frequencies (.-frequencies pool)]
    (into []
          (keep (fn [index]
                  (when-not (zero? (aget states index))
                    {:index index
                     :state (case (long (aget states index))
                              (1) :active
                              (2) :releasing)
                     :note (aget notes index)
                     :channel (aget channels index)
                     :velocity (aget velocities index)
                     :frequency (aget frequencies index)
                     :age (aget ages index)})))
          (range (.-capacity pool)))))

(defn pool-stats
  "A diagnostic view of the pool's counters. This allocates, and reads a destroyed
  pool rather than refusing, so counters for closed-pool calls stay readable
  (Locked Decision #6)."
  [^VoicePool pool]
  (let [^longs stats (.-stats pool)]
    {:note-ons (stat-value stats stat-note-ons)
     :note-offs (stat-value stats stat-note-offs)
     :released (stat-value stats stat-released)
     :steals (stat-value stats stat-steals)
     :high-water (stat-value stats stat-high-water)
     :containment (stat-value stats stat-containment)
     :frames (stat-value stats stat-frames)
     :closed-calls (stat-value stats stat-closed-calls)
     :invalid-indices (stat-value stats stat-invalid-indices)
     :clamped-blocks (stat-value stats stat-clamped-blocks)}))

;; ---------------------------------------------------------------------------
;; The sequencing seam
;; ---------------------------------------------------------------------------

;; A pool is a render target (`omkamra.dsp.sequencer`): what it declares about
;; itself is what the sequencer allocates and validates against, so a mono pool
;; and a stereo one differ only in the numbers the pool reports.
(extend-type VoicePool
  render-target/RenderTarget
  (target-channels [pool]
    (long (or (:channels (.-config pool)) 1)))
  (target-f64? [pool]
    (= :f64 (:precision (.-config pool))))
  (target-max-block-frames [pool]
    (.-max-block-frames pool))
  (target-note-on! [pool note velocity channel]
    (note-on! pool note velocity channel))
  (target-note-off! [pool note channel]
    (note-off! pool note channel))
  (target-set-shared-parameter! [pool name value]
    ;; An event is broadcast to every target, so a parameter this pool does not
    ;; declare as `:shared` is a no-op rather than an error -- the sequencer
    ;; cannot ask each target what it knows (N3).
    (when (= :shared (:scope (parameter-slot pool name)))
      (set-shared-parameter! pool name value)))
  (target-render! [pool output frames sample-rate]
    (render! pool output frames sample-rate)))
