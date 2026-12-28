(ns omkamra.dsp.harness.bench
  "Time one voice on the JVM all three ways: **pool**, **fused**, **fused-inlined**.

  D45 measured a pool of N instances against one `(poly N voice)` artifact and found
  the JVM refusing to compile the unrolled method somewhere between N=12 and N=14.
  That was a property of *inlining*, not of the DSP: `dsp/compile` copied the voice
  into every call site, so the artifact held N copies of it, and D47 changes that
  default. This harness isolates the variables, one arm each:

  - **pool** — N instances of the *voice* artifact, driven by `synth/pool` exactly as
    a host drives them: one note-on per voice, then one `render!` per block;
  - **fused** — the same voice lowered to one `(poly N voice)` process, what
    `dsp/compile` does now: one function per definition, N calls;
  - **fused-inlined** — the *same linked unit* with `:inline true` on every
    definition, which is what every target did before stage 2 and what produced the
    cliff.

  The pool arm is what the boundary-crossing argument needs as data: no annotation
  inside a kernel can remove N host-side kernel invocations per block, so this is the
  only way to see what fusion buys. It runs with `:containment :off` to match
  `dsp/process!` on the fused arms — both then do the same audio work — where a real
  host runs containment (the default) and pays a scan per voice block for it.

  The two fused units are linked from one `(poly N voice)` form and differ only in that
  flag. The voice is supplied to `dsp/link` as a definition rather than resolved by
  name, because the linker resolves a callee through its Var and would otherwise
  discard a descriptor the harness modified.

  Every arm runs on one schedule — the pool's note 69 is 440 Hz, the frequency the
  fused arms are handed — and at N=1 the pool's block is compared **bit for bit**
  against the fused one, which is the strongest statement available about two lowerings
  of the same voice. The two fused arms are compared the same way at every N
  (`java.util.Arrays/equals`, the criterion the conformance suite uses, so NaN is a
  value rather than a difference). `:finite?` reports whether that block is finite at
  all: a schedule that produces NaN is a broken measurement, not a fast one.

  Timing is criterium's, round-robin over all three arms, so their samples alternate
  and drift in the machine reaches each equally. Mean and standard deviation are in
  milliseconds per 128-frame block, the block length D45 used, and artifact size
  beside them, because size is the other half of what D47 claims. The pool's size is
  the *one* voice artifact it instantiates N times — the same number at every N, which
  is the point of it.

  JavaScript and Wasm are not measured here: their artifacts cannot run on the JVM, so
  the browser testbed owns those and has the same three arms. See `DECISIONS.md` D45
  and D47."
  (:refer-clojure :exclude [run!])
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [criterium.core :as criterium]
            [omkamra.dsp :as dsp]
            [omkamra.dsp.combinators :as comb]
            [omkamra.dsp.harness.catalog :as catalog]
            [omkamra.dsp.harness.conformance :as conformance]
            [omkamra.dsp.harness.fixtures :as fixtures]
            [omkamra.dsp.hosts.jvm :as hosts]
            [omkamra.dsp.instance.jvm :as instance-jvm]
            [omkamra.dsp.synth.bundle :as bundle]
            [omkamra.dsp.synth.pool :as pool])
  (:import [java.util Arrays]))

(def block-frames
  "Frames per timed block; D45's procedure."
  128)

(def sample-rate
  "A real sample rate, because it is what makes the voice's audio finite: the
  plain `:invoke` callable passes zero, and `(/ frequency 0.0)` is NaN."
  44100.0)

(def default-voices
  "The voice counts worth seeing: either side of the D45 cliff, and beyond it."
  [4 8 12 14 16 24 32])

(def ^:private criterium-options
  "Criterium settles the JIT far more thoroughly than D45's 200-block warm-up, so
  these are steady-state numbers; the settings keep a full sweep to minutes rather
  than an hour. A DSP kernel allocates nothing, so a forced collection before each
  sample buys nothing and costs a lot."
  {:samples 25
   :warmup-jit-period 2.0e9
   :target-execution-time 2.0e8
   :gc-before-sample false
   :supress-jvm-option-warnings true})

(defn unit
  "The `(poly N voice)` linked unit for one fused arm (D47).

  `:fused` is what `dsp/compile` does now — one function per definition, called;
  `:fused-inlined` is the same unit with every definition asking to be copied, which is
  what every target did before stage 2 and what produced the D45 cliff. The inlined arm
  edits the *linked* unit rather than handing fresh descriptors back to `dsp/link`: the
  unit's definitions are already normalised, and the source schema rejects them
  (`:process`, for one, has been expanded by then)."
  [arm voice voices]
  (let [fused (dsp/link (comb/poly voice {:count voices}))]
    (if (= :fused-inlined arm)
      (update fused :definitions
              (fn [definitions]
                (into (empty definitions)
                      (map (fn [[id definition]] [id (assoc definition :inline true)]))
                      definitions)))
      fused)))

(defn arms
  "Both fused lowerings of `(poly N voice)`."
  [voice voices]
  {:fused (unit :fused voice voices)
   :fused-inlined (unit :fused-inlined voice voices)})

(defn- artifact
  [unit target precision]
  (dsp/compile unit {:target target :entry :process :precision precision}))

(defn- audio-array
  "A mono output buffer of the artifact's physical element type."
  [precision frames]
  (if (= :f64 precision) (double-array frames) (float-array frames)))

(defn- audio-copy
  "A copy of a rendered block, because the benchmark below overwrites the buffer."
  [precision samples]
  (if (= :f64 precision)
    (Arrays/copyOf ^doubles samples (alength ^doubles samples))
    (Arrays/copyOf ^floats samples (alength ^floats samples))))

(defn pool-arm
  "A live pool of `sounding` instances of the *voice* artifact (D45's other arm).

  The same voice the fused arms unroll, driven the way a host drives a pool: one
  note-on per sounding voice — at MIDI note 69, so every voice sounds the 440 Hz the
  fused arms are handed — then one `render!` per block.

  `capacity` is what the pool is sized for and `sounding` how many of those voices
  are actually playing, which is the variable fusion is sensitive to: the pool calls
  its kernel only for sounding slots, while a fused process evaluates every slot it
  was compiled with. Defaults to every slot sounding.

  `capacity` is a host-side number, which is the pool's other point."
  ([capacity target precision] (pool-arm capacity target precision capacity))
  ([capacity target precision sounding]
   (let [bundle (bundle/synth-bundle (assoc fixtures/sine-voice-description
                                            :capacity capacity
                                            :max-block-frames block-frames)
                                     {:target target
                                      :precision precision
                                      :containment :off})
         pool (pool/voice-pool (:runtime bundle)
                               (hosts/host-kernel (:artifact bundle)
                                                  {:containment :off}))
         block (audio-array precision block-frames)]
     (dotimes [_ sounding]
       (pool/note-on! pool 69 1.0))
     {:pool pool :block block :artifact (:artifact bundle)})))

(defn- control-value
  "One fixed schedule for every arm and every voice count: the shared parameters
  from `fixtures/sine-voice-description`, and every slot gated on so each voice
  does its full work."
  [name]
  (let [name (str name)]
    (cond
      (str/starts-with? name "gate") 1.0
      (= name "frequency") 440.0
      (= name "attack") 0.005
      (= name "decay") 0.1
      (= name "sustain") 0.7
      (= name "release") 0.2
      :else 0.0)))

(defn- gate-slot
  "The slot a `gate` control belongs to, or nil for a shared control.

  `poly` expands a per-slot control to `gate_0`, `gate_1`, …; this reads that back,
  so a run can leave the high slots silent without touching anything else."
  [name]
  (when-let [[_ index] (re-find #"^gate[_-](\d+)$" (str name))]
    (parse-long index)))

(defn- context
  "The ABI context `dsp/process!` takes: an output buffer, a real sample rate, and
  the schedule in ABI order. Slots at or above `sounding` are gated off; nil (the
  one-argument arity) leaves every slot gated on."
  ([artifact] (context artifact nil))
  ([artifact sounding]
   (let [ir (:process-ir artifact)
         frames (int block-frames)
         audio (if (= :f64 (:precision ir)) double-array float-array)]
     (cond-> {:output (audio frames)
              :frames frames
              :sample-rate sample-rate
              :controls (mapv (fn [control]
                                (let [slot (gate-slot (:name control))]
                                  (if (and slot sounding (>= slot sounding))
                                    0.0
                                    (control-value (:name control)))))
                              (:controls ir))}
       (some #(= :input (:direction %)) (:buffers ir)) (assoc :input (audio frames))))))

(defn- run-block
  "Run one block, returning the output buffer it wrote."
  [artifact context]
  (dsp/process! artifact context)
  (:output context))

(defn- finite?
  [precision samples]
  (if (= :f64 precision)
    (every? #(not (Double/isNaN (double %))) ^doubles samples)
    (every? #(not (Float/isNaN (float %))) ^floats samples)))

(defn- same-block?
  "Bit for bit: NaN equals NaN here, so a difference is a difference."
  [precision a b]
  (if (= :f64 precision)
    (Arrays/equals ^doubles a ^doubles b)
    (Arrays/equals ^floats a ^floats b)))

(defn- ms
  "Milliseconds from criterium's seconds, taking the point estimate out of its
  bootstrap interval."
  [estimate]
  (* 1000.0 (criterium/point-estimate estimate)))

(defn- sd-ms
  [variance]
  (* 1000.0 (Math/sqrt (criterium/point-estimate variance))))

(defn- measure-row
  "Criterium statistics for one block of each of the three arms, sampled
  round-robin, plus each artifact's size, whether the two fused arms agree on their
  first block, and — at one sounding voice, where the two lowerings compute the same
  audio — whether the pool agrees with them too."
  [voices sounding target precision]
  (let [sounding (min (or sounding voices) voices)
        voice (var-get #'fixtures/sine-voice)
        units (arms voice voices)
        fused (artifact (:fused units) target precision)
        fused-inlined (artifact (:fused-inlined units) target precision)
        fused-context (context fused sounding)
        inlined-context (context fused-inlined sounding)
        ;; Compared before the benchmark runs, and *copied*, because it overwrites
        ;; every one of these buffers.
        fused-block (audio-copy precision (run-block fused fused-context))
        inlined-block (audio-copy precision (run-block fused-inlined inlined-context))
        fused-matches? (same-block? precision fused-block inlined-block)
        finite-block? (and (finite? precision fused-block)
                           (finite? precision inlined-block))
        {:keys [pool block artifact]} (pool-arm voices target precision sounding)
        pool-block (do (pool/render! pool block block-frames sample-rate)
                       (audio-copy precision block))
        [pool-stats fused-stats inlined-stats]
        (criterium/benchmark-round-robin*
         [{:f (fn [] (pool/render! pool block block-frames sample-rate)) :expr-string "pool"}
          {:f (fn [] (dsp/process! fused fused-context)) :expr-string "fused"}
          {:f (fn [] (dsp/process! fused-inlined inlined-context))
           :expr-string "fused-inlined"}]
         criterium-options)]
    {:voices voices
     :pool {:ms (ms (:mean pool-stats))
            :sd (sd-ms (:sample-variance pool-stats))
            :bytes (alength ^bytes (:bytes artifact))}
     :fused {:ms (ms (:mean fused-stats))
             :sd (sd-ms (:sample-variance fused-stats))
             :bytes (alength ^bytes (:bytes fused))}
     :fused-inlined {:ms (ms (:mean inlined-stats))
                     :sd (sd-ms (:sample-variance inlined-stats))
                     :bytes (alength ^bytes (:bytes fused-inlined))}
     :same-output? fused-matches?
     :sounding sounding
     :pool-matches-fused? (when (= 1 sounding)
                            (same-block? precision pool-block fused-block))
     :finite? finite-block?}))

(defn run!
  "Time one voice all three ways for each N, returning one row per voice count:

      {:voices 16
       :pool {:ms 0.310 :sd 0.002 :bytes 2400}
       :fused {:ms 0.166 :sd 0.002 :bytes 2353}
       :fused-inlined {:ms 4.057 :sd 0.216 :bytes 200569}
       :same-output? true
       :finite? true}

  The pool's `:bytes` is its one voice artifact, instantiated N times; the other two
  are the whole fused artifact, so they grow with N and it does not.

  Options: `:voices` (default `default-voices`), `:sounding` (default: every voice
  playing, which is what a full patch looks like), `:target` (default `:jvm`),
  `:precision` (default `:f32`). A row whose arms disagree, or whose audio is not
  finite, is visible rather than silently averaged."
  ([] (run! {}))
  ([{:keys [voices sounding target precision]
     :or {voices default-voices target :jvm precision :f32}}]
   (mapv (fn [count]
           ;; At large N the inlined arm can be too big to build at all, which is a
           ;; result rather than a crash: `:artifact size O(code x call sites)` has a
           ;; hard ceiling.
           (try
             (measure-row count sounding target precision)
             (catch Exception e
               {:voices count :failed (ex-message e)})))
         voices)))

(defn report
  "Render `run!`'s rows as a markdown table."
  [rows]
  (str "| voices | pool ms/block | fused ms/block | fused-inlined ms/block"
       " | pool bytes | fused bytes | fused-inlined bytes | same block | pool = fused | finite |\n"
       "|---|---|---|---|---|---|---|---|---|---|\n"
       (str/join
        "\n"
        (map (fn [{:keys [voices pool fused fused-inlined same-output?
                          pool-matches-fused? finite? failed]}]
               (if failed
                 (format "| %d | — | — | — | — | — | — | — | — | %s |" voices failed)
                 (format (str "| %d | %.3f ± %.3f | %.3f ± %.3f | %.3f ± %.3f"
                              " | %d | %d | %d | %s | %s | %s |")
                         voices
                         (:ms pool) (:sd pool)
                         (:ms fused) (:sd fused)
                         (:ms fused-inlined) (:sd fused-inlined)
                         (:bytes pool) (:bytes fused) (:bytes fused-inlined)
                         same-output? (if (nil? pool-matches-fused?)
                                        "—"
                                        pool-matches-fused?)
                         finite?)))
             rows))))

;; ---------------------------------------------------------------------------
;; The realistic voice: is fusion worth it when the voice does real work?
;; ---------------------------------------------------------------------------
;;
;; The three arms above measure `sine-voice`, which is the smallest thing that is
;; a voice. That answers "what does the boundary cost?" but not "is fusion worth
;; it?", because a voice with a delay line does enough work per sample that the
;; boundary may not matter. `echo-voice` is that voice, and this is the same
;; comparison on it: a pool of N instances against one `(poly N echo-voice)`
;; process, all slots sounding, plus the equivalence check that makes the
;; comparison meaningful — at one voice the two lowerings must produce identical
;; samples, not merely similar ones.

(defn- echo-control-value
  "The schedule the echo arms are handed: every slot open, and the effect
  parameters at the same values the description defaults to, so the pool arm and
  the fused arm receive identical numbers.

  A fused interface spells a per-slot control `frequency_0`, `frequency_1`, ..., so
  the slot suffix is stripped before the name is matched -- otherwise the fused arm
  would be handed `0.0` where the pool arm is handed the note (D52)."
  [name]
  (let [name (str/replace (str name) #"_\d+$" "")]
    (cond
      (str/starts-with? name "gate") 1.0
      (= name "frequency") 440.0
      (= name "delay") 4.5
      (= name "mix") 0.5
      :else 0.0)))

(defn- echo-pool-arm
  "A live pool of `voices` echo voices, `sounding` of them playing."
  [voices target precision sounding]
  (let [bundle (bundle/synth-bundle (assoc fixtures/echo-voice-description
                                           :capacity voices
                                           :max-block-frames block-frames)
                                    {:target target :precision precision
                                     :containment :off})
        pool (pool/voice-pool (:runtime bundle)
                              (hosts/host-kernel (:artifact bundle)
                                                 {:containment :off}))
        block (audio-array precision block-frames)]
    (dotimes [_ sounding]
      (pool/note-on! pool 69 1.0))
    {:pool pool :block block :artifact (:artifact bundle)}))

(defn- echo-fused-artifact
  "One fused `echo-voice` process, built the way the instrument option builds one.

  Deliberately *through* the option rather than a `(poly N voice)` written here:
  the option decides which controls a fused instance expands per slot (D52), and a
  bench that chose its own set would be timing a lowering nobody runs. `guard?`
  selects the per-slot skipping the option applies by default (M6b)."
  [voices target precision guard?]
  (:artifact (bundle/synth-bundle (assoc fixtures/echo-voice-description
                                         :capacity voices
                                         :max-block-frames block-frames)
                                  {:target target :precision precision
                                   :containment :off
                                   :fusion {:slots voices :guard guard?}})))

(defn- echo-context
  "The ABI context for a fused echo artifact: slots below `sounding` open."
  ([artifact] (echo-context artifact nil))
  ([artifact sounding]
   (let [ir (:process-ir artifact)
         frames (int block-frames)
         audio (if (= :f64 (:precision ir)) double-array float-array)]
     {:output (audio frames)
      :frames frames
      :sample-rate sample-rate
      :controls (mapv (fn [control]
                        (let [slot (gate-slot (:name control))]
                          (if (and slot sounding (>= slot sounding))
                            0.0
                            (echo-control-value (:name control)))))
                      (:controls ir))})))

(defn- run-blocks!
  "Run `blocks` blocks of `arm`, returning the elapsed nanoseconds."
  [arm blocks]
  (let [t0 (System/nanoTime)]
    (dotimes [_ blocks] (arm))
    (- (System/nanoTime) t0)))

(defn- block-match?
  "Whether two rendered blocks are identical, bit for bit (NaN as a value)."
  [precision left right]
  (Arrays/equals (if (= :f64 precision) ^doubles left ^floats left)
                 (if (= :f64 precision) ^doubles right ^floats right)))

(defn realistic-row
  "One row of the realistic-voice sweep at `voices` slots, `sounding` of them playing.

  Returns milliseconds per block for the pool and for the fused process, the
  artifacts' sizes, and — at one voice, where the two lowerings compute the same
  audio — whether their first block agrees bit for bit. `:guard false` measures the
  fused lowering without the per-slot skip (M6b)."
  [voices {:keys [target precision blocks warmup sounding guard]
           :or {target :jvm precision :f32 blocks 2000 warmup 500 guard true}}]
  (let [sounding (min (or sounding voices) voices)
        {:keys [pool block artifact]} (echo-pool-arm voices target precision sounding)
        fused (echo-fused-artifact voices target precision guard)
        fused-context (echo-context fused sounding)
        pool-run (fn [] (pool/render! pool block block-frames sample-rate))
        fused-run (fn [] (dsp/process! fused fused-context))
        matches? (when (= 1 voices)
                   (pool/render! pool block block-frames sample-rate)
                   (dsp/process! fused fused-context)
                   (block-match? precision block (:output fused-context)))]
    (dotimes [_ warmup] (pool-run) (fused-run))
    (let [pool-ns (run-blocks! pool-run blocks)
          fused-ns (run-blocks! fused-run blocks)]
      {:voices voices
       :sounding sounding
       :pool-ms (/ (double pool-ns) blocks 1e6)
       :fused-ms (/ (double fused-ns) blocks 1e6)
       :pool-bytes (alength ^bytes (:bytes artifact))
       :fused-bytes (alength ^bytes (:bytes fused))
       :same-block? matches?})))

(defn realistic-sweep!
  "The realistic-voice row for each slot count in `voices`.

  Options: `:voices` (default `[1 2 4 8 16 32]`), `:target`, `:precision`,
  `:blocks`, and `:warmup`."
  ([] (realistic-sweep! {}))
  ([{:keys [voices] :or {voices [1 2 4 8 16 32]} :as options}]
   (mapv (fn [count] (realistic-row count options)) voices)))

;; ---------------------------------------------------------------------------
;; The optimizer: the same audio for less work
;; ---------------------------------------------------------------------------
;;
;; `:optimize true` promises audio that is bitwise equal to the unoptimized
;; kernel's, so the only question a benchmark can answer is what it buys. Each row
;; compiles one shared catalog case twice, checks that the two kernels produce the
;; same block, and then times them round-robin.
;;
;; A row is a *measurement*, not an assertion: which pass helps how much is a
;; property of the case, and the suite's job is the bitwise differential. Size is
;; beside the time because the two passes are chosen to be size-neutral: stateless
;; CSE only binds an expression larger than the declaration that replaces it, and
;; identical-declaration dedup only replaces an initializer larger than a name.
;;
;; **A JVM ratio near 1.0 is the expected result, not a bug.** HotSpot's C2 does
;; common-subexpression elimination, constant folding, and dead-code elimination
;; on the emitted bytecode, so it re-derives what the IR passes removed: a
;; redundant load of the same array at the same index, with no store between, is
;; eliminated there too. The two paths reach the same machine code, and the
;; optimized one reaches it with less code — which is what the byte sizes beside
;; the times are for. Measure the interpreter for the other half: it has no
;; optimizing tier, so nothing can undo the work, and the same passes show up as
;; 10–17% on a case whose real work they remove. That contrast is the finding, so
;; a harness that only ran the JVM would report the option as doing nothing.

(defn- case-block-context
  "A ready process context for one catalog case: the case's own controls, one
  block of its own input samples, and an output buffer — all allocated once,
  outside the timed loop."
  [artifact case precision]
  (let [frames (int block-frames)
        audio (if (= :f64 precision) double-array float-array)
        ir (or (:process-ir artifact) (:ir artifact))
        input? (boolean (some #(= :input (:direction %)) (:buffers ir)))]
    (cond-> {:output (audio frames)
             :frames frames
             :sample-rate sample-rate
             :controls (vec (:controls case))}
      input?
      (assoc :input (let [values (catalog/input-samples precision case 0 frames)]
                      (if (= :f64 precision)
                        (double-array values)
                        (float-array values)))))))

(defn optimize-row
  "Time one catalog case compiled with and without `:optimize true`.

  Options: `:target` (default `:jvm`) and `:precision` (default `:f32`).
  Returns the two kernels' milliseconds per 128 frame block, the ratio, the
  artifact sizes a target publishes, and whether they produced the same block at
  all. The interpreter is worth measuring too: it has no optimizing tier, so it
  is the one host where removing work at the IR level *cannot* be re-done later.

  Sizes are nil where a target publishes none (a JVM artifact carries `:bytes`, the
  interpreter carries an IR).

  Wasm is not measured here: its artifact is a WAT the page assembles, and its
  numbers must come from the *browser* — a Node process runs a V8 dozens of
  versions behind the Chromium the suite drives, and V8's Wasm inlining default
  has differed between them (DECISIONS.md D116). To isolate a tier
  mechanism, drive Chromium with `--js-flags=--liftoff-only` or
  `--no-wasm-inlining` rather than falling back to Node."
  ([id] (optimize-row id {}))
  ([id {:keys [target precision] :or {target :jvm precision :f32}}]
   (let [case (catalog/case-by-id id)
         definition (conformance/case-definition case)
         compile-case (fn [optimize]
                        (dsp/compile definition {:target target :entry :process
                                                 :precision precision
                                                 :optimize optimize}))
         plain (compile-case false)
         optimized (compile-case true)
         plain-context (case-block-context plain case precision)
         optimized-context (case-block-context optimized case precision)
         ;; Compared before the benchmark runs, and copied, because the timed
         ;; calls overwrite these very buffers.
         plain-block (audio-copy precision (run-block plain plain-context))
         optimized-block (audio-copy precision (run-block optimized optimized-context))
         [plain-stats optimized-stats]
         (criterium/benchmark-round-robin*
          [{:f (fn [] (dsp/process! plain plain-context)) :expr-string "plain"}
           {:f (fn [] (dsp/process! optimized optimized-context)) :expr-string "optimized"}]
          criterium-options)
         plain-ms (ms (:mean plain-stats))
         optimized-ms (ms (:mean optimized-stats))]
     {:case id
      :target target
      :precision precision
      :plain-ms plain-ms
      :plain-sd (sd-ms (:sample-variance plain-stats))
      :optimized-ms optimized-ms
      :optimized-sd (sd-ms (:sample-variance optimized-stats))
      :ratio (if (pos? plain-ms) (/ optimized-ms plain-ms) nil)
      :plain-bytes (some-> (:bytes plain) alength)
      :optimized-bytes (some-> (:bytes optimized) alength)
      :same-block? (same-block? precision plain-block optimized-block)})))

(def ^:private optimize-cases
  "The cases worth timing: the one written to be optimized, and three whose real
  work dominates a kernel call."
  [:repeated-subexpression :gain :biquad-multimode :slew-limit])

(defn optimize!
  "`optimize-row` for each case id (default `optimize-cases`), in order."
  ([] (optimize! optimize-cases))
  ([ids] (mapv (fn [id] (optimize-row id {:target :jvm :precision :f32})) ids)))

(defn optimize-report
  "Render `optimize!`'s rows as a markdown table."
  [rows]
  (str "| case | plain ms/block | optimized ms/block | ratio | plain bytes | optimized bytes | same block |\n"
       "|---|---|---|---|---|---|---|\n"
       (str/join
        "\n"
        (map (fn [{:keys [case plain-ms plain-sd optimized-ms optimized-sd ratio
                          plain-bytes optimized-bytes same-block?]}]
               (format "| %s | %.4f ± %.4f | %.4f ± %.4f | %.3f | %d | %d | %s |"
                       (name case) plain-ms plain-sd optimized-ms optimized-sd ratio
                       plain-bytes optimized-bytes same-block?))
             rows))))

;;; ---------------------------------------------------------------------------
;;; Budgets
;;; ---------------------------------------------------------------------------

(def budget-metrics
  "The metrics a target can be held to, worst-case-work counters included.

  Named here so a budget for something nobody measures is a *failure* rather than
  a typo that passes: `check-budgets!` reports a metric outside this set as
  `:unknown`, and a mode of `:fail` then fails the run."
  #{:allocation-bytes
    :latency-ms
    :throughput-per-second
    :max-frames
    :max-voices-active
    :max-events-per-block
    :max-loop-iterations
    :steal-count
    :drop-count
    :containment-resets})

(def budget-file
  "Where the budgets live, on the classpath."
  "omkamra/dsp/harness/budgets.edn")

;;; ---------------------------------------------------------------------------
;;; Sensors: what a budget can actually be held to
;;; ---------------------------------------------------------------------------

(def sensor-case
  "The catalog case the JVM sensors render.

  The gain fixture: one multiply per sample, which is the path `D117`-`D119`
  measured the host side of. A heavier case would blur what a budget is about —
  whether the *path* allocates, not how much arithmetic is in it."
  :gain)

(def sensor-frames
  "The block length a sensor renders."
  128)

(def sensor-blocks
  "How many blocks a sensor renders, after `sensor-warmup` of them.

  Large on purpose. The allocation meter carries a fixed slack of about a dozen
  kilobytes per measured region — the measured no-op loop reports it — so a
  *per-block* figure needs enough blocks to amortize it: at 400 blocks the same
  run reports 38 bytes per block and at 4000 it reports 3, which is the meter's
  overhead divided by the count rather than anything the kernel did. The first
  version of this budget failed on its own sensor for exactly that reason, which
  is a reason to keep the number large rather than to relax the limit."
  4000)

(def ^:private sensor-warmup
  "Blocks rendered before anything is measured.

  Allocation and speed both depend on the JIT tier the loop settles at (`D119`),
  so a sensor reports what a long run sees rather than what the first block does."
  20000)

(def sensor-rounds
  "How many times a sensor measures, keeping the smallest figure it saw.

  `D119`'s rule, and it is needed for a reason that has nothing to do with speed:
  the allocation meter reports in jumps of the thread's TLAB, and a TLAB's size is
  a property of the JVM's *ergonomics* — it scales with the machine's CPU count —
  rather than of this program. A single measurement can therefore carry a jump that
  no kernel caused, and a bigger machine can report a *bigger* number for the same
  code. A minimum over repeats is the least-contaminated estimate, which is the
  same argument the host allocation tests make."
  3)

(def sensor-pool-capacity
  "The pool a sensor fills: every slot sounding, no stealing needed.

  The shape the counters are about: eight voices asked for eight slots, so a steal
  or a containment reset is work the schedule did not need, and `:max-voices-active`
  above eight would mean the pool lost track of its own capacity."
  8)

(defn- sensor-jvm-artifact
  [precision]
  (dsp/compile (dsp/link (:definition (catalog/case-by-id sensor-case)))
               {:target :jvm :entry :process :precision precision}))

(defn jvm-process-measurement
  "Allocation and timing for the JVM kernel path, per rendered block.

  **Allocation is measured against a no-op process in the same run.** The meter
  reports in TLAB-sized jumps, so its own slack per measured region is a property
  of the JVM rather than of the kernel; subtracting a loop that calls a process
  which does nothing (`fixtures/raw-process-noop`, the shape `tests/jvm.clj`
  already uses) leaves what the kernel's *path* costs. A negative figure is
  possible and means the kernel allocated no more than the same loop's own
  overhead, within the counter's granularity.

  Both figures are the smallest of `sensor-rounds` measurements (`D119`): the
  smallest allocation is the one least likely to carry somebody else's TLAB jump,
  and the fastest block is the one least likely to have been descheduled. A budget
  built on a single sample would be a statement about the machine."
  []
  (let [artifact (sensor-jvm-artifact :f32)
        input (float-array sensor-frames)
        output (float-array sensor-frames)
        _ (dotimes [i sensor-frames] (aset-float input i (float (- (mod i 16) 8))))
        float-controls (float-array [1.0])
        int-controls (int-array 0)
        meter (fixtures/thread-allocation-meter)
        run (fn [blocks]
              (dotimes [_ blocks]
                (instance-jvm/process-unchecked! artifact input output sensor-frames 48000.0
                                                 float-controls int-controls)))
        noop (fn [blocks]
               (dotimes [_ blocks]
                 (fixtures/raw-process-noop artifact input output sensor-frames 48000.0
                                            float-controls int-controls)))
        round (fn []
                (let [allocated (fixtures/allocated-bytes meter #(run sensor-blocks))
                      baseline (fixtures/allocated-bytes meter #(noop sensor-blocks))
                      started (System/nanoTime)
                      _ (run sensor-blocks)
                      nanos (double (- (System/nanoTime) started))]
                  {:allocation-bytes (/ (double (- allocated baseline)) sensor-blocks)
                   :latency-ms (/ nanos 1.0e6 sensor-blocks)
                   :throughput-per-second (/ (* 1.0e9 sensor-blocks) nanos)}))]
    (run sensor-warmup)
    (noop sensor-warmup)
    (let [rounds (mapv (fn [_] (round)) (range sensor-rounds))]
      {:allocation-bytes (apply min (map :allocation-bytes rounds))
       :latency-ms (apply min (map :latency-ms rounds))
       :throughput-per-second (apply max (map :throughput-per-second rounds))})))

(defn jvm-pool-stats
  "The pool's own counters after `sensor-blocks` blocks at `sensor-pool-capacity`.

  The host-shaped path: one note-on per slot, then one `render!` per block, with
  containment off as `D45`/`D47` measure it. These are the counters a budget can
  be held to without timing anything — `:high-water` is the most voices that were
  ever sounding, `:steals` and `:containment` are work the shape should not need."
  []
  (let [{:keys [pool block]} (pool-arm sensor-pool-capacity :jvm :f32 sensor-pool-capacity)]
    (dotimes [_ sensor-blocks] (pool/render! pool block sensor-frames 48000.0))
    (pool/pool-stats pool)))

(def ^:private jvm-sensors
  "The JVM's sensors, by metric, or `nil` where the JVM cannot report one.

  A metric measured twice per run (allocation and a pool counter) would run its
  measurement twice; each is a fifth of a second, and one measurement per metric
  is what keeps each sensor a function of the target and nothing else."
  {:allocation-bytes (fn [_] (:allocation-bytes (jvm-process-measurement)))
   :latency-ms (fn [_] (:latency-ms (jvm-process-measurement)))
   :throughput-per-second (fn [_] (:throughput-per-second (jvm-process-measurement)))
   :max-voices-active (fn [_] (:high-water (jvm-pool-stats)))
   :steal-count (fn [_] (:steals (jvm-pool-stats)))
   :containment-resets (fn [_] (:containment (jvm-pool-stats)))})

(defn- browser-sensor
  "A browser target's sensor: the number a browser run measured for it.

  This measures nothing itself, and that is not a gap: the JVM cannot reach a JS
  or Wasm kernel at all, and `D116` requires Wasm timing to be taken in a browser
  and never through a Node process. So a browser run (`harness.browser`) measures
  its targets' numbers — in the page for the timings and through `harness.cdp` for
  the allocation a page cannot see — and hands them here as `source`, keyed by
  target. `nil` when the run did not measure that metric, which is *unsupported*
  and not zero."
  [metric]
  (fn [target source]
    (get-in source [target metric])))

(def browser-sensor-metrics
  "The metrics a browser run measures for its targets.

  Three of the ten: whether the kernel path allocates, and how fast it is. The
  worst-case-work counters are not here, because they are properties of
  `omkamra.dsp.synth.pool`, which is one `.cljc` file running everywhere — the
  instrument that differs between targets is the kernel, and the kernel is what
  these three are about."
  [:allocation-bytes :latency-ms :throughput-per-second])

(def sensors
  "How to measure each metric on each target, as `{metric {target (fn [target
  source])}}`.

  A sensor is a function of the target and the run's measurements returning the
  metric's value, or `nil` when this run cannot tell (no browser for a JS metric,
  say) — `nil` is unsupported, not zero, and a configured budget with no sensor
  *fails* under `:fail`.

  What is measured: the JVM, for the two things a budget is worth having for —
  whether a host path allocates (`D117`-`D119`), and the worst-case work a pool
  shape does rather than how fast it was; the browser targets, through a browser
  run's own measurements (`D134`). Four metrics have no sensor anywhere:
  `:drop-count`, `:max-frames`, `:max-events-per-block` and `:max-loop-iterations`
  are declared vocabulary that no run reports yet, so configuring a budget for one
  is a deliberate failure rather than a silent pass."
  (merge-with merge
              (into {}
                    (map (fn [[metric sensor]]
                           [metric {:jvm (fn [target _] (sensor target))}]))
                    jvm-sensors)
              (into {}
                    (map (fn [metric]
                           [metric (into {}
                                         (map (fn [target]
                                                [target (browser-sensor metric)]))
                                         [:js :wasm])]))
                    browser-sensor-metrics)))

(defn read-budgets
  "The configured budgets, or `{}` when the file is missing.

  Missing is not an error: the file is part of the source tree, and a checkout
  without it has no budgets rather than a broken gate."
  []
  (if-let [resource (io/resource budget-file)]
    (edn/read-string (slurp resource))
    {}))

(defn budget-entries
  "The configured budgets as `[[metric target spec] ...]`, for `targets` when
  given.

  A spec is a map with `:limit`, an optional `:mode` (`:fail` or `:warn`) and an
  optional `:compare` (`:at-most`, the default, or `:at-least` for a metric that
  is a floor); the shape is checked by `check-budgets!` rather than here, because
  a malformed entry is something to report and not something to throw out of a
  reader."
  ([budgets] (budget-entries budgets nil))
  ([budgets targets]
   (vec (for [[metric by-target] budgets
              [target spec] by-target
              :when (or (nil? targets) (some #{target} targets))]
          [metric target spec]))))

(defn- spec-mode
  "An entry's mode, defaulting to `:fail`: a budget that says nothing about how
  serious it is is a budget that fails."
  [spec]
  (or (:mode spec) :fail))

(def spec-directions
  "How a limit can compare against a measurement.

  `:at-most` is the default and the common case — allocation, latency, and every
  worst-case-work counter are ceilings, and a number above one is a regression.
  `:at-least` exists for the one metric that is a floor: throughput, where the
  bound is what the target has to keep *up*, not stay under. Without it a
  throughput budget encoded as a ceiling reads as breached on every run that
  passes, which is worse than having no budget at all: it teaches the reader that
  the warning light is always on."
  #{:at-most :at-least})

(defn- spec-direction
  "An entry's comparison direction, defaulting to `:at-most`, or `nil` when the
  entry asks for neither — which is malformed, like a missing `:limit`."
  [spec]
  (let [direction (or (:compare spec) :at-most)]
    (when (spec-directions direction) direction)))

(defn- breach?
  "Whether `value` breaches `limit` under `direction`."
  [direction value limit]
  (if (= :at-least direction)
    (< value limit)
    (> value limit)))

(defn check-budgets!
  "Measure the configured budgets and report pass/warn/fail, separately from the
  semantic tests.

  Arguments: an optional collection of `targets` (`[:js]`) restricts the check to
  those targets, which is how a target suite checks its own budgets and only its
  own; and an optional `source`, the measurements a run took for targets this
  process cannot reach itself. A browser target's numbers come from a browser run
  (`harness.browser/measure-budgets!`) and a `check-budgets!` called without them
  reports that target's budgets as `:no-value` — unsupported, not zero, and a
  failure under `:fail`, because a budget nothing measured is not a budget that
  held.

  The result is a map:

  - `:passed?`    whether no entry failed — a warning does not fail a run;
  - `:checked`    `[[metric target value limit] ...]`, what a sensor measured and
    the limit it met;
  - `:warned`     `[[metric target value limit] ...]`, entries that met a `:warn`
    breach;
  - `:unsupported` `[[metric target reason] ...]` where `reason` is `:unknown-metric`,
    `:no-sensor`, `:no-value`, or `:malformed` — every one of them a failure under
    `:fail`, because a budget nothing measures is not a budget that passed;
  - `:failed`     the unsupported entries whose mode is `:fail`, plus the measured
    breaches;
  - `:detail`     one line for a human.

  With no budgets configured this answers `:passed? true` and says so, which is
  what makes an empty `budgets.edn` a legitimate state rather than a silent one."
  ([] (check-budgets! nil nil))
  ([targets] (check-budgets! targets nil))
  ([targets source]
   (let [budgets (read-budgets)
         entries (budget-entries budgets targets)
         measured
         (mapv (fn [[metric target spec]]
                 (let [mode (spec-mode spec)
                       sensor (get-in sensors [metric target])]
                   (cond
                     (not (budget-metrics metric))
                     {:metric metric :target target :mode mode :reason :unknown-metric}

                     (or (not (map? spec)) (nil? (spec-direction spec)))
                     {:metric metric :target target :mode mode :reason :malformed}

                     (nil? sensor)
                     {:metric metric :target target :mode mode :reason :no-sensor}

                     :else
                     (let [value (sensor target source)]
                       (if (nil? value)
                         {:metric metric :target target :mode mode :reason :no-value}
                         {:metric metric :target target :mode mode
                          :value value :limit (:limit spec)
                          :direction (spec-direction spec)})))))
               entries)
         unsupported (filterv :reason measured)
         read-entries (filterv :value measured)
         breached (filterv (fn [{:keys [value limit direction]}]
                             (and limit (breach? direction value limit)))
                           read-entries)
         met (remove (set breached) read-entries)
         warned (filterv #(= :warn (:mode %)) breached)
         failed (into (filterv #(= :fail (:mode %)) breached)
                      (filterv #(= :fail (:mode %)) unsupported))
         ;; A failure names what happened, in the vocabulary of what it was: a
         ;; measurement that breached says the two numbers, and an entry nothing
         ;; could measure says why.
         failure-row (fn [entry]
                       (if-let [reason (:reason entry)]
                         [(:metric entry) (:target entry) (name reason)]
                         [(:metric entry) (:target entry)
                          (str (:value entry)
                               (if (= :at-least (:direction entry)) " < " " > ")
                               (:limit entry))]))
         summary {:passed? (empty? failed)
                  :checked (mapv (juxt :metric :target :value :limit) met)
                  :warned (mapv (juxt :metric :target :value :limit) warned)
                  :unsupported (mapv (juxt :metric :target :reason) unsupported)
                  :failed (mapv failure-row failed)}]
     (assoc summary
            :detail
            (cond
              (empty? entries)
              (if (seq (read-budgets))
                (str "no budgets for " (or (seq targets) "any target"))
                "no budgets configured")

              (empty? failed)
              (str (count met) " budgets met"
                   (when (seq warned) (str ", " (count warned) " warned")))

              :else
              (str (count failed) " of " (count entries) " budgets failed: "
                   (str/join ", " (map (fn [[metric target reason]]
                                         (str (name metric) "/" (name target) " " reason))
                                       (:failed summary)))))))))
