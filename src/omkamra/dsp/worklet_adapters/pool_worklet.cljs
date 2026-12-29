(ns omkamra.dsp.worklet-adapters.pool-worklet
  "The pool's AudioWorklet runtime (H1).

  An AudioWorklet scope is a module scope: no `document`, no script tags, no
  `importScripts`, and no audio device the page can reach. So where the per-voice
  adapter (`omkamra.dsp.worklet-adapters.js`) is a *hand-written* Squint module
  compiled to standalone source by `omkamra.dsp.harness.worklet`, a pool runtime
  needs the real ClojureScript closure -- the pool, its kernel protocol, the
  interpreter -- and therefore a Shadow ES module (`:target :esm`), serving the
  pool itself rather than a copy of it (D123).

  **What arrives, and how.** The pool's declaration and the artifact's ABI travel
  in `processorOptions.config`, one EDN string read with `cljs.reader/read-string`;
  a compiled kernel is either published on the scope's `globalThis` by a second
  module (JavaScript) or handed over as bytes in `processorOptions.kernelBytes`
  (Wasm). Everything *after* that is the pool's own API, over the node's port:
  notes, parameters, lanes, shared controls, diagnostics, and the P14 lifecycle.

  **Sample-accurate notes, planar (5c).** `note-on`/`note-off`/`all-notes-off` may
  name the absolute frame they belong at. A block is then rendered in sub-blocks
  split at those frames, each voice's state advancing exactly as the frame
  sequence says, so the output does not depend on where the block boundary
  happens to fall. The sub-block is rendered into processor-owned scratch
  *planes*, one per channel, and copied into the callback's own arrays at its
  offset, so nothing on the audio path allocates and no view is built per
  sub-block -- a planar kernel writes one plane per channel, and `pool/render!`
  takes either shape.

  **A lane curve belongs to the block it was published for.** A lane message
  carries the whole curve for the *next* block, and a block split at an event's
  exact frame renders *fragments* of it: the second fragment has to read the
  curve where the first stopped, which is a shift of the region rather than a
  restart. The pool writes a lane region and keeps no copy of a shared or
  per-voice curve (a real-time host writes the region directly), so the runtime
  keeps one: every published curve is copied into a preallocated master, the pool
  is handed shifting views of a working copy, and a curve a split consumed is put
  back at the start of the next block -- which is the pool's own promise that a
  lane is `one real per frame of the next block`. A curve that does not vary
  across the block needs none of that, and is flagged when it is published, so a
  page that sets a lane once and leaves it pays nothing.

  **Audio parameters (D66).** A per-artifact registration shim declares the
  artifact's controls as `parameterDescriptors`, and this runtime applies a
  parameter that actually carries a value as a *pool-wide* value each block:
  `:shared` parameters through `set-shared-parameter!`, `:per-voice` ones through
  `set-voice-parameter!` for every voice. A control that the description does not
  declare as a parameter is not addressable this way -- a pool-wide scalar for a
  per-voice control would silently be one voice's, which is worse than an error.

  **The audio path (P15).** A callback passes the callback's own channel arrays to
  the pool -- one array for a mono kernel, all of them for a planar one -- and
  allocates nothing: every queue, scratch, and control array is built before audio
  starts. The only measurement taken there is an elapsed-time reading, which is a
  number, not an allocation."
  (:require [cljs.reader :as reader]
            [omkamra.dsp.kernels.interpreter :as interpreter-kernels]
            [omkamra.dsp.kernels.js :as js-kernels]
            [omkamra.dsp.kernels.wasm :as wasm-kernels]
            [omkamra.dsp.synth :as synth]
            [omkamra.dsp.synth.pool :as pool]))

(def processor-name
  "The name this runtime's processor registers under.

  A page names it in `new AudioWorkletNode(...)`; it is exported so the page and
  the registration cannot disagree about it."
  "omkamra-dsp-pool")

(def report-interval
  "How many blocks between `report`/`position` messages to the page.

  The audio path reports nothing per block; this is the page's window onto what
  the scope measured. It has to be short: a scope cannot know which block is its
  last, and a page cannot ask for a report once rendering has stopped -- the
  scope's message loop stops with it -- so the report a page reads is whichever
  one arrived before the context ended."
  32)

;; ---------------------------------------------------------------------------
;; The queued-event vocabulary
;; ---------------------------------------------------------------------------

(def event-note-on 0)
(def event-note-off 1)
(def event-all-notes-off 2)

(defn required
  "`value`, or a thrown error naming a missing piece of the processor options.

  A node built without the options the runtime needs must report *why* rather
  than fail where the page cannot see it; the constructor's catch posts it."
  [value message]
  (if value value (throw (js/Error. message))))

(defn- make-kernel
  "The pool's `Kernel` for a parsed `config` and the processor `options`.

  The three arms are the *same* constructors the page host uses (P14), which is
  the point: a pool's kernel is built from the artifact's ABI and the target's
  own module, and where the module comes from is the only thing the scope changes.

  * `:interpreter` needs nothing from the scope beyond the reader that delivered
    its IR -- which is what makes it the runtime's own proof that ClojureScript
    works in a worklet at all;
  * `:js` takes the kernel factory a registration module published on the scope's
    `globalThis`. A worklet module cannot `import()` a blob URL, so publishing to
    the global is the only way a generated module gets in;
  * `:wasm` takes the module's bytes from `processorOptions.kernelBytes` -- a
    `Uint8Array` is structured-cloneable -- and instantiates them here."
  [^js processor-options
   {:keys [target ir abi precision containment kernel-id memory]}]
  (let [opts {:precision precision :containment (or containment :reset)}]
    (case target
      :interpreter
      (interpreter-kernels/interpreter-kernel ir abi opts)

      :js
      (let [factory (aget js/globalThis
                          (required kernel-id
                                    "the config names no JavaScript kernel"))]
        (when-not (fn? factory)
          (synth/fail "no JavaScript kernel is registered under that name"
                      {:kernel-id kernel-id}))
        (js-kernels/js-kernel factory abi opts))

      :wasm
      (wasm-kernels/wasm-kernel
       (js/WebAssembly.Module.
        (required (.-kernelBytes processor-options)
                  "processorOptions.kernelBytes is missing"))
       abi memory opts)

      (synth/fail "this pool worklet has no kernel for that target"
                  {:target target :supported [:interpreter :js :wasm]}))))

;; ---------------------------------------------------------------------------
;; Messages to the page
;; ---------------------------------------------------------------------------

(defn- post!
  "Post a message on the node's port, ignoring a port that is already gone."
  [^js this message]
  (try (.postMessage (.-port this) message) (catch :default _ nil)))

(defn- post-edn!
  "Post a value the page reads with `cljs.reader/read-string`.

  Diagnostics are maps of maps, and a structured clone turns a ClojureScript map
  into a plain object while a keyword either survives as an object or throws --
  so the payload travels as the same EDN text the JVM side of this project
  already speaks."
  [^js this type value]
  (post! this #js {:type type :edn (pr-str value)}))

(defn fail!
  "Post an error to the page and mark the processor dead.

  An exception thrown out of `process` is invisible to the page: the worklet
  reports a bare `processorerror` and the node simply renders silence forever, so
  a fault on the audio path is reported the only way a scope can report it -- on
  the port -- and the node stops (P15's boundary, at the worklet's edge)."
  [^js this error]
  (set! (.-error this) error)
  ;; `ex-data` carries what the message cannot: the pool reports *which* control,
  ;; lane, or voice it refused, and a worklet error the page cannot act on is
  ;; only half a report.
  (post! this #js {:type "error"
                   :message (str (.-message error))
                   :data (when-let [data (ex-data error)] (pr-str data))
                   :stack (when (.-stack error) (str (.-stack error)))})
  nil)

(defn report!
  "Post what the scope measured: blocks, frames, and the render time it spent.

  The time is a `Date.now` difference, and coarse because it has to be: an
  AudioWorklet scope has no `performance` (`performance is not defined` is what a
  `performance.now()` call there throws), so the finest clock the scope has is a
  millisecond one. Grain finer than that has to be taken on the page side --
  around `startRendering()` -- or argued from the mechanism rather than measured.
  A report allocates a message, which is why it happens off the measured window
  rather than inside it."
  [^js this]
  (post! this #js {:type "report"
                   :blocks (.-blocks this)
                   :frames (.-frames this)
                   :renderMsTotal (.-render-ms-total this)
                   :capacity (pool/pool-capacity (.-pool this))
                   ;; The counters and the sounding-voice count are the half of
                   ;; diagnostics a report can afford: a report is off the audio
                   ;; path but still on the audio thread, and a page cannot ask
                   ;; for them once rendering has stopped.
                   :stats (clj->js (pool/pool-stats (.-pool this)))
                   :voices (count (pool/voice-snapshot (.-pool this)))
                   :segments (when (.-debug-segments this) (.-segments this))})
  (post! this #js {:type "position"
                   :frame (.-frame this)
                   :sampleRate (.-sample-rate this)}))

;; ---------------------------------------------------------------------------
;; The event queue
;; ---------------------------------------------------------------------------

(defn- event-kind-code
  "The queue's code for a message type, or nil when it is not a queued event."
  [type]
  (case type
    "note-on" event-note-on
    "note-off" event-note-off
    "all-notes-off" event-all-notes-off
    nil))

(defn- enqueue-event!
  "Buffer one framed event, if there is room.

  A full queue drops the event rather than growing: a scope that allocates on
  ingress is not an audio path, and a page that overruns its budget has already
  lost the timing it was aiming for. `dropped-events` says it happened."
  [^js this kind ^js data]
  (let [count (.-event-count this)]
    (if (< count (.-event-capacity this))
      (do
        (aset (.-event-frames this) count (double (or (.-frame data) 0)))
        (aset (.-event-kinds this) count kind)
        (aset (.-event-notes this) count (long (or (.-note data) 0)))
        (aset (.-event-velocities this) count (double (or (.-velocity data) 1.0)))
        (aset (.-event-channels this) count (long (or (.-channel data) 0)))
        (set! (.-event-count this) (inc count)))
      (set! (.-dropped-events this) (inc (.-dropped-events this))))))

(defn- apply-event!
  "Apply queued event `index` to the pool, now."
  [^js this index]
  (let [voice-pool (.-pool this)
        kind (aget (.-event-kinds this) index)
        note (aget (.-event-notes this) index)
        channel (aget (.-event-channels this) index)]
    (cond
      (== kind event-note-on)
      (pool/note-on! voice-pool note
                     (aget (.-event-velocities this) index) channel)

      (== kind event-note-off)
      (pool/note-off! voice-pool note channel)

      :else
      (pool/all-notes-off! voice-pool))))

(defn- apply-due-events!
  "Apply every queued event at or before `frame`; return the queue's pointer."
  [^js this frame pointer]
  (let [count (.-event-count this)
        frames (.-event-frames this)]
    (loop [pointer (long pointer)]
      (if (and (< pointer count) (<= (aget frames pointer) frame))
        (do (apply-event! this pointer) (recur (inc pointer)))
        pointer))))

(defn- consume-events!
  "Drop the queue's consumed prefix, so a pointer cannot walk to the end and the
  queue cannot fill with events that have already been applied."
  [^js this pointer]
  (when (>= pointer (.-event-count this))
    (set! (.-event-count this) 0)
    (set! (.-event-pointer this) 0)))

;; ---------------------------------------------------------------------------
;; Lanes and parameters
;; ---------------------------------------------------------------------------

(defn- apply-note!
  "Apply one note message to the pool, now.

  An unframed note has already happened by the time its message is handled, which
  is a block boundary; only a *framed* note goes into the queue, because the whole
  point of a frame is that it is not the boundary."
  [^js this kind ^js data]
  (let [voice-pool (.-pool this)
        note (long (or (.-note data) 0))
        channel (long (or (.-channel data) 0))]
    (cond
      (== kind event-note-on)
      (pool/note-on! voice-pool note (double (or (.-velocity data) 1.0)) channel)

      (== kind event-note-off)
      (pool/note-off! voice-pool note channel)

      :else
      (pool/all-notes-off! voice-pool))))

(def lane-capacity
  "How many distinct lanes one runtime will consume.

  A lane is identified by its name, its scope, and the voice or channel that
  scope names, and a page has a handful of them. A fixed budget is what lets
  every array below be preallocated, and preallocation is what makes consuming a
  curve allocation-free; a page that publishes past it has the drop *counted* in
  `status`'s `droppedLanes`, which is a counter rather than a message, because a
  message would allocate on the audio thread."
  16)

(defn- lane-slot
  "The slot holding `key`'s curve, claiming one when `key` is new, or nil when the
  runtime's budget is spent."
  [^js this key]
  (let [slots (.-lane-slots this)
        known (aget slots key)]
    (if (some? known)
      known
      (let [count (.-lane-count this)]
        (when (< count (.-lane-capacity this))
          (aset slots key count)
          (set! (.-lane-count this) (inc count))
          count)))))

(defn- publish-curve!
  "Hand the pool the curve in `slot`, in the scope the page published it in.

  The scope says *whose* curve it is, which is the pool's own question to answer,
  so the message's scope picks the setter rather than a guess here."
  [^js this slot values]
  (let [voice-pool (.-pool this)
        lane (aget (.-lane-names this) slot)]
    (case (aget (.-lane-scopes this) slot)
      "voice" (pool/set-voice-lane! voice-pool (aget (.-lane-indices this) slot)
                                    lane values)
      "channel" (pool/set-channel-lane! voice-pool
                                        (aget (.-lane-channels this) slot)
                                        lane values)
      (pool/set-shared-lane! voice-pool lane values))))

(defn- varying-curve?
  "True when the first `frames` values of `curve` are not all the same.

  A curve that does not vary reads the same wherever a fragment starts, so it is
  neither shifted nor restored -- which is what keeps a page that sets a lane
  once and leaves it from paying anything for a split."
  [^js curve frames]
  (let [first-value (aget curve 0)]
    (loop [index 1]
      (cond
        (>= index frames) false
        (== (aget curve index) first-value) (recur (inc index))
        :else true))))

(defn- remember-lane!
  "Keep a copy of a published curve, and hand the pool the whole of it.

  The copy is what makes a split block's fragments possible: the pool's region
  holds one block's curve at a time and the pool keeps no copy of a shared or
  per-voice curve (a real-time host writes the region directly), so the runtime
  -- the only party holding the curve as a value -- keeps one. What is kept is
  the *master*; the pool is handed the master here, and shifting views of a
  working copy when a block is split."
  [^js this ^js data]
  (let [lane (.-lane data)
        scope (str (or (.-scope data) "shared"))
        index (long (or (.-index data) 0))
        channel (long (or (.-channel data) 0))
        key (str lane "|" scope "|" index "|" channel)]
    (if-some [slot (lane-slot this key)]
      (let [values (.-values data)
            stride (.-lane-stride this)
            ^js master (aget (.-lane-masters this) slot)
            length (min stride (long (or (when values (.-length values)) 0)))]
        (aset (.-lane-names this) slot lane)
        (aset (.-lane-scopes this) slot scope)
        (aset (.-lane-indices this) slot index)
        (aset (.-lane-channels this) slot channel)
        ;; A curve shorter than the block is zero-padded rather than read past
        ;; its end: the pool writes a whole region from whatever it is handed, and
        ;; a value that was never published would be `undefined`, which is NaN in
        ;; a float array.
        (.fill master 0)
        (dotimes [position length]
          (aset master position (double (aget values position))))
        (aset (.-lane-shifted this) slot 0)
        (aset (.-lane-consumed this) slot 0)
        (aset (.-lane-constant this) slot (if (varying-curve? master length) 0 1))
        (publish-curve! this slot master))
      ;; Counted, not posted: a scope that publishes past its lane budget must
      ;; not allocate a message on the audio thread. `status`'s `droppedLanes`
      ;; is where a page learns of it.
      (set! (.-lane-dropped this) (inc (.-lane-dropped this))))))

(defn- restore-lanes!
  "Put every curve a split consumed back at its start, and rewind the shifts.

  A lane is \"one real per frame of the next block\", and a fragment that consumed
  part of a curve leaves the region holding the tail of it; a block rendered whole
  afterwards would read that tail. So a consumed curve is restored before the next
  block -- once, and only when a split really consumed it, which is why a page
  that republishes its curve every block never pays for this."
  [^js this]
  (let [count (.-lane-count this)
        consumed (.-lane-consumed this)]
    (dotimes [slot count]
      (when (pos? (aget consumed slot))
        (aset consumed slot 0)
        (publish-curve! this slot (aget (.-lane-masters this) slot))))
    (.fill (.-lane-shifted this) 0)))

(defn- rebase-lanes!
  "Bring every owned curve up to a fragment starting `offset` frames into its
  block, and hand the pool the shifted curve.

  The first fragment of a block reads the curve a message (or a restore) left at
  the region's start, so the working copy is only built when a *later* fragment
  needs it: it is set from the master once and then shifted by each fragment's
  length, which visits every frame exactly once per block."
  [^js this offset]
  (let [count (.-lane-count this)
        constant (.-lane-constant this)
        working (.-lane-working this)
        shifted (.-lane-shifted this)
        consumed (.-lane-consumed this)]
    (dotimes [slot count]
      (when (zero? (aget constant slot))
        (let [from (long (aget shifted slot))]
          (when (< from offset)
            (let [^js work (aget working slot)]
              (when (zero? from)
                (.set work (aget (.-lane-masters this) slot)))
              (.copyWithin work 0 (- offset from))
              (aset shifted slot offset)
              (aset consumed slot 1)
              (publish-curve! this slot work))))))))

(defn- set-lane-message!
  "Publish a lane the message names, in the scope the message names.

  The curve is the runtime's from here on: a split block may have to consume it,
  and hand the pool fragment by fragment."
  [^js this ^js data]
  (remember-lane! this data))

(defn- set-parameter-message!
  "Publish a parameter the message names.

  The pool knows whether a parameter is `:shared` or `:per-voice` and reports an
  undeclared name; this runtime does not guess, so a page cannot silently write
  one voice where it meant all of them."
  [^js this ^js data]
  (let [voice-pool (.-pool this)
        name (.-name data)
        value (double (.-value data))
        slot (pool/parameter-slot voice-pool name)]
    (if (= :shared (:scope slot))
      (pool/set-shared-parameter! voice-pool name value)
      (pool/set-voice-parameter! voice-pool (long (.-index data)) name value))))

;; ---------------------------------------------------------------------------
;; The message API (5b)
;; ---------------------------------------------------------------------------

(defn handle-message!
  "Handle one message on the node's port.

  Events that name a frame are queued for the render loop to apply at exactly
  that frame; everything else has already happened by the time a block starts and
  is applied here, between blocks.

  Public because the class body is opaque to clj-kondo, and because the message
  table is the runtime's API rather than the class's business."
  [^js this ^js event]
  (let [data (.-data event)
        type (.-type data)
        kind (event-kind-code type)
        ;; A `destroy` clears the pool; every message that would reach it is a
        ;; no-op after that, so a node a page has ended cannot throw from the
        ;; audio thread (2.1). `status` still answers, and says `destroyed`.
        live? (some? (.-pool this))]
    (cond
      ;; A framed note is for the render loop, not for this handler: the whole
      ;; point of the frame is that it is *not* the block boundary.
      (and kind (some? (.-frame data)))
      (when live? (enqueue-event! this kind data))

      ;; An unframed note is due now, which is the block boundary.
      kind
      (when live? (apply-note! this kind data))

      :else
      (case type
        "set-lane" (when live? (set-lane-message! this data))
        "set-parameter" (when live? (set-parameter-message! this data))
        "stats" (when live?
                  (post-edn! this "stats" (pool/pool-stats (.-pool this))))
        "voice-snapshot" (when live?
                           (post-edn! this "voice-snapshot"
                                      (pool/voice-snapshot (.-pool this))))
        "report" (when (and live? (.-ready this)) (report! this))
        ;; Return the pool to its initial state and free every voice, including
        ;; a fused kernel's per-slot partitions (the pool resets through
        ;; `:call-partitions`, so a slot's state goes back to its own start).
        "reset"
        (when live?
          (pool/reset-pool! (.-pool this))
          (set! (.-event-count this) 0)
          (set! (.-event-pointer this) 0)
          ;; The lane bookkeeping is block state, not pool state: a curve a
          ;; split consumed goes back to its block's start -- and
          ;; `restore-lanes!` republishes the *master* before it clears the
          ;; flags, so a curve shifted just before the reset is restored
          ;; rather than skipped (2.2) -- and a value compared against an
          ;; old parameter reading must re-apply, so the parameter memory is
          ;; `NaN` again.
          (when (.-lane-consumed this) (restore-lanes! this))
          (when (.-parameter-values this)
            (.fill (.-parameter-values this) js/NaN))
          (post! this #js {:type "reset"}))
        ;; A page that is done with the node ends it here rather than leaving a
        ;; pool running until the context dies.
        "destroy"
        (when live?
          (pool/destroy-pool! (.-pool this))
          (set! (.-pool this) nil)
          (set! (.-ready this) false)
          (set! (.-destroyed this) true)
          (set! (.-event-count this) 0)
          (set! (.-event-pointer this) 0)
          (post! this #js {:type "destroyed"}))
        ;; Report the *actual* state, not the intended one: a constructor that
        ;; threw leaves `ready` false (P14, bug 3), and a destroyed node is not
        ;; `ready` either -- so `destroyed` outranks it, rather than a cleared
        ;; pool reading as a node that never finished constructing.
        ;; `queuedEvents` is what lets a page *know* its timeline is in the scope
        ;; before it starts rendering: an offline render begins on the first
        ;; block, and a message that arrives after that has missed it.
        "status"
        (post! this #js {:type (cond (.-error this) "error"
                                     (.-destroyed this) "destroyed"
                                     (.-ready this) "ready"
                                     :else "pending")
                         :message (when (.-error this)
                                    (.-message (.-error this)))
                         :processor processor-name
                         :channels (.-channels this)
                         :sampleRate (.-sample-rate this)
                         :queuedEvents (.-event-count this)
                         :droppedEvents (.-dropped-events this)
                         ;; The lane curves this runtime owns, by name and in
                         ;; the order they were published, plus any a budget
                         ;; refused: a page can see what it has been given. A node
                         ;; whose constructor threw has none of this set, so the
                         ;; *status* must not dereference it -- the error report
                         ;; is exactly when the page needs an answer.
                         :lanes (if (.-lane-names this)
                                  (.slice (.-lane-names this) 0 (.-lane-count this))
                                  #js [])
                         :droppedLanes (or (.-lane-dropped this) 0)
                         ;; Which controls an AudioParam can drive, and in what
                         ;; scope: a control the description does not declare as a
                         ;; parameter is listed as unknown instead of being
                         ;; applied to one voice, because a pool-wide scalar for a
                         ;; per-voice control would be a silent lie.
                         :parameters (clj->js (.-parameter-report this))})
        ;; The page transfers one end of a MessageChannel here; the scope holds
        ;; the other, which is how a producer that is not the page itself -- a
        ;; worker tracking its own clock -- delivers events.
        "connect"
        (let [port (aget (.-ports event) 0)]
          (set! (.-onmessage port) (fn [message] (handle-message! this message)))
          (set! (.-event-port this) port))

        (post! this #js {:type "error"
                         :message (str "unknown message type " (pr-str type))})))))

;; ---------------------------------------------------------------------------
;; The audio path
;; ---------------------------------------------------------------------------

(defn count-block!
  "Account for one rendered block, and -- only in diagnostic mode -- report.

  Kept out of the render functions so the measured window is the pool's render
  and nothing else. The counters are primitives updated in place, so a block
  allocates nothing; the periodic `report!` allocates a message, so it runs only
  when the page asked for diagnostics (`debugReports`) and never on a default
  node's audio path. Everything `report!` carries is still available on demand
  through the `report`/`stats`/`voice-snapshot` messages, which a page sends at a
  suspend frame ([`TRAPS.md`](../../../TRAPS.md) `T31`)."
  [^js this frames]
  (let [blocks (inc (.-blocks this))]
    (set! (.-blocks this) blocks)
    (set! (.-frames this) (+ (.-frames this) frames))
    (when (and (.-debug-reports this)
               (zero? (mod blocks report-interval)))
      (report! this))))

(defn- apply-parameters!
  "Apply every AudioParam that carries a value, once per block.

  A parameter is a *pool-wide* value here: a `:shared` one through
  `set-shared-parameter!`, a `:per-voice` one through `set-voice-parameter!` for every
  voice. A control the description does not declare as a parameter is collected
  in `unknown-parameters` and reported in the `status` message rather than
  applied: a per-voice control has no pool-wide meaning, and writing it for one
  voice would be a silent lie.

  Only a *changed* value is applied. Comparing against the previous value costs a
  comparison and saves walking the pool every block for a value that has not
  moved, which is what a k-rate parameter does most of the time. The previous
  values start as NaN, so the first block always applies."
  [^js this parameters]
  (if (nil? parameters)
    nil
    (let [voice-pool (.-pool this)
          names (.-parameter-names this)
          applied (.-parameter-values this)
          capacity (pool/pool-capacity voice-pool)]
      (dotimes [index (.-length names)]
        (let [name (aget names index)
              values (aget parameters name)]
          (when (and values (pos? (.-length values)))
            ;; The pool is the authority on what a parameter *is*, and on its
            ;; scope: asking it here, rather than remembering what it said when
            ;; the pool was built, is one source of truth and cannot ask it a name
            ;; it would refuse. A control the description does not declare is
            ;; skipped, and `parameter-report` says so on `status`.
            (when-some [slot (pool/parameter-slot voice-pool name)]
              (let [value (double (aget values 0))]
                (when (not= value (aget applied index))
                  (aset applied index value)
                  (if (= :shared (:scope slot))
                    (pool/set-shared-parameter! voice-pool name value)
                    (dotimes [voice capacity]
                      (pool/set-voice-parameter! voice-pool voice name value))))))))))))

(defn- render-whole!
  "Render the whole block into the callback's own arrays, applying every event
  due at its start.

  A planar block needs no scratch: the callback's own channel arrays *are* the
  block the pool's kernel writes, which is what the per-voice adapter does too."
  [^js this output-channels frames base]
  (let [pool-channels (min (.-channels this) (.-length output-channels))
        output (if (= 1 pool-channels)
                 (aget output-channels 0)
                 output-channels)]
    (set! (.-event-pointer this)
          (apply-due-events! this base (.-event-pointer this)))
    (consume-events! this (.-event-pointer this))
    (pool/render! (.-pool this) output frames (.-sample-rate this))))

(defn- render-split!
  "Render a block in sub-blocks split at the queued events' exact frames.

  Each sub-block is rendered into the processor's own scratch *planes* -- one per
  channel, because a planar kernel writes one plane per channel while a mono one
  writes the array itself -- and copied into the callback's own arrays at its
  intra-block offset, so no view and no buffer is allocated per sub-block. Every
  event at or before the current frame is applied *before* the sub-block that
  starts there, which is what makes a note-on at frame `k` sound from frame `k`
  rather than from the next boundary; and every lane curve is brought up to the
  fragment's own offset, because a curve is per block and a fragment is part of
  one."
  [^js this output-channels frames base]
  (let [channels (min (.-channels this) (.-length output-channels))
        planes (.-scratch-planes this)
        target (if (= 1 channels) (aget planes 0) planes)
        end (+ base frames)
        voice-pool (.-pool this)
        sample-rate (.-sample-rate this)]
    (loop [frame base
           pointer (.-event-pointer this)]
      (if (>= frame end)
        (do (set! (.-event-pointer this) pointer)
            (consume-events! this pointer))
        (let [pointer (apply-due-events! this frame pointer)
              next-frame (if (and (< pointer (.-event-count this))
                                  (< (aget (.-event-frames this) pointer) end))
                           (aget (.-event-frames this) pointer)
                           end)
              length (- next-frame frame)
              offset (- frame base)]
          (when (pos? offset)
            (rebase-lanes! this offset))
          (when (.-debug-segments this)
            (.push (.-segments this) #js [frame length]))
          (pool/render! voice-pool target length sample-rate)
          (dotimes [channel channels]
            (let [plane (aget planes channel)
                  out (aget output-channels channel)]
              (dotimes [index length]
                (aset out (+ offset index) (aget plane index)))))
          ;; The loop must advance. A zero-length segment is unreachable while
          ;; the event rule applies every event at or before its own frame -- an
          ;; event at the current frame is applied before the segment starts --
          ;; but a rule that refused one would leave `next-frame` equal to
          ;; `frame` and send the audio thread round this loop forever, which on
          ;; a worklet's rendering thread is a node that never returns rather
          ;; than a wrong sample. Defence in depth: end the block instead.
          (recur (if (> next-frame frame) next-frame end) pointer))))))

(defn render-block!
  "One audio callback's work, with no error boundary of its own.

  Parameters are applied once per block, before any event of it: an AudioParam is
  a k-rate value, and an event that names a frame is a note. Lane curves are
  restored once per block for the same reason: a curve is per block, and a
  fragment of a split one consumed part of it."
  [^js this outputs parameters]
  (let [output-channels (aget outputs 0)]
    (if-not output-channels
      true
      (let [channel-count (.-length output-channels)
            frames (if (pos? channel-count)
                     (.-length (aget output-channels 0))
                     0)
            voice-pool (.-pool this)
            pool-channels (min (.-channels this) channel-count)
            base js/currentFrame]
        ;; Only with a pool: a `destroy` message clears it, and the node's
        ;; remaining blocks are silence rather than an error -- so neither
        ;; `apply-parameters!` (which dereferences the pool) nor a lane restore
        ;; may run without one.
        (when voice-pool
          (apply-parameters! this parameters)
          (restore-lanes! this))
        (cond
          (or (not voice-pool) (zero? pool-channels) (zero? frames))
          (do (dotimes [channel channel-count]
                (.fill (aget output-channels channel) 0))
              true)

          ;; A block holding any queued event is split at the events' exact
          ;; frames, whatever the channel count: each sub-block is rendered into
          ;; one scratch plane per channel and copied into the callback's own
          ;; arrays.
          (pos? (.-event-count this))
          (do (render-split! this output-channels frames base)
              (set! (.-frame this) (+ base frames))
              (dotimes [channel (- channel-count pool-channels)]
                (.fill (aget output-channels (+ pool-channels channel)) 0))
              (count-block! this frames)
              true)

          :else
          (do (render-whole! this output-channels frames base)
              (set! (.-frame this) (+ base frames))
              (dotimes [channel (- channel-count pool-channels)]
                (.fill (aget output-channels (+ pool-channels channel)) 0))
              (count-block! this frames)
              true))))))

(defn process!
  "Render one audio callback.

  Returns true, because a pool's lifetime is the node's: voices are freed by the
  pool, never by ending the processor. A fault is reported and the node is ended,
  rather than leaving the page with silence and no reason for it."
  [^js this _inputs outputs parameters]
  (if (.-error this)
    false
    (try
      ;; The scope's finest clock is a millisecond one (T19), so this is a coarse
      ;; reading taken around the whole block: it says what a block costs, not
      ;; where in the block the time went.
      (let [started (js/Date.now)]
        (render-block! this outputs parameters)
        (set! (.-render-ms-total this)
              (+ (.-render-ms-total this) (- (js/Date.now) started)))
        ;; `process` must return exactly `true` to keep the node alive: a scope
        ;; deactivates it for anything else, and a `set!`'s value is a number.
        true)
      (catch :default error
        (fail! this error)
        false))))

(defn set-up!
  "Parse the processor options, build the pool, and wire the processor's fields.

  Public because the class body is opaque to clj-kondo, and because writing the
  parsing out here keeps the class to what only a class can express."
  [^js this ^js options]
  ;; Install the port handler *before* parsing: a constructor that throws must
  ;; still answer a `status` (with "error") rather than going silent, and the
  ;; class constructor's catch cannot install it after `set-up!` throws.
  (set! (.-onmessage (.-port this)) (fn [event] (handle-message! this event)))
  (let [processor-options (or (.-processorOptions options) #js {})
        text (required (aget processor-options "config")
                       "processorOptions.config is missing")
        config (reader/read-string text)
        abi (:abi config)
        precision (or (:precision config)
                      (get-in abi [:physical-type :precision]))
        _ (when-not (= :f32 precision)
            (synth/fail (str "a pool worklet renders into Web Audio's 32-bit"
                             " output, so its artifact must be :f32")
                        {:precision precision}))
        channels (long (get-in abi [:channels :count] 1))
        max-block-frames (long (or (.-maxBlockFrames processor-options) 128))
        event-capacity (long (or (.-eventCapacity processor-options) 1024))
        kernel (make-kernel processor-options config)
        voice-pool (pool/voice-pool (:runtime config) kernel)
        control-names (mapv (comp str :name) (:controls abi))
        parameter-names (js/Array. (count control-names))
        parameter-values (js/Float64Array. (count control-names))
        unknown (volatile! [])]
    (dotimes [index (count control-names)]
      (let [name (nth control-names index)
            slot (pool/parameter-slot voice-pool name)]
        (aset parameter-names index name)
        (aset parameter-values index js/NaN)
        (when-not slot (vswap! unknown conj name))))
    (set! (.-pool this) voice-pool)
    (set! (.-channels this) channels)
    (set! (.-sample-rate this) js/sampleRate)
    (set! (.-max-block-frames this) max-block-frames)
    ;; The sub-block scratch, and with it the promise that a split block
    ;; allocates nothing: one plane per channel, reused by every sub-block of
    ;; every block.
    (set! (.-scratch-planes this)
          (let [planes (js/Array. channels)]
            (dotimes [channel channels]
              (aset planes channel (js/Float32Array. max-block-frames)))
            planes))
    ;; The lane curves this runtime owns, and may have to consume (5c): a master
    ;; per published lane, a working copy the pool is handed shifting views of,
    ;; and the bookkeeping that says how far into its block a curve has been
    ;; consumed. All of it is preallocated, so consuming a curve allocates
    ;; nothing on the audio path; `lane-capacity` is the one limit.
    ;;
    ;; The arrays are one *slice* long, not one block: a lane region is sliced by
    ;; the artifact's own `:lane-stride`, and `write-region!` writes as much of a
    ;; slice as it is handed -- so a whole slice is what makes the region exactly
    ;; the curve the page published, tail included.
    (set! (.-lane-capacity this) lane-capacity)
    (set! (.-lane-count this) 0)
    (set! (.-lane-dropped this) 0)
    (set! (.-lane-slots this) (js-obj))
    (set! (.-lane-names this) (js/Array. lane-capacity))
    (set! (.-lane-scopes this) (js/Array. lane-capacity))
    (set! (.-lane-indices this) (js/Int32Array. lane-capacity))
    (set! (.-lane-channels this) (js/Int32Array. lane-capacity))
    (set! (.-lane-masters this) (js/Array. lane-capacity))
    (set! (.-lane-working this) (js/Array. lane-capacity))
    (set! (.-lane-shifted this) (js/Int32Array. lane-capacity))
    (set! (.-lane-consumed this) (js/Uint8Array. lane-capacity))
    (set! (.-lane-constant this) (js/Uint8Array. lane-capacity))
    (set! (.-lane-stride this)
          (long (or (:lane-stride (:runtime config)) max-block-frames)))
    (dotimes [slot lane-capacity]
      (aset (.-lane-masters this) slot (js/Float32Array. (.-lane-stride this)))
      (aset (.-lane-working this) slot (js/Float32Array. (.-lane-stride this))))
    (set! (.-parameter-names this) parameter-names)
    (set! (.-parameter-values this) parameter-values)
    (set! (.-unknown-parameters this) @unknown)
    (set! (.-parameter-report this)
          (into {} (map (clojure.core/fn [name]
                          [name (if-let [slot (pool/parameter-slot voice-pool name)]
                                  (pr-str slot)
                                  :unknown)])
                        control-names)))
    (set! (.-event-capacity this) event-capacity)
    (set! (.-event-frames this) (js/Float64Array. event-capacity))
    (set! (.-event-kinds this) (js/Int32Array. event-capacity))
    (set! (.-event-notes this) (js/Int32Array. event-capacity))
    (set! (.-event-velocities this) (js/Float64Array. event-capacity))
    (set! (.-event-channels this) (js/Int32Array. event-capacity))
    (set! (.-event-count this) 0)
    (set! (.-event-pointer this) 0)
    (set! (.-dropped-events this) 0)
    ;; A diagnostic mode, off unless a page asks for it: the exact segmentation
    ;; of every block, which is the one thing a render cannot be read backwards
    ;; from when a sample lands a few frames early. It allocates, so it is not
    ;; something the audio path does by default.
    (set! (.-debug-segments this) (boolean (aget processor-options "debugSegments")))
    ;; The periodic report allocates a message, so it is opt-in too: a default
    ;; node's audio path updates counters only.
    (set! (.-debug-reports this) (boolean (aget processor-options "debugReports")))
    (set! (.-segments this) (js/Array.))
    (set! (.-frame this) 0)
    (set! (.-blocks this) 0)
    (set! (.-frames this) 0)
    (set! (.-render-ms-total this) 0)
    (set! (.-ready this) true)
    voice-pool))

(def PoolProcessor
  "The processor class an AudioWorklet scope instantiates for this runtime.

  Built by `js*` because a class with a native superclass is the one thing
  ClojureScript cannot express; everything it does is a call into the functions
  above, which stay readable and lintable. A constructor that throws is otherwise
  invisible -- the worklet reports a bare `processorerror` and the page sees a
  node that never answers -- so the catch posts the reason.

  `js*`'s `~{}` splices the *source* name of a local, not the name the compiler
  emits (`set-up` would splice as `set-up`, two identifiers and a minus sign to
  JavaScript -- `TRAPS.md` `T18`), so the locals are spelled as the identifiers
  the splice has to be."
  ;; The splice names these two locals, which clj-kondo cannot see into.
  #_{:clj-kondo/ignore [:unused-binding]}
  (let [setUp set-up!
        runProcess process!]
    (js* "(class extends AudioWorkletProcessor {
             constructor(options) {
               super();
               try { ~{setUp}(this, options); }
               catch (e) {
                 this.error = e;
                 try {
                   this.port.postMessage({type: 'error',
                     message: String(e && e.message ? e.message : e),
                     stack: e && e.stack ? String(e.stack) : null});
                 } catch (ignored) {}
               }
             }
             process(inputs, outputs, parameters) {
               if (this.error) return false;
               return ~{runProcess}(this, inputs, outputs, parameters);
             }
           })")))

;; Registered at load, which is what `audioWorklet.addModule` is for. Guarded so
;; the same namespace can be loaded in a page -- where `AudioWorkletProcessor`
;; does not exist -- for a differential check against the page host.
;;
;; The class is also *published*, not only registered: a page that wants
;; AudioWorklet parameters declares them with a per-artifact shim that subclasses
;; this one and registers the subclass, exactly as the per-voice adapters work
;; (P14, D66). A pool has no per-slot interface to describe, so the parameters it
;; can offer are the base artifact's controls, applied pool-wide.
(aset js/globalThis "__omkamraDspPoolProcessor" PoolProcessor)

(when (and (exists? js/AudioWorkletProcessor) (exists? js/registerProcessor))
  (js/registerProcessor processor-name PoolProcessor))
