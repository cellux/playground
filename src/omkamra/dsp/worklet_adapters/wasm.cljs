(ns omkamra.dsp.worklet-adapters.wasm
  (:require [squint.defclass :refer [defclass]]))

;; The Wasm base worklet processor (P14).
;;
;; A page loads this module with `audioWorklet.addModule`, then loads a
;; per-artifact registration shim that subclasses
;; `globalThis.__omkamraDspWasmProcessor`, supplies `static get
;; parameterDescriptors()`, and calls `registerProcessor`. The assembled module
;; bytes arrive in `processorOptions.wasmBytes`, so this module imports nothing.
;;
;; The audio path's contract (P15): `process()` allocates nothing per callback
;; -- no `subarray`, no closure, no map -- and takes no lock and does no I/O,
;; because it runs on the audio thread. The closed IR grammar gives the kernel
;; the same guarantee, so the adapter's whole job on the hot path is to pass the
;; callback's own arrays through and stay inside it.

;; Public because the class body is opaque to clj-kondo: it is called only from
;; the processor's constructor.
(defn required
  "`value`, or a thrown error naming a missing piece of ABI metadata."
  [value message]
  (if value value (throw (js/Error. message))))

;; A Wasm kernel is the one host that does not receive its block: `process` takes
;; the byte offsets of its input and output regions, and writes channel `c` at
;; `offset + c * channel-stride` in its own linear memory. So the adapter calls
;; the kernel **once** for the whole block (D40 — the kernel indexes its own
;; channels), then copies each channel out of memory into the array the callback
;; hands over. That copy is the whole of the boundary here.
;;
;; The kernel's shape comes from processor options: `channels` is the width it
;; writes, and `inputChannels` is 0 for a generator, which is what a voice is
;; (D23), so the process signature is `(output, frames, sampleRate, ...controls)`
;; rather than `(input, output, frames, sampleRate, ...controls)`.
;;
;; Element indices rather than byte offsets index the memory view (the module's
;; ABI is validated to be aligned), and the views are kept, so a block allocates
;; nothing.

(defn handle-message!
  "Handle one message on the node's port.

  Public because the class body is opaque to clj-kondo. The handler is installed
  *before* the options are parsed, so a node whose construction fails still
  answers a `status` -- with `error` -- rather than going silent (follow-up 1.6),
  exactly as `worklet_adapters/js.cljs` does (`D137`)."
  [this event]
  (let [message (.-data event)
        type (aget message "type")]
    (cond
      (= "status" type)
      (.postMessage (.-port this)
                    #js {:type (cond (.-error this) "error"
                                     (.-ready this) "ready"
                                     :else "pending")
                         :message (when (.-error this)
                                    (.-message (.-error this)))})
      ;; `reset`/`init` before the module is usable are *ignored*, not refused:
      ;; a node that is still instantiating (or whose metadata never validated)
      ;; has no state to reset, and a page learns that from `status`, which is
      ;; the message that answers readiness. Dropping here also matches the
      ;; JavaScript adapter's post-`destroy` no-op (1.5).
      (= "reset" type)
      (when (.-ready this)
        (.call (.-reset-fn this) nil)
        (.postMessage (.-port this) #js {:type "reset"}))
      (= "init" type)
      (when (.-ready this)
        (.call (.-init-fn this) nil)
        (.postMessage (.-port this) #js {:type "init"})))))

(defn- invalid-config!
  "Report the adapter's own invalid-metadata error and mark the node dead.

  Setting `error` is the half that matters: without it a node whose Wasm module
  or ABI metadata never validated answers `status` with `pending` forever."
  [this message]
  (let [error (js/Error. message)]
    (set! (.-error this) error)
    (.postMessage (.-port this) #js {:type "error" :message message})
    nil))

(defn set-up!
  "Parse the processor options, validate them, and instantiate the module.

  Validation happens *before* `WebAssembly.instantiate`, so a node with metadata
  that cannot describe a module reports it rather than instantiating bytes it
  already knows are unusable. Public because the class body is opaque to
  clj-kondo."
  [this options]
  (set! (.-onmessage (.-port this)) (fn [event] (handle-message! this event)))
  (set! (.-ready this) false)
  (set! (.-instance this) nil)
  (set! (.-memory-view this) nil)
  (set! (.-memory-buffer this) nil)
  (let [processor-options (or (.-processorOptions options) #js {})
        wasm-bytes (required (aget processor-options "wasmBytes")
                             "processorOptions.wasmBytes is missing")
        element-bytes (or (aget processor-options "elementBytes") 4)
        element-type (or (aget processor-options "elementType") "f32")
        channels (or (aget processor-options "channels") 1)
        input-channels (or (aget processor-options "inputChannels") 1)
        input-offset (or (aget processor-options "inputOffset") 0)
        output-offset (or (aget processor-options "outputOffset") 0)
        channel-stride (required (aget processor-options "channelStride")
                                 "processorOptions.channelStride is missing")
        frame-capacity (or (aget processor-options "frameCapacity") 0)
        control-names (required (aget processor-options "controlNames")
                                "processorOptions.controlNames is missing")
        control-defaults (required (aget processor-options "controlDefaults")
                                   "processorOptions.controlDefaults is missing")
        aligned? (and (= 0 (mod input-offset element-bytes))
                      (= 0 (mod output-offset element-bytes))
                      (= 0 (mod channel-stride element-bytes)))
        ;; The input region is only as wide as the kernel's *input* width. A
        ;; generator has none (so it contributes no bytes), and a kernel with
        ;; more inputs than outputs would be under-sized by `(dec channels)`
        ;; (1.5).
        required-bytes (max (+ output-offset
                               (* (max 0 (dec channels)) channel-stride)
                               (* frame-capacity element-bytes))
                            (if (pos? input-channels)
                              (+ input-offset
                                 (* (max 0 (dec input-channels)) channel-stride)
                                 (* frame-capacity element-bytes))
                              0))
        control-offset (+ 3 (if (pos? input-channels) 1 0))]
    (set! (.-channels this) channels)
    (set! (.-input-channels this) input-channels)
    (set! (.-element-bytes this) element-bytes)
    (set! (.-element-type this) element-type)
    (set! (.-input-offset this) input-offset)
    (set! (.-output-offset this) output-offset)
    (set! (.-channel-stride this) channel-stride)
    (set! (.-frame-capacity this) frame-capacity)
    (set! (.-required-bytes this) required-bytes)
    (set! (.-valid-config this)
          (and (pos? channels)
               (not (neg? input-channels))
               (pos? element-bytes)
               (pos? channel-stride)
               (pos? frame-capacity)
               aligned?
               wasm-bytes))
    (set! (.-control-names this) control-names)
    (set! (.-control-defaults this) control-defaults)
    (set! (.-control-offset this) control-offset)
    ;; Reuse this array for the positional Wasm ABI.
    (set! (.-process-args this)
          (js/Array. (+ control-offset (.-length control-names))))
    (if-not (.-valid-config this)
      (invalid-config! this "invalid Wasm ABI metadata")
      (-> (js/WebAssembly.instantiate wasm-bytes)
          (.then
           (fn [result]
             (let [instance (.-instance result)
                   exports (.-exports instance)
                   memory (aget exports "memory")
                   process-fn (aget exports "process")
                   init-fn (aget exports "init")
                   reset-fn (aget exports "reset")
                   usable? (and memory process-fn init-fn reset-fn
                                (.-valid-config this)
                                (>= (.-byteLength (.-buffer memory))
                                    (.-required-bytes this)))]
               (if usable?
                 (do
                   (set! (.-instance this) instance)
                   (set! (.-memory this) memory)
                   (set! (.-memory-view this)
                         (if (= "f64" element-type)
                           (js/Float64Array. (.-buffer memory))
                           (js/Float32Array. (.-buffer memory))))
                   (set! (.-memory-buffer this) (.-buffer memory))
                   (set! (.-process-fn this) process-fn)
                   (set! (.-init-fn this) init-fn)
                   (set! (.-reset-fn this) reset-fn)
                   (.call init-fn nil)
                   (set! (.-ready this) true)
                   (.postMessage (.-port this) #js {:type "ready"}))
                 (invalid-config! this "invalid Wasm memory or ABI metadata")))))
          (.catch
           (fn [error]
             (set! (.-error this) error)
             (.postMessage (.-port this)
                           #js {:type "error"
                                :message (.-message error)})))))))

;; The hot loops call these, rather than binding a `let` inside a `dotimes`.
;; Squint compiles such a `let` to an immediately-invoked arrow, and whether V8
;; can elide that closure is exactly the engine's escape analysis -- a per-block
;; allocation the runtime zero-allocation check then measures and a browser
;; upgrade can turn on or off. A named function call allocates no closure, so
;; keeping the loops `let`-free removes the knob the engine was turning.
(defn store-control!
  "Write one control's value into the reused `process-args` array.

  Nested `if` rather than `and`: Squint expands `and` to an `if`/`let` it wraps
  in an immediately-invoked arrow, so the `and` was a closure per control per
  block. A bare `if` in expression position compiles to a ternary."
  [process-args index parameters name default]
  (aset process-args index
        (if (aget parameters name)
          (if (pos? (.-length (aget parameters name)))
            (aget (aget parameters name) 0)
            default)
          default)))

(defn copy-input-channel!
  "Copy one input channel into the kernel's linear-memory input region."
  [view source channel frames input-index stride-index]
  (dotimes [frame frames]
    (aset view (+ input-index (* channel stride-index) frame)
          (aget source frame))))

(defn copy-output-channel!
  "Copy one kernel-written channel out of linear memory into `target`."
  [view target base frames]
  (dotimes [frame frames]
    (aset target frame (aget view (+ base frame)))))

(defclass DSPWasmProcessor
  (extends AudioWorkletProcessor)
  (constructor [this options]
               (super)
               ;; `set-up!` installs the handler first and parses in a boundary
               ;; of its own; the catch here only covers a throw from before that
               ;; boundary (or from the handler installation itself).
               (try
                 (set-up! this options)
                 (catch :default error
                   (set! (.-error this) error)
                   (try
                     (.postMessage (.-port this)
                                   #js {:type "error"
                                        :message (str "processor options: "
                                                      (.-message error))})
                     (catch :default _ nil)))))
  Object
  (process [this inputs outputs parameters]
           (let [input-channels (aget inputs 0)
                 output-channels (aget outputs 0)]
             (if-not output-channels
               true
               (let [output-count (.-length output-channels)
                     frames (if (pos? output-count)
                              (.-length (aget output-channels 0))
                              0)
                     input-wanted (.-input-channels this)
                     input-count (if input-channels (.-length input-channels) 0)
                     ;; A kernel writes its own width, and never more channels
                     ;; than the callback has.
                     channels (min (.-channels this) output-count)]
                 (if (or (not (.-ready this))
                         (not (.-valid-config this))
                         (zero? channels)
                         (and (pos? input-wanted) (zero? input-count))
                         (> frames (.-frame-capacity this)))
                   (do
                     (dotimes [channel output-count]
                       (.fill (aget output-channels channel) 0))
                     true)
                   (let [memory (.-memory this)
                         memory-buffer (.-buffer memory)]
                     ;; A growing module replaces its buffer; re-view it when
                     ;; that happens rather than per block.
                     (when (not= memory-buffer (.-memory-buffer this))
                       (set! (.-memory-view this)
                             (if (= "f64" (.-element-type this))
                               (js/Float64Array. memory-buffer)
                               (js/Float32Array. memory-buffer)))
                       (set! (.-memory-buffer this) memory-buffer))
                     (let [view (.-memory-view this)
                           width (.-element-bytes this)
                           input-index (/ (.-input-offset this) width)
                           output-index (/ (.-output-offset this) width)
                           stride-index (/ (.-channel-stride this) width)
                           process-args (.-process-args this)
                           control-names (.-control-names this)
                           control-defaults (.-control-defaults this)
                           control-offset (.-control-offset this)]
                       (dotimes [control (.-length control-names)]
                         (store-control! process-args (+ control-offset control)
                                         parameters (aget control-names control)
                                         (aget control-defaults control)))
                       ;; Write the input the kernel reads, up-mixing by
                       ;; repeating the last supplied channel when the kernel
                       ;; declares more than the graph connected.
                       (when (pos? input-wanted)
                         (dotimes [channel input-wanted]
                           (copy-input-channel!
                            view
                            (aget input-channels (min channel (dec input-count)))
                            channel frames input-index stride-index)))
                       ;; One call for the whole block (D40): the kernel writes
                       ;; every channel itself.
                       (if (pos? input-wanted)
                         (do
                           (aset process-args 0 (.-input-offset this))
                           (aset process-args 1 (.-output-offset this))
                           (aset process-args 2 frames)
                           (aset process-args 3 sampleRate))
                         (do
                           (aset process-args 0 (.-output-offset this))
                           (aset process-args 1 frames)
                           (aset process-args 2 sampleRate)))
                       (.apply (.-process-fn this) nil process-args)
                       ;; Copy each channel the kernel wrote back out, and
                       ;; silence the ones it did not.
                       (dotimes [channel channels]
                         (copy-output-channel!
                          view (aget output-channels channel)
                          (+ output-index (* channel stride-index)) frames))
                       (dotimes [channel (max 0 (- output-count channels))]
                         (.fill (aget output-channels (+ channels channel)) 0))
                       true))))))))

;; The base class is published, not registered: a per-artifact shim subclasses it
;; with the artifact's `parameterDescriptors` and registers the subclass (P14).
(aset js/globalThis "__omkamraDspWasmProcessor" DSPWasmProcessor)
