(ns omkamra.dsp.worklet-adapters.js
  (:require [squint.defclass :refer [defclass]]))

;; The JavaScript base worklet processor (P14).
;;
;; A page loads this module with `audioWorklet.addModule`, then loads a
;; per-artifact registration shim that subclasses `globalThis.__omkamraDspJsProcessor`,
;; supplies `static get parameterDescriptors()`, and calls `registerProcessor`.
;; The kernel itself is registered on `globalThis` by that shim and named by
;; `kernelId` in the processor options, so this module imports nothing: a worklet
;; blob module cannot resolve a root-relative import.
;;
;; The adapter owns the boundary between an audio callback and a generated
;; kernel, and the two disagree about blocks in exactly one way: a callback hands
;; over an array of channel arrays (`outputs[0]`), while a kernel indexes the
;; channels it was compiled for (`output[1][frame]`, or `output[frame]` for a
;; mono kernel). So the adapter passes the callback's own arrays straight
;; through: one channel array for a mono kernel, all of them otherwise.
;;
;; **Timestamped events (M1).** When the page connects a `MessagePort` and posts
;; `{frame, name, value}` events, the adapter buffers them in a preallocated
;; typed array and, for a mono kernel, renders each block in sub-blocks split at
;; the event frames, applying each control value at its exact frame.
;;
;; The audio path's contract (P15): `process()` allocates nothing per callback
;; -- no `subarray`, no closure, no map -- and takes no lock and does no I/O,
;; because it runs on the audio thread. The closed IR grammar gives the kernel
;; the same guarantee, so the adapter's whole job on the hot path is to pass the
;; callback's own arrays through and stay inside it.

(defn required
  "`value`, or a thrown error naming a missing piece of ABI metadata.

  A node built without the metadata the kernel needs must report *why* rather
  than fail somewhere the page cannot see; the constructor's catch posts it."
  [value message]
  (if value value (throw (js/Error. message))))

(defn- enqueue-event!
  "Buffer one `{frame, name, value}` event, if it names a known control and the
  preallocated buffer has room."
  [this data]
  (let [count (.-event-count this)
        control (aget (.-control-index this) (.-name data))]
    (when (and (number? control) (< count (.-event-capacity this)))
      (aset (.-event-frames this) count (.-frame data))
      (aset (.-event-controls this) count control)
      (aset (.-event-values this) count (.-value data))
      (set! (.-event-count this) (inc count)))))

(defn handle-event!
  "Handle a message on the connected event port.

  Public because the class body is opaque to clj-kondo; it is called only from
  the processor's constructor."
  [this data]
  (if (= "events-done" (.-type data))
    (do (set! (.-events-ready this) true)
        (.postMessage (.-port this) #js {:type "events-ready"}))
    (enqueue-event! this data)))

(defn handle-message!
  "Handle one message on the node's port.

  Public because the class body is opaque to clj-kondo. Installing it *before*
  the processor options are parsed is what makes the constructor's catch
  observable: a node whose options are bad has a handler in place and answers a
  `status` with the *actual* state -- `error` -- rather than going silent
  (CURRENT_STATUS bug 3)."
  [this event]
  (let [data (.-data event)]
    (cond
      ;; Report the *actual* state: a constructor that threw leaves `ready` false
      ;; and `error` set, so an unconditional "ready" would hide the failure.
      (= "status" (.-type data))
      (.postMessage (.-port this)
                    #js {:type (cond (.-error this) "error"
                                     (.-ready this) "ready"
                                     :else "pending")
                         :message (when (.-error this)
                                    (.-message (.-error this)))})

      ;; Clear the latched event set and the ingress queue, and reseed the
      ;; kernel's state, so a reset really returns the processor to its initial
      ;; state.
      (= "reset" (.-type data))
      (do (set! (.-event-count this) 0)
          (set! (.-event-pointer this) 0)
          (when (.-event-set this)
            (.fill (.-event-set this) 0))
          (let [kernel (.-kernel this)
                reset (when kernel (.-reset kernel))]
            (when reset (.call reset kernel)))
          (.postMessage (.-port this) #js {:type "reset"}))

      ;; The page transfers one end of a MessageChannel here; the worker holds
      ;; the other.
      (= "connect" (.-type data))
      (let [port (aget (.-ports event) 0)]
        (set! (.-onmessage port)
              (fn [message]
                (handle-event! this (.-data message))))
        (set! (.-event-port this) port))

      :else
      (handle-event! this data))))

;; Public because the class body is opaque to clj-kondo: it is called only from
;; the constructor. The parsing lives outside the class because Squint mis-names
;; a `let` local that a `defclass` body *calls* or interpolates into a string
;; (it emits the unmangled name); a top-level function does not hit that.
(defn set-up!
  "Parse the processor options, wire the processor's fields, and return the
  kernel. A node created without processor options must report *why* it cannot
  run rather than throw where nothing sees it; the constructor's catch posts it."
  [this options]
  ;; Install the port handler first: see `handle-message!`.
  (set! (.-onmessage (.-port this)) (fn [event] (handle-message! this event)))
  (let [processor-options (or (.-processorOptions options) #js {})
        control-names (required (aget processor-options "controlNames")
                                "processorOptions.controlNames is missing")
        control-defaults (required (aget processor-options "controlDefaults")
                                   "processorOptions.controlDefaults is missing")
        kernel-id (required (aget processor-options "kernelId")
                            "processorOptions.kernelId is missing")
        kernel-factory (required (aget js/globalThis kernel-id)
                                 (str "no kernel is registered as " kernel-id))
        kernel (kernel-factory)
        input-channels (or (aget processor-options "inputChannels") 1)
        channels (or (aget processor-options "channels") 1)
        event-capacity (or (aget processor-options "eventCapacity") 1024)
        ;; One audio callback's worth of frames. Web Audio renders a fixed 128
        ;; (`renderQuantumSize`), and the host may say otherwise.
        max-block-frames (or (aget processor-options "maxBlockFrames") 128)
        ;; The generated ABI is (input?), output, frames, sample-rate, then the
        ;; positional controls.
        control-offset (+ 3 (if (pos? input-channels) 1 0))]
    (set! (.-input-channels this) input-channels)
    (set! (.-channels this) channels)
    (set! (.-control-offset this) control-offset)
    (set! (.-control-names this) control-names)
    (set! (.-control-defaults this) control-defaults)
    ;; Reuse this argument array on every process call, so a block allocates
    ;; nothing.
    (set! (.-process-args this)
          (js/Array. (+ control-offset (.-length control-names))))
    ;; One scratch block per channel, allocated once. Web Audio hands fresh
    ;; typed arrays to every call, so a view over *them* cannot be preallocated;
    ;; instead a sub-block is rendered at offset 0 of a scratch buffer and copied
    ;; into the callback's own buffer at its intra-block offset, so no
    ;; `.subarray` view is allocated per sub-block (P14).
    (set! (.-scratch-out this)
          (let [scratch #js []]
            (dotimes [channel channels]
              (aset scratch channel (js/Float32Array. max-block-frames)))
            scratch))
    (set! (.-scratch-in this)
          (let [scratch #js []]
            (dotimes [channel input-channels]
              (aset scratch channel (js/Float32Array. max-block-frames)))
            scratch))
    ;; The event ingress queue: preallocated, so receiving an event never grows
    ;; it.
    (set! (.-event-capacity this) event-capacity)
    (set! (.-event-frames this) (js/Float64Array. event-capacity))
    (set! (.-event-controls this) (js/Int32Array. event-capacity))
    (set! (.-event-values this) (js/Float64Array. event-capacity))
    (set! (.-event-count this) 0)
    (set! (.-event-pointer this) 0)
    (set! (.-events-ready this) false)
    ;; A control an event has set stays set across blocks; AudioParams must not
    ;; clobber it on the next block's read.
    (set! (.-event-set this) (js/Int8Array. (.-length control-names)))
    (set! (.-control-index this)
          (let [index #js {}]
            (dotimes [control (.-length control-names)]
              (aset index (aget control-names control) control))
            index))
    (set! (.-kernel this) kernel)
    (set! (.-ready this) true)
    kernel))

(defclass DSPKernelProcessor
  (extends AudioWorkletProcessor)
  (constructor [this options]
               (super)
               ;; A constructor that throws is otherwise invisible: the worklet
               ;; reports a bare `processorerror` and the page only sees a node
               ;; that never answers. Posting it means `worklet-ready` rejects
               ;; with the reason instead of timing out (F5).
               (try
                 (set-up! this options)
                 (catch :default e
                   (set! (.-error this) e)
                   (.postMessage (.-port this)
                                 #js {:type "error"
                                      :message (str "processor options: "
                                                    (.-message e))}))))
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
                     input-channels-wanted (.-input-channels this)
                     ;; A kernel writes its own width, and never more channels
                     ;; than the callback has.
                     channels (min (.-channels this) output-count)]
                 (if (or (not (.-ready this))
                         (zero? channels)
                         (and (pos? input-channels-wanted)
                              (not input-channels)))
                   (do
                     (dotimes [channel output-count]
                       (.fill (aget output-channels channel) 0))
                     true)
                   (let [process-args (.-process-args this)
                         control-names (.-control-names this)
                         control-defaults (.-control-defaults this)
                         control-offset (.-control-offset this)]
                     (let [event-set (.-event-set this)]
                       (dotimes [control (.-length control-names)]
                         (when (zero? (aget event-set control))
                           (let [name (aget control-names control)
                                 parameter (aget parameters name)
                                 value (if (and parameter (pos? (.-length parameter)))
                                         (aget parameter 0)
                                         (aget control-defaults control))]
                             (aset process-args (+ control-offset control) value)))))
                     (if (and (= 1 channels)
                              (.-events-ready this)
                              (pos? (.-event-count this)))
                       ;; Split the block at the buffered event frames and apply
                       ;; each control value at its exact frame. The sub-block is
                       ;; rendered at offset 0 of a preallocated scratch buffer
                       ;; and copied into the callback's own output at its
                       ;; intra-block offset, so no view is allocated per
                       ;; sub-block (P14).
                       (let [base currentFrame
                             out (aget output-channels 0)
                             input-wanted (pos? input-channels-wanted)
                             input-buffer (when input-wanted
                                            (aget input-channels 0))
                             end (+ base frames)
                             scratch-out (aget (.-scratch-out this) 0)
                             scratch-in (when input-wanted
                                          (aget (.-scratch-in this) 0))
                             event-frames (.-event-frames this)
                             event-controls (.-event-controls this)
                             event-values (.-event-values this)
                             count (.-event-count this)
                             kernel (.-kernel this)]
                         (loop [frame base
                                pointer (.-event-pointer this)]
                           (if (>= frame end)
                             (do (set! (.-event-pointer this) pointer)
                                 (when (>= pointer count)
                                   (set! (.-event-count this) 0)
                                   (set! (.-event-pointer this) 0)))
                             (let [pointer (loop [p pointer]
                                             (if (and (< p count)
                                                      (<= (aget event-frames p) frame))
                                               (let [control (aget event-controls p)]
                                                 (aset process-args
                                                       (+ control-offset control)
                                                       (aget event-values p))
                                                 (aset (.-event-set this) control 1)
                                                 (recur (inc p)))
                                               p))
                                   next (if (and (< pointer count)
                                                 (< (aget event-frames pointer) end))
                                          (aget event-frames pointer)
                                          end)
                                   length (- next frame)
                                   offset (- frame base)]
                               ;; Stage the input sub-block at the scratch's base,
                               ;; so the kernel renders it as the whole block.
                               (when input-wanted
                                 (dotimes [index length]
                                   (aset scratch-in index
                                         (aget input-buffer (+ offset index)))))
                               ;; The kernel's ABI: the input buffer (when it has
                               ;; one), then the output, the frame count, and the
                               ;; sample rate.
                               (if input-wanted
                                 (do (aset process-args 0 scratch-in)
                                     (aset process-args 1 scratch-out)
                                     (aset process-args 2 length)
                                     (aset process-args 3 sampleRate))
                                 (do (aset process-args 0 scratch-out)
                                     (aset process-args 1 length)
                                     (aset process-args 2 sampleRate)))
                               (.apply (.-process kernel) kernel process-args)
                               ;; ...and copy the rendered sub-block back into the
                               ;; callback's own output at its offset.
                               (dotimes [index length]
                                 (aset out (+ offset index) (aget scratch-out index)))
                               (recur next pointer)))))
                       ;; No events: one kernel call for the whole block.
                       (let [output (if (= 1 channels)
                                      (aget output-channels 0)
                                      output-channels)]
                         (if (pos? input-channels-wanted)
                           (do
                             (aset process-args 0
                                   (if (= 1 input-channels-wanted)
                                     (aget input-channels 0)
                                     input-channels))
                             (aset process-args 1 output)
                             (aset process-args 2 frames)
                             (aset process-args 3 sampleRate))
                           (do
                             (aset process-args 0 output)
                             (aset process-args 1 frames)
                             (aset process-args 2 sampleRate)))
                         (.apply (.-process (.-kernel this)) (.-kernel this)
                                 process-args)))
                     (dotimes [channel (max 0 (- output-count channels))]
                       (.fill (aget output-channels (+ channels channel)) 0))
                     true)))))))

;; The base class is published, not registered: a per-artifact shim subclasses it
;; with the artifact's `parameterDescriptors` and registers the subclass, which is
;; what lets one served base serve every kernel (P14).
(aset js/globalThis "__omkamraDspJsProcessor" DSPKernelProcessor)
