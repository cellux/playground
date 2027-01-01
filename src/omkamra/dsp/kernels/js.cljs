(ns omkamra.dsp.kernels.js
  "The JavaScript target's kernel: a `Kernel` over a generated JavaScript module (P10d).

  The module exports `createKernel`, which is called once per voice, so each
  voice is an independent kernel object with its own state. A pool voice is a
  generator (D23), so the generated `process` takes the output block and then the
  positional controls; one argument array is built per voice and refilled per
  block, so a render allocates nothing.

  The kernel object also exposes its state arena, which is what makes
  `read-specials!` a single array read rather than a second entry point (D39)."
  (:require [goog.object :as gobj]
            [omkamra.dsp.kernels.mixing :as mixing]
            [omkamra.dsp.kernels.pool-support :as support]
            [omkamra.dsp.kernels.regions :as regions]
            [omkamra.dsp.numbers :as numbers]
            [omkamra.dsp.synth.pool :as pool]))

(defn- arena-class-offsets
  "The physical index in one class's arena for every logical arena slot (Ext 2),
  in the ABI's state-declaration order; the other class's slots are nil."
  [abi class]
  (loop [decls (:state abi)
         physical 0
         offsets []]
    (if-let [{:keys [type size]} (first decls)]
      (let [slots (long (or size 1))
            here? (= class (if (= :float type) :float :int))]
        (recur (rest decls)
               (if here? (+ physical slots) physical)
               (into offsets (if here?
                               (map #(+ physical %) (range slots))
                               (repeat slots nil)))))
      offsets)))

(defn- physical-range
  "The `[start count]` physical range of a logical `[base, base + size)` range in
  one class's arena, or nil when that range holds none of the class."
  [offsets base size]
  (let [indices (keep #(nth offsets (long %))
                      (range (long base) (+ (long base) (long size))))]
    (when (seq indices)
      [(first indices) (count indices)])))

(defn read-exported
  "Read a generated JavaScript kernel object's exported special slots (Ext 5) as a
  map from slot id to number, through the same split arena `read-specials!` reads.

  `object` is a `createKernel` result and `abi` its artifact's ABI; the ABI's
  `:special-slots` says which logical slot holds each id, and Ext 2's per-class
  packing says where in the float or int arena it lives."
  [object abi]
  (let [float-arena (gobj/get object "state")
        int-arena (gobj/get object "stateInt")
        float-offsets (arena-class-offsets abi :float)
        int-offsets (arena-class-offsets abi :int)]
    (reduce-kv
     (fn [values id slot]
       (let [logical (long (:index slot))
             float? (some? (nth float-offsets logical))
             raw (if float?
                   (aget float-arena (nth float-offsets logical))
                   (aget int-arena (nth int-offsets logical)))]
         (assoc values id
                (if (= :boolean (:type slot))
                  (if raw 1.0 0.0)
                  (js/Number raw)))))
     {}
     (:special-slots abi))))

(defn js-kernel
  "A `Kernel` over a generated JavaScript artifact.

  `create` is the module's exported `createKernel`, and `abi` is that artifact's
  ABI; `:precision` decides the element type of the mixing scratch.

  `containment` selects the non-finite policy, as it does for every kernel.

  `:mapping` makes it a *fused* kernel (M6): an `omkamra.dsp.fusion/
  fused-mapping` from the base voice's controls to the fused interface's. `slots`
  handles then share one generated object -- one instance, one state arena -- the
  pool writes each handle's controls through the mapping, and a reset restores
  only that slot's call partition, which `:call-partitions` on the ABI records
  (the contract seam 4 published)."
  ([create abi] (js-kernel create abi {}))
  ([create abi {:keys [precision containment mapping]
                :or {containment :reset}}]
   (let [containment (mixing/check-containment containment)
         f64? (= :f64 precision)
         channels (long (get-in abi [:channels :count] 1))
         control-count (clojure.core/count (:controls abi))
         ;; A fused instance holds `slots` voices, one per call site; a plain
         ;; kernel holds one (M6).
         slots (support/fused-slots mapping)
         _ (support/check-fusion! (:call-partitions abi) mapping slots)
         specials (mixing/special-order (:special-slots abi))
         ;; A fused slot publishes the voice's specials from its own call
         ;; partition (M6 seam 4), in ascending-bit order -- the order
         ;; `read-specials!` reports.
         partition-specials (support/partition-specials (:call-partitions abi))
         ;; The arena range of each slot's call partition (M6a, seam 3), from the
         ;; ABI's `:call-partitions`: restoring one slot is copying this range
         ;; back from the instance's initial arena, exactly as the JVM host does
         ;; (D51). A JS arena is one flat region indexed by the state slot, so the
         ;; logical base is the physical one.
         partition-ranges (when mapping
                            (mapv (fn [partition]
                                    {:base (long (:base partition))
                                     :size (long (:size partition))})
                                  (:call-partitions abi)))
         ;; Ext 2: the generated kernel holds a float arena and an int arena, each
         ;; packed in logical order. A logical slot's physical index in its
         ;; class's arena is its position among slots of that class, so a fused
         ;; partition's restore range and a special slot's location are computed
         ;; once, from the ABI's state declarations. (A JS arena used to be one
         ;; flat region, so the logical base was the physical one.)
         float-offsets (arena-class-offsets abi :float)
         int-offsets (arena-class-offsets abi :int)
         state-classes (mapv (fn [offset] (if (some? offset) :float :int))
                             float-offsets)
         ;; The base -> fused control table, one row per slot (M6); a plain
         ;; kernel's single identity row makes the write path one loop either way.
         slot-rows (support/slot-rows mapping control-count)
         ;; The process's lane layout is one flat region, but the *region*
         ;; belongs to the voice (M4c); the shared region is the pool's, one
         ;; broadcast copy read by every voice (M5).
         {:keys [lane-stride lane-layout lane-count lane-slots
                 shared-stride shared-layout shared-count]}
         (support/region-shape abi)
         shared-region (when (pos? shared-count)
                         (numbers/real-array f64? (* shared-stride shared-count)))
         ;; Where each region sits in the generated argument list: the output,
         ;; frames, sample-rate and the controls, then the regions.
         {:keys [lane-slot shared-slot]}
         (support/argument-slots 3 control-count lane-count shared-count)
         ;; Every voice is its own instance, so the key is creation order (M6); a
         ;; fused instance makes `slots` handles share one, and `current` is that
         ;; instance while its handles are being created.
         created (volatile! 0)
         current (volatile! nil)]
     (reify pool/Kernel
       (create-voice [_ max-block-frames]
         (if (nil? mapping)
           (let [object (create)]
             {:object object
              :instance-key (vswap! created inc)
              ;; The generated ABI is output, frames, sample-rate, then the
              ;; positional controls, then the lane region when the process has
              ;; one; the array is reused on every block.
              :arguments (js/Array. (+ 3 control-count
                                       (if (pos? lane-count) 1 0)
                                       (if (pos? shared-count) 1 0)))
              :lane-region (when (pos? lane-count)
                             (numbers/real-array f64? (* lane-stride lane-count lane-slots)))
              :scratch (mixing/scratch-buffer f64? channels max-block-frames)
              :reset! (clojure.core/fn [] (.call (.-reset object) object))})
           (let [slot (long (mod (long @created) slots))]
             (when (zero? slot)
               (let [object (create)]
                 (vreset! current
                          {:object object
                           :instance-key (inc (quot (long @created) slots))
                           :arguments (js/Array. (+ 3 control-count
                                                    (if (pos? lane-count) 1 0)
                                                    (if (pos? shared-count) 1 0)))
                           :lane-region (when (pos? lane-count)
                                          (numbers/real-array
                                           f64? (* lane-stride lane-count lane-slots)))
                           :scratch (mixing/scratch-buffer f64? channels
                                                           max-block-frames)
                           ;; The arena's initial values, taken once, before any
                           ;; block runs: a per-slot reset restores one call
                           ;; partition from here (D51).
                           :initial {:float (.slice (gobj/get object "state"))
                                     :int (.slice (gobj/get object "stateInt"))}
                           :refs (volatile! slots)})))
             (vswap! created inc)
             (let [instance @current
                   {:keys [base size]} (nth partition-ranges slot)
                   object (:object instance)
                   float-arena (gobj/get object "state")
                   int-arena (gobj/get object "stateInt")
                   {:keys [float int]} (:initial instance)
                   restore! (clojure.core/fn [arena initial offsets]
                              (when-let [[start count] (physical-range offsets base size)]
                                (dotimes [offset count]
                                  (aset arena (+ start offset)
                                        (aget initial (+ start offset))))))]
               {:object object
                :instance-key (:instance-key instance)
                :slot slot
                :refs (:refs instance)
                :arguments (:arguments instance)
                :lane-region (:lane-region instance)
                :scratch (:scratch instance)
                :reset! (clojure.core/fn []
                          (restore! float-arena float float-offsets)
                          (restore! int-arena int int-offsets))}))))
       (instance-key [_ voice] (:instance-key voice))
       (destroy-voice! [_ voice]
         (if (nil? mapping)
           (when-let [destroy (.-destroy (:object voice))]
             (.call destroy (:object voice)))
           ;; The process outlives the handle: the pool destroys one voice per
           ;; slot, and there is only one object to release.
           (when (zero? (long (vswap! (:refs voice) dec)))
             (when-let [destroy (.-destroy (:object voice))]
               (.call destroy (:object voice))))))
       (reset-voice! [_ voice]
         ((:reset! voice)))
       (write-voice-controls! [_ voice values]
         (let [row (nth slot-rows (long (or (:slot voice) 0)))
               arguments (:arguments voice)]
           (dotimes [position (clojure.core/count row)]
             (aset arguments (+ 3 (nth row position)) (aget values position)))))
       (write-shared! [_ control values]
         (regions/write-region! shared-region
                                (regions/region-offset shared-layout control
                                                       "shared control"
                                                       "this DSP voice")
                                shared-stride values f64?))
       (write-voice-lane! [_ voice lane values]
         (let [lane-offset (regions/region-offset lane-layout lane :lane
                                                  "this DSP voice")
               ;; A fused instance holds one slice per slot, so a voice's lane is
               ;; written into the slice its slot *is* (F4); a plain voice has no
               ;; slot, and its kernel has one slice.
               offset (+ (long lane-offset)
                         (* (long (or (:slot voice) 0)) lane-stride lane-count))]
           (regions/write-region! (:lane-region voice) offset lane-stride values f64?)))
       (read-specials! [_ voice target]
         (let [object (:object voice)
               float-arena (gobj/get object "state")
               int-arena (gobj/get object "stateInt")
               ;; A fused slot reports its own partition's specials (M6 seam 4); a
               ;; plain voice reports the ABI's.
               declared (if mapping
                          (nth partition-specials (long (:slot voice)))
                          specials)]
           (dotimes [position (clojure.core/count declared)]
             (let [slot (nth declared position)
                   logical (long (:index slot))
                   value (if (= :float (nth state-classes logical))
                           (aget float-arena (nth float-offsets logical))
                           (aget int-arena (nth int-offsets logical)))]
               (aset target position
                     (if (= :boolean (:type slot))
                       (if value 1.0 0.0)
                       (js/Number value)))))))
       (clear-output! [_ output frames]
         (mixing/clear-channels! f64? channels output frames))
       (mix-voice! [_ voice output frames sample-rate]
         (let [object (:object voice)
               arguments (:arguments voice)]
           (aset arguments 0 (:scratch voice))
           (aset arguments 1 frames)
           (aset arguments 2 sample-rate)
           (when lane-slot
             (aset arguments lane-slot (:lane-region voice)))
           (when shared-slot
             (aset arguments shared-slot shared-region))
           (.apply (.-process object) object arguments))
         (mixing/mix-block! containment f64? channels voice output frames))))))

(defn js-bus-kernel
  "A post-mix bus over a generated JavaScript module.

  A bus is a *processor*, so the generated `process` takes the input array, the
  output array, frames, sample-rate, and then the positional controls. `create`
  is the module's exported `createKernel`; `create-bus` makes one independent
  instance, and the host makes one per output channel.

  The chain is instrument-level, so its regions are too: one lane region and one
  shared region for the whole instrument, handed to the chain's one instance in
  its argument array. The host writes them with `:write-lane!` / `:write-shared!`
  (one value per frame for a lane, a broadcast value or a curve for a shared
  control), so nothing is copied on the audio path — the JS kernel reads the
  region the host owns.

  Returns `{:create-bus, :run-bus!, :reset-bus!, :write-lane!, :write-shared!}`.
  `controls` is a JS array in ABI order, reused across blocks."
  [create abi]
  (let [f64? (= :f64 (:precision abi))
        control-count (clojure.core/count (:controls abi))
        {:keys [lane-stride lane-layout lane-count
                shared-stride shared-layout shared-count]}
        (support/region-shape abi)
        lane-region (when (pos? lane-count)
                      (numbers/real-array f64? (* lane-stride lane-count)))
        shared-region (when (pos? shared-count)
                        (numbers/real-array f64? (* shared-stride shared-count)))
        ;; The input, output, frames and sample rate, then the controls, then the
        ;; regions.
        {:keys [lane-slot shared-slot]}
        (support/argument-slots 4 control-count lane-count shared-count)]
    {:create-bus
     (clojure.core/fn []
       (let [object (create)
             arguments (js/Array. (+ 4 control-count
                                     (if (pos? lane-count) 1 0)
                                     (if (pos? shared-count) 1 0)))]
         (when lane-slot (aset arguments lane-slot lane-region))
         (when shared-slot (aset arguments shared-slot shared-region))
         {:object object
          :arguments arguments}))
     :run-bus!
     (clojure.core/fn [bus input output frames sample-rate controls]
       (let [object (:object bus)
             arguments (:arguments bus)]
         (aset arguments 0 input)
         (aset arguments 1 output)
         (aset arguments 2 frames)
         (aset arguments 3 sample-rate)
         (dotimes [position control-count]
           (aset arguments (+ 4 position) (aget controls position)))
         (.apply (.-process object) object arguments)))
     :reset-bus!
     (clojure.core/fn [bus]
       (let [object (:object bus)
             reset (.-reset object)]
         (when reset (.call reset object))))
     :write-lane!
     (clojure.core/fn [lane values]
       (when lane-region
         (regions/write-region! lane-region
                                (regions/region-offset lane-layout lane :lane
                                                       "the post-mix chain")
                                lane-stride values f64?))
       nil)
     :write-shared!
     (clojure.core/fn [control values]
       (when shared-region
         (regions/write-region! shared-region
                                (regions/region-offset shared-layout control
                                                       :shared-control
                                                       "the post-mix chain")
                                shared-stride values f64?))
       nil)}))
