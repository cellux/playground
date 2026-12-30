(ns omkamra.dsp.kernels.wasm
  "The Wasm target's kernel: a `Kernel` over a Wasm module (P10d).

  A Wasm kernel does not receive the block it renders; it writes into its own
  linear memory. `process` takes the byte offset of the output region and writes
  channel `c` at `offset + c * channel-stride`, so the voice's scratch is a set of
  typed-array **views** over that region, made once per voice. The block a
  callback is handed and the block the kernel wrote are then the same samples, and
  mixing is arithmetic rather than a copy — which is the one place the Wasm host
  differs from `omkamra.dsp.kernels.js`, where the kernel is handed the arrays.

  A Wasm instance owns its memory, so a voice is an instance: `create-voice`
  instantiates the module, which is why the kernel takes a `WebAssembly.Module`
  rather than bytes."
  (:require [goog.object :as gobj]
            [omkamra.dsp.kernels.mixing :as mixing]
            [omkamra.dsp.kernels.pool-support :as support]
            [omkamra.dsp.kernels.regions :as regions]
            [omkamra.dsp.numbers :as numbers]
            [omkamra.dsp.synth.pool :as pool]))

(defn- real-view
  "A typed-array view of a module's memory at `byte-offset`."
  [memory f64? byte-offset length]
  (if f64?
    (js/Float64Array. (.-buffer memory) byte-offset length)
    (js/Float32Array. (.-buffer memory) byte-offset length)))

(defn- output-views
  "The channels a kernel writes, as views over its output region: one array for
  a mono kernel, the array of channel views otherwise — the planar shape the pool
  mixes."
  [memory f64? channels output-offset channel-stride frame-capacity]
  (if (= 1 channels)
    (real-view memory f64? output-offset frame-capacity)
    (let [block (js/Array. channels)]
      (dotimes [channel channels]
        (aset block channel
              (real-view memory f64? (+ output-offset (* channel channel-stride))
                         frame-capacity)))
      block)))

(defn- copy-channels!
  "Copy one block across the module boundary, channel by channel.

  The host block and the module's views have the same *shape* — a single array
  when the region is mono, one array per channel otherwise — so this is the only
  place the planar case is spelled, and it serves both directions (N2)."
  [target source channels frames]
  (if (= 1 channels)
    (dotimes [index frames]
      (aset target index (aget source index)))
    (dotimes [channel channels]
      (let [^js to (aget target channel)
            ^js from (aget source channel)]
        (dotimes [index frames]
          (aset to index (aget from index)))))))

(defn- check-frames!
  "Refuse a block longer than the module's own declared capacity.

  Linear memory is sized from the ABI's `:frame-capacity`, so a longer block would
  write past the output region into whatever follows it: the failure would surface
  as somebody else's samples rather than as an error. The capacity is declared, so
  the boundary can be checked instead of assumed (P12)."
  [frames frame-capacity]
  (when (> (long frames) (long frame-capacity))
    (throw (ex-info (str "a Wasm instance was asked to render more frames than the"
                         " capacity its ABI declares")
                    {:frames (long frames)
                     :frame-capacity (long frame-capacity)}))))

(defn- special-view
  "A view over one declared special's slot in the module's state region.

  The layout gives each state slot's byte offset and element width directly, so
  the ABI's logical index is all a host needs (D39). Reading the offset from the
  layout rather than from `index * element-bytes` is what makes an int slot in
  an f64 block correct: it is four bytes, not a whole block (Ext 2)."
  [memory state-layout slot]
  (let [{:keys [offset element-bytes]} (get state-layout (long (:index slot)))
        byte-offset (long offset)
        width (long element-bytes)]
    (case (:type slot)
      (:int :boolean) (js/Int32Array. (.-buffer memory) byte-offset 1)
      :float (if (= 8 width)
               (js/Float64Array. (.-buffer memory) byte-offset 1)
               (js/Float32Array. (.-buffer memory) byte-offset 1)))))

(defn read-exported
  "Read a Wasm instance's exported special slots (Ext 5) as a map from slot id to
  number, through the module's linear memory.

  `memory` is the instance's exported memory, `memory-layout` the artifact's
  `:memory` region map, and `abi` its ABI. Each slot's byte offset comes from the
  layout (Ext 2), so this is correct at both precisions."
  [memory memory-layout abi]
  (let [state-layout (:state-layout memory-layout)]
    (reduce-kv
     (fn [values id slot]
       (assoc values id (js/Number (aget (special-view memory state-layout slot) 0))))
     {}
     (:special-slots abi))))

(defn grow-memory!
  "Grow `memory` so it can hold at least `needed-bytes`, in whole `page-size`
  pages, and return the number of pages added (0 when it already fits).

  A growing module replaces its buffer, so every view over the old one is
  detached: callers re-view after this returns. Growth is the one Wasm failure
  Ext 6 has to surface, and it surfaces as an error rather than a later store
  walking past the end of memory -- a rejected module can be reported, a
  corrupted heap cannot. `data-id` names the buffer that asked for the room, so
  the error says what could not be loaded."
  [memory needed-bytes page-size data-id]
  (let [available (long (.-byteLength (.-buffer memory)))
        needed (long needed-bytes)]
    (if (<= needed available)
      0
      (let [pages (long (numbers/ceil-div (- needed available) (long page-size)))
            context {:kind :data-out-of-memory
                     :data-id data-id
                     :required-bytes needed
                     :available-bytes available
                     :page-size (long page-size)
                     :pages pages}
            result (try
                     (.grow memory pages)
                     (catch :default error
                       (throw (ex-info (str "a Wasm data buffer did not fit in linear"
                                            " memory"
                                            (when data-id (str " (" (name data-id) ")")))
                                       context
                                       error))))]
        ;; A host reports success as the previous page count; `-1` is the
        ;; instruction's OOM sentinel, kept here for a host that mirrors it.
        (when (and (some? result) (neg? (double result)))
          (throw (ex-info (str "a Wasm data buffer did not fit in linear memory"
                               (when data-id (str " (" (name data-id) ")")))
                          context)))
        pages))))

(declare copy-region!)

(defn wasm-kernel
  "A `Kernel` over a Wasm kernel module.

  `module` is a compiled `WebAssembly.Module`, `abi` the artifact's ABI, and
  `memory-layout` its `:memory` region map — the offsets, stride, element width,
  and frame capacity the module was emitted against.

  `containment` selects the non-finite policy, as it does for every kernel.

  `:mapping` makes it a *fused* kernel (M6): an `omkamra.dsp.fusion/
  fused-mapping` from the base voice's controls to the fused interface's. `slots`
  handles then share one module instance -- one linear memory, one state region --
  the pool writes each handle's controls through the mapping, and a reset
  restores only that slot's call partition, which `:call-partitions` on the ABI
  records (the contract seam 4 published)."
  ([module abi memory-layout] (wasm-kernel module abi memory-layout {}))
  ([module abi memory-layout {:keys [precision containment mapping]
                              :or {containment :reset}}]
   (let [containment (mixing/check-containment containment)
         f64? (= :f64 precision)
         channels (long (get-in abi [:channels :count] 1))
         control-count (clojure.core/count (:controls abi))
         ;; A fused instance holds `slots` voices, one per call site; a plain
         ;; kernel holds one (M6).
         slots (support/fused-slots mapping)
         _ (support/check-fusion! (:call-partitions abi) mapping slots)
         frame-capacity (long (:frame-capacity memory-layout))
         output-offset (long (get-in memory-layout [:regions :output :offset] 0))
         channel-stride (long (:channel-stride memory-layout))
         state-offset (long (get-in memory-layout [:regions :state :offset] 0))
         state-bytes (long (get-in memory-layout [:regions :state :bytes] 0))
         state-layout (:state-layout memory-layout)
         specials (mixing/special-order (:special-slots abi))
         ;; A fused slot publishes the voice's specials from its own call
         ;; partition (M6 seam 4), in ascending-bit order; `create-voice` turns
         ;; each into a view into the instance's memory.
         partition-specials (support/partition-specials (:call-partitions abi))
         ;; The byte range of each slot's call partition in the state region
         ;; (M6a, seam 3): a Wasm instance owns its memory, so a per-slot reset
         ;; copies this range back from the instance's initial state, exactly as
         ;; the JVM host does (D51). The layout gives each slot's byte offset,
         ;; because an int slot in an f64 block is padded to the block's
         ;; alignment. A partition is resolved from the layout *segments* that
         ;; overlap it, not from a lookup per arena index: a per-call-site region
         ;; is one entry spanning thousands of indices, and the indices inside it
         ;; have no entry of their own.
         ;; A call site with no state owns an *empty* partition (D70), so a range
         ;; with nothing in it is not an error: it is a slot whose reset does
         ;; nothing, because there is nothing of its own to restore.
         partition-ranges (when mapping
                            (mapv (fn [{:keys [base size]}]
                                    (let [base (long base)
                                          end (+ base (long size))
                                          entries (filter (clojure.core/fn [[index entry]]
                                                            (let [index (long index)
                                                                  span (long (or (:size entry) 1))]
                                                              (and (< index end)
                                                                   (< base (+ index span)))))
                                                          state-layout)]
                                      (if (empty? entries)
                                        {:start 0 :end 0}
                                        {:start (reduce min (map (comp long :offset val) entries))
                                         :end (reduce max
                                                      (map (clojure.core/fn [[_ {:keys [offset size
                                                                                        element-bytes]}]]
                                                             (+ (long offset)
                                                                (* (long (or size 1))
                                                                   (long element-bytes))))
                                                           entries))})))
                                  (:call-partitions abi)))
         ;; The base -> fused control table, one row per slot (M6); a plain
         ;; kernel's single identity row makes the write path one loop either way.
         slot-rows (support/slot-rows mapping control-count)
         ;; A Wasm instance owns its memory, so the lane region is already per
         ;; voice: the voice's own region *is* that view, written directly
         ;; (M4c). The shared region is the *pool's*: one host-side master,
         ;; copied into each instance's own region before it runs (M5).
         {:keys [lane-stride lane-layout lane-count lane-slots
                 shared-stride shared-layout shared-count]}
         (support/region-shape abi)
         lanes-offset (long (get-in memory-layout [:regions :lanes :offset] 0))
         shared-offset (long (get-in memory-layout [:regions :shared :offset] 0))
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
       (create-voice [_ _max-block-frames]
         ;; Each voice is its own instance, so each has its own memory, state,
         ;; and output region. The module is fixed and small, so instantiation
         ;; is a construction cost rather than an audio-path one.
         (if (nil? mapping)
           (let [instance (js/WebAssembly.Instance. module)
                 exports (.-exports instance)
                 memory (gobj/get exports "memory")
                 reset (gobj/get exports "reset")
                 arguments (js/Array. (+ 3 control-count
                                         (if (pos? lane-count) 1 0)
                                         (if (pos? shared-count) 1 0)))]
             ;; A Wasm instance starts from zeroed memory, so the module's own
             ;; `reset` seeds the state from the IR's initial values -- the same
             ;; thing the JavaScript host gets from `create`, which writes the
             ;; state array. The pool resets a voice only when it *steals* one,
             ;; so a fresh voice would otherwise render from zero (D59).
             (when reset (reset))
             (when lane-slot
               ;; The generated ABI puts the regions last, by address: the module
               ;; reads its own linear memory, so the pointer is this instance's
               ;; region — which is what makes a Wasm lane per voice here (M4c).
               (aset arguments lane-slot lanes-offset))
             (when shared-slot
               (aset arguments shared-slot shared-offset))
             {:instance instance
              :instance-key (vswap! created inc)
              :memory memory
              :process (gobj/get exports "process")
              ;; A voice is a generator, so there is no input offset to pass
              ;; (D23); `process` takes the output address, frames, sample rate,
              ;; the positional controls, and the lane pointer above.
              :arguments arguments
              :lanes (when (pos? lane-count)
                       (real-view memory f64? lanes-offset
                                  (* lane-stride lane-count lane-slots)))
              :shared (when (pos? shared-count)
                        (real-view memory f64? shared-offset
                                   (* shared-stride shared-count)))
              :scratch (output-views memory f64? channels output-offset
                                     channel-stride frame-capacity)
              :specials (mapv (clojure.core/fn [slot]
                                (special-view memory state-layout slot))
                              specials)
              :reset! (clojure.core/fn [] (reset))})
           (let [slot (long (mod (long @created) slots))]
             (when (zero? slot)
               (let [instance (js/WebAssembly.Instance. module)
                     exports (.-exports instance)
                     ;; The module seeds every state slot from the IR's initial
                     ;; values in its own `reset`, which for a plain kernel runs
                     ;; at note-on. A fused slot instead restores its partition
                     ;; from the snapshot below, so the seed has to run first --
                     ;; otherwise the snapshot is the zeroed memory a Wasm module
                     ;; is instantiated with, and every slot starts from zero.
                     _ (when-let [seed (gobj/get exports "reset")]
                         (seed))
                     memory (gobj/get exports "memory")
                     arguments (js/Array. (+ 3 control-count
                                             (if (pos? lane-count) 1 0)
                                             (if (pos? shared-count) 1 0)))]
                 (when lane-slot (aset arguments lane-slot lanes-offset))
                 (when shared-slot (aset arguments shared-slot shared-offset))
                 (vreset! current
                          {:instance instance
                           :instance-key (inc (quot (long @created) slots))
                           :memory memory
                           :process (gobj/get exports "process")
                           :arguments arguments
                           :lanes (when (pos? lane-count)
                                    (real-view memory f64? lanes-offset
                                               (* lane-stride lane-count lane-slots)))
                           :shared (when (pos? shared-count)
                                     (real-view memory f64? shared-offset
                                                (* shared-stride shared-count)))
                           :scratch (output-views memory f64? channels output-offset
                                                  channel-stride frame-capacity)
                           ;; The state region's initial bytes, taken once, before
                           ;; any block runs: a per-slot reset restores one call
                           ;; partition from here (D51).
                           :initial (.slice (js/Uint8Array. (.-buffer memory)
                                                            state-offset
                                                            state-bytes))})))
             (vswap! created inc)
             (let [instance @current
                   {:keys [start end]} (nth partition-ranges slot)
                   memory (:memory instance)
                   initial (:initial instance)
                   offset (- (long start) state-offset)
                   length (- (long end) (long start))
                   view (js/Uint8Array. (.-buffer memory) (long start) length)]
               {:instance (:instance instance)
                :instance-key (:instance-key instance)
                :slot slot
                :memory memory
                :process (:process instance)
                :arguments (:arguments instance)
                :lanes (:lanes instance)
                :shared (:shared instance)
                :scratch (:scratch instance)
                :specials (mapv (clojure.core/fn [s]
                                  (special-view memory state-layout s))
                                (nth partition-specials slot))
                :reset! (clojure.core/fn []
                          (.set view (.subarray initial offset (+ offset length))))}))))
       (instance-key [_ voice] (:instance-key voice))
       (destroy-voice! [_ _voice] nil)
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
               ;; slot, and its kernel has one slice. The voice's own region is a
               ;; view into its linear memory, so this writes the values where the
               ;; module already reads them.
               offset (+ (long lane-offset)
                         (* (long (or (:slot voice) 0)) lane-stride lane-count))]
           (regions/write-region! (:lanes voice) offset lane-stride values f64?)))
       (read-specials! [_ voice target]
         (let [views (:specials voice)]
           (dotimes [position (clojure.core/count views)]
             (aset target position (js/Number (aget (nth views position) 0))))))
       (clear-output! [_ output frames]
         (mixing/clear-channels! f64? channels output frames))
       (mix-voice! [_ voice output frames sample-rate]
         (check-frames! frames frame-capacity)
         (when (pos? shared-count)
           ;; The module reads its own memory, so hand it this voice's copy of the
           ;; pool's region. Only the frames about to be rendered can be read, so
           ;; only those are copied — one `frames`-long run per slice (M5).
           (copy-region! (:shared voice) shared-region shared-stride shared-count
                         frames))
         (let [arguments (:arguments voice)]
           (aset arguments 0 output-offset)
           (aset arguments 1 frames)
           (aset arguments 2 sample-rate)
           (.apply (:process voice) nil arguments))
         (mixing/mix-block! containment f64? channels voice output frames))))))

(defn- copy-region!
  "Copy the frames about to be rendered from a host region into an instance's.

  A Wasm instance owns its memory, so the instrument's lane and shared regions
  live outside it: the host writes the master once and this copies the run a
  block can read into the instance's own region, one run per slice — the same
  handoff the pool gives a voice's shared region (M5)."
  [target master stride slices frames]
  (when (and target master (pos? (long slices)))
    (let [frames (js/Math.min frames stride)]
      (dotimes [slice slices]
        (let [base (* slice stride)]
          (dotimes [index frames]
            (aset target (+ base index) (aget master (+ base index)))))))))

(defn wasm-bus-kernel
  "A post-mix bus over a Wasm module.

  A Wasm kernel writes into its own linear memory, so a bus copies the block
  into the module's input region, calls `process(input-offset, output-offset,
  frames, sample-rate, controls…)`, then copies the output region back. The
  input and output views are made once per instance — one array per channel when
  the region is multi-channel, a single array when it is mono — and the input and
  output widths are independent (N2).

  The chain is instrument-level, so its regions are: one lane region and one
  shared region for the whole instrument, read by the chain's one instance.
  The host writes them with `:write-lane!` / `:write-shared!`, and each call
  copies the frames it can read into the instance's own memory, because a Wasm
  instance owns its memory (M5's handoff, one level up).

  `memory-layout` is the artifact's `:memory` map and `precision` its physical
  precision. Returns the same `{:create-bus, :run-bus!, :reset-bus!,
  :write-lane!, :write-shared!}` map as `omkamra.dsp.kernels.js/js-bus-kernel`."
  [module abi memory-layout precision]
  (let [f64? (= :f64 precision)
        frame-capacity (long (:frame-capacity memory-layout))
        channel-stride (long (:channel-stride memory-layout))
        input-channels (long (get-in memory-layout [:regions :input :channels] 1))
        output-channels (long (get-in memory-layout [:regions :output :channels] 1))
        input-offset (long (get-in memory-layout [:regions :input :offset] 0))
        output-offset (long (get-in memory-layout [:regions :output :offset] 0))
        control-count (clojure.core/count (:controls abi))
        {:keys [lane-stride lane-layout lane-count
                shared-stride shared-layout shared-count]}
        (support/region-shape abi)
        lanes-offset (long (get-in memory-layout [:regions :lanes :offset] 0))
        lane-region (when (pos? lane-count)
                      (numbers/real-array f64? (* lane-stride lane-count)))
        shared-offset (long (get-in memory-layout [:regions :shared :offset] 0))
        shared-region (when (pos? shared-count)
                        (numbers/real-array f64? (* shared-stride shared-count)))
        ;; Where each region sits in the generated argument list: the input, the
        ;; output, frames and the sample rate, then the controls, then the
        ;; regions — which for Wasm are this instance's own region offsets.
        {:keys [lane-slot shared-slot]}
        (support/argument-slots 4 control-count lane-count shared-count)]
    {:create-bus
     (clojure.core/fn []
       (let [instance (js/WebAssembly.Instance. module)
             exports (.-exports instance)
             memory (gobj/get exports "memory")
             arguments (js/Array. (+ 4 control-count
                                     (if (pos? lane-count) 1 0)
                                     (if (pos? shared-count) 1 0)))
             reset (gobj/get exports "reset")]
         ;; A WebAssembly module's memory is instantiated zeroed: the generated
         ;; `reset` export is what seeds the state from the IR's initial values
         ;; (D59). Unlike the voice kernel, the bus kernel used to skip it, so a
         ;; bus stage with a non-zero initializer started at zero.
         (when reset (reset))
         (when lane-slot (aset arguments lane-slot lanes-offset))
         (when shared-slot (aset arguments shared-slot shared-offset))
         {:instance instance
          :memory memory
          :process (gobj/get exports "process")
          :reset reset
          :input-view (output-views memory f64? input-channels input-offset
                                    channel-stride frame-capacity)
          :output-view (output-views memory f64? output-channels output-offset
                                     channel-stride frame-capacity)
          :lanes (when (pos? lane-count)
                   (real-view memory f64? lanes-offset (* lane-stride lane-count)))
          :shared (when (pos? shared-count)
                    (real-view memory f64? shared-offset (* shared-stride shared-count)))
          :arguments arguments}))
     :run-bus!
     (clojure.core/fn [bus input output frames sample-rate controls]
       (check-frames! frames frame-capacity)
       (copy-region! (:lanes bus) lane-region lane-stride lane-count frames)
       (copy-region! (:shared bus) shared-region shared-stride shared-count frames)
       (let [in-view (:input-view bus)
             out-view (:output-view bus)]
         (copy-channels! in-view input input-channels frames)
         (let [arguments (:arguments bus)]
           (aset arguments 0 input-offset)
           (aset arguments 1 output-offset)
           (aset arguments 2 frames)
           (aset arguments 3 sample-rate)
           (dotimes [position control-count]
             (aset arguments (+ 4 position) (aget controls position)))
           (.apply (:process bus) nil arguments))
         (copy-channels! output out-view output-channels frames)))
     :reset-bus!
     (clojure.core/fn [bus]
       (when-let [reset (:reset bus)] (.call reset)))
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
