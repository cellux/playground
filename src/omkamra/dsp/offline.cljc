(ns omkamra.dsp.offline
  "The portable offline bounce: render a process or a render target in blocks,
  with an optional tail drain, without a real-time audio host (E2).

  `bounce-process!` drives a `dsp/process!` holder — the interpreter and JVM
  artifacts, and the synchronous JavaScript and Wasm runners of
  `omkamra.dsp.hosts.browser`. `bounce-target!` drives a `RenderTarget` or a
  `Sequencer`. Both share one chunk loop, one tail policy, and one output/sink
  contract, so a batch render is one call on any target.

  Nothing here touches files or a host audio API: the caller supplies buffers and
  receives buffers. The block is cut by the target's own limits, so a bounce
  cannot overrun a kernel's declared frame capacity or a lane region's stride.

  The contract in one place. The main phase renders `:frames` frames in blocks of
  `:block-size`, sliced from `:input`/`:lanes`/`:shared` as it goes. A caller
  that supplies `:output` gets the samples written into it; a caller that
  supplies `:on-chunk` streams the reused chunk buffer; a caller that supplies
  neither gets an exact-sized result under `:output`. The optional tail drains
  the target's own release under `:tail`."
  (:require [omkamra.dsp.instance :as instance]
            [omkamra.dsp.numbers :as numbers]
            [omkamra.dsp.render-target :as render-target]
            [omkamra.dsp.sequencer :as sequencer]))

;; ---------------------------------------------------------------------------
;; Portable buffer helpers
;; ---------------------------------------------------------------------------

(defn- refuse!
  [message data]
  (throw (ex-info message data)))

(defn- real-array?
  [f64? value]
  #?(:clj (if f64?
            (instance? (class (double-array 0)) value)
            (instance? (class (float-array 0)) value))
     :cljs (if f64?
             (instance? js/Float64Array value)
             (instance? js/Float32Array value))))

(defn- channel-at
  [value index]
  #?(:clj (nth value index)
     :cljs (if (array? value) (aget value index) (nth value index))))

(defn- indexed-value?
  [value]
  (and (some? value)
       (or (vector? value)
           #?(:clj (.isArray (class value))
              :cljs (array? value)))))

(defn- block?
  "True when `value` is a mono real array, or an index of `channels` real arrays."
  [f64? channels value]
  (if (= 1 (long channels))
    (real-array? f64? value)
    (and (indexed-value? value)
         (not (real-array? f64? value))
         (= (long channels) (long (numbers/value-length value)))
         (loop [index 0]
           (if (< index (long channels))
             (if (real-array? f64? (channel-at value index))
               (recur (inc index))
               false)
             true)))))

(defn- block-length
  [channels value]
  (if (= 1 (long channels))
    (numbers/value-length value)
    (numbers/value-length (channel-at value 0))))

(defn- new-block
  [f64? channels frames]
  (if (= 1 (long channels))
    (numbers/real-array f64? frames)
    #?(:clj (if f64?
              (make-array Double/TYPE (int channels) (int frames))
              (make-array Float/TYPE (int channels) (int frames)))
       :cljs (let [channels (long channels)
                   block (js/Array. channels)]
               (dotimes [index channels]
                 (aset block index (numbers/real-array f64? frames)))
               block))))

(defn- block-sample
  [channels block channel index]
  (if (= 1 (long channels))
    (aget block index)
    (aget (channel-at block channel) index)))

(defn- copy-block!
  [channels dest dest-offset source frames]
  (if (= 1 (long channels))
    (dotimes [index frames]
      (aset dest (+ (long dest-offset) index) (aget source index)))
    (dotimes [channel channels]
      (let [to (channel-at dest channel)
            from (channel-at source channel)]
        (dotimes [index frames]
          (aset to (+ (long dest-offset) index) (aget from index)))))))

(defn- copy-into
  "Copy `length` values of `source` starting at `offset` into `dest`."
  [channels dest source offset length]
  (if (= 1 (long channels))
    (dotimes [index length]
      (aset dest index (numbers/value-at source (+ (long offset) index))))
    (dotimes [channel channels]
      (let [to (channel-at dest channel)
            from (channel-at source channel)]
        (dotimes [index length]
          (aset to index (numbers/value-at from (+ (long offset) index))))))))

(defn- values-count
  [values]
  (cond
    (nil? values) 0
    (number? values) 1
    :else (numbers/value-length values)))

(defn- slice-values
  "`length` values of a host sequence starting at `offset`, as a vector."
  [values offset length]
  (let [end (min (long (values-count values)) (+ (long offset) (long length)))]
    (loop [index (long offset)
           result (transient [])]
      (if (< index end)
        (recur (inc index) (conj! result (numbers/value-at values index)))
        (persistent! result)))))

(defn- slice-controls
  "One block's worth of a `{control value-or-curve}` map: a number is sliced as
  a broadcast curve when `broadcast?`, and passed through otherwise. A lane
  region wants a sequence (the flattener indexes it), a shared region accepts a
  bare number as a broadcast."
  [m offset frames broadcast?]
  (when m
    (into {}
          (map (fn [[control values]]
                 [control (cond
                            (number? values) (if broadcast?
                                               (vec (repeat (long frames) values))
                                               values)
                            :else (slice-values values offset frames))]))
          m)))

(defn- curve-length
  [values]
  (cond
    (nil? values) 0
    (number? values) ##Inf
    :else (values-count values)))

(defn- finite?
  [sample]
  #?(:clj (Double/isFinite (double sample))
     :cljs (js/isFinite sample)))

(defn- absolute
  [sample]
  #?(:clj (Math/abs (double sample))
     :cljs (js/Math.abs sample)))

;; ---------------------------------------------------------------------------
;; The chunk loop
;; ---------------------------------------------------------------------------

(defn- quiet-frame?
  "A frame is quiet when every output channel is finite and at or below
  `threshold`; a NaN or an infinity is never quiet."
  [channels block frame threshold]
  (loop [channel 0]
    (if (< channel (long channels))
      (let [sample (block-sample channels block channel frame)]
        (if (and (finite? sample)
                 (<= (absolute sample) (double threshold)))
          (recur (inc channel))
          false))
      true)))

(defn- quiet-run
  "How many frames of `block` the render should keep before the tail is quiet:
  the index just past the `:quiet-frames`-th consecutive quiet frame, or the
  whole block when it never goes quiet."
  [tail channels block frames]
  (loop [index 0
         quiet 0]
    (if (< index (long frames))
      (if (quiet-frame? channels block index (:threshold tail))
        (let [quiet (inc quiet)]
          (if (>= quiet (long (:quiet-frames tail)))
            (inc index)
            (recur (inc index) quiet)))
        (recur (inc index) 0))
      frames)))

(defn- trim-block
  [f64? channels block frames]
  (if (= 1 (long channels))
    #?(:clj (if f64?
              (java.util.Arrays/copyOf ^doubles block (int (long frames)))
              (java.util.Arrays/copyOf ^floats block (int (long frames))))
       :cljs (.slice block 0 (long frames)))
    (let [trimmed (new-block f64? channels frames)]
      (copy-block! channels trimmed 0 block frames)
      trimmed)))

(defn- run-bounce!
  "The one chunk loop both bounces use.

  `render-chunk!` renders one block: `(render-chunk! chunk offset frames phase)`
  where `phase` is `:main` or `:tail`. `plan` carries the resolved shape."
  [render-chunk!
   {:keys [channels f64? block-size main-frames output on-chunk on-progress
           cancelled? tail materialize?]
    :or {block-size 512}}]
  (let [channels (long channels)
        block-size (long block-size)
        main-frames (long main-frames)
        fixed (when (= :fixed (:kind tail)) (long (:frames tail)))
        threshold? (= :threshold (:kind tail))
        max-tail (cond
                   (= :fixed (:kind tail)) (long (:frames tail))
                   threshold? (long (:max-frames tail))
                   :else 0)
        allocated (when materialize? (new-block f64? channels (+ main-frames max-tail)))
        dest (or output allocated)
        chunk (new-block f64? channels block-size)
        rendered (volatile! 0)
        main-rendered (volatile! 0)
        tail-rendered (volatile! 0)
        cancelled (volatile! false)
        emit! (fn [offset frames]
                (when on-chunk (on-chunk chunk offset frames))
                (when dest (copy-block! channels dest offset chunk frames)))
        ;; `:offset` is cumulative across both phases, so it is non-decreasing and
        ;; `:total-frames` is the overall bound (main plus the tail's bound): an
        ;; event is self-consistent at every step, including inside a tail drain.
        overall-total (+ main-frames max-tail)
        progress (fn [phase frames]
                   (when on-progress
                     (on-progress {:phase phase
                                   :offset (long @rendered)
                                   :frames (long frames)
                                   :total-frames (long overall-total)})))
        stop? (fn []
                (if (and cancelled? (cancelled?))
                  (do (vreset! cancelled true) true)
                  false))]
    ;; Main phase.
    (loop [offset 0]
      (when (and (< offset main-frames) (not @cancelled))
        (if (stop?)
          nil
          (let [frames (min block-size (- main-frames offset))]
            (render-chunk! chunk offset frames :main)
            (emit! offset frames)
            (vswap! rendered + frames)
            (vswap! main-rendered + frames)
            (progress :main frames)
            (recur (+ offset frames))))))
    ;; Tail phase.
    (when (and (not @cancelled) tail)
      (case (:kind tail)
        :fixed
        (loop [offset 0]
          (when (and (< offset fixed) (not @cancelled))
            (if (stop?)
              nil
              (let [frames (min block-size (- fixed offset))]
                (render-chunk! chunk offset frames :tail)
                (emit! (+ main-frames offset) frames)
                (vswap! rendered + frames)
                (vswap! tail-rendered + frames)
                (progress :tail frames)
                (recur (+ offset frames))))))

        :threshold
        (loop [tail-frames 0]
          (if (or (>= tail-frames max-tail) @cancelled)
            nil
            (if (stop?)
              nil
              (let [frames (min block-size (- max-tail tail-frames))
                    quiet (do (render-chunk! chunk tail-frames frames :tail)
                              (quiet-run tail channels chunk frames))]
                (emit! (+ main-frames tail-frames) quiet)
                (vswap! rendered + quiet)
                (vswap! tail-rendered + quiet)
                (progress :tail quiet)
                (when (= quiet (long frames))
                  (recur (+ tail-frames frames)))))))))
    (cond-> {:frames (long @rendered)
             :main-frames (long @main-rendered)
             :tail-frames (long @tail-rendered)
             :channels channels
             :precision (if f64? :f64 :f32)
             :cancelled? (boolean @cancelled)}
      dest (assoc :output
                  (if (and allocated (< (long @rendered)
                                        (long (block-length channels allocated))))
                    (trim-block f64? channels allocated @rendered)
                    dest)))))

;; ---------------------------------------------------------------------------
;; Option normalization
;; ---------------------------------------------------------------------------

(defn- normalize-tail
  "Validate and canonicalize a `:tail` option."
  [tail]
  (cond
    (or (nil? tail) (= :none tail)) nil
    (not (map? tail))
    (refuse! "a :tail policy is a map or :none" {:tail tail})
    (contains? tail :fixed-frames)
    (let [frames (:fixed-frames tail)]
      (when-not (integer? frames)
        (refuse! ":fixed-frames must be an integer" {:fixed-frames frames}))
      (when (neg? (long frames))
        (refuse! ":fixed-frames must not be negative" {:fixed-frames frames}))
      {:kind :fixed :frames (long frames)})
    (contains? tail :max-frames)
    (let [max-frames (:max-frames tail)
          threshold (:threshold tail 0.0)
          quiet-frames (get tail :quiet-frames 1)]
      (when-not (integer? max-frames)
        (refuse! ":max-frames must be an integer" {:max-frames max-frames}))
      (when (neg? (long max-frames))
        (refuse! ":max-frames must not be negative" {:max-frames max-frames}))
      (when-not (and (number? threshold) (finite? threshold) (not (neg? threshold)))
        (refuse! ":threshold must be a finite, non-negative number"
                 {:threshold threshold}))
      (when-not (and (integer? quiet-frames) (pos? (long quiet-frames)))
        (refuse! ":quiet-frames must be a positive integer"
                 {:quiet-frames quiet-frames}))
      {:kind :threshold
       :max-frames (long max-frames)
       :threshold (double threshold)
       :quiet-frames (long quiet-frames)})
    (contains? tail :threshold)
    (refuse! "a threshold tail needs :max-frames to bound the drain"
             {:tail tail})
    :else
    (refuse! "unrecognized :tail policy"
             {:tail tail :expected [:none {:fixed-frames 0} {:max-frames 0}]})))

(defn- tail-bound
  [tail]
  (case (:kind tail)
    :fixed (:frames tail)
    :threshold (:max-frames tail)
    0))

(defn- check-main-controls!
  "Validate the main-phase automation up front: a per-frame curve must cover
  `:frames`, or the trailing frames would read a silently truncated slice."
  [lanes shared frames]
  (doseq [[kind values] [[:lanes lanes] [:shared shared]]
          [control curve] (or values {})
          :when (not (number? curve))]
    (when (< (long (curve-length curve)) (long frames))
      (refuse! (str "a " (name kind) " curve is shorter than :frames")
               {:control control :required (long frames)
                :length (long (curve-length curve))}))))

(defn- check-tail-controls!
  [tail tail-lanes tail-shared abi]
  (when tail
    (let [required-lanes (mapv :name (filter :required? (:lanes abi)))
          required-shared (mapv :name (filter :required? (:shared abi)))
          bound (long (tail-bound tail))]
      (when (and (seq required-lanes) (nil? tail-lanes))
        (refuse! (str "a non-:none tail needs :tail-lanes for this process's"
                      " required lanes")
                 {:lanes required-lanes}))
      (when (and (seq required-shared) (nil? tail-shared))
        (refuse! (str "a non-:none tail needs :tail-shared for this process's"
                      " required shared controls")
                 {:shared required-shared}))
      (doseq [[kind values] [[:tail-lanes tail-lanes] [:tail-shared tail-shared]]
              [control curve] (or values {})
              :when (not (number? curve))]
        (when (< (long (curve-length curve)) bound)
          (refuse! (str "a " (name kind) " curve is shorter than the tail")
                   {:control control :required bound
                    :length (long (curve-length curve))}))))))

;; ---------------------------------------------------------------------------
;; bounce-process!
;; ---------------------------------------------------------------------------

(defn bounce-process!
  "Render a `dsp/process!` holder offline, in blocks.

  `holder` is a compiled process artifact or an instance (the interpreter, JVM,
  or the browser's synchronous JS/Wasm runner). `options`:

  - `:frames`      total main-phase frames; inferred from `:input` when absent;
  - `:sample-rate` positive number (required);
  - `:block-size`  positive int (default 512), capped by the target's own limits;
  - `:input`       optional mono or planar input block, at the process's input
                   width and precision, at least `:frames` long;
  - `:controls`    positional control vector (default `[]`);
  - `:lanes`       `{lane curve}` per-frame automation, sliced per block;
  - `:shared`      `{control value}`; a number broadcasts, a curve is sliced;
  - `:output`      caller-owned output block (mutually exclusive with `:on-chunk`);
  - `:on-chunk`    `(fn [chunk offset frames])` streaming sink, `chunk` reused;
  - `:tail`        `:none` (default), `{:fixed-frames n}`, or
                   `{:max-frames n :threshold eps :quiet-frames q}`;
  - `:tail-lanes`/`:tail-shared` tail automation for required controls;
  - `:on-progress` `(fn [{:keys [phase offset frames total-frames]}])` per block;
  - `:cancelled?`  a 0-arg predicate checked before each block.

  Returns `{:frames :main-frames :tail-frames :channels :precision :cancelled?}`
  plus `:output` when the samples were materialized."
  ([holder] (bounce-process! holder {}))
  ([holder {:keys [frames sample-rate block-size input controls lanes shared
                   output on-chunk tail on-progress cancelled?
                   tail-lanes tail-shared]
            :or {block-size 512}}]
   (let [artifact (or (:artifact holder) holder)
         abi (:abi artifact)]
     (when-not (= :process (:entry artifact))
       (refuse! "bounce-process! expects a process artifact"
                {:entry (:entry artifact) :target (:target artifact)}))
     (let [output-channels (long (get-in abi [:outputs 0 :channels]
                                         (get-in abi [:channels :count] 1)))
           input-channels (long (get-in abi [:inputs 0 :channels] 1))
           precision (or (:precision abi) (get-in abi [:physical-type :precision]))
           f64? (= :f64 precision)
           has-input? (boolean (seq (:inputs abi)))
           lane-count (count (:lanes abi))
           shared-count (count (:shared abi))
           lanes-used? (boolean (seq lanes))
           shared-used? (boolean (seq shared))
           wasm? (= :wasm (:target artifact))
           frame-capacity (long (or (:frame-capacity abi)
                                    (get-in artifact [:ir :frame-capacity])
                                    (get-in artifact [:memory :frame-capacity])
                                    (:lane-stride abi)
                                    1))
           lane-stride (long (:lane-stride abi))
           shared-stride (long (:shared-stride abi))
           _ (when-not (and (number? sample-rate) (pos? sample-rate))
               (refuse! "bounce-process! needs a positive :sample-rate"
                        {:sample-rate sample-rate}))
           ;; Validated before the cast: a nil or non-integer `:block-size` must
           ;; refuse rather than truncate or throw a raw cast error.
           _ (when-not (and (integer? block-size) (pos? (long block-size)))
               (refuse! "bounce-process! needs a positive integer :block-size"
                        {:block-size block-size}))
           block-size (long (apply min (long block-size)
                                   (cond-> []
                                     (or wasm? lanes-used? shared-used?)
                                     (conj frame-capacity)
                                     (and lanes-used? (pos? lane-count))
                                     (conj lane-stride)
                                     (and shared-used? (pos? shared-count))
                                     (conj shared-stride))))
           _ (when (and output on-chunk)
               (refuse! "bounce-process! takes :output or :on-chunk, not both" {}))
           _ (when (and (some? input) (not has-input?))
               (refuse! "this process is a generator; it declares no input port"
                        {:inputs (mapv :id (:inputs abi))}))
           ;; Validated before the cast, so `1.5` refuses rather than truncating.
           _ (when (and (some? frames) (not (integer? frames)))
               (refuse! "bounce-process! :frames must be an integer"
                        {:frames frames}))
           frames (cond
                    (some? frames) (long frames)
                    (some? input) (long (block-length input-channels input))
                    :else nil)
           _ (when (nil? frames)
               (refuse! "bounce-process! needs :frames, or an :input to infer it"
                        {}))
           _ (when (neg? frames)
               (refuse! "bounce-process! :frames must not be negative"
                        {:frames frames}))
           _ (when (and (some? input)
                        (not (block? f64? input-channels input)))
               (refuse! "bounce-process! :input is not a real block at the process's precision"
                        {:precision precision :input-channels input-channels}))
           _ (when (and (some? input) (< (long (block-length input-channels input))
                                         frames))
               (refuse! "bounce-process! :input is shorter than :frames"
                        {:frames frames
                         :length (long (block-length input-channels input))}))
           tail (normalize-tail tail)
           _ (check-tail-controls! tail tail-lanes tail-shared abi)
           _ (check-main-controls! lanes shared frames)
           tail-bound (long (tail-bound tail))
           ;; The shape is checked before the length: `block-length` on a
           ;; non-block would crash rather than name the argument.
           _ (when (and output
                        (not (block? f64? output-channels output)))
               (refuse! "bounce-process! :output is not a real block at the process's precision"
                        {:precision precision :output-channels output-channels}))
           _ (when (and output (< (long (block-length output-channels output))
                                  (+ frames tail-bound)))
               (refuse! "bounce-process! :output is shorter than the render"
                        {:required (+ frames tail-bound)
                         :length (long (block-length output-channels output))}))
           controls (or controls [])
           _ (when-not (= (count controls) (count (:controls abi)))
               (refuse! "bounce-process! :controls does not match the process ABI"
                        {:expected (count (:controls abi))
                         :actual (count controls)}))
           input-scratch (when has-input?
                           (new-block f64? input-channels block-size))
           tail-input (when has-input? (new-block f64? input-channels block-size))
           render-chunk!
           (fn [chunk offset frames phase]
             (let [tail? (= :tail phase)
                   lane-values (if tail?
                                 (slice-controls tail-lanes offset frames true)
                                 (slice-controls lanes offset frames true))
                   shared-values (if tail?
                                   (slice-controls tail-shared offset frames false)
                                   (slice-controls shared offset frames false))]
               (when (and has-input? (not tail?) (some? input))
                 (copy-into input-channels input-scratch input offset frames))
               (instance/process!
                holder
                (cond-> {:output chunk
                         :frames frames
                         :sample-rate sample-rate
                         :controls controls}
                  has-input? (assoc :input (if tail? tail-input input-scratch))
                  (some? lane-values) (assoc :lanes lane-values)
                  (some? shared-values) (assoc :shared shared-values)))))]
       (run-bounce! render-chunk!
                    {:channels output-channels
                     :f64? f64?
                     :block-size block-size
                     :main-frames frames
                     :output output
                     :on-chunk on-chunk
                     :on-progress on-progress
                     :cancelled? cancelled?
                     :tail tail
                     :materialize? (and (nil? output) (nil? on-chunk))})))))

;; ---------------------------------------------------------------------------
;; bounce-target!
;; ---------------------------------------------------------------------------

(defn- target-shape
  [target]
  (if (sequencer/sequencer? target)
    {:channels (sequencer/sequencer-channels target)
     :f64? (sequencer/sequencer-f64? target)
     :max-block-frames (sequencer/sequencer-max-block-frames target)
     :render! (fn [output frames sample-rate]
                (sequencer/render! target output frames sample-rate))}
    (if (render-target/render-target? target)
      {:channels (render-target/target-channels target)
       :f64? (render-target/target-f64? target)
       :max-block-frames (render-target/target-max-block-frames target)
       :render! (fn [output frames sample-rate]
                  (render-target/target-render! target output frames sample-rate))}
      (refuse! "bounce-target! expects a RenderTarget or a Sequencer"
               {:value target}))))

(defn bounce-target!
  "Render a `RenderTarget` or `Sequencer` offline, in blocks.

  The options are `bounce-process!`'s minus the process-only ones: `:frames`,
  `:sample-rate`, `:block-size` (capped by the target's own maximum),
  `:output`/`:on-chunk`, `:tail`, `:on-progress`, and `:cancelled?`. `:input`,
  `:controls`, `:lanes`, and `:shared` are refused: a target renders the events
  already queued in it.

  Returns the same shape as `bounce-process!`."
  ([target] (bounce-target! target {}))
  ([target {:keys [frames sample-rate block-size output on-chunk tail
                   on-progress cancelled?]
            :or {block-size 512}
            :as options}]
   (doseq [key [:input :controls :lanes :shared]]
     (when (contains? options key)
       (refuse! (str "bounce-target! has no " key "; it drives queued events")
                {:option key})))
   (let [{:keys [channels f64? max-block-frames render!]} (target-shape target)]
     (when-not (and (integer? frames) (not (neg? frames)))
       (refuse! "bounce-target! needs a non-negative integer :frames"
                {:frames frames}))
     (when-not (and (number? sample-rate) (pos? sample-rate))
       (refuse! "bounce-target! needs a positive :sample-rate"
                {:sample-rate sample-rate}))
     (when-not (and (integer? block-size) (pos? block-size))
       (refuse! "bounce-target! needs a positive :block-size"
                {:block-size block-size}))
     (when (and output on-chunk)
       (refuse! "bounce-target! takes :output or :on-chunk, not both" {}))
     (let [block-size (long (min (long block-size) (long max-block-frames)))
           tail (normalize-tail tail)
           tail-bound (long (tail-bound tail))
           _ (when (and output (not (block? f64? channels output)))
               (refuse! "bounce-target! :output is not a real block at the target's precision"
                        {:precision (if f64? :f64 :f32) :channels channels}))
           _ (when (and output (< (long (block-length channels output))
                                  (+ (long frames) tail-bound)))
               (refuse! "bounce-target! :output is shorter than the render"
                        {:required (+ (long frames) tail-bound)
                         :length (long (block-length channels output))}))]
       (run-bounce! (fn [chunk _offset frames _phase]
                      (render! chunk frames sample-rate))
                    {:channels channels
                     :f64? f64?
                     :block-size block-size
                     :main-frames frames
                     :output output
                     :on-chunk on-chunk
                     :on-progress on-progress
                     :cancelled? cancelled?
                     :tail tail
                     :materialize? (and (nil? output) (nil? on-chunk))})))))
