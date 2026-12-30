(ns omkamra.dsp.sequencer
  "The sequencing layer: one timeline driving one or more render targets (M1/M2).

  A `Sequencer` runs render targets against a single monotonic timeline. It owns
  the ingress queue (`omkamra.dsp.event`), the block-relative segmentation
  (`omkamra.dsp.schedule`), and the **dispatcher**: a map from an event's trigger
  (`:type`) to a handler `(fn [definition state event] state')`.

  **A target, not a pool (N3).** What a sequencer renders is a `RenderTarget`
  (`omkamra.dsp.render-target`): a voice pool, a live instrument, or anything
  else a host implements the protocol for. It used to take pools and tell a
  single one from a map of them with `(map? pool-or-pools)` — which is wrong in
  both directions, because a live instrument is a map too. The sequencer now asks
  `render-target?` first and only then reads a `{name target}` routing map, so
  one API drives a mono pool, a stereo pool, and a live stereo instrument, and
  the width and precision the targets declare are what its buffers are allocated
  from.

  **One timeline, several targets.** A modular piece has several targets on one
  timeline, routed by channel: the state carries `:targets` and a `:routing`
  table, and every target is rendered into the sequencer's scratch and summed,
  because a target clears its output before mixing. One scheduler cuts the block
  at the union of every event frame, so the targets share one clock. Targets
  that disagree on channel width or precision are refused here, at construction,
  rather than inside a kernel on the first block.

  **Handlers reduce the state.** The built-in `:note-on`/`:note-off` handlers
  start and release voices on the target an event routes to, through the
  protocol; `:parameter` sets a shared parameter on every target that declares
  it. A host adds its own triggers through `:handlers`, and a handler returns a
  (possibly changed) state — it sees the whole sequencer state, so it can touch
  any target, parameter, or assignment. Handlers run off the audio thread, in
  ingress order.

  **Modulation is per segment.** A target that modulates its controls (the live
  instrument, whose host attaches a matrix step) does it inside
  `target-render!`, which the sequencer calls once per segment. So an event
  landing mid-block re-derives the controls before the frames that follow it and
  the audio is bit-identical whatever the block size, exactly as the DSP state
  already is.

  **Allocation.** `sequencer` allocates the queue, scheduler, and scratch;
  `submit!` is the producer side and may allocate. `render!`'s own bookkeeping
  allocates nothing: it writes the segment loop out rather than delegating to
  `schedule/render-block!`, which builds a context map and two closures per call
  -- a per-segment map is exactly what a block must not build. What is left is at
  the API boundary, and the loop is written to leave it there: a `long` handed to
  a `Var` is boxed *at the call site*, so the scheduler's own values are kept as
  the objects it returned instead of being unboxed and boxed again. The rest is
  inside the target."
  (:require [omkamra.dsp.error :as error]
            [omkamra.dsp.event :as event]
            [omkamra.dsp.kernels.mixing :as mixing]
            [omkamra.dsp.render-target :as render-target]
            [omkamra.dsp.schedule :as schedule]))

;; ---------------------------------------------------------------------------
;; The trigger handlers
;; ---------------------------------------------------------------------------

(defn- routed-target
  "The target an event routes to, or nil when the routing table does not cover
  its channel."
  [state event]
  (let [routing (:routing state)
        channel (long (or (:channel event) 0))
        key (get routing channel (:default routing))]
    (get (:targets state) key)))

(defn note-on-handler
  "The built-in `:note-on` handler: start `note` on the routed target.
  `(fn [definition state event] state')`."
  [_definition state event]
  (when-let [target (routed-target state event)]
    (render-target/target-note-on! target (long (:note event))
                                   (double (:velocity event))
                                   (long (:channel event))))
  state)

(defn note-off-handler
  "The built-in `:note-off` handler: release `note` on the routed target."
  [_definition state event]
  (when-let [target (routed-target state event)]
    (render-target/target-note-off! target (long (:note event))
                                    (long (:channel event))))
  state)

(defn parameter-handler
  "The built-in `:parameter` handler: set `:name` to `:value` on every target.

  An event names a parameter, not a target: a target that does not declare
  `:name` as a `:shared` parameter ignores it, so one event reaches the targets
  that read it and no others."
  [_definition state event]
  (let [name (:name event)
        value (:value event)]
    ;; `reduce-kv` rather than `doseq` over the map: the latter destructures a
    ;; `MapEntry` per target, and this handler runs on the audio path.
    (reduce-kv (fn [_ _ target]
                 (render-target/target-set-shared-parameter! target name value))
               nil
               (:targets state)))
  state)

(def built-in-handlers
  "The runtime's own event handlers, keyed by an event's `:type`."
  {:note-on note-on-handler
   :note-off note-off-handler
   :parameter parameter-handler})

(defn handle!
  "Apply `event` through `dispatcher`, returning the new state.

  An event whose type has no handler leaves the state unchanged, so a host may
  ignore event types it does not use."
  [dispatcher definition state event]
  (if-let [handler (get dispatcher (:type event))]
    (handler definition state event)
    state))

;; ---------------------------------------------------------------------------
;; The sequencer
;; ---------------------------------------------------------------------------

(defn- normalize-targets
  "The `name -> target` map a sequencer renders.

  Capability first (N3): a single target -- a live instrument and a pool alike --
  is one unnamed target, and only what is left is read as a routing map."
  [pool-or-targets]
  (cond
    (render-target/render-target? pool-or-targets) {:main pool-or-targets}
    (map? pool-or-targets) pool-or-targets
    :else (throw (ex-info "a sequencer needs a render target or a map of them"
                          (error/envelope :invalid-synth
                                          {:value pool-or-targets})))))

(defn- normalize-routing
  [routing targets]
  (let [routing (or routing {:default (first (keys targets))})]
    (doseq [[channel key] routing]
      (when-not (= :default channel)
        (when-not (contains? targets key)
          (throw (ex-info "the sequencer's routing table names an unknown target"
                          (error/envelope :invalid-synth
                                          {:channel channel :target key
                                           :targets (vec (keys targets))}))))))
    (when-not (contains? routing :default)
      (let [missing (remove (set (keys routing)) (range 16))]
        (when (seq missing)
          (throw (ex-info "the sequencer's routing table leaves channels unrouted"
                          (error/envelope :invalid-synth
                                          {:missing (vec missing)}))))))
    routing))

(defn- target-shape
  "The channel width and precision a set of targets must share, or a refusal.

  A sequencer renders one block, so every target has to agree about its shape;
  the check is here, before audio starts, rather than as a class cast inside a
  kernel on the first block. It is also what makes the sequencer's own scratch
  and copy width-agnostic: one number decides whether a block is a flat array or
  a plan of them."
  [targets]
  (let [entries (vec targets)
        [first-key first-target] (first entries)
        channels (long (render-target/target-channels first-target))
        f64? (boolean (render-target/target-f64? first-target))]
    (doseq [[key target] entries]
      (let [width (long (render-target/target-channels target))
            target-f64? (boolean (render-target/target-f64? target))]
        (when-not (= channels width)
          (throw (ex-info "the sequencer's targets disagree on their channel width"
                          (error/envelope :invalid-synth
                                          {:target key :expected channels
                                           :target-channels width
                                           :first first-key}))))
        (when-not (= f64? target-f64?)
          (throw (ex-info "the sequencer's targets disagree on their precision"
                          (error/envelope :invalid-synth
                                          {:target key
                                           :expected (if f64? :f64 :f32)
                                           :target-f64? (if target-f64? :f64 :f32)
                                           :first first-key}))))))
    {:channels channels :f64? f64?}))

(defn- make-frame-cell
  "The frame counter: one mutable cell, so advancing the timeline boxes nothing."
  []
  #?(:clj (long-array 1)
     :cljs (js/Float64Array. 1)))

(defn- make-target-cache
  "The render order cache: `[the targets map it describes, its ordered targets]`.

  `vals` and `vec` together cost this JVM about 300 bytes a block, which a
  sequencer rendering thousands of blocks a second cannot spend on a list that
  almost never changes. The cache is refreshed only when the state's `:targets`
  map is no longer the one it describes, so a handler that replaces the map is
  still honoured; the identity check itself allocates nothing."
  []
  (object-array 2))

(deftype Sequencer
         [definition state dispatcher queue scheduler frame max-block-frames
          channels scratch pool-scratch f64? target-cache])

(defn- set-frame!
  [^Sequencer sequencer frame]
  #?(:clj (aset ^longs (.-frame sequencer) 0 (long frame))
     :cljs (aset (.-frame sequencer) 0 frame)))

(defn sequencer
  "Create a sequencer over one render target, or a map of `name -> target`.

  A target is a `RenderTarget` (`omkamra.dsp.render-target`) -- a voice pool or
  a live instrument. A map is read as targets only when it is not itself a
  target, so a live instrument passed directly is one target, not a table of
  pools.

  `:routing` maps a MIDI channel (0..15) to a target name; `:default` names the
  target for every unrouted channel (the first target when nothing is given).
  `:definition` is the instrument definition handlers may read; `:handlers` adds
  or overrides event handlers; `:capacity` bounds the ingress queue (default
  1024); `:precision`, when given, must agree with the targets'. Every buffer is
  allocated here, at the targets' width and the smallest of their frame limits."
  ([pool-or-targets] (sequencer pool-or-targets {}))
  ([pool-or-targets {:keys [capacity precision definition routing handlers]
                     :or {capacity 1024}}]
   (let [targets (normalize-targets pool-or-targets)]
     (when (empty? targets)
       (throw (ex-info "a sequencer needs at least one render target"
                       (error/envelope :invalid-synth {}))))
     (let [{:keys [channels f64?]} (target-shape targets)
           _ (when (and precision (not= (= :f64 precision) f64?))
               (throw (ex-info "the sequencer's precision does not match its targets"
                               (error/envelope :invalid-synth
                                               {:precision precision
                                                :targets (if f64? :f64 :f32)}))))
           max-block-frames (long (apply min (map render-target/target-max-block-frames
                                                  (vals targets))))
           queue (event/event-queue capacity)
           state {:targets targets
                  :routing (normalize-routing routing targets)}]
       (Sequencer. definition (atom state)
                   (merge built-in-handlers handlers)
                   queue (schedule/scheduler queue)
                   (make-frame-cell) max-block-frames channels
                   (mixing/scratch-buffer f64? channels max-block-frames)
                   (mixing/scratch-buffer f64? channels max-block-frames)
                   f64? (make-target-cache))))))

(defn sequencer?
  "True when `value` is a sequencer."
  [value]
  (instance? Sequencer value))

(defn sequencer-channels
  "How many output channels this sequencer renders."
  [^Sequencer sequencer]
  (.-channels sequencer))

(defn sequencer-f64?
  "True when this sequencer's buffers hold doubles rather than floats."
  [^Sequencer sequencer]
  (.-f64? sequencer))

(defn sequencer-max-block-frames
  "The longest block this sequencer guarantees it can render."
  [^Sequencer sequencer]
  (.-max-block-frames sequencer))

(defn sequencer-targets
  "The `name -> target` map this sequencer drives."
  [^Sequencer sequencer]
  (:targets @(.-state sequencer)))

(defn sequencer-target
  "The first target this sequencer drives, for the single-target case."
  [^Sequencer sequencer]
  (val (first (:targets @(.-state sequencer)))))

(defn sequencer-state
  "The handler state, for a host that inspects or seeds it."
  [^Sequencer sequencer]
  @(.-state sequencer))

(defn sequencer-queue
  "The ingress queue, for a producer that wants to push directly."
  [^Sequencer sequencer]
  (.-queue sequencer))

(defn current-frame
  "The absolute frame the sequencer will render next."
  [^Sequencer sequencer]
  #?(:clj (long (aget ^longs (.-frame sequencer) 0))
     :cljs (aget (.-frame sequencer) 0)))

(defn submit!
  "Enqueue `event`, returning `:accepted`, `:dropped-oldest`, or `:rejected`.

  `now` is the sequencer's current frame, so the overflow policy drops the
  oldest *future* event and never one already due."
  [^Sequencer sequencer event]
  (event/push-event! (.-queue sequencer) event (current-frame sequencer)))

;; ---------------------------------------------------------------------------
;; Rendering
;; ---------------------------------------------------------------------------

(defn- add-into!
  "Add `frames` samples of every channel of `source` into `dest`, in place."
  [channels f64? dest source frames]
  (if (= 1 channels)
    (let [frames (long frames)]
      (if f64?
        (let [^doubles out dest
              ^doubles src source]
          (dotimes [index frames]
            (aset out index (+ (aget out index) (aget src index)))))
        (let [^floats out dest
              ^floats src source]
          (dotimes [index frames]
            (aset out index (+ (aget out index) (aget src index)))))))
    (dotimes [channel channels]
      (add-into! 1 f64? (mixing/channel-of channels dest channel)
                 (mixing/channel-of channels source channel) frames))))

(defn- render-targets!
  "Render every target in `ordered` into `dest`, summing them.

  A target clears its output before mixing, so the first renders straight into
  `dest` and the rest render into `scratch` and are added -- at every channel.

  `ordered` is a vector the caller has already built once per block: taking it as
  a sequence would walk a fresh seq per segment."
  [ordered scratch channels f64? dest frames sample-rate]
  (let [targets (count ordered)]
    (when (pos? targets)
      (render-target/target-render! (nth ordered 0) dest frames sample-rate)
      (loop [index 1]
        (when (< index targets)
          (render-target/target-render! (nth ordered index) scratch frames
                                        sample-rate)
          (add-into! channels f64? dest scratch frames)
          (recur (inc index)))))))

(defn- ordered-targets
  "The targets to render, in order, from `cache`.

  Reads the state every block, as `schedule/render-block!` does -- a handler that
  replaced `:targets` takes effect on the next block -- but rebuilds the list only
  when the map is a different one."
  [^Sequencer sequencer ^objects cache]
  (let [targets (:targets @(.-state sequencer))
        seen (aget cache 0)]
    (if (identical? targets seen)
      (aget cache 1)
      (let [ordered (vec (vals targets))]
        (aset cache 0 targets)
        (aset cache 1 ordered)
        ordered))))

(defn- dispatch-segment!
  "Apply every event due at `segment`, in ingress order, through the dispatcher,
  updating the handler state in place."
  [^Sequencer sequencer segment]
  (let [dispatcher (.-dispatcher sequencer)
        definition (.-definition sequencer)
        state-cell (.-state sequencer)]
    (dotimes [index (long (schedule/segment-event-count segment))]
      (reset! state-cell
              (handle! dispatcher definition @state-cell
                       (schedule/segment-event segment index))))))

(defn render!
  "Render `frames` samples into `output`, starting at the sequencer's frame.

  Every event due inside the block is dispatched, through the dispatcher, at its
  exact frame. `output` is a mono array or a planar block, at the targets' width
  and precision. The sequencer's frame advances by `frames`, so consecutive
  calls continue the timeline.

  The segment loop is written out here instead of delegating to
  `schedule/render-block!`, whose context map is built per segment; the
  scheduler's primitives are the same ones that entry uses. A segment that does
  not start the block renders into the sequencer's scratch and is copied back,
  so a target always renders at the start of its buffer either way."
  ([sequencer output frames] (render! sequencer output frames 48000.0))
  ([^Sequencer sequencer output frames sample-rate]
   (let [scheduler (.-scheduler sequencer)
         channels (.-channels sequencer)
         f64? (.-f64? sequencer)
         scratch (.-scratch sequencer)
         pool-scratch (.-pool-scratch sequencer)
         start (current-frame sequencer)
         ordered (ordered-targets sequencer (.-target-cache sequencer))]
     (schedule/begin-block! scheduler start frames)
     (loop []
       (if-let [segment (schedule/next-segment! scheduler)]
         (let [;; These stay the objects the scheduler returned. Unboxing them
               ;; with `long` and handing the primitive to a `Var` would box a
               ;; fresh one per segment, which is the cost this loop exists to
               ;; avoid; `pos?` and `zero?` read a boxed number for free.
               offset (schedule/segment-offset segment)
               segment-frames (schedule/segment-frames segment)]
           (dispatch-segment! sequencer segment)
           (when (pos? segment-frames)
             (if (zero? offset)
               (render-targets! ordered pool-scratch channels f64? output
                                segment-frames sample-rate)
               (do (render-targets! ordered pool-scratch channels f64?
                                    scratch segment-frames sample-rate)
                   (schedule/copy-range! channels scratch 0 output offset
                                         segment-frames))))
           (recur))
         nil))
     (set-frame! sequencer (+ start (long frames)))
     nil)))
