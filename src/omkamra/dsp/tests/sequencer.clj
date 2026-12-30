(ns omkamra.dsp.tests.sequencer
  "M1/N3: the sequencer drives a *render target* from timestamped events,
  sample-accurately and invariant under block partitioning.

  The target may be a mono pool, a stereo pool, or a live instrument; the events
  and the API are the same, and the width and precision come from the target
  rather than from a `map?` guess."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.dsp :as dsp]
            [omkamra.dsp.harness.fixtures :as fixtures
             :refer [allocated-bytes thread-allocation-meter]]
            [omkamra.dsp.hosts.jvm :as hosts]
            [omkamra.dsp.instrument :as inst]
            [omkamra.dsp.instrument.program :as inst-program]
            [omkamra.dsp.reference :as reference]
            [omkamra.dsp.render-target :as render-target]
            [omkamra.dsp.schedule :as schedule]
            [omkamra.dsp.sequencer :as sequencer]
            [omkamra.dsp.synth.pool :as pool]
            [omkamra.dsp.library.envelope]
            [omkamra.dsp.library.oscillator]
            [omkamra.dsp.library.pitch]))

(dsp/defn sequencer-voice
  "A mono, gated sine scaled by velocity, so a note's effect is audible and
  timer-visible."
  {:process {:input false
             :controls [{:name gate} {:name note} {:name velocity}]}}
  [gate note velocity]
  (* (* velocity
        (omkamra.dsp.library.envelope/linear-adsr gate 0.001 0.01 0.8 0.05))
     (omkamra.dsp.library.oscillator/sine-oscillator
      (omkamra.dsp.library.pitch/pitch->frequency note 0.0 0.0 440.0 69.0))))

(def description
  {:id :sequencer-test
   :capacity 4
   :max-block-frames 512
   :voice {:definition #'sequencer-voice}})

(def ^:private bundle
  (delay (hosts/compile-synth description {:target :interpreter})))

(def ^:private events
  [{:frame 0 :sequence 0 :type :note-on :channel 0 :note 60 :velocity 1.0}
   {:frame 37 :sequence 1 :type :note-on :channel 0 :note 67 :velocity 0.8}
   {:frame 100 :sequence 2 :type :note-off :channel 0 :note 60}
   {:frame 200 :sequence 3 :type :note-on :channel 0 :note 72 :velocity 0.5}
   {:frame 300 :sequence 4 :type :note-off :channel 0 :note 67}])

(defn- render-events
  "Render `events` in blocks of `block-size` frames, returning the samples."
  [block-size events total-frames]
  (let [vp (hosts/synth-pool @bundle)
        seqr (sequencer/sequencer vp {:precision :f32})
        out (float-array total-frames)]
    (doseq [event events] (sequencer/submit! seqr event))
    (loop [start 0]
      (when (< start total-frames)
        (let [frames (min block-size (- total-frames start))
              block (float-array frames)]
          (sequencer/render! seqr block frames 48000.0)
          (System/arraycopy block 0 out start frames)
          (recur (+ start frames)))))
    (vec out)))

(deftest rendering-is-invariant-under-block-size
  (let [reference (render-events 512 events 512)]
    (testing "the events must actually sound, or the comparison is vacuous"
      (is (some #(not (zero? %)) reference))
      (is (every? zero? (render-events 512 [] 512))))
    (doseq [block-size [256 128 64 37 16 7 1 5 100]]
      (is (= reference (render-events block-size events 512))
          (str "block size " block-size " differs")))))

(deftest events-are-dispatched-at-their-exact-frame
  (let [note-at (fn [frame]
                  [{:frame frame :sequence 0 :type :note-on :channel 0
                    :note 60 :velocity 1.0}])
        output-64 (render-events 7 (note-at 64) 128)
        output-65 (render-events 7 (note-at 65) 128)]
    (testing "silence before the note's frame"
      (is (every? zero? (subvec output-64 0 64)))
      (is (every? zero? (subvec output-65 0 65))))
    (testing "the voice sounds from the note's frame"
      (is (some #(not (zero? %)) (subvec output-64 64)))
      (is (some #(not (zero? %)) (subvec output-65 65))))
    (testing "a one-frame shift moves the onset, so the dispatch is not quantised"
      (is (not= output-64 output-65)))))

;; ---------------------------------------------------------------------------
;; Allocation: the audio path is `render!`
;; ---------------------------------------------------------------------------

(def ^:private block-frames 512)
(def ^:private warmup-blocks 400)
(def ^:private timed-blocks 400)

(defn- render-blocks
  [seqr output blocks]
  (dotimes [_ blocks]
    (sequencer/render! seqr output block-frames 48000.0)))

(deftest a-block-is-rendered-without-a-map-per-segment
  ;; `render!` used to delegate to `schedule/render-block!`, which builds a
  ;; context map and two closures per *segment* and walks `(vals pools)` per
  ;; segment, so a block with ten events cost about 700 bytes more than one with
  ;; none. Two things guard that now, and they are guarded differently because
  ;; they have different natures.
  (testing "a block allocates a small constant, whatever the state holds"
    (if-let [meter (thread-allocation-meter)]
      (let [;; An eventless block still walks the state for its pools; that read is
            ;; what the cache made constant, and the bound is the class of mistake
            ;; it guards (a rebuilt pool list alone was 304 bytes).
            sparse (apply min
                          (repeatedly
                           3
                           (fn []
                             (let [seqr (sequencer/sequencer
                                         (hosts/synth-pool @bundle)
                                         {:capacity 8192 :precision :f32})
                                   output (float-array block-frames)]
                               (render-blocks seqr output warmup-blocks)
                               (/ (double (allocated-bytes
                                           meter
                                           (fn [] (render-blocks
                                                   seqr output timed-blocks))))
                                  timed-blocks)))))]
        (is (<= sparse 512.0)
            (str "an eventless block allocated " sparse " bytes")))
      (is true "thread allocation measurement is unavailable on this JVM")))
  (testing "and it does not go through the context-map entry"
    ;; The allocation above cannot assert this: at a cold tier the optimized loop
    ;; measures like the unoptimized one, because C1 will not elide the boxes C2
    ;; can. What distinguishes them is the mechanism, so that is what is checked —
    ;; `render-block!` is the entry whose context map costs a map per segment.
    (let [calls (atom 0)
          seqr (sequencer/sequencer (hosts/synth-pool @bundle) {:precision :f32})
          output (float-array block-frames)]
      (with-redefs [schedule/render-block! (fn [& _] (swap! calls inc))]
        (sequencer/render! seqr output block-frames 48000.0))
      (is (zero? @calls)
          "render! must drive the scheduler itself, not build a context map"))))

;; ---------------------------------------------------------------------------
;; M2: the dispatcher and multi-pool routing
;; ---------------------------------------------------------------------------

(dsp/defn shared-level-voice
  "A generator whose output is its `level` parameter, so a `:parameter` event is
  directly visible in the block."
  {:process {:input false}}
  [level]
  level)

(def shared-level-description
  {:id :shared-level
   :capacity 1
   :max-block-frames 128
   :parameters {:level {:scope :shared :default 0.0}}
   :voice {:definition #'shared-level-voice}})

(def ^:private shared-bundle
  (delay (hosts/compile-synth shared-level-description {:target :interpreter})))

(deftest events-route-by-channel-to-their-pool
  (let [a (hosts/synth-pool @bundle)
        b (hosts/synth-pool @bundle)
        seqr (sequencer/sequencer {:a a :b b} {:routing {0 :a 1 :b :default :a}})]
    (sequencer/submit! seqr {:frame 0 :sequence 0 :type :note-on :channel 0
                             :note 60 :velocity 1.0})
    (sequencer/submit! seqr {:frame 0 :sequence 1 :type :note-on :channel 1
                             :note 72 :velocity 1.0})
    (let [output (float-array 64)]
      (sequencer/render! seqr output 64)
      (is (= 1 (:note-ons (pool/pool-stats a))) "the channel-0 note took pool a")
      (is (= 1 (:note-ons (pool/pool-stats b))) "the channel-1 note took pool b")
      (is (some #(not (zero? %)) output) "both voices are summed into the block"))))

(deftest multiple-pools-are-summed
  (let [a (hosts/synth-pool @shared-bundle)
        b (hosts/synth-pool @shared-bundle)
        seqr (sequencer/sequencer {:a a :b b} {:routing {0 :a 1 :b :default :a}})]
    (sequencer/submit! seqr {:frame 0 :sequence 0 :type :note-on :channel 0
                             :note 60 :velocity 1.0})
    (sequencer/submit! seqr {:frame 0 :sequence 1 :type :note-on :channel 1
                             :note 60 :velocity 1.0})
    (sequencer/submit! seqr {:frame 0 :sequence 2 :type :parameter
                             :name :level :value 0.25})
    (let [output (float-array 8)]
      (sequencer/render! seqr output 8)
      (is (= [0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5] (mapv double (vec output)))
          "a parameter event reached both pools and the voices are summed"))))

(deftest a-handler-sees-and-changes-the-whole-state
  (let [pool (hosts/synth-pool @bundle)
        seen (atom [])
        seqr (sequencer/sequencer
              pool
              {:handlers {:custom (fn [_definition state event]
                                    (swap! seen conj event)
                                    (assoc state :last (:value event)))}})]
    (sequencer/submit! seqr {:frame 0 :sequence 0 :type :custom :value 42})
    (sequencer/render! seqr (float-array 4) 4)
    (is (= 42 (:last (sequencer/sequencer-state seqr))))
    (is (= [{:frame 0 :sequence 0 :type :custom :value 42}] @seen))))

(deftest a-handler-can-override-a-built-in
  (let [pool (hosts/synth-pool @bundle)
        seqr (sequencer/sequencer
              pool {:handlers {:note-on (fn [_definition state _event] state)}})]
    (sequencer/submit! seqr {:frame 0 :sequence 0 :type :note-on :channel 0
                             :note 60 :velocity 1.0})
    (sequencer/render! seqr (float-array 4) 4)
    (is (= 0 (:note-ons (pool/pool-stats pool)))
        "the override suppressed allocation")))

(deftest an-event-with-no-handler-is-ignored
  (let [pool (hosts/synth-pool @bundle)
        seqr (sequencer/sequencer pool)]
    (sequencer/submit! seqr {:frame 0 :sequence 0 :type :custom :value 1})
    (sequencer/render! seqr (float-array 4) 4)
    (is (= 0 (:note-ons (pool/pool-stats pool))))))

(deftest routing-is-validated
  (let [pool (hosts/synth-pool @bundle)]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown target"
                          (sequencer/sequencer {:a pool} {:routing {0 :b}})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unrouted"
                          (sequencer/sequencer {:a pool} {:routing {0 :a}})))
    (is (= :invalid-synth
           (:dsp/error (try (sequencer/sequencer {:a pool} {:routing {0 :b}})
                            (catch clojure.lang.ExceptionInfo e (ex-data e))))))))

;; ---------------------------------------------------------------------------
;; N3: a render target is not a pool
;; ---------------------------------------------------------------------------

(def ^:private stereo-bundle
  "A voice of two channels: the *pool* itself is a stereo render target, so one
  sequencer renders a planar block with no post-mix chain in the way."
  (delay (hosts/compile-synth fixtures/stereo-unity-description {:target :jvm})))

(def ^:private cross-program
  "The lowered `fixtures/cross-bus-instrument`: a live stereo instrument whose
  post-mix chain crosses its channels. Compiled once, because a target is built
  fresh for each render below and only the lowering is expensive."
  (delay (hosts/compile-instrument fixtures/cross-bus-instrument)))

(defn- make-block
  "A block for `channels` channels: the flat array itself for mono, a planar
  block otherwise -- exactly the shape `pool/render!` and an instrument's
  `render!` are handed."
  [channels frames]
  (if (= 1 channels)
    (float-array frames)
    (into-array (Class/forName "[F")
                (repeatedly channels (clojure.core/fn [] (float-array frames))))))

(defn- block-channel
  [block channels channel]
  (if (= 1 channels) block (aget block channel)))

(defn- block->vectors
  [block channels]
  (mapv (clojure.core/fn [channel]
          (vec (block-channel block channels channel)))
        (range channels)))

(defn- render-partitioned
  "Render `events` through a fresh target, in blocks of `block-size` frames,
  returning the rendered channels as vectors of samples.

  `target-fn` builds the target on each call, so no state leaks between two
  invocations -- which is what makes them comparable."
  [target-fn channels block-size events total]
  (let [seqr (sequencer/sequencer (target-fn))
        out (make-block channels total)]
    (doseq [event events] (sequencer/submit! seqr event))
    (loop [start 0]
      (when (< start total)
        (let [frames (min block-size (- total start))
              block (make-block channels frames)]
          (sequencer/render! seqr block frames 48000.0)
          (dotimes [channel channels]
            (System/arraycopy (block-channel block channels channel) 0
                              (block-channel out channels channel) start
                              frames))
          (recur (+ start frames)))))
    (block->vectors out channels)))

(deftest a-lone-live-instrument-is-one-target
  ;; The bug this replaces: a live instrument is a *map*, so `(map? target)`
  ;; classified it as a routing table of targets and the sequencer looked for
  ;; voices named `:program` and `:pool` (N3).
  (let [live (hosts/instrument-pool @cross-program)
        seqr (sequencer/sequencer live)]
    (is (render-target/render-target? live))
    (is (identical? live (sequencer/sequencer-target seqr)))
    (is (= {:main live} (sequencer/sequencer-targets seqr)))
    (testing "and it renders as the one target"
      (let [out (make-block 2 4)]
        (sequencer/submit! seqr {:frame 0 :sequence 0 :type :note-on :channel 0
                                 :note 60 :velocity 1.0})
        (sequencer/render! seqr out 4 48000.0)
        (is (= [1.0 1.0 1.0 1.0] (mapv double (vec (aget out 0)))))
        (is (= [2.0 2.0 2.0 2.0] (mapv double (vec (aget out 1)))))))))

(deftest one-api-drives-every-target-shape
  (testing "a mono pool"
    (let [pool (hosts/synth-pool (hosts/compile-synth fixtures/bus-lane-description
                                                      {:target :jvm}))
          seqr (sequencer/sequencer pool)
          out (make-block 1 4)]
      (sequencer/submit! seqr {:frame 0 :sequence 0 :type :note-on :channel 0
                               :note 72 :velocity 1.0})
      (sequencer/render! seqr out 4 48000.0)
      (is (= [1.0 1.0 1.0 1.0] (mapv double (vec out))))))
  (testing "a stereo pool, into a planar block"
    (let [pool (hosts/synth-pool @stereo-bundle)
          seqr (sequencer/sequencer pool)
          out (make-block 2 4)]
      (sequencer/submit! seqr {:frame 0 :sequence 0 :type :note-on :channel 0
                               :note 60 :velocity 1.0})
      (sequencer/render! seqr out 4 48000.0)
      (is (= [1.0 1.0 1.0 1.0] (mapv double (vec (aget out 0)))))
      (is (= [2.0 2.0 2.0 2.0] (mapv double (vec (aget out 1)))))))
  (testing "a live stereo instrument, through its post-mix chain"
    (let [live (hosts/instrument-pool @cross-program)
          seqr (sequencer/sequencer live)
          out (make-block 2 4)]
      (sequencer/submit! seqr {:frame 0 :sequence 0 :type :note-on :channel 0
                               :note 60 :velocity 1.0})
      ;; `:cross` is a shared instrument parameter, and the chain's control of
      ;; the same name binds to it: a `:parameter` event is a bus change.
      (sequencer/submit! seqr {:frame 2 :sequence 1 :type :parameter
                               :name :cross :value 1.0})
      (sequencer/render! seqr out 4 48000.0)
      (is (= [1.0 1.0 2.0 2.0] (mapv double (vec (aget out 0)))))
      (is (= [2.0 2.0 1.0 1.0] (mapv double (vec (aget out 1))))))))

(deftest a-parameter-event-reaches-an-instruments-bus-at-its-frame
  ;; The bus stage's gain *is* the shared parameter, so the samples are the
  ;; event's own frame: the chain shows the change from frame 3 on, not from the
  ;; start of the block.
  (let [live (hosts/instrument-pool
              (hosts/compile-instrument fixtures/bus-shared-instrument))
        seqr (sequencer/sequencer live)
        out (make-block 1 8)]
    (sequencer/submit! seqr {:frame 0 :sequence 0 :type :note-on :channel 0
                             :note 60 :velocity 1.0})
    (sequencer/submit! seqr {:frame 3 :sequence 1 :type :parameter
                             :name :post-amount :value 0.25})
    (sequencer/render! seqr out 8 48000.0)
    (is (= [1.0 1.0 1.0 0.25 0.25 0.25 0.25 0.25] (mapv double (vec out))))))

;; A live instrument whose controls are *modulated*, so the test can see when the
;; modulation ran: `amount` is the whole output, and it comes from the matrix's
;; source rather than from the voice.

(dsp/defn modulated-gain-voice
  "A voice whose output is its `amount` control, so the matrix's own effect is
  the samples."
  {:process {:input false
             :controls [{:name gate} {:name amount}]}}
  [gate amount]
  (* gate amount))

(def modulated-description
  {:id :modulated-gain
   :capacity 1
   :max-block-frames 8
   :mode :poly
   :parameters {:mod {:scope :shared :default 0.0}}
   :voice {:definition #'modulated-gain-voice}})

(def ^:private modulated-program
  (delay (hosts/compile-instrument (inst/instrument modulated-description))))

(def ^:private modulated-matrix
  [{:from :mod :to :amount :depth 1.0}])

(defn- modulated-live
  "The live instrument with `reference/new-host`'s matrix step attached, exactly
  as `examples.reference-synth` attaches one."
  []
  (let [live (hosts/instrument-pool @modulated-program)]
    (merge live (reference/new-host (:pool live) modulated-matrix))))

(deftest a-live-instrument-modulates-per-segment
  ;; The instrument's modulation step runs inside `target-render!`, which the
  ;; sequencer calls once per segment. So the frames after an event are modulated
  ;; by it and the ones before it are not -- the block is not modulated at one
  ;; value (N3).
  (let [live (modulated-live)
        seqr (sequencer/sequencer live)
        out (make-block 1 8)]
    (sequencer/submit! seqr {:frame 0 :sequence 0 :type :note-on :channel 0
                             :note 60 :velocity 1.0})
    (sequencer/submit! seqr {:frame 3 :sequence 1 :type :parameter
                             :name :mod :value 0.5})
    (sequencer/render! seqr out 8 48000.0)
    (is (= [0.0 0.0 0.0 0.5 0.5 0.5 0.5 0.5] (mapv double (vec out))))))

(deftest a-modulated-instrument-is-invariant-under-block-partitioning
  ;; A `:note-on`, a `:parameter`, and a `:note-off` all land *inside* the block,
  ;; and [0, 8) partitions differently at each block size. Per-segment dispatch
  ;; alone is not enough: the *modulation* has to re-run for the segment the
  ;; parameter lands in, or a larger block would modulate the frames before it
  ;; too.
  (let [events [{:frame 0 :sequence 0 :type :note-on :channel 0 :note 60
                 :velocity 1.0}
                {:frame 3 :sequence 1 :type :parameter :name :mod :value 0.5}
                {:frame 6 :sequence 2 :type :note-off :channel 0 :note 60}]
        render (fn [block-size]
                 (render-partitioned modulated-live 1 block-size events 8))
        reference (render 8)]
    (testing "the events move the audio, or the comparison is vacuous"
      (is (= [0.0 0.0 0.0 0.5 0.5 0.5 0.0 0.0] (first reference))))
    (doseq [block-size [8 5 3 2 1 7]]
      (is (= reference (render block-size))
          (str "block size " block-size " differs")))))

(deftest a-stereo-instrument-is-invariant-under-block-partitioning
  ;; The same claim across a post-mix chain that crosses its channels: the
  ;; `:parameter` is a *bus* control, and the chain's state (its one instance)
  ;; must follow the partition too.
  (let [events [{:frame 0 :sequence 0 :type :note-on :channel 0 :note 60
                 :velocity 1.0}
                {:frame 3 :sequence 1 :type :parameter :name :cross :value 0.5}
                {:frame 6 :sequence 2 :type :note-off :channel 0 :note 60}]
        render (fn [block-size]
                 (render-partitioned (fn [] (hosts/instrument-pool
                                             @cross-program))
                                     2 block-size events 8))
        reference (render 8)]
    (testing "the events move the audio, or the comparison is vacuous"
      ;; cross 0 passes each channel through, cross 0.5 averages them, and the
      ;; note-off silences the tail -- so all three events are visible.
      (is (= [1.0 1.0 1.0 1.5 1.5 1.5 0.0 0.0] (first reference)))
      (is (= [2.0 2.0 2.0 1.5 1.5 1.5 0.0 0.0] (second reference))))
    (doseq [block-size [8 5 3 2 1 7]]
      (is (= reference (render block-size))
          (str "block size " block-size " differs")))))

(deftest targets-that-disagree-are-refused
  (let [mono (hosts/synth-pool (hosts/compile-synth fixtures/bus-lane-description
                                                    {:target :jvm}))
        mono64 (hosts/synth-pool (hosts/compile-synth fixtures/bus-lane-description
                                                      {:target :jvm
                                                       :precision :f64}))
        stereo (hosts/synth-pool @stereo-bundle)]
    (testing "a channel width mismatch fails at construction, not in a kernel"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"disagree on their channel width"
                            (sequencer/sequencer {:a mono :b stereo})))
      (is (= :invalid-synth
             (:dsp/error (try (sequencer/sequencer {:a mono :b stereo})
                              (catch clojure.lang.ExceptionInfo e
                                (ex-data e)))))))
    (testing "a precision mismatch too"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"disagree on their precision"
                            (sequencer/sequencer {:a mono :b mono64}))))
    (testing "and an explicit precision that contradicts its targets"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"does not match its targets"
                            (sequencer/sequencer mono64 {:precision :f32}))))
    (testing "an empty set of targets"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"at least one render target"
                            (sequencer/sequencer {}))))))

(deftest a-live-instruments-block-adds-a-constant-over-its-own-render
  ;; The instrument's own render has a fixed per-block cost -- the pool's and the
  ;; bus's own bookkeeping -- and the sequencer's segment loop is not free at the
  ;; boundary either: a `long` handed to a `Var` is boxed at the call *site*, and
  ;; that is the residual the namespace docstring describes. What the loop must
  ;; not add is a *per-segment* map, a closure, or a rebuilt target list. So the
  ;; claim is a comparison, and a constant one: the same block through the
  ;; sequencer costs the instrument's own render plus a few dozen bytes, whatever
  ;; it holds and however long it is.
  (if-let [meter (thread-allocation-meter)]
    (let [live (hosts/instrument-pool @cross-program)
          seqr (sequencer/sequencer live)
          out (make-block 2 8)
          blocks 20000
          measure (fn [f]
                    (dotimes [_ blocks] (f))
                    (/ (double (allocated-bytes meter
                                                (fn [] (dotimes [_ blocks] (f)))))
                       blocks))]
      (inst-program/note-on! live 60 1.0)
      (let [direct (measure (fn [] (inst-program/render! live out 8 48000.0)))
            via (measure (fn [] (sequencer/render! seqr out 8 48000.0)))]
        ;; 260, not 256: the mean sits just under the line, and whether the JIT
        ;; has finished its own allocating compilation by the measured run is
        ;; timing-dependent, so a few bytes of headroom keeps the budget about
        ;; the sequencer's loop rather than about when it was compiled.
        (is (<= via 260.0)
            (str "a stereo instrument block allocated " via " bytes"))
        (is (<= via (+ direct 128.0))
            (str "the sequencer's loop added " (- via direct)
                 " bytes over the instrument's own " direct " bytes"))))
    (is true "thread allocation measurement is unavailable on this JVM")))
