(ns omkamra.dsp.tests.offline
  "E2: the portable offline bounce (`omkamra.dsp.offline`).

  The property that matters is bit-exactness: a bounce cut into blocks must
  render the same samples as one long block, on every target, because the chunk
  loop is what an Audacity-style render or a CLI batch uses."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.dsp :as dsp]
            [omkamra.dsp.harness.fixtures :as fixtures]
            [omkamra.dsp.hosts.jvm :as hosts]
            [omkamra.dsp.offline :as offline]
            [omkamra.dsp.render-target :as render-target]
            [omkamra.dsp.sequencer :as sequencer]
            [omkamra.dsp.synth.pool :as pool]
            [omkamra.dsp.library.envelope]
            [omkamra.dsp.library.oscillator]
            [omkamra.dsp.library.pitch]))

;; ---------------------------------------------------------------------------
;; Fixtures
;; ---------------------------------------------------------------------------

(defn- instance
  [definition target]
  (dsp/create-instance (dsp/compile definition {:target target :entry :process})))

(defn- ramp
  [n]
  (float-array (map #(float (Math/sin (* 0.01 %))) (range n))))

;; An offline voice, so a sequencer target has something audible.
(dsp/defn offline-voice
  {:process {:input false
             :controls [{:name gate} {:name note} {:name velocity}]}}
  [gate note velocity]
  (* (* velocity
        (omkamra.dsp.library.envelope/linear-adsr gate 0.001 0.01 0.8 0.05))
     (omkamra.dsp.library.oscillator/sine-oscillator
      (omkamra.dsp.library.pitch/pitch->frequency note 0.0 0.0 440.0 69.0))))

(def description
  {:id :offline-test
   :capacity 4
   :max-block-frames 64
   :voice {:definition #'offline-voice}})

(def ^:private bundle
  (delay (hosts/compile-synth description {:target :interpreter})))

(def ^:private events
  [{:frame 0 :sequence 0 :type :note-on :channel 0 :note 60 :velocity 1.0}
   {:frame 37 :sequence 1 :type :note-on :channel 0 :note 67 :velocity 0.8}
   {:frame 100 :sequence 2 :type :note-off :channel 0 :note 60}])

;; ---------------------------------------------------------------------------
;; bounce-process!: bit-exact chunking
;; ---------------------------------------------------------------------------

(deftest a-bounce-is-chunking-invariant
  (testing "a stateful effect with input"
    (let [definition fixtures/one-pole
          n 1000
          input (ramp n)
          options {:sample-rate 48000.0 :frames n :controls [0.5] :input input}
          one (:output (offline/bounce-process! (instance definition :interpreter)
                                                (assoc options :block-size n)))
          chunked (:output (offline/bounce-process! (instance definition :interpreter)
                                                    (assoc options :block-size 256)))
          jvm-one (:output (offline/bounce-process! (instance definition :jvm)
                                                    (assoc options :block-size n)))
          jvm-chunked (:output (offline/bounce-process! (instance definition :jvm)
                                                        (assoc options :block-size 256)))]
      (is (= (vec one) (vec chunked)) "interpreter, 1000 / 256")
      (is (= (vec jvm-one) (vec jvm-chunked)) "jvm, 1000 / 256")
      (is (= (vec one) (vec jvm-one)) "the two targets agree")))
  (testing "a generator with no input"
    (let [art (dsp/compile #'fixtures/follow-amount {:target :interpreter :entry :process})
          options {:sample-rate 48000.0 :frames 10 :controls [3.0]}
          one (:output (offline/bounce-process! art (assoc options :block-size 10)))
          chunked (:output (offline/bounce-process! art (assoc options :block-size 3)))]
      (is (= [3.0 3.0 3.0 3.0 3.0 3.0 3.0 3.0 3.0 3.0] (vec one)))
      (is (= (vec one) (vec chunked)))))
  (testing "a planar generator"
    (let [art (dsp/compile #'fixtures/follow-amount-stereo {:target :interpreter :entry :process})
          options {:sample-rate 48000.0 :frames 9 :controls [2.0]}
          one (:output (offline/bounce-process! art (assoc options :block-size 9)))
          chunked (:output (offline/bounce-process! art (assoc options :block-size 4)))]
      (is (= 2 (count one)))
      (is (= (mapv vec one) (mapv vec chunked)))))
  (testing "a lane is sliced per block"
    (let [art (dsp/compile #'fixtures/lane-gain {:target :interpreter :entry :process})
          n 40
          input (float-array (repeat n 1.0))
          curve (vec (map #(float (/ (inc %) 10.0)) (range n)))
          options {:sample-rate 48000.0 :frames n :input input :lanes {'amount curve}}
          one (:output (offline/bounce-process! (dsp/create-instance art)
                                                (assoc options :block-size n)))
          chunked (:output (offline/bounce-process! (dsp/create-instance art)
                                                    (assoc options :block-size 7)))]
      (is (= (vec one) (vec chunked)))
      (is (= (mapv double curve) (mapv double one)))))
  (testing "a shared curve is sliced per block"
    (let [art (dsp/compile #'fixtures/shared-gain {:target :interpreter :entry :process})
          n 20
          curve (vec (map #(float (/ (inc %) 4.0)) (range n)))
          options {:sample-rate 48000.0 :frames n :shared {'amount curve}}
          one (:output (offline/bounce-process! art (assoc options :block-size n)))
          chunked (:output (offline/bounce-process! art (assoc options :block-size 6)))]
      (is (= (vec one) (vec chunked)))
      (is (= (mapv #(+ % 1.0) (map double curve)) (mapv double one)))))
  (testing "a block larger than the lane stride is capped, not truncated"
    (let [art (dsp/compile #'fixtures/lane-gain {:target :interpreter :entry :process})
          n 5000
          input (float-array (repeat n 1.0))
          curve (vec (map #(float (/ (inc (mod % 100)) 100.0)) (range n)))
          options {:sample-rate 48000.0 :frames n :input input :lanes {'amount curve}}
          stride (long (:lane-stride (:abi art)))
          big (:output (offline/bounce-process! (dsp/create-instance art)
                                                (assoc options :block-size (* 4 stride))))
          capped (:output (offline/bounce-process! (dsp/create-instance art)
                                                   (assoc options :block-size stride)))]
      (is (= (vec big) (vec capped))
          "a request beyond the stride is clamped to it"))))

(deftest zero-frames-and-the-tail-policies
  (let [definition fixtures/one-pole
        input (float-array [1.0 0.0 0.0 0.0])]
    (testing "no main frames, no tail, no chunks"
      (let [result (offline/bounce-process! (instance definition :interpreter)
                                            {:sample-rate 48000.0 :frames 0 :controls [0.5]})]
        (is (= 0 (:frames result)))
        (is (= 0 (count (:output result))))))
    (testing "a fixed tail renders exactly that many more frames"
      (let [result (offline/bounce-process!
                    (instance definition :interpreter)
                    {:sample-rate 48000.0 :frames 4 :controls [0.5] :input input
                     :tail {:fixed-frames 6}})]
        (is (= {:frames 10 :main-frames 4 :tail-frames 6}
               (select-keys result [:frames :main-frames :tail-frames])))))
    (testing "a threshold tail drains a decaying release"
      (let [result (offline/bounce-process!
                    (instance definition :interpreter)
                    {:sample-rate 48000.0 :frames 4 :controls [0.5] :input input
                     :tail {:max-frames 200 :threshold 1.0e-4 :quiet-frames 3}})
            output (vec (:output result))]
        (is (< 4 (:frames result) 204))
        (is (= (:frames result) (count output)))
        (is (every? #(<= (Math/abs (double %)) 1.0e-4)
                    (take-last 3 output)))))
    (testing "the max-frames cap bounds a tail that never goes quiet"
      (let [result (offline/bounce-process!
                    (dsp/compile #'fixtures/follow-amount
                                 {:target :interpreter :entry :process})
                    {:sample-rate 48000.0 :frames 2 :controls [5.0]
                     :tail {:max-frames 8 :threshold 1.0e-9 :quiet-frames 1}})]
        (is (= {:frames 10 :main-frames 2 :tail-frames 8}
               (select-keys result [:frames :main-frames :tail-frames])))))
    (testing "a required lane needs explicit :tail-lanes"
      (is (thrown? clojure.lang.ExceptionInfo
                   (offline/bounce-process!
                    (instance fixtures/lane-gain :interpreter)
                    {:sample-rate 48000.0 :frames 4
                     :input (float-array 4) :lanes {'amount (vec (repeat 4 1.0))}
                     :tail {:fixed-frames 2}})))
      (let [result (offline/bounce-process!
                    (instance fixtures/lane-gain :interpreter)
                    {:sample-rate 48000.0 :frames 4
                     :input (float-array 4)
                     :lanes {'amount (vec (repeat 4 1.0))}
                     :tail {:fixed-frames 2}
                     :tail-lanes {'amount 1.0}})]
        (is (= {:frames 6 :main-frames 4 :tail-frames 2}
               (select-keys result [:frames :main-frames :tail-frames])))))))

(deftest the-streaming-sink-sees-every-chunk-once
  (let [definition fixtures/one-pole
        n 1000
        seen (atom [])
        result (offline/bounce-process!
                (instance definition :interpreter)
                {:sample-rate 48000.0 :frames n :controls [0.5] :input (ramp n)
                 :block-size 256
                 :on-chunk (fn [_chunk offset frames]
                             (swap! seen conj [offset frames]))})]
    (is (not (contains? result :output)) "a sink materializes nothing")
    (is (= n (reduce + (map second @seen))))
    (is (= (range 0 n 256) (map first @seen))
        "offsets are cumulative and the counts fill the render")))

(deftest progress-and-cancellation
  (let [definition fixtures/one-pole
        n 1000
        seen (atom [])
        result (offline/bounce-process!
                (instance definition :interpreter)
                {:sample-rate 48000.0 :frames n :controls [0.5] :input (ramp n)
                 :block-size 256
                 :on-progress (fn [event] (swap! seen conj event))})]
    (is (= n (:frames result)))
    (is (apply <= (map :offset @seen)) "offsets are monotonic")
    (is (= n (:offset (last @seen)))))
  (testing "a tail reports offsets against the overall bound"
    (let [seen (atom [])
          result (offline/bounce-process!
                  (instance fixtures/one-pole :interpreter)
                  {:sample-rate 48000.0 :frames 4 :controls [0.5]
                   :input (float-array [1.0 0.0 0.0 0.0])
                   :tail {:fixed-frames 6}
                   :block-size 2
                   :on-progress (fn [event] (swap! seen conj event))})]
      (is (= 10 (:frames result)))
      (is (= 10 (:offset (last @seen))))
      (is (= 10 (:total-frames (last @seen))))
      (is (every? #(<= (:offset %) (:total-frames %)) @seen))
      (is (apply <= (map :offset @seen)))))
  (let [definition fixtures/one-pole
        n 1000
        result (offline/bounce-process!
                (instance definition :interpreter)
                {:sample-rate 48000.0 :frames n :controls [0.5] :input (ramp n)
                 :block-size 256
                 :cancelled? (constantly true)})]
    (is (true? (:cancelled? result)))
    (is (= 0 (:frames result)))
    (is (= 0 (count (:output result))) "the materialized output is trimmed")))

;; ---------------------------------------------------------------------------
;; Refusals
;; ---------------------------------------------------------------------------

(deftest the-bounce-refuses-what-it-cannot-render
  (let [effect (instance fixtures/one-pole :interpreter)
        generator (dsp/compile #'fixtures/follow-amount
                               {:target :interpreter :entry :process})]
    (testing "mutually exclusive sinks"
      (is (thrown? clojure.lang.ExceptionInfo
                   (offline/bounce-process! effect
                                            {:sample-rate 48000.0 :frames 4 :controls [0.5]
                                             :output (float-array 4)
                                             :on-chunk (fn [& _])}))))
    (testing "a short output"
      (is (thrown? clojure.lang.ExceptionInfo
                   (offline/bounce-process! effect
                                            {:sample-rate 48000.0 :frames 8 :controls [0.5]
                                             :output (float-array 4)}))))
    (testing "frames is required without an input"
      (is (thrown? clojure.lang.ExceptionInfo
                   (offline/bounce-process! effect {:sample-rate 48000.0 :controls [0.5]}))))
    (testing "an input on a generator"
      (is (thrown? clojure.lang.ExceptionInfo
                   (offline/bounce-process! generator
                                            {:sample-rate 48000.0 :frames 4 :controls [1.0]
                                             :input (float-array 4)}))))
    (testing "the sample rate and block size must be positive"
      (is (thrown? clojure.lang.ExceptionInfo
                   (offline/bounce-process! effect {:sample-rate 0.0 :frames 4 :controls [0.5]})))
      (is (thrown? clojure.lang.ExceptionInfo
                   (offline/bounce-process! effect
                                            {:sample-rate 48000.0 :frames 4 :controls [0.5]
                                             :block-size 0}))))
    (testing "the input must match the target precision"
      (let [f32 (instance fixtures/one-pole :interpreter)
            f64 (dsp/create-instance
                 (dsp/compile fixtures/one-pole
                              {:target :interpreter :entry :process :precision :f64}))]
        (is (thrown? clojure.lang.ExceptionInfo
                     (offline/bounce-process! f64
                                              {:sample-rate 48000.0 :frames 4 :controls [0.5]
                                               :input (float-array 4)})))
        (is (thrown? clojure.lang.ExceptionInfo
                     (offline/bounce-process! f32
                                              {:sample-rate 48000.0 :frames 4 :controls [0.5]
                                               :input (double-array 4)})))))
    (testing "a target bounce has no input"
      (is (thrown? clojure.lang.ExceptionInfo
                   (offline/bounce-target! (hosts/synth-pool @bundle)
                                           {:sample-rate 48000.0 :frames 4
                                            :input (float-array 4)}))))))

(deftest the-bounce-refuses-malformed-options-and-short-curves
  (let [effect (instance fixtures/one-pole :interpreter)
        base {:sample-rate 48000.0 :frames 4 :controls [0.5]}]
    (testing "the block size is validated before it is cast or capped"
      (doseq [bad [nil 1.5 "512" 0 -1]]
        (is (thrown? clojure.lang.ExceptionInfo
                     (offline/bounce-process! effect (assoc base :block-size bad)))
            (pr-str bad))))
    (testing "frames is validated before it is cast"
      (doseq [bad [1.5 "4" 2.0]]
        (is (thrown? clojure.lang.ExceptionInfo
                     (offline/bounce-process! effect (assoc base :frames bad)))
            (pr-str bad))))
    (testing "the main-phase automation must cover :frames"
      (is (thrown? clojure.lang.ExceptionInfo
                   (offline/bounce-process!
                    (dsp/compile fixtures/lane-gain
                                 {:target :interpreter :entry :process})
                    {:sample-rate 48000.0 :frames 8
                     :input (float-array 8)
                     :lanes {'amount (vec (repeat 4 1.0))}})))
      (is (thrown? clojure.lang.ExceptionInfo
                   (offline/bounce-process!
                    (dsp/compile fixtures/shared-gain
                                 {:target :interpreter :entry :process})
                    {:sample-rate 48000.0 :frames 8
                     :shared {'amount (vec (repeat 4 1.0))}}))))
    (testing "a malformed tail is refused"
      (doseq [tail [{:fixed-frames -1}
                    {:fixed-frames 1.5}
                    {:max-frames -1}
                    {:max-frames 4 :threshold -1.0}
                    {:max-frames 4 :quiet-frames 0}
                    {:max-frames 4 :quiet-frames 1.5}]]
        (is (thrown? clojure.lang.ExceptionInfo
                     (offline/bounce-process! effect (assoc base :tail tail)))
            (pr-str tail))))
    (testing "a non-block :output is named rather than crashed on"
      (is (thrown? clojure.lang.ExceptionInfo
                   (offline/bounce-process! effect
                                            (assoc base :output [1.0 2.0 3.0 4.0]))))
      (is (thrown? clojure.lang.ExceptionInfo
                   (offline/bounce-target! (hosts/synth-pool @bundle)
                                           {:sample-rate 48000.0 :frames 4
                                            :output [1.0 2.0 3.0 4.0]}))))))

;; ---------------------------------------------------------------------------
;; bounce-target!
;; ---------------------------------------------------------------------------

(defn- manual-sequencer-output
  [block-size total]
  (let [voice-pool (hosts/synth-pool @bundle)
        seqr (sequencer/sequencer voice-pool {:precision :f32})
        output (float-array total)]
    (doseq [event events] (sequencer/submit! seqr event))
    (loop [start 0]
      (when (< start total)
        (let [frames (min block-size (- total start))
              block (float-array frames)]
          (sequencer/render! seqr block frames 48000.0)
          (System/arraycopy block 0 output start frames)
          (recur (+ start frames)))))
    (vec output)))

(deftest a-target-bounce-matches-a-manual-loop
  (let [total 512
        max-block (:max-block-frames description)
        expected (manual-sequencer-output max-block total)]
    (is (some #(not (zero? %)) expected) "the events must sound")
    (testing "a RenderTarget"
      (let [manual (let [voice-pool (hosts/synth-pool @bundle)
                         output (float-array total)]
                     (pool/note-on! voice-pool 60 1.0)
                     (loop [start 0]
                       (when (< start total)
                         (let [frames (min 64 (- total start))
                               block (float-array frames)]
                           (render-target/target-render! voice-pool block frames 48000.0)
                           (System/arraycopy block 0 output start frames)
                           (recur (+ start frames)))))
                     (vec output))
            target (doto (hosts/synth-pool @bundle)
                     (pool/note-on! 60 1.0))
            bounced (:output (offline/bounce-target!
                              target {:frames total :sample-rate 48000.0
                                      :block-size 64}))]
        (is (= manual (vec bounced)))))
    (testing "a Sequencer, cut into blocks"
      (doseq [block-size [64 37 16]]
        (let [seqr (sequencer/sequencer (hosts/synth-pool @bundle) {:precision :f32})]
          (doseq [event events] (sequencer/submit! seqr event))
          (let [bounced (:output (offline/bounce-target!
                                  seqr {:frames total :sample-rate 48000.0
                                        :block-size block-size}))]
            (is (= expected (vec bounced)) (str "block size " block-size))))))))
