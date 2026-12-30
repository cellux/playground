(ns omkamra.dsp.tests.block
  "Block-mode process execution (Ext 4, P4).

  An opt-in `:process {:execution :block}` runs the body **once** per
  `process()` call instead of once per frame. `frames` and `sample-rate` are in
  scope, and the body owns a mutable `frame` local (initial 0) that the target
  never advances. Buffer indices written in the body are absolute — there is no
  implicit current frame to add — so a body that wants a per-frame pass advances
  `frame` (or its own counter) itself.

  A `:execution :frame` definition is unchanged: the target still wraps its body
  in the frame loop, and its buffer indices are relative to that loop's frame.

  **A block body owns `:output`** (D151). The frame-mode sugar — a scalar body's
  value becomes the sample at the current frame, a record body's lanes become the
  channels — has no frame to store at here, so it is not emitted, and a block
  body that produces a value is warned about with `:ignored-block-output`. Before
  D151 the store *was* emitted, indexed by `frame` as the body had left it: a
  body whose loop ended at `frame == frames` wrote one frame past its own block."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.dsp :as dsp]))

(dsp/defn block-ramp
  "A block body writes an absolute-frame ramp with its own counter."
  {:process {:input false :execution :block :controls []}}
  []
  (let [i 0]
    (while (< i frames)
      (do (buffer-store :output 0 i (int->float i))
          (set! i (+ i 1))))))

(dsp/defn block-frame-binding
  "The explicit `frame` local, used as the absolute index: advance it and write
  each frame. Indices in a block body are absolute, so this differs from a
  frame-mode body only in who advances `frame`."
  {:process {:input false :execution :block :controls []}}
  []
  (while (< frame frames)
    (do (buffer-store :output 0 frame (int->float frame))
        (set! frame (+ frame 1)))))

(dsp/defn block-sample-rate
  "Publishes `sample-rate` at frame 0, proving the context binding is in scope."
  {:process {:input false :execution :block :controls []}}
  []
  (buffer-store :output 0 0 sample-rate))

(dsp/defn frame-ramp
  "The frame-mode sibling: one frame per evaluation, the target loops it."
  {:process {:input false :controls []}}
  []
  (buffer-store :output 0 0 (int->float frames)))

(dsp/defn block-writes-and-returns
  "A block body that writes every frame it owns *and* produces a value. The value
  has no frame to be stored at, so only the writes are heard."
  {:process {:input false :execution :block :controls []}}
  []
  (while (< frame frames)
    (do (buffer-store :output 0 frame 0.75)
        (set! frame (+ frame 1))))
  0.5)

(defn- render
  ([definition target frames]
   (render definition target frames 48000.0))
  ([definition target frames sample-rate]
   (let [artifact (dsp/compile definition {:target target :entry :process})
         out (float-array frames)]
     (dsp/process! artifact {:output out :frames frames
                             :sample-rate sample-rate :controls []})
     {:artifact artifact :output (vec out)})))

(deftest a-block-body-runs-once-and-writes-absolute-frames
  (let [{:keys [artifact output]} (render #'block-ramp :interpreter 5)]
    (is (= :block (get-in artifact [:ir :execution])))
    (is (= [0.0 1.0 2.0 3.0 4.0] output)
        "the body wrote each absolute frame exactly once"))
  ;; Ext 4 is one meaning across targets, so the JVM block above is held to the
  ;; same frames the interpreter writes.
  (is (= (vec (:output (render #'block-ramp :interpreter 5)))
         (vec (:output (render #'block-ramp :jvm 5))))))

(deftest a-block-body-owns-the-frame-binding
  (let [{:keys [output]} (render #'block-frame-binding :interpreter 4)]
    (is (= [0.0 1.0 2.0 3.0] output)
        "`frame` starts at 0 and the body advances it itself")))

(deftest a-block-body-sees-the-sample-rate
  (let [{:keys [output]} (render #'block-sample-rate :interpreter 1 44100.0)]
    (is (= [44100.0] output))))

(deftest a-frame-mode-process-is-unchanged
  (testing "the IR still says :frame"
    (let [{:keys [artifact]} (render #'frame-ramp :interpreter 3)]
      (is (= :frame (get-in artifact [:ir :execution])))))
  (testing "the target still runs the body once per frame"
    ;; The body writes the frame count at every frame; frame mode runs it `frames`
    ;; times, so the last write wins and the value is the count.
    (is (= [3.0 3.0 3.0] (:output (render #'frame-ramp :interpreter 3))))))

(deftest a-block-body-owns-its-output
  ;; A block body writes the frames it is responsible for; there is no implicit
  ;; current frame for a returned value, so the frame-mode store is not emitted.
  ;; It used to be, indexed by `frame` *after* the body had advanced it, so this
  ;; body wrote 0.5 one frame past the block — out of bounds for an exactly
  ;; sized buffer - and a host rendering exactly `frames` saw an error.
  (let [{:keys [artifact output]} (render #'block-writes-and-returns :interpreter 4)]
    (is (= [0.75 0.75 0.75 0.75] output)
        "the body's own writes stand and its value is not stored")
    (is (= [{:dsp/warning :ignored-block-output :dsp/path [:frame-body]}]
           (filterv #(= :ignored-block-output (:dsp/warning %))
                    (:diagnostics (:abi artifact))))
        "a value a block body produces is warned about, not dropped in silence")))

(deftest a-void-block-body-is-not-warned-about
  (let [{:keys [artifact]} (render #'block-ramp :interpreter 4)]
    (is (empty? (filter #(= :ignored-block-output (:dsp/warning %))
                        (:diagnostics (:abi artifact))))
        "writing `:output` yourself produces no value and needs no warning")))

(deftest a-frame-body-still-stores-its-value
  ;; The sugar is what makes a frame body a sample; only its block-mode index was
  ;; meaningless.
  (let [{:keys [output]} (render #'frame-ramp :interpreter 3)]
    (is (= [3.0 3.0 3.0] output))))

(deftest a-block-process-runs-on-the-jvm
  ;; The JVM backend used to declare that it served only `:execution :frame`,
  ;; which cost the one target fast enough to render a whole module. It emits no
  ;; loop around a block body now, and the same method serves both executions.
  (testing "a block body writes absolute frames"
    (is (= [0.0 1.0 2.0 3.0 4.0] (:output (render #'block-ramp :jvm 5)))))
  (testing "it owns the `frame` binding"
    (is (= [0.0 1.0 2.0 3.0] (:output (render #'block-frame-binding :jvm 4)))))
  (testing "and it sees the sample rate"
    (is (= [44100.0] (:output (render #'block-sample-rate :jvm 1 44100.0)))))
  (testing "a frame-mode process is still wrapped in the target's loop"
    (is (= [3.0 3.0 3.0] (:output (render #'frame-ramp :jvm 3))))))
