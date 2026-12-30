(ns omkamra.dsp.tests.block
  "Block-mode process execution (Ext 4, P4).

  An opt-in `:process {:execution :block}` runs the body **once** per
  `process()` call instead of once per frame. `frames` and `sample-rate` are in
  scope, and the body owns a mutable `frame` local (initial 0) that the target
  never advances. Buffer indices written in the body are absolute — there is no
  implicit current frame to add — so a body that wants a per-frame pass advances
  `frame` (or its own counter) itself.

  A `:execution :frame` definition is unchanged: the target still wraps its body
  in the frame loop, and its buffer indices are relative to that loop's frame."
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
        "the body wrote each absolute frame exactly once")))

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

(deftest a-block-process-is-refused-on-the-jvm
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":execution"
                        (dsp/compile #'block-ramp {:target :jvm :entry :process}))
      "the JVM backend's once-per-frame method is deferred")
  (testing "and a frame-mode process still compiles there"
    (is (some? (dsp/compile #'frame-ramp {:target :jvm :entry :process})))))
