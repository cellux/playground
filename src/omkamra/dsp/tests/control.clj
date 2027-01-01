(ns omkamra.dsp.tests.control
  "The control-flow sugar `when`, `cond`, `case`, and `dotimes` (P2).

  All four are built-in DSP front-end forms lowering to `:if`/`:while`/`:let` —
  never to a `clojure.core` macro expansion — so this namespace checks the
  behaviour they are *supposed* to have: the value and statement positions, the
  refusals, one evaluation of the scrutinee/count, and loop control."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.dsp :as dsp]
            [omkamra.dsp.readers]))

(defn- invoke
  "Compile `definition` as a JVM function entry and invoke it with `args`."
  [definition & args]
  (apply dsp/invoke (dsp/compile definition {:target :jvm :entry :function}) args))

(defn- error-data
  "The `ex-data` of compiling `definition`, or `::no-throw`."
  [definition]
  (try (dsp/compile definition {:target :interpreter :entry :function})
       ::no-throw
       (catch clojure.lang.ExceptionInfo failure (ex-data failure))))

(deftest when-discards-its-value-and-runs-its-body
  (let [definition (dsp/fn {:return-type :int} [{:name x :type :int}]
                     (let [y 0]
                       (when (> x 0) (set! y 7))
                       y))]
    (is (= 7 (invoke definition 1)))
    (is (= 0 (invoke definition -1)))
    (testing "a non-void tail is discarded, not required to be `:void`"
      (is (= 1 (invoke (dsp/fn {:return-type :int} [{:name x :type :int}]
                         (let [y 1]
                           (when (> x 0) #dsp/float 2.5 #dsp/float 3.5)
                           y))
                       0))))))

(deftest cond-joins-value-branches-and-needs-an-else-in-value-position
  (let [definition (dsp/fn {:return-type :int} [{:name x :type :int}]
                     (cond (> x 0) 1 (< x 0) -1 :else 0))]
    (is (= 1 (invoke definition 5)))
    (is (= -1 (invoke definition -5)))
    (is (= 0 (invoke definition 0))))
  (testing "a value-position cond with no :else is refused"
    (is (= :invalid-definition
           (:dsp/error (error-data (dsp/fn {:return-type :int} [{:name x :type :int}]
                                     (cond (> x 0) 1 (< x 0) -1)))))))
  (testing "branch types must agree in value position"
    (is (= :invalid-definition
           (:dsp/error (error-data (dsp/fn {:return-type :float} [{:name x :type :int}]
                                     (cond (> x 0) 1.0 :else 0))))))))

(deftest cond-in-statement-position-discards-its-branches
  (let [definition (dsp/fn {:return-type :int} [{:name x :type :int}]
                     (let [acc 0]
                       (cond (> x 0) (set! acc 1)
                             (< x 0) (set! acc 2)
                             :else (set! acc 3))
                       acc))]
    (is (= 1 (invoke definition 5)))
    (is (= 2 (invoke definition -5)))
    (is (= 3 (invoke definition 0)))))

(deftest case-selects-once-and-refuses-duplicates-after-normalization
  (let [definition (dsp/fn {:return-type :int} [{:name x :type :int}]
                     (case x 0 10 1 20 30))]
    (is (= 10 (invoke definition 0)))
    (is (= 20 (invoke definition 1)))
    (is (= 30 (invoke definition 9))))
  (testing "multi-value clauses"
    (let [definition (dsp/fn {:return-type :int} [{:name x :type :int}]
                       (case x (0 1 2) 100 9 900 7))]
      (is (= 100 (invoke definition 1)))
      (is (= 900 (invoke definition 9)))
      (is (= 7 (invoke definition 5)))))
  (testing "-1 and 0xffffffff are the same key"
    (is (= :invalid-definition
           (:dsp/error (error-data (dsp/fn {:return-type :int} [{:name x :type :int}]
                                     (case x -1 1 0xffffffff 2 3)))))))
  (testing "an empty case and a non-integer key are refused"
    (is (= :invalid-definition
           (:dsp/error (error-data (dsp/fn {:return-type :int} [{:name x :type :int}]
                                     (case x))))))
    (is (= :invalid-definition
           (:dsp/error (error-data (dsp/fn {:return-type :int} [{:name x :type :int}]
                                     (case x #dsp/float 1.5 2 3)))))))
  (testing "the scrutinee is evaluated once"
    (is (= 101 (invoke (dsp/fn {:return-type :int} []
                         (let [c 0]
                           (case (do (set! c (+ c 1)) 9)
                             1 c
                             9 (+ c 100)
                             c))))))))

(deftest dotimes-runs-a-pre-increment-loop
  (let [definition (dsp/fn {:return-type :int} [{:name n :type :int}]
                     (let [acc 0]
                       (dotimes [i n] (set! acc (+ acc i)))
                       acc))]
    (is (= 10 (invoke definition 5)))
    (is (= 0 (invoke definition 1))))
  (testing "a constant non-positive count is a no-op"
    (is (= 0 (invoke (dsp/fn {:return-type :int} []
                       (let [acc 0]
                         (dotimes [i 0] (set! acc (+ acc 1)))
                         acc)))))
    (is (= 0 (invoke (dsp/fn {:return-type :int} []
                       (let [acc 0]
                         (dotimes [i -3] (set! acc (+ acc 1)))
                         acc))))))
  (testing "the index cannot be mutated"
    (is (= :invalid-definition
           (:dsp/error (error-data (dsp/fn {:return-type :int} [{:name n :type :int}]
                                     (dotimes [i n] (set! i 9))
                                     0))))))
  (testing "the count is evaluated once"
    (is (= 1 (invoke (dsp/fn {:return-type :int} []
                       (let [calls 0]
                         (dotimes [i (do (set! calls (+ calls 1)) 3)] i)
                         calls)))))))

(deftest dotimes-honours-nested-break-and-continue
  (let [definition (dsp/fn {:return-type :int} [{:name n :type :int}]
                     (let [acc 0]
                       (dotimes [i n]
                         (when (= i 1) (continue))
                         (dotimes [j n]
                           (when (= j 2) (break))
                           (set! acc (+ acc 1))))
                       acc))]
    ;; i=0 and i=2,3 each add 2 (j=0,1); i=1 is skipped by `continue`.
    (is (= 6 (invoke definition 4)))))

(deftest control-forms-are-refused-in-the-wrong-position
  (testing "when and dotimes cannot be a value"
    (is (= :invalid-definition
           (:dsp/error (error-data (dsp/fn {:return-type :int} [{:name x :type :int}]
                                     (let [y (when (> x 0) x)] y))))))
    (is (= :invalid-definition
           (:dsp/error (error-data (dsp/fn {:return-type :int} [{:name x :type :int}]
                                     (let [y (dotimes [i x] i)] y)))))))
  (testing "a non-boolean test is refused"
    (is (= :invalid-definition
           (:dsp/error (error-data (dsp/fn {:return-type :int} [{:name x :type :int}]
                                     (when x 1) 0))))))
  (testing "an empty cond is refused"
    (is (= :invalid-definition
           (:dsp/error (error-data (dsp/fn {:return-type :int} [{:name x :type :int}]
                                     (cond))))))))

(deftest control-forms-lower-for-both-compiled-targets
  ;; A JS/Wasm lowering failure is a lowering failure; the browser runs the value
  ;; separately. Compiling is enough to prove the IR every backend reads is built.
  (let [definition (dsp/fn {:return-type :int}
                     [{:name x :type :int}]
                     (let [acc 0]
                       (cond (> x 0) (dotimes [i x] (set! acc (+ acc i)))
                             :else (when (< x 0) (set! acc -1)))
                       (case x 0 5 acc)))]
    (is (some? (dsp/compile definition {:target :js :entry :function})))
    (is (some? (dsp/compile definition {:target :interpreter :entry :function})))))
