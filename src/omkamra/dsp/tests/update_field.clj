(ns omkamra.dsp.tests.update-field
  "The `update-field!` state shorthand (P4b, §3.8).

  `(update-field! rec [selectors…] f & args)` is the read-modify-write form:
  it reads a field, applies `f` to that value and the extra arguments, and
  stores the result back through the same checks as `set-field!`. `f` is a
  callable head — a builtin, an operator, or a linked helper the linker
  rewrote to its resolved id — so this namespace checks that each kind works,
  that a dynamic index expression is evaluated once rather than once per
  half, and that the refusals match `set-field!`'s."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.dsp :as dsp]
            [omkamra.dsp.library.math :as math]))

(defn- invoke
  "Run a process artifact over `frames` and return the output samples."
  [artifact input controls frames]
  (let [out (float-array frames)]
    (apply dsp/invoke artifact (float-array input) out frames controls)
    (vec out)))

(defn- error-data
  "The `ex-data` of compiling `definition`, or `::no-throw`."
  [definition]
  (try (dsp/compile definition {:target :interpreter :entry :process})
       ::no-throw
       (catch clojure.lang.ExceptionInfo failure (ex-data failure))))

(def aliased-clip-update
  "A definition whose `update-field!` names `math/clip` through the alias."
  (dsp/fn {:return-type :float
           :state [{:name voices :size 4
                    :fields [{:name :phase :type :float :init 0.0}]}]
           :process {:input sample :controls [{:name i :type :int}]}}
    [{:name sample :type :float} {:name i :type :int}]
    (do (set-field! voices i :phase sample)
        (update-field! voices [i :phase] math/clip 0.0 0.5)
        (get-field voices i :phase))))

(defn- phase-record
  "A process with a record array whose `:phase` is the field under test."
  [body]
  {:dsp/kind :function
   :name 'update-field-entry
   :params [{:name 'sample :type :float} {:name 'i :type :int}]
   :state [{:name 'voices :size 4
            :fields [{:name :phase :type :float :init 0.0}]}]
   :process {:input 'sample :controls [{:name 'i :type :int}]}
   :return-type :float
   :body [body]})

(deftest an-operator-f-reads-modifies-and-stores
  (let [definition (phase-record
                    '(do (update-field! voices [i :phase] + sample)
                         (get-field voices i :phase)))
        artifact (dsp/compile definition {:target :interpreter :entry :process})
        jvm (dsp/compile definition {:target :jvm :entry :process})]
    (testing "each frame adds the sample to the selected voice's phase"
      (is (= [1.0 3.0 6.0] (invoke artifact [1.0 2.0 3.0] [1] 3)))
      (is (= [1.0 3.0 6.0] (invoke jvm [1.0 2.0 3.0] [1] 3))))
    (testing "and an int field takes an int operator"
      (let [definition
            {:dsp/kind :function
             :name 'update-field-int
             :params [{:name 'sample :type :float} {:name 'i :type :int}]
             :state [{:name 'voices :size 4
                      :fields [{:name :order :type :int :init 0}]}]
             :process {:input 'sample :controls [{:name 'i :type :int}]}
             :return-type :float
             :body ['(do (update-field! voices [i :order] + 1)
                         (int->float (get-field voices i :order)))]}
            artifact (dsp/compile definition {:target :interpreter :entry :process})]
        ;; `+` on an int field is the int operator, and the one int extra arg is
        ;; added per frame.
        (is (= [1.0 2.0] (invoke artifact [0.0 0.0] [1] 2)))))))

(deftest a-builtin-f-picks-its-overload-from-the-field
  (testing "the float clamp"
    (let [definition (phase-record
                      '(do (set-field! voices i :phase sample)
                           (update-field! voices [i :phase] clamp 0.0 0.5)
                           (get-field voices i :phase)))
          artifact (dsp/compile definition {:target :interpreter :entry :process})
          jvm (dsp/compile definition {:target :jvm :entry :process})]
      (is (= [0.25 0.5 0.5] (invoke artifact [0.25 1.0 4.0] [1] 3)))
      (is (= [0.25 0.5 0.5] (invoke jvm [0.25 1.0 4.0] [1] 3)))))
  (testing "the int clamp"
    (let [definition (-> (phase-record
                          '(do (set-field! voices i :order (float->int sample))
                               (update-field! voices [i :order] clamp 0 2)
                               (int->float (get-field voices i :order))))
                         (assoc-in [:state 0 :fields]
                                   [{:name :order :type :int :init 0}]))
          artifact (dsp/compile definition {:target :interpreter :entry :process})
          jvm (dsp/compile definition {:target :jvm :entry :process})]
      (is (= [0.0 1.0 2.0] (invoke artifact [-1.0 1.5 5.0] [1] 3)))
      (is (= [0.0 1.0 2.0] (invoke jvm [-1.0 1.5 5.0] [1] 3))))))

(deftest a-user-helper-f-is-a-linked-call
  (let [definition aliased-clip-update
        unit (dsp/link definition)
        artifact (dsp/compile definition {:target :interpreter :entry :process})
        jvm (dsp/compile definition {:target :jvm :entry :process})]
    (testing "the aliased helper is captured and a graph dependency"
      (is (contains? (:dsp/dependencies definition)
                     'omkamra.dsp.library.math/clip))
      (is (some #{'omkamra.dsp.library.math/clip}
                (get (:graph unit) (:entry unit)))))
    (testing "and it runs as a real call on interpreter and JVM"
      (is (= [0.25 0.5 0.5] (invoke artifact [0.25 1.0 4.0] [1] 3)))
      (is (= [0.25 0.5 0.5] (invoke jvm [0.25 1.0 4.0] [1] 3))))))

(deftest a-dynamic-index-is-evaluated-once
  (let [definition
        {:dsp/kind :function
         :name 'update-field-once
         :params [{:name 'sample :type :float} {:name 'i :type :int}]
         :state [{:name 'touches :type :int :init 0}
                 {:name 'voices :size 4
                  :fields [{:name :phase :type :float :init 0.0}]}]
         :process {:input 'sample :controls [{:name 'i :type :int}]}
         :return-type :float
         ;; The record index is an expression with a store, so a read and a
         ;; write that each evaluated it would count twice per frame.
         :body ['(do (update-field! voices [(do (set! touches (+ touches 1)) i) :phase]
                                    + sample)
                     (int->float touches))]}
        artifact (dsp/compile definition {:target :interpreter :entry :process})
        jvm (dsp/compile definition {:target :jvm :entry :process})]
    (is (= [1.0 2.0 3.0] (invoke artifact [1.0 2.0 3.0] [1] 3)))
    (is (= [1.0 2.0 3.0] (invoke jvm [1.0 2.0 3.0] [1] 3)))))

(deftest a-nested-field-path-updates-one-leaf
  (let [definition
        {:dsp/kind :function
         :name 'update-field-nested
         :params [{:name 'sample :type :float} {:name 'i :type :int}]
         :state [{:name 'voices :size 2
                  :fields [{:name :vib :fields [{:name :phase :type :float :init 0.0}]}
                           {:name :order :type :int :init 0}]}]
         :process {:input 'sample :controls [{:name 'i :type :int}]}
         :return-type :float
         :body ['(do (update-field! voices [i :vib :phase] + sample)
                     (update-field! voices [i :order] + 1)
                     (+ (get-field voices i :vib :phase)
                        (int->float (get-field voices i :order))))]}
        artifact (dsp/compile definition {:target :interpreter :entry :process})
        jvm (dsp/compile definition {:target :jvm :entry :process})]
    (is (= [2.0 5.0] (invoke artifact [1.0 2.0] [1] 2)))
    (is (= [2.0 5.0] (invoke jvm [1.0 2.0] [1] 2)))))

(deftest update-field-refuses-what-set-field-refuses
  (testing "a constant record is read-only"
    (let [definition (-> (phase-record
                          '(do (update-field! voices [0 :phase] + sample) sample))
                         (assoc-in [:state 0 :constant] true))]
      (is (= :invalid-definition (:dsp/error (error-data definition))))))
  (testing "the selectors are a vector, and there is a function"
    (is (= :invalid-definition
           (:dsp/error (error-data
                        (phase-record
                         '(do (update-field! voices 0 :phase + sample) sample))))))
    (is (= :invalid-definition
           (:dsp/error (error-data (phase-record '(update-field! voices [0 :phase])))))))
  (testing "a value position cannot take a void shorthand"
    (is (= :invalid-definition
           (:dsp/error (error-data
                        (phase-record
                         '(let [x (update-field! voices [0 :phase] + sample)] x)))))))
  (testing "an unknown field path is refused"
    (is (= :invalid-definition
           (:dsp/error (error-data
                        (phase-record
                         '(do (update-field! voices [0 :missing] + sample) sample))))))))

(deftest update-field-lowers-for-the-browser-targets
  ;; The JVM suite proves the IR *lowers* for JavaScript and Wasm; the page
  ;; proves the target runtime (a phase's browser coverage, tracked in the
  ;; handoff).
  (let [definition aliased-clip-update]
    (doseq [target [:js :wasm]]
      (is (map? (:ir (dsp/compile definition {:target target :entry :process})))
          (str (name target) " lowers an update-field! shorthand")))))
