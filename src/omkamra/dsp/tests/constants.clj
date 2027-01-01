(ns omkamra.dsp.tests.constants
  "Ordinary Clojure `def` scalar constants (`§3.5`).

  A `def` holding an `:int`, `:float`, or `:boolean` may be read wherever the DSP
  language accepts a scalar: an expression, a `case` key, a `dotimes` count, an
  `(array …)` size, a `while` `:max-iterations`, an `(nth …)` index, or a
  `:state` `:init`/`:size`. The capture finds the value-position symbols, the
  definition site resolves them into `:dsp/dependencies` constant entries, and
  the linker substitutes the typed literal. A non-scalar, an out-of-range
  integer, a `set!` target, and a call head are all refused; an unresolvable
  symbol stays an unknown local rather than becoming a host error (DSP-T8)."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.dsp :as dsp]
            [omkamra.dsp.readers]
            [omkamra.dsp.source :as source]
            [omkamra.dsp.tests.constant-support :as support]))

(def int-constant 2)
(def loop-bound 100)
(def float-constant 0.25)
(def boxed-float #dsp/float 0.5)
(def mask 0xffff0000)
(def flag true)

(defn- invoke
  "Compile `definition` as a JVM function entry and invoke it with `args`."
  [definition & args]
  (apply dsp/invoke (dsp/compile definition {:target :jvm :entry :function}) args))

(defn- refusal
  "The `ex-message` and `ex-data` of compiling `definition`, or `::no-throw`."
  [definition]
  (try
    (dsp/compile definition {:target :interpreter :entry :function})
    ::no-throw
    (catch clojure.lang.ExceptionInfo failure
      [(ex-message failure) (dissoc (ex-data failure) :dsp/source :dsp/path :form)])))

;; ---------------------------------------------------------------------------
;; Values in every scalar position
;; ---------------------------------------------------------------------------

(dsp/defn scale-by-float [sample] (* sample float-constant))
(dsp/defn scale-by-boxed [sample] (* sample boxed-float))
(dsp/defn add-int [sample] (+ sample (int->float int-constant)))
(dsp/defn flag-negate [sample] (if flag (* sample -1.0) sample))

(deftest a-scalar-constant-is-a-typed-literal
  (is (= 1.0 (invoke #'scale-by-float 4.0))
      "a Double `def` is a :float")
  (is (= 2.0 (invoke #'scale-by-boxed 4.0))
      "a #dsp/float box is a :float")
  (is (= 6.0 (invoke #'add-int 4.0))
      "an integer `def` is an :int")
  (is (= -4.0 (invoke #'flag-negate 4.0))
      "a boolean `def` is a :boolean"))

(deftest the-captured-dependencies-are-constant-boxes
  (is (= {:dsp/kind :constant :type :float :value 0.25}
         (get (:dsp/dependencies @#'scale-by-float) 'omkamra.dsp.tests.constants/float-constant)))
  (is (= {:dsp/kind :constant :type :int :value 2}
         (get (:dsp/dependencies @#'add-int) 'omkamra.dsp.tests.constants/int-constant))
      "an int constant's value is the signed 32-bit slot"))

(deftest an-int-constant-masks-like-its-signed-spelling
  (let [definition (dsp/fn {:return-type :int} [{:name x :type :int}]
                     (bit-and x mask))
        artifact (dsp/compile definition {:target :interpreter :entry :function})]
    (is (= 0xffff0000 (bit-and -1 0xffff0000)))
    ;; `mask` is normalized to its signed 32-bit value, so the bit pattern is
    ;; the same as writing `-65536`.
    (is (= -65536 (dsp/invoke artifact -1)))))

(deftest a-constant-in-a-case-key-dotimes-count-and-nth-index
  (let [case-definition
        (dsp/fn {:return-type :int} [{:name x :type :int}]
          (case x 0 10 int-constant 20 30))
        dotimes-definition
        (dsp/fn {:return-type :float} [{:name sample :type :float}]
          (let [acc 0.0]
            (dotimes [i int-constant] (set! acc (+ acc sample)))
            acc))
        nth-definition
        (dsp/fn [{:name sample :type :float}]
          (let [t [1.0 2.0 3.0]]
            (nth t int-constant)))]
    (is (= 20 (dsp/invoke (dsp/compile case-definition {:target :jvm :entry :function}) 2)))
    (is (= 6.0 (dsp/invoke (dsp/compile dotimes-definition
                                        {:target :jvm :entry :function})
                           3.0)))
    (is (= 3.0 (dsp/invoke (dsp/compile nth-definition {:target :jvm :entry :function})
                           0.0)))))

(deftest a-constant-bounds-a-while-loop
  (let [definition (dsp/fn {:return-type :int} []
                     (let [i 0]
                       (while (< i 5) (set! i (+ i 1)) {:max-iterations loop-bound})
                       i))]
    (is (= 5 (dsp/invoke (dsp/compile definition {:target :jvm :entry :function}))))))

(deftest a-constant-sizes-a-local-array
  (let [definition
        (dsp/fn {:process {:input sample :controls []}}
          [{:name sample :type :float}]
          (let [a (array :float support/voices)]
            (do (aset a 0 sample)
                (aget a 0))))
        artifact (dsp/compile definition {:target :jvm :entry :process})
        input (float-array [5.0]) output (float-array 1)]
    (dsp/invoke artifact input output 1)
    (is (= [5.0] (vec output)))))

(deftest a-constant-types-a-state-init-and-size
  (let [definition
        (dsp/fn {:state [{:name tbl :type :float :size support/voices
                          :init [float-constant float-constant
                                 float-constant float-constant]}]
                 :process {:input sample :controls []}}
          [{:name sample :type :float}]
          (do (state-store tbl 0 sample)
              (state-load tbl 0)))
        ir (:ir (dsp/compile definition {:target :interpreter :entry :process}))]
    (is (= [{:name 'tbl :size 4 :init [0.25 0.25 0.25 0.25]}]
           (mapv #(select-keys % [:name :size :init]) (:state ir))))))

(deftest an-aliased-constant-resolves-through-the-definition-site
  (let [definition (dsp/fn [{:name sample :type :float}] (* sample support/rate))
        dependencies (:dsp/dependencies definition)]
    (is (contains? dependencies 'omkamra.dsp.tests.constant-support/rate)
        "the alias is resolved by the definition site's `:resolution` snapshot")
    (is (= 2.0 (dsp/invoke (dsp/compile definition {:target :jvm :entry :function})
                           4.0)))))

(deftest a-constant-using-definition-lowers-for-the-browser-targets
  ;; Wasm serves process entries only, so the case is process-shaped.
  (let [definition (dsp/fn {:return-type :float
                            :process {:input sample :controls []}}
                     [{:name sample :type :float}]
                     (* sample float-constant))]
    (doseq [target [:js :wasm]]
      (is (map? (:ir (dsp/compile definition {:target target :entry :process})))
          (str (name target) " lowers a constant-using definition")))))

;; ---------------------------------------------------------------------------
;; Refusals
;; ---------------------------------------------------------------------------

(def bad-vector [1 2])
(def out-of-range 0x100000000)

(dsp/defn uses-bad-vector [sample] (+ sample (nth bad-vector 0)))
(dsp/defn uses-out-of-range [sample] (+ sample (int->float out-of-range)))
(dsp/defn assigns-a-constant [sample] (do (set! int-constant 5) sample))
(dsp/defn calls-a-constant [sample] (int-constant sample))
(dsp/defn has-an-unknown-local [sample] (+ sample not-a-name))

(deftest a-non-scalar-constant-is-refused-by-name
  (let [[message data] (refusal #'uses-bad-vector)]
    (is (= "DSP constant is not a scalar value" message))
    (is (= :invalid-definition (:dsp/error data)))
    (is (= 'omkamra.dsp.tests.constants/bad-vector (:reference data)))
    (is (string? (:value-type data)))))

(deftest an-out-of-range-int-constant-is-refused
  (let [[message data] (refusal #'uses-out-of-range)]
    (is (= "DSP constant is not a signed 32-bit :int" message))
    (is (= :invalid-definition (:dsp/error data)))
    (is (= 'omkamra.dsp.tests.constants/out-of-range (:reference data)))))

(deftest a-constant-is-neither-a-set-target-nor-a-call
  (testing "a set! target"
    (let [[message data] (refusal #'assigns-a-constant)]
      (is (= "DSP constant cannot be assigned with set!" message))
      (is (= :invalid-definition (:dsp/error data)))))
  (testing "a call head"
    (is (= :invalid-definition
           (:dsp/error (second (refusal #'calls-a-constant)))))))

(deftest an-unknown-local-is-still-dsp-s-error
  (let [[message data] (refusal #'has-an-unknown-local)]
    (is (= "DSP expression refers to an unknown local" message))
    (is (= :invalid-definition (:dsp/error data)))))

;; ---------------------------------------------------------------------------
;; SCI source evaluation
;; ---------------------------------------------------------------------------

(deftest a-cljs-value-symbol-resolves-through-the-analyzer-env
  ;; The ClojureScript macro expansion runs on the JVM but the value lives in the
  ;; browser, so it emits `(omkamra.dsp/constant-entry sym)` and lets the
  ;; analyzer's `&env` decide which symbols resolve (`§3.5`).
  (let [constant-dependencies @#'dsp/constant-dependencies
        env {:ns {:name 'app.voice
                  :requires {'lib 'app.helpers}
                  :uses {'rate 'app.helpers}
                  :defs {'local-c {:name 'local-c}}}}
        descriptor {:dsp/kind :function
                    :name 'f
                    :params []
                    :return-type :float
                    :body '[(+ rate local-c)]
                    :resolution {:aliases {'lib 'app.helpers} :refers {}}
                    :source {:namespace 'app.voice}
                    :dsp/value-symbols #{'rate 'local-c 'lib/rate 'typo}}]
    (is (= {'app.voice/rate (list 'omkamra.dsp/constant-entry 'rate)
            'app.voice/local-c (list 'omkamra.dsp/constant-entry 'local-c)
            ;; A qualified symbol resolves through the required alias.
            'app.helpers/rate (list 'omkamra.dsp/constant-entry 'lib/rate)}
           (constant-dependencies env descriptor))
        "a symbol the analyzer does not know (`typo`) is left out")))

(deftest a-source-def-is-a-constant-on-the-sci-path
  (let [source (str "(ns user (:require [omkamra.dsp :as dsp]))\n"
                    "(def gain 0.25)\n"
                    "(def n 3)\n"
                    "(dsp/defn src-gain [s] (* s gain))")
        evaluated (source/evaluate source {:definition 'user/src-gain})]
    (is (= {:dsp/kind :constant :type :float :value 0.25}
           (get (:definitions evaluated) 'user/gain)))
    (is (= {:dsp/kind :constant :type :int :value 3}
           (get (:definitions evaluated) 'user/n)))
    (is (= 1.0 (dsp/invoke (dsp/compile source {:definition 'user/src-gain
                                                :target :jvm :entry :function})
                           4.0)))))
