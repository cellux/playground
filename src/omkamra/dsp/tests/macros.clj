(ns omkamra.dsp.tests.macros
  "User macro expansion inside DSP bodies (`§3.7`).

  A body is data, so the host's own macroexpander never sees the macros inside
  it. The capture expands them itself: float boxing first (so a macro's float
  argument is already a `#dsp/float`), then a scope-aware, bounded walk that
  leaves the language's own forms and lexical bindings alone. The JVM uses the
  caller's Var, ClojureScript the analyzer's `&env`, and SCI its own
  `macroexpand-1`. A macro that diverges or expands to a Clojure special form
  outside the language is refused where the language would refuse it."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.dsp :as dsp]
            [omkamra.dsp.readers]
            [omkamra.dsp.source :as source]))

(def offset #dsp/float 3.0)

(defmacro double-it [x] (list '* 2.0 x))
(defmacro add-offset [x] (list '+ x 'offset))
(defmacro set-when-positive [x target]
  (list 'when (list '> x 0.0) (list 'set! target 1.0)))
(defmacro syntax-quoted-sum [a b] `(+ ~a ~b))
(defmacro clamp-beneath-one [x] `(clamp ~x #dsp/float 0.0 #dsp/float 1.0))
(defmacro identity-macro [x] x)
(defmacro ping [] (list 'pong))
(defmacro pong [] (list 'ping))
(defmacro make-fn [] '(fn* [x] x))
(defmacro make-loop [] '(loop* [i 0] i))

(defn- invoke
  [definition & args]
  (apply dsp/invoke (dsp/compile definition {:target :jvm :entry :function}) args))

(defn- failure
  "The `{:message :data}` of a DSP refusal in `thunk`'s cause chain, or nil."
  [thunk]
  (try (thunk) nil
       (catch Throwable error
         (loop [error error]
           (when error
             (let [data (ex-data error)]
               (if (:dsp/error data)
                 {:message (ex-message error) :data data}
                 (recur (.getCause error)))))))))

(dsp/defn macro-arithmetic [sample] (double-it sample))
(dsp/defn macro-constant [sample] (add-offset sample))
(dsp/defn macro-syntax-quoted [sample] (syntax-quoted-sum sample #dsp/float 1.0))
(dsp/defn macro-dsp-only-name [sample] (clamp-beneath-one sample))
(dsp/defn macro-float-argument [sample] (+ sample (identity-macro 2.0)))
(dsp/defn macro-when [sample]
  (let [y 0.0]
    (set-when-positive sample y)
    y))
(dsp/defn macro-precedence {:return-type :int} [{:name x :type :int}]
  (case x 0 10 1 20 30))
(dsp/defn macro-fn-unsupported [sample] (make-fn))
(dsp/defn macro-loop-unsupported [sample] (make-loop))

(deftest a-macro-expands-to-a-dsp-form
  (is (= 6.0 (invoke #'macro-arithmetic 3.0))
      "an arithmetic expansion, with its bare float boxed")
  (is (= '(* #dsp/float 2.0 sample) (first (:body @#'macro-arithmetic)))
      "the capture kept the *expansion*, not the macro call")
  (is (= 1.0 (invoke #'macro-when 3.0))
      "an expansion that is `when` and `set!` runs as ordinary DSP")
  (is (= 5.0 (invoke #'macro-constant 2.0))
      "a constant the expansion names is captured as a constant"))

(deftest a-syntax-quoted-language-form-stays-the-language-s-own
  (is (= 3.0 (invoke #'macro-syntax-quoted 2.0)))
  (is (= '(+ sample #dsp/float 1.0) (first (:body @#'macro-syntax-quoted)))
      "a template emits `clojure.core/+`; the language's `+` is what runs")
  ;; A name only the language defines gets qualified with the template's own
  ;; namespace, not `clojure.core`; the same name-based normalization handles it.
  (is (= 'clamp (first (first (:body @#'macro-dsp-only-name)))))
  (is (= 1.0 (invoke #'macro-dsp-only-name 2.0))))

(deftest a-float-argument-to-a-macro-stays-a-float
  ;; Boxing runs *before* expansion, so a bare `2.0` reaches the macro as its
  ;; `#dsp/float` box rather than as the host number a reader would give it.
  (is (= '(+ sample #dsp/float 2.0) (first (:body @#'macro-float-argument))))
  (is (= 3.0 (invoke #'macro-float-argument 1.0))))

(deftest built-in-forms-are-never-hijacked
  (is (= 'case (first (first (:body @#'macro-precedence))))
      "`case` is the language's own, not `clojure.core/case`")
  (is (= 20 (dsp/invoke (dsp/compile #'macro-precedence
                                     {:target :jvm :entry :function})
                        1))))

(deftest a-diverging-macro-hits-the-depth-cap
  ;; `eval` resolves the macro in `*ns*`, which is the test namespace here.
  (let [{:keys [message data]}
        (failure #(binding [*ns* (the-ns 'omkamra.dsp.tests.macros)]
                    (eval '(dsp/defn macro-diverge [sample] (ping)))))]
    (is (= "DSP macro expansion did not terminate" message))
    (is (= :invalid-definition (:dsp/error data)))
    (is (= 64 (:limit data)))))

(deftest an-unsupported-special-form-fails-at-lowering
  (testing "fn*"
    (let [{:keys [data]} (failure #(dsp/compile #'macro-fn-unsupported
                                                {:target :jvm :entry :function}))]
      (is (= :invalid-definition (:dsp/error data)))
      (is (= 'fn* (:operator data)))))
  (testing "loop*"
    (let [{:keys [data]} (failure #(dsp/compile #'macro-loop-unsupported
                                                {:target :jvm :entry :function}))]
      (is (= :invalid-definition (:dsp/error data)))
      (is (= 'loop* (:operator data))))))

;; ---------------------------------------------------------------------------
;; The ClojureScript analyzer environment and SCI
;; ---------------------------------------------------------------------------

(deftest a-cljs-macro-resolves-through-the-analyzer-env
  ;; The ClojureScript expansion runs on the JVM but resolves the macro through
  ;; the analyzer's `&env`; the macro namespace is a JVM namespace.
  (let [step @#'dsp/macroexpand-step
        env {:ns {:name 'omkamra.dsp.tests.macros
                  :require-macros {} :requires {} :uses {} :use-macros {} :defs {}}}]
    (is (= '(* 2.0 sample) (step env '(double-it sample)))
        "a same-namespace macro is found through the analyzer's namespace")
    (is (= '(typo-not-a-macro sample) (step env '(typo-not-a-macro sample)))
        "a name the analyzer does not know is left alone")))

(deftest a-source-macro-expands-under-sci
  (let [source (str "(ns user (:require [omkamra.dsp :as dsp]))\n"
                    "(defmacro add-two [x] (list '+ x 2))\n"
                    "(dsp/defn sci-macro {:return-type :int} [{:name n :type :int}]"
                    " (add-two n))")
        evaluated (source/evaluate source {:definition 'user/sci-macro})]
    (is (= '(+ n 2) (first (:body (:definition evaluated))))
        "SCI's own macroexpander ran inside the body")
    (is (= 7 (dsp/invoke (dsp/compile source {:definition 'user/sci-macro
                                              :target :jvm :entry :function})
                         5)))))
