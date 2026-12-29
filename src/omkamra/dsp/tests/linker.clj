(ns omkamra.dsp.tests.linker
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [omkamra.dsp :as dsp]
            [omkamra.dsp.harness.fixtures :refer [call-fixture-chain]]
            [omkamra.dsp.library.delay]
            [omkamra.dsp.library.effect]
            [omkamra.dsp.library.filter]
            [omkamra.dsp.linker :as linker]))

;; A self-recursive definition: the macro must not name it as its own
;; dependency, so the cycle is caught at link time (N1/R6b).
(omkamra.dsp/defn self-recursive [sample]
  (self-recursive sample))

(deftest links-ordinary-calls
  (let [unit (dsp/link #'call-fixture-chain)
        lowered (dsp/compile unit)
        jvm (dsp/compile unit {:target :jvm})
        javascript (dsp/compile unit {:target :js})
        wasm (dsp/compile unit {:target :wasm :entry :process})
        entry (get-in unit [:definitions 'omkamra.dsp.harness.fixtures/call-fixture-chain])]
    (is (= 'omkamra.dsp.harness.fixtures/call-fixture-chain (:entry unit)))
    (is (= ['omkamra.dsp.harness.call-fixture/add-one
            'omkamra.dsp.harness.call-fixture/double-sample
            'omkamra.dsp.harness.fixtures/call-fixture-twice
            'omkamra.dsp.harness.fixtures/call-fixture-chain]
           (:order unit)))
    (is (= ['omkamra.dsp.harness.call-fixture/add-one
            'omkamra.dsp.harness.fixtures/call-fixture-twice]
           (get-in unit [:graph 'omkamra.dsp.harness.fixtures/call-fixture-chain])))
    (is (= '(dsp/call omkamra.dsp.harness.call-fixture/add-one
                      (dsp/call omkamra.dsp.harness.fixtures/call-fixture-twice sample))
           (first (:body entry))))
    (is (= (float 9.0) (dsp/invoke lowered 2.0)))
    (is (= (float 9.0) (dsp/invoke jvm 2.0)))
    (is (not (str/includes? (:source javascript) "dsp/call")))
    (is (str/includes? (:wat wasm) "f32.mul"))))

(deftest links-anonymous-definitions
  (let [helper {:dsp/kind :function
                :name 'helper
                :params ['sample]
                :body ['(* sample 3.0)]
                :source {:namespace 'dsp.anonymous}}
        entry {:dsp/kind :function
               :name 'entry
               :params ['sample]
               :body ['(helper sample)]
               :source {:namespace 'dsp.anonymous}}
        unit (dsp/link entry {:definitions {'dsp.anonymous/helper helper}})]
    (is (= ['dsp.anonymous/helper 'dsp.anonymous/entry] (:order unit)))
    (is (= (float 6.0) (dsp/invoke (dsp/compile unit) 2.0)))))

(deftest captured-definitions-name-their-external-dependencies
  ;; N1/R6b: a static definition carries the external definitions it references,
  ;; so a ClojureScript build can reach them without a manual `:definitions`
  ;; map. On the JVM each reference is a Var.
  (is (contains? (get-in @#'omkamra.dsp.library.effect/stereo-spread
                         [:dsp/dependencies])
                 'omkamra.dsp.library.delay/delay-line)
      "a cross-namespace callee is named")
  (let [dependencies (get-in @#'omkamra.dsp.library.filter/state-variable-filter
                             [:dsp/dependencies])]
    (is (contains? dependencies 'omkamra.dsp.library.filter/svf-output)
        "a struct-typed return reference is named")
    (is (every? var? (vals dependencies))
        "the JVM emits Vars, so a redefinition is seen live"))
  (is (nil? (:dsp/dependencies @#'self-recursive))
      "a self-reference is never its own dependency"))

(deftest a-cyclic-captured-definition-fails-at-link-time
  ;; Because the self-reference is not a dependency, the failure is the linker's
  ;; `:cyclic-dependency`, not an unbound Var at definition time.
  (let [error (try (dsp/link #'self-recursive) nil
                   (catch clojure.lang.ExceptionInfo error error))]
    (is (= :cyclic-dependency (-> error ex-data :dsp/error)))))

(deftest external-dependencies-exclude-locals-and-field-access
  (testing "a `let`-bound record value read in call position is not a call"
    (is (= {'dsp.proj/make-pair 'dsp.proj/make-pair}
           (linker/external-dependencies
            {:dsp/kind :function :name 'project :params '[sample]
             :return-type :float
             :body '[(let [pair (make-pair sample)] (pair :left))]
             :source {:namespace 'dsp.proj}
             :resolution {:aliases {} :refers {}}}))))
  (testing "a language symbol and a parameter are not calls"
    (is (empty? (linker/external-dependencies
                 {:dsp/kind :function :name 'arith :params '[sample]
                  :return-type :float
                  :body '[(+ sample 1.0)]
                  :source {:namespace 'dsp.arith}
                  :resolution {:aliases {} :refers {}}})))))

(deftest external-dependencies-respect-lexical-scope
  ;; N1/R6b: a `let` binds only its own body, so a *sibling* branch that calls an
  ;; external definition of the same name still names a dependency -- omitting it
  ;; would leave a static ClojureScript build without it. The flat collection
  ;; this replaces called every `let` name lexical everywhere.
  (is (= {'dsp.scope/foo 'dsp.scope/foo
          'dsp.scope/helper 'dsp.scope/helper}
         (linker/external-dependencies
          {:dsp/kind :function :name 'scoped :params '[sample]
           :return-type :float
           :body '[(if sample
                     (let [foo 1.0] (* foo sample))
                     (helper (foo sample)))]
           :source {:namespace 'dsp.scope}
           :resolution {:aliases {} :refers {}}}))
      "`foo` is bound on one branch only, so the other branch's call is external")
  (testing "a local used as a value is still not a dependency"
    (is (empty? (linker/external-dependencies
                 {:dsp/kind :function :name 'local-value :params '[sample]
                  :return-type :float
                  :body '[(let [scaled (* 2.0 sample)] (+ scaled scaled))]
                  :source {:namespace 'dsp.local}
                  :resolution {:aliases {} :refers {}}}))))
  (testing "a sequential `let` init sees the bindings before it, not after"
    (is (= {'dsp.seq/helper 'dsp.seq/helper}
           (linker/external-dependencies
            {:dsp/kind :function :name 'sequential :params '[sample]
             :return-type :float
             :body '[(let [a (helper sample) b a] (+ a b))]
             :source {:namespace 'dsp.seq}
             :resolution {:aliases {} :refers {}}})))))

(deftest a-supplied-struct-is-inlined
  ;; A struct reached only through `:definitions` (not the JVM's namespace
  ;; lookup) must still resolve, so a carried `:dsp/dependencies` struct entry
  ;; works on the browser (N1/R6b).
  (let [struct {:dsp/kind :struct
                :name 'one-pole-state
                :fields [{:name :previous :type :float :init 0.0}]
                :source {:namespace 'dsp.struct}}
        entry {:dsp/kind :function :name 'use-struct :params '[sample]
               :state [{:name 'history :struct 'one-pole-state}]
               :body ['(:previous history)]
               :source {:namespace 'dsp.struct}}
        unit (dsp/link entry {:definitions {'dsp.struct/one-pole-state struct}})
        normalized (get-in unit [:definitions 'dsp.struct/use-struct])]
    (is (= 'dsp.struct/one-pole-state (get-in normalized [:state 0 :struct-name])))
    (is (= [{:name :previous :type :float :init 0.0}]
           (get-in normalized [:state 0 :fields])))
    (is (= ['dsp.struct/use-struct] (:order unit)))))

(deftest linker-diagnostics
  (testing "missing calls retain definition source and form path"
    (let [error (try
                  (dsp/link {:dsp/kind :function
                             :name 'missing
                             :params ['sample]
                             :body ['(unknown sample)]
                             :source {:namespace 'dsp.missing}})
                  nil
                  (catch clojure.lang.ExceptionInfo error error))]
      (is (= :invalid-definition (-> error ex-data :dsp/error)))
      (is (= [:body 0] (-> error ex-data :dsp/path)))
      (is (= '(unknown sample) (-> error ex-data :dsp/form)))
      (is (= 'dsp.missing/unknown (-> error ex-data :resolved-id)))))
  (testing "cycles are rejected with their dependency path"
    (let [a {:dsp/kind :function :name 'a :params ['x]
             :body ['(b x)] :source {:namespace 'dsp.cycle}}
          b {:dsp/kind :function :name 'b :params ['x]
             :body ['(a x)] :source {:namespace 'dsp.cycle}}
          error (try
                  (dsp/link a {:definitions {'dsp.cycle/b b}})
                  nil
                  (catch clojure.lang.ExceptionInfo error error))]
      (is (= :cyclic-dependency (-> error ex-data :dsp/error)))
      (is (= ['dsp.cycle/a 'dsp.cycle/b 'dsp.cycle/a]
             (-> error ex-data :dsp/cycle)))))
  (testing "an entry cannot conflict with an explicitly supplied definition"
    (let [entry {:dsp/kind :function :name 'entry :params ['x]
                 :body ['x] :source {:namespace 'dsp.duplicate}}
          duplicate (assoc entry :body [1.0])
          error (try
                  (dsp/link entry {:definitions {'dsp.duplicate/entry duplicate}})
                  nil
                  (catch clojure.lang.ExceptionInfo error error))]
      (is (= :invalid-definition (-> error ex-data :dsp/error)))
      (is (= 'dsp.duplicate/entry (-> error ex-data :definition-id))))))
