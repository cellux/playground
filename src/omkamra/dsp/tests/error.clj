(ns omkamra.dsp.tests.error
  "Tests for `omkamra.dsp.error` — the one `:dsp/error` envelope and its boundary
  (P15)."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.dsp :as dsp]
            [omkamra.dsp.error :as error]
            [omkamra.dsp.harness.fixtures :as fixtures]
            [omkamra.dsp.ir :as ir]
            [omkamra.dsp.source :as source]
            [omkamra.dsp.targets.js :as js-backend]))

(defn- data-of
  "The `ex-data` of the `ex-info` `f` throws, or nil if it does not throw."
  [f]
  (try
    (f)
    nil
    (catch clojure.lang.ExceptionInfo error
      (ex-data error))))

(def ^:private dynamic-index-definition
  ;; A dynamic array index, which `:strict-safety?` turns from a warning into a
  ;; refusal. The array lives in a `let`, so the definition is process-shaped.
  {:dsp/kind :function
   :name 'dynamic
   :params [{:name 'sample :type :float} {:name 'i :type :int}]
   :process {:input :sample :controls [{:name 'i :type :int}]}
   :return-type :float
   :body ['(let [buf (array :float 2)] (aget buf i))]})

(deftest the-taxonomy-is-the-documented-one
  (is (= #{:sci-error
           :invalid-definition
           :cyclic-dependency
           :unsupported-capability
           :unsupported-option
           :invalid-ir
           :unsafe-audio-path
           :backend-error
           :invalid-synth
           :invalid-event
           :invalid-matrix}
         error/kinds))
  (is (error/classified? {:dsp/error :backend-error}))
  (is (not (error/classified? {:dsp/error :made-up})))
  (is (not (error/classified? {}))))

(deftest every-compilation-stage-classifies-its-failures
  ;; One trigger per stage, each reached the way a caller would reach it. Every
  ;; error must land on the canonical envelope with the expected kind.
  (let [stage-failures
        {:sci-error
         #(source/evaluate "(dsp/defn oops [s]" {:definition 'oops})
         :invalid-definition
         #(dsp/link {:dsp/kind :function
                     :name 'missing
                     :params ['sample]
                     :body ['(unknown sample)]
                     :source {:namespace 'dsp.stage}})
         :cyclic-dependency
         #(dsp/link {:dsp/kind :function :name 'a :params ['x]
                     :body ['(b x)] :source {:namespace 'dsp.stage}}
                    {:definitions {'dsp.stage/b {:dsp/kind :function :name 'b
                                                 :params ['x] :body ['(a x)]
                                                 :source {:namespace 'dsp.stage}}}})
         :unsupported-capability
         #(dsp/compile fixtures/gain {:target :wasm})
         :unsupported-option
         #(dsp/compile fixtures/gain {:target :jvm :float->int :bogus})
         :invalid-ir
         #(ir/validate-runtime-policy! [{:op :add :effects #{:bogus}}])
         :unsafe-audio-path
         #(dsp/compile dynamic-index-definition
                       {:target :jvm :entry :process :strict-safety? true})
         :backend-error
         #(with-redefs [js-backend/compile-artifact
                        (fn [_] (throw (RuntimeException. "boom")))]
            (dsp/compile fixtures/gain {:target :js :entry :process}))}]
    (doseq [[expected-kind trigger] stage-failures]
      (let [data (data-of trigger)]
        (is (error/classified? data) (str "classified: " expected-kind))
        (is (= expected-kind (error/kind data)) (str "kind: " expected-kind))))))

(deftest a-failure-carries-the-context-of-its-stage
  (testing "the capability check names the target and what it serves"
    (let [data (data-of #(dsp/compile fixtures/gain {:target :wasm}))]
      (is (= :unsupported-capability (error/kind data)))
      (is (= :wasm (:target data)))))
  (testing "an option failure names the option and its valid values"
    (let [data (data-of #(dsp/compile fixtures/gain {:target :jvm
                                                     :float->int :bogus}))]
      (is (= :unsupported-option (error/kind data)))
      (is (= :float->int (:option data)))
      (is (= #{:saturating :native} (:expected data)))
      (is (= :bogus (:actual data)))))
  (testing "a cycle carries its dependency path"
    (let [data (data-of
                #(dsp/link {:dsp/kind :function :name 'a :params ['x]
                            :body ['(b x)] :source {:namespace 'dsp.cycle}}
                           {:definitions {'dsp.cycle/b
                                          {:dsp/kind :function :name 'b
                                           :params ['x] :body ['(a x)]
                                           :source {:namespace 'dsp.cycle}}}}))]
      (is (= :cyclic-dependency (error/kind data)))
      (is (= ['dsp.cycle/a 'dsp.cycle/b 'dsp.cycle/a] (:dependency-path data)))))
  (testing "a definition error retains its source and path"
    (let [data (data-of #(dsp/link {:dsp/kind :function
                                    :name 'missing
                                    :params ['sample]
                                    :body ['(unknown sample)]
                                    :source {:namespace 'dsp.missing}}))]
      (is (= :invalid-definition (error/kind data)))
      (is (= [:body 0] (:dsp/path data)))
      (is (= '(unknown sample) (:dsp/form data))))))

(deftest the-boundary-classifies-but-never-reclassifies
  (testing "a raw host failure becomes the stage's kind, and keeps its cause"
    (let [thrown (try
                   (error/boundary :backend-error {:target :js}
                                   #(throw (RuntimeException. "kaboom")))
                   nil
                   (catch clojure.lang.ExceptionInfo error error))]
      (is (= :backend-error (error/kind (ex-data thrown))))
      (is (= :js (:target (ex-data thrown))))
      (is (instance? RuntimeException (.getCause thrown)))))
  (testing "an unclassified ex-info is wrapped with the stage's kind and data"
    (let [thrown (try
                   (error/boundary :invalid-ir {:target :wasm}
                                   #(throw (ex-info "mid" {:detail :inner})))
                   nil
                   (catch clojure.lang.ExceptionInfo error error))]
      (is (= :invalid-ir (error/kind (ex-data thrown))))
      (is (= :inner (:detail (ex-data thrown))))
      (is (= :wasm (:target (ex-data thrown))))))
  (testing "an already-classified failure passes through untouched"
    (let [thrown (try
                   (error/boundary :backend-error {:target :js}
                                   #(error/fail "already" :unsafe-audio-path
                                                {:dsp/definition 'x}))
                   nil
                   (catch clojure.lang.ExceptionInfo error error))]
      (is (= :unsafe-audio-path (error/kind (ex-data thrown))))
      (is (= 'x (:dsp/definition (ex-data thrown))))
      (is (nil? (:target (ex-data thrown)))))))

(deftest the-envelope-drops-absent-keys-and-keeps-its-kind
  (is (= {:dsp/error :invalid-definition :target :js}
         (error/envelope :invalid-definition {:target :js :precision nil})))
  (is (= :invalid-definition
         (error/kind (error/envelope :invalid-definition
                                     {:dsp/error :something-else})))))

(deftest sci-failures-are-sci-errors
  (testing "a read failure"
    (let [data (data-of #(source/evaluate "(dsp/defn oops [s]" {:definition 'oops}))]
      (is (= :sci-error (error/kind data)))
      (is (string? (:dsp/source data)))))
  (testing "an eval failure: a call the source never defined"
    (let [data (data-of #(source/evaluate "(ns user) (never-defined 1 2)"
                                          {:definition 'oops}))]
      (is (= :sci-error (error/kind data)))))
  (testing "a source that does not define the requested name is not a read failure"
    (let [data (data-of
                #(source/evaluate "(ns source.nothing
  (:require [omkamra.dsp :as dsp]))

(dsp/defn a [s] s)"
                                  {:definition 'source.nothing/b}))]
      (is (= :invalid-definition (error/kind data)))
      (is (= 'source.nothing/b (:dsp/definition data))))))
