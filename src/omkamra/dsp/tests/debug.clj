(ns omkamra.dsp.tests.debug
  "Tests for `omkamra.dsp.debug` — the compilation dump (P15)."
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is]]
            [omkamra.dsp :as dsp]
            [omkamra.dsp.debug :as debug]
            [omkamra.dsp.harness.fixtures :as fixtures]))

(deftest a-dump-showcases-every-stage-for-every-target
  ;; The acceptance: inspectable pure data for all four targets, without
  ;; scraping console output. A `:process` entry is the one all four share.
  (let [outputs {:interpreter #{:ir}
                 :jvm #{:class-name}
                 :js #{:forms :source}
                 :wasm #{:wat :memory :exports}}]
    (doseq [target [:interpreter :jvm :js :wasm]]
      (let [dump (dsp/dump #'fixtures/gain {:target target :entry :process})]
        (is (= target (:target dump)) (str (name target) ": target"))
        (is (= :process (:entry dump)) (str (name target) ": entry"))
        (is (= #{:target :entry :options :descriptor :unit :ir :ir-text
                 :diagnostics :realtime :abi :target-output}
               (set (keys dump)))
            (str (name target) ": every stage, and no more"))
        (is (map? (:descriptor dump)) (str (name target) ": the normalized entry"))
        (is (string? (:ir-text dump)))
        (is (map? (:abi dump)))
        (is (false? (get-in dump [:realtime :allocations?])))
        (is (= (outputs target) (set (keys (:target-output dump))))
            (str (name target) ": the target's own output"))
        ;; Pure data is the point: it prints and reads back as EDN, so a dump can
        ;; travel between the JVM and a page.
        (is (= (set (keys dump))
               (set (keys (edn/read-string (pr-str dump)))))
            (str (name target) ": the dump is pure data"))))))

(deftest a-dump-shows-the-safety-flags-and-diagnostics-together
  ;; The dump is where a warning and its `:realtime` flag can be read side by
  ;; side — the reason to expose the stages rather than only the artifact.
  (let [dynamic {:dsp/kind :function
                 :name 'scratch-bounds
                 :params [{:name 'sample :type :float} {:name 'i :type :int}]
                 :process {:input :sample :controls [{:name 'i :type :int}]}
                 :return-type :float
                 :body ['(let [buf (array :float 2)] (aget buf i))]}
        dump (dsp/dump dynamic {:entry :process})]
    (is (true? (get-in dump [:realtime :dynamic-indices?])))
    (is (some #(= :dynamic-array-index (:dsp/warning %)) (:diagnostics dump)))))

(deftest the-dsp-facade-dump-is-the-debug-implementation
  (is (identical? dsp/dump debug/dump)
      "the facade re-exports the one function, not a wrapper")
  (is (= (debug/dump #'fixtures/gain {:target :interpreter :entry :process})
         (dsp/dump #'fixtures/gain {:target :interpreter :entry :process}))))
