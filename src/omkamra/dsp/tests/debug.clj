(ns omkamra.dsp.tests.debug
  "Tests for `omkamra.dsp.debug` — the compilation dump (P15)."
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [omkamra.dsp :as dsp]
            [omkamra.dsp.debug :as debug]
            [omkamra.dsp.harness.fixtures :as fixtures]
            [omkamra.dsp.ir :as ir]))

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

(deftest a-dump-runs-the-front-end-like-compile
  ;; A3: `debug/dump` routes through `omkamra.dsp.source/prepare`, so an
  ;; unlinked descriptor's `:dsp/dependencies`/`:definitions`/`:resolve`, a
  ;; `:namespaces` bundle, and a source string reach the pipeline exactly as
  ;; `dsp/compile` would. Before this, `dump` called `compiler/stages` directly
  ;; and refused source strings and ignored every front-end option.
  (let [callee (fn [ns] {:dsp/kind :function :name 'scale :params '[s a]
                         :return-type :float :body ['(* s a)]
                         :source {:namespace ns}})
        entry (fn [ns] {:dsp/kind :function :name 'entry :params '[s]
                        :return-type :float :body ['(scale s #dsp/float 2.0)]
                        :source {:namespace ns}})
        opts {:target :interpreter :entry :function}]
    (testing "an unlinked descriptor's :dsp/dependencies reach the link"
      (let [definition (assoc (entry 'dsp.dump.deps)
                              :dsp/dependencies
                              {'dsp.dump.deps/scale (callee 'dsp.dump.deps)})]
        (is (= (dsp/dump (dsp/link definition) opts)
               (dsp/dump definition opts))
            "dumping the unlinked value equals dumping its linked unit")))
    (testing ":definitions reach the link"
      (let [definition (entry 'dsp.dump.defs)
            supplied {'dsp.dump.defs/scale (callee 'dsp.dump.defs)}]
        (is (= (dsp/dump (dsp/link definition {:definitions supplied}) opts)
               (dsp/dump definition (assoc opts :definitions supplied))))))
    (testing ":resolve reaches the link"
      (let [definition (entry 'dsp.dump.resolve)
            resolved (callee 'dsp.dump.resolve)
            resolver (fn [id]
                       (when (= 'dsp.dump.resolve/scale id)
                         ['dsp.dump.resolve/scale resolved]))]
        (is (= (dsp/dump (dsp/link definition {:resolve resolver}) opts)
               (dsp/dump definition (assoc opts :resolve resolver))))))
    (testing "a source string and :namespaces reach the link"
      (let [bundle {'dsp.dump.lib {'scale (callee 'dsp.dump.lib)}}
            source (str "(ns dsp.dump.src"
                        " (:require [omkamra.dsp :as dsp] [dsp.dump.lib :as lib]))\n"
                        "(dsp/defn entry [s] (lib/scale s #dsp/float 2.0))")
            source-opts (assoc opts
                               :definition 'dsp.dump.src/entry
                               :namespaces bundle)
            dump (dsp/dump source source-opts)
            artifact (dsp/compile source source-opts)]
        (is (= (:ir-text dump) (ir/canonical-text (:ir artifact)))
            "the dumped IR is the compiled IR")
        (is (= (:abi dump) (:abi artifact))
            "and the ABI is too")))))

(deftest the-dsp-facade-dump-is-the-debug-implementation
  (is (identical? dsp/dump debug/dump)
      "the facade re-exports the one function, not a wrapper")
  (is (= (debug/dump #'fixtures/gain {:target :interpreter :entry :process})
         (dsp/dump #'fixtures/gain {:target :interpreter :entry :process}))))
