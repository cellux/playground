(ns omkamra.dev.frontend-test
  (:require [clojure.set]
            [clojure.test :refer [deftest is testing]]
            [omkamra.dev.frontend :as frontend]
            [omkamra.dev.frontend.shadow :as shadow]))

(def ^:private page-module #'shadow/page-module)
(def ^:private module-order #'shadow/module-order)
(def ^:private servable-build-descriptor #'shadow/servable-build-descriptor)

(deftest browser-builds-are-discoverable
  (let [builds (frontend/list-builds)
        build (some #(when (= :rb.explores.dev.cljs (:build-id %)) %)
                    builds)]
    (is (seq builds))
    (is build)
    (is (= 'rb.explores.dev.cljs (:namespace build)))
    (is (= :main (:module build)))))

(deftest page-module-selection-covers-multi-module-builds
  (testing "a single module is the page"
    (is (= :main (page-module :x {:modules {:main {}}}))))
  (testing "an explicit module wins and is validated"
    (is (= :main (page-module :x {:omkamra.dev.frontend/module :main
                                  :modules {:main {} :worker {:web-worker true}}})))
    (is (thrown? clojure.lang.ExceptionInfo
                 (page-module :x {:omkamra.dev.frontend/module :nope
                                  :modules {:main {}}}))))
  (testing "a web worker is not mistaken for the page"
    (is (= :main (page-module :x {:modules {:main {} :worker {:web-worker true}}}))))
  (testing "genuine ambiguity is loud, not a silently dropped build"
    (is (thrown? clojure.lang.ExceptionInfo
                 (page-module :x {:modules {:a {} :b {}}})))))

(deftest module-order-loads-dependencies-first
  (is (= [:shared :main]
         (module-order {:shared {} :main {:depends-on #{:shared}}} :main)))
  (is (= [:shared :worker]
         (module-order {:shared {}
                        :worker {:depends-on #{:shared} :web-worker true}}
                       :worker)))
  (is (= [:main] (module-order {:main {}} :main))))

(deftest assets-are-served-without-a-page
  (testing "an ES module build is served under the frontend's own prefix"
    (is (= {:build-id :pool-worklet
            :output-dir ".dev/esm/x"
            :asset-path "/x/worklet"}
           (servable-build-descriptor
            :pool-worklet
            {:target :esm
             :output-dir ".dev/esm/x"
             :omkamra.dev.frontend/asset-path "/x/worklet/"}))
        "a trailing slash must not reach the prefix, or assets 404"))
  (testing "a page build still declares Shadow's own :asset-path"
    (is (= {:build-id :page :output-dir ".dev/page" :asset-path "/p"}
           (servable-build-descriptor :page
                                      {:target :browser
                                       :output-dir ".dev/page"
                                       :asset-path "/p/"}))))
  (testing "a build with nothing to serve is not served"
    (is (nil? (servable-build-descriptor :x {:target :esm :output-dir ".dev/x"})))
    (is (nil? (servable-build-descriptor :x {:target :node
                                             :output-dir ".dev/x"
                                             :asset-path "/x"})))
    (is (nil? (servable-build-descriptor :x {:target :browser :asset-path "/x"})))))

(deftest a-module-build-is-served-but-is-not-a-page
  (let [assets (map :build-id (frontend/asset-builds))
        pages (map :build-id (frontend/list-builds))]
    (is (some #{:omkamra.dsp.pool-worklet} assets)
        "the pool worklet module must be served: a worklet loads it by URL")
    (is (not (some #{:omkamra.dsp.pool-worklet} pages))
        "and it is not a page: it has no HTML and no script order")
    (is (empty? (clojure.set/difference (set pages) (set assets)))
        "every page is also servable")))

(deftest runtime-discovery-is-safe-before-shadow-starts
  (testing "all builds"
    (is (map? (frontend/list-runtimes))))
  (testing "one build"
    (is (vector? (frontend/list-runtimes :rb.explores.dev.cljs))))
  (is (false? (frontend/worker-running? :rb.explores.dev.cljs))))
