(ns omkamra.dev.frontend-test
  (:require [clojure.java.io :as io]
            [clojure.set]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [omkamra.dev.frontend :as frontend]
            [omkamra.dev.frontend.shadow :as shadow]
            [shadow.cljs.devtools.api :as shadow-api]
            [shadow.cljs.devtools.server :as shadow-server]))

(def ^:private page-module #'shadow/page-module)
(def ^:private module-order #'shadow/module-order)
(def ^:private servable-build-descriptor #'shadow/servable-build-descriptor)
(def ^:private handle-build-message! #'shadow/handle-build-message!)
(def ^:private build-state-of #'shadow/build-state-of)
(def ^:private check-config! #'shadow/check-config!)
(def ^:private runtime #'shadow/runtime)

;; The lifecycle state is process-global (the point of the container), so a test
;; that mutates it must not leak into the next one.
(use-fixtures :each
  (fn [run]
    (let [saved @@runtime]
      (try
        (run)
        (finally
          (reset! @runtime saved))))))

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
  (testing "a build whose watcher was never started answers without throwing"
    (is (boolean? (frontend/worker-running? :rb.explores.dev.cljs)))))

;; ---------------------------------------------------------------------------
;; Build status and lifecycle
;; ---------------------------------------------------------------------------

(deftest build-status-reports-not-started-before-watching
  (let [status (frontend/build-status :omkamra.dev.frontend-test-unwatched)]
    (is (= :not-started (:state status)))
    (is (false? (:watching? status)))
    (is (nil? (:compiled status)))
    (is (false? (:up-to-date? status)))
    (is (= [] (:warnings status)))
    (is (nil? (:error status)))
    (is (nil? (:timestamp status)))))

(deftest recompile!-throws-when-not-watched
  (is (thrown-with-msg? clojure.lang.ExceptionInfo
                        #"not watching"
                        (frontend/recompile! :omkamra.dev.frontend-test-unwatched))))

(deftest recompile!-attaches-a-tap-to-an-untapped-watcher
  ;; A watcher started outside this component has no tap, so its `:epoch` would
  ;; never advance; `recompile!` must attach one before waiting.
  (let [tapped (atom false)
        build-id :dev.frontend.test-untapped]
    (swap! @runtime assoc-in [:builds build-id]
           {:build-id build-id :state :ok :epoch 1 :watching? true})
    (with-redefs-fn {#'shadow/check-config! (constantly nil)
                     #'shadow/worker-running?* (constantly true)
                     #'shadow/ensure-tap! (fn [_] (reset! tapped true))
                     #'shadow/await-epoch! (fn [id _ _] (build-state-of id))
                     #'shadow-api/watch-compile! (fn [_] :ok)}
      (fn []
        (let [status (frontend/recompile! build-id)]
          (is (= :ok (:state status)))
          (is @tapped "a tap is attached before waiting on the epoch"))))))

(deftest read-operations-check-config-freshness
  (let [checked (atom 0)]
    (with-redefs-fn {#'shadow/check-config! (fn [] (swap! checked inc))
                     #'shadow/worker-running?* (constantly false)}
      (fn []
        (frontend/worker-running? :omkamra.xmp)
        (is (pos? @checked) "worker-running? checks before answering")
        (reset! checked 0)
        (is (= :omkamra.xmp (:build-id (shadow/browser-build :omkamra.xmp))))
        (is (pos? @checked) "browser-build checks the config before reading it")))))

(deftest build-lifecycle-transitions-through-each-state
  (let [build-id :omkamra.dev.frontend-test-lifecycle
        worker {:state-ref (volatile! {:failure-data nil})}
        state #(:state (build-state-of build-id))]
    (handle-build-message! build-id worker {:type :build-start})
    (is (= :compiling (state)))
    (is (some? (:timestamp (build-state-of build-id))))

    (handle-build-message! build-id worker
                           {:type :build-complete
                            :info {:compiled #{:a :b}
                                   :sources [{:warnings [{:msg "careful"
                                                          :file "src/x.cljs"}]}]}})
    (is (= :ok (state)))
    (is (= 2 (:compiled (build-state-of build-id))))
    (is (false? (:up-to-date? (build-state-of build-id))))
    (is (= [{:file "src/x.cljs" :msg "careful"}]
           (:warnings (build-state-of build-id))))

    (handle-build-message! build-id worker {:type :build-complete :info {:compiled #{}}})
    (is (= :ok (state)))
    (is (true? (:up-to-date? (build-state-of build-id))))

    (vreset! (:state-ref worker)
             {:failure-data {:ex (ex-info "boom" {:file (io/file "src/x.cljs")
                                                  :line 3 :column 7})}})
    (handle-build-message! build-id worker {:type :build-failure :report "formatted"})
    (is (= :failed (state)))
    (is (= {:message "boom" :file "src/x.cljs" :line 3 :column 7}
           (:error (build-state-of build-id)))
        "a File location is stringified, so the status stays serializable")))

(deftest build-lifecycle-tracks-warnings-without-errors
  (let [build-id :omkamra.dev.frontend-test-warnings
        worker {:state-ref (volatile! {:failure-data nil})}]
    (handle-build-message! build-id worker
                           {:type :build-complete
                            :info {:compiled #{:a}
                                   :sources [{:warnings [{:msg "w"}]}]}})
    (let [status (build-state-of build-id)]
      (is (= :ok (:state status)))
      (is (seq (:warnings status)))
      (is (nil? (:error status))))))

;; ---------------------------------------------------------------------------
;; HTTP fail-fast
;; ---------------------------------------------------------------------------

(defn- asset-with
  [redefs uri]
  (with-redefs-fn redefs #(shadow/asset-response {:compile-timeout-ms 5} uri)))

(defn- fake-servable
  []
  [{:build-id :dev.frontend.test-page
    :asset-path "/x"
    :output-dir "/nonexistent/location"}])

(deftest asset-response-returns-504-on-compile-timeout
  (let [response (asset-with {#'shadow/servable-builds fake-servable
                              #'shadow/ensure-watch! identity
                              #'shadow/await-settle! (fn [_ _] :timeout)}
                             "/x/main.js")]
    (is (= 504 (:status response)))
    (is (= "text/plain; charset=utf-8" (get-in response [:headers "content-type"])))
    (is (= "no-store" (get-in response [:headers "cache-control"])))
    (is (re-find #"still compiling" (:body response)))))

(deftest asset-response-returns-500-on-a-failed-build
  (let [response (asset-with {#'shadow/servable-builds fake-servable
                              #'shadow/ensure-watch! identity
                              #'shadow/await-settle! (fn [_ _] :failed)
                              ;; The 500 must be decided before the file is ever
                              ;; looked for: touching it here is the check.
                              #'shadow/asset-file
                              (fn [& _]
                                (throw (AssertionError.
                                        "asset-file must not be consulted for a failed build")))
                              #'shadow/build-status
                              (fn [_] {:state :failed
                                       :error {:message "kaboom"
                                               :file "src/app.cljs"
                                               :line 12
                                               :column 1}})}
                             "/x/main.js")]
    (is (= 500 (:status response)))
    (is (= "text/plain; charset=utf-8" (get-in response [:headers "content-type"])))
    (is (re-find #"kaboom" (:body response)))
    (is (re-find #"src/app.cljs:12:1" (:body response)))
    (is (not (re-find #"<script|^import " (:body response)))
        "the body is the error, never a stale bundle")))

(deftest asset-response-still-404s-a-missing-file-under-an-ok-build
  (let [response (asset-with {#'shadow/servable-builds fake-servable
                              #'shadow/ensure-watch! identity
                              #'shadow/await-settle! (fn [_ _] :ok)}
                             "/x/main.js")]
    (is (nil? response)
        "a missing file under an :ok build falls through to the 404 handler")))

(deftest page-response-returns-500-before-looking-for-output
  (let [response (with-redefs-fn {#'shadow/browser-build
                                  (fn [_] {:build-id :dev.frontend.test-page
                                           :asset-path "/p"
                                           :module :main
                                           :scripts [:main]})
                                  #'shadow/ensure-watch! identity
                                  #'shadow/await-settle! (fn [_ _] :failed)
                                  #'shadow/build-status
                                  (fn [_] {:state :failed
                                           :error {:message "first compile failed"}})}
                   #(shadow/page-response {:compile-timeout-ms 5} 'dev.frontend.test-page))]
    (is (= 500 (:status response)))
    (is (re-find #"first compile failed" (:body response)))))

;; ---------------------------------------------------------------------------
;; shadow-cljs.edn auto-restart
;; ---------------------------------------------------------------------------

(deftest config-change-restarts-an-owned-server-once
  (let [calls (atom [])]
    (swap! @runtime assoc :shadow-started? true :shadow-owned? true
           :config-digest "old-digest")
    (with-redefs-fn {#'shadow/config-digest (fn [] "new-digest")
                     #'shadow/read-config! (fn [] {:builds {}})
                     #'shadow-server/stop! (fn [] (swap! calls conj :stop))
                     #'shadow-server/start! (fn []
                                              (swap! calls conj :start)
                                              ::shadow-server/started)}
      #(check-config!))
    (is (= [:stop :start] @calls))
    (is (= "new-digest" (:config-digest @(deref runtime))))
    (is (true? (:shadow-started? @(deref runtime))))))

(deftest config-change-with-an-external-server-throws-without-stopping
  (swap! @runtime assoc :shadow-started? true :shadow-owned? false
         :config-digest "old-digest")
  (with-redefs-fn {#'shadow/config-digest (fn [] "new-digest")
                   #'shadow/read-config! (fn [] {:builds {}})
                   #'shadow-server/stop! (fn [] (throw (AssertionError. "must not stop")))}
    #(is (thrown-with-msg? clojure.lang.ExceptionInfo
                           #"external"
                           (check-config!))))
  (is (= "old-digest" (:config-digest @(deref runtime)))))

(deftest invalid-config-is-rejected-before-the-server-is-stopped
  (swap! @runtime assoc :shadow-started? true :shadow-owned? true
         :config-digest "old-digest")
  (with-redefs-fn {#'shadow/config-digest (fn [] "new-digest")
                   #'shadow/read-config! (fn [] (throw (ex-info "bad edn" {})))
                   #'shadow-server/stop! (fn [] (throw (AssertionError. "must not stop")))}
    #(is (thrown-with-msg? clojure.lang.ExceptionInfo #"bad edn" (check-config!))))
  (is (= "old-digest" (:config-digest @(deref runtime)))))

(deftest an-unchanged-config-does-not-restart
  (swap! @runtime assoc :shadow-started? true :shadow-owned? true
         :config-digest "same-digest")
  (with-redefs-fn {#'shadow/config-digest (fn [] "same-digest")
                   #'shadow-server/stop! (fn [] (throw (AssertionError. "must not stop")))}
    #(check-config!))
  (is (= "same-digest" (:config-digest @(deref runtime)))))

;; ---------------------------------------------------------------------------
;; clean-build!
;; ---------------------------------------------------------------------------

(defn- with-fake-config
  [f]
  (with-redefs-fn {#'shadow/check-config! (constantly nil)
                   #'shadow/read-config!
                   (fn []
                     {:builds
                      {:dev.frontend.test-outside {:target :browser
                                                   :output-dir "/tmp/outside-the-repo"}
                       :dev.frontend.test-dot-dev {:target :browser
                                                   :output-dir ".dev"}
                       :dev.frontend.test-inside {:target :browser
                                                  :output-dir ".dev/cljs/dev/frontend/test-inside"}
                       :dev.frontend.test-traversal {:target :browser
                                                     :output-dir ".dev/../outside"}
                       :dev.frontend.test-symlink {:target :browser
                                                   :output-dir ".dev/cljs/dev/frontend/test-symlink"}
                       :dev.frontend.test-no-output {:target :browser}}})}
    f))

(deftest clean-build!-rejects-an-unknown-build-id
  (with-fake-config
    #(is (thrown-with-msg? clojure.lang.ExceptionInfo
                           #"unknown build id"
                           (frontend/clean-build! :dev.frontend.test-nope)))))

(deftest failed-start-after-stop-resets-state-for-retry
  (swap! @runtime assoc :shadow-started? true :shadow-owned? true
         :config-digest "old-digest" :workers {} :taps {} :builds {:x {:state :ok}})
  (with-redefs-fn {#'shadow/config-digest (fn [] "new-digest")
                   #'shadow/read-config! (fn [] {:builds {}})
                   #'shadow-server/stop! (fn [] nil)
                   #'shadow-server/start! (fn [] (throw (ex-info "cannot bind port" {})))}
    #(is (thrown-with-msg? clojure.lang.ExceptionInfo
                           #"failed to start"
                           (check-config!))))
  (let [state @(deref runtime)]
    (is (false? (:shadow-started? state)))
    (is (false? (:shadow-owned? state)))
    (is (nil? (:config-digest state)) "nothing is advanced, so the next call retries")
    (is (= {} (:workers state)))
    (is (= {} (:taps state)))
    (is (= {} (:builds state)))))

(deftest a-changed-config-restarts-once-under-concurrency
  ;; `check-config!` recomputes and compares the digest *inside* the lifecycle
  ;; lock, so concurrent callers restart exactly once. `alter-var-root` (not
  ;; `with-redefs`) because the redefinitions must be visible to other threads.
  (let [restarts (atom 0)
        originals {#'shadow-server/stop! @#'shadow-server/stop!
                   #'shadow-server/start! @#'shadow-server/start!
                   #'shadow/read-config! @#'shadow/read-config!
                   #'shadow/config-digest @#'shadow/config-digest}]
    (swap! @runtime assoc :shadow-started? true :shadow-owned? true
           :config-digest "old-digest" :workers {} :taps {} :builds {})
    (try
      (alter-var-root #'shadow-server/stop! (constantly (fn [] (swap! restarts inc))))
      (alter-var-root #'shadow-server/start! (constantly (fn [] ::shadow-server/started)))
      (alter-var-root #'shadow/read-config! (constantly (fn [] {:builds {}})))
      (alter-var-root #'shadow/config-digest (constantly (fn [] "new-digest")))
      (let [workers (doall (repeatedly 8 #(future (check-config!))))]
        (doseq [worker workers]
          (is (not= :timeout (deref worker 10000 :timeout)))))
      (is (= 1 @restarts)
          "the digest is re-checked under the lifecycle lock, so only one restart")
      (finally
        (doseq [[var original] originals]
          (alter-var-root var (constantly original)))))))

(deftest clean-build!-refuses-output-outside-dot-dev
  (with-fake-config
    #(is (thrown-with-msg? clojure.lang.ExceptionInfo
                           #"outside .dev"
                           (frontend/clean-build! :dev.frontend.test-outside))))
  (with-fake-config
    #(is (thrown-with-msg? clojure.lang.ExceptionInfo
                           #"outside .dev"
                           (frontend/clean-build! :dev.frontend.test-dot-dev))
         "`.dev` itself must not be deleted")))

(deftest clean-build!-rejects-path-traversal
  (with-fake-config
    #(is (thrown-with-msg? clojure.lang.ExceptionInfo
                           #"outside .dev"
                           (frontend/clean-build! :dev.frontend.test-traversal)))))

(deftest clean-build!-rejects-a-symlinked-output-escaping-dot-dev
  (let [link (io/file ".dev/cljs/dev/frontend/test-symlink")]
    (io/make-parents link)
    (when (.exists link) (.delete link))
    (if (try
          (java.nio.file.Files/createSymbolicLink
           (.toPath link) (.toPath (io/file "/tmp"))
           (make-array java.nio.file.attribute.FileAttribute 0))
          true
          (catch Throwable _ false))
      (try
        (with-fake-config
          #(is (thrown-with-msg? clojure.lang.ExceptionInfo
                                 #"outside .dev"
                                 (frontend/clean-build! :dev.frontend.test-symlink))))
        (finally
          (.delete link)))
      (is true "skipped: cannot create a symlink here"))))

(deftest clean-build!-is-idempotent-and-tolerates-a-build-without-output
  (with-fake-config
    (fn []
      (let [first-result (frontend/clean-build! :dev.frontend.test-inside)]
        (is (= :dev.frontend.test-inside (:build-id first-result)))
        (is (false? (:stopped-watcher? first-result)))
        (is (vector? (:deleted-paths first-result))))
      (is (= {:build-id :dev.frontend.test-no-output
              :stopped-watcher? false
              :deleted-paths []}
             (frontend/clean-build! :dev.frontend.test-no-output)))
      (is (= [] (:deleted-paths
                 (frontend/clean-build! :dev.frontend.test-no-output)))
          "a second call is a no-op"))))

(deftest clean-build!-resets-the-build-status
  (swap! @runtime assoc-in [:builds :dev.frontend.test-inside]
         {:build-id :dev.frontend.test-inside :state :ok :epoch 3})
  (with-fake-config
    #(frontend/clean-build! :dev.frontend.test-inside))
  (is (= :not-started
         (:state (build-state-of :dev.frontend.test-inside)))))
