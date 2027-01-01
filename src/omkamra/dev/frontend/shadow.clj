(ns omkamra.dev.frontend.shadow
  "Implementation of Shadow CLJS build and generated-asset management.

  Shadow's runtime and build registry are process-global, so the lifecycle state
  that tracks them is too: one container (surviving `tools/reload`) holds the lock
  that serializes server start/stop/restart and `clean-build!`, whether this
  component owns the embedded server, the `shadow-cljs.edn` digest it started
  with, the watched workers, and each build's compilation status. `build-status`
  and `recompile!` expose that status; `clean-build!` deletes a build's cache and
  output. Serving waits for an in-flight build and refuses to serve a failed one."
  (:require [clojure.core.async :as async]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [integrant.core :as ig]
            [shadow.cljs.devtools.api :as shadow]
            [shadow.cljs.devtools.server :as shadow-server]
            [shadow.cljs.devtools.server.worker :as shadow-worker])
  (:import [java.nio.file Files]
           [java.security MessageDigest]))

(declare check-config!)

(defn- build-id
  [build-or-namespace]
  (if (keyword? build-or-namespace)
    build-or-namespace
    (keyword (str build-or-namespace))))

(defn page-module
  "The module whose page the on-demand frontend serves, or nil when the build has
  no page module.

  An explicit `:omkamra.dev.frontend/module` wins. Otherwise a single module is
  the page; a module marked `:default true` is; with several, the page is the
  non-web-worker module with no dependencies (Shadow's own default-module rule,
  which excludes `:web-worker` modules). Two such candidates are ambiguous and
  are an error rather than a silently skipped build — that silence is what made a
  multi-module page 404 with no clue why."
  [build-id build]
  (let [modules (:modules build)
        explicit (:omkamra.dev.frontend/module build)
        default (some (fn [[id config]] (when (:default config) id)) modules)]
    (cond
      explicit
      (if (contains? modules explicit)
        explicit
        (throw (ex-info "the frontend module named by the build does not exist"
                        {:build-id build-id :module explicit
                         :modules (vec (keys modules))})))

      (= 1 (count modules))
      (ffirst modules)

      default
      default

      :else
      (let [candidates (->> modules
                            (remove (fn [[_ config]] (:web-worker config)))
                            (remove (fn [[_ config]] (seq (:depends-on config))))
                            (mapv key))]
        (case (count candidates)
          0 nil
          1 (first candidates)
          (throw (ex-info "the build has several page modules; name one with :omkamra.dev.frontend/module"
                          {:build-id build-id :candidates candidates})))))))

(defn module-order
  "The page module and its transitive dependencies, dependencies first.

  A multi-module browser build needs its base modules loaded before the page
  module; Shadow names each module's file by its id, so the page emits one script
  tag per module in this order. A single-module build yields just that module."
  [modules module]
  (let [order (volatile! [])
        seen (volatile! #{})]
    (letfn [(visit [id]
              (when-not (contains? @seen id)
                (vswap! seen conj id)
                (doseq [dependency (sort (:depends-on (get modules id)))]
                  (visit dependency))
                (vswap! order conj id)))]
      (visit module)
      @order)))

(def ^:private servable-targets
  "Shadow targets whose output a browser can load as files.

  A `:browser` build is a *page*: scripts the generated HTML names, in dependency
  order. An `:esm` build is a *module graph* something other than a page loads --
  a worklet, say -- and it names its own chunks with relative imports, so a
  worklet's module loader resolves them against the module's own URL. Neither the
  page rule nor the script order applies to it; only the files do."
  #{:browser :esm})

(defn- asset-path
  "The URL prefix a build's output is served at, or nil.

  `:asset-path` is Shadow's own key, and only the `:browser` target has one: an
  ES module graph needs no prefix, because the module names its chunks relatively.
  A build whose target has no such key declares the frontend's, the way it can
  name its page module with `:omkamra.dev.frontend/module`."
  [build]
  (or (:omkamra.dev.frontend/asset-path build)
      (:asset-path build)))

(defn servable-build-descriptor
  "The asset half of a build descriptor for `build-id` and its config, or nil.

  `:build-id`, `:output-dir`, and `:asset-path`: what serving the build's files
  needs. A page build needs exactly these plus its module, so `browser-build`
  merges the two rather than repeating the rules."
  [build-id build]
  (let [path (asset-path build)]
    (when (and (contains? servable-targets (:target build))
               (seq (:output-dir build))
               (seq path))
      {:build-id build-id
       :output-dir (:output-dir build)
       :asset-path (str/replace path #"/$" "")})))

(defn servable-builds
  "Every registered build whose output is served as files, in build-id order.

  This is what the asset route iterates: a page build serves its scripts and
  runtime chunks, and a module build serves its graph, and only the first of them
  has a page."
  []
  (check-config!)
  (let [builds (get-in (shadow/get-config) [:builds])]
    (->> (sort (keys builds))
         (keep (fn [build-id]
                 (servable-build-descriptor build-id (get builds build-id))))
         vec)))

(defn browser-build
  "Return a compatible browser build descriptor for `build-or-namespace`, or nil.

  A descriptor has `:build-id`, `:namespace`, `:output-dir`, `:asset-path`,
  `:module`, and `:scripts` (module ids in dependency order). Shared by the
  development frontend and `omkamra.dev.deploy` so single-module and
  multi-module builds have one source of truth for script selection."
  [build-or-namespace]
  (check-config!)
  (let [build-id (build-id build-or-namespace)
        build (get-in (shadow/get-config) [:builds build-id])]
    (when (= :browser (:target build))
      (let [module (page-module build-id build)]
        (when (and module (servable-build-descriptor build-id build))
          (assoc (servable-build-descriptor build-id build)
                 :namespace (symbol (name build-id))
                 :module module
                 :scripts (module-order (:modules build) module)))))))

(defn configured-build-ids
  "Return the set of all registered Shadow build ids, compatible or not."
  []
  (check-config!)
  (set (keys (get-in (shadow/get-config) [:builds]))))

(defn list-builds
  "Return all registered, compatible browser build descriptors."
  []
  (check-config!)
  (->> (keys (get-in (shadow/get-config) [:builds]))
       sort
       (keep browser-build)
       vec))

;; ---------------------------------------------------------------------------
;; Process-global runtime state
;; ---------------------------------------------------------------------------

(def ^:private default-compile-timeout-ms
  "How long a request waits for an in-flight build before answering 504."
  60000)

(defn- now
  []
  (System/currentTimeMillis))

(defn- single-line
  [text limit]
  (let [text (-> (str text) (str/replace #"\s+" " ") (str/trim))]
    (if (> (count text) limit) (str (subs text 0 limit) "…") text)))

(defn- new-build-status
  [build-id]
  {:build-id build-id
   :state :not-started
   :watching? false
   :compiled nil
   :up-to-date? false
   :warnings []
   :error nil
   :pruned nil
   :timestamp nil
   :epoch 0})

(defonce ^:private runtime
  ;; Shadow's runtime is a JVM singleton, so its lifecycle state must be too. A
  ;; `defonce` atom survives `tools/reload`, unlike the Integrant handle that
  ;; used to hold this state, so a reload cannot orphan a running server or
  ;; watcher. `:taps` maps a build id to the channel the worker's output is
  ;; tapped into; `:builds` maps a build id to its status.
  (atom {:lifecycle-lock (Object.)
         :shadow-owned? false
         :shadow-started? false
         :config-digest nil
         :workers {}
         :taps {}
         :builds {}}))

(defn lifecycle-lock-object
  "The process-global object serializing Shadow lifecycle operations."
  []
  (:lifecycle-lock @runtime))

(defmacro with-shadow-lifecycle-lock
  "Run `body` holding the shared Shadow lifecycle lock.

  `omkamra.dev.deploy.build` uses this too, so a release cannot interleave with a
  dev-server restart or a `clean-build!`."
  [& body]
  `(locking (lifecycle-lock-object) ~@body))

(defn- build-state-of
  [build-id]
  (get-in @runtime [:builds build-id] (new-build-status build-id)))

(defn- update-build!
  [build-id f & args]
  (swap! runtime update-in [:builds build-id]
         (fn [status] (apply f (or status (new-build-status build-id)) args))))

(defn- config-file
  []
  (io/file "shadow-cljs.edn"))

(defn- sha256
  [^String text]
  (let [digest (MessageDigest/getInstance "SHA-256")]
    (apply str (map #(format "%02x" (bit-and ^long % 0xff))
                    (.digest digest (.getBytes text "UTF-8"))))))

(defn- config-digest
  []
  (let [file (config-file)]
    (when (.isFile file) (sha256 (slurp file)))))

(defn- read-config!
  "Parse and validate `shadow-cljs.edn`, throwing a clear `ex-info` if unusable."
  []
  (let [file (config-file)]
    (when-not (.isFile file)
      (throw (ex-info "shadow-cljs.edn is missing" {:file (.getPath file)})))
    (let [data (try
                 (edn/read-string (slurp file))
                 (catch Throwable throwable
                   (throw (ex-info (str "shadow-cljs.edn is not valid EDN: "
                                        (or (ex-message throwable) throwable))
                                   {:file (.getPath file)}
                                   throwable))))]
      (when-not (and (map? data) (map? (:builds data)))
        (throw (ex-info "shadow-cljs.edn has no :builds map"
                        {:file (.getPath file)})))
      data)))

(defn- stop-tracked-watchers!
  []
  (doseq [build-id (keys (:workers @runtime))]
    (when (try (shadow/worker-running? build-id) (catch Throwable _ false))
      (try (shadow/stop-worker build-id) (catch Throwable _ nil))))
  ;; A stopped worker closes its output mult and so its tap, but close explicitly
  ;; too: a channel created for a watch that then failed would otherwise leak a
  ;; parked `go-loop`.
  (doseq [channel (vals (:taps @runtime))]
    (async/close! channel))
  (swap! runtime assoc :workers {} :taps {}))

(defn- restart-shadow!
  "Stop and restart the embedded Shadow server after `shadow-cljs.edn` changed.

  Called with the lifecycle lock held. The config is validated *before* the
  running server is stopped, so a broken file leaves the working server alive and
  the recorded digest unchanged."
  [current-digest]
  (when-not (:shadow-owned? @runtime)
    (throw (ex-info (str "shadow-cljs.edn changed while an external Shadow server "
                         "is running; restart it to pick up the change")
                    {:config-digest current-digest})))
  (read-config!)
  (stop-tracked-watchers!)
  (shadow-server/stop!)
  (swap! runtime assoc :shadow-started? false :shadow-owned? false
         :config-digest nil :workers {} :taps {} :builds {})
  ;; State is already reset above, so a failed start leaves no server recorded and
  ;; no digest advanced: the next call retries cleanly once the file is fixed.
  (let [result (try
                 (shadow-server/start!)
                 (catch Throwable throwable
                   (throw (ex-info (str "Shadow server failed to start after "
                                        "shadow-cljs.edn changed: "
                                        (or (ex-message throwable) throwable))
                                   {:config-digest current-digest}
                                   throwable))))]
    (swap! runtime assoc
           :shadow-started? true
           :shadow-owned? (= result ::shadow-server/started)
           :config-digest current-digest)))

(defn- check-config!
  "Restart the embedded server when `shadow-cljs.edn` content changed."
  []
  (with-shadow-lifecycle-lock
    (let [current (config-digest)
          recorded (:config-digest @runtime)]
      (when (and (:shadow-started? @runtime)
                 recorded
                 current
                 (not= current recorded))
        (restart-shadow! current)))))

(defn- ensure-shadow-runtime!
  "Start the Shadow server if needed, restarting it for a changed config."
  []
  (with-shadow-lifecycle-lock
    (check-config!)
    (when-not (:shadow-started? @runtime)
      (let [digest (config-digest)
            result (shadow-server/start!)]
        (swap! runtime assoc
               :shadow-started? true
               :shadow-owned? (= result ::shadow-server/started)
               :config-digest digest)))))

;; ---------------------------------------------------------------------------
;; Watching and build lifecycle
;; ---------------------------------------------------------------------------

(defn- shadow-not-started?
  [throwable]
  (and (instance? clojure.lang.ExceptionInfo throwable)
       (re-find #"has not been started yet" (or (ex-message throwable) ""))))

(defn- worker-running?*
  "The raw watcher predicate, without the `shadow-cljs.edn` freshness check.

  Returns false before the embedded Shadow server has been started."
  [build]
  (try
    (shadow/worker-running? (build-id build))
    (catch clojure.lang.ExceptionInfo throwable
      (if (shadow-not-started? throwable)
        false
        (throw throwable)))))

(defn worker-running?
  "Return whether Shadow is watching `build`.

  Checks `shadow-cljs.edn` freshness first, so a server whose build registry is
  stale is restarted before the answer is read. Returns false before the
  embedded Shadow server has been started."
  [build]
  (check-config!)
  (worker-running?* build))

(defn- warning-summary
  [warning]
  (-> (select-keys warning [:resource-name :file :line :column :msg])
      (update :msg #(or % ""))))

(defn- info-warnings
  [info]
  (->> (:sources info)
       (mapcat :warnings)
       (map warning-summary)
       (distinct)
       vec))

(defn- error-summary
  [worker report]
  (let [failure (:failure-data (deref (:state-ref worker)))
        throwable (:ex failure)
        data (ex-data throwable)
        message (or (ex-message throwable) (some-> report str))]
    (cond-> {:message (single-line message 400)}
      (:file data) (assoc :file (str (:file data)))
      (:line data) (assoc :line (:line data))
      (:column data) (assoc :column (:column data)))))

(defn- handle-build-message!
  "Fold one worker output message into the build's status.

  This is the single writer of `:state`, so an autobuild on a file save and a
  manual `recompile!` are tracked identically. Exposed for tests via its var."
  [build-id worker {:keys [type info report]}]
  (case type
    :build-start
    (update-build! build-id assoc :state :compiling :timestamp (now))

    :build-complete
    (let [compiled (count (:compiled info))]
      (update-build! build-id
                     (fn [status]
                       (-> status
                           (assoc :state :ok
                                  :compiled compiled
                                  :up-to-date? (zero? compiled)
                                  :warnings (info-warnings info)
                                  :error nil
                                  :timestamp (now))
                           (update :epoch inc)))))

    :build-failure
    (update-build! build-id
                   (fn [status]
                     (-> status
                         (assoc :state :failed
                                :compiled nil
                                :up-to-date? false
                                :error (error-summary worker report)
                                :timestamp (now))
                         (update :epoch inc))))

    nil))

(defn- start-lifecycle-tap!
  "Dispatch the messages arriving on `channel` into build status."
  [build-id worker channel]
  (async/go-loop []
    (when-let [message (async/<! channel)]
      (try
        (handle-build-message! build-id worker message)
        (catch Throwable _ nil))
      (recur)))
  channel)

(defn- attach-tap!
  "Ensure `build-id` has a lifecycle tap into its worker.

  Called with the lifecycle lock held. Starts the watcher if it is not running
  and taps the worker's output through `:log-chan`, so the very first compile is
  tracked. `:sync false` matters: the default makes `shadow/watch` block until
  that first compile finishes, which would hold the lifecycle lock across a slow
  compile; the compile is asynchronous instead and waited for outside the lock."
  [build-id]
  (when-not (get-in @runtime [:taps build-id])
    (let [channel (async/chan 256)]
      (try
        (if (worker-running?* build-id)
          (shadow-worker/watch (shadow/get-worker build-id) channel)
          (let [result (shadow/watch build-id {:autobuild true
                                               :sync false
                                               :log-chan channel})]
            (when-not (#{:watching :already-watching} result)
              (throw (ex-info "Shadow CLJS watch failed"
                              {:build-id build-id :result result})))))
        (swap! runtime assoc-in [:taps build-id] channel)
        (start-lifecycle-tap! build-id (shadow/get-worker build-id) channel)
        (catch Throwable throwable
          (async/close! channel)
          (throw throwable)))))
  (get-in @runtime [:taps build-id]))

(defn- ensure-watch!
  "Start watching `page`'s build, registering build lifecycle tracking once."
  [page]
  (with-shadow-lifecycle-lock
    (ensure-shadow-runtime!)
    (let [build-id (:build-id page)]
      (attach-tap! build-id)
      (swap! runtime assoc-in [:workers build-id] (shadow/get-worker build-id))
      (update-build! build-id assoc :watching? true))
    page))

(defn- ensure-tap!
  "Attach a lifecycle tap to an already-running watcher that has none.

  `recompile!` may meet a watcher started outside this component; without a tap
  its status `:epoch` would never advance and `await-epoch!` would stall."
  [build-id]
  (with-shadow-lifecycle-lock
    (attach-tap! build-id)))

;; ---------------------------------------------------------------------------
;; Status and synchronous rebuild
;; ---------------------------------------------------------------------------

(defn build-status
  "A compact, serializable status for `build-or-namespace`.

  `:state` is `:not-started`, `:compiling`, `:ok`, or `:failed`; `:watching?` is
  independent of it; `:compiled` counts files in the latest compile (nil before
  one), `:up-to-date?` is true when the last compile succeeded with nothing to
  do, `:warnings` and `:error` are concise and serializable, and `:timestamp` is
  epoch millis of the last transition."
  [build-or-namespace]
  (check-config!)
  (let [build-id (build-id build-or-namespace)
        status (build-state-of build-id)]
    (-> (select-keys status
                     [:build-id :state :watching? :compiled :up-to-date?
                      :warnings :error :pruned :timestamp])
        (assoc :watching? (boolean (worker-running?* build-id))))))

(defn- await-epoch!
  [build-id before-epoch timeout-ms]
  (let [deadline (+ (now) timeout-ms)]
    (loop []
      (let [status (build-state-of build-id)]
        (if (or (> (:epoch status) before-epoch)
                (>= (now) deadline))
          status
          (do (Thread/sleep 10) (recur)))))))

(defn recompile!
  "Synchronously recompile a **watched** Shadow build and return its status.

  Throws `ex-info` when the build is not watched (`{:state :not-started}`), or
  when the compile fails, with the failed `build-status` map as `ex-data`. On
  success the status distinguishes a fresh compile from `:up-to-date? true`."
  [build-or-namespace]
  (check-config!)
  (let [build-id (build-id build-or-namespace)]
    (when-not (worker-running?* build-id)
      (throw (ex-info "Shadow is not watching this build; request its page or asset first"
                      {:build-id build-id :state :not-started})))
    ;; A watcher started outside this component has no tap yet; without one its
    ;; `:epoch` would never advance and the wait below would stall until timeout.
    (ensure-tap! build-id)
    (let [before (:epoch (build-state-of build-id))
          result (shadow/watch-compile! build-id)
          _ (await-epoch! build-id before default-compile-timeout-ms)
          status (build-status build-id)]
      (when (= :watch-not-running result)
        (throw (ex-info "Shadow is not watching this build"
                        {:build-id build-id :state :not-started})))
      (if (= :failed (:state status))
        (throw (ex-info (str "Shadow build failed: " (get-in status [:error :message]))
                        status))
        status))))

(defn- await-settle!
  "Wait until `build-id` has a completed compile, or `:timeout`.

  A freshly watched build is `:not-started` until its first compile finishes, so
  that is waited for too; only `:ok` and `:failed` mean the image is settled."
  [build-id timeout-ms]
  (let [deadline (+ (now) timeout-ms)]
    (loop []
      (let [state (:state (build-state-of build-id))]
        (cond
          (contains? #{:ok :failed} state) state
          (< (now) deadline) (do (Thread/sleep 10) (recur))
          :else :timeout)))))

;; ---------------------------------------------------------------------------
;; HTTP
;; ---------------------------------------------------------------------------

(defn- text-response
  [status message]
  {:status status
   :headers {"content-type" "text/plain; charset=utf-8"
             "cache-control" "no-store"}
   :body (str message "\n")})

(defn- timeout-response
  [build-id timeout-ms]
  (text-response 504 (str "Shadow build " build-id " is still compiling after "
                          timeout-ms " ms")))

(defn- failure-response
  [build-id status]
  (let [{:keys [message file line column]} (:error status)]
    (text-response 500 (str "Shadow build " build-id " failed"
                            (when message (str ": " message))
                            (when file (str "\n  at " file
                                            (when line (str ":" line))
                                            (when column (str ":" column))))))))

(defn- content-type
  [file]
  (case (some-> (.getName file)
                (str/split #"\.")
                last
                str/lower-case)
    "css" "text/css; charset=utf-8"
    "html" "text/html; charset=utf-8"
    "js" "text/javascript; charset=utf-8"
    "json" "application/json; charset=utf-8"
    "map" "application/json; charset=utf-8"
    "svg" "image/svg+xml"
    "wasm" "application/wasm"
    "application/octet-stream"))

(defn- asset-file
  [{:keys [asset-path output-dir]} uri]
  (let [prefix (str asset-path "/")]
    (when (str/starts-with? uri prefix)
      (let [relative-path (subs uri (count prefix))
            root (.getCanonicalFile (io/file output-dir))
            file (.getCanonicalFile (io/file root relative-path))
            root-path (str (.getPath root) java.io.File/separator)]
        (when (and (not (str/blank? relative-path))
                   (str/starts-with? (.getPath file) root-path)
                   (.isFile file))
          file)))))

(defn asset-response
  "Watch and return a Ring response for a generated app asset, if any.

  Waits for an in-flight build to settle (504 on timeout) and refuses to serve a
  failed build (500) *before* looking for the file, so a build that failed on its
  first compile never falls through to 404."
  [compiler uri]
  (let [timeout-ms (get compiler :compile-timeout-ms default-compile-timeout-ms)]
    (some (fn [{:keys [asset-path] :as page}]
            (when (str/starts-with? uri (str asset-path "/"))
              (ensure-watch! page)
              (let [build-id (:build-id page)
                    state (await-settle! build-id timeout-ms)]
                (cond
                  (= :timeout state) (timeout-response build-id timeout-ms)
                  (= :failed state) (failure-response build-id (build-status build-id))
                  :else (when-let [file (asset-file page uri)]
                          {:status 200
                           :headers {"content-type" (content-type file)
                                     "cache-control" "no-store"}
                           :body (Files/readAllBytes (.toPath file))})))))
          (servable-builds))))

(defn page-response
  "Start watching the registered page on its first request and return its HTML."
  [compiler namespace-name]
  (check-config!)
  (when-let [{:keys [asset-path module scripts] :as page} (browser-build namespace-name)]
    (let [timeout-ms (get compiler :compile-timeout-ms default-compile-timeout-ms)]
      (ensure-watch! page)
      (let [build-id (:build-id page)
            state (await-settle! build-id timeout-ms)]
        (cond
          (= :timeout state) (timeout-response build-id timeout-ms)
          (= :failed state) (failure-response build-id (build-status build-id))
          :else {:status 200
                 :headers {"content-type" "text/html; charset=utf-8"
                           "cache-control" "no-store"}
                 :body (str "<!doctype html>\n"
                            "<html>\n"
                            "  <head><meta charset=\"utf-8\"></head>\n"
                            "  <body>\n"
                            (apply str
                                   (for [script (or (seq scripts) [module])]
                                     (str "    <script src=\"" asset-path "/" (name script) ".js\"></script>\n")))
                            "  </body>\n"
                            "</html>\n")})))))

;; ---------------------------------------------------------------------------
;; Build cleanup
;; ---------------------------------------------------------------------------

(defn- delete-tree!
  [file]
  (when (.exists ^java.io.File file)
    (doseq [child (reverse (file-seq file))]
      (.delete ^java.io.File child))))

(defn- canonical-descendant
  "The canonical file for `target` when it is strictly beneath `root`, else nil."
  [^java.io.File root ^java.io.File target]
  (let [root (.getCanonicalFile root)
        target (.getCanonicalFile target)
        prefix (str (.getPath root) java.io.File/separator)]
    (when (str/starts-with? (.getPath target) prefix)
      target)))

(defn clean-build!
  "Delete a build's Shadow cache and `.dev/` output and reset its status.

  Never starts the Shadow server, validates the build id against
  `shadow-cljs.edn`, stops the build's watcher first (so Shadow cannot write
  stale state back), and refuses any path that escapes `.shadow-cljs/builds/` or
  `.dev/`. Returns `{:build-id :stopped-watcher? :deleted-paths}`; no rebuild is
  triggered, and repeated calls are idempotent."
  [build-or-namespace]
  (check-config!)
  (let [build-id (build-id build-or-namespace)
        config (read-config!)
        build (get-in config [:builds build-id])]
    (when-not build
      (throw (ex-info (str "unknown build id: " build-id)
                      {:build-id build-id
                       :known (vec (sort (keys (:builds config))))})))
    (with-shadow-lifecycle-lock
      (let [watched? (worker-running?* build-id)
            _ (when watched? (shadow/stop-worker build-id))
            root (.getCanonicalFile (io/file "."))
            builds-root (io/file root ".shadow-cljs" "builds")
            cache (io/file root ".shadow-cljs" "builds" (name build-id))
            output (:output-dir build)
            dev-root (io/file root ".dev")
            output-file (when (seq output)
                          (let [file (io/file output)]
                            (if (.isAbsolute file) file (io/file root output))))
            cache-target (canonical-descendant builds-root cache)
            output-target (when output-file
                            (or (canonical-descendant dev-root output-file)
                                (throw (ex-info (str "build output-dir is outside .dev: " output)
                                                {:build-id build-id :output-dir output}))))
            targets (cond-> []
                      (and cache-target (.exists ^java.io.File cache-target))
                      (conj cache-target)

                      (and output-target (.exists ^java.io.File output-target))
                      (conj output-target))]
        (doseq [target targets] (delete-tree! target))
        (swap! runtime update :workers dissoc build-id)
        (when-let [channel (get-in @runtime [:taps build-id])]
          (async/close! channel))
        (swap! runtime update :taps dissoc build-id)
        (swap! runtime update :builds dissoc build-id)
        {:build-id build-id
         :stopped-watcher? (boolean watched?)
         :deleted-paths (mapv #(.getPath ^java.io.File %) targets)}))))

;; ---------------------------------------------------------------------------
;; Integrant
;; ---------------------------------------------------------------------------

(defmethod ig/init-key :omkamra.dev.frontend/compiler
  [_ options]
  {:compile-timeout-ms (get options :compile-timeout-ms default-compile-timeout-ms)})

(defmethod ig/halt-key! :omkamra.dev.frontend/compiler
  [_ _handle]
  (with-shadow-lifecycle-lock
    (stop-tracked-watchers!)
    (when (and (:shadow-started? @runtime) (:shadow-owned? @runtime))
      (shadow-server/stop!))
    (swap! runtime assoc :shadow-started? false :shadow-owned? false
           :config-digest nil)))
