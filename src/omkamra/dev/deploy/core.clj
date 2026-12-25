(ns omkamra.dev.deploy.core
  "Orchestration of the deploy pipeline: sync, build, stage, commit, push.

  The public facade is `omkamra.dev.deploy`; Git primitives live in
  `omkamra.dev.deploy.git` and Shadow release builds in
  `omkamra.dev.deploy.build`. Every function here takes an already-validated
  target descriptor from `omkamra.dev.deploy.config/load-target`."
  (:require [clojure.java.io :as io]
            [omkamra.dev.deploy.build :as build]
            [omkamra.dev.deploy.git :as git]
            [omkamra.dev.deploy.site :as site]))

(defn- find-app
  [target app-id]
  (or (some (fn [app] (when (= app-id (:id app)) app)) (:apps target))
      (throw (ex-info (str "no app " (pr-str app-id) " in target " (pr-str (:target target)))
                      {:type ::unknown-app
                       :target (:target target)
                       :app-id app-id
                       :known (mapv :id (:apps target))}))))

;; ---------------------------------------------------------------------------
;; Landing page and .nojekyll
;; ---------------------------------------------------------------------------

(defn- published-app?
  [repo-dir app]
  (.isFile (io/file repo-dir (:path app) "index.html")))

(defn- unpublished-apps
  [repo-dir target]
  (->> (:apps target)
       (remove #(published-app? repo-dir %))
       (mapv :id)))

(defn- write-landing-page!
  [repo-dir target]
  (let [published (filter #(published-app? repo-dir %) (:apps target))]
    (spit (io/file repo-dir "index.html") (site/landing-html target published))
    (mapv :id published)))

(defn- ensure-nojekyll!
  [repo-dir target]
  (when (get-in target [:site :nojekyll?])
    (let [file (io/file repo-dir ".nojekyll")]
      (when-not (.exists file)
        (spit file "")))))

;; ---------------------------------------------------------------------------
;; Read-only inspection and cloning
;; ---------------------------------------------------------------------------

(defn repo-status
  [target]
  (git/repo-status (git/repo-opts target)))

(defn sync-repo!
  "Clone a missing checkout or fast-forward a clean one."
  [target]
  (git/sync! (git/repo-opts target)))

;; ---------------------------------------------------------------------------
;; Building and staging
;; ---------------------------------------------------------------------------

(defn build-app!
  "Build one app in release mode into a retained staging directory."
  [target app-id]
  (build/build-app! target (find-app target app-id)))

(defn- stage-app!*
  [target app-id {:keys [clean? ahead?] :or {clean? true ahead? true}}]
  (let [opts (git/repo-opts target)
        repo-dir (:dir opts)
        app (find-app target app-id)]
    (git/stage-preconditions! opts {:clean? clean? :ahead? ahead?})
    (let [report (build/build-app! target app)]
      (try
        (build/replace-directory! (:staging-dir report) (io/file repo-dir (:path app)))
        (ensure-nojekyll! repo-dir target)
        (write-landing-page! repo-dir target)
        (-> report
            (dissoc :staging-dir)
            (assoc :status :staged
                   :repo (.getPath repo-dir)
                   :app-path (:path app)
                   :unpublished-apps (unpublished-apps repo-dir target)))
        (finally
          (build/delete-tree! (:staging-dir report)))))))

(defn stage-app!
  "Build one app, replace its checkout subdirectory, and refresh the landing page.

  Leaves the checkout dirty for a subsequent `commit!` or `commit-and-push!`."
  [target app-id]
  (stage-app!* target app-id {}))

(defn- stage-all!*
  [target {:keys [clean? ahead?] :or {clean? true ahead? true}}]
  (let [opts (git/repo-opts target)
        repo-dir (:dir opts)
        apps (:apps target)]
    (git/stage-preconditions! opts {:clean? clean? :ahead? ahead?})
    (let [reports (mapv #(build/build-app! target %) apps)]
      (try
        (doseq [[app report] (map vector apps reports)]
          (build/replace-directory! (:staging-dir report) (io/file repo-dir (:path app))))
        (ensure-nojekyll! repo-dir target)
        (write-landing-page! repo-dir target)
        {:status :staged
         :target (:target target)
         :repo (.getPath repo-dir)
         :apps (mapv build/build-report->summary reports)
         :warnings (vec (mapcat :warnings reports))
         :unpublished-apps (unpublished-apps repo-dir target)}
        (finally
          (doseq [report reports]
            (build/delete-tree! (:staging-dir report))))))))

(defn stage-all!
  "Build every app first, then replace all checkout subdirectories at once.

  If any build fails, no app directory is modified."
  [target]
  (stage-all!* target {}))

(defn- app-managed-paths
  [target app-id]
  (let [app (find-app target app-id)]
    (cond-> [(:path app) "index.html"]
      (get-in target [:site :nojekyll?]) (conj ".nojekyll"))))

;; ---------------------------------------------------------------------------
;; Commit (local) and commit-and-push (remote)
;; ---------------------------------------------------------------------------

(defn commit!
  "Stage managed paths and commit locally; never fetches or pushes.

  Use this to prepare a release commit in an environment without Git
  credentials, then push from a credentialed environment."
  ([target] (commit! target {}))
  ([target options]
   (git/commit! (git/repo-opts target) (assoc options :target target))))

(defn commit-and-push!
  "Stage managed paths, commit, and push (never forced)."
  ([target] (commit-and-push! target {}))
  ([target options]
   (git/commit-and-push! (git/repo-opts target) (assoc options :target target))))

;; ---------------------------------------------------------------------------
;; Dry-run preview
;; ---------------------------------------------------------------------------

(defn- preview-dry-run!
  "Build `apps` into a self-contained preview directory without touching Git."
  [target apps]
  (let [opts (git/repo-opts target)
        repo-dir (:dir opts)
        repo-exists? (.exists repo-dir)
        _ (when repo-exists?
            (git/ensure-checkout! opts)
            (git/assert-clean! opts)
            (git/assert-not-ahead! opts))
        reports (mapv #(build/build-app! target %) apps)
        preview-dir (io/file (:root target) ".dev" "deploy-staging"
                             (:target-name target)
                             (str "preview-" (java.util.UUID/randomUUID)))]
    (try
      (doseq [[app report] (map vector apps reports)]
        (build/move-dir! (:staging-dir report) (io/file preview-dir (:path app))))
      (let [present? (fn [app]
                       (or (.isFile (io/file preview-dir (:path app) "index.html"))
                           (and repo-exists?
                                (.isFile (io/file repo-dir (:path app) "index.html")))))
            published (filter present? (:apps target))
            landing (site/landing-html target published)]
        (spit (io/file preview-dir "index.html") landing)
        {:status :dry-run
         :target (:target target)
         :repo-exists? repo-exists?
         :staging-dir (.getPath preview-dir)
         :landing-page landing
         :warnings (vec (mapcat :warnings reports))
         :unpublished-apps (mapv :id (remove present? (:apps target)))})
      (finally
        (doseq [report reports]
          (build/delete-tree! (:staging-dir report)))))))

;; ---------------------------------------------------------------------------
;; End-to-end pipelines
;; ---------------------------------------------------------------------------

(defn- deploy-app-remote!
  [target app-id options]
  (sync-repo! target)
  (let [staged (stage-app! target app-id)
        commit (commit-and-push!
                target
                (-> options
                    (assoc :paths (app-managed-paths target app-id))
                    (update :message #(or % (str "Deploy " (name app-id))))))]
    {:status (if (= :pushed (:status commit)) :deployed :no-changes)
     :target (:target target)
     :app-id app-id
     :remote? true
     :build (select-keys staged [:build-id :scripts :files :bytes :warnings
                                 :unpublished-apps])
     :commit commit}))

(defn- deploy-app-local!
  [target app-id _options]
  ;; Build and stage only: no commit (which would need a Git identity this
  ;; environment may not have), no clone, no fetch, no push.
  (assoc (stage-app!* target app-id {:clean? false :ahead? false})
         :remote? false))

(defn deploy-app!
  "Prepare one app for deployment without touching the Git remote by default.

  With `:remote? false` (the default) it builds the app in release mode and
  stages it into the local checkout, leaving the working tree dirty for review
  and for a later `commit!` or host-side commit. It never clones, fetches, or
  pushes, so it works without Git credentials. With `:remote? true` it
  `sync-repo!`s first and pushes afterward. Supported options: `:dry-run?`,
  `:remote?`, and `:message`."
  ([target app-id] (deploy-app! target app-id {}))
  ([target app-id options]
   (cond
     (:dry-run? options) (preview-dry-run! target [(find-app target app-id)])
     (:remote? options) (deploy-app-remote! target app-id options)
     :else (deploy-app-local! target app-id options))))

(defn- deploy-all-remote!
  [target options]
  (sync-repo! target)
  (let [staged (stage-all! target)
        commit (commit-and-push!
                target
                (-> options
                    (assoc :paths (git/default-managed-paths target))
                    (update :message #(or % "Deploy all apps"))))]
    {:status (if (= :pushed (:status commit)) :deployed :no-changes)
     :target (:target target)
     :remote? true
     :build staged
     :commit commit}))

(defn- deploy-all-local!
  [target _options]
  (assoc (stage-all!* target {:clean? false :ahead? false})
         :remote? false))

(defn deploy-all!
  "Prepare every app for deployment without touching the Git remote by default.

  Same options as `deploy-app!`."
  ([target] (deploy-all! target {}))
  ([target options]
   (cond
     (:dry-run? options) (preview-dry-run! target (:apps target))
     (:remote? options) (deploy-all-remote! target options)
     :else (deploy-all-local! target options))))
