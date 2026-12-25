(ns omkamra.dev.deploy.build
  "In-process Shadow CLJS release builds and static bundle assembly.

  A release build compiles with `shadow/with-runtime` + `shadow/release*` (not
  `shadow/release`, which swallows failures) into a fresh staging directory
  under `.dev/deploy-staging/`, then removes Shadow's internal `manifest.edn`,
  copies the app's declared `:assets`, and writes a subpath-safe `index.html`.
  Compilation happens inside the running development JVM (RULES.md R1/R2).
  Nothing here touches the Git checkout; `omkamra.dev.deploy.core` moves a
  finished staging directory into place."
  (:require [clojure.java.io :as io]
            [omkamra.dev.deploy.site :as site]
            [shadow.build.closure :as closure]
            [shadow.cljs.devtools.api :as shadow])
  (:import [java.nio.file Files]))

;; ---------------------------------------------------------------------------
;; Filesystem helpers (shared with `omkamra.dev.deploy.core`)
;; ---------------------------------------------------------------------------

(defn delete-tree!
  "Recursively delete `file`, tolerating a missing path."
  [file]
  (let [^java.io.File file (io/file file)]
    (when (.exists file)
      (when (.isDirectory file)
        (doseq [child (reverse (file-seq file))]
          (when-not (= child file)
            (io/delete-file child true))))
      (io/delete-file file true))))

(defn- copy-tree!
  [^java.io.File source ^java.io.File target]
  (if (.isDirectory source)
    (do (.mkdirs target)
        (doseq [child (.listFiles source)]
          (copy-tree! child (io/file target (.getName child)))))
    (do (io/make-parents target)
        (io/copy source target))))

(defn move-dir!
  "Move directory `source` to `target`, falling back to copy-then-delete.

  `target` must not already exist."
  [source target]
  (let [^java.io.File source (io/file source)
        ^java.io.File target (io/file target)]
    (when (.exists target)
      (throw (ex-info "cannot move directory onto an existing path"
                      {:type ::move-conflict
                       :source (.getPath source)
                       :target (.getPath target)})))
    (io/make-parents target)
    (try
      (Files/move (.toPath source) (.toPath target)
                  (make-array java.nio.file.CopyOption 0))
      (catch Exception _
        (copy-tree! source target)
        (delete-tree! source)))))

(defn replace-directory!
  "Replace `target-dir` with `staging-dir` using backup-move-then-delete.

  If the move of the staged content fails, the backup is restored before the
  failure is rethrown, so a half-replaced app directory is never left behind."
  [staging-dir target-dir]
  (let [^java.io.File target-dir (io/file target-dir)
        ^java.io.File staging-dir (io/file staging-dir)
        parent (.getParentFile target-dir)
        backup (io/file parent (str "." (.getName target-dir) ".bak-" (java.util.UUID/randomUUID)))
        existed? (.exists target-dir)]
    (io/make-parents target-dir)
    (when existed?
      (when-not (.renameTo target-dir backup)
        (throw (ex-info "could not move the existing app directory aside"
                        {:type ::replace-failed
                         :target (.getPath target-dir)}))))
    (try
      (move-dir! staging-dir target-dir)
      (when (.exists backup)
        (delete-tree! backup))
      (catch Throwable error
        (when (.exists backup)
          (delete-tree! target-dir)
          (.renameTo backup target-dir))
        (throw error)))))

(defn- write-file!
  [file content]
  (io/make-parents file)
  (spit file content))

(defn- relative-path
  [^java.io.File root ^java.io.File file]
  (-> (.toPath root) (.relativize (.toPath file)) str))

(defn- directory-files
  "Every regular file under `dir` as `{:file <File> :relative <string>}`."
  [dir]
  (let [^java.io.File root (io/file dir)]
    (->> (file-seq root)
         (filter #(.isFile ^java.io.File %))
         (remove #(= root %))
         (map (fn [^java.io.File f]
                {:file f :relative (relative-path root f)}))
         (sort-by :relative)
         vec)))

;; ---------------------------------------------------------------------------
;; Build
;; ---------------------------------------------------------------------------

(defonce ^:private release-lock
  ;; Shadow's runtime and build registry are process-global; a release and a
  ;; watch worker must never interleave runtime initialization or teardown.
  (Object.))

(defn- merge-defines
  [build-config app]
  (update build-config :closure-defines
          (fn [existing]
            (merge (or existing {}) (:closure-defines app)))))

(defn- emitted-modules
  "Shadow's emitted module output names in dependency order.

  Reads the *optimized* module output names, because `:module-hash-names`
  rewrites them there (`main.js` -> `main.<hash>.js`) while
  `:shadow.build.modules/modules` keeps the pre-hash name. This is what makes
  the generated HTML point at the file Shadow actually wrote."
  [state]
  (let [order (get state :shadow.build.modules/module-order)
        optimized (get state :shadow.build.closure/modules)
        optimized-by-id (into {} (map (juxt :module-id :output-name)) optimized)
        configured (get state :shadow.build.modules/modules)]
    (->> order
         (keep (fn [module-id]
                 (or (get optimized-by-id module-id)
                     (:output-name (get configured module-id)))))
         vec)))

(defn- release-overrides
  "Release-build config overrides taken from the app manifest."
  [app]
  (cond-> {}
    (contains? app :module-hash-names)
    (assoc :module-hash-names (:module-hash-names app))))

(defn- collect-warnings
  "Compiler and analyzer warnings from a finished build state."
  [state]
  (let [compiler (get state :shadow.build.closure/compiler)
        result (get state :shadow.build.closure/result)
        closure-warnings
        (try
          (if (and compiler result)
            (into [] (closure/js-error-xf state compiler) (.warnings result))
            [])
          (catch Throwable _
            []))
        analyzer-warnings
        (mapcat :warnings (get-in state [:shadow.build/build-info :sources]))]
    (->> (concat analyzer-warnings closure-warnings)
         (map (fn [warning]
                (-> (select-keys warning [:resource-name :file :line :column :msg])
                    (update :msg #(or % "")))))
         (distinct)
         vec)))

(defn- cleanup-shadow-manifest!
  "Remove Shadow's generated `manifest.edn` so internal build state is never published."
  [staging-dir]
  (delete-tree! (io/file staging-dir "manifest.edn")))

(defn- check-assets!
  [app staging-dir]
  (let [emitted (into #{} (map :relative) (directory-files staging-dir))]
    (doseq [{:keys [from from-relative to]} (:assets app)]
      (when-not (.isFile ^java.io.File from)
        (throw (ex-info (str "declared asset source is missing or not a regular file: "
                             from-relative " (run `npm install`?)")
                        {:type ::missing-asset
                         :app-id (:id app)
                         :from from-relative
                         :to to})))
      (when (contains? emitted to)
        (throw (ex-info (str "declared asset destination collides with emitted build output: " to)
                        {:type ::asset-collision
                         :app-id (:id app)
                         :to to}))))
    app))

(defn- copy-assets!
  [app staging-dir]
  (doseq [{:keys [from to]} (:assets app)]
    (let [destination (io/file staging-dir to)]
      (io/make-parents destination)
      (io/copy from destination)))
  app)

(defn build-app!
  "Compile `app` in Shadow release mode and assemble a complete static bundle.

  Returns a build report map with `:target`, `:app-id`, `:build-id`,
  `:staging-dir`, `:scripts`, `:files`, `:bytes`, and `:warnings`. The staging
  directory is retained for inspection; the caller owns its cleanup (or moves it
  into the checkout). Does not touch the Git checkout."
  [target app]
  (let [build-id (:build-id app)
        target-name (:target-name target)
        staging-dir (io/file (:root target) ".dev" "deploy-staging"
                             target-name
                             (str (name (:id app)) "-" (java.util.UUID/randomUUID)))
        build-config (shadow/get-build-config build-id)
        release-config (-> build-config
                           (assoc :output-dir (.getPath staging-dir)
                                  :asset-path "."
                                  :devtools {:enabled false})
                           (merge (release-overrides app))
                           (merge-defines app))
        state (try
                (locking release-lock
                  (shadow/with-runtime
                    (shadow/release* release-config {})))
                (catch Throwable error
                  (delete-tree! staging-dir)
                  (throw (ex-info (str "release build failed for " build-id ": "
                                       (or (ex-message error) (str error)))
                                  {:type ::build-error
                                   :target (:target target)
                                   :app-id (:id app)
                                   :build-id build-id}
                                  error))))
        scripts (emitted-modules state)
        warnings (collect-warnings state)
        _ (cleanup-shadow-manifest! staging-dir)
        _ (check-assets! app staging-dir)
        _ (copy-assets! app staging-dir)
        _ (write-file! (io/file staging-dir "index.html")
                       (site/app-html app scripts))
        files (directory-files staging-dir)]
    {:target (:target target)
     :app-id (:id app)
     :build-id build-id
     :staging-dir (.getPath staging-dir)
     :scripts scripts
     :files (mapv :relative files)
     :bytes (reduce + 0 (map #(.length ^java.io.File (:file %)) files))
     :warnings warnings}))

(defn build-report->summary
  "Strip a build report down to EDN-safe, path-free summary data."
  [report]
  (select-keys report [:target :app-id :build-id :scripts :files :bytes :warnings]))
