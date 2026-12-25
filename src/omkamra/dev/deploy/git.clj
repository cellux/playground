(ns omkamra.dev.deploy.git
  "Defensive local Git checkout management for deploy targets.

  Every Git subprocess runs with an explicit working directory, an argument
  vector (never a shell), `GIT_TERMINAL_PROMPT=0` so an auth failure fails fast
  instead of hanging the nREPL thread, and `GIT_CEILING_DIRECTORIES` set to the
  checkout's parent so Git can never walk up into the enclosing playground
  repository.

  Only managed paths are ever staged (`git add -A -- <paths...>`); unrelated
  local edits are never committed. Nothing is ever pushed with `--force`."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str])
  (:import [java.io File]))

;; ---------------------------------------------------------------------------
;; Descriptor and process helpers
;; ---------------------------------------------------------------------------

(defn repo-opts
  "Build the Git operation descriptor from a normalized deploy target."
  [target]
  (let [repo (:repo target)
        repositories (io/file (:repositories repo))
        directory (io/file (:directory repo))]
    {:target (:target target)
     :dir directory
     :repositories repositories
     :ceiling repositories
     :clone-ceiling (.getParentFile repositories)
     :remote (:remote repo)
     :url (:url repo)
     :branch (:branch repo)
     :relative (:relative repo)}))

(defn- fail
  [reason message data]
  (throw (ex-info message (assoc data :type ::git-error :reason reason))))

(defn- git-env
  [ceiling]
  (cond-> {"GIT_TERMINAL_PROMPT" "0"}
    ceiling (assoc "GIT_CEILING_DIRECTORIES" (.getCanonicalPath (io/file ceiling)))))

(defn run-git
  "Run `git --no-pager <args>` in `dir`; return `{:exit :out :err}`.

  `opts` may carry `:ceiling` and an extra `:env` map."
  [dir {:keys [ceiling env] :as _opts} args]
  (let [{:keys [exit out err]}
        (apply shell/sh
               (concat ["git" "--no-pager"]
                       args
                       [:dir (str dir)
                        :env (merge (git-env ceiling) env)]))]
    {:exit exit :out out :err err}))

(defn- git!
  [opts args]
  (let [{:keys [exit out err] :as result} (run-git (:dir opts) opts args)]
    (when-not (zero? exit)
      (fail :command-failed
            (str "git " (str/join " " args) " failed: " (str/trim (str err)))
            {:op (first args)
             :command (vec (cons "git" args))
             :exit exit
             :stdout (str/trim (str out))
             :stderr (str/trim (str err))}))
    result))

;; ---------------------------------------------------------------------------
;; Read-only inspection
;; ---------------------------------------------------------------------------

(defn- canonical [file]
  (.getCanonicalPath (io/file file)))

(defn- contained?
  [dir repositories]
  (let [dir (canonical dir)
        prefix (str (canonical repositories) File/separator)]
    (str/starts-with? dir prefix)))

(defn valid-repo?
  "True when `dir` has its own `.git` and resolves to itself as the top level."
  [opts]
  (let [dir (:dir opts)]
    (and (.exists (io/file dir ".git"))
         (let [{:keys [exit out]} (run-git dir opts ["rev-parse" "--show-toplevel"])]
           (and (zero? exit)
                (= (canonical (str/trim (str out))) (canonical dir)))))))

(defn- current-branch
  [opts]
  (let [{:keys [exit out]} (run-git (:dir opts) opts ["symbolic-ref" "--short" "-q" "HEAD"])]
    (when (zero? exit)
      (str/trim (str out)))))

(defn- remote-url
  [opts]
  (let [{:keys [exit out]} (run-git (:dir opts) opts ["remote" "get-url" (:remote opts)])]
    (when (zero? exit)
      (str/trim (str out)))))

(def ^:private in-progress-sentinels
  ["MERGE_HEAD" "REBASE_HEAD" "rebase-merge" "rebase-apply"
   "CHERRY_PICK_HEAD" "REVERT_HEAD" "BISECT_LOG"])

(defn- git-dir
  [opts]
  (let [{:keys [exit out]} (run-git (:dir opts) opts ["rev-parse" "--git-dir"])]
    (when (zero? exit)
      (.getCanonicalFile (io/file (:dir opts) (str/trim (str out)))))))

(defn- in-progress-op
  [opts]
  (when-let [directory (git-dir opts)]
    (some (fn [sentinel]
            (when (.exists (io/file directory sentinel)) sentinel))
          in-progress-sentinels)))

(defn- dirty-paths
  [opts]
  (let [{:keys [exit out]} (run-git (:dir opts) opts ["status" "--porcelain=v1" "-uall"])]
    (when (zero? exit)
      (->> (str/split-lines (str out))
           (remove str/blank?)
           vec))))

(defn- tracking-ref-exists?
  [opts]
  (let [{:keys [exit]} (run-git (:dir opts) opts
                                ["rev-parse" "--verify" "--quiet"
                                 (str (:remote opts) "/" (:branch opts))])]
    (zero? exit)))

(defn- ahead-behind
  "Count `HEAD..ref` as `{:ahead n :behind m}` (ahead commits are local-only)."
  [opts ref]
  (let [{:keys [exit out]} (run-git (:dir opts) opts
                                    ["rev-list" "--left-right" "--count"
                                     (str "HEAD..." ref)])]
    (when (zero? exit)
      (let [[ahead behind] (str/split (str/trim (str out)) #"\s+")]
        {:ahead (Long/parseLong ahead) :behind (Long/parseLong behind)}))))

(defn repo-status
  "Inspect a checkout read-only. Never throws for a missing or invalid repo."
  [opts]
  (let [dir (:dir opts)
        exists? (.exists dir)
        contained? (contained? dir (:repositories opts))
        valid? (and exists? (valid-repo? opts))
        remote (when valid? (remote-url opts))
        branch (when valid? (current-branch opts))
        dirty (when valid? (dirty-paths opts))
        in-progress (when valid? (in-progress-op opts))
        tracking? (when valid? (tracking-ref-exists? opts))
        alignment (when (and valid? tracking?)
                    (ahead-behind opts (str (:remote opts) "/" (:branch opts))))
        ahead (:ahead alignment)
        behind (:behind alignment)
        problems
        (cond-> []
          (not exists?) (conj :missing)
          (and exists? (not contained?)) (conj :outside-repositories)
          (and exists? (not valid?)) (conj :not-a-git-checkout)
          (and valid? (not= remote (:url opts))) (conj :remote-url-mismatch)
          (and valid? (not= branch (:branch opts))) (conj :branch-mismatch)
          (and valid? in-progress) (conj :in-progress-operation)
          (and valid? (seq dirty)) (conj :dirty-tree)
          (and valid? (pos? (or ahead 0))) (conj :ahead-of-remote))]
    {:target (:target opts)
     :path (:relative opts)
     :dir (.getPath dir)
     :exists? exists?
     :contained? contained?
     :valid-repo? valid?
     :remote-url remote
     :remote-url-match? (= remote (:url opts))
     :branch branch
     :branch-match? (= branch (:branch opts))
     :clean? (and valid? (empty? dirty))
     :dirty-paths (vec (or dirty []))
     :in-progress-op in-progress
     :tracking-ref? (boolean tracking?)
     :ahead (or ahead 0)
     :behind (or behind 0)
     :problems problems}))

;; ---------------------------------------------------------------------------
;; Invariants
;; ---------------------------------------------------------------------------

(defn- assert-contained!
  [opts]
  (when-not (contained? (:dir opts) (:repositories opts))
    (fail :outside-repositories
          "the checkout resolves outside .dev/repositories/"
          {:dir (.getPath (:dir opts))
           :repositories (.getPath (:repositories opts))})))

(defn ensure-checkout!
  "Fail unless `dir` is a contained, valid checkout matching remote and branch."
  [opts]
  (let [dir (:dir opts)]
    (when-not (.exists dir)
      (fail :missing "the deploy checkout does not exist" {:dir (.getPath dir)}))
    (assert-contained! opts)
    (when (and (.isDirectory dir) (empty? (.list dir)))
      (fail :empty-directory
            "the deploy checkout directory already exists but is empty; refusing to clobber it"
            {:dir (.getPath dir)}))
    (when-not (and (.exists (io/file dir ".git")) (valid-repo? opts))
      (fail :not-a-git-checkout
            "the deploy checkout has no .git of its own (parent-repo bleed-through)"
            {:dir (.getPath dir)}))
    (when-not (= (remote-url opts) (:url opts))
      (fail :remote-url-mismatch
            "the checkout remote URL does not match the manifest"
            {:dir (.getPath dir)
             :expected (:url opts)
             :actual (remote-url opts)}))
    (when-not (= (current-branch opts) (:branch opts))
      (fail :branch-mismatch
            "the checkout is not on the configured branch (or has a detached HEAD)"
            {:expected (:branch opts)
             :actual (current-branch opts)}))
    (when-let [op (in-progress-op opts)]
      (fail :in-progress-operation
            "the checkout has an in-progress Git operation"
            {:operation op}))
    opts))

(defn assert-clean!
  "Fail when the checkout has staged, unstaged, or untracked changes."
  [opts]
  (let [dirty (dirty-paths opts)]
    (when (seq dirty)
      (fail :dirty-tree
            "the checkout has uncommitted or untracked changes"
            {:dirty-paths (vec dirty)}))
    opts))

(defn assert-not-ahead!
  "Fail when local commits are ahead of the locally known tracking ref (no fetch)."
  [opts]
  (when (tracking-ref-exists? opts)
    (let [alignment (ahead-behind opts (str (:remote opts) "/" (:branch opts)))]
      (when (pos? (or (:ahead alignment) 0))
        (fail :ahead-of-remote
              "local commits are ahead of the remote; refusing to deploy over them"
              {:ahead (:ahead alignment)
               :behind (:behind alignment)
               :branch (:branch opts)}))))
  opts)

(defn stage-preconditions!
  "Read-only preconditions for staging a checkout (no fetch).

  `:clean?` (default true) requires a clean working tree; `:ahead?` (default
  true) refuses local commits ahead of the remote. A purely local pipeline,
  which owns the checkout, overwrites only managed paths, and commits only those
  paths, passes `:clean? false` and `:ahead? false`: a dirty tree from a prior
  stage is expected, and local deploy commits ahead of the remote are the
  intended product, not a hazard."
  ([opts] (stage-preconditions! opts {}))
  ([opts {:keys [clean? ahead?] :or {clean? true ahead? true}}]
   (ensure-checkout! opts)
   (when clean? (assert-clean! opts))
   (when ahead? (assert-not-ahead! opts))
   opts))

;; ---------------------------------------------------------------------------
;; Side effects
;; ---------------------------------------------------------------------------

(defn- ahead-behind-fetch-head
  [opts]
  (ahead-behind opts "FETCH_HEAD"))

(defn clone!
  "Clone the configured remote into the checkout, which must not exist yet."
  [opts]
  (let [dir (io/file (:dir opts))]
    (when (.exists dir)
      (fail :already-exists "cannot clone onto an existing path" {:dir (.getPath dir)}))
    (io/make-parents dir)
    (git! (assoc opts :ceiling (:clone-ceiling opts) :dir (.getParentFile dir))
          ["clone" "--branch" (:branch opts) "--single-branch"
           (:url opts) (.getPath dir)])
    opts))

(defn sync!
  "Clone a missing checkout, or fast-forward an existing clean one.

  Fails loudly when the checkout is invalid, dirty, mid-operation, or has local
  commits ahead of the remote."
  [opts]
  (if-not (.exists (:dir opts))
    (do (clone! opts)
        (repo-status opts))
    (do
      (ensure-checkout! opts)
      (assert-clean! opts)
      (git! opts ["fetch" (:remote opts) (:branch opts)])
      (let [{:keys [ahead behind]} (ahead-behind-fetch-head opts)]
        (when (pos? (or ahead 0))
          (fail :ahead-of-remote
                "local commits are ahead of the remote; refusing to fetch over them"
                {:ahead ahead :behind behind :branch (:branch opts)}))
        (when (pos? (or behind 0))
          (git! opts ["merge" "--ff-only" "FETCH_HEAD"])))
      (repo-status opts))))

(defn- assert-remote-unchanged!
  [opts]
  (git! opts ["fetch" (:remote opts) (:branch opts)])
  (let [{:keys [exit]} (run-git (:dir opts) opts
                                ["merge-base" "--is-ancestor" "FETCH_HEAD" "HEAD"])]
    (when-not (zero? exit)
      (fail :remote-advanced
            "the remote branch has advanced; fetch and reconcile before pushing"
            {:branch (:branch opts)}))))

(defn default-managed-paths
  "Manifest-derived paths a deploy is allowed to stage."
  [target]
  (let [base (conj (mapv :path (:apps target)) "index.html")]
    (cond-> base
      (get-in target [:site :nojekyll?]) (conj ".nojekyll"))))

(defn- path-present?
  "True when `path` exists in the working tree or the Git index."
  [opts path]
  (or (.exists (io/file (:dir opts) path))
      (let [{:keys [exit out]} (run-git (:dir opts) opts ["ls-files" "--" path])]
        (and (zero? exit) (not (str/blank? (str out)))))))

(defn- filter-existing-paths
  [opts paths]
  (vec (distinct (filter #(path-present? opts %) paths))))

(defn- safe-managed-path?
  [path]
  (and (string? path)
       (not (str/blank? path))
       (not (str/starts-with? path "/"))
       (not (str/includes? path "\\"))
       (not-any? #{".."} (str/split path #"/"))))

(defn- validate-managed-paths
  [paths]
  (when-not (sequential? paths)
    (fail :invalid-paths "opts :paths must be a sequence" {:paths paths}))
  (doseq [path paths]
    (when-not (safe-managed-path? path)
      (fail :invalid-path
            "an explicit managed path escapes the checkout"
            {:path path})))
  (vec paths))

(defn- resolve-managed-paths
  "Explicit `:paths`, or the manifest defaults filtered to paths that exist.

  When `:paths` is omitted, defaults are filtered to paths present in the
  working tree or index, so unpublished manifest entries never make `git add`
  fail with `pathspec did not match`."
  [opts options]
  (if (contains? options :paths)
    (validate-managed-paths (:paths options))
    (filter-existing-paths opts (default-managed-paths (:target opts)))))

(defn- stage-and-commit!
  "Stage managed paths and create a commit when anything changed.

  Never touches the network. Returns a map with `:status :no-changes` or
  `:status :committed`."
  [opts options]
  (let [paths (resolve-managed-paths opts options)
        base {:target (:target opts)
              :branch (:branch opts)
              :paths paths}]
    (if (empty? paths)
      (assoc base :status :no-changes)
      (do
        (git! opts (concat ["add" "-A" "--"] paths))
        (if (zero? (:exit (run-git (:dir opts) opts ["diff" "--cached" "--quiet"])))
          (assoc base :status :no-changes)
          (let [message (or (:message options) "Deploy all apps")]
            (git! opts ["commit" "-m" message])
            (assoc base
                   :status :committed
                   :message message
                   :commit (str/trim (str (:out (git! opts ["rev-parse" "HEAD"])))))))))))

(defn commit!
  "Stage managed paths and commit locally. Never fetches or pushes.

  For a sandbox or any environment without Git credentials, this prepares the
  release commit for a credentialed environment to push."
  [opts options]
  (ensure-checkout! opts)
  (stage-and-commit! opts options))

(defn commit-and-push!
  "Stage managed paths, commit if anything changed, and push (never forced).

  `options` keys: `:message` (commit message) and `:paths` (explicit managed
  paths)."
  [opts options]
  (ensure-checkout! opts)
  (assert-remote-unchanged! opts)
  (let [result (stage-and-commit! opts options)]
    (if (= :no-changes (:status result))
      result
      (do
        (git! opts ["push" (:remote opts) (:branch opts)])
        (assoc result :status :pushed :remote (:remote opts))))))
