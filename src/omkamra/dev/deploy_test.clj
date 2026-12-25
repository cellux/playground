(ns omkamra.dev.deploy-test
  "Tests for the `omkamra.dev.deploy` build/deploy tooling.

  Configuration and HTML generation are tested in isolation. Repository
  behaviour is tested against temporary local bare Git remotes with repo-local
  `user.name`/`user.email`, so the suite is hermetic and never touches the
  network or the playground checkout. Release compilation is exercised once
  against the real `:omkamra.piano-trainer` build; the orchestration tests
  replace `omkamra.dev.deploy.build/build-app!` so they stay fast and can inject
  failures."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [omkamra.dev.deploy.build :as build]
            [omkamra.dev.deploy.config :as config]
            [omkamra.dev.deploy.core :as core]
            [omkamra.dev.deploy.git :as git]
            [omkamra.dev.deploy.preview :as preview]
            [omkamra.dev.deploy.site :as site]))

;; Reaching into a private unit for a test is the same pattern
;; `omkamra.dev.frontend-test` uses for `shadow` internals.
(def ^:private emitted-modules #'build/emitted-modules)

;; ---------------------------------------------------------------------------
;; Helpers
;; ---------------------------------------------------------------------------

(def ^:private browser-builds
  {:omkamra.piano-trainer {:build-id :omkamra.piano-trainer}
   :other-app {:build-id :other-app}})

(def ^:private configured-builds
  #{:omkamra.piano-trainer :other-app})

(defn- temp-dir []
  (doto (java.io.File/createTempFile "deploy-test" "dir")
    (.delete)
    (.mkdirs)))

(defn- run-git* [dir & args]
  (apply shell/sh
         (concat ["git" "--no-pager"]
                 args
                 [:dir (str dir)
                  :env {"GIT_TERMINAL_PROMPT" "0"}])))

(defn- run-git! [dir & args]
  (let [{:keys [exit out err]} (apply run-git* dir args)]
    (when-not (zero? exit)
      (throw (ex-info (str "git " (str/join " " args) " failed: " err)
                      {:exit exit :err err})))
    out))

(defn- base-manifest [remote-url apps]
  {:site {:title "Test Site" :description "A test site."}
   :repo {:path ".dev/repositories/site"
          :remote "origin"
          :url remote-url
          :branch "main"}
   :apps apps})

(defn- default-apps []
  [{:id :piano-trainer
    :build-id :omkamra.piano-trainer
    :path "piano-trainer"
    :title "Piano Trainer"
    :description "Train."}])

(defn- write-manifest! [root manifest]
  (let [file (io/file root "deploy" "site" "manifest.edn")]
    (io/make-parents file)
    (spit file (pr-str manifest))
    file))

(defn- load-temp
  ([root] (load-temp root :site))
  ([root target]
   (config/load-target root target {:browser-builds browser-builds
                                    :configured-builds configured-builds})))

(defn- expect-invalid
  "Assert that `manifest` fails validation with structured `::invalid-config`."
  [manifest]
  (let [root (temp-dir)]
    (try
      (write-manifest! root manifest)
      (let [thrown (try
                     (load-temp root)
                     nil
                     (catch clojure.lang.ExceptionInfo error error))]
        (is (some? thrown) "expected an invalid-config exception")
        (when thrown
          (is (= :omkamra.dev.deploy.config/invalid-config
                 (:type (ex-data thrown))))))
      (finally
        (build/delete-tree! root)))))

(defn- setup-site!
  "Create a temp root with a seeded bare remote and a matching manifest.

  Returns `{:root :bare :seed :target}`."
  ([] (setup-site! {}))
  ([{:keys [apps parent-git?]}]
   (let [root (temp-dir)
         bare (io/file root "remote.git")
         seed (io/file root "seed")]
     (try
       (.mkdirs bare)
       (run-git! bare "init" "--bare" "--initial-branch=main")
       (.mkdirs seed)
       (run-git! seed "init" "--initial-branch=main")
       (run-git! seed "config" "user.name" "Deploy Test")
       (run-git! seed "config" "user.email" "deploy@example.test")
       (spit (io/file seed "README.md") "# seed")
       (run-git! seed "add" "-A" "--" ".")
       (run-git! seed "commit" "-m" "seed")
       (run-git! seed "remote" "add" "origin" (.getPath bare))
       (run-git! seed "push" "origin" "main")
       (when parent-git?
         (run-git! root "init" "--initial-branch=main"))
       (write-manifest! root (base-manifest (.getPath bare) (or apps (default-apps))))
       {:root root :bare bare :seed seed :target (load-temp root)}
       (catch Throwable error
         (build/delete-tree! root)
         (throw error))))))

(defmacro with-site
  [[binding opts] & body]
  `(let [~binding (setup-site! ~opts)]
     (try
       ~@body
       (finally
         (build/delete-tree! (:root ~binding))))))

(defn- fake-build!
  "A `build/build-app!` stand-in that writes `files` into a temp staging dir."
  [files]
  (fn [target app]
    (let [staging (io/file (:root target) ".dev" "deploy-staging"
                           (:target-name target)
                           (str (name (:id app)) "-" (java.util.UUID/randomUUID)))]
      (doseq [[path content] files]
        (let [file (io/file staging path)]
          (io/make-parents file)
          (spit file content)))
      {:target (:target target)
       :app-id (:id app)
       :build-id (:build-id app)
       :staging-dir (.getPath staging)
       :scripts ["main.js"]
       :files (mapv first files)
       :bytes (reduce + 0 (map (comp count second) files))
       :warnings []})))

(defn- repo-dir [env]
  (io/file (:root env) ".dev" "repositories" "site"))

(defn- sync!
  "Clone or fast-forward the target, then set a repo-local commit identity."
  [env]
  (let [status (core/sync-repo! (:target env))]
    (run-git! (repo-dir env) "config" "user.name" "Deploy Test")
    (run-git! (repo-dir env) "config" "user.email" "deploy@example.test")
    status))

;; ---------------------------------------------------------------------------
;; Configuration validation
;; ---------------------------------------------------------------------------

(deftest valid-real-manifest-loads
  (let [target (config/load-target :zengoerc.github.io)]
    (is (= :zengoerc.github.io (:target target)))
    (is (= "zengoerc.github.io" (get-in target [:site :title])))
    (is (true? (get-in target [:site :nojekyll?])))
    (is (= "main" (get-in target [:repo :branch])))
    (is (= 1 (count (:apps target))))
    (let [app (first (:apps target))]
      (is (= :piano-trainer (:id app)))
      (is (= "piano-trainer" (:path app)))
      (is (str/includes? (:description app) "FluidSynth"))
      (is (= 2 (count (:assets app))))
      (is (= {:lang "en"} (:html app))))))

(deftest required-and-collection-validation
  (testing "missing and empty collections"
    (expect-invalid (dissoc (base-manifest "x" (default-apps)) :site))
    (expect-invalid (dissoc (base-manifest "x" (default-apps)) :repo))
    (expect-invalid (dissoc (base-manifest "x" (default-apps)) :apps))
    (expect-invalid (base-manifest "x" [])))
  (testing "duplicate ids and paths"
    (expect-invalid
     (base-manifest "x"
                    [{:id :a :build-id :omkamra.piano-trainer :path "a" :title "A"}
                     {:id :a :build-id :omkamra.piano-trainer :path "b" :title "B"}]))
    (expect-invalid
     (base-manifest "x"
                    [{:id :a :build-id :omkamra.piano-trainer :path "a" :title "A"}
                     {:id :b :build-id :omkamra.piano-trainer :path "a" :title "B"}])))
  (testing "nested app paths"
    (expect-invalid
     (base-manifest "x"
                    [{:id :a :build-id :omkamra.piano-trainer :path "tools" :title "A"}
                     {:id :b :build-id :omkamra.piano-trainer :path "tools/sub" :title "B"}]))))

(deftest reserved-and-invalid-app-paths
  (doseq [path [".git" ".nojekyll" "index.html" ".hidden/app" "../escape" "a/../b" "/abs"]]
    (testing (str "rejects app path " path)
      (expect-invalid
       (base-manifest "x"
                      [{:id :a :build-id :omkamra.piano-trainer :path path :title "A"}])))))

(deftest invalid-target-ids
  (doseq [target ["../x" "a/b" ".." "/abs"]]
    (let [root (temp-dir)]
      (try
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"target"
                              (load-temp root target)))
        (finally
          (build/delete-tree! root))))))

(deftest build-id-validation
  (testing "unknown build id"
    (expect-invalid
     (base-manifest "x" [{:id :a :build-id :nope :path "a" :title "A"}])))
  (testing "registered but not a compatible browser build"
    (expect-invalid
     (base-manifest "x" [{:id :a :build-id :not-browser :path "a" :title "A"}]))
    ;; inject it as configured but incompatible
    (let [root (temp-dir)]
      (try
        (write-manifest! root (base-manifest "x" [{:id :a :build-id :not-browser :path "a" :title "A"}]))
        (is (thrown? clojure.lang.ExceptionInfo
                     (config/load-target root :site
                                         {:browser-builds {}
                                          :configured-builds #{:not-browser}})))
        (finally
          (build/delete-tree! root))))))

(deftest closure-defines-validation
  (doseq [value [nil :keyword 'some-symbol [1 2] {:a 1}]]
    (testing (str "rejects closure-defines value " (pr-str value))
      (expect-invalid
       (base-manifest "x" [{:id :a :build-id :omkamra.piano-trainer :path "a" :title "A"
                            :closure-defines {'foo/bar value}}]))))
  (testing "accepts scalar values and string keys"
    (let [root (temp-dir)]
      (try
        (write-manifest! root
                         (base-manifest "x" [{:id :a :build-id :omkamra.piano-trainer :path "a" :title "A"
                                              :closure-defines {'foo/bar "s"
                                                                "baz/qux" true
                                                                'n/num 42}}]))
        (is (map? (load-temp root)))
        (finally
          (build/delete-tree! root))))))

(deftest module-hash-names-validation
  (testing "valid values are a boolean or an integer 0..32"
    (doseq [value [true false 0 8 32]]
      (let [root (temp-dir)]
        (try
          (write-manifest! root
                           (base-manifest "x" [(assoc (first (default-apps))
                                                      :module-hash-names value)]))
          (is (= value (:module-hash-names (first (:apps (load-temp root))))))
          (finally
            (build/delete-tree! root))))))
  (testing "invalid values are rejected"
    (doseq [value ["yes" 33 -1 1.5 nil]]
      (expect-invalid
       (base-manifest "x" [(assoc (first (default-apps)) :module-hash-names value)])))))

(deftest path-escape-validation
  (testing "repo path outside .dev/repositories"
    (let [manifest (assoc-in (base-manifest "x" (default-apps)) [:repo :path] "../elsewhere")]
      (expect-invalid manifest))
    (expect-invalid (assoc-in (base-manifest "x" (default-apps)) [:repo :path] "/abs")))
  (testing "asset :from escape and :to reserved"
    (expect-invalid
     (base-manifest "x" [{:id :a :build-id :omkamra.piano-trainer :path "a" :title "A"
                          :assets [{:from "../x.js" :to "assets/x.js"}]}]))
    (expect-invalid
     (base-manifest "x" [{:id :a :build-id :omkamra.piano-trainer :path "a" :title "A"
                          :assets [{:from "node_modules/x.js" :to "index.html"}]}]))
    (expect-invalid
     (base-manifest "x" [{:id :a :build-id :omkamra.piano-trainer :path "a" :title "A"
                          :assets [{:from "node_modules/x.js" :to "../x.js"}]}])))
  (testing "duplicate asset destinations"
    (expect-invalid
     (base-manifest "x" [{:id :a :build-id :omkamra.piano-trainer :path "a" :title "A"
                          :assets [{:from "node_modules/x.js" :to "assets/x.js"}
                                   {:from "node_modules/y.js" :to "assets/x.js"}]}]))))

(deftest site-and-html-validation
  (expect-invalid (assoc-in (base-manifest "x" (default-apps)) [:site :title] " "))
  (expect-invalid (assoc-in (base-manifest "x" (default-apps)) [:site :nojekyll?] "yes"))
  (expect-invalid (assoc-in (base-manifest "x" [{:id :a :build-id :omkamra.piano-trainer
                                                 :path "a" :title "A" :html {:lang ""}}])
                            [:apps 0 :html :lang] "")))

;; ---------------------------------------------------------------------------
;; HTML generation
;; ---------------------------------------------------------------------------

(deftest app-html-is-relative-and-ordered
  (let [html (site/app-html {:title "My App" :html {:lang "fr"}} ["vendor.js" "main.js"])]
    (is (str/starts-with? html "<!doctype html>"))
    (is (str/includes? html "<html lang=\"fr\">"))
    (is (str/includes? html "<title>My App</title>"))
    (is (< (.indexOf html "./vendor.js") (.indexOf html "./main.js")))
    (is (not (str/includes? html "/omkamra/")))))

(deftest landing-page-lists-only-present-apps
  (let [target (config/load-target :zengoerc.github.io)
        html (site/landing-html target [{:path "piano-trainer"
                                         :title "Piano Trainer"
                                         :description "Train."}])]
    (is (str/includes? html "./piano-trainer/"))
    (is (str/includes? html "Piano Trainer"))
    (is (not (str/includes? html "/omkamra/")))))

;; ---------------------------------------------------------------------------
;; Staging orchestration (with a stubbed build)
;; ---------------------------------------------------------------------------

(deftest stage-app-replaces-cleanly-and-removes-stale-files
  (with-site [env {}]
    (sync! env)
    ;; Commit a previous release containing a file the new release removes.
    (let [app-dir (io/file (repo-dir env) "piano-trainer")]
      (io/make-parents (io/file app-dir "index.html"))
      (spit (io/file app-dir "index.html") "OLD")
      (spit (io/file app-dir "stale") "old")
      (run-git! (repo-dir env) "add" "-A" "--" "piano-trainer")
      (run-git! (repo-dir env) "commit" "-m" "previous release")
      (run-git! (repo-dir env) "push" "origin" "main"))
    (with-redefs [build/build-app! (fake-build! {"index.html" "new" "main.js" "js"})]
      (let [report (core/stage-app! (:target env) :piano-trainer)]
        (is (= :staged (:status report)))
        (is (= [] (:unpublished-apps report)))
        (is (= "new" (slurp (io/file (repo-dir env) "piano-trainer" "index.html"))))
        (is (not (.exists (io/file (repo-dir env) "piano-trainer" "stale"))))
        (is (.exists (io/file (repo-dir env) "index.html")))
        (is (.exists (io/file (repo-dir env) ".nojekyll")))
        (is (str/includes? (slurp (io/file (repo-dir env) "index.html")) "./piano-trainer/"))))))

(deftest failing-build-leaves-app-directory-untouched
  (with-site [env {}]
    (sync! env)
    (let [app-dir (io/file (repo-dir env) "piano-trainer")]
      (io/make-parents (io/file app-dir "index.html"))
      (spit (io/file app-dir "index.html") "OLD"))
    (with-redefs [build/build-app! (fn [_ _] (throw (ex-info "boom" {:type ::boom})))]
      (is (thrown? clojure.lang.ExceptionInfo
                   (core/stage-app! (:target env) :piano-trainer))))
    (is (= "OLD" (slurp (io/file (repo-dir env) "piano-trainer" "index.html"))))))

(deftest stage-all-builds-everything-before-mutating
  (let [apps (conj (default-apps)
                   {:id :other-app :build-id :other-app :path "other-app" :title "Other"})]
    (with-site [env {:apps apps}]
      (sync! env)
      (let [app-dir (io/file (repo-dir env) "piano-trainer")]
        (io/make-parents (io/file app-dir "index.html"))
        (spit (io/file app-dir "index.html") "OLD"))
      (with-redefs [build/build-app!
                    (fn [target app]
                      (if (= :other-app (:id app))
                        (throw (ex-info "second app failed" {:type ::boom}))
                        ((fake-build! {"index.html" "new"}) target app)))]
        (is (thrown? clojure.lang.ExceptionInfo
                     (core/stage-all! (:target env)))))
      (testing "first app was never replaced because the second build failed"
        (is (= "OLD" (slurp (io/file (repo-dir env) "piano-trainer" "index.html"))))))))

(deftest stage-reports-unpublished-apps
  (let [apps (conj (default-apps)
                   {:id :other-app :build-id :other-app :path "other-app" :title "Other"})]
    (with-site [env {:apps apps}]
      (sync! env)
      (with-redefs [build/build-app! (fake-build! {"index.html" "new" "main.js" "js"})]
        (let [report (core/stage-app! (:target env) :piano-trainer)]
          (is (= [:other-app] (:unpublished-apps report)))
          (is (not (str/includes? (slurp (io/file (repo-dir env) "index.html")) "other-app"))))))))

(deftest dry-run-leaves-checkout-untouched
  (testing "checkout missing"
    (with-site [env {}]
      (with-redefs [build/build-app! (fake-build! {"index.html" "new" "main.js" "js"})]
        (let [report (core/deploy-app! (:target env) :piano-trainer {:dry-run? true})]
          (is (= :dry-run (:status report)))
          (is (false? (:repo-exists? report)))
          (is (str/includes? (:landing-page report) "./piano-trainer/"))
          (is (not (.exists (repo-dir env))))
          (is (.exists (io/file (:staging-dir report) "piano-trainer" "index.html")))))))
  (testing "checkout present"
    (with-site [env {}]
      (sync! env)
      (with-redefs [build/build-app! (fake-build! {"index.html" "new" "main.js" "js"})]
        (let [before (run-git! (repo-dir env) "status" "--porcelain=v1" "-uall")
              report (core/deploy-app! (:target env) :piano-trainer {:dry-run? true})]
          (is (true? (:repo-exists? report)))
          (is (= before (run-git! (repo-dir env) "status" "--porcelain=v1" "-uall"))))))))

;; ---------------------------------------------------------------------------
;; Pipeline defaults (remote operations are opt-in)
;; ---------------------------------------------------------------------------

(deftest deploy-app-defaults-to-local-staging
  (with-site [env {}]
    (sync! env)
    (with-redefs [build/build-app! (fake-build! {"index.html" "new" "main.js" "js"})]
      (let [report (core/deploy-app! (:target env) :piano-trainer)]
        (is (false? (:remote? report)))
        (is (= :staged (:status report)))
        (is (str/includes? (slurp (io/file (repo-dir env) "piano-trainer" "index.html"))
                           "new"))))
    (testing "the checkout is left dirty, ready for review and a host-side commit"
      (is (not (:clean? (core/repo-status (:target env))))))
    (testing "the remote is untouched"
      (is (= (str/trim (run-git! (repo-dir env) "rev-parse" "HEAD"))
             (str/trim (run-git! (:bare env) "rev-parse" "main")))))))

(deftest deploy-all-defaults-to-local-staging
  (with-site [env {}]
    (sync! env)
    (with-redefs [build/build-app! (fake-build! {"index.html" "new" "main.js" "js"})]
      (let [report (core/deploy-all! (:target env))]
        (is (false? (:remote? report)))
        (is (= :staged (:status report)))))
    (is (= (str/trim (run-git! (repo-dir env) "rev-parse" "HEAD"))
           (str/trim (run-git! (:bare env) "rev-parse" "main"))))))

(deftest deploy-app-pushes-only-when-opted-in
  (with-site [env {}]
    (sync! env)
    (with-redefs [build/build-app! (fake-build! {"index.html" "new" "main.js" "js"})]
      (let [report (core/deploy-app! (:target env) :piano-trainer {:remote? true})
            local-head (str/trim (run-git! (repo-dir env) "rev-parse" "HEAD"))
            bare-tip (str/trim (run-git! (:bare env) "rev-parse" "main"))]
        (is (true? (:remote? report)))
        (is (= :deployed (:status report)))
        (is (= local-head bare-tip))))))

;; ---------------------------------------------------------------------------
;; Git safety (temporary bare remotes)
;; ---------------------------------------------------------------------------

(deftest clone-when-missing
  (with-site [env {}]
    (is (not (.exists (repo-dir env))))
    (let [status (sync! env)]
      (is (true? (:exists? status)))
      (is (true? (:valid-repo? status)))
      (is (true? (:remote-url-match? status)))
      (is (true? (:branch-match? status)))
      (is (.exists (io/file (repo-dir env) ".git"))))))

(deftest parent-repo-bleed-through-is-rejected
  (with-site [env {:parent-git? true}]
    ;; The temp root is itself a Git repo; a checkout directory without its own
    ;; .git must be rejected rather than silently operating on the parent.
    (let [dir (repo-dir env)]
      (io/make-parents (io/file dir "index.html"))
      (spit (io/file dir "index.html") "not a repo"))
    (let [status (core/repo-status (:target env))]
      (is (true? (:exists? status)))
      (is (false? (:valid-repo? status)))
      (is (some #{:not-a-git-checkout} (:problems status))))
    (is (thrown? clojure.lang.ExceptionInfo
                 (git/ensure-checkout! (git/repo-opts (:target env)))))))

(deftest dirty-tree-is-rejected
  (with-site [env {}]
    (sync! env)
    (spit (io/file (repo-dir env) "dirty.txt") "dirty")
    (is (thrown? clojure.lang.ExceptionInfo
                 (sync! env)))
    (with-redefs [build/build-app! (fake-build! {"index.html" "new" "main.js" "js"})]
      (try
        (core/stage-app! (:target env) :piano-trainer)
        (is false "expected dirty-tree rejection")
        (catch clojure.lang.ExceptionInfo error
          (is (= :dirty-tree (:reason (ex-data error)))))))))

(deftest wrong-branch-and-detached-head-are-rejected
  (with-site [env {}]
    (sync! env)
    (run-git! (repo-dir env) "checkout" "--detach" "HEAD")
    (let [status (core/repo-status (:target env))]
      (is (false? (:branch-match? status)))
      (is (some #{:branch-mismatch} (:problems status))))
    (is (thrown? clojure.lang.ExceptionInfo
                 (git/ensure-checkout! (git/repo-opts (:target env)))))))

(deftest remote-url-mismatch-is-rejected
  (with-site [env {}]
    (sync! env)
    (run-git! (repo-dir env) "remote" "set-url" "origin" "git@example.invalid:wrong/repo.git")
    (let [status (core/repo-status (:target env))]
      (is (false? (:remote-url-match? status)))
      (is (some #{:remote-url-mismatch} (:problems status))))
    (is (thrown? clojure.lang.ExceptionInfo
                 (git/ensure-checkout! (git/repo-opts (:target env)))))))

(deftest fast-forward-pull-advances-cleanly
  (with-site [env {}]
    (sync! env)
    (let [root (:root env)
          remote-head (str/trim (run-git! root "ls-remote" (.getPath (:bare env)) "main"))]
      (spit (io/file (:seed env) "README.md") "# updated")
      (run-git! (:seed env) "add" "-A" "--" ".")
      (run-git! (:seed env) "commit" "-m" "update")
      (run-git! (:seed env) "push" "origin" "main")
      (let [new-remote-head (str/trim (run-git! root "ls-remote" (.getPath (:bare env)) "main"))
            _ (sync! env)]
        (is (not= remote-head new-remote-head) "remote had advanced")
        (is (= "# updated" (slurp (io/file (repo-dir env) "README.md"))))))))

(deftest local-commits-ahead-are-rejected
  (with-site [env {}]
    (sync! env)
    (run-git! (repo-dir env) "config" "user.name" "Deploy Test")
    (run-git! (repo-dir env) "config" "user.email" "deploy@example.test")
    (spit (io/file (repo-dir env) "local.txt") "local")
    (run-git! (repo-dir env) "add" "-A" "--" ".")
    (run-git! (repo-dir env) "commit" "-m" "local")
    (try
      (sync! env)
      (is false "expected ahead-of-remote rejection")
      (catch clojure.lang.ExceptionInfo error
        (is (= :ahead-of-remote (:reason (ex-data error))))))))

(deftest commit-and-push-uses-managed-paths
  (with-site [env {}]
    (sync! env)
    (with-redefs [build/build-app! (fake-build! {"index.html" "new" "main.js" "js"})]
      (core/stage-app! (:target env) :piano-trainer))
    ;; An unrelated untracked file appears after staging; it must stay unstaged.
    (spit (io/file (repo-dir env) "unrelated.txt") "keep me")
    (let [result (core/commit-and-push! (:target env)
                                        {:paths ["piano-trainer" "index.html" ".nojekyll"]})]
      (is (= :pushed (:status result)))
      (is (str/includes? (run-git! (repo-dir env) "show" "--name-only" "--format=" "HEAD")
                         "piano-trainer/index.html"))
      (is (not (str/includes? (run-git! (repo-dir env) "show" "--name-only" "--format=" "HEAD")
                              "unrelated.txt")))
      (is (str/includes? (run-git! (repo-dir env) "status" "--porcelain=v1" "-uall")
                         "unrelated.txt")))))

(deftest commit-and-push-default-paths-skip-unpublished
  (let [apps (conj (default-apps)
                   {:id :other-app :build-id :other-app :path "other-app" :title "Other"})]
    (with-site [env {:apps apps}]
      (sync! env)
      (with-redefs [build/build-app! (fake-build! {"index.html" "new" "main.js" "js"})]
        (core/stage-app! (:target env) :piano-trainer))
      ;; `other-app` is declared but has no directory: filtering must keep
      ;; `git add` from failing with "pathspec did not match".
      (let [result (core/commit-and-push! (:target env))]
        (is (= :pushed (:status result)))
        (is (not-any? #{"other-app"} (:paths result)))))
    (testing "explicit unmatched paths fail loudly"
      (with-site [env {}]
        (sync! env)
        (is (thrown? clojure.lang.ExceptionInfo
                     (core/commit-and-push! (:target env) {:paths ["does-not-exist"]})))))))

(deftest commit-and-push-identical-content-is-no-changes
  (with-site [env {}]
    (sync! env)
    (with-redefs [build/build-app! (fake-build! {"index.html" "same" "main.js" "js"})]
      (core/stage-app! (:target env) :piano-trainer))
    (is (= :pushed (:status (core/commit-and-push! (:target env)
                                                   {:paths ["piano-trainer" "index.html" ".nojekyll"]}))))
    (with-redefs [build/build-app! (fake-build! {"index.html" "same" "main.js" "js"})]
      (core/stage-app! (:target env) :piano-trainer))
    (is (= :no-changes (:status (core/commit-and-push! (:target env)
                                                       {:paths ["piano-trainer" "index.html" ".nojekyll"]}))))))

(deftest commit-and-push-rejects-advanced-remote
  (with-site [env {}]
    (sync! env)
    (with-redefs [build/build-app! (fake-build! {"index.html" "new" "main.js" "js"})]
      (core/stage-app! (:target env) :piano-trainer))
    ;; Advance the remote after staging.
    (spit (io/file (:seed env) "README.md") "# remote moved")
    (run-git! (:seed env) "add" "-A" "--" ".")
    (run-git! (:seed env) "commit" "-m" "remote moved")
    (run-git! (:seed env) "push" "origin" "main")
    (try
      (core/commit-and-push! (:target env) {:paths ["piano-trainer" "index.html" ".nojekyll"]})
      (is false "expected remote-advanced rejection")
      (catch clojure.lang.ExceptionInfo error
        (is (= :remote-advanced (:reason (ex-data error))))))))

(deftest diverged-history-is-rejected-without-a-merge
  (with-site [env {}]
    (sync! env)
    (spit (io/file (repo-dir env) "local.txt") "local")
    (run-git! (repo-dir env) "add" "-A" "--" ".")
    (run-git! (repo-dir env) "commit" "-m" "local")
    (spit (io/file (:seed env) "README.md") "# remote")
    (run-git! (:seed env) "add" "-A" "--" ".")
    (run-git! (:seed env) "commit" "-m" "remote")
    (run-git! (:seed env) "push" "origin" "main")
    (try
      (sync! env)
      (is false "expected a diverged-history rejection")
      (catch clojure.lang.ExceptionInfo error
        (is (= :ahead-of-remote (:reason (ex-data error))))))
    (is (not (.exists (io/file (repo-dir env) ".git" "MERGE_HEAD")))
        "a rejected sync must not create a merge commit")))

(deftest pushed-commit-updates-bare-remote-tip
  (with-site [env {}]
    (sync! env)
    (with-redefs [build/build-app! (fake-build! {"index.html" "new" "main.js" "js"})]
      (core/stage-app! (:target env) :piano-trainer))
    (let [result (core/commit-and-push! (:target env)
                                        {:paths ["piano-trainer" "index.html" ".nojekyll"]})
          bare-tip (str/trim (run-git! (:bare env) "rev-parse" "main"))
          local-head (str/trim (run-git! (repo-dir env) "rev-parse" "HEAD"))]
      (is (= :pushed (:status result)))
      (is (= local-head bare-tip))
      (is (= (:commit result) local-head)))))

;; ---------------------------------------------------------------------------
;; Build-time asset checks
;; ---------------------------------------------------------------------------

(defn- build-temp-app!
  "Load a temp manifest with one asset and return the build exception's data.

  When `create?`, the `:from` file is created inside the temp root first."
  [{:keys [from to create?]}]
  (let [root (temp-dir)]
    (try
      (when create?
        (let [source (io/file root from)]
          (io/make-parents source)
          (spit source "asset")))
      (write-manifest! root
                       (base-manifest
                        "x"
                        [{:id :piano-trainer
                          :build-id :omkamra.piano-trainer
                          :path "piano-trainer"
                          :title "Piano Trainer"
                          :assets [{:from from :to to}]}]))
      (let [target (load-temp root)
            thrown (try
                     (build/build-app! target (first (:apps target)))
                     nil
                     (catch clojure.lang.ExceptionInfo error error))]
        (is (some? thrown) "expected a build-time asset failure")
        (when thrown (ex-data thrown)))
      (finally
        (build/delete-tree! root)))))

(deftest missing-asset-source-fails-at-build-time
  (let [data (build-temp-app! {:from "assets-src/missing.js"
                               :to "assets/x.js"})]
    (is (= :omkamra.dev.deploy.build/missing-asset (:type data)))))

(deftest asset-destination-collision-fails-at-build-time
  (let [data (build-temp-app! {:from "assets-src/present.js"
                               :to "main.js"
                               :create? true})]
    (is (= :omkamra.dev.deploy.build/asset-collision (:type data)))))

;; ---------------------------------------------------------------------------
;; Browser preview through the on-demand HTTP handler
;; ---------------------------------------------------------------------------

(defn- preview-opts
  [root]
  {:root root
   :browser-builds browser-builds
   :configured-builds configured-builds})

(defn- body-string
  [response]
  (let [body (:body response)]
    (if (string? body) body (String. ^bytes body "UTF-8"))))

(deftest deploy-preview-is-served-through-the-dev-handler
  (with-site [env {}]
    (let [root (:root env)
          opts (preview-opts root)
          repo (repo-dir env)]
      (io/make-parents (io/file repo "index.html"))
      (spit (io/file repo "index.html") "<h1>site landing</h1>")
      (io/make-parents (io/file repo "piano-trainer" "index.html"))
      (spit (io/file repo "piano-trainer" "index.html") "<title>Piano Trainer</title>")
      (io/make-parents (io/file repo "piano-trainer" "assets" "worklet.js"))
      (spit (io/file repo "piano-trainer" "assets" "worklet.js") "console.log(1)")
      (testing "non-deploy URIs are left to the other handlers"
        (is (nil? (preview/response {:uri "/omkamra/piano-trainer"} opts))))
      (testing "target root serves its landing page"
        (let [response (preview/response {:uri "/deploy/site/"} opts)]
          (is (= 200 (:status response)))
          (is (str/includes? (body-string response) "site landing"))))
      (testing "app bundle and worklet content type"
        (is (= "text/html; charset=utf-8"
               (get-in (preview/response {:uri "/deploy/site/piano-trainer/"} opts)
                       [:headers "content-type"])))
        (let [response (preview/response {:uri "/deploy/site/piano-trainer/assets/worklet.js"} opts)]
          (is (= 200 (:status response)))
          (is (= "text/javascript; charset=utf-8" (get-in response [:headers "content-type"])))
          (is (str/includes? (body-string response) "console.log"))))
      (testing "/deploy lists known targets"
        (let [response (preview/response {:uri "/deploy"} opts)]
          (is (= 200 (:status response)))
          (is (str/includes? (body-string response) "site"))))
      (testing "a target without a trailing slash redirects"
        (let [response (preview/response {:uri "/deploy/site"} opts)]
          (is (= 302 (:status response)))
          (is (= "/deploy/site/" (get-in response [:headers "location"])))))
      (testing "Git internals and unknown targets are not served"
        (is (= 404 (:status (preview/response {:uri "/deploy/site/.git/config"} opts))))
        (is (= 404 (:status (preview/response {:uri "/deploy/nope/"} opts)))
            "an unknown target is a 404, not a parent-directory escape")))))

;; ---------------------------------------------------------------------------
;; Emitted output names
;; ---------------------------------------------------------------------------

(deftest emitted-modules-prefers-optimized-output-names
  (testing "hashed names from the optimized modules win, in module order"
    (is (= ["base.AAAA.js" "main.BBBB.js"]
           (emitted-modules {:shadow.build.modules/module-order [:base :main]
                             :shadow.build.modules/modules
                             {:base {:output-name "base.js"}
                              :main {:output-name "main.js"}}
                             :shadow.build.closure/modules
                             [{:module-id :base :output-name "base.AAAA.js"}
                              {:module-id :main :output-name "main.BBBB.js"}]}))))
  (testing "falls back to the configured names when there is no optimized state"
    (is (= ["main.js"]
           (emitted-modules {:shadow.build.modules/module-order [:main]
                             :shadow.build.modules/modules {:main {:output-name "main.js"}}})))))

;; ---------------------------------------------------------------------------
;; Real release build
;; ---------------------------------------------------------------------------

(deftest real-release-build-assembles-a-publishable-bundle
  (let [target (config/load-target :zengoerc.github.io)
        app (first (:apps target))
        report (build/build-app! target app)]
    (try
      (is (true? (:module-hash-names app)))
      (is (= 1 (count (:scripts report))))
      (let [script (first (:scripts report))
            staging (:staging-dir report)]
        (is (re-matches #"main\.[0-9A-F]+\.js" script)
            "the release module output is content-hashed")
        (is (contains? (set (:files report)) script))
        (is (str/includes? (slurp (io/file staging "index.html"))
                           (str "./" script)))
        (is (not-any? #{"main.js" "manifest.edn"} (:files report)))
        (is (some #{"assets/libfluidsynth-2.4.6.js"} (:files report)))
        (is (some #{"assets/js-synthesizer.worklet.js"} (:files report)))
        (let [main-js (slurp (io/file staging script))]
          (is (not (str/includes? main-js "/omkamra/piano-trainer/dev/assets")))
          (is (str/includes? main-js "./assets/libfluidsynth-2.4.6.js"))))
      (finally
        (build/delete-tree! (:staging-dir report))))))
