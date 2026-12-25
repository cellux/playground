(ns omkamra.dev.deploy.config
  "Load and validate `deploy/<target>/manifest.edn` deploy descriptors.

  Deploy metadata deliberately lives outside `shadow-cljs.edn`, under
  `deploy/<target>/`, so editing titles, descriptions, paths, assets, or Git
  settings never changes the Shadow build registry and never requires a JVM
  restart (see `RULES.md` R6).

  All paths are validated lexically against the playground repository root and
  the `.dev/repositories/` containment boundary. Existence and regular-file
  checks for `:assets :from` are deferred to `omkamra.dev.deploy.build` so that
  loading a manifest, computing `repo-status`, and unit-testing the manifest do
  not require `npm install` to have run."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [omkamra.dev.frontend.shadow :as shadow]))

;; ---------------------------------------------------------------------------
;; Errors and small validators
;; ---------------------------------------------------------------------------

(defn default-root
  "The playground repository root, resolved from the current working directory."
  []
  (.getCanonicalFile (io/file (System/getProperty "user.dir"))))

(defn- fail
  [message data]
  (throw (ex-info message (assoc data :type ::invalid-config))))

(defn- non-blank-string?
  [x]
  (and (string? x) (not (str/blank? x))))

(defn- require-non-blank-string
  [message data value]
  (when-not (non-blank-string? value)
    (fail message data))
  value)

(defn- blank-segment?
  [segment]
  (str/blank? segment))

(defn- lexical-normalize
  "Resolve `.` and `..` in a repository-relative path.

  Returns a vector of segments, or `::escape` when a `..` would climb above the
  root. Empty segments are collapsed, so `a//b` becomes `[\"a\" \"b\"]`."
  [path]
  (loop [segments (str/split path #"/" -1)
         out []]
    (if (empty? segments)
      out
      (let [segment (first segments)]
        (cond
          (= segment "") (recur (rest segments) out)
          (= segment ".") (recur (rest segments) out)
          (= segment "..") (if (seq out)
                             (recur (rest segments) (pop out))
                             ::escape)
          :else (recur (rest segments) (conj out segment)))))))

(def ^:private safe-segment
  #"[A-Za-z0-9._-]+")

(def ^:private reserved-root-names
  #{".git" ".nojekyll" "index.html"})

(defn- normalize-app-path
  "Validate and normalize an app `:path`, a repository-relative directory."
  [path]
  (when-not (string? path)
    (fail "app :path must be a string" {:field :path :value path}))
  (when (str/includes? path "\\")
    (fail "app :path must not contain backslashes" {:field :path :value path}))
  (when (str/starts-with? path "/")
    (fail "app :path must be relative" {:field :path :value path}))
  (let [segments (str/split path #"/" -1)]
    (when (empty? segments)
      (fail "app :path must not be empty" {:field :path :value path}))
    (doseq [segment segments]
      (when (blank-segment? segment)
        (fail "app :path must not contain empty segments" {:field :path :value path}))
      (when-not (re-matches safe-segment segment)
        (fail (str "app :path segment is not a safe path segment: " (pr-str segment))
              {:field :path :value path :segment segment}))
      (when (str/starts-with? segment ".")
        (fail "app :path must not contain dot-prefixed segments"
              {:field :path :value path :segment segment})))
    (let [normalized (str/join "/" segments)]
      (when (contains? reserved-root-names normalized)
        (fail (str "app :path is a reserved root name: " (pr-str normalized))
              {:field :path :value normalized}))
      normalized)))

(defn- normalize-asset-to
  "Validate and normalize an asset `:to`, relative to the app output directory."
  [to]
  (when-not (string? to)
    (fail "asset :to must be a string" {:field :to :value to}))
  (when (str/includes? to "\\")
    (fail "asset :to must not contain backslashes" {:field :to :value to}))
  (when (str/starts-with? to "/")
    (fail "asset :to must be relative" {:field :to :value to}))
  (when (str/ends-with? to "/")
    (fail "asset :to must be a file path, not a directory" {:field :to :value to}))
  (let [segments (str/split to #"/" -1)]
    (doseq [segment segments]
      (when (blank-segment? segment)
        (fail "asset :to must not contain empty segments" {:field :to :value to}))
      (when (str/starts-with? segment ".")
        (fail "asset :to must not contain dot-prefixed segments"
              {:field :to :value to :segment segment})))
    (let [normalized (str/join "/" segments)]
      (when (= normalized "index.html")
        (fail "asset :to must not collide with the generated index.html"
              {:field :to :value to}))
      normalized)))

(defn- normalize-asset-from
  "Validate and normalize an asset `:from`, relative to the repository root."
  [root from]
  (when-not (string? from)
    (fail "asset :from must be a string" {:field :from :value from}))
  (when (str/starts-with? from "/")
    (fail "asset :from must be relative" {:field :from :value from}))
  (let [segments (lexical-normalize from)]
    (when (= segments ::escape)
      (fail "asset :from escapes the repository root" {:field :from :value from}))
    (when (empty? segments)
      (fail "asset :from must not be empty" {:field :from :value from}))
    (let [relative (str/join "/" segments)]
      {:relative relative
       :file (.getCanonicalFile (io/file root relative))})))

(defn- normalize-repo-path
  "Validate the `:repo :path` and resolve it against `.dev/repositories/`."
  [root path]
  (when-not (non-blank-string? path)
    (fail "repo :path must be a non-blank string" {:field :repo-path :value path}))
  (when (str/starts-with? path "/")
    (fail "repo :path must be relative" {:field :repo-path :value path}))
  (when (str/includes? path "\\")
    (fail "repo :path must not contain backslashes" {:field :repo-path :value path}))
  (let [segments (lexical-normalize path)]
    (when (= segments ::escape)
      (fail "repo :path escapes the repository root" {:field :repo-path :value path}))
    (when (empty? segments)
      (fail "repo :path must not be empty" {:field :repo-path :value path}))
    (let [relative (str/join "/" segments)
          repositories (.getCanonicalFile (io/file root ".dev" "repositories"))
          directory (.getCanonicalFile (io/file root relative))
          prefix (str (.getPath repositories) java.io.File/separator)]
      (when-not (str/starts-with? (.getPath directory) prefix)
        (fail "repo :path must resolve strictly beneath .dev/repositories/"
              {:field :repo-path :value path
               :repositories (.getPath repositories)
               :resolved (.getPath directory)}))
      {:relative relative
       :directory directory
       :repositories repositories})))

;; ---------------------------------------------------------------------------
;; Field parsing
;; ---------------------------------------------------------------------------

(defn- parse-site
  [site]
  (when-not (map? site)
    (fail "manifest :site must be a map" {:field :site :value site}))
  (let [title (require-non-blank-string "manifest :site :title must be a non-blank string"
                                        {:field :site-title :value (:title site)}
                                        (:title site))
        description (:description site)
        base-url (:base-url site)
        nojekyll? (:nojekyll? site)]
    (when (and (some? description) (not (string? description)))
      (fail "manifest :site :description must be a string" {:field :site-description}))
    (when (and (some? base-url) (not (string? base-url)))
      (fail "manifest :site :base-url must be a string" {:field :site-base-url}))
    (when (and (some? nojekyll?) (not (boolean? nojekyll?)))
      (fail "manifest :site :nojekyll? must be a boolean" {:field :site-nojekyll}))
    {:title title
     :description description
     :base-url base-url
     :nojekyll? (if (nil? nojekyll?) true nojekyll?)}))

(defn- parse-repo
  [root repo]
  (when-not (map? repo)
    (fail "manifest :repo must be a map" {:field :repo :value repo}))
  (let [{:keys [relative directory repositories]} (normalize-repo-path root (:path repo))
        remote (:remote repo)
        url (:url repo)
        branch (:branch repo)]
    (when (and (some? remote) (not (non-blank-string? remote)))
      (fail "manifest :repo :remote must be a non-blank string" {:field :repo-remote}))
    (require-non-blank-string "manifest :repo :url must be a non-blank string"
                              {:field :repo-url :value url} url)
    (require-non-blank-string "manifest :repo :branch must be a non-blank string"
                              {:field :repo-branch :value branch} branch)
    {:path relative
     :relative relative
     :directory directory
     :repositories repositories
     :remote (if (nil? remote) "origin" remote)
     :url url
     :branch branch}))

(defn- parse-closure-defines
  [closure-defines]
  (when-not (map? closure-defines)
    (fail "app :closure-defines must be a map" {:field :closure-defines}))
  (into {}
        (map (fn [[k v]]
               (when-not (or (symbol? k)
                             (and (string? k) (not (str/blank? k))))
                 (fail "app :closure-defines keys must be symbols or non-blank strings"
                       {:field :closure-defines :key k}))
               (when-not (or (string? v) (boolean? v) (number? v))
                 (fail "app :closure-defines values must be strings, booleans, or numbers"
                       {:field :closure-defines :key k :value v}))
               [k v]))
        closure-defines))

(defn- parse-assets
  [root assets]
  (when-not (vector? assets)
    (fail "app :assets must be a vector" {:field :assets :value assets}))
  (let [parsed (map-indexed
                (fn [index asset]
                  (when-not (map? asset)
                    (fail "app :assets entries must be maps" {:field :assets :index index}))
                  (let [from (normalize-asset-from root (:from asset))
                        to (normalize-asset-to (:to asset))]
                    {:from (:file from)
                     :from-relative (:relative from)
                     :to to}))
                assets)]
    (let [destinations (map :to parsed)]
      (when-not (= (count destinations) (count (distinct destinations)))
        (fail "app :assets :to destinations must be unique"
              {:field :assets :destinations destinations})))
    (vec parsed)))

(defn- parse-html
  [html]
  (when-not (map? html)
    (fail "app :html must be a map" {:field :html :value html}))
  (let [lang (:lang html)]
    (when (and (some? lang) (not (non-blank-string? lang)))
      (fail "app :html :lang must be a non-blank string" {:field :html-lang}))
    {:lang (or lang "en")}))

(defn- parse-module-hash-names
  [value]
  (when-not (or (boolean? value)
                (and (integer? value) (<= 0 value 32)))
    (fail "app :module-hash-names must be a boolean or an integer 0..32"
          {:field :app-module-hash-names :value value}))
  value)

(defn- parse-app
  [root {:keys [browser-builds configured-builds]} app]
  (when-not (map? app)
    (fail "manifest :apps entries must be maps" {:field :apps :value app}))
  (let [id (:id app)
        build-id (:build-id app)]
    (when-not (keyword? id)
      (fail "app :id must be a keyword" {:field :app-id :value id}))
    (when-not (keyword? build-id)
      (fail "app :build-id must be a keyword" {:field :app-build-id :value build-id}))
    (when-not (contains? configured-builds build-id)
      (fail (str "app :build-id is not a registered Shadow build: " (pr-str build-id))
            {:field :app-build-id :value build-id}))
    (when-not (contains? browser-builds build-id)
      (fail (str "app :build-id is not a compatible browser build: " (pr-str build-id))
            {:field :app-build-id :value build-id}))
    (cond->
     {:id id
      :build-id build-id
      :path (normalize-app-path (:path app))
      :title (require-non-blank-string "app :title must be a non-blank string"
                                       {:field :app-title :value (:title app)}
                                       (:title app))
      :description (let [description (:description app)]
                     (when (and (some? description) (not (string? description)))
                       (fail "app :description must be a string" {:field :app-description}))
                     description)
      :closure-defines (parse-closure-defines (or (:closure-defines app) {}))
      :assets (parse-assets root (or (:assets app) []))
      :html (parse-html (or (:html app) {}))}
      (contains? app :module-hash-names)
      (assoc :module-hash-names (parse-module-hash-names (:module-hash-names app))))))

(defn- validate-app-collection
  [apps]
  (when-not (and (vector? apps) (seq apps))
    (fail "manifest :apps must be a non-empty vector" {:field :apps :value apps}))
  (let [ids (map :id apps)]
    (when-not (= (count ids) (count (distinct ids)))
      (fail "manifest :apps :id values must be unique" {:field :apps :ids (vec ids)})))
  (let [paths (map :path apps)]
    (when-not (= (count paths) (count (distinct paths)))
      (fail "manifest :apps :path values must be unique" {:field :apps :paths (vec paths)})))
  ;; Reject ancestor/descendant overlaps: "tools" vs "tools/piano-trainer".
  (doseq [[a b] (for [x apps, y apps :when (not= (:id x) (:id y))] [x y])]
    (let [a-path (:path a)
          b-path (:path b)]
      (when (str/starts-with? (str b-path "/") (str a-path "/"))
        (fail "manifest :apps :path values must not nest"
              {:field :apps :outer a-path :inner b-path}))))
  apps)

;; ---------------------------------------------------------------------------
;; Public API
;; ---------------------------------------------------------------------------

(defn list-targets
  "Return discovered deploy targets under `root/deploy/`, sorted by name.

  Each entry is `{:target <keyword> :manifest-path <string>}`."
  ([] (list-targets (default-root)))
  ([root]
   (let [deploy-dir (io/file root "deploy")]
     (if-not (.isDirectory deploy-dir)
       []
       (->> (.listFiles deploy-dir)
            (filter #(.isDirectory ^java.io.File %))
            (filter #(.isFile (io/file % "manifest.edn")))
            (map (fn [^java.io.File dir]
                   {:target (keyword (.getName dir))
                    :manifest-path (.getPath (io/file dir "manifest.edn"))}))
            (sort-by :target)
            vec)))))

(defn load-target
  "Read, validate, and normalize `deploy/<target>/manifest.edn`.

  Returns a plain target descriptor. Validation failures throw `ex-info` with
  `:type ::invalid-config`. `opts` may supply `:browser-builds` (a map of
  build-id to Shadow descriptor) and `:configured-builds` (a set of registered
  Shadow build ids) for tests; both default to the real `shadow-cljs.edn`."
  ([target] (load-target (default-root) target))
  ([root target]
   (load-target root target {}))
  ([root target opts]
   (let [root (io/file root)
         target-name (cond
                       (keyword? target) (name target)
                       (string? target) target
                       :else (fail "deploy target must be a keyword or string"
                                   {:target target}))
         _ (when-not (re-matches #"[A-Za-z0-9._-]+" target-name)
             (fail "deploy target must be a single safe path segment"
                   {:target target}))
         _ (when (contains? #{"." ".."} target-name)
             (fail "deploy target must not be . or .." {:target target}))
         manifest-file (io/file root "deploy" target-name "manifest.edn")
         _ (when-not (.isFile manifest-file)
             (fail (str "no deploy manifest at " (.getPath manifest-file))
                   {:target target :manifest-path (.getPath manifest-file)}))
         manifest (try
                    (edn/read-string (slurp manifest-file))
                    (catch Exception error
                      (fail (str "could not read deploy manifest: " (ex-message error))
                            {:target target
                             :manifest-path (.getPath manifest-file)
                             :cause (ex-message error)})))
         browser-builds (or (:browser-builds opts)
                            (into {} (map (juxt :build-id identity)) (shadow/list-builds)))
         configured-builds (or (:configured-builds opts)
                               (shadow/configured-build-ids))
         site (parse-site (:site manifest))
         repo (parse-repo root (:repo manifest))
         apps (validate-app-collection
               (mapv #(parse-app root {:browser-builds browser-builds
                                       :configured-builds configured-builds} %)
                     (:apps manifest)))]
     {:target (keyword target-name)
      :target-name target-name
      :root (.getCanonicalFile root)
      :manifest-path (.getCanonicalFile manifest-file)
      :site site
      :repo repo
      :apps apps})))
