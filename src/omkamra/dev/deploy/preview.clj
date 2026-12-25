(ns omkamra.dev.deploy.preview
  "Serve a staged deploy checkout through `omkamra.dev.on-demand-http`.

  A staged bundle cannot be checked over `file://`: `AudioWorklet.addModule`
  needs an HTTP origin and a JavaScript content type. Rather than a second
  server, the on-demand HTTP handler delegates any `/deploy...` request to
  `response`, so a staged target is previewable on the dev server's existing
  port.

  Previews are addressed by path: `/deploy` lists targets, `/deploy/<target>/`
  serves that target's staged landing page, and `/deploy/<target>/<app>/...`
  serves an app bundle. Serving must be path-based because the bundle references
  its scripts and assets relatively (`./main.js`, `./assets/...`), and those
  requests would not carry a query string."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [omkamra.dev.deploy.config :as config])
  (:import [java.nio.file Files]))

(def ^:private prefix "/deploy")
(def ^:private prefix-slash "/deploy/")

(def ^:private mime-types
  {".html" "text/html; charset=utf-8"
   ".css" "text/css; charset=utf-8"
   ".js" "text/javascript; charset=utf-8"
   ".mjs" "text/javascript; charset=utf-8"
   ".json" "application/json; charset=utf-8"
   ".map" "application/json; charset=utf-8"
   ".svg" "image/svg+xml"
   ".wasm" "application/wasm"
   ".woff2" "font/woff2"
   ".png" "image/png"
   ".jpg" "image/jpeg"
   ".jpeg" "image/jpeg"
   ".ico" "image/x-icon"})

(defn- mime-type
  [name]
  (let [dot (.lastIndexOf ^String name ".")]
    (get mime-types (when (pos? dot) (subs name dot)) "application/octet-stream")))

(defn- canonical-child
  "The canonical file/dir at `relative` under `root`, or nil if it escapes."
  [^java.io.File root relative]
  (let [file (.getCanonicalFile (io/file root relative))
        prefix (str (.getPath root) java.io.File/separator)]
    (when (str/starts-with? (.getPath file) prefix)
      file)))

(defn- text-response
  [status message]
  {:status status
   :headers {"content-type" "text/plain; charset=utf-8"
             "cache-control" "no-store"}
   :body message})

(defn- not-found
  [uri]
  (text-response 404 (str "not found: " uri)))

(defn file-response
  "Ring response for `relative` under `root`, using `uri` for any redirect.

  Directory requests map to `index.html`, a directory without a trailing slash
  redirects to the slash form, dot-prefixed segments (`.git`, `.nojekyll`, …)
  are never served, and any path escaping `root` is a 404."
  [^java.io.File root uri relative]
  (let [directory? (or (str/blank? relative) (str/ends-with? relative "/"))
        relative (if directory? (str relative "index.html") relative)
        hidden? (some #(str/starts-with? ^String % ".")
                      (remove str/blank? (str/split relative #"/")))]
    (if hidden?
      (not-found uri)
      (if-let [file (canonical-child root relative)]
        (cond
          (.isFile file)
          {:status 200
           :headers {"content-type" (mime-type (.getName file))
                     "cache-control" "no-store"}
           :body (Files/readAllBytes (.toPath file))}

          (and (.isDirectory file) (not (str/ends-with? uri "/")))
          {:status 301 :headers {"location" (str uri "/")} :body ""}

          :else (not-found uri))
        (not-found uri)))))

(defn- checkout-directory
  "The checkout directory for `target`, or nil when it cannot be resolved."
  [^java.io.File root target opts]
  (try
    (let [target (config/load-target root target opts)]
      (:directory (:repo target)))
    (catch Exception _
      nil)))

(defn- stage-hint
  []
  "stage it first with omkamra.dev.deploy/stage-app!")

(defn- index-page
  [^java.io.File root opts]
  (let [rows (for [{:keys [target]} (config/list-targets root)
                   :let [directory (checkout-directory root (name target) opts)
                         name (name target)
                         staged? (and directory (.isFile (io/file directory "index.html")))]]
               (if staged?
                 (str "<li><a href=\"/deploy/" name "/\">" name "</a></li>")
                 (str "<li>" name " <em>(not yet staged)</em></li>")))]
    (str "<!doctype html>\n"
         "<html lang=\"en\"><head><meta charset=\"utf-8\">"
         "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">"
         "<title>Deploy previews</title></head><body>"
         "<h1>Deploy previews</h1>"
         "<p>Open <code>/deploy/&lt;target&gt;/</code> for a target's landing "
         "page, or <code>/deploy/&lt;target&gt;/&lt;app&gt;/</code> for an app. "
         "Only staged checkouts are served; "
         (stage-hint) ".</p>"
         "<p>For the project's own target, for example: "
         "<code>/deploy/zengoerc.github.io/piano-trainer/</code>.</p>"
         "<ul>" (apply str rows) "</ul>"
         "</body></html>\n")))

(defn response
  "Ring response for a `/deploy...` request, or nil when the URI is unrelated.

  - `/deploy` lists known targets;
  - `/deploy/<target>/...` serves the staged checkout root, where the target's
    landing page lives at `/deploy/<target>/` and app bundles at
    `/deploy/<target>/<app>/`.

  The serving is path-based, not query-based, because the bundle references its
  scripts and assets relatively (`./main.js`, `./assets/...`) and those
  sub-requests would not carry a query string.

  `opts` may carry `:root` and the same `:browser-builds`/`:configured-builds`
  overrides as `omkamra.dev.deploy.config/load-target` (for tests)."
  ([request] (response request {}))
  ([request {:keys [root] :or {root (config/default-root)} :as opts}]
   (let [uri (or (:uri request) "")
         root (io/file root)]
     (cond
       (not (or (= uri prefix)
                (= uri prefix-slash)
                (str/starts-with? uri prefix-slash)))
       nil

       (or (= uri prefix) (= uri prefix-slash))
       {:status 200
        :headers {"content-type" "text/html; charset=utf-8"
                  "cache-control" "no-store"}
        :body (index-page root opts)}

       :else
       (let [rest (subs uri (count prefix-slash))
             slash (.indexOf ^String rest "/")]
         (if (neg? slash)
           {:status 302 :headers {"location" (str uri "/")} :body ""}
           (let [target (subs rest 0 slash)
                 relative (subs rest (inc slash))]
             (if-let [directory (checkout-directory root target opts)]
               (file-response (io/file directory) uri relative)
               (not-found uri)))))))))
