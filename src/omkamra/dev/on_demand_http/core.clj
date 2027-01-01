(ns omkamra.dev.on-demand-http.core
  "Implementation of the convention-based Ring and Shadow page server."
  (:require [clojure.string :as str]
            [integrant.core :as ig]
            [omkamra.dev.deploy.preview :as deploy-preview]
            [omkamra.dev.frontend.shadow :as frontend]
            [omkamra.dev.systems :as systems]
            [org.httpkit.server :as http-kit]))

(def system
  "Portable Integrant configuration for the on-demand HTTP server."
  {:omkamra.dev.frontend/compiler {}
   :omkamra.dev.on-demand-http/server
   {:compiler (ig/ref :omkamra.dev.frontend/compiler)
    :host "127.0.0.1"
    :port 8080}})

(def ^:private valid-path-segment
  #"[-+*!?_A-Za-z][-+*!?_A-Za-z0-9'.]*")

(defn server-config
  "Return the declared server options without Integrant references." []
  (dissoc (get system :omkamra.dev.on-demand-http/server)
          :compiler))

(defn- endpoint-symbols
  [uri]
  (let [parts (-> (or uri "")
                  (str/split #"/"))
        parts (if (= [""] parts)
                []
                (vec (remove str/blank? parts)))]
    (when (and (<= 2 (count parts))
               (every? #(re-matches valid-path-segment %) parts))
      [[(symbol (str/join "." (butlast parts)))
        (symbol (last parts))]
       [(symbol (str/join "." parts))
        (symbol "index")]])))

(defn- resolve-handler-candidate
  [[namespace-name var-name]]
  (try
    (require namespace-name)
    (when-let [v (ns-resolve (find-ns namespace-name) var-name)]
      (let [metadata (meta v)]
        (when (and (= namespace-name (-> metadata :ns ns-name))
                   (not (:private metadata))
                   (ifn? @v))
          v)))
    (catch java.io.FileNotFoundException _
      nil)))

(defn resolve-handler
  "Return the Ring handler selected by `uri` as an agent-facing descriptor.

  The descriptor includes `:namespace`, `:var`, `:handler-var`, and a
  `:resolution` of `:direct` or `:index`. Namespace loading is lazy and Var
  lookup occurs on every call so nREPL redefinitions take effect immediately.
  Compilation errors are deliberately not swallowed."
  [uri]
  (some (fn [[resolution candidate]]
          (when-let [handler-var (resolve-handler-candidate candidate)]
            (let [[namespace-name var-name] candidate]
              {:uri uri
               :namespace namespace-name
               :var var-name
               :handler-var handler-var
               :resolution resolution})))
        (map vector [:direct :index] (endpoint-symbols uri))))

(defn- not-found
  [_request]
  {:status 404
   :headers {"content-type" "text/plain; charset=utf-8"}
   :body "Not found"})

(defn- page-namespace
  [uri]
  ;; The second handler candidate for /a/b/c is a.b.c/index, so its namespace
  ;; is the browser app's page namespace.
  (some-> (endpoint-symbols uri) second first))

;; ---------------------------------------------------------------------------
;; Failure reporting
;; ---------------------------------------------------------------------------

(def ^:private fatal-error-types
  "JVM `Error`s a request must not swallow into an HTTP 500.

  These say the JVM itself is in trouble; continuing to serve the request loop
  would hide the failure rather than report it, so they are rethrown."
  [OutOfMemoryError ThreadDeath])

(defn- fatal-error?
  [throwable]
  (boolean (some #(instance? % throwable) fatal-error-types)))

(def ^:private max-message-length 2000)
(def ^:private max-data-length 800)
(def ^:private max-frame-count 12)
(def ^:private max-frame-length 240)

(defn- bounded
  [text limit]
  (let [text (str text)]
    (if (> (count text) limit) (str (subs text 0 limit) "…") text)))

(defn- root-throwable
  [throwable]
  (if-let [cause (ex-cause throwable)] (recur cause) throwable))

(defn- throwable-location
  "The `file:line:column` a `Throwable` names, from `ex-data` or a
  `CompilerException`'s own source and line fields, or nil."
  [throwable]
  (let [data (try (ex-data throwable) (catch Throwable _ nil))
        compiler? (instance? clojure.lang.Compiler$CompilerException throwable)
        field (fn [name]
                (when compiler?
                  (try
                    (.getField clojure.lang.Compiler$CompilerException name)
                    (catch Throwable _ nil))))
        file (or (:file data) (:clojure.error/source data)
                 (when-let [f (field "source")]
                   (let [value (.get f throwable)]
                     (when (and value (not= value "NO_SOURCE_PATH")) value))))
        line (or (:line data) (:clojure.error/line data)
                 (when-let [f (field "line")]
                   (let [value (.get f throwable)]
                     (when (and (integer? value) (pos? value)) value))))
        column (or (:column data) (:clojure.error/column data))]
    (when (or file line column)
      (str (or file "?")
           (when line (str ":" line))
           (when column (str ":" column))))))

(defn- format-stack-frames
  [throwable]
  (let [frames (->> (.getStackTrace ^Throwable throwable)
                    (take max-frame-count)
                    (map #(str "  " (bounded % max-frame-length))))]
    (when (seq frames)
      (str "stack:\n" (str/join "\n" (concat frames
                                             (when (> (alength (.getStackTrace ^Throwable throwable))
                                                      max-frame-count)
                                               ["  …"])))))))

(defn- error-body
  "A concise, plain-text description of a failed request.

  Bounded in every dimension — message, `ex-data`, and stack frames — so a
  pathological failure still produces a response rather than a second error."
  [uri throwable]
  (let [root (root-throwable throwable)
        location (throwable-location throwable)
        data (try (ex-data throwable) (catch Throwable _ nil))
        lines (cond-> [(str "Request failed: " uri)
                       ""
                       (bounded (str (.getName (class throwable))
                                     (when-let [message (ex-message throwable)]
                                       (str ": " message)))
                                max-message-length)]
                location (conj (str "  at " location))
                (not (identical? root throwable))
                (conj "" (bounded (str "caused by " (.getName (class root))
                                       (when-let [message (ex-message root)]
                                         (str ": " message)))
                                  max-message-length))
                (seq data)
                (conj "" (str "ex-data: "
                              (try (bounded (pr-str data) max-data-length)
                                   (catch Throwable _ "<unprintable>")))))]
    (str (str/join "\n" lines)
         (when-let [frames (format-stack-frames throwable)]
           (str "\n\n" frames))
         "\n")))

(defn- error-response
  "A Ring HTTP 500 whose body names the failure; never itself throws."
  [request throwable]
  {:status 500
   :headers {"content-type" "text/plain; charset=utf-8"
             "cache-control" "no-store"}
   :body (try
           (error-body (:uri request) throwable)
           (catch Throwable _
             (str "Request failed: " (:uri request) "\n\n"
                  "error while formatting the failure: " (class throwable) "\n")))})

(defn- handler
  "Serve staged deploy previews, generated CLJS assets, Ring handlers, then
  registered CLJS pages.

  An unexpected failure in any branch becomes an informative plain-text HTTP
  500 rather than an empty body, because `http-kit`'s default hides the cause
  an agent needs. Fatal JVM `Error`s are rethrown instead. `resolve-handler`
  keeps throwing when called directly: only dispatch catches."
  [compiler request]
  (try
    (or (deploy-preview/response request)
        (frontend/asset-response compiler (:uri request))
        (when-let [descriptor (resolve-handler (:uri request))]
          (let [handler-var (:handler-var descriptor)]
            (@handler-var request)))
        (when-let [namespace-name (page-namespace (:uri request))]
          (frontend/page-response compiler namespace-name))
        (not-found request))
    (catch Throwable throwable
      (if (fatal-error? throwable)
        (throw throwable)
        (error-response request throwable)))))

(defmethod ig/init-key :omkamra.dev.on-demand-http/server
  [_ {:keys [compiler] :as options}]
  (let [options (merge (server-config) options)
        options (-> options
                    (assoc :ip (:host options))
                    (dissoc :host :compiler))]
    (http-kit/run-server (partial handler compiler) options)))

(defmethod ig/halt-key! :omkamra.dev.on-demand-http/server
  [_ server]
  (server :timeout 100))

(defn start!
  "Start the on-demand HTTP system." []
  (systems/start! :on-demand-http))

(defn stop!
  "Stop the on-demand HTTP system." []
  (systems/stop! :on-demand-http))

(defn restart!
  "Restart the on-demand HTTP system." []
  (systems/restart! :on-demand-http))
