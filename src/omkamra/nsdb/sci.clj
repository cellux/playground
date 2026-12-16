(ns omkamra.nsdb.sci
  "SCI integration: load namespace source from a space.

  The source provider reads from the working tree by default, or from a selected
  commit, and returns the source together with a logical label. `load-fn` adapts
  the provider to SCI's `:load-fn` contract, so ordinary `ns`/`require` forms
  trigger recursive loading from the same SQLite-backed space. This namespace
  does not own a long-lived SCI context; callers may create a fresh one."
  (:require [omkamra.nsdb.error :as err]
            [omkamra.nsdb.repository :as repo]
            [sci.core :as sci]))

(defn- read-first-form
  [source]
  (try
    (with-open [reader (java.io.PushbackReader. (java.io.StringReader. source))]
      (binding [*read-eval* false]
        (read {:eof ::eof :read-cond :allow :features #{:clj}} reader)))
    (catch Exception exception
      (throw (err/error :nsdb/invalid-source
                        "Namespace source could not be read"
                        {:message (.getMessage exception)})))))

(defn namespace-name
  "Return the namespace symbol declared by `source`.

  Throws `:nsdb/invalid-source` for unreadable or empty source and
  `:nsdb/namespace-declaration-missing` when the first form is not an `ns`
  declaration."
  [source]
  (let [form (read-first-form source)]
    (cond
      (= ::eof form)
      (throw (err/error :nsdb/invalid-source
                        "Namespace source is empty"
                        {}))

      (and (seq? form) (= 'ns (first form)) (symbol? (second form)))
      (second form)

      :else
      (throw (err/error :nsdb/namespace-declaration-missing
                        "Source does not start with an ns declaration"
                        {})))))

(defn- short-id
  [id]
  (subs id 0 (min 8 (count id))))

(defn- label-prefix
  [space commit]
  (if commit
    (str "nsdb:" (short-id (repo/space-id space)) "@" (short-id commit))
    (str "nsdb:" (short-id (repo/space-id space)))))

(defn source-provider
  "Return a provider `(fn [namespace] -> {:source text :label label})`.

  The default view is the working tree; `options` may contain `:commit commit-id`
  to read from a historical commit. The provider validates that the retrieved
  source declares the requested namespace and throws structured errors for a
  missing namespace (`:nsdb/namespace-not-found`) or a mismatch
  (`:nsdb/namespace-name-mismatch`)."
  ([space]
   (source-provider space {}))
  ([space {:keys [commit]}]
   (let [prefix (label-prefix space commit)]
     (fn [namespace]
       (repo/validate-namespace namespace)
       (let [source (if commit
                      (repo/find-namespace-source space commit namespace)
                      (repo/read-namespace space namespace))]
         (when (nil? source)
           (throw (err/error :nsdb/namespace-not-found
                             "No source is available for the required namespace"
                             {:namespace namespace
                              :commit commit})))
         (let [declared (namespace-name source)]
           (when-not (= declared namespace)
             (throw (err/error :nsdb/namespace-name-mismatch
                               "Source declares a different namespace"
                               {:requested namespace
                                :declared declared}))))
         {:source source
          :label (str prefix ":" namespace)})))))

(defn load-fn
  "Return an SCI `:load-fn` reading namespace source from `space`.

  `options` are passed through to `source-provider`."
  ([space]
   (load-fn space {}))
  ([space options]
   (let [provider (source-provider space options)]
     (fn [{:keys [namespace]}]
       (let [{:keys [source label]} (provider namespace)]
         {:namespace namespace
          :file label
          :source source})))))

(defn- nsdb-error
  "Return the innermost nsdb structured error in a throwable chain, or nil."
  [throwable]
  (loop [current throwable]
    (when current
      (if (and (instance? clojure.lang.ExceptionInfo current)
               (contains? (ex-data current) :error))
        current
        (recur (.getCause ^Throwable current))))))

(defn- unwrap-nsdb-error
  "Run `thunk`, surfacing the underlying nsdb error SCI wrapped.

  SCI wraps a failing `:load-fn` in its own `:type :sci/error` exception. When
  the cause chain contains a structured nsdb error, rethrow that error so
  callers can branch on `:error`."
  [thunk]
  (try
    (thunk)
    (catch Throwable throwable
      (if-let [cause (nsdb-error throwable)]
        (throw cause)
        (throw throwable)))))

(defn sci-context
  "Create a fresh SCI context whose `:load-fn` reads from `space`."
  ([space]
   (sci-context space {}))
  ([space options]
   (sci/init {:load-fn (load-fn space options)})))

(defn evaluate
  "Evaluate `source` in a fresh SCI context backed by `space`.

  `options` are passed through to `source-provider`."
  ([space source]
   (evaluate space source {}))
  ([space source options]
   (unwrap-nsdb-error
    #(sci/eval-string* (sci-context space options) source))))

(defn require-namespace
  "Require `namespace` in a fresh SCI context backed by `space`.

  Returns the namespace symbol on success. A `require` of a namespace absent
  from the space fails with `:nsdb/namespace-not-found`."
  ([space namespace]
   (require-namespace space namespace {}))
  ([space namespace options]
   (unwrap-nsdb-error
    #(sci/eval-string* (sci-context space options)
                       (str "(require '" namespace ")")))
   namespace))
