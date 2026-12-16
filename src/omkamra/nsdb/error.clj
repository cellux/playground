(ns omkamra.nsdb.error
  "Structured errors shared by the nsdb library.

  Every failure raised by nsdb is an `ex-info` whose `:error` key is a
  namespaced keyword such as `:nsdb/object-not-found`. `error?` and `error-key`
  let callers branch on failures without matching messages.")

(defn error
  "Build a structured `ex-info` with `:error error-key` merged into `data`."
  ([error-key message]
   (error error-key message {}))
  ([error-key message data]
   (ex-info message (assoc data :error error-key))))

(defn error?
  "True when `x` is an nsdb structured error."
  [x]
  (and (instance? clojure.lang.ExceptionInfo x)
       (contains? (ex-data x) :error)))

(defn error-key
  "Return the `:error` keyword of a structured error, or nil."
  [x]
  (:error (ex-data x)))
