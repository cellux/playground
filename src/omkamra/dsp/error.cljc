(ns omkamra.dsp.error
  "The one `:dsp/error` envelope, and the boundary that keeps it a guarantee (P15).

  Every stage a definition passes through — reading and evaluating source with
  SCI, capturing it, validating its descriptor, linking it, lowering it to IR,
  checking it against the target's capabilities, and emitting code — reports
  failure the same way: an `ex-info` whose data carries `:dsp/error`, one of a
  closed set of kinds, beside whatever context the stage knows (`:dsp/source`,
  `:dsp/path`, `:dsp/form`, `:dsp/definition`, `:dependency-path`, `:target`,
  `:precision`, `:entry`, `:expected`, `:actual`). A caller decides what to do
  from `(ex-data e)` alone, without parsing a message or catching whatever host
  exception happened to escape.

  A boundary is what makes that a guarantee rather than a convention. A stage
  whose own throws are classified passes them through untouched; anything else is
  wrapped in that stage's kind, with the original kept as the cause. So a caller
  that only ever reaches a stage through its boundary can rely on `:dsp/error`
  being present and one of the known kinds — an unrecognized failure becomes
  `:backend-error` at the point the backend ran, rather than a bare
  `NullPointerException` a caller has to know about.")

(def kinds
  "The closed `:dsp/error` taxonomy.

  The first eight are the compilation stages; the last three are the domains
  outside compilation (a synth, an event, a modulation matrix) that report on the
  same envelope so a caller can handle every `:dsp/error` the same way."
  #{:sci-error
    :invalid-definition
    :cyclic-dependency
    :unsupported-capability
    :unsupported-option
    :invalid-ir
    :unsafe-audio-path
    :backend-error
    :invalid-synth
    :invalid-event
    :invalid-matrix})

(defn kind
  "The `:dsp/error` kind of an `ex-data` map, or nil."
  [data]
  (:dsp/error data))

(defn classified?
  "True when `data` already names one of the canonical kinds."
  [data]
  (contains? kinds (kind data)))

(defn envelope
  "The canonical error data: `error-kind`, plus `context` with absent keys dropped.

  Dropping nils keeps a dump or a log of `(ex-data e)` honest: a key that is
  present was known, and a key that is absent was not. The kind is authoritative:
  a context that happens to carry a `:dsp/error` cannot change which kind this
  is."
  [error-kind context]
  (assoc (into {} (remove (fn [[_ value]] (nil? value))) context)
         :dsp/error error-kind))

(defn fail
  "Throw a canonical `:dsp/error`."
  ([message error-kind]
   (fail message error-kind nil))
  ([message error-kind context]
   (throw (ex-info message (envelope error-kind context)))))

(defn boundary
  "Run `f`, guaranteeing a canonical `:dsp/error` from what it throws.

  A classified error is re-thrown unchanged; anything else is wrapped in
  `error-kind` with `context`, keeping the original as the cause. This is what a
  stage's entry point runs under, so an unanticipated failure at least arrives
  classified."
  [error-kind context f]
  (try
    (f)
    (catch #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo) e
      (let [inner (ex-data e)]
        (if (classified? inner)
          (throw e)
          (throw (ex-info (or (ex-message e) "DSP stage failed")
                          (envelope error-kind (merge inner context))
                          e)))))
    (catch #?(:clj Throwable :cljs :default) e
      (throw (ex-info (or (ex-message e) (str e))
                      (envelope error-kind context)
                      e)))))
