(ns omkamra.dsp.sci
  "Evaluate user DSP source with SCI (P13d, D82).

  A DSP definition is captured by a macro, not evaluated: `(dsp/defn voice [s]
  (* s 2.0))` becomes a descriptor and the body stays data. So a page (or a JVM)
  that compiles *source* needs a reader and a macroexpander, and nothing else —
  which is exactly what SCI is. This namespace builds a context seeded with the
  DSP library, injects the compiled capture functions (P13d's bridge), evaluates
  a small bootstrap that defines `dsp/defn`/`dsp/fn`/`dsp/defstruct`/`dsp/def` as
  SCI macros, and returns the definitions the source produced.

  The macros are *SCI source*, not host macros. A host macro created with
  `new-macro-var` runs in its compiled namespace: its `*ns*` is not SCI's, and
  SCI exports no alias accessor a host could use on the namespace object it can
  reach. An interpreted macro reads `(ns-name *ns*)`, `(ns-aliases *ns*)` and
  `(ns-refers *ns*)` for free, which is what a definition's `:resolution` needs.
  The capture itself stays compiled — the macro is a thin reader of the
  definition site, and `omkamra.dsp.capture` turns the form into a descriptor the
  same way the JVM macro does, so the two produce identical data."
  (:require [clojure.string :as str]
            [omkamra.dsp.capture :as capture]
            [omkamra.dsp.combinators]
            [omkamra.dsp.error :as error]
            [omkamra.dsp.readers :as readers]
            [omkamra.dsp.registry :as registry]
            [omkamra.dsp.source-reader :as source-reader]
            [sci.core :as sci]))

(def combinators-bundle
  "The combinators as a standard namespace bundle (N1).

  The DSP library is seeded as descriptors, because a library call is linked
  rather than run. A combinator is the other kind: `(comb/unison voice {...})`
  runs while the source is evaluated and builds a derived definition, so what SCI
  needs is the namespace's functions themselves. They are ordinary data
  transformers, so a sandbox can have them the way it has arithmetic."
  (registry/bundle 'omkamra.dsp.combinators
                   (registry/values-of (ns-publics 'omkamra.dsp.combinators))))

(def ^:private bootstrap
  "The SCI-source macros a DSP definition is written with.

  Defined in SCI, not injected as host macros, so their bodies can read the
  definition site's namespace with SCI's own functions. `aliases` and `refers`
  are ordinary SCI functions called from the macro bodies: during expansion the
  dynamic `*ns*` is the caller's namespace, so they read the *caller's* mappings,
  which is what `omkamra.dsp.capture` resolves against."
  "(ns omkamra.dsp.sci-support)

(def aliases
  (fn []
    (into {}
          (map (fn [[alias ns-obj]] [alias (ns-name ns-obj)]))
          (ns-aliases *ns*))))

(def refers
  (fn []
    (into {}
          (keep (fn [[sym v]]
                  (let [m (meta v)
                        target-ns (:ns m)
                        ns-sym (when target-ns (ns-name target-ns))]
                    (when (and ns-sym (not= 'clojure.core ns-sym))
                      [sym (symbol (str ns-sym) (str (:name m)))]))))
          (ns-refers *ns*))))

(defn macroexpand-step [form]
  (macroexpand-1 form))

(ns omkamra.dsp
  (:require [omkamra.dsp.capture :as capture]
            [omkamra.dsp.sci-support :as support]))

(defn capture-options []
  {:language-symbol? capture/language-symbol?
   :macroexpand-step support/macroexpand-step})

(defmacro defn [name & args]
  (let [descriptor (capture/function \"dsp/defn\" name &form (ns-name *ns*)
                                     (support/aliases) (support/refers) args
                                     (capture-options))]
    (capture/register! descriptor)
    (list 'def name (list 'quote descriptor))))

(defmacro fn [& args]
  (let [descriptor (capture/function \"dsp/fn\" (gensym \"dsp-fn-\") &form (ns-name *ns*)
                                     (support/aliases) (support/refers) args
                                     (capture-options))]
    (capture/register! descriptor)
    (list 'quote descriptor)))

(defmacro defstruct [name & args]
  (let [descriptor (capture/struct name &form (ns-name *ns*)
                                  (support/aliases) (support/refers) args)]
    (capture/register! descriptor)
    (list 'def name (list 'quote descriptor))))

(defmacro def [name definition]
  ;; The definition site's `:source` comes from the shared capture, so SCI and
  ;; the JVM macro stamp the same shape. The invalid-value check runs before
  ;; `assoc`, and refuses through the canonical envelope, so
  ;; `omkamra.dsp.error/boundary` passes it through as `:invalid-definition`
  ;; rather than wrapping it as `:sci-error`.
  (let [source (capture/source-of &form (ns-name *ns*))]
    `(def ~name
       (let [d# ~definition]
         (when-not (and (map? d#) (= :function (:dsp/kind d#)))
           (capture/fail \"dsp/def expects a DSP definition value\"
                         :invalid-definition
                         {:dsp/definition '~name
                          :definition d#
                          :dsp/source '~source}))
         (capture/register! (assoc d# :name '~name :source '~source))))))
")

(defn- box-def-constant
  "Box a top-level `(def name literal)` whose literal is written as a float but
  the host read as an integer.

  A browser SCI has one number type, so a source `(def gain 2.0)` would bind the
  integer `2` and the constant would be an `:int`. The form's own text still
  says otherwise (D91), so the value is boxed as `#dsp/float`. A host that
  already read a float leaves the form alone, so the JVM path is unchanged."
  [form]
  (let [[op name value] form
        text (nth (source-reader/child-texts form) 2 nil)]
    (if (and (= 'def op) (= 3 (count form)) (integer? value)
             (source-reader/float-spelling? text))
      (list 'def name (readers/float-literal value))
      form)))

(defn- annotated-source
  "The source with each form's own text attached, printed back for SCI.

  A browser reader has one number type, so a bare `2.0` reaches the capture as
  the integer `2` (D91). The text survives, though, so each form is annotated
  with it and the capture recovers a literal's spelling from the text. Printing
  the forms with metadata is the whole mechanism: the source is not otherwise
  changed, and `eval-string*` still sees an ordinary sequence of forms, `ns`
  included."
  [source]
  (binding [*print-meta* true]
    (str/join "\n" (map (comp pr-str box-def-constant)
                        (source-reader/annotate source)))))

(def ^:private constant-probe
  "A SCI form that dumps every namespace's interns as plain data.

  A source's ordinary `(def name literal)` constants are not captured DSP
  definitions, so they are read back off the namespace after evaluation. The
  values are SCI values, not Vars, so the form derefs each Var's value into a
  map."
  "(into {} (for [n (all-ns) :when (not= 'clojure.core (ns-name n))]
              [(ns-name n)
               (into {} (map (fn [v] [(-> v meta :name) (if (var? v) @v v)])
                             (vals (ns-interns n))))]))")

(defn- scalar-constant?
  "A value an ordinary `def` may contribute as a DSP constant."
  [value]
  (or (integer? value)
      (boolean? value)
      (and (number? value) (not (integer? value)))
      (and (map? value) (number? (:dsp/float value)))))

(defn- source-constants
  "The scalar `def`s the evaluated source left behind, as `{id constant-entry}`.

  A `(def c 42)` is evaluated by SCI, not captured; the linker reads it back
  here so a body that names `c` in value position can substitute its value
  (`§3.5`). Only scalars are collected; a source function or a captured
  descriptor is left to the linker's definition resolution."
  [context]
  (let [dump (sci/eval-string* context constant-probe)]
    (into {}
          (for [[ns-sym vars] dump
                [name value] vars
                :when (scalar-constant? value)]
            [(symbol (str ns-sym) (str name)) (capture/constant-entry value)]))))

(defn evaluate-source
  "Evaluate `source` (a string of forms) and return the definition it names.

  `namespaces` is a namespace bundle (or a sequence of them) — the definitions
  the source may call — and `definition` is the name to return. The result is
  `{:definition descriptor :definitions {id descriptor}}`, where `:definitions`
  is everything the source defined, so a call from the entry to another of the
  source's own definitions links.

  The evaluator is fresh per call: no state carries between two sources, so a
  re-evaluated source replaces its definitions rather than accumulating."
  [source {:keys [definition namespaces language-symbol?]}]
  (let [captured (atom [])
        context (sci/init
                 {:namespaces
                  (merge
                   (registry/bundle-namespaces combinators-bundle)
                   (registry/bundle-namespaces namespaces)
                   {'omkamra.dsp.capture
                    {'function capture/capture-function
                     'struct capture/capture-struct
                     ;; The language's own forms, so the bootstrap's
                     ;; macroexpander never replaces `when`, `case`, or `let`
                     ;; with their `clojure.core` macros (`§3.7`).
                     'language-symbol? (or language-symbol? (fn [_] false))
                     ;; The bootstrap's `dsp/def` reads its source location
                     ;; with the shared capture and refuses through the
                     ;; canonical envelope, so SCI and the JVM macro agree.
                     'source-of capture/source-of
                     'fail error/fail
                     ;; The macro's bridge back into the host: each captured
                     ;; descriptor is collected for the caller.
                     'register! (fn [descriptor]
                                  (swap! captured conj descriptor)
                                  descriptor)}})
                  :readers {'dsp/float readers/float-literal}})]
    ;; A read, eval, or macro failure in the source is `:sci-error`, never a raw
    ;; exception the caller has to know SCI to interpret.
    (error/boundary :sci-error
                    {:dsp/source source}
                    (fn []
                      (sci/eval-string* context bootstrap)
                      ;; A source without its own `ns` form lands in `user`, not in
                      ;; the bootstrap's last namespace.
                      (sci/eval-string* context "(ns user)")
                      (sci/eval-string* context (annotated-source source))))
    (let [definitions @captured
          value (or (some (fn [candidate]
                            (when (= definition (registry/definition-id candidate))
                              candidate))
                          definitions)
                    (some (fn [candidate]
                            (when (= definition (:name candidate)) candidate))
                          definitions)
                    (try
                      (sci/eval-string* context (str definition))
                      ;; `:default` is ClojureScript's catch-all; the JVM wants a
                      ;; class, and there is no shared spelling of "anything".
                      (catch #?(:clj Exception :cljs :default) error
                        (throw (ex-info (str "the source did not define " definition
                                             "; the capture saw "
                                             (pr-str (mapv registry/definition-id definitions)))
                                        (error/envelope :invalid-definition
                                                        {:dsp/definition definition
                                                         :captured (mapv registry/definition-id definitions)})
                                        error)))))]
      {:definition value
       :definitions (into (into {} (map (juxt registry/definition-id identity)) definitions)
                          (source-constants context))})))
