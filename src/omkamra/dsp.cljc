(ns omkamra.dsp
  "A small C-like DSP language embedded in Clojure data, in one namespace for
  both worlds.

  Definitions are data: `dsp/defn`/`dsp/fn`/`dsp/defstruct`/`dsp/def` capture a
  descriptor without running its body, so the JVM and a browser compile the same
  value. The JVM's own reader and macros are the capture front end; SCI is the
  source-string front end, shared by both worlds. `dsp/compile` is each world's
  face of `omkamra.dsp.source/compile`: the JVM supplies `compiler/compile-target`'s
  `:jvm` method. A browser has no runtime namespace resolution to look a call up
  in (T7), so a static definition reaches its calls through `:dsp/dependencies`
  and a source string or symbol-based description through supplied
  `:definitions`/`:namespaces`; there is no empty fallback resolver to duplicate.

  This is a `.cljc` namespace with self-requiring macros: a ClojureScript caller
  needs only `(:require [omkamra.dsp :as dsp])`, and the definition forms arrive
  as macros. The macro half is compiled by the JVM reader; the lifecycle half is
  shared, re-exported from `omkamra.dsp.instance` so `dsp/process!` is the same
  function on both sides."
  (:refer-clojure :exclude #?(:clj [compile defn defstruct fn reset!]
                              :cljs [reset!]))
  (:require [omkamra.dsp.debug :as debug]
            ;; Required in both worlds though its direct uses are in the macro
            ;; half: `dsp/def`'s ClojureScript expansion names
            ;; `omkamra.dsp.error/fail`, which the browser compiler must resolve.
            #_{:clj-kondo/ignore [:unused-namespace]}
            [omkamra.dsp.error :as error]
            [omkamra.dsp.capture :as capture]
            [omkamra.dsp.instance :as instance]
            [omkamra.dsp.readers]
            [omkamra.dsp.source :as source]
            ;; The compiler, linker, and JVM backend are the *macro* half's
            ;; dependencies: a ClojureScript runtime names `compile`/`link`
            ;; through `source`, and the macros run on the JVM.
            #?(:clj [omkamra.dsp.compiler :as compiler])
            #?(:clj [omkamra.dsp.linker :as linker])
            #?(:clj [omkamra.dsp.targets.jvm :as jvm]))
  #?(:clj (:require [omkamra.dsp.re-export :refer [defalias]])
     :cljs (:require-macros [omkamra.dsp])))

;; The reading of a definition form is portable and lives in `omkamra.dsp.capture`
;; (P13d, D82); what stays here is the JVM's half of the definition site — the
;; Clojure namespace an alias or a refer must be resolved through.

#?(:clj
   (do
     (clojure.core/defn- macro-source
       [form]
       (capture/source-of form (ns-name *ns*)))

     (clojure.core/defn- var-symbol
       [v]
       (symbol (str (-> v meta :ns ns-name)) (str (-> v meta :name))))

     (clojure.core/defn- macro-aliases
       [ns]
       (into {} (map (clojure.core/fn [[alias target]] [alias (ns-name target)])) (ns-aliases ns)))

     (clojure.core/defn- macro-refers
       [ns]
       (into {}
             (keep (clojure.core/fn [[reference v]]
                     (let [target-ns (-> v meta :ns ns-name)]
                       (when-not (= 'clojure.core target-ns)
                         [reference (var-symbol v)]))))
             (ns-refers ns)))

;; Under ClojureScript macroexpansion the definition site is not the JVM's
;; `*ns*`: the ClojureScript compiler passes the caller's namespace analysis in
;; `&env` (`:ns`), whose `:requires`/`:uses` carry the `:as`/`:refer` mappings a
;; static `.cljs`/`.cljc` definition needs (N1). `dsp.cljc` does not require
;; `cljs.*`; it reads the maps the analyzer already built.

     (clojure.core/defn- cljs-capture-site
       [ns-map]
       (let [aliases (into {}
                           (remove (clojure.core/fn [[alias target]]
                                     (or (= alias target)
                                         (not (symbol? target)))))
                           (:requires ns-map))
             refers (into {}
                          (keep (clojure.core/fn [[reference lib]]
                                  (when (and (symbol? reference)
                                             (symbol? lib)
                                             (not (contains? #{'cljs.core 'clojure.core} lib)))
                                    [reference (symbol (str lib) (str reference))])))
                          (:uses ns-map))]
         [(:name ns-map) aliases refers]))

     (clojure.core/defn- capture-site
       "The definition site's namespace, aliases and refers: the ClojureScript
  analyzer's `&env` when present, otherwise the JVM's own `*ns*`."
       [env]
       (if-let [ns-map (:ns env)]
         (cljs-capture-site ns-map)
         [(ns-name *ns*) (macro-aliases *ns*) (macro-refers *ns*)]))

     (clojure.core/defn- cljs-value-symbol?
       "Whether the ClojureScript analyzer's namespace map knows `sym`.

  An unqualified name must be a namespace `def` or a `:use`; a qualified one
  must be reached through a required alias or a required namespace. It is a
  *reference the analyzer has seen*, which is what keeps a typo from becoming a
  host resolve error instead of DSP's own diagnostic."
       [ns-map sym]
       (let [defs (set (keys (:defs ns-map)))
             uses (set (keys (:uses ns-map)))
             aliases (set (keys (:requires ns-map)))
             namespaces (set (vals (:requires ns-map)))]
         (if-let [prefix (namespace sym)]
           (let [prefix (symbol prefix)]
             (or (contains? aliases prefix)
                 (contains? namespaces prefix)))
           (or (contains? defs sym) (contains? uses sym)))))

     (clojure.core/defn- resolved-constant
       "The form an ordinary `def` value-position symbol contributes to the
  definition's `:dsp/dependencies`, or nil.

  On the JVM the value is read now and baked as a `{:dsp/kind :constant …}`
  map; a symbol that does not resolve is left a bare reference, so lowering
  still reports DSP's unknown-local diagnostic rather than the host reader
  reporting an unbound symbol (DSP-T8). In ClojureScript the value lives in the
  browser, so the expansion emits `(omkamra.dsp/constant-entry sym)`: the
  analyzer's `&env` says whether the symbol resolves, and the value is read
  when the definition's namespace loads. A language symbol is the language's
  own and is never a constant."
       [env sym]
       (when-not (contains? linker/language-symbols sym)
         (if-let [ns-map (:ns env)]
           (when (cljs-value-symbol? ns-map sym)
             (list 'omkamra.dsp/constant-entry sym))
           (let [v (ns-resolve *ns* sym)]
             (when (and (var? v)
                        (not= 'clojure.core (some-> v meta :ns ns-name)))
               (capture/constant-entry v))))))

     (clojure.core/defn- constant-dependencies
       "The `{id dependency-form}` ordinary-`def` constants a definition reads."
       [env descriptor]
       (into (array-map)
             (keep (clojure.core/fn [sym]
                     (when-let [dependency (resolved-constant env sym)]
                       [(linker/qualified-reference descriptor sym) dependency])))
             (sort-by str (:dsp/value-symbols descriptor))))

     (clojure.core/defn- macro-language-symbol?
       "Whether `symbol` is a form the DSP language owns, which a user macro may
  never replace (`§3.7`)."
       [symbol]
       (contains? linker/language-symbols symbol))

     (clojure.core/defn- cljs-macro-var
       "The ClojureScript macro Var `head` names at the definition site, or nil.

  A macro is resolved through `:require-macros`/`:use-macros` (or, for a
  self-required `.cljc`, its own namespace) — never through `:requires` alone,
  where a *function* of the same name lives. The macro namespace is a JVM
  namespace, so `ns-resolve` finds the macro the ClojureScript compiler will
  call."
       [ns-map head]
       (let [name (if (namespace head) (symbol (clojure.core/name head)) head)
             target (if-let [prefix (namespace head)]
                      (let [prefix (symbol prefix)]
                        (or (get (:require-macros ns-map) prefix)
                            (get (:requires ns-map) prefix)
                            (when (= prefix (:name ns-map)) (:name ns-map))))
                      (or (get (:use-macros ns-map) head)
                          (:name ns-map)))]
         (when (and target (find-ns target))
           (ns-resolve target name))))

     (clojure.core/defn- macroexpand-step
       "One step of user macroexpansion at the definition site, or `form`
  unchanged.

  On the JVM the macro is a Var in the caller's namespace; under ClojureScript
  macroexpansion it is found through the analyzer's `&env` (`cljs-macro-var`).
  Either way it is invoked with the definition site's `&env`, exactly as the
  compiler would."
       [env form]
       (let [head (first form)
             v (when (symbol? head)
                 (if-let [ns-map (:ns env)]
                   (cljs-macro-var ns-map head)
                   (ns-resolve *ns* head)))]
         (if (and (var? v) (:macro (meta v)))
           (apply @v form env (rest form))
           form)))

     (clojure.core/defn- capture-options
       "The macro machinery a `dsp/defn`/`dsp/fn` capture hands `capture`."
       [env]
       {:language-symbol? macro-language-symbol?
        :macroexpand-step (clojure.core/fn [form] (macroexpand-step env form))})

     (clojure.core/defn- capture-definition-form
       "The macro's expansion for a captured definition: its quoted descriptor, or —
  when it references external definitions or `def` constants — one that names
  them in `:dsp/dependencies`.

  On the JVM each function reference is a Var (`#'sym`), so redefining a callee
  is seen live. In ClojureScript it is the namespace-qualified variable itself,
  which is also what makes the compiler include the namespace and report a
  missing require or a misspelling. A constant is a `{:dsp/kind :constant …}`
  map, which is plain data and survives `capture/carried-definitions` in either
  world (§3.5)."
       [env descriptor]
       (let [dependencies (linker/external-dependencies descriptor)
             constants (constant-dependencies env descriptor)]
         (if (and (empty? dependencies) (empty? constants))
           (list 'quote descriptor)
           (let [cljs? (boolean (:ns env))
                 entries (into (array-map)
                               (map (clojure.core/fn [[id reference]]
                                      [(list 'quote id)
                                       (if cljs? reference (list 'var reference))]))
                               dependencies)
                 entries (into entries
                               (map (clojure.core/fn [[id entry]]
                                      [(list 'quote id) entry]))
                               constants)]
             (list 'assoc
                   (list 'quote descriptor)
                   :dsp/dependencies
                   entries)))))

     (clojure.core/defn- macro-fail
       [message form path data]
       (error/fail message
                   :invalid-definition
                   (merge {:dsp/source (macro-source form)
                           :dsp/path path
                           :dsp/form form}
                          data)))

     (clojure.core/defmacro defn
       "Capture a DSP function definition as a descriptor.

  The shorthand form is:

    (dsp/defn gain [sample amount] (* sample amount))

  As in `defn`, several body expressions are an implicit `(do ...)`:

    (dsp/defn stereo-cross [sample]
      (buffer-store :output 0 0 sample)
      (buffer-store :output 1 0 sample))

  An options map may precede the params vector (N7), for parameters that are not
  `:float` or for a non-default return type; typed parameters travel inside the
  vector as maps. **A definition returns `:float` unless it says otherwise** —
  a bare parameter is a float and so is a bare return — so an integer-valued
  body declares itself, and the refusal for one that does not arrives when a
  *caller* is compiled, naming the callee's own body (see `DSP-T7`):

    (dsp/defn gain
      {:return-type :float}
      [{:name sample :type :float}
       {:name amount :type :float}]
      (* sample amount))

  A definition asks to be **copied into its call sites** rather than called with
  `^:inline` on its name, or with `:inline true` in the descriptor. Inlining is
  the exception, not the default (D47), because a target may not be able to call:

    (dsp/defn ^:inline clamp01 [x] (max 0.0 (min 1.0 x)))

  Both forms capture source data; DSP bodies are never executed as ordinary
  Clojure expressions during definition or compilation."
       [name & args]
       (when-not (capture/valid-definition-name? name)
         (macro-fail "dsp/defn name must be a non-blank symbol"
                     &form [:name] {:name name}))
       (let [[ns-name aliases refers] (capture-site &env)]
         (list 'def name
               (capture-definition-form
                &env
                (capture/capture-function "dsp/defn" name &form ns-name
                                          aliases refers args
                                          (capture-options &env))))))

     (clojure.core/defmacro fn
       "Capture an anonymous DSP definition as a value.

  `dsp/fn` is to `dsp/defn` what `clojure.core/fn` is to `defn`: it captures the
  same descriptor but returns it as a value instead of binding a Var, so a
  definition composes with `->` and with transformers:

    (def voice
      (-> (dsp/fn [sample amount] {:process {:controls [{:name amount}]}}
            (* sample amount))
          (unison {:count 3})))

  The descriptor carries a generated internal name and the defining namespace's
  source, so it links directly; `dsp/def` replaces the name when the value is
  bound to a Var.

  As in `dsp/defn`, an anonymous definition asks to be copied into its call
  sites rather than called, with `:inline true` in its descriptor — or with
  `^:inline` on the whole form:

    (def clipper
      (-> (dsp/fn [sample] {:inline true} (max -1.0 (min 1.0 sample)))
          (unison {:count 3})))"
       [& args]
       (let [[ns-name aliases refers] (capture-site &env)]
         (capture-definition-form
          &env
          (capture/capture-function "dsp/fn" (gensym "dsp-fn-") &form ns-name
                                    aliases refers args
                                    (capture-options &env)))))

     (clojure.core/defmacro defstruct
       "Capture a DSP state-record shape as data bound to a Var.

  Like `dsp/defn`, the shape takes a name followed by a docstring and options map
  (both optional), then the field vector, whose definitions are embedded DSP data
  rather than executable Clojure:

    (dsp/defstruct biquad-state
      [x1 x2 y1 y2])                     ; shorthand: :float fields, 0.0

    (dsp/defstruct biquad-state
      {:constant true}                   ; optional options map
      [{:name x1 :type :float :init 0.0} ; explicit field descriptors
       {:name taps :fields [{:name a} {:name b}]}])

  A field may itself name another `dsp/defstruct`, so one shape composes
  another; the linker resolves the reference recursively using the declaring
  namespace and inlines the fields, refusing a cycle:

    (dsp/defstruct lfo-state [phase rate])

    (dsp/defstruct voice-state
      [{:name lfo :struct lfo-state}
       {:name gain :type :float :init 0.0}])

  A process state declaration references the Var with `{:name z :struct
  biquad-state}`; the linker resolves the reference using the declaring
  namespace and inlines the fields. The description is portable data so a
  browser compiler can read the same forms."
       [name & args]
       (when-not (capture/valid-definition-name? name)
         (macro-fail "dsp/defstruct name must be a non-blank symbol"
                     &form [:name] {:name name}))
       (let [[ns-name aliases refers] (capture-site &env)]
         (list 'def name
               (capture-definition-form
                &env
                (capture/capture-struct name &form ns-name aliases refers args)))))

     (clojure.core/defmacro def
       "Bind `name` to a DSP definition produced by a transformer.

  `dsp/defn` captures a definition from a source form; `dsp/def` takes an
  ordinary Clojure expression whose *value* is already a definition, so derived
  voices compose with `->`:

    (dsp/def unison-lead
      (-> lead-voice
          (unison {:count 3 :detune 15})))

  The Var holds the descriptor and is resolvable by the linker exactly like a
  `dsp/defn` Var. `:name` and `:source` are stamped here, so a transformer does
  not need to know where it is being defined."
       [name definition]
       (when-not (capture/valid-definition-name? name)
         (macro-fail "dsp/def name must be a non-blank symbol"
                     &form [:name] {:name name}))
       (let [[ns-name] (capture-site &env)
             source (capture/source-of &form ns-name)]
         `(~'def ~name
                 (let [definition# ~definition]
                   (when-not (and (map? definition#) (= :function (:dsp/kind definition#)))
                     (error/fail "dsp/def expects a DSP definition value"
                                 :invalid-definition
                                 {:dsp/definition '~name
                                  :definition definition#
                                  :dsp/source (quote ~source)}))
                   (assoc definition# :name '~name :source (quote ~source))))))))

(def constant-entry
  "Box an ordinary `def` value as the constant dependency a captured definition
  carries (`§3.5`).

  The ClojureScript expansion of `dsp/defn` reads the constant at run time, from
  the namespace that defined it, and cannot name `omkamra.dsp.capture` (a caller
  is not required to know it). This is the name it reaches through the namespace
  that owns the macro, which the caller must already require."
  capture/constant-entry)

;; The instance lifecycle is platform-neutral in shape but spelled differently:
;; the JVM re-exports the *same* Var through `defalias`, so `dsp/process!` keeps
;; the implementation's docstring and `:arglists`; a browser cannot re-export a
;; macro-free function that way and binds the value directly.

#?(:clj
   (clojure.core/defn link
     "Link a DSP descriptor or Var into a compilation unit.

  A linked unit resolves ordinary DSP calls using the defining namespace's
  Clojure alias/refer mappings. Anonymous descriptors can provide reachable
  definitions with `{:definitions {qualified-id descriptor-or-var}}`.

  A definition produced by a call-emitting transformer carries the definitions it
  calls in `:dsp/dependencies`; they are supplied here automatically, so a
  transform of an anonymous `dsp/fn` value links like one of a named voice."
     ([definition]
      (link definition {}))
     ([definition options]
      (source/link-definition definition (or options {}))))
   :cljs
   (defn link
     "Link a DSP descriptor into a compilation unit.

  The browser's face of `omkamra.dsp.source/link-definition`, mirroring the JVM
  facade. Anonymous descriptors can provide reachable definitions with
  `{:definitions {qualified-id descriptor}}`."
     ([definition]
      (link definition {}))
     ([definition options]
      (source/link-definition definition (or options {})))))

#?(:clj
   (clojure.core/defmethod compiler/compile-target :jvm
     [_target {:keys [entry lowered abi options]}]
     (jvm/compile-artifact (compiler/artifact-base :jvm entry lowered abi options))))

#?(:clj
   (clojure.core/defn compile
     "Compile a DSP definition — or a source string that defines one — for a target.

  This is the JVM world's face of `omkamra.dsp.source/compile`: it supplies the
  JVM backend, registered as `compiler/compile-target`'s `:jvm` method. It
  reaches a definition the same way it always has, through `link` and the JVM's
  own namespace lookup, and a source string through the same SCI front end the
  browser uses.

  The DSP library is *not* seeded by default (N1/R6d): a source string that
  calls it passes `:namespaces` (`omkamra.dsp.library-registry/library-bundle`,
  or the subset it needs). The facade stays free of the library registry, so a
  static-only JVM app that writes its DSP with the macros never loads it.

  The Wasm target returns WAT plus its linear-memory ABI; the browser-side WABT
  assembler turns that WAT into a binary module. The default `:entry` is
  `:function`, a scalar expression. Use `{:entry :process}` to compile the same
  definition as a block processor."
     ([definition]
      (compile definition {}))
     ([definition compile-options]
      (source/compile definition (or compile-options {}))))
   :cljs
   (defn compile
     "Compile a DSP definition — or a source string that defines one — for a target.

  `definition` is a descriptor the app captured with `dsp/defn` (or a linked
  unit), or a string of DSP forms. This is the browser world's face of
  `omkamra.dsp.source/compile`; there is no runtime namespace resolution to look
  a call up in (T7), so everything is the shared pipeline with the caller's
  `:definitions`/`:namespaces`.

  A static `dsp/defn` carries the definitions it calls in `:dsp/dependencies`
  (N1), so no manual map is needed for the app's own or the library's calls. A
  call the captured descriptor cannot carry — a symbol-based synth description,
  or a source string — supplies `:definitions`/`:namespaces` itself; the DSP
  library is not seeded by default. A source string resolves through SCI on this
  side."
     ([definition]
      (compile definition {}))
     ([definition options]
      (source/compile definition (or options {})))))

;; The instance lifecycle lives in `omkamra.dsp.instance` (P13d): the JVM host
;; drives an instance from its own body, and it should not have to load this
;; macro namespace — the definition forms, the SCI front end, the library
;; registry — to do it. What stays here is a re-export, not a wrapper, so
;; `dsp/process!` is the same function as `instance/process!`: one
;; implementation, one docstring, one `:arglists`, and a stack frame that names
;; `omkamra.dsp.instance`.

;; `defalias` lives in `omkamra.dsp.re-export` because the IR facade re-exports
;; through it too, and one macro with one docstring beats two copies. It is
;; JVM-only: a browser has no macro-free way to re-export a Var, so it binds the
;; value directly.

;; The JVM-only raw ABI `process-unchecked!` is *not* re-exported here (N16): it
;; is reachable through `omkamra.dsp.targets.jvm`, and the facade exposes the
;; same lifecycle vocabulary without it.

#?(:clj
   (do
     (defalias dump debug/dump)
     (defalias process-instance? instance/process-instance?)
     (defalias create-instance instance/create-instance)
     (defalias destroy! instance/destroy!)
     (defalias invoke instance/invoke)
     (defalias process! instance/process!)
     (defalias initialize! instance/initialize!)
     (defalias reset! instance/reset!)
     (defalias set-data! instance/set-data!)
     (defalias read-exported instance/read-exported))
   :cljs
   (do
     (def dump debug/dump)
     (def process-instance? instance/process-instance?)
     (def create-instance instance/create-instance)
     (def destroy! instance/destroy!)
     (def invoke instance/invoke)
     (def process! instance/process!)
     (def initialize! instance/initialize!)
     (def reset! instance/reset!)
     (def set-data! instance/set-data!)
     (def read-exported instance/read-exported)))
