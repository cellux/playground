(ns omkamra.dsp.source
  "The one entry point that compiles a DSP definition, however the caller has it
  (P13d).

  A caller either already has a definition — a descriptor, or on the JVM a Var —
  or has source text that defines one. `compile` takes both and returns the same
  artifact, so an app that writes its DSP in ordinary namespaces and an app that
  lets its users type DSP into an editor share one call, one artifact, and one
  sequencing layer above it.

  The two inputs differ only in the front end: a definition links and compiles,
  while a source string is first evaluated to a definition by SCI (P13d) and
  then compiled the same way. That evaluation is the one step with a security
  boundary, and SCI is the only evaluator. The JVM's own reader and macros are
  not a public option: they left the facade with `:evaluator :native` (N4).

  Linking resolves calls through `:resolve`, and a definition a call-emitting
  transformer carries in `:dsp/dependencies` is supplied automatically — the same
  behaviour `omkamra.dsp/link` has always had, now portable."
  (:refer-clojure :exclude [compile])
  (:require [omkamra.dsp.capture :as capture]
            [omkamra.dsp.compiler :as compiler]
            [omkamra.dsp.error :as error]
            [omkamra.dsp.linker :as linker]
            [omkamra.dsp.registry :as registry]
            ;; Shape and Shadow need a static require; the JVM resolves SCI on
            ;; first use, so a static-only app never loads the interpreter.
            #?(:cljs [omkamra.dsp.sci :as sci])))

#?(:clj
   (defn- evaluate-with-sci
     "Run SCI's evaluator, loading the interpreter the first time a source form
     is actually evaluated."
     [source options]
     ((requiring-resolve 'omkamra.dsp.sci/evaluate-source) source options))
   :cljs
   (defn- evaluate-with-sci
     [source options]
     (sci/evaluate-source source options)))

(def front-end-options
  "Options `compile` consumes itself; everything else is a compiler option."
  #{:resolve :definitions :namespaces :definition})

(defn- reject-evaluator!
  "The source front end is SCI, and only SCI. An explicit `:evaluator` is a
  request for a different evaluator, which no longer exists; reporting it as an
  unsupported option is clearer than letting it reach the compiler, where an
  unknown key would look like a malformed option map."
  [options]
  (when (contains? options :evaluator)
    (error/fail "DSP :evaluator is no longer supported; the front end is SCI"
                :unsupported-option
                {:dsp/path [:options :evaluator]
                 :dsp/form options
                 :option :evaluator
                 :actual (:evaluator options)})))

(defn- value-of
  [entry]
  (if (var? entry) @entry entry))

(defn- unit?
  [value]
  (= :compilation-unit (:dsp/kind value)))

(defn link-definition
  "Link `definition` into a compilation unit.

  Resolves ordinary calls through the caller's `:resolve` (or the JVM's own
  namespace lookup), and adds the definitions a call-emitting transformer
  recorded in `:dsp/dependencies` transitively."
  [definition options]
  ;; A namespace bundle's descriptor entries are merged into `:definitions` (N1):
  ;; the same injection exposes them to SCI's `require` and lets the linker
  ;; reach them.
  (let [supplied (merge (registry/bundle-definitions (:namespaces options))
                        (:definitions options))
        carried (capture/carried-definitions value-of (cons definition (vals supplied)))]
    (linker/link definition
                 (cond-> {:definitions (merge carried supplied)}
                   (:resolve options) (assoc :resolve (:resolve options))))))

(defmulti compile*
  "The `compile` dispatch, split out so the public function can reject the
  retired `:evaluator` option before dispatch."
  (fn [definition _options]
    (if (string? definition) :source :definition)))

(defn compile
  "Compile a DSP definition — or a source string that defines one — for a target.

  `definition` is a descriptor, a linked unit, a JVM Var, or a string of DSP
  forms. `options` carries the compiler's options (`:target`, `:entry`,
  `:precision`, `:channels`, …) plus the front end's:

  - `:definition` — which definition a source string defines, when it defines
    more than one;
  - `:resolve`    — the linker's resolver; defaults to the JVM's Var lookup;
  - `:definitions`— extra `{id descriptor}` the link may reach (a browser app's
    own definitions, since ClojureScript has no runtime namespace resolution);
  - `:namespaces` — a namespace bundle (or a sequence of them), `{ns-sym
    {entry-sym value}}`; a descriptor entry is exposed to SCI's `require` and
    merged into the linker's definitions, a host callable to `require` only (N1).

  A source string is evaluated with SCI; `:evaluator` is not an option (N4).

  Returns the target's artifact, the same shape `omkamra.dsp.compiler/compile`
  returns; how it is instantiated is the target's business."
  ([definition]
   (compile definition {}))
  ([definition options]
   (reject-evaluator! options)
   (compile* definition options)))

(defn evaluate
  "Evaluate a source string to a definition with SCI, the only front end.

  The JVM's own reader and macros are not reachable here (N4); harness code that
  needs them evaluates the text itself."
  [source options]
  (reject-evaluator! options)
  (evaluate-with-sci source options))

(defmethod compile* :definition
  [definition options]
  (let [options (or options {})
        unit (if (unit? definition)
               definition
               (link-definition definition options))]
    (compiler/compile unit (apply dissoc options front-end-options))))

(defmethod compile* :source
  [source options]
  (let [namespaces (:namespaces options)
        {:keys [definition definitions]} (evaluate source options)]
    ;; A source string's own definitions are not the only ones reachable: SCI
    ;; seeds `:namespaces` so the source may call them, and the linked unit needs
    ;; those same entries — functions and structs alike — as supplied
    ;; definitions (N1/R6b). The source's own definitions win a collision.
    (compile definition
             (update options :definitions
                     (fn [supplied]
                       (merge (registry/bundle-definitions namespaces)
                              supplied
                              definitions))))))
