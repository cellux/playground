(ns omkamra.dsp.capture
  "Portable reads of `dsp/defn`, `dsp/fn`, `dsp/defstruct` and `dsp/def` forms
  into descriptors.

  The JVM macros in `omkamra.dsp` and the browser's SCI macros (P13d, D82) both
  `dsp/defn`-capture here, so a definition reads the same in either world. What
  differs between them is only the definition site: this namespace never asks the
  ambient namespace anything. A caller supplies the source location (file, line,
  column, namespace) and the resolved name maps — `aliases`, `{alias ns}`, and
  `refers`, `{name qualified-id}`, both already minus `clojure.core` — so the JVM
  macro can read Clojure's namespaces and the SCI macro can read SCI's.

  Everything here is data in and data out: a capture returns a descriptor map,
  never a form. The macro that wraps it in a `def` is the host's own, which is
  what keeps a ClojureScript-compiled capture usable from an SCI macro whose
  expansion is Clojure."
  (:require [clojure.string :as str]
            [omkamra.dsp.error :as error]
            [omkamra.dsp.literals :as literals]
            [omkamra.dsp.source-reader :as source-reader]))

(defn valid-definition-name?
  [name]
  (and (symbol? name)
       (not (str/blank? (clojure.core/name name)))))

(defn source-of
  "The source location of a macro's `&form`, with the definition namespace.

  `:line` and `:column` come from the reader; the namespace is the name the
  caller passes. `:file` deliberately does not: Clojure's reader does not stamp a
  form with one and ClojureScript's does, and a descriptor that identified itself
  differently in each world would not be comparable — which is exactly what
  linking a library definition the page compiled revealed. A namespace and a
  position name a definition well enough; a front end that knows a file can layer
  it on beside the descriptor rather than inside it."
  [form ns-name]
  (let [m (meta form)
        ;; A browser re-reads printed forms, so its reader's own `:line` is not
        ;; the original one; the original travels under its own key (D91).
        line (or (get m source-reader/source-line-key) (:line m))
        column (or (get m source-reader/source-column-key) (:column m))]
    (cond-> {:namespace ns-name}
      (some? line) (assoc :line line)
      (some? column) (assoc :column column))))

(defn fail
  [message source form path data]
  (error/fail message
              :invalid-definition
              (merge {:dsp/source source
                      :dsp/path path
                      :dsp/form form}
                     data)))

(defn reference-symbols
  "Every symbol that appears in head position of a form, as a set.

  This is the set of names a body might resolve through an alias or a refer; the
  `:resolution` snapshot keeps only the ones it actually uses."
  [forms]
  (letfn [(walk [form]
            (cond
              (seq? form)
              (concat (when (symbol? (first form)) [(first form)])
                      ;; `update-field!`'s function argument is a callable head
                      ;; even though it does not stand in call position, so it
                      ;; needs the same alias/refer snapshot a call head does.
                      (when (and (= 'update-field! (first form))
                                 (symbol? (nth form 3 nil)))
                        [(nth form 3)])
                      (mapcat walk (rest form)))
              (coll? form) (mapcat walk form)
              :else []))]
    (set (mapcat walk forms))))

(defn- binding-names
  "The names a `let`/`dotimes` binding pattern binds, destructuring included."
  [pattern]
  (cond
    (symbol? pattern) (if (= '& pattern) [] [pattern])
    (vector? pattern) (mapcat binding-names (remove #{'&} pattern))
    (map? pattern) (mapcat (fn [[key value]]
                             (if (= :or key) [] (binding-names value)))
                           pattern)
    :else []))

(defn value-symbols
  "Symbols `forms` name in a *value* position, outside lexical bindings.

  A call head is a function name, not a constant, so it is not collected; a
  `let`, `dotimes`, or `with-buffers` binding is scoped to its body, and
  `update-field!`'s callable `f` is left for the linker's callable-head handling.
  `seeds` are the names bound everywhere a definition runs (its parameters and
  the names of its state).

  This is the set a front end resolves against the caller's namespace to find
  the ordinary `def` constants a body may read (`§3.5`): a name that resolves is
  a constant dependency, and one that does not is left a bare symbol so lowering
  still reports an unknown local (DSP-T8)."
  [seeds forms]
  (let [seeds (set (map (fn [s] (if (symbol? s) s (:name s))) seeds))]
    (letfn [(walk [form scope]
              (cond
                (symbol? form) (if (contains? scope form) #{} #{form})

                (seq? form)
                (let [head (first form)]
                  (cond
                    (and (= 'let head) (vector? (second form)))
                    (let [[_ bindings & body] form
                          [out scope]
                          (reduce (fn [[out scope] [pattern init]]
                                    [(into out (walk init scope))
                                     (into scope (binding-names pattern))])
                                  [#{} scope]
                                  (partition 2 bindings))]
                      (reduce (fn [out form] (into out (walk form scope)))
                              out body))

                    (and (= 'dotimes head)
                         (vector? (second form))
                         (= 2 (count (second form))))
                    (let [[_ [index count] & body] form
                          scope (into scope (binding-names index))]
                      (into (walk count scope)
                            (mapcat (fn [form] (walk form scope)) body)))

                    (and (= 'with-buffers head) (symbol? (second form)))
                    (let [scope (conj scope (second form))]
                      (reduce (fn [out child] (into out (walk child scope)))
                              #{} form))

                    ;; `update-field!`'s 4th element is its callable `f`, not a
                    ;; value; everything else is a value position.
                    (and (= 'update-field! head) (>= (count form) 4))
                    (reduce (fn [out [index child]]
                              (if (or (zero? index) (= 3 index))
                                out
                                (into out (walk child scope))))
                            #{}
                            (map-indexed vector form))

                    ;; Every other seq: the head is a call, the rest is values.
                    :else
                    (reduce (fn [out [index child]]
                              (if (and (zero? index) (symbol? child))
                                out
                                (into out (walk child scope))))
                            #{}
                            (map-indexed vector form))))

                (vector? form)
                (reduce (fn [out child] (into out (walk child scope))) #{} form)

                (map? form)
                (reduce (fn [out [key value]]
                          (-> out (into (walk key scope)) (into (walk value scope))))
                        #{} form)

                (set? form)
                (reduce (fn [out child] (into out (walk child scope))) #{} form)

                :else #{}))]
      (reduce (fn [out form] (into out (walk form seeds))) #{} forms))))

(defn constant-entry
  "Box an ordinary `def` value as the constant dependency a descriptor carries.

  A scalar becomes `{:dsp/kind :constant :type :int|:float|:boolean :value v}`,
  which the linker validates and substitutes as a typed literal. A non-scalar
  keeps its value with no `:type`, so the linker can refuse it by the reference's
  own name rather than the capture doing so without one."
  [value-or-var]
  (let [value #?(:clj (if (var? value-or-var) (deref value-or-var) value-or-var)
                 :cljs value-or-var)]
    (cond
      ;; `#dsp/float 0.5` reads to its box, and a `def` of one holds the box.
      (literals/float-literal? value)
      {:dsp/kind :constant :type :float
       :value (double (literals/float-literal-value value))}

      ;; Any integer is an intended `:int`; the linker range-checks it, so an
      ;; out-of-range `def` is refused by name and range rather than sliding
      ;; into the "not a scalar" case.
      (integer? value)
      {:dsp/kind :constant :type :int :value value}

      (and (number? value) (not (integer? value)))
      {:dsp/kind :constant :type :float :value (double value)}

      (boolean? value)
      {:dsp/kind :constant :type :boolean :value value}

      :else
      {:dsp/kind :constant :value value})))

(defn reference-candidates
  "Every symbol appearing anywhere in `forms`, head position or not.

  `reference-symbols` reads call heads; a `:struct` name and a struct-typed
  `:return-type` are bare references instead, so the resolution snapshot needs a
  collector that sees them (N1)."
  [forms]
  (letfn [(walk [form]
            (cond
              (symbol? form) [form]
              (seq? form) (mapcat walk form)
              (coll? form) (mapcat walk form)
              :else []))]
    (set (mapcat walk forms))))

(defn referenced-aliases
  "Only the aliases `references` names, as `{alias namespace}`."
  [references aliases]
  (into {}
        (keep (fn [reference]
                (when-let [alias (some-> reference namespace symbol)]
                  (when-let [target (get aliases alias)]
                    [alias target]))))
        references))

(defn referenced-refers
  "Only the unqualified refers `references` names, as `{name qualified-id}`."
  [references refers]
  (into {}
        (keep (fn [reference]
                (when (nil? (namespace reference))
                  (when-let [qualified (get refers reference)]
                    [reference qualified]))))
        references))

(defn resolution
  "The `:resolution` snapshot a body carries: the aliases and refers it uses."
  [references aliases refers]
  {:aliases (referenced-aliases references aliases)
   :refers (referenced-refers references refers)})

(defn box-state-literals
  "Box the float literals of every `:next` state transition, and of nothing else
  in the state declaration: an `:init` is a declared value, typed by the slot it
  initializes (`descriptor/normalize-initializer` coerces it from the declared
  type), and needs no box.

  `source-reader/box-entry` recovers a literal's type from the state map's own
  source text when it carries one (the SCI path) and from the host value
  otherwise (the JVM macro path), so this is one of the two places the worlds
  diverge, and only the SCI path ever sees a text."
  [states]
  (when states
    (mapv (fn [state]
            (source-reader/box-entry state :next))
          states)))

(defn param-name
  "The name of a parameter: a bare symbol, or the `:name` of a typed declaration."
  [param]
  (if (symbol? param) param (:name param)))

(defn valid-param?
  "A parameter is a bare symbol (a `:float`) or a map naming a typed one."
  [param]
  (or (symbol? param) (and (map? param) (symbol? (:name param)))))

(defn struct-reference-symbol
  "The struct symbol a `:struct` declaration names: `s`, or `[s]` for an array.

  A `dsp/defstruct` field and a record/record-array parameter (`§3.2`) both spell
  the reference this way, so one reader serves both."
  [value]
  (cond
    (symbol? value) value
    (and (vector? value) (= 1 (count value)) (symbol? (first value)))
    (first value)
    :else nil))

(defn- constant-candidates
  "The value-position symbols a `:state`/`:body` declaration may read as ordinary
  `def` constants: the body, every `:next`, and the `:init`/`:size` fields."
  [params states body]
  (let [seeds (concat (map param-name params) (map :name states))]
    (into (value-symbols seeds body)
          (mapcat (fn [state]
                    (concat (value-symbols seeds [(:init state)])
                            (value-symbols seeds [(:size state)])
                            (value-symbols seeds [(:next state)]))))
          states)))

(defn- field-tree-struct-references
  "The `:struct` reference symbols anywhere in a struct field tree.

  A field is a bare field descriptor or a nested record (`:fields`); both may
  name another `dsp/defstruct`, so the walk is recursive."
  [fields]
  (into []
        (mapcat (fn [field]
                  (concat (when-let [reference (:struct field)] [reference])
                          (when (contains? field :fields)
                            (field-tree-struct-references (:fields field))))))
        fields))

(defn- field-tree-value-symbols
  "The value-position symbols a struct field tree may read as constants: each leaf
  field's `:init`/`:size`, never a field name or a `:struct` reference."
  [fields]
  (into #{}
        (mapcat (fn [field]
                  (if (contains? field :fields)
                    (field-tree-value-symbols (:fields field))
                    (into (value-symbols [] [(:init field)])
                          (value-symbols [] [(:size field)])))))
        fields))

(def ^:private macro-expansion-limit
  "The deepest one macro site may expand before the front end refuses it. A
  macro that expands to itself, or a cycle of them, would otherwise recurse until
  the stack runs out."
  64)

(defn macroexpand-forms
  "Expand the user macros `forms` call, scope-aware and bounded (`§3.7`).

  `language-symbol?` says whether a *name* is one the language owns and must
  never be expanded, and `macroexpand-step` is the front end's one-step expander:
  it returns `form` unchanged when the head is not a macro. A `let`, `dotimes`, or
  `with-buffers` binding is scoped to its body; `seeds` (the parameters and state
  names) are in scope everywhere. An expansion chain longer than the limit fails
  the definition rather than recursing forever.

  A qualified spelling of a language name (`clojure.core/when`, `user/int->float`)
  is the same form: the language owns a form by name, so a syntax-quoted template
  is normalized to the bare symbol the linker and lowering know."
  [seeds language-symbol? macroexpand-step forms source container]
  (let [seeds (set (map (fn [s] (if (symbol? s) s (:name s))) seeds))]
    (letfn [(bare-language-symbol
              ;; A syntax-quoted template names the language's own forms with a
              ;; namespace: `clojure.core/when`, `clojure.core/+` for a name
              ;; `clojure.core` happens to hold, and the template's *own*
              ;; namespace for a name only the language defines
              ;; (`user/int->float`). The language owns a form by its **name**,
              ;; so any qualified spelling of one — a syntax-quote artifact, in
              ;; practice — is normalized back to the bare symbol the linker and
              ;; lowering know (`§3.7`). A qualified name the language does not
              ;; own (a library helper, `dsp/call`) is left alone.
              [x]
              (when (symbol? x)
                (let [bare (symbol (name x))]
                  (when (language-symbol? bare) bare))))

            (expand [scope form depth]
              (cond
                (seq? form)
                (let [head (first form)]
                  (if (and (symbol? head)
                           (not (contains? scope head))
                           (nil? (bare-language-symbol head)))
                    (let [expanded (macroexpand-step form)]
                      (if (= expanded form)
                        (expand-seq scope form depth)
                        (if (< depth macro-expansion-limit)
                          (expand scope expanded (inc depth))
                          (fail "DSP macro expansion did not terminate"
                                source container [:body]
                                {:form form :limit macro-expansion-limit}))))
                    (expand-seq scope form depth)))

                (symbol? form)
                (or (bare-language-symbol form) form)

                (vector? form) (mapv #(expand scope % depth) form)

                (map? form)
                (into (empty form)
                      (map (fn [[key value]]
                             [(expand scope key depth) (expand scope value depth)]))
                      form)

                (set? form) (into #{} (map #(expand scope % depth)) form)

                :else form))

            (expand-seq [scope form depth]
              (let [head (first form)]
                (cond
                  (and (= 'let head) (vector? (second form)))
                  (let [[_ bindings & body] form
                        [bindings scope]
                        (reduce (fn [[out scope] [pattern init]]
                                  [(conj out pattern (expand scope init depth))
                                   (into scope (binding-names pattern))])
                                [[] scope]
                                (partition 2 bindings))]
                    (list* 'let bindings (map #(expand scope % depth) body)))

                  (and (= 'dotimes head)
                       (vector? (second form))
                       (= 2 (count (second form))))
                  (let [[_ [index count] & body] form
                        count (expand scope count depth)
                        scope (into scope (binding-names index))]
                    (list* 'dotimes [index count]
                           (map #(expand scope % depth) body)))

                  (and (= 'with-buffers head) (symbol? (second form)))
                  (let [scope (conj scope (second form))]
                    (apply list (map #(expand scope % depth) form)))

                  :else (apply list (map #(expand scope % depth) form)))))]
      (mapv #(expand seeds % 0) forms))))

(defn capture-function
  "Build a `:function` descriptor from `dsp/defn`/`dsp/fn` arguments.

  `label` names the form for diagnostics, `name` is the definition's name (or a
  generated one for an anonymous `dsp/fn`), `form` is the macro's `&form` for the
  source location, `ns-name` the defining namespace, and `aliases`/`refers` the
  definition site's resolved names (minus `clojure.core`).

  `options` carries the front end's macro machinery: `:language-symbol?` and
  `:macroexpand-step`. A caller that passes neither gets no expansion, which is
  what a descriptor built directly (a transformer, a test) needs."
  ([label name form ns-name aliases refers args]
   (capture-function label name form ns-name aliases refers args {}))
  ([label name form ns-name aliases refers args options]
   (let [source (source-of form ns-name)
         [doc args] (if (string? (first args))
                      [(first args) (next args)]
                      [nil args])
        ;; The optional options map precedes the params vector (N7):
        ;; `name doc? opts-map? [params] body…`. A typed parameter travels
        ;; inside the vector as `{:name x :type :int}`; a bare symbol is
        ;; `:float`.
         [spec args] (if (map? (first args))
                       [(first args) (next args)]
                       [{} args])
         [params & body] args
        ;; A callee asks to be copied into its call sites rather than called,
        ;; with `^:inline` metadata (on the name for `dsp/defn`, on the form for
        ;; `dsp/fn`) or an `:inline true` spec key (D47).
         inline? (boolean (or (:inline spec)
                              (:inline (meta name))
                              (:inline (meta form))))
        ;; A callee compiled against the entry's arena rather than a private
        ;; partition (Ext 3): it reads/writes the process's declared state by
        ;; name, so the call site passes base zero.
         process-scoped? (boolean (or (:process-scoped spec)
                                      (:process-scoped (meta name))
                                      (:process-scoped (meta form))))]
     (when (contains? spec :params)
       (fail (str label " takes its parameters as a vector after the options map")
             source form [:params] {:name name}))
     (when-not (vector? params)
       (fail (str label " params must be a vector")
             source form [:params] {:name name :params params}))
     (when-not (every? valid-param? params)
       (fail (str label " parameters must be symbols or maps with a :name")
             source form [:params] {:name name :params params}))
     (when-not (= (count params)
                  (count (set (map param-name params))))
       (fail (str label " parameter names must be unique")
             source form [:params] {:name name :params params}))
     (when-not (pos? (count body))
       (fail (str label " requires at least one body expression")
             source form [:body] {:name name :body body}))
     (when (contains? spec :dependencies)
       (fail (str label " infers dependencies from ordinary DSP calls")
             source form [:dependencies] {:name name}))
     (let [language-symbol? (:language-symbol? options (fn [_] false))
           macroexpand-step (:macroexpand-step options (fn [f] f))
          ;; Box floats *first*, on the unexpanded forms, so a macro's float
          ;; argument arrives already carrying `#dsp/float` — the ordering that
          ;; keeps `box-body` from re-reading unexpanded macro text (`§3.7`).
           boxed (source-reader/box-body form body)
           boxed-state (box-state-literals (:state spec))
           seeds (concat params (map :name boxed-state))
           expand1 (fn [form]
                     (first (macroexpand-forms seeds language-symbol? macroexpand-step
                                               [form] source form)))
          ;; A macro's own output may contain a bare float the host read as a
          ;; `Double`; box it so the expansion types like hand-written source.
           expanded (mapv (fn [form] (literals/box-float-literals (expand1 form))) boxed)
           state (mapv (fn [state]
                         (if (some? (:next state))
                           (update state :next
                                   #(literals/box-float-literals (expand1 %)))
                           state))
                       boxed-state)
          ;; The ordinary `def` values this definition reads in value position
          ;; (`§3.5`); the front end resolves them against the caller's
          ;; namespace into `:dsp/dependencies` constant entries.
           value-symbols (constant-candidates params state expanded)
           struct-references (concat (keep :struct state)
                                     (keep #(struct-reference-symbol (:struct %)) params)
                                     (keep :struct (get-in spec [:process :data]))
                                     [(when-not (contains? #{:float :int :boolean :void}
                                                           (:return-type spec))
                                        (:return-type spec))])
           references (into (into (reference-symbols (concat expanded (keep :next state)))
                                  value-symbols)
                            (reference-candidates struct-references))]
       (cond-> {:dsp/kind :function
                :name name
                :params params
                :return-type (or (:return-type spec) :float)
                :state state
               ;; Like `clojure.core/defn`, several body forms are an implicit
               ;; `(do ...)`. A single form is left exactly as written, so a
               ;; captured descriptor's `[:body 0]` is still the author's form.
                :body (if (= 1 (count expanded)) expanded [(cons 'do expanded)])
                :source source
                :dsp/value-symbols value-symbols
                :resolution (resolution references aliases refers)}
         (some? doc) (assoc :doc doc)
         inline? (assoc :inline true)
         process-scoped? (assoc :process-scoped true)
         (contains? spec :process)
         (assoc :process (:process spec))
         (contains? spec :options)
         (assoc :options (:options spec)))))))

(defn capture-struct
  "Build a `:struct` descriptor from `dsp/defstruct` arguments.

  The shape is `name doc? opts-map? [fields]` (N7), so the options map precedes
  the field vector. Each field is a bare symbol (a `:float` with `0.0` init) or a
  `{:name … :type … :init …}` map; a field may also name another `dsp/defstruct`
  with `:struct` or nest an inline record with `:fields`.

  `aliases`/`refers` are the definition site's resolved names, the same maps
  `capture-function` takes, so a nested `:struct` reference or a `def` constant
  resolves through the defining namespace (`§3.1`)."
  [name form ns-name aliases refers args]
  (let [source (source-of form ns-name)
        [doc args] (if (string? (first args))
                     [(first args) (next args)]
                     [nil args])
        [options args] (if (map? (first args))
                         [(first args) (next args)]
                         [{} args])
        [fields extra] args]
    (when-not (vector? fields)
      (fail "dsp/defstruct requires a vector of field definitions"
            source form [:params] {:params fields}))
    (when (seq extra)
      (fail "dsp/defstruct takes a field vector and one optional options map"
            source form [:body] {:body extra}))
    (when (contains? options :fields)
      (fail "dsp/defstruct takes its fields as a vector, not an :fields option"
            source form [:fields] {:name name}))
    (let [fields (mapv (fn [field]
                         (if (symbol? field)
                           {:name field :type :float :init 0.0}
                           field))
                       fields)
          ;; A struct field's `:init`/`:size` may name a constant, and a field may
          ;; name a nested struct; the linker substitutes the one and resolves
          ;; the other once the struct carries a `:resolution` snapshot (§3.1).
          value-symbols (field-tree-value-symbols fields)
          references (into (reference-candidates
                            (concat (field-tree-struct-references fields) fields))
                           value-symbols)]
      (merge (cond-> {:dsp/kind :struct
                      :name name
                      :fields fields
                      :source source
                      :dsp/value-symbols value-symbols
                      :resolution (resolution references aliases refers)}
               doc (assoc :doc doc))
             options))))

;;
;; The definition *site*: the namespace a captured reference resolves through.
;;
;; On the JVM this is the ambient `*ns*`; under ClojureScript macroexpansion it
;; is the caller's namespace analysis in `&env` (`:ns`), whose
;; `:requires`/`:uses` carry the `:as`/`:refer` mappings a static `.cljs`/`.cljc`
;; definition needs (`N1`). It lives here, beside the capture that consumes it, so
;; `omkamra.dsp` and the lightweight `omkamra.dsp.layout` compute a struct's
;; resolution the same way (`§3.9`).

#?(:clj
   (clojure.core/defn- var-symbol
     [v]
     (symbol (str (-> v meta :ns ns-name)) (str (-> v meta :name)))))

#?(:clj
   (clojure.core/defn- macro-aliases
     [ns]
     (into {}
           (map (clojure.core/fn [[alias target]] [alias (ns-name target)]))
           (ns-aliases ns))))

#?(:clj
   (clojure.core/defn- macro-refers
     [ns]
     (into {}
           (keep (clojure.core/fn [[reference v]]
                   (let [target-ns (-> v meta :ns ns-name)]
                     (when-not (= 'clojure.core target-ns)
                       [reference (var-symbol v)]))))
           (ns-refers ns))))

(defn cljs-capture-site
  "The definition site's namespace, aliases and refers, from a ClojureScript
  analyzer namespace map. `omkamra.dsp.cljc` does not require `cljs.*`; it reads
  the maps the analyzer already built, and so does this."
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

#?(:clj
   (defn capture-site
     "The definition site's namespace, aliases and refers: the ClojureScript
  analyzer's `&env` when present, otherwise the JVM's own `*ns*`."
     [env]
     (if-let [ns-map (:ns env)]
       (cljs-capture-site ns-map)
       [(ns-name *ns*) (macro-aliases *ns*) (macro-refers *ns*)])))

(defn carried-definitions
  "Collect the definitions reachable from `entries` through `:dsp/dependencies`.

  A call-emitting transformer returns a definition whose body calls the original,
  which for an anonymous `dsp/fn` value has no Var to resolve. The transformer
  records the original in `:dsp/dependencies`; here those become supplied
  definitions, transitively, so a chain of transforms links.

  `value-of` unwraps an entry to its definition value: the JVM's is `deref` of a
  Var, the browser's is the value itself (P13d).

  Only values that *are* definitions — a Var on the JVM, a descriptor map in
  either world — become supplied definitions. A symbol-valued dependency names a
  definition the resolver looks up instead (a served payload replaces a JVM Var
  with its symbol), so it is left for the linker rather than mistaken for a
  descriptor."
  [value-of entries]
  (loop [pending (vec entries)
         found {}]
    (if (empty? pending)
      found
      (let [entry (peek pending)
            value (value-of entry)
            dependencies (when (map? value) (:dsp/dependencies value))
            fresh (when (map? dependencies)
                    (reduce-kv (fn [m id dependency]
                                 (if (and (not (contains? found id))
                                          (or (map? dependency) (var? dependency)))
                                   (assoc m id dependency)
                                   m))
                               {}
                               dependencies))]
        (recur (into (pop pending) (vals fresh))
               (merge found fresh))))))
