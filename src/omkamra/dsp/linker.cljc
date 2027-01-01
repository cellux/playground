(ns omkamra.dsp.linker
  "Namespace-aware dependency linking for DSP descriptors.

  Linkers consume descriptor data; they never invoke referenced Vars. A linked
  unit contains every reachable definition in dependency-before-dependent
  order, and rewrites ordinary source calls to resolved `(dsp/call id ...)`
  forms for portable IR lowering."
  (:require [omkamra.dsp.builtins :as builtins]
            [omkamra.dsp.descriptor :as descriptor]
            [omkamra.dsp.error :as error]
            [omkamra.dsp.forms :as forms]
            [omkamra.dsp.layout :as layout]
            [omkamra.dsp.literals :as literals]
            [omkamra.dsp.numbers :as numbers]
            [omkamra.dsp.registry :as registry]))

(def language-symbols
  "Every symbol the linker treats as part of the language rather than as a call.

  Public because it is the authoritative list of what a definition may use
  without defining it, and because a vector suite that claims to cover *every*
  operator has to be checked against something that is not its own copy of the
  answer (P16). The structural forms and the operators are one set here because
  the linker only ever asks whether a symbol is one of them; a caller that needs
  the operators alone takes the difference against its own list of forms."
  (into '#{if let do set! while when cond case dotimes break continue
           buffer-load buffer-store
           data-load data-store data-length data-field data-field-set!
           with-buffers nth
           state-load state-store store-special array array-load array-store aget aset
           get-field set-field! update-field! copy-record! record-at
           int->float float->int
           + - * / = not= < <= > >= and or not
           bit-and bit-or bit-xor bit-not
           bit-shift-left bit-shift-right unsigned-bit-shift-right
           dsp/call}
        builtins/operators))

(def ^:private unsupported-special-forms
  "Clojure special forms the DSP language does not implement.

  A body headed by one is not a call: leaving it unresolved lets lowering report
  its standard unsupported-expression diagnostic instead of the macro emitting a
  `(var …)` the host cannot resolve. A user macro that expands to `fn*`, `loop*`,
  `.`, or `new` therefore fails at lowering, not at definition (`§3.7`)."
  '#{fn* let* loop* recur do* if* case* deftype* reify* try catch finally throw
     quote var . new clojure.core/import* monitor-enter monitor-exit})

(defn- fail
  [message data]
  (error/fail message :invalid-definition data))

(defn- definition-id
  "The fully-qualified id of a descriptor, computed by the one authoritative
  implementation in `omkamra.dsp.registry`."
  [definition]
  (registry/definition-id definition))

#?(:clj
   (defn- var-id
     [v]
     (symbol (str (-> v meta :ns ns-name)) (str (-> v meta :name)))))

(declare resolve-structs)
(declare substitute-definition)
(declare external-function-dependencies)
(declare field-tree-struct-references)

(defn- constant-entry?
  "True when a dependency value is an ordinary-`def` scalar constant box."
  [value]
  (and (map? value) (= :constant (:dsp/kind value))))

#?(:clj
   (defn- var-value
     "The value a Var holds, for a caller that resolved one."
     [v]
     (when-not (var? v)
       (fail "DSP reference does not resolve to a Var" {:reference v}))
     @v))

(defn- entry-value
  "A definition entry's value: a Var's deref, or the value itself."
  [entry]
  #?(:clj (if (var? entry) (var-value entry) entry)
     :cljs entry))

(defn- struct-entry?
  "True when an entry names a `:struct` definition — a shape the linker inlines
  rather than links, and normalizes apart from functions."
  [entry]
  (= :struct (:dsp/kind (entry-value entry))))

(defn- definition-value
  "Normalize a function definition value, with its struct references inlined.

  `:dsp/dependencies` is stripped first: on the JVM its values are Vars and in
  ClojureScript they are live references, and neither passes the descriptor
  schema. The source layer has already collected them
  (`capture/carried-definitions`), so by this point they have done their job.
  `runtime` is the failure data, so a caller can say what it resolved.

  Ordinary `def` constant references are replaced by their typed literals
  before normalization (`§3.5`), so a `:state :size`/`:init` may name one."
  [structs resolve-id constants value runtime]
  (when-not (and (map? value) (= :function (:dsp/kind value)))
    (fail "DSP reference must resolve to a value defined with dsp/defn" runtime))
  (descriptor/normalize (resolve-structs structs resolve-id
                                         (substitute-definition
                                          constants
                                          (dissoc value :dsp/dependencies)))))

(defn- as-definition
  [entry structs resolve-id constants]
  (cond
    #?@(:clj
        [(var? entry)
         (let [value (var-value entry)]
           [(var-id entry)
            (definition-value structs resolve-id constants value
              {:var entry :value value})])]
        :cljs [])
    (map? entry) (let [definition (descriptor/normalize
                                   (resolve-structs structs resolve-id
                                                    (substitute-definition
                                                     constants
                                                     (dissoc entry :dsp/dependencies))))]
                   [(definition-id definition) definition])
    :else (fail "DSP linking expects a descriptor map or Var"
                {:entry entry})))

#?(:clj
   (defn- default-resolver
     "The default resolver: the value of the Var a fully-qualified id names in a
     loaded namespace, as `[canonical-id value]`, or nil.

     The canonical id is the Var's own, so a definition reachable through a refer
     resolves to the namespace that defines it rather than the one that referred
     it. The browser has no Vars to look in, so it hands `link` a `:resolve` of its
     own (P13, D77) — and `synth` already accepts a symbol where the JVM accepts a
     Var."
     [id]
     (when-let [ns-part (namespace id)]
       (when-let [target-ns (find-ns (symbol ns-part))]
         (when-let [v (ns-resolve target-ns (symbol (name id)))]
           (when (var? v) [(var-id v) @v])))))

   :cljs
   (defn- default-resolver
     "There is no JVM to look a name up in: a browser always supplies `:resolve`."
     [_id]
     nil))

(defn- id-resolver
  "The resolver to use: the caller's, or the world's default."
  [options]
  (or (:resolve options) default-resolver))

(defn- check-definition-id
  "The index key for a supplied definition, after checking the key and the
  descriptor's own name agree and that the id is not already taken."
  [index supplied-id actual-id definition]
  (when (and (namespace supplied-id)
             (namespace actual-id)
             (not= supplied-id actual-id))
    (fail "DSP linker definition key does not match its descriptor name"
          {:definition-id supplied-id :descriptor-id actual-id
           :definition definition}))
  (let [id (if (namespace supplied-id) supplied-id actual-id)]
    (when (contains? index id)
      (fail "DSP linker definitions have duplicate fully-qualified names"
            {:definition-id id :definition definition}))
    id))

(defn- normalize-structs
  "Normalize the `:struct` entries among `definitions` into `{id struct}`.

  Structs stay apart from functions: a struct is inlined where it is referenced
  rather than linked as a unit, and `descriptor/normalize` would refuse one. They
  may arrive through `:definitions`, `:namespaces`, or a carried
  `:dsp/dependencies` (N1/R6b)."
  [definitions constants]
  (reduce-kv
   (fn [index supplied-id entry]
     (if (struct-entry? entry)
       (let [raw (substitute-definition constants (entry-value entry))
             definition (descriptor/normalize-struct raw)
             id (check-definition-id index supplied-id (definition-id raw)
                                     definition)]
         (assoc index id definition))
       index))
   {}
   (or definitions {})))

(defn- normalize-definitions
  [definitions structs resolve-id constants]
  (when-not (or (nil? definitions) (map? definitions))
    (fail "DSP linker :definitions must be a map" {:definitions definitions}))
  (reduce-kv
   (fn [index supplied-id entry]
     (when-not (symbol? supplied-id)
       (fail "DSP linker definition keys must be symbols"
             {:definition-id supplied-id :definition entry}))
     (if (or (struct-entry? entry) (constant-entry? (entry-value entry)))
       index
       (let [[actual-id definition] (as-definition entry structs resolve-id constants)
             id (check-definition-id index supplied-id actual-id definition)]
         (assoc index id definition))))
   {}
   (or definitions {})))

(defn- source-data
  [definition path form]
  {:dsp/source (:source definition)
   :dsp/path path
   :dsp/form form
   :dsp/definition (definition-id definition)})

(defn- state-record-names
  "State names declared as records; a form headed by one is field access,
  not a call to a function of that name."
  [definition]
  (into #{} (comp (filter :fields) (map :name)) (:state definition)))

(defn- callable-form?
  [record-names form]
  (and (seq? form)
       (symbol? (first form))
       (not (contains? language-symbols (first form)))
       (not (contains? unsupported-special-forms (first form)))
       (not (contains? record-names (first form)))))

(defn- with-buffers-form?
  "`(with-buffers <binding> <call>)`: the third element is an ordinary call whose
  callee may reach the caller's process buffers, because the form binds them."
  [form]
  (and (= 'with-buffers (first form)) (= 3 (count form))))

(defn- update-field-form?
  "`(update-field! <record> [selectors…] <f> & args)`: `f` is a callable head even
  though it does not stand in call position, so the linker resolves it like one."
  [form]
  (and (seq? form)
       (= 'update-field! (first form))
       (>= (count form) 4)))

(defn- update-field-callee
  "The callable head `f` of an `update-field!` form, when it is a symbol the
  linker must resolve; a builtin or operator is the language's own and is left."
  [form]
  (when (update-field-form? form)
    (let [f (nth form 3)]
      (when (and (symbol? f) (not (contains? language-symbols f)))
        f))))

(defn- call-sites
  "Return call-head symbols in deterministic source order, with paths.

  The small DSP language has no quoted executable forms, so every nested list
  headed by a non-language symbol is an ordinary DSP call candidate. A call
  directly inside `with-buffers` is marked `:buffered? true`: its callee is
  allowed to access process buffers (F2)."
  [definition]
  (let [record-names (state-record-names definition)]
    (letfn [(walk [form path buffered? out]
              (cond
                (seq? form)
                (let [out (if (callable-form? record-names form)
                            (conj out {:symbol (first form) :path path :form form
                                       :buffered? buffered?})
                            out)
                      out (if-let [f (update-field-callee form)]
                            (conj out {:symbol f :path (conj path 3) :form form
                                       :buffered? buffered?})
                            out)
                      buffered-child (when (with-buffers-form? form) 2)]
                  (reduce-kv (fn [out index child]
                               (walk child (conj path index)
                                     (= index buffered-child)
                                     out))
                             out
                             (vec form)))

                (vector? form)
                (reduce-kv (fn [out index child]
                             (walk child (conj path index) false out))
                           out form)

                (map? form)
                (reduce (fn [out [key value]]
                          (walk value (conj path key) false out))
                        out form)

                (set? form)
                (reduce (fn [out value] (walk value path false out)) out (sort-by pr-str form))

                :else out))]
      (let [body-calls (reduce-kv (fn [out index form]
                                    (walk form [:body index] false out))
                                  []
                                  (:body definition))]
        (reduce-kv (fn [out index state]
                     (if (some? (:next state))
                       (walk (:next state) [:state index :next] false out)
                       out))
                   body-calls
                   (vec (:state definition)))))))

(defn- resolve-symbol-id
  [definition reference]
  (let [{:keys [aliases refers]} (:resolution definition)
        caller-ns (some-> definition :source :namespace str)
        id (if-let [prefix (namespace reference)]
             (let [target-ns (or (get aliases (symbol prefix)) prefix)]
               (symbol (str target-ns) (name reference)))
             (or (get refers reference)
                 (when caller-ns (symbol caller-ns (name reference)))
                 reference))]
    id))

(defn- resolve-struct-var
  "The struct a reference names: from the explicit struct index first (a struct
  supplied by `:definitions`/`:namespaces` need not be reachable by the resolver),
  then from the resolver itself."
  [structs resolve-id id]
  (or (get structs id)
      (when-let [[_ value] (resolve-id id)]
        (descriptor/normalize-struct value))))

(defn- unwrap-reference
  "A struct reference as written: a symbol, or a quoted symbol."
  [reference]
  (if (and (seq? reference) (= 'quote (first reference)) (= 2 (count reference)))
    (second reference)
    reference))

(declare resolve-struct-fields)

(defn- resolve-struct-field
  "Recursively inline the nested `:struct` references in one field of `owner`.

  `owner` is the struct whose `:resolution`/`:source` names the field's
  namespace; `path` is the chain of struct ids currently being expanded, for
  cycle detection (`§3.1`)."
  [structs resolve-id owner field path]
  (cond
    (contains? field :struct)
    (let [id (resolve-symbol-id owner (unwrap-reference (:struct field)))
          resolved (resolve-struct-fields structs resolve-id id path)]
      (-> field
          (dissoc :struct)
          (assoc :struct-name id :fields (:fields resolved))))

    (contains? field :fields)
    (update field :fields
            (fn [fields]
              (mapv (fn [child] (resolve-struct-field structs resolve-id owner child path))
                    fields)))

    :else field))

(defn- resolve-struct-fields
  "Fully expand the struct `id`: look it up, then inline every nested `:struct`
  field recursively. A struct that embeds itself, directly or through a chain,
  is refused as `:invalid-definition` naming the cycle."
  [structs resolve-id id path]
  (when (some #{id} path)
    (fail "DSP struct definitions contain a cycle"
          {:struct-name id
           :dsp/cycle (conj (vec path) id)}))
  (let [resolved (or (resolve-struct-var structs resolve-id id)
                     (fail "DSP :struct refers to a missing struct"
                           {:resolved-id id}))]
    (update resolved :fields
            (fn [fields]
              (mapv (fn [field]
                      (resolve-struct-field structs resolve-id resolved field
                                            (conj path id)))
                    fields)))))

(def ^:private logical-return-types #{:float :int :boolean :void})

(defn- tuple-return-type?
  "True when a `:return-type` is a tuple type, as either the `[:tuple n :float]`
  shorthand or the canonical map (N6). The linker resolves structs before
  normalization, so the shorthand is what it sees most often."
  [return-type]
  (or (and (map? return-type) (= :tuple (:type return-type)))
      (and (vector? return-type) (= :tuple (first return-type)))))

(defn- tuple-return-shape
  "`{:count n :element e}` for a tuple return type in either written form."
  [return-type]
  (if (vector? return-type)
    {:count (second return-type) :element (or (nth return-type 2) :float)}
    {:count (:count return-type) :element (or (:element return-type) :float)}))

(defn- binding-pattern-names
  "The names a `let` binding pattern binds, destructuring included."
  [pattern]
  (cond
    (symbol? pattern) (if (= '& pattern) [] [pattern])
    (vector? pattern) (mapcat binding-pattern-names (remove #{'&} pattern))
    (map? pattern) (mapcat (fn [[key value]]
                             (if (= :or key)
                               []
                               (binding-pattern-names value)))
                           pattern)
    :else []))

;; ---------------------------------------------------------------------------
;; Ordinary `def` scalar constants (§3.5)
;; ---------------------------------------------------------------------------

(defn- validate-constant!
  "Validate one constant entry, returning it with its value normalized."
  [id entry]
  (let [value (:value entry)]
    (case (:type entry)
      :int (if (numbers/int32-in-range? value)
             (assoc entry :value (numbers/int32 value))
             (fail "DSP constant is not a signed 32-bit :int"
                   {:reference id :value value}))
      :float (if (number? value)
               (assoc entry :value (double value))
               (fail "DSP constant is not a :float" {:reference id :value value}))
      :boolean (if (boolean? value)
                 entry
                 (fail "DSP constant is not a :boolean" {:reference id :value value}))
      (fail "DSP constant is not a scalar value"
            {:reference id :value value :value-type (str (type value))}))))

(defn- constant-index
  "The `{id entry}` index of the scalar constants among `definitions`.

  A carried constant is a `{:dsp/kind :constant …}` map; a Var derefs to one.
  A non-constant entry is left for the definitions index."
  [definitions]
  (reduce-kv (fn [index id entry]
               (let [value (entry-value entry)]
                 (if (constant-entry? value)
                   (assoc index id (validate-constant! id value))
                   index)))
             {} (or definitions {})))

(defn- constant-literal
  "The typed source literal a validated constant stands for in an *expression*.
  A float travels in its box, because only the box carries the type into
  lowering (`literals/float-literal`)."
  [entry]
  (case (:type entry)
    :int (:value entry)
    :float (literals/float-literal (:value entry))
    :boolean (:value entry)))

(defn- constant-value
  "The plain value a validated constant stands for in a *typed slot*.

  A `:state` `:init`/`:size` is typed by its own declaration, so it takes the
  bare number; a box there would be a map where the schema wants a number."
  [entry]
  (:value entry))

(defn- constant-reference
  "The constant id `symbol` names, or nil. A lexically bound name never does."
  [descriptor constants scope symbol]
  (when (and (symbol? symbol) (not (contains? scope symbol)))
    (let [id (resolve-symbol-id descriptor symbol)]
      (when (contains? constants id) id))))

(defn- substitute-form
  "Replace every constant reference in `form` with the value `literal-fn` gives.

  A constant in a position that cannot take one — a call head, a `set!` target,
  or `update-field!`'s callable `f` — is refused rather than substituted, because
  each of those names a function or a place, not a value."
  [descriptor constants scope literal-fn form]
  (cond
    (symbol? form)
    (if-let [id (constant-reference descriptor constants scope form)]
      (literal-fn (get constants id))
      form)

    (seq? form)
    (let [head (first form)]
      (cond
        (and (= 'set! head) (= 3 (count form)))
        (let [[_ target value] form]
          (when (constant-reference descriptor constants scope target)
            (fail "DSP constant cannot be assigned with set!"
                  {:reference target :form form}))
          (list 'set! target
                (substitute-form descriptor constants scope literal-fn value)))

        (and (symbol? head) (constant-reference descriptor constants scope head))
        (fail "DSP constant cannot be used as a call"
              {:reference head :form form})

        (and (= 'update-field! head) (>= (count form) 4))
        (let [[op & args] form]
          (when (constant-reference descriptor constants scope (nth form 3))
            (fail "DSP constant cannot be an update-field! function"
                  {:reference (nth form 3) :form form}))
          (list* op
                 (map-indexed (fn [index child]
                                (if (= 2 (inc index))
                                  child
                                  (substitute-form descriptor constants scope
                                                   literal-fn child)))
                              args)))

        (and (= 'let head) (vector? (second form)))
        (let [[_ bindings & body] form
              [bindings scope]
              (reduce (fn [[out scope] [pattern init]]
                        [(conj out pattern
                               (substitute-form descriptor constants scope
                                                literal-fn init))
                         (into scope (binding-pattern-names pattern))])
                      [[] scope]
                      (partition 2 bindings))]
          (list* 'let bindings
                 (map #(substitute-form descriptor constants scope literal-fn %) body)))

        (and (= 'dotimes head) (vector? (second form)) (= 2 (count (second form))))
        (let [[_ [index count] & body] form
              count (substitute-form descriptor constants scope literal-fn count)
              scope (into scope (binding-pattern-names index))]
          (list* 'dotimes [index count]
                 (map #(substitute-form descriptor constants scope literal-fn %) body)))

        (and (= 'with-buffers head) (symbol? (second form)))
        (let [scope (conj scope (second form))]
          (apply list (map #(substitute-form descriptor constants scope literal-fn %)
                           form)))

        :else
        (apply list (map #(substitute-form descriptor constants scope literal-fn %)
                         form))))

    (vector? form)
    (mapv #(substitute-form descriptor constants scope literal-fn %) form)

    (map? form)
    (into (empty form)
          (map (fn [[key value]]
                 [(substitute-form descriptor constants scope literal-fn key)
                  (substitute-form descriptor constants scope literal-fn value)]))
          form)

    (set? form)
    (into #{} (map #(substitute-form descriptor constants scope literal-fn %)) form)

    :else form))

(defn- substitute-state
  "A state or struct-field declaration with its constant-valued slots replaced.

  `:init` and `:size` are typed by the slot, so they take the bare value; a
  `:next` is an expression, so a float keeps its box."
  [descriptor constants scope state]
  (cond-> state
    (contains? state :init)
    (update :init #(substitute-form descriptor constants scope constant-value %))

    (contains? state :size)
    (update :size #(substitute-form descriptor constants scope constant-value %))

    (contains? state :next)
    (update :next #(substitute-form descriptor constants scope constant-literal %))

    (contains? state :fields)
    (update :fields #(mapv (fn [field] (substitute-state descriptor constants scope field))
                           %))))

(defn- substitute-definition
  "A raw function or struct descriptor with every constant reference replaced.

  The names a definition binds everywhere — its parameters and state — are the
  scope; a `let`/`dotimes`/`with-buffers` binding is scoped inside `substitute-form`."
  [constants descriptor]
  (if (map? descriptor)
    (let [scope (set (concat (map #(if (symbol? %) % (:name %)) (:params descriptor))
                             (map :name (:state descriptor))))]
      (cond-> descriptor
        (contains? descriptor :body)
        (update :body #(mapv (fn [form]
                               (substitute-form descriptor constants scope
                                                constant-literal form))
                             %))

        (contains? descriptor :state)
        (update :state #(mapv (fn [state] (substitute-state descriptor constants scope state))
                              %))

        (contains? descriptor :fields)
        (update :fields #(mapv (fn [field] (substitute-state descriptor constants scope field))
                               %))))
    descriptor))

(defn qualified-reference
  "The fully-qualified id a captured descriptor's reference symbol resolves to.

  Public because the definition-site front ends (`dsp.cljc` on the JVM and the
  ClojureScript analyzer) use the descriptor's `:resolution` snapshot to key the
  constant dependencies they emit, exactly as the linker resolves a call."
  [descriptor reference]
  (resolve-symbol-id descriptor reference))

(defn- scoped-call-sites
  "The call heads in `forms` that are *not* lexically bound where they appear.

  `call-sites` collects the heads without tracking scope, so every name a `let`
  binds anywhere in the body is treated as lexical everywhere. A `let` binds only
  its own body, though: a sibling branch that calls an external definition of the
  same name still names a dependency, and omitting it would leave a static
  ClojureScript build without it (N1). `lexical` is seeded with a definition's
  parameters and state names, which are in scope everywhere."
  [forms lexical]
  (letfn [(walk [form lexical out]
            (cond
              (seq? form)
              (let [head (first form)
                    out (if (and (symbol? head)
                                 (not (contains? language-symbols head))
                                 (not (contains? unsupported-special-forms head))
                                 (not (contains? lexical head)))
                          (conj out {:symbol head :form form})
                          out)
                    out (if-let [f (update-field-callee form)]
                          (if (contains? lexical f)
                            out
                            (conj out {:symbol f :form form}))
                          out)]
                (cond
                  ;; A `let` is sequential: an init expression sees the bindings
                  ;; before it, and the body sees them all.
                  (and (= 'let head) (vector? (second form)))
                  (let [[out scope] (reduce (fn [[out scope] [pattern init]]
                                              [(walk init scope out)
                                               (into scope (binding-pattern-names
                                                            pattern))])
                                            [out lexical]
                                            (partition 2 (second form)))]
                    (reduce (fn [out body] (walk body scope out))
                            out (drop 2 form)))

                  ;; A `with-buffers` binding is in scope for its call.
                  (and (= 'with-buffers head) (symbol? (second form)))
                  (let [scope (conj lexical (second form))]
                    (reduce (fn [out child] (walk child scope out)) out (vec form)))

                  :else (reduce (fn [out child] (walk child lexical out))
                                out (vec form))))
              (vector? form)
              (reduce (fn [out child] (walk child lexical out)) out form)
              (map? form)
              (reduce (fn [out [_ value]] (walk value lexical out)) out form)
              (set? form)
              (reduce (fn [out value] (walk value lexical out)) out
                      (sort-by pr-str form))
              :else out))]
    (reduce (fn [out form] (walk form lexical out)) [] forms)))

(defn external-dependencies
  "The external definitions a captured descriptor references, as
  `{qualified-id reference-symbol}`.

  `reference-symbol` is the fully-qualified symbol a macro emits as a real
  reference. Callees are the body's and every state `:next`'s call heads;
  structs are the `:struct` state references, a record `:return-type`, and — for
  a `dsp/defstruct` itself — the nested `:struct` references in its field tree
  (`§3.1`). A reference is left out when it is a language symbol, a lexical
  binding (parameter, `let` pattern, `with-buffers` name, or state name), a
  field-access head, or the definition itself — a self-reference is never a
  dependency, so recursion still fails at link time with `:cyclic-dependency`
  rather than at `def` time with an unbound Var."
  [definition]
  (if (= :struct (:dsp/kind definition))
    (let [self-id (definition-id definition)
          emit (fn [id]
                 (when (and (symbol? id) (not= id self-id))
                   [id id]))]
      (into (array-map)
            (sort-by (comp pr-str first)
                     (keep (fn [reference]
                             (emit (resolve-symbol-id definition
                                                      (unwrap-reference reference))))
                           (field-tree-struct-references (:fields definition))))))
    (external-function-dependencies definition)))

(defn- field-tree-struct-references
  "The `:struct` reference symbols anywhere in a struct field tree (`§3.1`)."
  [fields]
  (mapcat (fn [field]
            (concat (when-let [reference (:struct field)] [reference])
                    (when (contains? field :fields)
                      (field-tree-struct-references (:fields field)))))
          fields))

(defn- struct-declaration-reference
  "The struct symbol a `:struct` declaration names: `s`, or `[s]` for an array."
  [value]
  (cond
    (symbol? value) value
    (and (vector? value) (= 1 (count value)) (symbol? (first value)))
    (first value)
    :else nil))

(defn- external-function-dependencies
  [definition]
  (let [record-names (state-record-names definition)
        lexical (set (concat (map #(if (symbol? %) % (:name %)) (:params definition))
                             (map :name (:state definition))))
        self-id (definition-id definition)
        emit (fn [id]
               (when (and (symbol? id) (not= id self-id))
                 [id id]))
        call-deps (keep (fn [call]
                          (let [symbol (:symbol call)
                                form (:form call)]
                            (when-not (or (= 'quote symbol)
                                          (contains? lexical symbol)
                                          (contains? record-names symbol)
                                          (and (= 2 (count form))
                                               (keyword? (second form))))
                              (emit (resolve-symbol-id definition symbol)))))
                        (scoped-call-sites (concat (:body definition)
                                                   (keep :next (:state definition)))
                                           lexical))
        struct-refs (concat (keep :struct (:state definition))
                            (keep #(struct-declaration-reference (:struct %))
                                  (:params definition))
                            (keep :struct (get-in definition [:process :data]))
                            (let [return-type (:return-type definition)]
                              (when-not (or (contains? logical-return-types return-type)
                                            (tuple-return-type? return-type))
                                [return-type])))
        struct-deps (keep (fn [reference]
                            (emit (resolve-symbol-id definition
                                                     (unwrap-reference reference))))
                          struct-refs)]
    (into (array-map)
          (sort-by (comp pr-str first) (concat call-deps struct-deps)))))

(defn- resolve-return-tuple
  "Resolve a tuple-typed `:return-type` into `:record` plus one anonymous
  positional field per lane, so the same multi-output machinery a named struct
  uses carries the tuple (N6)."
  [definition]
  (let [return-type (:return-type definition)
        {:keys [count element]} (tuple-return-shape return-type)]
    ;; The linker resolves structs and tuples *before* `descriptor/normalize`,
    ;; so a shorthand tuple type is validated here rather than by the schema.
    (when-not (and (integer? count) (pos? count))
      (fail "DSP tuple types require a positive element count"
            (merge (source-data definition [:return-type] return-type)
                   {:type return-type :count count})))
    (when-not (= :float element)
      (fail "DSP tuple elements must be :float"
            (merge (source-data definition [:return-type] return-type)
                   {:type return-type :element element})))
    (assoc definition
           :return-type :record
           :return-record {:tuple true
                           :count count
                           :element :float
                           :fields (mapv (fn [index] {:name index :type :float})
                                         (range count))})))

(defn- resolve-return-struct
  "Resolve a tuple- or struct-typed `:return-type` into `:record` plus its
  fields, so a module can return several typed values (multi-output)."
  [structs resolve-id definition]
  (let [return-type (:return-type definition)]
    (cond
      (tuple-return-type? return-type)
      (resolve-return-tuple definition)

      (or (nil? return-type) (contains? logical-return-types return-type))
      definition

      :else
      (let [reference (unwrap-reference return-type)
            id (resolve-symbol-id definition reference)]
        (when-not (resolve-struct-var structs resolve-id id)
          (fail "DSP :return-type refers to a missing struct"
                (merge (source-data definition [:return-type] return-type)
                       {:reference reference :resolved-id id})))
        (let [resolved (resolve-struct-fields structs resolve-id id [])]
          (assoc definition
                 :return-type :record
                 :return-record {:struct-name id :fields (:fields resolved)}))))))

(defn- resolve-param-structs
  "Resolve the `:struct` reference of every record/record-array parameter.

  A parameter keeps its `:struct` spelling (the source reference) and gains the
  resolved `:struct-name` plus `:array?`, which the call site checks a passed
  record's own `:struct-name` against (`§3.2`)."
  [structs resolve-id definition]
  (if (seq (:params definition))
    (update
     definition
     :params
     (fn [params]
       (mapv (fn [param]
               (if-let [value (:struct param)]
                 (let [reference (struct-declaration-reference value)]
                   (when-not reference
                     (fail (str "DSP :struct parameter must name a struct, or"
                                " [struct] for an array of them")
                           (merge (source-data definition [:params] param)
                                  {:param param :struct value})))
                   (let [reference (unwrap-reference reference)
                         id (resolve-symbol-id definition reference)]
                     (when-not (resolve-struct-var structs resolve-id id)
                       (fail "DSP :struct parameter refers to a missing struct"
                             (merge (source-data definition [:params] param)
                                    {:reference reference :resolved-id id})))
                     (assoc param
                            :struct reference
                            :array? (boolean (or (:array? param)
                                                 (vector? value)))
                            :struct-name id)))
                 param))
             params)))
    definition))

(defn- validate-data-struct
  "Check that every leaf of a struct-typed data region has the region's element
  value type (`§3.9`).

  A data region stores one scalar type; a struct whose flattened leaves disagree
  with it would read and write the wrong bytes, so the mismatch is refused here,
  naming the offending path, rather than left for a host to corrupt at upload."
  [definition region id resolved]
  (let [value-type (descriptor/data-value-type (:type region))
        {:keys [leaves]} (layout/region-layout (:fields resolved))]
    (when (empty? leaves)
      (fail "DSP struct-typed data region has no fields"
            (merge (source-data definition [:process :data] region)
                   {:data (:name region) :struct-name id :type (:type region)})))
    (doseq [{:keys [path type]} leaves]
      (when-not (= value-type type)
        (fail (str "DSP struct-typed data region fields must be " (name value-type))
              (merge (source-data definition [:process :data] region)
                     {:data (:name region) :struct-name id
                      :type (:type region) :path path
                      :field-type type :expected value-type}))))
    resolved))

(defn- resolve-data-structs
  "Resolve and inline the `:struct` reference of every `:process :data` region
  (`§3.9`), checking the resolved leaves against the region's element type.

  A region keeps its declared name, type and access and gains the struct's
  resolved `:fields` and `:struct-name`, exactly as a `:state` slot does; the
  lowering reads the leaves from there."
  [structs resolve-id definition]
  (if (seq (get-in definition [:process :data]))
    (update-in
     definition
     [:process :data]
     (fn [regions]
       (mapv (fn [region]
               (if-let [reference (:struct region)]
                 (let [reference (unwrap-reference reference)
                       id (resolve-symbol-id definition reference)]
                   (when-not (resolve-struct-var structs resolve-id id)
                     (fail "DSP :struct refers to a missing struct"
                           (merge (source-data definition [:process :data] region)
                                  {:reference reference :resolved-id id})))
                   (let [resolved (resolve-struct-fields structs resolve-id id [])]
                     (validate-data-struct definition region id resolved)
                     (-> region
                         (dissoc :struct)
                         (assoc :struct-name id :fields (:fields resolved)))))
                 region))
             regions)))
    definition))

(defn- resolve-structs
  "Inline `:struct <symbol>` state references with the struct's fields, and
  resolve a record/record-array parameter's `:struct` to its `:struct-name`.

  A struct reference resolves through the same captured namespace resolution
  used for calls, so an aliased struct from another namespace resolves
  identically. The struct's fully-qualified id is retained as `:struct-name`."
  [structs resolve-id definition]
  (let [definition (resolve-return-struct structs resolve-id definition)
        definition (resolve-param-structs structs resolve-id definition)
        definition (resolve-data-structs structs resolve-id definition)]
    (if (seq (:state definition))
      (update
       definition
       :state
       (fn [states]
         (mapv (fn [state]
                 (if-let [reference (:struct state)]
                   (let [reference (unwrap-reference reference)
                         id (resolve-symbol-id definition reference)]
                     (when-not (resolve-struct-var structs resolve-id id)
                       (fail "DSP :struct refers to a missing struct"
                             (merge (source-data definition [:state] state)
                                    {:reference reference
                                     :resolved-id id})))
                     (let [resolved (resolve-struct-fields structs resolve-id id [])]
                       ;; Struct options are defaults for the state slot.
                       (-> (merge (select-keys resolved [:constant]) state)
                           (dissoc :struct)
                           (assoc :struct-name id
                                  :fields (:fields resolved)))))
                   state))
               states)))
      definition)))

(defn- resolve-var-definition
  "Resolve a fully-qualified id to `[canonical-id definition]`, or nil."
  [structs resolve-id id constants]
  (when-let [[resolved-id value] (resolve-id id)]
    [resolved-id (definition-value structs resolve-id constants value
                   {:reference id :value value})]))

(defn- definition-buffer-access?
  [definition]
  (or (some forms/buffer-access-form? (:body definition))
      (some #(some forms/buffer-access-form? [(:next %)]) (:state definition))))

(defn- resolve-definition
  [definitions structs definition call resolve-id constants]
  (let [id (resolve-symbol-id definition (:symbol call))
        resolved (or (when-let [candidate (get definitions id)] [id candidate])
                     (resolve-var-definition structs resolve-id id constants)
                     (fail "DSP call refers to a missing definition"
                           (merge (source-data definition (:path call) (:form call))
                                  {:reference (:symbol call)
                                   :resolved-id id})))]
    ;; A module owns its own state and buffers, but it may not reach into the
    ;; caller's I/O ports: `buffer-load`/`buffer-store` name process buffers.
    ;; A call inside `with-buffers` is the exception (F2, D57): it binds those
    ;; buffers to regions the call site owns, so the callee writes its own output
    ;; rather than the caller's.
    (when (and (definition-buffer-access? (second resolved))
               (not (:buffered? call)))
      (fail "DSP modules cannot access the caller's process buffers"
            (merge (source-data definition (:path call) (:form call))
                   {:reference (:symbol call)
                    :resolved-id (first resolved)})))
    resolved))

(defn- rewrite-calls
  [definition resolve-call]
  (let [record-names (state-record-names definition)]
    (letfn [(rewrite [form path buffered?]
              (cond
                (seq? form)
                (let [buffered-child (when (with-buffers-form? form) 2)
                      items (vec (map-indexed (fn [index item]
                                                (rewrite item (conj path index)
                                                         (= index buffered-child)))
                                              form))
                      ;; `update-field!`'s function argument is a callable head:
                      ;; replace the source symbol with the resolved id so
                      ;; lowering can build the call it names.
                      items (if-let [f (update-field-callee form)]
                              (let [[id _] (resolve-call {:symbol f
                                                          :path (conj path 3)
                                                          :form form
                                                          :buffered? buffered?})]
                                (assoc items 3 id))
                              items)]
                  (if (callable-form? record-names form)
                    (let [[id _] (resolve-call {:symbol (first form)
                                                :path path
                                                :form form
                                                :buffered? buffered?})]
                      (list* 'dsp/call id (rest items)))
                    (apply list items)))

                (vector? form) (mapv #(rewrite %1 (conj path %2) false) form (range))
                (map? form) (into (empty form)
                                  (map (fn [[key value]]
                                         [key (rewrite value (conj path key) false)])
                                       form))
                (set? form) (into #{} (map #(rewrite % path false)) form)
                :else form))]
      (-> definition
          (update :body
                  #(mapv (fn [form index] (rewrite form [:body index] false)) % (range)))
          (update :state
                  #(mapv (fn [state index]
                           (if (some? (:next state))
                             (update state :next
                                     (fn [form]
                                       (rewrite form [:state index :next] false)))
                             state))
                         %
                         (range)))))))

(defn link
  "Link a DSP descriptor/Var into a deterministic compilation unit.

  `:definitions` is an optional map of fully-qualified definition IDs to
  descriptor maps or DSP Vars. It is primarily for anonymous descriptors and
  tests. Vars reachable through ordinary namespace resolution are discovered
  automatically."
  ([entry] (link entry {}))
  ([entry {:keys [definitions] :as options}]
   (when-not (every? #{:definitions :resolve} (keys options))
     (fail "DSP linker received unsupported options" {:options options}))
   (let [resolve-id (id-resolver options)
         ;; The ordinary `def` constants the definitions and the entry itself
         ;; carry (`§3.5`); a constant is not a definition, so it is indexed
         ;; apart and substituted as a typed literal.
         constants (constant-index
                    (merge (:dsp/dependencies (entry-value entry)) definitions))
         structs (normalize-structs definitions constants)
         [entry-id entry-definition] (as-definition entry structs resolve-id constants)
         supplied (normalize-definitions definitions structs resolve-id constants)
         supplied (if-let [existing (get supplied entry-id)]
                    (if (= existing entry-definition)
                      supplied
                      (fail "DSP linker definitions duplicate the entry definition"
                            {:definition-id entry-id
                             :entry entry-definition
                             :definition existing}))
                    (assoc supplied entry-id entry-definition))
         definitions (atom supplied)
         graph (atom {})
         order (atom [])
         visiting (atom [])
         visited (atom #{})]
     (letfn [(resolve-call [definition call]
               (let [[id resolved] (resolve-definition @definitions structs definition call
                                                       resolve-id constants)]
                 (when-let [existing (get @definitions id)]
                   (when-not (= existing resolved)
                     (fail "DSP linker found duplicate fully-qualified names"
                           {:definition-id id
                            :existing existing
                            :definition resolved})))
                 (swap! definitions assoc id resolved)
                 [id resolved]))
             (visit! [id definition]
               (cond
                 (contains? @visited id) nil
                 (some #{id} @visiting)
                 (let [cycle (->> (conj @visiting id)
                                  (drop-while #(not= id %))
                                  vec)]
                   (throw (ex-info "DSP dependencies contain a cycle"
                                   (merge (source-data definition [:body] nil)
                                          {:dsp/error :cyclic-dependency
                                           :dsp/cycle cycle
                                           :dependency-path cycle}))))
                 :else
                 (do
                   (swap! visiting conj id)
                   (let [calls (call-sites definition)
                         dependencies (reduce (fn [ids call]
                                                (let [id (first (resolve-call definition call))]
                                                  (if (some #{id} ids)
                                                    ids
                                                    (conj ids id))))
                                              []
                                              calls)
                         rewritten (rewrite-calls definition
                                                  #(resolve-call definition %))]
                     (swap! graph assoc id dependencies)
                     (doseq [dependency dependencies]
                       (visit! dependency (get @definitions dependency)))
                     (swap! definitions assoc id rewritten)
                     (swap! visiting pop)
                     (swap! visited conj id)
                     (swap! order conj id)))))]
       (visit! entry-id entry-definition)
       (let [order @order]
         {:dsp/kind :compilation-unit
          :entry entry-id
          :definitions (into (array-map)
                             (map (fn [id] [id (get @definitions id)]) order))
          :graph (into (array-map)
                       (map (fn [id] [id (vec (get @graph id))]) order))
          :order order})))))
