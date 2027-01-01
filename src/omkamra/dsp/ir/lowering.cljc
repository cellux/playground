(ns omkamra.dsp.ir.lowering
  "Lowering: source expressions to the typed, target-neutral IR.

  Source expressions become pure value nodes plus explicit statements. Buffer
  declarations live on process roots; memory operations refer to those buffers
  by ID. Effects are attached only to inherently effectful nodes and summarized
  on function/process roots.

  `lower` lowers one form, `lower-unit` a whole unit, and `lower-process` a unit
  into a process root; `omkamra.dsp.ir` re-exports all three. Four things here
  are public beyond those -- `fail`, `collect-effects`, `effect-types`, and
  `path-label` -- because the inlining and policy code in `omkamra.dsp.ir.inline`
  and `omkamra.dsp.ir.policy` shares them. Everything else is this namespace's
  own business.

  **Error kinds.** A malformed *author* input -- a descriptor or source
  expression the language does not accept -- is `:invalid-definition`, and that
  is what `fail` raises. A violated invariant of *lowered* IR -- something the
  monotonic pipeline should have made impossible, such as an unlinked call or an
  effect the grammar has not got -- is `:invalid-ir`. `omkamra.dsp.ir.policy`
  states the same rule for the checks it owns; whichever side is reached first
  decides, and both agree."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [omkamra.dsp.builtins :as builtins]
            [omkamra.dsp.descriptor :as descriptor]
            [omkamra.dsp.error :as error]
            [omkamra.dsp.forms :as forms]
            [omkamra.dsp.layout :as layout]
            [omkamra.dsp.literals :as literals]
            [omkamra.dsp.names :as names]
            [omkamra.dsp.numbers :as numbers]))

(def ^:private arithmetic-operators
  {'+ :+ '- :- '* :* '/ :/})

(def ^:private comparison-operators
  {'= := 'not= :not= '< :< '<= :<= '> :> '>= :>=})

(def ^:private logical-operators
  {'and :and 'or :or 'not :not})

;; Integer bitwise operations mirror `clojure.core` names and 32-bit
;; two's-complement semantics. `:bit-shift-right` is arithmetic and
;; `:unsigned-bit-shift-right` is logical; shift distances are masked modulo
;; 32 by every target.
(def ^:private bitwise-operators
  {'bit-and :bit-and
   'bit-or :bit-or
   'bit-xor :bit-xor
   'bit-not :bit-not
   'bit-shift-left :bit-shift-left
   'bit-shift-right :bit-shift-right
   'unsigned-bit-shift-right :unsigned-bit-shift-right})

(def ^:private unary-bitwise-operators #{:bit-not})

;; The bitwise operators that `clojure.core` takes any number of arguments for.
;; The shifts are deliberately not here: `(bit-shift-left a b c)` has no
;; folding meaning, so it stays an arity error rather than becoming left-nested.
(def ^:private variadic-bitwise-operators #{:bit-and :bit-or :bit-xor})

(def ^:private value-types #{:float :int :boolean})
(def ^:private numeric-types #{:float :int})

(def effect-types
  "Every effect a lowered definition may summarize."
  #{:read-state :write-state :read-memory :write-memory :write-local :call})

(defn fail
  "Refuse to lower this IR, with `message` and `data`.

  This is the `:invalid-definition` side of the error split (see the namespace
  docstring): a malformed author input. The inlining and policy code that calls
  it shares that classification; a violated *lowered* invariant is `:invalid-ir`
  instead. Public because that code lives in `omkamra.dsp.ir.inline` and
  `omkamra.dsp.ir.policy`."
  [message data]
  (error/fail message :invalid-definition data))

(defn invalid-ir
  "Refuse a malformed *lowered* IR invariant, with `message` and `data`.

  The counterpart of `fail` (see the namespace docstring): `fail` is for author
  input, this is for something the monotonic pipeline should have made
  impossible -- an unlinked call, or an effect the grammar has not got."
  [message data]
  (error/fail message :invalid-ir data))

(defn- valid-name?
  [x]
  (and (symbol? x) (not (str/blank? (name x)))))

(defn- environment
  ([bindings functions options]
   (environment bindings functions options {}))
  ([bindings functions options buffers]
   (environment bindings functions options buffers {}))
  ([bindings functions options buffers modules]
   {:bindings bindings
    :functions functions
    :options options
    :buffers buffers
    ;; Linked callees available for composition: id -> lowered function IR.
    :modules modules
    :loop-depth 0
    :locals (atom [])
    ;; Fixed-size local arrays ("scratch"): a distinct, preallocated instance
    ;; region whose logical offsets continue after persistent state, so every
    ;; backend can realize state and scratch in one arena.
    :scratch (atom {:next 0 :entries []})
    ;; Per-call-site state partitions (D19). `:call-offset` is the running
    ;; offset, seeded after this module's own state; `:state-more` and
    ;; `:records-more` collect the rebased callee slots and record metadata that
    ;; extend this module's arena.
    :call-offset (atom 0)
    :state-more (atom [])
    :records-more (atom [])
    ;; One entry per call site that owns a partition, in *evaluation* order (a
    ;; call's arguments are lowered before the call, D19). A target that holds
    ;; several call sites in one instance needs to know where each one's state
    ;; begins, or it cannot reset one without disturbing the others (M6a).
    :call-partitions (atom [])
    ;; The per-call-site regions a `with-buffers` form introduces (F2, D57):
    ;; caller region name -> the call partition state slot that backs it. A region
    ;; is *state*, not a buffer, so it is addressed like any other partition slot;
    ;; this cell exists because `with-buffers` runs during body lowering and a
    ;; later `buffer-load` of a region name must see the binding.
    :region-aliases (atom {})
    :counter (atom 0)}))

(defn- fresh-local!
  [env prefix type]
  (let [name (symbol (str prefix "__" (swap! (:counter env) inc)))
        local {:name name :type type}]
    (swap! (:locals env) conj local)
    local))

(defn- unique-local-name
  "The IR name for a source local.

  A local keeps its own name unless that name is already used elsewhere in the
  compilation unit — for example by a sibling `if` branch, which is a separate
  scope. The flat local list has to stay unambiguous, so a name reused in a
  sibling scope gets a fresh one rather than a collision error."
  [env name]
  (if (some #(= name (:name %)) @(:locals env))
    (symbol (str name "__" (swap! (:counter env) inc)))
    name))

(defn- fragment
  ([value] (fragment [] value))
  ([statements value]
   {:statements (vec statements)
    :value value
    :type (:type value)}))

(defn- void-fragment
  [statements]
  {:statements (vec statements) :value nil :type :void})

(defn- expect-type!
  [expected expression form]
  (when (= :array (:type expression))
    (fail "DSP array places must be indexed (aget/aset) or bound in a let"
          {:form form :type :array}))
  (when (= :record (:type expression))
    (fail "DSP record values must be projected with a field access"
          {:form form :type :record}))
  (when-not (= expected (:type expression))
    (fail "DSP expression has the wrong type"
          {:form form :expected expected :actual (:type expression)}))
  expression)

(defn- combine-fragments
  [fragments value]
  (fragment (mapcat :statements fragments) value))

(defn- constant
  [form]
  (cond
    (literals/float-literal? form)
    {:op :const :type :float :value (double (literals/float-literal-value form))}

    (integer? form)
    (if (numbers/int32-in-range? form)
      {:op :const :type :int :value (numbers/int32 form)}
      (fail "DSP :int literal is out of 32-bit range"
            {:form form :value form
             :min numbers/int32-min :max numbers/int32-max}))
    ;; Keep the full double. Narrowing happens per precision at use: the
    ;; interpreter's `:const` and each backend's constant emission. Narrowing
    ;; here would lose f64 precision and, because a Clojure `Float` prints a
    ;; short decimal, would not round-trip through the EDN served to the
    ;; browser.
    ;;
    ;; An unboxed number is typed by its value, which is what the browser can
    ;; see: one that is not an integer is a float there too (D78). A float whose
    ;; value *is* integral has to arrive boxed, or the browser would read it as
    ;; the integer it looks like.
    (number? form) {:op :const :type :float :value (double form)}
    (boolean? form) {:op :const :type :boolean :value form}
    :else nil))

(declare lower-value lower-form lower-forms array-form? array-declaration
         lower-place-store! reject-constant-store! rebase-slots rebase-records
         record-leaves tuple-param? lower-record-value value-record-binding
         process-buffers process-input? audio-channels-in annotate-buffer-channeling
         lane-frame-capacity process-diagnostics
         constant-index lower* lower-plain-call lower-record-param-call)

(defn- callee-diagnostics
  "The diagnostics of the retained callees, each tagged with its definition.

  The entry's own diagnostics stay untagged; a warning inside a callee has to say
  *which* callee, because a dynamic index in a library definition is not the same
  warning as one in the entry, and an IR path inside a callee means nothing
  without its module. Definitions are sorted so the order is deterministic."
  [definitions]
  (vec (mapcat (fn [[id module]]
                 (mapv #(assoc % :dsp/definition id) (:diagnostics module)))
               (sort-by (comp str key) definitions))))

(defn- frame-index-node
  "The current-frame reference as an IR node.

  Frame mode uses the target's implicit `:frame` op; a block-mode body (Ext 4)
  owns a mutable `frame` local, so the same reference is an ordinary local read."
  [env]
  (if (:block? env)
    {:op :local :name 'frame :type :int}
    {:op :frame :type :int}))

(defn- frame-index
  "Lower a source buffer offset to an index into a frame-indexed buffer.

  In frame mode the index is relative to the target's current frame: a literal
  offset retains the compact `:frame-offset` representation, and a dynamic one is
  an explicit typed `:frame-plus` expression so the interpreter can check it at
  the access site. In block mode the body indexes absolutely — there is no
  implicit current frame — so the lowered index is used as written (Ext 4)."
  [form offset env]
  (let [offset (lower-value offset env)]
    (expect-type! :int (:value offset) form)
    (let [value (:value offset)]
      (when (and (= :const (:op value)) (neg? (:value value)))
        (fail "DSP buffer offsets must not be negative"
              {:form form :offset (:value value)}))
      {:statements (:statements offset)
       :value (cond
                (:block? env) value
                (= :const (:op value)) {:op :frame-offset :offset (:value value)
                                        :type :int}
                :else {:op :frame-plus :offset value :type :int})})))

(defn- channel-and-offset
  [form args]
  (case (count args)
    1 [0 (first args)]
    2 [(first args) (second args)]
    (fail "DSP buffer access requires an offset or channel and offset"
          {:form form})))

(defn- buffer-access!
  [form env buffer-id direction]
  (let [buffer (get-in env [:buffers buffer-id])]
    (when-not buffer
      (fail "DSP buffer access refers to an unknown process buffer"
            {:form form :buffer-id buffer-id
             :buffers (vec (sort (keys (:buffers env))))}))
    (when-not (contains? direction (:direction buffer))
      (fail "DSP buffer access is not permitted for this buffer direction"
            {:form form :buffer-id buffer-id :direction (:direction buffer)
             :required-direction direction}))
    buffer))

(defn- channel-expression
  [form channel env buffer]
  (let [channel (lower-value channel env)]
    (expect-type! :int (:value channel) form)
    (let [value (:value channel)]
      (when (and (= :const (:op value))
                 (or (neg? (:value value))
                     (>= (:value value) (:channels buffer))))
        (fail "DSP buffer channel is outside the declared channel range"
              {:form form :channel (:value value) :buffer-id (:id buffer)
               :channels (:channels buffer)}))
      {:statements (:statements channel)
       :value (if (= :const (:op value)) (:value value) value)})))

(defn- record-array-ref
  "The `:array-ref` for a scalar record's single array field, or nil.

  An array of records is not one array place: its rows are strided, so
  `(aget voices i k)` resolves through the record accessors instead."
  [binding]
  (when (= 1 (or (:size binding) 1))
    (let [buffers (filterv #(> (:size %) 1) (:leaves binding))]
      (when (= 1 (count buffers))
        (let [leaf (first buffers)]
          {:op :array-ref :type :array :region :state
           :state-id (:name binding)
           :base (:offset leaf) :element (:type leaf) :size (:size leaf)
           :constant (boolean (:constant binding))})))))

(defn- binding-expression
  [binding]
  (case (:kind binding)
    :state (if (> (or (:size binding) 1) 1)
             ;; A state array is an addressable place, like a record's buffer.
             {:op :array-ref :type :array :region :state
              :state-id (:name binding)
              :base (:index binding) :element (:type binding) :size (:size binding)
              :constant (boolean (:constant binding))}
             {:op :state-load
              :state-id (:name binding)
              :index (:index binding)
              :type (:type binding)
              :effects #{:read-state}})
    :buffer (:expression binding)
    :array {:op :array-ref :type :array :region :scratch
            :array-id (:name binding)
            :base (:index binding) :element (:type binding) :size (:size binding)
            :constant false}
    :place {:op :array-ref :type :array :region (:region binding)
            :state-id (:state-id binding)
            :base (:base binding) :element (:element binding) :size (:size binding)
            :constant (:constant binding)}
    :record-value {:op :local :name (:name binding) :type :record}
    :record (or (record-array-ref binding)
                (fail "DSP state record does not expose a single array place"
                      {:record (:name binding) :size (:size binding)
                       :array-fields (mapv :path
                                           (filterv #(> (:size %) 1) (:leaves binding)))}))
    :frames {:op :frames :type :int}
    :sample-rate {:op :sample-rate :type :float}
    {:op :local :name (:name binding) :type (:type binding)}))

(defn- lower-binary-node
  "One two-operand IR node from two lowered operands.

  Shared by the binary comparison path and the left folds below, so the operand
  type rules are stated once."
  [form operator comparison? left right]
  (let [left-value (:value left)
        right-value (:value right)
        type (:type left-value)]
    (when-not (= type (:type right-value))
      (fail "DSP binary operands have the wrong type"
            {:form form :left-type type :right-type (:type right-value)}))
    (when-not (if comparison?
                (if (#{:= :not=} operator)
                  (contains? value-types type)
                  (contains? numeric-types type))
                (contains? numeric-types type))
      (fail "DSP binary operator does not support these operand types"
            {:form form :operator (first form) :type type}))
    (combine-fragments
     [left right]
     {:op (if comparison? :compare :binary)
      :operator operator
      :left left-value
      :right right-value
      :type (if comparison? :boolean type)})))

(defn- lower-arithmetic
  "Lower an arithmetic operator form, folding three or more operands left.

  `(+ a b c)` lowers exactly as `(+ (+ a b) c)` — each operand is lowered once,
  in source order, and the IR keeps its two-operand nodes, so folding costs no
  backend anything (D48)."
  [form env operator]
  (let [operands (vec (rest form))]
    (when (< (count operands) 2)
      (fail "DSP arithmetic operators require at least two operands"
            {:form form :operator (first form) :actual (count operands)}))
    (reduce (fn [left operand]
              (lower-binary-node form operator false
                                 left (lower-value operand env)))
            (lower-value (first operands) env)
            (rest operands))))

(defn- lower-comparison
  "Lower a comparison of exactly two operands.

  Chaining — `(< a b c)`, which `clojure.core` reads as `(and (< a b) (< b c))` —
  is refused rather than folded: the middle operand appears twice in the nested
  form, so reading it once would mean hoisting it into a local first (D48)."
  [form env operator]
  (let [[_ left-form right-form & extra] form]
    (when (or (nil? left-form) (nil? right-form) extra)
      (fail "DSP comparison operators require exactly two operands"
            {:form form :operator (first form)}))
    (lower-binary-node form operator true
                       (lower-value left-form env)
                       (lower-value right-form env))))

(defn- lower-logical
  "Lower `not`, and `and`/`or`, which fold three or more operands left."
  [form env operator]
  (let [operands (vec (rest form))]
    (if (= :not operator)
      (do
        (when-not (= 1 (count operands))
          (fail "DSP logical operators have the wrong arity"
                {:form form :operator (first form)
                 :expected 1 :actual (count operands)}))
        (let [arg (lower-value (first operands) env)]
          (expect-type! :boolean (:value arg) form)
          (combine-fragments [arg]
                             {:op :logical
                              :operator operator
                              :args [(:value arg)]
                              :type :boolean})))
      (do
        (when (< (count operands) 2)
          (fail "DSP logical operators require at least two operands"
                {:form form :operator (first form) :actual (count operands)}))
        (reduce (fn [left operand]
                  (let [right (lower-value operand env)]
                    (expect-type! :boolean (:value right) form)
                    (combine-fragments [left right]
                                       {:op :logical
                                        :operator operator
                                        :args [(:value left) (:value right)]
                                        :type :boolean})))
                (let [first-arg (lower-value (first operands) env)]
                  (expect-type! :boolean (:value first-arg) form)
                  first-arg)
                (rest operands))))))

(defn- lower-bitwise
  "Lower `bit-not`, the shifts, and `bit-and`/`bit-or`/`bit-xor`.

  The last three fold three or more operands left, as `clojure.core` does; the
  shifts keep exactly two."
  [form env operator]
  (let [operands (vec (rest form))]
    (cond
      (contains? unary-bitwise-operators operator)
      (do
        (when-not (= 1 (count operands))
          (fail "DSP bitwise operators have the wrong arity"
                {:form form :operator (first form)
                 :expected 1 :actual (count operands)}))
        (let [arg (lower-value (first operands) env)]
          (expect-type! :int (:value arg) form)
          (combine-fragments [arg]
                             {:op :bitwise
                              :operator operator
                              :args [(:value arg)]
                              :type :int})))

      (contains? variadic-bitwise-operators operator)
      (do
        (when (< (count operands) 2)
          (fail "DSP bitwise operators require at least two operands"
                {:form form :operator (first form) :actual (count operands)}))
        (reduce (fn [left operand]
                  (let [right (lower-value operand env)]
                    (expect-type! :int (:value right) form)
                    (combine-fragments [left right]
                                       {:op :bitwise
                                        :operator operator
                                        :args [(:value left) (:value right)]
                                        :type :int})))
                (let [first-arg (lower-value (first operands) env)]
                  (expect-type! :int (:value first-arg) form)
                  first-arg)
                (rest operands)))

      :else
      (do
        (when-not (= 2 (count operands))
          (fail "DSP bitwise operators have the wrong arity"
                {:form form :operator (first form)
                 :expected 2 :actual (count operands)}))
        (let [args (mapv #(lower-value % env) operands)]
          (doseq [arg args]
            (expect-type! :int (:value arg) form))
          (combine-fragments args
                             {:op :bitwise
                              :operator operator
                              :args (mapv :value args)
                              :type :int}))))))

(defn- lower-builtin-primitive
  [form env entry]
  (let [operator (:operator entry)
        args (mapv #(lower-value % env) (rest form))
        param-types (mapv #(get-in % [:value :type]) args)
        signature (builtins/resolve-signature operator param-types)]
    (when-not signature
      (fail "DSP builtin does not support these operand types"
            {:form form :operator (first form)
             :types param-types
             :supported (mapv :params (builtins/signatures operator))}))
    (combine-fragments args
                       {:op :builtin
                        :builtin operator
                        :args (mapv :value args)
                        :type (:return signature)
                        :effects (:effects entry)})))

(defn- lower-builtin-derived
  "Expand a derived builtin.

  Each argument is bound to a fresh local before the expansion is lowered, so
  an argument that is a call or buffer load is evaluated exactly once even when
  the expansion references it more than once (D13).

  The arguments are lowered first and the overload is matched on their actual
  types, because a derived builtin may have more than one signature (`clamp` is
  `:float` and `:int`); the expansion is lowered under the matched signature's
  parameter types and its return type is what the expansion must produce."
  [form env entry]
  (let [expand (:expand entry)
        arg-forms (vec (rest form))
        lowered (mapv #(lower-value % env) arg-forms)
        param-types (mapv #(get-in % [:value :type]) lowered)
        signature (builtins/resolve-signature (:operator entry) param-types)]
    (when-not signature
      (fail "DSP builtin does not support these operand types"
            {:form form :operator (first form)
             :types param-types
             :supported (mapv :params (builtins/signatures (:operator entry)))}))
    (loop [lowered (seq lowered)
           params (seq (:params signature))
           env env
           statements []
           names []]
      (if-let [arg (first lowered)]
        (let [local (fresh-local! env (str (name (:operator entry)) "_arg")
                                  (get-in arg [:value :type]))]
          (expect-type! (first params) (:value arg) form)
          (recur (next lowered)
                 (next params)
                 (assoc-in env [:bindings (:name local)]
                           {:name (:name local) :type (:type local) :kind :local})
                 (into statements
                       (concat (:statements arg)
                               [{:op :declare
                                 :name (:name local)
                                 :type (:type local)
                                 :init (:value arg)}]))
                 (conj names (:name local))))
        (let [expanded (lower-value (expand names) env)]
          (expect-type! (:return signature) (:value expanded) form)
          {:statements (into statements (:statements expanded))
           :value (:value expanded)
           :type (:type expanded)})))))

(defn- lower-builtin
  [form env operator]
  (let [entry (builtins/entry operator)
        arg-forms (vec (rest form))]
    (when-not (builtins/accepts-arity? operator (count arg-forms))
      (fail "DSP builtin has the wrong number of arguments"
            {:form form :operator (first form)
             :expected (builtins/arities operator)
             :actual (count arg-forms)}))
    (case (:kind entry)
      :primitive (lower-builtin-primitive form env entry)
      :derived (lower-builtin-derived form env entry))))

(defn- branch-type
  [form then-fragment else-fragment]
  (let [then-type (:type then-fragment)
        else-type (:type else-fragment)]
    (cond
      (= then-type else-type) then-type
      (= :never then-type) else-type
      (= :never else-type) then-type
      :else (fail "DSP if branches must have the same type"
                  {:form form :then-type then-type :else-type else-type}))))

(defn- block
  [statements]
  {:op :block :statements (vec statements)})

(defn- branch-statements
  [fragment result-local]
  (cond-> (:statements fragment)
    (and result-local (:value fragment))
    (conj {:op :assign
           :name (:name result-local)
           :type (:type result-local)
           :value (:value fragment)
           :effects #{:write-local}})))

(defn- lower-if
  [form env]
  (let [[_ condition-form then-form else-form & extra] form]
    (when (or (nil? condition-form) (nil? then-form) (nil? else-form) extra)
      (fail "DSP if expressions require a condition, then branch, and else branch"
            {:form form}))
    (let [condition (lower-value condition-form env)
          _ (expect-type! :boolean (:value condition) form)
          then-fragment (lower-form then-form env)
          else-fragment (lower-form else-form env)
          type (branch-type form then-fragment else-fragment)
          result-local (when (contains? value-types type)
                         (fresh-local! env "if_result" type))
          declaration (when result-local
                        {:op :declare
                         :name (:name result-local)
                         :type type})
          statement {:op :if
                     :condition (:value condition)
                     :then (block (branch-statements then-fragment result-local))
                     :else (block (branch-statements else-fragment result-local))}
          statements (concat (:statements condition)
                             (when declaration [declaration])
                             [statement])]
      (if (= :record type)
        ;; A record/tuple value is a set of leaves, so an `if` over one joins the
        ;; branches lane by lane: one scalar local per leaf, assigned in each
        ;; branch, and a record built from them afterward (N6/R7b).
        (let [then-leaves (vec (:record-leaves (:value then-fragment)))
              else-leaves (vec (:record-leaves (:value else-fragment)))
              shape (fn [leaves] (mapv (juxt :path :type) leaves))]
          (when-not (= (shape then-leaves) (shape else-leaves))
            (fail "DSP if branches must return matching record or tuple shapes"
                  {:form form :then (shape then-leaves) :else (shape else-leaves)}))
          (let [join-locals (mapv (fn [leaf] (fresh-local! env "if_result" (:type leaf)))
                                  then-leaves)
                declarations (mapv (fn [local]
                                     {:op :declare :name (:name local)
                                      :type (:type local)})
                                   join-locals)
                join-branch
                (fn [fragment]
                  (let [value (:value fragment)
                        [branch-statements record-expression]
                        (if (= :local (:op value))
                          [(vec (:statements fragment)) value]
                          (let [local (fresh-local! env "if_record" :record)]
                            [(conj (vec (:statements fragment))
                                   {:op :declare :name (:name local)
                                    :type :record :init value})
                             {:op :local :name (:name local) :type :record}]))]
                    (block
                     (into branch-statements
                           (mapv (fn [local leaf]
                                   {:op :assign
                                    :name (:name local)
                                    :type (:type local)
                                    :value {:op :project
                                            :value record-expression
                                            :path (:path leaf)
                                            :type (:type leaf)}
                                    :effects #{:write-local}})
                                 join-locals then-leaves)))))
                statement {:op :if
                           :condition (:value condition)
                           :then (join-branch then-fragment)
                           :else (join-branch else-fragment)}
                joined (concat (:statements condition) declarations [statement])]
            (fragment (vec joined)
                      {:op :record
                       :type :record
                       :record-leaves (mapv #(select-keys % [:path :type]) then-leaves)
                       :values (mapv (fn [local]
                                       {:op :local :name (:name local) :type (:type local)})
                                     join-locals)})))
        (case type
          :never {:statements (vec statements) :value nil :type :never}
          :void (void-fragment statements)
          (fragment statements
                    {:op :local :name (:name result-local) :type type}))))))

(defn- lower-let
  [form env]
  (let [[_ raw-bindings & body] form]
    (when-not (vector? raw-bindings)
      (fail "DSP let bindings must be a vector" {:form form}))
    (when (odd? (count raw-bindings))
      (fail "DSP let bindings require name/value pairs" {:form form}))
    (when-not (seq body)
      (fail "DSP let requires a body" {:form form}))
    ;; A tuple destructuring pattern `[a b]` binds a temporary to the tuple and
    ;; each name to one lane read of it (N6). Rewriting here keeps the binding
    ;; loop, and `nth`'s bounds check, the single path.
    ;;
    ;; A symbol init already names the tuple, so no temporary is needed -- and a
    ;; tuple *parameter* must not get one: its storage is the flattened lane
    ;; parameters, so a temporary bound to the parameter's own name would name a
    ;; local with no slot (N6/D13).
    (let [lane-reads (fn [source name]
                       (mapcat (fn [index element]
                                 [element (list 'nth source index)])
                               (range) name))
          bindings (vec (mapcat (fn [[name init]]
                                  (cond
                                    (not (vector? name)) [name init]
                                    (symbol? init) (lane-reads init name)
                                    :else (let [tmp (names/fresh "tuple")]
                                            (into [tmp init]
                                                  (lane-reads tmp name)))))
                                (partition 2 raw-bindings)))]
      (loop [pairs (partition 2 bindings)
             env env
             statements []]
        (if-let [[[name init-form] & remaining] (seq pairs)]
          (do
            (when-not (valid-name? name)
              (fail "DSP local name must be a symbol" {:form form :name name}))
            (when (contains? (:bindings env) name)
              (fail "DSP local names cannot shadow an in-scope binding"
                    {:form form :name name}))
            (if (array-form? init-form)
              (let [binding (array-declaration env name init-form)]
                (recur remaining
                       (assoc-in env [:bindings name] binding)
                       statements))
              (let [init (lower-value init-form env)]
                (cond
                  (= :array-ref (:op (:value init)))
                ;; A place alias: a compile-time name for an existing array.
                  (let [ref (:value init)
                        local {:name name :kind :place
                               :region (:region ref) :base (:base ref)
                               :element (:element ref) :size (:size ref)
                               :type :array}]
                    (recur remaining
                           (assoc-in env [:bindings name] local)
                           (into statements (:statements init))))

                  (= :record (:type (:value init)))
                ;; A record value (multi-output) is one local per leaf: the
                ;; interpreter holds a map, the backends split it when inlining.
                ;; A record *expression* carries its leaves; a tuple parameter
                ;; bound in the environment does not, so its leaves are read back
                ;; from the binding it names (N6/D13).
                  (let [value (:value init)
                        leaves (or (:record-leaves value)
                                   (some-> (value-record-binding env (:name value))
                                           :record-leaves))
                        ir-name (unique-local-name env name)
                        local {:name ir-name :type :record :kind :record-value
                               :record-leaves leaves}
                        declaration {:op :declare
                                     :name ir-name
                                     :type :record
                                     :init value}]
                    (swap! (:locals env) conj (select-keys local [:name :type]))
                    (recur remaining
                           (assoc-in env [:bindings name] local)
                           (into statements (concat (:statements init) [declaration]))))

                  :else
                  (do
                    (when (= :void (:type init))
                      (fail "DSP let cannot bind a void expression"
                            {:form form :name name}))
                    (let [ir-name (unique-local-name env name)
                          local {:name ir-name :type (:type init) :kind :local}
                          declaration {:op :declare
                                       :name ir-name
                                       :type (:type init)
                                       :init (:value init)}]
                      (swap! (:locals env) conj (select-keys local [:name :type]))
                      (recur remaining
                             (assoc-in env [:bindings name] local)
                             (into statements (concat (:statements init) [declaration])))))))))
          (let [body-fragment (lower-forms body env)]
            (assoc body-fragment
                   :statements (into (vec statements)
                                     (:statements body-fragment)))))))))

(defn- field-access
  "Recognize Clojure-style field access.

  `(:field record)` reads a field the way `(:key map)` reads a map entry, and
  `(record :field)` uses the record name in call position. Either way it is a
  two-element list whose head is a keyword and whose argument is a symbol, or
  the reverse. Returns `[record-name path]`, or nil when it is not field
  access."
  [form]
  (when (and (seq? form) (= 2 (count form)))
    (let [[head argument] form]
      (cond
        (and (keyword? head) (symbol? argument)) [argument [head]]
        (and (symbol? head) (keyword? argument)) [head [argument]]
        :else nil))))

(defn- lower-set!
  [form env]
  (let [[_ target value-form & extra] form]
    (when (or extra (nil? value-form))
      (fail "DSP set! requires a target and one value" {:form form}))
    (if-let [[record-name path] (field-access target)]
      (lower-place-store! form record-name path value-form env)
      (let [binding (get-in env [:bindings target])]
        (cond
          ;; A scalar state slot is writable from the body, the same way an
          ;; aggregate slot is written with `state-store`: it is one slot in the
          ;; same state arena. This is how a voice can publish a value the host
          ;; reads back (the builtin `activity` slot is one of these), rather
          ;; than only computing state through `:next`.
          (= :state (:kind binding))
          (do
            (when (> (or (:size binding) 1) 1)
              (fail "DSP set! on aggregate state must use aset"
                    {:form form :name target :size (:size binding)}))
            (reject-constant-store! form binding)
            (let [value (lower-value value-form env)]
              (expect-type! (:type binding) (:value value) form)
              (void-fragment
               (concat (:statements value)
                       [{:op :state-store
                         :state-id (:name binding)
                         :index (:index binding)
                         :size 1
                         :type (:type binding)
                         :value (:value value)
                         :effects #{:write-state}}]))))

          (not (valid-name? target))
          (fail "DSP set! requires a local name or a field place" {:form form})

          (not= :local (:kind binding))
          (fail "DSP set! can only update mutable locals" {:form form :name target})

          :else
          (let [value (lower-value value-form env)]
            (expect-type! (:type binding) (:value value) form)
            (fragment (conj (:statements value)
                            {:op :assign
                             :name target
                             :type (:type binding)
                             :value (:value value)
                             :effects #{:write-local}})
                      {:op :local :name target :type (:type binding)})))))))

(defn- loop-bound
  [form value source]
  (when-not (and (integer? value) (pos? value))
    (fail "DSP loop bounds must be positive integer constants"
          {:form form :value value :source source}))
  (int value))

(defn- lower-while
  [form env]
  (let [[_ condition-form & forms] form
        options (if (map? (last forms)) (last forms) {})
        body-forms (if (map? (last forms)) (butlast forms) forms)
        unknown-options (seq (remove #{:max-iterations} (keys options)))
        bound (cond
                unknown-options
                (fail "DSP while received unknown options"
                      {:form form :options options
                       :unknown-options (vec unknown-options)})
                (contains? options :max-iterations)
                (loop-bound form (:max-iterations options) :explicit)
                (some? (get-in env [:options :loop-bound]))
                (loop-bound form (get-in env [:options :loop-bound]) :option)
                :else nil)]
    (when (or (nil? condition-form) (empty? body-forms))
      (fail "DSP while requires a condition and body" {:form form}))
    (let [condition (lower-value condition-form env)]
      (when (seq (:statements condition))
        (fail "DSP while conditions cannot contain statements" {:form form}))
      (expect-type! :boolean (:value condition) form)
      (let [body (lower-forms body-forms (update env :loop-depth inc))]
        (void-fragment
         [{:op :while
           :condition (:value condition)
           :body (block (:statements body))
           :bound bound}])))))

(defn- lower-loop-control
  [form env operator]
  (when-not (and (= 1 (count form)) (pos? (:loop-depth env)))
    (fail (if (pos? (:loop-depth env))
            "DSP loop control forms take no arguments"
            "DSP loop control forms are only valid inside while loops")
          {:form form :operator operator}))
  {:statements [{:op operator}] :value nil :type :never})

;; ---------------------------------------------------------------------------
;; Control-flow sugar: `when`, `cond`, `case`, `dotimes` (P2)
;;
;; All four lower to the existing IR (`:if`, `:while`, `:let`, `:block`); none
;; adds a backend operation. A branch chain nests each later test inside the
;; previous `:else`, so a test is evaluated only when the ones before it were
;; false, and a value chain joins every branch into one result local exactly as
;; `lower-if` joins two.
;; ---------------------------------------------------------------------------

(defn- chain-block
  "A nested `:if` chain. `clauses` is a seq of `{:condition <fragment> :block
  <block>}` in source order; `else-block` closes the chain. Each condition's
  own statements are nested at its level, so a later test runs only after the
  earlier ones were false."
  [clauses else-block]
  (letfn [(step [clauses]
            (if-let [[clause & more] (seq clauses)]
              (block (concat (:statements (:condition clause))
                             [{:op :if
                               :condition (:value (:condition clause))
                               :then (:block clause)
                               :else (step more)}]))
              else-block))]
    (step clauses)))

(defn- join-branch-types
  "The common type of a conditional chain's branches, or `:void` when there is no
  default. `:never` (a `break`/`continue` branch) does not constrain the join."
  [form fragments has-default?]
  (let [types (distinct (remove #{:never} (map :type fragments)))]
    (cond
      (or (empty? types) (not has-default?)) :void
      (= 1 (count types)) (first types)
      :else (fail "DSP conditional branches must have the same type"
                  {:form form :types (vec types)}))))

(defn- lower-branch-chain
  "Lower a conditional chain. `branches` is a seq of `{:condition <fragment>
  :fragment <fragment>}` in source order and `else-fragment` the default, or nil
  when there is none.

  With a default, every branch (the default included) shares one type and the
  chain yields it through a result local; without one the chain is `:void` and
  each branch's value is discarded."
  [form env branches else-fragment]
  (let [fragments (cond-> (mapv :fragment branches)
                    else-fragment (conj else-fragment))
        type (join-branch-types form fragments (some? else-fragment))]
    (cond
      (= type :void)
      (let [clauses (mapv (fn [{:keys [condition fragment]}]
                            {:condition condition
                             :block (block (:statements fragment))})
                          branches)]
        (void-fragment
         (:statements (chain-block clauses
                                   (block (if else-fragment (:statements else-fragment) []))))))

      (= type :record)
      (fail "DSP conditional branches cannot return a record or tuple" {:form form})

      :else
      (let [result-local (fresh-local! env "branch_result" type)
            declaration {:op :declare :name (:name result-local) :type type}
            clauses (mapv (fn [{:keys [condition fragment]}]
                            {:condition condition
                             :block (block (branch-statements fragment result-local))})
                          branches)
            else-block (block (if else-fragment
                                (branch-statements else-fragment result-local)
                                []))
            chain (chain-block clauses else-block)]
        (fragment (cons declaration (:statements chain))
                  {:op :local :name (:name result-local) :type type})))))

(defn- lower-when
  [form env]
  (let [[_ test & body] form]
    (when (or (nil? test) (empty? body))
      (fail "DSP when requires a test and at least one body form" {:form form}))
    (let [condition (lower-value test env)]
      (expect-type! :boolean (:value condition) form)
      (let [body-fragment (lower-forms body env)]
        (void-fragment
         (:statements
          (chain-block [{:condition condition
                         :block (block (:statements body-fragment))}]
                       (block []))))))))

(defn- lower-cond
  [form env]
  (let [clauses (vec (rest form))]
    (when (or (empty? clauses) (odd? (count clauses)))
      (fail "DSP cond requires an even number of test and expression forms"
            {:form form :clauses clauses}))
    (let [pairs (mapv vec (partition 2 clauses))
          else-indices (keep-indexed (fn [index [test _]]
                                       (when (= :else test) index))
                                     pairs)]
      (when (or (> (count else-indices) 1)
                (and (seq else-indices)
                     (not= (first else-indices) (dec (count pairs)))))
        (fail "DSP cond :else must be the final clause"
              {:form form :clauses clauses}))
      (let [else? (boolean (seq else-indices))
            test-pairs (if else? (subvec pairs 0 (dec (count pairs))) pairs)
            default-form (when else? (second (peek pairs)))]
        (lower-branch-chain
         form env
         (mapv (fn [[test body]]
                 (let [condition (lower-value test env)]
                   (expect-type! :boolean (:value condition) form)
                   {:condition condition
                    :fragment (lower-form body env)}))
               test-pairs)
         (when default-form (lower-form default-form env)))))))

(defn- case-match-values
  "One `case` clause's match keys, normalized to signed 32-bit ints. A key may be
  a list or vector of keys for a multi-value clause."
  [form value]
  (let [values (if (or (vector? value) (seq? value)) (vec value) [value])]
    (when (empty? values)
      (fail "DSP case clause requires at least one match value"
            {:form form :value value}))
    (mapv (fn [value]
            (when-not (and (integer? value) (numbers/int32-in-range? value))
              (fail "DSP case match values must be 32-bit integer constants"
                    {:form form :value value}))
            (numbers/int32 value))
          values)))

(defn- lower-case
  [form env]
  (let [[_ expr-form & clauses] form]
    (when (nil? expr-form)
      (fail "DSP case requires an expression and at least one clause" {:form form}))
    (when (empty? clauses)
      (fail "DSP case requires at least one clause" {:form form}))
    (let [has-default? (odd? (count clauses))
          default-form (when has-default? (last clauses))
          pairs (mapv vec (partition 2 (if has-default? (butlast clauses) clauses)))
          keys (mapcat #(case-match-values form (first %)) pairs)]
      (when-not (= (count keys) (count (distinct keys)))
        (fail "DSP case has duplicate match values after 32-bit normalization"
              {:form form :values (vec keys)}))
      (let [expr (lower-value expr-form env)]
        (expect-type! :int (:value expr) form)
        (let [ir-name (unique-local-name env 'case_value)
              local {:name ir-name :type :int :kind :local}
              declaration {:op :declare :name ir-name :type :int :init (:value expr)}
              env (assoc-in env [:bindings ir-name] local)
              _ (swap! (:locals env) conj (select-keys local [:name :type]))
              branches (mapv (fn [[value body]]
                               (let [test-form (let [values (case-match-values form value)]
                                                 (if (= 1 (count values))
                                                   (list '= ir-name (first values))
                                                   (cons 'or (map
                                                              (fn [value]
                                                                (list '= ir-name value))
                                                              values))))
                                     condition (lower-value test-form env)]
                                 (expect-type! :boolean (:value condition) form)
                                 {:condition condition
                                  :fragment (lower-form body env)}))
                             pairs)
              chain (lower-branch-chain form env branches
                                        (when default-form (lower-form default-form env)))]
          (update chain :statements
                  #(into (vec (concat (:statements expr) [declaration])) %)))))))

(defn- contains-set!?
  "Whether `form` assigns to `target` with `set!` (a nested scope cannot rebind a
  `dotimes` index, so a syntactic walk is exact enough)."
  [form target]
  (cond
    (seq? form) (boolean (or (and (= 'set! (first form)) (= target (second form)))
                             (some #(contains-set!? % target) (rest form))))
    (coll? form) (boolean (some #(contains-set!? % target) form))
    :else false))

(defn- lower-dotimes
  "Lower `(dotimes [sym count] body…)` to the pre-increment loop the plan pins.

  `count` is bound once; the index is a fresh immutable local copying the
  counter before it advances, so `continue` always progresses and no `set!` can
  push the index past its static bound. A constant non-positive count is a
  no-op."
  [form env]
  (let [[_ binding & body] form]
    (when-not (and (vector? binding) (= 2 (count binding)) (symbol? (first binding)))
      (fail "DSP dotimes requires a [name count] binding vector" {:form form}))
    (when (empty? body)
      (fail "DSP dotimes requires at least one body form" {:form form}))
    (let [[index count-form] binding]
      (when (contains? (:bindings env) index)
        (fail "DSP dotimes index cannot shadow an in-scope binding"
              {:form form :name index}))
      (when (contains-set!? (cons 'do body) index)
        (fail "DSP dotimes index cannot be mutated" {:form form :name index}))
      (if (and (integer? count-form) (<= count-form 0))
        (void-fragment [])
        (let [next-name (names/fresh "dotimes_next")
              count-name (names/fresh "dotimes_count")
              bound (when (and (integer? count-form) (pos? count-form)) count-form)
              loop-body (list* 'let [index next-name]
                               (list 'set! next-name (list '+ next-name 1))
                               body)
              ;; `while` takes its options map *last* (`lower-while`), so the
              ;; loop body precedes the explicit bound.
              while-form (apply list 'while (list '< next-name count-name)
                                (concat [loop-body]
                                        (when bound [(array-map :max-iterations bound)])))]
          (lower-value (list 'let [next-name 0 count-name count-form] while-form)
                       env))))))

(defn- int-binary
  [operator left right]
  {:op :binary :operator operator :type :int :left left :right right})

(defn- const-int
  [value]
  {:op :const :type :int :value (long value)})

(defn- region-element-index
  "The flat index of one sample inside a region: `channel*stride + frame + offset`.

  A region is a call-partition state slot (D57), so its addressing is state
  addressing with a channel stride and the current frame — the same shape the lane
  and shared regions use, but per call site. `channel` and `offset` are IR int
  nodes or raw constants; a constant channel (the usual case) is one."
  [channel offset stride frame]
  (let [int-value (fn [x] (if (map? x) x (const-int x)))]
    (int-binary :+ (int-binary :+ (int-binary :* (int-value channel) (const-int stride))
                               (int-value offset))
                frame)))

(defn- region-slot
  "The region backing a buffer id at this point in lowering, or nil.

  A process-shaped module's own buffers are regions (F2), recorded among its
  lowered buffers; a `with-buffers` region name is recorded in `:region-aliases`.
  Both resolve to the same thing: a call-partition state slot with a channel
  stride."
  [env buffer-id]
  (or (get @(:region-aliases env) buffer-id)
      (let [buffer (get-in env [:buffers buffer-id])]
        (when (:region buffer) buffer))))

(defn- lower-int
  [form value env]
  (let [lowered (lower-value value env)]
    (expect-type! :int (:value lowered) form)
    lowered))

(defn- lower-buffer-load
  [form env]
  (let [[_ buffer-id & args] form
        [channel offset] (channel-and-offset form args)]
    (if-let [region (region-slot env buffer-id)]
      ;; A region's samples live in a call-partition state slot, so a region read
      ;; is a state read with the channel folded into the index (F2, D57).
      (let [channel (channel-expression form channel env region)
            offset (lower-int form offset env)]
        (combine-fragments
         [channel offset]
         {:op :state-load
          :state-id (:state-id region)
          :index (:index region)
          :element-index (region-element-index (:value channel) (:value offset)
                                               (:stride region)
                                               (frame-index-node env))
          :size (:size region)
          :type :float
          :effects #{:read-state}}))
      (let [buffer (buffer-access! form env buffer-id #{:input :output})
            channel (channel-expression form channel env buffer)
            index (frame-index form offset env)]
        (when-not (= :float (:type buffer))
          (fail "DSP buffer-load currently requires a :float buffer"
                {:form form :buffer-id buffer-id :type (:type buffer)}))
        (combine-fragments
         [channel index]
         {:op :buffer-load
          :buffer-id buffer-id
          :channel (:value channel)
          :index (:value index)
          :type :float
          :effects #{:read-memory}})))))

(defn- lower-buffer-store
  [form env]
  (let [[_ buffer-id & args] form
        [channel offset value-form]
        (case (count args)
          2 [0 (first args) (second args)]
          3 [(first args) (second args) (nth args 2)]
          (fail "DSP buffer-store requires offset, value, or channel, offset, value"
                {:form form}))]
    (if-let [region (region-slot env buffer-id)]
      (let [channel (channel-expression form channel env region)
            offset (lower-int form offset env)
            value (lower-value value-form env)]
        (expect-type! :float (:value value) form)
        (void-fragment
         (concat (:statements channel)
                 (:statements offset)
                 (:statements value)
                 [{:op :state-store
                   :state-id (:state-id region)
                   :index (:index region)
                   :element-index (region-element-index (:value channel)
                                                        (:value offset)
                                                        (:stride region)
                                                        (frame-index-node env))
                   :size (:size region)
                   :type :float
                   :value (:value value)
                   :effects #{:write-state}}])))
      (let [buffer (buffer-access! form env buffer-id #{:output})
            channel (channel-expression form channel env buffer)
            index (frame-index form offset env)
            value (lower-value value-form env)]
        (when-not (= :float (:type buffer))
          (fail "DSP buffer-store currently requires a :float buffer"
                {:form form :buffer-id buffer-id :type (:type buffer)}))
        (expect-type! :float (:value value) form)
        (void-fragment
         (concat (:statements channel)
                 (:statements index)
                 (:statements value)
                 [{:op :buffer-store
                   :buffer-id buffer-id
                   :channel (:value channel)
                   :index (:value index)
                   :value (:value value)
                   :effects #{:write-memory}}]))))))

(defn- data-descriptor
  "The declared external data buffer `data-id` names, or fail."
  [form env data-id]
  (let [data (get-in env [:data data-id])]
    (when-not data
      (fail "DSP data access refers to an unknown data buffer"
            {:form form :data-id data-id
             :data (vec (sort (keys (:data env))))}))
    data))

(defn- lower-data-index
  "Lower a data buffer's element index to a checked `:int` expression."
  [form index-form env]
  (let [index (lower-value index-form env)]
    (expect-type! :int (:value index) form)
    index))

(defn- lower-data-load
  "`(data-load <id> <index>)`: an element of a host-uploaded typed region."
  [form env]
  (let [[_ data-id index-form] form
        data (data-descriptor form env data-id)]
    (when-not (contains? #{:read :read-write} (:access data))
      (fail "DSP data buffer is not readable"
            {:form form :data-id data-id :access (:access data)}))
    (let [index (lower-data-index form index-form env)]
      (combine-fragments
       [index]
       {:op :data-load
        :data-id data-id
        :element-type (:type data)
        :type (descriptor/data-value-type (:type data))
        :index (:value index)
        :effects #{:read-memory}}))))

(defn- lower-data-store
  "`(data-store <id> <index> <value>)`: write an element of a read-write region."
  [form env]
  (let [[_ data-id index-form value-form] form
        data (data-descriptor form env data-id)]
    (when-not (= :read-write (:access data))
      (fail "DSP data buffer is not writable"
            {:form form :data-id data-id :access (:access data)}))
    (let [index (lower-data-index form index-form env)
          value (lower-value value-form env)]
      (expect-type! (descriptor/data-value-type (:type data)) (:value value) form)
      (void-fragment
       (concat (:statements index)
               (:statements value)
               [{:op :data-store
                 :data-id data-id
                 :element-type (:type data)
                 :type (descriptor/data-value-type (:type data))
                 :index (:value index)
                 :value (:value value)
                 :effects #{:write-memory}}])))))

(defn- lower-data-length
  "`(data-length <id>)`: the host-supplied element count, as an `:int`."
  [form env]
  (let [[_ data-id] form]
    (data-descriptor form env data-id)
    (fragment {:op :data-length
               :data-id data-id
               :type :int
               :effects #{:read-memory}})))

(defn- data-field-access
  "Parse a `data-field`/`data-field-set!` form's selectors into the region, the
  resolved field path, its element offset and the lowered record index.

  Selectors are `[record-index?] field-name+` (`§3.9`). A leading keyword is a
  field, so `(data-field :region :field)` is the single-record shorthand with an
  implicit index 0; anything else is the record index, an `:int`. The field path
  must name a leaf of the region's resolved struct, and the region must be
  struct-typed — its flattened leaves are what make an offset meaningful."
  [form env args]
  (let [[data-id & selectors] args
        data (data-descriptor form env data-id)]
    (when-not (:fields data)
      (fail "DSP data-field requires a struct-typed data region"
            {:form form :data-id data-id :type (:type data)
             :struct (some? (:struct data))}))
    (let [indexed? (not (keyword? (first selectors)))
          index-form (when indexed? (first selectors))
          path (vec (if indexed? (rest selectors) selectors))]
      (when-not (seq path)
        (fail "DSP data-field requires a field name"
              {:form form :data-id data-id}))
      (when-not (every? keyword? path)
        (fail "DSP data-field field names must be keywords"
              {:form form :data-id data-id :path path}))
      (let [offset (get (:index (layout/region-layout (:fields data))) path)]
        (when-not offset
          (fail (str "no field " (str/join "." (map name path))
                     " in a struct-typed data region")
                {:form form :data-id data-id :path path
                 :known (vec (sort (map :name (:fields data))))}))
        {:data data
         :path path
         :offset offset
         :index (when indexed? (lower-data-index form index-form env))}))))

(defn- data-field-index
  "The flat element index for a data-field access: `index * stride + offset`,
  constant-folded when the record index is constant."
  [data offset index]
  (let [stride (long (layout/region-stride (:fields data)))]
    (if (nil? index)
      (fragment {:op :const :type :int :value (long offset)})
      (if-let [value (constant-index index)]
        (fragment (:statements index)
                  {:op :const :type :int :value (+ (* (long value) stride)
                                                   (long offset))})
        (fragment (:statements index)
                  {:op :binary :operator :+
                   :left {:op :binary :operator :*
                          :left (:value index)
                          :right {:op :const :type :int :value stride}
                          :type :int}
                   :right {:op :const :type :int :value (long offset)}
                   :type :int})))))

(defn- lower-data-field
  "`(data-field <region> [index] <field>+ [<nested>…])`: a field of a struct-typed
  data region (`§3.9`). Lowers to a `:data-load` at the folded element index, so
  the backends see exactly what `data-load` always gave them."
  [form env]
  (let [[_ & args] form
        {:keys [data offset index]} (data-field-access form env args)]
    (when-not (contains? #{:read :read-write} (:access data))
      (fail "DSP data buffer is not readable"
            {:form form :data-id (:name data) :access (:access data)}))
    (let [index (data-field-index data offset index)]
      (combine-fragments
       [index]
       {:op :data-load
        :data-id (:name data)
        :element-type (:type data)
        :type (descriptor/data-value-type (:type data))
        :index (:value index)
        :effects #{:read-memory}}))))

(defn- lower-data-field-set!
  "`(data-field-set! <region> [index] <field>+ value)`: write a field of a
  read-write struct-typed data region (`§3.9`)."
  [form env]
  (let [[_ & args] form
        value-form (last args)
        {:keys [data offset index]} (data-field-access form env (butlast args))]
    (when-not (= :read-write (:access data))
      (fail "DSP data buffer is not writable"
            {:form form :data-id (:name data) :access (:access data)}))
    (let [index (data-field-index data offset index)
          value (lower-value value-form env)
          value-type (descriptor/data-value-type (:type data))]
      (expect-type! value-type (:value value) form)
      (void-fragment
       (concat (:statements index) (:statements value)
               [{:op :data-store
                 :data-id (:name data)
                 :element-type (:type data)
                 :type value-type
                 :index (:value index)
                 :value (:value value)
                 :effects #{:write-memory}}])))))

(defn- resolve-with-buffers
  "Resolve a `with-buffers` form against the linked modules.

  Returns `{:function-id id :regions {callee-buffer-id caller-buffer-id}}`. The
  bare-keyword sugar names a callee's single output buffer; a map form must name
  every output buffer, so a region is never silently left unbound (D57)."
  [form env]
  (let [[_ bindings call-form] form]
    (when-not (and (seq? call-form) (= 'dsp/call (first call-form)))
      (fail "with-buffers must wrap a resolved call" {:form form}))
    (let [function-id (second call-form)
          callee (get (:modules env) function-id)]
      (when-not callee
        (fail "with-buffers refers to an unknown linked function"
              {:form form :function-id function-id}))
      (let [outputs (filterv #(= :output (:direction %)) (:buffers callee))
            output-ids (mapv :id outputs)]
        (cond
          (keyword? bindings)
          (do (when-not (= 1 (count outputs))
                (fail (str "with-buffers sugar requires a callee with exactly one "
                           "output buffer; use a map of buffer names")
                      {:form form :function-id function-id
                       :output-buffers output-ids}))
              {:function-id function-id
               :regions {(first output-ids) bindings}})

          (map? bindings)
          (do (when-not (= (set (keys bindings)) (set output-ids))
                (fail "with-buffers must bind exactly the callee's output buffers"
                      {:form form :function-id function-id
                       :output-buffers output-ids :bindings (vec (keys bindings))}))
              {:function-id function-id :regions bindings})

          :else
          (fail "with-buffers requires a buffer name or a map of buffer names"
                {:form form :bindings bindings}))))))

(defn- lower-with-buffers
  "Lower `(with-buffers <binding> <call>)`.

  The call allocates the callee's state partition (D19), and the callee's output
  buffers are regions inside it (F2, D57). Binding them is therefore pure
  bookkeeping: each region name becomes an alias for the callee's rebased state
  slot, which a later `buffer-load` resolves. Nothing is passed to the call --
  the region *is* the callee's own partition state."
  [form env]
  (let [call-form (nth form 2)
        {:keys [function-id regions]} (resolve-with-buffers form env)
        call (lower-value call-form env)
        ;; A `:void` callee returns no value, so its call node lives in the
        ;; fragment's statements as an expression statement; a value-returning
        ;; callee keeps it as the fragment value. Either way the call node is
        ;; what carries the call site's `:state-base`.
        call-node (or (:value call)
                      (some (fn [statement]
                              (when (and (= :expression (:op statement))
                                         (= :call (get-in statement [:value :op])))
                                (:value statement)))
                            (:statements call)))
        base (long (or (:state-base call-node) 0))
        slots (:region-slots (get (:modules env) function-id))]
    (doseq [[callee-buffer region-name] regions]
      (let [slot (get slots callee-buffer)]
        (when-not slot
          (fail "with-buffers names a buffer the callee did not lower as a region"
                {:form form :buffer callee-buffer}))
        (when (contains? @(:region-aliases env) region-name)
          (fail "with-buffers binds a region name twice"
                {:form form :region region-name}))
        (swap! (:region-aliases env) assoc region-name
               (assoc slot :state-id callee-buffer :id region-name
                      :index (+ base (long (:index slot)))))))
    call))

(defn- reject-constant-store!
  "Constant tables and records are materialized at initialization only."
  [form binding]
  (when (:constant binding)
    (fail "DSP constant tables and records are read-only"
          {:form form :state (:name binding)})))

(defn- aggregate-state-binding!
  [form env state-id]
  (let [binding (get-in env [:bindings state-id])]
    (when-not (= :state (:kind binding))
      (fail "DSP state access requires a declared state name"
            {:form form :state state-id}))
    (when-not (> (or (:size binding) 1) 1)
      (fail "indexed state access requires aggregate state"
            {:form form :state state-id :size (:size binding)}))
    binding))

(defn- aggregate-state-index
  [form env binding index-form]
  (let [index (lower-value index-form env)]
    (expect-type! :int (:value index) form)
    (when (and (= :const (get-in index [:value :op]))
               (or (neg? (get-in index [:value :value]))
                   (>= (get-in index [:value :value]) (:size binding))))
      (fail "DSP aggregate state index is outside the declared range"
            {:form form :state (:name binding) :size (:size binding)
             :index (get-in index [:value :value])}))
    index))

(defn- lower-state-load
  [form env]
  (let [[_ state-id index-form & extra] form]
    (when (or (not (symbol? state-id)) (nil? index-form) extra)
      (fail "state-load requires an aggregate state name and one integer index"
            {:form form}))
    (let [binding (aggregate-state-binding! form env state-id)
          index (aggregate-state-index form env binding index-form)]
      (fragment (:statements index)
                {:op :state-load
                 :state-id (:name binding)
                 :index (:index binding)
                 :element-index (:value index)
                 :size (:size binding)
                 :type (:type binding)
                 :effects #{:read-state}}))))

(defn- lower-state-store
  [form env]
  (let [[_ state-id index-form value-form & extra] form]
    (when (or (not (symbol? state-id)) (nil? index-form) (nil? value-form) extra)
      (fail "state-store requires an aggregate state name, integer index, and value"
            {:form form}))
    (let [binding (aggregate-state-binding! form env state-id)
          index (aggregate-state-index form env binding index-form)
          value (lower-value value-form env)]
      (reject-constant-store! form binding)
      (expect-type! (:type binding) (:value value) form)
      (void-fragment
       (concat (:statements index) (:statements value)
               [{:op :state-store
                 :state-id (:name binding)
                 :index (:index binding)
                 :element-index (:value index)
                 :size (:size binding)
                 :type (:type binding)
                 :value (:value value)
                 :effects #{:write-state}}])))))

(defn- lower-store-special
  "Store a builtin, host-readable slot: `(store-special :activity value)`.

  `effective-state` already added the slot to the definition's state, so this is
  an ordinary scalar store. A module that writes a special slot gets its own,
  private to its call site; only the process entry's are exposed in the ABI."
  [form env]
  (let [[_ id value-form & extra] form]
    (when (or (not (keyword? id)) (nil? value-form) extra)
      (fail "store-special requires a special slot id and one value"
            {:form form :special id}))
    (let [name (symbol (name id))
          binding (get-in env [:bindings name])]
      (when-not (and (= :state (:kind binding)) (= id (:special binding)))
        (fail "store-special is only available for a declared special slot"
              {:form form :special id}))
      (reject-constant-store! form binding)
      (let [value (lower-value value-form env)]
        (expect-type! (:type binding) (:value value) form)
        (void-fragment
         (concat (:statements value)
                 [{:op :state-store
                   :state-id (:name binding)
                   :index (:index binding)
                   :size 1
                   :type (:type binding)
                   :value (:value value)
                   :effects #{:write-state}}]))))))

(defn- array-form?
  [form]
  (and (seq? form) (= 'array (first form))))

(defn- array-declaration
  "Declare a fixed-size local array in the instance's scratch region.

  Arrays get distinct logical slots and their offsets continue after persistent
  state. The declaration emits no runtime statement: the region is zeroed when
  the instance is created and retains its contents between frames, so a scratch
  array must be written before it is read within a frame."
  [env name init-form]
  (let [[_ element size & extra] init-form]
    (when (or extra
              (not (contains? #{:float :int} element))
              (not (and (integer? size) (pos? size))))
      (fail "array requires a :float or :int element type and a positive constant size"
            {:form init-form :name name :element element :size size}))
    (let [{:keys [next]} @(:scratch env)
          entry {:name name :type element :size size :index next}]
      (swap! (:scratch env)
             (fn [scratch]
               (-> scratch
                   (assoc :next (+ next size))
                   (update :entries conj entry))))
      (assoc entry :kind :array))))

(defn- reject-constant-place!
  [form ref]
  (when (:constant ref)
    (fail "DSP constant tables and records are read-only" {:form form})))

(defn- place-index
  "Lower an array index and check a constant one against the place's length."
  [form ref index-form env]
  (let [index (lower-value index-form env)]
    (expect-type! :int (:value index) form)
    (when (and (= :const (get-in index [:value :op]))
               (or (neg? (get-in index [:value :value]))
                   (>= (get-in index [:value :value]) (:size ref))))
      (fail "DSP array index is outside the declared range"
            {:form form :size (:size ref)
             :index (get-in index [:value :value])}))
    index))

(defn- array-place
  "Lower an `aget`/`aset` target to its `:array-ref` fragment."
  [form env target]
  (let [value (lower-value target env)]
    (when-not (= :array-ref (:op (:value value)))
      (fail "DSP array access requires an array place"
            {:form form :target target}))
    value))

(declare field-element-count field-leaf! leaf-load leaf-store)

(defn- record-array-binding
  "The `:record` binding named `name` when it is an array of records, else nil.

  Such a binding is not one array place (`record-array-ref` declines it), so
  `aget`/`aset` resolve the two indices through the record accessors."
  [env name]
  (when (symbol? name)
    (let [binding (get-in env [:bindings name])]
      (when (and (= :record (:kind binding)) (> (or (:size binding) 1) 1))
        binding))))

(defn- record-array-field!
  "The single array field of a record array, or fail naming the candidates."
  [form binding]
  (let [fields (filterv #(> (field-element-count true %) 1) (:leaves binding))]
    (when-not (= 1 (count fields))
      (fail "a record array's array access needs exactly one array field; name one with field"
            {:form form :state (:name binding)
             :array-fields (mapv :path fields)}))
    (first fields)))

(defn- lower-array-load
  [form env]
  (let [[_ target & arguments] form]
    (when (nil? target)
      (fail (str (first form) " requires an array place and one integer index")
            {:form form}))
    (if-let [binding (record-array-binding env target)]
      ;; `(aget voices i k)` — the terse spelling of `(get-field voices i :field k)`.
      (let [[record-index element-index & extra] arguments]
        (when (or (nil? element-index) extra)
          (fail "a record array's array access takes a record index and an element index"
                {:form form :state (:name binding)}))
        (leaf-load binding (field-leaf! form env binding
                                        {:record-index record-index
                                         :path (:path (record-array-field! form binding))
                                         :element-index element-index})))
      (let [[index-form & extra] arguments]
        (when (or (nil? index-form) extra)
          (fail (str (first form) " requires an array place and one integer index")
                {:form form}))
        (let [place (array-place form env target)
              ref (:value place)
              index (place-index form ref index-form env)]
          (fragment (concat (:statements place) (:statements index))
                    (if (= :scratch (:region ref))
                      {:op :array-load
                       ;; Name the scratch array so a dynamic-index diagnostic
                       ;; can point at it (CURRENT_STATUS bug 6).
                       :array-id (:array-id ref)
                       :index (:base ref)
                       :element-index (:value index)
                       :size (:size ref)
                       :type (:element ref)
                       :effects #{:read-memory}}
                      {:op :state-load
                       :state-id (:state-id ref)
                       :index (:base ref)
                       :element-index (:value index)
                       :size (:size ref)
                       :type (:element ref)
                       :effects #{:read-state}})))))))

(defn- lower-array-store
  [form env]
  (let [[_ target & arguments] form]
    (when (nil? target)
      (fail (str (first form) " requires an array place, integer index, and value")
            {:form form}))
    (if-let [binding (record-array-binding env target)]
      ;; `(aset voices i k v)` — the terse spelling of `(set-field! ...)`.
      (let [[record-index element-index value-form & extra] arguments]
        (when (or (nil? value-form) extra)
          (fail (str "a record array's array access takes a record index, an"
                     " element index, and a value")
                {:form form :state (:name binding)}))
        (let [resolved (field-leaf! form env binding
                                    {:record-index record-index
                                     :path (:path (record-array-field! form binding))
                                     :element-index element-index})
              value (lower-value value-form env)]
          (reject-constant-store! form binding)
          (expect-type! (:type (:leaf resolved)) (:value value) form)
          (leaf-store binding resolved value)))
      (let [[index-form value-form & extra] arguments]
        (when (or (nil? index-form) (nil? value-form) extra)
          (fail (str (first form) " requires an array place, integer index, and value")
                {:form form}))
        (let [place (array-place form env target)
              ref (:value place)
              index (place-index form ref index-form env)
              value (lower-value value-form env)]
          (reject-constant-place! form ref)
          (expect-type! (:element ref) (:value value) form)
          (void-fragment
           (concat (:statements place) (:statements index) (:statements value)
                   (if (= :scratch (:region ref))
                     [{:op :array-store
                       :array-id (:array-id ref)
                       :index (:base ref)
                       :element-index (:value index)
                       :size (:size ref)
                       :type (:element ref)
                       :value (:value value)
                       :effects #{:write-memory}}]
                     [{:op :state-store
                       :state-id (:state-id ref)
                       :index (:base ref)
                       :element-index (:value index)
                       :size (:size ref)
                       :type (:element ref)
                       :value (:value value)
                       :effects #{:write-state}}]))))))))

(defn- entry-state-hint
  "The sentence that says *whose* state an unresolvable name is, or nil when the
  name is not the entry's at all.

  A callee that names the entry's state without being `^:process-scoped` is
  almost always a definition that meant to borrow it: the name is real, and the
  marker is what is missing. The two refusals such a name can produce — a bare
  symbol (a scalar slot or a record name) and a field access — both say so."
  [env name]
  (when (contains? (:entry-bindings env) name)
    (str "`" name "` is the entry process's state, so the definition that names it"
         " must take a `dsp/defstruct`-typed parameter — `{:name p :struct s}` —"
         " to address it (or still say `^:process-scoped`, Ext 3)")))

(defn- record-binding!
  [form env name]
  (let [binding (get-in env [:bindings name])]
    (when-not (= :record (:kind binding))
      (let [hint (entry-state-hint env name)]
        (fail (if hint
                (str "DSP field access requires a declared state record: " hint)
                "DSP field access requires a declared state record")
              (cond-> {:form form :state name}
                hint (assoc :entry-state name)))))
    binding))

(defn- value-record-binding
  "The `:record-value` binding named `name`, if any (a multi-output result)."
  [env name]
  (let [binding (get-in env [:bindings name])]
    (when (= :record-value (:kind binding)) binding)))

(defn- project-record-value
  [form binding path]
  (let [leaf (some #(when (= (vec (:path %)) (vec path)) %) (:record-leaves binding))]
    (when-not leaf
      (fail "DSP record value has no such field"
            {:form form :record (:name binding) :field (vec path)
             :fields (mapv :path (:record-leaves binding))}))
    (fragment []
              (if-let [local (:local leaf)]
                ;; A tuple *parameter* is passed as flattened lanes, so its leaf
                ;; is already a local: no record value is materialized (N6).
                {:op :local :name local :type (:type leaf)}
                (if-let [expression (:expression leaf)]
                  ;; A tuple *input* reads one buffer channel per lane, so its
                  ;; leaf is the read itself (N6/R7e).
                  expression
                  {:op :project
                   :value {:op :local :name (:name binding) :type :record}
                   :path (:path leaf)
                   :type (:type leaf)})))))

(defn- lower-tuple-value
  "Lower a tuple literal `[e0 e1 …]` into the same multi-output product a record
  value is: one positional lane per element (N6). An empty tuple is refused."
  [form env]
  (when (empty? form)
    (fail "DSP tuple values must contain at least one element" {:form form}))
  (let [elements (mapv #(lower-value % env) form)]
    (doseq [element elements]
      (expect-type! :float (:value element) form))
    (fragment (mapcat :statements elements)
              {:op :record
               :type :record
               :record-leaves (mapv (fn [index] {:path [index] :type :float})
                                    (range (count form)))
               :values (mapv :value elements)})))

(defn- lower-nth
  "Lower the tuple reader `(nth t i)`: a constant, in-range lane projection.

  `t` must name a tuple value: a `let`-bound tuple (or record), or a tuple
  *parameter*, which is passed as flattened lanes (N6). The width is known at
  compile time in either case."
  [form env]
  (let [[_ tuple-form index-form & extra] form]
    (when (or (nil? tuple-form) (nil? index-form) extra)
      (fail "DSP nth requires a tuple value and one index" {:form form}))
    (when-not (and (integer? index-form) (not (neg? index-form)))
      (fail "DSP nth index must be a constant non-negative integer"
            {:form form :index index-form}))
    (let [binding (and (symbol? tuple-form) (value-record-binding env tuple-form))]
      (when-not binding
        (fail "DSP nth requires a tuple bound in a let"
              {:form form :tuple tuple-form}))
      (let [leaves (:record-leaves binding)]
        (when (>= index-form (count leaves))
          (fail "DSP nth index is out of range"
                {:form form :index index-form :count (count leaves)}))
        (project-record-value form binding [index-form])))))

(defn- field-selectors
  "Split field selectors into an optional record index, a field path, and an
  optional element index.

  Selectors are `[record-index?] field-name+ [element-index?]`; a leading or
  trailing non-keyword selector is the record index or the element index."
  [form selectors]
  (let [selectors (vec selectors)
        [record-index selectors] (if (and (seq selectors)
                                          (not (keyword? (first selectors))))
                                   [(first selectors) (subvec selectors 1)]
                                   [nil selectors])
        [element-index selectors] (if (and (seq selectors)
                                           (not (keyword? (peek selectors))))
                                    [(peek selectors) (pop selectors)]
                                    [nil selectors])]
    (when (or (empty? selectors) (not (every? keyword? selectors)))
      (fail "DSP field access requires field names and optional indices"
            {:form form :selectors selectors}))
    {:record-index record-index :path selectors :element-index element-index}))

(defn- field-element-count
  "The number of elements one record owns of `leaf`'s field.

  An array of records that owns an array field carries its per-record element
  count as `:stride` (the leaf's own size is then the whole flat block);
  otherwise the leaf's size is the element count (a scalar record's array field)
  or 1."
  [record-array? leaf]
  (if record-array?
    (or (:stride leaf) 1)
    (or (:size leaf) 1)))

(defn- lower-index
  "Lower a field index and check that it is an integer."
  [form env index-form]
  (let [index (lower-value index-form env)]
    (expect-type! :int (:value index) form)
    index))

(defn- constant-index
  "The integer value of a lowered index when it is constant, else nil."
  [index]
  (when (= :const (get-in index [:value :op]))
    (get-in index [:value :value])))

(defn- fold-index
  "Fold a lowered record index and a lowered element index into one flat element
  index.

  An array of records that owns an array field is laid out strided: record `i`
  owns `stride` slots, so element `k` of record `i` sits at `i * stride + k`.
  Folding here keeps the backends unchanged — a leaf still has one constant base
  offset and one element index. A record parameter's view (`§3.2`) folds the
  record index the caller's argument selected the same way, so a callee needs no
  new addressing form. Both dimensions are checked when they are constant; a
  dynamic one is the interpreter's development-time check."
  [form binding leaf record-index element-index]
  (let [stride (long (field-element-count true leaf))
        records (long (:size binding))
        record-value (constant-index record-index)
        element-value (constant-index element-index)]
    (when (and record-value (or (neg? record-value) (>= record-value records)))
      (fail "DSP record index is outside the declared range"
            {:form form :state (:name binding) :record-index record-value
             :records records}))
    (when (and element-value (or (neg? element-value) (>= element-value stride)))
      (fail "DSP array index is outside the declared range"
            {:form form :state (:name binding) :element-index element-value
             :size stride}))
    (fragment (vec (concat (:statements record-index) (:statements element-index)))
              (if (and record-value element-value)
                ;; A fully constant access stays constant, so the host sees an
                ;; index and the access never reports a dynamic diagnostic.
                {:op :const :type :int
                 :value (+ (* record-value stride) element-value)}
                {:op :binary :operator :+
                 :left {:op :binary :operator :*
                        :left (:value record-index)
                        :right {:op :const :type :int :value stride}
                        :type :int}
                 :right (:value element-index)
                 :type :int}))))

(defn- field-leaf!
  "Resolve a parsed field access.

  Selectors are `[record-index?] field-name+ [element-index?]`. For a scalar
  record owning an array field the element index is the flat index and no element
  index is an array place (see `leaf-array-ref`); for an array of records the
  record index selects the record, and an array field takes both indices, folded
  by `fold-index`.

  A record/record-array parameter (`§3.2`) is a *view* of the entry's own record:
  `:single?` says it names one record, so no explicit record index is accepted and
  the record index is the view's own `:index` — the element the caller's argument
  selected. `:array?` still comes from the root, so a view of an array element
  addresses the same strided leaves the entry does. Returns `{:leaf ... :index
  ...}`, or `{:place? true}` for an array place."
  [form env binding parsed]
  (let [path (:path parsed)
        leaf (get (:leaf-index binding) path)]
    (when-not leaf
      (fail "DSP field path does not exist in the record"
            {:form form :state (:name binding) :path path}))
    (let [record-array? (boolean (:array? binding))
          single? (boolean (:single? binding))
          array-field? (> (field-element-count record-array? leaf) 1)
          explicit-record-index (:record-index parsed)
          element-index (:element-index parsed)
          record-index (cond
                         single? (:index binding)
                         (and record-array? explicit-record-index)
                         (lower-index form env explicit-record-index)
                         :else nil)]
      (when (and single? explicit-record-index)
        (fail "a record parameter is a single record, not an array"
              {:form form :state (:name binding) :path path}))
      (when (and (not record-array?) explicit-record-index)
        (fail "a scalar record has no record index"
              {:form form :state (:name binding) :path path}))
      (when (and record-array? (not single?) (nil? explicit-record-index))
        (fail "a record array's field needs a record index"
              {:form form :state (:name binding) :path path}))
      (when (and element-index (not array-field?))
        (fail "scalar field access does not take an element index"
              {:form form :state (:name binding) :path path}))
      (when (and record-array? array-field? (nil? element-index))
        (fail "a record array's array field needs an element index"
              {:form form :state (:name binding) :path path}))
      (cond
        ;; An array of records owning an array field: both indices, folded.
        (and record-array? array-field?)
        {:leaf leaf
         :index (fold-index form binding leaf record-index
                            (lower-index form env element-index))}

        ;; A scalar record owning an array field: no element index is the whole
        ;; field as a place.
        (and (not record-array?) array-field?)
        (if (nil? element-index)
          {:leaf leaf :place? true}
          {:leaf leaf :index (lower-index form env element-index)})

        ;; An array of records with a scalar field: the record index is flat.
        record-array?
        {:leaf leaf :index record-index}

        ;; A scalar field: there is no index to speak of.
        :else {:leaf leaf}))))

(defn- leaf-load
  "A `:state-load` for a resolved field access."
  [binding {:keys [leaf index]}]
  (fragment (:statements index)
            {:op :state-load
             :state-id (or (:state-id binding) (:name binding))
             :index (:offset leaf)
             :element-index (:value index)
             :size (:size leaf)
             :type (:type leaf)
             :effects #{:read-state}}))

(defn- leaf-store
  "A `:state-store` for a resolved field access and a lowered value."
  [binding {:keys [leaf index]} value]
  (void-fragment
   (concat (:statements index) (:statements value)
           [{:op :state-store
             :state-id (or (:state-id binding) (:name binding))
             :index (:offset leaf)
             :element-index (:value index)
             :size (:size leaf)
             :type (:type leaf)
             :value (:value value)
             :effects #{:write-state}}])))

(defn- leaf-array-ref
  "An `:array-ref` place for a record's array field."
  [binding leaf]
  {:op :array-ref :type :array :region :state
   :state-id (or (:state-id binding) (:name binding))
   :base (:offset leaf) :element (:type leaf) :size (:size leaf)
   :constant (boolean (:constant binding))})

;; ---------------------------------------------------------------------------
;; Record/record-array parameters (§3.2)
;; ---------------------------------------------------------------------------

(defn- struct-name-at
  "The struct name a record binding's relative `path` names, or nil.

  The binding's own struct for the empty path, and a nested sub-record's
  otherwise (`§3.1`)."
  [binding path]
  (if (seq path)
    (get (:sub-records binding) (vec path))
    (:struct-name binding)))

(defn- repath-record-binding
  "The view of `binding` restricted to the sub-record `path`.

  `binding` is an entry record binding whose leaves carry arena-relative offsets;
  the view re-paths the leaves and sub-records under `path` so a callee reads
  `(:field p)` where the entry reads `(:field root)` (`§3.2`)."
  [form binding path]
  (if (empty? path)
    binding
    (let [n (count path)
          under? (fn [leaf-path]
                   (and (>= (count leaf-path) n)
                        (= path (subvec (vec leaf-path) 0 n))))
          leaves (into []
                       (keep (fn [leaf]
                               (when (under? (:path leaf))
                                 (assoc leaf :path (subvec (vec (:path leaf)) n)))))
                       (:leaves binding))
          sub-records (into {}
                            (keep (fn [[sub-path struct-name]]
                                    (let [sub-path (vec sub-path)]
                                      (when (and (> (count sub-path) n)
                                                 (= path (subvec sub-path 0 n)))
                                        [(subvec sub-path n) struct-name]))))
                            (:sub-records binding))]
      (when (empty? leaves)
        (fail "DSP record reference names a missing sub-record"
              {:form form :state (:name binding) :path (vec path)}))
      (assoc binding
             :path (vec path)
             :leaves leaves
             :leaf-index (into {} (map (fn [leaf] [(:path leaf) leaf])) leaves)
             :sub-records sub-records
             :struct-name (struct-name-at binding path)))))

(defn- record-param-binding
  "The binding a record/record-array parameter sees.

  `entry-binding` is the entry record the view is founded on, `path` the
  sub-record within it, `single?` whether the parameter names one record (not an
  array), and `index` the lowered record index a single record selected out of an
  array carries."
  [form entry-binding path single? index]
  (let [view (repath-record-binding form entry-binding path)]
    (assoc view
           :single? (boolean single?)
           :index index)))

(defn- record-binding-source
  [form env name]
  (let [binding (get-in env [:bindings name])]
    (when-not (= :record (:kind binding))
      (let [hint (entry-state-hint env name)]
        (fail (if hint
                (str "DSP record argument requires a declared record: " hint)
                (str "DSP record argument requires a declared record or"
                     " record-array parameter"))
              (cond-> {:form form :name name}
                hint (assoc :entry-state name)))))
    binding))

(defn- append-record-selectors
  "Extend a parsed record reference with sub-record `selectors`.

  `record-index`, when present, is the record index an array element is selected
  by; the base may itself be one (a nested projection of an element)."
  [form base selectors record-index]
  (let [source (:source base)
        already-single? (:single? base)
        index (or record-index (:index base))]
    (when (and (seq selectors) (not already-single?) (nil? record-index))
      (fail (str "DSP record argument selects a sub-record of a record array"
                 " without a record index")
            {:form form :state (:name source)}))
    (when (and record-index (not (:array? source)))
      (fail "DSP record argument supplies a record index for a scalar record"
            {:form form :state (:name source)}))
    {:source source
     :selectors (into (vec (:selectors base)) selectors)
     :index index
     :single? true}))

(defn- record-reference
  "Parse an argument form as a reference to a record, sub-record, or one element
  of a record array (`§3.2`).

  Returns `{:source <binding> :selectors [keywords relative to source] :index
  <fragment or nil> :single? bool}`. The root, full path, and struct name are
  derived from it for the specialization key and the type check."
  [form env]
  (cond
    (symbol? form)
    (let [binding (record-binding-source form env form)]
      {:source binding :selectors []
       ;; A record-parameter view carries the element index its call site fixed;
       ;; a plain entry record has none.
       :index (:index binding)
       :single? (boolean (:single? binding))})

    (and (seq? form) (= 'record-at (first form)))
    (let [[_ arr idx & extra] form]
      (when (or (nil? arr) (nil? idx) extra)
        (fail "DSP record-at requires a record array and one index" {:form form}))
      (let [binding (record-binding-source form env arr)]
        (when-not (and (:array? binding) (not (:single? binding)))
          (fail "DSP record-at requires a record array" {:form form :name arr}))
        {:source binding :selectors []
         :index (lower-index form env idx) :single? true}))

    (and (seq? form) (= 'get-field (first form)))
    (let [[_ source & selectors] form
          base (record-reference source env)
          selectors (vec selectors)
          [record-index selectors]
          (if (and (seq selectors) (not (keyword? (first selectors))))
            [(lower-index form env (first selectors)) (vec (rest selectors))]
            [nil selectors])]
      (when-not (every? keyword? selectors)
        (fail "DSP record argument get-field takes only field names"
              {:form form :selectors selectors}))
      (append-record-selectors form base selectors record-index))

    (and (seq? form) (= 2 (count form)) (keyword? (first form)))
    (append-record-selectors form (record-reference (second form) env)
                             [(first form)] nil)

    (and (seq? form) (= 2 (count form))
         (symbol? (first form)) (keyword? (second form)))
    (append-record-selectors form (record-reference (first form) env)
                             [(second form)] nil)

    :else
    (fail (str "DSP record argument names a record, a sub-record, or one element"
               " of a record array")
          {:form form})))

(defn- record-reference-path
  [reference]
  (into (vec (:path (:source reference))) (:selectors reference)))

(defn- record-reference-struct-name
  [reference]
  (struct-name-at (:source reference) (:selectors reference)))

(defn- record-reference-root
  [reference]
  (:root (:source reference)))

(defn- check-record-argument!
  "Refuse a record argument whose struct or array-ness does not match the
  parameter it is passed to."
  [form param reference]
  (let [expected (:struct-name param)
        actual (record-reference-struct-name reference)]
    (when-not (= expected actual)
      (fail "DSP record argument's struct does not match the parameter's"
            {:form form :parameter (:name param)
             :expected expected :actual actual}))
    (when-not (= (boolean (:array? param)) (not (boolean (:single? reference))))
      (fail (if (:array? param)
              "DSP record parameter expects an array of records"
              "DSP record parameter expects a single record")
            {:form form :parameter (:name param)}))))

(defn- record-param-signature
  "The canonical specialization key of a call to a record-parameter callee.

  Every record parameter is described by its root entry record, the sub-record
  path within it, whether it carries a dynamic element index, and whether it is
  an array — the facts that decide the callee's bindings. Two call sites whose
  descriptions agree share one specialization (`§3.2`)."
  [function-id declared references]
  [function-id
   (mapv (fn [param reference]
           (when (:struct param)
             [(record-reference-root reference)
              (record-reference-path reference)
              (some? (:index reference))
              (boolean (:single? reference))]))
         declared references)])

(defn- hoist-arguments
  "Hoist every computed argument into a fresh local, so a call passes locals and a
  side-effecting argument is evaluated once."
  [env arguments]
  (reduce (fn [[statements values] arg]
            (if (contains? #{:local :const} (:op arg))
              [statements (conj values arg)]
              (let [local (fresh-local! env "argument" (:type arg))]
                [(conj statements
                       {:op :declare :name (:name local) :type (:type local)
                        :init arg})
                 (conj values {:op :local :name (:name local) :type (:type local)})])))
          [[] []]
          arguments))

(defn- hoist-fragments
  "Hoist lowered *argument fragments*, keeping each fragment's own statements.

  `hoist-arguments` takes values, so a caller that passes `(mapv :value args)`
  drops the statements of any argument that lowered to a compound fragment — an
  `if`, say, which declares the local its value names. The dropped declare left
  the call referring to a local that was never emitted (`JVM local has no
  slot`).

  Each fragment's statements are emitted in argument order, then a value that is
  still computed is hoisted; a fragment whose value is already a local or a
  constant contributes just its statements."
  [env fragments]
  (reduce (fn [[statements values] fragment]
            (let [[hoisted-statements hoisted-values]
                  (hoist-arguments env [(:value fragment)])]
              [(into statements (concat (:statements fragment) hoisted-statements))
               (into values hoisted-values)]))
          [[] []]
          fragments))

(defn- emit-record-param-call
  [env declared references scalar-args spec-id return-type]
  (let [index-args (into []
                         (keep (fn [[param reference]]
                                 (when (and (:struct param) (some? (:index reference)))
                                   (:index reference))))
                         (map vector declared references))
        [index-statements index-values] (hoist-fragments env index-args)
        [scalar-statements scalar-values] (hoist-fragments env scalar-args)
        callee-effects (get-in @(:record-spec-irs env) [spec-id :effects] #{})
        call {:op :call
              :function-id spec-id
              :args (into (vec scalar-values) (vec index-values))
              :type (if (= :void return-type) :void return-type)
              :state-base 0
              ;; A record-param specialization addresses the entry's state at
              ;; absolute indices; inlining would rebase them by D19, so it is
              ;; never copied into its call sites.
              :inline false
              :effects (into #{:call} callee-effects)}]
    (if (= :void return-type)
      (void-fragment (vec (concat scalar-statements index-statements
                                  [{:op :expression :value (assoc call :type :void)}])))
      (fragment (vec (concat scalar-statements index-statements))
                call))))

(defn- lower-record-param-call
  "Lower a call to a record-parameter callee: derive or reuse its specialization,
  then emit the call with the scalar arguments and any hidden element indices."
  [form env function-id declared arg-forms signature]
  (when-not (or (:entry? env) (:record-param? env))
    (fail (str "a record-parameter definition can only be called from the process"
               " entry or another record-parameter definition")
          {:form form :function-id function-id}))
  (when (some tuple-param? (remove :struct declared))
    (fail "a record-parameter definition cannot also take tuple parameters"
          {:form form :function-id function-id}))
  (let [references (mapv (fn [param arg]
                           (when (:struct param) (record-reference arg env)))
                         declared arg-forms)
        _ (doseq [[param reference] (map vector declared references)
                  :when (:struct param)]
            (check-record-argument! form param reference))
        scalar-args (into []
                          (keep (fn [[param arg]]
                                  (when-not (:struct param) (lower-value arg env))))
                          (map vector declared arg-forms))
        key (record-param-signature function-id declared references)
        return-type (:return-type signature)
        specs (:record-specs env)]
    (if-let [spec-id (get @specs key)]
      (emit-record-param-call env declared references scalar-args spec-id
                              return-type)
      (let [n (:next @(:record-spec-counter env))
            spec-id (symbol (str function-id "$spec" n))
            views (mapv (fn [param reference]
                          (when (:struct param)
                            {:root (record-reference-root reference)
                             :path (record-reference-path reference)
                             :single? (boolean (:single? reference))
                             :index? (some? (:index reference))
                             :struct-name (record-reference-struct-name reference)}))
                        declared references)
            definition (get (:record-definitions env) function-id)]
        (when-not (map? definition)
          (fail "DSP record-parameter callee is not in the compilation unit"
                {:form form :function-id function-id}))
        (swap! (:record-spec-counter env) update :next inc)
        (swap! specs assoc key spec-id)
        (let [ir (lower* definition
                         {:functions (:functions env)
                          :definition-id spec-id
                          :options (:options env)
                          :modules (:modules env)
                          :out-slots? false
                          :data (:data-descriptors env)
                          :shared-state (:shared-state env)
                          :record-views views
                          :record-spec-id spec-id
                          :record-definitions (:record-definitions env)
                          :record-specs specs
                          :record-spec-irs (:record-spec-irs env)
                          :record-spec-counter (:record-spec-counter env)})]
          (swap! (:record-spec-irs env) assoc spec-id ir)
          (emit-record-param-call env declared references scalar-args spec-id
                                  return-type))))))

(defn- lower-field
  [form env]
  (let [[_ name & selectors] form]
    (when-not (symbol? name)
      (fail "get-field requires a state record name" {:form form}))
    (if-let [binding (value-record-binding env name)]
      (let [parsed (field-selectors form selectors)]
        (when (or (:record-index parsed) (:element-index parsed))
          (fail "DSP record values have no record or element index" {:form form}))
        (project-record-value form binding (:path parsed)))
      (let [binding (record-binding! form env name)
            resolved (field-leaf! form env binding
                                  (field-selectors form selectors))]
        (if (:place? resolved)
          (fragment [] (leaf-array-ref binding (:leaf resolved)))
          (leaf-load binding resolved))))))

(defn- lower-set-field!
  [form env]
  (let [[_ name & arguments] form
        value-form (last arguments)
        selectors (butlast arguments)]
    (when-not (and (symbol? name) (seq selectors) value-form)
      (fail "set-field! requires a state record name, field path, and value"
            {:form form}))
    (when (value-record-binding env name)
      (fail "DSP record values are immutable" {:form form :record name}))
    (let [binding (record-binding! form env name)
          parsed (field-selectors form selectors)
          resolved (field-leaf! form env binding parsed)
          value (lower-value value-form env)]
      (when (:place? resolved)
        (fail "use aset to write an array field element"
              {:form form :state (:name binding) :path (:path parsed)}))
      (reject-constant-store! form binding)
      (expect-type! (:type (:leaf resolved)) (:value value) form)
      (leaf-store binding resolved value))))

(defn- copy-record-stores
  "The stores that assign every leaf of `source` at `source-index` to `target`
  at `target-index`.

  A leaf is one field of the record's flattened layout, so the shapes here are
  the ones `field-leaf!` already reads back: a scalar field stores in one
  `set-field!`/`get-field` pair, and an array field — one owning more than a
  single element per record — stores one pair *per element*, the element index
  trailing the field path.

  The long spelling is deliberate. The terse `aset`/`aget` spelling of a record
  array's array field resolves the field by `record-array-field!`, which exists
  only when the record has *exactly one* array field; naming the field and its
  element explicitly works whatever the record's shape."
  [target target-index source source-index binding]
  (let [record-array? (> (or (:size binding) 1) 1)]
    (vec (mapcat
          (fn [leaf]
            (let [path (:path leaf)
                  elements (field-element-count record-array? leaf)]
              (for [element (range (max 1 elements))]
                (let [selectors (if (> elements 1) (conj path element) path)]
                  (list* 'set-field! target target-index
                         (concat selectors
                                 [(list* 'get-field source source-index
                                         selectors)]))))))
          (:leaves binding)))))

(defn- update-field-call?
  "True when `f` is a builtin or operator the language already owns, so the
  synthesized `(f current extra…)` lowers as an ordinary form rather than as a
  linked `dsp/call`."
  [f]
  (or (contains? arithmetic-operators f)
      (contains? comparison-operators f)
      (contains? logical-operators f)
      (contains? bitwise-operators f)
      (contains? '#{int->float float->int} f)
      (builtins/builtin? f)))

(defn- lower-update-field!
  "`(update-field! rec [selectors…] f & args)` — read the field, apply `f`, store.

  The state shorthand for a read-modify-write. `f` is a callable head (a builtin,
  an operator, or a linked helper the linker rewrote to its resolved id), so the
  form it names is built here and lowered as an ordinary call.

  Every index expression is bound to a fresh local before the field is resolved,
  so the record and element indices are evaluated exactly once for the read and
  the write rather than once for each. The store goes through the same checks as
  `set-field!`: a constant record is read-only, and the field's and `f`'s types
  must agree."
  [form env]
  (let [[_ name selectors f & extra-args] form]
    (when (or (nil? name) (nil? selectors) (nil? f))
      (fail "update-field! requires a state record, a field path, and a function"
            {:form form}))
    (when-not (and (vector? selectors) (seq selectors))
      (fail "update-field! requires a vector of field selectors"
            {:form form :selectors selectors}))
    (when (value-record-binding env name)
      (fail "DSP record values are immutable" {:form form :record name}))
    (let [binding (record-binding! form env name)
          [parsed env index-statements]
          (reduce (fn [[parsed env statements] key]
                    (if-let [index-form (get parsed key)]
                      (let [index (lower-index form env index-form)
                            local (fresh-local! env "update-index" :int)]
                        [(assoc parsed key (:name local))
                         (assoc-in env [:bindings (:name local)]
                                   {:name (:name local) :type :int :kind :local})
                         (into statements
                               (concat (:statements index)
                                       [{:op :declare
                                         :name (:name local)
                                         :type :int
                                         :init (:value index)}]))])
                      [parsed env statements]))
                  [(field-selectors form selectors) env []]
                  [:record-index :element-index])
          resolved (field-leaf! form env binding parsed)]
      (when (:place? resolved)
        (fail "use aset to write an array field element"
              {:form form :state (:name binding) :path (:path parsed)}))
      (reject-constant-store! form binding)
      (let [load (leaf-load binding resolved)
            current (fresh-local! env "update-current" (:type (:leaf resolved)))
            env (assoc-in env [:bindings (:name current)]
                          {:name (:name current)
                           :type (:type (:leaf resolved)) :kind :local})
            call-form (if (update-field-call? f)
                        (list* f (:name current) extra-args)
                        (list* 'dsp/call f (:name current) extra-args))
            call (lower-value call-form env)]
        (expect-type! (:type (:leaf resolved)) (:value call) form)
        ;; `leaf-store` carries the call's statements and its value into the
        ;; store, so the store's statement vector is the tail of the fragment.
        (void-fragment
         (concat index-statements
                 (:statements load)
                 [{:op :declare
                   :name (:name current)
                   :type (:type (:leaf resolved))
                   :init (:value load)}]
                 (:statements (leaf-store binding resolved call))))))))

(defn- reference-view-binding
  "The binding a parsed record reference names, with its fixed element index."
  [reference]
  (let [view (repath-record-binding nil (:source reference) (:selectors reference))]
    (if (:single? reference)
      (assoc view :single? true :index (:index reference))
      view)))

(defn- hoist-view-index
  "Bind a record view's element index to a local, so a copy evaluates it once.

  Returns `[binding statements]`: the binding whose `:index` is the local, and
  the declaration that computes it."
  [env binding]
  (if-let [index (:index binding)]
    (let [local (fresh-local! env "copy-record-index" :int)]
      [(assoc binding :index {:statements []
                              :value {:op :local :name (:name local) :type :int}})
       (conj (vec (:statements index))
             {:op :declare :name (:name local) :type :int :init (:value index)})])
    [binding []]))

(defn- copy-leaf-store-statements
  "The stores that copy one leaf, and every element of an array leaf, from
  `source-binding` to `target-binding`.

  Both bindings are views, so each side's own element index is already folded
  into its `field-leaf!` resolution."
  [form env target-binding source-binding record-array? leaf]
  (let [path (:path leaf)
        elements (field-element-count record-array? leaf)]
    (mapcat (fn [element]
              (let [parsed (cond-> {:path path}
                             (> elements 1) (assoc :element-index element))
                    target-leaf (field-leaf! form env target-binding parsed)
                    source-leaf (field-leaf! form env source-binding parsed)
                    source-load (leaf-load source-binding source-leaf)]
                (:statements (leaf-store target-binding target-leaf source-load))))
            (range (max 1 elements)))))

(defn- lower-copy-record-pair!
  "`(copy-record! dst src)` — assign one whole record to another (`§3.2`).

  Both sides name a single record: an entry record, a record parameter, or an
  element of an array via `record-at` or a nested sub-record. The stores are
  built directly against the two views, so a view's dynamic element index is
  bound to a local once and not once per field."
  [form env target source]
  (let [target-ref (record-reference target env)
        source-ref (record-reference source env)]
    (doseq [[label reference] [["target" target-ref] ["source" source-ref]]]
      (when-not (:single? reference)
        (fail (str "copy-record! requires a single-record " label
                   "; use the four-argument form for a record array")
              {:form form})))
    (let [target-binding (reference-view-binding target-ref)
          source-binding (reference-view-binding source-ref)]
      (when-not (= (mapv :path (:leaves target-binding))
                   (mapv :path (:leaves source-binding)))
        (fail "copy-record! requires two records with the same fields"
              {:form form
               :target (mapv :path (:leaves target-binding))
               :source (mapv :path (:leaves source-binding))}))
      (doseq [binding [target-binding source-binding]]
        (reject-constant-store! form binding))
      (let [[target-binding target-statements] (hoist-view-index env target-binding)
            [source-binding source-statements] (hoist-view-index env source-binding)
            record-array? (boolean (:array? target-binding))
            stores (vec (mapcat #(copy-leaf-store-statements
                                  form env target-binding source-binding
                                  record-array? %)
                                (:leaves target-binding)))]
        (when-not (seq stores)
          (fail "copy-record! requires a record with fields"
                {:form form :state (:name target-binding)}))
        (void-fragment (vec (concat source-statements target-statements stores)))))))

(defn- lower-copy-record-array!
  "Assign one record of a record array to another index of one: the language's
  aggregate assignment.

  This is *sugar*, not a primitive. It expands into the per-leaf stores the
  record's own layout calls for and is lowered as those stores, so by the time
  the IR exists the copy is exactly what a caller would have written by hand —
  no new IR operation, and nothing for a backend to know.

  It has to be a language form rather than a function of one, because **the
  field list is only known where the state is declared**. A definition that
  writes the copy is lowered without its caller's `:state` in hand (a
  `^:process-scoped` callee names the caller's records without declaring them),
  so nothing outside the lowering stage can enumerate their fields. Written out
  by hand in a source file, such a copy drifts the moment a field is added to
  the record; here it cannot, because there is no second list to fall behind.

  Both records must be the same shape, and a copy keeps each field's type by way
  of the ordinary `set-field!` check. The two indices are bound to locals first,
  so an index expression — which may itself store — is evaluated once and not
  once per field."
  [form env target target-index source source-index]
  (let [_ nil]
    (doseq [name [target source]
            :when (value-record-binding env name)]
      (fail "DSP record values are immutable" {:form form :record name}))
    (let [target-binding (record-binding! form env target)
          source-binding (record-binding! form env source)]
      (doseq [binding [target-binding source-binding]
              :let [name (:name binding)]]
        (reject-constant-store! form binding)
        (when-not (> (or (:size binding) 1) 1)
          (fail (str "copy-record! requires aggregate state: "
                     "a record array with an index")
                {:form form :state name :size (:size binding)})))
      ;; A copy is a whole-record assignment, so the two must have the same
      ;; fields. Comparing paths is enough: each field's type is kept by the
      ;; `set-field!` that the expansion writes for it.
      (when-not (= (mapv :path (:leaves target-binding))
                   (mapv :path (:leaves source-binding)))
        (fail "copy-record! requires two records with the same fields"
              {:form form
               :target (mapv :path (:leaves target-binding))
               :source (mapv :path (:leaves source-binding))}))
      (let [to-name (names/fresh "copy-record-to")
            from-name (names/fresh "copy-record-from")
            stores (copy-record-stores target to-name source from-name
                                       target-binding)]
        (when-not (seq stores)
          (fail "copy-record! requires a record with fields"
                {:form form :state (:name target-binding)}))
        (lower-value (list 'let [to-name target-index from-name source-index]
                           (list* 'do stores))
                     env)))))

(defn- lower-copy-record!
  "The language's aggregate assignment (`§3.2`): a record pair, or two
  record-array indices."
  [form env]
  (let [args (vec (rest form))]
    (case (count args)
      2 (lower-copy-record-pair! form env (nth args 0) (nth args 1))
      4 (lower-copy-record-array! form env (nth args 0) (nth args 1)
                                  (nth args 2) (nth args 3))
      (fail (str "copy-record! takes a target and source record, or a target"
                 " and source record with an index")
            {:form form}))))

(defn- lower-field-read
  "Clojure-style field read for `(:field record)` and `(record :field)`."
  [form env record-name path]
  (if-let [binding (value-record-binding env record-name)]
    (project-record-value form binding path)
    (let [binding (record-binding! form env record-name)
          resolved (field-leaf! form env binding {:path path})]
      (if (:place? resolved)
        (fragment [] (leaf-array-ref binding (:leaf resolved)))
        (leaf-load binding resolved)))))

(defn- lower-place-store!
  "Field write for a `set!` place: `(set! (:field record) value)`."
  [form record-name path value-form env]
  (when (value-record-binding env record-name)
    (fail "DSP record values are immutable"
          {:form form :record record-name}))
  (let [binding (record-binding! form env record-name)
        resolved (field-leaf! form env binding {:path path})]
    (when (:place? resolved)
      (fail "use aset to write an array field element"
            {:form form :state (:name binding) :path path}))
    (let [value (lower-value value-form env)]
      (reject-constant-store! form binding)
      (expect-type! (:type (:leaf resolved)) (:value value) form)
      (leaf-store binding resolved value))))

(defn- lower-call
  "Lower a resolved call: a record-parameter call takes the specialization path,
  everything else the ordinary one (`§3.2`)."
  [form env]
  (let [[_ function-id & arg-forms] form
        signature (get-in env [:functions function-id])
        declared (when signature (:declared signature))]
    (when-not (symbol? function-id)
      (fail "DSP call requires a resolved function ID" {:form form}))
    (when-not signature
      (fail "DSP call refers to an unknown linked function"
            {:form form :function-id function-id}))
    (when-not (= (count declared) (count arg-forms))
      (fail "DSP call has the wrong number of arguments"
            {:form form :function-id function-id
             :expected (count declared) :actual (count arg-forms)}))
    (if (some :struct declared)
      (lower-record-param-call form env function-id declared arg-forms signature)
      (lower-plain-call form env))))

(defn- lower-plain-call
  [form env]
  (let [[_ function-id & arg-forms] form
        signature (get-in env [:functions function-id])
        ;; The callee's *declared* parameters: a call is checked and flattened
        ;; against these, and its ABI (`:params`) is the flattened lanes (N6).
        declared (when signature (:declared signature))]
    (when-not (symbol? function-id)
      (fail "DSP call requires a resolved function ID" {:form form}))
    (when-not signature
      (fail "DSP call refers to an unknown linked function"
            {:form form :function-id function-id}))
    (when-not (= (count declared) (count arg-forms))
      (fail "DSP call has the wrong number of arguments"
            {:form form :function-id function-id
             :expected (count declared) :actual (count arg-forms)}))
    (let [args (mapv #(lower-value %1 env) arg-forms)
          ;; A tuple argument contributes one lane value per element. A record
          ;; *expression* carries its lanes; a tuple *parameter* in flight is a
          ;; record-valued local whose leaves are the flattened lane locals
          ;; (N6/D13), so it is projected back into lane values.
          tuple-lanes
          (fn [form arg]
            (let [value (:value arg)]
              (or (seq (:values value))
                  (when (= :local (:op value))
                    (let [binding (get-in env [:bindings (:name value)])]
                      (when (= :record-value (:kind binding))
                        ;; A tuple parameter's leaves are lanes, a tuple input's
                        ;; are this frame's buffer reads, and a nested call's are
                        ;; projections — `project-record-value` knows all three, so
                        ;; the argument contributes the same lanes it would if it
                        ;; were read one element at a time.
                        (seq (mapv (fn [leaf]
                                     (:value (project-record-value
                                              form binding (:path leaf))))
                                   (:record-leaves binding)))))))))
          ;; One lane vector per declared parameter, validated here so the
          ;; hoisting below can trust it.
          arg-lanes
          (mapv (fn [form arg parameter]
                  (if (tuple-param? parameter)
                    (let [values (tuple-lanes form arg)]
                      (when-not values
                        (fail "DSP call requires a tuple value for a tuple parameter"
                              {:form form :function-id function-id
                               :parameter (:name parameter)
                               :type (:type (:value arg))}))
                      (when-not (= (:count (:type parameter)) (count values))
                        (fail "DSP call tuple argument has the wrong width"
                              {:form form :function-id function-id
                               :parameter (:name parameter)
                               :expected (:count (:type parameter))
                               :actual (count values)}))
                      values)
                    (do (expect-type! (:type parameter) (:value arg) form)
                        [(:value arg)])))
                arg-forms args declared)
          ;; A callee with state gets a private partition at this call site
          ;; (D19). The callee IR keeps zero-based state indices; the partition
          ;; base is resolved relative to the enclosing module, and the rebased
          ;; slots extend the enclosing arena.
          callee (get (:modules env) function-id)
          ;; A process-scoped callee (Ext 3) addresses the entry's own state, so
          ;; it takes no partition and its base is zero. The entry may call it,
          ;; and so may another process-scoped definition — both address the same
          ;; state at base zero, which is what lets a process-scoped engine have
          ;; a call graph instead of a flat fan-out (D152). A call from anywhere
          ;; else is still refused: a zero base would name the caller's own
          ;; slots, which is not the state the callee is written against.
          process-scoped? (boolean (:process-scoped callee))
          _ (when (and process-scoped?
                       (not (or (:entry? env) (:process-scoped? env))))
              (fail (str "a process-scoped definition can only be called from the"
                         " process entry or another process-scoped definition")
                    {:form form :function-id function-id}))
          ;; A record-parameter callee addresses the entry's state at base zero,
          ;; so a callee of its own with a private partition would be rebased to
          ;; base zero too — writing the entry's own slots. Only stateless helpers
          ;; and other record-parameter callees may be called (`§3.2`).
          _ (when (and (:record-param? env) (not process-scoped?)
                       (pos? (or (:state-size callee) 0)))
              (fail "a record-parameter definition cannot call a stateful module"
                    {:form form :function-id function-id
                     :state-size (:state-size callee)}))
          partition-size (if process-scoped? 0 (or (:state-size callee) 0))
            ;; Every call site owns a partition, even when its callee has no state:
            ;; the partition *is* the site's identity — the slot a fused host
            ;; resets and reads a special from (D70). A stateless site's range is
            ;; empty, which every host's reset already treats as a no-op, and the
            ;; ordinal stays the *call-site* ordinal, so slot k is the k-th call
            ;; site whether or not it carries state.
          partition-base @(:call-offset env)
          _ (swap! (:call-offset env) + partition-size)
          _ (swap! (:call-partitions env) conj
                   {:function-id function-id
                    :base partition-base :size partition-size})
          _ (when (and (pos? partition-size) (not process-scoped?))
              (swap! (:state-more env) into
                     (rebase-slots partition-base (:state callee)))
              (swap! (:records-more env) into
                     (rebase-records partition-base (:records callee))))
          [argument-statements argument-values]
          (reduce
           (fn [[acc-statements acc-values] [arg lane-values]]
               ;; Hoist a computed argument into a local. Inlining substitutes a
               ;; parameter into the callee body once per use, so a computed
               ;; argument left in place is duplicated by a callee that uses it
               ;; more than once — and a stateful argument would then run twice
               ;; against one partition. A tuple argument contributes one
               ;; argument per lane (N6). The argument's own setup statements are
               ;; emitted once, before the lanes it contributes.
             (reduce
              (fn [[statements values] value]
                (if (contains? #{:local :const} (:op value))
                  [statements (conj values value)]
                  (let [local (fresh-local! env "argument" (:type value))]
                    [(conj statements
                           {:op :declare
                            :name (:name local)
                            :type (:type local)
                            :init value})
                     (conj values {:op :local
                                   :name (:name local)
                                   :type (:type local)})])))
              [(into acc-statements (:statements arg)) acc-values]
              lane-values))
           [[] []]
           (map vector args arg-lanes))
          out-slots (:out-slots callee)
          call {:op :call
                :function-id function-id
                :args argument-values
                    ;; A callee that returns a record/tuple writes it into its
                    ;; out-slots and returns nothing (R7c).
                :type (if (seq out-slots) :void (:return-type signature))
                :record-leaves (when (and (empty? out-slots)
                                          (= :record (:return-type signature)))
                                 (:return-fields signature))
                :state-base (if process-scoped? 0 partition-base)
                    ;; The callee's inlining request travels with the call site
                    ;; (D47), so a target that can call still copies what it was
                    ;; asked to copy. A process-scoped callee is never inlined:
                    ;; its absolute indices must not be rebased by D19.
                :inline (boolean (and (:inline signature) (not process-scoped?)))
                    ;; A call site whose callee has no state is stateless:
                    ;; `partition-base` is always an integer (0 for the first
                    ;; site), so testing it for truthiness tagged every stateless
                    ;; call as stateful (CURRENT_STATUS bug 5). The size is what
                    ;; says whether there is state to touch. A process-scoped
                    ;; callee touches the entry's state regardless.
                :effects (cond
                           process-scoped? (into #{:call} (:effects callee))
                           (pos? partition-size) #{:call :read-state :write-state}
                           :else #{:call})}]
      (if (seq out-slots)
            ;; The value is the out-slots of the call site's partition, read back
            ;; after the call.
        (fragment (conj (vec argument-statements)
                        {:op :expression :value call})
                  {:op :record
                   :type :record
                   :record-leaves (vec (:return-fields signature))
                   :values (mapv (fn [out]
                                   {:op :state-load
                                    :state-id (:name out)
                                    :index (+ (long partition-base)
                                              (long (:index out)))
                                    :type (:type out)
                                    :effects #{:read-state}})
                                 out-slots)})
        ;; A `:void` callee still has to *run* wherever it appears, so its call
        ;; becomes an expression statement and the fragment carries no value.
        ;; Leaving it in `:value` dropped a tail or `if`-branch call silently.
        (if (= :void (:return-type signature))
          (void-fragment (conj (vec argument-statements)
                               {:op :expression :value call}))
          (fragment argument-statements call))))))

(defn- lower-conversion
  [form env operator from-type to-type]
  (let [[_ value-form & extra] form]
    (when (or (nil? value-form) extra)
      (fail "DSP conversions require one operand" {:form form :operator operator}))
    (let [value (lower-value value-form env)]
      (expect-type! from-type (:value value) form)
      (fragment (:statements value)
                {:op :convert :operator operator
                 :value (:value value) :type to-type}))))

(defn- shared-binding
  "One shared control's read from the process's flat `:shared` region.

  Deliberately the same shape as `lane-binding`: the region has the same
  compile-time stride, so a shared control is an ordinary `:frame-offset`
  `:buffer-load` — the only difference is *who* writes the region, and that it is
  one region for the whole pool rather than one per voice (M5). A shared value is
  block-rate, so the host broadcasts it across the slice; a host that wants a
  per-frame global curve can write one, and reads as automation."
  [name index frame-capacity]
  {:name name
   :type :float
   :kind :buffer
   :required? true
   :expression {:op :buffer-load
                :buffer-id :shared
                :channel 0
                :index {:op :frame-offset
                        :offset (* (long index) (long frame-capacity))
                        :type :int}
                :type :float
                :effects #{:read-memory}}})

(defn- lane-binding
  "One lane control's per-frame read from the process's flat `:lanes` region.

  `offset` is a compile-time frame offset into the region, computed by the entry
  that owns it (N7): lane *i* of slice *s* sits at `(s * lane-count + i) *
  frame-capacity`, so a fixed-slot read needs no runtime base."
  [name offset]
  {:name name
   :type :float
   :kind :buffer
   :expression {:op :buffer-load
                :buffer-id :lanes
                :channel 0
                :index {:op :frame-offset
                        :offset (long offset)
                        :type :int}
                :type :float
                :effects #{:read-memory}}})

(defn- lower-value
  [form env]
  (cond
    (constant form) (fragment (constant form))

    (symbol? form)
    (if-let [binding (get-in env [:bindings form])]
      (fragment (binding-expression binding))
      (if-let [hint (entry-state-hint env form)]
        (fail (str "DSP expression refers to an unknown local: " hint)
              {:form form :entry-state form})
        (fail "DSP expression refers to an unknown local"
              {:form form :locals (keys (:bindings env))})))

    (seq? form)
    (let [op (first form)]
      (cond
        ;; `(data-length :id)` is a two-element list whose head is a symbol and
        ;; whose argument is a keyword, exactly the shape `field-access` reads
        ;; as `(<record> :field)`. The language form wins over record access.
        (= 'data-length op) (lower-data-length form env)
        (field-access form)
        (let [[record-name path] (field-access form)]
          (lower-field-read form env record-name path))
        (= 'dsp/call op) (lower-call form env)
        (= 'if op) (lower-if form env)
        (= 'let op) (lower-let form env)
        (= 'do op) (lower-forms (rest form) env)
        (= 'set! op) (lower-set! form env)
        (= 'while op) (lower-while form env)
        (= 'when op) (lower-when form env)
        (= 'cond op) (lower-cond form env)
        (= 'case op) (lower-case form env)
        (= 'dotimes op) (lower-dotimes form env)
        (= 'break op) (lower-loop-control form env :break)
        (= 'continue op) (lower-loop-control form env :continue)
        (= 'buffer-load op) (lower-buffer-load form env)
        (= 'with-buffers op) (lower-with-buffers form env)
        (= 'buffer-store op) (lower-buffer-store form env)
        (= 'data-load op) (lower-data-load form env)
        (= 'data-store op) (lower-data-store form env)
        (= 'data-field op) (lower-data-field form env)
        (= 'data-field-set! op) (lower-data-field-set! form env)
        (= 'state-load op) (lower-state-load form env)
        (= 'state-store op) (lower-state-store form env)
        (= 'store-special op) (lower-store-special form env)
        (= 'array op) (fail "array must be bound by a let binding" {:form form})
        (= 'array-load op) (lower-array-load form env)
        (= 'array-store op) (lower-array-store form env)
        (= 'aget op) (lower-array-load form env)
        (= 'aset op) (lower-array-store form env)
        (= 'get-field op) (lower-field form env)
        (= 'set-field! op) (lower-set-field! form env)
        (= 'update-field! op) (lower-update-field! form env)
        (= 'copy-record! op) (lower-copy-record! form env)
        (= 'nth op) (lower-nth form env)
        (= 'int->float op) (lower-conversion form env :int->float :int :float)
        (= 'float->int op) (lower-conversion form env :float->int :float :int)
        (contains? logical-operators op)
        (lower-logical form env (get logical-operators op))
        (contains? bitwise-operators op)
        (lower-bitwise form env (get bitwise-operators op))
        (contains? arithmetic-operators op)
        (lower-arithmetic form env (get arithmetic-operators op))
        (contains? comparison-operators op)
        (lower-comparison form env (get comparison-operators op))
        (builtins/builtin? op)
        (lower-builtin form env op)
        :else (fail "unsupported DSP expression" {:form form :operator op})))

    ;; A tuple literal is a positional multi-output value (N6).
    (vector? form) (lower-tuple-value form env)

    ;; A record value: a map matching the struct carried by the environment. It
    ;; is erased at lowering, so `let`/`do` around it work as ordinary forms.
    (map? form)
    (if-let [record (:return-record env)]
      (lower-record-value form (:fields record) env)
      (fail "DSP record values may only be returned from a module"
            {:form form}))

    :else (fail "unsupported DSP expression value" {:form form})))

(defn- lower-form
  [form env]
  (lower-value form env))

(defn- lower-forms
  [forms env]
  (when-not (seq forms)
    (fail "DSP blocks must contain at least one form" {:forms forms}))
  (loop [remaining (seq forms)
         statements []]
    (let [current (lower-form (first remaining) env)
          statements (into statements (:statements current))]
      (if-let [remaining (next remaining)]
        (recur remaining
               (cond-> statements
                 (= :call (get-in current [:value :op]))
                 (conj {:op :expression :value (:value current)})))
        (assoc current :statements (vec statements))))))

(defn collect-effects
  "The effect set of an IR value: its own `:effects` and its children's.

  Public because the inlining code that still lives in `omkamra.dsp.ir`
  recomputes an inlined body's effects with it."
  [value]
  (letfn [(walk [x]
            (cond
              (map? x) (into (or (:effects x) #{})
                             (mapcat walk (vals (dissoc x :effects))))
              (sequential? x) (into #{} (mapcat walk x))
              :else #{}))]
    (walk value)))

(defn- normalized-definition!
  [definition]
  (when-not (and (map? definition)
                 (= :function (:dsp/kind definition))
                 (every? map? (:params definition))
                 (every? map? (:state definition)))
    (fail "DSP IR lowering requires a normalized descriptor"
          {:definition definition}))
  definition)

(defn- tuple-param?
  "True when a parameter's declared type is a tuple: a fixed-width homogeneous
  product of `:float` lanes (N6)."
  [param]
  (let [type (:type param)]
    (and (map? type) (= :tuple (:type type)))))

(defn- record-param-definition?
  "True when a definition takes a record/record-array parameter (`§3.2`).

  Such a definition has no standalone IR: its record bindings are fixed by a call
  site, so it is lowered per specialization rather than bottom-up."
  [definition]
  (boolean (some :struct (:params definition))))

(defn- tuple-param-leaves
  "The lane leaves of a tuple-typed parameter, each naming the flattened ABI
  parameter it is passed as."
  [param]
  (mapv (fn [index]
          {:path [index]
           :type :float
           :local (symbol (str (name (:name param)) "$" index))})
        (range (:count (:type param)))))

(defn- flat-params
  "The ABI parameters a declared parameter list contributes: one per scalar, and
  one `:float` lane per tuple element (N6). A tuple is *passed* as its flattened
  lanes, the mirror of the out-slot return convention (D12)."
  [params]
  (vec (mapcat (fn [param]
                 (if (tuple-param? param)
                   (mapv (fn [leaf] {:name (:local leaf) :type :float})
                         (tuple-param-leaves param))
                   [param]))
               params)))

(defn- signatures
  [definitions]
  (into {}
        (map (fn [[id definition]]
               [id {:params (flat-params (:params definition))
                    ;; The declared parameters, so a call site can flatten a
                    ;; tuple argument into the lanes the callee's ABI takes.
                    :declared (:params definition)
                    :return-type (:return-type definition)
                    ;; The callee asks to be copied into its call sites (D47).
                    :inline (boolean (:inline definition))
                    ;; A record return carries its flat field list, so a call site
                    ;; can bind one local per output (multi-output).
                    :return-fields (when-let [record (:return-record definition)]
                                     (vec (record-leaves (:fields record) [])))}])
             definitions)))

(defn- record-leaves
  "Flatten a record's field tree into leaves carrying their path, element type,
  and (for an array field) its slot count."
  [fields prefix]
  (mapcat (fn [field]
            (let [path (conj prefix (:name field))]
              (if (contains? field :fields)
                (record-leaves (:fields field) path)
                [{:path path
                  :type (:type field)
                  :size (or (:size field) 1)
                  :init (:init field)}])))
          fields))

(defn path-label
  "A leaf path rendered as a name fragment. A field is its keyword name; a tuple
  lane is its positional index (N6). Public because inlining names a record's
  split locals the same way."
  [path]
  (str/join "_" (map #(if (keyword? %) (name %) (str %)) path)))

(defn- record-sub-records
  "The nested sub-record paths of a record field tree, each with the struct name
  it was resolved from (nil for an anonymous inline record).

  A sub-record is not a leaf: `record-leaves` flattens straight through it, so
  this is the metadata that lets a later accessor see that `(:vib v)` names a
  `lfo-state` and not a scalar (`§3.1`)."
  [fields prefix]
  (mapcat (fn [field]
            (let [path (conj prefix (:name field))]
              (when (contains? field :fields)
                (cons [path (:struct-name field)]
                      (record-sub-records (:fields field) path)))))
          fields))

(defn- record-leaf-name
  [record-name path]
  (symbol (str (name record-name) "." (str/join "." (map name path)))))

(defn- repeat-field-init
  "The flat initializers of one field of an array of `n` records: the field's own
  initializers, repeated once per record."
  [n init]
  (vec (mapcat (fn [_] (if (vector? init) init [init])) (range n))))

(defn- expand-record
  "Expand one record entry into flat leaf slots from `offset`.

  An array of records (`n > 1`) is laid out struct-of-arrays: each leaf is one
  flat state entry of `:size n`. A scalar record (`n = 1`) may instead own array
  fields, in which case each field occupies its own contiguous block. An array of
  records may own an array field too: the leaf is then one flat block of `n * m`
  slots, `m` per record, and carries `:stride m` so an accessor can fold a record
  index and an element index into one flat index (`record * m + element`). Either
  way a leaf is an ordinary state slot with a constant base offset and a single
  element index, so the backends are unchanged. Returns
  `[slots offset' binding]`."
  [state offset]
  (let [n (or (:size state) 1)
        scalar? (= n 1)
        leaves (vec (record-leaves (:fields state) []))
        [slots offset' leaf-list]
        (reduce (fn [[slots offset result] leaf]
                  (let [;; `m` slots per record: one for a scalar field, the
                        ;; field's own element count for an array field.
                        elements (or (:size leaf) 1)
                        size (if scalar? elements (* n elements))
                        stride (when (and (not scalar?) (> elements 1)) elements)
                        entry (cond-> {:name (record-leaf-name (:name state) (:path leaf))
                                       :type (:type leaf)
                                       :index offset}
                                (> size 1) (assoc :size size
                                                  :init (if scalar?
                                                          (:init leaf)
                                                          (repeat-field-init
                                                           n (:init leaf))))
                                (= size 1) (assoc :init (:init leaf)))]
                    [(conj slots entry)
                     (+ offset size)
                     (conj result (cond-> {:path (:path leaf)
                                           :type (:type leaf)
                                           :offset offset
                                           :size size}
                                    stride (assoc :stride stride)))]))
                [[] offset []]
                leaves)
        leaf-index (into {} (map (fn [leaf] [(:path leaf) leaf])) leaf-list)
        sub-records (into {} (record-sub-records (:fields state) []))
        binding (cond-> {:name (:name state)
                         :kind :record
                         :size n
                         ;; The arena slot a field access addresses, and the root
                         ;; record a record-parameter view is derived from
                         ;; (`§3.2`). An ordinary record is its own root at the
                         ;; empty path.
                         :state-id (:name state)
                         :root (:name state)
                         :path []
                         :array? (> n 1)
                         :single? (= n 1)
                         :leaves leaf-list
                         :leaf-index leaf-index}
                  (seq sub-records) (assoc :sub-records sub-records)
                  (:constant state) (assoc :constant true)
                  (:struct-name state) (assoc :struct-name (:struct-name state)))]
    [slots offset' binding]))

(defn- expand-state
  "Expand normalized state (including records) into flat logical slots plus
  binding and layout descriptions.

  Returns `{:slots [...] :bindings {name binding} :records [...]}`. Slots are
  what the backends store; a record binding maps a field path to the slot that
  holds it."
  [states]
  (loop [remaining states
         offset 0
         slots []
         bindings {}
         records []]
    (if-let [state (first remaining)]
      (if (contains? state :fields)
        (let [[record-slots offset' binding] (expand-record state offset)]
          (recur (rest remaining) offset'
                 (into slots record-slots)
                 (assoc bindings (:name state) binding)
                 (conj records (select-keys binding
                                            [:name :size :constant :struct-name
                                             :sub-records :leaves]))))
        (let [size (or (:size state) 1)
              entry (assoc state :index offset)]
          (recur (rest remaining) (+ offset size)
                 (conj slots (select-keys entry
                                          [:name :type :size :init :index :next
                                           :constant :special :special-bit
                                           :telemetry]))
                 (assoc bindings (:name state) (assoc entry :kind :state))
                 records)))
      {:slots slots :bindings bindings :records records})))

(def ^:private builtin-special-slots
  "Builtin, host-readable slots a definition can publish with `store-special`.

  The key is the id written in the form; the value gives the slot's fixed bit,
  type, and initial value. The bit is the ABI contract a host uses to address a
  special (`:activity` is bit 0): a definition's specials occupy its first state
  slots in ascending-bit order, so a host derives each slot's index from the
  mask. `:activity` is the voice's finish signal (D39): a released voice is
  freed when it reads <= 0. A voice that never writes it keeps its initial
  value, so it stays until stolen."
  {:activity {:bit 0 :type :int :init 1}})

(def ^:private telemetry-bit-base
  "The first bit a declared telemetry slot takes (Ext 5): after every builtin
  bit, so `:activity` keeps bit 0."
  (inc (reduce max -1 (map :bit (vals builtin-special-slots)))))

(defn- used-special-ids
  "The special-slot ids a definition writes in its body."
  [forms]
  (let [found (volatile! #{})]
    (letfn [(walk [form]
              (cond
                (seq? form)
                (do (when (and (= 'store-special (first form))
                               (keyword? (second form)))
                      (vswap! found conj (second form)))
                    (run! walk form))
                (vector? form) (run! walk form)
                (map? form) (run! (fn [[key value]] (walk key) (walk value)) form)
                :else nil))]
      (run! walk forms)
      @found)))

(defn- telemetry-declarations
  "A definition's declared telemetry slots (Ext 5), in declaration order."
  [definition]
  (vec (or (get-in definition [:process :telemetry]) [])))

(defn- definition-special-slots
  "The special-slot registry for one definition: the builtin slots plus the
  definition's declared telemetry, which take the bits after the builtins, in
  declaration order (Ext 5).

  A declared slot is host-readable even before the body writes it, so it is part
  of the definition's contract; a builtin slot is added only when the body uses
  it, which keeps an undeclared `:activity` out of the ABI."
  [definition]
  (into builtin-special-slots
        (map-indexed (fn [position {:keys [name type]}]
                       (let [type (or type :float)]
                         [(keyword name)
                          {:bit (+ telemetry-bit-base position)
                           :type type
                           :init (if (= :int type) 0 0.0)
                           :telemetry true}])))
        (telemetry-declarations definition)))

(defn- effective-special-ids
  "The special ids a definition publishes, in ascending-bit order: the builtin
  specials its body writes, plus every telemetry slot it declares (Ext 5)."
  [definition]
  (let [registry (definition-special-slots definition)]
    (->> (concat (used-special-ids (:body definition))
                 (map (comp keyword :name) (telemetry-declarations definition)))
         distinct
         (sort-by #(get-in registry [% :bit]))
         vec)))

(defn- special-bits
  "The fixed bits of the special slots a definition publishes, ascending."
  [definition]
  (let [registry (definition-special-slots definition)]
    (mapv #(get-in registry [% :bit]) (effective-special-ids definition))))

(defn- special-mask
  "The mask of special slots a definition publishes (D39, Ext 5)."
  [definition]
  (reduce (fn [mask bit] (bit-or mask (bit-shift-left 1 (long bit))))
          0 (special-bits definition)))

(defn- effective-state
  "A definition's builtin special slots and declared telemetry, then its declared
  state. The specials come first, in ascending-bit order, so their logical
  indices are exactly the low slots of the entry's state and a host can derive
  them from the mask (D39). They are added before `expand-state` numbers the
  slots, so each is an ordinary slot with an ordinary index."
  [definition]
  (let [states (vec (or (:state definition) []))
        declared (set (map :name states))
        registry (definition-special-slots definition)
        special-states
        (mapv (fn [id]
                (let [slot (get registry id)
                      name (symbol (name id))]
                  (when-not slot
                    (fail "unknown special slot"
                          {:special id :supported (vec (sort (keys registry)))}))
                  (when (contains? declared name)
                    (fail "a special slot name collides with a declared state"
                          {:special id :state name}))
                  (cond-> {:name name :type (:type slot) :init (:init slot)
                           :special id :special-bit (:bit slot)}
                    (:telemetry slot) (assoc :telemetry true))))
              (effective-special-ids definition))]
    (into special-states states)))

(defn- state-total
  [states]
  (reduce + 0 (map #(or (:size %) 1) states)))

(defn- rebase-slots
  "Shift a module's relative state slots to a partition base (D19)."
  [base slots]
  (mapv #(update % :index + base) slots))

(defn- rebase-records
  "Shift a module's relative record leaf offsets to a partition base."
  [base records]
  (mapv (fn [record]
          (update record :leaves
                  #(mapv (fn [leaf] (update leaf :offset + base)) %)))
        records))

(defn- partition-specials
  "The builtin special slots a call site's partition contains, one per bit, in
  ascending-bit order, each with its logical index.

  A partition covers its whole subtree, so a callee's special -- a voice's
  `:activity` finish signal, say -- is found here even when it is nested behind
  the definition the call site names. That is what lets a fused host read one
  slot's special (D39, M6 seam 4): the entry's own `:special-slots` are its
  contract, and these are each partition's."
  [state-more base size]
  (let [in-range (filter (fn [slot]
                           (let [index (long (:index slot))]
                             (and (:special slot)
                                  (>= index (long base))
                                  (< index (+ (long base) (long size))))))
                         state-more)]
    (->> (reduce (fn [by-bit slot]
                   (let [bit (long (:special-bit slot))]
                     ;; One slot per bit, the outermost (lowest index) wins: a
                     ;; partition is a subtree and the contract is per bit.
                     (if (contains? by-bit bit)
                       by-bit
                       (assoc by-bit bit slot))))
                 {}
                 (sort-by (fn [slot] (long (:index slot))) in-range))
         vals
         (sort-by :special-bit)
         (mapv (fn [slot]
                 {:special (:special slot)
                  :bit (long (:special-bit slot))
                  :type (:type slot)
                  :size (long (or (:size slot) 1))
                  :index (long (:index slot))})))))

(defn- special-mask-of
  [specials]
  (reduce (fn [mask {:keys [bit]}]
            (bit-or (long mask) (bit-shift-left 1 (long bit))))
          0
          specials))

(defn- definition-calls
  "Every resolved `dsp/call` form in a descriptor's body and state transitions."
  [definition]
  (letfn [(walk [form]
            (cond
              (seq? form) (if (= 'dsp/call (first form))
                            (cons form (mapcat walk (nnext form)))
                            (mapcat walk form))
              (vector? form) (mapcat walk form)
              (map? form) (mapcat walk (vals form))
              :else nil))]
    (concat (mapcat walk (:body definition))
            (mapcat (fn [state] (when-let [next-form (:next state)]
                                  (walk next-form)))
                    (:state definition)))))

(defn- dependency-order
  "The linker's dependency order, which lowering must iterate explicitly.

  `:definitions` is only insertion-ordered below Clojure's array-map threshold;
  past eight definitions it is a hash-map, and iterating it would lower or size a
  callee *after* its caller — so the call site would allocate a zero-size
  partition and the arena would be undersized."
  [unit]
  (or (seq (:order unit)) (keys (:definitions unit))))

(defn- record-out-slot-count
  "The number of out-slots a record/tuple return adds to a definition's state
  when the artifact has a state arena (R7c). Zero when there is no record return."
  [definition]
  (if-let [record (:return-record definition)]
    (count (record-leaves (:fields record) []))
    0))

(defn- module-state-sizes
  "Partition size of every definition: its own expanded state plus one
  partition per static call site, recursively (D19). `order` is dependency order,
  so a callee's size is known before its caller's.

  A record/tuple-returning callee owns its out-slots (R7c) when `out-slots?`, so
  they count toward its partition and every caller's arena is sized for them."
  [definitions order out-slots?]
  (reduce (fn [sizes id]
            (let [definition (get definitions id)]
              (assoc sizes id
                     (+ (state-total (:slots (expand-state (effective-state definition))))
                        (if out-slots? (record-out-slot-count definition) 0)
                        (reduce + 0 (map (fn [call] (get sizes (second call) 0))
                                         (definition-calls definition)))))))
          {}
          order))

(defn- lower-record-fields
  "Flatten a record value's map form into leaf entries.

  The form mirrors the struct's field tree, so a nested field takes a nested map.
  Returns a flat sequence of `{:path ... :type ... :fragment ...}` in field order."
  [form fields env path]
  (when-not (map? form)
    (fail "DSP record value must be a map matching the declared struct"
          {:form form :path (vec path)}))
  (let [expected (set (map :name fields))
        actual (set (keys form))]
    (when-not (= expected actual)
      (fail "DSP record value fields do not match the declared struct"
            {:form form :path (vec path)
             :expected (vec (sort expected)) :actual (vec (sort actual))})))
  (mapcat (fn [field]
            (let [value (get form (:name field))
                  field-path (conj path (:name field))]
              (if (contains? field :fields)
                (lower-record-fields value (:fields field) env field-path)
                (let [lowered (lower-value value env)]
                  (expect-type! (:type field) (:value lowered) value)
                  [{:path field-path :type (:type field) :fragment lowered}]))))
          fields))

(defn- lower-record-value
  "Lower a record value's map form: one flat leaf per scalar field.

  The form mirrors the struct's field tree, so a nested field takes a nested map."
  [form fields env]
  (let [entries (vec (lower-record-fields form fields env []))]
    (fragment (mapcat (comp :statements :fragment) entries)
              {:op :record
               :type :record
               :record-leaves (mapv #(select-keys % [:path :type]) entries)
               :values (mapv (comp :value :fragment) entries)})))

(defn- context-bindings
  "The per-instance context values every definition may reference, whether it is
  lowered as an entry or as a module: the frame count and the sample rate."
  [_definition]
  (into {}
        [['frames {:name 'frames :type :int :kind :frames}]
         ['sample-rate {:name 'sample-rate :type :float :kind :sample-rate}]]))

(defn- base-bindings
  [definition state-bindings]
  (merge (into {}
               (concat
                (map (fn [parameter]
                       (if (tuple-param? parameter)
                         ;; A tuple parameter is *passed* as its flattened lanes
                         ;; (N6), so its name resolves to a record value whose
                         ;; leaves are the lane parameters themselves.
                         [(:name parameter)
                          {:kind :record-value
                           :name (:name parameter)
                           :type :record
                           :record-leaves (tuple-param-leaves parameter)}]
                         [(:name parameter) (assoc parameter :kind :param)]))
                     (:params definition))
                state-bindings))
         (context-bindings definition)))

(defn- uses-scratch?
  "True when a body declares or touches a local scratch array.

  Such a definition cannot be called (its scratch is not partitioned), so it
  stays inlined — and a record return cannot use out-slots for it either, since
  an inlined callee must return its value (R7c)."
  [definition]
  (letfn [(walk [form]
            (cond
              (seq? form) (boolean
                           (or (contains? '#{array aget aset array-load array-store}
                                          (first form))
                               (some walk form)))
              (coll? form) (boolean (some walk form))
              :else false))]
    (boolean (some walk (:body definition)))))

(defn- lower*
  "Lower one normalized descriptor to explicit function IR. The public entry
  point of this name binds the counter its generated names come from (D79).

  A lane is read only by the *entry* that owns the region, where a control's
  binding makes the read (N7); a callee receives the control as an ordinary
  argument, so no lane context travels."
  ([definition] (lower* definition {}))
  ([definition {:keys [functions definition-id options modules out-slots? data
                       shared-state record-views record-spec-id record-definitions
                       record-specs record-spec-irs record-spec-counter]}]
   (normalized-definition! definition)
   (let [return-type (:return-type definition)
         record-return (:return-record definition)
         ;; A process-scoped callee (Ext 3) addresses the entry process's own
         ;; state, so it has no state of its own and is called with base zero.
         process-scoped? (boolean (:process-scoped definition))
         ;; A record-parameter specialization (`§3.2`) borrows the entry's state
         ;; the same way, but its record parameters are bound to the views the
         ;; call site's arguments selected (and any hidden element indices are
         ;; its own leading locals).
         record-param? (boolean (some :struct (:params definition)))
         _ (when (and (or process-scoped? record-param?) (not (:slots shared-state)))
             (fail (str "a " (if record-param? "record-parameter" "process-scoped")
                        " definition needs a process entry to share state with")
                   {:name (:name definition)}))
         stateful? (boolean (seq (:state definition)))
         ;; A record/tuple return in a process artifact writes its lanes into
         ;; caller-owned out-slots appended to this definition's own state, so a
         ;; call site can read them back and the callee needs no multi-value
         ;; return (R7c). A function artifact has no arena, so it stays inlined.
         out-slot? (boolean (and out-slots? record-return
                                 (not (uses-scratch? definition))))
         return-leaves (when record-return
                         (vec (record-leaves (:fields record-return) [])))
         out-states (when out-slot?
                      (mapv (fn [leaf index]
                              {:name (symbol (str "out$" index))
                               :type (:type leaf)
                               :init (if (= :float (:type leaf)) 0.0 0)})
                            return-leaves (range)))
         ;; A module called through `with-buffers` writes the caller's regions,
         ;; not the caller's process ports (F2, D57). The linker only admits a
         ;; buffer access through that form, so any buffer access here is a region
         ;; write: the module's output buffers become *state* in its own call
         ;; partition, so the call site that owns the partition owns the region.
         ;; The width is the module's own: its `:process` declaration counts
         ;; (D40), otherwise the body is scanned. Only a *forced* top-level width
         ;; is taken from `options` -- `normalize-options` always injects a default
         ;; `:channels`, which would pin a module to one channel.
         module-buffers
         (when (and (:process definition)
                    (some forms/buffer-access-form? (:body definition)))
           (let [{:keys [input output]} (audio-channels-in (:body definition))
                 max-channel (clojure.core/max (long (:max-channel input))
                                               (long (:max-channel output)))
                 dynamic? (or (:dynamic? input) (:dynamic? output))
                 channels (cond
                            (some? (:channels options)) (:channels options)
                            (:channels-declared? (:process definition))
                            (get-in definition [:process :channels])
                            dynamic? (fail (str "a dynamic audio-buffer channel requires "
                                                "an explicit :channels")
                                           {:name (:name definition)})
                            :else (clojure.core/max 1 (inc max-channel)))]
             (mapv #(assoc % :type :float)
                   (process-buffers definition channels channels nil))))
         ;; One region per output buffer: `channels` frame-planes of `stride`
         ;; frames. The stride is the lane/shared region stride, a compile-time
         ;; constant every backend shares, so a region is one flat state slot.
         ;; The region stride *is* the declared capacity: every per-frame region
         ;; is a whole number of blocks, and no host may render a longer one.
         region-stride (long (or (:frame-capacity options)
                                 descriptor/default-frame-capacity))
         region-states (mapv (fn [{:keys [id channels]}]
                               {:name id :type :float
                                :size (* (long channels) region-stride)
                                :init (vec (repeat (* (long channels) region-stride) 0.0))})
                             module-buffers)
         expanded (expand-state (into (effective-state definition)
                                      (concat region-states out-states)))
         states (:slots expanded)
         _ (when (or process-scoped? record-param?)
             (when (seq states)
               (fail (str (if record-param?
                            "a record-parameter definition"
                            "a process-scoped definition")
                          " cannot declare its own state or specials")
                     {:name (:name definition) :state (mapv :name states)}))
             (when record-return
               (fail (str (if record-param?
                            "a record-parameter definition"
                            "a process-scoped definition")
                          " must return a scalar, not a record")
                     {:name (:name definition)})))
         out-slot-ir (when out-slot?
                       (let [slot-by-name (into {} (map (juxt :name identity)) states)]
                         (mapv (fn [leaf state]
                                 (let [slot (get slot-by-name (:name state))]
                                   {:name (:name slot) :index (:index slot)
                                    :path (:path leaf) :type (:type slot)}))
                               return-leaves out-states)))
         ;; The module's region buffers, keyed by buffer id: a call-partition
         ;; state slot plus the channel stride an access folds in.
         region-buffers
         (into {}
               (map (fn [{:keys [id channels]}]
                      (let [binding (get (:bindings expanded) id)]
                        [id {:id id :region true :channels (long channels)
                             :state-id id :index (long (:index binding))
                             :size (long (:size binding)) :stride region-stride}])))
               module-buffers)
         env (assoc (environment (base-bindings definition (:bindings expanded))
                                 (or functions {}) (or options {})
                                 region-buffers
                                 (or modules {}))
                    :return-record record-return
                    ;; External data buffers are process-global (Ext 1/Ext 3): a
                    ;; callee in the unit reads the entry's declared regions
                    ;; without a private copy, because the host uploads one
                    ;; region in the ABI's data layout.
                    :data (into {} (map (juxt :name identity)) (or data []))
                    :data-descriptors data
                    :shared-state shared-state
                    :process-scoped? process-scoped?
                    :record-param? record-param?
                    :record-definitions record-definitions
                    :record-specs record-specs
                    :record-spec-irs record-spec-irs
                    :record-spec-counter record-spec-counter
                    :record-spec-id record-spec-id)
         ;; A process-scoped callee sees the entry's state names (Ext 3); its own
         ;; parameters and bindings win a name clash.
         env (cond-> env
               process-scoped? (update :bindings merge (:bindings shared-state)))
         ;; A record-parameter specialization instead binds each record parameter
         ;; to the view of the entry's record its call-site argument selected, and
         ;; hoists a leading local for each dynamic element index (`§3.2`). It may
         ;; not see the entry's other state names, so only the views are added.
         hidden-params (atom [])
         record-bindings
         (when record-param?
           (into {}
                 (keep (fn [[parameter view]]
                         (when (:struct parameter)
                           (let [entry-binding (get (:bindings shared-state)
                                                    (:root view))]
                             (when-not entry-binding
                               (fail "DSP record parameter names an unknown entry record"
                                     {:name (:name definition) :root (:root view)}))
                             (let [index (when (:index? view)
                                           (let [local (fresh-local!
                                                        env 'record-index :int)]
                                             (swap! hidden-params conj
                                                    {:name (:name local) :type :int})
                                             {:statements []
                                              :value {:op :local
                                                      :name (:name local)
                                                      :type :int}}))]
                               [(:name parameter)
                                (record-param-binding definition entry-binding
                                                      (:path view) (:single? view)
                                                      index)])))))
                 (map vector (:params definition) record-views)))
         env (cond-> env
               record-param? (update :bindings merge record-bindings))
         ;; A callee that is *not* process-scoped cannot see the entry's state,
         ;; and a body that names it anyway is almost always a definition that
         ;; meant to borrow it and forgot to say so. Keep the entry's bindings
         ;; where `record-binding!` can find them, to say which of the two it is
         ;; rather than only that the name is unknown.
         env (cond-> env
               (and (not (:entry? env)) (not process-scoped?))
               (assoc :entry-bindings (:bindings shared-state)))
         ;; Call-site partitions are allocated after this module's own state.
         _ (reset! (:call-offset env) (state-total states))
         _ (reset! (:records-more env) (vec (:records expanded)))
         ;; The return is a scalar expression, or a map producing a record value;
         ;; `let`/`do` around it lower as ordinary forms. A process-shaped module
         ;; (`:return-type :void`) instead writes its own region buffers and
         ;; returns nothing (F2, D57).
         returned (lower-forms (:body definition) env)
         void? (= :void return-type)
         ;; A `:void` body discards its tail value (its own rule and `when`'s
         ;; alike); a call there still has to run, so it becomes an expression
         ;; statement rather than a dropped value.
         discarded-call (when (and void? (= :call (:op (:value returned))))
                          {:op :expression :value (:value returned)})
         _ (when (and (not void?) (not (:value returned)))
             (fail "DSP function body does not produce a value"
                   {:body (:body definition)}))
         _ (when-not void?
             (if record-return
               (when-not (= :record (:type (:value returned)))
                 (fail "DSP record-returning body must produce a record value"
                       {:body (:body definition) :type (:type (:value returned))}))
               (expect-type! return-type (:value returned) (:body definition))))
         ;; Snapshot the return before this module's transitions can clobber a
         ;; state slot the returning expression already read.
         [result-declarations return-value out-stores]
         (cond
           void? [[] nil nil]
           ;; The record/tuple value is snapshotted (as a record return always
           ;; is) and then written lane by lane into the out-slots, and the body
           ;; returns nothing.
           out-slot?
           (let [leaves (:record-leaves (:value returned))
                 values (vec (:values (:value returned)))
                 [declarations value-exprs]
                 (if stateful?
                   (let [pairs (mapv (fn [leaf expr]
                                       {:local (fresh-local!
                                                env
                                                (symbol (str "out_"
                                                             (path-label (:path leaf))))
                                                (:type leaf))
                                        :expr expr})
                                     leaves values)]
                     [(mapv (fn [{:keys [local expr]}]
                              {:op :declare :name (:name local)
                               :type (:type local) :init expr})
                            pairs)
                      (mapv (fn [{:keys [local]}]
                              {:op :local :name (:name local) :type (:type local)})
                            pairs)])
                   [[] values])]
             [declarations nil
              (mapv (fn [out value]
                      {:op :state-store
                       :state-id (:name out)
                       :index (:index out)
                       :type (:type out)
                       :value value
                       :effects #{:write-state}})
                    out-slot-ir value-exprs)])
           (not stateful?) [[] (:value returned) nil]
           :else (if record-return
                   (let [leaves (:record-leaves (:value returned))
                         pairs (mapv (fn [leaf expr]
                                       {:local (fresh-local!
                                                env
                                                (symbol (str "out_"
                                                             (path-label (:path leaf))))
                                                (:type leaf))
                                        :expr expr})
                                     leaves (:values (:value returned)))]
                     [(mapv (fn [{:keys [local expr]}]
                              {:op :declare :name (:name local)
                               :type (:type local) :init expr})
                            pairs)
                      {:op :record :type :record :record-leaves leaves
                       :values (mapv (fn [{:keys [local]}]
                                       {:op :local :name (:name local) :type (:type local)})
                                     pairs)}
                      nil])
                   (let [local (fresh-local! env "result" return-type)]
                     [[{:op :declare :name (:name local)
                        :type return-type :init (:value returned)}]
                      {:op :local :name (:name local) :type return-type}
                      nil])))
         ;; A module applies its own scalar state transition at the end of its
         ;; body, so consecutive calls in a frame observe each other (D19).
         state-results
         (mapv (fn [state]
                 (when-let [next-form (:next state)]
                   (let [next (lower-value next-form env)
                         _ (expect-type! (:type state) (:value next) next-form)
                         local (fresh-local! env
                                             (str (name (:name state)) "_next")
                                             (:type state))]
                     {:state state
                      :statements (conj (:statements next)
                                        {:op :declare
                                         :name (:name local)
                                         :type (:type local)
                                         :init (:value next)})
                      :local local})))
               states)
         transitions (vec (concat (mapcat :statements (remove nil? state-results))
                                  (map (fn [{:keys [state local]}]
                                         {:op :state-store
                                          :state-id (:name state)
                                          :index (:index state)
                                          :type (:type state)
                                          :value {:op :local
                                                  :name (:name local)
                                                  :type (:type local)}
                                          :effects #{:write-state}})
                                       (remove nil? state-results))))
         _ (when process-scoped?
             (when (seq (:entries @(:scratch env)))
               (fail "a process-scoped definition cannot use scratch arrays"
                     {:name (:name definition)})))
         body (block
               (vec
                (concat
                 (:statements returned)
                 (when discarded-call [discarded-call])
                 result-declarations
                 transitions
                 out-stores
                 (when return-value [{:op :return :value return-value}]))))
         shared-state? (boolean (or process-scoped? record-param?))
         ir {:op :function
             :name (:name definition)
             :id (or definition-id (:name definition))
             ;; A tuple parameter's ABI is its flattened lanes (N6). A record
             ;; parameter is not passed at all: its binding is compile-time, so
             ;; the ABI is the scalar parameters plus one hidden `:int` per
             ;; dynamic element index (`§3.2`).
             :params (if record-param?
                       (vec (concat (flat-params (remove :struct (:params definition)))
                                    @hidden-params))
                       (flat-params (:params definition)))
             :return-type return-type
             :return-record record-return
             ;; The caller-owned state slots a record/tuple return writes into
             ;; (R7c); empty for everything else.
             :out-slots (vec out-slot-ir)
             ;; The callee's own request to be copied into its call sites (D47),
             ;; carried so a target that can call can still honour it.
             :inline (boolean (:inline definition))
             :locals @(:locals env)
             ;; The arena is this module's own slots followed by one partition
             ;; per call site, all relative to this module's base — except for a
             ;; process-scoped or record-parameter callee (`§3.2`), whose layout
             ;; *is* the entry's own state and whose call site passes base zero.
             :state (if shared-state?
                      (mapv #(select-keys % [:name :type :size :init :index
                                             :constant :special :special-bit
                                             :telemetry])
                            (:slots shared-state))
                      (into (mapv #(select-keys % [:name :type :size :init
                                                   :index :constant :special
                                                   :special-bit :telemetry])
                                  states)
                            @(:state-more env)))
             :state-size (if shared-state?
                           (state-total (:slots shared-state))
                           @(:call-offset env))
             :process-scoped process-scoped?
             ;; A record-parameter specialization addresses the entry's state at
             ;; absolute indices, so it is never inlined (D47); this marks it for
             ;; the inlining guard the way `:process-scoped` does.
             :record-scoped record-param?
             :call-partitions (vec @(:call-partitions env))
             :special-mask (special-mask definition)
             :special-count (count (special-bits definition))
             ;; The module's output buffers as regions (F2): read by a call site's
             ;; `with-buffers` to know what to bind. The region itself is *state*,
             ;; recorded below, so every backend addresses it already.
             :buffers (vec module-buffers)
             :region-slots region-buffers
             :records (vec @(:records-more env))
             :scratch (vec (:entries @(:scratch env)))
             :precision (:precision options)
             :options (or options {})
             ;; A function entry can carry a dynamic index or an unbounded loop the
             ;; same way a process body can (P15); its own body's diagnostics are
             ;; recorded here, and `lower-unit` adds its callees' beside them.
             :diagnostics (process-diagnostics body {})
             :body body}]
     (assoc ir :effects (collect-effects body)))))

(defn lower
  "Lower one normalized descriptor, with deterministic generated names (D79)."
  ([definition] (lower* definition))
  ([definition opts] (names/with-fresh-names (fn [] (lower* definition opts)))))

(defn- lower-definitions
  "Lower definitions in `order`, exposing each lowered callee to the ones that
  follow so call sites can allocate their state partitions.

  `data` is the entry process's external data descriptors, when there is an
  entry: they are shared by the whole unit, so a callee can read the host-uploaded
  regions the entry declares (Ext 3)."
  [definitions order options _lanes-context out-slots? data shared-state]
  (reduce (fn [lowered id]
            (assoc lowered id
                   (lower (get definitions id)
                          {:functions (signatures definitions)
                           :definition-id id
                           :options options
                           :modules lowered
                           :out-slots? out-slots?
                           :data data
                           :shared-state shared-state})))
          (array-map)
          ;; A record-parameter definition (`§3.2`) is lowered per specialization,
          ;; not bottom-up: its record bindings only exist once a call site's
          ;; arguments fix them.
          (remove #(record-param-definition? (get definitions %)) order)))

(defn lower-unit
  "Lower every descriptor in a linked compilation unit."
  ([unit] (lower-unit unit {}))
  ([unit {:keys [options]}]
   (when-not (= :compilation-unit (:dsp/kind unit))
     (fail "DSP IR lowering expects a linked compilation unit" {:unit unit}))
   (names/with-fresh-names
     (fn []
       (let [definitions (:definitions unit)
             lowered (lower-definitions definitions (dependency-order unit)
                                        options nil false nil nil)
             entry (:entry unit)
             entry-ir (get lowered entry)]
         ;; A function entry's diagnostics are its own body's plus every retained
         ;; callee's, so a caller reading the entry sees the whole definition's
         ;; warnings, not only the top module's (P15).
         (assoc entry-ir
                :definitions lowered
                :entry-id entry
                :graph (:graph unit)
                :diagnostics (into (:diagnostics entry-ir)
                                   (callee-diagnostics (dissoc lowered entry)))))))))

(defn- memory-requirements
  "Summarize frame-relative buffer accesses for ABI validation.

  Constant offsets give callers an up-front minimum buffer length; dynamic
  offsets remain legal in portable IR and are checked by the interpreter at
  each access in development mode. Physical width is part of the ABI because
  f32 and f64 hosts require different typed views and alignment."
  [buffers body precision]
  (let [element-bytes (if (= :f64 precision) 8 4)
        initial (into {}
                      (map (fn [{:keys [id]}]
                             [id {:max-frame-offset 0
                                  :dynamic-index? false
                                  :element-bytes element-bytes
                                  :alignment element-bytes}])
                           buffers))]
    (letfn [(access [requirements {:keys [buffer-id index]}]
              (let [static-offset (case (:op index)
                                    :frame 0
                                    :frame-offset (:offset index)
                                    nil)]
                (if (some? static-offset)
                  (update-in requirements [buffer-id :max-frame-offset]
                             max static-offset)
                  (assoc-in requirements [buffer-id :dynamic-index?] true))))
            (walk [requirements value]
              (cond
                (map? value)
                (let [requirements (if (#{:buffer-load :buffer-store} (:op value))
                                     (access requirements value)
                                     requirements)]
                  (reduce walk requirements (vals value)))
                (sequential? value) (reduce walk requirements value)
                :else requirements))]
      (walk initial body))))

;; The byte distance between two lanes in the shared `:lanes` region. It is the
;; same stride the Wasm layout gives a channel, so a lane's base offset is a
(defn- process-input?
  "True when a definition's process has a sample input port.

  A definition with no `:process` map at all is still an ordinary block
  processor whose first parameter is the sample. A `:process` map whose `:input`
  normalized to nil is an explicit `:input false` generator (D23), which has no
  input parameter, no input buffer, and no input binding."
  [definition]
  (let [process (:process definition)]
    (if (nil? process)
      true
      (some? (:input process)))))

(defn- process-buffers
  "The buffers a process body may address, in ABI order.

  `regions?` says whether the entry owns per-frame lane/shared regions: a lane
  and a shared region are two more host-written buffers, named `:lanes` and
  `:shared`. Only the *entry* owns them -- a definition lowered as a module does
  not -- so they are appended here rather than declared in the descriptor (N7),
  and a user buffer may not take either name."
  [definition input-channels output-channels regions?]
  (let [declared (get-in definition [:process :buffers])
        port-channels {:input input-channels :output output-channels}
        default (vec (concat (when (process-input? definition)
                               [{:name :input :direction :input :type :float
                                 :channels input-channels}])
                             [{:name :output :direction :output :type :float
                               :channels output-channels}]))
        buffers (vec (concat (or declared default)
                             (when (:lanes regions?)
                               [{:name :lanes :direction :control
                                 :channels 1 :type :float}])
                             (when (:shared regions?)
                               [{:name :shared :direction :control
                                 :channels 1 :type :float}])))]
    (doseq [name [:lanes :shared]]
      (when (and (get regions? name)
                 (some #(= name (:name %)) (or declared default)))
        (fail (str "DSP process buffers cannot be named " name)
              {:name (:name definition) :buffer name})))
    (mapv (fn [{:keys [name direction type] buffer-channels :channels}]
            {:id name
             :direction direction
             :type type
             ;; The audio ports are per-channel *by definition*, whatever the
             ;; descriptor happened to record: descriptor normalization runs
             ;; before a channel count is known, so a declared input or output
             ;; carries a placeholder. Any other buffer keeps its own channel
             ;; count, which is what makes a one-channel buffer a broadcast
             ;; buffer in a multi-channel process.
             :channels (if (contains? #{:input :output} direction)
                         (port-channels direction)
                         (or buffer-channels 1))})
          buffers)))

(defn- control-binding
  "How one control reaches the instance (N5).

  The binding is a compile-time decision the caller makes with
  `:control-bindings`; a control with no binding is an ordinary block-rate
  scalar in this voice."
  [control control-bindings]
  (or (get control-bindings (:name control))
      {:scope :voice :rate :block :combine :replace}))

(defn- frame-binding? [binding] (= :frame (:rate binding)))
(defn- pool-binding? [binding] (= :pool (:scope binding)))
(defn- add-binding? [binding] (= :add (:combine binding)))

(defn- lane-binding?
  "A `:voice`/`:frame` binding reads a per-voice lane curve."
  [binding]
  (and (frame-binding? binding) (not (pool-binding? binding))))

(defn- shared-binding?
  "A `:pool`/`:frame` binding reads the one pool-wide shared region."
  [binding]
  (and (frame-binding? binding) (pool-binding? binding)))

(defn- scalar-binding?
  "Whether the control keeps an ABI scalar: a block-rate binding always does; a
  per-frame one keeps it only to sum it with the region (`:combine :add`)."
  [binding]
  (or (not (frame-binding? binding)) (add-binding? binding)))

(defn- binding-sources
  "The per-frame reads a bound control's value is the sum of.

  One source per way the value arrives: `{:kind :scalar}` is the block-rate
  parameter, `{:kind :lane :offset ...}` a slice of the lane region, and
  `{:kind :shared :offset ...}` a slice of the pool-wide region. `:rate :block`
  is the scalar alone; a `:combine :replace` frame binding is the region alone
  (it has no scalar parameter at all); a `:combine :add` frame binding is the
  scalar *and* the region. Keeping them as data is what lets a single binding
  expression serve every combination: it is the sum of its sources."
  [binding lane-offset shared-index]
  (let [region (when (frame-binding? binding)
                 (if (pool-binding? binding)
                   {:kind :shared :offset shared-index}
                   {:kind :lane :offset lane-offset}))]
    (cond-> []
      (scalar-binding? binding) (conj {:kind :scalar})
      region (conj region))))

(defn- sum-expression
  "Fold a control's source expressions into one value, left to right."
  [expressions]
  (reduce (fn [left right]
            {:op :binary :operator :+ :type :float
             :effects #{:read-memory}
             :left left :right right})
          expressions))

(defn- process-bindings
  "The entry process's control bindings, its lane/shared layout, and its ABI info.

  How a control is bound is a compile-time decision (N5): the `:control-bindings`
  option gives each control a `:scope` (`:voice` or `:pool`), a `:rate` (`:block`
  or `:frame`), and a `:combine` (`:replace` or `:add`), defaulting to an
  ordinary block-rate scalar in this voice. A value is the *sum of its sources*:
  a `:combine :replace` frame binding leaves the scalar control list entirely and
  its name names the region read; a `:combine :add` keeps its scalar and sums the
  region into it; `:rate :block` never has a region. A voice lane belongs to a
  *control*, so a fused entry's expanded slots name one base lane and read it
  from their own slice (F4), which is what the binding's `:lane` and `:slot` say."
  [definition state-bindings frame-capacity input-channels control-bindings
   frame-node]
  (let [process (:process definition)
        input? (process-input? definition)
        sample-name (when input?
                      (or (get-in process [:input :name])
                          (get-in definition [:params 0 :name])))
        sample-param (some #(when (= sample-name (:name %)) %) (:params definition))
        ;; A definition with no `:process` map is an ordinary processor whose
        ;; parameters after the sample are its controls (D23's other half), so
        ;; they are bound as block-rate scalars like any declared control.
        declared (if process
                   (vec (:controls process))
                   (mapv (fn [parameter] (select-keys parameter [:name :type]))
                         (rest (:params definition))))
        by-name (into {} (map (fn [control] [(:name control) control])) declared)
        modes (into {} (map (fn [control]
                              [(:name control)
                               (control-binding control control-bindings)]))
                    declared)
        ;; A control's *effective* type. The two declarations are independent:
        ;; a shorthand control map always says `:float`, even when its parameter
        ;; is `:int`, and a bare `:params` symbol says `:float` even when the
        ;; control port declares `:int`. The descriptor folds a control's type
        ;; back into its parameter, so a *normalized* definition has one answer
        ;; -- but reading both is what keeps the float-only rule true for a
        ;; hand-built definition that never went through it.
        effective-type (fn [name]
                         (let [from-params (or (:type (some #(when (= name (:name %)) %)
                                                            (:params definition)))
                                               :float)
                               from-control (:type (get by-name name))]
                           (if (and from-control (not= :float from-control))
                             from-control
                             from-params)))
        ;; A binding may only name a control of *this* process; `:combine :add`
        ;; needs a per-frame region to add to; and a per-frame lane or shared
        ;; value must be a float, because both regions are float-only.
        _ (doseq [[name binding] control-bindings]
            (when-not (get by-name name)
              (fail "DSP control binding names an unknown control"
                    {:name (:name definition) :control name
                     :controls (vec (map :name declared))}))
            (when (and (add-binding? binding) (not (frame-binding? binding)))
              (fail "a DSP control binding may only :combine :add with :rate :frame"
                    {:name (:name definition) :control name
                     :scope (:scope binding) :rate (:rate binding)
                     :combine (:combine binding)}))
            (when (frame-binding? binding)
              (let [type (effective-type name)]
                (when-not (= :float type)
                  (fail "DSP lane and shared controls must have type :float"
                        {:name (:name definition) :control name
                         :type type})))))
        ;; One lane region: one slice of `frame-capacity` frames per *base* lane
        ;; name, however many per-slot controls read it. A base lane is named by
        ;; the first control that reads it; `:combine :replace` makes the region
        ;; required, `:combine :add` leaves it optional (an untouched lane reads
        ;; zero).
        base-lane (fn [control binding] (or (:lane binding) (:name control)))
        lanes (reduce (fn [acc {:keys [name] :as control}]
                        (let [binding (get modes name)]
                          (if-not (lane-binding? binding)
                            acc
                            (let [base (base-lane control binding)
                                  index (first (keep-indexed
                                                (fn [index lane]
                                                  (when (= base (:name lane)) index))
                                                acc))]
                              (if (some? index)
                                (update-in acc [index :required?] #(or % (not (add-binding? binding))))
                                (conj acc (cond-> {:name base :type :float
                                                   :required? (not (add-binding? binding))})))))))
                      []
                      declared)
        lane-count (count lanes)
        lane-index (zipmap (map :name lanes) (range))
        shared-names (vec (keep (fn [control]
                                  (when (shared-binding? (get modes (:name control)))
                                    (:name control)))
                                declared))
        shared-index (zipmap shared-names (range))
        lane-offset (fn [control binding]
                      (* (+ (* (long (or (:slot binding) 0)) lane-count)
                            (long (get lane-index (base-lane control binding))))
                         (long frame-capacity)))
        source-expression (fn [name type source]
                            (case (:kind source)
                              :scalar {:op :local :name name :type type}
                              :lane (:expression (lane-binding name (:offset source)))
                              :shared (:expression (shared-binding name (:offset source)
                                                                   frame-capacity))))
        control-bindings* (into []
                                (keep (fn [{:keys [name] :as control}]
                                        (let [binding (get modes name)
                                              ;; The *parameter's* type, which a
                                              ;; shorthand control map cannot
                                              ;; express.
                                              type (effective-type name)
                                              sources (binding-sources
                                                       binding
                                                       (when (lane-binding? binding)
                                                         (lane-offset control binding))
                                                       (get shared-index name))]
                                          (when (seq sources)
                                            [name
                                             {:name name :type type :kind :buffer
                                              ;; Only a region can be required; a
                                              ;; block-rate binding has none.
                                              :required? (and (frame-binding? binding)
                                                              (not (add-binding? binding)))
                                              :expression (sum-expression
                                                           (map #(source-expression name type %)
                                                                sources))}]))))
                                declared)
        controls (if process
                   (mapv (fn [{:keys [name type] :as control}]
                           (let [param (some #(when (= name (:name %)) %)
                                             (:params definition))]
                             ;; `:default` is exposed so a host can infer a
                             ;; parameter's default from the control's.
                             (cond-> (merge param (select-keys control [:default]))
                               ;; A control port that declares a non-default type
                               ;; (e.g. :int) types the local, since the shorthand
                               ;; parameter list can only express :float.
                               (and type (not= :float type)) (assoc :type type))))
                         (remove #(not (scalar-binding? (get modes (:name %))))
                                 declared))
                   (vec (rest (:params definition))))
        lane-slots (long (max 1 (inc (long (reduce max
                                                   0
                                                   (map #(long (or (:slot (val %)) 0))
                                                        (filter (fn [[_ binding]]
                                                                  (lane-binding? binding))
                                                                modes)))))))
        frames {:name 'frames :type :int}
        sample-rate {:name 'sample-rate :type :float}
        ;; One evaluation per frame (D40): there is no channel loop, so the
        ;; implicit channel is always 0. A multi-channel process indexes the
        ;; output buffer explicitly.
        channel 0
        ;; The current-frame reference: the target's implicit `:frame` in frame
        ;; mode, the block body's own `frame` local in block mode (Ext 4).
        index frame-node
        sample-expression {:op :buffer-load
                           :buffer-id :input
                           :channel channel
                           :index index
                           :type :float
                           :effects #{:read-memory}}
        sample-type (:type sample-param)
        sample-tuple-width (when (and (map? sample-type)
                                      (= :tuple (:type sample-type)))
                             (:count sample-type))]
    (when (and input? (not sample-param))
      (fail "a DSP process requires a sample input parameter"
            {:name (:name definition) :input sample-name}))
    (when (some nil? controls)
      (fail "DSP process controls must refer to parameters"
            {:name (:name definition) :controls (:controls process)}))
    (when (and input?
               (not= :float sample-type)
               (not (and sample-tuple-width
                         (= input-channels sample-tuple-width))))
      (fail (str "DSP process sample input must have type :float, or a tuple"
                 " matching the input channel count")
            {:name (:name definition) :input sample-name :type sample-type
             :input-channels input-channels}))
    {:sample-name sample-name
     :channel channel
     :controls controls
     :frames frames
     :sample-rate sample-rate
     :lanes lanes
     ;; A shared control is required unless it merely adds to a scalar
     ;; (`:combine :add`), in which case an untouched region reads zero and the
     ;; scalar alone stands.
     :shared (mapv (fn [name]
                     (assoc (by-name name)
                            :required? (not (add-binding? (get modes name)))))
                   shared-names)
     :lane-slots lane-slots
     :bindings (into
                (if-not input?
                  {}
                  (if sample-tuple-width
                    ;; A tuple *sample* reads one buffer channel per lane: the
                    ;; source name is a tuple whose lanes are the reads
                    ;; (N6/R7e), exactly as a tuple parameter's lanes are its
                    ;; arguments.
                    {sample-name {:name sample-name
                                  :type :record
                                  :kind :record-value
                                  :record-leaves
                                  (mapv (fn [channel]
                                          {:path [channel]
                                           :type :float
                                           :expression (assoc sample-expression
                                                              :channel channel)})
                                        (range (long input-channels)))}}
                    ;; A scalar sample in a wider input buffer still reads
                    ;; channel 0; the extra input channels are reachable with an
                    ;; explicit `buffer-load`, as they always were.
                    {sample-name {:name sample-name
                                  :type :float
                                  :kind :buffer
                                  :expression sample-expression}}))
                (concat
                 (context-bindings definition)
                 control-bindings*
                 state-bindings))}))

(defn- process-diagnostics
  "Return portable safety diagnostics for a process body.

  These are intentionally data, not backend exception strings. Dynamic indices
  remain explicit because their bounds are host/runtime responsibilities; the
  interpreter validates accesses at runtime in development mode."
  [frame-body memory]
  (letfn [(walk [value path diagnostics]
            (cond
              (map? value)
              (let [dynamic-index? (let [index (:element-index value)]
                                     (and index (not= :const (:op index))))
                    dynamic-array? (and (#{:array-load :array-store} (:op value))
                                        dynamic-index?)
                    dynamic-state? (and (#{:state-load :state-store} (:op value))
                                        (some? (:state-id value))
                                        dynamic-index?)
                    diagnostics (cond-> diagnostics
                                  (and (= :while (:op value))
                                       (nil? (:bound value)))
                                  (conj {:dsp/warning :unbounded-loop
                                         :dsp/path path})
                                  dynamic-array?
                                  (conj {:dsp/warning :dynamic-array-index
                                         :array-id (:array-id value)
                                         :dsp/path path})
                                  dynamic-state?
                                  (conj {:dsp/warning :dynamic-state-index
                                         :state-id (:state-id value)
                                         :dsp/path path}))]
                (reduce-kv (fn [diagnostics key child]
                             (walk child (conj path key) diagnostics))
                           diagnostics value))

              (sequential? value)
              (reduce-kv (fn [diagnostics index child]
                           (walk child (conj path index) diagnostics))
                         diagnostics (vec value))

              :else diagnostics))]
    (into (vec (walk frame-body [:frame-body] []))
          (keep (fn [[buffer-id {:keys [dynamic-index?]}]]
                  (when dynamic-index?
                    {:dsp/warning :dynamic-buffer-index
                     :buffer-id buffer-id
                     :dsp/path [:memory buffer-id]}))
                memory))))

(defn- annotate-buffer-channeling
  "Mark each buffer access with whether it is subscripted by channel.

  A buffer is per-channel only if it declares more than one channel, and the
  audio ports always take the process channel count. Recording this on the
  access itself means no backend has to re-derive it — and a lane region, which
  is always flat, is never subscripted even in a multi-channel process."
  [frame-body per-channel-buffers]
  (walk/postwalk
   (fn [value]
     (if (and (map? value)
              (contains? #{:buffer-load :buffer-store} (:op value)))
       (assoc value :per-channel? (contains? per-channel-buffers (:buffer-id value)))
       value))
   frame-body))

(defn- audio-buffer?
  [id]
  (contains? #{:input :output} id))

(defn- call-channel
  "The channel form of a `buffer-load`/`buffer-store` call; nil means channel 0
  (the one-offset shorthand omits it)."
  [op args]
  (case op
    buffer-load (when (= 2 (count args)) (first args))
    buffer-store (when (= 3 (count args)) (first args))
    nil))

(defn- audio-channels-in
  "Per audio buffer, the highest constant channel a body addresses and whether any
  such channel is dynamic (so the width cannot be counted).

  Only the entry body addresses the audio buffers — a callee is a function with
  no buffer namespace — so this syntactic scan is the whole answer (D40). The two
  directions are counted apart because their widths are independent (N6/R7e)."
  [form]
  (let [state (volatile! {:input {:max-channel -1 :dynamic? false}
                          :output {:max-channel -1 :dynamic? false}})]
    (letfn [(note [direction channel]
              (vswap! state update direction
                      (fn [{:keys [max-channel] :as entry}]
                        (cond
                          (nil? channel)
                          (assoc entry :max-channel (clojure.core/max max-channel 0))
                          (number? channel)
                          (assoc entry :max-channel
                                 (clojure.core/max max-channel (long channel)))
                          :else (assoc entry :dynamic? true)))))
            (walk [form]
              (if (seq? form)
                (do
                  (let [op (first form)]
                    (when (and (contains? '#{buffer-load buffer-store} op)
                               (audio-buffer? (second form)))
                      (note (second form)
                            (call-channel op (nthrest form 2)))))
                  (run! walk form))
                (cond
                  (vector? form) (run! walk form)
                  (map? form) (run! (fn [[key value]] (walk key) (walk value)) form)
                  :else nil)))]
      (walk form)
      @state)))

(defn- lower-process*
  "Lower the entry descriptor directly to explicit process IR. The public entry
  point of this name binds the counter its generated names come from (D79).

  The sample parameter is bound to a canonical input-buffer load while controls
  and state retain their own binding kinds. No scalar IR rewriting is involved.

  The audio width is the declared `:channels`, or otherwise **counted** from the
  body's `:input`/`:output` accesses (highest channel + 1), so a stereo body
  needs no declaration (D40)."
  ([unit] (lower-process* unit {}))
  ([unit {:keys [channels options]}]
   (when-not (= :compilation-unit (:dsp/kind unit))
     (fail "DSP process lowering expects a linked compilation unit" {:unit unit}))
   (let [definitions (:definitions unit)
         order (dependency-order unit)
         entry-id (:entry unit)
         definition (get definitions entry-id)
         ;; The entry's own compile options are part of how it lowers, so they
         ;; apply here whether or not the caller has merged them already (N7):
         ;; a caller's explicit option still wins. A definition's
         ;; `:control-bindings` may be written in the shorthand form, so it is
         ;; normalized here too.
         options (let [merged (merge (:options definition) options)]
                   (cond-> merged
                     (:control-bindings merged)
                     (update :control-bindings
                             descriptor/normalize-control-bindings)))
         process (:process definition)
         ;; Ext 4: a block-mode body runs once per `process()` call and owns an
         ;; explicit, mutable `frame`; every other definition is frame mode.
         execution (or (:execution process) :frame)
         block? (= :block execution)
         frame-node (if block?
                      {:op :local :name 'frame :type :int}
                      {:op :frame :type :int})
         data (vec (:data process))
         _ (normalized-definition! definition)
         ;; Count each audio width from the body when the caller did not declare
         ;; it: one more than the highest channel that direction's accesses name,
         ;; or 1 for a scalar body (D40).
         {:keys [input output]} (audio-channels-in (:body definition))
         input-max-channel (:max-channel input)
         output-max-channel (:max-channel output)
         ;; A tuple/record-returning body writes one output channel per returned
         ;; lane, so its width is the return's leaf count (N6/R7d).
         return-width (when-let [record (:return-record definition)]
                        (count (record-leaves (:fields record) [])))
         ;; The input and output widths are independent (N6/R7e). A definition
         ;; that declared a width keeps it -- symmetrically (`:channels`) or per
         ;; direction (`:input-channels`/`:output-channels`, or a tuple input
         ;; type); otherwise each is counted from the body's own accesses.
         input-declared? (:input-channels-declared? process)
         output-declared? (:output-channels-declared? process)
         input-channels (cond
                          (when input-declared? (:input-channels process))
                          (:input-channels process)
                          (some? channels) channels
                          (:dynamic? input)
                          (fail "a dynamic audio-buffer channel requires an explicit :channels"
                                {:name (:name definition)})
                          :else (clojure.core/max 1 (inc (long input-max-channel))))
         output-channels (cond
                           return-width (clojure.core/max 1 (inc (long output-max-channel))
                                                          (long return-width))
                           output-declared? (:output-channels process)
                           (some? channels) channels
                           (:dynamic? output)
                           (fail "a dynamic audio-buffer channel requires an explicit :channels"
                                 {:name (:name definition)})
                           :else (clojure.core/max 1 (inc (long output-max-channel))))
         _ (doseq [[key value] [[:input-channels input-channels]
                                [:output-channels output-channels]]]
             (when-not (and (integer? value) (pos? value))
               (fail "DSP process channel counts must be positive integers"
                     {key value})))
         ;; `:channels` keeps its output-width meaning for every consumer that
         ;; reads it from the IR (the ABI, the backends).
         channels output-channels
         expanded (expand-state (effective-state definition))
         states (:slots expanded)
         frame-capacity (long (or (:frame-capacity options)
                                  descriptor/default-frame-capacity))
         {:keys [bindings controls lanes shared frames sample-rate lane-slots]}
         (process-bindings definition (:bindings expanded) frame-capacity
                           input-channels (:control-bindings options) frame-node)
         ;; A block-mode body names `frame`, a mutable int it advances itself.
         bindings (cond-> bindings
                    block? (assoc 'frame {:name 'frame :type :int :kind :local}))
         ;; The entry's own state, shared with any `^:process-scoped` callee in
         ;; the unit (Ext 3): its slots are laid out exactly as the entry's, and
         ;; the call site passes base zero.
         shared-state {:slots states :bindings (:bindings expanded)}
         ;; Callees are lowered first, in dependency order, so every call site can
         ;; allocate its state partition (D19). A lane is read only in the entry,
         ;; where the binding is made (N7), so a callee needs no lane context --
         ;; and no `:control-bindings`, which name *this* entry's controls.
         modules (lower-definitions definitions (remove #(= entry-id %) order)
                                    (dissoc options :control-bindings) nil true data
                                    shared-state)
         ;; The record-parameter specializations (`§3.2`) discovered while lowering
         ;; the entry and one another, keyed by their call-site signature.
         record-specs (atom {})
         record-spec-irs (atom {})
         record-spec-counter (atom {:next 0})
         buffers (process-buffers definition input-channels output-channels
                                  {:lanes (seq lanes) :shared (seq shared)})
         ;; A buffer is subscripted by channel only when it is per-channel.
         ;; Input and output are (they are channel-strided); a lane region is
         ;; not, and a one-channel buffer in a multi-channel process is a
         ;; *broadcast* buffer — one lane can drive both channels. Recording the
         ;; fact here keeps the four backends from each guessing at it.
         per-channel-buffers (set (keep #(when (> (:channels %) 1) (:id %)) buffers))
         ;; The entry arena is its own state, then one partition per call site,
         ;; then local-array scratch. Partition sizes are static, so scratch
         ;; starts after the whole state region.
         total-state (get (module-state-sizes definitions order true) entry-id)
         env (assoc (environment bindings (signatures definitions) (or options {})
                                 (into {} (map (juxt :id identity) buffers))
                                 modules)
                    :data (into {} (map (juxt :name identity)) data)
                    :data-descriptors data
                    :shared-state shared-state
                    :record-definitions definitions
                    :record-specs record-specs
                    :record-spec-irs record-spec-irs
                    :record-spec-counter record-spec-counter
                    :block? block?
                    ;; Only the entry (or another record-parameter callee) may
                    ;; call a process-scoped or record-parameter callee.
                    :entry? true)
         _ (reset! (:call-offset env) (state-total states))
         _ (reset! (:records-more env) (vec (:records expanded)))
         _ (reset! (:scratch env) {:next total-state :entries []})
         output (lower-forms (:body definition) env)
         ;; A tuple/record value is written one lane per output channel; a scalar
         ;; is the one-channel sugar; a `:void` value is no value (F2, N6/R7d).
         tuple-output? (and (:value output) (= :record (:type (:value output))))
         scalar-output? (and (:value output)
                             (not tuple-output?)
                             (not= :void (:type (:value output))))
         _ (when scalar-output?
             (expect-type! :float (:value output) (:body definition)))
         ;; The frame-mode sugar stores a body's own value at the *current*
         ;; frame. A block body (Ext 4) has no current frame — it owns `:output`
         ;; and writes the frames it is responsible for — so the sugar is not
         ;; emitted for one. It was, and it read `frame` as an index after the
         ;; body was done with it: a body whose loop left `frame` at `frames`
         ;; wrote its value one frame past the block (D151).
         sugared? (and (not block?) (or tuple-output? scalar-output?))
         ;; A value a block body produces has nowhere to go, so say so rather
         ;; than dropping it in silence.
         block-output-warning (when (and block? (or tuple-output? scalar-output?))
                                {:dsp/warning :ignored-block-output
                                 :dsp/path [:frame-body]})
         tuple-stores (when (and sugared? tuple-output?)
                        (mapv (fn [_ value channel]
                                {:op :buffer-store
                                 :buffer-id :output
                                 :channel channel
                                 :index frame-node
                                 :value value
                                 :effects #{:write-memory}})
                              (:record-leaves (:value output))
                              (:values (:value output))
                              (range)))
         ;; A scalar body is the one-channel sugar: lowering stores it to channel
         ;; 0. A `:void` body has written `:output` itself, per channel (D40).
         output-local (when (and sugared? scalar-output?)
                        (fresh-local! env "output" :float))
         output-declaration (when output-local
                              {:op :declare
                               :name (:name output-local)
                               :type :float
                               :init (:value output)})
         output-store (when output-local
                        {:op :buffer-store
                         :buffer-id :output
                         :channel 0
                         :index frame-node
                         :value {:op :local :name (:name output-local) :type :float}
                         :effects #{:write-memory}})
         state-results
         (mapv (fn [state]
                 (when-let [next-form (:next state)]
                   (let [next (lower-value next-form env)
                         _ (expect-type! (:type state) (:value next) next-form)
                         local (fresh-local! env
                                             (str (name (:name state)) "_next")
                                             (:type state))]
                     {:state state
                      :statements (conj (:statements next)
                                        {:op :declare
                                         :name (:name local)
                                         :type (:type local)
                                         :init (:value next)})
                      :local local})))
               states)
         frame-statements
         (vec
          (concat
           ;; A block body owns its current frame (Ext 4): a mutable int the
           ;; target does not advance, declared first so the rest is in scope.
           (when block? [{:op :declare :name 'frame :type :int :init (const-int 0)}])
           (:statements output)
           (when output-declaration [output-declaration])
           (mapcat :statements (remove nil? state-results))
           (when output-store [output-store])
           tuple-stores
           (map (fn [{:keys [state local]}]
                  {:op :state-store
                   :state-id (:name state)
                   :index (:index state)
                   :type (:type state)
                   :value {:op :local :name (:name local) :type (:type local)}
                   :effects #{:write-state}})
                (remove nil? state-results))))
         frame-body (annotate-buffer-channeling (block frame-statements)
                                                per-channel-buffers)
         memory (memory-requirements buffers frame-body (:precision options))
         ;; The entry's own warnings, then every retained callee's, tagged with
         ;; the callee they came from: the same warnings a backend sees in the
         ;; callees' bodies, but attributed (P15).
         diagnostics (cond-> (into (process-diagnostics frame-body memory)
                                   (callee-diagnostics modules))
                       block-output-warning (conj block-output-warning))
         ;; A callee may publish a special of its own (M6, seam 4): a voice's
         ;; `:activity` finish signal lives in the call partition the fused slot
         ;; resets. The partition covers its whole subtree, so the entry records
         ;; which specials each call site owns, one per bit, and a fused host can
         ;; read a slot's activity. The entry's own specials stay the entry's
         ;; contract (`:special-mask`/`:special-count` above).
         call-partitions
         (mapv (fn [{:keys [base size] :as partition}]
                 (let [specials (partition-specials @(:state-more env) base size)]
                   (cond-> partition
                     (seq specials) (assoc :specials specials
                                           :special-mask
                                           (special-mask-of specials)))))
               @(:call-partitions env))
         ir {:op :process
             :name (:name definition)
             :id entry-id
             :execution execution
             ;; `:channels` is the *output* width (N6/R7e); the input width is
             ;; its own because a mono->stereo voice is the point.
             :channels channels
             :input-channels input-channels
             :output-channels channels
             :buffers buffers
             :data data
             :memory memory
             :diagnostics diagnostics
             :frames frames
             :sample-rate sample-rate
             :controls controls
             :lanes lanes
             :lane-slots lane-slots
             :shared shared
             :frame-capacity frame-capacity
             :locals @(:locals env)
             :state (into (mapv #(select-keys % [:name :type :size :init :index :constant
                                                 :special :special-bit :telemetry])
                                states)
                          @(:state-more env))
             :state-size @(:call-offset env)
             :call-partitions call-partitions
             :special-mask (special-mask definition)
             :special-count (count (special-bits definition))
             :records (vec @(:records-more env))
             :scratch (vec (:entries @(:scratch env)))
             :precision (:precision options)
             :lifecycle (merge {:init true :reset true}
                               (get-in definition [:process :lifecycle]))
             :options (or options {})
             :definitions (into modules @record-spec-irs)
             :entry-id entry-id
             :graph (:graph unit)
             :frame-body frame-body}]
     (assoc ir :effects (collect-effects frame-body)))))

(defn lower-process
  "Lower the entry descriptor directly, with deterministic generated names."
  ([unit] (names/with-fresh-names (fn [] (lower-process* unit))))
  ([unit opts] (names/with-fresh-names (fn [] (lower-process* unit opts)))))

