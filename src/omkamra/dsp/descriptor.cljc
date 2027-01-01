(ns omkamra.dsp.descriptor
  "Normalization and validation for omkamra.dsp source descriptors.

  This namespace deliberately knows nothing about target backends.  It turns
  the two source-level descriptor forms into one stable descriptor shape and
  reports source-aware errors before IR lowering begins."
  (:require [clojure.string :as str]
            [omkamra.dsp.capabilities :as capabilities]
            [omkamra.dsp.error :as error]
            [omkamra.dsp.literals :as literals]
            [omkamra.dsp.numbers :as numbers]
            [malli.core :as m]
            [malli.error :as me]
            [omkamra.dsp.builtins :as builtins]))

(def logical-types #{:float :int :boolean :void})
(def value-types #{:float :int :boolean})

(def default-frame-capacity
  "The longest block a host may render, in frames, when it is not told otherwise.

  Capacity is declared in *frames* rather than bytes because frames are what a host
  asks for: every per-frame region a backend allocates is a whole number of blocks,
  at both element widths, so an f32 and an f64 artifact of the same IR accept the
  same blocks."
  1024)

(def default-options
  {:target :interpreter
   :entry :function
   :precision :f32
   :channels 1
   :strict-safety? false
   :loop-bound nil
   :frame-capacity default-frame-capacity
   :wasm-math :polynomial
   ;; How a float is narrowed to an int. `:saturating` is bitwise identical on
   ;; every execution path, including NaN and the infinities; `:native` emits
   ;; each target's fastest instruction and leaves non-finite/out-of-range
   ;; results host-defined (\u00a72).
   :float->int :saturating})

(def ^:private source-keys #{:namespace :file :line :column})

(defn- fail
  ([message source path data]
   (error/fail message
               :invalid-definition
               (merge {:dsp/source source :dsp/path path} data)))
  ([message source data]
   (fail message source nil data)))

(defn- schema-path
  [explanation]
  (or (some-> explanation :errors first :path)
      []))

(defn- validate-schema!
  [schema value source path]
  (when-let [explanation (m/explain schema value)]
    (fail "DSP descriptor has an invalid shape"
          source
          (into (vec path) (schema-path explanation))
          {:value value
           :errors (me/humanize explanation)
           :malli/explanation explanation}))
  value)

(defn- valid-name?
  [value]
  (and (symbol? value)
       (not (str/blank? (name value)))))

(defn- quoted-symbol?
  [value]
  (and (seq? value)
       (= 'quote (first value))
       (= 2 (count value))
       (symbol? (second value))))

(def ^:private LogicalType
  [:enum :float :int :boolean :void])

(def ^:private ValueType
  [:enum :float :int :boolean])

(def ^:private Name
  [:fn {:error/message "must be a non-blank symbol"} valid-name?])

(def ^:private Reference
  [:or symbol? keyword? [:fn quoted-symbol?]])

;; A tuple is a fixed-width, homogeneous product of `:float` lanes (N6). Its
;; shorthand, used in map-spec `:params`/`:return-type`, is `[:tuple n :float]`
;; (`:float` may be omitted); the canonical type is
;; `{:type :tuple :count n :element :float}`. The linker lowers it to the same
;; multi-output product a named `:record` uses.
(def ^:private TupleShorthand
  [:or
   [:tuple [:= :tuple] pos-int?]
   [:tuple [:= :tuple] pos-int? [:= :float]]])

(def ^:private TupleType
  [:map {:closed true}
   [:type [:= :tuple]]
   [:count pos-int?]
   [:element [:= :float]]])

(def ^:private TupleTypeSource
  [:or TupleShorthand TupleType])

;; A return type is either a logical scalar, a tuple, or a reference to a
;; `defstruct` shape, resolved by the linker into a record return (multi-output).
(def ^:private ReturnType
  [:or LogicalType Reference TupleTypeSource])

(def ^:private ParameterSource
  [:or
   symbol?
   [:map {:closed true}
    [:name Name]
    [:type {:optional true} [:or ValueType TupleTypeSource]]
    ;; A record/record-array parameter (`§3.2`): `:struct s` is one record of
    ;; struct `s`, `:struct [s]` an array of them. The linker resolves the
    ;; reference into `:struct-name` and sets `:array?`; a raw normalize keeps the
    ;; reference for a front end that normalizes a capture before linking.
    [:struct {:optional true} :any]
    [:array? {:optional true} boolean?]
    [:struct-name {:optional true} symbol?]]])

(def ^:private StateSource
  [:or
   symbol?
   [:map {:closed true}
    [:name Name]
    [:type {:optional true} ValueType]
    ;; A `:size` greater than one declares fixed-size persistent state.  Its
    ;; elements retain the declared logical `:type`; it is not a new physical
    ;; host-array type.
    [:size {:optional true} pos-int?]
    [:init {:optional true} any?]
    [:next {:optional true} any?]
    ;; A record: typed named fields, possibly nested.  Combined with `:size` it
    ;; is an array of records.  Validated recursively by `normalize-record`.
    [:fields {:optional true} any?]
    ;; A constant table is materialized at initialization and never written.
    [:constant {:optional true} boolean?]
    ;; A state slot naming a `dsp/defstruct`, resolved by the linker. It survives
    ;; a raw `normalize` unresolved (the linker resolves it *before* normalizing
    ;; a linked definition), so a compiler front end that normalizes a captured
    ;; descriptor can do so without resolving first (`§3.1`).
    [:struct {:optional true} Reference]
    ;; Set by the linker when a `:struct` reference is inlined.
    [:struct-name {:optional true} symbol?]]])

(def ^:private ProcessPort
  [:map {:closed true}
   [:name [:or symbol? keyword?]]
   [:type {:optional true} ValueType]
   [:channels {:optional true} int?]])

(def ^:private ProcessPortSource
  [:or symbol? keyword? ProcessPort])

(def ^:private ControlSource
  [:or
   Reference
   ;; How a control is *bound* -- a block-rate scalar, a per-frame lane, a
   ;; scalar plus a lane, or a pool-wide shared value -- is a compile-time
   ;; decision (N7), so it is not a declaration here. The map is closed, so
   ;; writing `:lane`, `:has-lane`, or `:shared` is refused as an invalid shape.
   [:map {:closed true}
    [:name [:or symbol? keyword?]]
    [:type {:optional true} ValueType]
    [:default {:optional true} any?]]])

(def ^:private BufferSource
  [:map {:closed true}
   [:name keyword?]
   [:direction [:enum :input :output :control :state]]
   [:channels {:optional true} int?]
   [:type {:optional true} ValueType]])

;; An external typed data region (Ext 1): host-uploaded, element-indexed, and
;; separate from the frame-indexed audio buffers above. `:type` is the storage
;; element type; `:access` says whether the body may store into it. The element
;; count is the host's to choose at upload time (Ext 6), so it is not declared
;; here: an `:f64` sample pool's length is a property of the module loaded, not
;; of the process.
(def ^:private DataSource
  [:map {:closed true}
   [:name keyword?]
   [:type [:enum :i8 :u8 :i16 :u16 :i32 :f32 :f64]]
   [:access {:optional true} [:enum :read :read-write]]
   ;; A struct-typed region names a `dsp/defstruct` whose flattened leaves the
   ;; region stores, one record per stride (`§3.9`). Like a state slot's
   ;; reference it is kept unresolved through a raw normalization and resolved
   ;; by the linker (`D3`).
   [:struct {:optional true} Reference]
   [:struct-name {:optional true} symbol?]
   ;; Set by the linker when a `:struct` reference is inlined.
   [:fields {:optional true} [:vector [:map]]]])

(def ^:private Lifecycle
  [:map {:closed true}
   [:init {:optional true} boolean?]
   [:reset {:optional true} boolean?]])

;; An exported telemetry slot (Ext 5): a named scalar the body writes and a host
;; reads back through the ABI. `:activity` stays the builtin bit 0; these take the
;; following bits in declaration order. The type defaults to float.
(def ^:private TelemetrySource
  [:map {:closed true}
   [:name Name]
   [:type {:optional true} [:enum :int :float]]])

;; How a process body runs (Ext 4): once per frame (the default), or once per
;; `process()` call with an explicit `frame`.
(def ^:private ExecutionSource
  [:enum :frame :block])

(def ^:private ProcessSource
  [:map {:closed true}
   [:input {:optional true} [:or false? ProcessPortSource]]
   [:output {:optional true} ProcessPortSource]
   [:controls {:optional true} [:vector ControlSource]]
   [:telemetry {:optional true} [:vector TelemetrySource]]
   [:execution {:optional true} ExecutionSource]
   ;; `:channels N` is symmetric shorthand for `N` in and `N` out; the two
   ;; asymmetric counts override it per direction (N6/R7e).
   [:channels {:optional true} int?]
   [:input-channels {:optional true} pos-int?]
   [:output-channels {:optional true} pos-int?]
   [:buffers {:optional true} [:vector BufferSource]]
   [:data {:optional true} [:vector DataSource]]
   [:lifecycle {:optional true} Lifecycle]])

;; How a control is *bound* is a compile-time decision (N5/N7), not a DSP fact:
;; a control's `:process` declaration stays pure math, and the caller says how its
;; value reaches the instance. A binding is three orthogonal axes:
;;
;;   :scope   :voice (this voice's region) | :pool (the one pool-wide region)
;;   :rate    :block (one value per block)  | :frame (one value per frame)
;;   :combine :replace (the region replaces the scalar) | :add (scalar + region)
;;
;; plus the lane a fused entry's slot reads and which slice of it (`F4`). Every
;; axis is optional: `normalize-control-binding` fills the defaults
;; `:scope :voice`, `:rate :block`, `:combine :replace`, so a partial map is a
;; binding.
(def ^:private ControlBinding
  (into [:map {:closed true}]
        [[:scope {:optional true} [:enum :voice :pool]]
         [:rate {:optional true} [:enum :block :frame]]
         [:combine {:optional true} [:enum :replace :add]]
         [:lane {:optional true} Name]
         [:slot {:optional true} nat-int?]]))

(def ^:private CompilerOptions
  [:map {:closed true}
   [:target {:optional true} (into [:enum] capabilities/target-ids)]
   [:entry {:optional true} [:enum :function :process]]
   [:precision {:optional true} [:enum :f32 :f64]]
   [:channels {:optional true} int?]
   ;; `{control {:scope :voice | :pool, :rate :block | :frame,
   ;;            :combine :replace | :add, :lane?, :slot?}}`; every axis
   ;; defaults, so a partial map is a binding. Only meaningful for
   ;; `:entry :process`.
   [:control-bindings {:optional true} [:map-of Name ControlBinding]]
   ;; Reject an unbounded loop or a dynamic array/state index at compile time
   ;; with `:dsp/error :unsafe-audio-path`. Off by default: such an index is a
   ;; warning, because a delay line's `(mod …)` is legitimate.
   [:strict-safety? {:optional true} boolean?]
   [:loop-bound {:optional true} [:or nil? int?]]
   ;; The longest block a host may render, in frames. A backend sizes every
   ;; per-frame region it allocates as a multiple of it, and a backend that
   ;; allocates physical memory (Wasm) declares it in its ABI, so a host can tell
   ;; before a call whether the block it wants fits.
   [:frame-capacity {:optional true} pos-int?]
   ;; Selects the Wasm transcendental emulation. `:table` uses the f32 sine
   ;; lookup table when one exists; f64 always uses `:polynomial`, because a
   ;; table region is addressed by a byte stride and has no f64 form.
   [:wasm-math {:optional true} [:enum :polynomial :table]]
   ;; Deliberately `keyword?`, not `[:enum :saturating :native]`: the schema
   ;; accepts any keyword and `validate-options` reports an unknown mode as
   ;; `:unsupported-option` rather than as an invalid shape (\u00a72).
   [:float->int {:optional true} keyword?]])

(def ^:private SourceMetadata
  [:map {:closed true}
   [:namespace {:optional true} [:or symbol? string?]]
   [:file {:optional true} string?]
   [:line {:optional true} int?]
   [:column {:optional true} int?]])

(def ^:private ResolutionContext
  [:map {:closed true}
   [:aliases {:optional true} [:map-of symbol? symbol?]]
   [:refers {:optional true} [:map-of symbol? symbol?]]])

(def ^:private DefinitionSource
  [:map {:closed true}
   [:dsp/kind [:= :function]]
   [:name Name]
   [:params [:vector ParameterSource]]
   [:return-type {:optional true} ReturnType]
   ;; Attached by the linker when a struct-typed `:return-type` is resolved.
   [:return-record {:optional true} [:or nil? [:map]]]
   [:doc {:optional true} [:or nil? string?]]
   [:state {:optional true} [:or nil? [:vector StateSource]]]
   [:body [:vector any?]]
   [:source {:optional true} [:or nil? SourceMetadata]]
   [:resolution {:optional true} [:or nil? ResolutionContext]]
   [:process {:optional true} [:or nil? ProcessSource]]
   [:options {:optional true} [:or nil? CompilerOptions]]
   ;; The callee asks to be copied into its call sites rather than called
   ;; (D47). It is a property of the function, not of a call site.
   [:inline {:optional true} boolean?]
   ;; The callee accesses the entry process's own state by name rather than a
   ;; private partition (Ext 3); it is called with base zero.
   [:process-scoped {:optional true} boolean?]
   ;; Definitions carried by a call-emitting transformer (D37), keyed by
   ;; fully-qualified id. They are validated on arrival by the linker, so a
   ;; shallow shape is enough here. `normalize` drops the key; `link` reads it
   ;; from the raw value before normalizing.
   [:dsp/dependencies {:optional true} [:or nil? [:map-of symbol? [:map]]]]
   ;; Value-position symbols the capture found (`§3.5`); the front end resolves
   ;; them into `:dsp/dependencies` constant entries before the linker
   ;; normalizes, and `normalize` drops the key.
   [:dsp/value-symbols {:optional true} [:or nil? [:set symbol?]]]])

(def ^:private SourceForm
  [:schema {:registry {::source-form
                       [:or symbol?
                        keyword?
                        number?
                        boolean?
                        [:map-of keyword? [:ref ::source-form]]
                        [:sequential [:ref ::source-form]]]}}
   [:ref ::source-form]])

(defn- source-location
  [source]
  (let [source (if (map? source) source {})]
    (select-keys source source-keys)))

(defn- integer-value?
  [value]
  (and (number? value)
       (== (double value) (double (long value)))))

(defn- default-value
  [type]
  (case type
    :float 0.0
    :int 0
    :boolean false
    (fail "DSP declarations cannot use :void as a value type"
          {} nil {:type type})))

(defn- normalize-initializer
  [value type source path]
  (case type
    :float
    (if (number? value)
      ;; Keep the full double. Narrowing happens per precision at use, so an
      ;; f64 table's values survive the round trip to the browser as EDN.
      (double value)
      (fail "DSP :float initializers must be numeric"
            source path {:value value :type type}))

    :int
    (cond
      (not (integer-value? value))
      (fail "DSP :int initializers must be integer-valued"
            source path {:value value :type type})

      (not (numbers/int32-in-range? (long value)))
      (fail "DSP :int initializers must be in 32-bit range"
            source path {:value value :type type
                         :min numbers/int32-min :max numbers/int32-max})

      :else (long (numbers/int32 (long value))))

    :boolean
    (if (boolean? value)
      value
      (fail "DSP :boolean initializers must be boolean"
            source path {:value value :type type}))

    (fail "DSP declarations cannot use :void as a value type"
          source path {:type type})))

(defn- validate-source-form!
  [value source path]
  (when-let [explanation (m/explain SourceForm value)]
    (fail "DSP source contains an unsupported host value"
          source path
          {:form value
           :errors (me/humanize explanation)
           :malli/explanation explanation}))
  value)

(defn- tuple-type-value
  "The canonical tuple type for a `[:tuple n :float]` shorthand or a tuple map,
  or nil when `type` is not a tuple type."
  [type]
  (cond
    (and (vector? type) (= :tuple (first type)))
    {:type :tuple :count (second type) :element (or (nth type 2) :float)}
    (and (map? type) (= :tuple (:type type)))
    {:type :tuple :count (:count type) :element (or (:element type) :float)}
    :else nil))

(defn- normalize-type
  "Canonicalize a declared value or return type. A scalar or struct reference is
  returned unchanged; a tuple shorthand becomes the canonical tuple map."
  [type source path]
  (if-let [tuple (tuple-type-value type)]
    (do
      (when-not (integer? (:count tuple))
        (fail "DSP tuple types require an integer element count"
              source path {:type type :count (:count tuple)}))
      (when-not (pos? (:count tuple))
        (fail "DSP tuple types require a positive element count"
              source path {:type type :count (:count tuple)}))
      (when-not (= :float (:element tuple))
        (fail "DSP tuple elements must be :float"
              source path {:type type :element (:element tuple)}))
      {:type :tuple :count (:count tuple) :element :float})
    type))

(defn- struct-param-reference
  "The struct symbol a `:struct` parameter names: `s`, or `[s]` for an array."
  [value]
  (cond
    (symbol? value) value
    (and (vector? value) (= 1 (count value)) (symbol? (first value)))
    (first value)
    :else nil))

(defn- normalize-param
  [param source path]
  (if (and (map? param) (contains? param :struct))
    (let [reference (struct-param-reference (:struct param))
          array? (boolean (or (:array? param) (vector? (:struct param))))]
      (when-not reference
        (fail (str "DSP :struct parameter must name a struct, or [struct]"
                   " for an array of them")
              source (conj (vec path) :struct) {:param param :struct (:struct param)}))
      (cond-> {:name (:name param) :struct reference :array? array?}
        (:struct-name param) (assoc :struct-name (:struct-name param))))
    (let [[name type] (if (symbol? param)
                        [param :float]
                        [(:name param) (or (:type param) :float)])]
      {:name name :type (normalize-type type source (conj (vec path) :type))})))

(defn- normalize-params
  [params source]
  (let [params (mapv #(normalize-param % source [:params %2]) params (range))
        names (map :name params)]
    (when-not (= (count names) (count (set names)))
      (fail "DSP parameter names must be unique"
            source [:params] {:params params}))
    params))

(defn- normalize-field
  [field source path]
  (let [field (if (keyword? field) {:name field} field)]
    (when-not (and (map? field) (:name field))
      (fail "DSP record fields require a name" source path {:field field}))
    (let [field-name (keyword (name (:name field)))]
      (when (contains? field :next)
        (fail "DSP record fields do not take :next" source (conj path :next)))
      (cond
        ;; A field that names another `dsp/defstruct` keeps the reference (and
        ;; the resolved `:struct-name`, once the linker has inlined it) for the
        ;; linker's recursive resolution (`§3.1`). A field the linker already
        ;; expanded carries `:fields` and `:struct-name` together.
        (contains? field :struct)
        (do
          (when (contains? field :size)
            (fail "DSP struct fields cannot declare :size"
                  source (conj path :size) {:field field-name}))
          (cond-> {:name field-name :struct (:struct field)}
            (:struct-name field) (assoc :struct-name (:struct-name field))))

        (contains? field :fields)
        (do
          (when (contains? field :size)
            (fail "DSP nested record fields cannot declare :size"
                  source (conj path :size) {:field field-name}))
          (cond-> {:name field-name
                   :fields (mapv (fn [child index]
                                   (normalize-field child source (conj path :fields index)))
                                 (:fields field) (range))}
            (:struct-name field) (assoc :struct-name (:struct-name field))))

        :else
        (let [type (or (:type field) :float)
              size (or (:size field) 1)]
          (when-not (and (integer? size) (pos? size))
            (fail "DSP record field :size must be a positive integer"
                  source (conj path :size) {:field field-name :size size}))
          (if (= 1 size)
            {:name field-name
             :type type
             :init (normalize-initializer
                    (if (contains? field :init) (:init field) (default-value type))
                    type source (conj path :init))}
            (let [init (if (contains? field :init)
                         (:init field)
                         (vec (repeat size (default-value type))))]
              (when-not (and (vector? init) (= size (count init)))
                (fail "DSP array field initializers must be vectors of the declared size"
                      source (conj path :init)
                      {:field field-name :size size :init init}))
              {:name field-name
               :type type
               :size size
               :init (mapv (fn [value index]
                             (normalize-initializer value type source
                                                    (conj path :init index)))
                           init (range))})))))))

(defn- normalize-record
  [state source path]
  (let [size (or (:size state) 1)
        fields (mapv (fn [field index]
                       (normalize-field field source (conj path :fields index)))
                     (:fields state) (range))]
    (when (contains? state :next)
      (fail "DSP record state uses explicit field access, not :next"
            source (conj path :next) {:state (:name state)}))
    (when (contains? state :init)
      (fail "DSP record state does not take a top-level :init"
            source (conj path :init) {:state (:name state)}))
    (cond-> {:name (:name state) :fields fields}
      (> size 1) (assoc :size size)
      (:constant state) (assoc :constant true)
      (:struct-name state) (assoc :struct-name (:struct-name state)))))

(defn- normalize-state
  [state source path]
  (let [state (if (symbol? state) {:name state} state)]
    (cond
      ;; A state slot naming a `dsp/defstruct` is kept as an unresolved reference:
      ;; the linker expands it into `:fields`/`:struct-name` before a *linked*
      ;; definition is normalized, and a raw capture normalizes through unchanged
      ;; (`§3.1`).
      (contains? state :struct)
      (cond-> {:name (:name state) :struct (:struct state)}
        (:constant state) (assoc :constant true))

      (contains? state :fields)
      (normalize-record state source path)

      :else
      (let [type (or (:type state) :float)
            size (or (:size state) 1)
            supplied-init? (contains? state :init)
            init (if supplied-init?
                   (:init state)
                   (if (= 1 size)
                     (default-value type)
                     (vec (repeat size (default-value type)))))]
        (when (contains? state :next)
          (validate-source-form! (:next state) source (conj path :next)))
        (when (and (> size 1) (contains? state :next))
          (fail "DSP aggregate state uses explicit state-store, not :next"
                source (conj path :next)
                {:state (:name state) :size size}))
        (when (and (:constant state) (= 1 size))
          (fail "DSP :constant requires an aggregate state table"
                source (conj path :constant) {:state (:name state)}))
        (when (and (:constant state) (contains? state :next))
          (fail "DSP constant state has no :next"
                source (conj path :next) {:state (:name state)}))
        (let [init (if (= 1 size)
                     (normalize-initializer init type source (conj path :init))
                     (do
                       (when-not (and (vector? init) (= size (count init)))
                         (fail "DSP aggregate state initializers must be vectors of the declared size"
                               source (conj path :init)
                               {:state (:name state) :size size :init init}))
                       (mapv (fn [value index]
                               (normalize-initializer value type source
                                                      (conj path :init index)))
                             init (range))))]
          (cond-> {:name (:name state)
                   :type type
                   :init init
                   :next (:next state)}
            (> size 1) (assoc :size size)
            (:constant state) (assoc :constant true)))))))

(defn- normalize-states
  [states source]
  (let [states (mapv (fn [state index]
                       (normalize-state state source [:state index]))
                     (or states []) (range))
        names (map :name states)]
    (when-not (= (count names) (count (set names)))
      (fail "DSP state names must be unique"
            source [:state] {:states states}))
    states))

(defn normalize-struct
  "Validate and normalize a struct (state-record shape) description.

  Struct descriptions are bound to Vars by `omkamra.dsp/defstruct` and resolved
  and inlined by the linker."
  [value]
  (when-not (and (map? value) (= :struct (:dsp/kind value)))
    (fail "DSP struct reference must resolve to a value defined with dsp/defstruct"
          (:source value) [:struct] {:value value}))
  (let [source (:source value)
        fields (:fields value)]
    (when-not (vector? fields)
      (fail "DSP struct fields must be a vector"
            source [:fields] {:fields fields}))
    (cond-> {:dsp/kind :struct
             :name (:name value)
             :fields (mapv (fn [field index]
                             (normalize-field field source [:fields index]))
                           fields (range))}
      ;; The linker resolves a nested `:struct` reference through the *defining*
      ;; struct's own namespace, so its resolution snapshot and source survive
      ;; normalization (`§3.1`).
      (:source value) (assoc :source (:source value))
      (:resolution value) (assoc :resolution (:resolution value))
      ;; Struct options are defaults for the state slots that reference it.
      (:constant value) (assoc :constant true))))

(defn- expression-type
  "Infer the type of the small source language for declaration checks.

  This is intentionally conservative.  Full expression lowering remains the
  responsibility of `omkamra.dsp.ir`; returning nil here means that lowering
  will provide the more specific unsupported-expression diagnostic."
  [form env source path]
  (cond
    (literals/float-literal? form) :float
    (number? form) (if (integer? form) :int :float)
    (boolean? form) :boolean
    (symbol? form) (get env form)
    ;; A vector literal is a tuple value: a fixed-width product of `:float`
    ;; lanes. An empty vector has no type (the IR refuses it).
    (vector? form)
    (when (seq form)
      (let [types (mapv #(expression-type % env source path) form)]
        (when (every? #{:float} types)
          {:type :tuple :count (count form) :element :float})))
    (seq? form)
    (let [op (first form)
          args (next form)
          arithmetic '#{+ - * /}
          comparisons '#{= not= < <= > >=}
          logical '#{and or not}]
      (cond
        (contains? arithmetic op)
        (when (= 2 (count args))
          (let [types (mapv #(expression-type % env source path) args)]
            (when (and (= 1 (count (set types)))
                       (contains? #{:float :int} (first types)))
              (first types))))

        (contains? comparisons op)
        (when (= 2 (count args))
          (let [types (mapv #(expression-type % env source path) args)
                type (first types)]
            (when (and (= 1 (count (set types)))
                       (if (#{'= 'not=} op)
                         (contains? #{:float :int :boolean} type)
                         (contains? #{:float :int} type)))
              :boolean)))

        (contains? logical op)
        (let [expected (if (= op 'not) 1 2)]
          (when (= expected (count args))
            (when (every? #{:boolean} (map #(expression-type % env source path) args))
              :boolean)))

        (contains? '#{bit-and bit-or bit-xor bit-not
                      bit-shift-left bit-shift-right unsigned-bit-shift-right} op)
        (let [expected (if (= op 'bit-not) 1 2)]
          (when (= expected (count args))
            (when (every? #{:int} (map #(expression-type % env source path) args))
              :int)))

        (builtins/builtin? op)
        (when (builtins/accepts-arity? op (count args))
          (let [types (mapv #(expression-type % env source path) args)]
            (when (every? some? types)
              (builtins/infer-return op types))))

        (= op 'if)
        (let [[condition then else] args]
          (when (and (= 3 (count args))
                     (= :boolean (expression-type condition env source path)))
            (let [then-type (expression-type then env source path)
                  else-type (expression-type else env source path)]
              (when (= then-type else-type) then-type))))

        (= op 'nth)
        ;; The tuple reader: `(nth t i)` with a constant, in-range index.
        (when (and (= 2 (count args)) (integer? (second args)))
          (let [index (second args)
                tuple-type (expression-type (first args) env source path)]
            (when (and (= :tuple (:type tuple-type))
                       (not (neg? index))
                       (< index (:count tuple-type)))
              :float)))

        (= op 'let)
        (let [[bindings & body] args]
          (when (and (vector? bindings)
                     (even? (count bindings))
                     (seq body))
            (loop [pairs (partition 2 bindings)
                   env env]
              (if-let [[[name init] & remaining] (seq pairs)]
                (let [init-type (expression-type init env source path)]
                  (cond
                    (and (valid-name? name) init-type)
                    (recur remaining (assoc env name init-type))
                    ;; Tuple destructuring: `[a b]` binds each name to a lane.
                    (and (vector? name)
                         (= :tuple (:type init-type))
                         (= (count name) (:count init-type))
                         (every? valid-name? name))
                    (recur remaining (into env (map (fn [n] [n :float]) name)))
                    :else nil))
                (expression-type (if (= 1 (count body))
                                   (first body)
                                   (cons 'do body))
                                 env source path)))))

        (= op 'do)
        (when (seq args)
          (expression-type (last args) env source path))

        (= op 'set!)
        (let [[name value] args]
          (when (and (= 2 (count args)) (contains? env name))
            (let [value-type (expression-type value env source path)]
              (when (= value-type (get env name)) value-type))))

        (= op 'int->float)
        (when (and (= 1 (count args))
                   (= :int (expression-type (first args) env source path)))
          :float)
        (= op 'float->int)
        (when (and (= 1 (count args))
                   (= :float (expression-type (first args) env source path)))
          :int)
        (= op 'break) (when (empty? args) :void)
        (= op 'continue) (when (empty? args) :void)
        (= op 'while) :void
        (contains? '#{when dotimes} op) :void
        ;; `cond`/`case` are `:void` without a default; with one their branches
        ;; must agree. Returning nil on disagreement leaves the precise refusal
        ;; to lowering, exactly as the other conservative cases here do.
        (= op 'cond)
        (let [clauses (vec args)]
          (when (and (seq clauses) (even? (count clauses)))
            (let [pairs (partition 2 clauses)]
              (if (= :else (first (last pairs)))
                (let [types (mapv #(expression-type (second %) env source path) pairs)]
                  (when (and (every? some? types) (apply = types))
                    (first types)))
                :void))))
        (= op 'case)
        (let [[expr-form & clauses] args]
          (when (and expr-form (seq clauses))
            (if (odd? (count clauses))
              (let [pairs (partition 2 (butlast clauses))
                    types (mapv #(expression-type (second %) env source path) pairs)
                    all (conj types (expression-type (last clauses) env source path))]
                (when (and (every? some? all) (apply = all)) (first all)))
              :void)))
        (= op 'buffer-load) :float
        (= op 'buffer-store) :void
        ;; Indexed external data access is fully type-checked during portable IR
        ;; lowering, where the declared element type and access mode are known.
        (= op 'data-load) nil
        (= op 'data-store) :void
        (= op 'data-length) :int
        ;; Indexed aggregate-state operations are fully type-checked during
        ;; portable IR lowering, where the state size is available.
        (= op 'state-load) nil
        (= op 'state-store) :void
        :else nil))
    :else nil))

(defn- writes-output?
  "True when a body stores into the process `:output` buffer.

  Such a body is a process, not a scalar function: it writes its result per
  channel instead of returning it (D40)."
  [form]
  (cond
    (seq? form) (boolean (or (and (= 'buffer-store (first form))
                                  (= :output (second form)))
                             (some writes-output? form)))
    (vector? form) (boolean (some writes-output? form))
    (map? form) (boolean (some (fn [[key value]]
                                 (or (writes-output? key) (writes-output? value)))
                               form))
    :else false))

(defn- qualified-definition-name
  "A definition's name qualified by its source namespace, when it is not already
  qualified, so a return-type mismatch can name the callee unambiguously
  (`DSP-T9`)."
  [definition]
  (let [name (:name definition)
        ns-name (:namespace (:source definition))]
    (if (and (symbol? name) (nil? (namespace name)) ns-name)
      (symbol (str ns-name) (str name))
      name)))

(defn- validate-expression-types!
  [body params states return-type source definition-name]
  (let [env (into {}
                  (concat (map (juxt :name :type) params)
                          (map (juxt :name :type) states)))
        actual (expression-type body env source [:body 0])]
    ;; A body that writes the process output buffer is a process: it may be
    ;; `:void` (per-channel stores, D40) instead of returning the one-channel
    ;; scalar sugar. Any other void body is still a mismatch.
    ;; A record/tuple return has already been resolved by the linker (the
    ;; declared shape lives in `:return-record`), and the body's value is checked
    ;; against it during IR lowering, so the scalar comparison does not apply.
    ;; A `:void` return discards whatever its body evaluates to (the helper's
    ;; tail rule, D151), so only a typed return is compared.
    (when (and actual
               (not= :void return-type)
               (not= :record return-type)
               (not= actual return-type)
               (not (and (= :void actual) (writes-output? body))))
      ;; Name the *callee* (`DSP-T9`): the check runs over a helper's own body by
      ;; way of its caller's compile, so without this the message describes a
      ;; form in a definition the caller may not have named.
      (fail "DSP expression does not match the declared return type"
            source [:body 0]
            (cond-> {:expected return-type :actual actual :form body}
              definition-name (assoc :dsp/definition definition-name))))
    (doseq [[index {:keys [name type next]}]
            (keep-indexed (fn [index state]
                            (when (some? (:next state)) [index state]))
                          states)]
      (let [actual (expression-type next env source [:state index :next])]
        (when (and actual (not= actual type))
          (fail "DSP state transition does not match its declared type"
                source [:state index :next]
                {:state name :expected type :actual actual :form next}))))
    actual))

(defn- process-name
  [value source path]
  (let [value (if (and (seq? value)
                       (= 'quote (first value))
                       (= 2 (count value)))
                (second value)
                value)
        value (if (keyword? value) (symbol (name value)) value)]
    (when-not (valid-name? value)
      (fail "DSP process references must name a symbol or keyword"
            source path {:value value}))
    value))

(defn- normalize-process-port
  [port default-name default-type default-channels source path params]
  (let [[name type channels]
        (cond
          (nil? port) [default-name default-type default-channels]
          (or (symbol? port) (keyword? port))
          [(process-name port source path) default-type default-channels]
          (map? port)
          [(:name port)
           (or (:type port) default-type)
           (or (:channels port) default-channels)]
          :else
          (fail "DSP process ports must be names or descriptor maps"
                source path {:port port}))
        name (process-name name source (conj path :name))]
    (when-not (= :float type)
      (fail "DSP process input and output ports must have type :float"
            source (conj path :type) {:type type}))
    (when-not (and (integer? channels) (pos? channels))
      (fail "DSP process channel counts must be positive integers"
            source (conj path :channels) {:channels channels}))
    (when (and (seq params) (not (some #(= name (:name %)) params)))
      (fail "DSP process port refers to an unknown parameter"
            source path {:name name :parameters (mapv :name params)}))
    {:name name :type type :channels channels}))

(defn- normalize-control
  [control source path params]
  (let [[name type]
        (cond
          (or (symbol? control)
              (keyword? control)
              (and (seq? control) (= 'quote (first control))))
          [(process-name control source path) :float]
          (map? control)
          [(process-name (:name control) source path)
           (or (:type control) :float)]
          :else
          (fail "DSP process controls must be names or descriptor maps"
                source path {:control control}))]
    (when-not (some #(= name (:name %)) params)
      (fail "DSP process control refers to an unknown parameter"
            source path {:name name :parameters (mapv :name params)}))
    ;; A control is pure DSP math: how it is *bound* is a compile-time decision
    ;; (N7), so it is said with `:control-bindings` rather than declared here;
    ;; the closed `ControlSource` schema refuses a binding key written in a
    ;; declaration.
    (cond-> {:name name :type type}
      (and (map? control) (contains? control :default))
      (assoc :default
             (do
               (validate-source-form! (:default control) source
                                      (conj path :default))
               (normalize-initializer (:default control) type source
                                      (conj path :default)))))))

(defn data-value-type
  "The DSP value type an external data buffer's element reads and writes as.

  Integer storage (`:i8`, `:u8`, `:i16`, `:u16`, `:i32`) is a DSP `:int`; float
  storage (`:f32`, `:f64`) is a DSP `:float`. The storage *width* is the host's
  business; the language has only the two numeric value types."
  [element-type]
  (if (contains? #{:f32 :f64} element-type) :float :int))

(defn- normalize-buffer-name
  [name source path]
  (when (or (not (keyword? name))
            (str/blank? (clojure.core/name name)))
    (fail "DSP process buffer names must be non-blank keywords"
          source path {:name name}))
  name)

(defn- normalize-data
  [data source]
  (let [data (mapv (fn [entry index]
                     (cond-> {:name (normalize-buffer-name (:name entry) source
                                                           [:process :data index :name])
                              :type (:type entry)
                              :access (or (:access entry) :read)}
                       ;; A struct reference survives a raw normalization for the
                       ;; linker to resolve and inline (`§3.9`).
                       (contains? entry :struct) (assoc :struct (:struct entry))
                       (:struct-name entry) (assoc :struct-name (:struct-name entry))
                       (contains? entry :fields) (assoc :fields (:fields entry))))
                   (or data []) (range))]
    (when-not (= (count data) (count (set (map :name data))))
      (fail "DSP process data buffer names must be unique"
            source [:process :data] {:data data}))
    data))

(defn- normalize-buffers
  [buffers input-channels output-channels source input?]
  (let [default-for (fn [direction]
                      (if (= :input direction) input-channels output-channels))
        buffers (if (nil? buffers)
                  ;; A generator (`:input false`, D23) has no input buffer at
                  ;; all, so its body cannot load a sample and its effects stay
                  ;; free of a spurious `:read-memory`.
                  (cond-> [{:name :output :direction :output
                            :channels output-channels :type :float}]
                    input? (conj {:name :input :direction :input
                                  :channels input-channels :type :float}))
                  (mapv (fn [buffer]
                          (assoc buffer
                                 :name (normalize-buffer-name
                                        (:name buffer) source
                                        [:process :buffers :name])
                                 :channels (or (:channels buffer)
                                               (default-for (:direction buffer)))
                                 :type (or (:type buffer) :float)))
                        buffers))]
    (let [buffer-names (map :name buffers)]
      (when-not (= (count buffer-names) (count (set buffer-names)))
        (fail "DSP process buffer names must be unique"
              source [:process :buffers] {:buffers buffers})))
    (doseq [[index buffer] (map-indexed vector buffers)]
      (when-not (and (integer? (:channels buffer))
                     (pos? (:channels buffer)))
        (fail "DSP process buffer channel counts must be positive integers"
              source [:process :buffers index :channels]
              {:channels (:channels buffer)})))
    (when (some #(and (= :input (:direction %))
                      (not= input-channels (:channels %)))
                buffers)
      (fail "DSP process input buffers must match the input channel count"
            source [:process :buffers]
            {:input-channels input-channels :buffers buffers}))
    (when (some #(and (= :output (:direction %))
                      (not= output-channels (:channels %)))
                buffers)
      (fail "DSP process output buffers must match the output channel count"
            source [:process :buffers]
            {:output-channels output-channels :buffers buffers}))
    (when (some #(and (#{:input :output} (:direction %))
                      (not= :float (:type %)))
                buffers)
      (fail "DSP process input and output buffers must have type :float"
            source [:process :buffers] {:buffers buffers}))
    ;; A process must always declare an output; only a generator (whose
    ;; `:input` is false) may have no input buffer at all.
    (when-not (every? (set (map :direction buffers))
                      (if input? [:input :output] [:output]))
      (fail "DSP process buffers must declare output, and input unless the process is a generator"
            source [:process :buffers] {:buffers buffers :input? input?}))
    buffers))

(defn- normalize-telemetry
  "A process's exported telemetry slots (Ext 5): named int-or-float scalars the
  body writes and a host reads back through the ABI. The type defaults to float,
  and the declaration order is the bit order a host reads them in."
  [telemetry source]
  (mapv (fn [{:keys [name type]}]
          (let [type (or type :float)]
            (when-not (contains? #{:int :float} type)
              (fail "a telemetry slot type must be :int or :float"
                    source [:process :telemetry] {:name name :type type}))
            {:name name :type type}))
        (or telemetry [])))

(defn- normalize-process
  [process params source]
  (let [channels (or (:channels process) 1)
        declared? (contains? process :channels)
        ;; `:input false` declares a generator: it has no sample parameter, no
        ;; input buffer, and every parameter is a control. An absent `:input`
        ;; still means the default port, so `false` is the only way to say
        ;; "none".
        input? (not (false? (:input process)))
        ;; The sample parameter, named by the input port or defaulting to the
        ;; first. Its declared type may be a tuple: a tuple input is a stereo (or
        ;; wider) input read, one lane per buffer channel (N6/R7e).
        sample-param (when input?
                       (or (when-let [name (and (map? (:input process))
                                                (some? (:name (:input process))))]
                             (some #(when (= name (:name %)) %) params))
                           (first params)))
        sample-width (when (and sample-param
                                (tuple-type-value (:type sample-param)))
                       (:count (tuple-type-value (:type sample-param))))
        ;; `:channels N` is symmetric shorthand; the asymmetric counts override
        ;; it per direction, and a tuple input type declares the input width
        ;; itself (N6/R7e).
        input-channels (or (:input-channels process)
                           (when declared? channels)
                           sample-width
                           1)
        output-channels (or (:output-channels process)
                            (when declared? channels)
                            1)
        input (when input?
                (normalize-process-port (:input process)
                                        (:name (first params)) :float input-channels
                                        source [:process :input] params))
        output (normalize-process-port (:output process)
                                       :output :float output-channels
                                       source [:process :output] nil)
        controls (if (contains? process :controls)
                   (:controls process)
                   (if input?
                     (mapv :name (rest params))
                     (mapv :name params)))
        buffers (normalize-buffers (:buffers process) input-channels output-channels
                                   source input?)
        data (normalize-data (:data process) source)
        telemetry (normalize-telemetry (:telemetry process) source)]
    (doseq [[key value] [[:channels channels]
                         [:input-channels input-channels]
                         [:output-channels output-channels]]]
      (when-not (and (integer? value) (pos? value))
        (fail "DSP process channel counts must be positive integers"
              source [:process key] {key value})))
    (let [frames {:name :frames :type :int}
          sample-rate {:name :sample-rate :type :float}
          controls (mapv #(normalize-control % source
                                             [:process :controls %2]
                                             params)
                         controls (range))
          control-names (map :name controls)
          signature-names (concat (when input [(:name input)])
                                  [(:name output)
                                   (:name frames)
                                   (:name sample-rate)]
                                  control-names
                                  (map :name telemetry))
          duplicate-signature-names (->> (frequencies signature-names)
                                         (filter (fn [[_ count]] (> count 1)))
                                         (map first)
                                         sort
                                         vec)
          lifecycle (merge {:init true :reset true} (:lifecycle process))]
      ;; The input and output widths are independent (N6/R7e): a mono→stereo
      ;; voice is the whole point, so there is no match to enforce.
      (when (seq duplicate-signature-names)
        (fail "DSP process signature names must be unique"
              source [:process]
              {:names duplicate-signature-names}))
      (when (and input? (some #(= (:name input) (:name %)) controls))
        (fail "DSP process input cannot also be a control"
              source [:process :controls] {:input (:name input)
                                           :controls control-names}))
      {:input input
       :output output
       :frames frames
       :sample-rate sample-rate
       :execution (or (:execution process) :frame)
       :telemetry telemetry
       :controls controls
       ;; `:channels` keeps its historical meaning -- the *output* width -- so a
       ;; host that sizes an output buffer from it is unaffected; `:input-channels`
       ;; is new, and the asymmetric declaration (N6/R7e) sets either directly.
       :channels output-channels
       :input-channels input-channels
       :output-channels output-channels
       ;; These record whether the author declared a width (symmetrically or
       ;; per direction, or with a tuple input type), so the lowerer counts from
       ;; the body only otherwise (D40).
       :input-channels-declared? (or declared?
                                     (contains? process :input-channels)
                                     (some? sample-width))
       :output-channels-declared? (or declared?
                                      (contains? process :output-channels))
       :channels-declared? (or declared?
                               (contains? process :input-channels)
                               (contains? process :output-channels)
                               (some? sample-width))
       :buffers buffers
       :data data
       :lifecycle lifecycle})))

(defn validate-options
  "Validate compiler options and return only explicitly supplied options."
  [options source path]
  (validate-schema! CompilerOptions options source path)
  (when (contains? options :channels)
    (when-not (pos? (:channels options))
      (fail "DSP compiler channels must be a positive integer"
            source (conj path :channels) {:channels (:channels options)})))
  (when (and (contains? options :loop-bound)
             (some? (:loop-bound options))
             (not (pos? (:loop-bound options))))
    (fail "DSP compiler loop-bound must be a positive integer"
          source (conj path :loop-bound) {:loop-bound (:loop-bound options)}))
  ;; The schema admits any keyword so an unknown mode can be named as an
  ;; unsupported *option* rather than an invalid shape (\u00a72).
  (when (and (contains? options :float->int)
             (not (contains? #{:saturating :native} (:float->int options))))
    (error/fail "DSP compiler :float->int must be :saturating or :native"
                :unsupported-option
                {:dsp/source source
                 :dsp/path (conj path :float->int)
                 :option :float->int
                 :expected #{:saturating :native}
                 :actual (:float->int options)}))
  options)

(defn control-name
  "The symbol a control binding or declaration is keyed by."
  [name]
  (if (keyword? name) (symbol (clojure.core/name name)) name))

(defn normalize-control-binding
  "A control binding as the orthogonal axes, so every consumer reads one shape.

  Every axis defaults (`:scope :voice`, `:rate :block`, `:combine :replace`), so
  a partial `{:scope :rate :combine :lane? :slot?}` map normalizes to a complete
  one; a bare `{:lane … :slot …}` names the control's own lane, in slice 0."
  [binding]
  (let [axes (merge {:scope :voice :rate :block :combine :replace} binding)]
    (cond-> (select-keys axes [:scope :rate :combine])
      (:lane axes) (assoc :lane (control-name (:lane axes)))
      (some? (:slot axes)) (assoc :slot (long (:slot axes))))))

(defn normalize-control-bindings
  "Normalize a `:control-bindings` option, keyed by control symbol.

  Each value is a partial axes map; the defaults are filled in, so lowering
  never has to branch on which axes a caller wrote."
  [bindings]
  (into {}
        (map (fn [[name binding]]
               [(control-name name) (normalize-control-binding binding)]))
        bindings))

(defn normalize-options
  "Return complete compiler options with visible defaults."
  ([options]
   (normalize-options options {} nil))
  ([options source path]
   (let [options (validate-options (or options {}) source path)]
     (merge default-options
            (cond-> options
              (contains? options :control-bindings)
              (update :control-bindings normalize-control-bindings))))))

(defn- normalize-resolution
  [resolution source]
  (let [resolution (or resolution {})]
    (validate-schema! ResolutionContext resolution source [:resolution])
    {:aliases (or (:aliases resolution) {})
     :refers (or (:refers resolution) {})}))

(defn- annotate-control-types
  "A control that declares a non-default type types the parameter it names.

  The parameter shorthand can only express `:float`, so without this a parameter
  would be `:int` when the definition is compiled as a process entry but
  `:float` when the same definition is called as a module. Only a non-`:float`
  control type overrides, so an explicitly typed parameter is left alone (and a
  control that declares nothing keeps the parameter's own type)."
  [params process]
  (let [typed (into {}
                    (keep (fn [control]
                            (let [type (:type control)]
                              (when (and type (not= :float type))
                                [(:name control) type])))
                          (:controls process)))]
    (if (seq typed)
      (mapv (fn [parameter]
              (if-let [type (get typed (:name parameter))]
                (assoc parameter :type type)
                parameter))
            params)
      params)))

(defn normalize
  "Normalize and validate a source descriptor before IR lowering.

  `:dsp/dependencies` is dropped first (N1/R6b): the normalized descriptor is
  pure EDN and never carries it, and on the JVM its values are Vars, which the
  schema would refuse. The source layer has already collected the graph through
  `capture/carried-definitions` by the time a definition is normalized."
  [definition]
  (let [definition (if (map? definition)
                     (dissoc definition :dsp/dependencies)
                     definition)
        source (source-location (when (map? definition)
                                  (:source definition)))]
    (validate-schema! DefinitionSource definition source [])
    (let [params (normalize-params (:params definition) source)
          return-type (normalize-type (or (:return-type definition) :float)
                                      source [:return-type])
          states (normalize-states (:state definition) source)
          body (:body definition)
          collisions (seq (filter (set (map :name params))
                                  (map :name states)))]
      (when collisions
        (fail "DSP parameter and state names must be unique"
              source [:state]
              {:names (vec collisions)
               :parameters (mapv :name params)
               :states (mapv :name states)}))
      (when-not (= 1 (count body))
        (fail "DSP definitions require exactly one body expression"
              source [:body] {:body body}))
      (validate-source-form! (first body) source [:body 0])
      (let [process (when (contains? definition :process)
                      (normalize-process (:process definition) params source))
            ;; A control's declared type types its parameter, so a module call
            ;; and a process entry agree on the parameter's type.
            params (annotate-control-types params process)
            normalized (cond->
                        {:dsp/kind :function
                         :name (:name definition)
                         :params params
                         :return-type return-type
                         :return-record (:return-record definition)
                         :doc (:doc definition)
                         :state states
                         :process process
                         :body (vec body)
                         :source source
                         :resolution (normalize-resolution (:resolution definition)
                                                           source)
                         :options (validate-options (or (:options definition) {})
                                                    source [:options])}
                         (:inline definition) (assoc :inline true)
                         (:process-scoped definition) (assoc :process-scoped true))]
        (validate-expression-types! (first body) params states return-type source
                                    (qualified-definition-name definition))
        normalized))))
