(ns omkamra.dsp.targets.js
  "Structured JavaScript lowering and ES-module emission for DSP IR.

  Lowering turns portable IR into a JavaScript-shaped IR (as before). Emission
  then builds *ClojureScript forms* — plain data — and hands them to
  `squint.compiler`, which owns the JavaScript syntax: statements, `let`
  ordering, operator precedence, and name mangling. Nothing here writes
  JavaScript text except through `js*`, and then only for the exact spellings
  that are the point (`Math.fround`, `| 0`, `break`).

  Three rules follow from letting Squint own the syntax. Each is a *runtime*
  constraint, not a compile-time one, so they are what a change here must
  respect:

  * a local that is `set!` must carry `^:mutable`, or Squint emits `const` and
    the assignment throws when the audio runs (P10d);
  * `break` and `continue` have no ClojureScript form; they are written as
    `(js* \"break\")` and `(js* \"continue\")`;
  * `js*` never names a local — Squint mangles locals — so every value is
    spliced in as `~{}` rather than written by hand;
  * nothing may lower to a `squint_core` reference, because the artifact is a
    standalone module. Squint calls its standard library for any value it cannot
    prove is a boolean, so booleans are built from native comparisons, boolean
    arguments and locals are declared `^boolean`, and `and`/`or`/`not` only ever
    see operands Squint can prove boolean."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [omkamra.dsp.numbers :as numbers]
            [omkamra.dsp.targets.common :as common]
            ;; Squint owns the JavaScript syntax, and it is portable (P13c): the
            ;; two worlds both hand it the same ClojureScript the emitter builds
            ;; and both get the module text they compare. It is a *compiler*
            ;; dependency, so only the compiler half of a build reaches it — a
            ;; runtime-only consumer never requires this namespace.
            [squint.compiler :as squint]))

(def ^:dynamic *precision* nil)

(def ^:dynamic *float->int*
  "The narrowing policy the module is emitted for: `:saturating` (default) or
  `:native` (\u00a72). Bound by `emit-forms` from the artifact's options."
  :saturating)

(def ^:dynamic *callee*
  "The calling context while a definition's body is emitted.

  `:names` is one map for the whole module, so a call site finds its callee's
  emitted name. `:layout` is the current definition's split-arena layout (Ext 2),
  and `:float-base`/`:int-base` are the forms naming its partition base in each
  arena, or nil for the process entry, whose arenas start at zero and therefore
  pay nothing. A callee adds its base to the relative state indices its IR
  carries (D47)."
  nil)

(def ^:dynamic *region-ids*
  "The function IDs whose callee needs the current frame (F2, F3).

  A region is frame-indexed and a lane read is per-frame, and a callee is a
  per-sample function, so a callee that does either is handed the frame; a callee
  that does neither is not. Bound while a process body is lowered, because a call
  site records the fact on its `:call`."
  #{})

(def ^:private arena-float-base-name
  "The callee ABI's float-arena base parameter (Ext 2). Prefixed like everything
  else the emitter introduces, so it cannot collide with a control or a local."
  '__dsp_base_f)

(def ^:private arena-int-base-name
  "The callee ABI's int-arena base parameter (Ext 2)."
  '__dsp_base_i)

(defn- class-base-before
  "How many slots of `class` precede logical slot `partition-base`."
  [class partition-base]
  (count (remove nil? (take partition-base (get (:layout *callee*) class)))))

(defn- class-base-form
  "The form for one class's base at a call site: the partition's first slot of
  that class in this arena, plus the enclosing definition's own base for the class
  when it is itself a callee."
  [class partition-base]
  (let [physical (class-base-before class partition-base)
        enclosing (if (= class :float)
                    (:float-base *callee*)
                    (:int-base *callee*))]
    (cond
      (nil? enclosing) physical
      (zero? physical) enclosing
      :else (list '+ enclosing physical))))

(defn- call-base-form
  "The two arena bases a call passes for its callee's partition (Ext 2): the
  float and int physical offsets of the partition's first slot of each class."
  [partition-base]
  [(class-base-form :float (long (or partition-base 0)))
   (class-base-form :int (long (or partition-base 0)))])

(defn- callee-name
  [function-id]
  (or (get-in *callee* [:names function-id])
      (throw (ex-info "JS call site refers to a definition that was not emitted"
                      {:function-id function-id
                       :emitted (vec (keys (:names *callee*)))}))))

(defn- definition-name
  "A module-level name for one definition, mangled and indexed so two definitions
  cannot mangle onto each other."
  [index id]
  (symbol (str "__dsp_fn" index "_"
               (str/replace (str id) #"[^A-Za-z0-9_$]" "_"))))

(defn- f64?
  []
  (case *precision*
    :f64 true
    :f32 false
    (throw (ex-info "JS lowering requires explicit DSP precision"
                    {:precision *precision*}))))

(defn- identifier
  [name]
  (common/mangle name "A-Za-z0-9_$"))

(defn- lower-expression
  [expression]
  (case (:op expression)
    :const {:op :constant :value (:value expression) :type (:type expression)}
    :local {:op :local :name (:name expression) :type (:type expression)}
    (:state-load :array-load)
    (cond-> {:op (if (= :array-load (:op expression)) :array-load :state-load)
             :index (:index expression) :type (:type expression)}
      (:element-index expression)
      (assoc :element-index (lower-expression (:element-index expression))))
    :frame {:op :frame :type :int}
    :frames {:op :frames :type :int}
    :sample-rate {:op :sample-rate :type :float}
    :frame-offset expression
    :frame-plus {:op :frame-plus
                 :offset (lower-expression (:offset expression))
                 :type :int}
    :channel {:op :channel :type :int}
    :buffer-load {:op :buffer-load
                  :buffer-id (:buffer-id expression)
                  :channel (if (map? (:channel expression))
                             (lower-expression (:channel expression))
                             (:channel expression))
                  :per-channel? (:per-channel? expression)
                  :index (lower-expression (:index expression))}
    :data-load {:op :data-load
                :data-id (name (:data-id expression))
                :type (:type expression)
                :index (lower-expression (:index expression))}
    :data-length {:op :data-length
                  :data-id (name (:data-id expression))
                  :type :int}
    :binary {:op :binary :operator (:operator expression) :type (:type expression)
             :left (lower-expression (:left expression))
             :right (lower-expression (:right expression))}
    :compare {:op :compare :operator (:operator expression) :type :boolean
              :left (lower-expression (:left expression))
              :right (lower-expression (:right expression))}
    :logical {:op :logical :operator (:operator expression) :type :boolean
              :args (mapv lower-expression (:args expression))}
    :bitwise {:op :bitwise :operator (:operator expression) :type :int
              :args (mapv lower-expression (:args expression))}
    :builtin {:op :builtin :builtin (:builtin expression) :type (:type expression)
              :args (mapv lower-expression (:args expression))}
    :convert {:op :convert :operator (:operator expression) :type (:type expression)
              :value (lower-expression (:value expression))}
    :call (cond-> {:op :call
                   :function-id (:function-id expression)
                   :base (:state-base expression)
                   :args (mapv lower-expression (:args expression))
                   :type (:type expression)}
            (contains? *region-ids* (:function-id expression)) (assoc :frame? true))
    (throw (ex-info "unsupported expression in JS lowering"
                    {:expression expression}))))

(defn- lower-statement
  [statement]
  (case (:op statement)
    :block {:op :block
            :statements (mapv lower-statement (:statements statement))}
    :declare (cond-> (select-keys statement [:op :name :type])
               (:init statement) (assoc :init (lower-expression (:init statement))))
    :assign (assoc statement :value (lower-expression (:value statement)))
    :expression (assoc statement :value (lower-expression (:value statement)))
    :return (assoc statement :value (lower-expression (:value statement)))
    :if {:op :if
         :condition (lower-expression (:condition statement))
         :then (lower-statement (:then statement))
         :else (lower-statement (:else statement))}
    :while {:op :while
            :condition (lower-expression (:condition statement))
            :body (lower-statement (:body statement))
            :bound (:bound statement)}
    :buffer-store {:op :buffer-store
                   :buffer-id (:buffer-id statement)
                   :channel (if (map? (:channel statement))
                              (lower-expression (:channel statement))
                              (:channel statement))
                   :per-channel? (:per-channel? statement)
                   :index (lower-expression (:index statement))
                   :value (lower-expression (:value statement))}
    :data-store {:op :data-store
                 :data-id (name (:data-id statement))
                 :type (:type statement)
                 :index (lower-expression (:index statement))
                 :value (lower-expression (:value statement))}
    (:state-store :array-store)
    (cond-> {:op (if (= :array-store (:op statement)) :array-store :state-store)
             :index (:index statement)
             :type (:type statement)
             :value (lower-expression (:value statement))}
      (:element-index statement)
      (assoc :element-index (lower-expression (:element-index statement))))
    (:break :continue) statement
    (throw (ex-info "unsupported statement in JS lowering"
                    {:statement statement}))))

(defn lower
  [ir]
  (case (:op ir)
    :function {:op :function
               :name (:name ir)
               :precision (:precision ir)
               ;; Carried to emission: `emit-forms` binds `*float->int*` from here.
               :options (:options ir)
               :params (:params ir)
               :body (lower-statement (:body ir))}
    :process (binding [*region-ids* (into #{}
                                          (keep (fn [[id definition]]
                                                  (when (seq (:region-slots definition))
                                                    id)))
                                          (:definitions ir))]
               {:op :process
                :name (:name ir)
                :precision (:precision ir)
                :options (:options ir)
                :channels (:channels ir)
                ;; A generator (`:input false`, D23) has no input buffer, so its
                ;; `process` takes no input argument and the emitted arity matches
                ;; the ABI's derived argument indices.
                :input? (boolean (some #(= :input (:direction %)) (:buffers ir)))
                :controls (:controls ir)
                :state (:state ir)
                :scratch (:scratch ir)
                :frames (:frames ir)
                :sample-rate (:sample-rate ir)
                :lanes (:lanes ir)
                :shared (:shared ir)
                ;; Ext 4: a block body runs once and owns its `frame`, so the
                ;; target emits no frame loop and no frame counter.
                :block? (= :block (:execution ir))
                :frame-body (lower-statement (:frame-body ir))
                ;; Definitions this target was asked to call, in emission order;
                ;; the rest were copied into their call sites (D47).
                :definitions (into (array-map)
                                   (map (fn [[id definition]]
                                          [id (merge {:params (:params definition)
                                                      :body (lower-statement (:body definition))
                                                      ;; Ext 2 needs a callee's own slot
                                                      ;; classes to compute its split-arena
                                                      ;; layout.
                                                      :state (:state definition)
                                                      :scratch (:scratch definition)}
                                                     (common/abi-flags definition))]))
                                   (:definitions ir))})
    (throw (ex-info "unsupported IR entry in JS lowering" {:ir ir}))))

;; ---------------------------------------------------------------------------
;; JavaScript IR -> ClojureScript forms
;; ---------------------------------------------------------------------------

;; The module's own names. Everything the emitter introduces is prefixed, so it
;; cannot collide with a control name or a lowered local; the argument names of
;; `process` are the ABI's, and are the one place Squint's mangling is invisible
;; to the host.
(def ^:private state-arena '__dsp_state)
(def ^:private state-int-arena '__dsp_state_int)
(def ^:private data-name '__dsp_data)
(def ^:private set-buffer-name '__dsp_set_buffer)
(def ^:private frame-counter 'frame)
(def ^:private init-name '__dsp_init)
(def ^:private reset-name '__dsp_reset)
(def ^:private destroy-name '__dsp_destroy)
(def ^:private process-name '__dsp_process)

(def ^:private fround-helper '__dsp_fround)
(def ^:private i32-helper '__dsp_i32)
(def ^:private imul-helper '__dsp_imul)
(def ^:private sat-helper '__dsp_sat_int)

(defn- number-form
  "A floating-point literal, already coerced to the target width.

  A `js*` snippet carrying the spelling, which is the same device this emitter
  writes every exact JavaScript spelling with — and here it is what keeps the
  literal a function of the kernel rather than of the world: a number prints as
  `2.0` on the JVM and as `2` in a browser, which has one number type and no way
  to tell them apart (D78), and a symbol whose name is the spelling would read
  back as a name rather than as a literal. It also leaves the emitted *form* as
  data both worlds can compare, which is what the harness does."
  [value]
  (let [literal (list 'js* ((if (f64?) numbers/f64->text numbers/f32->text) value))]
    (if (f64?) literal (list fround-helper literal))))

(defn- coerce-form
  "Coerce a form to a DSP type, the way the target's arithmetic requires.

  A boolean needs no coercion here: a boolean value is either a comparison or a
  logical, which already lower to a real JavaScript boolean, or an argument that
  `normalize-booleans` has already turned into one."
  [type form]
  (case type
    :int (list i32-helper form)
    :float (if (f64?) form (list fround-helper form))
    form))

(defn- default-form
  "The initial value of a declaration the lowering left without one.

  The float default goes through `number-form` like every other float literal:
  a bare `0.0` prints as `0.0` here and `0` in a browser, so it would make the
  module text host-dependent (P13c found exactly this in an `if` result)."
  [type]
  (case type
    :int 0
    :boolean false
    (number-form 0.0)))

(def ^:private binary-tokens
  {:+ "+" :- "-" :* "*" :/ "/" :rem "%"
   :bit-and "&" :bit-or "|" :bit-xor "^"
   :bit-shift-left "<<" :bit-shift-right ">>" :unsigned-bit-shift-right ">>>"})

;; Squint reaches for its standard library for anything it cannot prove is already
;; a boolean: `and`/`or`/`not` become `squint_core.truth_`/`squint_core.not`, `=`
;; becomes `squint_core._EQ_`, and an `if`/`while` condition it cannot prove
;; boolean is wrapped in `squint_core.truth_`. A kernel has to be a standalone
;; module, so the emitter stays inside what Squint lowers to plain JavaScript:
;; the native comparisons below, or from an argument declared `^boolean`.
(def ^:private native-comparisons
  {:< '< :<= '<= :> '> :>= '>= := '==})

(defn- js-binary
  [tokens operator left right]
  (list 'js* (str "((~{} " (tokens operator) " ~{}))") left right))

(declare expression-form boolean-form)

(defn- known-boolean?
  "True when Squint can already see that a form is a boolean, which is what stops
  it wrapping the form in a standard-library call. A native comparison is one, and
  so is `and`/`or`/`not` of booleans."
  [expression]
  (case (:op expression)
    :compare true
    :logical true
    :constant (= :boolean (:type expression))
    false))

(defn- truth-form
  "A form Squint reads as a boolean. Every boolean here is a real boolean, so
  comparing it with `true` is exact."
  [form]
  (list '== form true))

(defn- boolean-form
  "An expression as a boolean Squint can prove is a boolean."
  [expression]
  (if (known-boolean? expression)
    (expression-form expression)
    (truth-form (expression-form expression))))

(defn- logical-form
  "`and`, `or`, and `not` are ordinary ClojureScript forms here: given boolean
  operands, Squint lowers them to `&&`, `||`, and `!` without a library call."
  [expression]
  (let [[left right] (:args expression)]
    (case (:operator expression)
      :not (list 'not (boolean-form left))
      :and (list 'and (boolean-form left) (boolean-form right))
      :or (list 'or (boolean-form left) (boolean-form right)))))

(defn- state-arena-access
  "The `[arena index-form]` for a logical state/scratch slot access (Ext 2).

  The arena is the float or int array the slot's class belongs to; the index is
  the slot's physical offset in that arena, plus the enclosing callee's base for
  its class and any element index."
  [logical-index element-index]
  (let [{:keys [layout float-base int-base]} *callee*
        element-form (when element-index (expression-form element-index))
        float-index (nth (:float layout) logical-index)
        int-index (nth (:int layout) logical-index)
        physical (fn [offset base]
                   (let [parts (cond-> [offset]
                                 base (conj base)
                                 element-form (conj element-form))]
                     (if (= 1 (count parts))
                       (first parts)
                       (apply list '+ parts))))]
    (if (some? float-index)
      [state-arena (physical float-index float-base)]
      [state-int-arena (physical int-index int-base)])))

(defn- state-access-form
  "A `(aget arena index)` form for a logical state/scratch slot."
  [logical-index element-index]
  (let [[arena index] (state-arena-access logical-index element-index)]
    (list 'aget arena index)))

(defn- buffer-form
  [operation]
  (let [name (symbol (name (:buffer-id operation)))]
    ;; Only a per-channel buffer is subscripted, so a flat lane region is read
    ;; the same way at every channel.
    (if (:per-channel? operation)
      (list 'aget name (if (map? (:channel operation))
                         (expression-form (:channel operation))
                         (:channel operation)))
      name)))

(defmulti emit-builtin
  "A JavaScript form for a primitive builtin, dispatched on `[operator type]`."
  (fn [expression] [(:builtin expression) (:type expression)]))

(defmethod emit-builtin :default
  [expression]
  (throw (ex-info "JavaScript backend does not implement this DSP builtin"
                  {:builtin (:builtin expression) :type (:type expression)})))

(defn- unary-builtin
  [method expression]
  (list 'js* (str method "(~{})") (expression-form (first (:args expression)))))

(defn- binary-builtin
  [method expression]
  (list 'js* (str method "(~{}, ~{})")
        (expression-form (first (:args expression)))
        (expression-form (second (:args expression)))))

(defmethod emit-builtin [:abs :float] [e] (unary-builtin "Math.abs" e))
(defmethod emit-builtin [:abs :int] [e] (unary-builtin "Math.abs" e))
(defmethod emit-builtin [:min :float] [e] (binary-builtin "Math.min" e))
(defmethod emit-builtin [:max :float] [e] (binary-builtin "Math.max" e))
(defmethod emit-builtin [:min :int] [e] (binary-builtin "Math.min" e))
(defmethod emit-builtin [:max :int] [e] (binary-builtin "Math.max" e))
(defmethod emit-builtin [:floor :float] [e] (unary-builtin "Math.floor" e))
(defmethod emit-builtin [:ceil :float] [e] (unary-builtin "Math.ceil" e))
(defmethod emit-builtin [:trunc :float] [e] (unary-builtin "Math.trunc" e))
(defmethod emit-builtin [:sqrt :float] [e] (unary-builtin "Math.sqrt" e))
(defmethod emit-builtin [:exp :float] [e] (unary-builtin "Math.exp" e))
(defmethod emit-builtin [:sin :float] [e] (unary-builtin "Math.sin" e))
(defmethod emit-builtin [:cos :float] [e] (unary-builtin "Math.cos" e))
(defmethod emit-builtin [:tan :float] [e] (unary-builtin "Math.tan" e))
(defmethod emit-builtin [:asin :float] [e] (unary-builtin "Math.asin" e))
(defmethod emit-builtin [:acos :float] [e] (unary-builtin "Math.acos" e))
(defmethod emit-builtin [:atan :float] [e] (unary-builtin "Math.atan" e))
(defmethod emit-builtin [:atan2 :float] [e] (binary-builtin "Math.atan2" e))
(defmethod emit-builtin [:log :float] [e] (unary-builtin "Math.log" e))
(defmethod emit-builtin [:pow :float] [e] (binary-builtin "Math.pow" e))
(defmethod emit-builtin [:sinh :float] [e] (unary-builtin "Math.sinh" e))
(defmethod emit-builtin [:cosh :float] [e] (unary-builtin "Math.cosh" e))
(defmethod emit-builtin [:tanh :float] [e] (unary-builtin "Math.tanh" e))

(defmethod emit-builtin [:copysign :float]
  [expression]
  ;; JavaScript has no `Math.copysign`. Each operand is read once: the magnitude
  ;; is `Math.abs`, and the sign comes from `Math.sign`, whose `-0` for a negative
  ;; zero is read back through `1 / sign` (a `-0` gives `-Infinity`). A boolean
  ;; factor keeps that sign without repeating either operand, so a nested
  ;; `copysign` cannot double the emitted code (Bug 14).
  (let [x (expression-form (first (:args expression)))
        y (expression-form (second (:args expression)))]
    (list 'js* "(Math.abs(~{}) * ((1 / Math.sign(~{})) < 0 ? -1 : 1))" x y)))

(defmethod emit-builtin [:rem :int]
  [expression]
  (js-binary binary-tokens :rem
             (expression-form (first (:args expression)))
             (expression-form (second (:args expression)))))

(defn- expression-form
  [expression]
  (case (:op expression)
    :constant (case (:type expression)
                :boolean (if (:value expression) true false)
                :int (int (:value expression))
                (number-form (:value expression)))
    :local (coerce-form (:type expression) (:name expression))
    :frame frame-counter
    :frames 'frames
    :sample-rate 'sampleRate
    :channel 'channel
    :frame-offset (list '+ frame-counter (:offset expression))
    :frame-plus (list '+ frame-counter (expression-form (:offset expression)))
    (:state-load :array-load)
    (let [access (state-access-form (:index expression) (:element-index expression))]
      ;; A typed arena stores a boolean slot as `0`/`1`, and `truth-form`
      ;; compares with `true`, which `1` would fail; a boolean load puts the
      ;; boolean back.
      (if (= :boolean (:type expression))
        (list 'js* "(!!~{})" access)
        (coerce-form (:type expression) access)))
    :buffer-load (coerce-form :float
                              (list 'aget (buffer-form expression)
                                    (expression-form (:index expression))))
    ;; An external data region is a host-uploaded typed array in the kernel's
    ;; `data` object, keyed by the region's name; the element type is the array's
    ;; own, so a `:u8` region is a `Uint8Array` and needs no mask here.
    :data-load (coerce-form (:type expression)
                            (list 'aget (list 'aget data-name (:data-id expression))
                                  (expression-form (:index expression))))
    :data-length (coerce-form :int
                              (list 'js* "(~{}).length"
                                    (list 'aget data-name (:data-id expression))))
    :binary (let [left (expression-form (:left expression))
                  right (expression-form (:right expression))
                  operator (:operator expression)]
              (coerce-form
               (:type expression)
               (if (and (= :int (:type expression)) (= :* operator))
                 ;; `((a * b) | 0)` is not the int32 product: a product past
                 ;; 2^53 is rounded to a double first, so `| 0` keeps the low bits
                 ;; of the *rounding*. `Math.imul` is the operation the language
                 ;; means, and the operands are already int32 (P16).
                 (list imul-helper left right)
                 (js-binary binary-tokens operator left right))))
    :compare (let [left (expression-form (:left expression))
                   right (expression-form (:right expression))
                   operator (:operator expression)]
               (if-let [native (native-comparisons operator)]
                 (list native left right)
                 ;; `:not=` has no native ClojureScript operator that is not `=`'s
                 ;; deep equality; `(not (== a b))` is exactly `!(a === b)`.
                 (list 'not (list '== left right))))
    :logical (logical-form expression)
    :bitwise (if (= :bit-not (:operator expression))
               (coerce-form :int (list 'js* "(~ ~{})"
                                       (expression-form (first (:args expression)))))
               (coerce-form :int
                            (js-binary binary-tokens (:operator expression)
                                       (expression-form (first (:args expression)))
                                       (expression-form (second (:args expression))))))
    :builtin (coerce-form (:type expression) (emit-builtin expression))
    ;; A call to a definition that was lowered to a function of this kernel (D47).
    ;; The arena is per kernel object and the functions close over it, so neither
    ;; the arena nor the entry's buffers travel: only the partition base, the two
    ;; context values every definition may reference, and the arguments.
    :call (list* (callee-name (:function-id expression))
                 (concat (call-base-form (:base expression))
                         ['frames 'sampleRate]
                         ;; Something a callee needs by frame is handed the current
                         ;; frame (F2) and something that reads a lane the lane
                         ;; region (F3) — the caller's own, which is the one
                         ;; region a shared lane has. The optional elements and the
                         ;; arguments are one seq, or `list*` would splice only the
                         ;; last and a `when`'s nil would become a literal
                         ;; argument.
                         (when (:frame? expression) ['frame])
                         (map expression-form (:args expression))))
    :convert (case (:operator expression)
               :int->float (coerce-form :float (expression-form (:value expression)))
               ;; `:native` is the historical `__dsp_i32(Math.trunc(x))`; the
               ;; default `:saturating` helper clamps NaN, infinities, and
               ;; out-of-range values so every execution path agrees (\u00a72).
               :float->int (if (= :native *float->int*)
                             (coerce-form :int
                                          (list 'js* "Math.trunc(~{})"
                                                (expression-form (:value expression))))
                             (list sat-helper (expression-form (:value expression)))))
    (throw (ex-info "unsupported expression in JS emission"
                    {:expression expression}))))

(declare statement-forms)

(defn- loop-form
  "A `while`, with the loop's statically required iteration bound when it has
  one. The counter is checked before the body, so a loop that cannot finish
  traps instead of running until the audio thread starves."
  [{:keys [condition body bound]}]
  (let [body (statement-forms [body])]
    (if bound
      (let [counter (with-meta (gensym "__iter") {:mutable true})
            reached (gensym "__reached")]
        (list 'let [counter 0]
              (list 'while (boolean-form condition)
                    (cons 'do
                          (concat
                           [(list 'let [reached (list '>= counter bound)]
                                  (list 'set! counter (list '+ counter 1))
                                  (list 'if (truth-form reached)
                                        (list 'throw
                                              (list 'js/Error.
                                                    "DSP loop exceeded its iteration bound"))
                                        nil))]
                           body)))))
      (list 'while (boolean-form condition) (cons 'do body)))))

(defn- statement-form
  ;; A trailing `:return` is a function's value, and Squint returns a body's last
  ;; form, so it is emitted as the value itself. Any other position is an early
  ;; return the syntax needs said out loud.
  ([statement] (statement-form statement true))
  ([statement last?]
   (case (:op statement)
     :assign (list 'set! (:name statement) (expression-form (:value statement)))
     :expression (expression-form (:value statement))
     :return (if last?
               (expression-form (:value statement))
               (list 'js* "return ~{}" (expression-form (:value statement))))
     :if (list 'if (boolean-form (:condition statement))
               (cons 'do (statement-forms [(:then statement)]))
               (cons 'do (statement-forms [(:else statement)])))
     :while (loop-form statement)
     :break '(js* "break")
     :continue '(js* "continue")
     :buffer-store (list 'aset (buffer-form statement)
                         (expression-form (:index statement))
                         (coerce-form :float (expression-form (:value statement))))
     :data-store (list 'aset (list 'aget data-name (:data-id statement))
                       (expression-form (:index statement))
                       (coerce-form (:type statement) (expression-form (:value statement))))
     (:state-store :array-store)
     (let [[arena index] (state-arena-access (:index statement)
                                             (:element-index statement))]
       (list 'aset arena index
             (coerce-form (:type statement) (expression-form (:value statement)))))
     (throw (ex-info "unsupported statement in JS emission"
                     {:statement statement})))))

(defn- statement-forms
  "The forms a statement sequence becomes.

  A declaration opens a `let`, so a local is declared where the target declared
  it and the rest of the sequence is its body; the rest of the sequence is
  therefore nested inside it rather than appended after it."
  [statements]
  (when (seq statements)
    (let [statement (first statements)
          remaining (rest statements)]
      (case (:op statement)
        :block (concat (statement-forms (:statements statement))
                       (statement-forms remaining))
        :declare (let [name (:name statement)
                       metadata (cond-> {:mutable true}
                                  (= :boolean (:type statement))
                                  (assoc :tag 'boolean))
                       init (if (contains? statement :init)
                              (expression-form (:init statement))
                              (default-form (:type statement)))]
                   ;; Every declared local is mutable: the target's assigns are
                   ;; not known here, and a `set!` to a `const` is a runtime
                   ;; error rather than a compile-time one. A boolean local is
                   ;; also tagged, so Squint lowers the boolean forms around it
                   ;; to native JavaScript.
                   [(list 'let [(with-meta name metadata) init]
                          (cons 'do (statement-forms remaining)))])
        (cons (statement-form statement (empty? remaining))
              (statement-forms remaining))))))

;; ---------------------------------------------------------------------------
;; The module
;; ---------------------------------------------------------------------------

(defn- arena-slots
  "Every arena slot's type, state first then scratch. A fixed-size array's slot
  is one entry per element."
  [js-ir]
  (concat (mapcat (fn [{:keys [type size]}]
                    (repeat (or size 1) type))
                  (:state js-ir))
          (mapcat (fn [{:keys [type size]}]
                    (repeat (or size 1) type))
                  (:scratch js-ir))))

(defn- arena-class-layout
  "The split-arena layout (Ext 2): for each logical arena slot, its physical
  index in the float or int array (the other is nil), in `arena-slots` order,
  plus the two array lengths.

  A float slot goes to the float array and an int or boolean slot to the int
  array, each packed in logical order, so a mixed program pays one array per
  physical class and nothing is boxed."
  [js-ir]
  (loop [remaining (arena-slots js-ir)
         float-index 0
         int-index 0
         float-layout (transient [])
         int-layout (transient [])]
    (if-let [type (first remaining)]
      (if (= :float type)
        (recur (rest remaining) (inc float-index) int-index
               (conj! float-layout float-index) (conj! int-layout nil))
        (recur (rest remaining) float-index (inc int-index)
               (conj! float-layout nil) (conj! int-layout int-index)))
      {:float (persistent! float-layout)
       :int (persistent! int-layout)
       :float-count float-index
       :int-count int-index})))

(defn- float-arena-form
  [layout]
  (list (if (f64?) 'js/Float64Array. 'js/Float32Array.) (:float-count layout)))

(defn- int-arena-form
  [layout]
  (list 'js/Int32Array. (:int-count layout)))

(defn- init-forms
  "The instructions that put the initial state back: a zero fill of both arenas,
  then the non-zero initializers, each stored into its own physical class.

  This is a `.bss` bootstrap plus a `.data` section. Both arrays are zeroed
  first — `reset` runs the same code over state a voice has since written, so the
  zeros have to be put *back*, not merely left alone — and only then are the
  non-zero initializers stored. Before this every initializer was its own store,
  including the 48 000 zeroes of a delay line's buffer."
  [js-ir layout]
  (cons (list '.fill state-arena 0)
        (cons (list '.fill state-int-arena 0)
              (mapcat (fn [{:keys [index init type size]}]
                        (keep-indexed
                         (fn [offset value]
                           (when-not (common/zero-initializer? type value (f64?))
                             (let [logical (+ index offset)
                                   float-index (nth (:float layout) logical)
                                   int-index (nth (:int layout) logical)
                                   arena (if (some? float-index)
                                           state-arena
                                           state-int-arena)
                                   slot (if (some? float-index) float-index int-index)]
                               (list 'aset arena slot
                                     (coerce-form type
                                                  (expression-form {:op :constant
                                                                    :type type
                                                                    :value value}))))))
                         (if (= 1 (or size 1)) [init] init)))
                      (:state js-ir)))))

(defn- parameter-symbol
  "A parameter as a binding symbol, tagged when it is a boolean so Squint lowers
  the boolean forms around it to native JavaScript."
  [parameter]
  (let [name (symbol (identifier (:name parameter)))]
    (if (= :boolean (:type parameter))
      (with-meta name {:tag 'boolean})
      name)))

(defn- normalize-booleans
  "A boolean argument may arrive as a number: an `AudioParam` is a number, and a
  pool's control arrays are numeric. The boundary turns each one into a real
  boolean, once — `(not (not x))` is `!!x`, because the argument is `^boolean` —
  so that everything downstream is a boolean and can be compared with `true`."
  [parameters body]
  (let [names (map parameter-symbol (filter #(= :boolean (:type %)) parameters))]
    (if (seq names)
      (list 'let (vec (mapcat (fn [name]
                                [name (list 'not (list 'not name))])
                              names))
            body)
      body)))

(defn- callee-form
  "One `letfn` binding per definition the target was asked to call (D47).

  The four leading parameters are the ABI: the partition base, then the two context
  values every definition may reference. A callee reaches nothing else — its
  environment has no bindings — and the arena needs no parameter because these
  functions are defined inside the kernel and close over it. A callee that
  addresses anything by frame takes the current frame next (F2, F3) and a
  lane-reading one the lane region after that (F3), in the order the call site
  passes them — and, in a fused artifact, the base of the lane slice it reads after
  that (F4).

  The form is `(name [args] body)`, like every other `letfn` binding here: emitting
  a `defn` instead makes Squint name the entry itself (`defn_6`), and two of them
  collide as `Identifier 'defn_6' has already been declared`."
  [name definition]
  (let [layout (arena-class-layout definition)]
    (binding [*callee* {:names (:names *callee*)
                        :layout layout
                        :float-base arena-float-base-name
                        :int-base arena-int-base-name}]
      (list name
            (vec (concat [arena-float-base-name arena-int-base-name
                          'frames 'sampleRate]
                         (when (:frame? definition) ['frame])
                         (map parameter-symbol (:params definition))))
            (normalize-booleans (:params definition)
                                (cons 'do (statement-forms [(:body definition)])))))))

(defn- process-form
  [js-ir]
  (let [controls (map parameter-symbol (:controls js-ir))
        params (vec (concat (when (:input? js-ir) ['input])
                            ['output 'frames 'sampleRate]
                            controls
                            ;; Any number of lanes is one flat region, so it is
                            ;; one argument rather than one per lane.
                            (when (seq (:lanes js-ir)) ['lanes])
                            ;; The pool's shared region is one more region of the
                            ;; same shape, one argument rather than one per
                            ;; shared control (M5).
                            (when (seq (:shared js-ir)) ['shared])))
        names (into (array-map)
                    (map-indexed (fn [index [id _]]
                                   [id (definition-name index id)]))
                    (:definitions js-ir))
        ;; The binding is written out at each site rather than put behind a
        ;; helper, and that is not a style choice: the emitter resolves a call
        ;; site's callee *while it builds* the form, so the binding has to wrap
        ;; the construction. Behind a function it took an already-emitted
        ;; argument, the binding came too late, and the result was `*callee*` nil
        ;; inside a call — which the module's own error message then reported as
        ;; a definition that was never emitted.
        layout (arena-class-layout js-ir)
        callees (binding [*callee* {:names names}]
                  (mapv (fn [[id definition]]
                          (callee-form (get names id) definition))
                        (:definitions js-ir)))
        frame (with-meta frame-counter {:mutable true})
        ;; One evaluation per frame (D40): no channel loop. A block body (Ext 4)
        ;; runs once; its own `frame` is an IR local, so no counter or loop is
        ;; emitted and the body sees `frames` as an ordinary context value.
        body (binding [*callee* {:names names :layout layout
                                 :float-base nil :int-base nil}]
               (normalize-booleans
                (:controls js-ir)
                (if (:block? js-ir)
                  (cons 'do (statement-forms [(:frame-body js-ir)]))
                  (list 'let [frame 0]
                        (list 'while (list '< frame-counter 'frames)
                              (cons 'do
                                    (concat
                                     (statement-forms [(:frame-body js-ir)])
                                     [(list 'set! frame-counter
                                            (list i32-helper
                                                  (list '+ frame-counter 1)))])))))))]
    (list 'defn (with-meta 'createKernel {:export true}) []
          (list 'let [state-arena (float-arena-form layout)
                      state-int-arena (int-arena-form layout)
                      ;; External typed data regions (Ext 1), host-uploaded through
                      ;; `setBuffer` after creation: a plain object keyed by the
                      ;; region name, each value the host's typed array.
                      data-name (list 'js* "({})")]
                (list 'letfn (into [(list init-name []
                                          (cons 'do (init-forms js-ir layout)))
                                    (list reset-name [] (list init-name))
                                    ;; `destroy` is the release half of the lifecycle
                                    ;; vocabulary: it drops the instance's persistent
                                    ;; state, and the kernel object is then ready to be
                                    ;; collected.
                                    (list destroy-name []
                                          (cons 'do [(list '.fill state-arena 0)
                                                     (list '.fill state-int-arena 0)]))]
                                   (conj callees
                                         (list set-buffer-name ['id 'array]
                                               (list 'aset data-name 'id 'array))
                                         (list process-name params body)))
                      (list init-name)
                      ;; The kernel object exposes both arenas as well as the
                      ;; lifecycle, so a host can read a voice's special slots
                      ;; (D39) without a second entry point; its data regions are
                      ;; uploaded through `setBuffer` (Ext 1).
                      (list 'js* (str "({process: ~{}, init: ~{}, reset: ~{},"
                                      " destroy: ~{}, state: ~{}, stateInt: ~{},"
                                      " data: ~{}, setBuffer: ~{}})")
                            process-name init-name reset-name destroy-name
                            state-arena state-int-arena data-name set-buffer-name))))))

(defn- function-form
  [js-ir]
  (list 'defn (with-meta 'invoke {:export true})
        (mapv parameter-symbol (:params js-ir))
        (normalize-booleans (:params js-ir)
                            (cons 'do (statement-forms [(:body js-ir)])))))

(defn- helper-definition
  [name template]
  (list 'defn- name (vector 'x) (list 'js* template 'x)))

(defn- binary-helper-definition
  [name template]
  (list 'defn- name (vector 'x 'y) (list 'js* template 'x 'y)))

(def ^:private helper-definitions
  [[fround-helper (helper-definition fround-helper "Math.fround(~{})")]
   [i32-helper (helper-definition i32-helper "(~{} | 0)")]
   [imul-helper (binary-helper-definition imul-helper "Math.imul(~{}, ~{})")]
   [sat-helper (helper-definition
                sat-helper
                (str "((v) => v !== v ? 0"
                     " : (v <= -2147483648 ? -2147483648"
                     " : (v >= 2147483647 ? 2147483647"
                     " : (Math.trunc(v) | 0))))(~{})"))]])

(defn- referenced?
  [form symbol]
  (boolean (some #(= symbol %) (tree-seq coll? seq form))))

(defn- strip-location
  "Drop reader metadata, so the only metadata that reaches Squint is the
  metadata this emitter means: `^:mutable`, `^:export`, and `^boolean`."
  [form]
  (walk/postwalk (fn [value]
                   (if #?(:clj (instance? clojure.lang.IObj value)
                          :cljs (implements? IWithMeta value))
                     (vary-meta value dissoc :line :column :file)
                     value))
                 form))

(defn emit-forms
  "The forms a kernel's module is printed from: the helpers it uses, then the
  entry point, with reader metadata dropped so the only metadata left is the kind
  this emitter means (`^:mutable`, `^:export`, `^boolean`).

  Public because this is the JS target's portable half — the part both worlds
  have to agree on, and the part the harness compares across them (P13b). Every
  host-dependent decision has already been made by the time a form is here: a
  float literal is a `js*` snippet carrying its spelling, so the form is data
  the two worlds can compare rather than text each of them prints its own way."
  [js-ir]
  (binding [*precision* (:precision js-ir)
            *float->int* (get-in js-ir [:options :float->int] :saturating)]
    (let [definition (case (:op js-ir)
                       :function (function-form js-ir)
                       :process (process-form js-ir))]
      (mapv strip-location
            (concat (map second
                         (filter (fn [[helper _]]
                                   (referenced? definition helper))
                                 helper-definitions))
                    [definition])))))

(defn emit-source
  "The ClojureScript a kernel is compiled from, as text."
  [js-ir]
  (binding [*print-meta* true]
    (str (str/join "\n\n" (map pr-str (emit-forms js-ir))) "\n")))

(defn emit-module
  "The ES module a kernel is loaded from: the forms above, compiled by Squint.

  Portable since P13c: the browser compiles the module itself, from the same
  forms and with the same Squint, and the two worlds' module texts are compared
  as the JS half of the compiler equivalence check. `:elide-imports` keeps the
  artifact a standalone module: every form above lowers to plain JavaScript, so
  it never reaches for the Squint stdlib."
  [js-ir]
  (squint/compile-string (emit-source js-ir) {:elide-imports true}))

;; ---------------------------------------------------------------------------
;; Artifact construction
;; ---------------------------------------------------------------------------

(defn- abi-instance
  "The JavaScript instance lifecycle in the target-neutral vocabulary."
  [abi]
  (assoc (:instance abi)
         :factory :createKernel
         :handle {:kind :kernel-handle :shared? false}
         :operations {:create :createKernel
                      :reset :reset
                      :destroy :destroy}))

(defn compile-artifact
  "The JavaScript artifact for prepared IR: the JS IR, the ES module Squint makes
  of it, and the ABI carrying the JavaScript instance lifecycle. The shared keys
  come from the pipeline's `artifact-base` (P13c, D77)."
  [{:keys [entry ir options] :as base}]
  (let [js-ir (lower (assoc ir :options options))]
    (-> base
        (assoc :js-ir js-ir
               :abi (assoc (:abi base) :instance (abi-instance (:abi base)))
               :module {:format :es-module
                        :exports (if (= :process entry) [:createKernel] [:invoke])}
               :source (emit-module js-ir)))))
