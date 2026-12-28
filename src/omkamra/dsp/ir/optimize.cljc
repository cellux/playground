(ns omkamra.dsp.ir.optimize
  "Conservative IR optimization for `:optimize true` (P15).

  Every pass here is chosen so the optimized program is **bitwise equal** to the
  unoptimized one — same output bits, on every target, at either precision. That
  is a stronger contract than \"close enough for audio\", and it is what makes the
  option safe to turn on: an author asks for smaller/faster code, never for
  different numbers.

  Bitwise equality constrains each pass:

  - **No floating-point reassociation, ever.** Folding is only ever the
    two-operand node the IR already has; left folds stay left folds (`(+ (+ a b)
    c)` is never rewritten to `(+ a (+ b c))`), because the two round differently.
  - **Operands are narrowed before an operation.** A float constant is narrowed
    to the kernel precision (round to f32, identity for f64) exactly as the
    runtime narrows it, then the operation is computed and the result narrowed.
    Folding `(+ a b)` without narrowing `a` and `b` first would round twice in a
    different order than the runtime.
  - **Only operations that are exact-then-round are folded.** Integer and boolean
    operations, and float `+`, `-`, `*` (the exact sum/product of two f32 values
    fits a double, so one narrowing is the native result). Float `/` is *not*
    folded: it double-rounds. Transcendentals (`sin`, `pow`, …) are not folded:
    Wasm's are not even reproducible in a host double. `:convert` (`float->int`)
    is not folded: which instruction it emits depends on the `:float->int` option,
    so a folded constant would silently pick one policy.
  - **Nothing that owns a call partition is dropped.** All four fused voice
    kernels assert `(= slots (count (:call-partitions abi)))`, so an optimization
    must never remove a call. A branch whose discarded side contains a call is
    left alone, and a `:declare` whose initializer can call is never removed.

  The passes are constant folding, unreachable-branch elimination (a constant
  `:if` condition), dead-local elimination, local copy propagation, bounded-loop
  simplification, stateless common-subexpression elimination, and identical
  declaration dedup. Size-limited inlining lives in `omkamra.dsp.ir` itself, next
  to `inline-calls`, because it is the one pass that has to rebase a callee's
  state into its call site's partition.

  The IR nests expressions rather than binding every subexpression, so a
  repeated subexpression is a *nested* node, not a second declaration. Stateless
  CSE therefore works inside one statement: it binds each outermost repeated
  subexpression once, before the statement, and reads it where it recurred. That
  is the whole reason the pass may look at memory loads at all — within a single
  statement, with no call in it, nothing can write between two reads. Identical
  declaration dedup is the stricter, cross-statement half: an initializer built
  only from calls-free, load-free nodes holds the same value at every later
  statement of the block, so a second, identical declaration reads the first.

  **What this namespace is for is size, not throughput.** A downstream optimizing
  tier re-derives every rewrite here — HotSpot's C2 eliminates the same redundant
  load, folds the same constants, drops the same dead code — so a pass is kept
  only when it is size-neutral or better, or when it serves precision, the host
  boundary, allocation, or the IR's own safety metadata. Measure before believing
  a speed claim: `harness.bench/optimize-row` takes a `:target`, and a JVM ratio
  near 1.0 is the expected result. Loop-invariant code motion, strength
  reduction, vectorization, and profile-guided optimization are out of scope by
  decision, not omission — see `DECISIONS.md` `D114`/`D115` before adding one.")

;; ---------------------------------------------------------------------------
;; Primitive narrowing, matching each target's own runtime narrowing
;; ---------------------------------------------------------------------------

(defn- int32
  "Narrow to a signed two's-complement 32-bit integer."
  [value]
  #?(:clj (unchecked-int value) :cljs (bit-or value 0)))

(defn- narrow-float
  "Narrow a float to the kernel precision: round to f32, identity for f64."
  [value precision]
  (if (= :f32 precision)
    #?(:clj (unchecked-float value) :cljs (js/Math.fround value))
    (double value)))

;; ---------------------------------------------------------------------------
;; Node predicates
;; ---------------------------------------------------------------------------

(def ^:private expression-ops
  "The `:op` values that name a *value* node, as opposed to a statement.

  The distinction matters to the walks: a statement's `:op` must never be treated
  as foldable, however deeply it nests."
  #{:const :local :state-load :array-load :frame :frames :sample-rate
    :frame-offset :lane-frame-offset :lane-base :buffer-load :call :record
    :project :binary :convert :compare :logical :bitwise :builtin})

(defn- expression? [value]
  (and (map? value) (contains? expression-ops (:op value))))

(defn node-count
  "The number of IR nodes -- maps with an `:op` -- under `value`.

  The measure inlining is bounded by: a callee's body under the threshold is
  cheaper to copy than to call. Stateless CSE bounds hoisting by it too."
  [value]
  (cond
    (map? value) (+ (if (contains? value :op) 1 0)
                    (reduce + 0 (map node-count (vals value))))
    (vector? value) (reduce + 0 (map node-count value))
    :else 0))

(defn- const? [value]
  (and (map? value) (= :const (:op value))))

(defn- boolean-const? [value]
  (and (const? value) (= :boolean (:type value))))

(defn- impure?
  "True when evaluating `value` can do something a fold may not drop.

  A `:call` is the one expression that can write state or a buffer; everything
  else (an arithmetic node, a load, a frame index) is a pure read."
  [value]
  (cond
    (map? value) (or (= :call (:op value)) (some impure? (vals value)))
    (vector? value) (boolean (some impure? value))
    :else false))

(defn- pure? [value]
  (not (impure? value)))

(defn- contains-call?
  "True when a statement tree contains a call, at any depth.

  A dropped call would leave its call partition allocated but unused, breaking
  the fused kernels' slot/partition invariant, so anything that would remove a
  call is refused."
  [value]
  (cond
    (map? value) (or (= :call (:op value)) (some contains-call? (vals value)))
    (vector? value) (boolean (some contains-call? value))
    :else false))

;; ---------------------------------------------------------------------------
;; Constant folding
;; ---------------------------------------------------------------------------

(defn- fold-binary
  "Fold a two-operand `+ - * /` node whose operands are constants."
  [node precision]
  (let [{:keys [operator type]} node
        left (:value (:left node))
        right (:value (:right node))]
    (case type
      :int
      (let [left (int32 left)
            right (int32 right)]
        (case operator
          :+ {:op :const :type :int :value (int32 (+ left right))}
          :- {:op :const :type :int :value (int32 (- left right))}
          :* {:op :const :type :int :value (int32 (* left right))}
          ;; Total and wrapping (D12): division by zero is zero, and INT_MIN / -1
          ;; wraps rather than overflowing.
          :/ (if (zero? right)
               {:op :const :type :int :value 0}
               {:op :const :type :int :value (int32 (quot left right))})
          nil))

      :float
      (let [left (narrow-float left precision)
            right (narrow-float right precision)]
        (case operator
          ;; Exact in a double, then narrowed once: the native f32 result.
          :+ {:op :const :type :float :value (narrow-float (+ left right) precision)}
          :- {:op :const :type :float :value (narrow-float (- left right) precision)}
          :* {:op :const :type :float :value (narrow-float (* left right) precision)}
          ;; `/` would double-round on f32 and is left alone.
          nil))

      nil)))

(defn- fold-compare
  "Fold a comparison of two constants, narrowing floats first as the runtime does."
  [node precision]
  (let [{:keys [operator left right]} node
        float? (= :float (:type left))
        l (:value left)
        r (:value right)
        l (if float? (narrow-float l precision) (int32 l))
        r (if float? (narrow-float r precision) (int32 r))]
    {:op :const
     :type :boolean
     :value (case operator
              := (= l r)
              :not= (not= l r)
              :< (< l r)
              :<= (<= l r)
              :> (> l r)
              :>= (>= l r))}))

(defn- fold-bitwise
  "Fold a bitwise node whose operands are all constants."
  [node]
  (let [{:keys [operator args]} node
        values (mapv (comp int32 :value) args)
        x (first values)
        y (second values)]
    (when (contains? #{:bit-and :bit-or :bit-xor :bit-not :bit-shift-left
                       :bit-shift-right :unsigned-bit-shift-right} operator)
      {:op :const
       :type :int
       :value (int32
               (case operator
                 :bit-and (bit-and x y)
                 :bit-or (bit-or x y)
                 :bit-xor (bit-xor x y)
                 :bit-not (bit-not x)
                 :bit-shift-left (bit-shift-left x (bit-and y 0x1f))
                 :bit-shift-right (bit-shift-right x (bit-and y 0x1f))
                 :unsigned-bit-shift-right (unsigned-bit-shift-right
                                            (bit-and x 0xffffffff)
                                            (bit-and y 0x1f))))})))

(defn- abs-double [x] #?(:clj (Math/abs (double x)) :cljs (js/Math.abs x)))
(defn- floor-double [x] #?(:clj (Math/floor (double x)) :cljs (js/Math.floor x)))
(defn- ceil-double [x] #?(:clj (Math/ceil (double x)) :cljs (js/Math.ceil x)))

(defn- fold-builtin
  "Fold the builtins whose result is exact and host-independent.

  Only `abs`, `floor`, `ceil`, and `trunc`: all four are IEEE-defined for every
  input (NaN and the infinities included) and identical on the JVM and in a
  page. `min`/`max` are left alone because their NaN behaviour rests on the host
  `Math` call, `round` because Java and JavaScript disagree about a half, and the
  rest because they are the transcendentals the plan excludes."
  [node precision]
  (let [{:keys [builtin type args]} node
        x (:value (first args))]
    (case builtin
      :abs (case type
             :int {:op :const :type :int
                   :value (int32 #?(:clj (Math/abs (int x)) :cljs (js/Math.abs x)))}
             :float {:op :const :type :float
                     :value (narrow-float (abs-double (narrow-float x precision))
                                          precision)})
      :floor {:op :const :type :float
              :value (narrow-float (floor-double (narrow-float x precision))
                                   precision)}
      :ceil {:op :const :type :float
             :value (narrow-float (ceil-double (narrow-float x precision))
                                  precision)}
      ;; `trunc` truncates toward zero: the ceiling of a negative, else the floor.
      :trunc (let [narrowed (narrow-float x precision)]
               {:op :const :type :float
                :value (narrow-float (if (neg? narrowed)
                                       (ceil-double narrowed)
                                       (floor-double narrowed))
                                     precision)})
      nil)))

(defn- fold-logical
  "Fold `not`, and the `and`/`or` identities with a constant operand.

  The identity cases only drop the other operand when it is pure: the non-folded
  IR evaluates both arguments, so folding must not skip an effect."
  [node]
  (let [{:keys [operator args]} node]
    (case operator
      :not (if (const? (first args))
             {:op :const :type :boolean :value (not (:value (first args)))}
             node)
      :and (let [[a b] args]
             (cond
               (and (const? a) (true? (:value a)) (pure? b)) b
               (and (const? a) (false? (:value a)) (pure? b)) {:op :const :type :boolean :value false}
               (and (const? b) (true? (:value b)) (pure? a)) a
               (and (const? b) (false? (:value b)) (pure? a)) {:op :const :type :boolean :value false}
               :else node))
      :or (let [[a b] args]
            (cond
              (and (const? a) (false? (:value a)) (pure? b)) b
              (and (const? a) (true? (:value a)) (pure? b)) {:op :const :type :boolean :value true}
              (and (const? b) (false? (:value b)) (pure? a)) a
              (and (const? b) (true? (:value b)) (pure? a)) {:op :const :type :boolean :value true}
              :else node))
      node)))

(defn- fold-expression
  [node precision]
  (case (:op node)
    :binary (if (and (const? (:left node)) (const? (:right node)))
              (or (fold-binary node precision) node)
              node)
    :compare (if (and (const? (:left node)) (const? (:right node)))
               (fold-compare node precision)
               node)
    :logical (fold-logical node)
    :bitwise (if (every? const? (:args node))
               (or (fold-bitwise node) node)
               node)
    :builtin (if (every? const? (:args node))
               (or (fold-builtin node precision) node)
               node)
    node))

(defn- fold-value
  "Fold every expression under `value`, bottom up."
  [value precision]
  (cond
    (map? value) (let [folded (reduce-kv (fn [node k v]
                                           (assoc node k (fold-value v precision)))
                                         value value)]
                   (if (expression? folded)
                     (fold-expression folded precision)
                     folded))
    (vector? value) (mapv #(fold-value % precision) value)
    (set? value) (into #{} (map #(fold-value % precision)) value)
    :else value))

;; ---------------------------------------------------------------------------
;; Unreachable-branch elimination
;; ---------------------------------------------------------------------------

(declare eliminate-block)

(defn- eliminate-statement
  "Eliminate an unreachable branch in one statement, recursively.

  Returns a sequence of statements: taking a branch splices that branch's own
  statements in place of the `:if`. A branch whose discarded side contains a call
  is kept whole, so no call partition loses its call."
  [statement precision]
  (case (:op statement)
    :if (let [condition (:condition statement)
              taken (if (and (boolean-const? condition) (:value condition))
                      (:then statement)
                      (:else statement))
              discarded (if (and (boolean-const? condition) (:value condition))
                          (:else statement)
                          (:then statement))]
          (if (and (boolean-const? condition) (not (contains-call? discarded)))
            (:statements (eliminate-block taken precision))
            [(-> statement
                 (update :then eliminate-block precision)
                 (update :else eliminate-block precision))]))
    ;; A `while` with a constant-false condition runs its body zero times, so it
    ;; is unreachable code — unless the body holds a call, whose partition has to
    ;; keep its call site.
    :while (if (and (boolean-const? (:condition statement))
                    (false? (:value (:condition statement)))
                    (not (contains-call? statement)))
             []
             [(update statement :body eliminate-block precision)])
    [statement]))

(defn- eliminate-block
  "Eliminate unreachable branches in a block, splices included."
  [block precision]
  (update block :statements
          (fn [statements]
            (vec (mapcat #(eliminate-statement % precision) statements)))))

;; ---------------------------------------------------------------------------
;; Dead-local elimination
;; ---------------------------------------------------------------------------

(defn- local-uses
  "Every local name a block mentions, whether read or assigned.

  A name assigned but never read is *not* dead: the assignment would name a local
  with no declaration, so the declaration has to stay."
  [value]
  (let [uses (volatile! #{})]
    (letfn [(walk [value]
              (cond
                (map? value)
                (do (case (:op value)
                      :local (vswap! uses conj (:name value))
                      :assign (vswap! uses conj (:name value))
                      nil)
                    (run! walk (vals value)))
                (vector? value) (run! walk value)
                :else nil))]
      (walk value))
    @uses))

(defn- dead-declare?
  [statement uses]
  (and (= :declare (:op statement))
       (not (contains? uses (:name statement)))
       (pure? (:init statement))))

(defn- remove-dead-declares
  [block uses]
  (update block :statements
          (fn [statements]
            (->> statements
                 (map (fn [statement]
                        (case (:op statement)
                          :if (-> statement
                                  (update :then remove-dead-declares uses)
                                  (update :else remove-dead-declares uses))
                          :while (update statement :body remove-dead-declares uses)
                          statement)))
                 (remove #(dead-declare? % uses))
                 vec))))

(defn- eliminate-dead-locals
  [block]
  (let [uses (local-uses block)]
    (remove-dead-declares block uses)))

;; ---------------------------------------------------------------------------
;; Local copy propagation
;; ---------------------------------------------------------------------------

(defn- assigned-names
  "Every local name a `set!`/`assign` writes.

  A name that is written somewhere cannot be copied out of: its copies would go
  stale at the write, so propagation refuses any name in this set — as the source
  *or* as the target of a copy."
  [value]
  (let [names (volatile! #{})]
    (letfn [(walk [value]
              (cond
                (map? value)
                (do (when (= :assign (:op value))
                      (vswap! names conj (:name value)))
                    (run! walk (vals value)))
                (vector? value) (run! walk value)
                :else nil))]
      (walk value))
    @names))

(defn- copy-source
  "The declaration a local is a pure copy of, or nil.

  Only a local or a constant is a copy source. That is deliberate: a derived
  builtin binds each argument to a fresh local so an argument is evaluated once
  (D13), and duplicating an arbitrary expression would break that — a `:local` or
  a `:const` is safe to repeat."
  [assigned statement]
  (let [init (:init statement)]
    (when (and (= :declare (:op statement))
               (not (contains? assigned (:name statement)))
               (or (and (= :local (:op init))
                        (not (contains? assigned (:name init))))
                   (= :const (:op init))))
      [(:name statement) init])))

(defn- copy-map
  "The `{local replacement}` map for a block, chains resolved.

  A copy of a copy resolves to what the chain ends at, so `x <- y <- z` gives
  `x -> z` in one step."
  [assigned declarations]
  (let [direct (into {} (keep #(copy-source assigned %)) declarations)]
    (into {}
          (map (fn [name]
                 (loop [value (get direct name), seen #{name}]
                   (if (and (= :local (:op value))
                            (contains? direct (:name value))
                            (not (contains? seen (:name value))))
                     (recur (get direct (:name value)) (conj seen (:name value)))
                     [name value]))))
          (keys direct))))

(defn- substitute-copies
  "Replace every read of a copied local with its source, in one pass."
  [value replacements]
  (cond
    (map? value)
    (if (and (= :local (:op value)) (contains? replacements (:name value)))
      (replacements (:name value))
      (reduce-kv (fn [node k child]
                   (assoc node k (substitute-copies child replacements)))
                 value value))
    (vector? value) (mapv #(substitute-copies % replacements) value)
    :else value))

(defn- remove-copied-declarations
  [block copies]
  (update block :statements
          (fn [statements]
            (->> statements
                 (remove #(and (= :declare (:op %))
                               (contains? copies (:name %))))
                 vec))))

(defn- copy-propagate
  "Replace a local that is a pure copy of another with its source (P15).

  Only declarations of a `:local` or `:const` are propagated, only when neither
  the copy nor its source is ever assigned, and the declarations are then
  removed — dead-local elimination would otherwise find them unread anyway, but
  removing them here keeps the two passes from depending on each other's order."
  [block]
  (let [assigned (assigned-names block)
        declarations (filter #(= :declare (:op %)) (tree-seq coll? seq block))
        copies (copy-map assigned declarations)]
    (if (empty? copies)
      block
      (-> block
          (substitute-copies copies)
          (remove-copied-declarations copies)))))

;; ---------------------------------------------------------------------------
;; Stateless common-subexpression elimination
;; ---------------------------------------------------------------------------

(def ^:private block-keys
  "The keys of a statement that hold a nested *block* rather than a value.

  A walk looking for expressions must not cross one: a duplicate inside a loop
  body belongs to that body, and a declaration hoisted out of the loop would be
  evaluated once instead of once per iteration."
  #{:then :else :body :statements})

(def hoist-node-threshold
  "The IR-node count a repeated expression must exceed before hoisting it pays.

  Hoisting trades `k` occurrences of an `n`-node expression for one declaration
  plus `k` local reads, so it only stays size-neutral while `n` is larger than
  the declaration it introduces. Named so the choice is one number to argue
  with."
  3)

(defn- statement-expressions
  "Every expression node inside a statement, nested blocks excluded, parents
  before children."
  [statement]
  (let [found (volatile! [])]
    (letfn [(walk [value]
              (cond
                (map? value)
                (do (when (expression? value) (vswap! found conj value))
                    (doseq [[k v] value]
                      (when-not (contains? block-keys k) (walk v))))
                (vector? value) (run! walk value)
                (set? value) (run! walk value)
                :else nil))]
      (walk statement))
    @found))

(defn- subexpressions
  "Every expression node inside `value`, the node itself included."
  [value]
  (cond
    (map? value) (if (expression? value)
                   (into [value] (mapcat subexpressions (vals value)))
                   (mapcat subexpressions (vals value)))
    (vector? value) (mapcat subexpressions value)
    (set? value) (mapcat subexpressions value)
    :else nil))

(defn- repeated-subexpressions
  "The outermost subexpressions a statement repeats, largest first.

  Pre-order plus occurrence counting gives maximal candidates for free: the
  first time a repeated node is met it is the outermost of its kind, and every
  node under it is then already covered by the value that will be hoisted."
  [expressions]
  (let [counts (frequencies expressions)]
    (loop [remaining expressions
           covered #{}
           chosen []]
      (if-let [candidate (first remaining)]
        (cond
          (or (contains? covered candidate)
              (<= (get counts candidate) 1)
              (contains? #{:local :const} (:op candidate))
              (<= (node-count candidate) hoist-node-threshold))
          (recur (rest remaining) covered chosen)
          :else
          (recur (rest remaining)
                 (into covered (subexpressions candidate))
                 (conj chosen candidate)))
        chosen))))

(defn- replace-subexpressions
  "Replace every chosen candidate with a read of the local hoisted for it.

  `top?` keeps a statement's own nested blocks out of the rewrite: a candidate
  found in a statement's condition is not the one inside its branches, which
  evaluate later, possibly after a call wrote the memory the candidate read."
  ([value replacements] (replace-subexpressions value replacements true))
  ([value replacements top?]
   (cond
     (map? value) (if-let [local (get replacements value)]
                    local
                    (reduce-kv (fn [node k v]
                                 (assoc node k
                                        (if (and top? (contains? block-keys k))
                                          v
                                          (replace-subexpressions v replacements false))))
                               value value))
     (vector? value) (mapv #(replace-subexpressions % replacements false) value)
     (set? value) (into #{} (map #(replace-subexpressions % replacements false)) value)
     :else value)))

(defn- block-names
  "Every local name a block mentions: declared, read, or assigned."
  [value]
  (let [names (volatile! #{})]
    (letfn [(walk [value]
              (cond
                (map? value)
                (do (when (contains? #{:local :declare :assign} (:op value))
                      (vswap! names conj (:name value)))
                    (run! walk (vals value)))
                (vector? value) (run! walk value)
                (set? value) (run! walk value)
                :else nil))]
      (walk value))
    @names))

(defn- hoisting
  "A fresh-name generator for the locals hoisted out of one body."
  [body]
  (let [used (volatile! (block-names body))
        counter (volatile! 0)]
    (fn []
      (loop []
        (let [name (symbol (str "hoisted__" (vswap! counter inc)))]
          (if (contains? @used name)
            (recur)
            (do (vswap! used conj name) name)))))))

(declare hoist-block)

(defn- hoist-statement
  "Hoist the repeated subexpressions of one statement, before it.

  A `:while` is entered but never hoisted through: its condition is evaluated
  once per iteration, so a declaration moved before the loop would freeze a value
  the loop changes. A statement that calls anything is left alone, because a call
  between two reads of a buffer or of the state is exactly what makes the second
  read a different value."
  [statement fresh]
  (let [statement (case (:op statement)
                    :if (-> statement
                            (update :then hoist-block fresh)
                            (update :else hoist-block fresh))
                    :while (update statement :body hoist-block fresh)
                    :block (update statement :statements
                                   (fn [statements]
                                     (vec (mapcat #(hoist-statement % fresh) statements))))
                    statement)
        expressions (when (not= :while (:op statement))
                      (statement-expressions statement))
        candidates (when (and (seq expressions)
                              (not-any? #(= :call (:op %)) expressions))
                     (repeated-subexpressions expressions))]
    (if (empty? candidates)
      [statement]
      (let [replacement (into {}
                              (map (fn [candidate]
                                     [candidate {:op :local
                                                 :name (fresh)
                                                 :type (:type candidate)}]))
                              candidates)]
        (into (mapv (fn [candidate]
                      {:op :declare
                       :name (:name (get replacement candidate))
                       :type (:type candidate)
                       :init candidate})
                    candidates)
              [(replace-subexpressions statement replacement)])))))

(defn- hoist-block
  [block fresh]
  (update block :statements
          (fn [statements]
            (vec (mapcat #(hoist-statement % fresh) statements)))))

(defn- hoist-expressions
  [block]
  (hoist-block block (hoisting block)))

;; ---------------------------------------------------------------------------
;; Identical declaration dedup
;; ---------------------------------------------------------------------------

(def ^:private invariant-ops
  "The expression ops whose value cannot change while a block runs: no call, and
  no read of anything a statement can write. An initializer built only from
  these holds the same value at every later statement of the block."
  (disj expression-ops :call :state-load :array-load :buffer-load))

(defn- invariant?
  "True when `value` is built only from calls-free, load-free nodes, none of
  which reads a local the block assigns."
  [value assigned]
  (let [ok (volatile! true)]
    (letfn [(walk [v]
              (cond
                (map? v)
                (do (when (and (contains? v :op)
                               (not (contains? invariant-ops (:op v))))
                      (vreset! ok false))
                    (when (and (= :local (:op v)) (contains? assigned (:name v)))
                      (vreset! ok false))
                    (run! walk (vals v)))
                (vector? v) (run! walk v)
                (set? v) (run! walk v)
                :else nil))]
      (walk value))
    @ok))

(defn- dedup-candidate?
  "True when a declaration's initializer is worth replacing with a local read.

  The replacement is only a size win while the initializer is larger than the
  name standing in for it, so a constant or a bare local is left alone: `x = 0`
  must not become `x = y`."
  [init]
  (and (not (contains? #{:local :const} (:op init)))
       (> (node-count init) hoist-node-threshold)))

(declare dedup-block)

(defn- dedup-statements
  "Dedup identical declarations across one statement list, in order.

  Returns `[statements available]`. Only a plain `:declare` joins `available`:
  a declaration inside a branch is not always executed, so it dominates
  nothing."
  [statements available assigned]
  (reduce (fn [[out available] statement]
            (case (:op statement)
              :declare
              (let [init (:init statement)
                    candidate? (and (dedup-candidate? init)
                                    (invariant? init assigned))]
                (if (and candidate? (contains? available init))
                  [(conj out (assoc statement :init {:op :local
                                                     :name (get available init)
                                                     :type (:type init)}))
                   available]
                  [(conj out statement)
                   (if candidate?
                     (assoc available init (:name statement))
                     available)]))
              :if [(conj out (-> statement
                                 (update :then dedup-block available assigned)
                                 (update :else dedup-block available assigned)))
                   available]
              :while [(conj out (update statement :body dedup-block available assigned))
                      available]
              :block [(conj out (update statement :statements
                                        (fn [nested]
                                          (first (dedup-statements nested available assigned)))))
                      available]
              [(conj out statement) available]))
          [[] available]
          statements))

(defn- dedup-block
  ([block] (dedup-block block {} #{}))
  ([block available assigned]
   (let [assigned (into assigned (assigned-names block))]
     (update block :statements
             (fn [statements]
               (first (dedup-statements statements available assigned)))))))

(defn- dedup-declarations
  "Deduplicate a block's *declarations*: a second `:declare` whose initializer is
  identical to an earlier one's (and large enough to be worth a name) reads the
  earlier local instead of recomputing it.

  The boundary is deliberate: only a plain `:declare` is a candidate, and only
  when its initializer is invariant across the block. An *inlined callee body* is
  not a declaration — two calls that inlined to the same statement sequence are
  not merged, because that would be common-subexpression elimination over
  arbitrary statements, which a conservative optimizer may not do without a
  purity proof. So this removes repeated *declarations*, not repeated
  *computation*."
  [block]
  (dedup-block block))

;; ---------------------------------------------------------------------------
;; Entry point
;; ---------------------------------------------------------------------------

(def inline-node-threshold
  "The IR-node count at or below which a callee is copied into its call sites
  under `:optimize true` (P15).

  Small enough that the copy is not larger than the call it replaces, and named
  so the choice is one number to argue with rather than a scattered literal."
  24)

(defn optimize-block
  "Optimize a block (a process frame body or a module body), bit-exactly.

  `precision` is the kernel's `:f32`/`:f64`, needed because folding narrows
  operands to it before combining them. The caller runs this on a body *before*
  the body's effects, memory requirements, and diagnostics are derived from it,
  so those always describe the code that will actually be emitted.

  A pass may introduce declarations, which is why the caller must not have
  frozen the body's local list yet: `omkamra.dsp.ir` rebuilds it from the
  optimized body (`declared-locals`) when it prepares the IR for a target that
  emits calls, and the interpreter does not read it at all."
  [block precision]
  (-> block
      (fold-value precision)
      (eliminate-block precision)
      (copy-propagate)
      (eliminate-dead-locals)
      (hoist-expressions)
      (dedup-declarations)
      (eliminate-dead-locals)))
