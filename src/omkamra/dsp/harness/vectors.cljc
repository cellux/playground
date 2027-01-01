(ns omkamra.dsp.harness.vectors
  "Systematic operator vectors, shared by both worlds (P16).

  `catalog.cljc` holds the cases a *user* would recognize: a filter, a delay, an
  instrument. Between them they reach 45 of the language's 47 operators, once
  each, with hand-picked operands. That is the right shape for a feature and the
  wrong shape for a *language*: an operator's edge cases are not about which
  operator it is, and a case that tests `min` at `(1.0, 2.0)` says nothing about
  `(NaN, -0.0)`.

  This namespace is the other half: one case per operator, in the same shape the
  catalog uses — a definition, precisions, inputs — swept through a pool of the
  values a float is worth arguing about (both zeros, both infinities, a NaN, a
  subnormal at each end of the precision, the smallest normal, the largest
  finite). No expected values are written down: the interpreter is still the only
  oracle (`D2`/`D7`), and the vectors exist to hand it worse inputs.

  **Why a process and not a function.** The vectors have to run on all four
  targets, and a Wasm module serves `:process` entries only — the capability
  refusal says so. So each vector case is a process whose operands arrive as
  values: `sample` is the input trace, and a binary operator's right operand is a
  lane. Both travel *in the plan*, so the page receives the operands the JVM
  chose rather than re-deriving them, and a vector is the same vector on every
  target by construction.

  **The sweep.** Frame `f` pairs `pool[f mod n]` with `pool[(quot f n) mod n]`, so
  `n²` frames cover every ordered pair exactly once and `n` frames cover every
  value. With `n` at 15 that is 225 frames, inside one `:lane-stride` slice
  (1024), so a binary operator's whole cross product is *one* process invocation
  and a unary operator's whole pool is another. The shorter blocks beside them
  are the partial and zero-length blocks the plan asks for, which is also where a
  lane of one frame has to survive.

  **Integers travel as floats.** A lane is a float region, so an integer operand
  reaches the body through `float->int`. Every value in the integer pool is
  therefore exact at both precisions, or the two precisions would be testing
  different integers — see `int-pool`.

  **These cases are not in `catalog/all-cases`.** The catalog's case count is
  quoted in the project's documentation as what the four-target parity table
  proves; a systematic sweep is a different claim and gets its own reading.
  `cases` is the table, `case-by-id` the lookup, and the two registries are told
  apart by id (`:vector-*`) rather than by a flag."
  ;; The tag `#dsp/float` reads to the box a float literal's type survives in
  ;; (D78) — and this file needs it as much as `catalog.cljc` does: the refusal
  ;; table's definitions travel to the page, where `1.0` and `1` are the same
  ;; number, and a body that is a float on one side and an int on the other is a
  ;; definition that means two things.
  (:require [clojure.string :as str]
            [omkamra.dsp.readers]
            [omkamra.dsp.harness.catalog :as catalog]
            [omkamra.dsp.harness.compare :as compare]))

;; ---------------------------------------------------------------------------
;; The pools
;; ---------------------------------------------------------------------------

(def pool-size
  "How many values each operand pool holds.

  The pair sweep reads this as the radix of the cross product, so it is both the
  number of frames a unary sweep needs and the square (`225`) a binary one does."
  15)

(defn- pow2
  [exponent]
  (Math/pow 2.0 (double exponent)))

(defn smallest-subnormal
  "The smallest positive subnormal at `precision`: the smallest normal scaled
  down by the fraction's worth of bits (`2^-23` at f32, `2^-52` at f64)."
  [precision]
  (* (double (get compare/min-normal precision))
     (pow2 (if (= :f64 precision) -52 -23))))

(defn largest-subnormal
  "The largest positive subnormal: the smallest normal less one ulp of it, which
  is the smallest subnormal's own distance.

  Written as a difference rather than as `min-normal * (1 - 2^-52)`: at f64 that
  product rounds the fraction back to `1.0`, because `1 - 2^-53` is the midpoint
  between one and the previous double and rounds to even — the value came out as
  the smallest *normal*, which is the one thing this must not be."
  [precision]
  (- (double (get compare/min-normal precision))
     (double (smallest-subnormal precision))))

(defn largest-finite
  "The largest finite value at `precision`: `(2 - 2^-23) * 2^127` at f32, and the
  same shape at f64. The neighbour of infinity, which is what makes overflow
  legible: `(* x x)` here is not a big number, it is an infinity."
  [precision]
  (* (- 2.0 (pow2 (if (= :f64 precision) -52 -23)))
     (pow2 (if (= :f64 precision) 1023 127))))

(defn float-pool
  "The values a float operand is swept through, at `precision`.

  Fifteen values: `±0.5`, `±1`, `±2`, both zeros, both infinities, a NaN, and the
  four ends of the precision's range (smallest subnormal, largest subnormal,
  smallest normal, largest finite). Each is a place where an emulation, a
  rounding rule or a host float can differ from the interpreter, and
  `compare.cljc` says which *kind* of difference it was when one does."
  [precision]
  (mapv #(catalog/real precision %)
        [0.0 -0.0
         0.5 -0.5
         1.0 -1.0
         2.0 -2.0
         ##NaN
         ##Inf ##-Inf
         (smallest-subnormal precision)
         (largest-subnormal precision)
         (double (get compare/min-normal precision))
         (largest-finite precision)]))

(def pool-index
  "Where `float-pool` keeps each value a derived pool may want to replace.

  Named rather than counted at each call site, and `tests/vectors.clj` checks that
  every name still holds the value it says: the derived pools below are the one
  place in this namespace where a position would otherwise stand for a meaning."
  {:infinity 9
   :negative-infinity 10
   :smallest-subnormal 11
   :largest-subnormal 12
   :largest-finite 14})

(defn emulated-pool
  "`float-pool` bounded to the domain an emulation is answerable in.

  A transcendental the Wasm backend *emulates* rather than executes does not have
  the host's float range. `D101` bounds the sin/cos quadrant reduction at `1.0e19`
  and answers a finite argument past it the way it answers a non-finite one,
  `NaN`, rather than trap on the audio thread; the infinities take the same road
  through every reducer's range reduction, and two answers are still wrong rather
  than undefined: `atan2(+/-inf, +/-inf)` and `pow(-inf, 0.5)` (`D129`). `log` of
  a subnormal was the third and is fixed (`D130`), which is why the subnormals are
  back in this pool.

  So this is the pool with `1.0e3`, `1.0e6` and `-1.0e6` in place of the largest
  finite value and the two infinities: the same fifteen shapes of *finite* value,
  all of them inside the contract. A NaN and an infinity still reach every
  emulated operator through the catalog, whose input pattern has swept them
  through every case since long before these vectors existed; what the vectors add
  is density, and density is only worth having where the answers mean something."
  [precision]
  (let [real #(catalog/real precision %)]
    (-> (float-pool precision)
        (assoc (:largest-finite pool-index) (real 1.0e3))
        (assoc (:infinity pool-index) (real 1.0e6))
        (assoc (:negative-infinity pool-index) (real -1.0e6)))))

(def int-pool
  "The integer operands, as the floats that carry them.

  A lane is a float region, so an integer operand reaches the body through
  `float->int`; every value here is therefore exact at f32 as well as at f64, or
  the two precisions would be testing different integers. The extremes are
  `±2^24` (the last integer f32 represents exactly), `±2^31` — `-2147483648` is a
  power of two and exact, and `2147483648` is the float just above the integer
  range, which the *saturating* conversion turns back into the maximum int — and
  small values whose bit patterns are worth looking at."
  [0.0 1.0 -1.0 2.0 -2.0 3.0 -3.0
   255.0 -255.0 65536.0 -65536.0
   16777216.0 -16777216.0 2147483648.0 -2147483648.0])

(def divisor-pool
  "The right operands for the operators that divide.

  Neither zero nor minus one: a divide by zero traps in Wasm and throws on the
  JVM, and `MIN / -1` overflows (`i32.div_s` traps on it), so the pairs that
  would turn a vector into a fault are simply not in the pool. Everything else
  is, including the values that make the quotient wrap."
  [1.0 2.0 3.0 7.0 255.0 1000.0
   -2.0 -3.0 -7.0 -255.0 -1000.0
   65536.0 -65536.0 16777216.0 -16777216.0])

(def float-to-int-inputs
  "The inputs the saturating `float->int` contract is stated over (§2).

  The same list answers the same way at both precisions, which is why it is a
  constant rather than a pool: f32 rounds `-2147483649.0` up to `-2147483648.0`
  and `2147483647.9` down to `2147483648.0`, and both of those saturate to the
  answer the unrounded value gets at f64."
  [##NaN ##Inf ##-Inf
   -1.0e30 1.0e30
   2147483647.0 2147483648.0 -2147483648.0 -2147483649.0
   2147483647.9 -2147483648.9
   0.9 -0.9 -0.0])

(def float-to-int-answers
  "The int32 each `float-to-int-inputs` entry must produce, in order.

  The one hand-written table in this namespace, and deliberately so: this is the
  documented *contract* of a conversion that saturates rather than a target's
  answer to compare with the interpreter's (`D97`)."
  [0 2147483647 -2147483648
   -2147483648 2147483647
   2147483647 2147483647 -2147483648 -2147483648
   2147483647 -2147483648
   0 0 0])

(def float-to-int-native-inputs
  "The inputs `:native` `float->int` is asked about, per precision.

  `:native` is the host's own conversion, so outside the integer range it is
  *defined* to be whatever the host does — Wasm traps where the JVM saturates —
  and there is nothing to assert. Inside the range every host agrees, so the
  interesting boundaries are the ones a float can hold exactly: `±2^31` at the
  edges, `±2^24` (the last exact integer), and the fractions that truncate. The
  list is per precision because `2147483647.0` is not an f32 value: it rounds up
  out of range, which is exactly the case `:native` does not define."
  {:f32 [0.0 -0.0 0.9 -0.9 1.0 -1.0 2.0 -2.0
         16777216.0 -16777216.0 2147483520.0 -2147483520.0
         -2147483648.0]
   :f64 [0.0 -0.0 0.9 -0.9 1.0 -1.0 2.0 -2.0
         16777216.0 -16777216.0 2147483520.0 -2147483520.0
         2147483647.0 -2147483648.0]})

;; ---------------------------------------------------------------------------
;; Sweeps
;; ---------------------------------------------------------------------------

(defn- sweep
  "`frames` values of `pool`, from the start: frame `f` holds `pool[f mod n]`."
  [pool frames]
  (mapv (fn [frame] (nth pool (mod frame (count pool)))) (range frames)))

(defn- sweep-right
  "The second half of the cross product: frame `f` holds `pool[(quot f n) mod n]`,
  which beside `sweep`'s left operand visits every ordered pair in `n²` frames."
  [pool frames]
  (let [n (count pool)]
    (mapv (fn [frame] (nth pool (mod (quot frame n) n))) (range frames))))

(defn- left-sweep
  "The catalog's `:input-samples` hook over a pool of literals."
  [pool-of]
  (fn [precision _block frames] (sweep (pool-of precision) frames)))

(defn- right-sweep
  "The catalog's `:lane-samples` hook over a pool of literals, for one lane."
  [lane pool-of]
  (fn [precision _block frames] {lane (sweep-right (pool-of precision) frames)}))

(defn- exact-pool
  "A pool of literals rounded the way a case's inputs are."
  [values]
  (fn [precision] (mapv #(catalog/real precision %) values)))

(defn- floating
  "The float or int pool, cycled and rounded at the precision being run."
  [pool]
  (fn [precision] (if (fn? pool) (pool precision) (mapv #(catalog/real precision %) pool))))

;; ---------------------------------------------------------------------------
;; Cases
;; ---------------------------------------------------------------------------

(def ^:private unary-blocks
  "Zero frames, one frame, a block that ends in the middle of the pool, and a
  block that is exactly the pool."
  [0 1 7 pool-size])

(def ^:private binary-blocks
  "As above, with the last block the whole cross product: `n²` frames."
  [0 1 7 (* pool-size pool-size)])

(defn- definition-name
  [name]
  (symbol (str "vector_" (str/replace name "-" "_"))))

(defn- vector-case
  "One vector as a conformance case.

  The definition is built from `:params`, `:body` and `:return`; operands come
  through the catalog's own `:input-samples` and `:lane-samples` hooks, so a
  vector needs no runner of its own on either side. `:symbol` is kept on the case
  so the operator table can be read back off the cases, and `:name` so a failing
  case is greppable."
  [{:keys [name symbol params lanes body return input-samples lane-samples blocks
           precisions]}]
  {:id (keyword (str "vector-" name))
   :name name
   :symbol symbol
   :entry :process
   :definition {:dsp/kind :function
                :name (definition-name name)
                :params params
                :process (cond-> {:input (first params)}
                           (seq lanes)
                           (assoc :controls (mapv (fn [lane] {:name lane}) lanes)))
                :options (when (seq lanes)
                           {:control-bindings (into {} (map (fn [lane] [lane {:scope :voice :rate :frame :combine :replace}]))
                                                    lanes)})
                :return-type return
                :body (vec body)}
   :precisions (or precisions [:f32 :f64])
   :controls []
   :input-samples input-samples
   :lane-samples lane-samples
   :blocks blocks})

(defn- float-operand
  [symbol]
  (list symbol 'sample))

(defn- float-pair
  [symbol]
  (list symbol 'sample 'right))

(defn- int-operand
  [symbol]
  (list symbol '(float->int sample)))

(defn- int-pair
  [symbol]
  (list symbol '(float->int sample) '(float->int right)))

(defn- as-float
  "A boolean result as the output port can carry it: `1.0` or `0.0`.

  A process returns floats, so a comparison or a logical operator is wrapped
  rather than replaced — the wrapper is the same on both sides of the
  differential, and a boolean that came out the other way is a 1.0 where a 0.0
  was due."
  [predicate]
  (list 'int->float (list 'if predicate 1 0)))

(defn- unary-vector
  [symbol name body pool]
  (vector-case {:name name
                :symbol symbol
                :params [{:name 'sample :type :float}]
                :return :float
                :body [body]
                :input-samples (left-sweep (or pool float-pool))
                :blocks unary-blocks}))

(defn- binary-vector
  "A binary vector. `left-pool` is the emulated one for a reducer; `right-pool`
  defaults to it, and is separate because the operators that divide give their
  right operand a pool that cannot fault."
  ([symbol name body] (binary-vector symbol name body float-pool float-pool))
  ([symbol name body left-pool right-pool]
   (vector-case {:name name
                 :symbol symbol
                 :params [{:name 'sample :type :float}
                          {:name 'right :type :float}]
                 :return :float
                 :lanes ['right]
                 :body [body]
                 :input-samples (left-sweep (floating left-pool))
                 :lane-samples (right-sweep 'right (floating right-pool))
                 :blocks binary-blocks})))

(defn- int-unary-vector
  [symbol name]
  (vector-case {:name name
                :symbol symbol
                :params [{:name 'sample :type :float}]
                :return :float
                :body [(list 'int->float (int-operand symbol))]
                :input-samples (left-sweep (exact-pool int-pool))
                :blocks unary-blocks}))

(defn- int-binary-vector
  [symbol name right-pool]
  (vector-case {:name name
                :symbol symbol
                :params [{:name 'sample :type :float}
                         {:name 'right :type :float}]
                :return :float
                :lanes ['right]
                :body [(list 'int->float (int-pair symbol))]
                :input-samples (left-sweep (exact-pool int-pool))
                :lane-samples (right-sweep 'right (exact-pool right-pool))
                :blocks binary-blocks}))

(defn- int-comparison-vector
  [symbol name]
  (vector-case {:name name
                :symbol symbol
                :params [{:name 'sample :type :float}
                         {:name 'right :type :float}]
                :return :float
                :lanes ['right]
                :body [(as-float (int-pair symbol))]
                :input-samples (left-sweep (exact-pool int-pool))
                :lane-samples (right-sweep 'right (exact-pool int-pool))
                :blocks binary-blocks}))

;; `[symbol name pool]`; the pool column is the *emulated* ops' alone, because
;; a Wasm module has no instruction for them (see `emulated-pool`).
(def ^:private float-unary-operators
  '[[abs "abs" nil] [floor "floor" nil] [ceil "ceil" nil] [trunc "trunc" nil]
    [sqrt "sqrt" nil] [fract "fract" nil] [sign "sign" nil] [round "round" nil]
    [exp "exp" emulated] [sin "sin" emulated] [cos "cos" emulated]
    [tan "tan" emulated] [asin "asin" emulated] [acos "acos" emulated]
    [atan "atan" emulated] [sinh "sinh" emulated] [cosh "cosh" emulated]
    [tanh "tanh" emulated] [log "log" emulated]])

(def ^:private float-binary-operators
  '[[min "min" nil] [max "max" nil] [copysign "copysign" nil]
    [+ "add" nil] [- "sub" nil] [* "mul" nil] [/ "div" nil]
    [atan2 "atan2" emulated] [pow "pow" emulated]])

(def ^:private float-comparison-operators
  '[[< "lt"] [<= "le"] [> "gt"] [>= "ge"] [= "eq"] [not= "ne"]])

(def ^:private int-unary-operators
  '[[abs "abs-int"] [bit-not "bit-not"]])

(def ^:private int-binary-operators
  '[[min "min-int"] [max "max-int"]
    [rem "rem"] [mod "mod"] [quot "quot"]
    [bit-and "bit-and"] [bit-or "bit-or"] [bit-xor "bit-xor"]
    [bit-shift-left "bit-shift-left"] [bit-shift-right "bit-shift-right"]
    [unsigned-bit-shift-right "unsigned-bit-shift-right"]
    [bit-set "bit-set"] [bit-clear "bit-clear"]
    [+ "add-int"] [- "sub-int"] [* "mul-int"] [/ "div-int"]])

(def ^:private int-comparison-operators
  '[[< "lt-int"] [<= "le-int"] [> "gt-int"] [>= "ge-int"]
    [= "eq-int"] [not= "ne-int"] [bit-test "bit-test"]])

(def ^:private divisor-operators
  "The integer operators whose right operand must not be zero or minus one."
  '[rem mod quot /])

(defn- clamp-vector
  "`clamp`'s third operand cannot be swept by a lane pair — three pools would
  want 3375 frames — so each block carries one `(lo, hi)` pair and sweeps
  `sample` through the pool beside it. The pairs are the ones worth arguing
  about: a normal range, an inverted one, and two the bounds themselves cannot
  be compared in."
  []
  (let [pairs [[-1.0 1.0] [1.0 -1.0] [##NaN ##NaN] [##Inf ##-Inf]]
        for-block (fn [block]
                    (let [[lo hi] (nth pairs (mod block (count pairs)))]
                      [lo hi]))]
    (vector-case {:name "clamp"
                  :symbol 'clamp
                  :params [{:name 'sample :type :float}
                           {:name 'lo :type :float}
                           {:name 'hi :type :float}]
                  :return :float
                  :lanes ['lo 'hi]
                  :body ['(clamp sample lo hi)]
                  :input-samples (left-sweep float-pool)
                  :lane-samples (fn [precision block frames]
                                  (let [[lo hi] (for-block block)
                                        real #(catalog/real precision %)]
                                    {:lo (vec (repeat frames (real lo)))
                                     :hi (vec (repeat frames (real hi)))}))
                  :blocks unary-blocks})))

(defn- int-clamp-vector
  "The `:int` overload of `clamp`: an integer sample against a per-block integer
  `(lo, hi)` pair. The bounds are small enough to be exact at both precisions,
  so the lane value means the same integer on either side of the differential."
  []
  (let [pairs [[-1 1] [1 -1] [0 0] [-100 100]]
        for-block (fn [block] (nth pairs (mod block (count pairs))))]
    (vector-case {:name "clamp-int"
                  :symbol 'clamp
                  :params [{:name 'sample :type :float}
                           {:name 'lo :type :float}
                           {:name 'hi :type :float}]
                  :return :float
                  :lanes ['lo 'hi]
                  :body ['(int->float (clamp (float->int sample)
                                             (float->int lo)
                                             (float->int hi)))]
                  :input-samples (left-sweep (exact-pool int-pool))
                  :lane-samples (fn [precision block frames]
                                  (let [[lo hi] (for-block block)
                                        real #(catalog/real precision %)]
                                    {:lo (vec (repeat frames (real lo)))
                                     :hi (vec (repeat frames (real hi)))}))
                  :blocks unary-blocks})))

(defn- logical-vector
  "`and` and `or` beside `<`: two operands that are booleans, from floats that
  are arguments in their own right. Both comparisons see the whole pool, so
  short-circuiting is exercised at the places where a comparison is neither
  clearly true nor clearly false — a NaN against zero is false, and a
  short-circuit that skipped the second operand would hide it."
  [symbol name]
  (vector-case {:name name
                :symbol symbol
                :params [{:name 'sample :type :float}
                         {:name 'right :type :float}]
                :return :float
                :lanes ['right]
                :body [(as-float (list symbol
                                       (list '< 'sample 0.0)
                                       (list '< 'right 0.0)))]
                :input-samples (left-sweep float-pool)
                :lane-samples (right-sweep 'right (floating float-pool))
                :blocks binary-blocks}))

(defn- logical-not-vector
  []
  (vector-case {:name "not"
                :symbol 'not
                :params [{:name 'sample :type :float}]
                :return :float
                :body [(as-float (list 'not (list '< 'sample 0.0)))]
                :input-samples (left-sweep float-pool)
                :blocks unary-blocks}))

(defn- bool-to-int-vector
  "`bool->int` of a comparison, so the whole float pool reaches a boolean operand."
  []
  (vector-case {:name "bool-to-int"
                :symbol 'bool->int
                :params [{:name 'sample :type :float}]
                :return :float
                :body ['(int->float (bool->int (< sample 0.0)))]
                :input-samples (left-sweep float-pool)
                :blocks unary-blocks}))

(defn- float-to-int-vector
  "The conversion as a process, so the Wasm target answers for it too.

  The result is written as a float, so at f32 the largest answers are rounded on
  both sides of the differential — which is what makes this case *differential*.
  The exact int answers are pinned by `float-to-int-case` below, where the return
  type is `:int` and nothing rounds."
  []
  (vector-case {:name "float-to-int"
                :symbol 'float->int
                :params [{:name 'sample :type :float}]
                :return :float
                :body ['(int->float (float->int sample))]
                :input-samples (left-sweep (floating float-to-int-inputs))
                :blocks [0 1 7 (count float-to-int-inputs)]}))

(def cases
  "Every vector, as conformance cases both worlds can run."
  (vec
   (concat (map (fn [[symbol name pool]]
                  (unary-vector symbol name (float-operand symbol)
                                (when pool emulated-pool)))
                float-unary-operators)
           (map (fn [[symbol name pool]]
                  (let [pool (when pool emulated-pool)]
                    (if pool
                      (binary-vector symbol name (float-pair symbol) pool pool)
                      (binary-vector symbol name (float-pair symbol)))))
                float-binary-operators)
           (map (fn [[symbol name]]
                  (binary-vector symbol name (as-float (float-pair symbol))))
                float-comparison-operators)
           (map (fn [[symbol name]]
                  (int-unary-vector symbol name))
                int-unary-operators)
           (map (fn [[symbol name]]
                  (int-binary-vector symbol name
                                     (if (some #{symbol} divisor-operators)
                                       divisor-pool
                                       int-pool)))
                int-binary-operators)
           (map (fn [[symbol name]]
                  (int-comparison-vector symbol name))
                int-comparison-operators)
           [(clamp-vector)
            (int-clamp-vector)
            (logical-vector 'and "and")
            (logical-vector 'or "or")
            (logical-not-vector)
            (bool-to-int-vector)
            (float-to-int-vector)])))

(def float-to-int-case
  "The same conversion as a *function* entry, returning the int32 itself.

  A function entry runs on the interpreter, the JVM and JavaScript — not on Wasm,
  which serves processes — and its answer is the one `float-to-int-answers`
  states, so this is the case that pins the contract rather than a differential."
  {:id :vector-float-to-int-exact
   :name "float-to-int-exact"
   :symbol 'float->int
   :entry :function
   :definition {:dsp/kind :function
                :name 'vector_float_to_int_exact
                :params [{:name 'sample :type :float}]
                :return-type :int
                :body ['(float->int sample)]}
   :precisions [:f32 :f64]
   :vectors (mapv vector float-to-int-inputs)})

(def vector-cases
  "Every vector, process-shaped and function-shaped, for a runner that can take
  both."
  (conj cases float-to-int-case))

;; ---------------------------------------------------------------------------
;; Reading the table back
;; ---------------------------------------------------------------------------

(def structural-forms
  "The language symbols these vectors do *not* exercise, declared so the
  operators can be read off `linker/language-symbols` as its complement.

  A list of what is *not* covered is only worth having beside a check that the
  two lists partition the language: add a form to the linker's set and the check
  fails until it is either vector-ed or named here. `tests/vectors.clj` is that
  check."
  '#{if let do set! while when cond case dotimes break continue
     buffer-load buffer-store data-load data-store data-length
     data-field data-field-set! with-buffers nth
     state-load state-store store-special
     array array-load array-store aget aset get-field set-field! update-field!
     copy-record! record-at int->float dsp/call})

;; ---------------------------------------------------------------------------
;; The negative half: what the language must refuse, and what it must say
;; ---------------------------------------------------------------------------

(def refusals
  "The inputs the language must refuse, and the `:dsp/error` each must arrive as.

  A vector sweeps an operator with values it should survive; a refusal states an
  input it must *not* survive, and pins what the caller is told. They share the
  property that makes either worth having: the expectation is data, both worlds
  read the same table, and neither world decides for itself what the answer is.

  Every input here is data both worlds can hold — no Var, no function — so the
  page is handed the same definitions the JVM is, and a stage a world cannot
  reach is excluded by name (`:worlds`) rather than by being unrepresentable.

  Each entry is

  - `:id`      an id a check can be narrowed to, like a vector's;
  - `:stage`   how a runner reaches the refusal — `:source` (SCI read or eval),
               `:link` (a definition and the definitions it may call), `:compile`
               (a definition and its options), `:ir`, `:event`, `:matrix`,
               `:synth`, `:backend`, `:memory`;
  - `:input`   the data that stage is handed, as data, so a page can be handed
               the same thing;
  - `:kind`    the `:dsp/error` it must carry — or `:unclassified? true`, for a
               refusal that is real but not on the canonical envelope yet (see
               `:refuse-memory-*` and the note in `DIARY.md`);
  - `:context` the keys of the error data that must have exactly these values.
               A refusal is not just a kind: the kind says which stage refused,
               and the context says what it knew when it did;
  - `:worlds`  which worlds can reach it, when that is not both. One note per
               group rather than per entry.

  `tests/refusals.clj` runs every entry on the JVM and asserts that the kinds
  here are exactly `error/kinds` — the taxonomy is closed, so a table that covers
  all of it is a completeness claim rather than a sample. The page runs the
  stages it can reach from data."
  (let [gain {:dsp/kind :function
              :name 'refusal-gain
              :params [{:name 'sample :type :float}
                       {:name 'amount :type :float}]
              :process {:input :sample
                        :controls [{:name 'amount :type :float}]}
              :return-type :float
              :body ['(* sample amount)]}]
    [{:id :refuse-source-read
      :stage :source
      :input {:source "(dsp/defn oops [s]" :definition 'oops}
      :kind :sci-error
      :context {:dsp/source "(dsp/defn oops [s]"}}
     {:id :refuse-source-eval
      ;; A read failure and an eval failure are one kind on purpose: a page should
      ;; not have to know SCI to tell them apart.
      :stage :source
      :input {:source "(ns dsp.refusal) (never-defined 1 2)" :definition 'oops}
      :kind :sci-error
      :context {}}
     {:id :refuse-source-undefined-name
      ;; The source reads and evaluates, and simply does not define what was asked
      ;; for — a different failure from a malformed source, and a different kind.
      :stage :source
      :input {:source "(ns dsp.refusal.undefined
  (:require [omkamra.dsp :as dsp]))

(dsp/defn a [sample] sample)"
              :definition 'dsp.refusal.undefined/b}
      :kind :invalid-definition
      :context {:dsp/definition 'dsp.refusal.undefined/b}}
     {:id :refuse-source-invalid-def-value
      ;; `dsp/def` binds a transformer's *value*; a plain number is not a
      ;; definition. The check runs before `assoc` and refuses through the
      ;; canonical envelope, so it is `:invalid-definition` under SCI rather than
      ;; a `:sci-error` wrapping a host `ClassCastException`.
      :stage :source
      :input {:source "(ns dsp.refusal.invalid-def
  (:require [omkamra.dsp :as dsp]))

(dsp/def bad 42)"
              :definition 'dsp.refusal.invalid-def/bad}
      :kind :invalid-definition
      :context {:dsp/definition 'bad}}
     {:id :refuse-source-invalid-def-struct
      ;; A `:struct` descriptor is not a `:function` definition either.
      :stage :source
      :input {:source "(ns dsp.refusal.invalid-def-struct
  (:require [omkamra.dsp :as dsp]))

(dsp/defstruct shape [x])
(dsp/def bad shape)"
              :definition 'dsp.refusal.invalid-def-struct/bad}
      :kind :invalid-definition
      :context {:dsp/definition 'bad}}
     {:id :refuse-link-missing-call
      :stage :link
      :input {:definition {:dsp/kind :function
                           :name 'missing-call
                           :params ['sample]
                           :body ['(unknown sample)]
                           :source {:namespace 'dsp.refusal}}}
      :kind :invalid-definition
      :context {:dsp/path [:body 0]
                :dsp/form '(unknown sample)
                :resolved-id 'dsp.refusal/unknown}}
     {:id :refuse-link-cycle
      :stage :link
      :input {:definition {:dsp/kind :function :name 'a :params ['x]
                           :body ['(b x)] :source {:namespace 'dsp.refusal.cycle}}
              :definitions
              {'dsp.refusal.cycle/b {:dsp/kind :function :name 'b :params ['x]
                                     :body ['(a x)]
                                     :source {:namespace 'dsp.refusal.cycle}}}}
      :kind :cyclic-dependency
      :context {:dependency-path ['dsp.refusal.cycle/a
                                  'dsp.refusal.cycle/b
                                  'dsp.refusal.cycle/a]}}
     {:id :refuse-link-duplicate-entry
      ;; A definition supplied beside an entry of the same id, and disagreeing with
      ;; it, is a mistake the linker refuses rather than resolves.
      :stage :link
      :input {:definition {:dsp/kind :function :name 'entry :params ['x]
                           :body ['x] :source {:namespace 'dsp.refusal.duplicate}}
              :definitions
              {'dsp.refusal.duplicate/entry
               {:dsp/kind :function :name 'entry :params ['x]
                :body ['(* x x)]
                :source {:namespace 'dsp.refusal.duplicate}}}}
      :kind :invalid-definition
      :context {:definition-id 'dsp.refusal.duplicate/entry}}
     {:id :refuse-capability-function-on-wasm
      ;; The refusal H1's whole design rests on: a Wasm module serves `:process`.
      :stage :compile
      :input {:definition gain
              :options {:target :wasm}}
      :kind :unsupported-capability
      :context {:target :wasm :entry :function}}
     {:id :refuse-capability-native-on-interpreter
      :stage :compile
      :input {:definition gain
              :options {:target :interpreter :float->int :native}}
      :kind :unsupported-capability
      :context {:target :interpreter}}
     {:id :refuse-capability-wasm-math-table-at-f64
      ;; Every target serves `:execution :block` and `:data` now, so the
      ;; capability a target still refuses on purpose is the Wasm lookup table: a
      ;; stride-addressed table has no f64 form (D14), and the backend declares
      ;; that rather than emulating it.
      :stage :compile
      :input {:definition {:dsp/kind :function
                           :name 'table-process
                           :params []
                           :process {:input false :controls []}
                           :return-type :void
                           :body ['(buffer-store :output 0 0 1.0)]}
              :options {:target :wasm :entry :process :precision :f64
                        :wasm-math :table}}
      :kind :unsupported-capability
      :context {:target :wasm
                :capabilities [{:capability :wasm-math :requested :table
                                :precision :f64 :supported #{:polynomial}}]}}
     {:id :refuse-option-unknown-value
      :stage :compile
      :input {:definition gain
              :options {:target :jvm :float->int :bogus}}
      :kind :unsupported-option
      :context {:option :float->int
                :expected #{:saturating :native}
                :actual :bogus}}
     {:id :refuse-safety-dynamic-index
      :stage :compile
      :input {:definition {:dsp/kind :function
                           :name 'dynamic-index
                           :params [{:name 'sample :type :float}
                                    {:name 'i :type :int}]
                           :process {:input :sample
                                     :controls [{:name 'i :type :int}]}
                           :return-type :float
                           :body ['(let [buf (array :float 2)] (aget buf i))]}
              :options {:target :jvm :entry :process :strict-safety? true}}
      :kind :unsafe-audio-path
      :context {:dynamic-indices? true}}
     {:id :refuse-safety-unbounded-loop
      :stage :compile
      :input {:definition {:dsp/kind :function
                           :name 'unbounded-loop
                           :params [{:name 'sample :type :float}]
                           :return-type :float
                           :body ['(let [x sample]
                                     (while (< x #dsp/float 1.0)
                                       (set! x (+ x #dsp/float 0.1)))
                                     x)]}
              :options {:target :jvm :strict-safety? true}}
      :kind :unsafe-audio-path
      :context {:unbounded-loops? true}}
     {:id :refuse-tuple-empty
      ;; An empty tuple has no width, so it is refused where it is built (N6).
      :stage :compile
      :input {:definition {:dsp/kind :function
                           :name 'empty-tuple
                           :params [{:name 'sample :type :float}]
                           :return-type [:tuple 2 :float]
                           :body ['[]]}
              :options {:target :interpreter :entry :function}}
      :kind :invalid-definition
      :context {:form []}}
     {:id :refuse-tuple-nth-index
      ;; A constant index outside the tuple's width is refused at lowering.
      :stage :compile
      :input {:definition {:dsp/kind :function
                           :name 'tuple-nth-out-of-range
                           :params [{:name 'sample :type :float}]
                           :return-type :float
                           :body ['(let [t [sample sample]] (nth t 4))]}
              :options {:target :interpreter :entry :function}}
      :kind :invalid-definition
      :context {:form '(nth t 4) :index 4 :count 2}}
     {:id :refuse-tuple-nth-nonconstant
      ;; Only a compile-time index can be a lane projection.
      :stage :compile
      :input {:definition {:dsp/kind :function
                           :name 'tuple-nth-dynamic
                           :params [{:name 'sample :type :float}]
                           :return-type :float
                           :body ['(let [t [sample sample]] (nth t sample))]}
              :options {:target :interpreter :entry :function}}
      :kind :invalid-definition
      :context {:form '(nth t sample)}}
     {:id :refuse-tuple-count
      ;; A tuple's element count is a positive integer and its element is `:float`.
      :stage :compile
      :input {:definition {:dsp/kind :function
                           :name 'bad-tuple-count
                           :params [{:name 'sample :type :float}]
                           :return-type [:tuple 0 :float]
                           :body ['[sample]]}
              :options {:target :interpreter :entry :function}}
      :kind :invalid-definition
      :context {:count 0}}
     {:id :refuse-tuple-element
      :stage :compile
      :input {:definition {:dsp/kind :function
                           :name 'bad-tuple-element
                           :params [{:name 'sample :type :float}]
                           :return-type [:tuple 2 :int]
                           :body ['[sample sample]]}
              :options {:target :interpreter :entry :function}}
      :kind :invalid-definition
      :context {:element :int}}
     {:id :refuse-tuple-if-mismatch
      ;; An `if` joins matching tuple shapes from its branches; a width
      ;; disagreement is refused where it is built (R7b).
      :stage :compile
      :input {:definition {:dsp/kind :function
                           :name 'tuple-if-mismatch
                           :params [{:name 'sample :type :float}
                                    {:name 'g :type :boolean}]
                           :return-type [:tuple 2 :float]
                           :body ['(if g [sample sample] [sample sample sample])]}
              :options {:target :interpreter :entry :function}}
      :kind :invalid-definition
      :context {:form '(if g [sample sample] [sample sample sample])}}
     {:id :refuse-telemetry-name-collides
      ;; An exported telemetry slot is bound in the body by name, so it cannot
      ;; share a name with a control (Ext 5).
      :stage :compile
      :input {:definition {:dsp/kind :function
                           :name 'telemetry-name-collides
                           :params [{:name 'sample :type :float}
                                    {:name 'amount :type :float}]
                           :process {:input :sample
                                     :controls [{:name 'amount :type :float}]
                                     :telemetry [{:name 'amount :type :float}]}
                           :return-type :float
                           :body ['sample]}
              :options {:target :interpreter :entry :process}}
      :kind :invalid-definition
      :context {:names ['amount]}}
     {:id :refuse-int-literal-above-range
      ;; `DSP-T10`'s other half: the unsigned spelling is accepted up to
      ;; `4294967295`, and a value past it is refused where it is read rather
      ;; than wrapped by `unchecked-int`.
      :stage :compile
      :input {:definition {:dsp/kind :function
                           :name 'int-literal-above-range
                           :params [{:name 'sample :type :float}]
                           :return-type :int
                           :body ['(+ 0 0x100000000)]}
              :options {:target :interpreter :entry :function}}
      :kind :invalid-definition
      :context {:form 4294967296}}
     {:id :refuse-int-literal-below-range
      :stage :compile
      :input {:definition {:dsp/kind :function
                           :name 'int-literal-below-range
                           :params [{:name 'sample :type :float}]
                           :return-type :int
                           :body ['(+ 0 -2147483649)]}
              :options {:target :interpreter :entry :function}}
      :kind :invalid-definition
      :context {:form -2147483649}}
     {:id :refuse-ir-unknown-effects
      ;; The stage below the compiler, reached the way its own tests reach it: with
      ;; an IR fragment whose effect summary names an effect the language has not
      ;; got.
      :stage :ir
      :input {:form [{:op :add :effects #{:bogus}}]}
      :kind :invalid-ir
      :context {:unknown-effects #{:bogus}}}
     {:id :refuse-backend-host-failure
      ;; A backend that throws something it did not classify: the boundary is what
      ;; makes even that a `:dsp/error` a caller can handle. JVM-only, because
      ;; reaching it means replacing a backend with a broken one.
      :stage :backend
      :input {:definition gain
              :options {:target :js :entry :process}}
      :kind :backend-error
      :context {:target :js}
      :worlds #{:jvm}}
     {:id :refuse-event-negative-frame
      :stage :event
      :input {:event {:type :note-on :frame -1 :note 60 :velocity 1.0}}
      :kind :invalid-event
      :context {:event {:type :note-on :frame -1 :note 60 :velocity 1.0}}}
     {:id :refuse-event-not-a-map
      :stage :event
      :input {:event 42}
      :kind :invalid-event
      :context {:event 42}}
     {:id :refuse-matrix-not-a-sequence
      :stage :matrix
      :input {:matrix 42}
      :kind :invalid-matrix
      :context {:matrix 42}}
     {:id :refuse-matrix-entry-not-a-map
      :stage :matrix
      :input {:matrix [42]}
      :kind :invalid-matrix
      :context {:entry 42}}
     {:id :refuse-synth-unknown-key
      ;; The key is misspelled on purpose: a description must not read a typo as an
      ;; absent option.
      :stage :synth
      :input {:description {:id :refusal :capcity 4}}
      :kind :invalid-synth
      :context {:unknown [:capcity]}}
     {:id :refuse-synth-not-a-map
      :stage :synth
      :input {:description 42}
      :kind :invalid-synth
      :context {:value 42}}
     {:id :refuse-memory-buffer-index
      ;; A runtime memory refusal, and the reason this table has an
      ;; `:unclassified?` case at all: it is a real refusal with real context and
      ;; *no* `:dsp/error` kind, because the closed taxonomy has no member for an
      ;; access a caller got wrong. Asserted as it is, so that classifying it later
      ;; is a visible change rather than a silent improvement.
      :stage :memory
      :input {:definition {:dsp/kind :function
                           :name 'buffer-index
                           :params [{:name 'sample :type :float}
                                    {:name 'offset :type :int}]
                           :process {:input :sample
                                     :controls [{:name 'offset :type :int}]}
                           :return-type :float
                           :body ['(buffer-load :input offset)]}
              :options {:entry :process}
              :frames 1
              :controls [-1]
              :input [10.0 20.0 30.0]}
      :unclassified? true
      :context {:buffer-id :input :index -1 :length 3}
      :worlds #{:jvm}}]))

(def refusal-stages
  "The stages a refusal can be reached through, in the order a runner wants them."
  [:source :link :compile :ir :event :matrix :synth :backend :memory])

(defn refusals-for
  "The refusals a world can reach."
  [world]
  (filterv (fn [refusal] (contains? (get refusal :worlds #{:jvm :browser}) world))
           refusals))

(defn refusal-by-id
  [id]
  (or (some (fn [refusal] (when (= id (:id refusal)) refusal)) refusals)
      (throw (ex-info "Unknown DSP refusal"
                      {:refusal id
                       :available (mapv :id refusals)}))))

(defn refused-kinds
  "The `:dsp/error` kinds this table exercises. Compared against `error/kinds`."
  []
  (into #{} (keep :kind) refusals))

(defn case-by-id
  [id]
  (or (some #(when (= id (:id %)) %) vector-cases)
      (throw (ex-info "Unknown DSP vector case"
                      {:case id
                       :available (mapv :id vector-cases)}))))

(defn covered-symbols
  "Every language symbol the vectors exercise, conversions included."
  []
  (into #{'float->int} (map :symbol vector-cases)))

(defn emitted-symbols
  "Every operator symbol with a case, in the order the cases were built."
  []
  (distinct (map :symbol vector-cases)))

(defn case-count
  []
  (count vector-cases))
