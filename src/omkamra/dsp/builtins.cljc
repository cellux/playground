(ns omkamra.dsp.builtins
  "Single source of truth for DSP builtin operations (P2, decisions D4/D11/D13).

  A builtin is a stable portable-IR operation, not a host call.  Each registry
  entry declares:

  - `:operator`  the portable-IR operator keyword;
  - `:kind`      `:primitive` (lowers to a backend instruction/sequence) or
                 `:derived` (expands to other builtins during IR lowering);
  - `:signatures` a vector of `{:params [types...] :return type}` overloads;
  - `:effects`   the effect set (empty for every current builtin);
  - `:expand`    for derived operations, a function from argument symbols to a
                 source form using other builtins and language forms.

  The linker, descriptor type inference, and IR lowering all read this table so
  they cannot drift.  It is deliberately data plus small pure functions so the
  browser compiler (P13) can port it to `.cljc` unchanged."
  (:require [omkamra.dsp.literals :as literals]
            [omkamra.dsp.names :as names]))

(defn- form
  [op & args]
  (list* op args))

(def builtins
  "Registry keyed by source operator symbol."
  {'abs     {:operator :abs
             :kind :primitive
             :effects #{}
             :signatures [{:params [:float] :return :float}
                          {:params [:int] :return :int}]}
   'min     {:operator :min
             :kind :primitive
             :effects #{}
             :signatures [{:params [:float :float] :return :float}
                          {:params [:int :int] :return :int}]}
   'max     {:operator :max
             :kind :primitive
             :effects #{}
             :signatures [{:params [:float :float] :return :float}
                          {:params [:int :int] :return :int}]}
   'floor   {:operator :floor
             :kind :primitive
             :effects #{}
             :signatures [{:params [:float] :return :float}]}
   'ceil    {:operator :ceil
             :kind :primitive
             :effects #{}
             :signatures [{:params [:float] :return :float}]}
   'trunc   {:operator :trunc
             :kind :primitive
             :effects #{}
             :signatures [{:params [:float] :return :float}]}
   'sqrt    {:operator :sqrt
             :kind :primitive
             :effects #{}
             :signatures [{:params [:float] :return :float}]}
   'exp     {:operator :exp
             :kind :primitive
             :effects #{}
             :signatures [{:params [:float] :return :float}]}
   'sin     {:operator :sin
             :kind :primitive
             :effects #{}
             :signatures [{:params [:float] :return :float}]}
   'cos     {:operator :cos
             :kind :primitive
             :effects #{}
             :signatures [{:params [:float] :return :float}]}
   'tan     {:operator :tan
             :kind :primitive
             :effects #{}
             :signatures [{:params [:float] :return :float}]}
   'asin    {:operator :asin
             :kind :primitive
             :effects #{}
             :signatures [{:params [:float] :return :float}]}
   'acos    {:operator :acos
             :kind :primitive
             :effects #{}
             :signatures [{:params [:float] :return :float}]}
   'atan    {:operator :atan
             :kind :primitive
             :effects #{}
             :signatures [{:params [:float] :return :float}]}
   'atan2   {:operator :atan2
             :kind :primitive
             :effects #{}
             :signatures [{:params [:float :float] :return :float}]}
   'log     {:operator :log
             :kind :primitive
             :effects #{}
             :signatures [{:params [:float] :return :float}]}
   'pow     {:operator :pow
             :kind :primitive
             :effects #{}
             :signatures [{:params [:float :float] :return :float}]}
   'sinh    {:operator :sinh
             :kind :primitive
             :effects #{}
             :signatures [{:params [:float] :return :float}]}
   'cosh    {:operator :cosh
             :kind :primitive
             :effects #{}
             :signatures [{:params [:float] :return :float}]}
   'tanh    {:operator :tanh
             :kind :primitive
             :effects #{}
             :signatures [{:params [:float] :return :float}]}
   'copysign {:operator :copysign
              :kind :primitive
              :effects #{}
              :signatures [{:params [:float :float] :return :float}]}
   'rem     {:operator :rem
             :kind :primitive
             :effects #{}
             :signatures [{:params [:int :int] :return :int}]}

   'mod     {:operator :mod
             :kind :derived
             :effects #{}
             :signatures [{:params [:int :int] :return :int}]
             ;; Floored modulo.  The adjustment only ever runs when `r` and `b`
             ;; have opposite signs, where `r + b` cannot overflow because
             ;; `|r| < |b|`.  The remainder itself is total and wrapping (D12).
             :expand (fn [[a b]]
                       (let [r (names/fresh "mod_remainder")]
                         (form 'let [r (form 'rem a b)]
                               (form 'if (form 'and
                                               (form 'not= r 0)
                                               (form 'not= (form '< r 0)
                                                     (form '< b 0)))
                                     (form '+ r b)
                                     r))))}

   'clamp   {:operator :clamp
             :kind :derived
             :effects #{}
             :signatures [{:params [:float :float :float] :return :float}
                          {:params [:int :int :int] :return :int}]
             :expand (fn [[x lo hi]] (form 'min (form 'max x lo) hi))}

   ;; A derived operation expands to forms the language already has, so none of
   ;; these adds a backend instruction. `quot` is integer division as the `/`
   ;; operator already implements it (D12: `/ 0 -> 0`, `INT_MIN / -1 -> INT_MIN`).
   'quot    {:operator :quot
             :kind :derived
             :effects #{}
             :signatures [{:params [:int :int] :return :int}]
             :expand (fn [[a b]] (form '/ a b))}

   'bool->int {:operator :bool->int
               :kind :derived
               :effects #{}
               :signatures [{:params [:boolean] :return :int}]
               :expand (fn [[b]] (form 'if b 1 0))}

   ;; The bit index follows `clojure.core`: `(bit-shift-left 1 n)` masks the
   ;; distance modulo 32, so index 31 sets `0x80000000`, which is the signed
   ;; `-2147483648`; testing bit 31 as `(not= 0 (bit-and x (bit-shift-left 1 31)))`
   ;; is therefore correct in the same 32-bit slot.
   'bit-test {:operator :bit-test
              :kind :derived
              :effects #{}
              :signatures [{:params [:int :int] :return :boolean}]
              :expand (fn [[x n]]
                        (form 'not= 0
                              (form 'bit-and x (form 'bit-shift-left 1 n))))}

   'bit-set {:operator :bit-set
             :kind :derived
             :effects #{}
             :signatures [{:params [:int :int] :return :int}]
             :expand (fn [[x n]] (form 'bit-or x (form 'bit-shift-left 1 n)))}

   'bit-clear {:operator :bit-clear
               :kind :derived
               :effects #{}
               :signatures [{:params [:int :int] :return :int}]
               :expand (fn [[x n]]
                         (form 'bit-and x (form 'bit-not (form 'bit-shift-left 1 n))))}

   'fract   {:operator :fract
             :kind :derived
             :effects #{}
             :signatures [{:params [:float] :return :float}]
             :expand (fn [[x]] (form '- x (form 'floor x)))}

   'sign    {:operator :sign
             :kind :derived
             :effects #{}
             :signatures [{:params [:float] :return :float}]
             ;; IEEE signum: +0/-0 for zero, +/-1 elsewhere, NaN for NaN.
             :expand (fn [[x]]
                       (form 'if (form '> x (literals/float-literal 0.0))
                             (literals/float-literal 1.0)
                             (form 'if (form '< x (literals/float-literal 0.0))
                                   (literals/float-literal -1.0)
                                   x)))}

   'round   {:operator :round
             :kind :derived
             :effects #{}
             :signatures [{:params [:float] :return :float}]
             ;; Half away from zero (D10).
             :expand (fn [[x]]
                       (form 'copysign
                             (form 'floor (form '+ (form 'abs x)
                                                (literals/float-literal 0.5)))
                             x))}})

(def operators
  "Source symbols recognized as builtins."
  (set (keys builtins)))

(defn builtin?
  [symbol]
  (contains? builtins symbol))

(defn entry
  [symbol]
  (get builtins symbol))

(defn signatures
  [symbol-or-entry]
  (:signatures
   (cond
     (map? symbol-or-entry) symbol-or-entry
     (symbol? symbol-or-entry) (entry symbol-or-entry)
     (keyword? symbol-or-entry) (some #(when (= symbol-or-entry (:operator %))
                                         %)
                                      (vals builtins)))))

(defn arities
  [symbol-or-entry]
  (into #{} (map (comp count :params) (signatures symbol-or-entry))))

(defn accepts-arity?
  [symbol arity]
  (contains? (arities symbol) arity))

(defn resolve-signature
  "Return the signature overload matching `param-types`, or nil.

  `symbol-or-entry` may be a source symbol, a registry entry map, or an
  operator keyword."
  [symbol-or-entry param-types]
  (let [param-types (vec param-types)]
    (some #(when (= param-types (:params %)) %)
          (signatures symbol-or-entry))))

(defn infer-return
  "Return the result logical type applied to `param-types`, or nil."
  [symbol-or-entry param-types]
  (some-> (resolve-signature symbol-or-entry param-types) :return))
