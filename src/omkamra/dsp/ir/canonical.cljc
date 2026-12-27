(ns omkamra.dsp.ir.canonical
  "The canonical form of lowered IR: one value, and one printed text, that every
  host produces and compares (P13c, D77, D78).

  It is a namespace of its own because it depends on nothing else in the IR --
  only on `omkamra.dsp.numbers` -- and because it is the one part of the IR that
  is a *contract between worlds* rather than a step of compiling one."
  (:require [omkamra.dsp.numbers :as numbers]))

(defn- canonical-key
  "The comparison a canonical map or set is ordered by: the printed form of the
  canonicalized key. Nothing here may depend on a host's hash order."
  [value]
  (pr-str value))

(defn- bss-initializer?
  "True when `value` is what a zero-filled region holds for `type`.

  A region whose whole initial state is this needs no enumerating: the host
  zero-fills it (a typed array, linear memory, a fresh primitive array), so only
  its size has to travel. It is the `.bss` half of a state region, and it is
  what makes a 48 000-slot delay line a size rather than 48 000 zeroes. The test
  is on the bits — `-0.0` is not what a zeroed region holds, so it stays
  explicit (D76)."
  [type value]
  (case type
    :float (and (number? value)
                (zero? (double value))
                (not (numbers/negative-zero? (double value) true)))
    :int (and (number? value) (zero? (long value)))
    :boolean (not value)
    false))

(defn- compact-init
  "Replace a state region's all-zero `:init` vector with its size.

  A state entry whose whole initial value is the zero pattern is one the host
  zero-fills, so the canonical form carries `{:dsp/zeros n}` where the entry
  carried `n` zeroes. Anything else — a non-zero initializer, a negative zero, an
  explicitly written table — is left exactly as it was."
  [value]
  (let [init (:init value)
        size (:size value)]
    (if (and (vector? init)
             (integer? size)
             (> (long size) 1)
             (= (long size) (count init))
             (every? (fn [element] (bss-initializer? (:type value) element)) init))
      (assoc value :init {:dsp/zeros (long size)})
      value)))

(defn canonical-form
  "A cross-platform canonical value for lowered IR data (D77).

  This is the one serialization both worlds can produce and compare: two hosts
  that compiled the same program produce the same canonical value, and its
  printed text is the cache key a later recompile compares against.

  Two properties make that true, and they are the two places the hosts differ.
  *Order* is made a fact where it is not one: map keys and set elements are
  sorted by their own printed form, so a map built in a different order is the
  same value. *Numbers* are made explicit: every number becomes
  `{:dsp/number <digits>}`, the f64 bit pattern as exact decimal digits, because
  `(= 0 0.0)` is false in Clojure and true in ClojureScript and `(pr-str 0.0)` is
  `0` in a browser and `0.0` on the JVM (D78) — a comparison may lean on neither.

  A number's *logical* type is not lost by this: the IR carries it in a `:type`
  field beside the value, which is data like everything else."
  [value]
  (cond
    (map? value)
    (into (sorted-map-by (fn [a b] (compare (canonical-key a) (canonical-key b))))
          (map (fn [[k v]] [(canonical-form k) (canonical-form v)]))
          (compact-init value))

    (set? value)
    (into (sorted-set-by (fn [a b] (compare (canonical-key a) (canonical-key b))))
          (map canonical-form value))

    (sequential? value) (mapv canonical-form value)

    (number? value) {:dsp/number (numbers/integer-text (numbers/f64-bits value))}

    :else value))

(defn canonical-text
  "The canonical form of `ir`, printed. Stable in order and explicit about
  numbers, so two worlds can compare it as text and a cache can key on it.

  The printing is itself made host-independent: Clojure abbreviates a map whose
  keys all share a namespace to `#:ns{...}` and ClojureScript does not, so the
  JVM printer is told not to. Without this, `{:dsp/kind :function}` would be two
  spellings of one value and the comparison would fail on a value that agreed."
  [ir]
  #?(:clj (binding [*print-namespace-maps* false] (pr-str (canonical-form ir)))
     :cljs (pr-str (canonical-form ir))))
