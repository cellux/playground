(ns omkamra.dsp.targets.common
  "Helpers the code generators share, so a rule is written once.

  These are target-side facts with no host of their own: the bit-pattern test
  for a value a zero-filled arena already holds, asked identically by the
  JavaScript and Wasm emitters. The JVM backend fills its arrays the same way,
  but through bytecode rather than emitted data, so it asks its own question.

  The identifier rule and the callee ABI flags are here for the opposite reason:
  every backend writes them, and each one writes the *same* rule with only its
  own legal character set at variance."
  (:require [clojure.string :as str]
            [omkamra.dsp.numbers :as numbers]))

(defn mangle
  "A name fragment legal in a target whose identifier characters are `keep`.

  `keep` is a regular-expression character-class body, so the three targets
  differ only in whether they admit `$`: JavaScript and JVM identifiers do,
  Wasm function names do not. Every other character becomes `_`, and a leading
  digit is escaped with `_` so the fragment can start none. `name` may be a
  symbol, keyword, or string."
  [value keep]
  (let [value (str/replace (name value) (re-pattern (str "[^" keep "]")) "_")]
    (if (re-matches #"^[0-9].*" value) (str "_" value) value)))

(defn abi-flags
  "The ABI flags a callee's call site and signature agree on, from its definition.

  A callee that addresses anything by frame is handed the current frame; one that
  reads a lane is handed the lane region; and, in a fused artifact, one that
  reads a lane is also handed the slice base it adds to each lane read (F3, F4)."
  [definition]
  (let [frame? (boolean (or (seq (:region-slots definition))
                            (:lane-region? definition)))]
    {:frame? frame?
     :lane? (boolean (:lane-region? definition))
     :lane-base? (boolean (:lane-base? definition))}))

(defn zero-initializer?
  "True when `value` is the bit pattern a zero-filled arena holds for its slot.

  Both emitters zero the arena before writing initializers, so only the
  *non-zero* ones become stores — the `.data` half of a state or scratch region,
  whose `.bss` half the runtime supplies. The test is on the bits, not on
  numeric equality: `-0.0` equals `0.0` but is not what a zeroed region holds, so
  it stays explicit (D76); and a `false` boolean *is* what the zero fill leaves,
  so it is skipped too (matching `ir/bss-initializer?`).

  `f64?` is the target's current width, because the sign of a negative zero is
  read at that width."
  [type value f64?]
  (case type
    :float (and (number? value)
                (zero? (double value))
                (not (numbers/negative-zero? (double value) f64?)))
    :int (and (number? value) (zero? (long value)))
    :boolean (not value)
    false))
