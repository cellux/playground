(ns omkamra.dsp.capabilities
  "The canonical set of compilation targets (D29).

  The option schema in `descriptor` and the capability checks in `compiler`
  both need to name every target, and a second list that drifts from the first
  is a silent bug: a target the schema admits but the compiler cannot dispatch
  would fail deep inside dispatch instead of at the door. This namespace is the
  single place that list lives, so both read the same one.

  It is deliberately *not* `omkamra.dsp.targets.*`: the front-end namespaces
  (`capture`, `descriptor`, `linker`, `ir`, …) must never require a target, and
  the option schema is one of them.")

(def target-ids
  "Every compilation target, in the order the option schema lists them.

  The order is the diagnostic order: `:interpreter` first (the reference
  oracle), then the three code generators."
  [:interpreter :jvm :js :wasm])

(def target-set
  "`target-ids` as a set, for membership tests that do not care about order."
  (set target-ids))
