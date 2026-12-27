(ns omkamra.dsp.ir
  "The facade over the IR: lowering, inlining and target preparation, the
  canonical form, and the runtime policy check.

  The implementation lives in `omkamra.dsp.ir.*`:

  - `omkamra.dsp.ir.lowering` -- lowering, which is most of the IR;
  - `omkamra.dsp.ir.inline` -- inlining and target preparation (D47, D112);
  - `omkamra.dsp.ir.canonical` -- the canonical form (P13c, D77);
  - `omkamra.dsp.ir.policy` -- the static real-time policy (P15, D107);
  - `omkamra.dsp.ir.optimize` -- the passes and their bounds (P15, D111/D112).

  Everything public is re-exported here -- re-exports, not wrappers, so the names
  callers know *are* the implementations' own functions -- which keeps this the
  one namespace to read and to call. `omkamra.dsp.ir.optimize` is the exception:
  its passes were always reached qualified, by this namespace among others.

  One naming rule comes with being a facade. In ClojureScript a namespace is a
  property of its parent, so a re-exported `lower` would overwrite the
  `omkamra.dsp.ir.lower` namespace object; that is why the lowering namespace is
  `ir.lowering` (TRAPS T17)."
  (:require [omkamra.dsp.ir.canonical :as canonical]
            [omkamra.dsp.ir.inline :as inline]
            [omkamra.dsp.ir.lowering :as lowering]
            [omkamra.dsp.ir.policy :as policy])
  ;; `omkamra.dsp.re-export` is a macro-only namespace in a `.clj` file, so the
  ;; ClojureScript side can only take it as macros -- and a macro is not visible
  ;; to its own side of a `.cljc` either (T2).
  #?(:clj (:require [omkamra.dsp.re-export :as re-export])
     :cljs (:require-macros [omkamra.dsp.re-export :as re-export])))

;; ---------------------------------------------------------------------------
;; Re-exports
;; ---------------------------------------------------------------------------

(re-export/defalias lower lowering/lower)
(re-export/defalias lower-unit lowering/lower-unit)
(re-export/defalias lower-process lowering/lower-process)
(re-export/defalias effect-types lowering/effect-types)
(re-export/defalias uncallable-definition-ids inline/uncallable-definition-ids)
(re-export/defalias inline-calls inline/inline-calls)
(re-export/defalias prepare-for-target inline/prepare-for-target)
(re-export/defalias validate-runtime-policy! policy/validate-runtime-policy!)
(re-export/defalias canonical-form canonical/canonical-form)
(re-export/defalias canonical-text canonical/canonical-text)
