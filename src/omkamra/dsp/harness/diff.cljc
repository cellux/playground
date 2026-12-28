(ns omkamra.dsp.harness.diff
  "Exact comparison of two compiled results (P13, D79) — a facade over `compare`.

  The browser compiles a definition to a descriptor, a linked unit and portable
  IR of its own; the equivalence check asks whether it got what the JVM got. Why
  *exactly* is subtler than `=`, and what a difference reports, are reasons for
  `omkamra.dsp.harness.compare`, which holds the implementation — this namespace
  is the name the emission and equivalence checks require, kept so that the
  comparison itself is one piece of code rather than two (P16).

  Every name here is the implementation's own function, re-exported: no wrapper,
  no second docstring to drift."
  (:require [omkamra.dsp.harness.compare :as compare])
  ;; `omkamra.dsp.re-export` is a macro-only namespace in a `.clj` file, so the
  ;; ClojureScript side can only take it as macros -- and a macro is not visible
  ;; to its own side of a `.cljc` either (T2).
  #?(:clj (:require [omkamra.dsp.re-export :as re-export])
     :cljs (:require-macros [omkamra.dsp.re-export :as re-export])))

(re-export/defalias same-leaf? compare/matches?)
(re-export/defalias first-difference compare/difference)
(re-export/defalias text-difference compare/text-difference)
