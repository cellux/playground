(ns omkamra.dsp.re-export
  "Re-exporting a Var into a facade namespace.

  A facade should have one entry point, one docstring, and one `:arglists`
  without owning an implementation or adding a stack frame of its own, which is
  what `defalias` gives it. Two facades need it -- `omkamra.dsp` for the instance
  lifecycle, `omkamra.dsp.ir` for the parts of the IR that live in
  `omkamra.dsp.ir.*` -- so it lives here rather than being copied into each.

  A `.cljc` facade needs it twice, because a macro is not visible to its own
  ClojureScript side: `:require` it on the JVM and `:require-macros` it under
  `:cljs` (TRAPS T2).")

(defmacro defalias
  "Intern `name` here, holding the function `target` names, and carry its doc
  and arglists, so the facade re-exports rather than wraps.

  The `:arglists` metadata is quoted because a `def` name's metadata is evaluated
  by the compiler — the reason `clojure.core/defn` quotes it too."
  [name target]
  (let [source (meta (resolve target))
        m (cond-> (select-keys source [:doc])
            (:arglists source) (assoc :arglists (list 'quote (:arglists source))))]
    `(def ~(with-meta name m) ~target)))
