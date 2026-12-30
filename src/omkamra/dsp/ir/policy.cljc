(ns omkamra.dsp.ir.policy
  "The static real-time policy a host can ask about (P15, D107).

  `validate-runtime-policy!` reads the effect annotations and the two *derived*
  flags -- an unbounded `while`, and a dynamic array, state, or buffer index --
  out of lowered IR, refusing an effect the grammar does not know.
  `omkamra.dsp.ir` re-exports it; its own docstring says which flags are
  structural and which are derived, and what `:strict-safety?` does with them.

  **Error kinds.** A check here reads *lowered* IR, so a failure is
  `:invalid-ir`, never `:invalid-definition`: an effect the grammar has not got is
  an invariant the pipeline should have made impossible, not something the author
  wrote wrongly. `omkamra.dsp.ir.lowering` states the same rule for the author
  side (see `lowering/fail` versus `lowering/invalid-ir`)."
  (:require [omkamra.dsp.ir.lowering :as lowering]))

(defn validate-runtime-policy!
  "Validate effect annotations and return static real-time policy metadata.

  Two of the flags are *structural*: the closed IR grammar has no allocation,
  lock, reflection, or I/O instruction, so a backend cannot produce them and they
  are constant. The other two are *derived* from the IR — an unbounded `while`
  and a dynamic array/state/buffer index — because the grammar admits both and
  only the definition says whether one is there. They are warnings by default (a
  delay line's `(mod …)`) and what `:strict-safety?` refuses."
  [ir]
  (let [maps (filter map? (tree-seq coll? seq ir))
        unknown (into #{} (mapcat #(remove lowering/effect-types (or (:effects %) #{})) maps))]
    (when (seq unknown)
      (throw (ex-info "DSP IR contains unknown effects"
                      {:dsp/error :invalid-ir
                       :unknown-effects unknown})))
    (let [dynamic-node?
          (fn [node]
            (let [index (:element-index node)]
              (and (contains? #{:array-load :array-store :state-load :state-store}
                              (:op node))
                   (some? index)
                   (not= :const (:op index)))))
          dynamic-data?
          (fn [node]
            (and (contains? #{:data-load :data-store} (:op node))
                 (some? (:index node))
                 (not= :const (:op (:index node)))))
          dynamic-buffer?
          (fn [entry]
            (and (map? entry) (boolean (:dynamic-index? entry))))]
      {:allocations? false
       :locks? false
       :reflection? false
       :io? false
       :unbounded-loops? (boolean (some #(and (= :while (:op %)) (nil? (:bound %)))
                                        maps))
       :dynamic-indices? (boolean (or (some dynamic-node? maps)
                                      (some dynamic-data? maps)
                                      (some dynamic-buffer? (vals (:memory ir)))))
       :effects (:effects ir)})))
