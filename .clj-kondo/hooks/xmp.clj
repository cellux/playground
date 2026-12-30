(ns hooks.xmp
  "clj-kondo hooks for `omkamra.xmp`'s generated kernels."
  (:require [clj-kondo.hooks-api :as api]))

(defn defplayer-variants
  "`omkamra.xmp.kernel/defplayer-variants` emits one `dsp/defn` per config from
  one written body, so clj-kondo has to be told the names it defines or every
  reference to a variant reads as unresolved.

  The body is left in place — as the first form of the returned `do`, where the
  `dsp/defn` hook resolves the references it carries — and each *further*
  variant is registered as a plain `def`."
  [{:keys [node]}]
  (let [[_ configs form] (:children node)
        base (api/sexpr (second (:children form)))
        suffixes (map (comp api/sexpr first :children) (:children configs))]
    {:node (api/list-node
            (list* (api/token-node 'do)
                   form
                   (for [suffix (rest suffixes)]
                     (api/list-node [(api/token-node 'def)
                                     (api/token-node (symbol (str base suffix)))
                                     (api/token-node nil)]))))}))
