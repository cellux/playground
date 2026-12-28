(ns hooks.dsp
  (:refer-clojure :exclude [defn])
  (:require [clj-kondo.hooks-api :as api]))

(clojure.core/defn- body-nodes
  "The child nodes of a `dsp/defn`/`dsp/fn` call after the optional docstring
  and the parameter vector or map-spec."
  [node]
  (let [args (rest (rest (:children node)))
        args (if (and (seq args) (string? (api/sexpr (first args))))
               (rest args)
               args)]
    (rest args)))

(clojure.core/defn- references-node
  "The body nodes as a vector, so clj-kondo resolves the symbols they reference
  — a `:refer`ed library function, an aliased namespace — without treating the
  embedded DSP data as a call.

  The vector carries `:clj-kondo/ignore true` so the DSP language's own
  operators and bindings — not Clojure vars — produce no findings; clj-kondo
  still resolves the references, which is what marks a `:refer` used."
  [node]
  (with-meta (api/vector-node (vec (body-nodes node)))
    {:clj-kondo/ignore true}))

(clojure.core/defn defn
  "A DSP definition is a normal var definition. Its body is embedded DSP data,
  but the symbols it names are real references, so clj-kondo must see them to
  know the definition site's refers and aliases are used."
  [{:keys [node]}]
  (let [[_ name] (api/sexpr node)]
    {:node (api/list-node [(api/token-node 'def)
                           (api/token-node name)
                           (references-node node)])}))

(clojure.core/defn dsp-defstruct
  "A DSP struct is a normal var definition; its fields are embedded data."
  [{:keys [node]}]
  (let [[_ name] (api/sexpr node)]
    {:node (api/list-node [(api/token-node 'def)
                           (api/token-node name)
                           (api/token-node nil)])}))

(clojure.core/defn dsp-fn
  "An anonymous DSP definition is a value whose body is embedded data; clj-kondo
  must not read the body as Clojure, but must still see the symbols it
  references."
  [{:keys [node]}]
  (let [children (:children node)]
    (when (empty? (rest children))
      (api/reg-finding! (assoc (meta node)
                               :message "dsp/fn requires a parameter vector"
                               :type :omkamra.dsp/invalid-definition)))
    {:node (references-node node)}))
