(ns hooks.dsp
  (:refer-clojure :exclude [defn])
  (:require [clj-kondo.hooks-api :as api]))

(clojure.core/defn- split-header
  "Split the argument nodes of a defining form (N7) into its header and body.

  The shape is `name? doc? opts-map? [params] body…`, so the optional docstring
  and options map precede the parameter vector. Returns `{:doc :opts :params
  :body}`, where `:opts` is the options map (or nil) and `:body` is the vector of
  form nodes after the params vector."
  [node named?]
  (let [args (rest (:children node))
        args (if named? (rest args) args)
        [doc args] (if (and (seq args) (string? (api/sexpr (first args))))
                     [(first args) (rest args)]
                     [nil args])
        [opts args] (if (and (seq args) (map? (api/sexpr (first args))))
                      [(first args) (rest args)]
                      [nil args])]
    {:doc doc :opts opts :params (first args) :body (vec (rest args))}))

(clojure.core/defn- references-node
  "The options map and body nodes as a vector, so clj-kondo resolves the symbols
  they reference — a `:refer`ed library function, an aliased namespace — without
  treating the embedded DSP data as a call.

  The options map is included because it carries `:struct` and `:next`
  references (N7); the parameter vector is not, because its entries are the
  definition's own names, not references.

  The vector carries `:clj-kondo/ignore true` so the DSP language's own
  operators and bindings — not Clojure vars — produce no findings; clj-kondo
  still resolves the references, which is what marks a `:refer` used."
  [node named?]
  (let [{:keys [opts body]} (split-header node named?)]
    (with-meta (api/vector-node (vec (concat (when opts [opts]) body)))
      {:clj-kondo/ignore true})))

(clojure.core/defn defn
  "A DSP definition is a normal var definition. Its options map and body are
  embedded DSP data, but the symbols they name are real references, so clj-kondo
  must see them to know the definition site's refers and aliases are used."
  [{:keys [node]}]
  (let [[_ name] (api/sexpr node)]
    {:node (api/list-node [(api/token-node 'def)
                           (api/token-node name)
                           (references-node node true)])}))

(clojure.core/defn dsp-defstruct
  "A DSP struct is a normal var definition; its field vector is embedded data,
  but the symbols it names — a nested `:struct` reference, a constant initializer
  — are real references, so clj-kondo must see them to know the definition site's
  aliases and refers are used (`§3.1`)."
  [{:keys [node]}]
  (let [[_ name] (api/sexpr node)
        {:keys [opts params]} (split-header node true)
        references (with-meta
                     (api/vector-node
                      (vec (concat (when opts [opts]) (when params [params]))))
                     {:clj-kondo/ignore true})]
    {:node (api/list-node [(api/token-node 'def)
                           (api/token-node name)
                           references])}))

(clojure.core/defn dsp-fn
  "An anonymous DSP definition is a value whose options map and body are embedded
  data; clj-kondo must not read them as Clojure, but must still see the symbols
  they reference. Unlike `dsp/defn`, `dsp/fn` has no leading name token."
  [{:keys [node]}]
  (let [{:keys [params]} (split-header node false)]
    (when-not (and params (vector? (api/sexpr params)))
      (api/reg-finding! (assoc (meta node)
                               :message "dsp/fn requires a parameter vector"
                               :type :omkamra.dsp/invalid-definition)))
    {:node (references-node node false)}))
