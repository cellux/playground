(ns omkamra.dsp.layout
  "A `dsp/defstruct` shape's layout as plain data, and the `defstruct` form a
  runtime-only namespace uses to declare one (`§3.9`).

  A host that packs a struct-typed `:data` region (like `omkamra.xmp.pack`) and
  the DSP kernel that reads it back must agree on the shape's stride and field
  offsets. They share one `defstruct` in a lightweight namespace rather than two
  hand-kept number tables. This namespace is that shared half: it depends only on
  pure data (and, for the macro alone, `omkamra.dsp.capture` at the JVM's
  definition site), never on `omkamra.dsp`, its linker, or `malli`/`squint`/`sci`,
  so requiring it pulls no compiler into a player bundle (`D77`).

  The shape is the same descriptor `omkamra.dsp/defstruct` produces — a
  `:dsp/kind :struct` map with a `:fields` vector — so a `:data` declaration can
  name a struct declared here exactly as it names one declared with
  `omkamra.dsp/defstruct`. `region-stride` and `field-index` read that shape; the
  `defstruct` macro records the defining namespace, so a nested struct resolves
  through it when the linker inlines the reference.

  `region-layout` flattens a shape into its leaves in declaration order, each
  carrying its path, type, element count and element offset. Data regions lay a
  record out contiguously (a struct of scalars, not the state arena's
  struct-of-arrays), so a leaf's offset is the sum of the sizes before it and
  `region-stride` is their total."
  (:refer-clojure :exclude [defstruct])
  (:require [clojure.string :as str]
            #?(:clj [omkamra.dsp.capture :as capture])
            #?(:clj [omkamra.dsp.error :as error]))
  #?(:cljs (:require-macros [omkamra.dsp.layout])))

(defn- fields-of
  "The field vector of a struct descriptor, or `fields` itself when given one."
  [struct-or-fields]
  (if (vector? struct-or-fields)
    struct-or-fields
    (:fields struct-or-fields)))

(defn- leaf-path
  "A selector path as a vector: a keyword is a one-step path, a vector is one."
  [path]
  (vec (if (keyword? path) [path] path)))

(defn- field-leaves
  "Flatten a field tree into leaves in declaration order, each carrying its path,
  scalar type and (for an array field) its element count."
  [fields prefix]
  (mapcat (fn [field]
            (let [path (conj prefix (keyword (:name field)))]
              (cond
                (contains? field :fields)
                (field-leaves (:fields field) path)

                (contains? field :struct)
                (throw
                 (ex-info
                  "a struct-typed layer names an unresolved struct; resolve it first"
                  {:dsp/layout-error :unresolved-struct
                   :path path
                   :struct (:struct field)}))

                :else
                [{:path path
                  :type (:type field)
                  :size (or (:size field) 1)}])))
          fields))

(defn region-layout
  "The layout of a struct-typed data region: its leaves with element offsets, the
  element count of one record, and a path-to-offset index.

  `struct-or-fields` is a `dsp/defstruct` descriptor (or just its field vector).
  A nested `:struct` reference must already have been inlined into `:fields` by
  the linker; an unresolved one is an error rather than a silently empty leaf."
  [struct-or-fields]
  (let [leaves (field-leaves (fields-of struct-or-fields) [])
        laid (loop [remaining leaves
                    offset 0
                    out []]
               (if-let [leaf (first remaining)]
                 (recur (rest remaining)
                        (+ offset (:size leaf))
                        (conj out (assoc leaf :offset offset)))
                 out))]
    {:stride (reduce + 0 (map :size laid))
     :leaves laid
     :index (into {} (map (juxt :path :offset)) laid)}))

(defn region-stride
  "The number of data elements one record of `struct-or-fields` occupies."
  [struct-or-fields]
  (:stride (region-layout struct-or-fields)))

(defn field-index
  "The element offset of a leaf within one record.

  `path` is a field name or a vector of nested field names. A path that names no
  leaf — an unknown field, or a sub-record rather than one of its leaves — is an
  error, because a host that packed to a guessed offset would corrupt the region."
  [struct-or-fields path]
  (let [path (leaf-path path)
        {:keys [index]} (region-layout struct-or-fields)]
    (or (get index path)
        (throw
         (ex-info (str "no field " (str/join "." (map name path))
                       " in a struct-typed data region")
                  {:dsp/layout-error :unknown-field
                   :path path
                   :known (vec (sort (map (comp #(str/join "." (map name %)) first)
                                          index)))})))))

#?(:clj
   (clojure.core/defmacro defstruct
     "Capture a runtime-only struct shape as data bound to a Var (`§3.9`).

  This is `omkamra.dsp/defstruct`'s shape without the compiler: the same
  `name doc? opts-map? [fields]` grammar, the same `:dsp/kind :struct` descriptor,
  and the same defining-namespace resolution for a nested `:struct` field — but
  it lives in a namespace a player may require without pulling in the linker,
  `malli`, `squint`, or `sci` (`D77`). A `:data` region declared with
  `{:struct <this Var>}` reaches the linker through the same resolution a
  `omkamra.dsp/defstruct` does.

  Unlike `omkamra.dsp/defstruct` it does not bake `:dsp/dependencies` for nested
  struct Vars: a runtime-only shape is a static namespace member, so the linker
  resolves a nested reference through the shape's own defining namespace rather
  than a carried dependency."
     [name & args]
     (when-not (capture/valid-definition-name? name)
       (error/fail "omkamra.dsp.layout/defstruct name must be a non-blank symbol"
                   :invalid-definition
                   {:dsp/source (capture/source-of &form (ns-name *ns*))
                    :dsp/path [:name]
                    :dsp/form &form
                    :name name}))
     (let [[ns-name aliases refers] (capture/capture-site &env)]
       (list 'def name
             (list 'quote
                   (capture/capture-struct name &form ns-name aliases refers
                                           args))))))
