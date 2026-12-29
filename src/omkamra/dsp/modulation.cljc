(ns omkamra.dsp.modulation
  "The modulation matrix as data, and the scheduling pass both generators share
  (M3).

  A matrix is a sequence of routes; a route says a target is its base plus a
  depth-scaled source:

      {:from :velocity :to :cutoff :depth 1800.0 :delay 0}

  `:from` and `:to` name parameters (or whatever names the generator validates
  against); `:depth` is a number or another name (second-order modulation);
  `:delay` is the number of evaluation steps the source is read from earlier
  (`0`, the default, is instantaneous).

  `matrix-plan` resolves the one thing that is not per-step: the **scheduling**.
  A route with `:delay 0` reads its source's value for the current step, so when
  the source is itself a target the two form an edge; the plan topologically
  orders the `:delay 0` subgraph once, at generation time, and refuses a cycle
  that has no delayed edge — the only way a cycle is well defined. A `:delay n>0`
  route is not an edge, because its source comes from `n` steps ago.

  The plan is generator-independent: the instrument reducer walks it over host
  arrays, the kernel reducer emits it as straight-line DSP. Both share the one
  route schema and the one ordering."
  (:require [omkamra.dsp.error :as error]
            [omkamra.dsp.graph :as graph]
            [omkamra.dsp.synth.pool :as pool]))

(defn fail
  [message data]
  (error/fail message :invalid-matrix data))

(defn name*
  "A route name's canonical form: a keyword, namespaced if the spelling was."
  [x]
  (cond
    (keyword? x) x
    (symbol? x) (if-let [ns (namespace x)]
                  (keyword ns (clojure.core/name x))
                  (keyword (clojure.core/name x)))
    (string? x) (keyword x)
    :else x))

(defn normalize-matrix
  "Expand `matrix` into a flat vector of canonical routes.

  The grouped form `{:source S :routes [{:target T :depth D :delay N} …]}` — what
  the reference instrument uses — becomes one route per inner entry; a flat entry
  is taken as itself. `:from`/`:source` and `:to`/`:target` are aliases, and
  `:delay` defaults to 0. Names are canonicalised to keywords."
  [matrix]
  (when-not (sequential? matrix)
    (fail "a modulation matrix must be a sequence of routes" {:matrix matrix}))
  (into []
        (mapcat
         (fn [entry]
           (when-not (map? entry)
             (fail "a modulation matrix entry must be a map" {:entry entry}))
           (let [source (or (:source entry) (:from entry))
                 routes (or (:routes entry) [entry])]
             (mapv (fn [route]
                     (when-not (map? route)
                       (fail "a modulation route must be a map" {:route route}))
                     (cond-> {:from (name* (or (:from route) source))
                              :to (name* (or (:to route) (:target route)))
                              :depth (:depth route)
                              :delay (or (:delay route) 0)}
                       (contains? route :offset) (assoc :offset (:offset route))))
                   routes)))
         matrix)))

(defn validate-matrix
  "Validate `routes` (already flat and canonical) against `known`, the set of
  names a route may reference. Returns the routes.

  An unknown source or target, a depth that is neither a number nor a known name,
  or a delay that is not a non-negative integer is a loud error."
  [routes known]
  (let [known (set (map name* known))]
    (doseq [route routes]
      (let [from (name* (:from route))
            to (name* (:to route))]
        (when-not (contains? known from)
          (fail "a modulation route names a source that is not declared"
                {:route route :source from :known (vec (sort known))}))
        (when-not (contains? known to)
          (fail "a modulation route names a target that is not declared"
                {:route route :target to :known (vec (sort known))}))
        (let [depth (:depth route)]
          (when-not (or (number? depth) (contains? known (name* depth)))
            (fail "a modulation route's depth must be a number or a declared name"
                  {:route route :depth depth})))
        (when-not (or (nil? (:offset route)) (number? (:offset route)))
          (fail "a modulation route's offset must be a number"
                {:route route :offset (:offset route)}))
        (let [delay (:delay route)]
          (when-not (and (integer? delay) (not (neg? delay)))
            (fail "a modulation route's delay must be a non-negative integer"
                  {:route route :delay delay})))))
    routes))

(defn matrix-plan
  "Schedule `routes` once: the incoming routes per target, the topological order
  of the `:delay 0` subgraph, and the set of sources.

  The order is resolved at generation time and is deterministic (targets are
  ordered by name), so a generator never sorts per step. A cycle with no delayed
  edge is refused, naming the targets it spans."
  [routes]
  (let [routes (mapv (fn [route]
                       (assoc route
                              :from (name* (:from route))
                              :to (name* (:to route))
                              :delay (long (:delay route))))
                     routes)
        targets (vec (distinct (map :to routes)))
        target-set (set targets)
        incoming (group-by :to routes)
        dependencies (reduce (fn [acc route]
                               (if (and (zero? (long (:delay route)))
                                        (contains? target-set (:from route)))
                                 (update acc (:to route) (fnil conj #{}) (:from route))
                                 acc))
                             {}
                             routes)]
    (loop [order []
           done #{}
           remaining (set targets)]
      (cond
        (empty? remaining)
        {:targets (into {} (map (fn [target] [target (get incoming target)]) targets))
         :order order
         :sources (into #{} (map :from) routes)}

        :else
        (let [ready (sort (filter (fn [target]
                                    (every? done (get dependencies target #{})))
                                  remaining))]
          (if (empty? ready)
            (fail "the modulation matrix has a cycle with no delayed edge"
                  {:cycle (vec (sort remaining))})
            (recur (into order ready)
                   (into done ready)
                   (reduce disj remaining ready))))))))

(defn- parameter-scopes
  "Normalise a parameter declaration map to `name -> :per-voice | :shared`.
  A name the map does not mention is `:per-voice` (the runtime's own sources)."
  [parameters]
  (into {}
        (map (fn [[name declaration]]
               [(name* name)
                (cond
                  (keyword? declaration) declaration
                  (map? declaration) (get declaration :scope :per-voice)
                  :else :per-voice)]))
        parameters))

(defn- validate-routes
  "Validate `matrix` against `parameters` and schedule it — the one pass both
  generators share. Returns the scopes, the flat routes, and the plan.

  A `:shared` target may not be modulated by a `:per-voice` source: the shared
  value is one cell, and a per-voice source has no single value to give it."
  [matrix parameters]
  (let [scopes (parameter-scopes parameters)
        routes (normalize-matrix matrix)]
    (validate-matrix routes (keys scopes))
    (doseq [route routes]
      (when (and (= :shared (get scopes (:to route)))
                 (= :per-voice (get scopes (name* (:from route)))))
        (fail "a shared target cannot be modulated by a per-voice source"
              {:route route})))
    {:scopes scopes :routes routes :plan (matrix-plan routes)}))

;; ---------------------------------------------------------------------------
;; The instrument reducer generator (M3b)
;; ---------------------------------------------------------------------------
;;
;; The matrix is a generator input; the generator returns a *reducer* that closes
;; over it. The instrument state is the instrument's parameter values, as data:
;;
;;     {:shared {name value, ...}          ; the :shared parameters
;;      :voices [{name value, ...}, ...]}  ; the :per-voice parameters, one map
;;                                         ; per voice
;;
;; The reducer reads that state and returns a state whose targets are the base
;; plus their depth-scaled sources, computed in the plan's topological order. It
;; is immutable data in and out, so the host keeps the base and calls the reducer
;; each control step without the modulated values compounding; a separate publish
;; step maps the effective values to the pool's controls.

(defn- read-value
  [state scope name slot]
  (if (= :shared scope)
    (get-in state [:shared name])
    (get-in state [:voices (long slot) name])))

(defn- write-value
  [state scope name slot value]
  (if (= :shared scope)
    (assoc-in state [:shared name] value)
    (assoc-in state [:voices (long slot) name] value)))

(defn- route-delta
  "The depth-scaled source of one route, read from the in-progress `effective`
  state or, for a `:delay`, from `previous` (the earlier effective states, newest
  first)."
  [route scopes effective previous slot]
  (let [source (name* (:from route))
        source-scope (get scopes source)
        source-slot (when (= :per-voice source-scope) slot)
        source-value
        (if (zero? (long (:delay route)))
          (read-value effective source-scope source source-slot)
          (read-value (nth previous (dec (long (:delay route))))
                      source-scope source source-slot))
        ;; An offset biases the *source* before the depth scales it, which is how
        ;; a route expresses "octaves from middle C" or any other zero point.
        source-value (+ (double source-value) (double (or (:offset route) 0.0)))
        depth (:depth route)]
    (if (number? depth)
      (* (double depth) (double source-value))
      (let [depth-name (name* depth)
            depth-scope (get scopes depth-name)]
        (* (double (read-value effective depth-scope depth-name
                               (when (= :per-voice depth-scope) slot)))
           (double source-value))))))

(defn instrument-reducer
  "Return a reducer `(fn [state] state')` that modulates an instrument's
  parameter values according to `matrix`.

  `parameters` maps every name the matrix may reference to its declaration or its
  scope (`:per-voice`, the default, or `:shared`). The matrix is validated and
  scheduled once, here; the returned reducer closes over the plan and never sees
  the matrix.

  `state` is `{:shared {name value} :voices [{name value} ...]}` and the result
  has the same shape, each target in the plan's order set to
  `base + Σ depth × source`. Sources are read from the in-progress result, so an
  instantaneous chain is complete; a `:delay n` route reads its source from `n`
  steps earlier (the reducer keeps the earlier results). A `:shared` target may
  not be modulated by a `:per-voice` source."
  [matrix parameters]
  (let [{:keys [scopes routes plan]} (validate-routes matrix parameters)
        order (:order plan)
        max-delay (long (reduce max 0 (map (comp long :delay) routes)))
        history (atom nil)]
    (fn [state]
      (let [previous (or @history
                         (if (pos? max-delay) (vec (repeat max-delay state)) []))
            voice-count (count (:voices state))
            effective
            (reduce
             (fn [effective target]
               (let [target-scope (get scopes target)
                     slots (if (= :shared target-scope) [nil] (range voice-count))
                     target-routes (get-in plan [:targets target])]
                 (reduce
                  (fn [effective slot]
                    (let [base (double (read-value effective target-scope target slot))
                          delta (reduce (fn [sum route]
                                          (+ sum (route-delta route scopes effective
                                                              previous slot)))
                                        0.0
                                        target-routes)]
                      (write-value effective target-scope target slot (+ base delta))))
                  effective
                  slots)))
             state
             order)]
        (when (pos? max-delay)
          (reset! history (vec (take max-delay (cons effective previous)))))
        effective))))

;; ---------------------------------------------------------------------------
;; The publish step (M3b')
;; ---------------------------------------------------------------------------

(defn- control-positions
  "A map from a control's canonical name to its ABI position in `pool`."
  [pool]
  (let [plan (vec (get (pool/pool-config pool) :control-plan))]
    (into {}
          (map-indexed (fn [position entry] [(name* (:control entry)) (long position)]))
          plan)))

(defn- matrix-names
  "Every name the routes reference: sources, targets, and symbolic depths."
  [routes]
  (into #{}
        (concat (map :from routes)
                (map :to routes)
                (keep (fn [route] (when-not (number? (:depth route))
                                    (name* (:depth route))))
                      routes))))

(defn- position! [positions name]
  (or (get positions name)
      (fail "a modulation name is not a control of the voice"
            {:name name :controls (vec (sort (keys positions)))})))

(declare read-at)

(defn- voice-source-readers
  "One reader per per-voice modulation name, resolved against `pool`.

  A name may be a control of the voice (read from its resolved control array), a
  pool runtime source (N11 — `:velocity`, `:note`, `:frequency`, …), or a
  declared `:per-voice` parameter. A runtime source and a declared parameter that
  is not a control have storage but no ABI position, which is what lets the matrix
  read a source the voice never declares; a *target*, by contrast, must still be a
  control, because the voice has to read what is modulated."
  [pool names positions]
  (mapv (fn [name]
          (cond
            (contains? positions name)
            {:kind :control :position (long (get positions name))}

            (pool/runtime-code name)
            {:kind :runtime :code (long (pool/runtime-code name))}

            (when-let [slot (pool/parameter-slot pool name)]
              (= :per-voice (:scope slot)))
            {:kind :parameter
             :slot (long (:index (pool/parameter-slot pool name)))}

            :else
            (fail "a modulation source is not a control or a parameter of the voice"
                  {:name name :controls (vec (sort (keys positions)))})))
        names))

(defn- read-voice-source
  "Read one resolved source value for voice `slot` through its `reader`."
  ^double [pool slot reader values]
  (case (:kind reader)
    :control (read-at values (:position reader))
    :runtime (pool/runtime-value pool slot (:code reader))
    :parameter
    (aget ^doubles (pool/per-voice-parameter-values pool)
          (+ (* (long slot) (pool/per-voice-parameter-count pool))
             (long (:slot reader))))))

(defn- read-at
  "Read `index` from a real-valued array. The JVM hint keeps `aget` primitive:
  an unhinted `aget` compiles to a reflective `RT.aget`, about 24 KB a call."
  [values index]
  #?(:clj (aget ^doubles values (int index))
     :cljs (aget values index)))

(defn- write-at
  "Write `value` at `index` in a real-valued array. Hinted like `read-at`."
  [values index value]
  #?(:clj (aset ^doubles values (int index) (double value))
     :cljs (aset values index value)))

(defn- fetch
  "The cached `build` result for `pool`, computed once."
  [cache pool build]
  (or (get @cache pool)
      (let [computed (build pool)]
        (swap! cache assoc pool computed)
        computed)))

(defn instrument-state
  "Return `(fn [pool] state)` reading the pool's current values for every name
  `matrix` references, producing the state `instrument-reducer` consumes:
  `{:shared {name value} :voices [{name value} ...]}`.

  A `:shared` name is read from the pool's shared parameter store; a `:per-voice`
  name from the voice's resolved controls. The matrix, the names, and each pool's
  control positions are resolved once, here, not per control step."
  [matrix parameters]
  (let [scopes (parameter-scopes parameters)
        names (matrix-names (normalize-matrix matrix))
        per-voice (vec (filter #(= :per-voice (get scopes %)) names))
        shared (vec (filter #(= :shared (get scopes %)) names))
        cache (atom {})]
    (fn [pool]
      (let [{:keys [readers values]}
            (fetch cache pool
                   (fn [pool]
                     (let [positions (control-positions pool)]
                       {:readers (voice-source-readers pool per-voice positions)
                        :values (pool/make-doubles (pool/control-count pool))})))]
        {:shared (into {} (for [name shared]
                            [name (pool/shared-parameter-value pool name)]))
         :voices (mapv (fn [voice]
                         (pool/read-controls! pool voice values)
                         (into {}
                               (map-indexed
                                (fn [index name]
                                  [name (read-voice-source
                                         pool voice (nth readers index) values)])
                                per-voice)))
                       (range (pool/pool-capacity pool)))}))))

(defn publisher
  "Return `(fn [pool state] ...)` that publishes `state`'s effective values for
  the matrix's targets back to `pool`'s voices.

  Each voice's base controls are read first, so a control that is not a target
  keeps its own value; the target's control is replaced by the reduced value."
  [matrix parameters]
  (let [scopes (parameter-scopes parameters)
        routes (normalize-matrix matrix)
        plan (matrix-plan routes)
        targets (into {} (for [name (:order plan)] [name (get scopes name)]))
        cache (atom {})]
    (fn [pool state]
      (let [{:keys [positions values]}
            (fetch cache pool
                   (fn [pool]
                     {:positions (control-positions pool)
                      :values (pool/make-doubles (pool/control-count pool))}))]
        (dotimes [voice (pool/pool-capacity pool)]
          (pool/read-controls! pool voice values)
          (doseq [[name scope] targets]
            (write-at values (position! positions name)
                      (if (= :shared scope)
                        (get-in state [:shared name])
                        (get-in state [:voices voice name]))))
          (pool/set-voice-controls! pool voice values))
        nil))))

;; ---------------------------------------------------------------------------
;; The host step, over preallocated arrays (M3b/M3b')
;; ---------------------------------------------------------------------------
;;
;; `instrument-reducer` above is the readable statement of the matrix's meaning:
;; immutable state in, immutable state out, in the plan's topological order. It is
;; also this file's *oracle*. What it cannot be is the host path: it allocates a
;; persistent map per target per voice, which is right for a test and wrong for a
;; host that calls it once per control step. `tests/modulation.clj` pins the two
;; against each other, the way the interpreter is the oracle for the targets.
;;
;; `instrument-step` is that host path — the same plan, walked over `double` arrays
;; the step owns, so a step allocates nothing. The state is *linear*: the shared
;; names first, then the per-voice names as one block per voice, because the plan
;; needs a cell index per name and never a map per name. A `:delay n` route reads
;; its source from a ring of the last `max-delay` steps, preallocated too and
;; seeded with the pool's own state the first time the step sees it.

(defn- step-routes
  "One target's routes with every name resolved to a cell index and every depth to
  a number, so a step does only array work.

  A route's `:depth` is `nil` when the depth is symbolic, which is why the two
  depth cells are computed unconditionally: `:depth-per-voice?` and
  `:depth-index` say where to read it."
  [routes shared-index voice-index]
  (vec
   (map (fn [route]
          (let [source (name* (:from route))
                depth (:depth route)
                symbolic (not (number? depth))
                depth-name (when symbolic (name* depth))]
            {:src-per-voice? (contains? voice-index source)
             :src-index (long (get voice-index source (get shared-index source -1)))
             :offset (double (or (:offset route) 0.0))
             :delay (long (or (:delay route) 0))
             :depth (when-not symbolic (double depth))
             :depth-per-voice? (when symbolic (contains? voice-index depth-name))
             :depth-index (when symbolic
                            (long (get voice-index depth-name
                                       (get shared-index depth-name -1))))}))
        routes)))

(defn- seed-step-history!
  "Fill the step's ring with the pool's state, which is what a `:delay n` route
  reads before `n` steps have run — the oracle's `(repeat max-delay state)`."
  [history buf size steps]
  (dotimes [copy steps]
    (dotimes [i size]
      (write-at history (+ (* copy size) i) (read-at buf i)))))

(defn instrument-step
  "Return `(fn [pool] ...)`: the whole per-step host path for `matrix` and
  `parameters`.

  One call reads the pool's current values for every name the matrix references,
  reduces them by the matrix in the plan's order, and publishes the modulated
  targets back to the pool — `instrument-state`, `instrument-reducer`, and
  `publisher` composed, which is what it replaces on the host path.

  It allocates nothing per step. The values live in `double` arrays the step owns
  and sizes to the pool the first time it sees it, so a host may call it once per
  control step on the audio thread. `instrument-reducer` is the same semantics
  over immutable data; keep it for tests and for reading, not for a host.

  Array access is spelled out at each site rather than routed through `read-at`
  and `write-at`, and that is deliberate: those two take their index as an
  `Object`, so every access allocates a box, and at a few hundred accesses a step
  that *is* the whole per-step budget. Reach for the hinted `aget`/`aset` directly
  in anything on the audio path."
  [matrix parameters]
  (let [{:keys [scopes routes plan]} (validate-routes matrix parameters)
        order (vec (:order plan))
        max-delay (long (reduce max 0 (map (comp long :delay) routes)))
        names (matrix-names routes)
        shared-names (vec (filter #(= :shared (get scopes %)) names))
        voice-names (vec (filter #(not= :shared (get scopes %)) names))
        shared-index (zipmap shared-names (range))
        voice-index (zipmap voice-names (range))
        shared-count (long (count shared-names))
        voice-count (long (count voice-names))
        target-count (long (count order))
        targets (mapv (fn [target]
                        (let [shared? (= :shared (get scopes target))]
                          {:name target
                           :per-voice? (not shared?)
                           :index (long (get voice-index target
                                             (get shared-index target -1)))
                           :routes (step-routes (get-in plan [:targets target])
                                                shared-index voice-index)}))
                      order)
        cache (atom {})
        build (fn [pool]
                (let [capacity (long (pool/pool-capacity pool))
                      size (+ shared-count (* voice-count capacity))
                      positions (control-positions pool)
                      shared-positions
                      (mapv (fn [name]
                              (let [slot (pool/parameter-slot pool name)]
                                (when-not (= :shared (:scope slot))
                                  (fail "a :shared modulation name is not a shared parameter"
                                        {:name name :scope (:scope slot)}))
                                (long (:index slot))))
                            shared-names)
                      buf (pool/make-doubles size)
                      history (when (pos? max-delay)
                                (pool/make-doubles (* max-delay size)))
                      ;; One flat reader list per kind, each carrying its cell
                      ;; index in the per-voice block. Three loops with no
                      ;; per-name `case` or `when`: a branch that has to yield a
                      ;; value through a common type boxes the sample it read,
                      ;; and the allocation budget measures exactly that (N11).
                      readers (voice-source-readers pool voice-names positions)
                      by-kind (fn [kind]
                                (vec (keep-indexed
                                      (fn [index reader]
                                        (when (= kind (:kind reader))
                                          (assoc reader :index index)))
                                      readers)))
                      ;; A runtime source has to be read from the pool's own
                      ;; array: a call cannot return a primitive when one of its
                      ;; arguments is a reference, so one read per voice per step
                      ;; through a function would box a double every time (N11).
                      runtime (vec (keep-indexed
                                    (fn [index reader]
                                      (when (= :runtime (:kind reader))
                                        (merge (pool/runtime-reader
                                                pool (:code reader))
                                               {:index index})))
                                    readers))
                      runtime-of-kind (fn [kind]
                                        (vec (filter #(= kind (:kind %))
                                                     runtime)))
                      ctx {:shared-positions shared-positions
                           :per-voice-params (pool/per-voice-parameter-values pool)
                           :pv-count (pool/per-voice-parameter-count pool)
                           :control-readers (by-kind :control)
                           :runtime-double (runtime-of-kind :double)
                           :runtime-long (runtime-of-kind :long)
                           :runtime-gate (runtime-of-kind :gate)
                           :runtime-bend (runtime-of-kind :bend)
                           :parameter-readers (by-kind :parameter)
                           :target-positions (mapv #(position! positions (:name %)) targets)
                           :values (pool/make-doubles (pool/control-count pool))
                           :capacity capacity
                           :size size
                           :buf buf
                           :history history
                           :head (volatile! 0)}]
                  (seed-step-history! history buf size max-delay)
                  ctx))]
    (fn [pool]
      (let [ctx (fetch cache pool build)
            buf (:buf ctx)
            values (:values ctx)
            history (:history ctx)
            head (:head ctx)
            capacity (long (:capacity ctx))
            size (long (:size ctx))
            shared-positions (:shared-positions ctx)
            control-readers (:control-readers ctx)
            control-count (long (count control-readers))
            runtime-double (:runtime-double ctx)
            runtime-double-count (long (count runtime-double))
            runtime-long (:runtime-long ctx)
            runtime-long-count (long (count runtime-long))
            runtime-gate (:runtime-gate ctx)
            runtime-gate-count (long (count runtime-gate))
            runtime-bend (:runtime-bend ctx)
            runtime-bend-count (long (count runtime-bend))
            parameter-readers (:parameter-readers ctx)
            parameter-count (long (count parameter-readers))
            per-voice-params (:per-voice-params ctx)
            pv-count (long (:pv-count ctx))
            target-positions (:target-positions ctx)
            shared-params (pool/shared-parameter-values pool)]
        ;; Read: the pool's current values into this step's own cells.
        (dotimes [i shared-count]
          #?(:clj (aset ^doubles buf (int i)
                        (aget ^doubles shared-params (int (nth shared-positions i))))
             :cljs (aset buf i (aget shared-params (nth shared-positions i)))))
        (dotimes [slot capacity]
          (pool/read-controls! pool slot values)
          ;; Control sources, straight out of the resolved control array.
          (dotimes [i control-count]
            (let [reader (nth control-readers i)]
              #?(:clj (aset ^doubles buf
                            (int (+ shared-count (* slot voice-count)
                                    (long (:index reader))))
                            (aget ^doubles values (int (:position reader))))
                 :cljs (aset buf (+ shared-count (* slot voice-count)
                                    (long (:index reader)))
                             (aget values (:position reader))))))
          ;; A source the voice does not declare is read from the pool's own
          ;; arrays — the same values a `:runtime` control resolves to (N11).
          ;; One flat loop per array shape, so every `aset` is a primitive write:
          ;; a single loop dispatching per name would have to yield one value
          ;; through a common type, and an Object value boxes the index and the
          ;; sample on every read — which is what the allocation budget measures.
          (dotimes [j runtime-double-count]
            (let [reader (nth runtime-double j)
                  ^doubles array (:array reader)]
              #?(:clj (aset ^doubles buf
                            (int (+ shared-count (* slot voice-count)
                                    (long (:index reader))))
                            (aget array slot))
                 :cljs (aset buf (+ shared-count (* slot voice-count)
                                    (long (:index reader)))
                             (aget array slot)))))
          (dotimes [j runtime-long-count]
            (let [reader (nth runtime-long j)
                  ^longs array (:array reader)]
              #?(:clj (aset ^doubles buf
                            (int (+ shared-count (* slot voice-count)
                                    (long (:index reader))))
                            (double (aget array slot)))
                 :cljs (aset buf (+ shared-count (* slot voice-count)
                                    (long (:index reader)))
                             (aget array slot)))))
          (dotimes [j runtime-gate-count]
            (let [reader (nth runtime-gate j)
                  ^longs array (:array reader)
                  active (long (:active reader))]
              #?(:clj (aset ^doubles buf
                            (int (+ shared-count (* slot voice-count)
                                    (long (:index reader))))
                            (if (== active (aget array slot)) 1.0 0.0))
                 :cljs (aset buf (+ shared-count (* slot voice-count)
                                    (long (:index reader)))
                             (if (== active (aget array slot)) 1.0 0.0)))))
          (dotimes [j runtime-bend-count]
            (let [reader (nth runtime-bend j)
                  ^doubles array (:array reader)
                  ^longs channels (:channels reader)
                  cents (double (:range reader))]
              #?(:clj (aset ^doubles buf
                            (int (+ shared-count (* slot voice-count)
                                    (long (:index reader))))
                            (* cents (aget array (aget channels slot))))
                 :cljs (aset buf (+ shared-count (* slot voice-count)
                                    (long (:index reader)))
                             (* cents (aget array (aget channels slot)))))))
          (dotimes [j parameter-count]
            (let [reader (nth parameter-readers j)]
              #?(:clj (aset ^doubles buf
                            (int (+ shared-count (* slot voice-count)
                                    (long (:index reader))))
                            (aget ^doubles per-voice-params
                                  (int (+ (* slot pv-count)
                                          (long (:slot reader))))))
                 :cljs (aset buf (+ shared-count (* slot voice-count)
                                    (long (:index reader)))
                             (aget per-voice-params
                                   (+ (* slot pv-count) (long (:slot reader)))))))))
        ;; Reduce: base + the sum of depth x (source + offset), in plan order.
        (dotimes [index target-count]
          (let [{per-voice? :per-voice?
                 target-index :index
                 target-routes :routes} (nth targets index)
                slots (if per-voice? capacity 1)
                route-count (long (count target-routes))]
            (dotimes [slot slots]
              (let [cell (if per-voice?
                           (+ shared-count (* slot voice-count) (long target-index))
                           (long target-index))]
                (loop [r 0 sum 0.0]
                  (if (< r route-count)
                    (let [{src-per-voice? :src-per-voice?
                           src-index :src-index
                           offset :offset
                           delay :delay
                           flat-depth :depth
                           depth-per-voice? :depth-per-voice?
                           depth-index :depth-index} (nth target-routes r)
                          source-cell (if src-per-voice?
                                        (+ shared-count (* slot voice-count)
                                           (long src-index))
                                        (long src-index))
                          source #?(:clj (if (zero? (long delay))
                                           (aget ^doubles buf (int source-cell))
                                           (let [h (long @head)
                                                 d (long delay)
                                                 at (if (>= (- h d) 0)
                                                      (- h d)
                                                      (+ (- h d) max-delay))]
                                             (aget ^doubles history
                                                   (int (+ (* at size) source-cell)))))
                                    :cljs (if (zero? (long delay))
                                            (aget buf source-cell)
                                            (let [h @head
                                                  d (long delay)
                                                  at (if (>= (- h d) 0)
                                                       (- h d)
                                                       (+ (- h d) max-delay))]
                                              (aget history (+ (* at size) source-cell)))))
                          depth #?(:clj (if flat-depth
                                          (double flat-depth)
                                          (aget ^doubles buf
                                                (int (if depth-per-voice?
                                                       (+ shared-count
                                                          (* slot voice-count)
                                                          (long depth-index))
                                                       (long depth-index)))))
                                   :cljs (if flat-depth
                                           (double flat-depth)
                                           (aget buf (if depth-per-voice?
                                                       (+ shared-count
                                                          (* slot voice-count)
                                                          (long depth-index))
                                                       (long depth-index)))))]
                      (recur (inc r)
                             (+ sum (* depth (+ source (double offset))))))
                    #?(:clj (aset ^doubles buf (int cell)
                                  (+ (aget ^doubles buf (int cell)) sum))
                       :cljs (aset buf cell (+ (aget buf cell) sum)))))))))
        ;; Publish: every target's modulated value, and a shared target goes to
        ;; every voice, which is the order the plan states them in.
        (dotimes [slot capacity]
          (pool/read-controls! pool slot values)
          (dotimes [index target-count]
            (let [{per-voice? :per-voice? target-index :index} (nth targets index)
                  cell (if per-voice?
                         (+ shared-count (* slot voice-count) (long target-index))
                         (long target-index))
                  position (int (nth target-positions index))]
              #?(:clj (aset ^doubles values position (aget ^doubles buf (int cell)))
                 :cljs (aset values position (aget buf cell)))))
          (pool/set-voice-controls! pool slot values))
        ;; The ring holds the *effective* state, which is what a later `:delay`
        ;; route reads; the oldest slot is overwritten and the head advances.
        (when history
          (let [h (long @head)]
            (dotimes [i size]
              #?(:clj (aset ^doubles history (int (+ (* h size) i))
                            (aget ^doubles buf (int i)))
                 :cljs (aset history (+ (* h size) i) (aget buf i))))
            (vreset! head (if (= h (dec max-delay)) 0 (inc h)))))
        nil))))

;; ---------------------------------------------------------------------------
;; The kernel reducer generator (M3c)
;; ---------------------------------------------------------------------------
;;
;; The same plan, emitted as DSP instead of walked over host arrays. The
;; generator returns `(fn [definition] derived-definition)`: the derived
;; definition exposes the voice's controls plus one for every source the voice
;; lacks, computes each target into a fresh `-mod` local in the plan's order,
;; and calls the voice with the target arguments replaced — the language
;; forbids a local shadowing a control, so the substitution happens at the
;; call, not in the body. A `:delay n` route becomes a chain of scalar state
;; slots shifted once per frame (D22), so the derived kernel carries the
;; modulation with no host step at all.

(defn- control-symbol
  "A matrix name as the symbol a DSP definition spells it with."
  [x]
  (graph/normalize-control-name x))

(defn- control-key
  "A matrix name's canonical keyword, for comparing names across spellings."
  [x]
  (keyword (clojure.core/name (graph/normalize-control-name x))))

(defn- definition-parameters
  "A definition's parameter names, as symbols."
  [definition]
  (mapv graph/normalize-control-name (graph/parameter-symbols definition)))

(defn- control-defaults
  "A definition's control defaults, keyed by canonical name. Used to seed a
  delay slot, so the first frames read the source's own value."
  [definition]
  (into {}
        (keep (fn [entry]
                (let [entry (if (map? entry) entry {:name entry})]
                  (when (contains? entry :default)
                    [(control-key (:name entry)) (:default entry)]))))
        (get-in definition [:process :controls])))

(defn- add-controls
  "Append a control for each of `names` to a definition, in its parameters and
  its process controls, materializing the control list when the definition used
  parameter shorthand."
  [definition names]
  (if (empty? names)
    definition
    (let [process (:process definition)
          input? (not (false? (:input process)))
          controls (or (:controls process)
                       (mapv control-symbol
                             (if input? (rest (:params definition))
                                 (:params definition))))
          extra (mapv (fn [name] {:name name}) names)]
      (-> definition
          (update :params into extra)
          (assoc-in [:process :controls] (into (vec controls) extra))))))

(defn- delayed-sources
  "The greatest delay each source is read at, over the routes that read late."
  [routes]
  (reduce (fn [acc route]
            (let [delay (long (:delay route))]
              (if (pos? delay)
                (update acc (:from route) (fnil max 0) delay)
                acc)))
          {}
          routes))

(defn- delay-state-name
  "The state slot holding `source` `level` frames ago."
  [source level]
  (symbol (str (clojure.core/name source) "-z" level)))

(defn- kernel-source-form
  "The form a route reads as its source: a target's `-mod` local, a delay slot,
  or the control itself."
  [route locals]
  (if (pos? (long (:delay route)))
    (delay-state-name (:from route) (long (:delay route)))
    (get locals (:from route) (control-symbol (:from route)))))

(defn- kernel-route-form
  "One route's contribution: `depth x (source + offset)`."
  [route locals]
  (let [source (kernel-source-form route locals)
        source (if (contains? route :offset)
                 (list '+ source (double (:offset route)))
                 source)
        depth (:depth route)]
    (if (number? depth)
      (list '* (double depth) source)
      (list '* (control-symbol depth) source))))

(defn- kernel-target-form
  "A target's modulated value: its base control plus its routes' contributions.

  Folded pairwise, because the language's `+` is binary, not variadic."
  [target routes locals]
  (reduce (fn [form route]
            (list '+ form (kernel-route-form route locals)))
          (control-symbol target)
          routes))

(defn- delay-declarations
  "One scalar state slot per delay level, seeded with the source's default."
  [delays defaults]
  (vec (for [[source max-delay] (sort-by (comp str key) delays)
             level (range 1 (inc (long max-delay)))]
         {:name (delay-state-name source level)
          :type :float
          :init (double (get defaults (control-key source) 0.0))})))

(defn- delay-shifts
  "The per-frame shift register writes: the highest slot takes its predecessor
  and the first takes the source's effective value, so slot `n` holds the value
  `n` frames ago. Descending, so no write clobbers a value still to be read."
  [delays locals]
  (vec (mapcat
        (fn [[source max-delay]]
          (concat
           (for [level (range (long max-delay) 1 -1)]
             (list 'set! (delay-state-name source level)
                   (delay-state-name source (dec level))))
           [(list 'set! (delay-state-name source 1)
                  (get locals source (control-symbol source)))]))
        (sort-by (comp str key) delays))))

(defn kernel-reducer
  "Return a generator `(fn [definition] derived-definition)` that modulates a
  voice's controls according to `matrix`.

  `parameters` names every control the matrix may reference, exactly as
  `instrument-reducer` takes it, so the two generators share one name universe
  and one validation pass.

  The derived definition exposes the voice's controls plus one for every
  *source* it does not already take; computes each target into a fresh `-mod`
  local in the plan's order, reading an earlier target's local so a chain is
  complete; and calls the voice with the target arguments replaced by those
  locals. A *target* must already be a control of the voice — a name the voice
  never reads cannot be modulated, and a typo must not silently add a dead
  control (the instrument generator requires the same).

  A `:delay n` route reads its source from a chain of scalar state slots
  shifted once per frame (D22), which is what makes a feedback loop well
  defined in straight-line DSP."
  [matrix parameters]
  (let [{:keys [routes plan]} (validate-routes matrix parameters)
        order (:order plan)
        targets (set order)
        reads (matrix-names routes)
        delays (delayed-sources routes)]
    (fn [definition]
      (when-not (and (map? definition) (= :function (:dsp/kind definition)))
        (fail "the kernel reducer needs a DSP definition value"
              {:definition definition}))
      (let [params (definition-parameters definition)
            present (set (map control-key params))
            missing (vec (remove present order))
            _ (when (seq missing)
                (fail "a modulation target must be a control of the voice"
                      {:targets (mapv control-key missing)
                       :controls (mapv control-key params)}))
            added (vec (sort-by str
                                (map control-symbol
                                     (remove present (remove targets reads)))))
            locals (into {}
                         (map (fn [target]
                                [target (symbol (str (clojure.core/name target)
                                                     "-mod"))]))
                         order)
            pairs (loop [remaining order
                         seen {}
                         result []]
                    (if-let [target (first remaining)]
                      (recur (rest remaining)
                             (assoc seen target (get locals target))
                             (conj result
                                   (get locals target)
                                   (kernel-target-form
                                    target (get-in plan [:targets target]) seen)))
                      result))
            call (graph/definition-call
                   definition
                   (mapv (fn [param] (get locals (control-key param) param))
                         params))
            shifts (delay-shifts delays locals)
            body (let [call (if (seq shifts)
                              (apply list 'do (concat shifts [call]))
                              call)]
                   (if (seq pairs)
                     (list 'let pairs call)
                     call))
            ;; Derive from the *original* value, not the extended one: the
            ;; derived value records its callee in `:dsp/dependencies`, and the
            ;; call passes the voice's own parameters, so the callee the linker
            ;; resolves must be the original interface, not the wider one.
            extended (add-controls definition added)
            derived (graph/derived-definition
                     definition
                     body
                     {:params (:params extended)
                      :controls (get-in extended [:process :controls])})]
        (-> derived
            (assoc :state (delay-declarations delays (control-defaults definition)))
            (assoc :doc (str "modulation of " (graph/definition-id definition))))))))
