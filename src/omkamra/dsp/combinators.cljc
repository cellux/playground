(ns omkamra.dsp.combinators
  "Combinators: plain functions that assemble DSP definition *values*.

  A `dsp/defn` or `dsp/fn` captures a definition as data; a combinator takes one
  or more of those values and returns a new one. They are ordinary Clojure, so
  `->`, `reduce`, and `map` compose them, and `dsp/def` names the result (D36).
  The static graph is assembled in Clojure and crosses into the compiler exactly
  once, at `dsp/link` (D38); the primitives they build on are in
  `omkamra.dsp.graph`.

  A combinator that emits a call records the callee in the derived value's
  `:dsp/dependencies`, so the result links even when the callee is an anonymous
  `dsp/fn` (D37). The hand-written equivalent is always the structural oracle."
  (:require [omkamra.dsp.descriptor :as descriptor]
            [omkamra.dsp.graph :as graph]
            [omkamra.dsp.literals :as literals]
            [omkamra.dsp.names :as names]))

;; ---------------------------------------------------------------------------
;; Control names and modes
;; ---------------------------------------------------------------------------

(def ^:private control-name
  "A control's name as a symbol, however it is spelled. See
  `omkamra.dsp.graph/normalize-control-name`."
  graph/normalize-control-name)

(defn- control-index
  "The position of the control named `control` in a definition's parameters."
  [definition control]
  (first (keep-indexed (fn [index param]
                         (when (= control (if (symbol? param) param (:name param)))
                           index))
                       (:params definition))))

(defn- control-with-mode
  "Set `mode` with `amount` on the `control` entry of `voice`'s process controls,
  materializing the control list when the definition used shorthand parameters.

  This writes exactly the metadata `descriptor/normalize` desugars for an inline
  declaration (D27), so the inline and combinator surfaces cannot disagree."
  [voice control mode amount]
  (when-not (and (map? voice) (map? (:process voice))
                 (contains? voice :process))
    (throw (ex-info "a control combinator needs a process definition"
                    {:voice voice})))
  (let [process (:process voice)
        input? (not (false? (:input process)))
        present (or (:controls process)
                    (mapv control-name
                          (if input? (rest (:params voice)) (:params voice))))
        control (control-name control)]
    (when-not (some #(= control (control-name %)) present)
      (throw (ex-info "the voice has no such control"
                      {:control control :controls (mapv control-name present)})))
    (assoc voice :process
           (assoc process
                  :controls
                  (mapv (fn [entry]
                          (if (= control (control-name entry))
                            (assoc (if (map? entry) entry {:name entry}) mode amount)
                            entry))
                        present)))))

(defn- tuple-width
  "The lane count of `voice`'s tuple return type, or nil when it returns a
  scalar (N6). Both the `[:tuple n :float]` shorthand and the canonical map are
  accepted, because a combinator may see a voice before or after the linker."
  [voice]
  (let [return-type (:return-type voice)]
    (cond
      (and (vector? return-type) (= :tuple (first return-type)))
      (second return-type)
      (and (map? return-type) (= :tuple (:type return-type)))
      (:count return-type)
      :else nil)))

(defn- value-returning!
  "Refuse a process-shaped (`:return-type :void`) definition: it writes buffers
  instead of returning a value, so a value combinator has nothing to transform.
  The low-level `with-buffers` surface is not a combinator's input (N6/R7d)."
  [combinator voice]
  (when (= :void (:return-type voice))
    (throw (ex-info (str combinator " needs a value-returning DSP definition")
                    {:combinator combinator
                     :voice (graph/definition-id voice)})))
  voice)

(defn- sum-tuples
  "A body summing the tuple-returning `calls` component-wise: bind each call to a
  fresh local (so `nth` can read its lanes) and add lane by lane. The calls keep
  their own call sites, and therefore their own state partitions (D19)."
  [calls width]
  (let [names (mapv (fn [_] (names/fresh "tuple")) calls)]
    (list 'let
          (vec (mapcat vector names calls))
          (mapv (fn [lane]
                  (reduce (fn [left right] (list '+ left right))
                          (mapv #(list 'nth % lane) names)))
                (range width)))))

(defn- sum-scalars
  "A body summing the scalar-returning `calls`, left to right."
  [calls]
  (reduce (fn [left right] (list '+ left right)) calls))

(defn smooth
  "Return `voice` with `control` one-pole smoothed by `amount` per frame.

  `(smooth voice :cutoff 0.01)` is the combinator form of declaring
  `{:name cutoff :smooth 0.01}` in the voice's controls; both desugar the same
  way (D27), so the surfaces cannot drift. Works on anonymous `dsp/fn` values,
  because it only edits metadata."
  [voice control amount]
  (control-with-mode voice control :smooth amount))

(defn slew
  "Return `voice` with `control` slew limited to `amount` per frame."
  [voice control amount]
  (control-with-mode voice control :slew amount))

(defn guard
  "Return `voice` wrapped so a call site that has never been gated is skipped.

  `(guard voice)` is the combinator form of a per-call-site gate check. The
  wrapper owns one boolean state slot that *latches* the first time `gate` rises
  above zero and is cleared by a reset; the wrapped voice is evaluated only while
  the latch is set. A slot that has never sounded therefore costs a comparison
  instead of a whole voice's work, while one that has sounded keeps being
  evaluated through its release tail, because closing the gate does not clear the
  latch.

  The latch is per *call site*, not per definition, because it lives in the
  call's state partition (D19) and so is reset with the slot's own state. That is
  what makes a fused `(poly S voice)` cheap when only some of its slots sound:
  `poly` calls the guarded voice once per slot, the slots a host has not gated are
  skipped, and the mix is unchanged. `poly` cannot fold this in itself — a shared
  latch would never be clearable per slot.

  `gate` names the control whose crossing of zero opens the latch (default
  `gate`); it must be one of `voice`'s controls."
  ([voice] (guard voice {}))
  ([voice {:keys [gate] :or {gate 'gate}}]
   (when-not (and (map? voice) (= :function (:dsp/kind voice)))
     (throw (ex-info "guard expects a DSP definition value" {:voice voice})))
   (value-returning! 'guard voice)
   (let [gate (control-name gate)
         index (control-index voice gate)]
     (when-not index
       (throw (ex-info "guard needs a gate control to latch on"
                       {:voice (graph/definition-id voice)
                        :gate gate
                        :params (graph/parameter-symbols voice)})))
     (let [params (graph/parameter-symbols voice)
           live (names/fresh "live")
           open (list 'or live (list '> gate (literals/float-literal 0.0)))
           call (graph/definition-call voice params)
           ;; A voice returns a scalar or a tuple, so a closed slot selects a
           ;; value: a tuple of zeros of the voice's width, or zero (N6). There
           ;; is no region to bind and no buffer to write -- a voice that writes
           ;; buffers is the low-level `with-buffers` surface, not a voice.
           width (tuple-width voice)
           else-branch (if width
                         (vec (repeat width (literals/float-literal 0.0)))
                         (literals/float-literal 0.0))
           body (list 'if open call else-branch)]
       (assoc (graph/derived-definition voice body)
              :state [{:name live :type :boolean :init false :next open}])))))

;; ---------------------------------------------------------------------------
;; Replication, summing, chaining, sharing
;; ---------------------------------------------------------------------------

(defn unison
  "Return a voice that sounds `count` detuned copies of `voice`, summed.

  `voice` is a definition value — a `dsp/defn` Var deref, or the result of
  another combinator. `detune` is the total spread in cents, symmetric about the
  original, and `gain` scales each copy (default 1.0). The wrapper keeps no
  state of its own; each copy owns its state per call site (D19).

  The voice must expose a `detune` (cents) control — the pitch-domain convention
  of D35."
  [voice {:keys [count detune gain] :or {count 2 detune 20.0 gain 1.0}}]
  (when-not (and (map? voice) (= :function (:dsp/kind voice)))
    (throw (ex-info "unison expects a DSP definition value" {:voice voice})))
  (value-returning! 'unison voice)
  (let [params (vec (:params voice))
        index (control-index voice 'detune)]
    (when-not index
      (throw (ex-info "unison needs a `detune` (cents) control"
                      {:voice (graph/definition-id voice)
                       :params (graph/parameter-symbols voice)})))
    (let [span (double (max (dec count) 1))
          offsets (mapv (fn [position]
                          (if (= count 1)
                            0.0
                            (/ (* (double detune) (- (* 2.0 (double position)) span)) span)))
                        (range count))
          args (fn [offset]
                 (map-indexed (fn [position param]
                                (if (and (= position index) (not (zero? offset)))
                                  (list '+ param (literals/float-literal offset))
                                  param))
                              params))
          calls (mapv (fn [offset] (graph/definition-call voice (args offset))) offsets)
          width (tuple-width voice)
          gain-literal (literals/float-literal (double gain))
          scale (fn [expr]
                  (if (= 1.0 (double gain))
                    expr
                    (list '* gain-literal expr)))
          ;; A tuple voice is summed component-wise, each copy bound to a local so
          ;; `nth` can read its lanes (N6). A scalar voice is summed directly.
          body
          (if width
            (let [names (mapv (fn [_] (names/fresh "unison")) calls)]
              (list 'let
                    (vec (mapcat vector names calls))
                    (mapv (fn [lane]
                            (scale
                             (reduce (fn [left right] (list '+ left right))
                                     (mapv #(list 'nth % lane) names))))
                          (range width))))
            (scale (reduce (fn [left right] (list '+ left right)) calls)))]
      (-> (graph/derived-definition voice body)
          (assoc :doc (str "unison of " (graph/definition-id voice)))))))

(defn through
  "Return `voice` with its output fed through the module `effect`.

  `effect`'s first parameter is its signal input; the rest are supplied by
  `arguments`, one form each, defaulting to the parameter's own symbol (a
  control of `voice`). The wrapper keeps `voice`'s interface, and the effect's
  state lives in the call site (D19), so the wrapper itself stays stateless."
  ([voice effect]
   (through voice effect nil))
  ([voice effect arguments]
   (value-returning! 'through voice)
   (let [effect-params (vec (rest (graph/parameter-symbols effect)))
         arguments (mapv graph/normalize-control-argument
                         (or arguments effect-params))]
     (when-not (= (count effect-params) (count arguments))
       (throw (ex-info "the effect arguments do not match its parameters"
                       {:effect (graph/definition-id effect)
                        :parameters effect-params
                        :arguments arguments})))
     (-> (graph/derived-definition
          voice
          (apply list (graph/definition-id effect)
                 (graph/definition-call voice (graph/parameter-symbols voice))
                 arguments))
         ;; The effect travels too, so an anonymous `dsp/fn` effect links the
         ;; same way a Var does (D37).
         (update :dsp/dependencies assoc (graph/definition-id effect) effect)))))

(defn mix
  "Sum the voices `a` and `b`, which must share the same parameters in order."
  [a b]
  (value-returning! 'mix a)
  (value-returning! 'mix b)
  (let [params-a (graph/parameter-symbols a)
        params-b (graph/parameter-symbols b)]
    (when-not (= params-a params-b)
      (throw (ex-info "mix needs two voices with the same parameters"
                      {:left (graph/definition-id a)
                       :right (graph/definition-id b)
                       :left-parameters params-a
                       :right-parameters params-b})))
    (let [width-a (tuple-width a)
          width-b (tuple-width b)]
      (when-not (= width-a width-b)
        (throw (ex-info "mix needs two voices of the same width"
                        {:left (graph/definition-id a)
                         :right (graph/definition-id b)
                         :left-width width-a :right-width width-b})))
      (-> (graph/derived-definition
           a
           (let [calls [(graph/definition-call a params-a)
                        (graph/definition-call b params-a)]]
             (if width-a
               (sum-tuples calls width-a)
               (sum-scalars calls))))
          (update :dsp/dependencies assoc (graph/definition-id b) b)))))

(defn sum
  "Sum a non-empty sequence of voices that share one interface."
  [voices]
  (when-not (seq voices)
    (throw (ex-info "sum needs at least one voice" {})))
  (reduce mix voices))

(defn poly
  "Return a fixed-`count` polyphonic voice: `count` independent copies of
  `voice`, summed.

  Controls named in `:per-slot` (default `[:gate :note]`) are expanded per slot
  (`gate_0`, `gate_1`, ...); every other control is **hoisted to the top** and
  shared by all slots, so the interface grows by the per-slot controls only. This
  is the *static* half of polyphony (D38): the slots are fixed when the graph is
  built, so it unrolls into `count` call sites and the host assigns notes to
  them. Variable capacity, stealing, and tails are the pool's job, running
  `count` kernels."
  [voice options]
  (let [{:keys [count per-slot control-bindings]
         :or {per-slot [:gate :note]}}
        (if (map? options) options {:count options})]
    (when-not (and (integer? count) (pos? count))
      (throw (ex-info "poly needs a positive voice count" {:count count})))
    (value-returning! 'poly voice)
    (when-not (false? (:input (:process voice)))
      (throw (ex-info "poly needs a generator voice (`:input false`)"
                      {:voice (graph/definition-id voice)})))
    (let [per-slot (set (map control-name per-slot))
          ;; A binding may be a bare mode keyword or a keyword-keyed map, and
          ;; `poly` reads a binding's `:mode`, so both are folded to the
          ;; normalized shape first (N7).
          control-bindings (descriptor/normalize-control-bindings control-bindings)
          declared-bindings (descriptor/normalize-control-bindings
                             (get-in voice [:options :control-bindings]))
          params (graph/parameter-symbols voice)
          shared (vec (remove per-slot params))
          slot-params (vec (filter per-slot params))
          ;; How each control is bound is a compile-time decision (N7), so `poly`
          ;; needs the caller's `:control-bindings` to expand a per-slot control
          ;; correctly: a lane belongs to the control, so every slot's copy names
          ;; the same base lane and reads it from its own slice (F4).
          declarations (into {}
                             (map (fn [control] [(control-name control) control]))
                             (get-in voice [:process :controls]))
          binding (fn [param]
                    (or (get control-bindings param)
                        (get declared-bindings param)))
          _ (doseq [param slot-params]
              (when (= :shared (:mode (binding param)))
                (throw (ex-info (str "poly cannot expand a shared control per"
                                     " slot: it is one region for the whole"
                                     " process")
                                {:control param :per-slot (vec (sort per-slot))}))))
          declared-control (fn [param name]
                             (if-let [declared (declarations param)]
                               (assoc declared :name name)
                               {:name name}))
          slots (mapv (fn [slot]
                        (mapv (fn [param]
                                (if (per-slot param)
                                  (symbol (str (name param) "_" slot))
                                  param))
                              params))
                      (range count))
          calls (mapv #(graph/definition-call voice %) slots)
          ;; A voice returns a scalar or a tuple, so its copies are summed as
          ;; values: a tuple component-wise, each slot in its own call site (N6),
          ;; a scalar directly.
          body (if-let [width (tuple-width voice)]
                 (sum-tuples calls width)
                 (sum-scalars calls))
          names (vec (concat shared
                             (mapcat (fn [slot]
                                       (mapv #(symbol (str (name %) "_" slot)) slot-params))
                                     (range count))))
          ;; The expanded interface's bindings: a hoisted control keeps its mode,
          ;; and a per-slot copy names the one base lane its control carries and
          ;; the slice its own call site is.
          expanded-bindings
          (into {}
                (concat
                 (keep (fn [param]
                         (when-let [b (binding param)] [param b]))
                       shared)
                 (mapcat (fn [slot]
                           (keep (fn [param]
                                   (when-let [b (binding param)]
                                     (let [name (symbol (str (name param) "_" slot))]
                                       (if (contains? #{:lane :additive-lane} (:mode b))
                                         [name (assoc b
                                                      :lane (or (:lane b) param)
                                                      :slot slot)]
                                         [name b]))))
                                 slot-params))
                         (range count))))]
      (-> (graph/derived-definition
           voice
           body
           {:params names
            :controls (vec (concat (mapv (fn [param] (declared-control param param))
                                         shared)
                                   (mapcat (fn [slot]
                                             (mapv #(declared-control % (symbol (str (name %) "_" slot)))
                                                   slot-params))
                                           (range count))))})
          (assoc-in [:options :control-bindings] expanded-bindings)))))

(defn share
  "Return `voice` with its output evaluated once and bound to a fresh local;
  `build` — a function of that local — supplies the body.

  This is the combinator form of `let`. Use it when several consumers read one
  stateful output: a second textual copy of the call is a second call site and
  therefore a second state instance (D19). The signal is unchanged; the state and
  the code are not duplicated."
  [voice build]
  (let [shared (names/fresh "shared")]
    (graph/derived-definition
     voice
     (list 'let [shared (graph/definition-call voice (graph/parameter-symbols voice))]
           (build shared)))))
