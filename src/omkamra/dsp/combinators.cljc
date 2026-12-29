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

;; `ramp-wrapper` is defined before `value-returning!` so the control helpers
;; read in one block; the forward declaration keeps the compiler happy.
(declare value-returning!)

(defn- control-entry
  "The `voice` process-control map for `control`, or nil.

  A shorthand control is a bare name with no map; a declared one carries its
  `:default` and type. Either is normalized to a map here."
  [voice control]
  (some (fn [entry]
          (when (= control (control-name entry))
            (if (map? entry) entry {:name (control-name entry)})))
        (:controls (:process voice))))

(defn- ramp-wrapper
  "Wrap `voice` so `control` is ramped by `amount` per frame with `mode`
  (`:smooth` or `:slew`), as a pure value combinator.

  The wrapper owns one `<control>-ramped` float state slot, initialised to the
  control's declared default, advanced one step per frame toward the raw control
  by `:next`, and substituted for the control in the call to `voice`. Every
  numeric literal it puts into that form is boxed (`literals/float-literal`), so
  the two worlds build the same value (DSP-T4). The wrapper's name is a function
  of the voice and the control, never a generated one, because `reference-voice`
  is built by both worlds and their canonical IR has to agree (D79)."
  [mode voice control amount]
  (let [combinator (case mode :smooth "smooth" :slew "slew")]
    (value-returning! combinator voice)
    (let [control (control-name control)]
      (when-not (control-index voice control)
        (throw (ex-info "the voice has no such control"
                        {:control control
                         :controls (mapv control-name (graph/parameter-symbols voice))})))
      (when-not (number? amount)
        (throw (ex-info (str combinator " needs a numeric per-frame amount")
                        {:control control :amount amount})))
      (let [state-name (symbol (str (clojure.core/name control) "-ramped"))]
        (when (some #(= state-name (:name %)) (:state voice))
          (throw (ex-info (str combinator " needs a free state name")
                          {:control control :state state-name})))
        (let [params (graph/parameter-symbols voice)
              boxed-amount (literals/float-literal amount)
              ramp-next (case mode
                          :smooth (list '+ state-name
                                        (list '* (list '- control state-name)
                                              boxed-amount))
                          :slew (list '+ state-name
                                      (list 'max
                                            (list 'min (list '- control state-name)
                                                  boxed-amount)
                                            (list '- (literals/float-literal 0.0)
                                                  boxed-amount))))
              args (mapv #(if (= % control) state-name %) params)
              body (graph/definition-call voice args)
              wrapper-name (symbol (str (clojure.core/name (:name voice))
                                        "-" (clojure.core/name mode) "-"
                                        (clojure.core/name control)))]
          (-> (graph/derived-definition voice body {:name wrapper-name})
              (update :state (fnil conj [])
                      {:name state-name
                       :type :float
                       :init (or (:default (control-entry voice control)) 0.0)
                       :next ramp-next})))))))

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

(defn- combined-width
  "The width `(sum inputs)` (or a blend) has, widening scalars.

  A `:float` voice is one lane, so it widens to match a tuple; two *different*
  tuple widths cannot be reconciled and are refused rather than silently mixed."
  [combinator inputs]
  (let [widths (mapv #(or (tuple-width %) 1) inputs)
        tuple-widths (set (remove #{1} widths))]
    (when (> (count tuple-widths) 1)
      (throw (ex-info (str combinator " cannot combine different tuple widths")
                      {:combinator combinator :widths (vec widths)})))
    (reduce max 1 tuple-widths)))

(defn- lane-value
  "Lane `lane` of a call bound to `name`: the call itself for a scalar, its
  `(nth name lane)` for a tuple."
  [name width lane]
  (if (= 1 width) name (list 'nth name lane)))

(defn- sum-body
  "A body summing the `calls` component-wise to `width`:
  bind each call to a local once (so a stateful voice has one call site, D19) and
  add lane by lane."
  [calls widths width]
  (let [locals (mapv (fn [_] (names/fresh "sum-")) (range (count calls)))]
    (list 'let
          (vec (mapcat vector locals calls))
          (if (= 1 width)
            (reduce (fn [left right] (list '+ left right)) locals)
            (mapv (fn [lane]
                    (reduce (fn [left right] (list '+ left right))
                            (mapv (fn [name value-width]
                                    (lane-value name value-width lane))
                                  locals widths)))
                  (range width))))))

(defn smooth
  "Return `voice` wrapped so `control` is one-pole smoothed by `amount` per
  frame.

  `(smooth voice :cutoff 0.01)` is a pure value combinator (N9): it wraps the
  voice in a deterministic definition that carries the `cutoff-ramped` state
  itself, so the ramp is visible to the linker and every target, not a hidden
  key the compiler desugars. The wrapper's body calls the voice with the ramped
  value substituted for `cutoff`, so the raw control stays the target a host
  sets."
  [voice control amount]
  (ramp-wrapper :smooth voice control amount))

(defn slew
  "Return `voice` wrapped so `control` moves by at most `amount` per frame.

  The slew-limited counterpart of `smooth` (N9)."
  [voice control amount]
  (ramp-wrapper :slew voice control amount))

(defn gate-latch
  "Return `voice` wrapped so a call site that has never been gated is skipped.

  `(gate-latch voice)` is the combinator form of a per-call-site gate check. The
  wrapper owns one boolean state slot that *latches* the first time `gate` rises
  above zero and is cleared by a reset; the wrapped voice is evaluated only while
  the latch is set. A slot that has never sounded therefore costs a comparison
  instead of a whole voice's work, while one that has sounded keeps being
  evaluated through its release tail, because closing the gate does not clear the
  latch.

  The latch is per *call site*, not per definition, because it lives in the
  call's state partition (D19) and so is reset with the slot's own state. That is
  what makes a fused `(poly S voice)` cheap when only some of its slots sound:
  `poly` calls the latched voice once per slot, the slots a host has not gated are
  skipped, and the mix is unchanged. `poly` cannot fold this in itself — a shared
  latch would never be clearable per slot.

  `gate` names the control whose crossing of zero opens the latch (default
  `gate`); it must be one of `voice`'s controls."
  ([voice] (gate-latch voice {}))
  ([voice {:keys [gate] :or {gate 'gate}}]
   (when-not (and (map? voice) (= :function (:dsp/kind voice)))
     (throw (ex-info "gate-latch expects a DSP definition value" {:voice voice})))
   (value-returning! 'gate-latch voice)
   (let [gate (control-name gate)
         index (control-index voice gate)]
     (when-not index
       (throw (ex-info "gate-latch needs a gate control to latch on"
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
  "Crossfade the voices `a` and `b` by the literal float `ratio`.

  A `ratio` of `0.0` is all `a`, `1.0` all `b`; the two voices must share the
  same parameters in order. `options` may name the `:curve`: `:linear` (default)
  is `(+ (* (- 1.0 r) a) (* r b))`, and `:equal-power` is
  `(+ (* (sqrt (- 1.0 r)) a) (* (sqrt r) b))` with `r` clamped to `[0.0, 1.0]`.
  A scalar voice widens to match a tuple one lane by lane; a tuple is never
  silently downmixed."
  ([a b ratio] (mix a b ratio nil))
  ([a b ratio options]
   (value-returning! 'mix a)
   (value-returning! 'mix b)
   (when-not (number? ratio)
     (throw (ex-info "mix needs a numeric ratio" {:ratio ratio})))
   (let [params-a (graph/parameter-symbols a)
         params-b (graph/parameter-symbols b)]
     (when-not (= params-a params-b)
       (throw (ex-info "mix needs two voices with the same parameters"
                       {:left (graph/definition-id a)
                        :right (graph/definition-id b)
                        :left-parameters params-a
                        :right-parameters params-b})))
     (let [curve (or (:curve options) :linear)]
       (when-not (contains? #{:linear :equal-power} curve)
         (throw (ex-info "mix needs a known crossfade curve"
                         {:curve curve :curves #{:linear :equal-power}})))
       (let [width-a (or (tuple-width a) 1)
             width-b (or (tuple-width b) 1)]
         (when-not (or (= 1 width-a) (= 1 width-b) (= width-a width-b))
           (throw (ex-info "mix cannot combine different tuple widths"
                           {:left (graph/definition-id a) :left-width width-a
                            :right (graph/definition-id b) :right-width width-b})))
         (let [width (max width-a width-b)
               one (literals/float-literal 1.0)
               zero (literals/float-literal 0.0)
               r (literals/float-literal ratio)
               ;; Fresh, collision-safe locals: a wrapped voice may have a
               ;; parameter named `mix-a` or `sum-1` (N12/D79).
               ratio-name (names/fresh "mix-ratio")
               a-name (names/fresh "mix-a")
               b-name (names/fresh "mix-b")
               weight-a-name (names/fresh "mix-weight-a")
               weight-b-name (names/fresh "mix-weight-b")
               r-ref (if (= curve :equal-power) ratio-name r)
               [weight-a weight-b] (if (= curve :equal-power)
                                     [(list 'sqrt (list '- one r-ref))
                                      (list 'sqrt r-ref)]
                                     [(list '- one r-ref) r-ref])
               bindings (vec (concat [a-name (graph/definition-call a params-a)
                                      b-name (graph/definition-call b params-b)]
                                     (when (= curve :equal-power)
                                       [ratio-name (list 'clamp r zero one)])
                                     [weight-a-name weight-a
                                      weight-b-name weight-b]))
               blended (fn [lane]
                         (list '+ (list '* weight-a-name
                                        (lane-value a-name width-a lane))
                               (list '* weight-b-name
                                     (lane-value b-name width-b lane))))
               body (list 'let bindings
                          (if (= 1 width)
                            (blended nil)
                            (mapv blended (range width))))]
           (-> (graph/derived-definition
                a body
                (cond-> {}
                  (> width 1) (assoc :return-type [:tuple width :float])))
               (update :dsp/dependencies assoc (graph/definition-id b) b))))))))

(defn sum
  "Add a non-empty sequence of voices component-wise.

  Every voice shares one parameter list; a scalar voice is widened `1 -> n` to
  match a tuple one (N11). Unlike `mix`, `sum` applies no ratio: it is pure
  addition."
  [voices]
  (when-not (seq voices)
    (throw (ex-info "sum needs at least one voice" {})))
  (let [voices (vec voices)]
    (run! #(value-returning! 'sum %) voices)
    (let [params (graph/parameter-symbols (first voices))]
      (doseq [voice (rest voices)]
        (when-not (= params (graph/parameter-symbols voice))
          (throw (ex-info "sum needs voices with the same parameters"
                          {:left-parameters params
                           :voice (graph/definition-id voice)
                           :parameters (graph/parameter-symbols voice)}))))
      (if (= 1 (count voices))
        (first voices)
        (let [width (combined-width 'sum voices)
              widths (mapv #(or (tuple-width %) 1) voices)
              body (sum-body (mapv #(graph/definition-call % params) voices)
                             widths width)]
          (-> (graph/derived-definition
               (first voices) body
               (cond-> {}
                 (> width 1) (assoc :return-type [:tuple width :float])))
              (update :dsp/dependencies into
                      (map (juxt graph/definition-id identity) (rest voices)))))))))

(defn mono->stereo
  "Wrap a scalar (`:float`) voice into a `[:tuple 2 :float]` voice returning
  `[s s]`, the call bound once so the voice has one call site."
  [voice]
  (value-returning! 'mono->stereo voice)
  (when (tuple-width voice)
    (throw (ex-info "mono->stereo needs a scalar (:float) voice"
                    {:voice (graph/definition-id voice)
                     :return-type (:return-type voice)})))
  (let [signal (names/fresh "mono-")]
    (graph/derived-definition
     voice
     (list 'let [signal (graph/definition-call voice
                          (graph/parameter-symbols voice))]
           [signal signal])
     {:return-type [:tuple 2 :float]
      :name (symbol (str (clojure.core/name (:name voice)) "-mono-stereo"))})))

(defn stereo->mono
  "Wrap a `[:tuple 2 :float]` voice into a `:float` voice returning
  `(* 0.5 (+ (nth p 0) (nth p 1)))`, the call bound once."
  [voice]
  (value-returning! 'stereo->mono voice)
  (when-not (= 2 (tuple-width voice))
    (throw (ex-info "stereo->mono needs a [:tuple 2 :float] voice"
                    {:voice (graph/definition-id voice)
                     :return-type (:return-type voice)})))
  (let [pair (names/fresh "stereo-")]
    (graph/derived-definition
     voice
     (list 'let [pair (graph/definition-call voice
                        (graph/parameter-symbols voice))]
           (list '* (literals/float-literal 0.5)
                 (list '+ (list 'nth pair 0)
                       (list 'nth pair 1))))
     {:return-type :float
      :name (symbol (str (clojure.core/name (:name voice)) "-stereo-mono"))})))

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
          ;; A binding may be a shorthand keyword or a keyword-keyed map, and
          ;; `poly` reads a binding's axes, so both are folded to the normalized
          ;; shape first (N5).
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
              (when (= :pool (:scope (binding param)))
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
          body (let [width (or (tuple-width voice) 1)]
                 (sum-body calls (repeat count width) width))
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
                                       (if (and (= :frame (:rate b))
                                                (not= :pool (:scope b)))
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
