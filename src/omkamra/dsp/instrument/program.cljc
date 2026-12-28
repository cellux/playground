(ns omkamra.dsp.instrument.program
  "Lower an `omkamra.dsp.instrument` value to a **program**, and run it.

  The Clojure instrument states voices, polyphony, and a post-mix chain; this
  namespace decides what that becomes. The first lowering folds the effect chain
  into **one** bus definition of the pool's channel width (N2), compiles it to
  one kernel instance, and reuses the P10 voice machinery (`synth-bundle`) for
  the pool. A *program* is data plus artifacts, so the same value can be lowered
  differently later — an unrolled poly kernel, a fused instrument kernel —
  without touching the source layer.

  The post-mix chain and its lowering are portable: `bus-input`/`stereo-bus-input`
  and the chain's stages are captured with the same `dsp/defn` macro on both
  sides, and the chain is folded through the portable `omkamra.dsp.graph`
  primitives, so a browser lowers the same definition the JVM does. What differs
  is where the kernels come from — the JVM builds them from the compiled
  artifacts, a browser from the served bundle (see `default-voice-kernel`).

  **The live host** holds only primitive arrays and the pool API, and drives the
  bus through a **bus kernel**, so it runs wherever a voice `Kernel` and a bus
  kernel are, on the JVM or in the browser."
  (:require [omkamra.dsp :as dsp]
            [omkamra.dsp.graph :as graph]
            [omkamra.dsp.render-target :as render-target]
            [omkamra.dsp.instrument :as instrument]
            [omkamra.dsp.kernels.mixing :as mixing]
            [omkamra.dsp.synth.bundle :as bundle]
            [omkamra.dsp.synth.pool :as pool]
            #?(:clj [omkamra.dsp.hosts.jvm :as hosts]))
  ;; `dsp/defn` is a macro: the JVM and the ClojureScript runtime share the
  ;; `omkamra.dsp` name, so ClojureScript names the `.clj` side separately.
  #?(:cljs (:require-macros [omkamra.dsp :as dsp])))

;; ---------------------------------------------------------------------
;; The post-mix chain, lowered (captured with `dsp/defn` on both sides)
;; ---------------------------------------------------------------------

(dsp/defn bus-input
  "The identity mono processor a post-mix chain starts from: the summed
  voices, one output channel's worth."
  [sample]
  {:process {:controls []}}
  sample)

(dsp/defn stereo-bus-input
  "The identity stereo processor a post-mix chain starts from: the summed
  voices, a frame of two channels (N2).

  A stereo chain carries its signal as a `[:tuple 2 :float]`, so the root is a
  tuple in and a tuple out. `(nth frame i)` on a tuple parameter is the lane
  itself (D13), so rebuilding the tuple here is a plain two-field copy."
  {:params [{:name frame :type [:tuple 2 :float]}]
   :return-type [:tuple 2 :float]
   :process {:controls []}}
  [(nth frame 0) (nth frame 1)])

;; A definition value's `:params` are source forms: a bare symbol, or a
;; declaration map carrying the `:type`. A tuple type travels as the
;; `[:tuple n :float]` shorthand until `normalize` canonicalizes it, so both
;; spellings have to read the same width here.

(defn- param-name
  "A parameter's name, whether it is spelled as a bare symbol or as a map."
  [param]
  (if (symbol? param) param (:name param)))

(defn- param-type
  "A parameter's declared type; a bare symbol means `:float`."
  [param]
  (if (symbol? param) :float (:type param)))

(defn- tuple-count
  "The element count a declared type denotes when it is a tuple, else nil."
  [type]
  (cond
    (and (vector? type) (= :tuple (first type))) (long (second type))
    (and (map? type) (= :tuple (:type type))) (long (:count type))
    :else nil))

(defn- channel-width
  "The channel width a value type denotes, or nil when it is neither a scalar
  nor a tuple (a record-returning module is not a post-mix processor)."
  [type]
  (when (or (= :float type) (tuple-count type))
    (or (tuple-count type) 1)))

(defn- signal-width
  "The channel width a processor's signal input has (its first parameter)."
  [definition]
  (or (channel-width (param-type (first (:params definition)))) 1))

(defn- control-declarations
  "A processor's control declarations, keyed by name.

  A `:process` declares a control's `:smooth` / `:slew` value and its
  `:default`, and a derived interface has to carry those across or a post-mix
  control silently loses them. How a control is *bound* is not a declaration:
  it travels as `:control-bindings` (N7)."
  [processor]
  (into {}
        (keep (fn [control]
                (when (map? control)
                  [(:name control) (select-keys control [:smooth :slew :default])])))
        (get-in processor [:process :controls])))

(defn- chain-effect
  "Wrap processor `bus` in processor `effect`, extending the interface with
  the effect's controls.

  This is `comb/through` for a *processor*: `bus`'s first parameter is its
  signal input, kept at the front, and the effect's controls (the symbols in
  `arguments`) are appended. The body is `(effect (bus …) arguments…)`.

  `bus` and `effect` may each be mono or multi-channel, and the widths have to
  agree where they meet (N2). A multi-channel `bus` fed a **mono** effect is
  *lifted*: the frame is bound once and the effect applied to every lane, so
  each channel keeps an independent call-site state partition. A multi-channel
  effect takes the frame tuple directly, which is what makes cross-channel
  processing possible.

  Each control keeps the declaration it was written with, whether it came
  from the accumulated bus or from the effect just wrapped. The declaration
  has to reach the *entry* process: the derived body calls the effect, and
  the effect evaluates its own controls, but the region a lane or a shared
  control is read from belongs to the entry, so this is where the compiler
  looks for it."
  [bus effect arguments]
  (let [bus-params (:params bus)
        bus-names (mapv param-name bus-params)
        ;; What the next stage meets is the *previous* stage's **output**
        ;; width, not its input port. `derived-definition` keeps the root's
        ;; `:params`, so a mono-to-stereo stage still lists one `:float` input
        ;; after widening its `:return-type`; reading the input width there would
        ;; make a following stage meet a one-channel chain that renders two
        ;; (N2).
        bus-output (long (or (channel-width (:return-type bus))
                             (signal-width bus)))
        effect-params (vec (rest (graph/parameter-symbols effect)))
        effect-in (signal-width effect)
        effect-out (channel-width (:return-type effect))
        ;; The source layer normalizes already; this keeps a hand-built value
        ;; honest too, and it is idempotent.
        arguments (mapv graph/normalize-control-argument arguments)]
    (when (empty? bus-params)
      (throw (ex-info "a post-mix chain needs a signal input"
                      {:dsp/error :invalid-definition :bus bus})))
    (when-not (= (count effect-params) (count arguments))
      (throw (ex-info "a post-mix effect's arguments do not match its parameters"
                      {:dsp/error :invalid-definition
                       :effect (graph/definition-id effect)
                       :parameters effect-params
                       :arguments arguments})))
    (when-not effect-out
      (throw (ex-info (str "a post-mix effect must return a :float or a tuple;"
                           " a record-returning module is not a processor")
                      {:dsp/error :invalid-definition
                       :effect (graph/definition-id effect)
                       :return-type (:return-type effect)})))
    (when-not (or (= effect-in bus-output) (= 1 effect-in))
      (throw (ex-info "a post-mix effect's input width does not match the chain"
                      {:dsp/error :invalid-definition
                       :effect (graph/definition-id effect)
                       :expected bus-output
                       :actual effect-in})))
    (let [lift? (and (> bus-output 1) (= 1 effect-in))]
      ;; A lifted mono *and* stereo out would make a tuple of tuples, which the
      ;; language has no value for: a widening effect is placed on a mono chain,
      ;; not lifted onto a multi-channel one (N2).
      (when (and lift? (not= 1 effect-out))
        (throw (ex-info (str "a multi-channel chain can only lift a mono effect;"
                             " place a widening effect on a mono chain instead")
                        {:dsp/error :invalid-definition
                         :effect (graph/definition-id effect)
                         :width bus-output
                         :return-width effect-out})))
      (let [;; A lifted stage keeps the chain's width (one lane per channel); a
          ;; direct stage takes the effect's output width.
            chain-width (if lift? bus-output effect-out)
            ;; A newly introduced control is an ordinary `:float` parameter, so
            ;; it joins by name; the bus's own declarations (the signal's tuple
            ;; type, above all) are carried as they were written.
            added (vec (remove (set bus-names) (filter symbol? arguments)))
            params (into bus-params added)
            signal (graph/definition-call bus bus-names)
          ;; A lifted stage binds the frame once and calls the mono effect per
          ;; lane. Two calls are two call sites, so the effect keeps one state
          ;; partition per channel (D12); a direct stage hands the frame tuple to
          ;; the effect, which is what makes a cross-channel effect cross.
            body (if lift?
                   (let [lanes (mapv #(symbol (str "lane$" %)) (range bus-output))]
                     (list 'let
                           (vector lanes signal)
                           (vec (for [lane lanes]
                                  (apply list (graph/definition-id effect)
                                         lane arguments)))))
                   (apply list (graph/definition-id effect) signal arguments))
          ;; The effect's declaration wins for a name it introduces; the
          ;; bus's stands for a control an earlier stage contributed. The
          ;; effect names its controls by its own *parameters*, while the
          ;; chain names them by the arguments, so the two are paired
          ;; positionally.
            effect-declarations (control-declarations effect)
            argument-declarations
            (into {}
                  (keep (fn [[parameter argument]]
                          (when (symbol? argument)
                            [(graph/normalize-control-name argument)
                             (get effect-declarations parameter)]))
                        (map vector effect-params arguments)))
            declarations (merge (control-declarations bus)
                                argument-declarations)
          ;; How a control is bound travels the same way, keyed by the *argument*
          ;; name the chain uses rather than the effect's own parameter (N7): the
          ;; effect says how its `amount` is bound, and the chain's `post-amount`
          ;; is that same control under the name the instrument knows.
            effect-bindings (get-in effect [:options :control-bindings])
            argument-bindings
            (into {}
                  (keep (fn [[parameter argument]]
                          (when (symbol? argument)
                            (when-let [binding (get effect-bindings parameter)]
                              [(graph/normalize-control-name argument) binding])))
                        (map vector effect-params arguments)))
            control-bindings (merge (get-in bus [:options :control-bindings])
                                    argument-bindings)]
        (-> (graph/derived-definition
             bus
             body
             {:params params
              :controls (mapv (fn [name] (merge (get declarations name)
                                                {:name name}))
                              (vec (rest (mapv param-name params))))})
          ;; The chain's width is the stage's output width; the *input* width is
          ;; the root's, which `derived-definition` carried over.
            (assoc :return-type (if (= 1 chain-width)
                                  :float
                                  [:tuple chain-width :float]))
            (assoc-in [:options :control-bindings] control-bindings)
          ;; The derived body calls the effect by id, so the effect is as much a
          ;; dependency as the bus it wraps. Carrying it (and, through
          ;; `carried-definitions`, the effect's own dependencies) is what lets a
          ;; browser link the folded chain without a library registry (N1/R6d).
            (update :dsp/dependencies assoc (graph/definition-id effect) effect))))))

(defn- pool-channels
  "The pool's output width for an instrument value: its declared `:channels`, or
  else the width its voice definition returns."
  [value]
  (let [description (instrument/description value)
        definition (get-in description [:voice :definition])
        definition #?(:clj (if (var? definition) (deref definition) definition)
                      :cljs definition)]
    (long (or (:channels description)
              (when (map? definition)
                (channel-width (:return-type definition)))
              1))))

(defn lower-bus
  "Fold the instrument's post-mix chain into **one** processor definition of the
  pool's channel width, or nil when there is no chain (N2).

  `channels` is the pool's output width, which is the chain's input width: a mono
  pool starts from `bus-input`, a stereo one from `stereo-bus-input`. The chain's
  *output* width is whatever the last stage produces, so a mono pool through a
  mono-to-stereo effect ends at two channels. One definition means one bus
  instance at run time, so a cross-channel effect is possible at all.

  The one-argument arity reads the width off the instrument: a description's
  explicit `:channels` when it has one, otherwise its voice definition's return
  width. A caller that already knows the width -- `compile-instrument`, from the
  compiled runtime -- passes it directly."
  ([value] (lower-bus value (pool-channels value)))
  ([value channels]
   (let [effects (instrument/effects value)
         root (if (<= (long channels) 1) bus-input stereo-bus-input)]
     (when (seq effects)
       (reduce (fn [bus {:keys [effect arguments]}]
                 (chain-effect bus effect arguments))
               root
               effects)))))

;; -------------------------------------------------------------------
;; Lowering to a program
;; -------------------------------------------------------------------

(defn- bus-definitions
  "The definitions a lowered chain reaches by name.

  `bus-input` (or its stereo twin) is the chain's identity root, and a folded
  chain calls it by its qualified id. A JVM linker resolves it through the
  namespace it was defined in, but ClojureScript has no runtime namespace
  resolution, so it is supplied here. Supplying it on the JVM too is harmless: a
  supplied definition is the same descriptor the linker would have found."
  []
  {(graph/definition-id bus-input) bus-input
   (graph/definition-id stereo-bus-input) stereo-bus-input})

(defn compile-instrument
  "Lower an instrument value to a program.

  The program is `{:dsp/kind :program, :bundle …, :bus …, :bus-channels …,
  :routes …}`: the voice bundle from `synth-bundle` (artifact + runtime
  configuration) plus the compiled bus (or nil), at one target and precision.
  The bus's own width follows from what the chain returns, so it is read back
  from the artifact rather than tracked beside it.

  `:target` is required — a portable namespace must not name a world it is not
  running in — so `synth-bundle` refuses a missing one. A JVM caller can name
  `omkamra.dsp.hosts.jvm/compile-instrument`, which defaults it to `:jvm`."
  ([value] (compile-instrument value {}))
  ([value compile-options]
   (let [compile-options (or compile-options {})
         description (instrument/description value)
         bundle (bundle/synth-bundle description compile-options)
         target (:target (:artifact bundle))
         precision (get-in bundle [:artifact :physical-type :precision])
         ;; The pool's width is the chain's input width (N2).
         channels (long (:channels (:runtime bundle)))
         bus (lower-bus value channels)
         bus-artifact (when bus
                        (dsp/compile bus
                                     (cond-> {:target target
                                              :precision precision
                                              :entry :process
                                              :definitions (bus-definitions)}
                                       (:definitions compile-options)
                                       (update :definitions merge
                                               (:definitions compile-options)))))]
     {:dsp/kind :program
      :id (:id description)
      :target target
      :bundle bundle
      :bus bus-artifact
      :bus-channels (when bus-artifact
                      (long (get-in bus-artifact [:abi :channels :count] 1)))
      :effects (instrument/effects value)
      :routes (:routes value)})))

(defn bus-channels
  "The post-mix chain's output channel count, or the pool's when there is no
  chain. This is the width of the buffer `render!` is handed."
  [program]
  (or (:bus-channels program)
      (long (:channels (:runtime (:bundle program))))))

(defn definition-channels
  "The channel width a *lowered* post-mix definition returns.

  The compiler infers a process's output width from this, so a harness that
  compiles the same folded definition elsewhere has to name it too, or the two
  compiles would differ only in their options."
  [definition]
  (long (or (channel-width (:return-type definition)) 1)))

;; ---------------------------------------------------------------------------
;; The live instrument
;; ---------------------------------------------------------------------------

;; A live instrument is a *thing*, not a bag of keys: a host asks what it is
;; with `render-target/render-target?`, and the sequencing layer drives it
;; through the protocol (N3). It is still a map -- `(:pool instrument)` and
;; `(assoc instrument :step ...)` work, and a record merged with a host map
;; stays a record -- but a routing table and a live instrument are no longer
;; told apart by `map?`.
(defrecord LiveInstrument
           [program pool channels bus bus-output-channels bus-kernel pool-scratch
            bus-containment bus-lane-names bus-control-names bus-control-values
            bus-control-index bus-shared bus-shared-names bus-shared-index containment
            f64? sample-rate])

(defn- counter-array
  "An array of integer cells: a JVM `long[]`, a ClojureScript `Float64Array`.

  `length-or-values` is a length or a collection of initial values, as
  `long-array` itself takes. ClojureScript's `long-array` is an untyped JS array,
  so the reader conditional is what makes the element type explicit -- the same
  one `omkamra.dsp.event`, `omkamra.dsp.schedule`, and `synth.pool` use (N2)."
  [length-or-values]
  #?(:clj (long-array length-or-values)
     :cljs (let [length (if (number? length-or-values)
                          length-or-values
                          (count length-or-values))
                 array (js/Float64Array. length)]
             (when-not (number? length-or-values)
               (dotimes [index length]
                 (aset array index (nth length-or-values index))))
             array)))

(defn- shared-parameter-index
  "The index of each shared parameter, by name, for binding a post-mix control."
  [runtime]
  (into {}
        (map-indexed (fn [index parameter]
                       [(name parameter) (long index)]))
        (:shared-parameters runtime)))

(defn- bus-shared-index
  "Per bus control, the index of the `:shared` parameter it reads.

  A post-mix control binds to the parameter of the same name. The chain is
  instrument-level, so only a `:shared` parameter may drive it; a control with no
  such parameter is refused. A *scalar* control and a `:shared` one bind the same
  way: the difference is only where the kernel reads the value from."
  [runtime abi-controls]
  (let [by-name (shared-parameter-index runtime)]
    (mapv (fn [control]
            (let [control-name (name (:name control))]
              (if-let [index (get by-name control-name)]
                (long index)
                (throw (ex-info "a post-mix control has no shared parameter"
                                {:control control-name
                                 :parameters (vec (sort (keys by-name)))})))))
          abi-controls)))

(defn- publish-bus-shared!
  "Broadcast every `:shared` post-mix control's parameter across its slice.

  A `:shared` control is read one float per frame, so its parameter's current
  value sits in every frame of the slice — the same broadcast a voice's shared
  region gets (M5) — and a scalar control binds the same way. The region belongs
  to the instrument, so writing it once reaches the chain's one instance. Runs
  when the instrument is built and when a parameter is set, off the audio path."
  [live]
  (when-let [bus-kernel (:bus-kernel live)]
    (when-let [^longs indices (:bus-shared-index live)]
      (let [^doubles shared (:bus-shared live)
            names (:bus-shared-names live)]
        (dotimes [position (alength indices)]
          ((:write-shared! bus-kernel)
           (name (nth names position))
           (aget shared (aget indices position)))))))
  nil)

(defn- refresh-bus-values!
  "Re-read every positional bus control from its shared parameter.

  A post-mix control is bound to the `:shared` parameter of the same name, and
  the bus kernel maps the vector this fills into whatever its target needs on
  the next render. Runs when a parameter is set, off the audio path."
  [live]
  (when-let [^longs indices (:bus-control-index live)]
    (let [^doubles shared (:bus-shared live)
          ^doubles values (:bus-control-values live)]
      (dotimes [position (alength indices)]
        (aset values position (aget shared (aget indices position))))))
  (publish-bus-shared! live)
  nil)

(defn- default-voice-kernel
  "The voice `Kernel` for a program's artifact in this world.

  The JVM builds it from the compiled artifact and the runtime's fusion policy.
  A browser host has no compiler-side assembler here, so it passes `:kernel`
  built from the served bundle."
  [bundle options]
  #?(:clj
     (hosts/host-kernel (:artifact bundle)
                        {:containment (get options :containment
                                           (get bundle :containment :reset))
                         :fusion (:fusion (:runtime bundle))})
     :cljs
     (throw (ex-info "an instrument pool needs an explicit :kernel in this world"
                     {:description (:id (:description bundle))
                      :options (vec (sort (keys options)))}))))

(defn- default-bus-kernel
  "The bus kernel for a program's compiled bus in this world.

  The JVM builds it from the bus artifact. A browser host passes `:bus-kernel`
  built from the served bundle's bus artifact."
  [bus]
  #?(:clj (hosts/bus-kernel bus)
     :cljs (throw (ex-info (str "an instrument pool needs an explicit"
                                " :bus-kernel in this world")
                           {:target (:target bus) :entry (:entry bus)}))))

(defn instrument-pool
  "Build the live instrument from a program: the voice pool plus **one**
  multi-channel bus instance (N2).

  `:kernel` and `:bus-kernel` are the host's voice `Kernel` and bus kernel. The
  JVM builds them from the program's artifacts when they are not supplied; a
  browser host passes the ones it built from the served bundle. `:containment`
  selects the voice pool's non-finite policy, as in `hosts/compile-synth`.

  The pool renders into a scratch buffer of its own width and the single bus
  instance reads that scratch and writes the caller's output — a different width
  when the chain is mono-to-stereo, the same one otherwise. There is no bus at
  all when the chain is empty, so the pool renders straight into the output.

  One instance is what makes a cross-channel effect possible: two instances would
  each see one channel and could never mix them."
  ([program] (instrument-pool program {}))
  ([program {:keys [kernel bus-kernel] :as options}]
   (let [bundle (:bundle program)
         runtime (:runtime bundle)
         ;; Fusion is a property of the compiled voice, so it travels in the
         ;; runtime the bundle already carries (F1). Without this the pool builds
         ;; a plain kernel over a fused artifact, which throws at the first
         ;; note-on; a process-shaped voice is still refused earlier, by `poly`.
         voice-kernel (or kernel (default-voice-kernel bundle options))
         live-pool (pool/voice-pool runtime voice-kernel)
         shared (pool/shared-parameter-values live-pool)
         channels (long (:channels runtime))
         max-block-frames (long (:max-block-frames runtime))
         ;; The artifact is authoritative; a program a browser rebuilt from a
         ;; served bundle carries the precision in its runtime config instead
         ;; (N3), and both name the same element type.
         f64? (= :f64 (or (get-in bundle [:artifact :physical-type :precision])
                          (:precision runtime)))
         bus (:bus program)
         bus-kernel (or bus-kernel (when bus (default-bus-kernel bus)))
         abi-controls (if bus (vec (get-in bus [:abi :controls])) [])
         control-names (mapv :name abi-controls)
         ;; A block-rate control is bound to the `:shared` parameter of the same
         ;; name; the chain is instrument-level, so a control no parameter drives
         ;; is refused here.
         control-index (when bus
                         (counter-array (bus-shared-index runtime abi-controls)))
         control-values (double-array (count abi-controls))
         ;; The chain's own regions are its lanes and its `:shared` controls —
         ;; neither is in the positional list — and both bind by name too. The
         ;; region belongs to the instrument, so the bus kernel owns it and the
         ;; one instance reads it (M4c/M5).
         bus-lanes (if bus (vec (get-in bus [:abi :lanes])) [])
         bus-shared (if bus (vec (get-in bus [:abi :shared])) [])
         shared-index (when (seq bus-shared)
                        (counter-array (bus-shared-index runtime bus-shared)))
         bus-output-channels (long (or (:bus-channels program) channels))
         bus-instance (when bus ((:create-bus bus-kernel)))]
     ;; A positional bus control's initial value is its shared parameter's
     ;; default.
     (when bus
       (dotimes [position (count abi-controls)]
         (aset control-values position
               (aget ^doubles shared (aget ^longs control-index position)))))
     (let [live (map->LiveInstrument
                 {:program program
                  :pool live-pool
                  :channels channels
                  :bus bus-instance
                  :bus-output-channels bus-output-channels
                  :bus-kernel bus-kernel
                 ;; The pool's block, at the pool's own width; the bus reads it
                 ;; and writes the (possibly wider) output (N2). A chain that
                 ;; keeps the width still needs it: the bus may not alias its
                 ;; input and output.
                  :pool-scratch (when bus
                                  (mixing/scratch-buffer f64? channels
                                                         max-block-frames))
                 ;; The non-finite policy is applied once for the whole bus, so
                 ;; one counter, not one per channel (N2).
                  :bus-containment (counter-array 1)
                  :bus-lane-names (mapv :name bus-lanes)
                  :bus-control-names control-names
                  :bus-control-values control-values
                  :bus-control-index control-index
                  :bus-shared shared
                  :bus-shared-names (mapv :name bus-shared)
                  :bus-shared-index shared-index
                 ;; The bus containment reads the same policy the voice pool
                 ;; does; without it a runaway post-mix chain (a delay whose
                 ;; feedback has gone non-finite) reaches the host output. An
                 ;; explicit option wins, then the policy the bundle was compiled
                 ;; with (`:containment` travels in the compiled bundle), then
                 ;; the default -- so a browser host that takes no options map
                 ;; still honours the compiled policy (2.3, 1.3).
                  :containment (get options :containment
                                    (get bundle :containment :reset))
                  :f64? f64?
                  :sample-rate 48000.0})]
       ;; The regions are seeded from the shared parameters' defaults before the
       ;; first render, exactly as the positional controls are.
       (refresh-bus-values! live)
       live))))

(defn pool-of
  "The voice pool, for a host that publishes its own control values."
  [live]
  (:pool live))

(defn set-bus-lane!
  "Set a per-frame curve for one of the post-mix chain's lanes.

  `lane` names a control the compiled chain binds to a lane (a stage's control a
  `:control-bindings` option gave a per-frame mode), and `values` is one float
  per frame, however
  the host spells it. The region belongs to the *instrument*, not to a channel:
  the chain is one multi-channel processor, so its single instance reads the same
  curve — the pool's shared lane, one level up (M4c/M5).

  Takes effect on the next `render!`."
  [live lane values]
  (let [names (:bus-lane-names live)]
    (when (empty? names)
      (throw (ex-info "the post-mix chain declares no lanes" {:lanes []})))
    ;; Validate the name here so a typo fails as a `set-bus-lane!` error naming
    ;; the declared lanes, rather than deeper in the kernel (CURRENT_STATUS bug
    ;; 12).
    (when-not (some #(= (clojure.core/name lane) (clojure.core/name %)) names)
      (throw (ex-info "the post-mix chain declares no such lane"
                      {:lane lane :lanes (vec names)}))))
  ((:write-lane! (:bus-kernel live)) lane values)
  nil)

(defn set-parameter!
  "Set a `:shared` parameter. Every sounding voice and the post-mix bus follow
  it; takes effect on the next `render!`."
  [live name value]
  (pool/set-parameter! (:pool live) name value)
  (refresh-bus-values! live)
  nil)

(defn set-voice-parameter!
  "Set a `:per-voice` parameter for voice `index`. Takes effect on that voice's
  next render."
  [live index name value]
  (pool/set-voice-parameter! (:pool live) index name value))

(defn parameter-value
  "The current value of a `:shared` parameter."
  [live name]
  (pool/parameter-value (:pool live) name))

(defn set-bus-control!
  "Set a global post-mix control by name. It is a `:shared` parameter, so the
  voices read the same value. Takes effect on the next `render!`."
  [live control value]
  ;; A post-mix control can be positional or land in the shared region; accept
  ;; both, so a `:shared` bus control is no longer refused (CURRENT_STATUS bug
  ;; 12).
  (let [names (:bus-control-names live)
        shared (:bus-shared-names live)
        known? (some (fn [name]
                       (= (clojure.core/name control) (clojure.core/name name)))
                     (concat names shared))]
    (when-not known?
      (throw (ex-info "the post-mix chain has no such control"
                      {:control control :controls (into (vec names) shared)})))
    (set-parameter! live (keyword (clojure.core/name control)) value)))

(defn- contain-bus!
  "Apply the instrument's non-finite policy to the whole rendered bus, in place.

  The voice pool contains a runaway voice by resetting it. The post-mix chain
  owns feedback state the pool has no view of, so `:reset` zeroes every channel,
  re-seeds the one bus instance, and counts the block; `:sanitize` contains each
  sample; `:off` skips the scan entirely, as it does for a voice (D39).

  One instance means one decision: a non-finite sample on *any* channel resets
  the bus as a whole, so the other channels' state cannot keep a poison the bad
  channel handed it through a cross-channel effect (N2)."
  [live output frames]
  (let [f64? (:f64? live)
        channels (long (:bus-output-channels live))
        channel-buffer (fn [channel] (mixing/channel-of channels output channel))]
    (case (:containment live)
      :off nil
      :sanitize (dotimes [channel channels]
                  (mixing/contain-channel! f64? (channel-buffer channel)
                                           frames))
      :reset (let [non-finite?
                   (loop [channel 0]
                     (cond
                       (>= channel channels) false
                       (mixing/non-finite-channel? f64? (channel-buffer channel)
                                                   frames) true
                       :else (recur (inc channel))))]
               (when non-finite?
                 (dotimes [channel channels]
                   (mixing/silence-channel! f64? (channel-buffer channel)
                                            frames))
                 ((:reset-bus! (:bus-kernel live)) (:bus live))
                 (let [^longs counter (:bus-containment live)]
                   (aset counter 0 (unchecked-inc (aget counter 0))))))
      nil)))

(defn- run-bus!
  "Run the bus instance over the pool's scratch block into `output`.

  The bus kernel owns the target's representation — the JVM's physical control
  arrays, a Wasm instance's memory, the interpreter's state — so this is one call
  in every host, handed the chain's control vector and the regions the kernel
  keeps. The input and output widths are independent (N2)."
  [live input output frames sample-rate]
  ((:run-bus! (:bus-kernel live)) (:bus live) input output frames sample-rate
                                  (:bus-control-values live)))

(defn note-on!
  "Start `note` at `velocity` on `channel`, returning the voice index it took."
  ([live note] (note-on! live note 1.0 0))
  ([live note velocity] (note-on! live note velocity 0))
  ([live note velocity channel]
   (pool/note-on! (:pool live) note velocity channel)))

(defn note-off!
  "Release every voice sounding `note` on `channel`."
  ([live note] (note-off! live note 0))
  ([live note channel]
   (pool/note-off! (:pool live) note channel)))

(defn all-notes-off!
  "Release every sounding voice."
  [live]
  (pool/all-notes-off! (:pool live)))

(defn render!
  "Render `frames` samples of the whole instrument into `output`.

  The pool mixes the voices into its own scratch block; the one bus instance then
  reads that scratch and writes `output`, whose width is the chain's output width
  (`bus-channels`) — two channels for a stereo instrument, and possibly two for a
  mono pool lifted through a mono-to-stereo effect. With no chain there is no bus
  and the pool writes `output` directly, so the empty chain costs nothing.

  A planar block for a stereo output, a flat array for mono."
  ([live output frames]
   (render! live output frames (:sample-rate live)))
  ([live output frames sample-rate]
   (let [bus (:bus live)
         input (if bus (:pool-scratch live) output)]
     (pool/render! (:pool live) input frames sample-rate)
     (when bus
       (run-bus! live input output frames sample-rate)
       (contain-bus! live output frames)))
   nil))

(defn bus-stats
  "The post-mix bus's counters, mirroring `pool/synth`'s `pool-stats`.

  `:containment` counts the blocks in which the `:reset` policy found a
  non-finite sample on some channel and reset the whole bus (N2). Allocates, and
  is a diagnostic, not an audio-path call."
  [live]
  {:containment (aget ^longs (:bus-containment live) 0)})

;; ---------------------------------------------------------------------------
;; The sequencing seam
;; ---------------------------------------------------------------------------

;; The live instrument as a render target (`omkamra.dsp.sequencer`). The
;; sequencer calls `target-render!` once per *segment*, so an instrument-level
;; modulation step attached under `:step` runs per segment rather than per block
;; -- which is what makes a `:parameter` event landing mid-block produce the same
;; audio whatever the block size (N3). The reference host attaches one.
(extend-type LiveInstrument
  render-target/RenderTarget
  (target-channels [live]
    (long (:bus-output-channels live)))
  (target-f64? [live]
    (boolean (:f64? live)))
  (target-max-block-frames [live]
    (pool/pool-max-block-frames (:pool live)))
  (target-note-on! [live note velocity channel]
    (pool/note-on! (:pool live) note velocity channel))
  (target-note-off! [live note channel]
    (pool/note-off! (:pool live) note channel))
  (target-set-shared-parameter! [live name value]
    ;; As for a pool: a name this instrument does not declare as `:shared` is
    ;; ignored, because an event is broadcast to every target (N3).
    (when (= :shared (:scope (pool/parameter-slot (:pool live) name)))
      (set-parameter! live name value)))
  (target-render! [live output frames sample-rate]
    (when-let [step (:step live)]
      (step (:pool live)))
    (render! live output frames sample-rate)))
