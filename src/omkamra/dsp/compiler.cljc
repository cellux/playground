(ns omkamra.dsp.compiler
  "The portable compilation pipeline (P13c, D77).

  `omkamra.dsp/compile` on the JVM and the browser's own compile entry point are
  the *same* pipeline: resolve the options, check the target can serve them, link
  the definition, lower it to portable IR, prepare that IR for the target, and
  emit the target's artifact. Everything in this namespace is `.cljc` and runs in
  both worlds.

  The one thing that cannot be portable is the JVM backend (`insn`), so a caller
  that has it supplies it as an extra target compiler; `omkamra.dsp` does exactly
  that. Everything else — including the reference interpreter and the JavaScript
  and Wasm emitters — is here, so a browser can compile a descriptor to a kernel
  itself.

  This is the *compiler* half of a build. A program that only runs kernels never
  requires it, and therefore never pulls in `malli` (through the descriptor) or
  `squint` (through the JS emitter) — the rule D77 states as 'the runtime half
  never requires the compiler'."
  (:refer-clojure :exclude [compile])
  (:require [omkamra.dsp.capabilities :as capabilities]
            [omkamra.dsp.descriptor :as descriptor]
            [omkamra.dsp.error :as error]
            [omkamra.dsp.ir :as ir]
            [omkamra.dsp.linker :as linker]
            [omkamra.dsp.targets.capability :as capability]
            [omkamra.dsp.targets.interpreter :as interpreter]
            [omkamra.dsp.targets.js :as js-backend]
            [omkamra.dsp.targets.wasm :as wasm-backend]))

;; ---------------------------------------------------------------------------
;; Artifact construction
;; ---------------------------------------------------------------------------

(defn physical-type-policy
  [ir]
  (let [f64? (= :f64 (:precision ir))
        element-type (if f64? :f64 :f32)]
    {:precision (:precision ir)
     :logical-type :float
     :element-type element-type
     :element-bytes (if f64? 8 4)
     :alignment (if f64? 8 4)
     :views {:jvm (if f64? :double-array :float-array)
             :js (if f64? :float64-array :float32-array)
             :wasm element-type}}))

(defn artifact-base
  "The artifact keys every target shares: what the pipeline knows before a target
  adds its own output. A target's `compile-artifact` decorates this (D77)."
  [target entry ir abi options]
  {:target target
   :entry entry
   :ir ir
   :abi abi
   :physical-type (physical-type-policy ir)
   :realtime (ir/validate-runtime-policy! ir)
   :options options})

(defn artifact
  "The artifact of a target that holds a callable instance: the shared base plus
  the `:invoke` it is driven through."
  [target entry ir abi executable options]
  (assoc (artifact-base target entry ir abi options) :invoke executable))

(defn function-abi
  [ir]
  {:kind :function
   :name (:name ir)
   :params (mapv :type (:params ir))
   :return-type (:return-type ir)
   :effects (:effects ir)
   ;; A function entry can be unsafe the same way a process can, so its ABI
   ;; carries the same structured warnings (`process-diagnostics` over its body
   ;; and its retained callees).
   :diagnostics (vec (:diagnostics ir))})

(defn process-abi
  [ir]
  (let [buffers (:buffers ir)
        inputs (filterv #(= :input (:direction %)) buffers)
        outputs (filterv #(= :output (:direction %)) buffers)
        controls (mapv #(select-keys % [:name :type :default])
                       (:controls ir))
        state (mapv #(select-keys % [:name :type :size :init :constant :special
                                     :special-bit :telemetry])
                    (:state ir))
        scratch (mapv #(select-keys % [:name :type :size :index]) (:scratch ir))
        scratch-values (mapv (fn [value] (assoc value :persistent? false))
                             scratch)
        records (mapv (fn [record]
                        {:name (:name record)
                         :struct (:struct-name record)
                         :size (:size record)
                         :constant (boolean (:constant record))
                         :persistent? true
                         :ownership :instance
                         :fields (:leaves record)})
                      (:records ir))
        state-values (mapv (fn [index value]
                             (assoc value
                                    :index index
                                    :persistent? true))
                           (range)
                           state)
        ;; Host-readable slots a voice publishes (D39, Ext 5). `:activity` is the
        ;; finish signal; a pool reads it back and frees a released voice when it
        ;; is <= 0. The rest are declared telemetry: named slots the body writes
        ;; and a host reads by id. Specials occupy the low state slots in
        ;; ascending-bit order, so the leading `:special-count` slots are exactly
        ;; the ones the entry declares (never a callee's partition slot).
        special-count (long (or (:special-count ir) 0))
        special-slots (into {}
                            (keep (fn [value]
                                    (when (and (:special value)
                                               (< (long (:index value))
                                                  special-count))
                                      [(:special value)
                                       {:name (:name value)
                                        :type (:type value)
                                        :bit (:special-bit value)
                                        :index (:index value)
                                        :telemetry (boolean (:telemetry value))}])))
                            state-values)
        physical-type (physical-type-policy ir)
        element-type (:element-type physical-type)
        element-bytes (:element-bytes physical-type)
        state-slot-count (reduce + 0 (map #(or (:size %) 1) (:state ir)))
        scratch-slot-count (reduce + 0 (map #(or (:size %) 1) (:scratch ir)))]
    {:abi-version 1
     :kind :process
     :name (:name ir)
     :entry :process
     :precision (:precision ir)
     :physical-type physical-type
     ;; One evaluation per frame (D40): the output has `:count` channels and the
     ;; body addresses them explicitly, so there is no channel loop or binding.
     ;; `:channels` keeps its output-width meaning (N6/R7e); the two asymmetric
     ;; counts name each direction, so a host reads `:input-channels` to size an
     ;; input buffer and `:output-channels` (or `:channels`) to size an output.
     :channels {:count (:channels ir)
                :type :int}
     :input-channels (long (or (:input-channels ir) 1))
     :output-channels (long (or (:output-channels ir) (:channels ir) 1))
     :inputs inputs
     :outputs outputs
     :buffers buffers
     ;; External typed data regions (Ext 1): host-uploaded, element-indexed, and
     ;; not part of `:state`. The element type and access mode are the host's
     ;; whole contract; the length is supplied at upload time.
     :data (mapv (fn [entry]
                   (assoc entry :value-type (descriptor/data-value-type (:type entry))))
                 (:data ir))
     :memory (:memory ir)
     :memory-layout {:physical-type physical-type
                     :element-type element-type
                     :element-bytes element-bytes
                     :alignment element-bytes
                     :buffers (mapv (fn [buffer]
                                      (merge (select-keys buffer [:id :direction
                                                                  :type :channels])
                                             (get-in ir [:memory (:id buffer)])))
                                    buffers)}
     ;; Argument indices are derived from the buffer list instead of hardcoded,
     ;; so a generator (`:input false`, D23) shifts every later argument down by
     ;; one and the ABI stays self-describing for both shapes.
     :bindings (let [has-input? (boolean (seq inputs))
                     base (if has-input? 1 0)]
                 (cond-> {:output {:role :output-buffer
                                   :id :output
                                   :argument-index base}
                          :frames (assoc (:frames ir)
                                         :role :frame-count
                                         :argument-index (inc base))
                          :sample-rate (assoc (:sample-rate ir)
                                              :role :sample-rate
                                              :argument-index (+ base 2))
                          :controls (mapv (fn [index control]
                                            (assoc control
                                                   :role :control
                                                   :argument-index (+ base 3 index)))
                                          (range)
                                          controls)}
                   has-input? (assoc :input {:role :input-buffer
                                             :id :input
                                             :argument-index 0})))
     :frames (:frames ir)
     :sample-rate (:sample-rate ir)
     :controls controls
     ;; Host-supplied per-frame automation. Each lane is one slice of the flat
     ;; `:lanes` region, `:lane-stride` frames apart; the host addresses a lane
     ;; by name, and only a host writing memory directly needs the offset.
     :lane-stride (:frame-capacity ir)
     ;; One lane region, one slice per voice: a fused entry renders every voice in
     ;; one call, so each call site reads its own slice and the host writes a
     ;; voice's lanes into the slice that voice is (F4). A plain artifact is one
     ;; voice, with one slice.
     :lane-slots (long (or (:lane-slots ir) 1))
     :lanes (mapv (fn [index lane]
                    (assoc (select-keys lane [:name :type :required?])
                           :role :lane
                           :index index
                           :buffer :lanes
                           :offset (* index (:frame-capacity ir))))
                  (range)
                  (:lanes ir))
     ;; Host-supplied shared controls. Each is one slice of the flat `:shared`
     ;; region, `:shared-stride` frames apart — the same shape as a lane, but one
     ;; region for the whole pool rather than one per voice, so a broadcast
     ;; parameter is written once instead of once per voice (M5).
     :shared-stride (:frame-capacity ir)
     :shared (mapv (fn [index control]
                     (assoc (select-keys control [:name :type :required?])
                            :role :shared
                            :index index
                            :buffer :shared
                            :offset (* index (:frame-capacity ir))))
                   (range)
                   (:shared ir))
     :state state
     :special-mask (long (or (:special-mask ir) 0))
     :special-slots special-slots
     ;; A callee may publish a special of its own (M6 seam 4). Those are not the
     ;; entry's contract, so they are not in `:special-slots`; they are recorded
     ;; against the call site whose partition owns them, in evaluation order -- so
     ;; a fused host can read one slot's `:activity` and free it. `:index` is the
     ;; logical arena index, which a target resolves to a physical slot.
     :call-partitions (mapv (fn [partition]
                              (select-keys partition [:function-id :base :size
                                                      :specials :special-mask]))
                            (:call-partitions ir))
     :state-layout {:ownership :instance
                    :persistent? true
                    :values state-values}
     :scratch scratch
     :scratch-layout {:ownership :instance
                      :persistent? false
                      :region :scratch
                      :values scratch-values}
     :records records
     ;; Explicit logical layout of the one instance arena: persistent state
     ;; first, then per-invocation local-array scratch.
     :arena {:ownership :instance
             :element-type element-type
             :element-bytes element-bytes
             :alignment element-bytes
             :regions {:state {:role :state
                               :offset 0
                               :count state-slot-count
                               :persistent? true}
                       :scratch {:role :scratch
                                 :offset state-slot-count
                                 :count scratch-slot-count
                                 :persistent? false}}}
     :lifecycle (:lifecycle ir)
     :lifecycle-operations (->> [:init :reset]
                                (filter #(get (:lifecycle ir) %))
                                vec)
     :program {:ownership :artifact
               :mutable? false
               :shareable? true}
     :instance {:ownership :instance
                :state :persistent
                :allocation :per-instance
                :factory :create-instance
                :lifetime :explicit
                :handle {:kind :state-region
                         :regions [:state :scratch]
                         :shared? false}
                :operations {:create :create-instance
                             :reset :reset!
                             :destroy :destroy!}
                :instances :unbounded}
     :effects (:effects ir)
     :diagnostics (:diagnostics ir)}))

;; ---------------------------------------------------------------------------
;; Option resolution
;; ---------------------------------------------------------------------------

(defn check-capabilities!
  "Reject options this target cannot serve, naming what it does serve.

  This runs before any lowering, so a target that cannot honour a request fails
  with one legible error instead of emitting code that silently ignores it or
  substitutes something else."
  ([target entry precision options]
   (check-capabilities! target entry precision options nil))
  ([target entry precision options definition]
   (let [problems (capability/problems {:target target
                                        :entry entry
                                        :precision precision
                                        :data? (boolean (seq (get-in definition [:process :data])))
                                        :execution (get-in definition
                                                           [:process :execution]
                                                           :frame)
                                        :wasm-math (:wasm-math options)
                                        :float->int (:float->int options)})]
     (when (seq problems)
       (throw (ex-info (capability/describe problems target)
                       {:dsp/error :unsupported-capability
                        :target target
                        :entry entry
                        :precision precision
                        :capabilities problems}))))
   options))

(defn resolve-options
  "The effective options for a definition, and the channel decision they carry.

  Returns `{:target :entry :options :channels :lowering-options}`. `:options` is
  the validated and normalized option map; `:lowering-options` is what module
  lowering reads, with the resolved channel count when there is one and no
  `:channels` key at all when the width is inferred from the body — so each
  definition counts its own (D40, F2/D57)."
  [definition compile-options]
  (let [compile-options (or compile-options {})]
    (when-not (map? compile-options)
      (throw (ex-info "DSP compile options must be a map"
                      {:dsp/error :invalid-definition
                       :dsp/source (:source definition)
                       :dsp/path [:options]
                       :dsp/form compile-options
                       :options compile-options})))
    (descriptor/validate-options compile-options
                                 (:source definition)
                                 [:options])
    (let [options (descriptor/normalize-options
                   (merge (:options definition) compile-options)
                   (:source definition)
                   [:options])
          target (:target options)
          entry (:entry options)
          ;; `:wasm-math` is meaningful only where a target declares it. A
          ;; schema-default `:polynomial` left in the effective options would
          ;; look like an explicit request on every target, so the capability
          ;; check could never refuse it. Drop the default where the target
          ;; serves none; keep an explicit request so it *is* refused.
          wasm-math-declared? (or (contains? compile-options :wasm-math)
                                  (contains? (:options definition) :wasm-math))
          options (cond-> options
                    (and (not wasm-math-declared?) (not= :wasm target))
                    (dissoc :wasm-math))
          ;; An explicit `:channels` (compile option, definition option, or
          ;; `:process`) wins; otherwise nil lets the lowerer *count* the width
          ;; from the body's buffer accesses (D40). `normalize-options` always
          ;; injects a default, so the test is on the raw maps, not on `options`.
          channels (cond
                     (or (contains? compile-options :channels)
                         (contains? (:options definition) :channels))
                     (:channels options)
                     (:channels-declared? (:process definition))
                     (get-in definition [:process :channels])
                     :else nil)
          ;; The resolved width is the unit-wide channel policy: an explicit
          ;; top-level width must reach *every* layer, so it is written into the
          ;; options module lowering reads. `options :channels` at this point is
          ;; the `normalize-options` default whenever the width came from the
          ;; `:process` declaration rather than an option, so it is replaced with
          ;; the resolved value; when the width is inferred (`nil` here), the
          ;; option is dropped so each definition counts its own from its body
          ;; instead of being pinned to the default (F2/D57).
          lowering-options (cond-> options
                             (some? channels) (assoc :channels channels)
                             (nil? channels) (dissoc :channels))]
      {:target target
       :entry entry
       :options options
       :channels channels
       :lowering-options lowering-options})))

;; ---------------------------------------------------------------------------
;; Compilation
;; ---------------------------------------------------------------------------

(defn- linked-unit?
  [value]
  (= :compilation-unit (:dsp/kind value)))

(defmulti compile-target
  "Compile a lowered, ABI-described definition for one target.

  Everything before this step is portable; this step is not, so it is the one
  open axis of the pipeline. The `:default` method hands each portable target the
  shared artifact base (`artifact-base`) and lets that target's own
  `compile-artifact` add its output, so the artifact's shape stays in the
  namespace that owns it. The JVM backend cannot live here — its bytecode
  generator `insn` is a JVM library — so the JVM face registers `:jvm` from the
  side that has it (D77). A host with another backend registers it the same way,
  which is what makes this a multimethod rather than a `case`.

  The method receives `{:keys [entry lowered abi options]}` and returns the
  artifact."
  (fn [target _context] target))

(defn- check-function-entry!
  "A function entry is a scalar expression with no arena, so it cannot be a
  stateful or local-array definition. The interpreter refuses this in its own
  `invoke`; a code-generating target never gets the check otherwise."
  [entry lowered]
  (when (and (= :function entry)
             (or (seq (:state lowered)) (seq (:scratch lowered))))
    (error/fail "stateful or local-array DSP definitions require the :process entry"
                :invalid-definition
                {:entry entry
                 :dsp/definition (:name lowered)
                 :expected :process
                 :actual entry}))
  ;; A `:void` helper has nothing to return, so it cannot be *invoked* as a
  ;; value entry; it is only ever a callee or a process body (§3.4).
  (when (and (= :function entry) (= :void (:return-type lowered)))
    (error/fail "a void DSP definition requires the :process entry"
                :invalid-definition
                {:entry entry
                 :dsp/definition (:name lowered)
                 :expected :process
                 :actual entry})))

(defn- check-strict-safety!
  "Refuse an IR unsafe for a real-time audio path when `:strict-safety?` is set.

  An unbounded loop and a dynamic array/state/buffer index are warnings by
  default (a delay line's `(mod …)` is legitimate); this is the caller asking for
  them to be errors, and the one option that turns a `:diagnostics` entry into a
  refusal."
  [entry lowered options]
  (when (:strict-safety? options)
    (let [{:keys [unbounded-loops? dynamic-indices?]} (ir/validate-runtime-policy! lowered)]
      (when (or unbounded-loops? dynamic-indices?)
        (throw (ex-info "DSP definition is not safe for a real-time audio path"
                        {:dsp/error :unsafe-audio-path
                         :dsp/entry entry
                         :dsp/definition (:name lowered)
                         :unbounded-loops? unbounded-loops?
                         :dynamic-indices? dynamic-indices?}))))))

(defmethod compile-target :default
  [target {:keys [entry lowered abi options]}]
  (let [base (artifact-base target entry lowered abi options)]
    (case target
      :interpreter (interpreter/compile-artifact base)
      :js (js-backend/compile-artifact base)
      :wasm (wasm-backend/compile-artifact base)
      (error/fail "unsupported DSP compilation target"
                  :unsupported-capability
                  {:target target
                   :expected capabilities/target-set}))))

(defn stages
  "Run the portable pipeline and return every stage it passes through.

  `compile` is this function's `:artifact`; a debugger or a dump wants the steps
  before it. Returns `{:target :entry :options :channels :unit :descriptor
  :lowered :abi :artifact}`: the effective options, the linked unit, the entry
  definition it normalizes to, the portable IR the target receives (after
  `prepare-for-target`), the ABI, and the artifact `compile` returns."
  [definition compile-options]
  (let [unit (if (linked-unit? definition)
               definition
               (linker/link definition))
        entry-definition (get-in unit [:definitions (:entry unit)])
        {:keys [target entry options channels lowering-options]}
        (resolve-options entry-definition compile-options)]
    (when-not (contains? #{:f32 :f64} (:precision options))
      (error/fail "DSP precision must be :f32 or :f64"
                  :unsupported-option
                  {:option :precision
                   :precision (:precision options)
                   :target target
                   :expected #{:f32 :f64}
                   :actual (:precision options)}))
    (check-capabilities! target entry (:precision options) options entry-definition)
    (let [lowered (case entry
                    :function (ir/lower-unit unit {:options lowering-options})
                    :process (ir/lower-process unit {:channels channels
                                                     :options lowering-options})
                    (error/fail "unsupported DSP compilation entry"
                                :unsupported-option
                                {:option :entry
                                 :entry entry
                                 :target target
                                 :expected #{:function :process}
                                 :actual entry}))
          lowered (ir/prepare-for-target (capability/calls? target) entry lowered)
          _ (check-strict-safety! entry lowered options)
          abi (if (= :function entry)
                (function-abi lowered)
                (process-abi lowered))]
      ;; Run the entry check before dispatch so it covers *every* target,
      ;; including the JVM backend registered from `dsp.cljc` (CURRENT_STATUS
      ;; bug 8). A code-generating target otherwise fails deep inside bytecode
      ;; emission instead of here.
      (check-function-entry! entry lowered)
      {:target target
       :entry entry
       :options options
       :channels channels
       :unit unit
       :descriptor entry-definition
       :lowered lowered
       :abi abi
       ;; The backend boundary: a target's own errors are its own business, but
       ;; whatever it throws arrives as one canonical `:backend-error`, so a
       ;; caller never has to know which host exception escaped which emitter.
       :artifact (error/boundary :backend-error
                                 {:target target
                                  :entry entry
                                  :precision (:precision options)
                                  :dsp/definition (:name lowered)}
                                 #(compile-target target {:entry entry
                                                          :lowered lowered
                                                          :abi abi
                                                          :options options}))})))

(defn compile
  "Compile a DSP descriptor or linked unit for a target.

  The default `:entry` is `:function`, a scalar expression. Use
  `{:entry :process}` to compile the same definition as a block processor.
  Targets are `:interpreter`, `:js`, `:wasm`, and — where the JVM face has
  registered it — `:jvm`; see `compile-target`."
  ([definition] (compile definition {}))
  ([definition compile-options]
   (:artifact (stages definition compile-options))))
