(ns omkamra.dsp.hosts.browser
  "Assemble a synth for the browser world: the `Kernel` a pool over an artifact
  runs on (P14).

  This is the browser's counterpart to `omkamra.dsp.hosts.jvm`, but it is
  **asynchronous** by nature: loading a generated JavaScript module and
  assembling/instantiating a Wasm module are both `Promise`-based in a browser,
  so every constructor here returns a `Promise`. It is deliberately not a
  synchronous mirror of the JVM host.

  Two seams keep the bundle portable. The bundle itself is built by
  `omkamra.dsp.synth.bundle`, which is `.cljc`; this namespace only adds the
  world's own kernel. And the Assemble step — WABT, which turns the emitted WAT
  into Wasm bytes — lives strictly here, never in `dsp/compile` (D73): the
  compiler emits `:wat` and leaves `:binary`'s `:bytes` nil for this assembler to
  fill.

  The kernels themselves are `omkamra.dsp.kernels.js` and
  `omkamra.dsp.kernels.wasm`; the interpreter kernel is the portable oracle
  (`omkamra.dsp.kernels.interpreter`) and is resolved synchronously.

  **The audio path's contract.** The closed IR grammar has no allocation, lock,
  reflection, or I/O instruction, and no target can emit one, so the four
  structural `:realtime` flags are constant. A browser host can only add what its
  own wrapper does, and the wrapper does nothing on the callback: the kernels
  write into the instance's own typed arrays, and the worklet adapter renders
  sub-blocks into per-channel scratch buffers (D103) rather than slicing. A
  callback runs on the audio thread, so allocation, locks, and I/O are forbidden
  there, not merely avoided."
  (:require [goog.object :as gobj]
            [omkamra.dsp.fusion :as fusion]
            [omkamra.dsp.instrument.program :as instrument-program]
            [omkamra.dsp.kernels.interpreter :as interpreter-kernels]
            [omkamra.dsp.kernels.js :as js-kernels]
            [omkamra.dsp.kernels.pool-support :as support]
            [omkamra.dsp.kernels.wasm :as wasm-kernels]
            [omkamra.dsp.numbers :as numbers]
            [omkamra.dsp.synth :as synth]
            [omkamra.dsp.synth.bundle :as bundle]
            [omkamra.dsp.synth.pool :as pool]
            ["wabt" :default wabt]))

(def wabt-version
  "The WABT release the DSP Wasm emitter's instructions are pinned to.

  `package.json` pins it exactly (`1.0.39`); WABT's JavaScript module exposes no
  version string at run time, so the check is a *functional* one — see
  `check-wabt!` — and this names the release that check stands in for."
  "1.0.39")

(defn- dynamic-import
  "`import(url)`, the one operation ClojureScript has no form for.

  A blob URL is dynamic by construction, so a static `:require` cannot name it;
  this is the same primitive `omkamra.dsp.harness.testbed` uses, and the only
  dynamic import in the DSP sources."
  [url]
  (js* "import(~{})" url))

(defn- check-wabt!
  "Refuse a WABT runtime that cannot assemble what the emitter emits.

  WABT's JavaScript module carries no version field, so the pinned release cannot
  be read back. What *can* be checked is the one instruction the default
  narrow policy depends on: `:float->int :saturating` emits
  `i32.trunc_sat_f32_s`, which needs a WABT new enough to know it. Assembling a
  one-line probe proves the capability, and names the expected release when it
  fails."
  [^js wabt-instance]
  (try
    (let [^js probe (.parseWat wabt-instance "wabt-probe.wat"
                               (str "(module (func (param f32) (result i32)"
                                    " (i32.trunc_sat_f32_s (local.get 0))))"))]
      (.validate probe)
      (.destroy probe))
    (catch :default error
      (throw (js/Error.
              (str "the browser WABT runtime cannot assemble the DSP Wasm"
                   " emitter's instructions; this host requires WABT "
                   wabt-version " (" (or (.-message error) error) ")")))))
  wabt-instance)

(defonce ^:private wabt-runtime (atom nil))

(defn- wabt!
  "The loaded WABT runtime, with its capability probe run once.

  The instance is cached, so a page pays the (large) WABT download and the probe
  exactly once, however many modules it assembles."
  []
  (or @wabt-runtime
      (let [promise (-> (wabt) (.then check-wabt!))]
        (reset! wabt-runtime promise)
        promise)))

(defn assemble-wasm!
  "Assemble WAT text into a Wasm `ArrayBuffer` with the pinned WABT.

  The artifact carries `:binary {:source :wat :bytes nil}` (D73); this is the
  step that fills `:bytes`. It is never called by `dsp/compile`."
  [wat]
  (-> (wabt!)
      (.then
       (fn [^js wabt-instance]
         (let [^js module (.parseWat wabt-instance "kernel.wat" wat)]
           (.validate module)
           (let [^js binary (.toBinary module #js {:write_debug_names true})
                 bytes (.-buffer binary)]
             (.destroy module)
             bytes))))))

(defn strip-wat
  "An artifact with its `:wat` dropped, for a production bundle.

  After `assemble-wasm!` the bytes are what a page instantiates; keeping the
  module text as well is a debugging convenience, not a shipping requirement.
  A `:js` artifact has no `:wat` and is returned unchanged."
  [artifact]
  (dissoc artifact :wat))

;; ---------------------------------------------------------------------------
;; Loading generated code, once (P16)
;; ---------------------------------------------------------------------------
;;
;; A browser world loads generated JavaScript in two ways -- as a module it
;; `import()`s and as a module it hands to an `AudioWorklet` -- and both need a
;; blob URL that must be revoked once the load has settled, whichever way it
;; settled. Those steps are the same four wherever they appear, and `PLAN.md` §7
;; is about how many places used to spell them out, so they are here, once, in
;; the world that owns them.

(defn module-url
  "A blob URL for an ES module's `source` text.

  A caller that imports more than one module from URLs it makes owns the
  revocation; `import-module!` and `import-modules!` are the ones that revoke for
  you, and `add-module-text!` is the worklet's."
  [source]
  (js/URL.createObjectURL
   (js/Blob. #js [source] #js {:type "text/javascript"})))

(defn import-module!
  "Import a module's `source` text, as a `Promise` of the module.

  The source is wrapped in a blob URL, imported dynamically, and the URL revoked
  however the import settles: the module stays loaded once it has, so nothing is
  lost by revoking as soon as it has."
  [source]
  (let [url (module-url source)]
    (-> (dynamic-import url)
        (.finally (fn [] (js/URL.revokeObjectURL url))))))

(defn import-modules!
  "Import several module sources at once, as a `Promise` of a JS array of the
  modules in the order given.

  Every URL is revoked once *all* the imports have settled, because one module in
  a set is usually built over another -- a fused kernel over its base, a bus over
  the voice -- so no URL in the set may die before the last import that reads it.
  That is also why this is not `(map import-module! sources)`: revoking per import
  would take a base URL away from the module still being built over it."
  [sources]
  (let [urls (mapv module-url sources)]
    (-> (js/Promise.all (clj->js (mapv dynamic-import urls)))
        (.finally (fn [] (doseq [url urls] (js/URL.revokeObjectURL url)))))))

(defn- fused-mapping
  "The base -> fused control mapping a fused kernel applies (D50).

  `fusion/runtime-mapping` is portable, so the browser builds the same mapping
  the JVM host does from the bundle's own `:fusion`."
  [artifact fusion]
  (fusion/runtime-mapping (get-in artifact [:abi :controls]) fusion))

(defn voice-kernel!
  "The browser-side `Kernel` for a compiled artifact's target, as a `Promise`.

  `:js` imports the artifact's `:source` and constructs the kernel over the
  module's `createKernel`; `:wasm` assembles the artifact's `:wat` with WABT and
  constructs the kernel over a fresh `WebAssembly.Module`; `:interpreter`
  resolves synchronously, because the portable oracle needs no host loader.

  `:containment` selects the non-finite policy, and `:fusion` (a
  `{:slots n :gate-latch bool}` map from the bundle's `:runtime`) makes it a
  fused kernel, exactly as on the JVM."
  ([artifact] (voice-kernel! artifact {}))
  ([artifact {:keys [containment fusion] :or {containment :reset}}]
   (let [abi (:abi artifact)
         mapping (when fusion (fused-mapping artifact fusion))
         options {:precision (:precision artifact)
                  :containment containment
                  :mapping mapping}]
     (case (:target artifact)
       :interpreter
       (js/Promise.resolve
        (interpreter-kernels/interpreter-kernel (:ir artifact) abi
                                                {:containment containment
                                                 :mapping mapping}))

       :js
       (-> (import-module! (:source artifact))
           (.then (fn [module]
                    (js-kernels/js-kernel (gobj/get module "createKernel")
                                          abi options))))

       :wasm
       (-> (assemble-wasm! (:wat artifact))
           (.then (fn [bytes]
                    (wasm-kernels/wasm-kernel (js/WebAssembly.Module. bytes)
                                              abi (:memory artifact)
                                              options))))

       (synth/fail (str "this DSP target has no browser host kernel; only"
                        " JavaScript, Wasm, and the reference interpreter do")
                   {:target (:target artifact)
                    :supported [:js :wasm :interpreter]})))))

(defn bus-kernel!
  "The browser-side bus kernel for a compiled bus artifact's target, as a
  `Promise`.

  The post-mix chain is one mono processor compiled like a voice, so its kernel
  is chosen by the same target axis `voice-kernel!` uses and drives the same
  `{:create-bus, :run-bus!, :reset-bus!, :write-lane!, :write-shared!}` map."
  [artifact]
  (case (:target artifact)
    :interpreter
    (js/Promise.resolve
     (interpreter-kernels/interpreter-bus-kernel
      (:ir artifact) (:abi artifact) (:precision artifact)))

    :js
    (-> (import-module! (:source artifact))
        (.then (fn [module]
                 (js-kernels/js-bus-kernel (gobj/get module "createKernel")
                                           (:abi artifact)))))

    :wasm
    (-> (assemble-wasm! (:wat artifact))
        (.then (fn [bytes]
                 (wasm-kernels/wasm-bus-kernel (js/WebAssembly.Module. bytes)
                                               (:abi artifact)
                                               (:memory artifact)
                                               (:precision artifact)))))

    (synth/fail (str "this DSP target has no browser bus kernel; only"
                     " JavaScript, Wasm, and the reference interpreter do")
                {:target (:target artifact)
                 :supported [:js :wasm :interpreter]})))

(defn compile-synth!
  "Compile a synth description and build its browser-side `Kernel`, as a
  `Promise`.

  `compile-options` is `synth-bundle`'s, and must name an explicit `:target`
  (`:js` or `:wasm`); the result is the bundle with `:kernel` added, exactly as
  `omkamra.dsp.hosts.jvm/compile-synth` adds the JVM kernel. The bundle's own
  `:containment` and `:fusion` are what the kernel is built with, so the two
  cannot disagree."
  ([description] (compile-synth! description {}))
  ([description compile-options]
   (let [compiled (bundle/synth-bundle description compile-options)]
     (-> (voice-kernel! (:artifact compiled)
                        {:containment (:containment compiled)
                         :fusion (:fusion (:runtime compiled))})
         (.then (fn [kernel] (assoc compiled :kernel kernel)))))))

(defn synth-pool!
  "Create the live pool for a browser-compiled synth bundle."
  [compiled]
  (pool/voice-pool (:runtime compiled) (:kernel compiled)))

(defn compile-instrument!
  "Lower an instrument value to a program and build its browser kernels, as a
  `Promise`.

  The lowering is `omkamra.dsp.instrument.program/compile-instrument`, `.cljc`,
  so a browser compiles the same program the JVM does; this adds the world's own
  kernels — the voice `Kernel`, and the bus kernel when the post-mix chain
  compiled to one — from the artifacts the program carries. `compile-options`
  names an explicit `:target` (`:js` or `:wasm`), exactly as `compile-synth!`
  does.

  Returns the program with `:kernel` under its bundle and `:bus-kernel` beside
  it, which `instrument-pool!` drives."
  ([value] (compile-instrument! value {}))
  ([value compile-options]
   (let [program (instrument-program/compile-instrument value compile-options)
         bundle (:bundle program)
         bus (:bus program)
         voice! (voice-kernel! (:artifact bundle)
                               {:containment (:containment bundle)
                                :fusion (:fusion (:runtime bundle))})]
     (if bus
       (-> (js/Promise.all (js/Array. voice! (bus-kernel! bus)))
           (.then (clojure.core/fn [kernels]
                    (assoc-in (assoc program :bus-kernel (aget kernels 1))
                              [:bundle :kernel] (aget kernels 0)))))
       (-> voice!
           (.then (clojure.core/fn [kernel]
                    (assoc-in program [:bundle :kernel] kernel))))))))

(defn instrument-pool!
  "The live instrument for a browser-compiled program.

  The program is the one `compile-instrument!` returned, carrying its own voice
  `Kernel` and bus kernel; this is
  `omkamra.dsp.instrument.program/instrument-pool` with those handed in, so the
  live host is the same portable code the JVM runs."
  ([program] (instrument-pool! program {}))
  ([program options]
   (instrument-program/instrument-pool
    program (merge {:kernel (get-in program [:bundle :kernel])
                    :bus-kernel (:bus-kernel program)}
                   options))))

;; ---------------------------------------------------------------------------
;; The synchronous offline process runner (E1)
;; ---------------------------------------------------------------------------
;;
;; Loading and assembly are the asynchronous parts of a browser target; once a
;; JS `createKernel` factory or a `WebAssembly.Module` is in hand, a block runs
;; synchronously — `createKernel()` and `new WebAssembly.Instance(module)` are
;; both plain calls. This wraps either in `omkamra.dsp.instance`'s artifact
;; contract, so `dsp/process!` and `omkamra.dsp.offline/bounce-process!` drive a
;; browser target with no `OfflineAudioContext` in sight.

(defn- align-up
  "Round `offset` up to the next multiple of `alignment`."
  [offset alignment]
  (let [alignment (long alignment)]
    (* alignment (quot (+ (long offset) (dec alignment)) alignment))))

(defn- real-view
  "A typed-array view of a module's linear memory at `byte-offset`."
  [memory f64? byte-offset length]
  (if f64?
    (js/Float64Array. (.-buffer memory) byte-offset length)
    (js/Float32Array. (.-buffer memory) byte-offset length)))

(defn- channel-views
  "The channels of a Wasm region as views: one view when mono, an array of views
  otherwise — the planar shape a process's buffers have."
  [memory f64? channels offset stride frame-capacity]
  (if (= 1 (long channels))
    (real-view memory f64? offset frame-capacity)
    (let [block (js/Array. channels)]
      (dotimes [channel channels]
        (aset block channel
              (real-view memory f64? (+ (long offset) (* (long channel) (long stride)))
                         frame-capacity)))
      block)))

(defn- real-array?
  [f64? value]
  (if f64?
    (instance? js/Float64Array value)
    (instance? js/Float32Array value)))

(defn- block-length
  [channels value]
  (if (= 1 (long channels))
    (numbers/value-length value)
    (numbers/value-length (aget value 0))))

(defn- block?
  [f64? channels value]
  (if (= 1 (long channels))
    (real-array? f64? value)
    (and (js/Array.isArray value)
         (= (long channels) (long (.-length value)))
         (loop [index 0]
           (if (< index (long channels))
             (if (real-array? f64? (aget value index))
               (recur (inc index))
               false)
             true)))))

(defn- check-block!
  [f64? channels value direction frames]
  (when (nil? value)
    (throw (ex-info "a DSP process block is missing" {:argument direction})))
  (when-not (block? f64? channels value)
    (throw (ex-info "a DSP process block is not a real array at the target's precision"
                    {:argument direction :precision (if f64? :f64 :f32)})))
  (when (< (long (block-length channels value)) (long frames))
    (throw (ex-info "a DSP process block is shorter than the frame count"
                    {:argument direction :frames (long frames)
                     :length (long (block-length channels value))}))))

(defn- copy-channels!
  "Copy `frames` frames between two channel blocks of the same shape."
  [target source channels frames]
  (if (= 1 (long channels))
    (dotimes [index frames]
      (aset target index (aget source index)))
    (dotimes [channel channels]
      (let [^js to (aget target channel)
            ^js from (aget source channel)]
        (dotimes [index frames]
          (aset to index (aget from index)))))))

(defn process-runner
  "A synchronous `dsp/process!` holder over an already-loaded JS or Wasm module.

  `artifact` is a compiled `:process` artifact built for `:js` or `:wasm`, and
  `loaded` is that module's `createKernel` factory (`:js`) or a
  `WebAssembly.Module` (`:wasm`). Loading and assembly are the caller's business
  and asynchronous; from this point a block is a plain synchronous call, which is
  what lets an offline bounce drive a browser target (E1).

  The returned map *is* an artifact: `dsp/process!` runs it directly as its
  default instance, and `dsp/create-instance` makes independent ones. Each has
  `:invoke-context`, `:initialize`, `:reset`, and `:destroy`. A Wasm instance is
  seeded on creation, because a fresh linear memory is zeroed while the IR's
  initial values are not."
  [artifact loaded]
  (let [abi (:abi artifact)
        target (:target artifact)]
    (when-not (= :process (:entry artifact))
      (throw (ex-info "process-runner expects a process artifact"
                      {:entry (:entry artifact) :target target})))
    (when-not (contains? #{:js :wasm} target)
      (throw (ex-info "process-runner drives the JS and Wasm targets"
                      {:target target :supported [:js :wasm]})))
    (let [f64? (= :f64 (or (:precision abi)
                           (get-in artifact [:physical-type :precision])))
          control-count (count (:controls abi))
          has-input? (boolean (seq (:inputs abi)))
          input-channels (long (get-in abi [:inputs 0 :channels] 1))
          output-channels (long (get-in abi [:outputs 0 :channels]
                                        (get-in abi [:channels :count] 1)))
          fixed (if has-input? 4 3)
          lane-count (count (:lanes abi))
          shared-count (count (:shared abi))
          {:keys [lane-slot shared-slot]}
          (support/argument-slots fixed control-count lane-count shared-count)
          wasm? (= :wasm target)
          memory-layout (:memory artifact)
          frame-capacity (long (or (:frame-capacity memory-layout)
                                   (get-in artifact [:ir :frame-capacity]) 1))
          channel-stride (long (or (:channel-stride memory-layout) 0))
          lane-stride (long (:lane-stride abi))
          shared-stride (long (:shared-stride abi))
          input-offset (long (get-in memory-layout [:regions :input :offset] 0))
          output-offset (long (get-in memory-layout [:regions :output :offset] 0))
          lanes-offset (long (get-in memory-layout [:regions :lanes :offset] 0))
          shared-offset (long (get-in memory-layout [:regions :shared :offset] 0))
          arguments (js/Array. (+ fixed control-count
                                  (if (pos? lane-count) 1 0)
                                  (if (pos? shared-count) 1 0)))
          output-index (long (get-in abi [:bindings :output :argument-index]))
          frames-index (long (get-in abi [:bindings :frames :argument-index]))
          sample-rate-index (long (get-in abi [:bindings :sample-rate :argument-index]))
          input-index (long (get-in abi [:bindings :input :argument-index] 0))
          control-indices (mapv :argument-index (get-in abi [:bindings :controls]))
          check-frames! (fn [frames]
                          (when (and wasm? (> (long frames) frame-capacity))
                            (throw (ex-info (str "a Wasm instance was asked to render more"
                                                 " frames than the capacity its ABI declares")
                                            {:frames (long frames)
                                             :frame-capacity frame-capacity}))))
          validate! (fn [context]
                      (let [frames (long (or (:frames context) 0))
                            controls (or (:controls context) [])]
                        (when (neg? frames)
                          (throw (ex-info "a DSP process frame count must not be negative"
                                          {:frames frames})))
                        (when-not (= (count controls) control-count)
                          (throw (ex-info "a DSP process control vector does not match its ABI"
                                          {:expected control-count :actual (count controls)})))
                        (check-frames! frames)
                        (when has-input?
                          (check-block! f64? input-channels (:input context)
                                        :input frames))
                        (check-block! f64? output-channels (:output context)
                                      :output frames)
                        {:frames frames
                         :sample-rate (double (or (:sample-rate context) 0.0))
                         :controls controls
                         :input (:input context)
                         :output (:output context)
                         :lanes (:lanes context)
                         :shared (:shared context)}))
          fill-controls! (fn [frames sample-rate controls]
                           (aset arguments frames-index frames)
                           (aset arguments sample-rate-index sample-rate)
                           (dotimes [position control-count]
                             (aset arguments (nth control-indices position)
                                   (nth controls position))))]
      (if wasm?
        (let [page-size (long (or (:page-size memory-layout) 65536))
              data-base (long (or (:data-base memory-layout) 0))
              data-count (long (or (:data-count memory-layout) 0))
              data-entries (:data-layout memory-layout)
              ;; Declaration order, so a host that packs several buffers above the
              ;; directory lays them out the same way on every upload.
              data-order (when (pos? data-count)
                           (->> data-entries
                                (sort-by (comp :index val))
                                (mapv (fn [[id entry]] [id entry]))))
              data-buffer-start (long (or (:data-buffer-start memory-layout) 0))
              factory
              (fn []
                (let [instance (js/WebAssembly.Instance. loaded)
                      exports (.-exports instance)
                      memory (gobj/get exports "memory")
                      reset (gobj/get exports "reset")
                      init (gobj/get exports "init")
                      ;; Every view is over `memory.buffer`, and a growing module
                      ;; replaces that buffer — detaching every view made from the
                      ;; old one. So the views are made through one refresh, and
                      ;; the refresh runs again after each growth (Ext 6).
                      views (volatile! nil)
                      refresh-views!
                      (fn []
                        (vreset! views
                                 {:input-view (when has-input?
                                                (channel-views memory f64? input-channels
                                                               input-offset channel-stride
                                                               frame-capacity))
                                  :output-view (channel-views memory f64? output-channels
                                                              output-offset channel-stride
                                                              frame-capacity)
                                  :lanes-view (when (pos? lane-count)
                                                (real-view memory f64? lanes-offset
                                                           (* lane-stride lane-count)))
                                  :shared-view (when (pos? shared-count)
                                                 (real-view memory f64? shared-offset
                                                            (* shared-stride shared-count)))
                                  ;; The directory is host-written linear memory: two
                                  ;; i32 per region, a byte offset then an element
                                  ;; length.
                                  :directory (when (pos? data-count)
                                               (js/Int32Array. (.-buffer memory)
                                                               data-base (* 2 data-count)))}))
                      uploaded (volatile! {})]
                  (refresh-views!)
                  ;; A fresh Wasm instance starts zeroed, so the module's own
                  ;; `reset` seeds the IR's initial state before the first block.
                  (when reset (reset))
                  {:instance instance
                   :reset-export reset
                   :init-export init
                   ;; Upload an external typed data buffer (Ext 1). The host picks
                   ;; each buffer's offset, packing them above the directory,
                   ;; grows memory to fit (Ext 6), and writes the directory's
                   ;; offset and element length. Every uploaded buffer is copied
                   ;; again, because a later upload can move an earlier one.
                   :set-data
                   (fn [data-id array]
                     (let [id (keyword data-id)
                           entry (get data-entries id)]
                       (when-not entry
                         (throw (ex-info "unknown Wasm data buffer"
                                         {:data-id data-id
                                          :data (vec (keys data-entries))})))
                       (let [candidate (assoc @uploaded id array)
                             layout (reduce
                                     (fn [{:keys [next offsets]} [id entry]]
                                       (if-let [buffer (get candidate id)]
                                         (let [element-bytes (long (:element-bytes entry))
                                               start (align-up next element-bytes)]
                                           {:next (+ start (* (long (.-length buffer))
                                                              element-bytes))
                                            :offsets (assoc offsets id start)})
                                         {:next next :offsets offsets}))
                                     {:next data-buffer-start :offsets {}}
                                     data-order)
                             needed (long (:next layout))]
                         (wasm-kernels/grow-memory! memory needed page-size id)
                         (refresh-views!)
                         (vreset! uploaded candidate)
                         (let [directory (:directory @views)]
                           (doseq [[id entry] data-order
                                   :let [buffer (get candidate id)]
                                   :when buffer]
                             (let [element-bytes (long (:element-bytes entry))
                                   start (long (get (:offsets layout) id))
                                   target (js/Uint8Array. (.-buffer memory) start
                                                          (* (long (.-length buffer))
                                                             element-bytes))
                                   source (js/Uint8Array. (.-buffer buffer)
                                                          (.-byteOffset buffer)
                                                          (.-byteLength buffer))
                                   count (min (.-length source) (.-length target))]
                               (.set target (.subarray source 0 count))
                               (when directory
                                 (let [position (long (:index entry))]
                                   (aset directory (* 2 position) start)
                                   (aset directory (+ (* 2 position) 1)
                                         (.-length buffer))))))))))
                   :invoke-context
                   (fn [context]
                     (let [{:keys [frames sample-rate controls output lanes shared]}
                           (validate! context)
                           {:keys [input-view output-view lanes-view shared-view]} @views]
                       (when (pos? frames)
                         (when has-input?
                           (copy-channels! input-view (:input context) input-channels frames))
                         (when lanes-view (copy-channels! lanes-view lanes 1
                                                          (* lane-stride lane-count)))
                         (when shared-view (copy-channels! shared-view shared 1
                                                           (* shared-stride shared-count)))
                         (fill-controls! frames sample-rate controls)
                         (when has-input? (aset arguments input-index input-offset))
                         (aset arguments output-index output-offset)
                         (when lane-slot (aset arguments lane-slot lanes-offset))
                         (when shared-slot (aset arguments shared-slot shared-offset))
                         (.apply (.-process exports) nil arguments)
                         (copy-channels! output output-view output-channels frames))
                       nil))
                   ;; The module's exported special slots (Ext 5): the ABI says
                   ;; which id is which, the layout where each lives.
                   :read-exported (fn []
                                    (wasm-kernels/read-exported memory memory-layout
                                                                abi))
                   :initialize (fn [] (when init (.call init)))
                   :reset (fn [] (when reset (.call reset)))
                   :destroy (fn [] nil)}))
              holder (factory)]
          (assoc holder
                 :target target :entry :process :abi abi
                 :create-instance factory))
        (let [factory
              (fn []
                (let [object (loaded)]
                  {:object object
                   ;; An external typed data region (Ext 1) is uploaded into the
                   ;; kernel's `data` object through its `setBuffer` export.
                   :set-data
                   (fn [data-id array]
                     (.call (gobj/get object "setBuffer") object (name data-id) array))
                   :invoke-context
                   (fn [context]
                     (let [{:keys [frames sample-rate controls input output lanes shared]}
                           (validate! context)]
                       (when (pos? frames)
                         (fill-controls! frames sample-rate controls)
                         (when has-input? (aset arguments input-index input))
                         (aset arguments output-index output)
                         (when lane-slot (aset arguments lane-slot lanes))
                         (when shared-slot (aset arguments shared-slot shared))
                         (.apply (.-process object) object arguments))
                       nil))
                   ;; The kernel object's exported special slots (Ext 5): the ABI
                   ;; says which id is which, its split arena where each lives.
                   :read-exported (fn [] (js-kernels/read-exported object abi))
                   :initialize (fn [] (when-let [init (.-init object)] (.call init object)))
                   :reset (fn [] (when-let [reset (.-reset object)] (.call reset object)))
                   :destroy (fn [] (when-let [destroy (.-destroy object)]
                                     (.call destroy object)))}))
              holder (factory)]
          (assoc holder
                 :target target :entry :process :abi abi
                 :create-instance factory))))))

;; ---------------------------------------------------------------------------
;; AudioWorklet installation (P14)
;; ---------------------------------------------------------------------------
;;
;; A worklet adapter is a *base* processor, served once and loaded with
;; `audioWorklet.addModule`. Per artifact, a small **registration shim** — a blob
;; module — subclasses the base, supplies `static get parameterDescriptors()`, and
;; calls `registerProcessor`. For a JavaScript kernel the shim also carries the
;; generated module and publishes its `createKernel` on `globalThis`; a Wasm
;; kernel's bytes travel in `processorOptions`. Everything here is generated from
;; the artifact's own ABI, so no channel count, offset, or control name is
;; hard-coded beside the artifact.

(def base-processor-globals
  "The global each base adapter publishes its class on, by target.

  Public because a harness that loads a base adapter *outside* a worklet scope
  still needs to know which slot to look in (`harness.testbed`'s main-thread
  adapter runner, which `PLAN.md` §7 falls back to), and one list of names is
  better than two."
  {:js "__omkamraDspJsProcessor"
   :wasm "__omkamraDspWasmProcessor"})

(defn- parameter-declaration
  "The description's entry for control `name` out of a `:parameter-defaults`
  map, or nil.

  An entry is either the declared default itself or the parameter's declaration
  map (`{:default … :min … :max …}`). The map form is what lets a descriptor
  carry the declared AudioParam range: the description is the only place a
  `:min`/`:max` exists, because an artifact's ABI carries no such keys."
  [defaults name]
  (or (get defaults name) (get defaults (keyword name))))

(defn- declared-value
  "The `key` out of a `:parameter-defaults` entry when it is a declaration map,
  otherwise nil (`:default` of a bare number is the number itself)."
  [entry key]
  (if (map? entry) (get entry key) nil))

(defn parameter-descriptors
  "AudioWorklet `parameterDescriptors` for an artifact's controls, in ABI order.

  The order is the interface: the adapter writes descriptor `i`'s value into the
  kernel's control array at index `i`, and a fused voice's controls are its
  *fused* ones (`frequency_0`, `frequency_1`, …), so one node renders every slot
  with parameters of its own (F5).

  `defaults` -- usually the runtime configuration's `:parameters`, keyed by name
  or keyword -- supplies the *description's* default, and its declared `:min` and
  `:max`, for a control that is a declared parameter. An artifact's ABI carries
  no defaults or ranges, so without this a node would start an untouched
  parameter at zero, and a pool runtime that reads parameters per block would
  write that zero over the description's default; an undeclared range stays
  open, as an unchecked AudioParam's always is."
  ([artifact] (parameter-descriptors artifact nil))
  ([artifact defaults]
   (mapv (fn [control]
           (let [name (name (:name control))
                 declaration (parameter-declaration defaults name)
                 value (if (map? declaration) (:default declaration) declaration)
                 minimum (declared-value declaration :min)
                 maximum (declared-value declaration :max)]
             (cond-> {:name name
                      :defaultValue (double (or value (:default control) 0.0))
                      :automationRate "k-rate"}
               (some? minimum) (assoc :minValue (double minimum))
               (some? maximum) (assoc :maxValue (double maximum)))))
         (:controls (:abi artifact)))))

(defn- control-arrays
  "The adapter's ordered control names and their initial values for `artifact`.

  A description default overrides the ABI's, for the same reason the descriptor
  does: the pool runtime writes the adapter's defaults into its control array, so
  a default left at the artifact's would be what an untouched parameter played
  until its first AudioParam read."
  ([artifact] (control-arrays artifact nil))
  ([artifact defaults]
   (let [controls (:controls (:abi artifact))]
     {:names (clj->js (mapv (comp name :name) controls))
      :defaults (clj->js
                 (mapv (fn [control]
                         (let [name (name (:name control))
                               declaration (parameter-declaration defaults name)
                               value (if (map? declaration)
                                       (:default declaration)
                                       declaration)]
                           (double (or value (:default control) 0.0))))
                       controls))})))

(defn processor-options
  "The `processorOptions` a browser worklet node needs, from its artifact ABI.

  For `:js`, `:kernel-id` names the `globalThis` slot the shim published the
  kernel's `createKernel` under. For `:wasm`, `:wasm-bytes` is the assembled
  module and the memory layout is read from the artifact's canonical `:regions`."
  [artifact {:keys [kernel-id wasm-bytes event-capacity max-block-frames
                    parameter-defaults]
             :or {event-capacity 1024 max-block-frames 128}}]
  (let [abi (:abi artifact)
        {:keys [names defaults]} (control-arrays artifact parameter-defaults)
        common {:channels (long (or (get-in abi [:channels :count]) 1))
                :outputChannels (long (or (get-in abi [:channels :count]) 1))
                ;; The input's *channel* count, not the buffer *count*: a
                ;; generator has no input buffer (0), a mono process one channel,
                ;; and a stereo process two (N6/R7e).
                :inputChannels (long (or (get-in abi [:inputs 0 :channels]) 0))
                :controlNames names
                :controlDefaults defaults
                ;; One audio callback's worth of frames: Web Audio renders a
                ;; fixed 128 (`renderQuantumSize`). The adapter sizes its
                ;; scratch buffers to it (P14).
                :maxBlockFrames (long max-block-frames)}]
    (case (:target artifact)
      :js
      (clj->js (assoc common :kernelId kernel-id :eventCapacity event-capacity))

      :wasm
      (let [physical-type (:physical-type artifact)
            memory (:memory artifact)
            regions (:regions memory)]
        (clj->js (assoc common
                        :wasmBytes wasm-bytes
                        :elementBytes (:element-bytes physical-type)
                        :elementType (name (:element-type physical-type))
                        :inputOffset (long (get-in regions [:input :offset] 0))
                        :outputOffset (long (get-in regions [:output :offset] 0))
                        :channelStride (long (or (:channel-stride memory) 0))
                        :frameCapacity (long (or (:frame-capacity memory) 0)))))

      (synth/fail "this DSP target has no worklet processor options"
                  {:target (:target artifact)}))))

(defn kernel-registration-module
  "The module source that publishes a generated JavaScript kernel's
  `createKernel` on the scope's `globalThis`.

  A *pool* worklet needs this without the per-artifact shim around it: the runtime
  is the pool, so the only thing it takes from outside is the kernel's factory. A
  worklet module cannot `import()` the generated module -- the URL would have to
  be a blob, and a blob import is not available in a worklet scope -- so
  `addModule` of a module that assigns the global is the way in (H1).
  The result imports nothing, so it is safe as a blob module."
  [{:keys [kernel-id kernel-source]}]
  (str kernel-source
       "\nglobalThis[" (js/JSON.stringify kernel-id) "] = createKernel;\n"))

(defn registration-module
  "The registration shim source a page adds to register `artifact`'s processor.

  `:base-name` is the `globalThis` slot the served base adapter published its
  class on; `:processor-name` is the name `registerProcessor` registers under; for
  a JavaScript kernel, `:kernel-source` is the generated module text and
  `:kernel-id` the `globalThis` slot the shim publishes its `createKernel` under.
  The result imports nothing, so it is safe as a blob module."
  [artifact {:keys [base-name processor-name kernel-id kernel-source
                    parameter-defaults]}]
  (let [descriptors (js/JSON.stringify (clj->js (parameter-descriptors
                                                 artifact parameter-defaults)))
        kernel-preamble (if kernel-source
                          (kernel-registration-module {:kernel-id kernel-id
                                                       :kernel-source kernel-source})
                          "")]
    (str "// Generated by omkamra.dsp.hosts.browser: a per-artifact worklet shim.\n"
         kernel-preamble
         "const __omkamraBase = globalThis[" (js/JSON.stringify base-name) "];\n"
         "if (typeof __omkamraBase !== 'function') {\n"
         "  throw new Error('the base worklet processor " base-name " is not loaded');\n"
         "}\n"
         "class __OmkamraProcessor extends __omkamraBase {\n"
         "  static get parameterDescriptors() { return " descriptors "; }\n"
         "}\n"
         "registerProcessor(" (js/JSON.stringify processor-name) ", __OmkamraProcessor);\n")))

(defn add-module-text!
  "Add an in-memory ES module to `context`'s worklet, revoking the blob after.

  Public because a pool worklet is installed this way rather than through a
  per-artifact shim: its runtime is a module of its own, and the kernel it takes
  arrives as a second module (H1)."
  [context source]
  (let [url (module-url source)]
    (-> (.addModule (.-audioWorklet context) url)
        (.finally (fn [] (js/URL.revokeObjectURL url))))))

(defn- add-base-and-shim!
  "Load the base adapter, then the shim, and resolve with `result`."
  [context base-url shim-source result]
  (-> (.addModule (.-audioWorklet context) base-url)
      (.then (fn [_] (add-module-text! context shim-source)))
      (.then (fn [_] result))))

(defn- install-js-worklet!
  [context artifact base-url base-name processor-name kernel-id kernel-source
   parameter-defaults]
  (add-base-and-shim!
   context base-url
   (registration-module artifact {:base-name base-name
                                  :processor-name processor-name
                                  :kernel-id kernel-id
                                  :kernel-source (or kernel-source (:source artifact))
                                  :parameter-defaults parameter-defaults})
   {:processor-name processor-name
    :processor-options (processor-options artifact
                                          {:kernel-id kernel-id
                                           :parameter-defaults parameter-defaults})}))

(defn install-worklet!
  "Install a processor for `artifact` on `context`'s AudioWorklet.

  Loads the served base adapter (`:base-url`, defaulting to the harness path),
  then adds the generated registration shim. Returns a `Promise` of
  `{:processor-name …, :processor-options …}` — what an `AudioWorkletNode` needs
  to render this artifact. A JavaScript kernel's source is taken from the
  artifact (or `:kernel-source`); a Wasm artifact's WAT is assembled here.

  `:processor-name` must be unique within one worklet scope (a second
  `registerProcessor` under the same name throws), so a page installing several
  different artifacts names them.

  `:base-name` overrides the `globalThis` slot the base class is looked up in --
  a pool runtime publishes `__omkamraDspPoolProcessor` rather than a per-target
  adapter -- and `:base-url` the module that defines it."
  ([context artifact] (install-worklet! context artifact {}))
  ([context artifact {:keys [base-url base-name processor-name kernel-id kernel-source
                             parameter-defaults]
                      :or {processor-name "omkamra-dsp-kernel"}}]
   (let [target (:target artifact)
         ;; A target's own base adapter is the default, but a pool runtime is a
         ;; separate module with its own class (H1), so a caller may name both.
         base-name (or base-name (get base-processor-globals target))
         kernel-id (or kernel-id (str "__omkamra_dsp_kernel_" processor-name))
         base-url (or base-url
                      (str "/omkamra/dsp/harness/testbed/worklet-base-" (name target)))]
     (case target
       :js
       (install-js-worklet! context artifact base-url base-name processor-name
                            kernel-id kernel-source parameter-defaults)

       :wasm
       (-> (assemble-wasm! (:wat artifact))
           (.then
            (fn [bytes]
              (add-base-and-shim!
               context base-url
               (registration-module artifact {:base-name base-name
                                              :processor-name processor-name
                                              :parameter-defaults parameter-defaults})
               {:processor-name processor-name
                :processor-options (processor-options
                                    artifact
                                    {:wasm-bytes bytes
                                     :parameter-defaults parameter-defaults})}))))

       (synth/fail "this DSP target has no worklet adapter" {:target target})))))
