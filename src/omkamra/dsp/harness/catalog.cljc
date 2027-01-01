(ns omkamra.dsp.harness.catalog
  "Declarative DSP conformance cases shared by every target runner.

  Cases are pure data: a definition, an entry kind, precisions, and inputs.
  They carry **no hand-written expected values or reference functions**.  The
  JVM side runs the reference interpreter to produce expected outputs and the
  browser side receives those expected vectors; the interpreter is therefore
  the single oracle for every target (`DECISIONS.md` D2/D7).

  - `cases` — process-entry block kernels.  Inputs are `:controls` plus an
    `:input-samples` trace generator and optional `:blocks`.
  - `function-cases` — function-entry scalars.  Inputs are `:vectors` of
    argument lists.

  Add a case by adding data here; it is exercised by the JVM suite and by the
  browser JavaScript/Wasm matrix with no further wiring."
  ;; The tag `#dsp/float` reads to the box a float literal's type survives in
  ;; (D78). A data reader's Var is not loaded by the reader in Clojure, only
  ;; resolved, so whoever uses the tag has to have the namespace loaded.
  (:require [omkamra.dsp.readers])

  ;; Some cases call DSP library functions by fully-qualified name.  The JVM
  ;; side links those definitions, so it must have the library loaded; the
  ;; browser receives compiled IR instead and never needs the namespace.
  #?(:clj (:require [omkamra.dsp.harness.call-fixture]
                    [omkamra.dsp.library.math]
                    [omkamra.dsp.library.oscillator]
                    [omkamra.dsp.library.noise]
                    [omkamra.dsp.library.envelope]
                    [omkamra.dsp.library.filter]
                    [omkamra.dsp.library.delay]
                    [omkamra.dsp.library.control]
                    [omkamra.dsp.library.effect])))

(def block-lengths [0 1 127 128 256])
(def sample-rate 44100.0)

(defn real
  "One literal at the precision a case is being run at.

  Public because a vector's operand pool is rounded the way a case's inputs are:
  a pool member that is an f32 subnormal is only one after it has been through
  here, and a vector that skipped this would be handing f64 values to an f32
  target."
  [precision value]
  ;; `unchecked-float` avoids Clojure's range check, which rejects infinities.
  #?(:clj (if (= :f64 precision) (double value) (unchecked-float value))
     :cljs (if (= :f64 precision) value (js/Math.fround value))))

(defn lane-automation-samples
  "A deterministic per-frame automation curve, indexed by block exactly like the
  input trace, so the same block index yields the same lane value at the same
  frame on every target."
  [precision block frames]
  {:amount (mapv (fn [frame]
                   (real precision (/ (double (mod (+ frame (* 29 block)) 8)) 8.0)))
                 (range frames))})

(defn sine-input-samples
  "A deterministic trace whose alternating sign exercises conditionals."
  [precision block frames]
  (mapv (fn [frame]
          (real precision (* 0.25
                             #?(:clj (Math/sin (+ frame (* 17 block)))
                                :cljs (js/Math.sin (+ frame (* 17 block)))))))
        (range frames)))

(defn impulse-samples
  "A single non-zero sample at the start of each block; the trace that makes a
  delay's echo timing legible."
  [precision _block frames]
  (mapv (fn [frame] (real precision (if (zero? frame) 1.0 0.0)))
        (range frames)))

(def ^:private builtin-pattern
  [0.0 -0.0 0.5 -0.5 1.25 -1.25 2.0 -2.0 3.5 -3.5 0.25 -0.25
   #?(:clj Double/NaN :cljs js/NaN)
   #?(:clj Double/POSITIVE_INFINITY :cljs js/Infinity)
   #?(:clj Double/NEGATIVE_INFINITY :cljs (- js/Infinity))])

(defn adr-gate-samples
  "Gate trace for the ADSR: on for the first half of a block, off for the
  second, so attack/decay/sustain and release are all exercised."
  [precision _block frames]
  (mapv (fn [frame]
          (real precision (if (< frame (quot frames 2)) 1.0 -1.0)))
        (range frames)))

(defn builtin-input-samples
  "A deterministic trace that includes signed zero, NaN, and infinities."
  [precision block frames]
  (mapv (fn [frame]
          (real precision
                (nth builtin-pattern
                     (mod (+ frame (* 7 block)) (count builtin-pattern)))))
        (range frames)))

(defn- process-case
  [{:keys [id body params controls precisions input-samples blocks state]
    :or {precisions [:f32 :f64]
         input-samples builtin-input-samples
         controls []}}]
  (let [control-params (mapv (fn [{:keys [name type]}]
                               {:name name :type (or type :float)})
                             controls)]
    {:id id
     :entry :process
     :definition {:dsp/kind :function
                  :name (symbol (str "dsp_" (name id)))
                  :params (into (vec params) control-params)
                  :process {:input (first params)
                            :controls controls}
                  :state state
                  :return-type :float
                  :body [body]}
     :precisions precisions
     :controls (mapv :default controls)
     :input-samples input-samples
     :blocks blocks}))

(defn- unary-float-case
  [id body]
  (process-case {:id id
                 :body body
                 :params [{:name 'sample :type :float}]}))

(defn- binary-float-case
  [id body control]
  (process-case {:id id
                 :body body
                 :params [{:name 'sample :type :float}]
                 :controls [{:name 'c :type :float :default control}]}))

(defn- clamp-case
  [id lo hi]
  (process-case {:id id
                 :body '(clamp sample lo hi)
                 :params [{:name 'sample :type :float}]
                 :controls [{:name 'lo :type :float :default lo}
                            {:name 'hi :type :float :default hi}]}))

(defn- library-case
  "A process case whose definition is a user-facing library Var, named by
  `:definition-var`; the JVM side resolves it when compiling the plan."
  [{:keys [id definition-var controls precisions input-samples]}]
  {:id id
   :entry :process
   :definition-var definition-var
   :precisions (or precisions [:f32 :f64])
   :controls (or controls [])
   :input-samples (or input-samples builtin-input-samples)})

(defn- int-case
  [id body a b]
  (process-case {:id id
                 :body (list 'int->float body)
                 :params [{:name 'sample :type :float}]
                 :controls [{:name 'a :type :int :default a}
                            {:name 'b :type :int :default b}]
                 :precisions [:f32]}))

(def process-cases
  (into
   [{:id :gain
     :entry :process
     :definition {:dsp/kind :function
                  :name 'gain
                  :params ['sample 'amount]
                  :return-type :float
                  :body ['(* sample amount)]}
     :precisions [:f32 :f64]
     :controls [2.0]
     :input-samples sine-input-samples}
    {:id :automation-lane
     :entry :process
     :definition {:dsp/kind :function
                  :name 'automation-lane
                  :params ['sample 'amount]
                  :return-type :float
                  :process {:controls [{:name 'amount}]}
                  :options {:control-bindings {'amount {:scope :voice :rate :frame :combine :replace}}}
                  :body ['(* sample amount)]}
     :precisions [:f32 :f64]
     :controls []
     :lane-samples lane-automation-samples
     :input-samples sine-input-samples}
    {:id :automation-lane-in-callee
     :entry :process
     :definition {:dsp/kind :function
                  :name 'automation-lane-in-callee
                  :params ['sample 'amount]
                  :return-type :float
                  :process {:controls [{:name 'amount}]}
                  :options {:control-bindings {'amount {:scope :voice :rate :frame :combine :replace}}}
                  :body ['(omkamra.dsp.harness.call-fixture/lane-in-callee
                           sample amount)]}
     :precisions [:f32 :f64]
     :controls []
     :lane-samples lane-automation-samples
     :input-samples sine-input-samples}
    {:id :one-pole
     :entry :process
     :definition {:dsp/kind :function
                  :name 'one-pole
                  :params ['sample 'coefficient]
                  :state [{:name 'previous
                           :init 0.0
                           :next '(+ sample (* coefficient previous))}]
                  :return-type :float
                  :body ['(+ sample (* coefficient previous))]}
     :precisions [:f32 :f64]
     :controls [0.5]
     :input-samples sine-input-samples}
    {:id :gated-one-pole
     :entry :process
     :definition {:dsp/kind :function
                  :name 'gated-one-pole
                  :params ['sample 'coefficient]
                  :state [{:name 'previous
                           :init 0.0
                           :next '(if (> sample #dsp/float 0.0)
                                    (+ sample (* coefficient previous))
                                    previous)}]
                  :return-type :float
                  :body ['(if (> sample #dsp/float 0.0)
                            (+ sample (* coefficient previous))
                            #dsp/float 0.0)]}
     :precisions [:f32 :f64]
     :controls [0.5]
     :input-samples sine-input-samples}
    ;; P12. A host renders *blocks*, so the only limit on a block's length is the
    ;; capacity the artifact declares. This case asks for a 1024-frame block at both
    ;; widths. While the Wasm layout derived its capacity from a fixed 4096-byte
    ;; channel stride, an f64 artifact held 512 frames: this block ran off the end of
    ;; its output region, while the f32 artifact of the same IR held 1024 and was
    ;; fine. Capacity is declared in frames now, so both widths accept it -- and the
    ;; hosts refuse a longer one rather than corrupting their neighbour's samples.
    {:id :long-block
     :entry :process
     :definition {:dsp/kind :function
                  :name 'long-block
                  :params ['sample 'coefficient]
                  :state [{:name 'previous
                           :init 0.0
                           :next '(+ sample (* coefficient previous))}]
                  :return-type :float
                  :body ['(+ sample (* coefficient previous))]}
     :precisions [:f32 :f64]
     :controls [0.5]
     :input-samples sine-input-samples
     :blocks [1 127 1024]}
    ;; D47 stage 2: a target that can call emits one method per definition and
    ;; calls it, so a stateful callee's partition (D19) is addressed through a
    ;; runtime base. These are the cases a mis-derived base breaks: two sites of
    ;; one stateful callee with the entry's own state between them, a callee whose
    ;; state is integer, and a callee that itself calls one. The interpreter is
    ;; still the oracle for all of it.
    {:id :call-arena
     :entry :process
     :definition-var 'omkamra.dsp.harness.fixtures/call-fixture-arena
     :precisions [:f32 :f64]
     :controls []
     :input-samples sine-input-samples}
    {:id :call-nested
     :entry :process
     :definition-var 'omkamra.dsp.harness.fixtures/call-fixture-nested
     :precisions [:f32 :f64]
     :controls []
     :input-samples sine-input-samples}
    ;; A callee is emitted once and serves every call site, so its partition's
    ;; layout has to be the enclosing layout translated by the base it is handed.
    ;; This entry's own int slot leaves the callee's partition four bytes in — the
    ;; case that separates a block-aligned layout from a per-slot one — and the
    ;; callee's float slot follows its int slot, so a wrong base changes the value
    ;; rather than merely reading a different address.
    {:id :call-int-led
     :entry :process
     :definition-var 'omkamra.dsp.harness.fixtures/call-fixture-int-led
     :precisions [:f32 :f64]
     :controls []
     :input-samples sine-input-samples}
    {:id :bitwise-lfsr
     :entry :process
     :definition {:dsp/kind :function
                  :name 'bitwise-lfsr
                  :params [{:name 'sample :type :float}]
                  :process {:input :sample}
                  :state [{:name 'reg
                           :type :int
                           :init 1
                           :next '(let [feedback (bit-xor (bit-and reg 1)
                                                          (bit-and
                                                           (unsigned-bit-shift-right reg 1) 1))
                                        inverted (bit-and (bit-not feedback) 1)
                                        mixed (bit-or (bit-shift-left feedback 15)
                                                      (bit-xor (bit-and reg 32767)
                                                               (bit-shift-right reg 2)))]
                                    (bit-and (bit-or mixed
                                                     (bit-shift-left inverted 14))
                                             65535))}]
                  :return-type :float
                  :body ['(int->float (bit-and reg 65535))]}
     :precisions [:f32 :f64]
     :controls []
     :input-samples sine-input-samples}
    (process-case
     {:id :local-array
      :body '(let [buf (array :float 4)]
               (do (array-store buf 0 sample)
                   (array-store buf 2 (+ sample #dsp/float 1.0))
                   (array-store buf 3 (* sample sample))
                   (+ (array-load buf 0) (array-load buf 3))))
      :params [{:name 'sample :type :float}]
      :input-samples sine-input-samples})
    (process-case
     {:id :local-array-int
      ;; Control-driven so no sample-to-int conversion (whose non-finite
      ;; contract is still open) is involved.
      :body '(let [acc (array :int 4)]
               (int->float
                (do (array-store acc 0 seed)
                    (array-store acc 2 (+ seed 5))
                    (+ (array-load acc 0) (array-load acc 2)))))
      :params [{:name 'sample :type :float}]
      :controls [{:name 'seed :type :int :default 7}]
      :input-samples sine-input-samples})
    (process-case
     {:id :local-array-dynamic
      ;; Uses the `aget`/`aset` aliases of `array-load`/`array-store`.
      :body '(let [buf (array :float 4)]
               (do (aset buf i sample)
                   (* #dsp/float 2.0 (aget buf i))))
      :params [{:name 'sample :type :float}]
      :controls [{:name 'i :type :int :default 2}]
      :input-samples sine-input-samples})
    (process-case
     {:id :local-array-with-state
      :body '(let [buf (array :float 2)]
               (do (array-store buf 0 previous)
                   (array-store buf 1 sample)
                   (+ (array-load buf 0) (array-load buf 1))))
      :params [{:name 'sample :type :float}]
      :state [{:name 'previous
               :init 0.0
               :next '(+ sample (* #dsp/float 0.5 previous))}]
      :input-samples sine-input-samples})
    (process-case
     {:id :state-record
      :state [{:name 'z
               :fields [{:name :x1 :type :float :init 0.0}
                        {:name :x2 :type :float :init 0.0}]}]
      :body '(let [previous (:x1 z)]
               (do (set! (:x1 z) sample)
                   (+ previous (z :x2))))
      :params [{:name 'sample :type :float}]
      :input-samples sine-input-samples})
    (process-case
     {:id :state-record-array
      :state [{:name 'voices
               :size 3
               :fields [{:name :phase :type :float :init 0.0}
                        {:name :gain :type :float :init 1.0}]}]
      :body '(let [previous (get-field voices i :phase)]
               (do (set-field! voices i :phase (+ previous sample))
                   (* (get-field voices i :gain) previous)))
      :params [{:name 'sample :type :float}]
      :controls [{:name 'i :type :int :default 1}]
      :input-samples sine-input-samples})
    (process-case
     {:id :state-record-nested
      :state [{:name 'n
               :fields [{:name :a :type :float :init 0.0}
                        {:name :inner
                         :fields [{:name :b :type :float :init 0.0}
                                  {:name :c :type :int :init 0}]}]}]
      :body '(let [previous (get-field n :inner :b)]
               (do (set-field! n :inner :b (+ previous sample))
                   (set-field! n :a previous)
                   (+ (get-field n :a) (get-field n :inner :b))))
      :params [{:name 'sample :type :float}]
      :input-samples sine-input-samples})
    (process-case
     {:id :record-buffer
      :state [{:name 'store
               :fields [{:name :line :type :float :size 4}
                        {:name :cursor :type :int :init 0}]}]
      :body '(let [previous (get-field store :line index)]
               (do (set-field! store :line index sample)
                   (set-field! store :cursor (+ (get-field store :cursor) 1))
                   previous))
      :params [{:name 'sample :type :float}]
      :controls [{:name 'index :type :int :default 2}]
      :input-samples sine-input-samples})
    (process-case
     ;; `copy-record!` assigns one record of a record array to another index.
     ;; It reaches every target as the per-leaf stores of the record's own
     ;; layout — one per field, and one per element of an array field — which is
     ;; what makes a case here worth having: the form never appears in a
     ;; backend, so what the case covers is that the expansion is not a
     ;; JVM-only path. The record is deliberately written from `from` and read
     ;; from 0, so a copy that went the wrong way, or skipped the array field,
     ;; is a different trace rather than the same one.
     {:id :copy-record
      :state [{:name 'voices
               :size 3
               :fields [{:name :phase :type :float :init 0.0}
                        {:name :gain :type :float :init 1.0}
                        {:name :line :type :float :size 2}]}]
      :body '(let [previous (get-field voices from :phase)]
               (do (set-field! voices from :phase (+ previous sample))
                   (set-field! voices from :gain (- #dsp/float 1.0 previous))
                   (set-field! voices from :line 0 sample)
                   (set-field! voices from :line 1 (* #dsp/float 2.0 sample))
                   (copy-record! voices 0 voices from)
                   (+ (get-field voices 0 :phase)
                      (get-field voices 0 :gain)
                      (get-field voices 0 :line 0)
                      (get-field voices 0 :line 1))))
      :params [{:name 'sample :type :float}]
      :controls [{:name 'from :type :int :default 1}]
      :input-samples sine-input-samples})
    (process-case
     ;; Tuple values, N6: construction and `let` destructuring, self-contained so
     ;; the case runs on all four targets.
     {:id :tuple-destructuring
      :body '(let [[a b] [sample c]] (+ a (* #dsp/float 0.5 b)))
      :params [{:name 'sample :type :float}]
      :controls [{:name 'c :type :float :default 0.25}]
      :input-samples sine-input-samples})
    (process-case
     ;; The same, read back with the constant-index reader `(nth t i)`.
     {:id :tuple-nth
      :body '(let [t [sample c]] (+ (nth t 0) (* #dsp/float 0.5 (nth t 1))))
      :params [{:name 'sample :type :float}]
      :controls [{:name 'c :type :float :default 0.25}]
      :input-samples sine-input-samples})
    (process-case
     ;; An `if` selecting between matching tuple shapes joins the branches lane
     ;; by lane (R7b). `c` sweeps both sides over the input samples.
     {:id :tuple-if
      :body '(let [[a b] (if (> c #dsp/float 0.0)
                           [sample sample]
                           [c (- #dsp/float 0.0 sample)])]
               (+ a (* #dsp/float 0.5 b)))
      :params [{:name 'sample :type :float}]
      :controls [{:name 'c :type :float :default 0.25}]
      :input-samples sine-input-samples})
    ;; A tuple-returning *process* entry (N6/R7d): the wrapper writes one output
    ;; channel per returned lane, so `:channels 2` and the tuple return agree.
    {:id :tuple-process-output
     :entry :process
     :definition {:dsp/kind :function
                  :name 'dsp_tuple_process_output
                  :params [{:name 'sample :type :float}
                           {:name 'c :type :float}]
                  :process {:input :sample
                            :channels 2
                            :controls [{:name 'c :type :float}]}
                  :return-type [:tuple 2 :float]
                  :body ['[sample (* #dsp/float 0.25 sample)]]}
     :precisions [:f32 :f64]
     :controls [0.5]
     :input-samples sine-input-samples}
    ;; Asymmetric input/output widths (N6/R7e): one input channel, two output
    ;; channels. The two lanes differ, so an output that dropped or reused a
    ;; channel changes a value.
    {:id :asymmetric-channels
     :entry :process
     :definition {:dsp/kind :function
                  :name 'dsp_asymmetric_channels
                  :params [{:name 'sample :type :float}
                           {:name 'c :type :float}]
                  :process {:input :sample
                            :input-channels 1
                            :output-channels 2
                            :controls [{:name 'c :type :float}]}
                  :return-type [:tuple 2 :float]
                  :body ['[(+ sample c) (- sample c)]]}
     :precisions [:f32 :f64]
     :controls [0.25]
     :input-samples sine-input-samples}
    ;; A *tuple parameter* (N6/R7d): the caller passes a tuple value, which is
    ;; flattened into the callee's two lane parameters, and reads the returned
    ;; tuple back lane by lane. The callee swaps the lanes and scales one by the
    ;; same control, so a reordered, dropped, or duplicated lane changes the sum.
    {:id :tuple-parameter
     :entry :process
     :definition {:dsp/kind :function
                  :name 'dsp_tuple_parameter
                  :params [{:name 'sample :type :float}
                           {:name 'c :type :float}]
                  :process {:input :sample
                            :controls [{:name 'c :type :float}]}
                  :return-type :float
                  :body ['(let [out (omkamra.dsp.harness.call-fixture/tuple-swap
                                     [sample c] c)]
                            (+ (nth out 0) (nth out 1)))]}
     :precisions [:f32 :f64]
     :controls [0.5]
     :input-samples sine-input-samples}
    (process-case
     {:id :array-place
      :state [{:name 'store
               :fields [{:name :line :type :float :size 4}
                        {:name :cursor :type :int :init 0}]}]
      :body '(let [buf (:line store)
                   previous (aget buf index)]
               (do (aset buf index sample)
                   (set-field! store :cursor (+ (:cursor store) 1))
                   (+ previous (aget (:line store) index))))
      :params [{:name 'sample :type :float}]
      :controls [{:name 'index :type :int :default 2}]
      :input-samples sine-input-samples})
    (process-case
     {:id :constant-table
      :state [{:name 'wavetable
               :type :float
               :size 5
               :init [0.0 0.25 0.5 0.75 1.0]
               :constant true}]
      :body '(state-load wavetable i)
      :params [{:name 'sample :type :float}]
      :controls [{:name 'i :type :int :default 2}]
      :input-samples sine-input-samples})
    ;; An array of records owning an array field (H5): a constant bank of
    ;; wavetables, read with two dynamic indices folded into one flat index.
    (process-case
     {:id :constant-table-bank
      :state [{:name 'tables
               :size 3
               :constant true
               :fields [{:name :samples
                         :type :float
                         :size 4
                         :init [0.0 0.25 0.5 0.75]}]}]
      :body '(get-field tables bank :samples index)
      :params [{:name 'sample :type :float}]
      :controls [{:name 'bank :type :int :default 2}
                 {:name 'index :type :int :default 3}]
      :input-samples sine-input-samples})
    ;; The writable shape: a bank of buffers plus a per-record scalar, written
    ;; and read through the terse `aget`/`aset` spelling.
    (process-case
     {:id :record-array-buffer
      :state [{:name 'lines
               :size 2
               :fields [{:name :buffer :type :float :size 3
                         :init [0.1 0.2 0.3]}
                        {:name :cursor :type :int :init 0}]}]
      :body '(let [previous (aget lines bank index)]
               (do (aset lines bank index sample)
                   (set-field! lines bank :cursor
                               (+ (get-field lines bank :cursor) 1))
                   previous))
      :params [{:name 'sample :type :float}]
      :controls [{:name 'bank :type :int :default 1}
                 {:name 'index :type :int :default 2}]})
    ;; A process-shaped callee writes its own `:output`, so each call site must be
    ;; handed a region (F2, D57). A region is a call partition of its own, read and
    ;; written through state addressing -- no host region is involved, so every
    ;; target runs this case. The read-back is one frame back, which makes the
    ;; *runtime frame* in the index load-bearing: the region holds what the
    ;; previous frame's call wrote, and a target that dropped the frame term would
    ;; read `offset 1` from a slot nothing ever writes.
    {:id :region-buffers
     :entry :process
     :definition {:dsp/kind :function
                  :name 'region-buffers
                  :params [{:name 'sample :type :float}
                           {:name 'low :type :float}
                           {:name 'high :type :float}]
                  :process {:input :sample
                            :controls [{:name 'low :type :float}
                                       {:name 'high :type :float}]}
                  :return-type :void
                  :body ['(do
                            (with-buffers
                              :lo
                              (omkamra.dsp.harness.call-fixture/region-gain
                               low sample))
                            (with-buffers
                              :hi
                              (omkamra.dsp.harness.call-fixture/region-gain
                               high sample))
                            (buffer-store :output 0 0
                                          (+ (buffer-load :lo 0 1)
                                             (buffer-load :hi 0 1))))]}
     :precisions [:f32 :f64]
     :controls [0.5 0.25]
     :input-samples sine-input-samples}
    ;; The same shape, stereo: a region then holds one sample per channel per
    ;; frame, so the channel is part of the index the target must compute. The
    ;; read-back is one frame back on *both* channels, and the callee's channels
    ;; carry opposite signs, so folding the channel in wrongly flips an output.
    {:id :stereo-region-buffers
     :entry :process
     :definition {:dsp/kind :function
                  :name 'stereo-region-buffers
                  :params [{:name 'sample :type :float}
                           {:name 'low :type :float}
                           {:name 'high :type :float}]
                  :process {:input :sample
                            :channels 2
                            :controls [{:name 'low :type :float}
                                       {:name 'high :type :float}]}
                  :return-type :void
                  :body ['(do
                            (with-buffers
                              :lo
                              (omkamra.dsp.harness.call-fixture/stereo-region-gain
                               low sample))
                            (with-buffers
                              :hi
                              (omkamra.dsp.harness.call-fixture/stereo-region-gain
                               high sample))
                            (buffer-store :output 0 0
                                          (+ (buffer-load :lo 0 1)
                                             (buffer-load :hi 0 1)))
                            (buffer-store :output 1 0
                                          (+ (buffer-load :lo 1 1)
                                             (buffer-load :hi 1 1))))]}
     :precisions [:f32 :f64]
     :controls [0.5 0.25]
     :input-samples sine-input-samples}]
   [(unary-float-case :abs '(abs sample))
    (unary-float-case :floor '(floor sample))
    (unary-float-case :ceil '(ceil sample))
    (unary-float-case :trunc '(trunc sample))
    (unary-float-case :fract '(fract sample))
    (unary-float-case :sqrt '(sqrt sample))
    (unary-float-case :exp '(exp sample))
    (unary-float-case :sin '(sin sample))
    (unary-float-case :cos '(cos sample))
    (unary-float-case :tan '(tan sample))
    (unary-float-case :sinh '(sinh sample))
    (unary-float-case :cosh '(cosh sample))
    (unary-float-case :tanh '(tanh sample))
    (unary-float-case :log '(log sample))
    (unary-float-case :atan '(atan sample))
    (unary-float-case :asin '(asin sample))
    (unary-float-case :acos '(acos sample))
    (binary-float-case :atan2 '(atan2 sample c) -0.5)
    (binary-float-case :pow '(pow sample c) 2.0)
    (unary-float-case :sign '(sign sample))
    (unary-float-case :round '(round sample))
    (binary-float-case :min '(min sample c) 0.5)
    (binary-float-case :max '(max sample c) -0.5)
    (binary-float-case :copysign '(copysign sample c) -1.0)
    (clamp-case :clamp -0.5 0.5)
    ;; Two structurally identical subexpressions, so a kernel that binds the
    ;; shared shape once and one that computes it twice must return the same
    ;; bits.
    (unary-float-case :repeated-subexpression
                      '(+ (* sample #dsp/float 0.5) (* sample #dsp/float 0.5)))
    ;; P2 deliverable 5: reusable DSP library functions called from a process.
    (process-case {:id :library-clip
                   :body '(omkamra.dsp.library.math/clip sample lo hi)
                   :params [{:name 'sample :type :float}]
                   :controls [{:name 'lo :type :float :default -0.5}
                              {:name 'hi :type :float :default 0.5}]})
    (process-case {:id :library-triangular-window
                   :body '(omkamra.dsp.library.math/triangular-window sample)
                   :params [{:name 'sample :type :float}]})
    (int-case :div-zero '(/ a b) 5 0)
    (int-case :div-min-neg1 '(/ a b) -2147483648 -1)
    (int-case :div-neg '(/ a b) -7 3)
    (int-case :rem-neg '(rem a b) -7 3)
    (int-case :rem-flip '(rem a b) 7 -3)
    (int-case :rem-zero '(rem a b) 5 0)
    (int-case :mod-neg '(mod a b) -7 3)
    (int-case :mod-flip '(mod a b) 7 -3)
    (int-case :mod-zero '(mod a b) 5 0)
    ;; WebAssembly has no integer min/max instruction, so each is a `select`
    ;; comparing the same operands; these make that shape reachable on every
    ;; target, where the interpreter is the reference (Bug 14).
    (int-case :min-int '(min a b) 5 3)
    (int-case :max-int '(max a b) 5 3)
    ;; P7: a multi-output module projected by one field, so a record return is
    ;; exercised through the ordinary inlining path on every target.
    {:id :stereo-spread
     :entry :process
     :definition {:dsp/kind :function
                  :name 'stereo-spread-probe
                  :params ['sample 'width 'delay]
                  :return-type :float
                  :process {:controls ['width 'delay]}
                  :body ['(let [out (omkamra.dsp.library.effect/stereo-spread
                                     sample width delay)]
                            (- (nth out 1) (nth out 0)))]}
     :precisions [:f32 :f64]
     :controls [0.7 8.0]
     :input-samples sine-input-samples}
    ;; P11: the reference voice's stereo stage. `pan` returns a `[:tuple 2
    ;; :float]` module (N11), so each channel is projected into the single-float
    ;; process shape the shared catalog carries, exactly as `:stereo-spread` does
    ;; above. The
    ;; position rides the *input* trace (the default `builtin-input-samples`),
    ;; so the sweep crosses -1..1 and beyond, exercising the clamp, instead of
    ;; pinning it to one control value. Two cases, one per channel, so a swap or
    ;; a sign error cannot hide in the projection.
    (process-case {:id :pan-left
                   :body '(let [pair (omkamra.dsp.library.effect/pan #dsp/float 1.0 position)]
                            (nth pair 0))
                   :params [{:name 'position :type :float}]})
    (process-case {:id :pan-right
                   :body '(let [pair (omkamra.dsp.library.effect/pan #dsp/float 1.0 position)]
                            (nth pair 1))
                   :params [{:name 'position :type :float}]})
    ;; P3 done-when: a sine oscillator and an exponential ADSR envelope,
    ;; defined in `omkamra.dsp.library` and only in DSP source.
    (library-case {:id :sine-oscillator
                   :definition-var 'omkamra.dsp.library.oscillator/sine-oscillator
                   :controls [440.0]
                   :input-samples sine-input-samples})
    ;; P7: band-limited oscillators. PolyBLEP corrects the saw's wrap and the
    ;; pulse's two edges; the triangle integrates the band-limited square.
    (library-case {:id :saw-oscillator
                   :definition-var 'omkamra.dsp.library.oscillator/saw-oscillator
                   :controls [440.0]
                   :input-samples sine-input-samples})
    (library-case {:id :pulse-oscillator
                   :definition-var 'omkamra.dsp.library.oscillator/pulse-oscillator
                   :controls [440.0 0.3]
                   :input-samples sine-input-samples})
    (library-case {:id :square-oscillator
                   :definition-var 'omkamra.dsp.library.oscillator/square-oscillator
                   :controls [440.0]
                   :input-samples sine-input-samples})
    (library-case {:id :triangle-oscillator
                   :definition-var 'omkamra.dsp.library.oscillator/triangle-oscillator
                   :controls [440.0]
                   :input-samples sine-input-samples})
    ;; P7: a modulation oscillator and the portable noise sources.
    (library-case {:id :lfo
                   :definition-var 'omkamra.dsp.library.oscillator/lfo
                   :controls [2.0 1]
                   :input-samples sine-input-samples})
    (library-case {:id :white-noise
                   :definition-var 'omkamra.dsp.library.noise/white-noise
                   :controls [7]
                   :input-samples sine-input-samples})
    (library-case {:id :pink-noise
                   :definition-var 'omkamra.dsp.library.noise/pink-noise
                   :controls [7]
                   :input-samples sine-input-samples})
    ;; P7: control-rate helpers, a waveshaper, and cubic interpolation.
    (library-case {:id :smoothing
                   :definition-var 'omkamra.dsp.library.control/smoothing
                   :controls [1.0 0.01]
                   :input-samples sine-input-samples})
    (library-case {:id :slew-limit
                   :definition-var 'omkamra.dsp.library.control/slew-limit
                   :controls [1.0 2.0]
                   :input-samples sine-input-samples})
    (library-case {:id :distortion
                   :definition-var 'omkamra.dsp.library.effect/distortion
                   :controls [4.0]
                   :input-samples sine-input-samples})
    (library-case {:id :cubic-interpolate
                   :definition-var 'omkamra.dsp.library.math/cubic-interpolate
                   :controls [1.0 2.0 3.0 0.5]
                   :input-samples sine-input-samples})
    ;; P7: the remaining library surface.
    (library-case {:id :biquad-multimode
                   :definition-var 'omkamra.dsp.library.filter/biquad-multimode
                   :controls [1000.0 0.7 1]
                   :input-samples sine-input-samples})
    (library-case {:id :ar-envelope
                   :definition-var 'omkamra.dsp.library.envelope/ar-envelope
                   :controls [0.0002 0.0002]
                   :input-samples adr-gate-samples})
    (library-case {:id :linear-adsr
                   :definition-var 'omkamra.dsp.library.envelope/linear-adsr
                   :controls [0.0002 0.0001 0.4 0.0002]
                   :input-samples adr-gate-samples})
    (library-case {:id :chorus
                   :definition-var 'omkamra.dsp.library.delay/chorus
                   :controls [2.0 8.0 0.7]
                   :input-samples sine-input-samples})
    ;; N9: control ramping is now a pure combinator wrapping the voice, so the
    ;; proof lives in the harness fixture namespace rather than the library.
    (library-case {:id :smoothed-gain
                   :definition-var 'omkamra.dsp.harness.library-fixtures/smoothed-gain
                   :controls [0.8]
                   :input-samples sine-input-samples})
    (library-case {:id :slewed-gain
                   :definition-var 'omkamra.dsp.harness.library-fixtures/slewed-gain
                   :controls [0.8]
                   :input-samples sine-input-samples})
    (library-case {:id :sync-oscillator
                   :definition-var 'omkamra.dsp.library.oscillator/sync-oscillator
                   :controls [220.0 2.0]
                   :input-samples sine-input-samples})
    (library-case {:id :exponential-adsr
                   :definition-var 'omkamra.dsp.library.envelope/exponential-adsr
                   :controls [0.0002 0.0001 0.4 0.0002]
                   :input-samples adr-gate-samples})
    (library-case {:id :one-pole-record
                   :definition-var 'omkamra.dsp.harness.library-fixtures/one-pole-record
                   :controls [0.5]
                   :input-samples sine-input-samples})
    ;; §3.1: a record whose struct embeds another struct. The shape is a `.cljc`
    ;; fixture, so the page captures it with its own `dsp/defstruct` macro and
    ;; resolves the reference from its seeded registry, while the JVM resolves it
    ;; through a Var — the same definition from two macro captures, compared by
    ;; the compiler equivalence check. The body reads and writes the nested
    ;; sub-record by path.
    {:id :nested-struct-record
     :entry :process
     :definition
     {:dsp/kind :function
      :name 'nested-struct-record
      :params ['sample 'coefficient]
      :return-type :float
      :state [{:name 'history
               :struct 'omkamra.dsp.harness.library-fixtures/nested-history}]
      :body ['(let [previous (get-field history :pole :previous)]
                (do
                  (set-field! history :pole :previous
                              (+ sample (* coefficient previous)))
                  (set! (:last history) sample)
                  previous))]}
     :precisions [:f32 :f64]
     :controls [0.5]
     :input-samples sine-input-samples}
    ;; P5: circular-buffer delay lines. The vectors cover zero delay, a small
    ;; fractional delay, a delay that wraps the 64-sample buffer over the run,
    ;; and an allpass-interpolated fractional tap.
    (library-case {:id :delay-line-zero
                   :definition-var 'omkamra.dsp.harness.library-fixtures/delay-line-voice
                   :controls [0.0]
                   :input-samples sine-input-samples})
    (library-case {:id :delay-line-unit
                   :definition-var 'omkamra.dsp.harness.library-fixtures/delay-line-voice
                   :controls [1.0]
                   :input-samples sine-input-samples})
    (library-case {:id :delay-line-fractional
                   :definition-var 'omkamra.dsp.harness.library-fixtures/delay-line-voice
                   :controls [4.5]
                   :input-samples sine-input-samples})
    (library-case {:id :delay-line-wrap
                   :definition-var 'omkamra.dsp.harness.library-fixtures/delay-line-voice
                   :controls [30.25]
                   :input-samples sine-input-samples})
    (library-case {:id :allpass-delay-line
                   :definition-var 'omkamra.dsp.harness.library-fixtures/allpass-delay-line-voice
                   :controls [4.5]
                   :input-samples sine-input-samples})
    ;; P11b: the library's musical-length feedback delay. An impulse trace makes
    ;; the echo timing legible: silence, then the echo at `time`, then the
    ;; feedback repeats.
    (library-case {:id :feedback-delay
                   :definition-var 'omkamra.dsp.library.delay/feedback-delay
                   :controls [6.0 0.5 0.5]
                   :input-samples impulse-samples})
    ;; P6b: the delay line as a *module*, called twice with different delays, so
    ;; the two buffers must be independent.
    (library-case {:id :delay-line-pair-voice
                   :definition-var 'omkamra.dsp.harness.library-fixtures/delay-line-pair-voice
                   :controls [4.5]
                   :input-samples sine-input-samples})
    ;; P6 done-when: a stateful biquad and a stateful ADSR envelope composed into
    ;; one voice module, exercised on all four targets.
    (library-case {:id :filter-voice
                   :definition-var 'omkamra.dsp.harness.library-fixtures/filter-voice
                   :controls [2000.0 0.7 0.0002 0.0001 0.4 0.0002]
                   :input-samples adr-gate-samples})
    ;; P6 multi-output: a module returning a named record of three signals.
    (library-case {:id :svf-voice
                   :definition-var 'omkamra.dsp.harness.library-fixtures/svf-voice
                   :controls [500.0 0.7]
                   :input-samples sine-input-samples})
    ;; P6: a stateful module composed through calls. Each call site owns its own
    ;; state, so the voice's two one-poles are independent.
    (library-case {:id :one-pole-voice
                   :definition-var 'omkamra.dsp.harness.library-fixtures/one-pole-voice
                   :controls [0.5]
                   :input-samples sine-input-samples})
    ;; Nested ownership: a state-free module that itself owns two one-poles.
    (library-case {:id :one-pole-pair-voice
                   :definition-var 'omkamra.dsp.harness.library-fixtures/one-pole-pair-voice
                   :controls [0.5]
                   :input-samples sine-input-samples})]))

(def function-cases
  [{:id :float-arithmetic
    :entry :function
    :definition {:dsp/kind :function
                 :name 'float-arithmetic
                 :params ['a 'b]
                 :return-type :float
                 :body ['(+ (* a b) (- a b))]}
    :precisions [:f32 :f64]
    :vectors [[1.0 2.0] [-3.5 0.25] [0.0 0.0] [10.0 0.125]]}
   {:id :float-comparison
    :entry :function
    :definition {:dsp/kind :function
                 :name 'float-comparison
                 :params ['a 'b]
                 :return-type :boolean
                 :body ['(and (>= a b) (not (= a b)))]}
    :precisions [:f32 :f64]
    :vectors [[1.0 0.0] [0.0 1.0] [2.0 2.0] [-1.0 -2.0]]}
   {:id :boolean-logic
    :entry :function
    :definition {:dsp/kind :function
                 :name 'boolean-logic
                 :params [{:name 'a :type :boolean}
                          {:name 'b :type :boolean}]
                 :return-type :boolean
                 :body ['(or (and a (not b)) (and (not a) b))]}
    :precisions [:f32]
    :vectors [[true false] [false true] [true true] [false false]]}
   {:id :integer-sum
    :entry :function
    :definition {:dsp/kind :function
                 :name 'integer-sum
                 :params [{:name 'count :type :int}]
                 :return-type :int
                 :body ['(let [index 0 total 0]
                           (do
                             (while (< index count)
                               (do
                                 (set! total (+ total index))
                                 (set! index (+ index 1))))
                             total))]}
    :precisions [:f32]
    :vectors [[0] [1] [4] [10]]}
   {:id :bounded-loop-control
    :entry :function
    :definition {:dsp/kind :function
                 :name 'bounded-loop-control
                 :params [{:name 'count :type :int}]
                 :return-type :int
                 :body ['(let [index 0 total 0]
                           (do
                             (while (< index count)
                               (do
                                 (set! index (+ index 1))
                                 (if (= index 3)
                                   (continue)
                                   (if (= index 6)
                                     (break)
                                     (set! total (+ total index)))))
                               {:max-iterations 10})
                             total))]}
    :precisions [:f32]
    :vectors [[0] [1] [4] [12]]}
   {:id :integer-conversion
    :entry :function
    :definition {:dsp/kind :function
                 :name 'integer-conversion
                 :params ['sample]
                 :return-type :float
                 :body ['(int->float (+ (float->int sample) 2))]}
    :precisions [:f32 :f64]
    :vectors [[3.9] [-2.7] [0.0] [5.25]]}
   {:id :bitwise-and
    :entry :function
    :definition {:dsp/kind :function
                 :name 'bitwise-and
                 :params [{:name 'a :type :int} {:name 'b :type :int}]
                 :return-type :int
                 :body ['(bit-and a b)]}
    :precisions [:f32]
    :vectors [[-1 255] [12345 6789] [0 0] [2147483647 -1]]}
   {:id :bitwise-or
    :entry :function
    :definition {:dsp/kind :function
                 :name 'bitwise-or
                 :params [{:name 'a :type :int} {:name 'b :type :int}]
                 :return-type :int
                 :body ['(bit-or a b)]}
    :precisions [:f32]
    :vectors [[1 2] [-1 0] [1073741824 1073741823] [256 15]]}
   {:id :bitwise-xor
    :entry :function
    :definition {:dsp/kind :function
                 :name 'bitwise-xor
                 :params [{:name 'a :type :int} {:name 'b :type :int}]
                 :return-type :int
                 :body ['(bit-xor a b)]}
    :precisions [:f32]
    :vectors [[-1 -1] [255 15] [-2147483648 2147483647] [0 0]]}
   {:id :bitwise-not
    :entry :function
    :definition {:dsp/kind :function
                 :name 'bitwise-not
                 :params [{:name 'a :type :int}]
                 :return-type :int
                 :body ['(bit-not a)]}
    :precisions [:f32]
    :vectors [[0] [-1] [2147483647] [-2147483648]]}
   {:id :bitwise-shift-left
    :entry :function
    :definition {:dsp/kind :function
                 :name 'bitwise-shift-left
                 :params [{:name 'a :type :int} {:name 'b :type :int}]
                 :return-type :int
                 :body ['(bit-shift-left a b)]}
    :precisions [:f32]
    :vectors [[1 31] [1 33] [-1 3] [123456 7] [1 -1]]}
   {:id :bitwise-shift-right
    :entry :function
    :definition {:dsp/kind :function
                 :name 'bitwise-shift-right
                 :params [{:name 'a :type :int} {:name 'b :type :int}]
                 :return-type :int
                 :body ['(bit-shift-right a b)]}
    :precisions [:f32]
    :vectors [[-1 1] [-8 2] [2147483647 31] [256 33]]}
   {:id :bitwise-unsigned-shift-right
    :entry :function
    :definition {:dsp/kind :function
                 :name 'bitwise-unsigned-shift-right
                 :params [{:name 'a :type :int} {:name 'b :type :int}]
                 :return-type :int
                 :body ['(unsigned-bit-shift-right a b)]}
    :precisions [:f32]
    :vectors [[-1 0] [-1 1] [-2147483648 31] [256 33] [-1 -1]]}
   ;; P11/D35: the pitch-domain conversion the reference voice depends on. It
   ;; was JVM-only (`tests/library.clj`); a function case puts it in the shared
   ;; catalog, so the interpreter and every backend agree on it, browser
   ;; included.
   {:id :pitch->frequency
    :entry :function
    :definition-var 'omkamra.dsp.library.pitch/pitch->frequency
    :precisions [:f32 :f64]
    :vectors [[69.0 0.0 0.0 440.0 69.0]
              [60.0 0.0 0.0 440.0 69.0]
              [69.0 200.0 0.0 440.0 69.0]
              [69.0 0.0 -100.0 440.0 69.0]
              [57.0 -50.0 25.0 432.0 69.0]]}
   ;; D48: three or more operands fold left at lowering, so the IR stays
   ;; two-operand and each backend renders the fold it always did. The vectors
   ;; cover each fold direction: `-` and `/` are the ones a different grouping
   ;; would get wrong.
   {:id :variadic-operators
    :entry :function
    :definition {:dsp/kind :function
                 :name 'variadic-operators
                 :params ['x 'y 'z]
                 :return-type :float
                 :body ['(+ (+ x y z) (- x y z) (* x y z) (/ x y z))]}
    :precisions [:f32 :f64]
    :vectors [[1.5 2.0 4.0] [-1.0 0.5 2.0] [2.0 -3.0 0.5] [0.25 8.0 -0.5]]}
   {:id :variadic-logical-and-bitwise
    :entry :function
    :definition {:dsp/kind :function
                 :name 'variadic-logical-and-bitwise
                 :params [{:name 'a :type :int} {:name 'b :type :int}
                          {:name 'c :type :int}]
                 :return-type :int
                 :body ['(if (and (> a b) (< b c) (> c 8))
                           (bit-or (bit-and a b) (bit-xor b c))
                           (bit-and a b c))]}
    :precisions [:f32]
    :vectors [[1 2 4] [15 7 3] [255 240 16] [0 0 0] [-1 -2 -3]]}])

(def cases process-cases)

(def all-cases (into (vec process-cases) function-cases))

(defn function-case?
  [case]
  (= :function (:entry case)))

(defn case-blocks
  [case]
  (or (:blocks case) block-lengths))

(defn case-by-id
  [id]
  (or (some #(when (= id (:id %)) %) all-cases)
      (throw (ex-info "Unknown DSP conformance case"
                      {:case id
                       :available (mapv :id all-cases)}))))

(defn input-samples
  "Return deterministic input samples for one conformance block."
  [precision case block frames]
  ((:input-samples case) precision block frames))

(defn lane-samples
  "Return per-frame lane values for one conformance block."
  [precision case block frames]
  ((:lane-samples case) precision block frames))
