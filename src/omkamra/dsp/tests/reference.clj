(ns omkamra.dsp.tests.reference
  "The P11 reference synthesizer acceptance fixture: the instrument and its
  modulation matrix.

  The oracle is the reference interpreter hosting the same pool, exactly as for
  the P10 synth runtime: the matrix and the render loop are host code, so the
  JVM pool must produce the interpreter's samples bit for bit. The matrix is
  data, so its sources are checked one at a time, and every stated property
  carries a negative twin — a second run that must differ, or an identical run
  that must not — so nothing passes vacuously."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.dsp.graph :as graph]
            [omkamra.dsp.harness.conformance :as conformance]
            [omkamra.dsp.harness.fixtures :refer [allocated-bytes
                                                  follow-amount
                                                  thread-allocation-meter]]
            [omkamra.dsp.ir :as ir]
            [omkamra.dsp.library-registry :as library]
            [omkamra.dsp.source :as source]
            [omkamra.dsp.hosts.jvm :as host]
            [omkamra.dsp.instrument.program :as inst-program]
            [omkamra.dsp.modulation :as modulation]
            [omkamra.dsp.instrument :as inst]
            [omkamra.dsp.library.effect]
            [omkamra.dsp.reference :as reference]
            [omkamra.dsp.synth.pool :as pool]
            [omkamra.dsp.examples.reference-synth :as ref]))

(deftest the-reference-instrument-declares-its-own-definitions
  ;; A browser has no runtime namespace resolution (T7), so the reference synth
  ;; hands the page its own definitions by qualified id. Those ids must be the
  ;; ones the linker derives from each definition's own namespace: a
  ;; same-namespace call resolves to nothing otherwise — and, because the JVM
  ;; resolves through Vars, nothing on this side would notice.
  (let [declared (set (keys ref/definitions))]
    (is (contains? declared 'omkamra.dsp.examples.reference-synth/reference-voice)
        "the voice is among the definitions the instrument declares")
    (is (= declared
           (set (map (fn [[id definition]]
                       (symbol (str (get-in definition [:source :namespace]))
                               (name id)))
                     ref/definitions)))
        "every declared id is its own definition's namespace-qualified id")))

(deftest the-reference-instrument-source-is-sci-evaluable
  ;; The "with SCI" half of the instrument's portability: its *own* source — read
  ;; back from the `.cljc` it is written in, not transcribed — compiles the same
  ;; way through SCI as through the JVM's reader and macros. One text, two front
  ;; ends, the same program; that is what makes the source portable rather than a
  ;; copy of it.
  ;;
  ;; Checked on the JVM as well as in the page: here both the native evaluator
  ;; and SCI run on the JVM, where both readers keep a literal's type. The page
  ;; runs the same text through SCI in a browser, where the spelling is recovered
  ;; from the source text instead (D91) — `source equivalence` carries it as a
  ;; case.
  (let [source-text (conformance/portable-definition-source
                     "omkamra/dsp/examples/reference_synth.cljc"
                     'dsp.reference-source
                     '[[omkamra.dsp :as dsp] [omkamra.dsp.combinators :as comb]])
        definition 'dsp.reference-source/reference-voice
        build (fn [evaluator]
                (let [{evaluated :definition definitions :definitions}
                      (case evaluator
                        :native (conformance/native-evaluate source-text
                                                             {:definition definition})
                        :sci (source/evaluate source-text
                                              {:definition definition
                                               :namespaces library/library-bundle}))
                      unit (source/link-definition evaluated {:definitions definitions})]
                  (ir/canonical-text (ir/lower-process unit {:channels 2}))))]
    (is (= (build :native) (build :sci))
        "SCI and the JVM's own reader produce the same program from one source")))

;; ---------------------------------------------------------------------------
;; Helpers
;; ---------------------------------------------------------------------------

(defn- planar-output
  "A fresh planar f32 block, two channels of `frames` samples."
  [frames]
  (into-array (Class/forName "[F") [(float-array frames) (float-array frames)]))

(defn- render-live-phrase
  "Play `events` through a live reference instrument, returning the two channels
  as vectors of raw f32 bits.

  Raw bits rather than numbers, because the comparison is exact: bits are
  NaN-equal as NaN and distinguish +0.0 from -0.0.

  Events are `[:on note velocity]`, `[:off note]`, `[:controller n value]`,
  `[:pan index value]`, and `[:render frames]`."
  [instrument events]
  (let [block (planar-output 512)
        left (java.util.ArrayList.)
        right (java.util.ArrayList.)]
    (doseq [[event & args] events]
      (case event
        :on (ref/note-on! instrument (first args) (second args))
        :off (ref/note-off! instrument (first args))
        :controller (ref/set-controller! instrument (first args) (second args))
        :pan (ref/set-pan! instrument (first args) (second args))
        :effect (ref/set-effect-control! instrument (first args) (second args))
        :render (let [frames (first args)]
                  (ref/render! instrument block frames)
                  (dotimes [index frames]
                    (.add left (Float/floatToRawIntBits
                                (aget ^floats (aget ^objects block 0) index)))
                    (.add right (Float/floatToRawIntBits
                                 (aget ^floats (aget ^objects block 1) index)))))))
    {:left (vec left) :right (vec right)}))

(defn- render-phrase
  "Play `events` through a fresh reference instrument on `target`.

  Containment is off: a filter that runs away must surface as a non-finite
  sample, not be silenced by the `:reset` policy one whole block at a time."
  [target events]
  (render-live-phrase (ref/reference-synth {:target target :containment :off})
                      events))

(defn- audible?
  "True when a channel has any non-zero sample."
  [bits]
  (boolean (some #(not (zero? (int %))) bits)))

(defn- bits->floats
  "Decode a channel's raw f32 bits into doubles."
  [bits]
  (mapv #(double (Float/intBitsToFloat (int %))) bits))

(defn- count-calls
  "How many times the fully-qualified `id` appears as a call head in a body."
  [form id]
  (cond
    (seq? form) (+ (if (= id (first form)) 1 0)
                   (reduce + (map #(count-calls % id) form)))
    (coll? form) (reduce + (map #(count-calls % id) form))
    :else 0))

;; ---------------------------------------------------------------------------
;; The instrument
;; ---------------------------------------------------------------------------

(deftest the-reference-instrument-renders-a-phrase
  (let [silent (render-phrase :interpreter [[:render 128]])
        held (render-phrase :interpreter [[:on 60 0.8] [:render 128] [:render 128]])]
    (is (not (audible? (:left silent))) "nothing sounds before a note")
    (is (audible? (:left held)) "a held note sounds")
    (is (audible? (:right held)) "and it reaches both channels")))

(deftest interpreter-and-jvm-agree-on-the-reference-instrument
  (let [phrase [[:on 60 0.8] [:render 64] [:render 64]
                [:controller 1 0.7] [:render 64]
                [:on 64 0.6] [:render 64]
                [:off 60] [:render 64] [:off 64] [:render 64]]
        expected (render-phrase :interpreter phrase)
        actual (render-phrase :jvm phrase)]
    (is (audible? (:left expected))
        "the phrase has audio, so the comparison is not vacuous")
    (is (= expected actual))))

(deftest a-full-pool-steals-a-voice
  (let [instrument (ref/reference-synth {:target :interpreter})
        capacity (:capacity instrument)]
    (dotimes [offset (inc capacity)]
      (ref/note-on! instrument (+ 60 offset) 0.8))
    (let [stats (pool/pool-stats (:pool instrument))]
      (is (= (inc capacity) (:note-ons stats)))
      (is (>= (:steals stats) 1) "the ninth note takes a voice from the first"))))

(deftest the-unison-bank-calls-three-detuned-copies
  (let [bank @#'omkamra.dsp.examples.reference-synth/oscillator-bank
        unison @#'omkamra.dsp.examples.reference-synth/unison-oscillator-bank
        id (graph/definition-id bank)]
    (is (= 3 (count-calls (:body unison) id))
        "unison emits one call per copy")
    (is (= 1 (count-calls (:body bank) 'omkamra.dsp.library.oscillator/saw-oscillator))
        "and the bank itself calls its saw once, so the count is real")))

;; ---------------------------------------------------------------------------
;; The modulation matrix
;; ---------------------------------------------------------------------------

(defn- matrix-run
  [events]
  (render-phrase :interpreter (vec (concat events [[:render 128] [:render 128]]))))

(deftest every-matrix-source-changes-the-render
  (testing "each source has a value that changes the audio"
    (doseq [[label a b]
            [[:velocity [[:on 60 0.2]] [[:on 60 1.0]]]
             [:note [[:on 48 0.8]] [[:on 72 0.8]]]
             [:mod-wheel [[:on 60 0.8]] [[:on 60 0.8] [:controller 1 0.9]]]
             [:controller-74 [[:on 60 0.8]] [[:on 60 0.8] [:controller 74 1.0]]]]]
      (is (audible? (:left (matrix-run a))) (str label " renders audio"))
      (is (not= (matrix-run a) (matrix-run b)) (str label " changes the render"))))
  (testing "and a repeat of the same events is identical, so the difference is the source's"
    (is (= (matrix-run [[:on 60 0.8] [:controller 1 0.9]])
           (matrix-run [[:on 60 0.8] [:controller 1 0.9]])))))

(deftest the-stereo-voice-pans
  (let [center (matrix-run [[:on 60 0.8]])
        left (matrix-run [[:on 60 0.8] [:pan 0 -1.0]])
        right (matrix-run [[:on 60 0.8] [:pan 0 1.0]])]
    (is (= (:left center) (:right center))
        "a centred voice reaches both channels equally")
    (is (audible? (:left left)))
    (is (not (audible? (:right left))) "hard left is silent on the right")
    (is (not (audible? (:left right))) "hard right is silent on the left")
    (is (audible? (:right right)))))

;; ---------------------------------------------------------------------------
;; The post-mix chain
;; ---------------------------------------------------------------------------

(deftest the-post-mix-chain-changes-the-output
  (let [phrase [[:on 60 0.8] [:render 128] [:render 128]]
        with-chain (render-phrase :interpreter phrase)
        without-chain (render-live-phrase
                       (ref/build-instrument (inst/instrument ref/description)
                                             {:target :interpreter})
                       phrase)]
    (is (audible? (:left with-chain)))
    (is (audible? (:left without-chain)))
    (is (not= with-chain without-chain)
        "the post-mix effects are audible against the same voice without them")))

(deftest a-post-mix-control-is-a-shared-parameter
  ;; The post-mix chain's controls are instrument-level `:shared` parameters, so
  ;; setting one is setting the same cell the pool holds for its voices.
  (let [instrument (ref/reference-synth {:target :interpreter})
        pool (:pool instrument)]
    (is (= 0.35 (pool/shared-parameter-value pool :chorus-mix)))
    (is (= :shared (:scope (pool/parameter-slot pool :chorus-mix))))
    (ref/set-effect-control! instrument 'chorus-mix 0.9)
    (is (= 0.9 (pool/shared-parameter-value pool :chorus-mix))
        "the post-mix control is the pool's shared parameter")))

(deftest a-post-mix-control-changes-the-output
  (let [dry (render-phrase :interpreter
                           [[:on 60 0.8] [:effect 'chorus-mix 0.0]
                            [:render 128] [:render 128]])
        wet (render-phrase :interpreter
                           [[:on 60 0.8] [:effect 'chorus-mix 1.0]
                            [:render 128] [:render 128]])]
    (is (audible? (:left dry)))
    (is (not= dry wet) "the chorus mix changes the render")
    (testing "and the same setting reproduces it, so the difference is the control's"
      (is (= wet (render-phrase :interpreter
                                [[:on 60 0.8] [:effect 'chorus-mix 1.0]
                                 [:render 128] [:render 128]]))))))

(deftest the-post-mix-chain-is-one-multi-channel-instance
  ;; N2: a stereo voice used to get one independent mono bus per channel, so no
  ;; effect could ever cross channels — and a mono-to-stereo effect had nowhere
  ;; to widen. It is now one instance whose input and output are both the pooled
  ;; frame's width.
  (let [synth (ref/reference-synth {:target :interpreter})]
    (is (some? (:bus synth))
        "a stereo voice gets **one** bus instance, not one per channel")
    (is (= 2 (:bus-output-channels synth))
        "whose output is the stereo frame")
    (is (= 2 (count (:pool-scratch synth)))
        "and the pool renders into a scratch of its own width")
    (is (= 7 (count (:bus-control-names synth)))
        "the chain exposes the effects' global controls")))

(deftest interpreter-and-jvm-agree-with-post-mix-controls
  (let [phrase [[:on 60 0.8]
                [:effect 'chorus-mix 0.9] [:effect 'post-drive 3.0]
                [:render 128] [:render 64]
                [:off 60] [:render 128]]
        expected (render-phrase :interpreter phrase)
        actual (render-phrase :jvm phrase)]
    (is (audible? (:left expected)))
    (is (= expected actual))))

;; ---------------------------------------------------------------------------
;; Determinism and real-time behavior
;; ---------------------------------------------------------------------------

(deftest block-size-does-not-change-the-render
  (let [phrase (fn [block]
                 (vec (concat [[:on 60 0.8] [:controller 74 0.5]]
                              (repeat 4 [:render block]))))
        whole (render-phrase :interpreter (phrase 64))
        split (render-phrase :interpreter
                             (vec (concat [[:on 60 0.8] [:controller 74 0.5]]
                                          (repeat 8 [:render 32]))))]
    (is (audible? (:left whole)))
    (is (= whole split))))

(deftest the-filter-stays-stable-under-extreme-modulation
  ;; Drive every modulation source to its extreme and let the filter, envelopes,
  ;; and delay ring: nothing may go non-finite or run away. The voice clamps the
  ;; SVF cutoff below a sixth of the sample rate and its damping above zero,
  ;; which is the stability bound; this is the end-to-end version of that.
  (let [phrase [[:on 60 1.0]
                [:controller 1 1.0]
                [:controller 74 1.0]
                [:render 128] [:render 128] [:render 128] [:render 128]
                [:on 72 1.0] [:render 128] [:render 128]
                [:on 84 1.0] [:render 128]
                [:off 60] [:off 72] [:off 84]
                [:render 128] [:render 128] [:render 128] [:render 128]]
        {:keys [left right]} (render-phrase :interpreter phrase)
        values (concat (bits->floats left) (bits->floats right))]
    (is (audible? left))
    (is (every? #(Double/isFinite (double %)) values)
        "extreme modulation must not produce a non-finite sample")
    (is (< (reduce max 0.0 (map #(Math/abs (double %)) values)) 8.0)
        "and must not run away")))

(deftest the-reference-voice-ramps-its-modulated-controls
  ;; Zipper noise is a discontinuity when a control steps at a block boundary.
  ;; N9 moved the ramp out of the kernel and into `comb/smooth` wrappers: the
  ;; reference voice is a chain of derived definitions, each owning one
  ;; `<control>-ramped` float state slot the matrix's block-rate change moves one
  ;; step per frame. The ramp mechanism itself is tested by the automation suite.
  (let [state-names
        (fn state-names [definition seen]
          (when (and (map? definition)
                     (not (contains? seen (graph/definition-id definition))))
            (let [seen (conj seen (graph/definition-id definition))]
              (concat (map :name (:state definition))
                      (mapcat #(state-names % seen)
                              (vals (:dsp/dependencies definition)))))))
        states (set (remove nil? (state-names @#'ref/reference-voice #{})))
        controls (map :name (get-in @#'ref/reference-voice [:process :controls]))]
    (doseq [target [:cutoff :resonance :pulse-width]]
      (is (contains? states (symbol (str (name target) "-ramped")))
          (str target " is wrapped by a comb/smooth state slot")))
    (is (not (contains? states 'pan-ramped))
        "pan is host-set and left bare, so a hard pan reaches silence")
    (is (some #{'cutoff} controls)
        "the raw control is still the target a host sets")))

(deftest control-names-normalize-to-symbols
  ;; The spelling question — symbol or keyword? — is answered by accepting both
  ;; and folding them into the one token the kernel uses: a symbol. The transform
  ;; is idempotent and accepts every spelling the layers produce.
  (doseq [spelling ['rate :rate "rate" {:name :rate} (list 'quote 'rate)]]
    (is (= 'rate (graph/normalize-control-name spelling)))
    (is (= 'rate (graph/normalize-control-name
                  (graph/normalize-control-name spelling)))))
  (is (thrown? clojure.lang.ExceptionInfo
               (graph/normalize-control-name 42))
      "a number is not a name")
  (testing "an argument that is not a name is a literal or an expression, kept"
    (is (= 'rate (graph/normalize-control-argument :rate)))
    (is (= 'rate (graph/normalize-control-argument 'rate)))
    (is (= 0.5 (graph/normalize-control-argument 0.5)))
    (is (= '(+ rate 1.0) (graph/normalize-control-argument '(+ rate 1.0))))))

(deftest with-bus-effect-accepts-a-keyword-or-a-symbol-alike
  ;; The surface lets the reader choose; the stored value is canonical either
  ;; way. Keywords are safe here because the DSP language has no keyword literal
  ;; (`ir` lowers only numbers and booleans as constants), so a keyword in an
  ;; argument is unambiguously a control reference.
  (let [build (fn [argument]
                (-> (inst/instrument {:id :test})
                    (inst/with-bus-effect omkamra.dsp.library.effect/distortion
                      [argument])))
        keyword-value (build :drive)
        symbol-value (build 'drive)]
    (is (= ['drive] (:arguments (first (inst/effects keyword-value))))
        "with-bus-effect stores the canonical symbol, whatever the spelling")
    (is (= symbol-value keyword-value)
        "the two spellings build the same instrument value")
    (let [bus (inst-program/lower-bus keyword-value)]
      (is (= '[sample drive] (:params bus)))
      (is (= '[drive] (mapv :name (get-in bus [:process :controls])))))
    (testing "and a hand-built value with a keyword is lowered the same way"
      (let [hand-built (assoc-in (inst/instrument {:id :test})
                                 [:effects]
                                 [{:effect omkamra.dsp.library.effect/distortion
                                   :arguments [:drive]}])]
        (is (= '[sample drive] (:params (inst-program/lower-bus hand-built))))))))

(deftest the-reference-instrument-does-not-allocate-in-the-audio-path
  ;; The audio path is the pool plus the bus. The matrix is applied on the
  ;; control step, off the audio thread, and its state is data (M3), so it is
  ;; measured separately rather than folded into the audio bound.
  (if-let [meter (thread-allocation-meter)]
    (let [instrument (ref/reference-synth {:target :jvm})
          block (planar-output 128)
          cycle! (fn []
                   (ref/note-on! instrument 60 0.8)
                   (inst-program/render! instrument block 128)
                   (ref/note-off! instrument 60)
                   (inst-program/render! instrument block 128))
          _ (dotimes [_ 2000] (cycle!))
          iterations 1000
          bytes (allocated-bytes meter (fn [] (dotimes [_ iterations] (cycle!))))
          ;; The audio path per cycle, measured at ~1.2 KB; the allowance is
          ;; deliberately below the class of mistake it guards: the reflective
          ;; planar `aget` this test caught was ~390 KB per cycle.
          allowance (* 4096 iterations)]
      (is (<= bytes allowance)
          (str "allocated " bytes " bytes over " iterations " cycles ("
               (double (/ bytes (double iterations))) " per cycle)"))
      (testing "the matrix step allocates nothing of its own (M3b/M3b')"
        ;; Two claims, and the second is the one with teeth.
        ;;
        ;; The step does not allocate per *access*: it reaches for hinted
        ;; `aget`/`aset` rather than the `Object`-indexed `read-at`/`write-at`,
        ;; each of which spends a box -- a few hundred a step, which was the
        ;; entire budget (89 KB/step before this, 11 KB with the arrays but the
        ;; Var accessors). What is left is the *pool's*: `read-controls!`
        ;; allocates about 3 bytes per call, measurable with no step at all, and
        ;; the step calls it twice per voice per step.
        ;;
        ;; So the real claim is not "under some constant" -- a constant can be
        ;; lowered -- but that the matrix's own work adds nothing, whatever the
        ;; matrix says. An *empty* matrix is that control: same loops, same pool
        ;; calls, no routes.
        (let [pool (:pool instrument)
              empty-step (modulation/instrument-step [] (:scopes instrument))
              n 20000
              ;; Warm each path before measuring it. This is a *steady-state*
              ;; budget, and the first several thousand calls of a fresh closure
              ;; run interpreted, where a box the matrix never keeps inflates the
              ;; number without saying anything about the matrix. The loop is the
              ;; measured one, so a real per-step allocation -- which no compiler
              ;; can eliminate, because it escapes -- is still caught.
              per-step (fn [f]
                         (f)                      ; warm, then measure the same loop
                         (/ (double (allocated-bytes meter f)) n))
              matrix-bytes (per-step (fn [] (dotimes [_ n]
                                              (reference/apply-modulation! instrument))))
              baseline-bytes (per-step (fn [] (dotimes [_ n] (empty-step pool))))]
          (is (<= matrix-bytes 64)
              (str "the matrix step allocated " matrix-bytes " bytes per step"))
          (is (< (- matrix-bytes baseline-bytes) 8.0)
              (str "the reference matrix's step cost " matrix-bytes
                   " bytes against an empty matrix's " baseline-bytes
                   " -- the matrix must add nothing per step"))))
      (testing "and the bound has teeth: the interpreter host is far above it"
        (let [interpreter (ref/reference-synth {:target :interpreter})
              ;; The interpreter's IR evaluation allocates gigabytes per cycle,
              ;; so a couple of cycles already dwarf the allowance; running more
              ;; only makes the suite slow.
              _ (dotimes [_ 2]
                  (ref/note-on! interpreter 60 0.8)
                  (inst-program/render! interpreter block 128)
                  (ref/note-off! interpreter 60)
                  (inst-program/render! interpreter block 128))
              reference-bytes (allocated-bytes
                               meter
                               (fn []
                                 (dotimes [_ 2]
                                   (ref/note-on! interpreter 60 0.8)
                                   (inst-program/render! interpreter block 128)
                                   (ref/note-off! interpreter 60)
                                   (inst-program/render! interpreter block 128))))]
          (is (> reference-bytes allowance)
              (str "the interpreter host allocates " reference-bytes
                   " bytes, which must exceed the " allowance " byte allowance")))))
    (is true "thread allocation measurement is unavailable on this JVM")))

(deftest a-fused-reference-instrument-renders-what-a-plain-one-renders
  ;; F2's acceptance. The reference voice is stereo *and* process-shaped -- it
  ;; writes its own `:output` -- so fusing it exercises the whole path: a
  ;; per-slot region, the frame a region-writing callee needs, and the stereo
  ;; sum. A fused pool must render exactly what a plain pool renders, on the JVM
  ;; and on the interpreter that is its oracle (the interpreter kernel runs
  ;; fused pools too, so a fused pool on any host has an oracle at all, D59).
  (let [render (fn [target fusion]
                 (let [description (cond-> ref/description
                                     fusion (assoc :capacity 2))
                       pool (host/synth-pool
                             (host/compile-synth
                              description
                              (cond-> {:target target :precision :f32}
                                fusion (assoc :fusion fusion))))
                       output (planar-output 64)]
                   (pool/note-on! pool 60 1.0)
                   (pool/note-on! pool 64 1.0)
                   (dotimes [_ 3] (pool/render! pool output 64 48000.0))
                   (mapv (fn [channel] (vec (aget output channel))) [0 1])))]
    (doseq [target [:interpreter :jvm]]
      (let [plain (render target nil)
            fused (render target {:slots 2})]
        (is (= plain fused)
            (str (name target) ": a fused instrument is its plain instrument"))
        (is (some #(not= 0.0 %) (first plain))
            (str (name target) ": and the block is audible"))))
    (is (= (render :interpreter {:slots 2}) (render :jvm {:slots 2}))
        "the interpreter is the oracle for the JVM's fused instrument")))

(defn- block-samples
  "Every sample of a planar block, channel by channel."
  [block]
  (mapcat (fn [channel] (vec (aget ^objects block channel))) [0 1]))

(defn- all-finite?
  [samples]
  (every? (fn [sample] (Double/isFinite (double sample))) samples))

(deftest the-post-mix-chain-contains-a-non-finite-runaway
  ;; 2.3: the voice pool contains a runaway *voice*, but the post-mix chain had
  ;; no such rail, so a bus whose own state went non-finite reached the host
  ;; output. `:post-drive` is a bus control, so forcing it non-finite drives the
  ;; chain's distortion non-finite and the policy decides what the host hears.
  ;; The `:off` arm is the check's teeth: without the rail the samples really do
  ;; arrive non-finite.
  (let [runaway (fn [containment precision]
                  (let [instrument (ref/reference-synth {:target :jvm
                                                         :containment containment
                                                         :precision precision})
                        block (if (= :f64 precision)
                                (into-array (Class/forName "[D")
                                            [(double-array 128) (double-array 128)])
                                (planar-output 128))]
                    (ref/set-effect-control! instrument :post-drive Double/NaN)
                    (ref/note-on! instrument 60 1.0)
                    (inst-program/render! instrument block 128)
                    block))]
    (is (false? (all-finite? (block-samples (runaway :off :f32))))
        "with containment off a non-finite bus block reaches the host")
    (is (true? (all-finite? (block-samples (runaway :sanitize :f32))))
        "the sanitize policy contains every sample of a runaway bus block")
    (is (true? (all-finite? (block-samples (runaway :reset :f32))))
        "the reset policy contains a runaway bus block")
    (is (true? (all-finite? (block-samples (runaway :reset :f64))))
        "the f64 bus path contains a runaway bus block too"))
  ;; 1.3: the *compiled bundle's* policy is the default, so a host that passes no
  ;; `:containment` option -- a browser host is the one that does not -- still
  ;; honours what the bundle was compiled with.
  (testing "the compiled bundle's containment is the default"
    (let [program (inst-program/compile-instrument ref/reference-instrument
                                                   {:target :jvm
                                                    :containment :off})
          live (inst-program/instrument-pool program {})
          block (planar-output 128)]
      (ref/set-effect-control! live :post-drive Double/NaN)
      (ref/note-on! live 60 1.0)
      (inst-program/render! live block 128)
      (is (some (fn [sample] (not (Double/isFinite (double sample))))
                (block-samples block))
          "a bundle compiled with :off must not be contained by a default :reset")))
  ;; 1.3: `:reset` re-seeds the chain, so the *next* block recovers rather than
  ;; inheriting the runaway's state.
  (testing "the reset policy recovers the chain for the next block"
    (let [live (inst-program/instrument-pool
                (inst-program/compile-instrument ref/reference-instrument
                                                 {:target :jvm
                                                  :containment :reset})
                {})
          block (planar-output 128)]
      (ref/set-effect-control! live :post-drive Double/NaN)
      (ref/note-on! live 60 1.0)
      (inst-program/render! live block 128)
      (ref/set-effect-control! live :post-drive 1.5)
      (ref/note-on! live 64 1.0)
      (inst-program/render! live block 128)
      (is (all-finite? (block-samples block))
          "the block after a contained runaway must be finite: the bus was re-seeded"))))

;; ---------------------------------------------------------------------------
;; N11: a matrix source need not be a voice control
;; ---------------------------------------------------------------------------

(deftest the-reference-voice-declares-only-the-controls-it-uses
  ;; N11: `:velocity`, `:mod-wheel`, and `:brightness` used to be declared as
  ;; voice controls merely so the matrix could read them. `:velocity` is a pool
  ;; runtime source, and the other two are `:shared` parameters, so the host step
  ;; reads them from the pool and the voice declares nothing its DSP does not use.
  (let [live (ref/reference-synth {:target :interpreter})
        controls (set (map (comp keyword :name)
                           (get-in live [:program :bundle :artifact :abi
                                         :controls])))]
    (is (not (contains? controls :velocity))
        "velocity is not a control of the voice")
    (is (not (contains? controls :mod-wheel)) "nor mod-wheel")
    (is (not (contains? controls :brightness)) "nor brightness")
    (is (contains? controls :cutoff) "and the controls it does use are still there")
    (doseq [source [:velocity :note :gate :bend :detune :pan
                    :mod-wheel :brightness :cutoff]]
      (is (contains? (:scopes live) source)
          (str source " is still a name the matrix may reference")))))

(deftest a-runtime-modulation-source-reaches-the-render
  ;; N11: velocity is no longer a control of the voice, so the only thing that can
  ;; carry it into the render is the host step reading the pool's own array. Two
  ;; velocities must give two renders — otherwise nothing would notice the source
  ;; had been dropped rather than rerouted.
  (let [phrase (fn [velocity] [[:on 60 velocity] [:render 128] [:render 128]])
        quiet (render-phrase :interpreter (phrase 0.2))
        loud (render-phrase :interpreter (phrase 1.0))]
    (is (audible? (:left loud)) "the loud render sounds, so the check is not silence")
    (is (not= quiet loud)
        "velocity modulates the render without being a control of the voice")))

(deftest the-modulation-step-does-not-mutate-the-base-parameters
  ;; N11/M3: the step reads the pool's base values and publishes *effective*
  ;; controls, so a second and third call see the same base and the modulated
  ;; value does not compound. A voice target and a `:shared` source are both
  ;; checked, because a `:shared` name is read from the parameter array and a
  ;; voice name from a control cell.
  (let [live (ref/reference-synth {:target :interpreter})
        instrument-pool (:pool live)
        voice (ref/note-on! live 60 0.8)]
    (ref/set-controller! live 1 0.7)
    (let [cutoff-before (pool/voice-parameter-value instrument-pool voice :cutoff)
          wheel-before (pool/shared-parameter-value instrument-pool :mod-wheel)]
      (reference/apply-modulation! live)
      (reference/apply-modulation! live)
      (reference/apply-modulation! live)
      (is (= cutoff-before (pool/voice-parameter-value instrument-pool voice :cutoff))
          "the base cutoff parameter is untouched by three steps")
      (is (= wheel-before (pool/shared-parameter-value instrument-pool :mod-wheel))
          "and so is the shared source the matrix reads"))))

(deftest a-matrix-name-that-is-not-a-pool-name-is-refused
  ;; N11's failure mode: a `:from` that is neither a runtime source nor a declared
  ;; parameter nor a control fails loudly rather than silently reading zero.
  (let [live (ref/reference-synth {:target :interpreter})]
    (try
      (reference/new-host (:pool live)
                          [{:from :nope :to :cutoff :depth 1.0}])
      (is false "a matrix naming an unknown source must be refused")
      (catch clojure.lang.ExceptionInfo e
        (let [data (ex-data e)]
          (is (= :invalid-matrix (:dsp/error data)))
          (is (= :nope (:source data)))
          (is (contains? (set (:known data)) :velocity)
              "and the names it lists are the pool's, runtime sources included")
          (is (contains? (set (:known data)) :mod-wheel)))))))

(deftest a-declared-parameter-the-voice-does-not-read-is-a-source
  ;; N11: a declared `:per-voice` parameter has a storage cell even when the voice
  ;; never reads it as a control, so the matrix may use it as a source. The fixture
  ;; voice outputs its `amount` control, so the modulated value *is* the render.
  (let [description {:id :declared-source
                     :capacity 1
                     :max-block-frames 4
                     :parameters {:depth {:default 0.5}
                                  :amount {:default 1.0}}
                     :voice {:definition #'follow-amount}}
        bundle (host/compile-synth description {:target :interpreter})
        instrument-pool (pool/voice-pool (:runtime bundle) (:kernel bundle))
        matrix [{:from :depth :to :amount :depth 2.0}]
        host (reference/new-host instrument-pool matrix)
        block (float-array 4)]
    (is (= '[amount] (mapv :name (get-in bundle [:artifact :abi :controls])))
        "the voice declares only the control it reads")
    (is (contains? (:scopes host) :depth)
        "and a declared parameter it never reads is still a matrix name")
    (pool/note-on! instrument-pool 60 1.0)
    (reference/apply-modulation! host)
    (pool/render! instrument-pool block 4 48000.0)
    (is (= [2.0 2.0 2.0 2.0] (mapv double (vec block)))
        "amount = base 1.0 + depth 2.0 x source 0.5, read from the parameter cell")))

(deftest the-instrument-state-oracle-reads-the-pool-directly
  ;; N11: `instrument-state` is the readable half of the host step, so it reads
  ;; the same pool arrays. `:velocity` is a runtime source and `:mod-wheel` a
  ;; `:shared` parameter, and neither is a control of the reference voice now.
  (let [live (ref/reference-synth {:target :interpreter})
        instrument-pool (:pool live)]
    (ref/note-on! live 60 0.8)
    (ref/set-controller! live 1 0.7)
    (let [state ((modulation/instrument-state reference/modulation-matrix
                                              (:scopes live))
                 instrument-pool)
          voice (first (:voices state))]
      (is (= 0.8 (get voice :velocity))
          "velocity is read from the pool's own array")
      (is (= 60.0 (get voice :note)) "and note from its control")
      (is (= 0.7 (get-in state [:shared :mod-wheel]))
          "mod-wheel is read from the shared parameter store")
      (is (contains? (:shared state) :brightness) "as is brightness"))))
