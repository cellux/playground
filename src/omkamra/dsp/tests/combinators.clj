(ns omkamra.dsp.tests.combinators
  "Tests for `omkamra.dsp.combinators` and the definition-value substrate.

  The hand-written equivalent of each combinator is the structural oracle, and
  the interpreter and the JVM must agree bit for bit."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.dsp :as dsp]
            [omkamra.dsp.combinators :as comb]
            [omkamra.dsp.ir :as ir]
            [omkamra.dsp.examples.demo-synth :as demo]
            [omkamra.dsp.harness.fixtures :as fixtures]))

(deftest a-call-emitting-transform-links-an-anonymous-value
  ;; D37: an anonymous `dsp/fn` value has no Var for the call that `unison`
  ;; emits to resolve, so the combinator carries the original in
  ;; `:dsp/dependencies` and `link` supplies it — the derived value compiles and
  ;; runs on its own.
  (let [voice (dsp/fn
                {:process {:input false :controls [{:name note} {:name detune}]}} [note detune]
                (+ note detune))
        id (symbol "omkamra.dsp.tests.combinators" (name (:name voice)))
        transformed (comb/unison voice {:count 3 :detune 20.0})
        render (fn [value target]
                 (let [artifact (dsp/compile value {:target target :entry :process})
                       output (float-array 16)]
                   (dsp/process! artifact {:output output :frames 16
                                           :sample-rate 48000.0
                                           :controls [60.0 0.0]})
                   (mapv #(Float/floatToRawIntBits (float %)) output)))
        unit (dsp/link transformed)]
    (is (= {id voice} (:dsp/dependencies transformed))
        "it records the original under its fully-qualified id")
    (is (= 2 (count (:definitions unit)))
        "the derived value carries its original into the linked unit")
    (doseq [target [:interpreter :jvm]]
      (is (= (vec (repeat 16 (Float/floatToRawIntBits (float 180.0))))
             (render transformed target))
          (str "and it renders the summed copies on " target)))))

(deftest transforms-compose-and-carry-dependencies-transitively
  ;; D37: a transform of a transform still links, because `link` walks
  ;; `:dsp/dependencies` transitively, and a body-rewriting transform keeps the
  ;; wrapped voice's control metadata.
  (let [voice (dsp/fn
                {:process {:input false :controls [{:name note} {:name detune}]}} [note detune]
                (+ note detune))
        render (fn [value target]
                 (let [artifact (dsp/compile value {:target target :entry :process})
                       output (float-array 4)]
                   (dsp/process! artifact {:output output :frames 4
                                           :sample-rate 48000.0
                                           :controls [60.0 0.0]})
                   (mapv #(Float/floatToRawIntBits (float %)) output)))]
    (testing "smooth then unison"
      (let [value (-> voice (comb/smooth :detune 0.01) (comb/unison {:count 2 :detune 10.0}))]
        (is (= 3 (count (:definitions (dsp/link value))))
            "the smooth wrapper, the unison wrapper, and the original all travel")
        (is (= [{:name 'note} {:name 'detune}]
               (get-in value [:process :controls]))
            "the ramp travels as state, so the control list is unchanged")
        (doseq [target [:interpreter :jvm]]
          (is (= (vec (repeat 4 (Float/floatToRawIntBits (float 120.0))))
                 (render value target))))))
    (testing "unison then unison keeps the whole chain"
      (let [value (-> voice (comb/unison {:count 2 :detune 10.0})
                      (comb/unison {:count 2 :detune 4.0}))]
        (is (= 3 (count (:definitions (dsp/link value))))
            "both derived calls and the original travel with the value")
        (doseq [target [:interpreter :jvm]]
          (is (= (vec (repeat 4 (Float/floatToRawIntBits (float 240.0))))
                 (render value target))))))))

(deftest a-through-transform-equals-hand-wiring
  ;; D36/D37: `through` pipes the voice through a module whose extra parameters
  ;; are literals, so the wrapper keeps the voice's interface and the module's
  ;; state is per call site (D19) — the hand-wired voice is the oracle.
  (let [render (fn [value target]
                 (let [artifact (dsp/compile value {:target target :entry :process})
                       output (float-array 256)]
                   (dsp/process! artifact {:output output :frames 256
                                           :sample-rate 48000.0
                                           :controls [1.0 60.0 0.0]})
                   (mapv #(Float/floatToRawIntBits (float %)) output)))]
    (doseq [target [:interpreter :jvm]]
      (is (= (render demo/damped-saw-by-hand target)
             (render demo/damped-saw target))
          (str "the through transform matches hand wiring on " target)))
    (is (not= (render demo/damped-saw :jvm) (render demo/saw-tone :jvm))
        "and the effect changes the signal")))

(deftest a-sum-transform-builds-a-three-oscillator-synth
  ;; N12: `sum` adds a sequence of voices with the same parameters, which is
  ;; exactly the hand-written `dsp/defn` that calls all three and adds them.
  (let [render (fn [value target]
                 (let [artifact (dsp/compile value {:target target :entry :process})
                       output (float-array 256)]
                   (dsp/process! artifact {:output output :frames 256
                                           :sample-rate 48000.0
                                           :controls [1.0 60.0 0.0]})
                   (mapv #(Float/floatToRawIntBits (float %)) output)))]
    (doseq [target [:interpreter :jvm]]
      (is (= (render demo/three-oscillator-by-hand target)
             (render demo/three-oscillator target))
          (str "sum matches the hand-written synth on " target))
      (is (= (render demo/three-oscillator target)
             (render demo/three-oscillator-by-sum target))
          (str "and the explicit sum agrees on " target)))
    (is (not= (render demo/three-oscillator :jvm) (render demo/saw-tone :jvm))
        "and the sum is more than one tone")))

(deftest a-fixed-n-poly-voice-has-independent-slots
  ;; D38: `poly` is the static half of polyphony — `count` call sites, with a
  ;; per-slot copy of only the per-slot controls — and the hand-written chord is
  ;; the oracle.
  (let [render (fn [value target]
                 (let [artifact (dsp/compile value {:target target :entry :process})
                       output (float-array 512)]
                   (dsp/process! artifact {:output output :frames 512
                                           :sample-rate 48000.0
                                           ;; detune, then (gate, note) per slot
                                           :controls [0.0 1.0 60.0
                                                      1.0 64.0
                                                      1.0 67.0]})
                   (mapv #(Float/floatToRawIntBits (float %)) output)))]
    (doseq [target [:interpreter :jvm]]
      (is (= (render demo/three-voice-poly-by-hand target)
             (render demo/three-voice-poly target))
          (str "the fixed-N poly voice matches the hand-written chord on " target)))))

(deftest sharing-a-voice-evaluates-it-once
  ;; D38: sharing is a `let`. The signal is unchanged, but the duplicated voice
  ;; owns two state partitions instead of one.
  (let [render (fn [value target]
                 (let [artifact (dsp/compile value {:target target :entry :process})
                       output (float-array 256)]
                   (dsp/process! artifact {:output output :frames 256
                                           :sample-rate 48000.0
                                           :controls [1.0 60.0 0.0]})
                   {:output (mapv #(Float/floatToRawIntBits (float %)) output)
                    :state (:state-size (:ir artifact))}))
        shared (render demo/shared-dry-wet-by-hand :interpreter)
        duplicated (render demo/duplicated-dry-wet-by-hand :interpreter)]
    (is (= (:output shared) (:output duplicated))
        "duplicating the voice does not change the signal")
    (is (< (:state shared) (:state duplicated))
        "but sharing owns fewer state slots")))

(deftest control-transforms-are-pure-value-combinators
  ;; N9: `smooth`/`slew` wrap a voice in a deterministic derived definition that
  ;; owns the ramped state; they are ordinary value combinators, not metadata the
  ;; compiler desugars. The hand-written one-pole is the structural oracle.
  (let [plain (dsp/fn {:process {:controls [{:name amount :default 0.0}]}} [sample amount]
                (* sample amount))
        hand-ramped (dsp/fn
                      {:state [{:name amount-ramped :type :float :init 0.0
                                :next (+ amount-ramped
                                         (* (- amount amount-ramped) 0.01))}]
                       :process {:controls [{:name amount :default 0.0}]}} [sample amount]
                      (* sample amount-ramped))
        render (fn [value target]
                 (let [artifact (dsp/compile value {:target target :entry :process})
                       frames 256
                       input (float-array (repeat frames 1.0))
                       output (float-array frames)]
                   (dsp/process! artifact {:input input :output output :frames frames
                                           :sample-rate 48000.0 :controls [1.0]})
                   (vec output)))]
    (doseq [target [:interpreter :jvm]]
      (is (= (render hand-ramped target)
             (render (comb/smooth plain :amount 0.01) target))
          (str "smooth matches the hand-written one-pole on " target)))
    (testing "and the transform really changes the output"
      (is (= (vec (repeat 256 1.0)) (render plain :jvm))
          "the plain gain moves instantly")
      (is (not= (render plain :jvm) (render (comb/smooth plain :amount 0.01) :jvm))))
    (testing "a control the voice does not have is refused"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no such control"
                            (comb/smooth plain :cutoff 0.01))))
    (testing "slew moves a bounded step per frame and lands on target"
      (let [output (render (comb/slew plain :amount 0.01) :interpreter)
            steps (map - (rest output) output)]
        (is (every? #(<= 0.0 % 0.0100001) steps))
        (is (apply <= output))
        (is (= 1.0 (last output)))))
    (testing "a void voice has nothing to transform"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"value-returning"
                            (comb/smooth
                             (dsp/fn
                               {:return-type :void :process {:controls []}} [sample]
                               (buffer-store :output 0 0 sample))
                             :amount 0.01))))))

(deftest poly-carries-a-voices-control-bindings
  ;; The interface of a polyphonic voice is the voice's interface with the
  ;; per-slot controls expanded, so how each control is bound has to travel with
  ;; the name: a shared control that arrived as an ordinary scalar, or a lane that
  ;; lost its slice, would make a fused voice a different voice (N5, D50, D52).
  (testing "a shared control cannot be expanded per slot"
    (is (thrown? clojure.lang.ExceptionInfo
                 (comb/poly (deref #'fixtures/shared-gain)
                            {:count 2 :per-slot [:amount]}))
        "a shared control is one region for the whole process"))
  (testing "a lane belongs to the control, so every slot names the one lane"
    ;; A per-slot control is expanded, but its lane is not: the slots read one base
    ;; lane, each from its own slice of the region, so the expanded copies all
    ;; name the lane the voice carries (N5, F4).
    (let [fused (comb/poly (deref #'fixtures/lane-on-frequency)
                           {:count 2 :per-slot [:frequency]})]
      (is (= '[frequency_0 frequency_1] (mapv :name (get-in fused [:process :controls]))))
      (is (= '{frequency_0 {:scope :voice :rate :frame :combine :add
                            :lane frequency :slot 0}
               frequency_1 {:scope :voice :rate :frame :combine :add
                            :lane frequency :slot 1}}
             (get-in fused [:options :control-bindings]))
          "both slots read the one lane the voice carries")))
  (testing "and an undeclared control is still just a name"
    (let [fused (comb/poly (deref #'fixtures/sine-voice)
                           {:count 2 :per-slot [:gate :frequency]})]
      (is (= '[attack decay sustain release gate_0 frequency_0 gate_1 frequency_1]
             (mapv :name (get-in fused [:process :controls])))))))

;; ---------------------------------------------------------------------------
;; Per-slot skipping (M6b)
;; ---------------------------------------------------------------------------

(dsp/defn free-running-voice
  "A generator whose output is its own oscillator, so whether a call site was
  evaluated at all is visible even while its gate is shut: a skipped slot
  contributes nothing where the plain voice keeps advancing (M6b)."
  {:process {:input false}}
  [gate frequency]
  (omkamra.dsp.library.oscillator/sine-oscillator frequency))

(defn- one-slot-artifact [voice target]
  (dsp/compile (dsp/link (comb/poly voice {:count 1 :per-slot [:gate :frequency]}))
               {:target target :precision :f32 :entry :process}))

(defn- run-gates [artifact gates]
  (let [output (float-array 8)]
    (mapv (fn [gate]
            (dsp/process! artifact {:output output :frames (int 8)
                                    :sample-rate 48000.0 :controls [gate 440.0]})
            (vec output))
          gates)))

(defn- peak [samples]
  (reduce max 0.0 (map (fn [x] (Math/abs (double x))) samples)))

(deftest a-guard-skips-a-slot-that-has-never-been-gated
  ;; The whole point of the guard: a call site whose gate has never opened is not
  ;; evaluated, so a fused slot a pool has not allocated costs a comparison. The
  ;; unguarded voice is the negative twin -- it advances with the gate shut. The
  ;; interpreter is the oracle, so both hosts must agree.
  (doseq [target [:interpreter :jvm]]
    (let [plain (one-slot-artifact (deref #'free-running-voice) target)
          guarded (one-slot-artifact (comb/gate-latch (deref #'free-running-voice)) target)]
      (when (= :jvm target)
        (is (= 1 (count (:partitions guarded)))
            "the guard keeps the slot's own partition, which a reset clears"))
      (is (pos? (peak (first (run-gates plain [0.0]))))
          (str (name target) ": the plain voice advances even with its gate shut"))
      (is (zero? (peak (first (run-gates guarded [0.0]))))
          (str (name target) ": the guarded voice is not evaluated until gated")))))

(deftest a-guard-latches-through-a-release
  ;; The latch is the difference between a gate check and a *correct* gate check:
  ;; a pool closes the gate to release a voice, so a slot that has sounded must
  ;; keep being evaluated while its tail runs. The unguarded voice is the oracle.
  (doseq [target [:interpreter :jvm]]
    (let [plain (one-slot-artifact (deref #'free-running-voice) target)
          guarded (one-slot-artifact (comb/gate-latch (deref #'free-running-voice)) target)
          gates (concat (repeat 3 1.0) (repeat 8 0.0))]
      (is (= (run-gates plain gates) (run-gates guarded gates))
          (str (name target)
               ": closing the gate does not clear the latch, so the tail is identical"))
      (is (pos? (peak (last (run-gates guarded gates))))
          (str (name target) ": the guarded slot is still evaluated after the gate closes")))))

(deftest a-reset-clears-a-guard
  ;; Per-call-site ownership is what makes the latch resettable: a stolen or freed
  ;; slot is reset, so its guard starts closed again and the slot is skippable
  ;; once more.
  (doseq [target [:interpreter :jvm]]
    (let [plain (one-slot-artifact (deref #'free-running-voice) target)
          guarded (one-slot-artifact (comb/gate-latch (deref #'free-running-voice)) target)]
      (run-gates guarded [1.0])
      (dsp/reset! guarded)
      (run-gates plain [1.0])
      (dsp/reset! plain)
      (is (zero? (peak (first (run-gates guarded [0.0]))))
          (str (name target) ": after a reset the latch is clear and the slot skipped"))
      (is (pos? (peak (first (run-gates plain [0.0]))))
          (str (name target) ": where the unguarded voice keeps advancing")))))

(deftest guard-needs-a-gate-control
  (let [voice (dsp/fn {:process {:input false}} [frequency] frequency)]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"gate control"
                          (comb/gate-latch voice)))))

;; A stereo voice returns its two lanes as a tuple (N6), so a skipped slot is a
;; tuple of zeros and an open one forwards the plain voice's tuple: `guard`
;; selects a value, with no region to bind and no buffer to write.
(dsp/defn free-running-stereo-voice
  "A two-lane generator, so a skipped call site is visible in the samples it
  leaves: the plain voice keeps advancing its oscillator where the guarded one,
  skipped, leaves zeros (M6b)."
  {:process {:input false :controls [{:name gate}]}
   :return-type [:tuple 2 :float]}
  [gate]
  (let [sample (omkamra.dsp.library.oscillator/sine-oscillator 440.0)]
    [sample sample]))

(defn- one-slot-stereo-artifact [voice target]
  (dsp/compile (dsp/link (comb/poly voice {:count 1 :per-slot [:gate]}))
               {:target target :precision :f32 :entry :process}))

(defn- block->vecs [block]
  (mapv (fn [channel] (vec (aget ^objects block channel))) (range 2)))

(defn- run-stereo-gates [artifact gates]
  ;; Each gate's whole block, vectorized, so a sequence of gates can be compared
  ;; block by block. The output array is reused, so the copy is the block.
  (let [output (make-array Float/TYPE 2 8)]
    (mapv (fn [gate]
            (dsp/process! artifact {:output output :frames (int 8)
                                    :sample-rate 48000.0 :controls [gate]})
            (block->vecs output))
          gates)))

(deftest a-guard-skips-a-stereo-slot-that-has-never-been-gated
  ;; The unguarded voice is the negative twin: it advances with the gate shut,
  ;; where the guarded one is not evaluated at all -- and a skipped slot must
  ;; zero *every* channel of its tuple, or stale samples leak into the mix.
  (doseq [target [:interpreter :jvm]]
    (let [plain (one-slot-stereo-artifact (deref #'free-running-stereo-voice) target)
          guarded (one-slot-stereo-artifact
                   (comb/gate-latch (deref #'free-running-stereo-voice)) target)
          [plain-block] (run-stereo-gates plain [0.0])
          [guarded-block] (run-stereo-gates guarded [0.0])]
      (is (pos? (peak (first plain-block)))
          (str (name target) ": the plain stereo voice advances even with its gate shut"))
      (doseq [channel (range 2)]
        (is (every? zero? (nth guarded-block channel))
            (str (name target) ": a skipped stereo slot zeroes channel " channel))))))

(deftest a-guarded-stereo-voice-matches-the-unguarded-one
  ;; An open slot forwards what the plain voice wrote; a slot that has sounded
  ;; keeps rendering through its release tail, because closing the gate does not
  ;; clear the latch. Fresh artifacts per scenario, so the two runs start from
  ;; the same state.
  (doseq [target [:interpreter :jvm]]
    (let [make (fn [voice] (one-slot-stereo-artifact voice target))
          voice (deref #'free-running-stereo-voice)]
      (is (= (run-stereo-gates (make voice) [1.0])
             (run-stereo-gates (make (comb/gate-latch voice)) [1.0]))
          (str (name target) ": an open guarded stereo voice renders the plain voice"))
      (let [gates (concat (repeat 3 1.0) (repeat 8 0.0))
            plain (run-stereo-gates (make voice) gates)
            guarded (run-stereo-gates (make (comb/gate-latch voice)) gates)]
        (is (= plain guarded)
            (str (name target)
                 ": closing the gate does not clear the latch, so the tail is identical"))
        (is (pos? (peak (first (last guarded))))
            (str (name target) ": the guarded slot still renders after the gate closes"))))))

(deftest a-tuple-guard-compiles-on-every-target
  ;; The tuple `if` shape -- a tuple-returning call in one branch, a tuple of
  ;; zeros in the other -- must lower and emit on all four backends.
  (doseq [target [:interpreter :jvm :js :wasm]]
    (let [artifact (one-slot-stereo-artifact
                    (comb/gate-latch (deref #'free-running-stereo-voice)) target)]
      (is (= :process (:entry artifact)) (str (name target) ": entry"))
      (is (= target (:target artifact)) (str (name target) ": target")))))

(deftest a-guard-rejects-a-process-shaped-voice
  ;; A `:void` voice writes buffers instead of returning a value, so there is
  ;; nothing for a guard to select. It is the low-level `with-buffers` surface,
  ;; not a guardable voice (N6/R7d).
  (let [voice (dsp/fn {:process {:input false :controls [{:name gate}]}
                       :return-type :void} [gate]
                (buffer-store :output 0 0 gate))]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"value-returning"
                          (comb/gate-latch voice)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"value-returning"
                          (comb/poly voice {:count 2})))))

(deftest tuple-voices-compose-with-every-combinator
  ;; N6/R7d: a stereo voice written returning `[left right]` composes with every
  ;; value combinator. `sum` adds the lanes component-wise, `mix` crossfades them,
  ;; `unison` sums, `guard` selects a tuple of zeros for a slot that has never
  ;; been gated, and `poly` sums the fused slots lane by lane.
  (let [a (dsp/fn {:process {:input false :controls [{:name g}]}
                   :return-type [:tuple 2 :float]} [g]
            [g (* 2.0 g)])
        b (dsp/fn {:process {:input false :controls [{:name g}]}
                   :return-type [:tuple 2 :float]} [g]
            [(* 3.0 g) (* 4.0 g)])
        gated (dsp/fn {:process {:input false :controls [{:name gate}]}
                       :return-type [:tuple 2 :float]} [gate]
                [gate gate])
        detuned (dsp/fn {:process {:input false :controls [{:name detune}]}
                         :return-type [:tuple 2 :float]} [detune]
                  [detune (- 0.0 detune)])
        invert (dsp/fn {:return-type [:tuple 2 :float]} [{:name in :type [:tuple 2 :float]}]
                 [(nth in 0) (* -1.0 (nth in 1))])
        render (fn [value target controls]
                 (let [artifact (dsp/compile value {:target target :entry :process})
                       frames 3
                       output (make-array Float/TYPE 2 frames)]
                   (dsp/process! artifact {:output output :frames frames
                                           :sample-rate 48000.0 :controls controls})
                   [(vec (aget output 0)) (vec (aget output 1))]))
        expect (fn [value target controls]
                 (let [[left right] (render value target controls)]
                   (is (every? (partial = (first left)) left)
                       (str (name target) ": a constant block"))
                   (is (every? (partial = (first right)) right)
                       (str (name target) ": a constant block"))
                   [(first left) (first right)]))]
    (doseq [target [:interpreter :jvm]]
      (is (= [1.0 2.0] (expect (comb/mix a b 0.0) target [1.0]))
          (str (name target) ": mix all a"))
      (is (= [3.0 4.0] (expect (comb/mix a b 1.0) target [1.0]))
          (str (name target) ": mix all b"))
      (is (= [2.0 3.0] (expect (comb/mix a b 0.5) target [1.0]))
          (str (name target) ": mix half"))
      (is (= [4.0 6.0] (expect (comb/sum [a b]) target [1.0])) (str (name target) ": sum"))
      (is (= [200.0 -200.0]
             (expect (comb/unison detuned {:count 2 :detune 10.0}) target [100.0]))
          (str (name target) ": unison"))
      (is (= [1.0 -2.0] (expect (comb/through a invert) target [1.0]))
          (str (name target) ": through a tuple-taking effect"))
      (is (= [1.0 1.0] (expect (comb/gate-latch gated) target [1.0]))
          (str (name target) ": an open guard"))
      (is (= [0.0 0.0] (expect (comb/gate-latch gated) target [0.0]))
          (str (name target) ": a closed guard")))))

(deftest mono-and-stereo-combinators-change-width
  ;; N11: `mono->stereo`/`stereo->mono` are the width bridges, and `sum`/`mix`
  ;; widen a scalar `1 -> n` rather than silently downmixing.
  (let [mono (dsp/fn {:process {:input false :controls [{:name g}]}} [g] g)
        pair (dsp/fn {:process {:input false :controls [{:name g}]}
                      :return-type [:tuple 2 :float]} [g]
               [g (* 2.0 g)])
        render-stereo (fn [value target controls]
                        (let [artifact (dsp/compile value {:target target :entry :process})
                              frames 2
                              output (make-array Float/TYPE 2 frames)]
                          (dsp/process! artifact {:output output :frames frames
                                                  :sample-rate 48000.0 :controls controls})
                          [(aget output 0 0) (aget output 1 0)]))
        render-mono (fn [value target controls]
                      (let [artifact (dsp/compile value {:target target :entry :process})
                            frames 2
                            output (float-array frames)]
                        (dsp/process! artifact {:output output :frames frames
                                                :sample-rate 48000.0 :controls controls})
                        (aget output 0)))]
    (doseq [target [:interpreter :jvm]]
      (is (= [1.0 1.0] (render-stereo (comb/mono->stereo mono) target [1.0]))
          (str (name target) ": mono->stereo duplicates"))
      (is (= 1.5 (render-mono (comb/stereo->mono pair) target [1.0]))
          (str (name target) ": stereo->mono averages"))
      (is (= [2.0 3.0] (render-stereo (comb/sum [mono pair]) target [1.0]))
          (str (name target) ": sum widens a scalar 1 -> 2"))
      (is (= [1.0 1.5] (render-stereo (comb/mix mono pair 0.5) target [1.0]))
          (str (name target) ": mix widens a scalar 1 -> 2")))
    (testing "a bridge refuses a voice already at its width"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"scalar"
                            (comb/mono->stereo pair)))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"tuple 2"
                            (comb/stereo->mono mono))))))

(deftest a-fused-stereo-voice-is-called-not-copied
  ;; N6/R7d: a tuple-returning voice returns through caller-owned out-slots
  ;; (D12), so a fused `poly` keeps one call partition per slot and the voice is
  ;; not forced inline.
  (let [voice (dsp/fn {:process {:input false :controls [{:name gate}]}
                       :return-type [:tuple 2 :float]} [gate]
                [gate (* 2.0 gate)])
        artifact (dsp/compile (comb/poly voice {:count 3})
                              {:target :interpreter :entry :process})]
    (is (= 3 (count (:call-partitions (:ir artifact))))
        "one call partition per fused slot")
    (is (empty? (ir/uncallable-definition-ids (:ir artifact)))
        "the tuple voice is callable, not copied into its call sites")))
