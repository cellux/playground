(ns omkamra.dsp.tests.instance
  "`omkamra.dsp.instance/record-offsets` and `state-reader` (§3.10).

  The ABI-neutral way to ask a compiled process what a state slot holds. One
  reader serves the interpreter and the JVM, a shared artifact and an independent
  instance, an all-float arena and a mixed one, scalar state, single records,
  record arrays, and nested structs inside a record array. `:boolean` slots read
  back as booleans uniformly, the one place the two targets disagreed before."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.dsp :as dsp]))

;; ---------------------------------------------------------------------------
;; Fixtures
;; ---------------------------------------------------------------------------

(dsp/defstruct lfo-state
  [{:name phase :type :float :init 0.0}
   {:name rate :type :float :init 0.0}])

(dsp/defstruct voice-state
  [{:name period :type :float :init 0.0}
   {:name vib :struct lfo-state}
   {:name taps :type :float :size 2 :init [0.0 0.0]}])

(dsp/defn mixed-state
  "Scalar state, a single record, and a nested struct inside a record array."
  {:state [{:name player :fields [{:name row :type :int :init 0}
                                  {:name speed :type :float :init 1.0}
                                  {:name on :type :boolean :init false}]}
           {:name voices :struct voice-state :size 4}
           {:name counter :type :int :init 0}]
   :process {:input false}}
  []
  (do
    (set-field! player :row 7)
    (set-field! player :speed 2.5)
    (set-field! player :on true)
    (set-field! voices 0 :period 440.0)
    (set-field! voices 2 :vib :phase 3.25)
    (set-field! voices 3 :taps 0 0.5)
    (set-field! voices 3 :taps 1 1.5)
    (set! counter 9)
    0.0))

(dsp/defn float-arena
  "Every slot is a float, so the interpreter stores its arena as a primitive
  `float[]`/`double[]` rather than an `Object[]`."
  {:state [{:name gain :type :float :init 0.0}
           {:name level :type :float :init 0.0}]
   :process {:input false}}
  []
  (do (set! gain 1.5) (set! level 2.5) gain))

(defn- artifact [definition target]
  (dsp/compile definition {:target target :entry :process}))

(defn- render! [holder]
  (let [f64? (= :f64 (or (:precision holder)
                         (get-in holder [:abi :precision])))]
    (dsp/process! holder {:output (if f64? (double-array 1) (float-array 1))
                          :frames 1 :sample-rate 48000.0})))

(def ^:private targets [:interpreter :jvm])

;; ---------------------------------------------------------------------------
;; Offsets
;; ---------------------------------------------------------------------------

(deftest record-offsets-are-logical-arena-offsets
  (doseq [target targets]
    (let [offsets (dsp/record-offsets (artifact #'mixed-state target))]
      (is (= {:player.row 0 :player.speed 1 :player.on 2
              :voices.period 3 :voices.vib.phase 7 :voices.vib.rate 11
              :voices.taps 15 :counter 23}
             offsets)
          (str (name target) " names every slot, nested path and all")))))

;; ---------------------------------------------------------------------------
;; Reads, on artifacts and instances
;; ---------------------------------------------------------------------------

(defn- answers
  "Every slot read back through one reader, as a comparable map."
  [reader]
  {:player.row (reader :player.row)
   :player.speed (reader :player.speed)
   :player.on (reader :player.on)
   :voices.period-0 (reader :voices.period 0)
   :voices.period-2 (reader :voices.period 2)
   :voices.vib.phase-2 (reader :voices.vib.phase 2)
   :voices.taps-3-0 (reader :voices.taps 3 0)
   :voices.taps-3-1 (reader :voices.taps 3 1)
   :counter (reader :counter)})

(def ^:private expected
  {:player.row 7
   :player.speed 2.5
   :player.on true
   :voices.period-0 440.0
   :voices.period-2 0.0
   :voices.vib.phase-2 3.25
   :voices.taps-3-0 0.5
   :voices.taps-3-1 1.5
   :counter 9})

(deftest the-reader-answers-on-every-target-and-both-holders
  (doseq [target targets]
    (let [artifact (artifact #'mixed-state target)]
      (render! artifact)
      (is (= expected (answers (dsp/state-reader artifact)))
          (str (name target) " artifact"))
      (let [instance (dsp/create-instance artifact)]
        (render! instance)
        (is (= expected (answers (dsp/state-reader instance)))
            (str (name target) " instance"))
        (dsp/destroy! instance)))))

(deftest a-boolean-slot-reads-back-as-a-boolean
  (doseq [target targets]
    (let [artifact (artifact #'mixed-state target)]
      (render! artifact)
      (let [at (dsp/state-reader artifact)]
        (is (true? (at :player.on)) (name target))
        (is (= 7 (at :player.row))
            (str (name target) ": an int slot stays an int")))))
  (testing "an independent instance sees its own state"
    (let [artifact (artifact #'mixed-state :jvm)
          one (dsp/create-instance artifact)
          two (dsp/create-instance artifact)]
      (render! one)
      (let [at-two (dsp/state-reader two)]
        (is (false? (at-two :player.on))
            "a fresh instance has not run the fixture")
        (is (= 0 (at-two :player.row))))
      (dsp/destroy! one)
      (dsp/destroy! two))))

(deftest an-all-float-interpreter-arena-is-read
  (doseq [precision [:f32 :f64]]
    (let [artifact (dsp/compile #'float-arena
                                {:target :interpreter :entry :process
                                 :precision precision})]
      (render! artifact)
      (let [at (dsp/state-reader artifact)]
        (is (= 1.5 (at :gain)) (name precision))
        (is (= 2.5 (at :level)) (name precision))
        (testing "and the compiled target agrees"
          (let [compiled (dsp/compile #'float-arena
                                      {:target :jvm :entry :process
                                       :precision precision})]
            (render! compiled)
            (let [there (dsp/state-reader compiled)]
              (is (= 1.5 (there :gain)))
              (is (= 2.5 (there :level))))))))))

(deftest an-unknown-field-is-refused
  (let [at (dsp/state-reader (artifact #'mixed-state :jvm))]
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo #"no such state field"
         (at :player.nope)))
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo #"no such state field"
         (at :nothing.at.all 0)))))
