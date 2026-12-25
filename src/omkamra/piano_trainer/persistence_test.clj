(ns omkamra.piano-trainer.persistence-test
  "JVM unit tests for settings normalization, recovery and clamping."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.piano-trainer.persistence :as persistence]))

(deftest defaults-and-round-trip
  (is (= persistence/default-settings
         (persistence/normalize persistence/default-settings)))
  (is (= persistence/default-settings
         (persistence/normalize (persistence/encode persistence/default-settings))))
  (let [settings (assoc persistence/default-settings
                        :scaleId "G-major"
                        :difficulty "advanced"
                        :minMidi 33
                        :maxMidi 96
                        :showTarget false
                        :echoInput false
                        :fixedVelocity true
                        :fixedVelocityValue 64
                        :noteDurationMs 2500
                        :keyboardBaseOctave 5
                        :soundfontMeta {:name "x.sf2" :size 123 :lastModified 456})]
    (is (= settings (persistence/normalize (persistence/encode settings))))))

(deftest difficulty-and-range-are-independent
  (testing "selecting a difficulty resets the range to its preset"
    (let [settings (persistence/set-difficulty persistence/default-settings "advanced")]
      (is (= "advanced" (:difficulty settings)))
      (is (= [33 96] [(:minMidi settings) (:maxMidi settings)]))))
  (testing "the range can then be overridden without losing the tier"
    (let [settings (persistence/set-range
                    (persistence/set-difficulty persistence/default-settings "advanced")
                    48 72)]
      (is (= "advanced" (:difficulty settings)))
      (is (= [48 72] [(:minMidi settings) (:maxMidi settings)]))))
  (testing "setting one bound keeps the other valid"
    (let [settings (persistence/set-low persistence/default-settings 90)]
      (is (<= 12 (- (:maxMidi settings) (:minMidi settings))))
      (is (<= (:minMidi settings) (:maxMidi settings))))
    (let [settings (persistence/set-high persistence/default-settings 20)]
      (is (<= 12 (- (:maxMidi settings) (:minMidi settings)))))))

(deftest recovery-from-bad-data
  (testing "missing or non-map input falls back to defaults"
    (is (= persistence/default-settings (persistence/normalize nil)))
    (is (= persistence/default-settings (persistence/normalize "not a map")))
    (is (= persistence/default-settings (persistence/normalize {}))))
  (testing "unknown enum values fall back"
    (is (= "C-major" (:scaleId (persistence/normalize {:scaleId "H-major"}))))
    (is (= "single-notes" (:exerciseType
                           (persistence/normalize {:exerciseType "nope"}))))
    (is (= "beginner" (:difficulty (persistence/normalize {:difficulty "wizard"})))))
  (testing "wrong types fall back but booleans survive"
    (is (= true (:showTarget (persistence/normalize {:showTarget "yes"}))))
    (is (= false (:showTarget (persistence/normalize {:showTarget false}))))
    (is (= 3 (:keyboardBaseOctave (persistence/normalize {:keyboardBaseOctave 99}))))
    (is (= 1 (:keyboardBaseOctave (persistence/normalize {:keyboardBaseOctave 1}))))
    (is (= "all" (:midiInputId (persistence/normalize {:midiInputId 7})))))
  (testing "fixed MIDI velocity defaults to off / 100 and is range-checked"
    (is (= false (:fixedVelocity (persistence/normalize {}))))
    (is (= 100 (:fixedVelocityValue (persistence/normalize {}))))
    (is (= false (:fixedVelocity (persistence/normalize {:fixedVelocity "yes"}))))
    (is (= 64 (:fixedVelocityValue (persistence/normalize {:fixedVelocityValue 64}))))
    (is (= 127 (:fixedVelocityValue (persistence/normalize {:fixedVelocityValue 127}))))
    (is (= 100 (:fixedVelocityValue (persistence/normalize {:fixedVelocityValue 0}))))
    (is (= 100 (:fixedVelocityValue (persistence/normalize {:fixedVelocityValue 200})))))
  (testing "note duration defaults to 5 s and is range-checked"
    (is (= 5000 (:noteDurationMs (persistence/normalize {}))))
    (is (= 2500 (:noteDurationMs (persistence/normalize {:noteDurationMs 2500}))))
    (is (= 100 (:noteDurationMs (persistence/normalize {:noteDurationMs 100}))))
    (is (= 20000 (:noteDurationMs (persistence/normalize {:noteDurationMs 20000}))))
    (is (= 5000 (:noteDurationMs (persistence/normalize {:noteDurationMs 50}))))
    (is (= 5000 (:noteDurationMs (persistence/normalize {:noteDurationMs 30000})))))
  (testing "incomplete soundfont metadata is discarded"
    (is (nil? (:soundfontMeta (persistence/normalize {:soundfontMeta {:name "x"}}))))
    (is (= {:name "x" :size 1 :lastModified 2}
           (:soundfontMeta (persistence/normalize
                            {:soundfontMeta {:name "x" :size 1 :lastModified 2}}))))))

(deftest range-clamping
  (testing "the minimum span is enforced"
    (let [settings (persistence/normalize {:minMidi 33 :maxMidi 34})]
      (is (= [33 45] [(:minMidi settings) (:maxMidi settings)]))))
  (testing "an inverted range is repaired"
    (let [settings (persistence/normalize {:minMidi 80 :maxMidi 70})]
      (is (<= 12 (- (:maxMidi settings) (:minMidi settings))))
      (is (<= (:minMidi settings) (:maxMidi settings)))))
  (testing "out-of-range bounds fall back to the defaults"
    (let [settings (persistence/normalize {:minMidi 0 :maxMidi 200})]
      (is (= [48 72] [(:minMidi settings) (:maxMidi settings)])))))

(deftest random-scale-is-accepted
  (is (= "random" (:scaleId (persistence/normalize {:scaleId "random"})))))
