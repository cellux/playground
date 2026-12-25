(ns omkamra.piano-trainer.exercises-test
  "JVM unit tests for all ten exercise generators and their range adaptation."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.piano-trainer.exercises :as exercises]
            [omkamra.piano-trainer.music :as music]))

(defn- make-roll
  [seed]
  (let [rng (java.util.Random. seed)]
    (fn [] (.nextDouble rng))))

(defn- gen
  ([type scale difficulty]
   (let [[low high] (exercises/difficulty-default-range difficulty)]
     (gen type scale difficulty low high)))
  ([type scale difficulty low high]
   (exercises/generate {:type type :scale scale :difficulty difficulty
                        :min-midi low :max-midi high :id 7
                        :roll (make-roll 42)})))

(defn- note-midis [exercise]
  (mapcat (fn [step] (map :midi (:notes step))) (:steps exercise)))

(defn- valid-note? [low high note]
  (and (<= low (:midi note) high)
       (contains? #{:treble :bass} (:clef note))
       (= (:midi note) (music/spell->midi (:spell note)))))

(deftest every-type-produces-valid-exercises
  (doseq [type exercises/exercise-type-ids
          difficulty exercises/difficulty-order
          scale (take 8 music/all-scales)]
    (let [[low high] (exercises/difficulty-default-range difficulty)
          exercise (gen type scale difficulty low high)
          context (str type "/" difficulty "/" (:id scale))]
      (is (= type (:type exercise)) context)
      (is (= (:vexflow-key scale) (:key-signature exercise)) context)
      (is (seq (:steps exercise)) context)
      (is (every? (fn [step] (seq (:notes step))) (:steps exercise)) context)
      (is (every? (partial valid-note? low high)
                  (mapcat :notes (:steps exercise)))
          (str context " in range and spelled"))
      (is (= (frequencies (note-midis exercise))
             (frequencies (map :midi (:playback exercise))))
          (str context " playback matches steps")))))

(deftest chord-cardinality-scales-with-difficulty
  (testing "block chords are triads below intermediate and may be sevenths above"
    (doseq [[difficulty expected] [[:beginner #{3}]
                                   [:elementary #{3}]
                                   [:intermediate #{3 4}]
                                   [:advanced #{3 4}]]]
      (let [exercise (gen :chords-block (music/scale-by-id "D-major") difficulty)]
        (is (contains? expected (count (:notes (first (:steps exercise)))))
            (str difficulty " chord size")))))
  (testing "broken chords contain one note per step"
    (doseq [difficulty exercises/difficulty-order]
      (let [exercise (gen :chords-broken (music/scale-by-id "G-major") difficulty)]
        (is (every? #(= 1 (count (:notes %))) (:steps exercise))
            (str difficulty " broken chords are single-note steps"))))))

(deftest scale-exercise-shape
  (testing "step counts follow the note-count convention with the apex once"
    (doseq [[difficulty expected] [[:beginner 9] [:elementary 15] [:advanced 29]]]
      (let [scale (music/scale-by-id "C-major")
            exercise (gen :scales scale difficulty)
            midis (vec (note-midis exercise))
            apex (apply max midis)]
        (is (= expected (count (:steps exercise))) (str difficulty))
        (is (= apex (nth midis (quot (dec (count midis)) 2)))
            (str difficulty " apex in the middle"))
        (is (= 1 (count (filter #{apex} midis)))
            (str difficulty " apex played once"))))))

(deftest contrary-motion-rules
  (testing "starts and ends on a unison step keep on both staves"
    (doseq [difficulty exercises/difficulty-order]
      (let [exercise (gen :contrary-motion-scales
                          (music/scale-by-id "C-major") difficulty)
            first-step (:notes (first (:steps exercise)))
            last-step (:notes (last (:steps exercise)))]
        (is (= 1 (count (set (map :midi first-step)))))
        (is (= 1 (count (set (map :midi last-step)))))
        (is (= :bass (:clef (first first-step))))
        (is (= :treble (:clef (second first-step)))))))
  (testing "melodic minor is played as harmonic minor, and says so"
    (let [exercise (gen :contrary-motion-scales
                        (music/scale-by-id "A-melodic-minor") :elementary)]
      (is (= "A-harmonic-minor" (:id (:scale exercise))))
      (is (re-find #"selected: A melodic minor" (:label exercise)))))
  (testing "natural minor stays natural"
    (let [exercise (gen :contrary-motion-scales
                        (music/scale-by-id "A-natural-minor") :elementary)]
      (is (= "A-natural-minor" (:id (:scale exercise)))))))

(deftest progression-shapes
  (doseq [mode ["C-major" "A-natural-minor" "A-harmonic-minor" "A-melodic-minor"]
          difficulty [:beginner :intermediate]]
    (let [exercise (gen :progressions (music/scale-by-id mode) difficulty)]
      (is (<= 2 (count (:steps exercise)) 4) (str mode "/" difficulty))
      (is (every? #(= 3 (count (:notes %))) (:steps exercise))))))

(deftest narrow-range-adaptation
  (testing "a minimum-span custom range still yields in-range exercises"
    (doseq [type exercises/exercise-type-ids
            difficulty exercises/difficulty-order
            scale [(music/scale-by-id "C-major")
                   (music/scale-by-id "F#-major")
                   (music/scale-by-id "Eb-natural-minor")]]
      (let [low 48 high 60
            exercise (gen type scale difficulty low high)
            context (str type "/" difficulty "/" (:id scale))]
        (is (seq (:steps exercise)) context)
        (is (every? #(<= low % high) (note-midis exercise))
            (str context " respects the narrow range")))))
  (testing "all 48 scales fit a 12-semitone range for contrary motion and neighbor motifs"
    (doseq [type [:contrary-motion-scales :neighbor-passing]
            scale music/all-scales]
      (let [low 54 high 66
            exercise (gen type scale :advanced low high)
            context (str type "/" (:id scale))]
        (is (seq (:steps exercise)) context)
        (is (every? #(<= low % high) (note-midis exercise))
            (str context " in [54, 66]"))))))

(deftest exercise-metadata
  (let [exercise (gen :chords-block (music/scale-by-id "D-major") :intermediate)]
    (is (= 7 (:id exercise)))
    (is (string? (:label exercise)))
    (is (re-find #"D major" (:label exercise)))
    (is (= "D" (:key-signature exercise)))
    (is (= :chords-block (:type exercise)))
    (is (every? (fn [playback] (and (= 92 (:velocity playback))
                                    (= 550 (:duration-ms playback))))
                (:playback exercise)))))
