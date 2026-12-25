(ns omkamra.piano-trainer.music-test
  "JVM unit tests for pure music theory and spelling."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.piano-trainer.music :as music]))

(deftest midi-and-spelling-roundtrip
  (is (= 60 (music/spell->midi {:letter :c :acc :natural :octave 4})))
  (is (= 61 (music/spell->midi {:letter :c :acc :sharp :octave 4})))
  (is (= 61 (music/spell->midi {:letter :d :acc :flat :octave 4})))
  (is (= 79 (music/spell->midi {:letter :f :acc :double-sharp :octave 5})))
  (is (= "C4" (music/note-name (music/midi->spell 60))))
  (is (= "F##5" (music/note-name {:letter :f :acc :double-sharp :octave 5})))
  (is (= "f##/5" (music/note-key {:letter :f :acc :double-sharp :octave 5})))
  (testing "every MIDI number in range round-trips through its spelling"
    (doseq [midi (range music/min-midi (inc music/max-midi))]
      (is (= midi (music/spell->midi (music/midi->spell midi)))
          (str "roundtrip for MIDI " midi)))))

(deftest scale-inventory
  (is (= 48 (count music/all-scales)))
  (is (= 12 (count (filter #(= :major (:mode %)) music/all-scales))))
  (is (= 36 (count (filter #(not= :major (:mode %)) music/all-scales))))
  (is (= 48 (count (distinct music/scale-ids))))
  (testing "every scale has seven ascending degrees a whole tone apart at most"
    (doseq [scale music/all-scales]
      (let [midis (map :midi (:steps-asc scale))]
        (is (= 7 (count midis)))
        (is (apply < midis) (str (:id scale) " ascends"))
        ;; Harmonic minor legitimately contains one augmented second (3).
        (is (every? #(<= 1 % 3) (map - (rest midis) midis))
            (str (:id scale) " step sizes")))))
  (testing "key signatures match the conventional counts"
    (doseq [[id sharps flats] [["C-major" 0 0]
                               ["G-major" 1 0]
                               ["D-major" 2 0]
                               ["F#-major" 6 0]
                               ["F-major" 0 1]
                               ["Bb-major" 0 2]
                               ["Db-major" 0 5]
                               ["A-natural-minor" 0 0]
                               ["E-natural-minor" 1 0]
                               ["G#-natural-minor" 5 0]
                               ["Eb-natural-minor" 0 6]]]
      (let [scale (music/scale-by-id id)]
        (is (= sharps (:sharps scale)) (str id " sharps"))
        (is (= flats (:flats scale)) (str id " flats"))))))

(deftest vexflow-key-strings
  (let [supported #{"C" "Am" "G" "Em" "D" "Bm" "A" "F#m" "E" "C#m" "B" "G#m"
                    "F#" "D#m" "Db" "Bbm" "Ab" "Fm" "Eb" "Cm" "Bb" "Gm"
                    "F" "Dm" "Ebm" "G#"}]
    (doseq [scale music/all-scales]
      (is (contains? supported (:vexflow-key scale))
          (str (:id scale) " -> " (:vexflow-key scale)))))
  (is (= "Bb" (:vexflow-key (music/scale-by-id "Bb-major"))))
  (is (= "Ebm" (:vexflow-key (music/scale-by-id "Eb-natural-minor"))))
  (is (= "G#m" (:vexflow-key (music/scale-by-id "G#-harmonic-minor")))))

(deftest diatonic-spelling-in-keys
  (testing "sharp keys prefer sharps, flat keys prefer flats"
    (is (= "C#4" (music/note-name (music/spell-for-midi
                                   (music/scale-by-id "D-major") 61))))
    (is (= "Db4" (music/note-name (music/spell-for-midi
                                   (music/scale-by-id "Db-major") 61))))
    (is (= "F#4" (music/note-name (music/spell-for-midi
                                   (music/scale-by-id "C-major") 66))))
    (is (= "Gb4" (music/note-name (music/spell-for-midi
                                   (music/scale-by-id "Db-major") 66)))))
  (testing "notes of the key are spelled with the key signature"
    (is (= "Bb4" (music/note-name (music/spell-for-midi
                                   (music/scale-by-id "F-major") 70))))
    (is (= "F#4" (music/note-name (music/spell-for-midi
                                   (music/scale-by-id "G-major") 66))))))

(deftest minor-mode-alterations
  (testing "harmonic minor raises the seventh degree"
    (is (= "G#5" (music/note-name (nth (:steps-asc (music/scale-by-id "A-harmonic-minor")) 6)))))
  (testing "melodic minor raises the sixth and seventh ascending only"
    (let [scale (music/scale-by-id "A-melodic-minor")]
      (is (= ["F#5" "G#5"] (mapv music/note-name (subvec (:steps-asc scale) 5))))
      (is (= ["F5" "G5"] (mapv music/note-name (subvec (:steps-desc scale) 5))))))
  (testing "melodic and harmonic minor share the natural-minor key signature"
    (is (= (:key-pcs (music/scale-by-id "A-natural-minor"))
           (:key-pcs (music/scale-by-id "A-harmonic-minor"))))
    (is (= (:key-pcs (music/scale-by-id "A-natural-minor"))
           (:key-pcs (music/scale-by-id "A-melodic-minor"))))))

(deftest chord-qualities
  (let [c-major (music/scale-by-id "C-major")]
    (is (= :major (:quality (music/triad-on-degree c-major 1))))
    (is (= :minor (:quality (music/triad-on-degree c-major 2))))
    (is (= :minor (:quality (music/triad-on-degree c-major 6))))
    (is (= :diminished (:quality (music/triad-on-degree c-major 7))))
    (is (= :dominant-7 (:quality (music/seventh-on-degree c-major 5)))))
  (testing "harmonies use harmonic minor degrees for the minor modes"
    (is (= :major (:quality (music/triad-on-degree
                             (music/scale-by-id "A-harmonic-minor") 5))))
    (is (= :diminished (:quality (music/triad-on-degree
                                  (music/scale-by-id "A-natural-minor") 2))))
    (is (= :major (:quality (music/triad-on-degree
                             (music/scale-by-id "A-melodic-minor") 5))))))

(deftest chord-inversions
  (let [scale (music/scale-by-id "C-major")
        triad (:pitches (music/triad-on-degree scale 1))
        first-inv (music/invert-pitches triad 1)
        second-inv (music/invert-pitches triad 2)]
    (is (= [60 64 67] (mapv :midi triad)))
    (is (= [64 67 72] (mapv :midi first-inv)))
    (is (= [67 72 76] (mapv :midi second-inv)))))

(deftest range-normalization
  (is (= [33 96] (music/normalize-range 20 130)))
  (is (= [33 45] (music/normalize-range 33 34)))
  (is (= [48 63] (music/normalize-range 48 63)))
  (is (= [40 60] (music/normalize-range 60 40)))
  (is (= [40 52] (music/normalize-range 40 41)))
  (is (<= music/min-range-span (- (second (music/normalize-range 90 91))
                                  (first (music/normalize-range 90 91)))))
  (is (= 40 (music/clamp-low 90 40)))
  (is (= 96 (music/clamp-high 60 200))))

(deftest clef-assignment
  (is (= :bass (music/clef-for-midi 59)))
  (is (= :treble (music/clef-for-midi 60)))
  (is (= :treble (music/clef-for-midi 96))))
