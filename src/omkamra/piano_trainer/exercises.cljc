(ns omkamra.piano-trainer.exercises
  "Pure generators for the ten piano-trainer exercise types.

  Every generator returns an exercise map:

      {:id n
       :type keyword
       :scale concrete-scale
       :key-signature vexflow-key
       :label \"D major — Block Triad (1st inv.)\"
       :steps [{:notes [{:midi 62 :spell {...} :clef :treble} ...]} ...]
       :playback [{:midi 62 :start-ms 0 :duration-ms 550 :velocity 92} ...]}

  Generators take an options map that includes an optional `:roll` function
  (0-arity, returning a double in `[0, 1)`) so tests can inject a deterministic
  stream. No browser dependencies: this namespace runs on the JVM."
  (:require [omkamra.piano-trainer.music :as music]))

(def difficulties
  "Complexity tiers. `:min-midi`/`:max-midi` are only the preset range; the
  generators always respect the range supplied in the options."
  {:beginner
   {:label "Beginner"
    :min-midi 48 :max-midi 72
    :max-interval-degree 5
    :chord-kinds #{:triad}
    :arpeggio-styles #{:asc :desc}
    :scale-notes [5]
    :melody-length [3 4]
    :stable-ending? true
    :neighbor-patterns #{:upper :lower :passing}
    :progression-inversions? false}
   :elementary
   {:label "Elementary"
    :min-midi 41 :max-midi 79
    :max-interval-degree 8
    :chord-kinds #{:triad}
    :arpeggio-styles #{:asc :desc}
    :scale-notes [8]
    :melody-length [4 5]
    :stable-ending? true
    :neighbor-patterns #{:upper :lower :passing}
    :progression-inversions? false}
   :intermediate
   {:label "Intermediate"
    :min-midi 36 :max-midi 84
    :max-interval-degree 8
    :chord-kinds #{:triad :seventh}
    :arpeggio-styles #{:asc :desc :up-down}
    :scale-notes [8 15]
    :melody-length [5 6 7]
    :stable-ending? true
    :neighbor-patterns #{:upper :lower :passing :enclosure}
    :progression-inversions? true}
   :advanced
   {:label "Advanced"
    :min-midi 33 :max-midi 96
    :max-interval-degree 10
    :chord-kinds #{:triad :seventh}
    :arpeggio-styles #{:asc :desc :up-down}
    :scale-notes [15 8]
    :melody-length [6 7 8]
    :stable-ending? true
    :neighbor-patterns #{:upper :lower :passing :enclosure}
    :progression-inversions? true}})

(def difficulty-order [:beginner :elementary :intermediate :advanced])

(def exercise-types
  "The ten exercise types in selector order."
  [{:id :single-notes :label "Single Notes"}
   {:id :intervals-melodic :label "Intervals — Melodic"}
   {:id :intervals-harmonic :label "Intervals — Harmonic"}
   {:id :chords-block :label "Chords — Block"}
   {:id :chords-broken :label "Chords — Broken"}
   {:id :melodies :label "Short Melodies"}
   {:id :scales :label "Scales"}
   {:id :contrary-motion-scales :label "Contrary-Motion Scales"}
   {:id :progressions :label "Diatonic Progressions"}
   {:id :neighbor-passing :label "Neighbor / Passing Tones"}])

(def exercise-type-ids (mapv :id exercise-types))

(def exercise-type-labels
  (into {} (map (fn [{:keys [id label]}] [id label]) exercise-types)))

(defn difficulty-default-range
  "The `[low high]` preset range of a difficulty tier."
  [difficulty]
  (let [{:keys [min-midi max-midi]} (get difficulties difficulty
                                         (:beginner difficulties))]
    [min-midi max-midi]))

(defn normalize-difficulty
  [difficulty]
  (if (contains? difficulties difficulty) difficulty :beginner))

(defn normalize-type
  [type]
  (if (contains? exercise-type-labels type) type :single-notes))

;;; ---------------------------------------------------------------------------
;;; Random helpers
;;; ---------------------------------------------------------------------------

(defn- roll
  [opts]
  (or (:roll opts) rand))

(defn- roll-int [roll n]
  (long (Math/floor (* (double (roll)) (double n)))))

(defn- roll-pick [roll coll]
  {:pre [(seq coll)]}
  (let [coll (vec coll)]
    (nth coll (min (dec (count coll)) (roll-int roll (count coll))))))

;;; ---------------------------------------------------------------------------
;;; Pitches, notes and steps
;;; ---------------------------------------------------------------------------

(defn- note
  "A rendered note from a spelled pitch and an explicit clef."
  [pitch clef]
  {:midi (:midi pitch)
   :spell (select-keys pitch [:letter :acc :octave])
   :clef clef})

(defn- auto-note [pitch]
  (note pitch (music/clef-for-midi (:midi pitch))))

(defn- average [xs]
  (/ (double (reduce + xs)) (count xs)))

(defn- group-clef
  "Keep a simultaneous group on one staff: treble when it sits at or above
  middle C on average, bass otherwise."
  [pitches]
  (if (>= (average (map :midi pitches)) 60) :treble :bass))

(defn- fitting-indices
  "Scale step indices whose pitch fits `[low, high]`."
  [scale direction low high]
  (vec (filter (fn [index]
                 (<= low (:midi (music/scale-step scale index direction)) high))
               (range -28 29))))

(defn- step-single
  "A one-note step at scale `index`."
  [scale index direction]
  {:notes [(auto-note (music/scale-step scale index direction))]})

(defn- steps->playback [steps]
  (let [step-ms 700]
    (vec (mapcat (fn [index {:keys [notes]}]
                   (map (fn [{:keys [midi]}]
                          {:midi midi
                           :start-ms (* index step-ms)
                           :duration-ms 550
                           :velocity 92})
                        notes))
                 (range) steps))))

(defn- exercise [opts type scale label steps]
  {:id (:id opts 0)
   :type type
   :scale scale
   :key-signature (:vexflow-key scale)
   :label label
   :steps steps
   :playback (steps->playback steps)})

(defn- scale-label [scale] (:label scale))

;;; ---------------------------------------------------------------------------
;;; Chords
;;; ---------------------------------------------------------------------------

(defn- chord-steps [degree kind]
  (let [root (dec degree)]
    (case kind
      :seventh [root (+ root 2) (+ root 4) (+ root 6)]
      [root (+ root 2) (+ root 4)])))

(defn- chord-pitches [scale degree kind inversion octave-offset]
  (let [pitches (mapv #(music/scale-step scale % :harmonic octave-offset)
                      (chord-steps degree kind))]
    (music/invert-pitches pitches inversion)))

(defn- chord-kind-label [kind]
  (case kind :seventh "7th" "Triad"))

(defn- inversion-label [inversion]
  (case inversion
    0 "root"
    1 "1st inv."
    2 "2nd inv."
    3 "3rd inv."
    "root"))

(defn- inversion-choices [difficulty kind]
  (let [max-inversion (if (= kind :seventh) 3 2)
        base (case difficulty
               :beginner [0]
               :elementary [0 1 2]
               :intermediate [0 1 2 3]
               :advanced [1 2 3 1 2 3 0])]
    (vec (filter #(<= % max-inversion) base))))

(defn- pick-kind [difficulty roll]
  (let [{:keys [chord-kinds]} (get difficulties difficulty)]
    (if (= #{:triad} chord-kinds)
      :triad
      (if (< (roll) 0.6) :triad :seventh))))

(defn- fitting-chord
  "Find an in-range voicing of the chord on `degree`. Returns
  `{:pitches [...] :inversion n :kind k}` or nil."
  [scale degree kind inversions low high roll]
  (let [candidates (vec (for [offset (range -3 4)
                              inversion inversions
                              :let [pitches (chord-pitches scale degree kind inversion offset)]
                              :when (every? #(<= low (:midi %) high) pitches)]
                          {:pitches pitches :inversion inversion :kind kind}))]
    (when (seq candidates)
      (roll-pick roll candidates))))

;;; ---------------------------------------------------------------------------
;;; Generators
;;; ---------------------------------------------------------------------------

(defn- generate-single-note [opts scale]
  (let [roll (roll opts)
        [low high] [(:min-midi opts) (:max-midi opts)]
        indices (fitting-indices scale :asc low high)]
    (if (empty? indices)
      (exercise opts :single-notes scale (str (scale-label scale) " — Single Note")
                [{:notes [(auto-note (music/scale-step scale 0 :asc 0))]}])
      (let [index (roll-pick roll indices)]
        (exercise opts :single-notes scale (str (scale-label scale) " — Single Note")
                  [(step-single scale index :asc)])))))

(defn- interval-indices
  "Pick a root and second scale index a diatonic interval apart, both in range."
  [scale low high max-degree roll]
  (let [indices (set (fitting-indices scale :asc low high))
        lo (apply min indices)
        hi (apply max indices)
        candidates (vec (for [root indices
                              distance (range 1 max-degree)
                              second [(- root distance) (+ root distance)]
                              :when (<= lo second hi)]
                          [root second]))]
    (when (seq candidates)
      (roll-pick roll candidates))))

(defn- generate-interval-melodic [opts scale]
  (let [roll (roll opts)
        [low high] [(:min-midi opts) (:max-midi opts)]
        difficulty (:difficulty opts)
        max-degree (:max-interval-degree (get difficulties difficulty))
        pair (interval-indices scale low high max-degree roll)
        [a b] (or pair [(first (fitting-indices scale :asc low high))
                        (first (fitting-indices scale :asc low high))])]
    (exercise opts :intervals-melodic scale
              (str (scale-label scale) " — Melodic Interval")
              [(step-single scale a :asc) (step-single scale b :asc)])))

(defn- generate-interval-harmonic [opts scale]
  (let [roll (roll opts)
        [low high] [(:min-midi opts) (:max-midi opts)]
        difficulty (:difficulty opts)
        max-degree (:max-interval-degree (get difficulties difficulty))
        pair (interval-indices scale low high max-degree roll)
        [a b] (or pair [(first (fitting-indices scale :asc low high))
                        (first (fitting-indices scale :asc low high))])
        pitches (mapv #(music/scale-step scale % :asc 0) [a b])
        clef (group-clef pitches)]
    (exercise opts :intervals-harmonic scale
              (str (scale-label scale) " — Harmonic Interval")
              [{:notes (mapv #(note % clef) pitches)}])))

(defn- generate-chord [opts scale broken?]
  (let [roll (roll opts)
        [low high] [(:min-midi opts) (:max-midi opts)]
        difficulty (:difficulty opts)
        kind (pick-kind difficulty roll)
        degree (roll-pick roll (range 1 8))
        inversions (inversion-choices difficulty kind)
        voicing (or (fitting-chord scale degree kind inversions low high roll)
                    (fitting-chord scale degree kind [0] low high roll))]
    (if (nil? voicing)
      (generate-single-note opts scale)
      (let [{:keys [pitches inversion kind]} voicing
            type (if broken? :chords-broken :chords-block)
            descriptor (str (if broken? "Broken " "Block ")
                            (chord-kind-label kind) " (" (inversion-label inversion) ")")
            label (str (scale-label scale) " — " descriptor)]
        (if broken?
          (let [style (roll-pick roll (vec (:arpeggio-styles (get difficulties difficulty))))
                ordered (case style
                          :asc (vec (sort-by :midi pitches))
                          :desc (vec (sort-by :midi > pitches))
                          :up-down (let [asc (vec (sort-by :midi pitches))]
                                     (into asc (reverse (subvec asc 0 (dec (count asc)))))))
                clef (group-clef pitches)]
            (exercise opts type scale label
                      (mapv (fn [pitch] {:notes [(note pitch clef)]}) ordered)))
          (let [clef (group-clef pitches)]
            (exercise opts type scale label
                      [{:notes (mapv #(note % clef) pitches)}])))))))

(defn- generate-melody [opts scale]
  (let [roll (roll opts)
        [low high] [(:min-midi opts) (:max-midi opts)]
        difficulty (:difficulty opts)
        config (get difficulties difficulty)
        length (roll-pick roll (:melody-length config))
        lo (first (fitting-indices scale :asc low high))
        hi (last (fitting-indices scale :asc low high))
        start (+ lo (roll-int roll (inc (- hi lo))))
        deltas (fn [] (let [r (roll)]
                        (cond (< r 0.40) 1
                              (< r 0.80) -1
                              (< r 0.90) 2
                              (< r 0.95) -2
                              (< r 0.98) 4
                              :else -3)))
        raw (loop [n 1 acc [start]]
              (if (>= n length)
                acc
                (let [nxt (-> (+ (peek acc) (deltas)) (max lo) (min hi))]
                  (recur (inc n) (conj acc nxt)))))
        stable? (fn [index] (contains? #{0 2 4} (mod index 7)))
        raw (if (:stable-ending? config)
              (let [last-index (peek raw)]
                (cond
                  (stable? last-index) raw
                  (and (<= (inc last-index) hi) (stable? (inc last-index)))
                  (conj (pop raw) (inc last-index))
                  (and (>= (dec last-index) lo) (stable? (dec last-index)))
                  (conj (pop raw) (dec last-index))
                  :else raw))
              raw)]
    (exercise opts :melodies scale (str (scale-label scale) " — Melody")
              (mapv #(step-single scale % :asc) raw))))

(defn- generate-scale [opts scale]
  (let [[low high] [(:min-midi opts) (:max-midi opts)]
        difficulty (:difficulty opts)
        config (get difficulties difficulty)
        fits? (fn [note-count]
                (some (fn [offset]
                        (let [asc (map #(music/scale-step scale % :asc offset)
                                       (range note-count))
                              desc (map #(music/scale-step scale % :desc offset)
                                        (range (- note-count 2) -1 -1))
                              all (concat asc desc)]
                          (when (every? #(<= low (:midi %) high) all)
                            {:note-count note-count :pitches all})))
                      (range -4 5)))
        chosen (or (some fits? (:scale-notes config))
                   (some fits? [8 5 4]))
        note-count (:note-count chosen 5)
        pitches (or (:pitches chosen)
                    (map #(music/scale-step scale % :asc 0) (range 5)))
        octaves (if (>= note-count 15) "2-octave"
                    (if (>= note-count 8) "1-octave" "5-note"))]
    (exercise opts :scales scale
              (str (scale-label scale) " — Scale (" octaves ")")
              (mapv (fn [pitch] {:notes [(auto-note pitch)]}) pitches))))

(defn- generate-contrary-motion [opts scale]
  (let [[low high] [(:min-midi opts) (:max-midi opts)]
        harmonic? (contains? #{:harmonic-minor :melodic-minor} (:mode scale))
        used-scale (if harmonic?
                     (music/make-scale (:root scale) :harmonic-minor)
                     scale)
        fits? (fn [span]
                (some (fn [offset]
                        (let [right (map #(music/scale-step used-scale % :harmonic offset)
                                         (range (inc span)))
                              left (map #(music/scale-step used-scale % :harmonic offset)
                                        (range (- span) 1))
                              all (concat right left)]
                          (when (every? (fn [p] (<= low (:midi p) high)) all)
                            {:span span :offset offset})))
                      (range -4 5)))
        chosen (or (some fits? [7 4 3 2 1]) {:span 1 :offset 0})
        span (:span chosen 4)
        offset (:offset chosen 0)
        index-seq (concat (range 0 (inc span)) (range (dec span) -1 -1))
        label (if (and harmonic? (= :melodic-minor (:mode scale)))
                (str (scale-label used-scale) " — Contrary Motion (selected: "
                     (scale-label scale) ")")
                (str (scale-label scale) " — Contrary Motion"))
        steps (mapv (fn [index]
                      (let [right (music/scale-step used-scale index :harmonic offset)
                            left (music/scale-step used-scale (- index) :harmonic offset)]
                        {:notes [(note left :bass) (note right :treble)]}))
                    index-seq)]
    (exercise opts :contrary-motion-scales used-scale label steps)))

;;; ---------------------------------------------------------------------------
;;; Progressions
;;; ---------------------------------------------------------------------------

(def progression-templates
  {:major [[1 4 5 1] [1 5 6 4] [2 5 1] [1 6 4 5]]
   :natural-minor [[1 4 5 1] [1 6 3 7] [1 4 7 3]]
   :harmonic-minor [[1 4 5 1] [2 5 1] [1 6 2 5]]
   :melodic-minor [[1 4 5 1] [2 5 1] [1 4 5 6]]})

(defn- chord-distance [previous candidate]
  (let [a (sort (map :midi previous))
        b (sort (map :midi candidate))]
    (reduce + (map (fn [x y] (Math/abs (- x y))) a b))))

(defn- progression-chords
  "Build the progression with root-position or voice-led inversions, choosing an
  octave placement that keeps every chord in range."
  [scale degrees low high voice-led?]
  (some (fn [offset]
          (let [chords (reduce
                        (fn [acc degree]
                          (let [options (if voice-led?
                                          (for [inv (range 3)]
                                            (chord-pitches scale degree :triad inv offset))
                                          [(chord-pitches scale degree :triad 0 offset)])
                                chosen (if (and voice-led? (seq acc))
                                         (apply min-key #(chord-distance (peek acc) %) options)
                                         (first options))]
                            (conj acc chosen)))
                        []
                        degrees)]
            (when (every? (fn [chord] (every? #(<= low (:midi %) high) chord)) chords)
              chords)))
        (range -4 5)))

(defn- excursion [low high chords]
  (reduce + (for [chord chords
                  pitch chord]
              (cond (< (:midi pitch) low) (- low (:midi pitch))
                    (> (:midi pitch) high) (- (:midi pitch) high)
                    :else 0))))

(defn- best-effort-progression
  "Root-position voicings at the octave placement that exceeds the range least,
  as a last resort when no placement fits. `generate` clamps the result."
  [scale degrees low high]
  (->> (range -4 5)
       (map (fn [offset]
              [offset (mapv #(chord-pitches scale % :triad 0 offset) degrees)]))
       (apply min-key (fn [[_ chords]] (excursion low high chords)))
       second))

(defn- generate-progression [opts scale]
  (let [roll (roll opts)
        [low high] [(:min-midi opts) (:max-midi opts)]
        difficulty (:difficulty opts)
        voice-led? (:progression-inversions? (get difficulties difficulty))
        templates (get progression-templates (:mode scale)
                       (get progression-templates :major))
        degrees (roll-pick roll templates)
        chords (or (progression-chords scale degrees low high voice-led?)
                   (progression-chords scale degrees low high true)
                   (best-effort-progression scale degrees low high))
        label (str (scale-label scale) " — Progression")]
    (if (nil? chords)
      (generate-single-note opts scale)
      (exercise opts :progressions scale label
                (mapv (fn [chord]
                        {:notes (mapv #(note % (group-clef chord)) chord)})
                      chords)))))

;;; ---------------------------------------------------------------------------
;;; Neighbor / passing tones
;;; ---------------------------------------------------------------------------

(def neighbor-patterns
  {:upper [0 1 0]
   :lower [0 -1 0]
   :passing [0 1 2]
   :passing-down [0 -1 -2]
   :enclosure [1 -2 0]
   :double-neighbor [1 -1 0]})

(defn- generate-neighbor-passing [opts scale]
  (let [roll (roll opts)
        [low high] [(:min-midi opts) (:max-midi opts)]
        difficulty (:difficulty opts)
        patterns (:neighbor-patterns (get difficulties difficulty))
        pattern (roll-pick roll (map #(get neighbor-patterns %) patterns))
        base-indices (fitting-indices scale :asc low high)
        lo (first base-indices)
        hi (last base-indices)
        candidates (vec (for [base base-indices
                              :let [indices (map #(+ base %) pattern)]
                              :when (every? #(<= lo % hi) indices)]
                          indices))
        indices (or (when (seq candidates) (roll-pick roll candidates)) [lo lo lo])
        label (str (scale-label scale) " — Neighbor / Passing Tone")]
    (exercise opts :neighbor-passing scale label
              (mapv #(step-single scale % :asc) indices))))

;;; ---------------------------------------------------------------------------
;;; Entry point
;;; ---------------------------------------------------------------------------

(defn- clamp-note
  "Clamp a note into `[low, high]`, respelling it when the MIDI number changes.
  A last-resort adaptation for ranges too narrow for a generator's ideal shape."
  [scale low high note]
  (let [midi (-> (:midi note) (max low) (min high))]
    (if (= midi (:midi note))
      note
      {:midi midi
       :spell (music/spell-for-midi scale midi)
       :clef (:clef note)})))

(defn generate
  "Generate one exercise.

  Options:
  - `:type` one of `exercise-type-ids`;
  - `:scale` a concrete scale (never `:random`);
  - `:difficulty` one of `difficulty-order`;
  - `:min-midi`/`:max-midi` the active range;
  - `:id` the exercise id (assigned by the session);
  - `:roll` optional deterministic random source."
  [opts]
  (let [type (normalize-type (:type opts))
        scale (:scale opts)
        difficulty (normalize-difficulty (:difficulty opts))
        [preset-low preset-high] (difficulty-default-range difficulty)
        opts (-> opts
                 (update :min-midi #(or % preset-low))
                 (update :max-midi #(or % preset-high))
                 (assoc :difficulty difficulty))
        opts (if (> (:min-midi opts) (:max-midi opts))
               (assoc opts :min-midi (:max-midi opts) :max-midi (:min-midi opts))
               opts)
        exercise (case type
                   :single-notes (generate-single-note opts scale)
                   :intervals-melodic (generate-interval-melodic opts scale)
                   :intervals-harmonic (generate-interval-harmonic opts scale)
                   :chords-block (generate-chord opts scale false)
                   :chords-broken (generate-chord opts scale true)
                   :melodies (generate-melody opts scale)
                   :scales (generate-scale opts scale)
                   :contrary-motion-scales (generate-contrary-motion opts scale)
                   :progressions (generate-progression opts scale)
                   :neighbor-passing (generate-neighbor-passing opts scale))
        low (:min-midi opts)
        high (:max-midi opts)
        spell-scale (:scale exercise)
        steps (mapv (fn [step]
                      (update step :notes
                              (fn [notes]
                                (mapv #(clamp-note spell-scale low high %) notes))))
                    (:steps exercise))]
    (assoc exercise :steps steps :playback (steps->playback steps))))
