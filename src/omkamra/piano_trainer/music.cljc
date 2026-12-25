(ns omkamra.piano-trainer.music
  "Pure music theory for the piano trainer.

  Pitch/MIDI arithmetic, enharmonic spelling, the 48 standard tonal scales
  (major, natural/harmonic/melodic minor) with their key signatures and
  VexFlow key strings, and grand-staff clef assignment.

  There are no browser dependencies, so this namespace is exercised directly on
  the JVM by `music_test.clj`."
  (:require [clojure.string :as str]))

;;; ---------------------------------------------------------------------------
;;; Notes: letters, accidentals and MIDI numbers
;;; ---------------------------------------------------------------------------

(def letters
  "The seven diatonic letters, in pitch order from C."
  [:c :d :e :f :g :a :b])

(def letter-position
  {:c 0 :d 1 :e 2 :f 3 :g 4 :a 5 :b 6})

(def letter-semitone
  {:c 0 :d 2 :e 4 :f 5 :g 7 :a 9 :b 11})

(def semitone-letter
  (into {} (map (fn [[letter semitone]] [semitone letter]) letter-semitone)))

(def acc-offset
  {:double-flat -2 :flat -1 :natural 0 :sharp 1 :double-sharp 2})

(def offset-acc
  (into {} (map (fn [[acc offset]] [offset acc]) acc-offset)))

(defn acc-suffix
  "Return the ASCII suffix for an accidental, e.g. `:sharp` -> \"#\"."
  [acc]
  (case (or acc :natural)
    :natural ""
    :sharp "#"
    :flat "b"
    :double-sharp "##"
    :double-flat "bb"))

(defn spell->midi
  "Return the MIDI number of a spelled note `{:letter :acc :octave}`.

  Uses scientific pitch notation: C4 is MIDI 60."
  [{:keys [letter acc octave]}]
  (+ (* 12 (inc octave))
     (letter-semitone letter)
     (get acc-offset (or acc :natural) 0)))

(defn spell-pc
  "Return the pitch class (0-11) of a spelled note."
  [spell]
  (mod (spell->midi spell) 12))

(defn note-name
  "Return the scientific name of a spelled note, e.g. \"C#4\" or \"F##4\"."
  [{:keys [letter acc octave]}]
  (str (str/upper-case (name letter)) (acc-suffix acc) octave))

(defn note-key
  "Return the VexFlow key string of a spelled note, e.g. \"c#/4\" or \"f##/4\"."
  [{:keys [letter acc octave]}]
  (str (str/lower-case (name letter)) (acc-suffix acc) "/" octave))

;;; ---------------------------------------------------------------------------
;;; Range arithmetic
;;; ---------------------------------------------------------------------------

(def min-midi "Lowest allowed exercise pitch: A1." 33)
(def max-midi "Highest allowed exercise pitch: C7." 96)
(def min-range-span "Minimum allowed range span in semitones." 12)

(defn clamp-midi [midi]
  (-> midi (max min-midi) (min max-midi)))

(defn range-span [{:keys [min-midi max-midi]}]
  (- max-midi min-midi))

(defn normalize-range
  "Clamp a `[low high]` range into `[33, 96]` while keeping a span of at least
  12 semitones. When the pair is too narrow or inverted the upper bound is
  pushed up when there is room, otherwise the lower bound is pushed down."
  [low high]
  (let [low (clamp-midi low)
        high (clamp-midi high)
        [low high] (if (<= low high) [low high] [high low])]
    (if (<= min-range-span (- high low))
      [low high]
      (let [high' (min max-midi (+ low min-range-span))]
        (if (<= min-range-span (- high' low))
          [low high']
          [(max min-midi (- high min-range-span)) high])))))

(defn clamp-low
  "Clamp `low` alone, pushing it down so `high` keeps the minimum span."
  [low high]
  (first (normalize-range (min low high) high)))

(defn clamp-high
  "Clamp `high` alone, pushing it up so `low` keeps the minimum span."
  [low high]
  (second (normalize-range low (max low high))))

(defn clef-for-midi
  "Grand-staff clef for a pitch: MIDI 60 (C4) and above is treble, else bass."
  [midi]
  (if (>= midi 60) :treble :bass))

;;; ---------------------------------------------------------------------------
;;; Arithmetic helpers shared by JVM and CLJS
;;; ---------------------------------------------------------------------------

(defn- floor-div [a b]
  (long (Math/floor (/ (double a) (double b)))))

(defn- floor-mod [a b]
  (- a (* b (floor-div a b))))

;;; ---------------------------------------------------------------------------
;;; Scales
;;; ---------------------------------------------------------------------------

(def pattern-major [0 2 4 5 7 9 11])
(def pattern-natural-minor [0 2 3 5 7 8 10])
(def pattern-harmonic-minor [0 2 3 5 7 8 11])
(def pattern-melodic-minor-asc [0 2 3 5 7 9 11])

(def mode-labels
  {:major "major"
   :natural-minor "natural minor"
   :harmonic-minor "harmonic minor"
   :melodic-minor "melodic minor"})

(defn- diff->acc
  [diff]
  (case diff
    0 :natural
    1 :sharp
    2 :double-sharp
    10 :double-flat
    11 :flat
    (throw (ex-info "unspellable scale degree" {:diff diff}))))

(defn- build-degrees
  "Spell one octave of a scale as `{:letter :acc :octave}` maps, starting at
  `root` (octave 4), by moving one diatonic letter per `pattern` semitone step."
  [root pattern]
  (let [root (assoc root :octave (or (:octave root) 4))
        root-letter (letter-position (:letter root))
        root-pc (spell->midi root)]
    (mapv (fn [index interval]
            (let [absolute (+ root-letter index)
                  letter (nth letters (mod absolute 7))
                  octave (+ (:octave root) (floor-div absolute 7))
                  natural-pc (letter-semitone letter)
                  target-pc (mod (+ root-pc interval) 12)
                  diff (mod (- target-pc natural-pc) 12)]
              {:letter letter
               :acc (diff->acc diff)
               :octave octave}))
          (range 7)
          pattern)))

(defn- with-midi
  "Attach the MIDI number to each spelled step."
  [steps]
  (mapv #(assoc % :midi (spell->midi %)) steps))

(defn- steps->key-pcs
  "Map pitch class -> `{:letter :acc}` for the key-signature notes."
  [steps]
  (into {}
        (map (fn [step]
               [(spell-pc step) (select-keys step [:letter :acc])]))
        steps))

(defn- root-name
  [{:keys [letter acc]}]
  (str (str/upper-case (name letter)) (acc-suffix acc)))

(defn make-scale
  "Build a concrete scale from a root spelling (octave 4) and a mode."
  [root mode]
  (let [major (build-degrees root pattern-major)
        natural (build-degrees root pattern-natural-minor)
        harmonic (build-degrees root pattern-harmonic-minor)
        melodic (build-degrees root pattern-melodic-minor-asc)
        [steps-asc steps-desc steps-harmonic key-steps]
        (case mode
          :major [major major major major]
          :natural-minor [natural natural natural natural]
          :harmonic-minor [harmonic harmonic harmonic natural]
          :melodic-minor [melodic natural harmonic natural])
        accidentals (keep :acc key-steps)
        key-name (root-name root)
        minor? (not= mode :major)]
    {:id (str key-name "-" (clojure.core/name mode))
     :label (str key-name " " (get mode-labels mode))
     :root root
     :mode mode
     :steps-asc (with-midi steps-asc)
     :steps-desc (with-midi steps-desc)
     :steps-harmonic (with-midi steps-harmonic)
     :key-steps (with-midi key-steps)
     :key-pcs (steps->key-pcs key-steps)
     :sharps (count (filter #{:sharp :double-sharp} accidentals))
     :flats (count (filter #{:flat :double-flat} accidentals))
     :vexflow-key (if minor? (str key-name "m") key-name)}))

(def major-roots
  "The 12 standard major key roots, preferring conventional key signatures."
  [{:letter :c :acc :natural}
   {:letter :g :acc :natural}
   {:letter :d :acc :natural}
   {:letter :a :acc :natural}
   {:letter :e :acc :natural}
   {:letter :b :acc :natural}
   {:letter :f :acc :sharp}
   {:letter :d :acc :flat}
   {:letter :a :acc :flat}
   {:letter :e :acc :flat}
   {:letter :b :acc :flat}
   {:letter :f :acc :natural}])

(def minor-roots
  "The 12 standard minor key roots (relative-major key signatures)."
  [{:letter :a :acc :natural}
   {:letter :e :acc :natural}
   {:letter :b :acc :natural}
   {:letter :f :acc :sharp}
   {:letter :c :acc :sharp}
   {:letter :g :acc :sharp}
   {:letter :e :acc :flat}
   {:letter :b :acc :flat}
   {:letter :f :acc :natural}
   {:letter :c :acc :natural}
   {:letter :g :acc :natural}
   {:letter :d :acc :natural}])

(def all-scales
  "The 48 standard tonal scales, major first then the three minor modes."
  (vec (concat
        (map #(make-scale % :major) major-roots)
        (mapcat (fn [mode] (map #(make-scale % mode) minor-roots))
                [:natural-minor :harmonic-minor :melodic-minor]))))

(def scales-by-id
  (into {} (map (fn [scale] [(:id scale) scale])) all-scales))

(def scale-ids
  "Concrete scale ids in selector order."
  (mapv :id all-scales))

(def random-scale-id "random")

(defn scale-by-id
  "Look up a concrete scale, falling back to C major for unknown ids."
  [id]
  (or (get scales-by-id id) (get scales-by-id "C-major")))

(defn random-scale
  "Pick a concrete scale uniformly at random (for the \"Random\" selector)."
  []
  (rand-nth all-scales))

(defn resolve-scale
  "Resolve a persisted/selected scale id to a concrete scale. `\"random\"`
  picks a fresh concrete scale; unknown ids fall back to C major."
  [id]
  (if (= id random-scale-id)
    (random-scale)
    (scale-by-id id)))

(defn scale-pcs
  "The set of pitch classes belonging to the scale (ascending and descending)."
  [{:keys [steps-asc steps-desc]}]
  (into #{} (map spell-pc) (concat steps-asc steps-desc)))

;;; ---------------------------------------------------------------------------
;;; Scale steps and diatonic spelling
;;; ---------------------------------------------------------------------------

(defn scale-step
  "Return the spelled pitch of `step` (0 = tonic) in `direction`, one of
  `:asc`, `:desc` or `:harmonic` (used for chords/progressions). Steps beyond
  the seventh continue into the next octave; negative steps go below the tonic.
  `octave-offset` transposes the result by whole octaves."
  ([scale step] (scale-step scale step :asc 0))
  ([scale step direction] (scale-step scale step direction 0))
  ([scale step direction octave-offset]
   (let [steps (get scale (keyword (str "steps-" (name direction))))
         index (floor-mod step 7)
         shift (+ (floor-div step 7) octave-offset)
         base (nth steps index)
         spell (update base :octave + shift)]
     (assoc spell :midi (spell->midi spell)))))

(defn- fit-octave
  "Place a letter/accidental as close to `midi` as possible."
  [letter acc midi]
  (let [guess (- (floor-div midi 12) 1)
        delta (- midi (spell->midi {:letter letter :acc acc :octave guess}))]
    {:letter letter
     :acc acc
     :octave (+ guess (floor-div delta 12))}))

(defn spell-for-midi
  "Spell `midi` relative to `scale`'s key signature.

  Notes that belong to the key are spelled diatonically; chromatic notes
  prefer sharps in sharp keys, flats in flat keys, and sharps in C major /
  A minor."
  [scale midi]
  (let [pc (mod midi 12)]
    (if-let [spell (get (:key-pcs scale) pc)]
      (fit-octave (:letter spell) (:acc spell) midi)
      (if-let [natural-letter (semitone-letter pc)]
        ;; A natural pitch outside the key is a cancellation, e.g. F natural
        ;; in G major, so it keeps its natural letter.
        (fit-octave natural-letter :natural midi)
        (let [flats (long (or (:flats scale) 0))
              sharps (long (or (:sharps scale) 0))
              prefer (cond (pos? flats) :flat (pos? sharps) :sharp :else :sharp)
              sharp-letter (semitone-letter (mod (dec pc) 12))
              flat-letter (semitone-letter (mod (inc pc) 12))
              [letter acc] (case prefer
                             :sharp (if sharp-letter
                                      [sharp-letter :sharp]
                                      [flat-letter :flat])
                             :flat (if flat-letter
                                     [flat-letter :flat]
                                     [sharp-letter :sharp]))]
          (fit-octave letter acc midi))))))

(defn midi->spell
  "Spell an arbitrary MIDI number without a key context (sharp preference,
  natural spellings for C major)."
  [midi]
  (spell-for-midi {} midi))

;;; ---------------------------------------------------------------------------
;;; Chords
;;; ---------------------------------------------------------------------------

(def chord-formulas
  "Semitone formulas from the chord root."
  {:major [0 4 7]
   :minor [0 3 7]
   :diminished [0 3 6]
   :augmented [0 4 8]
   :major-7 [0 4 7 11]
   :dominant-7 [0 4 7 10]
   :minor-7 [0 3 7 10]
   :half-diminished-7 [0 3 6 10]
   :diminished-7 [0 3 6 9]
   :minor-major-7 [0 3 7 11]})

(defn chord-quality
  "Classify three or four simultaneously sounding pitches (ascending)."
  [pitches]
  (let [midis (sort (map :midi pitches))
        intervals (map - (rest midis) midis)
        root-to-fifth (when (>= (count midis) 3) (- (nth midis 2) (nth midis 0)))
        root-to-seventh (when (>= (count midis) 4) (- (nth midis 3) (nth midis 0)))
        third (first intervals)]
    (if root-to-seventh
      (case [third root-to-fifth root-to-seventh]
        [4 7 11] :major-7
        [4 7 10] :dominant-7
        [3 7 10] :minor-7
        [3 6 10] :half-diminished-7
        [3 6 9] :diminished-7
        [3 7 11] :minor-major-7
        :unknown)
      (case [third root-to-fifth]
        [4 7] :major
        [3 7] :minor
        [3 6] :diminished
        [4 8] :augmented
        :unknown))))

(defn triad-on-degree
  "Build the diatonic triad on 1-based scale `degree`, using the scale's
  harmonic steps (harmonic minor for melodic minor)."
  [scale degree]
  (let [root (scale-step scale (dec degree) :harmonic)
        third (scale-step scale (+ 2 (dec degree)) :harmonic)
        fifth (scale-step scale (+ 4 (dec degree)) :harmonic)]
    {:degree degree
     :pitches [root third fifth]
     :quality (chord-quality [root third fifth])}))

(defn seventh-on-degree
  "Build the diatonic seventh chord on 1-based scale `degree`."
  [scale degree]
  (let [root (scale-step scale (dec degree) :harmonic)
        third (scale-step scale (+ 2 (dec degree)) :harmonic)
        fifth (scale-step scale (+ 4 (dec degree)) :harmonic)
        seventh (scale-step scale (+ 6 (dec degree)) :harmonic)]
    {:degree degree
     :pitches [root third fifth seventh]
     :quality (chord-quality [root third fifth seventh])}))

(defn invert-pitches
  "Raise the lowest `inversion` pitches by an octave, one at a time."
  [pitches inversion]
  (loop [pitches (vec (sort-by :midi pitches))
         remaining inversion]
    (if (pos? remaining)
      (let [lowest (first pitches)
            raised (-> lowest
                       (update :octave inc)
                       (assoc :midi (+ 12 (:midi lowest))))]
        (recur (vec (sort-by :midi (conj (subvec pitches 1) raised)))
               (dec remaining)))
      pitches)))

(defn fits-range?
  "Whether every pitch of an exercise fits inside `[low, high]`."
  [low high pitches]
  (every? (fn [{:keys [midi]}] (<= low midi high)) pitches))
