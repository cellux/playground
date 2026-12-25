(ns omkamra.piano-trainer.persistence
  "Settings schema, defaults and normalization for the piano trainer.

  Settings use the same camelCase names as the persisted JSON, as keyword
  keys. `normalize` accepts a decoded map whose keys are either strings or
  keywords (so it works both for `js/JSON.parse` output and for internal
  maps), validates every field, and falls back to a default for missing,
  wrongly typed, unknown or out-of-range values. `encode` returns the JSON-ready
  shape with string keys."
  (:require [omkamra.piano-trainer.exercises :as exercises]
            [omkamra.piano-trainer.music :as music]))

(def storage-key "omkamra.piano-trainer.settings.v1")
(def indexeddb-name "omkamra-piano-trainer")
(def indexeddb-version 1)
(def soundfont-store "soundfonts")
(def active-soundfont-key "active-soundfont")

(def default-settings
  {:version 1
   :exerciseType "single-notes"
   :scaleId "C-major"
   :difficulty "beginner"
   :minMidi 48
   :maxMidi 72
   :showTarget true
   :echoInput true
   :fixedVelocity false
   :fixedVelocityValue 100
   :noteDurationMs 5000
   :midiInputId "all"
   :keyboardBaseOctave 3
   :soundfontMeta nil})

(def ^:private valid-exercise-types
  (set (map name exercises/exercise-type-ids)))

(def ^:private valid-difficulties
  (set (map name exercises/difficulty-order)))

(def ^:private valid-scale-ids
  (conj (set music/scale-ids) music/random-scale-id))

(defn- setting
  "Read `k` (a keyword) from a map whose keys may be keywords or strings."
  [m k]
  (cond
    (contains? m k) (get m k)
    (contains? m (name k)) (get m (name k))
    :else nil))

(defn- valid-midi? [value]
  (and (number? value) (integer? value) (<= music/min-midi value music/max-midi)))

(defn- normalize-soundfont-meta [value]
  (when (map? value)
    (let [name (setting value :name)
          size (setting value :size)
          last-modified (setting value :lastModified)]
      (when (and (string? name)
                 (number? size)
                 (number? last-modified))
        {:name name :size size :lastModified last-modified}))))

(defn normalize
  "Validate a decoded settings map, returning a canonical settings map."
  [raw]
  (let [raw (if (map? raw) raw {})
        exercise-type (let [value (setting raw :exerciseType)]
                        (if (contains? valid-exercise-types value)
                          value
                          (:exerciseType default-settings)))
        scale-id (let [value (setting raw :scaleId)]
                   (if (contains? valid-scale-ids value)
                     value
                     (:scaleId default-settings)))
        difficulty (let [value (setting raw :difficulty)]
                     (if (contains? valid-difficulties value)
                       value
                       (:difficulty default-settings)))
        min-midi (let [value (setting raw :minMidi)]
                   (if (valid-midi? value) value (:minMidi default-settings)))
        max-midi (let [value (setting raw :maxMidi)]
                   (if (valid-midi? value) value (:maxMidi default-settings)))
        [min-midi max-midi] (music/normalize-range min-midi max-midi)
        show-target (let [value (setting raw :showTarget)]
                      (if (boolean? value) value (:showTarget default-settings)))
        echo-input (let [value (setting raw :echoInput)]
                     (if (boolean? value) value (:echoInput default-settings)))
        fixed-velocity (let [value (setting raw :fixedVelocity)]
                         (if (boolean? value) value (:fixedVelocity default-settings)))
        fixed-velocity-value (let [value (setting raw :fixedVelocityValue)]
                               (if (and (number? value)
                                        (integer? value)
                                        (<= 1 value 127))
                                 value
                                 (:fixedVelocityValue default-settings)))
        note-duration-ms (let [value (setting raw :noteDurationMs)]
                           (if (and (number? value)
                                    (integer? value)
                                    (<= 100 value 20000))
                             value
                             (:noteDurationMs default-settings)))
        midi-input-id (let [value (setting raw :midiInputId)]
                        (if (and (string? value) (not (empty? value)))
                          value
                          (:midiInputId default-settings)))
        base-octave (let [value (setting raw :keyboardBaseOctave)]
                      (if (and (number? value)
                               (integer? value)
                               (<= 1 value 6))
                        value
                        (:keyboardBaseOctave default-settings)))]
    {:version 1
     :exerciseType exercise-type
     :scaleId scale-id
     :difficulty difficulty
     :minMidi min-midi
     :maxMidi max-midi
     :showTarget show-target
     :echoInput echo-input
     :fixedVelocity fixed-velocity
     :fixedVelocityValue fixed-velocity-value
     :noteDurationMs note-duration-ms
     :midiInputId midi-input-id
     :keyboardBaseOctave base-octave
     :soundfontMeta (normalize-soundfont-meta (setting raw :soundfontMeta))}))

(defn encode
  "Return the JSON-ready string-keyed representation of `settings`."
  [settings]
  (let [settings (normalize settings)
        meta (:soundfontMeta settings)]
    {"version" (:version settings)
     "exerciseType" (:exerciseType settings)
     "scaleId" (:scaleId settings)
     "difficulty" (:difficulty settings)
     "minMidi" (:minMidi settings)
     "maxMidi" (:maxMidi settings)
     "showTarget" (:showTarget settings)
     "echoInput" (:echoInput settings)
     "fixedVelocity" (:fixedVelocity settings)
     "fixedVelocityValue" (:fixedVelocityValue settings)
     "noteDurationMs" (:noteDurationMs settings)
     "midiInputId" (:midiInputId settings)
     "keyboardBaseOctave" (:keyboardBaseOctave settings)
     "soundfontMeta" (when meta
                       {"name" (:name meta)
                        "size" (:size meta)
                        "lastModified" (:lastModified meta)})}))

(defn set-difficulty
  "Select a difficulty tier, resetting the range to that tier's preset."
  [settings difficulty]
  (let [difficulty (if (contains? valid-difficulties difficulty)
                     difficulty
                     (:difficulty default-settings))
        [low high] (exercises/difficulty-default-range (keyword difficulty))]
    (-> settings
        (assoc :difficulty difficulty :minMidi low :maxMidi high)
        normalize)))

(defn set-range
  "Set the low/high bounds independently of the difficulty tier."
  [settings low high]
  (let [[low high] (music/normalize-range low high)]
    (-> settings
        (assoc :minMidi low :maxMidi high)
        normalize)))

(defn set-low
  "Move the low bound, clamping the pair to a valid range."
  [settings low]
  (set-range settings (music/clamp-low low (:maxMidi settings)) (:maxMidi settings)))

(defn set-high
  "Move the high bound, clamping the pair to a valid range."
  [settings high]
  (set-range settings (:minMidi settings) (music/clamp-high (:minMidi settings) high)))
