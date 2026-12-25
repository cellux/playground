(ns omkamra.piano-trainer.ui
  "Replicant views for the piano trainer control bar, status strip and the two
  grand-staff cards.

  The views are pure data. VexFlow owns the SVG inside each staff card, so the
  cards are leaf containers bridged through `:replicant/on-render` (called on
  mount and on every update). Because the bridge closure differs on every
  render, it compares the snapshot to the last one stored on the DOM node and
  skips redrawing unrelated updates."
  (:require [omkamra.piano-trainer.exercises :as exercises]
            [omkamra.piano-trainer.music :as music]
            [omkamra.piano-trainer.notation :as notation]))

(defn- option [[value label] current]
  [:option {:value value :selected (= (str value) (str current))} label])

(defn- select-field [label current options on-change]
  [:label.field
   [:span.field-label label]
   [:select {:on {:change on-change}}
    (for [entry options]
      (option entry current))]])

(defn- scale-select [current on-change]
  [:label.field
   [:span.field-label "Scale"]
   [:select {:on {:change on-change}}
    (option [music/random-scale-id "Random"] current)
    (for [[group scales] (sort-by (comp {:major 0 :natural-minor 1
                                         :harmonic-minor 2 :melodic-minor 3}
                                        :mode first)
                                  (group-by :mode music/all-scales))]
      [:optgroup {:label (case group
                           :major "Major"
                           :natural-minor "Natural Minor"
                           :harmonic-minor "Harmonic Minor"
                           :melodic-minor "Melodic Minor")}
       (for [scale scales]
         (option [(:id scale) (:label scale)] current))])]])

(defn- range-options []
  (mapv (fn [midi] [midi (music/note-name (music/midi->spell midi))])
        (range music/min-midi (inc music/max-midi))))

(defn- needs-gesture? [{:keys [name context-running?]}]
  (and name (not context-running?)))

(defn- audio-state-text [{:keys [state error] :as audio}]
  (if (needs-gesture? audio)
    "Click to enable audio"
    (case state
      :no-soundfont "No soundfont loaded — click Load soundfont…"
      :loading-engine "Starting audio engine…"
      :loading-soundfont "Loading soundfont…"
      :ready (if error (str "Audio ready — " error) "Audio ready")
      :suspended "Click to enable audio"
      :error (str "Audio error: " error)
      "Audio unavailable")))

(defn- feedback-text [{:keys [session show-target exercise]}]
  (case (:state session)
    :waiting-advance "Correct! Next exercise…"
    :waiting-retry "Try again — listen closely"
    (if show-target (:label exercise) "Listening…")))

(defn- user-notes
  "Spell the user's played pitches; notes that match a target inherit its
  spelling and clef."
  [scale step midis]
  (let [targets (into {} (map (fn [note] [(:midi note) note]) (:notes step)))]
    (mapv (fn [midi]
            (if-let [target (get targets midi)]
              target
              {:midi midi
               :spell (music/spell-for-midi scale midi)
               :clef (music/clef-for-midi midi)}))
          (sort midis))))

(defn- split-clef [notes clef]
  (filterv #(= clef (:clef %)) notes))

(defn- target-snapshot [{:keys [exercise session settings]}]
  (let [hidden? (not (:showTarget settings))]
    {:key-signature (:key-signature exercise)
     :active-idx (:step-idx session)
     :slots (mapv (fn [step]
                    (let [notes (:notes step)]
                      (if hidden?
                        {:treble [{:hidden true}]
                         :bass [{:hidden true}]
                         :color nil}
                        {:treble (split-clef notes :treble)
                         :bass (split-clef notes :bass)
                         :color nil})))
                  (:steps exercise))}))

(defn- input-snapshot [{:keys [exercise session]}]
  (let [scale (:scale exercise)
        collecting? (= :collecting-chord (:state session))
        active (:step-idx session)]
    {:key-signature (:key-signature exercise)
     :active-idx active
     :slots (mapv (fn [index step]
                    (let [result (get (:results session) index)
                          played (get (:played session) index)
                          pending (when (and collecting? (= index active))
                                    (:pending-notes session))
                          notes (cond
                                  (seq pending) (user-notes scale step pending)
                                  result (user-notes scale step (or played #{}))
                                  :else [])]
                      {:treble (split-clef notes :treble)
                       :bass (split-clef notes :bass)
                       :color (or (when (seq pending) :pending) result)}))
                  (range) (:steps exercise))}))

(defn- staff-card [label counter snapshot key-name]
  [:div.staff-card
   [:div.staff-card-header
    [:span label]
    [:span.counter counter]]
   [:div.staff-scroll
    [:div.staff-canvas
     {:replicant/key key-name
      :replicant/on-render
      (fn [hook]
        (let [^js node (:replicant/node hook)]
          (when (not= snapshot (.-pianoSnapshot node))
            (set! (.-pianoSnapshot node) snapshot)
            (try
              (notation/render-grand-staff! node snapshot)
              (catch :default error
                (js/console.error "staff render failed" error)))
            (when-let [^js scroller (.-parentElement node)]
              (let [x (js/parseFloat (or (.getAttribute node "data-active-x") "0"))
                    target (- x (/ (.-clientWidth scroller) 2))]
                (when (pos? (.-scrollWidth scroller))
                  (.scrollTo scroller #js {:left (max 0 target) :behavior "smooth"})))))))}]]])

(defn- control-bar [{:keys [settings audio midi actions]}]
  [:div.control-bar
   (select-field "Exercise"
                 (:exerciseType settings)
                 (mapv (fn [{:keys [id label]}] [(name id) label])
                       exercises/exercise-types)
                 (:exercise-type actions))
   (scale-select (:scaleId settings) (:scale actions))
   (select-field "Difficulty"
                 (:difficulty settings)
                 (mapv (fn [d] [(name d) (get-in exercises/difficulties [d :label])])
                       exercises/difficulty-order)
                 (:difficulty actions))
   (select-field "Low" (:minMidi settings) (range-options) (:low actions))
   (select-field "High" (:maxMidi settings) (range-options) (:high actions))
   [:label.field.checkbox
    [:input {:type "checkbox"
             :checked (:showTarget settings)
             :on {:change (:show-target actions)}}]
    [:span.field-label "Show target notes"]]
   [:label.field.checkbox
    [:input {:type "checkbox"
             :checked (:echoInput settings)
             :on {:change (:echo-input actions)}}]
    [:span.field-label "Play my input"]]
   [:span.field.fixed-velocity
    [:label.checkbox-line
     [:input {:type "checkbox"
              :checked (:fixedVelocity settings)
              :on {:change (:fixed-velocity actions)}}]
     [:span.field-label "Fix MIDI velocity"]]
    [:input.velocity-input
     {:type "number" :min 1 :max 127
      :value (:fixedVelocityValue settings)
      :disabled (not (:fixedVelocity settings))
      :on {:change (:fixed-velocity-value actions)}}]]
   [:label.field
    [:span.field-label "Note duration (ms)"]
    [:input.duration-input
     {:type "number" :min 100 :max 20000 :step 100
      :value (:noteDurationMs settings)
      :on {:change (:note-duration actions)}}]]
   [:label.field
    [:span.field-label "MIDI input"]
    [:select {:on {:change (:midi-input actions)}}
     (option ["all" "All MIDI inputs"] (:selected midi))
     (for [{:keys [id name]} (:inputs midi)]
       (option [id name] (:selected midi)))]]
   [:label.field.buttonish
    "Load soundfont…"
    [:input {:type "file" :accept ".sf2" :on {:change (:load-soundfont actions)}}]]
   (when (:name audio)
     [:span.badge (:name audio)])
   (when (:name audio)
     [:button {:type "button" :on {:click (:clear-soundfont actions)}} "Clear"])
   [:button {:type "button" :on {:click (:replay actions)}} "Replay"]
   [:button {:type "button" :on {:click (:next actions)}} "Next"]
   [:button {:type "button" :on {:click (:all-notes-off actions)}} "All notes off"]])

(defn- midi-effective-state [{:keys [state inputs]}]
  (if (and (= state :ready) (seq inputs)) :active state))

(defn- midi-color [state]
  (case state
    :active "#15803d"
    :ready "#d97706"
    :requesting "#d97706"
    :pending "#d97706"
    :denied "#b91c1c"
    "#94a3b8"))

(defn- midi-label [{:keys [inputs] :as midi}]
  (let [count (count inputs)]
    (case (midi-effective-state midi)
      :active (str "MIDI: " count (if (= 1 count) " device" " devices"))
      :ready "MIDI: no devices"
      :requesting "MIDI: requesting access…"
      :pending "MIDI: waiting for permission"
      :denied "MIDI: access denied"
      :unsupported "MIDI: unavailable"
      "MIDI: unknown")))

(defn- midi-indicator [midi actions]
  (let [state (midi-effective-state midi)]
    [:span.status.midi-status
     {:title (or (:error midi) "")}
     [:span.midi-dot {:style {:background (midi-color state)}}]
     [:span (midi-label midi)]
     (when (contains? #{:denied :pending} state)
       [:button.link {:type "button" :on {:click (:retry-midi actions)}} "Retry MIDI"])]))

(defn- status-strip [{:keys [audio midi keyboard-hint session show-target exercise actions]}]
  [:div.status-strip
   [:span.status.audio
    (if (or (needs-gesture? audio) (= :suspended (:state audio)))
      [:button.link {:type "button" :on {:click (:resume-audio actions)}}
       (audio-state-text audio)]
      (audio-state-text audio))]
   (midi-indicator midi actions)
   [:span.status keyboard-hint]
   [:span.status.feedback (feedback-text {:session session
                                          :show-target show-target
                                          :exercise exercise})]])

(defn view [{:keys [settings session exercise audio midi keyboard-hint actions] :as state}]
  (let [counter (str (count (remove nil? (:results session))) "/" (count (:steps exercise)))]
    [:div.piano-trainer
     (control-bar {:settings settings
                   :audio audio
                   :midi midi
                   :actions actions})
     (status-strip {:audio audio
                    :midi midi
                    :keyboard-hint keyboard-hint
                    :session session
                    :show-target (:showTarget settings)
                    :exercise exercise
                    :actions actions})
     [:div.staffs
      (staff-card "Target"
                  (if (:showTarget settings) (:label exercise) "Hidden")
                  (target-snapshot state)
                  "target-staff")
      (staff-card "Your input" counter (input-snapshot state) "input-staff")]]))
