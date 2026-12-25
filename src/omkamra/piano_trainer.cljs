(ns omkamra.piano-trainer
  "Browser entrypoint and driver for the piano trainer.

  The pure session machine (`session`) returns effect data; this namespace is
  the only place that performs I/O: it schedules the timers, plays prompt audio,
  echoes user input, persists settings and renders with Replicant.

  Global state lives in `defonce` atoms and every listener has a cleanup
  function, so a Shadow hot reload tears the old listeners down before wiring
  the new ones."
  (:require [omkamra.piano-trainer.audio :as audio]
            [omkamra.piano-trainer.exercises :as exercises]
            [omkamra.piano-trainer.keyboard :as keyboard]
            [omkamra.piano-trainer.midi :as midi]
            [omkamra.piano-trainer.music :as music]
            [omkamra.piano-trainer.persistence :as persistence]
            [omkamra.piano-trainer.session :as session]
            [omkamra.piano-trainer.storage :as storage]
            [omkamra.piano-trainer.ui :as ui]
            [replicant.dom :as rdom]))

(defonce app
  (atom {:settings persistence/default-settings
         :session (session/initial-state)
         :exercise nil
         :audio @audio/status
         :midi {:state :unknown :error nil :inputs [] :selected "all"}
         :keyboard-hint ""}))

(defonce runtime
  (atom {:timers []
         :prompt-timers []
         :echo-timers {}
         :pending-prompt nil
         :cleanups []
         :exercise-counter 0}))

;;; ---------------------------------------------------------------------------
;;; Timers
;;; ---------------------------------------------------------------------------

(defn- track! [key id]
  (swap! runtime update key conj id))

(defn- clear-timers! [key]
  (doseq [id (get @runtime key)]
    (js/clearTimeout id))
  (swap! runtime assoc key []))

(defn- timeout! [key ms f]
  (track! key (js/setTimeout f ms)))

;;; ---------------------------------------------------------------------------
;;; Rendering
;;; ---------------------------------------------------------------------------

(declare commit-settings! start-new-exercise! replay! next-exercise!
         load-soundfont-file! clear-soundfont! blur! dispatch-session!
         release-all-echo! silence-all!)

(defn- actions []
  (let [s (:settings @app)]
    {:exercise-type (fn [event]
                      (commit-settings! (assoc s :exerciseType (.-value (.-target event))) true))
     :scale (fn [event]
              (commit-settings! (assoc s :scaleId (.-value (.-target event))) true))
     :difficulty (fn [event]
                   (commit-settings! (persistence/set-difficulty
                                      s (.-value (.-target event))) true))
     :low (fn [event]
            (commit-settings! (persistence/set-low
                               s (js/parseInt (.-value (.-target event)) 10)) true))
     :high (fn [event]
             (commit-settings! (persistence/set-high
                                s (js/parseInt (.-value (.-target event)) 10)) true))
     :show-target (fn [event]
                    (commit-settings! (assoc s :showTarget (.-checked (.-target event))) false))
     :echo-input (fn [event]
                   (let [enabled? (.-checked (.-target event))]
                     (when-not enabled? (release-all-echo!))
                     (commit-settings! (assoc s :echoInput enabled?) false)))
     :fixed-velocity (fn [event]
                       (commit-settings! (assoc s :fixedVelocity
                                                (.-checked (.-target event)))
                                         false))
     :fixed-velocity-value (fn [event]
                             (let [value (js/parseInt (.-value (.-target event)) 10)]
                               (when-not (js/isNaN value)
                                 (commit-settings! (assoc s :fixedVelocityValue
                                                          (-> value (max 1) (min 127)))
                                                   false))))
     :note-duration (fn [event]
                      (let [value (js/parseInt (.-value (.-target event)) 10)]
                        (when-not (js/isNaN value)
                          (commit-settings! (assoc s :noteDurationMs
                                                   (-> value (max 100) (min 20000)))
                                            false))))
     :all-notes-off (fn [event] (blur! event) (silence-all!))
     :midi-input (fn [event]
                   (let [id (.-value (.-target event))]
                     (midi/set-device! id)
                     (swap! app assoc-in [:midi :selected] id)
                     (commit-settings! (assoc s :midiInputId id) false)))
     :retry-midi (fn [event] (blur! event) (midi/retry!))
     :load-soundfont (fn [event]
                       (let [^js input (.-target event)
                             files (.-files input)]
                         (load-soundfont-file! files)
                         (set! (.-value input) "")))
     :clear-soundfont (fn [event] (blur! event) (clear-soundfont!))
     :replay (fn [event] (blur! event) (replay!))
     :next (fn [event] (blur! event) (next-exercise!))
     :resume-audio (fn [_event] (audio/resume!))}))

(defn- view-map []
  {:settings (:settings @app)
   :session (:session @app)
   :exercise (:exercise @app)
   :audio (assoc (:audio @app) :context-running? (audio/context-running?))
   :midi (:midi @app)
   :keyboard-hint (or (:keyboard-hint @app) (keyboard/hint))
   :actions (actions)})

(defn- render! []
  (when-let [root (.getElementById js/document "app")]
    (rdom/render root (ui/view (view-map)))))

;;; ---------------------------------------------------------------------------
;;; Prompt playback
;;; ---------------------------------------------------------------------------

(defn- note-duration-ms
  "The configured ring time shared by echoed and prompt notes."
  []
  (:noteDurationMs (:settings @app)))

(defn- play-prompt! [exercise token]
  (let [playback (:playback exercise)
        duration (note-duration-ms)
        ;; The prompt busies the session until its last note is released, which
        ;; now follows the configured duration rather than the exercise's own
        ;; `:duration-ms`.
        total (reduce max 0 (map #(+ (:start-ms %) duration) playback))]
    (doseq [{:keys [midi start-ms velocity]} playback]
      (timeout! :prompt-timers start-ms #(audio/note-on! audio/prompt-channel midi velocity))
      (timeout! :prompt-timers (+ start-ms duration)
                #(audio/note-off! audio/prompt-channel midi)))
    (timeout! :prompt-timers (+ total 40)
              #(dispatch-session! (session/prompt-ended (:session @app) token)))))

(defn- play-prompt-or-defer! [{:keys [exercise token]}]
  (if (audio/ready-for-playback?)
    (play-prompt! exercise token)
    (swap! runtime assoc :pending-prompt {:exercise exercise :token token})))

(defn- flush-pending-prompt! []
  (when (audio/ready-for-playback?)
    (when-let [{:keys [exercise token]} (:pending-prompt @runtime)]
      (let [{:keys [state] :as current} (:session @app)]
        (when (and (= token (:token current)) (= :playing-prompt state))
          (swap! runtime assoc :pending-prompt nil)
          (play-prompt! exercise token))))))

;;; ---------------------------------------------------------------------------
;;; Session effects
;;; ---------------------------------------------------------------------------

(defn- handle-effect! [effect]
  (case (:type effect)
    :play-prompt (play-prompt-or-defer! effect)

    :stop-prompt (do
                   (clear-timers! :prompt-timers)
                   (clear-timers! :timers)
                   (audio/stop-prompt!)
                   (swap! runtime assoc :pending-prompt nil))

    :schedule-prompt-end nil

    :schedule-chord-window
    (timeout! :timers session/chord-window-ms
              #(dispatch-session! (session/chord-window-ended (:session @app)
                                                              (:token effect)
                                                              (:step-idx effect))))

    :schedule-advance
    (timeout! :timers session/advance-delay-ms
              #(dispatch-session! (session/advance-ended (:session @app) (:token effect))))

    :schedule-retry
    (timeout! :timers session/retry-delay-ms
              #(dispatch-session! (session/retry-ended (:session @app) (:token effect))))

    :next-exercise (next-exercise!)

    nil))

(defn- dispatch-session! [{:keys [state effects]}]
  (swap! app assoc :session state)
  (doseq [effect effects]
    (handle-effect! effect))
  (render!))

;;; ---------------------------------------------------------------------------
;;; Exercise lifecycle
;;; ---------------------------------------------------------------------------

(defn- generate-exercise []
  (let [settings (:settings @app)
        id (inc (:exercise-counter @runtime))
        exercise (exercises/generate
                  {:type (keyword (:exerciseType settings))
                   :scale (music/resolve-scale (:scaleId settings))
                   :difficulty (keyword (:difficulty settings))
                   :min-midi (:minMidi settings)
                   :max-midi (:maxMidi settings)
                   :id id})]
    (swap! runtime assoc :exercise-counter id)
    exercise))

(defn- start-new-exercise! []
  (let [exercise (generate-exercise)]
    (swap! app assoc :exercise exercise)
    (dispatch-session! (session/start (:session @app) exercise))))

(defn- replay! []
  (dispatch-session! (session/replay (:session @app))))

(defn- next-exercise! []
  (start-new-exercise!))

(defn- commit-settings! [settings reset?]
  (swap! app assoc :settings settings)
  (storage/save-settings! settings)
  (keyboard/set-base-octave! (:keyboardBaseOctave settings))
  (swap! app assoc :keyboard-hint (keyboard/hint))
  (if reset?
    (start-new-exercise!)
    (render!)))

(defn- blur! [event]
  (when-let [target (.-target event)]
    (when (= "BUTTON" (.-tagName target))
      (.blur target))))

;;; ---------------------------------------------------------------------------
;;; Note input
;;; ---------------------------------------------------------------------------

(defn- cancel-echo-timer!
  [midi]
  (when-let [timer (get (:echo-timers @runtime) midi)]
    (js/clearTimeout timer)
    (swap! runtime update :echo-timers dissoc midi)))

(defn- schedule-echo-off!
  "Release an echoed note after the configured note duration. The device's own
  Note Off only affects grading, so a note rings for the full duration."
  [midi]
  (cancel-echo-timer! midi)
  (let [timer (js/setTimeout (fn []
                               (swap! runtime update :echo-timers dissoc midi)
                               (audio/note-off! audio/echo-channel midi))
                             (note-duration-ms))]
    (swap! runtime update :echo-timers assoc midi timer)))

(defn- release-all-echo!
  "Immediately release every echoed note and cancel its duration timer."
  []
  (doseq [[midi timer] (:echo-timers @runtime)]
    (js/clearTimeout timer)
    (audio/note-off! audio/echo-channel midi))
  (swap! runtime assoc :echo-timers {}))

(defn- silence-all!
  "Panic: release every echoed note and send All Notes Off on all channels."
  []
  (release-all-echo!)
  (audio/all-notes-off-all!))

(defn- note-velocity
  "Velocity to use for a Note On. When `Fix MIDI velocity` is enabled, MIDI
  input is overridden with the configured value; everything else keeps its own
  velocity (the computer keyboard sends 100)."
  [{:keys [velocity source]}]
  (let [settings (:settings @app)]
    (if (and (:fixedVelocity settings) (= :midi source))
      (:fixedVelocityValue settings)
      (or velocity 100))))

(defn- handle-note-event! [{:keys [type midi value] :as event}]
  (let [settings (:settings @app)
        echo? (:echoInput settings)
        note-midi midi]
    (case type
      :note-on (do
                 ;; A MIDI message is not user activation for autoplay policy, but
                 ;; resuming here matches the plan's intent and is harmless.
                 (audio/resume!)
                 (when echo?
                   (audio/note-on! audio/echo-channel note-midi (note-velocity event))
                   (schedule-echo-off! note-midi))
                 (dispatch-session! (session/note-on (:session @app)
                                                     note-midi
                                                     (note-velocity event))))
      :note-off
      ;; The note-duration timer owns the audio release, so a device Note Off
      ;; only updates grading (and the on-screen input).
      (dispatch-session! (session/note-off (:session @app) note-midi))
      :sustain (when echo?
                 (audio/control-change! audio/echo-channel 64 (or value 0)))
      nil)))

;;; ---------------------------------------------------------------------------
;;; SoundFont files
;;; ---------------------------------------------------------------------------

(defn- persist-soundfont! [file buffer]
  (-> (storage/save-soundfont! {:name (.-name file)
                                :size (.-size file)
                                :lastModified (.-lastModified file)
                                :data buffer})
      (.then (fn [saved?]
               (when-not saved?
                 (js/console.warn "SoundFont loaded but could not be persisted (quota?)"))
               (when saved?
                 (commit-settings! (assoc (:settings @app)
                                          :soundfontMeta {:name (.-name file)
                                                          :size (.-size file)
                                                          :lastModified (.-lastModified file)})
                                   false))))))

(defn- load-soundfont-file! [files]
  (when-let [file (first (array-seq files))]
    (let [reader (js/FileReader.)]
      (set! (.-onload reader)
            (fn [_]
              (let [buffer (.-result reader)]
                (-> (audio/load-soundfont! buffer (.-name file)
                                           {:restore-previous #(storage/load-soundfont)})
                    (.then (fn [_] (persist-soundfont! file buffer)))
                    (.catch (fn [error]
                              (js/console.error "SoundFont load failed" error)))))))
      (.readAsArrayBuffer reader file))))

(defn- clear-soundfont! []
  (release-all-echo!)
  (audio/clear-soundfont!)
  (storage/clear-soundfont!)
  (commit-settings! (assoc (:settings @app) :soundfontMeta nil) false))

(defn- restore-soundfont! []
  (let [meta (:soundfontMeta (:settings @app))]
    (when meta
      (audio/set-restoring! (:name meta)))
    (-> (storage/load-soundfont)
        (.then (fn [record]
                 (if (and record (.-data record))
                   (-> (audio/load-soundfont! (.-data record) (.-name record))
                       (.catch (fn [error]
                                 (js/console.error "Could not restore SoundFont" error))))
                   (when meta
                     (audio/clear-soundfont!)
                     (commit-settings! (assoc (:settings @app) :soundfontMeta nil) false))))))))

;;; ---------------------------------------------------------------------------
;;; Page shell, styles and wiring
;;; ---------------------------------------------------------------------------

(def styles
  "body { margin: 0; font: 14px/1.4 system-ui, sans-serif; background: #f8fafc; color: #0f172a; }
   #app { padding: 12px 16px 32px; }
   .control-bar { display: flex; flex-wrap: wrap; gap: 10px 14px; align-items: flex-end; padding: 10px 0; border-bottom: 1px solid #e2e8f0; }
   .field { display: flex; flex-direction: column; gap: 2px; }
   .field-label { font-size: 11px; text-transform: uppercase; letter-spacing: .04em; color: #64748b; }
   .field.checkbox { flex-direction: row; align-items: center; gap: 6px; }
   .field select, .field input { font: inherit; }
   button { font: inherit; padding: 4px 10px; border: 1px solid #cbd5e1; background: #fff; border-radius: 4px; cursor: pointer; }
   button:hover { background: #f1f5f9; }
   button.link { border: 0; background: transparent; color: #1d4ed8; text-decoration: underline; padding: 0; }
   .buttonish { position: relative; overflow: hidden; border: 1px solid #cbd5e1; background: #fff; border-radius: 4px; padding: 4px 10px; cursor: pointer; }
   .buttonish input[type=file] { position: absolute; inset: 0; opacity: 0; cursor: pointer; }
   .badge { background: #e2e8f0; border-radius: 999px; padding: 2px 10px; font-size: 12px; }
   .status-strip { display: flex; flex-wrap: wrap; gap: 16px; padding: 8px 0; color: #475569; font-size: 13px; }
   .status.feedback { font-weight: 600; color: #0f172a; }
   .midi-status { display: inline-flex; align-items: center; gap: 6px; }
   .midi-dot { width: 9px; height: 9px; border-radius: 50%; display: inline-block; }
   .checkbox-line { display: flex; align-items: center; gap: 6px; }
   .velocity-input { width: 4.5em; }
   .duration-input { width: 6em; }
   .staffs { display: flex; gap: 16px; align-items: flex-start; margin-top: 8px; }
   .staff-card { flex: 1 1 0; min-width: 0; background: #fff; border: 1px solid #e2e8f0; border-radius: 8px; box-shadow: 0 1px 2px rgba(15,23,42,.06); }
   .staff-card-header { display: flex; justify-content: space-between; padding: 6px 12px; border-bottom: 1px solid #f1f5f9; font-weight: 600; }
   .counter { color: #64748b; font-weight: 400; }
   .staff-scroll { overflow-x: auto; }
   .staff-canvas { min-width: 100%; }
   .staff-canvas svg { display: block; }")

(defn- ensure-styles! []
  (when-not (.getElementById js/document "piano-trainer-styles")
    (let [style (.createElement js/document "style")]
      (set! (.-id style) "piano-trainer-styles")
      (set! (.-textContent style) styles)
      (.appendChild (.-head js/document) style))))

(defn- ensure-root! []
  (when-not (.getElementById js/document "app")
    (let [root (.createElement js/document "div")]
      (set! (.-id root) "app")
      (.appendChild (.-body js/document) root))))

(defn- add-gesture-listener! []
  (let [resume (fn [_event] (audio/resume!))]
    (.addEventListener js/window "pointerdown" resume #js {:once false})
    (.addEventListener js/window "keydown" resume #js {:once false})
    (fn []
      (.removeEventListener js/window "pointerdown" resume)
      (.removeEventListener js/window "keydown" resume))))

(defn- add-blur-listener! []
  (let [release (fn [_event] (release-all-echo!))]
    (.addEventListener js/window "blur" release)
    (fn []
      (.removeEventListener js/window "blur" release))))

(defn- reset-staff-snapshots! []
  (doseq [^js element (js/Array.from (.querySelectorAll js/document ".staff-canvas"))]
    (set! (.-pianoSnapshot element) nil)))

(defn- cleanup! []
  (clear-timers! :prompt-timers)
  (clear-timers! :timers)
  (doseq [timer (vals (:echo-timers @runtime))]
    (js/clearTimeout timer))
  (swap! runtime assoc :echo-timers {})
  (swap! runtime assoc :pending-prompt nil)
  (audio/stop-prompt!)
  (doseq [cleanup (:cleanups @runtime)]
    (try (cleanup) (catch :default _error nil)))
  (swap! runtime assoc :cleanups []))

(defn init
  "Mount the app. Safe to call again on a Shadow hot reload."
  []
  (set! (.-title js/document) "Piano Trainer")
  (ensure-styles!)
  (ensure-root!)
  (cleanup!)
  (let [settings (storage/load-settings)]
    (swap! app assoc :settings settings)
    (keyboard/set-base-octave! (:keyboardBaseOctave settings))
    (swap! app assoc :keyboard-hint (keyboard/hint)))
  (add-watch audio/status ::audio
             (fn [_key _ref _old new]
               (swap! app assoc :audio new)
               (flush-pending-prompt!)
               (render!)))
  (swap! runtime assoc :cleanups
         [(keyboard/attach! {:on-event handle-note-event!
                             :on-octave-change (fn [octave]
                                                 (commit-settings!
                                                  (assoc (:settings @app)
                                                         :keyboardBaseOctave octave)
                                                  false))})
          (add-gesture-listener!)
          (add-blur-listener!)])
  (midi/set-device! (:midiInputId (:settings @app)))
  (midi/init! {:on-event handle-note-event!
               :on-inputs (fn [inputs]
                            (when (> (count (:inputs (:midi @app))) (count inputs))
                              (release-all-echo!))
                            (swap! app assoc-in [:midi :inputs] inputs)
                            (midi/set-device! (:midiInputId (:settings @app)))
                            (swap! app assoc-in [:midi :selected] @midi/selected)
                            (render!))
               :on-status (fn [{:keys [state error]}]
                            (swap! app assoc-in [:midi :state] (or state :unknown))
                            (swap! app assoc-in [:midi :error] error)
                            (render!))})
  (start-new-exercise!)
  (-> (audio/init!)
      (.then (fn [_] (restore-soundfont!))))
  (-> (.-fonts js/document)
      .-ready
      (.then (fn [_] (reset-staff-snapshots!) (render!))))
  (render!))
