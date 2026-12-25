(ns omkamra.piano-trainer.audio
  "FluidSynth-in-WebAssembly audio engine, driven through js-synthesizer's
  AudioWorkletNodeSynthesizer.

  Channel 0 carries the exercise prompt, channel 1 the live user echo, so
  cancelling a prompt never interrupts notes the user is holding. The engine's
  lifecycle is exposed in `status`:

      :no-soundfont :loading-engine :loading-soundfont :ready :suspended :error

  The user supplies the .sf2 file; it is never bundled with the app."
  (:require [clojure.string :as str]
            ["js-synthesizer" :as jss]))

(goog-define libfluidsynth-url "/omkamra/piano-trainer/dev/assets/libfluidsynth")
(goog-define worklet-url "/omkamra/piano-trainer/dev/assets/worklet")

(def prompt-channel 0)
(def echo-channel 1)

(defonce status (atom {:state :no-soundfont :error nil :name nil}))
(defonce ^:private engine (atom nil))

(defn- error-message [error]
  (let [msg (when error (.-message error))]
    (if (and (string? msg) (not (str/blank? msg)))
      msg
      (str error))))

(defn- set-status! [state & [error]]
  (swap! status assoc :state state :error error))

(defn set-restoring!
  "Mark status as loading while a persisted SoundFont is being read from IndexedDB."
  [name]
  (swap! status assoc :state :loading-soundfont :name name :error nil))

(defn- context-state []
  (some-> (:context @engine) .-state))

(defn- refresh-status! []
  (let [{:keys [sfont-id loading?]} @engine]
    (cond
      (nil? @engine) (set-status! :no-soundfont)
      loading? (set-status! (if (= "running" (context-state))
                              :loading-soundfont
                              :suspended))
      (nil? sfont-id) (set-status! :no-soundfont)
      (= "running" (context-state)) (set-status! :ready)
      :else (set-status! :suspended))))

(defn- header-valid?
  "True for a non-empty RIFF/`sfbk` SoundFont 2 file."
  [^js buffer]
  (let [bytes (js/Uint8Array. buffer)
        n (.-byteLength bytes)]
    (and (>= n 12)
         (== 82 (aget bytes 0)) (== 73 (aget bytes 1))
         (== 70 (aget bytes 2)) (== 70 (aget bytes 3))
         (== 115 (aget bytes 8)) (== 102 (aget bytes 9))
         (== 98 (aget bytes 10)) (== 107 (aget bytes 11)))))

(defn- create-engine!
  "Create a fresh AudioContext, add both worklet modules and instantiate the
  synthesizer. Returns a Promise of the engine map."
  []
  (if-not (exists? js/AudioContext)
    (do (set-status! :error "Web Audio is unavailable") (js/Promise.resolve nil))
    (let [context (js/AudioContext.)]
      (set-status! :loading-engine)
      (-> (js/Promise.resolve)
          (.then (fn [] (-> (.-audioWorklet context)
                            (.addModule libfluidsynth-url))))
          (.then (fn [] (-> (.-audioWorklet context)
                            (.addModule worklet-url))))
          (.then (fn []
                   (let [synth (new jss/AudioWorkletNodeSynthesizer)]
                     (.init synth (.-sampleRate context))
                     (let [node (.createAudioNode synth context)]
                       (.connect node (.-destination context))
                       (reset! engine {:context context
                                       :synth synth
                                       :node node
                                       :sfont-id nil
                                       :loading? false})
                       (refresh-status!)
                       @engine))))
          (.catch (fn [error]
                    (set-status! :error (error-message error))
                    nil))))))

(defn init!
  "Initialize the audio engine once. Idempotent; returns a Promise of the
  engine map."
  []
  (if @engine
    (js/Promise.resolve @engine)
    (create-engine!)))

(defn recreate-engine!
  "Tear down a failed/aborted AudioWorkletNodeSynthesizer and create a new one."
  []
  (when-let [{:keys [node context]} @engine]
    (try (.disconnect ^js node) (catch :default _ nil))
    (try (.close ^js context) (catch :default _ nil)))
  (reset! engine nil)
  (create-engine!))

(defn- resume-context!
  "Best-effort resume; resolves once the context is (or was) running. Autoplay
  policy only allows this from a user gesture."
  []
  (let [^js context (:context @engine)]
    (if (and context (= "suspended" (.-state context)))
      (-> (.resume context) (.catch (fn [_] nil)))
      (js/Promise.resolve nil))))

(defn resume!
  "Resume a suspended AudioContext (must be called from a user gesture)."
  []
  (-> (resume-context!)
      (.then (fn [_] (refresh-status!)))))

(defn context-running?
  "Whether the AudioContext is actually running. False means no sound can be
  heard until a user gesture resumes it (browser autoplay policy)."
  []
  (= "running" (context-state)))

(defn ready-for-playback?
  "True when the engine has a SoundFont and the context is running."
  []
  (and (:sfont-id @engine) (context-running?)))

(defn- install-sfont!
  "Send a cloned copy of `buffer` to `synth` and initialize both piano channels."
  [^js synth ^js buffer name]
  (-> (.loadSFont synth (.slice buffer 0))
      (.then (fn [id]
               (.midiProgramChange synth prompt-channel 0)
               (.midiProgramChange synth echo-channel 0)
               (swap! engine assoc :sfont-id id :loading? false)
               (swap! status assoc :name name :error nil)
               (refresh-status!)
               id))))

(defn load-soundfont!
  "Load `buffer` (an ArrayBuffer of .sf2 bytes) under the display `name`.

  The buffer is cloned before transfer because js-synthesizer transfers it to
  the worklet, detaching the caller's ArrayBuffer. A previously loaded
  SoundFont is unloaded first to avoid holding two of them in WASM memory.
  If loading fails after unloading, an optional `:restore-previous` (0-arity fn
  returning a Promise of `{:name :data}` or nil) is invoked after recreating
  the engine if needed. Returns a Promise of the SoundFont id."
  ([^js buffer name] (load-soundfont! buffer name nil))
  ([^js buffer name {:keys [restore-previous]}]
   (if-not @engine
     (js/Promise.reject (js/Error. "audio engine is not initialized"))
     (if-not (header-valid? buffer)
       (do (set-status! :error "Not a valid .sf2 file (unsupported or .sf3?)")
           (js/Promise.reject (js/Error. "invalid SoundFont header")))
       (let [^js synth (:synth @engine)
             prev-id (:sfont-id @engine)
             err-msg (atom nil)]
         (swap! engine assoc :loading? true)
         ;; Loading happens in the audio worklet, which only processes messages
         ;; once the context runs, so try to resume from the file-selection
         ;; gesture before handing over the SoundFont.
         (-> (resume-context!)
             (.then (fn []
                      (if (= "running" (context-state))
                        (set-status! :loading-soundfont)
                        (set-status! :suspended))
                      nil))
             (.then (fn []
                      (when prev-id
                        (swap! engine assoc :sfont-id nil)
                        (.unloadSFontAsync synth prev-id))))
             (.then (fn [] (install-sfont! synth buffer name)))
             (.catch (fn [error]
                       (reset! err-msg (error-message error))
                       (swap! engine assoc :sfont-id nil :loading? false)
                       (if (and prev-id restore-previous)
                         (-> (restore-previous)
                             (.then (fn [prev]
                                      (if-not (and prev (.-data prev))
                                        (do (swap! status assoc :name nil)
                                            (set-status! :error @err-msg)
                                            (throw error))
                                        (-> (recreate-engine!)
                                            (.then (fn [eng]
                                                     (when eng
                                                       (swap! engine assoc :loading? true)
                                                       (install-sfont! (:synth eng)
                                                                       (.-data prev)
                                                                       (.-name prev)))))
                                            (.then (fn [_]
                                                     (swap! status assoc :error
                                                            (str "Load failed (" @err-msg "); kept " (.-name prev)))
                                                     (throw error)))
                                            (.catch (fn [restore-err]
                                                      (when (= restore-err error)
                                                        (throw error))
                                                      (swap! engine assoc :sfont-id nil :loading? false)
                                                      (swap! status assoc :name nil)
                                                      (set-status! :error @err-msg)
                                                      (throw error))))))))
                         (do (when prev-id (swap! status assoc :name nil))
                             (set-status! :error @err-msg)
                             (throw error)))))))))))

(declare all-notes-off!)

(defn clear-soundfont!
  "Unload the active SoundFont and silence both channels."
  []
  (when-let [^js synth (:synth @engine)]
    (all-notes-off! prompt-channel)
    (all-notes-off! echo-channel)
    (when-let [sfont-id (:sfont-id @engine)]
      (try (.unloadSFont synth sfont-id) (catch :default _ nil)))
    (swap! engine assoc :sfont-id nil :loading? false))
  (swap! status assoc :name nil)
  (set-status! :no-soundfont))

(defn note-on! [channel midi velocity]
  (when-let [^js synth (:synth @engine)]
    (when (:sfont-id @engine)
      (.midiNoteOn synth channel midi velocity))))

(defn note-off! [channel midi]
  (when-let [^js synth (:synth @engine)]
    (when (:sfont-id @engine)
      (.midiNoteOff synth channel midi))))

(defn all-notes-off! [channel]
  (when-let [^js synth (:synth @engine)]
    (try (.midiAllNotesOff synth channel) (catch :default _ nil))))

(defn control-change! [channel controller value]
  (when-let [^js synth (:synth @engine)]
    (when (:sfont-id @engine)
      (.midiControl synth channel controller value))))

(defn stop-prompt!
  "Deterministically silence channel 0 only."
  []
  (all-notes-off! prompt-channel)
  (control-change! prompt-channel 64 0))

(defn all-notes-off-all!
  "Send MIDI All Notes Off to FluidSynth on every channel, and clear the
  sustain pedal on both channels so nothing keeps ringing."
  []
  (when-let [^js synth (:synth @engine)]
    (try (.midiAllNotesOff synth) (catch :default _ nil))
    (try (.midiControl synth prompt-channel 64 0) (catch :default _ nil))
    (try (.midiControl synth echo-channel 64 0) (catch :default _ nil))))
