(ns omkamra.piano-trainer.keyboard
  "Classic tracker computer-keyboard layout anchored at a movable base octave.

  Maps physical `event.code` values (never the printed character) so the layout
  survives keyboard-layout differences. `[` and `]` shift the base octave.
  Held notes are tracked by code so a `keyup` always releases the exact pitch
  that `keydown` triggered, even across an octave shift; all held notes are
  released on window blur."
  (:require [omkamra.piano-trainer.music :as music]))

(def tracker-keys
  {"KeyZ" 0, "KeyS" 1, "KeyX" 2, "KeyD" 3, "KeyC" 4, "KeyV" 5, "KeyG" 6,
   "KeyB" 7, "KeyH" 8, "KeyN" 9, "KeyJ" 10, "KeyM" 11,
   "Comma" 12, "KeyL" 13, "Period" 14, "Semicolon" 15, "Slash" 16,
   "KeyQ" 12, "Digit2" 13, "KeyW" 14, "Digit3" 15, "KeyE" 16, "KeyR" 17,
   "Digit5" 18, "KeyT" 19, "Digit6" 20, "KeyY" 21, "Digit7" 22, "KeyU" 23,
   "KeyI" 24, "Digit9" 25, "KeyO" 26, "Digit0" 27, "KeyP" 28})

(defonce base-octave (atom 3))
(defonce ^:private held (atom {}))

(defn midi-for-offset [octave offset]
  (+ (* 12 (inc octave)) offset))

(defn held-midis [] (vals @held))

(defn- note-name-range []
  (let [low (midi-for-offset @base-octave 0)
        high (midi-for-offset @base-octave 28)]
    (str (music/note-name (music/midi->spell low))
         "–"
         (music/note-name (music/midi->spell high)))))

(defn hint
  "Status-strip hint such as `Keys: C3–E5 ([ / ] to shift)`."
  []
  (str "Keys: " (note-name-range) " ([ / ] to shift)"))

(defn set-base-octave! [octave]
  (reset! base-octave (-> octave (max 1) (min 6))))

(defn- text-input? [^js target]
  (and target
       (let [tag (.-tagName target)]
         (or (contains? #{"SELECT" "TEXTAREA"} tag)
             (.-isContentEditable target)
             (and (= "INPUT" tag)
                  (contains? #{"text" "search" "number" "file" "email" "url"
                               "password" "tel"}
                             (some-> (.-type target) (.toLowerCase))))))))

(defn- modifier? [^js event]
  (or (.-ctrlKey event) (.-metaKey event) (.-altKey event)))

(defn attach!
  "Attach tracker listeners. `on-event` receives `{:type :note-on/:note-off
  :midi n :velocity 100}`. Optional `on-octave-change` receives the new base
  octave when `[` or `]` shifts it. Returns a cleanup function."
  [{:keys [on-event on-octave-change]}]
  (let [shift! (fn [f]
                 (let [prev @base-octave
                       next (swap! base-octave f)]
                   (when (and (not= prev next) on-octave-change)
                     (on-octave-change next))))
        keydown
        (fn [^js event]
          (when-not (or (.-repeat event) (modifier? event) (text-input? (.-target event)))
            (let [code (.-code event)]
              (cond
                (= "BracketLeft" code)
                (do (.preventDefault event) (shift! #(max 1 (dec %))))

                (= "BracketRight" code)
                (do (.preventDefault event) (shift! #(min 6 (inc %))))

                (contains? tracker-keys code)
                (when-not (contains? @held code)
                  (let [midi (midi-for-offset @base-octave (get tracker-keys code))]
                    (swap! held assoc code midi)
                    (on-event {:type :note-on :midi midi :velocity 100 :source :keyboard})))

                :else nil))))
        keyup
        (fn [^js event]
          (let [code (.-code event)]
            (when-let [midi (get @held code)]
              (swap! held dissoc code)
              (on-event {:type :note-off :midi midi}))))
        blur
        (fn [_event]
          (doseq [midi (held-midis)]
            (on-event {:type :note-off :midi midi}))
          (reset! held {}))]
    (.addEventListener js/window "keydown" keydown)
    (.addEventListener js/window "keyup" keyup)
    (.addEventListener js/window "blur" blur)
    (fn []
      (.removeEventListener js/window "keydown" keydown)
      (.removeEventListener js/window "keyup" keyup)
      (.removeEventListener js/window "blur" blur)
      (reset! held {}))))
