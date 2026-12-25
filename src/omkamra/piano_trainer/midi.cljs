(ns omkamra.piano-trainer.midi
  "Web MIDI API adapter: device enumeration, hot-plug and message parsing.

  Degrades cleanly when the API is absent or access is denied: the app stays
  fully usable through the computer-keyboard fallback.")

(defonce ^:private access (atom nil))
(defonce inputs (atom []))
(defonce selected (atom "all"))
(defonce ^:private on-event-fn (atom nil))

(defn supported?
  []
  (exists? (.-requestMIDIAccess js/navigator)))

(defn parse-message
  "Parse a channel message into `{:type ...}`, or nil."
  [^js data]
  (when (>= (.-length data) 2)
    (let [status (aget data 0)
          command (bit-and status 0xF0)
          data1 (aget data 1)
          data2 (when (>= (.-length data) 3) (aget data 2))]
      (cond
        (= 0x90 command) (if (pos? (or data2 0))
                           {:type :note-on :midi data1 :velocity data2}
                           {:type :note-off :midi data1})
        (= 0x80 command) {:type :note-off :midi data1}
        (and (= 0xB0 command) (= 64 data1)) {:type :sustain :value (or data2 0)}
        :else nil))))

(defn- attach-input!
  [^js input id]
  (when-not (.-pianoTrainerAttached input)
    (set! (.-pianoTrainerAttached input) true)
    (set! (.-onmidimessage input)
          (fn [event]
            (when (or (= @selected "all") (= @selected id))
              (when-let [message (parse-message (.-data event))]
                (when-let [f @on-event-fn]
                  (f message))))))))

(defn- refresh! []
  (when-let [a @access]
    (let [entries (vec (for [input (js/Array.from (.-inputs a))]
                         {:id (.-id input)
                          :name (or (.-name input) "MIDI input")
                          :input input}))]
      (reset! inputs (mapv #(select-keys % [:id :name]) entries))
      (doseq [{:keys [input id]} entries]
        (attach-input! input id)))))

(defn set-device!
  "Route messages from `id`, or all inputs when `id` is `\"all\"`/missing."
  [id]
  (let [known? (or (= id "all")
                   (some #(= id (:id %)) @inputs))]
    (reset! selected (if known? id "all"))))

(defn init!
  "Request MIDI access. `on-inputs` is called with the device list whenever it
  changes; `on-status` with `{:supported? bool :error string}`."
  [{:keys [on-event on-inputs on-status]}]
  (reset! on-event-fn on-event)
  (if-not (supported?)
    (do
      (when on-status (on-status {:supported? false
                                  :error "Web MIDI unavailable — use computer keyboard"}))
      (js/Promise.resolve false))
    (-> (.requestMIDIAccess js/navigator #js {:sysex false})
        (.then (fn [a]
                 (reset! access a)
                 (set! (.-onstatechange a)
                       (fn [_] (refresh!) (when on-inputs (on-inputs @inputs))))
                 (refresh!)
                 (when on-inputs (on-inputs @inputs))
                 (when on-status (on-status {:supported? true}))
                 true))
        (.catch (fn [error]
                  (when on-status
                    (on-status {:supported? false
                                :error (or (.-message error)
                                           "Web MIDI permission denied")}))
                  false)))))
