(ns omkamra.piano-trainer.midi
  "Web MIDI API adapter: device enumeration, hot-plug and message parsing.

  Degrades cleanly when the API is absent or access is denied: the app stays
  fully usable through the computer-keyboard fallback.

  Firefox is a special case: since 108 it exposes `requestMIDIAccess`, but a
  per-origin *site permission add-on* is required and the request is silently
  denied when no device is connected. `request!` therefore reports a pending
  state after a timeout and can be retried from a user gesture (`retry!`).")

(defonce ^:private access (atom nil))
(defonce inputs (atom []))
(defonce selected (atom "all"))
(defonce ^:private on-event-fn (atom nil))
(defonce ^:private callbacks (atom nil))
(defonce ^:private request-id (atom 0))
(defonce ^:private pending-timer (atom nil))

(def request-timeout-ms 5000)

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
                  (f (assoc message :source :midi)))))))))

(defn- input-entries
  "The `MIDIAccess.inputs` collection is a WebIDL maplike, so its iterator
  yields `[id port]` pairs. Use `forEach`, whose callback receives the port
  first, to get the ports themselves."
  [^js a]
  (let [entries (atom [])]
    (.forEach (.-inputs a)
              (fn [input id]
                (swap! entries conj {:id id
                                     :name (or (.-name input) "MIDI input")
                                     :input input})))
    @entries))

(defn- refresh! []
  (when-let [a @access]
    (let [entries (input-entries a)]
      (reset! inputs (mapv #(select-keys % [:id :name]) entries))
      (doseq [{:keys [input id]} entries]
        (attach-input! input id)))))

(defn set-device!
  "Route messages from `id`, or all inputs when `id` is `\"all\"`/missing."
  [id]
  (let [known? (or (= id "all")
                   (some #(= id (:id %)) @inputs))]
    (reset! selected (if known? id "all"))))

(defn- notify-status! [status]
  (when-let [f (:on-status @callbacks)]
    (f status)))

(defn- notify-inputs! []
  (when-let [f (:on-inputs @callbacks)]
    (f @inputs))
  (notify-status! {:state :ready}))

(defn- clear-pending-timer! []
  (when-let [timer @pending-timer]
    (js/clearTimeout timer)
    (reset! pending-timer nil)))

(defn- on-access! [^js a request]
  (clear-pending-timer!)
  (when (= request @request-id)
    (reset! access a)
    (set! (.-onstatechange a)
          (fn [_] (refresh!) (notify-inputs!)))
    (refresh!)
    (notify-inputs!)))

(defn request!
  "Ask for MIDI access. Safe to call again (e.g. from a Retry button); an
  earlier request that never settles is superseded."
  []
  (let [request (swap! request-id inc)]
    (if-not (supported?)
      (notify-status! {:state :unsupported
                       :error "Web MIDI unavailable — use the computer keyboard"})
      (do
        (clear-pending-timer!)
        (notify-status! {:state :requesting})
        (reset! pending-timer
                (js/setTimeout
                 (fn []
                   (when (= request @request-id)
                     (notify-status! {:state :pending
                                      :error (str "MIDI request is pending — in Firefox, "
                                                  "connect the keyboard first, accept the site "
                                                  "permission add-on, then Retry MIDI.")})))
                 request-timeout-ms))
        (-> (.requestMIDIAccess js/navigator #js {:sysex false})
            (.then (fn [a] (on-access! a request) true))
            (.catch (fn [error]
                      (clear-pending-timer!)
                      (when (= request @request-id)
                        (notify-status! {:state :denied
                                         :error (or (.-message error)
                                                    "Web MIDI permission denied")}))
                      false)))))))

(defn init!
  "Store the callbacks and request MIDI access. `on-inputs` is called with the
  device list whenever it changes; `on-status` with `{:state kw :error string}`
  where `:state` is one of `:unsupported`, `:requesting`, `:pending`,
  `:denied` or `:ready` (the UI derives `:active` from a non-empty device
  list)."
  [{:keys [on-event on-inputs on-status]}]
  (reset! on-event-fn on-event)
  (reset! callbacks {:on-inputs on-inputs :on-status on-status})
  (request!))

(defn retry!
  "Re-request MIDI access; intended to run from a user gesture."
  []
  (request!))
