(ns omkamra.piano-trainer.session
  "Pure session state machine for the piano trainer.

  The machine owns the current exercise, the graded results, the current step
  index and all timing decisions; it performs no I/O. Every transition returns

      {:state new-state :effects [effect ...]}

  where effects are plain data describing what the browser driver should do
  (`:play-prompt`, `:schedule-chord-window`, `:next-exercise`, ...). Timers are
  therefore testable on the JVM: a test can call `chord-window-ended` directly
  instead of waiting 180 ms.

  A monotonic `:token` guards every timer: each new exercise, Replay, Next or
  setting change bumps it, and stale callbacks are no-ops when their token (and
  for chord windows their step index) no longer matches.

  Grading is strictly pitch and octave by ordered step; rhythm, tempo, duration
  and velocity are ignored. Per the MIDI spec a Note On with velocity 0 is a
  Note Off.")

(def chord-window-ms 180)
(def advance-delay-ms 900)
(def retry-delay-ms 1000)

(defn initial-state
  "A fresh, exercise-less session."
  []
  {:token 0
   :state :idle
   :exercise nil
   :step-idx 0
   :results []
   :played []
   :pending-notes #{}})

(defn target-midis
  "The distinct MIDI pitches a step expects."
  [step]
  (set (map :midi (:notes step))))

(defn step-count
  [state]
  (count (:steps (:exercise state))))

(defn current-step
  [state]
  (get (:steps (:exercise state)) (:step-idx state)))

(defn all-green?
  [state]
  (and (seq (:results state)) (every? #(= :green %) (:results state))))

(defn- new-attempt
  "Reset the attempt fields of `state` for a (possibly new) exercise."
  [state exercise token]
  (assoc state
         :token token
         :exercise exercise
         :step-idx 0
         :results (vec (repeat (count (:steps exercise)) nil))
         :played (vec (repeat (count (:steps exercise)) nil))
         :pending-notes #{}
         :state :playing-prompt))

(defn- prompt-effects
  [exercise token]
  [{:type :play-prompt :exercise exercise :token token}
   {:type :schedule-prompt-end :token token}])

(defn start
  "Start a brand-new exercise, cancelling any in-flight timers."
  [state exercise]
  (let [token (inc (:token state))]
    {:state (new-attempt state exercise token)
     :effects (into [{:type :stop-prompt :token token}
                     {:type :clear-input}]
                    (prompt-effects exercise token))}))

(defn replay
  "Replay the current exercise: keep the target, clear the user's input."
  [state]
  (let [token (inc (:token state))
        exercise (:exercise state)]
    {:state (new-attempt state exercise token)
     :effects (into [{:type :stop-prompt :token token}
                     {:type :clear-input}]
                    (prompt-effects exercise token))}))

(defn- commit-step
  "Grade and record the user's pitches for the current step, then advance."
  [state user-midis]
  (let [index (:step-idx state)
        step (current-step state)
        result (if (= (set user-midis) (target-midis step)) :green :red)
        results (assoc (:results state) index result)
        played (assoc (:played state) index (set user-midis))
        next-index (inc index)
        total (step-count state)]
    (if (= next-index total)
      (let [finished (assoc state
                            :step-idx next-index
                            :results results
                            :played played
                            :pending-notes #{})
            advance? (every? #(= :green %) results)
            finished (assoc finished :state (if advance? :waiting-advance
                                                :waiting-retry))]
        {:state finished
         :effects [{:type (if advance? :schedule-advance :schedule-retry)
                    :token (:token state)}]})
      {:state (assoc state
                     :step-idx next-index
                     :results results
                     :played played
                     :pending-notes #{}
                     :state :awaiting-input)
       :effects [{:type :step-committed :index index :result result :midis (set user-midis)}]})))

(declare note-off)

(defn- stop-prompt-effect [was-prompt? state]
  (when was-prompt? [{:type :stop-prompt :token (:token state)}]))

(defn note-on
  "Process a Note On. Velocity 0 is a Note Off."
  [state midi velocity]
  (if (zero? velocity)
    (note-off state midi)
    (cond
      (nil? (:exercise state))
      {:state state :effects []}

      (contains? #{:waiting-advance :waiting-retry} (:state state))
      {:state state :effects []}

      :else
      (let [was-prompt? (= :playing-prompt (:state state))
            state (if was-prompt? (assoc state :state :awaiting-input) state)
            stop (stop-prompt-effect was-prompt? state)
            target-count (count (target-midis (current-step state)))]
        (cond
          (= 1 target-count)
          (let [result (commit-step state #{midi})]
            (update result :effects #(into stop %)))

          (= :collecting-chord (:state state))
          {:state (update state :pending-notes conj midi) :effects stop}

          :else
          {:state (assoc state :state :collecting-chord :pending-notes #{midi})
           :effects (into stop
                          [{:type :schedule-chord-window
                            :token (:token state)
                            :step-idx (:step-idx state)}])})))))

(defn note-off
  "Note Offs never grade, but they end a held note in the UI."
  [state midi]
  {:state state :effects [{:type :note-off :midi midi}]})

(defn prompt-ended
  "The scheduled prompt playback finished naturally."
  [state token]
  (if (and (= :playing-prompt (:state state))
           (= token (:token state)))
    {:state (assoc state :state :awaiting-input) :effects []}
    {:state state :effects []}))

(defn chord-window-ended
  "The chord-collection window elapsed; commit whatever was collected."
  [state token step-index]
  (if (and (= :collecting-chord (:state state))
           (= token (:token state))
           (= step-index (:step-idx state)))
    (commit-step state (:pending-notes state))
    {:state state :effects []}))

(defn advance-ended
  "The post-success delay elapsed."
  [state token]
  (if (and (= :waiting-advance (:state state))
           (= token (:token state)))
    {:state state :effects [{:type :next-exercise :token token}]}
    {:state state :effects []}))

(defn retry-ended
  "The post-failure delay elapsed: clear the input and replay the same exercise."
  [state token]
  (if (and (= :waiting-retry (:state state))
           (= token (:token state)))
    (let [fresh (new-attempt state (:exercise state) (inc (:token state)))]
      {:state fresh
       :effects (into [{:type :clear-input}]
                      (prompt-effects (:exercise state) (:token fresh)))})
    {:state state :effects []}))