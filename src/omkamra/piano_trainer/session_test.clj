(ns omkamra.piano-trainer.session-test
  "JVM unit tests for the session state machine, chord window and cancellation."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.piano-trainer.music :as music]
            [omkamra.piano-trainer.session :as session]))

(defn- note [midi]
  {:midi midi :spell (music/midi->spell midi) :clef (music/clef-for-midi midi)})

(defn- make-exercise [step-midis]
  {:id 1
   :type :single-notes
   :scale (music/scale-by-id "C-major")
   :key-signature "C"
   :label "test"
   :steps (mapv (fn [midis] {:notes (mapv note midis)}) step-midis)
   :playback []})

(defn- started-prompt [step-midis]
  (let [exercise (make-exercise step-midis)]
    (:state (session/start (session/initial-state) exercise))))

(defn- started [step-midis]
  (:state (session/prompt-ended (started-prompt step-midis) 1)))

(defn- press [state midi]
  (:state (session/note-on state midi 100)))

(defn- effect-types [result]
  (map :type (:effects result)))

(deftest start-initializes-a-prompt
  (let [exercise (make-exercise [[60] [62]])
        result (session/start (session/initial-state) exercise)]
    (is (= :playing-prompt (get-in result [:state :state])))
    (is (= 1 (get-in result [:state :token])))
    (is (= [nil nil] (get-in result [:state :results])))
    (is (= [:stop-prompt :clear-input :play-prompt :schedule-prompt-end]
           (effect-types result)))))

(deftest single-note-grading
  (testing "a correct single note is green and advances the step"
    (let [state (started [[60] [62]])
          {:keys [state]} (session/note-on state 60 100)]
      (is (= :awaiting-input (:state state)))
      (is (= [:green nil] (:results state)))
      (is (= 1 (:step-idx state)))))
  (testing "a wrong single note is red"
    (let [state (started [[60] [62]])
          {:keys [state]} (session/note-on state 61 100)]
      (is (= :awaiting-input (:state state)))
      (is (= [:red nil] (:results state)))))
  (testing "all green ends in :waiting-advance, any red in :waiting-retry"
    (let [state (started [[60] [62]])
          state (:state (session/note-on state 60 100))
          {:keys [state effects]} (session/note-on state 62 100)]
      (is (= :waiting-advance (:state state)))
      (is (= [:green :green] (:results state)))
      (is (= [:schedule-advance] (map :type effects))))
    (let [state (started [[60] [62]])
          state (:state (session/note-on state 60 100))
          {:keys [state effects]} (session/note-on state 63 100)]
      (is (= :waiting-retry (:state state)))
      (is (= [:green :red] (:results state)))
      (is (= [:schedule-retry] (map :type effects))))))

(deftest velocity-zero-is-note-off
  (let [state (started [[60] [62]])
        {:keys [state effects]} (session/note-on state 60 0)]
    (is (= :awaiting-input (:state state)))
    (is (= [:note-off] (map :type effects)))
    (is (= [nil nil] (:results state)))))

(deftest unison-step-completes-on-one-press
  (testing "a step whose two notation entries share one MIDI number is single-pitch"
    (let [state (started [[60 60]])
          {:keys [state]} (session/note-on state 60 100)]
      (is (= :waiting-advance (:state state)))
      (is (= [:green] (:results state))))))

(deftest chord-window-collection
  (testing "first note starts collecting and schedules a window"
    (let [state (started [[60 64 67]])
          {:keys [state effects]} (session/note-on state 60 100)]
      (is (= :collecting-chord (:state state)))
      (is (= #{60} (:pending-notes state)))
      (is (= [:schedule-chord-window] (map :type effects)))
      (is (= 0 (:step-idx (first effects))))))
  (testing "all three notes in the window is green"
    (let [state (started [[60 64 67]])
          state (:state (session/note-on state 60 100))
          state (:state (session/note-on state 64 100))
          state (:state (session/note-on state 67 100))
          {:keys [state]} (session/chord-window-ended state 1 0)]
      (is (= :waiting-advance (:state state)))
      (is (= [:green] (:results state)))))
  (testing "a missing note is red"
    (let [state (started [[60 64 67]])
          state (:state (session/note-on state 60 100))
          state (:state (session/note-on state 64 100))
          {:keys [state]} (session/chord-window-ended state 1 0)]
      (is (= :waiting-retry (:state state)))
      (is (= [:red] (:results state)))))
  (testing "an extra note inside the window is red"
    (let [state (started [[60 64 67]])
          state (:state (session/note-on state 60 100))
          state (:state (session/note-on state 64 100))
          state (:state (session/note-on state 67 100))
          state (:state (session/note-on state 72 100))
          {:keys [state]} (session/chord-window-ended state 1 0)]
      (is (= [:red] (:results state)))))
  (testing "duplicate notes are deduplicated"
    (let [state (started [[60 64]])
          state (:state (session/note-on state 60 100))
          state (:state (session/note-on state 60 100))
          state (:state (session/note-on state 64 100))
          {:keys [state]} (session/chord-window-ended state 1 0)]
      (is (= [:green] (:results state))))))

(deftest first-user-note-stops-the-prompt
  (let [state (started-prompt [[60] [62]])
        {:keys [effects]} (session/note-on state 60 100)]
    (is (some #{:stop-prompt} (map :type effects)))))

(deftest prompt-end-transition-is-token-guarded
  (let [state (started-prompt [[60] [62]])]
    (is (= :awaiting-input
           (:state (:state (session/prompt-ended state 1)))))
    (is (= :playing-prompt
           (:state (:state (session/prompt-ended state 99))))))
  (testing "a natural prompt end never clobbers chord collection"
    (let [state (press (started [[60 64 67]]) 60)]
      (is (= :collecting-chord
             (:state (:state (session/prompt-ended state 1))))))))

(deftest transition-timers
  (testing "advance only fires for the matching token and state"
    (let [state (press (started [[60]]) 60)]
      (is (= [:next-exercise]
             (map :type (:effects (session/advance-ended state 1)))))
      (is (= [] (map :type (:effects (session/advance-ended state 0)))))))
  (testing "retry keeps the exercise, clears input and replays"
    (let [state (-> (started [[60] [62]]) (press 60) (press 63))
          {:keys [state effects]} (session/retry-ended state 1)]
      (is (= :playing-prompt (:state state)))
      (is (= 2 (:token state)))
      (is (= 0 (:step-idx state)))
      (is (= [nil nil] (:results state)))
      (is (= [60 62] (map :midi (mapcat :notes (:steps (:exercise state))))))
      (is (= [:clear-input :play-prompt :schedule-prompt-end]
             (map :type effects))))))

(deftest input-is-ignored-during-transitions
  (let [state (press (started [[60]]) 60)]
    (is (= state (:state (session/note-on state 62 100)))))
  (testing "replay resets the attempt but keeps the target"
    (let [state (press (started [[60] [62]]) 60)
          {:keys [state effects]} (session/replay state)]
      (is (= :playing-prompt (:state state)))
      (is (= [nil nil] (:results state)))
      (is (= 2 (:token state)))
      (is (= [[60] [62]] (mapv (fn [step] (mapv :midi (:notes step)))
                               (:steps (:exercise state)))))
      (is (= [:stop-prompt :clear-input :play-prompt :schedule-prompt-end]
             (map :type effects))))))

(deftest stale-timers-are-no-ops
  (testing "a chord window from a previous token does nothing"
    (let [state (press (started [[60 64 67]]) 60)]
      (is (= state (:state (session/chord-window-ended state 0 0))))
      (is (= state (:state (session/chord-window-ended state 1 2))))))
  (testing "starting a new exercise invalidates old transition timers"
    (let [state (press (started [[60]]) 60)
          new-state (:state (session/start state (make-exercise [[62]])))]
      (is (= [] (map :type (:effects (session/advance-ended new-state 1))))))))
