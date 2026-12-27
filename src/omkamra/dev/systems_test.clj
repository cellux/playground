(ns omkamra.dev.systems-test
  "Tests for the development-system lifecycle facade.

  The lifecycle state is a process-wide atom, and these tests run inside the dev
  process, which has its own systems running (`:on-demand-http` above all). An
  isolating fixture swaps in an empty `:running` map, so the assertions describe
  the tool rather than whatever the harness happened to start, and restores the
  real state afterwards; nothing is halted, so the live systems keep running."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [omkamra.dev.systems :as systems]
            [omkamra.dev.systems.core :as core]))

;; The private atom, reached through its Var: the test needs the unit, not a
;; public surface (the same way `omkamra.dev.tools-test` reads the reload
;; machinery).
(def ^:private core-state #'core/state)

(use-fixtures :each
  (fn [run]
    (let [state @core-state
          before @state]
      (swap! state assoc :running {})
      (try
        (run)
        (finally (reset! state before))))))

(deftest configured-systems-are-discoverable
  (let [system (some #(when (= :on-demand-http (:name %)) %)
                     (systems/list-systems))]
    (is system)
    (is (:configured? system))
    (is (false? (:running? system)))))

(deftest config-reload-reports-system-status
  (let [file (java.io.File/createTempFile "dev" ".edn")]
    (try
      (spit file "{:systems {:test {}}}")
      (systems/load-config! (.getPath file))
      (testing "list-systems returns status records"
        (is (= [{:name :test :configured? true :running? false}]
               (systems/list-systems))))
      (is (= {:name :missing :configured? false :running? false}
             (systems/status :missing)))
      (finally
        (.delete file)
        (systems/load-config!)))))
