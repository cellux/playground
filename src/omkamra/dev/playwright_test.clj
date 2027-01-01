(ns omkamra.dev.playwright-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [com.blockether.anomaly.core :as anomaly]
            [com.blockether.spel.core :as spel]
            [omkamra.dev.playwright :as playwright])
  (:import [java.lang ProcessHandle]))

;; Active sessions are process-global (the point of the registry), so a test
;; that registers a session must not leak it into the next one.
(use-fixtures :each
  (fn [run]
    (let [saved @@#'playwright/active-sessions]
      (try
        (run)
        (finally
          (reset! @#'playwright/active-sessions saved))))))

(def ^:private fake-session
  {:playwright ::pw :browser ::browser :page ::page})

(deftest installed-executable-is-usable-when-found
  (doseq [browser [:chromium :firefox :webkit]]
    (let [path (playwright/installed-executable browser {:headless false})]
      (is (or (nil? path) (.canExecute (io/file path)))
          (str browser " executable, when found, is executable")))))

(deftest anomaly-handling-is-data-first
  (let [failure (anomaly/anomaly ::anomaly/unavailable "no browser" {})]
    (is (playwright/anomaly? failure))
    (is (not (playwright/anomaly? :fine)))
    (is (= :fine (playwright/ensure! :fine)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"no browser"
                          (playwright/ensure! failure)))))

(deftest sessions-register-under-the-playwright-key
  (let [session fake-session]
    (is (= session (#'playwright/register-session! session)))
    (is (= {::pw session} @@#'playwright/active-sessions))
    (testing "a caller's extra keys do not change the key, so close! still deregisters"
      (with-redefs [spel/close-page! (fn [_] nil)
                    spel/close-browser! (fn [_] nil)
                    spel/close! (fn [_] nil)]
        (is (nil? (playwright/close! (assoc session :extra :value)))))
      (is (= {} @@#'playwright/active-sessions)))))

(deftest close!-is-non-throwing-and-idempotent
  (with-redefs [spel/close-page! (fn [_] (throw (RuntimeException. "page")))
                spel/close-browser! (fn [_] (throw (RuntimeException. "browser")))
                spel/close! (fn [_] (throw (RuntimeException. "playwright")))]
    (is (nil? (playwright/close! fake-session)))
    (is (nil? (playwright/close! fake-session)))
    (is (nil? (playwright/close! {})))))

(deftest close-all!-closes-every-session-and-collects-errors
  (let [calls (atom [])]
    (doseq [pw [::pw-1 ::pw-2 ::pw-3]]
      (#'playwright/register-session! {:playwright pw :browser pw :page pw}))
    (with-redefs [spel/close-page! (fn [resource] (swap! calls conj [:page resource]))
                  spel/close-browser! (fn [resource]
                                        (swap! calls conj [:browser resource])
                                        (when (= resource ::pw-2)
                                          (throw (RuntimeException. "browser boom"))))
                  spel/close! (fn [resource] (swap! calls conj [:playwright resource]))]
      (let [{:keys [closed errors]} (playwright/close-all!)]
        (is (= 3 closed))
        (is (= 1 (count errors)))
        (is (= :browser (:resource (first errors))))
        (is (re-find #"browser boom" (:message (first errors))))))
    (is (= {} @@#'playwright/active-sessions))
    (is (some #(= [:playwright ::pw-3] %) @calls)
        "a failure on one session does not block the next")))

(deftest close-all!-is-idempotent-and-empty-safe
  (is (= {:closed 0 :errors []} (playwright/close-all!)))
  (is (= {:closed 0 :errors []} (playwright/close-all!))))

(deftest launch-anomaly-does-not-register
  (with-redefs [spel/create (fn [] (anomaly/anomaly ::anomaly/unavailable "no browser" {}))]
    (is (playwright/anomaly? (playwright/launch!)))
    (is (= {} @@#'playwright/active-sessions))))

(deftest launch-startup-exception-cleans-up-and-rethrows
  (let [closed (atom [])]
    (with-redefs [spel/create (fn [] ::pw)
                  spel/launch-chromium (fn [_ _] ::browser)
                  spel/new-page (fn [_] ::page)
                  spel/close-page! (fn [_] (swap! closed conj :page))
                  spel/close-browser! (fn [_] (swap! closed conj :browser))
                  spel/close! (fn [_] (swap! closed conj :playwright))
                  playwright/navigate (fn [_ _] (throw (RuntimeException. "nav boom")))]
      (is (thrown-with-msg? RuntimeException #"nav boom"
                            (playwright/launch! {:url "http://example.invalid"}))))
    (is (= {} @@#'playwright/active-sessions))
    (is (= [:page :browser :playwright] @closed))))

(deftest launch-success-registers-the-session
  (with-redefs [spel/create (fn [] ::pw)
                spel/launch-chromium (fn [_ _] ::browser)
                spel/new-page (fn [_] ::page)]
    (let [session (playwright/launch!)]
      (is (= ::pw (:playwright session)))
      (is (= session (get @@#'playwright/active-sessions ::pw))))))

(deftest shutdown-hook-registers-once
  (is (#'playwright/shutdown-hook-registered?))
  (is (= :already-registered (#'playwright/register-shutdown-hook!))))

(defn- descendant-pids
  []
  (set (map #(.pid ^ProcessHandle %)
            (.toList (.descendants (ProcessHandle/current))))))

(defn- pid-alive?
  [pid]
  (let [handle (ProcessHandle/of (long pid))]
    (and (.isPresent handle) (.isAlive ^ProcessHandle (.get handle)))))

(deftest live-launch-then-close-all-releases-the-browser
  (if-let [exe (playwright/installed-executable :chromium)]
    (let [before (descendant-pids)
          session (playwright/launch! {:executable-path exe})]
      (if (playwright/anomaly? session)
        (is false (str "live browser launch failed: " (pr-str session)))
        (let [spawned (vec (remove before (descendant-pids)))]
          (try
            (is (seq spawned) "a browser descendant process was spawned")
            (playwright/close-all!)
            (let [deadline (+ (System/currentTimeMillis) 10000)]
              (loop []
                (when (and (some pid-alive? spawned)
                           (< (System/currentTimeMillis) deadline))
                  (Thread/sleep 100)
                  (recur))))
            (is (not-any? pid-alive? spawned)
                "close-all! terminates the browser descendant")
            (finally
              (playwright/close-all!))))))
    (is true "skipped: no installed chromium executable")))
