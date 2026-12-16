(ns omkamra.nsdb.sci-test
  "Tests for SCI namespace loading backed by a space."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [omkamra.nsdb :as nsdb]
            [omkamra.nsdb.sqlite :as sqlite]
            [omkamra.nsdb.test-util :refer [call-with-temp-space delete-db! temp-path]]))

(defn- error-key
  [thunk]
  (try
    (thunk)
    :no-error
    (catch clojure.lang.ExceptionInfo exception
      (:error (ex-data exception)))))

(deftest require-loads-the-required-namespace-from-the-space
  (call-with-temp-space
   (fn [space]
     (nsdb/write-namespace! space 'demo.util
                            "(ns demo.util)\n(defn twice [x] (* 2 x))")
     (nsdb/write-namespace! space 'demo.main
                            "(ns demo.main (:require [demo.util :as u]))\n(defn run [] (u/twice 21))")
     (is (= 42 (nsdb/evaluate space "(require 'demo.main) (demo.main/run)"))))))

(deftest require-loads-after-close-and-reopen
  (let [path (temp-path)]
    (try
      (let [backend (sqlite/open-backend path)
            space (nsdb/create-space backend)]
        (nsdb/write-namespace! space 'x "(ns x)\n(def answer 7)")
        (nsdb/write-namespace! space 'y "(ns y (:require [x]))")
        (nsdb/commit! space {:message "base"})
        (nsdb/close-space space))
      (let [backend (sqlite/open-backend path)
            space (nsdb/open-space backend)]
        (is (= 7 (nsdb/evaluate space "(require 'x) x/answer")))
        (nsdb/close-space space))
      (finally
        (delete-db! path)))))

(deftest require-namespace-returns-the-symbol
  (call-with-temp-space
   (fn [space]
     (nsdb/write-namespace! space 'solo "(ns solo)")
     (is (= 'solo (nsdb/require-namespace space 'solo))))))

(deftest missing-required-namespace-is-a-structured-error
  (call-with-temp-space
   (fn [space]
     (is (= :nsdb/namespace-not-found
            (error-key #(nsdb/evaluate space "(require 'absent.ns)")))))))

(deftest namespace-name-mismatch-is-reported
  (call-with-temp-space
   (fn [space]
     (nsdb/write-namespace! space 'wrong "(ns actually.different)")
     (is (= :nsdb/namespace-name-mismatch
            (error-key #(nsdb/evaluate space "(require 'wrong)")))))))

(deftest invalid-source-is-reported
  (call-with-temp-space
   (fn [space]
     (testing "unreadable source"
       (nsdb/write-namespace! space 'broken "(ns broken")
       (is (= :nsdb/invalid-source
              (error-key #(nsdb/evaluate space "(require 'broken)")))))
     (testing "empty source"
       (nsdb/write-namespace! space 'empty "")
       (is (= :nsdb/invalid-source
              (error-key #(nsdb/evaluate space "(require 'empty)")))))
     (testing "source without an ns declaration"
       (nsdb/write-namespace! space 'nodecl "(def x 1)")
       (is (= :nsdb/namespace-declaration-missing
              (error-key #(nsdb/evaluate space "(require 'nodecl)"))))))))

(deftest provider-returns-source-and-logical-label
  (call-with-temp-space
   (fn [space]
     (nsdb/write-namespace! space 'labelled "(ns labelled)")
     (let [{:keys [source label]} ((nsdb/source-provider space) 'labelled)]
       (is (= "(ns labelled)" source))
       (is (str/starts-with? label "nsdb:"))
       (is (str/ends-with? label ":labelled"))))))

(deftest provider-can-read-a-historical-commit
  (call-with-temp-space
   (fn [space]
     (nsdb/write-namespace! space 'hist "(ns hist)\n(def v 1)")
     (let [first-commit (nsdb/commit! space {:message "one"})]
       (nsdb/write-namespace! space 'hist "(ns hist)\n(def v 2)")
       (nsdb/commit! space {:message "two"})
       (is (= "(ns hist)\n(def v 1)"
              (:source ((nsdb/source-provider space {:commit (:id first-commit)})
                        'hist))))))))
