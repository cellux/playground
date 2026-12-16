(ns omkamra.nsdb.repository-test
  "Behavioural tests for space, working tree, commit, history, and diff."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.nsdb :as nsdb]
            [omkamra.nsdb.backend :as backend]
            [omkamra.nsdb.canonical :as canonical]
            [omkamra.nsdb.sqlite :as sqlite]
            [omkamra.nsdb.test-util :refer [call-with-temp-backend
                                            call-with-temp-space
                                            delete-db! temp-path]]))

(defn- error-key
  [thunk]
  (try
    (thunk)
    :no-error
    (catch clojure.lang.ExceptionInfo exception
      (:error (ex-data exception)))))

(deftest new-space-has-an-empty-initial-commit
  (call-with-temp-space
   (fn [space]
     (is (some? (nsdb/head space)))
     (is (= {} (nsdb/namespace-tree space)))
     (is (true? (:clean? (nsdb/status space))))
     (let [commits (nsdb/history space)]
       (is (= 1 (count commits)))
       (is (= "Initial commit" (:message (first commits))))
       (is (= [] (:parents (first commits))))))))

(deftest open-space-requires-an-existing-space
  (call-with-temp-backend
   (fn [backend]
     (is (= :nsdb/space-not-found
            (error-key #(nsdb/open-space backend)))))))

(deftest create-space-is-idempotent
  (call-with-temp-backend
   (fn [backend]
     (let [space (nsdb/create-space backend)
           head (nsdb/head space)]
       (nsdb/create-space backend)
       (is (= head (nsdb/head space)))
       (is (= 1 (count (nsdb/history space))))))))

(deftest working-tree-survives-reopen
  (let [path (temp-path)]
    (try
      (let [backend (sqlite/open-backend path)
            space (nsdb/create-space backend)]
        (nsdb/write-namespace! space 'a.b "(ns a.b)")
        (nsdb/close-space space))
      (let [backend (sqlite/open-backend path)
            space (nsdb/open-space backend)]
        (testing "dirty working-tree content survives a reopen"
          (is (= "(ns a.b)" (nsdb/read-namespace space 'a.b)))
          (is (= '[a.b] (:added (nsdb/status space))))
          (is (false? (:clean? (nsdb/status space)))))
        (is (true? (nsdb/delete-namespace! space 'a.b)))
        (nsdb/close-space space))
      (let [backend (sqlite/open-backend path)
            space (nsdb/open-space backend)]
        (testing "deletes survive a reopen too"
          (is (nil? (nsdb/read-namespace space 'a.b))))
        (nsdb/close-space space))
      (finally
        (delete-db! path)))))

(deftest commit-snapshots-the-whole-working-tree
  (call-with-temp-space
   (fn [space]
     (let [initial (nsdb/head space)]
       (nsdb/write-namespace! space 'a "(ns a)")
       (nsdb/write-namespace! space 'b "(ns b)")
       (let [commit (nsdb/commit! space {:message "add both"})]
         (is (not= initial (:id commit)))
         (is (= #{'a 'b} (set (keys (nsdb/namespace-tree space)))))
         (is (= "(ns a)" (nsdb/namespace-source space (:id commit) 'a)))
         (is (= "(ns b)" (nsdb/namespace-source space (:id commit) 'b)))
         (is (true? (:clean? (nsdb/status space))))
         (is (= (:id commit) (nsdb/head space))))))))

(deftest history-links-parents
  (call-with-temp-space
   (fn [space]
     (let [initial (nsdb/head space)]
       (nsdb/write-namespace! space 'a "(ns a)")
       (let [first-commit (nsdb/commit! space {:message "one"})]
         (nsdb/write-namespace! space 'b "(ns b)")
         (let [second-commit (nsdb/commit! space {:message "two"})
               commits (nsdb/history space)]
           (is (= ["two" "one" "Initial commit"] (mapv :message commits)))
           (is (= [(:id first-commit)] (:parents second-commit)))
           (is (= [initial] (:parents first-commit)))
           (is (= [] (:parents (last commits))))))))))

(deftest unchanged-trees-are-deduplicated-across-commits
  (call-with-temp-space
   (fn [space]
     (nsdb/write-namespace! space 'a "(ns a)")
     (let [first-commit (nsdb/commit! space {:message "one"})
           second-commit (nsdb/commit! space {:message "two"})]
       (is (not= (:id first-commit) (:id second-commit)))
       (is (= (:tree (nsdb/read-commit space (:id first-commit)))
              (:tree (nsdb/read-commit space (:id second-commit)))))
       (is (= (nsdb/namespace-tree space (:id first-commit))
              (nsdb/namespace-tree space (:id second-commit))))))))

(deftest failed-commit-is-atomic
  (call-with-temp-space
   (fn [space]
     (let [source "(ns fresh)"
           blob-id (canonical/source-object-id source)]
       (nsdb/write-namespace! space 'fresh source)
       (let [head-before (nsdb/head space)]
         (testing "an encoding failure rolls the whole mutation back"
           (is (= :nsdb/unsupported-value
                  (error-key #(nsdb/commit! space {:message "bad"
                                                   :author (fn [] 1)})))))
         (is (= head-before (nsdb/head space)))
         (is (false? (backend/object-exists? (:backend space) blob-id)))
         (is (= source (nsdb/read-namespace space 'fresh)))
         (testing "a later good commit still works"
           (let [commit (nsdb/commit! space {:message "good"})]
             (is (= (:id commit) (nsdb/head space)))
             (is (true? (backend/object-exists? (:backend space) blob-id))))))))))

(deftest stale-base-is-rejected
  (call-with-temp-space
   (fn [space]
     (let [base (nsdb/head space)]
       (nsdb/write-namespace! space 'a "(ns a)")
       (nsdb/commit! space {:message "one" :expected-base base})
       (nsdb/write-namespace! space 'b "(ns b)")
       (testing "committing against a stale base is refused"
         (is (= :nsdb/stale-base
                (error-key #(nsdb/commit! space {:message "two"
                                                 :expected-base base})))))
       (testing "the current base is accepted again"
         (let [commit (nsdb/commit! space {:message "two"
                                           :expected-base (nsdb/head space)})]
           (is (= (:id commit) (nsdb/head space)))))))))

(deftest status-diff-discard-and-force-protection
  (call-with-temp-space
   (fn [space]
     (nsdb/write-namespace! space 'a "(ns a)\n(def x 1)")
     (nsdb/write-namespace! space 'b "(ns b)")
     (nsdb/commit! space {:message "base"})
     (nsdb/write-namespace! space 'a "(ns a)\n(def x 2)")
     (nsdb/write-namespace! space 'c "(ns c)")
     (nsdb/delete-namespace! space 'b)
     (let [changes (nsdb/status space)]
       (is (= '[a] (:modified changes)))
       (is (= '[c] (:added changes)))
       (is (= '[b] (:deleted changes)))
       (is (false? (:clean? changes))))
     (is (= :modified (:status (nsdb/diff space 'a))))
     (is (= "(ns a)\n(def x 1)" (:old (nsdb/diff space 'a))))
     (is (= "(ns a)\n(def x 2)" (:new (nsdb/diff space 'a))))
     (is (= :added (:status (nsdb/diff space 'c))))
     (is (= :deleted (:status (nsdb/diff space 'b))))
     (testing "discard refuses dirty content without :force"
       (is (= :nsdb/dirty-working-tree (error-key #(nsdb/discard! space 'a)))))
     (is (= {:namespace 'a :status :discarded}
            (nsdb/discard! space 'a {:force true})))
     (is (= "(ns a)\n(def x 1)" (nsdb/read-namespace space 'a)))
     (testing "discarding an unchanged namespace is a no-op"
       (is (= {:namespace 'a :status :unchanged}
              (nsdb/discard! space 'a)))))))

(deftest restore-changes-only-the-working-tree
  (call-with-temp-space
   (fn [space]
     (nsdb/write-namespace! space 'a "(ns a)\n(def v 1)")
     (let [first-commit (nsdb/commit! space {:message "one"})]
       (nsdb/write-namespace! space 'a "(ns a)\n(def v 2)")
       (nsdb/write-namespace! space 'b "(ns b)")
       (let [second-commit (nsdb/commit! space {:message "two"})]
         (is (= {:commit (:id first-commit) :restored 1}
                (nsdb/restore! space (:id first-commit))))
         (testing "main is not moved by a restore"
           (is (= (:id second-commit) (nsdb/head space))))
         (is (= "(ns a)\n(def v 1)" (nsdb/read-namespace space 'a)))
         (is (nil? (nsdb/read-namespace space 'b)))
         (is (= '[a] (:modified (nsdb/status space))))
         (is (= '[b] (:deleted (nsdb/status space))))
         (testing "restoring over dirty content needs :force"
           (is (= :nsdb/dirty-working-tree
                  (error-key #(nsdb/restore! space (:id second-commit))))))
         (is (= {:commit (:id second-commit) :restored 2}
                (nsdb/restore! space (:id second-commit) {:force true})))
         (is (true? (:clean? (nsdb/status space)))))))))

(deftest historical-reads-are-available
  (call-with-temp-space
   (fn [space]
     (nsdb/write-namespace! space 'a "(ns a)\n(def v 1)")
     (let [first-commit (nsdb/commit! space {:message "one"})]
       (nsdb/write-namespace! space 'a "(ns a)\n(def v 2)")
       (nsdb/write-namespace! space 'b "(ns b)")
       (let [second-commit (nsdb/commit! space {:message "two"})]
         (is (= #{'a} (set (keys (nsdb/namespace-tree space (:id first-commit))))))
         (is (= #{'a 'b} (set (keys (nsdb/namespace-tree space (:id second-commit))))))
         (is (= "(ns a)\n(def v 1)"
                (nsdb/namespace-source space (:id first-commit) 'a)))
         (is (= "(ns a)\n(def v 2)"
                (nsdb/namespace-source space (:id second-commit) 'a)))
         (is (nil? (nsdb/find-namespace-source space (:id first-commit) 'b)))
         (is (= :nsdb/namespace-not-found
                (error-key #(nsdb/namespace-source space (:id first-commit) 'b)))))))))
