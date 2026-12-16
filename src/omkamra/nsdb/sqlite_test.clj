(ns omkamra.nsdb.sqlite-test
  "Backend-level tests for the SQLite implementation of the nsdb protocol."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.nsdb.backend :as backend]
            [omkamra.nsdb.canonical :as canonical]
            [omkamra.nsdb.sqlite :as sqlite]
            [omkamra.nsdb.test-util :refer [call-with-temp-backend delete-db! temp-path]]))

(defn- error-key
  [thunk]
  (try
    (thunk)
    :no-error
    (catch clojure.lang.ExceptionInfo exception
      (:error (ex-data exception)))))

(deftest object-writes-are-idempotent-and-conflict-checked
  (call-with-temp-backend
   (fn [backend]
     (let [object-id (canonical/source-object-id "(ns a)")
           content (.getBytes "(ns a)" "UTF-8")]
       (is (= object-id (backend/put-object! backend object-id content)))
       (is (= object-id (backend/put-object! backend object-id content)))
       (is (backend/object-exists? backend object-id))
       (is (= (seq content) (seq (backend/read-object backend object-id))))
       (testing "different bytes under the same ID are a conflict"
         (is (= :nsdb/object-conflict
                (error-key #(backend/put-object! backend object-id
                                                 (.getBytes "other" "UTF-8"))))))))))

(deftest missing-objects-and-invalid-ids-are-explicit-errors
  (call-with-temp-backend
   (fn [backend]
     (is (= :nsdb/object-not-found
            (error-key #(backend/read-object backend
                                             (canonical/source-object-id "absent")))))
     (is (false? (backend/object-exists? backend
                                         (canonical/source-object-id "absent"))))
     (is (= :nsdb/invalid-object-id
            (error-key #(backend/read-object backend "not-an-id")))))))

(deftest refs-and-working-tree-round-trip-durably
  (let [path (temp-path)]
    (try
      (let [backend (sqlite/open-backend path)
            commit-id (canonical/source-object-id "commit")]
        (backend/write-ref! backend :main commit-id)
        (backend/write-working! backend 'a.b "(ns a.b)")
        (backend/write-working! backend 'c.d "(ns c.d)")
        (backend/write-meta! backend "space-id" "space-1")
        (backend/close-backend backend))
      (let [backend (sqlite/open-backend path)]
        (is (= (canonical/source-object-id "commit")
               (backend/read-ref backend :main)))
        (is (= "(ns a.b)" (backend/read-working backend 'a.b)))
        (is (= '[a.b c.d] (backend/list-working backend)))
        (is (= "space-1" (backend/read-meta backend "space-id")))
        (testing "deletes are durable"
          (is (true? (backend/delete-working! backend 'a.b)))
          (is (nil? (backend/read-working backend 'a.b))))
        (backend/close-backend backend))
      (finally
        (delete-db! path)))))

(deftest transactions-roll-back-on-failure
  (call-with-temp-backend
   (fn [backend]
     (backend/write-working! backend 'keep "before")
     (is (thrown? clojure.lang.ExceptionInfo
                  (backend/with-transaction
                    backend
                    (fn []
                      (backend/write-working! backend 'keep "after")
                      (backend/write-working! backend 'added "new")
                      (throw (ex-info "boom" {}))))))
     (is (= "before" (backend/read-working backend 'keep)))
     (is (nil? (backend/read-working backend 'added))))))

(deftest transaction-returns-the-callback-value
  (call-with-temp-backend
   (fn [backend]
     (is (= :result
            (backend/with-transaction backend (fn [] :result)))))))

(deftest sqlite-satisfies-the-backend-contract
  (call-with-temp-backend
   (fn [backend]
     (let [object-id (canonical/source-object-id "(ns contract)")
           content (.getBytes "(ns contract)" "UTF-8")]
       (backend/put-object! backend object-id content)
       (is (backend/object-exists? backend object-id))
       (is (= (seq content) (seq (backend/read-object backend object-id))))
       (backend/write-working! backend 'contract.ns "(ns contract.ns)")
       (is (= "(ns contract.ns)" (backend/read-working backend 'contract.ns)))
       (backend/write-ref! backend :main object-id)
       (is (= object-id (backend/read-ref backend :main)))
       (backend/write-meta! backend "k" "v")
       (is (= "v" (backend/read-meta backend "k")))
       (is (nil? (backend/close-backend backend)))))))
