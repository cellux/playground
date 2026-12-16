(ns omkamra.nsdb.canonical-test
  "Tests for deterministic canonical EDN encoding and object identity."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.nsdb.canonical :as canonical]))

(defrecord MyRecord [x])

(defn- error-key
  [thunk]
  (try
    (thunk)
    :no-error
    (catch clojure.lang.ExceptionInfo exception
      (:error (ex-data exception)))))

(deftest canonical-string-is-deterministic
  (testing "map insertion order does not change the encoding"
    (is (= (canonical/canonical-string {:a 1 :b 2})
           (canonical/canonical-string (array-map :b 2 :a 1)))))
  (testing "set insertion order does not change the encoding"
    (is (= (canonical/canonical-string #{:a :b :c})
           (canonical/canonical-string (sorted-set-by (comp - compare) :b :a :c)))))
  (testing "nested collections are encoded deterministically"
    (is (= (canonical/canonical-string {:z (list {:b 1 :a 2} #{3 1 2})})
           (canonical/canonical-string {:z (list {:a 2 :b 1} #{2 3 1})})))))

(deftest structured-object-ids-are-stable
  (testing "identical values produce identical IDs"
    (is (= (canonical/structured-object-id {:object/type :nsdb/tree
                                            :entries {'a "sha256:x" 'b "sha256:y"}})
           (canonical/structured-object-id {:object/type :nsdb/tree
                                            :entries {'b "sha256:y" 'a "sha256:x"}}))))
  (testing "a changed value produces a different ID"
    (is (not= (canonical/structured-object-id {:n 1})
              (canonical/structured-object-id {:n 2})))))

(deftest source-object-ids-use-exact-bytes
  (is (= (canonical/source-object-id "(ns a)")
         (canonical/source-object-id "(ns a)")))
  (testing "whitespace is significant"
    (is (not= (canonical/source-object-id "(ns a)")
              (canonical/source-object-id "(ns a)\n")))))

(deftest object-kind-frames-are-distinct
  (testing "the same text as a blob and as structured EDN has different IDs"
    (is (not= (canonical/source-object-id "(ns a)")
              (canonical/structured-object-id "(ns a)"))))
  (testing "structured objects of different kinds have different IDs"
    (is (not= (canonical/structured-object-id {:object/type :nsdb/tree})
              (canonical/structured-object-id {:object/type :nsdb/commit})))))

(deftest unsupported-values-are-rejected
  (is (= :nsdb/unsupported-value
         (error-key #(canonical/canonical-string (fn [] 1)))))
  (is (= :nsdb/unsupported-value
         (error-key #(canonical/canonical-string (java.io.File. "x")))))
  (is (= :nsdb/unsupported-value
         (error-key #(canonical/canonical-string (atom 1)))))
  (testing "a record is rejected rather than treated as a map"
    (is (= :nsdb/unsupported-value
           (error-key #(canonical/canonical-string (->MyRecord 1)))))))

(deftest object-id-validation
  (is (canonical/object-id? (canonical/source-object-id "(ns a)")))
  (is (not (canonical/object-id? "sha256:not-hex")))
  (is (not (canonical/object-id? "deadbeef")))
  (is (= :nsdb/invalid-object-id
         (error-key #(canonical/validate-object-id "nope")))))
