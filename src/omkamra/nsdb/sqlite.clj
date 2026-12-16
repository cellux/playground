(ns omkamra.nsdb.sqlite
  "SQLite implementation of the nsdb `Backend` protocol.

  The backend keeps a single JDBC connection and serializes access through a
  lock. Transactions use that connection with autocommit disabled, which makes
  object, commit, and ref writes atomic for a single self-hosted space. WAL
  journaling, foreign keys, and a busy timeout are enabled at open time."
  (:require [clojure.java.io :as io]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [omkamra.nsdb.backend :as backend]
            [omkamra.nsdb.canonical :as canonical]
            [omkamra.nsdb.error :as err])
  (:import (java.sql Blob Connection DriverManager)
           (java.util Arrays)
           (java.util.concurrent.locks ReentrantLock)))

(def ^:private rs-opts
  {:builder-fn rs/as-unqualified-maps})

(def ^:private schema-statements
  ["CREATE TABLE IF NOT EXISTS objects (
      id TEXT PRIMARY KEY,
      content BLOB NOT NULL)"
   "CREATE TABLE IF NOT EXISTS refs (
      name TEXT PRIMARY KEY,
      commit_id TEXT NOT NULL)"
   "CREATE TABLE IF NOT EXISTS working_namespaces (
      namespace TEXT PRIMARY KEY,
      source TEXT NOT NULL)"
   "CREATE TABLE IF NOT EXISTS meta (
      key TEXT PRIMARY KEY,
      value TEXT NOT NULL)"])

(def ^:dynamic *transaction-depth*
  "Number of nested transactions open on the current thread."
  0)

(defn- blob->bytes
  ^bytes
  [value]
  (cond
    (nil? value) nil
    (bytes? value) value
    (instance? Blob value) (let [^Blob blob value
                                 length (.length blob)]
                             (.getBytes blob 0 length))
    :else value))

(defn- create-schema!
  [^Connection connection]
  (doseq [statement schema-statements]
    (jdbc/execute-one! connection [statement] rs-opts)))

(defn- row-value
  [row key]
  (get row key))

(defn- read-object*
  "Read raw object bytes without validating the ID or signalling absence."
  ^bytes
  [^Connection connection object-id]
  (some-> (jdbc/execute-one! connection
                             ["SELECT content FROM objects WHERE id = ?" object-id]
                             rs-opts)
          (row-value :content)
          (blob->bytes)))

(defrecord SqliteBackend [^Connection connection ^ReentrantLock lock]
  backend/Backend
  (put-object! [_ object-id content]
    (canonical/validate-object-id object-id)
    (let [content (blob->bytes content)]
      (locking lock
        (if-let [existing (read-object* connection object-id)]
          (when-not (Arrays/equals ^bytes existing ^bytes content)
            (throw (err/error :nsdb/object-conflict
                              "Conflicting bytes for existing object"
                              {:object-id object-id})))
          (jdbc/execute-one! connection
                             ["INSERT OR IGNORE INTO objects (id, content) VALUES (?, ?)"
                              object-id content]
                             rs-opts)))
      object-id))
  (object-exists? [_ object-id]
    (canonical/validate-object-id object-id)
    (locking lock
      (boolean (jdbc/execute-one! connection
                                  ["SELECT 1 AS present FROM objects WHERE id = ?"
                                   object-id]
                                  rs-opts))))
  (read-object [_ object-id]
    (canonical/validate-object-id object-id)
    (locking lock
      (or (read-object* connection object-id)
          (throw (err/error :nsdb/object-not-found
                            "No object stored under the given ID"
                            {:object-id object-id})))))
  (read-ref [_ ref-name]
    (some-> (jdbc/execute-one! connection
                               ["SELECT commit_id FROM refs WHERE name = ?"
                                (name ref-name)]
                               rs-opts)
            (row-value :commit_id)))
  (write-ref! [_ ref-name commit-id]
    (jdbc/execute-one! connection
                       ["INSERT OR REPLACE INTO refs (name, commit_id) VALUES (?, ?)"
                        (name ref-name) commit-id]
                       rs-opts)
    commit-id)
  (read-working [_ namespace]
    (some-> (jdbc/execute-one! connection
                               ["SELECT source FROM working_namespaces WHERE namespace = ?"
                                (str namespace)]
                               rs-opts)
            (row-value :source)))
  (write-working! [_ namespace source]
    (jdbc/execute-one! connection
                       ["INSERT OR REPLACE INTO working_namespaces (namespace, source) VALUES (?, ?)"
                        (str namespace) source]
                       rs-opts)
    source)
  (delete-working! [_ namespace]
    (let [result (jdbc/execute-one! connection
                                    ["DELETE FROM working_namespaces WHERE namespace = ?"
                                     (str namespace)]
                                    rs-opts)]
      (pos? (long (or (row-value result :next.jdbc/update-count) 0)))))
  (list-working [_]
    (->> (jdbc/execute! connection
                        ["SELECT namespace FROM working_namespaces ORDER BY namespace"]
                        rs-opts)
         (map (fn [row] (symbol (row-value row :namespace))))
         vec))
  (replace-working! [_ entries]
    (locking lock
      (jdbc/execute-one! connection ["DELETE FROM working_namespaces"] rs-opts)
      (doseq [[namespace source] (sort-by (comp str key) entries)]
        (jdbc/execute-one! connection
                           ["INSERT INTO working_namespaces (namespace, source) VALUES (?, ?)"
                            (str namespace) source]
                           rs-opts)))
    (count entries))
  (read-meta [_ key]
    (some-> (jdbc/execute-one! connection
                               ["SELECT value FROM meta WHERE key = ?" (name key)]
                               rs-opts)
            (row-value :value)))
  (write-meta! [_ key value]
    (jdbc/execute-one! connection
                       ["INSERT OR REPLACE INTO meta (key, value) VALUES (?, ?)"
                        (name key) value]
                       rs-opts)
    value)
  (with-transaction [_ f]
    (locking lock
      (if (pos? *transaction-depth*)
        (binding [*transaction-depth* (inc *transaction-depth*)]
          (f))
        (do
          (.setAutoCommit connection false)
          (try
            (let [result (binding [*transaction-depth* (inc *transaction-depth*)]
                           (f))]
              (.commit connection)
              result)
            (catch Throwable throwable
              (.rollback connection)
              (throw throwable))
            (finally
              (.setAutoCommit connection true)))))))
  (close-backend [_]
    (locking lock
      (.close connection))
    nil))

(defn open-backend
  "Open or create a SQLite-backed nsdb backend at `file`.

  The parent directory is created when needed, the schema is applied if absent,
  and WAL journaling, foreign keys, and a busy timeout are enabled."
  ([file]
   (open-backend file {}))
  ([file _options]
   (let [db-file (io/file file)
         parent (.getParentFile db-file)]
     (when parent (.mkdirs parent))
     (let [connection (DriverManager/getConnection
                       (str "jdbc:sqlite:" (.getPath db-file)))]
       (jdbc/execute-one! connection ["PRAGMA journal_mode=WAL"] rs-opts)
       (jdbc/execute-one! connection ["PRAGMA foreign_keys=ON"] rs-opts)
       (jdbc/execute-one! connection ["PRAGMA busy_timeout=5000"] rs-opts)
       (create-schema! connection)
       (->SqliteBackend connection (ReentrantLock.))))))
