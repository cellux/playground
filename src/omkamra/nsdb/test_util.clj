(ns omkamra.nsdb.test-util
  "Helpers shared by the nsdb test namespaces.

  Tests create throwaway SQLite databases, so this namespace owns temporary
  paths, cleanup, and small space fixtures. It is not part of the public API."
  (:require [clojure.java.io :as io]
            [omkamra.nsdb :as nsdb]
            [omkamra.nsdb.backend :as backend]
            [omkamra.nsdb.sqlite :as sqlite]))

(defn temp-path
  "Return a path for a temporary SQLite database that does not exist yet."
  []
  (let [file (java.io.File/createTempFile "nsdb-test" ".db")]
    (.delete file)
    (.getPath file)))

(defn delete-db!
  "Delete a temporary SQLite database and its WAL sidecar files."
  [path]
  (doseq [suffix ["" "-wal" "-shm"]]
    (let [file (io/file (str path suffix))]
      (when (.exists file)
        (.delete file)))))

(defn call-with-temp-backend
  "Open a temporary SQLite backend, call `f` with it, then clean up."
  [f]
  (let [path (temp-path)
        backend (sqlite/open-backend path)]
    (try
      (f backend)
      (finally
        (try (backend/close-backend backend)
             (catch Throwable _))
        (delete-db! path)))))

(defn call-with-temp-space
  "Open a temporary SQLite-backed space, call `f` with it, then clean up."
  [f]
  (call-with-temp-backend
   (fn [backend]
     (f (nsdb/create-space backend)))))
