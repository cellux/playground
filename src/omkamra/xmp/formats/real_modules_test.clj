(ns omkamra.xmp.formats.real-modules-test
  "An optional smoke check over real modules.

  Synthetic fixtures test what the format *says*; real modules test what
  trackers actually *wrote*, and the two are not the same file. This walks the
  gitignored `test-modules/` directory (modules are not committed) and parses
  every file it finds, asserting each becomes a well-formed module. With no such
  directory the check reports that and asserts nothing else, so a checkout
  without modules is not a failure."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [omkamra.xmp.formats.mod :as mod]
            [omkamra.xmp.module :as module]))

(defn- real-module-files
  "Every regular file directly under `test-modules/`, or an empty seq."
  []
  (let [directory (io/file "test-modules")]
    (if (.isDirectory directory)
      (sort-by (fn [file] (.getName ^java.io.File file))
               (filter (fn [file] (.isFile ^java.io.File file))
                       (.listFiles directory)))
      [])))

(defn- read-bytes
  [file]
  (let [file ^java.io.File file
        length (.length file)
        buffer (byte-array length)]
    (with-open [stream (java.io.FileInputStream. file)]
      (loop [offset 0]
        (when (< offset length)
          (let [read (.read stream buffer offset (- length offset))]
            (when (pos? read) (recur (+ offset read)))))))
    buffer))

(deftest real-modules-parse
  (let [files (real-module-files)]
    (if (empty? files)
      (is (empty? (real-module-files))
          "no test-modules/ directory: real-module smoke check skipped")
      (doseq [file files]
        (testing (.getName ^java.io.File file)
          (let [module (mod/parse (read-bytes file))]
            (is (module/valid? module))
            (is (pos? (count (:patterns module))))
            (is (every? (fn [pattern] (= 64 (:rows pattern))) (:patterns module)))
            (is (<= 1 (count (:orders module))))))))))
