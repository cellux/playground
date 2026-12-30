(ns omkamra.xmp.formats.real-modules-test
  "An optional smoke check over real modules.

  Synthetic fixtures test what a format *says*; real modules test what trackers
  actually *wrote*, and the two are not the same file. This walks the gitignored
  `test-modules/` directory (modules are not committed) and parses every module
  it finds, asserting each becomes a well-formed module. With no such directory
  the check reports that and asserts nothing else, so a checkout without modules
  is not a failure.

  To fetch some, `curl` from `https://modland.com/pub/modules/<Format>/<Author>/`
  (see the DIARY); they are ignored by git precisely so this can be ad hoc."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [omkamra.xmp.formats.it :as it]
            [omkamra.xmp.formats.mod :as mod]
            [omkamra.xmp.formats.s3m :as s3m]
            [omkamra.xmp.formats.xm :as xm]
            [omkamra.xmp.module :as module]
            [omkamra.xmp.pack :as pack]
            [omkamra.xmp.scan :as scan]))

(def ^:private module-extensions
  "The extensions the player claims, so the check reads modules and not a scratch
  file someone left beside them."
  #{"mod" "s3m" "xm" "it"})

(defn- real-module-files
  "Every module directly under `test-modules/`, or an empty seq."
  []
  (let [directory (io/file "test-modules")]
    (if (.isDirectory directory)
      (sort-by (fn [file] (.getName ^java.io.File file))
               (filter (fn [file]
                         (and (.isFile ^java.io.File file)
                              (contains? module-extensions
                                         (str/lower-case
                                          (or (second (re-find #"\.([^.]+)$" (.getName ^java.io.File file)))
                                              "")))))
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

(defn- parse-any
  "Parse `buffer` with whichever parser recognizes it."
  [buffer]
  (cond
    (it/probe buffer) (it/parse buffer)
    (xm/probe buffer) (xm/parse buffer)
    (s3m/probe buffer) (s3m/parse buffer)
    (mod/probe buffer) (mod/parse buffer)
    :else (throw (ex-info "no parser recognizes this file"
                          {:xmp/error :unsupported-format
                           :size (count buffer)}))))

(def ^:private documented-features
  "The capabilities a real module may legitimately ask for and not get. A module
  that is *refused* for any other reason fails the check, so a new refusal cannot
  hide here — which is the point: a refusal must be a decision, not an accident."
  #{:adpcm-sample :vorbis-sample :xm-version-102 :it-version-1xx})

(defn- parse-file
  "`[module]` or `[nil error]` — the outcome of parsing one file."
  [file]
  (try
    [(parse-any (read-bytes file)) nil]
    (catch Exception e
      [nil (let [data (ex-data e)]
             (if (= :unsupported-feature (:xmp/error data))
               (:feature data)
               (or (:xmp/error data) :exception)))])))

(deftest real-modules-parse
  (let [files (real-module-files)]
    (if (empty? files)
      (is (empty? (real-module-files))
          "no test-modules/ directory: real-module smoke check skipped")
      (doseq [file files]
        (testing (.getName ^java.io.File file)
          (let [[module error] (parse-file file)]
            (if module
              (do
                (is (module/valid? module))
                (is (pos? (count (:patterns module))))
                (is (every? (fn [pattern] (<= 1 (:rows pattern) 256)) (:patterns module)))
                (is (<= 1 (count (:orders module)))))
              (is (contains? documented-features error)
                  (str "a refusal this player does not document: " error)))))))))

(deftest a-scanned-real-module-produces-a-program-a-player-can-follow
  ;; The scan resolves a module's control flow into a program; whatever the
  ;; module does with loops and jumps, the result has to be something a player
  ;; can follow — every step in range, every step reachable from the first, and
  ;; the last one closing the cycle where the module loops.
  ;;
  ;; This asserts the *shape* of that, not the durations: a duration can only be
  ;; checked against `libxmp` itself, which a checkout does not have (the DIARY
  ;; records how, and what it caught the one time it was run).
  (let [files (real-module-files)]
    (if (empty? files)
      (is (empty? (real-module-files))
          "no test-modules/ directory: real-module scan check skipped")
      (doseq [file files]
        (testing (.getName ^java.io.File file)
          (let [[module _error] (parse-file file)]
            (when module
              (let [result (scan/scan (pack/pack module))
                    program (:program result)
                    count-steps (count program)]
                (is (pos? (long (:duration-ms result)))
                    "a module that plays has a duration")
                (is (seq program) "and somewhere to start")
                (is (every? (fn [[order row next]]
                              (and (<= 0 (long order) 255)
                                   (>= (long row) 0)
                                   (>= (long next) -1)
                                   (< (long next) count-steps)))
                            program)
                    "every step names a position and an in-range successor")
                ;; Following the program has to visit every step exactly once,
                ;; which it can only do if the scan recorded each visit it made.
                (let [visited (loop [index 0 seen #{} path []]
                                (if (or (neg? (long index)) (contains? seen index))
                                  path
                                  (recur (long (nth (nth program index) 2))
                                         (conj seen index)
                                         (conj path index))))]
                  (is (= count-steps (count visited))
                      "the program follows from step 0 through every step once"))
                (when (= :loop (:stopped result))
                  (let [target (nth (peek program) 2)]
                    (is (= [(:order (:loop result)) (:row (:loop result))]
                           [(nth (nth program target) 0) (nth (nth program target) 1)])
                        "the cycle closes at the loop point")))))))))))
