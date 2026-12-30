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
                (is (<= 1 (count (:orders module))))
                ;; The pitch base is a loader fact (D23), and `libxmp` reports
                ;; every one of these modules as PAL or NTSC and nothing else
                ;; (the `mode` probe in the DIARY prints its own `c4rate`).
                (is (contains? #{module/pal-c4-rate module/ntsc-c4-rate}
                               (:c4-rate module))
                    "a pitch base no tracker uses")
                (when-not (contains? #{:mod :flt :st} (:format module))
                  (is (= module/ntsc-c4-rate (:c4-rate module))
                      "every PC tracker's format plays NTSC"))
                ;; The rate a sample plays at is the sample's own (`c5spd`),
                ;; not the module's `:c4-rate`: a loader fills it in when the
                ;; sample is allocated. A MOD-family loader adjusts the module's
                ;; rate only afterwards, so those samples stay PAL; a PC
                ;; tracker's loader sets its rate before reading samples, so
                ;; theirs is the module's. Both halves are what the `mode` probe
                ;; in the DIARY prints for these files.
                ;;
                ;; A per-sample speed a PC format *does* state — S3M's `c2spd`
                ;; and IT's `C5Speed` — is not this rate: `libxmp` turns it into
                ;; the subinstrument's transpose and finetune, and the sample
                ;; plays at C-4's PC rate like everything else. Storing it here
                ;; as well would transpose the note *and* play the sample fast.
                (testing "every sample plays at the rate the loader gave it"
                  (let [rates (distinct (mapv :c2spd (:samples module)))]
                    (if (contains? #{:mod :flt :st} (:format module))
                      (is (= #{module/pal-c4-rate} (set rates))
                          "a MOD-family sample is PAL whatever the module reports")
                      (when (contains? #{:s3m :xm :it} (:format module))
                        (is (= #{(:c4-rate module)} (set rates))
                            "a PC tracker's sample plays at the module's rate")))))
                (when (contains? #{:mod :flt :st} (:format module))
                  ;; `load_helpers.c`'s Amiga panning, which no MOD loader
                  ;; overrides — the probe in the DIARY prints libxmp's own.
                  (is (= (mapv (fn [channel] (* 0xff (mod (quot (+ channel 1) 2) 2)))
                               (range (:channels module)))
                         (mapv :pan (:channel-defaults module)))
                      "a MOD-family module is panned L R R L")))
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

(def ^:private loader-identification
  "What `libxmp` decided wrote each real MOD-family module, as
  `[type channels c4-rate period-type read-event-type quirk-mask flow-mask]` —
  captured with `.dev/xmp/ref/mode.c`, which reads the loader's own fields out of
  `struct context_data` (the DIARY records the command). `period-type` is 0 for
  Amiga and 1 for the MOD note range; the two masks are the words the probe
  prints.

  These six are the `:mod` and `:flt` files the sweep has; the `st-` modules are
  Soundtracker, whose *subtype* name (`Soundtracker IX`, `D.O.C Soundtracker
  2.0`) `st_load.c` chooses and this parser deliberately does not — a recorded
  gap, and the reason the type is compared only where the MOD loader chose it.

  The two `ft-` entries are why this is worth keeping. They are `6CHN`, and a
  parser that reads only the magic calls them ProTrackers: it gives them
  ProTracker's quirks and the MOD note range, where the reference gives them
  FastTracker's event reading, no quirks and a plain Amiga period.

  `ode2ptk.mod` is the other kind: its header details say FastTracker, and this
  parser said so too, but its **MD5 is in `libxmp`'s known-module table**, whose
  `XMP_MODE_PROTRACKER` entry replaces the loader's answer in the load epilogue
  (`XMP-T15`) — PAL, `QUIRK_PROTRACK`, Protracker event reading and the MOD note
  range, which is what the reference's player actually uses. It is the entry that
  made `quirks.cljc` exist."
  {"flt8-gidion.mod" ["Startrekker FLT8" 8 8287 0 0 0x00 0x00]
   "ft-bonus.mod" ["Fast Tracker 6CHN" 6 8363 0 1 0x00 0x00]
   "ft-castle.mod" ["Fast Tracker 6CHN" 6 8363 0 1 0x00 0x00]
   "ode2ptk.mod" ["Fast Tracker M.K." 4 8287 1 0 0x04 0x00]
   "pt-0men-groove.mod" ["Protracker M.K." 4 8287 1 0 0x04 0x00]
   "pt-gandalf-grace.mod" ["Protracker M.K." 4 8287 1 0 0x04 0x00]})

(defn- identification-facts
  [module]
  [(:type module)
   (:channels module)
   (:c4-rate module)
   (cond (contains? (:flags module) :linear-frequency) 2
         (contains? (:flags module) :amiga-mod-range) 1
         :else 0)
   (case (:read-event-type module) :mod 0 :ft2 1 :st3 2 :it 3 :med 4)
   (module/quirk-mask (:quirks module))
   (module/flow-mode-mask (:flow-mode module))])

(deftest a-real-module-is-identified-as-the-reference-identifies-it
  ;; The tracker a loader settles on is not decoration: it chooses the quirks,
  ;; the rate, the event reading, the period range and the flow mode. These
  ;; files are the only place the identification can be checked against a writer
  ;; nobody chose — a real tracker's output — so what `libxmp` reports for them
  ;; is recorded above rather than asserted from the format's name.
  (let [files (real-module-files)
        expected (filter (fn [file] (contains? loader-identification (.getName ^java.io.File file)))
                         files)]
    (if (empty? files)
      (is (empty? files) "no test-modules/ directory: real-module identification check skipped")
      (do
        (is (seq expected) "no identified module is present to check")
        (doseq [file expected]
          (testing (.getName ^java.io.File file)
            (let [[module _error] (parse-file file)]
              (is (some? module) "a module the reference loads")
              (when module
                (is (= (get loader-identification (.getName ^java.io.File file))
                       (identification-facts module)))))))))))
