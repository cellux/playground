(ns omkamra.xmp.scan-test
  "The pre-scanner, and the program it produces.

  As with `flow_test`, the expected numbers here are not derived from this
  implementation: they are what `libxmp` itself says about the same bytes. A
  fixture is written to a file, `xmp_load_module` is asked for the sequence's
  duration, and the module is played to record the (position, row) it actually
  visits — which is what a *player* does with the control flow the scan resolves.
  Rebuilding that reference is in the DIARY; it is what caught two real defects,
  one in this scanner and one in the Impulse Tracker parser behind it.

  **Every fixture here is one `libxmp` loads**, which is the whole point of
  them: a fixture our own reader accepts proves very little, and the reference
  cannot be asked about bytes it refuses. `fixtures_test` holds the file-level
  rules the loaders impose, since those are what a fixture has to satisfy.

  What is *not* committable is the strongest check — the same comparison over the
  real modules in the gitignored `test-modules/`. That is what `real_modules_test`
  does for the shape of a scan, and the DIARY records running it against the
  reference by hand: 24 of 24 durations and 24 of 24 walks identical."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.xmp.formats.it :as it]
            [omkamra.xmp.formats.mod :as mod]
            [omkamra.xmp.formats.s3m :as s3m]
            [omkamra.xmp.formats.xm :as xm]
            [omkamra.xmp.module :as module]
            [omkamra.xmp.pack :as pack]
            [omkamra.xmp.scan :as scan]
            [omkamra.xmp.tests.fixtures :as fx]))

;; ---------------------------------------------------------------------------
;; Helpers and fixtures
;; ---------------------------------------------------------------------------

(defn- scan-bytes
  "Scan the module `bytes` are a file of, whichever of our four formats it is."
  [bytes]
  (let [buffer (byte-array (map unchecked-byte bytes))
        module (cond (it/probe buffer) (it/parse buffer)
                     (xm/probe buffer) (xm/parse buffer)
                     (s3m/probe buffer) (s3m/parse buffer)
                     :else (mod/parse buffer))]
    (scan/scan (pack/pack module))))

(def ^:private empty-rows (vec (repeat 64 [])))

(defn- with-row [rows row cells] (assoc rows row cells))

(defn- it-rows
  "64 IT rows whose first `cells-count` rows carry the given cells — an IT
  pattern declares its own row count, where an S3M pattern is always 64."
  [& rows]
  (into (vec rows) (repeat (- 64 (count rows)) [])))

;; Each of these is a file the reference was asked about. `:duration` is
;; `xmp_module_info.seq_data[0].duration`; `:steps` is the (position, row) the
;; player visits in one pass, and the walk's last entry is where it restarted.

(def ^:private plain-mod
  ;; Three orders of empty ProTracker rows: 192 rows at speed 6 and 125 bpm.
  {:bytes (fx/mod-file {:magic "M.K." :orders [0 1 2] :len 3
                        :patterns [empty-rows empty-rows empty-rows]})
   :duration 23040
   :steps 192})

(def ^:private jump-mod
  ;; `B01` on order 0's first row: order 0's other 63 rows are never played.
  {:bytes (fx/mod-file {:magic "M.K." :orders [0 1] :len 2
                        :patterns [(with-row empty-rows 0 [{:fxt 0x0b :fxp 1}])
                                   empty-rows]})
   :duration 7800
   :steps 65
   :first-steps [[0 0] [1 0] [1 1]]
   :last-steps [[1 62] [1 63]]})

(def ^:private break-mod
  ;; `D32` on order 0's first row: order 1 starts at row 32.
  {:bytes (fx/mod-file {:magic "M.K." :orders [0 1] :len 2
                        :patterns [(with-row empty-rows 0 [{:fxt 0x0d :fxp 0x32}])
                                   empty-rows]})
   :duration 3960
   :steps 33
   :first-steps [[0 0] [1 32] [1 33]]})

(def ^:private loop-mod
  ;; `E60` at row 0 and `E61` at row 3: rows 0–3 play twice.
  {:bytes (fx/mod-file {:magic "M.K." :orders [0] :len 1
                        :patterns [(-> empty-rows
                                       (with-row 0 [{:fxt 0x0e :fxp 0x60}])
                                       (with-row 3 [{:fxt 0x0e :fxp 0x61}]))]})
   :duration 8160
   :steps 68
   :first-steps [[0 0] [0 1] [0 2] [0 3] [0 0]]})

(def ^:private two-order-mod
  ;; A break on the last row of the last order, back into the middle of order 0.
  {:bytes (fx/mod-file {:magic "M.K." :orders [0 1] :len 2
                        :patterns [empty-rows
                                   (with-row empty-rows 63 [{:fxt 0x0d :fxp 0x10}])]})
   :duration 15360
   :steps 128
   :loop [0 10]})

(def ^:private tempo-s3m
  ;; `T96` on the first row of an S3M: 128 rows at 6 ticks and 150 bpm.
  {:bytes (fx/s3m-file {:orders [0 1]
                        :patterns [[[{:channel 0 :fxt 0x14 :fxp 150}]] []]
                        :instruments []})
   :duration 12800
   :steps 128})

(def ^:private tempo-it
  ;; `A04` on row 0 and `T50` on row 1 of an IT: 128 rows at two tempos.
  {:bytes (fx/it-file {:orders [0 1]
                       :patterns [(it-rows [{:channel 0 :fxt 0x01 :fxp 4}]
                                           [{:channel 0 :fxt 0x14 :fxp 0x50}])
                                  (it-rows [])]})
   :duration 15955
   :steps 128})

(defn- program-steps
  "The (order, row) a player following `result`'s program would visit, in order.
  A program is a cycle — its last step points back at the step the module
  returns to — so the walk stops where it repeats a *step*, not a position."
  [result]
  (let [program (:program result)]
    (loop [index 0
           seen #{}
           visited []]
      (if (or (neg? (long index))
              (>= (long index) (count program))
              (contains? seen index))
        visited
        (let [[order row next] (nth program index)]
          (recur (long next) (conj seen index) (conj visited [order row])))))))

;; ---------------------------------------------------------------------------
;; Against the reference
;; ---------------------------------------------------------------------------

;; Every one of these numbers is `xmp_module_info.seq_data[0].duration` for the
;; same bytes, and every `:steps` count is the (position, row) the player visits.

(deftest every-fixture-has-the-reference-duration
  (doseq [[label fixture] {"plain-mod" plain-mod "jump-mod" jump-mod
                           "break-mod" break-mod "loop-mod" loop-mod
                           "two-order-mod" two-order-mod "tempo-s3m" tempo-s3m
                           "tempo-it" tempo-it}]
    (testing label
      (is (= (:duration fixture) (long (:duration-ms (scan-bytes (:bytes fixture)))))))))

(deftest a-program-is-the-walk-the-reference-took
  ;; The reference plays the module and reports every (position, row) it reaches;
  ;; following the program's `:next` chain must visit exactly the same ones.
  (doseq [[label fixture] {"plain-mod" plain-mod "jump-mod" jump-mod
                           "break-mod" break-mod "loop-mod" loop-mod
                           "two-order-mod" two-order-mod "tempo-s3m" tempo-s3m
                           "tempo-it" tempo-it}]
    (testing label
      (let [result (scan-bytes (:bytes fixture))
            steps (program-steps result)]
        (is (= (:steps fixture) (count (:program result)))
            "one step per row the walk played")
        (is (= (count (:program result)) (count steps))
            "and the chain visits each of them once")
        (when-let [first-steps (:first-steps fixture)]
          (is (= first-steps (vec (take (count first-steps) steps)))))
        (when-let [last-steps (:last-steps fixture)]
          (is (= last-steps (vec (take-last (count last-steps) steps)))))))))

(deftest the-last-step-returns-to-where-the-reference-restarted
  ;; The reference's walk ends one row *after* our program does: the row it
  ;; restarted the module at, which a player reaches by following the flow, and
  ;; which the program states instead — as the last step's `:next`.
  (doseq [[label fixture] {"plain-mod" plain-mod "jump-mod" jump-mod
                           "break-mod" break-mod "loop-mod" loop-mod
                           "two-order-mod" two-order-mod "tempo-s3m" tempo-s3m}]
    (testing label
      (let [result (scan-bytes (:bytes fixture))
            program (:program result)
            [_order _row next] (peek program)
            [target-order target-row] (nth program next)]
        (is (= :loop (:stopped result)))
        (is (>= (long next) 0) "the program does not simply end")
        (is (= [target-order target-row]
               [(:order (:loop result)) (:row (:loop result))])
            "the step it points at is the loop point")))))

;; ---------------------------------------------------------------------------
;; What the reference means, named
;; ---------------------------------------------------------------------------

(defn- model-scan
  "Scan a module built from the model rather than from a file, for the cases a
  parser refuses to build (a file with nothing to play is corrupt to a parser
  and merely empty to a scanner)."
  [fields]
  (scan/scan (pack/pack (module/module fields))))

(deftest a-module-with-nothing-to-play-has-no-duration-and-no-program
  (doseq [[label module] {"an order list of one end marker"
                          {:format :it :channels 1 :orders [module/order-end]
                           :quirks #{:marker} :patterns [{:rows 64 :tracks [[]]}]}
                          "no orders at all"
                          {:format :mod :channels 1 :orders []
                           :patterns [{:rows 64 :tracks [[]]}]}
                          "an order naming a pattern the file does not have"
                          {:format :mod :channels 1 :orders [3]
                           :patterns [{:rows 64 :tracks [[]]}]}}]
    (testing label
      (let [result (model-scan module)]
        (is (zero? (:duration-ms result)) "0 rather than a NaN the seek bar would divide by")
        (is (= :no-content (:stopped result)))
        (is (nil? (:loop result)))
        (is (empty? (:program result)) "and nothing to follow")
        (is (zero? (scan/duration-frames result 48000)))))))

(deftest an-end-marker-ends-the-sequence-only-where-the-file-says-so
  ;; `:marker` is a quirk, and the scan reads it: an order of `0xff` in a file
  ;; that has markers *ends the sequence* (a player answers by restarting the
  ;; module), and in a file that does not it is merely an order naming a pattern
  ;; that is not there, so the scan skips it and plays on.
  (let [orders [0 module/order-end 1]
        module (fn [quirks]
                 (model-scan {:format :it :channels 1 :orders orders :quirks quirks
                              :patterns [{:rows 4 :tracks [[]]}
                                         {:rows 4 :tracks [[]]}]}))
        marked (module #{:marker})
        unmarked (module #{})]
    (is (nil? (nth (:orders marked) 2)) "with markers, order 2 is never reached")
    (is (= :loop (:stopped marked)))
    (is (= {:order 0 :row 0} (select-keys (:loop marked) [:order :row])))
    (is (some? (nth (:orders unmarked) 2)) "without them it is played")
    (is (= 8 (count (:program unmarked))) "two patterns of four rows")))

(deftest a-pattern-that-loops-within-itself-is-cut-off
  ;; `scan.c`'s guard on rows scanned within one order, for a pattern that loops
  ;; within itself. `E6x` repeats at most fifteen times and a pattern holds at
  ;; most 256 rows, so it takes a 256-row pattern looping to reach it — sixteen
  ;; passes of 256 rows against a limit of 1024.
  ;;
  ;; A player would keep going, and `libxmp`'s does: the guard is the scan's, for
  ;; a module no tracker would call well formed. So the program ends here and
  ;; `:stopped` says so, rather than a caller discovering a program that simply
  ;; stops.
  (let [rows (-> (vec (repeat 256 []))
                 ;; `SB0` sets the target, `SBF` repeats it fifteen times —
                 ;; Impulse Tracker spells the extended effect `S`, where
                 ;; ProTracker's is `E`.
                 (with-row 0 [{:channel 0 :fxt 0x13 :fxp 0xb0}])
                 (with-row 255 [{:channel 0 :fxt 0x13 :fxp 0xbf}]))
        result (scan-bytes (fx/it-file {:orders [0] :patterns [rows]}))]
    (is (= :row-limit (:stopped result)))
    (is (> (count (:program result)) 1024) "four passes of 256 rows")
    (is (= -1 (nth (peek (:program result)) 2))
        "and it simply ends, because the scan could not say where to go")))

(deftest only-the-first-visit-records-an-order-checkpoint
  ;; An order can be played more than once (a loop, a backward jump); `libxmp`
  ;; records it once, where it was first reached, and leaves the times of orders
  ;; it never reached unset — which is what a seek bar has to know.
  (let [result (model-scan {:format :mod :channels 1
                            :orders [0 1 2]
                            :patterns [{:rows 4 :tracks [[(module/event {:fxt 0x0b :fxp 2})]]}
                                       {:rows 4 :tracks [[]]}
                                       {:rows 4 :tracks [[]]}]})]
    (is (nil? (nth (:orders result) 1)) "order 1 is jumped over")
    (is (some? (nth (:orders result) 0)))
    (is (some? (nth (:orders result) 2)))
    (is (= 0 (:start-row (nth (:orders result) 0))))
    (is (< (long (:time-ms (nth (:orders result) 0)))
           (long (:time-ms (nth (:orders result) 2))))
        "and the times run in the order they are reached")))

(deftest a-speed-and-a-tempo-change-what-a-row-costs
  ;; A row costs `speed` ticks and a tick costs `2500 / bpm` milliseconds.
  (let [result (scan-bytes (:bytes tempo-it))
        [order-0 order-1] (:orders result)]
    ;; Row 0 sets the speed to 4; row 1 sets the tempo to 80 bpm. `scan.c`
    ;; credits the rows counted so far at the speed in hand *now* — so row 0 is
    ;; charged 4 frames at 125 bpm (80 ms) rather than the 6 it was played at,
    ;; which is the one place this arithmetic is not the obvious one. The total
    ;; is the reference's (`every-fixture-has-the-reference-duration`), so this
    ;; is not a restatement of the implementation: it is where the number in the
    ;; duration comes from.
    (is (zero? (long (:time-ms order-0))) "order 0 starts at nothing")
    (is (= 7955 (long (:time-ms order-1)))
        "64 rows: 80 ms for the first, then 63 x 4 x 31.25")
    (is (= 8000 (- (long (:duration-ms result)) (long (:time-ms order-1))))
        "and a clean 64 rows at speed 4 and 80 bpm for the second order")
    (is (= 4 (:speed order-1)) "the checkpoints record the speed in force")
    (is (= 80 (:bpm order-1)))))

(deftest a-duration-becomes-frames-only-when-a-rate-is-known
  (let [result (scan-bytes (:bytes plain-mod))]
    (is (= 23040 (long (:duration-ms result))))
    (is (= 1105920 (scan/duration-frames result 48000)))
    (is (= 552960 (scan/duration-frames result 24000)))))
