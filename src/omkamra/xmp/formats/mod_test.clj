(ns omkamra.xmp.formats.mod-test
  "Tests for the MOD-family parser: ProTracker/Noisetracker, the Startrekker
  `FLT4`/`FLT8` variant (including its paired patterns and halved order table),
  and the magic-less 15-sample Soundtracker, plus the refusals that keep a
  corrupt or unrelated file out."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.xmp.formats.mod :as mod]
            [omkamra.xmp.module :as module]
            [omkamra.xmp.tests.fixtures :as fx]))

(defn- empty-rows []
  (vec (repeat 64 [])))

(defn- mod-fixture
  "A two-pattern, two-sample ProTracker module."
  []
  (fx/mod-file
   {:magic "M.K." :title "hello" :orders [0 1] :len 2
    :patterns [(assoc (empty-rows)
                      0 [{:period 856 :ins 1}
                         {:period 428 :ins 2}
                         {}
                         {:fxt 0x0c :fxp 0x40}]
                      1 [{:period 113 :ins 1}])
               (assoc (empty-rows) 0 [{:fxt 0x0f :fxp 0x03}])]
    :samples [{:name "a" :data [1 -1 2 -2] :volume 64 :loop-start 0 :loop-size 2}
              {:name "b" :data [-128 127] :volume 32}]}))

(deftest a-protracker-module-parses
  (let [module (mod/parse (mod-fixture))]
    (is (= :mod (:format module)))
    (is (= "hello" (:name module)))
    (is (= 4 (:channels module)))
    (is (= [0 1] (:orders module)) "the order table is the song length's worth")
    (is (= 2 (count (:patterns module))))
    (is (= 31 (count (:samples module))))
    (is (module/valid? module))))

(deftest track-events-decode-through-the-period-table
  (let [module (mod/parse (mod-fixture))]
    (is (= (module/event {:note 49 :ins 1})
           (get-in module [:patterns 0 :tracks 0 0]))
        "period 856 is C-1, note 49")
    (is (= (module/event {:note 61 :ins 2})
           (get-in module [:patterns 0 :tracks 1 0]))
        "period 428 is C-2, note 61")
    (is (= (module/event {:note 84 :ins 1})
           (get-in module [:patterns 0 :tracks 0 1]))
        "period 113 is the top of the ProTracker range, note 84")
    (is (= (module/event {:fxt 0x0c :fxp 0x40})
           (get-in module [:patterns 0 :tracks 3 0]))
        "a set-volume effect survives")
    (is (= (module/event {:fxt 0x0f :fxp 0x03})
           (get-in module [:patterns 1 :tracks 0 0]))
        "a set-speed effect survives")
    (is (= module/no-event (get-in module [:patterns 0 :tracks 2 0]))
        "an empty row is the empty event")))

(deftest a-zero-parameter-effect-continues-as-protracker-means-it
  ;; `mod_load.c`'s `libxmp_disable_continue_fx`: effect 5 with no parameter is
  ;; a tone portamento, effects 1/2/A vanish, and Ea0/Eb0 are dropped.
  (let [module (mod/parse (fx/mod-file
                           {:magic "M.K." :orders [0] :len 1
                            :patterns [(assoc (empty-rows)
                                              0 [{:fxt 0x05 :fxp 0}
                                                 {:fxt 0x01 :fxp 0}
                                                 {:fxt 0x0a :fxp 0}
                                                 {:fxt 0x0e :fxp 0xa0}])]}))
        field (fn [channel field]
                (nth (get-in module [:patterns 0 :tracks channel 0])
                     (module/field-index module/event-fields field)))]
    (is (= 0x03 (field 0 :fxt)) "effect 5 with no parameter is a tone portamento")
    (is (zero? (field 0 :fxp)))
    (is (zero? (field 1 :fxt)) "effect 1 with no parameter vanishes")
    (is (zero? (field 2 :fxt)) "effect A with no parameter vanishes")
    (is (zero? (field 3 :fxt)))
    (is (zero? (field 3 :fxp)) "Ea0 is dropped")))

(deftest samples-are-signed-and-loops-are-published
  (let [module (mod/parse (mod-fixture))
        first-sample (nth (:samples module) 0)
        second-sample (nth (:samples module) 1)]
    (is (= 4 (:length first-sample)))
    (is (= [256 -256 512 -512] (mapv long (:data first-sample)))
        "signed 8-bit scaled to signed 16-bit")
    (is (= 0 (:loop-start first-sample)))
    (is (= 4 (:loop-end first-sample)))
    (is (= #{:loop} (:flags first-sample)))
    (is (= 2 (:length second-sample)))
    (is (= #{} (:flags second-sample)))
    (testing "the header's volume is the instrument's, which is where the engine reads it"
      (is (= [64 32] (mapv (comp :volume first :subinstruments)
                           (take 2 (:instruments module))))))))

(deftest a-wide-magic-sets-the-channel-count
  (doseq [[magic channels] [["8CHN" 8] ["6CHN" 6] ["12CH" 12] ["M!K!" 4]]]
    (testing magic
      (let [pattern (assoc (empty-rows) 0 [{:period 856 :ins 1}])
            buffer (fx/mod-file {:magic magic :orders [0] :len 1
                                 :patterns [pattern]})
            module (mod/parse buffer)]
        (is (= channels (:channels module)))
        (is (= channels (count (get-in module [:patterns 0 :tracks]))))
        (is (= (module/event {:note 49 :ins 1})
               (get-in module [:patterns 0 :tracks 0 0])))))))

(deftest a-module-wider-than-four-channels-reads-events-fasttrackers-way
  ;; `mod_load.c` gives FastTracker's own writers FT2's event reading, and so
  ;; does a `mod_load.c` module wider than four channels whatever wrote it —
  ;; which is what tells a six-channel `M.K.` (Mod's Grave) from a four-channel
  ;; one. It is *not* the channel count alone: Startrekker's `FLT8` is not
  ;; `mod_load.c`'s to read at all, and `flt_load.c` chooses no reading for it.
  (let [parse-magic (fn [magic]
                      (mod/parse (fx/mod-file {:magic magic :orders [0] :len 1
                                               :patterns
                                               [(assoc (empty-rows)
                                                       0 [{:period 856 :ins 1}])]})))]
    (is (= :mod (:read-event-type (parse-magic "M.K."))))
    (is (= :mod (:read-event-type (parse-magic "FLT4"))))
    (is (= :mod (:read-event-type (parse-magic "FLT8")))
        "eight Startrekker channels, still Amiga")
    (is (= :ft2 (:read-event-type (parse-magic "6CHN"))))
    (is (= :ft2 (:read-event-type (parse-magic "4CHN")))
        "a narrow magic of FastTracker's own is still FastTracker's reading")
    (doseq [magic ["M.K." "FLT8" "6CHN"]]
      (is (= module/flow-generic (:flow-mode (parse-magic magic)))
          "no MOD variant this parser reads selects a flow mode"))))

(deftest an-flt8-order-table-counts-paired-blocks
  ;; A real pattern is two 4-channel blocks, and the order table counts blocks,
  ;; so `order 2` is pattern 1. The parser rewrites the table and reads the
  ;; second block into channels 4–7.
  (let [pattern-0 (assoc (empty-rows)
                         0 [{:period 856 :ins 1} {} {} {} {:period 428 :ins 2}])
        pattern-1 (assoc (empty-rows) 0 [{:period 762 :ins 3}])
        module (mod/parse (fx/mod-file {:magic "FLT8"
                                        :orders (fx/flt8-orders [0 1])
                                        :len 2
                                        :patterns [pattern-0 pattern-1]}))]
    (is (= :flt (:format module)))
    (is (= 8 (:channels module)))
    (is (= [0 1] (:orders module)) "the block numbers were halved")
    (is (= 2 (count (:patterns module))))
    (is (= (module/event {:note 49 :ins 1})
           (get-in module [:patterns 0 :tracks 0 0]))
        "channel 0 comes from the first block")
    (is (= (module/event {:note 61 :ins 2})
           (get-in module [:patterns 0 :tracks 4 0]))
        "channel 4 comes from the second block")
    (is (= (module/event {:note 51 :ins 3})
           (get-in module [:patterns 1 :tracks 0 0]))
        "pattern 1 starts at block 2 (period 762 is note 51)")))

(deftest an-flt4-module-parses-as-four-channels
  (let [module (mod/parse (fx/mod-file {:magic "FLT4" :orders [0] :len 1
                                        :patterns [(assoc (empty-rows)
                                                          0 [{:period 856 :ins 1}])]}))]
    (is (= :flt (:format module)))
    (is (= 4 (:channels module)))))

(deftest a-soundtracker-module-parses-without-a-magic
  ;; The Soundtracker sample's bytes before its loop are skipped, so a sample is
  ;; its looped part.
  (let [module (mod/parse (fx/st-file
                           {:title "st" :len 2 :orders [0 1]
                            :patterns [(assoc (empty-rows) 0 [{:period 856 :ins 1}])
                                       (assoc (empty-rows) 0 [{:period 762 :ins 1}])]
                            :samples [{:name "s" :data [1 2 3 4 5 6 7 8]
                                       :volume 64 :loop-start 2 :loop-size 2}]}))]
    (is (= :st (:format module)))
    (is (= 4 (:channels module)))
    (is (= [0 1] (:orders module)))
    (is (= 2 (count (:patterns module))))
    (is (= (module/event {:note 49 :ins 1})
           (get-in module [:patterns 0 :tracks 0 0])))
    (let [sample (nth (:samples module) 0)]
      (is (= 6 (:length sample)) "eight bytes minus the two before the loop")
      (is (= [768 1024 1280 1536 1792 2048] (mapv long (:data sample)))
          "the looped part, signed")
      (is (= 0 (:loop-start sample)))
      (is (= 4 (:loop-end sample)))
      (is (= #{:loop} (:flags sample))))
    (is (= :mod (:read-event-type module))
        "Soundtracker is the original four-channel case")
    (is (= module/flow-generic (:flow-mode module)))))

(deftest the-period-to-note-table-is-fixed
  (is (= 0 (mod/period->note 0)))
  (is (= 49 (mod/period->note 856)))
  (is (= 50 (mod/period->note 808)))
  (is (= 61 (mod/period->note 428)))
  (is (= 84 (mod/period->note 113))))

(deftest the-pitch-base-follows-the-tracker-not-the-channel-count
  ;; `load_helpers.c` gives every module the Amiga PAL rate and `mod_load.c`
  ;; overrides it for the trackers that came from the PC. Every value below is
  ;; what `libxmp` reports for the same magic — the `mode` probe in the DIARY
  ;; prints its own `c4rate` — and the Startrekker case is the one the channel
  ;; count would get wrong, because `FLT8` has eight of them.
  (let [rate-of (fn [magic]
                  (:c4-rate (mod/parse (fx/mod-file {:magic magic :orders [0] :len 1
                                                     :patterns [(empty-rows)]}))))]
    (doseq [magic ["M.K." "M!K!" "N.T." "M&K!" "FLT4" "FLT8"]]
      (testing magic
        (is (= module/pal-c4-rate (rate-of magic)) "an Amiga tracker plays PAL")))
    (is (= module/ntsc-c4-rate (rate-of "6CHN")))
    (is (= module/ntsc-c4-rate (rate-of "12CH"))
        "FastTracker's wide magics are the `mod_load.c` case that gets NTSC")
    (testing "and a magic-less Soundtracker module is Amiga"
      (is (= module/pal-c4-rate
             (:c4-rate (mod/parse (fx/st-file {:len 1 :orders [0] :patterns [(empty-rows)]
                                               :samples [{:data [1 2 3 4 5 6 7 8]}]}))))))))

(deftest a-mod-family-sample-plays-at-the-rate-the-loader-had
  ;; The module's `:c4-rate` is what the loader *reports*; what the mixer plays
  ;; a sample at is the sample's own rate, and `mod_load.c` sets a MOD-family
  ;; module's `m->c4rate` only at the very end of the load — so a wide `xCHN`
  ;; module reports NTSC while every sample it holds plays PAL. Verified with
  ;; the `mode` probe (DIARY), which prints the module's rate and the samples'.
  (let [parse-of (fn [magic]
                   (mod/parse (fx/mod-file {:magic magic :orders [0] :len 1
                                            :patterns [(empty-rows)]
                                            :samples [{:data (vec (repeat 16 1))}]})))]
    (doseq [magic ["M.K." "FLT8" "6CHN" "12CH"]]
      (testing magic
        (let [module (parse-of magic)]
          (is (seq (:samples module)) "the fixture has a sample")
          (is (= [module/pal-c4-rate]
                 (distinct (mapv :c2spd (:samples module))))
              "whatever the module reports, its samples play at the PAL default"))))
    (testing "and the two rates are not the same fact for a PC tracker"
      (let [module (parse-of "6CHN")]
        (is (= module/ntsc-c4-rate (:c4-rate module)))
        (is (= module/pal-c4-rate (:c2spd (first (:samples module))))
            "the module is NTSC while its sample is not")))))

(deftest the-amiga-panning-is-the-module-s-own
  ;; `load_helpers.c` initialises every channel to the pattern `L R R L` and no
  ;; MOD loader overrides it, so it is a fact about the *file* — and one the
  ;; engine cannot infer, since an S3M or an XM of the same width is centred.
  ;; Verified channel for channel against `libxmp` with the `mode` probe.
  (let [pans-of (fn [magic]
                  (mapv :pan (:channel-defaults
                              (mod/parse (fx/mod-file {:magic magic :orders [0] :len 1
                                                       :patterns [(empty-rows)]})))))]
    (is (= [0 255 255 0] (pans-of "M.K.")))
    (is (= [0 255 255 0 0 255 255 0] (pans-of "FLT8")))
    (testing "and a magic-less Soundtracker module has it too"
      (is (= [0 255 255 0]
             (mapv :pan (:channel-defaults
                         (mod/parse (fx/st-file {:len 1 :orders [0]
                                                 :patterns [(empty-rows)]
                                                 :samples [{:data [1 2 3 4 5 6 7 8]}]})))))))))

(deftest probe-identifies-the-family
  (is (= :mod (mod/probe (mod-fixture))))
  (is (= :flt (mod/probe (fx/mod-file {:magic "FLT4" :orders [0] :len 1
                                       :patterns [(empty-rows)]}))))
  (is (= :st (mod/probe (fx/st-file {:len 1 :orders [0] :patterns [(empty-rows)]
                                     :samples [{:data [1 2 3 4 5 6 7 8]}]}))))
  (is (nil? (mod/probe (fx/->bytes (repeat 64 0x41)))) "ASCII is not a module"))

(deftest an-unrelated-file-is-refused
  (let [failure (try
                  (mod/parse (fx/->bytes (repeat 64 0x41)))
                  nil
                  (catch clojure.lang.ExceptionInfo e (ex-data e)))]
    (is (= :unsupported-format (:xmp/error failure)))))

(deftest a-truncated-module-is-refused
  ;; A valid magic, a valid header, and then no pattern data.
  ;;
  ;; It is refused as *unrecognized*, not as truncated: `mod_test` reads the
  ;; first pattern to tell a module from a file that merely has `M.K.` at 1080,
  ;; and a short read there means "not a MOD" (`/tmp/mode` reports `load -3` for
  ;; exactly this file), so the load never reaches the reader that would have
  ;; called the file truncated.
  (let [header (byte-array 1084)
        buffer (do (aset header 1080 (unchecked-byte (int \M)))
                   (aset header 1081 (unchecked-byte (int \.)))
                   (aset header 1082 (unchecked-byte (int \K)))
                   (aset header 1083 (unchecked-byte (int \.)))
                   header)
        failure (try
                  (mod/parse buffer)
                  nil
                  (catch clojure.lang.ExceptionInfo e (ex-data e)))]
    (is (= :unsupported-format (:xmp/error failure)))))

(deftest a-file-with-impossible-patterns-is-not-soundtracker
  ;; The header is plausible, but every event carries a period Soundtracker never
  ;; writes; the error budget is what tells a badly ripped module from a
  ;; different file.
  (let [bad-row (vec (repeat 4 {:period 999 :ins 1}))
        buffer (fx/st-file {:len 1 :orders [0]
                            :patterns [(vec (repeat 64 bad-row))]
                            :samples [{:data [1 2 3 4 5 6 7 8]}]})
        failure (try
                  (mod/parse buffer)
                  nil
                  (catch clojure.lang.ExceptionInfo e (ex-data e)))]
    (is (= :corrupt-pattern (:xmp/error failure)))))

;; ---------------------------------------------------------------------------
;; What wrote this file (D27, D28)
;; ---------------------------------------------------------------------------

(def ^:private detection-note-rows
  "A row that triggers all four channels: a note in range, so nothing about it
  counts against the file."
  (assoc (empty-rows) 0 [{:period 428 :ins 1} {:period 428 :ins 1}
                         {:period 428 :ins 1} {:period 428 :ins 1}]))

(def ^:private detection-looped-sample
  "One sample with a real loop, and thirty headers with empty ones — which is
  what a real module's unused samples look like, and what several of the loader's
  heuristics turn on."
  {:name "s" :data (vec (repeat 32 1)) :volume 64 :loop-start 0 :loop-size 16})

(defn- word-swapped
  "Every 16-bit word's bytes exchanged, which is how a Software Visions DMF
  module stores its header and first pattern."
  [bytes]
  (vec (mapcat (fn [index] [(nth bytes (inc index)) (nth bytes index)])
               (range 0 (count bytes) 2))))

(def ^:private detection-cases
  "What `mod_load.c` makes of eighteen files that differ only in the details it
  reads, with what `libxmp` reports for each — captured with
  `.dev/xmp/ref/mode.c` (the DIARY records the command), so every number here is
  the reference's, not this parser's.

  `:quirks` and `:flow` are the masks the probe prints, and `:period` its
  `period_type` (0 Amiga, 1 the MOD note range). The cases are chosen so that
  each branch of the loader's search is reached at least once, including the
  ones whose names are counter-intuitive: a `6CHN` is *Fast Tracker* to libxmp,
  because the search falls through to a clause that asks only how wide the
  module is, and an `M.K.` with an empty-loop sample is a ProTracker *clone*
  unless an `EFx` outvotes it."
  [{:name "an EFx-proven ProTracker"
    :why "the invert loop is the strongest ProTracker signature there is"
    :build #(fx/mod-file {:magic "M.K." :restart 0x7f :orders [0] :len 1
                          :patterns [(assoc detection-note-rows 1
                                            [{} {} {:fxt 0x0e :fxp 0xf0} {}])]
                          :samples [detection-looped-sample]})
    :expected {:type "Protracker M.K." :c4-rate 8287 :period 1 :read-event 0 :channels 4
               :quirks 0x04 :flow 0x00}}
   {:name "a ProTracker clone"
    :why "the restart byte says nothing and an instrument's loop is empty"
    :build #(fx/mod-file {:magic "M.K." :restart 0x7f :orders [0] :len 1
                          :patterns [detection-note-rows]
                          :samples [detection-looped-sample]})
    :expected {:type "Protracker clone M.K." :c4-rate 8287 :period 0 :read-event 0
               :channels 4 :quirks 0x00 :flow 0x00}}
   {:name "a Noisetracker that said so"
    :why "`N.T.` is a VBlank-only tracker, so its tempo parameter is a no-op"
    :build #(fx/mod-file {:magic "N.T." :orders [0] :len 1
                          :patterns [detection-note-rows]
                          :samples [detection-looped-sample]})
    :expected {:type "Noisetracker N.T." :c4-rate 8287 :period 1 :read-event 0
               :channels 4 :quirks 0x10000000 :flow 0x00}}
   {:name "a probably-Noisetracker"
    :why "0x78 is a restart only those two wrote, and ProTracker copies it"
    :build #(fx/mod-file {:magic "M.K." :restart 0x78 :orders [0] :len 1
                          :patterns [detection-note-rows]
                          :samples [detection-looped-sample]})
    :expected {:type "Noisetracker M.K." :c4-rate 8287 :period 1 :read-event 0
               :channels 4 :quirks 0x00 :flow 0x00}}
   {:name "a restart byte under 0x7f"
    :why "its samples' empty loops then fall through to the width clause"
    :build #(fx/mod-file {:magic "M.K." :restart 0x10 :orders [0] :len 1
                          :patterns [detection-note-rows]
                          :samples [detection-looped-sample]})
    :expected {:type "Fast Tracker M.K." :c4-rate 8363 :period 0 :read-event 1
               :channels 4 :quirks 0x00 :flow 0x00}}
   {:name "a restart that is a pattern number"
    :why "Soundtracker's habit — and the same fall-through"
    :build #(fx/mod-file {:magic "M.K." :restart 1 :orders [0] :len 1
                          :patterns [detection-note-rows]
                          :samples [detection-looped-sample]})
    :expected {:type "Fast Tracker M.K." :c4-rate 8363 :period 0 :read-event 1
               :channels 4 :quirks 0x00 :flow 0x00}}
   {:name "a wide module looping where it began"
    :why "0x7f with more than four channels is Scream Tracker 3's own habit"
    :build #(fx/mod-file {:magic "8CHN" :restart 0x7f :orders [0] :len 1
                          :patterns [detection-note-rows]
                          :samples [detection-looped-sample]})
    :expected {:type "Scream Tracker 8CHN" :c4-rate 8363 :period 0 :read-event 2
               :channels 8 :quirks 0x49000221 :flow 0x00}}
   {:name "a TakeTracker"
    :why "the signature names the writer, so the details are never asked"
    :build #(fx/mod-file {:magic "TDZ4" :orders [0] :len 1
                          :patterns [detection-note-rows]
                          :samples [detection-looped-sample]})
    :expected {:type "Take Tracker TDZ4" :c4-rate 8363 :period 0 :read-event 1
               :channels 4 :quirks 0x00 :flow 0x00}}
   {:name "an Octalyser"
    :why "the one signature that also selects a flow mode"
    :build #(fx/mod-file {:magic "CD81" :orders [0] :len 1
                          :patterns [detection-note-rows]
                          :samples [detection-looped-sample]})
    :expected {:type "Octalyser CD81" :c4-rate 8363 :period 0 :read-event 1
               :channels 8 :quirks 0x00 :flow 0x1f0b}}
   {:name "a Digital Tracker"
    :why "the other one, and the only 4-channel file here that keeps the Amiga range"
    :build #(fx/mod-file {:magic "FA04" :orders [0] :len 1
                          :patterns [detection-note-rows]
                          :samples [detection-looped-sample]})
    :expected {:type "Digital Tracker FA04" :c4-rate 8287 :period 1 :read-event 0
               :channels 4 :quirks 0x00 :flow 0x1e43}}
   {:name "a wide FastTracker signature"
    :why "two digits and `CH` is the width and the writer both"
    :build #(fx/mod-file {:magic "12CH" :orders [0] :len 1
                          :patterns [detection-note-rows]
                          :samples [detection-looped-sample]})
    :expected {:type "Fast Tracker 12CH" :c4-rate 8363 :period 0 :read-event 1
               :channels 12 :quirks 0x00 :flow 0x00}}
   {:name "a wide `6CHN`"
    :why "the details name no tracker, and the width clause names one anyway"
    :build #(fx/mod-file {:magic "6CHN" :orders [0] :len 1
                          :patterns [detection-note-rows]
                          :samples [detection-looped-sample]})
    :expected {:type "Fast Tracker 6CHN" :c4-rate 8363 :period 0 :read-event 1
               :channels 6 :quirks 0x00 :flow 0x00}}
   {:name "a note out of range"
    :why "no Amiga tracker writes one, so every Amiga verdict is withdrawn"
    :build #(fx/mod-file {:magic "M.K." :restart 0x7f :orders [0] :len 1
                          :patterns [(assoc detection-note-rows 2 [{:period 1000 :ins 1}])]
                          :samples [detection-looped-sample]})
    :expected {:type "Protracker clone M.K." :c4-rate 8287 :period 0 :read-event 0
               :channels 4 :quirks 0x00 :flow 0x00}}
   {:name "a tempo at the end of a long module"
    :why "eight orders, a tempo in the second-to-last: the add-silence trick"
    :build #(let [rows (assoc (empty-rows) 0 [{:period 428 :ins 1}])
                  tempo (assoc (empty-rows) 0 [{:fxt 0x0f :fxp 0x40}])]
              (fx/mod-file {:magic "M.K." :orders (vec (range 8)) :len 8
                            :patterns (conj (vec (repeat 7 rows)) tempo)
                            :samples [detection-looped-sample]}))
    :expected {:type "Fast Tracker M.K." :c4-rate 8363 :period 0 :read-event 1
               :channels 4 :quirks 0x10000000 :flow 0x00}}
   {:name "a speed and a tempo on one row"
    :why "that writer used both, so a suspected Noisetracker stops being one"
    :build #(fx/mod-file {:magic "M.K." :restart 0x78 :orders [0] :len 1
                          :patterns [(assoc detection-note-rows 3
                                            [{:fxt 0x0f :fxp 0x03} {:fxt 0x0f :fxp 0x40}])]
                          :samples [detection-looped-sample]})
    :expected {:type "Unknown tracker M.K." :c4-rate 8287 :period 0 :read-event 0
               :channels 4 :quirks 0x00 :flow 0x00}}
   {:name "Mod's Grave"
    :why "an eight-channel layout wearing an `M.K.` — only the size gives it away"
    :build #(let [bytes (vec (fx/mod-file {:magic "8CHN" :orders [0] :len 1
                                           :patterns [detection-note-rows]
                                           :samples [detection-looped-sample]}))]
              (byte-array (map unchecked-byte
                               (assoc bytes 1080 (int \M) 1081 (int \.)
                                      1082 (int \K) 1083 (int \.)))))
    :expected {:type "Mod's Grave" :c4-rate 8363 :period 0 :read-event 1
               :channels 8 :quirks 0x00 :flow 0x00}}
   {:name "FlexTrax"
    :why "a plain MOD with `FLEX` where its own effects begin"
    :build #(byte-array (map unchecked-byte
                             (into (vec (fx/mod-file {:magic "M.K." :orders [0] :len 1
                                                      :patterns [detection-note-rows]
                                                      :samples [detection-looped-sample]}))
                                   (map int "FLEX"))))
    :expected {:type "Flextrax M.K." :c4-rate 8287 :period 1 :read-event 0
               :channels 4 :quirks 0x00 :flow 0x00}}
   {:name "a Software Visions DMF"
    :why "the whole header and first pattern are word-swapped, the magic is not"
    :build #(let [bytes (vec (fx/mod-file {:magic "M.K." :orders [0] :len 1
                                           :patterns [detection-note-rows]
                                           :samples [detection-looped-sample]}))
                  flipped (into (word-swapped (subvec bytes 0 1084))
                                (into (word-swapped (subvec bytes 1084 2108))
                                      (subvec bytes 2108)))]
              (byte-array (map unchecked-byte
                               (assoc flipped 1080 (int \.) 1081 (int \M)
                                      1082 (int \.) 1083 (int \K)))))
    :expected {:type "Software Visions DMF" :c4-rate 8287 :period 1 :read-event 0
               :channels 4 :quirks 0x00 :flow 0x00}}])

(defn- detection-facts
  "The facts the reference probe prints, read out of a parsed module."
  [module]
  {:type (:type module)
   :c4-rate (:c4-rate module)
   :period (cond (contains? (:flags module) :linear-frequency) 2
                 (contains? (:flags module) :amiga-mod-range) 1
                 :else 0)
   :read-event (case (:read-event-type module) :mod 0 :ft2 1 :st3 2 :it 3 :med 4)
   :channels (:channels module)
   :quirks (module/quirk-mask (:quirks module))
   :flow (module/flow-mode-mask (:flow-mode module))})

(deftest the-loader-reads-which-tracker-wrote-a-mod-out-of-its-header
  ;; The magic alone is not the answer, and getting the answer wrong is audible:
  ;; it decides the quirks, the C-4 rate, how events are read, whether an Amiga
  ;; period is clamped to the MOD note range and two trackers' flow modes. Every
  ;; expectation below is what `libxmp` reports for the same bytes.
  (doseq [{:keys [name why build expected]} detection-cases]
    (testing name
      (let [buffer (build)
            module (mod/parse buffer)
            facts (detection-facts module)]
        (is (= expected facts) (str name " — " why))))))

(deftest a-protracker-sample-plays-out-its-tail-before-it-loops
  ;; `mod_load.c` passes `SAMPLE_FLAG_FULLREP` for a ProTracker-origin sample
  ;; whose loop starts at zero, and `sample.c` turns that into
  ;; `XMP_SAMPLE_LOOP_FULL`: play to the sample's end once, *then* loop. This is
  ;; the loader half — the flag — which is what a MOD's own bytes can decide; the
  ;; mixer honouring it is P13c2's.
  (let [sample {:name "s" :data (vec (repeat 64 1)) :volume 64 :loop-start 0 :loop-size 8}
        rows (assoc (empty-rows) 0 [{:period 428 :ins 1}])
        protracker (mod/parse
                    (fx/mod-file {:magic "M.K." :restart 0x7f :orders [0] :len 1
                                  :patterns [(assoc rows 1 [{} {} {:fxt 0x0e :fxp 0xf0} {}])]
                                  :samples [sample]}))
        clone (mod/parse
               (fx/mod-file {:magic "M.K." :restart 0x7f :orders [0] :len 1
                             :patterns [rows] :samples [sample]}))]
    (is (contains? (:flags (first (:samples protracker))) :loop-full)
        "a ProTracker sample whose loop is not the whole sample replays fully")
    (is (not (contains? (:flags (first (:samples clone))) :loop-full))
        "and a file the loader does not read as ProTracker's does not")))

(deftest digital-tracker-has-four-extra-header-bytes
  (doseq [magic ["FA04" "FA06" "FA08"]]
    (let [m (mod/parse (fx/mod-file {:magic magic
                                     :patterns [(assoc (empty-rows) 0 [{:period 428 :ins 1}])]
                                     :samples [{:data [1 2 3 4] :volume 64}]}))]
      (is (= [61 1] (take 2 (get-in m [:patterns 0 :tracks 0 0]))))
      (is (= [256 512 768 1024] (vec (get-in m [:samples 0 :data])))))))
