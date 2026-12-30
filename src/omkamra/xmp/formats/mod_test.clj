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
  ;; does any module wider than four channels whatever wrote it — which is what
  ;; tells an eight-channel Startrekker `FLT8` from a four-channel `FLT4`, and a
  ;; six-channel `M.K.` (Mod's Grave) from a four-channel one.
  (let [parse-magic (fn [magic]
                      (mod/parse (fx/mod-file {:magic magic :orders [0] :len 1
                                               :patterns
                                               [(assoc (empty-rows)
                                                       0 [{:period 856 :ins 1}])]})))]
    (is (= :mod (:read-event-type (parse-magic "M.K."))))
    (is (= :mod (:read-event-type (parse-magic "FLT4"))))
    (is (= :ft2 (:read-event-type (parse-magic "FLT8"))))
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
    (is (= :truncated (:xmp/error failure)))))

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
