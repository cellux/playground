(ns omkamra.xmp.formats.xm-test
  "Synthetic XM fixtures, asserted down to the field.

  Everything here is assembled byte by byte by `omkamra.xmp.tests.fixtures`, and
  a sample's `:data` is written into the file *verbatim* — so a delta-decoding
  assertion is against hand-computed frames, not against the decoder's own
  inverse."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.xmp.formats.xm :as xm]
            [omkamra.xmp.module :as module]
            [omkamra.xmp.tests.fixtures :as fx]))

;; ---------------------------------------------------------------------------
;; Helpers
;; ---------------------------------------------------------------------------

(def ^:private note-index (module/field-index module/event-fields :note))
(def ^:private ins-index (module/field-index module/event-fields :ins))
(def ^:private vol-index (module/field-index module/event-fields :vol))
(def ^:private fxt-index (module/field-index module/event-fields :fxt))
(def ^:private fxp-index (module/field-index module/event-fields :fxp))
(def ^:private f2t-index (module/field-index module/event-fields :f2t))
(def ^:private f2p-index (module/field-index module/event-fields :f2p))

(defn- parse
  [options]
  (xm/parse (fx/xm-file options)))

(defn- event-of
  [module pattern channel row]
  (module/pattern-event (nth (:patterns module) pattern) channel row))

(defn- sfx
  "The event a one-cell XM pattern at channel 0 decodes to."
  [cell]
  (event-of (parse {:orders [0] :channels 1
                    :patterns [[[(assoc cell :channel 0)]]]
                    :instruments []})
            0 0 0))

(defn- effect
  "The `[fxt fxp]` an XM effect byte and parameter translate to."
  [fxt fxp]
  (subvec (sfx {:channel 0 :fxt fxt :fxp fxp}) fxt-index (inc fxp-index)))

(defn- failure
  [thunk]
  (try
    (thunk)
    nil
    (catch Exception error (ex-data error))))

(defn- refusal
  [options]
  (failure #(parse options)))

(defn- samples-of
  [instrument]
  (:samples (parse {:orders [0] :channels 1 :patterns [nil]
                    :instruments [instrument]})))

(defn- instrument-module
  [instrument]
  (parse {:orders [0] :channels 1 :patterns [nil] :instruments [instrument]}))

(defn- first-sub
  [module]
  (first (:subinstruments (first (:instruments module)))))

;; ---------------------------------------------------------------------------
;; The header
;; ---------------------------------------------------------------------------

(deftest a-header-becomes-a-module
  (let [m (parse {:name "hello" :orders [0 3 1] :channels 8 :restart 1
                  :speed 4 :bpm 100 :patterns [nil] :instruments []})]
    (is (= :xm (:format m)))
    (is (= "hello" (:name m)))
    (is (= [0 3 1] (:orders m)))
    (is (= 8 (:channels m)))
    (is (= 4 (:initial-speed m)))
    (is (= 100 (:initial-bpm m)))
    (is (= 1 (:restart m)))
    (is (= 0x0104 (:tracker-version m)))
    (is (= module/ntsc-c4-rate (:c4-rate m))
        "FastTracker is a PC tracker: `xm_load.c` sets the NTSC rate")
    (is (module/valid? m)))
  (testing "a restart past the end of the song is not a restart"
    (is (= 0 (:restart (parse {:orders [0] :restart 9}))))))

(deftest a-linear-frequency-table-is-a-module-flag
  (is (contains? (:flags (parse {:orders [0] :flags 1})) :linear-frequency))
  (is (not (contains? (:flags (parse {:orders [0] :flags 0})) :linear-frequency))))

(deftest the-tracker-name-becomes-a-type-string-and-its-quirks
  (let [m (parse {:orders [0] :tracker "FastTracker v2.00" :version 0x0104})]
    (is (= "FastTracker v2.00 XM 1.04" (:type m)))
    (is (contains? (:quirks m) :ft2-bugs))
    (is (contains? (:quirks m) :ft2-env)))
  (testing "a tracker FT2 does not claim the bugs of"
    (let [m (parse {:orders [0] :tracker "Some Other Tracker"})]
      (is (not (contains? (:quirks m) :ft2-bugs)))
      (is (contains? (:quirks m) :ft2-env)))))

(deftest a-tracker-name-also-selects-a-flow-mode
  ;; XM's own loops are FastTracker's — per-channel, with a jump that resets the
  ;; break row — but two writers changed that, and both say so in a name the
  ;; parser already reads. Once more this is a fact about the *file*: the
  ;; scanner needs it to place an `E6x` loop and the engine to run one.
  (is (= #{} (:flow-mode (parse {:orders [0] :tracker "FastTracker v2.00"}))))
  (is (= module/flow-mpt-116
         (:flow-mode (parse {:orders [0] :tracker "FastTracker v 2.00"})))
      "old ModPlug Tracker, which FT2 does not claim the bugs of either")
  ;; Skale Tracker lets a jump and a break on the same row land on the jump's
  ;; row, which is the one flow bit FastTracker's own files do not have.
  (doseq [name ["Skale Tracker" "Sk@le Tracker"]]
    (is (= #{:jump-no-row-set} (:flow-mode (parse {:orders [0] :tracker name})))))
  (is (= :ft2 (:read-event-type (parse {:orders [0]})))
      "an XM is always read FastTracker's way"))

(deftest an-empty-tracker-name-is-guessed-at
  (is (= "Digitrakker XM 1.04" (:type (parse {:orders [0] :tracker ""})))))

(deftest libxmp-appends-an-empty-pattern
  ;; An order naming one past the last real pattern is *played* as silence by
  ;; `libxmp`, not skipped, because its pattern count is one higher than the
  ;; file's.
  (let [m (parse {:orders [0] :patterns [nil]})]
    (is (= 2 (count (:patterns m))))
    (is (= 64 (:rows (second (:patterns m)))))
    (is (= module/no-event (event-of m 1 0 0)))))

;; ---------------------------------------------------------------------------
;; Patterns
;; ---------------------------------------------------------------------------

(deftest events-decode-from-a-packed-pattern
  (let [m (parse {:orders [0] :channels 2
                  :patterns [[[{:channel 0 :note 25 :ins 2 :vol 0x40 :fxt 0x0f :fxp 6}]
                              [{:channel 1 :note 1 :ins 1}]
                              [{:channel 0 :fxt 0x04 :fxp 0x37}]]]
                  :instruments []})
        fields (fn [channel row]
                 (mapv #(nth (event-of m 0 channel row) %)
                       [note-index ins-index vol-index fxt-index fxp-index]))]
    (is (= [37 2 49 0x0f 6] (fields 0 0))
        "an FT2 note shifts by 12 into libxmp's numbering")
    (is (= [13 1 0 0 0] (fields 1 1)))
    (is (= [0 0 0 0x04 0x37] (fields 0 2)))
    (testing "a channel the file did not write is empty"
      (is (= module/no-event (event-of m 0 1 0))))))

(deftest an-unpacked-event-writes-all-five-fields
  ;; Without bit 7 the five fields follow whole, zeros included.
  (let [pattern {:bytes (fx/xm-raw-pattern 1 [25 2 0 0x0f 6])}
        m (parse {:orders [0] :channels 1
                  :patterns [pattern]
                  :instruments []})]
    (is (= [37 2 0 0x0f 6] (mapv #(nth (event-of m 0 0 0) %)
                                 [note-index ins-index vol-index fxt-index fxp-index])))))

(deftest a-pattern-that-ends-at-an-event-boundary-is-tolerated
  ;; Real modules have cleanly truncated patterns: the events stop and the rest
  ;; of the rows are empty.
  (let [m (parse {:orders [0] :channels 1
                  :patterns [{:rows 64 :events [[{:channel 0 :note 1 :ins 1}]]}]
                  :instruments []})
        pattern (first (:patterns m))]
    (is (= 64 (:rows pattern)))
    (is (= 13 (nth (event-of m 0 0 0) note-index)))
    (is (= module/no-event (event-of m 0 0 1)))
    (is (= module/no-event (event-of m 0 0 63)))))

(deftest rows-of-zero-mean-two-hundred-and-fifty-six
  (let [m (parse {:orders [0] :channels 1
                  :patterns [nil]
                  :instruments []})]
    (is (= 256 (:rows (first (:patterns m)))))))

(deftest a-pattern-cannot-read-past-the-size-it-declared
  ;; A flag byte promising a note and an instrument where neither fits.
  (is (= :corrupt-pattern
         (:xmp/error (refusal {:orders [0] :channels 1
                               :patterns [{:bytes (fx/xm-raw-pattern 1 [0x83])}]})))))

;; ---------------------------------------------------------------------------
;; Effects
;; ---------------------------------------------------------------------------

(deftest effects-that-are-not-ft2-effects-are-dropped
  ;; `xm_load.c` zeroes the effect *number* and leaves the parameter standing,
  ;; so an effect an XM cannot have becomes effect 0 with its own parameter.
  (doseq [fxt [18 19 22 23 24 26 28 30 31 32 35 0xff]]
    (is (= [0 0x11] (effect fxt 0x11)) (format "effect %02x" fxt)))
  (testing "the ones an XM can have keep their code and parameter"
    (is (= [0x0f 0x11] (effect 0x0f 0x11)))
    (is (= [0x21 0x09] (effect 0x21 0x09)))
    (is (= [0x22 0x11] (effect 0x22 0x11)) "34 is the last one kept")))

(deftest the-finetune-effect-is-unbiased
  (testing "E5x is stored biased by eight"
    (is (= [0x0e 0x50] (effect 0x0e 0x58)) "a stored 8 means a finetune of 0")
    (is (= [0x0e 0x58] (effect 0x0e 0x50)) "and a stored 0 means -8")
    (is (= [0x0e 0x57] (effect 0x0e 0x5f))))
  (testing "and two other extended effects are one off"
    (is (= [0x0e 0x42] (effect 0x0e 0x43)))
    (is (= [0x0e 0x72] (effect 0x0e 0x73)))
    (is (= [0x0e 0x41] (effect 0x0e 0x41)))))

(deftest modplug-trackers-x9x-becomes-surround-and-reverse
  (is (= [0x8d 0] (effect 0x21 0x90)))
  (is (= [0x8d 1] (effect 0x21 0x91)))
  (is (= [0x8f 0] (effect 0x21 0x9e)))
  (is (= [0x8f 1] (effect 0x21 0x9f)))
  (testing "and any other X9x is left alone"
    (is (= [0x21 0x95] (effect 0x21 0x95)))))

(deftest the-volume-column-becomes-a-volume-or-a-second-effect
  (testing "a plain volume is stored one higher than it means"
    (is (= 1 (nth (sfx {:channel 0 :vol 0x10}) vol-index)))
    (is (= 65 (nth (sfx {:channel 0 :vol 0x50}) vol-index)))
    (is (= 0 (nth (sfx {:channel 0 :vol 0x50}) f2t-index))))
  (testing "anything else in the high nibble is the event's second effect"
    (let [pair (fn [cell] [(nth (sfx cell) f2t-index) (nth (sfx cell) f2p-index)])]
      (is (= [0xa4 0x05] (pair {:channel 0 :vol 0x65})))
      (is (= [0xa4 0x50] (pair {:channel 0 :vol 0x75})))
      (is (= [0x0e 0xb3] (pair {:channel 0 :vol 0x83})))
      (is (= [0x0e 0xa4] (pair {:channel 0 :vol 0x94})))
      (is (= [0x04 0xa0] (pair {:channel 0 :vol 0xaa})))
      (is (= [0x04 0x0b] (pair {:channel 0 :vol 0xbb})))
      (is (= [0x08 0xc0] (pair {:channel 0 :vol 0xcc})))
      (is (= [0xb5 0xd0] (pair {:channel 0 :vol 0xdd})))
      (is (= [0xb5 0x0e] (pair {:channel 0 :vol 0xee})))
      (is (= [0x03 0xf0] (pair {:channel 0 :vol 0xff}))))
    (testing "and the volume itself is left empty"
      (is (= 0 (nth (sfx {:channel 0 :vol 0x65}) vol-index)))))
  (testing "no volume column at all"
    (is (= module/no-event (sfx {:channel 0})))))

;; ---------------------------------------------------------------------------
;; Samples
;; ---------------------------------------------------------------------------

(deftest eight-bit-sample-data-is-delta-encoded
  ;; The file holds differences; the frames are their running sum, taken in the
  ;; source width and then read as signed.
  (let [sample (first (samples-of {:samples [{:length 9 :data [0 0 0 1 2 3 255 255 1]}]}))]
    (is (= 9 (:length sample)))
    (is (= [0 0 0 256 768 1536 1280 1024 1280] (vec (:data sample))))))

(deftest sixteen-bit-sample-data-is-delta-encoded
  (let [sample (first (samples-of {:samples [{:length 6 :type 0x10
                                              :data [1 0 0 0 255 255]}]}))]
    (is (= 3 (:length sample)) "the header's length is in bytes")
    (is (contains? (:flags sample) :16-bit))
    (is (= [1 1 0] (vec (:data sample))) "the sum wraps in 16 bits")))

(deftest a-samples-loop-becomes-a-flag-and-a-range
  (let [looped (first (samples-of {:samples [{:length 4 :type 0x01
                                              :loop-start 1 :loop-length 2
                                              :data [0 0 0 0]}]}))
        pingpong (first (samples-of {:samples [{:length 4 :type 0x03
                                                :loop-start 0 :loop-length 4
                                                :data [0 0 0 0]}]}))
        ;; `libxmp` tests the forward and the ping-pong bit *independently*, so
        ;; a ping-pong-only sample (type 2) is a loop — `bidi_sync.xm`'s second
        ;; sample is one, and a test of the forward bit alone drops it.
        pingpong-only (first (samples-of {:samples [{:length 4 :type 0x02
                                                     :loop-start 0 :loop-length 4
                                                     :data [0 0 0 0]}]}))]
    (is (= 1 (:loop-start looped)))
    (is (= 3 (:loop-end looped)))
    (is (= #{:loop} (:flags looped)))
    (is (= #{:loop :loop-bidir} (:flags pingpong)))
    (is (= #{:loop :loop-bidir} (:flags pingpong-only)))
    (is (= [0 4] [(:loop-start pingpong-only) (:loop-end pingpong-only)]))))

(deftest a-loop-that-encloses-nothing-is-dropped
  (let [sample (first (samples-of {:samples [{:length 4 :type 0x01
                                              :loop-start 0 :loop-length 0
                                              :data [0 0 0 0]}]}))]
    (is (empty? (:flags sample)))
    (is (= [0 0] [(:loop-start sample) (:loop-end sample)])))
  (testing "a loop reaching past the frames that fit is clamped"
    (let [sample (first (samples-of {:samples [{:length 4 :type 0x01
                                                :loop-start 1 :loop-length 99
                                                :data [0 0 0 0]}]}))]
      (is (= 4 (:loop-end sample)))
      (is (contains? (:flags sample) :loop)))))

;; ---------------------------------------------------------------------------
;; Instruments
;; ---------------------------------------------------------------------------

(deftest an-instruments-keymap-names-a-sample-per-key
  (let [instrument (first (:instruments
                           (instrument-module
                            {:samples [{:length 2 :data [0 0]}
                                       {:length 2 :data [0 0]}]
                             ;; FT2 writes eight semitones per key (a hex digit)
                             :sample-map (vec (concat [1 1 1 1] (repeat 92 0)))})))]
    (is (= 121 (count (:keymap instrument))))
    (testing "the first twelve keys name subinstrument 0"
      (is (every? #(= [0 0] (nth (:keymap instrument) %)) (range 12))))
    (testing "keys 12 to 107 come from the sample map"
      (is (= [1 0] (nth (:keymap instrument) 12)))
      (is (= [1 0] (nth (:keymap instrument) 15)))
      (is (= [0 0] (nth (:keymap instrument) 16))))
    (testing "and a key naming a sample the instrument does not have names none"
      (let [short (first (:instruments
                          (instrument-module
                           {:samples [{:length 2 :data [0 0]}]
                            :sample-map (vec (concat [1] (repeat 95 0)))})))]
        (is (= [0xff 0] (nth (:keymap short) 12)))
        (is (= [0 0] (nth (:keymap short) 13)))))))

(deftest an-instruments-subinstruments-carry-its-playing-parameters
  (let [m (instrument-module
           {:fadeout 100 :vibrato-waveform 1 :vibrato-sweep 2
            :vibrato-depth 3 :vibrato-rate 4
            :samples [{:length 2 :data [0 0] :volume 40 :pan 200
                       :relnote -3 :finetune 5}]})
        instrument (first (:instruments m))
        sub (first-sub m)]
    (is (= 200 (:fadeout instrument)) "FT2's fadeout is doubled")
    (is (= [(long 40) (long 200) (long -3) (long 5)]
           [(:volume sub) (:pan sub) (:transpose sub) (:finetune sub)]))
    (is (= 12 (:vibrato-depth sub)) "FT2's vibrato depth is scaled by four")
    (is (= [1 2 4] [(:vibrato-waveform sub) (:vibrato-sweep sub) (:vibrato-rate sub)]))
    (is (= 0 (:sample sub)))
    (is (= 2 (:length (first (:samples m)))))))

(deftest an-instruments-envelopes-carry-their-points-and-flags
  (let [m (instrument-module
           {:samples [{:length 2 :data [0 0]}]
            :volume-envelope {:points [0 0 10 64 20 32] :count 3 :sustain 1
                              :loop-start 0 :loop-end 2 :type 0x07}
            :pan-envelope {:points [0 128 5 200] :count 2 :type 0x01}})
        instrument (first (:instruments m))
        volume (:volume-envelope instrument)
        pan (:pan-envelope instrument)]
    (is (= #{:on :sustain :loop} (:flags volume)))
    (is (= [[0 0] [10 64] [20 32]] (:points volume)))
    (is (= [1 0 2] [(:sustain volume) (:loop-start volume) (:loop-end volume)]))
    (is (= #{:on} (:flags pan)))
    (is (= [[0 128] [5 200]] (:points pan)))))

(deftest an-envelope-with-no-usable-points-is-off
  (let [m (instrument-module
           {:samples [{:length 2 :data [0 0]}]
            :volume-envelope {:points (vec (repeat 26 1)) :count 13 :type 0x03}})
        volume (:volume-envelope (first (:instruments m)))]
    (is (empty? (:flags volume)))
    (is (empty? (:points volume)) "a disabled envelope carries no points")))

(deftest an-instrument-with-no-samples-is-just-a-header
  (let [m (instrument-module {})]
    (is (= 1 (count (:instruments m))))
    (is (empty? (:subinstruments (first (:instruments m)))))
    (is (empty? (:samples m)))
    (is (= 121 (count (:keymap (first (:instruments m))))))))

(deftest an-instrument-without-extended-data-keeps-its-samples
  ;; The sample-only form a depacker writes: a short header, and no keymap,
  ;; envelopes or vibrato.
  (let [m (instrument-module {:size 33
                              :samples [{:length 2 :data [0 0]}]})
        instrument (first (:instruments m))]
    (is (= 1 (count (:samples m))))
    (is (= 1 (count (:subinstruments instrument))))
    (is (= 0 (:fadeout instrument)))
    (is (every? #(= [0 0] %) (:keymap instrument)))
    (is (empty? (:flags (:volume-envelope instrument))))))

(deftest a-file-that-ends-before-its-instruments-do-keeps-them-empty
  (let [buffer (fx/xm-file {:orders [0] :patterns [nil]
                            :instruments [{:samples [{:length 1 :data [0]}]}]})
        ;; trim the file to just past the instrument header
        cut (java.util.Arrays/copyOf ^bytes buffer 370)
        m (xm/parse cut)]
    (is (= 1 (count (:instruments m))))
    (is (empty? (:subinstruments (first (:instruments m)))))))

;; ---------------------------------------------------------------------------
;; Refusals
;; ---------------------------------------------------------------------------

(deftest a-file-that-is-not-an-xm-is-refused
  (let [garbage (fx/->bytes (repeat 300 0))]
    (is (nil? (xm/probe garbage)))
    (is (= :unsupported-format (:xmp/error (failure #(xm/parse garbage))))))
  (testing "the ID text alone is enough to recognise one"
    (is (= :xm (xm/probe (fx/->bytes (concat (mapv int "Extended Module: ") (repeat 100 0))))))
    (testing "but not to parse one"
      (is (= :unsupported-format
             (:xmp/error (failure #(xm/parse (fx/->bytes (concat (mapv int "Extended Module: ")
                                                                 (repeat 100 0)))))))))))

(deftest an-xm-older-than-1.04-is-refused
  (let [data (refusal {:orders [0] :version 0x0103 :patterns [nil]})]
    (is (= :unsupported-feature (:xmp/error data)))
    (is (= :xm-version-102 (:feature data)))
    (is (= 0x0103 (:version data)))))

(deftest a-sample-this-player-cannot-decode-is-refused
  (is (= :adpcm-sample
         (:feature (refusal {:orders [0] :patterns [nil]
                             :instruments [{:samples [{:length 8 :reserved 0xad
                                                       :data [0 0 0 0 0 0 0 0]}]}]}))))
  (is (= :vorbis-sample
         (:feature (refusal {:orders [0] :patterns [nil]
                             :instruments [{:samples [{:length 8
                                                       :data (concat [0 0 0 0] (mapv int "OggS"))}]}]})))))

(deftest a-stereo-sample-is-two-channels-woven
  (let [sample (first (samples-of {:samples [{:length 6 :type 0x20
                                              :data [1 2 3 4 5 6]}]}))]
    (is (= [256 1024 768 2304 1536 3840] (vec (:data sample)))
        "each channel is delta-decoded on its own, then the two are woven")
    (is (= 3 (:length sample)) "the length counts frames, not the data's values")
    (is (contains? (:flags sample) :stereo))))

(deftest a-header-that-declares-more-than-an-xm-can-hold-is-refused
  (is (= :corrupt-header (:xmp/error (refusal {:orders (vec (repeat 257 0))}))))
  (testing "and one with a speed or tempo outside FT2's range"
    (is (= :corrupt-header (:xmp/error (refusal {:orders [0] :speed 32}))))
    (is (= :corrupt-header (:xmp/error (refusal {:orders [0] :bpm 31}))))
    (is (= :corrupt-header (:xmp/error (refusal {:orders [0] :bpm 1001}))))
    (testing "except for the one converter libxmp lets through"
      (is (module/valid? (parse {:orders [0] :speed 40 :tracker "MED2XM by J.Pynnone"}))))))

(deftest probe-recognizes-an-xm-and-nothing-else
  (is (= :xm (xm/probe (fx/xm-file {:orders [0] :patterns [nil]}))))
  (is (nil? (xm/probe (fx/s3m-file {:orders [0] :patterns [[]] :instruments []}))))
  (is (nil? (xm/probe (fx/->bytes (repeat 4 0))))))

(deftest modplug-extensions-override-a-fasttracker-claim
  (let [file (fx/xm-file {:orders [0] :tracker "FastTracker v2.00" :channels 8})
        m (xm/parse (byte-array (concat file (map int "PNAM") [0 0 0 0])))]
    (is (= "ModPlug Tracker 1.16 XM 1.04" (:type m)))
    (is (= module/flow-mpt-116 (:flow-mode m)))
    (is (= #{:ft2-env} (:quirks m)))
    (is (= 36 (:master-volume m)))))
