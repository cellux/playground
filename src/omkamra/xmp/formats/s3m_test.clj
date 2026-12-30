(ns omkamra.xmp.formats.s3m-test
  "Synthetic S3M fixtures, asserted down to the field.

  Every fixture is assembled byte by byte by `omkamra.xmp.tests.fixtures`, so an
  assertion can name the byte that produced it. The tests cover what an S3M does
  that a MOD does not: an order list before the pointer tables, packed patterns,
  a compressed volume column, its own effect numbering, paragraph pointers,
  channels that are dropped rather than silenced, and two sample encodings."
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest is testing]]
            [omkamra.xmp.formats.s3m :as s3m]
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

(defn- parse
  [options]
  (s3m/parse (fx/s3m-file options)))

(defn- event-of
  "The event at `(pattern, channel, row)` of a parsed module."
  [module pattern channel row]
  (module/pattern-event (nth (:patterns module) pattern) channel row))

(defn- sfx
  "The event a single-cell pattern at channel 0 decodes to."
  [cell]
  (let [m (parse {:orders [0]
                  :patterns [[[cell]]]
                  :instruments [{:length 1 :data [128]}]
                  :chset (fx/s3m-chset 1)})]
    (event-of m 0 0 0)))

(defn- sfx-effect
  "The `[fxt fxp]` of a single-cell pattern at channel 0."
  [cell]
  (subvec (sfx cell) fxt-index (inc fxp-index)))

(defn- effect
  "The `[fxt fxp]` an S3M effect byte and parameter translate to."
  [fxt fxp]
  (sfx-effect {:channel 0 :fxt fxt :fxp fxp}))

(defn- failure
  "The `ex-data` of whatever `thunk` throws, or nil."
  [thunk]
  (try
    (thunk)
    nil
    (catch Exception error (ex-data error))))

(defn- refusal
  "The `ex-data` of parsing `options` as an S3M."
  [options]
  (failure #(parse options)))

(defn- samples-of
  "The samples of a module with one empty pattern and `instruments`."
  [instruments]
  (:samples (parse {:orders [0] :patterns [[]] :instruments instruments})))

(defn- sub-of
  "The one subinstrument of the first instrument."
  [module]
  (first (:subinstruments (first (:instruments module)))))

;; ---------------------------------------------------------------------------
;; The header
;; ---------------------------------------------------------------------------

(deftest a-header-becomes-a-module
  (let [m (parse {:name "hello" :orders [0] :patterns [[]]
                  :instruments [{:name "one" :length 0 :volume 32}]
                  :chset (fx/s3m-chset 6) :is 4 :it 100})]
    (is (= :s3m (:format m)))
    (is (= "hello" (:name m)))
    (is (= [0] (:orders m)))
    (is (= 6 (:channels m)))
    (is (= 4 (:initial-speed m)))
    (is (= 100 (:initial-bpm m)))
    (is (= 64 (:global-volume m)))
    (is (= 0 (:restart m)))
    (is (= module/ntsc-c4-rate (:c4-rate m))
        "Scream Tracker is a PC tracker: `s3m_load.c` sets the NTSC rate")
    (is (module/valid? m))))

(deftest a-version-word-becomes-a-tracker-name-and-its-quirks
  (let [m (parse {:orders [0] :patterns [[]] :instruments []
                  :version 0x1320 :flags 8 :chset (fx/s3m-chset 4)})]
    (is (= "Scream Tracker 3.20 S3M" (:type m)))
    (is (= 0x1320 (:tracker-version m)))
    (is (set/subset? module/st3-quirks (:quirks m)))
    (is (contains? (:quirks m) :st3-bugs))
    (is (contains? (:quirks m) :arpeggio-mem)))
  (testing "a 1.00 file slides the volume in every frame"
    (is (contains? (:quirks (parse {:orders [0] :patterns [[]] :instruments []
                                    :version 0x1300}))
                   :vol-in-all))))

(deftest a-version-word-also-becomes-a-flow-mode
  ;; The version says which *loop* semantics the file was written for, which is
  ;; a fact about the file rather than a playback policy: a Scream Tracker 3.01
  ;; file returns an `E6x` loop somewhere else than a 3.21 one.
  (let [parse-version (fn [version] (:flow-mode (parse {:orders [0] :patterns [[]]
                                                        :instruments []
                                                        :version version})))]
    (is (= module/flow-st3-321 (parse-version 0x1320))
        "3.20 and later, the S3M default")
    (is (= module/flow-st3-301 (parse-version 0x1302))
        "before 3.03, where `E6x` sets the loop target to its own row")
    (is (= module/flow-it-210 (parse-version 0x3216))
        "an S3M Impulse Tracker wrote follows IT's loops, not ST3's")
    (is (= module/flow-st3-321 (parse-version 0x2013))
        "an S3M 0x2013 calls itself PlayerPRO and keeps Scream Tracker's loops…")
    (is (= module/flow-orpheus (parse-version 0x2000))
        "…while any other 2.xx is Imago Orpheus, which only resets on some
         pattern changes")
    (is (contains? (parse-version 0x1320) :loop-pattern-reset)
        "Scream Tracker's loops reset on a pattern change")
    (is (not (contains? (parse-version 0x3216) :loop-pattern-reset))
        "Impulse Tracker's do not")
    (is (= :st3 (:read-event-type (parse {:orders [0] :patterns [[]]
                                          :instruments []})))))
  (testing "the ModPlug fingerprint downstream of the version word"
    ;; The fingerprint is a whole-header claim, so it needs every one of its
    ;; fields: no special or pan-count bits, a flags word inside `0x50`, a
    ;; default-pan table, and an order count a multiple of sixteen.
    (is (= module/flow-mpt-116
           (:flow-mode (parse {:orders (vec (repeat 16 0)) :patterns [[]]
                               :instruments [] :version 0x1320 :flags 0
                               :uc 0 :dp 0xfc :mv 0x80})))
        "a ModPlug 1.17 header is not a Scream Tracker one, whatever it claims")
    (is (= module/flow-mpt-116
           (:flow-mode (parse {:orders (vec (repeat 16 0)) :patterns [[]]
                               :instruments [] :version 0x1320 :flags 0
                               :uc 0 :dp 0xfc :mv 0x30})))
        "…and ModPlug 1.0 alpha is the same flow mode")
    (is (= ["ModPlug Tracker / OpenMPT 1.17 S3M" "ModPlug Tracker 1.0 alpha S3M"]
           (mapv #(:type (parse {:orders (vec (repeat 16 0)) :patterns [[]]
                                 :instruments [] :version 0x1320 :flags 0
                                 :uc 0 :dp 0xfc :mv %}))
                 [0x80 0x30]))
        "the master-volume bit only chooses which ModPlug the file claims to
         be — both flow the same way")))

(deftest the-order-list-is-kept-as-written
  (let [m (parse {:orders [3 1 0 0xfe 2 0xff] :patterns [[] [] [] []] :instruments []})]
    (is (= [3 1 0 0xfe 2 0xff] (:orders m)))
    (is (= 5 (module/end-order m)))))

(deftest the-pattern-count-follows-the-orders-and-is-clamped-to-the-table
  (testing "one past the highest order the player reaches"
    (is (= 4 (count (:patterns (parse {:orders [3 0 1] :patterns [[] [] [] []]}))))))
  (testing "but never past the patterns the file stores"
    (is (= 2 (count (:patterns (parse {:orders [9 0] :patterns [[] []]})))))))

;; ---------------------------------------------------------------------------
;; Channels
;; ---------------------------------------------------------------------------

(deftest an-adlib-or-disabled-channel-is-dropped-and-the-rest-renumbered
  (let [settings (vec (concat [0x00 0x10 0x08 0x09] (repeat 28 0xff)))
        m (parse {:orders [0]
                  :patterns [[[{:channel 3 :note 49 :ins 1}]]]
                  :instruments [{:length 1 :data [128]}]
                  :chset settings})]
    ;; S3M channels 0, 2 and 3 survive; 1 (AdLib) and the 0xff tail do not.
    (is (= 3 (:channels m)))
    (testing "the surviving event is renumbered onto its new channel"
      (is (= 49 (nth (event-of m 0 2 0) note-index))))
    (testing "and nothing is renumbered onto a kept channel it did not name"
      (is (every? zero? (subvec (event-of m 0 0 0) 0 3)))
      (is (every? zero? (subvec (event-of m 0 1 0) 0 3))))))

(deftest a-stereo-module-pans-its-channels
  (let [m (parse {:orders [0] :patterns [[]] :instruments [] :mv 0xb0
                  :chset (fx/s3m-chset 4)})]
    (is (contains? (:flags m) :stereo))
    (is (= [0x30 0xc0 0x30 0xc0] (mapv :pan (:channel-defaults m)))))
  (testing "a mono module centres everything, whatever the settings say"
    (let [m (parse {:orders [0] :patterns [[]] :instruments [] :mv 0x30
                    :chset (fx/s3m-chset 4)})]
      (is (not (contains? (:flags m) :stereo)))
      (is (= [0x80 0x80 0x80 0x80] (mapv :pan (:channel-defaults m)))))))

(deftest the-default-pan-table-overrides-the-channel-settings
  (let [pans (vec (concat [0x2c 0x00 0x00 0x00] (repeat 28 0)))
        m (parse {:orders [0] :patterns [[]] :instruments [] :mv 0xb0
                  :dp 0xfc :default-pans pans :chset (fx/s3m-chset 4)})]
    ;; 0x2c has the “pan is set” bit, so its low nibble is the pan; the rest fall
    ;; back to the channel setting.
    (is (= [0xc0 0xc0 0x30 0xc0] (mapv :pan (:channel-defaults m))))))

(deftest a-period-range-flag-is-carried-through
  (is (contains? (:flags (parse {:orders [0] :patterns [[]] :instruments []
                                 :flags 0x10}))
                 :amiga-mod-range))
  (testing "a file that does not ask for the MOD range does not get it"
    (is (not (contains? (:flags (parse {:orders [0] :patterns [[]] :instruments []}))
                        :amiga-mod-range)))))

(deftest the-master-volume-follows-the-file-format-word
  (testing "the modern format is on a 0–127 scale whose base is 48"
    (is (= 48 (:master-volume (parse {:orders [0] :patterns [[]] :instruments []
                                      :mv 0xb0})))))
  (testing "a mono module is scaled by 8/11 for the headroom stereo would use"
    (is (= 34 (:master-volume (parse {:orders [0] :patterns [[]] :instruments []
                                      :mv 0x30})))))
  (testing "the old format packs the volume in the low nibble"
    (is (= 0x30 (:master-volume (parse {:orders [0] :patterns [[]] :instruments []
                                        :ffi 1 :mv 0x12}))))))

;; ---------------------------------------------------------------------------
;; Patterns
;; ---------------------------------------------------------------------------

(deftest events-decode-from-a-packed-pattern
  (let [m (parse {:orders [0]
                  :patterns [[[{:channel 0 :note 49 :ins 1 :vol 40 :fxt 0x0f :fxp 6}]
                              [{:channel 1 :note 35 :ins 2 :fxt 0x1a :fxp 1}]
                              [{:channel 2 :note :key-off :ins 1}]
                              [{:channel 3 :ins 1}]]]
                  :instruments [{:length 1 :data [128]} {:length 1 :data [128]}]
                  :chset (fx/s3m-chset 4)})
        event (fn [channel row] (event-of m 0 channel row))
        fields (fn [channel row]
                 (mapv #(nth (event channel row) %)
                       [note-index ins-index vol-index fxt-index fxp-index]))]
    (is (= [49 1 40 0x09 6] (fields 0 0)))
    (is (= [35 2 0 0 0] (fields 1 1)))
    (is (= [129 1 0 0 0] (fields 2 2)))
    (is (= [0 1 0 0 0] (fields 3 3)))
    (testing "rows and channels nobody wrote are empty"
      (is (= module/no-event (event 0 1)))
      (is (= module/no-event (event 1 0))))))

(deftest notes-are-numbered-the-way-libxmp-numbers-them
  (is (= [13 35 129 0]
         (mapv #(nth (sfx {:channel 0 :note % :ins 1}) note-index) [13 35 :key-off nil]))))

(deftest the-volume-column-is-stored-one-lower-than-it-means
  ;; A stored 0 is a volume of 1, and a stored 255 wraps to 0 (“no volume”),
  ;; exactly as `libxmp`'s `uint8` event field does.
  (is (= [1 200 255]
         (mapv #(nth (sfx {:channel 0 :vol %}) vol-index) [1 200 255])))
  (testing "past the column's range it wraps around"
    (is (= 0 (nth (sfx {:channel 0 :vol 256}) vol-index)))))

(deftest a-pattern-that-stores-nothing-is-empty
  (let [m (parse {:orders [0 1] :patterns [nil [[]]] :instruments []})]
    (is (= module/no-event (event-of m 0 0 0)))
    (is (= 64 (count (first (:tracks (first (:patterns m)))))))))

(deftest a-pattern-cannot-read-past-the-length-it-declared
  (testing "an event whose payload does not fit the declared length is dropped"
    ;; Length 4 is the word plus a flag and one effect byte, so the event's
    ;; parameter lies outside the pattern and no part of it is decoded.
    (let [m (parse {:orders [0] :patterns [{:bytes [4 0 0x80 0x01]}] :instruments []})]
      (is (= module/no-event (event-of m 0 0 0)))))
  (testing "but a file cut short of a region it declares is a failure"
    (let [buffer (fx/s3m-file {:orders [0]
                               :patterns [[[{:channel 0 :note 13 :ins 1}]]]
                               :instruments [{:length 1 :data [128]}]
                               :chset (fx/s3m-chset 1)})]
      ;; The pattern starts at paragraph 7 (offset 112) and the instrument
      ;; header after it, so a file ending at 120 is missing both.
      (is (= :truncated (:xmp/error
                         (failure #(s3m/parse (java.util.Arrays/copyOf
                                               ^bytes buffer 120)))))))))

(deftest a-pattern-stops-at-sixty-four-rows
  (let [rows (vec (repeat 70 [{:channel 0 :note 49 :ins 1}]))
        m (parse {:orders [0] :patterns [rows]
                  :instruments [{:length 1 :data [128]}]
                  :chset (fx/s3m-chset 1)})]
    (is (= 64 (:rows (first (:patterns m)))))
    (is (= 64 (count (first (:tracks (first (:patterns m)))))))))

;; ---------------------------------------------------------------------------
;; Effects
;; ---------------------------------------------------------------------------

(deftest s3m-effects-translate-to-libxmp-effect-codes
  (doseq [[fxt fxp expected]
          [[0x01 0x06 [0xa3 0x06]]   ; A  set speed
           [0x02 0x02 [0x0b 0x02]]   ; B  jump to order
           [0x03 0x10 [0x0d 0x10]]   ; C  break to row
           [0x04 0x0f [0x0a 0x0f]]   ; D  volume slide
           [0x05 0x1f [0x02 0x1f]]   ; E  slide down
           [0x06 0x1f [0x01 0x1f]]   ; F  slide up
           [0x07 0x10 [0x03 0x10]]   ; G  tone portamento
           [0x08 0x42 [0x04 0x42]]   ; H  vibrato
           [0x09 0x21 [0x1d 0x21]]   ; I  tremor
           [0x0a 0x00 [0xb4 0x00]]   ; J  arpeggio (S3M's own)
           [0x0b 0x11 [0x06 0x11]]   ; K  vibrato + volume slide
           [0x0c 0x11 [0x05 0x11]]   ; L  tone portamento + volume slide
           [0x0d 0x11 [0 0]]         ; M  no such effect
           [0x0e 0x11 [0 0]]         ; N
           [0x0f 0x44 [0x09 0x44]]   ; O  sample offset
           [0x10 0x11 [0 0]]         ; P
           [0x11 0x72 [0x1b 0x72]]   ; Q  retrigger + volume slide
           [0x12 0x38 [0x07 0x38]]   ; R  tremolo
           [0x14 0x30 [0xab 0x30]]   ; T  set tempo
           [0x15 0x38 [0xac 0x38]]   ; U  fine vibrato
           [0x16 0x40 [0x10 0x40]]   ; V  set global volume
           [0x17 0x11 [0 0]]         ; W
           [0x19 0x11 [0 0]]         ; Y
           [0x1a 0x01 [0 0]]         ; Z
           [0x1b 0x01 [0 0]]         ; past the table
           [0xff 0x01 [0 0]]]]
    (is (= expected (effect fxt fxp)) (format "effect %02x %02x" fxt fxp))))

(deftest a-tempo-below-the-s3m-minimum-is-dropped
  (is (= [0 0] (effect 0x14 0x1f)))
  (is (= [0xab 0x20] (effect 0x14 0x20))))

(deftest s3m-set-pan-is-not-it-set-pan
  (testing "a value is doubled, so the S3M range 0–0x80 covers 0–0xff"
    (is (= [0x08 0x00] (effect 0x18 0x00)))
    (is (= [0x08 0x80] (effect 0x18 0x40)))
    (is (= [0x08 0xff] (effect 0x18 0x90))))
  (testing "0xa4 is surround, not a pan position"
    (is (= [0x8d 0x01] (effect 0x18 0xa4)))))

(deftest extended-effects-become-libxmp-extended-effects
  (doseq [[fxp expected]
          [[0x00 [0x0e 0x00]]   ; unhandled, passed through unchanged
           [0x10 [0x0e 0x30]]   ; S1x glissando
           [0x12 [0x0e 0x32]]
           [0x20 [0x0e 0x58]]   ; S2x finetune, biased by 8
           [0x2f [0x0e 0x57]]
           [0x35 [0x0e 0x45]]   ; S3x vibrato waveform
           [0x41 [0x0e 0x71]]   ; S4x tremolo waveform
           [0x50 [0 0]]         ; ignored
           [0x60 [0 0]]
           [0x70 [0 0]]
           [0x90 [0 0]]
           [0xa0 [0 0]]
           [0x8c [0x08 0xc0]]   ; S8x set pan
           [0xb2 [0x0e 0x62]]   ; SBx pattern loop
           [0xc3 [0x0e 0xc3]]   ; SCx note cut
           [0xc0 [0 0]]         ; a note cut with no position is dropped
           [0xd3 [0x0e 0xd3]]   ; note delay passes through
           [0xe2 [0x0e 0xe2]]   ; pattern delay passes through
           [0xf1 [0x0e 0xf1]]]]
    (is (= expected (effect 0x13 fxp)) (format "S%02x" fxp))))

;; ---------------------------------------------------------------------------
;; Samples
;; ---------------------------------------------------------------------------

(deftest unsigned-samples-are-converted-to-signed
  (let [sample (first (samples-of [{:name "s" :length 8 :volume 32 :flags 1
                                    :loop-start 2 :loop-end 6
                                    :data [128 200 100 0 255 64 190 128]}]))]
    (is (= 8 (:length sample)))
    (is (= 2 (:loop-start sample)))
    (is (= 6 (:loop-end sample)))
    (is (= 32 (:volume (sub-of (parse {:orders [0] :patterns [[]]
                                       :instruments [{:length 8 :volume 32 :flags 1
                                                      :loop-start 2 :loop-end 6
                                                      :data [128 200 100 0 255 64 190 128]}]})))))
    (is (contains? (:flags sample) :loop))
    (is (= [0 18432 -7168 -32768 32512 -16384 15872 0] (vec (:data sample))))))

(deftest a-signed-module-is-not-converted
  (let [sample (first (samples-of [{:length 4 :data [128 200 100 0]}]))
        signed (first (:samples (parse {:orders [0] :patterns [[]] :ffi 1
                                        :instruments [{:length 4 :data [128 200 100 0]}]})))]
    (is (= [0 18432 -7168 -32768] (vec (:data sample))))
    (is (= [-32768 -14336 25600 0] (vec (:data signed))))))

(deftest sixteen-bit-samples-stay-sixteen-bit
  (let [sample (first (samples-of [{:length 2 :flags 4 :data [0 128 255 127]}]))]
    (is (= 2 (:length sample)))
    (is (contains? (:flags sample) :16-bit))
    (is (= [0 -1] (vec (:data sample))))))

(deftest a-loop-that-encloses-nothing-is-dropped
  (let [sample (first (samples-of [{:length 4 :flags 1 :loop-start 0 :loop-end 0
                                    :data [128 128 128 128]}]))]
    (is (empty? (:flags sample))))
  (testing "a loop reaching past the frames that fit is clamped"
    (let [sample (first (samples-of [{:length 4 :flags 1 :loop-start 1 :loop-end 99
                                      :data [128 128 128 128]}]))]
      (is (= 4 (:loop-end sample)))
      (is (contains? (:flags sample) :loop)))))

(deftest a-sample-with-no-frames-has-no-subinstrument
  (let [m (parse {:orders [0] :patterns [[]] :instruments [{:length 0}]})]
    (is (= 0 (:length (first (:samples m)))))
    (is (= 1 (count (:instruments m))))
    (is (empty? (:subinstruments (first (:instruments m)))))))

(deftest sample-tuning-becomes-a-transpose-and-a-finetune
  (let [sub (fn [c2spd]
              (sub-of (parse {:orders [0] :patterns [[]]
                              :instruments [{:length 4 :c2spd c2spd
                                             :data [128 128 128 128]}]})))]
    (is (= [12 0] [(:transpose (sub 16726)) (:finetune (sub 16726))]))
    (testing "a sample already at C-4 needs no adjustment"
      (is (= [0 0] [(:transpose (sub 8363)) (:finetune (sub 8363))])))
    (testing "and one with no speed declared is left alone"
      (is (= [0 0] [(:transpose (sub 0)) (:finetune (sub 0))])))))

(deftest an-adlib-instrument-keeps-its-identity-but-has-no-pcm
  (let [m (parse {:orders [0] :patterns [[]]
                  :instruments [{:type 2 :name "fm" :volume 40 :c2spd 16726}]})]
    (is (= "fm" (:name (first (:instruments m)))))
    (is (= 0 (:length (first (:samples m)))))
    (is (= 1 (count (:subinstruments (first (:instruments m))))))
    (testing "an FM patch plays an octave up, as `libxmp` transposes it"
      (is (= 13 (:transpose (first (:subinstruments (first (:instruments m))))))))))

;; ---------------------------------------------------------------------------
;; Refusals
;; ---------------------------------------------------------------------------

(deftest a-file-that-is-not-an-s3m-is-refused
  (let [garbage (fx/->bytes (repeat 200 0))]
    (is (nil? (s3m/probe garbage)))
    (is (= :unsupported-format (:xmp/error (failure #(s3m/parse garbage))))))
  (testing "a header with an unknown file-format word"
    (let [buffer (fx/s3m-file {:orders [0] :patterns [[]] :instruments [] :ffi 3})]
      (is (= :s3m (s3m/probe buffer)))
      (is (= :unsupported-format (:xmp/error (failure #(s3m/parse buffer)))))))
  (testing "a header that promises more items than an S3M can hold"
    (is (= :corrupt-header (:xmp/error
                            (refusal {:orders (vec (repeat 256 0))
                                      :patterns [] :instruments []}))))))

(deftest an-order-list-that-names-no-pattern-is-refused
  (is (= :corrupt-header (:xmp/error (refusal {:orders [0xff] :patterns []
                                               :instruments []})))))

(deftest adpcm-samples-are-refused-rather-than-misread
  (is (= :adpcm-sample (:feature
                        (refusal {:orders [0] :patterns [[]]
                                  :instruments [{:length 4 :pack 4
                                                 :data (vec (repeat 17 0))}]})))))

(deftest a-stereo-sample-is-two-channels-woven
  (let [sample (first (samples-of [{:length 3 :flags 2
                                    :data [0 128 255 10 20 30]}]))]
    (is (= [-32768 -30208 0 -27648 32512 -25088] (vec (:data sample))))
    (is (= 3 (:length sample)) "the length counts frames, not the data's values")
    (is (contains? (:flags sample) :stereo))))

(deftest an-instrument-without-its-signature-is-refused
  (is (= :corrupt-header (:xmp/error
                          (refusal {:orders [0] :patterns [[]]
                                    :instruments [{:length 4 :magic "XXXX"
                                                   :data [128 128 128 128]}]}))))
  (is (= :corrupt-header (:xmp/error
                          (refusal {:orders [0] :patterns [[]]
                                    :instruments [{:type 2 :name "fm"
                                                   :magic "XXXX"}]})))))

(deftest probe-recognizes-an-s3m-and-nothing-else
  (is (= :s3m (s3m/probe (fx/s3m-file {:orders [0] :patterns [[]] :instruments []}))))
  (is (nil? (s3m/probe (fx/mod-file {}))))
  (is (nil? (s3m/probe (fx/->bytes (repeat 4 0))))))
