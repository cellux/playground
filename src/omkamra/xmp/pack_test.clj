(ns omkamra.xmp.pack-test
  "Tests for the flat packed regions: the layout arithmetic, track sharing, and
  the PCM pool's guard frames. The decoders in `omkamra.xmp.pack` are the
  round-trip oracle here — they are also what the scanner reads the same regions
  with."
  (:require [clojure.test :refer [deftest is]]
            [omkamra.xmp.module :as module]
            [omkamra.xmp.pack :as pack]))

(defn- fixture
  "A hand-built module with two patterns (one track shared), two samples of
  different lengths, and one instrument with a two-key keymap, two
  subinstruments and a volume envelope."
  []
  (module/module
   {:format :xm :name "fixture" :type "FastTracker II"
    :channels 2
    :orders [0 1 module/order-end]
    :flags #{:linear-frequency :instrument-mode}
    :quirks #{:ft2-env :marker}
    :flow-mode #{:jump-no-row-set}
    :read-event-type :ft2
    :patterns [{:rows 2 :events [(module/event {:note 49 :ins 1 :vol 64})
                                 (module/event {:note 50 :ins 1 :vol 32})
                                 (module/event {:note 51 :fxt 0xc :fxp 0x40})
                                 (module/event {})]}
               ;; Channel 0 repeats pattern 0's channel-0 track; channel 1 differs.
               {:rows 2 :events [(module/event {:note 49 :ins 1 :vol 64})
                                 (module/event {:note 60 :ins 1})
                                 (module/event {:note 51 :fxt 0xc :fxp 0x40})
                                 (module/event {})]}]
    :samples [{:name "a" :data [1 2 3]}
              {:name "b" :data [-7 7] :loop-start 0 :loop-end 2 :volume 32
               :flags #{:loop :16-bit}}]
    :instruments [{:name "i" :volume 64 :fadeout 100
                   :keymap [[0 0] [1 1]]
                   :subinstruments [{:sample 0 :volume 64}
                                    {:sample 1 :volume 32 :nna :continue
                                     :dct :note :dca :fade}]
                   :volume-envelope {:flags #{:on :sustain} :scale 2
                                     :sustain 1
                                     :points [[0 64] [10 32] [20 0]]}}]}))

(deftest the-header-round-trips
  (let [packed (pack/pack (fixture))
        header (pack/header packed)]
    (is (= 4 (:format header)) "the XM format id")
    (is (= (module/quirk-mask #{:ft2-env :marker}) (:quirks header)))
    (is (= (module/flow-mode-mask #{:jump-no-row-set}) (:flow-mode header))
        "the flow mode goes over as the mask its keyword set names")
    (is (= 1 (:read-event-type header))
        "the index into `module/event-types`, not the keyword — FT2 is 1")
    (is (= (module/flag-mask #{:linear-frequency :instrument-mode}) (:flags header)))
    (is (= 6 (:initial-speed header)))
    (is (= 125 (:initial-bpm header)))
    (is (= 64 (:global-volume header)))
    (is (= 2 (:channels header)))
    (is (= 3 (:order-length header)))
    (is (= 2 (:end-order header)) "the end marker is the last order")
    (is (= 2 (:pattern-count header)))
    (is (= 3 (:track-count header))
        "four channels' tracks, one pair shared, so three stored")
    (is (= 1 (:instrument-count header)))
    (is (= 2 (:sample-count header)))
    (is (= 21 (:pcm-frames header)))
    (is (= pack/header-version (:version header)))))

(deftest the-order-table-keeps-its-markers
  (let [packed (pack/pack (fixture))]
    (is (= [0 1 module/order-end] (mapv #(pack/order packed %) (range 3))))))

(deftest identical-tracks-across-patterns-are-stored-once
  (let [packed (pack/pack (fixture))
        first-pattern (pack/pattern packed 0)
        second-pattern (pack/pattern packed 1)]
    (is (= 2 (:rows first-pattern)))
    (is (= 2 (count (:track-offsets first-pattern))))
    (is (= (first (:track-offsets first-pattern))
           (first (:track-offsets second-pattern)))
        "the repeated channel-0 track is one stored track")
    (is (not= (second (:track-offsets first-pattern))
              (second (:track-offsets second-pattern)))
        "a differing channel-1 track is its own stored track")
    (is (= 3 (:track-count (:meta packed))))))

(deftest events-round-trip-through-the-track-region
  (let [packed (pack/pack (fixture))]
    (is (= (module/event {:note 49 :ins 1 :vol 64})
           (pack/event packed 0 0 0)))
    (is (= (module/event {:note 51 :fxt 0xc :fxp 0x40})
           (pack/event packed 0 0 1)))
    (is (= (module/event {:note 50 :ins 1 :vol 32})
           (pack/event packed 0 1 0)))
    (is (= 0 (pack/event-field packed 0 1 1 :note))
        "the empty event below a note is all zeros")))

(deftest the-pcm-pool-brackets-every-sample-with-guard-frames
  (let [packed (pack/pack (fixture))
        first-sample (pack/sample packed 0)
        second-sample (pack/sample packed 1)
        offset (long (:pcm-offset first-sample))
        length (long (:length first-sample))]
    (is (= pack/guard-frames offset)
        "the first sample starts after its own leading guard")
    (is (= [1 1 1 1] (mapv #(pack/pcm-frame packed (+ (- offset pack/guard-frames) %))
                           (range pack/guard-frames)))
        "the later frames of the leading guard repeat the *first* frame")
    (is (= [1 2 3] (mapv #(pack/pcm-frame packed (+ offset %)) (range length))))
    (is (= [3 3 3 3] (mapv #(pack/pcm-frame packed (+ offset length %))
                           (range pack/guard-frames)))
        "the trailing guard repeats the *last* frame")
    (is (= (+ offset length pack/guard-frames)
           (- (long (:pcm-offset second-sample)) pack/guard-frames))
        "the next sample's guard begins where this sample's ends")
    (is (= [-7 -7 -7 -7] (mapv #(pack/pcm-frame packed
                                                (+ (- (long (:pcm-offset second-sample))
                                                      pack/guard-frames)
                                                   %))
                               (range pack/guard-frames)))
        "the second sample's leading guard repeats its own first frame")
    (is (= 21 (:pcm-frames (:meta packed))))))

(deftest sample-headers-and-flags-round-trip
  (let [packed (pack/pack (fixture))
        second-sample (pack/sample packed 1)]
    (is (= 2 (:length second-sample)))
    (is (= 0 (:loop-start second-sample)))
    (is (= 2 (:loop-end second-sample)))
    (is (= 8363 (:c2spd second-sample)) "the default tuning")
    (is (nil? (:volume second-sample)) "a sample carries no volume; the sub does")
    (is (= (module/bit-mask module/sample-flags #{:loop :16-bit})
           (:flags second-sample)))))

(deftest an-instrument-carries-its-keymap-subs-and-envelopes
  (let [packed (pack/pack (fixture))
        instrument (pack/instrument packed 0)]
    (is (= 64 (:volume instrument)))
    (is (= 100 (:fadeout instrument)))
    (is (= 2 (:subinstrument-count instrument)))
    (is (= 2 (:keymap-length instrument)))
    (is (= [0 0] (pack/keymap-entry packed 0 0)))
    (is (= [1 1] (pack/keymap-entry packed 0 1)))
    (is (= 64 (:volume (pack/subinstrument packed 0 0))))
    (is (= 32 (:volume (pack/subinstrument packed 0 1))))
    (is (= 1 (:sample (pack/subinstrument packed 0 1))))
    (is (= 1 (:nna (pack/subinstrument packed 0 1))) "`:continue` is code 1")
    (is (= 1 (:dct (pack/subinstrument packed 0 1))) "`:note` is code 1")
    (is (= 3 (:dca (pack/subinstrument packed 0 1))) "`:fade` is code 3")
    (let [envelope (pack/envelope packed 0 0)]
      (is (= (module/bit-mask module/envelope-flags #{:on :sustain}) (:flags envelope)))
      (is (= 3 (:point-count envelope)))
      (is (= 2 (:scale envelope)))
      (is (= 1 (:sustain envelope)))
      (is (= [0 64] (pack/envelope-point packed 0 0 0)))
      (is (= [20 0] (pack/envelope-point packed 0 0 2))))
    (is (= -1 (:points-offset (pack/envelope packed 0 1)))
        "an instrument with no pan envelope points at no points")))

(deftest region-types-follow-the-layout
  (let [packed (pack/pack (fixture))]
    (is (= :i16 (get-in packed [:types :pcm])) "the pool is the one sample region")
    (doseq [region (keys (dissoc (:types packed) :pcm))]
      (is (= :i32 (get-in packed [:types region]))
          (str (name region) " is exact integer metadata")))))

(deftest a-zero-length-sample-takes-no-pool-room
  (let [packed (pack/pack (module/module
                           {:format :mod :channels 1 :orders [0]
                            :patterns [{:rows 1 :tracks [[]]}]
                            :samples [{:name "empty" :data []}
                                      {:name "one" :data [5]}]}))]
    (is (= 0 (:length (pack/sample packed 0))))
    (is (= 0 (:pcm-offset (pack/sample packed 0)))
        "an empty sample is a cursor, not a region")
    (is (= pack/guard-frames (:pcm-offset (pack/sample packed 1))))
    (is (= 9 (:pcm-frames (:meta packed))) "one padded frame and its two guards")))

(deftest a-stereo-sample-puts-two-values-per-frame-in-the-pool
  ;; A sample's `:length` counts frames, but its data holds two values per frame
  ;; when it is stereo — so the pool, which counts values, takes twice the
  ;; length while the sample header still reports frames for a kernel to double.
  (let [packed (pack/pack (module/module
                           {:format :it :channels 1 :orders [0]
                            :patterns [{:rows 1 :tracks [[]]}]
                            :samples [{:name "s" :data [1 2 3 4] :flags #{:stereo}}]}))
        sample (pack/sample packed 0)
        offset (long (:pcm-offset sample))]
    (is (= 2 (:length sample)) "two frames")
    (is (= [1 2 3 4] (mapv #(pack/pcm-frame packed (+ offset %)) (range 4)))
        "the pool holds the interleaved values as they came")
    (is (= (+ 4 (* 2 pack/guard-frames)) (:pcm-frames (:meta packed)))
        "four values and their two guards")))
