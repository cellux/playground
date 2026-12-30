(ns omkamra.xmp.formats.it-test
  "Impulse Tracker parsing, and the decompressor it depends on.

  The IT214/IT215 code is the one piece of this parser that cannot be checked by
  reading the file format: it is a bit-level delta code whose tables are only
  written down in the trackers' own source. So its test is a *golden* one — the
  expected frames below were produced by `libxmp`'s `itsex.c` itself, and
  `itsex-golden` is the whole of the evidence that the port is faithful."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.xmp.bytes :as bytes]
            [omkamra.xmp.formats.it :as it]
            [omkamra.xmp.formats.itsex :as itsex]
            [omkamra.xmp.module :as module]
            [omkamra.xmp.tests.fixtures :as fixtures]))

;; ---------------------------------------------------------------------------
;; The compressed sample code
;; ---------------------------------------------------------------------------

(def ^:private itsex-block
  "One compressed block, read four ways.

  The bytes are arbitrary; what makes them a test is that `itsex.c` decodes them
  to exactly the vectors below. They reach the decoder's escape tables — where
  the field's width changes mid-stream — which real samples do and a
  hand-written stream would not."
  [94 0 3 111 45 92 231 223 69 200 148 168 236 168 136 47 247 144 84 128 246
   200 22 162 202 4 119 216 213 199 83 20 105 173 169 130 54 158 179 178 226
   126 83 112 80 175 31 167 184 42 22 6 67 150 187 140 208 88 157 27 229 133 15
   34 161 104 239 55 83 163 196 57 8 4 127 103 186 170 133 29 77 224 237 95 88
   179 197 150 208 19 135 180 76 213 83 244])

(def ^:private itsex-frames 32)

(def ^:private itsex-8-214
  [7 2 8 9 7 1 4 3 2 0 2 4 8 14 8 12 16 21 27 34 38 43 47 43 50 43 38 45 65 66
   42 39])

(def ^:private itsex-8-215
  [7 9 17 26 33 34 38 41 43 43 45 49 57 71 79 91 107 128 155 189 227 14 61
   104 154 197 235 24 89 155 197 236])

(def ^:private itsex-16-214
  [6 7 5 -1 2 1 0 -2 0 2 6 12 6 10 14 19 25 32 36 41 45 41 48 41 36 43 21 21 9
   39 11 -8])

(def ^:private itsex-16-215
  [6 13 18 17 19 20 20 18 18 20 26 38 44 54 68 87 112 144 180 221 266 307 355
   396 432 475 496 517 526 565 576 568])

(def ^:private itsex-buffer
  "The same bytes, as the host buffer the decompressor reads."
  (fixtures/->bytes itsex-block))

(defn- unsigned-bytes
  [values]
  (mapv #(bit-and 0xff (long %)) values))

(deftest itsex-golden
  (testing "eight bits, both variants"
    (is (= itsex-8-214 (unsigned-bytes (first (itsex/decompress-8 itsex-buffer 0 itsex-frames false)))))
    (is (= itsex-8-215 (unsigned-bytes (first (itsex/decompress-8 itsex-buffer 0 itsex-frames true))))))
  (testing "sixteen bits, both variants"
    (is (= itsex-16-214 (vec (first (itsex/decompress-16 itsex-buffer 0 itsex-frames false)))))
    (is (= itsex-16-215 (vec (first (itsex/decompress-16 itsex-buffer 0 itsex-frames true))))))
  (testing "and the stream ends where the next channel would begin"
    (is (= 96 (second (itsex/decompress-8 itsex-buffer 0 itsex-frames false))))
    (is (= 96 (second (itsex/decompress-16 itsex-buffer 0 itsex-frames false))))))

(deftest itsex-exhausted
  (testing "a stream that ends early is padded with silence, not an error"
    (let [frames (first (itsex/decompress-8 itsex-buffer 0 512 false))]
      (is (= 512 (count frames)))
      (is (= itsex-8-214 (unsigned-bytes (take itsex-frames frames))))
      (is (some zero? (drop itsex-frames frames)))))
  (testing "an offset with no block at all is all silence"
    (is (every? zero? (vec (first (itsex/decompress-16 itsex-buffer
                                                       (bytes/byte-count itsex-buffer)
                                                       64 false)))))))

;; ---------------------------------------------------------------------------
;; Recognition and refusal
;; ---------------------------------------------------------------------------

(deftest it-probe
  (is (= :it (it/probe (fixtures/it-file {}))))
  (is (nil? (it/probe (fixtures/->bytes (repeat 192 0)))))
  (is (nil? (it/probe (fixtures/->bytes [73 77 80 77])))))

(defn- refusal-of
  "The `ex-data` of the failure parsing `buffer` caused, or nil."
  [buffer]
  (ex-data (try (it/parse buffer) (catch Exception e e))))

(defn- refusal
  "What a parser refused `options` for, as `[error feature]`."
  [options]
  (let [data (refusal-of (fixtures/it-file options))]
    [(:xmp/error data) (:feature data)]))

(deftest it-refusals
  (testing "something else entirely"
    (is (= :unsupported-format (:xmp/error (refusal-of (fixtures/->bytes (repeat 192 0)))))))
  (testing "an order count past what a player holds"
    (let [buffer (assoc (vec (concat (mapv int "IMPM") (repeat 188 0))) 32 0xff 33 0xff)]
      (is (= :corrupt-header (:xmp/error (refusal-of (fixtures/->bytes buffer)))))))
  (testing "a pattern pointer past the end of the file"
    (let [buffer (fixtures/it-file {:cmwt 0x0214 :patterns [[[{:channel 0 :note 49}]]]})
          patched (assoc (mapv #(bytes/byte-at buffer %) (range (bytes/byte-count buffer)))
                         192 0xff 193 0xff)]
      (is (= :truncated (:xmp/error (refusal-of (fixtures/->bytes patched)))))))
  (testing "version below 2.00 with an instrument layer"
    (is (= [:unsupported-feature :it-version-1xx]
           (refusal {:cmwt 0x0100 :instruments [{}] :samples [{}]}))))
  (testing "…but a sample-only file of the same version is read"
    (let [module (it/parse (fixtures/it-file {:cmwt 0x0100 :flags 0x09
                                              :samples [{:length 4 :data [0 0 0 0]}]}))]
      (is (module/valid? module))
      (is (= module/ntsc-c4-rate (:c4-rate module))
          "Impulse Tracker is a PC tracker: `it_load.c` sets the NTSC rate")
      (is (= 1 (count (:instruments module))))))
  (testing "a ModPlug ADPCM4 sample"
    (is (= [:unsupported-feature :adpcm-sample]
           (refusal {:samples [{:convert 0xff :length 4 :data [0 0 0 0]}]}))))
  (testing "counts no pointer table can address"
    (is (= :corrupt-header (:xmp/error (refusal-of
                                        (fixtures/it-file {:flags 0x09
                                                           :declared-counts {:insnum 300}}))))))
  (testing "a global volume past its base"
    (is (= :corrupt-header (:xmp/error (refusal-of (fixtures/it-file {:gv 200})))))))

(deftest it-midi-macro-table
  ;; The table `load_it_midi_config` reads when an IT header sets either MIDI
  ;; flag (D63). `it_smooth_macro.it` is the corpus file that carries one; this
  ;; builds its own so the reader is checked without it.
  (let [macros {:param (assoc (vec (repeat 16 "")) 0 "F0F000z" 1 "F0F001z")
                :fixed (assoc (vec (repeat 128 "")) 0 "F0F002z")}]
    (testing "a file with the flag carries the table"
      (let [module (it/parse (fixtures/it-file {:flags 0x89 :midi-macros macros
                                                :patterns [[[]]]}))]
        (is (module/valid? module))
        (is (= "F0F000z" (get-in module [:midi-macros :param 0])))
        (is (= "F0F001z" (get-in module [:midi-macros :param 1])))
        (is (= "" (get-in module [:midi-macros :param 2])))
        (is (= 128 (count (get-in module [:midi-macros :fixed]))))
        (is (= "F0F002z" (get-in module [:midi-macros :fixed 0])))))
    (testing "the special flag carries one too, with the header flag clear"
      (let [module (it/parse (fixtures/it-file {:flags 0x09 :special 0x08
                                                :midi-macros macros
                                                :patterns [[[]]]}))]
        (is (= "F0F000z" (get-in module [:midi-macros :param 0])))))
    (testing "a file with neither flag has no table"
      (let [module (it/parse (fixtures/it-file {:flags 0x09 :patterns [[[]]]}))]
        (is (nil? (:midi-macros module)))))
    (testing "a table the file is too short for is a load failure"
      ;; No patterns or samples, so the table is the tail of the file and eight
      ;; bytes off the end cut into it.
      (let [buffer (fixtures/it-file {:flags 0x89 :midi-macros macros})
            short (subvec (vec buffer) 0 (- (count buffer) 8))]
        (is (= :truncated (:xmp/error (refusal-of (fixtures/->bytes short)))))))))

;; ---------------------------------------------------------------------------
;; Header
;; ---------------------------------------------------------------------------

(deftest it-header
  (let [module (it/parse (fixtures/it-file {:name "A Song"
                                            :orders [0 1 2 0xff]
                                            :cwt 0x0217
                                            :cmwt 0x0214
                                            :flags 0x0d
                                            :gv 100
                                            :mv 40
                                            :is 7
                                            :it 140
                                            :patterns [[[]]]}))]
    (is (= "A Song" (:name module)))
    (is (= "Impulse Tracker 2.14v5 IT 2.14" (:type module)))
    (is (= 0x0214 (:tracker-version module)))
    (is (= [0 1 2 0xff] (:orders module)))
    (is (= 7 (:initial-speed module)))
    (is (= 140 (:initial-bpm module)))
    (is (= 40 (:master-volume module)))
    (is (= #{:linear-frequency :instrument-mode :stereo} (:flags module)))
    (testing "an IT measures its global volume against 128, not 64"
      (is (= 100 (:global-volume module)))
      (is (= 128 (:global-volume-base module))))))

(deftest it-flags-and-quirks
  (let [module (it/parse (fixtures/it-file {:flags 0x0d :cmwt 0x0214}))]
    (is (= #{:linear-frequency :instrument-mode :stereo} (:flags module)))
    (is (contains? (:quirks module) :vib-half))
    (is (contains? (:quirks module) :vib-inverse))
    (is (contains? (:quirks module) :arpeggio-mem))
    (is (contains? (:quirks module) :ins-vol))
    (is (not (contains? (:quirks module) :it-old-fx))))
  (testing "old effects invert the vibrato quirks"
    (let [module (it/parse (fixtures/it-file {:flags 0x1d :cmwt 0x0214}))]
      (is (contains? (:quirks module) :it-old-fx))
      (is (not (contains? (:quirks module) :vib-half)))
      (is (not (contains? (:quirks module) :vib-in-all)))))
  (testing "a GXX-linked file takes the instrument volume"
    (is (contains? (:quirks (it/parse (fixtures/it-file {:flags 0x2d :cmwt 0x0214})))
                   :pre-env))
    (is (contains? (:quirks (it/parse (fixtures/it-file {:flags 0x0d :cmwt 0x0214})))
                   :uni-slide)))
  (testing "a sample-only file has no virtual channels to reset"
    (let [module (it/parse (fixtures/it-file {:flags 0x09 :cmwt 0x0214}))]
      (is (not (contains? (:quirks module) :virtual)))
      (is (not (contains? (:quirks module) :reset-channel)))
      (is (not (contains? (:flags module) :instrument-mode))))))

(deftest it-version-selects-a-flow-mode
  ;; The version says which loop semantics the file was written for, which the
  ;; scanner needs and the engine's flow handlers read. The pre-2.00 modes are
  ;; only reachable for a *sample-only* file, because a file of the same version
  ;; with an instrument layer uses a layout this parser refuses.
  (let [flow (fn [cwt cmwt]
               (:flow-mode (it/parse (fixtures/it-file
                                      {:cwt cwt :cmwt cmwt :flags 0x0d
                                       :orders [0] :patterns [[]]}))))
        sample-flow (fn [cwt]
                      (:flow-mode (it/parse (fixtures/it-file
                                             {:cwt cwt :cmwt cwt :flags 0x09
                                              :orders [0] :patterns [[]]
                                              :samples [{:length 4 :data [0 0 0 0]}]}))))]
    (is (= module/flow-it-210 (flow 0x0217 0x0214)) "2.14 and later")
    (is (= module/flow-it-200 (sample-flow 0x0205))
        "2.00–2.09 delays a break after a loop jump, but not a jump")
    (is (= module/flow-it-104 (sample-flow 0x0110)) "1.04–1.15 loops per-channel")
    (is (= module/flow-it-100 (sample-flow 0x0102)) "before 1.04 loops were global")
    (is (= module/flow-it-210 (flow 0x5000 0x0214))
        "a tracker major of 5 (OpenMPT) keeps 2.10's loops however old it says")
    (is (not (contains? (flow 0x0217 0x0214) :loop-pattern-reset))
        "Impulse Tracker never resets a loop target on a pattern change")
    (is (= :it (:read-event-type (it/parse (fixtures/it-file {:orders [0]
                                                              :patterns [[]]})))))
    (testing "ModPlug's own files, which its pre-amp flag also identifies"
      (is (= module/flow-mpt-116 (flow 0x0217 0x0200))
          "a 2.00 header claiming cwt 2.17 is ModPlug 1.16")
      (is (= module/flow-mpt-116 (flow 0x0888 0x0214)) "and OpenMPT 1.17 is"))))

(deftest it-channels
  (testing "only the channels the patterns use are kept"
    (let [module (it/parse (fixtures/it-file {:cmwt 0x0214
                                              :patterns [[[{:channel 0}]]]
                                              :samples [{}]}))]
      (is (= 1 (:channels module)))
      (is (= 1 (count (:channel-defaults module))))))
  (testing "a wider pattern widens the module"
    (let [module (it/parse (fixtures/it-file {:cmwt 0x0214
                                              :patterns [[[{:channel 5 :note 49}]]]
                                              :samples [{}]}))]
      (is (= 6 (:channels module)))))
  (testing "pan, volume, surround and mute come from the header's two tables"
    (let [pans (assoc (vec (repeat 64 0x20)) 0 0x00 1 0x40 2 0x64 3 0xa0)
          volumes (assoc (vec (repeat 64 64)) 1 32)
          module (it/parse (fixtures/it-file {:cmwt 0x0214
                                              :channel-pans pans
                                              :channel-volumes volumes
                                              :patterns [[[{:channel 3}]]]
                                              :samples [{}]}))
          defaults (mapv #(select-keys % [:pan :volume :flags]) (:channel-defaults module))]
      (is (= [{:pan 0x00 :volume 64 :flags #{}}
              {:pan 0xff :volume 32 :flags #{}}
              {:pan 255 :volume 64 :flags #{:surround}}
              {:pan 0x80 :volume 64 :flags #{:mute}}]
             defaults)))))

;; ---------------------------------------------------------------------------
;; Samples
;; ---------------------------------------------------------------------------

(defn- sample-module
  "A sample-only module with one sample, so a test can say one thing about one
  sample."
  [sample]
  (it/parse (fixtures/it-file {:cmwt 0x0214 :flags 0x09 :samples [sample]
                               :patterns [[[{:channel 0}]]]})))

(defn- only-sample
  [sample]
  (first (:samples (sample-module sample))))

(defn- only-sub
  [module]
  (first (:subinstruments (first (:instruments module)))))

(deftest it-sample-mode-instruments
  (let [module (sample-module {:name "kick" :length 4 :vol 32 :gvl 40
                               :c5spd 8363 :dfp 0x80 :data [0 0 0 0]})
        sub (only-sub module)]
    (is (= 1 (count (:instruments module))))
    (is (= "kick" (:name (first (:instruments module)))) "named after its sample")
    (is (= 0 (:sample sub)))
    (is (= 32 (:volume sub)))
    (is (= 40 (:global-volume sub)))
    (is (= 0 (:pan sub)) "a pan byte with the high bit set names the sample's own")
    (is (= [0 0] [(:transpose sub) (:finetune sub)])))
  (testing "a sample with no frames gets no subinstrument, so it cannot sound"
    (let [module (sample-module {:length 0})]
      (is (= 1 (count (:instruments module))))
      (is (= [] (:subinstruments (first (:instruments module))))))))

(deftest it-sample-tuning
  (testing "c5spd becomes the subinstrument's transpose and finetune"
    (let [sub (only-sub (sample-module {:length 4 :c5spd 16726 :data [0 0 0 0]}))]
      (is (= [12 0] [(:transpose sub) (:finetune sub)]))))
  (testing "and the sample still plays at the module's rate, not its own"
    ;; One IT sample can belong to several instruments, so `libxmp` keeps the
    ;; per-sample speed in the transpose and plays every sample at `m->c4rate`
    ;; (`xtra.c5spd` defaults to it and `it_load.c` never assigns it). Storing
    ;; the field as the rate as well plays the sample at its own rate *and*
    ;; transposes it by it: `bookworm.it`'s 22050 samples came out 2.64x sharp.
    (let [module (sample-module {:length 4 :c5spd 22050 :data [0 0 0 0]})
          sub (only-sub module)]
      (is (= [module/ntsc-c4-rate] (distinct (map :c2spd (:samples module)))))
      (is (= [16 100] [(:transpose sub) (:finetune sub)]))))
  (testing "vibrato comes off the sample header, doubled and inverted"
    (let [sub (only-sub (sample-module {:length 4 :vis 5 :vid 3 :vir 0x10 :vit 2
                                        :data [0 0 0 0]}))]
      (is (= 5 (:vibrato-rate sub)))
      (is (= 6 (:vibrato-depth sub)))
      (is (= 2 (:vibrato-waveform sub)))
      (is (= 0x77 (:vibrato-sweep sub))))))

(deftest it-sample-pcm
  (testing "signed and unsigned, eight bits"
    (is (= [0 -32768 32512] (vec (:data (only-sample {:length 3 :flags 0x11
                                                      :data [0 0x80 0x7f]})))))
    (is (= [0 256 -256] (vec (:data (only-sample {:length 3 :flags 0x11 :convert 0
                                                  :data [0x80 0x81 0x7f]}))))))
  (testing "signed and unsigned, sixteen bits"
    (is (= [1 -1] (vec (:data (only-sample {:length 2 :flags 0x13
                                            :data [1 0 0xff 0xff]})))))
    (is (= [-32767 32767] (vec (:data (only-sample {:length 2 :flags 0x13 :convert 0
                                                    :data [1 0 0xff 0xff]}))))))
  (testing "a sample the file declares but does not store is empty"
    (is (= 0 (count (:data (only-sample {:length 4 :flags 0x10 :data []})))))))

(deftest it-sample-loops
  (testing "a loop past the end of the sample is dropped, not clamped"
    (is (not (contains? (:flags (only-sample {:length 4 :flags 0x11
                                              :loop-begin 0 :loop-end 400
                                              :data [0 0 0 0]}))
                        :loop))))
  (testing "a loop that encloses nothing is dropped"
    (is (not (contains? (:flags (only-sample {:length 4 :flags 0x11
                                              :loop-begin 3 :loop-end 3
                                              :data [0 0 0 0]}))
                        :loop))))
  (testing "a loop that fits is kept, with its bidirectional flag"
    (is (= #{:loop :loop-bidir} (set (:flags (only-sample {:length 4 :flags 0x51
                                                           :loop-begin 1 :loop-end 2
                                                           :data [0 0 0 0]}))))))
  (testing "the sustain range is the sample's own, not an envelope's"
    (let [sample (only-sample {:length 4 :flags 0x31
                               :sustain-begin 1 :sustain-end 3
                               :data [0 0 0 0]})]
      (is (= 1 (:sustain-start sample)))
      (is (= 3 (:sustain-end sample)))
      (is (contains? (:flags sample) :sustain-loop)))))

(deftest it-stereo-samples
  (testing "two contiguous channels, left first, woven into the pool"
    (let [sample (only-sample {:length 3 :flags (bit-or 0x01 0x04)
                               :data [0 0x80 0x7f  10 20 30]})]
      (is (= [0 2560 -32768 5120 32512 7680] (vec (:data sample)))
          "signed 8-bit: 0x80 is -128 and 10 is 10")
      (is (= 3 (:length sample)) "the length counts frames, not the pool's values")
      (is (= 6 (module/frame-count (:data sample))))
      (is (contains? (:flags sample) :stereo))
      (is (= 2 (module/channels sample)))))
  (testing "and a loop is still in frames"
    (let [sample (only-sample {:length 4 :flags (bit-or 0x01 0x04 0x10)
                               :loop-begin 1 :loop-end 3
                               :data [0 0 0 0  0 0 0 0]})]
      (is (= 1 (:loop-start sample)))
      (is (= 3 (:loop-end sample)))
      (is (contains? (:flags sample) :loop))))
  (testing "a compressed stereo sample is two streams, one after the other"
    (let [sample (only-sample {:length itsex-frames
                               :flags (bit-or 0x01 0x02 0x04 0x08)
                               :data (vec (concat itsex-block itsex-block))})]
      (is (= (vec (mapcat (fn [[left right]] [left right])
                          (map vector itsex-16-214 itsex-16-214)))
             (vec (:data sample))))
      (is (= itsex-frames (:length sample))))))

(deftest it-compressed-samples
  (testing "a compressed sample reads through the block code"
    (let [sample (only-sample {:length itsex-frames
                               :flags (bit-or 0x01 0x02 0x08)
                               :data (vec itsex-block)})]
      (is (= itsex-16-214 (vec (:data sample))))
      (is (= itsex-frames (:length sample)))))
  (testing "and the IT215 variant is a different decode of the same bytes"
    (let [sample (only-sample {:length itsex-frames
                               :flags (bit-or 0x01 0x02 0x08)
                               :convert (bit-or 1 4)
                               :data (vec itsex-block)})]
      (is (= itsex-16-215 (vec (:data sample))))))
  (testing "an eight-bit compressed sample is scaled into the pool's width"
    (let [sample (only-sample {:length itsex-frames
                               :flags (bit-or 0x01 0x08)
                               :data (vec itsex-block)})]
      (is (= (mapv #(* 256 (bytes/signed-byte (bit-and 0xff (long %)))) itsex-8-214)
             (vec (:data sample)))))))

;; ---------------------------------------------------------------------------
;; Instruments
;; ---------------------------------------------------------------------------

(def ^:private two-sample-instrument
  "Keys 0–59 play sample 0 and 60–119 sample 1, each a note twelve semitones
  above the key."
  {:name "piano"
   :gbv 128
   :dfp 0x20
   :fadeout 100
   :nna 3
   :dct 2
   :dca 1
   :ifc 60
   :ifr 30
   :rp 1
   :rv 2
   :keys (mapv (fn [key] [(+ key 12) (if (< key 60) 1 2)]) (range 120))})

(defn- instrument-module
  [instrument samples]
  (it/parse (fixtures/it-file {:cmwt 0x0214
                               :patterns [[[{:channel 0}]]]
                               :instruments [instrument]
                               :samples samples})))

(def ^:private two-samples
  [{:length 4 :c5spd 8363 :data [0 0 0 0]}
   {:length 4 :c5spd 8363 :data [0 0 0 0]}])

(deftest it-instruments
  (let [module (instrument-module two-sample-instrument two-samples)
        instrument (first (:instruments module))
        subs (:subinstruments instrument)
        keymap (:keymap instrument)]
    (is (= "piano" (:name instrument)))
    (is (= 6400 (:fadeout instrument)) "a fadeout is stored shifted")
    (is (= 64 (:volume instrument)) "gbv 128 halves to 64")
    (is (= 2 (count subs)) "two keys name two different samples")
    (is (= 121 (count keymap)))
    (testing "a key names a subinstrument and a transpose"
      (is (= [0 12] (nth keymap 0)))
      (is (= [0 12] (nth keymap 59)))
      (is (= [1 12] (nth keymap 60)))
      (is (= [0 0] (nth keymap 120)) "the key past the table keeps libxmp's zero"))
    (testing "the instrument's own fields"
      (is (= 1 (:sample (nth subs 1))))
      (is (= 128 (:pan (first subs))) "dfp 0x20 * 4")
      (is (= :fade (:nna (first subs))))
      (is (= :sample (:dct (first subs))))
      (is (= :off (:dca (first subs))) "IT's DCA 1 is “off”, not “cut”")
      (is (= 60 (:initial-filter-cutoff (first subs))))
      (is (= 30 (:initial-filter-resonance (first subs))))
      (is (= 258 (:random-variation (first subs))) "rp << 8 | rv"))))

(deftest it-instruments-without-samples
  (testing "a subinstrument naming a sample the file does not hold is silent"
    (let [module (instrument-module {:keys (mapv (fn [key] [(+ key 12) 6]) (range 120))}
                                    [{}])
          sub (only-sub module)]
      (is (= 0 (:volume sub)))
      (is (= 0 (:transpose sub)))))
  (testing "a sample that is present but empty still contributes its volume"
    (let [module (instrument-module {:keys (mapv (fn [key] [(+ key 12) 1]) (range 120))}
                                    [{}])
          sub (only-sub module)]
      (is (= 64 (:volume sub)) "the sample header's own default volume")
      (is (= 0 (:length (first (:samples module))))))))

(deftest it-instrument-default-pan
  (testing "a sample overrides the instrument's pan only when its byte says to"
    (let [module (instrument-module {:dfp 0x20 :keys (vec (repeat 120 [12 1]))}
                                    [{:length 4 :dfp 0x90 :data [0 0 0 0]}])]
      (is (= 64 (:pan (only-sub module))) "(0x90 & 0x7f) * 4")))
  (testing "and leaves it alone when it does not"
    (let [module (instrument-module {:dfp 0x20 :keys (vec (repeat 120 [12 1]))}
                                    [{:length 4 :dfp 0x20 :data [0 0 0 0]}])]
      (is (= 128 (:pan (only-sub module)))))))

(defn- envelope-module
  "One instrument naming one sample, with the envelopes the test asks for."
  [instrument]
  (instrument-module (assoc instrument :keys (vec (repeat 120 [12 1])))
                     [{:length 4 :data [0 0 0 0]}]))

(deftest it-envelopes
  (let [instrument (first (:instruments
                           (envelope-module
                            {:volume-envelope {:flags 0x03 :points [[0 64] [10 0]]
                                               :loop-start 0 :loop-end 1}
                             :pan-envelope {:flags 0x01 :points [[0 0] [10 32]]}
                             :frequency-envelope {:flags 0x01 :points [[0 0] [10 4]]}})))]
    (testing "the volume envelope keeps its own flags and its loop"
      (is (= #{:on :loop} (:flags (:volume-envelope instrument))))
      (is (= [[0 64] [10 0]] (:points (:volume-envelope instrument))))
      (is (= 1 (:loop-end (:volume-envelope instrument)))))
    (testing "a pan envelope is centred: its values are shifted by 32"
      (is (= [[0 32] [10 64]] (:points (:pan-envelope instrument)))))
    (testing "a pitch envelope is in hundredths of a semitone, and is not a filter"
      (is (= [[0 0] [10 200]] (:points (:frequency-envelope instrument))))
      (is (not (contains? (:flags (:frequency-envelope instrument)) :filter))))))

(deftest it-filter-envelope
  (let [instrument (first (:instruments
                           (envelope-module
                            {:frequency-envelope {:flags 0x81 :points [[0 0] [10 4]]}})))
        envelope (:frequency-envelope instrument)]
    (is (contains? (:flags envelope) :filter))
    (is (= [[0 128] [10 144]] (:points envelope)) "(y + 32) * 4")))

(deftest it-envelope-edge-cases
  (testing "an envelope that is on but names no points gets one at the origin"
    (let [instrument (first (:instruments
                             (envelope-module {:volume-envelope {:flags 0x01
                                                                 :points []}})))]
      (is (= [[0 0]] (:points (:volume-envelope instrument))))))
  (testing "a sustain loop is both a sustain and a loop"
    (let [instrument (first (:instruments
                             (envelope-module
                              {:volume-envelope {:flags 0x05
                                                 :points [[0 64] [4 32] [8 0]]
                                                 :sustain-start 1 :sustain-end 2}})))
          envelope (:volume-envelope instrument)]
      (is (= #{:on :sustain :sustain-loop} (:flags envelope)))
      (is (= 1 (:sustain envelope)))
      (is (= 2 (:sustain-end envelope)))))
  (testing "a carry flag is carried"
    (let [instrument (first (:instruments
                             (envelope-module {:volume-envelope {:flags 0x09
                                                                 :points [[0 64]]}})))]
      (is (contains? (:flags (:volume-envelope instrument)) :carry)))))

(deftest it-tracker-rewrites
  (testing "ModPlug's own version claims are corrected, and its pre-amp applied"
    (let [wide (vec (map (fn [channel] {:channel channel}) (range 32)))
          module (it/parse (fixtures/it-file {:cwt 0x0217 :cmwt 0x0200
                                              :mv 128 :flags 0x0d
                                              :patterns [[wide]]}))]
      (is (= "ModPlug Tracker 1.16 IT 2.14" (:type module)))
      (is (= 0x0214 (:tracker-version module)) "the header's claim is rewritten")
      (is (= 64 (:master-volume module)) "the pre-amp scales it down for 31 channels"))))

;; ---------------------------------------------------------------------------
;; Patterns
;; ---------------------------------------------------------------------------

(defn- parsed-pattern
  "The single pattern of a module whose one pattern is `rows` of cells."
  [rows & [options]]
  (first (:patterns (it/parse (fixtures/it-file (merge {:cmwt 0x0214 :patterns [rows]}
                                                       options))))))

(defn- pattern-of
  "The single pattern of a module whose one pattern is `cells` in one row."
  [cells & [options]]
  (parsed-pattern [cells] options))

(defn- pattern-field
  "One field of the event at `(pattern, channel, row)`, named by
  `omkamra.xmp.module/event-fields`."
  [pattern channel row field]
  (nth (module/pattern-event pattern channel row)
       (module/field-index module/event-fields field)))

(defn- event-of
  "The event a single-cell pattern decodes to."
  [cell]
  (module/pattern-event (pattern-of [cell]) 0 0))

(defn- event-field
  [cell field]
  (nth (event-of cell) (module/field-index module/event-fields field)))

(deftest a-channels-events-keep-the-rows-they-were-stored-on
  ;; An IT pattern stores a row's events and then a zero byte to end the row, so
  ;; a channel with nothing to say on a row must leave that row *empty*. Reading
  ;; a channel's events as a list instead pulls its next event up into the row
  ;; below, which compresses a sparse track onto the top rows — invisible in a
  ;; dense fixture, and then a position jump is read off the wrong row and every
  ;; duration and loop point after it is wrong.
  (let [pattern (parsed-pattern [[{:channel 0 :note 49} {:channel 1 :ins 3}]
                                 []
                                 []
                                 [{:channel 1 :note 61}]
                                 []
                                 [{:channel 0 :note 73}]])]
    (is (= 6 (:rows pattern)))
    (is (= [49 0 0 0 0 73]
           (mapv (fn [row] (pattern-field pattern 0 row :note)) (range 6)))
        "channel 0's first event is on row 0 and its second on row 5, not row 1")
    (is (= [0 0 0 61 0 0]
           (mapv (fn [row] (pattern-field pattern 1 row :note)) (range 6)))
        "and channel 1's rows interleave differently again")
    (is (= 3 (pattern-field pattern 1 0 :ins)))))

(deftest it-notes
  (is (= 49 (pattern-field (pattern-of [{:channel 0 :note 49}]) 0 0 :note)))
  (is (= 0x81 (pattern-field (pattern-of [{:channel 0 :note :key-off}]) 0 0 :note)))
  (is (= 0x82 (pattern-field (pattern-of [{:channel 0 :note :key-cut}]) 0 0 :note)))
  (is (= 0x83 (pattern-field (pattern-of [{:channel 0 :note :key-fade}]) 0 0 :note))))

(deftest it-volume-column
  (testing "a plain volume is stored one higher than it means"
    (is (= 1 (event-field {:channel 0 :vol 0x00} :vol)))
    (is (= 65 (event-field {:channel 0 :vol 0x40} :vol))))
  (testing "anything else is the event's second effect"
    (is (= 0 (event-field {:channel 0 :vol 0x41} :vol)))
    (is (= 0xc2 (event-field {:channel 0 :vol 0x41} :f2t)) "fine volume slide up")
    (is (= 0 (event-field {:channel 0 :vol 0x41} :f2p)))
    (is (= 0x08 (event-field {:channel 0 :vol 0xc0} :f2t)))
    (is (= 0xff (event-field {:channel 0 :vol 0xc0} :f2p)) "192 means full right")
    (is (= 0x03 (event-field {:channel 0 :vol 0xca} :f2t)) "tone portamento")
    (is (= 0xff (event-field {:channel 0 :vol 0xca} :f2p)) "…at the fastest speed")
    (is (= 0x04 (event-field {:channel 0 :vol 0xcb} :f2t)) "vibrato")
    (is (= 0 (event-field {:channel 0 :vol 0xcb} :f2p))))
  (testing "a volume byte that means nothing sets only the volume"
    (is (= 0 (event-field {:channel 0 :vol 0x7d} :vol)))
    (is (= 0 (event-field {:channel 0 :vol 0x7d} :f2t)))))

(deftest it-effect-codes
  (is (= 0xa3 (event-field {:channel 0 :fxt 1 :fxp 0} :fxt)) "A is set speed")
  (is (= 0x0b (event-field {:channel 0 :fxt 2 :fxp 0} :fxt)) "B is jump")
  (is (= 0x8e (event-field {:channel 0 :fxt 3 :fxp 0} :fxt)) "C is break, IT's code")
  (is (= 0x09 (event-field {:channel 0 :fxt 15 :fxp 0} :fxt)) "O is sample offset")
  (is (= 0x80 (event-field {:channel 0 :fxt 13 :fxp 0} :fxt)) "M is channel volume")
  (is (= 0x87 (event-field {:channel 0 :fxt 20 :fxp 0} :fxt)) "T is tempo")
  (is (= 0x08 (event-field {:channel 0 :fxt 24 :fxp 0} :fxt)) "X is set pan")
  (is (= 0xbe (event-field {:channel 0 :fxt 26 :fxp 0} :fxt)) "Z is a MIDI macro")
  (testing "a slot with no code drops the effect and its parameter"
    (is (= 0 (event-field {:channel 0 :fxt 27 :fxp 0x40} :fxt)))
    (is (= 0 (event-field {:channel 0 :fxt 27 :fxp 0x40} :fxp))))
  (testing "an effect number past the table is dropped, and its parameter skipped"
    (is (= 0 (event-field {:channel 0 :fxt 40 :fxp 0x40} :fxt)))))

(deftest it-extended-effects
  (testing "SCx is EX_CUT and SDx is EX_DELAY, and a zero becomes one"
    (is (= 0x0e (event-field {:channel 0 :fxt 19 :fxp 0xc0} :fxt)))
    (is (= 0xc1 (event-field {:channel 0 :fxt 19 :fxp 0xc0} :fxp)))
    (is (= 0xd1 (event-field {:channel 0 :fxt 19 :fxp 0xd0} :fxp))))
  (testing "S1x is glissando and S8x set pan, the nibble in the high half"
    (is (= 0x3a (event-field {:channel 0 :fxt 19 :fxp 0x1a} :fxp)))
    (is (= 0x08 (event-field {:channel 0 :fxt 19 :fxp 0x85} :fxt)))
    (is (= 0x50 (event-field {:channel 0 :fxt 19 :fxp 0x85} :fxp))))
  (testing "S9x is surround and, for ModPlug, reverse"
    (is (= 0x8d (event-field {:channel 0 :fxt 19 :fxp 0x91} :fxt)))
    (is (= 1 (event-field {:channel 0 :fxt 19 :fxp 0x91} :fxp)))
    (is (= 0x8f (event-field {:channel 0 :fxt 19 :fxp 0x9f} :fxt)))
    (is (= 1 (event-field {:channel 0 :fxt 19 :fxp 0x9f} :fxp))))
  (testing "S5x is a panbrello waveform; anything above 3 is dropped whole"
    (is (= 0x8b (event-field {:channel 0 :fxt 19 :fxp 0x52} :fxt)))
    (is (= 2 (event-field {:channel 0 :fxt 19 :fxp 0x52} :fxp)))
    (is (= 0 (event-field {:channel 0 :fxt 19 :fxp 0x54} :fxt)))
    (is (= 0 (event-field {:channel 0 :fxt 19 :fxp 0x54} :fxp))))
  (testing "S2x is the finetune IT has no code for"
    (is (= 0 (event-field {:channel 0 :fxt 19 :fxp 0x2f} :fxt)))
    (is (= 0 (event-field {:channel 0 :fxt 19 :fxp 0x2f} :fxp))))
  (testing "S7x is an instrument function, whose parameter loses its high nibble"
    (is (= 0x83 (event-field {:channel 0 :fxt 19 :fxp 0x73} :fxt)))
    (is (= 3 (event-field {:channel 0 :fxt 19 :fxp 0x73} :fxp))))
  (testing "SEx is a row delay, and a sub-effect with no code is dropped"
    (is (= 0x88 (event-field {:channel 0 :fxt 19 :fxp 0xeb} :fxt)))
    (is (= 0xb (event-field {:channel 0 :fxt 19 :fxp 0xeb} :fxp)))
    (is (= 0 (event-field {:channel 0 :fxt 19 :fxp 0x0f} :fxt)))
    (is (= 0 (event-field {:channel 0 :fxt 19 :fxp 0x0f} :fxp))))
  (testing "Sa x is a high sample offset"
    (is (= 0x8c (event-field {:channel 0 :fxt 19 :fxp 0xa3} :fxt)))
    (is (= 3 (event-field {:channel 0 :fxt 19 :fxp 0xa3} :fxp))))
  (testing "Sb x is a pattern loop"
    (is (= 0x0e (event-field {:channel 0 :fxt 19 :fxp 0xb2} :fxt)))
    (is (= 0x62 (event-field {:channel 0 :fxt 19 :fxp 0xb2} :fxp))))
  (testing "S0x is a filter, for which there is no code"
    (is (= 0 (event-field {:channel 0 :fxt 19 :fxp 0x01} :fxt)))))

(deftest it-effect-edge-cases
  (testing "V past its base is dropped"
    (is (= 0x10 (event-field {:channel 0 :fxt 22 :fxp 0x80} :fxt)))
    (is (= 0 (event-field {:channel 0 :fxt 22 :fxp 0x81} :fxt))))
  (testing "an I of 0x34 is left alone in new-effects mode"
    (is (= 0x34 (event-field {:channel 0 :fxt 9 :fxp 0x34} :fxp))))
  (testing "…and counts from one in old-effects mode"
    (let [pattern (parsed-pattern [[{:channel 0 :fxt 9 :fxp 0x34}]] {:flags 0x1d})]
      (is (= 0x45 (pattern-field pattern 0 0 :fxp))))))

(deftest it-extended-recall
  (testing "S00 recalls the channel's last extended parameter"
    (let [pattern (parsed-pattern [[{:channel 0 :fxt 19 :fxp 0x1a}]
                                   [{:channel 0 :fxt 19 :fxp 0x00}]])]
      (is (= 0x3a (pattern-field pattern 0 0 :fxp)))
      (is (= 0x3a (pattern-field pattern 0 1 :fxp)) "the recall repeats it")))
  (testing "and it survives a row with no effect at all"
    (let [pattern (parsed-pattern [[{:channel 0 :fxt 19 :fxp 0x1a}]
                                   [{:channel 0 :note 30}]
                                   [{:channel 0 :fxt 19 :fxp 0x00}]])]
      (is (= 0x3a (pattern-field pattern 0 2 :fxp))))))

(deftest it-recall-bits
  (let [pattern (parsed-pattern [[{:channel 0 :note 49 :ins 2 :vol 0x40
                                   :fxt 1 :fxp 4}]
                                 [{:channel 0 :recall #{:note :ins :vol :fxt}}]])
        field (fn [index] (nth (module/pattern-event pattern 0 1) index))]
    (is (= 49 (field 0)))
    (is (= 2 (field 1)))
    (is (= 65 (field 2)) "the volume column is re-translated on recall")
    (is (= 0xa3 (field 3)))
    (is (= 4 (field 4)))
    (testing "a recall of nothing sets nothing"
      (let [pattern (parsed-pattern [[{:channel 0 :note 49 :ins 2}]
                                     [{:channel 0 :recall #{:note}}]])]
        (is (= 49 (pattern-field pattern 0 1 :note)))
        (is (= 0 (pattern-field pattern 0 1 :ins)) "instrument is not recalled")))))

(deftest it-pattern-shape
  (testing "a pattern pointer of zero is an empty pattern of 64 rows"
    (let [pattern (first (:patterns (it/parse (fixtures/it-file {:cmwt 0x0214
                                                                 :patterns [nil]}))))]
      (is (= 64 (:rows pattern)))
      (is (= module/no-event (module/pattern-event pattern 0 63)))))
  (testing "a one-row pattern stays one row, and its track is as wide as its row"
    (let [pattern (pattern-of [{:channel 0 :note 49}])]
      (is (= 1 (:rows pattern)))
      (is (= 1 (count (:tracks pattern))))))
  (testing "a row with two channels gets two tracks"
    (let [pattern (pattern-of [{:channel 0 :note 49} {:channel 1 :note 50}])]
      (is (= 2 (count (:tracks pattern))))
      (is (= 50 (pattern-field pattern 1 0 :note))))))
