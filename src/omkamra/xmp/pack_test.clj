(ns omkamra.xmp.pack-test
  "Tests for the flat packed regions: the layout arithmetic, track sharing, and
  the PCM pool's guard frames. The decoders in `omkamra.xmp.pack` are the
  round-trip oracle here — they are also what the scanner reads the same regions
  with."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.tools.reader :as reader]
            [omkamra.xmp.module :as module]
            [omkamra.xmp.pack :as pack]
            [omkamra.xmp.scan :as scan]
            [omkamra.xmp.state :as state]))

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

(deftest the-packer-and-kernel-share-the-region-shapes
  ;; The packer writes by name and the kernel reads by name, both through
  ;; `omkamra.xmp.state`, so a field inserted into a shape moves both at once.
  (testing "each packed region's field vector is its shared layout's"
    (is (= (state/fields state/header-layout) pack/header-fields))
    (is (= (state/fields state/channel-layout) pack/channel-fields))
    (is (= (state/fields state/instrument-layout) pack/instrument-fields))
    (is (= (state/fields state/subinstrument-layout) pack/subinstrument-fields))
    (is (= (state/fields state/envelope-layout) pack/envelope-fields))
    (is (= (state/fields state/sample-layout) pack/sample-fields))
    (is (= (state/fields state/program-layout) pack/program-fields)))
  (testing "the model's event order is the event region's"
    ;; The model cannot depend on a layout namespace, so the two lists are pinned
    ;; here: a packed event is `track-event-size` integers in this order.
    (is (= module/event-fields (state/fields state/event-layout)))
    (is (= (count module/event-fields) pack/track-event-size))))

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

(deftest a-program-is-a-region-the-kernel-follows
  ;; A program is not part of the module — it is what a *scan* of one produced
  ;; (D22) — so it is added to a packed module rather than packed from it. Step
  ;; `n` is `program-size` integers, and the walk is in the region, not in the
  ;; kernel: `:next` is the step to play after this one, and -1 ends it.
  (let [packed (pack/pack (fixture))
        program [[0 0 1 0] [1 0 2 0] [1 3 2 1]]
        times [{:time-ms 0.0} {:time-ms 62.5} {:time-ms 125.0} nil]
        with (pack/with-scan packed {:program program :orders times})]
    (is (= [:order :row :next :restart] pack/program-fields))
    (is (= pack/program-fields scan/step-fields)
        "the scanner writes the fields the region defines, not its own")
    (is (= :i32 (get-in with [:types :program])))
    (is (= 12 (get-in with [:meta :lengths :program])))
    (is (= 3 (get-in with [:meta :program-steps])))
    (is (= {:order 1 :row 3 :next 2 :restart 1} (pack/program-step with 2)))
    (is (nil? (pack/program-step with 3)) "past the end")
    (testing "and the time each order starts, which the clock resets from"
      (is (= :f32 (get-in with [:types :order-times])))
      (is (= 12 (get-in with [:meta :lengths :program])))
      (is (= 4 (get-in with [:meta :lengths :order-times])))
      (is (= [0.0 62.5 125.0 0.0] (vec (get-in with [:regions :order-times])))
          "an order the scan never reached carries zero"))
    (testing "the walk is the scanner's own"
      (is (= (mapv vec program)
             (mapv (fn [step] (let [{:keys [order row next restart]} (pack/program-step with step)]
                                [order row next restart]))
                   (range 3)))))
    (testing "and the module's own regions are untouched"
      (is (= (:regions packed)
             (dissoc (:regions with) :program :order-times))))))

(deftest a-midi-macro-becomes-the-nibble-tokens-the-kernel-walks
  ;; `libxmp` scans a macro one byte at a time; this packer expands it once into
  ;; the nibble stream the kernel walks (D63). The binding this test pins is the
  ;; letter set: hex is *uppercase only*, and the lowercase letters are live
  ;; values — `a`/`b`/`c` are not hex, which is the trap `midi_nibble` itself has.
  (testing "hex digits are literal nibbles, and only uppercase is hex"
    (is (= [15 0 15 0 0 1 16] (pack/midi-macro-tokens "F0F001z")))
    (is (= [] (pack/midi-macro-tokens "de f!"))
        "lowercase d/e/f are not hex; every other byte is skipped"))
  (testing "the live letters carry `midi-live-tokens`' codes"
    (is (= (mapv #(+ pack/midi-live-base (pack/midi-live-tokens %))
                 [:z :n :h :o :m :v :u :x :y :nibble-zero])
           (pack/midi-macro-tokens "znhomvuxyc")))
    (is (= [25 25 25 25] (pack/midi-macro-tokens "abps"))
        "a, b, p and s are one live value — a byte of 0"))
  (testing "the region carries the tokens, with the end token after each"
    (let [packed (pack/pack (module/module
                             {:format :it :channels 1 :orders [0]
                              :patterns [{:rows 1 :tracks [[]]}]
                              :midi-macros
                              {:param (assoc (vec (repeat 16 "")) 0 "F0F000z")
                               :fixed (assoc (vec (repeat 128 "")) 0 "F0F001z")}}))
          region (vec (get-in packed [:regions :midi-macros]))
          base (* pack/midi-macro-size pack/midi-param-count)]
      (is (= :i32 (get-in packed [:types :midi-macros])))
      (is (= (* pack/midi-macro-size pack/midi-macro-count) (count region)))
      (is (= 1 (:has-midi-macros (pack/header packed))))
      (is (= (pack/midi-macro-tokens "F0F000z") (subvec region 0 7)))
      (is (= pack/midi-macro-end (nth region 7)) "the token after the macro ends it")
      (is (= (pack/midi-macro-tokens "F0F001z") (subvec region base (+ base 7)))
          "the fixed macros follow the sixteen parametered ones")))
  (testing "a module with no table gets a table of end tokens and no flag"
    (let [packed (pack/pack (module/module
                             {:format :it :channels 1 :orders [0]
                              :patterns [{:rows 1 :tracks [[]]}]}))
          region (vec (get-in packed [:regions :midi-macros]))]
      (is (= 0 (:has-midi-macros (pack/header packed))))
      (is (every? #(= pack/midi-macro-end %) region)
          "a stray walk would do nothing"))))

;; ---------------------------------------------------------------------------
;; The player bundle's dependency graph (D77)
;; ---------------------------------------------------------------------------

(defn- source-file
  "The source of a namespace, preferring `.cljc`, or nil when it is not here."
  [ns-sym]
  (let [path (str "src/" (-> (str ns-sym)
                             (str/replace "." "/")
                             (str/replace "-" "_")))]
    (first (filter #(.exists (io/file %))
                   [(str path ".cljc") (str path ".clj") (str path ".cljs")]))))

(defn- read-cljs-ns
  "The `ns` form of `file` read for the ClojureScript world, so a `:clj`-only
  `:require` is not mistaken for a runtime one.

  `clojure.core/read` cannot be talked out of the `:clj` branch; tools.reader,
  which the source reader already uses, can."
  [file]
  (with-open [r (java.io.PushbackReader. (io/reader file))]
    (reader/read {:read-cond :allow :features #{:cljs} :eof nil} r)))

(defn- ns-require-namespaces
  [form]
  (mapcat (fn [clause]
            (when (and (seq? clause) (= :require (first clause)))
              (keep (fn [spec]
                      (cond (symbol? spec) spec
                            (vector? spec) (first spec)
                            :else nil))
                    (rest clause))))
          form))

(defn- cljs-require-closure
  "Every project namespace reachable from `roots` through `:require`, as the
  ClojureScript compiler sees it."
  [roots]
  (loop [pending (vec roots)
         seen #{}]
    (if-let [ns-sym (peek pending)]
      (if (contains? seen ns-sym)
        (recur (pop pending) seen)
        (let [deps (when-let [file (source-file ns-sym)]
                     (->> (read-cljs-ns file)
                          ns-require-namespaces
                          (filter #(str/starts-with? (str %) "omkamra."))))]
          (recur (into (pop pending) deps) (conj seen ns-sym))))
      seen)))

(deftest the-packer-pulls-no-compiler-into-a-player-bundle
  ;; `§3.9`'s point: the packer and the kernel share the region shapes through a
  ;; namespace that requires only `omkamra.dsp.layout`, so a player that packs a
  ;; module and reads it bundles neither the compiler nor `malli`/`squint`/`sci`
  ;; (`D77`). `omkamra.xmp.module`'s malli schema is `:clj`-only for the same
  ;; reason.
  (let [closure (cljs-require-closure '[omkamra.xmp.pack])
        forbidden (fn [ns-sym]
                    (let [s (str ns-sym)]
                      (or (= s "omkamra.dsp")
                          (= s "omkamra.dsp.compiler")
                          (= s "omkamra.dsp.descriptor")
                          (= s "omkamra.dsp.linker")
                          (= s "omkamra.dsp.ir")
                          (str/starts-with? s "malli")
                          (str/starts-with? s "squint")
                          (str/starts-with? s "sci"))))]
    (is (contains? closure 'omkamra.xmp.state)
        "the check is looking at a non-empty graph")
    (is (empty? (filter forbidden closure))
        (str "the packer's graph pulls " (pr-str (filter forbidden closure))))))
