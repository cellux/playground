(ns omkamra.xmp.formats.mod
  "The MOD family: ProTracker and Noisetracker (31-sample modules), the
  Startrekker `FLT4`/`FLT8` variant, and 15-sample Ultimate Soundtracker.

  All three share the same 4-byte track event and the same Amiga period→note
  conversion; they differ in how the file announces itself and in how patterns
  are laid out:

  * **ProTracker / FastTracker `xCHN`/`xxCH`** announce themselves with a magic
    at offset 1080 and store `64 × channels × 4` bytes per pattern, row-major.
  * **Startrekker `FLT4`/`FLT8`** announce themselves with `FLT4`/`FLT8` (or
    `EXO4`/`EXO8`). `FLT8` is *paired*: a real 8-channel pattern is two
    4-channel blocks one after the other, and the order table counts blocks, so
    an order entry is halved to find its pattern (`order[i] >> 1`). This is why
    `FLT8` is not just an 8-channel MOD.
  * **Ultimate Soundtracker** has no magic at all: its header is 15 sample
    headers (600 bytes, not 1084). It is recognized by *strict numerical
    heuristics* — a random or corrupt file that happens to be long enough must
    not be mis-parsed as music, so the header values and every pattern event are
    checked.

  A parser either returns a `omkamra.xmp.module` map or throws an `ex-info` with
  `:xmp/error`; it never returns a half-built module. See `omkamra.xmp.bytes`.

  Deliberately out of scope for this first parser: the Soundtracker subtype
  (Ultimate Soundtracker vs Soundtracker IX vs D.O.C.) and its effect
  conversions, and Startrekker's AM-synth extras (which live in a companion file
  the player has no concept of). Both are noted where they would apply."
  (:require [clojure.string :as str]
            [omkamra.xmp.bytes :as bytes]
            [omkamra.xmp.formats.pcm :as pcm]
            [omkamra.xmp.formats.quirks :as quirks]
            [omkamra.xmp.module :as module]))

;; ---------------------------------------------------------------------------
;; Layout constants
;; ---------------------------------------------------------------------------

(def ^:private mod-header-size 1084)

(defn- pattern-start [tracker]
  ;; Digital Tracker writes four more bytes after FA04/FA06/FA08. They
  ;; precede the very first event; every pattern and the PCM move together.
  (+ mod-header-size (if (= :digital-tracker tracker) 4 0)))

(def ^:private st-header-size 600)
(def ^:private sample-header-size 30)
(def ^:private mod-sample-count 31)
(def ^:private st-sample-count 15)
(def ^:private block-bytes 1024)          ; one 4-channel, 64-row pattern block
(def ^:private rows-per-pattern 64)
(def ^:private bytes-per-event 4)
(def ^:private max-channels 32)
(def ^:private max-patterns 128)

;; The periods Ultimate Soundtracker writes, from `st_load.c`. The last fifteen
;; are off-by-one values found in real modules; membership is what the heuristic
;; checks, so both spellings are valid.
(def ^:private st-periods
  [856 808 762 720 678 640 604 570 538 508 480 453
   428 404 381 360 339 320 302 285 269 254 240 226
   214 202 190 180 170 160 151 143 135 127 120 113
   763 679 641 571 539 509 429 340 321 300 286 270
   227 191 162])

(def ^:private st-period-set (set st-periods))

(def ^:private st-max-pattern-errors 22)

;; ---------------------------------------------------------------------------
;; The 4-byte event
;; ---------------------------------------------------------------------------

(def period-base
  "The Amiga period of note 1 (C-0), from libxmp's `PERIOD_BASE`."
  13696.0)

(defn- log2
  [x]
  #?(:clj (/ (Math/log (double x)) (Math/log 2.0))
     :cljs (/ (js/Math.log x) (js/Math.log 2))))

(defn- round
  [x]
  #?(:clj (long (Math/round (double x)))
     :cljs (js/Math.round x)))

(defn period->note
  "The libxmp note number for an Amiga period: `round(12·log2(13696/p)) + 1`,
  and 0 for “no note”.

  This is the one place a period becomes a note, so a file's period and the
  engine's note numbering cannot drift apart. Note 1 is C-0."
  [period]
  (if (<= (long period) 0)
    0
    (inc (round (* 12.0 (log2 (/ period-base (double period))))))))

(defn- disable-continue-fx
  "ProTracker's “effect with parameter 0 continues the last” rule, resolved at
  load time so the engine's effect code sees one spelling (`mod_load.c`'s
  `libxmp_disable_continue_fx`)."
  [fxt fxp]
  (if (zero? (long fxp))
    (case (long fxt)
      0x05 [0x03 0]
      0x06 [0x04 0]
      (0x01 0x02 0x0a) [0x00 0]
      [fxt fxp])
    (if (and (= 0x0e (long fxt)) (or (= 0xa0 (long fxp)) (= 0xb0 (long fxp))))
      [0 0]
      [fxt fxp])))

(defn- decode-protrakter-event
  "One ProTracker track event (`libxmp_decode_protracker_event`). Effect `8x` is
  not a ProTracker effect and is dropped."
  [buffer offset]
  (let [b0 (bytes/byte-at buffer offset)
        b1 (bytes/byte-at buffer (+ offset 1))
        b2 (bytes/byte-at buffer (+ offset 2))
        b3 (bytes/byte-at buffer (+ offset 3))
        period (+ (bit-shift-left (bit-and 0x0f b0) 8) b1)
        sample (bit-or (bit-and 0xf0 b0) (bit-shift-right b2 4))
        fxt (bit-and 0x0f b2)
        [fxt fxp] (if (= 0x08 (long fxt))
                    [0 0]
                    (disable-continue-fx fxt b3))]
    (module/event {:note (period->note period) :ins sample :fxt fxt :fxp fxp})))

(defn- decode-noisetracker-event
  "One Noisetracker track event (`libxmp_decode_noisetracker_event`). Only
  effects 0–6 and A–D/F are recognized; the rest are dropped rather than played
  as a later tracker's effect."
  [buffer offset]
  (let [b0 (bytes/byte-at buffer offset)
        b1 (bytes/byte-at buffer (+ offset 1))
        b2 (bytes/byte-at buffer (+ offset 2))
        b3 (bytes/byte-at buffer (+ offset 3))
        period (+ (bit-shift-left (bit-and 0x0f b0) 8) b1)
        sample (bit-or (bit-and 0xf0 b0) (bit-shift-right b2 4))
        fxt (bit-and 0x0f b2)
        recognized? (or (<= (long fxt) 0x06)
                        (and (>= (long fxt) 0x0a) (not= 0x0e (long fxt))))
        [fxt fxp] (if recognized?
                    (disable-continue-fx fxt b3)
                    [0 0])]
    (module/event {:note (period->note period) :ins sample :fxt fxt :fxp fxp})))

;; ---------------------------------------------------------------------------
;; Recognition
;; ---------------------------------------------------------------------------

(def ^:private flt-magics
  "The four signatures Startrekker's own loader accepts. `FLT8` is *paired*:
  a real 8-channel pattern is two 4-channel blocks, and the order table counts
  blocks, so an order entry is halved to find its pattern."
  #{"FLT4" "EXO4" "FLT8" "EXO8"})

(def ^:private mod-magics
  "`mod_load.c`'s magic table: what each four-byte signature at 1080 announces.

  `:detected?` is the table's own `flag`, and it means *this signature names its
  writer*. Only that stops the header-detail search below from overturning the
  answer, and only that makes an entry immune to the timing rule. The entries
  without it — `M.K.`, `6CHN`, `8CHN`, the two whose writers signed nothing
  and the one that signed only its width — are exactly the ones the search
  exists for."
  [{:magic "M.K." :tracker :protracker :detected? false :channels 4}
   {:magic "M!K!" :tracker :protracker :detected? true :channels 4}
   {:magic "M&K!" :tracker :noisetracker :detected? true :channels 4}
   {:magic "N.T." :tracker :noisetracker :detected? true :channels 4}
   {:magic "6CHN" :tracker :fasttracker :detected? false :channels 6}
   {:magic "8CHN" :tracker :fasttracker :detected? false :channels 8}
   {:magic "CD61" :tracker :octalyser :detected? true :channels 6}
   {:magic "CD81" :tracker :octalyser :detected? true :channels 8}
   {:magic "TDZ1" :tracker :taketracker :detected? true :channels 1}
   {:magic "TDZ2" :tracker :taketracker :detected? true :channels 2}
   {:magic "TDZ3" :tracker :taketracker :detected? true :channels 3}
   {:magic "TDZ4" :tracker :taketracker :detected? true :channels 4}
   {:magic "FA04" :tracker :digital-tracker :detected? true :channels 4}
   {:magic "FA06" :tracker :digital-tracker :detected? true :channels 6}
   {:magic "FA08" :tracker :digital-tracker :detected? true :channels 8}
   {:magic ".M.K" :tracker :software-visions :detected? true :channels 4}
   {:magic "LARD" :tracker :unknown :detected? true :channels 4}
   {:magic "NSMS" :tracker :unknown :detected? true :channels 4}])

(defn- digit?
  [byte]
  (and (some? byte) (>= (long byte) 0x30) (<= (long byte) 0x39)))

(defn- digit-value
  [byte]
  (- (long byte) 0x30))

(defn- magic-at
  "The four magic bytes at 1080 as a string, or nil when the file is too short."
  [buffer]
  (when (>= (bytes/byte-count buffer) mod-header-size)
    (bytes/string-at buffer 1080 4)))

(defn- channels-magic
  "The channel count a `##CH` or `#CHN` signature announces, or nil.

  FastTracker wrote these for modules wider than four channels, so the count is
  the whole message: `mod_load.c` takes the width as enough to name the writer,
  and calls an odd one TakeTracker and an even one FastTracker 2 (a guess it
  locks in, so no header detail can overturn it)."
  [buffer]
  (let [a (bytes/byte-at buffer 1080)
        b (bytes/byte-at buffer 1081)
        c (bytes/byte-at buffer 1082)
        d (bytes/byte-at buffer 1083)]
    (cond
      (and (digit? a) (digit? b) (= 0x43 c) (= 0x48 d))
      (let [channels (+ (* 10 (digit-value a)) (digit-value b))]
        (when (<= 1 channels max-channels) channels))
      (and (digit? a) (= 0x43 b) (= 0x48 c) (= 0x4e d))
      (let [channels (digit-value a)]
        (when (<= 1 channels max-channels) channels)))))

(defn- magic-match
  "What the bytes at 1080 announce: `{:magic :tracker :detected? :channels}`, or
  nil when the file carries no signature this loader knows."
  [buffer]
  (when-let [magic (magic-at buffer)]
    (or (some (fn [entry] (when (= (:magic entry) magic) entry)) mod-magics)
        (when-let [channels (channels-magic buffer)]
          {:magic magic
           :tracker (if (odd? (long channels)) :taketracker :fasttracker2)
           :detected? true
           :channels channels}))))

;; ---------------------------------------------------------------------------
;; Shared header pieces
;; ---------------------------------------------------------------------------

(defn- read-sample-header
  "One 30-byte ProTracker sample header at `offset`, as the raw integers a MOD
  declares (`size`/`loop-start`/`loop-size` in 16-bit words)."
  [buffer offset context]
  (let [name (bytes/string-at buffer offset 22)
        words (or (bytes/u16be buffer (+ offset 22))
                  (bytes/fail! context "a sample header ran past the end of the file"
                               {:xmp/error :truncated :offset offset}))
        finetune (bytes/byte! buffer (+ offset 24) context)
        volume (bytes/byte! buffer (+ offset 25) context)
        loop-start (or (bytes/u16be buffer (+ offset 26))
                       (bytes/fail! context "a sample header ran past the end of the file"
                                    {:xmp/error :truncated :offset offset}))
        loop-size (or (bytes/u16be buffer (+ offset 28))
                      (bytes/fail! context "a sample header ran past the end of the file"
                                   {:xmp/error :truncated :offset offset}))]
    {:name name :words words :finetune finetune :volume volume
     :loop-start loop-start :loop-size loop-size}))

(defn- finetune-value
  "libxmp's `sub->fin`: the header's finetune nibble shifted into a signed byte,
  in 1/128 semitone units."
  [nibble]
  (bytes/signed-byte (bit-shift-left (bit-and 0x0f nibble) 4)))

(defn- sample-header
  "A MOD-family sample, tuned to the rate the mixer will play it at.

  A MOD file states no per-sample speed, so `libxmp` fills each sample's `c5spd`
  from `m->c4rate` *when the sample is allocated* — and `mod_load.c` only
  adjusts `m->c4rate` to NTSC at the very end of the load, after every sample is
  in. So a wide `xCHN` module reports `c4rate 8363` while all its samples play
  at the PAL default, and it is the sample's rate that is audible. Verified with
  the `mode` probe in the DIARY, which now prints both."
  [name fields]
  (module/sample (merge {:name name :c2spd module/pal-c4-rate} fields)))

(defn- read-samples
  "Read every declared sample's PCM from `offset` on, in order, as
  `[samples subinstruments]`.

  `prepare` gets `(index header)` and returns `{:length :skip :loop-start
  :loop-end :volume :finetune :flags}`; the format decides what its header means
  (Soundtracker, for instance, skips the part before the loop). A zero-length
  sample still gets a header, so its name and volume survive even with no PCM —
  but the volume is the *instrument*'s, because that is where the engine reads
  it, and a MOD's sample header is the only instrument layer it has."
  [buffer offset headers prepare]
  (loop [index 0
         offset (long offset)
         samples []
         subinstruments []]
    (if (< index (count headers))
      (let [header (nth headers index)
            {:keys [length skip loop-start loop-end volume finetune flags]}
            (prepare index header)
            length (max 0 (long (or length 0)))
            skip (max 0 (long (or skip 0)))
            subinstrument {:volume (long (or volume 0))
                           :transpose 0
                           :finetune (long (or finetune 0))}]
        (if (zero? length)
          (recur (inc index) offset
                 (conj samples (sample-header (:name header) nil))
                 (conj subinstruments subinstrument))
          (let [sample (pcm/signed-8 buffer (+ offset skip) length)
                actual (long (module/frame-count sample))
                ;; A truncated sample's loop has to shrink with it, and a loop
                ;; that no longer encloses anything is dropped.
                loop-start (min (long (or loop-start 0)) actual)
                loop-end (min (long (or loop-end 0)) actual)
                flags (if (and (contains? (or flags #{}) :loop) (> loop-end loop-start))
                        (cond-> #{:loop}
                          (contains? (or flags #{}) :loop-full) (conj :loop-full))
                        #{})]
            (recur (inc index)
                   (+ offset skip length)
                   (conj samples
                         (sample-header (:name header)
                                        {:data sample
                                         :loop-start loop-start
                                         :loop-end loop-end
                                         :flags flags}))
                   (conj subinstruments subinstrument)))))
      [samples subinstruments])))

;; ---------------------------------------------------------------------------
;; ProTracker / Noisetracker / Startrekker
;; ---------------------------------------------------------------------------

(defn- pattern-count
  "How many patterns a module stores.

  ProTracker's order list is a prefix: libxmp stops at the first entry past
  `0x7f` (`mod_load.c`). Startrekker's is not, and its `FLT8` order table counts
  4-channel *blocks*, so an entry is halved before it becomes a pattern."
  [orders descriptor]
  (if (= :flt (:format descriptor))
    (let [orders (if (> (:channels descriptor) 4)
                   (mapv #(bit-shift-right % 1) orders)
                   orders)]
      (inc (reduce max 0 orders)))
    (loop [index 0
           highest 0]
      (if (>= index (count orders))
        (inc highest)
        (let [order (nth orders index)]
          (if (> (long order) 0x7f)
            (inc highest)
            (recur (inc index) (max highest (long order)))))))))

(defn- read-block-tracks
  "`channels` tracks from one 4-byte-event block at `base`, row-major."
  [buffer base channels decode]
  (mapv (fn [channel]
          (mapv (fn [row]
                  (decode buffer (+ base (* (+ (* row channels) channel) bytes-per-event))))
                (range rows-per-pattern)))
        (range channels)))

(defn- read-patterns
  "Every pattern's tracks, as `omkamra.xmp.module/pattern` maps.

  A plain MOD pattern is one row-major block of `channels`; an `FLT8` pattern is
  two 4-channel blocks, the first four channels then the second four.

  `decodes` is one event decoder per pattern rather than one for the file, which
  is not a refinement but the reference's own shape: a MOD that turns out to
  spend effects its suspected Noisetracker never wrote stops being decoded as a
  Noisetracker *from the pattern where that is noticed on* (`mod_load.c` decides
  per pattern, in the same pass that looks for the evidence)."
  [buffer base count descriptor decodes]
  (let [channels (:channels descriptor)
        flt8? (and (= :flt (:format descriptor)) (> channels 4))]
    (mapv (fn [index]
            (let [decode (nth decodes index)
                  tracks (if flt8?
                           (into (read-block-tracks buffer (+ base (* index 2 block-bytes))
                                                    4 decode)
                                 (read-block-tracks buffer
                                                    (+ base (* (inc (* index 2)) block-bytes))
                                                    4 decode))
                           (read-block-tracks buffer
                                              (+ base (* index rows-per-pattern channels
                                                         bytes-per-event))
                                              channels decode))]
              (module/pattern {:rows rows-per-pattern :channels channels :tracks tracks})))
          (range count))))

;; ---------------------------------------------------------------------------
;; What wrote this file
;;
;; Everything above recognizes a MOD-family *container*. Who wrote the music
;; into it is a separate question, and an audible one: `mod_load.c` decides it
;; from the file's header details — the restart byte, which samples loop and how
;; long, which are empty, what they are called, whether a note is out of range,
;; whether an `EFx` invert-loop appears anywhere — and then *plays* the answer.
;; The tracker it settles on is what picks the quirks, the C-4 rate, the way
;; events are read, whether an Amiga period is clamped to the MOD note range and,
;; for two Atari trackers, the flow mode.
;;
;; Only a magic can settle the question outright (its `:detected?` above); the
;; details are asked only when none does. That is why a synthetic `M.K.` with no
;; `EFx`, no loop-less instrument and no out-of-range note is a *clone* to libxmp,
;; played with no ProTracker quirks at all (D27, XMP-T1) — and why a `6CHN` file,
;; whose writer signed only its width, ends up called "Unknown tracker 6CHN" and
;; is nevertheless played as a FastTracker's, because `mod_load.c` finishes with
;; one last clause about width (D28).
;;
;; The two clocks a MOD's `Fxx` can mean are a *timing* question this same pass
;; guesses at, from where the high `Fxx` parameters appear: `QUIRK_NOBPM` says a
;; module's tempo parameter is a no-op because its writer ran on the vertical
;; blank rather than on a CIA timer. `scan.c` can still overturn that guess by
;; scanning the module both ways and keeping the shorter one (`compare_vblank`),
;; which our scanner does not do yet — recorded in the DIARY as a gap.
;; ---------------------------------------------------------------------------

(def ^:private tracker-table
  "`mod_load.c`'s `switch` over the tracker it settled on: the name it writes
  into the module and, for some, a period type or a flow mode. A tracker the
  table does not mention keeps the period type every MOD starts with
  (`PERIOD_MODRNG`, the Amiga range) and the generic flow mode; the clauses after
  the switch are in `tracker-behaviour`."
  {:protracker {:name "Protracker"}
   :openmpt {:name "OpenMPT"}
   :probably-noisetracker {:name "Noisetracker"}
   :noisetracker {:name "Noisetracker"}
   :soundtracker {:name "Soundtracker"}
   :fasttracker {:name "Fast Tracker" :period :amiga}
   :fasttracker2 {:name "Fast Tracker" :period :amiga}
   :taketracker {:name "Take Tracker" :period :amiga}
   :octalyser {:name "Octalyser" :flow-mode module/flow-octalyser}
   :digital-tracker {:name "Digital Tracker" :flow-mode module/flow-dtm-2015}
   :flextrax {:name "Flextrax"}
   :modsgrave {:name "Mod's Grave"}
   :screamtracker3 {:name "Scream Tracker" :period :amiga}
   :software-visions {:name "Software Visions DMF"}
   :convertedst {:name "Converted"}
   :converted {:name "Converted"}
   :clone {:name "Protracker clone" :period :amiga}
   :unknown-conv {:name "Unknown tracker" :period :amiga}
   :unknown {:name "Unknown tracker" :period :amiga}})

(defn- st-instrument?
  "True when a sample name has the shape Soundtracker's own instruments have —
  `ST-01:`, and the like. Converted modules keep the names, so their presence
  tells a converted Soundtracker from a plain MOD."
  [name]
  (let [name (str/lower-case (or name ""))]
    (and (<= 6 (count name))
         (= "st" (subs name 0 2))
         (= "-" (subs name 2 3))
         (every? digit? [(nth name 3) (nth name 4)])
         (= ":" (subs name 5 6)))))

(defn- get-tracker-id
  "`mod_load.c`'s header-detail search: which tracker's habits a MOD shows.
  Called only when no magic settled the question.

  The restart byte alone narrows it to five habits. A *pattern number* in the
  field is Soundtracker's; `0x78` is a Noisetracker's, but ProTracker modules
  carry it too, so it only says \"probably\"; anything under `0x7f` is
  Noisetracker's unless an empty instrument has a volume, which Noisetracker
  never wrote; exactly `0x7f` says nothing — a module that loops where it began
  — except that an instrument with an *empty* loop then makes it a *clone*, and
  that a wider module is Scream Tracker 3's; and over `0x7f` says nothing at all.
  Two of those answer outright, the rest fall through to the samples."
  [headers channels restart pattern-count incoming]
  (let [loop-0? (boolean (some (fn [header] (zero? (long (:loop-size header)))) headers))
        volume-in-empty? (boolean (some (fn [header]
                                          (and (zero? (long (:words header)))
                                               (pos? (long (:volume header)))))
                                        headers))
        settled (cond
                  (= restart pattern-count)
                  [(if (= 4 (long channels)) :soundtracker :unknown) false]

                  (= restart 0x78)
                  [(if (= 4 (long channels)) :probably-noisetracker :unknown) true]

                  (< restart 0x7f)
                  [(if (and (= 4 (long channels)) (not volume-in-empty?))
                     :noisetracker
                     :unknown)
                   false]

                  (= restart 0x7f)
                  [(if (= 4 (long channels))
                     (if loop-0? :clone incoming)
                     :screamtracker3)
                   true]

                  :else [:unknown true])
        [id settled?] settled]
    (if settled?
      id
      (if loop-0?
        ;; There is an instrument whose loop is empty.
        (let [tail-unused? (every? (fn [header]
                                     (and (not (:named? header))
                                          (zero? (long (:words header)))))
                                   (subvec headers 15))]
          (cond
            (and tail-unused? (st-instrument? (:name (nth headers 14)))) :convertedst
            (some (fn [header] (st-instrument? (:name header))) headers) :unknown-conv
            (contains? #{4 6 8} (long channels)) :fasttracker
            :else :unknown))

        ;; Every loop is at least one word long.
        (cond
          (some (fn [header] (and (= 1 (long (:words header)))
                                  (zero? (long (:volume header)))))
                headers)
          :converted

          ;; Soundtracker's own instrument names mean this is not the writer.
          (some (fn [header] (st-instrument? (:name header))) headers)
          incoming

          :else
          (if (some (fn [header] (and (zero? (long (:words header)))
                                      (= 1 (long (:loop-size header)))))
                    headers)
            (case (long channels)
              4 (if volume-in-empty? :openmpt :noisetracker)
              (6 8) :octalyser
              :unknown)
            (case (long channels)
              4 :protracker
              (6 8) :fasttracker
              :unknown)))))))

(defn- scan-pattern
  "What one pattern's raw events say about the file, the way `mod_load.c` reads
  them *before* it decodes anything.

  Three facts and one habit. A raw period outside `108`–`907` is a note no Amiga
  tracker writes, so it counts against one. Effect `EFx` is ProTracker's
  invert-loop, which no other tracker of the era has, so it counts *for* one. A
  row that sets both a speed (`Fxx` under `0x20`), and a tempo (from `0x20` up),
  on different channels tells the timing rule that its writer knew about both,
  which is what CIA timing is for. And an effect a merely-suspected Noisetracker
  cannot have (`07`, `08`, `09`, or an `E` beyond `E1x`) makes it stop being
  suspected: from there on it is decoded as a ProTracker's."
  [buffer base pattern channels tracker]
  (let [row-base (+ base (* pattern rows-per-pattern channels bytes-per-event))
        events (fn [row]
                 (mapv (fn [channel]
                         (let [offset (+ row-base (* (+ (* row channels) channel)
                                                     bytes-per-event))]
                           [(or (bytes/byte-at buffer offset) 0)
                            (or (bytes/byte-at buffer (+ offset 1)) 0)
                            (or (bytes/byte-at buffer (+ offset 2)) 0)
                            (or (bytes/byte-at buffer (+ offset 3)) 0)]))
                       (range channels)))
        fact (fn [[b0 b1 b2 b3]]
               (let [period (+ (bit-shift-left (bit-and 0x0f b0) 8) b1)
                     fxt (bit-and 0x0f b2)
                     fxp (bit-and 0x0f b3)]
                 {:out-of-range? (and (pos? period) (or (< period 108) (> period 907)))
                  ;; `EFx`: the *high* nibble of the parameter is the F.
                  :invert-loop? (and (= 0x0e fxt) (>= (long b3) 0xf0))
                  :tempo (when (and (= 0x0f fxt) (>= (long b3) 0x20)) (long b3))
                  :speed? (and (= 0x0f fxt) (< (long b3) 0x20))
                  :non-noisetracker? (or (and (> fxt 0x06) (< fxt 0x0a))
                                         (and (= 0x0e fxt) (> fxp 1)))}))
        rows (mapv (fn [row]
                     (let [facts (mapv fact (events row))]
                       {:out-of-range? (boolean (some :out-of-range? facts))
                        :invert-loop? (boolean (some :invert-loop? facts))
                        :non-noisetracker? (boolean (some :non-noisetracker? facts))
                        :samerow-fxx? (and (boolean (some :tempo facts))
                                           (boolean (some :speed? facts)))
                        :tempo (or (last (keep :tempo facts)) 0)}))
                   (range rows-per-pattern))]
    {:out-of-range? (boolean (some :out-of-range? rows))
     :invert-loop? (boolean (some :invert-loop? rows))
     :samerow-fxx? (boolean (some :samerow-fxx? rows))
     ;; The *last* high `Fxx` in a pattern is the one the timing rule reads.
     :tempo (reduce (fn [tempo row] (if (pos? (long (:tempo row))) (:tempo row) tempo))
                    0 rows)
     :tracker (if (and (= :probably-noisetracker tracker)
                       (some :non-noisetracker? rows))
                :unknown
                tracker)}))

(defn- scan-patterns
  "Walk every pattern's raw events, settling as it goes which tracker the file
  shows. The id is threaded because the evidence *changes* it — which is not a
  simplification but the reference's own shape: `mod_load.c` scans and decodes
  each pattern in one iteration, so a pattern whose effects give a suspected
  Noisetracker away is decoded as a ProTracker's from there on.

  `:pattern-trackers` is the id after each pattern's own scan — the id that
  pattern is decoded with. The rest is the whole file's: whether any note is out
  of range, whether any `EFx` appears, whether any row sets a speed and a tempo
  together, and, per pattern, the last tempo it sets."
  [buffer base pattern-count channels restart tracker detected?]
  (loop [pattern 0
         tracker tracker
         out-of-range? false
         invert-loop? false
         samerow-fxx? false
         pattern-tempo []
         pattern-trackers []]
    (if (>= pattern pattern-count)
      {:tracker tracker
       :pattern-trackers pattern-trackers
       :pattern-tempo pattern-tempo
       :out-of-range? out-of-range?
       :invert-loop? invert-loop?
       :samerow-fxx? samerow-fxx?
       :high-fxx? (boolean (some pos? pattern-tempo))}
      (let [facts (scan-pattern buffer base pattern channels tracker)
            out-of-range? (or out-of-range? (:out-of-range? facts))
            invert-loop? (or invert-loop? (:invert-loop? facts))
            samerow-fxx? (or samerow-fxx? (:samerow-fxx? facts))
            ;; The two adjustments `mod_load.c` makes after each pattern's scan.
            tracker (cond
                      out-of-range?
                      (cond
                        (and (= :unknown tracker) (= 0x7f (long restart))) :screamtracker3
                        (contains? #{:protracker :noisetracker :probably-noisetracker
                                     :soundtracker}
                                   tracker)
                        :unknown
                        :else tracker)

                      (and invert-loop? (not detected?)
                           (contains? #{:noisetracker :probably-noisetracker} tracker))
                      :protracker

                      :else tracker)]
        (recur (inc pattern) tracker out-of-range? invert-loop? samerow-fxx?
               (conj pattern-tempo (:tempo facts))
               (conj pattern-trackers tracker))))))

(defn- settle-timing
  "The VBlank/CIA rule at the end of `mod_load.c`. `QUIRK_NOBPM` says a module's
  low `Fxx` sets *speed only*: its writer ran on the Amiga's vertical blank
  rather than on a CIA timer, so the tempo parameter meant nothing.

  A magic that *is* one of the two VBlank-only trackers — Noisetracker and
  Soundtracker — says so outright, but only for a file whose magic did not claim
  ProTracker, which is the pair this rule is enabled for at all. Otherwise three
  shapes argue the other way: a row setting a speed and a tempo together, a
  tempo anywhere but the last two orders (so it is not the add-silence-at-the-end
  trick), and the exception inside that, `F7D`, which is what a VBlank module
  edited to play under CIA timing ends with.

  Returns `[tracker nobpm?]`."
  [{:keys [orders song-length pattern-tempo]} scan timing? tracker]
  (let [song-length (long song-length)
        order-tempo (fn [index] (long (nth pattern-tempo (long (nth orders index 0)) 0)))]
    (cond
      (not timing?)
      (if (contains? #{:noisetracker :soundtracker} tracker)
        [tracker true]
        [tracker false])

      (:samerow-fxx? scan)
      [(if (contains? #{:noisetracker :probably-noisetracker :soundtracker} tracker)
         :unknown
         tracker)
       false]

      (and (:high-fxx? scan) (>= song-length 8))
      (let [threshold (- song-length 2)]
        (if (some #(pos? (order-tempo %)) (range threshold))
          [tracker false]
          (loop [index (dec song-length)]
            (if (< index threshold)
              [tracker false]
              (let [tempo (order-tempo index)]
                (cond
                  (zero? tempo) (recur (dec index))
                  (= tempo 0x7d) [tracker false]
                  :else [tracker true]))))))

      :else [tracker false])))

(defn- tracker-behaviour
  "What the tracker `mod_load.c` settled on makes the player do.

  The table is the loader's `switch`; the clauses after it are the surprising
  part. An `EFx`-proven ProTracker and an OpenMPT are the only trackers whose
  quirks are set there, Scream Tracker 3 is the only one played with S3M's, and
  FastTracker's — an empty set — are given to *anything wider than four
  channels* and to nothing else. That last clause is why a six-channel `6CHN`
  whose details named no tracker at all is still played as FT2's, and why
  `CD61`'s Octalyser is too; the flow modes are what the two Atari trackers keep
  to themselves."
  [tracker channels detected? out-of-range?]
  (let [{:keys [name period flow-mode]} (get tracker-table tracker {:name "Unknown tracker"})
        ft2? (or (contains? #{:fasttracker :fasttracker2 :taketracker :modsgrave} tracker)
                 (> (long channels) 4))
        ptk? (contains? #{:protracker :openmpt} tracker)
        st3? (= :screamtracker3 tracker)
        ;; A tracker the table does not mention keeps the period type every MOD
        ;; starts with, and so do most of the ones it does.
        period (cond
                 ;; An out-of-range note demotes *every* Amiga tracker's period.
                 out-of-range? :amiga
                 ft2? :amiga
                 :else (or period :modrng))]
    {:name (or name "Unknown tracker")
     :quirks (cond
               ptk? #{:protracker}
               st3? module/st3-quirks
               ft2? module/ft2-quirks
               :else #{})
     :flags (if (= :modrng period) #{:amiga-mod-range} #{})
     ;; A Scream Tracker 3 file is the one tracker the width clause does not
     ;; override, because `mod_load.c` tests for it first.
     :c4-rate (if (or st3? ft2?) module/ntsc-c4-rate module/pal-c4-rate)
     :read-event-type (cond st3? :st3, ft2? :ft2, :else :mod)
     ;; `FLOW_MODE_OCTALYSER` is chosen only when that magic named the writer.
     :flow-mode (if (and (= :octalyser tracker) (not detected?))
                  module/flow-generic
                  (or flow-mode module/flow-generic))
     :fullrep? ptk?}))

(defn- flextrax-module?
  "True when a module is longer than its own layout accounts for *and* carries
  `FLEX` where the extra data would begin. FlexTrax is an Atari tracker that
  writes plain MODs and appends its own effects there, and `mod_load.c` looks
  for that trailer before it looks at any header detail."
  [buffer pattern-count channels smp-size]
  (let [offset (+ mod-header-size
                  (* pattern-count channels rows-per-pattern bytes-per-event)
                  smp-size)]
    (and (< offset (bytes/byte-count buffer))
         (= "FLEX" (bytes/string-at buffer offset 4)))))

(defn- maybe-modsgrave?
  "True when nothing in a MOD header rules out Mod's Grave, which writes an
  `M.K.` signature over an eight-channel module. Only the size can tell (the
  header says `M.K.`, which is four channels), so the check is written to be
  wrong rarely: 669's `WOW` converter left every volume at 64 and every finetune
  at 0, which a real ProTracker module's samples rarely all do, and it wrote a
  zero restart byte."
  [headers restart]
  (and (zero? (long restart))
       (every? (fn [header]
                 (or (zero? (long (:words header)))
                     (and (zero? (long (:finetune header)))
                          (= 64 (long (:volume header))))))
               headers)))

(defn- pro-tracker-song?
  "True when an `M.K.` file is exactly a header and its patterns, with no sample
  data at all. That is ProTracker's own song mode: each instrument lives in a
  file *beside* the module, and `mod_load.c` loads them from there. A parser
  handed one buffer cannot go looking, so it keeps the headers — names, volumes,
  finetunes — and reads no PCM, which is what the reference plays when the files
  are missing too."
  [buffer magic pattern-count channels]
  (and (= "M.K." magic)
       (= (bytes/byte-count buffer)
          (+ mod-header-size
             (* pattern-count channels rows-per-pattern bytes-per-event)))))

(defn- mod-view
  "`buffer` as this loader reads it.

  A Software Visions DMF module stores its header — and its first pattern — with
  every 16-bit word byte-swapped, which `mod_load.c` undoes in place. This
  undoes it in a copy, because a parser's buffer belongs to its caller."
  [buffer match]
  (if (= ".M.K" (:magic match))
    (let [flipped (bytes/flip-words! (bytes/copy buffer) 0 mod-header-size)
          pattern-bytes (* rows-per-pattern bytes-per-event (:channels match))]
      (when (<= (+ mod-header-size pattern-bytes) (bytes/byte-count flipped))
        (bytes/flip-words! flipped mod-header-size
                           (+ mod-header-size pattern-bytes)))
      flipped)
    buffer))

(defn- identify
  "The plan `parse-tracker` follows: the module's type, how each pattern's events
  are decoded, and every loader fact the engine reads off the header.

  `match` is what the magic announced; `header` is the header as a parser reads
  it, with `:orders` the raw 128 bytes (the timing rule indexes patterns by
  them). A Startrekker module is not `mod_load.c`'s to read at all — `flt_load`
  chooses none of this — so it gets the fixed plan the DIARY records libxmp
  being measured to use for `FLT8`."
  [buffer {:keys [format magic tracker detected? channels]} header]
  (if (= :flt format)
    {:format :flt
     :tracker :startrekker
     :name (str "Startrekker " magic)
     :magic magic
     :channels channels
     :quirks #{} :flags #{} :read-event-type :mod :c4-rate module/pal-c4-rate
     :flow-mode module/flow-generic :fullrep? true :external-samples? false
     :patterns (long (:patterns header))
     :decodes (vec (repeat (long (:patterns header)) :noisetracker))}
    (let [{:keys [headers restart patterns]} header
          pattern-count (long patterns)
          external-samples? (pro-tracker-song? buffer magic pattern-count channels)
          smp-size (reduce + 0 (map (fn [header] (* 2 (long (:words header)))) headers))
          openmpt? (boolean (some (fn [header] (>= (long (:words header)) 0x8000)) headers))
          ;; Only a signature that claims ProTracker gets the timing rule, and
          ;; an impossible sample takes it away again; `FLEX` does too.
          timing? (and (= :protracker tracker) (not openmpt?))
          tracker (if openmpt? :openmpt tracker)
          detected? (or detected? openmpt?)
          ;; ProTracker's song layout settles it outright, the way the loader's
          ;; own size test does.
          tracker (if external-samples? :protracker tracker)
          detected? (or detected? external-samples?)
          ;; The other two size tests, and only while nothing has settled it.
          flextrax? (and (not detected?)
                         (flextrax-module? buffer pattern-count channels smp-size))
          wow? (and (not detected?)
                    (not flextrax?)
                    (= "M.K." magic)
                    (maybe-modsgrave? headers restart)
                    (= (+ mod-header-size
                          (* pattern-count 8 rows-per-pattern bytes-per-event)
                          smp-size)
                       (bit-and (bytes/byte-count buffer) -2)))
          tracker (cond flextrax? :flextrax, wow? :modsgrave, :else tracker)
          detected? (or detected? flextrax? wow?)
          channels (if wow? 8 channels)
          timing? (if flextrax? false timing?)
          ;; The header-detail search, only while nothing has settled it.
          tracker (if detected?
                    tracker
                    (get-tracker-id headers channels restart pattern-count tracker))
          scan (scan-patterns buffer (pattern-start tracker) pattern-count channels
                              restart tracker detected?)
          [tracker nobpm?] (settle-timing (assoc header :pattern-tempo (:pattern-tempo scan))
                                          scan timing? (:tracker scan))
          ;; An `EFx` and no out-of-range note is a ProTracker's, whatever the
          ;; details said — but it is not what an OpenMPT is.
          [tracker detected?] (if (and (:invert-loop? scan) (not detected?)
                                       (not (:out-of-range? scan)))
                                [(if (= :openmpt tracker) tracker :protracker) true]
                                [tracker detected?])
          behaviour (tracker-behaviour tracker channels detected? (:out-of-range? scan))
          ;; `libxmp` applies its known-module table in the load epilogue, and a
          ;; mode there *replaces* what the details decided (`XMP-T15`).
          behaviour (if-let [mode (quirks/player-mode buffer)]
                      (quirks/apply-mode
                       behaviour
                       (tracker-behaviour (quirks/mode-tracker mode) channels
                                          detected? (:out-of-range? scan)))
                      behaviour)]
      {:format :mod
       :tracker tracker
       :name (str (:name behaviour)
                  (if (contains? #{:modsgrave :software-visions} tracker)
                    ""
                    (str " " magic)))
       :magic magic
       :channels channels
       :quirks (cond-> (:quirks behaviour) nobpm? (conj :no-bpm))
       :flags (:flags behaviour)
       :c4-rate (:c4-rate behaviour)
       :read-event-type (:read-event-type behaviour)
       :flow-mode (:flow-mode behaviour)
       :fullrep? (:fullrep? behaviour)
       :external-samples? external-samples?
       :patterns pattern-count
       ;; Which decoder each pattern uses: the id as of the end of its own scan.
       :decodes (mapv (fn [tracker]
                        (if (contains? #{:probably-noisetracker :noisetracker} tracker)
                          :noisetracker
                          :protracker))
                      (:pattern-trackers scan))})))

(defn- valid-pattern?
  "`validate_pattern`: every event's first byte names a sample a MOD can hold,
  which means its high nibble is 0 or 1. Only the four-channel layout is
  checked, because that is what `mod_test` checks — it reads 1024 bytes per
  pattern whatever the module claims to be."
  [buffer pattern]
  (let [base (+ mod-header-size (* pattern block-bytes))]
    (every? (fn [event]
              (<= (bit-shift-right
                   (long (or (bytes/byte-at buffer (+ base (* event bytes-per-event))) 0))
                   4)
                  1))
            (range (* rows-per-pattern 4)))))

(defn- mod-recognized?
  "`mod_test`: does this file claim to be a MOD, and is it a plausible one?

  The claim is a magic from the table or a `##CH`/`#CHN` width signature. The
  plausibility checks keep files that merely carry `M.K.` at 1080 from loading as
  music — NoiseRunner and the other His Master's Noise formats do — and they are
  refusals rather than repairs: an impossible finetune or volume in any sample
  header, a size that is *exactly* the UNIC layout, or more than two patterns
  whose first event byte names a sample above 31. A magic that names its writer
  skips the last two."
  [buffer context]
  (when-let [match (magic-match buffer)]
    (try
      (let [view (mod-view buffer match)
            headers (mapv (fn [index]
                            (read-sample-header view (+ 20 (* index sample-header-size))
                                                context))
                          (range mod-sample-count))
            smp-size (reduce + 0 (map (fn [header] (* 2 (long (:words header)))) headers))
            sane? (every? (fn [header]
                            (and (let [finetune (long (:finetune header))]
                                   (or (zero? (bit-and 0xf0 finetune))
                                       (= 0x20 finetune)))
                                 (<= (long (:volume header)) 0x40)))
                          headers)]
        (and sane?
             (or (:detected? match)
                 (let [orders (vec (mapv (fn [index] (or (bytes/byte-at view (+ 952 index)) 0))
                                         (range 128)))
                       patterns (long (pattern-count orders match))
                       size (bytes/byte-count view)
                       pattern-bytes (* patterns block-bytes)]
                   (and (not= (+ mod-header-size (* patterns 0x300) smp-size) size)
                        (<= (+ mod-header-size pattern-bytes) size)
                        (<= (count (remove (fn [pattern] (valid-pattern? view pattern))
                                           (range patterns)))
                            2))))))
      (catch #?(:clj Exception :cljs :default) _ false))))

(defn- flt-match
  "What a Startrekker module's magic announces."
  [buffer]
  (when-let [magic (magic-at buffer)]
    (when (contains? flt-magics magic)
      {:format :flt
       :magic magic
       :tracker :startrekker
       :detected? true
       :channels (if (contains? #{"FLT8" "EXO8"} magic) 8 4)})))

(defn- channel-pans
  "The Amiga panning every MOD-family module is played with: channel `i` is hard
  left or hard right in the pattern `L R R L`, repeating for wider modules.

  This is `load_helpers.c`'s channel initialisation (`0x80 + (pan - 0x80) *
  defpan / 100`, with the panning `(((i + 1) / 2) % 2) * 0xff` and the default
  panning depth of 100), and no MOD loader ever overrides it — verified against
  `libxmp` for the real modules with the `mode` probe in the DIARY, which is also
  how the S3M and XM defaults were told apart from it (they are centre)."
  [channels]
  (mapv (fn [channel]
          {:pan (* 0xff (mod (quot (+ channel 1) 2) 2)) :volume 64 :flags #{}})
        (range channels)))

(defn- parse-tracker
  "The body the MOD and Startrekker parsers share: read the header, let the
  identification say what it means, then read the patterns and samples the way
  it says."
  [buffer match context]
  (let [view (mod-view buffer match)
        title (bytes/string-at view 0 20)
        headers (mapv (fn [index]
                        (read-sample-header view (+ 20 (* index sample-header-size))
                                            context))
                      (range mod-sample-count))
        song-length (bytes/byte! view 950 context)
        restart (bytes/byte! view 951 context)
        raw-orders (vec (mapv (fn [index] (bytes/byte! view (+ 952 index) context))
                              (range 128)))
        header {:headers headers
                :orders raw-orders
                :song-length (long song-length)
                :restart (long restart)
                :patterns (min max-patterns (pattern-count raw-orders match))}
        descriptor (identify view match header)
        channels (long (:channels descriptor))
        flt8? (and (= :flt (:format descriptor)) (> channels 4))
        pattern-bytes (if flt8?
                        (* (long (:patterns descriptor)) 2 block-bytes)
                        (* (long (:patterns descriptor)) rows-per-pattern channels
                           bytes-per-event))
        start (pattern-start (:tracker match))
        _ (when (> (+ start pattern-bytes) (bytes/byte-count view))
            (bytes/fail! context "pattern data ran past the end of the file"
                         {:xmp/error :truncated
                          :patterns (:patterns descriptor)
                          :expected (+ start pattern-bytes)
                          :size (bytes/byte-count view)}))
        decode (fn [kind]
                 (if (= kind :noisetracker)
                   decode-noisetracker-event
                   decode-protrakter-event))
        patterns (read-patterns view start (:patterns descriptor)
                                descriptor (mapv decode (:decodes descriptor)))
        sample-offset (+ start pattern-bytes)
        ;; The player walks `song-length` orders, so the table the model carries
        ;; is that prefix — an `FLT8` table first turned from blocks into
        ;; patterns, exactly as `libxmp` rewrites it (`flt_load.c`).
        orders (let [orders (if flt8? (mapv #(bit-shift-right % 1) raw-orders) raw-orders)]
                 (subvec orders 0 (min 128 (long song-length))))
        [samples subinstruments]
        (read-samples
         view sample-offset headers
         (fn [_ header]
           (let [length (if (:external-samples? descriptor)
                          0
                          (* 2 (long (:words header))))
                 loop-start (* 2 (long (:loop-start header)))
                 loop-size (* 2 (long (:loop-size header)))
                 loop-end (min length (+ loop-start loop-size))
                 ;; libxmp only calls a sample looped when the loop is longer
                 ;; than one word and lies within the sample.
                 looped? (and (> (long (:loop-size header)) 1) (>= loop-end 4))
                 ;; A ProTracker-origin sample whose loop starts at zero plays
                 ;; its whole length once before it starts looping
                 ;; (`SAMPLE_FLAG_FULLREP` becomes `XMP_SAMPLE_LOOP_FULL`).
                 full? (and (:fullrep? descriptor) (zero? loop-start) (> length loop-end))]
             {:length length
              :loop-start loop-start
              :loop-end (if looped? loop-end 0)
              :volume (long (:volume header))
              :finetune (finetune-value (:finetune header))
              :flags (cond-> (if looped? #{:loop} #{})
                       full? (conj :loop-full))})))]
    (module/module
     {:format (:format descriptor)
      :name title
      :type (:name descriptor)
      :channels channels
      :orders orders
      ;; A restart byte is a position only when it is inside the song; 0x7f and
      ;; 0x78 are sentinels, not positions.
      :restart (if (and (< (long restart) 0x7f)
                        (not= 0x78 (long restart))
                        (< (long restart) (long song-length)))
                 restart
                 0)
      :initial-speed 6
      :initial-bpm 125
      :global-volume 64
      :flags (:flags descriptor)
      :quirks (:quirks descriptor)
      :flow-mode (:flow-mode descriptor)
      :read-event-type (:read-event-type descriptor)
      :c4-rate (:c4-rate descriptor)
      :channel-defaults (channel-pans channels)
      :samples samples
      :instruments (module/instruments-for-samples samples subinstruments)
      :patterns patterns})))

(defn parse-mod
  "Parse a MOD-family module whose magic announces it. Throws when the magic is
  unknown or the body is truncated."
  [buffer]
  (let [match (magic-match buffer)]
    (when-not (and match (mod-recognized? buffer {:xmp/format :mod}))
      (bytes/fail! {:xmp/format :mod}
                   "the file does not carry a MOD signature, or is not a module"
                   {:xmp/error :unsupported-format}))
    (parse-tracker buffer (assoc match :format :mod) {:xmp/format :mod})))

(defn parse-flt
  "Parse a Startrekker `FLT4`/`FLT8` (or `EXO4`/`EXO8`) module."
  [buffer]
  (let [match (flt-match buffer)]
    (when-not match
      (bytes/fail! {:xmp/format :flt}
                   "the file does not carry a Startrekker signature"
                   {:xmp/error :unsupported-format}))
    (parse-tracker buffer match {:xmp/format :flt})))

;; ---------------------------------------------------------------------------
;; Ultimate Soundtracker (15 sample headers, no magic)
;; ---------------------------------------------------------------------------

(defn- read-st-sample-header
  [buffer index context]
  (let [offset (+ 20 (* index sample-header-size))]
    {:index index
     :name (bytes/string-at buffer offset 22)
     :words (bytes/u16be buffer (+ offset 22))
     :finetune (bytes/byte! buffer (+ offset 24) context)
     :volume (bytes/byte! buffer (+ offset 25) context)
     :loop-start (bytes/u16be buffer (+ offset 26))
     :loop-size (bytes/u16be buffer (+ offset 28))}))

(defn- st-sample-header-valid?
  "The per-header checks `st_test` makes before a file is even considered."
  [{:keys [words finetune volume loop-start loop-size]}]
  (and (<= (long words) 0x8000)
       (zero? (bit-and 0xf0 (long finetune)))
       (<= (long volume) 0x40)
       (<= (long loop-size) 0x8000)
       (<= (bit-shift-right (long loop-start) 1) (long words))
       (if (zero? (long words))
         (zero? (long loop-start))
         (not= (bit-shift-right (long loop-start) 1) (long words)))))

(defn- st-layout
  "The Soundtracker header's shape, or nil when the file is not one.

  This is the whole recognition: no magic, so the numbers have to add up. It
  checks every sample header and the order table and derives the pattern count,
  with `st_test`'s quirk of preferring the patterns declared before the song
  length when that makes the file size agree — leaving the pattern *contents* to
  `parse-st`."
  [buffer context]
  (when (>= (bytes/byte-count buffer) st-header-size)
    (let [headers (mapv (fn [index] (read-st-sample-header buffer index context))
                        (range st-sample-count))
          song-length (bytes/byte-at buffer 470)
          restart (bytes/byte-at buffer 471)
          orders (vec (mapv (fn [index] (bytes/byte-at buffer (+ 472 index)))
                            (range 128)))]
      (when (and (every? st-sample-header-valid? headers)
                 (<= 1 (long song-length) 0x80)
                 (every? (fn [order] (<= (long order) 0x7f)) orders))
        (let [smp-size (reduce + 0 (map (fn [header] (* 2 (long (:words header)))) headers))]
          (when (>= smp-size 8)
            (let [pat (inc (reduce max 0 orders))
                  pat-short (inc (reduce max 0 (subvec orders 0 (long song-length))))
                  expected (fn [patterns] (+ st-header-size smp-size (* block-bytes patterns)))
                  size (bytes/byte-count buffer)
                  patterns (if (and (< size (expected pat))
                                    (= size (expected pat-short)))
                             pat-short
                             pat)]
              (when (and (<= patterns max-patterns)
                         (>= size (expected patterns)))
                {:headers headers
                 :song-length (long song-length)
                 :restart (long restart)
                 :orders orders
                 :patterns (long patterns)}))))))))

(defn- validate-st-patterns!
  "Check the raw pattern data against the heuristics, with a small error budget.

  A file that is not a module can still be long enough and have plausible
  sample headers; the periods and sample numbers are what tell it apart. Both
  are read here before any track is decoded, so a rejected file costs nothing."
  [buffer patterns context]
  (let [errors (volatile! 0)
        count-error! (fn [kind pattern event value]
                       (vswap! errors inc)
                       (when (> (long @errors) st-max-pattern-errors)
                         (bytes/fail! context
                                      "too many invalid events for a Soundtracker module"
                                      {:xmp/error :corrupt-pattern
                                       :kind kind :pattern pattern
                                       :row (quot (long event) 4)
                                       :channel (mod (long event) 4)
                                       :value value})))]
    (dotimes [pattern (long patterns)]
      (dotimes [event (* rows-per-pattern 4)]
        (let [offset (+ st-header-size (* pattern block-bytes) (* event bytes-per-event))
              b0 (bytes/byte-at buffer offset)
              b1 (bytes/byte-at buffer (+ offset 1))
              b2 (bytes/byte-at buffer (+ offset 2))
              sample (bit-or (bit-and 0xf0 b0) (bit-shift-right b2 4))
              period (+ (bit-shift-left (bit-and 0x0f b0) 8) b1)]
          (when (> (long sample) 15)
            (count-error! :sample pattern event sample))
          (when (and (pos? (long period))
                     (not (contains? st-period-set (long period))))
            (count-error! :period pattern event period)))))
    nil))

(defn st-module?
  "True when `buffer` passes the Soundtracker header heuristics."
  [buffer]
  (some? (st-layout buffer {:xmp/format :st})))

(defn parse-st
  "Parse a 15-sample Ultimate Soundtracker module.

  Recognition is heuristic (there is no magic), so the pattern data is checked
  too: an event's sample number must be 1–15 and its period must be one
  Soundtracker writes, with a small error budget — a file that fails either is a
  corrupt or unrelated file, not a module."
  [buffer]
  (let [context {:xmp/format :st}
        layout (or (st-layout buffer context)
                   (bytes/fail! context
                                "the file does not have a 15-sample Soundtracker header"
                                {:xmp/error :unsupported-format}))
        {:keys [headers patterns song-length restart]} layout
        ;; As with a MOD, the model's order table is the prefix the player walks.
        orders (subvec (vec (:orders layout)) 0 (min 128 (long song-length)))
        _ (validate-st-patterns! buffer patterns context)
        tracks-for (fn [pattern]
                     (read-block-tracks buffer (+ st-header-size (* (long pattern) block-bytes))
                                        4 decode-protrakter-event))
        patterns-models (mapv (fn [pattern]
                                (module/pattern {:rows rows-per-pattern :channels 4
                                                 :tracks (tracks-for pattern)}))
                              (range patterns))
        ;; Soundtracker sample data skips the bytes before the loop and stores
        ;; only the looped part, so a sample starts at its loop.
        sample-base (+ st-header-size (* patterns block-bytes))
        [samples subinstruments] (read-samples
                                  buffer sample-base headers
                                  (fn [_ header]
                                    (let [words (long (:words header))
                                          loop-start (long (:loop-start header))
                                          loop-size (long (:loop-size header))]
                                      {:length (max 0 (- (* 2 words) loop-start))
                                       :skip loop-start
                                       :loop-start 0
                                       :loop-end (* 2 loop-size)
                                       :volume (long (:volume header))
                                       :finetune (finetune-value (:finetune header))
                                       :flags (if (> loop-size 1) #{:loop} #{})})))]
    (module/module
     {:format :st
      :name (bytes/string-at buffer 0 20)
      :type "Ultimate Soundtracker"
      :channels 4
      :orders orders
      :restart (if (< (long restart) (long song-length)) restart 0)
      :initial-speed 6
      :initial-bpm 125
      :global-volume 64
      :flags #{:amiga-mod-range}
      :quirks #{:no-bpm}
      :flow-mode module/flow-generic
      :read-event-type :mod
      ;; Soundtracker is an Amiga tracker and `st_load.c` chooses no rate.
      :c4-rate module/pal-c4-rate
      :channel-defaults (channel-pans 4)
      :samples samples
      :instruments (module/instruments-for-samples samples subinstruments)
      :patterns patterns-models})))

;; ---------------------------------------------------------------------------
;; Dispatch
;; ---------------------------------------------------------------------------

(defn probe
  "The format `buffer` appears to be (`:mod`, `:flt` or `:st`), or nil.

  A magic is conclusive for Startrekker; a MOD's is not — `mod_test` refuses
  files that carry one at 1080 without being modules, so the header has to be
  plausible too. Soundtracker has no magic at all, so its heuristic header is
  tried last."
  [buffer]
  (cond
    (flt-match buffer) :flt
    (and (magic-match buffer) (mod-recognized? buffer {:xmp/format :mod})) :mod
    (st-module? buffer) :st
    :else nil))

(defn parse
  "Parse `buffer` as whichever MOD-family format it is, or throw
  `:unsupported-format`."
  [buffer]
  (case (probe buffer)
    :mod (parse-mod buffer)
    :flt (parse-flt buffer)
    :st (parse-st buffer)
    (bytes/fail! {:xmp/format :mod}
                 "the file is not a MOD, Startrekker or Soundtracker module"
                 {:xmp/error :unsupported-format
                  :size (bytes/byte-count buffer)})))
