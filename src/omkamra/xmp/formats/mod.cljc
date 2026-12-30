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
  (:require [omkamra.xmp.bytes :as bytes]
            [omkamra.xmp.module :as module]))

;; ---------------------------------------------------------------------------
;; Layout constants
;; ---------------------------------------------------------------------------

(def ^:private mod-header-size 1084)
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
;; Typed PCM
;; ---------------------------------------------------------------------------

(defn- pcm-array
  "A signed 16-bit PCM buffer of `length` frames."
  [length]
  #?(:clj (short-array (int length))
     :cljs (js/Int16Array. length)))

(defn- set-pcm!
  [pcm index value]
  #?(:clj (aset ^shorts pcm (int index) (short value))
     :cljs (aset pcm index value)))

(defn- sample-pcm
  "Read up to `length` signed 8-bit frames at `offset` as signed 16-bit frames.

  MOD, FLT and ST sample data is signed 8-bit (unlike S3M's unsigned data, which
  its own parser will convert); scaling by 256 puts every sample of every format
  on one path in the pool.

  A sample that runs past the end of the file is truncated to what is there — the
  last sample of an otherwise complete module is short surprisingly often, and
  libxmp shortens it rather than refusing the module. Structural damage (missing
  pattern data) is still a failure; a short sample is just a short sample."
  [buffer offset length]
  (let [offset (max 0 (int offset))
        available (max 0 (- (bytes/byte-count buffer) offset))
        length (min (int length) available)
        pcm (pcm-array length)]
    (dotimes [index length]
      (set-pcm! pcm index
                (* 256 (bytes/signed-byte (bytes/byte-at buffer (+ offset index))))))
    pcm))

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

(def ^:private fixed-magics
  {"M.K." {:format :mod :tracker "Protracker" :channels 4 :quirks #{:protracker}}
   "M!K!" {:format :mod :tracker "Protracker" :channels 4 :quirks #{:protracker}}
   "N.T." {:format :mod :tracker "Noisetracker" :channels 4 :quirks #{:no-bpm}}
   "M&K!" {:format :mod :tracker "Noisetracker" :channels 4 :quirks #{:no-bpm}}
   "FLT4" {:format :flt :tracker "Startrekker" :channels 4 :quirks #{}}
   "EXO4" {:format :flt :tracker "Startrekker" :channels 4 :quirks #{}}
   "FLT8" {:format :flt :tracker "Startrekker" :channels 8 :quirks #{}}
   "EXO8" {:format :flt :tracker "Startrekker" :channels 8 :quirks #{}}})

(defn- digit?
  [byte]
  (and (some? byte) (>= (long byte) 0x30) (<= (long byte) 0x39)))

(defn- magic-at
  "The four magic bytes at 1080 as a string, or nil when the file is too short."
  [buffer]
  (when (>= (bytes/byte-count buffer) mod-header-size)
    (bytes/string-at buffer 1080 4)))

(defn- magic-descriptor
  "The fixed magic's descriptor, or the channel count of an `xCHN`/`xxCH` magic,
  or nil.

  `xxCH` is two digits and `CH`, `xCHN` one digit and `CHN` — the signatures
  FastTracker wrote for its wider modules and its 6- and 8-channel ones."
  [buffer]
  (when-let [magic (magic-at buffer)]
    (or (get fixed-magics magic)
        (let [[a b c d] (mapv (fn [index] (bytes/byte-at buffer (+ 1080 index)))
                              (range 4))]
          (cond
            (and (digit? a) (digit? b) (= 0x43 c) (= 0x48 d))
            (let [channels (+ (* 10 (- (long a) 0x30)) (- (long b) 0x30))]
              (when (<= 1 channels max-channels)
                {:format :mod :tracker "FastTracker" :channels channels
                 :quirks #{:protracker}}))
            (and (digit? a) (= 0x43 b) (= 0x48 c) (= 0x4e d))
            (let [channels (- (long a) 0x30)]
              (when (<= 1 channels max-channels)
                {:format :mod :tracker "FastTracker" :channels channels
                 :quirks #{:protracker}}))
            :else nil)))))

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

(defn- read-samples
  "Read every declared sample's PCM from `offset` on, in order.

  `prepare` gets `(index header)` and returns `{:length :skip :loop-start
  :loop-end :volume :finetune :flags}`; the format decides what its header means
  (Soundtracker, for instance, skips the part before the loop). A zero-length
  sample still gets a header, so its name and volume survive even with no PCM."
  [buffer offset headers prepare]
  (loop [index 0
         offset (long offset)
         result []]
    (if (< index (count headers))
      (let [header (nth headers index)
            {:keys [length skip loop-start loop-end volume finetune flags]}
            (prepare index header)
            length (max 0 (long (or length 0)))
            skip (max 0 (long (or skip 0)))]
        (if (zero? length)
          (recur (inc index) offset
                 (conj result (module/sample {:name (:name header)
                                              :volume (long (or volume 0))
                                              :finetune (long (or finetune 0))})))
          (let [pcm (sample-pcm buffer (+ offset skip) length)
                actual (long (module/frame-count pcm))
                ;; A truncated sample's loop has to shrink with it, and a loop
                ;; that no longer encloses anything is dropped.
                loop-start (min (long (or loop-start 0)) actual)
                loop-end (min (long (or loop-end 0)) actual)
                flags (if (and (contains? (or flags #{}) :loop) (> loop-end loop-start))
                        #{:loop}
                        #{})]
            (recur (inc index)
                   (+ offset skip length)
                   (conj result
                         (module/sample {:name (:name header)
                                         :data pcm
                                         :loop-start loop-start
                                         :loop-end loop-end
                                         :volume (long (or volume 0))
                                         :finetune (long (or finetune 0))
                                         :flags flags}))))))
      [result offset])))

(defn- one-instrument-per-sample
  "A MOD has no instruments: sample `i` is instrument `i`, played across the
  whole keyboard. The model still gets one instrument per sample so the engine
  has a single shape to read, with a one-entry keymap because a MOD keymap is
  trivial (the play path is sample-numbered, not key-mapped)."
  [samples]
  (mapv (fn [index sample]
          (module/instrument {:keymap [[0 0]]
                              :subinstruments [{:sample index
                                                :volume (long (:volume sample))
                                                :finetune (long (:finetune sample))}]}))
        (range)
        samples))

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
  two 4-channel blocks, the first four channels then the second four."
  [buffer base count descriptor decode]
  (let [channels (:channels descriptor)
        flt8? (and (= :flt (:format descriptor)) (> channels 4))]
    (mapv (fn [index]
            (let [tracks (if flt8?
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

(defn- parse-tracker
  "The shared body of the MOD and Startrekker parsers."
  [buffer descriptor context]
  (let [title (bytes/string-at buffer 0 20)
        headers (mapv (fn [index]
                        (read-sample-header buffer (+ 20 (* index sample-header-size))
                                            context))
                      (range mod-sample-count))
        song-length (bytes/byte! buffer 950 context)
        restart (bytes/byte! buffer 951 context)
        raw-orders (vec (mapv (fn [index] (bytes/byte! buffer (+ 952 index) context))
                              (range 128)))
        channels (:channels descriptor)
        flt8? (and (= :flt (:format descriptor)) (> channels 4))
        pattern-count (min max-patterns (pattern-count raw-orders descriptor))
        pattern-bytes (if flt8?
                        (* pattern-count 2 block-bytes)
                        (* pattern-count rows-per-pattern channels bytes-per-event))
        _ (when (> (+ mod-header-size pattern-bytes) (bytes/byte-count buffer))
            (bytes/fail! context "pattern data ran past the end of the file"
                         {:xmp/error :truncated
                          :patterns pattern-count
                          :expected (+ mod-header-size pattern-bytes)
                          :size (bytes/byte-count buffer)}))
        decode (if (= :flt (:format descriptor))
                 decode-noisetracker-event
                 decode-protrakter-event)
        patterns (read-patterns buffer mod-header-size pattern-count descriptor decode)
        sample-offset (+ mod-header-size pattern-bytes)
        ;; The player walks `song-length` orders, so the table the model carries
        ;; is that prefix — an `FLT8` table first turned from blocks into
        ;; patterns, exactly as `libxmp` rewrites it (`flt_load.c`).
        orders (let [orders (if flt8? (mapv #(bit-shift-right % 1) raw-orders) raw-orders)]
                 (subvec orders 0 (min 128 (long song-length))))
        [samples _] (read-samples
                     buffer sample-offset headers
                     (fn [_ header]
                       (let [length (* 2 (long (:words header)))
                             loop-start (* 2 (long (:loop-start header)))
                             loop-size (* 2 (long (:loop-size header)))
                             loop-end (min length (+ loop-start loop-size))
                             ;; libxmp only calls a sample looped when the loop
                             ;; is longer than one word and lies within the sample.
                             looped? (and (> (long (:loop-size header)) 1)
                                          (>= loop-end 4))]
                         {:length length
                          :loop-start loop-start
                          :loop-end (if looped? loop-end 0)
                          :volume (long (:volume header))
                          :finetune (finetune-value (:finetune header))
                          :flags (if looped? #{:loop} #{})})))]
    (module/module
     {:format (:format descriptor)
      :name title
      :type (str (:tracker descriptor) " " (or (magic-at buffer) (name (:format descriptor))))
      :channels channels
      :orders orders
      ;; A restart byte is a position only when it is inside the song; 0x7f/0x78
      ;; are sentinels, not positions.
      :restart (if (and (< (long restart) 0x7f)
                        (< (long restart) (long song-length)))
                 restart 0)
      :initial-speed 6
      :initial-bpm 125
      :global-volume 64
      :flags #{}
      :quirks (:quirks descriptor)
      :samples samples
      :instruments (one-instrument-per-sample samples)
      :patterns patterns})))

(defn parse-mod
  "Parse a ProTracker/Noisetracker/FastTracker module whose magic announces it.
  Throws when the magic is unknown or the body is truncated."
  [buffer]
  (let [descriptor (magic-descriptor buffer)]
    (when-not (and descriptor (= :mod (:format descriptor)))
      (bytes/fail! {:xmp/format :mod}
                   "the file does not carry a MOD signature"
                   {:xmp/error :unsupported-format}))
    (parse-tracker buffer descriptor {:xmp/format :mod})))

(defn parse-flt
  "Parse a Startrekker `FLT4`/`FLT8` (or `EXO4`/`EXO8`) module."
  [buffer]
  (let [descriptor (magic-descriptor buffer)]
    (when-not (and descriptor (= :flt (:format descriptor)))
      (bytes/fail! {:xmp/format :flt}
                   "the file does not carry a Startrekker signature"
                   {:xmp/error :unsupported-format}))
    (parse-tracker buffer descriptor {:xmp/format :flt})))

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
        [samples _] (read-samples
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
      :flags #{}
      :quirks #{:no-bpm}
      :samples samples
      :instruments (one-instrument-per-sample samples)
      :patterns patterns-models})))

;; ---------------------------------------------------------------------------
;; Dispatch
;; ---------------------------------------------------------------------------

(defn probe
  "The format `buffer` appears to be (`:mod`, `:flt` or `:st`), or nil.

  A magic is conclusive; Soundtracker has none, so its heuristic header is tried
  only after the magic fails."
  [buffer]
  (cond
    (magic-descriptor buffer) (:format (magic-descriptor buffer))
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
