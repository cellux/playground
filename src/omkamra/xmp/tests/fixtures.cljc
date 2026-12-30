(ns omkamra.xmp.tests.fixtures
  "Synthetic MOD-family files, assembled byte by byte.

  A parser test is only as good as its input, and a format whose headers are a
  pile of offsets needs input that is *known* down to the byte. These builders
  take a readable description — a title, an order table, patterns of events,
  samples — and lay out the exact bytes a ProTracker, Startrekker or
  Soundtracker file would hold, so a test can state what it expects and point at
  the field that produced it.

  They are `.cljc` deliberately: the same fixtures feed a JVM test today and a
  browser parser test in a later phase."
  (:require [clojure.string :as str]))

;; ---------------------------------------------------------------------------
;; Byte assembly
;; ---------------------------------------------------------------------------

(defn ->bytes
  "A host byte buffer from a sequence of byte values (0–255)."
  [values]
  (let [values (mapv #(bit-and 0xff (long %)) values)]
    #?(:clj (byte-array (map unchecked-byte values))
       :cljs (js/Uint8Array.from (clj->js values)))))

(defn- byte-pair
  "A 16-bit **big-endian** value as two bytes.

  The MOD family keeps its 16-bit sample fields the way the Amiga wrote them,
  high byte first (`libxmp`'s `readmem16b`); everything else in these files is
  byte-sized."
  [value]
  [(bit-and (bit-shift-right (long value) 8) 0xff) (bit-and (long value) 0xff)])

(defn- padded
  "`text` as bytes, padded with NUL to `length` (and truncated if longer)."
  [text length]
  (let [characters (mapv int text)]
    (into (subvec (vec characters) 0 (min length (count characters)))
          (repeat (max 0 (- length (count characters))) 0))))

(defn- digit-character? [character]
  (let [code (int character)]
    (and (>= code 48) (<= code 57))))

(defn- parse-int [text]
  #?(:clj (Integer/parseInt text)
     :cljs (js/parseInt text 10)))

;; The 36 ProTracker periods, C-1 through B-3. A note in the fixture language is
;; a period; `note-period` turns the usual “note number” into one.
(def ^:private periods
  [856 808 762 720 678 640 604 570 538 508 480 453
   428 404 381 360 339 320 302 285 269 254 240 226
   214 202 190 180 170 160 151 143 135 127 120 113])

(def ^:private first-note 49)

(defn note-period
  "The ProTracker period of note `note` (note 49 is C-1, period 856)."
  [note]
  (nth periods (- (long note) first-note)))

;; ---------------------------------------------------------------------------
;; Events
;; ---------------------------------------------------------------------------

(defn event-bytes
  "One 4-byte track event. `:period` is the raw Amiga period (`0` = no note);
  `:ins` is the 1-based sample number; `:fxt`/`:fxp` the effect."
  [{:keys [period ins fxt fxp]
    :or {period 0 ins 0 fxt 0 fxp 0}}]
  (let [period (long period) ins (long ins) fxt (long fxt) fxp (long fxp)]
    [(bit-or (bit-and ins 0xf0) (bit-and (bit-shift-right period 8) 0x0f))
     (bit-and period 0xff)
     (bit-or (bit-shift-left (bit-and ins 0x0f) 4) (bit-and fxt 0x0f))
     (bit-and fxp 0xff)]))

(defn- row-major-block
  "`channels` channels by 64 rows, row-major, with missing events empty."
  [rows channels]
  (into []
        (mapcat (fn [row]
                  (mapcat (fn [channel]
                            (event-bytes (or (get-in rows [row channel]) {})))
                          (range channels))))
        (range 64)))

;; ---------------------------------------------------------------------------
;; Samples
;; ---------------------------------------------------------------------------

(defn- sample-header-bytes
  "A 30-byte ProTracker sample header. `:data` is the raw signed-8-bit sample;
  its length in 16-bit words is `ceil(count/2)`."
  [{:keys [name data finetune volume loop-start loop-size]
    :or {name "" data [] finetune 0 volume 0 loop-start 0 loop-size 0}}]
  (into []
        (concat (padded name 22)
                (byte-pair (quot (+ (count data) 1) 2))
                [(bit-and (long finetune) 0xff) (bit-and (long volume) 0xff)]
                (byte-pair loop-start)
                (byte-pair loop-size))))

(defn- pcm-bytes
  "A sample's data, padded to a whole number of 16-bit words."
  [data]
  (let [data (mapv #(bit-and 0xff (long %)) data)]
    (if (odd? (count data)) (conj data 0) data)))

;; ---------------------------------------------------------------------------
;; The magic
;; ---------------------------------------------------------------------------

(def ^:private fixed-magic-channels
  {"M.K." 4 "M!K!" 4 "N.T." 4 "M&K!" 4
   "FLT4" 4 "EXO4" 4 "FLT8" 8 "EXO8" 8})

(defn- startrekker? [magic]
  (or (str/starts-with? magic "FLT") (str/starts-with? magic "EXO")))

(defn- magic-channels
  "The channel count a magic announces: fixed for the classic signatures, or the
  digits of `xCHN`/`xxCH`."
  [magic]
  (or (get fixed-magic-channels magic)
      (parse-int (apply str (take-while digit-character? magic)))))

;; ---------------------------------------------------------------------------
;; MOD / Startrekker (31 sample headers, magic at 1080)
;; ---------------------------------------------------------------------------

(defn mod-file
  "Assemble a 31-sample MOD-family byte buffer.

  Options:

  * `:magic`    — `\"M.K.\"` (default), `\"8CHN\"`, `\"FLT8\"`, …
  * `:orders`   — the order bytes (padded to 128); for `FLT8` these are block
                  numbers, exactly as the file holds them
  * `:len`      — the song-length byte (defaults to the number of orders given)
  * `:patterns` — a vector of patterns, each a vector of 64 rows of events
  * `:samples`  — a vector of sample maps (padded to 31)
  * `:restart`, `:title`"
  [{:keys [magic title orders patterns samples restart len]
    :or {magic "M.K." title "fixture" orders [0] patterns [] samples [] restart 0}}]
  (let [magic (str magic)
        channels (magic-channels magic)
        flt8? (and (startrekker? magic) (> channels 4))
        sample-headers (into (vec (map sample-header-bytes samples))
                             (repeat (max 0 (- 31 (count samples)))
                                     (sample-header-bytes {})))
        song-length (or len (count orders))
        orders (vec (take 128 (concat orders (repeat 0))))
        header (into []
                     (concat (padded title 20)
                             (mapcat identity sample-headers)
                             [(bit-and (long song-length) 0xff)
                              (bit-and (long restart) 0xff)]
                             orders
                             (padded magic 4)))
        pattern-bytes (into []
                            (mapcat (fn [pattern]
                                      (if flt8?
                                        ;; A real 8-channel pattern is two 4-channel
                                        ;; blocks; a short row is padded so the halves
                                        ;; always exist.
                                        (let [rows (mapv (fn [row]
                                                           (vec (take channels
                                                                      (concat row (repeat {})))))
                                                         pattern)]
                                          (concat (row-major-block (mapv #(subvec % 0 4) rows) 4)
                                                  (row-major-block (mapv #(subvec % 4 8) rows) 4)))
                                        (row-major-block pattern channels))))
                            patterns)
        sample-bytes (into [] (mapcat (comp pcm-bytes :data) samples))]
    (->bytes (into [] (concat header pattern-bytes sample-bytes)))))

;; ---------------------------------------------------------------------------
;; Soundtracker (15 sample headers, 600-byte header, no magic)
;; ---------------------------------------------------------------------------

(defn st-file
  "Assemble a 15-sample Soundtracker byte buffer.

  Soundtracker writes the bytes *before* the loop too, so a sample occupies
  `2 × words` bytes on disk and the parser keeps only the part after
  `:loop-start`. `:len` must be at least one and no more than the number of
  patterns played."
  [{:keys [title orders patterns samples len restart]
    :or {title "fixture" orders [0] patterns [] samples [] len 1 restart 0}}]
  (let [sample-headers (into (vec (map sample-header-bytes samples))
                             (repeat (max 0 (- 15 (count samples)))
                                     (sample-header-bytes {})))
        header (into []
                     (concat (padded title 20)
                             (mapcat identity sample-headers)
                             [(bit-and (long len) 0xff) (bit-and (long restart) 0xff)]
                             (take 128 (concat orders (repeat 0)))))
        pattern-bytes (into [] (mapcat (fn [pattern] (row-major-block pattern 4))) patterns)
        sample-bytes (into [] (mapcat (comp pcm-bytes :data) samples))]
    (->bytes (into [] (concat header pattern-bytes sample-bytes)))))

(defn flt8-orders
  "Turn real pattern numbers into the block numbers a `FLT8` order table holds."
  [orders]
  (mapv #(* 2 (long %)) orders))
