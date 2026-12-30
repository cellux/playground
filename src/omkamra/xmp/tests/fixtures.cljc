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

;; ---------------------------------------------------------------------------
;; S3M
;; ---------------------------------------------------------------------------

(defn s3m-chset
  "A 32-byte S3M channel-setting table with `channels` enabled, alternating left
  and right; the rest are `0xff` (disabled)."
  [channels]
  (vec (map-indexed (fn [index _]
                      (if (< index (long channels))
                        (if (even? index) 0x00 0x08)
                        0xff))
                    (range 32))))

(defn- little-pair
  "A 16-bit little-endian value as two bytes — unlike the MOD family, S3M is."
  [value]
  [(bit-and (long value) 0xff) (bit-and (bit-shift-right (long value) 8) 0xff)])

(defn- little-quad
  [value]
  (let [value (long value)]
    [(bit-and value 0xff)
     (bit-and (bit-shift-right value 8) 0xff)
     (bit-and (bit-shift-right value 16) 0xff)
     (bit-and (bit-shift-right value 24) 0xff)]))

(defn- s3m-note-byte
  "The packed note byte for a libxmp note number (`13` is C-0), `254` for
  `:key-off`, or `255` for an empty note.

  S3M packs a note as `octave·16 + semitone`, not as the note number, so the
  two have to be converted, not offset."
  [note]
  (cond
    (nil? note) 255
    (= :key-off note) 254
    :else (let [step (- (long note) 13)]
            (bit-and 0xff (+ (* 16 (quot step 12)) (rem step 12))))))

(defn- s3m-event-bytes
  "One packed event: the channel-and-flags byte, then a note and instrument, a
  volume and an effect wherever the cell asks for them.

  `:vol` is the volume the *model* sees (1–255); the file stores one less, so
  `:vol 1` is a stored `0` and `:vol 255` is a stored `254`."
  [channel {:keys [note ins vol fxt fxp]}]
  (let [ni? (or (some? ins) (some? note))
        v? (pos? (long (or vol 0)))
        f? (or (some? fxt) (some? fxp))
        flags (bit-or (long channel)
                      (if ni? 0x20 0)
                      (if v? 0x40 0)
                      (if f? 0x80 0))]
    (into [flags]
          (concat (when ni? [(s3m-note-byte note) (bit-and 0xff (long (or ins 0)))])
                  (when v? [(bit-and 0xff (dec (long vol)))])
                  (when f? [(bit-and 0xff (long (or fxt 0)))
                            (bit-and 0xff (long (or fxp 0)))])))))

(defn s3m-pattern
  "A packed S3M pattern from rows of cells, each cell a map with a `:channel` and
  any of `:note` `:ins` `:vol` `:fxt` `:fxp`. A row is ended by a `0` byte."
  [rows]
  (let [stream (vec (mapcat (fn [row]
                              (concat (mapcat (fn [cell] (s3m-event-bytes (:channel cell) cell))
                                              row)
                                      [0]))
                            rows))
        total (+ 2 (count stream))]
    (into (little-pair total) stream)))

(defn- s3m-instrument-header
  "An 80-byte S3M instrument header. `:type` 1 is a sample, 2 or more an AdLib
  FM patch (whose magic is `SCRI` instead of `SCRS`)."
  [{:keys [type name memseg length loop-start loop-end volume pack flags c2spd magic]
    :or {type 1 name "" memseg 0 length 0 loop-start 0 loop-end 0 volume 0
         pack 0 flags 0 c2spd 8363}}]
  (let [magic (or magic (if (= 1 (long type)) "SCRS" "SCRI"))]
    (into []
          (concat [(bit-and (long type) 0xff)]
                  (repeat 12 0)
                  [(bit-and (bit-shift-right (long memseg) 16) 0xff)]
                  (little-pair (bit-and 0xffff (long memseg)))
                  (little-quad length)
                  (little-quad loop-start)
                  (little-quad loop-end)
                  [(bit-and (long volume) 0xff) 0 (bit-and (long pack) 0xff)
                   (bit-and (long flags) 0xff)]
                  (little-pair c2spd)
                  (repeat 14 0)
                  (padded name 28)
                  (padded magic 4)))))

(defn s3m-file
  "Assemble a synthetic S3M byte buffer.

  The file is laid out the way Scream Tracker 3 writes one: a 96-byte header,
  the order list, an instrument pointer table, a pattern pointer table, an
  optional 32-byte default-pan table, then patterns, instrument headers and
  sample data each at their own 16-byte paragraph.

  Options:

  * `:name` `:orders` `:chset`
  * `:patterns`    — a vector of rows-of-cells, `nil` for a pattern whose pointer
                     is `0` (which stores nothing), or `{:bytes [...]}`` for a
                     pattern's exact packed bytes
  * `:instruments` — a vector of maps: `:type` `:name` `:data` (raw bytes)
                     `:length` `:loop-start` `:loop-end` `:volume` `:pack`
                     `:flags` `:c2spd` `:magic`
  * `:version` `:flags` `:ffi` `:gv` `:is` `:it` `:mv` `:uc` `:dp`
  * `:default-pans` — the 32 raw bytes of the pan table (use with `:dp 0xfc`)"
  [{:keys [name orders patterns instruments chset default-pans
           flags version ffi gv is it mv uc dp]
    :or {name "" orders [] patterns [] instruments []
         flags 0 version 0x1320 ffi 2 gv 64 is 6 it 125 mv 0x30 uc 0 dp 0
         chset (s3m-chset 4)}}]
  (let [orders (vec orders)
        ordnum (count orders)
        insnum (count instruments)
        patnum (count patterns)
        pan? (= 0xfc (long dp))
        header-end (+ 96 ordnum (* 2 insnum) (* 2 patnum) (if pan? 32 0))
        packed (mapv (fn [pattern]
                       (cond
                         (nil? pattern) nil
                         (= :empty pattern) nil
                         ;; A raw pattern, for a test that needs bytes no
                         ;; well-formed builder would emit (a truncated event).
                         (and (map? pattern) (contains? pattern :bytes))
                         (vec (:bytes pattern))
                         :else (s3m-pattern pattern)))
                     patterns)
        place-paragraphs (fn [sizes offset]
                           (loop [sizes sizes offset (long offset) result []]
                             (if-let [size (first sizes)]
                               (let [paragraph (quot (+ offset 15) 16)]
                                 (recur (rest sizes)
                                        (+ (* 16 paragraph) (max 16 (long size)))
                                        (conj result paragraph)))
                               [result offset])))
        [pattern-paragraphs after-patterns]
        (place-paragraphs (mapv #(if % (count %) 0) packed) header-end)
        pattern-pointers (mapv (fn [paragraph block] (if block paragraph 0))
                               pattern-paragraphs packed)
        [instrument-paragraphs after-instruments]
        (place-paragraphs (repeat insnum 80) after-patterns)
        data-blocks (mapv (fn [instrument] (vec (:data instrument))) instruments)
        [sample-paragraphs total]
        (place-paragraphs (mapv count data-blocks) after-instruments)
        ;; An instrument header points at *sample data*, which lives in a
        ;; different paragraph than the header itself.
        instrument-headers (mapv (fn [instrument paragraph]
                                   (s3m-instrument-header
                                    (assoc instrument :memseg paragraph)))
                                 instruments sample-paragraphs)
        header (into []
                     (concat (padded name 28)
                             [0x1a 0x10 0 0]
                             (little-pair ordnum) (little-pair insnum) (little-pair patnum)
                             (little-pair flags) (little-pair version) (little-pair ffi)
                             (mapv int "SCRM")
                             [(bit-and (long gv) 0xff) (bit-and (long is) 0xff)
                              (bit-and (long it) 0xff) (bit-and (long mv) 0xff)
                              (bit-and (long uc) 0xff) (bit-and (long dp) 0xff)]
                             (repeat 8 0)
                             (little-pair 0)
                             (mapv #(bit-and 0xff (long %)) chset)))
        tables (concat orders
                       (mapcat little-pair instrument-paragraphs)
                       (mapcat little-pair pattern-pointers)
                       (if pan? (mapv #(bit-and 0xff (long %)) default-pans) []))
        ;; Every paragraph boundary starts a new region; the bytes between one
        ;; region and the next are the zero padding an S3M file really has.
        out (vec (repeat total 0))
        put (fn [out offset values]
              (reduce-kv (fn [out index value]
                           (assoc out (+ (long offset) (long index))
                                  (bit-and 0xff (long value))))
                         out (vec values)))]
    (->bytes
     (as-> out out
       (put out 0 (concat header tables))
       (reduce (fn [out [paragraph block]]
                 (if block (put out (* 16 (long paragraph)) block) out))
               out (map vector pattern-paragraphs packed))
       (reduce (fn [out [paragraph header]]
                 (put out (* 16 (long paragraph)) header))
               out (map vector instrument-paragraphs instrument-headers))
       (reduce (fn [out [paragraph data]]
                 (put out (* 16 (long paragraph)) data))
               out (map vector sample-paragraphs data-blocks))))))
