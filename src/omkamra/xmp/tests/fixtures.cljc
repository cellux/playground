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
  "The magics whose channel count is in the signature rather than in its digits.
  The three Atari signatures matter here because `mod_load.c` reads all of them
  and their widths are fixed too."
  {"M.K." 4 "M!K!" 4 "N.T." 4 "M&K!" 4
   "FLT4" 4 "EXO4" 4 "FLT8" 8 "EXO8" 8
   "CD61" 6 "CD81" 8 "TDZ1" 1 "TDZ2" 2 "TDZ3" 3 "TDZ4" 4
   "FA04" 4 "FA06" 6 "FA08" 8 ".M.K" 4})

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
                             (padded magic 4)
                             (when (#{"FA04" "FA06" "FA08"} magic) [0 64 0 0])))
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
  patterns played.

  **A fixture that is meant to be a module needs a sample with data**:
  `st_load.c` refuses one whose samples total fewer than eight bytes
  (`smp_size < 8`), which is four words, because nothing else in a fifteen-sample
  header says the file is a module at all. `fixtures_test` holds that rule."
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

(def s3m-rows-per-pattern
  "Scream Tracker's patterns are always sixty-four rows, whatever a fixture asks
  for; `s3m-pattern` says why that has to be written down."
  64)

(defn s3m-pattern
  "A packed S3M pattern from rows of cells, each cell a map with a `:channel` and
  any of `:note` `:ins` `:vol` `:fxt` `:fxp`. A row is ended by a `0` byte.

  A pattern is sixty-four rows, so a short one is padded with empty rows. That is
  not decoration: `libxmp`'s S3M loader reads rows until it has sixty-four
  whatever the length field says — a short pattern makes it read on into whatever
  follows the pattern, and off the end of the file if nothing does, which makes
  the module fail to load at all. A *longer* row list is left alone, so a test can
  still show the parser stopping at sixty-four; and a test that wants exact bytes
  (a truncated pattern, say) passes them as `{:bytes [...]}`."
  [rows]
  (let [rows (into (vec rows) (repeat (max 0 (- s3m-rows-per-pattern (count rows))) []))
        stream (vec (mapcat (fn [row]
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
         ;; `uc 16` is what Scream Tracker 3.20 itself writes, and it keeps the
         ;; header out of the ModPlug/PlayerPRO fingerprints (`s3m_load.c` reads a
         ;; header with `uc` and `dp` both zero as somebody else's).
         flags 0 version 0x1320 ffi 2 gv 64 is 6 it 125 mv 0x30 uc 16 dp 0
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

;; ---------------------------------------------------------------------------
;; XM
;; ---------------------------------------------------------------------------

(defn- zero-padded
  "`values` as bytes, zero-padded to exactly `length`."
  [values length]
  (let [kept (vec (take (long length) (map #(bit-and 0xff (long %)) values)))]
    (into kept (repeat (- (long length) (count kept)) 0))))

(defn- xm-event-bytes
  "One packed XM event: a flag byte whose bits say which of `:note` `:ins`
  `:vol` `:fxt` `:fxp` follow, then those fields.

  `:note` is FT2's own numbering (1 is C-0), not the model's."
  [{:keys [note ins vol fxt fxp]}]
  (let [note? (some? note) ins? (some? ins) vol? (some? vol)
        fxt? (some? fxt) fxp? (some? fxp)
        flag (bit-or 0x80
                     (if note? 0x01 0) (if ins? 0x02 0) (if vol? 0x04 0)
                     (if fxt? 0x08 0) (if fxp? 0x10 0))]
    (into [flag]
          (concat (when note? [(bit-and 0xff (long note))])
                  (when ins? [(bit-and 0xff (long ins))])
                  (when vol? [(bit-and 0xff (long vol))])
                  (when fxt? [(bit-and 0xff (long fxt))])
                  (when fxp? [(bit-and 0xff (long fxp))])))))

(defn xm-raw-pattern
  "A pattern whose header is written to describe `data`, whatever bytes it holds.

  A test that needs a pattern no well-formed builder would emit — a truncated
  event, an unpacked one — builds it from this."
  [rows data]
  (into (vec (concat (little-quad 9) [0] (little-pair rows) (little-pair (count data))))
        data))

(defn xm-events
  "The packed event stream of a pattern.

  `rows` is a vector of rows, each a vector of cells carrying a `:channel`; a
  channel a row does not mention is written as the one-byte empty event every
  tracker writes."
  [channels rows]
  (vec (mapcat (fn [row]
                 (mapcat (fn [channel]
                           (if-let [cell (first (filter #(= channel (:channel %)) row))]
                             (xm-event-bytes cell)
                             [0x80]))
                         (range channels)))
               rows)))

(defn xm-pattern
  "One XM pattern's header and packed events."
  [channels rows]
  (xm-raw-pattern (count rows) (xm-events channels rows)))

(defn- xm-sample-header
  "One 40-byte XM sample header. `:type` bit 0 is a forward loop, bit 1 a
  ping-pong loop and bit 4 a 16-bit sample; `:length` is in *bytes*."
  [{:keys [name length loop-start loop-length volume finetune type pan relnote reserved]
    :or {name "" length 0 loop-start 0 loop-length 0 volume 64 finetune 0 type 0
         pan 128 relnote 0 reserved 0}}]
  (into []
        (concat (little-quad length)
                (little-quad loop-start)
                (little-quad loop-length)
                [(bit-and 0xff (long volume))
                 (bit-and 0xff (long finetune))
                 (bit-and 0xff (long type))
                 (bit-and 0xff (long pan))
                 (bit-and 0xff (long relnote))
                 (bit-and 0xff (long reserved))]
                (padded name 22))))

(defn- xm-instrument
  "One XM instrument: its header, the sample headers, and the sample data.

  `:samples` is a vector of `{:data […]} ` maps; a sample's `:data` is written
  verbatim, so a test supplies the delta-encoded bytes the file holds and asserts
  the frames they integrate to."
  [{:keys [name samples size sample-map volume-envelope pan-envelope
           vibrato-waveform vibrato-sweep vibrato-depth vibrato-rate fadeout]
    :or {name "" samples [] sample-map (vec (repeat 96 0)) fadeout 0}}]
  (let [sample-headers (mapv xm-sample-header samples)
        extended (when (>= (long (or size 241)) 241)
                   (let [v (or volume-envelope {}) p (or pan-envelope {})
                         v-points (vec (take 24 (concat (:points v) (repeat 24 0))))
                         p-points (vec (take 24 (concat (:points p) (repeat 24 0))))]
                     (concat sample-map
                             (mapcat little-pair v-points)
                             (mapcat little-pair p-points)
                             [(or (:count v) 0) (or (:count p) 0)
                              (or (:sustain v) 0) (or (:loop-start v) 0) (or (:loop-end v) 0)
                              (or (:sustain p) 0) (or (:loop-start p) 0) (or (:loop-end p) 0)
                              (or (:type v) 0) (or (:type p) 0)
                              (or vibrato-waveform 0) (or vibrato-sweep 0)
                              (or vibrato-depth 0) (or vibrato-rate 0)]
                             (little-pair (or fadeout 0)))))]
    (into []
          (concat (little-quad (or size 241))
                  (padded name 22)
                  [0]
                  (little-pair (count samples))
                  (little-quad 40)
                  (or extended [])
                  (mapcat identity sample-headers)
                  (mapcat (comp #(mapv (fn [byte] (bit-and 0xff (long byte))) %) :data)
                          samples)))))

(defn xm-file
  "Assemble a synthetic XM byte buffer.

  * `:name`, `:tracker` (20 bytes), `:orders` (padded to `:headersz - 20`),
    `:channels`, `:restart`, `:version`, `:flags`, `:speed`, `:bpm`
  * `:patterns` — a vector of rows-of-cells, or `nil` for a pattern that stores
    nothing (an empty 9-byte header)
  * `:instruments` — a vector of maps for `xm-instrument`
  * `:headersz` — the header size field; the data begins at `headersz + 60`"
  [{:keys [name tracker orders channels restart version flags speed bpm headersz patterns instruments]
    :or {name "" tracker "FastTracker v2.00" orders [] channels 4 restart 0
         version 0x0104 flags 0 speed 6 bpm 125 headersz 276
         patterns [] instruments []}}]
  (let [header (into []
                     (concat (padded "Extended Module:" 16)
                             [(int \space)]
                             (padded name 20)
                             [0x1a]
                             (padded tracker 20)
                             (little-pair version)
                             (little-quad headersz)
                             (little-pair (count orders))
                             (little-pair restart)
                             (little-pair channels)
                             (little-pair (count patterns))
                             (little-pair (count instruments))
                             (little-pair flags)
                             (little-pair speed)
                             (little-pair bpm)))
        order-bytes (zero-padded orders (- (long headersz) 20))
        patterns-bytes (vec (mapcat (fn [pattern]
                                      (cond
                                        (nil? pattern)
                                        (concat (little-quad 9) [0] (little-pair 0) (little-pair 0))
                                        (and (map? pattern) (contains? pattern :bytes))
                                        (vec (:bytes pattern))
                                        (and (map? pattern) (contains? pattern :events))
                                        (xm-raw-pattern (:rows pattern 0)
                                                        (xm-events channels (:events pattern)))
                                        :else (xm-pattern channels pattern)))
                                    patterns))
        instruments-bytes (vec (mapcat xm-instrument instruments))]
    (->bytes (into [] (concat header order-bytes patterns-bytes instruments-bytes)))))

;; ---------------------------------------------------------------------------
;; Impulse Tracker
;; ---------------------------------------------------------------------------

(defn- it-note-byte
  "The byte an IT pattern stores for a note.

  A note is stored one lower than `libxmp` numbers it — `:note 49` is C-4 in the
  model and `48` in the file — and the three markers are their own bytes."
  [note]
  (case note
    :key-off 0xff
    :key-cut 0xfe
    :key-fade 0x80
    (bit-and 0xff (dec (long note)))))

(defn it-event
  "One packed IT event: the channel byte, the mask, then the fields the mask's
  low nibble names.

  A field *present in the cell* is read from the file; a field named in
  `:recall` is not, and the mask's high nibble says to copy the channel's
  previous event instead. The two are independent, which is exactly what makes
  the format compact."
  [cell]
  (let [channel (long (:channel cell))
        recall (set (:recall cell))
        mask (bit-or (if (contains? cell :note) 0x01 0)
                     (if (contains? cell :ins) 0x02 0)
                     (if (contains? cell :vol) 0x04 0)
                     (if (or (contains? cell :fxt) (contains? cell :fxp)) 0x08 0)
                     (if (contains? recall :note) 0x10 0)
                     (if (contains? recall :ins) 0x20 0)
                     (if (contains? recall :vol) 0x40 0)
                     (if (contains? recall :fxt) 0x80 0))]
    (into [(bit-or 0x80 (bit-and 0x3f (inc channel))) mask]
          (concat (when (contains? cell :note) [(it-note-byte (:note cell))])
                  (when (contains? cell :ins) [(bit-and 0xff (long (:ins cell)))])
                  (when (contains? cell :vol) [(bit-and 0xff (long (:vol cell)))])
                  (when (or (contains? cell :fxt) (contains? cell :fxp))
                    [(bit-and 0xff (long (or (:fxt cell) 0)))
                     (bit-and 0xff (long (or (:fxp cell) 0)))])))))

(defn it-pattern
  "A packed IT pattern from rows of cells, each with a `:channel`. A row is
  ended by a `0` byte.

  The pattern header's length counts the events only: a file's patterns are
  stored back to back, so the eight bytes of header are not part of it."
  [rows]
  (let [stream (vec (mapcat (fn [row]
                              (concat (mapcat it-event row) [0]))
                            rows))]
    ;; `into` a *vector*: onto a seq, `conj` prepends, which would put the
    ;; header at the end of the pattern.
    (into []
          (concat (little-pair (count stream))
                  (little-pair (count rows))
                  (little-quad 0)
                  stream))))

(defn it-envelope
  "An 82-byte IT envelope. A point is `[frame value]`; the file holds
  twenty-five of them and the count says how many are real."
  [{:keys [flags points loop-start loop-end sustain-start sustain-end]
    :or {flags 0 points [] loop-start 0 loop-end 0 sustain-start 0 sustain-end 0}}]
  (into []
        (concat [(bit-and (long flags) 0xff) (count points)
                 (bit-and (long loop-start) 0xff) (bit-and (long loop-end) 0xff)
                 (bit-and (long sustain-start) 0xff) (bit-and (long sustain-end) 0xff)]
                (mapcat (fn [[x y]]
                          [(bit-and (long y) 0xff)
                           (bit-and (long x) 0xff)
                           (bit-and (bit-shift-right (long x) 8) 0xff)])
                        (take 25 (concat points (repeat [0 0]))))
                [0])))

(defn it-instrument
  "A 550-byte IT instrument: the 64-byte header, the 240-byte key table
  (120 pairs of `[note sample-plus-one]`), then the volume, pan and
  pitch-or-filter envelopes."
  [{:keys [name nna dct dca fadeout gbv dfp rv rp trkvers ifc ifr keys
           volume-envelope pan-envelope frequency-envelope]
    :or {name "" nna 0 dct 0 dca 0 fadeout 0 gbv 128 dfp 32 rv 0 rp 0
         trkvers 0x0214 ifc 0 ifr 0 keys (vec (repeat 120 [0 0]))}}]
  (into []
        (concat (mapv int "IMPI")
                (repeat 12 0)
                [0 (bit-and nna 0xff) (bit-and dct 0xff) (bit-and dca 0xff)]
                (little-pair fadeout)
                [0 32 (bit-and gbv 0xff) (bit-and dfp 0xff)
                 (bit-and rv 0xff) (bit-and rp 0xff)]
                (little-pair trkvers)
                [(count keys) 0]
                (padded name 26)
                [(bit-and ifc 0xff) (bit-and ifr 0xff) 0 0]
                (little-pair 0)
                (mapcat (fn [[note sample]] [(bit-and note 0xff) (bit-and sample 0xff)])
                        (take 120 (concat keys (repeat [0 0]))))
                (it-envelope (or volume-envelope {}))
                (it-envelope (or pan-envelope {}))
                (it-envelope (or frequency-envelope {})))))

(defn it-sample-header
  "An 80-byte IT sample header. `:length` is in *frames*; `:data` is not part
  of the header but wherever `:sample-pointer` says."
  [{:keys [name gvl flags vol convert dfp length loop-begin loop-end c5spd
           sustain-begin sustain-end sample-pointer vis vid vir vit]
    :or {name "" gvl 64 flags 1 vol 64 convert 1 dfp 32 length 0 loop-begin 0
         loop-end 0 c5spd 8363 sustain-begin 0 sustain-end 0 sample-pointer 0
         vis 0 vid 0 vir 0 vit 0}}]
  (into []
        (concat (mapv int "IMPS")
                (repeat 12 0)
                [0 (bit-and gvl 0xff) (bit-and flags 0xff) (bit-and vol 0xff)]
                (padded name 26)
                [(bit-and convert 0xff) (bit-and dfp 0xff)]
                (little-quad length)
                (little-quad loop-begin)
                (little-quad loop-end)
                (little-quad c5spd)
                (little-quad sustain-begin)
                (little-quad sustain-end)
                (little-quad sample-pointer)
                [(bit-and vis 0xff) (bit-and vid 0xff)
                 (bit-and vir 0xff) (bit-and vit 0xff)])))

(defn- place
  "Lay blocks end to end from `offset`, returning `[offsets end]` — the file
  offset of each block, and where the last one ended. A nil block takes no room
  and gets offset zero, which is how a file says “no such pattern”."
  [blocks offset]
  (loop [blocks (seq blocks) offset (long offset) offsets []]
    (if-let [block (first blocks)]
      (if block
        (recur (next blocks) (+ offset (count block)) (conj offsets offset))
        (recur (next blocks) offset (conj offsets 0)))
      [offsets offset])))

(defn it-file
  "Assemble a synthetic IT byte buffer.

  The file is laid out the way Impulse Tracker writes one: a 192-byte header,
  the order list, an instrument pointer table, a sample pointer table and a
  pattern pointer table, then patterns, instruments, sample headers and sample
  data — each at an absolute file offset its pointer names.

  Options:

  * `:name` `:orders`
  * `:cwt` `:cmwt` `:flags` `:gv` `:mv` `:is` `:it` `:special`
  * `:channel-pans` `:channel-volumes` — the header's two 64-byte tables
  * `:patterns`    — rows of cells, `nil` for a pattern whose pointer is `0`, or
                     `{:bytes [...]}` for exact bytes
  * `:instruments` — `it-instrument` argument maps
  * `:samples`     — `it-sample-header` argument maps, each with `:data` (the
                     raw source bytes it points at)"
  [{:keys [name orders patterns instruments samples cwt cmwt flags gv mv is it
           special channel-pans channel-volumes declared-counts midi-macros]
    :or {name "" orders [] patterns [] instruments [] samples []
         cwt 0x0217 cmwt 0x0214 flags 0x0d gv 128 mv 48 is 6 it 125 special 0
         channel-pans (vec (repeat 64 0x20))
         channel-volumes (vec (repeat 64 64))}}]
  (let [patterns (vec patterns)
        instruments (vec instruments)
        samples (vec samples)
        ordnum (count orders)
        insnum (count instruments)
        smpnum (count samples)
        patnum (count patterns)
        ;; A header may *declare* a count the file does not have; that is a
        ;; thing to be able to build, so the declared counts are overridable.
        declared (merge {:ordnum ordnum :insnum insnum :smpnum smpnum :patnum patnum}
                        declared-counts)
        table-end (+ 192 (long (:ordnum declared)) (* 4 (long (:insnum declared)))
                     (* 4 (long (:smpnum declared))) (* 4 (long (:patnum declared))))
        ;; `load_it_midi_config`'s block, when a caller asks for one: nine unused
        ;; 32-byte global macros, sixteen `SFx` parametered ones and 128 `Zxx`
        ;; fixed ones. It sits right after the pointer tables (and would follow an
        ;; edit history, which this fixture does not build).
        config-block (when midi-macros
                       (vec (concat (repeat (* 9 32) 0)
                                    (mapcat #(padded % 32) (:param midi-macros))
                                    (mapcat #(padded % 32) (:fixed midi-macros)))))
        table-base (+ table-end (long (if config-block (count config-block) 0)))
        packed (mapv (fn [pattern]
                       (cond
                         (nil? pattern) nil
                         (= :empty pattern) nil
                         (and (map? pattern) (contains? pattern :bytes))
                         (vec (:bytes pattern))
                         :else (it-pattern pattern)))
                     patterns)
        [pattern-offsets after-patterns] (place packed table-base)
        instrument-blocks (mapv it-instrument instruments)
        [instrument-offsets headers-start] (place instrument-blocks after-patterns)
        [sample-header-offsets data-start]
        (place (repeat smpnum (vec (repeat 80 0))) headers-start)
        data-blocks (mapv (fn [sample] (vec (:data sample))) samples)
        [data-offsets total] (place data-blocks data-start)
        sample-headers (mapv (fn [sample offset]
                               (it-sample-header (assoc sample :sample-pointer offset)))
                             samples data-offsets)
        header (into []
                     (concat (mapv int "IMPM")
                             (padded name 26)
                             [8 16]
                             (little-pair (:ordnum declared)) (little-pair (:insnum declared))
                             (little-pair (:smpnum declared)) (little-pair (:patnum declared))
                             (little-pair cwt) (little-pair cmwt)
                             (little-pair flags) (little-pair special)
                             [(bit-and (long gv) 0xff) (bit-and (long mv) 0xff)
                              (bit-and (long is) 0xff) (bit-and (long it) 0xff)
                              0x80 0]
                             (little-pair 0) (little-quad 0) (little-quad 0)
                             (mapv #(bit-and 0xff (long %)) channel-pans)
                             (mapv #(bit-and 0xff (long %)) channel-volumes)))
        tables (concat orders
                       (mapcat little-quad instrument-offsets)
                       (mapcat little-quad sample-header-offsets)
                       (mapcat little-quad pattern-offsets))
        out (vec (repeat total 0))
        put (fn [out offset values]
              (reduce-kv (fn [out index value]
                           (assoc out (+ (long offset) (long index))
                                  (bit-and 0xff (long value))))
                         out (vec values)))]
    (->bytes
     (as-> out out
       (put out 0 (concat header tables))
       (if config-block (put out table-end config-block) out)
       (reduce (fn [out [offset block]]
                 (if block (put out offset block) out))
               out (map vector pattern-offsets packed))
       (reduce (fn [out [offset block]] (put out offset block))
               out (map vector instrument-offsets instrument-blocks))
       (reduce (fn [out [offset block]] (put out offset block))
               out (map vector sample-header-offsets sample-headers))
       (reduce (fn [out [offset block]] (put out offset block))
               out (map vector data-offsets data-blocks))))))
