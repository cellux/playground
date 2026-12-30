(ns omkamra.xmp.formats.xm
  "FastTracker II modules.

  An XM is the first format here with a real *instrument* layer: an instrument
  holds up to 32 samples, a 96-entry keymap that picks the sample for a note,
  volume and panning envelopes with sustain and loop points, auto-vibrato, and a
  fadeout. A note names an instrument, the keymap names a sample, and the sample
  header names the tuning — so the engine reads all of that from the
  instrument, as `libxmp`'s mixer does.

  The layout, in file order:

  * an 80-byte fixed header (`Extended Module: `, the name, a `0x1a`, the
    tracker name, then the counts) and the order list right after it — of which
    only `songlen` entries are played;
  * the patterns: a 9-byte header (length, packing, rows, packed size), then the
    packed events;
  * the instruments, each a header, then one 40-byte header per sample, then that
    instrument's sample data.

  The header's size field is measured from the size field itself, so the file's
  data begins at `headersz + 60`, not at a fixed offset. Version 1.02/1.03 keeps
  the instruments before the patterns and all the sample data after them; this
  player reads one layout, so those are refused rather than mis-read.

  Sample data is **delta-encoded** — each frame is the difference from the one
  before it, summed in the source width — so it is integrated by
  `omkamra.xmp.formats.pcm` before it reaches the pool.

  A *stereo* sample is two channels laid one after the other and delta-encoded
  each on its own, which the model keeps interleaved.

  Refused, each with its own `:feature`, rather than mis-read: version 1.02/1.03,
  ADPCM4 samples (`reserved == 0xad`) and an Ogg-Vorbis sample (an OXM), which
  is recognised by its `OggS` magic.

  See `omkamra.xmp.bytes` for the failure envelope and
  `docs/.../DECISIONS.md` (D17) for what the model carries."
  (:require [omkamra.xmp.bytes :as bytes]
            [omkamra.xmp.formats.common :as common]
            [omkamra.xmp.formats.pcm :as pcm]
            [omkamra.xmp.module :as module]))

;; ---------------------------------------------------------------------------
;; Layout
;; ---------------------------------------------------------------------------

(def ^:private id-text "Extended Module:")

(defn- id-text?
  "True when `buffer` begins with the ID text.

  Compared as text plus the space that follows it, because a name field is read
  with its surrounding whitespace trimmed and the ID's own trailing space is
  part of the file."
  [buffer]
  (and (>= (bytes/byte-count buffer) (+ (count id-text) 1))
       (= id-text (bytes/string-at buffer 0 (count id-text)))
       (= 0x20 (bytes/byte-at buffer (count id-text)))))
(def ^:private header-size 80)
(def ^:private header-offset 60)
(def ^:private first-version 0x0104)
(def ^:private max-orders 256)
(def ^:private max-channels 64)
(def ^:private max-patterns 256)
(def ^:private max-instruments 255)
(def ^:private max-rows 256)
(def ^:private max-envelope-points 12)
(def ^:private max-samples-per-instrument 32)

(def ^:private pattern-header-size 9)
(def ^:private instrument-header-size 29)
(def ^:private instrument-full-size 241)
(def ^:private sample-header-size 40)
(def ^:private sample-name-size 22)
(def ^:private keymap-size 121)
(def ^:private keymap-first 12)
(def ^:private keymap-last 108)

(def ^:private no-subinstrument
  "A keymap entry that names no sample. `libxmp` writes `0xff` there, and the
  engine must read it as “nothing plays for this key” rather than as sample 255."
  0xff)

;; Event packing (`xm.h`).
(def ^:private event-packing 0x80)
(def ^:private note-follows 0x01)
(def ^:private instrument-follows 0x02)
(def ^:private volume-follows 0x04)
(def ^:private fxtype-follows 0x08)
(def ^:private fxparm-follows 0x10)

(def ^:private packed-fields
  "The optional fields of a packed event, in the order the file writes them."
  [[note-follows :note]
   [instrument-follows :ins]
   [volume-follows :vol]
   [fxtype-follows :fxt]
   [fxparm-follows :fxp]])

;; Sample flags (`xm.h`).
(def ^:private sample-16-bit 0x10)
(def ^:private sample-stereo 0x20)
(def ^:private loop-forward 0x01)
(def ^:private loop-pingpong 0x02)
(def ^:private pack-adpcm4 0xad)
(def ^:private oggs-magic "OggS")

;; Envelope flags (`xm.h`).
(def ^:private envelope-on 0x01)
(def ^:private envelope-sustain 0x02)
(def ^:private envelope-loop 0x04)

(def ^:private linear-period-mode 0x01)

;; ---------------------------------------------------------------------------
;; Effects
;; ---------------------------------------------------------------------------

(def ^:private fx-extended 0x0e)
(def ^:private fx-vibrato 0x04)
(def ^:private fx-toneporta 0x03)
(def ^:private fx-setpan 0x08)
(def ^:private fx-pansl-nomem 0xb5)
(def ^:private fx-volslide-2 0xa4)
(def ^:private fx-xf-porta 0x21)
(def ^:private fx-surround 0x8d)
(def ^:private fx-reverse 0x8f)

(def ^:private ex-finetune 0x05)
(def ^:private ex-f-vslide-up 0x0a)
(def ^:private ex-f-vslide-dn 0x0b)

(def ^:private key-off 0x81)

(def ^:private disappeared-effects
  "XM effect numbers `xm_load.c` drops: they are not FT2 effects, and playing
  them as whatever a later tracker means would be worse than silence."
  #{18 19 22 23 24 26 28 30 31 32})

(def ^:private highest-effect
  "Effects above this are dropped too (`> 34` in `xm_load.c`)."
  34)

(defn- sanitize-effect
  [fxt]
  (if (or (contains? disappeared-effects (long fxt)) (> (long fxt) highest-effect))
    0
    (long fxt)))

(defn- finetune-effect
  "The `E5x` finetune is stored biased by 8, and `E4x`/`E7x` are off by one — an
  FT2 quirk `xm_load.c` corrects at load time so the engine sees one spelling."
  [fxp]
  (let [fxp (if (= ex-finetune (bit-shift-right (long fxp) 4))
              (bit-or (bit-shift-left ex-finetune 4)
                      (bit-and (- (bit-and 0x0f (long fxp)) 8) 0x0f))
              (long fxp))]
    (if (contains? #{0x43 0x73} fxp) (dec fxp) fxp)))

(defn- mpt-effect
  "Translate ModPlug Tracker's `X9x`: `X90`/`X91` are surround off and on and
  `X9E`/`X9F` play forward and reverse."
  [fxp]
  (let [low (bit-and 0x0f (long fxp))]
    (case (long low)
      (0x0 0x1) [fx-surround low]
      (0xe 0xf) [fx-reverse (- low 0xe)]
      nil)))

(defn- volume-column
  "An XM volume column byte as `{:vol v}` or `{:f2t t :f2p p}`, or nil.

  A value from `0x10` to `0x50` is a plain volume, stored one higher than it
  means. Anything else in the high nibble `0x6`–`0xf` is a *second effect*,
  which is why an XM event has room for two."
  [byte]
  (let [byte (long byte)]
    (cond
      (zero? byte) nil
      (and (>= byte 0x10) (<= byte 0x50)) {:vol (- byte 0x0f)}
      :else
      (case (bit-shift-right byte 4)
        0x6 {:f2t fx-volslide-2 :f2p (- byte 0x60)}
        0x7 {:f2t fx-volslide-2 :f2p (bit-shift-left (- byte 0x70) 4)}
        0x8 {:f2t fx-extended
             :f2p (bit-or (bit-shift-left ex-f-vslide-dn 4) (- byte 0x80))}
        0x9 {:f2t fx-extended
             :f2p (bit-or (bit-shift-left ex-f-vslide-up 4) (- byte 0x90))}
        0xa {:f2t fx-vibrato :f2p (bit-shift-left (- byte 0xa0) 4)}
        0xb {:f2t fx-vibrato :f2p (- byte 0xb0)}
        0xc {:f2t fx-setpan :f2p (bit-shift-left (- byte 0xc0) 4)}
        0xd {:f2t fx-pansl-nomem :f2p (bit-shift-left (- byte 0xd0) 4)}
        0xe {:f2t fx-pansl-nomem :f2p (- byte 0xe0)}
        0xf {:f2t fx-toneporta :f2p (bit-shift-left (- byte 0xf0) 4)}
        nil))))

;; ---------------------------------------------------------------------------
;; The header
;; ---------------------------------------------------------------------------

(defn- fail!
  [context message data]
  (bytes/fail! context message (assoc data :xmp/format :xm)))

(defn- two-digit
  "`value` as two decimal digits, the way `xm_load.c`'s `%02d` writes a version."
  [value]
  (let [digits (str (long value))]
    (if (< (count digits) 2) (str "0" digits) digits)))

(defn- read-header
  [buffer context]
  (let [bytes-count (bytes/byte-count buffer)]
    (when (< bytes-count header-size)
      (fail! context "the file is too short for an XM header"
             {:xmp/error :unsupported-format :size bytes-count}))
    (when-not (id-text? buffer)
      (fail! context "the file does not start with an Extended Module"
             {:xmp/error :unsupported-format :size bytes-count}))
    (when-not (= 0x1a (bytes/byte-at buffer 37))
      (fail! context "the header has no 0x1a where an XM has one"
             {:xmp/error :unsupported-format :offset 37}))
    (let [header {:name (bytes/string-at buffer 17 20)
                  :tracker (bytes/string-at buffer 38 20)
                  :version (bytes/u16le! buffer 58 context)
                  :headersz (bytes/u32le! buffer 60 context)
                  :songlen (bytes/u16le! buffer 64 context)
                  :restart (bytes/u16le! buffer 66 context)
                  :channels (bytes/u16le! buffer 68 context)
                  :patterns (bytes/u16le! buffer 70 context)
                  :instruments (bytes/u16le! buffer 72 context)
                  :flags (bytes/u16le! buffer 74 context)
                  :speed (bytes/u16le! buffer 76 context)
                  :bpm (bytes/u16le! buffer 78 context)}]
      (when (< (long (:version header)) first-version)
        (fail! context
               "an XM older than 1.04 keeps its samples in a different order"
               {:xmp/error :unsupported-feature :feature :xm-version-102
                :version (:version header)}))
      (doseq [[field limit] [[:songlen max-orders] [:patterns max-patterns]
                             [:instruments max-instruments] [:channels max-channels]]]
        (when (> (long (get header field)) (long limit))
          (fail! context "the header declares more than an XM can hold"
                 {:xmp/error :corrupt-header :field field
                  :value (get header field)})))
      ;; FT2 and ModPlug allow a speed of at most 31 and a tempo of 32 to 1000.
      ;; One converter writes outside both, and `libxmp` lets it through.
      (when (and (or (>= (long (:speed header)) 32)
                     (< (long (:bpm header)) 32)
                     (> (long (:bpm header)) 1000))
                 (not (and (>= (count (:tracker header)) 6)
                           (= "MED2XM" (subs (:tracker header) 0 6)))))
        (fail! context "the header declares a speed or tempo an XM cannot have"
               {:xmp/error :corrupt-header :field :speed
                :speed (:speed header) :bpm (:bpm header)}))
      header)))

(defn- read-orders
  "The played order table: `songlen` entries, the first of them read from the
  file and the rest zeroes when the header promises more than it holds."
  [buffer context headersz songlen]
  (let [length (- (long headersz) 20)]
    (when (or (neg? length) (> length max-orders))
      (fail! context "the header size does not describe an XM header"
             {:xmp/error :corrupt-header :field :headersz :value headersz}))
    (let [orders (mapv (fn [index]
                         (bytes/byte! buffer (+ header-size index) context))
                       (range length))]
      (subvec (vec (into orders (repeat (max 0 (- (long songlen) length)) 0)))
              0
              (long songlen)))))

;; ---------------------------------------------------------------------------
;; Patterns
;; ---------------------------------------------------------------------------

(defn- read-event
  "One raw XM event at `offset` as `[fields consumed]`, `fields` holding only
  the `:note :ins :vol :fxt :fxp` the event actually wrote.

  A flag byte with bit 7 set lists which of them follow; without it the five are
  written out whole, zeros included."
  [buffer offset]
  (let [flag (long (or (bytes/byte-at buffer offset) 0))]
    (if (pos? (bit-and event-packing flag))
      (let [present (vec (keep (fn [[bit field]] (when (pos? (bit-and bit flag)) field))
                               packed-fields))]
        (loop [index 0
               position (inc offset)
               fields {}]
          (if-let [field (nth present index nil)]
            (recur (inc index)
                   (inc position)
                   (assoc fields field (long (or (bytes/byte-at buffer position) 0))))
            [fields (inc (count present))])))
      [{:note (long (or (bytes/byte-at buffer offset) 0))
        :ins (long (or (bytes/byte-at buffer (inc offset)) 0))
        :vol (long (or (bytes/byte-at buffer (+ offset 2)) 0))
        :fxt (long (or (bytes/byte-at buffer (+ offset 3)) 0))
        :fxp (long (or (bytes/byte-at buffer (+ offset 4)) 0))}
       5])))

(defn- normalize-event
  "The model event an XM event's raw fields spell out.

  A note is FT2's — 1 is C-0 and 97 is key off — so it shifts by 12 into
  `libxmp`'s numbering. The volume column becomes either a volume or the event's
  *second* effect. Two effect numbers are FT2's own before they are the
  engine's, and both are settled here so the engine sees one spelling."
  [{:keys [note ins fxt fxp] :as fields}]
  (let [fxt (sanitize-effect (long (or fxt 0)))
        fxp (long (or fxp 0))
        [fxt fxp] (if (= fx-extended fxt) [fxt (finetune-effect fxp)] [fxt fxp])
        [fxt fxp] (if (and (= fx-xf-porta fxt)
                           (= 0x09 (bit-shift-right fxp 4))
                           (some? (mpt-effect fxp)))
                    (mpt-effect fxp)
                    [fxt fxp])
        note (cond (nil? note) 0
                   (= 0x61 (long note)) key-off
                   (pos? (long note)) (+ 12 (long note))
                   :else 0)]
    (module/event
     (merge {:note note :ins (long (or ins 0)) :fxt fxt :fxp fxp}
            (some-> (:vol fields) volume-column)))))

(defn- read-pattern
  "One pattern as `[tracks next-offset]`.

  A packed XM event ends a pattern cleanly when the packed data runs out at an
  event boundary — real modules have cleanly truncated patterns — but an event
  that runs *past* its declared size is damage and is reported."
  [buffer cursor channels context]
  (let [length (bytes/u32le! buffer cursor context)
        rows (bytes/u16le! buffer (+ cursor 5) context)
        datasize (bytes/u16le! buffer (+ cursor 7) context)]
    (when (< (long length) pattern-header-size)
      (fail! context "a pattern header is shorter than a pattern header"
             {:xmp/error :corrupt-pattern :offset cursor :length length}))
    (when (> (long rows) max-rows)
      (fail! context "a pattern declares more rows than an XM can hold"
             {:xmp/error :corrupt-pattern :offset cursor :rows rows}))
    (let [data-start (+ (long cursor) (long length))
          end (+ data-start (long datasize))
          ;; A row count of 0 means 256, which is how FT2 writes a full pattern.
          rows (if (zero? (long rows)) max-rows (long rows))
          cells (transient (vec (repeat (* rows channels) module/no-event)))]
      (loop [cell 0
             offset data-start
             left (long datasize)
             cells cells]
        (if (or (>= cell (* rows channels)) (== offset end))
          (let [grid (persistent! cells)]
            [(mapv (fn [channel]
                     (mapv (fn [row] (nth grid (+ (* row channels) channel)))
                           (range rows)))
                   (range channels))
             rows
             end])
          (let [flag (long (or (bytes/byte-at buffer offset) 0))
                packed? (pos? (bit-and event-packing flag))
                consumed (if packed?
                           (+ 1 (count (filter (fn [[bit _]] (pos? (bit-and bit flag)))
                                               packed-fields)))
                           5)]
            (if (> consumed left)
              (fail! context "an XM event runs past the pattern it is packed in"
                     {:xmp/error :corrupt-pattern :offset offset})
              (let [[fields] (read-event buffer offset)]
                (recur (inc cell)
                       (+ offset consumed)
                       (- left consumed)
                       (assoc! cells cell (normalize-event fields)))))))))))

(defn- read-patterns
  "Every pattern, plus the empty one `libxmp` appends.

  The extra pattern matters: an order that names one past the last real pattern
  is *played* as silence by `libxmp`, not skipped, because its pattern count is
  one higher than the file's. Without it the same order would be skipped, and the
  two behaviours differ audibly."
  [buffer cursor pattern-count channels context]
  (loop [index 0
         cursor (long cursor)
         patterns []]
    (if (>= index (long pattern-count))
      [(conj patterns {:rows 64 :tracks []}) cursor]
      (let [[tracks rows next-cursor] (read-pattern buffer cursor channels context)]
        (recur (inc index) next-cursor (conj patterns {:rows rows :tracks tracks}))))))

;; ---------------------------------------------------------------------------
;; Instruments
;; ---------------------------------------------------------------------------

(defn- extended-instrument
  "The 208 bytes of an XM instrument that follow its 33-byte header: a 96-entry
  sample map, two envelopes and the auto-vibrato. The offsets are the file's."
  [buffer offset context]
  (let [byte-at (fn [index] (long (bytes/byte! buffer (+ offset index) context)))]
    {:sample-map (mapv byte-at (range 96))
     :volume-envelope {:points (mapv (fn [index]
                                       (bytes/u16le! buffer (+ offset 96 (* 2 index)) context))
                                     (range 24))
                       :count (byte-at 192) :sustain (byte-at 194)
                       :loop-start (byte-at 195) :loop-end (byte-at 196)
                       :type (byte-at 200)}
     :pan-envelope {:points (mapv (fn [index]
                                    (bytes/u16le! buffer (+ offset 144 (* 2 index)) context))
                                  (range 24))
                    :count (byte-at 193) :sustain (byte-at 197)
                    :loop-start (byte-at 198) :loop-end (byte-at 199)
                    :type (byte-at 201)}
     :vibrato-waveform (byte-at 202)
     :vibrato-sweep (byte-at 203)
     :vibrato-depth (byte-at 204)
     :vibrato-rate (byte-at 205)
     :fadeout (bytes/u16le! buffer (+ offset 206) context)}))

(defn- read-envelope
  "One of an XM instrument's two envelopes.

  An envelope whose point count is zero, or more than `libxmp` will read, is off
  — points and all. The ON flag is the only thing that says whether the points
  mean anything, so a disabled envelope carries none."
  [{:keys [points count sustain loop-start loop-end type]
    :or {points [] count 0 sustain 0 loop-start 0 loop-end 0 type 0}}]
  (let [point-count (long count)
        on? (and (pos? point-count) (<= point-count max-envelope-points)
                 (pos? (bit-and envelope-on (long type))))]
    (module/envelope
     {:flags (cond-> #{}
               on? (conj :on)
               (and on? (pos? (bit-and envelope-sustain (long type)))) (conj :sustain)
               (and on? (pos? (bit-and envelope-loop (long type)))) (conj :loop))
      :points (if on?
                (mapv (fn [index] [(long (nth points (* 2 index)))
                                   (long (nth points (inc (* 2 index))))])
                      (range point-count))
                [])
      :sustain (long sustain)
      :loop-start (long loop-start)
      :loop-end (long loop-end)})))

(defn- stereo-sample?
  "True when a sample header's flags say its two channels are there."
  [header]
  (pos? (bit-and sample-stereo (long (:type header)))))

(defn- read-sample-header
  "One 40-byte XM sample header."
  [buffer offset context]
  (let [type (long (bytes/byte! buffer (+ offset 14) context))]
    {:length (bytes/u32le! buffer offset context)
     :loop-start (bytes/u32le! buffer (+ offset 4) context)
     :loop-length (bytes/u32le! buffer (+ offset 8) context)
     :volume (long (bytes/byte! buffer (+ offset 12) context))
     :finetune (bytes/signed-byte (bytes/byte! buffer (+ offset 13) context))
     :type type
     :pan (long (bytes/byte! buffer (+ offset 15) context))
     :relative-note (bytes/signed-byte (bytes/byte! buffer (+ offset 16) context))
     :reserved (long (bytes/byte! buffer (+ offset 17) context))
     :name (bytes/string-at buffer (+ offset 18) sample-name-size)}))

(defn- read-sample-pcm
  "One sample's frames and where the next sample's data begins.

  The header's length is in *bytes*, so a 16-bit sample's frame count is half of
  it and a stereo one's half again — and the next sample begins a whole declared
  length along however odd those halvings leave it, which is how `libxmp` steps
  over a sample whose byte length does not divide.

  A stereo sample is two channels laid one after the other, each delta-encoded on
  its own, so each is integrated on its own before the two are woven."
  [buffer offset header context sample-index]
  (let [length (long (:length header))
        sixteen? (pos? (bit-and sample-16-bit (long (:type header))))
        channels (if (stereo-sample? header) 2 1)
        frames (quot length (* channels (if sixteen? 2 1)))
        channel-bytes (quot length channels)
        read (if sixteen? pcm/delta-16-bit pcm/delta-8)]
    (when (= pack-adpcm4 (long (:reserved header)))
      (fail! context "the sample is ADPCM4, which this player does not decode"
             {:xmp/error :unsupported-feature :feature :adpcm-sample
              :sample sample-index}))
    (when (and (>= length 8) (= oggs-magic (bytes/string-at buffer (+ offset 4) 4)))
      (fail! context "the sample is Ogg Vorbis (an OXM), which this player does not decode"
             {:xmp/error :unsupported-feature :feature :vorbis-sample
              :sample sample-index}))
    [(if (= 2 channels)
       (pcm/interleave-channels (read buffer offset frames)
                                (read buffer (+ (long offset) channel-bytes) frames)
                                frames)
       (read buffer offset frames))
     (+ (long offset) length)]))

(defn- sample-bounds
  "A sample's loop, in frames, after `libxmp`'s sanity checks: a loop past the
  frames that fit is clamped, and one that no longer encloses anything is
  dropped."
  [header actual]
  (let [sixteen? (pos? (bit-and sample-16-bit (long (:type header))))
        stereo? (stereo-sample? header)
        ;; A header's lengths are in bytes, so a frame is two of them when it is
        ;; 16-bit and four when it is also stereo.
        half (fn [value]
               (bit-shift-right (long value)
                                (+ (if sixteen? 1 0) (if stereo? 1 0))))
        loop-start (min (max 0 (half (:loop-start header))) actual)
        loop-end (min (half (+ (long (:loop-start header))
                               (long (:loop-length header))))
                      actual)
        type (long (:type header))
        ;; `libxmp` tests the forward and the ping-pong bit *independently*:
        ;; either one sets `XMP_SAMPLE_LOOP`, and the second adds
        ;; `XMP_SAMPLE_LOOP_BIDIR` (`xm_load.c`). A ping-pong-only sample
        ;; (`type & 2`) is therefore looped, which is what `bidi_sync.xm`
        ;; carries and what a test of the forward bit alone drops.
        looped? (and (or (pos? (bit-and loop-forward type))
                         (pos? (bit-and loop-pingpong type)))
                     (< loop-start actual) (< loop-start loop-end))]
    {:loop-start (if looped? loop-start 0)
     :loop-end (if looped? loop-end 0)
     :flags (cond-> #{}
              looped? (conj :loop)
              (and looped? (pos? (bit-and loop-pingpong type))) (conj :loop-bidir)
              sixteen? (conj :16-bit)
              stereo? (conj :stereo))}))

(defn- keymap
  "The 121-entry keymap `xm_load.c` builds from an instrument's 96-entry sample
  map: keys 12 to 107 name one of *this* instrument's subinstruments (or nothing,
  when the instrument is short of it) and every other key names the first."
  [sample-map subinstrument-count]
  (mapv (fn [key]
          (let [mapped (if (and (>= key keymap-first) (< key keymap-last))
                         (long (nth sample-map (- key keymap-first)))
                         0)]
            [(if (< mapped (long subinstrument-count)) mapped no-subinstrument) 0]))
        (range keymap-size)))

(defn- read-instrument
  "One instrument and its samples, as
  `{:instrument … :samples […] :next-cursor n}`.

  An instrument with no samples is a header and nothing else. One whose header is
  shorter than a full instrument — the sample-only form a depacker writes — keeps
  its samples but has no keymap, envelopes or vibrato, which is exactly the
  zeroes `libxmp` substitutes."
  [buffer cursor sample-base context]
  (let [size (bytes/u32le! buffer cursor context)
        name (bytes/string-at buffer (+ cursor 4) 22)
        samples (long (bytes/u16le! buffer (+ cursor 27) context))
        sample-header-size-field (bytes/u32le! buffer (+ cursor 29) context)]
    (when (< (long size) (+ instrument-header-size 4))
      (fail! context "an instrument header is shorter than an instrument header"
             {:xmp/error :corrupt-header :offset cursor :size size}))
    (when (> samples max-samples-per-instrument)
      (fail! context "an instrument declares more samples than an XM can hold"
             {:xmp/error :corrupt-header :offset cursor :samples samples}))
    (when (and (pos? samples) (> (long sample-header-size-field) 0x100))
      (fail! context "an instrument's sample header size is not one an XM has"
             {:xmp/error :corrupt-header :offset cursor
              :header-size sample-header-size-field}))
    (if (zero? samples)
      {:instrument (module/instrument {:name name :subinstruments []})
       :samples []
       :mpt-header? (and (= size 0x107) (zero? sample-header-size-field))
       :next-cursor (+ (long cursor) (long size))}
      (let [extended (when (>= (long size) instrument-full-size)
                       (extended-instrument buffer (+ cursor 33) context))
            headers-start (+ (long cursor) (long size))
            headers (mapv (fn [index]
                            (read-sample-header
                             buffer (+ headers-start (* index sample-header-size))
                             context))
                          (range samples))
            data-start (+ headers-start (* sample-header-size samples))
            [decoded next-cursor]
            (loop [index 0
                   offset (long data-start)
                   decoded []]
              (if (>= index samples)
                [decoded offset]
                (let [[data next-offset]
                      (read-sample-pcm buffer offset (nth headers index)
                                       context (+ sample-base index))]
                  (recur (inc index) next-offset
                         (conj decoded {:header (nth headers index) :data data})))))]
        {:instrument
         (module/instrument
          {:name name
           ;; FT2's fadeout is stored halved; `libxmp` doubles it back.
           :fadeout (bit-shift-left (long (or (:fadeout extended) 0)) 1)
           :keymap (keymap (or (:sample-map extended) (vec (repeat 96 0))) samples)
           :volume-envelope (read-envelope (:volume-envelope extended))
           :pan-envelope (read-envelope (:pan-envelope extended))
           :subinstruments
           (mapv (fn [index {:keys [header]}]
                   (module/subinstrument
                    {:sample (+ (long sample-base) index)
                     :volume (long (:volume header))
                     :pan (long (:pan header))
                     :transpose (long (:relative-note header))
                     :finetune (long (:finetune header))
                     :vibrato-waveform (long (or (:vibrato-waveform extended) 0))
                     ;; `libxmp` scales FT2's vibrato depth by four.
                     :vibrato-depth (bit-shift-left
                                     (long (or (:vibrato-depth extended) 0)) 2)
                     :vibrato-rate (long (or (:vibrato-rate extended) 0))
                     :vibrato-sweep (long (or (:vibrato-sweep extended) 0))}))
                 (range) decoded)})
         :samples (mapv (fn [{:keys [header data]}]
                          (let [frames (quot (long (module/frame-count data))
                                             (if (stereo-sample? header) 2 1))
                                {:keys [loop-start loop-end flags]}
                                (sample-bounds header frames)]
                            (module/sample {:name (:name header)
                                            :data data
                                            :loop-start loop-start
                                            :loop-end loop-end
                                            :flags flags})))
                        decoded)
         :next-cursor next-cursor}))))

(defn- read-instruments
  "Every instrument and every sample.

  A file that ends before it has declared all its instruments keeps the ones it
  has and leaves the rest empty, which is what `libxmp` does — a converter that
  always claims 31 instruments is the usual reason."
  [buffer cursor instrument-count context]
  (loop [index 0
         cursor (long cursor)
         instruments []
         all-samples []
         mpt? false
         sample-base 0]
    (cond
      (>= index (long instrument-count))
      {:instruments instruments :samples all-samples :end cursor :mpt-header? mpt?}

      (> (+ cursor instrument-header-size 4) (bytes/byte-count buffer))
      {:instruments (into instruments
                          (repeat (- (long instrument-count) index)
                                  (module/instrument {:subinstruments []})))
       :samples all-samples :end cursor :mpt-header? mpt?}

      :else
      (let [{:keys [instrument samples next-cursor mpt-header?]}
            (read-instrument buffer cursor sample-base context)]
        (recur (inc index)
               next-cursor
               (conj instruments instrument)
               (into all-samples samples)
               (or mpt? mpt-header?)
               (+ sample-base (count samples)))))))

;; ---------------------------------------------------------------------------
;; Trackers
;; ---------------------------------------------------------------------------

(defn- mpt-extensions?
  "Look for ModPlug chunks after the last sample, never inside PCM. Unknown
  chunks are skipped by their declared size; a truncated tail is harmless."
  [buffer end]
  (loop [offset (long end)]
    (when-let [size (bytes/u32le buffer (+ offset 4))]
      (when (<= 0 (long size) 0x7fffffff)
        (let [id (bytes/string-at buffer offset 4)]
          (or (contains? #{"text" "MIDI" "PNAM" "CNAM" "CHFX" "XTPM"} id)
              (= "FX" (bytes/string-at buffer offset 2))
              (recur (+ offset 8 (long size)))))))))

(defn- tracker
  "An XM claiming FastTracker v2.00 can be ModPlug 1.16. Its extensions
  or oversized empty instrument headers select different flow and preamp."
  [header buffer {:keys [end mpt-header?]}]
  (let [name (:tracker header)
        starts? (fn [prefix] (and (>= (count name) (count prefix))
                                  (= prefix (subs name 0 (count prefix)))))
        claims-ft2? (starts? "FastTracker v2.00")
        mpt-116? (and claims-ft2? (or mpt-header? (mpt-extensions? buffer end)))
        ft2? (or claims-ft2?
                 (starts? "Fasttracker II clone")
                 (starts? "OpenMPT "))
        unknown? (= 0x0113 (long (:headersz header)))
        old-mpt? (starts? "FastTracker v 2.00")
        med2xm? (starts? "MED2XM by J.Pynnone")
        name (cond mpt-116? "ModPlug Tracker 1.16"
                   unknown? "unknown tracker"
                   (empty? name) "Digitrakker"
                   old-mpt? "old ModPlug Tracker"
                   :else name)
        bpm (long (:bpm header))
        bpm (if (and med2xm? (<= bpm 10))
              (quot (* 125 (- 0x35 (* 2 bpm))) 33)
              bpm)
        bugs? (and (not mpt-116?) ft2? (not unknown?) (not old-mpt?) (not med2xm?))
        ;; Skale Tracker lets a jump and a break on the same row land on the
        ;; jump's row (`xm_load.c`'s `FLOW_JUMP_NO_ROW_SET`), and old ModPlug
        ;; Tracker gets its own flow mode — which replaces the base rather than
        ;; adding to it, and is why the two are a `cond` and not a set of
        ;; additions.
        skale? (or (= name "Skale Tracker") (= name "Sk@le Tracker"))]
    {:type (str name " XM " (bit-shift-right (long (:version header)) 8)
                "." (two-digit (bit-and 0xff (long (:version header)))))
     :bpm bpm
     :quirks (cond-> #{:ft2-env}
               bugs? (conj :ft2-bugs))
     :master-volume (if (or old-mpt? mpt-116?) (common/mpt-preamp 48 (:channels header)) 48)
     :flow-mode (cond (or old-mpt? mpt-116?) module/flow-mpt-116
                      skale? (conj module/flow-generic :jump-no-row-set)
                      :else module/flow-generic)
     :read-event-type :ft2}))

;; ---------------------------------------------------------------------------
;; Parsing
;; ---------------------------------------------------------------------------

(defn probe
  "`:xm` when `buffer` carries an Extended Module header, else nil."
  [buffer]
  (when (and (>= (bytes/byte-count buffer) header-size) (id-text? buffer))
    :xm))

(defn parse
  "Parse `buffer` as a FastTracker II module, or throw `:unsupported-format`."
  [buffer]
  (let [context {:xmp/format :xm}]
    (when-not (probe buffer)
      (fail! context "the file is not an Extended Module"
             {:xmp/error :unsupported-format :size (bytes/byte-count buffer)}))
    (let [header (read-header buffer context)
          orders (read-orders buffer context (:headersz header) (:songlen header))
          [patterns cursor] (read-patterns buffer
                                           (+ (long (:headersz header)) header-offset)
                                           (:patterns header) (:channels header)
                                           context)
          {:keys [instruments samples] :as loaded} (read-instruments buffer cursor
                                                                     (:instruments header)
                                                                     context)
          {:keys [type bpm quirks flow-mode read-event-type master-volume]} (tracker header buffer loaded)
          song-length (long (:songlen header))
          restart (long (:restart header))]
      (module/module
       {:format :xm
        :name (:name header)
        :type type
        :tracker-version (long (:version header))
        :channels (long (:channels header))
        :orders orders
        :restart (if (>= restart song-length) 0 restart)
        :initial-speed (long (:speed header))
        :initial-bpm bpm
        :global-volume 64
        :master-volume master-volume
        :flags (if (pos? (bit-and linear-period-mode (long (:flags header))))
                 #{:linear-frequency}
                 #{})
        :quirks quirks
        :flow-mode flow-mode
        :read-event-type read-event-type
        :c4-rate module/ntsc-c4-rate
        :samples samples
        :instruments instruments
        :patterns patterns}))))
