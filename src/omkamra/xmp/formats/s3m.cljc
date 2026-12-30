(ns omkamra.xmp.formats.s3m
  "Scream Tracker 3 modules.

  An S3M is not a MOD: it has a paragraph (16-byte) pointer table instead of a
  fixed layout, patterns are packed rather than fixed-size, samples are
  specified per instrument (so an instrument *is* a sample and a note-off is a
  real event), effects have their own numbering, and the volume column is
  compressed so an empty volume is 0 and a full one is 255.

  The layout, in file order:

  * a 96-byte header, with `SCRM` at 44 and the channel settings at 64;
  * the order list (`ordnum` bytes);
  * one paragraph pointer per instrument, then one per pattern;
  * a 32-byte default-pan table when the header's `dp` byte is `0xfc`;
  * patterns, instrument headers and sample data, wherever their paragraphs say.

  A pattern is a byte stream: a length word, then bytes that are either `0`
  (end of row) or a flag whose low five bits are a channel, with a note and
  instrument, a volume and an effect following when their flag bits say so.

  Deliberately out of scope, and refused or silenced explicitly rather than
  mis-read: AdLib/OPL FM instruments (which this player cannot synthesise, so
  they become an instrument with no PCM, as in `libxmp`'s non-core build), ADPCM
  samples (`pack == 4`) and stereo samples. See `omkamra.xmp.bytes` for the
  failure envelope and `docs/.../DECISIONS.md` (D15) for what the model carries."
  (:require [omkamra.xmp.bytes :as bytes]
            [omkamra.xmp.formats.pcm :as pcm]
            [omkamra.xmp.module :as module]))

;; ---------------------------------------------------------------------------
;; Layout
;; ---------------------------------------------------------------------------

(def ^:private header-size 96)
(def ^:private instrument-header-size 80)
(def ^:private rows-per-pattern 64)
(def ^:private paragraph-size 16)
(def ^:private c4-rate 8363)

;; Channel settings (`s3m.h`).
(def ^:private channel-off 0xff)
(def ^:private channel-mask 0x1f)
(def ^:private channel-right 0x08)
(def ^:private channel-adlib 0x10)

;; Sample header flags.
(def ^:private sample-loop-bit 0x01)
(def ^:private sample-stereo-bit 0x02)
(def ^:private sample-16-bit-bit 0x04)

;; The one packing value `libxmp` decodes specially; everything else is
;; uncompressed.
(def ^:private pack-adpcm 4)

;; Packed-pattern flag bits.
(def ^:private note-follows 0x20)
(def ^:private volume-follows 0x40)
(def ^:private effect-follows 0x80)

;; Notes. `note-empty` and `note-key-off` are the two sentinel bytes; every
;; other byte is `octave*16 + semitone`, which `libxmp` numbers from 13 (C-0).
(def ^:private note-empty 255)
(def ^:private note-key-off 254)
(def ^:private key-off 0x81)
(def ^:private first-note 13)

;; ---------------------------------------------------------------------------
;; Reading
;; ---------------------------------------------------------------------------

(defn- truncated! [context offset]
  (bytes/fail! context "a field ran past the end of the file"
               {:xmp/error :truncated :offset (int offset)}))

(defn- u8 [buffer index context]
  (or (bytes/byte-at buffer index) (truncated! context index)))

(defn- u16 [buffer index context]
  (or (bytes/u16le buffer index) (truncated! context index)))

(defn- u32 [buffer index context]
  (or (bytes/u32le buffer index) (truncated! context index)))

(defn- read-header
  [buffer context]
  (let [bytes-count (bytes/byte-count buffer)]
    (when (< bytes-count header-size)
      (bytes/fail! context "the file is too short for an S3M header"
                   {:xmp/error :unsupported-format :size bytes-count}))
    (let [header {:name (bytes/string-at buffer 0 28)
                  :kind (u8 buffer 29 context)
                  :ordnum (u16 buffer 32 context)
                  :insnum (u16 buffer 34 context)
                  :patnum (u16 buffer 36 context)
                  :flags (u16 buffer 38 context)
                  :version (u16 buffer 40 context)
                  :ffi (u16 buffer 42 context)
                  :gv (u8 buffer 48 context)
                  :is (u8 buffer 49 context)
                  :it (u8 buffer 50 context)
                  :mv (u8 buffer 51 context)
                  :uc (u8 buffer 52 context)
                  :dp (u8 buffer 53 context)
                  :special (u16 buffer 62 context)
                  :reserved2 [(u8 buffer 54 context) (u8 buffer 55 context)]
                  :chset (mapv (fn [index] (u8 buffer (+ 64 index) context)) (range 32))}]
      (when-not (contains? #{1 2} (long (:ffi header)))
        (bytes/fail! context "the header declares no known file format"
                     {:xmp/error :unsupported-format :ffi (:ffi header)}))
      (doseq [field [:ordnum :insnum :patnum]]
        (when (> (long (get header field)) 255)
          (bytes/fail! context "the header declares more items than an S3M can hold"
                       {:xmp/error :corrupt-header :field field
                        :value (get header field)})))
      header)))

(defn- read-u16-table
  [buffer base count context]
  (mapv (fn [index] (u16 buffer (+ base (* 2 index)) context)) (range count)))

;; ---------------------------------------------------------------------------
;; Effects
;; ---------------------------------------------------------------------------

(def ^:private no-effect 0xff)

(defn- log2
  [x]
  #?(:clj (/ (Math/log (double x)) (Math/log 2.0))
     :cljs (/ (js/Math.log x) (js/Math.log 2))))

(def ^:private fx-set-pan 0x08)
(def ^:private fx-extended 0x0e)
(def ^:private fx-global-volume 0x10)
(def ^:private fx-surround 0x8d)
(def ^:private fx-s3m-speed 0xa3)
(def ^:private fx-s3m-bpm 0xab)
(def ^:private fx-fine-vibrato 0xac)
(def ^:private fx-s3m-arpeggio 0xb4)

(def ^:private s3m-effects
  "The S3M effect byte → `libxmp` effect code, exactly `s3m_load.c`'s `fx` table.
  Slots `NONE` map to a code `translate-effect` drops; the spelling of a *code*
  is `libxmp`'s (`FX_*` in `src/effects.h`), which for the MOD range is just the
  MOD nibble."
  [no-effect        ; 0
   fx-s3m-speed     ; A  set speed
   0x0b             ; B  jump to order
   0x0d             ; C  break to row
   0x0a             ; D  volume slide
   0x02             ; E  slide down
   0x01             ; F  slide up
   0x03             ; G  tone portamento
   0x04             ; H  vibrato
   0x1d             ; I  tremor
   fx-s3m-arpeggio  ; J  arpeggio
   0x06             ; K  vibrato + volume slide
   0x05             ; L  tone portamento + volume slide
   no-effect        ; M
   no-effect        ; N
   0x09             ; O  sample offset
   no-effect        ; P
   0x1b             ; Q  retrigger + volume slide
   0x07             ; R  tremolo
   0x0e             ; S  extended
   fx-s3m-bpm       ; T  set tempo
   fx-fine-vibrato  ; U  fine vibrato
   fx-global-volume ; V  set global volume
   no-effect        ; W
   0x08             ; X  set pan
   no-effect        ; Y
   no-effect])      ; Z

;; `EX_*` sub-effects of `FX_EXTENDED` (`src/effects.h`).
(def ^:private ex-gliss 0x03)
(def ^:private ex-vibrato-waveform 0x04)
(def ^:private ex-finetune 0x05)
(def ^:private ex-pattern-loop 0x06)
(def ^:private ex-tremolo-waveform 0x07)

(defn- translate-extended
  "One `Sxx` byte pair as an `FX_EXTENDED` pair, or `[0 0]` for a sub-effect
  `libxmp` ignores.

  An unhandled sub-effect keeps the S3M byte as the parameter: for `SCx`, `SDx`
  and `SEx` the sub-effect nibble *is* the `EX_*` code (`libxmp` relies on that
  coincidence), and for anything else the pair falls through unchanged."
  [fxp]
  (let [high (bit-shift-right (long fxp) 4)
        low (bit-and 0x0f (long fxp))]
    (case (long high)
      0x1 [fx-extended (bit-or low (bit-shift-left ex-gliss 4))]
      0x2 [fx-extended (bit-or (bit-and (- low 8) 0x0f) (bit-shift-left ex-finetune 4))]
      0x3 [fx-extended (bit-or low (bit-shift-left ex-vibrato-waveform 4))]
      0x4 [fx-extended (bit-or low (bit-shift-left ex-tremolo-waveform 4))]
      (0x5 0x6 0x7 0x9 0xa) [0 0]
      0x8 [fx-set-pan (bit-shift-left low 4)]
      0xb [fx-extended (bit-or low (bit-shift-left ex-pattern-loop 4))]
      ;; `SCx` is `EX_CUT`: the sub-effect nibble *is* the `EX_*` code, so the
      ;; S3M byte passes through whole. `SC0` is dropped.
      0xc (if (zero? low) [0 0] [fx-extended fxp])
      [fx-extended fxp])))

(defn- translate-effect
  "One S3M effect byte and parameter as a `libxmp` effect code and parameter
  (`s3m_load.c`'s `xlat_fx`)."
  [fxt fxp]
  (if (>= (long fxt) (count s3m-effects))
    [0 0]
    (let [code (long (nth s3m-effects (long fxt)))]
      (cond
        (= no-effect code) [0 0]
        (= fx-s3m-bpm code) (if (< (long fxp) 0x20) [0 0] [code (long fxp)])
        (= fx-extended code) (translate-extended fxp)
        (= fx-set-pan code) (if (= 0xa4 (long fxp))
                              [fx-surround 1]
                              [fx-set-pan (min 0xff (bit-shift-left (long fxp) 1))])
        :else [code (long fxp)]))))

;; ---------------------------------------------------------------------------
;; Channels
;; ---------------------------------------------------------------------------

(defn- pan-for
  "`libxmp`'s pan for an S3M channel setting: in stereo, its position in the
  1–15 range is left (`0x30`) or right (`0xc0`), and anything else is centred."
  [setting stereo?]
  (let [x (bit-and channel-mask (long setting))]
    (if (and stereo? (< x channel-adlib))
      (if (< x channel-right) 0x30 0xc0)
      0x80)))

(defn- channel-layout
  "The channels the model keeps, in order, and each one's default pan.

  A channel routed to AdLib FM (`(setting & 0x1f) >= 0x10`) and a disabled one
  (`0xff`) are dropped rather than kept silent: neither has a pan of its own and
  neither can sound on this player, so a voice spent on one is a voice lost. The
  kept channels are renumbered, so a pattern's channel index is looked up, not
  assumed. `default-pans` then overrides whatever position it names."
  [settings default-pans stereo?]
  (let [kept (vec (keep-indexed
                   (fn [index setting]
                     (when (and (some? setting)
                                (not= channel-off (long setting))
                                (< (bit-and channel-mask (long setting)) channel-adlib))
                       index))
                   settings))
        index (into {} (map-indexed (fn [position channel] [channel position]) kept))]
    {:kept kept
     :index index
     :pans (mapv (fn [channel]
                   (let [override (get default-pans channel)]
                     (if (and override (pos? (bit-and 0x20 (long override))))
                       (bit-and 0xff (bit-shift-left (long override) 4))
                       (pan-for (nth settings channel) stereo?))))
                 kept)}))

;; ---------------------------------------------------------------------------
;; Mix volume
;; ---------------------------------------------------------------------------

(defn- mix-volume
  "`libxmp`'s master (mix) volume and stereo flag for an S3M header.

  The value is on a 0–127 scale whose base is 48; a mono module is scaled by
  8/11 because `libxmp` multiplies a stereo module's master volume by 11/8 to
  use the headroom it has. The early formats store the volume differently, which
  is why the first two cases exist."
  [header]
  (let [{:keys [ffi mv]} header
        mv (long mv)
        [volume stereo?] (if (= 1 (long ffi))
                           [(min 0x7f (max 0x10 (* 0x10 (inc (bit-and 0x0f mv)))))
                            (pos? (bit-and 0x10 mv))]
                           (if (or (= 0x02 mv) (= 0x12 mv))
                             [0x20 (pos? (bit-and 0x10 mv))]
                             (let [volume (bit-and 0x7f mv)]
                               [(cond (zero? volume) 48
                                      (< volume 16) 16
                                      :else volume)
                                (pos? (bit-and 0x80 mv))])))]
    [(if stereo? volume (quot (* volume 8) 11)) stereo?]))

;; ---------------------------------------------------------------------------
;; Trackers
;; ---------------------------------------------------------------------------

(defn- days-from-civil
  "Days from 1970-01-01 to `year-month-day`.

  Howard Hinnant's civil-date algorithm, on a March-based year so a leap day is
  the last day of a year and the era arithmetic is exact — the same encoding
  Schism Tracker's version stamp is."
  [year month day]
  (let [month (long month)
        year (if (<= month 2) (dec (long year)) (long year))
        era (quot (if (neg? year) (- year 399) year) 400)
        yoe (- year (* era 400))
        day-of-year (+ (quot (+ (* 153 (+ month (if (> month 2) -3 9))) 2) 5)
                       (dec (long day)))]
    (+ (* era 146097)
       (* yoe 365) (quot yoe 4) (- (quot yoe 100)) (quot (+ yoe 300) 400)
       day-of-year
       -719468)))

(defn- padded
  "`text` zero-padded on the left to `width`.

  Spelled out rather than `format`: `goog.string.format`'s width and radix
  directives are not the same set the JVM has, and this runs in both."
  [text width]
  (let [text (str text)]
    (str (apply str (repeat (max 0 (- (long width) (count text))) \0)) text)))

(defn- zero-padded
  "`value` written in base 16, zero-padded to `width`."
  [value width]
  (padded (.toLowerCase #?(:clj (Long/toString (long value) 16)
                           :cljs (.toString (long value) 16)))
          width))

(defn- schism-tracker-name
  "The `Schism Tracker` version string `libxmp` builds from the version word and
  the two reserved bytes."
  [version low]
  (let [s (bit-and 0x0fff (long version))
        low (long low)]
    (if (>= s 0x50)
      (let [days (+ (days-from-civil 2009 10 31) (if (= s 0xfff) low (- s 0x50)))
            year (quot (+ (* days 10000) 14780) 3652425)
            day-of-year (- days (+ (* 365 year) (quot year 4) (- (quot year 100))
                                   (quot year 400)))
            [year day-of-year] (if (neg? (long day-of-year))
                                 (let [year (dec (long year))]
                                   [year (- days (+ (* 365 year) (quot year 4)
                                                    (- (quot year 100))
                                                    (quot year 400)))])
                                 [(long year) (long day-of-year)])
            month (quot (+ (* 100 day-of-year) 52) 3060)
            day (inc (- day-of-year (quot (+ (* month 306) 5) 10)))]
        (str "Schism Tracker " (padded year 4)
             "-" (zero-padded month 2) "-" (zero-padded day 2)))
      (str "Schism Tracker 0." (zero-padded s 1)))))

(defn- tracker
  "The tracker that wrote `header`, and the quirks its writing implies.

  This is `s3m_load.c`'s chain of version tests. It matters beyond the name a
  player shows: `Scream Tracker`'s own writer (and OpenMPT's, which copies it)
  has the `QUIRK_ST3BUGS` behaviour the effect code has to reproduce."
  [header]
  (let [{:keys [version flags ordnum special uc dp gv mv reserved2]} header
        version (long version)
        major (bit-shift-right version 12)
        minor (bit-and 0xff version)
        digit (bit-shift-right (bit-and 0x0f00 version) 8)
        low (bit-or (long (first reserved2)) (bit-shift-left (long (second reserved2)) 8))
        text (fn [name] [name #{}])
        buggy (fn [name] [name #{:st3-bugs}])
        st3 (fn [] (str "Scream Tracker " digit "." (zero-padded minor 2)))]
    (case (long major)
      1 (cond
          (and (= 0x1320 version) (zero? (long special))
               (zero? (bit-and 0x0f (long ordnum))) (zero? (long uc))
               (zero? (bit-and (bit-not 0x50) (long flags))) (= 0xfc (long dp)))
          (text (if (pos? (bit-and 0x80 (long mv)))
                  "ModPlug Tracker / OpenMPT 1.17"
                  "ModPlug Tracker 1.0 alpha"))

          (and (= 0x1320 version) (zero? (long special)) (zero? (long uc))
               (zero? (long flags)) (zero? (long dp)))
          (text (if (and (= 64 (long gv)) (= 48 (long mv)))
                  "PlayerPRO"
                  "Velvet Studio"))

          :else (buggy (st3)))
      2 (if (= 0x2013 version)
          (text "PlayerPRO")
          (text (str "Imago Orpheus " digit "." (zero-padded minor 2))))
      3 (text (cond
                (= 0x3216 version) "Impulse Tracker 2.14v3"
                (= 0x3217 version) "Impulse Tracker 2.14v5"
                :else (str "Impulse Tracker " digit "." (zero-padded minor 2))))
      4 (if (= 0x4100 version)
          (text (str "BeRoTracker " digit "." (zero-padded minor 2)))
          (text (schism-tracker-name version low)))
      5 (buggy (cond
                 (= 0x5447 version) "Graoumf Tracker"
                 (pos? (long low)) (str "OpenMPT " digit "." (zero-padded minor 2)
                                        "." (zero-padded (second reserved2) 2)
                                        "." (zero-padded (first reserved2) 2))
                 :else (str "OpenMPT " digit "." (zero-padded minor 2))))
      6 (text (str "BeRoTracker " digit "." (zero-padded minor 2)))
      (text (str "unknown (" (zero-padded version 4) ")")))))

;; ---------------------------------------------------------------------------
;; Patterns
;; ---------------------------------------------------------------------------

(defn- decode-event
  "The `{:note :ins :vol :fxt :fxp}` an S3M event's optional fields spell out.

  The volume column is stored one lower than it means, so `0` will not happen
  (it becomes 1); `255` wraps to 0 the way `libxmp`'s `uint8` event field does,
  which is how an S3M says “no volume column”."
  [buffer offset ni? vol? fx? context]
  (let [note-at (inc (int offset))
        volume-at (+ note-at (if ni? 2 0))
        effect-at (+ volume-at (if vol? 1 0))
        raw-note (when ni? (u8 buffer note-at context))
        ins (if ni? (u8 buffer (inc note-at) context) 0)
        vol (if vol? (bit-and (inc (u8 buffer volume-at context)) 0xff) 0)
        raw-fxt (if fx? (u8 buffer effect-at context) 0)
        raw-fxp (if fx? (u8 buffer (inc effect-at) context) 0)
        [fxt fxp] (if fx? (translate-effect raw-fxt raw-fxp) [0 0])]
    {:note (cond (not ni?) 0
                 (= note-empty (long raw-note)) 0
                 (= note-key-off (long raw-note)) key-off
                 :else (+ first-note
                          (* 12 (bit-shift-right (long raw-note) 4))
                          (bit-and 0x0f (long raw-note))))
     :ins ins
     :vol vol
     :fxt fxt
     :fxp fxp}))

(defn- read-pattern
  "One packed pattern as `:channels` tracks, or nil when it stores nothing.

  A pattern's byte budget is its declared length minus the length word, and it
  is counted honestly — every byte, flag bytes included, is one of it — so a
  truncated pattern cannot spill into whatever follows. A row `0` ends a row;
  anything else names a channel and carries what its flag bits say."
  [buffer pointer channels channel-index context]
  (if (zero? (long pointer))
    nil
    (let [base (* paragraph-size (long pointer))
          length (- (long (u16 buffer base context)) 2)
          cells (transient (vec (repeat (* rows-per-pattern channels) module/no-event)))
          finish (fn []
                   (let [grid (persistent! cells)]
                     (mapv (fn [channel]
                             (mapv (fn [row] (nth grid (+ (* row channels) channel)))
                                   (range rows-per-pattern)))
                           (range channels))))]
      (loop [offset (+ base 2)
             left length
             row 0
             cells cells]
        (cond
          (or (<= left 0) (>= row rows-per-pattern)) (finish)
          :else
          (let [flag (u8 buffer offset context)]
            (if (zero? (long flag))
              (recur (inc offset) (dec left) (inc row) cells)
              (let [ni? (pos? (bit-and note-follows (long flag)))
                    vol? (pos? (bit-and volume-follows (long flag)))
                    fx? (pos? (bit-and effect-follows (long flag)))
                    consumed (+ 1 (if ni? 2 0) (if vol? 1 0) (if fx? 2 0))
                    channel (get channel-index (bit-and channel-mask (long flag)))]
                (if (> consumed left)
                  (finish)
                  (let [fields (decode-event buffer offset ni? vol? fx? context)
                        cells (if (some? channel)
                                (assoc! cells (+ (* row channels) channel)
                                        (module/event fields))
                                cells)]
                    (recur (+ offset consumed) (- left consumed) row cells)))))))))))

(defn- read-patterns
  [buffer pointers count channels channel-index context]
  (mapv (fn [pointer]
          (module/pattern {:rows rows-per-pattern
                           :channels channels
                           :tracks (or (read-pattern buffer pointer channels channel-index context)
                                       [])}))
        (subvec (vec pointers) 0 (long count))))

;; ---------------------------------------------------------------------------
;; Instruments
;; ---------------------------------------------------------------------------

(defn- c2spd->note
  "`libxmp`'s `libxmp_c2spd_to_note`: the transpose (semitones) and finetune
  (1/128 semitone) that put a sample tuned to `c2spd` at C-4.

  Truncation, not rounding, and the remainder keeps the dividend's sign, exactly
  as the C does — real modules lean on both."
  [c2spd]
  (if (<= (long c2spd) 0)
    [0 0]
    (let [c (long (* 1536.0 (log2 (/ (double c2spd) (double c4-rate)))))]
      [(quot c 128) (rem c 128)])))

(defn- read-instrument
  "One instrument: an S3M instrument is a sample, or an AdLib FM patch.

  `ffi` 1 means the sample data is signed and `ffi` 2 unsigned (`libxmp`'s
  `SAMPLE_FLAG_UNS`). A loop that no longer encloses anything is dropped, and a
  sample with no frames has no subinstrument, so nothing can sound on it."
  [buffer pointer index ffi context]
  (let [base (* paragraph-size (long pointer))
        name (bytes/string-at buffer (+ base 48) 28)
        kind (u8 buffer base context)
        magic (bytes/string-at buffer (+ base 76) 4)]
    (when (> (+ base instrument-header-size) (bytes/byte-count buffer))
      (bytes/fail! context "an instrument header ran past the end of the file"
                   {:xmp/error :truncated :offset base :instrument index}))
    (cond
      ;; An AdLib FM patch: this player has no OPL2, so the instrument keeps its
      ;; identity and tuning but its sample is empty, exactly as `libxmp`'s
      ;; non-core build leaves it.
      (>= (long kind) 2)
      (do
        (when-not (= "SCRI" magic)
          (bytes/fail! context "an AdLib instrument header has no SCRI signature"
                       {:xmp/error :corrupt-header :offset base :instrument index}))
        (let [c2spd (u16 buffer (+ base 32) context)
              [xpo fin] (c2spd->note c2spd)]
          {:name name
           :sample (module/sample {:name name :volume (long (u8 buffer (+ base 28) context))
                                   :finetune (long fin) :relative-note (long (inc xpo))
                                   :c2spd (long c2spd)})
           :subinstrument {:sample index
                           :volume (long (u8 buffer (+ base 28) context))
                           ;; `libxmp` plays an FM patch an octave up.
                           :transpose (long (inc xpo))
                           :finetune (long fin)}}))

      :else
      (do
        (when (and (= 1 (long kind)) (not= "SCRS" magic))
          (bytes/fail! context "an instrument header has no SCRS signature"
                       {:xmp/error :corrupt-header :offset base :instrument index}))
        (let [pack (u8 buffer (+ base 30) context)
              sample-flags (u8 buffer (+ base 31) context)]
          (when (= pack-adpcm (long pack))
            (bytes/fail! context "the sample is ADPCM-compressed, which this player does not decode"
                         {:xmp/error :unsupported-feature :feature :adpcm-sample
                          :sample index}))
          (when (pos? (bit-and sample-stereo-bit (long sample-flags)))
            (bytes/fail! context "the sample is stereo, which this player does not serve"
                         {:xmp/error :unsupported-feature :feature :stereo-sample
                          :sample index}))
          (let [memseg (+ (long (u16 buffer (+ base 14) context))
                          (bit-shift-left (long (u8 buffer (+ base 13) context)) 16))
                length (u32 buffer (+ base 16) context)
                sixteen? (pos? (bit-and sample-16-bit-bit (long sample-flags)))
                data-offset (* paragraph-size memseg)
                data (if (= 1 (long ffi))
                       (if sixteen?
                         (pcm/signed-16-bit buffer data-offset length)
                         (pcm/signed-8 buffer data-offset length))
                       (if sixteen?
                         (pcm/unsigned-16-bit buffer data-offset length)
                         (pcm/unsigned-8 buffer data-offset length)))
                actual (long (module/frame-count data))
                loop-start (min (max 0 (long (u32 buffer (+ base 20) context))) actual)
                loop-end (min (long (u32 buffer (+ base 24) context)) actual)
                looped? (and (pos? (bit-and sample-loop-bit (long sample-flags)))
                             (< loop-start actual) (< loop-start loop-end))
                c2spd (u16 buffer (+ base 32) context)
                volume (long (u8 buffer (+ base 28) context))
                [xpo fin] (c2spd->note c2spd)]
            {:name name
             :sample (module/sample
                      {:name name
                       :data data
                       :loop-start (if looped? loop-start 0)
                       :loop-end (if looped? loop-end 0)
                       :volume volume
                       :finetune (long fin)
                       :relative-note (long xpo)
                       :c2spd (long c2spd)
                       :flags (cond-> #{}
                                looped? (conj :loop)
                                sixteen? (conj :16-bit))})
             :subinstrument (when (pos? actual)
                              {:sample index :volume volume
                               :transpose (long xpo) :finetune (long fin)})}))))))

(defn- read-instruments
  [buffer pointers count ffi context]
  (mapv (fn [index] (read-instrument buffer (nth pointers index) index ffi context))
        (range count)))

;; ---------------------------------------------------------------------------
;; Parsing
;; ---------------------------------------------------------------------------

(defn probe
  "`:s3m` when `buffer` carries a Scream Tracker 3 header, else nil."
  [buffer]
  (when (and (>= (bytes/byte-count buffer) header-size)
             (= "SCRM" (bytes/string-at buffer 44 4))
             (= 0x10 (bytes/byte-at buffer 29)))
    :s3m))

(defn parse
  "Parse `buffer` as a Scream Tracker 3 module, or throw `:unsupported-format`."
  [buffer]
  (let [context {:xmp/format :s3m}]
    (when-not (probe buffer)
      (bytes/fail! context "the file is not a Scream Tracker 3 module"
                   {:xmp/error :unsupported-format :size (bytes/byte-count buffer)}))
    (let [{:keys [ordnum insnum patnum dp chset] :as header} (read-header buffer context)
          orders (mapv (fn [index] (u8 buffer (+ header-size index) context)) (range ordnum))
          pointer-base (+ header-size (long ordnum))
          instrument-pointers (read-u16-table buffer pointer-base insnum context)
          pattern-base (+ pointer-base (* 2 (long insnum)))
          pattern-pointers (read-u16-table buffer pattern-base patnum context)
          pan-base (+ pattern-base (* 2 (long patnum)))
          default-pans (if (= 0xfc (long dp))
                         (mapv (fn [index] (u8 buffer (+ pan-base index) context)) (range 32))
                         (vec (repeat 32 nil)))
          [master-volume stereo?] (mix-volume header)
          [type-name quirks] (tracker header)
          highest (reduce (fn [highest order]
                            (if (and (< (long order) 0xfe)
                                     (or (nil? highest) (> (long order) (long highest))))
                              (long order)
                              highest))
                          nil
                          orders)
          pattern-count (if (nil? highest) 0 (min (inc (long highest)) (long patnum)))]
      (when (zero? (long pattern-count))
        (bytes/fail! context "the order list names no pattern"
                     {:xmp/error :corrupt-header :orders orders}))
      (let [{:keys [index pans]} (channel-layout chset default-pans stereo?)
            channels (count pans)
            instruments (read-instruments buffer instrument-pointers insnum (:ffi header) context)
            samples (mapv :sample instruments)]
        (module/module
         {:format :s3m
          :name (:name header)
          :type (str type-name " S3M")
          :tracker-version (long (:version header))
          :master-volume (long master-volume)
          :channels channels
          :channel-defaults (mapv (fn [pan] {:pan (long pan)}) pans)
          :orders orders
          :restart 0
          :initial-speed (long (:is header))
          :initial-bpm (long (:it header))
          ;; `libxmp` ignores an S3M's global volume on purpose (a file with 0
          ;; would otherwise divide by zero), so the global volume is the base.
          :global-volume 64
          :flags (cond-> #{}
                   stereo? (conj :stereo)
                   ;; `S3M_AMIGA_RANGE`: clamp an Amiga period to the MOD note
                   ;; range, which is what a Protracker-written module does.
                   (pos? (bit-and 0x10 (long (:flags header)))) (conj :amiga-mod-range))
          :quirks (let [quirks (conj (into module/st3-quirks quirks) :arpeggio-mem)]
                    (if (or (pos? (bit-and 0x40 (long (:flags header))))
                            (= 0x1300 (long (:version header))))
                      (conj quirks :vol-in-all)
                      quirks))
          :samples samples
          :instruments (mapv (fn [{:keys [name subinstrument]}]
                               (module/instrument
                                {:name name
                                 :subinstruments (if subinstrument [subinstrument] [])}))
                             instruments)
          :patterns (read-patterns buffer pattern-pointers pattern-count channels index context)})))))
