(ns omkamra.xmp.formats.it
  "Impulse Tracker modules.

  An IT is the largest of the four formats here. Instruments and samples are
  *separate* things — an instrument names samples through a keymap, and several
  instruments may share one sample — patterns hold events that partially recall
  the previous row on the same channel, there is a filter envelope, and a
  new-note action lets one channel sound several notes at once.

  The layout, in file order:

  * a 192-byte header (`IMPM`, the name, the counts, and the channel pan and
    volume tables), then the order list, then one little-endian 32-bit pointer
    per instrument, then one per sample, then one per pattern;
  * instruments, samples and patterns wherever their pointers say. The pointers
    are absolute file offsets, so nothing else about the order matters — except
    that ModPlug's early writers put the patterns *before* the samples, which is
    one of the things that dates a file;
  * a sample's PCM at its own pointer inside its own header.

  A pattern's events are packed: a byte names a channel and a row, a second byte
  gives a mask of which fields follow, and the mask's *high* nibble says which
  of them are recalled from that channel's previous event rather than read. So a
  pattern decoder is a small state machine, and the state is per channel.

  Sample data may be stored uncompressed or in the IT214/IT215 block code
  (`omkamra.xmp.formats.itsex`), 8- or 16-bit, signed or unsigned. A *stereo*
  sample is two channels of the same length laid one after the other — and when
  it is compressed, each channel is its own block stream — which the model keeps
  interleaved, two values per frame.

  Refused, each with its own `:feature`, rather than mis-read: the *old*
  instrument layout — a file below version 2.00 that names instruments at all,
  because that layout puts the same fields in different places — and ModPlug's
  ADPCM4 samples, which are a second compression scheme on top of the IT one. A
  file that names no instruments at all is read instead, one instrument per
  sample, whatever version it claims: there is no instrument layer for a version
  to differ about.

  See `omkamra.xmp.bytes` for the failure envelope and
  `docs/.../DECISIONS.md` (D18) for what the model carries."
  (:require [omkamra.xmp.bytes :as bytes]
            [omkamra.xmp.formats.common :as common]
            [omkamra.xmp.formats.itsex :as itsex]
            [omkamra.xmp.formats.pcm :as pcm]
            [omkamra.xmp.module :as module]))

;; ---------------------------------------------------------------------------
;; Layout
;; ---------------------------------------------------------------------------

(def ^:private header-size 192)
(def ^:private instrument-header-size 64)
(def ^:private instrument-size
  "An instrument: the 64-byte header, the 240-byte key table, three envelopes."
  (+ instrument-header-size 240 246))
(def ^:private envelope-points 25)
(def ^:private sample-header-size 80)
(def ^:private sample-name-size 26)
(def ^:private maximum-orders 256)
(def ^:private maximum-keys 120)
(def ^:private maximum-rows 1024)
(def ^:private maximum-sample-frames 0x10000000)
(def ^:private first-modern-version 0x200)

(def ^:private maximum-counts
  "The most of each thing a pointer table can address: one 16-bit count each."
  {:ordnum maximum-orders :insnum 255 :smpnum 255 :patnum 255})

;; Header flags (`it.h`).
(def ^:private flag-stereo 0x01)
(def ^:private flag-use-instruments 0x04)
(def ^:private flag-linear-frequency 0x08)
(def ^:private flag-old-effects 0x10)
(def ^:private flag-link-gxx 0x20)
(def ^:private flag-midi-config 0x80)

;; Header special flags (`it.h`).
(def ^:private special-edit-history 0x02)
(def ^:private special-midi-config 0x08)

;; The MIDI macro table `load_it_midi_config` reads when either MIDI flag is set:
;; nine unused 32-byte "global" macros, then sixteen `SFx` parametered macros,
;; then 128 `Zxx` fixed ones. Each field is 32 bytes and `libxmp` forces its
;; last byte to NUL, so a macro is a C string of at most 31 bytes.
(def ^:private midi-macro-size 32)
(def ^:private midi-param-count 16)
(def ^:private midi-fixed-count 128)
(def ^:private midi-global-size (* 9 midi-macro-size))

;; Instrument envelope flags.
(def ^:private envelope-on 0x01)
(def ^:private envelope-loop 0x02)
(def ^:private envelope-sloop 0x04)
(def ^:private envelope-carry 0x08)
(def ^:private envelope-filter 0x80)

;; Sample flags.
(def ^:private sample-has-data 0x01)
(def ^:private sample-16-bit 0x02)
(def ^:private sample-stereo 0x04)
(def ^:private sample-compressed 0x08)
(def ^:private sample-loop 0x10)
(def ^:private sample-sustain 0x20)
(def ^:private sample-loop-bidir 0x40)
(def ^:private sample-sustain-bidir 0x80)

;; Sample conversion flags.
(def ^:private convert-signed 0x01)
(def ^:private convert-diff 0x04)
(def ^:private convert-adpcm 0xff)

;; Packed events (`it_load.c`).
(def ^:private packed-bytes
  "Bytes one packed event's low nibble adds: one per note, instrument and volume
  flag, two for the effect — the table `libxmp` walks a pattern with when it
  wants only the widest channel."
  [0 1 1 2 1 2 2 3 2 3 3 4 3 4 4 5])

(def ^:private follows-note 0x01)
(def ^:private follows-instrument 0x02)
(def ^:private follows-volume 0x04)
(def ^:private follows-effect 0x08)
(def ^:private recall-note 0x10)
(def ^:private recall-instrument 0x20)
(def ^:private recall-volume 0x40)
(def ^:private recall-effect 0x80)
(def ^:private recall-bits 0xf0)

;; Notes. `libxmp`'s three markers are what the engine knows; a file's own three
;; are the sentinels, and every other byte is a note counted from C-0.
(def ^:private highest-note 119)
(def ^:private key-off 0x81)
(def ^:private key-cut 0x82)
(def ^:private key-fade 0x83)

(def ^:private no-subinstrument
  "A keymap entry that names no sample. `libxmp` writes `0xff` there."
  0xff)

;; ---------------------------------------------------------------------------
;; Effects
;; ---------------------------------------------------------------------------

(def ^:private extended-marker
  "`libxmp`'s `FX_XTND`: what the IT effect table puts in the `Sxx` slot so the
  translation knows to take the sub-effect apart. Not a code any event carries."
  0xfe)

(def ^:private it-effects
  "The IT effect byte → `libxmp` effect code, exactly `it_load.c`'s `fx` table.
  Slots `NONE` map to a code `translate-effect` drops; the spelling of a *code*
  is `libxmp`'s (`FX_*` in `src/effects.h`)."
  [common/no-effect   ; 0
   0xa3               ; A  set speed
   0x0b               ; B  jump to order
   0x8e               ; C  break to row
   0x0a               ; D  volume slide
   0x02               ; E  slide down
   0x01               ; F  slide up
   0x03               ; G  tone portamento
   0x04               ; H  vibrato
   0x1d               ; I  tremor
   0xb4               ; J  arpeggio
   0x06               ; K  vibrato + volume slide
   0x05               ; L  tone portamento + volume slide
   0x80               ; M  set channel volume
   0x81               ; N  channel volume slide
   0x09               ; O  sample offset
   0x89               ; P  panning slide
   0x1b               ; Q  retrigger
   0x07               ; R  tremolo
   extended-marker    ; S  extended
   0x87               ; T  set tempo
   0xac               ; U  fine vibrato
   0x10               ; V  set global volume
   0x11               ; W  global volume slide
   0x08               ; X  set pan
   0x8a               ; Y  panbrello
   0xbe               ; Z  MIDI macro
   common/no-effect   ; 27
   0xbf               ; 28 /
   common/no-effect   ; 29
   common/no-effect   ; 30
   common/no-effect]) ; 31

(def ^:private fx-extended 0x0e)
(def ^:private fx-setpan 0x08)
(def ^:private fx-global-volume 0x10)
(def ^:private fx-tremor 0x1d)
(def ^:private fx-panbrello-waveform 0x8b)
(def ^:private fx-high-offset 0x8c)
(def ^:private fx-surround 0x8d)
(def ^:private fx-reverse 0x8f)
(def ^:private fx-instrument-func 0x83)
(def ^:private fx-row-delay 0x88)
(def ^:private fx-macro-set 0xbd)

(def ^:private f-vslide-up 0xc2)
(def ^:private f-vslide-down 0xc3)
(def ^:private v-slide-up 0xc0)
(def ^:private v-slide-down 0xc1)
(def ^:private fx-porta-down 0x02)
(def ^:private fx-porta-up 0x01)
(def ^:private fx-tonepor 0x03)
(def ^:private fx-vibrato 0x04)

(def ^:private tone-porta-steps
  "`it_load.c`'s table for the volume column's tone portamento, which is a
  *speed* set rather than a slide."
  [0 1 4 8 16 32 64 96 128 255])

(defn- translate-effect
  "One IT effect byte and parameter as `[code parameter last-fxp]`, which is
  `it_load.c`'s `xlat_fx`.

  `Sxx` is not one effect but sixteen. Its sub-effect nibble is translated into
  the `FX_EXTENDED` encoding the rest of the player already uses (`EX_* << 4 |
  value`), a plain `S00` recalls the channel's last extended parameter rather
  than meaning anything itself, and a sub-effect `libxmp` has no code for is
  dropped whole.

  `last-fxp` is that recalled parameter, threaded back out because only the
  extended path changes it."
  [fxt fxp last-fxp new-effects?]
  (let [code (long (nth it-effects (long fxt)))
        fxp (long fxp)]
    (if (= extended-marker code)
      (let [recall? (zero? fxp)
            fxp (if recall? (long last-fxp) fxp)
            last-fxp (if recall? last-fxp fxp)
            high (bit-shift-right fxp 4)
            low (bit-and 0x0f fxp)]
        (case high
          0x1 [fx-extended (bit-or 0x30 low) last-fxp]
          0x2 [0 0 last-fxp]                          ; finetune, unsupported
          0x3 [fx-extended (bit-or 0x40 low) last-fxp]
          0x4 [fx-extended (bit-or 0x70 low) last-fxp]
          0x5 (if (<= low 3)
                [fx-panbrello-waveform low last-fxp]
                [0 0 last-fxp])
          0x6 [fx-extended (bit-or 0xe0 low) last-fxp]
          0x7 [fx-instrument-func (bit-and fxp 0x0f) last-fxp]
          0x8 [fx-setpan (bit-shift-left low 4) last-fxp]
          0x9 (case low
                0 [fx-surround 0 last-fxp]
                1 [fx-surround 1 last-fxp]
                0xe [fx-reverse 0 last-fxp]
                0xf [fx-reverse 1 last-fxp]
                [fx-extended fxp last-fxp])
          0xa [fx-high-offset low last-fxp]
          0xb [fx-extended (bit-or 0x60 low) last-fxp]
          (0xc 0xd) [fx-extended
                     (bit-or (bit-shift-left high 4) (if (zero? low) 1 low))
                     last-fxp]
          0xe [fx-row-delay low last-fxp]
          0xf [fx-macro-set low last-fxp]
          [0 0 last-fxp]))
      ;; A `cond`, not a `case`: a `case`'s test constants are literals, so a
      ;; var in that position is compared as a symbol and never matches.
      (cond
        (= code fx-tremor) (if (and (not new-effects?) (not (zero? fxp)))
                             [code (bit-or (bit-shift-left
                                            (inc (bit-shift-right fxp 4)) 4)
                                           (inc (bit-and 0x0f fxp)))
                              last-fxp]
                             [code fxp last-fxp])
        (= code fx-global-volume) (if (> fxp 0x80) [0 0 last-fxp] [code fxp last-fxp])
        (= code common/no-effect) [0 0 last-fxp]
        :else [code fxp last-fxp]))))

(defn- translate-volume
  "One IT volume-column byte as `[volume second-effect second-parameter]`, which
  is `it_load.c`'s `xlat_volfx`.

  A byte up to `0x40` is a volume, stored one higher than it means; anything
  else is one of the column's *effects*, which the event carries as its second
  effect pair. The second effect is nil when the byte maps to nothing, because
  the C leaves whatever was already in the event."
  [byte]
  (let [b (long byte)]
    (cond
      (<= b 0x40) [(inc b) nil nil]
      (<= 65 b 74) [0 f-vslide-up (- b 65)]
      (<= 75 b 84) [0 f-vslide-down (- b 75)]
      (<= 85 b 94) [0 v-slide-up (- b 85)]
      (<= 95 b 104) [0 v-slide-down (- b 95)]
      (<= 105 b 114) [0 fx-porta-down (bit-shift-left (- b 105) 2)]
      (<= 115 b 124) [0 fx-porta-up (bit-shift-left (- b 115) 2)]
      (<= 128 b 192) [0 fx-setpan (if (= b 192) 0xff (bit-shift-left (- b 128) 2))]
      (<= 193 b 202) [0 fx-tonepor (nth tone-porta-steps (- b 193))]
      (<= 203 b 212) [0 fx-vibrato (- b 203)]
      :else [0 nil nil])))

;; ---------------------------------------------------------------------------
;; Reading
;; ---------------------------------------------------------------------------

(defn- read-header
  [buffer context]
  (let [size (bytes/byte-count buffer)]
    (when (< size header-size)
      (bytes/fail! context "the file is too short for an IT header"
                   {:xmp/error :unsupported-format :size size}))
    (let [header {:name (bytes/string-at buffer 4 26)
                  :hilite-min (bytes/byte! buffer 30 context)
                  :hilite-maj (bytes/byte! buffer 31 context)
                  :ordnum (bytes/u16le! buffer 32 context)
                  :insnum (bytes/u16le! buffer 34 context)
                  :smpnum (bytes/u16le! buffer 36 context)
                  :patnum (bytes/u16le! buffer 38 context)
                  :cwt (bytes/u16le! buffer 40 context)
                  :cmwt (bytes/u16le! buffer 42 context)
                  :flags (bytes/u16le! buffer 44 context)
                  :special (bytes/u16le! buffer 46 context)
                  :gv (bytes/byte! buffer 48 context)
                  :mv (bytes/byte! buffer 49 context)
                  :is (bytes/byte! buffer 50 context)
                  :it (bytes/byte! buffer 51 context)
                  :sep (bytes/byte! buffer 52 context)
                  :pwd (bytes/byte! buffer 53 context)
                  :msglen (bytes/u16le! buffer 54 context)
                  :msgofs (bytes/u32le! buffer 56 context)
                  :rsvd (bytes/u32le! buffer 60 context)
                  :chpan (mapv (fn [index] (bytes/byte! buffer (+ 64 index) context))
                               (range 64))
                  :chvol (mapv (fn [index] (bytes/byte! buffer (+ 128 index) context))
                               (range 64))}]
      (when (> (long (:gv header)) 0x80)
        (bytes/fail! context "the header's global volume is out of range"
                     {:xmp/error :corrupt-header :field :gv :value (:gv header)}))
      (doseq [field [:ordnum :insnum :smpnum :patnum]]
        (when (> (long (get header field)) (long (get maximum-counts field)))
          (bytes/fail! context "the header declares more items than an IT can hold"
                       {:xmp/error :corrupt-header :field field
                        :value (get header field)})))
      header)))

(defn- read-pointers
  "`count` little-endian 32-bit file offsets at `base`."
  [buffer base count context]
  (mapv (fn [index] (bytes/u32le! buffer (+ base (* 4 index)) context)) (range count)))

(defn- midi-macro-string
  "One 32-byte macro field as text.

  `load_it_midi_config` reads the bytes and forces the field's last byte to NUL,
  and `execute_midi_macro` is a C-string walk that stops at the first NUL — so a
  macro is everything before byte 31 or an earlier NUL, whichever comes first.
  The bytes are not trimmed: a space is a byte the interpreter skips, and a
  lowercase `a`/`b`/`p`/`s`/`c` is a live value rather than punctuation."
  [buffer offset context]
  (let [length (loop [index 0]
                 (if (and (< index (dec midi-macro-size))
                          (not (zero? (long (bytes/byte! buffer (+ offset index) context)))))
                   (recur (inc index))
                   index))]
    (apply str (map (fn [index]
                      (char (long (bytes/byte! buffer (+ offset index) context))))
                    (range length)))))

(defn- read-midi-macros
  "`load_it_midi_config`: the table at the file position after the pointer tables
  and the edit history.

  The nine leading fields are unused (Impulse Tracker's global macros); the
  sixteen that follow are `SF0`..`SFF` and the 128 after them are the fixed
  macros a `Zxx` of `0x80` or above selects. A file that sets the flag but is too
  short for the table is rejected the way `libxmp` rejects it (`hio_read < 32`)."
  [buffer offset context]
  (let [start (+ (long offset) midi-global-size)
        total (* midi-macro-size (+ midi-param-count midi-fixed-count))]
    (when (> (+ start total) (long (bytes/byte-count buffer)))
      (bytes/fail! context "the file ends inside the MIDI macro table it declares"
                   {:xmp/error :truncated :offset (long offset)
                    :size (bytes/byte-count buffer)}))
    {:param (mapv (fn [index]
                    (midi-macro-string buffer (+ start (* index midi-macro-size)) context))
                  (range midi-param-count))
     :fixed (mapv (fn [index]
                    (midi-macro-string
                     buffer
                     (+ start (* (+ midi-param-count index) midi-macro-size))
                     context))
                  (range midi-fixed-count))}))

(defn- two-digit
  [value]
  (common/zero-padded (bit-and 0xff (long value)) 2))

(defn- version-name
  [name version]
  [(str name " IT " (quot (long version) 256) "." (two-digit version)) (long version)])

(defn- identify-tracker
  "`it_load.c`'s `identify_tracker`: `[name version mpt-116?]`.

  The version comes back possibly *rewritten*. ModPlug wrote files whose header
  claims 2.00 while the file is really its own older layout, and the correction
  is what tells the two apart — and what the version a player shows has to
  agree with. The third value says the file needs ModPlug's pre-amp, which
  scales the master volume down by the channel count."
  [header pat-before-samples? sample-mode?]
  (let [{:keys [cwt cmwt flags special hilite-min hilite-maj ordnum insnum patnum
                gv mv is sep pwd msglen msgofs rsvd]} header
        cwt (long cwt)
        cmwt (long cmwt)
        low (long rsvd)]
    (case (bit-shift-right cwt 8)
      0x00 (conj (version-name "unmo3" cmwt) false)

      (0x01 0x02)
      (cond
        (and (= 0x0200 cmwt) (= 0x0214 cwt) (= 9 (long flags)) (zero? (long special))
             (zero? (long hilite-maj)) (zero? (long hilite-min))
             (zero? (long insnum)) (= (inc (long patnum)) (long ordnum))
             (= 128 (long gv)) (= 100 (long mv)) (= 1 (long is))
             (= 128 (long sep)) (zero? (long pwd))
             (zero? (long msglen)) (zero? (long msgofs)))
        (conj (version-name "OpenSPC conversion" cmwt) false)

        (and (= 0x0200 cmwt) (= 0x0217 cwt))
        (conj (version-name "ModPlug Tracker 1.16"
                            (if sample-mode? 0x100 0x214))
              true)

        (and (= 0x0200 cmwt) (= 0x0202 cwt) pat-before-samples?)
        (conj (version-name "ModPlug Tracker 1.0 pre-alpha"
                            (if sample-mode? 0x100 0x200))
              true)

        (= 0x0216 cwt) (conj (version-name "Impulse Tracker 2.14v3" cmwt) false)
        (= 0x0217 cwt) (conj (version-name "Impulse Tracker 2.14v5" cmwt) false)
        (and (= 0x0214 cwt) (= low 0x43484249))
        (conj (version-name "Chibi Tracker" cmwt) false)
        :else (conj (version-name (str "Impulse Tracker "
                                       (bit-shift-right (bit-and 0x0f00 cwt) 8)
                                       "." (two-digit cwt))
                                  cmwt)
                    false))

      (0x08 0x7f)
      (conj (cond
              (= 0x0888 cwt) (version-name "OpenMPT 1.17" cmwt)
              (= 0x7fff cwt) (version-name "munch.py" cmwt)
              :else (version-name (str "unknown (" (common/zero-padded cwt 4) ")") cmwt))
            (= 0x0888 cwt))

      (let [name (case (bit-shift-right cwt 12)
                   0x1 (common/schism-tracker-name cwt low)
                   0x5 (str "OpenMPT " (bit-shift-right (bit-and 0x0f00 cwt) 8)
                            "." (two-digit cwt))
                   0x6 (str "BeRoTracker " (bit-shift-right (bit-and 0x0f00 cwt) 8)
                            "." (two-digit cwt))
                   (str "unknown (" (common/zero-padded cwt 4) ")"))]
        (conj (version-name name cmwt) false)))))

(defn- flow-mode
  "The pattern-loop semantics the file was written for — `it_load.c`'s
  `FLOW_MODE_*` selection, which is what decides where an `E6x` loop returns to.

  Impulse Tracker's own files follow their version: 2.10 and later advance a
  loop's target the way Scream Tracker does, 2.00 delays a break after a loop
  jump, and the 1.0x files treat loops as global. ModPlug's are the exception
  that makes this share `identify-tracker`'s fingerprints rather than repeat
  them: the files it flags for its pre-amp are exactly the ones it wrote, and
  those follow ModPlug's own flow mode whatever their version field claims.

  The version ladder is deliberately inside the `0x01`/`0x02` branch, as in the
  C: a file whose tracker major is `0x00` (unmo3), `0x1xxx` (Schism), `0x5xxx`
  (OpenMPT) or `0x6xxx` (BeRoTracker) keeps 2.10's semantics however old the
  version it reports."
  [cwt mpt-116?]
  (let [cwt (long cwt)
        it-file? (contains? #{0x01 0x02} (bit-shift-right cwt 8))]
    (cond
      mpt-116? module/flow-mpt-116
      (and it-file? (< cwt 0x104)) module/flow-it-100
      (and it-file? (< cwt 0x200)) module/flow-it-104
      (and it-file? (< cwt 0x210)) module/flow-it-200
      :else module/flow-it-210)))

;; ---------------------------------------------------------------------------
;; Channels
;; ---------------------------------------------------------------------------

(defn- pattern-extent
  "Where a pattern's events begin and end, and how many rows it holds."
  [buffer pointer context]
  (let [length (long (bytes/u16le! buffer pointer context))
        rows (long (bytes/u16le! buffer (+ (long pointer) 2) context))
        start (+ (long pointer) 8)]
    {:length length :rows rows :start start :end (+ start length)}))

(defn- scan-channels
  "One more than the highest channel any event names.

  An IT header says how many channels a file *may* use (up to 64) and the
  patterns never say; the highest channel an event names is the only answer, and
  it is needed before any pattern can be decoded, because an event past the
  width is discarded. `libxmp` steps over the packed events with their own
  length table, which is the only way to walk a pattern without decoding it."
  [buffer pointers patnum context]
  (let [size (bytes/byte-count buffer)]
    (inc (long
          (reduce
           (fn [highest pointer]
             (if (zero? (long pointer))
               highest
               (let [{:keys [length rows start]} (pattern-extent buffer pointer context)]
                 (when (> (+ start length) size)
                   (bytes/fail! context "a pattern's events run past the end of the file"
                                {:xmp/error :truncated :pattern pointer
                                 :length length}))
                 (if (> rows maximum-rows)
                   highest
                   (let [^longs masks (long-array 64)
                         end (+ start length)]
                     (loop [row 0 position (long start) highest highest]
                       (if (or (>= row rows) (>= position end))
                         highest
                         (let [b (long (bytes/byte-at buffer position))]
                           (if (zero? b)
                             (recur (inc row) (inc position) highest)
                             (let [channel (bit-and (dec b) 63)
                                   highest (max (long highest) channel)
                                   [mask position]
                                   (if (pos? (bit-and b 0x80))
                                     [(bit-and 0x0f
                                               (long (or (bytes/byte-at buffer (inc position))
                                                         0)))
                                      (+ position 2)]
                                     [(aget masks channel) (inc position)])]
                               ;; Destructuring boxes, and a boxed index reaches
                               ;; `aget`/`aset` as `Object` — the reflective
                               ;; overload again, and a boxed `recur` argument.
                               (aset masks channel (long mask))
                               (recur row
                                      (+ (long position)
                                         (long (nth packed-bytes (long mask))))
                                      highest)))))))))))
           0
           (subvec (vec pointers) 0 (long patnum)))))))

(defn- channel-defaults
  "Each channel's default pan and volume, from the header's two 64-byte tables.

  A pan is a position in 0–255 in a stereo module and centred otherwise; 100
  means *surround* and the high bit of the setting means *muted*. `libxmp`
  computes all sixty-four and only the used ones survive, which is why the
  caller asks for `channels` of them."
  [header channels]
  (let [stereo? (pos? (bit-and flag-stereo (long (:flags header))))]
    (mapv (fn [index]
            (let [setting (long (nth (:chpan header) index))
                  pan (bit-and 0x7f setting)]
              {:pan (if stereo? (min 0xff (* pan 4)) 0x80)
               :volume (long (nth (:chvol header) index))
               :flags (cond-> #{}
                        (= 100 pan) (conj :surround)
                        (pos? (bit-and 0x80 setting)) (conj :mute))}))
          (range channels))))

;; ---------------------------------------------------------------------------
;; Patterns
;; ---------------------------------------------------------------------------

(defn- decode-event
  "One packed event at `position` as `[event position last-fxp]`, or nil when
  the pattern's bytes end inside it.

  The mask's low nibble names the fields the file *reads*; its high nibble names
  those copied from the channel's previous event. Those are two different
  things, and a field named by neither is zero — `libxmp` starts every event
  zeroed and keeps `lastevent` as a separate record, so a field that is simply
  absent from this row does not carry over.

  `last-fxp` is the channel's last extended `Sxx` parameter, threaded back out
  because a later `S00` recalls it."
  [buffer position end channel mask ^longs last-fxp ^objects last-events new-effects?]
  (let [low (bit-and (long mask) 0x0f)]
    (if (> (+ (long position) (long (nth packed-bytes low))) (long end))
      nil
      (let [previous (or (aget last-events channel) [0 0 0 0 0])
            named? (fn [bit] (pos? (bit-and (long mask) (long bit))))
            [note position previous]
            (if (named? follows-note)
              (let [raw (long (bytes/byte-at buffer position))
                    value (case raw
                            0xff key-off
                            0xfe key-cut
                            (if (> raw highest-note) key-fade (inc raw)))]
                [value (inc (long position)) (assoc previous 0 value)])
              [0 position previous])
            [instrument position previous]
            (if (named? follows-instrument)
              (let [value (long (bytes/byte-at buffer position))]
                [value (inc (long position)) (assoc previous 1 value)])
              [0 position previous])
            [volume second-effect second-parameter position previous]
            (if (named? follows-volume)
              (let [raw (long (bytes/byte-at buffer position))
                    [volume second-effect second-parameter] (translate-volume raw)]
                [volume second-effect second-parameter (inc (long position))
                 (assoc previous 2 raw)])
              [0 nil nil position previous])
            [effect parameter position recalled stored]
            (if (named? follows-effect)
              (let [raw (long (bytes/byte-at buffer position))]
                (if (>= raw (count it-effects))
                  ;; `libxmp` warns and steps over the parameter, leaving the
                  ;; event's effect as it was — which, for a fresh event, is
                  ;; nothing, and leaving the channel's record untouched.
                  [0 0 (+ (long position) 2) last-fxp nil]
                  (let [[effect parameter recalled]
                        (translate-effect raw
                                          (bytes/byte-at buffer (inc (long position)))
                                          last-fxp new-effects?)]
                    [effect parameter (+ (long position) 2) recalled
                     [effect parameter]])))
              [0 0 position last-fxp nil])
            previous (if (some? stored)
                       (assoc previous 3 (long (nth stored 0)) 4 (long (nth stored 1)))
                       previous)
            _ (aset last-events channel previous)
            event (module/event {:note note :ins instrument :vol volume
                                 :fxt effect :fxp parameter
                                 :f2t (or second-effect 0)
                                 :f2p (or second-parameter 0)})]
        (if (zero? (bit-and (long mask) recall-bits))
          [event position recalled]
          (let [event (cond-> event
                        (named? recall-note) (assoc 0 (long (nth previous 0)))
                        (named? recall-instrument) (assoc 1 (long (nth previous 1)))
                        (named? recall-effect)
                        (assoc 3 (long (nth previous 3)) 4 (long (nth previous 4))))
                event (if (named? recall-volume)
                        (let [[volume second-effect second-parameter]
                              (translate-volume (long (nth previous 2)))]
                          (cond-> (assoc event 2 volume)
                            (some? second-effect)
                            (assoc 5 (long second-effect) 6 (long second-parameter))))
                        event)]
            [event position recalled]))))))

(defn- read-pattern-tracks
  "The `channels` tracks of the pattern at `pointer`.

  A pattern whose bytes end early is not an error: the rows still to come are
  what `libxmp` leaves empty, and a module with a short last pattern is common
  enough to be worth reading rather than refusing."
  [buffer pointer channels new-effects? context]
  (let [{:keys [length rows start end]} (pattern-extent buffer pointer context)]
    (when (> rows maximum-rows)
      (bytes/fail! context "a pattern declares more rows than an IT can hold"
                   {:xmp/error :corrupt-pattern :rows rows :pattern pointer}))
    (when (> end (bytes/byte-count buffer))
      (bytes/fail! context "a pattern's events run past the end of the file"
                   {:xmp/error :truncated :pattern pointer :length length}))
    ;; A row-major grid, because a row is what an event belongs to: a zero byte
    ;; ends a row, and a channel with nothing to say on a row must keep that row
    ;; *empty* rather than pull its next event up into it. (This is the one thing
    ;; a per-channel list of events cannot express, and getting it wrong
    ;; compresses every sparse channel onto the top rows — which sounds like
    ;; nothing until a scan reads a position jump off the wrong row.)
    ;; Hinted, all three, because a bare `aget`/`aset` on an array whose type
    ;; the compiler cannot see becomes `clojure.lang.RT`'s reflective overload,
    ;; looked up by argument type on *every* call — which is most of the time a
    ;; corpus of modules takes to parse (see the DIARY).
    (let [^longs masks (long-array 64)
          ^longs last-fxp (long-array 64)
          ^objects last-events (object-array 64)
          cells (transient (vec (repeat (* rows channels) module/no-event)))
          finish (fn []
                   (let [grid (persistent! cells)]
                     (mapv (fn [channel]
                             (mapv (fn [row] (nth grid (+ (* row channels) channel)))
                                   (range rows)))
                           (range channels))))]
      (loop [row 0 position start cells cells]
        (if (or (>= row rows) (>= position end))
          (finish)
          (let [b (long (bytes/byte-at buffer position))]
            (if (zero? b)
              (recur (inc row) (inc position) cells)
              (let [channel (bit-and (dec b) 63)
                    [mask position] (if (pos? (bit-and b 0x80))
                                      (if (< (inc position) end)
                                        [(long (bytes/byte-at buffer (inc position)))
                                         (+ position 2)]
                                        [nil nil])
                                      [(aget masks channel) (inc position)])]
                (if (nil? mask)
                  (finish)
                  (do
                    (aset masks channel (long mask))
                    (let [result (decode-event buffer position end channel mask
                                               (aget last-fxp channel) last-events
                                               new-effects?)]
                      (if (nil? result)
                        (finish)
                        (let [[event position recalled] result
                              _ (aset last-fxp channel (long recalled))
                              cells (if (< channel channels)
                                      (assoc! cells (+ (* row channels) channel) event)
                                      cells)]
                          (recur row position cells))))))))))))))

(defn- read-pattern
  "One pattern as `{:rows :tracks}`."
  [buffer pointer channels new-effects? context]
  {:rows (long (bytes/u16le! buffer (+ (long pointer) 2) context))
   :tracks (read-pattern-tracks buffer pointer channels new-effects? context)})

(defn- read-patterns
  [buffer pointers patnum channels new-effects? context]
  (mapv (fn [pointer]
          (module/pattern
           (if (zero? (long pointer))
             ;; A pattern with no pointer is an empty one, and `libxmp` gives it
             ;; the 64 rows every tracker's empty pattern has.
             {:rows 64 :channels channels :tracks []}
             (assoc (read-pattern buffer pointer channels new-effects? context)
                    :channels channels))))
        (subvec (vec pointers) 0 (long patnum))))

;; ---------------------------------------------------------------------------
;; Envelopes
;; ---------------------------------------------------------------------------

(defn- read-envelope
  "One 82-byte envelope at `offset`.

  A point is a pair — a 16-bit frame count and a *signed* value — and a file
  always holds twenty-five of them however few the count names, so a short
  envelope's trailing points are whatever the tracker left there."
  [buffer offset context]
  (let [flag (long (bytes/byte! buffer offset context))
        count (min (long (bytes/byte! buffer (+ offset 1) context)) envelope-points)
        point (fn [index]
                [(bytes/u16le! buffer (+ offset 7 (* index 3)) context)
                 (bytes/signed-byte (bytes/byte! buffer (+ offset 6 (* index 3)) context))])]
    {:flags (cond-> #{}
              (pos? (bit-and flag envelope-on)) (conj :on)
              (pos? (bit-and flag envelope-loop)) (conj :loop)
              (pos? (bit-and flag envelope-sloop)) (conj :sustain :sustain-loop)
              (pos? (bit-and flag envelope-carry)) (conj :carry))
     :sustain (long (bytes/byte! buffer (+ offset 4) context))
     :sustain-end (long (bytes/byte! buffer (+ offset 5) context))
     :loop-start (long (bytes/byte! buffer (+ offset 2) context))
     :loop-end (long (bytes/byte! buffer (+ offset 3) context))
     :points (mapv point (range count))}))

(defn- scale-envelope
  "`envelope` with every point's value put through `f`."
  [envelope f]
  (update envelope :points (fn [points] (mapv (fn [[x y]] [x (f y)]) points))))

(defn- one-point
  "An envelope that is on but names no points gets one at the origin, which is
  what `libxmp` does before handing it to the player."
  [envelope]
  (if (and (contains? (:flags envelope) :on) (empty? (:points envelope)))
    (assoc envelope :points [[0 0]])
    envelope))

;; ---------------------------------------------------------------------------
;; Instruments
;; ---------------------------------------------------------------------------

(def ^:private duplicate-check
  "The instrument's duplicate-check *type* byte as the model spells it.

  `libxmp` does not validate this byte, and the player compares it against three
  constants, so a byte outside 0..3 is not an error there — it simply never
  matches, which is `:never`. `it_note_delay_nna.it` carries a 4 and is the
  reference's own test for what such an instrument does."
  [:off :note :sample :instrument])

(defn- duplicate-check-of
  [byte]
  (if (< byte (count duplicate-check))
    (nth duplicate-check byte)
    :never))

(def ^:private duplicate-actions
  "`libxmp`'s `dca2nna[] = { cut, off, fade, fade }`: the byte is an action of
  its own kind, not an index into the new-note actions."
  [:cut :off :fade :fade])

(defn- duplicate-action-of
  "The duplicate-check *action* byte as one of the new-note actions.

  A byte above 3 is set back to **zero** by `libxmp` — a *cut*, and not a clamp
  to the last action — before the table lookup."
  [byte]
  (nth duplicate-actions (if (< byte 4) byte 0)))

(defn- new-note-action-of
  "The new-note action byte. A byte above 3 is stored as it is by `libxmp` and
  then compared against the three actions it knows, so it behaves as
  *continue* — the action that does nothing."
  [byte]
  (if (< byte (count [:cut :continue :off :fade]))
    (nth [:cut :continue :off :fade] byte)
    :continue))

(def ^:private silent-subinstrument
  "What a subinstrument naming a sample the file does not hold is worth:
  `libxmp` leaves it zeroed, so such an instrument is silent rather than wrong."
  (module/subinstrument {:sample 0 :volume 0 :global-volume 0 :pan -1}))

(defn- signed-difference
  "`note - key` as `libxmp` stores it in a signed byte — an instrument's key
  table holds a note as a byte and the difference is what reaches the mixer."
  [note key]
  (let [difference (- (long note) (long key))]
    (cond
      (>= difference 128) (- difference 256)
      (< difference -128) (+ difference 256)
      :else difference)))

(defn- read-keymap
  "The keymap an IT instrument's 240-byte key table becomes, and the sample each
  of its subinstruments names.

  A key's second byte is *the sample plus one*, so zero means the key plays
  nothing — `0xff` in the map, as in XM. Its first byte is the note the key
  should sound, held as a difference from the key itself.

  Keys 0 to 119 are the table's pairs. Key 120 is not in the table and keeps the
  zero `libxmp` leaves there, which is why the map is 121 long."
  [keys]
  (loop [key 0
         entries []
         sub-of {}
         samples []]
    (if (>= key maximum-keys)
      {:keymap (conj entries [0 0])
       :samples samples}
      (let [sample (dec (long (nth keys (inc (* 2 key)))))
            transpose (signed-difference (nth keys (* 2 key)) key)]
        (if (neg? sample)
          (recur (inc key) (conj entries [no-subinstrument 0]) sub-of samples)
          (if-let [existing (get sub-of sample)]
            (recur (inc key) (conj entries [existing transpose]) sub-of samples)
            (recur (inc key) (conj entries [(count samples) transpose])
                   (assoc sub-of sample (count samples)) (conj samples sample))))))))

(defn- read-instrument
  "One instrument at `offset`, tuned from `sample-subs`.

  The instrument header names its subinstruments and their *duplicate-check* and
  envelope behaviour, but not their volume, tuning or vibrato: those come from
  the samples they name, and a subinstrument naming a sample the file does not
  hold keeps the zero volume `libxmp` leaves it with — so an instrument whose
  samples are missing is silent rather than wrong."
  [buffer offset sample-subs context]
  (when (> (+ (long offset) instrument-size) (bytes/byte-count buffer))
    (bytes/fail! context "an instrument runs past the end of the file"
                 {:xmp/error :truncated :offset offset
                  :instrument-size instrument-size}))
  (when-not (= "IMPI" (bytes/string-at buffer offset 4))
    (bytes/fail! context "an instrument header has no IMPI signature"
                 {:xmp/error :corrupt-header :offset offset}))
  (let [base (long offset)
        byte (fn [index] (bytes/byte! buffer (+ base index) context))
        dca (let [value (long (byte 19))] (if (> value 3) 0 value))
        nna (long (byte 17))
        dct (long (byte 18))
        fadeout (long (bytes/u16le! buffer (+ base 20) context))
        gbv (long (byte 24))
        dfp (long (byte 25))
        rv (long (byte 26))
        rp (long (byte 27))
        {:keys [keymap samples]} (read-keymap (mapv (fn [index] (byte (+ 64 index)))
                                                    (range 240)))
        volume-envelope (read-envelope buffer (+ base 304) context)
        pan-envelope (read-envelope buffer (+ base 386) context)
        frequency-envelope (read-envelope buffer (+ base 468) context)
        filter? (pos? (bit-and (long (byte 468)) envelope-filter))
        pan-envelope (if (contains? (:flags pan-envelope) :on)
                       (scale-envelope pan-envelope (fn [value] (+ value 32)))
                       pan-envelope)
        frequency-envelope (if filter?
                             (-> (scale-envelope frequency-envelope
                                                 (fn [value] (* (+ value 32) 4)))
                                 (update :flags conj :filter))
                             ;; A pitch envelope's values are hundredths of a
                             ;; semitone, which is what the effect code expects.
                             (scale-envelope frequency-envelope
                                             (fn [value] (* value 50))))]
    (module/instrument
     {:name (bytes/string-at buffer (+ base 32) 26)
      :volume (bit-shift-right (min gbv 128) 1)
      :fadeout (bit-shift-left fadeout 6)
      :keymap keymap
      :subinstruments
      (mapv (fn [sample]
              (let [tuned (if (and (some? sample) (< (long sample) (count sample-subs)))
                            (nth sample-subs (int sample))
                            silent-subinstrument)]
                (cond-> (merge silent-subinstrument
                               ;; The instrument's own default pan.
                               {:pan (if (pos? (bit-and dfp 0x80)) -1 (* dfp 4))}
                               (dissoc tuned :pan))
                  (not (neg? (long (:pan tuned)))) (assoc :pan (:pan tuned))
                  true (assoc :sample (long (or sample 0))
                              :nna (new-note-action-of nna)
                              :dct (duplicate-check-of dct)
                              :dca (duplicate-action-of dca)
                              :random-variation (bit-or (bit-shift-left rp 8) rv)
                              :initial-filter-cutoff (long (byte 58))
                              :initial-filter-resonance (long (byte 59))))))
            samples)
      :volume-envelope (one-point volume-envelope)
      :pan-envelope (one-point pan-envelope)
      :frequency-envelope (one-point frequency-envelope)})))

;; ---------------------------------------------------------------------------
;; Samples
;; ---------------------------------------------------------------------------

(defn- read-sample-header
  "One 80-byte sample header at `offset`, or nil when `offset` does not hold one.

  A file names a sample it does not have by leaving the pointer at zero, which
  lands on the module header — whose signature is not `IMPS` — so a magic that
  does not match is the *normal* way to say “no such sample” and is not an
  error."
  [buffer offset context]
  (when (> (+ (long offset) sample-header-size) (bytes/byte-count buffer))
    (bytes/fail! context "a sample header runs past the end of the file"
                 {:xmp/error :truncated :offset offset}))
  (when (= "IMPS" (bytes/string-at buffer offset 4))
    (let [base (long offset)
          byte (fn [index] (bytes/byte! buffer (+ base index) context))
          flags (long (byte 18))
          convert (long (byte 46))]
      (when (= convert convert-adpcm)
        (bytes/fail! context "a ModPlug ADPCM4 sample is not decoded by this parser"
                     {:xmp/error :unsupported-feature :feature :adpcm-sample
                      :offset offset}))
      {:name (bytes/string-at buffer (+ base 20) sample-name-size)
       :gvl (long (byte 17))
       :volume (long (byte 19))
       :flags flags
       :stereo (pos? (bit-and flags sample-stereo))
       :convert convert
       :dfp (long (byte 47))
       :length (long (bytes/u32le! buffer (+ base 48) context))
       :loop-begin (long (bytes/u32le! buffer (+ base 52) context))
       :loop-end (long (bytes/u32le! buffer (+ base 56) context))
       :c5spd (long (bytes/u32le! buffer (+ base 60) context))
       :sustain-begin (long (bytes/u32le! buffer (+ base 64) context))
       :sustain-end (long (bytes/u32le! buffer (+ base 68) context))
       :sample-pointer (long (bytes/u32le! buffer (+ base 72) context))
       :vibrato-speed (long (byte 76))
       :vibrato-depth (long (byte 77))
       :vibrato-rate (long (byte 78))
       :vibrato-waveform (long (byte 79))})))

(defn- compressed-frames
  "How many frames of a compressed sample the file can possibly hold.

  `libxmp` will not allocate a buffer for a declared length it cannot back with
  bytes: the block code needs a little over one byte per eight frames, so a file
  with fewer bytes left than that is a header claiming more than its data, and
  the length is cut to what is there. No bytes at all means no sample.

  A stereo sample is two streams of `:length` frames each, so the bound counts
  twice the frames."
  [buffer header]
  (let [length (long (:length header))
        available (- (bytes/byte-count buffer) (long (:sample-pointer header)))
        minimum (bit-shift-right (* length (if (:stereo header) 2 1)) 3)]
    (cond
      (<= available 0) 0
      (< available minimum) (bit-shift-left available 3)
      :else length)))

(defn- sample-pcm
  "A sample's frames as signed 16-bit PCM, interleaved when it is stereo.

  Uncompressed data is read where the header points and truncated to what is
  there; compressed data is run through `omkamra.xmp.formats.itsex`.

  A stereo sample is two channels of the same length laid one after the other,
  and when it is compressed *each channel is its own stream* — the second starts
  where the first one's last whole block ended, which is what the decompressor
  reports back."
  [buffer header context]
  (let [flags (long (:flags header))
        pointer (long (:sample-pointer header))
        stereo? (:stereo header)
        sixteen? (pos? (bit-and flags sample-16-bit))
        unsigned? (zero? (bit-and (long (:convert header)) convert-signed))
        it215? (pos? (bit-and (long (:convert header)) convert-diff))
        length (long (:length header))
        bytes-per-value (if sixteen? 2 1)]
    (cond
      (or (zero? (bit-and flags sample-has-data)) (<= length 1)) []

      (> length maximum-sample-frames)
      (bytes/fail! context "a sample declares more frames than the file can hold"
                   {:xmp/error :corrupt-sample :length length})

      (pos? (bit-and flags sample-compressed))
      (let [frames (long (compressed-frames buffer header))]
        (cond
          (<= frames 0) []
          sixteen? (let [[left end] (itsex/decompress-16 buffer pointer frames it215?)
                         [right _] (if stereo?
                                     (itsex/decompress-16 buffer end frames it215?)
                                     [left end])]
                     (if stereo?
                       (pcm/interleave-channels (pcm/from-16-bit left frames unsigned?)
                                                (pcm/from-16-bit right frames unsigned?)
                                                frames)
                       (pcm/from-16-bit left frames unsigned?)))
          :else (let [[left end] (itsex/decompress-8 buffer pointer frames it215?)
                      [right _] (if stereo?
                                  (itsex/decompress-8 buffer end frames it215?)
                                  [left end])]
                  (if stereo?
                    (pcm/interleave-channels
                     (pcm/from-8-bit left frames (not unsigned?))
                     (pcm/from-8-bit right frames (not unsigned?))
                     frames)
                    (pcm/from-8-bit left frames (not unsigned?))))))

      :else
      (let [read (cond
                   (and sixteen? unsigned?) pcm/unsigned-16-bit
                   sixteen? pcm/signed-16-bit
                   unsigned? pcm/unsigned-8
                   :else pcm/signed-8)]
        (if stereo?
          (pcm/stereo read bytes-per-value length buffer pointer length)
          (read buffer pointer length))))))

(defn- read-sample
  "One sample at `pointer` as `[sample subinstrument]`.

  The sustain range is the *sample's* own (libxmp's `xtra.sus`/`sue`), which is
  a different thing from an envelope's sustain; both live in the model once.

  The subinstrument returned is the sample's contribution to whatever instrument
  names it — its default volume, its vibrato — which is the only place either
  format keeps them.

  The header's `C5Speed` is *not* the rate the mixer plays the sample at: it
  becomes the subinstrument's transpose and finetune, and the sample's `:c2spd`
  stays the module's. `libxmp` keeps it that way because one IT sample can
  belong to several instruments, and because `xtra.c5spd` defaults to
  `m->c4rate` and `it_load.c` never assigns it — every IT sample plays at C-4's
  PC rate, and is pitched by its transpose instead. Storing the raw field as the
  rate as well plays the sample at its own rate *and* transposes it by it."
  [buffer pointer context]
  (if-let [header (read-sample-header buffer pointer context)]
    (let [flags (long (:flags header))
          data (sample-pcm buffer header context)
          ;; Frames, not values: a stereo sample's data holds two per frame, and
          ;; the header's loop points are in frames like its length.
          frames (quot (long (module/frame-count data)) (if (:stereo header) 2 1))
          data (if (zero? frames) [] data)
          ;; `libxmp` tests the ranges the *header* declares, not the ones that
          ;; fit: a loop past the end of the sample is a loop that is wrong, and
          ;; dropping it differs from clamping it.
          loop-start (long (:loop-begin header))
          loop-end (long (:loop-end header))
          loop? (and (pos? (bit-and flags sample-loop))
                     (<= loop-end frames)
                     (< loop-start loop-end))
          sustain-start (long (:sustain-begin header))
          sustain-end (long (:sustain-end header))
          sustain? (and (pos? (bit-and flags sample-sustain))
                        (<= sustain-end frames)
                        (< sustain-start sustain-end))
          [transpose finetune] (common/c2spd->note (:c5spd header))
          dfp (long (:dfp header))
          sample (module/sample
                  {:name (:name header)
                   :loop-start (if loop? loop-start 0)
                   :loop-end (if loop? loop-end 0)
                   :sustain-start (if sustain? sustain-start 0)
                   :sustain-end (if sustain? sustain-end 0)
                   :c2spd module/ntsc-c4-rate
                   :flags (cond-> #{}
                            (pos? (bit-and flags sample-16-bit)) (conj :16-bit)
                            (:stereo header) (conj :stereo)
                            loop? (conj :loop)
                            (and loop? (pos? (bit-and flags sample-loop-bidir)))
                            (conj :loop-bidir)
                            sustain? (conj :sustain-loop)
                            (and sustain? (pos? (bit-and flags sample-sustain-bidir)))
                            (conj :sustain-bidir))
                   :data data})
          sub (module/subinstrument
               {:sample 0
                :volume (long (:volume header))
                :global-volume (min (long (:gvl header)) 64)
                ;; An instrument's own default pan is the one that counts; a
                ;; sample only overrides it when its byte says to.
                :pan (if (pos? (bit-and dfp 0x80)) (* (bit-and dfp 0x7f) 4) -1)
                :transpose transpose
                :finetune finetune
                :vibrato-rate (:vibrato-speed header)
                :vibrato-depth (bit-shift-left (:vibrato-depth header) 1)
                :vibrato-waveform (:vibrato-waveform header)
                :vibrato-sweep (bit-shift-right (- 0xff (long (:vibrato-rate header))) 1)})]
      [sample sub])
    [(module/sample {}) silent-subinstrument]))

(defn- read-samples
  [buffer pointers smpnum context]
  (mapv (fn [index] (read-sample buffer (nth pointers index) context))
        (range (long smpnum))))

;; ---------------------------------------------------------------------------
;; Parsing
;; ---------------------------------------------------------------------------

(defn probe
  "`:it` when `buffer` carries an Impulse Tracker header, else nil."
  [buffer]
  (when (and (>= (bytes/byte-count buffer) header-size)
             (= "IMPM" (bytes/string-at buffer 0 4)))
    :it))

(defn- it-quirks
  "The quirks an IT header implies, which is `it_load.c`'s block of them.

  Two of them are read off the header's own flags rather than the format: an
  *old-effects* file uses the older effect semantics, and a file that links
  against Gravis' `GXX` uses the instrument volume it names."
  [flags sample-mode? new-effects?]
  (let [link-gxx? (pos? (bit-and flag-link-gxx (long flags)))]
    (cond-> (conj module/it-quirks :arpeggio-mem :ins-vol)
      link-gxx? (conj :pre-env)
      (not link-gxx?) (conj :uni-slide)
      new-effects? (conj :vib-half :vib-inverse)
      (not new-effects?) (-> (disj :vib-in-all) (conj :it-old-fx))
      sample-mode? (-> (disj :virtual :reset-channel)))))

(defn parse
  "Parse `buffer` as an Impulse Tracker module, or throw `:unsupported-format`."
  [buffer]
  (let [context {:xmp/format :it}]
    (when-not (probe buffer)
      (bytes/fail! context "the file is not an Impulse Tracker module"
                   {:xmp/error :unsupported-format :size (bytes/byte-count buffer)}))
    (let [header (read-header buffer context)
          {:keys [ordnum insnum smpnum patnum flags cmwt]} header
          ordnum (long ordnum)
          orders (mapv (fn [index] (bytes/byte! buffer (+ header-size index) context))
                       (range (min ordnum maximum-orders)))
          pointer-base (+ header-size ordnum)
          instrument-pointers (read-pointers buffer pointer-base insnum context)
          sample-base (+ pointer-base (* 4 (long insnum)))
          sample-pointers (read-pointers buffer sample-base smpnum context)
          pattern-base (+ sample-base (* 4 (long smpnum)))
          pattern-pointers (read-pointers buffer pattern-base patnum context)
          ;; The MIDI macro table sits after the pointer tables and any edit
          ;; history, before the first instrument, sample or pattern (D63). A
          ;; file that sets the flag but is too short for the table is a load
          ;; failure, which is what `load_it_midi_config` returns in `libxmp`.
          special-flag (long (:special header))
          pointer-end (+ pattern-base (* 4 (long patnum)))
          config-offset (if (pos? (bit-and special-edit-history special-flag))
                          (let [count (bytes/u16le! buffer pointer-end context)]
                            (+ pointer-end 2 (* 8 (long count))))
                          pointer-end)
          midi-macros (when (or (pos? (bit-and flag-midi-config (long flags)))
                                (pos? (bit-and special-midi-config special-flag)))
                        (read-midi-macros buffer config-offset context))
          sample-mode? (zero? (bit-and flag-use-instruments (long flags)))
          new-effects? (zero? (bit-and flag-old-effects (long flags)))
          patterns-before-samples? (and (pos? (long smpnum)) (pos? (long patnum))
                                        (not (zero? (long (first pattern-pointers))))
                                        (< (long (first pattern-pointers))
                                           (long (first sample-pointers))))
          [type-name instrument-version mpt-116?]
          (identify-tracker header patterns-before-samples? sample-mode?)
          channels (long (scan-channels buffer pattern-pointers patnum context))]
      (when (and (not sample-mode?) (< (long instrument-version) first-modern-version))
        (bytes/fail! context
                     "an Impulse Tracker below version 2.00 stores its instruments another way"
                     {:xmp/error :unsupported-feature :feature :it-version-1xx
                      :version (long cmwt)}))
      (let [pairs (read-samples buffer sample-pointers smpnum context)
            samples (mapv first pairs)
            sample-subs (mapv second pairs)
            instruments (if sample-mode?
                          ;; A sample-only file's instruments are its samples, so
                          ;; they are named after them.
                          (mapv (fn [instrument sample]
                                  (assoc instrument :name (:name sample)))
                                (module/instruments-for-samples samples sample-subs)
                                samples)
                          (mapv (fn [pointer]
                                  (read-instrument buffer pointer sample-subs context))
                                instrument-pointers))
            master-volume (long (:mv header))
            ;; Early ModPlug files need their master volume scaled down by the
            ;; channel count, which `libxmp` applies once the width is known.
            master-volume (if mpt-116?
                            (common/mpt-preamp master-volume channels)
                            master-volume)]
        (module/module
         {:format :it
          :name (:name header)
          :type type-name
          ;; The *corrected* version, as `libxmp` leaves its header: a file
          ;; that claims 2.00 while naming its samples ModPlug's way is 2.14,
          ;; and the correction is what chose the instrument reader.
          :tracker-version (long instrument-version)
          :master-volume master-volume
          :channels channels
          :channel-defaults (channel-defaults header channels)
          :orders orders
          :restart 0
          :initial-speed (long (:is header))
          :initial-bpm (long (:it header))
          :global-volume (long (:gv header))
          :global-volume-base 128
          :flags (cond-> #{}
                   (pos? (bit-and flag-linear-frequency (long flags)))
                   (conj :linear-frequency)
                   (not sample-mode?) (conj :instrument-mode)
                   (pos? (bit-and flag-stereo (long flags))) (conj :stereo))
          :quirks (it-quirks flags sample-mode? new-effects?)
          :flow-mode (flow-mode (:cwt header) mpt-116?)
          :midi-macros midi-macros
          :read-event-type :it
          ;; Impulse Tracker is a PC tracker: `it_load.c` sets the NTSC rate, in
          ;; both Amiga and linear period modes.
          :c4-rate module/ntsc-c4-rate
          :samples samples
          :instruments instruments
          :patterns (read-patterns buffer pattern-pointers patnum channels
                                   new-effects? context)})))))
