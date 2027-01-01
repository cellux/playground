(ns omkamra.xmp.module
  "The normalized, parser-independent tracker module model.

  A parser (`omkamra.xmp.formats.mod`, `…s3m`, `…xm`, `…it`) reads one file
  format and produces one of these maps; the packager (`omkamra.xmp.pack`) turns
  it into the flat typed regions the playback kernel reads. Nothing here knows a
  file layout, an offset, or a byte order — those live in the parsers — and
  nothing here knows an audio block, a channel or a voice — those live in the
  kernel.

  The shape follows `libxmp`'s `xmp_module` closely enough that a reader of
  `libxmp/src` can follow it, but it is ordinary Clojure data:

  * a **module** is a map of header scalars, an order table, a vector of
    patterns, and vectors of instruments and samples;
  * a **pattern** is a row count plus one **track** per channel, and a track is
    a vector of one **event** per row;
  * an **event** is a fixed 8-integer tuple, mirroring `struct xmp_event`
    (`note ins vol fxt fxp f2t f2p flag`) so the packer and the kernel can index
    it without a map lookup.

  Two normalization rules keep the model single-valued for the packager and the
  engine: a track is exactly its pattern's row count long (padding with
  `no-event`), and a sample's PCM is a sequence of signed 16-bit frames (an
  8-bit source is scaled by 256), so the kernel has one sample path rather than
  one per source width."
  ;; malli validates a module; the player never does, and the schema would pull
  ;; `malli` into a browser bundle (`D77`), so it is a Clojure-side aid only.
  #?(:clj (:require [malli.core :as malli])))

;; ---------------------------------------------------------------------------
;; Formats, quirks and flags
;; ---------------------------------------------------------------------------

(def formats
  "The container formats the player understands. `:flt` is the 4/8-channel
  FastTracker `FLT4`/`FLT8` variant and `:st` is 15-sample Soundtracker; both
  parse through the MOD model but keep their own id so quirks and tests can
  name them."
  #{:mod :flt :st :s3m :xm :it})

(def quirks
  "The format-quirk bits, in `libxmp`'s bit order (`QUIRK_*` in
  `libxmp/src/common.h`), as a keyword per bit. Bit 12 is unused upstream and
  bit 31 is never used here: the kernel stores the mask in a signed 32-bit
  `:int`, so the top bit must stay zero.

  A quirk is a property of the *format* (or a per-file override a parser
  detects), read by the engine's effect code; the model carries it as a set of
  keywords and the packager turns it into the bitmask in the header."
  [:s3m-loop       ; 0  S3M loop mode
   :env-fade       ; 1  fade at the end of an envelope
   :protracker     ; 2  Protracker-specific quirks
   :rt-once        ; 3  retrigger one time only
   :st3-bugs       ; 4  Scream Tracker 3 bug compatibility
   :fine-fx        ; 5  enable 0xf/0xe for fine effects
   :vol-in-all     ; 6  volume slides in all frames
   :pitch-in-all   ; 7  pitch bending in all frames
   :per-pat        ; 8  cancel persistent effects at pattern start
   :vol-down       ; 9  priority to volume slide down
   :uni-slide      ; 10 unified pitch slide/portamento
   :it-vol-por     ; 11 disable fine bends in IT volume column
   nil             ; 12 unused
   :inv-loop       ; 13 invert loop
   :ins-vol        ; 14 use instrument volume
   :virtual        ; 15 enable virtual channels
   :filter         ; 16 enable the resonant filter
   :ignore-stray-por ; 17 ignore stray tone portamento
   :keyoff-fade    ; 18 key-off does not reset fade-out
   :vib-half       ; 19 vibrato half as deep
   :vib-in-all     ; 20 vibrato in all frames
   :vib-inverse    ; 21 vibrato inverse waveform
   :pre-env        ; 22 portamento resets envelope and fade
   :it-old-fx      ; 23 IT old-effects mode
   :s3m-retrig     ; 24 S3M-style retrigger when count is zero
   :ft2-env        ; 25 FT2-style envelope handling
   :ft2-bugs       ; 26 FT2 bug compatibility
   :marker         ; 27 patterns 0xfe/0xff are reserved
   :no-bpm         ; 28 speed only, no BPM
   :arpeggio-mem   ; 29 arpeggio has memory
   :reset-channel]) ; 30 reset the channel on sample end

(defn bit-mask
  "The bitmask for a set of keywords, according to the ordered vector that names
  each bit. An unknown keyword throws: a silently dropped one would change
  playback rather than fail it.

  `nil` is allowed as a placeholder for a bit the format leaves unused (quirk 12
  upstream), so the order stays the source of truth."
  [ordered keywords]
  (let [bits (into {} (comp (map-indexed (fn [bit keyword] [keyword bit]))
                            (remove (comp nil? first)))
                   ordered)]
    (reduce (fn [mask keyword]
              (if-let [bit (get bits keyword)]
                (bit-or mask (bit-shift-left 1 bit))
                (throw (ex-info "unknown bit keyword"
                                {:keyword keyword :known (vec (remove nil? ordered))}))))
            0
            keywords)))

(defn unbit-mask
  "The keyword set for `mask`, according to the ordered vector that names each
  bit — the inverse of `bit-mask`, for a consumer reading a packed region rather
  than producing one."
  [ordered mask]
  (reduce-kv (fn [keywords bit keyword]
               (if (and keyword (pos? (bit-and (long mask) (bit-shift-left 1 bit))))
                 (conj keywords keyword)
                 keywords))
             #{}
             ordered))

(defn quirk-mask
  "The 31-bit mask for a set of quirk keywords."
  [quirk-set]
  (bit-mask quirks quirk-set))

;; Presets, exactly as `libxmp` assigns them (`QUIRKS_ST3`, `QUIRKS_FT2`,
;; `QUIRKS_IT`). MOD and Soundtracker carry no quirks beyond the Protracker set,
;; which the effects code keys off its own way.
(def st3-quirks
  #{:s3m-loop :vol-down :fine-fx :s3m-retrig :marker :reset-channel})

(def ft2-quirks
  #{})

(def it-quirks
  #{:s3m-loop :fine-fx :vib-in-all :env-fade :it-vol-por :keyoff-fade
    :virtual :filter :reset-channel :ignore-stray-por :s3m-retrig :marker})

(def flow-modes
  "The flow-mode bits, in `libxmp`'s bit order (`FLOW_*` in
  `libxmp/src/common.h`), as a keyword per bit: the pattern-loop, pattern-jump
  and pattern-break behaviour a *loader* chooses from the tracker that wrote the
  file.

  These are file facts rather than playback policy, which is why a parser assigns
  them the way the loader does. `:loop-pattern-reset` decides whether an `E6x`
  loop target survives a pattern change, and the rest decide where a loop returns
  to and whether a jump or a break still happens after one — which is exactly
  what both the scanner's duration and the engine's flow handlers compute, so
  getting them from the format name instead of the file would be a guess.

  Bits 14–27 are unused (upstream's `FLOW_LOOP_TICK_0_JUMP` is commented out) and
  bit 31 stays zero: the kernel stores the mask in a signed 32-bit `:int`."
  [:loop-global-target  ; 0  one loop target for every channel
   :loop-global-count   ; 1  one loop count for every channel
   :loop-end-advances   ; 2  a finished loop advances its target past E6x
   :loop-end-cancels    ; 3  a finished loop cancels the row's other jumps
   :loop-pattern-reset  ; 4  a pattern change resets target and count
   :loop-init-samerow   ; 5  E6x with no E60 sets the target to its own row
   :loop-first-effect   ; 6  only the first E60/E6x in a row counts
   :loop-one-at-a-time  ; 7  E6x starts only if no other channel is looping
   :loop-ignore-target  ; 8  E60 is ignored while a count is running
   :loop-delay-break    ; 9  a loop jump suppresses a later Dxx on the row
   :loop-delay-jump     ; 10 …a later Bxx
   :loop-unset-break    ; 11 a loop jump cancels an earlier Dxx on the row
   :loop-unset-jump     ; 12 …an earlier Bxx
   :loop-shared-break   ; 13 a loop jump overwrites an earlier Dxx's row
   nil                  ; 14
   nil nil nil nil nil nil nil nil nil nil nil nil nil ; 15–27
   :jump-then-break     ; 28 a Bxx jumps, then a Dxx breaks
   :jump-queued         ; 29 a jump queues until the pattern ends
   :jump-no-row-set])   ; 30 a jump does not reset the break row to 0

(defn flow-mode-mask
  "The 31-bit mask for a set of flow-mode keywords."
  [flow-set]
  (bit-mask flow-modes flow-set))

;; The presets our formats actually select, named as `libxmp` names them. Two of
;; them — Octalyser's and Digital Tracker's — are chosen by a *MOD* signature
;; rather than by another format's loader, which is how a `CD61` and an `FA04`
;; get here. Upstream has more (Orpheus, Liquid, ST2, …) for trackers this player
;; does not read. `flow-mode-preset-masks-are-the-upstream-numbers` in
;; `module_test` checks each mask against the number the C macro evaluates to.

(def flow-generic
  "No flow quirks at all (`FLOW_MODE_GENERIC`): what an unidentified or
  ProTracker-era module gets, so every loop is per-channel and no jump is
  delayed."
  #{})

(def flow-st3-301
  "Scream Tracker 3.00/3.01 (`FLOW_MODE_ST3_301`)."
  #{:loop-global-target :loop-global-count :loop-pattern-reset
    :loop-end-advances :loop-init-samerow :jump-no-row-set})

(def flow-st3-321
  "Scream Tracker 3.20 and later (`FLOW_MODE_ST3_321`), the S3M default."
  #{:loop-global-target :loop-global-count :loop-pattern-reset
    :loop-end-advances :loop-delay-break :loop-delay-jump
    :loop-unset-break :loop-unset-jump :jump-no-row-set})

(def flow-octalyser
  "Atari Octalyser (`FLOW_MODE_OCTALYSER`), which one MOD signature names. A loop
  target is global and never reset by another `E60`, a finished loop cancels the
  row's other jumps, and a loop jump suppresses both a later and an earlier
  break or jump on the same row."
  #{:loop-global-target :loop-global-count :loop-ignore-target :loop-end-cancels
    :loop-delay-break :loop-delay-jump :loop-unset-break :loop-unset-jump})

(def flow-dtm-2015
  "Digital Tracker 2.0/2015 (`FLOW_MODE_DTM_2015`), which one MOD signature
  names: a per-track loop with only the first `E60`/`E6x` on a row counting, and
  a loop jump suppressing both a later and an earlier break or jump."
  #{:loop-global-target :loop-global-count :loop-first-effect
    :loop-delay-break :loop-delay-jump :loop-unset-break :loop-unset-jump})

(def flow-it-100
  "Impulse Tracker before 1.04 (`FLOW_MODE_IT_100`): loops were global."
  #{:loop-global-target :loop-global-count :loop-unset-break
    :loop-unset-jump :jump-no-row-set})

(def flow-it-104
  "Impulse Tracker 1.04–1.15 (`FLOW_MODE_IT_104`)."
  #{:loop-unset-break :loop-unset-jump :jump-no-row-set})

(def flow-it-200
  "Impulse Tracker 2.00–2.09 (`FLOW_MODE_IT_200`): a loop jump delays a
  following break, but not a following pattern jump."
  (conj flow-it-104 :loop-delay-break))

(def flow-it-210
  "Impulse Tracker 2.10 and later (`FLOW_MODE_IT_210`), the IT default: IT
  2.10 reintroduced ST3's loop-target advancement."
  (conj flow-it-200 :loop-end-advances))

(def flow-mpt-116
  "ModPlug Tracker 1.16 and early OpenMPT (`FLOW_MODE_MPT_116`), which several
  S3M, XM and IT files announce by fingerprint rather than by version."
  #{:loop-one-at-a-time :loop-delay-break :loop-delay-jump :loop-unset-break
    :loop-unset-jump :jump-no-row-set})

(def flow-orpheus
  "Imago Orpheus (`FLOW_MODE_ORPHEUS`), which writes S3M files whose version
  field says 2.xx. Its pattern jump does not reset a loop target, but every
  other pattern change does."
  #{:loop-pattern-reset :loop-shared-break :loop-unset-break :jump-then-break})

(def event-types
  "The event-reading behaviour a loader selects (`READ_EVENT_*`): how a note and
  effect column are interpreted, and the question the engine asks when a format's
  effect conventions differ. Kept in `libxmp`'s order because the packed header
  stores the index, including `:med`, which is a tracker this player does not
  read."
  [:mod :ft2 :st3 :it :med])

(def pal-c4-rate
  "`C4_PAL_RATE` (8287 Hz): the rate a C-4 period plays at on a PAL Amiga, which
  is what an Amiga tracker's note numbers mean."
  8287)

(def ntsc-c4-rate
  "`C4_NTSC_RATE` (8363 Hz): its NTSC sibling, and what the PC trackers use."
  8363)

(def flags
  "Module-level playback flags, packed into the header's flag word. These are
  the choices a *parser* makes that the engine otherwise cannot see — a period
  range and a frequency table are properties of the *file*, not of the format
  name, so the engine cannot infer them from `:format`."
  [:linear-frequency  ; 0  linear period table (XM/IT) rather than Amiga
   :instrument-mode   ; 1  notes trigger instruments, not bare samples
   :stereo            ; 2  the module declares more than one pan position
   :amiga-mod-range]) ; 3  clamp an Amiga period to the MOD note range

(defn flag-mask
  "The mask for a set of module flag keywords."
  [flag-set]
  (bit-mask flags flag-set))

(def sample-flags
  "Sample flag bits, in `libxmp`'s order (`XMP_SAMPLE_*`)."
  [:16-bit         ; 0  the source was 16-bit
   :loop           ; 1  the sample loops
   :loop-bidir     ; 2  …backwards on alternate passes
   :loop-reverse   ; 3  …starts backwards
   :loop-full      ; 4  play the whole sample before looping
   :sustain-loop   ; 5  a second, key-held loop
   :sustain-bidir  ; 6  …backwards on alternate passes
   :stereo])       ; 7  interleaved stereo: two values per frame

(def envelope-flags
  "Envelope flag bits (`XMP_ENVELOPE_*`)."
  [:on :sustain :loop :filter :sustain-loop :carry])

;; ---------------------------------------------------------------------------
;; Events
;; ---------------------------------------------------------------------------

(def event-fields
  "The eight integers of an event, in `struct xmp_event` order. An event is a
  vector in exactly this order."
  [:note :ins :vol :fxt :fxp :f2t :f2p :flag])

(defn field-index
  "The position of `field` in an ordered field vector (an event's fields, a
  region's fields), or nil. One lookup, so a field is named rather than counted."
  [fields field]
  (first (keep-indexed (fn [index candidate] (when (= field candidate) index))
                       fields)))

(def no-event
  "The empty event: every field zero, which is how `libxmp` spells “nothing
  happens on this row”."
  [0 0 0 0 0 0 0 0])

(defn event
  "Build an event from a (possibly partial) map of `event-fields`. Unlisted
  fields are zero; an unknown field is an error rather than a silently dropped
  value."
  [fields]
  (reduce-kv (fn [event field value]
               (if-let [position (field-index event-fields field)]
                 (assoc event position value)
                 (throw (ex-info "unknown event field"
                                 {:field field :known event-fields}))))
             no-event
             fields))

(defn event? [value]
  (and (vector? value) (= 8 (count value))))

;; ---------------------------------------------------------------------------
;; The module model
;; ---------------------------------------------------------------------------

(def ^:private Event [:tuple :int :int :int :int :int :int :int :int])
(def ^:private Track [:vector Event])
;; clj-kondo sees the ClojureScript branch too, where these schemas have no
;; user: `Module` and the validation that names them are Clojure-only above.
#_{:clj-kondo/ignore [:unused-private-var]}
(def ^:private Pattern
  [:map {:closed true}
   [:rows :int]
   [:tracks [:vector Track]]])

(def ^:private Envelope
  [:map {:closed true}
   [:flags {:optional true} [:set [:enum :on :sustain :loop :filter :sustain-loop :carry]]]
   [:scale {:optional true} :int]
   [:sustain {:optional true} :int]
   [:sustain-end {:optional true} :int]
   [:loop-start {:optional true} :int]
   [:loop-end {:optional true} :int]
   [:points {:optional true} [:vector [:tuple :int :int]]]])

(def ^:private Subinstrument
  [:map {:closed true}
   [:volume :int]
   [:global-volume {:optional true} :int]
   [:pan {:optional true} :int]
   [:transpose {:optional true} :int]
   [:finetune {:optional true} :int]
   [:vibrato-waveform {:optional true} :int]
   [:vibrato-depth {:optional true} :int]
   [:vibrato-rate {:optional true} :int]
   [:vibrato-sweep {:optional true} :int]
   [:random-variation {:optional true} :int]
   [:sample :int]
   [:nna {:optional true} [:enum :cut :continue :off :fade]]
   ;; `:never` is `libxmp`'s reading of a DCT byte outside 0..3: its condition
   ;; matches nothing, so the new-note action still happens and the duplicate
   ;; check never does (`it_note_delay_nna.it` has one).
   [:dct {:optional true} [:enum :off :note :sample :instrument :never]]
   [:dca {:optional true} [:enum :cut :off :fade]]
   [:initial-filter-cutoff {:optional true} :int]
   [:initial-filter-resonance {:optional true} :int]])

#_{:clj-kondo/ignore [:unused-private-var]}
(def ^:private Instrument
  [:map {:closed true}
   [:name {:optional true} :string]
   [:volume :int]
   [:fadeout {:optional true} :int]
   ;; `[subinstrument transpose]` per key — a key names one of *this*
   ;; instrument's subinstruments, not a sample in the module; `255` means the
   ;; key plays nothing (`libxmp`'s `XMP_KEY_*` map walk).
   [:keymap {:optional true} [:vector [:tuple :int :int]]]
   [:subinstruments [:vector Subinstrument]]
   [:volume-envelope {:optional true} Envelope]
   [:pan-envelope {:optional true} Envelope]
   [:frequency-envelope {:optional true} Envelope]])

(defn frame-count
  "How many PCM frames a sample's `:data` holds, whether it is an ordinary
  sequence or the primitive typed array a parser decodes into."
  [data]
  #?(:clj (count data)
     :cljs (if (and (some? data) (some? (.-length data)))
             (.-length data)
             (count data))))

(defn pcm?
  "True for anything the packager can read frames from."
  [value]
  (and (some? value)
       (or (sequential? value)
           #?(:clj (and (.isArray (class value))
                        (= "short" (.getName (.getComponentType (class value)))))
              :cljs (or (array? value) (instance? js/Int16Array value))))))

(defn frame-at
  "One PCM frame, whether `data` is an ordinary sequence or a typed array."
  [data index]
  #?(:clj (long (nth data index))
     :cljs (if (and (some? data) (some? (.-length data)))
             (aget data index)
             (nth data index))))

(def ^:private Pcm
  [:fn {:error/message "a sequence of signed 16-bit PCM frames"} pcm?])

#_{:clj-kondo/ignore [:unused-private-var]}
(def ^:private Sample
  "A sample holds only what the engine reads from a *sample*: its frames, its
  loops and its base rate. Volume, pan, transpose and finetune are the
  *instrument*'s (`Subinstrument`), even for a format with no instrument layer,
  because that is where `libxmp`'s mixer reads them; a format whose sample header
  carries them hands them to `instruments-for-samples`. Nothing is stored twice,
  so a voice cannot apply a finetune twice.

  Every index into a sample — `:length`, the loops, the sustain range — is in
  *frames*, which is the unit the files state them in. A `:stereo` sample's
  `:data` is interleaved, so it holds `channels` times as many values as its
  `:length`, and a voice wanting frame `i` reads `channels` values from
  `(* i channels)`. `channels` says which, and nothing else does."
  [:map {:closed true}
   [:name {:optional true} :string]
   [:length :int]
   [:loop-start {:optional true} :int]
   [:loop-end {:optional true} :int]
   [:sustain-start {:optional true} :int]
   [:sustain-end {:optional true} :int]
   ;; The rate the mixer plays this sample at (`libxmp`'s `c5spd`), which is
   ;; the module's `:c4-rate` as it stood when the sample was read. A format
   ;; with a per-sample speed field (IT's C5Speed) states its own.
   [:c2spd {:optional true} :int]
   [:flags {:optional true} [:set [:enum :16-bit :loop :loop-bidir :loop-reverse
                                   :loop-full :sustain-loop :sustain-bidir :stereo]]]
   [:data Pcm]])

#?(:clj
   (do
     (def Module
       "The normalized module. `:data` of a sample is any `nth`-able sequence of
  signed 16-bit frames — a vector in a test, a `short-array`/`Int16Array` in a
  parser — so a large sample need not be boxed on its way to the pool."
       [:map {:closed true}
        [:format [:enum :mod :flt :st :s3m :xm :it]]
        [:name {:optional true} :string]
        [:type {:optional true} :string]
        [:tracker-version {:optional true} :int]
        [:master-volume {:optional true} :int]
        [:channels :int]
        [:orders [:vector :int]]
        [:channel-defaults {:optional true}
         [:vector [:map {:closed true}
                   [:pan {:optional true} :int]
                   [:volume {:optional true} :int]
                   [:flags {:optional true} [:set [:enum :mute :surround :split]]]]]]
        [:restart {:optional true} :int]
        [:initial-speed {:optional true} :int]
        [:initial-bpm {:optional true} :int]
        [:global-volume {:optional true} :int]
   ;; The maximum `:global-volume` can hold, which is also the unit it is on:
   ;; 64 for the trackers that reserve a byte for it, 128 for Impulse Tracker.
   ;; Both the `Vxx` effect parameter and the mixer's scale are on it, so a
   ;; parser cannot normalize it away without changing the parameters too.
        [:global-volume-base {:optional true} :int]
        [:flags {:optional true}
         [:set [:enum :linear-frequency :instrument-mode :stereo :amiga-mod-range]]]
   ;; Impulse Tracker can carry a MIDI macro table (`IT_MIDI_CONFIG`): sixteen
   ;; `SFx` parameter macros and 128 `Zxx` fixed ones, each a NUL-terminated
   ;; string of at most 31 bytes. A file with the flag set has a table even when
   ;; every entry is empty, and that is *not* the same as no table at all: the
   ;; engine's defaults apply only when `libxmp`'s `m->midi` is NULL (D63).
   ;; `:param` is `SF0`..`SFF` (0..15), `:fixed` is the value `Zxx` carries above
   ;; `0x80` (0..127). The parser writes `nil` for a file without one, so a
   ;; present key is always either a table or `nil` rather than absent.
        [:midi-macros {:optional true}
         [:maybe
          [:map {:closed true}
           [:param [:vector :string]]
           [:fixed [:vector :string]]]]]
        [:quirks {:optional true} [:set [:enum :s3m-loop :env-fade :protracker :rt-once
                                         :st3-bugs :fine-fx :vol-in-all :pitch-in-all
                                         :per-pat :vol-down :uni-slide :it-vol-por
                                         :inv-loop :ins-vol :virtual :filter
                                         :ignore-stray-por :keyoff-fade :vib-half
                                         :vib-in-all :vib-inverse :pre-env :it-old-fx
                                         :s3m-retrig :ft2-env :ft2-bugs :marker :no-bpm
                                         :arpeggio-mem :reset-channel]]]
        [:flow-mode {:optional true}
         [:set [:enum :loop-global-target :loop-global-count :loop-end-advances
                :loop-end-cancels :loop-pattern-reset :loop-init-samerow
                :loop-first-effect :loop-one-at-a-time :loop-ignore-target
                :loop-delay-break :loop-delay-jump :loop-unset-break
                :loop-unset-jump :loop-shared-break :jump-then-break :jump-queued
                :jump-no-row-set]]]
        [:read-event-type {:optional true} [:enum :mod :ft2 :st3 :it :med]]
   ;; The module's pitch base: the rate a C-4 period plays at, which is what an
   ;; Amiga tracker's note numbers mean and what a PC tracker overrides. A
   ;; *loader* fact (D23), like `:flow-mode`, because it follows the tracker
   ;; rather than the format — a ProTracker `M.K.` is PAL and a FastTracker
   ;; `xCHN` is NTSC.
   ;;
   ;; This is what the loader *reports*; what the mixer plays a sample at is the
   ;; sample's own `:c2spd` (see `Sample`), which for a MOD-family file is the
   ;; rate the loader had when the samples were read, before this field was
   ;; adjusted. The two disagree exactly there, and the sample's is the audible
   ;; one.
        [:c4-rate {:optional true} :int]
        [:instruments {:optional true} [:vector Instrument]]
        [:samples {:optional true} [:vector Sample]]
        [:patterns [:vector Pattern]]])

     (defn valid?
       "True when `module` matches the model."
       [module]
       (malli/validate Module module))

     (defn explain
       "A malli explanation of why `module` does not match the model, or nil."
       [module]
       (malli/explain Module module))))

;; ---------------------------------------------------------------------------
;; Order-table helpers
;; ---------------------------------------------------------------------------

(def order-skip
  "S3M/IT “skip this position” marker (libxmp `XMP_MARK_SKIP`)."
  0xfe)

(def order-end
  "S3M/IT “end of sequence” marker (libxmp `XMP_MARK_END`)."
  0xff)

(defn end-order
  "The index one past the last order the player reaches in sequence 0.

  An order table may be longer than what is played: it can end with `0xff`, and
  the module declares a `:length` in some formats. The player stops at the first
  end marker, so the packager records this rather than every consumer re-deriving
  it."
  [module]
  (let [orders (:orders module)]
    (or (first (keep-indexed (fn [index order] (when (= order-end order) index)) orders))
        (count orders))))

(defn played-orders
  "Sequence-0 orders up to the first end marker, skip markers included."
  [module]
  (subvec (vec (:orders module)) 0 (end-order module)))

;; ---------------------------------------------------------------------------
;; Constructors
;; ---------------------------------------------------------------------------

(defn channels
  "How many values of a sample's `:data` sound together: two for the interleaved
  stereo a later Impulse Tracker writes, one otherwise.

  The *only* place the model looks at the `:stereo` flag, so a count and a flag
  cannot disagree."
  [sample]
  (if (contains? (:flags sample) :stereo) 2 1))

(defn sample
  "A sample with the model's defaults filled in. `:data` is the unguarded PCM;
  `:length` is always its frame count, even when a source header disagrees with
  the bytes actually read — so a `:stereo` sample's `:data` is twice that long.
  `:c2spd` is the rate the *mixer* plays this sample at — `libxmp`'s
  `c5spd` — which is not always the module's `:c4-rate`: a loader fills it in
  when a sample is allocated, so a MOD-family file keeps the PAL default even
  where the loader later reports the module as NTSC (a FastTracker `xCHN`
  module; `mod_load.c` adjusts `m->c4rate` at the end of the load). 8363 is the
  default for a format that states no per-sample speed."
  [fields]
  (let [data (or (:data fields) [])
        sample (merge {:name "" :loop-start 0 :loop-end 0
                       :sustain-start 0 :sustain-end 0 :c2spd 8363 :flags #{}}
                      fields
                      {:data data})]
    (assoc sample :length (quot (frame-count data) (channels sample)))))

(defn subinstrument
  [fields]
  (merge {:volume 64 :global-volume 64 :pan -1 :transpose 0 :finetune 0
          :vibrato-waveform 0 :vibrato-depth 0 :vibrato-rate 0 :vibrato-sweep 0
          :random-variation 0 :sample 0 :nna :cut :dct :off :dca :cut
          :initial-filter-cutoff 0 :initial-filter-resonance 0}
         fields))

(defn envelope
  "An envelope. `:sustain`/`:sustain-end` are the range a held note sustains
  over and `:loop-start`/`:loop-end` the loop around it, as `libxmp`'s
  `xmp_envelope` keeps them (`sus`, `sue`, `lps`, `lpe`).

  A format that sustains on one *point* rather than over a range sets
  `:sustain` and leaves `:sustain-end` zero, which is what `libxmp` does with
  `sue` when it never assigns it."
  [fields]
  (merge {:flags #{} :scale 1 :sustain 0 :sustain-end 0
          :loop-start 0 :loop-end 0 :points []}
         fields))

(defn instrument
  "An instrument. A keymap defaults to a one-sample map over every key, which is
  what a sample-playing format effectively has.

  A keymap entry is `[subinstrument transpose]`: the subinstrument *within this
  instrument* the key plays, or `255` for nothing, and a per-key transpose."
  [fields]
  (let [subs (mapv subinstrument (or (:subinstruments fields) [{}]))
        keymap (or (:keymap fields) (mapv (constantly [0 0]) (range 121)))
        ;; A provided envelope is completed too, not just replaced: a parser
        ;; that fills only the points it read still gets the flags and bounds.
        envelopes {:volume-envelope (envelope (:volume-envelope fields))
                   :pan-envelope (envelope (:pan-envelope fields))
                   :frequency-envelope (envelope (:frequency-envelope fields))}]
    (merge {:name "" :volume 64 :fadeout 0}
           fields
           envelopes
           {:keymap keymap :subinstruments subs})))

(defn instruments-for-samples
  "One instrument per sample, for a format with no instrument layer.

  A MOD or S3M has no instruments: sample `i` is instrument `i`, played across
  the whole keyboard. The engine still gets one instrument per sample so it has
  a single shape to read, and the keymap is left at its default — one entry per
  key, all pointing at subinstrument 0 — which is exactly the all-zero
  `XMP_MAX_KEYS` table `libxmp` leaves behind.

  `subinstruments` is one map per sample holding the parameters its *sample
  header* carried (`:volume`, `:finetune`, `:transpose`), because a format with
  no instrument layer keeps them there and the engine reads them from the
  instrument. A zero-length sample still gets an instrument; it just has no
  subinstrument, which is how `libxmp` marks a sample that cannot sound
  (`xxi->nsm = 0`)."
  [samples subinstruments]
  (mapv (fn [index sample subinstrument]
          (instrument
           {:subinstruments (if (pos? (long (:length sample)))
                              [(assoc subinstrument :sample index)]
                              [])}))
        (range)
        samples
        subinstruments))

(defn- rows-of
  "Pad or truncate `track` to exactly `rows` events."
  [rows track]
  (let [track (vec track)]
    (into (subvec track 0 (min rows (count track)))
          (repeat (max 0 (- rows (count track))) no-event))))

(defn pattern
  "A pattern from `:rows`, `:channels`, and either `:tracks` or `:events`
  (row-major events, one per row per channel).

  The result has exactly `:channels` tracks and every track has exactly `:rows`
  events, whatever the source left short: the packager and the kernel both index
  a track by the pattern's row count, so the model is where that is made true."
  [fields]
  (let [rows (int (:rows fields))
        channels (int (or (:channels fields)
                          (if (contains? fields :tracks)
                            (count (:tracks fields))
                            (count (:events fields)))))
        raw (if (contains? fields :events)
              (let [events (vec (:events fields))]
                (mapv (fn [channel]
                        (mapv (fn [row] (get events (+ (* row channels) channel) no-event))
                              (range rows)))
                      (range channels)))
              (vec (:tracks fields)))
        raw (into (subvec raw 0 (min channels (count raw)))
                  (repeat (max 0 (- channels (count raw))) []))]
    {:rows rows
     :tracks (mapv (fn [track] (rows-of rows track)) raw)}))

(defn module
  "A module with the model's defaults filled in and every pattern normalized to
  `:channels` tracks. The parser supplies the format-specific parts; this only
  fills what is common to all of them."
  [fields]
  (let [channels (int (:channels fields))
        defaults (vec (:channel-defaults fields))]
    (merge {:name "" :type "" :tracker-version 0 :master-volume 48
            :restart 0 :initial-speed 6 :initial-bpm 125
            :global-volume 64 :global-volume-base 64
            :flags #{} :quirks #{} :flow-mode flow-generic
            :read-event-type :mod :c4-rate pal-c4-rate
            :instruments [] :samples []}
           fields
           {:orders (vec (:orders fields))
            :channels channels
            ;; Every channel has a default pan/volume so the packager never has
            ;; to grow the region to fit an undeclared channel.
            :channel-defaults (mapv (fn [channel]
                                      (merge {:pan 0x80 :volume 64 :flags #{}}
                                             (get defaults channel)))
                                    (range channels))
            :instruments (mapv instrument (:instruments fields))
            :samples (mapv sample (:samples fields))
            :patterns (mapv (fn [p]
                              (pattern (assoc p :channels channels)))
                            (:patterns fields))})))

;; ---------------------------------------------------------------------------
;; Derived facts
;; ---------------------------------------------------------------------------

(defn pattern-event
  "The event at `(pattern, channel, row)`."
  [pattern channel row]
  (get-in pattern [:tracks channel row] no-event))

(defn channel-count
  "The number of channels a module actually uses: its declared width, or the
  widest pattern, whichever is larger."
  [module]
  (reduce max (int (:channels module))
          (map (comp count :tracks) (:patterns module))))

