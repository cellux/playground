(ns omkamra.xmp.pack
  "The flat typed regions a parsed module becomes.

  A `omkamra.xmp.module` map is convenient to build and to test, but the playback
  kernel is a compiled `omkamra.dsp` process and reads *external typed data
  buffers* (Ext 1): named, host-uploaded, element-indexed regions. This namespace
  is the one place that knows the byte-free layout of those regions — the field
  order, the strides, the offsets — so the kernel and the transport that uploads
  it never disagree about a number.

  Every region but the PCM pool is `:i32`; the pool is `:i16`. Integers are exact
  and address everything (a sample's offset, a track's offset, an envelope's point
  offset); the PCM pool is the only region whose *contents* are sample data.

  Two layout choices are worth stating because everything else follows from them:

  * **Tracks are shared.** Identical tracks across patterns are stored once, and a
    pattern is `[row-count, track-offset…]`. That is `libxmp`'s `xxt`/`xxp`
    split, and it matters for a module that repeats a pattern.
  * **The PCM pool carries guard frames.** Each sample's frames are surrounded by
    frames copied from its own first and last frame
    (`omkamra.xmp.pack/guard-frames`, following `libxmp/src/loaders/sample.c`), so
    a resampler may read one frame before the start or after the end without a
    branch and without hearing the neighbouring sample.

  `pack` returns `{:regions {name array} :types {name type} :meta {…}}`. The
  `:regions` keys are the names the kernel declares in its `:process {:data …}`
  descriptor; `:meta` is the derived arithmetic a host or a scanner needs but the
  regions already encode."
  (:require [omkamra.dsp.layout :as layout]
            [omkamra.xmp.module :as module]
            [omkamra.xmp.state :as state]))

;; ---------------------------------------------------------------------------
;; Layout
;; ---------------------------------------------------------------------------

(def guard-frames
  "Frames copied from a sample's first frame (before it) and last frame (after
  it) in the PCM pool.

  `libxmp` reserves four *bytes* before a sample and `extralen` (four, doubled
  for 16-bit) after it. Our pool is one element type, so four *frames* on each
  side is the same guarantee stated once: a linear or higher-order interpolator
  reads at most a couple of frames past a boundary, and four never reaches the
  next sample."
  4)

(def format-ids
  "The header's format id per `omkamra.xmp.module/formats`."
  [:mod :flt :st :s3m :xm :it])

(def header-fields
  "The header region's field order, from `omkamra.xmp.state/header-layout`.
  `:version` is the layout's own version, so a kernel can refuse a region it does
  not understand rather than misread it."
  (state/fields state/header-layout))

(def header-version
  "The layout version, bumped whenever a region's shape changes: 2 added
  `:tracker-version` and `:master-volume`, 3 narrowed the sample region to what
  the engine reads from a sample (volume, pan, transpose and finetune moved to
  the subinstrument), 4 added `:global-volume-base` and the envelope's
  `:sustain-end`, 5 added `:flow-mode` and `:read-event-type`, 6 added
  `:c4-rate` — and 7 removed it again: the rate the mixer plays a sample at is
  the sample's own `:c2spd` (a loader fills it in per sample, so a MOD-family
  file keeps PAL where the module reports NTSC), and the header's copy was never
  the one the engine used. 8 added `:has-midi-macros` and the `:midi-macros`
  region (the IT macro table, D63). 9 made the instrument's
  `:subinstrument-offset` and a pattern's track offsets *record indices* rather
  than element offsets (`§3.9`): the kernel reads a subinstrument or an event
  by `data-field`, with no `(* n 16)` or `(* n 8)` in between, so the region's
  element layout is the `omkamra.xmp.state` shape's alone."
  9)

(def ^:private header-index
  ;; Through the shared shape, not the vector's position: a field the kernel
  ;; reads by name is written at the offset the same shape names.
  (into {} (map (fn [field] [field (layout/field-index state/header-layout field)]))
        header-fields))

(def header-size (count header-fields))

(def pattern-fields
  "One pattern header: the row count, then one track offset per channel."
  [:rows :tracks])

(def track-event-size
  "Integers per packed event, the length of `omkamra.xmp.state/event-layout`.
  Its fields are `omkamra.xmp.module/event-fields` in the same order; a test pins
  the two together."
  (count (state/fields state/event-layout)))

(def channel-size 4)

(def channel-fields
  "One channel's defaults, from `omkamra.xmp.state/channel-layout`."
  (state/fields state/channel-layout))

(def instrument-size 16)

(def instrument-fields
  "One instrument header, from `omkamra.xmp.state/instrument-layout`. The three
  envelopes are contiguous, so `:envelope-offset` names the volume envelope and
  `+1`/`+2` are pan/frequency."
  (state/fields state/instrument-layout))

(def subinstrument-size 16)

(def subinstrument-fields
  (state/fields state/subinstrument-layout))

(def envelope-size 8)

(def envelope-fields
  "One envelope header, from `omkamra.xmp.state/envelope-layout`;
  `:points-offset` indexes `:envelope-points` (-1 for an empty envelope)."
  (state/fields state/envelope-layout))

(def sample-fields
  "One sample header. `:pcm-offset` is a *value* index into `:pcm`, pointing at
  the sample's first real value, so the leading guard frames are at
  `offset - guard-frames`.

  `:length` and the loop and sustain bounds stay in *frames*, as the model and
  the files state them. A kernel reading a `:stereo` sample multiplies a frame
  index by two to reach the pool — `libxmp`'s mixer does exactly that
  (`ld->start <<= 1`) — so the pool counts values while a sample's own header
  counts frames.

  Only what the engine reads from a *sample* is here: volume, pan, transpose and
  finetune are the instrument's (`subinstrument-fields`), because that is where
  `libxmp`'s mixer reads them."
  (state/fields state/sample-layout))

(def sample-size (count sample-fields))

(defn field-index
  "The index of `field` in a field vector, or nil.

  A packer writes by the name and position `omkamra.xmp.state` gives a field, so
  this is the `omkamra.dsp.layout` shape read through the vector it names."
  [fields field]
  (first (keep-indexed (fn [index candidate] (when (= field candidate) index)) fields)))

;; ---------------------------------------------------------------------------
;; MIDI macros (the IT table a `Zxx`/`SFx` runs)
;; ---------------------------------------------------------------------------
;;
;; `libxmp` walks a macro one character at a time and turns each into a nibble:
;; a hex digit is a literal nibble, a handful of letters are *live* values
;; computed from the channel, and everything else is skipped. Doing that scan in
;; the kernel would be a character dispatch in the DSP language; instead the
;; packer expands a macro into the nibble stream once, as integer tokens, and
;; the kernel walks those. A live token still emits two nibbles — its high nibble
;; then its low one — because that is exactly the C's `midi_stream.buffer`, so a
;; live value and a following hex digit can combine into one MIDI byte.

(def midi-macro-size
  "Bytes per macro field. `load_it_midi_config` reads 32 and forces the last to
  NUL, so a macro is at most 31 characters and at most 31 tokens."
  32)

(def midi-param-count 16)
(def midi-fixed-count 128)
(def midi-macro-count (+ midi-param-count midi-fixed-count))

(def midi-live-base
  "Token codes at or above this are live values; below it a token *is* a nibble."
  16)

(def midi-macro-end
  "The token that ends a macro entry. It is -1 because 0 is a literal nibble 0."
  -1)

(def midi-live-tokens
  "The live value each letter stands for, in the order the kernel tests them.
  `:zero` is `a`/`b`/`p`/`s` (one byte of 0) and `:nibble-zero` is `c` (one
  nibble of 0, with no second byte)."
  {:z 0 :n 1 :h 2 :o 3 :m 4 :v 5 :u 6 :x 7 :y 8 :zero 9 :nibble-zero 10})

(def ^:private midi-hex
  {\0 0 \1 1 \2 2 \3 3 \4 4 \5 5 \6 6 \7 7 \8 8 \9 9
   \A 10 \B 11 \C 12 \D 13 \E 14 \F 15})

(def ^:private midi-live-letters
  ;; Lowercase `d`, `e` and `f` are deliberately absent: `midi_nibble` only
  ;; accepts uppercase hex, so those fall through and are skipped.
  {\z :z \n :n \h :h \o :o \m :m \v :v \u :u \x :x \y :y
   \a :zero \b :zero \p :zero \s :zero
   \c :nibble-zero})

(defn- midi-token-of
  "The token a macro byte becomes, or nil for a byte `midi_nibble` skips."
  [ch]
  (or (get midi-hex ch)
      (when-let [live (get midi-live-letters ch)]
        (+ midi-live-base (get midi-live-tokens live)))))

(defn midi-macro-tokens
  "A macro string as the token stream the kernel walks. Public so the kernel
  test can bind its live-token numbering back to `midi-live-tokens`."
  [text]
  (into [] (keep midi-token-of) text))

(defn- write-midi-macros!
  [^ints region midi-macros]
  (dotimes [index (* midi-macro-size midi-macro-count)]
    (aset region index (int midi-macro-end)))
  (when midi-macros
    (let [macros (into [] cat [(:param midi-macros) (:fixed midi-macros)])]
      (dotimes [index (count macros)]
        (let [base (* index midi-macro-size)
              tokens (midi-macro-tokens (nth macros index))]
          (dotimes [position (count tokens)]
            (aset region (+ base position) (int (nth tokens position))))))))
  region)

;; ---------------------------------------------------------------------------
;; Small encoders
;; ---------------------------------------------------------------------------

(def ^:private nna-codes {:cut 0 :continue 1 :off 2 :fade 3})
(def ^:private dct-codes
  "`libxmp`'s duplicate-check bytes. `:never` is not one of its four constants:
  the loader stores an out-of-range byte as it is and the player's comparisons
  simply fail, so the four is preserved (`it_note_delay_nna.it` carries one)."
  {:off 0 :note 1 :sample 2 :instrument 3 :never 4})
(def ^:private dca-codes {:cut 0 :off 2 :fade 3})

(defn- code
  [codes keyword value]
  (or (get codes value)
      (throw (ex-info "unknown code" {:kind keyword :value value
                                      :known (vec (keys codes))}))))

;; ---------------------------------------------------------------------------
;; Region storage
;; ---------------------------------------------------------------------------

(defn- int32-region [length]
  #?(:clj (int-array length) :cljs (js/Int32Array. length)))

(defn- int16-region [length]
  #?(:clj (short-array length) :cljs (js/Int16Array. length)))

(defn- float32-region [length]
  #?(:clj (float-array length) :cljs (js/Float32Array. length)))

(defn- region-length
  "The length of any region-backed value: an ordinary sequence or a typed array."
  [value]
  #?(:clj (count value)
     :cljs (if (some? (.-length value)) (.-length value) (count value))))

;; ---------------------------------------------------------------------------
;; Plans
;; ---------------------------------------------------------------------------

(defn- track-plan
  "Assign every distinct track an integer offset into the shared track region,
  in first-encounter order. Returns `{:tracks [track…] :offsets {track offset}
  :events n :ints n}`."
  [patterns]
  (reduce (fn [plan pattern]
            (reduce (fn [plan track]
                      (if (contains? (:offsets plan) track)
                        plan
                        ;; `offset` is a *record* index: track event `row` lives
                        ;; at `offset + row` in the event region, and the kernel
                        ;; reads its fields by name (`§3.9`). `:ints` is still
                        ;; the region's length in elements.
                        (let [offset (:events plan)]
                          (-> plan
                              (update :tracks conj track)
                              (assoc-in [:offsets track] offset)
                              (update :events + (count track))
                              (update :ints + (* track-event-size (count track)))))))
                    plan
                    (:tracks pattern)))
          {:tracks [] :offsets {} :events 0 :ints 0}
          patterns))

(defn- envelope-point-count
  [envelope]
  (count (:points envelope)))

(defn- plan-instruments
  "Sizes for the instrument-derived regions: how many keymap entries,
  subinstruments and envelope points every instrument contributes."
  [instruments]
  (reduce-kv
   (fn [plan _ instrument]
     (update plan :points + (reduce + 0 (map envelope-point-count
                                             [(:volume-envelope instrument)
                                              (:pan-envelope instrument)
                                              (:frequency-envelope instrument)]))))
   {:points 0}
   instruments))

(defn- plan-pcm
  "The pool offset of every sample's first real value, and the pool's total
  length in values.

  The pool counts *values*: a stereo sample's data holds two per frame, and the
  pool is that data, so a sample's span is its data's length and not its
  `:length`. A sample with no data takes no room, and its offset is the pool
  cursor."
  [samples]
  (reduce (fn [{:keys [values offsets] :as plan} [index sample]]
            (let [count (long (module/frame-count (:data sample)))]
              (if (zero? count)
                (assoc plan :offsets (assoc offsets index values))
                (let [offset (+ values guard-frames)
                      padded (+ count (* 2 guard-frames))]
                  {:values (+ values padded)
                   :offsets (assoc offsets index offset)}))))
          {:values 0 :offsets {}}
          (map-indexed vector samples)))

;; ---------------------------------------------------------------------------
;; Packing
;; ---------------------------------------------------------------------------

(defn- write-header!
  [^ints region module]
  (let [set-field! (fn [field value] (aset region (header-index field) (int value)))]
    (set-field! :format (field-index format-ids (:format module)))
    (set-field! :quirks (module/quirk-mask (:quirks module)))
    (set-field! :flow-mode (module/flow-mode-mask (:flow-mode module)))
    (set-field! :read-event-type (field-index module/event-types (:read-event-type module)))
    (set-field! :flags (module/flag-mask (:flags module)))
    (set-field! :initial-speed (:initial-speed module))
    (set-field! :initial-bpm (:initial-bpm module))
    (set-field! :global-volume (:global-volume module))
    (set-field! :global-volume-base (:global-volume-base module))
    (set-field! :channels (:channels module))
    (set-field! :order-length (count (:orders module)))
    (set-field! :end-order (module/end-order module))
    (set-field! :restart (:restart module))
    (set-field! :pattern-count (count (:patterns module)))
    (set-field! :track-count (:track-count module))
    (set-field! :instrument-count (count (:instruments module)))
    (set-field! :sample-count (count (:samples module)))
    (set-field! :pcm-frames (:pcm-frames module))
    (set-field! :tracker-version (:tracker-version module))
    (set-field! :master-volume (:master-volume module))
    (set-field! :has-midi-macros (if (:midi-macros module) 1 0))
    (set-field! :version header-version))
  region)

(defn- write-tracks!
  [^ints region track-plan]
  (loop [tracks (:tracks track-plan)
         cursor 0]
    (if-let [track (first tracks)]
      (let [next-cursor (reduce (fn [cursor event]
                                  (reduce-kv (fn [cursor _ value]
                                               (aset region (int cursor) (int value))
                                               (inc cursor))
                                             cursor event))
                                cursor track)]
        (recur (next tracks) (long next-cursor)))
      region)))

(defn- write-patterns!
  [^ints region patterns track-plan channels]
  (let [stride (inc (int channels))]
    (loop [index 0 patterns patterns]
      (if-let [pattern (first patterns)]
        (let [base (* index stride)]
          (aset region base (int (:rows pattern)))
          (dotimes [channel (int channels)]
            (let [track (get (:tracks pattern) channel)]
              (aset region (+ base 1 channel)
                    (int (get (:offsets track-plan) track 0)))))
          (recur (inc index) (next patterns)))
        region))))

(defn- write-channels!
  [^ints region channel-defaults]
  (dotimes [index (count channel-defaults)]
    (let [default (nth channel-defaults index)
          base (* index channel-size)]
      (aset region (+ base (field-index channel-fields :pan)) (int (:pan default)))
      (aset region (+ base (field-index channel-fields :volume)) (int (:volume default)))
      (aset region (+ base (field-index channel-fields :flags))
            (int (module/bit-mask [:mute :surround :split] (:flags default))))
      (aset region (+ base (field-index channel-fields :reserved)) 0)))
  region)

(defn- write-envelope!
  [^ints region ^ints points-region envelope envelope-index points-cursor]
  (let [base (* envelope-index envelope-size)
        points-offset (if (empty? (:points envelope)) -1 points-cursor)]
    (aset region (+ base (field-index envelope-fields :flags))
          (int (module/bit-mask module/envelope-flags (:flags envelope))))
    (aset region (+ base (field-index envelope-fields :point-count))
          (int (count (:points envelope))))
    (aset region (+ base (field-index envelope-fields :scale)) (int (:scale envelope)))
    (aset region (+ base (field-index envelope-fields :sustain))
          (int (:sustain envelope)))
    (aset region (+ base (field-index envelope-fields :sustain-end))
          (int (:sustain-end envelope)))
    (aset region (+ base (field-index envelope-fields :loop-start))
          (int (:loop-start envelope)))
    (aset region (+ base (field-index envelope-fields :loop-end))
          (int (:loop-end envelope)))
    (aset region (+ base (field-index envelope-fields :points-offset)) (int points-offset))
    (loop [points (:points envelope)
           cursor points-cursor]
      (if-let [[x y] (first points)]
        (do (aset points-region cursor (int x))
            (aset points-region (inc cursor) (int y))
            (recur (next points) (+ cursor 2)))
        cursor))))

(defn- write-instruments!
  [^ints instruments-region ^ints keymaps-region ^ints subinstruments-region
   ^ints envelopes-region ^ints envelope-points-region instruments]
  (loop [index 0
         instruments instruments
         keymap-cursor 0
         sub-cursor 0
         envelope-index 0
         points-cursor 0]
    (if-let [instrument (first instruments)]
      (let [base (* index instrument-size)
            keymap (vec (:keymap instrument))
            subs (vec (:subinstruments instrument))]
        (aset instruments-region (+ base (field-index instrument-fields :volume))
              (int (:volume instrument)))
        (aset instruments-region (+ base (field-index instrument-fields :fadeout))
              (int (:fadeout instrument)))
        (aset instruments-region (+ base (field-index instrument-fields
                                                      :subinstrument-count))
              (int (count subs)))
        ;; A *record* index (`§3.9`): the kernel reads
        ;; `(data-field :subinstruments offset :sample)` and the stride is the
        ;; `omkamra.xmp.state/subinstrument-layout` shape's.
        (aset instruments-region (+ base (field-index instrument-fields
                                                      :subinstrument-offset))
              (int sub-cursor))
        (aset instruments-region (+ base (field-index instrument-fields :keymap-offset))
              (int keymap-cursor))
        (aset instruments-region (+ base (field-index instrument-fields :keymap-length))
              (int (count keymap)))
        (aset instruments-region (+ base (field-index instrument-fields :envelope-offset))
              (int envelope-index))
        ;; Keymap: `[subinstrument transpose]` per key.
        (loop [keys keymap
               cursor keymap-cursor]
          (if-let [[subinstrument transpose] (first keys)]
            (do (aset keymaps-region cursor (int subinstrument))
                (aset keymaps-region (inc cursor) (int transpose))
                (recur (next keys) (+ cursor 2)))
            nil))
        ;; Subinstruments.
        (dotimes [sub-index (count subs)]
          (let [sub (nth subs sub-index)
                sub-base (* (+ (long sub-cursor) (long sub-index)) subinstrument-size)]
            (aset subinstruments-region (+ sub-base (field-index subinstrument-fields
                                                                 :volume))
                  (int (:volume sub)))
            (aset subinstruments-region (+ sub-base (field-index subinstrument-fields
                                                                 :global-volume))
                  (int (:global-volume sub)))
            (aset subinstruments-region (+ sub-base (field-index subinstrument-fields
                                                                 :pan))
                  (int (:pan sub)))
            (aset subinstruments-region (+ sub-base (field-index subinstrument-fields
                                                                 :transpose))
                  (int (:transpose sub)))
            (aset subinstruments-region (+ sub-base (field-index subinstrument-fields
                                                                 :finetune))
                  (int (:finetune sub)))
            (aset subinstruments-region (+ sub-base (field-index subinstrument-fields
                                                                 :vibrato-waveform))
                  (int (:vibrato-waveform sub)))
            (aset subinstruments-region (+ sub-base (field-index subinstrument-fields
                                                                 :vibrato-depth))
                  (int (:vibrato-depth sub)))
            (aset subinstruments-region (+ sub-base (field-index subinstrument-fields
                                                                 :vibrato-rate))
                  (int (:vibrato-rate sub)))
            (aset subinstruments-region (+ sub-base (field-index subinstrument-fields
                                                                 :vibrato-sweep))
                  (int (:vibrato-sweep sub)))
            (aset subinstruments-region (+ sub-base (field-index subinstrument-fields
                                                                 :random-variation))
                  (int (:random-variation sub)))
            (aset subinstruments-region (+ sub-base (field-index subinstrument-fields
                                                                 :sample))
                  (int (:sample sub)))
            (aset subinstruments-region (+ sub-base (field-index subinstrument-fields
                                                                 :nna))
                  (int (code nna-codes :nna (:nna sub))))
            (aset subinstruments-region (+ sub-base (field-index subinstrument-fields
                                                                 :dct))
                  (int (code dct-codes :dct (:dct sub))))
            (aset subinstruments-region (+ sub-base (field-index subinstrument-fields
                                                                 :dca))
                  (int (code dca-codes :dca (:dca sub))))
            (aset subinstruments-region (+ sub-base (field-index subinstrument-fields
                                                                 :initial-filter-cutoff))
                  (int (:initial-filter-cutoff sub)))
            (aset subinstruments-region (+ sub-base (field-index subinstrument-fields
                                                                 :initial-filter-resonance))
                  (int (:initial-filter-resonance sub)))))
        ;; Envelopes: volume, pan, frequency, contiguous.
        ;; `(long ...)`: a bare call is an `Object` to the compiler, and a boxed
        ;; cursor in the `recur` below allocates one per envelope per instrument.
        (let [points-cursor
              (long (write-envelope! envelopes-region envelope-points-region
                                     (:volume-envelope instrument) envelope-index
                                     points-cursor))
              envelope-index (long (inc envelope-index))
              points-cursor
              (long (write-envelope! envelopes-region envelope-points-region
                                     (:pan-envelope instrument) envelope-index
                                     points-cursor))
              envelope-index (long (inc envelope-index))
              points-cursor
              (long (write-envelope! envelopes-region envelope-points-region
                                     (:frequency-envelope instrument) envelope-index
                                     points-cursor))
              envelope-index (long (inc envelope-index))]
          (recur (inc index)
                 (next instruments)
                 (+ (long keymap-cursor) (* 2 (count keymap)))
                 (+ (long sub-cursor) (count subs))
                 envelope-index
                 points-cursor)))
      instruments-region)))

(defn- write-samples!
  [^ints samples-region ^shorts pcm-region samples offsets]
  (loop [index 0 samples samples]
    (if-let [sample (first samples)]
      (let [base (* index sample-size)
            offset (long (get offsets index))
            length (long (:length sample))]
        (aset samples-region (+ base (field-index sample-fields :pcm-offset))
              (int offset))
        (aset samples-region (+ base (field-index sample-fields :length)) (int length))
        (aset samples-region (+ base (field-index sample-fields :loop-start))
              (int (:loop-start sample)))
        (aset samples-region (+ base (field-index sample-fields :loop-end))
              (int (:loop-end sample)))
        (aset samples-region (+ base (field-index sample-fields :sustain-start))
              (int (:sustain-start sample)))
        (aset samples-region (+ base (field-index sample-fields :sustain-end))
              (int (:sustain-end sample)))
        (aset samples-region (+ base (field-index sample-fields :c2spd))
              (int (:c2spd sample)))
        (aset samples-region (+ base (field-index sample-fields :flags))
              (int (module/bit-mask module/sample-flags (:flags sample))))
        (recur (inc index) (next samples)))
      nil))
  ;; The pool, with each sample's guard frames. Done in its own pass so the
  ;; header pass above never interleaves with it.
  ;; Copied *value* by value, because that is what the pool holds: a stereo
  ;; sample contributes twice as many as its `:length`.
  (dotimes [index (count samples)]
    (let [sample (nth samples index)
          data (:data sample)
          count (long (module/frame-count data))]
      (when (pos? count)
        (let [offset (long (get offsets index))
              first-value (short (module/frame-at data 0))
              last-value (short (module/frame-at data (dec count)))]
          (dotimes [step guard-frames]
            (aset pcm-region (int (+ (- offset guard-frames) step)) first-value))
          (dotimes [value count]
            (aset pcm-region (int (+ offset value)) (short (module/frame-at data value))))
          (dotimes [step guard-frames]
            (aset pcm-region (int (+ offset count step)) last-value))))))
  pcm-region)

(defn pack
  "Pack a normalized module into its flat typed regions.

  Returns `{:regions {name array} :types {name :i32|:i16} :meta {…}}`. The region
  names are the `:process {:data …}` names the kernel declares."
  [module]
  (let [channels (int (:channels module))
        patterns (vec (:patterns module))
        instruments (vec (:instruments module))
        samples (vec (:samples module))
        channel-defaults (vec (:channel-defaults module))
        tracks (track-plan patterns)
        instrument-plan (plan-instruments instruments)
        pcm-plan (plan-pcm samples)
        tracks-per-channel (inc channels)
        ;; The instrument-derived regions are built together, because one pass
        ;; writes all five by cursor. They are named before the map so each one
        ;; can be put in it.
        instruments-region (int32-region (* (count instruments) instrument-size))
        keymaps-region (int32-region (* 2 (reduce + 0 (map (comp count :keymap)
                                                           instruments))))
        subinstruments-region (int32-region (* subinstrument-size
                                               (reduce + 0 (map (comp count :subinstruments)
                                                                instruments))))
        envelopes-region (int32-region (* 3 (count instruments) envelope-size))
        envelope-points-region (int32-region (* 2 (:points instrument-plan)))
        _ (write-instruments! instruments-region keymaps-region subinstruments-region
                              envelopes-region envelope-points-region instruments)
        regions
        {:header (write-header! (int32-region header-size)
                                (assoc module
                                       :track-count (count (:tracks tracks))
                                       :pcm-frames (:values pcm-plan)))
         :orders (let [^ints region (int32-region (count (:orders module)))]
                   (dotimes [index (count (:orders module))]
                     (aset region index (int (nth (:orders module) index))))
                   region)
         :patterns (write-patterns! (int32-region (* (count patterns) tracks-per-channel))
                                    patterns tracks channels)
         :tracks (write-tracks! (int32-region (:ints tracks)) tracks)
         :channels (write-channels! (int32-region (* (count channel-defaults)
                                                     channel-size))
                                    channel-defaults)
         :instruments instruments-region
         :keymaps keymaps-region
         :subinstruments subinstruments-region
         :envelopes envelopes-region
         :envelope-points envelope-points-region
         :samples (int32-region (* (count samples) sample-size))
         :pcm (int16-region (long (:values pcm-plan)))
         :midi-macros (write-midi-macros!
                       (int32-region (* midi-macro-size midi-macro-count))
                       (:midi-macros module))}
        _ (write-samples! (:samples regions) (:pcm regions) samples (:offsets pcm-plan))]
    {:regions regions
     :types {:header :i32 :orders :i32 :patterns :i32 :tracks :i32 :channels :i32
             :instruments :i32 :keymaps :i32 :subinstruments :i32 :envelopes :i32
             :envelope-points :i32 :samples :i32 :pcm :i16 :midi-macros :i32}
     :meta {:format (:format module)
            :channels channels
            :order-length (count (:orders module))
            :end-order (module/end-order module)
            :pattern-count (count patterns)
            :track-count (count (:tracks tracks))
            :instrument-count (count instruments)
            :sample-count (count samples)
            :pcm-frames (:values pcm-plan)
            :lengths (into {}
                           (map (fn [[name region]] [name (region-length region)]))
                           regions)}}))

;; ---------------------------------------------------------------------------
;; Reading a packed region back
;; ---------------------------------------------------------------------------
;;
;; A packed region is meant to be uploaded and read by a compiled kernel, but two
;; other readers want the same offsets: the pre-scanner (`omkamra.xmp.scan`), which
;; walks the order table and needs each pattern's rows, and a test proving the
;; layout. Both go through these accessors rather than spelling `base + 1 + chn`
;; themselves, so a layout change is one change.

;; A region is read through `aget`, and `aget` only takes its fast path when the
;; array's type is known at *compile* time. Unhinted — and `nth` on arrays is the
;; same — it becomes `clojure.lang.RT`'s reflective accessor: `Array/get` per
;; element, and a boxed value per element to allocate and collect. A scan reads a
;; whole module through this function, so telling the packer's two region types
;; apart once here is most of the difference between a scan that costs seconds
;; and one that costs milliseconds (see the DIARY).
#?(:clj (def ^:private int-region-class (class (int-array 0))))
#?(:clj (def ^:private short-region-class (class (short-array 0))))

(defn- region-value
  "One element of a packed region."
  [region index]
  #?(:clj (let [index (int index)]
            (cond
              (instance? int-region-class region)
              (let [^ints region region] (aget region index))

              (instance? short-region-class region)
              (let [^shorts region region] (aget region index))

              :else (nth region index)))
     :cljs (aget region index)))

(defn header
  "The packed header as a map of `header-fields` keywords."
  [packed]
  (let [region (get-in packed [:regions :header])]
    (into {} (map (fn [field] [field (region-value region (header-index field))]))
          header-fields)))

(defn order
  "Order-table entry `index` (a pattern number, or `module/order-skip` /
  `module/order-end`)."
  [packed index]
  (region-value (get-in packed [:regions :orders]) index))

(defn- pattern-stride
  [packed]
  (inc (long (:channels (:meta packed)))))

(defn pattern
  "Pattern `index` as `{:rows n :track-offsets [int…]}` — one track *record
  index* per channel (`§3.9`)."
  [packed index]
  (let [stride (pattern-stride packed)
        region (get-in packed [:regions :patterns])
        base (* (long index) stride)
        channels (dec stride)]
    {:rows (region-value region base)
     :track-offsets (mapv (fn [channel] (region-value region (+ base 1 channel)))
                          (range channels))}))

(defn event
  "The 8-integer event at `(pattern, channel, row)`."
  [packed pattern-index channel row]
  (let [track (long (nth (:track-offsets (pattern packed pattern-index)) channel))
        region (get-in packed [:regions :tracks])
        base (* (+ track (long row)) track-event-size)]
    (mapv (fn [field] (region-value region (+ base field))) (range track-event-size))))

(defn event-field
  "One field of an event, named by `omkamra.xmp.module/event-fields`."
  [packed pattern-index channel row field]
  (nth (event packed pattern-index channel row) (field-index module/event-fields field)))

(defn channel
  "Channel `index` as `{:pan … :volume … :flags mask}`."
  [packed index]
  (let [region (get-in packed [:regions :channels])
        base (* (long index) channel-size)]
    {:pan (region-value region (+ base (field-index channel-fields :pan)))
     :volume (region-value region (+ base (field-index channel-fields :volume)))
     :flags (region-value region (+ base (field-index channel-fields :flags)))}))

(defn sample
  "Sample header `index` as a map of `sample-fields` keywords."
  [packed index]
  (let [region (get-in packed [:regions :samples])
        base (* (long index) sample-size)]
    (into {} (map (fn [field]
                    [field (region-value region (+ base (field-index sample-fields field)))]))
          sample-fields)))

(defn pcm-frame
  "One frame of the PCM pool, by absolute frame index."
  [packed index]
  (region-value (get-in packed [:regions :pcm]) index))

(defn instrument
  "Instrument header `index` as a map of `instrument-fields` keywords."
  [packed index]
  (let [region (get-in packed [:regions :instruments])
        base (* (long index) instrument-size)]
    (into {} (map (fn [field]
                    [field (region-value region
                                         (+ base (field-index instrument-fields field)))]))
          instrument-fields)))

(defn subinstrument
  "Subinstrument `sub-index` of instrument `index`, as a map of
  `subinstrument-fields` keywords."
  [packed index sub-index]
  (let [instrument (instrument packed index)
        region (get-in packed [:regions :subinstruments])
        base (* (+ (long (:subinstrument-offset instrument)) (long sub-index))
                subinstrument-size)]
    (into {} (map (fn [field]
                    [field (region-value region
                                         (+ base (field-index subinstrument-fields field)))]))
          subinstrument-fields)))

(defn envelope
  "Envelope `channel` (0 volume, 1 pan, 2 frequency) of instrument `index`."
  [packed index channel]
  (let [instrument (instrument packed index)
        region (get-in packed [:regions :envelopes])
        base (+ (long (:envelope-offset instrument))
                (* (long channel) envelope-size))]
    (into {} (map (fn [field]
                    [field (region-value region (+ base (field-index envelope-fields field)))]))
          envelope-fields)))

(defn envelope-point
  "Point `index` (`[x y]`) of envelope `channel` of instrument `instrument-index`."
  [packed instrument-index channel point-index]
  (let [envelope (envelope packed instrument-index channel)
        offset (long (:points-offset envelope))
        region (get-in packed [:regions :envelope-points])
        base (+ offset (* (long point-index) 2))]
    [(region-value region base) (region-value region (inc base))]))

(defn keymap-entry
  "Keymap entry `key` (`[subinstrument transpose]`) of instrument `index`."
  [packed index key]
  (let [instrument (instrument packed index)
        region (get-in packed [:regions :keymaps])
        base (+ (long (:keymap-offset instrument)) (* (long key) 2))]
    [(region-value region base) (region-value region (inc base))]))

;; ---------------------------------------------------------------------------
;; The program a scan produces
;; ---------------------------------------------------------------------------
;;
;; A program is not a module region: it is what the pre-scanner derived from one,
;; and it is the instrument the player follows (D22). It is packed like the rest
;; because the kernel indexes it the same way, and it is here rather than in
;; `omkamra.xmp.scan` because the *layout* of a region belongs with every other
;; region — the scanner writes a step, it does not say where a step goes.

(def program-fields
  "One step of the *program* a player follows, in order: the order to play, the
  row to play, the next step (-1 where the program ends), and whether that
  transition restarts the module (1) rather than jumping within it (0).

  These are the fields `omkamra.xmp.scan` records a walk with (`step-fields`),
  and they are packed for the same reason everything else is: the kernel follows
  the program by indexing a region, never by re-deriving where playback goes
  (D22). A program is not part of the module — it is a property of a *scan* of
  one — so it has its own region and `with-scan` adds it to a packed module."
  (state/fields state/program-layout))

(def program-size (count program-fields))

(defn program-region
  "A scan's `:program` as the `:i32` region a kernel follows: step `n` starts at
  `(* n program-size)`."
  [program]
  (let [^ints region (int32-region (* program-size (count program)))]
    (dotimes [step (count program)]
      (let [fields (nth program step)]
        (dotimes [field program-size]
          (aset region (+ (* (long step) program-size) field)
                (int (nth fields field))))))
    region))

(defn order-times-region
  "A scan's `:orders` as the `:f32` region the kernel's clock resets from:
  `libxmp`'s `xxo_info[ord].time`, the time the order *starts*, in milliseconds.

  An order the walk never reached carries 0, which is what a player that follows
  the same walk can never read."
  [orders]
  (let [region (float32-region (count orders))]
    (dotimes [index (count orders)]
      (aset region index (float (or (:time-ms (nth orders index)) 0.0))))
    region))

(defn with-scan
  "`packed` with a scan's program and order times added as regions.

  A packed module is what the kernel reads; a scan is what it *follows*, and it
  exists only once the module has been. Keeping them separate means `pack` stays
  a function of the module, and the scanner — which reads a packed module —
  never has to know how a program is laid out.

  Two regions, because the player needs both halves of the walk: `:program` is
  the steps, and `:order-times` is what `libxmp` re-seeds its clock from whenever
  the order changes or the order table wraps (`next_order`)."
  [packed {:keys [program orders]}]
  (let [region (program-region program)]
    (-> packed
        (assoc-in [:regions :program] region)
        (assoc-in [:types :program] :i32)
        (assoc-in [:meta :lengths :program] (region-length region))
        (assoc-in [:meta :program-steps] (count program))
        (assoc-in [:regions :order-times] (order-times-region orders))
        (assoc-in [:types :order-times] :f32)
        (assoc-in [:meta :lengths :order-times] (count orders)))))

(defn program-step
  "Program step `index` as a map of `program-fields` keywords, or nil past the
  end. A kernel follows `:next`; this is how a host or a test reads the walk."
  [packed index]
  (let [region (get-in packed [:regions :program])
        index (long index)
        base (* index program-size)]
    (when (and (<= 0 index) (< base (long (region-length region))))
      (into {} (map (fn [field]
                      [field (region-value region (+ base (field-index program-fields field)))]))
            program-fields))))
