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
  (:require [omkamra.xmp.module :as module]))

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
  "The header region's field order. `:version` is the layout's own version, so a
  kernel can refuse a region it does not understand rather than misread it."
  [:format :quirks :flow-mode :read-event-type :flags :initial-speed
   :initial-bpm :global-volume
   :global-volume-base :channels
   :order-length :end-order :restart :pattern-count :track-count
   :instrument-count :sample-count :pcm-frames :tracker-version :master-volume
   :version])

(def header-version
  "The layout version, bumped whenever a region's shape changes: 2 added
  `:tracker-version` and `:master-volume`, 3 narrowed the sample region to what
  the engine reads from a sample (volume, pan, transpose and finetune moved to
  the subinstrument), 4 added `:global-volume-base` and the envelope's
  `:sustain-end`, 5 added `:flow-mode` and `:read-event-type`."
  5)

(def ^:private header-index
  (into {} (map-indexed (fn [index field] [field index])) header-fields))

(def header-size (count header-fields))

(def pattern-fields
  "One pattern header: the row count, then one track offset per channel."
  [:rows :tracks])

(def track-event-size
  "Integers per packed event, the length of `omkamra.xmp.module/event-fields`."
  (count module/event-fields))

(def channel-size 4)

(def channel-fields
  "One channel's defaults."
  [:pan :volume :flags :reserved])

(def instrument-size 16)

(def instrument-fields
  "One instrument header. The three envelopes are contiguous, so
  `:envelope-offset` names the volume envelope and `+1`/`+2` are pan/frequency."
  [:volume :fadeout :subinstrument-count :subinstrument-offset
   :keymap-offset :keymap-length :envelope-offset
   :reserved-0 :reserved-1 :reserved-2 :reserved-3 :reserved-4 :reserved-5
   :reserved-6 :reserved-7 :reserved-8])

(def subinstrument-size 16)

(def subinstrument-fields
  [:volume :global-volume :pan :transpose :finetune
   :vibrato-waveform :vibrato-depth :vibrato-rate :vibrato-sweep
   :random-variation :sample :nna :dct :dca
   :initial-filter-cutoff :initial-filter-resonance])

(def envelope-size 8)

(def envelope-fields
  "One envelope header; `:points-offset` indexes `:envelope-points` (-1 for an
  empty envelope)."
  [:flags :point-count :scale :sustain :sustain-end :loop-start :loop-end
   :points-offset])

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
  [:pcm-offset :length :loop-start :loop-end :sustain-start :sustain-end
   :c2spd :flags])

(def sample-size (count sample-fields))

(defn field-index
  "The index of `field` in a field vector, or nil."
  [fields field]
  (first (keep-indexed (fn [index candidate] (when (= field candidate) index)) fields)))

;; ---------------------------------------------------------------------------
;; Small encoders
;; ---------------------------------------------------------------------------

(def ^:private nna-codes {:cut 0 :continue 1 :off 2 :fade 3})
(def ^:private dct-codes {:off 0 :note 1 :sample 2 :instrument 3})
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
  :ints n}`."
  [patterns]
  (reduce (fn [plan pattern]
            (reduce (fn [plan track]
                      (if (contains? (:offsets plan) track)
                        plan
                        (let [offset (:ints plan)]
                          (-> plan
                              (update :tracks conj track)
                              (assoc-in [:offsets track] offset)
                              (update :ints + (* track-event-size (count track)))))))
                    plan
                    (:tracks pattern)))
          {:tracks [] :offsets {} :ints 0}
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
        (recur (next tracks) next-cursor))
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
                sub-base (+ sub-cursor (* sub-index subinstrument-size))]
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
        (let [points-cursor
              (write-envelope! envelopes-region envelope-points-region
                               (:volume-envelope instrument) envelope-index points-cursor)
              envelope-index (inc envelope-index)
              points-cursor
              (write-envelope! envelopes-region envelope-points-region
                               (:pan-envelope instrument) envelope-index points-cursor)
              envelope-index (inc envelope-index)
              points-cursor
              (write-envelope! envelopes-region envelope-points-region
                               (:frequency-envelope instrument) envelope-index points-cursor)
              envelope-index (inc envelope-index)]
          (recur (inc index)
                 (next instruments)
                 (+ keymap-cursor (* 2 (count keymap)))
                 (+ sub-cursor (* subinstrument-size (count subs)))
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
         :pcm (int16-region (long (:values pcm-plan)))}
        _ (write-samples! (:samples regions) (:pcm regions) samples (:offsets pcm-plan))]
    {:regions regions
     :types {:header :i32 :orders :i32 :patterns :i32 :tracks :i32 :channels :i32
             :instruments :i32 :keymaps :i32 :subinstruments :i32 :envelopes :i32
             :envelope-points :i32 :samples :i32 :pcm :i16}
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

(defn- region-value
  [region index]
  #?(:clj (nth region (int index))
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
  "Pattern `index` as `{:rows n :track-offsets [int…]}`, one offset per channel."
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
  (let [track-offset (long (nth (:track-offsets (pattern packed pattern-index)) channel))
        region (get-in packed [:regions :tracks])
        base (+ track-offset (* (long row) track-event-size))]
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
        base (+ (long (:subinstrument-offset instrument))
                (* (long sub-index) subinstrument-size))]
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

