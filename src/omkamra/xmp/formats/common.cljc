(ns omkamra.xmp.formats.common
  "Loader helpers more than one format reads the same way.

  This namespace is `libxmp/src/loaders/common.c`: a home for the small
  computations a *loader* needs and the model does not own. A format's own file
  is the place for anything that is about that format's bytes.")

;; ---------------------------------------------------------------------------
;; Tuning
;; ---------------------------------------------------------------------------

(def c4-rate
  "The speed of C-4 a sample's `c2spd` is measured against. `C4_NTSC_RATE`:
  every format here that carries a per-sample speed sets the base rate to NTSC
  even when it is otherwise a PAL module."
  8363)

(defn log2
  [x]
  #?(:clj (/ (Math/log (double x)) (Math/log 2.0))
     :cljs (/ (js/Math.log x) (js/Math.log 2))))

(defn c2spd->note
  "`libxmp`'s `libxmp_c2spd_to_note`: the transpose (semitones) and finetune
  (1/128 semitone) that put a sample tuned to `c2spd` at C-4.

  Truncation, not rounding, and the remainder keeps the dividend's sign, exactly
  as the C does — real modules lean on both."
  [c2spd]
  (if (<= (long c2spd) 0)
    [0 0]
    (let [c (long (* 1536.0 (log2 (/ (double c2spd) (double c4-rate)))))]
      [(quot c 128) (rem c 128)])))

;; ---------------------------------------------------------------------------
;; Tracker names
;; ---------------------------------------------------------------------------

(defn padded
  "`text` zero-padded on the left to `width`.

  Spelled out rather than `format`: `goog.string.format`'s width and radix
  directives are not the same set the JVM has, and this runs in both."
  [text width]
  (let [text (str text)]
    (str (apply str (repeat (max 0 (- (long width) (count text))) \0)) text)))

(defn zero-padded
  "`value` written in base 16, zero-padded to `width` — the spelling trackers
  use for a version's low byte (`2.14`, `8.88`)."
  [value width]
  (padded (.toLowerCase #?(:clj (Long/toString (long value) 16)
                           :cljs (.toString (long value) 16)))
          width))

(defn days-from-civil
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

(defn schism-tracker-name
  "The `Schism Tracker` version string `libxmp` builds from a version word's low
  12 bits and the module header's reserved bytes.

  Schism stores `s_ver <= 0x50` as a version number and anything above as days
  from 2009-10-31, with `0xfff` meaning “the reserved bytes hold the day”."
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

;; ---------------------------------------------------------------------------
;; Effects
;; ---------------------------------------------------------------------------

(def no-effect
  "A format's effect table entry meaning “`libxmp` has no code for this”, which
  a translation turns into an empty event effect."
  0xff)

(def ^:private preamp-table
  "`libxmp`'s (`libxmp_apply_mpt_preamp`): what an early ModPlug file's master
  volume has to be scaled by, indexed by half its channel count."
  [0x60 0x60 0x60 0x70
   0x80 0x88 0x90 0x98
   0xa0 0xa4 0xa8 0xb0
   0xb4 0xb8 0xbc 0xc0])

(defn mpt-preamp
  "Scale an early ModPlug XM or IT's master volume by its channel count."
  [volume channels]
  (quot (* (long volume) 96)
        (long (nth preamp-table (bit-shift-right (max 1 (min 31 (long channels))) 1)))))
