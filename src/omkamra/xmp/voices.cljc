(ns omkamra.xmp.voices
  "A channel's voice: what triggers it, what it plays, and how it advances.

  Two of `libxmp`'s structures are one record here: `struct channel_data` (what
  a pattern's events set — the period, the volume, the pan, the sample) and
  `struct mixer_voice` (what the mixer reads — the position, the step, the loop
  bounds). `libxmp` separates them because a channel can own several *virtual*
  voices (the NNA layer, P13c); with one voice per channel they are the same
  thing, and a separate layer with nothing in it would only be somewhere for a
  bug to hide.

  **The pitch path.** A note is a *key* (`note - 1`), the keymap gives the
  subinstrument for that key and its transpose, and the period follows from the
  key, the subinstrument's transpose and its finetune:
  `period = 13696 / 2^((key + transpose + finetune / 128) / 12)`. `PERIOD_BASE`
  is C-0's Amiga period, so key 48 (C-4) is 856 and key 60 is 428 — and
  `libxmp`'s mixer advances a sample position by
  `C4_PERIOD * c4rate / (rate * period)` frames per output frame, which this
  kernel computes once per note rather than once per frame.

  **The amplitude.** `libxmp`'s chain, reduced to the case with no envelope and
  no fadeout, is `volume * gvol * mastervol / gvolbase`, and its mixer then
  scales a 16-bit sample by that. What the scale *is* was measured rather than
  read: `/tmp/render` plays a fixture whose sample is a constant and prints the
  peak, and three such fixtures (volume 16, 32, 64) give 2048, 4096 and 8192 for
  a sample at 16384 — `sample × volume / 128` and no other factor. On `:f32`
  output that is `sample / 32768 × volume / 64 × 0.5`, where the 0.5 is
  `libxmp`'s headroom for polyphony, and the pan law is `(128 ∓ pan) / 256` with
  the pan centred at zero: a hard-panned voice has full gain on its own channel
  and silence on the other, which is what `libxmp` renders for the Amiga
  `L R R L` pattern (the same probe measured that too).

  Every function here takes the entry's `player` record and its `voices` record
  array as explicit `:struct` parameters (`§3.2`) and reads the entry's own
  `:data` regions: the records are the entry process's own state, borrowed by
  name rather than copied."
  (:require [omkamra.dsp :as dsp]
            ;; The `:struct` parameters below name these shapes; the clj-kondo
            ;; dsp hook does not read a `:params` `:struct` container yet, so the
            ;; alias looks unused until `§3.12` (P11) teaches it to.
            #_{:clj-kondo/ignore [:unused-namespace]}
            [omkamra.xmp.state :as state]))

;; The region layout this file reads, as `omkamra.xmp.pack` orders it. A DSP body
;; cannot call `pack/field-index` — a Clojure function is not part of the DSP
;; language, and a callee cannot reference one — so the numbers are written here
;; and playback is what fails first if one moves. The quirks are the exception
;; and no longer a number this file holds at all: `sequencer/begin!` resolves the
;; header's mask into named questions (D69), bound to `module/quirks`' order by
;; `kernel_test`. A field inserted into a region without this file changing would
;; otherwise be a silent misread rather than a failure:
;;
;;   sample (stride 8):         :pcm-offset 0  :length 1  :loop-start 2
;;                              :loop-end 3    :c2spd 6   :flags 7
;;   instrument (stride 16):    :subinstrument-offset 3  :keymap-offset 4
;;                              :keymap-length 5
;;   subinstrument (stride 16): :volume 0  :pan 2  :transpose 3  :finetune 4
;;                              :sample 10
;;   keymap entry (stride 2):   :subinstrument 0  :transpose 1
;;   channel (stride 4):        :pan 0  :volume 1
;;   sample flags:              :loop 2  :loop-bidir 4  :loop-reverse 8  :stereo 128

;; Two `libxmp` constants the arithmetic below uses, spelled where they are used
;; because a DSP body cannot reference a Clojure def any more than it can call a
;; Clojure function:
;;
;;   PERIOD_BASE  13696.0   C-0's Amiga period
;;   C4_PERIOD      428.0   C-4's, and the one a sample's `c2spd` is quoted at

(dsp/defn period-of
  "The Amiga period of a key and a finetune: `libxmp`'s `libxmp_note_to_period`
  with the `PERIOD_AMIGA` table, which halves per octave because that is what a
  Paula period is."
  [{:name key :type :int} {:name finetune :type :int}]
  (/ 13696.0
     (pow 2.0 (/ (+ (int->float key) (/ (int->float finetune) 128.0)) 12.0))))

(dsp/defn linear-period-of
  "Its `PERIOD_LINEAR` sibling: `(240 - d) * 16`, where `d` is the key plus the
  finetune in semitones.

  A linear tracker's period is a *count* rather than a wavelength — sixteen
  units per semitone from 240 downward, so an octave is a subtraction of 192
  where the Amiga table halves. That is the whole difference between the two, and
  it is why one period unit is a different interval in each: at the Amiga period
  of 428 (`C4_PERIOD`) a unit is about a twenty-fifth of a semitone, while a
  linear unit is a sixteenth of one."
  [{:name key :type :int} {:name finetune :type :int}]
  (* 16.0 (- 240.0 (+ (int->float key) (/ (int->float finetune) 128.0)))))

(dsp/defn period-to-bend
  "The mixer's pitch unit is 1/12800 semitone. Linear trackers truncate
  toward zero, Amiga trackers round to the nearest unit (period.c). In
  particular the Amiga logarithm and exponential do not exactly cancel."
  {:return-type :int}
  [{:name player :struct state/player-state} {:name note :type :int} {:name period :type :float}]
  (if (or (= 0 note) (< period 0.1))
    0
    (if (= 1 (bit-and (:flags player) 1))
      (float->int (* 800.0 (- (linear-period-of note 0) period)))
      (let [bend (* 221597.9582805424 (log (/ (period-of note 0) period)))]
        (float->int (+ bend (if (< bend 0.0) -0.5 0.5)))))))

(dsp/defn mix-period
  "Combine the note and bend in integer units before converting to octaves."
  [{:name note :type :int} {:name bend :type :int}]
  (* 13696.0 (pow 2.0 (/ (int->float (+ (* note 12800) bend)) -153600.0))))

(dsp/defn state-period-of
  "The period a channel's *state* lives in: `libxmp`'s `libxmp_note_to_period`
  in the module's own period type, which is what every pitch effect adds to and
  subtracts from.

  Which table that is, is a fact about the *file* rather than the format name —
  XM's `XM_LINEAR_PERIOD_MODE` header bit and IT's `IT_LINEAR_FREQ` both become
  the module's `:linear-frequency` flag (`D30`), and a MOD-family file has no
  flag to set. The period the *mixer* plays is an Amiga one either way; see
  `process-frequency`."
  [{:name player :struct state/player-state} {:name key :type :int} {:name finetune :type :int}]
  (if (= 1 (bit-and (:flags player) 1))
    (linear-period-of key finetune)
    (period-of key finetune)))

(dsp/defn step-of
  "Sample frames per output frame: `libxmp`'s
  `step = C4_PERIOD * c5spd / freq / period`, where `c5spd` is the *sample's*
  own rate — the model's `:c2spd`, and not the module's `:c4-rate`: `libxmp`
  reads a sample's `c5spd` from its header, and a loader fills that in per
  sample. For a MOD-family file it is the rate the loader had when the samples
  were read, which is PAL even where the module is reported as NTSC (D23)."
  [{:name period :type :float} {:name c2spd :type :int} {:name rate :type :float}]
  (/ (* 428.0 (int->float c2spd)) (* rate period)))

(dsp/defn publish-position
  "Where this voice's sample pointer stands now, for a host to read.

  `libxmp` records `xc->info_position` at the end of `play_channel`, which runs
  once a tick after the row has been read and before any of the tick's frames
  have been mixed. That moment is the only one at which the value means what a
  position indicator wants it to mean: a new note is a seek to zero, so reading
  before the row reports the position the *previous* tick ended at, and reading
  after the tick's frames reports one tick's worth of samples too far."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int}]
  (do
    ;; A voice which ends during this tick still published its start. Once
    ;; stopped, leave that value alone rather than sampling activity later.
    (if (or (< 0 (get-field voices chn :active))
            (and (= 1 (get-field voices chn :sample-ended)) (not (:quirk-reset-channel player))))
      (let [pos (get-field voices chn :pos-int)]
        ;; The public position truncates toward zero, even in reverse.
        (do (set-field! voices chn :row-pos
                        (if (and (< pos 0) (< 0.0 (get-field voices chn :pos-frac))) (+ pos 1) pos)) 0.0))
      0.0)))

(dsp/defn read-sample
  "Copy a sample header onto the voice: the pool offset, the length and, when
  the sample loops, the loop. `libxmp`'s mixer reads a header through cached
  voice fields for the same reason — the mixer runs per frame, and a header does
  not change while a voice plays it."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name sample :type :int}]
  (if (< sample 0)
    0.0
    (let [flags (data-field :samples sample :flags)
          loops (if (< 0 (bit-and flags 2))
                  (if (< 0 (data-field :samples sample :loop-end)) 1 0)
                  0)
          ;; A sample's *sustain* loop plays until the note is *released*, and
          ;; then the sample's own loop takes over: `libxmp` gates the sustain
          ;; range on `VOICE_RELEASE`, which `NOTE_SAMPLE_RELEASE` — the second
          ;; half of `NOTE_RELEASE`, so every key-off sets it — sets through
          ;; `libxmp_virt_release` in `play_channel`.
          ;;
          ;; RETRACTION. This comment used to say the opposite, that nothing in
          ;; the reference ever sets that bit and the gate is therefore always
          ;; open. That was wrong: `NOTE_RELEASE` is
          ;; `NOTE_ENV_RELEASE | NOTE_SAMPLE_RELEASE`, so the release sets it in
          ;; the same instruction, and the fixture that measures it —
          ;; `portamento_sustain.it` — loops eight samples where the reference
          ;; loops sixteen.
          sustain (if (and (< 0 (bit-and flags 32))
                           (< 0 (data-field :samples sample :sustain-end))
                           (= 0 (bit-and (get-field voices chn :note-flags) 1024)))
                    1
                    0)]
      (do
        (set-field! voices chn :pcm-base (data-field :samples sample :pcm-offset))
        (set-field! voices chn :c2spd (data-field :samples sample :c2spd))
        (set-field! voices chn :length (data-field :samples sample :length))
        (set-field! voices chn :flags flags)
        (if (= 1 sustain)
          (do (set-field! voices chn :loop-start (data-field :samples sample :sustain-start))
              (set-field! voices chn :loop-end (data-field :samples sample :sustain-end))
              (set-field! voices chn :loop-bidir (if (< 0 (bit-and flags 64)) 1 0))
              0.0)
          (if (= 0 loops)
            (do (set-field! voices chn :loop-start 0)
                (set-field! voices chn :loop-end 0)
                (set-field! voices chn :loop-bidir 0)
                0.0)
            (do (set-field! voices chn :loop-start (data-field :samples sample :loop-start))
                (set-field! voices chn :loop-end (data-field :samples sample :loop-end))
                (set-field! voices chn :loop-bidir (if (< 0 (bit-and flags 4)) 1 0))
                0.0)))))))

(dsp/defn set-period
  "Give the voice the period this tick's effects produced: `libxmp`'s
  `libxmp_virt_setperiod`, which the mixer turns into a step.

  A period that has slid below a quarter is not a pitch: `libxmp` silences the
  voice rather than playing it (`update_frequency`'s check, from Toru
  Egashira's NSPmod, for `panic.s3m`'s negative periods)."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name period :type :float}]
  (do
    (set-field! voices chn :final-period period)
    (if (< period 0.25)
      (do (set-field! voices chn :final-volume 0) (set-field! voices chn :mix-vol 0) 0.0)
      (do (set-field! voices chn :step
                      (step-of period (get-field voices chn :c2spd) (:rate player)))
          0.0))))

;; ---------------------------------------------------------------------------
;; The envelopes
;; ---------------------------------------------------------------------------
;;
;; `libxmp` gives every instrument up to three: volume, panning and (in XM and
;; IT) pitch — or, when the envelope's `:filter` flag is set, the resonant
;; filter's cutoff, which is P13c4's. Each is a list of `[x y]` points in ticks
;; and the envelope's own units, plus the four indices that make it a machine: a
;; sustain point, a sustain end, and a loop's start and end.
;;
;; A voice keeps a *position*, which is the envelope's x. It is -1 before the
;; first tick and after an instrument change, and it moves once per tick by
;; `update-envelope` — which is where the three readers disagree, and why there
;; are three of them: what a sustain loop does, what a key-off does to it, and
;; what happens on reaching a loop's end are the three things XM, IT and
;; everyone else answer differently.

(dsp/defn envelope-base
  "The envelope region index of `which` — 0 volume, 1 panning, 2 pitch — for the
  instrument the channel is on, or -1 when it has none. The three envelopes are
  contiguous, which is why an instrument stores one offset for all of them."
  {:return-type :int}
  [{:name ins :type :int} {:name which :type :int}]
  (if (< 0 ins)
    (+ (data-field :instruments (- ins 1) :envelope-offset) which)
    -1))

(dsp/defn envelope-on?
  "Whether an envelope is enabled *and* has points: the two checks `libxmp`
  guards the whole machine with."
  {:return-type :int}
  [{:name base :type :int}]
  (if (and (< -1 base) (< 0 (data-field :envelopes base :point-count)))
    (if (< 0 (bit-and (data-field :envelopes base :flags) 1)) 1 0)
    0))

(dsp/defn envelope-flag?
  "One of an envelope's flag bits, as a 0/1: 2 is the sustain point, 4 the loop,
  16 the sustain *loop* and 32 the carry."
  {:return-type :int}
  [{:name base :type :int} {:name bit :type :int}]
  (if (< 0 (bit-and (data-field :envelopes base :flags) bit)) 1 0))

(dsp/defn envelope-point
  "One coordinate of one envelope point: `which` 0 is the tick, 1 the value.
  `:points-offset` is an index into the *values* of `:envelope-points`, which
  hold two per point, so a point is two steps on from the last."
  {:return-type :int}
  [{:name base :type :int} {:name point :type :int} {:name which :type :int}]
  (data-load :envelope-points
             (+ (data-field :envelopes base :points-offset) (* point 2) which)))

(dsp/defn trunc-div
  "C's integer division, which truncates toward zero — `libxmp` interpolates an
  envelope with one, and both operands can be negative. Expressed through `rem`
  because the language has no `quot`: `a - rem(a, b)` is the largest multiple of
  `b` toward zero, and dividing that is exact."
  {:return-type :int}
  [{:name a :type :int} {:name b :type :int}]
  (float->int (/ (int->float (- a (rem a b))) (int->float b))))

(dsp/defn envelope-value
  "`libxmp`'s `get_envelope`: the envelope's value at tick `x`, interpolated
  between the two points that bracket it — and `default` when there is no
  envelope, which is 64 for a volume (full), 32 for a pan and 0 for a pitch (no
  bend).

  The search walks *backwards* from the last point, as the reference's does,
  because its caller asks about a position that advanced by one tick: the answer
  is nearly always in the last segment."
  {:return-type :int}
  [{:name base :type :int} {:name x :type :int} {:name default :type :int}]
  (if (or (= 0 (envelope-on?  base)) (< x 0))
    default
    (let [last-point (- (data-field :envelopes base :point-count) 1)
          last-x (envelope-point  base last-point 0)]
      (if (or (<= last-x x) (= 0 last-point))
        (envelope-point  base last-point 1)
        (let [index last-point]
          (while (and (< 0 index) (< x (envelope-point  base index 0)))
            (set! index (- index 1)))
          (let [x1 (envelope-point  base index 0)
                y1 (envelope-point  base index 1)
                x2 (envelope-point  base (+ index 1) 0)
                y2 (envelope-point  base (+ index 1) 1)]
            (if (or (< x x1) (< x2 x1))
              y1
              (if (= x2 x1)
                y2
                (+ (trunc-div (* (- y2 y1) (- x x1)) (- x2 x1)) y1)))))))))

(dsp/defn step-envelope
  "`libxmp`'s `update_envelope` with the tick already counted: where a voice's
  envelope position goes next.

  What is left is the three readers' disagreement, and it is all about what a
  *sustain* and a *loop* do.

  * **IT** walks a sustain loop until the key-off, which sends the position back
    to the sustain point one last time; past a loop's end it returns to the loop
    start.
  * **XM** holds at the sustain point and re-enters the loop only when the
    position lands *exactly* on the loop end.
  * **Everyone else** — DigiBooster, Digitrakker, Imago Orpheus, Real Tracker —
    returns to the loop start when the position *reaches* the loop end, and
    holds at the sustain point.

  All three share two escape rules, both taken from real modules: a position
  already past the sustain point counts as released (Filip Skutela's
  `farewell_tear.xm`), and a sustain point *at* the loop end lets a released key
  escape the loop instead of running another iteration."
  {:return-type :int}
  [{:name player :struct state/player-state} {:name base :type :int} {:name x :type :int} {:name release :type :int}
   {:name key-off :type :int}]
  (if (< x 0)
    -1
    (if (= 0 (envelope-on?  base))
      x
      (let [has-loop (envelope-flag?  base 4)
            has-sus (envelope-flag?  base 2)
            sus-point (data-field :envelopes base :sustain)
            lpe-point (data-field :envelopes base :loop-end)
            sus (envelope-point  base sus-point 0)
            sue (envelope-point  base (data-field :envelopes base :sustain-end) 0)
            lps (envelope-point  base (data-field :envelopes base :loop-start) 0)
            lpe (envelope-point  base lpe-point 0)
            at-sus-end (if (= sus-point lpe-point) 1 0)]
        (if (:reader-it player)
          (if (and (= 1 has-sus) (= 1 key-off) (= x (+ sue 1)))
            sus
            (if (and (= 1 has-sus) (= 0 release))
              (if (= x (+ sue 1)) sus x)
              (if (= 1 has-loop) (if (< lpe x) lps x) x)))
          ;; FT2 and generic envelopes hold at sustain *before* testing
          ;; the loop endpoint. FT2 loops on equality, not overshoot.
          (let [ft2 (:quirk-ft2-env player)
                hold (and (= 1 has-sus)
                          (or ft2 (= 0 has-loop) (= 0 at-sus-end) (= 1 release)))
                released (or (= 1 release) (and hold (< (+ sus 1) x))
                             (and (not ft2) (= 1 has-loop) (< (+ lpe 1) x)))
                held (if (and hold (not released)) (min x sus) x)]
            (if (and (= 1 has-loop) (if ft2 (= held lpe) (<= lpe held))
                     (not (and released hold (= 1 at-sus-end))))
              lps held)))))))

(dsp/defn update-envelope
  "One tick of an envelope's position: the count, then the machine. A position
  of `0xffff` is a caller saying *hold* (`PER(VENV_PAUSE)`, which nothing sets
  yet); a position of -1 — where a voice starts and where an instrument change
  puts it — counts to zero and then plays from the envelope's first point."
  {:return-type :int}
  [{:name player :struct state/player-state} {:name base :type :int} {:name x :type :int} {:name release :type :int}
   {:name key-off :type :int}]
  (if (< x 0xffff)
    (step-envelope player base (+ x 1) release key-off)
    (step-envelope player base x release key-off)))

(dsp/defn envelope-fade
  "The test `check_envelope_end` and `check_envelope_fade` both perform, and in
  the reference the same code twice: what the envelope's *last point* says about
  what happens next. A last point of zero ends the note; a last point that is
  not zero is where `:env-fade` starts the fade-out.
  the envelope's *last point* says about what happens next. A last point of zero
  ends the note; a last point that is not zero is where `:env-fade` starts the
  fade-out."
  {:return-type :int}
  [{:name base :type :int} {:name x :type :int}]
  (if (= 0 (envelope-on?  base))
    0
    (let [last-point (- (data-field :envelopes base :point-count) 1)]
      (if (< (envelope-point  base last-point 0) x)
        (if (= 0 (envelope-point  base last-point 1)) -1 1)
        0))))

(dsp/defn envelope-at-end?
  "`libxmp`'s `check_envelope_end`: -1 when the position has run past the last
  point and that point is *zero* (the note is over), 1 when it has and the point
  is not (the envelope ended, the note goes on), 0 while it has not."
  {:return-type :int}
  [{:name base :type :int} {:name x :type :int}]
  (envelope-fade  base x))

(dsp/defn sustain-check
  "`libxmp`'s `sustain_check`: whether a voice is sitting exactly on a *sustain
  point* that is not also a loop — which is what makes a key-off an escape from
  the sustain rather than a plain release."
  {:return-type :int}
  [{:name base :type :int} {:name x :type :int}]
  (if (= 0 (envelope-on?  base))
    0
    (if (and (= 1 (envelope-flag?  base 2)) (= 0 (envelope-flag?  base 4)))
      (if (= x (envelope-point  base (data-field :envelopes base :sustain) 0)) 1 0)
      0)))

(dsp/defn reset-envelopes
  "A new note starts the instrument's envelopes over — unless one *carries*,
  which is an IT saying `XMP_ENVELOPE_CARRY`: keep this envelope running across
  instruments (`xc->v_idx = -1` is the reference's way of saying *start over*)."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name ins :type :int}]
  (do
    (if (= 0 (bit-and (data-field :envelopes (envelope-base  ins 0) :flags) 32))
      (do (set-field! voices chn :v-idx -1) 0)
      0)
    (if (= 0 (bit-and (data-field :envelopes (envelope-base  ins 1) :flags) 32))
      (do (set-field! voices chn :p-idx -1) 0)
      0)
    (if (= 0 (bit-and (data-field :envelopes (envelope-base  ins 2) :flags) 32))
      (do (set-field! voices chn :f-idx -1) 0)
      0)
    0.0))

(dsp/defn set-note-flag
  "Set one bit of the channel's note-state word (`libxmp`'s `SET_NOTE`, opposite
  `RESET_NOTE`). The bits are the reference's own: 1 faded out, 2 envelope
  released, 4 ended, 16 envelope ended, 128 a sustain escape, 512 the one-tick
  key-off."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name flag :type :int}]
  (do (set-field! voices chn :note-flags
                  (bit-or (get-field voices chn :note-flags) flag))
      0.0))

(dsp/defn delayed-keyoff
  "`Kxx` fires: `libxmp`'s `delayed_keyoff`, which has two cases because FT2
  does. FT2 ignores a key-off that arrives at or after the row's own ticks, then
  releases an enveloped note (or silences one without an envelope) and fades
  either way — while every other reader simply sets the release."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int}]
  (if (:reader-ft2 player)
    (do
      (if (< (:speed player) (:frame player))
        0.0
        (do
          (if (and (< 0 (get-field voices chn :ins))
                   (= 1 (envelope-on?  (envelope-base  (get-field voices chn :ins) 0))))
            (set-note-flag voices chn 1026)
            (do (set-field! voices chn :volume 0) 0.0))
          (set-note-flag voices chn 1)
          0.0)))
    (set-note-flag voices chn 1026)))

(dsp/defn instrument-valid?
  "Whether an event's `ins` — which is one-based — names an instrument this
  module has. `libxmp`'s `IS_VALID_INSTRUMENT`; the module's own count is
  checked before its record is read, because a row can name an instrument past
  the end of the table and reading the record anyway would read the next
  region."
  {:return-type :int}
  [{:name player :struct state/player-state} {:name instrument :type :int}]
  (if (and (< 0 instrument) (<= instrument (:instrument-count player))
           (< 0 (data-field :instruments (- instrument 1) :subinstrument-count))) 1 0))

(dsp/defn subinstrument-of
  "The subinstrument `key` maps to in `instrument`, as a record index into the
  subinstrument region — or -1 when there is none. `libxmp`'s
  `get_subinstrument`, whose two unusual cases a tracker needs.

  A key the instrument does not map falls back to its *first* subinstrument,
  and that is not a corner: an instrument row on a channel that has never
  played a note asks about a key that channel does not have. A key mapped to
  `0xff` — how a loader spells 'this key has no sample' — resolves to none."
  {:return-type :int}
  [{:name player :struct state/player-state} {:name instrument :type :int} {:name key :type :int}]
  (if (= 0 (instrument-valid? player instrument))
    -1
    (let [record (- instrument 1)
          first-sub (data-field :instruments record :subinstrument-offset)]
      (if (and (<= 0 key) (< key (data-field :instruments record :keymap-length)))
        (let [mapped (data-load :keymaps (+ (data-field :instruments record :keymap-offset)
                                            (* key 2)))]
          (if (and (<= 0 mapped)
                   (< mapped (data-field :instruments record :subinstrument-count))
                   (not= 0xff mapped))
            (+ first-sub mapped)
            -1))
        (if (< 0 (data-field :instruments record :subinstrument-count))
          first-sub
          -1)))))

(dsp/defn keymap-transpose
  "The transpose this instrument's keymap adds to `key`, which the pitch a note
  plays is built from. Only meaningful where `subinstrument-of` found a
  subinstrument."
  {:return-type :int}
  [{:name instrument :type :int} {:name key :type :int}]
  (let [record (- instrument 1)]
    (if (and (<= 0 key) (< key (data-field :instruments record :keymap-length)))
      (data-load :keymaps (+ (data-field :instruments record :keymap-offset)
                             (* key 2) 1))
      0)))

(dsp/defn random-value
  "One uniform integer in `[0, range)`, from the module context's xorshift32 —
  `libxmp`'s `libxmp_get_random`. The top nine bits of the
  state suffice only for powers of two. Split the unsigned product at 16 bits
  to get the exact high word also for non-power-of-two swing ranges.

  The state is the *player's*: one generator for the module, drawn from at the
  instants the reference draws — a swing at a note, a random waveform value
  every time an oscillator is read."
  {:return-type :int}
  [{:name player :struct state/player-state} {:name range :type :int}]
  (let [seed (if (= 0 (:rng player)) 1 (:rng player))
        shifted (bit-xor seed (bit-shift-left seed 13))
        mixed (bit-xor shifted (unsigned-bit-shift-right shifted 17))
        next (bit-shift-left mixed 5)
        _set (do (set! (:rng player) next) 0)]
    (bit-shift-right (+ (* range (unsigned-bit-shift-right next 16))
                        (bit-shift-right (* range (bit-and next 65535)) 16)) 16)))

(dsp/defn seek-voice
  "Put a voice at a position, which is `libxmp`'s `libxmp_mixer_voicepos` as far
  as a position is concerned.

  Its one surprise is the whole reason a module can play a one-shot backwards:
  *zero maps to the end for a reversed sample*. A reader seeks to zero on every
  note (`read_event_it` calls `libxmp_virt_voicepos` when `note >= 0`, with the
  row's offset or zero), and it does so **after** the row's effects have run —
  so a row that carries both a note and `FX_REVERSE` leaves the voice reversed
  and *then* seeks, and the seek turns the zero into the sample's length. That
  is how `reverse_it.it`'s first voice comes to start at 8351 and count down."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name position :type :int}]
  (let [end (get-field voices chn :loop-end)
        limit (if (< 0 end) end (get-field voices chn :length))
        backward (= 1 (get-field voices chn :reverse))]
    (do
      ;; libxmp clamps before repositioning, not modulo the requested offset.
      (set-field! voices chn :pos-int
                  (if (and backward (<= position 0))
                    limit
                    (if (and (not backward) (< 0 end) (<= end position))
                      (if (= 1 (get-field voices chn :loop-bidir))
                        (do (set-field! voices chn :reverse 1) (- end (:bidir-adjust player)))
                        (get-field voices chn :loop-start))
                      (min position limit))))
      (set-field! voices chn :sample-ended 0)
      (set-field! voices chn :pos-frac 0.0)
      0.0)))

(dsp/defn note-offset
  "SAx supplies high bits, not an offset command. Only Oxx consumes them;
  past the sample, modern IT starts at zero while old effects clamp to end."
  {:return-type :int}
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int}]
  (let [off (get-field voices chn :offset)]
    (if (and (:reader-it player)
             (or (= 0 (get-field voices chn :offset-row))
                 (and (not (:quirk-it-old-fx player))
                      (<= (get-field voices chn :length) off))))
      0 off)))

(dsp/defn reset-row-state
  "The note state a row resets: the fade-out back to unity and the release and
  fade flags cleared (1155 is `NOTE_FADEOUT | NOTE_RELEASE | NOTE_SUSEXIT`).

  The envelopes go back too, but only when the row's instrument has a
  subinstrument for the key it reads — `libxmp` guards `reset_envelopes` with
  `if (sub != NULL)` and resets the fade-out whether or not it is there
  (`ft2_envelope_invalid_ins.xm`). A row that names no instrument reads the one
  the channel already has, which is why this runs after `select-instrument`."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name note :type :int} {:name ins :type :int}]
  (let [instrument (if (< 0 ins) ins (get-field voices chn :ins))
        key (if (< 0 note) (- note 1) (get-field voices chn :key))]
    (do
      (set-field! voices chn :fadeout 65536)
      (set-field! voices chn :note-flags
                  (bit-and (get-field voices chn :note-flags) (bit-not (if (:reader-it player) 131 1155))))
      (if (<= 0 (subinstrument-of player instrument key))
        (reset-envelopes voices chn instrument)
        0.0)
      0.0)))

(dsp/defn playable-sample?
  "A zero-length sample has no PCM, not even a first frame to interpolate."
  {:return-type :int}
  [{:name player :struct state/player-state} {:name sample :type :int}]
  (if (and (<= 0 sample) (< sample (:sample-count player))
           (< 0 (data-field :samples sample :length))) 1 0))

(dsp/defn ft2-note-patch
  "The instrument, the sample and the key a note leaves on the channel in FT2 —
  written *before* the reader looks for a subinstrument to play, and therefore
  also when the note is one it goes on to ignore.

  An instrument the module does not have leaves the channel with none, and so
  does a key the instrument does not map, or a sample the module does not have
  (`libxmp`'s `IS_VALID_INSTRUMENT` / `IS_VALID_SAMPLE` around `xc->ins = ... :
  -1`). Both are published as `unsigned char`, so a frame info reports 255 in
  both columns rather than the pair the channel last played — which is what
  `ft2_double_toneporta.xm`'s row 2, a note through instrument 128, measures."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name note :type :int} {:name ins :type :int}]
  (let [key (- note 1)
        ;; A row that names no instrument loads the last one a row *named*
        ;; (`libxmp`'s `ev.ins ? ev.ins : xc->old_ins`), so an
        ;; instrument-less note is not an invalid-instrument note.
        named (if (< 0 ins) ins (get-field voices chn :old-ins))
        valid (instrument-valid? player named)
        sub (if (= 1 valid) (subinstrument-of player named key) -1)
        sample (if (<= 0 sub) (data-field :subinstruments sub :sample) -1)]
    (do
      ;; FT2's note block also parks the tremor counter on its suppress bit,
      ;; so a note that begins under a running tremor sounds
      ;; (`ft2_tremor_reset.xm`). It is an assignment there, not an OR.
      (set-field! voices chn :tremor-count 64)
      (set-field! voices chn :key key)
      (set-field! voices chn :ins (if (= 1 valid) named 0))
      (set-field! voices chn :sample
                  (if (= 1 (playable-sample? player sample))
                    sample
                    -1))
      0.0)))

(dsp/defn alloc-voice
  "A spare voice from the pool beyond the module's own channels, or -1.

  `libxmp`'s `alloc_voice` scans its whole voice array for one whose channel is
  `FREE`; this scans the pool, because in this record a module channel's voice
  *is* its channel and is never spare while the module plays (D73). A voice is
  spare when nothing is sounding on it: a note that ends is what frees one, and
  a voice that is still fading out is not spare — which is the whole point of
  the pool."
  {:return-type :int}
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]}]
  (let [v (:channels player)
        found -1]
    (while (and (< found 0)
                (< v (+ (:channels player) (:virtual-voices player))))
      (do
        ;; A DCA cut can free a slot on this very row. Its discharge
        ;; still needs the old record until the mixer arms the tail.
        (if (and (= 0 (get-field voices v :active)) (= 0 (get-field voices v :anticlick-pending)))
          (do (set! found v) 0.0)
          0.0)
        (set! v (+ v 1))))
    found))

(dsp/defn free-voice
  "Take a voice out of the pool, as `libxmp`'s `resetvoice(voc, 1)` does: its
  volume goes to zero and it stops being any channel's.

  Setting `:anticlick-pending` rather than zeroing anything is deliberate. The
  reference's `setvol(0)` calls its `anticlick()`, and `do_virt_resetvoice` keeps
  the voice's last output (`sleft`/`sright`) across the reset precisely so that
  decay survives it: a past-note cut is *heard* as a fade over the tick's first
  eighth, not as a step to silence, and `arm-gains` is the only place that can
  still see the value it decays from."
  [{:name voices :struct [state/voice-state]} {:name v :type :int}]
  (do
    (set-field! voices v :anticlick-pending 1)
    (set-field! voices v :active 0)
    (set-field! voices v :act 0)
    (set-field! voices v :root -1)
    0.0))

(dsp/defn set-nna
  "`libxmp`'s `libxmp_virt_setnna`: the action this channel's voice will perform
  when the note it is playing is replaced. `S7x` sets it, and so does the note
  path — to `CUT`, which is zero, to say: do not keep this one."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name nna :type :int}]
  (do (set-field! voices chn :act nna) 0.0))

(dsp/defn past-note
  "`libxmp`'s `libxmp_virt_pastnote`: what `S70`/`S71`/`S72` do to the notes this
  channel has already replaced — every pooled voice whose root is this channel.

  A cut frees the voice; an off and a fade are the same two bits the tick pass
  writes for a voice acting on its own, set here directly because the reference
  sets them on the channel (`libxmp_player_set_release`/`_set_fadeout` are one
  `SET_NOTE` each)."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name action :type :int}]
  (let [v (:channels player)]
    (while (< v (+ (:channels player) (:virtual-voices player)))
      (do
        (if (= (get-field voices v :root) chn)
          (if (= 0 action)
            (do (free-voice voices v) 0.0)
            (do
              ;; 1026, not 2: `libxmp_player_set_release` sets `NOTE_RELEASE`,
              ;; which is `NOTE_ENV_RELEASE | NOTE_SAMPLE_RELEASE` — the sample
              ;; release as well, so a released past note gives up a sustain
              ;; loop where it has one (`set_fadeout` sets only `NOTE_FADEOUT`).
              (if (= 2 action) (set-note-flag voices v 1026) 0.0)
              (if (= 3 action) (set-note-flag voices v 1) 0.0)
              0.0))
          0.0)
        (set! v (+ v 1))))
    0.0))

(dsp/defn check-dct
  "`libxmp`'s `check_dct`: the duplicate-note check a new note runs over the
  voices that came from its own channel and play its instrument.

  Four duplicate checks (`dct`) and four actions (`nna`) meet here, and between
  them they decide what happens to those voices: an instrument that says
  `:never` duplicates nothing, and one whose action is cut frees the voice
  outright. `dct` 4 matches no branch on purpose — the loader stores an
  out-of-range byte as it is and the reference's comparisons simply fail
  (`it_note_delay_nna.it` carries one).

  `libxmp`'s `if (i != voc || vi->act)` is not repeated here because it cannot
  fail: the line above it has just written `act = nna`, and `nna` is not zero by
  the time that branch is reached."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name ins :type :int} {:name smp :type :int}
   {:name key :type :int} {:name nna :type :int} {:name dct :type :int}
   {:name dca :type :int}]
  (let [v 0]
    (while (< v (+ (:channels player) (:virtual-voices player)))
      (do
        (if (and (= (get-field voices v :root) chn)
                 (= (get-field voices v :ins) ins))
          (if (= 0 nna)
            (do (free-voice voices v) 0.0)
            (do
              (set-field! voices v :act nna)
              (if (or (= 3 dct)
                      (and (= 2 dct) (= (get-field voices v :sample) smp))
                      (and (= 1 dct) (= (get-field voices v :key) key)))
                (if (and (= 2 nna) (= 3 dca))
                  (do (set-field! voices v :act 2) 0.0)
                  (if (< 0 dca)
                    (do (set-field! voices v :act dca) 0.0)
                    (do (free-voice voices v) 0.0)))
                0.0)
              0.0))
          0.0)
        (set! v (+ v 1))))
    0.0))

(dsp/defn replace-voice
  "IT setpatch: run duplicate checks only if requested, then detach the
  old note *before* this row writes its new instrument, volume and effects.
  A different mapping on the same instrument under Gxx suppresses both
  actions; an ordinary sample change does not (portamento_nna_sample.it)."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name instrument :type :int} {:name key :type :int}
   {:name suppress :type :int}]
  (let [base (subinstrument-of player instrument key)]
    (if (< base 0)
      0.0
      (let [sample (data-field :subinstruments base :sample)
            nna (data-field :subinstruments base :nna)
            dct (data-field :subinstruments base :dct)]
        (do
          (if (and (= 0 suppress) (< 0 dct))
            (check-dct player voices chn instrument sample key nna dct (data-field :subinstruments base :dca))
            0.0)
          (if (and (= 0 suppress) (< 0 (get-field voices chn :active))
                   (< 0 (get-field voices chn :act)))
            (let [spare (alloc-voice player voices)]
              (if (<= 0 spare)
                (do
                  (copy-record! voices spare voices chn)
                  (set-field! voices spare :root chn)
                  (set-field! voices spare :fx 0)
                  ;; The detached voice owns the tail. The fresh one has none.
                  (set-field! voices chn :last-left 0.0)
                  (set-field! voices chn :last-right 0.0)
                  0.0)
                0.0))
            0.0)
          (set-field! voices chn :root chn)
          (set-field! voices chn :act nna)
          0.0)))))

(dsp/defn trigger
  "A note starts the channel's voice through the instrument it came with.

  This is `libxmp`'s note path, on the channel `select-instrument` has already
  put the row's instrument, volume and pan onto: the key is `note - 1`, the
  keymap gives the subinstrument and its transpose, the pitch the period is
  computed from is `key + keymap transpose + subinstrument transpose`, and the
  *sample* comes from the subinstrument. The volume, the pan and the offset the
  instrument gives are not here but in `select-instrument`, because `libxmp`
  applies them *before* the row's volume column and effects — see it for why the
  order is audible.

  An `ins` of zero means *the instrument this channel already has*: ProTracker
  retriggers the current instrument at the new key when a row names a note and
  no instrument, so the voice remembers its instrument and not only its sample.
  FT2's exception is the other way round — its notes adopt the last instrument a
  row *named* (`:old-ins`), which is how an instrument-only row's number reaches
  the next note.

  A key with no subinstrument is a note that does not sound: the voice stops
  where it is, which is what FT2's mixer does with the invalid sample the key
  maps to.

  A note does not always reset the note's own state. The fade-out, the release
  flags and the envelopes are the *row's instrument's* business, so a row with
  a note and no instrument number continues the fade the last one began — which
  is why such a note sounds quieter than the one before it, the envelope not
  being restarted either. `reset-row-state` says when; FT2 asks it per row and
  the other readers from here, when the note arrives.

  Two parameters make it the *tone-portamento* note path (`toneporta` 1): the
  note is not applied at all when it plays the voice's current sample, and its
  period is assigned only through `fix_period` — the same-instrument,
  different-sample, `continue` case — because a tone portamento carries the
  pitch itself. `previous-ins` is the instrument the channel had before the
  row, which is what the same-instrument test has to compare against once
  `select-instrument` has adopted the row's (D78)."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name note :type :int} {:name ins :type :int}
   {:name toneporta :type :int} {:name previous-ins :type :int}]
  (let [instrument (if (< 0 ins)
                     ins
                     (if (:reader-ft2 player)
                       (get-field voices chn :old-ins)
                       (get-field voices chn :ins)))
        key (- note 1)
        base (subinstrument-of player instrument key)
        sample-at-base (if (<= 0 base) (data-field :subinstruments base :sample) -1)]
    (if (and (<= 0 base) (= 1 (playable-sample? player sample-at-base)))
      (let [transposed (+ key (keymap-transpose  instrument key)
                          (data-field :subinstruments base :transpose))
            pitch (if (and (:reader-ft2 player) (= 11 transposed))
                    (get-field voices chn :note) transposed)
            sample (data-field :subinstruments base :sample)]
        (do
          ;; An IT row with a note takes the voice back into its sample's
          ;; *sustain* loop: `read_event_it` clears `NOTE_SAMPLE_RELEASE` when
          ;; `reset_susloop && ev.note`, so a key-off's release lasts only until
          ;; the next note — and never across a tone portamento, which is why
          ;; this is here and not in `reset-row-state`
          ;; (`portamento_after_keyoff.it`). It has to come *before* the sample
          ;; is read, because that is where the loop is chosen. Every other
          ;; reader resets the sample release with the rest of the note state.
          (if (:reader-it player)
            (do (set-field! voices chn :note-flags
                            (bit-and (get-field voices chn :note-flags)
                                     (bit-not (if (= 1 toneporta) 143 1167))))
                0.0)
            0.0)
          (set-field! voices chn :ins instrument)
          (set-field! voices chn :gvl (data-field :subinstruments base :global-volume))
          ;; IT's filter starting point (`read_event_it`): an instrument's
          ;; `ifc`/`ifr` carry their enable bit in the top half, so a byte at
          ;; `0x80` or above sets the cutoff to `(byte - 0x80) * 2` while a
          ;; lower one leaves the previous value ("No change"). The envelope
          ;; starts disabled (`0x100`), and a note that is not a tone
          ;; portamento lets a computed cutoff of 127 switch the filter off
          ;; (`filter-can-disable`, `filter-reset.it`).
          (if (:reader-it player)
            (let [ifc (data-field :subinstruments base :initial-filter-cutoff)
                  ifr (data-field :subinstruments base :initial-filter-resonance)]
              (do
                (set-field! voices chn :filter-envelope 256)
                (set-field! voices chn :filter-can-disable 1)
                (if (< 127 ifc)
                  (do (set-field! voices chn :filter-cutoff (* 2 (- ifc 128))) 0.0)
                  0.0)
                (if (< 127 ifr)
                  (do (set-field! voices chn :filter-resonance (* 2 (- ifr 128))) 0.0)
                  0.0)
                0.0))
            0.0)
          (set-field! voices chn :key key)
          (set-field! voices chn :sample sample)
          (set-field! voices chn :note pitch)
          ;; The finetune a subinstrument carries arrives with the note
          ;; (`set_effect_defaults`), except under ProTracker, where
          ;; `select-instrument` reads it with the instrument.
          (if (not (:quirk-protractor player))
            (do (set-field! voices chn :finetune (data-field :subinstruments base :finetune)) 0.0)
            0.0)
          ;; A tone portamento's period is *not* the note's: `set_period` leaves
          ;; `xc->period` alone while the portamento slides, and only
          ;; `fix_period` recentres it — and that runs when the note changes the
          ;; sample (so the channel is re-centred on the new key rather than
          ;; sliding the old pitch into it), only for a same-instrument change
          ;; (`not_same_smp`), and only when the subinstrument's action is
          ;; *continue* (`read_event_it`'s `not_same_smp` branch, D76). Every
          ;; other note keeps the assignment below.
          (if (= 1 toneporta)
            (if (and (= previous-ins instrument)
                     (= 1 (data-field :subinstruments base :nna)))
              (do (set-field! voices chn :period
                              (state-period-of player pitch (get-field voices chn :finetune)))
                  0.0)
              0.0)
            (do (set-field! voices chn :period
                            (state-period-of player pitch (get-field voices chn :finetune)))
                0.0))
          ;; Taking a sample clears the voice's *looped* state
          ;; (`libxmp_mixer_setpatch` clears `SAMPLE_LOOP`), which is what lets
          ;; a full-repeat sample play its whole length again on the new note.
          ;; The release re-reads below deliberately do not: the reference
          ;; keeps the bit there (`libxmp_mixer_release` only sets
          ;; `VOICE_RELEASE`).
          (set-field! voices chn :looped 0)
          (read-sample voices chn sample)
          ;; A note restarts the oscillators: `set_effect_defaults` sets both
          ;; phases to zero whenever a row brings a pitch and a subinstrument
          ;; with it, so a vibrato on a new note starts in phase rather than
          ;; wherever the last one left it. The *waveform* is not reset with
          ;; them — a tracker sets that once and plays.
          (set-field! voices chn :vib :phase 0)
          (set-field! voices chn :trem :phase 0)

          ;; Instrument vibrato carries its phase; the note sets its wave,
          ;; depth and sweep, and the rate the reference quarters.
          (set-field! voices chn :insvib :type (data-field :subinstruments base :vibrato-waveform))
          (set-field! voices chn :insvib :depth (data-field :subinstruments base :vibrato-depth))
          (set-field! voices chn :insvib :rate
                      (bit-shift-right (+ (data-field :subinstruments base :vibrato-rate) 2) 2))
          (set-field! voices chn :insvib-sweep (data-field :subinstruments base :vibrato-sweep))
          ;; The random swing this note drew, if its subinstrument asks for one:
          ;; the low half of `rvv` is a volume variation in percent, the high
          ;; half a pan variation in eighths (`libxmp`'s `(sub->rvv & 0xff)` and
          ;; `>> 8`, drawn in that order from one generator).
          (let [rv (data-field :subinstruments base :random-variation)
                volume-swing (bit-and rv 0xff)
                pan-swing (min 64 (bit-shift-right rv 8))]
            (do
              (set-field! voices chn :rvv
                          (if (< 0 volume-swing)
                            (random-value player (+ 1 (min 100 volume-swing)))
                            0))
              (set-field! voices chn :rpv
                          (if (< 0 pan-swing)
                            ;; A pan effect discards the swing, not its draw.
                            (let [draw (random-value player (+ 1 pan-swing))]
                              (if (= 1 (get-field voices chn :pan-set-row))
                                0 (- draw (bit-shift-right pan-swing 1))))
                            0))
              0.0))
          ;; The row's offset — or zero, which a reversed voice reads as the
          ;; sample's end. This runs after the row's effects, because the note
          ;; is read last here and `FX_REVERSE` is one of those effects.
          (seek-voice player voices chn (note-offset player voices chn))
          ;; The instrument's own fade rate — and, like the instrument number
          ;; itself, only a row that *names* an instrument updates it
          ;; (`ft2_instrument_fade_update.xm`, whose row 10 plays a note through
          ;; the remembered instrument and keeps the last named one's rate). An
          ;; instrument the module does not have has FT2's own default, `0x80`
          ;; doubled into the reference's units.
          (if (< 0 ins)
            (do (set-field! voices chn :ins-fade
                            (if (= 1 (instrument-valid? player ins))
                              (data-field :instruments (- ins 1) :fadeout)
                              256))
                0.0)
            0.0)
          ;; IT carries envelopes within an instrument only. A change resets
          ;; the old instrument's positions before adopting the new one.
          (if (and (:reader-it player) (< 0 previous-ins) (not= previous-ins instrument))
            (do (set-field! voices chn :v-idx -1)
                (set-field! voices chn :p-idx -1)
                (set-field! voices chn :f-idx -1) 0.0) 0.0)
          ;; A note *with* an instrument resets the note's own state machine:
          ;; the fade-out back to unity, the release and fade flags cleared
          ;; (1155 is `NOTE_FADEOUT | NOTE_RELEASE | NOTE_SUSEXIT`), and the
          ;; envelopes restarted — unless one carries (`libxmp`'s
          ;; `reset_envelopes_carry`). FT2 resets it on a *delayed* row too,
          ;; which is what `ft2_delay_envelope_*.xm` measure; every other
          ;; reader resets only with the instrument.
          (if (or (:reader-it player) (and (< 0 ins) (not (:reader-ft2 player))))
            (reset-row-state player voices chn note ins)
            0.0)
          ;; `libxmp`'s `anticlick()` on a new note: the voice's gain ramps up
          ;; from silence over the first eighth of the tick rather than
          ;; starting at the new volume, which is what keeps a note from
          ;; clicking — and what a whole-module render showed first, as a
          ;; reference that begins each note quietly and a kernel that did not.
          (set-field! voices chn :gain-left 0.0)
          (set-field! voices chn :gain-right 0.0)
          ;; The faithful mixer mode's own ramp state: `libxmp`'s `anticlick()`
          ;; zeroes `old_vl` too (D66).
          (set-field! voices chn :gain-old-left 0)
          (set-field! voices chn :gain-old-right 0)
          ;; And the other half of `anticlick()`: the note this one replaces
          ;; keeps sounding as a decaying tail through the new tick's first
          ;; eighth. `arm-gains` arms it from the voice's own last output,
          ;; which only it can still see by the time the tick's frames run.
          (set-field! voices chn :anticlick-pending 1)
          (set-field! voices chn :active
                      (if (and (:quirk-ft2-bugs player)
                               (<= (get-field voices chn :length) (get-field voices chn :offset)))
                        0 1))
          0.0))
      (do
        ;; ft2-note-patch has already published the key and instrument: an
        ;; invalid mapping silences it without erasing a valid instrument.
        (set-field! voices chn :active 0)
        0.0))))

(dsp/defn set-volume
  "`FX_VOLSET`: the pattern's own volume, clamped to the module's base — 64 for
  every format this kernel plays so far.

  Under FT2 this is also a *new volume* in the reference's sense (`SET(NEW_VOL)`
  in `set_channel_volume`), which sets the tremor counter's suppress bit: a row
  that sets a volume overrides a running tremor for that row
  (`ft2_tremor_reset.xm`, whose `Cxx` rows are how the tremor is brought back)."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name value :type :int}]
  (do
    (set-field! voices chn :volume (max 0 (min 64 value)))
    (if (:reader-ft2 player)
      (do (set-field! voices chn :tremor-count
                      (bit-or (get-field voices chn :tremor-count) 64))
          0.0)
      0.0)
    0.0))

(dsp/defn apply-instrument-defaults
  "The volume, pan and finetune a subinstrument hands a channel — `libxmp`'s
  `set_channel_volume` and `set_channel_pan` on one — plus the two ways a reader
  asks for them.

  `base` is the subinstrument offset, or -1 for a channel that has none, and
  what that means is the reader's: FT2 gives the channel nothing to play and the
  centre pan (\"active sample defaults\"), while the others leave both alone
  (`silent?`). `pan?` is whether this reader touches the pan here at all — IT
  does only when the row plays a note, MOD and S3M have their own guard — and
  `finetune?` is whether the finetune arrives with the *instrument* rather than
  with the note, which is ProTracker's rule."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name base :type :int} {:name pan? :type :int}
   {:name finetune? :type :int} {:name silent? :type :int}]
  (do
    (if (<= 0 base)
      (do (set-volume player voices chn (data-field :subinstruments base :volume)) 0.0)
      (if (= 1 silent?)
        (do (set-volume player voices chn 0) 0.0)
        0.0))
    (if (<= 0 base)
      (let [pan (data-field :subinstruments base :pan)]
        (if (and (= 1 pan?) (<= 0 pan))
          (do (set-field! voices chn :pan (- pan 0x80)) 0.0)
          0.0))
      (if (and (= 1 silent?) (= 1 pan?))
        (do (set-field! voices chn :pan 0) 0.0)
        0.0))
    (if (and (= 1 finetune?) (<= 0 base))
      (do (set-field! voices chn :finetune (data-field :subinstruments base :finetune)) 0.0)
      0.0)
    0.0))

(dsp/defn select-instrument
  "The instrument half of an event: which instrument the channel now has, and
  the volume, pan and finetune the row's instrument hands it (P13c2c).

  `libxmp` runs this *before* the row's volume column and effects, and the order
  is audible rather than tidy: the column's or `Cxx`'s volume wins over the
  instrument's, `8xx`'s pan wins over the subinstrument's, and a `9xx` on the
  note's own row wins over the offset a named instrument resets. Only a row that
  *names* an instrument reads one — a note with no `ins` plays the channel's
  current instrument and leaves the volume and pan where the last one put them.

  The readers disagree in three places, and each disagreement is a tracker:

  * **Which instrument a row's defaults come from.** MOD, S3M and IT read the
    one the row names. FT2 reads the channel's own, because FastTracker adopts
    an instrument only when a valid note arrives with it: a row with an `ins`
    and no note re-applies the *current* instrument's defaults and remembers the
    number for the next note (`:old-ins`).
  * **What an instrument row without a note does.** In IT it replays the
    channel's current key through the new instrument — an instrument number on
    its own is a sample trigger. The other readers leave the playing voice
    alone.
  * **An instrument the module does not have.** IT ignores the row's note, MOD
    cuts the channel (unless ProTracker, which queues the empty sample to arrive
    at the loop's end instead), S3M ignores the number and plays the note with
    the instrument the channel already has, and FT2 cuts the channel when the
    note arrives.

  Returns 0 for \"the row's own note is to be played\", 1 for \"the row has
  replayed the channel's current key\" and 2 for \"the note is ignored\"."
  {:return-type :int}
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name note :type :int} {:name ins :type :int}
   {:name toneporta :type :int}]
  (if (= 0 ins)
    0
    (let [previous (get-field voices chn :ins)
          protracker (if (:quirk-protractor player) 1 0)
          valid (instrument-valid? player ins)
          key-cut (if (or (= 130 note) (< 0 (bit-and (get-field voices chn :note-flags) 256))) 1 0)
          plays (if (and (< 0 note) (< note 129) (= 0 toneporta)) 1 0)
          ;; The key a row reads an instrument at: its own note's, or the
          ;; channel's when the row has no note to give it.
          key (if (= 1 plays) (- note 1) (get-field voices chn :key))
          base (if (= 1 valid) (subinstrument-of player ins key) -1)
          ;; FT2 reads the defaults of the instrument the *channel* has, since
          ;; an instrument number reaches it only with a note — which is this
          ;; row's instrument and key when the row brings a note, and the ones
          ;; the channel already has when it does not.
          current (if (:reader-ft2 player)
                    (if (= 1 plays)
                      (subinstrument-of player (if (< 0 ins) ins (get-field voices chn :old-ins))
                                        key)
                      (subinstrument-of player previous (get-field voices chn :key)))
                    -1)
          status (if (= 0 valid)
                   (if (:reader-st3 player) 0 2)
                   (if (and (:reader-it player)
                            (= 0 note)
                            (= 0 key-cut)
                            (not= previous ins))
                     1
                     0))]
      (do
        ;; `libxmp_read_event` remembers the instrument a row *names* — the
        ;; guard is `if (e->ins != 0)` — and it is what FT2's instrument-less
        ;; notes adopt. A row that names nothing must leave it alone, or the
        ;; memory is erased by exactly the rows that need it.
        (if (< 0 ins)
          (do (set-field! voices chn :old-ins ins) 0.0)
          0.0)
        (if (and (:reader-it player) (not (:quirk-virtual player)) (= 0 valid))
          (do (set-volume player voices chn 0) 0.0) 0.0)
        ;; An instrument the module does not have. Two of the readers cut the
        ;; channel here, before the note ever arrives.
        (if (and (= 0 valid)
                 (or (and (:reader-ft2 player) (= 1 plays))
                     (and (:reader-mod player) (= 0 protracker))))
          (do (set-field! voices chn :active 0) 0.0)
          0.0)
        ;; MOD, S3M and IT adopt the row's instrument — IT always, the others
        ;; unless a tone portamento is running. FT2 adopts it with the note.
        (if (and (= 1 valid) (not (:reader-ft2 player)) (or (:reader-it player) (= 0 toneporta)))
          (do (set-field! voices chn :ins ins) 0.0)
          0.0)
        ;; A named instrument restarts the sample offset, before the row's
        ;; effects; IT clears the low half of it after the row instead.
        (if (and (= 1 valid) (not (:reader-ft2 player)) (not (:reader-it player)))
          (do (set-field! voices chn :offset 0) 0.0)
          0.0)
        ;; The volume, pan and finetune the row's instrument hands the channel.
        (if (or (= 1 valid) (:reader-ft2 player))
          (if (:reader-ft2 player)
            (apply-instrument-defaults player voices chn current 1 0 1)
            (apply-instrument-defaults player voices chn (if (and (:reader-it player) (= 0 note) (= 1 key-cut))
                                                           (subinstrument-of player previous key) base)
                                       (if (:reader-it player) plays (if (= 129 note) 0 1))
                                       (if (:reader-mod player) protracker 0)
                                       0))
          0.0)
        status))))

(dsp/defn set-pan
  "`FX_SETPAN`, whose parameter is an unsigned byte and whose centre is 128.

  A pan the *module* sets also drops the note's random pan variation — from
  `storlek_20`, where a module that pans a channel wants that pan and not the
  swing its instrument asked for."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name value :type :int}]
  (do
    (set-field! voices chn :pan (- (max 0 (min 255 value)) 0x80))
    (set-field! voices chn :surround (= 0 1))
    (set-field! voices chn :rpv 0)
    (set-field! voices chn :pan-set-row 1)
    0.0))

(dsp/defn set-offset
  "Remember 9xx/Oxx independently of the seek. FT2 only commits the memory
  on a triggering note; IT also exposes this byte to a later MIDI macro."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name value :type :int} {:name note :type :int}]
  (let [param (if (= 0 value) (get-field voices chn :offset-memory) value)]
    (do
      (if (not (:quirk-ft2-bugs player))
        (do (set-field! voices chn :offset-memory param) 0.0) 0.0)
      (set-field! voices chn :offset-row 1)
      (if (< 0 note)
        (do (set-field! voices chn :offset
                        (+ (bit-and (get-field voices chn :offset) -65536) (* param 256)))
            0.0) 0.0))))

;; ---------------------------------------------------------------------------
;; The row's effect state
;; ---------------------------------------------------------------------------
;;
;; `libxmp` splits a row's work in two. `read_event` reads one event into the
;; channel's effect state — what the functions below do, on the row — and
;; `play_channel` runs *every tick* over that state to produce the values the
;; mixer reads (`tick`). So the flags and memories a row sets are not the row's:
;; a vibrato continued without a parameter is a flag a later tick still tests,
;; and `EFFECT_MEMORY`'s recall is why a slide with a zero parameter slides.

(dsp/defn set-flag
  "Set one effect flag in the channel's `:fx` word. The bits are `libxmp`'s own
  (`libxmp/src/player.h`), spelled where they are used because a DSP body cannot
  name a Clojure def: `TONEPORTA` is `1 << 2`, `PITCHBEND` `1 << 3`,
  `FINE_BEND` `1 << 7`."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name flag :type :int}]
  (do (set-field! voices chn :fx (bit-or (get-field voices chn :fx) flag)) 0.0))

(dsp/defn flag-set?
  "Whether the channel's `:fx` word holds `flag`, as `libxmp`'s `TEST` — an
  `:int`, because the language has no boolean arithmetic."
  {:return-type :int}
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name flag :type :int}]
  (if (= flag (bit-and (get-field voices chn :fx) flag)) 1 0))

(dsp/defn clear-flag
  "Clear one effect flag from the channel's `:fx` word — `libxmp`'s `RESET`.
  The row read needs it for the tremor: `read_row` clears that flag on every
  FT2 row, delayed or not, where `reset-row` clears the whole word only once an
  event is actually read (`ft2_tremor_delay.xm`)."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name flag :type :int}]
  (do (set-field! voices chn :fx
                  (bit-and (get-field voices chn :fx) (bit-not flag)))
      0.0))

(dsp/defn set-arpeggio
  "`FX_ARPEGGIO`: the three-note cycle `libxmp` keeps in `xc->arpeggio.val`, of
  which the first is always zero — the note the row already plays.

  The cycle's *count* is not reset here: `set_effect_defaults` restarts it at
  every row, before the row's own effect runs, which is `omkamra.xmp.voices`'
  `reset-row` below."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int}]
  ;; A module whose arpeggio has *memory* (`QUIRK_ARPMEM`: S3M's `Jxy`, which IT
  ;; shares) keeps the cycle it has when the parameter is zero, so a bare `J00`
  ;; is not an arpeggio of nothing.
  (if (or (not (:quirk-arpeggio-mem player)) (< 0 fxp))
    (do
      (set-field! voices chn :arp-1 (bit-shift-right (bit-and fxp 0xf0) 4))
      (set-field! voices chn :arp-2 (bit-and fxp 0x0f))
      (set-field! voices chn :arp-size 3)
      0.0)
    0.0))

(dsp/defn arpeggio-value
  "The arpeggio offset for this tick, and the cycle advances.

  `libxmp`'s `arpeggio()`: the table is read at the count and the count wraps,
  so the three notes fall on consecutive ticks and a row shorter than three
  ticks does not complete the cycle — the reference's behaviour rather than a
  bug of this kernel's. A channel with no arpeggio has `size` 1 and a zero
  table, so this is zero and the count stays zero.

  A module with the `:ft2-bugs` quirk does not walk that cycle at all: it counts
  the frames *back from the end of the row* (`libxmp`'s `ft2_arpeggio`), so the
  two notes fall in the order low, high on the row's second and third ticks —
  which is what an XM's `037` sounds like, and not what a MOD's `037` does."
  {:return-type :int}
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int}]
  (if (not (:quirk-ft2-bugs player))
    (let [count-value (get-field voices chn :arp-count)
          size (get-field voices chn :arp-size)
          value (if (= 0 count-value)
                  0
                  (if (= 1 count-value)
                    (get-field voices chn :arp-1)
                    (get-field voices chn :arp-2)))]
      (do (set-field! voices chn :arp-count (mod (+ count-value 1) size)) value))
    (let [low (get-field voices chn :arp-1)
          high (get-field voices chn :arp-2)]
      (if (and (= 0 low) (= 0 high))
        0
        (if (= 0 (:frame player))
          0
          (let [back (- (:speed player) (mod (:frame player) (:speed player)))]
            (if (= 16 back)
              0
              (if (< 16 back)
                high
                (let [slot (mod back 3)]
                  (if (= 0 slot) 0 (if (= 1 slot) low high)))))))))))

(dsp/defn reached-target
  "A tone portamento arrived: on the target, no longer sliding.

  Only ProTracker forgets the target. FT2 can pick it up after a new note."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name target :type :float}]
  (do
    (set-field! voices chn :period target)
    (set-field! voices chn :porta-dir 0)
    (set-field! voices chn :fx (bit-and (get-field voices chn :fx) (bit-not 4)))
    (if (:quirk-protractor player) (do (set-field! voices chn :porta-target -1.0) 0) 0)
    0.0))

(dsp/defn tone-porta-step
  "`update_frequency`'s tone portamento: move the period toward the target by
  `porta.slide` a tick, stopping *on* it rather than past it."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int}]
  (let [target (get-field voices chn :porta-target)
        slide (int->float (get-field voices chn :porta-slide))]
    (if (< 0.0 target)
      (if (< 0 (get-field voices chn :porta-dir))
        (let [next (+ (get-field voices chn :period) slide)]
          (if (<= target next)
            (reached-target player voices chn target)
            (do (set-field! voices chn :period next) 0.0)))
        (let [next (- (get-field voices chn :period) slide)]
          (if (<= next target)
            (reached-target player voices chn target)
            (do (set-field! voices chn :period next) 0.0))))
      0.0)))

(dsp/defn update-frequency
  "This tick's pitch slides, on the *base* period, and the range a ProTracker
  module keeps it in.

  `libxmp`'s `update_frequency`, in its order: a plain bend and a tone
  portamento never run on a row's first tick — they would move again on every
  repeat of a pattern delay — while a *fine* bend runs only there, and the
  range clamp runs on *every* tick, because a slide that leaves the range is
  held at it rather than refused. Nothing here computes a final period;
  `process-frequency` does that, from what this leaves behind."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name first :type :int}]
  (do
    (if (= 0 first)
      (do
        (if (= 1 (flag-set? voices chn 8))
          (do
            (set-field! voices chn :period
                        (+ (get-field voices chn :period)
                           (int->float (get-field voices chn :freq-slide))))
            ;; ProTracker keeps a plain bend and a tone portamento in step: the
            ;; target follows what the bend did (`QUIRK_PROTRACK`).
            (if (:quirk-protractor player)
              (do (set-field! voices chn :porta-target (get-field voices chn :period)) 0.0)
              0.0)
            0.0)
          0.0)
        (if (= 1 (flag-set? voices chn 4))
          (tone-porta-step player voices chn)
          0.0))
      (do
        (if (= 1 (flag-set? voices chn 128))
          (do (set-field! voices chn :period
                          (+ (get-field voices chn :period)
                             (get-field voices chn :freq-fslide)))
              0.0)
          0.0)
        0.0))
    ;; `PERIOD_LINEAR`: a linear tracker's periods live between zero and
    ;; `MAX_PERIOD_L` (0x1e00, 7680), a range so wide that only a slide past
    ;; either end notices — but the reference clamps, so this does too. The two
    ;; clamps are exclusive: a file has one period type.
    (if (= 1 (bit-and (:flags player) 1))
      (do (set-field! voices chn :period
                      (max 0.0 (min 7680.0 (get-field voices chn :period))))
          0.0)
      0.0)
    ;; `PERIOD_MODRNG`: an Amiga tracker's periods live inside the MOD note
    ;; range, so a slide that would leave it stops at the edge — which is why a
    ;; ProTracker portamento down from C-4 does nothing at all. The bounds move
    ;; with the voice's finetune, as the reference's do (`MIN_NOTE_MOD` is 48,
    ;; `MAX_NOTE_MOD` 83, and a note number is what `period-of` takes).
    ;;
    ;; A channel with no note has no period to clamp: the reference never
    ;; reaches this for one, because `play_channel` returns for an inactive
    ;; voice before any of the pitch work.
    (if (and (< 0 (bit-and (:flags player) 8))
             (< 0.0 (get-field voices chn :period)))
      (do (set-field! voices chn :period
                      (max (period-of 83 (get-field voices chn :finetune))
                           (min (period-of 48 (get-field voices chn :finetune))
                                (get-field voices chn :period))))
          0.0)
      0.0)
    0.0))

(dsp/defn update-volume
  "This tick's volume slides, on the *base* volume, and the global volume's.

  `libxmp`'s `update_volume`: a plain slide runs on every tick but a row's first
  (`p->frame % p->speed`, so a pattern delay restarts the test), a fine one only
  there, and both clamp at the end. The global volume lives on the *player* —
  every channel that carries a global slide moves the same one — while the slide
  itself, and its memory, are the channel's."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name row-first :type :int}]
  (do
    ;; `row-first` is 1 on the first tick of a row (or of a pattern-delay
    ;; repeat of it), which is when a *fine* slide happens.
    ;;
    ;; A *plain* slide happens on every other tick — unless the module says
    ;; otherwise, which is SoundTracker 3.00's volume behaviour (the file's
    ;; `S3M_ST300_VOLS` flag, read as `:vol-in-all` at load time): then it
    ;; happens on the row's first tick too and does not skip one at each row
    ;; boundary (`pattern_loop_st301.s3m`). The two branches are independent
    ;; `if`s in the reference, so a quirk module does both on that tick.
    (if (or (= 0 row-first) (:quirk-vol-in-all player))
      (do
        (if (= 1 (flag-set? voices chn 1048576))
          (do (set! (:global-volume player) (+ (:global-volume player)
                                               (get-field voices chn :gvol-slide)))
              0.0)
          0.0)
        (if (= 1 (flag-set? voices chn 1))
          (do (set-field! voices chn :volume
                          (+ (get-field voices chn :volume)
                             (get-field voices chn :vol-slide)))
              0.0)
          0.0)
        (if (= 1 (flag-set? voices chn 8192))
          (do (set-field! voices chn :volume
                          (+ (get-field voices chn :volume)
                             (get-field voices chn :vol-slide-2)))
              0.0)
          0.0)
        0.0)
      0.0)
    ;; A *fine* slide runs only on that first tick, and under `:vol-in-all` the
    ;; plain one has already run beside it.
    (if (= 1 row-first)
      (do
        (if (= 1 (flag-set? voices chn 64))
          (do (set-field! voices chn :volume
                          (+ (get-field voices chn :volume)
                             (get-field voices chn :vol-fslide)))
              0.0)
          0.0)
        (if (and (= 0 (:repeating player)) (= 1 (flag-set? voices chn 33554432)))
          (do (set-field! voices chn :volume
                          (+ (get-field voices chn :volume)
                             (get-field voices chn :vol-fslide-2)))
              0.0)
          0.0)
        (if (= 1 (flag-set? voices chn 1048576))
          (do (set! (:global-volume player) (+ (:global-volume player)
                                               (get-field voices chn :gvol-fslide)))
              0.0)
          0.0)
        0.0)
      0.0)
    (set-field! voices chn :volume (max 0 (min 64 (get-field voices chn :volume))))
    (set! (:global-volume player)
          (max 0 (min (:gvol-base player) (:global-volume player))))
    0.0))

(dsp/defn update-pan
  "This tick's panning slide, on the *base* pan: a plain slide (`pan.slide`, which
  is the low nibble minus the high one, so a positive value slides one way) on
  every tick but a row's first, `pan.fslide` only there."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name first :type :int}]
  (if (= 1 (flag-set? voices chn 2))
    (do
      (set-field! voices chn :pan
                  (if (= 0 first)
                    (+ (get-field voices chn :pan) (get-field voices chn :pan-slide))
                    (+ (get-field voices chn :pan) (get-field voices chn :pan-fslide))))
      (set-field! voices chn :pan (max -128 (min 127 (get-field voices chn :pan))))
      0.0)
    0.0))

;; ---------------------------------------------------------------------------
;; The low-frequency oscillators
;; ---------------------------------------------------------------------------
;;
;; `libxmp`'s `struct lfo` is `{type, rate, depth, phase}`: a 64-entry table a
;; phase indexes, a rate the phase advances by, and a depth the value is scaled
;; by. Vibrato, tremolo and panbrello (P13b4) are three of them, and each has
;; its own — which is why the functions below come in pairs rather than taking
;; *which* oscillator to work on: a DSP callee returns a scalar, so a pair of
;; values would have to be a tuple of floats and read worse than the names do.

(dsp/defn lfo-modulation
  "`libxmp`'s `libxmp_lfo_get` for a plain (MOD, S3M and IT) waveform: the phase
  addresses a 64-entry table and the value is scaled by the depth.

  The sine is ProTracker's table, and it is *computed* rather than stored:
  `trunc(255 sin(2π i / 64))` reproduces all 64 of its values — the table is a
  truncated sine, not a rounded one — and none of them is within a hundredth of
  the next integer, so the last bit of a target's `sin` cannot move one. An
  oscillator with no rate is silent whatever its depth, which is the reference's
  own first check.

  The remaining waveforms are `libxmp`'s, and two of them are the *reader's*:
  the ramp down (`255 - 8i`), a square, and the random one, which needs the
  deterministic PRNG the plan puts with the IT work (P13c).

  `libxmp_lfo_get` dispatches on the reader as well as on the waveform. An S3M's
  or an IT's square (`get_lfo_st3`, which IT shares) is `255/0` where a MOD's or
  an FT2's is `255/-255`, and FT2's *vibrato* ramp (`get_lfo_ft2`) is the MOD
  ramp upside down — a half-turn of phase and `8i - 255` — while its tremolo
  keeps the MOD one. `is-vibrato` is the flag that picks the FT2 ramp apart."
  {:return-type :int}
  [{:name player :struct state/player-state} {:name phase :type :int} {:name waveform :type :int} {:name depth :type :int}
   {:name rate :type :int} {:name is-vibrato :type :int}]
  (if (= 0 rate)
    0
    (* depth
       (if (= 0 waveform)
         (float->int (* 255.0 (sin (* 6.283185307179586
                                      (/ (int->float phase) 64.0)))))
         (if (= 1 waveform)
           (if (and (:reader-ft2 player) (= 1 is-vibrato))
             (- (bit-shift-left (bit-and (+ phase 32) 63) 3) 255)
             (- 255 (bit-shift-left phase 3)))
           (if (= 2 waveform)
             (if (or (:reader-st3 player) (:reader-it player))
               (if (< phase 32) 255 0)
               (if (< phase 32) 255 -255))
             (if (= 3 waveform)
               (- (random-value player 512) 256)
               0)))))))

(dsp/defn insvib-offset
  "The offset an *instrument's own* vibrato contributes to this tick's period:
  `libxmp`'s `xc->insvib`, which a note brings with it rather than an effect.

  Two things make it different from the effect vibrato beside it. Its depth is
  divided by a *sweep* — `(1 + sweep)` — which starts large and shrinks by two
  every tick, so a note begins with a wide vibrato that settles. And its rate is
  the instrument's own `(vra + 2) >> 2`, set at the note rather than by a row.

  The oscillator is read before it moves, which is the reference's order."
  {:return-type :float}
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int}]
  (/ (int->float (* (get-field voices chn :insvib :depth)
                    (lfo-modulation player (get-field voices chn :insvib :phase)
                                    (get-field voices chn :insvib :type)
                                    1
                                    (get-field voices chn :insvib :rate)
                                    1)))
     (* 4096.0 (+ 1.0 (int->float (get-field voices chn :insvib-sweep))))))

(dsp/defn advance-lfo
  "`libxmp`'s `libxmp_lfo_update`: the phase moves by the rate and wraps at the
  table's 64 entries. `which` is 0 for vibrato, 1 for tremolo."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name which :type :int} {:name rate :type :int}]
  (if (= 0 which)
    (do (set-field! voices chn :vib :phase
                    (bit-and (+ (get-field voices chn :vib :phase) rate) 63))
        0.0)
    (do (set-field! voices chn :trem :phase
                    (bit-and (+ (get-field voices chn :trem :phase) rate) 63))
        0.0)))

(dsp/defn vibrato-offset
  "The vibrato's contribution to this tick's period, in period units (`libxmp`
  divides its table by `1 << 9`, or twice that in IT new-effects mode), and the oscillator advances.

  On a row's first tick a MOD neither applies the vibrato nor moves the
  oscillator: that is `QUIRK_PROTRACK`'s half of `process_frequency`, and it is
  what makes a vibrato restart in phase on the row that names it."
  {:return-type :int}
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name first :type :int}]
  (let [protracker (if (:quirk-protractor player) 1 0)]
    (if (= 1 (flag-set? voices chn 16))
      (let [value (if (or (= 0 first) (= 0 protracker))
                    ;; The value is read where the phase points and the phase
                    ;; moves *afterwards* (`libxmp`'s `lfo_get` then `lfo_update`),
                    ;; which is why the second tick of a vibrato row is its first
                    ;; modulated one.
                    (lfo-modulation player (get-field voices chn :vib :phase)
                                    (get-field voices chn :vib :type)
                                    (get-field voices chn :vib :depth)
                                    (get-field voices chn :vib :rate)
                                    1)
                    0)]
        (do
          ;; The advance answers to a different quirk than the value does
          ;; (`!first || VIBALL`, which is IT's and P13c's).
          (if (or (= 0 first) (:quirk-vib-in-all player)) (advance-lfo voices chn 0 (get-field voices chn :vib :rate)) 0.0)
          (let [vib (float->int (/ (int->float value) (if (:quirk-vib-half player) 1024.0 512.0)))]
            (if (:quirk-vib-inverse player) (- 0 vib) vib))))
      0)))

(dsp/defn tremolo-offset
  "The tremolo's contribution to this tick's volume, in volume units (`libxmp`
  divides its table by `1 << 6`), and the oscillator advances — on a row's first
  tick, for a MOD, neither happens."
  {:return-type :int}
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name first :type :int}]
  (let [protracker (if (:quirk-protractor player) 1 0)]
    (if (= 1 (flag-set? voices chn 32))
      (let [value (if (or (= 0 first) (= 0 protracker))
                    (lfo-modulation player (get-field voices chn :trem :phase)
                                    (get-field voices chn :trem :type)
                                    (get-field voices chn :trem :depth)
                                    (get-field voices chn :trem :rate)
                                    0)
                    0)]
        (do
          (if (or (= 0 first) (:quirk-vib-in-all player)) (advance-lfo voices chn 1 (get-field voices chn :trem :rate)) 0.0)
          (float->int (/ (int->float value) 64.0))))
      0)))

(dsp/defn panbrello-offset
  "The panbrello's contribution to this tick's pan, in pan units (`libxmp`
  divides its table by `1 << 9`), and the oscillator advances.

  The advance is on the row's *first* tick — the opposite of vibrato's — while
  the value is applied on every tick, which is what the reference's
  `process_pan` does with the two."
  {:return-type :int}
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name first :type :int}]
  (if (= 1 (flag-set? voices chn 524288))
    (let [value (lfo-modulation player (get-field voices chn :panb :phase)
                                (get-field voices chn :panb :type)
                                (get-field voices chn :panb :depth)
                                (get-field voices chn :panb :rate)
                                0)]
      (do
        (if (= 1 first)
          (do (set-field! voices chn :panb :phase
                          (bit-and (+ (get-field voices chn :panb :phase)
                                      (get-field voices chn :panb :rate))
                                   63))
              0.0)
          0.0)
        (float->int (/ (int->float value) 512.0))))
    0))

(dsp/defn set-lfo
  "`SET_LFO_NOTZERO`: a parameter of zero leaves an oscillator's depth and rate
  alone, because the row's own memory has already replaced a zero parameter with
  the remembered one and a *remembered* zero is no parameter at all. `scale` is
  converts the depth nibble to LFO units (vibrato ×4, panbrello ×16)."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name which :type :int} {:name depth :type :int}
   {:name rate :type :int} {:name scale :type :int}]
  (if (= 0 which)
    (do
      (if (< 0 depth)
        (do (set-field! voices chn :vib :depth (* scale depth)) 0.0)
        0.0)
      (if (< 0 rate)
        (do (set-field! voices chn :vib :rate rate) 0.0)
        0.0)
      0.0)
    (if (= 2 which)
      (do (if (< 0 depth) (do (set-field! voices chn :panb :depth (* scale depth)) 0) 0)
          (if (< 0 rate) (do (set-field! voices chn :panb :rate rate) 0) 0)
          0.0)
      (do
        (if (< 0 depth)
          (do (set-field! voices chn :trem :depth (* scale depth)) 0.0)
          0.0)
        (if (< 0 rate)
          (do (set-field! voices chn :trem :rate rate) 0.0)
          0.0)
        0.0))))

(dsp/defn set-lfo-waveform
  "`E4x`/`E7x`/`E8x`: the waveform an oscillator uses from now on. It is *not*
  per row — a tracker sets it once and plays — which is why it is a field of its
  own and not part of the row's flags."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name which :type :int} {:name waveform :type :int}]
  (if (= 0 which)
    (do (set-field! voices chn :vib :type (bit-and waveform 3)) 0.0)
    (if (= 2 which)
      (do (set-field! voices chn :panb :type (bit-and waveform 3)) 0.0)
      (do (set-field! voices chn :trem :type (bit-and waveform 3)) 0.0))))

(dsp/defn recall-vibrato
  "`FX_VIBRATO`'s parameter, or the remembered one."
  {:return-type :int}
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int}]
  (if (= 0 fxp)
    (get-field voices chn :vib :memory)
    (do (set-field! voices chn :vib :memory fxp) fxp)))

(dsp/defn recall-tremolo
  "`FX_TREMOLO`'s parameter, or the remembered one."
  {:return-type :int}
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int}]
  (if (= 0 fxp)
    (get-field voices chn :trem :memory)
    (do (set-field! voices chn :trem :memory fxp) fxp)))

(dsp/defn filter-coefficients
  "`libxmp_filter_setup`: the three coefficients of IT's resonant two-pole
  low-pass, as the *ratios* the reference scales by `1 << 22` for its
  fixed-point mixer (`filter.c`). The cutoff maps `[0, 255]` to
  `110 * 2^(cutoff/48 + 0.25)` Hz, clamped to Nyquist; the damping is
  `d = 10^(-3i/320) * (r + 1) - 1`, which is `filter.c`'s stored table's own
  formula, so the table is computed here rather than carried."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name cutoff :type :int} {:name resonance :type :int}]
  (let [fs (:rate player)
        fc0 (* 110.0 (pow 2.0 (+ (/ (int->float (max 0 (min 255 cutoff))) 48.0)
                                 0.25)))
        fc (min fc0 (/ fs 2.0))
        r (/ fs (* 2.0 3.141592653589793 fc))
        d (- (* (pow 10.0 (/ (* -3.0 (int->float (bit-shift-right
                                                  (max 0 (min 255 resonance))
                                                  1)))
                             320.0))
                (+ r 1.0))
             1.0)
        e (* r r)
        denom (+ 1.0 d e)]
    (do
      (set-field! voices chn :filter-a0 (/ 1.0 denom))
      (set-field! voices chn :filter-b0 (/ (+ d e e) denom))
      (set-field! voices chn :filter-b1 (/ (- 0.0 e) denom))
      0.0)))

(dsp/defn process-filter
  "IT's resonant filter, set up once a tick at the tail of `process_frequency`.
  The cutoff is the instrument's, scaled by the pitch envelope when that
  envelope is a *filter* (`:filter`); the whole thing is gated on the module's
  quirk. The coefficients are set only while the filter is live (`cutoff <
  254`, or any resonance, or the note's first tick); once a cutoff of 255 meets
  no resonance the *previous* pair stands and the mixer's own bypass reads it
  (`mixer.c`: `cutoff >= 0xfe && resonance == 0`)."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name frq-envelope :type :int} {:name filter-env :type :int}]
  (if (not (:quirk-filter player))
    0.0
    (let [envelope (if (= 1 filter-env)
                     (if (< frq-envelope 254)
                       (do (set-field! voices chn :filter-envelope frq-envelope)
                           frq-envelope)
                       (get-field voices chn :filter-envelope))
                     (get-field voices chn :filter-envelope))
          cutoff (if (= 1 filter-env)
                   (min 255 (bit-shift-right (* (get-field voices chn :filter-cutoff)
                                                envelope)
                                             8))
                   (min 255 (get-field voices chn :filter-cutoff)))
          resonance (max 0 (min 255 (get-field voices chn :filter-resonance)))]
      (if (or (< cutoff 254) (< 0 resonance)
              (= 1 (get-field voices chn :filter-can-disable)))
        (do
          (set-field! voices chn :filter-can-disable 0)
          (set-field! voices chn :filter-vcutoff cutoff)
          (set-field! voices chn :filter-vresonance resonance)
          (filter-coefficients player voices chn cutoff resonance))
        0.0))))

(dsp/defn process-frequency
  "Apply vibrato before converting to integer pitch bend, then add the
  arpeggio and pitch envelope. A filter envelope changes cutoff instead."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name first :type :int}]
  (let [base (envelope-base  (get-field voices chn :ins) 2)
        flags (get-field voices chn :note-flags)]
    (do
      (set-field! voices chn :f-idx
                  (update-envelope player base (get-field voices chn :f-idx)
                                   (if (= 0 (bit-and flags 2)) 0 1)
                                   (if (= 0 (bit-and flags 512)) 0 1)))
      (let [arp (arpeggio-value player voices chn)
            insvib (insvib-offset player voices chn)
            _sweep (do (set-field! voices chn :insvib :phase
                                   (bit-and (+ (get-field voices chn :insvib :phase)
                                               (get-field voices chn :insvib :rate))
                                            63))
                       (set-field! voices chn :insvib-sweep
                                   (if (< 1 (get-field voices chn :insvib-sweep))
                                     (- (get-field voices chn :insvib-sweep) 2)
                                     0))
                       0.0)
            ;; The instrument's vibrato is in period units, like an effect's,
            ;; and the reference adds both to the period before bending it.
            period (+ (get-field voices chn :period)
                      (int->float (vibrato-offset player voices chn first))
                      insvib)
            frq-envelope (envelope-value  base (get-field voices chn :f-idx) 0)
            filter-env? (if (= 1 (envelope-flag?  base 8)) 1 0)
            note (get-field voices chn :note)
            base-bend (period-to-bend player note period)
            ;; FT2 arpeggios discard fractional slides, then put the
            ;; sample's own finetune back. They stop at key 108.
            ft2-arp (and (:quirk-ft2-bugs player) (not= 0 arp))
            adjusted (if ft2-arp
                       (+ (- base-bend (rem base-bend 12800))
                          (* 100 (get-field voices chn :finetune)))
                       base-bend)
            semitones (if ft2-arp (min arp (- 108 note)) arp)
            bend (+ adjusted (* 12800 semitones) (if (= 1 filter-env?) 0 (* 128 frq-envelope)))]
        (do
          (set-field! voices chn :pitchbend (bit-shift-right bend 7))
          (set-period player voices chn (mix-period note bend))
          (process-filter player voices chn frq-envelope filter-env?))))))

(dsp/defn tremor-multiplier
  "`tremor_ft2` / `tremor_s3m`: one while the voice sounds, zero while the tremor
  cuts it. The two readers differ in three ways, and a module that measures it is
  a module that asks for the other one.

  **The counter's cycle** is the same arithmetic in both: it carries an on bit
  (its high bit) and counts down, and the state is read from whether that bit
  survives — which is why the *off* phase lasts one tick longer than `down`
  suggests and the on phase one shorter than `up`.

  **FT2 leaves the counter alone on the row's first tick** (`p->frame != 0`) and
  clears `TREMOR_SUPPRESS` as it updates; every other reader updates on every
  tick.

  **FT2 tests the suppress bit as well as the on bit**, so a note that has just
  begun — or a row that has just set a volume — sounds even though the counter
  is sitting at zero (`ft2_tremor_reset.xm`)."
  {:return-type :int}
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name first :type :int}]
  (if (:reader-ft2 player)
    ;; FT2: the counter only *moves* while the effect is running, but the state
    ;; it is left in cuts the voice whether or not it still is — the test is
    ;; outside the `TEST(TREMOR)` guard in `tremor_ft2`, so a tremor that has
    ;; counted itself out silences the channel until a note or a volume sets one
    ;; of the two bits again (`ft2_tremor_reset.xm`'s rows 2 and 3).
    (do
      (if (= 1 (flag-set? voices chn 134217728))
        (if (= 0 first)
          (do
            (set-field! voices chn :tremor-count
                        (bit-and (get-field voices chn :tremor-count) (bit-not 64)))
            (let [count-value (get-field voices chn :tremor-count)]
              (if (= 0 count-value)
                (do (set-field! voices chn :tremor-count
                                (bit-or (get-field voices chn :tremor-up) 128))
                    0.0)
                (if (= 128 count-value)
                  (do (set-field! voices chn :tremor-count
                                  (get-field voices chn :tremor-down))
                      0.0)
                  (do (set-field! voices chn :tremor-count (- count-value 1)) 0.0))))
            0.0)
          0.0)
        0.0)
      (if (= 0 (bit-and (get-field voices chn :tremor-count) 192)) 0 1))
    (if (= 1 (flag-set? voices chn 134217728))
      (do
        (let [count-value (get-field voices chn :tremor-count)]
          (if (= 0 count-value)
            (do (set-field! voices chn :tremor-count
                            (bit-or (get-field voices chn :tremor-up) 128))
                0.0)
            (if (= 128 count-value)
              (do (set-field! voices chn :tremor-count (get-field voices chn :tremor-down))
                  0.0)
              0.0)))
        (set-field! voices chn :tremor-count (- (get-field voices chn :tremor-count) 1))
        (if (= 0 (bit-and (bit-not (get-field voices chn :tremor-count)) 128)) 1 0))
      1)))

(dsp/defn process-volume
  "The volume the mixer plays this tick — and, around it, the note's own state
  machine: `libxmp`'s `process_volume`, which is where the fade-out, the volume
  envelope and a note's end live.

  Every step of the reference's order is observable, and the first is a *file*
  fact. Whether a released note fades is decided per reader: an IT fades only
  when there is no volume envelope or the envelope loops (`:keyoff-fade`, from
  `jeff93.it`), FT2 does not fade an envelope-less note at all, and everyone else
  *clears* the fade-out when such a note is released. Then the envelope moves a
  tick and is read: its last point can end the note outright when it is zero, and
  `:env-fade` starts the fade-out when it is not. Then the fade steps, by the
  instrument's own rate. And last the number a frame info and the mixer see is
  computed — the base volume with the tremolo added, the tremor cutting it, the
  fade-out, the envelope and an IT instrument's own gain multiplied in."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name first :type :int}]
  (let [base (envelope-base  (get-field voices chn :ins) 0)
        flags (get-field voices chn :note-flags)
        release (if (= 0 (bit-and flags 2)) 0 1)
        key-off (if (= 0 (bit-and flags 512)) 0 1)
        it-mode (if (not (:quirk-keyoff-fade player)) 0 1)
        ft2-mode (if (:reader-ft2 player) 1 0)
        fading (if (= 1 it-mode)
                 (if (= 1 release)
                   (if (or (= 0 (envelope-on?  base)) (= 1 (envelope-flag?  base 4))) 1 0)
                   0)
                 (if (= 0 ft2-mode) (if (= 1 release) 1 0) 0))
        ;; A reader that is neither IT nor FT2, with no envelope and a released
        ;; note, clears the fade-out rather than stepping it.
        _clear (if (and (= 0 it-mode) (= 0 ft2-mode) (= 0 (envelope-on?  base)) (= 1 release))
                 (do (set-field! voices chn :fadeout 0) 0.0)
                 0.0)
        _index (do (set-field! voices chn :v-idx
                               (update-envelope player base (get-field voices chn :v-idx)
                                                release key-off))
                   0.0)
        envelope (envelope-value  base (get-field voices chn :v-idx) 64)
        at-end (envelope-at-end?  base (get-field voices chn :v-idx))
        ;; The envelope's last point decides what the *note* does: zero ends it,
        ;; anything else only ends the envelope.
        _end (if (not= 0 at-end)
               (do
                 (if (= 0 envelope)
                   (do (set-field! voices chn :note-flags
                                   (bit-or (get-field voices chn :note-flags) 4))
                       0.0)
                   0.0)
                 (set-field! voices chn :note-flags
                             (bit-or (get-field voices chn :note-flags) 16))
                 0.0)
               0.0)
        _env-fade (if (= 1 (envelope-fade  base (get-field voices chn :v-idx)))
                    (if (:quirk-env-fade player)
                      (do (set-field! voices chn :note-flags
                                      (bit-or (get-field voices chn :note-flags) 1))
                          0.0)
                      0.0)
                    0.0)
        _decide (if (or (= 1 fading)
                        (= 1 (bit-and (get-field voices chn :note-flags) 1)))
                  (do (set! fading 1) 0.0)
                  0.0)
        _fade (if (= 1 fading)
                (if (< (get-field voices chn :ins-fade) (get-field voices chn :fadeout))
                  (do (set-field! voices chn :fadeout
                                  (- (get-field voices chn :fadeout)
                                     (get-field voices chn :ins-fade)))
                      0.0)
                  (do (set-field! voices chn :fadeout 0)
                      (set-field! voices chn :note-flags
                                  (bit-or (get-field voices chn :note-flags) 4))
                      0.0))
                0.0)
        ;; Keep the mixer's four extra bits. Global volume is applied here,
        ;; in channel order (a later channel can slide it within this tick).
        ;; Then comes `QUIRK_INSVOL`: an IT instrument's own volume
        ;; and its subinstrument's global volume level scale the note
        ;; (`(finalvol * instrument->vol * xc->gvl) >> 12`), which is what takes
        ;; a channel to 40 of 64 on a module whose instrument volume is 40 and
        ;; whose sample plays at 64.
        ;; An IT's random volume swing, applied to the base *before* the
        ;; tremolo, as `finalvol = xc->volume * (100 - xc->rvv) / 100` is.
        base-volume (if (:reader-it player)
                      (trunc-div (* (get-field voices chn :volume)
                                    (- 100 (get-field voices chn :rvv)))
                                 100)
                      (get-field voices chn :volume))
        faded (bit-shift-right (* (tremor-multiplier player voices chn first)
                                  (max 0 (min 64 (+ base-volume
                                                    (tremolo-offset player voices chn first))))
                                  (get-field voices chn :fadeout))
                               6)
        factor (trunc-div (* envelope (:global-volume player)
                             (get-field voices chn :channel-volume)) (:gvol-base player))
        info (bit-shift-right (* factor faded) 18)
        scaled (if (:quirk-ins-vol player)
                 (trunc-div (* info
                               (data-field :instruments
                                           (- (get-field voices chn :ins) 1) :volume)
                               (get-field voices chn :gvl))
                            4096)
                 info)]
    (do (set-field! voices chn :mix-vol scaled)
        (set-field! voices chn :final-volume (trunc-div scaled 16))
        ;; `libxmp`'s `xc->macro.finalvol`, which is the same number this has
        ;; before the published `>> 4`: a macro's `u` nibble reads it next tick.
        (set-field! voices chn :macro-finalvol scaled)
        0.0)))

(dsp/defn process-pan
  "The pan the mixer plays this tick: the base, the panbrello added, the *pan
  envelope* and the clamp.

  The envelope's contribution is the reference's odd one: `(pan_envelope - 32) *
  (128 - |pan|) / 32`, so a centred channel swings the whole width for a full
  envelope while a hard-panned one has no pan left for an envelope to move — at
  `pan` of ±128 the factor is zero, which is what keeps an Amiga module's
  hard-panned channels hard-panned."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name first :type :int}]
  (let [base (envelope-base  (get-field voices chn :ins) 1)
        flags (get-field voices chn :note-flags)
        pan (get-field voices chn :pan)
        ;; Read once: the panbrello's LFO advances when it is read, and both
        ;; `macro-notepan` and the published pan need it (`libxmp` calls
        ;; `libxmp_lfo_get` once and uses the value twice).
        panbrello (panbrello-offset player voices chn first)]
    (do
      (set-field! voices chn :p-idx
                  (update-envelope player base (get-field voices chn :p-idx)
                                   (if (= 0 (bit-and flags 2)) 0 1)
                                   (if (= 0 (bit-and flags 512)) 0 1)))
      ;; `libxmp`'s `xc->macro.notepan`, which a macro's `x` nibble reads next
      ;; tick: libxmp adds 0x80 to its already unsigned pan.val.
      (set-field! voices chn :macro-notepan (+ pan panbrello 256))
      (set-field! voices chn :final-pan
                  ;; A surround voice publishes a *centred* pan however it is
                  ;; otherwise panned, because its sides are a difference and not
                  ;; a pan (`libxmp`'s `finalpan = 0` in `update_pan`, before the
                  ;; `+0x80` the published column adds).
                  (if (get-field voices chn :surround)
                    0
                    (max -128
                         (min 127
                              (+ pan
                                 panbrello
                                 (trunc-div (* (- (envelope-value  base (get-field voices chn :p-idx) 32) 32)
                                               (- 128 (if (< pan 0) (- 0 pan) pan)))
                                            32)
                               ;; An IT's random pan swing is an offset in
                               ;; eighths, added before the clamp.
                                 (if (:reader-it player)
                                   (* (get-field voices chn :rpv) 4)
                                   0))))))
      0.0)))

(dsp/defn retrig-addend
  "The `s` of `libxmp`'s retrigger table (`rval`): what a retrigger adds to the
  volume before the multiplication."
  {:return-type :int}
  [{:name type :type :int}]
  (if (= 0 type)
    0
    (if (= 1 type)
      -1
      (if (= 2 type)
        -2
        (if (= 3 type)
          -4
          (if (= 4 type)
            -8
            (if (= 5 type)
              -16
              (if (= 9 type)
                1
                (if (= 10 type)
                  2
                  (if (= 11 type)
                    4
                    (if (= 12 type)
                      8
                      (if (= 13 type) 16 0))))))))))))

(dsp/defn retrig-multiplier
  "The `m` of the same table: a *cut* is the type whose multiplier is zero."
  {:return-type :int}
  [{:name type :type :int}]
  (if (= 6 type)
    2
    (if (= 14 type) 3 (if (= 15 type) 2 (if (= 16 type) 0 1)))))

(dsp/defn retrig-divisor
  "The `d` of the same table."
  {:return-type :int}
  [{:name type :type :int}]
  (if (= 6 type) 3 (if (= 7 type) 2 (if (= 14 type) 2 1))))

(dsp/defn retrig-volume
  "`rval`'s adjustment, in the reference's order and arithmetic: add, multiply,
  divide — the last two in integers, because a table entry that scales a volume
  by two thirds has to land on a whole one."
  {:return-type :int}
  [{:name type :type :int} {:name volume :type :int}]
  (float->int
   (/ (int->float (* (+ volume (retrig-addend type)) (retrig-multiplier type)))
      (int->float (retrig-divisor type)))))

(dsp/defn retrigger
  "`play_channel`'s retrigger and note cut: the count runs down and, when it
  fires, the voice starts again at the note's offset and its volume takes the
  adjustment the type names. A type of 16 or more is a *cut* instead — the
  reference's own table ends with it, and it is the volume that reaches nothing
  while the note ends."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int}]
  (if (= 1 (flag-set? voices chn 262144))
    (let [left (- (get-field voices chn :retrig-count) 1)]
      (if (if (:quirk-s3m-retrig player) (<= left 0) (= 0 left))
        (do
          ;; A *cut* is the same table entry with a multiplier of zero, and the
          ;; volume reaching nothing is the whole of it: the reference marks the
          ;; note ended but the voice keeps its place and keeps advancing, which
          ;; is why nothing here touches `:active`.
          (if (< (get-field voices chn :retrig-type) 16)
            (do (seek-voice player voices chn 0) (set-field! voices chn :anticlick-pending 1) 0.0)
            (set-note-flag voices chn 4))
          (set-field! voices chn :volume
                      (retrig-volume (get-field voices chn :retrig-type)
                                     (get-field voices chn :volume)))
          (set-field! voices chn :retrig-count (get-field voices chn :retrig-val))
          (if (< 0 (get-field voices chn :retrig-limit))
            (do (set-field! voices chn :retrig-limit
                            (- (get-field voices chn :retrig-limit) 1))
                (if (= 0 (get-field voices chn :retrig-limit))
                  (do (set-field! voices chn :fx
                                  (bit-and (get-field voices chn :fx) (bit-not 262144)))
                      0.0)
                  0.0))
            0.0))
        (do (set-field! voices chn :retrig-count left) 0.0)))
    0.0))

(dsp/defn set-macro
  "`FX_MACRO` (`Zxx`): the value the channel's macro runs with, and the
  `MIDI_MACRO` flag that makes the tick execute it. `libxmp` clears any smooth
  slide, so a plain `Zxx` abandons a `ZBx` in progress."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int}]
  (do
    (set-flag voices chn 268435456)
    (set-field! voices chn :macro-val (int->float fxp))
    (set-field! voices chn :macro-slide 0.0)
    0.0))

(dsp/defn set-macro-active
  "`FX_MACRO_SET` (`SFx`): which *parametered* macro a `Zxx` below `0x80`
  runs."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int}]
  (do (set-field! voices chn :macro-active (bit-and fxp 0x0f)) 0.0))

(dsp/defn set-macro-smooth
  "`FX_MACROSMOOTH` (`ZBx`): a macro whose value slides to `fxp` over the row.
  Only a value below `0x80` can slide, so a fixed macro cannot be reached this
  way."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int}]
  (if (and (< 0 (:speed player)) (< (get-field voices chn :macro-val) 128.0))
    (do
      (set-flag voices chn 268435456)
      (set-field! voices chn :macro-target (int->float fxp))
      (set-field! voices chn :macro-slide
                  (/ (- (int->float fxp) (get-field voices chn :macro-val))
                     (int->float (:speed player))))
      0.0)
    0.0))

;; ---------------------------------------------------------------------------
;; The IT MIDI macro interpreter (`execute_midi_macro`, D63)
;; ---------------------------------------------------------------------------
;;
;; `libxmp` parses a macro as MIDI bytes: two hex nibbles make a byte, a handful
;; of letters stand for live channel values, and `F0 F0 <0|1>` is an internal
;; filter command. The packer has already turned the letters and hex digits into
;; the nibble-token stream (`omkamra.xmp.pack`), so this walks tokens; the live
;; values are the one part only the kernel can compute.

(dsp/defn midi-velocity
  "`midi_nibble`'s `v`: `(gvol * volume * mastervol * gvl * insvol) >> 24`,
  clamped to 1..127, with `0x40` standing in for an instrument's own volume when
  the channel has none. The factors are `libxmp`'s `uint32` product; a signed
  32-bit DSP int can wrap where a value never does in practice."
  {:return-type :int}
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int}]
  (let [ins (get-field voices chn :ins)
        ins-vol (if (< 0 ins)
                  (data-field :instruments (- ins 1) :volume)
                  64)
        product (* (get-field voices chn :gvl)
                   (* (get-field voices chn :channel-volume)
                      (* (get-field voices chn :volume)
                         (* (:global-volume player) ins-vol))))]
    (max 1 (min 127 (unsigned-bit-shift-right product 24)))))

(dsp/defn midi-live-byte
  "The byte a *live* macro token computes. The token numbering is
  `omkamra.xmp.pack/midi-live-tokens` offset by `midi-live-base`, and
  `kernel_test` binds the two so a reordering cannot pass silently. `:nibble-zero`
  (`c`) is handled by `midi-nibble`, because it yields one nibble and no byte."
  {:return-type :int}
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name token :type :int} {:name param :type :int}]
  (let [result 0]
    (if (= 16 token) (set! result param) 0)
    (if (= 17 token) (set! result (bit-and (get-field voices chn :key) 0x7f)) 0)
    (if (= 18 token) (set! result chn) 0)
    (if (= 19 token)
      (set! result (get-field voices chn :offset-memory))
      0)
    (if (= 20 token) (set! result (get-field voices chn :reverse)) 0)
    (if (= 21 token) (set! result (midi-velocity player voices chn)) 0)
    (if (= 22 token)
      (set! result (max 1 (min 127 (bit-shift-right (get-field voices chn :macro-finalvol) 3))))
      0)
    (if (= 23 token)
      (set! result (max 0 (min 127 (bit-shift-right (get-field voices chn :macro-notepan) 1))))
      0)
    (if (= 24 token)
      (set! result (max 0 (min 127 (bit-shift-right (+ 128 (get-field voices chn :final-pan)) 1))))
      0)
    result))

(dsp/defn midi-nibble
  "`midi_nibble`: one nibble from the macro, or -1 at its end. The cursor and the
  one-nibble lookahead a live byte leaves behind live on the player, since only
  one macro runs at a time."
  {:return-type :int}
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name param :type :int}]
  (let [buffered (:macro-buffer player)]
    (if (<= 0 buffered)
      (do (set! (:macro-buffer player) -1) buffered)
      (let [done 0
            result -1]
        (while (= 0 done)
          (let [pos (:macro-pos player)
                token (data-load :midi-macros pos)]
            (if (< token 0)
              (do (set! done 1) 0)
              (do
                (set! (:macro-pos player) (+ pos 1))
                (if (< token 16)
                  (do (set! result token) (set! done 1) 0)
                  (if (= 26 token)
                    ;; `c`: one nibble of 0, no byte and no lookahead.
                    (do (set! result 0) (set! done 1) 0)
                    (let [byte (midi-live-byte player voices chn token param)]
                      (do
                        (set! (:macro-buffer player) (bit-and byte 0xf))
                        (set! result (bit-shift-right (bit-and byte 0xf0) 4))
                        (set! done 1)
                        0))))))))
        result))))

(dsp/defn midi-byte
  "`midi_byte`: two nibbles as a byte, or -1 when the macro ends inside one."
  {:return-type :int}
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name param :type :int}]
  (let [high (midi-nibble player voices chn param)
        low (midi-nibble player voices chn param)]
    (if (and (<= 0 high) (<= 0 low))
      (bit-or (bit-shift-left high 4) low)
      -1)))

(dsp/defn set-midi-filter
  "`apply_midi_macro_effect`: kind 0 sets the cutoff to `value << 1`, kind 1 the
  resonance; any other kind does nothing."
  {:return-type :float}
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name kind :type :int} {:name value :type :int}]
  (if (= 0 kind)
    (do (set-field! voices chn :filter-cutoff (bit-shift-left value 1)) 0.0)
    (if (= 1 kind)
      (do (set-field! voices chn :filter-resonance (bit-shift-left value 1)) 0.0)
      0.0)))

(dsp/defn execute-midi-macro
  "`execute_midi_macro`: walk the token stream at `base`, applying the internal
  `F0 F0 <0|1>` filter commands and resetting the filter on a realtime status
  (`0xfa`/`0xfc`/`0xff`). The C compares `byte` *after* it may have read the
  second byte, so a `F0` that starts something other than `F0`/`F1` tests the
  second byte for the realtime reset, and `F0 F1` can never reach an effect."
  {:return-type :float}
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name base :type :int} {:name param :type :int}]
  (do
    (set! (:macro-pos player) base)
    (set! (:macro-buffer player) -1)
    (let [done 0]
      (while (= 0 done)
        (let [byte (midi-byte player voices chn param)
              cmd -1
              ended 0]
          (do
            (if (< byte 0) (set! ended 1) 0)
            (if (= 0xf0 byte)
              (do
                (set! byte (midi-byte player voices chn param))
                (if (< byte 0) (set! ended 1) 0)
                (if (or (= 0xf0 byte) (= 0xf1 byte))
                  (set! cmd (bit-and byte 0xf))
                  0))
              0)
            (if (< cmd 0)
              (if (or (= 0xfa byte) (= 0xfc byte) (= 0xff byte))
                (do (set-midi-filter voices chn 0 127) (set-midi-filter voices chn 1 0) 0.0)
                0.0)
              (let [cmd-byte (midi-byte player voices chn param)
                    value (midi-byte player voices chn param)]
                (do
                  (if (or (< cmd-byte 0) (< value 0)) (set! ended 1) 0)
                  (if (< cmd-byte 0)
                    0.0
                    (if (or (<= 0x80 (bit-or cmd-byte (bit-shift-left cmd 8)))
                            (<= 0x80 value))
                      0.0
                      (do (set-midi-filter voices chn cmd-byte value) 0.0))))))
            (if (= 1 ended) (set! done 1) 0)
            0.0)))
      0.0)))

(dsp/defn run-default-macro
  "The engine's half of `execute_midi_macro` for a file with **no macro
  table** — `libxmp`'s own defaults, which `it_channel_filter.it` uses: a value
  of `0x80..0x8f` is a resonance of `(val - 0x80) << 4`, and a value below
  `0x80` under parameter macro 0 is a cutoff of `val << 1` (the effect shifts
  once more). A value with no default, or any value under another parameter
  macro, does nothing."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int}]
  (let [val (float->int (get-field voices chn :macro-val))]
    (if (<= 128 val)
      (if (< val 144)
        (do (set-field! voices chn :filter-resonance (bit-shift-left (- val 128) 4))
            0.0)
        0.0)
      (if (= 0 (get-field voices chn :macro-active))
        (do (set-field! voices chn :filter-cutoff (bit-shift-left val 1)) 0.0)
        0.0))))

(dsp/defn run-macro
  "Run the macro a `Zxx`/`ZBx` selected: the module's own table when it has one,
  `libxmp`'s built-in defaults when it has none (D63).

  The table is what makes a file's `SF1` a *resonance* rather than the nothing
  the default path does: a fixed value (`>= 0x80`) indexes the 128 fixed macros
  that follow the sixteen parametered ones, and a value below `0x80` indexes the
  `SFx` macro the channel selected. The offsets are
  `midi-param-count * midi-macro-size` = 512 and `midi-macro-size` = 32."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int}]
  (let [val (float->int (get-field voices chn :macro-val))]
    (if (:midi-macros player)
      (if (<= 128 val)
        (execute-midi-macro player voices chn (+ 512 (* (- val 128) 32)) val)
        (execute-midi-macro player voices chn (* (get-field voices chn :macro-active) 32) val))
      (run-default-macro voices chn))))

(dsp/defn update-midi-macro
  "`update_midi_macro`, run at the top of the tick before any `process_*`
  because it moves the cutoff and resonance `process_frequency` reads. It runs
  whatever the voice's state, which is why `tick` calls it before its own
  `active` guard. A non-smooth macro executes on the row's first tick only; a
  smooth one slides every tick and executes when it gets there."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int}]
  (if (or (not (:quirk-filter player))
          (= 0 (flag-set? voices chn 268435456)))
    0.0
    (if (not= 0.0 (get-field voices chn :macro-slide))
      (do
        (if (< 0.0 (get-field voices chn :macro-slide))
          (let [value (min (+ (get-field voices chn :macro-val)
                              (get-field voices chn :macro-slide))
                           (get-field voices chn :macro-target))]
            (do
              (set-field! voices chn :macro-val value)
              (if (<= (get-field voices chn :macro-target) value)
                (do (set-field! voices chn :macro-slide 0.0) 0.0)
                0.0)))
          (let [value (max (+ (get-field voices chn :macro-val)
                              (get-field voices chn :macro-slide))
                           (get-field voices chn :macro-target))]
            (do
              (set-field! voices chn :macro-val value)
              (if (<= value (get-field voices chn :macro-target))
                (do (set-field! voices chn :macro-slide 0.0) 0.0)
                0.0))))
        (run-macro player voices chn))
      (if (= 0 (:frame player))
        (run-macro player voices chn)
        0.0))))

(dsp/defn tick
  "One channel's tick, in `play_channel`'s order.

  First the counters that act on their own — the retrigger and the note cut —
  then the slides, which move the base values, and last the finals the mixer
  reads, computed from what the slides left behind.

  `first` is the row's *first* tick, which is what a fine slide, a vibrato and a
  panbrello ask about; `row-first` is the first tick of each repeat of the row,
  which is what the volume slides ask about — a pattern delay restarts the
  count, and `libxmp` spells the difference as `p->frame % p->speed`.

  A voice with nothing to play runs none of it. `play_channel` opens by clearing
  the volume it publishes and returns `VIRT_INVALID` before the retrigger, the
  key-off countdown and every slide — so a channel that has been cut, or whose
  sample has ended, or that never had a note at all, reports no volume and keeps
  the period and pan it last had, which is what the reference's own dumps show."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name first :type :int} {:name row-first :type :int}]
  (do
    (set-field! voices chn :final-volume 0)
    (set-field! voices chn :mix-vol 0)
    ;; IT's macro runs before every `process_*` and before the `active` guard
    ;; (`play_channel` calls it "regardless of the current voice state").
    (update-midi-macro player voices chn)
    ;; A voice beyond the module's channels is one a replaced note left behind,
    ;; and `libxmp_virt_cstat` reports *its own* action where a module channel
    ;; reports `VIRT_ACTIVE`: that action is what releases the envelope or
    ;; starts the fade-out this tick, and on the row's first tick it is what
    ;; silences a voice the module asked to cut. It is written into the flags
    ;; rather than threaded through the `process_*` calls the reference passes it
    ;; to: `process-volume` reads those same bits, and the row can never clear
    ;; them here, because the row does not address a pooled voice at all (D73).
    (if (and (:quirk-virtual player) (<= (:channels player) chn))
      (let [action (get-field voices chn :act)]
        (do
          (if (= 2 action) (set-note-flag voices chn 2) 0.0)
          (if (= 3 action) (set-note-flag voices chn 1) 0.0)
          (if (and (= 1 first) (<= action 0) (< 0 (get-field voices chn :active)))
            (do (free-voice voices chn) 0.0)
            0.0)))
      0.0)
    (if (< 0 (get-field voices chn :active))
      (do
        ;; IT's tempo slide, which `play_channel` walks *before* the retrigger:
        ;; one step per tick, not on the row's first.
        (if (and (:reader-it player)
                 (= 0 first)
                 (= 1 (flag-set? voices chn 2097152)))
          (do (set! (:bpm player)
                    (max 32 (min 255 (+ (:bpm player) (:tempo-slide player)))))
              0.0)
          0.0)
        (retrigger player voices chn)
        ;; `Kxx`'s countdown, which `play_channel` walks before the tick's own
        ;; slides and which fires once, on the tick it reaches zero.
        (if (< 0 (get-field voices chn :keyoff))
          (do
            (set-field! voices chn :keyoff (- (get-field voices chn :keyoff) 1))
            (if (= 0 (get-field voices chn :keyoff)) (delayed-keyoff player voices chn) 0.0))
          0.0)
        ;; A released sustain loop gives way to the sample's own loop. That is
        ;; `libxmp_mixer_release`'s `VOICE_RELEASE`: `play_channel` calls it
        ;; every tick with `TEST_NOTE(NOTE_SAMPLE_RELEASE)`, and the mixer's
        ;; next `adjust_voice_end` then picks `lps`/`lpe` instead of the
        ;; sustain range. Here the loop is a voice field rather than a mixer
        ;; decision, so the header is read again — which is idempotent and
        ;; leaves the position alone, as `adjust_voice_end` does.
        (if (and (< 0 (bit-and (get-field voices chn :note-flags) 1024))
                 (:reader-ft2 player)
                 (< 0 (bit-and (get-field voices chn :flags) 32)))
          (do (read-sample voices chn (get-field voices chn :sample)) 0.0)
          0.0)
        (update-volume player voices chn row-first)
        (update-frequency player voices chn first)
        (update-pan voices chn first)
        (process-volume player voices chn first)
        (process-frequency player voices chn first)
        (process-pan player voices chn first)
        ;; libxmp_virt_setvol retires silent pool voices, discharging their
        ;; last mixed frame instead of leaking a slot or cutting abruptly.
        (if (and (<= (:channels player) chn) (= 0 (get-field voices chn :mix-vol)))
          (free-voice voices chn) 0.0)
        ;; `play_channel`'s last act before it records the position: an escape
        ;; from a sustain loop *becomes* a release, one tick later than the
        ;; key-off that asked for it. The escape bit lasts until the note is
        ;; reset, the release bit is what `process-volume` reads — and this is
        ;; why a key-off that escapes a sustain is heard a tick after one that
        ;; does not (`NoteOff_nosuck.it`).
        (if (< 0 (bit-and (get-field voices chn :note-flags) 128))
          (do (set-note-flag voices chn 2) 0.0)
          0.0)
        0.0)
      ;; VIRT_INVALID still runs volume slides, notably global ones.
      (if (< chn (:channels player)) (update-volume player voices chn row-first) 0.0))
    ;; The key-off flag lasts exactly one tick: `xmp_play_frame` clears it for
    ;; every channel once the tick's frames are mixed, which is what makes the
    ;; IT envelope's sustain-loop escape a one-tick event.
    (set-field! voices chn :note-flags
                (bit-and (get-field voices chn :note-flags) (bit-not 512)))
    0.0))

;; ---------------------------------------------------------------------------
;; The row
;; ---------------------------------------------------------------------------

(dsp/defn recall-volume
  "`FX_VOLSLIDE`'s parameter, or the remembered one — recalled *into* the effect,
  which is why a zero parameter re-enters `fx_volslide` rather than stopping."
  {:return-type :int}
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int}]
  (if (= 0 fxp)
    (get-field voices chn :vol-memory)
    (do (set-field! voices chn :vol-memory fxp) fxp)))

(dsp/defn set-volume-slide
  "`fx_volslide`: what a volume slide does this row.

  A non-zero high nibble slides *up* by it, otherwise the low nibble slides down
  — a MOD's convention. `QUIRK_VOLPDN` reads them the other way round, and only
  when the low nibble is *zero* does the high one win there; a module with it is
  one whose tracker gave the down half priority (Skaven's 2nd reality's `D7`,
  which a MOD would slide up by 7).

  Then the S3M correction: a parameter with a `0xf` nibble anywhere in it is not
  a slide at all but a *fine* one, and it happens on the row's first tick only
  (`pattern_loop_st301.s3m`, whose `D0F` slides fifteen the first tick and then
  holds). The reference gates this on `QUIRK_FINEFX`, which every S3M has."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int}]
  (let [parameter (recall-volume voices chn fxp)]
    (if (< 0 parameter)
      (let [high (bit-shift-right (bit-and parameter 0xf0) 4)
            low (bit-and parameter 0x0f)
            slide (if (:quirk-vol-down player)
                    (if (< 0 low) (- 0 low) high)
                    (if (< 0 high) high (- 0 low)))]
        (if (and (:quirk-fine-fx player) (< 0 high) (< 0 low) (or (= 15 high) (= 15 low)))
          ;; Mixed nibbles go directly to the fine slide. DFF is up.
          (do (set-flag voices chn 64)
              (set-field! voices chn :vol-fslide (if (= 15 low) high (- 0 low))) 0.0)
          (do
            (set-flag voices chn 1)
            (set-field! voices chn :vol-slide slide)
            ;; D0F/DF0 also slide on tick zero.
            (if (and (:quirk-fine-fx player) (or (= 15 high) (= 15 low)))
              (do (set-flag voices chn 64) (set-field! voices chn :vol-fslide slide) 0.0)
              0.0))))
      0.0)))

(dsp/defn recall-volume-2
  "The volume *column*'s effect memory: `libxmp`'s `xc->vol.memory2`, which the
  column's four slides share with each other and which the effect column's `Dxy`
  does not touch."
  {:return-type :int}
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int}]
  (if (= 0 fxp)
    (get-field voices chn :vol-memory-2)
    (do (set-field! voices chn :vol-memory-2 fxp) fxp)))

(dsp/defn set-nibble-volume-slide-2
  "`FX_VOLSLIDE_2`: the XM volume column's plain slide, whose two nibbles read
  the MOD way (high up, low down) and whose zero parameter does nothing at all —
  it is the one slide with no memory."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int}]
  (if (< 0 fxp)
    (let [high (bit-shift-right (bit-and fxp 0xf0) 4)
          low (bit-and fxp 0x0f)]
      (do (set-flag voices chn 8192)
          (set-field! voices chn :vol-slide-2 (if (< 0 high) high (- 0 low)))
          0.0))
    0.0))

(dsp/defn set-column-volume-slide
  "`FX_VSLIDE_UP_2`/`FX_VSLIDE_DN_2`: IT's `Cxx`/`Dxx`, which name their own
  direction and share one memory."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int} {:name down :type :int}]
  (let [parameter (recall-volume-2 voices chn fxp)]
    (do (set-flag voices chn 8192)
        (set-field! voices chn :vol-slide-2
                    (if (= 0 down) parameter (- 0 parameter)))
        0.0)))

(dsp/defn set-column-fine-volume-slide
  "`FX_F_VSLIDE_UP_2`/`FX_F_VSLIDE_DN_2`: the same for the fine pair
  (`Axx`/`Bxx`), which runs on the row's first tick and nowhere else — unlike
  the effect column's fine slide, not even on a pattern delay's repeats
  (`OpenMPT FineVolColSlide.it`)."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int} {:name down :type :int}]
  (let [parameter (recall-volume-2 voices chn fxp)]
    (do (set-flag voices chn 33554432)
        (set-field! voices chn :vol-fslide-2
                    (if (= 0 down) parameter (- 0 parameter)))
        0.0)))

(dsp/defn recall-fine-volume
  "A *fine* volume slide's parameter, or its remembered one — one memory per
  direction, as the fine portamentos have."
  {:return-type :int}
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name value :type :int} {:name down :type :int}]
  (if (= 0 value)
    (if (= 0 down)
      (get-field voices chn :fine-vol-up-memory)
      (get-field voices chn :fine-vol-down-memory))
    (if (= 0 down)
      (do (set-field! voices chn :fine-vol-up-memory value) value)
      (do (set-field! voices chn :fine-vol-down-memory value) value))))

(dsp/defn set-fine-volume-slide
  "`EAx`/`EBx`: a volume slide that happens once, on the row's first tick."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name value :type :int} {:name down :type :int}]
  (let [parameter (recall-fine-volume voices chn value down)]
    (do
      (set-flag voices chn 64)
      (set-field! voices chn :vol-fslide
                  (if (= 0 down) parameter (- 0 parameter)))
      0.0)))

(dsp/defn recall-gvol
  "`FX_GVOL_SLIDE`'s parameter, or the remembered one. The memory is a *channel's*
  even though the volume it moves is the module's."
  {:return-type :int}
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int}]
  (if (= 0 fxp)
    (get-field voices chn :gvol-memory)
    (do (set-field! voices chn :gvol-memory fxp) fxp)))

(dsp/defn set-gvol-slide
  "`FX_GVOL_SLIDE`: the global volume's slide, in the same nibble convention as a
  channel volume's."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int}]
  (let [parameter (recall-gvol voices chn fxp)]
    (if (< 0 parameter)
      (do
        (set-flag voices chn 1048576)
        (let [high (bit-shift-right (bit-and parameter 0xf0) 4)
              low (bit-and parameter 0x0f)]
          (set-field! voices chn :gvol-slide
                      (if (< 0 high) high (- 0 low)))
          (set-field! voices chn :gvol-fslide 0))
        0.0)
      0.0)))

(dsp/defn set-global-volume
  "`FX_GLOBALVOL`: the module's, clamped to what the format's base can hold."
  [{:name player :struct state/player-state} {:name chn :type :int} {:name value :type :int}]
  (do (set! (:global-volume player)
            (if (< (:gvol-base player) value) (:gvol-base player) value))
      0.0))

(dsp/defn recall-pan
  "`FX_PANSLIDE`'s parameter, or the remembered one."
  {:return-type :int}
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int}]
  (if (= 0 fxp)
    (get-field voices chn :pan-memory)
    (do (set-field! voices chn :pan-memory fxp) fxp)))

(dsp/defn set-pan-slide
  "`FX_PANSLIDE`: the low nibble minus the high one, so the *difference* is the
  slide and its sign says which way."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int}]
  (let [parameter (recall-pan voices chn fxp)]
    (do
      (set-flag voices chn 2)
      (set-field! voices chn :pan-slide
                  (- (bit-and parameter 0x0f)
                     (bit-shift-right (bit-and parameter 0xf0) 4)))
      0.0)))

(dsp/defn set-it-pan-slide
  "`FX_IT_PANSLIDE`: IT's `Pxy`, which slides the pan the same way `FX_PANSLIDE`
  does except that a nibble of `f` is not a slide at all — `Pxf` is a *fine*
  step up, `Pfx` one down — and then the other direction is cleared, so the fine
  and plain forms of one row cannot both act."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int}]
  (do
    (set-flag voices chn 2)
    (if (< 0 fxp)
      (let [high (bit-shift-right (bit-and fxp 0xf0) 4)
            low (bit-and fxp 0x0f)]
        (if (= 15 high)
          (do (set-field! voices chn :pan-slide 0)
              (set-field! voices chn :pan-fslide low)
              0.0)
          (if (= 15 low)
            (do (set-field! voices chn :pan-slide 0)
                (set-field! voices chn :pan-fslide (- 0 high))
                0.0)
            (do (set-field! voices chn :pan-slide (- low high))
                (set-field! voices chn :pan-fslide 0)
                0.0))))
      0.0)))

(dsp/defn set-pan-slide-nomem
  "`FX_PANSL_NOMEM`: the pan slide the XM *volume column* carries, which has no
  memory — a zero parameter slides nothing rather than recalling a slide."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int}]
  (do (set-flag voices chn 2)
      (set-field! voices chn :pan-slide
                  (- (bit-and fxp 0x0f)
                     (bit-shift-right (bit-and fxp 0xf0) 4)))
      0.0))

(dsp/defn recall-arpeggio
  "`FX_S3M_ARPEGGIO`'s parameter, or the remembered one: the S3M and IT arpeggio
  carries a memory its ProTracker cousin does not."
  {:return-type :int}
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int}]
  (if (= 0 fxp)
    (get-field voices chn :arp-memory)
    (do (set-field! voices chn :arp-memory fxp) fxp)))

(dsp/defn set-high-offset
  "`FX_HIOFFSET`: the top half of a sample offset, which IT sets beside the low
  half `FX_OFFSET` sets — the value is in the same sixteenth of a frame the
  offset is, shifted up a half."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int}]
  (do (set-field! voices chn :offset
                  (+ (bit-and (get-field voices chn :offset) 0xffff)
                     (bit-shift-left fxp 16)))
      0.0))

(dsp/defn set-it-bpm
  "`FX_IT_BPM`: IT's `Txx`. A high nibble of `0` or `1` is not a tempo but a
  *slide* — down or up by the low nibble, one step per tick — and `T00` repeats
  the slide the last `T0x`/`T1x` left; anything else is a tempo, clamped up to
  the minimum the reference's own minimum-bpm arithmetic gives."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int}]
  (let [high (bit-shift-right (bit-and fxp 0xf0) 4)
        low (bit-and fxp 0x0f)]
    (if (< high 2)
      (do
        (set-flag voices chn 2097152)
        (if (= 1 high)
          (do (set! (:tempo-slide player) low) 0.0)
          (if (< 0 low)
            (do (set! (:tempo-slide player) (- 0 low)) 0.0)
            0.0))
        0.0)
      (do (set! (:bpm player) (max 20 fxp)) 0.0))))

(dsp/defn set-retrig
  "`E9x`: a retrigger every `x` ticks (`x` of zero means every tick, because the
  count starts at `x + 1`)."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int}]
  (do
    (set-field! voices chn :retrig-val fxp)
    (set-field! voices chn :retrig-count (+ fxp 1))
    (set-field! voices chn :retrig-type 0)
    (set-field! voices chn :retrig-limit 0)
    (set-flag voices chn 262144)
    0.0))

(dsp/defn set-multi-retrig
  "`FX_MULTI_RETRIG` (`Qxy`): the retrigger interval is the low nibble and the
  volume change the high one, through the table. Its count only restarts when the
  row names a note, so a `Qxy` can continue one already running."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int} {:name note :type :int}]
  (do
    (if (< 0 fxp)
      (do
        (set-field! voices chn :retrig-val (bit-and fxp 0x0f))
        (set-field! voices chn :retrig-type (bit-shift-right (bit-and fxp 0xf0) 4))
        0.0)
      0.0)
    (if (< 0 note)
      (do (set-field! voices chn :retrig-count (+ (get-field voices chn :retrig-val) 1)) 0.0)
      0.0)
    (set-field! voices chn :retrig-limit 0)
    (set-flag voices chn 262144)
    0.0))

(dsp/defn set-tremor
  "`FX_TREMOR` (`Ixy`): cut the voice for `y` ticks of every `x + y`.

  A MOD has no zero-length half — a zero nibble becomes one — while FT2 keeps
  the zero, which is P13c's difference to make."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int}]
  (let [parameter (if (= 0 fxp)
                    (get-field voices chn :tremor-memory)
                    (do (set-field! voices chn :tremor-memory fxp) fxp))
        down (bit-and parameter 0x0f)
        up (bit-shift-right (bit-and parameter 0xf0) 4)]
    (do
      ;; A zero nibble becomes one — unless the reader is FT2, which keeps the
      ;; zero and therefore has a half that never turns off (`fx_tremor`).
      (set-field! voices chn :tremor-up
                  (if (and (not (:reader-ft2 player)) (= 0 up)) 1 up))
      (set-field! voices chn :tremor-down
                  (if (and (not (:reader-ft2 player)) (= 0 down)) 1 down))
      (set-flag voices chn 134217728)
      0.0)))

(dsp/defn defer-event
  "`check_delay`: an `EDx` row is not read now — it is read on tick `x` — so its
  event is kept and its effect flags are left alone until then (which is why a
  delayed row continues the previous row's effects in the meantime)."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name note :type :int} {:name ins :type :int}
   {:name fxt :type :int} {:name fxp :type :int} {:name vol :type :int}
   {:name f2t :type :int} {:name f2p :type :int} {:name ticks :type :int}]
  (do
    (set-field! voices chn :delay ticks)
    (set-field! voices chn :delay-note note)
    (set-field! voices chn :delay-ins ins)
    (set-field! voices chn :delay-fxt fxt)
    (set-field! voices chn :delay-fxp fxp)
    (set-field! voices chn :delay-vol vol)
    (set-field! voices chn :delay-f2t f2t)
    (set-field! voices chn :delay-f2p f2p)
    0.0))

(dsp/defn recall-porta
  "`FX_TONEPORTA`'s parameter, or the remembered one (`EFFECT_MEMORY_SETONLY`)."
  {:return-type :int}
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int}]
  (if (= 0 fxp)
    (get-field voices chn :porta-memory)
    (do (set-field! voices chn :porta-memory fxp) fxp)))

(dsp/defn recall-freq
  "A plain portamento's parameter, or the remembered one. `libxmp` gives the
  up and down portamentos one memory for a MOD and two for FT2
  (`QUIRK_FT2BUGS`, P13c)."
  {:return-type :int}
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int} {:name down :type :int}]
  (if (and (= 1 down) (:quirk-ft2-bugs player))
    (if (= 0 fxp) (get-field voices chn :freq-down-memory)
        (do (set-field! voices chn :freq-down-memory fxp) fxp))
    (if (= 0 fxp) (get-field voices chn :freq-memory)
        (do (set-field! voices chn :freq-memory fxp) fxp))))

(dsp/defn recall-fine
  "A *fine* portamento's parameter, or its remembered one. `libxmp` keeps one
  per direction (`xc->fine_porta.up_memory`/`down_memory`), so an `E10` and an
  `E20` do not overwrite each other."
  {:return-type :int}
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name value :type :int} {:name down :type :int}]
  (if (= 0 value)
    (if (= 0 down)
      (get-field voices chn :fine-up-memory)
      (get-field voices chn :fine-down-memory))
    (if (= 0 down)
      (do (set-field! voices chn :fine-up-memory value) value)
      (do (set-field! voices chn :fine-down-memory value) value))))

(dsp/defn set-fine-bend
  "A fine pitch bend: `xc->freq.fslide`, applied on the row's first tick only.
  `sign` is -1 for up (a period that falls is a pitch that rises) and 1 for
  down. The `.25` steps the extra-fine form needs are why the field is a float."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name value :type :int} {:name sign :type :float}]
  (do
    (if (< 0 value)
      (do (set-field! voices chn :freq-fslide (* sign (int->float value)))
          (set-flag voices chn 128)
          0.0)
      0.0)
    0.0))

(dsp/defn set-bend
  "E/F share a byte of memory. IT interprets Ex/Fx as extra-fine/fine
  only in the effect column. Ordinary slides also feed Gxx memory unless
  compatible Gxx is enabled (Storlek 06 and 25)."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int} {:name down :type :int}
   {:name column :type :int}]
  (let [param (recall-freq player voices chn fxp down)]
    (if (and (:quirk-fine-fx player) (<= 0xe0 param)
             (or (= 0 column) (not (:quirk-it-vol-por player))))
      (let [unit (if (< param 0xf0) 0.25 1.0)]
        (set-fine-bend voices chn (bit-and param 15) (if (= 1 down) unit (- 0.0 unit))))
      (if (< 0 param)
        (do (set-field! voices chn :freq-slide (if (= 1 down) param (- 0 param)))
            (if (:quirk-uni-slide player) (do (set-field! voices chn :porta-memory param) 0) 0)
            (set-flag voices chn 8) 0.0)
        0.0))))

(dsp/defn tone-porta-target
  "Where the slide now heads: the period of the note this row names, through
  the channel's *current* instrument — `libxmp`'s `do_toneporta`, whose target
  is the pitch the keymap gives the new key, not the note's own period."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name note :type :int}]
  (let [key (- note 1)
        instrument (get-field voices chn :ins)
        base (subinstrument-of player instrument (get-field voices chn :key))]
    (if (or (<= 0 base) (:reader-ft2 player))
      (let [pitch (if (< base 0) key
                      (+ key (keymap-transpose  instrument key)
                         (data-field :subinstruments base :transpose)))
            target (state-period-of player pitch (get-field voices chn :finetune))]
        (do
          (set-field! voices chn :porta-target target)
          (set-field! voices chn :porta-dir
                      (if (< (get-field voices chn :period) target) 1 -1))
          0.0))
      0.0)))

(dsp/defn apply-extended
  "`FX_EXTENDED`: the sub-effects a voice owns. `EEx` is the clock's
  (`omkamra.xmp.sequencer`) and `E6x` the scan's; the rest belong to a later
  phase (P13c) or to no format this kernel plays."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name fxp :type :int}]
  (let [sub (bit-shift-right (bit-and fxp 0xf0) 4)
        value (bit-and fxp 0x0f)]
    (do
      (if (= 0x1 sub) (set-fine-bend voices chn (recall-fine voices chn value 0) -1.0) 0.0)
      (if (= 0x2 sub) (set-fine-bend voices chn (recall-fine voices chn value 1) 1.0) 0.0)
      (if (= 0x4 sub) (set-lfo-waveform voices chn 0 value) 0.0)
      (if (= 0x7 sub) (set-lfo-waveform voices chn 1 value) 0.0)
      ;; `E8x` is a pan *set*, and it works where `8xx` does not: the reference
      ;; tests the ProTracker quirk before the `8xx` case and after the jump its
      ;; extended form makes.
      (if (= 0x8 sub) (set-pan voices chn (bit-shift-left value 4)) 0.0)
      (if (= 0x9 sub) (set-retrig voices chn value) 0.0)
      (if (= 0xa sub) (set-fine-volume-slide voices chn value 0) 0.0)
      (if (= 0xb sub) (set-fine-volume-slide voices chn value 1) 0.0)
      ;; `ECx` cuts the note on tick `x`: a retrigger whose table entry is the
      ;; cut, so the volume reaches nothing and the note ends.
      (if (= 0xc sub)
        (do
          (set-field! voices chn :retrig-val (+ value 1))
          (set-field! voices chn :retrig-count (+ value 1))
          (set-field! voices chn :retrig-type 16)
          (set-field! voices chn :retrig-limit 0)
          (set-flag voices chn 262144)
          0.0)
        0.0)
      0.0)))

(dsp/defn apply-volume-column
  "The volume column, applied to the channel *before* the row's effects run.

  The byte is one higher than the volume it means, so zero is no column at all
  and `vol - 1` is the volume — which is how every reader's `set_channel_volume`
  guards itself with `vol >= 0`.

  A MOD-family, XM or S3M row applies it whenever the column is there.
  `read_event_it` skips it when the row's note is a *cut* and its event names no
  instrument, so a cut keeps cutting instead of being handed its volume back."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name vol :type :int} {:name note :type :int}
   {:name ins :type :int}]
  (if (and (< 0 vol)
           (or (not (:reader-it player))
               (not= 130 note)
               (< 0 ins)))
    (do (set-volume player voices chn (- vol 1)) 0.0)
    0.0))

(dsp/defn apply-effect
  "The row's primary effect, as `libxmp`'s `libxmp_process_fx` reads it.

  A parameter of zero is not zero: a slide remembers its last one and recalls
  it, which is why the memories are per channel and outlive the row.
  `FX_SETPAN` is the exception that proves the rule about quirks — it is not a
  ProTracker effect at all, and `libxmp` ignores it when the module carries the
  Protracker quirks, which is why a MOD's `8xx` is silent and an S3M's is not."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name note :type :int} {:name fxt :type :int}
   {:name fxp :type :int} {:name protracker :type :int} {:name column :type :int}]
  (do
    (if (= 0x00 fxt) (set-arpeggio player voices chn fxp) 0.0)
    ;; `FX_REVERSE`: "play forward/backward" — the direction a voice runs in,
    ;; not a loop's leg. It is the same flag a bidirectional loop flips at each
    ;; end, which is why a module can reverse a voice that is already looping.
    (if (= 0x8f fxt)
      (do (set-field! voices chn :reverse (if (< 0 fxp) 1 0)) 0.0)
      0.0)
    (if (= 0x01 fxt) (set-bend player voices chn fxp 0 column) 0.0)
    (if (= 0x02 fxt) (set-bend player voices chn fxp 1 column) 0.0)
    (if (or (= 0x03 fxt) (= 0x05 fxt))
      ;; `3xx` *sets* the portamento memory as well as reading it
      ;; (`EFFECT_MEMORY`), while `5xy` only *reads* it (`EFFECT_MEMORY_GET`):
      ;; its two nibbles are the volume slide, and its tone portamento slides at
      ;; whatever rate the last `3xx` — or the volume column's tone portamento —
      ;; left behind (`fx_tone_vslide`). `ft2_double_toneporta.xm`'s row 9 is a
      ;; `5xy` with a volume column, and the two disagree.
      (let [parameter (recall-porta voices chn (if (= 0x05 fxt) 0 fxp))]
        (do
          (if (< 0 parameter)
            (do (if (and (= 3 fxt) (:quirk-uni-slide player))
                  (do (set-field! voices chn :freq-memory parameter) 0) 0)
                (set-field! voices chn :porta-slide
                            (+ (get-field voices chn :porta-slide) parameter))
                0.0)
            0.0)
          (if (and (< 0 note) (< note 129)) (tone-porta-target player voices chn note) 0.0)
          (if (and (< 0.0 (get-field voices chn :porta-target))
                   (not (and (:quirk-ignore-stray-por player) (= 3 fxt) (= 0 note)
                             (= 0 (get-field voices chn :porta-dir)))))
            (do (set-field! voices chn :porta-dir
                            (if (< (get-field voices chn :period)
                                   (get-field voices chn :porta-target))
                              1 -1))
                (set-flag voices chn 4)
                0.0)
            0.0)
          0.0))
      0.0)
    (if (= 0x04 fxt)
      (let [parameter (recall-vibrato voices chn fxp)]
        (do
          (set-lfo voices chn 0 (bit-and parameter 0x0f)
                   (bit-shift-right (bit-and parameter 0xf0) 4)
                   4)
          (set-flag voices chn 16)
          0.0))
      0.0)
    (if (= 0x07 fxt)
      (let [parameter (recall-tremolo voices chn fxp)]
        (do
          (set-lfo voices chn 1 (bit-and parameter 0x0f)
                   (bit-shift-right (bit-and parameter 0xf0) 4)
                   1)
          (set-flag voices chn 32)
          0.0))
      0.0)
    ;; The two combined forms: their pitch half is above, their volume half is
    ;; the volume slide's.
    (if (= 0x05 fxt) (set-volume-slide player voices chn fxp) 0.0)
    (if (= 0x06 fxt)
      (do (set-flag voices chn 16) (set-volume-slide player voices chn fxp) 0.0)
      0.0)
    (if (= 0x87 fxt) (set-it-bpm player voices chn fxp) 0.0)
    (if (= 0x89 fxt) (set-it-pan-slide voices chn fxp) 0.0)
    (if (= 0x8c fxt) (set-high-offset voices chn fxp) 0.0)
    ;; `FX_SURROUND`: the parameter *is* the flag (`xc->pan.surround = fxp`),
    ;; so `S90` turns it off again.
    (if (= 0x8d fxt) (do (set-field! voices chn :surround (< 0 fxp)) 0.0) 0.0)
    ;; `S7x`, IT's instrument functions (`FX_IT_INSTFUNC`): the first three act
    ;; on the voices this channel's *past* notes left behind, the last four on
    ;; what the note playing now will do when it is replaced. None of it exists
    ;; without virtual channels — `libxmp_virt_setnna` returns immediately
    ;; without the quirk, and `pastnote`'s loop is empty — so the quirk is read
    ;; here as well.
    (if (= 0x83 fxt)
      (if (:quirk-virtual player)
        (do
          (if (= 0 fxp) (past-note player voices chn 0) 0.0)
          (if (= 1 fxp) (past-note player voices chn 2) 0.0)
          (if (= 2 fxp) (past-note player voices chn 3) 0.0)
          (if (= 3 fxp) (set-nna voices chn 0) 0.0)
          (if (= 4 fxp) (set-nna voices chn 1) 0.0)
          (if (= 5 fxp) (set-nna voices chn 2) 0.0)
          (if (= 6 fxp) (set-nna voices chn 3) 0.0)
          0.0)
        0.0)
      0.0)
    (if (= 0xac fxt)
      (do (set-lfo voices chn 0 (bit-and fxp 0x0f)
                   (bit-shift-right (bit-and fxp 0xf0) 4) 1)
          (set-flag voices chn 16)
          0.0)
      0.0)
    (if (= 0xb4 fxt) (set-arpeggio player voices chn (recall-arpeggio voices chn fxp)) 0.0)
    (if (= 0xb5 fxt) (set-pan-slide-nomem voices chn fxp) 0.0)
    (if (= 0x0a fxt) (set-volume-slide player voices chn fxp) 0.0)
    ;; The volume column's own slides, which every loader that has a column
    ;; emits into the *second* effect slot (P13c2b).
    (if (= 0xa4 fxt) (set-nibble-volume-slide-2 voices chn fxp) 0.0)
    (if (= 0xc0 fxt) (set-column-volume-slide voices chn fxp 0) 0.0)
    (if (= 0xc1 fxt) (set-column-volume-slide voices chn fxp 1) 0.0)
    (if (= 0xc2 fxt) (set-column-fine-volume-slide voices chn fxp 0) 0.0)
    (if (= 0xc3 fxt) (set-column-fine-volume-slide voices chn fxp 1) 0.0)
    (if (= 0x0c fxt) (set-volume player voices chn fxp) 0.0)
    (if (= 0x10 fxt) (set-global-volume player chn fxp) 0.0)
    ;; IT's `Mxx`: the channel's own volume, which `libxmp` only accepts within
    ;; the module's volume base (`if (fxp <= m->volbase)`) — a larger parameter
    ;; is ignored rather than clamped.
    (if (= 0x80 fxt)
      (do
        (if (<= fxp 64)
          (do (set-field! voices chn :channel-volume fxp) 0.0)
          0.0)
        0.0)
      0.0)
    (if (= 0x11 fxt) (set-gvol-slide voices chn fxp) 0.0)
    ;; `Kxx` arms the key-off's countdown, which `tick` walks and which fires
    ;; the release when it reaches zero.
    ;;
    ;; FT2 refuses the key-off when the countdown would run *past* the row that
    ;; armed it, which is `ft2_kxx.xm`'s whole subject: `delayed_keyoff` reads
    ;; the frame counter, which by then has counted `xx` frames since the row
    ;; began, and breaks when it has reached the row's length. The countdown
    ;; here reaches zero on frame `fxp` of that row, so the two are the same
    ;; comparison — and not arming it at all is the same as arming and dropping
    ;; it, because a key-off that is ignored never did anything else.
    ;;
    ;; `Lxx` moves the envelope's position — the *pan* envelope's, unless the
    ;; reader is FT2, whose `Lxx` moves it only while the volume envelope has a
    ;; sustain point (`SetEnvPos.xm`).
    (if (= 0x14 fxt)
      (do
        (set-field! voices chn :keyoff
                    (if (if (:reader-ft2 player)
                          (<= (:speed player) fxp)
                          false)
                      0
                      (+ fxp 1)))
        0.0)
      0.0)
    (if (= 0x15 fxt)
      (let [env (envelope-base  (get-field voices chn :ins) 0)]
        (do
          (set-field! voices chn :v-idx fxp)
          (set-field! voices chn :f-idx fxp)
          (if (or (not (:quirk-ft2-bugs player))
                  (and (<= 0 env) (= 1 (envelope-flag?  env 2))))
            (do (set-field! voices chn :p-idx fxp) 0.0) 0.0)))
      0.0)
    (if (= 0x19 fxt) (set-pan-slide voices chn fxp) 0.0)
    (if (= 0x1b fxt) (set-multi-retrig voices chn fxp note) 0.0)
    (if (= 0x1d fxt) (set-tremor player voices chn fxp) 0.0)
    (if (= 0x8a fxt)
      (do
        (set-lfo voices chn 2 (bit-and fxp 0x0f)
                 (bit-shift-right (bit-and fxp 0xf0) 4)
                 16)
        (set-flag voices chn 524288)
        0.0)
      0.0)
    (if (= 0x8b fxt) (set-lfo-waveform voices chn 2 fxp) 0.0)
    (if (= 0x08 fxt)
      (if (< 0 protracker)
        0.0
        (set-pan voices chn fxp))
      0.0)
    (if (= 0x09 fxt) (set-offset player voices chn fxp note) 0.0)
    (if (= 0x0e fxt) (apply-extended voices chn fxp) 0.0)
    ;; IT's MIDI macros: `Zxx` runs one, `SFx` picks the parametered one, and
    ;; `/` (`ZBx`) slides one (`it_channel_filter.it` is the fixture).
    (if (= 0xbe fxt) (set-macro voices chn fxp) 0.0)
    (if (= 0xbd fxt) (set-macro-active voices chn fxp) 0.0)
    (if (= 0xbf fxt) (set-macro-smooth player voices chn fxp) 0.0)
    0.0))

(dsp/defn reset-row
  "The per-row effect defaults of `libxmp`'s `set_effect_defaults`: the arpeggio
  restarts with a one-entry table of zero, so a row without an arpeggio plays
  its own note; and a tone portamento's slide restarts, because each of the
  row's effects adds to it.

  The *flags* are cleared with them: they describe this row."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int}]
  (do
    (set-field! voices chn :fx 0)
    (set-field! voices chn :delay 0)
    (set-field! voices chn :offset-row 0)
    (if (:reader-ft2 player) (do (set-field! voices chn :offset 0) 0.0) 0.0)
    (set-field! voices chn :pan-set-row 0)
    (set-field! voices chn :arp-count 0)
    (set-field! voices chn :arp-size 1)
    (set-field! voices chn :arp-1 0)
    (set-field! voices chn :arp-2 0)
    0.0))

(dsp/defn apply-keyoff
  "The note column's key-off marker (`XMP_KEY_OFF`), which the two readers
  answer differently.

  Both ask the envelope whether the voice sits on a *sustain point that is not
  also a loop*: if it does, the key-off escapes the loop (`NOTE_SUSEXIT`) and
  the envelope keeps running; if not, the note is released (`NOTE_ENV_RELEASE`).

  FT2 asks first whether there is an envelope to release at all. Its key-off has
  no release state to enter when the instrument has none, so it cuts the voice's
  volume to zero there and then — and it begins the fade-out on *every* key-off,
  not only on a released one, which is what `ft2_note_off_fade.xm` measures. The
  other readers leave an envelope-less voice's volume alone: their fade-out is
  the volume chain's business, and for them a release with no envelope has
  nothing to fade.

  `SET(KEY_OFF)` is unconditional and lasts one tick — `play_channel` clears it
  after the tick's frames, which is what makes the sustain escape a one-tick
  event."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int}]
  (let [base (envelope-base  (get-field voices chn :ins) 0)
        sustain (sustain-check  base (get-field voices chn :v-idx))]
    (do
      (if (:reader-ft2 player)
        (do
          (if (= 1 (envelope-on?  base))
            (if (= 1 sustain)
              (set-note-flag voices chn 128)
              (set-note-flag voices chn 1026))
            (do (set-field! voices chn :volume 0) 0.0))
          (set-note-flag voices chn 1)
          0.0)
        (if (= 1 sustain) (set-note-flag voices chn 128) (set-note-flag voices chn 1026)))
      (set-note-flag voices chn 512)
      ;; A key-off that *releases* the note releases the sample's sustain loop
      ;; with it: the release range gives way to the sample's own loop. The
      ;; reference does this in the mixer, on the loop's next turn
      ;; (`adjust_voice_end` from `loop_reposition`); here the loop is a voice
      ;; field, so re-reading the header is how it is chosen again.
      (if (< 0 (bit-and (get-field voices chn :note-flags) 1024))
        (do (read-sample voices chn (get-field voices chn :sample)) 0.0)
        0.0)
      0.0)))

(dsp/defn apply-row-event
  "One channel's event: this row's effect state, then the note.

  `libxmp`'s `read_event` order, and the order is load-bearing. The flags and the
  arpeggio restart first; the *instrument* applies next — what `P13c2c` moved
  here, because its volume, pan and offset are applied before the column and the
  effects that may override them; the volume column follows; the effects run
  before the note, so the period the note names overrides what a slide set up;
  and the note triggers last, because triggering is what moves the voice's
  position.

  **Both effect slots run.** `e->fxt`/`e->fxp` is the tracker's own effect and
  `e->f2t`/`e->f2p` is the second one a loader can put beside it — an XM's or an
  IT's *volume column* commands, which their loaders translate into effect codes
  there. Which of the two runs first is the reader's business and not a detail:
  `read_event_it` runs the first slot first, every other reader the second one
  first, and it is observable because a slot with no effect still runs the
  arpeggio's arm.

  A *tone portamento* row is the exception in both directions: its note does not
  trigger and does not reset the period — the whole point of the effect is to
  slide to the note — and the target is the note's pitch through the current
  instrument. A MOD has no volume column, so a row's volume comes from
  `FX_VOLSET` or from the instrument its note names.

  `FX_TONE_VSLIDE` is its pitch half here; the volume slide it also carries is
  P13b3's. The three note *markers* (`XMP_KEY_OFF`, `_CUT`, `_FADE`, packed as
  `0x81`–`0x83`) are not notes: only a cut has an effect this phase can hear, and
  that is to stop the voice — its envelope work is P13c3's."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name note :type :int} {:name ins :type :int}
   {:name fxt :type :int} {:name fxp :type :int} {:name vol :type :int}
   {:name f2t :type :int} {:name f2p :type :int}]
  (let [protracker (if (:quirk-protractor player) 1 0)
        ;; `libxmp`'s `IS_TONEPORTA(ev.fxt) || IS_TONEPORTA(ev.f2t)`: the
        ;; volume column's tone portamento counts, and it is not a corner —
        ;; FT2's own `ft2_double_toneporta.xm` puts `3xx` in one channel's
        ;; effect column and the tone portamento only in the *volume* column of
        ;; the other, and a row whose note is read as a trigger rather than a
        ;; slide jumps to the target instead of sliding to it.
        ;; There is nothing to slide after a cut, an ended envelope, or a
        ;; one-shot reaching its end. IT plays the named note normally.
        toneporta (if (and (or (= 3 fxt) (= 5 fxt) (= 3 f2t) (= 5 f2t))
                           (or (not (:reader-it player))
                               (and (< 0 (get-field voices chn :active))
                                    (= 0 (bit-and (get-field voices chn :note-flags) 4)))))
                    1 0)
        ;; An invalid named instrument persists in IT's memory, but it
        ;; does not replace the instrument of a note already sounding.
        invalid-memory (and (:reader-it player) (= 0 ins)
                            (= 0 (instrument-valid? player (get-field voices chn :old-ins))))
        cut (if (= 130 note) 1 0)
        ;; The IT tone portamento's own note path (D76). `read_event_it`
        ;; applies a tone-portamento row's note whenever it changes the sample:
        ;; it re-centres the key, changes the sample and seeks it, and lets the
        ;; portamento keep sliding the pitch. Ours cannot leave that to
        ;; `trigger`, because `trigger`'s period *is* the note's and a
        ;; portamento's is not — so the key is written here, before
        ;; `select-instrument` reads the row's subinstrument at it, and the note
        ;; is applied through `trigger`'s tone-portamento mode below.
        previous-ins (get-field voices chn :ins)
        toneporta-key (if (and (:reader-it player) (not (:quirk-pre-env player)) (= 1 toneporta)
                               (< 0 note) (< note 129)
                               (< 0 ins) (= 1 (instrument-valid? player ins)))
                        (let [key (- note 1)
                              base (subinstrument-of player ins key)
                              old (subinstrument-of player previous-ins (get-field voices chn :key))]
                          ;; is_same_sid compares *mappings*, not the playing
                          ;; sample: an instrument-only row can change one
                          ;; without the other after an IT key cut.
                          (if (and (<= 0 base)
                                   (or (< old 0) (not= (data-field :subinstruments base :sample)
                                                       (data-field :subinstruments old :sample))))
                            key
                            -1))
                        -1)]
    (do
      (reset-row player voices chn)
      ;; The portamento's speed restarts with the row, before the row's own
      ;; effects add to it.
      (if (= 1 toneporta)
        (do (set-field! voices chn :porta-slide 0) 0.0)
        0.0)
      ;; A cut *ends* the voice — the reference resets the channel — which is the
      ;; same state this kernel reaches when a sample runs past its end: the voice
      ;; stops where it is and stops being advanced. What it does *not* do is
      ;; change the period. `read_event_it` zeroes `xc->period`, and that is
      ;; invisible through a frame info because the mixer's voice is already
      ;; ended; measured, the period the reference reports after a cut is the one
      ;; the last note played at.
      (if (= 1 cut)
        (do (set-field! voices chn :active 0)
            (set-field! voices chn :sample-ended 0)
            (set-field! voices chn :anticlick-pending 1)
            (if (:reader-it player) (set-note-flag voices chn 268) 0.0))
        0.0)
      ;; The other two note markers. A *key-off* releases the note: the
      ;; envelope takes the release path, and whether that is also an escape
      ;; from a sustain loop is what `sustain-check` answers — which is why the
      ;; check is here and not in the envelope itself. A *key-fade* skips
      ;; straight to the fade-out.
      ;; IT remembers whether the most recent instrument has seen a
      ;; note. The first bare instrument after release can reset envelopes
      ;; under Gxx, but must not clear the release itself.
      (if (:reader-it player)
        (if (< 0 note)
          (set-note-flag voices chn 64)
          (if (and (< 0 ins) (= 1 (instrument-valid? player ins)))
            (let [flags (get-field voices chn :note-flags)]
              (do
                (if (and (< 0 (bit-and flags 3)) (< 0 previous-ins)
                         (or (= 0 toneporta) (:quirk-pre-env player) (< 0 (bit-and flags 64))))
                  (reset-envelopes voices chn previous-ins) 0.0)
                (set-field! voices chn :note-flags (bit-and flags (bit-not 64))) 0.0))
            0.0)) 0.0)
      (if (= 129 note) (apply-keyoff player voices chn) 0.0)
      (if (= 131 note)
        (do (set-field! voices chn :note-flags
                        (bit-or (get-field voices chn :note-flags) 1))
            0.0)
        0.0)

      ;; Preserve the old voice before select-instrument or the row effects
      ;; overwrite it. An IT instrument-only swap replays the previous key.
      (if (and (:quirk-virtual player) (not invalid-memory))
        (let [swap (and (= 0 note) (< 0 ins) (not= previous-ins ins)
                        (= 0 (bit-and (get-field voices chn :note-flags) 256)))
              key (if swap (get-field voices chn :key) (- note 1))]
          (if (and (<= 0 key) (< key 128) (or (= 0 toneporta) (<= 0 toneporta-key)))
            (replace-voice player voices chn (if (< 0 ins) ins previous-ins) key
                           (if (and (= 1 toneporta) (= ins previous-ins)) 1 0))
            0.0)) 0.0)

      ;; The key a tone-portamento note names, written *before*
      ;; `select-instrument` so its subinstrument lookup is keyed on the new
      ;; note rather than the stale one (D76).
      (if (<= 0 toneporta-key)
        (do (set-field! voices chn :key toneporta-key) 0.0)
        0.0)

      (let [;; The row's own `EDx`: a delayed row resets the note's state in FT2
            ;; where a plain instrument-less note does not.
            delayed (if (and (= 0x0e fxt)
                             (= 0xd (bit-shift-right (bit-and fxp 0xf0) 4))
                             (< 0 (bit-and fxp 0x0f)))
                      1
                      0)
            ;; FT2's *double* tone portamento. With `3xx` in the effect column
            ;; and a tone portamento in the volume column, the effect column's
            ;; parameter is read as *none* (`ft2_double_toneporta.xm`): the
            ;; volume column is applied first, its rate has already gone into
            ;; the shared memory, and the effect column then recalls it — so one
            ;; rate drives both. Without this the two values fight and the
            ;; effect column's wins, which is `OpenMPT TonePortamentoMemory.xm`.
            effect-fxp (if (and (:reader-ft2 player)
                                (= 0x03 fxt)
                                (or (= 0x03 f2t) (= 0x05 f2t))
                                (:quirk-ft2-bugs player))
                         0
                         fxp)
            status (select-instrument player voices chn note ins toneporta)
            ;; Whether this row's note *triggers* — the one condition `trigger`
            ;; and the direction clear below both read, so they cannot drift.
            ;; A tone-portamento row's note does not trigger and neither does a
            ;; key-cut, and a row naming an instrument the module does not have
            ;; is ignored by the readers that say so (`status` 2).
            triggers (and (= 0 toneporta)
                          (= 0 cut)
                          (if (< 0 note)
                            (and (< note 129) (not invalid-memory) (not (= 2 status)))
                            (= 1 status)))]
        (do
          ;; `libxmp`'s `setpatch` stops a voice playing backwards, and it runs
          ;; for a note *before* the row's effects — which is the only reason a
          ;; row can carry a note and `FX_REVERSE` together and end up
          ;; reversed. The note itself is read last here (see `trigger`), so
          ;; the clear has to happen here rather than in it.
          (if (or triggers (<= 0 toneporta-key))
            (do (set-field! voices chn :reverse 0) 0.0)
            0.0)
          ;; FT2 resets the note's state on the row's *instrument*, whether or
          ;; not the row plays a note, and on a *delayed* row — the two cases
          ;; `ft2_note_off_fade.xm` and `ft2_delay_envelope_*.xm` measure. Every
          ;; other reader resets it inside `trigger`, when a note arrives; a row
          ;; whose note is a key-off resets nothing, and neither does a `K00`
          ;; row, which FT2 reads as one (`libxmp`'s `key != XMP_KEY_OFF`).
          (if (:reader-ft2 player)
            (if (or (and (< 0 ins) (not= 129 note)) (= 1 delayed))
              (if (and (< 0 note) (< note 129) (= 0 toneporta))
                (reset-row-state player voices chn note (if (< 0 ins) ins (get-field voices chn :old-ins)))
                (reset-row-state player voices chn 0 0))
              0.0)
            0.0)
          ;; ST3 clears release and restores fadeout on an instrument
          ;; number even when Gxx keeps the current sample.
          (if (and (:reader-st3 player) (< 0 ins) (not= 129 note))
            (reset-row-state player voices chn 0 0) 0.0)
          ;; The same FT2 block ends by parking the tremor counter on its
          ;; suppress bit — "Tremor count resets with fadeout"
          ;; (`ft2_tremor_reset.xm`) — and it does so for any row that names an
          ;; instrument (a key-off is not one) *or is delayed*, note or not
          ;; (`ft2_tremor_delay.xm`, whose delayed key-off rows are the case a
          ;; note-only reset misses).
          (if (:reader-ft2 player)
            (if (or (and (< 0 ins) (not= 129 note)) (= 1 delayed))
              (do (set-field! voices chn :tremor-count 64) 0.0)
              0.0)
            0.0)
          ;; FT2's note path patches the channel before it plays anything, and
          ;; before the row's effects; the note it names is the reader's own
          ;; (`< note 129`), and a tone portamento's note is not one it patches
          ;; at all.
          (if (:reader-ft2 player)
            (if (and (< 0 note) (< note 129) (= 0 toneporta))
              (ft2-note-patch player voices chn note ins)
              0.0)
            0.0)
          ;; A note after an IT cut gets its sample's default volume even
          ;; without an instrument number. An explicit volume still wins.
          (if (and (:reader-it player) triggers (= 0 ins)
                   (< 0 (bit-and (get-field voices chn :note-flags) 8)))
            (apply-instrument-defaults player voices chn (subinstrument-of player previous-ins (- note 1)) 1 0 0)
            0.0)
          (apply-volume-column player voices chn vol note ins)
          (if (:reader-it player)
            (do
              (apply-effect player voices chn note fxt fxp protracker 0)
              (apply-effect player voices chn note f2t f2p protracker 1))
            (do
              (apply-effect player voices chn note f2t f2p protracker 1)
              (apply-effect player voices chn note fxt effect-fxp protracker 0)))
          ;; FT2 commits the 9xx byte on a real key even if set_patch
          ;; rejected its instrument. A tone portamento never commits it.
          (if (and (:quirk-ft2-bugs player) (= 1 (get-field voices chn :offset-row))
                   (= 0 toneporta) (< 0 note) (< note 129))
            (do (set-field! voices chn :offset-memory
                            (bit-shift-right (bit-and (get-field voices chn :offset) 0xff00) 8)) 0.0)
            0.0)
          ;; The note. A row's own note is played unless the instrument it names
          ;; is one the module does not have and its reader ignores such a row
          ;; (`status` 2); an instrument row with no note of its own plays the
          ;; channel's *current* key in IT (`status` 1).
          (if (and (:reader-it player) (= 1 toneporta) (:quirk-pre-env player) (< 0 ins) (< 0 note))
            (do (reset-row-state player voices chn 0 0) 0.0) 0.0)
          (if (<= 0 toneporta-key)
            ;; The IT tone-portamento note (D76): `trigger` in its tone-portamento
            ;; mode, which applies the key, the sample, the seek and the NNA but
            ;; leaves the period to the portamento unless `fix_period` recentres
            ;; it.
            (trigger player voices chn note ins 1 previous-ins)
            (if triggers
              (if (< 0 note)
                (trigger player voices chn note ins 0 previous-ins)
                ;; An instrument row with no note of its own plays the channel's
                ;; *current* key in IT.
                (trigger player voices chn (+ (get-field voices chn :key) 1) 0 0 previous-ins))
              0.0))
          ;; A volume-column portamento plus Oxx seeks even when the
          ;; previous sample is kept (portamento_sustain.it).
          (if (and (:reader-it player) (= 1 toneporta) (= 0x09 fxt)
                   (< toneporta-key 0) (< 0 (get-field voices chn :active)))
            (do (seek-voice player voices chn (note-offset player voices chn))
                (set-field! voices chn :anticlick-pending 1)
                (set-field! voices chn :gain-left 0.0)
                (set-field! voices chn :gain-right 0.0)
                (set-field! voices chn :gain-old-left 0)
                (set-field! voices chn :gain-old-right 0)
                0.0) 0.0)
          ;; ProTracker adds the offset a second time *after* seeking; the
          ;; next instrument-less note hears that accumulated value.
          (if (and (:quirk-protractor player) triggers (= 1 (get-field voices chn :offset-row)))
            (do (set-field! voices chn :offset (* 2 (get-field voices chn :offset))) 0.0) 0.0)
          ;; Only the high half (`SAx`) survives into the next IT row.
          (if (:reader-it player)
            (do (set-field! voices chn :offset
                            (bit-and (get-field voices chn :offset) -65536))
                0.0)
            0.0)
          0.0)))))

(dsp/defn ft2-key
  "FT2 remembers the untransposed key even if the resulting note is out
  of range. Such a row still updates fade and applies the active defaults."
  {:return-type :int}
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name note :type :int} {:name ins :type :int}]
  (let [instrument (if (< 0 ins) ins (get-field voices chn :old-ins))
        key (- note 1)
        sub (subinstrument-of player instrument key)
        pitch (if (< sub 0) key
                  (+ key (keymap-transpose  instrument key) (data-field :subinstruments sub :transpose)))]
    (do
      (set-field! voices chn :key-memory note)
      (if (< 0 ins)
        (do (set-field! voices chn :ins-fade
                        (if (= 1 (instrument-valid? player ins))
                          (data-field :instruments (- ins 1) :fadeout) 256)) 0)
        0)
      (if (and (<= 11 pitch) (<= pitch 130)) note 0))))

(dsp/defn apply-event
  "Resolve the event reader's note before the shared row path. In FT2 a
  delayed empty cell reuses the previous key, and K00 replaces a note with
  key-off unless the volume column is doing tone portamento."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name note :type :int} {:name ins :type :int}
   {:name fxt :type :int} {:name fxp :type :int} {:name vol :type :int}
   {:name f2t :type :int} {:name f2p :type :int}]
  (if (:reader-ft2 player)
    (let [delayed (and (= 14 fxt) (< 0xd0 fxp) (< fxp 0xe0))
          porta (or (= 3 fxt) (= 5 fxt) (= 3 f2t) (= 5 f2t))
          off (and (= 0x14 fxt) (= 0 fxp))
          key (if (and off (not porta)) 129
                  (if (and delayed (= 0 note))
                    (let [memory (get-field voices chn :key-memory)]
                      (if (< 0 memory) memory (+ 1 (get-field voices chn :key))))
                    note))
          ignore-pan (and delayed (:quirk-ft2-bugs player) (= 129 key) (= 0 ins) (= 8 f2t))]
      (if (<= (:speed player) (:frame player))
        0.0
        (apply-row-event player voices chn (if (and (< 0 key) (< key 129) (not porta))
                                             (ft2-key player voices chn key ins) key)
                         ins (if off 0 fxt) fxp vol
                         (if ignore-pan 0 f2t) (if ignore-pan 0 f2p))))
    (let [named (if (and (:reader-it player) (< 0 note) (= 0 ins))
                  (get-field voices chn :delayed-ins) ins)]
      (do
        (if (< 0 named) (do (set-field! voices chn :delayed-ins 0) 0) 0)
        (apply-row-event player voices chn note named fxt fxp vol f2t f2p)))))

(dsp/defn run-delay
  "The event a row deferred, read when its tick comes: `play_channel`'s first
  act each tick. Reading it again means the *whole* event — its note, its
  instrument and its effects — which is why this runs before the tick's own
  work and why it is here rather than in the sequencer: only `apply-event`
  knows what an event is."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int}]
  (if (< 0 (get-field voices chn :delay))
    (let [left (- (get-field voices chn :delay) 1)]
      (do
        (set-field! voices chn :delay left)
        (if (= 0 left)
          (apply-event player voices chn (get-field voices chn :delay-note)
                       (get-field voices chn :delay-ins)
                       (get-field voices chn :delay-fxt)
                       (get-field voices chn :delay-fxp)
                       (get-field voices chn :delay-vol)
                       (get-field voices chn :delay-f2t)
                       (get-field voices chn :delay-f2p))
          0.0)))
    0.0))
