(ns omkamra.xmp.mixer
  "What a voice plays, one frame at a time.

  A DSP callee cannot write the caller's `:output` port — only the entry process
  owns its buffers — so the *loop* over frames lives in `omkamra.xmp.kernel` and
  the arithmetic lives here: this namespace answers \"what value does this voice
  play now\", one call per voice per frame, and the entry applies the gains and
  stores it.

  **Interpolation.** `libxmp`'s default is `XMP_INTERP_LINEAR`, and the phase
  asks for both it and nearest, so `next-value` does either — the entry passes a
  *literal*, which is what makes the choice a property of the compiled kernel
  rather than of the audio.

  **Loops.** A forward loop wraps the position back by the loop's *length*, not
  to its start, so a loop that began late stays in phase — `libxmp`'s
  `pos -= loop_end - loop_start`. Ping-pong loops, sustain loops and reverse
  play are P13c's, and a voice that reaches the end of a non-looping sample
  stops.

  **The amplitude.** `libxmp`'s chain, with no envelope and no fadeout, is
  `volume * gvol * mastervol / gvolbase`, and what its mixer then scales a
  16-bit sample by was measured rather than read: `/tmp/render` plays a fixture
  whose sample is a constant and prints the peak, and three fixtures (volume 16,
  32 and 64) give 2048, 4096 and 8192 for a sample at 16384 — `sample × volume
  / 128` and no other factor. On `:f32` output that is
  `sample / 32768 × volume / 64 × 0.5`, where the 0.5 is `libxmp`'s headroom
  for polyphony, and the pan law is `(128 ∓ pan) / 256` with the pan centred at
  zero: a hard-panned voice has full gain on its own channel and silence on the
  other, which is what `libxmp` renders for the Amiga `L R R L` pattern."
  (:require [omkamra.dsp :as dsp]
            ;; The `:struct` parameters below name these shapes; the clj-kondo
            ;; dsp hook does not read a `:params` `:struct` container yet, so the
            ;; alias looks unused until `§3.12` (P11) teaches it to.
            #_{:clj-kondo/ignore [:unused-namespace]}
            [omkamra.xmp.state :as state]))

(dsp/defn sample-value
  "One value of the pool, as a float in [-1, 1): a 16-bit sample's own range.
  `pcm-base` is added here, so a sample's leading guard frames are never read
  into by arithmetic.

  `frame` is a *frame* index and `side` is 0 for left and 1 for right, because
  a stereo sample's pool holds two values per frame: the sample's own header
  counts frames while the pool counts values (`pack/sample-fields`). A mono
  sample's stride is one, so its two sides read the same value — which is what
  `libxmp`'s mixer does with a stereo output and a mono sample
  (`MIX_STEREO(smpl, smpl)`), as opposed to the separate mono *output* case."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name side :type :int} {:name frame :type :int}]
  (let [stride (if (< 0 (bit-and (get-field voices chn :flags) 128)) 2 1)]
    (/ (int->float (data-load :pcm (+ (get-field voices chn :pcm-base)
                                      (* frame stride)
                                      (* side (- stride 1)))))
       32768.0)))

(dsp/defn next-value
  "One side of the voice at its current position. With `linear` it is the two
  taps `libxmp`'s linear mixer uses, weighted by the fractional position — per
  side, so a stereo sample's channels are interpolated independently; without
  it, the frame the position is in.

  The second tap must be *inside the loop*: at the last frame before a loop's
  end, `pos + 1` is the loop's end, and `libxmp` writes the loop start there
  for the duration of the mix (`set_sample_end`'s epilogue) so its linear
  interpolation crosses the wrap. A bidirectional loop writes the mirrored
  frame instead. Without this a short loop's wrap is a step and its waveform
  decorrelates — `it_channel_filter.it`'s 32-frame loop puts the error in one
  frame out of every 184, which is the whole of its whole-module difference."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name side :type :int} {:name linear :type :int}
   {:name pos :type :int} {:name frac :type :float}]
  (let [loop-start (get-field voices chn :loop-start)
        loop-end (get-field voices chn :loop-end)
        ;; A full-repeat sample's *first* pass has the sample's own end, not the
        ;; loop's, and the reference clears `VOICE_BIDIR` for it
        ;; (`adjust_voice_end`, gated on `SAMPLE_LOOP`) — so the tap wraps at
        ;; the sample's end, forward.
        full (if (and (< 0 (bit-and (get-field voices chn :flags) 16))
                      (= 0 (get-field voices chn :looped)))
               1 0)
        end (if (= 1 full) (get-field voices chn :length) loop-end)
        next-pos (if (and (< 0 loop-end) (<= end (+ pos 1)))
                   (if (and (= 1 (get-field voices chn :loop-bidir)) (= 0 full))
                     (- end 1)
                     loop-start)
                   (+ pos 1))
        a (sample-value voices chn side pos)]
    (if (= 0 linear)
      a
      (let [b (sample-value voices chn side next-pos)]
        (if (= 2 linear)
          ;; LINEAR_8BIT and LINEAR_16BIT both interpolate signed 16-bit
          ;; values with the top 15 fractional bits, rounding downward.
          (+ a (/ (int->float (bit-shift-right
                               (* (float->int (* frac 32768.0))
                                  (float->int (* (- b a) 32768.0))) 15))
                  32768.0))
          (+ (* (- 1.0 frac) a) (* frac b)))))))

(dsp/defn advance-voice
  "Advance the musical position. Return 1 at a loop boundary, where libxmp
  starts a new fixed-point mixing run. Never add the integer index into the
  float: rounding a small step at the magnitude of a long sample changes its
  pitch. A reflection negates the fraction, borrowing one frame unless exact."
  {:return-type :int}
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int}]
  (let [forward (= 0 (get-field voices chn :reverse))
        step (get-field voices chn :step)
        delta (+ (get-field voices chn :pos-frac) (if forward step (- 0.0 step)))
        carry (floor delta)
        whole (+ (get-field voices chn :pos-int) (float->int carry))
        frac (- delta carry)
        start (get-field voices chn :loop-start)
        end (get-field voices chn :loop-end)
        ;; ProTracker's full-repeat sample (`XMP_SAMPLE_LOOP_FULL`): its first
        ;; pass runs to the *end of the sample* and only the voice's first loop
        ;; makes the loop's own end apply — `mixer.c`'s `adjust_voice_end`, gated
        ;; on `SAMPLE_LOOP`, which is `:looped` here.
        full (if (and (< 0 (bit-and (get-field voices chn :flags) 16))
                      (= 0 (get-field voices chn :looped)))
               1 0)
        limit (if (and (< 0 end) (= 0 full)) end (get-field voices chn :length))
        crossed (if forward (<= limit whole)
                    (or (< whole start) (and (= whole start) (= frac 0.0))))]
    (do
      (set-field! voices chn :pos-frac frac)
      (if crossed
        (if (= 0 end)
          (do (set-field! voices chn :active 0)
              (set-field! voices chn :pos-int whole)
              (set-field! voices chn :sample-ended 2)
              0)
          (let [wrap-end (if (= 1 full) (get-field voices chn :loop-end) end)
                length (max 1 (- wrap-end start))]
            (set-field! voices chn :looped 1)
            (if (= 0 (get-field voices chn :loop-bidir))
              ;; loop_reposition subtracts *one* length and clamps to
              ;; sample length + 1. At very high pitches the next run may
              ;; start with another wrap, after publishing the tick position.
              (let [wrapped (if forward (- whole length) (+ whole length))
                    ceiling (+ (get-field voices chn :length) 1)
                    pos (min wrapped ceiling)]
                (do
                  (if (<= ceiling wrapped) (do (set-field! voices chn :pos-frac 0.0) 0) 0)
                  (set-field! voices chn :pos-int
                              (if (and forward (= 1 (:tick-left player))) pos
                                  (+ start (mod (- pos start) length))))
                  1))
              ;; Fold a large step over complete round trips first. IT's
              ;; reverse leg is one frame shorter (bidi_sync.it).
              (let [span (- (* 2 length) (:bidir-adjust player))
                    distance (mod (- whole start) span)
                    reflect (if forward (<= length distance)
                                (or (< (- span length) distance)
                                    (and (= (- span length) distance) (< 0.0 frac))))]
                (if reflect
                  (do
                    (set-field! voices chn :reverse (if forward 1 0))
                    (set-field! voices chn :pos-int
                                (+ start (- span distance (if (= 0.0 frac) 0 1))))
                    (set-field! voices chn :pos-frac (if (= 0.0 frac) 0.0 (- 1.0 frac)))
                    1)
                  (do (if (and (= 0 distance) (= 0.0 frac))
                        (do (set-field! voices chn :reverse 0) 0) 0)
                      (set-field! voices chn :pos-int (+ start distance)) 1))))))
        (do (set-field! voices chn :pos-int whole) 0)))))

(dsp/defn filter-on?
  "Whether IT's resonant filter is live for this voice: the module carries the
  quirk, and the reference's own bypass does not apply — a cutoff of `0xfe` or
  more with no resonance (`mixer.c`'s `mixer_id &= ~FLAG_FILTER`)."
  {:return-type :int}
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int}]
  (if (not (:quirk-filter player))
    0
    (if (and (<= 254 (get-field voices chn :filter-vcutoff))
             (= 0 (get-field voices chn :filter-vresonance)))
      0
      1)))

(dsp/defn filter-side
  "One side of the filter, one frame: `y = a0 x + b0 y1 + b1 y2`, then the two
  poles shift. The clamp is the reference's `MIX_FILTER_CLAMP` — the filter's
  output in 16-bit sample units, twice the sample range, which in this mixer's
  normalized samples is `[-2, 2)`.

  The response is the *ideal* one. `libxmp` truncates its coefficients to
  fixed-point words and its sample and poles at every step (`>> FILTER_SHIFT`,
  `PREAMP_BITS`); that quantization is the whole of the residual left on
  `it_channel_filter.it`, and feeding this filter a truncated sample does not
  converge to it either — the reference is the less accurate of the two, so it
  is not reproduced (D66)."
  {:return-type :float}
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name side :type :int} {:name x :type :float}]
  (if (= 0 (filter-on? player voices chn))
    x
    (let [y1 (if (= 0 side) (get-field voices chn :filter-l1) (get-field voices chn :filter-r1))
          y2 (if (= 0 side) (get-field voices chn :filter-l2) (get-field voices chn :filter-r2))
          y0 (+ (* (get-field voices chn :filter-a0) x)
                (* (get-field voices chn :filter-b0) y1)
                (* (get-field voices chn :filter-b1) y2))
          y (max -2.0 (min 2.0 y0))]
      (if (= 0 side)
        (do (set-field! voices chn :filter-l2 y1)
            (set-field! voices chn :filter-l1 y)
            y)
        (do (set-field! voices chn :filter-r2 y1)
            (set-field! voices chn :filter-r1 y)
            y)))))

(dsp/defn mix-frame
  "Read and filter both sides at the same position, before advancing once."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name linear :type :int}
   {:name pos :type :int} {:name frac :type :float}]
  (let [left (filter-side player voices chn 0 (next-value voices chn 0 linear pos frac))]
    (do
      (set-field! voices chn :frame-left left)
      (if (= 0 (bit-and (get-field voices chn :flags) 128))
        (do
          (set-field! voices chn :frame-right left)
          (set-field! voices chn :filter-r1 (get-field voices chn :filter-l1))
          (set-field! voices chn :filter-r2 (get-field voices chn :filter-l2))
          0.0)
        (do (set-field! voices chn :frame-right
                        (filter-side player voices chn 1 (next-value voices chn 1 linear pos frac)))
            0.0)))))

(dsp/defn voice-frame
  "Ideal interpolation follows the musical position directly."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name linear :type :int}]
  (do
    (mix-frame player voices chn linear (get-field voices chn :pos-int) (get-field voices chn :pos-frac))
    (advance-voice player voices chn)
    0.0))

(dsp/defn start-mix-run
  "libxmp starts a fresh 16.16 cursor at each tick and loop turn, never at
  a host block boundary. Its truncation must not feed back into the pitch."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int}]
  (do
    (set-field! voices chn :mix-pos (get-field voices chn :pos-int))
    (set-field! voices chn :mix-frac (float->int (* 65536.0 (get-field voices chn :pos-frac))))
    0.0))

(dsp/defn voice-frame-faithful
  "The mixer's signed fixed-point step applies only within this run."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name linear :type :int}]
  (let [frac (get-field voices chn :mix-frac)
        pos (get-field voices chn :mix-pos)]
    (do
      (mix-frame player voices chn (* 2 linear) pos (/ (int->float frac) 65536.0))
      (if (= 1 (advance-voice player voices chn))
        (start-mix-run voices chn)
        (let [step (get-field voices chn :mix-step)
              next (+ frac (if (= 0 (get-field voices chn :reverse)) step (- 0 step)))]
          (do (set-field! voices chn :mix-pos (+ pos (bit-shift-right next 16)))
              (set-field! voices chn :mix-frac (bit-and next 65535))
              0.0))))))

(dsp/defn target-gain
  "The mixer receives the player's full volume (0..1024), not the public
  0..64 readout. Apply the module preamp before the pan multiplication."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name side :type :int}]
  (let [pan (get-field voices chn :final-pan)
        vol (floor (/ (int->float (* (:mix-volume player) (get-field voices chn :mix-vol))) 48.0))
        weight (if (get-field voices chn :surround)
                 (if (= 0 side) 128 -128)
                 (if (= 0 side) (- 128 pan) (+ 128 pan)))]
    (if (get-field voices chn :mute) 0.0 (/ (* vol (int->float weight)) 524288.0))))

(dsp/defn arm-anticlick
  "Arm one voice's anticlick *discharge*: the other half of `libxmp`'s note path,
  which keeps the sample being replaced sounding through the tick's first eighth
  (`do_anticlick`). It captures the voice's own last output and the count — both
  of which only the tick's start can still see — and both gain ramps call it."
  {:return-type :int}
  [{:name voices :struct [state/voice-state]} {:name chn :type :int} {:name ramp :type :int}]
  (if (and (= 0 (get-field voices chn :anticlick-pending))
           (not= 0 (get-field voices chn :mix-vol)))
    0
    (do
      (set-field! voices chn :anticlick-left (get-field voices chn :last-left))
      (set-field! voices chn :anticlick-right (get-field voices chn :last-right))
      (set-field! voices chn :anticlick-count ramp)
      (set-field! voices chn :anticlick-pos 0)
      (set-field! voices chn :anticlick-pending 0)
      0)))

(dsp/defn end-one-shot
  "A sample that ends inside a tick discharges its last *gained* frame
  immediately. The tail never extends past the tick (do_anticlick)."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int}]
  (do
    (set-field! voices chn :sample-ended 1)
    (set-field! voices chn :anticlick-pending 1)
    (if (< 1 (:tick-left player))
      (do (arm-anticlick voices chn (min (- (:tick-left player) 1) (:discharge-length player))) 0.0)
      0.0)))

(dsp/defn voice-discharge
  "One frame of the anticlick discharge: the squared ramp `libxmp`'s
  `do_anticlick` adds to the buffer, which the entry adds *after* the gain
  rather than before it. Its countdown runs from the captured last sample down
  to zero over `count` frames, `count - 1` of them written
  (`while ((stepmul -= stepval) > 0)`), and both gain ramps call it."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int}]
  (let [count (get-field voices chn :anticlick-count)
        pos (get-field voices chn :anticlick-pos)]
    (if (< pos count)
      (let [frac (- 1.0 (/ (int->float (+ pos 1)) (int->float count)))
            decay (* frac frac)]
        (do
          (set-field! voices chn :discharge-left
                      (* (get-field voices chn :anticlick-left) decay))
          (set-field! voices chn :discharge-right
                      (* (get-field voices chn :anticlick-right) decay))
          (set-field! voices chn :anticlick-pos (+ pos 1))
          0.0))
      (do
        (set-field! voices chn :discharge-left 0.0)
        (set-field! voices chn :discharge-right 0.0)
        0.0))))

(dsp/defn prepare-position
  "Finish a forward wrap left pending at the end of a tick. This runs
  after publication but before either mixer reads PCM or starts its cursor."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int}]
  (let [end (get-field voices chn :loop-end)
        pos (get-field voices chn :pos-int)
        ;; A full-repeat sample that has not looped yet may stand past the
        ;; loop's end legally: its end is the *sample's* until the first wrap
        ;; (`mixer/advance-voice`).
        full (if (and (< 0 (bit-and (get-field voices chn :flags) 16))
                      (= 0 (get-field voices chn :looped)))
               1 0)]
    ;; A reverse one-shot can publish a negative overshoot once. The
    ;; softmixer clamps it to zero before the next tick's PCM reads.
    (if (< pos 0)
      (do (set-field! voices chn :pos-int 0) (set-field! voices chn :pos-frac 0.0) 0) 0)
    (if (and (< 0 end) (= 0 full) (<= end pos) (= 0 (get-field voices chn :reverse)))
      (let [start (get-field voices chn :loop-start)]
        (do (set-field! voices chn :pos-int (+ start (mod (- pos start) (max 1 (- end start)))))
            0.0))
      0.0)))

(dsp/defn arm-gains
  "Give every voice the ramp its tick's frames will walk: from the gain it is
  already at to the one this tick's volume and pan ask for, in `ticksize / 8`
  steps.

  This is `libxmp`'s anticlick ramp, and without it a note *starts* at full
  gain where the reference fades in over the first eighth of a tick. Measured on
  a fixture whose volume never changes: the reference's first 120 frames of a
  960-frame tick are the full-gain value times `frame / 120`, exactly, and agree
  with it from frame 119 on.

  The gain a ramp starts *from* is zero whenever the voice has no volume to
  come from — a fresh voice, one whose note was just read (`omkamra.xmp.voices`'
  `trigger`), or one this tick turns down to silence. `libxmp` gets that from
  `setvol(0)`, which calls its `anticlick()`; the effect is that a cut is
  silent at once while a note fades in."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name channels :type :int}]
  (let [ramp (max 1 (bit-shift-right (:tick-left player) 3))
        stretch (int->float ramp)]
    (let [chn 0]
      (while (< chn channels)
        (do
          (prepare-position voices chn)
          (if (= 0 (get-field voices chn :mix-vol))
            (do (set-field! voices chn :gain-left 0.0)
                (set-field! voices chn :gain-right 0.0)
                0)
            0)
          (set-field! voices chn :gain-step-left
                      (/ (- (target-gain player voices chn 0) (get-field voices chn :gain-left))
                         stretch))
          (set-field! voices chn :gain-step-right
                      (/ (- (target-gain player voices chn 1) (get-field voices chn :gain-right))
                         stretch))
          (set-field! voices chn :gain-ramp ramp)
          (arm-anticlick voices chn ramp)
          (set! chn (+ chn 1))))
      0.0)))

(dsp/defn voice-gains
  "This frame's gain for both sides of a voice, and then one step of the ramp —
  the value is read before it moves, exactly as `libxmp` mixes `old_vl` and
  only then adds `delta_l`.

  The ramp stops at its length rather than overshooting: the last step lands on
  the target (within f32), which is what makes the gain the *next* tick ramps
  from the same number `libxmp` stores at the end of a tick."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int}]
  (do
    (set-field! voices chn :frame-gain-left (get-field voices chn :gain-left))
    (set-field! voices chn :frame-gain-right (get-field voices chn :gain-right))
    (if (< 0 (get-field voices chn :gain-ramp))
      (do
        (set-field! voices chn :gain-left
                    (+ (get-field voices chn :gain-left)
                       (get-field voices chn :gain-step-left)))
        (set-field! voices chn :gain-right
                    (+ (get-field voices chn :gain-right)
                       (get-field voices chn :gain-step-right)))
        (set-field! voices chn :gain-ramp (- (get-field voices chn :gain-ramp) 1))
        0.0)
      0.0)
    (voice-discharge voices chn)))

(dsp/defn arm-gains-faithful
  "`arm-gains` as `libxmp` computes it — the *faithful* mixer mode.

  The reference's gain is not a float line but `old_vl >> 8`, with `old_vl`
  accumulating an integer `delta_l = (vol_l - old_vl) / rampsize` once a frame.
  `vol_l` is the *untruncated* per-side volume; this kernel carries the
  multiplier `vl / 2048` as a float, and `vol_l = multiplier * 2^19` recovers the
  integer. The difference between the two ramps is a sawtooth whose period is
  `1 / frac(delta_l / 256)`, which is exactly what the whole-module diff shows
  (D66). `arm-anticlick` is shared with the ideal ramp."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name channels :type :int}]
  (let [ramp (max 1 (bit-shift-right (:tick-left player) 3))]
    (let [chn 0]
      (while (< chn channels)
        (do
          (prepare-position voices chn)
          (if (= 0 (get-field voices chn :mix-vol))
            (do (set-field! voices chn :gain-old-left 0)
                (set-field! voices chn :gain-old-right 0)
                0)
            0)
          (start-mix-run voices chn)
          (set-field! voices chn :mix-step (float->int (* 65536.0 (get-field voices chn :step))))
          (let [vol-l (float->int (* (target-gain player voices chn 0) 524288.0))
                vol-r (float->int (* (target-gain player voices chn 1) 524288.0))
                want-l (- vol-l (get-field voices chn :gain-old-left))
                want-r (- vol-r (get-field voices chn :gain-old-right))
                delta-l (float->int (/ (int->float (- want-l (rem want-l ramp)))
                                       (int->float ramp)))
                delta-r (float->int (/ (int->float (- want-r (rem want-r ramp)))
                                       (int->float ramp)))]
            (do
              (set-field! voices chn :gain-acc-left (get-field voices chn :gain-old-left))
              (set-field! voices chn :gain-acc-right (get-field voices chn :gain-old-right))
              (set-field! voices chn :gain-delta-left delta-l)
              (set-field! voices chn :gain-delta-right delta-r)
              (set-field! voices chn :gain-old-left vol-l)
              (set-field! voices chn :gain-old-right vol-r)
              0))
          (set-field! voices chn :gain-ramp ramp)
          (arm-anticlick voices chn ramp)
          (set! chn (+ chn 1))))
      0.0)))

(dsp/defn voice-gains-faithful
  "`voice-gains` as `libxmp` computes it — the *faithful* mixer mode. The gain
  is `gain-acc >> 8` over 2048, the staircase the reference mixes with, and the
  plateau is `gain-old >> 8` once the ramp has run. `voice-discharge` is shared."
  [{:name voices :struct [state/voice-state]} {:name chn :type :int}]
  (do
    (if (< 0 (get-field voices chn :gain-ramp))
      (do
        (set-field! voices chn :frame-gain-left
                    (/ (int->float (bit-shift-right (get-field voices chn :gain-acc-left) 8))
                       2048.0))
        (set-field! voices chn :frame-gain-right
                    (/ (int->float (bit-shift-right (get-field voices chn :gain-acc-right) 8))
                       2048.0))
        (set-field! voices chn :gain-acc-left
                    (+ (get-field voices chn :gain-acc-left)
                       (get-field voices chn :gain-delta-left)))
        (set-field! voices chn :gain-acc-right
                    (+ (get-field voices chn :gain-acc-right)
                       (get-field voices chn :gain-delta-right))))
      (do
        (set-field! voices chn :frame-gain-left
                    (/ (int->float (bit-shift-right (get-field voices chn :gain-old-left) 8))
                       2048.0))
        (set-field! voices chn :frame-gain-right
                    (/ (int->float (bit-shift-right (get-field voices chn :gain-old-right) 8))
                       2048.0))))
    (if (< 0 (get-field voices chn :gain-ramp))
      (do (set-field! voices chn :gain-ramp (- (get-field voices chn :gain-ramp) 1)) 0.0)
      0.0)
    (voice-discharge voices chn)))
