(ns omkamra.xmp.sequencer
  "The kernel's clock: what makes a tick, and what starts a row.

  This is the part of `libxmp`'s player that decides *when* things happen —
  `player.c`'s `xmp_play_frame`, which is one tick's worth of work. It is where
  the pre-scanner's program is consumed: a row is whatever `:program` says the
  next row is (D22), so nothing here decides *where* playback goes. A jump or a
  break in a pattern is not read at all: the scan resolved it into the program,
  and that is the whole reason the kernel needs no flow semantics.

  Every function here takes the entry's `player` record (and, where it touches a
  voice, its `voices` record array) as an explicit `:struct` parameter (`§3.2`):
  it reads and writes the entry's own state and `:data` regions, so a row can be
  read without copying anything into a call.

  **The tick.** `libxmp` calls a tracker tick a *frame* and renders one at a
  time: `libxmp_mixer_get_ticksize` is `freq * time_factor * rrate / bpm / 1000`,
  which is `rate * 2.5 / bpm` frames, truncated, and at least
  `1 << ANTICLICK_SHIFT` (8). A row lasts `speed` ticks, times `1 + delay` when
  the row asked for a delay, and `p->current_time` advances by
  `libxmp_get_frame_time` = `2500 / bpm` milliseconds per tick — the same
  arithmetic `omkamra.xmp.scan` counts a duration with, and the reason the two
  agree.

  **The order of a row.** `libxmp` runs a row's effects *before* the row's own
  length is measured: the tick counter is compared against `speed * (1 + delay)`
  with the values the row left behind, so a row that sets a speed is that
  speed's length, and a tempo it sets is the one its own ticks are rendered at.
  `start-row` reads the row and sizes the counter after it, and `begin-tick`
  computes the tick length after that."
  (:require [omkamra.dsp :as dsp]
            ;; The `:struct` parameters below name these shapes; the clj-kondo
            ;; dsp hook does not read a `:params` `:struct` container yet, so the
            ;; alias looks unused until `§3.12` (P11) teaches it to.
            #_{:clj-kondo/ignore [:unused-namespace]}
            [omkamra.xmp.state :as state]
            [omkamra.xmp.voices :as voices]))

;; Header and event layout, as `omkamra.xmp.pack` orders it. A DSP body cannot
;; call `pack/field-index` — a Clojure function is not part of the DSP language,
;; and a callee cannot reference one — so the numbers are written out here. Every
;; header number is now inside `begin!`, this kernel's only reader of the header
;; (D69); the region numbers are otherwise in `omkamra.xmp.voices`, and playback
;; is what fails first if one of those moves.
;;
;; Two of these are not plain offsets but *encodings* — the reader and the quirks
;; — and those `kernel_test` binds back to the model they come from
;; (`the-kernel-reads-the-modules-answers-where-the-model-puts-them`), so
;; reordering `module/event-types` or `module/quirks` cannot quietly change what
;; the engine thinks a module is:
;;
;;   header:  :quirks 1  :read-event-type 3  :flags 4  :initial-speed 5
;;            :initial-bpm 6  :global-volume 7  :global-volume-base 8
;;            :channels 9  :instrument-count 15  :sample-count 16
;;            :mix-volume 19  :has-midi-macros 20
;;   event (stride 8): :note 0  :ins 1  :fxt 3  :fxp 4
;;   program (stride 4): :order 0  :row 1  :next 2  :restart 3
;;   pattern (stride channels + 1): :rows 0, one track offset per channel after
;;   channel (stride 4): :pan 0  :volume 1

;; Two more `libxmp` constants, spelled where they are used (see
;; `omkamra.xmp.voices` for why a Clojure def cannot be referenced from a body):
;;
;;   MIN_TICK_FRAMES  8   `1 << ANTICLICK_SHIFT`, the shortest tick there can be
;;   MIN_BPM         20   `0.5 + time_factor * XMP_MIN_BPM / 10`, truncated

(dsp/defn frames-per-tick
  "`libxmp_mixer_get_ticksize` for a rate and a tempo: `rate * 2.5 / bpm`,
  truncated, never shorter than the anticlick ramp.

  It returns an `:int` and says so: a definition with no `:return-type` returns
  a float, and this one is a frame count."
  {:return-type :int}
  [{:name rate-arg :type :float} {:name bpm-arg :type :int}]
  (max 8 (float->int (* rate-arg (/ 2.5 (int->float bpm-arg))))))

(dsp/defn begin!
  "Read the header's start state, once, on the first block, and give every
  channel its pan and volume.

  A process's own `:init` values are compile-time literals, so the module's start
  values — speed, tempo, global volume, channel count, pitch base, the mix
  volume, its flags and quirks — can only be read from the uploaded header when
  the kernel first runs.
  The channel defaults come from the `:channels` region, which is where a MOD's
  Amiga `L R R L` panning lives (D23)."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]}]
  (do
    (set! (:channels player) (data-field :header :channels))
    (set! (:instrument-count player) (data-field :header :instrument-count))
    (set! (:sample-count player) (data-field :header :sample-count))
    (set! (:speed player) (data-field :header :initial-speed))
    (set! (:bpm player) (data-field :header :initial-bpm))
    (set! (:global-volume player) (data-field :header :global-volume))
    (set! (:gvol-base player) (data-field :header :global-volume-base))
    (set! (:mix-volume player) (data-field :header :master-volume))
    ;; Which reader the module's events are written for, resolved once. The
    ;; header carries `omkamra.xmp.module`'s `:read-event-type` as the number
    ;; its enum becomes (`0` `:mod`, `1` `:ft2`, `2` `:st3`, `3` `:it`,
    ;; `4` `:med`), and the engine asks only the questions named in the kernel's
    ;; state — so this numbering lives here and nowhere else (D68).
    (let [reader (data-field :header :read-event-type)]
      (do
        (set! (:reader-mod player) (= 0 reader))
        (set! (:reader-ft2 player) (= 1 reader))
        (set! (:reader-st3 player) (= 2 reader))
        (set! (:reader-it player) (= 3 reader))))
    ;; Impulse Tracker's bidirectional loops are a sample shorter on the way
    ;; back than everyone else's (`libxmp`'s `bidir_adjust`).
    (set! (:bidir-adjust player) (if (:reader-it player) 1 0))
    (set! (:flags player) (data-field :header :flags))
    ;; Whether the module carried an IT MIDI macro table (`m->midi`, D63).
    (set! (:midi-macros player) (< 0 (data-field :header :has-midi-macros)))
    ;; The format's quirks, resolved once from the header's mask for the same
    ;; reason as the reader above: `omkamra.xmp.module/quirks` fixes the bit
    ;; order and the engine only ever asks one bit at a time, so the order lives
    ;; here and the questions are the named fields in the kernel's state (D69).
    (let [quirks (data-field :header :quirks)]
      (do
        (set! (:quirk-env-fade player) (< 0 (bit-and quirks 2)))
        (set! (:quirk-protractor player) (< 0 (bit-and quirks 4)))
        (set! (:quirk-fine-fx player) (< 0 (bit-and quirks 32)))
        (set! (:quirk-vol-in-all player) (< 0 (bit-and quirks 64)))
        (set! (:quirk-vol-down player) (< 0 (bit-and quirks 512)))
        (set! (:quirk-uni-slide player) (< 0 (bit-and quirks 1024)))
        (set! (:quirk-it-vol-por player) (< 0 (bit-and quirks 2048)))
        (set! (:quirk-ignore-stray-por player) (< 0 (bit-and quirks 131072)))
        (set! (:quirk-vib-half player) (< 0 (bit-and quirks 524288)))
        (set! (:quirk-vib-in-all player) (< 0 (bit-and quirks 1048576)))
        (set! (:quirk-vib-inverse player) (< 0 (bit-and quirks 2097152)))
        (set! (:quirk-ins-vol player) (< 0 (bit-and quirks 16384)))
        (set! (:quirk-filter player) (< 0 (bit-and quirks 65536)))
        (set! (:quirk-keyoff-fade player) (< 0 (bit-and quirks 262144)))
        (set! (:quirk-reset-channel player) (< 0 (bit-and quirks 1073741824)))
        (set! (:quirk-pre-env player) (< 0 (bit-and quirks 4194304)))
        (set! (:quirk-it-old-fx player) (< 0 (bit-and quirks 8388608)))
        (set! (:quirk-s3m-retrig player) (< 0 (bit-and quirks 16777216)))
        (set! (:quirk-ft2-env player) (< 0 (bit-and quirks 33554432)))
        (set! (:quirk-ft2-bugs player) (< 0 (bit-and quirks 67108864)))
        (set! (:quirk-arpeggio-mem player) (< 0 (bit-and quirks 536870912)))
        (set! (:quirk-virtual player) (< 0 (bit-and quirks 32768)))))
    ;; The pool the mixer and the tick pass run, which `libxmp` sizes from the
    ;; same quirk (`libxmp_virt_on`): a format whose voices may outlive their
    ;; note gets the softmixer's whole voice count beyond its channels, and
    ;; every other format gets none, so the range is the module's own channels.
    (set! (:virtual-voices player) (if (:quirk-virtual player) 128 0))
    (set! (:playing player) 1)
    (set! (:stopped player) 0)
    (set! (:started player) 1)
    (set! (:last player) 0)
    (set! (:step player) 0)
    (set! (:order player) 0)
    (set! (:row player) 0)
    (set! (:delay player) 0)
    (set! (:ticks-left player) 0)
    (set! (:tick-left player) 0)
    (set! (:time-ms player) 0.0)
    (set! (:tick-ms player) 20.0)
    (let [chn 0]
      (while (< chn (:channels player))
        (do
          ;; Every module channel starts owning its own voice: `libxmp` sets
          ;; `vi->root` when a voice is allocated to a channel, and a voice out
          ;; of the pool is one a *replaced* note left behind, so the pool's own
          ;; range says which voices are spare (D73).
          (set-field! voices chn :root chn)
          (set-field! voices chn :pan (- (data-field :channels chn :pan) 0x80))
          ;; A channel can arrive in surround: IT writes it as a channel pan of
          ;; 100, which the loader keeps as the `:surround` channel flag rather
          ;; than a pan, and the packed channel's third field carries it.
          (set-field! voices chn :surround
                      (< 0 (bit-and (data-field :channels chn :flags) 2)))
          ;; ...and it can arrive muted, which the same flag word says.
          (set-field! voices chn :mute
                      (< 0 (bit-and (data-field :channels chn :flags) 1)))
          ;; The channel's volume is the table's second field, and it is a
          ;; *factor* in the volume the player publishes, not only in what it
          ;; plays (`libxmp`'s `xc->mastervol`, which `reset_channels` sets from
          ;; `mod->xxc[i].vol`).
          (set-field! voices chn :channel-volume
                      (data-field :channels chn :volume))
          (set! chn (+ chn 1))))
      0.0)))

(dsp/defn apply-speed
  "`FX_SPEED`, which is ProTracker's two-in-one effect: below `0x20` a speed, at
  or above it a tempo. A zero parameter changes nothing, and a tempo below the
  minimum is clamped rather than followed."
  [{:name player :struct state/player-state} {:name fxp :type :int}]
  (if (= 0 fxp)
    0.0
    (if (< fxp 0x20)
      (do (set! (:speed player) fxp) 0.0)
      (do (set! (:bpm player) (max 20 fxp)) 0.0))))

(dsp/defn apply-extended
  "`FX_EXTENDED`, of which only the pattern delay matters to the clock: `EEx`
  makes the row `1 + x` ticks' worth of ticks. Every other sub-effect belongs to
  a voice (P13b), and reading one as a delay is the classic way to play a row
  too long — so the high nibble is checked rather than assumed."
  [{:name player :struct state/player-state} {:name fxp :type :int}]
  (if (= 0xe (bit-shift-right (bit-and fxp 0xf0) 4))
    (do (set! (:delay player) (bit-and fxp 0x0f)) 0.0)
    0.0))

(dsp/defn apply-row-delay
  "The first IT SEx sets a repeat count. Unlike EEx, it restarts the tick
  counter and re-arms note delays without applying ordinary events again."
  [{:name player :struct state/player-state} {:name fxp :type :int}]
  (if (< (:row-delay player) 0)
    (do (set! (:row-delay player) fxp) 0.0) 0.0))

(dsp/defn apply-clock
  "The effects the **clock** owns, whichever slot they arrive in: `FX_SPEED`
  (ProTracker's below-`0x20`-is-a-speed form), the S3M and IT spellings of a
  speed and a tempo (`Axx`, `Txx`), and the two ways a row can be made longer.
  Everything else a slot carries belongs to a voice.

  Both slots are read because a loader may put a tempo wherever it likes — an
  XM's or an IT's volume column has its own effects — and in the reader's order,
  which is the same order the effects themselves run in."
  [{:name player :struct state/player-state} {:name fxt :type :int} {:name fxp :type :int}]
  (do
    (if (= 0x0f fxt) (apply-speed player fxp) 0.0)
    ;; `FX_S3M_SPEED` and `FX_S3M_BPM`: Scream Tracker's separate spellings,
    ;; where a zero changes nothing and a tempo below the minimum is clamped.
    (if (= 0xa3 fxt)
      (if (< 0 fxp) (do (set! (:speed player) fxp) 0.0) 0.0)
      0.0)
    (if (= 0xab fxt)
      (if (<= 20 fxp) (do (set! (:bpm player) fxp) 0.0) 0.0)
      0.0)
    (if (= 0x0e fxt) (apply-extended player fxp) 0.0)
    (if (= 0x88 fxt) (apply-row-delay player fxp) 0.0)
    0.0))

(dsp/defn read-channel
  "One channel's event on the current row: what the clock does with it, then
  what the voice does with it.

  The event is one `pack/track-event-size` record of the track region at
  `track-index + row`. `libxmp` reads a row's events channel by channel in
  order, so a later channel's speed or delay wins over an earlier one's — which
  is why this is a loop over channels and not a search for the first effect."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]} {:name chn :type :int} {:name pattern :type :int} {:name row-index :type :int}]
  (let [base (* pattern (+ (:channels player) 1))
        track (data-load :patterns (+ base 1 chn))
        event (+ track row-index)]
    (let [note (data-field :tracks event :note)
          ins (data-field :tracks event :ins)
          vol (data-field :tracks event :vol)
          fxt (data-field :tracks event :fxt)
          fxp (data-field :tracks event :fxp)
          f2t (data-field :tracks event :f2t)
          f2p (data-field :tracks event :f2p)]
      (do
        (if (= 0 (:repeating player))
          (if (:reader-it player)
            (do (apply-clock player fxt fxp) (apply-clock player f2t f2p))
            (do (apply-clock player f2t f2p) (apply-clock player fxt fxp)))
          0.0)
        ;; `read_row`'s FT2 reset, done for *every* row before the delay is even
        ;; checked: the tremor flag does not survive into a new row, so a
        ;; delayed row's pre-delay ticks keep the counter of the row before it
        ;; and do not advance it (`ft2_tremor_delay.xm`). `reset-row` clears the
        ;; whole word, but only once an event is actually read — which a
        ;; deferred one is not.
        (if (:reader-ft2 player)
          (do (set-field! voices chn :keyoff 0) (voices/clear-flag voices chn 134217728))
          0.0)
        ;; A note *delay* is the one event a row does not read: it is kept and
        ;; read on its own tick (`check_delay` → `play_channel`), which is why
        ;; the flags a deferred row leaves are the previous row's.
        (if (and (= 0x0e fxt)
                 (= 0xd (bit-shift-right (bit-and fxp 0xf0) 4))
                 (< 0 (bit-and fxp 0x0f)))
          (do (if (:reader-it player)
                (do (set-field! voices chn :fx 0)
                    ;; Even SDx beyond the row remembers an instrument (Storlek 08).
                    (if (< 0 ins) (do (set-field! voices chn :delayed-ins ins) 0) 0))
                0)
              (voices/defer-event voices chn note ins fxt fxp vol f2t f2p
                                  (+ (bit-and fxp 0x0f) 1)))
          (if (= 0 (:repeating player))
            (voices/apply-event player voices chn note ins fxt fxp vol f2t f2p)
            0.0))))))

(dsp/defn read-row
  "The initial pass and IT repeats visit the same channel events."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]}]
  (let [pattern (data-load :orders (:order player))
        chn 0]
    (do
      (set! (:frame player) 0)
      (while (and (< pattern 254) (< chn (:channels player)))
        (do (read-channel player voices chn pattern (:row player))
            (set! chn (+ chn 1))))
      (set! (:ticks-left player) (* (:speed player) (+ 1 (:delay player))))
      0.0)))

(dsp/defn start-row
  "Begin the row the program points at: read it, then size it.

  The program has already resolved every jump, break and loop (D22), so this is
  four loads — the order, row, successor and its clock-reset flag. A
  `:next` of -1 is where the scan's walk stopped (the module ended, or a guard
  caught it), and playback stops there rather than guessing what a player would
  have done."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]}]
  (let [step-index (:step player)
        previous-order (:order player)
        order-index (data-field :program step-index :order)
        row-index (data-field :program step-index :row)
        next-step (data-field :program step-index :next)]
    (do
      ;; The clock is the *scan's*, not a running total: `libxmp` re-seeds
      ;; `current_time` from `xxo_info[ord].time` whenever the order changes, and
      ;; the scan counted every earlier order's ticks to get that number — so a
      ;; module whose orders run at different tempi, or whose order table wraps,
      ;; is exactly where adding tick lengths up drifts away from it.
      ;;
      ;; `next_order` also re-seeds on a restart into the same order,
      ;; but not a Bxx within that order, even a jump to step zero.
      (if (or (= 1 (:restart player)) (not= order-index previous-order))
        (do (set! (:time-ms player) (data-load :order-times order-index)) 0.0)
        0.0)
      (set! (:restart player) (data-field :program step-index :restart))
      (set! (:order player) order-index)
      (set! (:row player) row-index)
      (set! (:delay player) 0)
      (set! (:row-delay player) -1)
      (set! (:repeating player) 0)
      (read-row player voices)
      (set! (:step player) (if (< next-step 0) step-index next-step))
      (set! (:last player) (if (< next-step 0) 1 0))
      0.0)))

(dsp/defn begin-tick
  "One tick begins: a row if one is due, then this tick's length and time.

  `libxmp`'s order is exactly this — `read_row` when the tick counter is zero,
  then `play_channel` for every channel, then the mixer — and the tick length is
  `libxmp`'s `libxmp_mixer_prepare`, which runs after the row's effects have had
  their say about the tempo."
  [{:name player :struct state/player-state} {:name voices :struct [state/voice-state]}]
  (do
    (if (<= (:ticks-left player) 0)
      (if (< 0 (:row-delay player))
        (do (set! (:row-delay player) (- (:row-delay player) 1))
            (set! (:repeating player) 1)
            (read-row player voices))
        (start-row player voices))
      (do (set! (:frame player) (+ (:frame player) 1)) 0.0))
    (set! (:ticks-left player) (- (:ticks-left player) 1))
    ;; Every channel's tick, after the row was read and before any of its
    ;; frames are rendered: `libxmp`'s `play_channel` loop.
    ;; `libxmp`'s `play_channel` loop runs over `virt_channels`, not over the
    ;; module's channels: a voice a replaced note left behind advances its own
    ;; envelopes here, and only a *module* channel's position is published
    ;; because that is what a frame info is read by.
    (let [chn 0]
      (while (< chn (+ (:channels player) (:virtual-voices player)))
        (do
          ;; `play_channel`'s first act is the delayed event, then the tick.
          (voices/run-delay player voices chn)
          (voices/tick player voices chn
                       (if (= 0 (:frame player)) 1 0)
                       (if (= 0 (mod (:frame player) (:speed player))) 1 0))
          ;; And, with the row and the tick both done, where the voice's sample
          ;; pointer now stands: `libxmp` records `info_position` here, at the
          ;; end of `play_channel` and before `libxmp_mixer_softmixer`.
          (if (< chn (:channels player))
            (do (voices/publish-position player voices chn) 0.0)
            0.0)
          (set! chn (+ chn 1)))))
    ;; The row the program ends on is *played*, like any other: the module is
    ;; over when that row's last tick has been rendered, not when its first
    ;; frame has been read.
    (if (and (= 1 (:last player)) (= 0 (:ticks-left player)) (<= (:row-delay player) 0))
      (do (set! (:playing player) 0)
          (set! (:stopped player) 1)
          0)
      0)
    (set! (:tick-left player) (frames-per-tick (:rate player) (:bpm player)))
    (set! (:discharge-length player) (bit-shift-right (:tick-left player) 3))
    ;; The tick's own length in milliseconds, kept for the entry to add once the
    ;; tick's frames have been rendered — `libxmp` adds `get_frame_time` at the
    ;; *end* of `xmp_play_frame`, so a clock read between ticks must not already
    ;; include the one it is about to play.
    (set! (:tick-ms player) (/ 2500.0 (int->float (:bpm player))))
    0.0))
