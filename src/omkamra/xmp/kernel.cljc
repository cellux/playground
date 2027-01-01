(ns omkamra.xmp.kernel
  "The player kernel: one block-mode process that plays a scanned module.

  This is the entry (and the only process) of the player. Everything it needs
  arrives through its `:data` regions — a packed module (`omkamra.xmp.pack`) and
  the program a scan of it produced (`omkamra.xmp.scan`, added to the packed set
  by `pack/with-scan`) — and everything it says to a host leaves through
  `:output` and its telemetry slots.

  **Why one process.** The kernel's state is one `player` record and one `voices`
  record array, and its helpers are `^:process-scoped` callees (Ext 3) that read
  and write those records directly. A DSP callee cannot be handed a region or a
  record to work on, so an engine has to be one *unit* — and a callee cannot
  write the unit's `:output` port either, so the block loop itself lives here
  while the clock (`omkamra.xmp.sequencer`), the voices
  (`omkamra.xmp.voices`) and the arithmetic (`omkamra.xmp.mixer`) are separate
  namespaces over the same state.

  **One frame at a time.** A block is rendered frame by frame; a tick begins
  when its own count of frames has run out, and each frame is every active
  voice's contribution — the same arithmetic `libxmp`'s voice loop performs for
  a whole tick at once, spread over the frames instead so a block never has to
  be cut to a tick boundary.

  **Telemetry** speaks the outside world's language rather than the program's:
  the order and row being played, the speed and tempo in force, whether playback
  is running, and the elapsed time in milliseconds. A host wants a position, not
  a step index.

  **The state is sized for the largest module** (`libxmp`'s `XMP_MAX_CHANNELS`
  is 64) because a process's state is sized at compile time; the header's
  `:channels` is what the mixer and the row reader loop over."
  (:require [omkamra.dsp :as dsp]
            [omkamra.xmp.gen :as gen]
            [omkamra.xmp.mixer :as mixer]
            [omkamra.xmp.sequencer :as sequencer]
            [omkamra.xmp.state :as state]))

(gen/defplayer-variants
  [["" {:mixer :ideal}]
   ["-faithful" {:mixer :faithful}]]
  (dsp/defn kernel
    "Play a packed, scanned module for `frames` frames."
    {:state [{:name player
              :fields [{:name started :type :int :init 0}
                       {:name playing :type :int :init 0}
                       {:name stopped :type :int :init 0}
                       {:name last :type :int :init 0}
                       {:name step :type :int :init 0}
                       {:name restart :type :int :init 1}
                       {:name order :type :int :init 0}
                       {:name row :type :int :init 0}
                       {:name row-delay :type :int :init -1}
                       {:name repeating :type :int :init 0}
                       {:name delay :type :int :init 0}
                       {:name speed :type :int :init 6}
                       {:name bpm :type :int :init 125}
                     ;; The tick's index within its row, which is what decides
                     ;; whether a slide runs ("the row's first tick").
                       {:name frame :type :int :init 0}
                       {:name ticks-left :type :int :init 0}
                       {:name discharge-length :type :int :init 0}
                       {:name tick-left :type :int :init 0}
                       {:name channels :type :int :init 4}
                     ;; How many instruments and samples the module's tables
                     ;; hold. A row names an instrument or a sample *number*, so
                     ;; these are the bounds every lookup is checked against —
                     ;; named here so `sequencer/begin!` stays the kernel's only
                     ;; reader of the header region (D68).
                       {:name instrument-count :type :int :init 0}
                       {:name sample-count :type :int :init 0}
                       {:name global-volume :type :int :init 64}
                     ;; The volume the module's own `Vxx` parameter and the
                     ;; mixer's scale are on: 64 for the trackers that reserve a
                     ;; byte for the global volume, 128 for Impulse Tracker.
                       {:name gvol-base :type :int :init 64}
                     ;; The module's mix volume, on the base every format that
                     ;; has one uses (`libxmp`'s `m->mvol`/`m->mvolbase`): it
                     ;; scales the whole mix, so the mixer reads it, and 48 is
                     ;; both the base and the no-op.
                       {:name mix-volume :type :int :init 48}
                       {:name flags :type :int :init 0}
                     ;; The format's quirks, one named question per bit the
                     ;; engine asks. `sequencer/begin!` resolves them from the
                     ;; header's mask once, so no function here holds a raw bit
                     ;; (D69). The names are `omkamra.xmp.module/quirks`'s
                     ;; keywords — the bits `libxmp` calls `QUIRK_*` — and each
                     ;; is a boolean because the kernel only ever asks it as a
                     ;; question.
                       {:name quirk-env-fade :type :boolean :init false}
                       {:name quirk-protractor :type :boolean :init false}
                       {:name quirk-fine-fx :type :boolean :init false}
                       {:name quirk-vol-in-all :type :boolean :init false}
                       {:name quirk-vol-down :type :boolean :init false}
                       {:name quirk-uni-slide :type :boolean :init false}
                       {:name quirk-it-vol-por :type :boolean :init false}
                       {:name quirk-ignore-stray-por :type :boolean :init false}
                       {:name quirk-vib-half :type :boolean :init false}
                       {:name quirk-vib-in-all :type :boolean :init false}
                       {:name quirk-vib-inverse :type :boolean :init false}
                       {:name quirk-ins-vol :type :boolean :init false}
                       {:name quirk-filter :type :boolean :init false}
                       {:name quirk-keyoff-fade :type :boolean :init false}
                       {:name quirk-reset-channel :type :boolean :init false}
                       {:name quirk-pre-env :type :boolean :init false}
                       {:name quirk-it-old-fx :type :boolean :init false}
                       {:name quirk-s3m-retrig :type :boolean :init false}
                       {:name quirk-ft2-env :type :boolean :init false}
                       {:name quirk-ft2-bugs :type :boolean :init false}
                       {:name quirk-arpeggio-mem :type :boolean :init false}
                     ;; `QUIRK_VIRTUAL`, bit 15: whether this format's voices
                     ;; may outlive the note that played them (`libxmp`'s
                     ;; `libxmp_virt_on`, which is what sizes its voice array).
                     ;; Only the IT family sets it.
                       {:name quirk-virtual :type :boolean :init false}
                     ;; How many voices beyond the module's own channels the
                     ;; mixer and the tick pass run — `libxmp`'s
                     ;; `virt_channels = num_tracks + SMIX_NUMVOC` when the
                     ;; quirk is set and `num_tracks` when it is not, so this is
                     ;; 128 or 0 and it is read from the quirk, once, here.
                       {:name virtual-voices :type :int :init 0}
                     ;; Whether the module carries an IT MIDI macro table (D63).
                     ;; This is `libxmp`'s `m->midi != NULL`: a file with the
                     ;; header flag set has a table even when every entry is
                     ;; empty, and only a file *without* one gets the engine's
                     ;; default `Zxx` behaviour.
                       {:name midi-macros :type :boolean :init false}
                     ;; The scratch a macro walk needs while it runs, on the player
                     ;; rather than on a voice because it lives only inside one
                     ;; `execute-midi-macro` call: `libxmp`'s `midi_stream`
                     ;; cursor and its one-nibble lookahead. Process-wide is safe
                     ;; because a channel's macro runs to completion before any
                     ;; other work.
                       {:name macro-pos :type :int :init 0}
                       {:name macro-buffer :type :int :init -1}
                     ;; Which event reader the module's events are written for,
                     ;; as one named question per reader that behaves
                     ;; differently. The header packs `omkamra.xmp.module`'s
                     ;; `:read-event-type` as a number; `sequencer/begin!`
                     ;; resolves that numbering once, so no other function
                     ;; compares against it (D68). The reader a module needs is
                     ;; data that arrives with it, and this is where the kernel
                     ;; names what it asks of that data.
                       {:name reader-mod :type :boolean :init false}
                       {:name reader-ft2 :type :boolean :init false}
                       {:name reader-st3 :type :boolean :init false}
                       {:name reader-it :type :boolean :init false}
                       {:name rate :type :float :init 48000.0}
                     ;; IT's tempo slide (`T0x`/`T1x`), which a channel's flag
                     ;; arms and which the tick pass walks one step at a time.
                       {:name tempo-slide :type :int :init 0}
                       {:name tick-ms :type :float :init 20.0}
                     ;; The random-number generator's state: `libxmp` keeps one
                     ;; for the whole context and seeds it from the clock, which
                     ;; is why a module that uses its random LFO waveform or an
                     ;; instrument's volume/pan swing renders *differently in
                     ;; every run* of the reference. This one is seeded from a
                     ;; constant, so this kernel is reproducible where libxmp is
                     ;; not (`XMP-T6`).
                       {:name rng :type :int :init 20250101}
                     ;; Whether a bidirectional loop shortens its backward pass
                     ;; by one sample — Impulse Tracker's own mixer does and
                     ;; every other format's does not (`mixer.c`'s
                     ;; `bidir_adjust`, from the player mode). The file says
                     ;; which player mode it is in header field 3.
                       {:name bidir-adjust :type :int :init 0}
                       {:name time-ms :type :float :init 0.0}]}
             {:name voices
              :size 192
              :fields [{:name active :type :int :init 0}
                     ;; The NNA action (or DCA) this voice will perform when the
                     ;; note it is playing is replaced, and the status of one it
                     ;; already is: `libxmp`'s `vi->act`, which holds either
                     ;; because `DCA_CUT/OFF/FADE` are literally
                     ;; `NNA_CUT/OFF/FADE` (`xmp.h`'s own definitions). Zero is
                     ;; `NNA_CUT` — the voice is finished with when replaced —
                     ;; so a voice at rest is 0.
                       {:name act :type :int :init 0}
                     ;; 2 at the final mixed frame, 1 once its discharge is armed.
                       {:name sample-ended :type :int :init 0}
                     ;; The module channel this voice came from — `libxmp`'s
                     ;; `vi->root`. A module channel's voice is its own root; a
                     ;; voice a replaced note left behind keeps the root of the
                     ;; channel it outlived. -1 is `FREE`: not any channel's,
                     ;; which is how the pool finds a spare (`alloc_voice`).
                       {:name root :type :int :init -1}
                       {:name pos-int :type :int :init 0}
                       {:name pos-frac :type :float :init 0.0}
                       {:name mix-pos :type :int :init 0}
                       {:name mix-frac :type :int :init 0}
                       {:name mix-step :type :int :init 0}
                     ;; Where the sample pointer stood when this tick's row had
                     ;; been read, which is the position a *host* wants:
                     ;; `libxmp` reads `xc->info_position` at the end of
                     ;; `play_channel`, after the row's effects and before any of
                     ;; the tick's frames, so a position read before the row is
                     ;; off by everything the row's effects move (a new note is
                     ;; a seek to zero) and one read after its frames is a
                     ;; tick's worth of samples too far.
                       {:name row-pos :type :int :init 0}
                     ;; Which way a bidirectional loop is running: 0 forward, 1
                     ;; backward (`libxmp`'s `VOICE_REVERSE`, which its mixer
                     ;; flips at each end of the loop).
                       {:name reverse :type :int :init 0}
                     ;; Whether this voice's *effective* loop is bidirectional.
                     ;; Which loop that is — the sample's own or its sustain
                     ;; range — is decided when the sample is read, so the
                     ;; mixer asks one question instead of two
                     ;; (`libxmp`'s `VOICE_BIDIR`, from `adjust_voice_end`).
                       {:name loop-bidir :type :int :init 0}
                     ;; Whether this voice has looped *yet* (`libxmp`'s
                     ;; `SAMPLE_LOOP`, set on the first wrap and cleared when a
                     ;; note takes a sample): a full-repeat sample plays to the
                     ;; end of the sample on that first pass, and only then does
                     ;; the loop's own end apply (`mixer/advance-voice`).
                       {:name looped :type :int :init 0}
                       {:name step :type :float :init 0.0}
                       {:name period :type :float :init 0.0}
                       {:name note :type :int :init 0}
                     ;; The *key* the voice last played (`libxmp`'s `xc->key`),
                     ;; which is what an instrument row with no note of its own
                     ;; reads an instrument at (P13c2c).
                       {:name key :type :int :init -1}
                       {:name sample :type :int :init -1}
                       {:name volume :type :int :init 0}
                       {:name pan :type :int :init 0}
                     ;; The rate this voice's sample plays at (`libxmp`'s
                     ;; `c5spd`), read with the sample header: a per-sample
                     ;; fact, and not the module's `:c4-rate`.
                       {:name c2spd :type :int :init 0}
                       {:name pcm-base :type :int :init 0}
                     ;; The frame's contribution, one value per side, left there
                     ;; by the mixer (`mixer/voice-frame`) for this loop to gain
                     ;; and store: a stereo sample's two channels differ, a
                     ;; mono sample's do not.
                       {:name frame-left :type :float :init 0.0}
                       {:name frame-right :type :float :init 0.0}
                     ;; The matching pair of gains, which ramp across a tick
                     ;; rather than jumping at its start (`mixer/arm-gains`).
                       {:name frame-gain-left :type :float :init 0.0}
                       {:name frame-gain-right :type :float :init 0.0}
                     ;; Where each side's gain is now and which way it is going:
                     ;; the ramp `arm-gains` arms and `voice-gains` walks.
                       {:name gain-left :type :float :init 0.0}
                       {:name gain-right :type :float :init 0.0}
                       {:name gain-step-left :type :float :init 0.0}
                       {:name gain-step-right :type :float :init 0.0}
                       {:name gain-ramp :type :int :init 0}
                     ;; `libxmp`'s `old_vl`/`old_vr`, the *untruncated* integer
                     ;; volume its `>>8` quantizes: the state the *faithful*
                     ;; mixer mode ramps (D66). `gain-old` is what the next tick
                     ;; ramps from (a note or a cut zeroes it); `gain-acc` is
                     ;; this tick's running copy. Present in both modes; only
                     ;; the faithful one reads them.
                       {:name gain-old-left :type :int :init 0}
                       {:name gain-old-right :type :int :init 0}
                       {:name gain-acc-left :type :int :init 0}
                       {:name gain-acc-right :type :int :init 0}
                       {:name gain-delta-left :type :int :init 0}
                       {:name gain-delta-right :type :int :init 0}
                       {:name length :type :int :init 0}
                       {:name loop-start :type :int :init 0}
                       {:name loop-end :type :int :init 0}
                       {:name flags :type :int :init 0}
                       {:name offset :type :int :init 0}
                       {:name offset-memory :type :int :init 0}
                       {:name offset-row :type :int :init 0}
                       {:name key-memory :type :int :init 0}
                       {:name mix-vol :type :int :init 0}
                     ;; The row's effect state (P13b): the flags and memories a
                     ;; row sets and every tick of the row reads, and the values
                     ;; the tick's pass derives from the bases above.
                       {:name ins :type :int :init 0}
                     ;; The subinstrument's *global volume level* (`libxmp`'s
                     ;; `xc->gvl`), which an IT instrument's own volume is
                     ;; scaled by when the module has `QUIRK_INSVOL`.
                       {:name gvl :type :int :init 64}
                     ;; The channel's own volume, `libxmp`'s `xc->mastervol`:
                     ;; the module's channel table gives it (the `:channels`
                     ;; region's second field, a *file* fact like its pan) and
                     ;; IT's `Mxx` moves it. It is a factor in the volume the
                     ;; reference publishes and not only in what its mixer
                     ;; plays, which is why a module whose channel table says
                     ;; 16 plays — and reports — a quarter volume.
                       {:name channel-volume :type :int :init 64}
                     ;; The last instrument a *row named* (`libxmp`'s
                     ;; `xc->old_ins`): FT2 gives it to a note that names none.
                       {:name old-ins :type :int :init 0}
                       {:name fx :type :int :init 0}
                       {:name arp-count :type :int :init 0}
                       {:name arp-size :type :int :init 1}
                       {:name arp-1 :type :int :init 0}
                       {:name arp-2 :type :int :init 0}
                       {:name finetune :type :int :init 0}
                       {:name freq-slide :type :int :init 0}
                       {:name freq-fslide :type :float :init 0.0}
                       {:name freq-down-memory :type :int :init 0}
                       {:name freq-memory :type :int :init 0}
                       {:name fine-up-memory :type :int :init 0}
                       {:name fine-down-memory :type :int :init 0}
                       {:name porta-slide :type :int :init 0}
                       {:name porta-target :type :float :init -1.0}
                       {:name porta-dir :type :int :init 0}
                       {:name porta-memory :type :int :init 0}
                     ;; The two low-frequency oscillators (P13b2): vibrato moves
                     ;; the period, tremolo the volume, and each has its own
                     ;; phase, rate, depth, waveform and memory — `libxmp`'s
                     ;; `struct lfo`, plus the memory a zero parameter recalls.
                       {:name vib-phase :type :int :init 0}
                       {:name vib-rate :type :int :init 0}
                       {:name vib-depth :type :int :init 0}
                       {:name vib-type :type :int :init 0}
                       {:name vib-memory :type :int :init 0}
                       {:name trem-phase :type :int :init 0}
                       {:name trem-rate :type :int :init 0}
                       {:name trem-depth :type :int :init 0}
                       {:name trem-type :type :int :init 0}
                       {:name trem-memory :type :int :init 0}
                     ;; The volume, pan and global-volume slides (P13b3/P13b4):
                     ;; a plain slide moves on every tick but a row's first, a
                     ;; fine one only there, and each remembers its last
                     ;; parameter — the fine volume slides one per direction.
                       {:name vol-slide :type :int :init 0}
                       {:name vol-fslide :type :int :init 0}
                       {:name vol-memory :type :int :init 0}
                       {:name fine-vol-up-memory :type :int :init 0}
                       {:name fine-vol-down-memory :type :int :init 0}
                       {:name gvol-slide :type :int :init 0}
                       {:name gvol-fslide :type :int :init 0}
                       {:name gvol-memory :type :int :init 0}
                       {:name pan-slide :type :int :init 0}
                       {:name pan-fslide :type :int :init 0}
                       {:name pan-memory :type :int :init 0}
                       {:name panb-phase :type :int :init 0}
                       {:name panb-rate :type :int :init 0}
                       {:name panb-depth :type :int :init 0}
                       {:name panb-type :type :int :init 0}
                     ;; The retrigger and the tremor, which are counters rather
                     ;; than slides: both run down and act when they reach zero.
                       {:name retrig-count :type :int :init 0}
                       {:name retrig-val :type :int :init 0}
                       {:name retrig-type :type :int :init 0}
                       {:name retrig-limit :type :int :init 0}
                       {:name tremor-up :type :int :init 0}
                       {:name tremor-down :type :int :init 0}
                       {:name tremor-count :type :int :init 0}
                       {:name tremor-memory :type :int :init 0}
                     ;; An `EDx` note delay: the event a row left unread, and
                     ;; the ticks left before it is read.
                       {:name delay :type :int :init 0}
                       {:name delay-note :type :int :init 0}
                       {:name delayed-ins :type :int :init 0}
                       {:name delay-ins :type :int :init 0}
                       {:name delay-fxt :type :int :init 0}
                       {:name delay-fxp :type :int :init 0}
                     ;; The volume *column*'s slides, beside the effect
                     ;; column's: their own value, and their own memory.
                       {:name vol-slide-2 :type :int :init 0}
                       {:name vol-fslide-2 :type :int :init 0}
                       {:name vol-memory-2 :type :int :init 0}
                       {:name arp-memory :type :int :init 0}
                       {:name delay-vol :type :int :init 0}
                       {:name delay-f2t :type :int :init 0}
                       {:name delay-f2p :type :int :init 0}
                       {:name pitchbend :type :int :init 0}
                       {:name final-period :type :float :init 0.0}
                       {:name final-volume :type :int :init 0}
                       {:name final-pan :type :int :init 0}
                     ;; Whether this voice plays in `libxmp`'s surround: the two
                     ;; sides are a *difference*, so the right channel is the
                     ;; left negated and the voice publishes a centred pan
                     ;; whatever pan it otherwise carries. IT sets it per
                     ;; channel in the file (a channel pan of 100, which the
                     ;; loader keeps as a channel flag) or with `S9x`, the
                     ;; `0x8d` effect.
                       {:name surround :type :boolean :init false}
                     ;; Whether the module's own channel table mutes this
                     ;; channel. It is a *rendering* fact and not a published
                     ;; one: `libxmp` zeroes the voice's mixer volume for a
                     ;; muted channel (`libxmp_virt_setvol`, which every volume
                     ;; change goes through) while the channel's published
                     ;; volume is left alone, so the effect is heard and not
                     ;; seen.
                       {:name mute :type :boolean :init false}
                     ;; The note's own state machine (`libxmp`'s `xc->note`),
                     ;; which the envelopes read and write: whether the key is
                     ;; off, whether the envelope has been released, whether it
                     ;; has ended, whether the note is faded out.
                       {:name note-flags :type :int :init 0}
                     ;; The three envelopes' positions (`xc->v_idx`, `p_idx`,
                     ;; `f_idx`): cleared channel memory starts at 0. A normal
                     ;; note resets these to -1; a carrying envelope skips that.
                       {:name v-idx :type :int :init 0}
                       {:name p-idx :type :int :init 0}
                       {:name f-idx :type :int :init 0}
                     ;; The fade-out, and the instrument's own rate for it:
                     ;; `libxmp` keeps the note at `0x10000` (unity, in 16-bit
                     ;; output units) and subtracts the instrument's rate per
                     ;; tick once a note is releasing.
                       {:name fadeout :type :int :init 0}
                       {:name ins-fade :type :int :init 0}
                     ;; `Kxx`'s countdown, which `play_channel` walks and which
                     ;; fires the release when it reaches zero.
                       {:name keyoff :type :int :init 0}
                     ;; The instrument's own vibrato (`xc->insvib`): an LFO with
                     ;; its own waveform, depth, rate and *sweep*, which ramps
                     ;; the depth up after a note starts.
                       {:name insvib-phase :type :int :init 0}
                       {:name insvib-type :type :int :init 0}
                       {:name insvib-depth :type :int :init 0}
                       {:name insvib-rate :type :int :init 0}
                       {:name insvib-sweep :type :int :init 0}
                     ;; The random swing a note drew: a volume variation in
                     ;; percent and a pan variation in eighths of the pan range
                     ;; (`xc->rvv`, `xc->rpv`), both fixed for the note.
                       {:name rvv :type :int :init 0}
                       {:name rpv :type :int :init 0}
                     ;; Whether this row's *effects* set the pan. `libxmp`
                     ;; processes a row's effects after its note, so a `8xx`
                     ;; beside a note cancels the pan swing the note just drew
                     ;; (`storlek_20`); this kernel reads a note last, so the
                     ;; row has to say so for the draw to be skipped.
                       {:name pan-set-row :type :int :init 0}
                     ;; IT's resonant filter (`it_channel_filter.it`, P13c4).
                     ;; The first four are `libxmp`'s `xc->filter`: the cutoff
                     ;; and resonance an instrument or macro set, the envelope
                     ;; position (256 while the pitch envelope is not a filter),
                     ;; and whether a cutoff of 127 may switch the filter off.
                     ;; The cutoff starts at `0xff`, which with no resonance is
                     ;; the mixer's bypass — a channel no instrument has set a
                     ;; filter on is not filtered (`player.c`: `filter.cutoff =
                     ;; 0xff` at channel init).
                       {:name filter-cutoff :type :int :init 255}
                       {:name filter-resonance :type :int :init 0}
                       {:name filter-envelope :type :int :init 256}
                       {:name filter-can-disable :type :int :init 0}
                     ;; The next two are `vi->filter`'s *effective* pair — what
                     ;; the mixer reads and what decides the bypass when a
                     ;; cutoff of 255 meets no resonance.
                       {:name filter-vcutoff :type :int :init 0}
                       {:name filter-vresonance :type :int :init 0}
                     ;; `libxmp_filter_setup`'s three coefficients, and the two
                     ;; poles of state per side (fl1/fl2, fr1/fr2). The mixer
                     ;; here is f32, so the coefficients are the ratios the
                     ;; reference scales by `1 << 22` for its fixed-point
                     ;; arithmetic; their identity is 1, 0, 0.
                       {:name filter-a0 :type :float :init 1.0}
                       {:name filter-b0 :type :float :init 0.0}
                       {:name filter-b1 :type :float :init 0.0}
                       {:name filter-l1 :type :float :init 0.0}
                       {:name filter-l2 :type :float :init 0.0}
                       {:name filter-r1 :type :float :init 0.0}
                       {:name filter-r2 :type :float :init 0.0}
                     ;; `libxmp`'s `xc->macro`: the value a `Zxx` runs with, the
                     ;; active parameter macro a `SFx` selects, and the target
                     ;; and per-tick step of a *smooth* macro (`ZBx`). The
                     ;; value is a float because a smooth macro slides it.
                       {:name macro-val :type :float :init 0.0}
                       {:name macro-target :type :float :init 0.0}
                       {:name macro-slide :type :float :init 0.0}
                       {:name macro-active :type :int :init 0}
                     ;; The two values a macro's live `u`/`x` nibbles read: the
                     ;; *previous* tick's computed volume (before its master
                     ;; scaling) and its pan before the `+0x80` a frame info
                     ;; adds. `update_midi_macro` runs before `process_volume`
                     ;; and `process_pan`, so these are last tick's numbers.
                       {:name macro-finalvol :type :int :init 0}
                       {:name macro-notepan :type :int :init 0}
                     ;; `libxmp`'s *second* anticlick, which its note path arms
                     ;; beside the gain ramp: `vi->sleft`/`sright` — the voice's
                     ;; own last output per side — discharged into the tick's
                     ;; first eighth as a squared ramp (`do_anticlick`). Without
                     ;; it a note that replaces one already sounding drops to
                     ;; silence where the reference keeps a decaying tail;
                     ;; `it_channel_filter.it`'s retriggers measured it.
                       {:name last-left :type :float :init 0.0}
                       {:name last-right :type :float :init 0.0}
                       {:name anticlick-pending :type :int :init 0}
                       {:name anticlick-left :type :float :init 0.0}
                       {:name anticlick-right :type :float :init 0.0}
                       {:name anticlick-count :type :int :init 0}
                       {:name anticlick-pos :type :int :init 0}
                       {:name discharge-left :type :float :init 0.0}
                       {:name discharge-right :type :float :init 0.0}]}]
     :process {:input false
               :execution :block
               :controls []
               :output-channels 2
               :telemetry [{:name order :type :int}
                           {:name row :type :int}
                           {:name speed :type :int}
                           {:name bpm :type :int}
                           {:name playing :type :int}
                           {:name time-ms :type :float}]
               :data [{:name :header :type :i32 :access :read
                       :struct state/header-layout}
                      {:name :orders :type :i32 :access :read}
                      {:name :patterns :type :i32 :access :read}
                      {:name :tracks :type :i32 :access :read
                       :struct state/event-layout}
                      {:name :channels :type :i32 :access :read
                       :struct state/channel-layout}
                      {:name :instruments :type :i32 :access :read
                       :struct state/instrument-layout}
                      {:name :keymaps :type :i32 :access :read}
                      {:name :subinstruments :type :i32 :access :read
                       :struct state/subinstrument-layout}
                      {:name :envelopes :type :i32 :access :read
                       :struct state/envelope-layout}
                      {:name :envelope-points :type :i32 :access :read}
                      {:name :samples :type :i32 :access :read
                       :struct state/sample-layout}
                      {:name :pcm :type :i16 :access :read}
                    ;; The IT MIDI macro table (D63): one token stream per macro,
                    ;; `midi-macro-size` cells each, `midi-param-count`
                    ;; parametered macros then `midi-fixed-count` fixed ones.
                    ;; All `-1` when the module carries no table.
                      {:name :midi-macros :type :i32 :access :read}
                      {:name :program :type :i32 :access :read
                       :struct state/program-layout}
                    ;; The time each order starts, from the scan: what the clock
                    ;; is reset *to* when the walk leaves an order (`libxmp`'s
                    ;; `xxo_info[ord].time`, which `next_order` loads).
                      {:name :order-times :type :f32 :access :read}]}}
    []
    (do
      (set! (:rate player) sample-rate)
      (if (= 0 (:started player))
        (sequencer/begin!)
        0.0)
    ;; The kernel owns its output: a host may hand back a buffer it has already
    ;; used, so every frame this call renders is written from zero rather than
    ;; added to whatever was there. (Voices still sum into it *within* the call —
    ;; that is the mixer — but the block starts clean.)
      (let [index 0]
        (while (< index frames)
          (do
            (buffer-store :output 0 index 0.0)
            (buffer-store :output 1 index 0.0)
            (set! index (+ index 1)))))
    ;; `frame` is the block body's own mutable cursor (Ext 4): the target
    ;; declares it at zero and never advances it, so this loop owns it.
      (while (< frame frames)
        (do
          ;; A tick begins when its own frames have run out; the row it reads
          ;; and the tempo it sets are what this tick and the next are rendered
          ;; at (`begin-tick` computes the tick length).
          (if (<= (:tick-left player) 0)
            (do
              (sequencer/begin-tick)
            ;; The row is read and every voice has this tick's volume, so the
            ;; gains can be armed against the tick's own length.
              (mixer/arm-gains (+ (:channels player) (:virtual-voices player)))
              0.0)
            0.0)
          ;; The whole live range: the module's own channels and, where the
          ;; format allows them, the voices a replaced note left behind
          ;; (`libxmp` mixes `virt_channels` of them and skips an inactive voice
          ;; inside the frame, which is what `voice-frame` already does).
          (let [chn 0]
            (while (< chn (+ (:channels player) (:virtual-voices player)))
              (do
              ;; One frame of one voice: its two sides, then their gains, and
              ;; the voice advances inside `voice-frame`.
                (do
                ;; The literal is `libxmp`'s default interpolation,
                ;; `XMP_INTERP_LINEAR`, and it is passed here rather than
                ;; decided in the mixer so that the choice is a property of the
                ;; compiled kernel: a host that wants nearest neighbor compiles
                ;; the same source with a zero.
                  (if (< 0 (get-field voices chn :active))
                    (mixer/voice-frame chn 1)
                    (do (set-field! voices chn :frame-left 0.0)
                        (set-field! voices chn :frame-right 0.0)
                        0.0))
                  (mixer/voice-gains chn)
                ;; What this voice contributes this frame: the gained sample
                ;; plus, right after a note, the decaying tail of the one it
                ;; replaced (`voice-gains`' discharge). The gained sample is
                ;; saved as the voice's last output for the *next* note's tail
                ;; — `libxmp`'s `vi->sleft`, which is the mixed sample and not
                ;; the discharge added beside it.
                  (let [mixed-left (* (get-field voices chn :frame-left)
                                      (get-field voices chn :frame-gain-left))
                        mixed-right (* (get-field voices chn :frame-right)
                                       (get-field voices chn :frame-gain-right))]
                    (set-field! voices chn :last-left mixed-left)
                    (set-field! voices chn :last-right mixed-right)
                    (if (= 2 (get-field voices chn :sample-ended))
                      (mixer/end-one-shot chn) 0.0)
                    (buffer-store :output 0 frame
                                  (+ (buffer-load :output 0 frame)
                                     mixed-left
                                     (get-field voices chn :discharge-left)))
                    (buffer-store :output 1 frame
                                  (+ (buffer-load :output 1 frame)
                                     mixed-right
                                     (get-field voices chn :discharge-right)))))
                (set! chn (+ chn 1)))))
          (set! frame (+ frame 1))
          (set! (:tick-left player) (- (:tick-left player) 1))
          (if (= 0 (:tick-left player))
            (do (set! (:time-ms player) (+ (:time-ms player) (:tick-ms player))) 0)
            0)))
      (set! order (:order player))
      (set! row (:row player))
      (set! speed (:speed player))
      (set! bpm (:bpm player))
      (set! playing (:playing player))
      (set! time-ms (:time-ms player))
      0.0)))
