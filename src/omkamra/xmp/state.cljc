(ns omkamra.xmp.state
  "The shapes of the typed regions an `omkamra.xmp` module is packed into, as
  `omkamra.dsp.layout` structs shared by the packer and the kernel (`§3.9`).

  `omkamra.xmp.pack` and the playback kernel used to agree on the layout of
  `:header`, `:channels`, `:instruments`, `:subinstruments`, `:envelopes`,
  `:samples`, `:program` and `:tracks` by a comment, an offset constant and a
  latitude giveaway: a field inserted into a region would silently misread the
  region rather than fail. Naming the shape here, in one place, lets the packer
  write and the kernel read a field by name — `layout/field-index` on this side,
  `data-field` on that side — and the linker refuses a shape whose leaf type
  disagrees with its region's storage type.

  This namespace requires only `omkamra.dsp.layout`, never `omkamra.dsp` or its
  compiler, so requiring it pulls no `malli`/`squint`/`sci` into a player bundle
  (`D77`). A field is a single `:i32` element: every region but the `:i16` PCM
  pool is integer, and a kernel reads a packed field as an int. `event-layout`
  has the same field order as `omkamra.xmp.module/event-fields`; a test pins the
  two together, because the model's event order is a model fact that cannot
  depend on a layout namespace."
  (:require [omkamra.dsp.layout :as layout]))

;; The header region (22 fields).
(layout/defstruct header-layout
  [{:name :format :type :int}
   {:name :quirks :type :int}
   {:name :flow-mode :type :int}
   {:name :read-event-type :type :int}
   {:name :flags :type :int}
   {:name :initial-speed :type :int}
   {:name :initial-bpm :type :int}
   {:name :global-volume :type :int}
   {:name :global-volume-base :type :int}
   {:name :channels :type :int}
   {:name :order-length :type :int}
   {:name :end-order :type :int}
   {:name :restart :type :int}
   {:name :pattern-count :type :int}
   {:name :track-count :type :int}
   {:name :instrument-count :type :int}
   {:name :sample-count :type :int}
   {:name :pcm-frames :type :int}
   {:name :tracker-version :type :int}
   {:name :master-volume :type :int}
   {:name :has-midi-macros :type :int}
   {:name :version :type :int}])

;; One channel's defaults.
(layout/defstruct channel-layout
  [{:name :pan :type :int}
   {:name :volume :type :int}
   {:name :flags :type :int}
   {:name :reserved :type :int}])

;; One instrument header. The three envelopes are contiguous, so
;; `:envelope-offset` names the volume envelope and `+1`/`+2` are pan/frequency.
(layout/defstruct instrument-layout
  [{:name :volume :type :int}
   {:name :fadeout :type :int}
   {:name :subinstrument-count :type :int}
   {:name :subinstrument-offset :type :int}
   {:name :keymap-offset :type :int}
   {:name :keymap-length :type :int}
   {:name :envelope-offset :type :int}
   {:name :reserved-0 :type :int}
   {:name :reserved-1 :type :int}
   {:name :reserved-2 :type :int}
   {:name :reserved-3 :type :int}
   {:name :reserved-4 :type :int}
   {:name :reserved-5 :type :int}
   {:name :reserved-6 :type :int}
   {:name :reserved-7 :type :int}
   {:name :reserved-8 :type :int}])

(layout/defstruct subinstrument-layout
  [{:name :volume :type :int}
   {:name :global-volume :type :int}
   {:name :pan :type :int}
   {:name :transpose :type :int}
   {:name :finetune :type :int}
   {:name :vibrato-waveform :type :int}
   {:name :vibrato-depth :type :int}
   {:name :vibrato-rate :type :int}
   {:name :vibrato-sweep :type :int}
   {:name :random-variation :type :int}
   {:name :sample :type :int}
   {:name :nna :type :int}
   {:name :dct :type :int}
   {:name :dca :type :int}
   {:name :initial-filter-cutoff :type :int}
   {:name :initial-filter-resonance :type :int}])

;; One envelope header; `:points-offset` indexes `:envelope-points` (-1 for an
;; empty envelope).
(layout/defstruct envelope-layout
  [{:name :flags :type :int}
   {:name :point-count :type :int}
   {:name :scale :type :int}
   {:name :sustain :type :int}
   {:name :sustain-end :type :int}
   {:name :loop-start :type :int}
   {:name :loop-end :type :int}
   {:name :points-offset :type :int}])

;; One sample header. `:pcm-offset`, `:length` and the loop bounds are in the
;; units `omkamra.xmp.pack` documents: a value index into the pool and frame
;; counts.
(layout/defstruct sample-layout
  [{:name :pcm-offset :type :int}
   {:name :length :type :int}
   {:name :loop-start :type :int}
   {:name :loop-end :type :int}
   {:name :sustain-start :type :int}
   {:name :sustain-end :type :int}
   {:name :c2spd :type :int}
   {:name :flags :type :int}])

;; One step of the program a scan produces.
(layout/defstruct program-layout
  [{:name :order :type :int}
   {:name :row :type :int}
   {:name :next :type :int}
   {:name :restart :type :int}])

;; One packed track event, in `omkamra.xmp.module/event-fields` order.
(layout/defstruct event-layout
  [{:name :note :type :int}
   {:name :ins :type :int}
   {:name :vol :type :int}
   {:name :fxt :type :int}
   {:name :fxp :type :int}
   {:name :f2t :type :int}
   {:name :f2p :type :int}
   {:name :flag :type :int}])

;; ---------------------------------------------------------------------------
;; The kernel's own records (`§3.11`)
;; ---------------------------------------------------------------------------

;; The kernel's `player` and `voices` records, moved here so a helper can name
;; one as a `:struct` parameter (`§3.2`). The field vectors are the kernel's
;; own, comments and all; the kernel's `:state` now references these shapes,
;; and the layout a helper sees is the layout the entry declares.

(layout/defstruct player-state
  [{:name started :type :int :init 0}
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
   {:name time-ms :type :float :init 0.0}])

(layout/defstruct lfo-state
  "One low-frequency oscillator (`libxmp`'s `struct lfo`): the phase that walks
  the waveform table, the rate it walks at, the depth the table value is scaled
  by, the waveform, and the parameter a later zero recalls.

  A voice's `vib`, `trem`, `panb` and `insvib` are four of these, so one helper
  reads or advances any of them by taking the nested record directly (`§3.11`
  step 5). `panb` and `insvib` never use `memory`; the shared shape costs each of
  them one int per voice and buys one LFO helper instead of four."
  [{:name phase :type :int :init 0}
   {:name rate :type :int :init 0}
   {:name depth :type :int :init 0}
   {:name type :type :int :init 0}
   {:name memory :type :int :init 0}])

(layout/defstruct voice-state
  [{:name active :type :int :init 0}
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
                     ;; the period, tremolo the volume, and each is a nested
                     ;; `lfo-state` — `libxmp`'s `struct lfo`, plus the memory a
                     ;; zero parameter recalls.
   {:name vib :struct lfo-state}
   {:name trem :struct lfo-state}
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
                     ;; The panbrello (P13b4) is the third oscillator; its
                     ;; memory is unused but it shares the `lfo-state` shape.
   {:name panb :struct lfo-state}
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
                     ;; the depth up after a note starts. The sweep is not part
                     ;; of the oscillator, so it stays a field of the voice.
   {:name insvib :struct lfo-state}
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
   {:name discharge-right :type :float :init 0.0}])

(defn fields
  "A layout's field names in order, from the `omkamra.dsp.layout` shape.

  The packer's public `*fields` vectors (`pack/header-fields`, …) are these, so
  a host that walks a region by name and the kernel that reads it by name are
  reading one shape."
  [struct]
  (mapv :name (:fields struct)))
