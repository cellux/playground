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
    {:state [{:name player :struct state/player-state}
             {:name voices :size 192 :struct state/voice-state}]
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
