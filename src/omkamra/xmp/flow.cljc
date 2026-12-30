(ns omkamra.xmp.flow
  "Pattern flow: where a pattern loop returns to, and whether a jump or a break
  on the same row still happens after one.

  This is `libxmp/src/flow.c` — the four functions `scan.c` borrows so that a
  duration is the sum of where the loops actually *went* rather than of where the
  patterns sit. It is a small state machine, but not a simple one: the same `E6x`
  means something different in every file, because `libxmp`'s flow-mode bits are
  per-loader choices and this is where they are read (`module/flow-modes` records
  which file gets which, and `D20` says why the loader has to decide it).

  Two of those differences are worth naming, because they are the reason this is
  a namespace rather than three lines in the scanner: Scream Tracker's loops
  share one target and one count across every channel where ProTracker's are
  per-channel, and a loop jump *modifies* a break or a jump on the same row in
  most files — cancelling it, delaying it, or overwriting its destination row.

  **The engine needs these semantics again, in another language.** The player is
  a compiled `omkamra.dsp` kernel (the plan puts the sequencer itself in the IR),
  so it cannot call this: P13 will transcribe the same 140 lines into the kernel,
  and the two have to agree about what a file does. What keeps them honest is
  that this one is differentially tested against `flow.c` itself — the handlers
  are self-contained enough to compile and drive directly, which
  `flow-differs-from-libxmp-only-where-the-reference-says-so` does, over every
  preset and a few thousand random operation sequences.

  Deliberately not ported: `libxmp_process_line_jump`. It is reached only by
  `FX_LINE_JUMP` (`0xba`), which the Archimedes and Digital Symphony loaders
  emit and none of MOD, S3M, XM or IT does, so the scanner would never call it.

  Every function takes the module's `flow-mode` and `quirks` sets rather than
  reaching for a module, and returns a new state, so the scanner can carry one
  through its traversal — and a test can drive one without a file.")

(defn new-state
  "A flow state for `channels` channels, as `libxmp_reset_flow` leaves one: no
  jump or break pending, no loop target, and every channel's loop count at zero.

  Note that a channel's loop *target* starts at 0, not at \"unset\" — that is
  what `libxmp` does, and it is why an `E6x` loop with no preceding `E60` returns
  to the pattern's first row in the formats whose target is per-channel."
  [channels]
  (let [channels (max 1 (int channels))]
    {:jump -1
     :pbreak 0
     :jumpline 0
     :loop-dest -1
     :loop-param -1
     :loop-start -1
     :loop-count 0
     :loop-active-num 0
     :loops (vec (repeat channels {:start 0 :count 0}))}))

(defn- loop-target
  "The loop target this flow mode uses, which is one field per module for Scream
  Tracker and the old Impulse Trackers and one per channel otherwise. `libxmp`
  takes a pointer to whichever; this is the same choice by name."
  [state flow-mode channel]
  (if (contains? flow-mode :loop-global-target)
    (:loop-start state)
    (get-in state [:loops channel :start])))

(defn- with-loop-target
  [state flow-mode channel value]
  (if (contains? flow-mode :loop-global-target)
    (assoc state :loop-start value)
    (assoc-in state [:loops channel :start] value)))

(defn- loop-count
  [state flow-mode channel]
  (if (contains? flow-mode :loop-global-count)
    (:loop-count state)
    (get-in state [:loops channel :count])))

(defn- with-loop-count
  [state flow-mode channel value]
  (if (contains? flow-mode :loop-global-count)
    (assoc state :loop-count value)
    (assoc-in state [:loops channel :count] value)))

(defn- looped
  "What both looping branches end with: the loop jump alters a jump or a break
  already on this row the way this *file's* tracker does.

  A file whose loops share a target with its breaks overwrites the break's row
  with the loop's; Scream Tracker and Impulse Tracker block a break or a jump
  that came earlier in the row, under conditions that differ between them — ST3
  blocks only a jump, IT blocks a break only when no jump is pending.

  None of that happens unless a break or a jump is actually pending, which is
  what makes a loop jump a no-op in an otherwise empty row."
  [state flow-mode]
  (if-not (pos? (long (:pbreak state)))
    state
    (cond-> state
      (contains? flow-mode :loop-shared-break)
      (assoc :jumpline (long (:loop-dest state)))

      (and (contains? flow-mode :loop-unset-break) (neg? (long (:jump state))))
      (assoc :pbreak 0)

      (and (contains? flow-mode :loop-unset-jump) (not (neg? (long (:jump state)))))
      (assoc :pbreak 0 :jump -1))))

(defn pattern-loop
  "An `E6x` pattern loop at `row` on `channel`, with the effect's parameter.

  A parameter of zero sets the loop target to this row; a nonzero one runs the
  loop, and the branch it takes depends on whether this channel (or the whole
  module) already has a target and a count. Returns the new state.

  `quirks` matters too: FastTracker's bug-compatible writers set the row to jump
  to from `E60` itself rather than at the end of the row."
  [state flow-mode quirks channel row param]
  (let [param (long param)
        row (long row)
        channel (int channel)]
    (if (and (contains? flow-mode :loop-first-effect)
             (not (neg? (long (:loop-param state)))))
      state
      (let [state (assoc state :loop-param param)]
        (if (zero? param)
          (if (and (contains? flow-mode :loop-ignore-target)
                   (>= (long (loop-count state flow-mode channel)) 1))
            state
            (cond-> (with-loop-target state flow-mode channel row)
              (contains? quirks :ft2-bugs) (assoc :jumpline row)))
          (let [state (if (neg? (long (loop-target state flow-mode channel)))
                        (with-loop-target state flow-mode channel
                          (if (contains? flow-mode :loop-init-samerow)
                            row
                            0))
                        state)
                start (long (loop-target state flow-mode channel))
                count (long (loop-count state flow-mode channel))]
            (cond
              ;; A loop in progress: either it repeats, or it just finished.
              (pos? count)
              (let [remaining (dec count)
                    state (with-loop-count state flow-mode channel remaining)]
                (if (pos? remaining)
                  (looped (assoc state :loop-dest start) flow-mode)
                  (cond-> (update state :loop-active-num dec)
                    ;; Scream Tracker and Impulse Tracker 2.10+ leave the target
                    ;; past the `E6x` they ended on, so a later bare `E6x`
                    ;; continues from there instead of looping the old range.
                    (contains? flow-mode :loop-end-advances)
                    (with-loop-target flow-mode channel (inc row))

                    ;; Liquid Tracker's loop end cancels the row's other jumps.
                    (contains? flow-mode :loop-end-cancels)
                    (assoc :loop-dest -1))))

              ;; No count yet: this starts the loop — unless the file is one
              ;; where only one channel may loop at a time.
              (and (contains? flow-mode :loop-one-at-a-time)
                   (some (fn [[index loop]]
                           (and (not= index channel) (pos? (long (:count loop)))))
                         (map-indexed vector (:loops state))))
              state

              :else
              (-> (with-loop-count state flow-mode channel param)
                  (assoc :loop-dest start)
                  (update :loop-active-num inc)
                  (looped flow-mode)))))))))

(defn pattern-jump
  "A `Bxx` position jump to order `param`. Records the jump rather than taking
  it: the caller decides when a position change happens.

  Some files ignore a jump that follows a loop jump on the same row, and some
  reset the row a pending break will land on — which is what the flow-mode bits
  `:loop-delay-jump` and `:jump-no-row-set` are."
  [state flow-mode param]
  (if (and (contains? flow-mode :loop-delay-jump)
           (not (neg? (long (:loop-dest state)))))
    state
    (cond-> (assoc state :pbreak 1 :jump (long param))
      (not (contains? flow-mode :jump-no-row-set)) (assoc :jumpline 0))))

(defn pattern-break
  "A `Dxx` pattern break to row `param`: the pattern ends here and the next order
  starts at that row. Some files ignore one that follows a loop jump, which is
  the flow-mode bit `:loop-delay-break`."
  [state flow-mode param]
  (if (and (contains? flow-mode :loop-delay-break)
           (not (neg? (long (:loop-dest state)))))
    state
    (assoc state :pbreak 1 :jumpline (long param))))

(defn end-row
  "The flow transitions at the end of a scanned row.

  The row's loop parameter is forgotten, so that `:loop-first-effect` files can
  start a new loop on the next row, and the two pending effects are cleared —
  and *reported*, because which row comes next is the caller's business
  (`scan.c` writes `row = f.loop_dest - 1` and `last_row = 0` where this
  returns).

  Returns `{:state … :loop-dest … :break? …}`. A non-nil `:loop-dest` is the
  pattern row to resume at instead of the next one; `:break?` means the pattern's
  rows end here."
  [state]
  (let [dest (long (:loop-dest state))]
    {:state (assoc state :loop-param -1 :loop-dest -1 :pbreak 0)
     :loop-dest (when-not (neg? dest) dest)
     :break? (pos? (long (:pbreak state)))}))

(defn reset-pattern-loops
  "What a pattern change does to the flow: for the files whose flow mode says so
  — Scream Tracker's and Imago Orpheus's — the loop target and count go back to
  nothing, and every channel's start and count are cleared.

  Note what it does *not* clear: `:loop-active-num` counts loops that are still
  running, and no version of `libxmp` resets it here."
  [state flow-mode]
  (if (contains? flow-mode :loop-pattern-reset)
    (-> state
        (assoc :loop-start -1 :loop-count 0)
        (assoc :loops (mapv (fn [loop] (assoc loop :start 0 :count 0))
                            (:loops state))))
    state))
