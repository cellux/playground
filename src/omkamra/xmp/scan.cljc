(ns omkamra.xmp.scan
  "The pre-scanner: what a module does, and how long it takes.

  `libxmp/src/scan.c`, sequence 0 only — the pass `libxmp` makes before playback,
  which answers two questions at once: how long is this module, and where does it
  go next. The second answer is the interesting one here.

  **A scan is where a module's control flow is resolved, once.** A player would
  otherwise have to re-derive it as it plays, and `omkamra.dsp` kernels are
  compiled and cannot branch on a module's contents — so the loop and jump logic
  would have to be transcribed into the kernel's IR a second time, which is what
  `D21` was about. Instead this walks the module exactly as a player would,
  through `omkamra.xmp.flow`, the one implementation of those semantics, and
  records what it did as a *program*: a list of `[order row next restart]` steps, where
  `next` is the index of the step to play after this one. A player's whole
  sequencer is then `step = program[step]`, which is why a scanner exists at all
  in a design with no room for a second `libxmp`.

  Alongside the program it reports the plan's checkpoints: the total time, the
  point the module loops back to, and one entry per order with the time, tempo and
  starting row it is first reached at.

  What the program is, exactly: **the walk the scan took, closed into a cycle
  where the walk closed it**. A row reached twice becomes two steps, because
  where the same row goes next depends on how it was reached. Where the walk
  stopped, the last step points back at the step the module returned to — so a
  player following the program loops there forever, as `libxmp`'s player does,
  without re-reading a single effect to decide it.

  Three of `scan.c`'s answers are deliberately *not* a player's, and all three are
  reported rather than hidden:

  * the walk stops where `libxmp` stops *scanning*: on a row already visited
    outside a loop (that is the module's own loop), on an end marker, or on one of
    the three guards against a module that would otherwise hang the scan.
    `:stopped` says which. A guard is the one case where a player would have kept
    going — `libxmp`'s does — but a module that trips one is broken by any
    tracker's standards, which is why the guards exist.
  * an end marker ends the module's *sequence*, and the walk's loop point is where
    it came back to; `libxmp`'s player restarts the module instead. So the
    program's last step points where `next_order` would send it.
  * the times are the scan's. `scan.c` records the time an order *starts*;
    `libxmp`'s player reports the time a tick later. Seeking wants the former.

  It reads the packed module (`omkamra.xmp.pack`), as the kernel will, so that the
  scan and the player cannot disagree about what the bytes say."
  (:require [omkamra.xmp.flow :as flow]
            [omkamra.xmp.module :as module]
            [omkamra.xmp.pack :as pack]))

;; ---------------------------------------------------------------------------
;; The reference's constants
;; ---------------------------------------------------------------------------

(def refresh-rate
  "The replay rate `libxmp` scans at, its `PAL_RATE`: 1 / (50 Hz × 80 µs). A
  module's time is `time-factor × frames × refresh-rate / bpm` milliseconds."
  250.0)

(def time-factor
  "`libxmp`'s `DEFAULT_TIME_FACTOR`, which turns its frame unit into
  milliseconds."
  10.0)

(def min-bpm
  "`XMP_MIN_BPM`: below this a row's frame time is unbounded, so a tempo is
  clamped up to it."
  20)

(def row-limit
  "`scan.c`'s guard on rows scanned within one order, for a pattern that loops
  within itself."
  1024)

(def orders-limit
  "`scan.c`'s guard on orders looked at without finding a playable row."
  512)

(def scan-counter-limit
  "`scan.c` counts each visit to a row in a byte, and a count of 256 aborts the
  scan — a pattern loop that visits one row 256 times is not a pattern loop."
  256)

(def step-fields
  "A step of the program, in order: the order to play, the row to play, and the
  next step (-1 at the end), and the restart flag for that edge. Flat like the
  packed regions, and for the same reason — it is what a kernel indexes.

  This is the scanner's name for the layout `pack/program-fields` defines: the
  region belongs with every other region, and the scanner only has to write the
  fields in that order."
  pack/program-fields)

(def ^:private effects
  "The `FX_*` codes `scan.c` reads, named as `libxmp/src/effects.h` names them.
  An event a parser packed already holds these: `:fxt` is an `FX_*` code, not the
  byte the file stored."
  {:global-volume 0x10
   :gvol-slide 0x11
   :speed 0x0f
   :jump 0x0b
   :break 0x0d
   :extended 0x0e
   :s3m-speed 0xa3
   :s3m-bpm 0xab
   :it-bpm 0x87
   :it-row-delay 0x88
   :it-break 0x8e})

(def ^:private extended
  "The `EX_*` sub-effects of `FX_EXTENDED` that a scan reacts to."
  {:pattern-loop 0x06
   :pattern-delay 0x0e})

(def ^:private fxt-index (module/field-index module/event-fields :fxt))
(def ^:private fxp-index (module/field-index module/event-fields :fxp))
(def ^:private f2t-index (module/field-index module/event-fields :f2t))
(def ^:private f2p-index (module/field-index module/event-fields :f2p))

(defn- high [value] (bit-shift-right (long value) 4))
(defn- low [value] (bit-and (long value) 0x0f))

(defn- frame-time
  "A count of frames at `bpm`, in milliseconds: `libxmp`'s
  `time_factor × frames × rrate / bpm`, multiplied in that order."
  [frames bpm]
  (/ (* time-factor (double frames) refresh-rate) (double bpm)))

(defn duration-frames
  "A scan's duration in frames at `rate` — the one piece of the arithmetic the
  scan cannot do itself, because a module has no sample rate."
  [result rate]
  (long (Math/floor (* (double (:duration-ms result)) (/ (double rate) 1000.0)))))

;; ---------------------------------------------------------------------------
;; Reading the packed module
;; ---------------------------------------------------------------------------

(defn- context
  "Everything the scan reads, resolved once and named once."
  [packed]
  (let [header (pack/header packed)
        order-length (long (:order-length header))
        quirks (module/unbit-mask module/quirks (:quirks header))
        pattern-count (long (:pattern-count header))]
    {:packed packed
     :header header
     :order-length order-length
     :orders (mapv (fn [index] (long (pack/order packed index))) (range order-length))
     :pattern-count pattern-count
     :channels (long (:channels header))
     :restart (long (:restart header))
     :gvol-base (long (:global-volume-base header))
     :flow-mode (module/unbit-mask module/flow-modes (:flow-mode header))
     :quirks quirks
     :event-type (nth module/event-types (long (:read-event-type header)))
     :has-marker? (contains? quirks :marker)
     ;; A pattern's row count is asked for once per order rather than per row.
     :rows-of (memoize (fn [pattern] (long (:rows (pack/pattern packed pattern)))))
     :effects-of (fn [pattern channel row]
                   (let [event (pack/event packed pattern channel row)]
                     [(nth event fxt-index) (nth event fxp-index)
                      (nth event f2t-index) (nth event f2p-index)]))}))

(defn- order-at
  [ctx index]
  (long (nth (:orders ctx) index 0)))

;; ---------------------------------------------------------------------------
;; The program being recorded
;; ---------------------------------------------------------------------------

(defn- visit
  "Record a visit to `(order, row)` — a step of the player's program — and point
  the previous step at it."
  [state order row]
  (let [index (count (:program state))
        state (if-let [previous (:previous-step state)]
                (assoc-in state [:program previous 2] index)
                state)]
    (-> state
        (update :program conj [order row -1 0])
        (assoc :previous-step index)
        (update :step-index
                (fn [index-of] (if (contains? index-of [order row])
                                 index-of
                                 (assoc index-of [order row] index)))))))

(defn- link-previous
  "Point the last recorded step at `target`: where a player goes when the walk
  stopped."
  [state target]
  (if-let [previous (:previous-step state)]
    (assoc-in state [:program previous 2] (long target))
    state))

;; ---------------------------------------------------------------------------
;; One event
;; ---------------------------------------------------------------------------
;;
;; `scan.c` applies a row's events channel by channel and effect by effect, and
;; the *order* is load-bearing: a speed change first converts every row counted so
;; far at the old speed into time, so a tempo effect later in the row starts
;; counting from zero. The functions below are in `scan.c`'s order, and each one
;; is written where the reference has it rather than where it would read best.

(defn- apply-global-volume
  "`FX_GLOBALVOL` sets the global volume, clamped to the module's base;
  `FX_GVOL_SLIDE` slides it, recalling a remembered parameter when it is zero."
  [ctx state f1 p1 f2 p2]
  (let [state (if (or (= f1 (:global-volume effects)) (= f2 (:global-volume effects)))
                (let [value (long (if (= f1 (:global-volume effects)) p1 p2))]
                  (assoc state :gvl (max 0 (min (:gvol-base ctx) value))))
                state)]
    (if-not (or (= f1 (:gvol-slide effects)) (= f2 (:gvol-slide effects)))
      state
      (let [parameter (long (if (= f1 (:gvol-slide effects)) p1 p2))
            quirks (:quirks ctx)]
        (loop [state state parameter parameter]
          (if (zero? parameter)
            (let [memory (long (:gvol-memory state))]
              (if (pos? memory) (recur state memory) state))
            (let [high (high parameter)
                  low (low parameter)
                  fine? (contains? quirks :fine-fx)
                  all? (contains? quirks :vol-in-all)
                  state (assoc state :gvol-memory parameter)
                  delta (cond
                          (and fine? (pos? high) (= 0xf low)) high
                          (and fine? (pos? low) (= 0xf high)) (- low)
                          :else (* (- high low)
                                   (if all? (long (:speed state)) (dec (long (:speed state))))))]
              (update state :gvl + delta))))))))

(defn- apply-speed
  "`FX_SPEED` in either slot. Both are read and **slot two first**: a module can
  carry the effect twice, and `libxmp` lets whichever it looks at last win."
  [ctx state f1 p1 f2 p2]
  (reduce (fn [state slot]
            (let [parameter (long (if (= slot 1) p1 p2))
                  effect (if (= slot 1) f1 f2)]
              (if (or (not= effect (:speed effects)) (zero? parameter))
                state
                ;; The rows counted so far are turned into frames *before* the
                ;; tempo changes, and then into time — in that order, because
                ;; the conversion needs the count the fold just produced.
                (let [state (update state :frame-count
                                    + (* (long (:row-count state)) (long (:speed state))))
                      state (assoc state :row-count 0)]
                  (if (or (contains? (:quirks ctx) :no-bpm)
                          (< parameter 0x20))
                    (assoc state :speed parameter)
                    (let [state (update state :time
                                        + (frame-time (:frame-count state) (:bpm state)))]
                      (assoc state :frame-count 0 :bpm parameter)))))))
          state
          [0 1]))

(defn- apply-s3m-tempo
  "Scream Tracker's separate speed and tempo effects, which do not carry
  ProTracker's low-parameter-means-speed ambiguity."
  [state f1 p1 f2 p2]
  (let [speed? (or (and (= f1 (:s3m-speed effects)) (pos? (long p1)))
                   (and (= f2 (:s3m-speed effects)) (pos? (long p2))))
        bpm? (or (and (= f1 (:s3m-bpm effects)) (pos? (long p1)))
                 (and (= f2 (:s3m-bpm effects)) (pos? (long p2))))
        state (if speed?
                (let [parameter (long (if (= f1 (:s3m-speed effects)) p1 p2))]
                  (-> state
                      (update :frame-count + (* (long (:row-count state))
                                                (long (:speed state))))
                      (assoc :row-count 0 :speed parameter)))
                state)]
    (if-not bpm?
      state
      (let [parameter (long (if (= f1 (:s3m-bpm effects)) p1 p2))]
        (if (< parameter min-bpm)
          state
          (let [state (update state :frame-count
                              + (* (long (:row-count state)) (long (:speed state))))
                state (assoc state :row-count 0)
                state (update state :time
                              + (frame-time (:frame-count state) (:bpm state)))]
            (assoc state :frame-count 0 :bpm parameter)))))))

(defn- apply-it-tempo
  "Impulse Tracker's tempo. Its slide forms (`Ax0`/`Ax1`) walk the bpm a step per
  tick, and a scan counts the time each step takes rather than the tempo it
  arrives at."
  [state f1 p1 f2 p2]
  (if-not (or (and (= f1 (:it-bpm effects)) (pos? (long p1)))
              (and (= f2 (:it-bpm effects)) (pos? (long p2))))
    state
    (let [parameter (long (if (= f1 (:it-bpm effects)) p1 p2))
          state (update state :frame-count
                        + (* (long (:row-count state)) (long (:speed state))))
          state (assoc state :row-count 0)
          state (update state :time + (frame-time (:frame-count state) (:bpm state)))
          state (assoc state :frame-count 0)
          speed (long (:speed state))
          start-bpm (long (:bpm state))
          start-time (double (:time state))
          ;; The slide has not finished when the row ends, so the row's own
          ;; duration is the sum of the ticks it took — and the row's *final*
          ;; tempo is the one the row is later charged at, so one such row is
          ;; taken back off here.
          walk (fn [step]
                 (loop [index 1
                        bpm start-bpm
                        time (+ start-time (frame-time 1 start-bpm))]
                   (if (< index speed)
                     (let [bpm (long (step bpm (low parameter)))]
                       (recur (inc index) bpm (+ time (frame-time 1 bpm))))
                     (assoc state :bpm bpm
                            :time (- time (frame-time speed bpm))))))]
      ;; `case` over int tests needs a primitive to test (the compiler says so
      ;; otherwise), and every branch below wants a long anyway.
      (case (long (high parameter))
        0 (walk (fn [bpm step] (max 0x20 (- (long bpm) (long step)))))
        1 (walk (fn [bpm step] (min 0xff (+ (long bpm) (long step)))))
        (assoc state :bpm parameter)))))

(defn- apply-it-row-delay
  "`FX_IT_ROWDELAY`: the row is played again, so its visit count grows and its
  extra frames are counted."
  [state f1 p1]
  (if (= f1 (:it-row-delay effects))
    (let [extra (low p1)]
      (-> state
          (update-in [:counts (:ord state) (:row state)]
                     (fn [count] (min 255 (+ (long count) extra))))
          (update :frame-count + (* extra (long (:speed state))))))
    state))

(defn- apply-position
  "The two breaks and the jump. Impulse Tracker's `Dxx` is hexadecimal, which is
  why it is a different effect from ProTracker's decimal one."
  [ctx state f1 p1 f2 p2]
  (let [flow-mode (:flow-mode ctx)
        state (if (or (= f1 (:it-break effects)) (= f2 (:it-break effects)))
                (update state :flow flow/pattern-break flow-mode
                        (long (if (= f1 (:it-break effects)) p1 p2)))
                state)
        state (if (or (= f1 (:jump effects)) (= f2 (:jump effects)))
                (let [state (update state :flow flow/pattern-jump flow-mode
                                    (long (if (= f1 (:jump effects)) p1 p2)))]
                  ;; `scan.c` clears this here, or OpenMPT's
                  ;; `PatLoop-Various.xm` hangs.
                  (if (pos? (long (:pbreak (:flow state))))
                    (assoc state :inside-loop false)
                    state))
                state)]
    (if (or (= f1 (:break effects)) (= f2 (:break effects)))
      (let [parameter (long (if (= f1 (:break effects)) p1 p2))
            parameter (+ (* 10 (high parameter)) (low parameter))]
        (update state :flow flow/pattern-break flow-mode parameter))
      state)))

(defn- apply-extended
  "`EEx` pattern delay and `E6x` pattern loop. A pattern delay adds whole rows of
  frames, and a Scream Tracker file keeps the *first* one in a row where others
  take the last."
  [ctx state channel row f1 p1 f2 p2]
  (if-not (or (= f1 (:extended effects)) (= f2 (:extended effects)))
    state
    (let [parameter (long (if (= f1 (:extended effects)) p1 p2))
          state (if (and (= (high parameter) (:pattern-delay extended))
                         (or (not= :st3 (:event-type ctx))
                             (zero? (long (:pdelay state)))))
                  (assoc state :pdelay (low parameter))
                  state)]
      (if-not (= (high parameter) (:pattern-loop extended))
        state
        (let [looped (update state :flow flow/pattern-loop (:flow-mode ctx)
                             (:quirks ctx) channel row (low parameter))]
          (cond
            (and (pos? (low parameter)) (neg? (long (:loop-dest (:flow looped)))))
            (assoc looped :inside-loop false)

            (zero? (low parameter))
            (assoc looped :inside-loop true)

            :else looped))))))

(defn- apply-event
  "One channel's event, in `scan.c`'s order. An event with no effect in either
  slot is skipped whole."
  [ctx state channel row f1 p1 f2 p2]
  (if (and (zero? (long f1)) (zero? (long f2)))
    state
    (let [state (apply-global-volume ctx state f1 p1 f2 p2)
          state (apply-speed ctx state f1 p1 f2 p2)
          state (apply-s3m-tempo state f1 p1 f2 p2)
          state (apply-it-tempo state f1 p1 f2 p2)
          state (apply-it-row-delay state f1 p1)
          state (apply-position ctx state f1 p1 f2 p2)
          state (apply-extended ctx state channel row f1 p1 f2 p2)]
      state)))

;; ---------------------------------------------------------------------------
;; The scan
;; ---------------------------------------------------------------------------

(defn- initial-state
  [ctx]
  (let [header (:header ctx)]
    {:ord -1
     :pat 0
     :row 0
     :last-row 0
     :pdelay 0
     :inside-loop false
     :gvl (long (:global-volume header))
     :bpm (long (:initial-bpm header))
     :speed (long (:initial-speed header))
     :row-count 0
     :row-count-total 0
     :frame-count 0
     :time 0.0
     :gvol-memory 0
     :flow (flow/new-state (:channels ctx))
     ;; One visit counter per (order, row), sized as `scan.c` sizes them: a
     ;; pattern's rows for a real pattern, one cell for a marker.
     :counts (mapv (fn [pattern]
                     (vec (repeat (if (< pattern (:pattern-count ctx))
                                    (max 1 (long ((:rows-of ctx) pattern)))
                                    1)
                                  0)))
                   (:orders ctx))
     :info (vec (repeat (:order-length ctx) nil))
     :orders-since-last-valid 0
     :any-valid false
     :program []
     :step-index {}
     :previous-step nil
     :stopped nil
     :outcome nil}))

(defn- scan-one-row
  "One iteration of `scan.c`'s inner `for` body, *including* the loop's own
  increment, so the caller only has to decide whether to go round again.
  `:outcome` is `:end` where the reference jumps to `end_module`, which skips the
  increment and leaves `:row` on the row it stopped at."
  [ctx state]
  (let [state (if (< (long (:bpm state)) min-bpm) (assoc state :bpm min-bpm) state)
        ord (long (:ord state))
        row (long (:row state))]
    (cond
      (> (long (:row-count-total state)) row-limit)
      (assoc state :outcome :end :stopped :row-limit)

      (and (zero? (long (:loop-active-num (:flow state))))
           (pos? (long (get-in state [:counts ord row]))))
      (-> state
          (update :row-count dec)
          (assoc :outcome :end :stopped :loop :loop-at [ord row]))

      :else
      (let [state (-> state
                      (update-in [:counts ord row]
                                 (fn [count] (mod (inc (long count)) scan-counter-limit)))
                      (assoc :orders-since-last-valid 0 :any-valid true))]
        (if (zero? (long (get-in state [:counts ord row])))
          (assoc state :outcome :end :stopped :visits)
          (let [state (visit (assoc state :pdelay 0) ord row)
                state (reduce (fn [state channel]
                                (let [[f1 p1 f2 p2] ((:effects-of ctx) (:pat state)
                                                                       channel row)]
                                  (apply-event ctx state channel row f1 p1 f2 p2)))
                              state (range (:channels ctx)))
                state (if (pos? (long (:pdelay state)))
                        (update state :frame-count
                                + (* (long (:pdelay state)) (long (:speed state))))
                        state)
                state (update state :flow assoc :loop-param -1)
                state (let [destination (long (:loop-dest (:flow state)))]
                        (if (neg? destination)
                          state
                          (-> state
                              (assoc :row (dec destination))
                              (update :flow assoc :loop-dest -1))))
                state (if (pos? (long (:pbreak (:flow state))))
                        (-> state (update :flow assoc :pbreak 0) (assoc :last-row 0))
                        state)]
            (-> state
                (assoc :outcome :row)
                (update :row inc)
                (update :row-count inc)
                (update :row-count-total inc))))))))

(defn- scan-rows
  "The reference's inner `for` over one pattern's rows, and what it does before
  the next order: a break's row moves on when the row was also delayed, a jump
  becomes the next order, and the rows at the current speed become frames."
  [ctx state]
  (loop [state state]
    (cond
      (= :end (:outcome state)) state

      (>= (long (:row state)) (long (:last-row state)))
      (let [state (if (and (pos? (long (:jumpline (:flow state))))
                           (pos? (long (:pdelay state))))
                    (update state :flow update :jumpline inc)
                    state)
            state (let [jump (long (:jump (:flow state)))]
                    (if (neg? jump)
                      state
                      (-> state
                          (assoc :ord (dec jump))
                          (update :flow assoc :jump -1))))
            state (update state :frame-count
                          + (* (long (:row-count state)) (long (:speed state))))]
        (-> state
            (assoc :row-count-total 0 :row-count 0 :outcome :advance)))

      :else
      (recur (scan-one-row ctx (assoc state :outcome :row))))))

(defn- scan-order
  "The head of `scan.c`'s `while (42)`: take the next order, decide which pattern
  it names, and prepare the flow for it. `:outcome` is `:rows` (scan this
  pattern), `:skip` (this order names no pattern, so go round again) or `:stop`."
  [ctx state]
  (if (> (long (:orders-since-last-valid state)) orders-limit)
    (assoc state :outcome :stop :stopped :order-limit)
    (let [state (-> state
                    (update :orders-since-last-valid inc)
                    (update :ord inc))
          wrapped? (>= (long (:ord state)) (:order-length ctx))
          ;; A Bxx back to the current order and falling off the end of
          ;; the order list can have identical destinations. Only the latter
          ;; resets the clock. Record the distinction on the outgoing edge.
          state (if (and wrapped? (:previous-step state))
                  (assoc-in state [:program (:previous-step state) 3] 1)
                  state)
          state (if wrapped?
                  (let [restart (:restart ctx)]
                    (if (or (>= restart (:order-length ctx))
                            (>= (order-at ctx restart) (:pattern-count ctx)))
                      (assoc state :ord 0)
                      (assoc state :ord restart)))
                  state)
          ord (long (:ord state))
          pattern (order-at ctx ord)]
      (if (and wrapped? (:has-marker? ctx) (= pattern module/order-end))
        (assoc state :outcome :stop :stopped :end-marker)
        (if (>= pattern (:pattern-count ctx))
          ;; A skip marker, or a pattern the file does not have: round again. An
          ;; end marker is made to look like the end of the table first, so that
          ;; the wrap below can send it where a player's restart would.
          (if (and (:has-marker? ctx) (= pattern module/order-end))
            (assoc state :ord (:order-length ctx) :outcome :skip)
            (assoc state :outcome :skip))
          (let [rows (long ((:rows-of ctx) pattern))
                state (assoc state :pat pattern)
                state (if (>= (long (:jumpline (:flow state))) rows)
                        (update state :flow assoc :jumpline 0)
                        state)
                state (update state :flow flow/reset-pattern-loops (:flow-mode ctx))
                row (long (:jumpline (:flow state)))]
            (if (and (zero? (long (:loop-active-num (:flow state))))
                     (pos? (long (get-in state [:counts ord row]))))
              (assoc state :outcome :stop :stopped :loop :loop-at [ord row])
              (let [state (if (nil? (nth (:info state) ord))
                            (update state :info assoc ord
                                    {:time-ms (+ (double (:time state))
                                                 (frame-time (:frame-count state)
                                                             (:bpm state)))
                                     :gvl (long (:gvl state))
                                     :bpm (long (:bpm state))
                                     :speed (long (:speed state))
                                     :start-row row})
                            state)]
                (-> state
                    (assoc :last-row rows :row row :outcome :rows)
                    (update :flow assoc :jumpline 0))))))))))

(defn- end-scan
  "`scan.c`'s `end_module`: where the walk stopped, and how long the pass was.

  `:start-time` is not modelled because the sequence's entry point is 0 and the
  reference only subtracts it for an order *later* than the entry point, which
  can never happen for sequence 0."
  [ctx state]
  (if-not (:any-valid state)
    (assoc state :duration-ms 0.0 :stopped :no-content)
    (let [pattern (order-at ctx (:ord state))
          row (long (:row state))
          row (if (or (>= pattern (:pattern-count ctx))
                      (>= row (long ((:rows-of ctx) pattern))))
                0
                row)
          state (assoc state :row row)
          frames (+ (long (:frame-count state))
                    (* (long (:row-count state)) (long (:speed state))))]
      (assoc state :duration-ms (+ (double (:time state))
                                   (frame-time frames (:bpm state)))))))

(defn- scan-state->result
  [state]
  (let [duration (double (:duration-ms state))
        [order row] (:loop-at state)]
    {:duration-ms duration
     :stopped (:stopped state)
     :loop (when (= :loop (:stopped state))
             {:order order :row row :time-ms duration})
     :orders (:info state)
     :program (:program state)}))

(defn- conclude
  "Where the walk stopped, linked to where a player would go from there.

  A module's own loop is the step it returned to. An end marker is the end of
  the sequence, which `libxmp`'s player answers by restarting the module at its
  entry point — the walk's first step, order 0. A scan that gave up on a broken
  module leaves the program ending where it did."
  [ctx state]
  (let [state (end-scan ctx state)
        target (case (:stopped state)
                 :loop (get (:step-index state) (:loop-at state) -1)
                 :end-marker (if (pos? (count (:program state))) 0 -1)
                 -1)]
    (scan-state->result (link-previous state target))))

(defn scan
  "Scan `packed` — a module from `omkamra.xmp.pack` — as `libxmp` scans sequence 0
  before playback.

  Returns `{:duration-ms :stopped :loop :orders :program}`:

  * `:duration-ms` — one pass, as a double. `libxmp`'s own API truncates this to
    an integer millisecond, so a comparison against `xmp` rounds down.
  * `:stopped` — `:loop` (the walk came back to a row it had played, which is the
    module's own loop), `:end-marker`, `:no-content` (no order ever named a
    playable pattern, so the duration is 0 and there is nothing to seek), or one
    of the guards `:row-limit`, `:order-limit`, `:visits`.
  * `:loop` — `{:order :row :time-ms}` when `:stopped` is `:loop`, else nil. Its
    time is the duration, the loop being where the pass ended.
  * `:orders` — one entry per order, `nil` until it is reached and then
    `{:time-ms :bpm :speed :gvl :start-row}` from its *first* visit, as `libxmp`
    records them. Orders a module never reaches stay nil, which is what a seek
    bar needs to know.
  * `:program` — the steps to play, `step-fields` per step. Follow `:next` from
    step 0; a step's `:next` of -1 ends it."
  [packed]
  (let [ctx (context packed)
        state (initial-state ctx)]
    (if (zero? (:order-length ctx))
      (scan-state->result (assoc state :duration-ms 0.0 :stopped :no-content))
      (loop [state state]
        (let [state (scan-order ctx state)]
          (case (:outcome state)
            :skip (recur (assoc state :outcome nil))
            :stop (conclude ctx state)
            :rows (let [state (scan-rows ctx state)]
                    (if (= :end (:outcome state))
                      (conclude ctx state)
                      (recur (assoc state :outcome nil))))))))))
