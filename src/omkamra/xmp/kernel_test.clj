(ns omkamra.xmp.kernel-test
  "The kernel, played through the `:jvm` target.

  Which target is not this file's subject. Backend parity is `omkamra.dsp`'s
  contract — its own gate compiles every definition for every backend and
  compares them — so a *user* of `omkamra.dsp`, which this is, may test the thing
  it built on any backend and take the rest on trust. The compiled target runs
  the same IR three orders of magnitude faster, and that is the difference
  between a suite that is run and one that is skipped.

  What this checks is P13a's gate — *correct order/row progression* and finite,
  non-silent audio — and it checks the progression against the scanner, which is
  the other half of the same claim: `scan` says which rows a player visits and
  how long each is, and the kernel must visit those rows for those lengths.

  **The fixture is short anyway.** Reading a kernel's own state needs a compiled
  instance per fixture, and the walk is compared tick by tick; a fixture of a
  few hundred rows is enough to walk, both channels to hear, and there is one
  playback (below) shared by every test."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.dsp :as dsp]
            [omkamra.xmp.kernel :as kernel]
            [omkamra.xmp.formats.mod :as mod]
            [omkamra.xmp.formats.it :as it]
            [omkamra.xmp.formats.s3m :as s3m]
            [omkamra.xmp.formats.xm :as xm]
            [omkamra.xmp.module :as module]
            [omkamra.xmp.pack :as pack]
            [omkamra.xmp.scan :as scan]
            [omkamra.xmp.tests.instance :as instance]
            [omkamra.xmp.tests.fixtures :as fx]))

(def ^:private sample-rate 48000.0)

;; ---------------------------------------------------------------------------
;; A playable fixture
;; ---------------------------------------------------------------------------

(defn- ramp-sample
  "One sample's bytes: a ramp, so that neighbouring frames differ — which is
  what makes a position visible in the output and a waveform audible."
  [frames]
  (vec (mapcat (fn [index] [(mod (* index 7) 121) 0]) (range frames))))

(defn- empty-rows [] (vec (repeat 64 [])))
(defn- with-row [rows row cells] (assoc rows row cells))

(def ^:private fixture
  "One order, one pattern, four channels: two notes on the first row and two
  more every eight rows, over one looping sample. Speed 1 and tempo 250 on that
  first row keep the whole module half a second long."
  (fx/mod-file {:magic "M.K." :orders [0] :len 1 :restart 0x7f
                :patterns [(-> (empty-rows)
                               (with-row 0 [{:period 856 :ins 1 :fxt 0x0f :fxp 0x01}
                                            {:channel 1 :period 762 :ins 1
                                             :fxt 0x0f :fxp 0xfa}])
                               (with-row 8 [{:period 762 :ins 1}
                                            {:channel 2 :period 428 :ins 1}])
                               (with-row 16 [{:period 428 :ins 1}
                                             {:channel 3 :period 320 :ins 1}])
                               (with-row 24 [{:period 508 :ins 1}
                                             {:channel 1 :period 320 :ins 1}]))]
                :samples [{:name "ramp" :data (ramp-sample 40) :volume 64
                           :loop-start 0 :loop-size 20}]}))

(defn- install!
  "Give a shared kernel instance this module's data and a clean start.

  The instance comes from `omkamra.xmp.tests.instance` and is reused across
  fixtures, so the start has to be explicit: upload only the regions the ABI
  declares (the packed set carries a couple no kernel reads, and the JVM
  backend's data ABI refuses a region it has no slot for), then `initialize!` so
  `sequencer/begin!` reads the new header rather than the last module's."
  [artifact packed]
  (let [declared (set (map :name (:data (:abi artifact))))]
    (doseq [[name region] (:regions packed)
            :when (contains? declared name)]
      (dsp/set-data! artifact name region))
    (dsp/initialize! artifact)))

(defn- play
  "Play the fixture's whole scan, in blocks, and report what happened.

  A block-mode body writes the frames of *its own* buffer — 0 to `frames - 1`,
  the host's block — so each call gets one, and the frames are copied into the
  running output. One frame at a time, because two readings want that
  resolution: the walk is the distinct `[order row]` pairs the telemetry
  reported, so a row has to change for a step to be recorded, and the clock is
  only meaningful *between* the pass and the wrap the walk then takes.

  The module is one order long and a MOD has no end marker, so the walk comes
  round to its first step: the loop stops there rather than running forever.
  `:end-of-pass` is the last reading taken while the walk was still inside the
  program — the end of the module as played once — where `:telemetry` is the
  first reading *after* it wrapped, which is a different clock (see D47)."
  ([] (play {}))
  ([{:keys [module]}]
   (let [parsed (pack/pack (or module (mod/parse fixture)))
         scan (scan/scan parsed)
         packed (pack/with-scan parsed scan)
         artifact (instance/kernel :jvm)
         _ (install! artifact packed)
         steps (count (:program scan))
         block 1
         ;; As many frames as the scan says the module lasts, plus a block.
         total (+ block (long (Math/ceil (/ (* (double (:duration-ms scan)) sample-rate)
                                            1000.0))))
         left (float-array total)
         right (float-array total)
         block-left (float-array block)
         block-right (float-array block)
         block-output (into-array [block-left block-right])
         walk (atom [])
         seen (atom nil)
         inside (atom nil)]
     (loop [frame 0
            telemetry nil]
       (if (or (<= total frame)
               (= 0 (long (:playing telemetry 1)))
               (< steps (count @walk)))
         {:scan scan
          :walk @walk
          :telemetry telemetry
          :end-of-pass @inside
          :frames frame
          :left left
          :right right}
         (do
           (dsp/process! artifact {:output block-output :frames block
                                   :sample-rate sample-rate :controls []})
           (dotimes [index block]
             (aset left (+ frame index) (aget block-left index))
             (aset right (+ frame index) (aget block-right index)))
           (let [{:keys [order row] :as slots} (dsp/read-exported artifact)
                 position [(long order) (long row)]]
             (when (not= position @seen)
               (swap! walk conj position))
             (reset! seen position)
             (when (<= (count @walk) steps)
               (reset! inside slots))
             (recur (+ frame block) slots))))))))

(def ^:private played
  "One playback, shared by every test here: the interpreter is slow enough that
  three of them would be three times the wait for the same evidence."
  (delay (play {})))

;; ---------------------------------------------------------------------------
;; The gate
;; ---------------------------------------------------------------------------

(defn- definition-label
  "The name to report a compiled definition by, whether it is a Var or an
  anonymous descriptor."
  [definition]
  (if (var? definition)
    (:name (meta definition))
    (:name definition)))

(defn- compile-every-target
  "Compile both kernel variants for every backend, in parallel.

  The eight compilations are independent and dominate this suite's wall clock:
  measured here they are ~6–9 s each, ~59 s one at a time and ~18 s together on
  eight cores. `dsp/compile` is a pure pipeline over a descriptor — its one
  shared piece, the generated-name counter, is bound per lowering
  (`omkamra.dsp.names`) — so the artifacts are identical whether they run one at
  a time or at once.

  Only the compile runs off-thread: `clojure.test`'s report counters are
  thread-local, so an `is` on a `pmap` worker would be counted nowhere. A compile
  that throws is returned as the throwable rather than propagated, so every
  target is still reported."
  []
  (->> (for [target [:interpreter :jvm :js :wasm]
             definition [#'kernel/kernel #'kernel/kernel-faithful]]
         [target definition])
       (pmap (fn [[target definition]]
               (try [target definition (dsp/compile definition {:target target :entry :process})]
                    (catch Throwable error [target definition error]))))
       doall))

(deftest the-kernel-compiles-for-every-target
  ;; The kernel's data regions are struct-typed (`§3.9`): every target lowers a
  ;; `data-field` to the same constant `:data-load`, so a read by field name is
  ;; not a JVM-only feature. Running the artifact on JavaScript/Wasm is the
  ;; player page's own check; that it is produced is this suite's.
  (doseq [[target definition artifact] (compile-every-target)]
    (is (and (some? artifact) (not (instance? Throwable artifact)))
        (str (name target) " compiled " (definition-label definition)
             (when (instance? Throwable artifact)
               (str " — " (ex-message artifact)))))))

(deftest the-kernel-walks-the-program-the-scan-wrote
  (let [{:keys [walk scan]} @played
        program (mapv (fn [[order row]] [(long order) (long row)]) (:program scan))
        steps (count program)]
    (is (seq walk) "the kernel visited something")
    (is (seq program) "and the scan wrote a program to visit")
    (is (= program (vec (take steps walk)))
        "every row the scan's program names, in that order, and no others")
    (testing "and then it comes round again, because a MOD has no end"
      (is (= (first program) (peek walk))
          "the step after the program's last is the program's first"))))

(deftest the-kernel-times-its-rows-the-way-the-scan-did
  ;; The scan's duration and the kernel's clock are the same arithmetic —
  ;; `2500 / bpm` milliseconds per tick, and a row is `speed` ticks — so a
  ;; module played to its end reports the scan's duration. This is what makes
  ;; the tick length, the row length and the tempo effect one implementation
  ;; rather than three that agree by accident, and the fixture's first row
  ;; changes both speed and tempo, so the two have to agree about *when* a
  ;; tempo change takes effect as well.
  (let [{:keys [scan end-of-pass]} @played]
    (is (pos? (long (:duration-ms scan))) "the fixture plays for a while")
    (is (< (Math/abs (- (double (:duration-ms scan))
                        (double (:time-ms end-of-pass))))
           0.5)
        (str "the kernel's clock reads " (:time-ms end-of-pass)
             " where the scan counts " (:duration-ms scan)))))

(deftest the-kernel-produces-finite-non-silent-audio
  (let [{:keys [left right frames]} @played
        energy (fn [buffer]
                 (loop [index 0 total 0.0]
                   (if (< index frames)
                     (recur (inc index)
                            (+ total (let [value (double (aget ^floats buffer index))]
                                       (* value value))))
                     (/ total (double frames)))))
        peak (fn [buffer]
               (loop [index 0 top 0.0]
                 (if (< index frames)
                   (recur (inc index)
                          (max top (Math/abs (double (aget ^floats buffer index)))))
                   top)))]
    (testing "both channels carry signal"
      (is (< 0.0 (energy left)) "the left channel is not silence")
      (is (< 0.0 (energy right)) "and neither is the right"))
    (testing "and nothing in it is out of range or a NaN"
      (is (<= (peak left) 1.0))
      (is (<= (peak right) 1.0))
      (is (every? (fn [index] (let [value (aget ^floats left index)]
                                (and (not (Double/isNaN value))
                                     (not (Double/isInfinite value)))))
                  (range 0 (min frames (long 8192))))
          "every sample read is a finite number"))))

;; ---------------------------------------------------------------------------
;; P13b: the effects a voice computes, tick by tick
;; ---------------------------------------------------------------------------

(def ^:private reference-effects
  "What `libxmp` reports for the fixture below, tick by tick: for channels 0 and
  1, `[period pos vol]` — the *final* period the mixer was given (×4096), the
  voice's position once the row had been read, and its volume, each as the
  reference publishes them.

  Captured with `.dev/xmp/ref/effectdump.c` at 4 kHz (the DIARY records the
  command and why the rate is the lowest one that starts a player). Two of the
  three numbers the kernel cannot reproduce bit for bit: `libxmp` rounds a linear
  bend to an integer where this kernel computes the bend exactly — a relative
  difference of about two parts per million — and a position drifts a sample
  where the pitch does. The test allows exactly that much, by name, and nothing
  else."
  [[[1753088 0 64] [3506176 0 64]]
   [[1753088 82 64] [3506176 41 64]]
   [[1753088 165 64] [3506176 82 64]]
   [[1753088 248 64] [3506176 124 64]]
   [[1753088 331 64] [3506176 165 64]]
   [[1474165 414 64] [3506176 207 64]]
   [[1170045 512 64] [3506176 248 64]]
   [[1753088 637 64] [3506176 290 64]]
   [[1753088 719 64] [3506176 331 64]]
   [[1720321 802 64] [3506176 372 64]]
   [[1687550 887 64] [3506176 414 64]]
   [[1654784 973 64] [3506176 455 64]]
   [[1654784 1061 64] [3506176 497 64]]
   [[1654784 1148 64] [3506176 538 64]]
   [[1654784 1236 64] [3506176 580 64]]
   [[1654784 1324 64] [3506176 621 64]]
   [[1638400 1412 64] [3506176 662 64]]
   [[1638400 1500 64] [3506176 704 64]]
   [[1638400 1589 64] [3506176 745 64]]
   [[1638400 78 64] [3506176 787 64]]
   [[1638400 166 64] [3506176 828 64]]
   [[1622017 255 64] [3497989 870 64]]
   [[1605631 345 64] [3489790 911 64]]
   [[1589245 435 64] [3481595 953 64]]
   [[1589245 527 64] [3481595 995 64]]
   [[1572864 618 64] [3481595 1036 64]]
   [[1556476 710 64] [3481595 1078 64]]
   [[1540099 804 64] [3481595 1120 64]]
   [[1540099 898 32] [3481595 1161 64]]
   [[1540099 992 32] [3481595 1203 64]]
   [[1540099 1087 32] [3481595 1245 64]]
   [[1540099 1181 32] [3481595 1287 64]]
   [[1540099 1275 32] [3481595 1328 64]]
   [[1540099 1370 32] [3481595 1370 64]]
   [[1564673 1464 32] [3481595 1412 64]]
   [[1585149 1557 32] [3485698 1454 64]]
   [[1540099 49 32] [3481595 1495 64]]
   [[1540099 143 32] [3481595 1537 64]]
   [[1540099 237 35] [3481595 1579 64]]
   [[1540099 332 38] [3481595 20 64]]
   [[1540099 426 32] [3481595 62 48]]
   [[1597442 520 32] [3481595 104 48]]
   [[1601535 611 32] [3481595 146 48]]
   [[1597442 702 32] [3481595 187 48]]
   [[1540099 793 32] [3481595 229 48]]
   [[1540099 887 32] [3481595 271 48]]
   [[1540099 981 32] [3481595 312 48]]
   [[1540099 1076 32] [3481595 354 48]]
   [[1540099 1170 32] [3481595 396 48]]
   [[1568767 1264 32] [3481595 438 48]]
   [[1568767 1357 32] [3481595 479 48]]
   [[1568767 1450 32] [3481595 521 48]]
   [[1540099 1542 32] [3481595 563 48]]
   [[1540099 37 32] [3481595 605 64]]
   [[1540099 131 32] [3481595 646 64]]
   [[1540099 225 32] [3481595 688 64]]
   [[1540099 320 32] [3481595 730 64]]
   [[1544191 414 32] [3481595 771 64]]
   [[1540099 508 32] [3481595 813 64]]
   [[1535997 602 32] [3481595 855 64]]
   [[1540099 697 32] [3481595 897 64]]
   [[1295064 791 32] [3481595 938 64]]
   [[1027892 903 32] [3481595 980 64]]
   [[1540099 1045 32] [3481595 1022 64]]
   [[1540099 1139 32] [3481595 1064 16]]
   [[1540099 1233 30] [3481595 1105 16]]
   [[1540099 1328 28] [3481595 1147 16]]
   [[1540099 1422 26] [3481595 1189 16]]
   [[1540099 1516 32] [3481595 1230 16]]
   [[1540099 11 32] [3481595 1272 18]]
   [[1540099 105 32] [3481595 1314 20]]
   [[1540099 199 32] [3481595 1356 22]]
   [[1540099 294 32] [3481595 1397 48]]
   [[1540099 388 32] [3481595 1439 48]]
   [[1540099 482 32] [3481595 1481 48]]
   [[1540099 577 32] [3481595 1523 48]]
   [[1540099 671 36] [3481595 1564 44]]
   [[1540099 765 36] [3481595 6 44]]
   [[1540099 860 36] [3481595 48 44]]
   [[1540099 954 36] [3481595 89 44]]
   [[1540099 1048 32] [3481595 131 32]]
   [[1540099 1143 32] [3481595 173 32]]
   [[1540099 1237 32] [3481595 215 32]]
   [[1540099 1331 32] [3481595 256 32]]
   [[1540099 1426 32] [3481595 298 32]]
   [[1540099 1520 32] [3481595 340 32]]
   [[1540099 14 32] [3481595 382 32]]
   [[1540099 109 32] [3481595 423 32]]
   [[1540099 203 32] [3481595 465 32]]
   [[1540099 297 32] [3481595 507 32]]
   [[1540099 392 32] [3481595 548 32]]
   [[1540099 486 32] [3481595 0 32]]
   [[2626664 0 64] [3481595 41 32]]
   [[2626664 55 64] [3481595 83 32]]
   [[2626664 110 64] [1753088 0 64]]
   [[2626664 165 0] [1753088 82 64]]
   [[2626664 221 0] [1753088 165 64]]
   [[2626664 276 2] [1744895 248 64]]
   [[2630756 331 4] [1736702 331 64]]
   [[2638949 387 6] [1728515 415 64]]
   [[2626664 442 6] [1728515 499 32]]
   [[2643048 497 8] [1728515 583 32]]
   [[2647143 552 10] [1728515 667 32]]
   [[2651243 607 12] [1728515 751 32]]])

(def ^:private effect-rows
  "Eight rows of effects over one looping sample, at speed 6 and tempo 250 — set
  on the first row, so the tempo a tick is measured at is the one that row chose.

  Each row is one thing: a porta up on one channel and a porta down on the other;
  the *same* porta again with a zero parameter, which no player ever sees because
  a MOD's loader drops a parameterless repeat as a `continue`; the `E1x`/`E2x`
  fine portamentos; a tone portamento to a new note — on one channel naming an
  instrument and on the other not, which is ProTracker's retrigger-current-
  instrument case; the same tone portamento with no note, whose target does not
  move; and `FX_VOLSET`. The rest are vibrato and tremolo, their memories and
  their waveforms (P13b2).

  The first row also carries an `EFx` — ProTracker's invert-loop effect — on a
  channel that plays no sample, where it can do nothing. It is there because it
  is what makes a MOD *provably* a ProTracker module to `libxmp`: `mod_load.c`
  reads the effect as a signature — its own words are *effect EFx and no
  out-of-range notes* — and otherwise takes a synthetic M.K. file whose unused
  samples
  have zero-length loops for a clone, playing it with none of the ProTracker
  quirks — the vibrato's first-tick behaviour first of all. A real ProTracker
  module always has one."
  (-> (vec (repeat 64 []))
      (assoc 0 [{:period 428 :ins 1 :fxt 0x0f :fxp 0x04}
                {:period 856 :ins 1 :fxt 0x0f :fxp 0xfa}
                {:fxt 0x0e :fxp 0xf1}])
      (assoc 1 [{:fxt 0x00 :fxp 0x37} {}])
      (assoc 2 [{:fxt 0x01 :fxp 0x08} {:fxt 0x02 :fxp 0x04}])
      (assoc 3 [{:fxt 0x01 :fxp 0x00} {:fxt 0x02 :fxp 0x00}])
      (assoc 4 [{:fxt 0x0e :fxp 0x14} {:fxt 0x0e :fxp 0x22}])
      (assoc 5 [{:period 214 :ins 1 :fxt 0x03 :fxp 0x04}
                {:period 214 :fxt 0x03 :fxp 0x02}])
      (assoc 6 [{:fxt 0x03 :fxp 0x04} {}])
      (assoc 7 [{:fxt 0x0c :fxp 0x20} {}])
      ;; Vibrato and tremolo (P13b2): each oscillator's depth and rate scaling,
      ;; its memory, and its waveform.
      (assoc 8 [{:fxt 0x04 :fxp 0x48} {:fxt 0x04 :fxp 0x14}])
      (assoc 9 [{:fxt 0x07 :fxp 0x24} {:fxt 0x07 :fxp 0x0f}])
      ;; A zero parameter recalls the memory — and only a row whose *previous*
      ;; row used another effect survives a MOD's loader, so channel 1 reads a
      ;; volume instead and recalls its tremolo memory a row later.
      (assoc 10 [{:fxt 0x04 :fxp 0x00} {:fxt 0x0c :fxp 0x30}])
      (assoc 11 [{:fxt 0x0e :fxp 0x42} {:fxt 0x07 :fxp 0x00}])
      (assoc 12 [{:fxt 0x04 :fxp 0x24} {:fxt 0x0e :fxp 0x71}])
      (assoc 13 [{:fxt 0x0e :fxp 0x40} {:fxt 0x07 :fxp 0x48}])
      (assoc 14 [{:fxt 0x04 :fxp 0x00} {:fxt 0x0c :fxp 0x40}])
      (assoc 15 [{:fxt 0x00 :fxp 0x37} {:fxt 0x07 :fxp 0x00}])
      ;; Volume and timing (P13b3), as far as a *MOD* can express them: its
      ;; effect byte is one nibble, so the effects whose code is two — `Vxx`
      ;; global volume, `Qxy` multi-retrig, `Ixy` tremor, `Xxy` panslide, `Yxy`
      ;; panbrello — cannot be written in a MOD at all. The kernel implements
      ;; them (P13b3/P13b4), but a module that can *carry* them is what will
      ;; prove them, and that is P13c's.
      ;;
      ;; What a MOD can carry, and what these rows carry: the plain volume slide
      ;; and its memory, the fine volume slides and their per-direction
      ;; memories, `E8x`'s pan set (which works where `8xx` does not), `E9x`'s
      ;; retrigger, `ECx`'s note cut, `EDx`'s note delay, and the volume halves
      ;; of the two combined forms.
      (assoc 16 [{:fxt 0x0a :fxp 0x02} {:fxt 0x0c :fxp 0x10}])
      (assoc 17 [{:fxt 0x0c :fxp 0x20} {:fxt 0x0a :fxp 0x20}])
      (assoc 18 [{:fxt 0x0a :fxp 0x00} {:fxt 0x0c :fxp 0x30}])
      (assoc 19 [{:fxt 0x0e :fxp 0xa4} {:fxt 0x0e :fxp 0xb4}])
      (assoc 20 [{:fxt 0x0c :fxp 0x20} {:fxt 0x0c :fxp 0x20}])
      (assoc 21 [{:fxt 0x0e :fxp 0xa0} {:fxt 0x0e :fxp 0xb0}])
      (assoc 22 [{:fxt 0x0e :fxp 0x8f} {:fxt 0x0e :fxp 0x93}])
      (assoc 23 [{:period 640 :ins 1 :fxt 0x0e :fxp 0xc3}
                 {:period 428 :ins 1 :fxt 0x0e :fxp 0xd2}])
      (assoc 24 [{:fxt 0x06 :fxp 0x20} {:fxt 0x05 :fxp 0x00}])
      (assoc 25 [{:period 320 :ins 1 :fxt 0x0e :fxp 0xd4} {:fxt 0x0c :fxp 0x20}])))

(def ^:private effects-fixture
  (fx/mod-file {:magic "M.K." :orders [0] :len 1 :restart 0x7f
                :patterns [effect-rows]
                :samples [{:name "ramp" :data (ramp-sample 800) :volume 64
                           :loop-start 0 :loop-size 800}]}))

(defn- play-ticks
  "Play `ticks` ticks of a parsed `module`, one tick at a time, reporting what the
  kernel's voices held at the end of each, for `channels`.

  A tick takes two calls: one frame, whose `begin-tick` reads the row and sizes
  the tick from the tempo that row just set, then the rest of it. The *one*
  frame causes the kernel to latch `row-pos` before mixing: unlike backing
  out a step this also works at a loop turn or a sample end.

  `libxmp` reports the period ×4096 and the volume on the module's scale; this
  reports the same, so the two are compared as they come."
  [module channels ticks]
  (let [parsed (pack/pack module)
        scan (scan/scan parsed)
        packed (pack/with-scan parsed scan)
        artifact (instance/kernel :jvm)
        _ (install! artifact packed)
        at (instance/reader artifact)
        ;; The same rate the reference was captured at, and deliberately not the
        ;; namespace's: a tick is `rate * 2.5 / bpm` frames truncated, so two
        ;; rates round the tick to different durations and the positions drift
        ;; apart even though the effects do not.
        sample-rate 4000.0
        output (into-array [(float-array 8192) (float-array 8192)])]
    (vec
     (for [_ (range ticks)]
       (do
         (dsp/process! artifact {:output output :frames 1
                                 :sample-rate sample-rate :controls []})
         (let [left (long (at :player.tick-left 0))]
           (when (pos? left)
             (dsp/process! artifact {:output output :frames left
                                     :sample-rate sample-rate :controls []}))
           (mapv
            (fn [chn]
              [(long (Math/round (* 4096.0 (double (at :voices.final-period chn)))))
               (long (at :voices.row-pos chn))
               (long (at :voices.final-volume chn))
               (+ 128 (long (at :voices.final-pan chn)))])
            channels)))))))

(defn- play-effect-ticks
  "The effects fixture's ticks, for the two channels its golden covers."
  [ticks]
  (play-ticks (mod/parse effects-fixture) [0 1] ticks))

(deftest the-effects-this-phase-owns-play-the-way-the-reference-plays-them
  ;; The pitch, position and volume of two channels, tick by tick, against
  ;; `libxmp`'s own report of the same fixture. This is what makes the effect
  ;; engine verified rather than plausible: a wrong arpeggio offset or a slide
  ;; that runs on the wrong tick is a period, not a slightly different timbre.
  (let [played (play-effect-ticks (count reference-effects))]
    (is (= (count reference-effects) (count played)) "every tick was played")
    (doseq [[tick reference] (map-indexed vector reference-effects)
            [channel expected] (map-indexed vector reference)
            :let [actual (nth (nth played tick) channel)]]
      (testing (str "tick " tick " channel " channel)
        (let [[period position volume] expected
              [our-period our-position our-volume] actual]
          ;; `libxmp` rounds its linear bend; this kernel does not. Two parts
          ;; per million of a period, and the sample of drift that follows.
          (is (<= (Math/abs (- (long period) (long our-period))) 8)
              (str "the period is the one the reference used: " our-period
                   " against " period))
          (is (<= (Math/abs (- (long position) (long our-position))) 1)
              (str "and the voice is where the reference's was: " our-position
                   " against " position))
          (is (= (long volume) (long our-volume))
              "the volume is the one the reference mixed with"))))))

;; ---------------------------------------------------------------------------
;; The period table is the file's (D30) and FT2's arpeggio is not a MOD's (D31)
;; ---------------------------------------------------------------------------

(def ^:private linear-rows
  "Seven rows, one effect each, chosen because their *units* depend on the
  module's period table: a note, a vibrato, a portamento up, a portamento down,
  an arpeggio, a tone portamento to a new note, and a vibrato with a volume
  slide."
  [[{:channel 0 :note 49 :ins 1}]
   [{:channel 0 :fxt 0x04 :fxp 0x88}]
   [{:channel 0 :fxt 0x01 :fxp 0x20}]
   [{:channel 0 :fxt 0x02 :fxp 0x20}]
   [{:channel 0 :fxt 0x00 :fxp 0x37}]
   [{:channel 0 :note 56 :ins 1 :fxt 0x03 :fxp 0x40}]
   [{:channel 0 :fxt 0x06 :fxp 0x10}]])

(defn- linear-xm
  "The fixture with `flags` as the XM header's flag word. Bit 0 is
  `XM_LINEAR_PERIOD_MODE`: set, the module plays FT2's linear table, and clear
  it plays the Amiga one — the same rows either way, which is what makes the
  flag's effect measurable."
  [flags]
  (xm/parse
   (fx/xm-file {:name "lin" :flags flags :orders [0] :patterns [linear-rows]
                :instruments [{:name "s"
                               :samples [{:data (vec (repeat 512 64))
                                          :length 512 :loop-start 0
                                          :loop-length 512 :type 1}]}]})))

(def ^:private linear-reference
  "What `libxmp` reports for channel 0 of the linear fixture, tick by tick, at 4
  kHz: `[period pos vol]` as the reference publishes them, captured with
  `.dev/xmp/ref/effectdump.c` — the same command the MOD golden above records.

  Eighteen ticks is three rows of six: the note, the vibrato and the portamento
  up — the two whose *units* differ between the tables, and the note that has no
  unit of its own."
  [[1753088 0 64] [1753088 167 64] [1753088 334 64] [1753088 501 64]
   [1753088 157 64] [1753088 324 64] [1753088 491 64] [1753088 146 64]
   [1824106 314 64] [1850638 474 64] [1824106 121 64] [1753088 282 64]
   [1753088 449 64] [1561823 104 64] [1391426 292 64] [1239620 503 64]
   [1104376 227 64] [983887 493 64]])

(deftest a-linear-module-plays-in-its-own-period-table
  (let [played (play-ticks (linear-xm 1) [0] (count linear-reference))]
    (is (= (count linear-reference) (count played)) "every tick was played")
    (doseq [[tick reference] (map-indexed vector linear-reference)
            :let [[period position volume] reference
                  ;; One channel was asked for, so a tick is a vector of one
                  ;; triple.
                  [our-period our-position our-volume] (nth (nth played tick) 0)]]
      (testing (str "tick " tick)
        (is (<= (Math/abs (- (long period) (long our-period))) 8)
            (str "the period is the one the reference used: " our-period
                 " against " period))
        (is (<= (Math/abs (- (long position) (long our-position))) 1)
            (str "and the voice is where the reference's was: " our-position
                 " against " position))
        (is (= (long volume) (long our-volume))
            "the volume is the one the reference mixed with"))))
  (testing "the header flag is what selects the table, not the format"
    (let [linear (play-ticks (linear-xm 1) [0] (count linear-reference))
          amiga (play-ticks (linear-xm 0) [0] (count linear-reference))]
      (is (not= (mapv first linear) (mapv first amiga))
          "the same rows play differently under the Amiga table"))))

;; ---------------------------------------------------------------------------
;; What an event means: the volume column, the second effect slot, the clock
;; ---------------------------------------------------------------------------

(defn- same-ticks?
  "Compare `played` — a vector of one channel's `[period pos volume pan]` per
  tick — against a reference golden of the same shape, with the tolerances the
  MOD golden established and no others: `libxmp` rounds its own pitch
  arithmetic, so a period may differ by a couple of parts per million, and the
  sample of drift that follows a position."
  [label reference played]
  (is (= (count reference) (count played)) (str label ": every tick was played"))
  (doseq [[tick [period position volume pan]] (map-indexed vector reference)
          :let [[our-period our-position our-volume our-pan]
                (nth (nth played tick) 0)]]
    (testing (str label " tick " tick)
      (is (<= (Math/abs (- (long period) (long our-period))) 8)
          (str "the period is the one the reference used: " our-period
               " against " period))
      (is (<= (Math/abs (- (long position) (long our-position))) 1)
          (str "and the voice is where the reference's was: " our-position
               " against " position))
      (is (= (long volume) (long our-volume))
          "the volume is the one the reference mixed with")
      (is (= (long pan) (long our-pan))
          "and the pan it placed the voice at"))))

(def ^:private volume-it-fixture
  "An IT module whose volume column carries a direct volume, a fine slide and
  then a note *cut*: the column, the column's effects (which arrive in the event's
  second effect slot), and the cut that must stop the voice where it is."
  (it/parse (fx/it-file {:cmwt 0x0214 :flags 0x0d :orders [0]
                         :patterns [[[{:channel 0 :note 49 :ins 1}]
                                     [{:channel 0 :vol 0x30}]
                                     [{:channel 0 :vol 0x45}]
                                     [{:channel 0 :note :key-cut}]
                                     [{:channel 0 :note 61 :ins 1}]]]
                         :instruments [{:name "ins" :gbv 128
                                        :keys (vec (map (fn [key] [key 1])
                                                        (range 120)))}]
                         :samples [{:length 512 :data (vec (repeat 512 64))
                                    :loop-start 0 :loop-end 512 :flags 17}]})))

(def ^:private volume-it-reference
  "What `libxmp` reports for channel 0 of the fixture above, tick by tick, at 4
  kHz: `[period pos volume pan]`, captured with `.dev/xmp/ref/effectdump.c`."
  [[3506176 0 64 128] [3506176 83 64 128]
   [3506176 167 64 128] [3506176 250 64 128]
   [3506176 334 64 128] [3506176 418 64 128]
   [3506176 501 48 128] [3506176 73 48 128]
   [3506176 157 48 128] [3506176 240 48 128]
   [3506176 324 48 128] [3506176 407 48 128]
   [3506176 491 52 128] [3506176 63 52 128]
   [3506176 146 52 128] [3506176 230 52 128]
   [3506176 314 52 128] [3506176 397 52 128]
   [3506176 397 0 128] [3506176 397 0 128]
   [3506176 397 0 128] [3506176 397 0 128]
   [3506176 397 0 128] [3506176 397 0 128]
   [1753088 0 64 128] [1753088 167 64 128]
   [1753088 334 64 128] [1753088 501 64 128]
   [1753088 157 64 128] [1753088 324 64 128]])
(def ^:private volume-xm-fixture
  "An XM whose volume column carries a direct volume and then the column's two
  *slides* — the volume slide, which is `FX_VOLSLIDE_2`, and the pan slide,
  which is `FX_PANSL_NOMEM` and is the only pan slide with no memory."
  (xm/parse (fx/xm-file {:name "vol" :orders [0]
                         :patterns [[[{:channel 0 :note 49 :ins 1}]
                                     [{:channel 0 :vol 0x30}]
                                     [{:channel 0 :vol 0x62}]
                                     [{:channel 0 :vol 0x72}]
                                     [{:channel 0 :vol 0xd2}]
                                     [{:channel 0 :vol 0xe2}]]]
                         :instruments [{:name "s"
                                        :samples [{:data (vec (repeat 512 64))
                                                   :length 512 :loop-start 0
                                                   :loop-length 512 :type 1}]}]})))

(def ^:private volume-xm-reference
  "What `libxmp` reports for channel 0 of the XM fixture, tick by tick, at 4 kHz."
  [[1753088 0 64 128] [1753088 167 64 128]
   [1753088 334 64 128] [1753088 501 64 128]
   [1753088 157 64 128] [1753088 324 64 128]
   [1753088 491 32 128] [1753088 146 32 128]
   [1753088 314 32 128] [1753088 481 32 128]
   [1753088 136 32 128] [1753088 303 32 128]
   [1753088 471 32 128] [1753088 126 30 128]
   [1753088 293 28 128] [1753088 460 26 128]
   [1753088 116 24 128] [1753088 283 22 128]
   [1753088 450 22 128] [1753088 105 24 128]
   [1753088 273 26 128] [1753088 440 28 128]
   [1753088 95 30 128] [1753088 262 32 128]
   [1753088 430 32 128] [1753088 85 32 126]
   [1753088 252 32 124] [1753088 420 32 122]
   [1753088 75 32 120] [1753088 242 32 118]
   [1753088 409 32 118] [1753088 65 32 120]
   [1753088 232 32 122] [1753088 399 32 124]
   [1753088 54 32 126] [1753088 222 32 128]])
(deftest the-volume-column-and-the-second-effect-slot-play
  (testing "an IT volume column, its effects, and a note cut"
    (same-ticks? "it" volume-it-reference (play-ticks volume-it-fixture [0] 30)))
  (testing "an XM volume column and its slides"
    (same-ticks? "xm" volume-xm-reference (play-ticks volume-xm-fixture [0] 36))))

(def ^:private it-clock-fixture
  "Four rows, and every way an IT module can move its clock: a speed (`Axx`), a
  tempo (`Txx`), a tempo *slide* (`T1x`) and a speed again. Tempo fixes the
  frame time of every tick, so a kernel that ignores one of these drifts against
  the scan by the ticks that follow it."
  (it/parse (fx/it-file {:cmwt 0x0214 :flags 0x0d :orders [0]
                         :patterns [[[{:channel 0 :note 49 :ins 1
                                       :fxt 0x01 :fxp 0x03}]
                                     [{:channel 0 :fxt 0x14 :fxp 0x12}]
                                     [{:channel 0 :fxt 0x14 :fxp 0x90}]
                                     [{:channel 0 :fxt 0x01 :fxp 0x01}]]]
                         :instruments [{:name "ins" :gbv 128
                                        :keys (vec (map (fn [key] [key 1])
                                                        (range 120)))}]
                         :samples [{:length 512 :data (vec (repeat 512 64))
                                    :loop-start 0 :loop-end 512 :flags 17}]})))

(deftest the-kernel-moves-an-its-clock-the-way-the-scan-counts-it
  ;; The scan and the clock are the same arithmetic — a row is `speed` ticks of
  ;; `2500 / bpm` milliseconds — so a module played to its end reports the scan's
  ;; duration. `Axx`, `Txx` and `T1x` are the three spellings an IT uses, and a
  ;; slide moves the tempo once per tick, which is where the two implementations
  ;; would part company first.
  (let [{:keys [scan end-of-pass]} (play {:module it-clock-fixture})]
    (is (pos? (long (:duration-ms scan))) "the fixture plays for a while")
    (is (< (Math/abs (- (double (:duration-ms scan))
                        (double (:time-ms end-of-pass))))
           0.5)
        (str "the kernel's clock reads " (:time-ms end-of-pass)
             " where the scan counts " (:duration-ms scan)))))

;; ---------------------------------------------------------------------------
;; The instrument half of an event (P13c2c)
;; ---------------------------------------------------------------------------
;;
;; `libxmp` reads a row's `ins` *before* the row's volume column and effects, and
;; what it means is the reader's business: an instrument number on its own
;; replays the channel's key in IT, re-applies the current instrument's defaults
;; in FT2, and reads the named instrument's defaults in MOD and S3M. Each case
;; below is one of those, held to the reference tick for tick.

(def ^:private named-it-fixture
  "Two IT instruments, each with its own sample and keymap. Row 1 names the
  second one and no note — IT replays the channel's key through it, which is a
  period change, a new sample and a position reset."
  (it/parse (fx/it-file {:cmwt 0x0214 :flags 0x0d :orders [0]
                         :patterns [[[{:channel 0 :note 49 :ins 1}]
                                     [{:channel 0 :ins 2}]
                                     [{:channel 0 :note 49 :ins 2}]
                                     [{:channel 0}]]]
                         :instruments [{:name "a" :gbv 128
                                        :keys (vec (map (fn [key] [key 1]) (range 120)))}
                                       {:name "b" :gbv 128
                                        :keys (vec (map (fn [key] [key 2]) (range 120)))}]
                         :samples [{:length 512 :vol 40 :flags 17 :c5spd 8363
                                    :data (vec (repeat 512 64))}
                                   {:length 512 :vol 20 :flags 17 :c5spd 16726
                                    :data (vec (repeat 512 40))}]})))

(def ^:private named-it-reference
  "What `libxmp` reports for channel 0 of the fixture above, tick by tick."
  [[3506176 0 40 128] [3506176 83 40 128] [3506176 167 40 128] [3506176 250 40 128]
   [3506176 334 40 128] [3506176 418 40 128] [1753088 0 20 128] [1753088 167 20 128]
   [1753088 334 20 128] [1753088 501 20 128] [1753088 501 0 128] [1753088 501 0 128]
   [1753088 0 20 128] [1753088 167 20 128] [1753088 334 20 128] [1753088 501 20 128]
   [1753088 501 0 128] [1753088 501 0 128] [1753088 501 0 128] [1753088 501 0 128]
   [1753088 501 0 128] [1753088 501 0 128] [1753088 501 0 128] [1753088 501 0 128]])

(def ^:private named-xm-fixture
  "Two XM instruments. Row 1 names the second and no note, which FT2 answers by
  re-applying the *current* instrument's volume; row 2 is a note with no
  instrument, which adopts the number row 1 named but leaves the volume alone."
  (xm/parse (fx/xm-file {:name "ins" :orders [0]
                         :patterns [[[{:channel 0 :note 49 :ins 1}]
                                     [{:channel 0 :ins 2}]
                                     [{:channel 0 :note 61}]
                                     [{:channel 0 :note 61 :ins 2}]]]
                         :instruments [{:name "a"
                                        :samples [{:data (vec (repeat 512 64))
                                                   :length 512 :loop-start 0
                                                   :loop-length 512 :type 1
                                                   :volume 40 :relnote 0}]}
                                       {:name "b"
                                        :samples [{:data (vec (repeat 512 40))
                                                   :length 512 :loop-start 0
                                                   :loop-length 512 :type 1
                                                   :volume 20 :relnote 12}]}]})))

(def ^:private named-xm-reference
  "What `libxmp` reports for channel 0 of the XM fixture, tick by tick."
  [[1753088 0 40 128] [1753088 167 40 128] [1753088 334 40 128] [1753088 501 40 128]
   [1753088 157 40 128] [1753088 324 40 128] [1753088 491 40 128] [1753088 146 40 128]
   [1753088 314 40 128] [1753088 481 40 128] [1753088 136 40 128] [1753088 303 40 128]
   [438272 0 40 128] [438272 157 40 128] [438272 314 40 128] [438272 471 40 128]
   [438272 116 40 128] [438272 273 40 128] [438272 0 20 128] [438272 157 20 128]
   [438272 314 20 128] [438272 471 20 128] [438272 116 20 128] [438272 273 20 128]])

(def ^:private named-s3m-fixture
  "Two S3M samples, which is all the instrument layer an S3M has. Row 1 names
  the second and no note: S3M reads its volume but does not play it."
  (s3m/parse (fx/s3m-file {:name "ins" :orders [0]
                           :patterns [[[{:channel 0 :note 49 :ins 1}]
                                       [{:channel 0 :ins 2}]
                                       [{:channel 0 :note 49 :ins 2}]
                                       [{:channel 0}]]]
                           :instruments [{:name "a" :volume 40 :length 512
                                          :loop-start 0 :loop-end 512 :c2spd 8363
                                          :flags 1 :data (vec (repeat 512 64))}
                                         {:name "b" :volume 20 :length 512
                                          :loop-start 0 :loop-end 512 :c2spd 16726
                                          :flags 1 :data (vec (repeat 512 40))}]})))

(def ^:private named-s3m-reference
  "What `libxmp` reports for channel 0 of the S3M fixture, tick by tick."
  [[3506176 0 40 128] [3506176 83 40 128] [3506176 167 40 128] [3506176 250 40 128]
   [3506176 334 40 128] [3506176 418 40 128] [3506176 501 20 128] [3506176 73 20 128]
   [3506176 157 20 128] [3506176 240 20 128] [3506176 324 20 128] [3506176 407 20 128]
   [1753088 0 20 128] [1753088 167 20 128] [1753088 334 20 128] [1753088 501 20 128]
   [1753088 157 20 128] [1753088 324 20 128] [1753088 491 20 128] [1753088 146 20 128]
   [1753088 314 20 128] [1753088 481 20 128] [1753088 136 20 128] [1753088 303 20 128]])

(deftest the-instrument-a-row-names-is-the-one-the-channel-plays
  (testing "an IT instrument row with no note replays the channel's key"
    (same-ticks? "it" named-it-reference (play-ticks named-it-fixture [0] 24)))
  (testing "an XM instrument row alone re-applies the current instrument"
    (same-ticks? "xm" named-xm-reference (play-ticks named-xm-fixture [0] 24)))
  (testing "an S3M instrument row alone reads the one it names"
    (same-ticks? "s3m" named-s3m-reference (play-ticks named-s3m-fixture [0] 24))))

(def ^:private tone-porta-it-fixture
  "One IT instrument whose keymap sends key 48 to sample 0 and key 55 to
  sample 1, with a row that slides to key 55 through a tone portamento. `libxmp`
  applies that row's note — the key, the sample and the seek — even though a
  tone portamento does not *trigger*, because the subinstrument it names is a
  different sample; and because that subinstrument acts with `continue`, the
  period is re-centred on the new key too (D76, `portamento_nna_sample.it`)."
  (it/parse (fx/it-file {:cmwt 0x0214 :flags 0x0d :orders [0]
                         :patterns [[[{:channel 0 :note 49 :ins 1}]
                                     [{:channel 0 :note 56 :ins 1
                                       :fxt 7 :fxp 0x40}]
                                     []]]
                         :instruments [{:name "tp" :gbv 128 :nna 1
                                        :keys (vec (map (fn [key]
                                                          [key (if (< key 55) 1 2)])
                                                        (range 120)))}]
                         :samples [{:length 512 :c5spd 8363
                                    :data (vec (repeat 512 64))}
                                   {:length 512 :c5spd 8363
                                    :data (vec (repeat 512 40))}]})))

(deftest an-it-tone-portamento-applies-the-note-it-names
  ;; D76's specification, landed as D78: `apply-event` computes `toneporta-key` before
  ;; `select-instrument` and hands the note to `trigger`'s tone-portamento mode,
  ;; so the key, the sample and the period move on the row that names them —
  ;; where before this row moved none of the three and published a stale pair.
  (let [parsed (pack/pack tone-porta-it-fixture)
        scan (scan/scan parsed)
        packed (pack/with-scan parsed scan)
        artifact (instance/kernel :jvm)
        _ (install! artifact packed)
        at (instance/reader artifact)
        output (into-array [(float-array 8192) (float-array 8192)])
        tick! (fn []
                (dsp/process! artifact {:output output :frames 1
                                        :sample-rate 4000.0 :controls []})
                (let [left (long (at :player.tick-left 0))]
                  (when (pos? left)
                    (dsp/process! artifact {:output output :frames left
                                            :sample-rate 4000.0 :controls []}))))
        read (fn [] {:key (long (at :voices.key 0))
                     :sample (long (at :voices.sample 0))
                     :period (long (Math/round (* 4096.0
                                                  (double (at :voices.final-period 0)))))
                     :pos (long (at :voices.pos-int 0))})]
    (dotimes [_ 6] (tick!))
    (testing "row 0 plays its own key and sample"
      (is (= {:key 48 :sample 0 :period 3506176} (select-keys (read) [:key :sample :period])))
      (is (< 100 (:pos (read))) "and its position has left the start"))
    (tick!)
    (testing "row 1's tone portamento applies the key, sample and period it names"
      (is (= 55 (:key (read))) "the key the portamento slides to is published at once")
      (is (= 1 (:sample (read))) "and the subinstrument's sample, not the old one")
      (is (= 2340092 (:period (read))) "`fix_period` re-centres the period on the new key")
      (is (< (:pos (read)) 200) "and the voice seeks back to the sample's start"))))

(def ^:private offset-mod-fixture
  "A MOD whose second row puts a note, its instrument *and* a `9xx` offset on
  one line. The instrument resets the offset before the row's effects run, so
  the offset survives — the voice starts at frame 256 rather than at zero."
  (mod/parse (fx/mod-file {:magic "M.K." :orders [0] :len 1 :title "offs"
                           :patterns [[[{:period 856 :ins 1} {:ins 0} {:ins 0} {:ins 0}]
                                       [{:period 856 :ins 1 :fxt 0x09 :fxp 1}
                                        {:ins 0} {:ins 0} {:ins 0}]
                                       [{:ins 1} {:ins 0} {:ins 0} {:ins 0}]
                                       [{:ins 0} {:ins 0} {:ins 0} {:ins 0}]]]
                           :samples [{:name "s" :data (vec (repeat 512 64))
                                      :volume 64 :finetune 0 :loop-start 0
                                      :loop-size 512}]})))

(def ^:private offset-mod-reference
  "What `libxmp` reports for channel 0 of the MOD fixture, tick by tick. Its
  pan is the Amiga pattern's: channel 0 is the leftmost, so 0."
  [[3506176 0 64 0] [3506176 82 64 0] [3506176 165 64 0] [3506176 248 64 0]
   [3506176 331 64 0] [3506176 414 64 0] [3506176 256 64 0] [3506176 338 64 0]
   [3506176 421 64 0] [3506176 504 64 0] [3506176 75 64 0] [3506176 158 64 0]
   [3506176 241 64 0] [3506176 324 64 0] [3506176 406 64 0] [3506176 489 64 0]
   [3506176 60 64 0] [3506176 143 64 0] [3506176 226 64 0] [3506176 309 64 0]
   [3506176 392 64 0] [3506176 475 64 0] [3506176 45 64 0] [3506176 128 64 0]])

(def ^:private order-xm-fixture
  "One XM instrument and a row for each way a row can name its own volume: the
  volume column, `Cxx` and `8xx`. The instrument's own volume and pan are
  applied before all three, so all three win."
  (xm/parse (fx/xm-file {:name "ord" :orders [0]
                         :patterns [[[{:channel 0 :note 49 :ins 1 :vol 0x20}]
                                     [{:channel 0 :note 49 :ins 1 :fxt 0x0c :fxp 0x10}]
                                     [{:channel 0 :note 49 :ins 1 :fxt 0x08 :fxp 0x40}]
                                     [{:channel 0 :note 49 :ins 1}]]]
                         :instruments [{:name "s"
                                        :samples [{:data (vec (repeat 512 64))
                                                   :length 512 :loop-start 0
                                                   :loop-length 512 :type 1}]}]})))

(def ^:private order-xm-reference
  "What `libxmp` reports for channel 0 of that fixture, tick by tick."
  [[1753088 0 16 128] [1753088 167 16 128] [1753088 334 16 128] [1753088 501 16 128]
   [1753088 157 16 128] [1753088 324 16 128] [1753088 0 16 128] [1753088 167 16 128]
   [1753088 334 16 128] [1753088 501 16 128] [1753088 157 16 128] [1753088 324 16 128]
   [1753088 0 64 64] [1753088 167 64 64] [1753088 334 64 64] [1753088 501 64 64]
   [1753088 157 64 64] [1753088 324 64 64] [1753088 0 64 128] [1753088 167 64 128]
   [1753088 334 64 128] [1753088 501 64 128] [1753088 157 64 128] [1753088 324 64 128]])

(def ^:private envelope-it-fixture
  "One IT instrument whose volume envelope runs from full to nothing over thirty
  ticks, with the note keyed off on the second row. What the reference reports
  is the envelope's own ramp first, then the fade-out the key-off adds on top of
  it — the two ways a note in this module can end, in one fixture."
  (it/parse (fx/it-file {:cmwt 0x0214 :flags 0x0d :orders [0]
                         :patterns [[[{:channel 0 :note 49 :ins 1}]
                                     [{:channel 0 :note :key-off}]
                                     [] [] [] []]]
                         :instruments [{:name "env" :gbv 128 :fadeout 0x400
                                        :keys (vec (map (fn [key] [key 1])
                                                        (range 120)))
                                        :volume-envelope {:flags 1
                                                          :points [[0 64] [10 40]
                                                                   [20 16] [30 0]]}}]
                         :samples [{:length 512 :data (vec (repeat 512 64))
                                    :loop-start 0 :loop-end 512 :flags 17}]})))

(def ^:private envelope-it-reference
  "What `libxmp` reports for channel 0 of that fixture, tick by tick, at 4 kHz."
  [[3506176 0 64 128] [3506176 83 62 128] [3506176 167 60 128] [3506176 250 57 128]
   [3506176 334 55 128] [3506176 418 52 128] [3506176 501 50 128] [3506176 73 48 128]
   [3506176 157 45 128] [3506176 240 43 128] [3506176 324 40 128] [3506176 407 38 128]
   [3506176 491 36 128] [3506176 63 33 128] [3506176 146 31 128] [3506176 230 28 128]
   [3506176 314 26 128] [3506176 397 24 128] [3506176 481 21 128] [3506176 52 19 128]
   [3506176 136 16 128] [3506176 220 15 128] [3506176 303 13 128] [3506176 387 12 128]])

(deftest the-envelope-and-the-fade-out-are-the-references-own
  (testing "a volume envelope, a key-off and the fade-out behind it"
    (same-ticks? "env" envelope-it-reference
                 (play-ticks envelope-it-fixture [0] 24))))

(deftest an-instruments-own-volume-and-pan-yield-to-the-rows
  (testing "a MOD offset on the note's own row"
    (same-ticks? "mod" offset-mod-reference (play-ticks offset-mod-fixture [0] 24)))
  (testing "an XM volume column, Cxx and 8xx on the note's own row"
    (same-ticks? "ord" order-xm-reference (play-ticks order-xm-fixture [0] 24))))

;; ---------------------------------------------------------------------------
;; A full-repeat sample plays its whole length once (ProTracker's `:loop-full`)
;; ---------------------------------------------------------------------------

(def ^:private loop-full-fixture
  "A ProTracker MOD whose one 800-frame sample loops from zero to frame 700 —
  `SAMPLE_FLAG_FULLREP`, so `libxmp`'s loader marks it `XMP_SAMPLE_LOOP_FULL`
  and its mixer plays to the *end* of the sample once (`adjust_voice_end`)
  before the loop takes over. The first ten ticks therefore read positions up to
  800 rather than wrapping at 700 from the first tick. The `EF1` on channel 3
  is inert and is there because it is what makes the file a ProTracker module to
  `libxmp` (`XMP-T1`)."
  (mod/parse (fx/mod-file {:magic "M.K." :orders [0] :len 1 :title "full"
                           :restart 0x7f
                           :patterns [(assoc (vec (repeat 64 [])) 0
                                             [{:period 856 :ins 1}
                                              {:channel 3 :fxt 0x0e :fxp 0xf1}])]
                           :samples [{:name "ramp" :data (ramp-sample 400)
                                      :volume 64 :loop-start 0 :loop-size 350}]})))

(def ^:private loop-full-reference
  "What `libxmp` reports for channel 0 of that fixture, tick by tick, at 4 kHz:
  `[period pos volume pan]`. Positions 0..745 are the first pass over the whole
  sample; tick 10's 128 is the wrap (`828 - 700`); the rest are the 700-frame
  loop."
  [[3506176 0 64 0] [3506176 82 64 0] [3506176 165 64 0] [3506176 248 64 0]
   [3506176 331 64 0] [3506176 414 64 0] [3506176 497 64 0] [3506176 580 64 0]
   [3506176 662 64 0] [3506176 745 64 0] [3506176 128 64 0] [3506176 211 64 0]
   [3506176 294 64 0] [3506176 377 64 0] [3506176 460 64 0] [3506176 543 64 0]
   [3506176 625 64 0] [3506176 8 64 0] [3506176 91 64 0] [3506176 174 64 0]
   [3506176 257 64 0] [3506176 340 64 0] [3506176 423 64 0] [3506176 506 64 0]
   [3506176 588 64 0] [3506176 671 64 0] [3506176 54 64 0] [3506176 137 64 0]
   [3506176 220 64 0] [3506176 303 64 0] [3506176 386 64 0] [3506176 468 64 0]
   [3506176 551 64 0] [3506176 634 64 0] [3506176 17 64 0] [3506176 100 64 0]
   [3506176 183 64 0] [3506176 266 64 0] [3506176 349 64 0] [3506176 431 64 0]])

(deftest a-full-repeat-sample-plays-its-whole-length-before-looping
  ;; `XMP_SAMPLE_LOOP_FULL`: the loader marks a ProTracker sample whose loop
  ;; starts at zero and ends before the sample's own end, and the mixer plays to
  ;; the *sample's* end until the voice has looped once.
  (same-ticks? "full" loop-full-reference
               (play-ticks loop-full-fixture [0] (count loop-full-reference))))

;; ---------------------------------------------------------------------------
;; What a voice is worth: the chain, the two sides and the ramp
;; ---------------------------------------------------------------------------

(defn- render-frames
  "Render `frames` frames of `module` in one block at `rate`, returning the two
  float output arrays."
  [module frames rate]
  (let [parsed (pack/pack module)
        scan (scan/scan parsed)
        packed (pack/with-scan parsed scan)
        artifact (instance/kernel :jvm)]
    (install! artifact packed)
    (let [left (float-array frames)
          right (float-array frames)]
      (dsp/process! artifact {:output (into-array [left right]) :frames frames
                              :sample-rate rate :controls []})
      [left right])))

(def ^:private stereo-amp-fixture
  "One channel, one instrument and a 16-bit *stereo* sample whose two channels
  have opposite signs, so a voice that reads one side for both outputs — or the
  interleaved stream as if it were mono — cannot pass. The mix volume is 24
  rather than the 48 a file that means 'no scaling' leaves it at, which is the
  module's own gain (`libxmp`'s `m->mvol / m->mvolbase`)."
  (it/parse
   (fx/it-file {:cmwt 0x0214 :flags 0x0d :orders [0] :mv 24 :gv 128
                :patterns [[[{:channel 0 :note 49 :ins 1}]]]
                :instruments [{:name "ins" :gbv 128
                               :keys (vec (map (fn [key] [key 1]) (range 120)))}]
                :samples [{:length 512 :flags 23 :convert 1
                           :loop-begin 0 :loop-end 512
                           ;; Two whole channels, one after the other, as a file
                           ;; states them: +1000 then -1000, 16-bit little-endian.
                           :data (vec (concat (mapcat (fn [_] [0xe8 0x03]) (range 512))
                                              (mapcat (fn [_] [0x18 0xfc]) (range 512))))}]})))

(deftest what-a-voice-is-worth-is-the-modules-own-chain
  ;; The chain is `libxmp`'s, and every factor in it was measured against the
  ;; reference: `sample / 32768 × volume / 64 × gvol / gvolbase × mvol / 48 ×
  ;; 0.5`, with `(128 ∓ pan) / 256` for the side. Here the sample is a constant
  ;; 1000, the volume is full, the global volume is 128 of its own 128 base, the
  ;; mix volume is 24 of the 48 base, and the pan is centred — so both sides are
  ;; `1000 / 32768 × 0.5 × 0.5 × 0.5`, one negated.
  (let [rate 48000.0
        [left right] (render-frames stereo-amp-fixture 2000 rate)
        ;; The tick is `48000 × 2.5 / 125` = 960 frames and the gain ramps over
        ;; its eighth, so frame 1500 is well past the ramp and inside the first
        ;; tick's steady part.
        expected (float (* (/ 1000.0 32768.0) (/ 64.0 64.0) (/ 128.0 128.0)
                           (/ 24.0 48.0) 0.5 0.5))
        left-steady (aget left 1500)
        right-steady (aget right 1500)]
    (testing "the chain, factor by factor"
      (is (< (Math/abs (- left-steady expected)) 1e-4)
          (str "left is " left-steady ", expected " expected)))
    (testing "a stereo sample's two sides are its two channels"
      (is (< (Math/abs (- right-steady (- expected))) 1e-4)
          (str "right is " right-steady ", expected " (- expected))))
    (testing "and a note starts at silence, because the gain ramps"
      (is (= 0.0 (aget left 0)) "the first frame's gain is zero, not the row's")
      (is (= 0.0 (aget right 0)))
      ;; A ramp is never louder than its own share of the tick, and this one
      ;; reaches full gain exactly at the eighth.
      (is (< (Math/abs (aget left 119)) (* 1.01 expected))
          "one frame before the ramp ends, the gain is not yet past the target")
      (is (< (* 0.99 expected) (Math/abs (aget left 125)))
          "and just after it, the gain is there"))))

;; ---------------------------------------------------------------------------
;; The module's answers, and where the kernel reads them
;; ---------------------------------------------------------------------------

(def ^:private reader-questions
  "The event readers the kernel asks about and the state field each becomes.

  `sequencer/begin!` writes the *index* `omkamra.xmp.module`'s `event-types`
  gives a reader, as a literal — a DSP body cannot call `field-index` — so this
  table is the missing half of that binding: reorder `event-types` and the
  packed value moves while the kernel's literal does not, and the test below
  fails."
  [[:mod :player.reader-mod] [:ft2 :player.reader-ft2]
   [:st3 :player.reader-st3] [:it :player.reader-it]])

(def ^:private quirk-questions
  "The quirks the kernel asks about and the state field each becomes.

  `begin!` writes the *bit* `omkamra.xmp.module`'s `quirks` gives a quirk, as a
  literal, so this table binds those literals to that vector's order the same
  way — and it is why reordering `quirks` cannot silently change which quirk the
  engine thinks a module has."
  [[:env-fade :player.quirk-env-fade]
   [:protracker :player.quirk-protractor]
   [:fine-fx :player.quirk-fine-fx]
   [:vol-in-all :player.quirk-vol-in-all]
   [:vol-down :player.quirk-vol-down]
   [:uni-slide :player.quirk-uni-slide]
   [:it-vol-por :player.quirk-it-vol-por]
   [:ignore-stray-por :player.quirk-ignore-stray-por]
   [:vib-half :player.quirk-vib-half]
   [:vib-in-all :player.quirk-vib-in-all]
   [:vib-inverse :player.quirk-vib-inverse]
   [:ins-vol :player.quirk-ins-vol]
   [:virtual :player.quirk-virtual]
   [:filter :player.quirk-filter]
   [:keyoff-fade :player.quirk-keyoff-fade]
   [:reset-channel :player.quirk-reset-channel]
   [:pre-env :player.quirk-pre-env]
   [:it-old-fx :player.quirk-it-old-fx]
   [:s3m-retrig :player.quirk-s3m-retrig]
   [:ft2-env :player.quirk-ft2-env]
   [:ft2-bugs :player.quirk-ft2-bugs]
   [:arpeggio-mem :player.quirk-arpeggio-mem]])

(defn- begun
  "Play `module`'s first frame, so `sequencer/begin!` has read its header, and
  return a reader over the player record beside the packed regions it read.

  One frame is what it takes. `begin!` runs on the process's first block and not
  on `initialize!`, because a process's own `:init` values are compile-time
  literals and the module's start state can only be read when the kernel first
  runs."
  [module]
  (let [packed (pack/with-scan (pack/pack module) (scan/scan (pack/pack module)))
        artifact (instance/kernel :jvm)
        _ (install! artifact packed)]
    (dsp/process! artifact {:output (into-array [(float-array 1) (float-array 1)])
                            :frames 1 :sample-rate sample-rate :controls []})
    [(instance/reader artifact) packed]))

(deftest the-kernel-reads-the-modules-answers-where-the-model-puts-them
  (testing "each event reader is its own question, and only that one"
    (doseq [[event-type _] reader-questions]
      (let [module (assoc (mod/parse fixture) :read-event-type event-type)
            [at packed] (begun module)]
        ;; The header carries `event-types`' index for the reader; `begin!` has
        ;; to agree with it by name.
        (is (= (module/field-index module/event-types event-type)
               (:read-event-type (pack/header packed)))
            (str "the header's own encoding of " event-type))
        (doseq [[other other-field] reader-questions]
          (is (= (= other event-type) (at other-field 0))
              (str "begin! reads a " event-type " as " other))))))
  (testing "a reader the kernel never asks about sets none of them"
    ;; `:med` is a tracker this player does not read, and the header stores
    ;; `event-types`' index for it like any other.
    (let [[at] (begun (assoc (mod/parse fixture) :read-event-type :med))]
      (doseq [[_ field] reader-questions]
        (is (= false (at field 0))))))
  (testing "each quirk is its own question, and only that one"
    (doseq [[quirk _] quirk-questions]
      (let [module (assoc (mod/parse fixture) :quirks #{quirk})
            [at packed] (begun module)]
        ;; The same binding for the mask: `quirk-mask` is the model's bit and
        ;; `begin!`'s literal has to be it.
        (is (= (module/quirk-mask #{quirk})
               (:quirks (pack/header packed)))
            (str "the header's own encoding of " quirk))
        (doseq [[other other-field] quirk-questions]
          (is (= (= other quirk) (at other-field 0))
              (str "begin! reads " quirk " as " other))))))
  (testing "the kernel declares a question for every quirk it asks, and no more"
    (let [declared (->> (instance/record-offsets (instance/kernel :jvm))
                        keys
                        (map str)
                        (filter #(re-find #"^:player\.quirk-" %))
                        set)
          asked (set (map (comp str second) quirk-questions))]
      (is (= declared asked)
          "a quirk field with no question, or a question with no field"))))

;; ---------------------------------------------------------------------------
;; The IT MIDI macro table (D63)
;; ---------------------------------------------------------------------------

(defn- midi-macro-module
  "A one-sample IT module whose first two rows set the active parameter macro and
  then run a `Zxx` through it: row 0 an `SFx` (which macro), row 1 a note and a
  `Zxx` of 64. `table` is the macro table, or nil for a file without one."
  [table]
  (it/parse (fx/it-file
             {:flags (if table 0x89 0x09) :midi-macros table
              :orders [0]
              :patterns [[[{:channel 0 :fxt 19 :fxp 0xf1}]
                          [{:channel 0 :note 49 :ins 1 :fxt 26 :fxp 64}]]]
              :samples [{:length 64 :data (vec (repeat 64 64))}]})))

(defn- play-filter-ticks
  "Play `ticks` ticks, one at a time, reporting `[cutoff resonance]` after each."
  [module ticks channel]
  (let [parsed (pack/pack module)
        scan (scan/scan parsed)
        packed (pack/with-scan parsed scan)
        artifact (instance/kernel :jvm)
        _ (install! artifact packed)
        at (instance/reader artifact)
        output (into-array [(float-array 8192) (float-array 8192)])]
    (vec (for [_ (range ticks)]
           (do
             (dsp/process! artifact {:output output :frames 1
                                     :sample-rate sample-rate :controls []})
             (let [left (long (at :player.tick-left 0))]
               (when (pos? left)
                 (dsp/process! artifact {:output output :frames left
                                         :sample-rate sample-rate :controls []})))
             [(long (at :voices.filter-cutoff channel))
              (long (at :voices.filter-resonance channel))])))))

(deftest a-midi-macro-table-runs-where-the-defaults-would-not
  ;; `SF1` is the difference the table makes: its macro is a *resonance*, and
  ;; the built-in default does nothing for a parameter macro other than SF0. So
  ;; the same module, with the same rows, must set a resonance of `64 << 1 = 128`
  ;; with a table and leave it at zero without one.
  (let [table {:param (assoc (vec (repeat 16 "")) 1 "F0F001z")
               :fixed (vec (repeat 128 ""))}
        with (play-filter-ticks (midi-macro-module table) 12 0)
        without (play-filter-ticks (midi-macro-module nil) 12 0)]
    (testing "row 0 selects SF1, but selects it without running anything"
      (is (= 0 (second (nth with 5))) "no `Zxx` has set the macro flag yet"))
    (testing "row 1's `Zxx 64` runs SF1 through the file's own table"
      (is (= 128 (second (nth with 6)))
          "resonance is `val << 1` from the macro `F0F001z`"))
    (testing "and the default path leaves a non-SF0 parameter macro alone"
      (is (= 0 (second (nth without 6)))))))

(defn- xm-rows [rows sample]
  (xm/parse (fx/xm-file {:flags 1 :orders [0] :patterns [rows]
                         :instruments [{:samples [sample]}]})))

(deftest a-long-sample-keeps-its-phase
  ;; C-4 at 8363 Hz. After a second the position must be within a hundredth
  ;; of a sample, even across arbitrary host blocks and many tick boundaries.
  (let [m (xm-rows (assoc (empty-rows) 0 [{:channel 0 :note 49 :ins 1}])
                   {:length 16384 :data (vec (repeat 16384 64))})
        packed (pack/pack m)]
    (doseq [mode [:ideal :faithful]]
      (let [artifact (instance/kernel :jvm mode)
            at (instance/reader artifact)
            out (into-array [(float-array 1000) (float-array 1000)])]
        (install! artifact (pack/with-scan packed (scan/scan packed)))
        (dotimes [_ 48]
          (dsp/process! artifact {:output out :frames 1000 :sample-rate sample-rate :controls []}))
        (is (< (Math/abs (- (+ (double (at :voices.pos-int 0))
                               (double (at :voices.pos-frac 0))) 8363.0)) 0.01)
            (str mode " must not round each step at the magnitude of the sample index"))))))

(deftest an-empty-instrument-or-sample-does-not-play
  (let [m (xm-rows [[{:channel 0 :note 49 :ins 1}]] {:length 0 :data []})]
    (doseq [silent [m (assoc-in m [:instruments 0 :subinstruments] [])]]
      (is (zero? (get-in (play-ticks silent [0] 1) [0 0 2]))))))

(deftest ft2-keyoff-zero-replaces-the-note
  (let [m (xm-rows [[{:channel 0 :note 49 :ins 1}]
                    [{:channel 0 :note 56 :fxt 0x14 :fxp 0}]]
                   {:length 512 :data (vec (repeat 512 64)) :type 1 :loop-length 512})
        [period _ volume] (get-in (play-ticks m [0] 7) [6 0])]
    (is (= 1753088 period))
    (is (zero? volume))))

(deftest an-it-row-delay-rearms-only-delayed-notes
  ;; SE1 repeats the two ticks, SD1 fires again, and the volume column's
  ;; fine slide on the other channel must not be added a second time.
  (let [m (it/parse (fx/it-file {:flags 9 :is 2 :orders [0]
                                 :patterns [[[{:channel 0 :note 61 :ins 1 :vol 68 :fxt 19 :fxp 0xe1}
                                              {:channel 1 :note 61 :ins 1 :fxt 19 :fxp 0xd1}]
                                             []]]
                                 :samples [{:vol 20 :length 1024 :data (vec (repeat 1024 64))}]}))
        ticks (play-ticks m [0 1] 4)]
    (is (= [23 23 23 23] (mapv #(get-in % [0 2]) ticks)))
    (is (= [0 0 167 0] (mapv #(get-in % [1 1]) ticks)))))

(deftest it-sample-changes-preserve-the-previous-voice-except-on-portamento
  ;; New notes use a different keymap entry. A normal replacement must
  ;; leave the first note playing at its own volume, not the new one's.
  (doseq [porta? [false true]]
    (let [m (it/parse (fx/it-file
                       {:orders [0] :is 1
                        :patterns [[[{:channel 0 :note 49 :ins 1 :vol 20}]
                                    [(cond-> {:channel 0 :note 56 :ins 1 :vol 40}
                                       porta? (assoc :fxt 7 :fxp 32))]]]
                        :instruments [{:nna 1 :gbv 128
                                       :keys (mapv (fn [k] [k (if (< k 55) 1 2)]) (range 120))}]
                        :samples (vec (repeat 2 {:length 512 :data (vec (repeat 512 64))}))}))
          spare (:channels m)
          ticks (play-ticks m [0 spare] 2)]
      (is (= 40 (get-in ticks [1 0 2])))
      (is (= (if porta? 0 20) (get-in ticks [1 1 2]))))))

(deftest an-out-of-range-it-delay-remembers-only-the-instrument
  (let [m (it/parse (fx/it-file
                     {:flags 9 :is 2 :orders [0]
                      :patterns [[[{:channel 0 :note 61 :ins 1}]
                                  [{:channel 0 :ins 2 :vol 4 :fxt 19 :fxp 0xd3}]
                                  [{:channel 0 :note 61}]]]
                      :samples (mapv (fn [v] {:vol v :length 1024 :data (vec (repeat 1024 64))}) [16 32])}))]
    (is (= [16 16 16 16 32 32] (mapv #(get-in % [0 2]) (play-ticks m [0] 6))))))

(deftest an-it-fine-bend-is-an-ordinary-slide-in-the-volume-column
  ;; E(F1) fine down on tick 0, then volume-column F0 recalls the full
  ;; byte and slides up by 241 on tick 1. In linear units 16 = a semitone.
  (let [m (it/parse (fx/it-file
                     {:flags 9 :is 2 :orders [0]
                      :patterns [[[{:channel 0 :note 61 :ins 1}]
                                  [{:channel 0 :fxt 5 :fxp 0xf1}]
                                  [{:channel 0 :vol 115}]]]
                      :samples [{:length 2048 :data (vec (repeat 2048 64))}]}))
        periods (mapv #(get-in % [0 0]) (play-ticks m [0] 6))]
    (is (< (periods 0) (periods 2)))
    (is (= (periods 2) (periods 3) (periods 4)))
    (is (< (Math/abs (- (double (periods 5)) (* (periods 0) (Math/pow 2.0 -1.25)))) 2.0))))

(deftest it-midi-macros-read-live-channel-values
  ;; Channel 3, C-4, O02 remembered across the reverse command. Pan 32
  ;; gives (32+128)/2 for x and 32/2 for y. At full volume v's unsigned
  ;; product has bit 31 set. Both velocity bytes saturate at 127.
  (let [letters "nhomvuxy"
        table {:param (vec (repeat 16 ""))
               :fixed (into (mapv #(str "F0F000" %) letters) (repeat 120 ""))}
        m (it/parse (fx/it-file
                     {:flags 0x89 :is 1 :orders [0] :midi-macros table
                      :patterns [(into [[{:channel 3 :note 61 :ins 1 :vol 136 :fxt 15 :fxp 2}]
                                        [{:channel 3 :fxt 19 :fxp 0x9f}]]
                                       (map (fn [n] [{:channel 3 :fxt 26 :fxp (+ 128 n)}])
                                            (range (count letters))))]
                      :samples [{:length 1024 :flags 17 :loop-end 1024 :data (vec (repeat 1024 64))}]}))
        ticks (play-filter-ticks m 10 3)]
    (is (= [60 3 2 1 127 127 80 16] (mapv #(quot (first %) 2) (drop 2 ticks))))))

(deftest a-jump-to-the-same-order-is-not-a-restart
  ;; Both walks return to step zero. Only falling off the end of the
  ;; order list rewinds the clock (scan_240_seq.it).
  (doseq [[last-row elapsed] [[[] 20.0] [[{:channel 0 :fxt 2 :fxp 0}] 60.0]]]
    (let [m (it/parse (fx/it-file {:flags 9 :is 1 :orders [0] :patterns [[[] last-row]]}))
          packed (pack/pack m)
          k (instance/kernel :jvm)]
      (install! k (pack/with-scan packed (scan/scan packed)))
      (dsp/process! k {:output (into-array [(float-array 240) (float-array 240)])
                       :frames 240 :sample-rate 4000.0 :controls []})
      (is (== elapsed ((instance/reader k) :player.time-ms 0))))))

(deftest an-it-invalid-instrument-survives-in-memory
  (let [m (it/parse (fx/it-file {:is 1 :flags 9 :orders [0]
                                 :patterns [[[{:channel 0 :note 61 :ins 1}]
                                             [{:channel 0 :note 64 :ins 99}]
                                             [{:channel 0 :note 68}]]]
                                 :samples [{:length 1024 :data (vec (repeat 1024 64))}]}))
        ticks (play-ticks m [0] 3)]
    (is (apply = (map #(get-in % [0 0]) ticks)))
    (is (= [0 167 334] (mapv #(get-in % [0 1]) ticks)))))

(deftest a-step-longer-than-the-loop-clamps-before-wrapping-again
  ;; At 4 kHz this note travels more than twice the sample's length
  ;; per frame. The first wrap leaves length+1 for the next tick to see.
  (let [m (it/parse (fx/it-file {:flags 9 :orders [0]
                                 :patterns [[[{:channel 0 :note 109 :ins 1}]]]
                                 :samples [{:length 8 :flags 17 :loop-end 8 :data (vec (range 8))}]}))]
    (is (= [0 9 9] (mapv #(get-in % [0 1]) (play-ticks m [0] 3))))))

(deftest faithful-interpolation-and-one-shot-discharge
  ;; At 4 kHz the 16.16 step is floor(8363/4000 * 65536) = 137019.
  ;; Frame 10 has fraction 59470, interpolating 16384 to -16384. A host
  ;; block boundary must not start another mixing run. The sample ends
  ;; after frame 20, leaving a ten-frame discharge within the same tick.
  (let [m (it/parse (fx/it-file {:flags 9 :orders [0]
                                 :patterns [[[{:channel 0 :note 61 :ins 1}]]]
                                 :samples [{:length 42 :data (assoc (vec (repeat 42 64)) 21 -64)}]}))
        packed (pack/pack m)
        k (instance/kernel :jvm :faithful)
        at (instance/reader k)
        out (into-array [(float-array 20) (float-array 20)])
        render! #(dsp/process! k {:output out :frames % :sample-rate 4000.0 :controls []})]
    (install! k (pack/with-scan packed (scan/scan packed)))
    (render! 7)
    (render! 4)
    (is (== -13351 (* 32768.0 (at :voices.frame-left 0))))
    (render! 20)
    (let [left (vec (aget out 0))]
      (is (> (left 9) (left 10) (left 18) 0.0))
      (is (zero? (left 19))))))
