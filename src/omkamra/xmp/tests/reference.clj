(ns omkamra.xmp.tests.reference
  "The Clojure half of the *reference comparison*: play a module through this
  kernel and print what `libxmp`'s player publishes, or render it to a WAV file
  for a sample-by-sample diff against the reference's own output.

  It is test support rather than a playback entry point — nothing in the gate
  requires it, and `omkamra.xmp.tests` does not load it. The other half of the
  comparison lives under `.dev/xmp`: the reference probes (`ref/effectdump.c`,
  `ref/wavdump.c`) and the diff scripts (`harness/wavdiff.py`, `harness/cmp3.py`),
  which take the files these functions write.

  The three entry points are `play` (per-tick columns, one line per channel, the
  same ones `effectdump.c` prints), `render-wav!` (16-bit stereo WAV, block by
  block, through the `:jvm` target) and `render-corpus!` (the same for a
  directory of modules). `parse-any` decides a format by extension and
  `artifact-for` compiles the kernel for it, uploading only the data regions the
  ABI declares."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [omkamra.dsp :as dsp]
            [omkamra.xmp.formats.it :as itp]
            [omkamra.xmp.formats.mod :as modp]
            [omkamra.xmp.formats.s3m :as s3mp]
            [omkamra.xmp.formats.xm :as xmp]
            [omkamra.xmp.pack :as pack]
            [omkamra.xmp.scan :as scan]
            [omkamra.xmp.tests.instance :as instance]))

(def ^:dynamic *mixer*
  "Which mixer *config* the harness compiles — the `:xmp-compatible` switch of
  D66. `:ideal` (the default) is the float ramp; `:faithful` reproduces
  `libxmp`'s own fixed-point ramp, so a WAV diff then measures the reference
  rather than this engine's extra accuracy."
  :ideal)

(defn read-module-bytes [path]
  (let [f (java.io.File. path) a (byte-array (.length f))]
    (with-open [in (java.io.FileInputStream. f)] (.read in a)) a))

(defn parse-any [path]
  (let [b (read-module-bytes path)]
    (cond (str/ends-with? path ".s3m") (s3mp/parse b)
          (str/ends-with? path ".xm") (xmp/parse b)
          (str/ends-with? path ".it") (itp/parse b)
          :else (modp/parse b))))

(defn declared-data
  "The regions a compiled kernel declares, in ABI order. The JVM target's
  `set-data!` takes exactly these (its `Object[]` has no slot for anything else),
  and the packed set carries a few it does not read."
  [artifact]
  (set (map :name (:data (:abi artifact)))))

(defn- upload!
  "Give the kernel this module's data and a clean start: only the regions the
  ABI declares (the packed set carries a few the kernel does not read), then
  `initialize!` so `sequencer/begin!` reads the new header rather than the last
  module's."
  [artifact packed]
  (let [declared (declared-data artifact)]
    (doseq [[name region] (:regions packed)
            :when (contains? declared name)]
      (dsp/set-data! artifact name region))
    (dsp/initialize! artifact)))

(defn artifact-for
  ([path] (artifact-for path :interpreter))
  ([path target]
   (let [parsed (pack/pack (parse-any path))
         result (scan/scan parsed)
         packed (pack/with-scan parsed result)
         artifact (instance/kernel target *mixer*)]
     (upload! artifact packed)
     [artifact result])))

(defn- play*
  "Play `ticks` ticks of a module file, one tick at a time, printing the same
  columns `.dev/xmp/ref/effectdump.c` prints.

  The tick's frames are mixed *before* the channels are printed, because the
  reference publishes a channel's `info_position` at the end of the frame its
  row was read in. A position read any earlier cannot be reconstructed in
  general: a bidirectional voice mirrors *during* a frame, so there is no single
  step to take back off it. A voice that is no longer playing publishes the
  position it stopped at, which is what the reference does too."
  [path ticks sample-rate target]
  (let [[artifact result] (artifact-for path target)
        at (instance/reader artifact)
        channels (long (:channels (parse-any path)))
        out (into-array [(float-array 65536) (float-array 65536)])]
    (println (format "channels %d rate %s ticks %d duration %s"
                     channels (str sample-rate) ticks (:duration-ms result)))
    (dotimes [tick ticks]
        ;; One frame reads the tick's row and mixes its first frame; the rest of
        ;; the tick follows the header line.
      (dsp/process! artifact {:output out :frames 1 :sample-rate sample-rate :controls []})
      (let [left (long (at :player.tick-left 0))]
        (println (format "tick %d pos %d row %d frame %d speed %d bpm %d gvol %d time %d frames %d"
                         tick (long (at :player.order 0)) (long (at :player.row 0))
                         (long (at :player.frame 0)) (long (at :player.speed 0))
                         (long (at :player.bpm 0)) (long (at :player.global-volume 0))
                         ;; `libxmp` accumulates `current_time` as a double
                         ;; and publishes `(int)current_time`, so the halves
                         ;; are added *before* they are truncated: at a tempo
                         ;; of 40 a tick is 62.5 ms, and truncating the halves
                         ;; first reports 124 where the reference says 125.
                         (long (+ (double (at :player.time-ms 0))
                                  (double (at :player.tick-ms 0))))
                         (inc left)))
        (when (pos? left)
          (dsp/process! artifact {:output out :frames left :sample-rate sample-rate :controls []}))
        (let [infos (vec (for [c (range channels)]
                           [(long (Math/round (* 4096.0 (double (at :voices.final-period c)))))
                            (long (at :voices.row-pos c))
                            (long (at :voices.final-volume c))
                            (+ 128 (long (at :voices.final-pan c)))]))]
          (doseq [[c [period position volume pan]] (map vector (range) infos)]
            ;; Frame info publishes the key (not the transposed pitch),
            ;; bend in cents, and zero-based instrument and sample indices.
            (println (format "  chn %d period %d pos %d bend %d note %d ins %d smp %d vol %d pan %d"
                             c period (bit-and position 0xffffffff) (long (at :voices.pitchbend c))
                             (let [key (long (at :voices.key c))]
                               (if (neg? key) 255 key))
                             (let [ins (long (at :voices.ins c))]
                               (if (pos? ins) (dec ins) 255))
                             ;; `sample` is an `unsigned char` in the public
                             ;; frame info, so a channel with no sample reports
                             ;; `255` there and `-1` here.
                             (let [smp (long (at :voices.sample c))]
                               (if (neg? smp) 255 smp))
                             volume pan))))))))

(defn play
  "Play `ticks` ticks of a module file, one tick at a time, printing the same
  columns `.dev/xmp/ref/effectdump.c` prints.

  The target defaults to `:jvm`: the interpreter crosses about a hundred ticks a
  second and the compiled kernel a thousand a millisecond, and they render the
  same audio, so `:interpreter` is for a case where the compiler itself is the
  subject."
  ([path ticks sample-rate] (play path ticks sample-rate :jvm))
  ([path ticks sample-rate target] (play* path ticks sample-rate target)))

;; ---------------------------------------------------------------------------
;; Whole-module WAV rendering (the other half of the reference comparison)
;; ---------------------------------------------------------------------------
;;
;; A per-tick dump asks about one effect at a time; a WAV answers "what does it
;; sound like" for a whole module, and a sample-by-sample diff against libxmp's
;; own render names every remaining difference at once. The reference half is
;; `.dev/xmp/ref/wavdump.c` and the comparison is `.dev/xmp/harness/wavdiff.py`.
;;
;; The backend is `:jvm` -- block mode plus external data buffers, which the JVM
;; target serves since P13d -- because it renders about 1200 frames per
;; millisecond against the interpreter's one. It is the same IR the other targets
;; get, so a difference found here is a difference in the player.
;;
;; The float the kernel writes is libxmp's mixer value divided by 32768 (D24
;; measured that on a constant sample), so the conversion is a scale, a round and
;; a clamp: no gain and no dither.

(defn corpus-modules
  "The module files of `directory`, sorted: the formats this kernel reads."
  [directory]
  (->> (.listFiles (io/file directory))
       (map #(.getName %))
       (filter #(re-matches #"(?i).*\.(mod|s3m|xm|it)$" %))
       sort))

(defn- dump-one!
  "Write one module's per-tick columns into `output-file`, or the reason this
  kernel refused it — a refusal is a fact about the parser and is recorded, not
  skipped. Returns the module's status."
  [path output-file ticks sample-rate]
  (try
    (spit output-file (with-out-str (play path ticks sample-rate)))
    :dumped
    (catch Throwable e
      (spit output-file (str "REFUSED " (.getMessage e) "\n"))
      [:refused (.getMessage e)])))

(defn dump-corpus!
  "Write `play`'s per-tick columns for every module in `directory` into
  `output-directory`, one file per module, named after it — the input to a
  batch diff against the reference.

  Returns a summary map, with the reason for each refusal under `:reasons`.
  `ticks` and `sample-rate` must match whatever the reference dump was made
  with, or the two files are not comparable."
  [directory output-directory ticks sample-rate]
  (let [out (io/file output-directory)]
    (.mkdirs out)
    (reduce (fn [summary module]
              (let [status (dump-one! (str (io/file directory module))
                                      (io/file out (str module ".txt"))
                                      ticks sample-rate)]
                (if (= :dumped status)
                  (update summary :dumped inc)
                  (-> summary
                      (update :refused inc)
                      (assoc-in [:reasons module] (second status))))))
            {:dumped 0 :refused 0 :reasons {}}
            (corpus-modules directory))))

(defn- wav-header
  "A 44-byte canonical WAV header for `frames` frames of 16-bit stereo at `rate`."
  [frames rate]
  (let [bytes (* 4 (long frames))
        le32 (fn [value] (map #(bit-and 0xff (bit-shift-right (long value) (long (* 8 %))))
                              (range 4)))]
    (byte-array
     (concat (.getBytes "RIFF" "US-ASCII") (le32 (+ 36 bytes))
             (.getBytes "WAVEfmt " "US-ASCII")
             [16 0 0 0 1 0 2 0]
             (le32 rate) (le32 (* 4 rate)) [4 0 16 0]
             (.getBytes "data" "US-ASCII") (le32 bytes)))))

(defn- to-int16
  "One float sample as the int16 libxmp would have written. The clamp is the
  file format's, not the mixer's: the kernel does not clip its output, a signed
  16-bit sample clips."
  [^double value]
  (long (max -32768 (min 32767 (Math/round (* value 32768.0))))))

(defn render-wav!
  "Render `path` to `out` as a 16-bit stereo WAV through a compiled kernel.

  `:seconds` bounds the render (libxmp's `wavdump` takes the same number, and the
  diff compares the shorter file), and the walk stops early when the kernel says
  playback has stopped. `:rate` is the sample rate, `:block` the frames per kernel
  call, `:target` the backend -- `:interpreter` is the oracle for a small module,
  `:jvm` (the default) for a whole one.

  Returns the frames written and the peak, which is what a silent or mis-scaled
  render looks like before the diff runs."
  [path out & {:keys [seconds rate block target]
               :or {seconds 5.0 rate 48000 block 8192 target :jvm}}]
  (let [[artifact _] (artifact-for path target)
        limit (long (* (double seconds) (long rate)))
        block (long block)
        left (float-array block)
        right (float-array block)
        output (into-array [left right])
        shorts (short-array (* 2 block))
        bytes (byte-array (* 4 block))
        file (java.io.RandomAccessFile. (str out) "rw")]
    (try
      (.write file (wav-header limit rate))
      (loop [done 0 peak 0]
        (if (<= limit done)
          (let [header (wav-header done rate)]
            (.seek file 0)
            (.write file header)
            (.setLength file (+ 44 (* 4 done)))
            (println (format "ourrender: %s %d frames %g s rate %d peak %d"
                             path done (double (/ done (long rate))) (long rate) peak))
            {:frames done :peak peak})
          (let [frames (int (min block (- limit done)))]
            (dsp/process! artifact {:output output :frames frames
                                    :sample-rate (double rate) :controls []})
            (dotimes [index frames]
              (let [l (to-int16 (aget left index))
                    r (to-int16 (aget right index))]
                (aset shorts (* 2 index) (short l))
                (aset shorts (inc (* 2 index)) (short r))))
            (dotimes [index (* 2 frames)]
              (let [value (long (aget shorts index))]
                (aset bytes (* 2 index) (unchecked-byte value))
                (aset bytes (inc (* 2 index))
                      (unchecked-byte (bit-shift-right value 8)))))
            (let [peak (loop [index 0 biggest (long peak)]
                         (if (< index (* 2 frames))
                           (recur (inc index)
                                  (max biggest (Math/abs (long (aget shorts index)))))
                           biggest))]
              (.write file bytes 0 (* 4 frames))
              (recur (+ done frames) peak)))))
      (finally (.close file)))))

(defn render-corpus!
  "Render every module in `dir` through libxmp and through this kernel, for
  `wavdiff.py` to compare. Returns the pairs it wrote.

  `:seconds` and `:rate` are handed to both renderers, so the two files describe
  the same interval of the same module. `:libxmp` is the path of the compiled
  `wavdump` and `:out` the directory for the WAVs.

  The reference is rendered with `XMP_SEED` set to `:seed` (`20250101`, this
  kernel's own constant), because libxmp seeds its generator from the clock and
  an unseeded render differs between runs on any module that draws from it —
  a module with a volume or pan swing, or a random LFO waveform (`XMP-T6`).
  `wavdump` reads the seed from the environment, so it is passed here rather
  than on the command line; `:seed nil` leaves libxmp's own clock seed."
  [dir & {:keys [seconds rate out libxmp seed]
          :or {seconds 5.0 rate 48000 out "/tmp/wav" libxmp "/tmp/wavdump"
               seed 20250101}}]
  (let [files (sort (map #(.getPath %) (filter #(.isFile %) (file-seq (java.io.File. dir)))))
        out-dir (java.io.File. (str out))]
    (.mkdirs out-dir)
    (vec
     (for [path files
           :let [name (.getName (java.io.File. path))
                 reference (str out "/ref-" name ".wav")
                 ours (str out "/our-" name ".wav")
                 _ (println (format "-- libxmp %s" name))
                 _ (shell/sh libxmp path reference
                             (str seconds) (str rate)
                             :env (cond-> {}
                                    seed (assoc "XMP_SEED" (str seed))))
                 _ (println (format "-- ours   %s" name))
                 _ (render-wav! path ours :seconds seconds :rate rate)]]
       {:module path :name name :reference reference :ours ours}))))
