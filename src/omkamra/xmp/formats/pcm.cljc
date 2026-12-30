(ns omkamra.xmp.formats.pcm
  "Decoding a file's sample bytes into the pool's one element type.

  A module may store its samples 8- or 16-bit wide and signed or unsigned, but
  the pool holds one thing: a sequence of signed 16-bit frames. An 8-bit source
  is scaled by 256, so a full-scale 8-bit sample is a full-scale 16-bit one; an
  unsigned source has its midpoint taken out, which is what `libxmp`'s
  `convert_signal` does. Decoding happens here and only here, so two parsers
  cannot disagree about what a byte means.

  A decode reads what the file has: a sample that runs past the end of the buffer
  is truncated to the frames that fit, because the last sample of a real module
  is often short and `libxmp` shortens it rather than refusing the module."
  (:require [omkamra.xmp.bytes :as bytes]))

(defn allocate
  "A signed 16-bit PCM buffer of `frames` frames."
  [frames]
  #?(:clj (short-array (int frames))
     :cljs (js/Int16Array. frames)))

(defn put!
  [pcm index value]
  #?(:clj (aset ^shorts pcm (int index) (short value))
     :cljs (aset pcm index value)))

(defn present
  "How many of `frames` frames of `stride` bytes each fit at `offset`.

  A sample that runs past the end of the buffer is truncated to the frames that
  are there, and a *frame* that is itself cut in half is not one."
  [buffer offset frames stride]
  (let [offset (max 0 (int offset))
        available (max 0 (- (bytes/byte-count buffer) offset))]
    (min (max 0 (int frames)) (quot available (long stride)))))

(defn- decode
  "Read `frames` frames at byte `offset`, `stride` bytes apiece, through `read`.

  `read` returns one frame as a signed 16-bit value given a byte offset; the
  frames that do not fit in the buffer are not read at all."
  [buffer offset frames stride read]
  (let [offset (max 0 (int offset))
        frames (present buffer offset frames stride)
        pcm (allocate frames)]
    (dotimes [index frames]
      (put! pcm index (read buffer (+ offset (* index stride)))))
    pcm))

(defn signed-8
  "`frames` signed 8-bit frames at `offset`, scaled into signed 16-bit."
  [buffer offset frames]
  (decode buffer offset frames 1
          (fn [buffer index]
            (* 256 (bytes/signed-byte (bytes/byte-at buffer index))))))

(defn unsigned-8
  "`frames` unsigned 8-bit frames at `offset`, scaled into signed 16-bit."
  [buffer offset frames]
  (decode buffer offset frames 1
          (fn [buffer index]
            (* 256 (- (long (bytes/byte-at buffer index)) 128)))))

(defn- signed-16-le
  [buffer index]
  (let [value (long (bytes/u16le buffer index))]
    (if (>= value 32768) (- value 65536) value)))

(defn signed-16-bit
  "`frames` signed 16-bit little-endian frames at `offset`."
  [buffer offset frames]
  (decode buffer offset frames 2
          (fn [buffer index] (signed-16-le buffer index))))

(defn unsigned-16-bit
  "`frames` unsigned 16-bit little-endian frames at `offset`."
  [buffer offset frames]
  (decode buffer offset frames 2
          (fn [buffer index] (- (long (bytes/u16le buffer index)) 32768))))

(defn- integrate
  "Read `frames` frames of `stride` bytes at `offset`, each the difference from
  the frame before it, and return their running sum.

  The sum is taken in the *source* width and wraps there, exactly as `libxmp`'s
  `convert_delta` does in a `uint8`/`uint16` accumulator, and the result is then
  read as a signed frame; doing it in 16-bit would not wrap the same way."
  [buffer offset frames stride accumulate]
  (let [offset (max 0 (int offset))
        frames (present buffer offset frames stride)
        pcm (allocate frames)]
    (loop [index 0 total 0]
      (when (< index frames)
        (let [[total value] (accumulate buffer (+ offset (* index stride)) total)]
          (put! pcm index value)
          (recur (inc index) total))))
    pcm))

(defn delta-8
  "`frames` delta-encoded signed 8-bit frames at `offset`, integrated."
  [buffer offset frames]
  (integrate buffer offset frames 1
             (fn [buffer index total]
               (let [total (bit-and (+ total (long (or (bytes/byte-at buffer index) 0))) 0xff)]
                 [total (* 256 (bytes/signed-byte total))]))))

(defn delta-16-bit
  "`frames` delta-encoded signed 16-bit little-endian frames at `offset`."
  [buffer offset frames]
  (integrate buffer offset frames 2
             (fn [buffer index total]
               (let [total (bit-and (+ total (long (or (bytes/u16le buffer index) 0))) 0xffff)]
                 [total (if (>= total 32768) (- total 65536) total)]))))
