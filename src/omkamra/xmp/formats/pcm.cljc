(ns omkamra.xmp.formats.pcm
  "Decoding a file's sample bytes into the pool's one element type.

  A module may store its samples 8- or 16-bit wide and signed or unsigned, but
  the pool holds one thing: a sequence of signed 16-bit values. An 8-bit source
  is scaled by 256, so a full-scale 8-bit sample is a full-scale 16-bit one; an
  unsigned source has its midpoint taken out, which is what `libxmp`'s
  `convert_signal` does. Decoding happens here and only here, so two parsers
  cannot disagree about what a byte means.

  A *stereo* sample is two mono channels laid down one after the other — left
  first — and the pool holds them woven together, two values per frame, which is
  what a voice reads. That weaving is `libxmp`'s
  `convert_stereo_interleaved`, and it is decided here too.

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

(defn- source-byte
  "One byte of an already-decoded 8-bit source — a `byte-array` on the JVM, a
  `Uint8Array` in a browser — read unsigned."
  [values index]
  #?(:clj (bit-and 0xff (long (aget ^bytes values (int index))))
     :cljs (bit-and 0xff (long (aget values (int index))))))

(defn- source-frame
  "One frame of an already-decoded 16-bit source, read as signed."
  [values index]
  #?(:clj (long (aget ^shorts values (int index)))
     :cljs (long (aget values (int index)))))

(defn from-8-bit
  "A PCM buffer from `frames` frames of an already-decoded 8-bit source.
  `signed?` says whether the source bytes are signed, exactly as `signed-8` and
  `unsigned-8` say for the same bytes read from the file.

  The complement of `decode` for a source that is not the file's bytes: an
  IT214/IT215 block code leaves the sample in hand, and what a source byte
  *means* is still decided here."
  [values frames signed?]
  (let [frames (max 0 (int frames))
        pcm (allocate frames)]
    (dotimes [index frames]
      (let [byte (source-byte values index)]
        (put! pcm index (* 256 (if signed? (bytes/signed-byte byte) (- byte 128))))))
    pcm))

(defn from-16-bit
  "A PCM buffer from `frames` frames of an already-decoded 16-bit source.
  `unsigned?` takes the midpoint out, as `unsigned-16-bit` does."
  [values frames unsigned?]
  (let [frames (max 0 (int frames))
        pcm (allocate frames)]
    (dotimes [index frames]
      (let [value (source-frame values index)]
        (put! pcm index (if unsigned? (- (bit-and value 0xffff) 32768) value))))
    pcm))

(defn- value-count
  "How many values a decoded channel holds, typed array or sequence."
  [values]
  #?(:clj (if (.isArray (class values)) (alength ^shorts values) (count values))
     :cljs (if (some? (.-length values)) (.-length values) (count values))))

(defn- value-at
  "One value of a decoded channel, read as signed 16-bit."
  [values index]
  #?(:clj (long (if (.isArray (class values))
                  (aget ^shorts values (int index))
                  (nth values index)))
     :cljs (long (if (some? (.-length values))
                   (aget values (int index))
                   (nth values index)))))

(defn interleave-channels
  "Two mono channels woven into one buffer of `frames` frames, left first.

  A voice reads a stereo sample's pair a frame at a time, so the halves are
  woven here rather than twice by every parser. A channel shorter than `frames`
  — a file that ended inside one — contributes silence, which is what a short
  read does in `libxmp`."
  [left right frames]
  (let [frames (max 0 (int frames))
        left-count (value-count left)
        right-count (value-count right)
        pcm (allocate (* 2 frames))]
    (dotimes [index frames]
      (put! pcm (* 2 index)
            (if (< index left-count) (value-at left index) 0))
      (put! pcm (inc (* 2 index))
            (if (< index right-count) (value-at right index) 0)))
    pcm))

(defn stereo
  "Two contiguous mono channels at `offset` as one interleaved buffer.

  `read` is one of the mono readers above and `bytes-per-value` its width, so a
  parser names the channels it has rather than how they are laid out. The right
  channel begins where the *declared* length of the left one ends: a file cut
  short still has its two channels where its header says they are, not where the
  left one happened to stop."
  [read bytes-per-value declared buffer offset frames]
  (interleave-channels (read buffer offset frames)
                       (read buffer
                             (+ (long offset) (* (long declared) (long bytes-per-value)))
                             frames)
                       frames))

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
