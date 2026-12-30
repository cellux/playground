(ns omkamra.xmp.formats.itsex
  "Impulse Tracker's compressed-sample code: a port of
  `libxmp/src/loaders/itsex.c`.

  An IT sample may be stored compressed. The stream is a sequence of *blocks*,
  each a 16-bit length followed by that many bytes, and each block is read as a
  bit stream, least significant bit first. The stream carries two things at once:
  a variable-width field whose *width changes as it is read* (the tables below
  say when), and the raw value, which is added to a running total. So it is a
  delta code with an adaptive number of bits per step.

  Two variants exist and both are here. In the older one (`IT214`) a step is the
  difference from the previous **output**; in the newer one (`IT215`) it is the
  difference from the previous *difference*, so the output is integrated twice.
  `libxmp` selects between them with the sample's conversion flag rather than a
  version number, which is why the argument here is `it215?`.

  What comes out is the *source* values — unsigned 8-bit bytes, or raw 16-bit
  words — so the caller still decides what they mean, through
  `omkamra.xmp.formats.pcm`. Nothing here interprets a sample.

  The C gives up mid-sample when a block is malformed or the file runs out,
  leaving the rest of the destination as the caller zeroed it; so does this. The
  result is always the frame count the caller asked for, and its tail is
  silence."
  (:require [omkamra.xmp.bytes :as bytes]
            [omkamra.xmp.formats.pcm :as pcm]))

;; ---------------------------------------------------------------------------
;; Host buffers
;; ---------------------------------------------------------------------------

#?(:clj (defn- byte-buffer ^bytes [length] (byte-array (int length)))
   :cljs (defn- byte-buffer [length] (js/Uint8Array. length)))

(defn- byte-buffer-set!
  [array index value]
  #?(:clj (aset ^bytes array (int index) (unchecked-byte (long value)))
     :cljs (aset array (int index) (bit-and 0xff (long value)))))

;; ---------------------------------------------------------------------------
;; Blocks
;; ---------------------------------------------------------------------------

(def ^:private block-frames-8
  "Frames one block holds for an 8-bit sample: `itsex.c`'s `block_count`."
  0x8000)

(def ^:private block-frames-16
  "Frames one block holds for a 16-bit sample."
  0x4000)

(def ^:private width-8 9)
(def ^:private width-16 17)

(def ^:private max-block-bytes
  "The largest block `init_block` accepts: `libxmp`'s `TEMP_BUFFER_LEN` (65536)
  less the four bytes the bit reader may look past the end."
  65532)

(defn- block-at
  "One compressed block at `offset` as `[block next-offset]`, or nil when the
  file has no such block.

  The block is *zero-padded* to a multiple of four bytes, because the bit reader
  reads four bytes at a time and the C pads a temporary buffer so the bytes past
  the end are zero rather than whatever follows in the file."
  [buffer offset]
  (let [offset (long offset)
        end (bytes/byte-count buffer)]
    (when (<= (+ offset 2) end)
      (let [length (long (bytes/u16le buffer offset))]
        (when (and (<= length max-block-bytes)
                   (<= (+ offset 2 length) end))
          (let [padded (bit-and (+ length 3) (bit-not 3))
                block (byte-buffer padded)]
            (dotimes [index length]
              (byte-buffer-set! block index (long (bytes/byte-at buffer (+ offset 2 index)))))
            ;; The *declared* length, not the padded one: the C counts the bytes
            ;; the file really had, so its last partial word offers only that
            ;; many bytes' worth of bits.
            [block length (+ offset 2 length)]))))))

;; ---------------------------------------------------------------------------
;; The bit reader
;; ---------------------------------------------------------------------------

(defn- stream
  "A bit stream over one block: `[cursor bytes-left bits num-bits error]`.

  Mutable on purpose — the C keeps exactly this in a struct and every step
  updates it in place."
  []
  (long-array 5))

(defn- stream-reset!
  [^longs stream length]
  (aset stream 0 0)
  (aset stream 1 (long length))
  (aset stream 2 0)
  (aset stream 3 0)
  (aset stream 4 0)
  stream)

(defn- stream-failed?
  [^longs stream]
  (not (zero? (aget stream 4))))

(defn- read-bits!
  "`itsex.c`'s `read_bits`: the next `n` bits, least significant bit first.

  Refills from the next four bytes of the block when fewer than `n` are buffered,
  which is why the block is padded. A failure sets the stream's error slot and
  returns zero; the caller must check it, as the C's callers do."
  [^bytes block ^longs stream n]
  (let [n (long n)]
    (if (or (< n 1) (> n 31) (neg? (aget stream 3)))
      (do (aset stream 4 -2) 0)
      (let [available (aget stream 3)
            value (bit-and (aget stream 2) (dec (bit-shift-left 1 n)))]
        (if (>= available n)
          (do (aset stream 2 (bit-shift-right (aget stream 2) n))
              (aset stream 3 (- available n))
              value)
          (let [left (aget stream 1)]
            (if (zero? left)
              (do (aset stream 4 1) 0)
              (let [cursor (aget stream 0)
                    ;; The block is a host byte array, whose elements are
                    ;; *signed* on the JVM, so each is masked back to a byte.
                    word (bit-and 0xffffffff
                                  (bit-or (bit-and 0xff (long (aget block cursor)))
                                          (bit-shift-left (bit-and 0xff
                                                                   (long (aget block (+ cursor 1))))
                                                          8)
                                          (bit-shift-left (bit-and 0xff
                                                                   (long (aget block (+ cursor 2))))
                                                          16)
                                          (bit-shift-left (bit-and 0xff
                                                                   (long (aget block (+ cursor 3))))
                                                          24)))
                    used (min left 4)
                    extra (- n available)]
                (aset stream 0 (+ cursor 4))
                (aset stream 1 (- left used))
                (aset stream 3 (- (* used 8) extra))
                (aset stream 2 (bit-shift-right word extra))
                (bit-or value
                        (bit-shift-left (bit-and word (dec (bit-shift-left 1 extra)))
                                        available))))))))))

(defn- refill-width
  "The C's `left = ((uint8) bits < left) ? (uint8) bits : (uint8) ((bits + 1) & 0xff)`:
  a width that never grows by exactly one."
  [bits width]
  (let [bits (bit-and (long bits) 0xff)]
    (if (< bits (long width)) bits (bit-and (inc bits) 0xff))))

;; ---------------------------------------------------------------------------
;; The two widths
;; ---------------------------------------------------------------------------

(defn- sign-extend
  "`value`'s low `width` bits read as a signed number, as the C's
  `(signed char) (bits << shift) >> shift` reads them."
  [value width]
  (let [width (long width)
        value (bit-and (long value) (dec (bit-shift-left 1 width)))]
    (if (>= value (bit-shift-left 1 (dec width)))
      (- value (bit-shift-left 1 width))
      value)))

(defn- step-8
  "One step of the 8-bit decoder: `[action width temp temp2]`.

  `action` is `:write` when the step produced a byte, `:skip` when it consumed
  one of the stream's escape values without producing one, and `:none` when it
  only changed the field's width — which the C spells `goto next`, and which
  does *not* advance the destination. That last case is the one a port gets
  wrong by advancing on every step."
  [bits width temp temp2 block stream]
  (let [unpack (fn []
                 (let [bits (if (< (long width) 8) (sign-extend bits width) bits)
                       bits (bit-and (+ bits (long temp)) 0xff)
                       temp bits]
                   [:write width temp (bit-and (+ temp2 temp) 0xff)]))]
    (cond
      (< (long width) 7)
      (if (= (bit-shift-left 1 (dec (long width))) bits)
        (let [raw (read-bits! block stream 3)]
          (if (stream-failed? stream)
            [:none width temp temp2]
            [:none (refill-width (inc (long raw)) width) temp temp2]))
        (unpack))

      (< (long width) 9)
      (let [i (+ 4 (bit-shift-right 0xff (- 9 (long width))))
            j (- i 8)]
        (if (or (<= (long bits) j) (> (long bits) i))
          (unpack)
          [:none (refill-width (- (long bits) j) width) temp temp2]))

      (>= (long width) 10)
      [:skip width temp temp2]

      ;; Plain `(bits + 1) & 0xff` here, not `refill-width`: the C truncates
      ;; rather than keeping a width that fails to grow.
      (>= (long bits) 256)
      [:none (bit-and (inc (long bits)) 0xff) temp temp2]

      :else (unpack))))

(defn- step-16
  "One step of the 16-bit decoder: `[action width temp temp2]`."
  [bits width temp temp2 block stream]
  (let [unpack (fn []
                 (let [bits (if (< (long width) 16) (sign-extend bits width) bits)
                       bits (bit-and (+ bits (long temp)) 0xffff)
                       bits (if (>= bits 32768) (- bits 65536) bits)
                       temp bits
                       sum (+ temp2 temp)]
                   [:write width temp
                    (cond
                      (>= sum 32768) (- sum 65536)
                      (< sum -32768) (+ sum 65536)
                      :else sum)]))]
    (cond
      (< (long width) 7)
      (if (= (bit-shift-left 1 (dec (long width))) bits)
        (let [raw (read-bits! block stream 4)]
          (if (stream-failed? stream)
            [:none width temp temp2]
            [:none (refill-width (inc (long raw)) width) temp temp2]))
        (unpack))

      (< (long width) 17)
      (let [i (+ 8 (bit-shift-right 0xffff (- 17 (long width))))
            j (bit-and (- i 16) 0xffff)]
        (if (or (<= (long bits) j) (> (long bits) (bit-and i 0xffff)))
          (unpack)
          [:none (refill-width (- (long bits) j) width) temp temp2]))

      (>= (long width) 18)
      [:skip width temp temp2]

      (>= (long bits) 0x10000)
      [:none (bit-and (inc (long bits)) 0xff) temp temp2]

      :else (unpack))))

(defn- decompress
  "`frames` frames of a compressed sample at `offset`.

  One block is read at a time, of `block-frames` frames or whatever the caller
  still needs; each frame is one `step`, and `write!` is handed the frame's
  number and the decoder's two running totals.

  Returns where the stream ended. A whole block is consumed however few of its
  frames are wanted — that is what the C's `init_block` does — so the position is
  the start of the next stream, which is how a stereo sample's second channel is
  found: it is its own stream, right after the first."
  [buffer offset frames block-frames width0 step write!]
  (let [frames (long frames)
        stream (stream)]
    (loop [written 0
           block-left 0
           position (long offset)
           block nil
           width width0
           temp 0
           temp2 0]
      (if (>= written frames)
        position
        (let [fresh? (zero? block-left)
              found (when fresh? (block-at buffer position))]
          (if (and fresh? (nil? found))
            position
            (let [[block block-length position] (if fresh? found [block 0 position])
                  block-left (if fresh? block-frames block-left)
                  width (if fresh? width0 width)
                  temp (if fresh? 0 temp)
                  temp2 (if fresh? 0 temp2)
                  here (min block-left (- frames written))]
              (when fresh? (stream-reset! stream block-length))
              (let [[width temp temp2] (loop [pos 0 width width temp temp temp2 temp2]
                                         (if (or (>= pos here) (stream-failed? stream))
                                           [width temp temp2]
                                           (let [bits (read-bits! block stream width)]
                                             (if (stream-failed? stream)
                                               [width temp temp2]
                                               (let [[action width temp temp2]
                                                     (step bits width temp temp2 block stream)]
                                                 (when (= action :write)
                                                   (write! (+ written pos) temp temp2))
                                                 (recur (if (= action :none) pos (inc pos))
                                                        width temp temp2))))))]
                (if (stream-failed? stream)
                  position
                  (recur (+ written here) (- block-left here) position
                         block width temp temp2))))))))))

(defn decompress-8
  "One compressed 8-bit channel of `frames` frames as source bytes, and where
  its stream ended."
  [buffer offset frames it215?]
  (let [out (byte-buffer frames)
        end (decompress buffer offset frames block-frames-8 width-8 step-8
                        (fn [index temp temp2]
                          (byte-buffer-set! out index (if it215? temp2 temp))))]
    [out end]))

(defn decompress-16
  "One compressed 16-bit channel of `frames` frames as raw 16-bit words, and
  where its stream ended."
  [buffer offset frames it215?]
  (let [out (pcm/allocate frames)
        end (decompress buffer offset frames block-frames-16 width-16 step-16
                        (fn [index temp temp2]
                          (pcm/put! out index (if it215? temp2 temp))))]
    [out end]))
