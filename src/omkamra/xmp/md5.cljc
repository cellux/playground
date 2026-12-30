(ns omkamra.xmp.md5
  "MD5 of a whole module file — the key `libxmp`'s known-module table uses.

  `libxmp`'s load epilogue MD5s every file and matches it against a hardcoded
  table of named modules, then replaces what the format loader chose for the
  player (`XMP-T15`). A file in that table is therefore recognised by its bytes
  and not by its header, which is why this exists here at all.

  The compression function uses only `+`, `&`, `|`, `~`, `^` and rotations —
  all exact 32-bit operations on both an `int32` (a browser) and a `long` (the
  JVM) — so one implementation serves the `.cljc` parsers and the gate exercises
  the code the browser runs. The `K` table is written out rather than recomputed
  from `sin`, because two platforms' `Math.sin` are not contractually the same
  double."
  (:require [omkamra.xmp.bytes :as bytes]))

(def ^:private shifts
  [7 12 17 22 7 12 17 22 7 12 17 22 7 12 17 22
   5 9 14 20 5 9 14 20 5 9 14 20 5 9 14 20
   4 11 16 23 4 11 16 23 4 11 16 23 4 11 16 23
   6 10 15 21 6 10 15 21 6 10 15 21 6 10 15 21])

(def ^:private k
  [0xd76aa478 0xe8c7b756 0x242070db 0xc1bdceee
   0xf57c0faf 0x4787c62a 0xa8304613 0xfd469501
   0x698098d8 0x8b44f7af 0xffff5bb1 0x895cd7be
   0x6b901122 0xfd987193 0xa679438e 0x49b40821
   0xf61e2562 0xc040b340 0x265e5a51 0xe9b6c7aa
   0xd62f105d 0x02441453 0xd8a1e681 0xe7d3fbc8
   0x21e1cde6 0xc33707d6 0xf4d50d87 0x455a14ed
   0xa9e3e905 0xfcefa3f8 0x676f02d9 0x8d2a4c8a
   0xfffa3942 0x8771f681 0x6d9d6122 0xfde5380c
   0xa4beea44 0x4bdecfa9 0xf6bb4b60 0xbebfbc70
   0x289b7ec6 0xeaa127fa 0xd4ef3085 0x04881d05
   0xd9d4d039 0xe6db99e5 0x1fa27cf8 0xc4ac5665
   0xf4292244 0x432aff97 0xab9423a7 0xfc93a039
   0x655b59c3 0x8f0ccc92 0xffeff47d 0x85845dd1
   0x6fa87e4f 0xfe2ce6e0 0xa3014314 0x4e0811a1
   0xf7537e82 0xbd3af235 0x2ad7d2bb 0xeb86d391])

(defn- u32
  "`x` as a 32-bit word."
  [x]
  (bit-and x 0xffffffff))

(defn- rotl
  "`x` rotated left by `s` bits, in 32-bit space."
  [x s]
  (bit-and (bit-or (bit-shift-left x s)
                   (unsigned-bit-shift-right x (- 32 s)))
           0xffffffff))

(defn- block
  "The four chaining words after one 64-byte block, whose sixteen little-endian
  32-bit words are `m`."
  [a b c d m]
  (loop [i 0 a a b b c c d d]
    (if (= 64 i)
      [a b c d]
      (let [f (cond
                (< i 16) (bit-or (bit-and b c) (bit-and (bit-not b) d))
                (< i 32) (bit-or (bit-and d b) (bit-and (bit-not d) c))
                (< i 48) (bit-xor b c d)
                :else (bit-xor c (bit-or b (bit-not d))))
            g (cond
                (< i 16) i
                (< i 32) (mod (+ (* 5 i) 1) 16)
                (< i 48) (mod (+ (* 3 i) 5) 16)
                :else (mod (* 7 i) 16))
            sum (bit-and (+ a f (nth k i) (nth m g)) 0xffffffff)
            ;; `A := D`, `B := B + rot`, `C := B`, `D := C`, all from the old
            ;; values.
            next-b (bit-and (+ b (rotl sum (nth shifts i))) 0xffffffff)]
        (recur (inc i) d next-b b c)))))

(defn- word-hex
  "One 32-bit word as eight lowercase hex characters, unsigned on both
  platforms. MD5 serialises each word *little-endian*, so the low byte is
  printed first — the digest is not the four words big-endian."
  [w]
  (apply str (for [shift [0 8 16 24]]
               (let [byte (bit-and (unsigned-bit-shift-right w shift) 0xff)]
                 (str (nth "0123456789abcdef" (bit-shift-right byte 4))
                      (nth "0123456789abcdef" (bit-and byte 0xf)))))))

(defn md5-hex
  "MD5 of `buffer` — 0–255 bytes, a `byte-array` or a `Uint8Array` — as 32
  lowercase hex characters."
  [buffer]
  (let [n (bytes/byte-count buffer)
        bits (* 8 n)
        ;; `mod` outside as well: at `n ≡ 55 (mod 64)` the `0x80` and the length
        ;; already fill the block and the pad is zero, not a second block.
        pad (mod (- 64 (mod (+ n 9) 64)) 64)
        total (+ n 9 pad)
        ;; The 64-bit little-endian bit length, byte by byte. Eight successive
        ;; divisions, not shifts: this must stay exact for lengths a browser
        ;; stores as a double.
        length-bytes (loop [x bits k 0 acc []]
                       (if (= 8 k) acc (recur (quot x 256) (inc k) (conj acc (mod x 256)))))
        ;; Byte `i` of the padded message: the file, the `0x80`, the zeros, the
        ;; length. Inlined rather than closed over, because this is the hot path.
        byte-at (fn [i]
                  (cond
                    (< i n) (bytes/byte-at buffer i)
                    (= i n) 0x80
                    (< i (- total 8)) 0
                    :else (nth length-bytes (- i (- total 8)))))
        [a b c d] (loop [a 0x67452301 b 0xefcdab89 c 0x98badcfe d 0x10325476
                         offset 0]
                    (if (< offset total)
                      (let [m (mapv (fn [j]
                                      (let [base (+ offset (* 4 j))]
                                        (bit-and
                                         (bit-or (byte-at base)
                                                 (bit-shift-left (byte-at (+ base 1)) 8)
                                                 (bit-shift-left (byte-at (+ base 2)) 16)
                                                 (bit-shift-left (byte-at (+ base 3)) 24))
                                         0xffffffff)))
                                    (range 16))
                            [na nb nc nd] (block a b c d m)]
                        ;; Each chaining word is incremented by the working
                        ;; register it started this block from.
                        (recur (u32 (+ a na)) (u32 (+ b nb))
                               (u32 (+ c nc)) (u32 (+ d nd))
                               (+ offset 64)))
                      [a b c d]))]
    (str (word-hex a) (word-hex b) (word-hex c) (word-hex d))))
