(ns omkamra.xmp.bytes
  "Reading a tracker file, byte by byte, from a host byte buffer.

  A parser gets one flat buffer of unsigned bytes — a `byte-array` on the JVM
  (whose elements are *signed*, hence the masking), a `Uint8Array` in a browser —
  and this is the only place that knows how to reach into it. Every multi-byte
  read is little-endian unless its name says otherwise, because every format the
  player reads is.

  Errors are `ex-info` with `:xmp/error` naming what went wrong (`:truncated`,
  `:unsupported-format`, `:corrupt-header`, `:corrupt-pattern`, `:corrupt-sample`)
  and `:xmp/format` naming the parser that rejected. A parser never returns a
  half-built module: it either produces one or throws, so a caller can try
  format after format without guarding against partial results."
  (:require [clojure.string :as str]))

(defn byte-count
  "How many bytes the buffer holds."
  [buffer]
  #?(:clj (alength ^bytes buffer)
     :cljs (.-length buffer)))

(defn byte-at
  "The unsigned byte at `index` (0–255), or nil past the end.

  A Clojure `byte-array` holds signed bytes, so the low eight bits are all this
  takes; masking is a no-op on a `Uint8Array`."
  [buffer index]
  (let [index (int index)]
    (when (and (>= index 0) (< index (byte-count buffer)))
      #?(:clj (bit-and 0xff (long (aget ^bytes buffer index)))
         :cljs (bit-and 0xff (aget buffer index))))))

(defn fail!
  "Throw a parser failure.

  `context` is the map a parser threads (it carries `:xmp/format`), `data`
  carries `:xmp/error` and whatever the failure knows, and the two are merged."
  [context message data]
  (throw (ex-info message (merge context data))))

(defn byte!
  "The unsigned byte at `index`, or a `:truncated` failure."
  [buffer index context]
  (or (byte-at buffer index)
      (fail! context "the file ended inside a field it declared"
             {:xmp/error :truncated
              :offset (int index)
              :size (byte-count buffer)})))

(defn- ran-past-the-end!
  [context index]
  (fail! context "a field ran past the end of the file"
         {:xmp/error :truncated :offset (int index)}))

(defn u16le
  "The 16-bit little-endian integer at `index`, or nil past the end."
  [buffer index]
  (when-let [low (byte-at buffer index)]
    (when-let [high (byte-at buffer (inc (int index)))]
      (+ low (bit-shift-left high 8)))))

(defn u16le!
  "The 16-bit little-endian integer at `index`, or a `:truncated` failure.

  A parser reads a declared field, so past the end of the file is damage to
  report, not a nil to thread through."
  [buffer index context]
  (or (u16le buffer index) (ran-past-the-end! context index)))

(defn u16be
  "The 16-bit big-endian integer at `index`, or nil past the end."
  [buffer index]
  (when-let [high (byte-at buffer index)]
    (when-let [low (byte-at buffer (inc (int index)))]
      (+ (bit-shift-left high 8) low))))

(defn u32le
  "The 32-bit little-endian integer at `index`, or nil past the end."
  [buffer index]
  (when-let [b0 (byte-at buffer index)]
    (when-let [b1 (byte-at buffer (inc (int index)))]
      (when-let [b2 (byte-at buffer (+ (int index) 2))]
        (when-let [b3 (byte-at buffer (+ (int index) 3))]
          (+ b0
             (bit-shift-left b1 8)
             (bit-shift-left b2 16)
             (bit-shift-left b3 24)))))))

(defn u32le!
  "The 32-bit little-endian integer at `index`, or a `:truncated` failure."
  [buffer index context]
  (or (u32le buffer index) (ran-past-the-end! context index)))

(defn signed-byte
  "One byte read as a signed 8-bit sample (-128…127)."
  [value]
  (if (>= (long value) 128) (- (long value) 256) (long value)))

(defn string-at
  "A name field: `length` bytes at `offset` as text, with NULs and surrounding
  whitespace removed.

  Names in these formats are Amiga/PC code pages, and the player only displays
  them, so each byte is taken as its own character (ISO-8859-1) rather than run
  through an encoding table."
  [buffer offset length]
  (let [length (int length)
        text (loop [index 0
                    characters (transient [])]
               (if (< index length)
                 (recur (inc index)
                        (conj! characters (char (or (byte-at buffer (+ offset index)) 0))))
                 (apply str (persistent! characters))))]
    (str/trim (str/replace text "\u0000" ""))))

(defn slice
  "`length` bytes of `buffer` starting at `offset` as a fresh byte array.

  A sample's PCM is taken with this, so the parser never holds a reference to the
  whole file (a module may be tens of megabytes) once it has its samples."
  [buffer offset length]
  (let [offset (int offset)
        length (int length)]
    (when (> (+ offset length) (byte-count buffer))
      (fail! {:xmp/error :truncated}
             "the file ended inside a region a header declared"
             {:offset offset :length length :size (byte-count buffer)}))
    #?(:clj (java.util.Arrays/copyOfRange ^bytes buffer offset (+ offset length))
       :cljs (.slice buffer offset (+ offset length)))))

(defn copy
  "An independent copy of `buffer`."
  [buffer]
  #?(:clj (aclone ^bytes buffer)
     :cljs (.slice buffer)))

(defn flip-words!
  "Swap each byte pair in `[start, end)` of `buffer`, in place, and return it.

  A few writers store 16-bit words little-endian inside a header the rest of the
  format reads big-endian (Software Visions' DMF MODs), and this is
  `flip_word_bytes` in the loaders that read them."
  [buffer start end]
  (let [start (int start)
        end (int end)]
    (loop [index start]
      (when (< (inc index) end)
        (let [low #?(:clj (aget ^bytes buffer index) :cljs (aget buffer index))
              high #?(:clj (aget ^bytes buffer (inc index)) :cljs (aget buffer (inc index)))]
          #?(:clj (do (aset ^bytes buffer index high)
                      (aset ^bytes buffer (inc index) low))
             :cljs (do (aset buffer index high)
                       (aset buffer (inc index) low))))
        (recur (+ index 2))))
    buffer))

(defn zeros?
  "True when `length` bytes at `offset` are all zero."
  [buffer offset length]
  (loop [index (int offset)
         end (+ (int offset) (int length))]
    (cond
      (>= index end) true
      (zero? (or (byte-at buffer index) 0)) (recur (inc index) end)
      :else false)))
