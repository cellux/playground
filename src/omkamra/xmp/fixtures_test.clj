(ns omkamra.xmp.fixtures-test
  "What a synthetic fixture has to be for `libxmp` to load it.

  Our fixtures are ours: we write the bytes and our own parser reads them back, so
  a fixture only has to satisfy *our* reader — unless the same bytes are handed to
  `libxmp`, which is what makes `scan_test.clj`'s expected durations reference
  values rather than restatements of the implementation. The loaders impose rules
  our parser is more forgiving about, and every one below is taken from the line
  that imposes it, because breaking one is silent: the fixture still reads back
  through our parser, and only the reference notices.

  Each was found by a fixture that broke it, and each assertion fails if it is
  broken again."
  (:require [clojure.test :refer [deftest is]]
            [omkamra.xmp.formats.s3m :as s3m]
            [omkamra.xmp.tests.fixtures :as fx]))

(defn- unsigned
  "A fixture's bytes as unsigned integers, which is how every field in them is
  read."
  [bytes]
  (mapv #(bit-and 0xff (long %)) bytes))

(defn- u16 [bytes offset]
  (+ (long (nth bytes offset)) (bit-shift-left (long (nth bytes (inc offset))) 8)))

(defn- u32 [bytes offset]
  (+ (long (nth bytes offset))
     (bit-shift-left (long (nth bytes (+ offset 1))) 8)
     (bit-shift-left (long (nth bytes (+ offset 2))) 16)
     (bit-shift-left (long (nth bytes (+ offset 3))) 24)))

(defn- s3m-pattern-pointers
  "The paragraph each pattern starts at. An S3M header is 96 bytes, the order
  list follows it, then the instrument and pattern pointer tables."
  [bytes]
  (let [ordnum (u16 bytes 32)
        insnum (u16 bytes 34)
        patnum (u16 bytes 36)
        base (+ 96 ordnum (* 2 insnum))]
    (mapv (fn [index] (u16 bytes (+ base (* 2 index)))) (range patnum))))

(defn- it-pattern-pointers
  "The absolute file offset each pattern starts at (`it_load.c`), past the order
  list and the instrument, sample and pattern pointer tables."
  [bytes]
  (let [ordnum (u16 bytes 32)
        insnum (u16 bytes 34)
        smpnum (u16 bytes 36)
        patnum (u16 bytes 38)
        base (+ 192 ordnum (* 4 insnum) (* 4 smpnum))]
    (mapv (fn [index] (u32 bytes (+ base (* 4 index)))) (range patnum))))

(deftest an-s3m-pattern-has-room-for-sixty-four-rows
  ;; `s3m_load.c` reads a pattern's rows until it has sixty-four of them,
  ;; whatever the length field says, and gives up on the whole module if it runs
  ;; off the end of the file first. Every row needs at least one byte (the `0`
  ;; that ends it), so a pattern has to be followed by sixty-four bytes — which
  ;; is why `s3m-pattern` pads a short row list rather than storing just what it
  ;; was given.
  (doseq [fixture [(fx/s3m-file {:orders [0] :patterns [[]] :instruments []})
                   (fx/s3m-file {:orders [0 1] :patterns [[[]] []] :instruments []})
                   (fx/s3m-file {:orders [0] :patterns [[[{:channel 0 :fxt 0x14 :fxp 150}]]]
                                 :instruments []})]]
    (let [bytes (unsigned fixture)]
      (doseq [pointer (s3m-pattern-pointers bytes)]
        (is (<= (+ (* 16 (long pointer)) 2 64) (count bytes))
            (str "pattern at paragraph " pointer " has no room for 64 rows"))))))

(deftest an-s3m-order-list-names-a-pattern
  ;; `s3m_load.c`: `mod->pat` is the largest order below `0xfe`, and a module
  ;; whose orders name no pattern is refused (`if (mod->pat == 0) goto err3`) —
  ;; the same rule our parser applies, so a fixture like this is one *both*
  ;; refuse and there is nothing to scan.
  (let [failure (try
                  (s3m/parse (fx/->bytes (fx/s3m-file {:orders [0xff] :patterns [[]]
                                                       :instruments []})))
                  nil
                  (catch clojure.lang.ExceptionInfo e (ex-data e)))]
    (is (= :corrupt-header (:xmp/error failure)))))

(deftest an-it-pattern-is-present-in-full
  ;; `it_load.c` reads a pattern's declared length in one go and refuses the
  ;; module if the file is short of it — so an IT fixture's patterns have to be
  ;; written, not merely pointed at.
  (doseq [fixture [(fx/it-file {:orders [0] :patterns [[[]]]})
                   (fx/it-file {:orders [0 1] :patterns [[[]] [[]]]})]]
    (let [bytes (unsigned fixture)]
      (doseq [pointer (it-pattern-pointers bytes)
              :when (pos? (long pointer))]
        (let [length (u16 bytes pointer)]
          (is (<= (+ (long pointer) 8 length) (count bytes))
              (str "pattern at " pointer " declares " length " bytes it does not have")))))))

(deftest a-soundtracker-module-carries-sample-data
  ;; `st_load.c`: `if (smp_size < 8) return -1`, where `smp_size` is the total of
  ;; every sample's length in *bytes* — and a Soundtracker header stores that
  ;; length in words, so a module needs four words of sample anywhere in it.
  ;; Nothing else about a fifteen-sample module says it is one, so a fixture
  ;; without a sample is not a module any tracker wrote, and `libxmp` refuses it
  ;; where our own parser reads it happily.
  (let [sample-words (fn [fixture]
                       (let [bytes (unsigned fixture)]
                         (reduce + (map (fn [index] (u16 bytes (+ 20 (* 30 index) 22)))
                                        (range 15)))))]
    (is (zero? (sample-words (fx/st-file {:len 1 :orders [0] :patterns [[]]})))
        "the default fixture has no sample data at all…")
    (is (<= 4 (sample-words (fx/st-file {:len 1 :orders [0] :patterns [[]]
                                         :samples [{:data [1 2 3 4 5 6 7 8]}]})))
        "…and one with a sample has the four words a module needs")))
