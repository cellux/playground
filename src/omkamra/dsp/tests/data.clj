(ns omkamra.dsp.tests.data
  "External typed data buffers (Ext 1, P1a).

  The interpreter is the oracle for Ext 1: it holds host-uploaded typed regions
  in its instance context, reads them with `data-load`, queries them with
  `data-length`, and writes read-write ones with `data-store`. Every target serves
  them now — `:js` since P1b, `:wasm` since P1c, and `:jvm` by handing the
  generated `process` an `Object[]` of host arrays — so the JVM cases below are
  held to the interpreter's own answers."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.dsp :as dsp]))

(dsp/defn data-sum
  "Sum three `u8` entries, add the region length, and echo it from `:work`."
  {:process {:input false
             :data [{:name :tbl :type :u8}
                    {:name :work :type :i32 :access :read-write}]}}
  []
  (let [a (data-load :tbl 0)
        b (data-load :tbl 1)
        c (data-load :tbl 2)
        n (data-length :tbl)]
    (data-store :work 0 (+ a b c n))
    (int->float (data-load :work 0))))

(dsp/defn reads-unknown
  "Names a data buffer the process never declared."
  {:process {:input false
             :data [{:name :tbl :type :u8}]}}
  []
  (int->float (data-load :nope 0)))

(dsp/defn writes-read-only
  "Stores into a region declared read-only."
  {:process {:input false
             :data [{:name :tbl :type :u8}]}}
  []
  (data-store :tbl 0 1)
  0.0)

(defn- interpreter-artifact []
  (dsp/compile #'data-sum {:entry :process :target :interpreter :precision :f32}))

(defn- jvm-artifact []
  (dsp/compile #'data-sum {:entry :process :target :jvm :precision :f32}))

(defn- upload!
  "Give an artifact/instance its two data regions; `tbl` is caller-supplied."
  [holder tbl]
  (dsp/set-data! holder :tbl tbl)
  (dsp/set-data! holder :work (int-array 1))
  holder)

(defn- render!
  [holder]
  (let [output (float-array 1)]
    (dsp/process! holder {:output output :frames 1 :sample-rate 48000.0})
    (aget output 0)))

(deftest interpreter-round-trip
  (let [artifact (upload! (interpreter-artifact) (byte-array [1 2 3]))]
    (is (= 9.0 (render! artifact)) "1 + 2 + 3 + length 3")
    (testing "reset preserves uploaded data (it is not instance state)"
      (dsp/reset! artifact)
      (is (= 9.0 (render! artifact))))))

(deftest u8-reads-are-unsigned
  (let [artifact (upload! (interpreter-artifact) (byte-array [(byte -1) 0 0]))]
    (is (= 258.0 (render! artifact)) "-1 byte reads as 255, + length 3")))

(deftest read-write-region-holds-the-written-value
  (let [artifact (upload! (interpreter-artifact) (byte-array [1 2 3]))
        work (int-array 1)]
    (dsp/set-data! artifact :work work)
    (render! artifact)
    (is (= 9 (aget work 0)))))

(deftest instances-hold-their-own-data
  (let [artifact (interpreter-artifact)
        a (upload! (dsp/create-instance artifact) (byte-array [1 0 0]))
        b (upload! (dsp/create-instance artifact) (byte-array [0 0 5]))]
    (is (= 4.0 (render! a)) "1 + 0 + 0 + length 3")
    (is (= 8.0 (render! b)) "0 + 0 + 5 + length 3")
    (dsp/destroy! a)
    (dsp/destroy! b)))

(deftest out-of-bounds-is-refused
  (let [artifact (upload! (interpreter-artifact) (byte-array [1 2]))]
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo #"out of bounds"
         (render! artifact))
        "the fixture reads index 2 of a two-element region")))

(deftest an-unknown-data-id-is-refused
  (is (thrown-with-msg?
       clojure.lang.ExceptionInfo #"unknown data buffer"
       (dsp/compile #'reads-unknown {:entry :process :target :interpreter}))))

(deftest a-read-only-region-is-not-writable
  (is (thrown-with-msg?
       clojure.lang.ExceptionInfo #"not writable"
       (dsp/compile #'writes-read-only {:entry :process :target :interpreter}))))

(deftest jvm-round-trip
  (let [artifact (upload! (jvm-artifact) (byte-array [1 2 3]))]
    (is (= 9.0 (render! artifact)) "1 + 2 + 3 + length 3")
    (testing "reset preserves uploaded data (it is not instance state)"
      (dsp/reset! artifact)
      (is (= 9.0 (render! artifact))))))

(deftest jvm-u8-reads-are-unsigned
  ;; The region is a `byte[]`, so the read is masked rather than trusted: the
  ;; generated code is the same rule the interpreter applies.
  (let [artifact (upload! (jvm-artifact) (byte-array [(byte -1) 0 0]))]
    (is (= 258.0 (render! artifact)) "-1 byte reads as 255, + length 3")))

(deftest jvm-read-write-region-holds-the-written-value
  (let [artifact (upload! (jvm-artifact) (byte-array [1 2 3]))
        work (int-array 1)]
    (dsp/set-data! artifact :work work)
    (render! artifact)
    (is (= 9 (aget work 0)) "`data-store` wrote through the host's own array")))

(deftest jvm-instances-hold-their-own-data
  (let [artifact (jvm-artifact)
        a (upload! (dsp/create-instance artifact) (byte-array [1 0 0]))
        b (upload! (dsp/create-instance artifact) (byte-array [0 0 5]))]
    (is (= 4.0 (render! a)) "1 + 0 + 0 + length 3")
    (is (= 8.0 (render! b)) "0 + 0 + 5 + length 3")
    (dsp/destroy! a)
    (dsp/destroy! b)))

(deftest jvm-data-uploads-are-checked
  (testing "the declared element type decides the array class"
    (let [artifact (jvm-artifact)]
      (is (thrown-with-msg?
           clojure.lang.ExceptionInfo #"wrong array type"
           (dsp/set-data! artifact :tbl (int-array [1 2 3])))
          "`:tbl` is `:u8`, so it wants a `byte[]` (the emitter casts to one)")
      (testing "and a valid upload is accepted"
        (dsp/set-data! artifact :tbl (byte-array [1 2 3]))
        (dsp/set-data! artifact :work (int-array 1))
        (is (= 9.0 (render! artifact))))))
  (testing "a region the process never declared is refused"
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo #"unknown DSP data buffer"
         (dsp/set-data! (jvm-artifact) :nope (byte-array [1])))))
  (testing "a call before the upload names the region it is missing"
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo #"was never uploaded"
         (render! (jvm-artifact))))))

(deftest wasm-compiles-a-data-process
  ;; The Wasm emitter must lower the data ops and expose a data region; this is
  ;; the JVM half of the browser check.
  (let [artifact (dsp/compile #'data-sum {:entry :process :target :wasm
                                          :precision :f32})]
    (is (= :wasm (:target artifact)))
    (is (some? (get-in artifact [:memory :regions :data])))
    (is (re-find #"i32\.load8_u" (:wat artifact)))
    (is (re-find #"i32\.store" (:wat artifact)))))

(deftest wasm-data-is-a-static-directory-over-dynamic-buffers
  ;; Ext 6: the module knows only the directory. Each declared region owns an
  ;; eight-byte entry there -- a host-written byte offset and element length --
  ;; and the buffers themselves live above it, in memory the host grows. So the
  ;; static layout reserves the directory, never the buffers.
  (let [artifact (dsp/compile #'data-sum {:entry :process :target :wasm
                                          :precision :f32})
        memory (:memory artifact)
        data-base (long (:data-base memory))
        data (:data-layout memory)
        entry (get data :tbl)]
    (is (zero? (mod data-base 8)) "the data directory starts aligned")
    (is (= 2 (:data-count memory)))
    (is (= 16 (get-in memory [:regions :data :bytes]))
        "two eight-byte directory entries, and no buffer reservation")
    (is (= data-base (:directory-offset entry)))
    (is (= (+ data-base 8) (:directory-offset (get data :work))))
    (is (= 0 (:index entry)))
    (is (= 1 (:element-bytes (get data :tbl))) "a `u8` entry is one byte")
    (is (= 4 (:element-bytes (get data :work))) "an `i32` entry is four bytes")
    (is (= (+ data-base 16) (:data-buffer-start memory))
        "a host may place its first buffer right above the directory")
    (is (= (+ data-base 16) (:required-bytes memory))
        "the static requirement stops at the directory")
    ;; Every static region must sit below the directory, or a buffer placed
    ;; above it could not be reached without moving them.
    (doseq [[region-name region] (dissoc (:regions memory) :data :controls)]
      (let [end (+ (long (or (:offset region) 0)) (long (or (:bytes region) 0)))]
        (is (<= end data-base)
            (str "the " (name region-name) " region ends below the data directory"))))))

(deftest js-compiles-a-data-process
  ;; The JS emitter must lower the data ops and expose `setBuffer`; this is the
  ;; JVM half of the browser check.
  (let [artifact (dsp/compile #'data-sum {:entry :process :target :js
                                          :precision :f32})]
    (is (= :js (:target artifact)))
    (is (re-find #"setBuffer" (:source artifact)))))
