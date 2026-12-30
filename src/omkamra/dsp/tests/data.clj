(ns omkamra.dsp.tests.data
  "External typed data buffers (Ext 1, P1a).

  The interpreter is the oracle for Ext 1: it holds host-uploaded typed regions
  in its instance context, reads them with `data-load`, queries them with
  `data-length`, and writes read-write ones with `data-store`. The code-generation
  targets are refused until their own upload paths land (P1b/P1c)."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.dsp :as dsp]))

(dsp/defn data-sum
  "Sum three `u8` entries, add the region length, and echo it from `:work`."
  {:process {:input false
             :data [{:name :tbl :type :u8 :capacity 4}
                    {:name :work :type :i32 :capacity 4 :access :read-write}]}}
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
             :data [{:name :tbl :type :u8 :capacity 1}]}}
  []
  (int->float (data-load :nope 0)))

(dsp/defn writes-read-only
  "Stores into a region declared read-only."
  {:process {:input false
             :data [{:name :tbl :type :u8 :capacity 1}]}}
  []
  (data-store :tbl 0 1)
  0.0)

(defn- interpreter-artifact []
  (dsp/compile #'data-sum {:entry :process :target :interpreter :precision :f32}))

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

(deftest data-buffers-are-gated-on-the-unserved-targets
  ;; `:js` serves data since P1b, `:wasm` since P1c; only `:jvm` is still gated.
  (doseq [target [:jvm]]
    (testing (name target)
      (is (thrown-with-msg?
           clojure.lang.ExceptionInfo #"cannot serve the requested options"
           (dsp/compile #'data-sum {:entry :process :target target
                                    :precision :f32}))))))

(deftest wasm-compiles-a-data-process
  ;; The Wasm emitter must lower the data ops and expose a data region; this is
  ;; the JVM half of the browser check.
  (let [artifact (dsp/compile #'data-sum {:entry :process :target :wasm
                                          :precision :f32})]
    (is (= :wasm (:target artifact)))
    (is (some? (get-in artifact [:memory :regions :data])))
    (is (= 4 (get-in artifact [:memory :data-layout :tbl :capacity])))
    (is (re-find #"i32\.load8_u" (:wat artifact)))
    (is (re-find #"i32\.store" (:wat artifact)))))

(deftest js-compiles-a-data-process
  ;; The JS emitter must lower the data ops and expose `setBuffer`; this is the
  ;; JVM half of the browser check.
  (let [artifact (dsp/compile #'data-sum {:entry :process :target :js
                                          :precision :f32})]
    (is (= :js (:target artifact)))
    (is (re-find #"setBuffer" (:source artifact)))))
