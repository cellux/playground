(ns omkamra.dsp.tests.records
  "`dsp/defstruct`-typed record and record-array parameters (`§3.2`).

  A helper `dsp/defn` may take `{:name p :struct s}` (one record) or
  `{:name vs :struct [s]}` (an array of them). The linker and lowering bind the
  parameter to a *view* of the entry process's own state, chosen by the call
  site's argument: a record, an array, an element via `record-at`, or a nested
  sub-record. The view keeps the entry's absolute arena offsets, so the four
  backends need no storage change, and call sites that share a view share one
  specialization."
  (:require [clojure.test :refer [deftest is]]
            [omkamra.dsp :as dsp]))

(defn- render
  ([artifact frames] (render artifact frames []))
  ([artifact frames controls]
   (let [out (float-array frames)]
     (dsp/process! artifact {:output out :frames frames
                             :sample-rate 48000.0 :controls controls})
     (vec out))))

(defn- refusal
  "The `ex-message` and `ex-data` of compiling `definition`, or `::no-throw`."
  [definition]
  (try
    (dsp/compile definition {:target :interpreter :entry :process})
    ::no-throw
    (catch clojure.lang.ExceptionInfo failure
      [(ex-message failure) (dissoc (ex-data failure) :dsp/source :dsp/path :form)])))

(defn- definition-ids
  [artifact]
  (set (keys (get-in artifact [:ir :definitions]))))

;; ---------------------------------------------------------------------------
;; Shapes
;; ---------------------------------------------------------------------------

(dsp/defstruct lfo-state
  [phase rate])

(dsp/defstruct voice-state
  [{:name lfo :struct lfo-state}
   {:name gain :type :float :init 0.0}])

(dsp/defstruct other-state
  [level])

;; ---------------------------------------------------------------------------
;; A single record parameter
;; ---------------------------------------------------------------------------

(dsp/defn advance-lfo
  "Reads and writes one `lfo-state` record passed by the caller."
  {:return-type :float}
  [{:name l :struct lfo-state}]
  (let [next-rate (+ (:rate l) 1.0)]
    (do (set! (:rate l) next-rate)
        next-rate)))

(dsp/defn advance-voice
  "A record whose struct embeds another struct, addressed by nested path."
  {:return-type :float}
  [{:name v :struct voice-state}]
  (let [rate (+ (get-field v :lfo :rate) 1.0)]
    (do (set-field! v :lfo :rate rate)
        (set-field! v :gain (+ (:gain v) 10.0))
        (+ rate (:gain v)))))

(dsp/defn single-entry
  {:state [{:name counter :struct lfo-state}]
   :process {:input false :controls []}}
  []
  (advance-lfo counter))

(deftest a-single-record-parameter-reads-and-writes-entry-state
  (doseq [target [:interpreter :jvm]]
    (let [artifact (dsp/compile #'single-entry
                                {:target target :entry :process :precision :f32})]
      (is (= [1.0 2.0 3.0 4.0] (render artifact 4))
          (str (name target) ": each call read and advanced the entry's record")))))

(dsp/defn advance-voice-entry
  {:state [{:name voice :struct voice-state}]
   :process {:input false :controls []}}
  []
  (advance-voice voice))

(deftest a-nested-sub-record-parameter-reads-and-writes
  (doseq [target [:interpreter :jvm]]
    (let [artifact (dsp/compile #'advance-voice-entry
                                {:target target :entry :process :precision :f32})]
      (is (= [11.0 22.0] (render artifact 2))
          (str (name target) ": the nested sub-record advanced")))))

(dsp/defn distinct-roots-entry
  {:state [{:name a :struct lfo-state} {:name b :struct lfo-state}]
   :process {:input false :controls []}}
  []
  (+ (advance-lfo a) (advance-lfo b)))

(deftest distinct-roots-emit-distinct-specializations
  (let [artifact (dsp/compile #'distinct-roots-entry
                              {:target :interpreter :entry :process :precision :f32})]
    (is (= [2.0 4.0] (render artifact 2)))
    (is (= #{(symbol "omkamra.dsp.tests.records/advance-lfo$spec0")
             (symbol "omkamra.dsp.tests.records/advance-lfo$spec1")}
           (definition-ids artifact))
        "the two distinct roots are two specializations")))

;; ---------------------------------------------------------------------------
;; Record arrays, record-at, and a dynamic element index
;; ---------------------------------------------------------------------------

(dsp/defn advance-array-lfo
  "The same read/write as `advance-lfo`, but reached through an array element."
  {:return-type :float}
  [{:name l :struct lfo-state}]
  (let [next-rate (+ (:rate l) 1.0)]
    (do (set! (:rate l) next-rate)
        next-rate)))

(dsp/defn dynamic-index-entry
  {:state [{:name voices :struct voice-state :size 2}]
   :process {:input false :controls [{:name chn :type :int}]}}
  [chn]
  (advance-array-lfo (get-field voices chn :lfo)))

(deftest a-dynamic-element-index-addresses-the-right-array-slot
  (let [artifact (dsp/compile #'dynamic-index-entry
                              {:target :interpreter :entry :process :precision :f32})]
    (is (= [1.0 2.0] (render artifact 2 [0])))
    (is (= [1.0 2.0] (render artifact 2 [1])))
    (is (= 1 (count (definition-ids artifact)))
        "one array root means one specialization, whatever the index expression")))

(dsp/defn two-elements-entry
  {:state [{:name voices :struct voice-state :size 2}]
   :process {:input false :controls []}}
  []
  (+ (advance-array-lfo (get-field voices 0 :lfo))
     (advance-array-lfo (get-field voices 1 :lfo))))

(deftest two-constant-elements-share-one-specialization
  (let [artifact (dsp/compile #'two-elements-entry
                              {:target :interpreter :entry :process :precision :f32})]
    (is (= [2.0 4.0] (render artifact 2)))
    (is (= 1 (count (definition-ids artifact)))
        "the two constant elements reuse one specialized callable")))

(dsp/defn record-at-entry
  {:state [{:name voices :struct voice-state :size 2}]
   :process {:input false :controls []}}
  []
  (+ (advance-voice (record-at voices 0))
     (advance-voice (record-at voices 1))))

(deftest record-at-addresses-a-whole-array-element
  (let [artifact (dsp/compile #'record-at-entry
                              {:target :interpreter :entry :process :precision :f32})]
    (is (= [22.0 44.0] (render artifact 2)))
    (is (= 1 (count (definition-ids artifact))))))

;; ---------------------------------------------------------------------------
;; copy-record!
;; ---------------------------------------------------------------------------

(dsp/defn copy-voice
  {:return-type :float}
  [{:name dst :struct voice-state} {:name src :struct voice-state}]
  (do (copy-record! dst src) (get-field dst :gain)))

(dsp/defn pair-copy-entry
  {:state [{:name voices :struct voice-state :size 2}]
   :process {:input false :controls []}}
  []
  (do (set-field! voices 1 :gain 7.0)
      (copy-voice (record-at voices 0) (record-at voices 1))))

(deftest two-argument-copy-record-assigns-a-whole-record
  (doseq [target [:interpreter :jvm]]
    (let [artifact (dsp/compile #'pair-copy-entry
                                {:target target :entry :process :precision :f32})]
      (is (= [7.0 7.0] (render artifact 2))
          (str (name target) ": the source record reached the target")))))

(dsp/defn array-copy
  {:return-type :float}
  [{:name vs :struct [voice-state]}]
  (do (copy-record! vs 1 vs 0) (get-field vs 1 :gain)))

(dsp/defn array-copy-entry
  {:state [{:name voices :struct voice-state :size 2}]
   :process {:input false :controls []}}
  []
  (do (set-field! voices 0 :gain 5.0)
      (array-copy voices)))

(deftest four-argument-copy-record-assigns-array-records
  (doseq [target [:interpreter :jvm]]
    (let [artifact (dsp/compile #'array-copy-entry
                                {:target target :entry :process :precision :f32})]
      (is (= [5.0 5.0] (render artifact 2))
          (str (name target) ": one array record copied to another")))))

(dsp/defn ^:inline next-index
  {:return-type :int}
  [{:name x :type :int}]
  (+ x 1))

(dsp/defn array-field-index-caller
  {:state [{:name t :fields [{:name :arr :type :float :size 4}]}]
   :process {:input false :controls []}}
  []
  (do (set-field! t :arr (next-index 1) 9.0)
      (get-field t :arr (next-index 1))))

(deftest an-inlined-call-inside-an-element-index-is-expanded
  ;; The element index is an expression like any other, so a calling target must
  ;; inline a call inside it too — otherwise the definition it named is gone from
  ;; `:definitions` and the element index addresses a call that no longer exists.
  (doseq [target [:jvm :js :wasm]]
    (is (empty? (definition-ids
                  (dsp/compile #'array-field-index-caller
                               {:target target :entry :process :precision :f32})))
        (str (name target) " inlined the element-index call away")))
  (is (= [9.0 9.0]
         (render (dsp/compile #'array-field-index-caller
                              {:target :jvm :entry :process :precision :f32})
                 2))))

;; ---------------------------------------------------------------------------
;; Every target lowers
;; ---------------------------------------------------------------------------

(deftest a-record-parameter-call-lowers-on-every-target
  (doseq [target [:interpreter :jvm :js :wasm]]
    (is (some? (dsp/compile #'two-elements-entry
                            {:target target :entry :process :precision :f32}))
        (str (name target) " lowered the record-parameter call"))))

;; ---------------------------------------------------------------------------
;; Refusals
;; ---------------------------------------------------------------------------

(dsp/defn self-state-callee
  "A record-parameter callee may not also declare its own state."
  {:state [{:name own :struct lfo-state}]
   :return-type :float}
  [{:name l :struct lfo-state}]
  (:rate l))

(dsp/defn self-state-entry
  {:state [{:name counter :struct lfo-state}]
   :process {:input false :controls []}}
  []
  (self-state-callee counter))

(deftest a-record-parameter-callee-may-not-declare-its-own-state
  (let [[message data] (refusal #'self-state-entry)]
    (is (re-find #"cannot declare its own state" message))
    (is (= :invalid-definition (:dsp/error data)))))

(dsp/defn stateful-callee
  {:state [{:name previous :type :float :init 0.0}]
   :process {:controls [{:name coefficient}]}}
  [sample coefficient]
  (+ sample (* coefficient previous)))

(dsp/defn calls-stateful
  {:return-type :float}
  [{:name l :struct lfo-state}]
  (stateful-callee (:rate l) 0.5))

(dsp/defn stateful-entry
  {:state [{:name counter :struct lfo-state}]
   :process {:input false :controls []}}
  []
  (calls-stateful counter))

(deftest a-record-parameter-callee-may-not-call-a-stateful-module
  (let [[message data] (refusal #'stateful-entry)]
    (is (re-find #"cannot call a stateful module" message))
    (is (= :invalid-definition (:dsp/error data)))))

(dsp/defn record-returning-callee
  "A record-parameter callee may not return a record."
  {:return-type omkamra.dsp.tests.records/other-state}
  [{:name l :struct lfo-state}]
  {:level (:rate l)})

(dsp/defn record-return-entry
  {:state [{:name counter :struct lfo-state}]
   :process {:input false :controls []}}
  []
  (let [r (record-returning-callee counter)]
    (:level r)))

(deftest a-record-parameter-callee-may-not-return-a-record
  (let [[message data] (refusal #'record-return-entry)]
    (is (re-find #"must return a scalar" message))
    (is (= :invalid-definition (:dsp/error data)))))

(dsp/defn wrong-struct-callee
  {:return-type :float}
  [{:name l :struct lfo-state}]
  (:rate l))

(dsp/defn wrong-struct-entry
  {:state [{:name other :struct other-state}]
   :process {:input false :controls []}}
  []
  (wrong-struct-callee other))

(deftest a-wrong-struct-argument-is-refused
  (let [[message data] (refusal #'wrong-struct-entry)]
    (is (re-find #"does not match the parameter" message))
    (is (= :invalid-definition (:dsp/error data)))))

(deftest a-malformed-struct-parameter-is-refused
  (doseq [bad ['[] '[lfo-state lfo-state]]]
    (let [[message _] (refusal
                       {:dsp/kind :function
                        :name 'bad
                        :params [{:name 'p :struct bad}]
                        :return-type :float
                        :body '[0.0]})]
      (is (re-find #"must name a struct" (str message)) (pr-str bad)))))

(dsp/defn write-lfo
  {:return-type :float}
  [{:name l :struct lfo-state}]
  (do (set! (:rate l) 1.0)
      (:rate l)))

(dsp/defn constant-array-entry
  {:state [{:name voices :struct lfo-state :size 2 :constant true}]
   :process {:input false :controls []}}
  []
  (write-lfo (record-at voices 0)))

(deftest a-constant-record-parameter-is-read-only
  (let [[message data] (refusal #'constant-array-entry)]
    (is (re-find #"read-only" message))
    (is (= :invalid-definition (:dsp/error data)))))

(dsp/defn record-at-as-value
  "`record-at` is only meaningful in a record argument position."
  {:return-type :float}
  [{:name vs :struct [lfo-state]}]
  (record-at vs 0))

(dsp/defn record-at-value-entry
  {:state [{:name voices :struct lfo-state :size 2}]
   :process {:input false :controls []}}
  []
  (record-at-as-value voices))

(deftest record-at-outside-a-record-argument-is-refused
  (let [[message _] (refusal #'record-at-value-entry)]
    (is (not= ::no-throw message))))
