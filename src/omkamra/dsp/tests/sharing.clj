(ns omkamra.dsp.tests.sharing
  "Shared process state and external data from callees (Ext 3, P5a).

  External data buffers (Ext 1) are process-global, not per-call-site state, so a
  `dsp/defn` callee in the same compilation unit reads the entry's declared
  regions without a private copy. The callee is a real call — a `calls?` target
  keeps it in `:definitions` — which is what keeps a large engine modular without
  expanding it into the entry up to `inlining-statement-limit`.

  State sharing (P5b) is the other half of Ext 3 and is still to come."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.dsp :as dsp]))

(dsp/defn shared-sum
  "Reads the entry's shared data buffer at a constant index."
  [x]
  (+ x (int->float (data-load :tbl 0))))

(dsp/defn shared-store
  "Writes the entry's read-write data buffer and reads it back."
  [x]
  (do (data-store :work 0 5)
      (+ x (int->float (data-load :work 0)))))

(dsp/defn sharing-entry
  {:process {:input false
             :controls []
             :data [{:name :tbl :type :u8}
                    {:name :work :type :i32 :access :read-write}]}}
  []
  (shared-sum 1.0))

(dsp/defn sharing-store-entry
  {:process {:input false
             :controls []
             :data [{:name :work :type :i32 :access :read-write}]}}
  []
  (shared-store 2.5))

(dsp/defn unknown-from-callee
  "A callee naming a buffer the entry never declares."
  [x]
  (+ x (int->float (data-load :nope 0))))

(dsp/defn unknown-entry
  {:process {:input false
             :controls []
             :data [{:name :tbl :type :u8}]}}
  []
  (unknown-from-callee 0.0))

(defn- render
  [artifact frames]
  (let [out (float-array frames)]
    (dsp/process! artifact {:output out :frames frames
                            :sample-rate 48000.0 :controls []})
    (vec out)))

(deftest a-callee-reads-the-entrys-data-buffer
  (let [artifact (dsp/compile #'sharing-entry {:target :interpreter :entry :process})]
    (dsp/set-data! artifact :tbl (byte-array [10 20 30 40]))
    (is (= [11.0 11.0] (render artifact 2))
        "the callee saw the entry's uploaded region")))

(deftest a-callee-writes-the-entrys-data-buffer
  (let [work (int-array 4)
        artifact (dsp/compile #'sharing-store-entry
                              {:target :interpreter :entry :process})]
    (dsp/set-data! artifact :work work)
    (is (= [7.5 7.5] (render artifact 2)))
    (is (= 5 (aget work 0)) "the callee's store reached the host's region")))

(deftest a-data-reading-callee-is-called-not-inlined
  ;; The point of Ext 3: a callee that shares a region stays a call on a target
  ;; that emits one, so a large engine need not be expanded into its entry.
  ;; `:jvm` is not exercised: it does not serve external data buffers (Ext 1), so
  ;; a data-using process is refused there before this question is reached.
  (doseq [target [:js :wasm]]
    (let [artifact (dsp/compile #'sharing-entry {:target target :entry :process})]
      (is (= 1 (count (:definitions (:ir artifact))))
          (str (name target) " kept the callee rather than inlining it")))))

(deftest a-callee-cannot-name-an-undeclared-buffer
  (let [failure (try
                  (dsp/compile #'unknown-entry {:target :interpreter :entry :process})
                  nil
                  (catch clojure.lang.ExceptionInfo e (ex-data e)))]
    (is (= :invalid-definition (:dsp/error failure)))
    (is (= :nope (:data-id failure)))))

;; ---------------------------------------------------------------------------
;; Shared process-level state from callees (Ext 3, P5b)
;; ---------------------------------------------------------------------------

(dsp/defn ^:process-scoped bump-counter
  "Reads and writes the entry's `counter` state by name. A process-scoped callee
  is compiled against the entry's arena, so its call site passes base zero and it
  keeps no partition of its own."
  []
  (do (set! counter (+ counter 1))
      (int->float counter)))

(dsp/defn state-sharing-entry
  {:state [{:name counter :type :int :init 0}]
   :process {:input false :controls []}}
  []
  (bump-counter))

(deftest a-process-scoped-callee-shares-entry-state
  (doseq [target [:interpreter :jvm]]
    (let [artifact (dsp/compile #'state-sharing-entry
                                {:target target :entry :process})]
      (is (= [1.0 2.0 3.0 4.0] (render artifact 4))
          (str (name target) ": each call read and advanced the entry's counter")))))

(deftest a-process-scoped-callee-is-called-not-inlined
  (doseq [target [:js :wasm :jvm]]
    (let [artifact (dsp/compile #'state-sharing-entry
                                {:target target :entry :process})]
      (is (= 1 (count (:definitions (:ir artifact))))
          (str (name target) " kept the process-scoped callee rather than inlining it"))
      (is (true? (get-in artifact [:ir :definitions
                                   (first (keys (:definitions (:ir artifact))))
                                   :process-scoped]))))))

;; Refusals: the shapes that would make an absolute-index callee ambiguous.
(dsp/defn ^:process-scoped self-state
  {:state [{:name local :type :int :init 0}]}
  []
  (int->float local))

(dsp/defn process-scoped-with-state-entry
  {:state [{:name counter :type :int :init 0}]
   :process {:input false :controls []}}
  []
  (self-state))

(dsp/defn ^:process-scoped bump-twice
  "A process-scoped callee calling another one. Both address the entry's arena
  at base zero, which is what lets a process-scoped engine have a call graph
  rather than a flat fan-out from the entry (D152)."
  []
  (+ (bump-counter) (bump-counter)))

(dsp/defn chained-sharing-entry
  {:state [{:name counter :type :int :init 0}]
   :process {:input false :controls []}}
  []
  (bump-twice))

(dsp/defn forgets-to-borrow
  "Names the entry's state without declaring state of its own and without
  borrowing the entry's — the shape a definition takes when it meant to be
  process-scoped and did not say so."
  []
  (int->float counter))

(dsp/defn forgetful-entry
  {:state [{:name counter :type :int :init 0}]
   :process {:input false :controls []}}
  []
  (forgets-to-borrow))

(dsp/defn forgets-to-borrow-a-field
  "The other shape: a *record* of the entry's, addressed by field."
  []
  (int->float (:count voices)))

(dsp/defn forgetful-field-entry
  {:state [{:name voices :size 2 :fields [{:name :count :type :int :init 0}]}]
   :process {:input false :controls []}}
  []
  (forgets-to-borrow-a-field))

(dsp/defn normal-caller
  [x]
  (bump-counter))

(dsp/defn nested-call-entry
  {:state [{:name counter :type :int :init 0}]
   :process {:input false :controls []}}
  []
  (normal-caller 0.0))

(defn- compile-failure
  [definition]
  (try
    (dsp/compile definition {:target :interpreter :entry :process})
    nil
    (catch clojure.lang.ExceptionInfo failure (ex-message failure))))

(deftest a-process-scoped-callee-may-not-declare-its-own-state
  (is (re-find #"own\s+state" (compile-failure #'process-scoped-with-state-entry))))

(deftest a-process-scoped-callee-may-be-called-from-another-one
  (let [artifact (dsp/compile #'chained-sharing-entry
                              {:target :interpreter :entry :process})]
    (is (= [3.0 7.0] (render artifact 2))
        "the nested callee and its callee read and advance the same entry state")))

(deftest a-process-scoped-callee-may-not-be-called-from-a-plain-one
  (is (re-find #"process entry or another process-scoped definition"
               (compile-failure #'nested-call-entry))))

(deftest a-callee-that-names-entry-state-without-borrowing-it-is-told-how
  ;; The name is unresolvable, and that is doubly confusing: the failure arrives
  ;; while compiling the *caller*, and the message says a local or a record is
  ;; missing when what is missing is `^:process-scoped`. Both shapes — a scalar
  ;; slot named bare, and a field of a record — now say which one it is.
  (testing "a scalar slot of the entry's, named bare"
    (let [message (compile-failure #'forgetful-entry)]
      (is (re-find #"unknown local" message))
      (is (re-find #"process-scoped" message)
          "the refusal names the marker that would borrow the entry's state")))
  (testing "a field of one of the entry's records"
    (let [message (compile-failure #'forgetful-field-entry)]
      (is (re-find #"requires a declared state record" message))
      (is (re-find #"process-scoped" message)))))
