(ns omkamra.dsp.tests.void
  "Side-effecting helpers with `{:return-type :void}` (P3/§3.4).

  A `:void` helper returns nothing and discards its tail; the point of the tests
  is that a call to it still *runs* in every position a call may appear — tail,
  `if` branch, `dotimes`/`while` body, inlined or not — and that a `:void` value
  used as one is refused. The observable state is the entry's own record, reached
  by a `^:process-scoped` helper, which is the only borrowed-state mechanism for
  helpers until record parameters land (P7)."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.dsp :as dsp]))

(dsp/defstruct void-state
  [{:name counter :type :int :init 0}])

(dsp/defn ^:process-scoped void-bump
  {:return-type :void}
  []
  (set! (:counter state) (+ (:counter state) 1)))

(dsp/defn ^:process-scoped ^:inline inline-bump
  {:return-type :void}
  []
  (set! (:counter state) (+ (:counter state) 1)))

(dsp/defn ^:process-scoped inc-and-return
  {:return-type :int}
  []
  (set! (:counter state) (+ (:counter state) 1))
  (:counter state))

;; A `:void` body whose *tail* is a call to a value-returning helper: the call has
;; to run even though its result is discarded, which is what the lowering's
;; discarded-call path exists for.
(dsp/defn ^:process-scoped void-tail-call
  {:return-type :void}
  []
  (inc-and-return))

(dsp/defn counter-entry
  {:state [{:name state :struct void-state}]
   :process {:input false :controls []}}
  []
  (void-bump)
  (int->float (:counter state)))

(dsp/defn inline-entry
  {:state [{:name state :struct void-state}]
   :process {:input false :controls []}}
  []
  (inline-bump)
  (int->float (:counter state)))

(dsp/defn tail-call-entry
  {:state [{:name state :struct void-state}]
   :process {:input false :controls []}}
  []
  (void-tail-call)
  (int->float (:counter state)))

(dsp/defn control-entry
  {:state [{:name state :struct void-state}]
   :process {:input false :controls []}}
  []
  (if (> (int->float (:counter state)) -1.0) (void-bump) (void-bump))
  (let [n 2]
    (dotimes [i n] (void-bump)))
  (while (< (:counter state) 5) (void-bump))
  (int->float (:counter state)))

(defn- run-process
  "Compile `definition` for `target` and render `frames`, returning the output."
  [definition target frames]
  (let [artifact (dsp/compile definition {:target target :entry :process})
        output (float-array frames)]
    (dsp/process! artifact {:input (float-array 0) :output output
                            :frames frames :controls []})
    (vec output)))

(deftest a-void-helper-runs-in-every-call-position
  (doseq [target [:interpreter :jvm]]
    (testing (name target)
      (is (= [1.0 2.0 3.0] (run-process counter-entry target 3)))
      (is (= [1.0 2.0] (run-process inline-entry target 2))
          "an inlined void helper still runs")
      (is (= [1.0] (run-process tail-call-entry target 1))
          "a value-returning tail call in a void body still runs")
      (is (= [5.0] (run-process control-entry target 1))
          "void calls run in if branches, dotimes bodies, and while bodies"))))

(dsp/defn float-declared-int-body
  {:return-type :float}
  [{:name x :type :int}]
  x)

(dsp/defn mismatch-caller
  {:return-type :float}
  [{:name sample :type :float}]
  (float-declared-int-body 1))

(deftest a-return-type-mismatch-names-the-callee
  ;; `DSP-T9`: the check runs over a helper's own body from its caller's compile,
  ;; so the refusal has to say which definition disagreed.
  (let [data (try (dsp/compile mismatch-caller {:target :jvm :entry :function})
                  nil
                  (catch clojure.lang.ExceptionInfo failure (ex-data failure)))]
    (is (= :invalid-definition (:dsp/error data)))
    (is (= 'omkamra.dsp.tests.void/float-declared-int-body
           (:dsp/definition data)))
    (is (= :float (:expected data)))
    (is (= :int (:actual data)))))

(deftest a-void-function-entry-is-refused
  (let [definition (dsp/fn {:return-type :void} [] (let [x 0] (set! x 1) 0))
        data (try (dsp/compile definition {:target :jvm :entry :function})
                  nil
                  (catch clojure.lang.ExceptionInfo failure (ex-data failure)))]
    (is (= :invalid-definition (:dsp/error data)))
    (is (= :function (:actual data)))))

(dsp/defn bad-value-entry
  {:state [{:name state :struct void-state}]
   :process {:input false :controls []}}
  []
  (let [y (void-bump)] y))

(deftest a-void-call-cannot-be-used-as-a-value
  (let [data (try (dsp/compile bad-value-entry {:target :jvm :entry :process})
                  nil
                  (catch clojure.lang.ExceptionInfo failure (ex-data failure)))]
    (is (= :invalid-definition (:dsp/error data))
        "a void call bound as a value is refused")))
