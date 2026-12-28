(ns omkamra.dsp.tests.refusals
  "The negative half of the vectors: what the language must refuse (P16).

  `omkamra.dsp.harness.vectors/refusals` is the table; this namespace is the JVM
  runner for it, and the completeness claim that makes it worth having — the
  taxonomy in `omkamra.dsp.error` is *closed*, so a table whose kinds are exactly
  that set says every kind a caller can see is reachable and pinned, rather than
  sampling a few.

  Every entry is reached the way a *caller* reaches its stage, not through an
  internal helper: `source/evaluate` for a source, `dsp/link` for a link,
  `dsp/compile` for everything above it, and the domain entry points
  (`validate-event`, `normalize-matrix`, `normalize-description`) for the three
  kinds outside compilation."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.dsp :as dsp]
            [omkamra.dsp.error :as error]
            [omkamra.dsp.event :as event]
            [omkamra.dsp.harness.compare :as compare]
            [omkamra.dsp.harness.vectors :as vectors]
            [omkamra.dsp.ir :as ir]
            [omkamra.dsp.modulation :as modulation]
            [omkamra.dsp.source :as source]
            [omkamra.dsp.synth :as synth]
            [omkamra.dsp.targets.js :as js-backend]))

(defn- data-of
  "The `ex-data` of what `f` throws, or `::no-throw`."
  [f]
  (try
    (f)
    ::no-throw
    (catch clojure.lang.ExceptionInfo failure (ex-data failure))
    (catch Throwable failure {:unclassified-host-error (str (type failure))})))

(defn- run-memory-refusal
  "Drive a compiled artifact into its memory refusal.

  The stage is a *runtime* one: the definition compiles, and the refusal is the
  artifact's own bounds check when it is handed an access it cannot serve."
  [{:keys [definition options frames controls input]}]
  (let [artifact (dsp/compile definition options)]
    (dsp/process! artifact {:input (float-array input)
                            :output (float-array 1)
                            :frames frames
                            :controls controls})))

(defn- evaluate-refusal
  "Reach one refusal the way its stage is reached and return the error data."
  [{:keys [stage input]}]
  (case stage
    :source (data-of #(source/evaluate (:source input)
                                       {:definition (:definition input)}))
    :link (data-of #(dsp/link (:definition input) (select-keys input [:definitions])))
    :compile (data-of #(dsp/compile (:definition input) (:options input)))
    :ir (data-of #(ir/validate-runtime-policy! (:form input)))
    :backend
    ;; A backend that fails the way a bug fails: not classified, so the stage's
    ;; boundary is the only thing that can make it a `:dsp/error`.
    (data-of #(with-redefs [js-backend/compile-artifact
                            (fn [_] (throw (RuntimeException. "refusal probe")))]
                (dsp/compile (:definition input) (:options input))))
    :event (data-of #(event/validate-event (:event input)))
    :matrix (data-of #(modulation/normalize-matrix (:matrix input)))
    :synth (data-of #(synth/normalize-description (:description input)))
    :memory (data-of #(run-memory-refusal input))))

(defn- context-mismatch
  [data context]
  (into {}
        (remove (fn [[key value]] (compare/matches? (get data key) value)))
        context))

(defn- refusal-mismatch
  "What is wrong with one refusal's answer, or nil when it is what it must be.

  The three questions in order: did it refuse at all, is it the kind written
  down, and does it carry the context written down. A `:unclassified?` entry
  asks the third question only, and asks that the kind be *absent*."
  [refusal]
  (let [data (evaluate-refusal refusal)
        id (:id refusal)]
    (cond
      (= data ::no-throw)
      (str id ": nothing was refused")

      (:unclassified? refusal)
      ;; The taxonomy is the authority on what counts as classified, not the
      ;; presence of the key: a stage that carried a made-up kind would be a worse
      ;; bug than one that carried none.
      (when (error/classified? data)
        (str id ": expected nothing classified, got " (:dsp/error data)))

      (not= (:kind refusal) (:dsp/error data))
      (str id ": expected " (:kind refusal) ", got " (:dsp/error data))

      :else
      (when-let [wrong (seq (context-mismatch data (:context refusal)))]
        (str id ": context " (pr-str (into {} wrong))
             " (error data: " (pr-str (select-keys data (keys (:context refusal)))) ")")))))

(deftest every-refusal-arrives-as-its-kind
  (doseq [refusal (vectors/refusals-for :jvm)]
    (testing (str (:id refusal))
      (let [mismatch (refusal-mismatch refusal)]
        (is (nil? mismatch) (str mismatch))))))

(deftest the-table-exercises-the-whole-taxonomy
  ;; The claim the table is *for*: the kinds a caller can see are a closed set,
  ;; and every member of it is refused by something here. A kind that no refusal
  ;; exercises is a kind whose context nobody has looked at.
  (let [covered (vectors/refused-kinds)
        missing (sort (remove covered error/kinds))
        extra (sort (remove error/kinds covered))]
    (is (empty? extra) (str "kinds that are not in the taxonomy: " (vec extra)))
    (is (empty? missing) (str "taxonomy kinds with no refusal: " (vec missing)))))

(deftest every-refusal-id-is-unique-and-known
  (is (= (count vectors/refusals)
         (count (distinct (map :id vectors/refusals)))))
  (doseq [refusal vectors/refusals]
    (is (contains? (set vectors/refusal-stages) (:stage refusal))
        (str (:id refusal) ": stage " (:stage refusal)))))

(deftest the-unclassified-entries-pin-refusals-that-have-no-kind
  ;; Two of these are memory refusals: real, with real context, and not on the
  ;; canonical envelope. Marking them `:unclassified?` keeps the table honest --
  ;; it asserts what happens rather than what should -- and classifying one later
  ;; has to be a deliberate edit here.
  (let [unclassified (filterv :unclassified? vectors/refusals)]
    (is (seq unclassified)
        "an `:unclassified?` case exists because the taxonomy cannot express it")
    (doseq [refusal unclassified]
      (is (nil? (:kind refusal)) (str (:id refusal) ": an unclassified refusal has no kind"))
      (is (seq (:context refusal))
          (str (:id refusal) ": an unclassified refusal still pins its data")))))

(deftest a-refusal-that-answers-wrongly-is-reported
  ;; The negative control for this table, kept as a test. A checker that only
  ;; ever sees correct answers is indistinguishable from one that checks nothing,
  ;; so a kind that is not the one written down has to come back as a mismatch --
  ;; with the expected and the actual both in the sentence.
  (let [refusal (vectors/refusal-by-id :refuse-option-unknown-value)
        wrong (assoc refusal :kind :invalid-definition)]
    (is (nil? (refusal-mismatch refusal)))
    (is (re-find #"expected :invalid-definition, got :unsupported-option"
                 (str (refusal-mismatch wrong))))
    (testing "and a refusal that does not refuse at all is one too"
      (is (re-find #"nothing was refused"
                   (str (refusal-mismatch (assoc refusal
                                                 :input {:definition {:dsp/kind :function
                                                                      :name 'refusal-gain
                                                                      :params [{:name 'sample
                                                                                :type :float}
                                                                               {:name 'amount
                                                                                :type :float}]
                                                                      :process
                                                                      {:input :sample
                                                                       :controls [{:name 'amount
                                                                                   :type :float}]}
                                                                      :return-type :float
                                                                      :body ['(* sample amount)]}
                                                         :options {:target :jvm}}))))))
    (testing "and a context key with the wrong value"
      (let [wrong (assoc-in refusal [:context :actual] :native)]
        (is (re-find #":actual :native" (str (refusal-mismatch wrong))))))))
