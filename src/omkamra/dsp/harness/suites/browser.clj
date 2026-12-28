(ns omkamra.dsp.harness.suites.browser
  "Run one browser target suite, and read a verdict out of a run.

  Both browser entrypoints — `omkamra.dsp.harness.suites.js/run!` and
  `omkamra.dsp.harness.suites.wasm/run!` — are `run!` here, named for their
  target. Keeping the runner and the verdict in one place rather than duplicating
  them is what makes the verdicts comparable: the same reading, the same budget
  arm, the same failure shape.

  There are two ways to get a verdict, and they differ in what they run:

  - `run!` runs the arm's own checks in the page (`:only` its needles) — what to
    reach for when iterating on one target;
  - `verdict` reads an arm's share out of a run that already happened, which is
    what `omkamra.dsp.tests.suite/run-all!` does with one full page run. The
    shared checks are most of a browser suite's rows, so running them per target
    costs more than reading three verdicts out of one result."
  (:refer-clojure :exclude [run!])
  (:require [omkamra.dsp.harness.bench :as bench]
            [omkamra.dsp.harness.browser :as browser]
            [omkamra.dsp.harness.suites :as suites]))

(defn budgets
  "The budget reading an arm's verdict is made with: its own targets'."
  [suite-id]
  (bench/check-budgets! (suites/budget-targets suite-id)))

(defn verdict
  "An arm's verdict, read out of a decoded run.

  `result` is a `browser/run!` result — the arm's own run, or the full page run
  when `run-all!` partitions one — and `budgets` is `budgets` above.

  Three arms make the verdict, and all three have to hold:

  - the rows — `suites/arm-result`, the runs this arm owns out of the result, and
    whether they passed;
  - the reading — `suites/suite-coverage` over those rows' names, under
    `:coverage`, which fails when a check this arm names did not come back, or one
    it got back is claimed twice. A check the arm was never asked for is not
    stale, which is why the reading is told which groups the arm runs;
  - the budgets — under `:budgets`, which says \"no budgets configured\" until some
    are.

  The verdict is a map: `:suite`, `:passed?`, `:result` (the arm's rows, in
  `browser/run!`'s shape), `:coverage`, `:budgets`, and `:failures` as
  `[[arm name detail] ...]` — the rows that failed, a reading that did not add up,
  and each budget that failed, in one shape so a caller can flatten any number of
  verdicts. It carries no `:seconds`: a partitioned arm has no run of its own to
  have taken time."
  [suite-id result budgets]
  (let [own (suites/arm-result suite-id result)
        coverage (suites/suite-coverage suite-id (browser/check-names own))
        failures (into (mapv (fn [row] [suite-id (:name row) (:detail row)])
                             (:failures own))
                       (concat
                        (when-not (:total? coverage)
                          [[suite-id "suite coverage"
                            (str "unowned " (pr-str (:unowned coverage))
                                 ", doubled " (pr-str (:doubled coverage))
                                 ", stale " (pr-str (:stale coverage)))]])
                        (mapv (fn [[metric target reason]]
                                [suite-id (str "budget " (name metric) "/" (name target))
                                 (name reason)])
                              (:failed budgets))))]
    {:suite suite-id
     :passed? (and (true? (:passed? own))
                   (true? (:total? coverage))
                   (true? (:passed? budgets)))
     :result own
     :coverage coverage
     :budgets budgets
     :failures (vec failures)}))

(defn run!
  "Run the browser suite `suite-id` and report its own verdict.

  Options are `browser/run!`'s minus `:only`: a suite owns its selection, so a
  caller cannot narrow it out from under the coverage reading that checks it. The
  rest (`:timeout`, `:run-timeout`, `:headless`, `:server?`, `:views`) pass
  through.

  `verdict` says what the verdict is made of; this adds the run it is made from,
  and the wall clock, which only a run of its own has."
  ([suite-id] (run! suite-id {}))
  ([suite-id options]
   (let [started (System/nanoTime)
         result (browser/run! (assoc (dissoc options :only)
                                     :only (suites/selection suite-id)))
         report (-> (verdict suite-id result (budgets suite-id))
                    (assoc :seconds (/ (double (- (System/nanoTime) started)) 1.0e9)))]
     (println
      (format "=== %s suite: %s/%s checks passed, %s (%s) ==="
              (name suite-id) (get-in report [:result :passed]) (get-in report [:result :total])
              (:detail (:budgets report)) (format "%.1fs total" (:seconds report))))
     (flush)
     report)))
