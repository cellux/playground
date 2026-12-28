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
  "The budget reading an arm's verdict is made with: its own targets'.

  The run is passed through because a browser target's budget numbers come from
  the browser: the arm's verdict is read out of a run that measured them
  (`harness.browser`, under `:measurements`), and a run that did not has nothing
  to read, so its budgets fail rather than pass (`D134`)."
  [suite-id result]
  (bench/check-budgets! (suites/budget-targets suite-id) (:measurements result)))

(defn zero-alloc
  "The runtime zero-allocation reading an arm's verdict is made with.

  Read out of the run's own result, as the budgets are, because it is taken from
  *outside* the page: `harness.browser` measures the adapter's `process()` in the
  page but through the DevTools Protocol, which is the only way anything is measured
  about allocation at all. So it belongs to the run rather than to any row in it."
  [result]
  (:zero-alloc result))

(defn verdict
  "An arm's verdict, read out of a decoded run.

  `result` is a `browser/run!` result — the arm's own run, or the full page run
  when `run-all!` partitions one — and `budgets` and `zero-alloc` are the two above,
  read out of it.

  Four things make the verdict, and all four have to hold:

  - the rows — `suites/arm-result`, the runs this arm owns out of the result, and
    whether they passed;
  - the reading — `suites/suite-coverage` over those rows' names, under
    `:coverage`, which fails when a check this arm names did not come back, or one
    it got back is claimed twice. A check the arm was never asked for is not
    stale, which is why the reading is told which groups the arm runs;
  - the budgets — under `:budgets`, measured for the arm's own targets, which is
    why the run is handed to `budgets` above;
  - the runtime zero-allocation check — under `:zero-alloc`, narrowed to the arm's
    own targets for the same reason the rows are: a verdict answers *is this target
    releasable?*, and the wasm adapter's failure belongs to the wasm arm (and to the
    umbrella arm, which is the one that runs both targets' shared checks). A run
    that measured none is a failure: an arm nothing measured has not passed.

  The verdict is a map: `:suite`, `:passed?`, `:result` (the arm's rows, in
  `browser/run!`'s shape), `:coverage`, `:budgets`, and `:failures` as
  `[[arm name detail] ...]` — the rows that failed, a reading that did not add up,
  and each budget that failed, in one shape so a caller can flatten any number of
  verdicts. It carries no `:seconds`: a partitioned arm has no run of its own to
  have taken time."
  [suite-id result budgets zero-alloc]
  (let [own (suites/arm-result suite-id result)
        coverage (suites/suite-coverage suite-id (browser/check-names own))
        owned (set (suites/budget-targets suite-id))
        zero-failures (into []
                            (keep (fn [[target precision reason]]
                                    (when (contains? owned target)
                                      [suite-id (str "zero-alloc " (name target)
                                                     "/" (name precision))
                                       reason])))
                            (:failures zero-alloc))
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
                              (:failed budgets))
                        (when-not zero-alloc
                          [[suite-id "zero-alloc"
                            "the run measured no adapter allocation"]])
                        zero-failures))]
    {:suite suite-id
     ;; The zero-alloc arm is measured for both browser targets in one run, so the
     ;; arm's own verdict is its *share* of that arm -- no failure naming a target
     ;; this arm owns -- rather than the arm's global pass, which would make one
     ;; target's adapter failure fail the other target's verdict too.
     :passed? (and (true? (:passed? own))
                   (true? (:total? coverage))
                   (true? (:passed? budgets))
                   (some? zero-alloc)
                   (empty? zero-failures))
     :result own
     :coverage coverage
     :budgets budgets
     :zero-alloc zero-alloc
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
         report (-> (verdict suite-id result (budgets suite-id result)
                             (zero-alloc result))
                    (assoc :seconds (/ (double (- (System/nanoTime) started)) 1.0e9)))]
     (println
      (format "=== %s suite: %s/%s checks passed, %s (%s) ==="
              (name suite-id) (get-in report [:result :passed]) (get-in report [:result :total])
              (:detail (:budgets report)) (format "%.1fs total" (:seconds report))))
     (flush)
     report)))
