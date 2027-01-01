(ns omkamra.dsp.tests.suite
  "Every DSP test, and the three target suites a release is decided on.

  Two shapes live here, and they answer different questions.

  **The gate.** `run-all!` runs the JVM suite and the page *once each* and reports
  three target verdicts: the JVM suite's, and the JavaScript and Wasm ones read as
  partitions of that one page run. It is the call a change owes — a failure
  anywhere is a failure, and each target's is named as its own. There is one gate,
  deliberately: two calls that cost the same and differ only in the shape of their
  report is a choice nobody should have to make (`D133`).

  **The halves.** `run-jvm` is the JVM suite as a `clojure.test` summary and
  `run-browser` is the browser conformance suite. They are what to reach for on
  their own, and `run-browser` is where narrowing belongs (`:only` a case or a
  check): a narrowed page run has no whole partition to read, so it is a half's
  business rather than the gate's. `parity` is the four-target table.

  `omkamra.dsp.harness.suites` is where each target's membership lives, and
  `harness.suites.{jvm,js,wasm}/run!` run one target's own checks narrowed."
  (:require [omkamra.dsp.harness.browser :as browser]
            [omkamra.dsp.harness.conformance :as conformance]
            [omkamra.dsp.harness.suites :as suites]
            [omkamra.dsp.harness.suites.browser :as suites.browser]
            [omkamra.dsp.harness.suites.jvm :as suites.jvm]
            [omkamra.dsp.harness.suites.js :as suites.js]
            [omkamra.dsp.harness.suites.wasm :as suites.wasm]
            [omkamra.dsp.tests.automation]
            [omkamra.dsp.tests.block]
            [omkamra.dsp.tests.combinators]
            [omkamra.dsp.tests.compare]
            [omkamra.dsp.tests.composition]
            [omkamra.dsp.tests.conformance]
            [omkamra.dsp.tests.data]
            [omkamra.dsp.tests.struct-data]
            [omkamra.dsp.tests.debug]
            [omkamra.dsp.tests.descriptor]
            [omkamra.dsp.tests.error]
            [omkamra.dsp.tests.equivalence]
            [omkamra.dsp.tests.harness]
            [omkamra.dsp.tests.interpreter]
            [omkamra.dsp.tests.control]
            [omkamra.dsp.tests.void]
            [omkamra.dsp.tests.update-field]
            [omkamra.dsp.tests.constants]
            [omkamra.dsp.tests.structs]
            [omkamra.dsp.tests.records]
            [omkamra.dsp.tests.macros]
            [omkamra.dsp.tests.ir]
            [omkamra.dsp.tests.js]
            [omkamra.dsp.tests.jvm]
            [omkamra.dsp.tests.library]
            [omkamra.dsp.tests.linker]
            [omkamra.dsp.tests.literals]
            [omkamra.dsp.tests.memory]
            [omkamra.dsp.tests.modulation]
            [omkamra.dsp.tests.numbers]
            [omkamra.dsp.tests.offline]
            [omkamra.dsp.tests.process]
            [omkamra.dsp.tests.instance]
            [omkamra.dsp.tests.reference]
            [omkamra.dsp.tests.refusals]
            [omkamra.dsp.tests.sequencer]
            [omkamra.dsp.tests.sharing]
            [omkamra.dsp.tests.source-reader]
            [omkamra.dsp.tests.suites]
            [omkamra.dsp.tests.synth]
            [omkamra.dsp.tests.telemetry]
            [omkamra.dsp.tests.vectors]
            [omkamra.dsp.tests.wasm]))

(def test-namespaces
  "The namespaces the JVM suite runs, in the order a failure is worth reading.

  The list itself is `omkamra.dsp.harness.suites/jvm-namespaces`: the membership
  belongs with the other targets' memberships, not with the runner. This name
  stays because it is what callers and documentation already use."
  suites/jvm-namespaces)

(def suite-entrypoints
  "Each target's own `run!`, by suite id.

  `run-all!` reads its verdicts out of one page run and never calls these. They are
  here because a target's narrowed run is what to reach for when iterating on that
  target, and because requiring this namespace should put them in reach — a suite
  you cannot find is a suite nobody runs."
  {:jvm suites.jvm/run!
   :js suites.js/run!
   :wasm suites.wasm/run!})

(defn run-jvm
  "Run every DSP test namespace and return the result.

  `clojure.test`'s summary in its own vocabulary — `:test`, `:pass`, `:fail`,
  `:error` — plus `:passed?`: a half answers in the same shape whichever half it
  is, so a caller reports each as it came instead of reshaping it.

  This is the half that needs neither a browser nor a dev server. The other half
  is `run-browser`, and the gate that runs both is `run-all!`. It is
  `omkamra.dsp.harness.suites.jvm` with its verdict peeled off, so the JVM suite's
  budget arm runs here too: a suite that checked its budgets and a half that did
  not would be two answers to one question."
  []
  (:result (suites.jvm/run!)))

(defn run-browser
  "Run the browser conformance suite and return `browser/run!`'s result.

  That result is already the shape a half reports in — `:passed`, `:total`,
  `:results`, `:failures` and a boolean `:passed?` — so this adds nothing to it.

  Separate from `run-jvm` because it needs a browser and a dev server, and a
  green JVM run says nothing about either. Options are `browser/run!`'s — `:only`
  and `:views` — so one case can be looked at while the rest stays out of the way."
  ([] (run-browser {}))
  ([options] (browser/run! options)))

(defn parity
  "The four-target parity table, in one call.

  Builds the interpreter and JVM rows from the catalog and the JavaScript and Wasm
  rows from a browser run of the same catalog, then reports what the four targets
  proved *together*: `{:cases n :coverage {...} :gaps [...]}`, where a gap is a
  declared target a row never reached — a mismatch or a case that did not run.
  `:passed?` is true only when the browser suite passed and no row has a gap. The
  JVM *test* namespaces are `run-jvm`'s business, not this report's.

  With no argument it runs the browser suite itself; pass a result from
  `browser/run!` to reuse one that already ran. This is the check to make before a
  phase that changes a target's code path: it answers whether a target is behind,
  for every case at once, which a green test run cannot, because a case that passed
  and a case that never ran are equally green.

  The reads are the ones `TESTING.md` documents one target at a time;
  `conformance/coverage` and `conformance/parity` are the same functions over the
  same rows."
  ([] (parity (browser/run!)))
  ([browser-result]
   (let [rows (into (vec (conformance/case-rows)) (browser/case-rows browser-result))
         {:keys [cases gaps]} (conformance/parity rows)]
     {:cases cases
      :coverage (conformance/coverage rows)
      :gaps gaps
      :passed? (and (browser/passed? browser-result) (empty? gaps))})))

(defn- reported-half
  "A half as it is reported: its own result, or a timeout in its place. Carries
  `:passed?`, because a half that never finished did not pass."
  [half]
  (if (= ::timeout half) {:timeout true :passed? false} half))

(defn coverage-failures
  "A coverage reading as `[[half name detail] ...]`, empty when it adds up.

  `run-all!`'s whole-run reading is where the partition is checked, and this is
  what it reports when it does not add up: a check no target owns, a check claimed
  twice, or a needle that names nothing is a failure with the reading in its
  detail, not a statistic. The per-arm verdicts read their own subset the same way
  (`omkamra.dsp.harness.suites.browser/verdict`)."
  [half coverage]
  (when-not (:total? coverage)
    [[half "suite coverage"
      (str "unowned " (pr-str (:unowned coverage))
           ", doubled " (pr-str (:doubled coverage))
           ", stale " (pr-str (:stale coverage)))]]))

(defn run-all!
  "Run the three target suites, each with its own verdict, plus what none owns.

  This is the gate: the JVM suite and the page run *once each*, and read as three
  target verdicts — each with its own rows, its own coverage reading and its own
  budgets, reported whether or not the others passed. That is the question a
  release is decided on, and `omkamra.dsp.harness.suites` is where each target's
  share of the page is defined.

  Options:

  - `:timeout`     milliseconds to wait for the JVM suite (default 30 minutes); the
    page run's readiness timeout is spent inside its own 60s default;
  - `:run-timeout` milliseconds the page run itself may take (default 120000), the
    bound that matters when a check hangs rather than fails.

  **One page run, three verdicts.** The two browser arms are *partitions* of one
  full run, not two runs of it, because the checks they hold in common are most of
  them: the shared group is 31 of a browser suite's 48 or 51 rows, and a full run
  is 69. Running each arm's own selection would run 100 rows to cover 69 checks,
  take 100 rows' worth of wall clock, and need three browsers — for verdicts that
  the one result already contains. `suites/arm-result` reads each arm's share out,
  and `suites.browser/verdict` makes the same verdict from it that `run!` makes
  from a run of that arm alone.

  The JVM suite still runs in a future: it needs no browser, so it costs nothing
  to overlap, and its 75 seconds disappear into the page run's 80.

  The report:

  - `:suites`    `{:jvm … :js … :wasm …}`, each suite's own verdict;
  - `:shared`    the umbrella arm's verdict — the checks no target owns, read out
    of the same page run;
  - `:parity`    the four-target table over that run, which is where the shared
    matrices are, so reading it needs no run of its own;
  - `:browser`   the whole page run, as `browser/run!` returned it — the arms are
    shares of it, so the result itself is what to feed a later reading
    (`parity`, `case-rows`, `check-names`);
  - `:coverage`  the partition read over the whole run: every check in exactly one
    group and no needle stale. This is where the totality claim is checked;
  - `:passed?`, `:seconds`, `:failures`   the summary: the page's own outcome, every
    suite's verdict, and every failure as `[suite name detail]` from whichever arm
    it came from. A run-level page failure is reported as `[:page …]`: it belongs to
    no arm's rows, and three verdicts making the same claim about it would be three
    reports of one thing."
  ([] (run-all! {}))
  ([{:keys [timeout run-timeout] :or {timeout 1800000}}]
   (let [started (System/nanoTime)
         jvm (future (suites.jvm/run!))
         page-started (System/nanoTime)
         page (browser/run! (cond-> {} run-timeout (assoc :run-timeout run-timeout)))
         page-seconds (/ (double (- (System/nanoTime) page-started)) 1.0e9)
         jvm (reported-half (deref jvm timeout ::timeout))
         arm (fn [suite-id]
               (suites.browser/verdict suite-id page
                                       (suites.browser/budgets suite-id page)
                                       (suites.browser/zero-alloc page)))
         suite-verdicts {:jvm jvm :js (arm :js) :wasm (arm :wasm)}
         shared (arm :umbrella)
         coverage (suites/coverage (browser/check-names page))
         parity (parity page)
         page-failures (filterv (fn [row] (suites/non-check-row? (:name row)))
                                (:results page))
         ;; A timed-out half has no failures to report, so it is named as itself.
         failures (into (vec (mapcat (fn [[suite-id verdict]]
                                       (if (:failures verdict)
                                         (:failures verdict)
                                         [[suite-id "(timed out)" nil]]))
                                     suite-verdicts))
                        (concat
                         (:failures shared)
                         (mapv (fn [row] [:page (:name row) (:detail row)]) page-failures)
                         (coverage-failures :suites coverage)
                         (when-not (:passed? parity)
                           ;; Parity has two ways to fail: a gap, or the run it read
                           ;; not passing. Naming the wrong one sends a reader
                           ;; looking for a target that is not behind.
                           [[:parity (if (seq (:gaps parity))
                                       "(a case did not reach a target)"
                                       "(the run parity read did not pass)")
                             (pr-str (:gaps parity))]])))
         report {:suites suite-verdicts
                 :shared shared
                 :browser page
                 :parity parity
                 :coverage coverage
                 :passed? (and (true? (:passed? page))
                               (true? (:passed? shared))
                               (true? (:total? coverage))
                               (true? (:passed? parity))
                               (every? true? (map :passed? (vals suite-verdicts))))
                 :seconds (/ (double (- (System/nanoTime) started)) 1.0e9)
                 :failures failures}]
     (println (format "=== page: %s/%s checks passed (%.1fs) ==="
                      (:passed page) (:total page) page-seconds))
     (doseq [[suite-id verdict] (sort-by (comp name key) (dissoc suite-verdicts :jvm))]
       (println (format "=== %s verdict: %s/%s rows passed, %s ==="
                        (name suite-id) (get-in verdict [:result :passed])
                        (get-in verdict [:result :total]) (:detail (:budgets verdict)))))
     (println (format "=== shared: %s/%s rows passed, %s ==="
                      (get-in shared [:result :passed]) (get-in shared [:result :total])
                      (:detail (:budgets shared))))
     (println (format "=== parity: %s cases, %s gaps (%s) ==="
                      (:cases parity) (count (:gaps parity))
                      (if (:passed? parity) "complete" "INCOMPLETE")))
     (println (format "=== suite coverage: %s checks, js %s, wasm %s, shared %s, umbrella %s, %s unowned ==="
                      (:checks coverage)
                      (get-in coverage [:groups :js]) (get-in coverage [:groups :wasm])
                      (get-in coverage [:groups :shared]) (get-in coverage [:groups :umbrella])
                      (count (:unowned coverage))))
     (doseq [[suite-id name detail] failures]
       (println (str "  " suite-id ": " name (when detail (str ": " detail)))))
     (println (format "=== %s (%.1fs) ==="
                      (if (:passed? report) "all three targets green" "FAILED")
                      (:seconds report)))
     (flush)
     report)))
