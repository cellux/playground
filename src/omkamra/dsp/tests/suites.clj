(ns omkamra.dsp.tests.suites
  "The three target suites' membership, as data — checked, not asserted.

  A release decision reads `omkamra.dsp.harness.suites`, so what it says has to be
  true of the page: every check in exactly one group, every needle naming
  something, each suite running its target's checks and the shared ones. Two
  guards, catching different failures:

  - `recorded-check-names` below is the page's vocabulary as it stood when this
    was written, and these tests read the partition against it. That catches an
    *inventory* change — a needle edited or dropped, a group claimed twice —
    without a browser;
  - the gate, `run-all!`, reads `suites/coverage` against a *live* page run,
    which catches the other direction: a check renamed in the page, leaving a
    needle that names nothing.

  Neither alone would do. A recorded list cannot notice a page that moved on, and
  a live reading cannot fail in a REPL with no browser."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.dsp.harness.bench :as bench]
            [omkamra.dsp.harness.suites :as suites]
            [omkamra.dsp.harness.suites.browser :as suites.browser]))

(def recorded-check-names
  "Every check a full browser run produced, in the order it produced them.

  A snapshot, deliberately: it is what the page said on 2026-12-31, and a test
  that has to be updated when the page's checks change is a test that makes the
  change visible. The count is what makes the partition checkable — 79 rows, in
  the order the page runs them."
  ["shared process matrix f32"
   "shared process matrix f64"
   "shared function matrix f32"
   "shared function matrix f64"
   "operator vectors f32"
   "operator vectors f64"
   "compiler equivalence"
   "source equivalence"
   "refusals"
   "reference instrument equivalence"
   "number formatting"
   "JavaScript pool host"
   "Wasm pool host"
   "JavaScript browser host assembly"
   "Wasm browser host assembly"
   "JavaScript lane delivery"
   "Wasm lane delivery"
   "JavaScript channel lane"
   "Wasm channel lane"
   "JavaScript voice lane delivery"
   "Wasm voice lane delivery"
   "JavaScript fused pool"
   "Wasm fused pool"
   "pool worklet"
   "pool worklet events"
   "pool worklet planar split"
   "pool worklet regions"
   "pool worklet lifecycle"
   "pool worklet connect"
   "pool worklet status"
   "pool worklet lane budget"
   "JavaScript stateless fused pool"
   "Wasm stateless fused pool"
   "JavaScript fused lane"
   "Wasm fused lane"
   "JavaScript fused reference voice"
   "Wasm fused reference voice"
   "JavaScript fused instrument"
   "Wasm fused instrument"
   "JavaScript shared parameter"
   "Wasm shared parameter"
   "JavaScript containment"
   "Wasm containment"
   "JavaScript instrument host"
   "Wasm instrument host"
   "JavaScript instrument compilation"
   "Wasm instrument compilation"
   "JavaScript post-mix lane"
   "JavaScript post-mix shared"
   "Wasm post-mix lane"
   "Wasm post-mix shared"
   "Wasm bus kernel initial state"
   "WAT bounded-loop module"
   "Wasm sin lookup table f32"
   "Wasm lookup table cos accuracy"
   "offline process runner (js)"
   "offline process runner (wasm)"
   "instance independence (js)"
   "instance independence (js)"
   "instance independence (wasm)"
   "instance independence (wasm)"
   "sample-accurate scheduling (js)"
   "sample-accurate scheduling (js)"
   "sample-accurate scheduling (wasm)"
   "sample-accurate scheduling (wasm)"
   "worker event transport"
   "JavaScript worklet status and reset"
   "JavaScript worklet parameters and lifecycle"
   "JavaScript native float->int"
   "JavaScript stereo event splitting"
   "JavaScript worklet disconnected input"
   "Wasm worklet status"
   "worklet event splitting with an input"
   "JavaScript fused worklet"
   "Wasm fused worklet"
   "Squint AudioWorklet adapter"
   "Squint AudioWorklet f64 adapter"
   "Wasm AudioWorklet adapter"
   "Wasm AudioWorklet f64 adapter"])

(defn- reading
  ([] (reading recorded-check-names))
  ([names] (suites/coverage names)))

(deftest the-groups-partition-the-pages-recorded-checks
  (let [{:keys [checks groups unowned doubled stale total?]} (reading)]
    (is (= 79 checks) "a full run is 79 checks")
    (is (= {:js 22 :wasm 22 :shared 34 :umbrella 1} groups)
        "the four groups, and they sum to the run")
    (is (= 79 (reduce + (vals groups))) "the groups are a partition, not a sample")
    (is (= [] unowned) "a check no group claims is a check nobody owns")
    (is (= [] doubled) "a check two groups claim is a needle that is too broad")
    (is (= {:groups {} :suites {}} stale) "no needle is left naming nothing")
    (is total?)))

(deftest every-suite-runs-its-target-and-the-shared-checks
  (let [{:keys [suites groups]} (reading)]
    (is (= {:jvm 0 :js 56 :wasm 56} suites)
        "a browser suite runs its target's group plus the shared one")
    (is (= 34 (get groups :shared)) "and the shared group is what both add")
    (is (= [:jvm :js :wasm] suites/suite-ids)
        "the suites a release reads, in the order it reads them")))

(deftest the-two-target-groups-do-not-overlap
  (let [js (filterv #(suites/claimed-by-group? :js %) recorded-check-names)
        wasm (filterv #(suites/claimed-by-group? :wasm %) recorded-check-names)]
    (is (= 22 (count js)))
    (is (= 22 (count wasm)))
    (is (empty? (filter (set js) wasm)) "no check is both targets' business")))

(deftest a-suite-selection-is-its-own-needles-and-nothing-else
  (is (= 15 (count (suites/selection :js))))
  (is (= 16 (count (suites/selection :wasm))))
  (is (= (into (vec suites/js-checks) suites/shared-checks)
         (suites/selection :js)))
  (is (empty? (suites/selection :jvm)) "the JVM suite has namespaces, not needles")
  (is (empty? (suites/namespace-list :js)) "and a browser suite has no namespaces"))

(deftest a-suite-reads-only-the-groups-it-was-asked-for
  ;; The umbrella's needle is not in a JS run, and neither is Wasm's. Reading a
  ;; suite's own run with every group would call both stale in every run, which is
  ;; how a reading stops being read.
  (let [js-run (filterv #(suites/claimed-by? :js %) recorded-check-names)
        full (suites/coverage js-run)
        own (suites/suite-coverage :js js-run)]
    (is (= 56 (count js-run)))
    (is (false? (:total? full)) "every group read would call the other targets stale")
    (is (seq (get-in full [:stale :groups])))
    (is (true? (:total? own)) "the suite's own reading adds up")
    (is (= 56 (get-in own [:suites :js])))))

(deftest a-check-no-group-claims-is-reported
  (let [{:keys [unowned total?]}
        (reading (conj recorded-check-names "a check nobody wrote down"))]
    (is (= ["a check nobody wrote down"] unowned))
    (is (false? total?))))

(deftest two-groups-claiming-one-check-is-reported
  ;; A name that reads as both targets — the shape a badly written needle makes.
  (let [{:keys [doubled total?]}
        (reading (conj recorded-check-names "Wasm JavaScript pool host"))]
    (is (= ["Wasm JavaScript pool host"] doubled))
    (is (false? total?))))

(deftest a-needle-naming-nothing-is-stale
  ;; `"WAT bounded-loop module"` names one row and nothing else, so removing that
  ;; row makes it stale — the needle, not the group. (Removing every Wasm-named
  ;; row would not: `"WAT ..."` does not contain "wasm", and `"Wasm "` is still
  ;; matching the shared adapter check's rows, which is the next test's subject.)
  (let [without-wat (remove #{"WAT bounded-loop module"} recorded-check-names)
        {:keys [stale unowned total?]} (reading without-wat)]
    (is (= ["WAT bounded-loop module"] (get-in stale [:groups :wasm]))
        "the needle that named it is named back")
    (is (contains? (get-in stale [:suites]) :wasm)
        "and the suite that runs it is named too")
    (is (= [] unowned) "while the row it named is simply gone")
    (is (false? total?))))

;;; Partitioning one run -------------------------------------------------------

(def ^:private a-page-run
  "A decoded page run, small enough to reason about: one JS check, one Wasm
  check, one shared check, and the page's own failure row."
  {:passed? false
   :passed 3
   :total 4
   :results [{:name "JavaScript pool host" :passed? true :detail nil}
             {:name "Wasm pool host" :passed? false :detail "mismatch at frame 3"}
             {:name "compiler equivalence" :passed? true :detail nil}
             {:name "selection" :passed? false :detail "no check matched [\"nope\"]"}]})

(deftest an-arm-reads-its-own-rows-out-of-a-run
  (let [js (suites/arm-result :js a-page-run)
        wasm (suites/arm-result :wasm a-page-run)
        shared (suites/arm-result :umbrella a-page-run)]
    (is (= ["JavaScript pool host" "compiler equivalence"] (mapv :name (:results js)))
        "its own group and the shared one, and nothing else")
    (is (= {:passed 2 :total 2} (select-keys js [:passed :total])))
    (is (true? (:passed? js)) "the Wasm row is not JS's to fail on")
    (is (= ["Wasm pool host" "compiler equivalence"] (mapv :name (:results wasm))))
    (is (= 1 (:passed wasm)))
    (is (false? (:passed? wasm)))
    (is (= ["mismatch at frame 3"] (mapv :detail (:failures wasm))))
    (is (= [] (:results shared)) "the umbrella owns no row of this run")))

(deftest a-run-level-failure-is-in-no-arms-share
  ;; The page reports its own trouble as a row named after no check. Three
  ;; verdicts must not each claim it, so it belongs to the run — which is why
  ;; `arm-result` leaves it out and `run-all!` reports it as `[:page …]`.
  (is (empty? (filter #(= "selection" (:name %))
                      (mapcat (fn [arm] (:results (suites/arm-result arm a-page-run)))
                              [:js :wasm :umbrella]))))
  (is (suites/non-check-row? "selection"))
  (is (suites/non-check-row? "browser suite"))
  (is (not (suites/non-check-row? "JavaScript pool host"))))

(def passing-zero-alloc
  "What a zero-allocation arm reports when it passes, in `harness.browser`'s shape.

  A fixture for the same reason the measurements are one: the numbers come from a
  real page run, and what these tests are about is what a verdict does with them."
  {:passed? true
   :engine {:product "HeadlessChrome/161.0.8219.4"}
   :scan {:js [] :wasm []}
   :figures [{:target :js :precision :f32 :adapter-allocation-count 0
              :control-allocation-count 20000 :bytes-per-block 4.6 :failures []}
             {:target :wasm :precision :f32 :adapter-allocation-count 0
              :control-allocation-count 20000 :bytes-per-block 9.5 :failures []}]
   :attachment {:types ["worklet"] :sessions 1 :worklets ["a"] :addressable? false}
   :failures []
   :detail "2 adapter render paths allocated 0 typed-array object(s) (the counter is exact)"})

(def browser-measurements
  "What a browser run measures, in the shape `harness.browser` reports it.

  A fixture rather than a run: these tests are about what the budget arm does with
  numbers, and a browser run is what the suites themselves are for. The numbers
  are the ones measured on this machine, inside the configured limits."
  {:js {:allocation-bytes 0.07 :latency-ms 3.5e-5 :throughput-per-second 2.86e7}
   :wasm {:allocation-bytes 0.15 :latency-ms 6.0e-5 :throughput-per-second 1.67e7}})

(defn- a-run
  "A decoded page run over the recorded vocabulary, with `failing` rows failed.

  The reading a verdict makes is against the *arm's* needles, so a fixture that
  does not carry every row an arm names reads as stale needles rather than as a
  verdict — which is the recorded vocabulary's whole point here."
  ([] (a-run #{}))
  ([failing]
   (let [rows (mapv (fn [check]
                      {:name check
                       :passed? (not (contains? failing check))
                       :detail (when (contains? failing check) "mismatch")})
                    recorded-check-names)]
     {:passed? (empty? failing)
      :passed (count (filterv :passed? rows))
      :total (count rows)
      :results rows})))

(deftest a-verdict-is-made-of-its-own-rows-its-reading-and-its-budgets
  (let [verdict (suites.browser/verdict :js (a-run)
                                        (bench/check-budgets! [:js] browser-measurements)
                                        passing-zero-alloc)]
    (is (true? (:passed? verdict)))
    (is (= 56 (:total (:result verdict))) "22 its own, 34 shared")
    (is (true? (:total? (:coverage verdict))))
    (is (= [] (:failures verdict))))
  (let [failing (a-run #{"Wasm pool host"})
        wasm (suites.browser/verdict :wasm failing
                                     (bench/check-budgets! [:wasm] browser-measurements)
                                     passing-zero-alloc)
        js (suites.browser/verdict :js failing
                                   (bench/check-budgets! [:js] browser-measurements)
                                   passing-zero-alloc)]
    (is (false? (:passed? wasm)))
    (is (= [[:wasm "Wasm pool host" "mismatch"]] (:failures wasm)))
    ;; The page failed, and the JS verdict is still the JS target's own: a row
    ;; another arm owns is that arm's to fail on, and the page's own failure is
    ;; `run-all!`'s to report. A verdict dragged down by rows it does not own
    ;; would answer "is this target releasable?" with somebody else's answer.
    (is (true? (:passed? js)))
    (is (= 56 (:total (:result js))))))

(deftest a-zero-alloc-failure-belongs-to-the-arm-that-owns-it
  ;; The runtime arm measures both browser targets in one run, and a verdict
  ;; narrows it to its own targets -- the wasm adapter's failure is the wasm arm's
  ;; to report, exactly as a row another arm owns is that arm's to fail on. The
  ;; umbrella arm runs both targets' shared checks, so it reports both.
  (let [wasm-failure {:passed? false
                      :limit 0.15
                      :figures []
                      :attachment {:types ["worklet"] :worklets ["a"]
                                   :addressable? false}
                      :failures [[:wasm :f32 "the adapter allocates 200 bytes per block"]]}
        js (suites.browser/verdict :js (a-run)
                                   (bench/check-budgets! [:js] browser-measurements)
                                   wasm-failure)
        wasm (suites.browser/verdict :wasm (a-run)
                                     (bench/check-budgets! [:wasm] browser-measurements)
                                     wasm-failure)]
    (is (true? (:passed? js)))
    (is (= [] (:failures js)))
    (is (false? (:passed? wasm)))
    (is (= [[:wasm "zero-alloc wasm/f32"
             "the adapter allocates 200 bytes per block"]]
           (:failures wasm)))))

(deftest a-run-that-measured-no-adapter-allocation-fails
  ;; A run started without the measurement reports no arm, and an arm nothing
  ;; measured has not passed -- the same rule the budgets follow.
  (let [verdict (suites.browser/verdict :js (a-run)
                                        (bench/check-budgets! [:js] browser-measurements)
                                        nil)]
    (is (false? (:passed? verdict)))
    (is (= [[:js "zero-alloc" "the run measured no adapter allocation"]]
           (:failures verdict)))))

;;; The one exclusion ----------------------------------------------------------

(deftest the-adapter-rows-belong-to-the-shared-check
  ;; `"Wasm "` and `"AudioWorklet"` both match `"Wasm AudioWorklet adapter"`. One
  ;; page check builds both targets' adapters, so the rows are the shared group's
  ;; — and the exclusion is what keeps the partition a partition.
  (let [adapters (filterv #(re-find #"AudioWorklet" %) recorded-check-names)]
    (is (= 4 (count adapters)))
    (is (every? #(= [:shared] (suites/claiming-groups %)) adapters)
        "all four, including the two whose name starts with Wasm")
    (is (suites/claimed-by-group? :wasm "Wasm fused pool")
        "and the exclusion is only about the adapters")))

;;; Budgets -------------------------------------------------------------------

(deftest the-configured-budgets-are-measured-and-met
  ;; The budgets in `budgets.edn` are real, and this is the arm that says so: each
  ;; one is measured by a sensor (`bench/sensors`) and the file's own limits hold.
  (testing "the JVM's, which this process can measure by itself"
    (let [{:keys [passed? checked warned unsupported failed detail]}
          (bench/check-budgets! [:jvm])]
      (is (true? passed?) (str "budgets: " detail))
      (is (= [] unsupported) "every configured budget has a sensor")
      (is (= [] failed))
      (is (seq checked) "and something was measured")
      (is (some (fn [[metric]] (= :allocation-bytes metric)) checked)
          "including the allocation the host paths are held to")
      (is (every? (fn [[_metric target _value _limit]] (= :jvm target)) checked))
      (is (every? (fn [[_metric target _value _limit]] (= :jvm target)) warned)
          "timing is a warning, and only the JVM's is measured here")))
  (testing "the browser targets', which need a run to measure them"
    (let [{:keys [passed? unsupported failed detail]} (bench/check-budgets!)]
      (is (false? passed?)
          "a budget nothing measured is not a budget that held")
      (is (= 6 (count unsupported)) "three metrics on each of two targets")
      (is (= [[:allocation-bytes :js "no-value"] [:allocation-bytes :wasm "no-value"]]
             failed)
          "the :fail entries fail the run; the timing ones are warnings")
      (is (re-find #"failed" detail))))
  (testing "and with a run's measurements they hold"
    (let [{:keys [passed? checked failed]}
          (bench/check-budgets! [:js :wasm] browser-measurements)]
      (is (true? passed?))
      (is (= [] failed))
      (is (= #{:js :wasm}
             (into #{} (map (fn [[_metric target _value _limit]] target)) checked))
          "both targets, and nothing else"))))

(deftest a-real-sensor-fails-a-tightened-limit
  ;; `PLAN.md` §7's acceptance criterion, with the *real* sensor rather than a
  ;; synthetic one: tighten a limit under what the JVM actually allocates and the
  ;; budget fails, naming the metric and the two numbers.
  (let [measured (:allocation-bytes (bench/jvm-process-measurement))]
    (is (number? measured) "the JVM reports what a block allocates")
    (testing "a limit under the measurement fails"
      (with-redefs [bench/read-budgets
                    (constantly {:allocation-bytes {:jvm {:limit (- measured 0.5)}}})]
        (let [{:keys [passed? failed]} (bench/check-budgets!)]
          (is (false? passed?))
          (is (= [[:allocation-bytes :jvm]] (mapv (fn [[metric target _reason]]
                                                    [metric target])
                                                  failed))))))
    (testing "and a limit over it holds"
      (with-redefs [bench/read-budgets
                    (constantly {:allocation-bytes {:jvm {:limit (+ measured 8.0)}}})]
        (is (true? (:passed? (bench/check-budgets!))))))))

(deftest a-tightened-browser-limit-fails
  ;; The same half of `PLAN.md` §7's acceptance criterion, on a target this
  ;; process cannot measure: the measurements that meet the configured limits
  ;; breach a tightened one, and the failure names metric and target.
  (with-redefs [bench/read-budgets
                (constantly {:allocation-bytes {:js {:limit 0.05}
                                                :wasm {:limit 0.05}}})]
    (let [{:keys [passed? failed]} (bench/check-budgets! [:js :wasm]
                                                         browser-measurements)]
      (is (false? passed?))
      (is (= [[:allocation-bytes :js] [:allocation-bytes :wasm]]
             (mapv (fn [[metric target _reason]] [metric target]) failed))))))

(deftest a-throughput-budget-is-a-floor
  ;; Throughput is the one metric whose bound is what a target has to keep *up*.
  ;; Written as a ceiling, a passing run reads as breached -- which is how the
  ;; first version of these budgets shipped, and why `:compare` exists.
  (with-redefs [bench/read-budgets
                (constantly {:throughput-per-second
                             {:js {:limit 1000 :mode :warn :compare :at-least}}})]
    (testing "above the floor is met"
      (is (= [[:throughput-per-second :js 5000 1000]]
             (:checked (bench/check-budgets! [:js] {:js {:throughput-per-second 5000}})))))
    (testing "below it is a breach"
      (is (= [[:throughput-per-second :js 5 1000]]
             (:warned (bench/check-budgets! [:js] {:js {:throughput-per-second 5}}))))))
  (testing "and a direction nothing understands is malformed"
    (with-redefs [bench/read-budgets
                  (constantly {:latency-ms {:js {:limit 1.0
                                                 :compare :sideways}}})]
      (is (= [[:latency-ms :js "malformed"]] (:failed (bench/check-budgets!)))))))

(deftest a-target-with-no-budgets-yet-says-so
  ;; `:interpreter` is one of the four targets the plan's budget vocabulary names,
  ;; and the one nothing is configured for yet: an arm asked for a target with no
  ;; entries says which target it found nothing for, rather than reporting the
  ;; absence of a budget as if it had one.
  (let [{:keys [passed? detail]} (bench/check-budgets! [:interpreter])]
    (is (true? passed?))
    (is (re-find #"no budgets for" detail))))

(deftest a-budget-with-no-sensor-fails
  ;; The point of the arm being *named*: a budget nothing measures must not pass
  ;; as if it had. Written against a target that will never have a sensor — every
  ;; real pair gets one eventually, and this property is about the ones that do
  ;; not — and against `read-budgets`, so it holds whatever `budgets.edn` says.
  (with-redefs [bench/read-budgets (constantly {:latency-ms {:gpu {:limit 1.0}}})]
    (let [{:keys [passed? unsupported failed detail]} (bench/check-budgets!)]
      (is (false? passed?))
      (is (= [[:latency-ms :gpu :no-sensor]] unsupported))
      (is (= [[:latency-ms :gpu "no-sensor"]] failed))
      (is (re-find #"1 of 1 budgets failed" detail)))))

(deftest an-unknown-metric-fails
  (with-redefs [bench/read-budgets (constantly {:vibes {:jvm {:limit 1.0}}})]
    (is (= [[:vibes :jvm "unknown-metric"]] (:failed (bench/check-budgets!))))))

(deftest a-malformed-entry-fails
  (with-redefs [bench/read-budgets (constantly {:latency-ms {:jvm 42}})]
    (is (= [[:latency-ms :jvm "malformed"]] (:failed (bench/check-budgets!))))))

(deftest a-warn-mode-breach-does-not-fail-the-run
  (with-redefs [bench/read-budgets (constantly {:latency-ms {:js {:limit 1.0 :mode :warn}}})
                bench/sensors {:latency-ms {:js (fn [_ _] 2.0)}}]
    (let [{:keys [passed? checked warned failed]} (bench/check-budgets!)]
      (is (true? passed?) "a warning is recorded, not enforced")
      (is (empty? checked))
      (is (= [[:latency-ms :js 2.0 1.0]] warned))
      (is (= [] failed)))))

(deftest a-breaching-measurement-fails-and-a-passing-one-does-not
  (with-redefs [bench/read-budgets (constantly {:latency-ms {:wasm {:limit 1.0}}})
                bench/sensors {:latency-ms {:wasm (fn [_ _] 2.0)}}]
    (let [{:keys [passed? checked failed]} (bench/check-budgets!)]
      (is (false? passed?))
      (is (= [] checked))
      (is (= [[:latency-ms :wasm "2.0 > 1.0"]] failed))))
  (with-redefs [bench/read-budgets (constantly {:latency-ms {:wasm {:limit 1.0}}})
                bench/sensors {:latency-ms {:wasm (fn [_ _] 0.5)}}]
    (let [{:keys [passed? checked failed]} (bench/check-budgets!)]
      (is (true? passed?))
      (is (= [[:latency-ms :wasm 0.5 1.0]] checked))
      (is (= [] failed))))
  ;; A sensor that cannot measure this run is unsupported, not zero.
  (with-redefs [bench/read-budgets (constantly {:latency-ms {:wasm {:limit 1.0}}})
                bench/sensors {:latency-ms {:wasm (fn [_ _] nil)}}]
    (is (= [[:latency-ms :wasm :no-value]] (:unsupported (bench/check-budgets!))))))

(deftest a-suite-checks-only-its-own-targets-budgets
  (with-redefs [bench/read-budgets (constantly {:latency-ms {:js {:limit 1.0}
                                                             :wasm {:limit 1.0}}})]
    (is (= [[:latency-ms :js :no-value]] (:unsupported (bench/check-budgets! [:js]))))
    (is (= [[:latency-ms :wasm :no-value]] (:unsupported (bench/check-budgets! [:wasm]))))
    (is (= [[:latency-ms :js :no-value] [:latency-ms :wasm :no-value]]
           (:unsupported (bench/check-budgets! [:js :wasm]))))))

;;; The entrypoints ------------------------------------------------------------

(deftest every-suite-has-the-half-it-should
  (is (= [:jvm] (:targets (get suites/suites :jvm))))
  (is (= [:js] (:targets (get suites/suites :js))))
  (is (= [:wasm] (:targets (get suites/suites :wasm))))
  (doseq [suite-id suites/suite-ids]
    (testing (name suite-id)
      (is (or (seq (suites/namespace-list suite-id))
              (seq (suites/selection suite-id)))
          "a suite runs something"))))
