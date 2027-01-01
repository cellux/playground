(ns omkamra.dsp.harness.browser
  "Run the shared DSP conformance catalog in a real browser.

  The catalog lives in `omkamra.dsp.harness.catalog` (`.cljc`), so the same cases
  drive the interpreter/JVM suite in `omkamra.dsp.tests.*` and the browser
  JavaScript/Wasm suite in `omkamra.dsp.harness.testbed`.

  This namespace is the Clojure-side driver.  It starts the `:on-demand-http`
  system when needed (which also serves the Shadow page and starts its watcher),
  opens the `omkamra.dsp.harness.testbed` page in a headless browser through spel, and
  calls the page's programmatic `runConformance` hook.  The hook is installed
  by `omkamra.dsp.harness.testbed/init`; navigating with `?autorun=0` suppresses the
  page's own automatic run so the programmatic call is the only run.

  The result is a plain map: `{:passed? :passed :total :results}`.  Each entry
  in `:results` has `:name`, `:passed?`, and `:detail`; the shared matrices also
  carry `:targets` and a per-case `:cases` breakdown such as
  `{:case :gain :precision :f32 :javascript true :wasm true}`.  Use `run!`
  interactively or from a REPL; `passed?` and `assert-passed!` are convenient
  from tests or scripts."
  (:refer-clojure :exclude [run!])
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.spel.core :as spel]
            [com.blockether.spel.page :as page]
            [omkamra.dev.on-demand-http :as http]
            [omkamra.dev.systems :as systems]
            [omkamra.dsp.harness.bench :as bench]
            [omkamra.dsp.harness.cdp :as cdp]
            [omkamra.dsp.harness.conformance :as conformance]
            [omkamra.dsp.harness.worklet :as worklet]))

(def testbed-path
  "Browser testbed page served by `:on-demand-http`."
  "/omkamra/dsp/harness/testbed")

(defn server-url
  "Return the base URL of the configured on-demand HTTP server."
  []
  (let [{:keys [host port]} (http/server-config)]
    (str "http://" host ":" port)))

(defn ensure-server!
  "Ensure `:on-demand-http` is running and return its base URL."
  []
  (when-not (:running? (systems/status :on-demand-http))
    (http/start!))
  (server-url))

(def ^:private ready-hook
  "() => !!(window.omkamraDspTestbed && window.omkamraDspTestbed.runConformance)")

(def run-timeout
  "How long a page's run may take before the driver gives up on it, in
  milliseconds.

  `:timeout` is how long the page has to *become ready*; this bounds the run
  itself. `page/evaluate` waits for the page's promise, so a check that never
  settles -- a worklet's rendering thread spinning in a loop, a message no
  handler ever answers -- leaves the caller waiting forever, with nothing on the
  page left to complain. A timeout is reported in the same shape as a failed
  check, so it cannot be mistaken for a pass."
  120000)

(defn timed-out
  "The result shape a timed-out run reports, which is the shape a failure has.

  Public so a test can pin the shape: a timeout that looked like anything else
  would be a run that silently passed."
  [milliseconds]
  {:passed? false :passed 0 :total 1
   :results [{:name "browser suite"
              :passed? false
              :detail (str "the run did not answer within " milliseconds
                           " ms; a check is still running in the page")}]})

(defn bounded
  "`thunk`, or `::timeout` after `milliseconds`.

  The thunk's thread is left where it is -- there is no way to interrupt a blocked
  page call -- but the caller returns, which is what keeps a stuck page from
  hanging everything that waits on it. Public so a test can pin both halves of
  that: a value that answers, and a value that is abandoned rather than awaited."
  [thunk milliseconds]
  (if (and milliseconds (pos? milliseconds))
    (let [result (deref (future (thunk)) milliseconds ::timeout)]
      (if (= result ::timeout) ::timeout result))
    (thunk)))

(declare keywordize)

(defn- browser-keyword
  "The keyword a browser-encoded enum denotes.

  The page sends a ClojureScript keyword as its printed form, so `:gain` arrives
  as the *string* `\":gain\"`. `(keyword \":gain\")` would build a keyword whose
  name contains the colon, which compares equal to nothing — so the leading colon
  has to go first. What follows may still carry a namespace, as a catalog case id
  does."
  [value]
  (if (string? value)
    (keyword (if (str/starts-with? value ":") (subs value 1) value))
    value))

(defn- normalize-value
  "Decode the enumerated values the browser encodes as strings.

  Every place a target or a case id can appear is listed here, because the failure
  mode is silent: `:wasm` arriving as the string `\":wasm\"` still prints as
  `:wasm`, and only compares equal to nothing. `:target` is a target inside a
  failing case's `:failures`, `:targets` a check's declared targets."
  [k v]
  (case k
    (:case :precision :target) (browser-keyword v)
    :targets (mapv browser-keyword v)
    (keywordize v)))

(defn- keywordize
  "Recursively keywordize keys and known enum values from a Playwright value."
  [value]
  (cond
    (map? value) (into {}
                       (map (fn [[k v]]
                              (let [k (keyword k)]
                                [k (normalize-value k v)])))
                       value)
    (vector? value) (mapv keywordize value)
    :else value))

(defn decode-result
  "Decode a raw page result into the shape `run!` returns.

  This is the wire contract, kept public so it can be pinned by a test: a
  Playwright value has string keys, and a ClojureScript keyword arrives as its
  printed form — `:gain` is the string `\":gain\"` — so the enumerated values are
  decoded by dropping a leading colon rather than by `keyword` alone."
  [result]
  (keywordize result))

(defn case-rows
  "Every per-case row a result reports, in check order.

  Each row carries the targets its check declares and the name of that check, so
  the rows are self-describing: `conformance/coverage` and `conformance/parity`
  read them the same way they read the interpreter/JVM rows, which is what lets
  one table cover all four targets.

  A check that declares no targets contributes no rows, however many cases it
  reports. Comparing the compiler with itself has cases but no target — nothing
  ran a kernel — and a case that was never run must not look like one that was
  and failed. Those rows stay where they belong: in the check, and in
  `case-failures` when one of them fails."
  [result]
  (into [] (mapcat (fn [check]
                     (when (seq (:targets check))
                       (map #(assoc % :targets (:targets check) :check (:name check))
                            (:cases check)))))
        (:results result)))

(defn case-results
  "The rows a result reports for one catalog case.

  `case-id` may be a keyword or a string, with or without a leading colon or a
  namespace, so `:gain`, `\"gain\"`, `\":gain\"` and
  `:omkamra.dsp.harness.catalog/gain` all name the same case — the catalog's ids are
  flat, and a caller usually has only the printed id from a failure. Each row is one
  matrix entry: `{:case :gain :precision :f32 :javascript true :wasm true
  :passed? true}`, where a target's boolean says it ran the case *and* matched the
  interpreter.

  An empty vector is a fact worth reporting, not a formality: a case that never
  ran and a case that passed both produce no failures, so a comparison against the
  interpreter cannot tell them apart."
  [result case-id]
  (let [wanted (browser-keyword (str case-id))
        wanted-name (name wanted)]
    (filterv (fn [row]
               (let [case (:case row)]
                 (or (= wanted case) (= wanted-name (name case)))))
             (case-rows result))))

(defn coverage
  "What a browser result proved, per catalog case and precision:
  `{case-id {precision #{targets}}}`.

  `conformance/coverage` over this result's rows; the set holds the targets that
  ran the case *and* matched the interpreter."
  [result]
  (conformance/coverage (case-rows result)))

(defn check-names
  "The names of the checks a result reports, in run order.

  This is the vocabulary `:only` selects from: every needle has to match one of these
  names — or a catalog case ID — so this is what a needle is measured against when it
  mattered to nothing."
  [result]
  (mapv :name (:results result)))

(defn failures
  "The checks a result reports as failed, in run order.

  `:passed?` on the whole result answers *whether*; this answers *which*, which is
  the first thing a bite check has to read. Only `true` counts as passed, so a check
  whose verdict is missing is reported rather than hidden: an absent verdict and a
  passing one must not look alike.

  A check is the coarsest useful unit — a matrix check holds one case per catalog
  case, and its `:detail` is a sentence about the first of them. `case-failures`
  reads the same run one level down, where a failure names its case and target as
  fields."
  [result]
  (into [] (remove #(true? (:passed? %))) (:results result)))

(defn case-failures
  "Every case a result reports as failed, one row per case, in run order.

  Each row is `{:check \"shared process matrix f64\" :case :long-block
  :precision :f64 :targets #{:wasm} :failures [{:target :wasm :detail \"…\"}]}`:
  the same run `failures` summarises, with the case, the precision, and the target
  that did not match all present as fields, because reading them out of a message is
  how a reader ends up guessing which half of a four-target comparison broke.

  A case row's own verdict is the fact, not its check's summary: a check whose
  `:passed?` says true while one of its cases says false is reported here, because
  the case is the thing that failed. A check that failed *without* reporting a
  failing case is included with an empty `:failures` — a check that fails saying
  nothing is itself the fact."
  [result]
  (into []
        (comp (mapcat (fn [check]
                        (let [failed (filterv (complement #(true? (:passed? %)))
                                              (:cases check))]
                          (if (seq failed)
                            (map (fn [row]
                                   (let [row (assoc (select-keys row [:case :precision
                                                                      :failures])
                                                    :check (:name check))]
                                     (assoc row :targets
                                            (into #{} (keep :target) (:failures row)))))
                                 failed)
                            (when-not (true? (:passed? check))
                              [{:check (:name check)}])))))
              (remove nil?))
        (:results result)))

(defn check-results
  "The checks whose name contains one of `needles`, the way `:only` selects them.

  Matching is case-insensitive substring matching, so `\"post-mix\"` finds both
  post-mix checks and `\"matrix f32\"` finds one matrix."
  [result & needles]
  (let [needles (mapv (comp str/lower-case str) needles)]
    (filterv (fn [check]
               (let [name (str/lower-case (str (:name check)))]
                 (boolean (some #(str/includes? name %) needles))))
             (:results result))))

(defn parity
  "The cases a browser result did not take to every target their check declares.

  `conformance/parity` over this result's rows: `{:cases n :gaps [...]}`, where a
  gap names the check, the case, the precision and the target that is missing. A
  green run with an empty `:gaps` is the claim; a non-empty one names exactly what
  to look at."
  [result]
  (conformance/parity (case-rows result)))

(def budget-targets
  "The targets a browser run measures budget numbers for.

  A browser run is the only run that can: the JVM cannot reach a JS or Wasm
  kernel at all, and `D116` is explicit that Wasm timing is measured in a
  browser and never through a Node process."
  [:js :wasm])

(def budget-blocks
  "How many blocks one measured round renders.

  Large on purpose, and for the same reason `bench/sensor-blocks` is: the
  instrument's own cost has to be amortized out of the figure. A CDP round trip
  allocates about 130 KB by itself -- measured, not assumed -- and the measurement
  is a heap difference across one page call, so a loop this long puts a per-block
  allocation of one boxed number (16 bytes, 320 KB) above that floor instead of
  inside its noise. The floor itself is measured in the same run, by calling the
  same loop with zero blocks, so what a budget compares is the kernel's allocation
  rather than the protocol's."
  20000)

(def budget-rounds
  "How many rounds an allocation measurement takes, keeping the smallest.

  `cdp/growth` explains why the smallest: a round is a heap difference, and a
  round that ran while something else in the page allocated only ever reads
  higher (`D119`). Three is enough to see the floor settle: the first round of a
  freshly warmed loop still carries JIT compilation, the next ones the steady
  state."
  3)

(defn measure-budgets!
  "Measure the budget numbers of `budget-targets` on the open `page`.

  Returns `{target {:allocation-bytes n :latency-ms n :throughput-per-second n}}`,
  or a target key with values of `nil` where the page could not report one —
  `nil` is *unsupported*, not zero, and a budget configured on it fails rather
  than passes.

  Two instruments, deliberately:

  - **allocation** is measured from outside, through `omkamra.dsp.harness.cdp`,
    because a page cannot read what it allocated. The measured call is the page's
    staged render loop with *zero* blocks and then with `budget-blocks` of them;
    the difference per block is the kernel's allocation with the instrument's
    floor taken out of it in the same run, so the number is a statement about the
    kernel rather than about CDP (`D134`).
  - **timing** is measured in the page, because the page is the browser (`D116`).

  Sequencing is the caller's: the whole point is that this runs *before* the
  conformance run, since a number taken while something else is rendering is a
  measurement of contention. `run!` says when it calls this."
  [page session]
  (let [call (fn [expression & args]
               (page/evaluate page expression (to-array args)))
        ;; The case comes from `bench`, which is where the JVM's own sensor reads
        ;; it: one owner for the one constant the two sensors have to agree on.
        case-name (name bench/sensor-case)
        run! (fn [target blocks]
               (call "(a) => window.omkamraDspTestbed.budgetRun(a[0], a[1], a[2])"
                     (name target) case-name (int blocks)))
        timed (fn [target blocks]
                (call "(a) => window.omkamraDspTestbed.budgetTime(a[0], a[1], a[2])"
                      (name target) case-name (int blocks)))
        blocks (long budget-blocks)
        measurement
        (fn [target]
          (let [floor (cdp/growth session (fn [] (run! target 0)) budget-rounds)
                total (cdp/growth session (fn [] (run! target blocks)) budget-rounds)
                timing (timed target blocks)]
            {:allocation-bytes
             (when (and (:bytes floor) (:bytes total))
               (/ (- (long (:bytes total)) (long (:bytes floor))) (double blocks)))
             :latency-ms (get timing "latency-ms")
             :throughput-per-second (get timing "throughput-per-second")}))]
    (into {} (map (fn [target] [target (measurement target)]) budget-targets))))

(def adapter-precisions
  "The precisions the adapter check runs, both of them.

  A target's adapter is one module, but the artifact it is driven with is not: the
  element type, the kernel and (for Wasm) the assembled module all follow the
  precision, so both are measured rather than one standing for the other."
  [:f32 :f64])

(def adapter-rounds
  "How many rounds the adapter check takes per measurement, keeping the smallest.

  Five, where the budget sensor takes three, and the reason is measured rather than
  chosen: a single CDP round at this granularity can read *hundreds of kilobytes*
  above the floor -- V8's own bookkeeping, with the page otherwise idle -- and the
  smallest of three still wandered by tens of bytes per block. The smallest of five
  settled within a few bytes of the floor on every run. The control is three orders
  of magnitude away from that noise, so nothing here is delicate except the floor."
  5)

(defn- adapter-figure
  "One measured adapter figure for `target` at `precision`, with its guards.

  The *gate* is the allocation count, not the byte figure:

  - `:adapter-allocation-count` is how many typed-array `new`s the adapter's
    `process()` performed over `blocks` blocks, counted in the page by wrapping
    the constructors (`testbed.cljs`). It is exact and identical on every engine,
    which is what the byte budget was not: `Runtime.getHeapUsage` is quantized to
    heap pages at this scale, so the per-block figure it yielded was really
    `page/blocks` and moved when Chrome changed how it pages (`DSP-T12`).
  - `:control-allocation-count` is the same count over the deliberately
    allocating control; a run that cannot see its own control proves nothing, so
    that is a failure too;
  - `:bytes-per-block` and `:control-bytes-per-block` are kept as *diagnostics*
    only -- reported so a reader can see the heap instrument's number, never a
    verdict, for the reason above;
  - `:sample` is the first output sample after the run, which is what says the loop
    ran -- a loop V8 deleted and a kernel that threw on every call both leave it
    untouched (a failed page call arrives as a CDP anomaly, not an exception, so
    without this the failure would be silent);
  - `:failures` names whichever of them did not hold."
  [page session {:keys [target precision blocks rounds]}]
  (let [call (fn [hook n]
               (page/evaluate page
                              (str "(a) => window.omkamraDspTestbed." hook
                                   "(a[0], a[1], a[2])")
                              (to-array [(name target) (name precision) (int n)])))
        ;; Run the loop under the counter, returning `[sample count]`.
        counted (fn [hook]
                  (let [result (page/evaluate
                                page
                                (str "(a) => { const t = window.omkamraDspTestbed;"
                                     " t.adapterCountStart();"
                                     " return t." hook "(a[0], a[1], a[2])"
                                     ".then((s) => [s, t.adapterCountStop()]); }")
                                (to-array [(name target) (name precision) (int blocks)]))]
                    (when (and (sequential? result) (= 2 (count result)))
                      (vec result))))
        ;; The byte instrument, kept as a diagnostic.
        floor (cdp/growth session (fn [] (call "adapterRun" 0)) rounds)
        total (cdp/growth session (fn [] (call "adapterRun" blocks)) rounds)
        control (cdp/growth session (fn [] (call "adapterRunAllocating" blocks)) rounds)
        sample (call "adapterRun" 100)
        adapter-counted (counted "adapterRun")
        control-counted (counted "adapterRunAllocating")
        adapter-count (second adapter-counted)
        control-count (second control-counted)
        per-block (fn [measured]
                    (when (and (:bytes floor) (:bytes measured))
                      (/ (- (long (:bytes measured)) (long (:bytes floor)))
                         (double blocks))))
        adapter-bytes (per-block total)
        control-bytes (per-block control)
        rendered? (and (number? sample)
                       (not (zero? (double sample)))
                       (Double/isFinite (double sample)))]
    {:target target
     :precision precision
     :adapter-allocation-count adapter-count
     :control-allocation-count control-count
     :bytes-per-block adapter-bytes
     :control-bytes-per-block control-bytes
     :sample (when (number? sample) sample)
     :failures
     (cond-> []
       (nil? adapter-counted)
       (conj [target precision "the allocation counter did not answer"])

       (and adapter-counted (nil? control-count))
       (conj [target precision "the allocating control's count did not answer"])

       (and (some? control-count) (zero? (long control-count)))
       (conj [target precision
              "the allocating control counted nothing, so the counter cannot see an allocation"])

       (and (some? adapter-count) (pos? (long adapter-count)))
       (conj [target precision
              (str "the adapter allocated " adapter-count " object(s) over "
                   blocks " blocks")])

       (not rendered?)
       (conj [target precision
              (str "the loop produced no sample (" (pr-str sample)
                   "), so nothing was rendered")]))}))

(defn measure-adapter-zero-alloc!
  "`PLAN.md` §7's runtime zero-allocation check, over `budget-targets`.

  Three parts, in the order they have to happen:

  1. attempt the CDP attach to the worklet isolate, with a real `AudioWorklet`
     alive so the attempt has something to see (`cdp/attachment`, and
     `workletProbe` in the page). §7 asks for the mechanism to be confirmed rather
     than assumed, and what it confirms here is in the result: the scope *is*
     announced, and it is not addressable through Playwright's session -- which is
     why the measurement below runs the adapter on the page's main thread;
  2. measure that adapter's `process()`, per target and precision, against its
     control (`adapter-figure`);
  3. put the page's scope globals back (`adapter-scope-off`), whatever happened.

  Returns `{:passed? :engine :figures :attachment :failures :detail}`, with
  `:failures` as `[[target precision reason] ...]` so a verdict can report them in
  the same shape as everything else, and `:engine` the browser the run measured
  under so a Chrome change is a fact in the result and not a mystery in a diff."
  [page session]
  (let [read-attachment (cdp/attachment session)
        _ (page/evaluate page "() => window.omkamraDspTestbed.workletProbe()")
        _ (Thread/sleep 250)
        attachment (read-attachment)]
    (try
      (let [figures (vec (for [target budget-targets
                               precision adapter-precisions]
                           (adapter-figure page session
                                           {:target target
                                            :precision precision
                                            :blocks budget-blocks
                                            :rounds adapter-rounds})))
            ;; The deterministic half: the emitted module itself, scanned for the
            ;; allocation sites a code edit could reintroduce (a view, a literal, a
            ;; spread, a bound function, a Squint `let` closure). Engine-independent
            ;; by construction, where the runtime figure above must be read against
            ;; an engine (`DSP-T12`).
            scan (into {}
                       (map (fn [target]
                              [target (worklet/allocation-findings
                                       (worklet/adapter-source target))]))
                       budget-targets)
            scan-failures (into []
                                (for [[target findings] scan
                                      finding findings]
                                  [target nil
                                   (str "the emitted adapter has " (:why finding)
                                        " in its render path (line " (:line finding) ")")]))
            failures (into (vec (mapcat :failures figures)) scan-failures)
            engine (cdp/version session)
            ;; The worst count a figure saw: exact, always 0 when the arm passes,
            ;; so the detail says something a heap figure could not.
            worst-count (apply max 0 (keep :adapter-allocation-count figures))
            engine-note (when-let [product (:product engine)] (str "; engine " product))]
        {:passed? (empty? failures)
         :engine engine
         :scan scan
         :figures figures
         :attachment attachment
         :failures failures
         :detail
         (if (empty? failures)
           (str (count figures) " adapter render paths allocated "
                worst-count " typed-array object(s) (the counter is exact); "
                "every control registered, and " (count (:worklets attachment))
                " AudioWorklet target(s) were announced and not addressable"
                engine-note)
           (str (count failures) " of " (count figures)
                " adapter paths failed, or their controls did not" engine-note))})
      (finally
        (page/evaluate page "() => window.omkamraDspTestbed.adapterScopeOff()")))))

(def ^:private views
  "The derived views `run!` can attach to a result, by the name a caller asks for."
  {:failures failures
   :case-failures case-failures
   :coverage coverage
   :parity parity})

(defn attach-views
  "Add the derived views named by `names` to a result and return it.

  Each name is a key of a view function in this namespace, and the view is attached
  under that name, so `{:views [:parity]}` gives `(:parity result)` exactly what
  `(parity result)` would. An unknown name is an error rather than a quiet no-op: a
  mistyped view that silently returns nothing looks like a view with nothing to
  say."
  [result names]
  (reduce (fn [result name]
            (if-let [view (get views name)]
              (assoc result name (view result))
              (throw (ex-info "unknown browser result view"
                              {:view name :known (vec (sort (keys views)))}))))
          result
          names))

(defn installed-headless-shell
  "Return the newest installed Playwright headless-shell path, if any.

  spel's bundled Playwright may expect a different browser revision than the
  one installed under `PLAYWRIGHT_BROWSERS_PATH`.  Passing the installed
  executable explicitly keeps the driver working in the sandbox."
  []
  (when-let [root (some-> (System/getenv "PLAYWRIGHT_BROWSERS_PATH") io/file)]
    (when (.isDirectory root)
      (->> (.listFiles root)
           (filter #(str/starts-with? (.getName %) "chromium_headless_shell-"))
           (sort-by #(.getName %))
           reverse
           (keep (fn [dir]
                   (let [exe (io/file dir "chrome-headless-shell-linux64"
                                      "chrome-headless-shell")]
                     (when (.canExecute exe) (.getPath exe)))))
           first))))

(defn- only-needles
  "Normalize the `:only` selection to a vector of needles, or nil.

  `:only` is a collection of name substrings. A bare string is the common slip:
  it is seqable, so mapping `str` over it would silently produce one needle per
  *character* — each matching nearly every check — and the run would look narrowed
  while running everything (`DSP-T13`). A non-collection that is not a string is
  refused rather than ignored."
  [only]
  (cond
    (nil? only) nil
    (string? only) [only]
    (coll? only) (vec only)
    :else (throw (ex-info "DSP browser :only must be a collection of needles"
                          {:only only :type (str (type only))}))))

(defn run!
  "Open the browser testbed and run the complete conformance suite.

  Options:

  - `:headless`  launch headless (default true);
  - `:timeout`   readiness/hook timeout in milliseconds (default 60000);
  - `:server?`   start `:on-demand-http` if needed (default true);
  - `:autorun?`  let the page run on load before the programmatic call
                 (default false).  The programmatic result is returned either
                 way, but leaving this false avoids running the suite twice;
  - `:measure?`  measure the browser targets' budget numbers before the run
                 (default true) and attach them under `:measurements`, which is
                 what `omkamra.dsp.harness.suites.browser/budgets` reads. Taking
                 them first is the point: a number measured while the conformance
                 checks render would be a measurement of contention. A run
                 started without it reports no measurements, and a budget that
                 needed one then fails rather than passing;
  - `:views`     attach derived views to the result, by name: `:failures`
                 (which checks failed), `:case-failures` (which cases, with the
                 target that did not match), `:coverage` (case -> precision -> the
                 targets that ran it and matched) and `:parity` (the cases that did
                 not reach every target their check declares). Each is a function
                 in this namespace too, so `{:views [:parity]}` saves only the
                 keystrokes: `(parity (run! ...))` is the same value. An unknown
                 name throws. `:failures` is always attached, because the one thing
                 a result must not do is leave *which failed?* to be asked for by
                 name.
  - `:only`      run only the checks whose name contains one of these
                 strings, e.g. `[\"instrument\"]` for both instrument hosts or
                 `[\"Wasm instrument host\"]` for one — or, for the two shared
                 matrices, a catalog case ID such as `[\"call-int-led\"]`, which
                 narrows the matrix to that case. A bare string is accepted as
                 one needle (`:only \"instrument\"`); anything else that is not
                 a collection is refused. A needle that names neither a
                 check nor a case is reported as a failure instead of running
                 nothing, since an empty run looks exactly like a passing one. Its
                 failure carries the needles in `:needles`; the vocabulary they were
                 matched against is not in that result, because the page builds a
                 check only when the selection asks for it — `check-names` reads the
                 names off any run that selected something.
                 The result then contains only those checks, which is much faster
                 than the full suite.

  Returns `{:passed? boolean :passed int :total int :results [...]}` or a spel
  anomaly map if the browser interaction failed. `:passed` and `:total` count
  *checks*, not cases or targets; each result has `:name`, `:passed?` and
  `:detail`. The shared matrices also carry `:targets`, `:case-count`,
  `:case-failures` and a per-case `:cases` breakdown (`{:case :gain :precision :f32
  :javascript true :wasm true :passed? true :failures []}`), which is what
  `case-results`, `coverage` and `case-failures` read: the first asks whether one
  case ran and where, the second turns a whole run into a case-by-target table so a
  parity check can compare two runs, and the third says which cases failed on which
  target."
  ([] (run! {}))
  ([{:keys [headless timeout run-timeout server? autorun? measure?
            executable-path only views]
     :or {headless true timeout 60000 run-timeout run-timeout
          server? true autorun? false measure? true}}]
   (assert (pos? (long run-timeout)))
   (let [only (only-needles only)
         base (if server? (ensure-server!) (server-url))
         url (str base testbed-path (when-not autorun? "?autorun=0"))
         launch-options (cond-> {:headless headless}
                          executable-path (assoc :executable-path executable-path)
                          (and (nil? executable-path)
                               (installed-headless-shell))
                          (assoc :executable-path (installed-headless-shell)))]
     (spel/with-playwright [pw (spel/create)]
       (spel/with-browser [browser (spel/launch-chromium pw launch-options)]
         (spel/with-page [p (spel/new-page browser)]
           (page/navigate p url)
           (page/wait-for-function p ready-hook {:timeout timeout})
           ;; Before the run, not after: the budget numbers are about the
           ;; targets at rest, and this is the only moment the page is at rest.
           (let [session (when measure? (cdp/session p))
                 measurable? (and measure? (not (spel/anomaly? session)))
                 ;; Budgets first: their numbers include a *timing*, and the
                 ;; adapter check renders a great deal -- taking a timing after it
                 ;; would be measuring what that left behind.
                 measurements (when measurable? (measure-budgets! p session))
                 zero-alloc (when measurable? (measure-adapter-zero-alloc! p session))
                 result (bounded
                         (fn []
                           (if only
                             (page/evaluate
                              p (str "(selection) => window.omkamraDspTestbed"
                                     ".runConformance(selection)")
                              (into-array String (map str only)))
                             (page/evaluate
                              p "() => window.omkamraDspTestbed.runConformance()")))
                         run-timeout)]
             (when session (cdp/detach! session))
             (cond
               (= result ::timeout) (timed-out run-timeout)
               (spel/anomaly? result) result
               ;; `:failures` is always attached, so a caller never reads a missing
               ;; key as "nothing failed".
               :else (let [decoded (attach-views (decode-result result)
                                                 (into [:failures]
                                                       (remove #{:failures}
                                                               views)))]
                       (cond-> decoded
                         measurements (assoc :measurements measurements)
                         zero-alloc (assoc :zero-alloc zero-alloc)))))))))))

(defn passed?
  "True when `run!` reported that every check passed."
  [result]
  (true? (:passed? result)))

(defn bench!
  "Open the browser testbed and time `(poly N voice)` on both browser hosts.

  Each count is reported the way the page times it — milliseconds per 128-frame
  block, after a warmup — for three lowerings: the **pool** of N independent
  instances (D45's other axis), the fused process **called** (one function per
  definition, what `dsp/compile` does since D47 stage 3), and the same fused process
  **inlined** (`?inline=1`: every definition copied into its call sites, which is
  what every target did before). The last two are the pair that says what calling
  costs and what it removes.

  `voices` is one count or a sequence of them. Returns a vector of rows

      [{:voices 16
        :js {:pool 0.41 :fused 0.55 :fused-inlined 0.91}
        :wasm {...}}]

  or a spel anomaly map if the browser interaction failed. Options are `run!`'s
  minus `:only`. Timing is machine-dependent, so this reports numbers and never
  passes or fails; the page's own loop is the measurement, this is only the driver."
  ([voices] (bench! voices {}))
  ([voices {:keys [headless timeout server? executable-path views]
            :or {headless true timeout 60000 server? true views []}}]
   (let [base (if server? (ensure-server!) (server-url))
         url (str base testbed-path "?autorun=0")
         launch-options (cond-> {:headless headless}
                          executable-path (assoc :executable-path executable-path)
                          (and (nil? executable-path)
                               (installed-headless-shell))
                          (assoc :executable-path (installed-headless-shell)))
         counts (mapv int (if (sequential? voices) voices [voices]))]
     (spel/with-playwright [pw (spel/create)]
       (spel/with-browser [browser (spel/launch-chromium pw launch-options)]
         (spel/with-page [p (spel/new-page browser)]
           (page/navigate p url)
           (page/wait-for-function p ready-hook {:timeout timeout})
           (let [result (page/evaluate
                         p (str "(counts) => Promise.all(counts.map((n) => "
                                "window.omkamraDspTestbed.benchConcurrency(n)"
                                ".then((row) => Object.assign({voices: n}, row))))")
                         (into-array Integer counts))]
             (if (spel/anomaly? result)
               result
               (attach-views (decode-result result) views)))))))))

(defn assert-passed!
  "Throw unless `run!` reported that every check passed.

  Returns the result so callers can inspect individual checks."
  [result]
  (when-not (passed? result)
    (throw (ex-info "Browser DSP conformance failed"
                    {:passed (:passed result)
                     :total (:total result)
                     :failures (into []
                                     (remove :passed?)
                                     (:results result))})))
  result)
