(ns omkamra.dsp.harness.suites
  "Which checks belong to which target, in one place, so a target has a verdict.

  The page runs one flat list of checks and the JVM suite runs one flat list of
  namespaces. That is the right shape for developing and the wrong shape for
  releasing: a JavaScript problem and a Wasm problem arrive in the same green or
  red half, and nothing says what \"the JavaScript target\" is made of.

  This namespace says it. It is data plus readings, no side effects: the three
  target suites (`omkamra.dsp.harness.suites.{jvm,js,wasm}`) run what it lists,
  and `omkamra.dsp.tests.suite/run-all!` runs those three.

  **The lists are needles, not names.** A suite holds substrings, and a check
  belongs to it when its name contains one — the same rule the page's `:only`
  uses and the page's selection reports an unmatched needle for. Names, not
  needles, would rot in a worse way: the page names four `post-mix` rows and four
  `AudioWorklet` adapter rows, and a needle is how one line covers them all while
  staying obviously the same thing.

  **Four groups, and between them they claim every check.**

  - `js-checks`     — the checks that exercise the JavaScript target;
  - `wasm-checks`   — the ones that exercise Wasm;
  - `shared-checks` — the ones that exercise both browser targets, or neither in
    particular: the two-world equivalence checks, the shared matrices, the
    refusal table, the worklet and worker transports. They are canonical here and
    appear in both browser suites, because they are the checks a change in one
    target is most likely to break in the other;
  - `umbrella-checks` — the one check that is about the *host* rather than a
    target (number formatting), run by `run-all!`'s shared arm and not by a
    target suite.

  The partition is a claim, so it is read rather than asserted: `coverage`
  answers, for a run's own check names, which checks no suite claims and which
  needles name nothing — so a check that no target owns, or a needle left behind
  by a rename, is visible instead of being a check that quietly stopped mattering.
  `run-all!` reads it over the page run it makes and fails on either.

  **Why a shared matrix is not split.** The process and function matrices prove
  both targets in one check per precision, so a browser suite that runs them pays
  for both targets. That is the honest trade: the comparison *is* the
  two-world claim, and splitting it by target would mean compiling each case
  twice to learn less. A suite's verdict therefore states how many of a run's
  rows it claimed rather than pretending the arithmetic is exclusive."
  (:require [clojure.string :as str]))

;;; ---------------------------------------------------------------------------
;;; The JVM suite: test namespaces, not check names
;;; ---------------------------------------------------------------------------

(def jvm-namespaces
  "The test namespaces the JVM suite runs, in the order a failure is worth reading.

  A target suite's page half is checks with needles; its JVM half is namespaces,
  because that is what `clojure.test` runs. `omkamra.dsp.tests.js` and
  `omkamra.dsp.tests.wasm` are here rather than in their target's suite: they test
  what the *compilers* emit, on the JVM, which is a JVM-side claim about a target
  — the target's own runtime behaviour is the page's business."
  '[omkamra.dsp.tests.data
    omkamra.dsp.tests.struct-data
    omkamra.dsp.tests.block
    omkamra.dsp.tests.descriptor
    omkamra.dsp.tests.debug
    omkamra.dsp.tests.error
    omkamra.dsp.tests.equivalence
    omkamra.dsp.tests.linker
    omkamra.dsp.tests.ir
    omkamra.dsp.tests.interpreter
    omkamra.dsp.tests.control
    omkamra.dsp.tests.void
    omkamra.dsp.tests.update-field
    omkamra.dsp.tests.constants
    omkamra.dsp.tests.structs
    omkamra.dsp.tests.records
    omkamra.dsp.tests.macros
    omkamra.dsp.tests.jvm
    omkamra.dsp.tests.js
    omkamra.dsp.tests.wasm
    omkamra.dsp.tests.process
    omkamra.dsp.tests.instance
    omkamra.dsp.tests.memory
    omkamra.dsp.tests.telemetry
    omkamra.dsp.tests.sharing
    omkamra.dsp.tests.composition
    omkamra.dsp.tests.combinators
    omkamra.dsp.tests.library
    omkamra.dsp.tests.literals
    omkamra.dsp.tests.numbers
    omkamra.dsp.tests.conformance
    omkamra.dsp.tests.compare
    omkamra.dsp.tests.automation
    omkamra.dsp.tests.modulation
    omkamra.dsp.tests.synth
    omkamra.dsp.tests.reference
    omkamra.dsp.tests.refusals
    omkamra.dsp.tests.sequencer
    omkamra.dsp.tests.offline
    omkamra.dsp.tests.source-reader
    omkamra.dsp.tests.vectors
    omkamra.dsp.tests.suites
    omkamra.dsp.tests.harness])

;;; ---------------------------------------------------------------------------
;;; The browser suites: needles
;;; ---------------------------------------------------------------------------

(def js-checks
  "What the JavaScript suite runs in the page.

  `\"JavaScript \"` is the page's own JS-named checks — seventeen rows, one for
  each thing the JS target builds. The three checks that build *both* targets'
  rows are in `shared-checks` instead, because their selection name carries no
  target and both targets come out of the one check."
  ["JavaScript "])

(def wasm-checks
  "What the Wasm suite runs in the page.

  `\"Wasm \"` covers the page's Wasm-named checks including the lookup tables;
  `\"WAT bounded-loop module\"` is the trap check, named for what it assembles
  rather than for the target it runs on. As with the JS suite, the checks that
  build both targets' rows are shared."
  ["Wasm "
   "WAT bounded-loop module"])

(def shared-checks
  "What both browser suites run, because it is about both of them.

  The shared matrices pair the interpreter with JavaScript *and* Wasm; compiler
  and source equivalence compare the JVM's compile with the page's; the vectors
  sweep both targets; the refusal table is the pipeline both run; the reference
  instrument is the large real case; the pool worklet, the worklet event
  transport and the worker transport are host shapes both targets are built
  into.

  Appearing in *both* suites is the point: this is the part of a suite that a
  change to the other target can break, and a release decision that did not see
  it would be reading half its own evidence."
  ["shared process matrix"
   "shared function matrix"
   "operator vectors"
   "compiler equivalence"
   "source equivalence"
   "refusals"
   "reference instrument equivalence"
   "pool worklet"
   "worker event transport"
   "worklet event splitting with an input"
   ;; Three checks whose selection name carries no target, because the page builds
   ;; both targets' rows out of the one check: the two worklet adapters, and the
   ;; two host-shaped checks that report per target.
   "AudioWorklet"
   "instance independence"
   "sample-accurate scheduling"
   ;; The offline runner check builds a JavaScript and a Wasm row, so it is shared
   ;; and its row names carry the target as a suffix rather than a prefix.
   "offline process runner"])

(def group-except
  "Rows a group's needle matches but which belong to another group's check.

  `\"Wasm \"` is a substring of the Wasm rows of the shared `AudioWorklet` check
  (`\"Wasm AudioWorklet adapter\"` and its `f64` twin), which is one check
  building both targets' adapters. Those rows are the shared group's business, so the Wasm needle must
  not claim them as well — a group claimed twice is a needle that is too broad,
  and the reading has to be able to tell the two apart.

  An exclusion is invisible to the *selection*: the page builds a check from its
  own selection names, and the adapters are selected by `\"AudioWorklet\"`."
  {:wasm ["AudioWorklet"]})

(def umbrella-checks
  "Checks no target owns, and which only a full run or `run-all!` runs.

  One check so far: number formatting is about how a *host* presents a number
  rather than about what a target computes, and it is the sort of check that
  belongs beside the parity table — the other cross-target reading that is not a
  target's own verdict."
  ["number formatting"])

;;; ---------------------------------------------------------------------------
;;; The suites
;;; ---------------------------------------------------------------------------

(defn- group-checks
  [group]
  (case group
    :js js-checks
    :wasm wasm-checks
    :shared shared-checks
    :umbrella umbrella-checks))

(def group-ids
  "The four groups the page's checks are divided into: the two targets, the
  checks about both, and the one about neither. Disjoint by construction, and
  together they claim every check — which is the claim `coverage` reads."
  [:js :wasm :shared :umbrella])

(def suite-ids
  "The three target suites, in the order a release reads them."
  [:jvm :js :wasm])

(def suite-groups
  "Which groups each suite runs: a target suite runs its own target's checks and
  the shared ones, and the umbrella group is its own arm."
  {:js [:js :shared]
   :wasm [:wasm :shared]
   :umbrella [:umbrella]})

(def suites
  "Each suite's own needles, target, and what it checks budgets for.

  `:checks` is what a browser suite selects from the page; `:namespaces` is what
  a JVM suite runs. The JVM suite has no `:checks` because it has no page half,
  and the browser suites have no `:namespaces` — a suite is one of the two shapes,
  and pretending otherwise would make the entrypoints look more alike than they
  are."
  {:jvm {:id :jvm
         :namespaces jvm-namespaces
         :targets [:jvm]
         :detail "descriptor, linker, compiler, IR, interpreter, JVM backend, process, memory, library, domains, and the shared vectors"}
   :js {:id :js
        :checks (into js-checks shared-checks)
        :targets [:js]
        :detail "the JavaScript target in the page, plus every shared check"}
   :wasm {:id :wasm
          :checks (into wasm-checks shared-checks)
          :targets [:wasm]
          :detail "the Wasm target in the page, plus every shared check"}})

(def shared-targets
  "The targets a shared check is read as a budget for. `check-budgets!` is asked
  about a suite's own targets, so a browser suite checks the target it is named
  for and the shared arm checks both."
  [:js :wasm])

(defn budget-targets
  "The targets a suite's budgets are read for.

  Its own, or both browser targets for the umbrella arm — which is about the
  host rather than a target, and would otherwise check every budget there is."
  [suite-id]
  (vec (or (:targets (get suites suite-id)) shared-targets)))

(defn checks-of
  "The needles a suite selects its page checks with.

  A *group* id is accepted as well, for `:umbrella`: the checks no target owns
  are run as one arm of their own by `run-all!`, and a group has to be runnable
  for that to mean anything. Empty for the JVM suite, which has namespaces."
  [suite-id]
  (if-let [suite (get suites suite-id)]
    (vec (:checks suite))
    (vec (group-checks suite-id))))

(defn selection
  "A suite's needles as `browser/run!` wants them. Empty for the JVM suite."
  [suite-id]
  (checks-of suite-id))

(defn namespace-list
  "The test namespaces a suite runs. Empty for a browser suite."
  [suite-id]
  (vec (:namespaces (get suites suite-id))))

;;; ---------------------------------------------------------------------------
;;; Reading a run against the partition
;;; ---------------------------------------------------------------------------

(def non-check-rows
  "Names a run uses for a failure of the *run* rather than of a check.

  The page reports a needle that matched nothing as a check called `\"selection\"`,
  and a run that threw as `\"browser suite\"`. Both are already failures in the
  suite's own verdict; the partition is about checks, so they are not rows to be
  owned, and counting them would report every failed selection twice."
  #{"selection" "browser suite"})

(defn matches?
  "Whether `needle` names `check`: a case-insensitive substring.

  Deliberately the same rule as the page's `selected?` and the driver's
  `check-results`, so a suite's selection and the reading of what it ran cannot
  disagree about what matched."
  [needle check]
  (str/includes? (str/lower-case (str check)) (str/lower-case (str needle))))

(defn non-check-row?
  "Whether `check` names a failure of the run rather than of a check."
  [check]
  (contains? non-check-rows (str check)))

(defn claimed-by?
  "Whether suite `suite-id` claims `check`."
  [suite-id check]
  (boolean (some #(matches? % check) (checks-of suite-id))))

(defn claimed-by-group?
  "Whether group `group-id` claims `check`, exclusions aside."
  [group-id check]
  (boolean (and (some #(matches? % check) (group-checks group-id))
                (not-any? #(matches? % check) (get group-except group-id)))))

(defn claiming-suites
  "The suites that claim `check`, in `suite-ids` order."
  [check]
  (filterv #(claimed-by? % check) suite-ids))

(defn arm-row?
  "Whether the arm `arm-id` owns a result row named `check`.

  An arm is a suite or a group standing alone: a browser suite owns its target's
  group and the shared one, the umbrella owns the one group no target does, and
  the JVM suite owns no page rows at all."
  [arm-id check]
  (boolean (some #(claimed-by-group? % check) (get suite-groups arm-id))))

(defn arm-result
  "One arm's share of a run, in the shape `browser/run!` returns.

  A full page run answers for every target at once; an arm's verdict needs only
  the rows it owns — and in the same shape a run of that arm alone returns, so a
  verdict built from a partitioned run and one built from a narrowed run are the
  same value.

  A *run-level* failure is in no arm's share: the page reports its own trouble as
  a row named `\"selection\"` or `\"browser suite\"`, which `non-check-row?`
  recognizes, and `run-all!` reports those itself rather than letting three
  verdicts make the same claim about a page they all read."
  [arm-id result]
  (let [rows (filterv (fn [row] (arm-row? arm-id (:name row))) (:results result))
        failed (filterv (complement :passed?) rows)]
    {:passed (count (filterv :passed? rows))
     :total (count rows)
     :results rows
     :failures failed
     :passed? (empty? failed)}))

(defn claiming-groups
  "The groups that claim `check`, in `group-ids` order."
  [check]
  (filterv #(claimed-by-group? % check) group-ids))

(defn coverage
  "Read a run's own check names against the partition.

  `check-names` is a run's names as `browser/check-names` reads them — the names
  the page actually produced, which for a matrix is one row per precision rather
  than the needle that selected it. Both of a check's rows are claimed by the same
  needle, which is why the reading is by substring in both directions.

  Returns:

  - `:checks`  how many rows the run had;
  - `:groups`  rows per group. The groups are a partition, so these sum to
    `:checks` — that is the claim, and it is why the counts are read rather than
    asserted;
  - `:suites`  rows per suite. A suite runs its target's group and the shared
    group, so a shared check is counted in both browser suites on purpose: it is
    the part of a suite the other target can break;
  - `:unowned` rows no group claims. A check no target owns is a check that
    stopped mattering without anyone saying so, so this is a failure, not a
    report;
  - `:doubled` rows more than one group claims — two needles that both match, or
    a check whose subject moved and whose needle stayed;
  - `:stale`   `{:groups … :suites …}` — needles that name nothing in this run,
    kept apart by which kind of list they came from, so a shared needle being
    stale is not reported as a target's business. A stale needle is a rename that
    left a suite quietly narrower than it says;
  - `:total?`  whether every row is in exactly one group and no needle is stale.

  With one argument every group and suite is read, which is right for a run that
  ran everything. A *suite's* own run passes the lists it was supposed to match
  (`suite-coverage`), or the other target's needles would be reported stale by a
  run that was never asked to match them."
  ([check-names] (coverage check-names nil))
  ([check-names {:keys [groups suites]}]
   (let [groups (or groups group-ids)
         suites (or suites suite-ids)
         names (into [] (comp (map str) (remove non-check-rows)) check-names)
         stale-of (fn [ids checks-fn]
                    (into {}
                          (keep (fn [id]
                                  (let [missing (filterv (fn [needle]
                                                           (not-any? #(matches? needle %) names))
                                                         (checks-fn id))]
                                    (when (seq missing) [id (vec missing)]))))
                          ids))
         group-counts (into {} (map (fn [id]
                                      [id (count (filterv #(claimed-by-group? id %) names))]))
                            group-ids)
         suite-counts (into {} (map (fn [id]
                                      [id (count (filterv #(claimed-by? id %) names))]))
                            suite-ids)
         unowned (filterv (fn [check] (empty? (claiming-groups check))) names)
         doubled (filterv (fn [check] (> (count (claiming-groups check)) 1)) names)
         stale {:groups (stale-of groups group-checks)
                :suites (stale-of suites checks-of)}]
     {:checks (count names)
      :groups group-counts
      :suites suite-counts
      :unowned (vec unowned)
      :doubled (vec doubled)
      :stale stale
      :total? (and (empty? unowned)
                   (empty? doubled)
                   (empty? (:groups stale))
                   (empty? (:suites stale)))})))

(defn suite-coverage
  "Read one arm's run: its groups, and only its needles.

  A browser suite is asked to match its target's checks and the shared ones, so
  the checks it was not asked for are not stale — `coverage` would otherwise
  report the umbrella's needle, or the other target's, as a rename in every
  suite run, and a reading that always fails is a reading nobody reads."
  [suite-id check-names]
  (coverage check-names {:groups (vec (get suite-groups suite-id))
                         :suites (case suite-id :jvm [:jvm] [suite-id])}))
