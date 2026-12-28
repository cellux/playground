# Review of `134920f` (`omkamra.dsp` refinements)

**Date:** 2026-12-29
**Commit reviewed:** `134920f973d1113024c4a3f304b9ec58966f9ad3` (`omkamra.dsp refinements`)
**Reference plan:** [`PLAN.md`](PLAN.md), [`DECISIONS.md`](DECISIONS.md), [`DIARY.md`](DIARY.md)

## Overall Verdict

The commit cleanly delivers `N1`–`N11` with minimal backend churn (`D11`–`D18`) and no stale leftovers from removed APIs (`with-effect`, `:evaluator :native`, `process-checked!`/`process-unchecked!` on `omkamra.dsp`, `:lane-region?`, `:lane-base?`, `:dsp/lane-slots`).

However, static inspection found **3 real bugs** that slipped past the test suite, plus **2 minor edge-case/portability items**, **3 test-coverage gaps**, and **2 trivial comment/label cleanups**. Please address the bugs and add the corresponding regression tests (following `R5` where adding/fixing checks).

---

## Bugs to Fix

### F1 (High) — `synth-bundle` silently drops all description-derived `:control-bindings`

- **Where:**
  - `src/omkamra/dsp/synth/bundle.cljc:115-123` (and related `lane-only` scope lookup at line 142)
  - `src/omkamra/dsp/synth.cljc:218-226, 572-594`
  - Secondary: `src/omkamra/dsp/combinators.cljc:322-329`
- **Root cause:**
  `synth/control-bindings` calls `normalize-description`, which normalizes every `:parameters` and `:runtime-lanes` key through `parameter-name` into a **keyword** (e.g., `:cutoff`, `:bend`, `:pool-gain`). `voice-controls` in `bundle.cljc` reads `[:process :controls]` straight from the raw `dsp/defn` descriptor, where names are **symbols** (`'cutoff`, `'bend`, `'pool-gain`).

  ```clojure
  bindings (into {}
                 (filter (fn [[name _]] (contains? voice-controls name)))
                 (merge definition-bindings
                        (synth/control-bindings normalized)))
  ```

  `(contains? #{'cutoff 'bend} :cutoff)` is always `false`, so every binding declared via `:parameters {:x {:lane ...}}`, `:scope :shared`, or `:runtime-lanes` is silently dropped.
- **Why tests missed it:**
  - `a-description-derives-how-its-controls-are-bound` (`tests/synth.clj:1838-1862`) tests `synth/control-bindings` directly without running `synth-bundle`.
  - `the-same-voice-compiles-under-every-binding` (`tests/synth.clj:1864-1880`) passes symbol-keyed `:control-bindings` straight to `dsp/compile`.
  - Every fixture in `harness/fixtures.clj` still embeds symbol-keyed `:options {:control-bindings {...}}` on the voice definition itself; zero fixtures use `:runtime-lanes`.
- **Fix:**
  1. In `synth/bundle.cljc`, normalize keys of `definition-bindings`, `(synth/control-bindings normalized)`, and `voice-controls` with `descriptor/control-name` (symbols) *before* merging and filtering (otherwise `merge` would also retain both `'amount` and `:amount` as duplicate keys).
  2. In `combinators.cljc` (`comb/poly`, lines 322–329), normalize `:control-bindings` via `descriptor/normalize-control-bindings` (or handle bare mode keywords and keyword keys) instead of assuming every entry is already a symbol-keyed `{:mode ...}` map.
- **Regression test:**
  Compile a plain `dsp/defn` voice (with **no** `:options :control-bindings` on the voice) through `synth/bundle` with `:parameters {:cutoff {:lane :lane} :tilt {:lane :additive-lane} :pool-gain {:scope :shared}}` and `:runtime-lanes {:bend :lane}`, and assert the resulting ABI's `:controls`, `:lanes`, and `:shared` regions match (plus a fused `comb/poly` variant). Verify the test fails before the fix.

---

### F2 (High) — `instrument.program/chain-effect` checks the previous bus's *input* width instead of its *output* width

- **Where:** `src/omkamra/dsp/instrument/program.cljc:126-188` (and `:return-type` update at lines 213–221)
- **Root cause:**
  ```clojure
  bus-width (signal-width bus) ; reads (first (:params bus)) — the INPUT width
  ```
  After a mono→stereo widening stage, `derived-definition` preserves the root's `:params` (`[sample]`, input width `1`) while updating `:return-type` to `[:tuple 2 :float]` (output width `2`). Chaining any second stage after a widening effect therefore runs with `bus-width = 1` instead of `2`:
  - A following **stereo→stereo** stage is wrongly refused with `:invalid-definition` (`:expected 1 :actual 2`).
  - A following **mono** stage is **not lifted** (`lift?` is `(and (> 1 1) (= 1 1))` → `false`), passing a 2-tuple directly into a mono `:float` callee.
- **Fix:**
  Compute `bus-width` from the previous bus's **output** width: `(long (or (channel-width (:return-type bus)) 1))`. Keep `(signal-width bus)` strictly for the chain's input port if needed.
- **Regression test:**
  1. Chain a mono pool → mono→stereo widening effect → **stereo→stereo** cross-channel effect; assert `input-channels = 1`, `output-channels = 2`, and expected L/R output across targets.
  2. Chain a mono pool → mono→stereo widening effect → **mono** stateful effect; assert the mono stage is lifted to 2 channels with independent state per channel.

---

### F3 (Medium) — `ir.lowering/process-bindings` misses `:shared` type validation and checks the wrong type source for shorthand controls

- **Where:** `src/omkamra/dsp/ir/lowering.cljc:2771-2785` (compare lines 2821–2826)
- **Root cause:**
  ```clojure
  (when (and (lane-mode? binding)
             (not= :float (:type control)))
    (fail "DSP lane controls must have type :float" ...))
  ```
  1. `(= :shared (:mode binding))` is never checked against non-`:float` controls (required by `PLAN.md` N7: binding `:lane`, `:additive-lane`, or `:shared` to a non-`:float` control in explicit `:control-bindings` must fail with `:invalid-definition`).
  2. It checks `(:type control)` instead of the parameter's actual declared type. As the comment at `lowering.cljc:2821-2826` notes, shorthand control maps like `{:name mode}` default `(:type control)` to `:float` even when `:params` declares `{:name mode :type :int}` (`descriptor.cljc:771-784`). So an `:int` parameter with a shorthand control map bypasses the check for `:lane`, `:additive-lane`, and `:shared`.
- **Fix:**
  Resolve the control's effective type from the matching `:params` entry (same logic as line 2824), and refuse non-`:float` types when `(or (lane-mode? binding) (= :shared (:mode binding)))` with `:invalid-definition`.
- **Regression test:**
  Verify compiling a process with an `:int` parameter (both explicit `{:name mode :type :int}` and shorthand `{:name mode}` in `:process :controls`) bound to `:lane`, `:additive-lane`, and `:shared` fails with `:invalid-definition`.

---

## Minor Edge Cases & Portability

### F4 — Flat lexical-binding collection in `linker/external-dependencies`

- **Where:** `src/omkamra/dsp/linker.cljc:322-355`
- **Issue:** `lexical-bindings` collects all `let` binding names flatly across the entire body instead of tracking lexical scope. If one branch binds `(let [foo 1.0] foo)` and a sibling branch calls an external DSP helper `(foo x)`, `foo` is omitted from `:dsp/dependencies` (so static CLJS builds would not carry `foo`).
- **Fix:** Pass the current `lexical` set down recursively inside `external-dependencies` (extending it only for the body of each `let` / `with-buffers` form, and respecting sequential `let` binding order where an init expression sees only earlier bindings).
- **Regression test:** Unit test on `linker/external-dependencies` with a `let`-bound local `foo` in one branch and a call `(foo x)` in a sibling branch; assert `foo` is still emitted in the dependency map.

### F5 — Bare `long-array` in portable `instrument/program.cljc`

- **Where:** `src/omkamra/dsp/instrument/program.cljc:494, 503, 528`
- **Issue:** `bus-control-index`, `bus-shared-index`, and `bus-containment` use bare `long-array` without reader conditionals, whereas `event.cljc`, `schedule.cljc`, `sequencer.cljc`, and `synth/pool.cljc` use `#?(:clj (long-array ...) :cljs ...)`. It works in CLJS (as a plain JS array), but using a reader conditional / `Int32Array` matches repository conventions and `PLAN.md` N2.

---

## Additional Test Coverage Gap

- **Stereo single-channel runaway containment (`N2`):** `a-runaway-post-mix-stage-is-contained-once-for-the-whole-bus` (`src/omkamra/dsp/tests/synth.clj:1964-1993`) only tests a *mono* runaway bus (`(float-array 8)`). Add a stereo test where only one channel goes non-finite (e.g., L emits `NaN` while R is finite) and assert both channels are zeroed, the single bus instance is reset, and `(:containment (inst-program/bus-stats live))` increments once.

---

## Trivial Cleanup

- `src/omkamra/dsp/descriptor.cljc:792-794`: remove the truncated duplicate comment line (`;; N7: how a control is *bound* ...`) sitting right above the complete `N7` comment.
- `src/omkamra/dsp/tests/automation.clj:389`: update the stale test label `"an accessor inside a callee reads the caller's lane (F3)"` (F3 was removed by N7).

---

## Verification

After applying the fixes:
1. Confirm each new regression check fails before its fix (`R5`).
2. Run `clj-kondo` and `cljfmt` on all changed paths (`R4`).
3. Recompile any affected Shadow builds (`R8`).
4. Run `(omkamra.dsp.tests.suite/run-all!)` and verify all three target verdicts (JVM, JS, Wasm), parity (0 gaps), and budgets pass.
