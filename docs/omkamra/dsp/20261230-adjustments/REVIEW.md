# Review — omkamra.dsp Adjustments (2026-12-30)

Post-implementation review of the staged diff for [`PLAN.md`](PLAN.md).

## Summary

Overall the implementation is clean and well-factored: Phases 1–3, E1, E2, suite registration, and the reported `run-all!` gate (`420` JVM tests, `79/79` browser checks, `353` parity cases, `0` gaps) match `PLAN.md` closely. Five concrete gaps/bugs and a few minor housecleaning items remain before committing.

## Verified clean

- **A1 / A2 (`dsp/def` & `sci.cljc`)**: `omkamra.dsp.error` is required unconditionally in `src/omkamra/dsp.cljc` (lines 23–27); `when-not` runs before `assoc` in `src/omkamra/dsp/sci.cljc` (lines 89–100) using `capture/source-of` and `capture/fail`; two `:source` refusal entries were added to `src/omkamra/dsp/harness/vectors.cljc` (lines 648–671).
- **A3 (`source/prepare` + `debug/dump`)**: Factored in `src/omkamra/dsp/source.cljc` (lines 125–170) and called from `src/omkamra/dsp/debug.cljc` (lines 60–62), preserving `(identical? dsp/dump debug/dump)` with tests in `src/omkamra/dsp/tests/debug.clj` (lines 50–96).
- **A4, A5, A6, B1, B2, B3, B5, B7, C1**: Implemented as specified (`world` removed, `kernels.wasm` mentioned, `:compiler-options`/`:ns` removed, `ControlSource` closed & `tests/automation.clj` updated, `unwrap-reference` reused, `registry/definition-id` consolidated, `default-resolver` renamed, `lowering/invalid-ir` added & documented).
- **B6 (`instrument/program.cljc` ↔ `hosts/jvm.clj`)**: Cycle broken; `hosts/jvm.clj` statically requires `instrument.program` with no `requiring-resolve`; `hosts.jvm/instrument-pool` added; all 22 JVM call sites migrated.
- **C2 (`targets/jvm.clj/compile-artifact`)**: Destructures `:ir` (matching `artifact-base` and the other three backends) and sets `:initialize` on both the top-level artifact and per-instance maps (`src/omkamra/dsp/targets/jvm.clj`, lines 1485–1507).
- **Suite registration**: `omkamra.dsp.tests.offline` registered in `harness/suites.clj` and `tests/suite.clj`; browser row names use `(js)`/`(wasm)` suffixes (avoiding `DSP-T5` double-claiming) and `tests/suites.clj` counts are updated (`79` rows, `shared 34`, `:js 56`, `:wasm 56`).

---

## Findings to address

### 1. Missing comment from B4 / Note 13 in `src/omkamra/dsp/ir/inline.cljc` (lines 186–194)
- **What's missing:** `lower-process` 1-arity was wrapped in `names/with-fresh-names` (`src/omkamra/dsp/ir/lowering.cljc:3343`) and line 165 switched to `lowering/invalid-ir`, **but** the explanatory comment on `inline.cljc`'s private `:names` atom counter (`inl__<n>__<name>`) was omitted.
- **Fix:** Add a concise comment explaining why `inline.cljc` keeps its own deterministic atom counter rather than calling `names/fresh` (`names/fresh` formats `<prefix><n>` only, and `prepare-for-target` runs after lowering; changing it would churn canonical IR snapshots with no determinism gain).

### 2. Missing main-phase `:lanes` / `:shared` curve-length validation in `src/omkamra/dsp/offline.cljc`
- **What's missing:** `PLAN.md` E2 requires validating main-phase per-frame `:lanes` / `:shared` curve lengths `>= :frames` up front. `check-tail-controls!` validates `:tail-lanes` and `:tail-shared`, **but `bounce-process!` never checks main-phase `:lanes` or `:shared` curves**. A short curve is silently truncated by `slice-values`, leaving trailing frames reading stale or zero values.
- **Fix:** Validate that every non-numeric curve in `:lanes` and `:shared` has `(>= (curve-length curve) frames)` before entering the render loop (and add tests in `omkamra.dsp.tests.offline`).

### 3. Input/option validation bugs & check-order issues in `src/omkamra/dsp/offline.cljc`
- **`normalize-tail` (lines 309–325):** Does not reject negative `:fixed-frames`, negative `:max-frames`, negative `:threshold`, or non-positive `:quiet-frames` (e.g., negative `:fixed-frames` shrinks `tail-bound` and weakens the `:output` length check). Reject invalid values with `refuse!` (also validate non-integer frame counts).
- **`bounce-process!` `:block-size` check order (lines 412–426):** `(long block-size)` runs *before* `(when-not (and (integer? block-size) (pos? block-size)) ...)`, so `nil` or a non-integer throws a raw cast error or truncates instead of refusing cleanly. Validate `:block-size` before casting/capping.
- **`bounce-process!` `:output` check order (lines 452–461):** `(block-length output-channels output)` runs *before* `(block? f64? output-channels output)`, so passing a non-block crashes in `block-length` instead of returning `"bounce-process! :output is not a real block..."`. Check `block?` before `block-length`.
- **`bounce-target!` missing `:output` type check (lines 554–561):** Checks `:output` length, but does **not** check `(block? f64? channels output)` (unlike `bounce-process!`). Add the same check before `block-length`.
- **Tests:** Add refusal cases covering each of these in `src/omkamra/dsp/tests/offline.clj`.

### 4. Progress `:offset` vs `:total-frames` mismatch during `:tail` in `src/omkamra/dsp/offline.cljc`
- **Problem:** In `run-bounce!` (lines 240–295), `:on-progress` passes `:offset @rendered` (which already includes `main-frames`) alongside `:total-frames fixed` or `:total-frames max-tail` (tail-only).
- **Fix:** Either report tail-relative `:offset` during `:phase :tail` (so `0 <= offset <= total-frames`), or report `:total-frames (+ main-frames max-tail)`. Add an assertion in `src/omkamra/dsp/tests/offline.clj` covering `:on-progress` during tail drain.

### 5. E1 browser check coverage narrower than `PLAN.md` E1 acceptance criteria (`src/omkamra/dsp/harness/testbed.cljs`)
- **Problem:** The browser check (lines 1713–1850) exercises only two mono effects (`offline-runner-gain` with `:init 0.0`, and `offline-runner-lane`). It does **not** test:
  - a **generator** (0 inputs),
  - a **stereo/planar** effect,
  - a **`:shared`** control,
  - or a **non-zero `:state` `:init` value** (so it does not actually prove that Wasm `create-instance` seeds non-zero state on creation).
- **Fix:** Extend the `"offline process runner"` browser check to cover a generator, a stereo/planar effect with `:shared` and non-zero `:state` `:init` (at both `:f32` and `:f64`, on both `:js` and `:wasm`), comparing against `:interpreter`.

---

## Minor / housecleaning

- **Historical doc references & `library/doc.clj`:** `src/omkamra/dsp/AGENTS.md` and `docs/omkamra/dsp/ARCHITECTURE.md` have been updated (unstaged) so neither links to dated `docs/omkamra/dsp/YYYYMMDD-*` directories as official docs. `src/omkamra/dsp/library/doc.clj:135` still writes generated `LIBRARY.md` to `docs/omkamra/dsp/20261023-mvp/LIBRARY.md`; consider moving its output path to `docs/omkamra/dsp/LIBRARY.md`.
- **`DECISIONS.md`:** Currently contains only the header template. Consider recording the durable decisions resolved in `PLAN.md` (A5 error split, B2 closed `ControlSource`, B4 `inline.cljc` local counter, B6 world-independent `instrument/program.cljc`, E1/E2 contract details) if desired for future reference.
- **Staging:** Latest edits to `src/omkamra/dsp/AGENTS.md`, `docs/omkamra/dsp/ARCHITECTURE.md`, and `docs/omkamra/dsp/20261230-adjustments/PLAN.md` are unstaged while the rest of the implementation is staged; stage everything together before committing.
