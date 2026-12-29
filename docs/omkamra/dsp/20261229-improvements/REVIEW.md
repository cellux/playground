# Code Review — `omkamra.dsp` Post-MVP Improvements (`144c2df..HEAD`)

Date: 2026-12-29
Reviewed commits: `2c32c6c`, `e405cd0`, `59066ec`, `a20f124`, `2ede9b2`
Reference plan: [`PLAN.md`](PLAN.md)

## Summary

The implementation is very clean overall: all 19 items (`N1`–`N19`) are implemented, net **-947 lines** across 81 files, and the pure-runtime CLJS boundary is completely clean (zero imports of `omkamra.dsp`, `compiler`, `source`, `sci`, `descriptor`, `library*`, `malli`, or `squint` in `worklet_adapters/pool_worklet.cljs`, `worker.cljc`, `kernels/*.cljs`, `synth.cljc`, `synth/pool.cljc`, `event.cljc`, `schedule.cljc`, `sequencer.cljc`, or `modulation.cljc`).

**Blocking policy deviation:** the library is still in development and must **not** keep legacy/backwards-compatibility layers behind. Finding #1 below asks for the legacy `:control-bindings` shorthands to be removed completely.

---

## Required Changes

### 1. Remove legacy `:control-bindings` backwards compatibility (N5)

`PLAN.md` specifies replacing the flat mode enum with the orthogonal `{:scope :rate :combine}` map. In `a20f124`, `descriptor.cljc` kept `ControlBindingMode` (`:scalar`, `:lane`, `:additive-lane`, `:shared`), `{:mode ...}`, and `legacy-binding-axes` as accepted shorthand inputs:

- `src/omkamra/dsp/descriptor.cljc:212-222` (`ControlBindingMode`, `{:mode ControlBindingMode ...}`)
- `src/omkamra/dsp/descriptor.cljc:230-232` (comment referencing legacy shorthands)
- `src/omkamra/dsp/descriptor.cljc:991-1016` (`legacy-binding-axes`, `normalize-control-binding` keyword/`:mode` branches)
- `src/omkamra/dsp/synth.cljc:100-115,602` (`lane-modes`, `normalize-lane-mode` using `:scalar`/`:lane`/`:additive-lane`) — update to the orthogonal axes map (or confirm whether `:runtime-lanes` / parameter `:lane` should also drop the legacy mode keywords in favor of the same axes map)
- `src/omkamra/dsp/harness/fixtures.clj` (e.g. lines `426,438,468,477,485,494,504,513,545,804,1083` still using `{:mode :lane}`, `{:mode :additive-lane}`, `{:mode :shared}`)
- `src/omkamra/dsp/tests/synth.clj` (lines `1868,1871,1897,1968,2017,2021`) and `src/omkamra/dsp/tests/automation.clj` (line `323`), plus any other test/harness/vector callers using `:scalar`, `:lane`, `:additive-lane`, `:shared`, or `{:mode ...}` in `:control-bindings`

**Action:**
1. Delete `ControlBindingMode`, the `{:mode ...}` schema branch, `legacy-binding-axes`, and the keyword/`:mode` handling in `normalize-control-binding`.
2. Migrate all remaining legacy `:control-bindings` spellings across `src/omkamra/dsp/` (including `fixtures.clj`, `vectors.cljc`, and tests) to `{:scope :rate :combine}` maps.
3. Verify zero remaining references to `ControlBindingMode`, `legacy-binding-axes`, or `:additive-lane` in `src/omkamra/dsp/`.
4. Update `descriptor.cljc` and `ir/lowering.cljc` comments accordingly.

### 2. Align `ControlBindingAxes` schema with `normalize-control-binding` defaults (N5)

- `src/omkamra/dsp/descriptor.cljc:204-210`: `ControlBindingAxes` marks `:scope`, `:rate`, and `:combine` as **required**, even though `normalize-control-binding` merges defaults `{:scope :voice :rate :block :combine :replace}`.
- As a result, a partial map such as `{:rate :frame}` fails Malli validation before normalization runs.

**Action:** Mark `:scope`, `:rate`, and `:combine` as `{:optional true}` in `ControlBindingAxes` (matching `normalize-control-binding`), and add a test confirming a partial map defaults cleanly—or, if full maps are preferred, remove the default-merge in `normalize-control-binding` so schema and normalizer agree.

---

## Minor Polish & Hygiene (non-blocking)

### 3. Avoid misleading `:required? true` on block-rate `control-bindings*` entries (N5)

- `src/omkamra/dsp/ir/lowering.cljc:2874` sets `:required? (not (add-binding? binding))` on `control-bindings*` entries.
- For `:rate :block` scalar bindings, this sets `:required? true` even though they have no region (nothing reads `:required?` from `control-bindings*` today, only from `:lanes` and `:shared`, so this is harmless but misleading in IR dumps).

**Action:** Set `:required? (and (frame-binding? binding) (not (add-binding? binding)))` (or omit `:required?` on `control-bindings*` entirely if unused).

### 4. Hardcoded `let` local names in combinators

- `src/omkamra/dsp/combinators.cljc` emits fixed local symbols (`sum-0`, `mix-a`, `mix-b`, `mix-ratio`, `mix-weight-a`, `mix-weight-b`, `mono-signal`, `stereo-pair`) at lines `149,344-356,422-444`.
- If a wrapped voice ever has a parameter matching one of those names, it will collide with the language's no-shadowing rule (`P7c`).
- Additionally, the local name `'stereo-pair` at `src/omkamra/dsp/combinators.cljc:440` is confusing right after deleting the `stereo-pair` struct.

**Action:** Rename `'stereo-pair` to something neutral (e.g., `'stereo-signal` or `'pair`), and consider generating collision-safe deterministic local names if any voice parameters could match them.

### 5. Stale comment in `harness/catalog.cljc`

- `src/omkamra/dsp/harness/catalog.cljc:665` still says `` `pan` returns a `stereo-pair` module `` even though `pan` now returns `[:tuple 2 :float]`.

**Action:** Update the comment to match `[:tuple 2 :float]`.

### 6. Tracking docs housekeeping

- `docs/omkamra/dsp/20261229-improvements/PHASES.md:33`: `### P2 — Moves & API prep before the N7 rewrite` is missing `*(done)*`.
- `docs/omkamra/dsp/20261229-improvements/DECISIONS.md` still contains only the intro template. Record the durable decisions established by this milestone (e.g., N3's accepted `library/*` → `dsp` transitive dependency tradeoff with the strict pure-runtime CLJS list, N5's no-legacy-shorthands rule, N9's deterministic combinator naming rule, and N17's `:held-notes` int semantics).

---

## Verification After Follow-Up

1. Confirm zero remaining references to `ControlBindingMode`, `legacy-binding-axes`, and `:additive-lane` in `src/omkamra/dsp/`.
2. Re-run `clj-kondo`, `cljfmt`, the three Shadow-CLJS builds (`:omkamra.dsp.harness.testbed`, `:omkamra.dsp.pool-worklet`, `:omkamra.dsp.worker`), and `omkamra.dsp.tests.suite/run-all!`.
3. Append the follow-up entry to `DIARY.md`.
