# Diary — omkamra.dsp Adjustments (2026-12-30)

Append-only log of completed work for [`PLAN.md`](PLAN.md).

## Rules

- Every entry must include a timestamp.
- Earlier entries must never be edited.
- Pending work is tracked in a single `HANDOFF` section at the end of the file, updated before every context flush so the agent can pick up where it left off.

## 2026-12-30T09:13Z — Phases 1–3 done; E2 done on the JVM

Implemented and verified on the running dev JVM:

- **Phase 1** — `B5` (removed the empty `src/omkamra/dsp/instance/`), `D` Notes
  11/15/17/21/22 (docstrings/comments), `A6` (`kernels.wasm` named beside
  `kernels.js`), `B3` (`unwrap-reference`), `C1` (`default-resolver`), and `D`
  Note 23 (moved `CURRENT_ARCHITECTURE.md` to `docs/omkamra/dsp/ARCHITECTURE.md`,
  updated to the current tree, `AGENTS.md` links updated; the new adjustments
  plan is listed first).
- **Phase 2** — `A1`/`A2` (`dsp/def` refuses through `:invalid-definition` on the
  JVM and in SCI, check before `assoc`, SCI `dsp/def` reads `capture/source-of`;
  two `:source` refusal entries added), `A4` (dropped the `:cljs` `world`
  resolver), `B1` (dropped `:compiler-options` and `SourceMetadata :ns`), `B2`
  (closed `ControlSource`; `tests/automation.clj` asserts the kind), `B7`
  (`registry/definition-id` is the one implementation), `B4` (both
  `lower-process` arities wrap `names/with-fresh-names`), `A5`
  (`lowering/invalid-ir` for the unlinked-call invariant; rule documented).
- **Phase 3** — `A3` (`source/prepare`; `debug/dump` runs it, so dumps reach
  `:dsp/dependencies`/`:definitions`/`:namespaces`/`:resolve` and source strings;
  new tests in `tests/debug.clj`), `C2` (`targets/jvm/compile-artifact`,
  `:initialize` on the artifact and per-instance maps; `dsp.cljc` deposits the
  shared base), `B6` (`instrument/program.cljc` no longer requires `hosts.jvm`;
  `hosts.jvm/instrument-pool` builds the kernels; 22 call sites migrated;
  `compile-instrument` no longer uses `requiring-resolve`).
- **Phase 4 (E2 only)** — added the `sequencer` accessors (`sequencer?`,
  `sequencer-channels`, `sequencer-f64?`, `sequencer-max-block-frames`) and
  `src/omkamra/dsp/offline.cljc` (`bounce-process!`, `bounce-target!`), with
  `src/omkamra/dsp/tests/offline.clj` registered in the JVM suite. The JVM suite
  is green: 420 tests, 3,6xx assertions (run again after E1).

`clj-kondo` and `cljfmt` are clean over `src/omkamra/dsp` and
`src/omkamra/dsp.cljc`.

## 2026-12-30T09:19Z — Phase 4 E1 and Phase 5 done

- **E1** — `omkamra.dsp.hosts.browser/process-runner` wraps an already-loaded JS
  `createKernel` factory or a `WebAssembly.Module` in the `omkamra.dsp.instance`
  artifact contract: `:invoke-context`, `:initialize`, `:reset`, `:destroy`, and
  `:create-instance` for independent instances. Precision, generator/effect
  detection, input/output widths, control arity, negative frames, and the Wasm
  frame capacity are all validated; a Wasm instance is seeded on creation.
- **Browser checks** — a shared `"offline process runner"` check bounces a
  stateful effect and a required-lane effect through `offline/bounce-process!`
  against the interpreter at both precisions and for both `:js` and `:wasm`, and
  drives the `create-instance`/`initialize!`/`reset!`/`destroy!` lifecycle. Rows
  are named `offline process runner (js)` / `(wasm)` so a target needle does not
  double-claim the shared check. `harness/suites.clj` and `tests/suites.clj` are
  updated (79 rows, shared 34).
- **Phase 5 gate** — `(omkamra.dsp.tests.suite/run-all!)` is green:
  - JVM: 420 tests, 3,631 assertions, 0 failures, 0 errors, 6 budgets met
    (~100s);
  - page: 79/79 checks; `js` 56/56, `wasm` 56/56, shared 1/1, 3 budgets each;
  - parity: 353 cases, 0 gaps; coverage 0 unowned.

`clj-kondo` and `cljfmt` are clean over `src/omkamra/dsp` and
`src/omkamra/dsp.cljc`.

## 2026-12-30T09:46Z — review findings addressed

Every finding in [`REVIEW.md`](REVIEW.md) is fixed and re-verified:

1. `ir/inline.cljc` now carries the Note 13 comment explaining why the
   `inl__<n>__<local>` counter is a private deterministic atom rather than
   `names/fresh`.
2. `offline.cljc` validates main-phase `:lanes`/`:shared` curve lengths against
   `:frames` up front (`check-main-controls!`).
3. `normalize-tail` validates `:fixed-frames`, `:max-frames`, `:threshold`
   (finite, non-negative), and `:quiet-frames` (positive integer);
   `bounce-process!` validates `:block-size` and `:sample-rate` before casting
   and checks `:output`'s shape before its length; `bounce-target!` checks
   `:output`'s shape too. `tests/offline.clj` covers each refusal.
4. `run-bounce!` now reports a cumulative `:offset` against an overall
   `:total-frames` (`main + tail bound`) during both phases, with a tail-progress
   assertion.
5. The browser check now bounces a generator, a required-lane effect, a stereo/
   planar effect with a **required shared** control, and a non-zero `:state`
   `:init`, at both precisions on both targets, plus the lifecycle and refusal
   cases.
6. Housecleaning: `docs/omkamra/dsp/20261023-mvp/LIBRARY.md` moved to
   `docs/omkamra/dsp/LIBRARY.md` (and `library/doc.clj` writes there); the durable
   decisions are recorded in [`DECISIONS.md`](DECISIONS.md) as `D145`–`D150`.

Re-run gate: `421` JVM tests, `3,651` assertions, `0` failures; page `79/79`;
`js 56/56`, `wasm 56/56`, shared `1/1`, parity `353` cases, `0` gaps, `0`
unowned. `clj-kondo` and `cljfmt` clean.

## 2026-12-30T09:50Z — `:frames` integer nit

Reviewer nit: `bounce-process!` cast `:frames` with `long` before checking
`integer?`, so `1.5` silently truncated. It now refuses a non-integer `:frames`
before the cast (`tests/offline.clj` covers `1.5`, `"4"`, and `2.0`). Re-run gate:
`421` JVM tests, `3,654` assertions, `0` failures; page `79/79`; parity `353`
cases, `0` gaps; coverage `0` unowned.

## HANDOFF

All phases complete, and the review findings are addressed; nothing is pending.
