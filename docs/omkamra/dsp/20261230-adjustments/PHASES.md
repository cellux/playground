# Phases — omkamra.dsp Adjustments (2026-12-30)

This file turns [`PLAN.md`](PLAN.md) (the milestone specification) into an
ordered set of implementable, independently testable phases.

## Rules

- Progress is recorded separately in the append-only [`DIARY.md`](DIARY.md).
- Design decisions that stay in force across phases live in [`DECISIONS.md`](DECISIONS.md).
- It is the role of the implementing agent to flesh out the phases below after a
  thorough analysis of `PLAN.md`.

## Phase 1 — Docs & zero-risk cleanup

B5 (empty `instance/` dir), D (Notes 11, 15, 17, 21–23, including moving
`CURRENT_ARCHITECTURE.md` → `docs/omkamra/dsp/ARCHITECTURE.md` and updating
`src/omkamra/dsp/AGENTS.md`), A6 (`hosts/jvm.clj` refusal text), B3
(`unwrap-reference`), C1 (`default-resolver`).

## Phase 2 — Core consistency & hygiene

A1 + A2 (`dsp/def` check order + canonical `:invalid-definition` + `source-of`
+ refusal entries), A4 (drop `world` + docstrings), B1 (`:compiler-options` /
`:ns`), B2 (remove tombstone control keys + update `tests/automation.clj`), B7
(one `definition-id`), B4 (`inline` comment + `lower-process` 1-arity
`with-fresh-names`), A5 (IR error-kind audit).

## Phase 3 — API & layering

A3 (`source/prepare` + `debug/dump` through it), C2 (`targets/jvm/compile-artifact`
with per-instance `:initialize`), B6 (world-independent `instrument/program.cljc`
+ `hosts.jvm/instrument-pool` + migrated call sites).

## Phase 4 — Offline rendering

E1 (synchronous JS/Wasm process runner in `hosts/browser.cljs`), E2 (portable
`offline.cljc` bounce driver + `sequencer` accessors), JVM tests, and the browser
testbed checks with their suite/coverage registration.

## Phase 5 — Final gate

`(omkamra.dsp.tests.suite/run-all!)` green across `:jvm`, `:js`, `:wasm`,
parity, coverage, and budgets.
