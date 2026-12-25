# Phases

This file turns [`PLAN.md`](PLAN.md) (the milestone specification) into an ordered set of implementable, independently testable phases.

- Progress is recorded separately in the append-only [`DIARY.md`](DIARY.md).
- Design decisions that stay in force across phases live in [`DECISIONS.md`](DECISIONS.md).
- A finished phase does not change afterward; follow-up changes belong in later phases.

## Phase 1 — Pure music theory (`music.cljc`)

48 scales (major, natural/harmonic/melodic minor) with key signatures and
VexFlow key strings; MIDI/spelling round-trip; diatonic spelling with natural
cancellation; chord formulas/qualities and inversions; range normalization and
clef assignment. Tested by `music_test.clj`.

## Phase 2 — Exercise generators (`exercises.cljc`)

All ten exercise types across the four difficulty tiers, with per-tier
complexity, range adaptation and a final in-range clamp. Tested by
`exercises_test.clj`.

## Phase 3 — Session and settings (`session.cljc`, `persistence.cljc`)

Pure effect-returning state machine (prompt, chord window, advance/retry,
token-guarded timers) and settings validation/round-trip/clamping. Tested by
`session_test.clj` and `persistence_test.clj`.

## Phase 4 — Browser app

`storage.cljs`, `audio.cljs`, `midi.cljs`, `keyboard.cljs`, `notation.cljs`,
`ui.cljs`, `piano_trainer.cljs` (entry/driver), `dev/assets.clj`, the
`:omkamra.piano-trainer` Shadow build and the `js-synthesizer`/`vexflow` npm
dependencies.

## Phase 5 — Verification

Shadow build at `/omkamra/piano-trainer` with zero console errors; JVM test
suite; Playwright checks for rendering, key signatures, persistence, hidden
target notes, all exercise shapes, green/red grading, auto-advance/retry, and
SoundFont load/persist/restore/clear with `TimGM6mb.sf2` (the plan's
`FluidR3_GM.sf2` is not present in this environment).
