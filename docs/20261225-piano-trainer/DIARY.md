# Diary

Append-only log of completed work for [`PLAN.md`](PLAN.md).

- Every entry must include a timestamp.
- Earlier entries must never be edited.
- Record *that* a decision was resolved here, and store the decision itself in [`DECISIONS.md`](DECISIONS.md).
- Pending work is tracked in a single `HANDOFF` section at the end of this file, updated before every context flush so the next session can pick up where it left off.

## 2026-12-25T16:20Z — Plan read

Read `PLAN.md`; confirmed no existing piano-trainer code. Added the
`:omkamra.piano-trainer` Shadow build and `js-synthesizer@1.13.0` /
`vexflow@5.12.0` to `package.json`.

## 2026-12-25T16:25Z — Phases 1–3 complete

Implemented `music.cljc`, `exercises.cljc`, `session.cljc`, `persistence.cljc`
and their JVM tests. Resolved D1–D5. Full suite: 31 tests, 2622 assertions,
0 failures.

## 2026-12-25T16:35Z — Phase 4 complete

Implemented `storage.cljs`, `audio.cljs`, `midi.cljs`, `keyboard.cljs`,
`notation.cljs`, `ui.cljs`, `piano_trainer.cljs` and `dev/assets.clj`. The
Shadow build compiles with 0 errors and 0 warnings; the worklet and
libfluidsynth assets are served with the right content types. Resolved D6–D8.

## 2026-12-25T16:42Z — Phase 5 verification

Playwright against `/omkamra/piano-trainer`: zero console/page errors; both
grand staves render clefs, brace and key signature; G major shows a sharp and
persists across reload; hidden target notes render `?`; all ten exercise shapes
are correct (block triad 3 notes, 5-note scale 9 steps, contrary unison, 2-octave
advanced scale 29 steps); tracker keys grade green then auto-advance and red
then retry. `TimGM6mb.sf2` loads to `:ready`, persists in IndexedDB, restores
and clears.

## 2026-12-25T16:42Z — HANDOFF

Done and verified as above. Remaining, all environmental or manual:

1. **Manual MIDI hardware check** (PLAN §11.6): hot-plug, device selector,
   block chords, sustain pedal and echo toggle with a physical keyboard. Web
   MIDI is unavailable in this sandbox, so only the graceful-degradation path
   was exercised.
2. **148 MB `FluidR3_GM.sf2` spike** (PLAN §6): `/usr/share/soundfonts` is
   absent here; `TimGM6mb.sf2` (6 MB) loads and persists. Re-run the load/clear
   check with a large `.sf2` to confirm no WASM OOM.
3. **Auto-restore UX polish (D8):** after a refresh, status reads
   `:no-soundfont` until the first gesture resumes the context, at which point
   the persisted SoundFont loads without re-selecting the file. A future change
   could surface a pending-restore state instead.
4. **Two-VexFlow-voice draw** uses `Voice.SOFT` mode with `GhostNote` spacers;
   wide/chord exercises were checked visually, but a page-by-page visual pass on
   all 48 scales is not automated.
