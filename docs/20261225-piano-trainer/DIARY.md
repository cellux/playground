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

## 2026-12-25T17:26Z — Fixes from commit 36a55ad reviewed; Firefox MIDI

The `piano trainer` commit (`36a55ad`) is a single import, so its fixes are
identified by inspection rather than a diff. The substantive ones:

- `storage.cljs`: persist the .sf2 bytes as a `Blob` instead of an inline
  `ArrayBuffer`, bypassing Chromium's ~128 MB inline IndexedDB value limit
  (needed for a 148 MB FluidR3); convert a stored `Blob` back to an
  `ArrayBuffer` on load; `request->promise` now guards double-settling and
  handles transaction `onerror`/`onabort` rather than swallowing failures.
- `audio.cljs`: `:loading?` flag, `set-restoring!` and a loading-aware
  `refresh-status!`; `create-engine!`/`recreate-engine!`; transactional
  `load-soundfont!` with `:restore-previous` that recreates the engine and
  reloads the persisted SoundFont when a new load fails (PLAN §6 rollback).
- `keyboard.cljs` + driver: `:on-octave-change`, so `[` / `]` updates the hint
  and settings immediately.
- driver: the file input clears its value after a load (the same file is
  re-selectable), and restore uses `:restore-previous` / `set-restoring!`.
- Tests grew to 31 tests / 2814 assertions; all pass.

Also investigated the Firefox Web MIDI report: Firefox 108+ exposes
`requestMIDIAccess` but gates it behind a per-origin site permission add-on and
silently denies when no device is connected (MDN, plus a Firefox run reporting
`SecurityError: WebMIDI requires a site permission add-on to activate`). Added
the `midi.cljs` request generation/timeout with `request!`/`retry!`, a
`Retry MIDI` link in `ui.cljs`, and the `:retry-midi` driver action (in the
working tree, uncommitted at this entry).

## 2026-12-25T17:31Z — Web MIDI status indicator

Replaced the plain MIDI status string with a status pill in the status strip: a
coloured dot plus a label derived from the state `midi.cljs` now reports
(`:unsupported`, `:requesting`, `:pending`, `:denied`, `:ready`), promoted to
`:active` when the device list is non-empty. `:denied` and `:pending` show the
`Retry MIDI` link; the failure message is the pill's tooltip. The driver stores
`[:midi :state]`/`[:midi :error]` instead of `:supported?`/`:status`. Verified
in Chromium: red dot + `MIDI: access denied` + `Retry MIDI`.

## 2026-12-25T17:33Z — MIDI input enumeration fixed (T13)

Symptom: with a real keyboard the status pill showed `MIDI: 2 devices` but
playing produced nothing. Cause: `MIDIAccess.inputs` is a WebIDL maplike, so
`Array.from(inputs)` yielded `[id, port]` pairs and `attach-input!` set
`onmidimessage` on the pair arrays instead of the ports (the device count was
still correct). Remedy: enumerate with `inputs.forEach`, recorded as T13 in
`TRAPS.md`. Verified with a stubbed `MIDIAccess` in both Chromium and Firefox:
two named devices enumerate, per-device routing works, and a Note On grades
green.

## 2026-12-25T17:40Z — Fixed MIDI velocity option

Added a `Fix MIDI velocity` checkbox with a neighbouring number input (default
100) to the control bar. When enabled, Note Ons whose `:source` is `:midi` are
sent to FluidSynth with the configured velocity (keyboard input keeps its own
100). This only affects the user's echo; the exercise prompt keeps its own
velocity. Settings gained `:fixedVelocity` / `:fixedVelocityValue` (validated
1–127 by `persistence/normalize`), and `midi.cljs` / `keyboard.cljs` now tag
their messages with `:source`. Verified in Chromium: off → 20, on(100) → 100,
on(64) → 64, and the value survives a reload.

## 2026-12-25T18:23Z — Echo note duration, held-note sweep, All notes off

Added a `Note duration (ms)` field (default 5000 = 5 s) that controls how long
an echoed note rings, and an **All notes off** button. Echo notes are now
released by a per-MIDI duration timer rather than by the device Note Off (see
D9), which also gives the trackable "held echo notes" set used to sweep on
window blur, MIDI disconnect, echo-off and SoundFont clear; the button sends
FluidSynth `midiAllNotesOff` on all channels and clears sustain. Settings gained
`:noteDurationMs` (validated 100–20000). Browser-verified with stubbed MIDI:
default 5000, auto note-off at the configured duration, device Note Off does not
cut a ringing note, All-notes-off and blur and disconnect all release held echo
notes. JVM suite 2827 assertions green, clj-kondo/Shadow clean.

## 2026-12-25T18:26Z — Post-reload "Click to enable audio" affordance

Reported: after a reload there is no sound until Replay is pressed. Measured
with a persisted SoundFont: on reload the AudioContext stays suspended
(autoplay policy), `:pending-prompt` is retained, and a **neutral click**
resumes the context and plays the prompt correctly — a MIDI Note On cannot,
because it is not user activation. The confusing part was the status reading
`Loading soundfont…` while the real blocker was the gesture. `audio.cljs` now
exposes `context-running?`, and the status strip shows a clickable `Click to
enable audio` whenever a SoundFont is loaded but the context is not running.
Verified: reload → `Click to enable audio`, click → `Audio ready` + prompt
notes on channel 0.

## 2026-12-25T18:29Z — Prompt notes use the configured duration

The configured `:noteDurationMs` now governs prompt notes (channel 0) too:
`play-prompt!` schedules each Note Off at `start-ms + :noteDurationMs` and the
session stays `:playing-prompt` until the last release (D10 supersedes the
prompt clause of D9). The exercise `:playback :duration-ms` is kept in the data
but no longer drives playback. Verified with a 300 ms setting: prompt
on at channel 0, off ~291 ms later.

## 2026-12-25T17:26Z — HANDOFF

Done and verified as above. Remaining, all environmental or manual:

1. **Manual MIDI hardware check** (PLAN §11.6): hot-plug, device selector,
   block chords, sustain pedal and echo toggle with a physical keyboard. Web
   MIDI is unavailable in this sandbox, so only the graceful-degradation path
   was exercised. Firefox additionally requires a per-origin site permission
   add-on and a device connected before the request; the app now reports that
   after a 5 s timeout and offers `Retry MIDI`. The maplike enumeration bug
   that made real devices inert is fixed (T13) and validated with a stubbed
   `MIDIAccess`, but still wants a confirmation with physical hardware. The
   Firefox `Retry MIDI`/status work (`midi.cljs`, `ui.cljs`,
   `piano_trainer.cljs`) is uncommitted at this entry.
2. **148 MB `FluidR3_GM.sf2` spike** (PLAN §6): `/usr/share/soundfonts` is
   absent here; `TimGM6mb.sf2` (6 MB) loads, persists, restores and clears.
   The SoundFont is now persisted as a Blob, which removes Chromium's ~128 MB
   inline IndexedDB value limit, but the spike should still be re-run with a
   real 148 MB `.sf2` to confirm no WASM OOM or IndexedDB quota error.
3. **Auto-restore (D8):** `restore-soundfont!` now calls
   `audio/set-restoring!`, so a persisted SoundFont shows a loading/suspended
   state instead of `:no-soundfont`. It still finishes loading only after the
   first user gesture, because autoplay policy forbids a silent resume.
4. **Two-VexFlow-voice draw** uses `Voice.SOFT` mode with `GhostNote` spacers;
   wide/chord exercises were checked visually, but a page-by-page visual pass on
   all 48 scales is not automated.
