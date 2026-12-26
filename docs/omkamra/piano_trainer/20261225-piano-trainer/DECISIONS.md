# Decisions

This file records the durable design decisions that shape the implementation of [`PLAN.md`](PLAN.md).

- Deliberately separate from [`PHASES.md`](PHASES.md) (ordered work) and [`DIARY.md`](DIARY.md) (append-only progress log):
  - A **phase** is finished and then never changes.
  - A **decision** stays in force and is referenced by several phases until it is explicitly superseded.
  - `DIARY.md` records *that* a decision was resolved, not the decision itself.
- Decisions are never deleted. When a decision changes, mark the old entry `superseded by Dn` and append a new decision entry.

## D1 — Settings key shape

Persisted settings use camelCase names matching the JSON (`:exerciseType`,
`:minMidi`, `:soundfontMeta`, …) as keyword keys. `persistence/normalize`
accepts either string or keyword keys so the same function handles
`js/JSON.parse` output and internal maps, and `encode` emits the string-keyed
JSON shape.

## D2 — Effects, not timers, in the session

`session.cljc` performs no I/O. Every transition returns `{:state … :effects …}`
with plain-data effects; the browser driver executes them. Timers therefore
test directly on the JVM (`chord-window-ended`, `advance-ended`, …) rather than
by sleeping.

## D3 — Two spellings per note

Every note carries `:midi` (authoritative for grading and audio) and `:spell`
(authoritative for engraving). User-played notes that match a target inherit its
`:spell` and `:clef`; extra/wrong notes are spelled diatonically relative to the
key signature, keeping natural letters for cancellations (F natural in G
major).

## D4 — Classical minor conventions

Contrary-motion minor scales use harmonic minor in both hands (natural minor
stays natural), and a melodic-minor selection is labelled
`— Contrary Motion (selected: A melodic minor)`. Progressions use the scale's
harmonic steps so harmonic/melodic minor get a major `V` and diminished `ii°`.

## D5 — Range adaptation order

Generators first adapt within the scale (octave count, centred tonic, fewer
inversions); the shared `generate` step clamps any residual out-of-range pitch
and respells it. A minimum-span custom range therefore never emits flat or
out-of-range notes.

## D6 — Replicant bridge uses `:replicant/on-render`

The staff cards are leaf containers whose VexFlow SVG is drawn from an
`:replicant/on-render` hook. This deviates from the plan's `on-mount` +
`on-update` pair but is equivalent (it fires on mount and every update) and
simpler; the hook compares its snapshot to the last one stored on the DOM node
so unrelated updates never redraw.

## D7 — libfluidsynth is a runtime asset

`externals/libfluidsynth-2.4.6.js` (single-file, embedded WASM) and
`dist/js-synthesizer.worklet.js` are served by `dev/assets.clj` and loaded with
`audioWorklet.addModule`. Shadow never imports libfluidsynth, so its Node-only
`process`/`require("fs")` branch needs no `:js-options` resolve stub (unlike
`wabt`).

## D8 — SoundFont load needs a running context

The AudioWorklet only processes messages once the AudioContext runs. The load
therefore resumes the context (allowed from the file-selection gesture) before
handing over the bytes. A SoundFont restored from IndexedDB on page load has
its bytes re-loaded but completes on the first user gesture, because browser
autoplay policy forbids a silent resume.

## D9 — Echo notes are timer-released, not key-released (superseded by D10)

The user's played notes (channel 1) are held for `:noteDurationMs` (default
5000 ms) from Note On; the device's Note Off is ignored for audio and only
affects grading and the on-screen input. This gives a full grand-piano ring but
means a short tap still rings for the configured duration, so a retrigger
cancels and reschedules that MIDI number's timer. Echo notes are tracked by
MIDI number and released early on window blur, MIDI device disconnect, turning
the echo off, clearing the SoundFont, or the **All notes off** button
(`audio/all-notes-off-all!`, FluidSynth `midiAllNotesOff` on every channel plus
`CC 64 = 0`).

## D10 — One configured note duration for echo and prompt

The `:noteDurationMs` setting (default 5000) now governs the release of prompt
notes (channel 0) as well as echoed notes (channel 1). `play-prompt!` schedules
each prompt note's Note Off at `start-ms + :noteDurationMs` and keeps the
session in `:playing-prompt` until the last release; the exercise's own
`:playback :duration-ms` is retained in the data but no longer drives the
driver. Consequence: with a long duration, consecutive notes of a multi-step
exercise (scales, arpeggios) overlap. Input is never blocked — the first user
Note On still stops the prompt immediately (PLAN §5).
