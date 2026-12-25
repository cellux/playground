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
