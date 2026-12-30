# Phases

This file turns [`PLAN.md`](PLAN.md) (the milestone specification) into an
ordered set of implementable, independently testable phases.

- Progress is recorded separately in the append-only [`DIARY.md`](DIARY.md).
- Design decisions that stay in force across phases live in
  [`DECISIONS.md`](DECISIONS.md).

The ordering follows two hard dependencies:

1. The player engine is authored **in `omkamra.dsp`**, so the general `omkamra.dsp`
   extensions (Ext 1–7 of `PLAN.md` §3) come first. Nothing XMP-specific may enter
   `omkamra.dsp`; each extension is proved with the repo's own invariant suite
   (`vectors`, `refusals`, `run-all!`) before the player depends on it.
2. Parsing/packaging and scanning are host-side (`.cljc`) and can be developed
   and tested on the JVM against committed synthetic fixtures, independent of the
   engine. They are therefore sequenced *after* the extensions they consume
   (Ext 1 buffers, Ext 5 telemetry) but *before* the engine that reads them.

Every phase states its **gate**: the command or check that must pass before the
next phase starts. Lint/format (`R4`) and "prove a new check can fail" (`R5`)
apply to every code phase and are not repeated below.

Suggested early vertical slice (mirrors `PLAN.md` §8): **P0 → P1 → P4 → P7 → P8
→ P12 → P13a** produces one MOD file that plays through the interpreter oracle on
the JVM, which de-risks compile size, WAT size, and WABT time before S3M/XM/IT
are added.

---

## P0 — Baseline, scaffolding, and repository hygiene

**Goal.** A known-green starting point and the project skeleton.

**Deliverables.**
- Record the current green baseline of the existing suites.
- Add `test-modules/` to `.gitignore`.
- Create the project-local guidance skeleton under `src/omkamra/xmp/` if the
  implementation needs one (`AGENTS.md` with `playground-project`/`-description`
  frontmatter, plus `RULES.md`/`TRAPS.md` only when there is content), following
  the root `AGENTS.md` conventions.
- Add placeholder `src/omkamra/xmp.cljs` (an `init` that renders a minimal page)
  and register the `:omkamra.xmp` build in `shadow-cljs.edn`; restart the dev JVM
  (`R6`). No worklet build yet.

**Gate.** `(omkamra.dsp.tests.suite/run-jvm)` is green at the recorded commit;
`/omkamra/xmp` resolves through `omkamra.dev.on-demand-http` and loads with no
console errors (placeholder page only).

---

## P1 — `omkamra.dsp` Ext 1: external typed data buffers

**Goal.** A process can declare named host-uploaded typed data regions that are
read (and optionally written) by the body, are *not* part of compile-time
`:state`, and survive `reset()`.

Split so each backend's host-upload path is proved on its own:

- **P1a — declaration, IR, interpreter, ABI.** `:data` descriptor key, the
  `data-load`/`data-store`/`data-length` language forms and their IR, the
  interpreter's typed storage in the instance context, and the `:data` ABI
  metadata. `:js`/`:wasm`/`:jvm` are refused cleanly in
  `targets/capability.cljc` until their stage lands.
- **P1b — JavaScript.** `kernel.setBuffer(id, typedArray)` with zero boxing, the
  emitted data accesses, and the browser check.
- **P1c — Wasm.** The static `:data-base` region above the static regions,
  excluded from `init`/`reset` fill, with host upload via an exported setter.
  (Made growable in P6.)

**Deliverables.**
- Descriptor: `:process {:data [...]}` (or `:process {:buffers ... :data ...}`)
  entries with `:name`, element `:type` (`:i8 :u8 :i16 :u16 :i32 :f32 :f64`),
  `:access` (`:read`/`:read-write`) and host-supplied length (not compile-time
  sized). Schema, error paths, docs.
- Lowering: portable `:data-load` / `:data-store` / `:data-length` (exact spelling
  decided in `DECISIONS.md`), with explicit bounds semantics.
- ABI: `:data` metadata (id, element type, byte offset on Wasm, access), so no
  host hardcodes offsets (mirrors the existing `:buffers`/`:memory-layout` shape).
- `:interpreter` storage in the instance context (oracle); `:js`
  `kernel.setBuffer(id, typedArray)`; `:wasm` a static region above the static
  regions, **excluded from `init`/`reset` `memory.fill`**.
- `:jvm` refused cleanly in `targets/capability.cljc` if deferred (per Ext 7).
- `vectors`/`structural-forms` entry for the new form; `refusals` entry for any
  new `:dsp/error` kind; a browser check needle registered in
  `harness.suites`.

**Gate.** P1a: interpreter round-trip + bounds tests green. P1b: JS set-buffer
round-trip in the browser. P1c: Wasm upload and persistence across `reset()`.
`run-all!` green with budgets intact after each stage.

---

## P2 — `omkamra.dsp` Ext 2: typed state backing stores

**Goal.** State storage stops being boxed or over-aligned.

**Deliverables.**
- `targets/js.cljc`: split the arena by physical type (`Float32Array`/`Float64Array`
  for floats, `Int32Array` for ints/booleans) instead of downgrading the whole
  arena to a boxed `Array` when any slot is non-float, keeping ABI compatibility
  where a single-type arena is inspected.
- `targets/wasm.cljc`: align each state slot by its own element alignment (4 bytes
  `i32`/`f32`, 8 bytes `f64`) rather than over-aligning ints to the float width.
- ABI/metadata updated so hosts and mixed kernels still address slots correctly.

**Gate.** Existing state-heavy suites green; a new test with mixed int/float/boolean
state asserts unboxed backing on JS and compact layout on Wasm; `run-all!` green.

---

## P3 — `omkamra.dsp` Ext 5: general host-readable telemetry slots

**Goal.** Named scalar output slots (int/float) a process writes during
`process()` and the host reads back, generalizing `:activity` (bit 0 stays as-is).

**Deliverables.**
- Extend `special-slots` in `lowering.cljc` beyond `:activity`, keeping bit-0
  compatibility.
- ABI `:special-slots`/`:special-mask` extension; interpreter/JS/Wasm read paths.
- `vectors`/`refusals`/suite registration.

**Gate.** A process publishes order/row/meters; the host reads them on
interpreter, JS, and Wasm; `run-all!` green.

---

## P4 — `omkamra.dsp` Ext 4: block-mode execution and `frame` binding

**Goal.** An opt-in process shape where the body runs once per `process()` call
with `frames`, `sample-rate`, and an explicit absolute `frame` in scope, instead
of once per frame.

**Deliverables.**
- `:process {:execution :block}` (default `:frame`, 100% backwards compatible).
- `context-bindings` (`lowering.cljc`) exposes `frame`/`frames`/`sample-rate` in
  block mode; `buffer-load`/`buffer-store` accept absolute frame indexing.
- `targets/js.cljc` and `targets/wasm.cljc` emit the once-per-block body (no
  unconditional `for (frame = 0; …)`); interpreter equivalent.
- `:jvm` gated if deferred.

**Gate.** A block-mode process writes an absolute-frame ramp and reads it back
identically on all three non-JVM targets; frame-mode definitions unchanged;
`run-all!` green.

---

## P5 — `omkamra.dsp` Ext 3: shared process state and external buffers from callees

Split: **P5a** (shared external data buffers — done) and **P5b** (shared
process-level state — planned). External data regions are process-global, so a
callee reads them with no ABI change and stays a call; process-level state needs a
reference mechanism and is a larger step.

### P5a — shared external data buffers from callees (done)

**Goal.** Any `dsp/defn` callee in a unit reads/writes the entry process's declared
external data regions (`Ext 1`) without a private copy, and stays a real call on a
`calls?` target.

**Deliverables.** Thread the entry's `:data` descriptors into callee lowering
(`ir/lowering.cljc` `lower-definitions`/`lower*`); a callee's `data-load` /
`data-store` / `data-length` resolve against the shared descriptors; a multi-callee
fixture matches the interpreter on interpreter/JS/Wasm and keeps its callees.

**Gate.** A callee reads and writes the entry's host-uploaded regions through a
call on interpreter, JS, and Wasm; `run-all!` green.

### P5b — shared process-level state from callees (done)

**Goal.** Callees can read/write declared process-level **state** without private
per-call-site copies (the other half of Ext 3).

**Deliverables.**
- Explicit buffer/state reference parameters, or process-scoped helper access to
  the entry's arena and data descriptors.
- Linker/IR/inlining validation updated: recursion still rejected; `calls?`
  targets emit real calls.
- Capability gating for `:jvm` if deferred.

**Gate.** A multi-callee engine compiles within limits and matches the
fully-inlined interpreter oracle; `run-all!` green.

---

## P6 — `omkamra.dsp` Ext 6: Wasm `data-base` + `memory.grow` (done)

**Goal.** Variable-sized host buffers load above the static regions, growing
linear memory safely.

**Deliverables.**
- `:memory` ABI exposes an aligned `:data-base`; host upload grows memory
  (`memory.grow`), checks `-1` OOM, returns a structured error.
- External data excluded from `init`/`reset` fill (extends P1).
- Host wrappers refresh all typed-array views whenever `memory.buffer` changes
  (`worklet_adapters/wasm.cljs`).

**Gate.** Uploading a buffer larger than the initial pages succeeds; OOM returns a
structured error rather than corruption; an old view is never used after growth;
`run-all!` green.

---

## P7 — Module model and packager (done)

**Goal.** A flat typed-array representation modeled on `libxmp`'s `xmp_module`,
independent of any parser, plus the guard-frame padding rules.

**Deliverables.**
- `omkamra.xmp.module` (`.cljc`): header/meta, order table, pattern index + packed
  8-byte track events, channel defaults, instruments/subinstruments/keymaps,
  envelopes, sample headers, PCM pool with guard frames (following
  `libxmp/src/loaders/sample.c`).
- Packager from a normalized in-memory module to the external buffers P1 uploads,
  plus the metadata/scanner inputs.
- JVM unit tests over hand-built structures (round-trip, guard frames at start /
  end / loop points, offset arithmetic).

**Gate.** JVM tests green; the buffer layout is fixed and documented in
`DECISIONS.md`.

---

## P8 — MOD / FLT / ST parser (done)

**Goal.** Pure CLJS parsing of `M.K.`/`M!K!`/`xCHN`/`xxCH`, `FLT4`/`FLT8`
(interleaved 4+4 pairs, `order[i] >> 1`), and 15-sample Soundtracker (strict
heuristics, no magic).

**Deliverables.** `omkamra.xmp.formats.mod` (`.cljc`) with committed synthetic
fixtures and clean rejections of corrupt/truncated files.

**Gate.** Fixtures parse to expected patterns/samples; `FLT8` order mapping
verified; corrupt inputs throw descriptive errors; JVM tests green.

---

## P9 — S3M parser (done)

**Deliverables.** `SCRM`, 8/16-bit mono PCM, AdLib channels skipped, shared effect
memory, volume column, default pan, C2SPD. Synthetic fixtures.

**Gate.** As P8, plus an AdLib-channel file parses with those channels dropped.

---

## P10 — XM parser (done)

**Deliverables.** FT2 v1.04, multi-sample keymaps, volume/pan envelopes
(sustain + loop), auto-vibrato, fadeout, linear & Amiga tables, delta-encoded
8/16-bit samples, volume column. Clean rejection of v1.02/1.03, ADPCM4
(`reserved == 0xad`), OXM.

**Gate.** Fixtures parse; delta decoding verified against expected PCM; each
unsupported sub-variant rejected with a specific message.

---

## P11 — IT parser (done)

**Deliverables.** IT v2.xx, instruments + sample-only mode, delta/IT214/IT215
compression, volume/pan/pitch/filter envelopes, sustain loops, NNA/DCA/DCT data,
2-pole filter, surround panning, global/channel/sample volume. Clean rejection of
`cmwt < 0x0200` and `IT_SMP_STEREO`.

**Done, with one deliberate departure.** `IT_SMP_STEREO` is *served*, not
refused: refusing it was a scope guess and it cost whole published modules. The
model's stereo shape is D18; the parser's decisions are D19.

**Gate.** IT214/IT215 fixtures decode to expected PCM; each rejection verified.

---

## P12 — Module scanner (done)

**Step 1, done.** `omkamra.xmp.flow` — `libxmp`'s `flow.c` (the pattern loop,
jump and break handlers, and the resets a pattern change and a row end perform)
as a pure state machine the scanner can thread. It is *not* shared with the
engine, which is a compiled kernel; `D21` records that the semantics therefore
exist twice and that P13 should choose between transcribing them again and
following a scanned schedule. Verified by calling the real `flow.c` from a C
driver and diffing ~70,000 states across four seeded scripts — which found a
dropped `pbreak != 0` gate — with a golden script committed in `flow_test.clj`.

**Step 0, done.** The loader facts the scanner cannot compute for itself are now
on the model: `:flow-mode` (a keyword set — the pattern-loop, jump and break
semantics `libxmp`'s `flow.c` reads, which P9–P11 had deferred as playback) and
`:read-event-type`, with `header-version` 5 and a preset-mask test against
`common.h`'s own numbers. See `D20`; the earlier decisions that deferred them are
amended in place. MOD's CIA/VBlank timing detection is the one loader fact still
missing, deliberately (the same decision records why it is bounded).

**Done, with the plan's one departure.** `omkamra.xmp.scan` follows `scan.c` for
sequence 0 and produces everything the plan asks for, but the flow semantics are
resolved *once*, in the scanner, and handed to the player as a program of
`[order row next]` steps (`D22`) rather than re-derived in the kernel's IR. On the
24 real modules the durations and the walks match `libxmp` exactly (the DIARY has
the recipe and the two defects it caught — one here, one in the IT parser).

**Deliverables.** `omkamra.xmp.scan` (`.cljc`), sequence 0 only, following
`libxmp/src/scan.c`: total duration/frames, loop order/row/time, per-order
`{time-ms, bpm, speed, gvl, start-row, visited?}`. Handles empty/all-marker/
0-duration modules with `duration-ms = 0` and no NaN.

**Gate.** Fixtures with tempo changes, loops, and end markers produce expected
checkpoints; 0-duration module seeks disabled; JVM tests green.

---

## P13 — Core engine and MOD vertical slice

Split so the first playable MOD loop can be measured early (`PLAN.md` §8).

**P13a — sequencer, mixer, core effects (MOD).** Mixer (voice-outer/frame-inner,
P4 block mode), forward loops, nearest & linear interpolation, set speed/BPM,
position jump/break, pattern loop/delay, volume/pan, sample offset.
**P13b — remaining core effects** from `PLAN.md` §4: porta, vibrato, tremolo,
arpeggio, retrig, tremor, fine slides, global volume, keyoff, panning slide,
panbrello.
**P13c — format quirks** for S3M/XM/IT: Amiga/linear periods, volume column,
envelopes, fadeout, auto-vibrato; IT filter, NNA virtual voices, surround,
deterministic PRNG.

**Gate (P13a).** A synthetic MOD plays through the `:interpreter` oracle to
finite, non-silent RMS with correct order/row progression. **Gate (P13c).** All
four formats play; engine compiles for `:js` and `:wasm` within size/local limits.

---

## P14 — Pre-compiled kernel artifacts and dev assets

**Goal.** `player-kernel.js`, `player-kernel-worklet.js`, `player-kernel.wat`,
`player-kernel.wasm` (WABT 1.0.39), `player-kernel-abi.json` under
`.dev/xmp/kernels/`, served through dot-free Var URIs.

**Deliverables.** `omkamra.xmp.build/compile-kernels!` and
`omkamra.xmp.dev.assets` (mirroring `omkamra.piano-trainer.dev.assets`);
`:omkamra.xmp.worklet` `:esm` build; `goog-define`/`:closure-defines` URLs for
future deploy.

**Gate.** Artifacts generate deterministically; the page loads them; no `malli`,
`squint.compiler`, or `wabt` in the player/worklet bundles.

---

## P15 — AudioWorklet host

**Deliverables.** `:omkamra.xmp.worklet` running the selected kernel in block
mode; `MessagePort` load/play/pause/stop/seek/set-volume/set-loop; zero-allocation
steady state; throttled telemetry (`order`, `row`, `elapsed-ms`, `duration-ms`,
`state`, `active-voices`, `ended?`, `looped?`, `backend`, `seek-warning?`, coarse
`Date.now()` batch stats, slip count). Re-entrant seek and bounded fast-forward
per P4/Ext 5 commands.

**Gate.** Loading a synthetic module and playing produces audio and telemetry;
seek lands on the expected checkpoint; backend switch stops cleanly and re-uploads
buffers.

---

## P16 — Page app and beveled UI

**Deliverables.** Plain-CLJS DOM/CSS at `/omkamra/xmp`: open/drag-drop, metadata
LCD, position LCD, seek bar, play/pause/stop/loop, volume, JS/WASM radio, live CPU
panel. Classic elevated/beveled styling; no WebGL, no pattern grid.

**Gate.** Playwright: page loads with zero console errors, controls render and
function, a synthetic module loads, Play/Seek/Stop work (with documented headless
autoplay handling).

---

## P17 — Offline JS-vs-Wasm benchmark

**Deliverables.** Page-side synchronous runner (matching
`hosts.browser/process-runner`) over a fixed slice through both pre-compiled
kernels with `performance.now()`; warmup; reports avg/p95/max ms, % budget,
overruns, speedup; clearly labelled as offline.

**Gate.** The benchmark button populates sub-ms metrics for both backends in
Playwright.

---

## P18 — Engine equivalence, seeking, and acceptance checks

**Deliverables.** Browser checks over synthetic MOD/FLT8/S3M/XM/IT fixtures:
finite non-silent RMS, order/row vs scanner within 1 row, loops, envelopes,
panning, IT filter, JS-vs-Wasm max abs diff within documented `:f32` tolerance,
seek forward/backward past tempo change, voice reset, re-entrant seek, pathological
loop tick cap. Optional `test-modules/` smoke pass (skipped when absent).

**Gate.** All checks green; `run-all!` and its budgets green; optional reference
comparison against `xmp-cli` where available.

---

## P19 — Acceptance closure

**Deliverables.** Walk `PLAN.md` §9 item by item; lint/format every touched path;
confirm `test-modules/` ignored and no XMP concepts in `omkamra.dsp`; update
`DECISIONS.md`/`DIARY.md`; leave a `HANDOFF` for any remaining acceptance gap.

**Gate.** Every §9 acceptance criterion is either satisfied or explicitly listed
as an open gap with a follow-up phase.
