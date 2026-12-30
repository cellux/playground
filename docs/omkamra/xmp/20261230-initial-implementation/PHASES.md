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

**P13a — sequencer, mixer, core effects (MOD).** **Done** (D24): the kernel is
one block-mode process over the packed module and the scanner's program; the
mixer walks the voices frame by frame with the measured `libxmp` amplitude; a
MOD fixture walks the scanner's program step for step and its clock reads the
scanner's duration to the millisecond. Set speed/BPM, pattern delay, volume, pan
and sample offset are in; position jump and break are *not read at all* — the
scan resolved them into the program (D22). The "voice-outer/frame-inner" of the
plan became frame-by-frame with a voice loop inside, because a DSP callee cannot
write the caller's `:output` port, so the block loop has to live in the entry.
**P13b — remaining core effects** from `PLAN.md` §4: porta, vibrato, tremolo,
arpeggio, retrig, tremor, fine slides, global volume, keyoff, panning slide,
panbrello. Split so each family is measured against `libxmp` on its own:

- **P13b1 — the effect state and the tick pass (D26).** **Done.** The
  base/effective split, the per-channel flags and memories, the per-tick pass
  `begin-tick` drives, and the pitch effects: arpeggio, portamento up and down
  with the `E1x`/`E2x` fine forms, and tone portamento. `FX_TONE_VSLIDE` is its
  pitch half; the volume slide it also carries is P13b3's. Two things the phase
  found on the way: a note whose instrument is not named retriggers the
  channel's *current* instrument (ProTracker), and a MOD's loader drops a
  parameterless repeat of the previous effect, so no player sees the "continue"
  the pattern wrote.
- **P13b2 — the LFOs.** **Done.** Vibrato and tremolo with their memories,
  their waveform switches (`E4x`/`E7x`), and ProTracker's 64-entry table —
  computed (`trunc(255 sin(2πi/64))`, which reproduces it exactly) rather than
  stored. The per-*format* shapes (S3M's square, FT2's inverted ramp) and the
  random waveform, which needs the deterministic PRNG, are P13c's. Two things
  this phase found, both recorded: a MOD's tracker is decided by `libxmp` from
  the header details rather than the magic (D27, XMP-T1), which changes what a
  synthetic fixture means; and `PERIOD_MODRNG` clamps an Amiga period to the MOD
  note range, which the model carried as `:amiga-mod-range` and the kernel now
  applies.
- **P13b3 — volume and timing.** **Done, as far as a MOD can carry it.** Volume
  slides (plain, fine, and which ticks they run over), the note cut and the note
  delay, the retrigger and the multi-retrigger, key-off, the global volume and
  its slide, and the tremor. The *code* is format-independent, but a MOD's
  effect byte is one nibble: `Vxx`, `Qxy`, `Ixy` — and `Xxy`/`Yxy` below — cannot
  be written in one at all, so those four (and key-off, whose only effect is an
  envelope a MOD does not have) are carried into P13b3-c, verified against an
  S3M/XM/IT file in P13c.
- **P13b4 — panning.** **Done, with the same caveat.** The panning slide and the
  panbrello are implemented; both are two-nibble effects, so their verification
  is P13c's too. What a MOD *can* carry — `E8x`, the pan set that works where
  `8xx` does not — is verified here.

**Verification.** `xmp_get_frame_info` publishes, per channel per tick, exactly
what an effect changes — the final period, the sample position, the volume and
the pan — and `.dev/xmp/ref/effectdump.c` prints them. So the kernel is checked
against the reference tick by tick, in the reference's own currency, rather than
by ear: a wrong vibrato depth shows up as a period. `kernel_test.clj` plays a
MOD of 26 rows at 4 kHz (the lowest rate `libxmp` starts a player at, and one
whose tick rounding matches its own) and compares 104 ticks of two channels;
what it cannot compare bit for bit is the reference's own rounding — a period to
1/4096 and the sample of position drift that follows — and nothing else.
**P13c — format quirks.** Split by what a quirk *is*, because they differ in
kind: one is what the file says wrote it, one is what an event means, one is a
per-voice envelope, and the rest are IT's own machinery.

- **P13c1 — what wrote this file (D28, D27).** **Done.** `mod_load.c`'s tracker
  recognition, transcribed and verified against the reference over eighteen
  synthetic files (one per branch) and the real modules: the full magic table
  with each entry's `detected` flag, the `##CH`/`#CHN` width signatures, the
  header-detail search, the three size tests (FlexTrax, Mod's Grave, ProTracker's
  own song layout), the pattern scan (out-of-range notes, `EFx`, same-row `Fxx`)
  and the VBlank/CIA reading of high `Fxx` parameters, together with everything
  the answer decides: the type, the quirks, the C-4 rate, the per-pattern event
  decoder, the period range, the two Atari flow modes, `:external-samples` for a
  song module, the restart-order rule, and the `:loop-full` sample flag
  ProTracker's samples get — the *loader* half: the mixer still has to honour
  `:loop-full` by playing the sample to its end once before the loop, which
  P13c2 carries. `mod_test`'s recognition checks and the Software Visions word
  flip are in as well. **Recorded gaps:** the scan-side
  `compare_vblank` refinement (the loader only guesses; `scan.c` scans both ways
  and keeps the shorter) and `st_load.c`'s Soundtracker subtype names.
- **P13c2 — what an event means.** **Done** (P13c2a, P13c2b and the trigger
  half of P13c2c; `Kxx` and IT's `S7x` instrument functions are release
  semantics and moved to P13c3/P13c4, where the envelopes that make them audible
  arrive). The measurement is `omkamra.xmp.tests.reference` plus
  `.dev/xmp/harness/`, which play any module file
  tick by tick in the kernel and prints the same columns
  `.dev/xmp/ref/effectdump.c` prints, so the two can be diffed field by field
  (`omkamra.xmp.tests.reference`, `.dev/xmp/harness/cmp3.py`).
  - **P13c2a — the two period tables and the loaders' rates (D29, D30).** IT's
    per-sample `C5Speed` is a transpose and not a rate (a sample at 22050 was
    playing **2.64× sharp**), and a channel's period lives in the file's table
    while the mixer's is always an Amiga one (a linear module's slides and
    vibrato were off by the ratio of the two tables' unit sizes). A linear XM
    fixture with five pitch effects went from 24 period and 32 position
    differences to none, and `kernel_test`'s `play-ticks` goldens hold both.
  - **P13c2b — the volume column, the second effect slot and the note markers
    (D32–D34).** Both effect slots run in the reader's order, the column applies
    before them with its own slide state, a key-cut ends the voice, and the
    clock gained the S3M and IT spellings of speed and tempo. Two fixtures (an
    IT and an XM) match the reference tick for tick, and the clock is checked
    against the *scan* rather than the reference.
  - **P13c2c — instrument vs sample triggers (D35).** `select-instrument` runs
    between the flags and the volume column and does the four readers'
    bookkeeping: which instrument the channel has, which one a row *named*
    (FT2's `:old-ins`), the key a row reads an instrument at (`:key`), and the
    volume, pan, finetune and offset resets that the row's own column and
    effects then get to override. IT replays the channel's current key for an
    instrument row with no note. Four fixtures — IT, XM, S3M and a MOD offset —
    match the reference where none did. Still open from this piece: ProTracker's
    queued sample swap, `Kxx` (P13c3) and IT's `S7x` (P13c4).
  What is left of the *measurement* is not the engine's: on `bookworm.it` the
  remaining differences are all later phases — the volume and frequency
  envelopes (P13c3) and the random pan variation, which is the PRNG (P13c4).
  Two position questions are open and deliberately not chased: `candee.it` stops
  a non-looping 16-bit sample at frame 6563 where we stop at 6540, and no
  fixture reproduces it.

  **What settles the rest is a WAV comparison, and that is now built.** The three
  pieces are `.dev/xmp/ref/wavdump.c` (libxmp renders a module to a 16-bit stereo
  WAV), `omkamra.xmp.tests.reference`'s `render-wav!`/`render-corpus!` (this
  kernel renders the
  same interval of the same module to a second WAV), and
  `.dev/xmp/harness/wavdiff.py` (a sample-by-sample diff: per-channel counts, the
  first difference beyond a one-step tolerance, the maximum and RMS difference,
  the peak of each side, and the *runs* of difference with the time each starts).
  A per-tick probe asks about one effect at a time; this asks about the whole
  module and names every remaining difference at once.

  It needed one thing from `omkamra.dsp` first: the JVM target did not serve
  block-mode processes or external typed data buffers, which is what the kernel
  is. Both are now served (D154/D155 there), so a whole module renders in about
  1200 frames per millisecond — the interpreter renders one — and five seconds of
  `bookworm.it` takes 40 ms rather than hours.

  **Two findings from the first whole-module diff** (before the tool, neither was
  visible: the per-tick state comparison agrees, because a voice's *position* is
  in frames either way):

  * `bookworm.it`'s samples are all `:16-bit :stereo`, and **our mixer ignores
    the stereo flag** — it reads the interleaved stream as if it were mono. The
    two renders are not a scale of each other and no time shift aligns them
    (every shift is equally far off), which is what a wrong sample *content* looks
    like. `libxmp` handles `XMP_SAMPLE_STEREO` in its mixer (`FLAG_STEREO`, and
    its interpolation prologue doubles the sample indices). This is the next fix.
  * `ne-distant.xm` — whose per-tick comparison is now `identical` with `ins` and
    `smp` compared as well as period, position, volume and pan — still differs
    from 0.24 s on in 89.6% of its samples, and its *mono* XM samples rule out
    the stereo flag. So the voice is playing the right sample, at the right
    pitch, from the right position, at the right volume: what differs is the
    sample *data* the mixer reads. The comparison was blind to this class of bug
    until the columns were fixed (`XMP-T4`): four of the nine were printed as
    zeros and compared by nothing.

  **All five mixer-level causes are now found and fixed** (D36–D39), each
  verified against the reference rather than reasoned about:

  | what | evidence |
  |---|---|
  | the stereo flag was ignored | a stereo fixture matches on both channels, correlation 1.000 |
  | the global-volume base was a constant 64 | MOD 8192, IT 4096 — the reference's own numbers |
  | the mix volume was never applied | `bookworm.it` 1.62× too loud; 48/30 = 1.60 |
  | the anticlick ramp was missing | the fixture's `frame / 120`; `ft-bonus.mod` 213 → 52 RMS |
  | the kernel mixed with nearest | `libxmp`'s default is `XMP_INTERP_LINEAR` |

  A snapshot of five modules, channel 0, whole file at 48 kHz — the numbers to
  start the next session from (`wavdiff.py` prints more):

  | module | ref peak | our peak | correlation | difference RMS | signal RMS |
  |---|---|---|---|---|---|
  | `ft-bonus.mod` | 13516 | 13533 | **0.9995** | 51 | 1526 |
  | `candee.it` | 16797 | 16800 | **0.9930** | 246 | 2081 |
  | `pt-gandalf-grace.mod` | 16355 | 16355 | 0.6203 | 4005 | 4596 |
  | `bookworm.it` | 11859 | 11990 | 0.5936 | 1431 | 1358 |
  | `ne-distant.xm` | 3700 | 2886 | 0.4308 | 475 | 446 |

  The whole-file correlations are dominated by each module's worst stretch:
  `bookworm.it`'s *middle* seconds are 0.96–0.98 with the level within 3%, and
  `pt-gandalf-grace.mod` is 1.000 for its first 40000 frames. `candee.it` at
  0.9930 shows the engine is already close on a real IT; the two that are far
  off are far off *late*, which is what makes them phase problems rather than
  level problems. What is left is *phase*: `pt-gandalf-grace.mod` agrees to 1.000 for
  its first 40000 frames and then breaks at ~row 21 and drifts — a difference
  that *grows* is a pitch or position difference, not a gain — and `bookworm.it`
  has one sample with `:loop-bidir`, which the mixer does not implement. That is
  P13c's territory: envelopes and fade-out (c3), the loop types and IT's own
  machinery (c4), and the `E6x`/`S7x` release semantics that go with them.
  * Our peak was **2.76×** libxmp's on the same module (`32768`, clipped, against
    `11859`), which is `128/48` within the clipping of our own peak: the module's
    IT **master volume** (`:master-volume`, 48) was not in the amplitude chain.
    **Closed by `D38` inside P13c2** — on the committed tree `bookworm.it` peaks
    at ref 10574 / ours 10517 and 12116 / 12121, so this was never P13c4's; the
    paragraph above is the state *before* the mixer causes D36–D39 were found.
- **P13c3 — envelopes and fade-out.** **Done** (D40–D43). The three envelopes
  and the three readers' sustain/loop rules; the fade-out and the four ways a
  note ends; `Kxx`; the key-off/key-fade markers; the instrument's own vibrato;
  and `QUIRK_INSVOL`. **Evidence:** `bookworm.it`'s pan differences 12 → 0, its
  period differences 21 → 0, its volume differences 36 → 0 — and its last six,
  on the one channel whose LFO uses the random waveform, are the reference's own
  nondeterminism (`XMP-T6`). The deterministic part of the module now matches for
  all 24 ticks in every column.
- **P13c4 — IT's own machinery.** **Done, with a named remainder.** The PRNG
  (D44) and the random LFO waveform; the bidirectional loops (D45); the LFO's
  per-format shapes — an IT's and an S3M's square is `255/0` where a MOD's is
  `255/-255`, and an FT2 vibrato's ramp is the MOD ramp inverted (D59); the
  resonant filter on the macro table (D62/D63); surround (D70); NNA and DCT
  (D71–D76); the IT MIDI macro table (D77); the pitch path's two integer stages
  (D79); and the clock, pool and reader tail (D80–D84). The sustain loop the
  mixer does not implement *was* implemented — a sample's sustain loop reads its
  own bit and range in `voices.cljc`. What remains is not a mechanism but a
  measurement, and it is named below and in the DIARY's 2027-01-09 audit: the
  whole-module residuals the last handoff over-reported. The audit found one
  mechanism still missing — `:loop-full` (`XMP_SAMPLE_LOOP_FULL`;
  `libxmp`'s `mixer.c:345` keeps `end = sample-len` until the voice's first loop
  wrap, and nothing here read the flag) — and it is **in as of the
  2027-01-09T15:00Z entry**, proved against the reference by a fixture (no
  corpus module carries the flag, so the fixture is the mechanism's only
  coverage). A degenerate full-repeat loop also exposed the reference's bounded
  loop-reposition spin (`XMP-T13`), recorded rather than reproduced.

  **The fixtures for all of it exist**: libxmp's own test corpus is 85 `.it`
  modules named after the mechanism each one tests (`it_channel_filter.it`,
  `it_note_delay_nna.it`, `it_sus_after_loop_bidi.it`, `bidi_sync.it`,
  `storlek_20.it`…), and a copy of the ones this phase needs is in
  `test-modules/libxmp/`. Measured over *our* corpus first: no module uses the
  resonant filter at all, seven use bidirectional loops, three use NNA.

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
