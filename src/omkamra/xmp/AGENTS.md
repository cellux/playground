---
playground-project: omkamra.xmp
playground-description: A tracker module player (MOD/S3M/XM/IT) built on omkamra.dsp, with pure-CLJS parsers, a pre-scanner, pre-compiled JS/Wasm playback kernels, and a browser AudioWorklet host.
---

# `omkamra.xmp`

A tracker module player: it parses MOD, S3M, XM and IT files, packs them into
flat typed buffers, and plays them through a generic `omkamra.dsp` kernel
compiled for `:js` and `:wasm`.

## Where the design lives

- `docs/omkamra/xmp/20261230-initial-implementation/PLAN.md` — what the player is
  and the architecture it follows;
- `.../PHASES.md` — the phase-by-phase build order and each phase's gate;
- `.../DECISIONS.md` — durable design choices (`D1`…), including the packed
  region layout;
- `.../DIARY.md` — the running record, ending in a `HANDOFF` that names the next
  phase;
- [`TRAPS.md`](TRAPS.md) — non-obvious behaviour that has already produced a
  wrong answer here (`XMP-T1`…), consulted when a comparison against the
  reference disagrees or a fixture behaves differently in two players.

The architectural rule is in the plan and is not negotiable: **nothing specific
to trackers or module playback goes into `omkamra.dsp`.** A limitation there is
closed by a *general* language/IR/backend/host capability that serves other
data-driven DSP work too.

## Feature discovery

Read an entrypoint namespace before exploring its implementation. Its public
functions are the discovery API, and its docstrings point to lower-level
namespaces when necessary.

- `omkamra.xmp.module` — the normalized, parser-independent module model: header
  scalars, order table, patterns of channel tracks of events, instruments,
  samples, quirks and flags. It stores each fact the engine reads **once**: a
  sample holds its frames, loops and base rate, and the *instrument* holds
  volume, pan, transpose and finetune even for a format with no instrument layer
  (see `D16`). A sample's indices are all in **frames**; a `:stereo` sample's
  `:data` is interleaved and twice as long, and `module/channels` is the only
  place that flag is read (see `D18`). Three fields are the *loader's* answers
  rather than the format's: `:flow-mode` (the set of pattern-loop, jump and break
  bits an `E6x`/`Bxx`/`Dxx` follows), `:read-event-type`, and `:c4-rate` (the rate
  a C-4 period plays at — PAL 8287 for an Amiga tracker, NTSC 8363 for a PC one,
  a 0.9% pitch difference for the same note and period; the *sample's* `:c2spd`
  is the one the mixer plays at, see `D25`). Each is decided from the tracker
  version or fingerprint a parser has in hand, because neither the engine
  nor the scanner can derive them (see `D20`/`D23`).
- `omkamra.xmp.pack` — the flat `:i32`/`:i16` regions the playback kernel reads,
  with their field order, strides and the PCM pool's guard frames; also the
  accessors the pre-scanner and the tests read those regions back with. A *scan's*
  output is one more region: `program-fields` is its layout, `with-scan` adds
  it to a packed module, and `program-step` reads a step back (`D22`/`D23`).
- `omkamra.xmp.bytes` — reading a file's bytes: unsigned reads, big/little
  endian, name fields, and the `:xmp/error` failure envelope every parser throws.
- `omkamra.xmp.formats.common` — loader helpers a format does not own:
  `c2spd->note`, the Schism/Tracker version strings, zero-padded hex.
- `omkamra.xmp.formats.pcm` — the one place sample bytes become the pool's
  signed 16-bit values (8→16 scaling, signed/unsigned, 8/16-bit little-endian,
  delta decoding, and the weaving of a stereo sample's two channels).
- `omkamra.xmp.formats.mod` — the MOD family (ProTracker/Noisetracker, Startrekker
  `FLT4`/`FLT8`, 15-sample Soundtracker): `parse`, `probe`, and one function per
  variant.
- `omkamra.xmp.formats.s3m` — Scream Tracker 3: `parse`, `probe`, and the packed
  pattern and effect translation.
- `omkamra.xmp.formats.xm` — FastTracker II: `parse`, `probe`, the packed events,
  the instrument layer (keymaps, envelopes, auto-vibrato) and the delta-encoded
  samples.
- `omkamra.xmp.formats.it` — Impulse Tracker: `parse`, `probe`, the pointer
  tables, the packed events with their recall bits, the effect and volume-column
  translation, instruments (keymaps, three envelopes, NNA/DCT/DCA) and samples.
- `omkamra.xmp.formats.itsex` — Impulse Tracker's IT214/IT215 compressed-sample
  code, and the reason it has a golden test: it is the one piece of the parsers
  whose specification is only the trackers' own source (`D19`).
- `omkamra.xmp.flow` — pattern flow: `pattern-loop`, `pattern-jump`,
  `pattern-break`, `end-row` and the two resets, as pure functions over a state
  map. This is where `libxmp`'s flow-mode bits become behaviour, and the reason
  the bits are on the model at all (see `D20`/`D21`).
- `omkamra.xmp.scan` — the pre-scanner: total duration, the module's loop point,
  a per-order checkpoint table and the **program** a player follows
  (`step-fields`), so the kernel needs no flow logic of its own (`D22`). Reads a
  packed module.
- `omkamra.xmp.kernel` — the player itself: one block-mode `omkamra.dsp` process
  whose state is a `player` record and a `voices` array, playing a packed module
  and the scanner's program. It owns the block loop and the output; the clock,
  the voices and the mixer are the three namespaces below it, all taking the
  entry's `player`/`voices` records as explicit `:struct` parameters over the
  same arena (`§3.2`, `D24`).
- `omkamra.xmp.sequencer` — the kernel's clock: the tick length, the row length,
  the pattern delay, and where the program is consumed. Flow is *not* here: jumps
  and breaks are already in the program (`D22`).
- `omkamra.xmp.voices` — what a note does: the keymap, the pitch path
  (`period = 13696 / 2^((key + transpose + finetune/128) / 12)`), the sample
  header cached onto a voice, and the effects the row applies.
- `omkamra.xmp.mixer` — what a voice plays per frame, with the amplitude and pan
  law measured against `libxmp` rather than derived. A callee cannot write the
  entry's output, so this namespace answers and the kernel stores.
- `omkamra.xmp.tests` — the JVM test entrypoint (`run-jvm`);
  `omkamra.xmp.tests.fixtures` assembles synthetic files byte by byte for it.
- `omkamra.xmp` — the browser page (ClojureScript), served at `/omkamra/xmp`.

Real modules for a smoke check live in a gitignored `test-modules/` directory;
`omkamra.xmp.formats.real-modules-test` parses whatever is there (see the DIARY
for how to fetch some).

## Working here

- The JVM-testable part is plain `.cljc`/`.clj` and runs through the development
  nREPL: `(require '[omkamra.xmp.tests :as tests]) (tests/run-jvm)`. A phase's
  gate is that call.
- `.cljc` namespaces are also compiled into the browser page build (`:omkamra.xmp`
  in `shadow-cljs.edn`); a ClojureScript-side change is only verified once the
  page build compiles it (`R8`). `omkamra.xmp` lists **every** namespace of the
  player in its `:require`, so the build always compiles all of them — that is
  what a `#?(:cljs …)` branch needs to be checked at all, and it means verifying
  a change is: `touch` the touched file (do not trust `shadow/compile`'s
  `0 compiled`, a script-written edit can leave the build serving the previous
  output — see `T30`), wait for the build, request `/omkamra/xmp`, fetch the
  served `cljs-runtime/<ns>.js` and look for a symbol the change added. Do not
  *add* a require to verify something; it is already there, and a file the
  request does not serve is a namespace the list is missing.
- Parser conventions are recorded in
  `docs/omkamra/xmp/20261230-initial-implementation/DECISIONS.md`: read `D14`
  (the MOD family: byte order, period→note, how an order table becomes the
  played sequence, sample truncation), `D15` (S3M: the file layout, the effect
  translation, dropped AdLib channels, and the model fields a parser may need to
  *add* rather than drop), `D16`/`D17` (the model's single-valued shape, and XM),
  `D18`/`D19` (how a stereo sample is stored, and IT) and `D20` (flow mode and
  event type, which the *loader* decides — do not leave them for the engine)
  before adding a parser.
- A sample's bytes become pool values only in `omkamra.xmp.formats.pcm`, and a
  *stereo* sample is two whole channels the model keeps interleaved: `:length`
  and every loop are in frames while `:data` is twice that long (`D18`). A
  parser that meets a stereo sample reads both channels through `pcm/stereo`
  rather than refusing it — the refusal that P9/P10/P11 shipped was a scope
  guess, and it cost whole published modules.

## Comparing against the reference: ticks or a whole module

`omkamra.xmp.tests.reference` is the Clojure side of both comparisons below (the
gate does not load it; `.dev/xmp` holds the C probes and the Python diffs).

Two kinds of comparison, and they answer different questions. The Clojure half
is `omkamra.xmp.tests.reference`; the reference probes and the diff scripts are
under `.dev/xmp/` (gitignored, on the host mount).

- **Per-tick, one effect at a time.** `.dev/xmp/ref/effectdump.c` prints
  `xmp_get_frame_info` for every tick, `omkamra.xmp.tests.reference`'s
  `play` prints the same
  columns from this kernel, and `.dev/xmp/harness/cmp3.py` diffs them with
  tolerances (period
  ±8, position ±1, volume and pan exact). This is what verifies an effect: a
  tick comparison is precise, cheap, and blind to anything that is not in its
  columns.
- **Whole module, everything at once.** `.dev/xmp/ref/wavdump.c` renders a module
  through libxmp to a 16-bit stereo WAV, `omkamra.xmp.tests.reference`'s
  `render-wav!` renders
  the same interval through this kernel (the `:jvm` backend, which needs the
  block-mode and data-buffer capabilities `omkamra.dsp` serves), and
  `.dev/xmp/harness/wavdiff.py` compares them sample by sample: per-channel
  counts, the first difference beyond a one-step tolerance, the maximum and RMS
  difference, each side's peak, and the runs of difference with their times. Use
  it whenever a per-tick comparison says the state is right and the module still
  sounds wrong — that combination means the difference is in what a correct state
  *plays*, which the tick columns do not carry.

  ```clojure
  (require '[omkamra.xmp.tests.reference :as ref])
  (ref/render-wav! "/workspace/test-modules/bookworm.it" "/tmp/wav/our-bookworm.wav")
  ```
  ```bash
  /tmp/wavdump /workspace/test-modules/bookworm.it /tmp/wav/ref-bookworm.wav 5 48000
  python3 .dev/xmp/harness/wavdiff.py /tmp/wav/ref-bookworm.wav /tmp/wav/our-bookworm.wav
  ```

Two cautions the first run taught. A one-step difference is *agreement* (libxmp
mixes in fixed point, this kernel in f32) and `wavdiff.py` treats it as such by
default. And a difference that no time shift reduces is a difference in sample
*content* — a wrong stereo interpretation, the wrong pool region, a missing
master volume — not a difference in timing or gain, which are the two things one
reaches for first.

### The chain a whole-module comparison is measuring

A render that is the same *waveform* at the wrong level, or a different waveform
with the same level, has a small number of possible causes and they are all in
the mixer. The ones that have already cost a session each, with the evidence that
settled them (D36–D39):

* **the stereo flag** — a sample with `:stereo` holds two values per frame and a
  voice reads its own side (`sample / 32768`); a mono sample's two sides are the
  same value;
* **`gvolbase`** — 64 for the trackers that reserve a byte, **128 for IT**;
  dividing by 64 renders every IT at twice its level;
* **the mix volume** — `mvol / 48`, applied by `libxmp`'s *mixer*, not its
  player; a ModPlug IT's master volume is pre-amp'd (30 for `bookworm.it`) and
  a render that ignores this is 48/30 too loud;
* **the anticlick ramp** — every voice's gain ramps over the first eighth of a
  tick, and a new note starts that ramp from silence;
* **interpolation** — `libxmp`'s default is `XMP_INTERP_LINEAR`, and the kernel
  passes it as a literal.

A **difference that grows** (correlation decaying with time while the tick state
matches) is a pitch or position difference: a gain is constant, a phase drifts.
A **difference that breaks at one frame and grows from there** is a specific
event — find the frame, map it to a tick and a row, and look at what that row
does. A **difference that no shift reduces** is sample *content*.

### Fixtures: the reference's own test corpus

`test-modules/libxmp/` holds the modules libxmp tests *itself* with (copied from
`test-dev/data` in the libxmp checkout), and each is named after the mechanism it
exists to pin down: `it_channel_filter.it`, `it_note_delay_nna.it`,
`it_sus_after_loop_bidi.it`, `bidi_sync.it`, `interpolation_loop.it`,
`storlek_*.it`, `reverse_it.it`, `mutepan.it`, `vcol_g.it`. Reach for one of
these **before** debugging a mechanism against a whole song: they are small, they
are deterministic, and the mechanism is the only thing in them.

`bidi_sync.it` is the sharpest of them: two samples that cancel when they are in
step, so a mirrored loop position that is off by one frame is a click rather than
a slow drift, and a correct implementation renders near-silence (peak 26 of
32767). The `.data` files beside them in the libxmp tree are its recorded
per-tick expectations, should an even closer comparison be wanted.

### The whole corpus at once

`test-modules/libxmp/` holds libxmp's own test modules — 170 files across the
four formats. Two commands turn them into a table of *every* remaining
difference, which is the fastest way to see what a phase still owes:

`240` ticks is the window the record compares against (a 40-tick window hides
modules that only diverge later, so a module identical at 40 is *unmeasured*
past it). The reference **must be seeded** (`XMP_SEED`) or it is not comparable at
all (`XMP-T6`); `20250101` matches this kernel's constant (`kernel.cljc`).

```clojure
(require '[omkamra.xmp.tests.reference :as ref])
(ref/dump-corpus! "/workspace/test-modules/libxmp" "/tmp/corpus/ours" 240 4000.0)
```
```bash
mkdir -p /tmp/corpus/ref && cd test-modules/libxmp
for f in *; do XMP_SEED=20250101 /tmp/effectdump "$f" 240 - 4000 > "/tmp/corpus/ref/$f.txt"; done
python3 .dev/xmp/harness/corpus.py /tmp/corpus/ours /tmp/corpus/ref
```

The report names each module's mismatching columns and its mismatch *count*,
worst first, and lists the modules this kernel *refuses* with the parser's
reason — a refusal is a fact about the parser or the plan's scope, not a diff.
The thirteen `ice*`/`Gaffeltruck.mod` refusals are depacker/other-format scope;
the six crashes `D81` closed no longer refuse.

`dump-corpus!` runs on the `:jvm` target by default (40 ms a module against the
interpreter's three seconds) and reuses one compiled kernel, which is why a full
corpus run takes seconds. The kernel's *source* does not depend on the module,
only its data regions do — but reusing it needs `dsp/reset!` before
`initialize!`, or the next module inherits the last one's voices and program
counter.

### The reference is not deterministic, and two runs say so

`libxmp` keeps one generator per context, seeded from the clock, and draws from
it wherever a module asks for randomness: an instrument's volume or pan swing
(once per note), and the LFO's random waveform (**every tick** an oscillator
with that waveform is read). A module that uses either renders differently in
every run, so no exact comparison can reach zero on those channels — `bookworm.it`
is one, and its residue is entirely of that kind.

Before blaming the engine for a difference that will not go away, run the
reference **twice** on the same range and diff it against itself:

```bash
/tmp/effectdump bookworm.it 24 - 4000 > /tmp/r-a.txt
/tmp/effectdump bookworm.it 24 - 4000 > /tmp/r-b.txt
python3 /tmp/cmp3.py /tmp/r-a.txt /tmp/r-b.txt self
```

A difference that moves between the two is not one to chase (`XMP-T6`). Our own
generator is seeded from a constant (D44), so a render here is reproducible, and
the *deterministic* columns of such a module can still be compared exactly —
which is what makes the rest of a comparison worth doing.

### What ends a note

Four things, and they are all in `process-volume` (`libxmp`'s `process_volume`):
the volume envelope's last point (zero ends the *note*, non-zero only the
envelope), the fade-out (whose rate is the instrument's `rls`), the key-off
marker `0x81`, and `Kxx`'s countdown. The pan and pitch envelopes are consumed
in `process-pan`/`process-frequency`; a frequency envelope with the `:filter`
flag is the resonant filter's cutoff and deliberately *not* a pitch bend. An IT
instrument's own volume is applied by the engine, not the loader (`QUIRK_INSVOL`,
D42), and an instrument's own vibrato is an LFO with a *sweep* (D43).
