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
  phase.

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
  place that flag is read (see `D18`). Two fields are the *loader's* answers
  rather than the format's: `:flow-mode` (the set of pattern-loop, jump and break
  bits an `E6x`/`Bxx`/`Dxx` follows) and `:read-event-type`, both decided from the
  tracker version or fingerprint a parser has in hand because neither the engine
  nor the scanner can derive them (see `D20`).
- `omkamra.xmp.pack` — the flat `:i32`/`:i16` regions the playback kernel reads,
  with their field order, strides and the PCM pool's guard frames; also the
  accessors the pre-scanner and the tests read those regions back with.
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
  page build compiles it (`R8`). Since nothing requires the parsers yet, that
  means temporarily requiring **every** namespace you touched from `omkamra.xmp`,
  `touch`ing the touched files, requesting `/omkamra/xmp`, and then fetching each
  served `cljs-runtime/<ns>.js` and looking for a symbol the change added, then
  reverting. Do not skip the `touch` and do not trust `shadow/compile`'s
  `0 compiled`: a script-written edit can leave the build serving the previous
  output (see `T30`), and a namespace nothing requires any more keeps a stale
  `cljs-runtime` file that looks like evidence.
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
