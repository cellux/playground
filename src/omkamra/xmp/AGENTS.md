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
  samples, quirks and flags.
- `omkamra.xmp.pack` — the flat `:i32`/`:i16` regions the playback kernel reads,
  with their field order, strides and the PCM pool's guard frames; also the
  accessors the pre-scanner and the tests read those regions back with.
- `omkamra.xmp.bytes` — reading a file's bytes: unsigned reads, big/little
  endian, name fields, and the `:xmp/error` failure envelope every parser throws.
- `omkamra.xmp.formats.pcm` — the one place sample bytes become the pool's
  signed 16-bit frames (8→16 scaling, signed/unsigned, 8/16-bit little-endian).
- `omkamra.xmp.formats.mod` — the MOD family (ProTracker/Noisetracker, Startrekker
  `FLT4`/`FLT8`, 15-sample Soundtracker): `parse`, `probe`, and one function per
  variant.
- `omkamra.xmp.formats.s3m` — Scream Tracker 3: `parse`, `probe`, and the packed
  pattern and effect translation.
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
  means temporarily requiring the namespace from `omkamra.xmp`, **requesting**
  `/omkamra/xmp` (the on-demand server compiles on request, so `shadow/compile`
  reports `0 compiled` either way — see `T30`), then fetching the served
  `cljs-runtime/<ns>.js` and looking for a symbol the change added, then
  reverting. Fetching before the page request can hand you the previous bundle.
- Parser conventions are recorded in
  `docs/omkamra/xmp/20261230-initial-implementation/DECISIONS.md`: read `D14`
  (the MOD family: byte order, period→note, how an order table becomes the
  played sequence, sample truncation) and `D15` (S3M: the file layout, the
  effect translation, dropped AdLib channels, and the model fields a parser may
  need to *add* rather than drop) before adding a parser.
