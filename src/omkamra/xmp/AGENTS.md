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
- `omkamra.xmp.tests` — the JVM test entrypoint (`run-jvm`).
- `omkamra.xmp` — the browser page (ClojureScript), served at `/omkamra/xmp`.

## Working here

- The JVM-testable part is plain `.cljc`/`.clj` and runs through the development
  nREPL: `(require '[omkamra.xmp.tests :as tests]) (tests/run-jvm)`. A phase's
  gate is that call.
- `.cljc` namespaces are also compiled into the browser page build (`:omkamra.xmp`
  in `shadow-cljs.edn`); a ClojureScript-side change is only verified once the
  page build compiles it (`R8`).
