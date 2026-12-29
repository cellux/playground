---
playground-project: omkamra.dsp
playground-description: Audio DSP compiler for four targets (interpreter, JVM, JavaScript, Wasm), with voice pools, modulation, sequencing, and browser and Worklet hosts.
---

# `omkamra.dsp`

Read an entrypoint namespace before exploring its implementation. Its public
functions are the discovery API, and its docstrings point to lower-level
namespaces when necessary.

The project is two worlds in one tree, and that shapes how you work in it. The
portable `.cljc` core and the `.clj` JVM host can be required from the running
development JVM; `hosts/browser.cljs`, `kernels/js.cljs`, `kernels/wasm.cljs`, and
`worklet_adapters/*.cljs` are ClojureScript — read them from here, but a browser
check is what runs them (`omkamra.dsp.harness.browser/run!`).

## Project guidance

- [`TRAPS.md`](TRAPS.md) — non-obvious behavior of *this project's own* harness,
  checks, and testbed, as `DSP-T*`. The repository-wide [`TRAPS.md`](../../../TRAPS.md)
  is for the tools and platforms the project is built on, and both say which is
  which when an entry moves.
- Plans, newest first. Read the newest one first.
  - [`docs/omkamra/dsp/20261227-completion/`](../../../docs/omkamra/dsp/20261227-completion/)
    — the active plan. `CURRENT_STATUS.md` is what is open, `PLAN.md` and
    `PHASES.md` the roadmap and each slice's state, `CURRENT_ARCHITECTURE.md` the
    shape of the code, `DECISIONS.md` the numbered decisions, `DIARY.md` the
    narrative (its last entry is the handoff).
  - [`docs/omkamra/dsp/20261023-mvp/`](../../../docs/omkamra/dsp/20261023-mvp/) — the
    MVP that got here: `README.md`, `LIBRARY.md`, `MODULATION.md`, `TESTING.md`,
    and the same set of plan files.

## Feature discovery

Authoring, compiling, and inspecting:

- `omkamra.dsp` — the authoring facade: `defn`/`def` capture a DSP definition as a
  descriptor, `compile` lowers one for a target, `link` builds a compilation unit,
  `process!` runs an artifact or an instance against an explicit ABI context, and
  `dump` returns every stage as pure data.
- `omkamra.dsp.instrument` — build an instrument value out of a description, a
  voice, effects, and the modulation matrix (`instrument`, `voice`, `effects`,
  `routes`).
- `omkamra.dsp.library-registry` — the DSP library's namespaces in reference order
  (`library-namespaces`) and a registry seeded with all of them; it is the one
  inventory, and `omkamra.dsp.library.doc/render` builds the reference page from it.
- `omkamra.dsp.capabilities` — every compilation target, in one place
  (`target-ids`), which is the list anything else should read rather than repeat.
- `omkamra.dsp.debug` — the compile-stage dumps, and `omkamra.dsp.error` the
  `:dsp/error` envelope and its boundary.

Hosting a voice or a synth:

- `omkamra.dsp.hosts.jvm` — compile and host a synth or instrument on the JVM
  (`compile-synth`, `compile-instrument`, `synth-pool`, `voice-kernel`, `bus-kernel`).
- `omkamra.dsp.synth.pool` — the voice pool: notes, lanes, parameters, `render!`,
  stats, and voice snapshots, over the four kernels' one protocol.
- `omkamra.dsp.modulation` — the modulation matrix: `instrument-step` is the
  zero-allocation host step and `instrument-reducer` the readable oracle it is held
  against.
- `omkamra.dsp.render-target` — the `RenderTarget` protocol: what the sequencer
  renders (a voice pool, a live instrument, or a host's own target), and
  `render-target?` the capability test that replaced the `(map? …)` guess.
- `omkamra.dsp.sequencer` with `omkamra.dsp.schedule` — the host render loop and
  its block segmentation, and with `omkamra.dsp.event` its bounded event queue.
  It drives `RenderTarget`s, so one API covers a mono pool, a stereo pool, and a
  live instrument, and refuses a set whose widths or precisions disagree.
- `omkamra.dsp.hosts.browser` and `omkamra.dsp.worklet-adapters.*` — the page host
  and the per-voice and pool AudioWorklet runtimes (ClojureScript).

Checks, fixtures, and measurement:

- `omkamra.dsp.tests.suite` — the entrypoints. The gate is `run-all!`: the JVM
  suite and the page run once each, read as three target verdicts
  (`omkamra.dsp.harness.suites.{jvm,js,wasm}`) plus `parity` and the coverage
  reading. `run-jvm` and `run-browser` are the halves on their own, `parity` the
  four-target table, and `suite-entrypoints` the per-target narrowed runs, by id.
- `omkamra.dsp.harness.suites` — which checks and namespaces each target owns,
  the reading over a run (`coverage`, `arm-result`, `suite-coverage`), and each
  arm's budget targets. A target's membership is data here and nowhere else.
- `omkamra.dsp.harness.browser` — open the testbed and run checks, all of them or a
  selection (`run!`), time the browser hosts (`bench!`), and read a result
  (`check-names`, `coverage`, `parity`, `failures`, `assert-passed!`).
- `omkamra.dsp.harness.conformance` — the case plans and payloads the browser page
  and the JVM suite share, so one case is one case on both sides, and
  `omkamra.dsp.harness.compare` the one comparator both worlds read: the exact leaf
  rule, the single tolerance and the target allowed it, and a difference reported
  as a path and a kind rather than a boolean.
- `omkamra.dsp.harness.catalog` and `omkamra.dsp.harness.fixtures` — the catalog of
  cases and the voices and descriptions the two suites and the testbed share.
- `omkamra.dsp.harness.vectors` — the systematic sweep: one `:process` case per
  operator, each swept through a pool of floats (or of integers that are exact at
  both precisions), run by `omkamra.dsp.tests.vectors` on the JVM and by the
  "operator vectors" check in the page. Its `structural-forms` is the *complement*
  of the operator table, and the JVM test asserts the two partition the linker's
  language symbols; its `emulated-pool` bounds a Wasm-emulated operator's sweep to
  the domain the emulation is answerable in; and `refusals` is the negative half —
  one entry per `:dsp/error` kind, run by `omkamra.dsp.tests.refusals` on the JVM
  (which asserts the kinds are exactly `error/kinds`) and by the "refusals" check
  in the page. Add an operator or a kind, and a test fails until it has an entry.
  A *definition* in the refusals table is compiled by both worlds, so its float
  literals carry `#dsp/float` (`DSP-T4`).
- `omkamra.dsp.harness.emission` — what the JavaScript and Wasm targets emit for
  one definition, per precision, and `omkamra.dsp.harness.worklet` the standalone
  source generated for a per-voice worklet adapter.
- `omkamra.dsp.harness.bench` — the benchmark arms and their report.

## Running things here

- `omkamra.dsp.tests.suite/run-all!` is the gate: the JVM suite plus the browser
  suite, reported as three target verdicts (JVM, JavaScript, Wasm) with their
  budgets and the parity table — around 80s, because the two browser verdicts are
  partitions of one page run rather than runs of their own. The repository-wide
  [`RULES.md`](../../../RULES.md) is what a change owes it. Narrowing a browser run
  (`:only`) is `run-browser`'s: a narrowed page run has no whole partition to read.
- The browser suite needs the testbed page build (`:omkamra.dsp.harness.testbed` in
  `shadow-cljs.edn`) and, for the pool checks, the `:omkamra.dsp.pool-worklet` ES
  module. That one is an `:esm` build served as assets, so changing
  `worklet_adapters/pool_worklet.cljs` is only visible to a check after that build
  recompiles — a running watcher does it; start the shadow server in-process before
  compiling by hand.
- `dsp/defn`, `dsp/fn`, `dsp/defstruct`, and `dsp/def` have clj-kondo hooks in the
  repository's `.clj-kondo/` config, so the linter understands their bodies. Do not
  silence a complaint about them with an ignore before checking the hook.
- Measurements this project has already been burned by: time Wasm in a browser,
  never through Node, and read allocation at the JIT tier it settles at — the
  reasons are in the completion plan's decisions (`D116`, `D119`).
- The library reference page is rendered from the library inventory, not written by
  hand (`omkamra.dsp.library.doc`).
