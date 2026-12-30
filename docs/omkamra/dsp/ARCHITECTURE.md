# omkamra.dsp — Architecture

A human-readable guide to what `omkamra.dsp` does, how its pieces fit
together, and the workflows for writing, compiling, running, and testing DSP
code.

This guide lives outside the dated `YYYYMMDD-*` directories under
`docs/omkamra/dsp/` because those directories are historical plan records that
may be superseded by newer work.

---

## What `omkamra.dsp` is

`omkamra.dsp` is a small, C-like, statically bounded DSP language embedded in
Clojure data. Authors write DSP functions and stateful block processors using
Clojure macros (`dsp/defn`, `dsp/fn`, `dsp/defstruct`, `dsp/def`). Bodies are
**captured as portable data descriptors** — never executed as ordinary Clojure
— linked into a closed compilation unit, lowered into one **portable IR**, and
compiled to four backends:

| Target | Where it runs | What `dsp/compile` produces | Purpose |
|---|---|---|---|
| `:interpreter` | JVM & browser (`.cljc`) | In-process closure / instance factory | Executable semantic oracle |
| `:jvm` | JVM (`insn` bytecode) | Compiled `DspKernel` / `DspProcess` classes | Native JVM audio path |
| `:js` | Browser / Node (via Squint) | Standalone ES module (`createKernel`, zero `squint_core` deps) | Web / AudioWorklet execution |
| `:wasm` | Browser / Wasm runtimes | WAT text + linear-memory ABI (`:bytes nil`, assembled by WABT `1.0.39`) | Web / AudioWorklet high-perf execution |

Because the entire front end (`capture`, `descriptor`, `linker`, `ir`,
`builtins`, `literals`, `numbers`, `compiler`, `source`, `sci`) and the
`:interpreter`, `:js`, and `:wasm` backends are `.cljc`, **the same compiler
pipeline runs both on the JVM and inside the browser** (via SCI + Squint).

---

## Core concepts (the three axes)

Since `D96`, the codebase separates three distinct axes:

1. **World** (where compilation/hosting happens): **JVM** vs **browser**.
   - JVM world: `omkamra.dsp` (`dsp.cljc`), `omkamra.dsp.hosts.jvm`.
   - Browser world: `omkamra.dsp` (`dsp.cljc`) over `hosts/browser.cljs`, which
     assembles whatever it is asked for from an artifact — a WABT capability
     probe and `assemble-wasm!`, `voice-kernel!`/`bus-kernel!`,
     `compile-synth!`/`synth-pool!`, and `install-worklet!` with the per-artifact
     registration shim. The testbed reconstructs nothing any more.
2. **Target** (what code is emitted): `:interpreter`, `:jvm`, `:js`, `:wasm`
   under `src/omkamra/dsp/targets/`.
3. **Kernel** (how a target's compiled artifact is wrapped to drive a voice
   pool or post-mix bus): `src/omkamra/dsp/kernels/{interpreter,jvm,js,wasm}`,
   sharing planar mixing/containment (`kernels/mixing.cljc`), flat parameter
   region helpers (`kernels/regions.cljc`), and the one pool description all four
   voice and all four bus kernels share (`kernels/pool_support.cljc`).

---

## Features available today

### Language & data model
- Scalar types: `:float` (f32 or f64 precision chosen at compile time), `:int`
  (32-bit signed), `:boolean`.
- Float literal typing (`D78`): plain EDN map `{:dsp/float x}` (reader tag
  `#dsp/float`). JVM macros box automatically; the browser SCI front end
  recovers exact spellings (`2.0` vs `2`) from source text (`D91`/`D92`).
- Control flow & state: mutable locals, `do`, `set!`, conditionals, bounded
  `while` loops, persistent state fields, named records / `dsp/defstruct`
  (including arrays of records with array fields, `D71`), preallocated local
  scratch arrays, read-only constant tables, circular-buffer delay lines with
  interpolation, and stateful module composition.
- Math & bitwise builtins: integer bitwise/shift ops, portable scalar math,
  transcendentals (`:polynomial` or `:table` mode on Wasm at f32).
- Function entries (`:entry :function`, scalar) and process entries
  (`:entry :process`, block processor with channels, controls, lanes, shared
  parameters, state, and special slots such as `:activity`).
- Recursion is rejected at link time; definitions returning records or using
  scratch arrays are inlined (`^:inline` or `D47`'s `uncallable` set).

### Standard library (`src/omkamra/dsp/library/*.cljc`)
9 portable `.cljc` namespaces (reference rendered by `omkamra.dsp.library.doc`):
`oscillator`, `envelope`, `noise`, `pitch`, `control`, `effect`, `filter`,
`delay`, and `math`. All compile identically on JVM and browser.

### Instrument, pool, fusion & modulation layer
- **Process instances** (`instance.cljc`): independent mutable state handles
  over one immutable compiled artifact; the JVM's raw primitive ABIs live in
  `targets/jvm.clj`, beside the target rather than in a separate namespace.
- **Events, scheduling & sequencer** (`event.cljc`, `schedule.cljc`,
  `sequencer.cljc`, `worker.cljc`): validated timestamped events, lock-free
  ring buffer on JVM, exact frame-offset block splitting, Web Worker event
  production (`:omkamra.dsp.worker` Shadow build).
- **Synth bundle & voice pool** (`synth.cljc`, `synth/bundle.cljc`,
  `synth/pool.cljc`): portable description normalization, ABI-derived runtime
  config, polyphonic voice allocation/stealing, tail-aware freeing via
  `:activity`, per-voice lanes, per-channel lanes (`:bend`), shared parameters,
  and non-finite containment (`:reset`, `:sanitize`, `:off`).
- **Combinators & fusion** (`combinators.cljc`, `fusion.cljc`, `graph.cljc`):
  `unison`, `poly` (fusing `S` voice slots into one compiled process with
  per-slot identity even when stateless, `D70`), `gate-latch` (per-call-site
  gate skipping for module-shaped *and* process-shaped `:void` voices, `D106`),
  `through` / effect chaining.
- **Instrument & modulation** (`instrument.cljc`, `instrument/program.cljc`,
  `modulation.cljc`): named instrument parameters, post-mix effect chain with
  its own lane and shared regions (`D67`) and the voice pool's non-finite
  containment applied to the summed chain (`D141`), and a modulation matrix lowered
  either to the host (`instrument-step`, a zero-allocation in-place pass, with
  `instrument-reducer` kept as the oracle it is held against) or directly into the
  DSP kernel (`kernel-reducer` with `:delay n` shift registers).

- **Safety & diagnostics** (`error.cljc`, `debug.cljc`, `ir/policy.cljc`): one
  `:dsp/error` envelope with a closed kind taxonomy and a boundary per pipeline
  stage; `:strict-safety?` turning an unbounded loop or a dynamic index into a
  refusal before target dispatch; entry and callee diagnostics; and a debug-dump
  API (`dsp/dump`) that runs the same front end (`omkamra.dsp.source/prepare`) as
  `dsp/compile`.
- **Offline rendering** (`offline.cljc`, `hosts/browser.cljs`):
  `bounce-process!` drives a `dsp/process!` holder — interpreter, JVM, or the
  browser's synchronous JS/Wasm runner — in blocks, with an optional fixed or
  threshold tail drain, caller-owned or auto-materialized output, a streaming
  `:on-chunk` sink, progress, and cancellation. `bounce-target!` drives a
  `RenderTarget` or a `Sequencer` the same way. The browser runner
  (`hosts.browser/process-runner`) takes an already-loaded `createKernel` factory
  or `WebAssembly.Module`, so a batch render needs no `OfflineAudioContext`.
- **Reference synth** (`examples/reference_synth.cljc`): portable voice and
  instrument definition used across JVM, JS, and Wasm acceptance checks.
- **AudioWorklet adapters** (`worklet_adapters/{js,wasm,pool_worklet}.cljs`):
  squint-idiom `AudioWorkletProcessor` classes for a single kernel (mono or fused)
  and, for the pool runtime, a Shadow `:esm` module (H1) — installed from the
  canonical `:regions`-based artifact ABI metadata through `hosts/browser.cljs`,
  with no `squint_core` import and no dynamic `import()`. The per-voice adapters'
  `process()` allocates nothing in steady state; the pool runtime renders a split
  block into processor-owned planes per channel.

---

## Compilation & runtime pipeline

```mermaid
flowchart LR
    A["DSP Source<br/>(dsp/defn, dsp/fn, or string)"] --> B["Capture<br/>(capture.cljc / sci.cljc)"]
    B --> C["Descriptor<br/>(descriptor.cljc + literals.cljc)"]
    C --> D["Linker<br/>(linker.cljc / registry.cljc)"]
    D --> E["Portable IR<br/>(ir/* behind the ir.cljc facade, + builtins.cljc)"]
    E --> F["compiler.cljc<br/>(capability check + ABI)"]
    F --> T1["targets/interpreter.cljc<br/>(oracle)"]
    F --> T2["targets/jvm.clj<br/>(insn bytecode)"]
    F --> T3["targets/js.cljc<br/>(Squint ES module)"]
    F --> T4["targets/wasm.cljc<br/>(WAT + linear memory ABI)"]
    T4 --> W["WABT 1.0.39<br/>(browser-side WAT -> bytes)"]
    T1 & T2 & T3 & W --> K["Kernels<br/>(voice & bus + mixing + regions)"]
    K --> P["synth/pool.cljc &<br/>instrument/program.cljc"]
```

---

## Repository map

| Path | Role |
|---|---|
| `src/omkamra/dsp.cljc` | The facade for both worlds: the definition macros, `link`, `compile` (the JVM side registering the `:jvm` target), and the re-exported instance lifecycle. A browser has no runtime namespace resolution, so it reaches a definition's calls through `:dsp/dependencies` or supplied `:definitions`/`:namespaces` rather than a seeded registry (`T7`). |
| `src/omkamra/dsp/capture.cljc`, `source.cljc`, `source_reader.cljc`, `sci.cljc`, `registry.cljc`, `library_registry.cljc` | Source-text reading, literal recovery, SCI evaluation, portable definition lookup |
| `src/omkamra/dsp/descriptor.cljc`, `literals.cljc`, `numbers.cljc`, `names.cljc`, `readers.cljc`, `builtins.cljc`, `linker.cljc`, `compiler.cljc`, `capabilities.cljc`, `forms.cljc`, `error.cljc`, `debug.cljc` | Portable front end, linking, ABI calculation, compilation dispatch, the one target list, shared form predicates, the `:dsp/error` envelope, and the debug dumps |
| `src/omkamra/dsp/ir.cljc` over `ir/{lowering,inline,canonical,policy}.cljc` | The IR: a facade over lowering, inlining, canonical text, and host policy |
| `src/omkamra/dsp/targets/{capability,common,interpreter,js,wasm}.cljc`, `jvm.clj` | Target capabilities, the shared identifier/ABI-flag rules, and the four backends |
| `src/omkamra/dsp/kernels/{mixing,regions,pool_support,interpreter}.cljc`, `jvm.clj`, `{js,wasm}.cljs` | Voice and bus kernels wrapping compiled artifacts for pools and instruments, and the pool description they share |
| `src/omkamra/dsp/hosts/jvm.clj` | JVM world assembler (`voice-kernel`, `bus-kernel`, `compile-synth`, `synth-pool`, `compile-instrument`, `instrument-pool`) |
| `src/omkamra/dsp/hosts/browser.cljs` | Browser world assembler: WABT probe and `assemble-wasm!`, kernels, synths, instruments, and `install-worklet!` |
| `src/omkamra/dsp/instance.cljc` | Process instance lifecycle (portable; the JVM's raw primitive ABIs are in `targets/jvm.clj`) |
| `src/omkamra/dsp/synth.cljc`, `synth/{bundle,pool}.cljc` | Synth description normalization, world-independent bundle, polyphonic voice pool |
| `src/omkamra/dsp/instrument.cljc`, `instrument/program.cljc` | Instrument abstraction and post-mix chain lowering / live host |
| `src/omkamra/dsp/combinators.cljc`, `fusion.cljc`, `graph.cljc`, `modulation.cljc` | Definition transformers, fusion mapping, modulation matrix |
| `src/omkamra/dsp/event.cljc`, `schedule.cljc`, `sequencer.cljc`, `worker.cljc` | Events, sample-accurate scheduling, Web Worker entry |
| `src/omkamra/dsp/offline.cljc` | The portable offline bounce (`bounce-process!`, `bounce-target!`); `hosts/browser.cljs` adds the synchronous JS/Wasm `process-runner` |
| `src/omkamra/dsp/worklet_adapters/{js,wasm,pool_worklet}.cljs` | Squint-compiled per-voice `AudioWorkletProcessor` adapters, and the pool runtime's Shadow `:esm` module |
| `src/omkamra/dsp/library/*.cljc`, `library/doc.clj` | Standard library and reference generator |
| `src/omkamra/dsp/examples/{demo_synth.clj,reference_synth.cljc}` | Example synths and reference acceptance fixture |
| `src/omkamra/dsp/harness/*`, `tests/*` | The catalog, the systematic operator vectors and the refusal table, the shared conformance plans, one comparator for both worlds, exact diff/emission/number-formatting checks, the browser runner and testbed, the worklet source generator, the benchmarks, and 30 JVM test namespaces |
| `src/omkamra/dsp/wabt-fs-stub.js` | Empty CommonJS stub for `"fs"`/`"process"` required by WABT's Emscripten bundle in Shadow |

---

## Typical workflows

### 1. Define and compile a DSP process (JVM)

```clojure
(require '[omkamra.dsp :as dsp])

;; The options map precedes the params vector (N7); `:state` and `:process`
;; are its keys, and a control names one of the parameters.
(dsp/defn one-pole
  "A one-pole lowpass, as a process."
  {:state [{:name y :init 0.0}]
   :process {:input :sample
             :controls [{:name coeff :default 0.5}]}}
  [sample coeff]
  (let [next (+ (* (- 1.0 coeff) sample) (* coeff y))]
    (set! y next)
    next))

;; Compile for any of :interpreter, :jvm, :js, :wasm
(def jvm-art  (dsp/compile one-pole {:entry :process :target :jvm :precision :f32}))
(def js-art   (dsp/compile one-pole {:entry :process :target :js  :precision :f32}))
(def wasm-art (dsp/compile one-pole {:entry :process :target :wasm :precision :f32}))

;; Run an independent JVM instance through one explicit ABI context
(def inst (dsp/create-instance jvm-art))
(def input (float-array 4))
(def output (float-array 4))
(dsp/process! inst {:input input :output output :frames 4 :sample-rate 48000.0
                    :controls [0.25]})
(dsp/destroy! inst)
```

On the browser side, `omkamra.dsp/compile` takes either a macro-captured
descriptor (with `{:definitions {...}}` for user helpers) or a **source string**
evaluated via SCI.

### 2. Build and run a synth or instrument (JVM today)

```clojure
(require '[omkamra.dsp.hosts.jvm :as host])

(def compiled (host/compile-synth synth-description {:target :jvm :fusion {:slots 8}}))
(def pool     (host/synth-pool compiled))
;; Drive via omkamra.dsp.synth.pool: note-on!, note-off!, set-lane!, render!
```

For full instruments with a post-mix effect chain and modulation matrix, see
`omkamra.dsp.instrument`, `omkamra.dsp.instrument.program`, and
`omkamra.dsp.examples.reference-synth`.

### 3. Develop, reload, lint, and test

All JVM work runs inside the **single running development JVM** via nREPL (no
subprocess JVMs, see `RULES.md` `R1`/`R2`):

- **Reload changed namespaces:** `(omkamra.dev.tools/reload)` (`R3`).
- **Lint & format changed paths:** `clj-kondo` / `cljfmt` over
  `src/omkamra/dsp` and `src/omkamra/dsp.cljc` (`R4`).
- **JVM test suite:** `(omkamra.dsp.tests.suite/run-jvm)` via nREPL.
- **Browser test suite:** driven from nREPL through
  `omkamra.dsp.harness.browser` (headless Chromium via spel against the
  on-demand Ring + Shadow testbed server). Three Shadow builds in
  `shadow-cljs.edn` are this project's: `:omkamra.dsp.harness.testbed` (the page),
  `:omkamra.dsp.worker` (the off-thread event producer), and
  `:omkamra.dsp.pool-worklet` (an `:esm` module served as assets, which a check
  sees only after it recompiles).
- **The gate:** `(omkamra.dsp.tests.suite/run-all!)` — the JVM suite and the page
  run once each, reported as three target verdicts
  (`omkamra.dsp.harness.suites.{jvm,js,wasm}`), each with its own rows, its own
  coverage reading and its own budgets, plus the parity table (341 cases, 0 gaps)
  and the reading of which checks each target owns. `run-jvm` and `run-browser` are
  the halves alone; `parity` is the four-target table. The JVM suite is its own half; the two browser verdicts are
  **partitions of one full page run**, not runs of their own, because the shared
  checks are most of both (36 of 58 and of 58 rows) — one page run, three verdicts,
  ~89s rather than 146s. Every suite carries a budget arm
  (`omkamra.dsp.harness.bench/check-budgets!`) over `budgets.edn`'s six JVM
  sensors and the browser targets' three each (`D134`/`D135`); a configured budget
  with no sensor fails rather than passes.
- **Two-world equivalence:** compares JVM vs browser-compiled JS/WAT/IR across
  the catalog and the source cases, guaranteeing the JVM and browser compilers
  agree.

The suite runs as three nREPL-runnable target verdicts over the shared
comparison and vector modules. Its budgets are real (`budgets.edn`, six JVM and
three browser sensors), and the worklet-isolate zero-allocation check is the CDP
runtime arm with its documented page-side fallback (`D135`), because a worklet
isolate is unaddressable.
