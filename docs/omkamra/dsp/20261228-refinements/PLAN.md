# `omkamra.dsp` — Post-MVP Refinements Plan

**Date:** 2026-12-28
**Status:** Ready for implementation (independent review: `READY`)
**Scope:** Eleven targeted refinements (`N1`–`N11`) identified during the post-MVP architectural walkthrough of `src/omkamra/dsp/`, `src/omkamra/dsp.clj`, and `src/omkamra/dsp.cljs`.

---

## 1. Goals

Make `omkamra.dsp` cleaner, more symmetric between Clojure and ClojureScript, better layered between DSP math and host policy, and ready for real multi-track / stereo DAW-style usage:

1. **Symmetric, self-contained CLJ/CLJS authoring and compilation** (`N1`, `N4`, `N5`, `N8`).
2. **Cleaner DSP language surface and calling conventions** (`N6`, `N7`, `N9`).
3. **True multi-channel audio above the voice level** (`N2`, `N3`).
4. **Clearer instrument and modulation boundaries** (`N10`, `N11`).

## 2. Explicit Non-Goals

Items deliberately left unchanged in this milestone:

- Keeping `dsp/link` named `link` (source-level whole-program linking).
- Keeping `fusion` (`comb/poly` / `:fusion {:slots S}`) as an opt-in with the multi-instance voice pool as the default.
- Keeping the 16-channel MIDI pitch-bend bank and `:channel` lane scope in `synth/pool.cljc`.
- Keeping the sync vs. async naming split (`hosts/jvm.clj` without `!`, `hosts/browser.cljs` Promise-returning functions with `!`).
- Keeping `:float->int :native` (unrelated to the `:native` source evaluator removed in `N4`).
- No new DSP standard-library modules or new compilation targets.
- No changes to the conservative bitwise-equal optimizer scope (`ir/optimize.cljc`).

## 3. Summary of Requirements & Dependency Order

| ID | Summary | Category | Depends on |
|---|---|---|---|
| **N4** | Remove `:evaluator :native` from public `omkamra.dsp` / `source/evaluate` | API cleanup | — |
| **N5** | Stop re-exporting `process-checked!` / `process-unchecked!` from `dsp.clj` | API symmetry | — |
| **N8** | Drop packed `[{:params ...} body]` form from `dsp/defn` / `dsp/fn` | Syntax cleanup | — |
| **N9** | Rename language form `field` → `get-field` | Naming | — |
| **N10** | Rename `omkamra.dsp.instrument/with-effect` → `with-bus-effect` | Naming | — |
| **N1** | `&env` alias/refer resolution + auto `:dsp/dependencies` + opt-in `library_registry` | Front-end / CLJS | — |
| **N6** | Unify `:void` buffer-writing voices/effects and value-returning functions via tuples | Core IR / ABI | — |
| **N7** | Move `:shared`, `:lane`, `:has-lane` out of `:process :controls` to compile/synth binding | Core IR / ABI | — |
| **N2** | True stereo / multi-channel post-mix buses (replacing dual-mono per-channel bus) | Instrument | **N6**, **N10** |
| **N11** | Stop requiring unused modulation-source controls on voice DSP parameter lists | Modulation / Synth | **N7** (recommended) |
| **N3** | Decouple `sequencer.cljc` from hardcoded mono `pool/render!` / 1D scratch | Sequencing | **N2** (optional for tests) |

Recommended order: quick low-risk cleanups (`N4`, `N5`, `N8`, `N9`, `N10`) → front-end (`N1`) → core language/ABI (`N6`, `N7`) → host/instrument/sequencing (`N2`, `N11`, `N3`).

---

## 4. Detailed Specifications

### N1 — Static CLJS alias/refer resolution, automatic `:dsp/dependencies`, and opt-in `library_registry`

**Problem:**
1. `src/omkamra/dsp.clj`'s `macro-aliases` / `macro-refers` read Clojure's `*ns*`, which does not contain ClojureScript `:require`/`:as`/`:refer` mappings. Static `.cljc`/`.cljs` DSP definitions must write cross-namespace calls fully qualified.
2. `dsp/defn` / `dsp/fn` emit a quoted literal map, so the CLJ/CLJS compiler never sees callee or struct symbols as real references. Callers in CLJS must manually pass `:definitions {...}` for every user helper, and `omkamra.dsp.cljs` eagerly requires `omkamra.dsp.library-registry` (pulling all 9 library namespaces into every CLJS bundle even if unused).

**Design:**
1. **Namespace resolution from `&env`:**
   - In `src/omkamra/dsp.clj`, inspect `(:ns &env)`:
     - When present (ClojureScript macroexpansion): extract `:name`, `:requires` (filtering to alias → target-ns mappings, excluding `:require-macros`-only entries and self-entries), and `:uses` (referred symbol → qualified target symbol).
     - When absent (JVM Clojure): keep existing `*ns*` inspection (`ns-name`, `ns-aliases`, `ns-refers`).
   - Both worlds feed `capture/capture-function` and `capture/capture-struct`; no `cljs.*` namespace is required by `dsp.clj`.
2. **Complete `:resolution` capture in `capture/capture-function`:**
   - `src/omkamra/dsp/capture.cljc:181` currently computes `:resolution` only from `(reference-symbols body)`. Expand it to also include symbol references from `:state[i] :next`, `:state[i] :struct`, and `:return-type` (when not in `#{:float :int :boolean :void}`).
3. **Automatic `:dsp/dependencies` emission:**
   - After `capture/capture-function` produces the descriptor, compute the set of external callee/struct symbols referenced by:
     - Call head symbols in `:body` and `:state[i] :next` (resolved through `:resolution` + defining namespace).
     - `:struct` symbols in `:state` declarations.
     - Record struct symbols in `:return-type` (when not in `#{:float :int :boolean :void}`).
   - Exclude:
     - `linker/language-symbols` (updated for `N6`/`N7`/`N9`).
     - Lexical bindings (`let` locals, parameters, `:state` names).
     - Head-position field access forms `(record :field)` (2-element list whose second arg is a keyword, per `ir/lowering.cljc:641-654`) and `:state` record names.
     - Self-references (so recursive definitions fail at link time with `:cyclic-dependency`, never at `def` init time with unbound Var / TDZ).
   - Emit `(assoc '<descriptor> :dsp/dependencies {<qualified-id> <ref> ...})` where:
     - On JVM: `<ref>` is `#'<sym>` (preserves live REPL redefinition; `capture/carried-definitions` already derefs Vars).
     - On CLJS: `<ref>` is `<sym>` (direct JS variable reference; enables Closure dead-code elimination and catches missing requires / typos at compile time).
   - If the dependency map is empty, emit the plain quoted descriptor as today.
   - `dsp/defstruct` does **not** emit `:dsp/dependencies`: `capture/capture-struct` (`capture.cljc:203-223`) and `descriptor.cljc` only support inline nested `:fields`, never nested `:struct` references.
4. **Fix `descriptor/normalize` and `linker.cljc` for Vars and `:struct` entries:**
   - `src/omkamra/dsp/descriptor.cljc:257` declares `[:dsp/dependencies {:optional true} [:or nil? [:map-of symbol? [:map]]]]`, which rejects JVM Vars. In `linker/as-definition` (`src/omkamra/dsp/linker.cljc:104`), strip `:dsp/dependencies` *before* calling `descriptor/normalize` (after `source/link-definition` has collected transitive carried deps via `capture/carried-definitions`), keeping normalized descriptors pure EDN.
   - `linker/normalize-definitions` (`linker.cljc:112-128`) currently rejects `:dsp/kind :struct` entries, and `resolve-structs` / `resolve-return-struct` (`linker.cljc:227-269`) ignore `:definitions`. Partition `:definitions` / carried dependencies into `:functions` (`:dsp/kind :function`) and `:structs` (`:dsp/kind :struct`), and consult `:structs` before calling `resolve-id` in both `resolve-structs` and `resolve-return-struct`.
5. **Pass `:library` into linking in `source/compile :source`:**
   - `src/omkamra/dsp/source.cljc:105-108` currently passes only SCI's captured `:definitions` into `link-definition`, and `sci/evaluate-source` (`src/omkamra/dsp/sci.cljc:191-192`) does not return `:library` entries. Merge `(:library options)` into `:definitions` (handling both `:function` and `:struct` descriptors) before calling `compile :definition`, so dynamic source strings work on CLJS and with custom `:library` subsets on JVM.
   - Update `src/omkamra/dsp/harness/equivalence.cljs:215` to pass `:library` explicitly when compiling source strings.
6. **Portable requires in library `.cljc` files and kondo hook:**
   - Move cross-namespace `:require`s in `src/omkamra/dsp/library/{control,delay,effect,filter}.cljc` out of `#?(:clj ...)` so CLJS sees the emitted symbol refs in `:dsp/dependencies`.
   - Update `.clj-kondo/hooks/dsp.clj` so `clj-kondo` understands the referenced symbols inside `dsp/defn`/`dsp/fn` bodies (avoiding false unused-var/namespace lint warnings without adding ignores).
7. **Decouple `library_registry.cljc` from `dsp.clj` and `dsp.cljs`:**
   - Remove the unconditional `(:require [omkamra.dsp.library-registry ...])` from `src/omkamra/dsp.cljs` and remove `library-definitions` lazy loading from `src/omkamra/dsp.clj`.
   - Keep `src/omkamra/dsp/library_registry.cljc` as an opt-in leaf namespace (used by `library/doc.clj`, tests, harness equivalence, and callers compiling dynamic SCI source strings who pass `{:library library/library-definitions}` explicitly — or a custom subset).
   - Default `omkamra.dsp.cljs`'s resolver to empty (relying on `:dsp/dependencies` for static code and explicit `:definitions` / `:library` for dynamic sources or symbol-based synth descriptions).
8. **Allow descriptor maps in `synth/normalize-voice` (keeping `:runtime` pure EDN):**
   - Update `src/omkamra/dsp/synth.cljc:277` to accept `:function` descriptor maps in addition to Vars and qualified symbols (matching `src/omkamra/dsp/synth/bundle.cljc:45`), so static CLJS synth descriptions can reference voice descriptors directly without needing a manual `:definitions` map. (Symbol-based descriptions with `:definitions` continue to work.)
   - Update `synth/runtime-config` (`src/omkamra/dsp/synth.cljc:529`) to store **only the normalized qualified symbol id** (via `graph/definition-id`) in `:runtime :voice-definition` — never the full descriptor map or its JVM Vars — so `:runtime` stays compact, pure EDN readable by `cljs.reader/read-string` in `worklet_adapters/pool_worklet.cljs:15`. `synth-bundle` compiles from the descriptor map on `:description :voice :definition`.

**Edge cases & failure modes:**
- **Shadowed local/param/state names & field access:** Filtered out before emitting `:dsp/dependencies`.
- **Self-reference / recursion:** Not emitted into `:dsp/dependencies`; `linker/link` still reports `:cyclic-dependency`.
- **Combinators:** `graph/derived-definition` preserves/merges `:dsp/dependencies` so combining a `dsp/defn` keeps both the wrapped definition and its transitive deps.
- **Two-world equivalence:** `:dsp/dependencies` is stripped before `descriptor/normalize`, so normalized descriptors, linked units, and canonical IR remain identical across JVM and browser.
- **JVM live redefinition:** Because JVM emits `#'sym`, redefining a helper Var and recompiling the caller sees the updated helper immediately.
- **Missing `:library` on dynamic source string:** Compiling a source string referencing a library namespace without passing `:library` fails cleanly with `:sci-error` (if `require`d in source) or `:invalid-definition` (if unresolved at link time).

**Acceptance criteria:**
- Static `.cljs` / `.cljc` `dsp/defn` can call cross-namespace library/helper functions and `dsp/defstruct`s via `:as` alias or `:refer` without full qualification or manual `:definitions`.
- A static `.cljs` build requiring `omkamra.dsp` and calling only `oscillator/saw-oscillator` does not pull in `omkamra.dsp.library-registry` or unused library namespaces (verified via build output / dependency graph).
- `dsp/defn` calling a misspelled/unrequired helper fails at CLJ/CLJS compile time.
- Dynamic source strings compiled with `{:library ...}` succeed on both JVM and browser; without `:library`, referencing a library namespace fails with `:sci-error` or `:invalid-definition`.
- A `synth` description whose `:voice :definition` is a descriptor map passes `synth/normalize-description` and `synth/bundle` on both JVM and CLJS without `:definitions`.
- `clj-kondo` reports no false unused-var/ns warnings on the updated library `.cljc` files.
- `omkamra.dsp.tests.suite/run-all!` passes (including two-world equivalence).

---

### N2 — True stereo / multi-channel post-mix buses

**Problem:**
`src/omkamra/dsp/instrument/program.cljc` folds `with-effect` (renamed `with-bus-effect` by `N10`) into a **mono** bus processor starting from `bus-input`, and `instrument-pool` instantiates **one independent mono bus kernel per output channel**. Stereo instruments only get dual-mono processing; cross-channel effects (ping-pong delay, cross-feedback reverb, mid/side processing) and mono→stereo expansion are impossible.

**Depends on:** `N6` (frame tuple values + asymmetric I/O channel widths), `N10` (`with-bus-effect`).

**Design:**
1. **Asymmetric input/output channel widths (shared with `N6`):**
   - Support distinct `:input-channels` and `:output-channels` in the descriptor/IR/ABI/backend stack (keeping `:channels N` as shorthand for symmetric `N → N`).
   - Update every layer that currently enforces one symmetric `:channels` count:
     - `src/omkamra/dsp/descriptor.cljc:784-788, 864-868` — remove the `"DSP process input and output channels must match"` refusal.
     - `src/omkamra/dsp/ir/lowering.cljc:2513-2532, 2589-2597` — store `:input-channels` and `:output-channels` separately; bind scalar `:float` input for width 1 and a tuple input for width > 1; derive `:output-channels` from the return type.
     - `src/omkamra/dsp/compiler.cljc:136` — expose `:input-channels` and `:output-channels` in process ABI (retaining `:channels {:count output-channels :type :int}` for compatibility).
     - `src/omkamra/dsp/targets/jvm.clj:9-49, 812-835, 1077, 1098` — add asymmetric bytecode/process interfaces for `float[] → float[][]` and `double[] → double[][]` (and general planar dispatch when `in-ch != out-ch`), and validate `:input` and `:output` buffers against their respective widths.
     - `src/omkamra/dsp/targets/wasm.cljc:241-251, 300-306` — compute `input-bytes` from `:input-channels` and `output-bytes` from `:output-channels`.
     - `src/omkamra/dsp/targets/interpreter.cljc:344-360, 637` — validate `:input` and `:output` against their respective widths.
     - All four `*-bus-kernel`s — generalize `src/omkamra/dsp/kernels/wasm.cljs:378-406` (currently hardcoded to 1D mono `input-view`/`output-view` of length `frame-capacity`), plus `kernels/{jvm.clj,js.cljs,interpreter.cljc}`, to copy planar multi-channel inputs/outputs using `:channel-stride` and distinct `:input-channels` / `:output-channels`.
     - `src/omkamra/dsp/hosts/browser.cljs:420` — compute `:inputChannels` from the input buffer's channel count (not `(count (:inputs abi))`, which is the buffer count `0`/`1`).
2. **Channel-width contract on instrument / bus:**
   - The pool output has width `pool-channels` (1 or 2 from the synth description).
   - Each bus stage infers its input width and output width from its parameter and return types (`:float` = 1, `N`-tuple = `N`):
     - **Mono → mono:** `x → y`
     - **Stereo → stereo:** `[l r] → [l' r']`
     - **Mono → stereo:** `x → [l r]` (mono pool → stereo bus!)
     - **Automatic per-channel lifting for mono effects:** When a mono `(sample, ...controls) → float` effect is placed on a multi-channel bus, `lower-bus` automatically applies it independently to each channel (each with its own call-site state partition), returning an `N`-tuple `[e(c0) e(c1) ...]`. A multi-channel effect taking a tuple receives the full tuple directly.
3. **One multi-channel bus kernel instance per instrument:**
   - `lower-bus` builds a single bus definition taking the pool's output frame (float or tuple) and returning the final output frame (float or tuple).
   - `instrument-pool` instantiates **one** bus kernel instance per instrument (instead of `channels` independent mono instances).
   - For mono→stereo expansion, `instrument-pool` allocates a pool scratch buffer of width `pool-channels` and renders the bus kernel from that scratch into the caller's `output` buffer of width `bus-output-channels`.
   - Expose `inst-program/bus-channels` (or output width on `:bus` ABI).
4. **Bus containment counter:**
   - Add a preallocated single-slot `long-array` (JVM) / `Int32Array` (CLJS) containment counter on the live instrument (`instrument/program.cljc:420-437`), incremented whenever `:reset` containment triggers on any output channel of the bus. Expose it via `inst-program/bus-stats` (matching `pool-stats` semantics; zero allocation on `render!`).
   - Under `:reset`, a non-finite sample on any channel (e.g., L) resets the entire bus instance (both L and R states) deterministically.
5. **Reference & fixture coverage:**
   - `reference_synth.cljc` continues to pass all parity/acceptance checks on JVM, JS, and Wasm (existing mono effects lifted automatically to stereo).
   - Add a true stereo→stereo cross-channel fixture effect (e.g., ping-pong delay or L/R cross-mix) and a mono→stereo fixture effect (e.g., stereo pan/spread) to prove channels truly interact.

**Edge cases & failure modes:**
- Incompatible channel widths (e.g., attaching a 2-channel-input effect after a 1-channel signal, or a 3-channel effect after a 2-channel signal) fail at `compile-instrument` time with `:invalid-definition` naming expected vs. actual widths.
- Empty post-mix chain (`effects = []`) incurs zero bus overhead and renders the pool straight into `output`.
- Post-mix bus `:lanes` and `:shared` regions continue to work across all four targets (including Wasm linear memory alignment and JS/Wasm worklet adapters).

**Acceptance criteria:**
- A mono voice pool fed through a mono→stereo `with-bus-effect` produces a 2-channel output with distinct L/R signals across all 4 targets.
- A stereo voice pool fed through a cross-channel stereo effect produces output where L depends on R and vice versa across all 4 targets.
- Existing mono effects (`chorus`, `distortion`, `feedback-delay`) still work unchanged on stereo instruments, with independent state per channel.
- A non-finite sample on one channel under `:reset` resets the entire bus instance and increments `(:containment (inst-program/bus-stats live))`.
- `hosts/browser.cljs`'s `:inputChannels` reports actual channel count (e.g. `2` for a stereo bus, `1` for mono, `0` for generator).
- `omkamra.dsp.tests.suite/run-all!` passes.

---

### N3 — Decouple `sequencer.cljc` from hardcoded mono `pool/render!`

**Problem:**
`src/omkamra/dsp/sequencer.cljc` couples sample-accurate event scheduling/dispatching to hardcoded mono rendering (`pool/render!`, 1D `output`/`scratch`/`pool-scratch`, `add-into!`, `schedule/copy-range!`). It also distinguishes a single pool from a map of pools with `(map? pool-or-pools)` (`sequencer.cljc:113-116`), which misclassifies a live `instrument/program` (a plain map `{:program ... :pool ...}`) as a map of pools.

**Design:**
1. **Explicit `RenderTarget` protocol (no `map?` ambiguity):**
   - Define a `RenderTarget` protocol (or dedicated `defrecord` wrapper + predicate `render-target?`) with:
     - `target-channels [target]` — output channel count (1 for mono, 2 for stereo, etc.).
     - `target-f64? [target]` — element precision.
     - `target-max-block-frames [target]` — max segment length.
     - `target-note-on! [target note velocity channel]`
     - `target-note-off! [target note channel]`
     - `target-set-shared-parameter! [target name value]`
     - `target-render! [target output frames sample-rate]`
   - Implement `RenderTarget` for:
     - `VoicePool` (delegates directly to `synth/pool` functions).
     - `LiveInstrument` (a `defrecord` returned by `inst-program/instrument-pool` instead of a plain map, delegating `target-set-shared-parameter!` to `inst-program/set-parameter!` so `refresh-bus-values!` runs for bus controls, and `target-render!` to `inst-program/render!`; optional pre-render modulation hook runs right inside `target-render!` or immediately before it per segment!).
   - In `sequencer/sequencer`, classify `(satisfies? RenderTarget pool-or-pools)` first — only otherwise treat it as a `{key target}` routing map.
2. **Per-segment modulation for block-partition invariance:**
   - Run any modulation step **per segment** (immediately after `dispatch-segment!`, right before rendering that segment), never once per block. This guarantees that a `:note-on`, `:note-off`, or `:parameter` event landing mid-block produces bit-identical output regardless of block size.
3. **Planar buffer-shape-agnostic scratch, sum, and copy:**
   - Reuse `omkamra.dsp.kernels.mixing` (`scratch-buffer`, `channel-of`, `clear-channels!`).
   - Add planar `copy-range!` (with `^objects` hinting matching `mixing/channel-of` to avoid reflective `aget` allocation on JVM) in `src/omkamra/dsp/schedule.cljc` (keeping the 1D path for mono).
   - Generalize `add-into!` in `sequencer.cljc` to loop across all channels using `mixing/channel-of`.
4. **Built-in handlers:**
   - `:note-on`, `:note-off`, and `:parameter` handlers call the `RenderTarget` protocol methods — so `:parameter` events targeting `:shared` bus controls (`:chorus-mix`, `:delay-feedback`, etc.) update the instrument's bus immediately via `inst-program/set-parameter!`.
5. **Zero-allocation audio path:**
   - Preallocate `scratch`, `pool-scratch`, and `ordered` cache at construction time; steady-state `sequencer/render!` allocates nothing (verified by JVM allocation sensor).

**Edge cases & failure modes:**
- Mixing targets with mismatched `target-channels` or `target-f64?` fails loudly at sequencer construction (or state update) with `:invalid-synth`.
- `offset = 0` renders straight into `output`; `offset > 0` renders into `scratch` and copies `[0..frames)` → `[offset..offset+frames)` for every channel.
- Multi-target summing: first target renders into `output`/scratch; subsequent targets render into `pool-scratch` and sum across all channels.
- Empty routing map fails loudly at construction.

**Acceptance criteria:**
- `sequencer/render!` drives a mono pool, a stereo pool, and a live stereo `LiveInstrument` (with modulation + post-mix bus) through one API.
- A single `LiveInstrument` passed directly to `(sequencer/sequencer inst)` is recognized as a single target (not a map of pools).
- `:parameter` events for instrument bus controls (e.g., `:chorus-mix`) visibly affect the rendered post-mix audio at the exact event frame.
- Block-partition invariance test passes for mono and stereo instruments with mid-block `:note-on`, `:note-off`, and `:parameter` events.
- Steady-state JVM allocation check on `sequencer/render!` reports zero allocations.
- `omkamra.dsp.tests.suite/run-all!` passes.

---

### N4 — Drop `:evaluator :native` from the public API

**Problem:**
`src/omkamra/dsp.clj` registers `(defmethod source/evaluate :native ...)` using unsandboxed `load-string`, which mutates the JVM's global `user` namespace, does not return sibling definitions in `:definitions`, and throws plain `ex-info` without a `:dsp/error` kind.

**Design:**
1. Remove `(defmethod source/evaluate :native ...)` from `src/omkamra/dsp.clj`.
2. In `src/omkamra/dsp/source.cljc`:
   - Remove `:evaluator` from `front-end-options` and explicitly reject any call passing `:evaluator` with `:dsp/error :unsupported-option` (before `descriptor/validate-options`, which would otherwise throw `:invalid-definition`).
   - Simplify `source/compile :source` to always evaluate with `:sci` (retaining lazy `requiring-resolve` on JVM so static JVM apps never load SCI).
   - Update docstrings in `dsp.clj` and `source.cljc`.
3. Move the tiny `load-string` reference helper into test/harness code (`src/omkamra/dsp/harness/conformance.clj`) and update:
   - `src/omkamra/dsp/tests/reference.clj:64` (compare SCI against the private/harness native-reader helper or macro-captured `reference-voice`).
   - `src/omkamra/dsp/harness/equivalence.cljs:249` (remove `:evaluator :sci` option from `source/evaluate` call).
4. Note: `:float->int :native` is completely unrelated and remains untouched.

**Acceptance criteria:**
- No public `:evaluator` option or `:native` evaluator method exists in `src/omkamra/dsp.clj` or `src/omkamra/dsp/source.cljc`.
- `(dsp/compile "(dsp/defn f [x] x)" {:definition 'f :evaluator :native})` throws `:dsp/error :unsupported-option`.
- Conformance and reference equivalence tests still cross-check SCI output against the native Clojure reader/macros.
- `omkamra.dsp.tests.suite/run-all!` passes.

---

### N5 — Drop `process-checked!` and `process-unchecked!` re-exports from `dsp.clj`

**Problem:**
`src/omkamra/dsp.clj` re-exports JVM-only `process-checked!` and `process-unchecked!`, making `dsp.clj` and `dsp.cljs` expose asymmetric public lifecycle APIs. `src/omkamra/dsp/kernels/jvm.clj` already requires `omkamra.dsp.instance.jvm` directly.

**Design:**
1. Remove the `defalias` entries for `process-checked!` and `process-unchecked!` (and unused `instance-jvm` require) from `src/omkamra/dsp.clj`.
2. Keep both functions intact in `src/omkamra/dsp/instance/jvm.clj`.
3. Update all call sites/assertions:
   - `src/omkamra/dsp/harness/bench.clj:692`
   - `src/omkamra/dsp/tests/process.clj:24-25` (currently asserts they are re-exported on `omkamra.dsp` — update to assert they live on `omkamra.dsp.instance.jvm` and are *absent* from `omkamra.dsp`)
   - `src/omkamra/dsp/tests/automation.clj:322-340` (6 call sites)
4. Update docstrings/docs referencing `dsp/process-checked!` / `dsp/process-unchecked!`.

**Acceptance criteria:**
- Public lifecycle Vars on `omkamra.dsp` (`.clj`) match `omkamra.dsp` (`.cljs`): `dump`, `process-instance?`, `create-instance`, `destroy!`, `invoke`, `process!`, `initialize!`, `reset!`.
- `omkamra.dsp.instance.jvm/process-checked!` and `process-unchecked!` remain intact and tested.
- `omkamra.dsp.tests.suite/run-all!` passes.

---

### N6 — Unify `:void` buffer-writing voices/effects and value-returning functions via tuples

**Problem:**
Today DSP definitions split into two incompatible shapes:
- Sample/record-returning (`:float` or struct record) — composable with `unison`, `through`, `mix`, `sum`, arithmetic.
- Buffer-writing (`:return-type :void`, using `buffer-store :output ch 0 val`) — required for multi-channel output.

This split forces duplicate branches in `comb/guard` and `comb/poly` (`with-buffers` + `buffer-load`/`buffer-store` loops), prevents `unison` from wrapping stereo voices (forcing `reference_synth.cljc` to separate `reference-source` from `reference-voice`), and requires buffer-access propagation in `linker.cljc` and `forms.cljc`.

**Design:**
1. **Concrete tuple syntax and type representation:**
   - **Construction:** vector literal `[e0 e1 ...]` in expression/return position (e.g., `[left right]`). Empty `[]` is refused with `:invalid-definition`.
   - **Destructuring / indexing:**
     - `let [[a b] expr]` destructuring binding in `let` forms.
     - `(nth t i)` for constant non-negative integer index `i` (bounds-checked at lowering time).
   - **Canonical type representation:** `{:type :tuple :count n :element :float}` (fixed-width homogeneous product of `:float` lanes; shorthand in map-spec `:params`/`:return-type` is `[:tuple n :float]`, e.g., `[:tuple 2 :float]`). Reuses the existing multi-lane product lowering machinery alongside named `:record`s.
   - **Tuple-typed parameters & argument passing:** Allow tuple-typed parameters on `dsp/defn`/`dsp/fn` (required by `N2` stereo effects `([l r] ...controls) → [l' r']` and `comb/through`), passing multi-lane arguments through the same flattened lane/slot mechanism as out-slots.
   - Update `capture.cljc`, `source_reader.cljc`, `descriptor.cljc` (`SourceForm`), `linker/language-symbols`, and `harness/vectors.cljc` (`structural-forms`) in lockstep.
2. **`if` on tuple and record values:**
   - Extend `ir/lowering.cljc:567` (`lower-if`, which currently throws `"DSP record values cannot be produced by an if"`) so an `if` whose branches return matching tuple or record shapes allocates a joined lane/slot target and writes the chosen branch into it. This is required for `comb/guard` on stereo voices (`(if open (voice ...) [0.0 0.0])`).
   - Mismatched branch tuple widths or element types fail at lowering time with `:invalid-definition` (or `:invalid-ir`).
3. **Out-slot calling convention (preserving `D47` called fusion for `:process`):**
   - For `:entry :process`: allocate callee tuple/record out-slots inside the instance arena (`scratch` region, one fixed slot per call site) and pass the slot's `out-base` offset alongside the state/scratch array pointer to `:jvm`, `:js`, and `:wasm` callees. The callee writes its result lanes directly into that caller-owned array slot (zero heap allocation on all three compiled targets; `:interpreter` returns the tuple/record value directly).
   - Update `ir/inline.cljc:340-346` (`uncallable-definition?`): a definition returning a fixed-width tuple/record (with no user-declared local scratch array) is **callable** via out-slot.
   - For `:entry :function` (no state arena): tuple/record-returning callees stay inlined.
4. **Boundary-only buffer I/O for voices/effects vs. raw indexed buffer access:**
   - The **top-level `:entry :process` wrapper** owns the block loop over `frames`, loads input channel value(s) (`:float` for width 1, tuple for width > 1) at `frame`, invokes the body once per frame, and writes the returned `:float` or tuple components into `output[ch][frame]`.
   - Remove `:void` / `with-buffers` / `buffer-store` branches from `comb/guard`, `comb/poly`, and user voices/effects (including `reference_synth.cljc`).
   - **Keep low-level indexed `buffer-load`/`buffer-store`** for raw buffer-bounds/offset access (preserving `:refuse-memory-buffer-index` in `harness/vectors.cljc:784-798` and `src/omkamra/dsp/tests/memory.clj:472`).
   - Migrate or scope `with-buffers`: keep `with-buffers` strictly for the low-level `region-buffers` test fixture (`harness/catalog.cljc:468-512`, `harness/call_fixture.cljc:73-96`), clearly marked as low-level/internal rather than part of voice authoring.
5. **Simplify combinators:**
   - `comb/guard` returns `[0.0 ...]` (matching voice width) on closed slots with zero `with-buffers` code.
   - `comb/poly` sums tuple outputs component-wise across slots with zero `with-buffers` code (preserving per-slot call partitions and `:activity` readback).
   - `comb/unison`, `comb/mix`, `comb/sum`, and `comb/through` work uniformly on scalars and fixed-width tuples (mixing mismatched widths fails loudly).
   - Update `reference_synth.cljc` to return `[(:left pair) (:right pair)]` (or tuple directly) with no `buffer-store`.

**Edge cases & failure modes:**
- Returning a tuple with non-`:float` element types or inconsistent arity across `if` branches fails loudly with `:invalid-definition` / `:invalid-ir`.
- Empty tuple `[]` is refused.
- Constant index out of range in `(nth t i)` or non-constant index `i` fails loudly at lowering time.
- Mixing mono and stereo frames in `comb/mix` / `comb/sum` fails loudly unless widths match.
- `comb/poly` with `S` stereo slots preserves `(= S (count (:call-partitions abi)))` and per-slot `:activity` readback.
- `harness/vectors.cljc` (`structural-forms`) and `tests/vectors.clj` stay in exact partition with `linker/language-symbols`.

**Acceptance criteria:**
- A stereo voice written returning `[left right]` (no `buffer-store`) composes directly with `comb/unison`, `comb/guard`, `comb/poly`, `comb/mix`, and `comb/through`.
- `comb/guard` and `comb/poly` contain zero `:void` / `with-buffers` special-case branches.
- Called fusion works for a stereo voice without forcing inlining (verified via `ir/uncallable-definition-ids` and call-partition count).
- Four-target parity (`:interpreter`, `:jvm`, `:js`, `:wasm`) holds for mono and stereo tuple-returning voices, tuple-taking effects, and `if` returning tuples.
- `:refuse-memory-buffer-index`, `tests/memory.clj:472`, and `region-buffers` remain green.
- `omkamra.dsp.tests.suite/run-all!` passes.

---

### N7 — Move `:shared`, `:lane`, and `:has-lane` out of `:process :controls`

**Problem:**
Currently, DSP definitions declare `:shared true`, `:lane true`, or `:has-lane true` inside `:process :controls` (and call `(lane control)` inside the body for `:has-lane`). This leaks host/pool storage and rate policy into reusable DSP math, duplicates `synth.cljc`'s `:scope :shared` / `:lane?`, and forces `comb/poly` and `instrument/program` to forward and police those flags. *(Note: zero files under `src/omkamra/dsp/library/` currently use `:lane`, `:has-lane`, `:shared`, or `(lane ...)`; all existing usages are in `harness/` and `tests/`.)*

**Design:**
1. **Pure control declarations in `dsp/defn`:**
   - `:process :controls` entries carry only DSP-semantic metadata: `:name`, `:type` (`:float` default, `:int`), optional `:default`, and optional `:smooth` / `:slew`.
   - Reject `:shared`, `:lane`, and `:has-lane` in `dsp/defn`'s `:process :controls` with `:invalid-definition` pointing to compile/synth binding.
   - Remove the `(lane control)` special form from `linker/language-symbols`, `ir/lowering.cljc`, and `harness/vectors.cljc` (`structural-forms`). When a control is bound as a lane, the compiled process reads the lane value transparently under the control's ordinary symbol name inside the body.
2. **Compile-time `:control-bindings` option:**
   - Add `:control-bindings` (map of `{control-sym-or-kw (:scalar | :lane | :additive-lane | :shared)}`) to `dsp/compile` (for `:entry :process`).
     - `:scalar` (default) — block-rate scalar argument.
     - `:lane` — per-voice per-frame curve from `:lanes` (replaces scalar).
     - `:additive-lane` — block-rate scalar *plus* optional per-frame curve from `:lanes` (summed automatically before the body/smoother reads the control; absent region reads `0.0`).
     - `:shared` — pool-wide `:shared` region (written once for the whole pool; accepts broadcast scalar or per-frame curve).
   - Because `:control-bindings` changes the ABI and lowered IR, include it in `compiler/resolve-options` and `ir/canonical-text`.
   - Lower `:control-bindings` to the **exact same** flat `:lanes` and `:shared` ABI regions used today (zero runtime overhead regression).
3. **`synth.cljc` schema & `synth/bundle.cljc` derivation:**
   - On `:parameters` entries, allow `:lane` values `false` (default), `:scalar`, `true` (alias for `:lane`), `:lane`, or `:additive-lane` (preserving `:lane?` compatibility or normalizing to `:lane-mode`).
   - Add optional **`:runtime-lanes`** map on the synth description (e.g., `{:bend :lane}` or `{:bend :additive-lane}`), keeping `:parameters` reserved for non-runtime names. Only valid runtime parameter names are accepted in `:runtime-lanes`; unknown keys fail with `:invalid-synth`.
   - `synth/bundle.cljc` derives `:control-bindings` directly from `:parameters` and `:runtime-lanes`:
     - `:scope :shared` on a `:float` control → `:shared`.
     - `:scope :shared` on an `:int` control (e.g., enum) → automatically stays `:scalar` (since `:shared` regions are float-only).
     - `:lane-mode :lane` / `:additive-lane` on a `:float` control → corresponding lane mode.
4. **Simplify `comb/poly` (`F4`) and remove cross-callee `(lane ...)` (`F3`):**
   - Remove `F3` cross-callee `(lane ...)` and `F4` callee `:lane-region?` / `:lane-base?` plumbing completely.
   - `comb/poly` emits plain expanded per-slot controls (`amount_0`, `amount_1`, …) and hoisted shared controls with **no** `:lane-name`/`:lane`/`:has-lane` metadata.
   - When `synth/bundle.cljc` compiles a fused `comb/poly` voice, `:control-bindings` maps each expanded per-slot lane control to its **base lane name and slot index** (e.g., `{'amount_0 {:mode :lane :lane 'amount :slot 0}}`, or `:additive-lane` equivalently), and hoisted controls keep their plain mode (`:shared`, etc.).
   - `:abi :lanes` therefore still publishes **one entry per base lane name** (`amount`) with `:lane-slots S`, preserving the existing `write-voice-lane!` contract across all four kernels (`kernels/{jvm.clj,js.cljs,wasm.cljs,interpreter.cljc}`, which compute `(+ lane-offset (* slot lane-stride lane-count))`). The `poly` entry reads slice `(s * lane-count + lane-index) * frame-capacity + frame` directly and passes a plain `:float` argument straight into slot `s`'s voice call.
5. **Migrate harness and test fixtures:**
   - Update `src/omkamra/dsp/harness/vectors.cljc:293` (binary operator vectors) and `src/omkamra/dsp/harness/catalog.cljc:180, 192` to pass `:control-bindings` rather than embedding `:lane true` in descriptors.
   - Update `src/omkamra/dsp/harness/call_fixture.cljc:61-70` (`lane-in-callee`) and `src/omkamra/dsp/harness/fixtures.clj:615-635` to pass the lane value as an ordinary parameter (matching removal of `F3`).
   - Update `src/omkamra/dsp/harness/fixtures.clj:895-907` (`worklet-controls-voice`): because `:additive-lane` sums `(+ bend lane-bend)` directly rather than `(* 1.0e-3 (lane bend))`, either declare a separate `:lane` control (e.g., `bend-mod`) or scale the lane values in cents at the sender.
   - Update `harness/conformance.clj`, `harness/equivalence.cljs:61, 88`, and `harness/testbed.cljs` to pass `:control-bindings` through both `ir/lower-process` and `compiler/compile`.

**Edge cases & failure modes:**
- Binding an unknown control name fails loudly with `:unsupported-option` / `:invalid-definition`.
- Binding `:lane`, `:additive-lane`, or `:shared` to a non-`:float` control in explicit `:control-bindings` fails loudly with `:invalid-definition` (whereas `synth/bundle.cljc` keeps `:scope :shared` `:int` parameters `:scalar` automatically).
- Specifying `:shared` and `:lane` together for the same control fails loudly.
- Writing `:shared`, `:lane`, or `:has-lane` in `dsp/defn` `:process :controls` fails loudly with `:invalid-definition`.
- Vector partition check (`tests/vectors.clj`) passes with `'lane` removed from both `linker/language-symbols` and `harness/vectors.cljc` `structural-forms`.

**Acceptance criteria:**
- The exact same `dsp/defn` voice compiles cleanly with (a) all `:scalar`, (b) `:cutoff :lane`, (c) `:cutoff :shared`, and (d) `:cutoff :additive-lane` — without editing the voice definition.
- `:shared`, `:lane`, `:has-lane` inside `dsp/defn` `:process :controls` and `(lane ...)` in bodies are rejected with `:invalid-definition`.
- `synth/bundle.cljc` produces the same `:lanes` and `:shared` ABIs driven solely from `:parameters` + `:runtime-lanes` (including `:runtime-lanes {:bend :lane}` on a stereo/worklet voice and `:int` shared parameters staying scalar).
- Fused `comb/poly` voices work with per-slot lanes without `F3`/`F4` callee plumbing.
- Four-target parity and worklet pool tests pass.
- `omkamra.dsp.tests.suite/run-all!` passes.

---

### N8 — Drop packed `[{:params ...} body]` form from `dsp/defn` / `dsp/fn`

**Problem:**
`capture.cljc` supports three parameter shapes: shorthand (`[a b]`), map-spec (`{:params [...]}`), and packed (`[{:params [...]} body]`). The packed shape is only used in 8 places across fixtures/tests (never in the library or examples) and forces special `body-parent` tracking in `capture.cljc` and `source_reader.cljc`.

**Design:**
1. Remove the packed `[{:params ...} body]` branch from `capture/capture-function` and simplify `body-parent` logic in `capture.cljc` / `source_reader.cljc` (always the enclosing definition form).
2. Migrate the 8 existing usages:
   - `src/omkamra/dsp/harness/fixtures.clj` (2)
   - `src/omkamra/dsp/tests/ir.clj` (5)
   - `src/omkamra/dsp/tests/source_reader.clj` (1 — update to test the map-spec or shorthand form).
3. Update `dsp/defn` and `dsp/fn` docstrings in `src/omkamra/dsp.clj`.
4. Passing `[{:params ...} body]` fails loudly with `:invalid-definition`.
5. Keep the map-spec `{:params [...]}` form for non-`:float` helper parameters (replacing it with metadata hints is out of scope here).

**Acceptance criteria:**
- Only shorthand (`[a b]`) and map-spec (`{:params [...] ...}`) shapes are accepted by `dsp/defn` and `dsp/fn`.
- Packed `[{:params ...} body]` fails with `:invalid-definition`.
- `omkamra.dsp.tests.suite/run-all!` passes.

---

### N9 — Rename `field` to `get-field`

**Problem:**
`field` is asymmetric with `set-field!`.

**Design:**
1. Replace `'field` with `'get-field` in `linker/language-symbols`, `ir/lowering.cljc`, `harness/vectors.cljc`, `tests/memory.clj`, docs, and any other references in `src/omkamra/dsp/`.
2. Keep keyword shorthand `(:x rec)` and `aget`/`aset` unchanged.
3. Update error messages and docstrings mentioning `field` as the operator name.

**Acceptance criteria:**
- `(get-field rec :x)` and `(:x rec)` work identically on all four targets; `(get-field ...)` matches `set-field!` naming.
- `(field rec :x)` is rejected as an unknown definition (`:invalid-definition`).
- `omkamra.dsp.tests.suite/run-all!` passes (including vector partition check against `linker/language-symbols`).

---

### N10 — Rename `omkamra.dsp.instrument/with-effect` to `with-bus-effect`

**Problem:**
`inst/with-effect` attaches an effect to the post-mix bus, not to individual voices (per-voice effects use `comb/through`). The name obscures that distinction.

**Design:**
1. Rename `with-effect` → `with-bus-effect` in `src/omkamra/dsp/instrument.cljc` and update its docstring.
2. Update all callers and tests:
   - `src/omkamra/dsp/examples/reference_synth.cljc`
   - `src/omkamra/dsp/harness/fixtures.clj`
   - `src/omkamra/dsp/tests/reference.clj`
   - docs (`CURRENT_ARCHITECTURE.md`, etc., if refreshed at completion).

**Acceptance criteria:**
- `omkamra.dsp.instrument/with-bus-effect` is the only name exported; no stale references to `with-effect` remain under `src/omkamra/dsp/`.
- `omkamra.dsp.tests.suite/run-all!` passes.

---

### N11 — Stop requiring unused modulation-source controls on voice DSP parameter lists

**Problem:**
In `src/omkamra/dsp/examples/reference_synth.cljc:169-173`, `velocity`, `mod-wheel`, and `brightness` must be declared as unused controls on `reference-voice` purely so the host-side modulation matrix (`modulation/instrument-step` / `reference.cljc`) can read them from the voice's control plan.

**Design:**
1. **Separate matrix source names from kernel control names:**
   - Valid modulation sources = `synth/runtime-parameter-names` (`:gate`, `:note`, `:velocity`, `:frequency`, `:bend`, `:detune`, `:pan`) ∪ declared `:parameters` (`:per-voice` and `:shared` from `(pool/pool-config pool)`).
   - Valid modulation targets = controls present in `:control-plan`, declared `:shared`/bus parameters, or intermediate names read by another route.
   - Update `reference/new-host` (`src/omkamra/dsp/reference.cljc:55-70`) and its callers (`src/omkamra/dsp/examples/reference_synth.cljc:321, 357`, `src/omkamra/dsp/harness/testbed.cljs:4592`) to build `scopes` from `(pool/pool-config pool)`'s `:parameters` + `synth/runtime-parameter-names` instead of `:control-plan`.
2. **Non-allocating pool accessors for `instrument-step`:**
   - Add zero-allocation public accessors on `src/omkamra/dsp/synth/pool.cljc` for its backing primitive arrays / readers (avoiding exposing internal mutation conventions):
     - Runtime source reader: e.g., `(read-runtime-source! pool voice code)` (or typed getters `pool-notes`, `pool-velocities`, `pool-frequencies`, `pool-bends`, `pool-channels`, `pool-detunes`, `pool-pans`, `pool-states`, `pool-bend-range`, returning the backing primitive arrays for read-only indexed access in `instrument-step`).
     - Parameter array read access: `read-voice-parameter` / `pool-per-voice-params` and `pool-shared-params` (backing primitive arrays for read-only indexing by parameter slot).
3. **Update both `modulation/instrument-state` (oracle) and `modulation/instrument-step`:**
   - Remove the assumption in `src/omkamra/dsp/modulation.cljc:344-362` (`instrument-state`) and `478-496` (`instrument-step`) that every per-voice source name exists in `:control-plan`.
   - Read source values directly from the pool's runtime/parameter accessors when not in `:control-plan` (and from the working effective array for modulated `:delay 0` intermediates).
4. **No compounding / no base-parameter mutation:**
   - Modulated values are written **only** into effective destination arrays:
     - Voice targets → `set-voice-controls!` (positional ABI control array).
     - `:shared` / bus targets → effective bus control array / kernel `:shared` region (never mutating `pool`'s base `shared-params` array, preserving `modulation.cljc:181`'s no-compounding invariant).
5. **Clean up `reference-voice`:**
   - Remove the unused `velocity`, `mod-wheel`, and `brightness` parameters and `:controls` entries from `reference-voice` in `src/omkamra/dsp/examples/reference_synth.cljc` (keeping `:mod-wheel` and `:brightness` in `description :parameters`).

**Edge cases & failure modes:**
- A route referencing a `:from` source that is neither in `synth/runtime-parameter-names` nor in declared `:parameters` fails loudly with `:invalid-matrix`.
- Zero-delay cycle detection and `:delay n` shift registers behave identically.
- `instrument-step` allocates zero heap memory per block on the JVM (verified by existing allocation sensor/test).
- `kernel-reducer` (DSP-side matrix lowering) continues validating against its own parameter set unchanged.

**Acceptance criteria:**
- `reference-voice` declares **only** the controls its DSP body actually uses (`velocity`, `mod-wheel`, and `brightness` are gone from its params and `:controls`).
- `reference_synth` renders identical modulated audio across JVM, JS, and Wasm (matching the updated `instrument-reducer` oracle).
- Steady-state modulation step allocates nothing.
- Repeated blocks with constant `:velocity` / `:mod-wheel` / `:brightness` produce non-compounding modulated values for both voice and `:shared`/bus targets.
- `omkamra.dsp.tests.suite/run-all!` passes.

---

## 5. Cross-Cutting Verification

Every phase implementing these requirements must satisfy:

1. **Repo rules:** Work inside the running dev JVM via nREPL (`R1`, `R2`), reload via `omkamra.dev.tools/reload` (`R3`), lint/format touched paths with `clj-kondo` / `cljfmt` (`R4`), verify every new/changed check can fail (`R5`), verify CLJS changes in the browser runtime (`R8`).
2. **Primary gate:** `(omkamra.dsp.tests.suite/run-all!)` passes with:
   - JVM, JS, and Wasm suite verdicts green.
   - Four-target parity intact (0 gaps).
   - Two-world equivalence (JVM vs. browser compiler) intact.
   - Operator vectors partition `linker/language-symbols` and refusal entries cover `error/kinds`.
   - Performance and allocation budgets in `budgets.edn` pass.
3. **Browser builds:** Recompile `:omkamra.dsp.harness.testbed`, `:omkamra.dsp.worker`, and `:omkamra.dsp.pool-worklet` whenever touched namespaces affect them.
