# omkamra.dsp completion plan

## Goal

Bring `omkamra.dsp` from its P13d baseline (documented in
[`CURRENT_STATUS.md`](CURRENT_STATUS.md) and
[`CURRENT_ARCHITECTURE.md`](CURRENT_ARCHITECTURE.md)) to completion by:

1. Fixing every correctness bug, real-time safety hazard, and stale doc path
   uncovered by the 2026-12-27 audit.
2. Enforcing clean domain separation between **shared portable code (`.cljc`)**,
   **JVM (`.clj`)**, **JavaScript**, **WebAssembly**, and the **browser world
   (`.cljs`)**, eliminating cross-target and cross-kernel duplication.
3. Completing the remaining roadmap slices from
   [`../20261023-mvp/PHASES.md`](../20261023-mvp/PHASES.md): **P14**
   (artifact-driven worklet installation), **H1** (worklet runtime owning a voice
   pool, mono then stereo/planar), **P15** (unified error boundary, static
   safety checks, debug dumps, conservative optimization, `comb/guard` for
   process-shaped voices, zero-alloc host modulation), and **P16** (shared test
   core driving **three nREPL-executed target suites: JVM, JS, Wasm** with
   precision-aware differential reports and separate performance/allocation
   budgets).

This plan supersedes the remaining work of
[`../20261023-mvp/PLAN.md`](../20261023-mvp/PLAN.md). Completed MVP history,
decisions `D1`–`D96`, and diary entries remain preserved in
[`../20261023-mvp/`](../20261023-mvp/).

---

## Explicit non-goals

- **No CI workflow or deploy/build pipeline.** There is no GitHub Actions config
  and no end-to-end artifact packaging/deploy pipeline. All suites and checks
  run via nREPL in the running development JVM (per repo rules `R1`/`R2`), with
  browser execution driven via `omkamra.dsp.harness.browser`.
- **Keep boxed float literals (`D78`).** Do not replace `{:dsp/float x}` with
  type-threaded literal inference. `dsp/defn`/`dsp/fn` box automatically on the
  JVM, and `D91`/`D92` recover spellings from source text in the browser SCI
  front end.
- **No language-surface expansion beyond `:float->int` policy.** Do not add DSP
  form macros, nested record arrays inside records (`D71`), or stereo/coupled
  post-mix bus processors in this plan.
- **No automatic state migration across hot recompilation.** Recompilation
  replaces an instance at a block boundary with optional preallocated crossfade.
- **No duplicate `synth/pool.cljc` implementation unless H1's spike fails** (see
  §H1 fallback).

---

## Baseline and references

- **Project snapshot & full audit findings:**
  [`CURRENT_STATUS.md`](CURRENT_STATUS.md) (baseline commit `b0e79fc`, last code
  commit `1f99826`, last recorded run: JVM 284 tests / 2,620 assertions / 0
  failures, browser 54/54, parity 211 cases / no gaps).
- **Human-readable system overview:**
  [`CURRENT_ARCHITECTURE.md`](CURRENT_ARCHITECTURE.md).
- **Prior specification & decisions:**
  [`../20261023-mvp/PLAN.md`](../20261023-mvp/PLAN.md),
  [`../20261023-mvp/DECISIONS.md`](../20261023-mvp/DECISIONS.md) (`D1`–`D96`),
  [`../20261023-mvp/TESTING.md`](../20261023-mvp/TESTING.md).
- **Repo-wide rules:** [`../../../../RULES.md`](../../../../RULES.md)
  (`R1`–`R9`, notably `R4` lint/format on changed paths and `R5` prove every
  new/changed check can fail).

---

## Locked design decisions

These decisions govern every milestone below and will graduate into
`DECISIONS.md` as implementation proceeds:

1. **Configurable `:float->int` conversion option (default `:saturating`).**
   Add compiler option `:float->int` as a closed schema option in
   `descriptor.cljc` (`:saturating` default, `:native` opt-in; unknown values
   fail with `:dsp/error :unsupported-option`). In `targets/capability.cljc`,
   declare `:float->int` support so `:interpreter` supports `#{:saturating}`
   only (rejecting `:native` with `:unsupported-capability` — making the
   capability check genuinely testable per `R5`), while `:jvm`, `:js`, and
   `:wasm` support `#{:saturating :native}`.
   - **`:saturating` (default):** `NaN → 0`, `≤ INT_MIN` / `-Inf → INT_MIN`,
     `≥ INT_MAX` / `+Inf → INT_MAX`, otherwise truncate toward zero.
     - Interpreter (JVM & CLJS): explicit saturating helper (eliminates the
       current JVM-throws vs CLJS-wraps divergence).
     - JVM bytecode: `d2i` / `f2i` (already exact saturating, 1 instruction).
     - Wasm: `i32.trunc_sat_f32_s` / `i32.trunc_sat_f64_s` (1 instruction,
       never traps; supported by WABT `1.0.39` and all modern browsers).
     - JS: small saturating helper function emitting zero traps and matching
       `INT_MIN`/`INT_MAX`/`0`.
     - Bitwise identical across all 5 execution paths, including `NaN`, `±Inf`,
       and out-of-range finite values.
   - **`:native` (opt-in performance mode, `:jvm`/`:js`/`:wasm` only):** each
     compiled target emits its fastest native instruction (JVM `d2i`/`f2i`, JS
     `__dsp_i32(Math.trunc(x))`, Wasm `i32.trunc_{f32,f64}_s` — note exact
     per-target non-finite/out-of-range behavior is documented). Under
     `:native`, non-finite and out-of-range values are explicitly excluded from
     cross-target bitwise conformance; finite in-range values remain bitwise
     exact.

2. **P14 transport, `:wat` shipping, `parameterDescriptors`, and WABT boundary.**
   - **JS worklet transport (spec-compliant, no dynamic `import()`):**
     `AudioWorkletGlobalScope` forbids dynamic `import(blobUrl)` and
     CSP-unsafe `eval`/`new Function`. Deliver each dynamic JS kernel via
     `audioWorklet.addModule(blobUrl)` containing the standalone kernel plus a
     tiny ES-module registration shim that registers `createKernel` on
     `globalThis` under a unique kernel ID and subclasses the precompiled base
     processor with `static get parameterDescriptors()` and
     `registerProcessor(name, Subclass)` — supplying per-artifact processor
     names and `AudioParam` descriptors *before* `constructor(options)` runs.
   - **Zero external `squint_core` imports in worklet adapters:** blob ES
     modules cannot resolve root-relative URL imports like
     `/omkamra/dsp/harness/testbed/squint-core`. Require
     `worklet_adapters/{common,js,wasm}.cljs` to emit standalone modules with
     zero external `squint_core` imports (matching `targets/js.cljc`, guarded
     by an automated check), or ship them pre-bundled with zero external
     relative imports.
   - **Wasm worklet transport:** assembled `Uint8Array` (or transferable
     `ArrayBuffer`) passed in `processorOptions` (matching existing
     `worklet_adapters/wasm.cljs` contract), paired with the same tiny
     per-artifact registration shim blob for `parameterDescriptors` and
     `registerProcessor`.
   - **`:wat` shipping:** `dsp/compile` emits `:wat` with `:bytes nil` by
     default (preserving `D73` and emission-equivalence tests). Provide an
     explicit `strip-wat` helper to drop `:wat` after assembly for production
     bundles.
   - **WABT ownership:** WABT `1.0.39` assembly stays strictly **outside**
     `dsp/compile`, inside the new browser host assembler
     `omkamra.dsp.hosts.browser`.

3. **H1 allocator placement (with gated spike).**
   - **Primary choice:** a dedicated **Shadow-built AudioWorklet runtime**
     (mirroring `:omkamra.dsp.worker` with `:devtools {:enabled false}` and no
     `shadow.loader` append files; note adding this build to `shadow-cljs.edn`
     requires a dev JVM restart per `RULES.md` `R6`) that compiles and runs
     `synth/pool.cljc` directly — **one** implementation of voice allocation,
     stealing, lanes, shared controls, and tail-freeing, with zero SCI overhead,
     accepting dynamic Wasm `Uint8Array` modules via `processorOptions` and
     dynamic JS kernels pre-registered onto `globalThis` via
     `audioWorklet.addModule(kernelRegBlobUrl)` (never dynamic `import()`).
   - **Mandatory spike before committing H1 implementation:** verify in headless
     Chromium that the Shadow-built ES module loads cleanly in
     `AudioWorkletGlobalScope`, looks up/instantiates dynamic JS (via
     `globalThis` registration) and Wasm (`Uint8Array`) voice kernels inside the
     worklet, and renders steady-state blocks without audio-thread allocation
     regressions.
   - **Fallback (only if the spike proves Shadow output cannot load or cannot
     meet zero-alloc requirements in `AudioWorkletGlobalScope`):** a minimal
     squint-compiled standalone JS pool runtime pinned by a shared differential
     vector suite against `synth/pool.cljc`.
   - **Event dispatch sequencing:** deliver **mono sample-accurate note events**
     first, then **stereo/planar worklet event dispatch** as the following H1
     slice.

4. **P15 safety policy & fused lowering.**
   - Static diagnostics (dynamic array/state/buffer indices, unproven bounds)
     remain **warnings in `:diagnostics` by default**, with an opt-in strict
     policy option (e.g. `:strict-safety? true`) that upgrades them to errors.
   - **Keep fused lowering (`comb/poly`, `comb/guard`)** — do not deprecate it
     in favor of `^:inline`. Extend `comb/guard` to `:void` process-shaped
     voices.
   - Optimization passes under `:optimize true` (default `false`) obey a
     **strict no-reassociation rule for floating point** and must match
     `:optimize false` bitwise under the same precision and `:float->int` mode.

5. **P16 test topology (nREPL-only, 3 target suites).**
   - No CI, no GitHub Actions, no deploy pipeline.
   - All tests execute via nREPL in the dev JVM.
   - Maximum shared `.cljc` code (catalog, vectors, comparison, differential
     reporting, malformed-source specs) feeding **three target suites**:
     **JVM**, **JS**, and **Wasm**.
   - Performance and allocation budgets live in a separate EDN config file
     (distinct from semantic pass/fail tests), runnable on demand via nREPL.

6. **Pool audio-path totality (`synth/pool.cljc`).**
   - Make `note-on!`, `note-off!`, `all-notes-off!`, `render!`, and the
     per-voice setters (`set-voice-controls!`, `set-pan!`,
     `set-voice-parameter!`, `set-voice-lane!`) genuinely **non-throwing** in
     steady state:
     - Closed pool → counted no-op (`:closed-calls` counter); `note-on!`
       returns `-1`.
     - Invalid/negative voice index → counted no-op (`:invalid-indices`
       counter).
     - Negative `frames` clamps to `0` and oversized `frames` clamps to
       `max-block-frames` (incrementing `:clamped-blocks` counter).
   - `pool-stats` and `voice-snapshot` **must not throw** on a closed pool so
     closed-pool counters remain readable.
   - Setup-time constructors and explicit control-path name validation
     (`write-voice-lane!`, `write-shared!`, unknown names) may still throw
     structured `:dsp/error` exceptions.
   - Explicitly update `render!`'s docstring (`synth/pool.cljc:1280-1284`) and
     the existing throw assertions in `tests/synth.clj` (lines 182, 619–625,
     735–743, 803, 886) to match the new non-throwing contract.
   - **CLJS `make-longs` decision:** **keep `js/Float64Array`** (53-bit exact
     integers; signed 32-bit `Int32Array` overflows `ages`/`stat-frames` in
     ~12.4 hours at 48 kHz) and align `event.cljc` stats with 53-bit counters
     where frame/sequence totals can exceed 2³¹.

7. **Cross-cutting naming and doc conventions.**
   - Update all stale doc paths from `src/omkamra/dsp/docs/mvp/...` to
     `docs/omkamra/dsp/20261023-mvp/...` (and reference `20261227-completion`
     where superseded).

---

## Target domain architecture

```text
src/omkamra/
├── dsp.clj                     JVM facade (+ :jvm compile-target, :native eval, instance re-exports)
├── dsp.cljs                    Browser facade (compile, link, instance lifecycle helpers)
└── dsp/
    ├── [Shared core .cljc]     capture, descriptor, linker, builtins, literals, numbers,
    │                           names, readers, source, source_reader, sci, registry,
    │                           library_registry, compiler, debug, diagnostics,
    │                           ir/{lowering,inline,canonical,diagnostics,optimize}.cljc
    │                           (replacing monolithic ir.cljc)
    ├── [Shared runtime .cljc]  instance.cljc, synth.cljc, synth/bundle.cljc, synth/pool.cljc,
    │                           instrument.cljc, instrument/program.cljc, combinators.cljc,
    │                           fusion.cljc, graph.cljc, modulation.cljc, event.cljc,
    │                           schedule.cljc, sequencer.cljc, worker.cljc, reference.cljc
    ├── library/*.cljc          Standard library (unchanged domain; doc.clj stays .clj)
    ├── targets/
    │   ├── capability.cljc     Single target registry & capability metadata (no ir→targets inversion)
    │   ├── common.cljc         Shared target helpers (mangling, zero-init, ABI flags, check helpers)
    │   ├── interpreter.cljc    Portable reference oracle
    │   ├── js.cljc             Portable JS emitter (runs on JVM & browser via Squint)
    │   ├── wasm.cljc           Portable WAT emitter (runs on JVM & browser; no WABT)
    │   └── jvm.clj             JVM bytecode backend (insn)
    ├── kernels/
    │   ├── mixing.cljc         Shared planar mixing & containment policy
    │   ├── regions.cljc        Shared lane/shared layout, offset, broadcast & write helpers
    │   ├── pool_support.cljc   Shared fusion validation, slot-rows, specials sorting, refcount
    │   ├── interpreter.cljc    Interpreter voice & bus kernels
    │   ├── js.cljs             JS voice & bus kernels
    │   ├── wasm.cljs           Wasm voice & bus kernels
    │   └── jvm.clj             JVM voice & bus kernels
    ├── hosts/
    │   ├── jvm.clj             JVM world assembler (host-kernel, bus-kernel, compile-synth, synth-pool)
    │   └── browser.cljs        NEW — Browser world assembler (WABT 1.0.39, JS/Wasm kernels & bus,
    │                           artifact-driven worklet installation API, :wat stripping)
    ├── instance/
    │   └── jvm.clj             JVM raw primitive ABIs (process-checked!, process-unchecked!)
    ├── worklet_adapters/
    │   ├── common.cljs         Shared option parsing, control-offset, channel clamp/zero helpers
    │   ├── js.cljs             JS AudioWorklet processor (symmetric lifecycle + no-alloc split)
    │   ├── wasm.cljs           Wasm AudioWorklet processor (symmetric lifecycle + ABI layout)
    │   └── pool_worklet.cljs   NEW (H1) — Shadow-built pool runtime AudioWorklet entry
    └── harness/
        ├── [Shared .cljc]      catalog, source_cases, call_fixture, diff, emission,
        │                       compare (unified scalar/NaN/-0/tolerance), vectors
        ├── suites/
        │   ├── jvm.clj         JVM target suite (nREPL entrypoint)
        │   ├── js.clj/.cljs    JS target suite (nREPL entrypoint via browser runner)
        │   └── wasm.clj/.cljs  Wasm target suite (nREPL entrypoint via browser runner)
        ├── browser.clj         Headless Chromium runner (fixes bench! + adds CDP alloc check)
        ├── bench.clj/.cljs     Performance & allocation budget runner (EDN thresholds)
        └── testbed.clj/.cljs   Slim HTTP/UI shell only (no worklet reconstruction or suite bloat)
```

*Dependency direction rule:* front-end (`capture`, `descriptor`, `linker`,
`ir/*`, `builtins`, `literals`, `numbers`) never requires `targets/*`,
`kernels/*`, `hosts/*`, or `worklet_adapters/*`. Target capability metadata
(including `:calls?`, `:checks-default`, `:views`, `:entries`, `:wasm-math`,
`:float->int`) lives in one authoritative registry (`targets/capability.cljc`
or a top-level `capabilities.cljc` consumed by both `compiler` and `ir` —
resolving the `ir -> targets.capability` inversion).

---

## Workstreams and acceptance criteria

### 1. Bug fixes, RT-safety repairs & stale-doc cleanup

Fix every defect documented in [`CURRENT_STATUS.md`](CURRENT_STATUS.md):

- **Critical kernel & runtime fixes:**
  1. `kernels/jvm.clj`: populate `:reset!` in the fused `current` map so
     `mixing/mix-block!` never throws `NullPointerException` on containment
     reset.
  2. `kernels/wasm.cljs`: call `reset` on bus instantiation in `create-bus`
     (matching `wasm-kernel`, `D59`) so non-zero bus initializers take effect.
  3. `worklet_adapters/js.cljs`: `"status"` reports `"ready"` / `"pending"` /
     `"error"` from actual `this.ready` / error state; reset clears
     `event-set`.
  4. `instrument/program.cljc`: `set-bus-control!` supports `:shared` bus
     controls, and `set-bus-lane!` validates lane names against declared
     parameters.
  5. `synth.cljc`: replace bare `Math/pow` in `note->frequency` with portable
     `#?(:clj Math/pow :cljs js/Math.pow)` (or `numbers/pow`).
  6. `synth/pool.cljc`: implement the non-throwing steady-state contract from
     Locked Decision #6 (closed pool → `:closed-calls`, `note-on!` returns `-1`;
     invalid voice index → `:invalid-indices` on `set-voice-controls!`,
     `set-pan!`, `set-voice-parameter!`, `set-voice-lane!` (and `note-off!`
     handles an unmatched MIDI note as a no-op); `render!` clamps negative `frames` to `0` and oversized
     to `max-block-frames` with `:clamped-blocks`; `pool-stats` and
     `voice-snapshot` stay readable on closed pools); update `render!` docstring
     and `tests/synth.clj` (lines 182, 619–625, 735–743, 803, 886); keep
     `js/Float64Array` in `make-longs` (53-bit exact ints) and align
     `event.cljc` stats; fix stale `set-pan!` docstring.
  7. `instance.clj`: cache `double-array`/`float-array` classes at top level
     (remove per-call 0-length array allocations in `real-region?`).
  8. `targets/jvm.clj` (`check-lanes!`, `check-shared!`) and
     `targets/interpreter.cljc`: replace unhinted `alength` with
     `real-array-length` / `buffer-length` (eliminates reflective allocations,
     `D26`).
- **Compiler & IR fixes:**
  9. `ir.cljc` `lower-call`: fix `:effects` check from `(if partition-base ...)`
     to `(if (pos? partition-size) ...)` so stateless calls are not tagged
     `:read-state`/`:write-state`.
  10. `ir.cljc`: attach `:array-id` in `lower-array-load` and
      `lower-array-store` so `:dynamic-array-index` diagnostics name the array.
  11. `ir.cljc` `inline-value`: recurse into `:buffer-load` `:index` (matching
      `rebase-expression`).
  12. `compiler.cljc` / `dsp.clj`: run `check-function-entry!` for **all**
      targets including `:jvm` before invoking `compile-target`.
  13. `targets/capability.cljc`: reject `:wasm-math` when requested on a target
      that does not declare `:wasm-math` support (currently silently ignored).
  14. `targets/js.cljc` `zero-initializer?`: skip boolean `false` (matching `ir`
      and `wasm`).
  15. `targets/wasm.cljc` `f64-sin-cos`: guard huge finite `|x|` before
      `i64.trunc_f64_s` so valid large inputs cannot trap. (Flat offset
      cleanup in favor of canonical `:regions` is handled in P14 below.)
  16. Operand re-emission hoisting: eliminate double/triple emission of operands
      in JS `[:copysign :float]`, Wasm `emit-guarded-int-div` /
      `emit-guarded-int-rem` / `[:min :int]` / `[:max :int]`, and JVM
      `[:trunc :float]` (prevents exponential code blowup on nested calls).
- **Harness & doc fixes:**
  17. `harness/browser.clj`: destructure `views` in `bench!`.
  18. `harness/testbed.clj`: align `requested-arm` (`:fused-inlined` vs
      `:inlined`) so `?inline=1` selects the inlined arm; fix
      `squint-wasm-worklet` using `:f32` descriptors for `:f64`.
  19. `harness/testbed.cljs`: include `:memory` in conformance plan (or read
      from artifact ABI) so `wasm-independence-test` and `wasm-invariance-test`
      no longer silently use offset `0`; fix `(:case c)` → `(:id c)`; align
      `wasm-table-cos-accuracy-test` assertion (`1.2` vs `1.5`) message; remove
      duplicate `fused worklet` test registration.
  20. `library/doc.clj`: write to `docs/omkamra/dsp/20261023-mvp/LIBRARY.md` (fix
      `"CSP"` typo); update stale doc references in `RULES.md` and
      `20261023-mvp/README.md` (and `library/*.cljc` stale docstrings:
      `math.cljc`, `effect.cljc`, `control.cljc`, plus add Hann window only if
      desired — optional).

**Acceptance criteria:**
- Every bug above has a regression test that **fails before the fix and passes
  after** (per `R5`).
- In particular, a non-finite block in a fused JVM voice triggers reset and
  increments the containment counter instead of throwing NPE; a non-zero bus
  state initializer renders identically on JVM, interpreter, JS, and Wasm;
  `lower-call` emits `#{:call}` for stateless callees; `:wasm-math` on `:jvm`/
  `:js`/`:interpreter` throws `:unsupported-capability`; `browser/bench!` runs
  without error; `library-reference-is-current` passes against the real path.

---

### 2. Configurable `:float->int` conversion contract

- Add `:float->int` (`:saturating` default, `:native` opt-in) as a closed
  option in `descriptor.cljc` `CompilerOptions`; unknown values fail with
  `:dsp/error :unsupported-option`.
- In `targets/capability.cljc`, restrict `:interpreter` to `#{:saturating}`
  (rejecting `:native` with `:unsupported-capability` — tested per `R5`), while
  `:jvm`, `:js`, and `:wasm` support `#{:saturating :native}`.
- Implement `:saturating` consistently in `interpreter.cljc` (both CLJ and CLJS
  branches), `targets/jvm.clj`, `targets/js.cljc`, and `targets/wasm.cljc`;
  implement `:native` in `targets/jvm.clj`, `targets/js.cljc`, and
  `targets/wasm.cljc`.
- **Edge cases:** `NaN`, `+Inf`, `-Inf`, `-0.0`, `INT_MAX`, `INT_MAX + 1.0`,
  `INT_MIN`, `INT_MIN - 1.0`, fractional values near boundaries (`2147483647.9`,
  `-2147483648.9`, `±0.9`).
- **Acceptance criteria:**
  - Under `:saturating` (default), all 5 execution paths return bitwise
    identical `int32` results across every edge case above without throwing or
    trapping.
  - Under `:native`, `:interpreter` rejects with `:dsp/error
    :unsupported-capability`; `:jvm`, `:js`, and `:wasm` match bitwise on finite
    in-range values; JS emits `__dsp_i32(Math.trunc(x))` without the saturating
    branch helper; and conformance explicitly excludes non-finite/out-of-range
    `:native` outputs as host-defined.
  - Passing an unknown `:float->int` value fails with `:dsp/error
    :unsupported-option`.

---

### 3. Architectural cleanup, domain separation & deduplication

- **Decouple front-end, capability metadata, and targets:**
  - Move target capability metadata (`:entries`, `:checks`, `:checks-default`,
    `:calls?`, `:views`, `:wasm-math`, `:float->int`) into a single data-driven
    table with zero `ir -> targets` inversion (move `prepare-for-target` out of
    IR lowering or pass capability predicates as data).
  - Remove hardcoded target enums/sets/switches duplicated across
    `descriptor.cljc`, `compiler.cljc`, and `targets/capability.cljc`.
  - Keep `compile-target` symmetric across all 4 targets (entry check runs once
    in `compiler/compile` before dispatch).
  - Lazy-load `sci.cljc` in `source.cljc` on `#?(:clj ...)` via
    `requiring-resolve` so `:evaluator :native` / static JVM usage does not
    eagerly load SCI; keep a static `:require` on `#?(:cljs ...)` for Shadow.
    *(Keeping `squint` required via `targets/js.cljc` in `dsp.clj` is accepted
    as-is; decoupling it is out of scope here.)*
  - Consolidate `library_registry.cljc` so the 9 library namespaces are listed
    once.
- **Normalize worlds and facades:**
  - Convert `instance.clj` to `instance.cljc` (portable lifecycle driven by
    artifact functions; note synchronous `instance/*` in CLJS applies only to
    `:interpreter` artifacts, while JS/Wasm kernels remain async in
    `hosts/browser.cljs`; add CLJS `js/Float64Array`/`js/Float32Array` handling
    in `real-region?`; JVM-only raw ABIs remain in `instance/jvm.clj`).
  - Remove the `:jvm` default from portable `synth/bundle.cljc` (require
    explicit `:target`, failing with `:dsp/error :unsupported-option` when
    omitted; keep `#?(:clj (requiring-resolve ...))` strictly as a fallback
    behind `:definitions`). Move the `:target :jvm` default into `hosts/jvm.clj`
    for JVM callers, and update `examples/demo_synth.clj` and
    `tests/{synth,reference}.clj` accordingly.
  - Create **`src/omkamra/dsp/hosts/browser.cljs`** as the **async
    (`js/Promise`-based)** browser world assembler (because dynamic ES module
    loading and WABT/WebAssembly compilation are inherently asynchronous in
    browsers — explicitly *not* a synchronous drop-in mirror of `hosts/jvm.clj`):
    `host-kernel!`, `bus-kernel!`, `compile-synth!`, `synth-pool!`,
    `assemble-wasm!`, `strip-wat`, and the P14 worklet installation API.
  - Make `instrument/program.cljc` lowering (`bus-input`, `chain-effect`,
    `lower-bus`, `compile-instrument`) portable `.cljc` (no `#?(:clj ...)`
    wall): add `#?(:cljs (:require-macros [omkamra.dsp :as dsp]))` for
    `bus-input`, attach `bus-input` in `:dsp/dependencies` inside
    `compile-instrument`, forward `:definitions` from `compile-options` to
    `dsp/compile bus`, and require explicit `:target` on `compile-instrument`
    (with JVM default in `hosts/jvm.clj`). Provide an async browser
    `build-instrument!`/`reference-synth!` path in
    `examples/reference_synth.cljc` using `hosts/browser.cljs`.
  - Align `dsp.cljs` facade surface with `dsp.clj` (`compile`, `link`, and
    sync `:interpreter` `instance/*` lifecycle helpers).
  - Replace non-deterministic `clojure.core/gensym` in `combinators.cljc` and
    `graph.cljc` with `omkamra.dsp.names`.
- **Unify kernel & target internals:**
  - Reuse `kernels/regions.cljc` in **all 4 voice kernels** (not just the 4 bus
    kernels); add scalar broadcast support to voice `write-shared!`, removing
    the redundant `shared-buffer` + `fill-broadcast!` workaround in
    `synth/pool.cljc`.
  - Extract shared `kernels/pool_support.cljc`: fusion slot-count validation,
    `slot-rows` construction, `partition-specials` sorting, refcounted
    `create-voice`/`destroy-voice!` group logic, bus-kernel region/closure
    setup.
  - Standardize kernel constructor `precision` passing across all 4 voice and
    4 bus kernels (read from artifact/ABI consistently, or take one uniform
    options map).
  - In `kernels/wasm.cljs`, reuse `copy-region!` inside `mix-voice!` (remove
    duplicate loop).
  - Extract `targets/common.cljc`: unified identifier mangling (explicit
    per-target legal charset), `zero-initializer?`, callee ABI flag predicates
    (`frame?`/`lane?`/`lane-base?`), shared buffer/state check structure where
    clean, and deduplicate `buffer-access-form?` (`linker` vs `ir`).
  - Delete exact duplicate `taylor-exp-coefficients` in `targets/wasm.cljc`.
  - Reuse `capture/source-of` and alias/refer extraction helpers instead of
    duplicating them in `sci.cljc`'s bootstrap string.
  - **Done.** Removed: the unused `channels` parameter threaded through
    `targets/js.cljc`. Verified *not* dead and deliberately kept: `channel-slot`
    (`targets/jvm.clj`) and `$channel` (`targets/wasm.cljc`), both read by the
    `:channel` operations; `ir/expression-operators` was already gone; and
    `sci.cljc`'s bootstrap macros must stay interpreted source, for the reason its
    docstring gives. The library is now enumerated once (`D122`).
- **Decompose monolithic namespaces:**
  - **Done** (`D120`, `D121`): `ir.cljc` (3,476 lines by then) is split into
    `omkamra.dsp.ir.lowering` (lowering), `omkamra.dsp.ir.inline` (inlining and
    target preparation), `omkamra.dsp.ir.canonical` (canonical serialization),
    `omkamra.dsp.ir.policy` (diagnostics/policy), and `omkamra.dsp.ir.optimize`
    (P15), with `omkamra.dsp.ir` as a 45-line facade that re-exports through
    `defalias`. The order was forced by dependencies; only `fail`,
    `collect-effects`, and `effect-types` had to become public. Note the child
    namespace is `ir.lowering`, not `ir.lower`: a facade var of the same name as a
    child namespace breaks ClojureScript only (`TRAPS` `T17`).
  - Split `harness/testbed.clj` (1,002 lines) and `harness/testbed.cljs`
    (3,521 lines) as part of P14 + P16 (see below).

**Acceptance criteria:**
- `grep` confirms no `:target :jvm` default in `synth/bundle.cljc`, no
  `ir -> targets.*` require, no duplicated `targets`/`kernels` helpers listed
  above, and no `#?(:clj ...)` wall around portable lowering in
  `instrument/program.cljc` or `reference_synth.cljc`.
- `hosts/browser.cljs` compiles and runs the reference synth end-to-end in the
  browser using the same `synth/bundle` + `instrument/program` pipeline as JVM.
- Existing parity (`211` cases) and compiler equivalence (`60/60`) remain green
  with zero behavioral drift, and `clj-kondo` + `cljfmt` are clean on all
  touched paths (`R4`).

---

### 4. P14 — Artifact-driven worklet installation

- **Standalone installation API in `hosts/browser.cljs`:**
  - Generate AudioWorklet configuration strictly from artifact ABI metadata:
    processor name, per-artifact ES-module registration shim (subclassing the
    precompiled processor with `static get parameterDescriptors()` and calling
    `registerProcessor`, registering any JS `createKernel` on `globalThis` via
    `addModule(blobUrl)` — zero dynamic `import()`), or assembled `Uint8Array`
    in `processorOptions` (Wasm), input/output channel layout, control
    names/defaults/ranges/rates, element type and frame capacity, Wasm
    `:regions`/offsets/strides/exports/memory/required-bytes, and `:lanes`/
    `:shared`/`:special-slots`/`:call-partitions`.
  - Provide `assemble-wasm!` (WABT `1.0.39`, strict version check) and
    `strip-wat` helper for production bundles.
  - **Canonical Wasm artifact metadata schema:** commit to `:regions` as the
    single authoritative memory layout. Drop flat `:input-offset`/
    `:output-offset`/`:lanes-offset` duplicates and redundant `:abi`/`:module`/
    `:metadata`/`:wasm-abi` copies; update `tests/wasm.clj:15-36` and
    `tests/js.clj:115` to assert the single canonical shape.
- **Symmetric adapter protocols (`worklet_adapters/{common,js,wasm}.cljs`):**
  - Extract shared option parsing, `control-offset`, `process-args` allocation,
    and channel clamping/zeroing into `worklet_adapters/common.cljs`.
  - Require **zero external `squint_core` imports** in worklet adapters
    (matching `targets/js.cljc`, guarded by an automated check) so blob ES
    modules never depend on root-relative `/omkamra/...` URLs.
  - Remove stale hardcoded `one-pole` defaults (`["coefficient"]`, `[0.5]`,
    `channelStride 4096`); fail clearly with `{type: "error", message: ...}`
    when required ABI metadata is missing or invalid.
  - Support the complete symmetric message protocol on **both** JS and Wasm
    adapters: `"status"` (`"ready"` / `"pending"` / `"error"`), `"init"`,
    `"reset"` (clearing `event-set` and queues), `"destroy"`, and `"connect"`
    (transferred event `MessagePort`), with bounded drop-oldest overflow policy
    and overflow counter (matching `event.cljc` instead of silent drop).
  - Precompile/serve base worklet adapters cleanly with zero per-request
    `squint/compile-string` or `str/replace` placeholder injection.
- **Zero-allocation audio callback after init:**
  - Because Web Audio supplies fresh `outputs[0][ch]` (and `inputs[0][ch]`)
    typed arrays on every `process()` call, views over `outputs` cannot be
    preallocated during `init`. Instead, preallocate **processor-owned scratch
    buffers** (per input and output channel, sized to `maxBlockFrames`), render
    each sub-block at offset `0`, and copy into `outputs[0][ch]` at intra-block
    offset `k` (eliminating `(.subarray out ...)` in
    `worklet_adapters/js.cljs:188`, matching `schedule/render-block!`).
  - Fix `worklet_adapters/js.cljs:187-190` when `inputChannels > 0` during
    event splitting.
  - Ensure no closures, array/object literals, or logging occur inside
    `process()`.
- **Remove reconstruction from testbed:**
  - Delete `worklet-metadata`, `control-descriptors`, `worklet-source`,
    `squint-worklet*`, `transport-metadata`, `fused-worklet-artifact`,
    `fused-worklet-options`, and hardcoded `processorOptions` from
    `harness/testbed.clj` and `harness/testbed.cljs`.

**Acceptance criteria:**
- Both JS and Wasm AudioWorklets install solely from `hosts/browser.cljs` over a
  compiled artifact (no hardcoded channel counts, offsets, strides, or control
  names in testbed; no dynamic `import()`; no `squint_core` external imports).
- Event splitting produces identical output with both `inputChannels = 0` and
  `inputChannels > 0` across arbitrary block splits.
- Lifecycle tests verify `"status"` (including `"pending"` and error cases),
  `"init"`, `"reset"` (clears latched `event-set` and restores non-zero state),
  `"destroy"`, and malformed-config rejection identically on JS and Wasm.
- Steady-state `process()` passes static zero-alloc lint + the worklet-isolate
  CDP allocation check (defined in P16).

---

### 5. H1 — Worklet runtime owning a voice pool

- **Step 5a — Mandatory spike (gating):**
  - **Done** (`D123`): the runtime is a Shadow `:esm` build served as
    assets, and the interpreter, JavaScript, and Wasm kernels all render
    bit-identically to the JVM-side interpreter replay inside the scope.
  - Build a minimal Shadow `:audio-worklet` / `:browser` module (no devtools,
    no `shadow.loader` append files, matching `:omkamra.dsp.worker`; restart
    the dev JVM after editing `shadow-cljs.edn` per `RULES.md` `R6`) that
    imports `synth/pool.cljc`.
  - Verify in headless Chromium that `audioWorklet.addModule(...)` loads it
    cleanly, instantiates dynamic JS kernels (pre-registered onto `globalThis`
    via `audioWorklet.addModule(kernelRegBlobUrl)`, never dynamic `import()`)
    and Wasm (`Uint8Array`) voice kernels inside the worklet, and renders
    blocks with no GC/allocation spike.
  - Record spike result in `DECISIONS.md`. If it fails, switch cleanly to the
    fallback: a minimal squint-compiled standalone JS pool runtime differentially
    checked against `synth/pool.cljc`.
- **Step 5b — Mono pool runtime (`worklet_adapters/pool_worklet.cljs`):**
  - **Done** (`D124`): the API is the port, diagnostics travel as EDN, and a
    framed note splits the block into preallocated scratch at its exact frame.
    Verified against the interpreter's own split replay at 32, 64, and 128
    frames; barriers for the playhead (`position`) and the queue (`status`) are
    what let a page schedule and what let a check render offline.
  - Expose the pool's own API over the worklet `MessagePort`: `note-on`,
    `note-off`, `all-notes-off`, `set-control`, `set-voice-controls`,
    `set-lane`, `set-voice-lane`, `set-channel-lane`, `set-shared`, `stats`,
    `voice-snapshot`, plus P14 lifecycle messages (`status`/`init`/`reset`/
    `destroy`).
  - Support lanes (per-voice, shared, per-channel), shared region delivery,
    `:activity` / specials readback for tail-aware voice freeing, and per-slot
    reset (using `:call-partitions` for fused kernels).
  - Keep `AudioParam` parameters working alongside note messages (`D66`) via
    the per-artifact registration shim supplying `static get
    parameterDescriptors()`.
  - **Sample-accurate mono note timing:** split the render block at exact event
    frame offsets and call `note-on!`/`note-off!` between sub-block renders
    using processor-owned **preallocated scratch buffers** copied into
    `outputs[0][ch]` at offset `k` (no per-sub-block allocation).
- **Step 5c — Stereo / planar worklet event dispatch:**
  - **Done** (`D125`): `render-split!` renders into one preallocated scratch plane
    per channel and copies each into the callback's own array at the fragment's
    offset, so the `(= 1 channels)` restriction is gone. A lane curve is
    block-relative, so the runtime now owns every curve a page publishes -- a
    preallocated master, a working copy the pool is handed shifting views of
    during a split, and a restore before the next block for a curve a split
    consumed. Verified on the JavaScript and Wasm kernels against an interpreter
    replay that consumes the curve, with a restarting replay as the control it
    must differ from.
  - **Done**: channel lanes, shared controls, `:activity` tail-aware freeing,
    per-slot reset, `voice-snapshot`, and `reset`/`destroy`. The check "pool
    worklet regions" publishes a per-voice, a shared, and a per-channel curve
    plus a shared control in one render, against a voice publishing its own
    `:activity`, and the differential rides a timeline that steals (per-slot
    reset). The check "pool worklet lifecycle" sends `voice-snapshot`, `stats`,
    `reset`, and `destroy` at an exact frame through `OfflineAudioContext.suspend`
    -- an offline render's message loop stops with the render, so suspend is the
    only way to reach the scope at a chosen frame.

**Acceptance criteria:**
- A pool worklet renders bit-identically (or within documented Wasm
  transcendental tolerance) to `synth/pool.cljc` over the same kernel for
  note-on/off, stealing, tail-aware freeing, lanes, channel lanes, shared
  controls, and per-slot reset.
- Sample-accurate note-on/off at arbitrary intra-block frame offsets produces
  identical output regardless of block partitioning (e.g. 64 vs 128 vs 256
  frames).
- Both mono and stereo/planar event dispatch pass on JS and Wasm worklets in
  headless Chromium with zero steady-state allocations.

---

### 6. P15 — Safety, diagnostics, debug dumps, optimization & RT host paths

- **Unified `:dsp/error` envelope & boundary (absorbs dropped P13e):**
  - Standardize every error across `sci.cljc`, `capture.cljc`,
    `descriptor.cljc`, `linker.cljc`, `ir/*`, `compiler.cljc`, and all 4
    `targets/*` using one canonical `:dsp/error` taxonomy: `:sci-error`,
    `:invalid-definition`, `:cyclic-dependency`, `:unsupported-capability`,
    `:unsupported-option`, `:invalid-ir`, `:unsafe-audio-path`, `:backend-error`.
  - Carry `:dsp/source`, `:dsp/path`, `:dsp/form`, `:dsp/definition`,
    `:dependency-path`, `:target`, `:precision`, and `:expected`/`:actual`
    where applicable.
  - Ensure SCI read/eval/macro failures are caught and classified as
    `:sci-error` (never leaking raw unclassified exceptions).
- **Static safety checks & diagnostics:**
  - Run `process-diagnostics` across **entry bodies and retained callees**
    (both `:process` and `:function` entries).
  - Clearly distinguish **IR-derived** `:realtime` flags (`:unbounded-loops?`,
    `:dynamic-indices?`, unknown `:effects` — each negative-control tested per
    `R5`) from flags **structurally guaranteed** by the closed IR grammar and
    host-adapter contracts (`:allocations?`, `:locks?`, `:reflection?`, `:io?`
    — because portable IR has no allocation, lock, reflection, or I/O
    instructions).
  - Keep dynamic array/state/buffer indices and unproven bounds as warnings in
    `:diagnostics` by default, and keep `synth/bundle.cljc` allowing
    `:dynamic-indices? true` by default (required by `library/delay.cljc`'s
    `(mod (- cursor whole) 64)`). Add opt-in `:strict-safety? true` to reject
    all dynamic indices and unbounded loops with `:dsp/error
    :unsafe-audio-path` (a proven-bounded whitelist for `mod`/`bit-and` masks
    is out of scope here).
  - Document remaining host-adapter guarantees (no allocation, locks, I/O, or
    reflection in `hosts/*` / `worklet_adapters/*`).
- **Debug-dump API (`omkamra.dsp.debug` / `dsp/dump`):**
  - Return a pure-data map of compilation stages selectable by key:
    normalized descriptor, linked unit, portable IR (canonical), diagnostics,
    target IR/forms, emitted JS/WAT, and ABI/memory layout.
- **Conservative optimization (`:optimize true`, default `false`):**
  - Implement precision-aware constant folding **restricted to bit-exact
    operations only** (integer/boolean ops and exact IEEE-754 ops preserving
    `-0.0` and `:f32`/`:f64` rounding — **excluding Wasm transcendentals**
    such as `sin`, `cos`, `exp`, `log`, `pow`, `tanh`, `atan2` so `:optimize
    true` stays bitwise equal to `:optimize false` on Wasm), dead-local
    elimination, unreachable-branch elimination, local copy propagation,
    bounded-loop simplification, size-limited inlining (explicit IR-node-count
    threshold, preserving `D47`'s `uncallable` bodies that cannot be called
    because targets cannot return records or scratch arrays), identical
    inlined-body dedup, and **stateless-only** CSE.
  - **Call-partition invariant:** optimization passes must never drop, merge,
    or reorder `:call-partitions` (all 4 fused voice kernels assert
    `(= slots (count (:call-partitions abi)))`).
  - Enforce **strict no-reassociation for floating point**.
  - Guard every pass with differential tests verifying `:optimize true` matches
    `:optimize false` bitwise on all targets under the same precision and
    `:float->int` policy, plus negative controls proving a faulty pass is caught
    (`R5`).
- **`comb/guard` for `:void` process-shaped voices:**
  - Lift the `(not= :void ...)` gate in `synth/bundle.cljc:126`.
  - Forward `:output` via `with-buffers`, explicitly zero all `:output`
    channels in `guard`'s `else` branch (so a reset slot's region does not leak
    stale samples into `poly`'s sum), and confirm `:void` `if`-expression
    support in `ir/*` and all 4 backends while keeping `D50`/`D66` semantics.
- **Zero-allocation host modulation & honest sequencer/schedule audio path:**
  - Refactor `modulation.cljc`'s host path (`instrument-state`,
    `instrument-reducer`, `publisher`) and `reference/apply-modulation!` to
    operate over preallocated primitive arrays/buffers with **0 bytes/step** of
    persistent map/seq/atom allocation (matching `reference_synth.cljc`'s
    contract).
  - Refactor **both** `sequencer.cljc` (`render!`) **and** `schedule.cljc`
    (`apply-parameter-events!`, `render-block!`) to eliminate per-block
    closures, `assoc`, context maps, and `vals` seq traversal over preallocated
    reusable state/buffers.
  - Keep JVM `Kernel` protocol call overhead explicitly separated as its own
    measured bound (matching the current ~1.2 KB/cycle `ThreadMXBean` baseline
    unless a primitive Java interface eliminates it in a follow-up).
  - Update `examples/demo_synth.clj` to use `omkamra.dsp.instrument` +
    `omkamra.dsp.modulation` (migrating away from its legacy hand-rolled loop).
  - Add non-finite containment option/policy on post-mix bus output in
    `instrument/program.cljc` (matching voice containment).
  - Replace hardcoded `white-noise 12345` in `examples/reference_synth.cljc`
    with a deterministic per-voice `:seed` parameter (initialized from voice
    slot/index on pool creation via a `:voice-index` runtime source or per-voice
    param) so poly voices do not produce identical noise while keeping
    plain-vs-fused equivalence (`tests/reference.clj:406-438`) intact.

**Acceptance criteria:**
- Every stage error (SCI syntax/eval, descriptor, linker, cycle, capability,
  option, IR, safety, backend) produces a structured `ex-info` matching the
  canonical `:dsp/error` schema, tested on both JVM and browser SCI.
- `:strict-safety? true` rejects synthetic dynamic-index and unbounded-loop
  fixtures with `:dsp/error :unsafe-audio-path`, while default mode compiles
  with structured `:diagnostics` and allows `library/delay.cljc`.
- Debug dump produces inspectable pure data for all 4 targets without needing
  to scrape console output.
- `:optimize true` passes full bitwise differential equivalence against
  `:optimize false` across JVM, JS, Wasm, and interpreter (including Wasm
  transcendentals and fused `:call-partitions`), with benchmarked reduction in
  emitted size / runtime on catalog fixtures.
- `comb/guard` skips closed `:void` process-shaped slots with zeroed output
  and matches unguarded output when open.
- Separate JVM `ThreadMXBean` allocation checks prove: `apply-modulation!`
  **0 bytes/step**, `sequencer/render!` + `schedule/render-block!`
  **0 bytes/block**, and voice/instrument audio loop within the documented
  tight `Kernel`-protocol cap.

---

### 7. P16 — Three-target nREPL conformance suites & release gates

- **Break up `testbed.clj` / `testbed.cljs` and remove duplication:**
  - Extract shared `.cljc` modules under `omkamra.dsp.harness.*`:
    - `compare.cljc`: single scalar/vector/buffer comparator with explicit
      `NaN` (canonicalized vs payload note), signed zero (`-0.0` vs `+0.0`),
      subnormals, and narrowly documented transcendental tolerance, returning
      **structured mismatch reports** (path, expected, actual, signed-zero/NaN
      flags, max abs diff, mismatch count) rather than bare booleans.
      **Done** (`D126`): `omkamra.dsp.harness.compare` holds the leaf rule (numbers
      by bit pattern, NaN by payload, so a payload difference is reported as
      `:kind :nan`), the one tolerance and the single target allowed it, and a walk
      returning `{:path :kind :actual :expected :abs-diff :rel-diff}` differences
      and a `{:match? :count :differences :truncated? :first :max-abs-diff}` report
      whose count and maximum cover *every* difference while the list keeps eight.
      `conformance.clj` re-exports the four names it had, `harness.diff` is a
      facade over the same code, and the page's own copy of the rules is deleted.
    - `vectors.cljc`: expanded shared test vectors covering all operators,
      control flow, calls, state, memory, partial/zero block sizes, special
      values (`NaN`, `±Inf`, `-0.0`, subnormals), overflow, `:float->int`
      `:saturating` and `:native` boundary cases, malformed source (incl.
      browser SCI cases), missing deps, cycles, and memory/export validation.
      **Partly done** (`D127`–`D129`): `omkamra.dsp.harness.vectors` holds one
      swept `:process` case per operator — all 47, plus the `float->int`
      conversion's documented table — with the operand pools as data, the
      partial/zero block sizes among its blocks, every binary operator's whole
      cross product in one 225-frame invocation, and the emulations' domains
      bounded and named. The JVM half is `omkamra.dsp.tests.vectors` (interpreter
      against JVM, plus the pool and table checks); the browser half is the
      "operator vectors" check (interpreter against JavaScript *and* Wasm, both
      precisions). Running it for the first time found four Wasm emulation bugs,
      one JS target bug, and a divergence between the two worlds' copies of the
      oracle. **The negative half is done** (`D131`): `vectors/refusals` holds one
      entry per `:dsp/error` kind — malformed source (read, eval, and a source that
      simply does not define the name asked for), missing dependencies, cycles, a
      duplicate entry, a capability and an option a target does not serve, both
      unsafe-path cases, `:invalid-ir`, a backend's unclassified failure, and the
      three domain kinds (`:invalid-synth`, `:invalid-event`, `:invalid-matrix`) —
      plus the two memory refusals, which are asserted with their real context and
      marked as carrying no kind yet. Each entry names its stage, and the runner in
      each world reaches it the way a caller would; the page's check runs the 18 it
      can reach and says so. The kinds covered are exactly `error/kinds`, which is
      asserted rather than asserted-to-be-close.
  - Eliminate the ~12 duplicated JS blob-URL import/revoke and Wasm
    compile-and-instantiate wrappers via shared browser helpers in
    `hosts/browser.cljs` / harness helpers. **In** (`D136`), measured first: 29
    `createObjectURL` sites in `testbed.cljs` plus 2 in `hosts/browser.cljs` and 27
    blob constructions, against a plan that said ~12 — the count grew with every
    slice that installs something. They are now one creation site behind four
    loaders in `hosts/browser.cljs` (`module-url`, `import-module!`,
    `import-modules!`, `add-module-text!`), and the page's own `dynamic-import`,
    `compile-wasm` and `wat->bytes!` are gone with its second WABT runtime: the host
    assembles. The `compile-and-instantiate` half divides — the assembler was a real
    duplicate and is single-homed; the `WebAssembly.instantiate`/`Module` calls that
    remain are the standard API with site-specific glue and are deliberately not
    wrapped. `tests/harness.clj` holds the dedup, with an `R5` that counts a site the
    scan could miss.
  - Deduplicate `bounded-loop-definition`, `lane-in-callee`, and `equivalence.cljs`
    loops; remove dead `conformance.clj` `:wasm` method; remove stale
    8-skipped-library-def comments/marks in `tests/equivalence.clj`,
    `TESTING.md`, and `PLAN.md`.
- **Three target suites, all runnable via nREPL:**
  **In** (`D132`): `omkamra.dsp.harness.suites` is the membership as data (each
  target's checks as needles, the JVM suite's namespaces, the shared group, and the
  one group no target owns), `omkamra.dsp.harness.suites.{jvm,js,wasm}/run!` are
  the entrypoints, and `omkamra.dsp.tests.suite/run-all!` runs them. Two things
  the plan did not say: the partition is *read* rather than asserted
  (`suites/coverage` reports a check no target owns, a check claimed twice, and a
  needle left naming nothing; the gate fails on either), and
  the browser suites are *partitions of one page run* — the shared checks are 31 of
  a browser suite's 48 or 51 rows, so running each arm's own selection runs 100
  rows to cover 69 checks and needs three browsers, for verdicts the one result
  already contains. `run-all!` is 80s where three page runs were 146s. Budgets are
  wired as an arm per suite (`bench/check-budgets!`); a configured budget whose
  sensor is missing fails, and the sensors are in (`D134`/`D135`) — measured limits
  on the JVM and, for the browser targets, numbers a browser run measures itself.
  - **Shadow build wiring:** `suites/js` and `suites/wasm` **reuse the existing
    `:omkamra.dsp.harness.testbed` Shadow build** via a suite-selector hook
    (no new Shadow builds for P16; only H1 adds the `:audio-worklet` build,
    which requires a dev JVM restart per `RULES.md` `R6`).
  1. **JVM suite** (`omkamra.dsp.harness.suites.jvm/run!`): descriptor,
     linker, IR, diagnostics, optimization, interpreter oracle, JVM backend,
     process/memory/ABI, library & doc check, modulation/synth/reference/
     sequencer, JVM allocation checks, shared conformance vectors.
  2. **JS suite** (`omkamra.dsp.harness.suites.js/run!`): shared vectors,
     compiler & source equivalence (browser SCI + Squint), JS kernel/pool/bus/
     fusion/lane/shared/containment, P14 JS worklet lifecycle, H1 JS pool
     worklet (mono + stereo), JS static + worklet-isolate CDP zero-alloc check.
  3. **Wasm suite** (`omkamra.dsp.harness.suites.wasm/run!`): shared vectors,
     Wasm memory/export/layout validation, bounded-loop trap, math table
     accuracy, compiler & source equivalence (browser SCI + WAT), Wasm
     kernel/pool/bus/fusion/lane/shared/containment, P14 Wasm worklet
     lifecycle, H1 Wasm pool worklet (mono + stereo), Wasm static +
     worklet-isolate CDP zero-alloc check.
  - **Umbrella & parity ownership:** keep
    `omkamra.dsp.tests.suite/{run-jvm,run-browser,parity}` as compatibility
    wrappers, with `run-all!` as the gate. **Revised** (`D133`): the plan also
    listed `run-everything` as a wrapper, and it is gone — once the browser
    verdicts became partitions of one page run, the two calls cost the same (78s
    and 80s) and `run-all!` read strictly more from the same two halves, so a
    second gate that differed only in the shape of its report was a choice nobody
    needed to make.
    The 4-target **parity matrix** (`211` cases) and **number formatting**
    checks live in a shared cross-target runner invoked by `parity` /
    `run-all!`.
- **Performance & allocation budgets (EDN, separate from semantic tests):**
  **In** (`D132`, `D134`, `D135`): `budgets.edn` is in the documented schema with a
  `:compare` direction (`:at-most` by default, `:at-least` for throughput, which is
  a floor), the metric vocabulary is closed (an unknown metric fails), and
  `check-budgets!` reports pass/warn/fail separately from the semantic tests, per
  target, with a malformed entry, an unknown metric, a missing sensor and a sensor
  with no value all reported as failures under `:fail`. Every suite carries the
  arm, and the sensors measure: on the JVM allocation (against a no-op process),
  latency, throughput and the pool's worst-case counters; on JS and Wasm three
  numbers a browser run measures — the page times its own staged loop, and the
  allocation comes from outside the page through CDP (`harness.cdp`), with the
  instrument's floor subtracted in the same run. Limits are measured with headroom,
  `:fail` only where the figure is a statement about the code, and timing always a
  warning (`D134`).
  - Store baseline thresholds in `src/omkamra/dsp/harness/budgets.edn` with
    schema `{:metric {:target {:limit <number> :mode <:fail | :warn>}}}`
    covering allocation bytes, latency, throughput, and explicit
    **worst-case-work counters** (`:max-frames`, `:max-voices-active`,
    `:max-events-per-block`, `:max-loop-iterations`, `:steal-count`,
    `:drop-count`, `:containment-resets`) for `:interpreter`, `:jvm`, `:js`, and
    `:wasm`.
  - Provide an nREPL benchmark entrypoint (`harness.bench/check-budgets!`) that
    measures and reports pass/warn/fail separately from semantic tests.
- **Browser zero-allocation verification (worklet-isolate aware):**
  1. Static check inspecting emitted/worklet `process()` path for forbidden
     patterns (`.subarray`, closures, object/array literals, dynamic calls).
     **In** (`D134`), with the list corrected by measurement: the closure and
     `apply` arms fire falsely on Squint's IIFEs and on the adapters' reused
     argument array, so the retained set is the one with no false positive in
     emitted code and the other two claims belong to the runtime arm.
  2. Runtime check in headless Chromium via CDP: because `AudioWorkletProcessor`
     runs in a separate V8 isolate (`AudioWorkletGlobalScope`), page-level
     `Runtime.getHeapUsage` misses worklet allocations. Attach to the worklet
     target via CDP `Target.setAutoAttach` (`flatten: true`, confirming how
     `com.blockether.spel` exposes Playwright's `CDPSession`), or fall back to
     running the adapter's `process()` inside a main-thread harness under CDP
     if Chromium does not expose `AudioWorkletGlobalScope` targets to
     `HeapProfiler`. Explicitly document Chromium/V8 API precision caveats, and
     include an **`R5` negative control** (an intentionally allocating
     `process()` that causes the check to fail).
     **In** (`D135`), and the two halves of that turned out to be one answer each:
     Chromium *does* announce the scope (`Target.setAutoAttach` with `:flatten
     true` gives a `"worklet"` target with a child session id, never listed by
     `Target.getTargets`), and Playwright's `CDPSession` cannot address it (no
     `sessionId` argument; the legacy `Target.sendMessageToTarget` is accepted and
     never answers). So the check takes the fallback the plan allowed — the
     adapter's own `process()`, on the page's main thread, from the same served
     module, generated shim and processor options a worklet gets — and it
     *re-measures* the caveat every run: it keeps a real `AudioWorklet` alive,
     attaches, and reports how many worklet targets it saw and that they were not
     addressable. The `R5` is built in: the same loop with one retained allocation
     per block is measured beside it, and the bound is a fraction of that control
     rather than an absolute number, because the noise is the instrument's. Two
     further guards came from bugs: the first control measured nothing (V8 deleted
     an allocation nothing read, `T29`), and the measured loop returns its first
     output sample so that a loop V8 deleted or a kernel that threw on every call
     cannot read as clean (`T28`).
- **Doc reconciliation:**
  - Update `PLAN.md` (this file's completion criteria), `TESTING.md` (new 3-suite
    nREPL commands), and `CURRENT_STATUS.md` / `CURRENT_ARCHITECTURE.md` once
    milestones complete.

**Acceptance criteria:**
- Every suite (`jvm`, `js`, `wasm`) runs cleanly from nREPL via a single
  function call and shares `compare.cljc`, `catalog.cljc`, and `vectors.cljc`.
- Introducing a deliberate `-0.0` vs `+0.0` mismatch or `NaN` mismatch produces
  a structured diff report naming the exact path and kind of mismatch (`R5`).
- `harness.bench/check-budgets!` runs cleanly on JVM, JS, and Wasm and fails
  when a threshold is intentionally tightened (`R5`).
- All three target suites pass with 0 failures, and `clj-kondo` + `cljfmt` are
  clean across `src/omkamra/dsp`, `src/omkamra/dsp.clj`, and `src/omkamra/dsp.cljs`.

---

## Recommended execution order

1. **Bug fixes & stale-doc repair** (Section 1) — stabilizes the baseline and
   eliminates known silent bugs/NPEs before refactoring.
2. **`:float->int` conversion contract** (Section 2) — settles the remaining
   cross-target semantic divergence before adding vectors and optimization.
3. **Architectural cleanup, domain separation & dedup** (Section 3, including
   `hosts/browser.cljs`, `regions.cljc` reuse, `pool_support.cljc`,
   `targets/common.cljc`, `ir` decomposition).
4. **P14 — Artifact-driven worklet installation** (depends on `hosts/browser.cljs`
   and Wasm metadata cleanup).
5. **P15 — Error boundary, static safety, debug dumps, optimization, `comb/guard`,
   zero-alloc host modulation** (can run before or in parallel with H1 spike;
   zero-alloc host modulation and `:dsp/error` benefit H1 directly).
6. **H1 — Worklet runtime owning a pool** (starts with the mandatory 5a Shadow
   `AudioWorkletGlobalScope` spike, then mono, then stereo/planar).
7. **P16 — Three-target nREPL suites, expanded vectors, diff reports, budgets &
   doc reconciliation** (finalizes release gates over the completed system;
   note `compare.cljc` and `testbed` extraction can begin incrementally during
   Sections 1 and 4 to avoid throwaway work).

---

## Risks and mitigations

| Risk | Mitigation |
|---|---|
| Shadow-built ES module fails to load or allocates in `AudioWorkletGlobalScope` | Gate H1 on the 5a spike before writing pool worklet glue; pre-agreed fallback to a minimal squint-compiled JS allocator differentially verified against `synth/pool.cljc`. |
| Decomposing `ir.cljc` (3,391 lines) introduces subtle behavior drift | Perform structural extraction as pure moves with zero logic changes; verify parity (211 cases) and compiler equivalence (60/60) after each slice. |
| `:optimize true` alters floating-point rounding | Forbid FP reassociation; run bitwise differential tests against `:optimize false` on all 4 targets and both precisions. |
| Zero-allocation checks in Chromium are noisy or coarse | Combine deterministic static inspection of `process()` with warmed CDP heap/allocation delta measurements; document V8/CDP measurement caveats transparently. |
| Removing `testbed` worklet assembly breaks existing browser tests mid-refactor | Extract `hosts/browser.cljs` install API alongside P14 adapter changes and switch each browser test group over cleanly, deleting old endpoints once zero callers remain. |
| `synth/pool.cljc` CLJS `make-longs` overflows frame counts | Keep `js/Float64Array` (53-bit exact integers; avoids the ~12.4-hour 48 kHz overflow of signed 32-bit `Int32Array`) and align `event.cljc` stats with 53-bit counters where frame/sequence totals can exceed 2³¹. |
| Unpacking `ir` / `compiler` lazy loading breaks Shadow static require analysis | Verify Shadow builds (`:omkamra.dsp.harness.testbed`, `:omkamra.dsp.worker`, and new H1 worklet build) after every require/reader-conditional change (`R8`). |

---

## Completion criteria

This plan is complete when:

1. All 20 baseline bugs/RT-safety/doc defects from Section 1 are fixed with
   regression tests.
2. `:float->int` supports `:saturating` (default, bitwise identical across all
   5 paths incl. `NaN`/`±Inf`/overflow) and `:native` (opt-in fast path on
   `:jvm`/`:js`/`:wasm`, rejected on `:interpreter` with
   `:unsupported-capability`).
3. Shared (`.cljc`), JVM (`.clj`), JS, Wasm, and async browser
   (`hosts/browser.cljs`) domains are cleanly separated with the duplications
   and dead code documented in [`CURRENT_STATUS.md`](CURRENT_STATUS.md) removed.
4. `worklet_adapters/{common,js,wasm}.cljs` emit zero external `squint_core`
   imports, install strictly from canonical `:regions`-based artifact ABI
   metadata via `hosts/browser.cljs` (registration shim blob, zero dynamic
   `import()`), share a symmetric lifecycle protocol, and run zero-alloc in
   steady state with processor-owned scratch buffers; `testbed` no longer
   reconstructs worklet config or runs per-request `squint/compile-string` with
   placeholders.
5. H1 worklet pool runtime runs voices, stealing, lanes, shared controls,
   `:activity`/tail-freeing, per-slot reset, and sample-accurate mono and
   stereo/planar note dispatch on JS and Wasm in Chromium.
6. Unified `:dsp/error` taxonomy (incl. `:unsafe-audio-path`) covers SCI,
   capture, descriptor, linker, IR, compiler, and all 4 backends; static
   diagnostics analyze entries and callees with clearly separated IR-derived
   vs. structurally guaranteed `:realtime` flags and opt-in `:strict-safety?`;
   debug-dump API exists.
7. `:optimize true` implements all conservative passes (excluding Wasm
   transcendentals from folding, preserving `:call-partitions`, no FP
   reassociation) and matches `:optimize false` bitwise across all targets.
8. `comb/guard` supports `:void` process-shaped voices with zeroed `else`
   output; voice/instrument audio loops stay within the documented tight
   `Kernel`-protocol cap on JVM; and each host-level audio path allocates nothing
   **of its own**, asserted the way each one can be asserted (`D117`-`D119`):
   `apply-modulation!` at 48 bytes/step, all of it the pool's `read-controls!` and
   none of it the step, with an *empty* matrix costing exactly what the reference
   one does; `sequencer/render!` at 325 bytes per eventless block against a
   512-byte bound, with its per-segment claim asserted by mechanism (a spy on
   `schedule/render-block!`) rather than by a byte bound, because the difference
   is a boxing C2 elides and C1 does not.
9. Three nREPL-executed target suites (**JVM**, **JS**, **Wasm**) share
   `compare.cljc`, `catalog.cljc`, and `vectors.cljc`, produce structured
   `NaN`/`-0.0` diff reports, and pass with 0 failures; EDN perf/alloc budgets
   run separately via nREPL.
10. `clj-kondo` and `cljfmt` are clean across all `omkamra.dsp` sources, and
    `CURRENT_STATUS.md`, `CURRENT_ARCHITECTURE.md`, and `TESTING.md` reflect the
    finished system. That is **one** testing guide, the MVP's
    [`../20261023-mvp/TESTING.md`](../20261023-mvp/TESTING.md) — the harness is one
    harness — reconciled with the three target suites and the budgets this section
    adds, rather than a second guide beside it.
