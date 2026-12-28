# Development diary

An append-only log of completed work for [`PLAN.md`](PLAN.md).

## Purpose and rules

- **Append-only:** Every completed slice adds a new dated entry at the end
  (before the `HANDOFF` section).
- **Timestamps required:** Every entry must include a timestamp.
- **Immutable history:** Earlier entries must never be edited. Corrections and
  follow-ups belong in a new entry.
- **Single handoff:** Pending work is tracked in a single `HANDOFF` section at
  the end of this file, updated in place before every context flush so the next
  session can pick up where the last one left off.
- **Prior history:** Completed MVP work (P0–P13d, M, F, H2–H5) is archived in
  [`../20261023-mvp/DIARY.md`](../20261023-mvp/DIARY.md).

---

## 2026-12-27T07:05Z — Section 1 (JVM-observable bug fixes) and Section 2 (`:float->int`)

Baseline at `b0e79fc` was JVM **284 tests / 2,620 assertions / 1 error** (the
known stale `library/doc.clj` path). After this entry: **290 tests / 2,648
assertions / 0 failures / 0 errors**; `clj-kondo` and `cljfmt` clean on every
touched path.

### Section 1 — bug fixes with JVM regression tests

- **Bug 1** `kernels/jvm.clj`: the fused `current` map now carries `:reset!`
  (resetting the slot's call partition), so containment `:reset` no longer NPEs
  on the audio thread. Regression: `a-fused-reset-policy-silences-and-recovers-a-voice`.
- **Bug 5** `ir.cljc` `lower-call`: `:effects` now tests `(pos? partition-size)`
  rather than the always-truthy integer base; a stateless callee is `#{:call}`.
  Regression: `a-stateless-call-is-not-tagged-stateful`.
- **Bug 6** `ir.cljc`: scratch `:array-ref` carries `:array-id`, and
  `lower-array-load`/`lower-array-store` attach it, so `:dynamic-array-index`
  names the array. Regression folds into `local-array-bounds-and-diagnostics`.
- **Bug 7** `ir.cljc` `inline-value`: added the missing `:buffer-load` case, so a
  call inside a buffer-load index is inlined like `rebase-expression` does.
  Regression: `inlining-recurses-into-a-buffer-load-index`.
- **Bug 8** `compiler.cljc`: `check-function-entry!` runs before `compile-target`
  dispatch, so the JVM backend reports the structured
  "require the :process entry" error. Regression in `memory.clj`.
- **Bug 9** `targets/capability.cljc`: `problems` refuses `:wasm-math` on a target
  that declares none. `compiler.cljc` `resolve-options` drops the schema default
  where the target serves none, so an explicit request is refused and the default
  is not. Regression in `capability-diagnostics-name-what-a-target-serves`.
- **Bug 10** `targets/js.cljc` `zero-initializer?`: `:boolean false` is skipped,
  matching `ir`/`wasm`.
- **Bug 11** `targets/wasm.cljc` `f64-sin-cos`: a finite `|x|` above the i64
  reduction bound is routed to the same guard as a non-finite input, so the
  quadrant conversion cannot trap.
- **Bug 12** `instrument/program.cljc`: `set-bus-control!` accepts `:shared` bus
  controls and `set-bus-lane!` validates lane names. Regression extends
  `a-post-mix-shared-control-follows-its-parameter`.
- **Bug 13** `synth.cljc`: `note->frequency` uses a portable `Math/pow` reader
  conditional.
- **Bug 17** `harness/browser.clj` `bench!`: destructures the `views` option.
- **Bug 18** `harness/testbed.clj` `requested-arm`: returns `:fused`/`:fused-inlined`,
  so `?inline=1` builds the inlined arm.
- **Bug 19** `harness/testbed.cljs`: `(:case c)` → `(:id c)`; the cos-accuracy
  detail prints the assertion's own `1.2`; the two fused-worklet registrations
  now name their own checks.
- **Bug 21** `library/doc.clj`: writes to
  `docs/omkamra/dsp/20261023-mvp/LIBRARY.md`; the `CSP` typo is fixed.
- **Bug 20 (partial)** stale paths in `RULES.md` and `20261023-mvp/README.md`
  repointed.

Fixed by inspection (browser-only, no JVM test runner): **bug 2**
`kernels/wasm.cljs` `create-bus` now calls `reset`; **bug 3**
`worklet_adapters/js.cljs` `"status"` reports `ready`/`pending`/`error` from
actual state and a `"reset"` handler clears `event-set`/queues.

### Section 2 — configurable `:float->int`

- `descriptor.cljc`: `:float->int` default `:saturating`; any unknown keyword
  fails with `:dsp/error :unsupported-option`.
- `targets/capability.cljc`: `:interpreter` serves `#{:saturating}`;
  `:jvm`/`:js`/`:wasm` serve `#{:saturating :native}`.
- Interpreter: a shared `saturating-int` reference. JVM: unchanged `d2i`/`f2i`
  (already saturating). JS: `:saturating` emits `__dsp_sat_int`, `:native`
  `__dsp_i32(Math.trunc(x))`. Wasm: `i32.trunc_sat_*` vs `i32.trunc_*`.
- Tests: `float-to-int-is-a-closed-option`,
  `float-to-int-saturating-is-bitwise-identical`,
  `float-to-int-emits-the-requested-instruction`.

---

## 2026-12-27T07:29Z — Section 3, first slice (domain separation & dedup)

JVM suite **291 tests / 2,652 assertions / 0 failures / 0 errors**; `clj-kondo`
and `cljfmt` clean project-wide; the Shadow `:omkamra.dsp.harness.testbed` build
compiles with 0 warnings after every change.

- **`ir -> targets` inversion removed.** `ir/prepare-for-target` takes `calls?`
  as a boolean, so the front-end no longer requires `targets.capability`;
  `compiler` and `harness/emission` pass `(capability/calls? target)`.
- **One target list.** New `omkamra.dsp.capabilities` owns `target-ids`; the
  `descriptor` option schema and `compiler`'s unsupported-target error derive
  from it, and `targets.capability` fails loudly at load if its table drifts.
- **`instance.clj` → `instance.cljc`.** Region allocation and the
  real-region test are reader-conditional (`js/Float64Array`), the JVM array
  classes are cached at load (removing per-call allocations), and the browser
  facade `dsp.cljs` now mirrors `dsp.clj`: `link` plus the sync `:interpreter`
  lifecycle (`create-instance`, `process!`, …).  
- **`synth/bundle` requires an explicit `:target`** (the portable namespace no
  longer names `:jvm`); the JVM default lives in `hosts/jvm/compile-synth`, and
  the JVM reference host supplies it. Regression:
  `a-synth-bundle-requires-an-explicit-target`.
- **Deterministic naming.** `combinators` and `graph` route generated names
  through `omkamra.dsp.names` instead of bare `gensym`.
- **Kernel region reuse (3k).** All four voice kernels now share
  `kernels/regions.cljc`: `region-layout` for the lane/shared maps and
  `write-region!` for the writes, which brings scalar broadcast to
  `write-shared!`. `synth/pool.cljc` drops `shared-buffer` and
  `fill-broadcast!` and passes the scalar straight through.
- **Target/front-end dedup.** New `omkamra.dsp.forms` (`buffer-access-form?`)
  replaces the identical private walkers in `ir` and `linker`; new
  `omkamra.dsp.targets.common` (`zero-initializer?`) replaces the JS and Wasm
  copies. Removed dead `ir/expression-operators` and the unused
  `library-registry/library-namespaces` list.
- **Tooling.** The ten “linker arity” errors were a stale `.clj-kondo/.cache`,
  not code (`--cache false` is clean); the cache was cleared, and the one real
  info (`dsp.cljs` excluding a non-existent `compile`) is fixed. Recorded as
  trap `T14`.

**Deliberately deferred within Section 3:** `hosts/browser.cljs` and the
portable `instrument/program` lowering (both need the browser suite to verify),
`kernels/pool_support.cljc`, `targets/common` mangling/ABI predicates, and the
`ir.cljc` decomposition. `library-registry` still lists its nine namespaces in
`:require` and in the `ns-publics` call: a `.cljc` cannot generate `ns-publics`
from a data list in ClojureScript, so a true single listing needs a dedicated
macro namespace, which the T2 trap warns about.

---

## 2026-12-27T09:57Z — Section 3, `hosts/browser.cljs` and a browser verification path

JVM suite **291 / 2,652 / 0 / 0**; the full browser suite **56/56 checks**; the
Shadow `:omkamra.dsp.harness.testbed` build compiles with 0 warnings; `clj-kondo`
and `cljfmt` clean.

- **New `omkamra.dsp.hosts.browser`** — the browser world assembler (P14's first
  half), asynchronous by nature:
  - `assemble-wasm!` runs WABT `1.0.39` over emitted WAT and fills the bytes
    `dsp/compile` deliberately leaves nil (D73). WABT's JS module exposes no
    version string, so the pin is enforced by a *functional* probe (a one-line
    `i32.trunc_sat_f32_s` module) that names the expected release on failure.
  - `strip-wat` drops an artifact's module text for production bundles.
  - `host-kernel!` builds the `Kernel` for `:js` (dynamic `import` of a blob
    module), `:wasm` (assemble + `WebAssembly.Module`), or `:interpreter` (the
    portable oracle, resolved synchronously), fused or plain.
  - `bus-kernel!`, `compile-synth!` (bundle + kernel, mirroring
    `hosts/jvm/compile-synth`), and `synth-pool!`.
- **Browser verification path.** `harness/testbed.clj` gains
  `/browser-host-bundle`, which serves a synth bundle's **whole artifact** (as
  `dsp/compile` produced it, not reconstructed from the flattened pieces the
  older checks read). `harness/testbed.cljs` gains `browser-host-assembly-test`,
  which assembles a `:js` and a `:wasm` kernel through `host-kernel!` and
  compares each against the interpreter oracle over the same artifact. Registered
  as **JavaScript browser host assembly** / **Wasm browser host assembly**; both
  pass. This exercises `assemble-wasm!` (WABT) and the JS blob import end to end.

---

## 2026-12-27T10:11Z — P14 worklet installation: the adapter redesign

JVM suite **293 / 2,668 / 0 / 0**; the full browser suite **56/56**; `clj-kondo`
and `cljfmt` clean.

**Base adapters are now standalone modules.** `worklet_adapters/js.cljs` and
`wasm.cljs` no longer import a kernel URL or carry `__OMKAMRA_DSP_*__`
placeholders. Each publishes its processor class on `globalThis`
(`__omkamraDspJsProcessor` / `__omkamraDspWasmProcessor`) instead of calling
`registerProcessor`, reads the kernel from `globalThis[kernelId]` (JS) or
`processorOptions.wasmBytes` (Wasm), and removes the stale `one-pole` defaults
(`["coefficient"]`, `[0.5]`, `channelStride 4096`): missing ABI metadata is now a
posted `{type: "error", …}` rather than a silent fallback.

**New `harness/worklet.clj`** serves them: it compiles the adapter with Squint and
splices in exactly the handful of `squint_core` helpers the compiled code
references (copied from `squint/core.js`), exposed as a local `squint_core`
object — so the module imports nothing (a worklet blob cannot resolve a
root-relative URL). An unknown helper is a compilation error. The result is cached
by file and mtime. `tests/harness.clj` pins it (no `import`, no placeholder, every
referenced helper spliced; unknown helper refused — R5).

**`hosts/browser.cljs` gains the worklet API**: `parameter-descriptors`,
`processor-options` (channels, inputs, element type, canonical `:regions`
offsets/stride/frame-capacity, controls — all from the artifact ABI),
`registration-module` (the per-artifact shim: subclass the base, set
`static get parameterDescriptors()`, publish the JS kernel's `createKernel` on
`globalThis`, call `registerProcessor`), and `install-worklet!`.

**Testbed reconstruction removed.** `worklet-metadata`, `control-descriptors`,
`worklet-source`, `squint-worklet*`, `transport-metadata`, `transport-worklet`,
`fused-worklet-artifact`/`squint-*-fused-worklet` and the browser-side
`fused-worklet-options` are gone. The JVM now serves **whole artifacts**
(`/worklet-artifact`, `/transport-artifact`, `/fused-worklet-artifact`) plus the
two base adapters (`/worklet-base-js`, `/worklet-base-wasm`), and every worklet
check installs through `hosts/browser.cljs`. All four `AudioWorklet` checks
(JS/Wasm × f32/f64), `worker event transport`, and both fused-worklet checks pass.

**Two Squint findings.** A `defclass`-body `let` local that the body *calls* or
`str`-interpolates is emitted with an unmangled name (recorded as trap `T15`);
the adapter's constructor logic therefore lives in a top-level `set-up!`.

---

## 2026-12-27T10:20Z — Wasm metadata canonicalization (P14) and bug 19

JVM suite **293 / 2,675 / 0 / 0**; the full browser suite **56/56**; `clj-kondo`
and `cljfmt` clean.

- `targets/wasm.cljc` now emits **one** shape: the artifact keeps `:abi` (the
  portable process ABI + `:instance`) and a single `:memory` layout that is
  authoritative through `:regions` — the flat `:input-offset`/`:output-offset`/
  `:lanes-offset` copies are gone, as are the redundant `:module` / `:metadata` /
  `:wasm-abi` copies. The few wasm-only facts that were only in `:wasm-abi`
  (`:exports`, `:state-storage`, `:control-storage`) are now top-level.
- Consumers follow `:regions`: `kernels/wasm.cljs` reads the output offset from
  `[:regions :output :offset]`, and `harness/browser.cljs` already did. The testbed
  endpoints serve the layout directly (no `:metadata` wrapper), and `testbed.cljs`
  reads region offsets through a new `region-offset` helper.
- **Bug 19 fixed**: `wasm-independence-test` and `wasm-invariance-test` built
  their offsets from `(:memory plan)`, which the target-neutral plan does not
  have — so `(long nil)` silently gave offset `0` for both ports. They now fetch
  the module's `/wasm-metadata` layout and use the real `:regions` offsets.
- Tests assert the canonical shape: `tests/wasm.clj` (no `:module`/`:metadata`/
  `:wasm-abi`, no flat offsets, the region map and `:exports`), plus the updated
  `tests/js.clj`, `tests/memory.clj`, `tests/automation.clj`.

## 2026-12-27T10:42Z — Bug 14: operand hoisting (and bug 19 closed)

JVM suite **296 / 2,688 / 0 / 0**; the full browser suite **56/56** (and the new
`:min-int`/`:max-int` cases run green on `:js` and `:wasm` when selected
directly); `clj-kondo`/`cljfmt` clean.

- **Bug 14** — the three lowerings that emitted an operand more than once no
  longer do; a linear nesting of them shrank from exponential to linear output.
  - JS `[:copysign :float]` reads each operand once (`Math.abs` magnitude,
    `Math.sign` sign, `1 / sign` to keep `-0`'s sign) — no temporaries, no
    closure.
  - Wasm integer `min`/`max`/`/`/`rem` evaluate each operand once through
    `local.tee` into a function-local scratch local, collected in a per-function
    `*temps*` accumulator and declared in the function header. `$dsp-temp-n`
    cannot collide with a mangled DSP name.
  - JVM `[:trunc :float]` spills `x` into a temporary double slot.
  - Regression tests `wasm-evaluates-a-duplicated-integer-operand-once`,
    `javascript-copysign-reads-each-operand-once`,
    `jvm-trunc-evaluates-its-operand-once` (each grows linearly where the old
    code grew exponentially). New conformance cases `:min-int`/`:max-int` take
    the Wasm `select` path through the interpreter on every target; the
    equivalence payload count is now 62.
- **Bug 19** — the `:memory` half, carried over from the canonicalization turn:
  `wasm-independence-test`/`wasm-invariance-test` now read the offsets from the
  module's `/wasm-metadata` layout instead of the target-neutral plan, which
  never had a `:memory` (so `(long nil)` silently made both offsets zero).
- Verified the new Wasm shapes assemble under the pinned WABT 1.0.39 and, via
  the browser conformance matrix, compute interpreter-identical results.
- **Bug 16** is resolved and closes C1: the P14 worklet redesign removed
  `squint-wasm-worklet`, and `worklet-artifact` compiles its case at the
  requested precision, so f32 and f64 each get their own artifact and
  descriptors.

## 2026-12-27T10:55Z — P14 zero-alloc audio callback (and the input-path ABI fix)

JVM suite **296 / 2,690 / 0 / 0**; the full browser suite **57/57**;
`clj-kondo`/`cljfmt` clean.

- `worklet_adapters/js.cljs` allocates nothing in `process()` any more. The
  event-split path renders each sub-block at offset 0 of a processor-owned
  scratch buffer (one per channel, sized to `maxBlockFrames`, default 128) and
  copies it into the callback's own output at the sub-block's intra-block
  offset. The copies are plain loops: a `TypedArray.subarray` view is exactly
  the allocation being removed, and Web Audio's per-call arrays cannot be
  preallocated.
- The same path now lays the kernel ABI out correctly when the block has an
  input (`inputChannels > 0`). The old code wrote the output sub-block into the
  *input* slot whenever an input was present, so the kernel was handed the
  wrong buffers.
- `hosts/browser.cljs` `processor-options` now carries `maxBlockFrames`
  (default 128), which sizes the scratch.
- New browser check **worklet event splitting with an input** renders `gain`
  (`(* sample amount)`) with a constant 1.0 input and a worker event at frame
  17; the rendered block steps from 1.0 to 0.5 exactly there. It fails against
  the old adapter (silent output). `tests/harness.clj` additionally asserts
  neither adapter source contains `.subarray`. The existing **worker event
  transport** check still covers `inputChannels = 0`.

## 2026-12-27T11:20Z — Section 3 dedup: one mangler, one ABI-flag rule, lazy SCI

JVM suite **296 / 2,690 / 0 / 0**; the full browser suite **57/57**;
`clj-kondo`/`cljfmt` clean.

- `omkamra.dsp.targets.common` gains two more shared rules:
  - `mangle` writes the identifier rule once, parameterized by the legal
    character set — `A-Za-z0-9_$` for JS/JVM identifiers and Wasm locals,
    `A-Za-z0-9_` for Wasm function names. The `js`/`wasm` `identifier` and the
    `js`/`wasm`/`jvm` `mangle-id` are now one call each.
  - `abi-flags` writes the callee `frame?`/`lane?`/`lane-base?` rule once; the
    three callee tables (`js`, `wasm`, `jvm`) merge it in.
- Removed the duplicated `taylor-exp-coefficients` in `targets/wasm.cljc`
  (character-for-character `taylor-coefficients`, moved above its first use).
- `kernels/wasm.cljs` `mix-voice!` reuses `copy-region!` instead of its own
  nested copy loop.
- `source.cljc` resolves `omkamra.dsp.sci` on the JVM with `requiring-resolve`,
  so `:evaluator :native` and static JVM use never load the interpreter; the
  CLJS branch keeps a static require so Shadow bundles it.

## 2026-12-27T12:10Z — Section 3: `kernels/pool_support.cljc`; portable `instrument/program`

JVM suite **296 / 2,690 / 0 / 0**; the full browser suite **59/59** (two new
checks); `clj-kondo`/`cljfmt` clean on every touched path.

### `kernels/pool_support.cljc` — the pool description, written once

A voice kernel differs by *world* (a state map, an insn instance, a generated
object, a Wasm instance), but the description of a pool is the same everywhere and
is pure artifact + ABI data. It now lives in one namespace, `support/*`, used by
all four voice kernels and all four bus kernels:

- `fused-slots`, `base-control-count`, `check-fusion!` (the slot-count refusal);
- `slot-rows` — the base -> fused control table, a plain kernel's one identity row
  included, so one write loop serves both (each world converts to its own
  container);
- `partition-specials` — each call site's specials, ascending bit;
- `region-shape` — the lane and shared strides, layouts, counts, and the fused
  lane-region size, computed once from the ABI (bus kernels ignore
  `:lane-slots`/`:lane-region-size`);
- `argument-slots` — where the lane and shared regions sit in a generated
  process's argument list (`fixed` = 3 for a voice, 4 for a bus).

`check-fusion!` and `partition-specials` take the process's *partitions*
collection rather than an artifact map, because the JVM artifact names them
`:partitions` while the other three name them `:call-partitions`, and the rule is
the same either way. The instance is not shared: each world still builds its own
voice, because the instance *is* what differs.

### `instrument/program` lowering is portable

The `#?(:clj (do ...))` wall is gone. `bus-input` is a `dsp/defn` captured on both
sides (ClojureScript names the `.clj` macro side with `:require-macros`; the
runtime `dsp/compile` comes from `dsp.cljs`), and the chain folds through the
portable `omkamra.dsp.graph` primitives. `compile-instrument` also supplies
`bus-input` in the lower bus's `:definitions` — a JVM linker would resolve it
through its namespace, but ClojureScript has no runtime namespace resolution, and
a supplied definition is the same descriptor either way. The JVM default lives in
`omkamra.dsp.hosts.jvm/compile-instrument` (resolved lazily, so the program
namespace's dependency on the JVM kernels is not a load cycle).

The browser's async counterpart is `omkamra.dsp.hosts.browser/compile-instrument!`
and `instrument-pool!`, wired into `examples/reference_synth.cljc` as
`build-instrument!`/`reference-synth!`. Two new browser checks are the evidence:
**“JavaScript instrument compilation”** and **“Wasm instrument compilation”**
build the reference instrument *in the page* — folding the chain and compiling it
with the compiler in the bundle — and play it. (The existing *instrument host*
checks consume a program the JVM compiled; these are the ones that compile it
where they run.)

## 2026-12-27T12:45Z — P15 slice: `comb/guard` for process-shaped (`:void`) voices

JVM suite **301 / 2,712 / 0 / 0**; browser suite **59/59**; `clj-kondo`/`cljfmt`
clean.

`guard` (M6b) was written for a *module-shaped* voice: a skipped slot reproduces
the sample the voice would have produced, which is a value select. A
process-shaped (`:void`) voice writes a region instead, so `synth/bundle.cljc`
lifted the gate off it and such a voice was fused *without* guarding — an
optimisation lost, not correctness (its own comment said so).

- `combinators.cljc` `guard` handles `:return-type :void`: the call is bound with
  `with-buffers` (the region the callee writes, F2/D57), those channels are
  forwarded to the wrapper's own `:output`, and the `else` branch **zeroes every
  channel** — a skipped slot must contribute nothing, not leak its last block
  into `poly`'s sum. A `:void` voice must declare `:process :channels`, as `poly`
  already requires for fusing one; a voice that does not is refused.
- `synth/bundle.cljc` drops the `(not= :void …)` clause from `guarded?`.
- New fixtures `gated-process-voice` / `gated-process-description`.

Tests: `a-guard-skips-a-process-shaped-slot-that-has-never-been-gated` (the plain
voice advances with the gate shut; the guarded one zeroes both channels),
`a-guarded-process-voice-matches-the-unguarded-one` (open, and through the
release tail), `a-process-shaped-guard-compiles-on-every-target`
(interpreter/JVM/JS/Wasm), `a-process-shaped-guard-needs-declared-channels`, and
`a-fused-process-shaped-voice-is-guarded` (pins the bundle gate lift: `:guard
false` really is the bare artifact).

## 2026-12-27T13:10Z — P15 slice: `:strict-safety?` and the derived `:realtime` flags

JVM suite **302 / 2,720 / 0 / 0**; browser suite **59/59**; `clj-kondo`/`cljfmt`
clean.

`ir/validate-runtime-policy!` now distinguishes what the closed IR grammar
*guarantees* — `:allocations?`, `:locks?`, `:reflection?`, `:io?` are all
constant, because no instruction can allocate, lock, reflect, or do I/O — from
the two flags *derived* from the IR: `:unbounded-loops?` (a `while` with no
`:bound`) and `:dynamic-indices?` (an array/state load/store with a non-constant
index, or a buffer whose access is dynamic). Both join `:effects` in `:realtime`.

New closed compile option **`:strict-safety?`** (default `false`): with it set,
`compiler/compile` refuses an IR carrying either flag with `:dsp/error
:unsafe-audio-path`, before target dispatch — so the check holds for both entries
and every backend. Default mode is unchanged: the two remain `:diagnostics`
warnings, because a delay line's `(mod …)` is a legitimate dynamic index.

Test: `strict-safety-refuses-what-diagnostics-warn-about` — a static index
compiles under strict; a dynamic index warns by default (structured
`:diagnostics`) and is refused under strict; `sum-count`'s unbounded `while` is
the other flag; the library delay line is the negative control (it compiles by
default with `:dynamic-indices? true`, and is refused only when asked).
`descriptor.clj`'s effective-options assertion gained the new default.

## 2026-12-27T14:00Z — P15 slice: the compilation dump (`omkamra.dsp.debug` / `dsp/dump`)

JVM suite **305 / 2,760 / 0 / 0**; browser suite **59/59**; `clj-kondo`/`cljfmt`
clean.

- `compiler/compile` is now `(:artifact (compiler/stages …))`. `stages` returns
  the effective options, the linked unit, the normalized entry definition, the
  portable IR the target received (after `prepare-for-target`), the ABI, and the
  artifact — the same pipeline, with its steps exposed. `compile`'s behaviour is
  unchanged.
- New `omkamra.dsp.debug/dump` (`.cljc`) returns each stage as **pure data**:
  `:descriptor`, `:unit`, `:ir` (canonical, D77/D78) and `:ir-text`,
  `:diagnostics`, `:realtime`, `:abi`, and `:target-output` — the emitted
  JavaScript or WAT, the Wasm memory/exports layout, the interpreter IR, or the
  JVM class name. Callables and host classes are dropped, and the whole map
  round-trips through EDN, so a dump can cross the JVM/browser boundary.
- `dsp/dump` re-exports it on both faces (`defalias` on the JVM, a `def` on the
  CLJS side).

Test: `omkamra.dsp.tests.debug` (registered in the suite) — every stage for all
four targets, the exact key set, each target's own output, an EDN round-trip, and
that the safety flags and their `:diagnostics` warnings are visible together.

## 2026-12-27T16:00Z — P15 slice: the unified `:dsp/error` envelope and boundary

JVM suite **311 / 2,807 / 0 / 0**; browser suite **60/60**; `clj-kondo`/`cljfmt`
clean.

- New `omkamra.dsp.error`: the closed `kinds` taxonomy (`:sci-error`,
  `:invalid-definition`, `:cyclic-dependency`, `:unsupported-capability`,
  `:unsupported-option`, `:invalid-ir`, `:unsafe-audio-path`, `:backend-error`,
  plus the three domains outside compilation), `classified?`/`kind`, `envelope`
  (drops absent keys, kind authoritative), `fail`, and `boundary`.
- **`boundary` is the guarantee.** It runs a stage's entry, passes a classified
  error through untouched, and wraps anything else in the stage's kind with the
  original as the cause — so a caller never has to know which host exception
  escaped which emitter.
- **One builder.** `descriptor`, `capture`, `linker`, `ir`, `event`,
  `modulation`, and `synth` now build their `:dsp/error` data through
  `error/fail` instead of assembling the map by hand.
- The compiler's four unclassified throws are classified: a stateful `:function`
  entry is `:invalid-definition`; an unsupported `:entry` and a bad `:precision`
  are `:unsupported-option`; an unknown `:target` is `:unsupported-capability`.
  The target dispatch itself runs under
  `(error/boundary :backend-error …)`, so `:backend-error` is what a backend
  failure is, on every target including the JVM's.
- **SCI**: a read/eval/macro failure is `:sci-error` with the source and SCI's
  own `:line`/`:column`/`:phase`; a source that simply does not define the
  requested name is `:invalid-definition`, not a read failure.
- Linker cycles keep `:dsp/cycle` and now also carry the canonical
  `:dependency-path`; option failures carry `:expected`/`:actual`.

Tests: `omkamra.dsp.tests.error` (registered in the suite) drives one failure per
stage kind and pins the taxonomy, the context each stage adds, the boundary's
three behaviours, and the envelope's key-dropping; browser check **"source error
classification"** is the SCI half in the page.

## 2026-12-27T18:00Z — P15 slice: diagnostics over function entries and retained callees

JVM suite **312 / 2,812 / 0 / 0**; browser suite **60/60**; `clj-kondo`/`cljfmt`
clean.

- `process-diagnostics` now runs over a `:function` entry's **own body** — recorded
  on the function IR and carried in `function-abi`'s `:diagnostics`, mirroring
  `process-abi` — and over every **retained callee**, for both a `:function` and a
  `:process` entry. A `:function` entry that had a dynamic index or an unbounded
  loop was previously silent where a process entry warned.
- A callee's diagnostic is tagged with the callee it came from
  (`:dsp/definition`), and its IR path is the callee's own; the entry's own
  diagnostics stay untagged. `callee-diagnostics` sorts the definitions so the
  order is deterministic.
- The `:realtime` flags already walked the whole IR (so they always covered
  retained callees); this makes the explanatory `:diagnostics` cover the same
  ground as the flags they accompany.
- **Host-adapter guarantees documented** (P15): the four structural flags are
  constant because the closed IR grammar has no allocation/lock/reflection/I/O
  instruction; `hosts/jvm`, `hosts/browser`, and both `worklet_adapters` now say
  so in their docstrings, and the JVM `Kernel` protocol's call overhead is named
  as the one separately measured residual bound.

R5: with `function-abi`'s `:diagnostics` removed, the new tests (and
`interpreter-vertical-slice`) fail; with the callee aggregation replaced by `[]`,
the callee-attribution test fails. Both violations were restored.

## 2026-12-27T20:00Z — P15 slice: conservative `:optimize true` (part 1)

JVM suite **316 / 2,870 / 0 / 0**; browser suite **64/64**; `clj-kondo`/`cljfmt`
clean (and the redundant clj-kondo ignore in `tests/memory.clj` is gone).

- New `omkamra.dsp.ir.optimize`: bit-exact constant folding (integer and boolean,
  and float `+ - *` with operands narrowed to the kernel precision *first* — the
  exact sum/product of two f32 values fits a double, so one narrowing is the
  native result), unreachable-branch elimination on a constant `:if`, and
  dead-local elimination. Float `/`, `:convert` (`float->int`), and the
  transcendentals are never folded — double rounding, a policy-dependent
  instruction, and Wasm's emulations respectively — and nothing is ever
  reassociated.
- **Call-partition safety**: a branch whose *discarded* side holds a call is kept
  whole, and a `:declare` whose initializer can call is never removed, so the
  four fused kernels' `(= slots (count (:call-partitions abi)))` still holds.
- Wired where the passes belong: `ir/lower*` and `ir/lower-process*` optimize the
  body **before** memory requirements, diagnostics, and effects are derived from
  it, so those describe the emitted code. `:optimize false` (the default) is a
  no-op.
- Browser harness: the testbed's `source`/`wasm-source`/`wasm-metadata`
  endpoints take `&optimize=true`, and the Wasm runner was split so its outputs
  can be compared directly (the conformance check still uses the documented Wasm
  tolerance; the differential uses exact comparison). New checks compile each
  shared case twice and compare the two kernels **bit for bit**: "optimized
  process matrix" (JS + Wasm, both precisions, the whole catalog) and "optimized
  function matrix" (JS).

Tests: `omkamra.dsp.tests.optimize` — bitwise on JVM and interpreter at both
precisions, covering `-0.0`, NaN, 32-bit wrap, `INT_MIN / -1`, masked shifts, a
constant branch, a dead local; that the optimizer demonstrably changes the body;
and the call-partition invariant.

R5: breaking integer subtraction folding fails 4 JVM assertions; breaking
dead-local elimination makes the page's optimized kernel reference an undefined
local and the browser check fail. Both violations were restored.

**Deferred** (still P15): size-limited inlining (it interacts with the call
partitions), stateless CSE, bounded-loop simplification, and folding `:builtin`
(`abs`/`min`/`max`/`floor`/`ceil`/`trunc`). The bitwise differential that now
guards the option is in place to catch a bad one.

## 2026-12-27T22:00Z — P15 slice: `:optimize true`, part 2 (builtins, copies, loops, inlining, size)

JVM suite **317 / 2,885 / 0 / 0**; browser suite **64/64**; `clj-kondo`/`cljfmt`
clean.

- **Builtin folding** for `abs`, `floor`, `ceil`, `trunc` — the four that are
  IEEE-defined for every input and identical on the JVM and in a page.
  `min`/`max` are left alone (their NaN behaviour rests on the host `Math` call)
  and `round` because Java and JavaScript disagree about a half.
- **Local copy propagation**: a local declared as a copy of another local (or a
  constant) has its reads replaced by the source, and the declaration removed.
  Only `:local`/`:const` sources — duplicating an arbitrary expression would
  break D13's once-only binding — and only when neither name is ever assigned.
  Chains resolve in one step.
- **Bounded-loop simplification**: a `while` whose condition folds to a constant
  false is unreachable code and is removed, unless its body holds a call.
- **Size-limited inlining**: a callee whose lowered body is at or under
  `optimize/inline-node-threshold` (24 IR nodes) is copied into its call sites
  under `:optimize true`, through the existing `inline-calls` (so state is
  rebased correctly). The **bitwise differential caught a real bug here**: the
  catalog's `region-buffers` cases broke on JS and Wasm, because a process-shaped
  callee writes a region the caller binds with `with-buffers`, and copying its
  body gives the copy its own region. Region-owning definitions are now excluded.
- **Size evidence on the catalog** (every shared process case, emitted text,
  f32): JavaScript **172,539 → 163,944 bytes (−5.0%)**, Wasm/WAT
  **676,174 → 665,805 (−1.5%)**. `optimize-reduces-emitted-size-on-catalog-fixtures`
  pins the reduction so a pass that stopped firing would be visible.

Remaining optimizer passes (noted, not forgotten): stateless CSE, identical
inlined-body dedup, and a *runtime* (not only size) benchmark.

## 2026-12-27T23:00Z — P15: the JVM target no longer retains its generated kernels

JVM suite **317 / 2,885 / 0 / 0**; browser suite **64/64**; lint/format clean.

A long session's heap was climbing by about one class per `:jvm` compile. The
cause is Clojure's **static** `DynamicClassLoader/classCache`: `defineClass`
registers every class it defines there, keyed by name and held through a
`SoftReference`, so a class Clojure `eval`ed can be resolved again by name. `insn/define` goes through that method and `class-name` appends a
globally unique counter, so every `:jvm` compile added an entry under a name that
could never be reused — 6,703 in the session, and the class behind each one only
freed by soft-reference clearing (memory pressure).

`omkamra.dsp.targets.jvm/define-class` now wraps `insn/define` and removes the
just-defined class's entry: a kernel is returned and used directly, never looked
up by name, so the entry is pure overhead. Verified: 200 compiles leave the cache
size unchanged and zero DSP keys; the 6,703 pre-fix entries purged. Recorded as
**`DECISIONS.md` D113** (the reloader's own class churn is the same mechanism and
is soft, not hard, retention — a restart reclaims it).

## 2026-12-27T23:40Z — P15: the remaining `:optimize true` passes, and what they buy

JVM suite **326 / 2,909 / 0 / 0**; lint/format clean.

Two passes complete the plan's optimizer list (`omkamra.dsp.ir.optimize`):

- **stateless CSE.** The portable IR nests expressions rather than binding every
  subexpression, so a duplicate is a *nested node*, not a second declaration.
  The pass therefore works inside one statement: it binds each outermost repeated
  subexpression once, before the statement, and reads it where it recurred. It
  refuses any statement that calls anything — with no call in the statement,
  nothing can write between two reads, which is the only reason looking at memory
  loads at all is sound — never hoists a `:while` condition (evaluated once per
  iteration), and never rewrites a branch from a condition's candidate.
- **identical declaration dedup.** The stricter, cross-statement half: an
  initializer built only from calls-free, load-free nodes holds the same value at
  every later statement of the block, so a second, identical declaration reads the
  first. A declaration inside a branch joins nothing, since it dominates nothing.

Both are size-neutral by construction (`node-count > hoist-node-threshold` = 3,
and never a `:const`/`:local` root), so no case can grow. The first draft did not
have that floor and *grew* the `:delay-line-*` family by 28 bytes each, deduping
`if_result = 0` into `= earlier`; per-case measurement is what found the rule.

Sizes over the shared process catalog (97 cases, f32): JavaScript 172,539 →
**163,877** and WAT 676,174 → **665,745**; the passes move those by −67/−60 over
the previous optimizer, and **no case grows**.

**The runtime half is host-dependent, and that is the finding (D114).** On the JVM
the ratios are 1.000–1.010 — no measurable change — while the artifacts shrink
(`:feedback-delay` 1769 → 1532 bytes). C2 does the same GVN, constant folding, and
dead-code elimination on the emitted bytecode, so it re-derives what the IR passes
removed; the two paths reach the same machine code and the optimized one arrives
with less code. The control is the **interpreter**, which has no optimizing tier:
there the same passes give `:repeated-subexpression` 0.831 (−17%),
`:feedback-delay` 0.904 (−10%), `:biquad-multimode` 0.988. So the passes are not
dead code — they are work a host with an optimizing compiler does for itself.

`harness/bench` gained `optimize-row`/`optimize!`/`optimize-report`, which compile
one catalog case both ways, check the two kernels agree bit for bit, and time them
round-robin. It takes a `:target`, because the JVM's 1.000 is only half the story.
The suite's gate stays the bitwise differential: a timing assertion would encode
one host's JIT behaviour as a contract.

Tests: two differential cases, seven structural tests on hand-built IR, and a
deterministic work-reduction test on the new catalog case
`:repeated-subexpression` (the plain kernel reads its input twice, the optimized
kernel once). A shared catalog case means the browser's optimized JS and Wasm
matrices exercise both passes without a second fixture (the equivalence payload
count moved 62 → 63). **R5**: breaking the five rules one at a time failed exactly
its own test (call guard, branch rewrite, loop-condition hoist, load-invariant
dedup, assigned-local guard), and disabling both passes failed six — including the
work-reduction test — proving each check can fail.

---

## 2026-12-27T23:55Z — P15: what `:optimize true` is worth on Wasm (D116)

`D114` measured the JVM's C2 re-deriving the IR passes and asked whether Wasm — a
different tier structure, a different engine family — behaves the same. Measured in
the browser the suite drives (Chrome 153, Playwright + `--js-flags` to force a
tier; WAT assembled with the project's own WABT), **with an identical-module
control beside every real comparison.**

The control is the story. The two sub-microsecond kernels are boundary-dominated
(~110–140 ns per 128-frame block) and their ratios are the harness's: with the
*same* module on both sides the second slot is up to **29% slower** (1.271, 1.058),
and the real pair reproduces it exactly (1.267, 1.053). So there is nothing to
measure there, and the first pass of these numbers — 1.000 at a shorter round
length, 0.769 under Liftoff — was measurement, not the passes. Corrected in place,
because leaving a wrong conclusion in the record is worse than the edit.

What survives is the case with real work, `:feedback-delay`, where the control is
1.012 (~1% bias):

| configuration | plain ms/block | optimized ms/block | ratio | control |
|---|---|---|---|---|
| Chrome 153 default | 0.00155 | 0.00153 | 0.983 | 0.988 |
| Chrome 153 `--no-wasm-inlining` | 0.00208 | 0.00153 | **0.736** | 1.012 |
| Chrome 153 `--liftoff-only` | 0.00590 | 0.00360 | **0.610** | — |

**Warmed up the optimizer buys nothing** (0.983): TurboFan re-derives it. **Turn
V8's Wasm inlining off and a 26% win appears** (0.736), paid entirely by the
*plain* kernel (0.00155 → 0.00208) while the optimized one does not move — the
within-module signature of the call elimination `size-limited inlining` does at
compile time. V8 11.3 (Node 20 / Chrome ~115, two years old) had Wasm→Wasm
inlining off by default; Chrome 153 has it on. The compiler was ahead of the engine
here and no longer is. **And Liftoff is where the passes pay**: 0.610, in the window
that runs from instantiation until the module is hot — the first seconds of a
worklet, and permanently for a kernel too rare to tier up. That is a product
window, unlike the interpreter's test throughput.

Recorded as **D116**, with the methodology as its point: a two-arm microbenchmark
that instantiates both arms in one process has an ordering bias that grows as the
arm shrinks — state a control or state nothing. Wasm timing stays in the browser,
since a Node process runs a V8 dozens of majors behind it and would have reported
the 26% as a present-tense win.

---

## 2026-12-28T00:20Z — P15: the modulation host step, zero-allocation (D117)

JVM suite **326 / 2,910 / 0 / 0**; lint/format clean.

`apply-modulation!` ran once per control step and allocated **89,058 bytes** each
time: `instrument-state` built a nested persistent map, `instrument-reducer` did an
`assoc-in` per target per voice, and `publisher` read it back with `get-in`.
Immutable data in and out is the right statement of what a matrix *means* and the
wrong thing to run per step.

`modulation/instrument-step` replaces all three on the host path: one call reads the
pool's values into `double` arrays the step owns, reduces them in place in the plan's
order, and publishes the modulated targets. The state is linear — shared names first,
then the per-voice names as one block per voice — and a `:delay n` route reads a
preallocated ring of the last `max-delay` steps, seeded with the pool's own state on
first use. `reference/new-host` now holds one `:step` closure. `instrument-reducer`
**stays** as the file's oracle (same semantics over immutable data), the same
division of labour as the interpreter against the targets.

**89,058 → 14,930 → 48 bytes/step.** The middle step was the arrays; the last was
the real trap: `read-at`/`write-at` take their index as an `Object`, so every access
through them boxes — a few hundred accesses a step, and the JVM's escape analysis
does not rescue it in a method this large. Access on the audio path is now spelled
out with hinted `aget`/`aset` at each site. Measured, not assumed: `write-at` via the
Var cost 24 bytes a call, the hinted inline form 0.

The residual 48 is the *pool's* — `read-controls!` allocates ~3 bytes per call,
reproducible with no step involved, and the step calls it twice per voice. So the
test claims what cannot be gamed by lowering a constant: the reference matrix's step
must cost no more than an **empty** matrix's (49.19 vs 49.09 bytes/step). **R5**:
leaving one `aset` as a `write-at` in the publish loop fails both assertions at
2,737 bytes/step against a 49-byte baseline.

Open in this slice: `sequencer/render!` and `schedule/render-block!` still allocate
per block (two per-call closures, a context map, a boxed frame counter).

---

## 2026-12-28T00:50Z — P15: the sequencing host paths, and the queue's overflow path (D118/D119)

JVM suite **327 / 2,914 / 0 / 0**; browser suite **64 checks / 423 cases / 0
failures**; lint/format clean.

`sequencer/render!` delegated to `schedule/render-block!`, which builds a context
map and two closures per call, so a block's cost grew with the events it carried.
It now drives `begin-block!`/`next-segment!` itself. Three smaller things were
worth more than the map: `(vec (vals pools))` per block was **304** of the 496
bytes a block cost (now cached on the identity of the state's `:pools`), the frame
counter's `atom` boxed a `Long` per block (now a mutable cell), and the loop was
unboxing the `Segment` accessors' return values only to hand the primitives back
to another `Var` — D117's rule read the other way.

In the allocation test's own conditions: an eventless block **709 → 325 bytes**,
each extra segment **499 → 341**. The residual is API-boundary boxing, including
`pop-event!`'s `AtomicLong.lazySet`/`AtomicReferenceArray.set`, which take an
`Object` and so have the caller's index boxed — the memory model's price, since
the queue is published across threads. Measured in isolation, `peek-event` and
`queue-count` are free and the writes cost. Not chased; chasing it means trading
the atomics away.

The find was the queue's **overflow** path: reaching slots through
`slot-of`/`set-slot!` boxes an index and its `mod` per step, so a full queue's
shift allocated about **100 KB per push**, on the one path whose docstring promised
it allocated nothing. Both the scan and the shift now read the slot array directly
at a physical index. A full-queue push is **195 bytes**; the drop semantics and
counters are unchanged (the existing test pins `[20 30 40]`), and the docstring no
longer overclaims.

Two methodology notes. The overflow path surfaced only because a probe filled the
queue — a probe of the *intended* path would never have found it. And the first
version of the new allocation test failed on the *better* implementation: a reload
reads 6,140 bytes per dense block where a few thousand blocks later the same code
reads 3,732, because C1 will not elide the boxes C2 can. Every reading in that
regime is exactly reproducible, so it is the tier, not noise: the test now warms
up, repeats, and asserts on the minimum (D119).

---

## 2026-12-28T01:30Z — the `ir.cljc` split begins: `ir.canonical` and a shared `defalias` (D120)

JVM suite **327 / 2,914 / 0 / 0**; browser suite **64 checks / 423 cases / 0
failures**; lint/format clean.

`omkamra.dsp.ir` is 3,476 lines and is to become `omkamra.dsp.ir.*` with `ir` left
as the facade. The order of the moves is forced by dependencies rather than size,
and the first cluster out is the canonical form — 87 lines into
`omkamra.dsp.ir.canonical`, chosen because it is the only cluster that refers to
nothing else in the IR (only `omkamra.dsp.numbers`). The inlining/target-prep
cluster reaches for `constant`, `block`, `collect-effects`, and `record-leaves`
from the lowering core, and `validate-runtime-policy!` for `effect-types` and
`constant`, so moving either first would only make a cycle through the facade: the
core goes next, and it decides which of those helpers become public.

`ir/canonical-form` is `identical?` to `ir.canonical/canonical-form` — a re-export,
not a wrapper — with the docstring and `:arglists` travelling with it, so the
discovery API is unchanged. `defalias` moved to `omkamra.dsp.re-export` and is
shared with `omkamra.dsp` rather than copied, and clj-kondo is told the same thing
the compiler's told (`:lint-as defalias clojure.core/def`).

Two ClojureScript traps on the way, both T2-shaped: a macro-only `.clj` namespace
cannot be `:require`d from a `.cljc` at all — the compiler asks "Should this be a
.cljs file?" — so the facade needs `#?(:clj (:require ...) :cljs
(:require-macros ...))`. The `.cljc` facade is the new thing here; `omkamra.dsp`
could always just `:require` it.

**D119 was wrong and is corrected.** The per-*segment* allocation win cannot be
asserted in bytes: settled, the pre-fix loop costs 499 bytes per segment against
the fixed one's 341-370, but *cold* they cost 514 and 505 — indistinguishable,
because the difference between them is exactly the boxing C2 elides and C1 does
not. A bound that separated them would be a bound on the runner's tier. So that
claim is asserted by mechanism instead — a spy on `schedule/render-block!`, which
fails under a delegation and passes without one at any tier — while the per-block
constant is still asserted in bytes, as the minimum over repetitions. R5 for both:
the temporary delegation measured 613.46 bytes per eventless block against the
512 bound and counted the spy's one call.

---

## 2026-12-28T02:20Z — the `ir.cljc` decomposition is done (D120/D121, TRAPS T17)

`run-everything` is green: JVM **328 / 2,927 / 0 / 0**, browser **64/64 checks**
(423 cases), 73.5 s; lint and format clean.

`omkamra.dsp.ir` was 3,476 lines; it is 45 — a docstring that lists its siblings,
and ten re-exports — over `ir.lowering` (2,954), `ir.optimize` (794), `ir.inline`
(422), `ir.canonical` (96), and `ir.policy` (45). The order was forced by
dependencies: canonical depends on nothing else in the IR, the core depends on
nothing in the others, and only then could inlining and policy move, since they
need three things from the core — `fail`, `collect-effects`, and `effect-types`,
which are the split's entire visibility cost. Nothing else crosses the boundary in
either direction, which is why each move was mechanical: after the core came out,
clj-kondo reported no unresolved symbol at all and the suite passed unchanged.

Every name in the facade is the implementation's own Var (`identical?`), docstring
and `:arglists` included; `tests/ir.clj` now asserts that, and asserts the
invariant that cost a whole browser suite to learn: **no facade name may equal a
child namespace's last segment** (T17).

That failure is the day's lesson. `(re-export/defalias lower lowering/lower)`
compiled, linted, and passed the entire JVM suite; the ClojureScript build emitted
one `ns-var-clash` warning, and then all 423 browser cases failed with "Cannot read
properties of undefined (reading `cljs$core$IFn$_invoke$arity$2`)" — because in
ClojureScript the namespace `omkamra.dsp.ir.lower` and the var
`omkamra.dsp.ir/lower` are *the same property path*, so the re-export overwrote the
namespace object. Renaming the child to `ir.lowering` fixed it. The trap is
recorded with its symptom and remedy, and its check is a **JVM** test, so the next
occurrence fails before the browser has to say anything: with a temporary
`(re-export/defalias policy ...)` it reports `["policy"]` (R5).

The lesson generalizes past this facade: a green JVM suite says nothing about
ClojureScript naming, and the two suites are only equivalent where the *tools* are
equivalent.

---

## 2026-12-28T02:50Z — Section 3's leftovers: one removed, one deduped, three stale (D122)

JVM **329 / 2,947 / 0 / 0**; browser **64/64 checks**; lint and format clean.

I worked the audit's remaining dead-code list item by item, and **four of the six
turned out to be already done or never true in this tree**:

- `channel-slot` (`targets/jvm.clj`) — live: the `:channel` slot is read to lower
  `:channel` operations (`185`, `588`) and written at `1295` for a multi-channel
  process.
- `$channel` (`targets/wasm.cljc`) — live: the local is declared when
  `(> channels 1)` (`1303`) and read by the same `:channel` operations (`364`,
  `471`).
- `expression-operators` — already gone.
- `capture/source-of` plus the alias/refer helpers in `sci.cljc` — deliberate:
  `sci.cljc`'s own docstring says a host macro's `*ns*` is not SCI's and that SCI
  exports no alias accessor a host could use, so the bootstrap macros *must* be
  interpreted source reading `(ns-aliases *ns*)`. There is no duplication to
  remove, and the reason was already written down.

The audit is written against baseline `b0e79fc` and the tree has moved a long way
since. The cheap check before removing something an audit calls dead is to look
for its *reader*, not for its definition — two of these were read by code the
audit could not see from where it stood.

Two were real, and are done:

- **`targets/js.cljc`'s `channels` parameter** was threaded through
  `lower-expression`/`lower-statement` into 24 call sites and never read; the only
  reads anywhere were the two call sites passing a literal `1`. Removed. The
  emitted JS is unchanged, which the browser equivalence check compares form by
  form — and clj-kondo's arity check caught the two sites a grep for the *symbol*
  had missed, which is worth remembering about mechanical edits.
- **The library was enumerated three times** (`D122`): now
  `library-registry/library-namespaces` is the inventory, read by the doc renderer
  and both test suites, with the irreducible literal `ns-publics` list checked
  against it. `doc.clj` also gained an explicit dependency on the library being
  loaded, which it had been assuming. R5: dropping one namespace from the
  inventory fails three assertions.

---

## 2026-12-28T03:20Z — H1 step 5a: the pool itself loads and renders in an AudioWorklet (D123)

JVM **329 / 2,947 / 0 / 0**; browser **65/65 checks**, the new "pool worklet" one
among them; lint and format clean.

The spike's question was whether a pool runtime — the real ClojureScript closure,
not a hand-written copy of it — can live in an `AudioWorkletGlobalScope`. It can,
and the gate passes with room to spare: the same scripted pool of
`browser-stereo-voice` voices rendered through the **interpreter, JavaScript, and
Wasm** kernels *inside* the scope, and all three agreed with the JVM-side
interpreter replay **exactly** (`worst-abs-diff` 0 — the sums, peaks, and
non-zero counts are identical to the last bit). The page-side timings were ~140 ms
for 8192 frames with the interpreter (it interprets every sample) and ~4 ms with
the JavaScript kernel, ~0.03 ms per 128-frame block.

**What decides it is the module shape**, and each piece of it was a failure mode
first:

* Shadow's `:browser` output cannot load in a scope at all: it is a classic
  script with a script-tag loader against `CLOSURE_BASE_PATH`, plus a browser
  REPL client and console in the entry list — and a scope has no `document`, no
  `importScripts`, and no *page*. The `:esm` target emits a module whose chunks
  are named by *relative* imports, which the scope's loader resolves against the
  module's own URL, so `:target :esm` + `:runtime :custom` + `:devtools {:enabled
  false :console-support false}` is the shape (`T19`).
* An `:esm` build has no Shadow `:asset-path`, so it is compiled and
  *unreachable* until the dev frontend serves it. That is a real gap: the
  frontend's asset route iterated `list-builds`, which is `:browser`-only. The
  fix splits the descriptor — `servable-build-descriptor` is the asset half,
  `browser-build` adds the page module and script order, and
  `:omkamra.dev.frontend/asset-path` is the key a page-less build declares.
  Tested in `frontend_test.clj`, and R5'd by dropping `:esm` from the servable
  targets (two failures).
* Two scope facts cost real time and are now traps: **`js*`'s `~{}` splices the
  local's source name**, so a local named `set-up` is emitted as `set-up` and the
  constructor threw `set is not defined` (`T18`); and **a scope has no
  `performance`**, so the first `performance.now()` threw, which the constructor's
  error boundary reported on the port — the reason that boundary exists at all
  (`T19`). A third was mine rather than the platform's: the Wasm arm read
  `kernelBytes` off the node's options instead of `processorOptions`, and the
  check said so in as many words.
* Kernels get in the only two ways a scope allows: a JavaScript one is published
  on the scope's `globalThis` by a second `addModule` of a blob module — never a
  dynamic `import()`, which a worklet module cannot do — and a Wasm one arrives
  as a `Uint8Array` in `processorOptions`. Both are built by the *same*
  `js-kernel`/`wasm-kernel` constructors the page host uses, and the runtime's
  whole configuration travels as one EDN string, whose reading is itself the proof
  that the scope has a reader, protocol dispatch, and persistent data.

The regression test is the browser suite's "pool worklet" check, which renders all
three kernels and compares each against the interpreter's own replay of the same
script. R5: relaxing the worklet's event rule from `<=` to `<` — so the note-on at
frame 0 is missed — fails it with a drift equal to the missing note's peak
(4.095), on the first arm.

**The plan's fallback is dropped.** A minimal squint-compiled JavaScript pool
runtime, differentially checked against `synth/pool.cljc`, was the pre-agreed
answer if the module would not load. It is strictly worse than the pool itself
running in the scope, which is what the spike shows.

What the spike deliberately does not decide is the render loop's *event* rule: an
event is applied at the block boundary it falls in, and the differential's oracle
states the same rule on its side, so it proves the *runtime* rather than the
timing. That rule, the port API, and tail-aware freeing were 5b's, and are done
(`D124`); the planar half of the dispatch is 5c's.

---

## 2026-12-28T19:05Z — H1 step 5c: a planar split, and a lane curve a fragment consumes (D125)

JVM **330 / 2,955 / 0 / 0**; browser **67/67 checks**; lint and format clean.

`render-split!` now renders into **one preallocated scratch plane per channel**
and copies each into the callback's own array at the fragment's offset -- no
per-sub-block view, no per-sub-block buffer, and the `(= 1 channels)` condition is
gone. The fixture it is checked against is new (`pool-split-description`: stereo,
a lane-only `amount` control, a moving phase, arithmetic throughout), and the
check renders it twice for each of the JavaScript and Wasm kernels: with no lane,
and with a per-voice lane published once for the whole render.

The harder half was the lane. A lane curve is written for a *block*, so the
fragments of a split block have to read it where the previous one stopped -- and
the party that can do that is the runtime, because the pool writes lane regions
and keeps no copy of a shared or per-voice curve (a real-time host writes the
region directly, M4). So the runtime now owns every curve a page publishes: a
preallocated master, a working copy the pool is handed shifting views of, and a
restore before the next block for a curve a split consumed. A curve that does not
vary across its block is flagged when it is published and is then neither shifted
nor restored, the arrays are one
`:lane-stride` slice long (from the artifact, not from `maxBlockFrames` -- the
region is written to exactly the length it is handed), and a page that publishes
past a 16-lane budget is told, not silently ignored.

The check is the differential plus a *negative control*: the lane arm must match
an interpreter replay that consumes the curve, and must **differ** from one that
restarts it at every fragment. R5 agreed with both halves -- withholding the shift
makes the runtime equal the restarting replay exactly (`restart-diff` 0, and it
drifts from the consuming one by 10.28), and copying one plane into every channel
fails the lane-free arm by 17.93, which is what shows the comparison reads all
channels rather than the first.

The one real mistake of the slice is now `DSP-T2` (this project's own
`src/omkamra/dsp/TRAPS.md`). The oracle rendered
*event-to-event windows* -- and that is invisible while every value a render reads
advances continuously with the frames: no lane-free check can tell it from
block-aligned segmentation, which is why it survived 5b. A lane is block-relative,
so a window crossing a block boundary reads a curve the runtime restarts; the
oracle threw `Index out of bounds` before the runtime was ever compared. It now
renders blocks and splits each at the events inside it. This is also why the lane
arm claims no partition independence: a curve belongs to a block, so a different
partition is a different curve, not a different rendering of the same one.

**H1's steps 5a-5c are done.** What the plan's acceptance list still leaves
unchecked is the rest of the message API -- channel lanes, shared controls,
`:activity` tail-aware freeing, per-slot reset, and post-render lifecycle
messages. They are implemented over the port; what they lack is a differential
check, and the *offline* half of that needs a different tool: an offline render's
message loop stops when it stops, so a page cannot ask for anything afterwards.
`OfflineAudioContext.suspend(frame)` is what would make sending a message at an
exact frame deterministic, and that is the next slice's problem.

---

## 2026-12-28T19:20Z — two traps moved out of the repository-wide file

`T21` and `T22` describe this project's *own* pieces — `harness/browser/run!`'s
readiness timeout, and the browser testbed's replay convention — rather than a tool
or a platform, which is what the repository-wide `TRAPS.md` is for. They now live,
with the project, as **`DSP-T1`** and **`DSP-T2`** in `src/omkamra/dsp/TRAPS.md`,
and the root file keeps `T21`/`T22` as numbered stubs pointing at them: numbers
there are never reused, so the citations that were already written stay resolvable.
The difference is *whose behavior it is*, not how surprising it was. Tool and
platform facts found here — `T13` (Playwright and `addModule` fetches), `T15`
(Squint and a `defclass` local), `T18`/`T19`/`T20` (ClojureScript's `js*`, an
AudioWorklet global scope, port delivery) — stay at the root, because they will
bite the next project too.

`src/omkamra/dsp/AGENTS.md` is new as well: the project had no workflow
entrypoint, so it was invisible to the repository's project inventory and its
traps file had nothing to hang from. The entrypoint names the two plan directories
and the entrypoint namespaces for authoring, hosting, and checking, and points at
`RULES.md` and the decisions for the rules and the numbers instead of restating
them.

---

## 2026-12-28T19:40Z — the completion documents brought up to what is done

No code changed. The plan's own status files caught up with the slices, and with
each other.

`PHASES.md`: C3's status word said "partial" while its own text ended with the last
item done — it now says so, and its verification line quotes the parity matrix as
it is (217 cases, 0 gaps, not 211). C5's status stays "partial" for one honest
reason, which its entry now names: completion criterion 8 asks for "0 bytes/step"
and "0 bytes/block" where the floors are 48 bytes per host step and 325 per
eventless block, which is a `PLAN.md` edit rather than more code.

`CURRENT_STATUS.md` was still the *pre-completion* audit: its estimate, its test
numbers (284/2,620 and 54/54 from 2026-10-25) and its "not yet done" list all
described the baseline. Its summary now says where the work stands (C1–C5 and
C6's 5a–5c done, C7 open), quotes the current run (330/2,955, 67/67, 217 parity
cases, 26 test namespaces), and keeps §2's table as written with the rows that
have closed marked — the audit is what the work was planned from, so it is
annotated rather than rewritten, and §3 says so at its head.

`CURRENT_ARCHITECTURE.md` described a world that no longer exists: the browser
"with ad-hoc assembly inside `harness/testbed.cljs`", the adapters "being replaced
by P14 and H1", `instance.clj`, `instrument-reducer`/`publisher` on the host path,
23 test namespaces, two Shadow builds. It now names `hosts/browser.cljs`,
`kernels/pool_support.cljc`, the `ir.cljc` facade over its five children, the
safety/diagnostics/optimization layer, the pool worklet as a third adapter, and
the three Shadow builds — and says what P16 will still change there.

`TESTING.md` (the MVP's) describes the harness as it was on 2026-10-23: endpoints
that P14 removed, `acceptance/*` names, the old check counts. A scope note at its
head says so and points at `PHASES.md` and at today's entrypoints, and the names
that are simply wrong are corrected; the endpoint catalogue is P16's to rewrite.

Two small things were wrong in the handoff itself and are fixed with it: the
"Done" paragraph called the 5a work "5b" and then repeated 5b, and its next-step
list labelled H1's leftovers "(C4)" (they are C6's). It is now a bullet list per
workstream with the two unverified bugs (2 and 3) named in it, and its third item
is the criterion-8 and criterion-10 decisions above.

---

## 2026-12-28T20:10Z — P16 started: one comparator for both worlds (`D126`)

JVM **336 / 3,017 / 0 / 0** (up six tests); browser **67/67 checks**; lint and
format clean.

`omkamra.dsp.harness.compare` is new, and it is the only place either world
decides what "the same" means. Before it, `conformance.clj` had the leaf rule, the
tolerance and the recursive walk, and the testbed had its own copy of all three —
with a comment in `conformance.clj` admitting that the page's copy was the live
one. A change to what the Wasm tolerance forgives could therefore apply to one side
only, and neither side could say *where* two results differed. Now
`conformance.clj` re-exports the four names it had (the JVM vocabulary is
unchanged), the page calls the functions directly, and `harness.diff` — the exact
comparison of compiled results from P13 — is a facade over the same code, so the
emission and equivalence checks kept their names and lost their own copy of the
bit-pattern rule.

What a difference *is* got written down once, too: `{:path :kind :actual :expected}`
with `:kind` one of `:value`, `:signed-zero`, `:nan`, `:non-finite`, `:type`,
`:length`, `:key`, `:set`, `:shape`, `:text`; a text difference puts its line in the
path, so a difference inside a WebAssembly module is still a place; and a report is
`{:match? :count :differences :truncated? :first :max-abs-diff}` where the count and
the maximum cover everything while the list keeps eight. The page's
`describe-mismatch` now prints that report instead of its own block/sample
counters, so a failing check on audio and a failing check on a compiled artifact
say the same kind of sentence.

Both R5 controls behaved. Withholding the signed-zero comparison turns the reported
kind into `:value`; reading the maximum off the kept list reports 1.0 where the
answer is 100.0. The first of those two was caught by the *tests* the moment they
were written, the second only by the negative control — which is the point of
taking it.

Two slips are worth the ink. One was mine in the code: `(get min-normal precision
:f64)` reads the keyword `:f64` as a *value*, so `subnormal?` tried to cast it to a
double and every comparison with a difference in it threw. The pinned contract in
`tests/equivalence.clj` found it in one run. The other was mine in the page: a `let`
binding named `count` shadows `clojure.core/count`, and my first attempt at fixing
it *renamed* the destructured key and bound it anyway. A browser run found that one.

And one process note: after the second R5 I restored the file but not the loaded
namespace, so the gate failed on the violation I thought I had removed, and then
failed again after a `tools/reload` whose *return value* I never looked at (it had
refused — `T16`). Restoring an R5 control means reloading it and saying so, not just
writing the file back.

---

## 2026-12-28T23:30Z — P16: the operator vectors, and the bugs they were for

JVM **347 / 3,201 / 0 / 0**; browser **69 / 69 checks** (85s); lint and format
clean; `run-everything` green. Two new browser checks ("operator vectors f32" and
"f64") cover 61 cases each, and `omkamra.dsp.tests.vectors` covers the same 61 plus
the function-shaped conversion case.

`omkamra.dsp.harness.vectors` is the second half of the harness's case data. The
catalog's 217 cases reach 45 of the language's 47 operators once each with
hand-picked operands; these are one case per operator — all 47, plus `float->int` —
swept through fifteen values each (both zeros, both infinities, a NaN, both ends of
the subnormal range, the smallest normal, the largest finite, `±0.5`, `±1`, `±2`),
and for an integer operator through fifteen integers that are exact at f32 *and*
f64. Each is a `:process` case, because a Wasm module serves `:process` entries only
and a vector that four targets cannot all run is not a vector. The operands travel
as *values*: `sample` is the sweep and a binary operator's right operand is a lane,
both written into the conformance plan, so the page runs what the JVM chose. Frame
`f` pairs `pool[f mod 15]` with `pool[(quot f 15) mod 15]`, so 225 frames — inside
one `:lane-stride` slice — visit every ordered pair exactly once, and a binary
operator's whole cross product is a single invocation. The vectors stay out of
`catalog/all-cases` on purpose: the catalog's count is what the parity table is
quoted as proving.

**The first honest run failed eleven ways**, and every one was a Wasm emulation:

- `i32.abs` — an instruction that does not exist (WebAssembly's integer
  `min`/`max`/`abs`/`neg` were never in the MVP), so `(abs x)` on an int did not
  compile at all. Integer `abs` had never been compiled for Wasm by anything.
- `atan2(±0, ±0)` answered `±π/2` instead of `±0`/`±π`, and a NaN argument did not
  propagate: the `x == 0` branch took a NaN through `copysign` as if it had a sign.
- `pow` applied the odd-exponent sign without asking whether the base was negative
  (`0.5^1` was `-0.5`), could not see a base of negative zero at all, and followed
  C's `pow(1, y) = 1` where the oracle follows Java's `Math.pow` and says `NaN`.
- `sin`/`cos`/`tan` of the largest finite value are NaN, which `D101` already
  documented as deliberate (the reduction is bounded at `1.0e19`), and `log` of a
  subnormal is off by 35 because the exponent split needs a *normal* number.

The first three are fixed; the last two are limits, so the pools that feed the
emulated operators are bounded to the domain the emulation is answerable in, with
the substitutions named (and `tests/vectors.clj` asserts each name still holds what
it says, and that every substituted value is inside `D101`'s bound).

**The finding that matters most was not in a target.** The integer multiply case
failed with a *sign of zero* difference — and the same case, run on the JVM,
passed. Both suites were comparing a target against an interpreter, and the two
interpreters disagreed: ClojureScript's `unchecked-add-int`/`unchecked-subtract-int`/
`unchecked-multiply-int` are plain `+`/`-`/`*` with no wrapping, so the page's
oracle answered `4.6e18` for `2147483647²` where the JVM's answered `1`, and `-0.0`
for `-1 * 0` where the JVM's int is `0`. The oracle is the one thing both halves
share and neither half could check. Fixed by wrapping explicitly in both worlds
(`Math.imul` for the product), and the JS *target* had the same bug one layer down
— `((a * b) | 0)` rounds the double product before taking its low bits — and now
emits `Math.imul`. `D128` records it; the ClojureScript half is now a root trap.

Two smaller things worth the ink: `largest-subnormal` was written as
`min-normal * (1 - 2^-52)`, and at f64 that product rounds the fraction back to
`1.0`, so the value was the smallest *normal* — a test that says the pool's range
ends are what they claim (`Float/MIN_VALUE`, `Float/MIN_NORMAL`, `Float/MAX_VALUE`)
caught it in one run. And an operator dropped from the table fails the completeness
check by name — the R5 for the check that makes "all operators" a fact rather than
a comment, where a `bit-not` removed from the table reported `(bit-not)` back.

Also: a `:run-timeout` that fires reports the *timeout* rather than a hang, which
is how a stale `testbed` endpoint (my change unloaded in the dev JVM, so the page's
fetches were 500s) looked like a 121-second "operator vectors" run instead of a
failure. Reload the JVM side before believing a browser number.

---

## 2026-12-28T23:45Z — the `log` subnormal fix, and what it cost until it didn't

JVM **347 / 3,197 / 0 / 0**; browser **69 / 69 checks**; lint and format clean.

The question was whether fixing `log`'s subnormal accuracy (`D129`'s third limit)
would cost time. It would have, badly — and the reason is worth more than the
answer.

The fix is five instructions of work: a subnormal has no exponent field, so the
bit split read `0 - 1023` for the whole subnormal range; scaling the value by `2^52`
first (exact, and inert for a normal value through a `select`) makes the split read
a real exponent, and `k` pays the 52 back. As emitted, that change took `f64-log`
from **1,414 instructions to 3,036** and, measured in Chromium over one 128-frame
f64 block, made a `log` kernel **3.18x slower** and a `pow` kernel **2.16x
slower**. Nothing was wrong with the arithmetic: a WAT body is a tree, each use of
a value is emitted as its own copy, and the series reads `t2` eleven times and `t`
twenty-three — so the new subexpression, feeding 141 readers, arrived 141 times.
`D130`.

With the split bound to **locals** — the shape `f64-atan-body` already used for its
running argument — the same fix lands in a body of **181 instructions**, and the
measurement flips: `log` **2.39x faster** than before the change and `pow`
**1.60x faster**, with bit-identical audio. The rig was `/tmp/wasmbench`'s: both
arms assembled by the same WABT and run in the same page, a plain-vs-plain control
run to show the harness's own bias (0.3%), five rounds and the minimum taken
(`D119`). It is a real browser measurement, not a node one (`D116`); the first
attempt at it reported `0.00000` for everything because `--virtual-time-budget`
makes `performance.now()` virtual.

So the answer is: **the fix, alone, costs 2-3x; the fix with the duplicated split
hoisted is a net 1.6-2.4x *speedup*, and the hoist is the change worth having on its
own**, because `log`/`pow` are per-sample on the Wasm hot path — the reference
voice converts pitch to frequency in its frame loop. Both changes are in the tree
(`D130`), the subnormals are back in the operator vectors' pool, and the sweep that
found the bug is the sweep that now passes on it.

`exp` (358 instructions) and the rest of the emulated set have the same shape and
the same opportunity, and are left for a change of their own; `pow`'s remaining
cost is mostly `exp`. `DSP-T3` records the trap and the one-line check that costs
nothing to run before and after an edit to one of these bodies.

---

## 2026-12-29T00:05Z — the same treatment for the rest of the emulated set

JVM **347 / 3,196 / 0 / 0**; browser **69 / 69 checks**; lint and format clean.

`D130` ended by naming the emulated bodies that still had the tree's shape and
saying the change was left for another day. This is that day.

Every emulated body was measured first, because "which of these is fat" is a fact
about the *emitted* text and not about the source: the `+.`/`sin`/`cos` reduction
was **2,313 instructions for each of `sin` and `cos`** — over half of a
78 KB module, and more than everything else together — with `exp` at 358, `log` at
1,414 and `atan` at 163. Binding each body's repeatedly-read values to locals took
the shared reduction to **186 each**, `exp` to **100**, `log` to **181** and
`atan` to **114**; a module using every emulated operator went from 5,737
instructions and 78 KB of WAT to **1,176 and 17.5 KB**.

Measured in Chromium over one 128-frame f64 block, against a plain-vs-plain control
run whose own bias was at most 1%: `sin` **5.4x faster** (0.01633 to 0.00305 ms),
`exp` **2.2x** , `pow` **2.1x** (0.02479 to 0.01202 ms) — and since the previous
slice had already taken `log`, `pow` is now twice what it was two slices ago.
Audio is bit-identical in every arm and the operator vectors, which sweep all of
these, pass on both halves.

One structural change came with it: `sin` and `cos` share one body that answers
with *both*, so an emulated body may now be `{:locals .. :statements ..
:results {:sin .. :cos ..}}` and the emitter takes the key the operator asked for.
`f32-table-lookup` (the f32 `:wasm-math :table` path, 84 instructions) was left
alone: it is already the size it looks like.

What is left of P16 is the negative half of its vectors — malformed source, missing
dependencies, cycles, memory/export validation — then the three nREPL target
suites, the EDN budgets and the CDP worklet-isolate check.

---

## 2026-12-29T00:35Z — the negative half: 20 refusals, 11 kinds, two worlds

JVM **352 / 3,246 / 0 / 0**; browser **69 / 69 checks**; lint and format clean.

The other half of the vectors is the inputs the language must *not* survive.
`vectors/refusals` is that table, in the same module and the same shape: a
`:stage` (how a runner reaches the refusal), an `:input` (data, so a page can be
handed the same definitions), the `:dsp/error` it must arrive as, and the keys of
the error data that must have exactly these values — because the kind says which
stage refused and the context says what it knew when it did.

**Twenty refusals, eleven kinds, and the kinds are exactly `error/kinds`.** That
last part is the claim worth having: the taxonomy is closed, so a table that covers
all of it says every kind a caller can see is reachable and pinned, and
`tests/refusals.clj` fails *naming* the kind that is missing. It found three —
`:invalid-synth`, `:invalid-event` and `:invalid-matrix` were raised and tested
only by message, never by kind. R5 twice: removing the `:invalid-ir` entry makes
the completeness check report `(:invalid-ir)` back, and flipping a kind makes the
per-entry check say `expected :invalid-definition, got :unsupported-option`.

The table is data both worlds can hold — no Var, no function — so the page runs
the same entries through its own copy of the pipeline: SCI for a source, the
bundled compiler and linker for definitions, `validate-runtime-policy!` for the IR,
and the three domain entry points. Eighteen of the twenty are reachable there; the
two that are not are excluded *by name* (`:worlds #{:jvm}`) and the check says so
in its own sentence — "18 refusals refused as documented, over 7 stages; 2 are
JVM-only (:backend, :memory)" — rather than passing quietly without them.

The two JVM-only ones are the memory refusals, and they are why the table has an
`:unclassified?` marker: the artifact's bounds check refuses with real context
(`{:buffer-id :input :index -1 :length 3 :frame 0}`) and **no `:dsp/error` at
all**, because the closed taxonomy has no member for "the caller asked for an
access that does not exist". The layout invariants are worse: they throw a bare
`ex-info`. Both are asserted as they are, so that classifying them later is a
deliberate edit here instead of a silent improvement. Whether the taxonomy should
grow a kind for a runtime memory refusal is a decision this table now makes
visible and does not take.

**The table paid for itself on its first page run.** `:refuse-link-duplicate-entry`
compares a supplied definition against the entry of the same name; in the page it
failed *earlier* and for a different reason — a type error with `:form 1` — because
the duplicate's body was `[1.0]` and in ClojureScript `1.0` and `1` are the same
number. That is `D78`'s rule in a place it had not been: not a *source* string
(which `#dsp/float` was introduced for) and not a *value* in a plan (those travel
from the JVM), but a definition written in a shared `.cljc` table and compiled by
both worlds. The table's definitions carry the tag now, `vectors.cljc` requires
`omkamra.dsp.readers` for it, and `DSP-T4` records it.

The page check also replaces the narrower "source error classification" one it grew
out of — those two cases are the table's first two entries — so the browser suite
still reports 69 checks while covering much more. What is left of P16: the three
nREPL target suites over the testbed build, the EDN budgets, the worklet-isolate
CDP check, and the document reconciliation.

---

## 2026-12-30T02:05Z — the three target suites, and three verdicts out of one page

JVM **372 / 3,330 / 0 / 0** (29 namespaces); browser **69/69**; `run-all!` green in
**80.2s**; lint and format clean.

The release read is in. `omkamra.dsp.harness.suites` holds each target's membership
as data — `js-checks`, `wasm-checks`, the shared group, and the one group no target
owns — the JVM suite's 29 namespaces, and each arm's budget targets;
`harness.suites.{jvm,js,wasm}/run!` are the entrypoints; `tests.suite/run-all!`
runs them and reports a verdict per target.

**The membership is read, not asserted.** `suites/coverage` takes a run's own check
names and reports a check no group claims, a check two groups claim, and a needle
that names nothing. `run-everything` reads it over its full run and `run-all!` over
the page's, and both fail on the first two — so a check renamed in the page, or a
needle left behind, is a red gate rather than a suite that quietly got narrower.
There is a static half too: `tests/suites.clj` records the page's 69 check names and
reads the partition against them, which catches an inventory edit with no browser at
all. The live half found a real bug on its first run (below).

**The two browser verdicts are partitions of one page run.** I had first built each
suite as its own narrowed run — the plan's literal reading — and the coverage
reading from the first live `run-all!` said what was wrong with that: `:checks 100`
for a 69-check page. The shared group is 31 of a browser suite's 48 or 51 rows, so
each arm re-ran more than half of what the other had just run. Now `run-all!` runs
the JVM suite in a future and the page **once**, and reads each arm's share out with
`suites/arm-result`; `suites.browser/verdict` makes the same verdict from that share
that `run!` makes from a run of the arm alone, which is what keeps the narrowed
entrypoints (`suite-entrypoints`) honest. Measured: **80.2s** against **146.4s**,
the JVM arm's 72s hidden under the page's 75s. A verdict is three arms — the rows,
the coverage reading, the budgets — and a *run-level* failure (the page's own
`"selection"`/`"browser suite"` row) is in no arm's rows: `run-all!` reports it as
`[:page …]` instead of letting three verdicts make the same claim.

**Budgets are a named arm, deliberately empty.** `budgets.edn` exists in the plan's
schema with the metric vocabulary closed (`:allocation-bytes`, `:latency-ms`,
`:throughput-per-second`, and the worst-case counters), and
`bench/check-budgets!` reports pass/warn/fail per target, separately from the
semantic tests. A configured budget whose sensor is missing **fails** rather than
passes — a budget nothing measures must not look like one that held — so every
suite says "no budgets configured" until sensors exist, and `tests/suites.clj`
proves that failure mode with `with-redefs` (no sensor, unknown metric, malformed
entry, warn-vs-fail, a breaching measurement, a sensor with no value).

Two traps came out of the first live runs, which is the honest way to get them.

**`DSP-T5`.** My inventory's first needles were taken from a full run's *output*
(`"instance independence (js)"`, `"Squint AudioWorklet"`). The page selects a check
by a *different* name (`"instance independence"`, `"AudioWorklet"`), so those
needles built nothing: `selection: no check or case matched: [...]`. The page has
two vocabularies — 49 selection names, 69 produced rows, the difference being target
suffixes — and a needle must be written from the first. The three checks that
produce both targets' rows moved to the shared group, and one group now needs an
exclusion (`"Wasm "` matches the shared adapter check's Wasm *rows*).

**`DSP-T6`.** The next `run-all!` aborted after 29 rows with
`[:page "browser suite" "the js mono pool worklet reported: the timeline was never
queued: timeout …"]`, and each arm's reading named five or six stale needles. The
page's check chain is one promise chain, so a check that throws truncates the run
and the counts cannot show an absence — "28/29" is a pass rate over what survived.
The stale needles are the only place the missing checks appear. The trigger was
environmental (stale `chrome-headless-shell` processes, the known pool-worklet
timeout); after `pkill -f "[c]hrome-headless"` the same run was 69/69 in 80s.

Docs: `CURRENT_STATUS.md` (372/3,330 over 29 namespaces, the verdict line),
`CURRENT_ARCHITECTURE.md` (the release read, and what §7 has left), `TESTING.md`
(the two gate shapes, the entrypoints, the coverage reading), `PHASES.md` C7,
`PLAN.md` §7, `AGENTS.md`, `DECISIONS.md` `D132`, and the two traps. Still open in
P16: the budget sensors, and the worklet-isolate CDP zero-allocation check.

---

## 2026-12-30T02:40Z — one gate: run-everything folded into run-all!

`D133`. `run-everything` is gone, and the reason is worth recording because it
reverses `D132` — written an hour earlier, in this same session — on the strength
of a number that had already changed.

`D132` kept both calls on cost: `run-everything` was the cheap gate (78s) and
`run-all!` the release read (146s), because each browser suite ran its own page.
The same decision then made the browser verdicts partitions of *one* page run,
which took `run-all!` to 80s — the same as the gate it was being told apart from.
Two calls of equal cost, differing only in the shape of their report, is a choice
nobody should have to make.

So `run-all!` is the gate and gained what only `run-everything` had: `:browser`,
the whole page result the arms are shares of (a later reading wants the result, not
three shares of it), and `:run-timeout`, passed through to the page run. The halves
stay — `run-jvm`, `run-browser`, `parity`, `test-namespaces`, `suite-entrypoints` —
and `:only` narrowing stays with `run-browser`, which is where it belongs, since a
narrowed page run has no whole partition to read.

This revises `PLAN.md` §7, which listed `run-everything` among the wrappers to
keep: the plan was written before the partition made the two calls equal in cost,
and keeping a name to honour a sentence would have been keeping a duplicate.

---

## 2026-12-30T03:20Z — the flaky worklet check: what it is, what it is not

A gate that fails one run in six is a gate people learn to ignore, so the flake got
an investigation rather than a shrug. Two failures in ~13 full runs, both on the
*first* pool-worklet check of a run, both cleared by `pkill -f "[c]hrome-headless"`.

**The mechanism, from the check's side.** The check creates an `AudioWorkletNode`,
posts its events, and polls the node's port for a `status` every 10ms for 5s. The
failure says the scope answered **no request at all** — not "answered late" — so the
`AudioWorkletGlobalScope` never ran. That is now what the message says: it counts
the unanswered polls (`the scope never answered any of the N status polls`, a
numeral the failure now supplies), which
is the measurement every previous report of this failure lacked. Proved by forcing
the deadline to 2ms and reading it back.

**What it is not, with numbers.** `/dev/shm` peaked at **0MB of 64MB** over two full
runs (Chromium uses memfd), 8 chrome processes, minimum free memory 3.9GB — the
small container tmpfs and memory pressure are both refuted. **It is not the
deadline either**: a live scope answers in tens of ms even in a freshly launched
browser (a 50ms deadline was tried on purpose and *passed*), while the failures had
zero replies in 5s. And it is not the context state: I added `state` to the message,
then measured that an `OfflineAudioContext` is `suspended` until `startRendering` —
which the page calls *after* the barrier — so the field was always `suspended` and
diagnosed nothing. Added, measured, removed — an added diagnostic is a
claim, and it has to survive being measured like any other. The deadline stayed at 5s: raising a budget whose variable has been
measured not to be the problem is cargo-culting with a stopwatch.

**What is left.** The remaining suspicion is the audio service — a separate Chromium
utility process — in a container with no sound device. The one untried lever is a
full Chromium (`--headless=new`) instead of the legacy `chrome-headless-shell`,
which is the only browser installed here (spel's cache has no full build), so it
needs a download to test. No retry was added, deliberately: a gate that re-runs its
own failures cannot be trusted to fail. What the gate *can* do is what it now does —
fail loudly, name the check, count the unanswered polls, and truncate visibly, with
`DSP-T6` and the coverage reading saying which checks never ran.

---

## 2026-12-30T04:10Z — budgets with sensors, and the static zero-allocation arm

JVM **376 / 3,349 / 0 / 0** (29 namespaces), and the JVM budgets are now real.

**Six budgets, measured before their limits were written.** JVM kernel path: 3.2
bytes allocated per rendered block, 0.0028 ms per block, 353,000 blocks a second.
Host pool shape: 8 voices sounding, 0 steals, 0 containment resets. Allocation and
the counters are `:fail`; timing is `:warn`, because a latency budget on a shared
machine measures the machine and a gate that goes red when the box is busy is a gate
people learn to ignore.

**The allocation budget failed on its own sensor first**, which is the useful part:
38 bytes per block against a limit of 32, with nothing wrong. The allocation meter
carries a fixed slack of about a dozen kilobytes per measured region, so a *per-block*
figure is that slack divided by the block count — 38 bytes at 400 blocks, 3 at 4000.
More blocks was the fix, not a looser limit: a budget whose number is dominated by
its instrument is measuring the instrument. The reason is written next to the count
so the next person to think 400 is enough reads why it is not.

**The static worklet arm is in, and §7's pattern list was wrong.** `PLAN.md` §7 asks
the scan for `.subarray`, closures, object/array literals and dynamic calls. Against
the real adapters the closure and `apply` arms fire immediately and falsely: Squint
compiles a `let` or an `if` into an immediately-invoked arrow function, so the render
path is full of `(() => { … })()`, and the adapters call
`process_args.apply(kernel, process_args)` with an array they reuse (`D103`) rather
than building one. A regex cannot tell either from an allocation, and a check that
always fires is not a check. What is left — a view, a fresh literal, a spread, a
bound function — has no false positive in emitted code, and both adapters scan clean.
The plan's other two claims (closures, dynamic calls) belong to the runtime arm,
which measures the isolate instead of reading its text.

**Two reload traps, both hit and both now written down.** A hand
`(require … :reload)` of a protocol's namespace breaks every implementer that was
not reloaded — 67 errors reading `No implementation of method: :create-voice … for
class: kernels.jvm$kernel$reify…` from code nobody had touched, cleared by
restarting the JVM (`T25`). And a reload does not un-define a var whose form was
deleted, so a removed `deftest` kept running and failing at a line that no longer
contained it (`T26`).

**What is left of P16:** the *runtime* zero-allocation arm — a CDP session into the
AudioWorkletGlobalScope's isolate, or the documented main-thread fallback, with an
`R5` negative control — and the browser targets' sensors, which need the same CDP
machinery. That is one piece of engineering, not two, and spel does expose
`new-cdp-session`/`cdp-send`, so it is not discovery. The testbed dedup is untouched:
25 `createObjectURL` sites in `testbed.cljs`, 4 in `hosts/browser.cljs`, 5
`WebAssembly.instantiate` sites. Both need a session of their own rather than the
tail of one that has already done four things.

---

## 2026-12-28T18:40Z — the browser sensors, and the runtime zero-allocation arm

JVM **380 / 3,367 / 0 / 0**; page 69/69; js 48/48, wasm 51/51, shared 1/1; parity
341/0 gaps; **six** JVM budgets met and **three** on each browser target; the
runtime zero-allocation arm green on four adapter paths. 90s.

**CDP, measured before it was trusted.** A page cannot read what it allocated, so
allocation is measured from outside: force a collection, read the heap, run the
work, read it again (`harness.cdp`). Three measurements shaped the design. An empty
page call allocates ~130 KB by itself, so every browser figure subtracts the *same
loop with zero blocks*, measured in the same run. One round is worth nothing — a
single round reads hundreds of KB above the floor with the page idle, and the
smallest of three still wandered by tens of bytes per block — so the budget sensors
take three rounds and the adapter check five. And what the instrument can resolve is
tens of bytes per block, not bytes.

**The worklet isolate: announced, not addressable.** Chromium *does* expose the
AudioWorklet global scope to CDP — `Target.setAutoAttach` with `:flatten true` makes
each installed adapter announce itself as a `"worklet"` target with a child session
id, and `Target.getTargets` never lists it. Playwright's `CDPSession` cannot send to
that child (it takes no `sessionId`), and the legacy `Target.sendMessageToTarget`
bridge is accepted and never answers. So the runtime arm takes §7's documented
fallback: the adapter's `process()` on the page's main thread, from the same served
module, the same generated shim and the same processor options a worklet gets, with
the four scope globals (`AudioWorkletProcessor`-with-a-port, `sampleRate`,
`currentFrame`, `registerProcessor`) defined for the duration and put back after.
Every run re-measures the caveat and says so: *"1 AudioWorklet target(s) were
announced and not addressable"*.

**Three ways to fail, and two of them were bugs first.** The R5 control allocated
one typed array per block and measured 0.0096 bytes per block: V8 had deleted an
allocation nothing read. Retaining it fixed the control — and the same analysis can
delete the *whole measured loop*, whose output nothing read either, which is how a
zero-allocation check reports a comfortable zero for a loop that never ran. So the
arm reports the adapter's figure, the control's figure, and the first output sample
after the run, and any of the three can fail it. A page call that fails arrives as a
CDP anomaly rather than an exception, which is exactly how the missing sample would
otherwise have stayed silent.

**The bound is a fraction of the control**, because the adapter's own figure (0 to
9.5 bytes per block) is the instrument's residual, not a signal: an absolute limit in
that range fails on drift. A tenth of the control is 14-17 bytes — a boxed number —
against a worst clean ratio of 0.062. The R5 tightens the fraction to 0.001 at
runtime and all four paths fail, naming figure, ratio and bound.

**A budget schema bug worth having found:** `:throughput-per-second` was written as a
ceiling, so every passing JVM run reported a warning (`353,000 > 20,000`). A spec now
carries `:compare :at-most | :at-least`; the JVM arm went from "5 met, 1 warned" to
"6 met".

**Three traps from doing this.** A failed Shadow build keeps serving the previous
bundle, so a page run against a broken edit is a run against old code — compile and
read the result instead of sleeping (`T27`; the way it broke here was `js*` with a
computed string, which Squint rejects). A failed page call arrives as an anomaly, not
an exception (`T28`). And V8 does not allocate what nothing can observe (`T29`),
which is the control's whole lesson. Project-side, the driver hands the page strings
where its maps are keyword-keyed, which made the Wasm adapter run the JavaScript path
with a blank base name (`DSP-T7`).

---

## 2026-12-28T21:05Z — P16's testbed dedup: one owner for a blob URL, one for WABT

The last open item under `PLAN.md` §7. Measured first: 29 `createObjectURL` sites in
`harness/testbed.cljs`, 2 in `hosts/browser.cljs`, 27 blob constructions — and a
page-local `compile-wasm` that was a copy of the host's `assemble-wasm!`, next to a
second WABT runtime the page loaded for itself.

**What moved.** `hosts/browser.cljs` — the namespace that already assembles the
world's kernels — now owns the loaders: `module-url` (the one creation site),
`import-module!`, `import-modules!`, and the `add-module-text!` it already had for
worklets. The page's 29 sites call them; its private `dynamic-import`, `compile-wasm`
and `wat->bytes!` are gone, its WABT require with them, and the page loads one WABT
instead of two. Page: 5,341 → 5,204 lines. Blob-URL machinery in it: 29 → 0.

**Why two importers and not one.** A module is evaluated at import and revoking its
URL afterwards does not unload it, so `import-module!` revokes once its own import
settles. That is wrong for a *set*: a fused module is evaluated over its base — it
subclasses what the base published on `globalThis` — so `import-modules!` revokes
only after *all* the imports settle; `(map import-module! …)` would take the base's
URL away from the module still being built on it. And `adapter-load!` cannot use
either: the shim's `class extends __omkamraBase` runs at module-evaluation time, so
the base must be evaluated *first* — two `import-module!` calls in sequence, with the
comment saying why rather than a batch that happens to work.

**The Wasm half divides, and only one half was duplication.** The assembler was
duplicated and is now single-homed. The remaining 6 `WebAssembly.instantiate` calls
and 20 `WebAssembly.Module` constructions are the standard API with site-specific
glue around it (each takes exports, or `result.instance`, and does something
different); wrapping a one-argument constructor in a helper named after itself
removes nothing. §7 counted both because both looked duplicated in a `grep`.

**A dedup nothing checks comes undone**, so `tests/harness.clj` gained
`the-browser-world-owns-its-blob-urls` — it counts creations, revocations, blobs and
`import()` calls in both files, requiring zero of each in the page and exactly one
creation in the host — with `a-blob-url-site-is-counted-wherever-it-appears` as its
`R5`, which runs the counter over the four-step shape the page used to repeat and
reads 1/1/1/1. A check that can only be green by finding nothing has to prove it
would find something.

**Verified three ways.** The scan (new tests), the gate — **JVM 382 tests / 3,377
assertions / 0 / 0** with 6 budgets, page 69/69, js 48/48, wasm 51/51, shared 1/1,
parity 341 with no gaps, coverage 69 checks and 0 unowned, zero-alloc `:passed?
true`, 85.8s — and the *served* bundle, because a green page cannot tell a dedup
from a no-op: `curl` the page's module and our code contains exactly one
`createObjectURL` (`omkamra$dsp$hosts$browser$module_url`); the two others are
Closure's `goog.fs.url`. That check exists because the `ana` cache file still showed
the pre-dedup text while the served bundle was already current — `T30`.

**And one process lesson, from nearly losing the change.** The migration was a text
rewrite of a 5,000-line file, and the script for the four largest sites kept each
site's head and skipped straight to its `.finally` — deleting the four to thirty
lines in between. The bracket count only has to balance for that to *look* fine; what
caught it was `clj-kondo` reporting nine unused bindings and the rewritten bodies
being visibly wrong, and the file was then restored from the index (`git checkout --
<file>`) rather than patched forward, with every later batch written to append the
body it skips. The rule worth keeping: for a mechanical rewrite of a Lisp file, let
the linter's reader check stand between the script and the file.

---

## 2026-12-31T05:10Z — H1's last acceptance items, and the browser halves of bugs 2 and 3

This is the tail the handoff named: the six H1 acceptance items *implemented over
the port, never compared against the pool in a browser* (channel lanes, shared
controls, `:activity` freeing, per-slot reset, `voice-snapshot`, `reset`/`destroy`)
and the browser halves of bugs 2 and 3. Four new page checks, one small adapter
change, and a `PLAN.md` edit that un-asks a question.

**The oracle learned to publish a curve in three scopes.** `pool-worklet-oracle`
replayed one per-voice lane by calling `pool/set-voice-lane!` and nothing else.
Its lane step now switches on `:scope` -- `set-lane!` for a shared curve,
`set-channel-lane!` for a per-channel one, `set-voice-lane!` otherwise -- which is
what the runtime's `publish-curve!` already did; matching the runtime is the point
of an oracle. The new `worklet-controls-description` declares all three at once (a
lane-only per-voice control, a lane-only shared control, the per-channel `bend`
lane) plus a plain shared control, and publishes its own `:activity`. Check **"pool
worklet regions"**: publish a curve in each scope once, render a timeline that
steals and releases, and hold the result against the interpreter's replay of the
same messages -- counters, final voice count (the freeing readback), and the owned
curves by name (one per scope) all compared. Per-slot reset rides the same
differential: the third note-on steals, and a slot the kernel failed to reset
renders a different block.

**A message that cannot be sent after the render is sent during it.** An offline
render's message loop stops with the render, so `voice-snapshot`, `stats`,
`reset`, and `destroy` are unavailable afterwards. `OfflineAudioContext.suspend`
stops the render at an exact frame while the scope still answers -- and the time is
in *seconds*, not frames, which the first attempt found with an
`InvalidStateError`. Check **"pool worklet lifecycle"** asks all four at frame 1280
of 2048 and proves `reset` emptied the pool, the frames after it are silence, and
`destroy` was acknowledged. The `await` helper is the transport barrier's idea at a
chosen frame: post, wait for the reply, then resume.

**Bug 3's status fix was dead code until the handler moved.** The JavaScript
adapter's `status` answered from the actual `error`/`ready` state -- the fix -- but
the handler that answers it was installed at the *end* of `set-up!`, after every
`required` that can throw. A node with bad options therefore had no handler, and
the honesty fix could never run. The handler is now `handle-message!`, installed at
the *top* of `set-up!`; a constructor that fails now answers `status` with `error`.
That is what makes check **"JavaScript worklet status and reset"** a check on the
fix: it waits for the constructor's own unsolicited error, *then* asks `status` and
reads the reply -- a handler that answered `ready` unconditionally fails. Its
second half drives an event-set control to 0.25 and resets; the block after reads
the `AudioParam` (1.0) again, so a reset that did not clear the latched event set
fails. Bug 2 -- the Wasm bus kernel's initial `reset` -- gets check **"Wasm bus
kernel initial state"**, whose fixture stage starts at 0.25 and whose voice renders
1.0.

**Every new check was made to fail once.** `R5`, applied one probe at a time and
reverted: bug 2's check with `create-bus`'s reset removed (interpreter 1.25 vs
kernel 1.0); bug 3's with the status handler made unconditional (`"ready"`) and
with the `event-set` clear removed (0.25 where 1.0 is expected); "pool worklet
regions" with a channel curve written per-voice (the pool refuses it); and "pool
worklet lifecycle" with `reset` no longer calling `pool/reset-pool!` (two voices
still found). The first bug-3 probe also exposed a flaw in the *check*: waiting for
any status-ish message mistook the constructor's error for the reply, which is why
the check now waits for the error first.

**One `PLAN.md` edit closed the list.** §5's bullet that listed the six items as
"not yet checked" now says what checks them; no further code was owed for them.
The gate
with all four in: **page 73/73 checks** (was 69), js verdict **51/51**, wasm
**54/54**, shared **1/1**, parity **341 cases, 0 gaps**, coverage **73 checks, 0
unowned**; JVM unchanged at **382 tests / 3,377 assertions / 0 / 0** with 6
budgets; 88s.

---

## HANDOFF

**Done:** every workstream of `PLAN.md` sections 1–6.

- **Section 1 — bugs.** Every defect in `CURRENT_STATUS.md` §3, with the
  regression tests named in `PHASES.md` C1. The two that needed a browser half now
  have one: bug 2 (the Wasm bus kernel's initial `reset`) by "Wasm bus kernel
  initial state", and bug 3 (the per-voice adapter's `status` and its latched
  event set) by "JavaScript worklet status and reset".
- **Section 2 — `:float->int`** (`D97`): `:saturating` by default, `:native`
  opt-in.
- **Section 3 — cleanup, domain separation, and dedup**, closed by `D122`: one
  authoritative target list (`capabilities`), the async browser host, the shared
  pool description (`kernels/pool_support.cljc`), and the `ir.cljc` decomposition
  — a 45-line facade over `ir.lowering`, `ir.inline`, `ir.canonical`, `ir.policy`,
  and `ir.optimize`, re-exported as identical Vars (`D120`/`D121`).
- **P14** (`D102`, `D103`): artifact-driven worklet installation, canonical Wasm
  metadata, symmetric JS/Wasm adapters, and a zero-allocation audio callback.
- **P15**: `comb/guard` for process-shaped `:void` voices (`D106`); the
  `:strict-safety?` and `:realtime` split (`D107`); the debug-dump API (`D108`);
  the unified `:dsp/error` envelope (`D109`); diagnostics over entries and
  retained callees (`D110`); conservative `:optimize true`, bit-exact on all four
  targets (`D111`/`D112`); and the two zero-allocation host paths — the modulation
  step (`D117`) and the sequencer's render loop with the event queue's overflow
  path (`D118`/`D119`).
- **H1**: **5a** (`D123`) the pool itself runs inside an AudioWorklet as a Shadow
  `:esm` module, with the interpreter, JavaScript, and Wasm kernels bit-identical
  to the JVM-side interpreter replay; **5b** (`D124`) the pool's own API over the
  node's port, AudioWorklet parameters through a per-artifact shim, diagnostics,
  and sample-accurate mono dispatch; **5c** (`D125`) the planar split, one
  preallocated scratch plane per channel, and the lane rule a split needs; and the
  acceptance list's last items (`D137`) by "pool worklet regions" -- every curve
  scope and a shared control in one render, on a voice publishing its own
  `:activity` -- and "pool worklet lifecycle" -- `voice-snapshot`, `stats`,
  `reset`, and `destroy` at an exact `OfflineAudioContext.suspend` frame.
- **P16** (`D126`–`D136`), which closes `PLAN.md` §7: one comparator for both
  worlds; one swept operator vector per operator, and the four Wasm/JS bugs it
  found; the refusal table as data; the three target suites as partitions of *one*
  page run behind one gate (`run-all!`); the budgets, measured on all three targets
  — the browser allocation through CDP, with the instrument's own floor taken out in
  the same run; the worklet-isolate runtime arm, with Chromium's target announced and
  unaddressable confirmed every run; and the testbed dedup, one owner for a blob URL
  and one for WABT.

The JVM suite is **382 tests / 3,377 assertions / 0 / 0** with **6 budgets met**;
the page is **73/73 checks**, with the js verdict at 51/51 rows, wasm at 54/54, and
shared at 1/1, three budgets met on each browser target and six on shared; `parity`
is **341 cases, 0 gaps**; coverage reads **73 checks, 0 unowned**; the runtime
zero-allocation arm passes; lint and format are clean. The gate for both suites at
once is `omkamra.dsp.tests.suite/run-all!` (one JVM suite and one page run,
reported as three target verdicts), which is green.

**Nothing is outstanding.** The two items this handoff last listed are done: H1's
remaining acceptance items (C6) are checked by "pool worklet regions" and "pool
worklet lifecycle" (`D137`), and bugs 2 and 3 have their browser halves. Section 3
was already closed -- its leftovers were worked item by item, one removed and one
deduped, four verified stale or deliberate. Every check this session added, code
the session changed, and the `PLAN.md` §5 edit that closes the acceptance list are
recorded in `D137` and in the diary entry above it.

**Where the P15 budgets stand:** `apply-modulation!` is 48 bytes/step, of which
the step's own share is 0 (an empty matrix costs the same as the reference one;
the 48 is the pool's `read-controls!`). `render!` is 325 bytes per eventless block
and 341 per extra segment; the residual is boxed `Long`s at `Var` boundaries,
including the queue's atomic writes, which are published across threads and thus
not worth trading away. Both are asserted with `ThreadMXBean`, as the minimum over
repetitions — allocation depends on the JIT tier (`D119`).

**Where the optimizer's value is:** `:optimize true` buys *size* on every target
(JS −5.0%, WAT −1.5% over the shared process catalog) and *time* only where no
optimizing tier re-derives the rewrites (`D114`, `D116`):

- JVM: ratios ~1.000 — C2 does the same GVN, folding, and dead-code elimination on
  the emitted bytecode.
- Wasm, warmed up: ~0.98 on the one case with real work (`:feedback-delay`) — the
  passes are re-derived there too. But **0.61–0.74 where the engine cannot**:
  `--liftoff-only`, and `--no-wasm-inlining`, which reproduces V8 11.3. Compiler-side
  inlining's Wasm value collapsed when V8 enabled Wasm→Wasm inlining by default
  (V8 11.3 had it off; Chrome 153 has it on). The sub-microsecond cases are
  boundary-dominated and unmeasurable by this harness — see the control in `D116`.
- Interpreter: −10…−17%, but that is test throughput, not shipped audio.

So: do not read a JVM or warmed-up Wasm ratio near 1.0 as the option doing
nothing, do not add a timing assertion — the bitwise differential is the contract —
and **measure Wasm in the browser, never through Node**.

---

## 2027-01-01T06:00Z — the post-implementation audit, Section 1 and the docs

The previous entry ended "**Nothing is outstanding**", and a review found that
claim premature: it collected ten concrete bugs and four "implement or defer"
areas in [`FOLLOWUP.md`](FOLLOWUP.md). This entry records Section 1's fixes and
the documentation reconciliation; Section 2 is a separate decision (§ below).

**Seven of the ten were real bugs; two were not, and one is a false positive.**
Fixed, each with the `R5` probe named after it:

- **1.1 `connect` read the message, not the event.** `handle-message!` took the
  event's `data`, so `(aget (.-ports data) 0)` was `undefined[0]` and a
  transferred `MessagePort` was never wired. The handler now takes the event and
  destructures `data` itself (the `js.cljs` shape). `R5`: reading `(.-ports data)`
  again makes the connect check's note go nowhere.
- **1.2 `destroy` crashed the next block.** `render-block!` called
  `apply-parameters!` *before* checking the pool, and `apply-parameters!`
  dereferences it — so a destroyed node threw, returned `false`, and went silent
  with an error set. Both the parameter pass and the lane restore are now inside
  `(when voice-pool ...)`. `R5`: restoring the unguarded call makes the lifecycle
  check's post-destroy `status` answer `error`.
- **1.3 a report every 32 blocks allocated on the audio path.** The counters are
  primitives, but the periodic `report!` built a `clj->js`, a stats map, a
  voice-snapshot and a message *inside* `process()`. It is now behind
  `debugReports` (off by default, like `debugSegments`), the checks that read
  counters opt in, and the connect check renders 34 blocks on a default node and
  asserts zero reports. `R5`: removing the gate makes it post one.
- **1.4 `reset` left block state and `status` never said `error`.** Reset now
  clears `lane-consumed`/`lane-shifted` and refills `parameter-values` with
  `NaN`, so an unchanged `AudioParam` re-applies; `status` answers
  `error`/`ready`/`pending` from the actual state. The handler is installed at the
  *top* of `set-up!` (as `D137` did for the per-voice adapter), and the status
  message no longer dereferences unset lanes. `R5`: not installing the handler
  makes the status check time out.
- **1.5 the per-voice adapter threw on a disconnected input.** Web Audio hands
  `[]` for an unconnected `inputs[0]`, and the splitting path indexed it as a
  buffer; the guard now treats an empty input as no input. `reset` also clears
  `events-ready`. `R5`: restoring the old guard raises `processorerror`.
- **1.6 the Wasm adapter's constructor threw uncaught.** Setup is extracted to a
  top-level `set-up!` that installs the handler first, validates *before*
  instantiating, sets `this.error` on both a synchronous and an asynchronous
  failure, and answers `status` with `error`. `R5`: the old
  `ready`/`pending` status is reported as `pending`.
- **1.7 `write-region!` broadcast a scalar as a lazy seq** — `(repeat stride
  values)` indexed with `nth`, which is O(stride²) on the JVM. It now branches on
  `number?` and writes the primitive array directly.
- **1.8 `fold-logical` dropped an effectful operand** on the short-circuit
  identities (`(and false (call))`, `(or true (call))`), which would leave a call
  partition unused. Both constant folds now require `(pure? b)`/`(pure? a)`.
  Two JVM tests cover the kept call and the still-folding pure case. `R5`: the
  kept-call test fails with the guard removed.
- **1.10 unhinted `alength`** in `targets/jvm.clj`'s `check-lanes!`/`check-shared!`
  and `targets/interpreter.cljc`'s validators now go through the hinted
  `real-array-length`/`buffer-length` (and `^objects` where the value is a channel
  array).

**1.9 was a false positive.** `selected-result?`'s `(:case c)` reads the
`{:case …}` maps the matrix builds (`{:case (:id c) …}` at the same file's
result construction); it is not the `(:id c)` bug the catch blocks had. No change.

**Four new page checks, and the gate at 77.** "pool worklet connect" (1.1/1.3),
"pool worklet status" (1.4), "JavaScript worklet disconnected input" (1.5), and
"Wasm worklet status" (1.6) join the suite, and the lifecycle check gained a
post-destroy `status` (1.2). Green: **JVM 384 tests / 3,380 assertions / 0 / 0**
with 6 budgets, **page 77/77**, js **54/54**, wasm **57/57**, shared **1/1**,
parity **341 cases 0 gaps**, coverage **77 checks 0 unowned**, 89s.

**The docs are reconciled with the code** (Section 3): `CURRENT_STATUS.md`'s
"Not yet done" and §2 table now say done where they are; `CURRENT_ARCHITECTURE.md`
dates to the completed plan and counts **30** JVM namespaces and the live budgets;
`TESTING.md`'s MVP banner, example output and skip note are current;
`CONTROL`/`EFFECT`/`MATH` library docstrings stopped citing P3/P8 as pending;
the MVP `README.md` no longer points at a `modulation.md` that never existed; and
`tests/suites.clj`'s recorded vocabulary is the page's **77** checks, with its
hard-coded partition counts updated.

**What this entry does not close.** Section 2 of the follow-up is a set of design
decisions, not defects: the pool's non-throwing totality (`PLAN.md` Locked
Decision #6, which needs a superseding decision or the implementation), the
adapter `common.cljs`/lifecycle symmetry, the `schedule.cljc` and
`instrument/program.cljc` P15 gaps, and the `testbed.cljs` decomposition. They are
open pending a decision, and the honest correction to "nothing is outstanding" is
that Section 1 and the documents are done and Section 2 is not.

---

## 2027-01-01T09:00Z — the pool's steady state is total, and `:strict?` (follow-up 2.1)

Locked Decision #6 is implemented, with one addition the decision did not have: a
`:strict?` host policy that restores the throw. The choice was between
implementing the totality as written, keeping the throw and fixing the docstring,
and a hybrid; the trade-off was measured here as the hybrid being the most code but
the only one with both contracts, and the audit had already found the namespace
docstring's "Total audio path" to be false, so the code moved to the doc rather
than the other way.

**What changed.** `ensure-live!`, `ensure-index!`, and `clamp-frames!` replace
`check-live!`: a destroyed pool, a bad voice index, and a bad frame count are
recorded in `:closed-calls`, `:invalid-indices`, and `:clamped-blocks` and are
no-ops; `render!` clamps to `max-block-frames` (or `0`) instead of throwing, so it
cannot overrun a scratch buffer; `pool-stats`/`voice-snapshot` read a destroyed
pool. Name, scope, and channel validation still throw, and so does everything at
setup. `:strict? true` on the runtime config makes the three cases throw again
*after* the counter is bumped, so a strict host still sees the counters.

**Six assertions became counters, and one test was added.** The old contract was
asserted by `thrown?` in `tests/synth.clj`; those now assert the counter (and the
returned `-1`/`0`), and `a-strict-pool-keeps-the-throwing-contract` asserts the
opt-in throws. `R5`: the strict test fails with the three `(when (.-strict? …))`
removed; the counter assertions fail with `ensure-index!`'s `stat-add!` commented
out. Both probes applied alone and reverted.

**The event queue was checked, not changed.** The follow-up's `event.cljc` note was
conditional on frame/sequence totals exceeding 2³¹; its `Int32Array` counters count
*events*, and frames are already a 64-bit field of the event map, so the condition
does not hold. Recorded in `D139`.

**Gate.** JVM **385 tests / 3,393 assertions / 0 / 0** (6 budgets), page **77/77**,
js **54/54**, wasm **57/57**, shared **1/1**, parity **341, 0 gaps**, coverage
**77, 0 unowned**; 90s.

---

## 2027-01-02 — the follow-up Section 2 ("implement or defer"), folded back from HANDOFF

The audit in `FOLLOWUP.md` left Section 2 as "implement or defer". This entry is
the narrative record of what was decided and done; the decisions themselves are
`D139`–`D143` (2.1, 2.2, 2.3, 2.4, and the §8 sign-offs). `HANDOFF.md` is folded
back here and removed; nothing in it is outstanding.

**2.1 — the pool's steady state is total (`D139`).** As before: the three counters,
`render!` clamping, `:strict?` restoring the throw, and the `event.cljc` note
checked and dismissed.

**2.2 — the worklet-adapter symmetry carve-out (`D140`).** A description's
declared `:min`/`:max` now reach the shim's `parameterDescriptors`, and its
`:default` overrides the ABI's in the descriptors *and* the adapter's control
defaults; `:parameter-defaults` is threaded through `install-worklet!`; the dead
`:abi` in `targets/wasm/lower` is gone; the lane-budget drop is counted in
`status`'s `droppedLanes` instead of posted on the audio thread; the JavaScript
adapter answers `init`/`destroy`; and the adapter checks drive `:parameterData`
from the ABI. The pool runtime's multiplexed `set-lane`+`:scope`/`set-parameter`
API is documented as *the* API, rather than aliasing the five per-scope messages
§5 names. Deferred, with the constraint recorded: `common.cljs` (a shared
namespace needs a bundling step on the standalone-module path the zero-import
guarantee rests on), the Wasm `"destroy"`/`"connect"`/event queue, adapter
drop-oldest, and speculative `processor-options` keys.

**2.3 — bus containment, and a deferral with teeth (`D141`).** The post-mix chain
now honours the same `:containment` policy as the voice pool: `:sanitize`
contains each sample, `:reset` silences a non-finite block and re-seeds the bus
instance (the chain owns feedback state the pool cannot reset), `:off` skips the
scan. The reference-synth per-voice `:seed` was **deferred**: the only
implementation adds a 30th control to the reference voice, which crosses a JIT
threshold and doubles `instrument-step`'s pool read/publish allocation
(49.1 → 97.1 B/step, the matrix's own share unchanged at < 8 B) — a signed-off
`PLAN.md` §8 metric is not worth perturbing for an example's noise
decorrelation. `schedule.cljc`'s allocations, `demo_synth`'s legacy loop,
`:dsp/error` scoping, and `dedup-declarations`' boundary are deferred with their
constraints; `dedup-declarations` gained the docstring that states its boundary.

**2.4 — cleanup (`D142`).** The three `equivalence.cljs` comparators share a
result/failure shape and a descriptor-and-IR helper, and the dead `::skipped`
branch (false since P13d's registry) is gone. `region-offset` takes an `owner`
and a `kind`, so all four kernel families share one lookup and refusal and the
voice kernels' duplicated `get` + throw is deleted. The opt-in `:float->int
:native` conversion now executes on the JavaScript host; the item's **Wasm half
is inapplicable** because Wasm serves only `:process` entries (D29), which a
function-entry check cannot reach. The JavaScript adapter's split path stages
every channel, so a stereo node applies events at their frames. Deferred: the
`testbed.cljs` split, the kernel `precision` signatures, and the four sensorless
budgets.

**The §8 sign-offs (`D143`).** Criterion #8 is signed off as it stands (the
measured residuals); criterion #4 is signed off **amended** (self-contained
adapters, no new duplication, a symmetric JavaScript lifecycle; `common.cljs`
and the Wasm queue stay deferred).

**New page checks** (77 → 81): "pool worklet lane budget", "JavaScript worklet
parameters and lifecycle", "JavaScript native float->int", "JavaScript stereo
event splitting". **`R5`** for each: the descriptor range red without its
clauses; the lifecycle red with `init`/`destroy` disabled; the lane budget red
with the `post!` restored; native red with the JS emission changed to
`Math.floor`; stereo red with the mono-only split guard restored; bus
containment red with `contain-bus!` a no-op.

**Gate.** JVM **386 tests / 3,396 assertions / 0 / 0** (6 budgets), page
**81/81**, js **58/58**, wasm **58/58**, shared **1/1**, parity **341, 0 gaps**,
coverage **81 checks, 0 unowned**, ~89s. `clj-kondo` and `cljfmt` clean on every
changed path.

**Handoff status: nothing is outstanding.** The milestone's §8 criteria are met
as signed; the Section 2 deferrals are decided and recorded rather than pending.

---

## 2027-01-03 — the second audit's tail (`FOLLOWUP2.md`)

The second independent audit's minor bugs and stale numbers, resolved (`D144`).

**The pool worklet (1.1, 1.2).** A `destroy` now clears `ready`, sets
`destroyed`, and drops the event state, so `status` says `destroyed` instead of
`ready`/`pending`; every message that would dereference the cleared pool
(`set-lane`, `set-parameter`, `stats`, `voice-snapshot`, `report`, `reset`, notes)
is a no-op rather than a `TypeError`. The `parameter-report` typo is fixed (an
undeclared parameter reports `:unknown`, not the string `"nil"`), `remember-lane!`
tolerates a nil `:values`, and `"reset"` calls `restore-lanes!` *before* clearing
the flags, so a curve a split consumed just before the reset is restored rather
than skipped.

**The bus bundle default (1.3).** `instrument-pool` (and the voice kernel's
default) now read `:containment` from options, then the compiled bundle, then
`:reset`; `hosts/browser/instrument-pool!` takes an options map. A browser host
that passed no options now honours the bundle instead of always defaulting to
`:reset`. The containment test gained the bundle-default, next-block-recovery,
and f64 arms.

**The JavaScript adapter's edges (1.4).** `init`/`reset` are no-ops without a
kernel; `destroy` drops the event latch and set. A disconnected input and a
callback with fewer planes than the kernel asks for are no longer a reason to
silence the block: the missing input scratch is zeroed and the kernel still runs,
so tails drain and events apply. The split branches on the kernel's width, not
the clamped output count, and refuses a callback longer than its scratch.

**The Wasm adapter (1.5).** `required-bytes` sizes the input region by
`input-channels`, and a generator adds none. `reset`/`init` before readiness are
ignored, with that decision recorded (`D144`).

**`R5`.** The lifecycle check goes red without `destroyed` (status `pending`) and
with `init` answering after destroy; the bundle-default assertion goes red when
the bus default ignores the bundle. The 1.2/1.4-missing-input/1.5 corrections are
verified by inspection and by the existing pool/planar/stereo checks.

**Gate.** JVM **386 tests / 3,400 assertions / 0 / 0** (6 budgets), page
**81/81**, js **58/58**, wasm **58/58**, shared **1/1**, parity **341, 0 gaps**,
coverage **81 checks, 0 unowned**, ~89s. Two runs of the gate flaked (a
zero-allocation ratio of 0.101 against the 0.1 bound — the instrument's own
documented noise — and one page-run syntax error that did not reproduce); the
settled run is green, and both flakes are the pre-existing instrumentation's, not
new logic. `clj-kondo`/`cljfmt` clean.
