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

---

## HANDOFF

**Done:** Section 1, Section 2, all of P14, bug 19, bug 14, and Section 3 up to
and including the portable `instrument/program` (the capability table,
`instance.cljc`, `synth/bundle` explicit `:target`, `hosts/browser.cljs` with the
worklet API, `kernels/regions.cljc` + `kernels/pool_support.cljc` in all four
voice and four bus kernels, `targets/common`
`zero-initializer?`/`mangle`/`abi-flags`, `omkamra.dsp.forms`, lazy SCI in
`source.cljc`, the Wasm Taylor and `mix-voice!` dedups, the dead
`expression-operators`/`library-namespaces` removals, and the portable
`instrument/program` lowering with the browser `compile-instrument!`/
`build-instrument!` path). The JVM suite (**296/2,690**) and the full browser
suite (**59/59**) are green; lint/format clean.

**Next (larger pieces, in order):**

1. **`ir.cljc` decomposition** — split the 3,400-line namespace into
   `omkamra.dsp.ir.*` (lowering, inlining/target-prep, canonical serialization,
   diagnostics/policy, optimization) as pure moves, keeping `omkamra.dsp.ir` as
   a thin facade. This is the last Section 3 item.
2. **Sections 4–7** — H1 (worklet runtime owning a voice pool), P15 (unified
   `:dsp/error`, static safety, debug dumps, `:optimize`, `comb/guard`, zero-alloc
   host modulation), P16 (three-target nREPL suites + EDN perf/alloc budgets + the
   CDP worklet-isolate zero-alloc check).
3. **Section 3 leftovers worth folding into P16:** consolidate `library_registry`
   so the 9 library namespaces are listed once; reuse `capture/source-of` and the
   alias/refer helpers in `sci.cljc`'s bootstrap string; the remaining dead-code
   removals (`channel-slot`, `$channel`, the unused `channels` param in
   `targets/js.cljc`).
