# Design decisions

This document records the durable design decisions that shape the
implementation of [`PLAN.md`](PLAN.md).

## Purpose and rules

- **Deliberately separate from [`PHASES.md`](PHASES.md) and
  [`DIARY.md`](DIARY.md):**
  - A **phase** is finished and then never changes.
  - A **decision** stays in force and is referenced by several phases until it
    is explicitly superseded.
  - `DIARY.md` records *that* a decision was resolved, not the decision itself.
- **Never deleted, never renumbered:** Append new decisions in order (`D1`,
  `D2`, … — or continue the MVP series if desired; state the convention on the
  first entry). When a decision changes, mark the old entry `superseded by Dn`
  and add a new decision entry at the end.
- **Prior decisions:** MVP decisions `D1`–`D96` remain preserved in
  [`../20261023-mvp/DECISIONS.md`](../20261023-mvp/DECISIONS.md). Numbering
  continues from the MVP series, so this document's first entry is `D97`.

---

## D97 — `:float->int` is a closed compiler option, default `:saturating`

`CompilerOptions` gains `:float->int` with `:saturating` (default) and `:native`.
The schema admits any keyword and `descriptor/validate-options` reports an
unknown mode as `:dsp/error :unsupported-option` rather than as an invalid shape.
Every execution path must be **bitwise identical** under `:saturating`: `NaN → 0`,
`≤ INT_MIN`/`-Inf → INT_MIN`, `≥ INT_MAX`/`+Inf → INT_MAX`, else truncate toward
zero. `:native` emits each code generator's fastest instruction and leaves
non-finite/out-of-range results host-defined; the interpreter does not serve it.
Supersedes nothing; the plan's Locked Decision 1 is now implemented.

## D98 — the `:wasm-math` default is target-derived, not global

`descriptor/default-options` still carries `:wasm-math :polynomial`, but
`compiler/resolve-options` drops it from the effective options for a target that
declares no `:wasm-math` (everything but `:wasm`) *unless it was requested
explicitly*. Otherwise the injected default would look like a request on every
target and the capability check could never refuse one. An explicit request on a
non-Wasm target is refused with `:unsupported-capability`.

## D99 — the function-entry check runs before target dispatch

`compiler/compile` calls `check-function-entry!` once, before `compile-target`,
so the rule holds for every backend — including `:jvm`, which registers its
`compile-target` method from `dsp.clj`. A code-generating target would otherwise
fail deep inside bytecode emission instead of with the structured error.

## D100 — a dynamic-index diagnostic names its array

A scratch `:array-ref` carries `:array-id` (the local array's name), and
`lower-array-load`/`lower-array-store` copy it onto the `:array-load`/
`:array-store` node, so `process-diagnostics` can name the array in a
`:dynamic-array-index` warning. State arrays keep using `:state-id`.

## D101 — the Wasm f64 sin/cos reduction is bounded, and out-of-bound inputs are NaN

The polynomial sin/cos quadrant reduction converts `n = nearest(x*2/pi)` to i64.
A finite `|x|` above `sin-cos-max-argument` (`1.0e19`, comfortably below
`2^63*pi/2`) is routed to the same guard as a non-finite input: the conversion is
skipped and the result forced to `NaN`. The emulation's argument reduction is
only meaningful within that bound; refusing the conversion is preferable to a
Wasm trap on the audio thread.

## D102 — a duplicated operand is hoisted per target, not into the IR

Three builtin lowerings emit an operand more than once — JavaScript
`[:copysign :float]`, WebAssembly integer `min`/`max`/`/`/`rem`, and JVM
`[:trunc :float]` — so a linear nesting of them produced exponential output
(Bug 14). The fix is per target, in the form each target can actually use,
rather than a target-neutral IR rewrite that would have to know the emission
multiplicity of a target it is not running in:

- JS `copysign` reads each operand exactly once: `Math.abs(x)` for the
  magnitude and `Math.sign(y)` for the sign, read back through `1 / sign` so a
  negative zero stays negative. No temporaries and no closure (a Squint
  expression-position `let` becomes an IIFE, an allocation this path cannot
  afford).
- Wasm uses `local.tee` to evaluate an operand once into a function-local scratch
  `local` and read it back by name (folded `local.tee` is an expression, so no
  block wrapping is needed). The locals are accumulated in a `*temps*` dynamic
  var bound per emitted function and declared in its header — the same shape as
  the emulated transcendental functions' `:locals`, but collected while the body
  is emitted rather than known up front. Names are `$dsp-temp-n`; a DSP name is
  mangled to `[A-Za-z0-9_$]`, so it can never spell a hyphen and collide.
- JVM spills the operand into a temporary double slot with `next-temp-slot`, as
  the integer division guard already did.

## D103 — the worklet audio callback renders sub-blocks into scratch buffers

Web Audio hands `process()` fresh `Float32Array`s for every channel on every call,
so a channel view cannot be preallocated. The adapter therefore preallocates one
scratch block per channel (sized to `maxBlockFrames`, which the host puts in
`processorOptions`, default 128 = `renderQuantumSize`), renders each event-split
sub-block at offset 0 of the scratch, and copies it into the callback's own
buffer at the sub-block's intra-block offset with a plain loop. `.subarray` is
what this removes; `TypedArray.set` cannot copy a prefix without one. The same
path lays out the kernel ABI for a block with an input, which it previously did
not.

## D104 — `kernels/pool_support.cljc` holds the pool *description*, not the pool

A voice kernel differs by world: the interpreter holds a state map, the JVM an
insn instance, the browser a generated object or a Wasm instance. What does not
differ is the description of a pool, which is pure artifact + ABI data — how many
handles a fused instance serves, which base control each handle's write lands in,
which specials a handle publishes, the shape of the lane and shared regions, and
where those regions sit in a generated process's argument list. That description
lives in `omkamra.dsp.kernels.pool-support` (`fused-slots`,
`base-control-count`, `check-fusion!`, `slot-rows`, `partition-specials`,
`region-shape`, `argument-slots`) and all four voice and four bus kernels read it.

The *instance* is deliberately not shared: each world still builds its own voice,
because the instance is exactly what differs. `check-fusion!` and
`partition-specials` take the process's partitions *collection* rather than an
artifact map, because the JVM artifact names them `:partitions` while the other
three name them `:call-partitions`, and the rule is the same either way.

## D105 — `instrument/program` is portable, and `bus-input` is a supplied definition

The post-mix-chain lowering (`bus-input`, `chain-effect`, `lower-bus`,
`compile-instrument`) is `.cljc` on both sides. `bus-input` is captured with
`dsp/defn` in the same file, so ClojureScript names the `.clj` macro side with
`:require-macros` and takes the runtime `dsp/compile` from `dsp.cljs`.
`compile-instrument` supplies `bus-input` in the lower bus's `:definitions`: a JVM
linker resolves it through its namespace, but ClojureScript has no runtime
namespace resolution, and a supplied definition is the same descriptor either way.
The JVM's `:target :jvm` default lives in `hosts/jvm/compile-instrument`, resolved
with `requiring-resolve` so the program namespace's dependency on the JVM kernels
is not a load cycle.

The browser's asynchronous counterpart is
`hosts/browser/compile-instrument!`/`instrument-pool!`, wired into
`examples/reference_synth` as `build-instrument!`/`reference-synth!`. A page
compiles the instrument with the compiler in its own bundle — the same pipeline
as the JVM — so the two worlds run one implementation, which the two
`instrument compilation` browser checks exercise.
