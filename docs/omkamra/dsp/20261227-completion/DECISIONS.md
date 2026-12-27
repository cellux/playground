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

## D106 — a process-shaped guard zeroes the skipped slot's region

`guard` (M6b) was written for a module-shaped voice: a skipped slot reproduces the
sample the voice would have produced, which is a value select. A process-shaped
(`:void`) voice writes a region instead, so there is no value to select between,
and `synth/bundle` lifted the gate off it — such a voice was fused without
guarding.

`guard` now handles `:void`: the call is bound with `with-buffers` (the mechanism
by which a process-shaped callee's output becomes a region in its own call
partition, F2/D57), those channels are forwarded to the wrapper's own `:output`,
and the `else` branch zeroes **every** channel of that output. The zeroing is the
point: when a slot is skipped its region would otherwise still hold the last block
it wrote, and `poly` *sums* regions, so a reset slot would leak stale samples into
the mix. The voice must declare `:process :channels` — the requirement `poly`
already places on a fusable process-shaped voice — so the count is known without
scanning the body. A process-shaped voice that reaches `guard` without it is
refused, rather than zeroing an unknown number of channels.

## D107 — `:strict-safety?` is opt-in, and `:realtime` separates guaranteed from derived flags

`ir/validate-runtime-policy!` returns `:realtime`. Four of its flags are
*structural*: the closed IR grammar has no allocation, lock, reflection, or I/O
instruction, so `:allocations?`/`:locks?`/`:reflection?`/`:io?` are `false` by
construction. The other two are *derived* from the IR — `:unbounded-loops?` (a
`while` whose `:bound` is nil) and `:dynamic-indices?` (an array/state load/store
with a non-constant index, or a buffer whose access is dynamic) — because the
grammar admits both and only the definition says whether one is present.

They stay warnings by default (`:diagnostics`), because a legitimate definition
needs them: `library/delay.cljc`'s delay line indexes its scratch array with
`(mod (- cursor whole) 64)`. `:strict-safety?` (default `false`) is the caller
asking for them to be errors. The check runs in `compiler/compile` after
`prepare-for-target` and before target dispatch, so it covers both entries and
every backend, and it is what gives the option schema a way to *refuse* a dynamic
index rather than only report it. A proven-bounded whitelist (a `mod`/`bit-and`
mask) is out of scope, as §6 states.

## D108 — the dump is pure data, and `compiler/stages` is the pipeline's one step exposure

`compile` and a debugger want the same pipeline, so `compiler/stages` runs it and
returns every step — the effective options, the linked unit, the normalized entry
definition, the portable IR the target received, the ABI, and the artifact — and
`compile` is `(:artifact (stages …))`. There is one pipeline, not a second one for
inspection.

`omkamra.dsp.debug/dump` builds a map from those stages whose values are all pure
data: no `:invoke`, no host class, no byte array. `:ir` is the canonical form
(D77/D78) and `:ir-text` its stable text, so a dump is comparable across worlds;
`:target-output` carries the target's own emission as data — the JavaScript or WAT
text, the Wasm memory/exports layout, the interpreter IR, or the JVM class name.
The whole map round-trips through EDN, which the test pins, because that is what
"inspectable without scraping console output" has to mean if a dump is to travel
between the JVM and a page.

The facade re-exports it (`dsp/dump`) rather than wrapping it, so there is one
docstring and one implementation in both worlds.

## D109 — the envelope is a boundary, not a convention; the kind is authoritative

Every compilation stage reports failure through `omkamra.dsp.error`. `kinds` is
the closed taxonomy, `envelope` builds the data (dropping absent keys, with the
kind authoritative — a context carrying a stray `:dsp/error` cannot change it),
and `fail` throws it. `descriptor`, `capture`, `linker`, `ir`, `event`,
`modulation`, and `synth` all delegate their `fail` to it, so there is one place
that decides what the envelope is.

What makes the envelope a *guarantee* rather than a house style is `boundary`.
Each stage runs its entry under a boundary: an already-classified error passes
through untouched, and anything else — an unclassified `ex-info`, a raw host
exception, a `js/Error` — is wrapped in that stage's kind with the original kept
as the cause. The compiler's target dispatch is a `:backend-error` boundary, so
whatever a backend throws arrives classified, on every target including the JVM's
(which is registered from `dsp.clj`). SCI's read/eval/macro path is a
`:sci-error` boundary; the bare failure to find a requested definition is not a
read failure and stays `:invalid-definition`.

Two consequences follow. A caller can branch on `(ex-data e)` alone, because the
kind is always present and one of the known ones. And an *unexpected* failure
still lands on the envelope, so it is visible as `:backend-error` at the point
the backend ran rather than as a host exception a caller has to know about.

`:expected`/`:actual` replace the earlier ad-hoc `:value`/`:supported` on the
option sites (only `:dsp/error` and `:option` were ever asserted), and a linker
cycle keeps `:dsp/cycle` but also carries the canonical `:dependency-path`.

## D110 — an entry's diagnostics cover its retained callees, and a callee's warning names the callee

`process-diagnostics` was a process-body walk. A `:function` entry had no
diagnostics at all, and a callee's own body — retained as a module, and never
inlined at lowering time — contributed to the derived `:realtime` flags (which
walk the whole IR) but not to the explanatory `:diagnostics`. So a definition
could be `:dynamic-indices? true` with an empty warning list, which is the one
inconsistency this P15 item removes.

Now an entry's `:diagnostics` is its own body's plus every retained callee's, for
both `:function` and `:process` entries; `function-abi` carries it beside
`process-abi`'s. The entry's own warnings stay untagged, while a callee's carry
`:dsp/definition`: an IR path inside a module means nothing without the module it
is in, and a dynamic index in a library definition is not the same warning as one
in the entry. Definitions are sorted by id, so the concatenation is
deterministic (D79's rule about generated names applies to data too).

`validate-runtime-policy!` already walked the whole IR, so the flags were always
right; this makes the message agree with the flag. `:strict-safety?` reads the
flags, so it was already correct for callees — the tests pin both the warning and
the refusal on the same definition.

The host-adapter guarantee is the other half of the same item: the four
structural flags are constant because no IR instruction can allocate, lock,
reflect, or do I/O, and `hosts/jvm`, `hosts/browser`, and both `worklet_adapters`
now state that contract, naming the JVM `Kernel` protocol's call overhead as the
one residual, separately measured bound rather than folding it into the claim.

## D111 — `:optimize true` is bit-exact, and its guard is a bitwise differential

The option promises *never different numbers*. That is stronger than an audio
tolerance, and it is what makes turning it on safe: an author asks for smaller or
faster code, never for a different result. Four rules follow, and they are stated
in the optimizer so a later pass cannot quietly break them.

**No floating-point reassociation.** Folding is only ever the two-operand node the
IR already has: `(+ (+ a b) c)` is never rewritten to `(+ a (+ b c))`, because the
two round differently.

**Operands are narrowed before an operation.** A float constant is narrowed to the
kernel precision (round to f32, identity for f64) exactly as the runtime narrows
it, then the operation is computed and the result narrowed. Folding `(+ a b)`
without narrowing `a` and `b` first rounds twice in a different order than the
runtime does.

**Only exact-then-round operations are folded.** Integer and boolean operations,
and float `+`, `-`, `*` — the exact sum or product of two f32 values fits a
double, so one narrowing is the native result, on the interpreter (which rounds
f64 with `fround`) and on Wasm (a native f32 instruction) alike. Float `/` double-
rounds and is left alone; the transcendentals (`sin`, `pow`, …) are not
reproducible in a host double and `:convert` (`float->int`) emits a policy-
dependent instruction, so neither is folded.

**Nothing that owns a call partition is dropped.** All four fused voice kernels
assert `(= slots (count (:call-partitions abi)))`, so a branch whose *discarded*
side contains a call is kept whole, and a `:declare` whose initializer can call is
never removed. Dead-local elimination removes a declaration only when its local is
neither read nor assigned and its initializer is pure.

The passes run inside `ir/lower*`/`ir/lower-process*`, before memory requirements,
diagnostics, and effects are derived from the body, so those describe what is
actually emitted rather than a program that no longer exists. `:optimize false`
(the default) makes this a no-op.

The guard is the differential itself, and it is bitwise: `omkamra.dsp.tests.optimize`
compiles each definition twice for `:jvm` and `:interpreter` at both precisions
and compares raw bits; the browser's "optimized process/function matrix" checks
compile each catalog case twice and compare the two kernels' own outputs with
`matches-value?` (exact, signed zero and NaN included) on JavaScript and Wasm.
That is deliberate: comparing the optimized build to the *interpreter* could not
be bitwise on Wasm, because the interpreter cannot reproduce Wasm's transcendental
emulations — so the optimized build is compared to the unoptimized one instead,
which is the actual claim.

Inlining, stateless CSE, bounded-loop simplification, and `:builtin` folding are
not implemented yet. They are deferred, not forgotten, and the differential above
is the gate each will have to pass.

## D112 — size-limited inlining never copies a callee that owns a region

`:optimize true` inlines a callee whose lowered body is at or under 24 IR nodes
(`optimize/inline-node-threshold`), through the existing `inline-calls` so a
stateful callee's state is rebased into its call site's partition. Inlining does
not change the entry's own call sites, so the call-partition count the fused
kernels assert is untouched.

One exclusion, and it was not a guess. The bitwise differential failed on the
catalog's `region-buffers` and `stereo-region-buffers` cases on both JavaScript
and Wasm the moment inlining was enabled: a process-shaped callee writes into a
buffer *region* the caller binds with `with-buffers`, and a copy of its body gets
its own region, leaving the caller reading the wrong one. A definition that
declares `:buffers` or `:region-slots` is therefore never size-inlined; it stays a
call. This is the same hazard the plan named as D47's "uncallable bodies" — the
ones a method cannot take because it cannot return a scratch array — and the
reason the differential is the gate rather than the size measurement.

The threshold is a named constant, not a scattered literal, so the one number to
argue with is `optimize/inline-node-threshold`. The size benchmark over the whole
shared catalog (every process case, emitted text, f32) is the counterweight:
JavaScript 172,539 → 163,944 bytes and Wasm/WAT 676,174 → 665,805, and
`optimize-reduces-emitted-size-on-catalog-fixtures` pins that the passes still
fire.

Stateless CSE, identical inlined-body dedup, and a runtime (as opposed to size)
benchmark remain unimplemented; the differential and the size test are the gates
each will have to pass.

## D113 — the JVM target drops its generated class from Clojure's class cache

`clojure.lang.DynamicClassLoader.defineClass` registers every class it defines in
a **static** `classCache` (`ConcurrentHashMap<String, Reference<Class>>`), so a
class Clojure `eval`ed can be resolved again by name. The DSP JVM target defines
each kernel through `insn/define`, which goes through exactly that method, and
`class-name` appends a globally unique counter — so every `:jvm` compile added an
entry under a name that could never be reused, and the class behind the
`SoftReference` was freed only under memory pressure. A long session accumulated
thousands.

How it shows up, and how to see it: a development session's JVM heap keeps
climbing, and `jcmd <pid> GC.class_histogram` reports tens of thousands of live
`clojure.lang.DynamicClassLoader` and `java.lang.Class` instances that survive a
`System/gc` — roughly one class per `:jvm` compile, plus one loader per
`tools/reload`. The field itself is the quickest confirmation:

```clojure
(.size ^java.util.Map
       (.get (doto (.getDeclaredField clojure.lang.DynamicClassLoader "classCache")
               (.setAccessible true))
             nil))
```

`define-class` wraps `insn/define` and removes the entry for the class it just
defined. That is sound because a kernel is *returned and used directly*: nothing
ever resolves it by name, so the cache entry is pure overhead. Two facts make it
safe rather than hopeful — `ClassLoader.loadClass` tries `findLoadedClass` before
the cache, so a class already defined in its own loader needs no entry; and every
kernel gets a fresh `DynamicClassLoader` and a unique name, so no other loader
can be holding the name.

The removal is reflective and failure-tolerant: where the private field is not
there, `define-class` is just `insn/define`. It is deliberately *not* a general
cache purge. The reloader's own compiled-function classes fill the same map, and
those *can* be resolved by name by a later eval, so clearing them wholesale would
be a correctness risk for a memory win that soft-reference clearing and a restart
already provide. Pre-fix `omkamra.dsp.generated.*` entries were purged once by
hand, and that purging is not automated for the same reason.

## D114 — the optimizer's runtime value is host-dependent; the JVM's JIT re-derives it

`:optimize true` was accepted as "benchmarked reduction in emitted size /
runtime". The size half is real and target-independent. The runtime half is not
uniform, and measuring it changed what the option should be *said* to do.

On the JVM the same catalog cases come out at ratio 1.000–1.010 — no measurable
change — while their artifact sizes drop (a shared process case 1769 → 1532
bytes, −13%). The reason is that C2 eliminates exactly what the IR passes
removed: a second load of the same array at the same index, with no store
between, is redundant in the bytecode too, so HotSpot's GVN deletes it. Constant
folding and dead-local elimination are re-derived the same way. The two paths
reach the same machine code; the optimized one reaches it with less code.

The control that proves the mechanism is the **interpreter**, which has no
optimizing tier, so nothing can put the work back. The same three cases there:
`:repeated-subexpression` ratio 0.831 (−17%), `:feedback-delay` 0.904 (−10%),
`:biquad-multimode` 0.988. The pass is not dead code; it is work that a host with
an optimizing compiler would otherwise do itself.

Consequences, all of which are now in the code rather than only in this note:

- `harness/bench`'s `optimize-row` takes a `:target`, and its section comment
  says a JVM ratio near 1.0 is the *expected* result — otherwise a future reader
  would "fix" the benchmark, or delete a pass that a JVM measurement says is
  useless.
- `:optimize true` is documented as buying **size** everywhere and **time** where
  nothing re-optimizes the code — the interpreter, and a minimal Wasm/JS runtime
  whose baseline tier does less than C2 or TurboFan. Its size effect is what D45's
  cliff is about: compile time, artifact size, and the JIT's own inlining budget.
- The suite's gate stays the bitwise differential, not a stopwatch. A timing
  assertion would encode one host's JIT behaviour as a contract.

## D115 — the optimizer is for size, determinism, and the interpreter — not for JVM throughput

`D114` measured the JVM re-deriving what the IR passes removed. That is an
argument about **what the compiler should optimize for**, and it is worth writing
down before someone "completes" the optimizer with the classical passes.

Start from the other direction: what can a downstream optimizing tier *not* do?
Those are the things the portable compiler exists for.

- **Pin the numerics.** The portable IR's whole point is that JVM, JS, Wasm, and
  the interpreter produce the *same bits*: f32 narrowing in one place, one
  chosen `:float->int` policy, no reassociation. C2 and TurboFan are free to
  reassociate, to contract to FMA, to keep extra precision — so much of the
  compiler's work is *denying* them that freedom rather than performing rewrites.
  That work is not optimization, and it is not negotiable.
- **Not cross the host boundary per sample.** `D47`'s shape — one call per
  definition instead of a copy per call site, a pool that calls its kernel once
  per block — is worth far more than any IR rewrite, and no JIT sees across it.
- **Not allocate.** Allocation is observable to the host and to the GC on the
  audio thread; C2 cannot make a `PersistentHashMap` free. This is the rest of
  P15.
- **Stay under a size ceiling.** `D45` was a hard failure, not a slowdown: the JVM
  refused to compile the fused method between N=12 and N=14. Size reduction moves
  that ceiling, and it also pays the JIT's own compile cost and the instruction
  cache. This is the *only* reason size-limited inlining exists, and it is why the
  size test — not the benchmark — is the gate.
- **Say what the code does.** `:effects`, `:realtime`, `:diagnostics`, and
  `:strict-safety?` need the IR regardless of what any backend does with it.

So steady-state throughput on a JIT host is deliberately *not* a goal:

- A pass is kept if it is **size-neutral or better**, or if it serves one of the
  five items above. Constant folding is the clearest case: it is a *precision*
  rule first and a size win second.
- Every pass also carries a bit-exactness risk — `D111`'s differential exists
  because a wrong fold is a wrong number — so the bar is "earns its risk", not
  "might help".
- **Loop-invariant code motion, strength reduction, vectorization, instruction
  selection, register allocation, and profile-guided optimization are out of
  scope** — not "not yet", but "not here". Each is something a downstream tier
  does better, with a runtime profile we do not have. Read this before adding one.

One honest hedge on `D114`'s interpreter numbers: they are *test throughput* and
the reference implementation's own cost, not shipped-audio throughput. On JVM, JS,
and Wasm the optimizing tier is what runs in production, so a pass justified only
by the interpreter is being justified by the conformance suite's speed. That is a
real but small prize, and it is the reason stateless CSE is defensible rather than
necessary.

## D116 — on Wasm the passes live in the Liftoff window; compiler-side inlining's value collapsed when V8 enabled Wasm inlining

`D114` measured the JVM's C2 re-deriving the IR passes. Wasm has the same two tiers
(Liftoff, then TurboFan) on a *different schedule*, so it was measured directly in
the browser the suite drives (Chrome 153, via Playwright with `--js-flags` to force
a tier; WAT assembled with the project's own WABT). Every row here runs an
**identical-module control** beside the real pair, same harness, same
configuration — which turned out to be load-bearing.

**First, what the control killed.** The two sub-microsecond kernels
(`:repeated-subexpression`, `:gain`) are boundary-dominated — ~110–140 ns per
128-frame block, ~1 ns per frame — and their measured ratios are the *harness's*,
not the optimizer's. With the identical module on both sides the second slot is up
to **29% slower** for no reason at all (control 1.271 and 1.058); the real pair
then reproduces those numbers exactly (1.267, 1.053). So there is no optimizer
effect to find there, and an earlier reading of those rows in this entry — 1.000 at
a shorter round length, 0.769 under Liftoff — was measurement, not the passes. They
need a different instrument, not another run.

**Second, what survives, on the case with real work** (`:feedback-delay`; control
1.012 in the same configuration, so the bias is ~1%):

| configuration (Chrome 153) | plain ms/block | optimized ms/block | ratio | control |
|---|---|---|---|---|
| engine default | 0.00155 | 0.00153 | 0.983 | 0.988 |
| `--no-wasm-inlining` | 0.00208 | 0.00153 | **0.736** | 1.012 |
| `--liftoff-only` | 0.00590 | 0.00360 | **0.610** | not run |

- **Warmed up, the optimizer buys nothing**: 0.983, i.e. TurboFan re-derives it.
- **`--no-wasm-inlining` restores a 26% win** (0.736) — and it is the *plain*
  kernel that pays: 0.00155 → 0.00208 ms/block, while the optimized one does not
  move. That is the within-module signature of exactly the call elimination
  `size-limited inlining` does at compile time. V8 11.3 (Node 20, Chrome ~115, two
  years old) had Wasm→Wasm inlining **off by default** — reproducing that world is
  what the flag does — and Chrome 153 has it on. So the compiler was ahead of the
  engine here, and no longer is.
- **Liftoff is where the passes pay, and that window is a product window.** Liftoff
  runs from instantiation until the module is hot: the first seconds of an
  audio worklet, and permanently for any kernel too rare to tier up. There the same
  case is 0.610.

**The methodological rule this entry exists to record:** a two-arm microbenchmark
that instantiates both arms in one process has an ordering bias that grows as the
arm's work shrinks — 29% here, on sub-microsecond arms. State a control or state
nothing. And measure Wasm in the browser: reading it through Node would have
reported the 26% as a present-tense win: a Node process runs a V8 dozens of majors
behind the browser, and whether it inlines Wasm is a version-dependent default.
