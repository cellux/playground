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

## D117 — the host step is arrays, not maps; the readable reducer stays as the oracle

`apply-modulation!` is a host's per-control-step call, so "allocates nothing" is a
requirement rather than a nicety — and it was allocating **89 KB per step**. The
cause was representational: `instrument-state` built `{:shared {…} :voices [{…}]}`,
`instrument-reducer` did an `assoc-in` per target per voice, and `publisher` read
it back with `get-in`. Immutable data in and out is the readable statement of what
a matrix *means*, and it is the wrong thing to run once per step.

`modulation/instrument-step` is now the host path: one call reads the pool's values
into `double` arrays the step owns, reduces them in place in the plan's order, and
publishes the modulated targets. The state is **linear** — the shared names first,
then the per-voice names as one block per voice — because the plan needs a cell
index per name, never a map per name. A `:delay n` route reads a ring of the last
`max-delay` steps, preallocated and seeded with the pool's state when the step
first sees it. `reference/new-host` holds one `:step` closure instead of
`:state`/`:reduce`/`:publish`, and `instrument-state`/`publisher` are gone with it.

`instrument-reducer` **stays**, as this file's oracle: the same semantics over
immutable data, which is what the semantic tests read and what makes a host path
*checkable* rather than merely plausible. That is the same division of labour as
the interpreter against the targets.

What made the difference, measured on the reference instrument (8 voices, 29
controls, 13 modulated targets): 89,058 → 14,930 bytes/step just by moving to
arrays, then **48** by removing the last of the boxing. The last step is the trap
worth recording: `read-at`/`write-at` take their index as an `Object`, so *every*
access through them allocates a box — a few hundred accesses a step, which was the
entire budget, and the JVM's escape analysis does not rescue it inside a method this
large. Array access on the audio path is spelled out with hinted `aget`/`aset` at
each site instead.

The residual 48 bytes/step is the **pool's**, not the step's: `read-controls!`
allocates ~3 bytes per call (reproducible with no step in sight), and the step calls
it twice per voice per step. The test says so the only way that cannot be gamed by
lowering a constant — an *empty* matrix must cost the same as the reference one:

```clojure
(is (< (- matrix-bytes baseline-bytes) 8.0))
```

Both assertions fail when one `aset` is left as a `write-at` (2,737 bytes/step
against a 49-byte empty-matrix baseline), which is what keeps the check honest.

## D118 — the host render loop is written out, and the queue's overflow path stops boxing per slot

`sequencer/render!` used to delegate to `schedule/render-block!`, which builds a
context map and two closures per call — so a block's allocation grew with the
*events* it carried. The sequencer now drives `begin-block!`/`next-segment!`
itself, which is what `render-block!` does internally anyway; that entry stays for
a host that wants to vary its process per call (the harness and the browser
testbed do), and its docstring says so.

Three things were worth more than the map:

- **The pool list.** `(vec (vals pools))` per block was 304 of the 496 bytes a
  block cost, for a list that almost never changes. It is now cached in a
  two-slot object array keyed on the *identity* of the state's `:pools` map, so a
  handler that replaces the map is still honoured and the identity check itself
  allocates nothing.
- **The frame counter.** An `atom` holding a `long` boxes on every `reset!`; it is
  now one mutable cell (`long-array`/`Float64Array`), set and read through hinted
  accessors. This is the same trade as `schedule`'s own counters.
- **Values that are already boxed.** `segment-offset` and friends return an
  `Object`, so `(long (segment-offset segment))` and handing the primitive back to
  the next `Var` boxes a fresh `Long` per segment for nothing. The loop keeps what
  the scheduler returned and never unboxes it — `pos?`/`zero?` read a boxed number
  for free. This is D117's rule in the other direction: don't *unbox* at a
  boundary either.

For the reference-of-record, in the allocation test's own conditions (512-frame
blocks, an eventless block against one with ten events on distinct frames): the
eventless block went from **709 to 325 bytes**, and each extra segment from **499
to 341**. The residual is API-boundary boxing — the `Segment` accessors above, and
`pop-event!`, whose `AtomicLong.lazySet`/`AtomicReferenceArray.set` take an
`Object` and so have the caller's index boxed. That is the memory model's price,
not an oversight: the queue is published between the control thread and the audio
thread, and measured in isolation `peek-event` and `queue-count` are free while the
*writes* cost. Chasing it would mean trading the atomics for a plain array.

The event queue's **overflow** path was the real find: reaching the slots through
`slot-of`/`set-slot!` boxes an index and its `mod` per step, so a full queue's shift
allocated about **100 KB per push** — on the path whose docstring promised it
allocated nothing. Both the scan for the first future event and the shift now read
the slot array directly at a physical index, once per platform, since the array is
an `AtomicReferenceArray` on the JVM and a plain object array elsewhere. A full
1024-queue push is now **195 bytes**, and dropping into a small full queue 29. The
semantics are unchanged: the same evicted event, the same order, the same counters
(the existing drop test pins `[20 30 40]`). The docstring no longer claims the
overflow path is allocation-free — it is `O(depth)` and boxes a couple of indices,
bounded and on the producer side, which is why `submit!` is the allocating call.

## D119 — allocation is measured at the JIT tier it settles at, so the test takes the minimum

The first version of the sequencer allocation test failed on a *better*
implementation: right after a reload it read 6,140 bytes per dense block, where a
few thousand more blocks later the same code reads 3,732. The cause is the tier,
not noise — every reading in that regime is exactly reproducible (708.78125 five
times over), and C1 will not elide a box or a boxed `Long` that C2's escape
analysis can, so the audio path genuinely allocates more until the method is
recompiled. A single measurement therefore reports the *tier*, not the code.

A single measurement therefore reports the *tier*, not the code, so the per-block
constant is measured by warming up and taking the **minimum** over repetitions --
the value the path settles at. Asserted that way the pre-fix sequencer reads
693.84 bytes per eventless block against a bound of 512, and the fixed one 324.78.

The per-*segment* improvement turned out to be measurable this way not at all, and
that is the sharper lesson. Settled, the pre-fix loop costs 499 bytes per segment
and the fixed one 341-370. Cold, they cost **514 and 505** -- indistinguishable.
The difference is precisely the boxing C2 elides and C1 does not, so the fixed
loop is *only* better once the JIT has seen it, and any bound that separated them
would be a bound on the runner's tier rather than on the code. So that claim is
asserted by **mechanism** instead: `render!` must not call
`schedule/render-block!`, whose context map is what cost the map per segment. A
spy on that Var fails under a delegation and passes without one, at any tier.

Two lessons, then. A number is only true under the conditions it was taken in, and
*a* statistic stable under the conditions you cannot control is worth more than a
bound on the number itself -- here, the minimum where it works and a structural
check where it does not.

## D120 — the IR decomposition starts with the cluster that depends on nothing

`omkamra.dsp.ir` is 3,476 lines and is to be split into `omkamra.dsp.ir.*` as
*parts of one compilation*, keeping `omkamra.dsp.ir` as the facade callers know.
The order of the moves is forced by their dependencies, not by their size:
`omkamra.dsp.ir.canonical` went first because it is the one cluster that refers to
nothing else in the IR -- only `omkamra.dsp.numbers`. The inlining/target-prep
cluster, by contrast, reaches for `constant`, `block`, `collect-effects`, and
`record-leaves` from the lowering core, and `validate-runtime-policy!` for
`effect-types` and `constant`; moving either before the core would only produce a
cycle through the facade. So the core (lowering) goes next, and it is the core
that will decide which of those helpers become public.

Two mechanisms came with it, and they are the ones the rest of the split will use:

- **The facade re-exports rather than wraps**, through `defalias`, which it now
  shares with `omkamra.dsp` rather than copying: `(identical? ir/canonical-form
  ir.canonical/canonical-form)` is true, and the docstring and `:arglists` travel
  with it, so the discovery API is unchanged. clj-kondo is told the same thing
  (`:lint-as ... defalias clojure.core/def`), because to a linter the first
  argument is the interned name and not an expression.
- **A `.cljc` facade needs the macro twice.** `omkamra.dsp.re-export` lives in a
  `.clj` file, so ClojureScript can only take it as `:require-macros`, and the
  ClojureScript compiler *rejects* a plain `:require` of a namespace that has no
  `.cljs`/`.cljc` file: "Should this be a .cljs file?". This is T2 again, in its
  other direction -- not a macro invisible to its own side, but a macro namespace
  invisible to a whole platform.

After the move the JVM suite is 327 / 2,914 / 0 / 0 and the browser suite 64
checks over 423 cases, both unchanged, which is what "pure move" has to mean here.

## D121 — the IR is four namespaces behind one facade

`omkamra.dsp.ir` is now 45 lines: a docstring that lists its siblings and ten
re-exports. The 3,476 lines it used to be are:

| namespace | lines | what it holds |
|---|---|---|
| `omkamra.dsp.ir.lowering` | 2,954 | lowering, which is most of the IR |
| `omkamra.dsp.ir.optimize` | 794 | the passes and their bounds (P15) |
| `omkamra.dsp.ir.inline` | 422 | inlining and target preparation (D47, D112) |
| `omkamra.dsp.ir.canonical` | 96 | the canonical form (P13c, D77) |
| `omkamra.dsp.ir.policy` | 45 | the static real-time policy (P15, D107) |

**The order was forced by dependencies, not by size.** Canonical referred to
nothing else in the IR, so it went first (D120). The core referred to nothing in
the others, so it went second. Only then could inlining and policy move, because
they need three things from the core — and those three are the one visibility
decision the split forced, now named in `ir.lowering`'s docstring: `fail`, so the
other clusters refuse the same way; `collect-effects`, which inlining uses to
recompute an expanded body's effects; and `effect-types`, which policy uses to
refuse an effect the grammar does not know. Nothing else crosses the boundary, in
either direction, which is what made the moves mechanical: after the core was out,
`clj-kondo` reported no unresolved symbol, and the JVM suite passed unchanged.

**Re-export, and three assertions instead of trust.** Every public name in `ir` is
the implementation's own Var (`identical?`), so a wrapper cannot creep in and the
docstring and `:arglists` travel with the name. Beyond that, `tests/ir.clj`
asserts the invariant that T17 cost a whole browser suite to learn: **no facade
name equals a child namespace's last segment**. That check fails on the JVM, which
is the point — otherwise the first symptom is a browser failure with a stack trace
that names nothing useful.

`omkamra.dsp.ir.optimize` is the one sibling `ir` does not re-export: its passes
were always reached qualified, by `ir.lowering` among others, and adding a facade
name for them would be new API rather than a move.

The facade is also where the naming rule of T17 is recorded, because it is a
property of being a facade rather than of any one cluster.

## D122 — the library is enumerated once, and its one irreducible duplicate is checked

Nine library namespaces were written down in three files: as the literal
`ns-publics` calls in `library_registry.cljc`, in `library/doc.clj` (reference
order), and in `tests/literals.clj` (alphabetical, plus a fixture namespace). The
literal calls cannot be derived — ClojureScript's `ns-publics` macro needs a
literal namespace at the call site — but they are the only list that has to be.

So `library-registry/library-namespaces` is the library's inventory, in reference
order, and it is what the doc renderer and both suites read. The literal list
stays beside it, and `the-library-is-enumerated-once` asserts that the two name
the same namespaces and that the count is nine, so a tenth cannot be added to one
without the other. That test also asserts every inventory namespace is loaded and
publishes something — which is what `doc.clj` now depends on, since it renders
descriptors read out of those namespaces and previously relied on its caller
having loaded the library.

## D123 — the pool worklet is a Shadow ES module; H1's gating spike passes

Step 5a asked whether a pool runtime can live inside an AudioWorklet at all, and
what serving it costs. It can, and the answer is the module shape.

* **`:target :esm`, `:runtime :custom`, devtools off.** An AudioWorklet scope
  loads ES modules only, and has no `document`, no `importScripts`, and no
  `performance` (`TRAPS.md` `T19`). Shadow's `:browser` output is a classic script
  with a script-tag loader plus a page REPL client, so it cannot load there in any
  form. The `:esm` target emits a module whose chunks are named by *relative*
  imports, which the scope's loader resolves against the module's own URL;
  `:runtime :custom` and `:devtools {:enabled false :console-support false}` keep
  both page clients out of the entry list.
* **A build with no page is still served.** `:esm` has no Shadow `:asset-path`, so
  the build declares `:omkamra.dev.frontend/asset-path`, and the dev frontend
  serves its output directory as assets: `servable-build-descriptor` is the asset
  half of a build descriptor and `browser-build` (a *page*) keeps the `:browser`
  target and the script order. Without this the module compiles and is
  unreachable, which is the first thing that would have looked like a load
  failure.
* **Everything the runtime needs arrives as one EDN string.**
  `processorOptions.config` carries `{:runtime :abi :ir :target :precision
  :containment :script}` `pr-str`d, the same wire format the JVM and page already
  exchange; reading it in the scope is itself the proof that the scope has a
  reader, protocol dispatch, and persistent data. A kernel is the one thing that
  cannot travel as data: a JavaScript one is published on the scope's
  `globalThis` by a second `addModule` of a blob module — a worklet module cannot
  `import()` a blob URL, so this is never a dynamic import — and a Wasm one
  arrives as a `Uint8Array` in `processorOptions.kernelBytes`. Both are built by
  the *same* `js-kernel`/`wasm-kernel` constructors the page host uses.
* **The result is bit-identical.** One scripted pool of `browser-stereo-voice`
  voices (a note-on at frame 0, a note-off at 4096, 8192 frames in 128-frame
  blocks) rendered through the interpreter, JavaScript, and Wasm kernels *inside*
  the scope, and all three agreed with the JVM-side interpreter replay exactly
  (`worst-abs-diff` 0). The page-side timing was ~140 ms for 8192 frames with the
  interpreter — it interprets every sample — and ~4 ms with the JavaScript
  kernel, about 0.03 ms per 128-frame block.
* **No fallback is needed.** The plan's fallback (a minimal squint-compiled
  JavaScript pool runtime, differentially checked against `synth/pool.cljc`) is
  dropped: the pool itself runs in the scope, which is strictly better than a copy
  of it.

What the spike deliberately leaves open is the render loop's *event* rule: an
event is applied at the block boundary it falls in, and the differential's oracle
states the same rule on its side. Sample-accurate splitting within a block, the
full message API, lanes and shared regions, and tail-aware freeing are 5b's and
5c's. The runtime is `omkamra.dsp.worklet-adapters.pool-worklet`, the build is
`:omkamra.dsp.pool-worklet`, and the browser suite's "pool worklet" check is the
regression test.

## D124 — the pool worklet's API is its port, and sample accuracy is mono (5b)

Step 5b gives the runtime in the worklet the pool's own API, and one timing claim.

* **The API is the port.** `note-on`/`note-off`/`all-notes-off`, `set-parameter`
  (which is how a `:shared` parameter bound to a shared control reaches the
  pool-wide region, so there is no second `set-shared` verb), `set-lane` with a
  scope (`shared`/`voice`/`channel`), `stats`, `voice-snapshot`, `reset`,
  `destroy`, `status`, `connect`, and `report`/`position` in the other direction.
  Diagnostics travel as EDN text, because a structured clone of a ClojureScript
  map loses its keys and may refuse a keyword; anything a page can act on that the
  message cannot carry (`ex-data` on an error, the parameters an AudioParam can
  address and in what scope) travels with it.
* **A page learns the playhead from `position` and the queue's depth from
  `status`.** That second one is load-bearing for anything that renders offline:
  `status` answers with the number of events the scope has queued, so a page can
  *wait* for its timeline to be in the scope before the first block instead of
  hoping a delay was long enough (`T20`).
* **Sample-accurate events, mono.** A framed `note-on`/`note-off` splits the
  block at exactly its frame and renders sub-blocks into one preallocated scratch
  buffer, copied into the callback's own array at its offset, so nothing on the
  audio path allocates. A *planar* pool still applies its events at the block
  boundary: splitting a planar block needs one scratch per channel, which is 5c.
  The check states this by using a mono fixture for sample accuracy and a planar
  one for the boundary rule, rather than by loosening a tolerance.
* **Verified by differential, not by construction.** The check's oracle replays
  the same messages through the interpreter pool with the same split rule, at
  three partitions (32, 64, 128 frames) — the runtime's segmentation is logged
  (`processorOptions.debugSegments`) and was read back to confirm the splits are
  `[0 37] [37 91] … [4992 11] [5003 117]`, and the rendered samples agree exactly.
* **AudioWorklet parameters carry the description's defaults.** A per-artifact
  shim declares the artifact's controls as parameters (D66), and a runtime that
  reads them per block needs the *description's* `:parameters` defaults in the
  descriptors: an artifact's ABI has no defaults, so a shim built from the ABI
  alone starts every parameter at zero, and a pool runtime then writes that zero
  over a voice's real default. That was a live bug — it shifted a release by five
  frames, and only at the release, because `delay` and `dry` nearly cancel — and
  it is fixed in `hosts/browser.cljs`'s `parameter-descriptors`, which now takes
  defaults from the runtime configuration.
* **A render loop must always advance.** With the event rule relaxed by one
  comparison (`<=` to `<`), an event *at* the current frame yields a zero-length
  segment, and the loop spins forever: on a worklet's rendering thread that is a
  node that never returns, not a wrong sample — the check hung instead of failing
  (`R5`). `render-split!` now ends the block when a segment would not advance, and
  the same violation fails the check with a visible `[0 0]` segment in the log.
* **A run is bounded.** `harness/browser/run!` bounds the run itself
  (`:run-timeout`), not just readiness, because a check that never settles
  otherwise hangs the caller (`DSP-T1`).

What is left for 5c: splitting a *planar* block at an event's exact frame, one
preallocated scratch per channel, which is also where a lane's per-block region
and a split block have to be reconciled.

## D125 — a planar split needs one scratch plane per channel, and a lane curve belongs to its block (5c)

Step 5c extends sample-accurate event dispatch to any channel count, and settles
what a *block-relative* value means inside a fragment.

* **One preallocated scratch plane per channel.** `pool/render!` takes either
  shape -- a mono array or an array of planes -- so the split renders into
  processor-owned planes and copies each into the callback's own array at the
  fragment's offset. Nothing is allocated per sub-block, and no view is built: the
  `(= 1 channels)` condition is gone.
* **A lane curve belongs to the block it was published for.** The pool writes a
  lane region and keeps no copy of a shared or per-voice curve, because a
  real-time host writes the region directly (M4). So the pool cannot rebase a
  region and the *runtime* -- the only party holding the curve as a value -- does:
  every published curve is copied into a preallocated master, the pool is handed
  shifting views of a working copy while a block is split, and a curve a split
  consumed is put back at the start of the next block. That restores the pool's
  own promise ("one real per frame of the next block") for the next block, and it
  is paid for *only* when a split actually consumed something: a page that
  republishes its curve every block never pays at all.
* **A constant curve is flagged when it is published**, so a page that sets a lane
  once and leaves it is neither shifted nor restored: shifting a constant changes
  nothing.
* **The arrays are one `:lane-stride` slice long, not one block**, and the stride
  comes from the artifact rather than from `maxBlockFrames`. `write-region!` writes
  as much of a slice as it is handed, so a whole slice is what makes the region
  exactly the curve the page published -- tail included -- instead of leaving a
  previous curve's tail behind it. A curve shorter than the slice is zero-padded,
  because a value that was never published would be `undefined`, which is NaN in a
  float array.
* **A fixed lane budget, reported rather than silent.** Every array is
  preallocated for `lane-capacity` (16) distinct lanes, keyed by name, scope, and
  the voice or channel the scope names; a curve past the budget is refused with a
  message on the port and counted in `status`'s `droppedLanes`, because a runtime
  that quietly stops consuming a lane would look exactly like a page that never
  published one.
* **Verified differentially, and by a negative control.** The check renders the
  planar fixture twice for each of the JavaScript and Wasm kernels: with no lane,
  where the claim is 5b's mono one in two channels (the events land at their exact
  frames, and the output does not depend on the partition -- replayed at 32, 64,
  and 128 frames); and with a per-voice lane published once for the whole render,
  where the claim is that each fragment reads the curve where the previous one
  stopped. The lane arm compares against an interpreter replay of *that* rule and
  against one that restarts the curve at every fragment, and requires the two to
  differ -- so the check cannot pass on a runtime that ignored the lane. R5:
  withholding the shift makes the runtime equal the restarting replay *exactly*
  (`restart-diff` 0) and drift from the consuming one by 10.28; copying one plane
  into both channels fails the lane-free arm by 17.93, which is what shows the
  comparison reads every channel.
* **A replay's segmentation is invisible until a value is block-relative**
  (`src/omkamra/dsp/TRAPS.md` `DSP-T2`). The oracle had rendered event-to-event
  windows, which no
  lane-free check could tell from block-aligned ones -- the samples of a
  concatenation do not depend on how it is cut. A lane does: a window that crosses
  a block boundary reads a curve the runtime restarts, and the oracle threw
  `Index out of bounds` before the runtime was ever compared. The oracle now
  renders blocks and splits each at the events inside it.
* **A lane arm cannot claim partition independence**, and does not: a curve is
  written for a block, so a different partition is a different curve rather than a
  different rendering of the same one. The claim is made where it is true (the
  lane-free arm) instead of being weakened to fit.

H1's steps 5a-5c are complete with this. What the plan's acceptance list still
leaves *unchecked* -- implemented over the port, but never compared against the
pool in a browser -- is channel lanes, shared controls, `:activity`-driven
tail-aware freeing, per-slot reset, and the lifecycle messages a page can only send
while rendering: an offline render's message loop stops with it, so those need
`OfflineAudioContext.suspend` to be made deterministic.

## D126 — the harness has one comparator, and a difference is a place with a kind (P16)

Both worlds compared, and they compared *differently*. `conformance.clj` had the
leaf rule, the tolerance, and the recursive walk; the testbed had its own copy of
all three, and `conformance.clj` carried a comment admitting that the page's copy
was the live one — so a change to what the Wasm tolerance forgives could apply to
one side only, and neither side could say *where* two results differed.

`omkamra.dsp.harness.compare` is now that code, as `.cljc`, and both sides read it:
`conformance.clj` re-exports the four names it had (so the JVM suite's vocabulary
is unchanged, and the one call site whose arguments were the other way round is
fixed), and the testbed calls the functions directly. `harness.diff` — the exact
comparison of two compiled results (P13, `D79`) — became a facade over the same
namespace, so the emission and equivalence checks kept `first-difference` and
`text-difference` and lost their own copy of the bit-pattern rule.

Three things are settled by being written down once:

- **The leaf rule.** Numbers by bit pattern (`doubleToRawLongBits` on the JVM,
  `Object.is` in the page), which makes NaN equal to NaN, signed zero different
  from unsigned zero, and an integral float equal to the integer that looks like
  it. NaN is compared by *payload*, not canonicalized: two NaNs whose payloads
  differ arrive as `:kind :nan`, so the report says which question was asked.
- **The tolerance, and who may have it.** `:wasm` alone, bounded per precision, and
  only between finite values — an emulation that overflowed to an infinity is a
  difference, not a rounding.
- **A difference is `{:path .. :kind .. :actual .. :expected ..}`** and a report is
  `{:match? :count :differences :truncated? :first :max-abs-diff}`. The kinds are
  `:value`, `:signed-zero`, `:nan`, `:non-finite`, `:type`, `:length`, `:key`,
  `:set`, `:shape`, `:text`. A text difference puts its *line* in the path, so a
  difference inside a WebAssembly module is still a place.

The count and the maximum are taken over **every** difference while the kept list
is the first eight: a truncated list is a convenience, and a number read off one
would be a lie. Both halves are proven by R5 rather than asserted — withholding the
signed-zero comparison turns the reported kind into `:value`, and reading the
maximum off the kept list reports 1.0 where the answer is 100.0 — and the whole of
both suites runs green with the page's copy deleted, which is the only evidence
that the copy was equivalent that could have mattered.

## D127 — the vectors are a sweep, and they are cases (P16)

`catalog.cljc`'s cases reach 45 of the language's 47 operators once each, with
operands someone chose because they made a feature legible. That is the right
shape for a feature and the wrong shape for a language: `min` at `(1.0, 2.0)` says
nothing about `(NaN, -0.0)`, and nothing at all about a subnormal.

`omkamra.dsp.harness.vectors` is the other shape: one case per operator, swept
through a fifteen-value pool (both zeros, both infinities, a NaN, both ends of the
subnormal range, the smallest normal, the largest finite, `±0.5`, `±1`, `±2`), and
for an integer operator through fifteen integers that are exact as f32 *and* f64 so
the two precisions test the same integers. Three decisions are baked into the
shape:

- **A vector is a `:process` case, not a function case.** A Wasm module serves
  `:process` entries only — the capability check says so in as many words — and a
  vector that four targets cannot all run is not a vector, it is a target test.
- **The operands travel as values.** `sample` is the sweep, and a binary
  operator's right operand is a *lane*; both are in the conformance plan the page
  receives, so the page runs the operands the JVM chose rather than re-deriving
  them, and a vector is the same vector on every target by construction.
- **Frame `f` pairs `pool[f mod n]` with `pool[(quot f n) mod n]`.** `n²` frames
  therefore cover every ordered pair exactly once — 225 frames, inside one
  `:lane-stride` slice — so a binary operator's whole cross product is one process
  invocation, and the shorter blocks beside it are the partial and zero-length
  blocks the plan asks for.

The vectors are deliberately **not** in `catalog/all-cases`: the catalog's case
count is quoted in this project's documentation as what the four-target parity
table proves, and a systematic sweep is a different claim. They have their own
table, their own JVM test namespace, their own browser check ("operator vectors"),
and the same runners.

Where an operator is *emulated* by the Wasm backend rather than executed, the pool
is bounded to the emulation's domain (`emulated-pool`, `emulated-log-pool`),
because a differential there would be asserting something `D101` and `D129` say
the emulation never promised.

## D128 — the oracle is two programs, and they disagreed

The reference interpreter is the oracle for all five paths (`D2`/`D7`), and the
browser runs the *same* `.cljc` interpreter the JVM does. That is what makes a
differential between the JVM suite and the page check meaningful — and it is only
true if the interpreter itself answers identically in both worlds.

It did not. Its integer arithmetic was `unchecked-add-int`, `unchecked-subtract-int`
and `unchecked-multiply-int`, which wrap on the JVM and in ClojureScript are
`(+ x y)` and `(* x y)` with no wrapping at all. Two consequences, both invisible
until a vector multiplied two integers that matter:

- a product past 2^53 kept its high bits: `2147483647 * 2147483647` answered
  `4.6e18` in the page where the JVM answered `1`;
- `-1 * 0` was `-0.0` in the page where the JVM's int is `0`, which is how a
  *sign of zero* difference appeared in an integer case.

Fixed by wrapping in both worlds explicitly (`bit-or` on the ClojureScript side,
`Math.imul` for the product, which is the exact int32 multiply) with the platform
difference spelled out in the code. The JS *target* had the same bug in a different
place — `((a * b) | 0)` rounds the double product before taking its low 32 bits —
and now emits `Math.imul` too.

The lesson is not "test more". It is that a shared oracle has to be *checked* to be
shared, and only an input both worlds see can check it: the JVM suite could not see
this, and neither could the page, because each was comparing a target against its
own copy of the answer.

## D129 — what the vectors found in the Wasm emulations (P16)

The first honest run of the operator vectors failed 11 ways, every one of them a
Wasm emulation, and four turned out to be bugs rather than limits:

- **`i32.abs` does not exist.** Integer `abs` emitted `(i32.abs x)` — an
  instruction no engine has (WebAssembly's integer `min`/`max`/`abs`/`neg` were
  never in the MVP) — so the module failed to parse. It is now a `select` between
  the wrapped negation and the value, which is also the one expansion that is
  right at `INT_MIN`. Nothing had ever compiled integer `abs` for Wasm before.
- **`atan2`'s axis cases.** `atan2(±0, ±0)` was answered `±π/2` rather than `±0` or
  `±π`, and a NaN argument did not propagate, because the `x == 0` branch took a
  NaN through `copysign` as though it had a sign. Both are IEEE cases the host
  answers, so both are now the emulation's answers.
- **`pow`'s sign.** The odd-exponent sign was applied without asking whether the
  base was negative, so `0.5^1` was `-0.5`; the parity could not see a base of
  negative zero (`(-0)^-1` is `-inf`); and `pow(1, y)` followed the C rule that
  answers `1` for any `y`, where the oracle follows Java's `Math.pow` and answers
  `NaN` for a NaN exponent.

Two remain, and they are *limits* rather than bugs, so they are recorded rather
than fixed: the sin/cos family's range reduction is bounded by `D101` (a finite
argument past `1.0e19` is answered as a non-finite one, `NaN`), and `log`/`pow`
recover an exponent by shifting a bit pattern, which is only an exponent for a
normal number — `log(4.9e-324)` answers `-709.09` where the host answers `-744.44`.
The vectors say so in data (`emulated-pool`), and `tests/vectors.clj` asserts that
each substituted member is inside the bound it claims to be inside.

**Amended (`D130`):** the third one is fixed. The split normalizes a subnormal
before reading its exponent, the subnormals are back in the sweep, and the vectors
pass on them; the fix cost 2.2-3.2x until the body's duplicated subexpressions were
bound to locals, which is what `D130` is about.

## D130 — an emulated function binds what it reads more than once

`f64-log` was 1,414 WebAssembly instructions for about a hundred and fifty
instructions of work. Not a mistake in the arithmetic: a WAT body is a *tree*, and
the emitter writes each use of a value as its own copy of the expression. The
series reads `t2` eleven times and `t` twenty-three, so the emitted body re-derived
the bit split at every leaf — 141 `i64.reinterpret_f64`, 139
`f64.reinterpret_i64`, 23 `f64.div` for one division of source.

It was invisible until a change was added *inside* that split, and then it was
violent. Teaching the split to normalize a subnormal (the accuracy hole `D129`
recorded) is about five instructions of work; as emitted it added 1,622
instructions, because the new subexpression feeds 141 readers. Measured in
Chromium on one 128-frame f64 block, in a rig that assembles both arms with the
same WABT and runs them in the same page (`D116`), with a plain-vs-plain control
run to show the harness's own bias at 0.3%:

| kernel | before | with the fix alone | with the fix and locals |
|---|---|---|---|
| `log` | 0.00664 ms/block | 0.02117 ms (3.18x **slower**) | 0.00278 ms (2.39x faster) |
| `pow` | 0.02481 ms/block | 0.05350 ms (2.16x **slower**) | 0.01548 ms (1.60x faster) |

So the rule the emulated functions now follow, `f64-log` being the first: **a value
the body reads more than once is bound to a local**, which the function shape
already supported (`{:locals :statements :result}`, as `f64-atan-body` has since it
needed a running argument). `f64-log` is 181 instructions with both changes, its
values are bit-identical to the ones the old body computed wherever the old body
was right, and the browser's operator vectors — which sweep a subnormal through
`log` and `pow` again, now that the answer means something — pass on the way.

**The rest of the set followed.** Every emulated body was measured, and every one
whose emitted size was not what its arithmetic said was given the same treatment —
the shared sin/cos reduction (which answers with *both* results, so the emitter now
takes the caller's key out of `:results`), `exp`, and `atan`:

| function | expression form | with locals |
|---|---|---|
| `sin` / `cos` | 2,313 each | 186 each |
| `exp` | 358 | 100 |
| `log` | 1,414 | 181 |
| `atan` | 163 | 114 |
| a module using every emulated operator | 5,737 (78 KB of WAT) | 1,176 (17.5 KB) |

Measured in the same rig, one 128-frame f64 block, against a plain-vs-plain control
whose own bias was at most 1%:

| kernel | expression form | with locals | |
|---|---|---|---|
| `sin` | 0.01633 ms | 0.00305 ms | **5.4x faster** |
| `exp` | 0.00383 ms | 0.00178 ms | **2.2x faster** |
| `pow` | 0.02479 ms | 0.01202 ms | **2.1x faster** |

Bit-identical audio in every arm, and the browser's operator vectors — which sweep
`sin`, `cos`, `exp`, `log` and `pow` — pass on both. `sin` is per sample in every
sine oscillator, and `pow` is per sample in every voice that converts pitch to
frequency, so this is the audio path, not a microbenchmark curiosity.

## D131 — a refusal is a vector too, and the taxonomy is what makes it complete (P16)

The vectors sweep operators with values they must survive. The other half is the
inputs they must *not* survive, and they are the same kind of thing: a table in
`vectors.cljc`, read by both worlds, where each entry says how a stage is reached
(`:stage`), what it is handed (`:input`, as data — no Var, no function, so a page
can be handed the same definitions), what `:dsp/error` must come back, and the
keys of the error data that must have exactly these values.

Three decisions are in the shape:

- **The taxonomy closes the claim.** `error/kinds` is a closed set, so a table
  whose kinds are exactly that set is a *completeness* claim: every kind a caller
  can see is refused by something in it, and `tests/refusals.clj` fails naming the
  kind that is missing. It caught three: `:invalid-synth`, `:invalid-event` and
  `:invalid-matrix` were raised and tested only by message, never by kind.
- **A stage a world cannot reach is excluded by name, not by being
  unrepresentable.** `:backend-error` needs a backend replaced with a broken one;
  `:memory`'s refusal is the artifact's own bounds check. They carry
  `:worlds #{:jvm}`, and the page's check *reports* how many it did not run
  ("18 refusals … 2 are JVM-only") rather than passing quietly without them.
- **A refusal that is real and not on the envelope is pinned as such.** The two
  memory refusals refuse with real context — `{:buffer-id :input :index -1
  :length 3 :frame 0}`, and the layout invariants that throw a bare `ex-info` —
  and carry no `:dsp/error`, because the closed taxonomy has no member for "the
  caller asked for an access that does not exist". They are marked
  `:unclassified? true` and asserted *as they are*, so classifying one later is a
  visible edit to the table rather than a silent improvement. Whether the taxonomy
  should grow a kind for a runtime memory refusal is a decision this table now
  makes visible but does not take.

The table paid for itself on its first page run. `:refuse-link-duplicate-entry`
compares a supplied definition with the entry of the same name, and in the page it
failed *earlier* — with a type error — because the duplicate's body was `[1.0]`,
and in ClojureScript `1.0` and `1` are the same number: the definition meant two
things, and only the JVM's reader could tell them apart. This is D78's rule
arriving somewhere new: not a *source* string (`#dsp/float` was introduced for
those) and not a *value* in a plan (those travel from the JVM), but a definition
written in a shared `.cljc` table and compiled by both worlds. The table's
definitions now carry the tag, `vectors.cljc` requires `omkamra.dsp.readers` for
it, and `DSP-T4` records the trap.

## D132 — a suite is a partition of one page run, not a run of its own (P16)

`run-all!` is the release read: three target suites, each with its own verdict.
What a suite *is* turned out to have two parts, and the second one was not obvious.

**The membership is data, and the partition is read rather than asserted.** No
target owned a check before this: the page ran one flat list and the JVM suite ran
one flat list of namespaces. `omkamra.dsp.harness.suites` now holds each target's
checks as *needles*, the JVM suite's namespaces, the shared group, and the one
group no target owns — and `suites/coverage` reads a run against it, reporting a
check no group claims, a check two groups claim, and a needle that names nothing.
`run-all!` fails on either. That is the
`structural-forms` pattern from `D127` again: a partition that nothing checks is a
claim, and this one is checked against the page's real vocabulary both statically
(a recorded list in `tests/suites.clj`) and live (every gate run).

**The browser verdicts are partitions of one page run.** The plan says each suite
is its own nREPL entrypoint and that they share the comparison and vector modules;
it does not say they must each *run* the page. They should not: the shared checks
are 31 of a browser suite's 48 or 51 rows, so running each arm's own selection runs
100 rows to cover 69 checks and needs three browsers, for verdicts the one result
already contains. `run-all!` runs the JVM suite in a future and the page **once**,
then reads each arm's share out with `suites/arm-result` and makes the same verdict
`suites.browser/verdict` makes from a run of that arm alone. Measured: **80.2s**
against **146.4s** for the same three verdicts, with the JVM arm's 72s hidden under
the page's 75s. The narrowed entrypoints stay — `suite-entrypoints` — because
iterating on one target should not pay for the other's rows.

**A verdict has three arms, and the page's own failure belongs to none of them.**
The rows, the coverage reading, the budgets. A *run-level* failure — the page
reports its own trouble as a row named `"selection"` or `"browser suite"` — is in no
arm's rows, which is deliberate: three verdicts each claiming the same page failure
would be three reports of one thing, so `run-all!` reports it as `[:page …]` and
requires the page's own `:passed?`. A verdict is also not dragged down by a row
another arm owns: `:js` is the JavaScript target's answer, and an arm that failed
on Wasm rows would answer "is this target releasable?" with somebody else's answer.

**Budgets are wired as an arm, deliberately empty.** `budgets.edn` exists in the
plan's schema, the metric vocabulary is closed, and `check-budgets!` reads
pass/warn/fail per target separately from the semantic tests. No sensor is written
yet, and a configured budget whose sensor is missing **fails** rather than passes:
a budget nothing measures must not look like a budget that held. So every suite
reports "no budgets configured" today, which is a state that says itself rather
than an arm that quietly does nothing.

Two things the first live runs taught, both now traps. The needles have to be the
page's *selection* names, and the page's selection names are not the names its
checks *produce* — `"instance independence"` selects a check whose rows are
`"instance independence (js)"` and `"(wasm)"`; a needle written from the result
names is a needle that selects nothing, and the page said so (`DSP-T5`). And a
check that throws **aborts the whole page run**: the first `run-all!` produced 29
rows with a `[:page …]` failure, and what surfaced the missing 27 was the per-arm
stale-needle reading, not the row count (`DSP-T6`).

## D133 — one gate, and the halves (P16)

`run-everything` is gone, one turn after `D132` argued for keeping it. That
argument was about cost: `run-everything` was the cheap gate (78s) and `run-all!`
the expensive release read (146s), because each browser suite ran its own page.
`D132`'s partition removed the difference — one page run, three verdicts, 80s — and
with it the argument. Two calls that cost the same and differ only in the shape of
their report is a choice nobody should have to make, so there is one gate:

- **`run-all!` is the gate.** The JVM suite in a future, the page once, three target
  verdicts, `parity`, and the coverage reading. It gained what only
  `run-everything` had and a reader would miss: `:browser` is the whole page result
  (the arms are shares of it, so the result itself is what a later reading wants),
  and `:run-timeout` passes through to the page run.
- **The halves stay.** `run-jvm` and `run-browser` are how a half is run and read on
  its own, and `run-browser` is where `:only` narrowing belongs. That is the honest
  division: a narrowed page run has no whole partition to read, so narrowing is a
  half's business and never the gate's. `parity`, `test-namespaces` and
  `suite-entrypoints` are unchanged.

This revises `PLAN.md` §7, which listed `run-everything` among the compatibility
wrappers to keep. The plan was written before the partition made the two calls
equal in cost; keeping the name for the plan's sake would have been keeping a
duplicate to honour a sentence.

## D134 — a budget is measured or it fails, and the measurement is part of the budget (P16)

`PLAN.md` §7 wanted budgets separate from the semantic tests, with sensors, and
`D132` wired the arm but nothing behind it. Now the JVM's budgets are real: six of
them, each measured before its limit was written down.

**The limits are measured, and timing is a warning.** JVM kernel path: 3.2 bytes
allocated per rendered block (the meter's own slack), 0.0028 ms per 128-frame block,
353,000 blocks a second. Host pool shape: 8 voices sounding, 0 steals, 0 containment
resets. Allocation and the counters are `:fail`, timing is `:warn` — a latency
budget on a machine somebody else is also using measures the machine, and a gate
that goes red because the box was busy is a gate people learn to ignore.

**The first budget failed on its own sensor**, which is the decision worth
recording. `:allocation-bytes` read 38 bytes per block against a limit of 32, and
nothing was wrong: the allocation meter carries a fixed slack of about a dozen
kilobytes per measured region, so a *per-block* figure is that slack divided by the
block count — 38 bytes at 400 blocks, 3 at 4000. The fix was to measure more blocks,
not to relax the limit: a budget whose number is dominated by its instrument is
measuring the instrument. The count is now 4000 and the reason is in `bench.clj`, so
the next person to think 400 is enough reads why it is not.

**The static zero-allocation arm exists, and §7's pattern list was wrong.** The scan
of the emitted worklet JavaScript was asked for `.subarray`, closures, object/array
literals and dynamic calls; run against the real adapters, the closure and `apply`
arms fire immediately and *falsely* — Squint compiles a `let` or an `if` into an
immediately-invoked arrow function, so the render path is full of `(() => { … })()`,
and the adapters call `process_args.apply(kernel, process_args)` with an array they
reuse (`D103`) rather than building one. A regex cannot tell either from an
allocation, and a check that always fires is not a check. What is left is the set
with no false positive in emitted code — a view, a fresh object or array literal, a
spread, a bound function — which is a smaller claim than §7's list and an honest
one; the closure and dynamic-call claims belong to the runtime arm, which measures
the render path in its own isolate instead of guessing at its text. Both adapters
scan clean.

**Amended: a `:fail` budget must be a statement about the code, not about the
machine.** The first version of `:allocation-bytes` was measured once, raw, on this
machine — 3.2 bytes per block — and the number was the *instrument*, not the kernel:
the allocation meter reports in TLAB-sized jumps and TLAB size is JVM ergonomics
(it scales with CPU count), so a box with bigger TLABs reports a bigger number for
the same code and the limit could break elsewhere. The sensor now subtracts the same
loop calling a no-op process, in the same run (`fixtures/raw-process-noop`, the shape
`tests/jvm.clj` already used), takes the smallest of `sensor-rounds` measurements
(`D119`'s rule), and reports **0.0** — which is the true statement, and the one
`D117`-`D119` make: the host path allocates nothing of its own. The limit is 8 bytes
per block, the counter's granularity rather than a budget for waste. The rule that
follows is in `budgets.edn`'s header: a figure that moves when the hardware changes
is either a `:warn`, or it needs a baseline measured in the same run so the
instrument cancels. The three counters stay `:fail` because they are facts about the
schedule, and timing stays `:warn` because it is a fact about the machine.

**What is left of P16** (§7, and the plan's own acceptance criteria): the *runtime*
zero-allocation arm — a CDP session into the AudioWorkletGlobalScope's isolate, or
the documented main-thread fallback, with an `R5` negative control — and the
browser targets' sensors, which need the same CDP machinery (spel does expose
`new-cdp-session`/`cdp-send`, so this is engineering rather than discovery). The
testbed dedup is untouched: 25 `createObjectURL` sites in `testbed.cljs`, 4 in
`hosts/browser.cljs`, 5 `WebAssembly.instantiate` sites.

## D135 — measure the instrument before the subject, and give a zero-alloc check three ways to fail (P16)

`PLAN.md` §7's remaining items were the browser sensors, the runtime
worklet-isolate zero-allocation check, and the testbed dedup. The first two are in;
the third is not, and what it would take is at the end.

**Everything a page cannot see about itself is measured through CDP.** A page's own
JavaScript cannot read what it allocated: `performance.memory` is coarse,
window-only and needs a flag to be precise, and `measureUserAgentSpecificMemory`
needs a cross-origin-isolated page. So `harness.cdp` does it: force a collection,
read `Runtime.getHeapUsage`, run the work, read again. Three things had to be
measured before anything was built on it, and each changed the design:

- **the floor is the protocol, not the loop.** An empty page call allocates about
  130 KB by itself (the CDP round trip), so the browser sensors measure the *same
  loop with zero blocks* in the same run and subtract it — the no-op baseline rule
  from `D134`, applied to an instrument that has no no-op process to call;
- **a single round is worth nothing.** At this granularity one round reads hundreds
  of kilobytes above the floor with the page idle, and the smallest of three still
  wandered by tens of bytes per block. The budget sensors take three rounds and the
  adapter check takes five, and the counts are in the code with the measurements
  that chose them;
- **what the instrument can resolve is tens of bytes per block.** A single boxed
  number (16 bytes) is at the edge; a view, a closure or an array is an order of
  magnitude clear. That is the honest resolution, and it is why the runtime arm is
  a *second* half rather than a replacement for the static scan (`D134`), which is
  deterministic about exactly the small cases this cannot see.

**The worklet isolate is announced and not addressable — confirmed, not assumed.**
Chromium exposes an `AudioWorkletGlobalScope` over CDP: with `Target.setAutoAttach`
and `:flatten true`, each installed adapter announces itself as a
`Target.attachedToTarget` whose `targetInfo.type` is `"worklet"`, with a child
`sessionId`. It is *not* in `Target.getTargets`, so that announcement is the only way
to learn it exists. Playwright's `CDPSession` — all spel exposes — sends with the
session's own id and takes no `sessionId`, so a flattened child session cannot be
addressed through it; the legacy `Target.sendMessageToTarget` bridge is accepted
(`{}`, no error) and never answers. Both facts are recorded in `harness.cdp` and
*re-measured every run*: the check keeps a real `AudioWorklet` alive, attaches, and
reports `1 AudioWorklet target(s) were announced and not addressable`. §7's hedge
therefore applies, and the runtime arm takes the form §7 permits — the adapter's own
`process()`, on the page's main thread, through the same served module, the same
generated shim and the same processor options a worklet is installed from. The four
globals the adapter reads from its scope (`AudioWorkletProcessor` with a `port`,
`sampleRate`, `currentFrame`, `registerProcessor`) are defined for the duration and
put back afterwards, which is the whole of the fidelity gap and is in the code's
docstring.

**A zero-allocation check needs three ways to fail, and each was a bug first.** The
first version of the control allocated one typed array per block and measured 0.0096
bytes per block: V8 had removed an allocation whose result nothing read. The second
version *kept* it, but the same escape analysis can delete the whole measured loop —
whose output nothing read either — and a check that cannot tell a deleted loop from a
clean one reports a comfortable zero either way. So the arm now reports: the
adapter's bytes per block (floor subtracted, smallest of five rounds); the *control*'s
bytes per block for the same loop with one retained allocation per block; and the
first output sample after the run, which says the loop ran at all — a page call that
fails arrives as a CDP anomaly rather than an exception (`T28`), which is what made
the missing sample worth checking. All three can fail the check, and one of them
did during development: the wasm figure (9.5 bytes per block) crossed an absolute
8-byte limit that the JavaScript one (4.6) did not.

**Which is why the bound is a fraction of the control, not an absolute number.** The
adapter's figure is the instrument's residual — 0 to 9.5 bytes per block across runs,
against a control of 136 to 166 — so an absolute limit in that range would fail on
drift. `adapter-allocation-fraction` is 0.1, which is 14 to 17 bytes: a boxed
number's worth, well above the worst ratio a clean adapter has measured (0.062) and
far below a view or a closure per block. An R5 with the fraction tightened at runtime
(0.001) fails on all four paths, naming each figure and its ratio.

**One more instrument bug, in the budget schema: throughput is a floor.** The first
version wrote `:throughput-per-second` as a ceiling, so every run that *passed*
reported a warning — `353,000 > 20,000` — which is worse than no budget: it teaches
the reader that the light is always on. A spec now carries `:compare` (`:at-most`,
the default, or `:at-least`), the JVM arm went from "5 met, 1 warned" to "6 met", and
a direction nothing understands is `:malformed` like any other bad entry.

**The measurements.** JVM kernel path 0.0 bytes per block (over a no-op process),
0.0028 ms, 353,000 blocks/s; pool shape 8 voices sounding, 0 steals, 0 containment
resets. JavaScript 0.12 bytes per block, 0.000035 ms, 28.6 M blocks/s. Wasm 0.15
bytes per block, 0.00006 ms, 16.7 M blocks/s. Adapter render paths: 4.6 and 4.3 bytes
per block on JavaScript, 9.5 on Wasm, against a control of 136-166. The browser
timings are `:warn` and the floors, counters, allocations and the zero-alloc arm are
`:fail`, under the rule `D134` states: a `:fail` budget is about the code, and
everything that moves with the hardware is a warning or is calibrated in the same run.

**Still open: the testbed dedup.** Measured now: **29** `createObjectURL` sites in
`testbed.cljs` and **2** in `hosts/browser.cljs`, **27** blob constructions, **6**
`WebAssembly.instantiate` calls and **20** `WebAssembly.Module` constructions,
against §7's "~12 duplicated blob-URL and compile-and-instantiate wrappers". The
count grew rather than shrank — this round added the adapter harness's own import
paths — and the dominant shape is one helper's worth of it: *create a blob URL,
dynamically import it, revoke it in a `finally`*, around twenty times. It is
mechanical and it is not done, and doing it properly means one session with the gate
between each batch, not a tail-end sweep. The honest statement is that P16's
accepted criteria are met and its hygiene item is not.

## D136 — one owner for a blob URL, and one for WABT: P16's testbed dedup

`PLAN.md` §7's last item was the harness dedup: "~12 duplicated JS blob-URL
import/revoke and Wasm compile-and-instantiate wrappers". Measured before touching
it, the count was 29 `createObjectURL` sites in `harness/testbed.cljs` plus 2 in
`hosts/browser.cljs`, 27 blob constructions, 6 `WebAssembly.instantiate` calls, 20
`WebAssembly.Module` constructions — and a page-local `compile-wasm` that was a
character-for-character copy of the host's `assemble-wasm!`, which also meant the
page loaded and used its **own WABT runtime**.

**The blob URL has one lifetime rule, so it has one owner.** `hosts/browser.cljs` —
the namespace that already owned the world's kernel assembly — now carries the
loaders: `module-url` (the one place a blob URL is created), `import-module!`,
`import-modules!`, and the pre-existing `add-module-text!` for `AudioWorklet`. The
page's 29 sites became calls into them, its private `dynamic-import` and
`compile-wasm` are gone, and WABT is loaded once per page instead of twice. The page
went from 5,341 to 5,204 lines; the blob-URL machinery in it went from 29 sites to
none.

**The rule the two importers encode is about *when* a URL may die.** A module is
evaluated when it is imported, and revoking a blob URL afterwards does not unload
it, so `import-module!` revokes as soon as its own import settles. That is wrong for
a *set*: a fused module is evaluated over its base (it subclasses the class the base
published on `globalThis`), so `import-modules!` revokes every URL only after *all*
the imports have settled — `(map import-module! sources)` would take the base's URL
away from the module still being built on it. And one site cannot use it at all:
`adapter-load!`, where the shim's `class extends __omkamraBase` runs at
module-evaluation time, so the base must be evaluated *first* — two `import-module!`
calls in sequence, with a comment saying why, rather than one batch that would work
by accident of timing.

**The Wasm half divides, and only one half was duplication.** The assembler was: one
`assemble-wasm!` in the host, and the page calls it. What is left —
`WebAssembly.instantiate` at 6 sites and `WebAssembly.Module.` at 20 — is the
standard API called with site-specific glue (each site does something different with
`result.instance` or takes the exports of a fresh instance), and wrapping a
one-argument constructor in a helper named after itself would add indirection and
remove nothing. §7's phrase covered both because both looked duplicated from a text
count; the text count was right for the blob URL and wrong for the constructor call.
The `compile-and-instantiate` wrapper the plan asked for is the part that was
actually a wrapper, and it is now single-homed. The static scan's pattern list
(`D134`) was corrected the same way, by measurement rather than by intention.

**A dedup that nothing checks comes undone.** `tests/harness.clj` gained
`the-browser-world-owns-its-blob-urls`: it reads both sources and counts the sites
per file — creations, revocations, blobs, `import()` calls — so the page must have
none of each and the host exactly one creation. Its `R5` is
`a-blob-url-site-is-counted-wherever-it-appears`, which runs the counter over the
four-step shape the page used to repeat and reads 1/1/1/1, because a check that can
only be green by finding nothing has to prove it would find something. With the
check in place the number is settable once and stays set: the 30th copy is a red
test, not a code review.

**Verified at three levels, not one.** The source scan (the new test), the gate
(JVM 382/3,377/0/0 with 6 budgets, page 69/69, js 48/48, wasm 51/51, shared 1/1,
parity 341 with no gaps, coverage 69 checks 0 unowned, zero-alloc `:passed? true`,
85.8s), and — because a green page cannot tell a dedup from a no-op — the *served*
bundle: `curl` the page's module and the only `createObjectURL` in it is ours
(`module_url`); the other two are Closure's `goog.fs.url`. The `ana` cache file
still showing the pre-dedup text is what prompted that check, and the answer is
`T30`.

**One process note, because it nearly cost the whole change.** The migration was a
text rewrite of a 5,000-line file, and the first attempt's script kept the head of
each site and skipped straight to the `.finally` — dropping the four to thirty lines
between them. `clj-kondo --lint` refused the edit at the bracket level, which is why
the tool call rejected it rather than writing it; every later batch did the same,
and the file was restored from the index once (`git checkout -- <file>`) rather than
patched forward. The lesson is narrow and worth keeping: for a mechanical rewrite,
let the linter's reader check stand between the script and the file, and never
"fix forward" from a partial rewrite.

## D137 — H1's last acceptance items, and where the adapter's port handler lives (C6/C1)

The handoff named six things the H1 acceptance list had *implemented over the port
but never compared against the pool in a browser*: channel lanes, shared controls,
`:activity` tail-aware freeing, per-slot reset, `voice-snapshot`, and
`reset`/`destroy`. They are now two differential checks, and the checks forced one
small code change.

**The pool delivers a curve in three scopes, so the oracle dispatches on scope.**
`pool-worklet-oracle` already modelled one per-voice lane with a fragment's slice;
its lane replay now switches on `:scope` — `pool/set-lane!` for a shared curve,
`pool/set-channel-lane!` for a per-channel one, `pool/set-voice-lane!` otherwise —
because the runtime's `publish-curve!` does the same and a replay that always
wrote per-voice would have proved nothing about the other two. The new fixture
(`worklet-controls-description`) declares all three at once (a lane-only
per-voice control, a lane-only shared control, the per-channel `bend` lane) plus a
plain shared control, and publishes its own `:activity`, so one render carries
every scope *and* the freeing readback. The check, `pool worklet regions`,
publishes a curve in each scope once and renders a timeline that steals and
releases; the interpreter's replay of the same messages is the differential, the
report's counters and final voice count are compared, and the runtime's owned
curves are checked to be exactly one per scope by name. Per-slot reset rides the
same differential: the timeline's third note-on steals, and a slot the kernel
failed to reset renders a different block.

**A message the scope cannot be asked for after the render is asked for during
it.** An offline render's message loop stops with the render, so `voice-snapshot`,
`stats`, `reset`, and `destroy` cannot be read afterwards. `OfflineAudioContext.
suspend(frame / sampleRate)` stops the render at an exact frame while the scope
still answers, so the check posts each message at the suspend and waits for its
reply before resuming — the same barrier idea as the transport check, at a chosen
frame. `pool worklet lifecycle` proves `reset` empties the pool (the second
snapshot is empty) and that the frames after it are silence, and that `destroy` is
acknowledged. The suspend time is in seconds, not frames, which is a
`WebAudio`/`TRAPS` fact rather than a decision.

**Bug 3's `status` fix was unreachable, so the handler moved.** `worklet_adapters/
js.cljs` answered `status` with `error`/`pending`/`ready` by the actual state —
correct — but the handler that answers it was installed at the *end* of `set-up!`,
after every `required` that can throw. A node whose options are bad therefore had
no handler at all, and the honesty fix could never be observed. The handler is now
a function (`handle-message!`) installed at the *top* of `set-up!`, so a
constructor that fails still answers a `status` with `error`. That is what makes
`JavaScript worklet status and reset` a check on the fix rather than on the
constructor's unsolicited error message: it waits for the constructor's own error
first and *then* asks, so a handler that answered `ready` unconditionally fails.
The second half of the same check drives an event-set control (0.25) and resets:
the block after must read the `AudioParam` (1.0) again, so a reset that did not
clear the latched event set fails.

**R5, one probe per check.** `Wasm bus kernel initial state` (bug 2) goes red when
`wasm-bus-kernel`'s `create-bus` drops `(when reset (reset))` — reported as the
interpreter's 1.25 against the kernel's 1.0. `JavaScript worklet status and
reset` goes red both when the status handler is made unconditional (`"ready"`) and
when the reset handler stops clearing `event-set` (0.25 where 1.0 is expected).
`pool worklet regions` goes red when `publish-curve!` writes a channel curve
per-voice (the pool refuses it), and `pool worklet lifecycle` goes red when the
`reset` message stops calling `pool/reset-pool!` (two voices are still found).
Each probe was applied alone, observed, and reverted before the next.

**Where the gate stood when this landed:** JVM 382 tests / 3,377 assertions / 0
failures / 0 errors with 6 budgets, page 73/73 checks (was 69; +4), js verdict
51/51, wasm 54/54, shared 1/1, parity 341 cases 0 gaps, coverage 73 checks,
0 unowned; 88s.

## D138 — the pool worklet's diagnostics are opt-in, and its handler before its options (follow-up §1)

The post-implementation audit ([`FOLLOWUP.md`](FOLLOWUP.md) §1) found the pool
runtime allocating on its audio path and its failure paths unreachable. Three of
the fixes are small enough to be code, but two are choices worth naming.

**A report is a diagnostic, so it is off until asked for.** `count-block!` called
`report!` every 32 blocks *inside* `process()`, which built a JS object, a stats
map, a `voice-snapshot` and a `postMessage` — the opposite of the H1 acceptance's
"zero steady-state allocations". The counters stay primitive and in place; the
periodic report is now behind `debugReports`, exactly as the block segmentation is
behind `debugSegments`. The checks that read counters opt in
(`pool-worklet-render!`), and `pool worklet connect` renders a default node for 34
blocks and asserts it posted none. The on-demand `report`/`stats`/`voice-snapshot`
messages are unchanged, so a page can still read everything at a suspend frame
(`T31`).

**The handler is installed before the options are parsed, in both runtimes.**
`D137` moved the per-voice JavaScript adapter's port handler to the top of
`set-up!`; the pool worklet needed the same, because its status branch was
otherwise dead code after a constructor throw. The Wasm adapter already installed
its handler first (it was written that way) but never *set* `error` on an async
validation failure — so it is rewritten around a top-level `set-up!` that
validates before instantiating, sets `error` on every failure path, and answers
`status` from the actual state. One consequence is worth stating: a pool node
whose constructor threw answers `error`, but `process()` still returns `false`
on the next call, so the node stops — the report is real, not a polite lie.

**Everything this section changed has a failing probe.** `R5` results are in the
diary entry above; the two JVM additions are `omkamra.dsp.tests.optimize`'s
short-circuit tests. §1.9 (`(:case c)` vs `(:id c)`) is recorded there as a false
positive: `selected-result?` reads the `{:case …}` maps the matrix builds.

## D139 — the pool's steady state is total, and `:strict?` is the opt-in that is not (Locked Decision #6)

Locked Decision #6 asked for a genuinely non-throwing `synth/pool.cljc`. It is now
implemented as written — with one addition: a `:strict?` host policy that restores
the structured throw, so both contracts exist rather than one replacing the other.
`CURRENT_STATUS.md` §4 had recorded the old namespace docstring's "Total audio
path" as a false claim; that claim is now true.

**What is total.** `note-on!`, `note-off!`, `all-notes-off!`, `render!`,
`read-controls!`, and the per-voice setters (`set-voice-controls!`, `set-detune!`,
`set-pan!`, `set-voice-parameter!`, `set-voice-lane!`) do not throw in steady
state. Misuse is recorded in three new preallocated counters:

- a call on a `destroy-pool!`'d pool → `:closed-calls`; `note-on!` returns `-1`,
  the note calls return `0`, `render!`/`reset-pool!` return `nil`;
- a voice index that does not exist → `:invalid-indices`, a no-op;
- a `render!` block longer than `max-block-frames` (or negative) →
  `:clamped-blocks`, clamped to the maximum (or `0`) rather than overrunning a
  scratch buffer.

`pool-stats` and `voice-snapshot` now read a destroyed pool rather than refusing,
which is what makes the closed-pool counters observable at all. Everything that
stays a throw by default is *setup or naming*: the constructors, an unmapped
control or lane name, a lane written in the wrong scope, and a bad channel.

**What `:strict?` restores.** A `:strict? true` key on the runtime config makes
each of the three cases throw the same structured `:dsp/error` it used to, *after*
the counter is bumped — so a strict pool still reports through `pool-stats`, and a
host that wants loud misuse can have it. It is a host policy on the config map,
not a description field: `synth/runtime-config` still whitelists definition
properties, and strict is not one. The two contracts are tested side by side
(`omkamra.dsp.tests.synth`'s `a-strict-pool-keeps-the-throwing-contract`), and the
non-throwing assertions replaced the six `thrown?` ones the old contract had.

**The event queue needed no change.** The follow-up's `event.cljc` note was
conditional on "frame/sequence totals" exceeding 2³¹. Its five `Int32Array`
counters are *event* counts and depths (accepted, dropped, rejected, dispatched,
high-water); an event's absolute frame lives in the event map and is already a
64-bit value by design (`omkamra.dsp.event`'s header). The condition does not
hold, so the queue's counters stay 32-bit.

**`R5`.** The strict contract goes red with the three `(when (.-strict? pool) …)`
throws removed (three `a-strict-pool-keeps-the-throwing-contract` failures), and
the counter contract goes red with `ensure-index!`'s `stat-add!` commented out
(four `:invalid-indices` failures). Both probes were applied alone and reverted.

## D140 — the worklet-adapter symmetry carve-out (follow-up 2.2)

Implemented, with the plan's intent and the standalone-module constraint both
respected:

- A description's declared `:min`/`:max` now reach the shim's
  `parameterDescriptors` as `minValue`/`maxValue`, and a declared `:default`
  overrides the artifact's in both the descriptors and `control-arrays`, so the
  adapter's initial control values agree with the AudioParam's.
- `:parameter-defaults` is threaded through `install-worklet!` (both targets).
- The dead `:abi` map in `targets/wasm/lower` is removed; the ABI is
  `compile-artifact`'s alone.
- The pool runtime's **multiplexed message API** is the API: `set-lane` carries
  `:scope`/`:index`/`:channel`, and `set-parameter` carries the scalar. The five
  named messages in `PLAN.md` §5 (`set-control`, `set-voice-controls`,
  `set-voice-lane`, `set-channel-lane`, `set-shared`) are those two operations
  spelled per scope; adding aliases would be a second contract to keep in step
  with the first.
- A lane published past `lane-capacity` is counted in `status`'s `droppedLanes`
  rather than posted: a `postMessage` there allocates on the audio thread.
- The JavaScript adapter answers `init` (re-run the kernel's initializer) and
  `destroy` (drop the kernel's state, silence, report `destroyed`), matching the
  Wasm adapter's `init` and the pool runtime's `destroy`.
- The adapter checks drive `:parameterData` from the artifact's ABI rather than
  a written-in `{:coefficient 0.5}`.

Deferred, each with the constraint named:

- `worklet_adapters/common.cljs`: `harness/worklet.clj`'s `standalone-source`
  compiles one file with Squint `:elide-imports`, so a shared namespace needs a
  bundling step on the path whose zero-import guarantee the worklets rest on; the
  duplicated code (`required`, control-offset, option parsing) is small.
- Wasm `"destroy"`/`"connect"` and an event queue: a feature with no caller.
- Adapter drop-oldest overflow and a counter: a behaviour change with no caller
  that needs it.
- Extra `processor-options` keys (`:lanes`/`:shared`/`:special-slots`/
  `:call-partitions`/`:required-bytes`/`:exports`): speculative until an adapter
  reads them.

`R5`: the descriptor range goes red without the `minValue`/`maxValue` clauses
(the lifecycle check fails on the AudioParam minimum); the lifecycle goes red
with the `init`/`destroy` branches disabled (`no init reply`); the lane budget
goes red with the `post!` restored (the error arrives).

## D141 — instrument bus containment, and the reference-synth seed (follow-up 2.3)

**Implemented:** the post-mix chain is contained under the *same* `:containment`
policy as the voice pool. `program/render!` calls `contain-bus!` after each
channel's bus: `:sanitize` contains each sample, `:reset` detects a non-finite
block, silences it, and re-seeds the bus instance, and `:off` skips the scan.
`mixing/contain-channel!` and `mixing/silence-channel!` are the portable helpers
(the chain owns feedback state the pool has no view of, so a runaway block is
zeroed and re-seeded rather than a "voice" being reset).

**The reference-synth per-voice `:seed` is deferred.** The only implementation
makes the noise seed a control bound to a per-voice parameter, taking the
reference voice from 29 to 30 controls. Measured, that crosses a JIT threshold
and *doubles* the pool read/publish allocation inside `instrument-step`
(`apply-modulation!`: 49.1 → 97.1 bytes/step, with the matrix's own contribution
unchanged at < 8 bytes over an empty matrix). That contradicts `PLAN.md` §8's
signed-off 48 B/step figure, and an example's noise decorrelation is not worth
perturbing a signed-off metric. Revisit if the pool ever grows a per-voice seed
of its own, which would not add a control to the voice.

Other deferrals, with the constraint named: `demo_synth.clj`'s legacy modulation
loop (an example, not library code); `schedule.cljc`'s `assoc`/per-segment
allocations (`sequencer/render!` bypasses it, off the audio path);
`:dsp/error` keys on direct runtime/backend throws (`:dsp/error` is scoped to
compile-time errors); `dedup-declarations` (identical initializers, not identical
inlined callee bodies — the boundary is now documented in the function's
docstring).

`R5`: with `contain-bus!` made a no-op, the new test's `:sanitize` and `:reset`
assertions fail (2 failures).

## D142 — cleanup: equivalence dedup, `region-offset` reuse, native JS, multi-channel split (follow-up 2.4)

Implemented:

- `equivalence.cljs`: `comparison-result`, `comparison-failure`, and
  `descriptor-and-ir-differences` factor the three `compare-*` cases, and the
  dead `::skipped` branch — with its "the page has not been given those
  definitions" claim, which P13d's registry made false — is gone.
- `kernels/regions/region-offset` takes an `owner` and a `kind` label, so the
  four kernels (jvm, interpreter, js, wasm) share one lookup and refusal; the
  voice kernels' duplicated `get` + throw is gone, and both the bus's and the
  voice's wording are preserved.
- The opt-in `:float->int :native` conversion is executed on the JavaScript host
  by a new page check. The item's **Wasm half is inapplicable as stated**: the
  Wasm target serves only `:process` entries (D29), so a function-entry
  execution check cannot exist; a process-shaped case would be a new case rather
  than a check. The JVM test still pins the contract.
- `worklet_adapters/js.cljs`'s split path stages *every* channel rather than only
  a mono one, so a stereo node applies its events at their exact frames instead
  of a block late.

Deferred, with the constraint named: splitting `testbed.cljs` (large, mechanical,
high-conflict — accepted debt); unifying the 8 kernel-constructor `precision`
signatures (cross-cutting for uniformity alone); the 4 sensorless budgets
(`:drop-count`, `:max-frames`, `:max-events-per-block`, `:max-loop-iterations` —
wire them when a budget needs one).

`R5`: the native check fails with the JavaScript `:native` emission changed to
`Math.floor` (the f64 arm); the stereo check fails with the mono-only split guard
restored (`left 0/0, right 0/0`).

## D143 — the §8 sign-offs and the amended criterion #4

The user signed off `PLAN.md` §8 Completion Criterion #8 **as it stands** (the
measured residuals from D117–D119: `apply-modulation!` 48 B/step, all of it the
pool's `read-controls!`; `sequencer/render!` 325 B/eventless block against a
512-byte bound; the per-segment claim by mechanism), and Criterion #4
**amended**: the adapters are self-contained with no *new* duplication and a
symmetric lifecycle on the JavaScript side, while `worklet_adapters/common.cljs`
and the Wasm `"destroy"`/`"connect"`/event queue stay deferred (D140). #4's
"share a symmetric lifecycle protocol" is satisfied in intent — one adapter
family, no new copies — rather than by a shared file.

The follow-up's Section 2 is therefore settled: D139/D140/D141/D142 are the
"implement or defer" record, and this entry is the sign-off record.

## D144 — the FOLLOWUP2 polish, and the decisions it left open

The second audit's items ([`FOLLOWUP2.md`](FOLLOWUP2.md)) are fixed. The
decisions that were not purely mechanical:

**A destroyed pool worklet says so, and every pool-reaching message is a no-op
after it (1.1).** `"destroy"` now clears `ready`, sets `destroyed`, and drops the
event state; `"status"` reports `destroyed` *before* `ready`, so a node that
ended is not confused with one that never finished constructing. Every handler
that would dereference the pool (`set-lane`, `set-parameter`, `stats`,
`voice-snapshot`, `report`, `reset`, and unframed/framed notes) is guarded on
`(some? this.pool)`, so a page that sends one after `destroy` gets a no-op rather
than a `TypeError` on the audio thread. The `parameter-report` typo is fixed (the
slot is bound before `pr-str`, so an undeclared parameter reports `:unknown`
rather than the string `"nil"`), and `remember-lane!` tolerates a nil `:values`.

**`"reset"` restores lanes before it clears the flags (1.2).** The handler calls
`restore-lanes!` -- which republishes each consumed slot's *master* before it
clears `lane-consumed`/`lane-shifted` -- instead of zeroing the flags itself. A
curve a split consumed just before the reset is therefore restored rather than
silently skipped on the next block.

**The compiled bundle's containment is the default (1.3).** `instrument-pool`
reads `:containment` from its options, then the bundle, then `:reset`; the voice
kernel's default does the same. `hosts/browser/instrument-pool!` also accepts an
options map now. A browser host, which passed no options, therefore honours what
the bundle was compiled with instead of always defaulting to `:reset`.

**The JavaScript adapter's edges (1.4).** `init`/`reset` are no-ops once the
kernel is gone; `destroy` drops the event latch and set as well. A disconnected
input (`inputs[0] = []`) and a callback that hands fewer planes than the kernel
asks for are no longer reasons to silence the block: the missing scratch input
planes are zeroed once and the kernel still runs, so effect tails drain and
events still apply. The split path branches on the *kernel's* channel width, not
the clamped output count, so a multi-channel kernel given a one-channel callback
receives a plane per channel; and it refuses to split a callback longer than its
`maxBlockFrames`-long scratch, falling back to the whole-block path (which writes
the callback's own arrays).

**The Wasm adapter's input width (1.5).** `required-bytes` sizes the input region
by `input-channels`, not `channels`, and adds nothing for a generator. Its
`reset`/`init` **decision**: before the module is usable they are ignored, not
refused -- a node still instantiating has no state to reset, `status` is the
message that answers readiness, and this matches the JavaScript adapter's
post-`destroy` no-op.

**Polish.** The `set-voice-controls!` and `note-on!` docstrings state the
counting/`:strict?` contract; the clamp test asserts the frames past the maximum
are left untouched.

`R5`: the lifecycle check fails when `destroyed` is not set (status `pending`);
the lifecycle's new post-destroy no-op check fails when `init` answers after
destroy; the bundle-default assertion fails when the bus default ignores the
bundle. The 1.2 lane-restore order, the 1.4 missing-input zeroing, and the 1.5
memory sizing are corrected by inspection against the audit and exercised by the
existing pool/planar/stereo checks, which remain green.
