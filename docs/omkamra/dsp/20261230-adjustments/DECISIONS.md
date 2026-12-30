# Decisions — omkamra.dsp Adjustments (2026-12-30)

This file records the design decisions that shape the implementation of the milestones in [`PLAN.md`](PLAN.md).

## Rules

- Deliberately separate from [`PHASES.md`](PHASES.md) (ordered work) and [`DIARY.md`](DIARY.md) (append-only progress log):
  - A **phase** is finished and then never changes.
  - A **decision** stays in force and is referenced by several phases until it is explicitly superseded.
  - `DIARY.md` records *that* a decision was resolved, not the decision itself.
- Decisions are never deleted. When a decision changes, mark the old one `superseded by Dn` and add a new decision entry.
- Numbering continues the project's one sequence (`D1`–`D96` in `20261023-mvp`, `D97`–`D144` in `20261227-completion`).

## D145 — `dsp/def` refuses through the canonical envelope

The macro check runs **before** the name/source `assoc`, and both the JVM macro
and the SCI bootstrap refuse through `omkamra.dsp.error/fail` with
`:invalid-definition` (context `:dsp/definition`, `:definition`, `:dsp/source`).
`omkamra.dsp.error` is required unconditionally in `dsp.cljc` so the
ClojureScript expansion names a namespace the browser compiler can resolve; the
otherwise "unused" require is a clj-kondo false positive and carries a scoped
ignore explaining why. A bad `dsp/def` value is therefore `:invalid-definition`
in static ClojureScript, the JVM macro, and SCI alike, never a bare host cast
error and never a `:sci-error`.

## D146 — `:invalid-definition` vs `:invalid-ir` in the IR layer

The rule: a malformed *author* input is `:invalid-definition` (`lowering/fail`);
a violated invariant of *lowered* IR is `:invalid-ir` (`lowering/invalid-ir`,
and the policy checks). The unlinked-call invariant in `ir/inline.cljc` moved to
the latter. Both sides document the rule, and `harness/vectors.cljc` still
exercises every kind in `error/kinds`.

## D147 — `ControlSource` is closed, with no tombstone keys

How a control is bound is a compile-time decision (`:control-bindings`), so
`:lane`, `:has-lane`, and `:shared` are no longer accepted "to give a better
message": the map is closed and Malli refuses them as an invalid shape. One
refusal path instead of two, and the schema no longer carries keys nothing reads.

## D148 — `ir/inline.cljc` keeps its own rename counter

The stateful-module rename is `inl__<n>__<local>` from a private deterministic
atom, not `names/fresh`: the counter numbers expansions in call-site evaluation
order, `names/fresh` formats only `<prefix><n>`, and `prepare-for-target` runs
after lowering. Replacing it would churn the canonical IR snapshots both worlds
compare for no determinism gain. `lowering/lower-process` wraps *both* arities in
`names/with-fresh-names` so the two entry arities agree.

## D149 — `instrument/program.cljc` is world-independent

The portable program namespace builds no kernels; `instrument-pool` requires an
explicit `:kernel` and (for a chain) `:bus-kernel`. The JVM host's
`omkamra.dsp.hosts.jvm/instrument-pool` builds them with `voice-kernel`/
`bus-kernel`, mirroring the browser's `instrument-pool!`. That breaks the
`instrument.program` ↔ `hosts.jvm` require cycle, lets `compile-instrument` be a
static require, and keeps the portable namespace from ever naming a world.

## D150 — the offline bounce and the synchronous browser runner

`omkamra.dsp.offline` is the one block/tail/output contract for every target, so
an Audacity-style render is one call: `bounce-process!` over a `dsp/process!`
holder and `bounce-target!` over a `RenderTarget` or `Sequencer`. The browser's
JS/Wasm targets are driven by `omkamra.dsp.hosts.browser/process-runner`, which
wraps an **already-loaded** `createKernel` factory or `WebAssembly.Module` in the
`instance.cljc` artifact contract — loading and assembly stay asynchronous and
outside; a block is synchronous, so no `OfflineAudioContext` is involved. The
runner validates precision, generator/effect shape, control arity, negative
frames, and the Wasm frame capacity; a Wasm instance is seeded on creation
because its linear memory starts zeroed. Invalid bounce options are refused with
plain `ex-info`, deliberately unclassified: the `:dsp/error` taxonomy is closed
and no existing kind describes a batch-render option.

## D151 — a block-mode body owns `:output`; its value is not stored

The frame-mode output sugar stores a body's own value at the **current** frame: a
scalar becomes one sample on channel 0, a record one lane per channel (F2,
N6/R7d). A block-mode body (Ext 4) has no current frame — it runs once per
`process()` call, owns `:output`, and writes the frames it is responsible for —
so `lower-process` no longer emits the sugar for one.

It did, and the index was `frame-index-node`, which for a block body is the
body's *own* mutable `frame` local: the store landed wherever the body had left
that cursor rather than at any defined frame. A body whose loop ended at
`frame == frames` therefore wrote one frame past its block — out of bounds for a
host that renders exactly `frames`, and a spurious sample in the next block's
plane for one that renders more. A block body that produces a value now gets
`{:dsp/warning :ignored-block-output :dsp/path [:frame-body]}` instead, so the
dropped value is stated rather than silent.

Dropping the store at *lowering* is what makes the rule the same on all four
backends: the statement is not in the IR, so no backend has to know about it.
Frame-mode bodies are unchanged, and `:execution :frame` keeps the sugar — that
is what makes a scalar body a sample.

## D152 — a process-scoped callee may call another process-scoped callee

Ext 3 gave a process-scoped callee the entry's own state at base zero, but only
the *entry* was allowed to call one: every other caller would pass a base that
names its own slots. That is true of a caller with a partition of its own, and it
is not true of another process-scoped callee — it has no partition either, so it
addresses the same arena at the same base. `lowering/lower-call` now admits a
call when the caller is the entry *or* is itself process-scoped, and keeps the
refusal for everything else (`a-process-scoped-callee-may-not-be-called-from-a-
plain-one`), with a message that says which two callers are allowed.

The rule matters because of what it forced: the only way to build a large
process-scoped engine was a flat fan-out from the entry, one callee per thing the
entry calls, with no helper able to use another helper. The `omkamra.xmp` kernel
is the case that wanted a graph — its tick asks its row reader, which asks the
voice layer — and its clock, its voices and its mixer are now three namespaces
over one arena rather than one function with everything in it.

## D153 — process scope is declared, not inferred

`^:process-scoped` says a definition addresses the **entry process's** state at
base zero instead of taking a private partition of its own. It is tempting to
infer: the decision looks local ("does this body name something it did not
declare?"), and the lowering knows the entry's declarations before it lowers any
callee, so the compiler *could* conclude it.

It should not, and the reason is what a definition *means*. A callee that names
an undeclared binding is one of two things: a borrowed view onto the enclosing
process, or a definition that **forgot its own `:state`**. Guessing "borrowed"
would silently bind the second to whatever entry happens to declare that name —
and the same library definition would then mean different things in different
projects, since the DSP library is shared. Declaring it keeps a definition's
contract its own: a `delay-line` owns a buffer, a `voices/set-period` is a view
onto the process, and neither changes meaning because of who calls it.

So the compiler *checks* the claim instead — a process-scoped definition with no
process entry to share state with is refused, as is one that declares state of
its own — and the refusal a *forgotten* marker produces now names it:
`record-binding!` and `lower-value` keep the entry's bindings to hand and say
"`voices` is the entry process's state, so the definition that names it must be
`^:process-scoped` to address it", rather than only that a local or a record is
missing. That was the one part of the suggestion worth taking: not to guess the
scope, but to say which of the two mistakes the author made.

## D154 — the JVM process ABI carries its external data regions in an `Object[]`

**The fact.** A JVM process is one generated method whose every input is a
parameter: the input and output buffers, the frame count, the sample rate, the
two control regions, the two state regions, the lane region and the shared
region. A DSP callee is a static method behind the same shape. Nothing survives
between calls but the arrays the host hands in — "DSP state lives in the arrays
handed to `process`, never in the kernel object", which is why one compiled class
serves every instance and instantiating never recompiles.

**The problem.** Ext 1's external typed regions (`data-load`, `data-store`,
`data-length`) had no parameter to arrive through. The interpreter keeps them in
its instance context and the JS kernel keeps them on its object, but a JVM kernel
is re-entrant by construction: a per-instance field on the class would be shared
by every instance of the artifact, and a static one by every artifact in the
process.

**The decision.** Every process method takes one more parameter: an `Object[]`
whose entry *i* is the host's typed array for the *i*-th declared region, in
declaration order. It is the last parameter, after the shared region, so it
shifts no existing slot; a process that declares no regions still carries it (an
empty array) rather than needing a second set of method descriptions. The
generated code casts an entry to the array class its declared element type names
— `byte[]` for `:u8`/`:i8`, `short[]` for `:u16`/`:i16`, `int[]`, `float[]`,
`double[]` — which makes the array class part of the upload contract rather than
a host's choice; `set-data!` checks it and reports the class it wanted. An
unsigned read is masked, because the array it reads is signed: `byte-array [(byte
-1)]` reads as 255, exactly as it does on the interpreter, which is Ext 1's
oracle.

A **callee reads the same array**: the call ABI gained it in the same position,
so a `^:process-scoped` helper that names a region is still one method rather
than a copy per call site. The budget is one argument, like lanes and shared.

**Consequences.** `:jvm` now declares `:data true` and `:execution #{:frame
:block}` (D155). A host that uploads a region the process does not declare is
refused — the array has no slot for it — where the interpreter would have
accepted it and never read it; the JVM's contract is the stricter one, and
`ourplay.clj` in the module player filters its packed regions to the declared
set for exactly this reason.

## D155 — a block body is emitted without the target's frame loop

**The fact.** `:process {:execution :block}` (Ext 4) runs the body **once** per
`process()` call. `frames` and `sample-rate` are in scope, the body owns a
mutable `frame` local starting at zero that the target never advances, and buffer
indices are absolute rather than relative to an implicit current frame. A
`:execution :frame` body is unchanged: the target runs it once per frame and its
indices are relative to that frame.

**The decision.** The JVM backend emits the block body once and emits no counter
and no loop around it; everything else about the method (the ABI, the state and
control prologue, the lane and shared regions) is the same, so one method shape
serves both executions. Frame mode keeps the `(iconst 0) (istore frame)` /
`if frame >= frames` loop it always had.

**Where the choice really lives.** Only in the emitter. The lowering already
turns `frame` into an ordinary int local for a block body and leaves its indices
as written, which is why the interpreter and the JS backend needed no more than
their own three lines; the JVM backend had simply declared the capability
unserved (and refused it) rather than branching here.

**Evidence.** `tests/block.clj`'s four block fixtures — an absolute-frame ramp, a
body that advances `frame` itself, a sample-rate read, and the frame-mode sibling
— produce the interpreter's frames on the JVM, and the gate's parity table now
runs the shared block cases on all four targets.

## D156 — `copy-record!` is sugar, and it is a form because only the lowering stage knows the fields

**What it is.** `(copy-record! target target-index source source-index)` assigns
one record of a record array to another index of one. It was added for
`omkamra.xmp`, whose NNA virtual voices need `voices[to] := voices[from]`, and
it is a language form rather than a library function for a reason that is
entirely about *where the fields are known*.

**Why it cannot be a function.** A region's fields are enumerable only where the
region is declared. `xmp`'s note path is a `^:process-scoped` callee in
`omkamra.xmp.voices`: it names the kernel's `voices` record without declaring it,
which is exactly why that namespace does not and cannot require the kernel —
`voices` there is a symbol the compiler resolves at link time, not a Clojure
value. So a definition that writes a copy is lowered without its caller's
`:state` in hand, and nothing outside `ir/lowering.cljc` can name its fields.
That, not convenience, is why this belongs in the language: a Clojure-side
generator would have to be told the field list a second time, which is the drift
hazard the form exists to remove.

**Why sugar rather than an IR operation.** It expands into the stores the
record's own layout already calls for — one `set-field!`/`get-field` pair per
field, and one pair per element of an array field — and is lowered *as* those
stores. Nothing new reaches the IR, so there is nothing for a backend to know and
all four targets get it at once; `tests/memory.clj` checks that the frame body
carries exactly one `:state-store` per field of the record's declared layout.

**The spelling.** The *long* one. The terse `aset`/`aget` spelling of a record
array's array field resolves the field through `record-array-field!`, which
exists only when the record has *exactly one* array field; naming the field and
its element index works whatever the record's shape.

**The indices are bound first.** They become locals, so an index expression is
evaluated once rather than once per field. This is correctness and not economy: a
`^:process-scoped` callee may be called in that position and may write state, so
re-evaluating it per field would be observable.

**Two records of the same shape.** Compared by field paths; each field's type is
kept by the `set-field!` the expansion writes for it. The form refuses a scalar
record (there is no second record of it to copy to), a constant record, a record
*value* (those are immutable), a mismatched shape, and a missing argument.

**Evidence.** `tests/memory.clj`'s `copy-record-assigns-a-whole-record` compares
the copy's store count against the record's layout, renders the sugar against the
hand-written stores and against the JVM target, and renders a copy with one array
element left out as the negative control — dropping a field turns three
assertions red, and names the field. The catalog case `:copy-record` puts the
form on all four targets. The form was proved able to fail before it was trusted
(`R5`): with `copy-record-stores` dropping its last leaf, the store-count check
reported `{0 1, 3 1}` against the expected `{0 1, 3 1, 6 2}`.

**Also fixed.** The same file's `aset`/`set-field!` equivalence asserted
`(= (:ir (:process (:ir explicit))) (:ir (:process (:ir terse))))`. An IR has no
`:process` key, so that compared nil with nil and held whatever the two spellings
lowered to; it now compares `:frame-body`, which the two spellings do share and a
different body does not.
