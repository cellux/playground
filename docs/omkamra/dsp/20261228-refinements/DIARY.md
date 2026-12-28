# Diary

An append-only progress log of completed work for [`PLAN.md`](PLAN.md).

## Rules

- Every entry must include a timestamp.
- Earlier entries must never be edited.
- Pending work is tracked in a single `HANDOFF` section at the end of the file,
  updated before every context flush so the implementing agent can pick up where
  it left off.

---

## 2026-12-28T13:43Z — R0 baseline, phases written, R1–R5 complete

**Baseline (R0).** The unmodified tree: `run-jvm` = 386 tests / 3400
assertions / 0 failures / 0 errors, 6 budgets met (80.0s); `run-all!` = all
three targets green, 341 parity cases / 0 gaps, 81 checks. Development JVM
started on nREPL port 39251.

**Phases (R0 scaffolding).** Fleshed out [`PHASES.md`](PHASES.md): R1–R11 in the
plan's recommended order, with `N1` split into R6a–R6d and `N6` into R7a–R7e so
each slice is independently testable.

**R1 — drop `:evaluator :native` (N4).** Removed the `:native` evaluator method
from `dsp.clj`; `source.cljc` no longer lists `:evaluator` in
`front-end-options`, rejects any explicit `:evaluator` with
`:dsp/error :unsupported-option`, and evaluates sources with SCI only. The JVM
`load-string` front end moved to `harness/conformance/native-evaluate`, which
`source-equivalence-payload` and `tests/reference.clj` now use as the native
oracle; `harness/equivalence.cljs` dropped its `:evaluator :sci`. Verified: both
`:native` and `:sci` spellings for `:evaluator` throw `:unsupported-option`.

**R2 — drop the JVM raw-ABI re-exports (N5).** Removed
`process-checked!` / `process-unchecked!` from `omkamra.dsp` and the unused
`instance.jvm` require; all call sites (`harness/bench.clj`, `tests/jvm.clj`,
`tests/automation.clj`) now reach `omkamra.dsp.instance.jvm` directly.
`tests/process.clj` asserts the two are absent from the facade and present on
`instance.jvm`.

**R3 — drop the packed parameter shape (N8).** `capture/capture-function`
accepts only the shorthand and map-spec shapes; the body always lives in the
definition form, so `body-parent` is gone (and `box-body`'s contract is
simplified). Migrated the 8 usages in `harness/fixtures.clj`, `tests/ir.clj`, and
`tests/source_reader.clj`. Verified: a packed definition fails with
`:invalid-definition`; the map-spec form still captures.

**R4 — rename `field` → `get-field` (N9).** `linker/language-symbols`,
`ir/lowering.cljc` (`(= 'get-field op)` and the error message),
`harness/vectors.cljc` `structural-forms`, and every `(field …)` body in
`harness/{catalog,fixtures}` and `tests/memory.clj` now use `get-field`;
`tests/memory.clj` also asserts `(field z :x1)` is refused as a missing
definition.

**R5 — rename `with-effect` → `with-bus-effect` (N10).** Renamed in
`instrument.cljc` and all callers (`examples/reference_synth.cljc`,
`harness/fixtures.clj`, `tests/reference.clj`).

**Verification.** Full gate green after R1–R5: JVM 387 tests / 3399 assertions /
0 failures / 0 errors, 6 budgets; page 81/81 checks; JS and Wasm each 58/58 rows
with 3 budgets; parity 341 cases / 0 gaps; suite coverage 0 unowned. `clj-kondo`
0 errors / 0 warnings and `cljfmt check` clean on `src/omkamra/dsp` and
`src/omkamra/dsp.clj`.

---

## 2026-12-28T14:05Z — R6a and R6c (part of N1)

**R6a — definition-site resolution from `&env`.** `dsp.clj` now has a
`capture-site` helper: under ClojureScript macroexpansion it reads
`(:ns &env)` (`:name`, `:requires`, `:uses`) and turns the analyzer's
`{alias lib}` / `{referred lib}` maps into the `{alias ns}` / `{name qualified-id}`
shape the capture already expects (dropping self-entries and `cljs.core`);
otherwise it keeps the JVM's `*ns*` inspection. `dsp/def` stamps its `:source`
from the same site, so a static CLJS `dsp/def` gets the right namespace.
`capture/capture-function` now also draws `:resolution` from `:state[i] :next`,
`:state[i] :struct`, and struct `:return-type`, via a new
`capture/reference-candidates` collector.

**The coupling the clean rebuild exposed.** With `:resolution` taken from
`&env`, an unqualified same-or-cross-namespace call in a library `.cljc`
resolved through the CLJS `:uses` map — which did not contain the library's
`:refer`s, because they lived inside `#?(:clj (:require …))`. The first clean
build failed `compiler equivalence` (`effect/stereo-spread` → `delay-line`) and
`reference instrument equivalence` (`delay/feedback-delay` →
`linear-interpolate`). This is exactly the R6c work, so it landed with R6a.

**R6c (partial) — portable library requires.** The cross-namespace `:refer`s in
`library/{control,delay,effect,filter}.cljc` are now unconditional `:require`s
(the `omkamra.dsp` macro require stays conditional), so the CLJS analyzer sees
them. The existing `#_{:clj-kondo/ignore …}` annotations are retained and
`clj-kondo` is clean. The `.clj-kondo/hooks/dsp.clj` refinement is still open.

**Verification.** After stopping `:on-demand-http`, removing `.shadow-cljs`, and
letting the gate rebuild from cold, `run-all!` is green: JVM 387 tests / 3399
assertions / 0 failures, page 81/81 checks, JS and Wasm 58/58 rows each, parity
341 cases / 0 gaps, coverage 0 unowned. `clj-kondo` 0/0 and `cljfmt check` clean.

---

## 2026-12-28T14:20Z — R6b complete (automatic `:dsp/dependencies`, struct-capable linking)

**R6b — the rest of `N1`.** A captured `dsp/defn`/`dsp/fn` now names the
external definitions it references. `linker/external-dependencies` collects the
call heads of the body and every `:next`, plus `:struct` states and a record
`:return-type`, resolves each through the definition's `:resolution`, and drops
language symbols, lexical bindings (`let` patterns, `with-buffers` names,
parameters, state names), field-access heads, and the definition itself. The
macro emits `(assoc 'descriptor :dsp/dependencies {id ref})` — `#'sym` on the
JVM, the namespace-qualified symbol under ClojureScript — or the plain quoted
descriptor when the map is empty. `dsp/defstruct` is unchanged.

Groundwork that came with it: `descriptor/normalize` drops `:dsp/dependencies`
(so every normalize caller, including the harness payloads, sees pure EDN and no
JVM Var); `linker/as-definition` strips it at the link boundary too; the linker
splits `:definitions`/`:library`/carried entries into functions and structs
(`normalize-structs`) and consults the struct index in
`resolve-structs`/`resolve-return-struct`; and `source/compile :source` merges
`(:library options)` into the supplied definitions so a dynamic source string's
library calls link on both worlds.

**Debugging notes.** Two self-inflicted failures worth remembering: an
`external-dependencies` walker first treated the `quote` wrapper around a quoted
state `:next` as a call (fixed by excluding `quote`), and a `sort-by` used
`clojure.core/key` on `[id id]` vectors rather than map entries. A `tools/reload`
that ran while the linker was broken left namespaces removed from `*loaded-libs*`
but still required, so the JVM was restarted (R9) rather than diagnosed further.

**Verification.** `run-all!` after a cold Shadow rebuild: JVM 391 tests / 3409
assertions / 0 failures, 6 budgets; page 81/81 checks; JS and Wasm 58/58 rows
each; parity 341 cases / 0 gaps; coverage 0 unowned. New linker tests:
`captured-definitions-name-their-external-dependencies`,
`a-cyclic-captured-definition-fails-at-link-time`,
`external-dependencies-exclude-locals-and-field-access`,
`a-supplied-struct-is-inlined`. `clj-kondo` 0/0 and `cljfmt check` clean. A
forward-reference scan over every browser-compiled namespace that uses the
macros found none, which is what lets the ClojureScript emission be a direct
symbol rather than a thunk.

---

## 2026-12-28T14:38Z — R6c hook, R6d, and the testbed warnings

**R6c — the kondo hook.** `.clj-kondo/hooks/dsp.clj` now emits a `dsp/defn` /
`dsp/fn` body as a vector node carrying `:clj-kondo/ignore true`. clj-kondo
resolves the symbols the body references — so a `:refer`ed library function
counts as used — without reading the embedded DSP data as a call; the blanket
ignore suppresses the `unresolved-symbol` and `redundant-do` findings the
language would otherwise raise (newer clj-kondo reports unresolved symbols by
default, which is why emitting the body needed the ignore). The inline
`#_{:clj-kondo/ignore [:unused-namespace :unused-referred-var]}` annotations are
gone from `library/{control,delay,effect,filter}.cljc`, and the hook namespace
excludes `clojure.core/defn` explicitly.

**R6d — registry opt-in.** `dsp.cljs` no longer requires
`omkamra.dsp.library-registry`; its default resolver is empty. `dsp.clj` no
longer lazily loads `library-definitions` for `compile`. `synth/normalize-voice`
accepts a `:function` descriptor map and `synth/runtime-config` stores only the
qualified id, keeping `:runtime` pure EDN. Adopting the empty resolver exposed
two carriers that had silently relied on it:

- `instrument.program/chain-effect` now puts the folded effect in the derived
  bus's `:dsp/dependencies` — the body calls it by id, and a browser has no
  library registry to fall back on;
- a served payload can no longer carry JVM Vars, so
  `conformance/dependency-symbols` replaces a Var dependency with the symbol
  naming it, and `capture/carried-definitions` now passes symbol-valued
  dependencies over for the resolver (only Vars and descriptor maps become
  supplied definitions).

**Testbed warnings.** The 16 `:infer-warning`s from
`:omkamra.dsp.harness.testbed` are fixed with `^js` hints on the JS property
accesses (`@last-message`, the worker `message`, `report`, `(:report …)`, and
the worklet snapshot fields).

**Verification.** `run-all!`: JVM 392 tests / 3412 assertions, page 81/81, JS and
Wasm 58/58 rows, parity 341 cases / 0 gaps, 0 unowned; the testbed build reports
0 warnings. `clj-kondo` 0/0 and `cljfmt` clean.

## 2026-12-28T14:50Z — R7a: tuple values

Tuples are the first half of `N6`, the change that unifies `:void`
buffer-writing voices with value-returning functions. A tuple is a fixed-width
homogeneous product of `:float` lanes; the descriptor type is
`{:type :tuple :count n :element :float}` with the shorthand `[:tuple n :float]`.

The design choice (D11) was to lower a tuple to the multi-output `:record`
product a named struct already uses, with anonymous integer fields. That meant
*no new IR node* and no backend work: the interpreter's `:record` is already a
map from leaf path to value, and the source backends already split a `:record`
declare into one local per leaf. So R7a is a front-end and lowering change.

What landed:

- `descriptor` accepts the shorthand and the canonical map in `:params` and
  `:return-type`, normalizes them, and types a vector literal, `(nth t i)`, and
  tuple destructuring in its conservative `expression-type` checker.
- `linker` resolves a tuple `:return-type` to `:record` + `:return-record`
  *before* normalization, so it validates the shorthand itself. `:return-record`
  now carries `:tuple true`, a count, and integer fields.
- `lowering` gains `lower-tuple-value` (a vector literal; empty refused),
  `lower-nth` (a constant in-range projection of a `let`-bound tuple), and a
  `let`-destructuring rewrite that binds a temporary and one `nth` per pattern
  name. `lowering/path-label` renders an integer lane path where a keyword field
  name used to be assumed, and `inline` uses it too.
- `nth` joined `linker/language-symbols` and `harness/vectors/structural-forms`.

Verification is data both worlds read: catalog cases `:tuple-destructuring` and
`:tuple-nth`, and refusals for the empty tuple, an out-of-range index, a
non-constant index, a zero count, and a non-`:float` element. The gate is green
(JVM 394 / 3438; page 81/81; JS/Wasm 58/58; parity 345 / 0 gaps).

Two things a later phase owns: a tuple-typed *parameter* normalizes but its
passing convention is not wired yet (R7c/d need it), and a tuple/record-returning
callee is still forced inline for a source target. R7b (`if` producing a tuple)
and R7c (the out-slot calling convention) are next.

Two traps this phase met, both already known in spirit: a hard-coded catalog
count in `tests/equivalence` (65 now, not 63), and `gensym` for the destructuring
temporary — the browser's IR must equal the JVM's, so it had to come from
`names/fresh` (D79).

## 2026-12-28T15:02Z — R7b: `if` producing a tuple

An `if` whose branches both produce a tuple (or record) now joins them lane by
lane instead of refusing. `lower-if` allocates one scalar local per leaf, declares
them before the `if`, materializes each branch's record value into a scope-local
binding, and assigns the join locals from that binding's projections; afterward it
returns a `:record` value built from the join locals. A branch may therefore be a
tuple-returning *call* (`(if open (voice …) [0.0 0.0])`), which is what R7d's
`comb/guard` needs.

Mismatched leaf paths or types fail with `:invalid-definition` (a scalar-vs-tuple
mismatch was already caught by `branch-type`). Catalog case `:tuple-if` and the
refusal `:refuse-tuple-if-mismatch` cover the literal branches on all four
targets; `if-producing-a-tuple-joins-its-branches` pins the call branch on the
interpreter and JVM. Gate green (JVM 395 / 3448; page 81/81; JS/Wasm 58/58;
parity 347 / 0 gaps).

## 2026-12-28T16:45Z — R7c: the out-slot calling convention

A record/tuple-returning callee is now *called*, not copied. The design (D12)
turned out to need almost no backend work: rather than pass a new ABI parameter,
the callee owns the out-slots inside its own call partition. `lower-process`
lowers a record-returning definition with `:out-slots? true`, which appends one
state entry per returned leaf after the definition's own slots and rewrites the
return into `:state-store`s; each call site allocates the partition, invokes the
callee as a void call, and reads the lanes back as `:state-load`s. Because the
out-slots are ordinary state, the interpreter and all three source backends
carry them with no new node — only the callee *signature* changed, and
`:jvm`/`:wasm` read `(seq (:out-slots definition))` for that.

`ir/inline/uncallable-definition?` treats a record return as callable when the
definition has out-slots, so a `:function` artifact (no arena) and a
scratch-using definition still inline, and a definition that asks to inline but
has out-slots is not copied. `module-state-sizes` counts the out-slots so the
entry's scratch still starts after the whole state region.

One trap worth remembering: `(empty coll)` returns an *empty collection*, not a
boolean, so `(if (:out-slots definition) :void …)` was true for every definition
and every scalar callee was emitted as void. The backends needed `(seq …)`, and
the guard clauses needed `empty?`. The symptom was a `VerifyError: Method does
not expect a return value` pointing at a *scalar* helper.

A second, non-code trap: after reloading `omkamra.dsp.ir.lowering` without
reloading its facade, `omkamra.dsp.tests.ir/the-ir-facade-re-exports-rather-than-wraps`
fails because `defalias` captures the target's *value* at load time. It is a
reload artifact, not a bug: reloading `omkamra.dsp.ir` makes the aliases
identical again, and a fresh JVM never sees it.

Verification: `multi-output-module-composition` (the SVF record return) and
`tuple-returning-module-composition` assert `ir/uncallable-definition-ids` is
empty. Gate green (JVM 395 / 3450; page 81/81; JS/Wasm 58/58; parity 347 / 0
gaps).

## 2026-12-28T16:53Z — R7d, first half: the process wrapper owns tuple output

`lower-process` now owns multi-channel output for a tuple/record-returning body:
the process channel count follows the return's leaf count, and each lane is
stored to `output[ch][frame]`. A scalar body keeps the one-channel sugar; a
`:void` body still writes its own `:output`. `a-tuple-returning-process-writes-one-channel-per-lane`
pins it on the interpreter and JVM, and the definition compiles for JS and Wasm.

This is the smaller half of R7d. The combinator migration is untouched:
`guard`/`poly` still carry the `:void`/`with-buffers` branches, `unison`/`mix`/
`sum`/`through` are not tuple-aware, `reference_synth.cljc` still writes buffers,
and a tuple-typed *parameter* has no passing convention (which `comb/through` and
stereo effects need). The plan's own ordering makes that the larger half, and it
is a broad fixture/catalog/reference migration, not a local change.

A trap re-learned: `dsp/defn` captures its form *unevaluated*, so a control
declared `{:name 'g}` inside a `dsp/defn` is captured as `(quote g)` and the
descriptor schema refuses it — the catalog's `{:name 'c}` works because the map
is *evaluated* there. Use a bare symbol in a `dsp/defn` control.

Verification: full gate on a freshly restarted dev JVM (the reload artifact from
the previous entry does not survive a restart) — JVM 396 / 3452; page 81/81;
JS/Wasm 58/58; parity 347 / 0 gaps.

---

## 2026-12-28T20:01Z — R7d done: tuples cross the call boundary one lane at a time

R7d's second half is the passing convention for tuple *parameters*. A call has one
value per argument, so a tuple parameter cannot cross as one value any more than a
tuple return can (D12). It crosses one lane at a time: `flat-params` gives the
callee one ABI parameter per element (`t$0`, `t$1`, …), a call site flattens a
tuple argument into those lanes, and the callee's body binds the source name to a
record value whose leaves carry the lane parameter's local — so `(nth t i)` lowers
to a plain `:local` load, with no record value materialized (D13). This is the
mirror of the out-slot return convention, and it needs no backend change: the
flattening happens in `signatures` and `lower*`, so every target's descriptor and
slot layout follows.

With tuple parameters in place the `:void`/`with-buffers` branches could leave
`comb/guard` and `comb/poly`: a voice now returns a value, so a closed slot
*selects* a tuple of zeros, and a fused slot sums lane by lane. `unison`, `mix`,
and `sum` sum tuples component-wise; `through` passes a voice's tuple to a
tuple-taking effect, and now records the effect in `:dsp/dependencies` so an
anonymous `dsp/fn` effect links the way a Var does (D37). A `:void` voice is
refused by `value-returning!` rather than silently treated as a scalar.

The reference synth's `reference-voice` returns `[(:left pair) (:right pair)]`
with no `buffer-store`; the fused browser/pool/worklet fixtures return tuples too.
`with-buffers` is now the low-level region surface only (the `region-buffers`
catalog cases, `call_fixture`'s region callees, the composition region tests). A
new `call_fixture/tuple-swap` and the catalog's `:tuple-parameter` carry tuple
parameters to all four targets, and `:tuple-process-output` carries tuple output.

Two traps met, both worth remembering. `dsp/defn`/`dsp/fn` capture their form
*unevaluated*, so a control written `{:name 'g}` inside one is captured as
`(quote g)` and refused — use a bare symbol; the catalog's `{:name 'c}` works
because that map is *evaluated*. And `(dsp/fn [in] {:params [...]} body)` lets the
shorthand `[in]` win the merge, leaving `in` a `:float`; a tuple parameter wants
the map-spec form with no shorthand.

Verification: gate green on the running JVM — JVM 396 / 3461; page 81/81;
JS/Wasm 58/58; parity 351 / 0 gaps.

## 2026-12-28T20:17Z — R7e: the two audio ports get their own widths

A process's input and output channel counts are independent now. `:process`
takes `:input-channels`/`:output-channels`, `:channels N` stays the symmetric
shorthand, and a tuple-typed sample parameter declares the input width by
itself. The input and output ports and their builtin buffers get their own
counts; the old "input and output must match" refusal is gone, replaced by
per-direction ones. `:channels` deliberately keeps its historical *output-width*
meaning, so nothing that sizes an output from it changed.

The lowerer resolves each direction on its own -- declared, a forced `:channels`
option, or counted *per direction* from the body (D40) -- and the process IR
carries `:channels` (output), `:input-channels`, and `:output-channels`. A source
name bound to a tuple sample reads one buffer channel per lane; a scalar sample
in a wider input buffer still reads channel 0, which is what kept every existing
two-channel fixture working. Practically, this meant splitting `audio-channels-in`
into per-direction counts, which is what `stereo-cross` (a two-channel *input*
buffer and a scalar sample) turned out to need.

The JVM target gained four mixed kernel/process interfaces and their adapters
(`float[] -> float[][]`, the D64 twin, and the reverse); the interpreter and Wasm
targets validate each port against its own width and size their byte ranges
separately; `hosts/browser.cljs`'s `:inputChannels` is now the input buffer's
*channel* count rather than its buffer count, so a stereo process gets a
two-channel worklet input. `conformance`/`testbed` allocate each port from its own
count.

One scope note, recorded as D14: of the four `*-bus-kernel`s, the JVM,
interpreter, and JS ones already delegate their audio straight to the host process
call, which handles asymmetry now, so they needed nothing. Only the Wasm kernel
copies into linear memory by hand, and its planar generalization waits for `R9`,
whose multi-channel bus is the first caller that makes the planar branch
reachable; before that it would be an unexercised branch (R5).

Verification: `tests/composition.clj` pins mono->stereo, stereo->stereo, and
stereo->mono on the interpreter and JVM (running) and JS/Wasm (compiling), plus the
two width refusals; the catalog's `:asymmetric-channels` carries mono->stereo to
all four targets. Gate green: JVM 400 / 3528; page 81/81; JS/Wasm 58/58;
parity 353 / 0 gaps.

## 2026-12-28T21:06Z — R8 (N7): a control's value is the sum of its sources

R8a and R8b turned out to be one change, so they landed as N7 (D15). Removing
`:lane`/`:has-lane`/`:shared` from the definition forces the synth/poly
derivation R8b owns: a poly voice has to re-expand the bindings, and only the
caller knows them, so a green intermediate does not exist.

The simplification was to stop treating the four modes as special cases. A
control's value is the *sum of its sources* -- its block-rate scalar, a slice of
the lane region, a slice of the pool-wide shared region -- so `:scalar` is the
scalar alone, `:lane` the lane alone (the control leaves the scalar argument list
entirely), `:additive-lane` both, `:shared` the shared slice. One binding
expression serves every mode.

That made two things fall out. First, a lane is read in exactly one place: the
entry that owns the region. A callee receives the value as an ordinary argument,
so `(lane …)` has no purpose and is gone, and with it the whole F3/F4 callee
plumbing (`:lane-region?`, `:lane-base?`, `:lane-frame-offset`, `:lane-name`, the
region and base ABI parameters). No new IR op, no backend instruction: a lane read
is the same `:buffer-load :lanes`, only its offset is now one compile-time
constant instead of a constant plus a runtime base. The four backends each lost
the code that carried the base. Second, a lane belongs to a *control*, not a
slice: a fused entry's per-slot control names one base lane and its own slice
(`{:mode :lane :lane base :slot i}`) -- the same fact F4 encoded, from the other
side -- so the host's `write-voice-lane!` contract is unchanged.

`:control-bindings` is the compile option that says the mode. A definition's own
`:options :control-bindings` apply wherever it is lowered, which is what let
`ir/lower-process` stay self-contained and the harnesses stop threading it. The
`(merge …)` that implements this bit me once: `cond->`'s test is evaluated in the
*outer* scope, so `(:control-bindings options)` read the argument rather than the
merged value and the normalization silently did nothing -- the debug print caught
it.

`synth` derives the bindings from `:parameters` (`:lane` on a parameter) and
`:runtime-lanes` (for the runtime names `:parameters` reserves), with `:scope
:shared` becoming `:shared` unless the value is an enum (a shared region is
float-only). `comb/poly` takes the caller's bindings, expands each per-slot lane
control to `{:mode m :lane base :slot i}` on the derived definition's `:options`,
and refuses to expand a shared one. `bundle` adds the lane-only controls to its
per-slot set -- a lane-only control has no scalar in the plan, so it was missing
and the fused region came out with one slice.

One naming hazard worth remembering: a `fn` parameter named `name` shadows
`clojure.core/name`, so `(name name)` invoked the *symbol* and returned nil. Two
`scope` helpers looked identical; only the parameter name differed.

Verification: `tests/synth.clj` pins the derivation and the one-voice-four-ways
shape, `tests/combinators.clj` pins `poly`'s expanded bindings,
`tests/automation.clj` pins each mode's ABI and the refusals, and the fixtures and
catalog moved their flags into `:options`. Gate green: JVM 402 / 3532; page 81/81;
JS/Wasm 58/58; parity 353 / 0 gaps.

## 2026-12-28T21:34Z — R9 (N2): one multi-channel bus

A stereo instrument used to get one independent mono bus per channel, so the
post-mix chain could never see two channels together and a mono pool could never
become stereo. `R7e` had already made a process's input and output widths
independent; this is its first real consumer.

The change is mostly *removal*. `lower-bus` folds the chain over an identity root
of the pool's width (`stereo-bus-input` is a `[:tuple 2 :float]` in and out), and
the chain's output width is whatever the last stage returns. `instrument-pool`
creates **one** instance and renders the pool into a scratch of the pool's own
width, so the bus reads one width and writes another — the mono-to-stereo case.
An empty chain has no bus at all. The per-channel loop in `render!`, the `:buses`
vector, and the per-channel containment scan are gone.

Where widths meet, `chain-effect` reads a stage's input width off its first
parameter's type and its output width off its return type. A mono stage on a
multi-channel chain is *lifted*: the frame is bound once and the stage applied per
lane, one call-site state partition each. A multi-channel stage takes the frame
tuple whole. The `R8` model paid for itself here: a stage is an ordinary function
of its parameters, so lifting is a plain call in a `let` — no region, no base, no
new IR node, and no backend instruction. The only real code is the Wasm bus
kernel's planar copy (`D14`), which this finally makes reachable: it builds one
view per channel for each region from the region's own `:channels`.

Containment follows from one instance: one decision for the whole bus. `:reset`
scans every output channel, silences the whole block, re-seeds the instance once,
and bumps a single preallocated counter behind `inst-program/bus-stats` — so a
cross-channel stage cannot keep a poison one channel handed the other.

Two pre-existing gaps surfaced, both worth the fix rather than a workaround.
`lower-call` could flatten a tuple argument only when it was a record
*expression*; passing a tuple *parameter* or a tuple *input* on (which a chain
does) needed the leaves projected, so it now reuses `project-record-value`.
And `let`-destructuring a symbol bound to a tuple built a temporary bound to the
parameter's own name — a local with no storage, since a tuple parameter's ABI is
its flattened lanes — so a symbol init now projects directly and skips the
temporary. That second one only showed up because the new fixture was the first
DSP code to destructure a tuple parameter.

A trap worth recording: naming the cross-channel fixture `stereo-cross` collided
with a definition of the same name already in `harness/fixtures.clj`, and because
`dsp/defn` in a `.clj` file *assigns* the Var, the later definition silently
replaced the one `tests/ir.clj` refers to. Three unrelated tests failed with
confusing symptoms (a `do` body that was a `let`, multichannel output equal to its
input) before the duplicate name was the obvious answer. Renamed to
`channel-cross`.

Verification: `tests/synth.clj` covers the cross-channel stage (each output
depending on the other channel), the mono-to-stereo stage, a lifted mono stage
with independent per-channel state, the containment counter with its `:off`
twin, and the width refusals; `tests/reference.clj` asserts the reference
instrument's one stereo bus; the browser harness runs the reference instrument
over the one bus on JS and Wasm. Gate green: JVM 406 / 3566; page 81/81; JS/Wasm
58/58; parity 353 / 0 gaps.

## 2026-12-28T22:21Z — R10 (N11): a source need not be a voice control

The reference voice used to declare `velocity`, `mod-wheel`, and `brightness` as
controls its DSP never read, only so the host-side matrix could find them. The
name universe is now the pool's — runtime parameters, declared parameters, and
the voice's control plan — and `instrument-step` reads a name by whichever of the
three it is. `reference-voice` declares only what it uses; the matrix still reads
all three (a runtime array, and two shared parameter cells).

`new-host` lost its `plan` argument: the scopes come from the pool now, so the
control plan is not a second source of truth about what a source is. A target
still has to be a control (the voice must read what is modulated), and a name
that is none of the three fails with `:invalid-matrix` and lists what it knew.

The interesting part was the allocation budget, and it took several wrong turns.
The step fills its per-voice cells with one flat loop per reader kind, and the
runtime kind cannot be read through a function: a Clojure function cannot return
a primitive when a reference is among its arguments, so `pool/runtime-value`
boxes a double per call — which is exactly what the budget measures. I confirmed
that with a `(dotimes [_ n] (pool/runtime-value p 0 2))` probe, whose *first*
thousand iterations averaged 250 bytes/call before settling at 5. So the pool
gained `runtime-reader`, which names the backing array and the shape of the read,
and the step indexes the array itself in one loop per shape (double, long, gate,
bend). The oracle may keep the function; it is not on the audio path.

But the budget still failed in a cold JVM, and measuring cold *chunks* showed why:
a fresh `instrument-step` closure's first ~1000 calls run interpreted and allocate
regardless of the matrix — a *control-only* matrix's first chunk measured 10065
bytes/step against a steady 64. The committed baseline passed only because the
test measured the matrix step **first** (cold) and the empty-matrix control
**second** (warm), so the comparison was between two different states of the JIT.
The measurement now warms the loop it measures and keeps both assertions, so it
reports the steady state it always claimed to; it still has teeth (an injected
`(count [1])` per step measured 112.8 against 48.8).

Two self-inflicted detours are worth recording. Twice I misread
`allocated-bytes` — it runs its function *once* — and wrote a warmup that called
the n-iteration closure n times, i.e. 4x10^8 iterations, which looked like a hang;
the user stopped it both times before I found it. And an early attempt to test
whether the function call boxed used a reflective `(.-velocities p)` from `user`,
which allocated 5845 bytes/iteration and told me nothing.

Verification: `tests/reference.clj` pins that the voice declares only its used
controls, that velocity changes the render without being a control, that three
steps do not mutate the base parameters (voice and shared), that a declared
parameter the voice never reads is still a source (`amount = 1.0 + 2.0 x 0.5`),
that the oracle reads the same pool arrays, and that an unknown name is refused.
Gate green: JVM 413 / 3597; page 81/81; JS/Wasm 58/58; parity 353 / 0 gaps.

## 2026-12-28T23:47Z — R11 (N3): the sequencer drives render targets

The plan's last phase, and the smallest in scope but the last thread of "the
host should not have to know what it is rendering". `sequencer.cljc` took pools
and told a single one from a map of them with `(map? pool-or-pools)`; a live
instrument is also a map, so a single instrument was read as a routing table of
pools named `:program` and `:pool`. It was mono-only and modulated once per
block.

A new leaf namespace, `omkamra.dsp.render-target`, declares the `RenderTarget`
protocol and `render-target?`. The sequencer asks `render-target?` first and only
then reads a routing map, so a lone live instrument is one target. `VoicePool`
extends the protocol in `synth.pool`, and `LiveInstrument` — now a `defrecord`
in `instrument.program` — extends it there. The record matters: it is still a
map, so the many `(:pool live)` reads and the `(merge live (reference/new-host
…))` in `examples.reference-synth` keep working unchanged, and the merge keeps
the type — but it is now also something a host can *ask* about. I checked that
before committing to the record: modern Clojure records accept `assoc`/`conj`/
`into` with unknown keys (they go in an extension map) and `merge` preserves the
record when it is the first argument.

Width and precision moved to the target: `target-channels` is 1 for a mono pool,
2 for a stereo pool, the bus's output for an instrument; `target-f64?` is the
pool's element type, which needed a source. The pool's kernel does not expose its
precision and `runtime-config` did not carry it, so `synth.bundle` now puts
`:precision` in the runtime config next to `:channels`, taken from the artifact —
the runtime and the kernel cannot then disagree, and a browser host rebuilt from
a served bundle has it too. The sequencer allocates both scratch buffers from
that width (`mixing/scratch-buffer`), sums each channel through
`mixing/channel-of`, and copies a segment back with `schedule/copy-range!`'s new
`channels` arity. A set of targets that disagrees is refused with `:invalid-synth`
at construction, not as a class cast in a kernel on the first block.

Modulation is now per segment: the live instrument's `target-render!` runs a step
attached under `:step` (the reference host attaches the matrix) before rendering,
and the sequencer calls `target-render!` once per segment, right after that
segment's events are dispatched. That was the last block-size dependence.

**The allocation measurement, and a wrong number I nearly recorded.** I first
measured a stereo instrument's block through the sequencer at 0 bytes and wrote a
`<= 64` budget; the test then failed at 200.57. The 0 was a bad measurement of
mine, not a real result: `(dotimes [_ 50000] (f))` then measuring in a *separate*
statement reported zero, while warming and measuring inside one `let` reported
201 — reproducibly, and independently of the frame count. Measuring the parts
gave the honest picture: `pool/render!` 32.5, the instrument's own `render!`
128.5, through the sequencer 201. The sequencer's ~72 bytes is the
API-boundary boxing the namespace docstring already describes (a `long` handed to
a `Var` is boxed at the call site), so the test asserts a comparison — the
instrument's own render plus a bounded margin — instead of a magic zero, and the
margin is constant in the frame count, which is what "nothing per segment" means.
I had also earlier trusted a chunked measurement from a session whose meter had
been created in another eval; the lesson is the same one R10 recorded: create the
meter, warm the loop, and measure it inside one expression.

Two smaller things. `tests/sequencer.clj` already had a helper called
`render-blocks`; my new partition helper collided with it and clj-kondo caught it
as a redefinition rather than silently shadowing. And my first partition test
asserted the wrong samples: `channel-cross` at depth 0.5 *averages* the two
channels (1.5 and 1.5), it does not pass them through, so the expectation was
wrong, not the code.

Verification: eight new tests. A lone live instrument is one target and renders;
the same API drives a mono pool, a stereo pool into a planar block, and a live
stereo instrument through its chain; a `:parameter` event reaches the
instrument's *bus* at its own frame (1.0 until frame 3, 0.25 after); a modulated
instrument is 0 before its event and 0.5 after, which only per-segment modulation
gives; a modulated instrument and a cross-channel bus instrument are each
invariant under six block partitions; and four construction refusals. Gate green:
JVM 421 / 3632; page 81/81; JS/Wasm 58/58; parity 353 / 0 gaps, 0 unowned.

## 2026-12-29T07:55Z — review of `134920f`: three bugs, two portability items, a coverage gap

The milestone went in as `134920f`, and a review (`REVIEW.md`) found three real
bugs the four-target gate never saw, two smaller items, and one missing case. All
are fixed, each with a regression check, and the gate is green again (JVM 426 /
3664 / 0; page 81/81; JS/Wasm 58/58; parity 353 / 0 gaps, 0 unowned).

**F1, and the one that matters most.** A description's derived `:control-bindings`
never reached the ABI. `synth/control-bindings` normalizes the description, so it
keys controls by *keyword*; a captured `dsp/defn`'s controls are keyed by
*symbol*; the bundle merged both key sets and then filtered with
`(contains? voice-controls name)` -- a set of symbols -- which dropped every
keyword-keyed entry, silently. So `:parameters {:cutoff {:lane :lane}}`,
`:scope :shared`, and `:runtime-lanes` were all inert at bundle time. The tests
missed it because they exercised the two halves separately: `synth/control-bindings`
directly, and symbol-keyed `:control-bindings` handed straight to `dsp/compile`.

Fixing it surfaced a *second* question the bug had been hiding: with both sources
now spelled the same way, the merge order decides who wins. The definition's own
bindings had been winning by accident, and that is the behavior the lane tests
pin (`lane-carried-control`'s `:additive-lane` over `lane-voice-description`'s
`:scope :shared`), so I made it explicit: the definition wins and the description
supplements -- `D19`. My first attempt had the *derived* map second, which silently
re-scoped `amount` from an additive lane to a shared read and broke two lane tests;
the failure was immediate and legible, which is the point of having them.

**F2.** `chain-effect` read the previous stage's *input* width (`signal-width`, its
first parameter) instead of its *output* width. A mono-to-stereo stage updates the
folded definition's `:return-type` but the root keeps its one `:float` parameter,
so a second stage after a widening one met a one-channel chain that renders two: a
stereo stage was wrongly refused, and a mono one was silently *not* lifted. It now
reads `(or (channel-width (:return-type bus)) (signal-width bus))` -- the fallback
keeps a hand-built root honest. Two fixtures (`widen-cross-instrument`,
`widen-lift-instrument`) and a test per target cover both shapes.

**F3.** `process-bindings` only refused a non-`:float` control for a *lane*, not
for `:shared`, and it read `(:type control)` -- which a shorthand control map
always spells `:float`, even when its parameter is `:int`. So an `:int` control in
the shorthand form slipped past the float-only rule for `:lane`, `:additive-lane`,
and `:shared` alike. The check now reads the parameter's declared type, the same
one the split binding already used, and covers `:shared`.

**F4.** `linker/external-dependencies` collected `let`-bound names *flatly* across
the whole body, so a name bound in one branch was treated as lexical in a sibling
branch and a real external call of that name was omitted from
`:dsp/dependencies` -- a static browser build would not carry it. The scope is now
tracked: a `let` extends the scope for its own sequential inits and its body only,
and `with-buffers` for its call. `call-sites` (the graph walk) is unchanged, since
it never excluded lexicals in the first place.

**F5 and the missing case.** `instrument/program.cljc` allocated its three
counter arrays with a bare `long-array`; ClojureScript's is an untyped JS array, so
it works, but the repository spells the element type out
(`#?(:clj (long-array …) :cljs (js/Float64Array. …))`) and now this file does too
through a small `counter-array` helper. And the bus containment test only covered
a *mono* runaway: a new `stereo-runaway-post` fixture runs away on the left
channel only, and the test asserts one counter bump and *both* channels zeroed,
with the `:off` twin showing the healthy channel rendered 2.0 and the left really
did go `##Inf` -- so the zeroing is not vacuous.

Two trivial cleanups: a truncated duplicate comment in `descriptor.cljc`, and the
stale `(F3)` label on the automation test whose accessor no longer exists.

**R5, per fix.** F1: before the fix the plain bundle's ABI was `[cutoff tilt
pool-gain]` with no lanes and no shared region; after, `[tilt]`/`[cutoff tilt]`/
`[pool-gain]`, and a fused bundle expands to `tilt_0`/`tilt_1` over one base lane.
F2: I walked the fold with `#'` -- the widened stage's `:params` still say
`[sample spread]` (input 1) while its `:return-type` is `[:tuple 2 :float]`, and
the old rule (`signal-width` = 1) would refuse a stage that takes 2. F3: before,
only the explicit `:int` + `:lane`/`:additive-lane` cases were refused; the
shorthand, and `:shared` in both spellings, compiled. F4: with the flat collection
restored temporarily, the new test failed on exactly the missing `foo`; restored,
it passes.

**One new trap.** Chasing F3 I tried to write a throwaway `dsp/defn` whose body
called `(double mode)` and got `Syntax error compiling var … Unable to resolve var:
user/double`. The expansion is not pure data: for each external call head the
macro emits `(var <sym>)` for the JVM dependency map, so the *compiler* resolves
them -- and `double`/`float` are special forms, not Vars. `(clojure.core/double
mode)` works; `(integer->float mode)` does not, because nothing defines it. That is
`DSP-T8`.

## 2026-12-29T08:50Z — the region-type check reads both declarations

A follow-up nit on `F3`: `effective-type` read `(:params definition)` only, so
the *mirror* of the case I fixed -- a bare `mode` in `:params` (which says
`:float`) with an explicit `{:name mode :type :int}` in `:process :controls` --
could, in principle, slip past the float-only rule for a lane or a shared region.

I first checked whether it was reachable. It is not: the descriptor's
`normalize-control` sets a control's type from its own declaration (defaulting
`:float`), and `normalize` then folds that back into the matching `:params` entry,
so a *normalized* definition has one answer and reading `:params` is enough.
`lower-process` refuses anything but a linked compilation unit, and the linker
normalizes every definition, so no public path presents the disagreement.

It is still worth closing, because the correctness of the check then rests on an
invariant established in another namespace rather than on what this function can
see. `effective-type` now reads both: a non-`:float` declaration on *either* side
makes the control non-`:float`, and the parameter decides when both agree. Both
directions are pinned in the F3 test, and the descriptor's folding is what makes
the two agree for a normalized definition.

**R5.** With the pre-hardening rule restored temporarily and `lower-process`
driven directly with an un-normalized definition, `:lane` and `:additive-lane`
lowered to a `:float` local reading a lane named `mode` -- an `:int` control in a
float-only region -- and `:shared` read a shared region. With the hardening, all
three are refused with `:invalid-definition`, and a `:scalar` binding of the same
control still lowers (so the refusal is the region rule, not a blanket refusal).

## HANDOFF

**Done and frozen in [`PHASES.md`](PHASES.md):** `R0`–`R6` (the quick cleanups
`N4`/`N5`/`N8`/`N9`/`N10` and all of `N1`), all of `R7` (`N6`: tuple syntax and
`let`/`nth` (`D11`), `if` producing a tuple, the out-slot calling convention
(`D12`), tuple parameters as flattened lanes (`D13`), tuple-aware combinators,
boundary-only buffer I/O, and asymmetric input/output channel widths, `D14`), and
`R8` (`N7`: control bindings as a compile option, one control value as the sum of
its sources, `(lane …)` and the F3/F4 callee plumbing gone, `D15`), `R9`
(`N2`: one multi-channel bus whose input and output widths are independent, mono
effects lifted per channel, mono-to-stereo widening, one containment decision, and
the Wasm bus kernel's planar copy, `D16`), `R10` (`N11`: the matrix's name
universe is the pool's, so a source need not be a voice control, `D17`), and
`R11` (`N3`: the sequencer drives a `RenderTarget` protocol, so one API covers a
mono pool, a stereo pool, and a live instrument; width and precision come from
the target; modulation runs per segment, `D18`).

**The plan is complete and committed** as `134920f`. `R0`–`R11` are all done and
frozen in `PHASES.md`, and `N1`–`N11` are all implemented: `R1`–`R5` the quick
cleanups, `R6` the declaration front end, `R7` the core language and ABI (`N6`),
`R8` the control model (`N7`), `R9` the multi-channel bus (`N2`), `R10`
modulation sources (`N11`), and `R11` the sequencer target (`N3`).

**Then the review (`REVIEW.md`) found three bugs the gate could not see** -- a
description's derived control bindings were silently dropped (`F1`, now `D19`), a
chain stage met the previous stage's *input* width instead of its output (`F2`),
and a region binding skipped the float-only check for shorthand controls and for
`:shared` (`F3`) -- plus two smaller items (`F4` linker lexical scope, `F5`
portable counter arrays) and one missing containment case (a stereo bus with one
runaway channel). All are fixed with regression checks, each verified to fail
before its fix (`R5`), and a follow-up nit closed the mirror of `F3` (the region
rule now reads a control's type from *both* its parameter and its control port).
The gate is green again. The review fixes are in `134920f`; **only the `F3` mirror
hardening is uncommitted**.

Nothing is in progress. The next step is a new plan, not another phase of this one.

**What R7–R11 leave settled:** a definition returns a scalar or a tuple and never
writes the caller's buffers; `with-buffers` is the low-level region surface only
(`region-buffers`/`stereo-region-buffers`, `call_fixture`'s region callees, the
`composition` region tests); a process's input and output widths are independent,
with `:channels` meaning the *output* width wherever a host reads it; a control's
binding is a compile option, with a *derived* definition carrying its own under
`:options :control-bindings` so `ir/lower-process` needs no option threading; and
the post-mix bus is **one** processor over the pooled frame, so a stage is an
ordinary function of its parameters (a mono stage is lifted per lane, one call
site each) — a cross-channel or widening stage is a tuple-typed function, and
there is no per-channel instance anywhere; and the sequencing layer renders
through the `RenderTarget` protocol, so it never reads a target's representation
(a pool and a live instrument are both targets, and a live instrument is a record,
not a bag of keys).

**Verification discipline, now settled:** the running Shadow watcher recompiles
ordinary function/`def` changes on save; a following
`omkamra.dev.frontend/recompile!` reporting `0 compiled` means it is already up
to date, not stale. A clean rebuild (stop `:on-demand-http`, remove
`.shadow-cljs`, `run-all!`) was needed exactly once, for the `R6b` change to the
`dsp.clj` macro itself, because Shadow does not invalidate a build for a
macro-transitive dependency (root `T6`). Do not reach for it otherwise.

**Open environmental notes:** development JVM is running on port 33097 (the
cleanest way through a macro/lowering edit is a restart when a reload artifact
appears — and after editing `omkamra.dsp.ir.lowering` or `omkamra.dsp.instance`,
reload `omkamra.dsp.ir`/`omkamra.dsp.instance` with them so the facade's
`defalias` identity tests do not fail); the
browser arms of `run-all!` work in this sandbox. No `omkamra` local roots are
active in `deps.edn`, so no host mount is needed.
