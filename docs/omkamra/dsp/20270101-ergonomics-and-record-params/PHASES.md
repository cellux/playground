# Phases

This file turns [`PLAN.md`](PLAN.md) (the milestone specification) into an
ordered set of implementable, independently testable phases.

## Rules

- Progress is recorded separately in the append-only [`DIARY.md`](DIARY.md).
- Design decisions that stay in force across phases live in [`DECISIONS.md`](DECISIONS.md).
- A finished phase does not change once complete.
- Fleshing out the phases is the implementing agent's responsibility after a
  thorough analysis of `PLAN.md`.
- Every phase's gate is the relevant project suite green, plus `clj-kondo` and
  `cljfmt` clean on touched paths (`RULES.md` `R4`). Phases that add or change a
  check prove it can fail (`R5`).

## Ordering rationale

The plan numbers its sections by topic, not by dependency. Two ordering
constraints decide the sequence below:

- §3.5 (ordinary `def` constants) and §3.6 (unsigned 32-bit literals) are
  front-end scalar plumbing that later record-parameter and `:data`-view work
  reads (`:init`/`:size`, `case` keys, array sizes). They come first, and they
  share the int32 normalization helper.
- §3.1 (recursive `dsp/defstruct`) is a prerequisite for §3.2 (record parameters)
  and §3.9 (typed `:data` views), so it precedes both.

§3.3, §3.4, §3.7 and §3.8 are additive language/IR features that no later phase
depends on structurally, so they can land early and independently; they are also
what the §3.11 XMP refactor consumes. §3.11 comes last because it exercises all
of the above, and §3.12 (tooling/docs) is woven through every phase and finished
at the end.

## P0 — Phase breakdown *(this file)*

Analysis of `PLAN.md`, the affected namespaces, and the verification gates.

## P1a — Unsigned 32-bit literals (§3.6) *(done)*

- §3.6: one int32 normalization helper (`numbers/int32`, `int32-in-range?`),
  used by `ir/lowering.cljc` and `descriptor/normalize-initializer`; accept
  `[-2147483648, 4294967295]`, reject outside it with `:invalid-definition`.
- Shared refusals for the range, and an interpreter/JVM vector for the signed
  value each spelling names.

**Gate (met):** JVM suite green; refusals run in both worlds.

**Still owed for P1a:** an operator-vector that reaches JavaScript and Wasm.

## P1b — Ordinary `def` scalar constants (§3.5) *(done)*

Ordinary `def` scalar constants (`:int`, `:float`, `:boolean`) captured in value
position on JVM, CLJS, and SCI; `:dsp/dependencies` as `{:dsp/kind :constant …}`
maps that survive `carried-definitions`; resolution and substitution in every
scalar-constant position; rejection of non-scalars, call-head position,
`update-field!` `f` position, and `set!` targets. Interlocks with §3.7.

**Gate (met):** `run-all!` green (499/3,944 JVM, 94/94 page); `tests/constants.clj`
covers non-scalar, out-of-range, `set!`-target, and unknown-local refusals, and
`case`/`dotimes`/`:init`/`:size`/array/`nth`/`while`-bound constants on
interpreter and JVM (JS/Wasm lowering) and through SCI source. The ClojureScript
half resolves a `.cljc` value symbol through `(:ns &env)` and is verified in the
browser by the source-equivalence and reference-instrument checks; integral
floats in a top-level SCI `def` are recovered from their source text. R5 failures
were shown for the int32 range check and the ClojureScript resolution. A latent
P2 `dotimes` bug (`:max-iterations` placed before the body) was exposed and fixed.

**Only remaining:** `dsp/defstruct` field `:init`/`:size` constants wait for P6's
struct `:resolution`; see `DECISIONS.md` D1 for why a constant is a captured
value.

## P2 — Control-flow forms (§3.3) *(done)*

`when`, `cond`, `case`, `dotimes` as built-in DSP front-end forms lowering to
existing IR. Refusals for value-position `when`/`dotimes`, empty `cond`/`case`,
non-`:boolean` tests, missing `:else`, duplicate `case` keys after int32
normalization, and mutation of a `dotimes` index.

**Gate (met):** JVM suite green (472/3,847); the operator-vector partition
assertion passes; forms added to `linker/language-symbols` and
`harness/vectors/structural-forms`; `tests/control.clj` covers the behaviours.

**Still owed for P2:** browser (JS/Wasm) value coverage; the JVM test only
compiles the IR for those targets.

## P3 — `:void` helper return type (§3.4) *(done)*

`{:return-type :void}` on non-process helpers; `lower-call` emits a void call in
statement position; value-position `:void` calls refused; `inline-call` handles
`:void`; `DSP-T9` diagnostic names the callee.

**Gate (met):** JVM suite green (476/3,862); `:void` calls in tail/`if`/`when`/
`cond`/`case`/`while`/`dotimes`/`do` run on interpreter and JVM, and lower for JS
and Wasm; `DSP-T9` marked superseded. `with-buffers` was also adapted, because a
void call no longer carries its call node as the fragment value.

**Still owed for P3:** a browser check that *runs* a `:void` helper on the JS and
Wasm targets (the JVM test only compiles them).

## P4a — Derived builtins (§3.8, builtins half) *(done)*

`quot`, `bool->int`, `bit-test`, `bit-set`, `bit-clear`, and the `:int` `clamp`
overload; fix `lower-builtin-derived` to resolve the overload by the lowered
arguments' actual types. Vector cases for the new operators and an int `clamp`
case, plus hand-pinned edge cases (D12 quotient guards, bit 31).

**Gate (met):** JVM suite green (477/3,888); the vector partition assertion
passes and the new vectors agree on interpreter and JVM at `:f32` and `:f64`.

**Still owed for P4a:** the browser run that proves the new vectors agree on
JavaScript and Wasm.

## P4b — `update-field!` state shorthand (§3.8, shorthand half) *(done)*

`(update-field! rec [selectors…] f & args)`, with `f` treated as a callable head
by capture, `external-dependencies`, `call-sites` and `rewrite-calls`; selector
index expressions evaluated once; `:constant true` records rejected. Register in
`linker/language-symbols` and `harness/vectors/structural-forms`.

**Gate (met):** JVM suite green (484/3,910); `update-field!` evaluates dynamic
record indices once and rejects constant records; `f` capture/rewrite tested on
an aliased helper (its `:dsp/dependencies` and link-graph entry pinned). The R5
failure was shown by removing the index pre-binding.

**Still owed for P4b:** browser (JavaScript/Wasm) runtime coverage;
`tests/update_field.clj` only compiles the IR for those targets. The `:dsp/dependencies`
constant walker P1b adds must not capture `update-field!`'s callable `f`.

## P5 — User macro expansion (§3.7) *(done)*

Scope-aware user macroexpansion in `capture/capture-function` *after* float
boxing and *before* dependency/constant collection; `macroexpand-step` callbacks
for JVM, CLJS, and SCI; bounded depth.

**Gate (met):** `run-all!` green (507/3,965 JVM, 94/94 page); `tests/macros.clj`
covers DSP-form expansions, a boxed float argument, built-in precedence, the
64-step depth cap, unsupported special forms, the ClojureScript analyzer
resolution, and SCI. The ClojureScript half is verified in the browser by the
reference-instrument check (`reference-synth` expands its own `bipolar` macro).
R5 failures were shown for the depth cap and for the unsupported-special-form
diagnostic. A Shadow macro-cache staleness (`T6`) was cleared with
`clean-build!`.

## P6 — Recursive `dsp/defstruct` composition (§3.1) *(done)*

`dsp/defstruct` captures `:resolution` and emits `:dsp/dependencies`; nested
`:struct` fields resolved recursively by the linker; cycle detection;
`:struct-name` preserved through normalization/lowering.

**Gate (met):** `run-all!` green (517/3,999 JVM, 94/94 page, 62/62 js, 65/65
wasm, 369 cases, 0 gaps); `tests/structs.clj` covers cross-namespace nesting,
an inline nested record, a constant field `:init`, cycles, a missing nested
struct, the SCI path, and the ClojureScript analyzer-alias resolution; cycles
refused.

**Still owed for P6:** the `:struct` references in `:params` (`{:name p :struct
s}` / `{:name vs :struct [s]}`) and `:process :data`, which the plan's §3.1 lists;
they have no schema or lowering meaning until P7 (record parameters) and P8
(typed data views), so they are collected with those phases.

## P7 — `defstruct`-typed record/record-array parameters (§3.2) *(done)*

Demand-driven top-down specialization; `:struct s` / `:struct [s]` params;
`record-at`; nested sub-record arguments; 2- and 4-arg `copy-record!`; the
lowering restrictions that keep `state-base = 0`; `ir/inline` rebasing guard;
migration of `^:process-scoped`.

**Gate (met):** `run-all!` green (533/4,034 JVM, 94/94 page, 62/62 js, 65/65
wasm, 369 cases, 0 gaps); `tests/sharing.clj`'s six tests and the testbed's
sharing checks now take `:struct` parameters; zero `^:process-scoped`
*annotations* remain in `src/omkamra/dsp`.

**Note.** The compiler's *support* for `^:process-scoped` stays: `omkamra.xmp`
still uses it, and the plan removes the support only after xmp migrates (§3.2
step 3, P10/P11). What is gone from dsp is every annotation and every fixture
that borrowed entry state by name.

## P8a — Typed `defstruct` views over `:data` regions, the compiler half (§3.9) *(done)*

`omkamra.dsp.layout` (`defstruct`, `region-layout`, `region-stride`,
`field-index`, re-exported from `omkamra.dsp`); `:struct` on `DataSource`
(schema, capture, linker resolution, leaf/region-type validation);
`data-field`/`data-field-set!` lowering to `:data-load`/`:data-store`; the
`.clj-kondo` hook registration.

**Gate (met):** JVM suite green (544/4,074); `tests/struct_data.clj` covers the
layout, the re-export, the `:dsp/dependencies` entry, interpreter/JVM reads at
`:f32` and `:f64`, nested/array-field reads, writes, and the five refusals;
JavaScript and Wasm lower. `clj-kondo` and `cljfmt` clean.

## P8b — Browser runtime checks for `data-field` (§3.9) *(done)*

A testbed fixture reads and writes a struct-typed `:data` region on JavaScript
and Wasm, compared with the interpreter, with `"JavaScript "`/`"Wasm "` row-name
prefixes so `suites/coverage` stays `:total? true`. This is the runtime half of
"all four targets read/write struct-typed `:data`". The shape is declared with
`omkamra.dsp.layout/defstruct`, so the page exercises its `:cljs` self-macro.

**Gate (met):** the two page rows pass (`JavaScript struct-typed data region`,
`Wasm struct-typed data region`); the testbed build compiles.

## P8c — XMP record-index packing (§3.9) *(done)*

Shared `:data` layout structs in `omkamra.xmp.state` (requiring only
`omkamra.dsp.layout`); the packer's field vectors derived from them; the
kernel's `:data` regions declared `:struct` and read through `data-field`;
`:subinstrument-offset` and a pattern's track offsets as record indices
(`header-version` 8 → 9); `omkamra.xmp.module`'s malli schema made Clojure-only;
the `D77` dependency check.

**Gate (met):** XMP JVM suite green (**202/3,764**); `cljs-require-closure` of
`omkamra.xmp.pack` is `{omkamra.xmp.pack omkamra.xmp.module omkamra.xmp.state
omkamra.dsp.layout}` — no `malli`/`squint`/`sci`/`omkamra.dsp.compiler`; the
kernel compiles for `:interpreter`, `:jvm`, `:js` and `:wasm` (both variants);
the `:omkamra.xmp` browser build compiles with 0 warnings; `clj-kondo` and
`cljfmt` clean. The DSP `run-all!` is unaffected (no `omkamra.dsp` source
changed).

## P9 — ABI-neutral state field reader (§3.10) *(done)*

`omkamra.dsp.instance/record-offsets` and `state-reader`, lifted from
`omkamra.xmp.tests.instance` with primitive arenas, uniform booleans, no
reflection; `omkamra.xmp.tests.instance` and `kernel_test.clj` delegate.

**Gate (met):** JVM suite green (549/4,096) and the XMP JVM suite green
(199/3,745); zero reflection warnings with `*warn-on-reflection* true`; the
interpreter and JVM artifacts *and* instances covered at both precisions;
`run-all!` green (page 96/96, js 63/63, wasm 66/66). `tests/instance.clj` covers
all-float and mixed arenas, scalar state, single records, record arrays, nested
structs inside a record array, array fields, boolean slots, an unknown field,
and instance independence.

## P10 — `omkamra.xmp` proving refactor (§3.11)

All 146 `^:process-scoped` helpers become record/record-array params; magic
numbers become `def` constants; control flow simplified; duplication collapsed;
`omkamra.xmp.state` extracted.

**Gate:** XMP JVM suite green; zero `^:process-scoped`; corpus parity against a
fresh-JVM pre-refactor baseline; browser build + `D77` check; compile-time and
artifact-size measurement.

P10 is worked in sub-phases, one testable slice each (as P7 and P8 were). The
ordering matters: a helper may only take a `:struct` parameter once the entry's
`:state` declares that shape, so the shapes come first.

### P10a — `:state` shapes in `omkamra.xmp.state` (§3.11 step 1, shapes) *(done)*

`player-state` and `voice-state`, defined with
`omkamra.dsp.layout/defstruct` beside the `:data` shapes (their field vectors
moved verbatim, comments included); the kernel's `:state` now declares
`{:name player :struct state/player-state}` and
`{:name voices :size 192 :struct state/voice-state}`. This is the prerequisite:
the linker matches a record passed to a `:struct` parameter by the *entry's*
`:struct-name`, so an inline `:fields` entry state could never satisfy one.

**Gate (met):** the ABI's record fields are byte-identical to the pre-change
snapshot (only `:struct` is added to each record entry); `record-offsets` agree
on interpreter and JVM; XMP suite green **202/3,764**; the `:omkamra.xmp`
browser build compiles (176 files, 5 compiled, 0 warnings); `clj-kondo`/`cljfmt`
clean. `state.cljc` still requires only `omkamra.dsp.layout` (`D77`).

### P10b — nested `lfo-state` shapes (§3.11 step 1, nesting) *(done)*

`lfo-state` (the shared `phase`/`rate`/`depth`/`type` plus the recall `memory`,
`D6`) is defined in `omkamra.xmp.state`, and `voice-state` embeds
`vib`/`trem`/`panb`/`insvib` as nested `lfo-state` sub-records; `insvib-sweep`
stays a field of the voice. The 46 flat field accesses in `voices.cljc` became
`(get-field voices chn :vib :phase)`-style paths. No test key path needed to
change: the suite reads `:voices.final-period`/`:row-pos`/`…filter-cutoff`, not
an LFO field.

**Gate (met):** XMP suite green **202/3,764**; `:omkamra.xmp` browser build
compiles (176 files, 7 compiled, **0 warnings**); `clj-kondo`/`cljfmt` clean;
`record-offsets` 227 → 229 leaves (the two spare `memory` cells, `D6`).

**Still owed for P10b:** `filter-state`. Its fields are heterogeneous (the
`xc->filter` configuration, `libxmp_filter_setup`'s coefficients, and the two
poles per side), so its shape is its own decision; it is folded into P10f, where
the `filter-side` state update is deduplicated.

### P10c — record parameters for `voices`, `sequencer`, and `mixer` (§3.11 step 2) *(done)*

All 143 `^:process-scoped` helpers take the entry's `player` record and/or its
`voices` record array as explicit `:struct`/`[:struct]` parameters, and every
call site — including the kernel's — forwards them. The plan's split by
namespace did not survive the call graph: `{voices, sequencer}` is one
strongly-connected component (321 internal calls) and mixed
`^:process-scoped`/record-parameter calling is refused in both directions, so
those two namespaces had to land together (124 helpers); `mixer` is a closed
component of its own (18). The conversion passes the **root records**, not
sub-records; `§3.11` step 5's `lfo`/`voice` projections are P10f (`D7`).

**Gate (met):** XMP suite green **202/3,764**; zero `^:process-scoped`
annotations in `src/omkamra/xmp`; `:omkamra.xmp` browser build compiles (176
files, 0 warnings); `clj-kondo`/`cljfmt` clean. It exposed and required the
`:jvm` lowering fix recorded in the DIARY (`P10c: the JVM record-parameter
argument-fragment fix`).

### P10d — `mixer.cljc` record parameters (§3.11 step 2)

Folded into P10c: `mixer` is a closed call-graph component and landed in the
same pass.

### P10e — `voices.cljc` record parameters (§3.11 step 2)

Folded into P10c, for the same reason (`{voices, sequencer}` is one component).

### P10f — magic numbers, control flow, duplication (§3.11 steps 3–5)

Includes the deferred `filter-state` shape (P10b) and the `filter-side`
deduplication.

### P10g — the P10 gate (§3.11, §5)

Corpus parity against a fresh-JVM pre-refactor baseline (`XMP-T11`);
`dsp/compile` time and JS/Wasm artifact size before and after; the browser
`D77`/`cljs-runtime` check; zero `^:process-scoped`.

## P11 — Tooling, docs, and final gate (§3.12, §5)

`.clj-kondo` hooks updated; supersessions marked (`DSP-T9`, `DSP-T10`);
`ARCHITECTURE.md` and `src/omkamra/xmp/AGENTS.md` updated; whole-project gate.
