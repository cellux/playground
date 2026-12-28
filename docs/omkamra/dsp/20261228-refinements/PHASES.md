# Implementation phases

This document turns [`PLAN.md`](PLAN.md) (the milestone specification) into an
ordered set of implementable, independently testable phases.

## Purpose and rules

- **Ordered, independently testable slices:** Each phase states its goal,
  dependencies, scope, and verification checks so it can be implemented and
  verified on its own.
- **Completed phases are frozen:** Once a phase is finished, its specification
  does not change except for its status line.
- **Separate concerns:**
  - Progress is recorded separately in the append-only [`DIARY.md`](DIARY.md).
  - Design decisions that stay in force across phases live in
    [`DECISIONS.md`](DECISIONS.md).
- **Written ahead of the work:** It is the role of the implementing agent to
  flesh out the phases below after a thorough analysis of `PLAN.md` and the
  current tree.

Status vocabulary: **done**, **partial**, **open**. A phase is frozen once
`done`.

The plan's own recommended order is: quick low-risk cleanups (`N4`, `N5`, `N8`,
`N9`, `N10`) → front-end (`N1`) → core language/ABI (`N6`, `N7`) →
host/instrument/sequencing (`N2`, `N11`, `N3`). This document keeps that order
and splits `N1` and `N6` into independently testable sub-phases.

---

## R0 — Baseline and phase scaffolding

- **Goal:** a green baseline on the unmodified tree and a load-bearing
  definition of each later phase.
- **Dependencies:** none.
- **Scope:** start the dev JVM (`R1`), read `AGENTS.md`/`RULES.md`/`TRAPS.md`
  for the project, and run `omkamra.dsp.tests.suite/run-jvm` (and `run-all!`
  once, for the browser arms) as the reference result every later phase is
  compared against.
- **Verification:** `run-jvm` reports `0` failures and `0` errors; the recorded
  counts name the baseline.
- **Status:** **done** — `run-jvm`: 386 tests / 3400 assertions / 0 failures /
  0 errors, 6 budgets met.

---

## R1 — Drop `:evaluator :native` from the public API (`N4`)

- **Goal:** no public `:evaluator` option and no `:native` evaluator method; SCI
  is the only string front end.
- **Dependencies:** R0.
- **Scope:**
  - Remove `(defmethod source/evaluate :native …)` from `src/omkamra/dsp.clj`
    (and the now-unused `load-string` reference).
  - `src/omkamra/dsp/source.cljc`: drop `:evaluator` from `front-end-options`;
    reject an explicit `:evaluator` with `:dsp/error :unsupported-option`
    *before* `descriptor/validate-options`; simplify `source/compile :source` to
    always evaluate with SCI (retaining lazy `requiring-resolve` on the JVM);
    update docstrings.
  - Move the `load-string` reader helper into `harness/conformance.clj`
    (new native-equivalence builder).
  - `src/omkamra/dsp/tests/reference.clj`: compare SCI against the
    harness-supplied `reference-voice` or the new native helper.
  - `src/omkamra/dsp/harness/equivalence.cljs`: drop `:evaluator :sci`.
- **Verification:** `(dsp/compile "…" {:definition 'f :evaluator :native})`
  throws `:dsp/error :unsupported-option`; no `:evaluator` in `front-end-options`
  or `dsp.clj`; conformance/reference equivalence still cross-check JVM reader
  and SCI; `run-jvm` green.
- **Status:** **done**.

---

## R2 — Drop `process-checked!` / `process-unchecked!` re-exports (`N5`)

- **Goal:** the JVM-only raw lifecycle functions are reachable only through
  `omkamra.dsp.instance.jvm`, so `dsp.clj` exposes the same lifecycle names as
  `dsp.cljs`.
- **Dependencies:** R0.
- **Scope:**
  - Remove the two `defalias` entries and the unused `instance-jvm` require from
    `src/omkamra/dsp.clj`.
  - Repoint every call site at `omkamra.dsp.instance.jvm`:
    `harness/bench.clj`, `tests/jvm.clj`, `tests/automation.clj`.
  - `tests/process.clj`: assert the functions live on
    `omkamra.dsp.instance.jvm` and are **absent** from `omkamra.dsp`.
- **Verification:** `(ns-publics 'omkamra.dsp)` has no `process-checked!` /
  `process-unchecked!`; both remain on `instance.jvm`; `run-jvm` green.
- **Status:** **done**.

---

## R3 — Drop the packed `[{:params …} body]` shape (`N8`)

- **Goal:** `dsp/defn` / `dsp/fn` accept only the shorthand and map-spec shapes;
  the packed shape fails with `:invalid-definition`.
- **Dependencies:** R0.
- **Scope:**
  - `capture/capture-function`: remove the packed branch; `body-parent` is
    always the definition form.
  - `source_reader.cljc`: simplify the `body-parent` contract and its docstring.
  - Migrate the 8 usages (`harness/fixtures.clj` ×2, `tests/ir.clj` ×5,
    `tests/source_reader.clj` ×1).
  - Update `dsp/defn` / `dsp/fn` docstrings.
- **Verification:** a packed definition fails with `:invalid-definition`; the
  shorthand and map-spec forms still capture identically; `run-jvm` green.
- **Status:** **done**.

---

## R4 — Rename the language form `field` → `get-field` (`N9`)

- **Goal:** the record-field reader matches `set-field!`.
- **Dependencies:** R0.
- **Scope:**
  - `linker/language-symbols`, `ir/lowering.cljc`, `harness/vectors.cljc`
    (`structural-forms`), `tests/memory.clj`, and every error message/docstring
    naming `field` as an operator.
  - Keep keyword shorthand `(:x rec)` and `aget`/`aset` unchanged.
- **Verification:** `(get-field rec :x)` and `(:x rec)` agree on all four
  targets; `(field rec :x)` is rejected as an unknown definition; the vector
  partition check against `linker/language-symbols` passes; `run-jvm` green.
- **Status:** **done**.

---

## R5 — Rename `instrument/with-effect` → `with-bus-effect` (`N10`)

- **Goal:** the post-mix stage name states that it attaches to the bus, not to
  voices.
- **Dependencies:** R0.
- **Scope:** rename in `instrument.cljc`; update callers/tests
  (`examples/reference_synth.cljc`, `harness/fixtures.clj`,
  `tests/reference.clj`, docstrings).
- **Verification:** no `with-effect` symbol remains under `src/omkamra/dsp/`;
  `run-jvm` green.
- **Status:** **done**.

---

## R6 — `&env` resolution, automatic `:dsp/dependencies`, opt-in registry (`N1`)

`N1` is large; it splits into four ordered, independently testable phases.

### R6a — Definition-site resolution from `&env`

- **Goal:** `dsp/defn` / `dsp/fn` capture the right alias/refer snapshot under
  ClojureScript macroexpansion, not only under JVM `*ns*`.
- **Dependencies:** R0.
- **Scope:**
  - `dsp.clj` (and the SCI macro path): when `(:ns &env)` is present, read
    `:name`, `:requires` (alias → target ns, excluding `:require-macros`-only and
    self), and `:uses` (referred → qualified); otherwise keep `*ns*`.
  - Feed the same two maps into `capture/capture-function` /
    `capture/capture-struct`.
  - Complete `capture/capture-function`'s `:resolution` from `:state[i] :next`,
    `:state[i] :struct`, and struct-typed `:return-type` as well as `:body`.
- **Verification:** a CLJS-side capture resolves alias/refer callees; descriptor
  equivalence across JVM and SCI unchanged; `run-jvm` + browser equivalence
  green.
- **Status:** **done**. `dsp.clj` reads `(:ns &env)` when present (CLJS) and
  `*ns*` otherwise (JVM/SCI); `capture/capture-function` now also draws
  `:resolution` from `:state[i] :next`, `:state[i] :struct`, and struct
  `:return-type`. Browser-verified with a clean Shadow rebuild: the gate is
  green. Note the coupling discovered here: the CLJS analyzer's `:uses` does
  not see the library's `#?(:clj …)` refers, so R6c had to land with R6a.

### R6b — Automatic `:dsp/dependencies` and linker support

- **Goal:** a captured definition names its external callees/structs so a
  compiler can reference them statically; the linker consumes struct entries.
- **Dependencies:** R6a.
- **Scope:**
  - After capture, compute external callee/struct symbols (call heads in
    `:body`/`:state :next`, `:struct`, struct `:return-type`), excluding
    language symbols, lexical bindings, field-access heads, `:state` names, and
    self-references.
  - Emit `(assoc '<descriptor> :dsp/dependencies {…})` — `#'sym` on the JVM,
    bare `sym` on CLJS — or the plain quoted descriptor when empty.
  - `linker/as-definition`: strip `:dsp/dependencies` before
    `descriptor/normalize`; partition definitions into `:functions` / `:structs`;
    consult `:structs` in `resolve-structs` / `resolve-return-struct`.
  - `source/link-definition` merges `:library` entries into `:definitions`; pass
    `:library` in `source/compile :source`; `harness/equivalence.cljs` passes it
    explicitly.
  - `descriptor/normalize`: keep the pre-strip schema accepting Vars.
- **Verification:** static `.cljs` cross-namespace calls link without manual
  `:definitions`; a misspelled/unrequired helper fails at compile time;
  dynamic source strings with `{:library …}` succeed on JVM and browser and fail
  cleanly without it; `run-jvm` + equivalence green.
- **Status:** **done**. `linker/external-dependencies` computes a captured
  definition's external callees (body and `:next` call heads) and structs
  (`:struct` states, record `:return-type`), excluding language symbols, lexical
  bindings, field-access heads, and self-references. `dsp/defn`/`dsp/fn` emit
  `(assoc 'descriptor :dsp/dependencies {id ref})` — `#'sym` on the JVM, the bare
  namespace-qualified symbol under ClojureScript — or the plain quoted
  descriptor when there is nothing to name. `descriptor/normalize` and
  `linker/as-definition` strip `:dsp/dependencies`; the linker partitions
  `:definitions`/`:library`/carried entries into functions and structs and
  consults the struct index in `resolve-structs`/`resolve-return-struct`;
  `source/compile :source` merges `:library` into the supplied definitions.
  Regression tests: `captured-definitions-name-their-external-dependencies`,
  `a-cyclic-captured-definition-fails-at-link-time`,
  `external-dependencies-exclude-locals-and-field-access`,
  `a-supplied-struct-is-inlined`.

### R6c — Portable library requires + kondo hook

- **Goal:** CLJS sees the emitted symbol refs, and the linter understands
  `dsp/defn` bodies.
- **Dependencies:** R6b.
- **Scope:** move cross-namespace `:require`s in
  `library/{control,delay,effect,filter}.cljc` out of `#?(:clj …)`; update
  `.clj-kondo/hooks/dsp.clj` to treat referenced symbols in `dsp/defn`/`dsp/fn`
  bodies as real references.
- **Verification:** `clj-kondo --lint src/omkamra/dsp` reports no false
  unused-var/ns warnings on the updated library files.
- **Status:** **done**. The cross-namespace `:refer`s in
  `library/{control,delay,effect,filter}.cljc` are now unconditional, so the CLJS
  analyzer records them in `:uses` and alias/refer calls resolve (this is what
  made R6a browser-green). The inline
  `#_{:clj-kondo/ignore [:unused-namespace :unused-referred-var]}` annotations
  are gone: the `dsp/defn`/`dsp/fn` hook now emits the body's forms as a vector
  carrying `:clj-kondo/ignore true`, so clj-kondo resolves the symbols the body
  references (marking the `:refer`s used) without reading the DSP data as a
  call. `clj-kondo` is clean with no ignores.

### R6d — Decouple `library_registry` and accept descriptors in `synth`

- **Goal:** the registry is opt-in, and a synth voice may be a descriptor map
  without pulling the whole library into a build.
- **Dependencies:** R6b, R6c.
- **Scope:**
  - Remove the unconditional `library-registry` require from `dsp.cljs` and the
    lazy `library-definitions` from `dsp.clj`; default the browser resolver to
    empty.
  - Keep `library_registry.cljc` as a leaf opt-in used by `library/doc.clj`,
    tests, harness equivalence, and explicit `:library` callers.
  - `synth/normalize-voice` accepts `:function` descriptor maps;
    `synth/runtime-config` stores only the qualified symbol id in
    `:runtime :voice-definition`.
- **Verification:** a static `.cljs` build calling only one library namespace
  does not pull the registry; a descriptor-map voice bundles on JVM and CLJS
  without `:definitions`; `run-jvm` + browser equivalence green.
- **Status:** **done**. `dsp.cljs` no longer requires
  `omkamra.dsp.library-registry` and its default resolver is empty; `dsp.clj` no
  longer lazily loads `library-definitions` for `compile` (the registry is an
  opt-in leaf, used by `library/doc.clj`, tests, and harness equivalence).
  `synth/normalize-voice` accepts a `:function` descriptor map, and
  `synth/runtime-config` stores only the qualified id in `:voice-definition`, so
  `:runtime` is pure EDN. Adopting the empty resolver exposed two carriers that
  had relied on it: `instrument.program/chain-effect` now puts the folded effect
  in the derived bus's `:dsp/dependencies`, and a served payload replaces a JVM
  Var dependency with its symbol (`conformance/dependency-symbols`), which
  `capture/carried-definitions` passes over for the resolver. A regression test
  (`a-descriptor-voice-is-accepted-and-the-runtime-names-only-its-id`) covers the
  descriptor voice. The 16 `:infer-warning`s the testbed build emitted are fixed
  with `^js` hints.

---

## R7 — Tuple values and boundary I/O unification (`N6`)

`N6` is core-language work and splits by layer. Each sub-phase must keep the
four-target parity and the vector/refusal partitions intact.

### R7a — Tuple syntax, types, capture and reader

- **Goal:** `[e0 e1 …]`, `let` tuple destructuring, and `(nth t i)` are captured
  and lowered to a canonical `{:type :tuple :count n :element :float}`.
- **Dependencies:** R0.
- **Scope:** `capture.cljc`, `source_reader.cljc`, `descriptor.cljc`
  (`SourceForm`), `linker/language-symbols`, `harness/vectors.cljc`
  (`structural-forms`), plus the shorthand `[:tuple n :float]` in map-specs.
  Refuse `[]`; bounds-check constant `nth`; reject non-constant index.
- **Verification:** tuple construction/destructuring/`nth` lower and run on all
  four targets; empty tuple and bad index fail with `:invalid-definition`.
- **Status:** **done**. The descriptor accepts the shorthand `[:tuple n :float]`
  (and the canonical `{:type :tuple :count n :element :float}`) in `:params` and
  `:return-type`, normalizing to the canonical map. The linker lowers a
  tuple-typed `:return-type` to the same multi-output `:record` product a named
  struct uses, with anonymous integer fields, *before* `descriptor/normalize`
  (so it validates the shorthand itself); a tuple-typed *parameter* is accepted
  but its passing convention is R7c's. Lowering gains `lower-tuple-value` (a
  vector literal, empty refused), `lower-nth` (a constant, in-range lane
  projection of a `let`-bound tuple), and a `let`-destructuring rewrite that
  binds a temporary and each pattern name to one `nth` read. `inline` names a
  tuple's split locals through `lowering/path-label`. `nth` joined
  `linker/language-symbols` and `harness/vectors/structural-forms`. Catalog cases
  `:tuple-destructuring` and `:tuple-nth` carry it to all four targets; refusals
  `:refuse-tuple-empty|-nth-index|-nth-nonconstant|-count|-element` pin the
  failures. Full gate green (JVM 394 / 3438; page 81/81; JS/Wasm 58/58;
  parity 345 / 0 gaps).

### R7b — `if` producing tuples/records

- **Goal:** `lower-if` joins matching tuple/record branch shapes into an
  allocated lane/slot target.
- **Dependencies:** R7a.
- **Scope:** `ir/lowering.cljc:lower-if`; mismatched widths/elements fail with
  `:invalid-definition`/`:invalid-ir`.
- **Verification:** `(if open (voice …) [0.0 0.0])` lowers on all targets;
  mismatched branches refuse.
- **Status:** **done**. `lower-if` joins matching tuple/record branch shapes on a
  per-leaf basis: one scalar join local per leaf, declared before the `if` and
  assigned in each branch (the branch's record value is materialized into a
  scope-local record binding first, so a tuple-returning *call* is a branch too),
  and a `:record` value built from the join locals afterward. Mismatched leaf
  paths/types fail with `:invalid-definition`; a scalar-vs-tuple mismatch already
  fails in `branch-type`. Catalog case `:tuple-if` (literal branches) and the
  refusal `:refuse-tuple-if-mismatch` carry it to all four targets; the
  call-branch shape is pinned by `if-producing-a-tuple-joins-its-branches`. Gate
  green (JVM 395 / 3448; page 81/81; JS/Wasm 58/58; parity 347 / 0 gaps).

### R7c — Out-slot calling convention and callee fusion

- **Goal:** tuple/record-returning `:process` callees write into caller-owned
  out-slots (zero heap allocation); they stay callable rather than forced inline.
- **Dependencies:** R7a, R7b.
- **Scope:** `ir/inline.cljc:uncallable-definition?`; `:jvm`, `:js`, `:wasm`
  callee signatures carry an `out-base` alongside the state/scratch pointer;
  `:interpreter` returns the value directly. `:entry :function` stays inlined.
- **Verification:** a called stereo voice is not inlined
  (`ir/uncallable-definition-ids`, call-partition count); four-target parity.
- **Status:** **done**. A record/tuple-returning definition lowered for a
  *process* artifact appends one "out-slot" state entry per leaf to its own state
  and writes the returned lanes there instead of returning a value; the call site
  reads them back as `:state-load`s of its partition and builds the `:record`
  value. The callee therefore needs no multi-value ABI: the out-slots are
  ordinary state, so `:interpreter`, `:jvm`, `:js`, and `:wasm` all carry them
  unchanged — only the callee *descriptor* changed (the method returns nothing),
  and `:jvm`/`:wasm` read `(seq (:out-slots definition))` for that.
  `ir/inline/uncallable-definition?` now treats a record return as callable when
  the definition has out-slots (so a function artifact, no arena, and a
  scratch-using definition both still inline); `module-state-sizes` counts the
  out-slots, and a definition that asks to inline but has out-slots is not copied.
  `multi-output-module-composition` and `tuple-returning-module-composition`
  assert the callee stays a call. Gate green (JVM 395 / 3450; page 81/81; JS/Wasm
  58/58; parity 347 / 0 gaps).

### R7d — Boundary-only buffer I/O and combinator simplification

- **Goal:** the top-level `:entry :process` wrapper owns frame I/O; voices and
  effects return tuples/scalars, and `:void`/`with-buffers` branches leave
  `comb/guard`, `comb/poly`, and the reference synth.
- **Dependencies:** R7a–R7c.
- **Scope:** `comb/guard`, `comb/poly` return `[0.0 …]`/sum component-wise;
  `comb/unison`/`mix`/`sum`/`through` are tuple-aware; scope `with-buffers` to
  the `region-buffers` low-level fixture; migrate `reference_synth.cljc` to
  return `[left right]`. Keep raw `buffer-load`/`buffer-store` for
  bounds/offset access (`:refuse-memory-buffer-index`, `tests/memory.clj`,
  `region-buffers`).
- **Verification:** stereo voices compose with all combinators; guard/poly have
  no `:void` special cases; `:refuse-memory-buffer-index` and `region-buffers`
  stay green; `run-jvm` + parity green.
- **Status:** **done.**

  *Boundary output (first half).* `lower-process` owns multi-channel output for
  a tuple/record-returning body: the channel count follows the return's leaf
  count, and each lane is stored to `output[ch][frame]` (a scalar body keeps the
  one-channel sugar; a `:void` body still writes its own).

  *Tuple parameters (the passing convention).* A tuple-typed parameter is passed
  as its **flattened lanes**: `ir/lowering`'s `flat-params` gives the callee one
  ABI parameter per element (`t$0`, `t$1`, …), the call site flattens a tuple
  argument into those lanes, and the body binds the source name to a record value
  whose leaves are the lane parameters — so `(nth t i)` lowers straight to the
  lane local, the mirror of the out-slot return convention (D12/D13). `call_fixture`'s
  `tuple-swap` and the catalog's `:tuple-parameter` carry it to all four targets.

  *Tuple-aware combinators.* `guard` selects a tuple of zeros for a closed slot
  and the voice's tuple otherwise; `poly`, `unison`, `mix`, and `sum` sum lanes
  component-wise (binding each call so `nth` can read it); `through` passes a
  voice's tuple to a tuple-taking effect, and now records the effect in
  `:dsp/dependencies` so an anonymous `dsp/fn` effect links (D37). `guard` and
  `poly` no longer carry any `:void`/`with-buffers` branch — a `:void` voice is
  refused by `value-returning!`.

  *Fixtures and the reference synth.* `reference_synth.cljc`'s `reference-voice`
  returns `[(:left pair) (:right pair)]` with no `buffer-store` and no
  `:process :channels`; the fused `browser-stereo-voice`, `gated-stereo-voice`,
  `pool-split-voice`, and `worklet-controls-voice` return tuples. `with-buffers`
  is now the low-level surface only: the `region-buffers`/`stereo-region-buffers`
  catalog cases, `call_fixture`'s region callees, and the `composition` region
  tests.

  *Verification.* `tests/combinators.clj` pins a stereo voice composing with all
  six combinators on the interpreter and JVM and a fused `poly` keeping one call
  partition per slot with no uncallable definitions; the catalog's
  `:tuple-process-output` and `:tuple-parameter` carry tuple output and tuple
  parameters to all four targets (parity 351, 0 gaps). Gate: JVM 396 / 3461;
  page 81/81; JS/Wasm 58/58; parity 351 / 0 gaps.

### R7e — Asymmetric input/output channel widths

- **Goal:** descriptors/IR/ABI/backends support distinct `:input-channels` and
  `:output-channels` (`:channels N` stays symmetric shorthand); `float[] →
  float[][]` and `double[] → double[][]` process interfaces exist.
- **Dependencies:** R7d.
- **Scope:** `descriptor.cljc` (drop the match refusal), `ir/lowering.cljc`,
  `compiler.cljc`, `targets/{jvm,wasm,interpreter}`, all four `*-bus-kernel`s,
  `hosts/browser.cljs` `:inputChannels` from the input buffer.
- **Verification:** asymmetric definitions compile and run on all four targets;
  buffer-width mismatches refuse.
- **Status:** **done**, with one scope note (**D14**).

  *Descriptor.* `:process` accepts `:input-channels`/`:output-channels`; `:channels
  N` stays the symmetric shorthand, and a tuple-typed sample parameter declares
  the input width by itself. The input and output ports (and their builtin
  buffers) get their own counts, the `"input and output must match"` refusal is
  gone, and per-direction mismatches refuse instead. `:channels` keeps its
  historical **output-width** meaning so every existing consumer is unaffected.

  *IR.* `lower-process*` resolves the two widths independently -- declared, a
  forced `:channels` option, or counted per direction from the body (D40) -- and
  the process IR carries `:channels` (output), `:input-channels`, and
  `:output-channels`. A source name bound to a *tuple* sample reads one buffer
  channel per lane; a scalar sample in a wider input buffer still reads channel 0,
  as it always did.

  *ABI and targets.* The process ABI exposes `:input-channels`/`:output-channels`
  beside `:channels {:count output-channels}`. The JVM target gained the four
  mixed kernel/process interfaces and adapters (`float[] -> float[][]`, its D64
  twin, and the reverse), and the interpreter and Wasm targets validate each port
  against its own width; Wasm sizes the input and output byte ranges separately.

  *Hosts and harness.* `hosts/browser.cljs`'s `:inputChannels` is the input
  buffer's *channel* count, not the buffer count, so a stereo process gets a
  two-channel worklet input; `conformance`/`testbed` allocate each port from its
  own count.

  *Verification.* `tests/composition.clj` pins mono->stereo, stereo->stereo, and
  stereo->mono on the interpreter and JVM (running) and JS/Wasm (compiling), and
  the width refusals; the catalog's `:asymmetric-channels` carries mono->stereo to
  all four targets (parity 353, 0 gaps). Gate: JVM 400 / 3528; page 81/81;
  JS/Wasm 58/58.

  *Scope note (D14).* Of the four `*-bus-kernel`s, the JVM, interpreter, and JS
  ones already delegate their input/output straight to the host process call,
  which handles asymmetry now, so they needed no change. Only the Wasm one copies
  into linear memory by hand; its planar generalization is deferred to `R9`, whose
  multi-channel bus is the first caller that makes the planar branch reachable and
testable. Until then the bus is one mono kernel per channel and takes the mono
  branch.

---

## R8 — Move `:shared` / `:lane` / `:has-lane` to `:control-bindings` (`N7`)

`N7` splits into compile-side and synth-side phases.

### R8a — Compile-time `:control-bindings` and rejection in `dsp/defn`

- **Goal:** `:process :controls` carries only DSP-semantic metadata; how a
  control is bound (`:scalar`, `:lane`, `:additive-lane`, `:shared`) is a compile
  option that lowers to the same `:lanes`/`:shared` ABI regions.
- **Dependencies:** R0.
- **Scope:** reject `:shared`/`:lane`/`:has-lane` in `dsp/defn`; remove
  `(lane …)` from `language-symbols`, `ir/lowering.cljc`, `harness/vectors.cljc`;
  add `:control-bindings` to `dsp/compile` (and `compiler/resolve-options`,
  `ir/canonical-text`); validate unknown names and non-float lane/shared
  bindings. Migrate `harness/vectors.cljc`, `harness/catalog.cljc`,
  `harness/call_fixture.cljc`, `harness/fixtures.clj`, `harness/conformance.clj`,
  `harness/equivalence.cljs`, `harness/testbed.cljs`.
- **Verification:** the same voice compiles under scalar/lane/shared/
  additive-lane without edits; embedded flags and `(lane …)` refuse; vector
  partition passes.
- **Status:** **done**, together with R8b (**D15**). The two turned out to be one
  change: removing the flags from the definition forces the synth/poly derivation
  that R8b owns, so a green intermediate does not exist and they land as `N7`.

  *One binding is a sum of sources.* A control's value is the sum of the ways it
  arrives: its block-rate scalar, a slice of the lane region, a slice of the
  pool-wide shared region. `:scalar` is the scalar alone, `:lane` the lane alone
  (so the control leaves the scalar argument list entirely), `:additive-lane`
  both, `:shared` the shared slice. Modelling it as data rather than four
  special cases is what made the rest fall out: one binding expression serves
  every mode, and a lane is read in exactly one place.

  *Descriptor.* `:process :controls` is pure math. `:lane`, `:has-lane`, and
  `:shared` are refused everywhere with `:invalid-definition` (the schema keeps
  the keys only so the message is clear rather than a shape error), the lane and
  shared *region buffers* are no longer injected here, and the per-direction
  `:input`/`:output` bookkeeping is untouched. The regions are appended by the
  lowerer, which is the first layer that knows the bindings.

  *Lowering.* `:control-bindings` (a new compile option,
  `{control (:scalar|:lane|:additive-lane|:shared | {:mode … :lane … :slot …})}`)
  is the one source of a control's mode; a definition's own `:options
  :control-bindings` apply wherever it is lowered, so `ir/lower-process` is
  self-contained. Unknown names and non-float lanes/shareds refuse. `(lane …)`
  is gone -- a lane-bound control's own name *is* the read -- and with it the
  whole F3/F4 callee plumbing (`:lane-region?`, `:lane-base?`,
  `:lane-frame-offset`, `:lane-name`): a callee is now an ordinary function of
  its parameters, and the region lives in exactly one place. The four backends
  lost the code that carried it.

  *Synth.* A `:parameters` entry takes `:lane` (`false`/`:scalar`, `true`/`:lane`,
  `:additive-lane`), and a description takes `:runtime-lanes {name :lane|
  :additive-lane}` for the runtime names `:parameters` reserves. `synth/control-bindings`
  derives the bindings from both; `:scope :shared` becomes `:shared` unless the
  value is an enum (a shared region is float-only). `comb/poly` takes the
  caller's `:control-bindings`, expands each per-slot lane control to
  `{:mode m :lane base :slot i}` on the derived definition's `:options`, and
  refuses to expand a shared one. `bundle` supplies them and adds the lane-only
  controls (which have no scalar in the plan) to its per-slot set.

  *Verification.* `tests/synth.clj` pins the derivation and the one-voice-four-
  ways shape; `tests/combinators.clj` pins `poly`'s expanded bindings;
  `tests/automation.clj` pins each mode's ABI and the refusals; the fixtures and
  catalog moved their flags into `:options`. Gate: JVM 402 / 3532; page 81/81;
  JS/Wasm 58/58; parity 353 / 0 gaps.

### R8b — `synth.cljc` schema and `bundle` derivation

- **Goal:** `synth` derives `:control-bindings` from `:parameters` +
  `:runtime-lanes`; `comb/poly` and the fused path lose `F3`/`F4` callee
  plumbing while preserving per-slot lane publication.
- **Dependencies:** R8a.
- **Scope:** `synth.cljc` (`:lane` modes, `:runtime-lanes`), `synth/bundle.cljc`,
  `comb/poly` per-slot expanded controls, the four kernels' lane writers.
- **Verification:** `bundle` produces the same `:lanes`/`:shared` ABIs driven
  from `:parameters`/`:runtime-lanes`; fused poly voices work with per-slot
  lanes; worklet pool tests + four-target parity green.
- **Status:** **done**, landed with R8a (see there).

---

## R9 — True stereo / multi-channel post-mix buses (`N2`)

- **Goal:** one multi-channel bus kernel instance per instrument; mono→stereo,
  stereo→stereo cross-channel and automatic per-channel lifting all work.
- **Dependencies:** R7 (esp. R7e), R5.
- **Scope:** channel-width contract on instrument/bus with automatic per-channel
  lifting; single bus instance; pool scratch of `pool-channels`; bus containment
  counter + `bus-stats`; deterministic whole-bus reset on a non-finite sample;
  true stereo and mono→stereo fixtures.
- **Verification:** the plan's acceptance list (distinct L/R; L↔R dependence;
  mono effects lifted; containment counter; `:inputChannels`; four-target
  parity); `run-jvm` green.
- **Status:** **done** (**D16**).

  *One bus, at the pool's width.* `lower-bus` now folds the chain over an
  identity root of the *pool's* channel width — `bus-input` for mono,
  `stereo-bus-input` (a `[:tuple 2 :float]` in and out) for stereo — and the
  chain's output width is whatever the last stage returns, so a mono pool through
  a mono-to-stereo stage ends at two channels. `instrument-pool` creates **one**
  bus instance, renders the pool into a scratch of the pool's own width, and has
  the bus write the caller's output; an empty chain has no bus at all and the
  pool writes the output directly.

  *Widths where stages meet.* `chain-effect` reads a stage's input width from its
  first parameter's type and its output width from its return type, and requires
  the input width to match the chain there. A **mono** stage on a multi-channel
  chain is *lifted*: the frame is bound once and the stage applied to every lane,
  so each channel gets its own call-site state partition. A multi-channel stage
  takes the frame tuple whole, which is what makes a cross-channel stage possible.
  A widening stage cannot be lifted (a tuple of tuples is not a value the language
  has); the refusals carry `:dsp/error :invalid-definition` and name both widths.

  *The planar WAT copy* (D14) is now reachable and real: `wasm-bus-kernel` builds
  one view per channel for each of its input and output regions from the region's
  own `:channels`, and copies across the module boundary with one helper that
  serves both directions. The other three bus kernels already passed asymetric
  buffers straight through (R7e).

  *Containment.* The one instance means one decision: `:reset` scans every output
  channel, and a non-finite sample on any of them silences the whole block, resets
  the bus once, and bumps a single preallocated counter exposed by
  `inst-program/bus-stats`; `:sanitize` contains each channel and `:off` skips the
  scan. `pool/render!`'s own docstring (which called the output a "mono array")
  is now accurate: it renders the pool's planar block.

  *Two other gaps this exposed.* `lower-call` now flattens a tuple argument whose
  source is a tuple *parameter* or *input*, not only a record expression, so a
  multi-channel value can be passed on; and a `let` destructuring over a symbol
  now projects the tuple directly instead of materializing a temporary bound to a
  parameter that has no storage of its own.

  *Verification.* `tests/synth.clj` covers a cross-channel stage (each output
  depending on the other channel), a mono-to-stereo stage, a lifted mono stage
  with independent per-channel state, the containment counter with its `:off`
  twin, and the width refusals; `tests/reference.clj` asserts the reference
  instrument's one stereo bus; the browser harness runs the reference instrument
  over the one bus on JS and Wasm. Gate: JVM 406 / 3566; page 81/81; JS/Wasm
  58/58; parity 353 / 0 gaps.

---

## R10 — Modulation sources independent of voice params (`N11`)

- **Goal:** `velocity`/`mod-wheel`/`brightness` need not be declared on the voice
  DSP just so the matrix can read them.
- **Dependencies:** R8b (recommended).
- **Scope:** matrix source set = `synth/runtime-parameter-names` ∪ declared
  `:parameters`; non-allocating pool accessors; `modulation/instrument-state`
  and `instrument-step` read sources directly from the pool; write only into
  effective destination arrays; remove the unused `reference-voice` controls.
- **Verification:** `reference-voice` declares only used controls; identical
  modulated audio on JVM/JS/Wasm vs the oracle; zero steady-state allocation;
  non-compounding; `run-jvm` green.
- **Status:** **done** (**D17**).

  *A source need not be a control.* `reference/new-host` builds the matrix's name
  universe from the pool itself — its runtime parameters (`synth/runtime-parameter-names`), its
  declared parameters, and the voice's control plan — and `instrument-step` reads
  a name by whichever of the three it is. `reference-voice` therefore declares
  only what its DSP uses: `velocity`, `mod-wheel`, and `brightness` are gone from
  its parameters and `:controls`, and the matrix still reads all three (a runtime
  array, and two `:shared` parameter cells).

  *Three reader kinds, three flat loops.* `voice-source-readers` resolves each
  per-voice name to a control position, a runtime source, or a declared parameter,
  and `instrument-step` fills its cells with one primitive loop per kind. The
  runtime kind cannot go through a function: a call cannot return a primitive
  when a reference is among its arguments, so `pool/runtime-value` boxes a
  `double` per read — which is exactly the allocation the budget measures. The
  pool therefore exposes `runtime-reader` (the array and the shape of the read)
  and the loop indexes the array directly. `instrument-state`, the readable
  oracle, uses `runtime-value`; it is not on the audio path.

  *A target is still a control.* Only a *source* may be undeclared; the voice has
  to read what is modulated. A name that is none of the three fails with
  `:invalid-matrix` and lists the names it did know.

  *One measurement correction.* The reference allocation budget measured a fresh
  `instrument-step` closure's **first** call, which runs interpreted and boxes
  values C2 later eliminates; with the step grown by three loops that transient
  cost crossed the bound in a cold JVM while the steady state stayed identical to
  the empty-matrix control (48.8 against 48.8 bytes/step). The measurement now
  warms the loop it measures and keeps the same two assertions, so it reports the
  steady state it claims to; a real per-step allocation still fails it (an
  injected `(count [1])` per step measured 112.8 against 48.8).

  *Verification.* `tests/reference.clj` pins that the voice declares only the
  controls it uses, that a runtime `:velocity` changes the render, that three
  steps do not mutate the base parameters, that a declared parameter the voice
  never reads is still a source (`amount = 1.0 + 2.0 x 0.5`), that the oracle
  reads the same pool arrays, and that an unknown name is refused. Gate: JVM 413 /
  3597; page 81/81; JS/Wasm 58/58; parity 353 / 0 gaps.

---

## R11 — Sequencer `RenderTarget` decoupling (`N3`)

- **Goal:** `sequencer.cljc` drives mono/stereo pools and live instruments
  through one explicit protocol, with no `map?` ambiguity.
- **Dependencies:** R9 (optional for tests), R7e.
- **Scope:** `RenderTarget` protocol + `render-target?`; implementations for
  `VoicePool` and a `LiveInstrument` `defrecord` from
  `inst-program/instrument-pool`; per-segment modulation; planar
  `copy-range!`/`add-into!`/scratch via `kernels.mixing`; built-in handlers call
  protocol methods; zero-allocation render.
- **Verification:** one API drives mono pool, stereo pool, live stereo
  instrument; a lone `LiveInstrument` is a single target; mid-block
  `:parameter`/`:note-on`/`:note-off` yields block-partition invariance;
  zero steady-state allocation; `run-jvm` green.
- **Status:** **done** (**D18**). The last phase of the plan.

  *A capability test, not a `map?` guess.* `omkamra.dsp.render-target` declares
  the `RenderTarget` protocol and `render-target?`. The sequencer asks that
  first, so a lone live instrument (a map, and a *record*) is one target, and
  only what is left is read as a `{name target}` routing table. `VoicePool`
  extends the protocol in `synth.pool` and `LiveInstrument` — now a `defrecord`
  — in `instrument.program`, so nothing downstream reads a target's
  representation.

  *Width and precision belong to the target.* `target-channels` is 1 for a mono
  pool, 2 for a stereo one, and the bus's output width for a live instrument;
  `target-f64?` is the pool's `:precision` (which the bundle's runtime config now
  carries, next to `:channels`) and the instrument's artifact precision.
  `sequencer` allocates its two scratch buffers from the targets' shared width
  and refuses a set that disagrees, with `:invalid-synth`, before audio starts —
  rather than as a class cast inside a kernel on the first block. An explicit
  `:precision` is kept as an assertion against the targets.

  *Planar everywhere the width flows.* `mixing/scratch-buffer` allocates the
  sequencer's scratch (a flat array for mono, a planar block otherwise);
  `add-into!` sums every channel through `mixing/channel-of`; and
  `schedule/copy-range!` gained a `channels` arity that copies each plane, so a
  segment rendered into scratch lands in the caller's planar block.

  *Modulation is per segment.* The live instrument's `target-render!` runs the
  modulation step a host attached under `:step` (the reference host attaches one)
  before rendering, and the sequencer calls `target-render!` once per segment —
  so a `:parameter` event landing mid-block re-derives the controls for the
  frames after it. That plus per-segment dispatch is what makes the output
  bit-identical under any block partition.

  *Allocation.* A live stereo instrument's block through the sequencer costs a
  small constant more than the instrument's own `render!` — 201 bytes against
  128.5 on a warm JVM, constant in the frame count — and the test asserts that
  comparison rather than a magic zero. The residual is the boundary boxing the
  namespace docstring already describes (a `long` handed to a `Var` is boxed at
  the call site), not a per-segment map or closure.

  *Verification.* `tests/sequencer.clj` adds eight tests: a lone live instrument
  is one target and renders; the same API drives a mono pool, a stereo pool (into
  a planar block), and a live stereo instrument; a `:parameter` event reaches the
  instrument's **bus** at its own frame; per-segment modulation is visible
  (frames before the event are 0, after it 0.5); a modulated instrument and a
  cross-channel bus instrument are each invariant under six block partitions; and
  mismatched widths, mismatched precisions, a contradicting `:precision`
  option, and an empty set are refused with `:invalid-synth`. Gate: JVM 421 /
  3632; page 81/81; JS/Wasm 58/58; parity 353 / 0 gaps, 0 unowned.

---

## Cross-cutting verification

Every phase satisfies `PLAN.md` §5: work in the running dev JVM via nREPL
(`R1`/`R2`), reload with `omkamra.dev.tools/reload` (`R3`), lint/format touched
paths (`R4`), prove new checks can fail (`R5`), and verify ClojureScript changes
in the browser runtime (`R8`). The primary gate is
`(omkamra.dsp.tests.suite/run-all!)`, with the browser builds recompiled
whenever a touched namespace affects them.
