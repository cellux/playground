# Development diary

An append-only log of completed work for [`PLAN.md`](PLAN.md).

## Purpose and rules

- **Append-only:** every completed slice adds a new dated entry at the end
  (before the `HANDOFF` section).
- **Timestamps required:** every entry includes a timestamp.
- **Immutable history:** earlier entries are never edited. Corrections and
  follow-ups belong in a new entry.
- **Single handoff:** pending work is tracked in a single `HANDOFF` section at
  the end of this file, updated in place before every context flush so the next
  session can pick up where this one left off.

The phase plan is [`PHASES.md`](PHASES.md); a phase is `P*` there and finished
and frozen once complete.

---

## 2027-01-01T17:37Z — P0 (phase breakdown); P1a: unsigned 32-bit literals (§3.6)

Baseline on entering was `a03e9e4`: JVM **462 tests / 3,788 assertions / 0
failures / 0 errors**. After this entry: **464 tests / 3,813 assertions / 0
failures / 0 errors**; `clj-kondo` and `cljfmt` clean on every touched path.

### P0 — Phase breakdown

`PHASES.md` was an empty stub, so it was fleshed out from `PLAN.md`: the twelve
§3 deliverables were grouped into eleven independently testable phases (P1–P11)
with a stated ordering rationale (constants/literals and recursive structs
first, because later phases read them) and an explicit gate per phase.

### P1a — Unsigned 32-bit integer literals (§3.6, `DSP-T10`)

- `omkamra.dsp.numbers` gains the one int32 normalization helper: `int32-min`,
  `int32-max` (`4294967295`), `int32-in-range?` and `int32`. `int32` narrows
  with `unchecked-int` on the JVM and `bit-or`/`| 0` in ClojureScript, so both
  hosts agree on the signed value an unsigned spelling names.
- `omkamra.dsp.ir.lowering/constant` now normalizes an integer literal through
  that helper instead of `(int form)`, which threw `ArithmeticException:
  integer overflow` for `0xffff0000` (the trap the plan cites at
  `ir/lowering.cljc:183`). A literal outside `[-2147483648, 4294967295]` is now
  refused with `:dsp/error :invalid-definition` naming the value, not a host
  overflow.
- `omkamra.dsp.descriptor/normalize-initializer` keeps the same integer check
  and adds the range check, so `:state`/`dsp/defstruct` `:int` inits accept the
  unsigned spelling and are stored as their signed 32-bit value.
- The shared refusals table (`harness/vectors.cljc`) gains
  `:refuse-int-literal-above-range` and `:refuse-int-literal-below-range`, run
  by both worlds; `tests/numbers.clj` pins the helper, and
  `tests/interpreter.clj` pins that `0x7fffffff`, `0x80000000`, `0xffff0000`
  and `0xffffffff` evaluate to their signed equivalents on the interpreter and
  the JVM through `dsp/invoke`.

**Failure shown (R5).** Before the change, `(dsp/fn {:return-type :int} []
0xffff0000)` threw a bare `ArithmeticException: integer overflow` with no
`:dsp/error` — captured directly in the nREPL — so both new checks were
observed failing on the pre-change code.

**Not done in P1a.** The plan asks for operator-vector entries in
`harness/vectors.cljc`; the refusal table and the interpreter/JVM test cover the
literal itself, but a process-shaped vector that also reaches the JavaScript and
Wasm targets is still owed (tracked in the handoff). The remaining half of P1 is
§3.5 (ordinary `def` constants).

---

## 2027-01-01T18:05Z — P2: control-flow forms `when`/`cond`/`case`/`dotimes` (§3.3)

After this entry: JVM **472 tests / 3,847 assertions / 0 failures / 0 errors**;
`clj-kondo` and `cljfmt` clean on every touched path.

- `ir/lowering` gains `lower-when`, `lower-cond`, `lower-case`, `lower-dotimes`
  and the shared `chain-block`/`lower-branch-chain` that nests each later test
  inside the previous branch's `:else`, so a test is evaluated only when the
  ones before it were false. All four lower to existing IR (`:if`, `:while`,
  `:let`, `:block`) — no new backend operation.
- `cond`/`case` with a default join every branch into one result local exactly
  as `lower-if` joins two; without a default they are `:void` and branch values
  are discarded. `dotimes` lowers to the plan's pre-increment loop with an
  immutable index and a constant non-positive count as a no-op; the index is
  refused as a `set!` target.
- `lower-let` refuses a `:void` initializer, which is what makes a value-position
  `when`/`dotimes`/defaultless `cond` an `:invalid-definition` rather than a
  broken local.
- `descriptor/expression-type` understands the four forms (the two statement
  forms are `:void`; `cond`/`case` infer their branch type when a default is
  present and are `:void` otherwise).
- `when`, `cond`, `case`, `dotimes` are added to `linker/language-symbols` and
  `harness/vectors/structural-forms`, so the partition assertion still holds and
  the linker reads their bodies as ordinary DSP rather than as calls.
- New `tests/control.clj` (registered in `harness/suites` and `tests/suite`)
  covers value and statement positions, the refusals, one evaluation of the
  `case` scrutinee and `dotimes` count, nested `break`/`continue`, index
  immutability, and that the IR lowers for the JS and interpreter targets.

**Not done in P2.** A browser vector that runs these on JavaScript and Wasm is
still owed; `tests/control.clj` only proves the IR lowers for those targets.

---

## 2027-01-01T18:40Z — P3: `:void` helper return type (§3.4)

After this entry: JVM **476 tests / 3,862 assertions / 0 failures / 0 errors**;
`clj-kondo` and `cljfmt` clean on every touched path.

- `descriptor/normalize` no longer refuses `{:return-type :void}` outside a
  process; `compiler/check-function-entry!` refuses a `:void` *function* entry
  instead, so a `:void` definition is a valid callee or process body but not an
  invokable value entry. The expression-type check is skipped for a `:void`
  return, which is the helper's tail rule (it may discard a value).
- `lower-call` emits a `:void` callee's call as an `:expression` statement and
  returns a void fragment, so a void call in tail or `if`-branch position can no
  longer be dropped silently.
- A `:void` body discards its tail value, but a value-returning *call* there is
  still emitted as an expression statement so its effect runs.
- `ir/inline/inline-call` handles a `:void` callee (no trailing `:return`,
  without an empty vector), and `inline-statement`'s `:expression` case drops the
  original statement when the expansion yields no value.
- `lower-with-buffers` was adapted: a `:void` process-shaped callee keeps its call
  node in the fragment's statements rather than its value, and the region base is
  read from whichever holds it. This was caught by
  `tests.composition/a-fused-process-voice-writes-the-call-sites-region`.
- A return-type mismatch now carries `:dsp/definition`, the callee's *qualified*
  name (`DSP-T9`). `DSP-T9` and `DSP-T10` are marked superseded in
  `src/omkamra/dsp/TRAPS.md`, with the unchanged rules preserved.
- New `tests/void.clj` (registered in `harness/suites` and `tests/suite`) proves
  a void helper runs in tail/`if`/`dotimes`/`while` positions and inlined; that a
  `:void` function entry and a value-position void call are refused; and that the
  mismatch names the callee. Interpreter and JVM run; JS and Wasm lower.

**Not done in P3.** A browser check that *runs* a `:void` helper on JavaScript
and Wasm is still owed; the JVM test only compiles the IR for them.

---

## 2027-01-01T19:00Z — P4a: derived builtins (§3.8, builtins half)

After this entry: JVM **477 tests / 3,888 assertions / 0 failures / 0 errors**;
`clj-kondo` and `cljfmt` clean on every touched path.

- `omkamra.dsp.builtins` gains `quot` (expands to `/`, whose D12 guards are
already implemented), `bool->int`, `bit-test`, `bit-set`, `bit-clear`, and the
`:int` overload of `clamp`. All are `:derived`, so no backend changes.
- `lower-builtin-derived` lowers its arguments first and matches the overload on
their actual types, so `clamp`'s `:float` and `:int` forms both lower (and a
mixed call is refused) — the bug the plan cites, where the first signature was
hardcoded.
- `harness/vectors` gains vector cases for `quot`, `bit-set`, `bit-clear`,
`bit-test`, `bool->int`, and an int `clamp` case, and `quot` joins the
divisor pool; `tests/vectors.clj` pins the quotient guards and bit indices
0/15/30/31.

**Not done in P4a.** `update-field!` (the other half of §3.8) is a separate
phase (P4b): it needs the linker's callable-`f` handling, which is the kind of
multi-touch capture/linker change that P1b also needs.

---

## 2027-01-01T18:38Z — the runtime zero-allocation check, made engine-independent

*(The two entries above were timestamped by estimate; this one is the session's
real clock, so it sorts before them. Append-only, so it is left there.)*

After this entry: `run-all!` green — JVM **477 tests / 3,888 assertions**, page
**94/94 checks**, js **62/62 rows**, wasm **65/65 rows**, parity **367 cases, 0
gaps (complete)**, coverage **94, 0 unowned**, and the zero-allocation arm
passing.

The `run-all!` failure recorded earlier was not a regression and could not be
re-baselined away: the runtime arm read `Runtime.getHeapUsage`, which is V8's
heap and at this scale is quantized to heap pages. Measured directly, the same
loop grows one page at 10k blocks and the *same* page at 20k, and a js loop
returns to the floor at 40k — so the per-block figure was `page/blocks`, not an
allocation (`DSP-T12`). A sampling profiler (`HeapProfiler.startSampling`) would
have attributed allocations by stack, but this `chrome-headless-shell` answers it
with an empty profile, so option 1 was unavailable.

Replaced it with two engine-independent instruments:

- **A typed-array allocation counter.** `testbed.cljs` wraps `Float32Array` and
  `Float64Array` in a counting `Proxy` for the duration of the measured loop
  (`adapterCountStart`/`adapterCountStop`); `harness.browser/adapter-figure`
  counts the adapter's `process()` and the deliberately-allocating control. The
  count is exact and identical on every engine, and the control (20,000 `new`s
  over 20,000 blocks) proves the counter sees an allocation. The heap figure is
  kept as a diagnostic only.
- **A closure pattern in the deterministic scan.** `harness.worklet`
  `allocation-patterns` gained `:closure` (a Squint `(() => { const …` arrow),
  and `measure-adapter-zero-alloc!` now reports the scan of the *served* adapter
  next to the runtime count, as a failure when either is dirty.
- **Engine pin.** `harness.cdp/version` records the browser's product/revision in
  the result and its detail, so an engine change is a fact in the result.

Both adapters were hoisted so there is nothing for escape analysis to decide:
Squint compiles a `let`/`and`/`or`/`cond` inside a loop to an immediately-invoked
arrow, and the wasm `process` body now has **0** such arrows and the js one **1**
(the structural `loop` codegen), down from 3 and 7. The loop bodies call named
helpers, which allocate no closure. `DSP-T12` records the resolution.

**A real bug, caught by the check itself.** The first js hoist read `event-set` at
`control-offset + control` instead of `control`, so no control was written and the
adapter rendered `NaN`; the zero-allocation probe's "the loop produced no sample"
guard caught it, and the fix is confirmed by the browser suite's event-splitting
checks (all 94 pass).

---

## 2027-01-01T18:49Z — P4b: `update-field!` state shorthand (§3.8 shorthand half)

After this entry: `run-all!` green — JVM **484 tests / 3,910 assertions**, page
**94/94 checks**, js **62/62 rows**, wasm **65/65 rows**, parity **367 cases, 0
gaps (complete)**, coverage **94, 0 unowned**; `clj-kondo` and `cljfmt` clean on
every touched path.

- `linker/language-symbols` gains `update-field!`, and
  `harness/vectors/structural-forms` names it, so the operator/structural
  partition assertion still holds.
- `linker` treats the 4th element of `(update-field! rec [selectors…] f & args)`
  as a callable head (`update-field-callee`): `call-sites` records it, so the
  linker orders and buffer-checks its callee; `rewrite-calls` replaces the source
  symbol with the resolved id; and `scoped-call-sites` (hence
  `external-dependencies`) reads it, so a definition's `:dsp/dependencies` names
  the helper.
- `capture/reference-symbols` also reads that element, so the alias/refer
  snapshot covers a helper named in `update-field!`'s callable position — the
  half that would otherwise leave an aliased `f` unresolvable.
- `ir/lowering` gains `lower-update-field!`: it binds each selector index to a
  fresh local once, reads the leaf, lowers `(f current extra…)` (a builtin or
  operator as an ordinary form, a user helper as `dsp/call`), and stores the
  result through the same checks as `set-field!` (`:constant` records and type
  mismatches refused). The shorthand returns `:void`.
- New `tests/update_field.clj` (registered in `harness/suites` and
  `tests/suite`) covers an operator `f` on float and int fields, a builtin `f`
  (`clamp`) resolving its float and int overloads, a user helper `f` reached
  through a namespace alias (its `:dsp/dependencies` and link-graph entry pinned,
  and it runs as a real call on interpreter and JVM), a dynamic record index
  evaluated once, a nested field path, the refusals, and that the IR lowers for
  JavaScript and Wasm.

**Failure shown (R5).** Removing the index pre-binding made
`a-dynamic-index-is-evaluated-once` fail on both interpreter and JVM — the
`touches` counter advanced twice per frame, `[2.0 4.0 6.0]` instead of
`[1.0 2.0 3.0]` — and the implementation was then restored.

**Not done in P4b.** Browser (JavaScript/Wasm) *runtime* coverage for
`update-field!`; `tests/update_field.clj` only compiles the IR for those targets.
The §3.5 constant walker P1b adds must also read `update-field!`'s callable `f`,
so a `def` constant is never captured there.

---

## 2027-01-01T19:04Z — P1b: ordinary `def` scalar constants (§3.5)

After this entry: `run-all!` green — JVM **498 tests / 3,943 assertions**, page
**94/94 checks**, js **62/62 rows**, wasm **65/65 rows**, parity **367 cases, 0
gaps (complete)**, coverage **94, 0 unowned**; `clj-kondo` and `cljfmt` clean on
every touched path.

- `capture` gains `value-symbols` (a scope-aware walk of value positions) and
  `constant-entry` (a scalar `def` value boxed as
  `{:dsp/kind :constant :type :int|:float|:boolean :value v}`, a `#dsp/float`
  box unwrapped). `capture-function`/`capture-struct` record
  `:dsp/value-symbols` and add them to the `:resolution` snapshot; a call head,
  an `update-field!` `f`, and a `let`/`dotimes`/`with-buffers` binding are not
  value positions.
- `dsp.cljc`'s JVM macro resolves each value symbol with `ns-resolve` (excluding
  `clojure.core` and `linker/language-symbols`) and emits the box as a
  `:dsp/dependencies` entry; a symbol that does not resolve is left bare, so a
  typo is still DSP's unknown-local (DSP-T8) rather than a host reader error.
- `linker` indexes constant entries apart from definitions, validates them
  (`:int` in int32 range, `:float`, `:boolean`; otherwise `:invalid-definition`
  naming the reference and value type), and substitutes the typed literal across
  expressions, `:next`, and `:state :init`/`:size` (bare values in a typed slot,
  a box in an expression), respecting lexical scope. A constant used as a call
  head, a `set!` target, or `update-field!`'s `f` is refused.
- `descriptor`'s closed `DefinitionSource` admits the new `:dsp/value-symbols`
  key (dropped by `normalize`). `sci/evaluate-source` reads the source's scalar
  `def`s back off the SCI namespaces (via a portable probe) and merges them into
  its `:definitions`.
- **Latent P2 bug fixed.** `lower-dotimes` placed the `:max-iterations` options
  map *before* the loop body, but `lower-while` reads the options map *last*.
  Only a positive constant `dotimes` count emits the map, and that path was
  untested, so `(dotimes [i 4] …)` failed with "DSP record values may only be
  returned from a module". The map now follows the body.
- New `tests/constants.clj` (plus `tests/constant_support.clj` for an aliased
  constant) covers every scalar position, the four refusals, the SCI source
  path, and JS/Wasm lowering; registered in `harness/suites` and `tests/suite`.

**Failure shown (R5).** Removing `validate-constant!`'s int32 range check made
`an-out-of-range-int-constant-is-refused` fail, and restoring it made it pass.
Earlier, the dotimes options bug and a `#dsp/float`-boxed `def` mis-read as
non-scalar were both observed failing before their fixes.

**Not done in P1b.** ClojureScript definition-site resolution:
`resolved-constant` returns nil when `(:ns &env)` is present, so a `.cljc`
`dsp/defn`/`dsp/fn` that reads an ordinary `def` constant does not carry it into
the browser build yet. The browser SCI path and integral-float `def` spellings
(`source-reader` annotation of top-level `def`s) are also unverified, and
`dsp/defstruct` field `:init`/`:size` constants wait for P6's struct
`:resolution`. See `DECISIONS.md` D1 for why a constant is a captured value.

---

## 2027-01-01T19:17Z — P1b finished: the ClojureScript half and its browser checks

After this entry: `run-all!` green — JVM **499 tests / 3,944 assertions**, page
**94/94 checks**, js **62/62 rows**, wasm **65/65 rows**, parity **367 cases, 0
gaps (complete)**, coverage **94, 0 unowned**; `clj-kondo` and `cljfmt` clean on
every touched path.

- `dsp.cljc`'s ClojureScript macro now resolves an ordinary `def` value symbol
  through the analyzer's `&env`: `cljs-value-symbol?` accepts an unqualified name
  present in `:defs`/`:uses`, and a qualified one reached by a required alias or
  namespace. The dependency it emits is `(omkamra.dsp/constant-entry sym)`, so
  the value is read when the definition's namespace loads.
  `omkamra.dsp/constant-entry` is a new re-export of `capture/constant-entry` on
  the namespace that owns the macro — the caller is not required to know
  `omkamra.dsp.capture` — and `capture` is now a direct require of `dsp.cljc` in
  both worlds for the same reason.
- `source-reader/float-spelling?` is public, and `sci/annotated-source` boxes a
  top-level `(def name <integer-read float>)` as `#dsp/float`, so a browser SCI
  source that writes `(def gain 2.0)` gets a float constant rather than the
  integer the one-number-type reader saw (D91). A host that already read a Double
  leaves the form alone.
- Verified in the browser through two *existing* checks rather than a new one:
  `source-cases` gains a `:source-constant` case (a `(def gain 2.0)` read by SCI
  in the page, under "source equivalence"), and
  `reference-synth/oscillator-bank` reads two new named bounds
  (`min-pulse-width`/`max-pulse-width`), so the page's own `.cljc` capture
  exercises the macro path under "reference instrument equivalence".
- `portable-definition-source` now carries a file's top-level scalar `def`s
  alongside its `dsp/defn`/`dsp/def`/`dsp/defstruct` forms; without them the SCI
  half of a source check sees a constant as an unknown local.
- `tests/constants.clj` gains a JVM test of the ClojureScript expansion
  (`constant-dependencies` against a synthetic `&env`).

**Failure shown (R5).** Making `cljs-value-symbol?` miss `:defs` and aliases made
`a-cljs-value-symbol-resolves-through-the-analyzer-env` fail; restoring it
passed. The first `run-all!` with the reference constants failed the JVM source
check (SCI could not see `min-pulse-width`) and the page (the equivalence
endpoint returned 500) — both the same `portable-definition-source` gap.

**Still owed for P1b:** nothing known on the JVM, SCI, or ClojureScript paths.
`dsp/defstruct` field `:init`/`:size` constants still wait for P6's struct
`:resolution`.

---

## 2027-01-01T19:39Z — P5: user macro expansion inside DSP bodies (§3.7)

After this entry: `run-all!` green — JVM **507 tests / 3,965 assertions**, page
**94/94 checks**, js **62/62 rows**, wasm **65/65 rows**, parity **367 cases, 0
gaps (complete)**, coverage **94, 0 unowned**; `clj-kondo` and `cljfmt` clean on
every touched path.

- `capture/macroexpand-forms` walks the *boxed* body — float boxing first, then
  expansion, then dependency/constant collection on the expansion — so a macro's
  float argument already carries `#dsp/float`. It is scope-aware (a `let`,
  `dotimes`, or `with-buffers` binding is never a macro) and language-first (a
  language symbol is never expanded); a syntax-quoted template's
  `clojure.core/when` is normalized back to the language's `when`. The chain is
  capped at 64 expansions per site.
- `capture-function` takes an options map (`:language-symbol?`,
  `:macroexpand-step`) supplied by each front end. On the JVM and under
  ClojureScript macroexpansion (`dsp.cljc`), `macroexpand-step` resolves the
  caller's Var, or the analyzer's `:require-macros`/`:use-macros`/same namespace
  (`cljs-macro-var`), and invokes the macro with the definition site's `&env`.
  In SCI (`sci.cljc` bootstrap) it is SCI's own `macroexpand-1`, with the capture
  namespace seeded with `language-symbol?`.
- The linker's `unsupported-special-forms` keeps `fn*`, `loop*`, `.`, `new`, …
  out of call resolution, so a macro expanding to one fails at lowering with the
  standard unsupported-expression diagnostic instead of a host `(var …)` error.
- `portable-definition-source` reads with the `:clj` feature and carries a
  file's top-level `defmacro` forms, so the reference synth's own macro is part
  of the source its SCI check evaluates.
- New `tests/macros.clj` covers expansion to arithmetic, `when`/`set!`, a
  constant, a boxed float argument, syntax-quote normalization, built-in
  precedence, the depth cap, unsupported special forms, the ClojureScript
  analyzer resolution, and SCI.
- Verified in the browser by the *reference instrument* check:
  `reference-synth/oscillator-bank` now reads a `bipolar` macro, so the page's
  own `.cljc` capture expands it and the two worlds' artifacts agree.

**Failure shown (R5).** Setting the expansion limit to 1 failed
`a-diverging-macro-hits-the-depth-cap` (`(not (= 64 1))`); restoring passed.
Before `unsupported-special-forms` existed, a macro expanding to `fn*` failed at
`def` time with a host `Unable to resolve var: user/fn*` instead of the standard
diagnostic. The first browser run of the reference instrument failed on the
unexpanded `(bipolar vib)` — a Shadow macro-cache staleness (`T6`), cleared by
`clean-build!`.

---

## 2027-01-01T19:46Z — P5 follow-up: name-based qualification, not `clojure.core`

After this entry: `run-all!` green — JVM **507 tests / 3,967 assertions**, page
**94/94 checks**, js **62/62 rows**, wasm **65/65 rows**, parity **367 cases, 0
gaps**, coverage **94, 0 unowned**.

The first cut normalized only `clojure.core/<name>`, which is where syntax-quote
sends a name `clojure.core` holds. It missed the language's *own* names:
`` `(int->float ~x) `` reads to `user/int->float`, because no `clojure.core` Var
of that name exists. `capture/bare-language-symbol` now normalizes **any**
qualified symbol whose name is a language symbol, so both artifacts are handled
by one rule. `tests/macros.clj` gains a `clamp`-expanding macro to pin the
DSP-only case, and its depth-cap test binds `*ns*` to the test namespace (the
`eval` had relied on the ambient one). `DECISIONS.md` D2 records the resulting
reserved-name rule.

**Failure shown.** The first generic version named the helper's parameter
`symbol`, which shadowed `clojure.core/symbol` in `(symbol (name x))` and invoked
the passed symbol as a function, so the predicate saw `nil`; every macro test
still passed under the old rule and the DSP-only test failed loudly. Renaming
the parameter fixed it.

---

## 2027-01-01T20:02Z — P6: recursive `dsp/defstruct` composition (§3.1)

After this entry: `run-all!` green — JVM **517 tests / 3,999 assertions**, page
**94/94 checks**, js **62/62 rows**, wasm **65/65 rows**, parity **369 cases, 0
gaps (complete)**, coverage **94, 0 unowned**; `clj-kondo` and `cljfmt` clean on
every touched path.

- `capture/capture-struct` now takes the definition site's `aliases`/`refers`
  and records a `:resolution` snapshot, exactly as `capture-function` does, so a
  nested `:struct` reference resolves through the *defining* struct's namespace.
  Its value symbols come from a field-tree walk that reads each leaf's
  `:init`/`:size` and never a field name or a `:struct` reference, so a struct
  reference is not mistaken for a constant.
- `dsp/defstruct` (the JVM/ClojureScript macro) now goes through
  `capture-definition-form` like `dsp/defn`, so it emits `:dsp/dependencies` for
  the nested structs and constants it names; `linker/external-dependencies`
  walks a struct's field tree for that. SCI's bootstrap `defstruct` passes
  SCI's own alias/refer maps.
- `linker/resolve-structs` resolves recursively: `resolve-struct-fields` looks a
  struct up (the supplied index, then the resolver), expands every `:struct`
  field through `resolve-struct-field`, and carries the resolved `:struct-name`
  and `:fields` down. A chain that reaches an id already on the expansion path is
  refused as `:invalid-definition` with `:dsp/cycle`.
- `descriptor/normalize-field` accepts a `:struct` field (keeping the reference
  and any `:struct-name`) alongside the existing `:fields` case; a state slot
  keeps an unresolved `:struct` through a raw `normalize` (`StateSource` gained the
  key), because a front end normalizes a *captured* descriptor before the linker
  resolves it.
- `normalize-struct` preserves the struct's `:source`/`:resolution`, so a nested
  reference is resolved in the right namespace after normalization.
- `ir/lowering` keeps nested sub-record metadata: `expand-record` adds
  `:sub-records`, a `{path struct-name}` map beside `:leaf-index`, and includes it
  in the IR's `:records` reading. A nested sub-record is not a leaf, so this is
  what lets a later caller see that `(:vib v)` names a struct and not a scalar.
- `.clj-kondo/hooks/dsp.clj`'s `dsp-defstruct` hook now presents the field
  vector (and options map) as references, so a nested `:struct`/constant symbol
  marks its alias or refer used instead of reading as an unused require.
- New `tests/structs.clj` (registered in `harness/suites` and `tests/suite`),
  with `tests/struct_support.clj` and `tests/struct_nesting.clj` as the
  cross-namespace fixtures: nesting through an alias, an inline `:fields` record
  that itself names a struct, a constant field `:init`, the preserved
  `:struct-name`/`:sub-records` in the lowered IR, JavaScript/Wasm lowering, the
  SCI source path, cycles, a missing nested struct, and the ClojureScript
  analyzer-alias resolution (with `:dsp/value-symbols` empty for a `:struct`).
- `harness/library_fixtures.cljc` gains `nested-history`, a `.cljc` struct
  embedding the library's `one-pole-state`, and `harness/catalog.cljc` an inline
  `:nested-struct-record` case whose body reads and writes the nested sub-record
  by path. The page's compiler-equivalence check compiles that case with the
  page's *own* capture of `nested-history`, so the cross-namespace nested-struct
  path is verified in the browser and compared with the JVM.

**Failure shown (R5).** Removing the cycle guard made
`a-struct-cycle-is-refused` recurse until the stack ran out; restoring it passed.
Making `resolve-struct-field` leave a `:struct` field unresolved failed six of
`tests/structs.clj`'s checks (`a-missing-nested-struct-is-refused` reported DSP's
"unknown DSP logical type" instead of "missing struct"), and restoring it passed.
Before the change, `descriptor/normalize-struct` silently turned a
`{:name :lfo :struct lib/lfo-state}` field into `{:name :lfo :type :float :init
0.0}` — captured directly in the nREPL — which is the failure the resolution
path closes.

**Not done for P6.** The `:struct` references in `:params`
(`{:name p :struct s}` / `{:name vs :struct [s]}`) and `:process :data`, which
§3.1 lists: they take on meaning with P7's record parameters and P8's typed data
views, so they are collected with those phases. Struct fields that are arrays of
structs (`:size` with `:struct`) are likewise left to P7.

---

## 2027-01-01T20:19Z — P7 (in progress): record/record-array parameters (§3.2)

**Not yet a finished phase.** The feature and its JVM tests are in place and the
JVM suite is green; the migration and removal stages below are still owed.

After this entry: JVM suite **532 tests / 4,029 assertions / 0 failures / 0
errors** (the P7 core adds `tests/records.clj`'s 15 tests); `clj-kondo` and
`cljfmt` clean on every touched path. A full `run-all!` is owed once the browser
side is exercised.

- **Front end.** `descriptor/normalize-param` accepts `{:name p :struct s}` and
  `{:name vs :struct [s]}`, canonicalizing to `:struct` + `:array?`; a malformed
  value (`[]`, `[a b]`) is refused. `capture-function` collects a parameter's
  `:struct` reference into `:resolution`; `linker/external-dependencies` emits it
  as a dependency; `linker/resolve-param-structs` resolves it to `:struct-name`
  and sets `:array?`. `record-at` joins `language-symbols` and
  `harness/vectors/structural-forms`.
- **Field access.** `ir/lowering`'s record bindings gained `:state-id`, `:root`,
  `:path`, `:array?`, and `:single?`; `field-leaf!`/`leaf-load`/`leaf-store`
  learned a *view*: a record parameter is a view of the entry's own record, with
  the record index its call-site argument fixed. `fold-index` folds a record and
  element index into one flat element index, so the backends see exactly what
  they always did.
- **Demand-driven specialization.** A `:struct`-parameter definition is held out
  of the bottom-up `lower-definitions` (it has no standalone IR) and lowered on
  demand when a call site fixes its views. `lower-record-param-call` parses each
  record argument into a reference (a symbol, `(record-at arr i)`, `(:sub rec)`,
  or `(get-field arr i :sub …)`), keys the specialization by `[callee root path
  index? single?]`, assigns a deterministic `ns/fn$specN` id, and lowers the
  specialization with the entry's state as its layout (base zero) and one hidden
  `:int` local per dynamic element index. Distinct call sites that share a view
  share one callable; distinct roots do not.
- **`copy-record!`** now takes a record pair (`(copy-record! dst src)`, with
  either side a view such as `(record-at voices i)`) as well as the two-index
  array form; both are expanded into per-leaf stores.
- **The restrictions** the plan pins are enforced: a `:struct`-parameter
  definition may not declare its own state, may not return a record, and may not
  call a stateful module; it may be called only from the process entry or another
  such definition; a passed record's `:struct-name` and array-ness must match the
  parameter's.
- New `tests/records.clj` (registered in `harness/suites` and `tests/suite`)
  covers a single-record parameter, a nested sub-record, a record-array element
  through a dynamic index, `record-at`, one specialization per view (and two for
  two roots), both `copy-record!` arities, JavaScript/Wasm lowering, and the six
  refusals. `tests/memory.clj`'s malformed-`copy-record!` arity message is
  updated because the form now has two accepted shapes.

**Still owed for P7.** The migration and removal the phase's gate names:
`tests/sharing.clj`'s six tests and the testbed's sharing checks still use
`^:process-scoped`; `^:process-scoped` must therefore keep working (it does) until
`omkamra.xmp` migrates in P10, and only then is the support removed from
`capture`/`descriptor`/`lowering`/`inline` (including `entry-state-hint`, which
should point at a `:struct` parameter). Also owed: a browser check that
*exercises* a record-parameter specialization in the page, and `ir/inline`'s
inlining of calls inside `:element-index` (`§3.2`), which no current case reaches.

---

## 2027-01-01T20:30Z — P7 finished: the migration and the inlining guard

After this entry: `run-all!` green — JVM **533 tests / 4,034 assertions**, page
**94/94 checks**, js **62/62 rows**, wasm **65/65 rows**, parity **369 cases, 0
gaps (complete)**, coverage **94, 0 unowned**; `clj-kondo` and `cljfmt` clean on
every touched path.

- **`tests/sharing.clj` migrated.** The six Ext 3 state tests now use a
  `counter-state` record rather than `^:process-scoped`: `bump-counter`,
  `bump-twice`, and `self-state` take `{:name c :struct counter-state}`, the
  entries pass their `counter` record, and the shape that used to say
  "must be `^:process-scoped`" now says to take a `:struct` parameter. The
  "called, not inlined" test pins `:record-scoped` rather than `:process-scoped`.
- **`tests/void.clj` migrated** the same way: its four `:void` helpers take a
  `void-state` parameter. `^:inline` on a record-parameter callee is exercised
  here, which is what the inlining guard below unlocks.
- **The testbed sharing checks migrated**, and they are the browser runtime check
  P7 owed: `bump-shared-counter` now takes a `counter-state` parameter, so the
  "JavaScript record parameter state" and "Wasm record parameter state" checks
  build and run a record-parameter specialization in the page. The
  `"JavaScript "`/`"Wasm "` row-name prefixes are kept, so `suites/coverage`
  stays `:total? true`.
- **`entry-state-hint`** now points at `{:name p :struct s}` (still mentioning
  `^:process-scoped` as the older escape), so a definition that meant to borrow
  the entry's state is told the current way.
- **`ir/inline`'s `:element-index` gap closed.** `inline-value` now inlines a
  call inside a `:state-load`/`:array-load` element index, and `inline-statement`
  inside a `:state-store`/`:array-store` one, so a `^:inline` definition named in
  an element index is expanded there rather than left as a call to a definition
  that is no longer emitted. `tests/records.clj` pins it with an `^:inline`
  helper used as a record array's element index (the JVM/JS/Wasm artifacts keep
  no definition, and the JVM renders the value).
- **Zero `^:process-scoped` annotations remain in `src/omkamra/dsp`.** The
  compiler's *support* for the marker stays, because `omkamra.xmp` still uses it;
  §3.2 step 3 removes the support after xmp migrates (P10), and P11 marks the
  supersession.
- `tests/records.clj` gained the constant-record and malformed-`[a b]` refusals,
  so the plan's refusal list is complete: private state, a stateful callee, a
  record return, a non-entry record from a stateful module, a `:constant true`
  record, a wrong struct, a malformed `:struct`, and `record-at` outside a record
  argument.

**Still owed for P7 (minor).** None known: the acceptance list is covered on the
JVM and in the page. The f64 record-parameter path is not separately asserted,
but the record indexing is width-independent and the browser suite runs the check
at f32.

---

## 2027-01-01T22:05Z — P8a: typed `defstruct` views over `:data` regions (§3.9)

P8 was split into P8a (the compiler feature, this entry), P8b (the browser
runtime checks), and P8c (the XMP record-index packing). After this entry: JVM
suite **544 tests / 4,074 assertions / 0 failures / 0 errors**; `clj-kondo` and
`cljfmt` clean on every touched path; the testbed ClojureScript build compiles
(`:omkamra.dsp.harness.testbed`, `:state :ok`).

- **`omkamra.dsp.layout`** is new: a runtime-only `.cljc` namespace whose
  `defstruct` shares `capture/capture-struct` with `omkamra.dsp/defstruct`, and
  whose `region-layout`/`region-stride`/`field-index` flatten a shape into its
  leaves. It depends on `omkamra.dsp.capture` only in the macro half (`:clj`), so
  a player that requires it pulls no linker/`malli`/`squint`/`sci` (`D77`, `D4`).
  `omkamra.dsp` re-exports the three helpers.
- **`capture/capture-site`** and its JVM/CLJS helpers moved out of `omkamra.dsp`
  so both `defstruct`s compute a struct's `:resolution` identically.
- **`DataSource`** gained `:struct`/`:struct-name`/`:fields`; `normalize-data`
  keeps an unresolved reference through a raw normalization, like `StateSource`
  (`D3`). `capture-function` and `external-dependencies` collect the reference,
  and `linker/resolve-data-structs` resolves and inlines it, refusing a missing
  struct and a leaf whose value type disagrees with the region's element type.
- **`data-field`/`data-field-set!`** lower to the existing `:data-load`/
  `:data-store` ops at a folded element index (`index * stride + leaf-offset`),
  so no backend changed. The single-record shorthand `(data-field :region
  :field)` uses index 0; a nested path `(data-field :region idx :nested :leaf)`
  is a leaf offset; a write needs a `:read-write` region.
- **`linker/language-symbols`** and `harness/vectors/structural-forms` list the
  two forms, so the vector partition holds.
- **`.clj-kondo`** registers `omkamra.dsp.layout/defstruct` with the same hook.
- **`tests/struct_data.clj`** (registered in `harness/suites` and `tests/suite`)
  covers the layout, the facade re-export, the `:dsp/dependencies` entry,
  interpreter/JVM reads at `:f32` and `:f64`, nested/array-field reads, writes,
  JS/Wasm lowering, and five refusals.

**Still owed for P8 (see `PHASES.md`).** **P8b** — a testbed fixture that *runs*
a struct-typed `:data` read and write on JavaScript and Wasm, compared with the
interpreter, keeping the `"JavaScript "`/`"Wasm "` row-name prefixes so
`suites/coverage` stays `:total? true`. Its JVM test only compiles the IR for
those targets. **P8c** — shared `:data` layout structs, `pack.cljc`/`scan.cljc`
record indices (`header-version` 8 → 9), the kernel reading through `data-field`,
and the `D77` dependency check.

---

## 2027-01-01T22:25Z — P8b: the browser runtime half of `data-field`

- **`harness/testbed.cljs`** gained a `packed-header` shape declared with
  `omkamra.dsp.layout/defstruct` (so the page exercises the `:cljs` self-macro)
  and a `struct-data-fixture` that increments a field by name and reads a second
  record's field through `data-field`/`data-field-set!`.
- **`struct-data-target-test`** compiles the fixture for one target, uploads a
  fresh `Int32Array` (a store mutates it, so the oracle and the target do not
  share one), runs one frame, and compares against the interpreter.
- The two rows are `"JavaScript struct-typed data region"` and `"Wasm
  struct-typed data region"`. Both carry the target prefix the existing
  `"JavaScript "`/`"Wasm "` needles match, so no `suites.clj` change was needed
  and coverage stays a whole partition.
- A narrowed browser run over `"struct-typed data region"` passes both rows; the
  testbed ClojureScript build compiles. `clj-kondo` and `cljfmt` clean.

---

## 2027-01-01T23:05Z — P9: an ABI-neutral state field reader (§3.10)

After this entry: DSP JVM suite **549 tests / 4,096 assertions / 0 failures**;
XMP JVM suite **199 / 3,745 / 0**; `run-all!` green (page 96/96, js 63/63, wasm
66/66, parity 369 cases, 0 gaps, coverage 96, 0 unowned); `clj-kondo` and
`cljfmt` clean on every touched path; zero reflection warnings when the namespace
is compiled with `*warn-on-reflection* true`.

- **`omkamra.dsp.instance/record-offsets`** returns `{dotted-keyword-path offset}`
  for every named state slot. It walks the ABI's `:state`, which names every
  logical slot in arena order with its size, so an offset is the running sum and
  a nested record field keeps its shape (`:voices.vib.phase`, `:player.row`,
  `:counter`). The ABI deliberately does not carry the IR's `:index` (tests pin
  its shape), so recomputing it here keeps that contract.
- **`omkamra.dsp.instance/state-reader`** precomputes per-path metadata and the
  one target difference, then returns a 1/2/3-arity reader: a scalar or a single
  record's field (element 0), a record array's field (or nested struct field) at
  a record index, and an array field inside a record array at
  `offset + index * stride + element` (`§3.2`'s folding). Both are re-exported
  from `omkamra.dsp`.
- **The bug fixes the plan names are the implementation.** A primitive
  interpreter arena (`float[]`/`double[]` when every slot is a float) is detected
  once at reader construction and read with a hinted `aget`, so no read reflects
  (fix 1, 3). A `:boolean` slot reads back as a boolean on both targets — the
  interpreter already holds booleans, a compiled target stores an int, and the
  reader's layout knows which (fix 2). The `:js`/`:wasm` status is documented:
  their state is not a JVM-style arena, so a browser reads it through the
  target's own exports (fix 4).
- **`omkamra.xmp.tests.instance`** keeps `kernel` and now delegates
  `record-offsets`/`reader` to `omkamra.dsp.instance`; its private flat/layout
  readers are gone. `kernel_test.clj`'s two boolean `at` comparisons became
  `(= (= other x) (at field 0))` / `(= false (at field 0))`.
- **`tests/instance.clj`** (registered in `harness/suites` and `tests/suite`)
  covers both targets and both holders, an all-float interpreter arena at `:f32`
  and `:f64`, a nested struct and an array field inside a record array, scalar
  state, a boolean slot, an unknown field, and instance independence.

---

## 2027-01-01T23:10Z — Sidequest: the `-stateInt`/`setBuffer` infer warnings

The testbed build's five `:infer-warning`s on the generated JavaScript kernel's
fields are gone. `omkamra.dsp.kernels.js` and `omkamra.dsp.hosts.browser` now
reach `state`, `stateInt` and `setBuffer` through `goog.object/get`, the shape
the rest of the host already uses for a foreign module's properties
(`gobj/get module "createKernel"`), instead of an un-hinted `.-` access. The
build reports `0 warnings`; the shared process matrix still passes on JavaScript
and Wasm (106 cases each at `:f32` and `:f64`), which exercises `read-exported`
and `read-specials!`.

---

## 2027-01-02T00:15Z — P8c: the XMP record-index packing

After this entry: XMP JVM suite **202 tests / 3,764 assertions / 0 failures**;
the `:omkamra.xmp` browser build compiles (**0 warnings**, clean build); the
kernel compiles for **all four targets** (both variants); `clj-kondo` and
`cljfmt` clean on every touched path.

- **`omkamra.xmp.state`** (P8c-1) defines the eight `:data` layout shapes
  (`header-layout`, `channel-layout`, `instrument-layout`,
  `subinstrument-layout`, `envelope-layout`, `sample-layout`, `program-layout`,
  `event-layout`) with `omkamra.dsp.layout/defstruct`. It requires only
  `omkamra.dsp.layout`. `pack.cljc`'s `*fields` vectors and `header-index` are
  derived from those shapes, so the packer and the kernel cannot drift; a test
  also pins `module/event-fields` to `event-layout`.
- **The packer's writes** use the shared shapes (`field-index` on
  `state/header-layout`, …); `pack/event` and `pack/subinstrument` read through
  the *record* index, not an element offset.
- **The kernel** (`kernel.cljc`) declares every struct-typed region with
  `:struct` and reads it through `data-field`: `header`, `channels`,
  `instruments`, `subinstruments`, `envelopes`, `samples`, `program`, `tracks`.
  `envelope-field` (a dynamic field index) was inlined to `data-field` calls;
  `subinstrument-of` now returns a record index, so its callers dropped their
  `(* sub 16)`. `keymaps`, `envelope-points`, `orders`, `patterns`, `pcm`,
  `midi-macros` and `order-times` stay scalar reads — they are not in the plan's
  struct list, and their strides are small and local.
- **Record indices** (P8c-3): `track-plan` gives each distinct track an event
  index; `write-instruments!` stores a subinstrument record index; the kernel
  reads `(data-field :tracks (+ track row) :note)` and
  `(data-field :subinstruments sub :sample)`. `header-version` is **9**, naming
  the change.
- **`D77`**: `omkamra.xmp.module`'s malli schema and `valid?`/`explain` are
  `:clj`-only (the player never validates a module), so
  `cljs-require-closure` of `omkamra.xmp.pack` is
  `{omkamra.xmp.pack omkamra.xmp.module omkamra.xmp.state omkamra.dsp.layout}`.
  `pack_test`'s `the-packer-pulls-no-compiler-into-a-player-bundle` computes
  that closure with `clojure.tools.reader`'s `:features #{:cljs}` view (which
  `clojure.core/read` cannot give) and fails on any `malli`/`squint`/`sci`/
  `omkamra.dsp{,.compiler,.descriptor,.linker,.ir}`; pointed at
  `omkamra.dsp.compiler` it bites. **Caveat:** the *whole* `:omkamra.xmp` page
  build still carries `malli`, because it requires `omkamra.xmp.kernel` →
  `omkamra.dsp` → `source`/`compiler`; that path is the page compiler's, not the
  packer's, and is outside P8c.
- **New checks:** `pack_test`'s shape/dependency tests; `kernel_test`'s
  `the-kernel-compiles-for-every-target` (four targets × both variants). A first
  pass at the kernel conversion failed with `ArrayIndexOutOfBoundsException` —
  the packer's raw-offset track math and the kernel's new `data-field` disagreed
  until `pack/event` was fixed — which is why the two halves landed together.

**P8 (all three parts) is done.** Next is P10 (the `omkamra.xmp` proving
refactor), then P11.

---

## 2027-01-02T00:40Z — Sidequest: the four-target kernel compile, in parallel

`kernel_test`'s `the-kernel-compiles-for-every-target` compiled the kernel and
its `-faithful` variant for all four backends one at a time — eight compiles,
measured here at ~6–9 s each, ~59 s together, which was most of the suite's wall
clock. They are independent, so they now run through `pmap` while the `is`
assertions stay on the calling thread: `clojure.test`'s report counters are
thread-local, so an assertion on a `pmap` worker would be counted nowhere.

- Measured on this 8-core host: the eight compiles are **~58.8 s serial** and
  **~17.5 s parallel**; `(omkamra.xmp.tests/run-jvm)` then completes in **~40 s**
  (from ~88 s), still **202 tests / 3,764 assertions / 0 failures**.
- `dsp/compile` is safe to overlap: its only shared state is per-lowering — the
  deterministic name counter (`omkamra.dsp.names/*counter*`, a dynamic var bound
  per lowering) and the interpreter's precision `ThreadLocal`. Verified by
  compiling all eight jobs in parallel and comparing `:ir`/`:abi`/`:source`/
  `:wat`/`:js-ir`/`:exports`/`:state-layout`/`:partitions` against the sequential
  artifacts: equal, and no exceptions.
- **Failure shown (R5).** Adding a bogus target to the list failed two
  assertions with the caught throwable's message; the list was then restored.
- That R5 run also exposed a message bug: `(:name definition)` on a **Var** is
  always nil, so the failure message never named the definition. A small
  `definition-label` helper now reads the Var's metadata (and still handles an
  anonymous descriptor), and the message names it.

This is a test-only change; no `omkamra.dsp` or `omkamra.xmp` player source
changed, so the browser and DSP gates are unaffected.

---

## 2027-01-02T01:20Z — P10a: the kernel's `:state` shapes in `omkamra.xmp.state`

P10 was broken into sub-phases in `PHASES.md` (P10a–P10g). This is the first, and
it is the prerequisite for the whole refactor: the linker matches a record passed
to a `:struct` parameter against the parameter's struct by the *entry's*
`:struct-name`, so a helper can only stop being `^:process-scoped` once the
kernel's `:state` declares its shapes with `dsp/defstruct`. An entry state
written inline as `:fields` can never satisfy one.

- **`omkamra.xmp.state`** gains `player-state` (60 fields) and `voice-state`
  (161 fields), declared with `omkamra.dsp.layout/defstruct` beside the `:data`
  shapes. Their field vectors are the kernel's own, moved **verbatim** — comments
  and all — by extracting each bracket-balanced `:fields` vector from
  `kernel.cljc` and re-wrapping it in a struct, so no field or comment was
transcribed by hand. `cljfmt` reindented the result.
- **`omkamra.xmp.kernel`**'s `:state` is now
  `{:name player :struct state/player-state}` and
  `{:name voices :size 192 :struct state/voice-state}`.
- **The layout is unchanged, proven not assumed.** The `:abi`'s `:records`
  entries differ from a pre-change snapshot (`/tmp/kernel-before.edn`) only by
  the new `:struct` key: every field's `:path`, `:type`, `:offset` and `:size`
  is identical, `record-offsets` agree on interpreter and JVM, and
  `:voices.discharge-right` is still offset `30786`. `record-offsets` counts 227
  named leaves, as before.
- **Gate:** XMP suite green **202 tests / 3,764 assertions / 0 failures**; the
  `:omkamra.xmp` Shadow build compiles (176 files, 5 compiled, **0 warnings**);
  `clj-kondo`/`cljfmt` clean on both touched paths. `state.cljc` still requires
  only `omkamra.dsp.layout`, so `D77` holds.

**Not done in P10a.** The nested `lfo-state`/`filter-state` shapes (P10b) and all
146 helper conversions (P10c–P10e). A first `tools/reload` after the edit failed
because it had unloaded `omkamra.xmp.state` but compiled `kernel` before
reloading it; a direct reload of `state` then a `tools/reload` of `kernel`
resolved it (the transient, not a source problem).

---

## 2027-01-02T02:05Z — P10b: nested `lfo-state`; `D6`

`voice-state` now embeds its four oscillators as nested `lfo-state`
sub-records, which is what will let one helper read or advance any of them
(`§3.11` step 5). The shape decision (`D6`): `lfo-state` carries **five** fields
— `phase`/`rate`/`depth`/`type` plus the recall `memory` — so the two spare
cells this costs (`panb` and `insvib` never recall) are bought back as one LFO
helper instead of four with a second argument.

- **`omkamra.xmp.state`** gains `lfo-state` and replaces each family's flat
  fields with `{:name vib :struct lfo-state}` and the same for `trem`/`panb`/
  `insvib`; `insvib-sweep` stays a field of the voice (a sweep is the
  instrument's ramp of the depth, not part of the oscillator).
- **46 field accesses in `voices.cljc`** became nested paths
  (`(get-field voices chn :vib :phase)`, `(set-field! voices chn :vib :memory …)`, …).
  No other namespace referenced these fields, and no test reads them: the suite's
  `:voices.…` paths are `final-period`/`row-pos`/`filter-*`, so the plan's
  expected `kernel_test.clj`/`reference.clj` edits were not needed.
- **`record-offsets`** went 227 → 229 leaves: `:voices.vib.phase`,
  `:voices.vib.memory`, `:voices.panb.memory` and `:voices.insvib-sweep` all
  resolve. The two new leaves are the spare `memory` fields (`D6`).
- **Gate:** XMP suite green **202 tests / 3,764 assertions / 0 failures**; the
  `:omkamra.xmp` Shadow build compiles (176 files, 7 compiled, **0 warnings**);
  `clj-kondo`/`cljfmt` clean on both touched paths.
- **Mechanism verified first.** A scratch `layout/defstruct` nesting another
  from the same namespace, used as `:state` and read through `(get-field o :vib
  :phase)`, compiled and ran on `:interpreter` before the real edit — the
  same-namespace resolution `D4` anticipates.

**Not done in P10b.** `filter-state` (its heterogeneous fields are a separate
shape; folded into P10f) and all helper conversions (P10c–P10e).

---

## 2027-01-02T03:40Z — P10c: every xmp helper takes the entry records; a `:jvm` lowering fix

P10's headline goal is reached: **zero `^:process-scoped` annotations** remain in
`src/omkamra/xmp`. All 143 helpers — `voices`, `sequencer` and `mixer` — now take
the entry's `player` record and/or its `voices` record array as explicit
`:struct`/`[:struct]` parameters, and every call site, including the kernel's,
forwards them. Two commits, because the second is a `omkamra.dsp` fix the first
found.

**The plan's namespace split did not survive the call graph.** `{voices,
sequencer}` is one strongly-connected component (321 internal calls), and a
record-parameter definition may not call a `^:process-scoped` one (nor the
reverse), so those 124 helpers had to land together; `mixer` is a closed
component of its own and landed in the same pass. The conversion borrows the
**root** records, not sub-records (`D7`): the records were already named
`player`/`voices` inside every body, so no body changed — only parameter lists
and a call-site prefix — and `§3.11` step 5's `lfo`/`voice` projections move to
P10f.

**The transform.** `rewrite-clj.zip/postwalk` with `z/sexpr` is O(n²) on a whole
file (it realizes each subtree), which aborted a first attempt after >1 min; it
was replaced by a linear, string/comment-aware scanner (5 ms). Three bugs the
preview or the compiler caught and fixed:

- helper names collide across namespaces (`apply-extended` exists in both
  `sequencer` and `voices`), so the dependency analysis had to key on
  `[namespace name]`, not the bare name;
- the anchor `(dsp/defn reset-row` is a prefix of `(dsp/defn reset-row-state`, so
  param insertion had to require a delimiter after the name;
- the transformation itself was otherwise comment-preserving and body-free.

**A real `:jvm` lowering bug, fixed in `ac4e71e`.** The conversion made
`begin-tick` pass two `(if …)` arguments to `voices/tick`, and `begin-tick$spec1`
referenced `if_result__3`/`__7` it never declared. Cause:
`emit-record-param-call` hoisted arguments with `(mapv :value args)`, dropping the
statements of any argument that lowered to a compound fragment (an `if` declares
the local its value names). Every code-generating target failed with `JVM local
has no slot`; the interpreter read the missing local as nil and failed
differently. `hoist-fragments` emits each fragment's statements in argument order
and hoists only a still-computed value. A minimal repro (a record-parameter
callee with two `if` arguments) compiled on `:interpreter` and not `:jvm`; after
the fix it passes on both. The DSP regression test
`a-compound-argument-to-a-record-parameter-callee-is-kept` errors on both targets
without the fix (`R5`).

**Gates.** XMP suite green **202 tests / 3,764 assertions / 0 failures**; the
`:omkamra.xmp` browser build compiles (176 files, 13 compiled, **0 warnings**);
`clj-kondo`/`cljfmt` clean; the DSP JVM suite green **550 / 4,098 / 0** (the fix
is a `.cljc` the whole DSP gate sees). The clj-kondo `unused-namespace` warning
for the `state` alias is suppressed with a `#_` ignore until P11 teaches the dsp
hook to read `:params` `:struct` references (`§3.12`).

**Not done in P10c.** P10f (sub-record projections, `filter-state`, magic
numbers, `:void`, dedup) and P10g (corpus parity against the pre-refactor
baseline, compile-time and artifact-size measurement, the DSP browser gate).

---

## HANDOFF

*(Single handoff. The four per-phase handoff sections that had accumulated
between entries — `## HANDOFF`, `after P8b`, `after P9`, `after P8c` — were
consolidated into this one; no pending item was dropped.)*

**Next:** P10f — the `§3.11` steps 3–5 polish. P10a–P10c are done; **zero
`^:process-scoped` remains in `src/omkamra/xmp`** (the conversion passes the root
`player`/`voices` records, `D7`). P10f, in any order that stays green:

- pass nested sub-records (`(get-field voices chn :vib)`, `(record-at voices
  chn)`) to the LFO/pitch helpers so one helper serves vib/trem/panb/insvib
  (`§3.11` step 5, `D7`);
- add the deferred `filter-state` shape and collapse the `filter-side` update;
- mark side-effecting helpers `{:return-type :void}`, replace `trunc-div` with
  `quot`, `(max lo (min hi x))` with `clamp`, flag ops with
  `bit-test`/`bit-set`/`bit-clear`, `if … 0` with `when`, chains with
  `cond`/`case`, and name the magic numbers/note markers as `def` constants;
- collapse the 11 `recall-*` helpers and the nibble extraction.

**Then:** P10g — the P10 gate: corpus parity against a fresh-JVM pre-refactor
baseline (`XMP-T11`), `dsp/compile` time and JS/Wasm artifact size, the browser
`D77` check.

**Then:** P11 — tooling, docs, and the final gate: `.clj-kondo` hooks for
`omkamra.dsp.layout/defstruct` `:params`/`:process :data`; mark `DSP-T9` and
`DSP-T10` superseded; update `ARCHITECTURE.md` and `src/omkamra/xmp/AGENTS.md`.

**Also owed:** browser (JavaScript/Wasm) runtime *checks* for the phases before
P1b — P1a's unsigned literals, P2's control forms, P3's `:void` helpers, P4a's
derived builtins, and P4b's `update-field!`. Their JVM tests only compile the IR
for JavaScript and Wasm. P1b's constants, P5's macros, P6's nested structs, P7's
record parameters, and P8's `data-field` now *have* browser checks (the source,
reference-instrument, compiler-equivalence, and testbed checks), which is the
pattern the others can follow.

**Verified state.** XMP JVM suite **202/3,764 / 0 failures** (re-run green after
P10c; its four-target compile test runs in parallel); `:omkamra.xmp` browser
build compiles with 0 warnings; the kernel's `record-offsets` counts 229 leaves
(227 before P10a, `+2` for the spare LFO `memory` cells of P10b); kernel compiles
for all four targets; `clj-kondo`/`cljfmt` clean. The DSP JVM suite is green at
**550/4,098/0** after the `:jvm` fix (`ac4e71e`); the DSP *browser* gate
(`run-all!`, with its parity/vector arms) has **not** been re-run since that fix
and is owed with P10g.
