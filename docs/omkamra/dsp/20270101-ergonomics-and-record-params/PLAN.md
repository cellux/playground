# `omkamra.dsp` Maturity & Ergonomics Upgrade (Proved by `omkamra.xmp`)

**Date:** 2027-01-01
**Target directory:** `docs/omkamra/dsp/20270101-ergonomics-and-record-params/`
**Affected projects:** `omkamra.dsp` (primary), `omkamra.xmp` (proving consumer)

---

## 1. Goals & Architectural Boundary

`omkamra.xmp` was built as a real-world stress test of `omkamra.dsp`. Its playback kernel (`src/omkamra/xmp/{kernel,sequencer,mixer,voices}.cljc`, ~4,930 lines, 146 `^:process-scoped` helpers) proved the compiler works end-to-end across targets, while exposing concrete ergonomics, expressiveness, and abstraction gaps.

**Goal:** Deliver a general `omkamra.dsp` maturity and ergonomics upgrade that closes those gaps across both worlds (JVM and browser/CLJS/SCI) and all four targets (`:interpreter`, `:jvm`, `:js`, `:wasm`), then refactor `omkamra.xmp` onto the new capabilities as proof that the design holds up in practice.

**Non-negotiable boundary:** Nothing specific to trackers or module playback enters `omkamra.dsp` (per `src/omkamra/xmp/AGENTS.md`). Every addition in `omkamra.dsp` must be a general language, IR, library, or host capability.

**Non-goals:**
- No runtime-opaque record pointers that break the SoA typed-array storage model of `:jvm`, `:js`, and `:wasm`.
- No ambient state inference (option A): `^:process-scoped` is replaced by explicit, `dsp/defstruct`-typed record/record-array parameters with lowering-time specialization.
- No tracker-specific PRNG in `omkamra.dsp` (`omkamra.xmp.voices/random-value` stays in `omkamra.xmp` because its third step `(bit-shift-left mixed 5)` matches `libxmp`, whereas `omkamra.dsp.library.noise/white-noise` uses `(bit-xor b (bit-shift-left b 5))`).
- No changes to tracker parsing, pattern flow (`omkamra.xmp.flow`), or browser UI layout beyond what the refactored kernel/ABI/pack indices require.
- No unmeasured behavior changes in `omkamra.xmp`: playback parity against `libxmp` must be preserved (or strictly unchanged on the corpus).

---

## 2. Background: Evidence from `omkamra.xmp`

| Finding | Location / Measurement |
|---|---|
| 146 `^:process-scoped` annotations (only 10 pure helpers omit it) | `sequencer.cljc` (10), `mixer.cljc` (18), `voices.cljc` (118) |
| ~487 dummy `0.0`/`0` else-branches and side-effect returns | `voices.cljc` (426), `sequencer.cljc` (33), `mixer.cljc` (28) |
| `:void` refused on non-process helper `dsp/defn` (`DSP-T9`) | `descriptor.cljc:670, 1141`, `ir/lowering.cljc:2719-2722` |
| No named constants usable in DSP bodies; layout offsets/flags hardcoded as ints | `voices.cljc:36-58`, `sequencer.cljc:36-58`, `DSP-T8` |
| Unsigned 32-bit hex literals overflow at runtime (`DSP-T10`) | `ir/lowering.cljc:183` (`(int form)` on `0xffff0000`) |
| No `quot`, `:int` `clamp`, `bit-test`/`bit-set`/`bit-clear`, `bool->int`, `update-field!` | `trunc-div` in `voices.cljc:273-280`; 19 `(max lo (min hi x))` sites; `flag-set?` returns `:int` |
| No `when`, `cond`, `case`, or counted loop (`dotimes`) | Deeply nested `if` chains (`retrig-addend`, `apply-effect`); manual `let`/`while`/`set!` loops |
| No typed `defstruct` views over `:data` regions | `pack.cljc` layout duplicated as comments + magic ints in `sequencer.cljc`/`voices.cljc` |
| User macros cannot expand inside captured DSP bodies | `omkamra.xmp.gen/defplayer-variants` wraps whole `(dsp/defn ...)` with `postwalk-replace` |
| ABI-neutral state field reader implemented inside XMP tests | `src/omkamra/xmp/tests/instance.clj` (`record-offsets`, `flat-reader`, `layout-reader`) |
| Linear interpolation re-implemented inline | `mixer.cljc:96` vs `omkamra.dsp.library.math/linear-interpolate` |
| Heavy repetition in XMP kernel | 11 `recall-*` helpers; 4 LFO field groups (`vib`, `trem`, `panb`, `insvib`); 19 nibble extractions; `:ideal` vs `:faithful` duplication in `mixer.cljc`; symmetric L/R updates; 22 quirk / 4 reader bit unpacks in `sequencer.cljc` |

---

## 3. Design & Deliverables

### 3.1 Recursive `dsp/defstruct` composition & cross-namespace struct dependencies

**Prerequisite for §3.2 and §3.9.** Currently `capture/capture-struct` (`capture.cljc:221-249`) captures no `:resolution`, `dsp/defstruct` (`dsp.cljc:241-250`) emits no `:dsp/dependencies`, `linker/resolve-structs` (`linker.cljc:470-496`) only resolves top-level `:state` `:struct` refs, and `descriptor/normalize-field` (`descriptor.cljc:461-493`) neither accepts `:struct` nor preserves `:struct-name`.

- **Capture & dependency emission:**
  - `capture/capture-struct` captures `:resolution` (aliases and refers, using the same `capture/resolution` helper as `capture-function`) over any `:struct` symbols inside the field vector (and any `def` constant symbols per §3.5).
  - `dsp/defstruct` emits `:dsp/dependencies` for any referenced nested `:struct` Vars (JVM and CLJS static builds) and constant Vars (§3.5).
  - `capture/capture-function` (`capture.cljc:190-196`) and `linker/external-dependencies` (`linker.cljc:402-408`) collect `:struct` references from `:params` (unwrapping one-element array vectors `[s]`), `:state`, and `:process :data`.
- **Recursive struct resolution in `linker.cljc`:**
  - `linker/resolve-structs` recursively resolves `:struct` inside struct `:fields`, `:params` (both `:struct s` and `:struct [s]`), `:state`, and `:process :data`.
  - Detect and reject recursive/cyclic struct embedding (e.g., struct `A` containing struct `A`, or `A -> B -> A`) with `:dsp/error :invalid-definition` naming the cycle.
- **Metadata preservation in `descriptor.cljc` / `ir/lowering.cljc`:**
  - `descriptor/normalize-field` accepts `:struct` (already expanded by the linker into `:fields` + `:struct-name`) and preserves `:struct-name` (the resolved qualified symbol / canonical struct id) on every nested sub-record in `expand-record` / `expand-state`.
  - Validate that every nested struct matches the declared struct type when passed to a `:struct`-typed parameter.
- **Acceptance criteria:**
  - A `dsp/defstruct` in namespace `B` can embed a `dsp/defstruct` from namespace `A` on JVM, in CLJS `.cljc` compilation, and in SCI source evaluation.
  - Cyclic struct definitions fail at link time with `:dsp/error :invalid-definition` naming the cycle.
  - Nested sub-records retain `:struct-name` in the lowered record binding metadata.

### 3.2 `dsp/defstruct`-typed record/record-array parameters (replaces `^:process-scoped`)

**Goal:** Remove `^:process-scoped` by allowing any helper `dsp/defn` to accept explicit state-record and record-array parameters typed by a `dsp/defstruct` Var, including nested struct fields.

**Pinned syntax (zero collisions with linker calls or tuple `nth`):**
- **Single-record parameter:** `{:name p :struct player-state}` (or `{:name lfo :struct lfo-state}`)
- **Record-array parameter:** `{:name vs :struct [voice-state]}` — a one-element vector unambiguously denotes an array of records of type `voice-state`. Empty vectors `[]` or vectors with 2+ elements are rejected with `:dsp/error :invalid-definition`.
- **Passing arguments at call sites:**
  - Single record symbol: `player` (bound to a declared record or a single-record param)
  - Record array symbol: `voices` (bound to a declared record array or a record-array param)
  - Single element of a record array: **`(record-at vs chn)`** — avoids collision with `(vs chn)` (rewritten to `(dsp/call ...)` by `linker/rewrite-calls`) and `(nth tuple i)` (which enforces constant indices and is pinned by `refuse-tuple-nth-*` refusal tests). `record-at` is valid **only** in argument position to a single-record `:struct` param (reject elsewhere with `:invalid-definition`).
  - Nested sub-record of a record: `(:vib v)` or `(get-field v :vib)` (where `:vib` names a sub-record field rather than a scalar leaf).
  - Nested sub-record of a record-array element: `(get-field vs chn :vib)` (valid in argument position to a single-record `:struct` param matching `:vib`'s `:struct-name`).
  - Update `field-leaf!` / `lower-field` / `lower-field-read` (or add a dedicated `resolve-record-arg`) so intermediate sub-record projections are accepted as arguments to `:struct` params while still rejected as scalar values!
- **Reading/writing fields on record & record-array parameters:**
  - Single-record param `p`: `(:field p)`, `(p :field)`, `(get-field p :field)`, `(get-field p :nested :leaf)`, `(set! (:field p) val)`, `(set-field! p :field val)`, `(set-field! p :nested :leaf val)`, `(update-field! p [:field] f & args)`.
  - Record-array param `vs`: `(get-field vs idx :field)`, `(get-field vs idx :nested :leaf)`, `(set-field! vs idx :field val)`, `(set-field! vs idx :nested :leaf val)`, `(update-field! vs [idx :field] f & args)`, `(aset (get-field vs idx :arr-field) elem val)`.
  - **`copy-record!`:** Extend `lower-copy-record!` (`ir/lowering.cljc:1699-1747`) to accept:
    - `(copy-record! dst-arr dst-idx src-arr src-idx)` for record-array params/state arrays (matching struct shapes), and
    - `(copy-record! dst-rec src-rec)` for single-record params/state records (bound to standalone records or array elements via `record-at` / nested sub-records) of matching struct shapes.
    - Reject copying into a `:constant true` record/array with the same `:invalid-definition` error as `reject-constant-store!`.
    - Evaluate index expressions **once** before per-leaf stores.
- **Lowering restrictions (preserving the single `state-base` across all 4 backends):**
  - A helper `dsp/defn` with one or more `:struct` / `[:struct]` parameters:
    - **May NOT** declare its own private `:state` (or specials) or scratch arrays.
    - **May NOT** call stateful non-record-param modules (e.g., an oscillator/filter with its own partition).
    - **May NOT** return a record value (only scalar or `:void`).
    - **May** call other record-param callees (forwarding any subset of its own record/record-array params, elements via `record-at`, or nested sub-records) and stateless pure helpers.
  - Record-param arguments at the root call site **must originate from entry-owned records** (the process entry's `:state`). Calling a record-param helper from a stateful non-entry module with that module's partitioned state is refused with `:invalid-definition`.
  - Under these invariants, every leaf inside every specialized callee resolves to the entry's own SoA `:state-layout` at `state-base = 0` — **zero backend storage changes across `:interpreter`, `:jvm`, `:js`, and `:wasm`**.
- **Top-down specialization & deterministic emission order:**
  - Replace bottom-up lowering of record-param callees in `lower-process` (`ir/lowering.cljc:3520`) with **demand-driven specialization** while lowering:
    1. Pure/non-record-param callees continue to be lowered bottom-up in `dependency-order` first, so `module-state-sizes` (and scratch start offset) is completely known before lowering the entry body (because record-param callees contribute **0** private state!).
    2. When lowering the entry body (or a specialized callee body) encounters a call to a record-param callee, compute a **canonical specialization key**: `[callee-id binding-signature]`, where `binding-signature` encodes, for each record/record-array param, its root entry state slot IDs + sub-record path + whether it receives a dynamic element index (a hidden `:int` param in the specialized signature).
    3. Reuse the cached specialized function ID if that key was already lowered; otherwise lower the callee body with those concrete entry record bindings (plus hidden `:int` element-index locals hoisted once at the call site), assign a deterministic ID (e.g., `ns/fn$spec0`, `ns/fn$spec1`, assigned in first-encounter order), and append it to the specialized-definitions list **after** any specialized callees it itself calls (post-order DFS = dependency-before-dependent emission order required by Wasm and JS!).
    4. Distinct call sites sharing the same root binding shape (e.g., `(advance-lfo (get-field voices chn :vib))` called from 5 places with different `chn` expressions) share **one** specialized helper taking `chn` as a hidden `:int` param. Different roots (`:vib` vs `:trem`) emit separate specialized helpers.
    5. Verify **Wasm `:f64` layout alignment** (`targets/wasm.cljc:145, 196, 316`): specialized callees copy the entry's exact `:state` slot list and `:call-partitions` metadata (or read the entry's computed layout directly), ensuring identical byte offsets at both `:f32` and `:f64`.
- **Standalone testability:** A helper taking `{:name lfo :struct lfo-state}` can be compiled/tested via a minimal wrapper process declaring `{:state [{:name lfo :struct lfo-state}]}`.
- **Inlining (`ir/inline.cljc`):**
  - Specialized record-param callees have absolute entry state indices (`state-base = 0`), so `requested-inline-ids` (`ir/inline.cljc:394`) must **not** rebase them by D19 `partition-base` — either inline with `base = 0` (substituting hidden element-index params) or skip inlining on record-param specializations when not `^:inline` (explicitly pin: skip `D19` rebasing for `state-base = 0` specialized callees; if marked `^:inline`, inline directly without rebasing so e.g. tiny helpers like `set-flag` or `hi-nibble` incur zero call overhead!).
  - Fix `inline-value` / `inline-statement` (`ir/inline.cljc:118-174, 286`) to also inline calls inside `:element-index` of `:state-load`, `:state-store`, `:array-load`, and `:array-store`.
- **Linker & vectors:** Add `record-at` to `linker/language-symbols` and `harness/vectors/structural-forms`.
- **Migration & removal of `^:process-scoped`:**
  1. Keep `^:process-scoped` working (deprecated) until `omkamra.dsp`'s own tests and `omkamra.xmp` migrate.
  2. Migrate `src/omkamra/dsp/tests/sharing.clj:95-218` (all 6 tests), `src/omkamra/dsp/harness/testbed.cljs:2165-2211, 6598-6600` (keeping `"JavaScript "` / `"Wasm "` row-name prefixes so `omkamra.dsp.harness.suites/coverage` stays `:total? true`), and `omkamra.xmp` (`sequencer.cljc`, `mixer.cljc`, `voices.cljc`).
  3. Remove `^:process-scoped` support from `capture.cljc`, `descriptor.cljc`, `ir/lowering.cljc` (including updating `entry-state-hint` at lines `1384-1402` to suggest declaring a `:struct` parameter instead of `^:process-scoped`), and `ir/inline.cljc`.
- **Acceptance criteria:**
  - Zero occurrences of `^:process-scoped` remain in `src/omkamra/dsp/` and `src/omkamra/xmp/`.
  - Helpers accepting `:struct s` and `:struct [s]` work with: (a) top-level records, (b) record arrays, (c) `(record-at arr dyn-idx)`, (d) nested sub-records `(:sub rec)` and `(get-field arr dyn-idx :sub)`, (e) multiple distinct roots (`:vib` and `:trem`) in one unit, and (f) both 2-arg and 4-arg `copy-record!` — across all 4 targets at both `:f32` and `:f64`.
  - Code-size check: calling a helper N times with the same record-array root (different dynamic indices) emits **one** specialized callable.
  - Refusal tests cover: private `:state` on a record-param callee, calling a stateful non-record callee, returning a record, passing a non-entry record from a stateful module, mutating a `:constant true` record param, wrong struct type, malformed `:struct []` / `:struct [a b]`, and `record-at` outside a call argument position.

### 3.3 Control-flow forms: `when`, `cond`, `case`, `dotimes`

All four are **built-in DSP front-end forms** (never delegated to `clojure.core` macros, whose expansions emit `let*`/`loop*`/`case*`). Lower them to existing IR (`:if`, `:while`, `:let`, `:block`) — **no new backend IR ops**.

- **`(when test body...)`:**
  - `test` must be `:boolean`; one or more body forms required.
  - Return type is `:void`. Discards any non-`:void` value produced by its final body form.
  - Rejected in value position with `:invalid-definition`.
- **`(cond test1 expr1 test2 expr2 ... [:else default-expr])`:**
  - Non-empty, even number of forms required (reject empty `(cond)`).
  - Non-`:else` tests must be `:boolean`; `:else` (if present) must be last.
  - In value position: `:else` is required and all branch types must match.
  - In statement (`:void`) position: `:else` is optional (missing `:else` lowers to a no-op; branch tails may be `:void` or discarded).
- **`(case expr val1 res1 val2 res2 ... [default])`:**
  - At least one clause (or default) required; reject empty `(case x)`.
  - `expr` is evaluated **once** into a fresh local; must be `:int`.
  - Each `val` is a compile-time `:int` constant (literal or `def` constant per §3.5), or a list/vector of `:int` constants for multi-value clauses (e.g., `(0 1 2)`).
  - Normalize all match keys to signed 32-bit int32 **before** duplicate checking (so `-1` and `0xffffffff` are caught as duplicates and rejected with `:invalid-definition`).
  - In value position: trailing `default` is required and all branch types must match.
  - In statement (`:void`) position: trailing `default` is optional (missing default lowers to a no-op).
- **`(dotimes [sym count-expr] body...)`:**
  - `sym` is a fresh local `:int` (cannot shadow an existing binding); one or more body forms required.
  - `count-expr` is evaluated **once** before the loop into a fresh `:int` local.
  - If `count-expr` is a compile-time constant `<= 0`, lower directly to a **no-op** (avoiding `loop-bound`'s `pos?` rejection at `ir/lowering.cljc:859`).
  - Otherwise lower using **pre-increment** so `continue` always advances and `sym` cannot be mutated to violate a static bound:
    ```clojure
    (let [__next 0
          __count count-expr]
      (while (< __next __count) ; carries {:max-iterations N} if count is constant N > 0
        (let [sym __next]       ; immutable loop index copy (reject set! on sym)
          (set! __next (+ __next 1))
          body...)))
    ```
  - Nested `while`/`dotimes` `break` and `continue` target the innermost loop.
  - Return type is `:void`. Discards any non-`:void` value produced by its final body form.
- **`descriptor.cljc` & `linker.cljc` & `vectors.cljc`:**
  - Update `descriptor/expression-type` (`descriptor.cljc:540-650`) for `when`, `cond`, `case`, and `dotimes`.
  - Add `when`, `cond`, `case`, `dotimes` to `linker/language-symbols` and `harness/vectors/structural-forms`.
- **Acceptance criteria:**
  - Tests cover value vs statement positions, type errors, empty `cond`/`case`, duplicate `case` keys (including `-1` vs `0xffffffff`), multi-value `case` clauses, `def` constants in `case`/`dotimes`, constant `dotimes` count `0`/`-1`, single evaluation of `case`/`dotimes` expressions, `continue`/`break` and nested loops in `dotimes`, immutability of `dotimes` `sym`, and non-`:void` discarded tails in `when`/`dotimes` across all 4 targets.
  - `omkamra.dsp.tests.vectors` partition assertion passes.

### 3.4 `:void` return type on non-process helper `dsp/defn`s (`DSP-T9`)

**Goal:** Allow side-effecting helper functions to declare `{:return-type :void}` and return nothing, eliminating dummy `0.0`/`0` returns.

- **Front-end changes:**
  - Keep `:float` as default `:return-type` for backward compatibility.
  - Update `descriptor.cljc:670` (`validate-expression-types!`) and `descriptor.cljc:1141` to allow `:return-type :void` on non-process helper definitions, while **keeping `:entry :function` compilation of a `:void` definition refused** (only `:process` entries and callees support `:void`).
  - **`:void` body tail rule (discard):** Align `:void` helpers with block-mode processes (`D151`) and `when`/`dotimes`: a `:void` helper's final expression may be `:void` **or** a value whose result is discarded (emitting its statements and dropping its value).
- **Bug fixes in `ir/lowering.cljc` and `ir/inline.cljc`:**
  - **`lower-call` (`ir/lowering.cljc:1895-1938`):** For a `:void` callee, emit `{:op :expression :value call}` into `:statements` and return a void fragment with `:value nil`. This fixes silent dropping of `:void` calls in **tail position** (`lower*` at `ir/lowering.cljc:2734, 2836`) and inside **`if` branches** (`branch-statements` at `ir/lowering.cljc:562-569`).
  - **Value-position refusal:** Reject any `:void` call used in value position (RHS of `let`, operator/call arg, return of non-`:void` function, `set!` RHS, `cond`/`case` value branch) with `:dsp/error :invalid-definition`.
  - **`inline-call` (`ir/inline.cljc:227-237`):** Handle `:void` callees without unconditionally calling `(pop statements)` / `(peek statements)` expecting a trailing `:return` (emit all statements and return void fragment). Also guard empty statement vectors.
  - **`DSP-T9` diagnostic:** When a callee's body disagrees with its declared `:return-type`, include `:dsp/definition` naming the **callee** in the error message and data.
- **Backends:** Verify `:void` helper emission on `:interpreter` (`nil`), `:jvm` (`V` descriptor + `return`), `:js` (no `return`), and `:wasm` (no result type).
- **Acceptance criteria:**
  - `:void` helpers called in tail, `if`-branch, `when`, `cond`, `case`, `while`, `dotimes`, and `do` positions compile and execute side effects properly on all 4 targets (both inlined and non-inlined).
  - `:void` call in value position fails with `:invalid-definition`.
  - Compiling a `:void` definition with `:entry :function` fails with `:invalid-definition`.
  - Return-type mismatch errors name the offending callee definition.
  - `DSP-T9` is marked superseded in `src/omkamra/dsp/TRAPS.md`.

### 3.5 Ordinary Clojure `def` constants

**Goal:** Allow ordinary Clojure/CLJS/SCI `def` Vars holding scalar constants to be referenced **everywhere a scalar constant is accepted** in DSP definitions.

- **Supported constant types:**
  - Signed 32-bit `:int` (including unsigned 32-bit literals `[-2147483648, 4294967295]` per §3.6)
  - `:float` (`#dsp/float`, or `Double`/`Float` on JVM; on CLJS/SCI `#dsp/float` or source-recovered float spelling)
  - `:boolean` (`true` / `false`)
  - Reject everything else (functions, maps, vectors, sets, keywords, symbols, atoms, `nil`, strings, out-of-range ints) with `:dsp/error :invalid-definition` naming the Var and value type.
- **Allowed positions (everywhere a scalar constant is accepted):**
  - Expressions, `set!` / `set-field!` / `data-field-set!` values, `(data-load ...)` / `(data-field ...)` offsets
  - `case` match keys
  - `dotimes` counts and `(while ... {:max-iterations N})`
  - `(nth tuple N)`
  - `(array :int N)` / `(array :float N)` sizes
  - `:state` and `dsp/defstruct` `:init` and `:size` fields
- **Capture, CLJS, and SCI plumbing (preserving `DSP-T8` typo diagnostics):**
  - Walk value-position symbols (outside lexical bindings: `params`, `:state`, `let`, `dotimes`, `with-buffers`) in `capture` **after** user macroexpansion (§3.7).
  - **Do NOT emit `(var ns/sym)` for unresolved symbols** (which would turn typos into Clojure compiler errors instead of DSP's `:invalid-definition`). Check resolution first:
    - **JVM:** `ns-resolve` in the caller's namespace (excluding `clojure.core` and `linker/language-symbols`). If it resolves to a Var, include it in `:dsp/dependencies` as `(var ns/sym)`. If it does not resolve, leave it as a bare symbol so lowering produces DSP's standard unknown-local diagnostic.
    - **CLJS (JVM-side macroexpansion):** inspect `(:ns &env)` (`:defs`, `:requires`, `:uses`). If the symbol resolves to a known Var in the CLJS namespace or a required namespace, emit `(capture/constant-entry ns/sym)` (or the Var expression for descriptor Maps) into `:dsp/dependencies`.
  - **Fix `capture/carried-definitions` (`capture.cljc:270-275`):** Currently filters `(or (map? dependency) (var? dependency))`, which drops raw scalar constants! Represent constant entries as `{:dsp/kind :constant :type :int|:float|:boolean :value v}` (created by `capture/constant-entry`), which *are* maps and survive `carried-definitions` on both JVM and CLJS.
  - **SCI (`src/omkamra/dsp/sci.cljc`):**
    - Extend `source-reader` annotation so top-level `(def name literal)` forms in SCI source strings preserve float spellings (`2.0` -> `#dsp/float 2.0`).
    - In `evaluate-source`, collect scalar `def` constants from the SCI namespace (without executing arbitrary side effects) and merge them into the returned `:constants` / `:definitions` map passed to `linker/link`.
  - **Link-time resolution & phase ordering:** Resolve and substitute `def` constants in `:state` and `dsp/defstruct` `:init`/`:size` **before** calling `descriptor/normalize` / `descriptor/normalize-struct` (`linker.cljc:88, 160`), since Malli's `StateSource` (`descriptor.cljc:127`) requires `pos-int?` for `:size` and rejects bare symbols. The linker verifies each referenced constant entry is a valid scalar constant (`:int` in int32 range, `:float`, or `:boolean`) and substitutes its typed `:const` value across all allowed positions. Reject constants used in call-head position (`(my-const 1)`), in `update-field!`'s callable `f` position, or as `set!` targets (`(set! my-const 1)`).
  - **Conflict rule:** Maps with `:dsp/kind :function` or struct descriptors remain DSP definitions/structs (never constants). Ordinary `def` constants never collide with `dsp/def`.
- **Acceptance criteria:**
  - `(def c 42)`, `(def f #dsp/float 0.5)`, `(def mask 0xffff0000)`, and `(def flag true)` work in expressions, `case` clauses, `dotimes` bounds, `:state`/`:defstruct` `:init`/`:size`, `(array :int N)`, `:max-iterations`, and `(nth tuple N)` across JVM, CLJS `.cljc`, and SCI source evaluation.
  - Unknown local typos still produce DSP's `:invalid-definition` (unknown local) error rather than a Clojure compiler error.
  - Non-constant `def` values (`[1 2]`, `{:a 1}`, `nil`, `"s"`, `fn`) fail cleanly with `:invalid-definition` naming the symbol.
  - `(set! my-const 1)` and `(my-const 1)` fail cleanly with `:invalid-definition`.

### 3.6 Unsigned 32-bit integer literals (`DSP-T10`)

**Goal:** Accept unsigned 32-bit integer literals such as `0xffff0000` and `0x80000000` in DSP bodies, `:int` `def` constants (§3.5), and `case` match keys (§3.3) without throwing `ArithmeticException: integer overflow`.

- **Rule:**
  - Centralize int32 literal normalization in one helper (used by `ir/lowering.cljc:183`, `capture/constant-entry`, `linker`, and `case`):
    - Accept integers in `[-2147483648, 4294967295]` and convert to signed 32-bit two's-complement (`unchecked-int` on JVM; `(bit-or n 0)` in CLJS/JS).
    - Reject integers outside `[-2147483648, 4294967295]` (e.g., `0x100000000`, `-2147483649`) at compile/link time with `:dsp/error :invalid-definition`.
- **Acceptance criteria:**
  - `0x7fffffff`, `0x80000000`, `0xffff0000`, `0xffffffff`, and `-2147483648` compile and evaluate identically to their signed equivalents on all 4 targets.
  - `0x100000000` and `-2147483649` fail with `:invalid-definition`.
  - `DSP-T10` is marked superseded in `src/omkamra/dsp/TRAPS.md`.

### 3.7 User macro expansion inside DSP bodies

**Goal:** Allow user-defined Clojure/CLJS/SCI macros to expand inside DSP bodies.

- **Exact expansion order (fixing `source-reader/box-body` interaction):**
  1. **Run `source-reader` float-literal boxing FIRST** on the unexpanded `&form` (so macro arguments in SCI/CLJS arrive already carrying `#dsp/float` boxes — preventing `box-body` from re-reading unexpanded macro call text and wiping out expansions!).
  2. **Run scope-aware user macro expansion** in `capture/capture-function` (tracking `params`, `:state`, `let`, `dotimes`, `with-buffers` lexical bindings):
     - **Precedence:** `linker/language-symbols` (including `when`, `cond`, `case`, `dotimes`, `update-field!`, `data-field`, `record-at`, etc.) and lexical bindings **always win** and are never macroexpanded.
     - **Macroexpander callback:** Because `capture/capture-function` is portable compiled code and cannot inspect SCI's `*ns*` directly, accept an explicit `(macroexpand-step form)` callback passed from:
       - **JVM (`dsp.cljc`):** resolves via `ns-resolve` against caller namespace + `&env`; expands if `(and (var? v) (:macro (meta v)))` by invoking `(apply @v form &env (rest form))`.
       - **CLJS (`dsp.cljc`):** resolves macro Vars from `:require-macros`, `:use-macros`, and self-required `.cljc` macro namespaces in `(:ns &env)` (NOT `(:requires &env)` / `*ns*`!). Note: float literals emitted directly by `.cljc` macro templates use `#dsp/float` (`DSP-T4`), and JVM macro outputs also run through `source-reader/box-float-literals`.
       - **SCI (`sci.cljc` bootstrap):** resolves SCI-defined macros in the caller's SCI `*ns*` (using `resolve` / `meta :macro`) and invokes the macro function; `source-reader` boxes floats in top-level `defmacro` forms in SCI source strings.
     - **Bounded depth:** cap expansion depth (e.g., 64 steps per site) and fail with `:dsp/error :invalid-definition` on suspected infinite macro recursion.
  3. **Run dependency & constant collection** (`reference-symbols` + value-position `def` constant discovery) on the **expanded** body, so helper calls, `:struct` refs, and `def` constants introduced by macros are captured properly.
- **Note on `omkamra.xmp.gen`:** `defplayer-variants` generates two top-level `(dsp/defn ...)` definitions (`kernel` and `kernel-faithful`). In-body macros replace repetition *inside* definitions; `defplayer-variants` itself can remain a tiny top-level generator (and `.clj-kondo/hooks/xmp.clj` stays in sync if changed).
- **Acceptance criteria:**
  - User macros expanding to DSP forms (`when`, `set-field!`, helper calls, `def` constants, `#dsp/float` literals) work on JVM, in CLJS `.cljc` compilation, and in SCI source evaluation.
  - Float arguments passed to a user macro in SCI/CLJS preserve `:float` typing (`2.0` stays float).
  - Built-in forms (`when`, `cond`, `case`, `dotimes`, `if`, `let`, ...) are never hijacked by `clojure.core` macros.
  - Diverging recursive macros hit the depth cap and fail with `:invalid-definition`.
  - Macros expanding to unsupported Clojure special forms (`loop*`, `fn*`, `.`, `new`) fail cleanly with the standard unsupported-expression diagnostic.

### 3.8 Builtins & state shorthand

- **Derived builtins in `omkamra.dsp.builtins` (zero backend changes!):**
  - `quot`: `:derived`, signature `[:int :int] -> :int`, expands to `(/ a b)` — signed 32-bit truncating integer division toward zero with D12 guards (`/ 0 -> 0`, `INT_MIN / -1 -> INT_MIN`) is **already implemented** on all 4 targets (`interpreter.cljc:595`, `jvm.clj:481, 781`, `js.cljc:520`, `wasm.cljc:691`, tested in `harness/catalog.cljc:664-666`).
  - `bool->int`: `:derived`, signature `[:boolean] -> :int`, expands to `(if b 1 0)`.
  - `bit-test`: `:derived`, signature `[:int :int] -> :boolean`, `clojure.core` bit-index semantics (`0..31`): `(not= 0 (bit-and x (bit-shift-left 1 n)))` (works identically for bit 31 because `1 << 31` is `0x80000000` / `-2147483648`).
  - `bit-set`: `:derived`, signature `[:int :int] -> :int`, expands to `(bit-or x (bit-shift-left 1 n))`.
  - `bit-clear`: `:derived`, signature `[:int :int] -> :int`, expands to `(bit-and x (bit-not (bit-shift-left 1 n)))`.
  - `clamp`: add `[:int :int :int] -> :int` overload alongside existing `[:float :float :float] -> :float`.
- **Bug fix in `lower-builtin-derived` (`ir/lowering.cljc:505`):**
  - Currently hardcodes `(first (:signatures entry))` instead of resolving overloads via `builtins/resolve-signature`. Fix `lower-builtin-derived` to lower argument expressions first, match the signature overload by actual argument types, and expand with the matched signature's return type (so both `:float` and `:int` `clamp` work).
- **State shorthand `update-field!` in `ir/lowering.cljc`:**
  - Pinned syntax: `(update-field! rec [selectors...] f & extra-args)`
    - Single record: `(update-field! player [:order] + 1)`
    - Record array: `(update-field! voices [chn :volume] clamp 0 64)`
    - Nested struct: `(update-field! voices [chn :vib :phase] + rate)`
  - Return type is `:void` (matching `set-field!`).
  - **Callable `f` position in capture & linker:** Treat `update-field!`'s 4th element (`f`) as a **callable head** (never a value-position `def` constant) in `capture/reference-symbols`, `capture`'s constant walker (§3.5), `linker/external-dependencies`, `linker/call-sites`, and `linker/rewrite-calls`, so user `dsp/defn` helpers passed as `f` are captured into `:dsp/dependencies` and rewritten to `(dsp/call ...)` identically to direct calls.
  - Evaluates selector index expressions **once** into fresh locals, reads the current field value, computes `(f current extra-args...)`, and stores back via `set-field!`.
  - Rejects `:constant true` records via `reject-constant-store!`.
- **Vectors & parity (`harness/vectors.cljc`, `tests/vectors.clj`):**
  - Register `update-field!` in `linker/language-symbols` and `harness/vectors/structural-forms`.
  - Add vector entries for `quot`, int `clamp`, `bool->int`, `bit-test`, `bit-set`, and `bit-clear` (tested at both `:f32` and `:f64`, covering negative dividends, `INT_MIN / -1`, `/ 0`, and bit indices `0`, `15`, `30`, `31`).
- **Acceptance criteria:**
  - All 4 targets agree on every new operator vector at both `:f32` and `:f64`.
  - `update-field!` evaluates dynamic record indices once and rejects `:constant true` records.
  - `omkamra.dsp.tests.vectors` and `omkamra.dsp.tests.refusals` pass.

### 3.9 Typed `defstruct` views over `:data` regions

**Goal:** Eliminate duplicated stride/offset arithmetic between host packers (like `omkamra.xmp.pack`) and DSP kernels by letting `:data` declarations attach a `dsp/defstruct` element schema.

- **Lightweight runtime-only namespace (`D77` preservation):**
  - `omkamra.xmp.pack` is pure `.cljc` and must NOT pull in `omkamra.dsp.compiler`/`malli`/`squint`/`sci` (`compiler.cljc:18`, `D77`).
  - Expose `defstruct` (macro, with `:cljs` `:require-macros` self-support) alongside `region-layout` / `field-index` / `region-stride` in a lightweight runtime-only namespace (`omkamra.dsp.layout`, depending only on pure Clojure/ClojureScript data with zero compiler deps, re-exported/delegated from `omkamra.dsp`). Thus `omkamra.xmp.state.cljc` requires **only** `omkamra.dsp.layout` — never `omkamra.dsp` — so `omkamra.xmp.pack` never pulls `malli`/`squint`/`sci` into its dependency graph.
- **Declaration & capture/linker wiring:**
  - Extend closed Malli map `DataSource` (`descriptor.cljc:163-167`) with optional `:struct`.
  - Update `capture/capture-function`, `linker/external-dependencies`, and `linker/resolve-structs` to resolve `:struct` refs in `:process :data`.
  - Validation: all flattened leaf fields of the struct must match the region's scalar value type (`:int` for `:i32`/`:i16`, `:float` for `:f32`/`:f64`). Reject dynamic arrays and type mismatches with `:invalid-definition`.
- **Pinned access syntax (lowers directly to `:data-load` / `:data-store` — zero backend changes):**
  - `(data-field :region idx :field)` — indexed record read: element at `(+ (* idx stride) field-offset)`.
  - `(data-field :region :field)` — single-record shorthand (implicit index `0`, valid for any struct-typed `:data` region).
  - `(data-field :region idx :nested :leaf)` — nested flat struct field access.
  - `(data-field-set! :region idx :field value)` and `(data-field-set! :region :field value)` — write access on `:read-write` regions only (same check as `data-store`).
  - Register `data-field` and `data-field-set!` in `linker/language-symbols` and `harness/vectors/structural-forms`.
- **`omkamra.xmp.pack` simplification:**
  - Currently `:subinstruments` and `:tracks` store raw element offsets (multiples of `16` and `8`), not record indices (`pack.cljc:274, 450`, `voices.cljc:754`, `sequencer.cljc:260`).
  - To simplify the code as much as possible, **convert `:subinstruments` and `:tracks` offsets in `pack.cljc` (plus `scan.cljc` and tests) to record indices** (bumping `header-version` from `8` to `9`), so the kernel accesses every struct-typed region uniformly with `data-field` and zero `(quot base 16)` / `(quot track 8)` math.
- **Acceptance criteria:**
  - Reading/writing struct-typed `:data` regions works on all 4 targets; `:read`-only regions refuse `data-field-set!`; unknown field names or type mismatches fail at lowering time with `:invalid-definition`.
  - `omkamra.xmp.pack` imports no `malli`/`squint`/`sci`/`omkamra.dsp.compiler` (`D77`).
  - `omkamra.xmp` shares struct definitions for `:header`, `:channels`, `:instruments`, `:subinstruments`, `:envelopes`, `:samples`, `:program`, and track events between `pack.cljc` and the DSP kernel.

### 3.10 ABI-neutral state field reader in `omkamra.dsp`

**Goal:** Lift `src/omkamra/xmp/tests/instance.clj`'s `record-offsets` / `flat-reader` / `layout-reader` into a public, portable API in `omkamra.dsp.instance` (and re-export from `omkamra.dsp` if appropriate), fixing its latent bugs.

- **Exact API:**
  - `(record-offsets artifact-or-instance)` — resolves `:abi` from either `(:abi x)` (artifact) or `(get-in x [:artifact :abi])` (instance from `instance.cljc:79-85`). Returns map keyed by full dotted keyword paths **preserving nested structs** (e.g., `:voices.vib.phase`, `:player.row`, `:counter`), mapping to logical state offsets.
  - `(state-reader artifact-or-instance)` — precomputes lookup metadata once (zero allocation per read after creation) and returns a 1- and 2-arity function:
    - `(r :player.row)` — reads scalar state or single-record field (index `0`).
    - `(r :voices.vib.phase chn)` — reads record-array field (or nested struct field) at element index `chn`.
    - For array fields inside records, supports `(r :voices.taps chn elem)` or a clear 3-arity (documenting exact indexing `(offset + chn * elem-stride + elem)` per `:records` metadata).
- **Bug fixes over `omkamra.xmp.tests.instance`:**
  1. **Primitive interpreter arenas:** Do NOT blindly hint `^objects` (`instance.clj:81`); handle `float[]` / `double[]` (`Float32Array` / `Float64Array` on CLJS) when `(float-arena? ir)` is true (`targets/interpreter.cljc:504-510`).
  2. **Unified `:boolean` return values:** Return Clojure `true`/`false` uniformly on both `:interpreter` (already boolean) and `:jvm` (which stores `int` `1`/`0`). Update `src/omkamra/xmp/kernel_test.clj:1098` accordingly.
  3. **No reflection (`XMP-T10`):** Use type-hinted primitive array reads on JVM (dispatching once at reader construction on array class).
  4. **Document target support:** Full support for `:interpreter` and `:jvm` artifacts/instances; document `:js`/`:wasm` reader status clearly based on what their instance ABI exposes.
- **Acceptance criteria:**
  - Works on both compiled artifacts and `dsp/create-instance` instances across `:interpreter` and `:jvm`.
  - Handles all-float arenas, mixed int/float arenas, `:boolean` slots (returning `true`/`false` uniformly), scalar state, single records, record arrays, and nested structs inside record arrays.
  - Zero reflection warnings (`*warn-on-reflection* true`) on JVM.
  - `omkamra.xmp.tests.instance` delegates to `omkamra.dsp.instance/record-offsets` and `state-reader`.

### 3.11 Proving refactor in `omkamra.xmp`

Refactor `omkamra.xmp` to exercise every capability above:

1. **New leaf namespace `omkamra.xmp.state`:**
   - Place shared `defstruct` definitions (`player-state`, `lfo-state` with the 4 shared fields `phase`/`rate`/`depth`/`type`, `filter-state`, `voice-state` embedding `vib`/`trem`/`panb`/`insvib` as nested `lfo-state` structs) and shared `:data` layout structs (`header-layout`, `channel-layout`, `instrument-layout`, `subinstrument-layout`, `envelope-layout`, `sample-layout`, `program-layout`, `event-layout`) in `src/omkamra/xmp/state.cljc` to avoid circular requires (`kernel` -> `sequencer` -> `voices`). `omkamra.xmp.state.cljc` requires **only** `omkamra.dsp.layout` (never `omkamra.dsp`) so `omkamra.xmp.pack` stays free of compiler dependencies (`D77`).
   - Add `omkamra.xmp.state` to `src/omkamra/xmp.cljs`'s `:require` list (per `src/omkamra/xmp/AGENTS.md`).
   - Update key paths in `src/omkamra/xmp/kernel_test.clj:1120, 1163` and `src/omkamra/xmp/tests/reference.clj:98-130` for any nested struct fields (e.g., `:voices.vib.phase`, `:voices.filter.cutoff`).
2. **Eliminate all `^:process-scoped` annotations:**
   - Convert all 146 helpers in `sequencer.cljc` (10), `mixer.cljc` (18), and `voices.cljc` (118) to explicit `:struct` / `[:struct]` parameters (`player`, `voices`, `voice`, `lfo`, etc.).
3. **Replace raw magic numbers & duplicated layouts:**
   - Switch `pack.cljc` (and `scan.cljc` + tests) `:subinstruments` and `:tracks` to record indices (`header-version` 9), and read all struct-typed `:data` regions via `data-field`.
   - Name `:fx` flags, `:note-flags`, note markers (`129`/`130`/`131`), period constants (`13696.0`, `428.0`), and effect codes as `def` constants (using unsigned hex literals like `0xffff0000` where clearer).
4. **Simplify control flow & remove dummy returns:**
   - Mark side-effecting helpers `{:return-type :void}`.
   - Replace `if ... 0.0`/`0` with `when`, nested `if` chains (`retrig-addend`, `apply-effect`, `midi-live-byte`, etc.) with `cond`/`case`, and manual `while` counters with `dotimes`.
   - Replace `trunc-div` with `quot`, `(max lo (min hi x))` with `clamp`, flag ops with `bit-test`/`bit-set`/`bit-clear`, `0`/`1` predicate helpers with `:boolean` (using `bool->int` where an int is needed), and inline `set-field!`/`get-field` updates with `update-field!`.
   - Mark `omkamra.dsp.library.math/linear-interpolate` (`src/omkamra/dsp/library/math.cljc:29`) `^:inline` and reuse it in `mixer.cljc` (keeping the fixed-point `linear = 2` branch for `:faithful` mode).
   - Keep `random-value` in `omkamra.xmp.voices` (for exact `libxmp` xorshift parity).
5. **Remove XMP-side duplication:**
   - Collapse the 11 `recall-*` effect-memory helpers using a shared helper or small user macro.
   - Collapse `advance-lfo`, `set-lfo`, `set-lfo-waveform`, and LFO reads into helpers taking the nested `lfo-state` struct directly.
   - Factor nibble extraction (`hi-nibble` / `lo-nibble`) across the 19 sites.
   - Deduplicate `:ideal` vs `:faithful` shared scaffolding in `mixer.cljc` (`prepare-position`, zero-vol reset, ramp countdown, `arm-anticlick` / `voice-discharge`).
   - Factor symmetric left/right channel updates (e.g., `filter-side` state update).
   - Simplify `sequencer/begin!`'s 22 quirk / 4 reader bit unpacks with a small macro or helper driven by the module definitions.
   - Switch `omkamra.xmp.tests.instance` to `omkamra.dsp.instance/{record-offsets,state-reader}` (and update `kernel_test.clj:1098` boolean assertions).

### 3.12 Tooling & `.clj-kondo` hooks

- Update `.clj-kondo/hooks/dsp.clj` (and register `omkamra.dsp.layout/defstruct` alongside `omkamra.dsp/defstruct` in `.clj-kondo/config.edn`):
  - Include `:params` (unwrapping `:struct s` and `:struct [s]`) and `:process :data` (`:struct s`) in `references-node` (`hooks/dsp.clj:29-40`).
  - Update `dsp-defstruct` (`hooks/dsp.clj:50-56`) to analyze its field vector for nested `:struct` and `def` constant references instead of emitting `(def name nil)`.
  - Ensure `when`, `cond`, `case`, `dotimes`, `update-field!`, `data-field`, `data-field-set!`, and `record-at` lint cleanly without false positives.
- Keep `.clj-kondo/hooks/xmp.clj` in sync if `omkamra.xmp.gen` changes.

---

## 4. Key Architectural Risks & Mitigations

| Risk | Impact | Mitigation |
|---|---|---|
| **Code-size / compile-time blowup** from specializing ~146 XMP helpers | Slow `dsp/compile` (already ~2.8s for `:jvm`), oversized JS/Wasm output | Specialize **per distinct root binding shape**, not per call site; pass dynamic record-array indices as hidden `:int` params. Measure compile time and emitted artifact size before and after. |
| **Wasm `:f64` layout drift** between entry and specialized callee | Misaligned loads/stores on Wasm `:f64` | Specialized callees inherit the entry's exact `:state` slot list and `:call-partitions` metadata so `definition-layout` produces identical byte offsets at `:f32` and `:f64`. |
| **Two-world float literal mismatch** in `def` constants and macros | Wrong `:int` vs `:float` type in CLJS/SCI | Box `source-reader` float spellings **before** macroexpansion; require `#dsp/float` for `.cljc` float `def` constants and macro-emitted floats (`DSP-T4`); annotate top-level `def`/`defmacro` forms in SCI. |
| **`clojure.core` macros shadowing DSP forms** | Broken expansions emitting `let*`/`loop*`/`case*` | Check `linker/language-symbols` and lexical bindings *before* macro lookup during capture; never expand DSP forms/builtins through Clojure. |
| **`D77` browser bundle bloat** from `pack.cljc` sharing `defstruct`s | `malli`/`squint`/`sci` pulled into player bundle | Host-side `region-layout` / `field-index` helpers live in a lightweight runtime-only namespace (`omkamra.dsp.layout`). |
| **`dotimes` + `continue` infinite loop / `count <= 0`** | Hang or `loop-bound` failure | Pre-increment lowering with immutable `sym`; constant `count <= 0` lowers to a no-op. |
| **Breaking `omkamra.xmp` playback parity** during refactor | Subtle tracker regression on 1 of 170 modules | Refactor incrementally; compare tick-by-tick against a **fresh-JVM baseline captured from the same pre-refactor commit** (`XMP-T11`), plus whole-module WAV checks on `bookworm.it`, `it_channel_filter.it`, and `bidi_sync.it`. |
| **Forgetting `harness/vectors` / `refusals` partitioning** | `omkamra.dsp.tests.vectors` failure | Register every new language symbol / builtin / `:dsp/error` kind in `linker/language-symbols` and `harness/vectors` in the same change. |
| **Stale CLJS builds / `defonce` caches** | False-green verification | Follow `RULES.md` (`R3`, `R4`, `R5`, `R8`), `XMP-T9`, and `R9` (fresh JVM before final corpus comparison). |

---

## 5. Verification & Acceptance Gates

All changes must satisfy:

1. **`omkamra.dsp` gate:**
   - `(omkamra.dsp.tests.suite/run-all!)` passes across JVM, JS, and Wasm, including operator vectors (at `:f32` and `:f64`), refusals, budgets, `suites/coverage` `:total? true`, and 4-target parity.
   - `clj-kondo` (with updated hooks) and `cljfmt check` clean on touched `omkamra.dsp` paths (`R4`).
   - New checks proven capable of failing (`R5`).
2. **`omkamra.xmp` gate:**
   - `(omkamra.xmp.tests/run-jvm)` passes (including updated `pack_test`, `scan_test`, and `kernel_test` for `header-version` 9, nested struct paths, and boolean `state-reader` values).
   - Zero `^:process-scoped` annotations anywhere in `src/omkamra/dsp/` or `src/omkamra/xmp/`.
   - **Corpus parity:** 240-tick `dump-corpus!` against the pre-refactor baseline (same commit tree, fresh JVM, `XMP-T11`) shows **zero unintended diffs** across `test-modules/libxmp/`, and `cmp3.py` / `wavdiff.py` match expectations against seeded `libxmp` (`XMP_SEED=20250101`).
   - **Browser build (`R8`) & `D77` check:** `:omkamra.xmp` Shadow build compiles cleanly with all refactored `.cljc` namespaces (including `omkamra.xmp.state`) served in `cljs-runtime/`. Separately verify that `omkamra.xmp.pack` and `omkamra.xmp.state` have zero transitive dependency on `omkamra.dsp.compiler`/`malli`/`squint`/`sci`/`wabt` (since the `:omkamra.xmp` dev shell intentionally requires `kernel`/`mixer`/`sequencer`/`voices` for `R8` compile coverage).
   - **Performance check:** Record `dsp/compile` time (JVM) and emitted artifact sizes (JS/Wasm) for `omkamra.xmp.kernel` before and after; confirm no regression that breaks practical dev/shipping budgets.
   - `clj-kondo` and `cljfmt check` clean on touched `omkamra.xmp` paths (`R4`).
3. **Documentation updates:**
   - Mark `DSP-T9` and `DSP-T10` superseded in `src/omkamra/dsp/TRAPS.md` (with reasons, never deleting entries).
   - Update `docs/omkamra/dsp/ARCHITECTURE.md` and `src/omkamra/xmp/AGENTS.md` to reflect record parameters, `omkamra.xmp.state`, new language forms, typed `:data` structs, `header-version` 9, and the removed `^:process-scoped` mechanism.
