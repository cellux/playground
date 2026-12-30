# Diary — omkamra.dsp Adjustments (2026-12-30)

Append-only log of completed work for [`PLAN.md`](PLAN.md).

## Rules

- Every entry must include a timestamp.
- Earlier entries must never be edited.
- Pending work is tracked in a single `HANDOFF` section at the end of the file, updated before every context flush so the agent can pick up where it left off.

## 2026-12-30T09:13Z — Phases 1–3 done; E2 done on the JVM

Implemented and verified on the running dev JVM:

- **Phase 1** — `B5` (removed the empty `src/omkamra/dsp/instance/`), `D` Notes
  11/15/17/21/22 (docstrings/comments), `A6` (`kernels.wasm` named beside
  `kernels.js`), `B3` (`unwrap-reference`), `C1` (`default-resolver`), and `D`
  Note 23 (moved `CURRENT_ARCHITECTURE.md` to `docs/omkamra/dsp/ARCHITECTURE.md`,
  updated to the current tree, `AGENTS.md` links updated; the new adjustments
  plan is listed first).
- **Phase 2** — `A1`/`A2` (`dsp/def` refuses through `:invalid-definition` on the
  JVM and in SCI, check before `assoc`, SCI `dsp/def` reads `capture/source-of`;
  two `:source` refusal entries added), `A4` (dropped the `:cljs` `world`
  resolver), `B1` (dropped `:compiler-options` and `SourceMetadata :ns`), `B2`
  (closed `ControlSource`; `tests/automation.clj` asserts the kind), `B7`
  (`registry/definition-id` is the one implementation), `B4` (both
  `lower-process` arities wrap `names/with-fresh-names`), `A5`
  (`lowering/invalid-ir` for the unlinked-call invariant; rule documented).
- **Phase 3** — `A3` (`source/prepare`; `debug/dump` runs it, so dumps reach
  `:dsp/dependencies`/`:definitions`/`:namespaces`/`:resolve` and source strings;
  new tests in `tests/debug.clj`), `C2` (`targets/jvm/compile-artifact`,
  `:initialize` on the artifact and per-instance maps; `dsp.cljc` deposits the
  shared base), `B6` (`instrument/program.cljc` no longer requires `hosts.jvm`;
  `hosts.jvm/instrument-pool` builds the kernels; 22 call sites migrated;
  `compile-instrument` no longer uses `requiring-resolve`).
- **Phase 4 (E2 only)** — added the `sequencer` accessors (`sequencer?`,
  `sequencer-channels`, `sequencer-f64?`, `sequencer-max-block-frames`) and
  `src/omkamra/dsp/offline.cljc` (`bounce-process!`, `bounce-target!`), with
  `src/omkamra/dsp/tests/offline.clj` registered in the JVM suite. The JVM suite
  is green: 420 tests, 3,6xx assertions (run again after E1).

`clj-kondo` and `cljfmt` are clean over `src/omkamra/dsp` and
`src/omkamra/dsp.cljc`.

## 2026-12-30T09:19Z — Phase 4 E1 and Phase 5 done

- **E1** — `omkamra.dsp.hosts.browser/process-runner` wraps an already-loaded JS
  `createKernel` factory or a `WebAssembly.Module` in the `omkamra.dsp.instance`
  artifact contract: `:invoke-context`, `:initialize`, `:reset`, `:destroy`, and
  `:create-instance` for independent instances. Precision, generator/effect
  detection, input/output widths, control arity, negative frames, and the Wasm
  frame capacity are all validated; a Wasm instance is seeded on creation.
- **Browser checks** — a shared `"offline process runner"` check bounces a
  stateful effect and a required-lane effect through `offline/bounce-process!`
  against the interpreter at both precisions and for both `:js` and `:wasm`, and
  drives the `create-instance`/`initialize!`/`reset!`/`destroy!` lifecycle. Rows
  are named `offline process runner (js)` / `(wasm)` so a target needle does not
  double-claim the shared check. `harness/suites.clj` and `tests/suites.clj` are
  updated (79 rows, shared 34).
- **Phase 5 gate** — `(omkamra.dsp.tests.suite/run-all!)` is green:
  - JVM: 420 tests, 3,631 assertions, 0 failures, 0 errors, 6 budgets met
    (~100s);
  - page: 79/79 checks; `js` 56/56, `wasm` 56/56, shared 1/1, 3 budgets each;
  - parity: 353 cases, 0 gaps; coverage 0 unowned.

`clj-kondo` and `cljfmt` are clean over `src/omkamra/dsp` and
`src/omkamra/dsp.cljc`.

## 2026-12-30T09:46Z — review findings addressed

Every finding in [`REVIEW.md`](REVIEW.md) is fixed and re-verified:

1. `ir/inline.cljc` now carries the Note 13 comment explaining why the
   `inl__<n>__<local>` counter is a private deterministic atom rather than
   `names/fresh`.
2. `offline.cljc` validates main-phase `:lanes`/`:shared` curve lengths against
   `:frames` up front (`check-main-controls!`).
3. `normalize-tail` validates `:fixed-frames`, `:max-frames`, `:threshold`
   (finite, non-negative), and `:quiet-frames` (positive integer);
   `bounce-process!` validates `:block-size` and `:sample-rate` before casting
   and checks `:output`'s shape before its length; `bounce-target!` checks
   `:output`'s shape too. `tests/offline.clj` covers each refusal.
4. `run-bounce!` now reports a cumulative `:offset` against an overall
   `:total-frames` (`main + tail bound`) during both phases, with a tail-progress
   assertion.
5. The browser check now bounces a generator, a required-lane effect, a stereo/
   planar effect with a **required shared** control, and a non-zero `:state`
   `:init`, at both precisions on both targets, plus the lifecycle and refusal
   cases.
6. Housecleaning: `docs/omkamra/dsp/20261023-mvp/LIBRARY.md` moved to
   `docs/omkamra/dsp/LIBRARY.md` (and `library/doc.clj` writes there); the durable
   decisions are recorded in [`DECISIONS.md`](DECISIONS.md) as `D145`–`D150`.

Re-run gate: `421` JVM tests, `3,651` assertions, `0` failures; page `79/79`;
`js 56/56`, `wasm 56/56`, shared `1/1`, parity `353` cases, `0` gaps, `0`
unowned. `clj-kondo` and `cljfmt` clean.

## 2026-12-30T09:50Z — `:frames` integer nit

Reviewer nit: `bounce-process!` cast `:frames` with `long` before checking
`integer?`, so `1.5` silently truncated. It now refuses a non-integer `:frames`
before the cast (`tests/offline.clj` covers `1.5`, `"4"`, and `2.0`). Re-run gate:
`421` JVM tests, `3,654` assertions, `0` failures; page `79/79`; parity `353`
cases, `0` gaps; coverage `0` unowned.

## 2026-12-31T10:20Z — a block body's value went one frame past its block (D151)

Found while spiking the `omkamra.xmp` playback kernel: the first block-mode
definition that both wrote `:output` and produced a value came back with a
*plausible but wrong* first frame, and with an exactly-sized output buffer it
threw `DSP buffer index is out of bounds`.

The frame-mode sugar (a scalar body's value is the sample at the current frame)
was being emitted for block bodies too, with `frame-index-node` resolving to the
block body's own mutable `frame` local — read *after* the body had finished with
it. A body that advances `frame` to `frames` in its mixing loop therefore stored
its value at index `frames`: one frame past its block. It is a genuinely quiet
failure: with a larger buffer there is no error at all, just a sample in the next
block's plane, and the value that *should* be there is zero, which reads as
"silence" rather than as corruption.

`lower-process` now emits the sugar only for frame mode (D151) and warns with
`:ignored-block-output` when a block body produces a value. Doing it in lowering
means the statement is simply absent from the IR, so the interpreter, JS, and
Wasm inherit the rule together.

The two existing block-mode checks could not have caught it: every block fixture
in `tests/block.clj` and in the testbed ends with a `while` (a void value), and
the two that write frame 0 write 0.0 there by construction. Two JVM tests now do:
`a-block-body-owns-its-output` (an exactly-sized buffer, which used to throw, and
the warning) and `a-void-block-body-is-not-warned-about`.

**Gate.** `run-all!` green: JVM `455 tests, 3757 assertions`, page `94/94 checks`,
js `62/62 rows`, wasm `65/65 rows`, parity `353 cases, 0 gaps`, coverage
`0 unowned`.

## 2026-12-31T13:40Z — a process-scoped engine wants a call graph (D152)

Building the `omkamra.xmp` playback kernel turned three small things up in the
`omkamra.dsp` seam it sits on.

**A process-scoped callee could not call another one.** Ext 3 gives such a callee
the entry's own state at base zero, but `lower-call` only admitted a call from
the *entry*, on the grounds that anywhere else a zero base would name the
caller's own slots. Another process-scoped callee has no slots of its own — it
addresses the same arena at the same base — so the check was one case too strict,
and it forced exactly the shape an engine does not want: one callee per thing the
entry calls, with no helper able to use a helper. Relaxed (D152), with the
refusal kept for a plain caller and a test for each side. The kernel's clock,
voices and mixer are three namespaces over one arena because of it.

**A callee cannot write the caller's `:output` port.** Only the entry owns its
buffers ("DSP modules cannot access the caller's process buffers"), so an engine's
mixing loop has to live in the entry body while the *arithmetic* stays in
callees — the arrangement `omkamra.xmp.mixer` documents. Not a defect, but a
shape worth knowing before writing one: `mix-segment` became `voice-frame` plus
`channel-gain`, called once per voice per frame by the entry.

**A bare `dsp/defn` returns `:float`** (the same default as a bare parameter), so
an integer-valued helper must declare `:return-type :int`. The refusal arrives
from the *caller's* compile and points at the *callee's* body, which reads like a
call-site rule and is not one — it cost an hour. Now stated in `dsp/defn`'s
docstring and recorded as `DSP-T9`.

**Gate.** `run-all!` green: JVM `456 tests, 3758 assertions`, page `94/94
checks`, js `62/62 rows`, wasm `65/65 rows`, parity `353 cases, 0 gaps`,
coverage `94 checks, 0 unowned`.

## 2026-12-31T19:05Z — "couldn't scope be inferred?" — no, but it can be explained (D153)

A fair question after reading the kernel: `^:process-scoped` looks like something
the compiler could work out, since "does this body name a binding it did not
declare?" is a local question and the lowering knows the entry's declarations
before it lowers any callee.

The answer is in D153, and the short version is that the guess would be wrong
exactly when it matters: a callee naming an undeclared binding is either a
borrowed view onto the process or a definition that **forgot its `:state`**, and
inferring "borrowed" would silently bind the second to whatever entry happens to
declare that name — the same library definition meaning different things in
different projects.

What *was* worth taking is the half of the suggestion about the error. Both
refusals a forgotten marker produces — an unknown local, and a field access that
wants a record — now say whose state the name is and which marker would borrow
it, because both had the entry's bindings within reach and threw them away.
`sharing.clj` covers both shapes.

**Gate.** `run-all!` green: JVM `457 tests, 3762 assertions`, page `94/94 checks`,
js `62/62 rows`, wasm `65/65 rows`, parity `353 cases, 0 gaps`, coverage
`94 checks, 0 unowned`.

## HANDOFF

All phases complete, and the review findings are addressed; nothing is pending.

## The JVM target serves block mode and external data buffers

**What was missing, and why it mattered.** Two capability lines in
`targets/capability.cljc` said `:jvm {:data false :execution #{:frame}}`, and a
downstream project noticed: the module player (`omkamra.xmp`) needs exactly those
two — its kernel is a block-mode process with eleven external typed regions — and
without them its only working backend is the interpreter, which renders about one
frame per millisecond. Rendering five seconds of a real module to compare against
libxmp (the whole-module check that project needs) was going to take hours per
module. The JVM target is the same IR through a bytecode emitter: with these two
capabilities it renders 1200 frames per millisecond, which is the difference
between a comparison nobody runs and one that takes 40 ms.

**Block mode** turned out to be a *lowering* concern that the backend had never
been asked to honour: Ext 4 already turns a block body's `frame` into an ordinary
int local, so the JVM backend's only job was to stop wrapping the body in the
frame loop it emits for `:execution :frame`. It emits the body once now, and the
same generated method serves both executions.

**Data buffers needed an ABI.** The interpreter holds host arrays in its context
and the JS kernel holds them on its object; a JVM kernel takes everything through
its method parameters, so a region had to become a parameter. The shape chosen is
a trailing `Object[]` — one entry per declared region, in declaration order —
after the shared region, added to all sixteen process interfaces and the eight
adapters. `set-data!` fills each instance's own array (a region is host-owned and
not instance state, so `reset!` leaves it alone), and the *array class* is part of
the upload contract: the generated code casts to `byte[]`/`short[]`/`int[]`/
`float[]`/`double[]` per the declared element type, so `set-data!` checks it and
says which class it wanted rather than letting a `ClassCastException` surface
inside audio. An unsigned read is masked (`:u8`/`:u16` are backed by signed
arrays), which is the same rule the interpreter applies. A callee reads the same
array: the calls it receives gained the `Object[]` in the same ABI position, so a
process-scoped helper that reads a region still compiles to one method.

**What the checks changed.** `tests/data.clj` and `tests/block.clj` each had a
test asserting the JVM *refused* their feature; both are now positive cases held
to the interpreter's own answers (the interpreter is Ext 1's oracle), plus the
JVM's own upload refusals — wrong array class, undeclared region, a call before
the upload. The refusals table's `:refuse-capability-block-on-jvm` case became
the one capability refusal that still exists on purpose, the Wasm lookup table at
f64. Nothing else moved: the JVM suite is 461 tests where it was 457, and every
other verdict, budget and parity row is unchanged.

**Gate.** `run-all!` green: JVM `461 tests, 3774 assertions`, page `94/94 checks`,
js `62/62 rows`, wasm `65/65 rows`, parity `353 cases, 0 gaps (complete)`,
coverage `94 checks, 0 unowned`.
