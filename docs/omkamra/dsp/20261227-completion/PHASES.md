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
  flesh out the phases below after a thorough analysis of `PLAN.md` and
  [`CURRENT_STATUS.md`](CURRENT_STATUS.md).

Status vocabulary: **done**, **partial**, **open**. A phase is frozen once
`done`.

---

## C1 — Baseline bug fixes and stale-doc repair (`PLAN.md` §1)

- **Goal:** every defect in `CURRENT_STATUS.md` §3 is fixed, with a regression
  test that can fail.
- **Dependencies:** none.
- **Scope:** bugs 1–21. Split by subsystem: C1a voice/bus kernels (`kernels/*`),
  C1b compiler/IR (`ir.cljc`, `compiler.cljc`, `targets/capability.cljc`),
  C1c target backends (`targets/{js,wasm}`), C1d runtime
  (`instrument/program.cljc`, `synth.cljc`), C1e harness/testbed, C1f docs.
- **Verification:** per-bug regression test; the acceptance list in `PLAN.md`
  §1.
- **Status:** **done**. C1a (bug 1 done JVM-side; bugs 2 and 3 fixed *and*
  browser-verified by the `Wasm bus kernel initial state` and `JavaScript worklet
  status and reset` checks), C1b, C1c, C1d, C1f done; C1b
  bug 8 done; C1e done. Bug 16 was removed by the P14 worklet redesign: there is
  no `squint-wasm-worklet`, and `worklet-artifact` compiles its case at the
  requested precision, so each width gets its own artifact and descriptors. Bug
  19 is fixed (and bug 14's operand re-emission with it):
  - **Bug 14** — operands that a target would otherwise emit twice are hoisted
    once each. JS `[:copysign :float]` reads each operand once (`Math.abs` for
    the magnitude, `Math.sign` for the sign, read back through `1 / sign` so
    `-0` keeps its sign); Wasm integer `min`/`max`/`/`/`rem` evaluate each
    operand into a function-local scratch `local` through `local.tee`, declared
    from a per-function accumulator (`$dsp-temp-n`, which cannot collide with a
    mangled DSP name); JVM `[:trunc :float]` spills `x` into a temporary double
    slot. Regression tests:
    `wasm-evaluates-a-duplicated-integer-operand-once`,
    `javascript-copysign-reads-each-operand-once`,
    `jvm-trunc-evaluates-its-operand-once`. New conformance cases
    `:min-int`/`:max-int` make the Wasm `select` shape reachable on every
    target.
  - **Bug 19** — `wasm-independence-test`/`wasm-invariance-test` read their
    offsets from the module's `/wasm-metadata` layout, not the target-neutral
    plan that never carried one.

## C2 — `:float->int` conversion contract (`PLAN.md` §2)

- **Goal:** a closed `:float->int` option (`:saturating` default, `:native`)
  that is bitwise identical across the interpreter (JVM and CLJS), JVM, JS, and
  Wasm under `:saturating`, and refused on the interpreter under `:native`.
- **Dependencies:** C1b (capability registry).
- **Verification:** `PLAN.md` §2 acceptance; tests
  `float-to-int-is-a-closed-option`,
  `float-to-int-saturating-is-bitwise-identical`,
  `float-to-int-emits-the-requested-instruction`.
- **Status:** **done** (decisions `D97`; evaluated on JVM here, JS/Wasm through
  emission + the P16 browser suites).

## C3 — Architectural cleanup, domain separation and dedup (`PLAN.md` §3)

- **Goal:** decouple front-end/capability/targets, normalize the worlds
  (`instance.cljc`, `hosts/browser.cljs`), unify kernel/target internals, and
  decompose `ir.cljc`.
- **Dependencies:** C1, C2 (target/capability tables are touched).
- **Scope:** the sub-bullets of `PLAN.md` §3, each an independently testable
  slice (capability table; `synth/bundle` explicit `:target`; `instance.cljc`;
  `hosts/browser.cljs`; `instrument/program.cljc` portability; `targets/common.cljc`;
  `kernels/regions.cljc` + `pool_support.cljc`; dead-code removal; `ir` split).
- **Verification:** the `PLAN.md` §3 acceptance greps; the parity matrix (217
  cases, 0 gaps) and the compiler-equivalence checks remain green; `clj-kondo`/
  `cljfmt` clean.
- **Status:** **done** (`D120`/`D121` close its last item). Done: the `ir -> targets` inversion (`prepare-for-target`
  takes `calls?` as data); one authoritative target list
  (`omkamra.dsp.capabilities`); `instance.clj` → `instance.cljc` with a portable
  `real-region?`/`make-region` and the `dsp.cljs` facade aligned (`link` and the
  sync lifecycle); the `:target` default removed from `synth/bundle.cljc` and
  moved to `hosts/jvm`; `gensym` routed through `omkamra.dsp.names`; the four
  voice kernels and the four bus kernels share `kernels/regions.cljc` (layout and
  `write-region!`, with scalar broadcast), removing `shared-buffer` +
  `fill-broadcast!` from `synth/pool.cljc`; new `omkamra.dsp.forms`
  (`buffer-access-form?`) and `omkamra.dsp.targets.common`
  (`zero-initializer?`) deduplicate `ir`/`linker` and `js`/`wasm`; the unused
  `ir/expression-operators` and `library-registry/library-namespaces` are gone.
  Also done: `omkamra.dsp.hosts.browser` — the async browser world assembler
  (`assemble-wasm!` with a WABT capability probe, `strip-wat`, `host-kernel!`,
  `bus-kernel!`, `compile-synth!`, `synth-pool!`) — plus a browser verification
  path (the two `browser host assembly` checks); `source.cljc` loads SCI on the
  JVM only when a source form is actually evaluated (`:evaluator :native` never
  pulls it); and the per-target identifier rule and callee ABI flags are one
  rule each in `omkamra.dsp.targets.common` (`mangle`, `abi-flags`), used by
  `js`/`wasm`/`jvm`; the duplicated Wasm `taylor-exp-coefficients` is gone and
  `kernels/wasm.cljs` `mix-voice!` reuses `copy-region!`. Also done:
  `kernels/pool_support.cljc` is the four voice and four bus kernels' shared
  pool description (`fused-slots`, `base-control-count`, `check-fusion!`,
  `slot-rows`, `partition-specials`, `region-shape`, `argument-slots`); the
  `instrument/program` lowering is portable (no `#?(:clj …)` wall) — `bus-input`
  is captured on both sides and supplied as a definition, the JVM default lives
  in `hosts/jvm`, and the browser gets
  `hosts/browser/compile-instrument!`/`instrument-pool!` plus
  `examples/reference_synth`'s async `build-instrument!`/`reference-synth!`,
  verified by the two `instrument compilation` checks. Started, and the *last*
  C3 item: the `ir.cljc` decomposition — **done** (`D120`/`D121`). `ir.cljc` is now
  a 45-line facade over `ir.lowering`, `ir.inline`, `ir.canonical`, `ir.policy`,
  and `ir.optimize`; the moves were ordered by their dependencies, and only
  `fail`, `collect-effects`, and `effect-types` had to become public. The small
  consolidations folded into P16 are also **done**: the library is enumerated once
  (`D122`), the unused `channels` parameter is out of `targets/js.cljc`, and the
  rest of that audit list was verified stale or deliberate (see the entry for
  2026-12-28T02:50Z in [`DIARY.md`](DIARY.md)). The P14 worklet
  installation API is C4, and is done.

## C4 — P14 artifact-driven worklet installation (`PLAN.md` §4)

- **Dependencies:** C3 (`hosts/browser.cljs`, canonical Wasm `:regions`).
- **Scope:** browser `assemble-wasm!`/`strip-wat`, symmetric
  `worklet_adapters/*`, zero `squint_core` imports, zero-alloc callback,
  testbed reconstruction removal.
- **Verification:** `PLAN.md` §4 acceptance.
- **Status:** **done** (the last item of its scope, the testbed dedup, landed in
  P16 as `D136`). Done: the adapters are standalone modules (no `squint_core`
  import, no placeholder, base class on `globalThis`) served by
  `harness/worklet.clj`; `hosts/browser.cljs` generates `parameter-descriptors`,
  `processor-options`, `registration-module`, and `install-worklet!`; the testbed
  reconstruction is removed and every worklet check installs through the host;
  the Wasm artifact metadata is canonical (one `:memory` layout through
  `:regions`, no flat offset duplicates, no redundant
  `:module`/`:metadata`/`:wasm-abi` copies — which also fixed bug 19); and the
  JS audio callback allocates nothing. The event-splitting path renders each
  sub-block at offset 0 of a processor-owned scratch buffer (one per channel,
  sized to `maxBlockFrames`, default 128) and copies it into the callback's own
  output, so no `.subarray` view is created per sub-block — and it lays the ABI
  out correctly for a kernel with an input (`inputChannels > 0`), which the old
  code got wrong. Verified by `worklet event splitting with an input` (a
  constant input makes `gain`'s rendered block the applied control, stepping at
  frame 17) and by a static `no .subarray` assertion in `tests/harness.clj`;
  `worker event transport` still covers `inputChannels = 0`.

## C5 — P15 safety, diagnostics, optimization, `comb/guard`, RT host paths (`PLAN.md` §6)

- **Dependencies:** C1 (error boundary), C3 (IR split for static diagnostics).
- **Scope:** unified `:dsp/error`; static `process-diagnostics`; `:strict-safety?`;
  debug dumps; conservative `:optimize`; `comb/guard` `:void`; zero-alloc
  modulation/sequencer/schedule.
- **Verification:** `PLAN.md` §6 acceptance, including bitwise `:optimize true`
  differential and `ThreadMXBean` 0-bytes/step.
- **Status:** **done**. Done: `comb/guard` for `:void` process-shaped voices —
  `guard` binds the region the callee writes with `with-buffers`, forwards its
  channels, and zeroes every channel when the slot is skipped; `synth/bundle`
  no longer lifts the gate off `:void` voices. Also done: `:strict-safety?` and
  the derived `:realtime` flags — `validate-runtime-policy!` now separates the
  constant structural flags from `:unbounded-loops?`/`:dynamic-indices?`, and the
  option turns either into `:dsp/error :unsafe-audio-path` before target
  dispatch. Also done: the debug-dump API — `compiler/stages` exposes the
  pipeline's steps, and `omkamra.dsp.debug/dump` (re-exported as `dsp/dump`)
  returns them as pure data for all four targets. Also done: the unified
  `:dsp/error` envelope and boundary — `omkamra.dsp.error` owns the closed kind
  taxonomy, every stage builds its error data through `error/fail`, and the
  target dispatch runs under a `:backend-error` boundary; SCI read/eval failures
  are `:sci-error`. Also done: `process-diagnostics` over `:function` entries and
  retained callees (a callee's warning carries `:dsp/definition`), and the
  host-adapter guarantees documented in `hosts/*`/`worklet_adapters/*`. Also
  done: conservative `:optimize true` — `omkamra.dsp.ir.optimize` folds exact
  constants (int/boolean, float `+ - *` narrowed to the kernel precision first,
  plus `abs`/`floor`/`ceil`/`trunc`), eliminates constant branches and
  constant-false loops and dead locals without ever dropping a call, propagates
  local copies, binds a repeated subexpression once (stateless CSE, inside one
  statement and only when it calls nothing), dedups identical declarations whose
  initializer is calls-free and load-free, and inlines callees under a 24-IR-node
  threshold (excluding region-owning ones). Guarded by a bitwise differential on
  JVM/interpreter/JS/Wasm, structural tests on hand-built IR for each refusal, and
  a catalog benchmark that is both a size test (JS −5.0%, WAT −1.5%) and the
  measurement of what the option buys per host — **size everywhere, time where
  nothing re-optimizes the code** (the interpreter shows −10…−17%; the JVM's
  ratios are ~1.000 because C2 re-derives the same rewrites — `D114`).
  Also done: the zero-allocation **modulation host step** (`D117`) —
  `modulation/instrument-step` replaces `instrument-state`/`instrument-reducer`/
  `publisher` on the host path with one in-place array pass, taking
  `apply-modulation!` from 89 KB to 48 bytes/step, of which the step's own share is
  0 (an empty matrix costs the same as the reference one; the 48 is the pool's
  `read-controls!`). `instrument-reducer` stays as the file's oracle.
  Also done: the zero-allocation **sequencer/schedule** host paths (`D118`) —
  `render!` drives the scheduler directly instead of building a context map and two
  closures per call, the pool list is cached on the identity of the state's
  `:pools`, the frame counter is a mutable cell, and the event queue's overflow
  scan and shift read the slot array directly (about 100 KB per full-queue push
  down to 195 bytes). `schedule/render-block!` stays as the harness's entry with a
  note saying what it costs. Measured with the minimum over repetitions, since
  allocation depends on the JIT tier (`D119`).
  Completion criterion 8's "**0 bytes**/step" and "**0 bytes**/block" are met as
  *amended*: the floors are 48 bytes per host step (`D117` explains the residual —
  the pool's own `read-controls!`) and 325 bytes per eventless render block, 341
  per segment (`D118`/`D119`, which also record that the per-segment claim is
  stated by mechanism rather than by a byte bound). The user signed the amended
  criterion off as it stands (`D143`), so the measured floors *are* the criterion
  and this slice is complete.

## C6 — H1 worklet runtime owning a voice pool (`PLAN.md` §5)

- **Dependencies:** C4; the 5a `AudioWorkletGlobalScope` spike was the gate.
- **Scope:** 5a spike, 5b mono pool worklet, 5c stereo/planar dispatch.
- **Verification:** `PLAN.md` §5 acceptance; spike result recorded in
  `DECISIONS.md` (`D123`).
- **Status:** **done** (`D123`, `D124`, `D125`, `D137`). The gate was
  answered by the spike: the pool itself runs in the scope as a Shadow `:esm`
  module, and the interpreter, JavaScript, and Wasm kernels all rendered
  bit-identically to the JVM-side interpreter replay (browser check "pool
  worklet"). The plan's squint fallback is dropped. 5b added the pool's API over
  the node's port, AudioWorklet parameters through a per-artifact shim,
  diagnostics, and sample-accurate *mono* event dispatch, verified at 32, 64, and
  128 frames against the interpreter's own split replay (check "pool worklet
  events"). 5c extended that to a *planar* block -- one preallocated scratch plane
  per channel -- and settled the lane question a split raises: a curve belongs to
  the block it was published for, so the runtime owns every published curve,
  shifts a working copy per fragment, and restores a consumed curve for the next
  block (check "pool worklet planar split", differential against a consuming
  replay *and* a restarting one, which must differ). The acceptance list's last
  items are checked too: **"pool worklet regions"** publishes a curve in every
  scope the pool delivers -- per-voice, shared, and per-channel -- plus a shared
  control, in one render, against a voice that publishes its own `:activity`, so
  the final voice count is a tail-aware freeing the interpreter replay shares
  (per-slot reset rides the same differential, whose timeline steals); and
  **"pool worklet lifecycle"** asks `voice-snapshot`, `stats`, `reset`, and
  `destroy` at an exact frame through `OfflineAudioContext.suspend`, proving
  `reset` emptied the pool and the frames after it are silence. `D137` records the
  one code change the lifetime work needed: the JavaScript adapter installs its
  port handler *before* parsing its options, so a constructor that fails can still
  answer `status` -- which is what bug 3's fix was for.
  The acceptance's zero-allocation clause is design-by-construction on the pool
  runtime (preallocated queues, one scratch plane per channel, and one master and
  working curve per lane, so a split block allocates nothing); the *measured*
  allocation arm is P16's, over the per-voice adapters, because a worklet
  isolate is unaddressable from CDP (`D135`).

## C7 — P16 three-target nREPL suites and release gates (`PLAN.md` §7)

- **Dependencies:** C3–C6.
- **Scope:** `harness/compare.cljc`, `vectors.cljc`, three suites, EDN budgets,
  CDP zero-alloc check, doc reconciliation.
- **Verification:** `PLAN.md` §7 acceptance and the completion criteria.
- **Status:** **done** (`D126`–`D136`), which closes `PLAN.md` §7. Done: the
  harness's comparison is one
  `.cljc` module, `omkamra.dsp.harness.compare` — the leaf rule, the one tolerance
  and the target allowed it, and a walk that reports a difference as a path, a
  kind, both values, an absolute and relative difference, a count and a maximum.
  The JVM suite's `conformance.clj` re-exports the four names it had, `harness.diff`
  is a facade over the same code, and the page's own copy of the leaf rule and the
  tolerance is gone. Also done: `omkamra.dsp.harness.vectors` — one swept case per
  operator (all 47, plus the `float->int` conversion), run by a JVM test namespace
  and by a browser check of its own, with the pools as data and the checks that
  keep the data honest (`D127`). It found four Wasm emulation bugs, one JS target
  bug, and a divergence between the JVM's and the page's copies of the *oracle*
  itself (`D128`, `D129`). The **negative half is done too** (`D131`): the refusal
  table — malformed source, missing dependencies, cycles, capabilities and options
  a target lacks, unsafe paths, the three domain kinds, and the memory refusals —
  is data in the same module, its kinds are exactly `error/kinds` (checked, so a
  kind no refusal exercises fails the suite), and the page runs the 18 of 20 it can
  reach while reporting the 2 it cannot. The **three nREPL target suites are in
  too**: `omkamra.dsp.harness.suites` holds each target's membership as data,
  `omkamra.dsp.harness.suites.{jvm,js,wasm}` are the entrypoints, and
  `tests.suite/run-all!` reads three verdicts out of one JVM suite and *one* full
  page run — the browser verdicts are partitions of it, which is 80s instead of
  146s. A verdict is the rows, a reading that none of them went missing
  (`suites/coverage`), and the target's budgets; a configured budget with no sensor
  fails rather than passes, and a browser target's budget fails without the run's
  own measurements threaded in (`D134`). The **budget sensors are in**
  (`D134`/`D135`): six JVM budgets with measured limits, the allocation one
  catching a flaw in its own measurement first (a per-block figure divides the
  meter's fixed slack by the block count), plus three on each browser target,
  measured in the page for the timings and through CDP for the allocation a page
  cannot see. The **static zero-allocation arm** is in, over the emitted worklet
  modules, with §7's pattern list corrected by measurement: the closure and `apply`
  patterns fire falsely on Squint's IIFEs and on the adapters' reused argument
  array, so the retained set is the one with no false positive in emitted code. The
  **runtime arm is in too** (`D135`): the CDP attach is attempted against a live
  `AudioWorklet` and reported every run — Chromium announces the scope and
  Playwright cannot address it — and the adapter's `process()` is measured on the
  page's main thread, §7's documented fallback, on both targets and both precisions,
  with a retained-allocation control, a rendered-sample guard and a fraction-of-the-
  control bound. The **testbed dedup is done** (`D136`), which closes §7: the 29
  blob-URL sites the page spelled out for itself plus the host's 2 are now one
  creation site behind four loaders in `hosts/browser.cljs`, the page's private
  `dynamic-import`/`compile-wasm`/`wat->bytes!` are gone, and the page loads WABT
  once instead of twice — the host assembles. What is left of §7's "compile-and-
  instantiate wrappers" is the standard `WebAssembly.instantiate`/`Module`
  constructor called with site-specific glue, which is deliberately *not* wrapped,
  and a test now holds the dedup (`tests/harness.clj`, with its `R5`). The two
  *definitions* that bullet also named are already single-homed: `bounded-loop-definition`
  lives in `testbed.clj` and the page fetches it over HTTP, and `lane-in-callee`
  lives in the shared `harness/call_fixture.cljc`.
