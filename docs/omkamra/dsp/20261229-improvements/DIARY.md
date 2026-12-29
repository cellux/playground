# Diary

Append-only log of completed work for this milestone.

## Rules

- Every entry must include a timestamp.
- Earlier entries must never be edited.
- Pending work is tracked in a single `HANDOFF` section at the end of the file, updated before every context flush so the agent can pick up where it left off.

## 2026-12-29 — P1 (deletions and trivial renames)

Baseline: `144c2df`. Dev JVM started; baseline JVM suite 426 tests / 0 failures.

Done, each verified with focused tests:

- **N4** `'lane` removed from `linker.cljc`, `harness/vectors.cljc`,
  `descriptor.cljc`; the `(lane …)` refusal test still passes.
- **N8** `:checks` removed from `default-options`, `CompilerOptions`,
  `compiler/resolve-options`/`check-capabilities!`, and `targets/capability.cljc`;
  the interpreter's `checked-buffer-index` bounds check is now unconditional.
  `declared-development-gain` became `declared-native-gain` (declares
  `:float->int :native`) so the "a definition may declare what its target cannot
  serve" coverage survives.
- **N15** `ir/optimize.cljc` and `tests/optimize.clj` deleted; `:optimize` gone
  from the descriptor, compiler, testbed, bench, and suites; the `"optimized"`
  needle removed and the browser recorded-check counts moved 81→77, shared
  36→32, per-suite 58→54.
- **N13** `combinators/share` removed; the sharing test now compares the hand-wired
  shared voice with its duplicated twin.
- **N10** `guard` → `gate-latch`; `:fusion :guard` → `:gate-latch` through
  `synth.bundle`, bench, testbed, hosts, and tests.
- **N16** `instance/jvm.clj` and `process-checked!` deleted; the JVM kernels and
  the bench call `targets.jvm/process-unchecked!` after `instance/check-live!`.
  The raw-array validation tests were ported to `dsp/process!` and the surviving
  missing-lane refusal.
- **N18** `set-shared-parameter!`, `set-shared-lane!`, `shared-parameter-value`
  in `synth.pool` and `instrument.program`, with every caller updated.
- **N19** `host-kernel`/`host-kernel!` → `voice-kernel`/`voice-kernel!`.

Verification: JVM suite **410 tests, 3554 assertions, 0 failures, 0 errors**;
`clj-kondo` 0 errors/0 warnings and `cljfmt` clean across `src/omkamra/dsp`.

## 2026-12-29 — P2 (moves and API prep)

- **N6** the custom `:frames`/`:sample-rate` renaming is gone from `ProcessSource`,
  the descriptor, and IR lowering; the names are fixed and published in `:abi`.
- **N9** `:smooth`/`:slew` are no longer control keys: `combinators/smooth` and
  `combinators/slew` are pure value wrappers owning a deterministic
  `<control>-ramped` state slot, and `graph/derived-definition` gained a `:name`
  override and lost `:dsp/forwarded-controls`. `reference-voice` is a
  `dsp/def` chain of `comb/smooth`; the kernel-side ramping tests became
  combinator tests; `smoothed-gain`/`slewed-gain` moved to the new
  `harness/library-fixtures`.
- **N11** `pan`/`stereo-spread` return `[:tuple 2 :float]` and `stereo-pair` is
  gone; `mono->stereo`/`stereo->mono` and `1 -> n` auto-widening in `sum`/`mix`
  were added; `library/doc.clj` renders tuples as `[:tuple n :float]`.
- **N12** `sum` is n-ary addition and `mix` is a two-voice crossfade
  (`:linear`/`:equal-power`); `demo-synth/three-oscillator` uses `sum`.
- **N14** filter/delay `*-voice` proofs and the record/composition fixtures moved
  to `harness/library-fixtures.cljc` (seeded in `harness/equivalence.cljs`);
  `one-pole`/`biquad`/`state-variable-filter` and the two delay lines are also
  process entries now; `LIBRARY.md` regenerated.

Verification: JVM suite **411 tests, 3567 assertions, 0 failures**;
`clj-kondo` 0/0 and `cljfmt` clean across `src/omkamra/dsp`.

## 2026-12-29 — P3 part 1 (N1, N2, N3)

- **N1** `:library` is gone from `source/compile`/`evaluate`; the front end takes
  `:namespaces`, a `{ns-sym {entry-sym value}}` bundle (or a sequence merged
  left-to-right). `registry/bundle`, `values-of`, `merge-bundles`,
  `bundle-namespaces`, and `bundle-definitions` are the one helper set: a
  descriptor entry reaches SCI's `require` *and* the linker's definitions, a host
  callable reaches `require` only. `omkamra.dsp.combinators` is seeded as such a
  bundle.
- **N2** `library-registry` exposes `library-bundle` built with the same helper;
  `library-definitions` is flattened out of it, so the inventory is written once.
- **N3** `dsp.clj` and `dsp.cljs` are one `dsp.cljc` with self-requiring macros;
  every `.cljc` consumer needs only `(:require [omkamra.dsp :as dsp])`.

Verification: JVM suite **411 tests, 0 failures**; all three Shadow builds
(`:omkamra.dsp.harness.testbed` 196 files, `:omkamra.dsp.pool-worklet`,
`:omkamra.dsp.worker`) compile with **0 warnings**.

## HANDOFF

**State.** P1, P2, and N1–N3 of P3 are done; the full gate
(`omkamra.dsp.tests.suite/run-all!`) is green: JVM 411 tests / 0 failures, page
77/77, JS 54/54, Wasm 54/54, parity 353 cases / 0 gaps, coverage total. All three
Shadow builds compile warning-free. The work is committed at **`2c32c6c`**.

**Open: N7, N5, N17** — in the plan's order N7 is the defining-form rewrite, then
N5/N17. They were not started because each is large and tree-wide, and a partial
attempt would leave the (now verified) tree broken. Start from `2c32c6c`.

- **N7 (defining forms).** `capture/capture-function` currently parses
  `doc? [{spec} | [params]] {opts}? body`; the target is `doc? {opts}? [params]
  body` with `:params` never inside the spec map. Change `capture-function`,
  `capture-struct` (`[name & args]`), `dsp.cljc`'s `defstruct` macro and the SCI
  `defstruct` bootstrap, and `.clj-kondo/hooks/dsp.clj`. Then rewrite every
  caller. An inventory script (`/tmp/analyze.py` in the session) classifies the
  shapes: ~52 `defn` forms carry a spec map with `:params`, and the post-vector
  options map appears on the order of dozens more; `dsp/defstruct` has 9 forms.
  `rewrite-clj` is on the classpath and is the safe way to rewrite without losing
  comments. The JVM suite plus the gate are the check; `cljfmt` restores
  indentation.
- **N5 (control bindings).** Replace the flat `:mode` enum with
  `{:scope :rate :combine}` axes (defaults `:voice :block :replace`), mapping the
  four legacy modes as the plan says. Touch `descriptor.cljc` (`ControlBinding`,
  `normalize-control-binding`, new predicates), `ir/lowering.cljc`
  (`control-binding`, `binding-sources`, lane/shared layout, `:required?`),
  `synth.cljc` (`lane-mode`, `binding-plan` and its `:shared-plan` rule),
  `combinators/poly`, `synth/bundle.cljc`, and the tests/fixtures. The clean way
  to keep churn down is to accept the legacy keyword in
  `normalize-control-binding` while normalizing to the axes.
- **N17 (voice modes).** `synth.cljc` exposes `:mode` `#{:poly :mono}` plus
  `:held-notes` (0 disables the stack; default 0 for `:poly`, 8 for `:mono`) and
  `:retrigger?`; map `:legato`/`:retrigger` as the plan says. `synth/pool.cljc`
  reads `synth/mode-codes` and dispatches on `mode-poly`/`mode-mono`; the stack
  dispatch (`stack-note-on!`/`stack-note-off!`) becomes `stack?`-gated, with
  `retrigger?` supplying the boolean the old `:legato`/`:retrigger` codes did.
  Update `normalize-description`, `runtime-config`, and the tests in
  `tests/synth.clj`.

**Checks in use.** `clj-kondo --lint src/omkamra/dsp --cache false` and
`cljfmt check src/omkamra/dsp`; the dev JVM's `omkamra.dev.tools/reload`,
`shadow.cljs.devtools.server/start!` + `shadow.cljs.devtools.api/compile`, and
`omkamra.dsp.tests.suite/run-all!`.
