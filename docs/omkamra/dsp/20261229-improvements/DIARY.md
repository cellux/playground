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

## 2026-12-29 — P3 part 2 (N7)

All three defining forms now put the optional docstring and options map before
the params/fields vector: `(dsp/defn name doc? opts? [params] body…)`,
`(dsp/fn doc? opts? [params] body…)`, `(dsp/defstruct name doc? opts?
[fields])`. The `{:params …}` replacement-map shape and the post-vector options
map are gone. Typed parameters stay inside `[params]` as `{:name x :type :int}`.

- `capture.cljc` parses the new order and gains `param-name`/`valid-param?`;
  `capture-struct` takes `args`.
- `dsp.cljc`'s `defstruct` macro is `[name & args]`; `sci.cljc`'s bootstrap
  `defstruct` likewise. `defn`/`fn` signatures were already variadic.
- `.clj-kondo/hooks/dsp.clj` has a `split-header` that knows the new order; the
  options map is now included in `references-node` (so `:struct`/`:next`
  references mark imports used) and `dsp-fn` no longer assumes a leading name.
- The four non-trivial inline source strings in `harness/source_cases.cljc` and
  the map-spec `box-body` case in `tests/source_reader.clj` were updated.
- The ~21 files of call sites were rewritten with a `rewrite-clj` postwalk that
  swaps the two header nodes in place, preserving surrounding newlines so the
  diff is mostly a two-line move per definition. `cljfmt` cleaned the rest.

Verification: full gate green — JVM **411 tests / 0 failures**, page **77/77**,
JS **54/54**, Wasm **54/54**, shared **1/1**, parity **353 cases / 0 gaps**;
`clj-kondo` and `cljfmt` clean; all three Shadow builds compile with 0 warnings.

## 2026-12-29 — P4 part 1 (N5)

A control binding is now the three orthogonal axes plus the fused-entry slice:
`:scope` (`:voice` | `:pool`), `:rate` (`:block` | `:frame`), `:combine`
(`:replace` | `:add`), and the optional `:lane`/`:slot`. The historical mode
keyword and `{:mode …}` map are still accepted *inputs* and are folded onto the
axes by `normalize-control-binding`, so existing fixtures and external callers
keep working while the canonical value downstream is orthogonal.

- `descriptor.cljc` gains `ControlBindingAxes`; `normalize-control-binding`
  maps the shorthands (`:scalar`/`:lane`/`:additive-lane`/`:shared`) and passes a
  canonical axes map through.
- `ir/lowering.cljc` reads the axes (`frame-binding?`/`pool-binding?`/
  `lane-binding?`/`shared-binding?`/`scalar-binding?`/`add-binding?`);
  `binding-sources` is the sum of a `{:kind :scalar}` and/or a region; `:shared`
  entries carry `:required? false` for a `:combine :add` binding. New validation:
  `:combine :add` requires `:rate :frame`, and `:rate :frame` requires `:float`.
- `combinators/poly` expands a `:voice`/`:frame` control per slot and rejects a
  `:scope :pool` control in `:per-slot`.
- `synth.cljc`'s `control-bindings` emits the axes, and `binding-plan` filters
  `:shared-plan` to `:required?` controls, so a `:combine :add` shared control is
  not written as a shared *parameter*. `synth/bundle.cljc`'s per-slot lane
  detection reads the axes too.
- New tests cover the four axes spellings, the newly expressible
  `{:scope :pool :rate :frame :combine :add}` (scalar + optional pool region), a
  `:pool`/`:block` scalar broadcast, and the two refusals.

Verification: full gate green — JVM **413 tests / 0 failures**, page **77/77**,
JS **54/54**, Wasm **54/54**, shared **1/1**, parity **353 cases / 0 gaps**.

## HANDOFF

**State.** P1–P4/N5 (N1–N5, N6–N16, N18, N19) are done; the full gate
(`omkamra.dsp.tests.suite/run-all!`) is green: JVM 413 tests / 0 failures, page
77/77, JS 54/54, Wasm 54/54, parity 353 cases / 0 gaps, coverage total. All three
Shadow builds compile warning-free. P1+P2 are committed at **`2c32c6c`**, N7 at
its own commit, N5 follows.

**Open: N17** — the last item, voice modes.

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
