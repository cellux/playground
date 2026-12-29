# Phases

This file turns [`PLAN.md`](PLAN.md) (the milestone specification) into an ordered
set of implementable, independently testable phases.

## Rules

- Progress is recorded separately in the append-only [`DIARY.md`](DIARY.md).
- Design decisions that stay in force across phases live in [`DECISIONS.md`](DECISIONS.md).
- A finished phase does not change once complete.
- Fleshing out the phases is the implementing agent's responsibility after a thorough analysis of `PLAN.md`.

The order follows `PLAN.md`'s "Cross-Item Dependencies & Implementation Order":
deletions and moves before the tree-wide defining-form rewrite, so each later pass
edits a smaller tree.

## Phases

### P1 — Deletions & trivial renames *(done)*

- N4 — remove stale `'lane` from `linker/language-symbols`,
  `harness/vectors/structural-forms`, `descriptor/expression-type`.
- N8 — remove the `:checks` option; keep the interpreter's buffer bounds check
  unconditionally on.
- N15 — drop `ir/optimize.cljc`, `:optimize`, the `"optimized"` suite needle, and
  the testbed optimizer differential.
- N13 — remove `combinators/share` and `demo-synth/shared-dry-wet`.
- N10 — `combinators/guard` → `gate-latch`, `:fusion :guard` → `:gate-latch`.
- N16 — remove `instance/jvm.clj` and `process-checked!`; the JVM kernels and
  bench call `targets.jvm/process-unchecked!` directly.
- N18 — `set-shared-parameter!`, `set-shared-lane!`, `shared-parameter-value` in
  `synth.pool` and `instrument.program`.
- N19 — `host-kernel`/`host-kernel!` → `voice-kernel`/`voice-kernel!`.

**Gate:** full JVM suite green; `clj-kondo` and `cljfmt` clean on
`src/omkamra/dsp`.

### P2 — Moves & API prep before the N7 rewrite

- N6 — drop the custom `:frames`/`:sample-rate` renaming in `:process`.
- N9 — move `:smooth`/`:slew` into deterministic combinators; remove
  `:dsp/forwarded-controls` and the `descriptor.cljc` desugaring.
- N11 — standardize on `[:tuple n :float]`, add `mono->stereo`/`stereo->mono`,
  auto-widen in `sum`/`mix`, fix `library/doc.clj` tuple formatting.
- N12 — separate `sum` (n-ary addition) and `mix` (two-voice crossfade).
- N14 — clean up `omkamra.dsp.library.*`; move proof definitions into a `.cljc`
  fixture namespace registered in `harness/equivalence.cljs`.

### P3 — Facade, dynamic source & defining forms *(done)*

- N1 — unified `:namespaces` injection for dynamic source. *(done)*
- N2 — `library-registry` as a standard namespace bundle; simplify `registry.cljc`. *(done)*
- N3 — unify `dsp.clj` + `dsp.cljs` into `dsp.cljc`. *(done)*
- N7 — standardize defining forms so the options map precedes params/fields;
  update `capture.cljc`, `sci.cljc`, the clj-kondo hook, and all callers. *(done)*

### P4 — Orthogonalization *(N5 done; N17 open)*

- N5 — factor `:control-bindings` into `{:scope :rate :combine}`. *(done)*
- N17 — factor voice mode into `:mode` / `:held-notes` / `:retrigger?`.

### P5 — Docs & full gate *(partly done)*

- `LIBRARY.md` regenerated after each library change; regenerate again if N5/N7/N17
  touch the library.
- The three Shadow builds were compiled after P3 and are warning-free; recompile
  after any further change.
- `omkamra.dsp.tests.suite/run-all!` was green after P3 (JVM 411/0, page 77/77,
  JS 54/54, Wasm 54/54, parity 353/0); run it again after N5/N7/N17.
