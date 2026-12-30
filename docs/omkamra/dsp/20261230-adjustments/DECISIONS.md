# Decisions — omkamra.dsp Adjustments (2026-12-30)

This file records the design decisions that shape the implementation of the milestones in [`PLAN.md`](PLAN.md).

## Rules

- Deliberately separate from [`PHASES.md`](PHASES.md) (ordered work) and [`DIARY.md`](DIARY.md) (append-only progress log):
  - A **phase** is finished and then never changes.
  - A **decision** stays in force and is referenced by several phases until it is explicitly superseded.
  - `DIARY.md` records *that* a decision was resolved, not the decision itself.
- Decisions are never deleted. When a decision changes, mark the old one `superseded by Dn` and add a new decision entry.
- Numbering continues the project's one sequence (`D1`–`D96` in `20261023-mvp`, `D97`–`D144` in `20261227-completion`).

## D145 — `dsp/def` refuses through the canonical envelope

The macro check runs **before** the name/source `assoc`, and both the JVM macro
and the SCI bootstrap refuse through `omkamra.dsp.error/fail` with
`:invalid-definition` (context `:dsp/definition`, `:definition`, `:dsp/source`).
`omkamra.dsp.error` is required unconditionally in `dsp.cljc` so the
ClojureScript expansion names a namespace the browser compiler can resolve; the
otherwise "unused" require is a clj-kondo false positive and carries a scoped
ignore explaining why. A bad `dsp/def` value is therefore `:invalid-definition`
in static ClojureScript, the JVM macro, and SCI alike, never a bare host cast
error and never a `:sci-error`.

## D146 — `:invalid-definition` vs `:invalid-ir` in the IR layer

The rule: a malformed *author* input is `:invalid-definition` (`lowering/fail`);
a violated invariant of *lowered* IR is `:invalid-ir` (`lowering/invalid-ir`,
and the policy checks). The unlinked-call invariant in `ir/inline.cljc` moved to
the latter. Both sides document the rule, and `harness/vectors.cljc` still
exercises every kind in `error/kinds`.

## D147 — `ControlSource` is closed, with no tombstone keys

How a control is bound is a compile-time decision (`:control-bindings`), so
`:lane`, `:has-lane`, and `:shared` are no longer accepted "to give a better
message": the map is closed and Malli refuses them as an invalid shape. One
refusal path instead of two, and the schema no longer carries keys nothing reads.

## D148 — `ir/inline.cljc` keeps its own rename counter

The stateful-module rename is `inl__<n>__<local>` from a private deterministic
atom, not `names/fresh`: the counter numbers expansions in call-site evaluation
order, `names/fresh` formats only `<prefix><n>`, and `prepare-for-target` runs
after lowering. Replacing it would churn the canonical IR snapshots both worlds
compare for no determinism gain. `lowering/lower-process` wraps *both* arities in
`names/with-fresh-names` so the two entry arities agree.

## D149 — `instrument/program.cljc` is world-independent

The portable program namespace builds no kernels; `instrument-pool` requires an
explicit `:kernel` and (for a chain) `:bus-kernel`. The JVM host's
`omkamra.dsp.hosts.jvm/instrument-pool` builds them with `voice-kernel`/
`bus-kernel`, mirroring the browser's `instrument-pool!`. That breaks the
`instrument.program` ↔ `hosts.jvm` require cycle, lets `compile-instrument` be a
static require, and keeps the portable namespace from ever naming a world.

## D150 — the offline bounce and the synchronous browser runner

`omkamra.dsp.offline` is the one block/tail/output contract for every target, so
an Audacity-style render is one call: `bounce-process!` over a `dsp/process!`
holder and `bounce-target!` over a `RenderTarget` or `Sequencer`. The browser's
JS/Wasm targets are driven by `omkamra.dsp.hosts.browser/process-runner`, which
wraps an **already-loaded** `createKernel` factory or `WebAssembly.Module` in the
`instance.cljc` artifact contract — loading and assembly stay asynchronous and
outside; a block is synchronous, so no `OfflineAudioContext` is involved. The
runner validates precision, generator/effect shape, control arity, negative
frames, and the Wasm frame capacity; a Wasm instance is seeded on creation
because its linear memory starts zeroed. Invalid bounce options are refused with
plain `ex-info`, deliberately unclassified: the `:dsp/error` taxonomy is closed
and no existing kind describes a batch-render option.
