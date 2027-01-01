# Decisions

This file records the design decisions that shape the implementation of milestones in [`PLAN.md`](PLAN.md).

- Deliberately separate from [`PHASES.md`](PHASES.md) (ordered work) and [`DIARY.md`](DIARY.md) (append-only progress log):
  - A **phase** is finished and then never changes.
  - A **decision** stays in force and is referenced by several phases until it is explicitly superseded.
  - `DIARY.md` records *that* a decision was resolved, not the decision itself.
- Decisions are never deleted. When a decision changes, mark the old one `superseded by Dn` and add a new decision entry.

---

## D1 — An ordinary `def` constant is a captured value, not a live Var

`§3.5` carries a scalar `def` as a `{:dsp/kind :constant :type … :value …}` map in
`:dsp/dependencies`, built by `capture/constant-entry` at definition-capture
time. This is deliberately unlike a function dependency, which the JVM emits as
`(var sym)` so a redefinition is seen live at link. A constant's value is baked
into the descriptor; a dependent definition sees a redefinition only when it is
recompiled.

The reasons a value is right here and a Var is not: the map is plain data, so
the browser can carry it with no runtime namespace resolution (T7); the linker
gets a scalar it can validate and substitute rather than a Var it must deref; and
`capture/carried-definitions` already keeps maps through a transformer chain. The
cost — no live redefinition — matches what a *constant* means, and `validate-
constant!` still refuses a non-scalar, an out-of-range `:int`, and a value that
is really a function.
