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

---

## D2 — A language form is identified by name, however it is written

A syntax-quoted macro template names the language's own forms with a namespace:
`clojure.core/when` for a name `clojure.core` holds, and the template's *own*
namespace for a name only the language defines (`user/int->float`). Capture
normalizes any qualified symbol whose **name** is a language symbol back to the
bare symbol (`capture/bare-language-symbol`), so a macro's expansion reads like
hand-written source and reaches the linker and lowering the same way.

The consequence is that a language form's name is reserved: a call written
`mylib/when` is the language's `when`, not a user function of that name. This is
deliberate. The bare names are already reserved by `linker/language-symbols`;
extending the reservation to qualified spellings removes a class of confusing
failures where a template compiles to nothing like what it looks like. A helper
the language does not own (`my.ns/clip`, `dsp/call`) is left qualified.
