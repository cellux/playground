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

---

## D3 — A resolved sub-record keeps its struct name in the record binding

`§3.1` makes a `dsp/defstruct` composable: a field may itself name a struct, and
the linker expands the reference into `:fields` plus the resolved
`:struct-name`. The lowered record binding (`ir/lowering`'s `expand-record`) has
to keep that fact, but a sub-record is *not* a leaf — `record-leaves` flattens
straight through it — so the flattened leaf list alone cannot say that `(:vib
v)` names a `lfo-state` rather than a scalar.

The binding therefore carries a `:sub-records` map, `{path struct-name}`, beside
`:leaf-index` (a path with no struct name is an anonymous inline `:fields`
record). This is not only for diagnostics: `§3.2` must match a projected
sub-record argument against a `:struct`-typed parameter, and that check needs the
name, not just the path. The map travels in the IR's `:records` reading too, so
the two worlds' lowering can be compared on it.

The other half of the same choice is that a *raw* `descriptor/normalize` keeps an
unresolved `:struct` state reference (`StateSource` gained the key). The linker
resolves before a *linked* definition is normalized, but a harness that
normalizes a captured descriptor — the browser compiler-equivalence check does —
would otherwise be unable to normalize a definition whose state names a struct at
all, and could not compare the two worlds' captures.

---

## D4 — `omkamra.dsp.layout/defstruct` is the runtime-only shape

`§3.9` needs one struct shape a host packer (like `omkamra.xmp.pack`) and the DSP
kernel can both read without the packer pulling the compiler into a player
bundle (`D77`). `omkamra.dsp.layout/defstruct` is that shape: it shares
`capture/capture-struct` and `capture/capture-site` with `omkamra.dsp/defstruct`,
so the descriptor — `:name`, `:fields`, `:source`, `:resolution`,
`:dsp/value-symbols` — is identical, and a `:data` declaration reaches the
linker through the same resolution either way.

The one deliberate difference is `:dsp/dependencies`: `omkamra.dsp/defstruct`
bakes a Var (or qualified reference) for every nested struct it names, so a
descriptor carried through a transformer links in a browser with no namespace
resolution. `omkamra.dsp.layout` cannot — `linker/external-dependencies` would
pull the compiler — and does not need to: a runtime-only shape is a *static*
namespace member, so the linker finds a nested reference through the shape's own
`:source :namespace` (same-namespace nesting, the `xmp.state` case) or through
the definition's resolution. A shape that must be carried as an anonymous value
belongs in `omkamra.dsp` instead.

`omkamra.dsp.layout` also owns `region-layout`/`region-stride`/`field-index`,
re-exported from `omkamra.dsp`: the linker validates a region's leaves against
its element type with them, lowering folds an element index with them, and a host
packer computes the same offsets — one flattening, not three.

---

## D5 — the XMP regions are one shape, and their offsets are record indices

`§3.9` gives every XMP `:data` region a `dsp/defstruct` shape, in the leaf
namespace `omkamra.xmp.state`. The packer writes through it and the kernel reads
through it — `layout/field-index` on one side, `data-field` on the other — so a
field inserted into a region moves both at once instead of becoming a silent
misread. `state` requires only `omkamra.dsp.layout`, never `omkamra.dsp` or its
compiler, and the kernel's `:data` names these shapes, which is what keeps the
shapes out of a player bundle's compiler dependency (`D4`, `D77`). Because
`state` is a leaf, `omkamra.xmp.module`'s malli schema — validation the browser
never performs — is Clojure-only, so the pack graph carries no `malli` either.

The second half is a value change, not an addressing one: the instrument's
`:subinstrument-offset` and a pattern's track offsets are **record indices**, not
element offsets (`header-version` 8 → 9). The kernel asks for
`(data-field :subinstruments sub :sample)` or `(data-field :tracks event :note)`
and the stride is the shape's; the packer's `(sub * 16)` and `(track * 8)` are
gone from every reader. The region's *memory* layout is unchanged, so this is a
one-time header-version bump and nothing a target's storage has to know.

`omkamra.xmp.tests.instance/record-offsets` and `state-reader` (`§3.10`) are the
ABI-neutral reader built on the same shape, so a test reads a nested struct field
(`:voices.vib.phase`) it could not name before.

---

## D6 — `lfo-state` carries the LFO memory, shared by all four oscillators

`§3.11` nests a voice's `vib`/`trem`/`panb`/`insvib` as `lfo-state` sub-records.
`lfo-state` holds **five** fields — `phase`, `rate`, `depth`, `type` and
`memory` — not the four the plan names. The memory is the parameter a zero later
recalls; putting it in the struct means the effect-memory helper reads the same
record `advance-lfo`/`set-lfo` do, which is what makes the `§3.11`-step-5
collapse of the LFO helpers one helper instead of several with a second argument.

The cost is two unused cells: `panb` and `insvib` never recall a memory, so each
carries one `:int` per voice it does not read (the voice array grows by two
fields; `record-offsets` went 227 → 229 leaves). The alternative — four fields
with `vib-memory`/`trem-memory` left flat on `voice-state` — would make the two
oscillators that match `libxmp`'s `struct lfo` exactly the two whose helpers
still need that extra argument. The order within `lfo-state` is
`phase`/`rate`/`depth`/`type`; `insvib` used
`phase`/`type`/`depth`/`rate`, so its leaves are reordered (values are
position-independent, so corpus parity is unaffected). `insvib-sweep` stays a
field of the voice either way: a sweep is not part of the oscillator but the
instrument's ramp of its depth.

These shapes are declared with `omkamra.dsp.layout/defstruct`, not
`omkamra.dsp/defstruct`, for the reason in `D4`: `omkamra.xmp.state` is required
by `omkamra.xmp.pack`, so it must pull no compiler into a player bundle
(`D77`). `layout/defstruct` emits the same `:dsp/kind :struct` descriptor; it
differs only in not baking `:dsp/dependencies` for nested structs, which is
unnecessary because `lfo-state` and `voice-state` are static members of the same
namespace and resolve through the shape's `:source :namespace`.

---

## D7 — the converted helpers borrow the root records, not sub-records

`§3.11` step 2 converts every `^:process-scoped` helper to an explicit `:struct`
parameter, and step 5 wants the LFO and pitch helpers to take a nested
`lfo-state` or a single `voice-state` directly. P10c did only the first: each
helper takes the entry's `player` record and/or its `voices` record array, and
every call site forwards them; a helper that acts on one channel still takes the
array plus its `chn`. Passing `(get-field voices chn :vib)` or `(record-at voices
chn)` is P10f's job.

The reason is mechanical and safe. The records were already named `player` and
`voices` inside every body, so borrowing them as parameters changes **no body** —
the conversion is a parameter list plus a call-site prefix, and the compiler
checks it completely (arity, struct match, `JVM local has no slot`). Projecting
sub-records changes bodies (and drops the `chn`/`which` arguments a whole-array
helper carries), so it is a per-function redesign rather than a rewrite.
Splitting it out keeps the large pass verifiable, and lets the conversion itself
be reviewed as the syntax change it is.
