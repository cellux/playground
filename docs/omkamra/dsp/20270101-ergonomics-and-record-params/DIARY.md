# Development diary

An append-only log of completed work for [`PLAN.md`](PLAN.md).

## Purpose and rules

- **Append-only:** every completed slice adds a new dated entry at the end
  (before the `HANDOFF` section).
- **Timestamps required:** every entry includes a timestamp.
- **Immutable history:** earlier entries are never edited. Corrections and
  follow-ups belong in a new entry.
- **Single handoff:** pending work is tracked in a single `HANDOFF` section at
  the end of this file, updated in place before every context flush so the next
  session can pick up where this one left off.

The phase plan is [`PHASES.md`](PHASES.md); a phase is `P*` there and finished
and frozen once complete.

---

## 2027-01-01T17:37Z — P0 (phase breakdown); P1a: unsigned 32-bit literals (§3.6)

Baseline on entering was `a03e9e4`: JVM **462 tests / 3,788 assertions / 0
failures / 0 errors**. After this entry: **464 tests / 3,813 assertions / 0
failures / 0 errors**; `clj-kondo` and `cljfmt` clean on every touched path.

### P0 — Phase breakdown

`PHASES.md` was an empty stub, so it was fleshed out from `PLAN.md`: the twelve
§3 deliverables were grouped into eleven independently testable phases (P1–P11)
with a stated ordering rationale (constants/literals and recursive structs
first, because later phases read them) and an explicit gate per phase.

### P1a — Unsigned 32-bit integer literals (§3.6, `DSP-T10`)

- `omkamra.dsp.numbers` gains the one int32 normalization helper: `int32-min`,
  `int32-max` (`4294967295`), `int32-in-range?` and `int32`. `int32` narrows
  with `unchecked-int` on the JVM and `bit-or`/`| 0` in ClojureScript, so both
  hosts agree on the signed value an unsigned spelling names.
- `omkamra.dsp.ir.lowering/constant` now normalizes an integer literal through
  that helper instead of `(int form)`, which threw `ArithmeticException:
  integer overflow` for `0xffff0000` (the trap the plan cites at
  `ir/lowering.cljc:183`). A literal outside `[-2147483648, 4294967295]` is now
  refused with `:dsp/error :invalid-definition` naming the value, not a host
  overflow.
- `omkamra.dsp.descriptor/normalize-initializer` keeps the same integer check
  and adds the range check, so `:state`/`dsp/defstruct` `:int` inits accept the
  unsigned spelling and are stored as their signed 32-bit value.
- The shared refusals table (`harness/vectors.cljc`) gains
  `:refuse-int-literal-above-range` and `:refuse-int-literal-below-range`, run
  by both worlds; `tests/numbers.clj` pins the helper, and
  `tests/interpreter.clj` pins that `0x7fffffff`, `0x80000000`, `0xffff0000`
  and `0xffffffff` evaluate to their signed equivalents on the interpreter and
  the JVM through `dsp/invoke`.

**Failure shown (R5).** Before the change, `(dsp/fn {:return-type :int} []
0xffff0000)` threw a bare `ArithmeticException: integer overflow` with no
`:dsp/error` — captured directly in the nREPL — so both new checks were
observed failing on the pre-change code.

**Not done in P1a.** The plan asks for operator-vector entries in
`harness/vectors.cljc`; the refusal table and the interpreter/JVM test cover the
literal itself, but a process-shaped vector that also reaches the JavaScript and
Wasm targets is still owed (tracked in the handoff). The remaining half of P1 is
§3.5 (ordinary `def` constants).

---

## HANDOFF

**Next:** P1b — ordinary Clojure `def` scalar constants (§3.5). See `PLAN.md`
§3.5 and `PHASES.md` P1. It interlocks with P1a's `numbers/int32` helper and
with §3.7 (user macros), which will need the same value-position constant walk.

**Also owed for P1a:** operator-vector coverage for the unsigned literals that
reaches all four targets (JavaScript and Wasm need a `:process` case).

**Verified state:** `(omkamra.dsp.tests.suite/run-jvm)` green at 464/3,813;
`run-all!` (browser) has not been run this session.
