# `omkamra.dsp` traps

Non-obvious behavior of *this project's* own pieces — its harness, its checks, its
browser testbed — that has already caused failures. The repository-wide
[`TRAPS.md`](../../../TRAPS.md) is for tools and platforms (ClojureScript, Shadow,
clj-kondo, Squint, Web Audio, Playwright); a fact about how this project's own
harness behaves belongs here, using a namespaced id so a citation cannot be
confused with a root-level one.

A trap differs from a rule: [`RULES.md`](../../../RULES.md) says what to do; this file
records what the code will do regardless of intent. Append, never renumber.

## DSP-T1 — `run!`'s `:timeout` bounds readiness, not the run

*Added as root `T21`, moved here because it describes this project's own harness
rather than a tool or platform.*

**Symptom:** a browser check that never settles leaves the caller waiting
forever; the `:timeout` handed to `run!` never fires, and there is no error,
because nothing failed — one promise simply never settled.

**Cause:** `:timeout` is how long the page has to *become ready*
(`page/wait-for-function`); the run itself is a `page/evaluate` of a promise the
page owns, and `page/evaluate` waits for it without a deadline. A scope-side loop
that never advances — a zero-length sub-block is the way a render loop does it —
or a message no handler answers is enough.

**Remedy:** `run!` bounds the run (`:run-timeout`, default two minutes) and
reports a timeout in the shape a failed check has. The abandoned thread cannot be
interrupted, so the page call stays blocked until the browser context closes: the
point is that the *caller* returns.

## DSP-T2 — a differential replay's segmentation is invisible until a value is block-relative

*Added as root `T22`, moved here for the same reason as `DSP-T1`.*

**Symptom:** a browser check that replays a timeline through the interpreter as an
oracle passed for months, and then a new one fails with `Index out of bounds`
(inside the oracle, before the runtime was ever compared) or with a *drift* whose
sign is impossible — the runtime matches a replay that models the wrong rule.

**Cause:** the oracle rendered *event-to-event windows*: from one event's frame to
the next, or a whole partition when no event intervened. That segmentation is
invisible while every value a render reads advances continuously with the frames —
the samples of a concatenation do not depend on how it is cut. It stops being
invisible the moment a value is *block-relative* — a per-block control curve, a
per-block counter, a lane region written for the next block and read from the
block's own start — because a window that spans a block boundary then reads a
curve the runtime would have restarted.

**Remedy:** make the replay render the same *blocks* the runtime does, splitting
each at the events inside it, and measure a fragment's offset from its own block's
start. State the rule in the oracle's docstring rather than leaving it implicit in
a `min` — `pool-worklet-oracle` does.

## DSP-T3 — a WAT body is a tree, and a value read twice is emitted twice

**Symptom:** a small change inside one of the emulated builtin bodies — five
instructions of new work — makes the kernel 2-3x slower, and a body that looks like
a hundred instructions of arithmetic turns out to be thousands of instructions of
emitted code (`D130`: `log` at 1,414 for ~150 of work, with 141 copies of one
`i64.reinterpret_f64` and 23 `f64.div` for a single division of source; the shared
`sin`/`cos` reduction at 2,313 instructions *each*, over half of a module that was
78 KB of WAT otherwise).

**Cause:** WebAssembly's text format is an expression *tree*: a value used twice is
written twice, and there is no common-subexpression elimination to hope for. A
Horn polynomial over a shared `t2` therefore re-derives `t2` — and everything `t2`
is made of — at every term, and anything added near the root of that tree is
multiplied by the number of readers it has.

**Remedy:** bind a value the body reads more than once to a local, which
`emulation-function-form` supports as `{:locals [[name type] ...] :statements
[...] :result expr}` (as `f64-atan-body` did for its running argument, and as
`f64-log` now does for its split). Count the emitted instructions, not the source's:
`(count (re-seq #"\(" (wat-func-text wat "$dsp_log")))` is the whole check, and it
is cheap enough to run before and after an edit to an emulated body.

## DSP-T4 — a definition in a shared `.cljc` table needs `#dsp/float`

**Symptom:** a definition that compiles on the JVM is refused by the *page* with a
type error that names a literal: `{:dsp/path [:body 0] :expected :float :actual
:int :form 1 :dsp/error :invalid-definition}` — for a body written `[1.0]`. The
same table, run on the JVM, passes; the two worlds disagree about what the
definition *is*.

**Cause:** ClojureScript has one number type, so a `1.0` read by a browser reader
is the integer `1`, while the JVM keeps the double. A shared `.cljc` file is read
by each world's own reader, so a definition written there means one thing on the
JVM and another in the page. This is `D78`'s rule, and it applies wherever a
literal's *type* is load-bearing: `1` where a `:float` is expected is a type error,
not a promotion.

**Remedy:** box the literal with the `#dsp/float` reader tag (`#dsp/float 1.0`;
`2` stays an int), which both readers honour, and require `omkamra.dsp.readers` in
the namespace that uses it, because a data reader's Var is resolved but not loaded
by the reader. The tag is not needed for a *source string* that both worlds compile
— SCI and the JVM reader each read the text the same way — only for a definition
that is a value in a shared table.
