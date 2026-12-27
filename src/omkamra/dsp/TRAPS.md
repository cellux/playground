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
