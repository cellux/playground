# Decisions

This file records the design decisions that shape the implementation of milestones.

## Rules

- Deliberately separate from [`PHASES.md`](PHASES.md) (ordered work) and [`DIARY.md`](DIARY.md) (append-only progress log):
  - A **phase** is finished and then never changes.
  - A **decision** stays in force and is referenced by several phases until it is explicitly superseded.
  - `DIARY.md` records *that* a decision was resolved, not the decision itself.
- Decisions are never deleted. When a decision changes, mark the old one `superseded by Dn` and add a new decision entry.

## Decisions

Identifiers are `IMP-Dn` (this milestone's improvements), distinct from the
project's own `Dn` in `docs/omkamra/dsp/DECISIONS.md`.

### IMP-D1 — library namespaces may depend on `omkamra.dsp`; the pure runtime may not

The `omkamra.dsp.library.*` namespaces are compiled with `dsp/defn` (N3/N14), so
they transitively require the capture macro. That is acceptable because the
library is bundled at build time: the descriptors travel as data. The
*pure-runtime* namespaces — `worklet_adapters/pool_worklet.cljs`, `worker.cljc`,
`kernels/*.cljs`, `synth.cljc`, `synth/pool.cljc`, `event.cljc`, `schedule.cljc`,
`sequencer.cljc`, `modulation.cljc` — must **not** transitively require
`omkamra.dsp`, `omkamra.dsp.compiler`, `malli`, `squint`, or `omkamra.dsp.sci`,
so a worklet can load a kernel without a compiler. This is the tradeoff the
strict pure-runtime import list protects.

### IMP-D2 — no backwards-compatibility shorthands for bindings

`:control-bindings` values are the orthogonal axes map
`{:scope :rate :combine :lane? :slot?}` (N5); every axis defaults, so a partial
map is valid, and the historical mode keywords (`:scalar`, `:lane`,
`:additive-lane`, `:shared`) and `{:mode …}` maps are **not** accepted. The
description-level `:lane`/`:runtime-lanes` value is likewise the `:combine` axis
(`true`/`:replace` or `:add`, else absent), with no `:scalar`/`:additive-lane`
mode keywords. The library is in development, so a legacy spelling is removed
rather than mapped.

### IMP-D3 — generated combinator locals use `names/fresh`

A combinator that binds a generated local (`sum`, `mix`, `mono->stereo`,
`stereo->mono`, `unison`, `gate-latch`) asks `omkamra.dsp.names/fresh` for the
name (N12/D79), so it cannot collide with a wrapped voice's own parameters under
the no-shadowing rule (`P7c`). The name is deterministic within a lowering and a
`gensym` outside one.

### IMP-D4 — `:held-notes` is an integer, and `:retrigger?` is orthogonal

A synth description carries `:mode #{:poly :mono}`, `:held-notes` (an integer
`0..64`; `0` disables the fallback stack and is the `:poly` default, `8` is the
`:mono` default; non-zero with `:poly` is refused), and `:retrigger?` (a boolean,
default true, meaningful only for `:mono` with a positive `:held-notes`) (N17).
The old `:legato`/`:retrigger` modes are gone.

### IMP-D5 — the runtime zero-allocation bound is a fraction, and generous

`harness.browser/adapter-allocation-fraction` is `0.15`, not `0.1` (follow-up to
the review of N5). The runtime adapter measurement resolves a boxed number's
worth and drifts (a clean adapter reaches `0.11` of the control on a loaded
machine), while the deterministic half of the check is the syntactic scan of the
emitted adapter (`harness.worklet`). A real per-block view, closure, or array is
an order of magnitude over the bound and still cannot hide.
