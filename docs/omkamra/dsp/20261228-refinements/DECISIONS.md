# Decisions

This file records the durable design decisions that shape the implementation of
the milestone described in [`PLAN.md`](PLAN.md).

## Rules

- Deliberately separate from [`PHASES.md`](PHASES.md) (ordered work) and
  [`DIARY.md`](DIARY.md) (append-only progress log):
  - A **phase** is finished and then never changes.
  - A **decision** stays in force and is referenced by several phases until it
    is explicitly superseded.
  - `DIARY.md` records *that* a decision was resolved, not the decision itself.
- Decisions are never deleted. When a decision changes, mark the old one
  `superseded by Dn` and add a new decision entry at the end without renumbering
  existing entries.

---

## D1 — `:evaluator` is not a public option; SCI is the only string front end

(`N4`, phase R1.) A source string is always evaluated by SCI on both worlds.
An explicit `:evaluator` is rejected with `:dsp/error :unsupported-option`
before option validation. The JVM's own reader and macros survive only as
`omkamra.dsp.harness.conformance/native-evaluate`, the oracle the SCI front end
is held against; `:float->int :native` is unrelated and unchanged.

## D2 — The JVM-only raw ABIs stay off the facade

(`N5`, phase R2.) `process-checked!` and `process-unchecked!` are reachable
through `omkamra.dsp.instance.jvm` only. `dsp.clj` and `dsp.cljs` expose the
same portable lifecycle vocabulary (`dump`, `process-instance?`,
`create-instance`, `destroy!`, `invoke`, `process!`, `initialize!`, `reset!`).

## D3 — Two definition parameter shapes only

(`N8`, phase R3.) `dsp/defn`/`dsp/fn` accept the shorthand parameter vector and
the map-spec (`{:params …}`) map. The packed `[{:params …} body]` shape is
refused with `:invalid-definition`, and a body's forms always live in the
definition form (so `box-body`'s container is that form).

## D4 — `get-field` is the record reader

(`N9`, phase R4.) The explicit record-field read is `(get-field record …)`,
symmetric with `set-field!`. The keyword shorthand `(:field record)` and
`aget`/`aset` are unchanged; `(field …)` is an ordinary unresolved call.

## D5 — `with-bus-effect` names the post-mix stage

(`N10`, phase R5.) `omkamra.dsp.instrument/with-bus-effect` appends a post-mix
bus stage (per-voice effects use `comb/through`). The old `with-effect` name is
gone.

## D6 — Definition-site resolution comes from `&env`, and library refers are portable

(`N1`, phases R6a/R6c.) Under ClojureScript macroexpansion, `dsp.clj` reads the
caller's namespace analysis from `(:ns &env)` (`:requires` as `{alias lib}`,
`:uses` as `{referred lib}`) and hands `capture/capture-function` the
`{alias ns}` / `{name qualified-id}` maps it resolves against; on the JVM (and
in SCI) it keeps reading `*ns*`. Because the analyzer's `:uses` is what the CLJS
snapshot sees, a library namespace's cross-namespace `:refer`s must be
unconditional `:require`s — a `#?(:clj …)`-only refer is invisible to the CLJS
snapshot, so an unqualified call would resolve to the caller's namespace and
fail at link time. The `omkamra.dsp` macro require itself stays conditional to
avoid a runtime cycle through `library-registry`.

## D7 — A captured definition carries its own dependency references

(`N1`, phase R6b.) `dsp/defn`/`dsp/fn` emit `:dsp/dependencies` naming the
external definitions the body, state transitions, and record interfaces
reference, so a ClojureScript build can reach an app's and the library's own
definitions without a manual `:definitions` map. The reference is a Var
(`#'sym`) on the JVM — so a live redefinition is seen — and the
namespace-qualified variable under ClojureScript, which also makes the compiler
include the namespace and report a missing require or typo. The map is empty and
omitted when there is nothing to name. `dsp/defstruct` emits none.

Because the emitted references are not pure EDN (Vars on the JVM, live variables
in ClojureScript), `:dsp/dependencies` is stripped at both normalize boundaries:
`descriptor/normalize` drops it centrally, and the linker strips it again at
`as-definition`. The graph is collected before either by
`capture/carried-definitions`. The linker treats struct entries as definitions
too — partitioning supplied/carried entries into functions and structs — since a
struct may arrive through `:definitions`, `:library`, or a carried dependency in
addition to the resolver. Self-references are never emitted, so recursion still
fails at link time with `:cyclic-dependency`.

## D8 — The DSP library is opt-in, never a default seed

(`N1`, phase R6d.) `omkamra.dsp.cljs` does not require
`omkamra.dsp.library-registry`; its default resolver is empty, so a static
`.cljs` build that calls one library namespace does not carry all nine.
`omkamra.dsp.clj`'s `compile` does not seed `:library` either. A definition
reaches its calls through `:dsp/dependencies`; a source string passes `:library`
explicitly; `library_registry.cljc` stays a leaf namespace used by
`library/doc.clj`, the tests, and harness equivalence.

This means a carrier built at runtime (not a static `dsp/defn`) must name the
definitions it calls too. `instrument.program/chain-effect` folds an effect the
bus body calls by id, so it records the effect in the derived bus's
`:dsp/dependencies` alongside the bus it wraps.

## D9 — A served definition names a Var dependency by its symbol

(`N1`, phase R6d.) `:dsp/dependencies` is a link-time carrier: on the JVM its
values are Vars (`#'sym`) for live redefinition, which is not readable EDN. When
a definition is served to a browser (`conformance/dependency-symbols`), each Var
value becomes the qualified symbol naming it. The symbol is not a definition:
`capture/carried-definitions` collects only Vars and descriptor maps as supplied
definitions and leaves a symbol for the linker's resolver, which reaches the
browser's registry.

## D10 — The `dsp/defn` kondo hook sees the body's references

(`N1`, phase R6c.) The `dsp/defn`/`dsp/fn` clj-kondo hook emits the body's forms
as a vector carrying `:clj-kondo/ignore true`. clj-kondo resolves the symbols the
body references — marking a `:refer`ed library function used — while the blanket
ignore suppresses the findings the embedded DSP language would otherwise raise
(unresolved operators, `redundant do`). The library namespaces therefore need no
inline `#_{:clj-kondo/ignore …}` annotations.

## D11 — A tuple is a positional record product

(`N6`, phase R7a.) A tuple is a fixed-width, homogeneous product of `:float`
lanes. Its *descriptor* type is `{:type :tuple :count n :element :float}`, whose
shorthand in map-specs is `[:tuple n :float]`. At link time it lowers to the same
multi-output `:record` product a named `defstruct` uses, with anonymous integer
fields, so the IR, the split-local convention, and all four backends carry it
with no new node type: a tuple value is `{:op :record :type :record
:record-leaves [{:path [0] …} …]}`, `(nth t i)` is a `:project` at `[i]`, and a
`let` pattern is a temporary tuple binding plus one `nth` per name.

The linker resolves structs and tuples *before* `descriptor/normalize`, so it
validates a shorthand tuple type itself rather than relying on the descriptor
schema. `:record` is not a logical type, so `validate-expression-types!` skips
the scalar comparison for a record/tuple return, which the IR checks against
`:return-record` instead.

## D12 — A record/tuple callee returns through caller-owned out-slots

(`N6`, phase R7c.) A call produces one value, so a record/tuple return cannot be a
return value on a stack ABI. Instead a definition lowered for a *process*
artifact appends one out-slot state entry per returned leaf to its own state (after
its own slots, before its call partitions), and its body writes the returned lanes
there with `:state-store` instead of `:return`. Each call site allocates its
partition — which now includes the out-slots — invokes the callee as a void call,
and reads the lanes back as `:state-load`s at `partition-base + out-index`, from
which it builds the `:record` value.

The out-slots are ordinary state, so no backend needs a new instruction: they are
the same `:state-store`/`:state-load` every backend already emits. Only the
callee's *signature* changes — it returns nothing — and `:jvm`/`:wasm` read that
from `(seq (:out-slots definition))`.

This is why a definition lowered for a `:function` artifact (no arena) and a
definition with user scratch arrays have no out-slots and stay inlined: neither
has a caller-owned partition to write into. `module-state-sizes` counts the
out-slots so the entry's scratch still starts after the whole state region.

## D13 — A tuple parameter is passed as its flattened lanes

(`N6`, phase R7d.) A call has one value per argument, so a tuple *parameter*
cannot cross a call boundary as one value any more than a tuple return can (D12).
It crosses one lane at a time instead: `ir/lowering`'s `flat-params` gives the
callee one ABI parameter per tuple element, named after the source parameter
(`t$0`, `t$1`, …); a call site flattens a tuple argument into those lane values,
and the callee's body binds the source name to a `:record-value` whose leaves
carry the lane parameter's local. `(nth t i)` and `let` destructuring then lower
to a plain `:local` load — no `:project`, because no record value is materialized.

The named local is generated deterministically from the parameter name, so the
same descriptor produces the same ABI in every target and in both worlds; the
flattening is applied in `signatures` (for the call site) and in `lower*` (for the
callee's IR `:params`), so the backend descriptors and slot layouts need no
change. The declaration's `:type` stays the canonical tuple map the schema
already accepts, so a call is checked against the declared parameter and only
then flattened.

`comb/through` is the first user: an effect whose first parameter is a tuple takes
the wrapped voice's `[left right]` directly. This is what makes the `:void` /
`with-buffers` branches removable from `comb/guard` and `comb/poly` (R7d): a voice
returns a value, so a combinator selects, sums, or skips a value, and
`with-buffers` is left as the low-level region surface for the `region-buffers`
fixture.

## D14 — The Wasm bus kernel's planar copy waits for the multi-channel bus

(`N6`, phase R7e.) A process's input and output widths are independent: the
descriptor takes `:input-channels`/`:output-channels` (with `:channels N` the
symmetric shorthand), the IR carries both, the ABI reports both, and each target
validates each port against its own width. Of the four `*-bus-kernel`s, three
already pass `input`/`output` straight through to the host process call — the JVM
`process-unchecked!`, the interpreter's `process-context`, and the generated
JavaScript `process` — so asymmetry reached them for free.

The Wasm bus kernel is different: it copies the bus's audio into its own linear
memory by hand, so a planar generalization there is real code. It is deferred to
`R9`. The current instrument bus is one mono kernel instance per channel, so the
planar branch would be unreachable — and an unreachable branch is a branch whose
correctness nothing checks (R5). R9 rewrites the instrument to one multi-channel
bus kernel and is the first caller that exercises it, which is where the
generalization belongs.

## D15 — A control's value is the sum of its sources

(`N7`, phases R8a/R8b, landed together.) How a control reaches an instance is a
*compile-time* decision, so it left `:process :controls` entirely. The definition
declares math; the caller says how each control is bound, with the
`:control-bindings` option:

- `:scalar` -- the block-rate parameter alone (the default);
- `:lane` -- a per-frame slice of the lane region, *alone*, so the control leaves
  the scalar argument list;
- `:additive-lane` -- the parameter *and* the lane, summed;
- `:shared` -- a slice of the one pool-wide region.

The simplification is to stop treating these as four special cases and treat a
control's value as the **sum of its sources**: `{:kind :scalar}`, `{:kind :lane
:offset …}`, `{:kind :shared :offset …}`. One binding expression then serves every
mode, and the mode is data rather than a branch.

Two consequences make the rest fall out:

1. **A lane is read in exactly one place.** The entry that owns the region makes
   the read; a callee receives the value as an ordinary argument. So `(lane …)`
   has no purpose and is gone, and with it the whole F3/F4 callee plumbing
   (`:lane-region?`, `:lane-base?`, `:lane-frame-offset`, `:lane-name`, the
   region and base ABI parameters): a callee is an ordinary function of its
   parameters. Crucially this also means *no new IR op and no backend change* --
   a lane read is the same `:buffer-load :lanes` it always was, only its offset is
   now a single compile-time constant instead of a constant plus a runtime base.

2. **A lane belongs to a control, not to a slice.** A fused entry's per-slot
   control keeps one base lane and names the slice its call site is
   (`{:mode :lane :lane base :slot i}`), which is the same fact F4 encoded, from
   the other side. The region still holds one slice per voice, so the host's
   `write-voice-lane!` contract (`(+ lane-offset (* slot lane-stride lane-count))`)
   is unchanged.

`comb/poly` and `instrument/program`'s `chain-effect` carry bindings across the
rename they do (per-slot copies, effect parameters to chain arguments) by putting
the expanded map on the derived definition's `:options`; a definition's own
compile options apply wherever it is lowered, so `ir/lower-process` is
self-contained and the harnesses do not have to thread the option. `synth` derives
the bindings from `:parameters` (`:lane`) and `:runtime-lanes`, so a description's
declaration is the only syntax a patch needs.

## D16 — The post-mix bus is one multi-channel processor

(`N2`, phase R9.) A stereo instrument used to get **one independent mono bus per
output channel**: the pool rendered each channel, and each channel ran the folded
chain through its own instance. That makes cross-channel processing impossible by
construction — a ping-pong delay, a mid/side stage, or anything that looks at both
channels at once has no place to stand — and it has no room for a mono source to
become stereo, because a per-channel bus is handed one channel in and must return
one out.

The bus is now **one processor whose input and output widths are independent**
(R7e made that machinery symmetric; this is its first real consumer):

- `lower-bus` folds the chain over an identity root of the *pool's* width, and the
  chain's output width is whatever the last stage returns. `instrument-pool`
  creates one instance, renders the pool into a scratch of the pool's own width,
  and has the bus write the caller's output — a different width for mono-to-stereo,
  the same one otherwise. An empty chain has no bus at all.
- A stage's input width is its first parameter's type and its output width is its
  return type. A **mono** stage on a multi-channel chain is lifted: the frame is
  bound once, the stage applied per lane, one call-site state partition each.
  A multi-channel stage takes the frame tuple whole. A widening stage cannot be
  lifted onto a multi-channel chain — the language has no tuple of tuples — so it
  belongs on a mono chain, and that refusal is explicit.

The two simplifications the `R8` model earned pay off here: a stage is an ordinary
function of its parameters (no region, no base), so lifting is a plain call in a
`let`; and the tuple/param/out-slot conventions (`D11`–`D13`) are the only
machinery the width contract needs, so **no backend instruction was added** — only
the Wasm bus kernel's hand-written planar copy (D14), which this makes reachable.

Containment follows from there being one instance: one decision for the whole bus.
Under `:reset` a non-finite sample on *any* output channel silences the whole
block, re-seeds the single instance, and bumps one counter (`inst-program/bus-stats`),
so a cross-channel stage cannot keep a poison one channel handed the other.

## D17 — A matrix source need not be a voice control

(`N11`, phase R10.) The modulation matrix's *sources* used to be drawn from the
voice's control plan, so `reference-voice` had to declare `velocity`, `mod-wheel`,
and `brightness` as controls its DSP never read — purely so the host step could
find them. That is a declaration the voice does not own: how a source reaches the
host is the host's business, and the voice should say only what its DSP uses.

The name universe is now the **pool's**: `synth/runtime-parameter-names` ∪ the
description's declared `:parameters` ∪ the voice's control plan
(`reference/host-parameters`). `instrument-step` reads a name by whichever of the
three it is — a runtime array, a parameter cell, or a resolved control — and only
a *target* must still be a control, because the voice has to read what is
modulated. A name that is none of the three fails with `:invalid-matrix` and
lists the names it knew.

Two things follow that are worth stating as rules:

1. **A runtime source cannot be read through a function on the audio path.** A
   Clojure function cannot return a primitive when a reference is among its
   arguments, so `pool/runtime-value` boxes a `double` per read — which is what
   the allocation budget measures. The pool therefore also exposes
   `runtime-reader`, which names the backing array and the shape of the read, and
   `instrument-step` indexes the array itself in one flat loop per shape. The
   readable oracle (`instrument-state`) may use `runtime-value`; the step may not.
2. **The host writes only effective values.** A modulated target goes to the
   control array the kernel reads (`set-voice-controls!`), never to the base
   parameter cell, so repeated steps do not compound — the invariant `D15`'s
   siblings rely on, now pinned for both a voice target and a `:shared` source.

## D18 — A sequencer drives render targets, and a target declares its own shape

(`N3`, phase R11, the last of the plan.) `sequencer.cljc` used to take voice
pools and tell a single one from a map of them with `(map? pool-or-pools)`. That
is wrong in both directions: a live instrument is a map too, so a single
instrument was read as a routing table of pools, and the test was never a
capability test to begin with. It also rendered mono only — one flat output, one
`schedule/render-block!` slice — and modulated once per block.

Three decisions replace it.

1. **A protocol, and the capability test first.** `omkamra.dsp.render-target`
   declares `RenderTarget` (`target-channels`, `target-f64?`,
   `target-max-block-frames`, `target-note-on!`, `target-note-off!`,
   `target-set-shared-parameter!`, `target-render!`) and `render-target?`.
   `sequencer` asks `satisfies?` first and only then reads a `{name target}` map,
   so a lone live instrument is one target. `VoicePool` extends the protocol in
   `synth.pool`; `LiveInstrument` is a `defrecord` in `instrument.program`,
   which is still a map — `(:pool instrument)` and `(assoc instrument :step …)`
   work, and a record merged with a host map stays a record — but it is also a
   thing a host can ask about. The built-in `:note-on`/`:note-off`/`:parameter`
   handlers call the protocol, so `:parameter` reaches an instrument's *bus*.
2. **The target declares its width and precision; the sequencer validates and
   follows.** `target-channels` is 1 for a mono pool, 2 for a stereo pool, and the
   bus's output width for a live instrument; `target-f64?` is the pool's element
   type — which the bundle's runtime config now carries as `:precision`, beside
   `:channels`, taken from the artifact — or the instrument's. `sequencer`
   allocates its scratch from that width (`mixing/scratch-buffer`: a flat array
   for mono, a planar block otherwise), sums every channel through
   `mixing/channel-of`, and copies a segment back with `schedule/copy-range!`'s
   new `channels` arity. A set of targets that disagrees on width or precision is
   refused at construction with `:invalid-synth`, not as a class cast inside a
   kernel on the first block; an explicit `:precision` option is kept, as an
   assertion about the targets rather than their source.
3. **Modulation is per segment, forever.** A target that modulates does it inside
   `target-render!` — the live instrument runs a step a host attached under
   `:step` (the reference host attaches the matrix) — and the sequencer calls
   `target-render!` once per segment, right after dispatching that segment's
   events. Modulating once per block was the last thing that made the audio depend
   on the block size: an event landing mid-block now re-derives the controls for
   the frames after it, so output is bit-identical under any partition.

What the allocation budget does and does not claim: the sequencer's loop adds a
small constant over the target's own render (72 bytes a block on a warm JVM,
independent of the frame count and of the target's width), and that constant is
the API-boundary boxing the namespace docstring already describes — a `long`
handed to a `Var` is boxed at the call site. It is not zero, and the test asserts
the comparison rather than the zero. The claim it *does* make is that nothing is
allocated per segment.

## D19 — A definition's own control bindings win; a description supplements them

Found by the milestone review (`REVIEW.md` `F1`). `synth-bundle` merges two
sources of `:control-bindings`: the captured **definition**'s own
`:options :control-bindings`, and the ones `synth/control-bindings` *derives* from
the **description** (`:parameters` `:lane`/`:scope`, `:runtime-lanes`). Two things
were wrong with how it did that, and only the second is a decision.

The first was spelling. `synth/control-bindings` normalizes the description, so it
keys by **keyword** (`:cutoff`); a captured `dsp/defn`'s controls and bindings are
keyed by **symbol** (`'cutoff`). The merge kept both keys, and the filter that
keeps only controls the voice actually declares -- `(contains? voice-controls name)`
with `voice-controls` a set of symbols -- then dropped every keyword-keyed entry.
So a description's `:lane`/`:scope :shared`/`:runtime-lanes` bindings *never*
reached the ABI; only the definition's own survived, silently. Both halves are now
folded to symbols (`descriptor/normalize-control-bindings`) before merging.

The second is precedence, and it needs stating because *both* sources can speak
about one control. The rule is: **the definition wins, the description fills in
the rest.** `(merge (derived …) definition-bindings)` — the definition is second.
`lane-carried-control` declares `{:mode :additive-lane}` for its `amount`, and
`lane-voice-description` declares `:amount` `:scope :shared`; the control stays an
additive lane (its *mode*) and reads the pool-wide region (its *scope*). The two
are different properties and come from different places: how a control is *bound*
is the DSP unit's compile-time decision, which is what `D15` says, while *whose*
values those are is the description's parameter declaration, which the pool reads.
This is the behavior the milestone's lane tests already pinned; the ordering makes
it explicit rather than an accident of a spelling mismatch.
