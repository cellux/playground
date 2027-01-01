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

## DSP-T5 — a suite's needle must be the page's *selection* name, not the name of the row it produces

**Symptom:** a suite reports `selection: no check or case matched: ["instance
independence (js)"]` — for a needle that looks exactly like a check in a full run's
output — and the coverage reading calls that needle stale. The checks it names look
present in `browser/check-names` of any full run.

**Cause:** the page has two vocabularies. A check is *selected* by the string in
its `(selected? selection "…")` — 49 of them — and it *produces* result rows whose
names carry a target suffix ("instance independence (js)", "Squint AudioWorklet
adapter"). `selected?` matches a needle against the selection names and the
coverage reading matches it against the produced names, so a needle taken from the
output of a full run matches the reading and *not* the selection: the page builds
no check and reports an unmatched needle.

**Remedy:** write the needle from the page's own `selected?` string — the check's
name, not its rows' — and put a check that produces both targets' rows in the
shared group, because one selection name then means one check. `suites/coverage`
reports both directions on every run, which is how this was caught and is why a
needle change is never just a string edit.

## DSP-T6 — a check that throws aborts the page run, and a silent worklet scope is what it looks like

**Symptom:** `run-all!` prints `=== page: 28/29 checks passed ===` and fails with
`[:page "browser suite" "the js mono pool worklet reported: [\"the timeline was never
queued: timeout (the scope never answered any of the N status polls; 5 events were
sent)\"]"]`, and each arm's coverage reading names five or six needles as stale.
Nothing says "40 checks did not run".

**Cause, in two parts.**

1. The page's check chain is one promise chain; a check that rejects takes the
   chain's `catch`, which reports the failure *and* returns the rows collected so
   far. A truncated run therefore hides in its counts: `28/29` is a pass rate over
   what ran, and the missing checks are not failures — they are absent.
2. The worklet check's own failure is *silence*, not slowness: it creates an
   `AudioWorkletNode`, posts its events, and polls the node's port for a `status`
   every 10ms for 5s waiting for the scope to confirm. The message counts the
   requests that went unanswered, so `the scope never answered any of the N status
   polls` means the `AudioWorkletGlobalScope` never ran — as opposed to answering
   late, which the same message reports as `the scope last answered <type> with N
   events queued`.

**What it is not** (measured, so nobody has to re-derive it): `/dev/shm` peaked at
**0MB of 64MB** across two full runs (Chromium uses memfd, not the tmpfs), peak
chrome processes 8, minimum free memory 3.9GB — so neither the small `/dev/shm` nor
memory pressure is the cause. And it is **not the deadline**: a live scope answers in
tens of milliseconds even in a freshly launched browser (a 50ms deadline was tried
deliberately and passed), while the failures had no reply at all within 5s — a
hundred times the observed reply time. The context's own `state` is not evidence
either: an `OfflineAudioContext` is `suspended` until `startRendering`, which the
page calls *after* the barrier, so the state is always `suspended` at that point.

**Remedy:** read the coverage reading, not the row count — `:stale` names the
needles whose checks never ran, which is the only place the run says so; the counts
("28/29", "0 unowned") are computed over the rows that survived and cannot show an
absence by themselves. For the worklet silence itself there is no fix from inside
the harness: the remaining suspicion is the audio service — a separate Chromium
utility process — in a container with no sound device, and the one untried lever is
a full Chromium (`--headless=new`) instead of the legacy `chrome-headless-shell`,
which is not installed here. Operationally: `pkill -f "[c]hrome-headless"` between
runs (observed to clear it twice), and treat the failure as *loud but not a
regression* — it names the check, counts the unanswered polls, and appears on the
first worklet check of a run.

## DSP-T7 — the driver hands the page strings, and the page's target maps are keywords

**Symptom:** the Wasm adapter runs the JavaScript path, and the registration shim
throws `the base worklet processor  is not loaded` — with a *blank* name where the
`globalThis` slot should be. Both targets "work" until something checks which one
ran.

**Cause:** the page hooks take their arguments from `page/evaluate` as strings
(`"wasm"`), while the maps that name a target's base adapter
(`hosts.browser/base-processor-globals`) are keyed by keyword. `(get … "wasm")` is
`nil`, so the shim was built with an empty base name — and the target `(case …)`
fell through to the JavaScript branch, so the Wasm artifact was never assembled.

**Remedy:** keywordize at the page's entry point (`adapter-stage!`) and keep one
mapping on one side. A guard helps too: the shim's own "base not loaded" message is
what made the blank name visible, so it is worth keeping the error text specific
enough to show an empty string when the name is empty.

## DSP-T8 — a `dsp/defn` body may only name symbols that *resolve*

**Symptom:** defining a voice fails at macroexpansion with
`Syntax error compiling var at (…)` and `Unable to resolve var: <ns>/<sym>`, for a
body that looks like ordinary arithmetic — e.g. `(double sample)` in a scratch
namespace. The message names a symbol the author never wrote as a reference.

**Cause:** the expansion is not pure data. For every external call head the macro
emits the JVM's dependency map as `(var <resolved-symbol>)`, so the *compiler*
resolves each one while the definition is being compiled:

```clojure
(def trap-voice (assoc {...} :dsp/dependencies
                       {'user/f … (var user/f)}))
```

`f` must therefore be a Var in the defining namespace. A DSP library function
qualifies (`omkamra.dsp.library.oscillator/sine-oscillator`), and so does any
`clojure.core` *function* (`clojure.core/abs`); a bare Clojure **special form**
does not — `double` and `float` are special forms, so `(double sample)` tries
`(var user/double)` and fails, while `(clojure.core/double sample)` succeeds.
Symbols the DSP language owns (`if`, `let`, `+`, …) are excluded from the
dependency walk and are fine.

**Remedy:** use a name that resolves — a library definition, a `clojure.core`
function, or the same name through a namespace alias — or define the voice in the
namespace that owns its helpers. When writing a throwaway voice in a REPL or a
test, prefer `(* 1.0 …)`/`(clojure.core/double …)` over the bare cast.

## DSP-T9 — a bare `dsp/defn` returns `:float`, and the refusal names the callee

**Superseded (2027-01-01, `20270101-ergonomics-and-record-params` §3.4).** Both
halves of the confusion below are gone: the return-type mismatch now carries
`:dsp/definition`, the callee's qualified name, so the message points at the
helper rather than reading as a call-site rule; and `{:return-type :void}` is a
valid helper return, so a side-effecting callee no longer needs a dummy value.
The underlying rule — a definition with no `:return-type` is `:float`, as a bare
parameter is — is unchanged and is documented in `omkamra.dsp/defn`; only the
diagnostic and the `:void` escape changed. The entry is kept for its history.

**Symptom:** compiling an entry that calls a helper fails with
`DSP expression does not match the declared return type` and
`{:expected :float :actual :int …}` — but the `:form` in the error is **inside
the helper**, not in the entry, and nothing in the message names the helper. It
reads like a call-site rule ("this callee may not be called here") and it is not
one: nothing about the caller is wrong.

**Cause:** a definition with no `:return-type` *is* a float definition
(`capture.cljc`: `(or (:return-type spec) :float)`), exactly as a bare parameter
is a float. An integer-valued body therefore contradicts its own declaration, and
the check runs when the unit is lowered — from the caller's compile, over the
callee's body. `:void` is not a way out either: it is refused outside a
process-shaped definition ("DSP function return type :void is not supported by
the initial expression entry").

**Remedy:** say what the definition returns — `(dsp/defn frames-per-tick
{:return-type :int} [rate bpm] …)` — with the options map before the params
vector. A callee called only for its effect can stay a float definition and be
ignored, because a block-mode body's own value is dropped (D151); an integer
*value* must be declared, and a caller is free to ignore a declared `:int`.

## DSP-T10 — a 32-bit mask written as an unsigned literal is a runtime overflow

**Superseded (2027-01-01, `20270101-ergonomics-and-record-params` §3.6).**
`omkamra.dsp.numbers/int32` now normalizes an integer literal written in its
unsigned spelling into the signed 32-bit slot, and a value outside
`[-2147483648, 4294967295]` is refused with `:invalid-definition` instead of
overflowing the host, so the remedy below (*write the signed equivalent*) is no
longer required. The entry is kept for its history.

**Symptom:** a kernel that compiled cleanly throws
`java.lang.ArithmeticException: integer overflow` from `clojure.lang.RT.intCast`
the first time the code runs, with no line of DSP source in the stack — the Clojure
frames are the interpreter's, so the failing form has to be found by reading the
body.

**Cause:** a DSP `:int` is 32 bits, but the *literal* in the source is an ordinary
Clojure number. `0xffff0000` is `4294901760`, which does not fit in 32 bits, so
lowering it into the IR's int slot overflows — and it does so at *evaluation*
time in the interpreter even though every target will accept the signed value.

**Remedy:** write the signed 32-bit equivalent: `(bit-and x -65536)` for
`x & 0xffff0000`, `0xffff` and below for the rest. The arithmetic is identical
(bit operations do not care about the interpretation), and the literal fits.

This is not the same as `DSP-T7`/`unchecked-*` wrapping: nothing here wraps, the
value never reaches the wrapping operations.

## DSP-T11 — a `definterface` parameter hint is a class name, not a mnemonic

**Symptom:** loading a namespace that defines a `definterface` with an array
parameter fails with `java.lang.objects` — a class name that looks like it was
mangled by something, and no line of the interface in the message.

**Cause:** `^objects` is a *mnemonic* the Clojure compiler understands in `defn`
and `deftype` signatures, where it expands to `[Ljava.lang.Object;`. `definterface`
resolves a type hint as a class name instead, so `^objects` becomes
`java/lang/objects` and the class is not found. (`^ints`, `^floats` and the other
primitive array mnemonics behave the same way for the same reason.)

**Remedy:** name the class: `^"[Ljava.lang.Object;" data`. If the same ABI is also
implemented in a `deftype`, either spelling produces the same descriptor there —
`^objects` works in `deftype` — but writing the class name in both is what makes
the two signatures obviously identical.

## DSP-T12 — the runtime zero-allocation budget moves with the browser, not the code

**Symptom:** `run-all!` reports `zero-alloc wasm/f32` (often `/f64` too) as a
Wasm-verdict failure — `the adapter allocates N bytes per block, M thousandths of
the control's C, over 0.15`, with N around 35–40 and M around 0.24–0.29 — while
`run-browser` is `:passed? true` (it does not fold the runtime arm into the suite
verdict), every page check passes, and `harness.worklet/allocation-findings` on
the served adapter returns `[]`.

**Cause:** `omkamra.dsp.harness.browser/measure-adapter-zero-alloc!` measures the
adapter's `process()` as a CDP heap growth on the page's *main thread*, under
whatever Chromium `spel` launches — and `installed-headless-shell` deliberately
picks the *newest* `chromium_headless_shell-*` under `PLAYWRIGHT_BROWSERS_PATH`.
The number is V8's bookkeeping, not the code's: a Playwright/browser upgrade
changes how the engine accounts for the wasm glue (and WebAssembly's
main-thread behavior) without the emitted adapter changing at all. Seen when the
sandbox moved to Playwright 1.66.1 / Chrome for Testing 161.0.8219.4 (revision
1260): the wasm arms went from the ~0.11 of control the bound's own docstring
records to 0.24–0.29, with the `one-pole` probe kernel and every adapter-path
file (`hosts/`, `targets/`, `worklet_adapters/`, `harness/worklet.clj`)
untouched. The JavaScript arms kept passing, so it is the engine's wasm path.

**Remedy:** do not read a runtime zero-alloc failure as a regression until the
two deterministic halves agree — `harness.worklet/allocation-findings` on the
served adapter (a clean `[]` says the module did not change) and the git history
of `hosts/`, `targets/`, and `worklet_adapters/`. When the adapter is unchanged
and only the ratio moved after a browser upgrade, the engine is the cause: pin
the browser revision, re-baseline `adapter-allocation-fraction` as a deliberate
decision, or read the runtime arm as advisory and gate on the syntactic scan.
Raising the bound just to silence it weakens the one arm that can see a per-block
allocation the scan cannot.

**Resolved (2027-01-01, the same session it was recorded).** The runtime arm no
longer gates on `Runtime.getHeapUsage`: `harness.browser/adapter-figure` counts
typed-array allocations in the page by wrapping the constructors
(`testbed.cljs`), which is exact and identical on every engine, and
`harness.worklet/allocation-patterns` gained a closure pattern so the emitted
adapter is scanned as well. The heap figure is kept as a *diagnostic* only. The
trap stays as the reason the byte instrument is not a gate, and as the recipe for
recognising engine-side movement in any future heap reading.

## DSP-T13 — a browser `:only` that is a bare string selects by character

**Symptom:** `(run-browser {:only "compiler equivalence"})` runs the whole page
suite — all 94 checks, every pool worklet — instead of the one named, and reports
no unmatched needle. A narrowed run and a full run look the same, so the narrowing
is only visible in how long it took.

**Cause:** `:only` is a *collection* of needles, and `browser/run!` passes it
through `(into-array String (map str only))`. A string is seqable but is not a
collection, so a bare string is iterated **character by character**: `"compiler
equivalence"` becomes twenty one-character needles, each of which is a substring
of nearly every check name. The page's own "a needle that names neither a check nor
a case is a failure" guard never fires, because every character needle matched
something. The same shape reaches `testbed`'s `run-conformance!` through
`js->clj`.

**Remedy:** pass a vector — `{:only ["compiler equivalence"]}` — which is what the
docstring's examples show. As of `20270101-ergonomics-and-record-params` §P6,
`browser/run!` and `run-conformance!` both accept a bare string as **one** needle
and refuse any other non-collection, so the slip fails loudly rather than silently
widening the run.
