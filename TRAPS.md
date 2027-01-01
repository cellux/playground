# Traps

Repository-wide non-obvious behavior that has already caused failures.

A trap differs from a rule: [`RULES.md`](RULES.md) says what to do; this file
records what the toolchain or runtime will do regardless of intent. Each entry
names the symptom, explains the cause, and gives the shortest remedy.

Keep this file repository-wide. A new trap belongs here only when it describes a
real, non-obvious failure mode that is likely to recur, applies beyond a
project-specific implementation detail, and has a concrete symptom, cause, and
remedy. Put project-specific behavior in that project's documentation instead.

Once established, traps are appended and never renumbered, so citations remain
stable. If a trap stops applying or belongs elsewhere, mark it superseded and
point to its canonical replacement rather than deleting or reusing its number.

## T1 — `js` is a reserved ClojureScript alias

**Symptom:** `(:require [some.js :as js])` compiles without warning, but `js/f`
fails at run time with `f is not defined`.

**Cause:** ClojureScript treats the `js` prefix as JavaScript global access, not
as a normal namespace alias.

**Remedy:** use another alias, such as `js-target`.

## T2 — A `.cljc` macro is not visible to its own ClojureScript side

**Symptom:** a macro defined in a `.cljc` namespace works from other namespaces
but is unavailable while compiling the ClojureScript side of that same
namespace.

**Cause:** macros execute on the JVM; the ClojureScript side of the defining
namespace cannot consume its own `defmacro` as an ordinary local definition.

**Remedy:** move the macro to a separate macro namespace or write out the form it
would have generated.

## T3 — An unescaped quote in a Clojure docstring breaks the enclosing form

**Symptom:** loading fails with an error about `defn` or its spec rather than an
error that clearly identifies the docstring.

**Cause:** an unescaped `"` terminates the string, so the reader changes the
shape of the enclosing definition.

**Remedy:** escape the quote, use Markdown emphasis when quotation marks are only
stylistic, and inspect the preceding docstring when a definition suddenly fails
to conform.

## T4 — Bulk source edits can hide structural damage

**Symptom:** a scripted replacement misbalances delimiters or inserts a form at
the wrong nesting level, and subsequent indentation makes the result look
intentional.

**Cause:** textual scripts do not understand Clojure structure, and `cljfmt`
formats the structure it receives rather than validating the intended one.

**Remedy:** replace a unique exact block or rewrite the complete form, then run
clj-kondo. Treat lint and reader results as structural evidence; indentation is
not evidence.

## T5 — `defonce` preserves test stubs across reloads

**Symptom:** a test or experiment behaves as though a temporary stub were still
installed after the source has been restored and namespaces reloaded.

**Cause:** reload deliberately preserves `defonce` values and other mutable
session state.

**Remedy:** restore the value explicitly or restart the development JVM. Suspect
session state before diagnosing source that no longer contains the stub.

## T6 — Shadow does not invalidate a build for a transitive macro dependency

**Symptom:** a `.cljc` file that uses a macro keeps its previously compiled
output after a *helper* namespace the macro requires changes. `shadow/compile`
reports `0 compiled` and the page runs the old behaviour, even though the helper
was edited.

**Cause:** Shadow tracks the macro namespace itself as a build input, but not
necessarily the `.cljc` namespaces that macro namespace requires. A change there
does not invalidate the consuming files.

**Remedy:** clear the build's cache (`.shadow-cljs/builds/<build-id>/`) and
recompile when a macro's helper changes, or touch the consuming file.

**Note (2027-01-01):** `omkamra.dev.frontend/clean-build!` now stops the build's
watcher and deletes its `.shadow-cljs/builds/<build-id>/` cache and its `.dev/`
output in one call, without stopping `:on-demand-http` or restarting the JVM. It
validates the build id and refuses paths outside those roots.

## T7 — ClojureScript has no runtime namespace resolution

**Symptom:** code that resolves a namespace at run time works on the JVM and
fails in a ClojureScript build — `find-ns`, `ns-resolve`, `resolve`, `ns-publics`
and `ns-interns` either error or demand a literal symbol.

**Cause:** in ClojureScript all of these are *macros* that expand against the
compiler's own state. There is no runtime namespace to look a name up in, and
`ns-publics`/`ns-interns` accept only a literal quoted symbol.

**Remedy:** write one literal `(ns-publics 'the.namespace)` per namespace, or use
an explicit registry rather than reflection.

## T8 — `:file` in a macro form differs between the two readers

**Symptom:** data derived from a macro's `&form` metadata is equal on the JVM and
in the page except for a `:file` key.

**Cause:** Clojure's reader does not stamp a macro form with `:file`;
ClojureScript's (Shadow's) does.

**Remedy:** do not put `:file` into data that must compare across the two
readers. Use a portable source location such as namespace, line, and column.

## T9 — `tools/reload` refuses a whole-session reload after a large change

**Superseded by T16.** The symptom and remedy below still hold, but the cause was
wrong: the trap blamed "a run of new namespaces and moved files", while the
refusals agents actually hit were a *single* changed file whose dependent closure
was large. The guard now keys on changed namespaces (T16), so that case no longer
refuses. Kept as written for the history; read T16 for what fires today.

**Symptom:** `(tools/reload)` reports `:status :refused` and "a replaced baseline
rather than an edit", reloading nothing.

**Cause:** the reload tool compares the loaded set against a baseline; a run of
new namespaces and moved files looks like a replacement rather than an edit.

**Remedy:** reload the affected namespaces by name (`(tools/reload 'the.ns)`) in
dependency order. When a multimethod's own namespace is reloaded, re-register the
methods other namespaces added to it (reload those too). Restart the JVM only if
a targeted reload is not enough.

## T10 — `read+string` folds a `#_` discard into the *next* form's text

**Symptom:** a walk over `read+string` output that asks "is this form's text a
numeric token?" sees the form after a `#_` with text beginning `#_…`, and so
misfires; reassembling a form from its text drops or moves the discard.

**Cause:** `read` skips a `#_` form and returns the form *after* it, but
`read+string` returns the text spanning both — the discard is a prefix of the
returned text, not a form of its own.

**Remedy:** strip the known prefix macros (`#_`, `#'`, `~@`, `'`, `` ` ``, `~`,
`@`, `^`) before walking, and re-read the remainder so the reader itself discards
what it should.

## T11 — reloading a *new* namespace does not reload its new dependents

**Symptom:** a namespace is added, and existing namespaces gain a `:require` of it.
`(tools/reload 'the.new.ns)` reports success, and the suite then runs green — on
the **old** versions of those existing namespaces, which never saw the new one.

**Cause:** the reload tool schedules dependents from the **loaded** graph. The
existing namespaces were compiled before the new dependency existed, so nothing
links them to the new namespace and nothing queues them. The result only hints at
it: `:stale {:count n, :sample [...]}` lists the namespaces it knows changed but
did not reload.

**Remedy:** reload each *edited* namespace by name — its own file changed, so it is
picked up — or restart the JVM. Do not trust a green suite that ran while `:stale`
was non-empty.

## T12 — `next.jdbc` qualifies result columns by table name

**Symptom:** a row that a query plainly returned reads as absent or nil —
`(get row :content)` is nil even though `SELECT content …` matched a row, so an
existence check falsely reports no object.

**Cause:** `next.jdbc`'s default result-set builder keys a row by the table-
qualified column name, for example `:objects/content`, not by the bare column
label `:content`.

**Remedy:** pass `{:builder-fn next.jdbc.result-set/as-unqualified-maps}` to the
query, or read the qualified keys deliberately. Do not assume the bare label.

## T13 — Playwright does not report `AudioWorklet.addModule` fetches

**Symptom:** while verifying a page that loads AudioWorklet modules, Playwright's
`page.on-request` / `page.on-response` handlers never fire for the worklet
scripts, so a check that "the asset loaded" or "the server returned 200" sees
nothing — even though the app's audio state advanced and the script really was
served.

**Cause:** `AudioWorklet.addModule(...)` resolves its module in the worklet
global scope, which is not part of the page's main network event stream that
Playwright forwards. The request is made, but the page-level events do not show
it.

**Remedy:** verify worklet assets through the app's resulting state (for
example, an audio status that only reaches its next value after every
`addModule` promise resolves) or through the HTTP server's own access log, not
through Playwright request/response events.

## T14 — a stale clj-kondo cache reports phantom arity errors

**Symptom:** `clj-kondo` fails a file that plainly compiles and runs, reporting
`foo is called with 2 args but expects 1` (or a similar arity mismatch) for
private functions defined with the arity that is being called. The same file is
clean under `clj-kondo --cache false`.

**Cause:** clj-kondo's analysis of a namespace is cached under
`.clj-kondo/.cache`. If the file's arities changed since the cache entry was
written — for example, after a refactor that moved functions between files or
altered their signatures — the cached var metadata is used instead of the
current source, and the arity in the cache no longer matches the call.

**Remedy:** delete `.clj-kondo/.cache` (it is gitignored and regenerated) and
relint. To confirm the report is phantom before clearing, run the same lint with
`--cache false`; if that is clean, the cache is stale.

## T15 — Squint mis-names a `defclass`-body `let` local it calls or interpolates

**Symptom:** a `defclass` (Squint) body fails at run time with `X is not defined`
for a `let` local that plainly exists. The compiled JavaScript binds the suffixed
name (`kernel_factory118539 = …`) but the use site is the *unmangled* name
(`kernel_factory()`), so the reference resolves to nothing. The same code in a
top-level `defn` compiles correctly.

**Cause:** Squint's name mangler does not apply its uniqueness suffix to a
`defclass`-body `let` local used as a **function call** or interpolated into a
`str` template; value reads and property access are unaffected.

**Remedy:** keep `defclass` constructors and methods thin: move the logic into a
top-level `defn` (where the mangler is correct) and call it, rather than calling
or `str`-interpolating a `defclass`-body `let` local directly.

## T16 — `tools/reload` refuses when most of the tree changed at once

**Symptom:** `(tools/reload)` reports `:status :refused`, a note reading "N of M
loaded namespaces changed at once, a replaced baseline rather than an edit", and
reloads nothing. `:changed` names the roots it saw; `:would-reload` the closure it
did not rebuild.

**Cause:** a content baseline cannot tell a replaced tree from an edit that
changed most of the tree at once, so a detection-driven reload refuses when at
least half of the loaded session changed **and** that is at least
`wholesale-reload-floor` (50) namespaces. A `cljfmt fix` over many files, a branch
switch, or a run of moved namespaces reaches it. What it measures is the share of
*changed namespaces*, never the dependent closure: a one-file edit to a
foundational namespace has the whole session as its closure and still reloads, so
a large `:would-reload` beside a short `:changed` is not a refusal (that was T9).

**Remedy:** reload the affected namespaces by name (`(tools/reload 'the.ns)`) in
dependency order, or restart the JVM for a fresh baseline. Do not reach for
`require :reload-all`; `RULES.md` `R3` has the full procedure.

**Note (2027-01-01):** `(tools/reload)` now **throws** an `ex-info` whose
`ex-data` is this whole report, so a `:refused` (or a `:errors` reload) cannot be
returned as a map an agent reads past. The refusal itself is unchanged, and so is
the remedy above.

## T17 — a facade var whose name is a child namespace breaks ClojureScript only

**Symptom:** the JVM suite is green, the ClojureScript build compiles with one
`ns-var-clash` warning — "Namespace `omkamra.dsp.ir.lower` clashes with var
`omkamra.dsp.ir/lower`" — and then *every* browser case fails at runtime with
`TypeError: Cannot read properties of undefined (reading
'cljs$core$IFn$_invoke$arity$2')`.

**Cause:** ClojureScript stores a namespace as a property of its parent
(`omkamra.dsp.ir.lower = {}`) and a var as a property of its namespace
(`omkamra.dsp.ir.lower = <the fn>`), so a facade that re-exports `lower` out of
`omkamra.dsp.ir.lower` writes both to the same path and the var overwrites the
namespace object. On the JVM the two live in different maps and nothing is wrong,
which is why only the browser sees it. A re-export is exactly the thing that
collides, because it interns the implementation's *own* name in the facade.

**Remedy:** name the child namespace so that its last segment is not the name of a
facade var (`omkamra.dsp.ir.lowering`, not `omkamra.dsp.ir.lower`). Check the
invariant rather than remembering it — a facade can assert that none of its
public names equals a child namespace's last segment, which fails on the JVM,
where otherwise the first sign is a whole browser suite failing.

## T18 — `js*` splices a local's *source* name, not the name ClojureScript emits

**Symptom:** a class built with `js*` and `~{}` interpolation compiles cleanly and
then throws `ReferenceError: set is not defined` the instant it is constructed,
because the interpolated call in the emitted JavaScript reads
`set-up(this, options)`.

**Cause:** `js*`'s `~{}` interpolation is textual, and what it splices is the
*source* symbol. A local named `set-up` is written into the JavaScript as
`set-up` — two identifiers and a minus sign — while the compiler's own reference
to that local is munged (`set_up`), or uniquified (`process__$1`) when the name
collides with something. Interpolation and emitted binding agree exactly when the
local is already spelled the way JavaScript will see it.

**Remedy:** name the locals the `js*` string names with the identifier the splice
has to be (`setUp`, `runProcess`). When a `js*` form misbehaves, read the emitted
JavaScript, not the source: the splice is invisible to every linter.

## T19 — an AudioWorklet global scope is not a window and not a worker

**Symptom:** a build added with `audioWorklet.addModule` fails to load at all, or
a call inside the scope throws `ReferenceError: performance is not defined`.

**Cause:** an `AudioWorkletGlobalScope` has no `document`, no `importScripts`, no
`performance`, no `requestAnimationFrame`, and no `setTimeout`. `addModule` loads
an *ES module* only, so Shadow's classic-script output — a script-tag loader
against `CLOSURE_BASE_PATH`, with a browser devtools client and console in the
entry list — cannot run there in any form. The scope does have `WebAssembly`,
`fetch`, `console`, `Date`, `atob`, `setInterval`, and
`currentFrame`/`currentTime`/`sampleRate`.

**Remedy:** build the scope's code as an ES module (`:target :esm`, `:runtime
:custom`, `:devtools {:enabled false :console-support false}`) and serve its
output directory as assets, since an `:esm` build has no Shadow `:asset-path` of
its own. Keep measurements needing sub-millisecond resolution on the page side,
around `startRendering()`; a scope's finest clock is `Date.now`. Nothing can be
imported into a scope — publish a generated kernel on the scope's `globalThis`
from a second module, or pass its bytes as a `Uint8Array` in `processorOptions`.

## T20 — a worklet node's port messages lag a fast offline render

**Symptom:** a browser check that renders offline and then reads what the scope
reported sees the *mid-render* state: the last `report` covers half the context,
its counters miss the events of the final blocks, and the node looks as if it had
died — while an identical check with a slow kernel reports everything, and no
`processorerror` ever fires.

**Cause:** `postMessage` delivery from a worklet scope to the page is
asynchronous, while an `OfflineAudioContext` render with a *compiled* kernel is
not: 8192 frames of a JavaScript kernel finish in a few milliseconds, so
`startRendering` resolves before the scope's final messages have been delivered,
and a check that reads its diagnostics in that moment reads one that is still in
flight. The portable interpreter, ~35x slower, hides it completely.

**Remedy:** wait for a message that *proves* the render finished — a report whose
frame count covers the whole context — with a deadline of its own, rather than
reading the last value the handler happens to hold.

## T21 — `run!`'s `:timeout` bounds readiness, not the run

**Relocated:** this is behavior of *the dsp project's* harness
(`omkamra.dsp.harness.browser/run!`) rather than of a tool or platform, so its
canonical entry is [`DSP-T1`](src/omkamra/dsp/TRAPS.md). The number is kept rather
than reused so the citations already written stay resolvable.

## T22 — a differential replay's segmentation is invisible until a value is block-relative

**Relocated:** this is behavior of *the dsp project's* browser testbed and its
replay convention, so its canonical entry is
[`DSP-T2`](src/omkamra/dsp/TRAPS.md), for the same reason as `T21`.

## T23 — ClojureScript's `unchecked-*-int` do not wrap

**Symptom:** the same `.cljc` reference code answers differently in the two
worlds it is compiled into: an integer product of two large-but-legal int32 values
comes back as `4.6e18` in the browser and as `1` on the JVM, or an integer `-1 * 0`
comes back as `-0.0` in the browser and as `0` on the JVM. A case that passes on
one side fails on the other, in a way that looks like a target bug and is not.

**Cause:** on the JVM `unchecked-add-int`, `unchecked-subtract-int` and
`unchecked-multiply-int` are 32-bit wrapping operations. In ClojureScript they are
`(+ x y)` and `(* x y)` with no wrapping at all, so a result keeps whatever width
the JavaScript number has, and JavaScript's `-1 * 0` is a negative zero. Any
`.cljc` arithmetic that relies on the JVM names for its *width* is therefore not
shared behavior, whatever the source looks like.

**Remedy:** wrap explicitly on the ClojureScript side (`(bit-or (+ a b) 0)` for a
sum, `js/Math.imul` for a product — `| 0` on a double product rounds before it
takes the low bits, which is not the wrap). Where the code is an *oracle* both
worlds consult, treat the two worlds as two programs and check them against each
other with an input both see.

## T24 — WebAssembly has no integer `abs`, `neg`, `min` or `max`

**Symptom:** a module fails to assemble with a message that names the instruction
as a token: `parseWat failed: kernel.wat:1:453: error: unexpected token "i32.abs",
expected an expr.` No value error, no trap — the module never exists.

**Cause:** the WebAssembly MVP's integer instruction set has no sign or
order operations: `i32.abs` and `i32.neg` do not exist, and neither do `i32.min`
and `i32.max`. (The float set does have `.abs`/`.neg`/`.min`/`.max`.) A target
that emits one of them emits text no engine accepts, and because the failure is at
assembly time, a code path that no test *compiles* keeps it invisible
indefinitely.

**Remedy:** expand each to `select` between the value and a comparison's other
arm — `abs` as `select (0 - x) x (x < 0)`, which is also the only expansion that
is right at `INT_MIN` — and evaluate the operand once into a scratch local, since
`select` reads it twice. Keep a code path that emits one of these covered by
something that actually assembles it.

## T25 — reloading a protocol's namespace by hand breaks every implementer you did not reload

**Symptom:** `No implementation of method: :create-voice of protocol:
#'omkamra.dsp.synth.pool/Kernel for class:
omkamra.dsp.kernels.jvm$kernel$reify__12345` — from code whose source has not
changed, in a namespace that worked a minute ago. Here it arrives as a run of
errors in the pool/synth tests (`core_deftype.clj:585`) after a session of
`(require … :reload)` on the namespace that *defines* a protocol.

**Cause:** a protocol is a value. Reloading the namespace that defines it creates a
*new* protocol, so every `reify`, `defrecord` and `deftype` compiled against the old
one still implements the old one. `tools/reload` schedules dependents (`T9`, `T11`);
a hand `(require 'the.ns :reload)` does not.

**Remedy:** reload the implementers too, in dependency order — definer first, then
every namespace that reifies or extends it — or reload through
`omkamra.dev.tools/reload`. When the implementers are a kernel per target, restarting
the dev JVM is cheaper than getting the order right, and that the errors vanish with
it is what says the code was never wrong.

## T26 — a reload does not un-define a var whose form is gone

**Symptom:** a `deftest` deleted from a file still runs, and fails, after
`(require 'the.ns :reload)` — reporting a line number that no longer contains it. A
removed or renamed function likewise stays resolvable.

**Cause:** reload evaluates the forms the file has *now*. A var whose form was
deleted is simply not touched, so its previous value stays interned.

**Remedy:** `(ns-unmap 'the.ns 'the-var)` for each removed var, or restart the JVM.
The line number is the tell: a test failing at a line that does not contain it is a
stale var, not a failing test.

## T27 — a failed Shadow build keeps serving the previous bundle

resolved: `omkamra.dev.on-demand-http` now waits for an in-flight compile and
answers HTTP **500** with the compiler error instead of the previous bundle
(**504** on a compile-wait timeout), while `omkamra.dev.frontend/recompile!`
throws on failure and `build-status` reports `:state :failed` with a concise
`:error`, so a failed build can no longer be served unnoticed; raw `shadow/compile`
still keeps the last good bundle, so read its output when calling it directly.

## T28 — a failed page call arrives as an anomaly, not an exception

**Symptom:** a measurement that should have thrown instead reports a *negative*
number: a loop whose every call failed reads as a heap that shrank.

**Cause:** `spel`'s `page/evaluate` returns an anomaly map on failure rather than
throwing (`com.blockether.anomaly.core/category :fault`), and the anomalies this
mattered for were `TypeError`s *inside* a promise: the returned anomaly is a plain
map, so a caller that does not inspect it sees a successful call.

**Remedy:** make the measured call *return* something whose value says the work
happened — the render loop here returns its first output sample — and check it. A
hidden failure then reads as a missing sample rather than as a clean zero.

## T29 — V8 does not allocate what nothing can observe

**Symptom:** a deliberately allocating negative control measures *nothing*: the
first version of the worklet zero-allocation control allocated one typed array per
iteration and read 0.0096 bytes per block against a floor of 12 KB.

**Cause:** escape analysis. The scratch array's only use was a store whose result
nothing read, so V8 removed the allocation — and, in the same shape, a loop whose
output nothing ever reads can be removed entirely, which is why a zero-allocation
check that cannot show its loop ran reports a comfortable zero either way.

**Remedy:** retain what the control allocates in something live (a global array),
and make the measured loop's result observable. Both belong in the control, not in a
comment: a measurement whose subject can be optimised out of existence needs to
prove, every run, that it is measuring something.

## T30 — Shadow's per-file analysis cache is not what the page is served

**Symptom:** after editing a `.cljs` page, the per-file analysis cache
(`.shadow-cljs/builds/<build>/dev/ana/<ns>.cljs.cache.transit.json`) still holds
code you deleted — here 53 `createObjectURL` occurrences in a file that now has none
— and `shadow/compile` answers `Build completed. (262 files, 0 compiled)`.

**Cause:** `0 compiled` means *the build is up to date*, not that your change was
ignored: the on-demand frontend compiles on save, so by the time you call
`shadow/compile` there is nothing left to do. The `ana` file is one namespace's
cached analysis, written by whichever compile last *analyzed* the file, and it is
neither the served output nor proof of what is running. Reading it as staleness
sends you looking for a build problem that is not there — the opposite of `T27`,
which is a build that really did fail.

**Remedy:** ask the thing that is actually served. The page and its module come off
the on-demand HTTP server, so fetch them and look:

```bash
curl -s http://127.0.0.1:8080/omkamra/dsp/harness/testbed        # the HTML
curl -s http://127.0.0.1:8080/omkamra/dsp/harness/testbed/main.js > /tmp/served.js
grep -c "import_module" /tmp/served.js      # the new helper, with its emitted name
```

If a symbol you deleted is absent and one you added is present, the served bundle is
current, whatever the `ana` file says.

**The other half of it:** the served bundle can also be *genuinely* stale after an
edit written by a script rather than an editor. Observed on `:omkamra.xmp`: several
`.cljc` files were rewritten by a script, the page was requested, and the served
`omkamra.xmp.formats.pcm.js` was byte-for-byte the pre-edit output — a `delta-8`
function that was in the source was in neither the served bundle nor the on-disk
one under `.dev/cljs/<build>/cljs-runtime/`. `shadow/compile` answered `0 compiled`,
and the namespace's `ana` cache carried the *old* mtime. `touch`ing the file made
the next build recompile it.

So a stale bundle is not always a stale *reading* of a current bundle. When a symbol
you added is missing, don't conclude the build is current — `touch` the file, build
again, and compare the output's mtime, then fetch and look a second time.

A related trap: a namespace that *was* in the build can fall out of it when the
page stops requiring it, and its old `cljs-runtime/<ns>.js` stays on disk looking
like evidence. `:omkamra.xmp` served a stale `omkamra.xmp.formats.mod.js` for
several phases because nothing required `omkamra.xmp.formats.mod` any more.

**Note (2027-01-01):** the *serving* half no longer hides a failure:
`omkamra.dev.frontend/build-status` reports `:state :failed`, `recompile!` throws,
and the on-demand server answers 500 rather than serving a stale bundle;
`recompile!` also reports `:up-to-date? true` explicitly instead of an ambiguous
`0 compiled`.

The script-written-edit half was re-tested against Shadow 3.7.1 on `:omkamra.xmp`
and does **not** reproduce as a permanent skip while autobuild is on: rewriting a
source file with its mtime restored made the watcher recompile it (`compiled 9`,
with the new marker in the emitted `.js`). What does reproduce is a narrower
*race* — calling `recompile!` immediately after the write, before the watcher
delivers the event, returns `{:state :ok :up-to-date? true :compiled 0}`, and the
change is compiled moments later. No content invalidation was added for that; a
status that looks up-to-date while the served output is stale means the watcher
build was still in flight. Stale `cljs-runtime/*.js` left behind by a namespace
that fell out of the graph *is* still unpruned (PLAN §1b deferred), so
`clean-build!` when that matters.

## T31 — `OfflineAudioContext.suspend` is the only way to reach a worklet mid-render, and it counts seconds

**Symptom:** a check that wants the scope to *answer* something at an exact frame
either throws `InvalidStateError: cannot schedule a suspend at <n> seconds because
it is greater than or equal to the total render duration` when it passes a frame
number, or the message is simply never answered when it is posted after
`startRendering` resolves; either way the page hangs until `DSP-T1`'s run timeout.

**Cause:** `suspend(suspendTime)` takes **seconds** in the same units as
`currentTime`, not frames, so frame `k` is `k / sampleRate`. And an offline
render's message loop stops with the render: once `startRendering` resolves, a
`postMessage` to the node's port is delivered to a scope that will never run its
handler again, so `voice-snapshot`-style requests are unanswerable. `suspend`
pauses the render at that time (before the block whose start is that frame, as
`currentFrame` in the handler shows) while the scope still answers.

**Remedy:** schedule `ctx.suspend(k / sampleRate)` **before** `ctx.startRendering()`,
post the messages in the suspend's `.then`, wait for each reply, then
`ctx.resume()`. Port messages are ordered, so a reply proves the earlier messages
were handled; this is the transport barrier of `DSP-T1` at a chosen frame. The
pattern is `pool-lifecycle-render!` in `harness/testbed.cljs`.

## T32 — a file loaded by hand keeps calling the namespace `tools/reload` replaced

**Symptom:** an edit has no effect through a hand-loaded script — `.dev/**/*.clj`,
a `/tmp` scratch file, a helper defined in the REPL — while calling the same
function directly through a freshly `require`d alias shows the new behaviour. The
stale caller keeps working, and keeps returning the old answer, so it looks like
the fix failed.

**Cause:** `omkamra.dev.tools/reload` **unloads** each changed namespace before
re-requiring it ("each namespace is unloaded first, which clears removed vars"),
so the reloaded namespace's vars are new Var objects. Clojure compiles a
var reference to the Var it resolved at compile time, and a `load-file`d script is
not in the reload's scan scope: the script's compiled code holds the *old* Var and
goes on calling the old function, even though the namespace on the classpath is
current.

**Remedy:** `load-file` the script again after a reload that touched a namespace
it calls. When a script and the REPL disagree about a change, suspect this before
suspecting the code — the REPL's freshly required alias is the one telling the
truth.

**Note (2027-01-01):** `tools/reload` now adds a note to its report when a reload
unloaded and reloaded namespaces while `user` holds definitions or an alias was
repaired, naming this stale-`Var` hazard. It still does not re-evaluate
a hand-loaded caller, so the remedy above stands.

## T33 — a path-limited `git stash push` rewinds the index for those paths

**Symptom:** work that was staged (and only staged — this repository is often
staged ahead of a commit) is suddenly *unstaged*: `git status --short` shows
` M path` where it showed `M  path`, `git show :path` returns the old committed
file, and a `git commit` would silently leave the newest work behind. Nothing in
the stash/pop output says the index was touched.

**Cause:** `git stash push -- <pathspec>` saves the working-tree changes, then
*resets both the working tree and the index* for those paths to `HEAD`. `git
stash pop` restores the working tree only — it applies the stash as a change, not
as a stage — so the staged content is gone even though the files look right.

**Remedy:** if the stage matters, do not stage-experiment through stash; copy the
file out (`cp path /tmp/`) and restore it, or use `git stash push --keep-index`
(which leaves the index alone) / `git stash pop --index` (which restores it).
After the fact, `git add <paths>` restores the state, but only if the working
tree still holds the content — the stash's own copy is the last resort.
