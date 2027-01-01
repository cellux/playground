# Working rules

Repository-wide instructions for how to work here.

- A **rule** says what to do and can be followed deliberately. Rules live here
  as `R1`, `R2`, ….
- A **trap** records non-obvious behavior that happens regardless of intent.
  Traps live in [`TRAPS.md`](TRAPS.md) as `T1`, `T2`, ….
- A property of what a project builds belongs in that project's
  plan. Project plans can be found at
  `docs/PROJECT-NAMESPACE/YYYYMMDD-slug/PLAN.md` files, for example
  `docs/omkamra/dsp/20261023-mvp/PLAN.md`.
- A durable design choice belongs in that project's decisions. Project
  decisions can be found at
  `docs/PROJECT-NAMESPACE/YYYYMMDD-slug/DECISIONS.md` files, for
  example `docs/omkamra/dsp/20261023-mvp/DECISIONS.md`.

Once established, rules are appended and never renumbered, so citations remain
stable. If a rule stops applying, mark it superseded and append the reason rather
than deleting or reusing its number.

## R1 — Use the running development JVM

Run Clojure tests, experiments, analysis, corpus generation, measurements, and
in-process Shadow compilation through the existing dev nREPL. Starting a fresh
JVM per command repeats classpath and compilation work and cannot see the
session's state.

Linting and formatting are exceptions: use `clj-kondo` and `cljfmt` directly;
they do not need the JVM.

## R2 — Do not spawn a subprocess JVM for work the dev JVM can do

Keep scratch analysis in the dev nREPL, usually in a scratch namespace. Compile
Shadow builds in process with `shadow.cljs.devtools.api/compile` or
`omkamra.dev.frontend/recompile!`; do not invoke the Shadow CLI from a running
dev session.

Running *compiled ClojureScript* in Node or a browser is legitimate: that is the
other runtime being tested, not duplicated Clojure work.

## R3 — Reload with `omkamra.dev.tools/reload`

Do not use `require :reload`, `:reload-all`, or clj-reload directly. Plain
`:reload` leaves dependents stale; `:reload-all` can reload infrastructure such
as `clojure.core.async` and break the running Shadow server.

```clojure
(require '[omkamra.dev.tools :as tools])
(tools/reload)          ; detect changed content and reload dependents
(tools/reload 'my.ns)   ; force one loaded namespace and its dependents
```

Detection is based on file content, not modification time. A named reload skips
detection for the named roots. A helper compiled before a reload still calls the
old Var, so re-evaluate REPL helpers afterward.

A bulk rewrite, checkout, or corrupted baseline can produce `:status :refused`,
because detection cannot tell a replaced baseline from an edit that changed most
of the tree at once. Restart the development JVM for a fresh baseline. There is
deliberately no option to reload everything: once the baseline no longer
describes the tree, a wholesale unload/reload would be a guess and could stop
half-complete.

`reload` **throws** `ex-info` for a `:refused` or `:errors` reload, with the full
report as `ex-data`, so a failure cannot be read past — do not wrap it in
try/catch just to keep going. A namespace whose dependency failed is not unloaded
and re-broken: it is left loaded and reported under `:skipped` (with the root
failure to fix in `:blocked-by`), and fixing that root recovers it on the next
reload. `:reloaded` and `:unchanged` return the report map normally.

The refusal keys on how much of the tree **changed** at once, never on how many
namespaces depend on what changed, so a one-file edit to a widely used namespace
still reloads its dependents normally.

## R4 — Lint and format the paths you changed

For agents, use the `clj_kondo` and `cljfmt` tools. For humans, use the
corresponding `clj-kondo --lint …` and `cljfmt check …` commands. Scope them to
the source you touched; for the DSP compiler, use `src/omkamra/dsp` and
`src/omkamra/dsp.clj`.

If clj-kondo reports surprising findings after rapid edits, rerun with
`--cache false` before treating them as real.

## R5 — Prove that a new or changed check can fail

When adding or changing a *check*, temporarily violate the condition it guards
and observe the check fail, then restore the implementation. This is not a rule
to perturb every ordinary fix. It applies where the value of the work is the
check itself: a check that cannot fail looks exactly like one that passes.

## R6 — Restart after changing process-start configuration

Restart the development JVM after changing:

- `data_readers.cljc`, because data readers are loaded once per process;
- dependency versions, because the running classpath is already fixed.

`shadow-cljs.edn` is an exception: the embedded Shadow server records the
file's content digest and restarts itself when it changes, so a build added or
removed there is visible without a JVM restart. If the Shadow server was not
started by this component (`:shadow-owned? false`), the frontend refuses to kill
it and throws instead; restart that server yourself.

## R7 — Clear Shadow's cache after a dependency bump

After changing a dependency used by ClojureScript, remove `.shadow-cljs` before
rebuilding. Shadow's per-namespace cache is not invalidated reliably by a
dependency version change, so an apparently successful build can still run old
dependency code.

For one build's cache and output without touching the rest of `.shadow-cljs` or
restarting the JVM, use `omkamra.dev.frontend/clean-build!`: it stops that
build's watcher, deletes its `.shadow-cljs/builds/<build-id>/` and `.dev/`
output, and does not rebuild. A dependency version still needs the full
`.shadow-cljs` wipe and a JVM restart (`R6`), because it changes the classpath.

## R8 — Verify ClojureScript changes in the target runtime

`tools/reload` affects JVM namespaces only. Shadow rebuilds ClojureScript when a
page or generated asset is requested. Verify a ClojureScript change with the
relevant browser or Node check; a JVM reload is not evidence that the
ClojureScript changed.

## R9 — Restart when symptoms point to session state

A JVM restart is not a routine completion step. Use it when evidence points to
the session rather than the source: a Var is unexpectedly unbound, a namespace
works only because it was previously loaded, a stale stub survives a reload, or
the reload baseline no longer describes the tree.

Restart and reproduce before spending time on a subtle code diagnosis.
