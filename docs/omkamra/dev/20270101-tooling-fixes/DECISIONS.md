# Decisions

This file records the design decisions that shape the implementation of
milestones in [`PLAN.md`](PLAN.md).

It is deliberately separate from [`PHASES.md`](PHASES.md) (ordered work) and
[`DIARY.md`](DIARY.md) (append-only progress log):

- A **phase** is finished and then never changes.
- A **decision** stays in force and is referenced by several phases until it is
  explicitly superseded.
- [`DIARY.md`](DIARY.md) records *that* a decision was resolved, not the
  decision itself.

Decisions are never deleted. When a decision changes, mark the old one
`superseded by Dn` and add a new decision entry.

## D1 — Shadow lifecycle state is process-global, and the worker output is tapped at watch time

**Status:** in force.

`omkamra.dev.frontend.shadow` keeps Shadow's lifecycle state in one process-global
`defonce` container (lifecycle lock, ownership, `shadow-cljs.edn` digest, watched
workers, `:taps`, per-build `:builds`) rather than in the Integrant component map.
Shadow's runtime and build registry are JVM singletons and `tools/reload` removes
and reloads namespaces, so per-component state would be orphaned by a reload.

Build lifecycle is observed by tapping the worker's `output-mult` through
`shadow/watch`'s `:log-chan`, folded into per-build status by a single writer
(`handle-build-message!`), so autobuilds and `recompile!` are tracked identically.
The watch is started with `:sync false`: the default makes `shadow/watch` block
until the first compile finishes, and watch registration runs under the lifecycle
lock, so holding the lock across a compile deadlocks every other operation.

## D2 — Playwright's shutdown hook is guarded by a JVM-global marker, not `defonce`

**Status:** in force.

`omkamra.dev.playwright` registers one JVM shutdown hook, guarded by a `System`
property marker. A `defonce` guard is not enough: `tools/reload` unloads a
namespace before loading it, so the `defonce` init runs again on every reload and
`restore-keeps!` discards only the new value, not the hook that init registered.

## D3 — On-demand HTTP failures are informative, and fatal errors are rethrown

**Status:** in force.

Dispatch wraps `Throwable` and returns a bounded, defensive plain-text HTTP 500
(URI, class, location, root cause, bounded `ex-data`, bounded stack). JVM-fatal
`OutOfMemoryError` and `ThreadDeath` are rethrown instead. `resolve-handler` still
throws when called directly.

## D4 — `tools/reload` throws on `:refused` / `:errors` and skips dependents of a failure

**Status:** in force.

A reload that fails or refuses throws `ex-info` with the full report as `ex-data`,
so it cannot be read past; `:reloaded` and `:unchanged` return the report normally.
A namespace whose dependency failed is left loaded and reported under `:skipped`
with the root failures in `:blocked-by`, instead of being unloaded into a cascade.

## D5 — Stale build-output pruning (PLAN §1b) is deferred

**Status:** deferred to a follow-up.

Not implemented here. A safe keep-set must come from Shadow's emitted-output
metadata (a build `:flush` hook); it cannot be derived from `manifest.edn`
`:sources` without munging guesses, and Shadow also emits runtime files that are
not sources (e.g. `shadow.module.<module>.append.js`). A wrong guess deletes
active output, so the fix waits for a follow-up rather than shipping a heuristic.
`TRAPS.md` `T30` records the effect.

## D6 — Script-written-edit content invalidation (PLAN §1a / `T30`) is not implemented

**Status:** outcome recorded; no code change.

Re-tested against Shadow 3.7.1 on `:omkamra.xmp`: a content-only rewrite (mtime
restored) is recompiled by the watcher while autobuild is on, so the permanent
skip did not reproduce. What remains is a race when `recompile!` runs before the
watcher delivers the event: it returns `:up-to-date? true` for a change compiled
moments later. No invalidation was added; see `TRAPS.md` `T30`.
