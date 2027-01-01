# Diary

Append-only log of completed work for [`PLAN.md`](PLAN.md).

- Every entry must include a timestamp.
- Earlier entries must never be edited.
- Pending work is tracked in a single `HANDOFF` section at the end of the file,
  updated before every context flush so the agent can pick up where it left
  off.

## 2027-01-01T16:34:39Z — P1 `omkamra.dev.on-demand-http`

Implemented informative HTTP 500s (PLAN §3) in
`src/omkamra/dev/on_demand_http/core.clj`:

- dispatch in `handler` is wrapped in `try`/`catch Throwable`;
- fatal JVM `Error`s (`OutOfMemoryError`, `ThreadDeath`) are rethrown;
- every other failure becomes a bounded, defensive plain-text `500` naming the
  URI, outer class/message/location (`ex-data` or `CompilerException` fields),
  root cause when different, bounded `ex-data`, and up to 12 stack frames;
- `resolve-handler` keeps throwing when called directly.

Tests added to `src/omkamra/dev/on_demand_http_test.clj` (throwing handler,
`StackOverflowError`, `CompilerException` with location + root cause, failing
resolution, fatal rethrow, `resolve-handler` still throwing). `R5`: disabling the
dispatch catch produced 4 errors; restored. `clj-kondo` and `cljfmt` clean.

## 2027-01-01T16:34:39Z — P2 `omkamra.dev.playwright`

Implemented session tracking and `close-all!` (PLAN §4) in
`src/omkamra/dev/playwright.clj`:

- process-global `active-sessions` keyed by `(:playwright session)`;
- `launch!` registers only successful sessions, wraps `navigate`/`wait-for` in
  `try`/`catch Throwable` (in addition to `anomaly?`) and cleans up + rethrows on
  startup failure;
- non-throwing `close!`, a shared `close-session-with-errors`, and `close-all!`
  that snapshots/clears the registry, closes every session, and collects errors;
- one JVM shutdown hook, guarded by a JVM-global marker rather than `defonce`
  (because `tools/reload` re-runs `defonce` inits; see the code comment).

Tests added to `src/omkamra/dev/playwright_test.clj`, including a live launch →
`close-all!` descendant-process check. `R5`: forcing the hook guard to always
register failed `shutdown-hook-registers-once`; restored. `clj-kondo` and
`cljfmt` clean.

## 2027-01-01T16:34:39Z — P3 `omkamra.dev.tools` / `reload`

Implemented reload robustness (PLAN §2):

- **2a** `run-reload!` now skips a namespace whose dependency failed or was
  already skipped, reports it under `:skipped` as
  `{:namespace N :blocked-by [root-failed ...]}` (transitive), leaves it loaded,
  and does not advance its baseline.
- **2b** `user-has-interns?` seam; a reload that reloaded namespaces and either
  left `user` definitions or repaired aliases adds the stale-`Var` reminder.
- **2c** `:refused` and `:errors` now throw `ex-info` with the full report as
  `ex-data`; `:reloaded`/`:unchanged` still return maps.
- **2d** `tools_test.clj`'s `:once` fixture snapshots/restores `state`,
  `session-namespaces`, and `alias-registry`; `forget!` also clears
  `*loaded-libs*`.

Tests updated/added in `src/omkamra/dev/tools_test.clj` (23 tests, 126
assertions). `R5`: disabling the skip guard, the throwing contract, and the
stale-`Var` note produced 18 failures + 4 errors; restored. Dev JVM restarted
once so the deferred reloader loaded. `clj-kondo` and `cljfmt` clean.

## 2027-01-01T16:45:04Z — P4 `omkamra.dev.frontend`

Implemented the shared runtime state, compilation guarantees, fail-fast HTTP,
`clean-build!`, and `shadow-cljs.edn` auto-restart (PLAN §1.0, §1a, §1c, §1d,
§1e) in `src/omkamra/dev/frontend/shadow.clj`, `frontend.clj`, and
`deploy/build.clj`:

- a process-global `defonce` container (surviving `tools/reload`) holds the
  lifecycle lock, ownership, `shadow-cljs.edn` digest, watched workers, output
  taps, and per-build status;
- `ensure-watch!` taps the worker's output at watch time (via `:log-chan`) and
  folds `:build-start` / `:build-complete` / `:build-failure` into status, so
  autobuilds and `recompile!` share one writer; `:sync false` keeps the lock off
  the (slow) first compile;
- `build-status` (compact, serializable), `recompile!` (throws on unwatched and
  on failure), `page-response`/`asset-response` wait for a settled compile
  (504 on timeout) and answer 500 before looking for a file on a failed build;
- `clean-build!` stops the watcher and deletes the validated cache and `.dev/`
  output, resetting status;
- the digest change restarts an **owned** Shadow server (pre-validating the
  config first), refuses to kill an external one, and `deploy/build.clj` now
  shares the lifecycle lock (`with-shadow-lifecycle-lock`) instead of its own.

`R5`: violating failure state, the asset 500 branch, and the external-server
refusal produced 3 failures + 3 errors; restored. Live (dev JVM, `:omkamra.xmp`):
fail-fast build error -> `recompile!` throws, `build-status :failed`, page + asset
HTTP 500 with the compiler error; restore -> `:ok`/`:up-to-date? true`, 200;
`clean-build!` deletes cache + output, resets to `:not-started`, leaves siblings,
and a later request rebuilds from scratch; adding and removing a build in
`shadow-cljs.edn` triggers exactly one server restart and updates
`list-builds`/`configured-build-ids`. `deploy-test` (real release builds, 195
assertions) exercises the shared lock.

**Deviation:** PLAN §1b (stale-output pruning) is **not implemented**. Deriving a
safe keep-set needs Shadow's emitted-output metadata (a flush hook), and the
plan's own guidance warns against guessing it from `manifest.edn :sources`; a
wrong guess deletes active output. Recorded in `TRAPS.md` T30 instead.

## 2027-01-01T16:45:04Z — P5 docs and verification

Updated `src/omkamra/dev/AGENTS.md` (frontend `build-status`/`clean-build!`/auto-
restart, `tools/reload` throwing contract and `:skipped`, on-demand 500s,
`playwright/close-all!`), `RULES.md` `R3` (throwing, `:skipped`), `R6`
(`shadow-cljs.edn` auto-restart; `data_readers.cljc` and deps still need a
restart), and `R7` (`clean-build!`), and appended dated notes to `TRAPS.md` T6,
T16, T27, T30, T32 (none fully resolved).

Final verification on a clean-restarted dev JVM: `frontend-test` 22/73,
`on-demand-http-test` 9/21, `tools-test` 23/126, `cached-refs-test`,
`systems-test` (together 75/300), `deploy-test` 37/195, `playwright-test` 11/33
(live browser) — 0 failures, 0 errors. Over-the-wire P1 check with two temporary
handler namespaces: a throwing handler and a compile-error namespace both
returned `500 text/plain; charset=utf-8` with the URI, class, location, and root
cause; a missing route still returned 404; temp files and namespaces removed.
`clj-kondo --lint src/omkamra/dev` clean; `cljfmt check src/omkamra/dev` clean.

## 2027-01-01T16:54:59Z — review fixes (`REVIEW.md`)

Addressed the static review findings:

1. Tap channels are closed in `stop-tracked-watchers!` and `clean-build!`, and on
   a failed `attach-tap!`, so a channel created for a watch that then failed no
   longer parks a `go-loop`.
2. Tap attachment is extracted as `attach-tap!`/`ensure-tap!`; `recompile!`
   attaches a tap to an externally-started watcher instead of stalling until the
   60 s timeout. `R5`: removing the `ensure-tap!` call failed
   `recompile!-attaches-a-tap-to-an-untapped-watcher`; restored.
3. `browser-build` and the public `worker-running?` call `check-config!`; internal
   callers use a private `worker-running?*` so repeated digest work and recursion
   stay clean. Tests assert both read paths check the config.
4. Replaced the tautological `frontend_test` assertion with an `asset-file` redef
   that throws if consulted for a failed build.
5. Added the missing tests: `start!` failure after `stop!` resets state; a
   concurrent digest change restarts once (8 threads, `alter-var-root`);
   path-traversal and symlink-escape rejection in `clean-build!`; transitive
   `:skipped` (`A -> B -> D`); and a direct `advance-baseline?` guard test (the
   guard was extracted from `new-known`). `R5`: deleting the skipped-names
   clause failed the guard test; restored.
6. PLAN §1b pruning: deferred, recorded as `DECISIONS.md` D5 (needs a Shadow
   `:flush` hook; the keep-set includes non-source runtime files such as
   `shadow.module.*.append.js`, so guessing can delete active output).
7. PLAN §1a script-edit check: re-tested on Shadow 3.7.1 (`:omkamra.xmp`). A
   content-only rewrite with the mtime restored is recompiled by the watcher while
   autobuild is on (`compiled 9`, new marker in the emitted `.js`), so the
   permanent skip did **not** reproduce. What reproduces is a race: `recompile!`
   run before the watcher delivers the event returns `{:state :ok :up-to-date?
   true :compiled 0}`, and the change compiles moments later. No invalidation was
   added; recorded as `DECISIONS.md` D6 and corrected in the `TRAPS.md` `T30` note.
8. `TRAPS.md` `T27` is now a single `resolved:` sentence.
9. `DECISIONS.md` records D1–D6 (process-global Shadow state + worker tap;
   Playwright's JVM-global hook marker; informational on-demand 500s;
   `tools/reload` throwing and `:skipped`; §1b deferral; §1a outcome).

Verified on a clean-restarted dev JVM: `frontend-test` 28/96, `tools-test`
25/137, `on-demand-http-test` 9/21, `cached-refs-test`, `systems-test` (83/334
with frontend+tools), `deploy-test` 37/195, `playwright-test` 11/33 (live
browser) — 0 failures, 0 errors. `clj-kondo --lint src/omkamra/dev` and
`cljfmt check src/omkamra/dev` clean.

## 2027-01-01T16:54:59Z — HANDOFF

P1–P5 and the `REVIEW.md` findings are done and verified. Two items are
deliberately deferred, both recorded in `DECISIONS.md`: §1b stale-output pruning
(D5; needs a Shadow `:flush` hook and the output-dir overlap guard) and §1a
content invalidation (D6; the permanent skip did not reproduce on Shadow 3.7.1,
only a narrower watcher race). No other workstream is outstanding.
