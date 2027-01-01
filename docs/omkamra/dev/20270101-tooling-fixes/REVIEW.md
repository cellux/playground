# Review — `20270101-tooling-fixes`

Static review of the staged implementation (18 files, +2042/−199) against
[`PLAN.md`](PLAN.md), [`PHASES.md`](PHASES.md), [`DECISIONS.md`](DECISIONS.md),
and [`DIARY.md`](DIARY.md).

> **Verification scope:** This review inspected the full staged diff and source
> files. It could not connect to `.nrepl-port` and did not have `clj-kondo` or
> `cljfmt` on `PATH`, so tests and linters were **not** re-run here.

---

## Findings to Fix

### 1. Unclosed `core.async` tap channels (go-loop leak)
- **Where:**
  - `src/omkamra/dev/frontend/shadow.clj:259-265` (`stop-tracked-watchers!`)
  - `src/omkamra/dev/frontend/shadow.clj:671-675` (`clean-build!`)
- **Problem:** Both functions clear/dissoc entries from `(:taps @runtime)`
  without calling `(async/close! channel)`. The corresponding
  `start-lifecycle-tap!` `go-loop` parks indefinitely on `(async/<! channel)`
  after every `clean-build!` or `restart-shadow!`.
- **Fix:** Capture the tap channel(s) and call `(async/close! ch)` in both
  `stop-tracked-watchers!` and `clean-build!` (and also consider closing the
  channel if `ensure-watch!` fails after creating it).
- **Test:** Verify closing/cleaning closes the channel (or verify the `go-loop`
  terminates).

### 2. `recompile!` hangs for 60s on externally-started watchers
- **Where:** `src/omkamra/dev/frontend/shadow.clj:470-486` (`recompile!`)
- **Problem:** `recompile!` checks `(worker-running? build-id)` and then calls
  `(await-epoch! build-id before default-compile-timeout-ms)`. If a build's
  watcher was started *outside* `ensure-watch!` (so `worker-running?` is `true`
  but no tap is registered in `(:taps @runtime)`), `:epoch` never increments and
  `recompile!` blocks for the full 60-second timeout even after
  `shadow/watch-compile!` has finished.
- **Fix:** Before calling `shadow/watch-compile!`, ensure a lifecycle tap is
  attached to the running worker (under `:lifecycle-lock`, reusing the attach
  path in `ensure-watch!`). Also guard against `:epoch` not advancing if a
  compile produces no tap message (or verify live that Shadow 3.7.1 always emits
  `:build-complete`/`:build-failure` on `watch-compile!`).
- **Test:** Unit test `recompile!` with a watcher that has no tap yet, proving
  it attaches a tap instead of stalling.

### 3. Missing `(check-config!)` on `browser-build` and `worker-running?`
- **Where:**
  - `src/omkamra/dev/frontend/shadow.clj:138-153` (`browser-build`)
  - `src/omkamra/dev/frontend/shadow.clj:313-320` (`worker-running?`)
- **Problem:** `PLAN.md` §1d explicitly lists both `browser-build` and
  `worker-running?` among the Shadow operations that call `(check-config!)`.
  Currently neither does, so calling `frontend.shadow/browser-build` or
  `frontend/worker-running?` directly after editing `shadow-cljs.edn` misses the
  change and reads stale state.
- **Fix:** Call `(check-config!)` in `browser-build` and `worker-running?`
  (checking for no unintended recursion — `clean-build!` already holds the
  reentrant `:lifecycle-lock` and called `(check-config!)` at entry; make sure
  an internal `worker-running?*` helper or existing digest short-circuit keeps
  it cheap and clean).
- **Test:** Verify `browser-build` and `worker-running?` invoke `check-config!`.

### 4. Tautological assertion in `frontend_test.clj`
- **Where:** `src/omkamra/dev/frontend_test.clj:206`
  ```clojure
  (is (nil? (get-in response [:headers :body])) "never a stale 200 body")
  ```
- **Problem:** `(:headers response)` uses string keys (`"content-type"`,
  `"cache-control"`) and never contains `:body`, so `(get-in response [:headers
  :body])` is *always* `nil` — even on a stale 200 response. This fails `R5`.
- **Fix:** Replace with a real assertion against the response itself (e.g.
  checking `(:status response)` is `500`, `(:body response)` does not contain
  stale JS, and confirming `shadow/asset-file` is never called).

### 5. Missing unit tests required by `PLAN.md` acceptance criteria
- **`src/omkamra/dev/frontend_test.clj`:**
  - **1d:** `start!` throwing after `stop!` resets `:shadow-started?` to
    `false`, `:shadow-owned?` to `false`, clears `:workers`/`:taps`/`:builds`,
    leaves `:config-digest` un-advanced (`nil`), and allows retry on the next
    call.
  - **1d:** Concurrent callers observing a changed `shadow-cljs.edn` restart
    Shadow **once** (double-checked digest under `:lifecycle-lock`).
  - **1c:** Path traversal (`..`) and symlink escaping `.dev/` or
    `.shadow-cljs/builds/` are rejected by `clean-build!`.
- **`src/omkamra/dev/tools_test.clj`:**
  - **2a:** Transitive skipping (`A -> B -> D`, where `A` fails and both `B` and
    `D` remain loaded in `all-ns`/`*loaded-libs*` with `:blocked-by [A]`).
    Current `a-failed-dependency-skips-its-dependents` only covers 1 hop
    (`fixture.base -> fixture.dep`).
  - **2a:** Multi-namespace file containing both a reloaded namespace and a
    skipped namespace does **not** advance its digest in `new-known`.

---

## Plan Deviations & Process Items to Resolve

### 6. `PLAN.md` §1b (stale-output pruning) not implemented
- **Where:** `DIARY.md` P4 entry & `HANDOFF`; `TRAPS.md` `T30`.
- **Status:** Deliberately skipped during P4 because a safe keep-set needs
  Shadow's emitted-output metadata (a `:flush` build hook).
- **Action:** Either implement §1b now (Shadow `:flush` hook + runtime
  shared/nested `:output-dir` overlap guard + `.js.map`/`manifest.edn`
  preservation + empty subdirectory cleanup + unit & live tests for `:browser`
  and `:esm` builds), or get explicit user sign-off to defer §1b to a follow-up
  plan and record the decision in `DECISIONS.md`.

### 7. `PLAN.md` §1a script-written edit check (`T30`) not investigated
- **Where:** `DIARY.md` P4 entry; `TRAPS.md` `T30`.
- **Status:** `T30`'s note states content invalidation was not implemented, and
  `DIARY.md` does not record a reproduction check against Shadow 3.7.1 with an
  unchanged/sub-second mtime.
- **Action:** Run the live reproduction check against Shadow 3.7.1 (rewrite a
  watched source file with identical/backdated mtime, call `recompile!`, verify
  whether Shadow recompiles it). If it reproduces, implement the minimal
  content-based invalidation; if it does not reproduce on Shadow 3.7.1, record
  that evidence in `DIARY.md` and `TRAPS.md`.

### 8. `TRAPS.md` `resolved: HOW` rule
- **User requirement:** Replace the body of any trap entry in `TRAPS.md` that is
  no longer relevant with a single `resolved: HOW` sentence (keeping the
  heading/number intact).
- **Current state:** All 5 traps (`T6`, `T16`, `T27`, `T30`, `T32`) received
  appended `**Note (2027-01-01):**` paragraphs.
- **Assessment:**
  - `T6`, `T16`, `T30`, `T32` are still active/partial (accurate to keep as
    notes — though re-check `T30` after items 6 & 7).
  - **`T27`** ("a failed Shadow build keeps serving the previous bundle") is now
    resolved for `omkamra.dev.on-demand-http` (`page-response` and
    `asset-response` return HTTP 500 instead of stale output; `recompile!`
    throws). Confirm whether to replace `T27`'s body with a single
    `resolved: ...` sentence or keep the caveat only if raw `shadow/compile`
    outside `on-demand-http` still warrants it.

### 9. `DECISIONS.md` is empty
- **Where:** `docs/omkamra/dev/20270101-tooling-fixes/DECISIONS.md`
- **Action:** Record the durable design decisions actually made during
  implementation (e.g., tapping Shadow worker `:log-chan` with `:sync false`,
  using a JVM system property marker instead of `defonce` for the Playwright
  shutdown hook so `tools/reload` never registers duplicates, and the outcome of
  §1b / script-edit investigation).

---

## Verified Clean (No Changes Requested)

- **P1 (`src/omkamra/dev/on_demand_http/core.clj`, `on_demand_http_test.clj`):**
  Bounded, defensive plain-text HTTP 500 formatting, `CompilerException`
  location + root cause, `OutOfMemoryError`/`ThreadDeath` rethrown,
  `resolve-handler` still throws directly.
- **P2 (`src/omkamra/dev/playwright.clj`, `playwright_test.clj`):**
  `active-sessions` keyed by `(:playwright session)`, non-throwing `close!`,
  shared `close-session-with-errors`, `close-all!` snapshot-and-clear with
  `:errors`, startup exception cleanup, JVM-global marker for single shutdown
  hook across reloads, and guarded live smoke test using
  `ProcessHandle.current().descendants()`.
- **P3 (`src/omkamra/dev/tools.clj`, `tools/reload.clj`, `tools_test.clj`):**
  Root-failure `:blocked-by` propagation, `skipped-names` guarded before
  `reloaded-names` in `new-known`, `user-has-interns?` seam without mutating
  `user`, `ex-info` thrown *after* baseline advancement and alias repairs,
  `:once` fixture snapshots/restores atoms instead of calling
  `(tools/reload {})`, `forget!` clears `*loaded-libs*`.
- **P4 (`src/omkamra/dev/deploy/build.clj`, `frontend.clj`, `shadow.clj`):**
  Shared `with-shadow-lifecycle-lock`, pre-validation of `shadow-cljs.edn`
  before `stop!`, `:shadow-owned? false` throws without stopping external
  server, `:sync false` avoids holding `:lifecycle-lock` during first compile,
  `asset-response` checks `:timeout`/`:failed` before `asset-file`.

---

## After Fixing

1. Re-run `frontend-test`, `on-demand-http-test`, `tools-test`,
   `playwright-test`, and `deploy-test` in the dev JVM (restarting once if
   `tools.clj` / `tools/reload.clj` change).
2. Run `clj-kondo --lint src/omkamra/dev` and `cljfmt check src/omkamra/dev`.
3. Append a follow-up entry to `DIARY.md` documenting each fix, `R5` probe, and
   verification result.
