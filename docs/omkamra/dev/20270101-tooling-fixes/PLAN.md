# `omkamra.dev` Tooling Fixes — Implementation Plan

## Goal

Fix recurring, verified defects and UX gaps in `omkamra.dev` surfaced across the `omkamra.dsp` and `omkamra.xmp` implementation diaries (`docs/omkamra/dsp/*/DIARY.md` and `docs/omkamra/xmp/20261230-initial-implementation/DIARY.md`), so future agentic sessions get rock-solid guarantees about compilation state, reloading, HTTP error reporting, and browser cleanup without wasting time on tooling failures.

Every item below follows a **reproduce/verify first** rule: confirm the exact behavior against the current codebase and running dev JVM (and Shadow-CLJS 3.7.1) before implementing a fix. If an issue cannot be reproduced as described, record the evidence and narrow or skip the fix accordingly.

## Scope Summary

### In Scope
1. **`omkamra.dev.frontend` / `omkamra.dev.frontend.shadow`** (plus lock coordination with `omkamra.dev.deploy.build`) — process-global runtime state, compilation-state guarantees hooked into Shadow's autobuild lifecycle, stale output pruning, per-build artifact deletion, and automatic Shadow server restart on `shadow-cljs.edn` change.
2. **`omkamra.dev.tools` / `omkamra.dev.tools.reload`** — stop cascading unloads when a namespace fails to load, add stale-`Var` reminder when `user` has interned definitions or aliases were repaired, throw `ex-info` on `:refused` and `:errors`, and isolate `tools_test.clj` (fixture and `forget!`).
3. **`omkamra.dev.on-demand-http`** — return informative plain-text HTTP 500 responses instead of empty bodies when handlers or resolution throw (while rethrowing fatal JVM `Error`s).
4. **`omkamra.dev.playwright`** — track active sessions by stable ID, expose `close-all!`, and register a one-time JVM shutdown hook.
5. **Docs & Tests** — deterministic unit tests plus isolated live verification for each fix (following `R5`: prove new checks fail when the guarded condition is violated) and targeted updates to `src/omkamra/dev/AGENTS.md`, `RULES.md` (`R3`, `R6`, `R7`), and `TRAPS.md` (`T6`, `T16`, `T27`, `T30`, `T32`).

### Explicitly Out of Scope
- `check-compile` helper for unreferenced `.cljc` namespaces (rely on project entrypoints requiring their namespaces).
- Gating `asset-response` against `manifest.edn` (we prune stale outputs on disk instead).
- Enabling or capturing `*warn-on-reflection*` inside `omkamra.dev.tools/reload`.
- Switching `tools/reload` from `remove-ns` to in-place reloading.
- Refactoring `omkamra.dev.tools.reload` from global atoms to instance-based state.
- Tuning `wholesale-reload-floor` (50) or `wholesale-reload-share` (1/2) (only fix an actual baseline/detection bug if reproduced).
- Any changes to `omkamra.dsp`'s browser harness (`DSP-T5`, `DSP-T6` headless-shell audio service hang, allocation meters).
- `DynamicClassLoader/classCache` soft retention from reload churn.
- Generated-class dispatch mismatch after reloading compiler/backend together (`R9`).
- `tools/reload` self-reloading (`:deferred` stays a non-throwing report field/note).
- `clj-kondo` stale cache (`T14`), `omkamra.xmp` `/tmp` native probe rebuilds, and CLJS/Squint/WABT/JIT platform quirks.
- HTTP endpoints for `clean-build!` or `close-all!` (these are Clojure API functions invoked via `clojure_eval`).

---

## Workstreams

### 1. `omkamra.dev.frontend` (`src/omkamra/dev/frontend.clj`, `src/omkamra/dev/frontend/shadow.clj`, `src/omkamra/dev/deploy/build.clj`)

#### 1.0 Shared runtime state & lock coordination
- **Current gap:** Today `:lock`, `:shadow-owned?`, `:shadow-started?`, and `:workers` live inside the Integrant component map returned by `(ig/init-key :omkamra.dev.frontend/compiler ...)` and are passed only to `asset-response` and `page-response`. Parameterless public functions (`list-builds`, `asset-builds`, `worker-running?`, `recompile!`, plus the new `build-status` and `clean-build!`) do not receive `compiler`. In addition, `omkamra.dev.deploy.build` maintains its own `defonce release-lock` around `shadow/with-runtime` / `shadow/release*` / `shadow/get-build-config`, and `omkamra.dev.deploy.config/load-target` calls `shadow/list-builds` and `shadow/configured-build-ids` even when `:on-demand-http` is stopped.
- **Required design:**
  - Move the Shadow lifecycle state into a process-global `defonce` container in `omkamra.dev.frontend.shadow` (matching Shadow's JVM-singleton runtime and surviving `tools/reload`), holding:
    - `:lifecycle-lock` (coordinates Shadow server start/stop/restart, `clean-build!`, and `deploy.build` releases so no auto-restart or clean can tear down Shadow mid-release);
    - `:shadow-owned?`, `:shadow-started?`, `:config-digest` (SHA-256 of `shadow-cljs.edn` recorded at server start);
    - `:workers` (set of watched build ids) and `:builds` (per-build map with `:lock`, `:state`, `:compiled`, `:warnings`, `:error`, `:pruned`, `:timestamp`, and active-compile synchronization).
  - Have `ig/init-key :omkamra.dev.frontend/compiler` return a handle referencing this shared state (keeping the Integrant contract intact), and have `ig/halt-key!` stop tracked watchers and (when `:shadow-owned?` is `true`) stop Shadow cleanly under `:lifecycle-lock`.
  - Expose/share the lifecycle lock (or a small helper like `with-shadow-lifecycle-lock`) used by `omkamra.dev.deploy.build` so releases and dev-server restarts/cleans serialize cleanly.
  - Operations work cleanly whether `:on-demand-http` is running or stopped: read-only config queries (`list-builds`, `asset-builds`, `configured-build-ids`) still work when Shadow is stopped, `worker-running?` returns `false`, and `build-status` returns `:state :not-started` with `:watching? false`.
  - **Deadlock rule:** Never hold `:lifecycle-lock` while waiting for a slow per-build compile; acquire `:lifecycle-lock` only for server start/stop/restart, watch registration/teardown, and `clean-build!` teardown, and use per-build locks/promises for compile synchronization.

#### 1a. Rock-solid compilation state & fail-fast guarantees (`T27`, `T30`, raced rebuilds)
- **Diary problems:**
  - Failed Shadow builds silently keep serving the previous valid bundle (`T27`).
  - Script-written edits were skipped by `shadow/compile`, reporting `0 compiled` while serving byte-for-byte stale output (`T30`).
  - `recompile!` returning `0 compiled` is ambiguous ("already up to date" vs "failed/stale").
  - Running browser checks immediately after edits hit Shadow mid-rebuild (47/48 failures; 54/54 on retry).
- **Verify first:** Inspect Shadow-CLJS 3.7.1's runtime/watch-worker APIs in the running dev JVM to establish:
  - How to hook into Shadow's `{:autobuild true}` watch worker lifecycle (build start, build complete, build failure, emitted outputs) so state tracking, in-flight waiting, and 1b pruning cover **both** automatic file-save rebuilds and explicit `recompile!` calls.
  - How `shadow/watch-compile!` behaves when a build is (a) already compiling, (b) failed with a syntax/`js*` error, (c) up to date, and (d) after a script rewrites a `.cljc`/`.cljs` file with preserved or sub-second mtime.
- **Required behavior:**
  - **Autobuild lifecycle integration:** Hook build-state tracking (`:compiling`, `:ok`, `:failed`, `:compiled`, `:warnings`, `:error`, `:timestamp`) and 1b stale-output pruning directly into the watch worker's compile lifecycle (not only inside `recompile!`), because watchers run with `{:autobuild true}` and rebuild asynchronously on save.
  - **`omkamra.dev.frontend/build-status`:** Accepts a build id or namespace symbol and returns a compact, serializable map (no `Throwable`, no `File`):
    - `:build-id` — keyword
    - `:state` — one of `#{:not-started :compiling :ok :failed}` (exact transitions: `:not-started` before first watch/compile or after `clean-build!`; `:compiling` while a compile is in flight; `:ok` once the latest compile finished without errors; `:failed` once the latest compile finished with errors)
    - `:watching?` — boolean (separate from `:state`, so there is no ambiguous `:watching` state)
    - `:compiled` — integer count from latest completed compile (or `nil` if none yet)
    - `:up-to-date?` — boolean (`true` when latest completed compile succeeded with 0 files compiled and verified current)
    - `:warnings` — vector of concise serializable warning maps/strings from latest completed compile
    - `:error` — concise serializable error map (`:message`, optional `:file`/`:line`/`:column`) when `:state` is `:failed`, else `nil`
    - `:pruned` — integer count (or `nil`) of stale files removed after the latest successful compile
    - `:timestamp` — epoch millis of last state transition (or `nil`)
  - **`omkamra.dev.frontend/recompile!`:** Accepts a build id or namespace symbol:
    - First checks `shadow-cljs.edn` freshness (per 1d).
    - If the build is not watched (`:watching? false` / `:state :not-started`), **throws `ex-info`** (`{:build-id ... :state :not-started}`) rather than starting a watcher (matching `omkamra.dev.frontend`'s docstring).
    - Serializes with any in-flight compile for that build, triggers/waits for compilation to complete, inspects the actual build outcome, and:
      - on `:ok`, returns the compact serializable `build-status` map (distinguishing fresh compile vs `:up-to-date? true`, including `:warnings` and `:pruned`);
      - on `:failed`, **throws `ex-info`** with a concise error message and the `build-status` map as `ex-data`.
  - **HTTP synchronization & fail-fast (`page-response`, `asset-response`):**
    - Wait for any in-flight compile for that build to settle before responding, bounded by a configurable timeout (**default `60000` ms** via `:compile-timeout-ms` option / default constant). On timeout, return HTTP **`504`** (`text/plain; charset=utf-8`, `cache-control: no-store`) with a concise message naming the build id and timeout.
    - When a build's latest state is `:failed`, return HTTP **`500`** (`text/plain; charset=utf-8`, `cache-control: no-store`) containing the concise Shadow build error and location — never serve stale output.
    - In `asset-response`, run the in-flight wait and `:failed` check **before** calling `(asset-file page uri)`, so a build that fails on its very first compile returns HTTP `500` instead of falling through to `404`. A missing file under an `:ok` build still returns `nil` (`404`).
  - **Script-written edits (`T30`):** If live verification confirms Shadow 3.7.1 skips edits with unchanged/sub-second mtimes, ensure `recompile!` checks/invalidates changed source file contents so an edited file is guaranteed to be recompiled.
- **Edge cases & failure modes:**
  - Warnings without errors: `:state` is `:ok`, `:warnings` populated, HTTP responses serve 200.
  - First compile fails before any output exists: `page-response` and `asset-response` both return HTTP `500` with the compiler error, never `404`.
  - Concurrent `page-response`/`asset-response` requests during an in-flight compile wait together and observe the completed build consistently.
- **Acceptance criteria:**
  - Unit tests cover `:not-started` / `:compiling` / `:ok` / `:failed` transitions, `recompile!` throwing on `:not-started` and on `:failed`, returning the status map on `:ok` (with `:up-to-date?` and `:warnings`), HTTP `504` on compile-wait timeout, and HTTP `500` on `:failed` (including before `(asset-file page uri)` when no output file exists) while missing files under `:ok` return `nil`.
  - Isolated live verification introduces a syntax/`js*` error in a watched build, confirms `recompile!` throws `ex-info`, `build-status` reports `:failed`, and HTTP page + asset requests return `500` with the error (never stale JS); then restores the file, confirms `recompile!` succeeds, `build-status` reports `:ok`, and HTTP returns `200` with updated JS.
  - If the script-edit skip reproduces on Shadow 3.7.1, a live test rewriting a source file with identical/backdated mtime proves `recompile!` recompiles it and serves the new symbol.

#### 1b. Prune stale build outputs (`T30`)
- **Diary problem:** Namespaces dropped from a build's graph leave old `cljs-runtime/*.js` (and `.js.map`) files on disk, misleading debugging.
- **Design decision:** Prune stale files on disk; do **not** gate `asset-response` against `manifest.edn`.
- **Verify first:** Inspect Shadow's exact emitted output set for both `:browser` (single- and multi-module) and `:esm` builds, including runtime/append files (`cljs.user.js`, `shadow.module.*.append.js`, source maps, etc.) and `manifest.edn`.
- **Required behavior:**
  - **Runtime overlap guard:** Before pruning a build's `:output-dir`, check all configured builds in `shadow-cljs.edn`; if any two builds share the same canonical `:output-dir` or one `:output-dir` is nested inside another, **skip pruning** for that build and record a concise warning (rather than risking deleting another build's files).
  - After every **successful** compile (triggered by autobuild or `recompile!`, never on a failed compile and never mid-compile), remove stale files under the build's `:output-dir` that are not part of that build's current emitted output set (explicitly keeping active runtime helpers, module outputs, matching `.js.map` files, and `manifest.edn`). Clean up empty subdirectories left behind inside `:output-dir` (without deleting `:output-dir` itself).
  - Derive the keep-set from Shadow's actual build output set (e.g., build-state output metadata or `:flush` hook), never by guessing filename munging from `manifest.edn` `:sources`.
  - Apply canonical path containment so pruning can only delete strictly beneath the build's canonical `:output-dir` (no `..` or escaping symlinks).
  - Record `:pruned` count in `build-status` / `recompile!`.
  - Do not prune if `:output-dir` is absent or compilation failed.
- **Edge cases & failure modes:**
  - Multi-module build (`:shared`, `:main`, `:worker`) sharing one `:output-dir`: keep outputs for *all* modules in that build.
  - Source maps (`.js.map`): kept when their `.js` file is active, pruned when their `.js` file is pruned.
  - `:esm` builds with different emitted layouts or without `cljs-runtime/`: active chunks preserved, stale chunks removed.
- **Acceptance criteria:**
  - Unit tests cover active/stale file diffing, `.js.map` pairing, `manifest.edn` preservation, empty subdirectory cleanup, multi-module keep-sets, shared/nested `:output-dir` overlap guard skipping pruning with a warning, and no-op on failed compile or missing `:output-dir`.
  - Isolated live verification on both a `:browser` build and an `:esm` build confirms dropping a required namespace removes its stale output files and preserves all active files.

#### 1c. Delete build artifacts helper (`clean-build!`) (`T6`, `R7`)
- **Diary problem:** Macro-transitive edits (`T6`) and dependency bumps (`R7`) require manually stopping `:on-demand-http`, deleting `.shadow-cljs`, and restarting/recompiling.
- **Verify first:** Confirm Shadow 3.7.1's exact cache directory naming under `.shadow-cljs/builds/` for build ids (including dotted names like `:omkamra.dsp.harness.testbed`).
- **Required behavior:**
  - Expose `omkamra.dev.frontend/clean-build!` accepting a build id or namespace symbol.
  - **Do not start** the Shadow server if it is not already running (read build configuration safely; if Shadow is already running, check `shadow-cljs.edn` freshness per 1d first so `:output-dir` reflects current config).
  - Under `:lifecycle-lock`, validate the build id exists in the current build config (throw a clear `ex-info` for unknown build ids — never delete arbitrary paths).
  - Stop that build's watcher if running (so Shadow cannot write stale state back after deletion).
  - Compute deletion targets with **strict canonical containment**:
    - Cache dir: strictly beneath `<project-root>/.shadow-cljs/builds/` (reject `.shadow-cljs/builds` itself, `..` traversal, and symlinks escaping it).
    - Output dir (only if the build declares `:output-dir`; skip cleanly if the build uses e.g. `:output-to` only): strictly beneath `<project-root>/.dev/` (covers both `.dev/cljs/...` and `.dev/esm/...`; reject `.dev` itself, `..` traversal, and symlinks escaping `<project-root>/.dev/`). Throw `ex-info` if a build's `:output-dir` falls outside `<project-root>/.dev/`.
  - Delete existing targets recursively and clear the build's in-memory status entry (resetting it to `:state :not-started`, `:watching? false`).
  - Do **not** automatically rebuild — return a compact serializable summary: `{:build-id ... :stopped-watcher? ... :deleted-paths [...]}`.
  - Idempotent when cache or output directories do not exist.
- **Acceptance criteria:**
  - Unit tests cover unknown build id rejection, containment rejection for `.dev` itself / escaping path / symlink, build without `:output-dir`, idempotent repeated calls, and leaving sibling builds untouched.
  - Isolated live verification stops a watched build's watcher, deletes its cache and output dir, resets `build-status` to `:not-started`, and confirms a subsequent request/watch rebuilds cleanly from scratch.

#### 1d. Auto-restart embedded Shadow server when `shadow-cljs.edn` changes (`R6`)
- **Diary problem:** Adding or removing builds in `shadow-cljs.edn` left `list-builds` / `configured-build-ids` stale until a full dev JVM restart.
- **Verify first:** Test live in the dev JVM whether `shadow-server/stop!` followed by `shadow-server/start!` reloads `shadow-cljs.edn` cleanly (including updated `:builds`, `:js-options`, etc.) without leaking ports/threads or breaking `nREPL`.
- **Required behavior:**
  - Record the **content digest** (SHA-256, matching `omkamra.dev.tools.reload`) of `shadow-cljs.edn` whenever the embedded Shadow server starts.
  - Before Shadow operations (`list-builds`, `asset-builds`, `browser-build`, `configured-build-ids`, `worker-running?`, `build-status`, `recompile!`, `clean-build!`, `page-response`, `asset-response`), check whether `shadow-cljs.edn`'s digest changed since the last Shadow start (double-checked inside `:lifecycle-lock` so concurrent callers restart Shadow exactly once).
  - When Shadow is running (`:shadow-started? true`) and the digest changed:
    - If `:shadow-owned?` is `false` (external Shadow server not started by this component — including one already running before the first digest was recorded): do **not** kill the external server; throw a clear `ex-info` explaining `shadow-cljs.edn` changed and the external Shadow server must be restarted.
    - If `:shadow-owned?` is `true`:
      1. **Pre-parse and validate `shadow-cljs.edn` BEFORE stopping the running server** (readable file, valid EDN map with valid `:builds` map). If validation fails, throw `ex-info` with the parse/validation error, leaving the running server alive and the recorded digest unchanged.
      2. Stop all tracked watchers cleanly and call `shadow-server/stop!`.
      3. Clear `:workers` and per-build status entries (watchers stay stopped and **restart lazily on demand** when a page/asset is requested — avoids failing on deleted builds or blocking `list-builds`).
      4. Call `shadow-server/start!`.
         - If `start!` succeeds: set `:shadow-started? true`, update `:shadow-owned?` from the return value, and record the new `:config-digest`.
         - If `start!` fails after `stop!`: set `:shadow-started? false`, `:shadow-owned? false`, keep `:workers` empty, leave `:config-digest` un-advanced (or `nil`) so the next call retries cleanly once fixed, and throw `ex-info` with the startup error.
  - If Shadow is not started yet (`:shadow-started? false`), do not start it just for read-only config queries; record the digest when it is started.
  - Document that `data_readers.cljc` and `deps.edn` changes still require a full dev JVM restart (`R6`).
- **Edge cases & failure modes:**
  - `touch`ing `shadow-cljs.edn` without changing content: digest unchanged, no restart.
  - Missing/unreadable `shadow-cljs.edn`: throw clear `ex-info` without killing the running server.
  - Removed build disappears immediately from `list-builds`; added build appears immediately.
  - `deploy.build` release in progress: waits cleanly on shared `:lifecycle-lock` before restarting.
- **Acceptance criteria:**
  - Unit tests cover unchanged digest (no restart), `touch` (no restart), invalid EDN pre-validation (server NOT stopped, digest unchanged), `start!` failure after `stop!` (exact state reset and retry on next call), `:shadow-owned? false` throwing without stopping external server, concurrent callers restarting once, and lazy watcher policy.
  - Isolated live verification (backing up and restoring `shadow-cljs.edn`) confirms adding/removing a build triggers a single restart and updates `list-builds`.

#### 1e. Testing separation for `omkamra.dev.frontend`
- `src/omkamra/dev/frontend_test.clj:83` asserts `(is (false? (frontend/worker-running? :rb.explores.dev.cljs)))`.
- All automated tests in `frontend_test.clj` must be **deterministic and non-destructive**: use stubs/temp dirs, never mutate tracked repo files (`shadow-cljs.edn`, real `.cljs` sources), and leave no live Shadow watchers running.
- Live integration checks against real Shadow builds run separately in the verification step using temporary files/namespaces or explicit backup-and-restore, and stop any started test watchers before finishing.

---

### 2. `omkamra.dev.tools` / `omkamra.dev.tools.reload` (`src/omkamra/dev/tools.clj`, `src/omkamra/dev/tools/reload.clj`, `src/omkamra/dev/tools_test.clj`)

#### 2a. Prevent cascading unloads on failed reload (`*loaded-libs*` consistency)
- **Diary problem:** In `omkamra.dsp` (`20261228-refinements`), running `tools/reload` while a namespace failed to compile left namespaces removed from `*loaded-libs*` yet still required, forcing a JVM restart.
- **Current code finding:** In `run-reload!`, when namespace `A` fails to load, `A` is unloaded and removed from `*loaded-libs*`, yet the loop continues into dependent `B` — unloading `B`, attempting to load `B` (whose `ns` form re-attempts to `:require` broken `A`), failing again, and unloading `B` as well.
- **Verify first:** Reproduce in a test (and verify whether any other `*loaded-libs*` desync exists, e.g., multi-namespace files or partial load errors).
- **Required behavior:**
  - Track `failed-names` and `skipped` (with each skipped namespace's **root failed dependencies**) during the topological reload pass.
  - Before unloading/reloading a namespace `N` in `order`, if any dependency of `N` in `closure` is failed or already skipped, **skip** `N`: do not unload or reload `N`, and record it under:
    - `:skipped [{:namespace N :blocked-by [root-failed-sym ...]}]` (sorted by namespace, with `:blocked-by` sorted vector of root failed namespace symbols so agents immediately see what to fix).
  - Propagate blocked status transitively (`A` fails -> `B` blocked by `[A]` -> `D` blocked by `[A]`).
  - Independent namespace `C` (no dependency on failed/skipped namespaces) reloads normally in the same call.
  - **Multi-namespace file baseline guard (`new-known`):** Guard `skipped-names` alongside `failed-names` **before** `reloaded-names` in `new-known` so a single file declaring both a reloaded namespace and a skipped namespace does not advance its digest.
  - Do not advance the content baseline digest for failed or skipped namespaces, and keep `A` in `session-namespaces`, so fixing `A` and running `(tools/reload)` recovers `A` and all skipped dependents cleanly.
- **Acceptance criteria:**
  - With `A` -> `B` -> `D` and independent `C`, when `A` has a compile error: `A` fails, `B` and `D` are **not** unloaded (remain in `all-ns` and `*loaded-libs*`) and appear in `:skipped` with `:blocked-by [A]`, `C` reloads normally, and after fixing `A`, `(tools/reload)` reloads `A`, `B`, and `D` cleanly with all present in `*loaded-libs*`.
  - Multi-namespace file containing a reloaded namespace and a skipped namespace does not advance its baseline digest.
  - Existing coverage for pulling an *actually unloaded* dependent back in from source is preserved (e.g., updating `reload-pulls-in-an-unloaded-dependent-from-source` for the new semantics while adding/keeping a dedicated test where an unloaded dependent is recovered once its dependency succeeds).

#### 2b. Stale `Var` reminder when `user` has interned definitions (`T32`)
- **Diary problem:** Because `tools/reload` calls `remove-ns` before `load-file`, compiled REPL helpers in `user` (and `load-file`d scripts) keep calling old `Var` objects.
- **Design decision:** Keep `remove-ns` as-is (do not switch to in-place reloading).
- **Required behavior:**
  - Extract a small helper (e.g., `user-has-interns?`, injectable or rebindable for tests so tests never touch real `user` vars in a live dev JVM per `R1`).
  - When a reload actually reloads at least one namespace (`(seq (:reloaded outcome))`) **and** either `user` has non-empty `ns-interns` (and was not itself reloaded) or `:aliases-repaired` is non-empty, append a concise reminder to `:note` stating that existing `user` helpers or `load-file`d scripts may still reference old `Var` objects and should be re-evaluated.
  - Do **not** add the note on `:unchanged` reloads or when `user` has no interns and no aliases were repaired.
- **Acceptance criteria:**
  - Unit tests (injecting/stubbing `user-has-interns?` so live `user` is never mutated) verify the note appears when a namespace is reloaded and `user` has interns (or an alias was repaired), and does not appear on `:unchanged` or when `user` has no interns and no aliases were repaired.

#### 2c. Throw `ex-info` on `:status :refused` and `:status :errors` (`T16`)
- **Diary problem:** Agents missed `:status :refused` returned as a plain map and proceeded to run tests against stale/broken code (e.g., `(do (tools/reload) (run-tests))`).
- **Required behavior:**
  - After updating `state`, repairing managed aliases (`repair-aliases!`), and repairing stale aliases (`refresh-stale-aliases!`), inspect `:status`:
    - When `:status` is `:refused` or `:errors`, **throw `ex-info`** with a concise message (summarizing the refusal or failure count/first namespace and pointing to the remedy) and the **full compact, serializable report map** (including `:reloaded`, `:unloaded`, `:failed`, `:skipped`, `:aliases-repaired`, `:note`, etc.) as `ex-data`.
    - When `:status` is `:reloaded` or `:unchanged` (including when `:deferred`, `:stale`, `:not-loaded`, or `:aliases-repaired` are present), return the report map normally without throwing.
  - Leave `wholesale-reload-floor` (50) and `wholesale-reload-share` (1/2) unchanged unless live verification uncovers an actual detection bug.
  - Update docstrings in `src/omkamra/dev/tools.clj` and `src/omkamra/dev/tools/reload.clj`.
  - Update the 4 existing tests in `src/omkamra/dev/tools_test.clj` affected by 2a/2c (`reload-pulls-in-an-unloaded-dependent-from-source` and the 3 `:errors`/`:refused` tests).
- **Acceptance criteria:**
  - Tests assert `(tools/reload)` throws `ex-info` with `:status :refused` in `ex-data` on a wholesale baseline change, and throws `ex-info` with `:status :errors` in `ex-data` on a load/compile failure (while succeeded independent namespaces still advance their baseline digests and aliases are still repaired).
  - Tests assert `:deferred`, `:stale`, `:not-loaded`, `:unchanged`, and error-free `:reloaded` still return maps without throwing.
  - Docstrings accurately describe the throwing contract and `:skipped` schema.

#### 2d. Isolate `omkamra.dev.tools-test` (`:once` fixture and `forget!`)
- **Diary problem:** `src/omkamra/dev/tools_test.clj:78-81` ends its `:once` fixture with `(finally (tools/reload {}))`, triggering a live classpath reload on teardown (which kills nREPL if a test stubs `initial-digest` and mutates global state during test runs). In addition, `forget!` (`tools_test.clj:46-52`) calls `remove-ns` without removing the namespace from `clojure.core/*loaded-libs*`, leaking `fixture.*` entries across test runs and interfering with `*loaded-libs*` assertions in 2a.
- **Required behavior:**
  - Replace `(finally (tools/reload {}))` with saving `@#'reload/state`, `@#'reload/session-namespaces`, and `@#'reload/alias-registry` before `(run)` and restoring them with `reset!` in `finally`.
  - Update `forget!` to also `(dosync (alter @#'clojure.core/*loaded-libs* disj namespace))`.
  - Ensure no temp fixture namespaces or directories leak out of the test suite.
- **Acceptance criteria:**
  - Running `omkamra.dev.tools-test` leaves `reload/state`, `reload/session-namespaces`, and `reload/alias-registry` identical to before the suite ran, never triggers a reload of real classpath files during teardown, and leaves no `fixture.*` entries in `*loaded-libs*`.

---

### 3. `omkamra.dev.on-demand-http` (`src/omkamra/dev/on_demand_http/core.clj`, `src/omkamra/dev/on_demand_http_test.clj`)

- **Diary problem:** Uncaught exceptions (including `StackOverflowError` and handler compilation errors) caused `http-kit` to return HTTP 500 with an empty body, masking the cause as missing JS exports or 121-second browser timeouts.
- **Required behavior:**
  - Wrap dispatch inside `handler` with `try`/`catch Throwable`.
  - **Rethrow fatal JVM `Error`s** (`OutOfMemoryError`, `ThreadDeath`) rather than swallowing them into HTTP 500.
  - For all other `Throwable`s (including `StackOverflowError`, `CompilerException`, and ordinary `Exception`s), return HTTP `500` with:
    - `headers`: `{"content-type" "text/plain; charset=utf-8" "cache-control" "no-store"}`
    - `body`: concise, human- and agent-readable plain text containing:
      - request URI;
      - outer exception class, message, and location (`:file`/`:line`/`:column` from `ex-data` or `CompilerException` fields when present);
      - root cause class and message when it differs from the outer exception;
      - `ex-data` formatted compactly if present (bounded in length);
      - top stack frames (bounded, e.g. 10–15 frames).
  - Format the error body defensively inside its own `try`/`catch` so formatting a broken `ex-data` or `StackOverflowError` can never itself throw a secondary error back to `http-kit`.
  - Leave `resolve-handler` itself throwing compilation errors when called directly (preserving its documented contract).
- **Edge cases & failure modes:**
  - `clojure.lang.Compiler$CompilerException`: preserves outer source file/line/column *and* inner root cause message.
  - `StackOverflowError`: bounded stack-frame extraction and truncation.
  - `ex-info` with large or non-printable `ex-data`: bounded output size, defensive formatting.
  - Errors in any dispatch branch: `deploy-preview/response`, `frontend/asset-response`, `resolve-handler`, `(@handler-var request)`, or `frontend/page-response`.
- **Acceptance criteria:**
  - Unit tests in `src/omkamra/dev/on_demand_http_test.clj` call `#'core/handler` directly (without starting real Shadow watches) and verify that a throwing Ring handler, a `StackOverflowError`, a `CompilerException` (preserving outer location + root cause), and a failing `resolve-handler` return status `500`, `text/plain; charset=utf-8`, `cache-control: no-store`, and the expected details.
  - Fatal `OutOfMemoryError` (or `ThreadDeath`) is rethrown rather than converted to HTTP `500`.
  - Direct calls to `resolve-handler` on a namespace with a compile error still throw.

---

### 4. `omkamra.dev.playwright` (`src/omkamra/dev/playwright.clj`, `src/omkamra/dev/playwright_test.clj`)

- **Diary problem:** Sessions launched via `launch!` (without `with-page`) are not tracked anywhere; forgetting `close!`, getting interrupted, or shutting down the JVM leaks `chrome-headless-shell` processes.
- **Verify first:** Test live that `spel/close-browser!` actually terminates spawned `chrome-headless-shell` child processes on `close!` and on `close-all!` (check via `(.descendants (ProcessHandle/current))` before/after).
- **Required behavior:**
  - Maintain a `defonce` registry atom (`active-sessions`) mapping a stable session key — `(:playwright session)` (not the full session map, so extra keys added by callers never prevent deregistration) — to the session map.
  - `launch!` wraps `navigate` and `wait-for` in `try`/`catch Throwable` as well as checking `anomaly?`, so unexpected exceptions during startup clean up, never register (or deregister), and rethrow cleanly.
  - Keep `close!` non-throwing (swallowing `Throwable`s and returning `nil`) so `with-page`'s `finally` block never masks body exceptions; `close!` always removes the session's key from `active-sessions` idempotently.
  - Add an internal helper (`close-session-with-errors`) that closes `:page`, `:browser`, and `:playwright` individually, removes the key from `active-sessions`, and returns any concise per-resource error strings/maps. Both `close!` (ignoring returned errors) and `close-all!` (collecting returned errors) share this helper.
  - Expose `omkamra.dev.playwright/close-all!`: atomically snapshots and clears `active-sessions`, calls `close-session-with-errors` (additionally wrapped in `try`/`catch`) on every snapshotted session so one failure never blocks the rest, and returns `{:closed n :errors [...]}`.
  - Register a single JVM shutdown hook (guarded by `defonce` so reloading never registers duplicate hooks) calling `close-all!` safely (swallowing any `Throwable` on the hook thread) on clean JVM exit.
  - Document clearly that this covers sessions launched through `omkamra.dev.playwright` (not direct `spel` callers) and clean JVM exit (not `SIGKILL`).
- **Acceptance criteria:**
  - Unit tests in `src/omkamra/dev/playwright_test.clj` verify: registration by `(:playwright session)` key (including deregistration even when a caller `assoc`s extra keys onto the session map), removal on `close!`, `close!` staying non-throwing, `close-all!` closing multiple sessions and collecting `:errors` when one fails without blocking the rest, idempotency, startup exception cleanup, and single shutdown-hook registration.
  - Live smoke test (skipped cleanly when `(playwright/installed-executable :chromium)` is `nil`, matching `playwright_test.clj:9`) launches a headless session via `launch!`, confirms a browser descendant appears in `(.descendants (ProcessHandle/current))`, calls `close-all!`, and confirms the descendant exits.

---

## Documentation Updates

After implementation and verification, update only the entries whose documented behavior changed:
- **`src/omkamra/dev/AGENTS.md`** — document `omkamra.dev.frontend` (`build-status`, `clean-build!`, `shadow-cljs.edn` auto-restart), `omkamra.dev.tools/reload` throwing contract and `:skipped` schema, `omkamra.dev.on-demand-http` informative 500s, and `omkamra.dev.playwright/close-all!`.
- **`RULES.md`** — update `R3` (throwing on `:refused` / `:errors`), `R6` (embedded Shadow auto-restarts on `shadow-cljs.edn` change; `data_readers.cljc` and `deps.edn` still require a full dev JVM restart), and `R7` (note `clean-build!` for per-build artifact cleanup alongside full `.shadow-cljs` wipe).
- **`TRAPS.md`** — review `T6`, `T16`, `T27`, `T30`, and `T32`:
  - **Resolved traps rule:** For any trap entry in `TRAPS.md` that is no longer relevant after these fixes, replace its entry body with a single `resolved: HOW` sentence explaining how it was fixed so agents know it is no longer a trap (keeping the heading/number intact so citations never break).
  - For traps that still partially apply (e.g., `T32` for `remove-ns`, or `T6` if full `.shadow-cljs` wipe is still needed on some changes), append a short accurate note without mislabeling them resolved.

## Verification & Quality Gates

1. Run deterministic `clojure.test` suites for all touched namespaces (`omkamra.dev.frontend-test`, `omkamra.dev.tools-test`, `omkamra.dev.on-demand-http-test`, `omkamra.dev.playwright-test`) inside the running dev JVM (`R1`, `R2`).
2. For each new check/guard, follow `R5` (temporarily violate the guarded condition and observe the test fail before restoring).
3. Perform isolated live verification in the dev JVM (backing up and restoring any touched repo files and stopping test watchers afterward):
   - Shadow fail-fast build error & HTTP `500` refusal, compile-wait synchronization, stale output pruning on `:browser` and `:esm` builds, `clean-build!`, and `shadow-cljs.edn` auto-restart (plus `deploy.build` lock coordination check).
   - `tools/reload` cascading skip + `*loaded-libs*` consistency, `:refused` / `:errors` exceptions, and `user` stale-`Var` note.
   - `omkamra.dev.on-demand-http` informative HTTP `500` body on real handler exception and `CompilerException`.
   - `omkamra.dev.playwright` `launch!` -> `close-all!` descendant process exit (when Chromium is installed).
4. Run `clj_kondo` and `cljfmt` (`R4`) on all modified files under `src/omkamra/dev`.
5. Because `omkamra.dev.tools` and `omkamra.dev.tools.reload` are `:deferred` by `tools/reload`, restart the dev JVM once after modifying them and re-run `tools_test` (and the remaining dev tests) in the fresh image so the new code is verified live.

## Implementation-Time Verification Notes

(Not open design decisions — concrete library internals to confirm during Phase 1 before coding each workstream.)
- **Shadow 3.7.1 internals:** Exact API/hook for observing `{:autobuild true}` build start/completion/failure and emitted output files (for both `:browser` and `:esm`), per-build synchronization with `watch-compile!`, `.shadow-cljs/builds/<build-id>/` directory naming for dotted build ids, and verifying `shadow-server/stop!` + `start!` reloads `shadow-cljs.edn` cleanly without side effects on nREPL.
- **Script-written edit detection (`T30`):** Confirm whether Shadow 3.7.1 skips edits with unchanged/sub-second mtimes on this filesystem/JVM today, and implement the minimal content-based invalidation if reproduced.
- **`wholesale-reload` baseline check:** Confirm whether the old `20261023-mvp` `cljfmt fix` refusal (53/82) came from actual bulk formatting or a detection bug (leave floor=50 / share=1/2 unchanged unless a real bug is found).
- **`spel/close-browser!` child process teardown:** Confirm no `chrome-headless-shell` descendant survives `close!` / `close-all!`.
