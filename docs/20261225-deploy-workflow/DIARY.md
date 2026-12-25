# Diary

Append-only log of completed work.

- Every entry must include a timestamp.
- Earlier entries must never be edited.
- Pending work is tracked in a single `HANDOFF` section at the end of the file,
  updated before every context flush so the agent can pick up where it left
  off.

## 2026-12-25T20:45:50Z — Deploy workflow implemented

Implemented the nREPL-only build/deploy tooling described in [`PLAN.md`](PLAN.md),
following the phases in [`PHASES.md`](PHASES.md) and the decisions in
[`DECISIONS.md`](DECISIONS.md).

Deliverables:

- `deploy/zengoerc.github.io/manifest.edn` for `piano-trainer`.
- `src/omkamra/dev/deploy.clj` — thin public facade.
- `src/omkamra/dev/deploy/config.clj` — manifest discovery and validation with
  structured `ex-info` (`::invalid-config`).
- `src/omkamra/dev/deploy/build.clj` — in-process `shadow/release*` builds,
  bundle assembly, warning capture, and filesystem helpers.
- `src/omkamra/dev/deploy/site.clj` — app shell and landing page via
  `hiccup2.core`.
- `src/omkamra/dev/deploy/git.clj` — defensive checkout management and
  managed-path commit/push.
- `src/omkamra/dev/deploy/core.clj` — sync/build/stage/commit pipelines and
  `:dry-run?` preview.
- `src/omkamra/dev/deploy_test.clj` — 28 tests, 146 assertions.
- `omkamra.dev.frontend.shadow` now exposes `browser-build`, `page-module`,
  `module-order`, and `configured-build-ids` so the deploy tooling shares the
  existing build-selection logic.
- `omkamra.piano_trainer.audio` uses `goog-define` for both worklet URLs.
- `src/omkamra/dev/AGENTS.md` lists `omkamra.dev.deploy`.

Verification:

- `clj-kondo --lint` on all new/changed Clojure paths: 0 errors, 0 warnings.
- `cljfmt check` on all changed paths: clean.
- `clojure.test/run-tests 'omkamra.dev.deploy-test`: 28 tests, 146 assertions,
  0 failures, 0 errors.
- `omkamra.dev.frontend-test`, `omkamra.dev.on-demand-http-test`,
  `omkamra.dev.systems-test`, and the four `omkamra.piano-trainer` suites pass
  (the two transient `systems-test` failures were session state from a running
  `:on-demand-http` system and disappeared once it was stopped).
- Active dev watcher isolation: with `/omkamra/piano-trainer` being watched,
  `(omkamra.dev.deploy/build-app! :zengoerc.github.io :piano-trainer)` compiled
  in-process, `(omkamra.dev.frontend/worker-running? :omkamra.piano-trainer)`
  stayed `true`, and the dev page and asset continued to serve.
- Release bundle: staging contained `index.html`, `main.js`, both declared
  assets, and no `manifest.edn`; `main.js` contained
  `./assets/libfluidsynth-2.4.6.js` and no `/omkamra/piano-trainer/dev/assets`
  reference.
- Browser verification (RULES.md R8): a `:dry-run? true` preview served over a
  local static HTTP server with `text/javascript; charset=utf-8` passed headless
  Chromium checks — the landing page rendered a `./piano-trainer/` link and
  clicking it navigated to `/piano-trainer/`, the UI rendered with no console
  messages, no page errors, and no failed requests, the server access log
  showed both `/piano-trainer/assets/libfluidsynth-2.4.6.js` and
  `/piano-trainer/assets/js-synthesizer.worklet.js` were requested, and the audio
  status reached `No soundfont loaded — click Load soundfont…`.

## 2026-12-25T20:47:39Z — Build-time asset checks and divergence coverage

Extended `deploy_test.clj` with the build-time checks the acceptance criteria
call for:

- a missing `:assets :from` throws `::missing-asset` at `build-app!` time;
- an `:assets :to` colliding with emitted Shadow output (`main.js`) throws
  `::asset-collision` at `build-app!` time;
- diverged local/remote history is rejected as `:ahead-of-remote` with no
  `MERGE_HEAD` created.

Verification: `clj-kondo` and `cljfmt check` clean;
`clojure.test/run-tests 'omkamra.dev.deploy-test`: 31 tests, 152 assertions,
0 failures, 0 errors.

## 2026-12-25T20:52:29Z — Local browser preview server

Added a reusable preview server so a build can be checked in a host browser
before any deploy.

- `src/omkamra/dev/deploy/preview.clj` — `serve!` serves one directory over
  HTTP on an ephemeral port with directory indexes, a trailing-slash redirect,
  `text/javascript; charset=utf-8` for `.js`, and root containment; returns
  `{:url :port :host :dir :stop!}`.
- `omkamra.dev.deploy/serve!` facade — a keyword serves that target's checkout
  root; any other argument (for example a `:dry-run?` `:staging-dir`) is served
  as a directory.
- `deploy_test` gained a preview-server test; suite now 32 tests, 158
  assertions, 0 failures, 0 errors.

Live verification: a `:dry-run?` preview served at `http://127.0.0.1:36471/`
passed headless Chromium checks (landing link navigates to `/piano-trainer/`,
audio status reaches `No soundfont loaded`, no console or page errors), and
`/piano-trainer/assets/js-synthesizer.worklet.js` was served as
`text/javascript; charset=utf-8`.

## 2026-12-25T20:56:47Z — Preview moved into the on-demand HTTP server

Removed the standalone preview server (a second port) and routed deploy previews
through `omkamra.dev.on-demand-http` instead. Supersedes D13 with D14.

- `omkamra.dev.deploy.preview` now exposes `response`, a pure Ring function for
  `/deploy...` URIs, plus `file-response`; it no longer starts a server and no
  longer requires `org.httpkit.server`.
- `omkamra.dev.on-demand-http.core` delegates `/deploy...` to that function
  before its asset, Ring-handler, and CLJS-page lookups.
- `omkamra.dev.deploy/serve!` was removed.
- Routes: `/deploy?target=<target>&app=<app>` redirects to
  `/deploy/<target>/<app>/`; `/deploy` lists targets; `/deploy/<target>/...`
  serves the staged checkout root. Serving is path-based because the bundle's
  relative script/asset URLs cannot carry a query string.

Live verification on the existing port: with a preview placed at the
`zengoerc.github.io` checkout path, `http://127.0.0.1:8080/deploy` listed
targets, `/deploy/zengoerc.github.io/` served the landing page,
`/deploy/zengoerc.github.io/piano-trainer/assets/js-synthesizer.worklet.js` was
`text/javascript; charset=utf-8`, `.git/config` was refused, and headless
Chromium following `/deploy?target=zengoerc.github.io&app=piano-trainer`
rendered the Piano Trainer UI with the audio status at `No soundfont loaded` and
no console or page errors. The existing `/omkamra/piano-trainer` dev route still
serves. The temporary checkout was removed afterward.

Verification: `clj-kondo` and `cljfmt check` clean;
`clojure.test/run-tests` for `omkamra.dev.deploy-test` (32 tests, 165
assertions) and `omkamra.dev.on-demand-http-test` (3 tests, 4 assertions):
0 failures, 0 errors.

## 2026-12-25T21:00:52Z — Deploy preview is path-only

Dropped the query-parameter entry redirect. `/deploy/<target>/<app>/` was
always the real serving shape, so `/deploy?target=<target>&app=<app>` added a
redirect without adding a capability. Supersedes D14 with D15.

- `omkamra.dev.deploy.preview/response` now serves `/deploy` (target index) and
  `/deploy/<target>/...` only; `parse-query`, the query-safety validators, and
  the redirect branch are gone.
- `deploy_test`'s preview test now checks the index listing; suite 32 tests, 165
  assertions, 0 failures, 0 errors.
- AGENTS.md and D15 describe the path-only routes.

Live check on the dev port: `/deploy` → 200, `/deploy?target=...` → 200 (the
index; parameters are ignored), `/deploy/nope/` → 404, and
`/deploy/zengoerc.github.io/` → 404 while no checkout is staged. No request
raised an exception.

## 2026-12-25T21:11:17Z — Remote Git operations made opt-in

`deploy-app!` / `deploy-all!` no longer touch the Git remote by default (D16).

- `omkamra.dev.deploy.git` gained `commit!` (local stage + commit, no fetch or
  push) and refactored `commit-and-push!` to share a private `stage-and-commit!`.
- `stage-preconditions!` takes `:clean?` / `:ahead?` so the local pipeline can
  tolerate a tree left dirty by a previous stage and local deploy commits.
- `omkamra.dev.deploy.core/deploy-app!` / `deploy-all!` split into local
  (default) and remote (`:remote? true`) paths; `commit!` is exposed through the
  facade.
- `deploy_test` gained local-default and remote-opt-in pipeline tests; suite now
  35 tests, 177 assertions, 0 failures, 0 errors; clj-kondo and cljfmt clean.

## 2026-12-25T21:12:22Z — Local default corrected to stage-only

The local pipeline default creates no commit. Running the local default against
the real checkout failed with "Author identity unknown": the container has no
Git identity and the host's config is not present, so a commit cannot be created
without extra setup. Supersedes D16 with D17.

- `deploy-app!` / `deploy-all!` default now build and stage only, leaving the
  working tree dirty for browser review and a host-side commit (or `commit!`
  where an identity is configured). `:remote? true` still does the full
  `sync-repo!` + stage + `commit-and-push!`.
- Tests updated: the defaults now assert `:status :staged` and an untouched
  remote; suite 35 tests, 177 assertions, 0 failures, 0 errors.

## 2026-12-25T21:18:00Z — Optional content-hashed release output

Added `:module-hash-names` as a per-app manifest field (D18) and fixed the
bundle assembler to read the hashed output name.

- `omkamra.dev.deploy.config` validates `:module-hash-names` as a boolean or an
  integer 0..32 and carries it on the app descriptor.
- `omkamra.dev.deploy.build/emitted-modules` now reads
  `:shadow.build.closure/modules` (the optimized, post-hash names) in module
  order, falling back to `:shadow.build.modules/modules`. Previously it read the
  pre-hash name, so any `:module-hash-names` or `:release-version` build would
  have emitted an `index.html` that 404s.
- `deploy/zengoerc.github.io/manifest.edn` enables `:module-hash-names true` for
  `piano-trainer`.
- Tests: added `emitted-modules` and `:module-hash-names` validation tests; the
  real release test now asserts a hashed script referenced by `index.html`.
  Suite 37 tests, 195 assertions, 0 failures, 0 errors.

Live verification: staged `main.8048DB8031FAEBDBAAA75E13C14B24DA.js`, whose
`index.html` references it and which serves 200 through the dev preview; headless
Chromium rendered the app with no console or page errors.

## HANDOFF

All phases in [`PHASES.md`](PHASES.md) are implemented and verified locally.

Not performed (out of scope until the user explicitly confirms): the live
GitHub Pages push in `PLAN.md` acceptance criterion 5
(`deploy-app! :zengoerc.github.io :piano-trainer` against
`git@github.com:zengoerc/zengoerc.github.io.git`). Before that push, confirm the
remote exists and the manifest's `:repo :url` / `:branch` are current.
