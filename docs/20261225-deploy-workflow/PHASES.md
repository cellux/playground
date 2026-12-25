# Phases

This file turns [`PLAN.md`](PLAN.md) (the milestone specification) into an
ordered set of implementable, independently testable phases.

- Progress is recorded separately in the append-only [`DIARY.md`](DIARY.md).
- Design decisions that stay in force across phases live in
  [`DECISIONS.md`](DECISIONS.md).
- It is the role of the implementing agent to flesh out the phases after a
  thorough analysis of `PLAN.md`.

## Phase 1 — Deploy configuration and validation

Goal: read and validate `deploy/<target>/manifest.edn` without side effects.

Deliverables:

- `omkamra.dev.deploy.config` with `list-targets` and `load-target`;
- target-ID, `:site`, `:repo`, and `:apps` validation with structured
  `ex-info` (`:type ::invalid-config`);
- lexical path validation for `:repo :path`, `:app :path`, `:assets :from`,
  and `:assets :to`, including `.dev/repositories/` containment and
  ancestor/descendant app-path rejection;
- `:build-id` validated against `shadow-cljs.edn` through the existing
  `omkamra.dev.frontend.shadow` browser-build descriptor;
- `:assets :from` existence deferred to build time;
- `deploy/zengoerc.github.io/manifest.edn`.

Tests: the real manifest loads without `node_modules`; missing fields, empty
apps, duplicate/nested paths, reserved/dot paths, invalid targets, unknown
build-ids, non-scalar closure-defines, `..` escapes, and asset-`index.html`
collisions all throw structured `ex-info`.

## Phase 2 — HTML generation

Goal: generate subpath-safe per-app shells and the target landing page.

Deliverables:

- `omkamra.dev.deploy.site/app-html` emitting relative `./<output-name>` script
  tags in module dependency order;
- `omkamra.dev.deploy.site/landing-html` linking only published apps with
  minimal inline CSS.

Tests: the app shell uses relative scripts, the right `:lang`, and the app
title; the landing page links `./<path>/`.

## Phase 3 — In-process release build and bundle assembly

Goal: compile one app and assemble a publishable directory.

Deliverables:

- `omkamra.dev.deploy.build/build-app!` using `shadow/with-runtime` +
  `shadow/release*` under a private lock;
- per-run staging directory under `.dev/deploy-staging/`;
- `:output-dir`/`:asset-path`/`:closure-defines`/`:devtools` overrides;
- emitted module output names read from release build state;
- Shadow `manifest.edn` deleted;
- asset existence/collision checks, asset copying, and `index.html` emission;
- build report with `:scripts`, `:files`, `:bytes`, and captured `:warnings`;
- safe backup-move-then-delete directory replacement helpers.

Tests: a real release build contains `index.html`, compiled JS, both declared
assets (and no `manifest.edn`), no `/omkamra/piano-trainer/dev/assets` reference,
and the `./assets/...` override; missing assets and destination collisions
throw.

## Phase 4 — Git safety primitives

Goal: manage the local checkout defensively.

Deliverables:

- `omkamra.dev.deploy.git` with explicit working directory, argument vectors,
  `GIT_TERMINAL_PROMPT=0`, and `GIT_CEILING_DIRECTORIES` on every subprocess;
- clone/valid-repo, containment, remote-URL, branch, in-progress-operation,
  clean-tree, and ahead-of-remote checks;
- `sync!` clone / fast-forward-only fetch;
- managed-path `commit-and-push!` with ancestor check, default-path filtering,
  `:no-changes`, and never `--force`.

Tests: against temporary bare remotes — clone, parent-repo bleed-through,
dirty tree, wrong branch/detached HEAD, remote mismatch, fast-forward,
ahead-of-remote, managed-path staging, default-path filtering, `:no-changes`,
advanced remote, and remote tip advancement.

## Phase 5 — Staging orchestration and landing page

Goal: turn a build into a refreshed checkout.

Deliverables:

- `omkamra.dev.deploy.core/stage-app!` and `stage-all!` verifying read-only
  preconditions once, replacing app directories, ensuring `.nojekyll`, and
  regenerating the landing page;
- `:unpublished-apps` reporting;
- staging cleanup on success and failure.

Tests: stale files are removed, a failing build leaves the existing app
directory untouched, `stage-all!` builds every app before mutating, and
unpublished entries are reported.

## Phase 6 — End-to-end pipelines and dry run

Goal: one-call build/sync/stage/commit/push with a safe preview mode.

Deliverables:

- `deploy-app!`, `deploy-all!`, `commit-and-push!`, `sync-repo!`,
  `repo-status`, `build-app!`, and `stage-*` exposed through the thin
  `omkamra.dev.deploy` facade with docstrings;
- `:dry-run?` building into a self-contained preview directory and leaving Git
  untouched, reporting `:repo-exists?`, `:staging-dir`, and `:landing-page`.

Tests: dry-run leaves the checkout untouched both when it exists and when it
does not, and reports `:repo-exists?`.

## Phase 7 — ClojureScript release URL overrides

Goal: make the piano trainer's worklet URLs overridable for release.

Deliverables:

- `goog-define` `libfluidsynth-url` / `worklet-url` in
  `omkamra.piano_trainer.audio`;
- dev defaults unchanged; release overrides in the manifest.

Tests: the released bundle contains the relative asset URLs and no dev paths.

## Phase 8 — Repository integration and browser verification

Goal: finish repository checks and verify the bundle in a browser.

Deliverables:

- `omkamra.dev.deploy` documented in `src/omkamra/dev/AGENTS.md`;
- clean `clj-kondo` and `cljfmt` for changed paths;
- staging retained/inspectable, active dev watcher unaffected by a release.

Tests/verification: existing `omkamra.dev` and `omkamra.piano-trainer` suites
pass; a release build inside the running dev JVM leaves
`(worker-running? :omkamra.piano-trainer)` true; the staged preview served over
HTTP with `text/javascript; charset=utf-8` passes headless Playwright checks:
the landing page links and navigates to `/piano-trainer/`, the UI renders with
no console errors or failed requests, both worklet assets are requested, and
the audio status reaches "No soundfont loaded".
