# Deploy Workflow Plan

Automated, nREPL-driven workflow under `omkamra.dev` for building registered
`shadow-cljs.edn` browser applications in release mode, assembling complete
self-contained static bundles with a landing page, and safely committing and
pushing them to a GitHub Pages repository checkout under `.dev/repositories/`.

## Goals

1. Provide a composable, nREPL-only Clojure API under `omkamra.dev.deploy` to:
   - discover configured deploy targets and apps;
   - build any configured `shadow-cljs.edn` browser build in release mode
     in-process (no subprocess JVM, per `RULES.md` R1/R2);
   - assemble a complete, subpath-safe static bundle (generated `index.html`,
     compiled release JS, and declared extra static assets);
   - generate the target site's root landing page (`index.html`) listing all
     apps with links;
   - manage the target's local Git checkout safely (clone if missing, verify
     containment, clean tree, branch, and remote alignment, fast-forward-only
     pull, commit, and push);
   - run the full workflow for one app or all apps in a target.
2. Keep deploy metadata and the site manifest outside `shadow-cljs.edn`, under
   `deploy/<target>/`, so editing titles, descriptions, paths, assets, or git
   settings never triggers a JVM restart (`RULES.md` R6).
3. Support multiple deploy targets and multiple apps per target cleanly, while
   scoping the initial target and verification to `deploy/zengoerc.github.io/`
   with `piano-trainer` published to `piano-trainer/`.
4. Keep local development (`omkamra.dev.on-demand-http` and
   `omkamra.dev.frontend`) working unchanged.

## Non-Goals

- CLI scripts, `Makefile` targets, CI workflows, or GitHub Actions.
- Publishing any build other than `piano-trainer` in this milestone.
- Changing `shadow-cljs.edn` to hold deploy metadata.
- Deploying companion web-worker builds or multi-build orchestration unless an
  app declares one later (schema stays extensible, implementation focuses on
  what `piano-trainer` needs).
- Hosting or bundling user-supplied `.sf2` SoundFont files for `piano-trainer`.
- Custom visual themes/CSS frameworks for the landing page (minimal, clean
  HTML/CSS only).
- Automatic deletion of arbitrary unrelated files in the target Git repository.

## Directory Layout

```text
deploy/
  zengoerc.github.io/
    manifest.edn                    # target config, git settings, app entries

.dev/
  deploy-staging/                   # per-run release build staging directories
  repositories/                     # already ignored via `/.dev/` in .gitignore
    zengoerc.github.io/             # local Git checkout managed by tooling
      .nojekyll
      index.html                    # generated landing page
      piano-trainer/
        index.html
        main.js                     # Shadow release output (or module files)
        assets/
          libfluidsynth-2.4.6.js
          js-synthesizer.worklet.js

src/omkamra/dev/
  deploy.clj                        # public facade & discovery entrypoint
  deploy/
    config.clj                      # load & validate deploy/<target>/manifest.edn
    build.clj                       # in-process Shadow release build & asset staging
    site.clj                        # HTML generation (app shell + landing page)
    git.clj                         # defensive local Git checkout management
    core.clj                        # orchestration of build -> stage -> commit -> push
  deploy_test.clj                   # unit + local bare-repo integration tests
  AGENTS.md                         # add omkamra.dev.deploy to discovery map

src/omkamra/piano_trainer/
  audio.cljs                        # make asset URLs overridable via goog-define
```

`src/omkamra/dev/deploy` follows the same facade-plus-implementation convention
as `omkamra.dev.frontend` and `omkamra.dev.on-demand-http`.

## Configuration & Manifest Schema

Each subdirectory under `deploy/` represents a deploy target identified by its
directory name (keyword or string, e.g. `:zengoerc.github.io` /
`"zengoerc.github.io"`), containing `manifest.edn`.

### Example `deploy/zengoerc.github.io/manifest.edn`

```clojure
{:site
 {:title "zengoerc.github.io"
  :description "Browser apps and experiments built with ClojureScript."
  :base-url "https://zengoerc.github.io/"
  :nojekyll? true}

 :repo
 {:path ".dev/repositories/zengoerc.github.io"
  :remote "origin"
  :url "git@github.com:zengoerc/zengoerc.github.io.git"
  :branch "main"}

 :apps
 [{:id :piano-trainer
   :build-id :omkamra.piano-trainer
   :path "piano-trainer"
   :title "Piano Trainer"
   :description "Scale and chord ear/sight training with MIDI and FluidSynth WASM."
   :closure-defines
   {omkamra.piano-trainer.audio/libfluidsynth-url "./assets/libfluidsynth-2.4.6.js"
    omkamra.piano-trainer.audio/worklet-url "./assets/js-synthesizer.worklet.js"}
   :assets
   [{:from "node_modules/js-synthesizer/externals/libfluidsynth-2.4.6.js"
     :to "assets/libfluidsynth-2.4.6.js"}
    {:from "node_modules/js-synthesizer/dist/js-synthesizer.worklet.js"
     :to "assets/js-synthesizer.worklet.js"}]}]}
```

Note that EDN `:closure-defines` keys are **unquoted** symbols (in EDN, a
leading quote `'foo/bar` reads as the list `(quote foo/bar)`, not a symbol).

### Validation Rules

Config loading fails fast with structured `ex-info` (`:type ::invalid-config`)
if any rule is violated:

- **Target ID (`target` argument to all public functions):** must be a keyword
  or string whose normalized name is a single safe path segment matching
  `[A-Za-z0-9._-]+`, not `.` or `..`, resolving strictly beneath `deploy/` (no
  `/`, `\`, or `..` traversal).
- `:site`:
  - `:title` required non-blank string;
  - `:description` optional string;
  - `:base-url` optional string;
  - `:nojekyll?` optional boolean (default `true`). When `false`, any
    pre-existing `.nojekyll` in the checkout is left untouched (neither created
    nor deleted).
- `:repo`:
  - `:path` required relative path that resolves strictly beneath
    `.dev/repositories/` (no `..` escape, no absolute path, no symlink escape
    outside `.dev/repositories/`).
  - `:remote` optional non-blank string (default `"origin"`).
  - `:url` required non-blank Git remote URL.
  - `:branch` required non-blank branch name.
- `:apps`: required **non-empty** vector of maps. Reject duplicate `:id`,
  duplicate normalized `:path`, and overlapping ancestor/descendant `:path`
  pairs (where one path's segments are a prefix of another's, e.g. `"tools"` and
  `"tools/piano-trainer"`):
  - `:id` required keyword.
  - `:build-id` required keyword that exists in `shadow-cljs.edn` and is a
    compatible `:browser` build (resolved using the existing module-selection
    logic in `omkamra.dev.frontend.shadow`, avoiding duplicated heuristics).
  - `:path` required relative subpath (e.g. `"piano-trainer"` or
    `"tools/piano-trainer"`): no leading/trailing slash after normalization,
    no empty segments, no `.` or `..` segments, no backslashes, only
    `[A-Za-z0-9._-]+` per segment, **no dot-prefixed segments** (prevents
    `.git`, `.nojekyll`, etc.), and must not equal reserved root names
    (`".git"`, `".nojekyll"`, `"index.html"`).
  - `:title` required non-blank string.
  - `:description` optional string.
  - `:closure-defines` optional map of symbol or non-blank string keys to
    `string?`, `boolean?`, or `number?` values (reject `nil`, keywords,
    symbols, and collections; Shadow silently drops `nil`). Merged on top of any
    `:closure-defines` in the Shadow build config.
  - `:assets` optional vector of `{:from <path> :to <path>}` maps:
    - `:from` must be a relative path whose lexically normalized path stays
      strictly within the playground repository root (no absolute path, no `..`
      escape; symlinks inside `node_modules/` are permitted as long as the
      symlink path itself is within the repo root). **Existence and
      regular-file checks run at `build-app!` time**, not `load-target`, so
      config loading, `repo-status`, and unit tests of `manifest.edn` do not
      require `npm install` to have run first.
    - `:to` must be a clean relative file path strictly within the app's output
      directory (no absolute path, no `..`, no trailing slash, no dot-prefixed
      first segment).
    - Duplicate normalized `:to` destinations within an app are rejected.
    - `:assets :to` must not collide with `"index.html"` (checked at
      `load-target`) or with any emitted Shadow output filename (checked at
      `build-app!` time after compilation).
  - `:html` optional map supporting `{:lang "en"}` (defaults to `{:lang "en"}`;
    `:lang` must be a non-blank string if provided).

## Public nREPL API (`omkamra.dev.deploy`)

Follow the `omkamra.dev` entrypoint convention (thin facade with clear
docstrings and `:arglists`, pointing to implementation namespaces).

- `(list-targets)` — return discovered target IDs and manifest paths under
  `deploy/`.
- `(load-target target)` — read and validate `deploy/<target>/manifest.edn`,
  returning the normalized target descriptor.
- `(repo-status target)` — inspect the local Git checkout (exists?, valid git
  repo?, remote URL match, branch, clean?, ahead/behind vs remote, in-progress
  git operations).
- `(sync-repo! target)` — clone if missing; otherwise verify invariants
  (containment, remote URL, branch, no in-progress op, clean tree, and not
  ahead of remote), then `git fetch` + `git merge --ff-only FETCH_HEAD`.
- `(build-app! target app-id)` — compile the app in Shadow release mode to a
  fresh staging directory under `.dev/deploy-staging/`, remove Shadow's internal
  `manifest.edn`, verify asset source existence and destination collisions, copy
  declared `:assets`, emit the app's `index.html`, and return a build report map
  (`:target`, `:app-id`, `:build-id`, `:staging-dir`, `:scripts`, `:files`,
  `:bytes`, `:warnings`). Retains `:staging-dir` so callers can inspect the
  output directly. Does not touch the Git checkout.
- `(stage-app! target app-id)` — verify repo preconditions (cloned, contained,
  remote URL match, on target branch, no in-progress op, clean tree, not ahead
  of remote; does not fetch or push), run `build-app!`, replace `<repo>/<path>`
  safely, regenerate `<repo>/index.html` (and ensure `.nojekyll` when
  `:nojekyll?` is true), clean up the temporary staging dir, and return a
  report map (including `:warnings` and `:unpublished-apps`).
- `(stage-all! target)` — verify repo preconditions once, build **every** app
  in the target manifest into separate staging directories first, and only
  after every build succeeds replace all `<repo>/<path>` directories,
  regenerate `<repo>/index.html` (and `.nojekyll`), and clean up staging dirs.
- `(commit-and-push! target)` / `(commit-and-push! target opts)` — verify repo
  invariants (contained, remote URL match, target branch, no in-progress op),
  check remote allows fast-forward push (`git fetch <remote> <branch>` +
  `git merge-base --is-ancestor FETCH_HEAD HEAD`), stage **only managed paths**
  with `git add -A -- <paths...>`, skip commit cleanly if
  `git diff --cached --quiet` exits `0` (returning `{:status :no-changes}`),
  otherwise commit and push (never `--force`).
  - Supported `opts` keys:
    - `:message` — commit message string (default `"Deploy <app-id>"` or
      `"Deploy all apps"`).
    - `:paths` — explicit sequence of repo-relative managed paths to stage.
      Each explicit path is validated to stay strictly inside the checkout and
      passed directly to `git add -A -- <paths...>` (failing loudly if an
      explicit pathspec does not match anything). When `:paths` is omitted,
      candidate default paths (all app `:path`s in the manifest, `"index.html"`,
      and `".nojekyll"` when `:nojekyll?` is true) are filtered to those that
      exist in the working tree or Git index so unpublished manifest entries
      never cause `git add` to exit 128 (`pathspec did not match any files`);
      if none match, return `{:status :no-changes}`.
- `(deploy-app! target app-id)` / `(deploy-app! target app-id opts)` —
  convenience pipeline: `sync-repo!` -> `build-app!` -> replace app subdir &
  regenerate landing page -> `commit-and-push!` (staging only `[<app-path>,
  "index.html", (when :nojekyll? ".nojekyll")]`).
  - Supported `opts` keys:
    - `:dry-run?` — when `true`, runs `build-app!` and renders the landing page
      into the staging area only, leaving the Git checkout completely untouched.
      If the checkout already exists, run all read-only repo precondition checks
      (containment, valid repo, remote URL, branch, no in-progress op, clean
      tree, not ahead of remote) and include already-present apps in the preview
      landing page. If the checkout does not yet exist (e.g. before the first
      deploy), succeed without cloning, report `:repo-exists? false`, and render
      the preview landing page from only the dry-run-built app(s). Returns a
      report map with `:status :dry-run`, `:repo-exists?`, `:staging-dir`,
      `:landing-page`, `:warnings`, and `:unpublished-apps`.
    - `:message` — overrides the default commit message.
- `(deploy-all! target)` / `(deploy-all! target opts)` — same end-to-end
  pipeline for all apps in the target manifest: `sync-repo!` -> build all apps
  to staging -> replace all app subdirs & regenerate landing page ->
  `commit-and-push!`. Supports the same `:dry-run?` and `:message` options.

All side-effecting functions return plain EDN maps describing what happened so
nREPL callers (humans and agents) can inspect results without scraping stdout.

## Release Build Mechanics

1. **In-process Shadow compilation (R1/R2):**
   - Do **not** call `shadow.cljs.devtools.api/release` (in `shadow-cljs`
     `3.5.8` it catches `Exception` and prints `user-friendly-error` instead of
     throwing). Use `(shadow/with-runtime (shadow/release* build-config opts))`
     (or `shadow/release!` if verified equivalent) so failures reliably throw
     and structured build state is returned.
   - Do **not** call `shadow-server/start!` directly from `omkamra.dev.deploy`:
     `omkamra.dev.frontend.shadow` owns the server lifecycle via the
     `:omkamra.dev.frontend/compiler` Integrant component. `shadow/with-runtime`
     reuses an existing runtime instance if running, or starts and cleanly stops
     an ephemeral runtime otherwise.
   - Guard release invocations with a private lock (`locking`) so concurrent
     calls cannot interleave runtime initialization/teardown or mutate shared
     build state.
   - Build config overrides passed to `release*`:
     - `:output-dir` redirected to a fresh per-run staging directory under
       `.dev/deploy-staging/<target>/<app-id>-<uuid>/` (never clobbering
       `.dev/cljs/...` dev artifacts);
     - `:asset-path` set relative (`"."`) matching the generated `index.html`
       `<script src="./<output-name>"></script>` tags;
     - `:closure-defines` from `manifest.edn` merged on top of any existing
       `:closure-defines` in the Shadow build config;
     - `:devtools` stripped/disabled for release output.
   - Read emitted module `:output-name`s (in dependency order via
     `module-order`) from `release*`'s returned build state (or from Shadow's
     generated `manifest.edn` before deleting it), so HTML generation stays
     accurate even if `:module-hash-names` or `:release-version` is enabled.
   - **Delete Shadow's generated `manifest.edn`** from the staging directory
     before copying `:assets` or moving the bundle into `<repo>/<path>`, so
     internal source paths/resource names are never published to GitHub Pages.
2. **Error & warning handling:**
   - Any compilation, reader, or Closure optimization exception throws
     `ex-info` with build ID, target, and error details, leaving the Git
     checkout untouched.
   - Compiler warnings (which do not throw in Shadow and can originate from
     third-party libraries) are captured and returned in the build report map
     under `:warnings` rather than failing the build.
3. **Active dev watch worker isolation:**
   - Compiling a release build via an isolated config map and staging
     `:output-dir` must not stop, corrupt, or break a running dev watch worker
     for the same `:build-id`.
4. **Bundle assembly order:**
   1. Compile Shadow release into `<staging-dir>`.
   2. Extract emitted module output filenames (in `module-order`).
   3. Delete Shadow's generated `manifest.edn` from `<staging-dir>`.
   4. Verify every declared `:assets :from` exists and is a regular file, and
      verify no `:assets :to` collides with `"index.html"` or any file already
      emitted in `<staging-dir>`.
   5. Copy declared `:assets` into `<staging-dir>/<to>` (creating parent dirs).
   6. Write `<staging-dir>/index.html`.
5. **Safe directory replacement & staging cleanup:**
   - For nested `:path`s (e.g. `"tools/piano-trainer"`), call `io/make-parents`
     for the target directory first.
   - Replace `<repo>/<path>` using backup-move-then-delete:
     1. If `<repo>/<path>` already exists, move it to a sibling backup path
        (e.g. `<repo>/<parent>/.<leaf>.bak-<uuid>`).
     2. Move `<staging-dir>` into `<repo>/<path>` (falling back to recursive
        copy-then-delete only if a cross-filesystem move occurs, though both
        `.dev/deploy-staging/` and `.dev/repositories/` normally reside on the
        same filesystem).
     3. Delete the backup directory once the move succeeds.
     4. If step 2 throws, restore the backup back to `<repo>/<path>` before
        rethrowing.
   - Clean up per-run staging directories after successful `stage-*`/`deploy-*`
     (and on failure in `stage-*`/`deploy-*`). Standalone `build-app!` and
     `:dry-run? true` retain their staging dir and return its path for
     inspection.
6. **Reuse existing build inspection:**
   - Extract or reuse `page-module` and `module-order` from
     `omkamra.dev.frontend.shadow` so single-module and multi-module builds
     share one source of truth for script selection and load ordering.

## Bundle Assembly & Landing Page

### Per-App `index.html`

- Uses `hiccup2.core` (already in `deps.edn`).
- Minimal valid HTML5 document:
  - `<!doctype html>`
  - `<html lang="en">` (from `:html :lang`)
  - `<meta charset="utf-8">` and responsive viewport meta
  - `<title>` set from the app's `:title`
  - `<script src="./<output-name>"></script>` emitted in dependency order from
    `module-order`.
- All references are relative to the app directory, so the bundle works under
  any subpath (`https://zengoerc.github.io/piano-trainer/` or local
  `http://127.0.0.1:<port>/piano-trainer/`).
- No dev-only paths (`/omkamra/...`), no Shadow devtools client scripts, and no
  Shadow `manifest.edn`.

### Root Landing Page (`index.html`)

- Generated from `deploy/<target>/manifest.edn` (`:site` and `:apps`).
- Lists every app that has `<repo>/<path>/index.html` present, with its
  `:title`, optional `:description`, and a relative link
  `<a href="./<path>/">...</a>`.
- Apps declared in `manifest.edn` whose `<repo>/<path>/index.html` does not yet
  exist are omitted from links and returned under `:unpublished-apps` in the
  report map (so no broken 404 links are emitted and nothing is hidden silently).
- **`:dry-run? true` behavior:**
  - When the checkout exists, read-only precondition checks run and the preview
    landing page includes already-present apps plus the dry-run-built app(s).
  - When the checkout does not yet exist, `:dry-run? true` succeeds without
    cloning, reports `:repo-exists? false`, and builds the preview landing page
    from only the dry-run-built app(s).
  - In both cases, remaining absent manifest entries are reported under
    `:unpublished-apps`.
- Clean, minimal inline CSS (system font, centered max-width container, light
  borders/cards, readable on mobile and desktop).

### `.nojekyll`

- When `:site :nojekyll?` is `true` (default), ensure an empty `.nojekyll` file
  exists at the checkout root so GitHub Pages serves all static files verbatim.
- When `:site :nojekyll?` is `false`, do not create or delete `.nojekyll`.

### `piano-trainer` Subpath-Safe Asset URLs

In `src/omkamra/piano_trainer/audio.cljs`, lines 15–16 currently hardcode:

```clojure
(def libfluidsynth-url "/omkamra/piano-trainer/dev/assets/libfluidsynth")
(def worklet-url "/omkamra/piano-trainer/dev/assets/worklet")
```

Change these to `goog-define`:

```clojure
(goog-define libfluidsynth-url "/omkamra/piano-trainer/dev/assets/libfluidsynth")
(goog-define worklet-url "/omkamra/piano-trainer/dev/assets/worklet")
```

- In dev, the defaults are identical to today — zero change to
  `omkamra.piano-trainer.dev.assets` or `on-demand-http`.
- In release, `deploy/zengoerc.github.io/manifest.edn` overrides both via
  `:closure-defines` to `./assets/libfluidsynth-2.4.6.js` and
  `./assets/js-synthesizer.worklet.js`, matching the copied `:assets`.
- Note: `AudioWorklet.addModule("./assets/...")` resolves relative to the
  document URL (`.../piano-trainer/`). GitHub Pages automatically redirects
  `/piano-trainer` -> `/piano-trainer/` for directories with `index.html`.

## Git Safety Invariants

All Git commands run via `clojure.java.shell/sh` (or `ProcessBuilder`) with:
- explicit working directory (`:dir`),
- explicit argument vectors (no shell interpolation),
- `GIT_TERMINAL_PROMPT=0` so auth failures fail fast instead of hanging the
  nREPL thread, and
- `GIT_CEILING_DIRECTORIES` set to the canonical **parent directory** of
  `:repo :path` on every subprocess against an existing checkout, preventing Git
  from ever walking up into `/home/rb/projects/playground`.

1. **Checkout containment:** `:repo :path` must resolve strictly inside
   `.dev/repositories/`.
2. **Clone & valid-repo check:**
   - If `:repo :path` does not exist, create parent dirs and run
     `git clone --branch <branch> --single-branch <url> <path>` (with
     `GIT_CEILING_DIRECTORIES` set to `.dev/repositories`'s parent when running
     clone/checks).
   - If `:repo :path` exists and is empty, fail loudly (avoid overwriting an
     unexpected directory).
   - If `:repo :path` exists, verify **both**:
     1. `<repo>/.git` exists (directory or gitdir file), **and**
     2. `git rev-parse --show-toplevel` equals the canonical `:repo :path`.
     This prevents accidentally operating on the enclosing `playground` repo.
3. **Remote URL check:** Verify `git remote get-url <remote>` matches the
   configured `:url` (or fail loudly on mismatch).
4. **Branch & in-progress operation check:**
   - Verify current branch equals configured `:branch` (reject detached HEAD or
     wrong branch).
   - Resolve the git dir with `git rev-parse --git-dir` (handles `.git` being
     a file pointer as well as a directory) and fail loudly if any in-progress
     operation sentinel exists: `MERGE_HEAD`, `REBASE_HEAD`, `rebase-merge`,
     `rebase-apply`, `CHERRY_PICK_HEAD`, `REVERT_HEAD`, `BISECT_LOG`.
5. **Clean working tree check:** Run `git status --porcelain=v1 -uall`. Before
   pulling, staging, or deploying, any existing dirty/untracked file fails
   loudly with the offending paths in `ex-info` data.
6. **Remote alignment & fast-forward-only sync:**
   - In `sync-repo!`:
     - `git fetch <remote> <branch>`
     - Compute ahead/behind against `FETCH_HEAD` using
       `git rev-list --left-right --count HEAD...FETCH_HEAD`.
     - If `:ahead > 0` (local commits not on remote — whether remote moved or
       not), **fail loudly with `ex-info`** containing local/remote SHAs and
       counts so unrelated local commits are never silently pushed.
     - Otherwise, if `:behind > 0`, run `git merge --ff-only FETCH_HEAD`.
   - In `stage-app!` / `stage-all!` (no fetch):
     - If a tracking ref `<remote>/<branch>` exists locally, compute ahead
       count with `git rev-list --count <remote>/<branch>..HEAD`; if `> 0`, fail
       loudly with `ex-info`.
   - In `commit-and-push!`:
     - `git fetch <remote> <branch>`
     - Verify `git merge-base --is-ancestor FETCH_HEAD HEAD` (safe even with
       staged/unstaged changes). If it fails, remote has advanced; fail loudly
       with local/remote SHAs in `ex-info` without committing or pushing.
7. **Managed-path staging, commit & push:**
   - Stage **only managed paths** with `git add -A -- <managed-paths...>`
     (where `<managed-paths>` are the affected app `:path`s, `"index.html"`,
     and `".nojekyll"` when `:nojekyll?` is true, or validated `:paths` from
     `opts`). Never run `git add -A -- .`.
   - Check `git diff --cached --quiet`: if exit code is `0`, return
     `{:status :no-changes}` without creating an empty commit or pushing.
   - Commit with explicit message (default `"Deploy <app-id>"` or
     `"Deploy all apps"`).
   - Push with `git push <remote> <branch>` (never `--force`). If push is
     rejected (e.g. concurrent remote push), fail loudly with stderr in
     `ex-info`.

## Failure Modes & Edge Cases

- **Missing `node_modules` assets:** `npm install` not run -> fail loudly in
  `build-app!` asset check before modifying checkout.
- **Invalid/escaped paths or target IDs:** `..` in `target`, `:repo :path`,
  `:app :path`, or `:assets :to`; dot-prefixed or reserved root app paths
  (`.git`, `.nojekyll`, `index.html`); nested/overlapping app paths -> rejected
  during config validation.
- **Asset destination collisions:** `:assets :to` colliding with `index.html`
  (caught in `load-target`) or emitted Shadow module files (caught in
  `build-app!`).
- **Shadow `manifest.edn` leakage:** Deleted from staging dir before copying
  assets or moving into checkout.
- **Incompatible Shadow build:** `:build-id` missing, non-`:browser`, or
  ambiguous modules -> fails with clear `ex-info` reusing existing
  `omkamra.dev.frontend.shadow` checks.
- **Running dev watch worker:** Releasing `:omkamra.piano-trainer` while it is
  being watched by `on-demand-http` does not break the watcher or corrupt dev
  output.
- **Multi-app partial failure:** In `stage-all!` / `deploy-all!`, if app #2
  fails to build, app #1 is never written to the checkout.
- **Stale files in app subdir:** Previous release emitted extra chunk/asset
  that the new release removed -> backup-move-then-delete full replacement
  deletes stale files safely and restores backup if the move fails.
- **Re-deploy with identical output:** No diff -> `:status :no-changes`, no
  empty commit, no push.
- **Git auth failure (SSH key / HTTPS token):** `GIT_TERMINAL_PROMPT=0`
  prevents hanging; non-zero exit raises `ex-info` with sanitized command and
  stderr.
- **Parent-repo bleed-through:** Guarded by both `<repo>/.git` +
  `show-toplevel` equality and `GIT_CEILING_DIRECTORIES`.
- **Local commits ahead of remote:** Rejected with `ex-info` in `sync-repo!`
  and `stage-*` so unrelated local commits are never silently pushed.
- **Remote branch advanced before push:** Rejected by
  `git merge-base --is-ancestor FETCH_HEAD HEAD` in `commit-and-push!`.
- **Unrelated local edits in `.dev/repositories/zengoerc.github.io`:** Caught
  by clean-tree check before pull/stage/deploy and never staged by managed-path
  `git add`.
- **Unpublished manifest entries:** Landing page only links apps whose
  `<path>/index.html` exists and reports skipped apps under `:unpublished-apps`.

## Acceptance Criteria

1. **Config & path validation tests (`deploy_test.clj`):**
   - Valid `deploy/zengoerc.github.io/manifest.edn` loads and validates cleanly
     even without checking `node_modules` existence.
   - Missing required fields, empty `:apps`, duplicate `:id`/`:path`,
     nested/overlapping `:path`s (`"tools"` and `"tools/sub"`), reserved/dot
     app paths (`".git"`, `".nojekyll"`, `"index.html"`), invalid target IDs
     (`"../x"`, `"a/b"`), unknown `:build-id`, quoted-list or non-scalar
     `:closure-defines` values (`nil`, keywords, collections), `..` escapes in
     `:repo :path` / `:app :path` / `:assets :from` / `:assets :to`, and asset
     `:to` colliding with `index.html` all throw `ex-info` with structured
     details.
   - Missing `:assets :from` throws `ex-info` at `build-app!` time (and asset
     `:to` colliding with an emitted module JS file throws `ex-info`).
2. **HTML, landing page & staging tests (`deploy_test.clj`):**
   - Generated app `index.html` uses relative `./<output-name>` paths in module
     dependency order and contains the app title.
   - Generated landing page lists only present apps with `./<path>/` links and
     reports absent manifest entries as `:unpublished-apps`.
   - Staging replaces `<repo>/<path>` cleanly so stale files from an earlier
     release are deleted.
   - A failing build leaves an existing `<repo>/<path>` completely untouched.
   - Multi-app `stage-all!` builds all apps before mutating the checkout and
     does not trip the clean-tree check between apps.
   - `:dry-run? true` leaves the Git checkout completely untouched (both when
     the checkout exists and when it does not yet exist, reporting
     `:repo-exists?`).
3. **Git safety integration tests (`deploy_test.clj`):**
   - Using temporary local bare Git repos as remote (with repo-local
     `user.name` and `user.email` configured so tests are hermetic):
     - clone when missing succeeds;
     - directory without its own `.git` inside an enclosing Git repo is
       rejected (proves parent-repo bleed-through protection);
     - dirty/untracked tree is rejected before pull and before stage/deploy;
     - wrong branch / detached HEAD is rejected;
     - remote URL mismatch is rejected;
     - fast-forward pull advances cleanly;
     - local branch ahead of remote (`:ahead > 0`) is rejected with `ex-info`;
     - diverged history (local + remote commits) fails `--ff-only` with no merge
       commit created;
     - `commit-and-push!` fails via `merge-base --is-ancestor` if remote
       advances after staging;
     - `commit-and-push!` stages only managed paths (leaving an unrelated
       untracked file unstaged/uncommitted);
     - `commit-and-push!` with default `:paths` skips unpublished manifest
       entries without failing `git add` (no `pathspec did not match` error),
       while an explicit unmatched `:paths` entry fails loudly;
     - staging identical content yields `:status :no-changes` and no new commit;
     - committing and pushing updates the bare remote's branch tip.
   - Verify checks can fail as required by `RULES.md` R5.
4. **Release build & end-to-end browser verification (`RULES.md` R8):**
   - **Active dev watcher isolation:** trigger `/omkamra/piano-trainer` first so
     the dev watch worker is active, run
     `(omkamra.dev.deploy/build-app! :zengoerc.github.io :piano-trainer)`
     in-process inside the running dev JVM, confirm
     `(omkamra.dev.frontend/worker-running? :omkamra.piano-trainer)` remains
     `true`, and confirm `/omkamra/piano-trainer` still serves and compiles
     cleanly.
   - Inspect the staging directory: contains `index.html`, compiled JS,
     `assets/libfluidsynth-2.4.6.js`, and `assets/js-synthesizer.worklet.js`,
     and does **not** contain Shadow's `manifest.edn`.
   - Zero references to `/omkamra/piano-trainer/dev/assets` remain in the
     released JS bundle.
   - Serve the staged site root over HTTP on localhost with
     `text/javascript; charset=utf-8` for `.js` files (required by
     `AudioWorklet.addModule`) and directory index serving on trailing-slash
     paths, and verify in headless Playwright:
     - `/` renders a link to `./piano-trainer/` and clicking it navigates to
       `/piano-trainer/`;
     - `/piano-trainer/` renders the Piano Trainer UI with no console errors,
       no 404/failed asset requests, both `libfluidsynth-2.4.6.js` and
       `js-synthesizer.worklet.js` load with HTTP 200 under
       `/piano-trainer/assets/...`, and the audio status reaches
       `"No soundfont loaded"` (confirming both worklets executed successfully).
   - Existing `omkamra.dev` and `omkamra.piano-trainer` tests continue to pass.
   - `clj-kondo` and `cljfmt` pass on all touched paths (`RULES.md` R4).
5. **Live GitHub Pages deploy check (manual/user-confirmed):**
   - `(omkamra.dev.deploy/deploy-app! :zengoerc.github.io :piano-trainer)`
     clones/syncs `.dev/repositories/zengoerc.github.io`, commits the bundle +
     landing page + `.nojekyll`, and pushes to GitHub (performed only when the
     user explicitly confirms pushing live to GitHub).
   - `src/omkamra/dev/AGENTS.md` documents `omkamra.dev.deploy` in the feature
     discovery map.

## Open Assumptions & Notes

- Shared origin: all apps published to `https://zengoerc.github.io/<path>/`
  share browser `localStorage` and `IndexedDB` origin space. `piano-trainer`
  uses its own storage key; future apps should namespace their keys similarly.
- Auth: Git clone/fetch/push relies on the host user's existing Git credentials
  (SSH agent or credential helper). No secrets are stored in `manifest.edn` or
  the repository.
- GitHub remote existence: assumes `zengoerc/zengoerc.github.io` already exists
  on GitHub with a `main` branch (or user specifies the actual URL/branch when
  finalizing `manifest.edn`).
