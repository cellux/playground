# Decisions

This file records the design decisions that shape the implementation of
milestones in [`PLAN.md`](PLAN.md).

It is deliberately separate from [`PHASES.md`](PHASES.md) (ordered work) and
[`DIARY.md`](DIARY.md) (append-only progress log):

- A **phase** is finished and then never changes.
- A **decision** stays in force and is referenced by several phases until it is
  explicitly superseded.
- `DIARY.md` records *that* a decision was resolved, not the decision itself.

Decisions are never deleted. When a decision changes, mark the old one
`superseded by Dn` and add a new decision entry.

## D1 — Deploy metadata outside `shadow-cljs.edn`

Deploy target configuration lives in `deploy/<target>/manifest.edn`, one
directory per target. Editing titles, descriptions, paths, assets, or Git
settings must never change the Shadow build registry, so it must not require a
JVM restart (`RULES.md` R6). The Shadow build itself is referenced by
`:build-id`, never duplicated.

## D2 — Thin facade plus implementation namespaces

`omkamra.dev.deploy` is a thin discovery entrypoint. Validation lives in
`omkamra.dev.deploy.config`, release compilation in `omkamra.dev.deploy.build`,
HTML in `omkamra.dev.deploy.site`, Git safety in `omkamra.dev.deploy.git`, and
orchestration in `omkamra.dev.deploy.core`. This mirrors
`omkamra.dev.frontend` and `omkamra.dev.on-demand-http`, and keeps the public
surface documented while implementation can be reached directly by tests.

## D3 — Release compilation through `release*`

`build-app!` compiles with `shadow/with-runtime` + `shadow/release*`, guarded by
a private lock. `shadow/release` catches exceptions and prints a friendly error,
which would hide failures from callers and let a broken build reach the checkout.
`with-runtime` reuses the running development runtime when present and otherwise
starts and cleanly stops an ephemeral one; the deploy tooling never starts the
Shadow server directly, so `omkamra.dev.frontend.shadow` keeps owning its
lifecycle.

## D4 — Staging directories and script discovery

Each release builds into a fresh per-run directory under
`.dev/deploy-staging/<target>/` (never the dev `.dev/cljs/...` output). Script
tags are taken from the emitted module `:output-name`s in Shadow's
`:shadow.build.modules/module-order`, so single- and multi-module builds share
one source of truth and survive `:module-hash-names`/`:release-version`.
`asset-path` is set to `"."` to match the relative `<script src="./...">` tags.

## D5 — Deferred asset-source checks

`:assets :from` paths are validated lexically at `load-target` time but their
existence and regular-file check happens in `build-app!`, after compilation and
before the checkout is touched. This lets config loading, `repo-status`, and
unit tests run without `npm install` while still failing loudly before any
mutation.

## D6 — Git subprocess environment

Every Git subprocess runs with an explicit working directory, an argument
vector, `GIT_TERMINAL_PROMPT=0`, and `GIT_CEILING_DIRECTORIES` set to the
checkout's parent. The ceiling prevents Git from accidentally operating on the
enclosing playground repository when `.dev/repositories/<target>` is not a
checkout of its own. Clone uses `.dev/` as the ceiling because the checkout does
not exist yet.

## D7 — Managed-path staging and fast-forward-only history

`commit-and-push!` stages only managed paths (`git add -A -- <paths...>`),
never `git add -A -- .`; `:paths` defaults are filtered to paths present in the
working tree or index so unpublished manifest entries cannot make `git add`
exit 128. It verifies `git merge-base --is-ancestor FETCH_HEAD HEAD` before
committing and never pushes with `--force`. `sync!` refuses local commits ahead
of the remote and only fast-forwards skipped-clean checkouts.

## D8 — Backup-move-then-delete replacement

Replacing `<repo>/<path>` moves any existing directory to a sibling backup,
moves the staged directory into place, deletes the backup on success, and
restores the backup if the move fails. This removes stale files from a previous
release atomically enough to avoid a half-replaced directory, while tolerating
the normal same-filesystem rename path.

## D9 — `.nojekyll` semantics

When `:site :nojekyll?` is true (the default), the checkout root gets an empty
`.nojekyll` so GitHub Pages serves every static file verbatim. When false, the
tooling neither creates nor deletes it.

## D10 — Landing page links only published apps

The root landing page is generated from the manifest but links only apps whose
`<repo>/<path>/index.html` exists. Apps that are declared but not yet published
are omitted and reported under `:unpublished-apps`, so no broken 404 link is
emitted and nothing is hidden silently.

## D11 — `goog-define` asset URL overrides

`omkamra.piano_trainer.audio` declares `libfluidsynth-url` and `worklet-url`
with `goog-define`. Development defaults remain the served
`/omkamra/piano-trainer/dev/assets/...` paths; release overrides them through
the manifest's `:closure-defines` to `./assets/...`. No dev-only path reaches a
release bundle, and dev serving is unchanged.

## D12 — Dry-run preview directory

`:dry-run?` builds into a self-contained preview directory
(`.dev/deploy-staging/<target>/preview-<uuid>/`) containing the built app
subdirectories and a preview landing page, and never clones, fetches, stages,
commits, or pushes. This makes the exact release output inspectable before the
first deploy, including when the checkout does not yet exist.

## D13 — Local preview server

`omkamra.dev.deploy/serve!` (implementation
`omkamra.dev.deploy.preview/serve!`) serves an assembled directory over HTTP on
an ephemeral port, returning `{:url :port :host :dir :stop!}`. It exists because
a staged bundle cannot be checked by opening `file://`: `AudioWorklet.addModule`
needs an HTTP origin and a JavaScript content type. The server maps `/` and
`/subdir/` to `index.html`, redirects directory paths without a trailing slash,
serves `.js` as `text/javascript; charset=utf-8`, and refuses paths that escape
the served root. A target keyword serves that target's checkout root (the result
of `stage-app!`); any other argument is served as a directory (for example a
`:dry-run?` report's `:staging-dir`). This is the serving behaviour the browser
verification phase needs, exposed as a reusable REPL primitive rather than an
ad-hoc script.

**Superseded by D14** — a second listening port was unnecessary.

## D14 — Preview served by the on-demand HTTP handler

The standalone preview server is replaced by routing inside the existing
`omkamra.dev.on-demand-http` server, so a staged target is previewed on the same
port the rest of the development harness already uses. `omkamra.dev.deploy.preview/response`
returns a Ring response for `/deploy...` URIs and nil otherwise; the on-demand
HTTP handler delegates to it first. Routes:

- `/deploy?target=<target>&app=<app>` redirects to the path form — the target
  and app are accepted as query parameters at the entry URL;
- `/deploy` without parameters lists known targets;
- `/deploy/<target>/...` serves that target's **staged checkout root**
  (`.dev/repositories/<target>`), where the landing page is `/deploy/<target>/`
  and an app bundle is `/deploy/<target>/<app>/`.

The serving itself must be path-based, not query-based: the bundle references
its scripts and assets relatively (`./main.js`, `./assets/...`), and those
sub-requests would not carry a query string. Dot-prefixed segments (`.git`,
`.nojekyll`) are never served and paths cannot escape the checkout root. The
position of the deploy rule relative to the existing asset/handler/page lookup
is deliberate: `/deploy...` is matched first so it never falls through to the
`omkamra.dev` namespace-resolution convention.

**Superseded by D15** — the query-taking entry redirect turned out to be
redundant once the path form existed.

## D15 — Path-only deploy preview routes

The deploy preview has no query-parameter entry point. `/deploy` lists known
targets, `/deploy/<target>/...` serves that target's staged checkout root, and
`/deploy/<target>/<app>/` serves an app bundle. The path form was always the
actual serving shape — the bundle's relative script and asset URLs require a
path — so `/deploy?target=<target>&app=<app>` added a redirect without adding a
capability and was removed. Supersedes D14; the on-demand integration, the
staged-checkout source, and the dotfile/containment rules from D14 are
unchanged.

## D16 — Remote operations are opt-in in the release pipeline

`deploy-app!` / `deploy-all!` are local by default (`:remote? false`): they
build, stage into the local checkout, and create a local commit through
`commit!`, and never clone, fetch, or push. A sandbox or CI-like environment may
hold no Git credentials, so the default prepares the release commit for a
credentialed environment to push. `:remote? true` restores the full
`sync-repo!` + stage + `commit-and-push!` pipeline. `commit!` (local) and
`commit-and-push!` (remote) are also exposed separately.

In local mode the staging preconditions skip the clean-tree and
ahead-of-remote checks (`git/stage-preconditions!` takes `:clean?` and
`:ahead?`). The local pipeline owns the checkout, overwrites only managed paths,
and commits only those paths, so a dirty tree left by a previous stage and local
deploy commits ahead of the remote are expected, not hazards. Strict checks
remain the default for `stage-app!` / `stage-all!` and for `:remote? true`.

**Superseded by D17** — the local default became stage-only rather than
stage-and-commit.

## D17 — Local default is stage-only

`deploy-app!` / `deploy-all!` default (`:remote? false`) now build and stage into
the local checkout only, leaving the working tree dirty. They do not commit:
a sandbox without the host's Git identity cannot create a commit, and the staged
tree is exactly the artifact a browser review needs. `commit!` remains available
where an identity is configured (or from the host), and `:remote? true` keeps the
full `sync-repo!` + stage + `commit-and-push!` path. Supersedes the "create a
local commit" part of D16; the remote-opt-in boundary and the relaxed local
preconditions from D16 are unchanged.

## D18 — Optional content-hashed release output

An app may declare `:module-hash-names` (a boolean, or an integer 0..32 to
truncate the hash). `build-app!` passes it to Shadow's release build, whose
`:module-hash-names` appends the module content hash to the output filename
(`main.js` → `main.<hash>.js`). It lives in `deploy/<target>/manifest.edn`, so
enabling or tuning it never changes the Shadow build registry and never needs a
JVM restart (D1). It defaults to off; `zengoerc.github.io` enables it for
`piano-trainer`.

The bundle assembler reads the *optimized* module output names from
`:shadow.build.closure/modules`, not `:shadow.build.modules/modules`.
`:module-hash-names` rewrites the name in the former while the latter keeps the
pre-hash `main.js`, so reading the latter would emit an `index.html` pointing at
a file that was never written. This is the "read emitted output names from the
build state" rule in the plan, made concrete; it also covers `:release-version`.

With full app-directory replacement on every deploy, only the current hashed
files exist, so cache busting costs nothing in stale-file cleanup.
