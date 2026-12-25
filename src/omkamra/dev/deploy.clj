(ns omkamra.dev.deploy
  "Build and publish registered Shadow CLJS browser apps to GitHub Pages.

  Start here when an agent needs to discover deploy targets, build an app in
  release mode, assemble a subpath-safe static bundle, or safely commit and push
  it to a target's local Git checkout.

  Deploy metadata lives in `deploy/<target>/manifest.edn`, deliberately outside
  `shadow-cljs.edn`, so tuning titles, paths, assets, or Git settings never
  restarts the development JVM. The facade is thin: configuration loading and
  validation live in `omkamra.dev.deploy.config`, Shadow release builds in
  `omkamra.dev.deploy.build`, HTML generation in `omkamra.dev.deploy.site`, Git
  safety in `omkamra.dev.deploy.git`, and orchestration in
  `omkamra.dev.deploy.core`.

  All side-effecting functions return plain EDN maps describing what happened,
  never scraping stdout."
  (:require [omkamra.dev.deploy.config :as config]
            [omkamra.dev.deploy.core :as core]))

(defn list-targets
  "Return discovered deploy targets under `deploy/`.

  Each entry is `{:target <keyword> :manifest-path <string>}`."
  []
  (config/list-targets))

(defn load-target
  "Read, validate, and normalize `deploy/<target>/manifest.edn`.

  Throws `ex-info` with `:type :omkamra.dev.deploy.config/invalid-config` when
  the manifest is missing or violates a validation rule."
  [target]
  (config/load-target target))

(defn repo-status
  "Inspect the target's local Git checkout read-only.

  Reports existence, containment, valid-repo status, remote URL match, branch,
  cleanliness, ahead/behind counts, in-progress operations, and a `:problems`
  vector. Never throws for a missing or invalid checkout."
  [target]
  (core/repo-status (config/load-target target)))

(defn sync-repo!
  "Clone the checkout if missing, otherwise fast-forward it.

  Verifies containment, remote URL, branch, clean tree, and that no local
  commits are ahead, then `git fetch` and `git merge --ff-only`. Fails loudly on
  any violation."
  [target]
  (core/sync-repo! (config/load-target target)))

(defn build-app!
  "Compile `app-id` in Shadow release mode and assemble a complete static bundle.

  Builds into a fresh retained staging directory under
  `.dev/deploy-staging/<target>/`; does not touch the Git checkout. Returns a
  build report map with `:target`, `:app-id`, `:build-id`, `:staging-dir`,
  `:scripts`, `:files`, `:bytes`, and `:warnings`."
  [target app-id]
  (core/build-app! (config/load-target target) app-id))

(defn stage-app!
  "Build `app-id`, replace its checkout subdirectory, and refresh the landing page.

  Verifies read-only checkout preconditions (cloned, contained, remote URL,
  branch, no in-progress operation, clean tree, not ahead) without fetching.
  Returns a report map including `:warnings` and `:unpublished-apps`. Leaves the
  checkout dirty for `commit-and-push!`."
  [target app-id]
  (core/stage-app! (config/load-target target) app-id))

(defn stage-all!
  "Build every app in the target manifest, then replace all app directories.

  Every build succeeds before the checkout is mutated. Returns a report map
  including `:warnings` and `:unpublished-apps`."
  [target]
  (core/stage-all! (config/load-target target)))

(defn commit!
  "Stage only managed paths and commit locally; never fetches or pushes.

  Prepares a release commit in an environment without Git credentials.

  `opts` keys:

  - `:message` — commit message (default `\"Deploy all apps\"`);
  - `:paths` — explicit repo-relative managed paths; each is validated to stay
    inside the checkout and passed directly to `git add -A -- <paths...>`.

  When `:paths` is omitted, the manifest-derived defaults (every app path,
  `index.html`, and `.nojekyll` when applicable) are filtered to paths present
  in the working tree or index, so unpublished manifest entries never break
  `git add`. Returns `{:status :no-changes}` when nothing is staged."
  ([target] (commit! target {}))
  ([target opts]
   (core/commit! (config/load-target target) opts)))

(defn commit-and-push!
  "Stage only managed paths, commit if anything changed, and push (never forced).

  This is the remote operation; use `commit!` when no Git credentials are
  available. `opts` keys are the same as `commit!`."
  ([target] (commit-and-push! target {}))
  ([target opts]
   (core/commit-and-push! (config/load-target target) opts)))

(defn deploy-app!
  "Prepare one app for deployment; never touches the Git remote by default.

  Default (`:remote? false`): build and stage into the local checkout, leaving
  the working tree dirty — no clone, fetch, or push, so no Git credentials are
  needed. Review the staged site through `omkamra.dev.on-demand-http` at
  `/deploy/<target>/<app>/`, then `commit!` or a host-side commit and push.
  With `:remote? true`: `sync-repo!`, stage, and `commit-and-push!`.

  Supported `opts` keys: `:dry-run?` (build and render a preview landing page
  into staging only, leaving Git untouched), `:remote?`, and `:message`."
  ([target app-id] (deploy-app! target app-id {}))
  ([target app-id opts]
   (core/deploy-app! (config/load-target target) app-id opts)))

(defn deploy-all!
  "Prepare every app in the target manifest; never touches the Git remote by
  default.

  Same `opts` as `deploy-app!`."
  ([target] (deploy-all! target {}))
  ([target opts]
   (core/deploy-all! (config/load-target target) opts)))

