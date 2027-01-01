(ns omkamra.dev.frontend
  "Discover and operate the project's on-demand Shadow CLJS frontend.

  Start here when an agent needs to inspect browser builds, check connected
  runtimes, synchronously recompile a running build, or evaluate CLJS in a
  connected page. Build watchers are started automatically by
  `omkamra.dev.on-demand-http` when a compatible page or asset is requested;
  this namespace intentionally does not expose a separate watch operation.
  `cljs-eval` through the Clojure nREPL is the normal evaluation path. When
  evaluation specifically requires browser-context JavaScript, use browser
  tooling and the connected page's Shadow client.

  This namespace is a lightweight facade. Implementations live in
  `omkamra.dev.frontend.shadow` and `omkamra.dev.frontend.browser-repl`."
  (:require [omkamra.dev.frontend.browser-repl :as browser-repl]
            [omkamra.dev.frontend.shadow :as shadow]))

(defn list-builds
  "Return all compatible registered browser build descriptors." []
  (shadow/list-builds))

(defn asset-builds
  "Return every registered build whose output is served as files.

  A page build is served for its page; a module build (`:target :esm`) for the
  module graph a worklet or worker loads directly."
  []
  (shadow/servable-builds))

(defn worker-running?
  "Return whether Shadow is watching `build`."
  [build]
  (shadow/worker-running? build))

(defn build-status
  "Return a compact, serializable compilation status for `build-or-namespace`.

  `:state` is `:not-started`, `:compiling`, `:ok`, or `:failed`; it is separate
  from `:watching?`. `:compiled` counts files in the latest compile, `:up-to-date?`
  is true when that compile had nothing to do, `:warnings` and `:error` are
  concise serializable data, and `:timestamp` is epoch millis. Never throws for
  an unwatched build; that is `{:state :not-started :watching? false}`."
  [build-or-namespace]
  (shadow/build-status build-or-namespace))

(defn recompile!
  "Synchronously recompile a **watched** Shadow build and return its status.

  Throws `ex-info` when the build is not watched or the compile fails (the
  failed status map is the `ex-data`); on success it returns the `build-status`
  map, distinguishing a fresh compile from `:up-to-date? true`."
  [build]
  (shadow/recompile! build))

(defn clean-build!
  "Delete a build's Shadow cache and `.dev/` output and reset its status.

  Does not start Shadow and does not rebuild; refuses unknown build ids and any
  path escaping `.shadow-cljs/builds/` or `.dev/`. Returns
  `{:build-id :stopped-watcher? :deleted-paths}`."
  [build-or-namespace]
  (shadow/clean-build! build-or-namespace))

(defn list-runtimes
  "List connected runtimes for all builds or one build."
  ([]
   (browser-repl/list-runtimes))
  ([build]
   (browser-repl/list-runtimes build)))

(defn cljs-eval
  "Evaluate CLJS source in a connected build/runtime."
  ([build source]
   (browser-repl/cljs-eval build source))
  ([build source options]
   (browser-repl/cljs-eval build source options)))
