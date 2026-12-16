(ns omkamra.nsdb
  "Backend-independent content repository for Clojure namespaces.

  A space binds a durable working tree to immutable commit history through a
  `Backend`. Namespace source is the persisted unit: writing and reading a
  namespace in the working tree stays mutable, while `commit!` snapshots the
  whole working tree into content-addressed objects and advances `main`.
  `omkamra.nsdb.sqlite/open-backend` supplies the first backend.

  Start with the space lifecycle (`create-space`, `open-space`, `close-space`),
  then the mutable working-tree operations (`write-namespace!`,
  `read-namespace`, `namespaces`), the committing and history operations
  (`commit!`, `head`, `history`, `namespace-tree`, `namespace-source`), and the
  SCI operations (`evaluate`, `load-fn`, `source-provider`)."
  (:require [omkamra.nsdb.repository :as repo]
            [omkamra.nsdb.sci :as sci]))

;; ---------------------------------------------------------------------------
;; Space lifecycle
;; ---------------------------------------------------------------------------

(defn create-space
  "Create the space in `backend` if absent and return its handle.

  A new space automatically receives one empty initial commit, so `main` is
  always a valid ref. Creating an existing space is a no-op."
  [backend]
  (repo/create-space backend))

(defn open-space
  "Return the handle of an existing space in `backend`.

  Throws `:nsdb/space-not-found` when the backend holds no space."
  [backend]
  (repo/open-space backend))

(defn close-space
  "Release the backend resources held by `space`."
  [space]
  (repo/close-space space))

(defn space?
  "True when `x` is an nsdb space handle."
  [x]
  (repo/space? x))

;; ---------------------------------------------------------------------------
;; Working tree
;; ---------------------------------------------------------------------------

(defn write-namespace!
  "Store `source` as the working-tree content of `namespace` and return it."
  [space namespace source]
  (repo/write-namespace! space namespace source))

(defn read-namespace
  "Return the working-tree source of `namespace`, or nil when absent."
  [space namespace]
  (repo/read-namespace space namespace))

(defn delete-namespace!
  "Remove `namespace` from the working tree; return true when a row was removed."
  [space namespace]
  (repo/delete-namespace! space namespace))

(defn namespaces
  "Return the working-tree namespace symbols, sorted."
  [space]
  (repo/namespaces space))

;; ---------------------------------------------------------------------------
;; Commits, history, and historical reads
;; ---------------------------------------------------------------------------

(defn head
  "Return the commit ID `main` points at."
  [space]
  (repo/head space))

(defn read-commit
  "Return the decoded commit object for `commit-id`, including `:id`."
  [space commit-id]
  (repo/read-commit space commit-id))

(defn history
  "Return the commit history reachable from `main` as a vector.

  With an explicit `commit-id`, walk from that commit instead."
  ([space]
   (repo/history space))
  ([space commit-id]
   (repo/history space commit-id)))

(defn namespace-tree
  "Return the `namespace -> source-object-ID` map of a commit.

  With no commit ID, use the current `main` head."
  ([space]
   (repo/namespace-tree space))
  ([space commit-id]
   (repo/namespace-tree space commit-id)))

(defn find-namespace-source
  "Return the source of `namespace` in `commit-id`, or nil when absent."
  [space commit-id namespace]
  (repo/find-namespace-source space commit-id namespace))

(defn namespace-source
  "Return the source of `namespace` in `commit-id`.

  Throws `:nsdb/namespace-not-found` when the commit does not contain it."
  [space commit-id namespace]
  (repo/namespace-source space commit-id namespace))

;; ---------------------------------------------------------------------------
;; Status, diff, discard, and restore
;; ---------------------------------------------------------------------------

(defn status
  "Compare the working tree with `main`.

  Returns `:added`, `:modified`, `:deleted`, and `:clean?`."
  [space]
  (repo/status space))

(defn diff
  "Return the working-tree change of `namespace` relative to `main`.

  Returns `:namespace`, `:status`, `:old`, and `:new`."
  [space namespace]
  (repo/diff space namespace))

(defn discard!
  "Revert `namespace` in the working tree to its `main` content.

  Refuses to overwrite dirty content unless `options` contains `:force true`."
  ([space namespace]
   (repo/discard! space namespace))
  ([space namespace options]
   (repo/discard! space namespace options)))

(defn restore!
  "Replace the whole working tree with the namespace tree of `commit-id`.

  `main` is never moved. Refuses to overwrite a dirty working tree unless
  `options` contains `:force true`."
  ([space commit-id]
   (repo/restore! space commit-id))
  ([space commit-id options]
   (repo/restore! space commit-id options)))

;; ---------------------------------------------------------------------------
;; Commit
;; ---------------------------------------------------------------------------

(defn commit!
  "Snapshot the complete working tree as a commit and advance `main`.

  `options`: `:message`, `:author`, `:timestamp`, and an optional
  `:expected-base` commit ID for optimistic concurrency. A stale base throws
  `:nsdb/stale-base`. Object writes and the ref advance are atomic."
  [space options]
  (repo/commit! space options))

;; ---------------------------------------------------------------------------
;; SCI integration
;; ---------------------------------------------------------------------------

(defn source-provider
  "Return `(fn [namespace] -> {:source text :label label})` for `space`.

  `options` may select a historical view with `:commit`. Validates that the
  source declares the requested namespace."
  ([space]
   (sci/source-provider space))
  ([space options]
   (sci/source-provider space options)))

(defn load-fn
  "Return an SCI `:load-fn` reading namespace source from `space`."
  ([space]
   (sci/load-fn space))
  ([space options]
   (sci/load-fn space options)))

(defn sci-context
  "Create a fresh SCI context whose `:load-fn` reads from `space`."
  ([space]
   (sci/sci-context space))
  ([space options]
   (sci/sci-context space options)))

(defn evaluate
  "Evaluate `source` in a fresh SCI context backed by `space`.

  Ordinary `ns`/`require` forms load required namespaces from the same space."
  ([space source]
   (sci/evaluate space source))
  ([space source options]
   (sci/evaluate space source options)))

(defn require-namespace
  "Require `namespace` in a fresh SCI context backed by `space`."
  ([space namespace]
   (sci/require-namespace space namespace))
  ([space namespace options]
   (sci/require-namespace space namespace options)))
