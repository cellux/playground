---
playground-project: omkamra.nsdb
playground-description: Backend-independent, versioned content repository for Clojure namespaces with SQLite storage and SCI loading.
---

# `omkamra.nsdb`

Read an entrypoint namespace before exploring its implementation. Its public
functions are the discovery API, and their docstrings point to lower-level
namespaces when necessary.

## Feature discovery

- `omkamra.nsdb` — the facade: create/open/close a space, mutable working-tree
  operations, commits and history, status/diff/discard/restore, and SCI
  evaluation.
- `omkamra.nsdb.sqlite` — `open-backend`, the SQLite implementation of the
  backend protocol.
- `omkamra.nsdb.sci` — `source-provider`, `load-fn`, `sci-context`, `evaluate`,
  and `namespace-name`, the SCI integration.
- `omkamra.nsdb.repository` — space, commit, tree, and diff semantics over a
  backend; the layer behind the facade.
- `omkamra.nsdb.canonical` — canonical EDN encoding and content-addressed
  object IDs.
- `omkamra.nsdb.backend` — the low-level `Backend` protocol a store implements.
- `omkamra.nsdb.error` — structured `ex-info` errors keyed by `:error`.

When using an entrypoint through `clojure_eval`:

1. Require the namespace.
2. Inspect `(ns-publics 'the.namespace)`.
3. Inspect the `:doc` and `:arglists` metadata of the relevant Vars.
4. Treat that public documentation as the source of truth; inspect an
   implementation namespace only when it directs you there.

## Minimal usage

```clojure
(require '[omkamra.nsdb :as nsdb]
         '[omkamra.nsdb.sqlite :as sqlite])

(def backend (sqlite/open-backend "/tmp/space.db"))
(def space (nsdb/create-space backend))
(nsdb/write-namespace! space 'app.util "(ns app.util)\n(defn twice [x] (* 2 x))")
(nsdb/write-namespace! space 'app.main "(ns app.main (:require [app.util :as u]))\n(defn run [] (u/twice 21))")
(nsdb/commit! space {:message "initial"})
(nsdb/evaluate space "(require 'app.main) (app.main/run)") ; => 42
(nsdb/close-space space)
```

## Design documents

- `docs/20261216-nsdb/PLAN.md` — the milestone specification;
- `docs/20261216-nsdb/DECISIONS.md` — the durable design decisions;
- `docs/20261216-nsdb/PHASES.md` — the ordered implementation phases;
- `docs/20261216-nsdb/DIARY.md` — the progress log.

## Tests

Tests live beside the source as `*_test.clj` and run in the development JVM:

```clojure
(require 'omkamra.nsdb.canonical-test
         'omkamra.nsdb.sqlite-test
         'omkamra.nsdb.repository-test
         'omkamra.nsdb.sci-test)
(clojure.test/run-tests 'omkamra.nsdb.canonical-test
                        'omkamra.nsdb.sqlite-test
                        'omkamra.nsdb.repository-test
                        'omkamra.nsdb.sci-test)
```
