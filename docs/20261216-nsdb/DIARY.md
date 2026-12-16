# Diary

## Purpose

This file is an append-only progress log for completed implementation phases.
The implementing agent appends one entry per completed phase and maintains a
closing handoff section.

## 2026-12-16 — Phase 1: Canonical EDN and object identity

Added `omkamra.nsdb.canonical`: deterministic canonical EDN for the supported
domain, deterministic map/set ordering, explicit rejection of unsupported
values, and frame-tagged SHA-256 object IDs (`nsdb-blob-v1` and `nsdb-edn-v1`)
with object-ID validation.

## 2026-12-16 — Phase 2: Backend protocol and error vocabulary

Added `omkamra.nsdb.backend` with the storage-oriented `Backend` protocol
(objects, refs, working rows, metadata, callback transactions, close) and
`omkamra.nsdb.error` with the `:error`-keyed structured error helpers.

## 2026-12-16 — Phase 3: SQLite backend

Added `omkamra.nsdb.sqlite` with `open-backend`, a four-table schema, WAL and
foreign keys, idempotent conflict-checked object writes, durable working-tree
rows and refs, and a serialized re-entrant callback transaction. Added
`src/omkamra/nsdb/sqlite_test.clj`, including durable reopen and rollback tests.

Note: next.jdbc returned table-qualified column keys (`:objects/content`) under
its default builder; the backend pins `rs/as-unqualified-maps` so column lookup
is stable.

## 2026-12-16 — Phase 4: Repository semantics

Added `omkamra.nsdb.repository`: space creation with an automatic empty initial
commit, durable working-tree operations, status/diff, force-protected
`discard!`/`restore!`, `commit!` with optimistic expected-base checking, linear
history, and historical tree/source reads. Added
`src/omkamra/nsdb/repository_test.clj`.

## 2026-12-16 — Phase 5: SCI integration

Added `omkamra.nsdb.sci`: source provider for the working tree or a selected
commit, namespace-declaration validation, SCI `:load-fn`, `sci-context`,
`evaluate`, and `require-namespace`. SCI wraps a failing load in its own
`:type :sci/error` exception, so `evaluate`/`require-namespace` unwrap and
rethrow the underlying structured nsdb error. Added
`src/omkamra/nsdb/sci_test.clj`, including the two-namespace SQLite-backed
require scenario.

## 2026-12-16 — Phase 6: Public facade and documentation

Added the `omkamra.nsdb` facade with documented wrappers, the project
`AGENTS.md` in `src/omkamra/nsdb/`, and `DECISIONS.md` D1–D9.

## 2026-12-16 — Phase 7: Verification and quality

Added `src/omkamra/nsdb/test_util.clj`. The suite runs 32 tests with 116
assertions in the development JVM and passes with 0 failures and 0 errors.
clj-kondo (with `--cache false`) and cljfmt check `src/omkamra/nsdb.clj` and
`src/omkamra/nsdb` cleanly.

R5 evidence: the determinism check was verified to fail under a temporary
REPL-only perturbation (rebinding `canonical-string` to `pr-str`) and to pass
again after restoration; no source file was changed.

## Handoff

V1 of `omkamra.nsdb` is implemented and verified against the `PLAN.md`
verification list. The remaining ownership task is to review the final diff —
in particular the new `org.xerial/sqlite-jdbc` dependency in `deps.edn` — and to
decide whether the project should expose an `omkamra.nsdb` entry in a
repository-wide discovery surface.
