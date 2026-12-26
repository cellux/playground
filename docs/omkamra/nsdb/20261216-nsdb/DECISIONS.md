# Decisions

## Purpose

This file records the durable design decisions that shape the implementation of
`PLAN.md`. Decisions remain in force until explicitly superseded; changed
decisions are retained and linked to their superseding decision.

## D1 — Frame-tagged SHA-256 object identity

`nsdb` owns object IDs. An object ID is the string `"sha256:"` followed by the
lower-case hex SHA-256 of a type-framed byte sequence:

- a namespace-source blob is hashed over `"nsdb-blob-v1\n"` + the exact UTF-8
  source bytes;
- a structured object is hashed over `"nsdb-edn-v1\n"` + the canonical EDN
  bytes.

The blob and EDN frames differ, and every structured object also carries an
`:object/type` key, so the same bytes cannot be confused between object kinds.
`omkamra.nsdb.canonical` owns both the frame constants and the hashing, so all
backends produce identical IDs.

## D2 — Restricted deterministic canonical EDN

Structured objects are encoded as canonical EDN before hashing. The supported
domain is nil, booleans, strings, characters, keywords, symbols, integers
(`Long`/`Integer`/`Short`/`Byte`/`BigInteger`), doubles, `BigDecimal`, lists,
vectors, seqs, maps, and sets. Maps are ordered by the canonical encoding of
their keys and sets by the canonical encoding of their elements, so insertion
order does not affect the ID. Functions, streams, Java objects, records, atoms,
and other mutable runtime state are rejected with `:nsdb/unsupported-value`.
UTF-8 is the only text encoding.

## D3 — Low-level storage protocol, callback transactions

`omkamra.nsdb.backend/Backend` is deliberately storage-oriented: content-addressed
objects, named refs, working-tree rows, transactional execution, and close. It
does not expose SQLite connections or paths, and it does not know tree, commit,
or diff semantics. Reading a namespace tree or namespace source from a commit is
derived by the repository from stored structured objects and blobs, so an
arbitrary backend only has to persist bytes and refs. Transactions are
represented as a callback: the backend runs the supplied thunk atomically and the
thunk calls the ordinary protocol operations.

## D4 — SQLite single connection with serialized transactions

The SQLite backend keeps one JDBC connection, enables `journal_mode=WAL`,
`foreign_keys=ON`, and a busy timeout, and serializes access through a lock.
`with-transaction` runs a callback with autocommit disabled and commits or rolls
back as one unit; re-entrant calls on the same thread join the open transaction.
This is sufficient for a single self-hosted space and keeps object, commit, and
ref writes atomic. The schema is created if absent and its version is recorded.

## D5 — The working tree stores raw source text

The durable working tree maps a namespace symbol to its raw source text. Blobs
are created when a commit snapshots the working tree; editing a namespace does not
create orphaned blobs. Committing is the only operation that writes namespace
objects, and object writes are idempotent and deduplicated by ID.

## D6 — Structured tree and commit objects

A namespace tree is `{:object/type :nsdb/tree, :entries {namespace-symbol
blob-id}}`. Namespace symbols are used directly as canonical EDN symbol keys; the
logical identifier never leaks into a physical path. A commit is
`{:object/type :nsdb/commit, :tree tree-id, :parents [commit-id ...], :message
string, :author canonical-edn, :timestamp epoch-millis}`. `create-space`
automatically writes one empty initial commit and points `main` at it, so `main`
is always a valid ref even for an empty repository.

## D7 — Source views and logical SCI labels

`omkamra.nsdb.sci/source-provider` returns a function from namespace symbol to
`{:source text, :label label}`. The default view is the working tree; a commit ID
selects a historical view. A label is `"nsdb:<space-id>:<namespace>"` or
`"nsdb:<space-id>@<short-commit>:<namespace>"`, which gives SCI a stable logical
`:file` without imposing a filesystem path. `load-fn` adapts the provider to
SCI's contract and sets `:source` and `:file`; the provider validates that the
source's first form is an `ns` form naming the requested symbol.

## D8 — Public API shapes and error vocabulary

`omkamra.nsdb` is the discoverable facade. Mutable working-tree operations
(`write-namespace!`, `delete-namespace!`, `discard!`, `restore!`, `commit!`) are
separated from immutable commit/object reads (`read-namespace`, `namespace-tree`,
`namespace-source`, `history`, `head`). Failed operations throw `ex-info` whose
`:error` is a namespaced keyword such as `:nsdb/object-not-found`,
`:nsdb/object-conflict`, `:nsdb/space-not-found`, `:nsdb/namespace-not-found`,
`:nsdb/namespace-name-mismatch`, `:nsdb/invalid-source`, `:nsdb/stale-base`,
`:nsdb/dirty-working-tree`, or `:nsdb/unsupported-value`.

## D9 — Explicit force protection

`discard!` and `restore!` refuse to overwrite dirty working-tree content unless
called with `:force true`. `discard!` reverts one namespace to the `main` commit
(or deletes it when absent from `main`); `restore!` replaces the whole working
tree with a historical commit's tree and never moves `main`. After a restore the
working tree is dirty whenever it differs from `main`.
