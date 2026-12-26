# Phases

## Purpose

This file turns `PLAN.md` into an ordered set of independently testable
implementation phases. Completed phases are not rewritten; progress notes and
temporary handoff details belong in `DIARY.md`.

## Phase 1 — Canonical EDN and object identity

Goal: a pure namespace that turns supported Clojure data into deterministic,
type-framed bytes and content-addressed object IDs.

Deliverables:

- `omkamra.nsdb.canonical` with canonical encoding for nil, booleans, strings,
  characters, keywords, symbols, integers, decimals, lists/vectors/seqs, maps,
  and sets;
- deterministic ordering of maps by encoded key and of sets by encoded element;
- explicit rejection of functions, streams, Java objects, records, and other
  unsupported values with a structured error;
- blob object IDs hashed from exact UTF-8 source bytes and structured object IDs
  hashed from canonical EDN, each under a distinct type frame;
- object-ID round-trip helpers (`object-id`, `object-kind`, hex validation).

Verification: identical values produce identical IDs; source bytes or object
kinds that differ produce distinct IDs; maps/sets inserted in different orders
produce identical IDs; unsupported values fail with `:nsdb/unsupported-value`.

**Status:** Complete.

## Phase 2 — Backend protocol and error vocabulary

Goal: a low-level, storage-oriented protocol that repository semantics can use
without knowing the store.

Deliverables:

- `omkamra.nsdb.backend` defining `Backend` with object read/write/exists,
  ref read/write, working-tree read/write/delete/list/replace, transactional
  execution, and close;
- structured errors in `omkamra.nsdb.error` with namespaced `:error` keys;
- constructor/validation helpers for object IDs and namespace symbols.

Verification: the protocol is satisfiable by a trivial in-memory stub; helper
validation rejects malformed object IDs and namespace symbols.

**Status:** Complete.

## Phase 3 — SQLite backend

Goal: a durable SQLite implementation of `Backend`.

Deliverables:

- `omkamra.nsdb.sqlite/open-backend` opening or creating a database file,
  applying the schema, and enabling WAL and foreign keys;
- idempotent, conflict-checked object writes; explicit missing-object errors;
- durable working-tree rows and generic named refs, with `main` created by the
  repository layer;
- a single-connection, serialized transaction implementation;
- `close-backend` releasing the connection.

Verification: write/read/delete survive close/reopen; duplicate identical writes
succeed; conflicting writes fail; a failed transaction rolls back.

**Status:** Complete.

## Phase 4 — Repository semantics

Goal: the space, working tree, commit, history, and diff model over a backend.

Deliverables:

- `omkamra.nsdb.repository` with `create-space`, `open-space`, `close-space`;
- working-tree operations `write-namespace!`, `read-namespace`,
  `delete-namespace!`, `namespaces`;
- `status`, `diff`, `discard!`, `restore!` with force protection;
- `commit!` with caller metadata and optimistic expected-base checking;
- `head`, `history`, `namespace-tree`, `namespace-source` over any commit;
- canonical tree/commit object encoding and the empty initial commit.

Verification: the full verification list in `PLAN.md` items 3–12 and 14–15,
exercised through the public facade.

**Status:** Complete.

## Phase 5 — SCI integration

Goal: ordinary `ns`/`require` in evaluated source loads from the space.

Deliverables:

- `omkamra.nsdb.sci` with `source-provider` (working tree by default, a selected
  commit optionally), `load-fn`, and `evaluate`;
- validation that source declares the requested namespace;
- structured errors for missing namespaces, namespace-identity mismatches, and
  invalid source.

Verification: `PLAN.md` item 13 — a two-namespace space evaluates an entry
namespace whose `require` is supplied by the SQLite-backed loader.

**Status:** Complete.

## Phase 6 — Public facade and documentation

Goal: a discoverable `omkamra.nsdb` entry point and a project `AGENTS.md`.

Deliverables:

- `omkamra.nsdb` re-exporting the repository and SCI operations with concise
  docstrings;
- `src/omkamra/nsdb/AGENTS.md` with the discovery frontmatter and a feature map;
- `DECISIONS.md` recording the durable choices.

Verification: an agent can start from `AGENTS.md`, require the facade, and
inspect public Var docstrings.

**Status:** Complete.

## Phase 7 — Verification and quality

Goal: prove the whole slice and keep it lint/format clean.

Deliverables:

- focused `clojure.test` namespaces for canonical, backend, repository, and SCI;
- all `PLAN.md` verification items covered;
- clj-kondo and cljfmt clean for the changed paths.

Verification: tests pass in the running dev JVM; clj-kondo and cljfmt report no
errors for `src/omkamra/nsdb*`.

**Status:** Complete.
