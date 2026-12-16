# `omkamra.nsdb` implementation plan

**Status:** Ready for implementation

## Purpose

Build a Clojure library, tentatively named `omkamra.nsdb`, that provides a
backend-independent content repository for Clojure namespaces. The library
will make a namespace hierarchy durable, versioned, and loadable by SCI while
keeping storage details behind a protocol. The first backend will be SQLite.

The library is the content/database foundation for a later Homebase
application. It is not the Homebase web application, editor, agent harness,
viewer system, or federation protocol.

## Product goal

A user should be able to create a space, edit namespace source text in a
durable working tree, commit the complete space to a Git-like history, close
and reopen it, and evaluate a namespace through SCI. When an evaluated
namespace uses Clojure `ns`/`require` declarations, SCI must load the required
namespace source from the same SQLite-backed space.

The smallest end-to-end success case is:

1. Create a SQLite-backed space.
2. Write at least two namespace sources into its working tree.
3. Have one namespace require and use the other.
4. Commit the complete working tree to `main`.
5. Close and reopen the space.
6. Evaluate the entry namespace through SCI and verify that its required
   namespace is supplied by the SQLite-backed SCI loader.

## Design decisions established during exploration

### Namespace source is the persisted unit

A namespace is stored as its complete raw Clojure source text. `nsdb` does not
persist individual Vars as independent source objects and does not attempt to
make SCI resolve missing Vars by consulting SQLite.

The source text is canonical for a namespace because it preserves formatting,
comments, metadata, reader syntax, and normal Clojure/SCI namespace semantics.
Parsing, top-level form indexes, Var indexes, editor locations, and diagnostics
may be derived later, but they are not the source of truth in v1.

### Normal Clojure namespace loading

Namespace dependencies use ordinary Clojure `ns`/`require` forms. SCI is
configured with a namespace `:load-fn` that receives a namespace symbol,
retrieves the corresponding source from the space's SQLite-backed working
tree, and returns source in the form SCI expects. `nsdb` will not replace the
ordinary evaluator's symbol resolver, `resolve`, or `var-get` to implement
Var-level SQLite lookup.

### Complete snapshots with Git-like deduplication

A commit represents the complete namespace tree of a space, not a dependency
closure. Content-addressed objects allow unchanged namespace source to be
reused across commits. A conceptual snapshot maps namespace symbols to source
object IDs; a commit points to that snapshot and its parent commit(s).

Git-like behavior is sufficient; compatibility with Git's wire format or
object format is not required in v1. The architecture should nevertheless
allow a future Git repository adapter.

### Durable working tree

Each space has a durable mutable working tree. Saving namespace source updates
the working tree in the backend, analogous to saving a file in a Git working
tree. `commit` snapshots the entire working tree.

There is no staging/index layer in v1. The repository and working-tree
abstractions must remain separate so staging can be added later as a mapping
between working-tree content and a proposed commit tree.

### Refs and branch scope

The repository exposes a generic named-ref model internally, with `main` as
the only branch in v1. The architecture must not bake `main` into object or
commit semantics, so additional branches can be added later.

There are no branch creation, branch checkout, merge, or conflict-resolution
features in v1. The only historical working-tree transition is the explicit,
force-protected restore operation described below; it does not move `main`.

### Backend boundary

The backend protocol is low-level and storage-oriented. It should provide
operations for content-addressed objects, refs, durable working-tree state,
and atomic transactions. `nsdb` owns repository semantics and object IDs; a
backend supplies persistence.

Namespace symbols are the logical identifiers used by `nsdb`. Physical path
conventions—such as translating `homebase.world` to
`homebase/world.clj`—belong to a backend adapter and must not leak into the
core library. This allows a future Git backend to choose its own path layout.

### Initialization, history, and working-tree recovery

Creating a space automatically creates an empty initial commit and points the
`main` ref at it. `main` is therefore always a valid ref to a commit, including
for an empty repository.

V1 supports historical access: callers can inspect a commit's complete
namespace tree, read a namespace source from any commit, and restore the
working tree to a selected commit. Restoring a historical commit changes only
the working tree; it does not move `main`, and the result is dirty when it
differs from `main`. Status and namespace-level source diffs are available
relative to `main`. Destructive discard and restore operations refuse to run
against dirty working-tree content unless an explicit force option is supplied.
Moving `main` backward to a historical commit is deferred until branch
semantics exist.

### Object identity and serialization

`nsdb` owns object IDs. Namespace source blobs are hashed from their exact
UTF-8 source bytes. Structured objects such as namespace trees and commits are
serialized as deterministic canonical EDN, including deterministic ordering of
maps and sets, before hashing. The hash algorithm and object framing must be
specified in one place so all backends produce the same IDs.

A structured object must include enough type information to prevent the same
bytes used as different object kinds from being confused. The canonical EDN
domain is intentionally restricted in v1: maps and sets have deterministic
ordering, while unsupported values such as functions, streams, Java objects,
and mutable runtime state are rejected. Commit metadata is also restricted to
canonical EDN data. The exact canonical EDN implementation and object framing
are implementation work, but must be covered by deterministic hashing tests.

### Atomic repository mutations

The backend must provide a transaction or equivalent atomic update operation.
A commit must not expose a partially written repository state: object writes,
commit creation, and advancement of the selected ref must succeed or fail as
one repository mutation.

Commit author identity is opaque caller-provided metadata. `nsdb` records
commit message, author metadata, timestamp, parent information, and root
snapshot information, but does not define users, authentication, or trust.

Object writes are idempotent: writing an existing object ID succeeds only when
the stored bytes match; a conflicting write fails. Missing objects and other
integrity failures are explicit errors.

Commit creation uses optimistic concurrency. The commit records the expected
current `main` commit, and the backend advances the ref only if it still points
to that commit. A stale base produces a concurrent-update error rather than
silently overwriting newer work. SQLite transaction locking protects the
compare-and-swap mutation.

## Proposed logical model

The implementation should distinguish the following concepts:

- **Namespace source:** a logical namespace symbol and its raw source text.
- **Content object:** an immutable content-addressed object, initially at least
  a namespace-source object and structured tree/commit objects.
- **Snapshot/tree:** a complete mapping from namespace symbols to source object
  IDs.
- **Commit:** immutable metadata containing a root snapshot ID, parent commit
  IDs, author metadata, message, and timestamp.
- **Ref:** a mutable named pointer to a commit, with `main` as the initial ref.
- **Working tree:** a durable mutable mapping from namespace symbols to source
  text, independent from immutable repository objects.
- **Space/repository handle:** the unit that binds a backend, refs, working
  tree, and SCI source provider.

The SQLite schema should be designed around these logical concepts rather than
around editor-specific rows or a per-Var namespace index. Exact table names and
column layout should be chosen during implementation after checking the
repository's dependency and SQLite conventions.

## Backend protocol responsibilities

The protocol should make it possible for `nsdb` to implement its semantics
without knowing whether persistence is SQLite, Git, or another store. At a
minimum, its capability surface needs to cover:

- opening or creating a repository/space;
- reading and writing immutable objects by `nsdb` object ID;
- checking whether an object already exists, enabling deduplication;
- reading and updating named refs;
- reading, writing, deleting, and enumerating working-tree namespace content;
- reading namespace trees and namespace source from arbitrary commits;
- reporting enough working-tree state for status, diffs, and dirty checks;
- restoring working-tree content from a selected commit;
- executing repository mutations transactionally;
- closing or releasing backend resources when required.

The protocol should make invalid object IDs, missing refs, duplicate object
writes, and failed transactions explicit errors. It should not expose SQLite
connections or filesystem paths to callers.

## Core operations to design

The public API should cover the v1 vertical slice without committing the API to
future Homebase concerns. Candidate operations include:

- create/open a space;
- read one namespace from the working tree;
- write or delete one namespace in the working tree;
- enumerate working-tree namespaces;
- inspect the current `main` ref and commit history;
- read a namespace tree or namespace source from any commit;
- report working-tree changes and namespace-level source diffs relative to
  `main`;
- discard or restore working-tree content, with explicit force protection;
  restoring a historical commit leaves `main` unchanged;
- commit all working-tree content with caller-provided metadata and an
  optimistic expected-base check;
- provide an SCI namespace source provider or `:load-fn` for a space;
- load/evaluate source through SCI, with `require` backed by the space.

Names and exact argument shapes should be settled from the repository's Clojure
style and tested as public API. The API should distinguish mutable working-tree
operations from immutable commit/object operations.

## SCI integration behavior

`nsdb` should provide a namespace source provider or SCI `:load-fn`; it should
not own the lifecycle of a long-lived SCI evaluation session. A caller may
create a fresh context for each evaluation or use a separate reload library
that manages a persistent context.

The source provider should:

1. receive a namespace symbol;
2. retrieve that namespace's source from the selected source view, which is the
   working tree by default and may later be a selected commit;
3. validate that the source declares the requested namespace;
4. return the source and a useful logical source label to SCI;
5. allow ordinary `ns`/`require` forms to trigger recursive namespace loading;
6. surface missing namespaces, namespace-identity mismatches, and
   source/evaluation failures as structured, diagnosable errors.

A clj-reload-like operation is outside `nsdb` v1. A separate library may use
this provider, status information, and namespace declarations to manage SCI
contexts, detect changed namespaces, and reload dependents.

## SQLite backend goals

The first backend should provide durable storage in SQLite suitable for a
single self-hosted space. It should support:

- reopening a space without losing working-tree edits or history;
- object deduplication when identical namespace source or structured objects
  occur in multiple commits;
- atomic commit mutations;
- one `main` ref while preserving the generic ref model;
- reliable enumeration and lookup by namespace symbol;
- clear behavior for an empty/new space.

SQLite-specific details such as WAL mode, connection lifecycle, migrations,
foreign keys, and busy/locking policy should be selected during implementation
and documented if they affect the backend contract.

## Explicit v1 non-goals

The initial implementation should not include:

- individual Var objects as the persisted source unit;
- inferred Var dependency graphs;
- custom SCI symbol-resolution hooks or a fork of SCI;
- clj-reload-like SCI context management or dependent reload orchestration;
- a staging/index area;
- multiple branches or branch checkout between branches;
- moving `main` backward as a branch-reset operation;
- merge, rebase, PR, or conflict-resolution workflows;
- cross-homebase federation or remote object transfer;
- CodeMirror integration;
- web UI, live viewers, 3D rendering, databases-as-artifacts, or agent tools;
- authentication, authorization, user identity, or cryptographic signing;
- Git protocol or Git object-format compatibility.

The design must leave room for these later features without making them part of
the first implementation contract.

## Verification expectations

The implementation should include tests for at least:

1. deterministic object IDs for identical source and structured values;
2. distinct IDs when source bytes or object kinds differ;
3. object deduplication across repeated commits;
4. creation and reopening of a SQLite space with an automatically created
   empty initial commit;
5. durable write/read/delete behavior for working-tree namespaces;
6. a commit that snapshots the complete working tree and advances `main`;
7. commit history and parent linkage;
8. atomic failure behavior for a commit mutation;
9. preservation of dirty working-tree content across close/reopen;
10. status, namespace-level diff, discard, historical restore, and
    force-protection behavior;
11. historical namespace-tree and source reads;
12. stale-base rejection under optimistic concurrency;
13. the end-to-end two-namespace SCI scenario where `require` loads the
    referenced namespace from SQLite;
14. useful errors for missing namespaces, invalid source, and namespace-name
    mismatches;
15. conformance of the SQLite backend to the backend protocol.

Tests should exercise public library behavior rather than SQLite internals
where possible. Backend-specific tests should verify persistence and
transaction behavior directly.

## Open implementation questions

These are deliberately left for implementation analysis rather than silently
chosen in this initial plan:

- exact canonical EDN encoder and object framing;
- exact protocol names and whether transactions are represented as a callback,
  explicit transaction handle, or another abstraction;
- whether the working tree stores raw text directly or stores a mutable pointer
  to a working object while preserving the same observable behavior;
- how a namespace symbol is encoded inside canonical structured objects;
- how source labels are presented to SCI without imposing filesystem paths;
- SQLite driver, migration, connection, and locking conventions in this repo;
- exact public shapes for status, diff, restore, and optimistic commit errors.

The implementation should resolve these details before code is written, with
durable choices recorded in `DECISIONS.md` after the plan receives final
review.
