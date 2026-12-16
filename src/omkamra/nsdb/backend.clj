(ns omkamra.nsdb.backend
  "Low-level, storage-oriented backend protocol for nsdb.

  A backend persists content-addressed objects, named refs, working-tree rows,
  and backend metadata, and it executes mutations atomically. It does not know
  tree, commit, diff, or SCI semantics; the repository derives those from the
  bytes a backend stores. The protocol never exposes a connection or a physical
  path, so a future Git adapter can implement it as well.")

(defprotocol Backend
  (put-object! [backend object-id content]
    "Store immutable `content` bytes under `object-id`.

    Writing is idempotent: the same ID with identical bytes succeeds, while the
    same ID with different bytes throws `:nsdb/object-conflict`. The object ID
    is validated and the ID is returned.")
  (object-exists? [backend object-id]
    "True when an object with `object-id` is stored. Validates the ID.")
  (read-object [backend object-id]
    "Return the bytes stored under `object-id`.

    Throws `:nsdb/object-not-found` when the object is absent and
    `:nsdb/invalid-object-id` for a malformed ID.")
  (read-ref [backend ref-name]
    "Return the commit ID the named ref points at, or nil when unset.")
  (write-ref! [backend ref-name commit-id]
    "Point the named ref at `commit-id` and return the commit ID.")
  (read-working [backend namespace]
    "Return the working-tree source text for `namespace`, or nil.")
  (write-working! [backend namespace source]
    "Store `source` as the working-tree content for `namespace`.")
  (delete-working! [backend namespace]
    "Remove `namespace` from the working tree; return true when a row was removed.")
  (list-working [backend]
    "Return the working-tree namespace symbols, sorted.")
  (replace-working! [backend entries]
    "Replace the whole working tree with the `namespace -> source` map `entries`.")
  (read-meta [backend key]
    "Return the backend-level string value stored under `key`, or nil.")
  (write-meta! [backend key value]
    "Store the backend-level string `value` under `key`.")
  (with-transaction [backend f]
    "Run thunk `f` as one atomic repository mutation and return its value.")
  (close-backend [backend]
    "Release any resources held by the backend."))
