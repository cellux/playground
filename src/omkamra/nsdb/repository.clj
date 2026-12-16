(ns omkamra.nsdb.repository
  "Space, working-tree, commit, history, and diff semantics over a `Backend`.

  The repository owns object IDs and decodes trees, commits, and namespace
  source from the bytes a backend stores. A `Space` binds a backend to the
  `main` ref; the working tree is durable mutable state that only `commit!`
  snapshots into immutable objects."
  (:require [clojure.edn :as edn]
            [clojure.set :as set]
            [omkamra.nsdb.backend :as backend]
            [omkamra.nsdb.canonical :as canonical]
            [omkamra.nsdb.error :as err])
  (:import (java.nio.charset StandardCharsets)
           (java.util UUID)))

(def ^:private main-ref
  :main)

(def ^:private tree-type
  :nsdb/tree)

(def ^:private commit-type
  :nsdb/commit)

(defrecord Space [backend ref])

(defn space?
  "True when `x` is an nsdb space handle."
  [x]
  (instance? Space x))

(defn validate-namespace
  "Return `namespace` when it is a non-blank symbol; otherwise throw."
  [namespace]
  (when-not (and (symbol? namespace) (seq (str namespace)))
    (throw (err/error :nsdb/invalid-namespace
                      "Namespace must be a non-empty symbol"
                      {:namespace namespace})))
  namespace)

;; ---------------------------------------------------------------------------
;; Object encoding
;; ---------------------------------------------------------------------------

(defn- put-edn!
  [backend value]
  (let [object-id (canonical/structured-object-id value)]
    (backend/put-object! backend object-id (canonical/canonical-bytes value))
    object-id))

(defn- read-edn
  [backend object-id]
  (edn/read-string
   (String. ^bytes (backend/read-object backend object-id) StandardCharsets/UTF_8)))

(defn- put-blob!
  [backend source]
  (let [object-id (canonical/source-object-id source)]
    (backend/put-object! backend object-id
                         (.getBytes ^String source StandardCharsets/UTF_8))
    object-id))

(defn- blob-source
  [backend object-id]
  (String. ^bytes (backend/read-object backend object-id) StandardCharsets/UTF_8))

(defn- put-tree!
  [backend entries]
  (put-edn! backend {:object/type tree-type
                     :entries entries}))

(defn- read-tree
  [backend object-id]
  (let [value (read-edn backend object-id)]
    (when-not (= tree-type (:object/type value))
      (throw (err/error :nsdb/invalid-object-type
                        "Expected a namespace tree object"
                        {:object-id object-id
                         :object-type (:object/type value)})))
    (:entries value)))

(defn- put-commit!
  [backend commit]
  (put-edn! backend {:object/type commit-type
                     :tree (:tree commit)
                     :parents (vec (:parents commit))
                     :message (:message commit)
                     :author (:author commit)
                     :timestamp (:timestamp commit)}))

(defn- read-commit*
  [backend object-id]
  (let [value (read-edn backend object-id)]
    (when-not (= commit-type (:object/type value))
      (throw (err/error :nsdb/invalid-object-type
                        "Expected a commit object"
                        {:object-id object-id
                         :object-type (:object/type value)})))
    (assoc value :id object-id)))

;; ---------------------------------------------------------------------------
;; Space lifecycle
;; ---------------------------------------------------------------------------

(defn space-id
  "Stable opaque identifier of `space`, created on first use."
  [space]
  (let [backend (:backend space)]
    (or (backend/read-meta backend "space-id")
        (let [id (str (UUID/randomUUID))]
          (backend/write-meta! backend "space-id" id)
          id))))

(defn create-space
  "Create the space in `backend` if absent and return its handle.

  A new space automatically receives one empty initial commit and points `main`
  at it. Creating an existing space leaves its history and working tree intact."
  [backend]
  (let [space (->Space backend main-ref)]
    (backend/with-transaction
      backend
      (fn []
        (space-id space)
        (when (nil? (backend/read-ref backend main-ref))
          (let [tree-id (put-tree! backend {})
                commit-id (put-commit!
                           backend
                           {:tree tree-id
                            :parents []
                            :message "Initial commit"
                            :author nil
                            :timestamp (System/currentTimeMillis)})]
            (backend/write-ref! backend main-ref commit-id)))))
    space))

(defn open-space
  "Return the handle of an existing space in `backend`.

  Throws `:nsdb/space-not-found` when no space (and therefore no `main` ref) has
  been created."
  [backend]
  (when (nil? (backend/read-ref backend main-ref))
    (throw (err/error :nsdb/space-not-found
                      "No space exists in this backend"
                      {})))
  (->Space backend main-ref))

(defn close-space
  "Release the backend resources held by `space`."
  [space]
  (backend/close-backend (:backend space))
  nil)

;; ---------------------------------------------------------------------------
;; Working tree
;; ---------------------------------------------------------------------------

(defn write-namespace!
  "Store `source` as the working-tree content of `namespace` and return it."
  [space namespace source]
  (validate-namespace namespace)
  (when-not (string? source)
    (throw (err/error :nsdb/invalid-source
                      "Namespace source must be a string"
                      {:namespace namespace})))
  (backend/write-working! (:backend space) namespace source)
  source)

(defn read-namespace
  "Return the working-tree source of `namespace`, or nil when absent."
  [space namespace]
  (validate-namespace namespace)
  (backend/read-working (:backend space) namespace))

(defn delete-namespace!
  "Remove `namespace` from the working tree; return true when a row was removed."
  [space namespace]
  (validate-namespace namespace)
  (backend/delete-working! (:backend space) namespace))

(defn namespaces
  "Return the working-tree namespace symbols, sorted."
  [space]
  (backend/list-working (:backend space)))

(defn- working-tree
  [backend]
  (into {}
        (map (fn [namespace]
               [namespace (backend/read-working backend namespace)]))
        (backend/list-working backend)))

;; ---------------------------------------------------------------------------
;; Commits, history, and historical reads
;; ---------------------------------------------------------------------------

(defn head
  "Return the commit ID `main` points at."
  [space]
  (backend/read-ref (:backend space) main-ref))

(defn read-commit
  "Return the decoded commit object for `commit-id`, including `:id`."
  [space commit-id]
  (read-commit* (:backend space) commit-id))

(defn namespace-tree
  "Return the `namespace -> source-object-ID` map of a commit.

  With no commit ID, use the current `main` head."
  ([space]
   (namespace-tree space (head space)))
  ([space commit-id]
   (read-tree (:backend space) (:tree (read-commit* (:backend space) commit-id)))))

(defn find-namespace-source
  "Return the source of `namespace` in `commit-id`, or nil when absent."
  [space commit-id namespace]
  (when-let [object-id (get (namespace-tree space commit-id) namespace)]
    (blob-source (:backend space) object-id)))

(defn namespace-source
  "Return the source of `namespace` in `commit-id`.

  Throws `:nsdb/namespace-not-found` when the commit does not contain it."
  [space commit-id namespace]
  (or (find-namespace-source space commit-id namespace)
      (throw (err/error :nsdb/namespace-not-found
                        "Namespace is not present in the commit"
                        {:namespace namespace
                         :commit commit-id}))))

(defn history
  "Return the commit history reachable from `main` as a vector.

  V1 follows the first parent of each commit, so the result is linear."
  ([space]
   (history space (head space)))
  ([space commit-id]
   (loop [id commit-id
          commits []]
     (if (nil? id)
       commits
       (let [commit (read-commit* (:backend space) id)]
         (recur (first (:parents commit)) (conj commits commit)))))))

;; ---------------------------------------------------------------------------
;; Status, diff, discard, and restore
;; ---------------------------------------------------------------------------

(defn- main-sources
  [space]
  (let [backend (:backend space)]
    (into {}
          (map (fn [[namespace object-id]]
                 [namespace (blob-source backend object-id)]))
          (namespace-tree space (head space)))))

(defn status
  "Compare the working tree with `main` and return added/modified/deleted sets."
  [space]
  (let [main (main-sources space)
        working (working-tree (:backend space))
        all (set/union (set (keys main)) (set (keys working)))
        added (sort (filter #(and (contains? working %) (not (contains? main %))) all))
        deleted (sort (filter #(and (contains? main %) (not (contains? working %))) all))
        modified (sort (filter #(and (contains? main %)
                                     (contains? working %)
                                     (not= (get main %) (get working %)))
                               all))]
    {:added (vec added)
     :modified (vec modified)
     :deleted (vec deleted)
     :clean? (and (empty? added) (empty? deleted) (empty? modified))}))

(defn diff
  "Return the working-tree change of `namespace` relative to `main`."
  [space namespace]
  (let [main (main-sources space)
        old (get main namespace)
        new (backend/read-working (:backend space) namespace)]
    {:namespace namespace
     :status (cond
               (and (nil? old) (nil? new)) :absent
               (and (nil? old) new) :added
               (and old (nil? new)) :deleted
               (= old new) :unchanged
               :else :modified)
     :old old
     :new new}))

(defn discard!
  "Revert `namespace` in the working tree to its `main` content.

  Refuses to overwrite dirty content unless `options` contains `:force true`."
  ([space namespace]
   (discard! space namespace {}))
  ([space namespace {:keys [force]}]
   (let [backend (:backend space)
         old (get (main-sources space) namespace)
         working (backend/read-working backend namespace)]
     (cond
       (= old working)
       {:namespace namespace :status :unchanged}

       (and (not force) (some? working))
       (throw (err/error :nsdb/dirty-working-tree
                         "Refusing to discard a dirty namespace without :force"
                         {:namespace namespace}))

       (nil? old)
       (do (backend/delete-working! backend namespace)
           {:namespace namespace :status :discarded})

       :else
       (do (backend/write-working! backend namespace old)
           {:namespace namespace :status :discarded})))))

(defn restore!
  "Replace the whole working tree with the namespace tree of `commit-id`.

  `main` is never moved; the result is dirty whenever the restored tree differs
  from `main`. Refuses to overwrite a dirty working tree unless `options`
  contains `:force true`."
  ([space commit-id]
   (restore! space commit-id {}))
  ([space commit-id {:keys [force]}]
   (let [backend (:backend space)
         current (status space)]
     (when (and (not force) (not (:clean? current)))
       (throw (err/error :nsdb/dirty-working-tree
                         "Refusing to restore over a dirty working tree without :force"
                         {:commit commit-id
                          :status current})))
     (let [entries (into {}
                         (map (fn [[namespace object-id]]
                                [namespace (blob-source backend object-id)]))
                         (namespace-tree space commit-id))]
       (backend/replace-working! backend entries)
       {:commit commit-id :restored (count entries)}))))

;; ---------------------------------------------------------------------------
;; Commit
;; ---------------------------------------------------------------------------

(defn commit!
  "Snapshot the complete working tree as a commit and advance `main`.

  `options` keys:

  - `:message`    commit message (defaults to the empty string);
  - `:author`     opaque canonical-EDN author metadata;
  - `:timestamp`  epoch millis (defaults to now);
  - `:expected-base` optional commit ID the caller believes `main` points at.
    When supplied and stale, the commit fails with `:nsdb/stale-base`.

  Object writes and the ref advance happen in one backend transaction."
  [space options]
  (let [backend (:backend space)
        {:keys [message author timestamp]
         :or {message ""
              timestamp (System/currentTimeMillis)}} options]
    (backend/with-transaction
      backend
      (fn []
        (let [current (backend/read-ref backend main-ref)
              base (if (contains? options :expected-base)
                     (:expected-base options)
                     current)]
          (when-not (= current base)
            (throw (err/error :nsdb/stale-base
                              "The space advanced beyond the expected base commit"
                              {:expected base
                               :actual current})))
          (let [tree (into {}
                           (map (fn [[namespace source]]
                                  [namespace (put-blob! backend source)]))
                           (working-tree backend))
                tree-id (put-tree! backend tree)
                commit-id (put-commit!
                           backend
                           {:tree tree-id
                            :parents (if current [current] [])
                            :message message
                            :author author
                            :timestamp timestamp})]
            (backend/write-ref! backend main-ref commit-id)
            (read-commit* backend commit-id)))))))
