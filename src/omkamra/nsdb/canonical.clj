(ns omkamra.nsdb.canonical
  "Deterministic canonical EDN encoding and content-addressed object IDs.

  `nsdb` owns object identity. Structured objects are serialized as canonical
  EDN before hashing, so every backend produces the same ID for the same value.
  The supported domain is deliberately restricted: functions, streams, Java
  objects, records, and other mutable runtime state are rejected."
  (:require [clojure.string :as str])
  (:import (java.nio.charset StandardCharsets)
           (java.security MessageDigest)))

(def ^:private blob-frame
  "Frame prefix hashed ahead of raw namespace-source bytes."
  (.getBytes "nsdb-blob-v1\n" StandardCharsets/UTF_8))

(def ^:private edn-frame
  "Frame prefix hashed ahead of canonical EDN bytes."
  (.getBytes "nsdb-edn-v1\n" StandardCharsets/UTF_8))

(def ^:private object-id-pattern
  #"sha256:[0-9a-f]{64}")

(declare encode*)

(defn- unsupported!
  [value]
  (throw (ex-info (str "Unsupported canonical EDN value: " (pr-str value))
                  {:error :nsdb/unsupported-value
                   :value value})))

(defn- scalar
  "Return the canonical text for a scalar `value`, or nil when `value` is not a
  supported scalar."
  [value]
  (cond
    (nil? value) "nil"
    (boolean? value) (if value "true" "false")
    (string? value) (pr-str value)
    (char? value) (pr-str value)
    (keyword? value) (pr-str value)
    (symbol? value) (pr-str value)
    (integer? value) (str value)
    (ratio? value) (pr-str value)
    (decimal? value) (pr-str value)
    (double? value) (if (or (Double/isNaN ^double value)
                            (Double/isInfinite ^double value))
                      (unsupported! value)
                      (pr-str value))
    :else nil))

(defn- map->canonical
  [value]
  (let [encoded (sort-by first
                         (map (fn [[k v]] [(encode* k) (encode* v)])
                              value))]
    (str "{"
         (str/join " " (map (fn [[k v]] (str k " " v)) encoded))
         "}")))

(defn- set->canonical
  [value]
  (str "#{"
       (str/join " " (sort (map encode* value)))
       "}"))

(defn- seq->canonical
  [open close value]
  (str open (str/join " " (map encode* value)) close))

(defn- encode*
  "Canonical EDN text for `value`."
  [value]
  (or (scalar value)
      (cond
        (record? value) (unsupported! value)
        (map? value) (map->canonical value)
        (set? value) (set->canonical value)
        (vector? value) (seq->canonical "[" "]" value)
        (seq? value) (seq->canonical "(" ")" value)
        :else (unsupported! value))))

(defn canonical-string
  "Return the canonical EDN text of `value`.

  Maps are ordered by the canonical text of their keys and sets by the canonical
  text of their elements, so insertion order never changes the result. Throw
  `ex-info` with `:error :nsdb/unsupported-value` for unsupported values."
  [value]
  (encode* value))

(defn canonical-bytes
  "Return the UTF-8 bytes of `(canonical-string value)`."
  ^bytes
  [value]
  (.getBytes ^String (canonical-string value) StandardCharsets/UTF_8))

(defn bytes->hex
  "Lower-case hex encoding of a byte array."
  ^String
  [^bytes bs]
  (let [sb (StringBuilder. (* 2 (alength bs)))]
    (dotimes [i (alength bs)]
      (.append sb (format "%02x" (bit-and (aget bs i) 0xff))))
    (str sb)))

(defn- sha256
  ^bytes
  [^bytes frame ^bytes content]
  (let [digest (MessageDigest/getInstance "SHA-256")]
    (.update digest frame)
    (.digest digest content)))

(defn bytes-object-id
  "Content-addressed object ID for raw blob `content`."
  ^String
  [^bytes content]
  (str "sha256:" (bytes->hex (sha256 blob-frame content))))

(defn source-object-id
  "Content-addressed object ID for namespace-source `source` text."
  ^String
  [source]
  (bytes-object-id (.getBytes ^String source StandardCharsets/UTF_8)))

(defn structured-object-id
  "Content-addressed object ID for the canonical EDN encoding of `value`."
  ^String
  [value]
  (str "sha256:" (bytes->hex (sha256 edn-frame (canonical-bytes value)))))

(defn object-id?
  "True when `x` is a well-formed nsdb object ID."
  [x]
  (and (string? x) (some? (re-matches object-id-pattern x))))

(defn validate-object-id
  "Return `id` when it is a well-formed object ID; otherwise throw."
  [id]
  (when-not (object-id? id)
    (throw (ex-info (str "Invalid nsdb object ID: " (pr-str id))
                    {:error :nsdb/invalid-object-id
                     :object-id id})))
  id)
