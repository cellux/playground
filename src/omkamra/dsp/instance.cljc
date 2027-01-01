(ns omkamra.dsp.instance
  "The target-neutral lifecycle of a compiled process artifact (P3, P13d, D89).

  A compiled artifact is an immutable program shared by every caller; an
  *instance* is a mutable handle that owns its own persistent state and scratch.
  This namespace is that vocabulary — `process-instance?`, `create-instance`,
  `destroy!`, `invoke`, `process!`, `initialize!`, `reset!` — and it names no
  target: it drives the `:create-instance`/`:invoke`/`:invoke-context`/
  `:initialize`/`:reset`/`:destroy` the artifact itself carries, so the
  interpreter and the JVM run through it while a browser's own kernel does the
  same job its own way.

  It is a namespace of its own rather than part of the `omkamra.dsp` facade for
  one reason: the JVM host drives an instance in its own body, and it should not
  have to load the macro namespace — the definition forms, the SCI front end, the
  library registry — to do so. `omkamra.dsp` re-exports that vocabulary, so a
  caller that reaches the lifecycle through the facade still names one thing;
  `check-live!` is the shared holder check, public only so the JVM half can use
  it.

  The JVM target's raw `process-unchecked!` ABI is deliberately **not** here: it
  names a target, so it lives in `omkamra.dsp.targets.jvm`, and this namespace
  stays free of one.

  This namespace is portable (`.cljc`), but only the `:interpreter` target can
  use it synchronously in a browser: a JS or Wasm kernel's own entry points are
  asynchronous, so `omkamra.dsp.hosts.browser` drives those rather than this
  vocabulary. The region helpers below own the one host difference — a JVM
  primitive array against a `js/Float64Array`/`js/Float32Array`."
  (:refer-clojure :exclude [reset!])
  (:require [clojure.string :as str]))

(defn- make-region
  "A fresh f32 or f64 region of `length` in the host's own flat array type."
  [f64? length]
  #?(:clj (if f64? (double-array length) (float-array length))
     :cljs (if f64? (js/Float64Array. length) (js/Float32Array. length))))

#?(:clj
   (def ^:private real-region-classes
     "The primitive array classes a real-time JVM host hands in directly.

  Computed once at load, so `real-region?` allocates nothing to ask the
  question."
     [(class (double-array 0)) (class (float-array 0))]))

(defn- real-region?
  "True for a primitive float/double region the host built itself.

  A real-time host writes its regions in place, so the context may carry the
  region *itself* rather than the named values this adapter would flatten into
  one. Both are accepted; the difference is who owns the copy."
  [value]
  #?(:clj (boolean (some #(instance? % value) real-region-classes))
     :cljs (or (instance? js/Float64Array value)
               (instance? js/Float32Array value))))

(defn check-live!
  "Throw when a destroyed instance is used; otherwise return `holder`.

  A plain artifact has no lifecycle to check, so it passes through. This is
  public for the JVM half of the lifecycle, which validates a holder before the
  raw ABI."
  [holder]
  (when (and (:live? holder) (not (deref (:live? holder))))
    (throw (ex-info "this DSP process instance has been destroyed"
                    {:target (:target holder)})))
  holder)

(defn process-instance?
  "True when `value` is an independent instance from `create-instance`."
  [value]
  (boolean (:dsp/instance value)))

(defn create-instance
  "Create an independent process instance from a compiled process artifact.

  The artifact is an immutable program shared by every instance; an instance
  owns its persistent state and its scratch arena. `:interpreter` and `:jvm`
  artifacts reuse one compiled code object and allocate a fresh state region
  per instance, so instantiating never recompiles. Call `destroy!` when the
  instance is no longer needed; the artifact remains usable either way."
  [artifact]
  (when-not (= :process (:entry artifact))
    (throw (ex-info "only process artifacts can be instantiated"
                    {:entry (:entry artifact)})))
  (if-let [factory (:create-instance artifact)]
    (assoc (factory)
           :dsp/instance true
           :artifact artifact
           :target (:target artifact)
           :live? (atom true))
    (throw (ex-info "this DSP target does not support explicit process instances"
                    {:target (:target artifact)}))))

(defn destroy!
  "Release the persistent state owned by a process instance.

  The instance is unusable afterwards and further calls through it throw. A
  plain artifact owns its state for the artifact's lifetime and cannot be
  destroyed."
  [holder]
  (when-not (process-instance? holder)
    (throw (ex-info "destroy! expects an instance created by create-instance"
                    {:target (:target holder)})))
  (when (deref (:live? holder))
    (when-let [destroy (:destroy holder)]
      (destroy))
    (clojure.core/reset! (:live? holder) false))
  nil)

(defn invoke
  "Invoke a compiled artifact or instance through its target-specific adapter."
  [holder & args]
  (check-live! holder)
  (apply (:invoke holder) args))

(defn- lane-region
  "Flatten a `{lane-name values}` context map into the ABI's single lane region.

  The kernel sees one flat region with compile-time offsets; the host supplies
  one named sequence per lane. This is the whole of the impedance mismatch, and
  it costs one copy per call — a real-time host writes the region directly and
  skips this path, passing the region it already owns as `:lanes`."
  [artifact context]
  (let [abi (:abi artifact)
        lanes (:lanes abi)]
    (when (and (some :required? lanes) (nil? (:lanes context)))
      ;; A process with a mandatory (`:combine :replace`) lane has no valid block
      ;; without its region, so say that here rather than letting a backend report
      ;; an unknown buffer. A `:combine :add` lane is optional: an absent region
      ;; is built zeroed, so it reads as "no automation" and the scalar stands.
      (throw (ex-info "this DSP process declares per-frame lanes"
                      {:lanes (mapv :name lanes)})))
    (cond
      (empty? lanes) context
      ;; The region is already built: the host owns it and wrote it itself.
      (real-region? (:lanes context)) context
      :else
      (let [stride (long (:lane-stride abi))
            supplied (:lanes context)
            f64? (= :f64 (get-in abi [:precision]))
            region (make-region f64? (* stride (count lanes)))]
        (doseq [{:keys [name offset required?]} lanes]
          ;; The ABI names a lane with a symbol, as it does a control, but accept
          ;; the keyword spelling too: a key that silently missed would publish
          ;; zeros, which is the worst possible failure for automation.
          (let [values (or (get supplied name) (get supplied (keyword name)))]
            (when (and (nil? values) required?)
              (throw (ex-info "a DSP lane has no values for this block"
                              {:lane name :supplied (vec (keys supplied))})))
            (let [count (min (count values) stride)]
              (if f64?
                (let [^doubles target region]
                  (dotimes [index count]
                    (aset target (int (+ offset index)) (double (nth values index)))))
                (let [^floats target region]
                  (dotimes [index count]
                    (aset target (int (+ offset index)) (float (nth values index)))))))))
        (assoc context :lanes region)))))

(defn- shared-region
  "Flatten a `{:shared-name value}` context map into the ABI's `:shared` region.

  A shared control is block-rate, so a bare number is broadcast across its
  `:shared-stride` slice and a sequence is written as it comes — which is also
  what a host writing a per-frame *global* curve wants. The region is one for the
  whole pool, not one per voice (M5), so this is the copy that a real-time host
  skips by writing the region directly, passing the region it already owns as
  `:shared`."
  [artifact context]
  (let [abi (:abi artifact)
        shared (:shared abi)]
    (cond
      (empty? shared) context
      ;; The region is already built: the host owns it and wrote it itself.
      (real-region? (:shared context)) context
      :else
      (let [stride (long (:shared-stride abi))
            supplied (:shared context)
            f64? (= :f64 (get-in abi [:precision]))
            region (make-region f64? (* stride (count shared)))
            write! (if f64?
                     (fn [target at value]
                       (aset ^doubles target (int at) (double value)))
                     (fn [target at value]
                       (aset ^floats target (int at) (float value))))]
        (when (and supplied (not (map? supplied)))
          (throw (ex-info "a DSP shared region must be a map of control to value"
                          {:shared supplied})))
        (doseq [{:keys [name offset required?]} shared]
          ;; A control name is spelled as a symbol in the ABI; accept the keyword
          ;; spelling too, since a key that silently missed would publish zeros.
          (let [value (or (get supplied name) (get supplied (keyword name)))]
            (cond
              (nil? value)
              (when required?
                (throw (ex-info "a DSP shared control has no value for this block"
                                {:shared name :supplied (vec (keys supplied))})))

              (number? value)
              (dotimes [frame stride]
                (write! region (+ offset frame) value))

              :else
              (let [count (min (count value) stride)]
                (dotimes [index count]
                  (write! region (+ offset index) (nth value index)))))))
        (assoc context :shared region)))))

(defn process!
  "Execute a process artifact or instance with its explicit ABI context.

  The context supplies `:output`, `:frames`, `:sample-rate`, and a vector of
  `:controls` in ABI order, plus `:input` when the process declares an input
  port. Interpreter and JVM artifacts and instances expose this checked context
  adapter; generated JS/Wasm modules expose their target-native entry points
  through the same lifecycle vocabulary.

  `:lanes` carries a per-frame automation region (D28); `:shared` carries the
  pool-wide shared controls (M5). Either may be absent when the process declares
  none of that kind, may be a map of control name to values (this adapter then
  flattens it), or may be the region itself, for a host that already owns and
  writes one."
  [holder context]
  (let [artifact (or (:artifact holder) holder)]
    (when-not (= :process (:entry artifact))
      (throw (ex-info "only process artifacts have a process ABI"
                      {:entry (:entry artifact)})))
    (check-live! holder)
    (if-let [invoke-context (:invoke-context holder)]
      (invoke-context (shared-region artifact (lane-region artifact context)))
      (throw (ex-info "this DSP target does not expose an explicit process context adapter"
                      {:target (:target artifact)})))))

(defn initialize!
  "Initialize a process artifact or instance according to its lifecycle ABI."
  [holder]
  (let [artifact (or (:artifact holder) holder)]
    (when-not (= :process (:entry artifact))
      (throw (ex-info "only process artifacts have a process lifecycle"
                      {:entry (:entry artifact)})))
    (when-not (get-in artifact [:abi :lifecycle :init])
      (throw (ex-info "this DSP instance does not support initialization"
                      {:target (:target artifact)})))
    (check-live! holder)
    (if-let [initialize (:initialize holder)]
      (initialize)
      (throw (ex-info "this DSP target does not expose initialization"
                      {:target (:target artifact)})))))

(defn reset!
  "Reset the persistent state of a process artifact or instance.

  Each instance resets only its own state; resetting one instance never
  disturbs another."
  [holder]
  (let [artifact (or (:artifact holder) holder)]
    (when-not (= :process (:entry artifact))
      (throw (ex-info "only process artifacts have persistent state"
                      {:entry (:entry artifact)})))
    (when-not (get-in artifact [:abi :lifecycle :reset])
      (throw (ex-info "this DSP instance does not support reset"
                      {:target (:target artifact)})))
    (check-live! holder)
    (if-let [reset (:reset holder)]
      (reset)
      (throw (ex-info "this DSP target does not expose reset"
                      {:target (:target artifact)})))))

(defn read-exported
  "Read a process's exported special slots (D39, Ext 5) as a map from slot id to
  number.

  A definition's declared telemetry — plus any builtin special its body writes —
  occupies its leading state slots, in ascending-bit order, and the ABI's
  `:special-slots` says which id is which. The result is keyed by the id written
  in the declaration (`:order`, `:activity`) and holds the values as of the last
  `process!`; a process that exports nothing returns an empty map."
  [holder]
  (let [artifact (or (:artifact holder) holder)]
    (when-not (= :process (:entry artifact))
      (throw (ex-info "only process artifacts export slots"
                      {:entry (:entry artifact)}))))
  (check-live! holder)
  (if-let [read (:read-exported holder)]
    (read)
    (throw (ex-info "this DSP target does not expose exported slots"
                    {:target (:target holder)}))))

(defn set-data!
  "Upload a typed external data buffer to a process artifact or instance.

  `data-id` names a `:process {:data …}` entry (Ext 1) and `array` is the host's
  typed array — a primitive array on the JVM, a `Uint8Array`/`Int16Array`/… in a
  browser. The buffer is host-owned, element-indexed, and is never touched by
  `reset!`: it holds a loaded module's data, not the player's state. A target
  whose host cannot serve one says so rather than silently accepting it."
  [holder data-id array]
  (let [artifact (or (:artifact holder) holder)]
    (when-not (= :process (:entry artifact))
      (throw (ex-info "only process artifacts have data buffers"
                      {:entry (:entry artifact)}))))
  (check-live! holder)
  (if-let [set-data (:set-data holder)]
    (do (set-data data-id array) nil)
    (throw (ex-info "this DSP target does not expose data buffers"
                    {:target (:target holder)}))))

;; ---------------------------------------------------------------------------
;; Reading state by field path (§3.10)
;; ---------------------------------------------------------------------------
;;
;; A test (or a host) wants to ask a compiled process what a state slot holds —
;; `:voices.vib.phase`, the row counter — and the answer has to mean the same
;; thing whichever target is behind it. The ABI says both halves of that: `:state`
;; names every logical slot in arena order with its size, and `:records` says
;; which of them are records and how wide one record is. The two targets differ
;; only in where a logical offset lands — the interpreter's one flat array,
;; the compiled targets' typed arrays through `:state-layout` — and that
;; difference is decided once, at reader construction.

(defn- abi-of
  "The ABI of a compiled artifact or of an instance created from one."
  [holder]
  (or (:abi holder) (get-in holder [:artifact :abi])))

(defn- path-segments
  "A state field path as a vector of keywords: `:voices.vib.phase` and
  `'voices.vib.phase` are the same four-step path."
  [field]
  (mapv keyword (str/split (if (keyword? field) (clojure.core/name field) (str field))
                           #"\.")))

(defn record-offsets
  "The logical state offset of every named state slot of an artifact or instance.

  Keyed by the full dotted keyword path, so a nested record field keeps its
  shape: `:voices.vib.phase`, `:player.row`, `:counter`. A logical offset is the
  interpreter's flat arena index, which the compiled targets map through their
  `:state-layout`; a record array's field for record `n` is `offset + n`.

  The ABI's `:state` is the arena in logical order and a record's flat leaves sit
  in it in declaration order (`§3.1`), so an offset is the running sum of the
  slot sizes before it; the values deliberately do not carry the index the IR
  had, and recomputing it here keeps the ABI shape its consumers already assert."
  [holder]
  (loop [values (:state (abi-of holder))
         offset 0
         out {}]
    (if-let [{:keys [name size]} (first values)]
      (recur (rest values)
             (+ (long offset) (long (or size 1)))
             (assoc out (keyword (str name)) (long offset)))
      out)))

(defn- state-slot-paths
  "Per state slot, its path, offset, type and record/array shape.

  `:stride` is the number of elements one record owns of the slot: 1 for a
  scalar (or a record's scalar field), and the field's own element count for an
  array field inside a record array, so an element at record `n` is
  `offset + n * stride + element` (`§3.2`'s struct-of-arrays folding)."
  [abi]
  (let [records (into {} (map (fn [record]
                                [(first (path-segments (:name record))) record]))
                      (:records abi))]
    (loop [values (:state abi)
           offset 0
           out {}]
      (if-let [{:keys [name type size]} (first values)]
        (let [path (path-segments name)
              record (get records (first path))
              record-size (long (or (:size record) 1))
              slot-size (long (or size 1))
              array? (and record (> record-size 1))
              stride (if (and array? (> slot-size record-size))
                       (quot slot-size record-size)
                       1)]
          (recur (rest values)
                 (+ offset slot-size)
                 (assoc out path {:offset (long offset)
                                  :type type
                                  :array? (boolean array?)
                                  :stride stride})))
        out))))

#?(:clj
   (def ^:private object-array-class (class (object-array 0))))
#?(:clj
   (def ^:private float-array-class (class (float-array 0))))
#?(:clj
   (def ^:private double-array-class (class (double-array 0))))

(defn- flat-reader
  "The interpreter's state: one array, and a logical offset is its index.

  The arena is an `Object[]` unless every slot is a float, in which case the
  interpreter uses a primitive `float[]`/`double[]` (`§3.10` fix 1). The array
  class is read once here so a primitive `aget` is chosen with no reflection and
  no per-read dispatch."
  [state]
  #?(:clj
     (let [klass (class state)]
       (cond
         (= klass object-array-class)
         (fn [logical] (aget ^objects state (int (long logical))))
         (= klass float-array-class)
         (fn [logical] (aget ^floats state (int (long logical))))
         (= klass double-array-class)
         (fn [logical] (aget ^doubles state (int (long logical))))
         :else
         (throw (ex-info "this DSP target's state is not a readable arena"
                         {:state state}))))
     :cljs
     (fn [logical] (aget state (int logical)))))

#?(:clj
   (defn- layout-reader
     "A compiled target's state: one array per storage type, with `:entries`
  mapping a logical range to its storage array and offset.

  A `:boolean` slot is stored as an int (`§3.10` fix 2), so the reader returns
  `true`/`false` uniformly; the interpreter already holds booleans. The physical
  arrays are primitive and hinted, so no read reflects (`§3.10` fix 3)."
     [layout state]
     (let [entries (:entries layout)
           size (inc (long (reduce (fn [highest {:keys [state-index size]}]
                                     (max highest (+ (long (or state-index 0))
                                                     (long (or size 1)))))
                                   0 entries)))
           is-float (boolean-array size)
           is-boolean (boolean-array size)
           physical (long-array size)]
       (doseq [{:keys [state-index size storage index type]} entries
               element (range (long (or size 1)))]
         (let [logical (+ (long (or state-index 0)) (long element))]
           (aset is-float logical (= :float storage))
           (aset is-boolean logical (= :boolean type))
           (aset physical logical (+ (long (or index 0)) (long element)))))
       (let [floats (:float state)
             ints (:int state)
             f64? (= (class floats) double-array-class)
             read-int (fn [logical]
                        (let [value (aget ^ints ints (int (aget physical logical)))]
                          (if (aget is-boolean logical)
                            (not (zero? value))
                            value)))]
         (if f64?
           (fn [logical]
             (let [logical (int (long logical))]
               (if (aget is-float logical)
                 (aget ^doubles floats (int (aget physical logical)))
                 (read-int logical))))
           (fn [logical]
             (let [logical (int (long logical))]
               (if (aget is-float logical)
                 (aget ^floats floats (int (aget physical logical)))
                 (read-int logical)))))))))

(defn- logical-reader
  "The one-target difference: a logical offset to its value in `holder`'s state."
  [holder]
  #?(:clj
     (let [layout (:state-layout holder)]
       (if (and layout (:entries layout))
         (layout-reader layout (:state holder))
         (flat-reader (:state holder))))
     :cljs
     (flat-reader (:state holder))))

(defn state-reader
  "A reader for one artifact or instance's state, by field path.

  Returns a function of one, two or three arguments:

    (r :player.row)              ; a scalar state, or a single record's field
    (r :voices.vib.phase chn)    ; a record array's field (or nested struct field)
    (r :voices.taps chn elem)    ; an array field inside a record array

  The one-argument form reads element `0`; the two-argument form folds a record
  index, and the three-argument form an element within that record, exactly as
  `:records` lays one out (`offset + chn * stride + elem`). Lookup metadata is
  computed once here, so a read allocates nothing.

  `:interpreter` and `:jvm` artifacts and every instance of them are fully
  supported. A `:js`/`:wasm` module's state is not a JVM-style arena — a browser
  reads it through the target's own exports — so those are a page's business."
  [holder]
  (let [paths (state-slot-paths (abi-of holder))
        read (logical-reader holder)
        slot! (fn [field]
                (let [path (path-segments field)]
                  (or (get paths path)
                      (throw (ex-info "this DSP process has no such state field"
                                      {:field field
                                       :path path
                                       :known (vec (sort (map (fn [segments]
                                                                (str/join "."
                                                                          (map name segments)))
                                                              (keys paths))))})))))]
    (fn
      ([field]
       (read (:offset (slot! field))))
      ([field index]
       (let [{:keys [offset stride]} (slot! field)]
         (read (+ (long offset) (* (long index) (long stride))))))
      ([field index element]
       (let [{:keys [offset stride]} (slot! field)]
         (read (+ (long offset)
                  (* (long index) (long stride))
                  (long element))))))))
