(ns omkamra.dsp.kernels.pool-support
  "The scaffolding every voice and bus kernel shares (P10, M4/M5/M6).

  A voice kernel differs by world — the interpreter holds a state map, the JVM an
  insn instance, the browser a generated object or a Wasm instance — but the
  *description* of a pool is the same everywhere: how many handles a fused
  instance serves, which base control each handle's write lands in, which
  specials a handle publishes, the shape of the lane and shared regions, and
  where those regions sit in a generated process's argument list. That
  description is pure artifact and ABI data, so it is written once here rather
  than four times in four worlds.

  The instance itself is not shared: a world builds its own voice, because the
  instance *is* what differs. Only the values derived from the artifact live
  here, so each world keeps its own construction while reading the same data."
  (:require [omkamra.dsp.fusion :as fusion]
            [omkamra.dsp.kernels.regions :as regions]))

(defn fused-slots
  "How many handles one instance serves: `mapping`'s `:slots`, or one."
  [mapping]
  (long (or (:slots mapping) 1)))

(defn base-control-count
  "How many base controls the pool writes per voice: the fused interface's
  hoisted count when fused, else the process's own `control-count`."
  [mapping control-count]
  (if mapping (clojure.core/count (:hoisted mapping)) control-count))

(defn check-fusion!
  "Refuse a fused mapping whose slot count is not the process's call-site count.

  A fused instance holds one handle per call site (M6), so a mismatch would leave
  a slot with no partition of its own to reset. Returns nil; the caller has
  already computed `slots` through `fused-slots`; `partitions` is the process's
  call partitions, however the artifact names them."
  [partitions mapping slots]
  (when (and mapping (not= slots (clojure.core/count partitions)))
    (throw (ex-info (str "a fused voice's slot count must be the number of"
                         " call sites the process has, or a slot cannot be"
                         " reset on its own")
                    {:slots slots
                     :partitions (clojure.core/count partitions)}))))

(defn slot-rows
  "The base -> fused control table, one row per slot (M6).

  Row `slot`, position `position` holds the fused argument index the
  `position`-th base control the pool writes lands in. A plain kernel has one
  identity row, so the write path is the same loop either way. Each row is a
  vector of longs; a world that wants a primitive array converts once at
  construction."
  [mapping control-count]
  (if mapping
    (let [base-count (base-control-count mapping control-count)]
      (mapv (clojure.core/fn [slot]
              (mapv (clojure.core/fn [position]
                      (long (fusion/fused-position mapping slot position)))
                    (range base-count)))
            (range (fused-slots mapping))))
    [(vec (range control-count))]))

(defn partition-specials
  "Each call site's specials, one vector per slot (M6 seam 4).

  A fused handle publishes its own call partition's specials rather than the
  entry's, in ascending-bit order — the order `read-specials!` reports. A plain
  kernel ignores this. `partitions` is the process's call partitions."
  [partitions]
  (mapv (clojure.core/fn [partition]
          (vec (sort-by :bit (:specials partition))))
        partitions))

(defn region-shape
  "The lane and shared regions' strides, layouts, and sizes, from the ABI.

  The lane layout is the process's — lane `i` at `i * lane-stride` (D28) — but a
  lane *region* belongs to the voice, and a fused instance renders every slot in
  one call, so its one region holds `lane-slots` slices (F4). The shared region
  is the pool's, one broadcast copy read by every voice (M5), with the lane
  region's shape, so one stride and one addressing serve both.

  A bus kernel ignores `:lane-slots`/`:lane-region-size` and uses the rest
  unchanged."
  [abi]
  (let [lane-stride (long (or (:lane-stride abi) 0))
        lane-layout (regions/region-layout (:lanes abi))
        lane-count (clojure.core/count lane-layout)
        lane-slots (long (or (:lane-slots abi) 1))
        shared-stride (long (or (:shared-stride abi) 0))
        shared-layout (regions/region-layout (:shared abi))
        shared-count (clojure.core/count shared-layout)]
    {:lane-stride lane-stride
     :lane-layout lane-layout
     :lane-count lane-count
     :lane-slots lane-slots
     :lane-region-size (* lane-stride lane-count lane-slots)
     :shared-stride shared-stride
     :shared-layout shared-layout
     :shared-count shared-count}))

(defn argument-slots
  "Where a generated process's lane and shared regions sit in its argument list.

  `fixed` is how many fixed arguments precede the controls — three for a voice
  (output, frames, sample-rate), four for a bus (output, input, frames,
  sample-rate). A nil slot means the process has no such region. The generated
  argument array is sized so these indices are always in range."
  [fixed control-count lane-count shared-count]
  {:lane-slot (when (pos? lane-count) (+ fixed control-count))
   :shared-slot (when (pos? shared-count)
                  (+ fixed control-count (if (pos? lane-count) 1 0)))})
