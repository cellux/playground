(ns omkamra.dsp.tests.wasm
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [omkamra.dsp :as dsp]
            [omkamra.dsp.harness.fixtures :refer [call-fixture-arena
                                                  call-fixture-inlined
                                                  call-fixture-nested one-pole
                                                  shared-gain]]
            [omkamra.dsp.targets.wasm :as wasm-backend]))

(deftest wasm-backend-emits-wat-and-abi
  (let [{:keys [wat memory exports] :as artifact}
        (dsp/compile one-pole {:target :wasm :entry :process})]
    (is (= :wasm (:target artifact)))
    ;; One canonical shape (P14): the layout lives once, in `:memory`, through
    ;; `:regions`; the redundant `:module`/`:metadata`/`:wasm-abi` copies and the
    ;; flat `:input-offset`/`:output-offset`/`:lanes-offset` keys are gone.
    (is (= [:memory :init :reset :process] exports))
    (is (not (contains? artifact :module)))
    (is (not (contains? artifact :metadata)))
    (is (not (contains? artifact :wasm-abi)))
    (is (not (contains? memory :input-offset)))
    (is (not (contains? memory :output-offset)))
    (is (not (contains? memory :lanes-offset)))
    (is (= {:page-size 65536
            :initial-pages 1
            :element-type :f32
            :element-bytes 4
            :alignment 4
            :frame-capacity 1024
            :channel-stride 4096
            :required-bytes 8196}
           (select-keys memory [:page-size :initial-pages :element-type
                                :element-bytes :alignment :frame-capacity
                                :channel-stride :required-bytes])))
    (is (= {:offset 0 :channels 1 :frame-capacity 1024 :bytes 4096
            :alignment 4 :storage :linear-memory}
           (get-in memory [:regions :input])))
    (is (= {:offset 4096 :channels 1 :frame-capacity 1024 :bytes 4096
            :alignment 4 :storage :linear-memory}
           (get-in memory [:regions :output])))
    (is (= {:alignment 4 :storage :linear-memory :offset 8192 :bytes 4 :count 1}
           (get-in memory [:regions :state])))
    (is (= :linear-memory (:state-storage artifact)))
    (is (str/starts-with? wat "(module "))
    (is (str/includes? wat "(export \"init\")"))
    (is (str/includes? wat "(export \"reset\")"))
    (is (str/includes? wat "(export \"process\")"))
    (is (str/includes? wat "(f32.store (i32.const 8192)"))))

(deftest wasm-backend-calls-definitions-instead-of-copying-them
  ;; D47 stage 4. The IR keeps a call graph for this target now, and the module
  ;; emits one function per retained definition — taking the partition base it is
  ;; handed and addressing its own state relative to it — and calls it with that
  ;; base, the two context values, and the arguments.
  (let [artifact (dsp/compile (var-get #'call-fixture-arena)
                              {:target :wasm :entry :process :precision :f32})
        wat (:wat artifact)]
    (is (= 2 (count (:definitions (:ir artifact)))))
    (is (str/includes? wat "(func $dsp_fn0_"))
    (is (str/includes? wat "(param $__dsp_base i32)"))
    (is (re-find #"\(call \$dsp_fn0_[A-Za-z0-9_]+ \(i32\.const 8196\) \(local\.get \$frames\) \(local\.get \$sampleRate\)"
                 wat)
        "the first `accumulate` site passes its partition's byte offset")
    (is (str/includes? wat "(f32.load (local.get $__dsp_base))")
        "the callee addresses state relative to the base it was handed"))
  (testing "a callee derives a nested partition's base from the base it was handed"
    (let [wat (:wat (dsp/compile (var-get #'call-fixture-nested)
                                 {:target :wasm :entry :process :precision :f32}))]
      (is (str/includes? wat "(i32.add (local.get $__dsp_base) (i32.const 4))"))))
  (testing "an `^:inline` callee is copied instead, so no function is emitted"
    (let [artifact (dsp/compile (var-get #'call-fixture-inlined)
                                {:target :wasm :entry :process :precision :f32})]
      (is (empty? (:definitions (:ir artifact))))
      (is (not (str/includes? (:wat artifact) "$dsp_fn"))))))

(deftest wasm-f64-artifact-emits-physical-layout
  (let [artifact (dsp/compile one-pole {:target :wasm
                                        :entry :process
                                        :precision :f64})]
    (is (str/includes? (:wat artifact) "f64.load"))
    (is (str/includes? (:wat artifact) "f64.store"))
    (is (= :f64 (get-in artifact [:memory :element-type])))
    (is (= 8 (get-in artifact [:memory :element-bytes])))
    ;; Capacity is a frame count, so f64 holds as many frames as f32 (P12); its
    ;; channel stride is twice as wide because its elements are.
    (is (= 1024 (get-in artifact [:memory :frame-capacity])))
    (is (= 8192 (get-in artifact [:memory :channel-stride])))
    (is (= {:format :wasm :source :wat :generator :browser-wabt :version "1.0.39"
            :bytes nil}
           (:binary artifact)))))

(deftest the-recorded-wasm-assembler-is-the-pinned-one
  ;; A Wasm artifact names the step that assembles it (D73) rather than carrying
  ;; bytes, so the name and version are part of the artifact's contract: the browser
  ;; loads the `wabt` pin from `package.json`, and an artifact that claimed a
  ;; different toolchain would describe a tool nobody has. Read the pin from its one
  ;; home rather than restating it, so the two can only agree.
  (let [package (slurp "package.json")
        version (second (re-find #"\"wabt\"\s*:\s*\"([^\"]+)\"" package))]
    (is (some? version) "package.json pins a wabt version")
    (is (= {:generator :browser-wabt :version version}
           (select-keys (:binary (dsp/compile one-pole {:target :wasm
                                                        :entry :process}))
                        [:generator :version])))))

(deftest wasm-lowers-loop-control
  (let [definition {:dsp/kind :function
                    :name 'wasm-loop-control
                    :params [{:name 'sample :type :float}
                             {:name 'limit :type :int}]
                    :process {:input :sample
                              :controls [{:name :limit :type :int}]}
                    :body ['(let [index 0
                                  total sample]
                              (do
                                (while (< index limit)
                                  (do
                                    (set! index (+ index 1))
                                    (if (= index 2)
                                      (continue)
                                      (if (= index 4)
                                        (break)
                                        (set! total (+ total 1.0))))))
                                total))]}
        wasm (dsp/compile definition {:target :wasm :entry :process})]
    (is (str/includes? (:wat wasm) "$source-loop-1"))
    (is (str/includes? (:wat wasm) "$source-loop-done-1"))
    (is (str/includes? (:wat wasm) "(br $source-loop-1)"))
    (is (str/includes? (:wat wasm) "(br $source-loop-done-1)"))))

(deftest bounded-process-loops-are-lowered-across-native-targets
  (let [definition {:dsp/kind :function
                    :name 'bounded-process-loop
                    :params [{:name 'sample :type :float}
                             {:name 'limit :type :int}]
                    :process {:input :sample
                              :controls [{:name :limit :type :int}]}
                    :return-type :float
                    :body ['(let [index 0
                                  total sample]
                              (do
                                (while (< index limit)
                                  (do
                                    (set! index (+ index 1))
                                    (set! total (+ total 1.0)))
                                  {:max-iterations 2})
                                total))]}
        interpreter (dsp/compile definition {:target :interpreter :entry :process})
        jvm (dsp/compile definition {:target :jvm :entry :process})
        wasm (dsp/compile definition {:target :wasm :entry :process})
        process! (fn [artifact limit]
                   (let [input (float-array [1.0])
                         output (float-array 1)]
                     (dsp/process! artifact {:input input :output output :frames 1
                                             :controls [limit]})
                     (aget output 0)))]
    (is (= 2.0 (process! interpreter 1)))
    (is (= 2.0 (process! jvm 1)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"loop exceeded its iteration bound"
                          (process! interpreter 3)))
    (is (thrown-with-msg? IllegalStateException
                          #"loop exceeded its iteration bound"
                          (process! jvm 3)))
    (is (str/includes? (:wat wasm) "$source-loop-count-1"))
    (is (str/includes? (:wat wasm) "(unreachable)"))
    (let [f64-wasm (dsp/compile definition {:target :wasm :entry :process
                                            :precision :f64})
          f64-jvm (dsp/compile definition {:target :jvm :entry :process
                                           :precision :f64})
          input (double-array [1.0])
          output (double-array 1)]
      (is (str/includes? (:wat f64-wasm) "(local $source-loop-count-1 i32)"))
      (is (str/includes? (:wat f64-wasm) "(f64.const 1.0)"))
      (dsp/process! f64-jvm {:input input :output output :frames 1 :controls [1]})
      (is (= 2.0 (aget output 0)))
      (is (thrown-with-msg? IllegalStateException
                            #"loop exceeded its iteration bound"
                            (dsp/process! f64-jvm {:input input :output output
                                                   :frames 1 :controls [3]}))))))

(deftest wasm-backend-emits-the-shared-region
  ;; A shared control is read from one region the *pool* owns, rather than from
  ;; this instance's control storage, so Wasm takes the region's address and
  ;; reads its own linear memory at a compile-time slice (M5). The region is the
  ;; lane region's shape and sits right after it.
  (let [{:keys [wat abi memory]} (dsp/compile shared-gain {:target :wasm
                                                           :entry :process})]
    (testing "the ABI reports one shared control and no scalar control"
      (is (= [] (mapv :name (:controls abi))))
      (is (= '[amount] (mapv :name (:shared abi))))
      (is (= 1024 (:shared-stride abi)))
      (is (= 1024 (:lane-stride abi)) "one stride for both regions"))
    (testing "the process takes the region's address and reads it"
      (is (str/includes? wat "(param $shared i32)"))
      (is (str/includes? wat "local.get $shared")))
    (testing "the layout gives the region a slice of its own"
      (is (= {:offset 8192 :channels 1 :frame-capacity 1024 :bytes 4096
              :alignment 4 :storage :linear-memory}
             (get-in memory [:regions :shared])))
      (is (= 12288 (:required-bytes memory))
          "input, output and the shared region; this voice has no state")
      (is (= 12288 (get-in memory [:regions :state :offset]))
          "state starts after the shared region"))))

(deftest wasm-layout-follows-the-declared-frame-capacity
  ;; P12. This target used to derive its capacity from a fixed 4096-byte channel
  ;; stride, which nothing else shared: the IR's `:frame-capacity` was ignored
  ;; here, and f64 silently held half the frames f32 did. Capacity is now declared
  ;; once, in frames, and the ABI, the emitted addressing, and the IR have to agree.
  (doseq [precision [:f32 :f64]
          capacity [nil 256 2048]]
    (let [artifact (dsp/compile one-pole
                                (cond-> {:target :wasm :entry :process
                                         :precision precision}
                                  capacity (assoc :frame-capacity capacity)))
          memory (:memory artifact)
          expected (long (or capacity 1024))
          element-bytes (if (= :f64 precision) 8 4)
          label (str (name precision) " cap " (or capacity "default"))]
      (is (= expected (:frame-capacity (:ir artifact))) label)
      (is (= expected (:frame-capacity memory)) label)
      (is (= (* expected element-bytes) (:channel-stride memory)) label)
      (is (= (* expected element-bytes) (get-in memory [:regions :input :bytes])) label)
      (is (= (get-in memory [:regions :output :offset])
             (get-in memory [:regions :input :bytes]))
          (str label ": the output block starts where the input block ends"))
      (is (str/includes? (:wat artifact)
                         (str "(i32.const " (get-in memory [:regions :state :offset])))
          (str label ": the emitted state address is the ABI's")))))

(deftest wasm-layout-invariants-hold-across-fixtures
  ;; A host trusts the ABI, so its invariants are properties of the layout rather
  ;; than numbers a test happened to see: every per-frame region is a whole number
  ;; of blocks, every region starts on its alignment, no two of them share a byte,
  ;; and the declared page count covers what they need.
  (doseq [definition [#'one-pole #'shared-gain #'call-fixture-arena]
          precision [:f32 :f64]
          capacity [nil 64]
          channels [1 2]]
    (let [artifact (dsp/compile definition
                                (cond-> {:target :wasm :entry :process
                                         :precision precision
                                         :channels channels}
                                  capacity (assoc :frame-capacity capacity)))
          memory (:memory artifact)
          label (str (name precision) " cap " (or capacity "default")
                     " channels " channels)
          stride (long (:channel-stride memory))
          placed (->> (:regions memory)
                      (filter (fn [[_ region]] (pos? (long (or (:bytes region) 0)))))
                      (sort-by (fn [[_ region]] (long (:offset region)))))]
      (is (= (long (:frame-capacity memory)) (long (:frame-capacity (:ir artifact))))
          label)
      (is (= stride (* (long (:frame-capacity memory))
                       (long (:element-bytes memory))))
          (str label ": the stride is the capacity at this width"))
      (doseq [[region-name region] placed]
        (is (zero? (mod (long (:offset region)) (long (:alignment region))))
            (str label ": " region-name " starts on its alignment"))
        (when (contains? region :frame-capacity)
          (is (zero? (mod (long (:bytes region)) stride))
              (str label ": " region-name " is a whole number of blocks"))))
      (doseq [[[_ first] [_ second]] (partition 2 1 placed)]
        (is (<= (+ (long (:offset first)) (long (:bytes first)))
                (long (:offset second)))
            (str label ": regions do not overlap")))
      (let [end (reduce (fn [end [_ region]]
                          (max end (+ (long (:offset region)) (long (:bytes region)))))
                        0
                        placed)]
        (is (<= end (long (:required-bytes memory))) (str label ": bytes required"))
        (is (<= (long (:required-bytes memory))
                (* (long (:initial-pages memory)) (long (:page-size memory))))
            (str label ": pages declared"))))))

(deftest the-wasm-layout-is-validated
  ;; The invariants are declared in the ABI, so a layout that breaks one is a
  ;; compile-time error rather than a corrupted sample at the far end of the wire.
  ;; The emitter's own layouts are exactly the ones that must pass, so the validator
  ;; is exercised directly with each violation injected — otherwise nothing would
  ;; ever prove it rejects anything (P12).
  (let [memory (:memory (dsp/compile one-pole {:target :wasm :entry :process}))
        validate #'wasm-backend/validate-memory-layout!]
    (is (= memory (validate memory)) "the layout the emitter builds passes")
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"off its alignment"
                          (validate (update-in memory [:regions :output :offset] inc))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"overlap"
                          (validate (assoc-in memory [:regions :output :offset] 0))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"not a whole number of blocks"
                          (validate (update-in memory [:regions :input :bytes] inc))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"not the declared capacity"
                          (validate (update memory :channel-stride inc))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"smaller than the regions"
                          (validate (update memory :required-bytes dec))))))

(defn- init-form
  "The emitted `$init` function's text, for a test that is about initialization.

  Reading the function rather than the module matters: the process body writes the
  same state slots, so `(f32.store (i32.const <offset>)` appears in a module whose
  initializer no longer writes anything at all."
  [wat]
  (or (re-find #"(?s)\(func \$init.*?\(func \$reset" wat)
      (throw (ex-info "the module has no $init function" {:wat (subs wat 0 200)}))))

(deftest wasm-initialization-is-constant-space
  ;; P12b. Linear memory starts zeroed, so a zero initializer needs no instruction —
  ;; but `reset` calls `$init` too, and a reset has to put the zeros *back*, whatever
  ;; the state has become since. One `memory.fill` over the state region says that in
  ;; constant space, and only non-zero initializers are then written element by
  ;; element.
  (let [artifact (dsp/compile one-pole {:target :wasm :entry :process})
        init (init-form (:wat artifact))
        region (get-in (:memory artifact) [:regions :state])]
    (is (str/includes? init "memory.fill"))
    (is (str/includes? init (str "(i32.const " (:offset region) ")"))
        "the fill starts where the ABI says the state region starts")
    (is (str/includes? init (str "(i32.const " (:bytes region) ")"))
        "and clears exactly its bytes")
    (is (not (str/includes? init ".store"))
        "a zero initializer needs no store"))

  (testing "a module whose state is all initializers is not a large module"
    (let [artifact (dsp/compile (requiring-resolve
                                 'omkamra.dsp.library.delay/feedback-delay)
                                {:target :wasm :entry :process :precision :f64})
          wat (:wat artifact)
          elements (reduce + 0 (map #(count (let [v (:init %)]
                                              (if (vector? v) v [v])))
                                    (:state (:ir artifact))))]
      (is (= 48001 elements) "the delay line's entire state is initializer elements")
      (is (not (str/includes? (init-form wat) ".store"))
          "and every one of them is zero")
      (is (< (count wat) 20000)
          (str "module size follows the non-zero part of the state, not its capacity:"
               " one store per initializer made this 2 251 108 bytes of WAT")))))

(deftest wasm-initialization-writes-only-the-non-zero-part
  ;; The non-zero initializers are the ones a `memory.fill` cannot express, so they
  ;; are still written — and what counts as zero is the *bit pattern* memory starts
  ;; with, not numeric equality, because `-0.0` equals `0.0` and is not the same
  ;; sixteen bytes.
  (let [definition {:dsp/kind :function
                    :name 'wasm-init-shapes
                    :params ['sample]
                    :state [{:name 'zero :init 0.0 :next 'zero}
                            {:name 'half :init 0.5 :next 'half}
                            {:name 'neg-zero :init -0.0 :next 'neg-zero}
                            {:name 'flag :type :boolean :init true :next 'flag}
                            {:name 'count :type :int :init 3 :next 'count}
                            ;; An aggregate slot is written explicitly in the
                            ;; body, so it has no `:next` — it just carries its init.
                            {:name 'elems :size 3 :init [1.0 0.0 2.0]}]
                    :return-type :float
                    :body ['(+ zero half)]}
        init (init-form (:wat (dsp/compile definition {:target :wasm
                                                       :entry :process})))]
    (is (str/includes? init "(f32.const 0.5)") "a non-zero float is written")
    (is (str/includes? init "(f32.const -0.0)") "negative zero is not zero bytes")
    (is (str/includes? init "(i32.store") "a boolean and an int are written")
    (is (str/includes? init "(i32.const 1)") "`true` initializes to one")
    (is (str/includes? init "(i32.const 3)") "an int initializer keeps its value")
    (is (str/includes? init "(f32.const 1.0)") "an array element is written")
    (is (str/includes? init "(f32.const 2.0)") "and so is the next one")
    (is (not (str/includes? init "(f32.const 0.0)"))
        "a zero element of the same array is not")
    ;; half, -0.0, flag, count, and two of the array's three elements.
    (is (= 6 (count (re-seq #"\.store" init))))))

(defn- int-min-chain
  "`(min (min … 3) 3)`, nested `n` deep, with a leaf of the input sample."
  [n]
  (if (zero? n)
    '(float->int sample)
    (list 'min (int-min-chain (dec n)) 3)))

(deftest wasm-evaluates-a-duplicated-integer-operand-once
  ;; Bug 14. An integer `min`/`max` is a `select` whose condition compares the
  ;; same operands, and the guard around integer `/` reads its divisor twice, so
  ;; the old expansion emitted each operand at least twice: a chain of `n` mins
  ;; emitted 2^n copies of the innermost expression. `local.tee` evaluates each
  ;; operand once into a scratch local, so the module grows with `n`.
  (let [definition (fn [n]
                     {:dsp/kind :function
                      :name 'wasm-int-min-chain
                      :params [{:name 'sample :type :float}]
                      :process {:input :sample}
                      :return-type :float
                      :body [(list 'int->float (int-min-chain n))]})
        wat (fn [n] (:wat (dsp/compile (definition n)
                                       {:target :wasm :entry :process
                                        :precision :f32})))]
    (is (= 8 (count (re-seq #"i32\.lt_s" (wat 8))))
        "one comparison per level, not two per nested level")
    (is (= 16 (count (re-seq #"local\.tee" (wat 8))))
        "each level stores both operands once")
    (is (< (count (wat 12)) (* 4 (count (wat 6))))
        "doubling the depth less than doubles the module")))
