(ns omkamra.dsp.tests.struct-data
  "Typed `dsp/defstruct` views over `:data` regions (`§3.9`).

  A `:data` declaration may attach a struct shape, so a kernel reads a packed
  record by field name through `data-field` rather than by a hand-counted
  element offset. The interpreter and the JVM are held to the same answers; the
  JavaScript and Wasm targets are checked to lower, and their runtime behaviour
  is the page's check. `omkamra.dsp.layout` is the shared shape both a host
  packer and the kernel read."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.dsp :as dsp]
            [omkamra.dsp.layout :as layout]
            [omkamra.dsp.linker :as linker]))

;; ---------------------------------------------------------------------------
;; Shapes
;; ---------------------------------------------------------------------------

(layout/defstruct header-layout
  "Three scalars in declaration order: version, track count, name."
  [{:name version :type :int}
   {:name track-count :type :int}
   {:name name :type :int}])

(layout/defstruct envelope-layout
  "A scalar, an array field, and a nested inline record."
  [{:name flags :type :int}
   {:name points :type :int}
   {:name pad :type :int :size 2}
   {:name inner :fields [{:name x :type :int}
                         {:name y :type :int}]}])

(layout/defstruct float-layout
  "A float shape, to prove the region's element type is checked."
  [{:name value :type :float}])

;; ---------------------------------------------------------------------------
;; The layout is plain data both worlds read
;; ---------------------------------------------------------------------------

(deftest layout-reads-a-shape-as-offsets
  (is (= 3 (layout/region-stride header-layout)))
  (is (= 0 (layout/field-index header-layout :version)))
  (is (= 2 (layout/field-index header-layout :name)))
  (is (= [:version :track-count :name]
         (mapv (comp first :path) (:leaves (layout/region-layout header-layout))))))

(deftest layout-flattens-an-array-and-a-nested-record
  (testing "array fields occupy their element count, nested records recurse"
    (is (= 6 (layout/region-stride envelope-layout))
        "flags 1 + points 1 + pad 2 + inner 2")
    (is (= 5 (layout/field-index envelope-layout [:inner :y])))
    (is (= 2 (layout/field-index envelope-layout :pad))))
  (testing "a missing field is an error rather than a guessed offset"
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo #"no field nope"
         (layout/field-index header-layout :nope)))
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo #"no field inner"
         (layout/field-index envelope-layout :inner))
        "a sub-record is not itself a leaf")))

(deftest the-facade-re-exports-the-layout
  (is (identical? layout/region-stride dsp/region-stride))
  (is (identical? layout/field-index dsp/field-index))
  (is (identical? layout/region-layout dsp/region-layout)))

(deftest a-data-declaration-carries-the-struct-as-a-dependency
  (is (contains? (linker/external-dependencies
                  {:dsp/kind :function
                   :name 'reader
                   :params []
                   :return-type :float
                   :body ['(data-field :header :version)]
                   :process {:data [{:name :header :type :i32
                                     :struct 'omkamra.dsp.tests.struct-data/header-layout}]}
                   :source {:namespace 'omkamra.dsp.tests.struct-data}})
                 'omkamra.dsp.tests.struct-data/header-layout)))

;; ---------------------------------------------------------------------------
;; Reads on the interpreter and the JVM
;; ---------------------------------------------------------------------------

(dsp/defn read-header
  "Read a scalar field by name and by a record index."
  {:process {:input false
             :data [{:name :header :type :i32 :struct header-layout}]}}
  []
  (int->float (+ (data-field :header :version)
                 (data-field :header :track-count)
                 (data-field :header 1 :name))))

(dsp/defn read-nested
  "Read through an array field and a nested record."
  {:process {:input false
             :data [{:name :env :type :i32 :struct envelope-layout}]}}
  []
  (int->float (+ (data-field :env :flags)
                 (data-field :env 2 :pad)
                 (data-field :env 2 :inner :y)
                 (data-field :env 2 :points))))

(defn- artifact
  ([definition target precision]
   (dsp/compile definition {:target target :entry :process :precision precision}))
  ([definition target]
   (artifact definition target :f32)))

(defn- render-int
  "Run a one-frame process whose output is the int-typed answer, as an int."
  [holder out]
  (dsp/process! holder {:output out :frames 1 :sample-rate 48000.0})
  (long (aget out 0)))

(deftest data-field-reads-on-the-interpreter-and-the-jvm
  (doseq [target [:interpreter :jvm]]
    (let [a (artifact #'read-header target)]
      (dsp/set-data! a :header (int-array [10 2 7 100 200 300]))
      (is (= 312 (render-int a (float-array 1)))
          (str (name target) " read version + count + second record's name")))))

(deftest data-field-reads-nested-and-array-fields
  ;; envelope-layout: flags 0, points 1, pad 2-3, inner.x 4, inner.y 5; stride 6.
  ;; Record 2's pad sits at 14, its inner.y at 17 and its points at 13.
  (doseq [target [:interpreter :jvm]]
    (let [a (artifact #'read-nested target)
          env (doto (int-array 18)
                (aset 0 5) (aset 13 9) (aset 14 2) (aset 17 4))]
      (dsp/set-data! a :env env)
      (is (= 20 (render-int a (float-array 1)))
          (str (name target) " read 5 + 9 + 2 + 4 across a record index")))))

(deftest data-field-holds-at-both-precisions
  (doseq [target [:interpreter :jvm]
          precision [:f32 :f64]]
    (let [a (artifact #'read-header target precision)
          out (if (= precision :f64) (double-array 1) (float-array 1))]
      (dsp/set-data! a :header (int-array [10 2 7 100 200 300]))
      (is (= 312 (render-int a out))
          (str (name target) " " (name precision))))))

(deftest the-javascript-and-wasm-targets-lower-a-data-field
  (doseq [target [:js :wasm]]
    (is (some? (dsp/compile #'read-header {:target target :entry :process}))
        (str (name target) " lowered a struct-typed data read"))))

;; ---------------------------------------------------------------------------
;; Writes
;; ---------------------------------------------------------------------------

(dsp/defn bump-header
  "Increment a field and copy one field over another."
  {:process {:input false
             :data [{:name :header :type :i32 :struct header-layout
                     :access :read-write}]}}
  []
  (data-field-set! :header :version (+ (data-field :header :version) 1))
  (data-field-set! :header 1 :track-count (data-field :header :name))
  (int->float (data-field :header :version)))

(deftest data-field-set-writes-through-the-region
  (doseq [target [:interpreter :jvm]]
    (let [a (artifact #'bump-header target)
          ;; record 0: version 10, count 0, name 7; record 1 begins at element 3
          header (int-array [10 0 7 0 0 0])]
      (dsp/set-data! a :header header)
      (is (= 11 (render-int a (float-array 1))) (name target))
      (testing "version is stored back in place and the copy lands in record 1"
        (is (= [11 0 7 0 7 0] (vec header))
            (str (name target) " stored version+1 and copied record 0's name"))))))

;; ---------------------------------------------------------------------------
;; Refusals
;; ---------------------------------------------------------------------------

(defn- refusal
  "The `[message :dsp/error]` of compiling `definition`, or `::no-throw`."
  [definition]
  (try
    (dsp/compile definition {:target :interpreter :entry :process})
    ::no-throw
    (catch clojure.lang.ExceptionInfo failure
      [(ex-message failure) (:dsp/error (ex-data failure))])))

(dsp/defn unknown-field
  {:process {:input false :data [{:name :h :type :i32 :struct header-layout}]}}
  []
  (int->float (data-field :h :nope)))

(dsp/defn not-struct-typed
  {:process {:input false :data [{:name :h :type :i32}]}}
  []
  (int->float (data-field :h :version)))

(dsp/defn wrong-element-type
  {:process {:input false :data [{:name :h :type :i32 :struct float-layout}]}}
  []
  (int->float (data-field :h :value)))

;; A missing struct cannot be named by a top-level `dsp/defn` — the macro bakes a
;; Var reference for the `:struct` symbol and the compiler would fail on the
;; unbound Var first — so it is a raw descriptor the linker resolves.
(def ^:private missing-struct-definition
  {:dsp/kind :function
   :name 'missing-struct
   :params []
   :return-type :float
   :body ['(int->float (data-field :h :version))]
   :process {:input false
             :data [{:name :h :type :i32 :struct 'nowhere-layout}]}
   :source {:namespace 'omkamra.dsp.tests.struct-data}})

(dsp/defn write-a-read-only-region
  {:process {:input false :data [{:name :h :type :i32 :struct header-layout}]}}
  []
  (data-field-set! :h :version 1))

(deftest a-misused-data-field-is-refused
  (testing "an unknown field names the field and fails as invalid definition"
    (let [[message kind] (refusal #'unknown-field)]
      (is (re-find #"no field nope" message))
      (is (= :invalid-definition kind))))
  (testing "a region with no struct is refused"
    (let [[message kind] (refusal #'not-struct-typed)]
      (is (re-find #"struct-typed" message))
      (is (= :invalid-definition kind))))
  (testing "a struct whose leaf type disagrees with the region is refused"
    (let [[message kind] (refusal #'wrong-element-type)]
      (is (re-find #"must be int" message))
      (is (= :invalid-definition kind))))
  (testing "a missing struct is refused"
    (let [[message kind] (refusal missing-struct-definition)]
      (is (re-find #"missing struct" message))
      (is (= :invalid-definition kind))))
  (testing "a read-only region refuses a write"
    (let [[message kind] (refusal #'write-a-read-only-region)]
      (is (re-find #"not writable" message))
      (is (= :invalid-definition kind)))))
