(ns omkamra.dsp.tests.memory
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [omkamra.dsp :as dsp]
            [omkamra.dsp.library.delay :as delay]
            [omkamra.dsp.harness.fixtures
             :refer [constant-shape-write gain shifted-buffer struct-pole sum-count]]))

(deftest fixed-size-state-tables-work-across-backends
  (let [definition {:dsp/kind :function
                    :name 'table-tap
                    :params [{:name 'sample :type :float}
                             {:name 'slot :type :int}]
                    :state [{:name 'table :type :float :size 4
                             :init [0.0 0.0 0.0 0.0]}]
                    :process {:input :sample :controls ['slot]}
                    :body ['(let [previous (state-load table slot)]
                              (do
                                (state-store table slot sample)
                                previous))]}
        render (fn [target]
                 (let [artifact (dsp/compile definition {:target target :entry :process})
                       input (float-array [2.0 3.0])
                       output (float-array 2)]
                   (dsp/invoke artifact input output 2 2)
                   (vec output)))
        js (dsp/compile definition {:target :js :entry :process})
        wasm (dsp/compile definition {:target :wasm :entry :process})]
    (is (= [0.0 2.0] (render :interpreter)))
    (is (= [0.0 2.0] (render :jvm)))
    (is (str/includes? (:source js) "new Float32Array"))
    ;; The table is indexed inside the arena, at its own state offset.
    (is (str/includes? (:source js) "(0 + "))
    (is (= :linear-memory (:state-storage wasm)))
    (is (= {:alignment 4 :storage :linear-memory :offset 8192 :bytes 16 :count 4}
           (get-in wasm [:memory :regions :state])))
    (is (str/includes? (:wat wasm) "(i32.mul (local.get $slot) (i32.const 4))"))
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo
         #"outside the declared range"
         (dsp/compile (assoc-in definition [:body 0]
                                '(state-load table 4))
                      {:entry :process})))
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo
         #"explicit state-store"
         (dsp/compile (assoc-in definition [:state 0 :next] 0.0)
                      {:entry :process})))))

(deftest local-arrays-use-the-instance-scratch-arena
  (let [definition {:dsp/kind :function
                    :name 'scratch-tap
                    :params [{:name 'sample :type :float}]
                    :state [{:name 'previous :init 0.0
                             :next '(+ sample (* 0.5 previous))}]
                    :process {:input :sample}
                    :return-type :float
                    :body ['(let [buf (array :float 2)]
                              (do (aset buf 0 previous)
                                  (aset buf 1 sample)
                                  (+ (aget buf 0) (aget buf 1))))]}
        artifact (dsp/compile definition {:entry :process})
        jvm (dsp/compile definition {:target :jvm :entry :process})
        js (dsp/compile definition {:target :js :entry :process})
        wasm (dsp/compile definition {:target :wasm :entry :process})
        input (float-array [1.0 2.0 3.0])
        output (float-array 3)
        jvm-output (float-array 3)]
    ;; The ABI separates persistent state from per-invocation scratch, even
    ;; though both share one arena.
    (is (= [{:name 'buf :type :float :size 2 :index 1}]
           (get-in artifact [:abi :scratch])))
    (is (= {:ownership :instance :persistent? false :region :scratch
            :values [{:name 'buf :type :float :size 2 :index 1
                      :persistent? false}]}
           (get-in artifact [:abi :scratch-layout])))
    (is (= 0 (get-in artifact [:abi :state-layout :values 0 :index])))
    ;; Interpreter and JVM agree; scratch offsets continue after state.
    (dsp/invoke artifact input output 3)
    (dsp/invoke jvm input jvm-output 3)
    (is (= [1.0 3.0 5.5] (vec output)))
    (is (= (vec output) (vec jvm-output)))
    ;; JavaScript indexes the same arena array for scratch slots.
    (is (str/includes? (:source js) "(1 + 0)"))
    ;; Wasm lays scratch out directly after state in linear memory.
    (is (= {:alignment 4 :storage :linear-memory :persistent? false
            :offset 8196 :bytes 8 :count 2}
           (get-in wasm [:memory :regions :scratch])))
    (is (= 8192 (get-in wasm [:memory :regions :state :offset])))))

(deftest mixed-and-integer-state-arenas-are-typed
  ;; P2a: a single non-float slot no longer boxes the whole arena.
  (let [mixed {:dsp/kind :function
               :name 'mixed-state
               :params [{:name 'sample :type :float}]
               :state [{:name 'phase :init 0.0 :next '(+ phase 0.25)}
                       {:name 'count :type :int :init 0 :next '(+ count 1)}]
               :process {:input :sample}
               :return-type :float
               :body ['(+ phase (int->float count))]}
        all-int {:dsp/kind :function
                 :name 'int-state
                 :params [{:name 'sample :type :float}]
                 :state [{:name 'count :type :int :init 0 :next '(+ count 1)}]
                 :process {:input :sample}
                 :return-type :float
                 :body ['(int->float count)]}
        float-only {:dsp/kind :function
                    :name 'float-state
                    :params [{:name 'sample :type :float}]
                    :state [{:name 'phase :init 0.0 :next '(+ phase 0.25)}]
                    :process {:input :sample}
                    :return-type :float
                    :body ['phase]}
        mixed-js (dsp/compile mixed {:target :js :entry :process})
        int-js (dsp/compile all-int {:target :js :entry :process})
        float-js (dsp/compile float-only {:target :js :entry :process})]
    (testing "a mixed float/int arena splits into a Float32Array and an Int32Array"
      (is (str/includes? (:source mixed-js) "new Float32Array"))
      (is (str/includes? (:source mixed-js) "new Int32Array"))
      (is (not (str/includes? (:source mixed-js) "new Array("))))
    (testing "an all-integer arena is one Int32Array"
      (is (str/includes? (:source int-js) "new Int32Array"))
      (is (str/includes? (:source int-js) "new Float32Array(0)")))
    (testing "an all-float f32 arena keeps Float32Array"
      (is (str/includes? (:source float-js) "new Float32Array"))
      (is (str/includes? (:source float-js) "new Int32Array(0)")))
    (testing "the mixed definition still renders on the interpreter"
      (let [artifact (dsp/compile mixed {:target :interpreter :entry :process})
            input (float-array [0.0 0.0])
            output (float-array 2)]
        (dsp/invoke artifact input output 2)
        (is (= [0.0 1.25] (mapv double (vec output))))))))

(deftest wasm-f64-aligns-each-state-slot-by-its-own-size
  ;; Ext 2: an int slot in an f64 block is four bytes, not over-aligned to eight.
  (let [definition {:dsp/kind :function
                    :name 'f64-packed
                    :params [{:name 'sample :type :float}]
                    :state [{:name 'level :type :float :init 0.0
                             :next '(+ level 0.25)}
                            {:name 'a :type :int :init 0 :next '(+ a 1)}
                            {:name 'b :type :int :init 0 :next '(+ b 1)}]
                    :process {:input :sample}
                    :return-type :float
                    :body ['(+ level (int->float (+ a b)))]}
        layout (get-in (dsp/compile definition {:target :wasm :entry :process
                                                :precision :f64})
                       [:memory :state-layout])
        base (get-in layout [0 :offset])]
    ;; level is eight bytes; a and b pack at four-byte alignment (a is not
    ;; followed by an eight-byte slot), rather than each taking eight.
    (is (= 8 (- (get-in layout [1 :offset]) base)))
    (is (= 12 (- (get-in layout [2 :offset]) base)))))

(deftest local-array-bounds-and-diagnostics
  (let [base {:dsp/kind :function
              :name 'scratch-bounds
              :params [{:name 'sample :type :float}]
              :process {:input :sample}
              :return-type :float
              :body ['(let [buf (array :float 2)] (aget buf 0))]}
        dynamic (assoc base
                       :params [{:name 'sample :type :float}
                                {:name 'i :type :int}]
                       :process {:input :sample
                                 :controls [{:name 'i :type :int}]}
                       :body ['(let [buf (array :float 2)] (aget buf i))])]
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo
         #"outside the declared range"
         (dsp/compile (assoc-in base [:body 0]
                                '(let [buf (array :float 2)] (aget buf 4)))
                      {:entry :process})))
    (is (some (fn [warning]
                (and (= :dynamic-array-index (:dsp/warning warning))
                     ;; The diagnostic names the scratch array (CURRENT_STATUS
                     ;; bug 6); `lower-array-load` used to drop its name.
                     (= 'buf (:array-id warning))))
              (:diagnostics (:abi (dsp/compile dynamic {:entry :process})))))
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo
         #"aget/aset"
         (dsp/compile (assoc-in base [:body 0] '(let [buf (array :float 2)] buf))
                      {:entry :process})))
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo
         #"require the :process entry"
         (dsp/compile base {:entry :function})))
    ;; The entry check runs before target dispatch, so the JVM backend reports
    ;; it as this structured error instead of failing deep inside bytecode
    ;; emission (CURRENT_STATUS bug 8).
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo
         #"require the :process entry"
         (dsp/compile base {:target :jvm :entry :function})))))

(deftest state-records-and-constant-tables
  (let [array-record {:dsp/kind :function
                      :name 'record-array
                      :params [{:name 'sample :type :float} {:name 'i :type :int}]
                      :state [{:name 'voices
                               :size 4
                               :fields [{:name :phase :type :float :init 0.0}
                                        {:name :gain :type :float :init 1.0}]}]
                      :process {:input :sample :controls [{:name 'i :type :int}]}
                      :return-type :float
                      :body ['(let [previous (get-field voices i :phase)]
                                (do (set-field! voices i :phase (+ previous sample))
                                    (* (get-field voices i :gain) previous)))]}
        artifact (dsp/compile array-record {:entry :process})
        jvm (dsp/compile array-record {:target :jvm :entry :process})
        input (float-array [1.0 2.0]) output (float-array 2) jvm-output (float-array 2)]
    ;; A record's fields are laid out struct-of-arrays: one leaf block per
    ;; field, each `:size` records wide, offsets continuing after state.
    (is (= [{:name 'voices.phase :type :float :size 4
             :init [0.0 0.0 0.0 0.0] :index 0}
            {:name 'voices.gain :type :float :size 4
             :init [1.0 1.0 1.0 1.0] :index 4}]
           (:state (:ir artifact))))
    (is (= [{:path [:phase] :type :float :offset 0 :size 4}
            {:path [:gain] :type :float :offset 4 :size 4}]
           (get-in artifact [:abi :records 0 :fields])))
    (dsp/invoke artifact input output 2 1)
    (dsp/invoke jvm input jvm-output 2 1)
    (is (= (vec output) (vec jvm-output)))
    ;; A named struct resolves through the linker and keeps its identity.
    (is (= 'omkamra.dsp.harness.fixtures/test-pole-state
           (get-in (dsp/compile struct-pole {:entry :process})
                   [:abi :records 0 :struct])))
    ;; A struct-level `:constant` default makes instances read-only.
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo
         #"read-only"
         (dsp/compile constant-shape-write {:entry :process})))
    ;; The shorthand field list defaults to :float / 0.0.
    (is (= [{:name 'previous :type :float :init 0.0}]
           (:fields @#'omkamra.dsp.harness.fixtures/test-pole-state)))
    ;; Constant tables are materialized once and never written.
    (let [constant-def {:dsp/kind :function
                        :name 'table-write
                        :params [{:name 'sample :type :float} {:name 'i :type :int}]
                        :state [{:name 'w :type :float :size 4
                                 :init [0.0 0.5 1.0 1.5] :constant true}]
                        :process {:input :sample :controls [{:name 'i :type :int}]}
                        :return-type :float
                        :body ['(do (state-store w i sample) sample)]}]
      (is (thrown-with-msg?
           clojure.lang.ExceptionInfo
           #"read-only"
           (dsp/compile constant-def {:entry :process}))))))

(deftest clojure-style-field-access
  (let [definition {:dsp/kind :function
                    :name 'field-forms
                    :params [{:name 'sample :type :float}]
                    :state [{:name 'z
                             :fields [{:name :x1 :type :float :init 0.0}
                                      {:name :x2 :type :float :init 0.0}]}]
                    :process {:input :sample}
                    :return-type :float
                    ;; `(:x1 z)` reads, `(set! (:x1 z) ...)` writes, and
                    ;; `(z :x2)` is the record in call position.
                    :body ['(let [previous (:x1 z)]
                              (do (set! (:x1 z) sample)
                                  (+ previous (z :x2))))]}
        artifact (dsp/compile definition {:entry :process})
        jvm (dsp/compile definition {:target :jvm :entry :process})
        input (float-array [1.0 2.0 3.0]) output (float-array 3) jvm-output (float-array 3)]
    (dsp/invoke artifact input output 3)
    (dsp/invoke jvm input jvm-output 3)
    (is (= [0.0 1.0 2.0] (vec output)))
    (is (= (vec output) (vec jvm-output)))
    ;; `get-field`/`set-field!` remain equivalent spellings.
    (is (= (:state (:ir artifact))
           (let [equivalent (assoc-in definition [:body 0]
                                      '(let [previous (get-field z :x1)]
                                         (do (set-field! z :x1 sample)
                                             (+ previous (get-field z :x2)))))]
             (:state (:ir (dsp/compile equivalent {:entry :process}))))))
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo
         #"declared state record"
         (dsp/compile (assoc-in definition [:body 0] '(:missing nope))
                      {:entry :process})))
    ;; N9: the old `field` spelling is not a language symbol any more, so a
    ;; body that still uses it is an ordinary unresolved call.
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo
         #"missing definition"
         (dsp/compile (assoc-in definition [:body 0] '(field z :x1))
                      {:entry :process})))))

(deftest circular-delay-lines-and-interpolation
  (let [render (fn [definition controls frames]
                 (let [artifact (dsp/compile definition {:target :jvm :entry :process
                                                         :precision :f32})
                       input (float-array (assoc (vec (repeat frames 0.0)) 0 1.0))
                       output (float-array frames)]
                   (apply dsp/invoke artifact input output frames controls)
                   (vec output)))
        nonzero (fn [xs] (vec (keep-indexed (fn [index x]
                                              (when (not= 0.0 x) index))
                                            xs)))
        delay-line (resolve 'omkamra.dsp.library.delay/delay-line)
        allpass (resolve 'omkamra.dsp.library.delay/allpass-delay-line)]
    ;; Ordering: the sample is written before the taps are read, so a zero
    ;; delay returns the current input.
    (is (= [1.0 0.0 0.0 0.0] (render delay-line [0.0] 4)))
    ;; An integer delay moves the impulse by exactly that many samples.
    (is (= [3] (nonzero (render delay-line [3.0] 6))))
    ;; A half-sample delay splits the impulse across the two neighbouring taps.
    (let [out (render delay-line [3.5] 6)]
      (is (= [0.5 0.5] [(nth out 3) (nth out 4)])))
    ;; The first-order allpass tap is stable and centred on the same delay.
    (let [out (render allpass [3.5] 8)]
      (is (= 3 (first (nonzero out))))
      (is (every? #(Float/isFinite %) out)))
    (is (= [1.0 0.0 0.0 0.0] (render allpass [0.0] 4)))))

(deftest record-buffers-and-element-indices
  (let [definition {:dsp/kind :function
                    :name 'record-buffer
                    :params [{:name 'sample :type :float} {:name 'index :type :int}]
                    :state [{:name 'store
                             :fields [{:name :line :type :float :size 4}
                                      {:name :cursor :type :int :init 0}]}]
                    :process {:input :sample :controls [{:name 'index :type :int}]}
                    :return-type :float
                    :body ['(let [previous (aget store index)]
                              (do (aset store index sample)
                                  (set-field! store :cursor (+ (:cursor store) 1))
                                  previous))]}
        artifact (dsp/compile definition {:entry :process})
        jvm (dsp/compile definition {:target :jvm :entry :process})
        input (float-array [1.0 2.0 3.0]) output (float-array 3) jvm-output (float-array 3)]
    ;; A record owns a contiguous 4-slot buffer followed by its scalar cursor.
    (is (= [{:name 'store.line :type :float :size 4
             :init [0.0 0.0 0.0 0.0] :index 0}
            {:name 'store.cursor :type :int :init 0 :index 4}]
           (:state (:ir artifact))))
    (is (= [{:path [:line] :type :float :offset 0 :size 4}
            {:path [:cursor] :type :int :offset 4 :size 1}]
           (get-in artifact [:abi :records 0 :fields])))
    (apply dsp/invoke artifact input output 3 [1])
    (apply dsp/invoke jvm input jvm-output 3 [1])
    (is (= (vec output) (vec jvm-output)))
    ;; `(get-field rec :line k)` is the explicit spelling of the element index.
    (is (= (:state (:ir artifact))
           (:state (:ir (dsp/compile
                         (assoc-in definition [:body 0]
                                   '(let [previous (get-field store :line index)]
                                      (do (set-field! store :line index sample)
                                          (set-field! store :cursor (+ (get-field store :cursor) 1))
                                          previous)))
                         {:entry :process})))))
    ;; An array field without an index is a place, so it cannot be a scalar
    ;; result; a scalar field rejects an element index.
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo
         #"array places must be indexed"
         (dsp/compile (assoc-in definition [:body 0] '(get-field store :line))
                      {:entry :process})))
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo
         #"does not take an element index"
         (dsp/compile (assoc-in definition [:body 0] '(get-field store :cursor 0))
                      {:entry :process})))
    ;; `aget`/`aset` need exactly one array field to drop the field name.
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo
         #"does not expose a single array place"
         (dsp/compile (assoc-in definition [:state 0 :fields]
                                [{:name :cursor :type :int :init 0}])
                      {:entry :process})))
    ;; `(aget (:line store) k)` is the same place as `(aget store k)`, and a
    ;; `let` may alias it.
    (is (= (:state (:ir artifact))
           (:state (:ir (dsp/compile
                         (assoc-in definition [:body 0]
                                   '(let [buf (:line store)]
                                      (let [previous (aget buf index)]
                                        (do (aset buf index sample)
                                            (set-field! store :cursor (+ (:cursor store) 1))
                                            previous))))
                         {:entry :process})))))
    ;; An array of records is not one array place: its rows are strided, so the
    ;; terse `(aget store k)` needs both indices (see `record-array-fields`).
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo
         #"record index and an element index"
         (dsp/compile (assoc-in definition [:state 0]
                                {:name 'store :size 2
                                 :fields [{:name :line :type :float :size 4}]})
                      {:entry :process})))))

(deftest record-array-fields
  ;; An array of records may own an array field (H5): the leaf is one flat block
  ;; of `records * elements` slots carrying `:stride`, so a record index and an
  ;; element index fold into one flat index (`record * stride + element`) and
  ;; every backend keeps a constant base offset and a single element index.
  (let [wavetable {:dsp/kind :function
                   :name 'wavetable-bank
                   :params [{:name 'sample :type :float}
                            {:name 'bank :type :int}
                            {:name 'index :type :int}]
                   :state [{:name 'tables
                            :size 3
                            :constant true
                            :fields [{:name :samples :type :float :size 4
                                      :init [0.0 0.25 0.5 0.75]}]}]
                   :process {:input :sample
                             :controls [{:name 'bank :type :int}
                                        {:name 'index :type :int}]}
                   :return-type :float
                   :body ['(get-field tables bank :samples index)]}
        artifact (dsp/compile wavetable {:entry :process})
        jvm (dsp/compile wavetable {:target :jvm :entry :process})
        read-bank (fn [compiled bank index]
                    (let [input (float-array 1) output (float-array 1)]
                      (apply dsp/invoke compiled input output 1 [bank index])
                      (nth output 0)))
        cases [[2 3] [0 0] [1 2] [0 1]]]
    ;; One flat constant block, the field's initializers repeated once per
    ;; record, and the leaf carries the per-record stride.
    (is (= [{:name 'tables.samples :type :float :size 12
             :init [0.0 0.25 0.5 0.75 0.0 0.25 0.5 0.75 0.0 0.25 0.5 0.75]
             :index 0}]
           (:state (:ir artifact))))
    (is (= [{:path [:samples] :type :float :offset 0 :size 12 :stride 4}]
           (get-in artifact [:abi :records 0 :fields])))
    ;; Two dynamic indices folded into `bank * 4 + index`.
    (is (= {:op :binary :operator :+
            :left {:op :binary :operator :*
                   :left {:op :local :name 'bank :type :int}
                   :right {:op :const :type :int :value 4}
                   :type :int}
            :right {:op :local :name 'index :type :int}
            :type :int}
           (get-in artifact [:ir :frame-body :statements 0 :init :element-index])))
    ;; A fully constant access folds at compile time, so a bank read with literal
    ;; indices is still a constant.
    (is (= {:op :const :type :int :value 6}
           (get-in (dsp/compile (assoc-in wavetable [:body 0]
                                          '(get-field tables 1 :samples 2))
                                {:entry :process})
                   [:ir :frame-body :statements 0 :init :element-index])))
    ;; Every record reads its own slice of the bank, on the interpreter and the
    ;; JVM alike. The same shape is a shared catalog case
    ;; (`:constant-table-bank`), so it also runs on JavaScript and Wasm.
    (is (= [0.75 0.0 0.5 0.25] (mapv (fn [[bank index]] (read-bank artifact bank index))
                                     cases)))
    (is (= (mapv (fn [[bank index]] (read-bank artifact bank index)) cases)
           (mapv (fn [[bank index]] (read-bank jvm bank index)) cases)))
    ;; A record array owning an array field is a bank of writable buffers, and
    ;; the strided layout keeps the records independent.
    (let [lines {:dsp/kind :function
                 :name 'delay-bank
                 :params [{:name 'sample :type :float}
                          {:name 'which :type :int}
                          {:name 'index :type :int}]
                 :state [{:name 'voices
                          :size 2
                          :fields [{:name :line :type :float :size 3
                                    :init [1.0 2.0 3.0]}
                                   {:name :cursor :type :int :init 0}]}]
                 :process {:input :sample
                           :controls [{:name 'which :type :int}
                                      {:name 'index :type :int}]}
                 :return-type :float
                 :body ['(let [previous (get-field voices which :line index)]
                           (do (set-field! voices which :line index sample)
                               (+ previous
                                  (get-field voices (- 1 which) :line index))))]}
          explicit (dsp/compile lines {:entry :process})
          explicit-jvm (dsp/compile lines {:target :jvm :entry :process})
          terse (dsp/compile (assoc-in lines [:body 0]
                                       '(let [previous (aget voices which index)]
                                          (do (aset voices which index sample)
                                              (+ previous
                                                 (aget voices (- 1 which) index)))))
                             {:entry :process})
          render (fn [compiled]
                   (let [input (float-array [10.0 20.0 30.0])
                         output (float-array 3)]
                     (apply dsp/invoke compiled input output 3 [1 2])
                     (vec output)))]
      (is (= [{:name 'voices.line :type :float :size 6
               :init [1.0 2.0 3.0 1.0 2.0 3.0] :index 0}
              {:name 'voices.cursor :type :int :size 2 :init [0 0] :index 6}]
             (:state (:ir explicit))))
      (is (= [{:path [:line] :type :float :offset 0 :size 6 :stride 3}
              {:path [:cursor] :type :int :offset 6 :size 2}]
             (get-in explicit [:abi :records 0 :fields])))
      ;; `(aset voices i k v)` is exactly `(set-field! voices i :field k v)`.
      ;; The comparison is the *frame body*: an IR has no `:process` key, so
      ;; comparing `(:ir (:process (:ir …)))` compares nil with nil and holds
      ;; whatever the two spellings lower to.
      (is (= (:frame-body (:ir terse)) (:frame-body (:ir explicit))))
      ;; Writing record 1 leaves record 0's slice alone, so the read-back of the
      ;; other record is the constant 3.0 while this record's value advances.
      ;; Each artifact is invoked once: an invocation continues the instance's
      ;; state, so a wrong stride would smear across records and show up here.
      (let [interpreter-run (render explicit)
            jvm-run (render explicit-jvm)
            terse-run (render terse)]
        (is (= [6.0 13.0 23.0] interpreter-run))
        (is (= interpreter-run jvm-run))
        (is (= interpreter-run terse-run))))
    ;; Both indices are required, and each is checked when it is constant.
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo
         #"array field needs an element index"
         (dsp/compile (assoc-in wavetable [:body 0] '(get-field tables bank :samples))
                      {:entry :process})))
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo
         #"field needs a record index"
         (dsp/compile (assoc-in wavetable [:body 0] '(get-field tables :samples index))
                      {:entry :process})))
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo
         #"record index is outside the declared range"
         (dsp/compile (assoc-in wavetable [:body 0] '(get-field tables 3 :samples 0))
                      {:entry :process})))
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo
         #"array index is outside the declared range"
         (dsp/compile (assoc-in wavetable [:body 0] '(get-field tables 0 :samples 4))
                      {:entry :process})))
    ;; A bank of constant tables stays read-only.
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo
         #"read-only"
         (dsp/compile (assoc-in wavetable [:body 0]
                                '(set-field! tables bank :samples index sample))
                      {:entry :process})))))

(deftest copy-record-assigns-a-whole-record
  ;; `copy-record!` is sugar over the per-field stores a caller would write, so
  ;; the check that it is *complete* is an IR equality against those stores
  ;; written out — field for field, and array element for array element. The
  ;; second copy below leaves one array element out on purpose: it is the
  ;; negative control, because a completeness check that cannot observe a
  ;; missing field is not a check.
  (let [definition {:dsp/kind :function
                    :name 'copy-voice
                    :params [{:name 'sample :type :float}
                             {:name 'from :type :int}]
                    :process {:input :sample
                              :controls [{:name 'from :type :int}]}
                    :state [{:name 'voices
                             :size 3
                             :fields [{:name :a :type :float :init 0.0}
                                      {:name :b :type :int :init 0}
                                      {:name :line :type :float :size 2}]}]
                    :return-type :float
                    :body ['(do (set-field! voices from :a 1.0)
                                (set-field! voices from :b 2)
                                (set-field! voices from :line 0 0.25)
                                (set-field! voices from :line 1 0.5)
                                (copy-record! voices 0 voices from)
                                (+ (get-field voices 0 :a)
                                   (int->float (get-field voices 0 :b))
                                   (get-field voices 0 :line 0)
                                   (get-field voices 0 :line 1)))]}
        written-out (assoc-in
                     definition [:body 0]
                     '(do (set-field! voices from :a 1.0)
                          (set-field! voices from :b 2)
                          (set-field! voices from :line 0 0.25)
                          (set-field! voices from :line 1 0.5)
                          (set-field! voices 0 :a (get-field voices from :a))
                          (set-field! voices 0 :b (get-field voices from :b))
                          (set-field! voices 0 :line 0 (get-field voices from :line 0))
                          (set-field! voices 0 :line 1 (get-field voices from :line 1))
                          (+ (get-field voices 0 :a)
                             (int->float (get-field voices 0 :b))
                             (get-field voices 0 :line 0)
                             (get-field voices 0 :line 1))))
        missing-an-element (assoc-in
                            written-out [:body 0]
                            '(do (set-field! voices from :a 1.0)
                                 (set-field! voices from :b 2)
                                 (set-field! voices from :line 0 0.25)
                                 (set-field! voices from :line 1 0.5)
                                 (set-field! voices 0 :a (get-field voices from :a))
                                 (set-field! voices 0 :b (get-field voices from :b))
                                 (set-field! voices 0 :line 0 (get-field voices from :line 0))
                                 (+ (get-field voices 0 :a)
                                    (int->float (get-field voices 0 :b))
                                    (get-field voices 0 :line 0)
                                    (get-field voices 0 :line 1))))
        sugar (dsp/compile definition {:entry :process})
        sugar-jvm (dsp/compile definition {:target :jvm :entry :process})
        explicit (dsp/compile written-out {:entry :process})
        partial (dsp/compile missing-an-element {:entry :process})
        render (fn [compiled]
                 (let [input (float-array [0.0 0.0])
                       output (float-array 2)]
                   (dsp/invoke compiled input output 2 1)
                   (vec output)))]
    ;; The copy writes every field of the target — one store per field, and one
    ;; per element of an array field. That is the property the form exists for:
    ;; a hand-written copy is complete only as long as someone remembers every
    ;; field, and the record's own layout is the only thing that knows them all.
    ;; The expectation is read off that layout rather than written down here, so
    ;; adding a field to the record moves both sides together.
    (let [copy-only {:dsp/kind :function
                     :name 'copy-only
                     :params [{:name 'sample :type :float}
                              {:name 'from :type :int}]
                     :process {:input :sample
                               :controls [{:name 'from :type :int}]}
                     :state (:state definition)
                     :return-type :float
                     :body ['(do (copy-record! voices 0 voices from)
                                 (get-field voices 0 :a))]}
          artifact (dsp/compile copy-only {:entry :process})
          record (first (get-in artifact [:abi :records]))
          stores (filter #(= :state-store (:op %))
                         (get-in artifact [:ir :frame-body :statements]))]
      (is (= (into {} (map (fn [field]
                             [(:offset field)
                              (quot (:size field) (:size record))])
                           (:fields record)))
             (frequencies (map :index stores)))))
    ;; 1.0 + 2 + 0.25 + 0.5: every field of the record, and both elements of its
    ;; array field, arrived.
    (is (= [3.75 3.75] (render sugar)))
    (testing "and the interpreter, the JVM, and the written-out stores agree"
      (is (= (render sugar) (render explicit)))
      (is (= (render sugar) (render sugar-jvm))))
    (testing "the check can see a missing field"
      ;; Without the second array element the sum loses exactly 0.5, which is
      ;; what makes the equality above evidence rather than a tautology.
      (is (= [3.25 3.25] (render partial)))
      (is (not= (render sugar) (render partial))))
    (testing "what the language refuses"
      (is (thrown-with-msg?
           clojure.lang.ExceptionInfo
           #"copy-record! requires two records with the same fields"
           (dsp/compile (-> definition
                            (assoc :state
                                   (conj (:state definition)
                                         {:name 'other :size 2
                                          :fields [{:name :a :type :float :init 0.0}
                                                   {:name :c :type :float :init 0.0}]}))
                            (assoc-in [:body 0] '(copy-record! other 0 voices from)))
                        {:entry :process})))
      (is (thrown-with-msg?
           clojure.lang.ExceptionInfo
           #"copy-record! requires aggregate state"
           (dsp/compile (-> definition
                            (assoc :state
                                   [{:name 'solo
                                     :fields [{:name :a :type :float :init 0.0}]}])
                            (assoc-in [:body 0] '(copy-record! solo 0 solo 0)))
                        {:entry :process})))
      (is (thrown-with-msg?
           clojure.lang.ExceptionInfo
           #"read-only"
           (dsp/compile (assoc definition :state
                               [(assoc (first (:state definition)) :constant true)])
                        {:entry :process})))
      (is (thrown-with-msg?
           clojure.lang.ExceptionInfo
           #"copy-record! requires a target record and index"
           (dsp/compile (assoc-in definition [:body 0]
                                  '(copy-record! voices 0 voices))
                        {:entry :process}))))))

(deftest dynamic-memory-access-and-checks
  (let [definition {:dsp/kind :function
                    :name 'delayed-sample
                    :params [{:name 'sample :type :float}
                             {:name 'offset :type :int}]
                    :process {:input :sample
                              :controls [{:name :offset :type :int}]}
                    :return-type :float
                    :body ['(buffer-load :input offset)]}
        artifact (dsp/compile definition {:entry :process})
        input (float-array [10.0 20.0 30.0])
        output (float-array 2)]
    (is (= {:max-frame-offset 0
            :dynamic-index? true
            :element-bytes 4
            :alignment 4}
           (get-in artifact [:abi :memory :input])))
    (is (= [{:dsp/warning :dynamic-buffer-index
             :buffer-id :input
             :dsp/path [:memory :input]}]
           (:diagnostics (:abi artifact))))
    (dsp/process! artifact {:input input :output output :frames 2
                            :controls [1]})
    (is (= [20.0 30.0] (vec output)))
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo
         #"index is out of bounds"
         (dsp/process! artifact {:input input :output output :frames 1
                                 :controls [-1]})))
    (doseq [target [:jvm :js]]
      (is (= target
             (:target (dsp/compile definition {:target target :entry :process}))))))
  (let [artifact (dsp/compile shifted-buffer {:entry :process})]
    (is (= 1 (get-in artifact [:abi :memory :output :max-frame-offset])))
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo
         #"frame-access requirement"
         (dsp/invoke artifact (float-array [1.0 2.0])
                     (float-array [0.0 0.0]) 2 1.0)))))

(deftest strict-safety-refuses-what-diagnostics-warn-about
  ;; §6 P15: `:strict-safety?` turns the two IR-derived real-time flags -- a
  ;; dynamic index and an unbounded loop -- into a refusal with `:dsp/error
  ;; :unsafe-audio-path`. Default mode stays permissive, because a delay line's
  ;; `(mod …)` is a legitimate dynamic index; the library delay is therefore the
  ;; negative control: it must compile by default and be refused only when asked.
  (let [base {:dsp/kind :function
              :name 'scratch-bounds
              :params [{:name 'sample :type :float}]
              :process {:input :sample}
              :return-type :float
              :body ['(let [buf (array :float 2)] (aget buf 0))]}
        dynamic (assoc base
                       :params [{:name 'sample :type :float} {:name 'i :type :int}]
                       :process {:input :sample :controls [{:name 'i :type :int}]}
                       :body ['(let [buf (array :float 2)] (aget buf i))])]
    (testing "a static index is safe in both modes"
      (is (some? (dsp/compile base {:entry :process :strict-safety? true}))))
    (testing "a dynamic index warns by default and is refused under strict safety"
      (let [artifact (dsp/compile dynamic {:entry :process})]
        (is (true? (get-in artifact [:realtime :dynamic-indices?])))
        (is (some #(= :dynamic-array-index (:dsp/warning %))
                  (:diagnostics (:abi artifact)))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"not safe for a real-time audio path"
                            (dsp/compile dynamic
                                         {:entry :process :strict-safety? true}))))
    (testing "an unbounded loop is the other derived flag"
      (is (true? (get-in (dsp/compile #'sum-count) [:realtime :unbounded-loops?])))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"not safe for a real-time audio path"
                            (dsp/compile #'sum-count {:strict-safety? true}))))
    (testing "the library delay line is exactly the legitimate dynamic index"
      (is (true? (get-in (dsp/compile #'delay/feedback-delay {:entry :process})
                         [:realtime :dynamic-indices?])))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"not safe for a real-time audio path"
                            (dsp/compile #'delay/feedback-delay
                                         {:entry :process :strict-safety? true}))))))

(deftest diagnostics-cover-function-entries-and-retained-callees
  ;; §6 P15: `process-diagnostics` runs over a `:function` entry's own body and
  ;; over the retained callees a definition calls, so an entry's diagnostics
  ;; describe the whole definition -- and a callee's warning says which callee.
  (let [spin {:dsp/kind :function
              :name 'spin
              :params [{:name 'sample :type :float}]
              :return-type :float
              :body ['(let [x sample]
                        (while (< x 1.0) (set! x (+ x 0.1)))
                        x)]}]
    (testing "a function entry carries its own body's warnings"
      (let [artifact (dsp/compile spin {:target :interpreter})]
        (is (= [{:dsp/warning :unbounded-loop
                 :dsp/path [:frame-body :statements 1]}]
               (:diagnostics (:abi artifact))))
        (is (true? (get-in artifact [:realtime :unbounded-loops?])))))
    (testing "an entry with nothing to warn about says so, rather than omitting"
      (is (= [] (:diagnostics (:abi (dsp/compile gain {:target :interpreter}))))))
    (testing "a retained callee's warning is attributed to the callee"
      (let [outer (assoc spin :name 'outer :body ['(spin sample)])
            artifact (dsp/compile outer {:target :js :entry :process
                                         :definitions {'spin spin}})]
        (is (= [{:dsp/warning :unbounded-loop
                 :dsp/path [:frame-body :statements 1]
                 :dsp/definition 'spin}]
               (:diagnostics (:abi artifact))))
        (is (true? (get-in artifact [:realtime :unbounded-loops?])))))))
