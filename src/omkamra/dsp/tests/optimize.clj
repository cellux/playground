(ns omkamra.dsp.tests.optimize
  "Differential tests for `:optimize true` (P15).

  The contract is *bitwise* equality with the unoptimized program, on every
  target and at either precision, so these compile each definition twice and
  compare the output's raw bits — never a tolerance. A pass that changes a
  number would show up here as a bit difference, which is the whole point."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.dsp :as dsp]
            [omkamra.dsp.harness.catalog :as catalog]
            [omkamra.dsp.harness.conformance :as conformance]
            [omkamra.dsp.ir.optimize :as optimize]))

(defn- emitted-size
  "The emitted text of every shared process case at one target, summed."
  [target optimize]
  (reduce +
          (for [c catalog/cases
                :let [artifact (dsp/compile (conformance/case-definition c)
                                            {:target target :entry :process
                                             :precision :f32
                                             :optimize optimize})]]
            (count (case target
                     :js (:source artifact)
                     :wasm (:wat artifact))))))

(deftest optimize-reduces-emitted-size-on-catalog-fixtures
  ;; The other half of the acceptance: the passes must actually shrink the
  ;; emitted code, not only preserve its bits. The whole shared process catalog,
  ;; per target, as the emitted text's length.
  (let [js-plain (emitted-size :js false)
        js-optimized (emitted-size :js true)
        wasm-plain (emitted-size :wasm false)
        wasm-optimized (emitted-size :wasm true)]
    (is (< js-optimized js-plain)
        (str "optimized JavaScript must be smaller: " js-optimized " < " js-plain))
    (is (< wasm-optimized wasm-plain)
        (str "optimized Wasm must be smaller: " wasm-optimized " < " wasm-plain))))

(defn- raw-bits [precision value]
  (if (= :f32 precision)
    (Float/floatToRawIntBits (float value))
    (Double/doubleToRawLongBits (double value))))

(defn- invoke-pair
  "The raw bits of `definition` invoked with `args`, optimized and not."
  [definition target precision args]
  (let [plain (dsp/compile definition {:target target :precision precision})
        optimized (dsp/compile definition {:target target :precision precision
                                           :optimize true})]
    [(raw-bits precision (apply dsp/invoke plain args))
     (raw-bits precision (apply dsp/invoke optimized args))]))

(def ^:private function-cases
  "One entry per pass and per hazard. `:definition` is a function entry and
  `:tuples` are the arguments it is driven with."
  [{:name "a constant product folds"
    :definition {:dsp/kind :function :name 'const-product
                 :params [{:name 'x :type :float}]
                 :return-type :float
                 :body ['(+ x (* 0.1 0.2))]}
    :tuples [[0.0] [1.0] [-0.0] [3.5] [1.0e-40]]}
   {:name "a float addition folds and narrows before it combines"
    :definition {:dsp/kind :function :name 'const-sum
                 :params [{:name 'x :type :float}]
                 :return-type :float
                 :body ['(+ x (+ 1.1 2.2))]}
    :tuples [[0.0] [1.0] [-1.0]]}
   {:name "the sign of zero survives folding"
    :definition {:dsp/kind :function :name 'zero-sign
                 :params [{:name 'x :type :float}]
                 :return-type :float
                 :body ['(+ x (* -0.0 1.0))]}
    :tuples [[0.0] [-0.0] [2.0]]}
   {:name "an integer add folds with 32-bit wrap"
    :definition {:dsp/kind :function :name 'int-wrap
                 :params [{:name 'i :type :int}]
                 :return-type :int
                 :body ['(+ i 2147483647)]}
    :tuples [[0] [1] [-1] [2147483647]]}
   {:name "an integer subtraction folds"
    :definition {:dsp/kind :function :name 'int-subtract
                 :params [{:name 'i :type :int}]
                 :return-type :int
                 :body ['(+ i (- 5 9))]}
    :tuples [[0] [1] [-1]]}
   {:name "a float subtraction folds and narrows"
    :definition {:dsp/kind :function :name 'float-subtract
                 :params [{:name 'x :type :float}]
                 :return-type :float
                 :body ['(+ x (- 1.1 0.2))]}
    :tuples [[0.0] [1.0] [-1.0]]}
   {:name "an integer division folds, including INT_MIN / -1"
    :definition {:dsp/kind :function :name 'int-divide
                 :params [{:name 'i :type :int}]
                 :return-type :int
                 :body ['(/ i -1)]}
    :tuples [[1] [-7] [2147483647] [Integer/MIN_VALUE]]}
   {:name "a bitwise shift folds with the distance masked"
    :definition {:dsp/kind :function :name 'shift
                 :params [{:name 'i :type :int}]
                 :return-type :int
                 :body ['(bit-shift-left i 33)]}
    :tuples [[1] [3] [-1]]}
   {:name "a comparison of constants folds"
    :definition {:dsp/kind :function :name 'comp
                 :params [{:name 'x :type :float}]
                 :return-type :float
                 :body ['(if (< 1.0 2.0) x (* x 3.0))]}
    :tuples [[2.0] [-2.0] [0.0]]}
   {:name "a constant branch is unreachable on one side"
    :definition {:dsp/kind :function :name 'branch
                 :params [{:name 'x :type :float}]
                 :return-type :float
                 :body ['(if (> 2.0 1.0) (+ x 1.0) (- x 1.0))]}
    :tuples [[0.0] [5.0] [-5.0]]}
   {:name "a dead local disappears without changing the value"
    :definition {:dsp/kind :function :name 'dead-local
                 :params [{:name 'x :type :float}]
                 :return-type :float
                 :body ['(let [unused (* 3.0 4.0)] (+ x unused))]}
    :tuples [[1.0] [2.0]]}
   {:name "a never-read declaration disappears"
    :definition {:dsp/kind :function :name 'never-read
                 :params [{:name 'x :type :float}]
                 :return-type :float
                 :body ['(let [unused (+ 3.0 4.0) live x] live)]}
    :tuples [[1.0] [2.0]]}
   {:name "a builtin of a constant folds"
    :definition {:dsp/kind :function :name 'builtin-fold
                 :params [{:name 'x :type :float}]
                 :return-type :float
                 :body ['(+ x (floor 2.7))]}
    :tuples [[0.0] [1.0] [-1.0]]}
   {:name "a local copy of a parameter propagates"
    :definition {:dsp/kind :function :name 'copy
                 :params [{:name 'x :type :float}]
                 :return-type :float
                 :body ['(let [a x] (+ a (* a 0.5)))]}
    :tuples [[1.0] [-2.0] [0.0]]}
   {:name "a repeated subexpression is bound once"
    :definition {:dsp/kind :function :name 'repeated
                 :params [{:name 'x :type :float}]
                 :return-type :float
                 :body ['(+ (* x 0.5) (* x 0.5))]}
    :tuples [[0.0] [1.0] [-3.5] [-0.0] [1.0e-40]]}
   {:name "identical declarations share one initializer"
    :definition {:dsp/kind :function :name 'identical
                 :params [{:name 'x :type :float}]
                 :return-type :float
                 :body ['(let [a (+ (* x 2.0) 1.0) b (+ (* x 2.0) 1.0)] (+ a b))]}
    :tuples [[0.0] [1.0] [-2.5]]}
   {:name "a loop with a constant-false condition is removed"
    :definition {:dsp/kind :function :name 'dead-loop
                 :params [{:name 'x :type :float}]
                 :return-type :float
                 :body ['(let [y x]
                           (while (< 2.0 1.0) (set! y (+ y 1.0)))
                           y)]}
    :tuples [[1.0] [2.0] [-1.0]]}
   {:name "a NaN comparison is bitwise the same either way"
    :definition {:dsp/kind :function :name 'nan-compare
                 :params [{:name 'x :type :float}]
                 :return-type :float
                 :body ['(if (= x x) 1.0 0.0)]}
    ;; A finite stand-in for infinity: the JVM adapter narrows an f32 argument
    ;; with `(float x)`, and Clojure's cast refuses a double infinity (it is
    ;; greater than `Float/MAX_VALUE`), which is a separate question from
    ;; optimization.
    :tuples [[1.0] [Double/NaN] [1.0e30]]}])

(deftest optimize-is-bitwise-equal-on-the-jvm-and-interpreter
  (doseq [{:keys [name definition tuples]} function-cases
          target [:jvm :interpreter]
          precision [:f32 :f64]
          :let [pairs (mapv #(invoke-pair definition target precision %) tuples)]]
    (is (every? (fn [[plain optimized]] (= plain optimized)) pairs)
        (str name " | " target " " precision " | " (pr-str pairs)))))

(deftest optimize-actually-changes-the-body-it-is-given
  ;; A differential test is only meaningful if the optimizer did something. These
  ;; pin that it did, so a pass that silently stopped working would not leave the
  ;; differential vacuously green.
  (let [definition {:dsp/kind :function :name 'folds
                    :params [{:name 'x :type :float}]
                    :return-type :float
                    :body ['(+ x (* 3.0 4.0))]}
        plain (:body (:ir (dsp/compile definition {:target :interpreter})))
        optimized (:body (:ir (dsp/compile definition
                                           {:target :interpreter :optimize true})))]
    (is (not= plain optimized))
    (is (some #(= :const (:op %)) (tree-seq coll? seq optimized)))
    (is (< (count (pr-str optimized)) (count (pr-str plain)))))
  (testing "copy propagation removes the copied local"
    (let [definition {:dsp/kind :function :name 'copy
                      :params [{:name 'x :type :float}]
                      :return-type :float
                      :body ['(let [a x] (+ a (* a 0.5)))]}
          declares (fn [ir] (count (filter #(= :declare (:op %)) (tree-seq coll? seq ir))))
          plain (declares (:body (:ir (dsp/compile definition {:target :interpreter}))))
          optimized (declares (:body (:ir (dsp/compile definition
                                                       {:target :interpreter
                                                        :optimize true}))))]
      (is (< optimized plain)
          "the copy is propagated and its declaration removed"))))

(deftest optimize-keeps-a-branch-that-owns-a-call
  ;; The call-partition invariant: a discarded branch containing a call is kept,
  ;; because its partition must keep its call site.
  (let [callee {:dsp/kind :function :name 'callee
                :params [{:name 'sample :type :float}]
                :process {:input :sample}
                :return-type :float
                :body ['(* sample 2.0)]}
        caller {:dsp/kind :function :name 'caller
                :params [{:name 'sample :type :float}]
                :process {:input :sample}
                :return-type :float
                :body ['(if (< 1.0 2.0) (callee sample) 0.0)]}
        plain (dsp/compile caller {:target :interpreter :entry :process
                                   :definitions {'callee callee}})
        optimized (dsp/compile caller {:target :interpreter :entry :process
                                       :optimize true
                                       :definitions {'callee callee}})]
    (is (= (get-in plain [:abi :call-partitions])
           (get-in optimized [:abi :call-partitions]))
        "optimization neither drops, merges, nor reorders call partitions")))

(defn- process-bits
  [definition precision options input]
  (let [artifact (dsp/compile definition
                              (merge {:target :interpreter :precision precision
                                      :entry :process} options))
        n (count input)
        in (if (= :f32 precision) (float-array input) (double-array input))
        out (if (= :f32 precision) (float-array n) (double-array n))]
    (dsp/process! artifact {:input in :output out :frames n})
    (mapv #(raw-bits precision (aget out %)) (range n))))

(deftest optimize-is-bitwise-equal-for-a-process-entry
  (let [definition {:dsp/kind :function :name 'processor
                    :params [{:name 'sample :type :float}]
                    :process {:input :sample}
                    :return-type :float
                    :body ['(if (< 1.0 2.0) (* sample 0.5) (+ sample 100.0))]}
        input [0.0 1.0 -1.0 -0.0 0.25 1.0e-40]]
    (doseq [precision [:f32 :f64]]
      (is (= (process-bits definition precision {} input)
             (process-bits definition precision {:optimize true} input))
          (str "process entry, " precision)))))

;; ---------------------------------------------------------------------------
;; The passes themselves, on hand-built IR
;; ---------------------------------------------------------------------------
;;
;; The differential tests above say the optimizer never changes a number. These
;; say what it does, and — just as much — what it refuses to do: every refusal
;; below is a rule a plausible "improvement" would break, and the suite is the
;; thing that has to notice. Each block reads the locals it declares, so the
;; earlier dead-local pass cannot remove the very statement under test.

(defn- local-node [name type] {:op :local :name name :type type})
(defn- const-node [value] {:op :const :type :float :value value})
(defn- binary-node [operator left right]
  {:op :binary :operator operator :left left :right right :type :float})
(defn- load-node []
  {:op :buffer-load :buffer-id :input :channel 0
   :index {:op :frame :type :int} :type :float})
(defn- state-node [] {:op :state-load :state-id 's :index 0 :type :float})
(defn- call-node [] {:op :call :callee 'f :args [] :type :float})
(defn- block-of [& statements] {:op :block :statements (vec statements)})
(defn- declare-node [name init] {:op :declare :name name :type :float :init init})
(defn- return-node [name] {:op :return :value (local-node name :float)})
(defn- return-both [a b]
  {:op :return :value (binary-node :+ (local-node a :float) (local-node b :float))})
(defn- nodes-with [op value] (count (filter #(= op (:op %)) (tree-seq coll? seq value))))

(def ^:private doubled
  "`(* (load) 0.5)`: four nodes, so hoisting it is size-neutral."
  (binary-node :* (load-node) (const-node 0.5)))

(deftest stateless-cse-binds-a-repeated-subexpression-once
  (let [optimized (optimize/optimize-block
                   (block-of (declare-node 'out (binary-node :+ doubled doubled))
                             (return-node 'out))
                   :f32)
        statements (:statements optimized)]
    (is (= 1 (nodes-with :buffer-load optimized))
        "the input is read once instead of twice")
    (is (= 3 (count statements))
        "the hoisted declaration, then the statement it was taken out of")
    (is (= (binary-node :+ (local-node 'hoisted__1 :float)
                        (local-node 'hoisted__1 :float))
           (:init (second statements)))
        "both occurrences read the one hoisted local")))

(deftest stateless-cse-does-not-bind-a-bare-local-or-constant
  (let [block (block-of (declare-node 'out (binary-node :+ (local-node 'x :float)
                                                        (local-node 'x :float)))
                        (return-node 'out))]
    (is (= block (optimize/optimize-block block :f32))
        "reading a local twice is already free, so the statement is unchanged")))

(deftest stateless-cse-leaves-a-calling-statement-alone
  (let [optimized (optimize/optimize-block
                   (block-of (declare-node 'out (binary-node :+
                                                             (binary-node :+ doubled
                                                                          (call-node))
                                                             doubled))
                             (return-node 'out))
                   :f32)]
    (is (= 2 (nodes-with :buffer-load optimized))
        "a call between two reads is exactly what makes the second read a
         different value, so the statement is left alone")))

(deftest stateless-cse-does-not-hoist-a-loop-condition
  (let [optimized (optimize/optimize-block
                   (block-of {:op :while
                              :condition (binary-node :> doubled doubled)
                              :body (block-of)})
                   :f32)]
    (is (= 2 (nodes-with :buffer-load optimized))
        "a loop condition is evaluated once per iteration, so a declaration
         moved before the loop would freeze a value the loop changes")))

(deftest stateless-cse-does-not-rewrite-a-branch
  (let [optimized (optimize/optimize-block
                   (block-of {:op :if
                              :condition (binary-node :> doubled doubled)
                              :then (block-of (declare-node 'a doubled)
                                              (return-node 'a))
                              :else (block-of)})
                   :f32)]
    (is (= 2 (nodes-with :buffer-load optimized))
        "the condition's value was computed before the branch, so the branch's
         own occurrence stays where it is — the two are not the same value")))

(defn- shared-initializer
  "A five-node initializer over `x`: large enough that deduping it is a saving,
  and — with `x` unassigned — invariant across a block."
  [x]
  (binary-node :+ (binary-node :* (local-node x :float) (const-node 2.0))
               (const-node 1.0)))

(deftest identical-declarations-share-one-initializer
  (let [init (shared-initializer 'x)
        optimized (optimize/optimize-block
                   (block-of (declare-node 'a init)
                             (declare-node 'b init)
                             (return-both 'a 'b))
                   :f32)]
    (is (= (local-node 'a :float) (:init (second (:statements optimized))))
        "the second declaration reads the first, in one step")))

(deftest identical-declarations-that-read-memory-are-left-alone
  (let [init (binary-node :+ (binary-node :* (state-node) (const-node 2.0))
                          (const-node 1.0))
        optimized (optimize/optimize-block
                   (block-of (declare-node 'a init)
                             (declare-node 'b init)
                             (return-both 'a 'b))
                   :f32)]
    (is (= 2 (nodes-with :state-load optimized))
        "a state read can change between two statements, so only a declaration
         built from calls-free, load-free nodes is shared")))

(deftest identical-declarations-that-read-an-assigned-local-are-left-alone
  (let [init (shared-initializer 'x)
        optimized (optimize/optimize-block
                   (block-of {:op :assign :name 'x :type :float :value (const-node 1.0)}
                             (declare-node 'a init)
                             (declare-node 'b init)
                             (return-both 'a 'b))
                   :f32)]
    (is (= 2 (count (filter #(= init (:init %)) (tree-seq coll? seq optimized))))
        "the local is written in the block, so no later read may be folded to an
         earlier one")))

(deftest optimize-does-less-work-on-a-repeated-subexpression
  ;; The size test says the passes shrink the output; this says they remove
  ;; *work*, which is the other half of what `:optimize true` claims and the only
  ;; half that is deterministic enough to assert in a suite.
  (let [case (catalog/case-by-id :repeated-subexpression)
        definition (conformance/case-definition case)
        loads (fn [optimize]
                (nodes-with :buffer-load
                            (:frame-body
                             (:ir (dsp/compile definition {:target :interpreter
                                                           :entry :process
                                                           :optimize optimize})))))]
    (is (= 2 (loads false)) "the plain kernel computes the expression twice")
    (is (= 1 (loads true)) "the optimized kernel computes it once")))

(defn- logical-node
  "A `:logical` node, the shape the lowering builds for `and`/`or`."
  [operator a b]
  {:op :logical :operator operator :args [a b] :type :boolean})

(deftest a-short-circuit-fold-keeps-an-effectful-operand
  ;; `fold-logical` may drop an operand only when it is pure: the unoptimized IR
  ;; evaluates both, and a dropped `:call` leaves its call partition unused,
  ;; which breaks the fused kernels' slot/partition invariant (follow-up 1.8).
  (let [false-const {:op :const :type :boolean :value false}
        true-const {:op :const :type :boolean :value true}
        and-optimized (optimize/optimize-block
                       (block-of {:op :return
                                  :value (logical-node :and false-const (call-node))})
                       :f32)
        or-optimized (optimize/optimize-block
                      (block-of {:op :return
                                 :value (logical-node :or true-const (call-node))})
                      :f32)]
    (is (= 1 (nodes-with :call and-optimized))
        "`(and false (f))` keeps the call rather than folding the whole form to false")
    (is (= 1 (nodes-with :call or-optimized))
        "`(or true (f))` keeps the call rather than folding the whole form to true")))

(deftest a-short-circuit-fold-still-drops-a-pure-operand
  (let [false-const {:op :const :type :boolean :value false}
        true-const {:op :const :type :boolean :value true}
        and-optimized (optimize/optimize-block
                       (block-of {:op :return
                                  :value (logical-node :and false-const true-const)})
                       :f32)]
    (is (zero? (nodes-with :logical and-optimized))
        "with both operands pure the identity still folds, so the pass is not disabled")))
