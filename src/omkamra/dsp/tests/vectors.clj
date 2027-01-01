(ns omkamra.dsp.tests.vectors
  "The systematic operator vectors (P16).

  `omkamra.dsp.harness.vectors` is data; this namespace is what makes it a
  claim. Three things are checked here that nothing else can check:

  - that the vector table *is* the language's operator set, read off the linker
    rather than off the table itself;
  - that the pools mean what they say — a subnormal that is subnormal, an
    integer that is exact at both precisions, a table of conversions;
  - that the interpreter and the JVM answer identically for every vector, which
    is the JVM half of what the browser checks for JavaScript and Wasm."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.dsp :as dsp]
            [omkamra.dsp.harness.catalog :as catalog]
            [omkamra.dsp.harness.compare :as compare]
            [omkamra.dsp.harness.conformance :as conformance]
            [omkamra.dsp.harness.vectors :as vectors]
            [omkamra.dsp.linker :as linker]))

;; ---------------------------------------------------------------------------
;; The table is the language
;; ---------------------------------------------------------------------------

(deftest every-language-symbol-is-vectored-or-declared-structural
  (let [covered (vectors/covered-symbols)
        declared (into covered vectors/structural-forms)
        language (set linker/language-symbols)
        unknown (sort (remove language declared))
        uncovered (sort (remove declared language))]
    (testing "nothing is declared that the linker does not know"
      ;; A form that was removed from the language and left in the declaration
      ;; would make the other direction pass for the wrong reason.
      (is (empty? unknown)
          (str "not language symbols at all: " (vec unknown))))
    (testing "every operator has a vector"
      ;; The check that makes the table's claim a fact rather than a comment:
      ;; a new operator fails here until it is either vector-ed or named in
      ;; `vectors/structural-forms` as something the vectors do not cover.
      (is (empty? uncovered)
          (str "language symbols with no vector: " (vec uncovered))))))

(deftest the-vector-ids-and-names-are-unique
  ;; The id is what a browser check or an `:only` needle selects a case by, and
  ;; the definition name is what the JVM target names a class after.
  (is (= (count vectors/vector-cases)
         (count (distinct (map :id vectors/vector-cases)))))
  (is (= (count vectors/vector-cases)
         (count (distinct (map #(get-in % [:definition :name]) vectors/vector-cases)))))
  (testing "and the two registries stay apart"
    ;; The catalog's case count is quoted as what the parity table proves; a
    ;; vector that leaked into it would change that number by being added.
    (let [catalog-ids (into #{} (map :id catalog/all-cases))]
      (is (empty? (filter catalog-ids (map :id vectors/vector-cases)))))))

;; ---------------------------------------------------------------------------
;; The pools
;; ---------------------------------------------------------------------------

(deftest the-pools-hold-what-they-say
  (testing "each pool is the size the pair sweep reads as its radix"
    (is (= vectors/pool-size (count (vectors/float-pool :f32))))
    (is (= vectors/pool-size (count (vectors/float-pool :f64)))))
  (testing "the range ends of the f32 pool are the f32 ones"
    ;; `Float/MIN_VALUE` is the smallest positive *subnormal* and `MIN_NORMAL`
    ;; is where subnormals stop; getting either wrong would make the sweep test
    ;; something other than the precision it claims.
    (is (= Float/MIN_VALUE (float (vectors/smallest-subnormal :f32))))
    (is (= Float/MIN_NORMAL (float (get compare/min-normal :f32))))
    (is (= Float/MAX_VALUE (float (vectors/largest-finite :f32))))
    (is (compare/subnormal? :f32 (vectors/smallest-subnormal :f32)))
    (is (compare/subnormal? :f32 (vectors/largest-subnormal :f32)))
    (is (not (compare/subnormal? :f32 (get compare/min-normal :f32))))
    (is (< (double (vectors/largest-subnormal :f32))
           (double (get compare/min-normal :f32)))))
  (testing "and the f64 ones are the f64 ones"
    (is (= Double/MIN_VALUE (vectors/smallest-subnormal :f64)))
    (is (= Double/MIN_NORMAL (get compare/min-normal :f64)))
    (is (= Double/MAX_VALUE (vectors/largest-finite :f64)))
    (is (compare/subnormal? :f64 (vectors/smallest-subnormal :f64)))
    (is (compare/subnormal? :f64 (vectors/largest-subnormal :f64)))))

(deftest the-integer-pool-is-exact-at-both-precisions
  ;; The pool is carried by lanes, which are float regions, so every member has
  ;; to survive `float->int` as the same integer at f32 and f64 — otherwise the
  ;; two precisions would be testing different integers and the vector would be
  ;; two vectors.
  (is (= [0 1 -1 2 -2 3 -3
          255 -255 65536 -65536
          16777216 -16777216 2147483647 -2147483648]
         (mapv (fn [value] (int (float value))) vectors/int-pool)))
  ;; The pool holds the float *above* the integer range on purpose: it is what
  ;; the saturating conversion turns back into the maximum int, so the pair
  ;; (2147483648.0, 2147483647) is a boundary case rather than a mistake.
  (is (some #(> (double %) 2147483647.0) vectors/int-pool))
  (is (some #(= -2147483648.0 (double %)) vectors/int-pool)))

(deftest the-derived-pools-replace-what-their-names-say
  ;; Two of the pools are built by replacing a member of `float-pool`, so the
  ;; indices they replace are the one place a *position* stands for a meaning.
  ;; These are the assertions that keep the names honest. Vectors containing a
  ;; NaN never compare `=`, so the shared leaf rule does the comparing.
  (let [full (vectors/float-pool :f32)
        emulated (vectors/emulated-pool :f32)
        index vectors/pool-index
        same? (fn [a b] (and (= (count a) (count b))
                             (every? true? (map compare/matches? a b))))]
    (testing "every name still holds the value it names"
      (is (= Double/POSITIVE_INFINITY (double (nth full (:infinity index)))))
      (is (= Double/NEGATIVE_INFINITY (double (nth full (:negative-infinity index)))))
      (is (compare/subnormal? :f32 (nth full (:smallest-subnormal index))))
      (is (compare/subnormal? :f32 (nth full (:largest-subnormal index))))
      (is (= Float/MAX_VALUE (nth full (:largest-finite index)))))
    (testing "the emulated pool is that pool with its range ends bounded"
      (is (= vectors/pool-size (count emulated)))
      (is (same? (subvec full 0 9) (subvec emulated 0 9))
          "everything up to the NaN is untouched")
      (doseq [named [:infinity :negative-infinity :largest-finite]]
        (let [value (nth emulated (get index named))]
          (is (compare/finite? value))
          (is (< (Math/abs (double value)) 1.0e19)
              "inside the bound D101 documents"))))
    (testing "and a subnormal stays in it, because the emulation now reads one"
      ;; `log`/`pow` answered every subnormal with one number until the split
      ;; learned to normalize; the sweep reaching them again is the claim that it
      ;; does.
      (is (compare/subnormal? :f32 (nth emulated (:smallest-subnormal index))))
      (is (compare/subnormal? :f32 (nth emulated (:largest-subnormal index)))))))

(deftest the-divisor-pool-cannot-fault
  ;; A zero divisor traps in Wasm and throws on the JVM; `MIN / -1` traps too.
  ;; The pool is the reason a vector case never becomes a crash.
  (is (not-any? zero? vectors/divisor-pool))
  (is (not-any? #(= -1.0 (double %)) vectors/divisor-pool))
  (is (= vectors/pool-size (count vectors/divisor-pool))))

;; ---------------------------------------------------------------------------
;; The differential
;; ---------------------------------------------------------------------------

(defn- vector-report
  [case precision actual expected]
  (let [report (compare/report actual expected {:target :jvm :precision precision})]
    (str (:id case) " " (name precision) ": " (:count report)
         " difference(s), first " (pr-str (:first report)))))

(deftest the-interpreter-and-the-jvm-agree-on-every-vector
  (doseq [case vectors/cases
          precision (:precisions case)]
    (testing (str (:id case) " " (name precision))
      (let [plan (conformance/plan case precision)
            expected (conformance/run-plan
                      (conformance/target-artifact case precision :interpreter) plan)
            actual (conformance/run-plan
                    (conformance/target-artifact case precision :jvm) plan)
            matched? (conformance/results-match? :jvm precision actual expected)]
        (is matched?
            (when-not matched?
              (vector-report case precision actual expected)))))))

(deftest every-vector-case-runs-every-precision-it-declares
  ;; A case that declares two precisions and fails to compile at one of them
  ;; would be a silent half, which is the failure mode a differential cannot
  ;; see. Cheap, and it makes the count above trustworthy.
  (is (= (* 2 (count vectors/cases))
         (count (for [case vectors/cases
                      precision (:precisions case)]
                  [(:id case) precision]))))
  (is (every? #(= [:f32 :f64] (:precisions %)) vectors/cases)))

;; ---------------------------------------------------------------------------
;; The conversion's contract
;; ---------------------------------------------------------------------------

(deftest the-saturating-conversion-is-the-documented-table
  ;; The one place a vector states an expected value rather than asking the
  ;; interpreter: `:saturating` is a *contract* (§2, D97), so the answers are
  ;; written down and every path has to produce them.
  (let [case vectors/float-to-int-case]
    (doseq [precision (:precisions case)
            target [:interpreter :jvm]]
      (testing (str (name target) " " (name precision))
        (let [artifact (conformance/target-artifact case precision target)]
          ;; The inputs are rounded to the precision first: infinity is a
          ;; `Double` in the table but a `Float` is what an f32 entry takes.
          (is (= vectors/float-to-int-answers
                 (mapv #(dsp/invoke artifact (catalog/real precision %))
                       vectors/float-to-int-inputs))))))))

(deftest the-native-conversion-agrees-inside-the-range
  ;; `:native` is the host's conversion, so outside the integer range it is
  ;; *defined* to be whatever the host does — Wasm traps where the JVM saturates
  ;; — and there is nothing to assert. Inside the range every host truncates,
  ;; which is the half of the option a caller can rely on, and the list is per
  ;; precision for exactly that reason: `2147483647.0` is not an f32 value.
  (doseq [precision [:f32 :f64]]
    (testing (name precision)
      (let [artifact (dsp/compile (conformance/case-definition vectors/float-to-int-case)
                                  {:target :jvm :entry :function
                                   :precision precision :float->int :native})
            inputs (get vectors/float-to-int-native-inputs precision)]
        (is (= (mapv #(long (double %)) inputs)
               (mapv #(dsp/invoke artifact %) inputs)))))))

;; ---------------------------------------------------------------------------
;; The derived builtins' edges (§3.8)
;; ---------------------------------------------------------------------------

(deftest derived-builtins-guard-their-edges
  ;; The vectors sweep a pool; these pin the values a pool is unlikely to hold in
  ;; the right combination — `quot`'s D12 guards and `bit-test`'s index 31, whose
  ;; `1 << 31` is the signed `-2147483648`.
  (let [invoke (fn [definition & args]
                 (apply dsp/invoke
                        (dsp/compile definition {:target :jvm :entry :function})
                        args))
        int-binary (fn [name body]
                     {:dsp/kind :function :name name
                      :params [{:name 'a :type :int} {:name 'b :type :int}]
                      :return-type :int :body [body]})]
    (testing "quot is integer division with the / guards"
      (is (= 2 (invoke (int-binary 'quot-7-3 '(quot a b)) 7 3)))
      (is (= -2 (invoke (int-binary 'quot-neg-7-3 '(quot a b)) -7 3)))
      (is (= 0 (invoke (int-binary 'quot-zero '(quot a b)) 5 0)))
      (is (= -2147483648 (invoke (int-binary 'quot-min-neg1 '(quot a b))
                                 -2147483648 -1))))
    (testing "bit-set and bit-clear at the sign bit"
      (is (= 2 (invoke (int-binary 'bit-set-1 '(bit-set a b)) 0 1)))
      (is (= -2147483648 (invoke (int-binary 'bit-set-31 '(bit-set a b)) 0 31)))
      (is (= 0 (invoke (int-binary 'bit-clear-1 '(bit-clear a b)) 2 1)))
      (is (= 0 (invoke (int-binary 'bit-clear-31 '(bit-clear a b)) -2147483648 31))))
    (testing "bit-test at indices 0, 15, 30, and 31"
      (doseq [[n set-value] [[0 1] [15 32768] [30 1073741824] [31 -2147483648]]]
        (is (= 1 (invoke {:dsp/kind :function :name (symbol (str "bit-test-" n))
                          :params [{:name 'a :type :int}] :return-type :int
                          :body [(list 'bool->int (list 'bit-test 'a n))]}
                         set-value))
            (str "bit " n " is set in " set-value))))
    (testing "the int clamp overload"
      (is (= 10 (invoke {:dsp/kind :function :name 'clamp-int
                         :params [{:name 'x :type :int}]
                         :return-type :int
                         :body ['(clamp x 0 10)]}
                        15)))
      (is (= -5 (invoke {:dsp/kind :function :name 'clamp-neg
                         :params [{:name 'x :type :int}]
                         :return-type :int
                         :body ['(clamp x -5 5)]}
                        -9))))))

;; ---------------------------------------------------------------------------
;; R5: the vectors are only worth running if a difference can be read back
;; ---------------------------------------------------------------------------

(deftest a-vector-mismatch-names-its-path-and-its-kind
  ;; The negative control for this checkpoint, kept as a test. One zero's sign
  ;; is flipped in one frame of one block of one vector; the report has to say
  ;; *which* frame and *which* kind of difference, because that is the whole
  ;; difference between a report and a boolean.
  (let [case (vectors/case-by-id :vector-mul)
        plan (conformance/plan case :f32)
        expected (conformance/run-plan
                  (conformance/target-artifact case :f32 :interpreter) plan)
        report (compare/report (assoc-in expected [1 0] -0.0) expected
                               {:target :jvm :precision :f32})]
    (is (false? (:match? report)))
    (is (= 1 (:count report)))
    (is (= [1 0] (:path (:first report))))
    (is (= :signed-zero (:kind (:first report))))
    (is (= 0.0 (:expected (:first report))))
    (is (= -0.0 (:actual (:first report))))))
