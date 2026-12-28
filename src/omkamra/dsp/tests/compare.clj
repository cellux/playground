(ns omkamra.dsp.tests.compare
  "The harness's one comparator (P16).

  Two things are pinned here rather than described. The *exact* leaf rule, because
  it is subtler than `=` in ways that themselves differ by platform — and because
  it is the rule both worlds now share, so a change to it changes what every
  differential in the project proves. And the *report* a difference arrives in: a
  path, a kind, and a reading of how far apart two numbers are, which is what makes
  a failure readable without arithmetic.

  The text case is pinned in `omkamra.dsp.tests.harness`, where it lives, because a
  difference inside a string is not a difference about equality at all."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.dsp.harness.compare :as compare]))

(deftest the-leaf-rule-is-exact
  (testing "NaN is the same value as NaN, and a number is not"
    (is (compare/matches? ##NaN ##NaN))
    (is (not (compare/matches? ##NaN 1.0))))
  (testing "NaN is compared by payload, and a difference says it is one"
    ;; A NaN that is computed, stored and read back keeps its payload, so this is
    ;; the ordinary case; a payload that differs is a difference, and the kind
    ;; says which of the two NaN questions is being asked.
    (let [canonical ##NaN
          other (Double/longBitsToDouble 0x7ff8000000000001)]
      (is (compare/matches? canonical (Double/longBitsToDouble
                                       (Double/doubleToRawLongBits canonical))))
      (is (not (compare/matches? canonical other)))
      (is (= :nan (:kind (compare/difference canonical other))))))
  (testing "signed zero is a different value from unsigned zero"
    (is (compare/matches? 0.0 0.0))
    (is (not (compare/matches? -0.0 0.0)))
    (is (not (compare/matches? 0.0 -0.0))))
  (testing "an integral float is the integer that looks like it"
    (is (compare/matches? 1.0 1))
    (is (compare/matches? 2 2.0)))
  (testing "values that are not numbers are compared as themselves"
    (is (compare/matches? :float :float))
    (is (not (compare/matches? :float :int)))
    (is (compare/matches? "a" "a"))))

(deftest the-tolerance-is-for-the-target-that-emulates
  (testing "a wasm transcendental may differ by the documented bound"
    (is (compare/scalar-match? :wasm :f32 0.5000005 0.5))
    (is (compare/scalar-match? :wasm :f64 (+ 0.5 1.0e-11) 0.5)))
  (testing "the interpreter and the JVM may not"
    (is (not (compare/scalar-match? :jvm :f32 0.5000005 0.5)))
    (is (not (compare/scalar-match? :interpreter :f32 0.5000005 0.5))))
  (testing "and a narrower precision is a looser bound"
    (is (not (compare/scalar-match? :wasm :f64 (+ 0.5 1.0e-6) 0.5))))
  (testing "an infinity is a difference, never a rounding"
    (is (not (compare/scalar-match? :wasm :f32 ##Inf 1.0e30)))
    (is (not (compare/within-tolerance? :f32 ##Inf 1.0)))))

(deftest a-difference-carries-a-path-and-a-kind
  (testing "a plain value, at the path that reaches it"
    (let [difference (compare/difference {:a [1 2 {:b 3.5}]} {:a [1 2 {:b 2.5}]})]
      (is (= [:a 2 :b] (:path difference)))
      (is (= :value (:kind difference)))
      (is (= 3.5 (:actual difference)))
      (is (= 2.5 (:expected difference)))
      ;; 3.5 against 2.5, so a relative reading of 1.0 in 2.5.
      (is (< (Math/abs (- (:rel-diff difference) (/ 1.0 2.5))) 1.0e-12))))
  (testing "signed zero, which `=` cannot see"
    (let [difference (compare/difference -0.0 0.0)]
      (is (= :signed-zero (:kind difference)))
      (is (true? (:signed-zero? difference)))))
  (testing "a NaN has a kind of its own"
    (let [difference (compare/difference ##NaN 1.0)]
      (is (= :nan (:kind difference)))
      (is (true? (:nan? difference)))))
  (testing "two infinities are not a rounding"
    (is (= :non-finite (:kind (compare/difference ##Inf ##-Inf)))))
  (testing "a type difference is reported as one"
    (is (= :type (:kind (compare/difference 1.0 :float)))))
  (testing "a length difference says both lengths"
    (let [difference (compare/difference [1 2 3] [1 2 3 4])]
      (is (= :length (:kind difference)))
      (is (= [3] (:path difference)))
      (is (= [3 4] (:lengths difference)))))
  (testing "a missing key is reported as the key sets, not as an absent value"
    (let [difference (compare/difference {:a 1 :b 2} {:a 1 :c 2})]
      (is (= :key (:kind difference)))
      (is (= [":a" ":b"] (:actual difference)))
      (is (= [":a" ":c"] (:expected difference)))))
  (testing "a set difference is about the whole set"
    (is (= :set (:kind (compare/difference #{1 2} #{1 2 3})))))
  (testing "and two collections of different shapes say so"
    (is (= :shape (:kind (compare/difference [1] {1 2})))))
  (testing "text says which line, in the path"
    (let [difference (compare/difference "(module)\n(memory 1)"
                                         "(module)\n(memory 2)")]
      (is (= :text (:kind difference)))
      (is (= [1] (:path difference)))
      (is (string? (:actual difference))))))

(deftest subnormals-are-where-a-last-bit-differs
  (is (compare/subnormal? :f32 1.0e-40))
  (is (compare/subnormal? :f64 1.0e-320))
  (is (not (compare/subnormal? :f32 1.0e-30)))
  (is (not (compare/subnormal? :f32 0.0)))
  (testing "and a difference that involves one says so"
    (is (true? (:subnormal? (compare/difference 1.0e-40 1.0e-30
                                                {:precision :f32}))))))

(deftest a-report-counts-every-difference-and-keeps-a-few
  (let [matching (compare/report [1 2] [1 2])
        short (compare/report [1 2] [3 2])
        many (compare/report (vec (range 20)) (mapv inc (range 20)))]
    (testing "a match says so, and has no numbers to report"
      (is (true? (:match? matching)))
      (is (zero? (:count matching)))
      (is (empty? (:differences matching)))
      (is (false? (:truncated? matching)))
      (is (nil? (:max-abs-diff matching))))
    (testing "the count is every difference, the list is the first few"
      (is (= 1 (:count short)))
      (is (= 20 (:count many)))
      (is (= compare/max-kept-differences (count (:differences many))))
      (is (true? (:truncated? many)))
      (is (false? (:truncated? short))))
    (testing "the first difference is the first one"
      (is (= [0] (:path (:first short)))))
    (testing "and a truncated list does not truncate the maximum"
      ;; Nineteen differences of 1, and one of 100 — which is in the truncated
      ;; part, so a maximum read off the kept list would miss it.
      (let [report (compare/report (conj (vec (range 19)) 0)
                                   (conj (vec (range 1 20)) 100))]
        (is (= 20 (:count report)))
        (is (= compare/max-kept-differences (count (:differences report))))
        (is (= 100.0 (:max-abs-diff report)))))))

(deftest a-result-is-compared-recursively
  (testing "the order is actual, then expected — the order every function takes"
    (is (compare/results-match? :jvm :f32 [[1.0 2.0]] [[1.0 2.0]]))
    (is (not (compare/results-match? :jvm :f32 [[1.0 2.0]] [[1.0 2.5]]))))
  (testing "a different block count is not a match"
    (is (not (compare/results-match? :jvm :f32 [[1.0]] [[1.0 2.0]]))))
  (testing "and a wasm transcendental is forgiven inside a block"
    (is (compare/results-match? :wasm :f32 [[0.5 0.5000005]] [[0.5 0.5]]))))
