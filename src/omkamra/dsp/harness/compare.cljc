(ns omkamra.dsp.harness.compare
  "One comparator for the harness, in both worlds.

  Every differential this project runs asks the same question — is this target's
  answer the interpreter's answer? — and the answer has to mean the same thing on
  the JVM and in the page. It did not: the leaf rule, the tolerance for a target
  that emulates a transcendental, and the recursive walk over a result existed
  twice, once per side, with a comment in `conformance.clj` admitting that the
  page's copy was the live one. They live here now, as `.cljc`, and
  `conformance.clj` and the page both read this.

  **Exactness is subtler than `=`, and the reasons are the same in both worlds.**
  `(= 0 0.0)` is false in Clojure and true in ClojureScript, so equality itself
  differs by platform. `(= NaN NaN)` is false on both, which would report a
  difference where the two results hold the same value. `0.0` and `-0.0` are `=`
  while being different values, which would hide a real difference.

  **NaN is compared by payload, not canonicalized, and a difference says so.**
  Two NaNs with the same bits match — the ordinary case, since a NaN that is
  computed, stored, and read back keeps its payload. Two NaNs whose payloads
  differ do not, and arrive as `:kind :nan`, so a reader is told which of the two
  it is looking at rather than having to work it out from `##NaN` against
  `##NaN`. So numbers are
  compared by *bit pattern* — `Double/doubleToRawLongBits` on the JVM,
  `Object.is` in the page — which also makes the comparison fair: an integral
  float and the integer that looks like it compare equal, because on one of the two
  platforms they are the same value, and the type they might disagree about is
  carried by a `:type` field rather than by the value.

  **The tolerance is narrow, named, and for one target.** A Wasm transcendental is
  an emulation rather than a host call, so its last bit cannot be reproduced
  (`D14`): `:wasm` is allowed a relative and an absolute bound per precision, and
  no other target is. A value that is not finite on both sides is never within
  tolerance — an emulation that overflowed to infinity is a difference, not a
  rounding.

  **A difference is a place, with a kind.** `difference` answers
  `{:path [..] :kind .. :actual .. :expected ..}` — the path of keys and indices
  that reaches it — and `report` answers the whole comparison:
  `{:match? :count :differences :truncated? :first :max-abs-diff}`. The kind is
  what makes a failure readable without arithmetic: `:signed-zero`, `:nan`,
  `:non-finite`, `:value`, `:type`, `:length`, `:key`, `:set`, `:shape`, `:text`.
  `:count` and `:max-abs-diff` cover *every* difference while `:differences` keeps
  the first `max-kept-differences` — a truncated list must not turn a count into
  one, and a maximum is exactly the statistic that must not be truncated."
  (:require [clojure.string :as str]))

;; ---------------------------------------------------------------------------
;; The leaf rule
;; ---------------------------------------------------------------------------

(defn- same-number?
  "Numbers compared by bit pattern, which is what makes NaN equal to NaN, signed
  zero different from unsigned zero, and an integral float equal to the integer
  that looks like it."
  [a b]
  #?(:clj (= (Double/doubleToRawLongBits (double a))
             (Double/doubleToRawLongBits (double b)))
     :cljs (js/Object.is a b)))

(defn matches?
  "Whether two non-collection values are the same value — exactly.

  The harness's scalar rule, and the leaf rule of the walk below; `diff`'s
  `same-leaf?` was the same function under another name, and this is it."
  [actual expected]
  (if (and (number? actual) (number? expected))
    (same-number? actual expected)
    (= actual expected)))

(defn nan?
  "True when `x` is a number and a NaN. In ClojureScript `isNaN` is true of
  everything that is not a number, so the type is checked first."
  [x]
  (and (number? x)
       #?(:clj (Double/isNaN (double x))
          :cljs (js/Number.isNaN x))))

(defn finite?
  "True when `x` is a number, and neither infinite nor a NaN."
  [x]
  (and (number? x)
       #?(:clj (Double/isFinite (double x))
          :cljs (js/Number.isFinite x))))

(defn signed-zero-difference?
  "True when both are zero with different signs, which `=` cannot see. The sign
  is read back through the reciprocal, so this needs no bit access."
  [a b]
  (and (number? a)
       (number? b)
       (zero? a)
       (zero? b)
       (not= (neg? (/ 1.0 (double a))) (neg? (/ 1.0 (double b))))))

(def min-normal
  "The smallest positive *normal* value at each precision: below it a number is a
  subnormal, where an emulation and a host float are the likeliest of all to
  disagree about the last bit — and where a report that said only \"a difference\"
  would leave the reader with nothing to look at."
  {:f32 1.17549435082228750797e-38
   :f64 2.22507385850720138309e-308})

(defn subnormal?
  "True when `x` is a non-zero, finite magnitude below the precision's smallest
  normal value."
  [precision x]
  (and (number? x)
       (finite? x)
       (not (zero? x))
       (< (Math/abs (double x)) (double (get min-normal (or precision :f64))))))

;; ---------------------------------------------------------------------------
;; The one tolerance, and who may use it
;; ---------------------------------------------------------------------------

(def transcendental-tolerance
  "The narrowly documented tolerance for a transcendentals-by-emulation target,
  per precision: a relative and an absolute bound (`D14`)."
  {:f32 {:relative 1.0e-6 :absolute 1.0e-7}
   :f64 {:relative 1.0e-9 :absolute 1.0e-12}})

(def tolerant-targets
  "The targets whose comparison forgives `transcendental-tolerance`. One, and by
  design: the others compute what the interpreter computes."
  #{:wasm})

(defn within-tolerance?
  "Whether `actual` is within the documented tolerance of `expected` at
  `precision`. Both must be finite: an overflow to infinity is not a rounding."
  [precision actual expected]
  (let [{:keys [relative absolute]}
        (get transcendental-tolerance precision (:f64 transcendental-tolerance))
        a (double actual)
        e (double expected)]
    (and (finite? a)
         (finite? e)
         (<= (Math/abs (- a e))
             (+ absolute (* relative (Math/abs e)))))))

(defn scalar-match?
  "Compare one target value against the interpreter's expected value: exactly,
  plus the documented tolerance for a target in `tolerant-targets`.

  This is where the page's own copy of the rule used to live; it is now the same
  code in both worlds, so a change to what the Wasm tolerance forgives cannot
  apply to one side only."
  [target precision actual expected]
  (or (matches? actual expected)
      (and (contains? tolerant-targets target)
           (number? actual)
           (number? expected)
           (within-tolerance? precision actual expected))))

(defn results-match?
  "Recursively compare a target's outputs against the interpreter's expected.

  The order is `actual` then `expected`, which is the order every other function
  here takes; this was the one call in `conformance.clj` that had it the other way
  round, and it is not worth remembering which."
  [target precision actual expected]
  (and (= (count actual) (count expected))
       (every? true?
               (map (fn [a e]
                      (if (and (sequential? e) (sequential? a))
                        (results-match? target precision a e)
                        (scalar-match? target precision a e)))
                    actual expected))))

;; ---------------------------------------------------------------------------
;; A difference is a place, with a kind
;; ---------------------------------------------------------------------------

(def ^:private absent
  "Stands in for a key one side has and the other does not. The key sets are
  compared first, so this only ever names which side was missing a key."
  :dsp/absent)

(def max-kept-differences
  "How many differences a report carries. The *count* and the maximum are still
  taken over all of them: a truncated list is a convenience, and a number read off
  one would be a lie."
  8)

(defn- first-character-difference
  [actual expected]
  (let [length (min (count actual) (count expected))]
    (loop [index 0]
      (if (or (= index length)
              (not= (nth actual index) (nth expected index)))
        index
        (recur (inc index))))))

(def ^:private window-context
  "How much of a text around a difference is worth reporting: enough to see the
  number or the name that moved, not a whole emitted line."
  48)

(defn- window
  "`text` around `index`, with an ellipsis where it was cut."
  [text index]
  (let [start (max 0 (- index window-context))
        end (min (count text) (+ index window-context))]
    (str (when (pos? start) "…")
         (subs text start end)
         (when (< end (count text)) "…"))))

(defn- first-differing-line
  "The first line index at which two line sequences differ, with both lengths when
  one of them ran out first -- which is the only thing that says which side has
  the line."
  [actual-lines expected-lines]
  (let [common (min (count actual-lines) (count expected-lines))]
    (loop [index 0]
      (if (or (= index common)
              (not= (nth actual-lines index) (nth expected-lines index)))
        {:index index
         :lengths (when-not (= (count actual-lines) (count expected-lines))
                    [(count actual-lines) (count expected-lines)])}
        (recur (inc index))))))

(defn text-difference
  "The first place two texts differ: the line, and a window around the character
  that differs, or nil when they are the same text.

  A WebAssembly module is a single string, and a difference in it reported as
  the whole line is unreadable, while one reported as the whole module is
  useless. The line number is the path, so the answer points at a place.

  Deliberately independent of the walk below: this is the one difference that is
  not about equality of values, and the walk calls it to place a difference
  inside a string."
  [actual expected]
  (when-not (= actual expected)
    (let [actual-lines (str/split-lines actual)
          expected-lines (str/split-lines expected)
          {:keys [index lengths]} (first-differing-line actual-lines
                                                        expected-lines)
          actual-line (get actual-lines index "")
          expected-line (get expected-lines index "")
          character (first-character-difference actual-line expected-line)]
      (cond-> {:path [index]
               :actual (window actual-line character)
               :expected (window expected-line character)}
        ;; One text having a line the other does not is a difference about the
        ;; shape of the module, not about a character in it.
        lengths (assoc :lengths lengths)))))

(defn- leaf-difference
  "Why two leaves differ, or nil when they do not.

  The kind is the *reason the exact rule failed*, even where the tolerance then
  forgives it: a report a reader cannot learn from is not worth producing."
  [actual expected {:keys [target precision]}]
  (when-not (scalar-match? target precision actual expected)
    (cond
      (and (number? actual) (number? expected))
      (let [a (double actual)
            e (double expected)]
        (cond-> {:kind (cond
                         (or (nan? a) (nan? e)) :nan
                         (signed-zero-difference? a e) :signed-zero
                         (and (finite? a) (finite? e)) :value
                         :else :non-finite)
                 :actual actual
                 :expected expected}
          (or (nan? a) (nan? e)) (assoc :nan? true)
          (signed-zero-difference? a e) (assoc :signed-zero? true)
          (or (subnormal? precision a) (subnormal? precision e))
          (assoc :subnormal? true)
          (and (finite? a) (finite? e))
          (assoc :abs-diff (Math/abs (- a e))
                 :rel-diff (when-not (zero? e)
                             (/ (Math/abs (- a e)) (Math/abs e))))))

      (not= (number? actual) (number? expected))
      {:kind :type :actual actual :expected expected}

      :else
      {:kind :value :actual actual :expected expected})))

(defn- note-difference
  "Add one difference at `path` to the running report state."
  [state path difference]
  (let [difference (assoc difference :path path)
        abs-diff (:abs-diff difference)
        state (-> state
                  (update :count inc)
                  (update :first #(or % difference))
                  (update :differences
                          (fn [kept]
                            (if (< (count kept) max-kept-differences)
                              (conj kept difference)
                              kept))))]
    (if (and abs-diff
             (or (nil? (:max-abs-diff state)) (> abs-diff (:max-abs-diff state))))
      (assoc state :max-abs-diff abs-diff)
      state)))

(defn- walk-differences
  "Every place `actual` and `expected` disagree, into `state`."
  [actual expected path opts state]
  (cond
    (and (map? actual) (map? expected))
    (let [actual-keys (set (keys actual))
          expected-keys (set (keys expected))]
      (if (not= actual-keys expected-keys)
        (note-difference state path
                         {:kind :key
                          :actual (vec (sort (map pr-str actual-keys)))
                          :expected (vec (sort (map pr-str expected-keys)))})
        (reduce (fn [state k]
                  (walk-differences (get actual k absent) (get expected k absent)
                                    (conj path k) opts state))
                state
                (sort-by pr-str (keys actual)))))

    (and (set? actual) (set? expected))
    (if (= actual expected)
      state
      (note-difference state path {:kind :set :actual actual :expected expected}))

    (and (sequential? actual) (sequential? expected))
    (let [actual-length (count actual)
          expected-length (count expected)
          common (min actual-length expected-length)
          state (reduce (fn [state index]
                          (walk-differences (nth actual index) (nth expected index)
                                            (conj path index) opts state))
                        state
                        (range common))]
      (if (= actual-length expected-length)
        state
        (note-difference state (conj path common)
                         {:kind :length
                          :actual (when (> actual-length common) (nth actual common))
                          :expected (when (> expected-length common)
                                      (nth expected common))
                          :lengths [actual-length expected-length]})))

    (and (coll? actual) (coll? expected))
    (if (= actual expected)
      state
      (note-difference state path {:kind :shape :actual actual :expected expected}))

    ;; Text is walked to its first differing *character*, and the line that says
    ;; where becomes part of the path: a module is one string, and "somewhere in
    ;; it" is not a place.
    (and (string? actual) (string? expected))
    (if (= actual expected)
      state
      (let [place (text-difference actual expected)]
        (note-difference state (into path (:path place))
                         (cond-> {:kind :text
                                  :actual (:actual place)
                                  :expected (:expected place)}
                           (:lengths place) (assoc :lengths (:lengths place))))))

    :else
    (if-some [difference (leaf-difference actual expected opts)]
      (note-difference state path difference)
      state)))

(defn difference
  "The first place `actual` and `expected` disagree, or nil when they agree.

  A difference is `{:path [..] :kind .. :actual .. :expected ..}`; the path is
  the sequence of keys and indices that reaches it, so a failure says where, not
  only that. `opts` may carry `:target` and `:precision`: the target decides
  whether the one documented tolerance applies, and the precision (defaulting to
  `:f64`) which magnitudes count as subnormal."
  ([actual expected] (difference actual expected nil))
  ([actual expected opts]
   (:first (walk-differences actual expected [] opts
                             {:count 0 :first nil :differences [] :max-abs-diff nil}))))

(defn report
  "The whole comparison of `actual` against `expected`, as data.

  `{:match?` — no difference at all — `:count` — how many there were —
  `:differences` — the first `max-kept-differences` of them — `:truncated?` —
  whether that list is short of the count — `:first` — the first one — and
  `:max-abs-diff` — the largest absolute numeric difference, over *all* of them,
  or nil when none of them was a finite pair of numbers`}`."
  ([actual expected] (report actual expected nil))
  ([actual expected opts]
   (let [state (walk-differences actual expected [] opts
                                 {:count 0 :first nil :differences []
                                  :max-abs-diff nil})]
     {:match? (zero? (:count state))
      :count (:count state)
      :differences (:differences state)
      :truncated? (< (count (:differences state)) (:count state))
      :first (:first state)
      :max-abs-diff (:max-abs-diff state)})))
