(ns omkamra.xmp.flow-test
  "The pattern-flow state machine, checked against the reference it came from.

  `omkamra.xmp.flow` is a transcription of `libxmp/src/flow.c`, and a
  transcription is worth exactly what its evidence is. So this namespace has two
  halves. **The golden script** is one whose expected output is `flow.c`'s own:
  the handlers are self-contained enough to compile and drive on their own, so
  the vector below is what the real code printed, not what it ought to print (how
  to rebuild that harness is in the DIARY). **The named tests** then say what the
  golden only exercises, because thirteen numbers a line is a poor way to learn
  what a loop jump does to a pending break."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.xmp.flow :as flow]
            [omkamra.xmp.module :as module]))

;; ---------------------------------------------------------------------------
;; The reference
;; ---------------------------------------------------------------------------

(defn- state-line
  "A flow state the way the reference harness prints it: the eight scalars, then
  every channel's loop target and count. `:loop-*` fields are the ones that are
  unset as -1 rather than 0."
  [state channels]
  (str (long (:pbreak state)) " " (long (:jump state)) " " (long (:jumpline state))
       " " (long (:loop-dest state)) " " (long (:loop-param state))
       " " (long (:loop-start state)) " " (long (:loop-count state))
       " " (long (:loop-active-num state))
       (apply str (for [index (range channels)]
                    (str " " (long (get-in state [:loops index :start]))
                         ":" (long (get-in state [:loops index :count])))))))

(defn- run-script
  "Walk `script` through this namespace's flow, collecting a state line wherever
  it asks for one. `:endrow` contributes only its state — the *reported* values
  are a separate test — and a `:mode` op carries the mask a packed header holds,
  so this also exercises `module/unbit-mask`."
  [script]
  (loop [[op & more] script
         channels 4
         state (flow/new-state 4)
         flow-mode #{}
         quirks #{}
         lines []]
    (if (nil? op)
      lines
      (let [[kind & args] op]
        (case kind
          :mode
          (let [channels (first args)
                flow-mode (module/unbit-mask module/flow-modes (second args))
                quirks (module/unbit-mask module/quirks (nth args 2))]
            (recur more channels (flow/new-state channels) flow-mode quirks lines))

          :loop
          (recur more channels (apply flow/pattern-loop state flow-mode quirks args)
                 flow-mode quirks lines)

          :jump
          (recur more channels (flow/pattern-jump state flow-mode (first args))
                 flow-mode quirks lines)

          :break
          (recur more channels (flow/pattern-break state flow-mode (first args))
                 flow-mode quirks lines)

          :endrow
          (recur more channels (:state (flow/end-row state)) flow-mode quirks lines)

          :patternreset
          (recur more channels (flow/reset-pattern-loops state flow-mode)
                 flow-mode quirks lines)

          :print
          (recur more channels state flow-mode quirks
                 (conj lines (state-line state channels))))))))

;; The script and the states `libxmp`'s `flow.c` is in after each of its prints.
;; The script walks every preset this player assigns, in the order the semantics
;; differ, with the quirks that change a loop's start where they matter.

(def ^:private reference-script
  [[:mode 4 0 0] [:loop 0 4 0] [:print] [:loop 0 8 2]
   [:print] [:loop 0 8 2] [:print] [:endrow]
   [:loop 0 8 2] [:print] [:loop 0 8 2] [:print]
   [:endrow] [:jump 3] [:print] [:break 7]
   [:print] [:loop 0 6 1] [:print] [:endrow]
   [:loop 0 10 255] [:print] [:loop 0 10 1] [:print]
   [:mode 4 0 67108864] [:loop 0 5 0] [:print] [:loop 0 5 2]
   [:print] [:endrow] [:mode 5 1073741879 0] [:loop 1 2 0]
   [:print] [:loop 3 20 2] [:print] [:loop 3 20 2]
   [:print] [:loop 3 20 2] [:print] [:loop 4 30 3]
   [:print] [:patternreset] [:print] [:loop 0 1 1]
   [:print] [:mode 4 1073749527 0] [:jump 5] [:print]
   [:loop 0 4 2] [:print] [:endrow] [:break 6]
   [:print] [:loop 1 8 2] [:print] [:endrow]
   [:jump 9] [:print] [:loop 2 4 1] [:print]
   [:jump 2] [:print] [:break 3] [:print]
   [:loop 3 4 1] [:print] [:endrow] [:jump 11]
   [:print] [:endrow] [:loop 0 4 1] [:print]
   [:mode 4 1073749632 0] [:loop 0 4 1] [:print] [:loop 1 4 1]
   [:print] [:endrow] [:loop 0 4 1] [:print]
   [:loop 1 4 1] [:print] [:mode 4 268445712 0] [:jump 5]
   [:print] [:loop 0 4 2] [:print] [:endrow]
   [:mode 4 1073747971 0] [:loop 1 3 0] [:print] [:break 9]
   [:print] [:jump 2] [:print] [:loop 1 3 1]
   [:print] [:endrow] [:mode 4 1073748484 0] [:loop 0 4 2]
   [:print] [:break 6] [:print] [:endrow]
   [:loop 0 4 2] [:print] [:endrow] [:loop 0 4 2]
   [:print] [:loop 1 8 2] [:print] [:mode 4 0 0]
   [:break 5] [:print] [:jump 2] [:print]
   [:mode 4 1073749527 0] [:break 5] [:print] [:jump 2]
   [:print] [:mode 4 1073748480 0] [:break 5] [:print]
   [:jump 2] [:print] [:loop 0 4 1] [:print]])

(def ^:private reference-states
  ["0 -1 0 -1 0 -1 0 0 4:0 0:0 0:0 0:0"
   "0 -1 0 4 2 -1 0 1 4:2 0:0 0:0 0:0"
   "0 -1 0 4 2 -1 0 1 4:1 0:0 0:0 0:0"
   "0 -1 0 -1 2 -1 0 0 4:0 0:0 0:0 0:0"
   "0 -1 0 4 2 -1 0 1 4:2 0:0 0:0 0:0"
   "1 3 0 -1 -1 -1 0 1 4:2 0:0 0:0 0:0"
   "1 3 7 -1 -1 -1 0 1 4:2 0:0 0:0 0:0"
   "1 3 7 4 1 -1 0 1 4:1 0:0 0:0 0:0"
   "0 3 7 -1 255 -1 0 0 4:0 0:0 0:0 0:0"
   "0 3 7 4 1 -1 0 1 4:1 0:0 0:0 0:0"
   "0 -1 5 -1 0 -1 0 0 5:0 0:0 0:0 0:0"
   "0 -1 5 5 2 -1 0 1 5:2 0:0 0:0 0:0"
   "0 -1 0 -1 0 2 0 0 0:0 0:0 0:0 0:0 0:0"
   "0 -1 0 2 2 2 2 1 0:0 0:0 0:0 0:0 0:0"
   "0 -1 0 2 2 2 1 1 0:0 0:0 0:0 0:0 0:0"
   "0 -1 0 2 2 21 0 0 0:0 0:0 0:0 0:0 0:0"
   "0 -1 0 21 3 21 3 1 0:0 0:0 0:0 0:0 0:0"
   "0 -1 0 21 3 -1 0 1 0:0 0:0 0:0 0:0 0:0"
   "0 -1 0 1 1 1 1 2 0:0 0:0 0:0 0:0 0:0"
   "1 5 0 -1 -1 -1 0 0 0:0 0:0 0:0 0:0"
   "0 -1 0 0 2 0 2 1 0:0 0:0 0:0 0:0"
   "1 -1 6 -1 -1 0 2 1 0:0 0:0 0:0 0:0"
   "0 -1 6 0 2 0 1 1 0:0 0:0 0:0 0:0"
   "1 9 6 -1 -1 0 1 1 0:0 0:0 0:0 0:0"
   "1 9 6 -1 1 5 0 0 0:0 0:0 0:0 0:0"
   "1 2 6 -1 1 5 0 0 0:0 0:0 0:0 0:0"
   "1 2 3 -1 1 5 0 0 0:0 0:0 0:0 0:0"
   "0 -1 3 5 1 5 1 1 0:0 0:0 0:0 0:0"
   "1 11 3 -1 -1 5 1 1 0:0 0:0 0:0 0:0"
   "0 11 3 -1 1 5 0 0 0:0 0:0 0:0 0:0"
   "0 -1 0 0 1 -1 0 1 0:1 0:0 0:0 0:0"
   "0 -1 0 0 1 -1 0 1 0:1 0:0 0:0 0:0"
   "0 -1 0 -1 1 -1 0 0 0:0 0:0 0:0 0:0"
   "0 -1 0 0 1 -1 0 1 0:0 0:1 0:0 0:0"
   "1 5 0 -1 -1 -1 0 0 0:0 0:0 0:0 0:0"
   "1 5 0 0 2 -1 0 1 0:2 0:0 0:0 0:0"
   "0 -1 0 -1 0 3 0 0 0:0 0:0 0:0 0:0"
   "1 -1 9 -1 0 3 0 0 0:0 0:0 0:0 0:0"
   "1 2 9 -1 0 3 0 0 0:0 0:0 0:0 0:0"
   "0 -1 9 3 1 3 1 1 0:0 0:0 0:0 0:0"
   "0 -1 0 0 2 -1 0 1 0:2 0:0 0:0 0:0"
   "0 -1 0 0 2 -1 0 1 0:2 0:0 0:0 0:0"
   "0 -1 0 0 2 -1 0 1 0:1 0:0 0:0 0:0"
   "0 -1 0 -1 2 -1 0 0 5:0 0:0 0:0 0:0"
   "0 -1 0 0 2 -1 0 1 5:0 0:2 0:0 0:0"
   "1 -1 5 -1 -1 -1 0 0 0:0 0:0 0:0 0:0"
   "1 2 0 -1 -1 -1 0 0 0:0 0:0 0:0 0:0"
   "1 -1 5 -1 -1 -1 0 0 0:0 0:0 0:0 0:0"
   "1 2 5 -1 -1 -1 0 0 0:0 0:0 0:0 0:0"
   "1 -1 5 -1 -1 -1 0 0 0:0 0:0 0:0 0:0"
   "1 2 5 -1 -1 -1 0 0 0:0 0:0 0:0 0:0"
   "0 -1 5 0 1 -1 0 1 0:1 0:0 0:0 0:0"])

(deftest flow-matches-the-reference
  (is (= reference-states (run-script reference-script))))

;; ---------------------------------------------------------------------------
;; What the reference means, named
;; ---------------------------------------------------------------------------

(defn- apply-ops
  "Thread `ops` through the flow from a fresh state. `:endrow` and
  `:patternreset` discard what they report, since these tests assert on the state
  a later op sees."
  [flow-mode quirks channels ops]
  (reduce (fn [state [kind & args]]
            (case kind
              :loop (apply flow/pattern-loop state flow-mode quirks args)
              :jump (flow/pattern-jump state flow-mode (first args))
              :break (flow/pattern-break state flow-mode (first args))
              :endrow (:state (flow/end-row state))
              :patternreset (flow/reset-pattern-loops state flow-mode)))
          (flow/new-state channels)
          ops))

(def ^:private protracker
  "A MOD's flow mode: no bits at all."
  #{})

(def ^:private fasttracker-bugs
  "The one quirk a pattern loop reads."
  #{:ft2-bugs})

(deftest a-new-state-is-what-libxmp-resets-to
  (is (= {:jump -1 :pbreak 0 :jumpline 0 :loop-dest -1 :loop-param -1
          :loop-start -1 :loop-count 0 :loop-active-num 0
          :loops [{:start 0 :count 0} {:start 0 :count 0}]}
         (flow/new-state 2)))
  (is (zero? (get-in (flow/new-state 2) [:loops 0 :start]))
      "a channel's loop target starts at row 0 rather than at \"unset\", so an
       E6x with no E60 returns to the pattern's first row"))

(deftest a-per-channel-loop-runs-its-count-and-returns-to-its-target
  (let [state (fn [ops] (apply-ops protracker #{} 4 ops))
        s1 (state [[:loop 0 4 0]])
        s2 (state [[:loop 0 4 0] [:loop 0 8 2]])
        s3 (state (concat [[:loop 0 4 0]] (repeat 2 [:loop 0 8 2])))
        s4 (state (concat [[:loop 0 4 0]] (repeat 3 [:loop 0 8 2])))]
    (is (= 4 (get-in s1 [:loops 0 :start])) "E60 marks the row it is on")
    (is (= 2 (get-in s2 [:loops 0 :count])) "E62 starts a two-pass loop")
    (is (= 4 (:loop-dest s2)) "which returns to the E60")
    (is (= 1 (:loop-active-num s2)))
    (is (= 4 (:loop-dest s3)) "the second pass goes back again")
    (is (zero? (get-in s4 [:loops 0 :count])) "the third ends it")
    (is (zero? (:loop-active-num s4)))
    (is (= 4 (:loop-dest s4))
        "and the destination is left behind, because what clears it is the end
         of the row — which is why a break later in that row still sees a loop
         jump as pending, and is ignored by some files")))

(deftest fasttrackers-e60-sets-the-row-to-jump-to-as-well
  ;; The one quirk a pattern loop reads: a bug-compatible FastTracker writer
  ;; treats `E60` as setting the row the row will jump to, not just the loop's
  ;; target.
  (let [plain (apply-ops protracker #{} 4 [[:loop 0 5 0]])
        buggy (apply-ops protracker fasttracker-bugs 4 [[:loop 0 5 0]])]
    (is (zero? (:jumpline plain)) "E60 only records the target")
    (is (= 5 (:jumpline buggy)) "unless this file's tracker says otherwise")
    (is (= 5 (get-in buggy [:loops 0 :start])) "which is still the target")))

(deftest a-loop-jump-only-alters-a-break-or-jump-that-is-pending
  ;; The rule the differential test caught this port missing: every one of the
  ;; cancellations below sits behind "and a break is pending".
  (let [st3 module/flow-st3-321
        cancelled (apply-ops st3 #{} 4 [[:jump 11] [:loop 0 4 1]])
        after-row (apply-ops st3 #{} 4 [[:jump 11] [:endrow] [:loop 0 4 1]])]
    (is (= -1 (:jump cancelled)) "a loop jump cancels a pending jump…")
    (is (zero? (:pbreak cancelled)))
    (is (= 11 (:jump after-row))
        "…but a row whose end already consumed the break has nothing to cancel")
    (is (zero? (:pbreak after-row)))))

(deftest scream-trackers-loops-share-one-target-across-channels
  (let [st3 module/flow-st3-301
        s1 (apply-ops st3 #{} 4 [[:loop 1 2 0]])
        s2 (apply-ops st3 #{} 4 [[:loop 1 2 0] [:loop 3 20 2]])]
    (is (= 2 (:loop-start s1)) "channel 1's E60 sets the module's target")
    (is (= 2 (:loop-start s2)) "so channel 3's E6x does not add its own…")
    (is (= 2 (:loop-dest s2)) "…and returns to row 2 rather than to row 20")
    (is (= 2 (:loop-count s2)) "and the count is the module's too")
    (is (zero? (get-in s2 [:loops 3 :count]))))
  (testing "3.01 and 3.21 leave a finished loop's target past the E6x"
    (let [st3 module/flow-st3-301
          finished (apply-ops st3 #{} 4 (concat [[:loop 1 2 0]]
                                                (repeat 3 [:loop 3 20 2])))
          later (apply-ops st3 #{} 4 (concat [[:loop 1 2 0]]
                                             (repeat 3 [:loop 3 20 2])
                                             [[:loop 4 30 3]]))]
      (is (= 21 (:loop-start finished)) "row 20 plus one")
      (is (= 21 (:loop-dest later)) "so a later E6x continues from there")))
  (testing "an Impulse Tracker loop has no target to advance, and starts at 0"
    (let [s (apply-ops module/flow-it-210 #{} 4 [[:loop 1 8 2]])]
      (is (zero? (get-in s [:loops 1 :start]))
          "IT has no :loop-init-samerow, so an unusable target becomes row 0")
      (is (zero? (:loop-dest s))))))

(deftest a-loop-jump-rewrites-a-pending-breaks-row-where-the-flow-says
  (let [orpheus (apply-ops module/flow-orpheus #{} 4 [[:jump 5] [:loop 0 4 2]])]
    (is (= 1 (:pbreak orpheus)) "the pattern still breaks…")
    (is (zero? (:jumpline orpheus))
        "…to the loop's row, not to the row the jump asked for")))

(deftest only-one-channel-holds-a-loop-in-modplug-files
  (let [[s1 s2] (let [start (flow/new-state 4)
                      a (flow/pattern-loop start module/flow-mpt-116 #{} 0 4 1)]
                  [a (flow/pattern-loop a module/flow-mpt-116 #{} 1 4 1)])]
    (is (= 1 (:loop-active-num s1)))
    (is (= 1 (:loop-active-num s2))
        "the second channel is refused while the first is looping")
    (is (zero? (get-in s2 [:loops 1 :count])))))

(deftest a-jump-resets-the-break-row-only-where-the-flow-says
  (is (zero? (:jumpline (apply-ops protracker #{} 4 [[:break 5] [:jump 2]])))
      "ProTracker: a position jump resets the row its break will land on")
  (is (= 5 (:jumpline (apply-ops module/flow-st3-321 #{} 4 [[:break 5] [:jump 2]])))
      "Scream Tracker and Impulse Tracker leave it alone"))

(deftest a-pattern-change-forgets-loops-only-where-the-flow-says
  (let [ops [[:loop 3 2 0] [:loop 3 20 2] [:patternreset]]
        st3 (apply-ops module/flow-st3-301 #{} 4 ops)
        it (apply-ops module/flow-it-210 #{} 4 ops)]
    (is (= -1 (:loop-start st3)) "Scream Tracker's target is gone…")
    (is (zero? (:loop-count st3)) "…and its count")
    (is (= 1 (:loop-active-num st3))
        "but the number of *running* loops is left alone, as in libxmp")
    (is (= 2 (get-in it [:loops 3 :start]))
        "Impulse Tracker keeps its loop, which belongs to the channel rather
         than to the pattern…")
    (is (= 2 (get-in it [:loops 3 :count])) "…count and all")))

(deftest end-row-reports-what-it-clears
  (let [looping (apply-ops protracker #{} 4 [[:loop 0 4 0] [:loop 0 8 2]])
        row (flow/end-row looping)]
    (is (= 4 (:loop-dest row)) "the row to resume at…")
    (is (not (:break? row)))
    (is (= -1 (:loop-dest (:state row))) "…and it is consumed")
    (is (= -1 (:loop-param (:state row))) "as is the row's loop parameter")
    (let [breaking (flow/end-row (apply-ops protracker #{} 4 [[:break 7]]))]
      (is (:break? breaking) "a pending break ends the pattern's rows")
      (is (zero? (:pbreak (:state breaking)))))))
