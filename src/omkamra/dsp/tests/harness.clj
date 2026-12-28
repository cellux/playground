(ns omkamra.dsp.tests.harness
  "The browser harness's own contracts.

  Two things live here: the wire encoding a page result arrives in — a
  ClojureScript keyword is its printed form, so the leading colon has to be
  dropped before keywordizing, or every lookup by case id silently matches
  nothing — and the two queries over a result that a parity check needs: whether
  one case ran and on which targets, and what a whole run proved per case."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [omkamra.dsp.harness.browser :as browser]
            [omkamra.dsp.harness.conformance :as conformance]
            [omkamra.dsp.harness.diff :as diff]
            [omkamra.dsp.harness.worklet :as worklet]))

(def ^:private bounded #'browser/bounded)
(def ^:private timed-out #'browser/timed-out)

(deftest a-run-is-bounded
  ;; `page/evaluate` waits for the page's promise, so a check that never settles
  ;; -- a worklet's rendering thread in a loop, a message nothing answers -- hangs
  ;; the caller with it. The driver gives up instead, and reports that in the
  ;; shape a failure has, so it cannot be mistaken for a pass.
  (testing "a thunk that answers is its own value"
    (is (= :done (bounded (fn [] :done) 5000))))
  (testing "a thunk that does not answer is abandoned, not awaited"
    (let [started (System/currentTimeMillis)
          result (bounded (fn [] (Thread/sleep 10000) :late) 100)]
      (is (not= :late result))
      (is (< (- (System/currentTimeMillis) started) 5000))))
  (testing "no bound runs the thunk"
    (is (= :done (bounded (fn [] :done) 0))))
  (testing "a timed-out report is a failure with a reason"
    (let [report (timed-out 120000)]
      (is (false? (:passed? report)))
      (is (= 0 (:passed report)))
      (is (= 1 (:total report)))
      (is (str/includes? (:detail (first (:results report))) "did not answer")))))

(def ^:private page-result
  "A result shaped the way the page sends it: keys and enums as strings."
  {:results [{:name "shared process matrix f32"
              :passed? true
              :case-count 2
              :case-failures 1
              :targets [":js" ":wasm"]
              :cases [{:case ":gain" :precision ":f32" :failures []
                       :javascript true :wasm true :passed? true}
                      {:case ":region-buffers" :precision ":f32"
                       :javascript false :wasm true :passed? false
                       :failures [{:target ":js" :detail "mismatch at frame 3"}]}]}
             {:name "shared process matrix f64"
              :passed? true
              :case-count 1
              :case-failures 1
              :targets [":js" ":wasm"]
              :cases [{:case ":gain" :precision ":f64"
                       :javascript true :wasm false :passed? false
                       :failures [{:target ":wasm" :detail "mismatch at frame 512"}]}]}]})

(deftest worklet-adapters-are-standalone-modules
  ;; P14: a module loaded through `audioWorklet.addModule` must import nothing (a
  ;; worklet blob module cannot resolve a root-relative URL), and it must carry
  ;; no placeholder. The only Squint runtime helpers it may reference are the
  ;; ones `harness.worklet` splices in, exposed as a local `squint_core` object.
  (doseq [kind [:js :wasm]]
    (let [source (worklet/adapter-source kind)
          spliced (or (second (re-find #"const squint_core = \{([^}]*)\}" source))
                      "")]
      (is (not (re-find #"(?m)^\s*import\b" source))
          (str kind " adapter must import nothing"))
      (is (not (re-find #"__OMKAMRA_DSP_" source))
          (str kind " adapter must carry no placeholder"))
      ;; P14: the audio callback allocates nothing in steady state. Web Audio
      ;; hands fresh typed arrays to every `process()`, so a view over them
      ;; cannot be preallocated; a sub-block is rendered into a processor-owned
      ;; scratch buffer and copied into place instead.
      (is (not (str/includes? source ".subarray"))
          (str kind " adapter must not allocate a buffer view on the audio thread"))
      (doseq [helper (worklet/referenced-helpers source)]
        (is (str/includes? spliced helper)
            (str kind " adapter's " helper " is not spliced in"))))))

(deftest an-unknown-squint-helper-is-refused
  ;; R5: the standalone compilation must fail loudly for a helper it cannot
  ;; define, rather than emit a module that references an undefined
  ;; `squint_core` member and fails only when the audio runs.
  (is (thrown-with-msg?
       clojure.lang.ExceptionInfo
       #"no standalone definition"
       (worklet/standalone-source "(defn f [] (vector? []))"))))

(deftest a-page-result-decodes-its-enumerated-values
  (let [decoded (browser/decode-result page-result)]
    (is (= :gain (get-in decoded [:results 0 :cases 0 :case])))
    (is (= :f32 (get-in decoded [:results 0 :cases 0 :precision])))
    (is (= [:js :wasm] (get-in decoded [:results 0 :targets])))
    ;; Why the decoding is not just `keyword`: the colon ends up *inside* the
    ;; name, and the keyword then compares equal to nothing.
    (is (not= :gain (keyword ":gain")))
    (is (= ":gain" (name (keyword ":gain"))))))

(deftest one-case-is-named-by-its-id-with-or-without-the-colon
  (let [decoded (browser/decode-result page-result)]
    (doseq [id [:gain "gain" ":gain" :omkamra.dsp.harness.catalog/gain]]
      (is (= 2 (count (browser/case-results decoded id)))
          (str "case id " (pr-str id))))
    ;; A row carries its check's name and declared targets, which is what lets
    ;; `coverage` and `parity` read browser rows and interpreter/JVM rows alike.
    (is (= [{:case :region-buffers :precision :f32
             :javascript false :wasm true :passed? false
             :targets [:js :wasm] :check "shared process matrix f32"
             ;; A row carries its own reason now, so a failing case can be read
             ;; without going back to the check that reported it.
             :failures [{:target :js :detail "mismatch at frame 3"}]}]
           (browser/case-results decoded :region-buffers)))
    ;; A case that did not run is an empty answer, not a passing one.
    (is (= [] (browser/case-results decoded :no-such-case)))))

(deftest coverage-names-the-targets-that-ran-a-case-and-matched
  ;; A target that mismatched is absent from the set, so a parity check reads a
  ;; gap by comparing two of these rather than by trusting a single `:passed?`.
  (is (= {:gain {:f32 #{:js :wasm} :f64 #{:js}}
          :region-buffers {:f32 #{:wasm}}}
         (browser/coverage (browser/decode-result page-result)))))

(deftest failures-name-the-checks-that-failed
  (let [checks (:results page-result)
        decoded (browser/decode-result
                 (assoc page-result
                        :passed? false
                        :results [(assoc (first checks) :passed? true)
                                  (assoc (second checks) :passed? false)]))]
    (is (= ["shared process matrix f64"]
           (mapv :name (browser/failures decoded))))
    (is (= [] (browser/failures (browser/decode-result page-result))))
    ;; A check with no verdict at all is reported, not silently counted as passed.
    (is (= ["nameless"]
           (mapv :name (browser/failures
                        (browser/decode-result {:results [{:name "nameless"}]})))))))

(deftest case-failures-name-the-case-and-the-target
  ;; `failures` answers with the checks; this answers with the cases, one level
  ;; down, so that a reader never has to read a target out of a message. The target
  ;; arrives as `\":wasm\"` on the wire and has to be decoded, or `#{:wasm}` below
  ;; would be a set holding only the string.
  (let [decoded (browser/decode-result page-result)]
    (is (= [{:check "shared process matrix f32" :case :region-buffers
             :precision :f32 :targets #{:js}
             :failures [{:target :js :detail "mismatch at frame 3"}]}
            {:check "shared process matrix f64" :case :gain
             :precision :f64 :targets #{:wasm}
             :failures [{:target :wasm :detail "mismatch at frame 512"}]}]
           (browser/case-failures decoded)))
    ;; A check that failed without naming a case is still reported: a check that
    ;; fails saying nothing is the fact.
    (is (= [{:check "selection"}]
           (browser/case-failures
            (browser/decode-result {:results [{:name "selection" :passed? false}]}))))
    ;; The check rows in this synthetic result claim `:passed? true` while their
    ;; cases say otherwise — deliberately, because a case's verdict is the fact and
    ;; a check's summary is a summary.
    (is (= 2 (count (browser/case-failures decoded))))
    (is (= [] (browser/case-failures
               (browser/decode-result
                {:results [{:name "shared process matrix f32" :passed? true
                            :cases [{:case ":gain" :precision ":f32" :failures []
                                     :javascript true :wasm true :passed? true}]}]}))))))

(deftest check-names-are-the-vocabulary-only-selects-from
  (is (= ["shared process matrix f32" "shared process matrix f64"]
         (browser/check-names (browser/decode-result page-result))))
  (is (= ["selection"]
         (browser/check-names
          (browser/decode-result
           {:results [{:name "selection" :passed? false
                       :checks ["Wasm pool host"] :needles ["wasm pool"]}]})))))

(deftest checks-are-found-the-way-only-selects-them
  (let [decoded (browser/decode-result page-result)]
    (is (= ["shared process matrix f32" "shared process matrix f64"]
           (mapv :name (browser/check-results decoded "matrix"))))
    (is (= ["shared process matrix f32"]
           (mapv :name (browser/check-results decoded "MATRIX F32"))))
    (is (= [] (browser/check-results decoded "no-such-check")))))

(deftest parity-reports-the-cases-a-target-did-not-reach
  ;; The synthetic result is the JS bite's shape: `:region-buffers` mismatched on
  ;; JavaScript in f32 only, and `:gain` mismatched on Wasm in f64 only.
  (let [{:keys [cases gaps]} (browser/parity (browser/decode-result page-result))]
    (is (= 3 cases))
    (is (= [{:check "shared process matrix f32" :case :region-buffers
             :precision :f32 :target :js}
            {:check "shared process matrix f64" :case :gain
             :precision :f64 :target :wasm}]
           gaps))
    ;; A check that declares no targets (a per-target check, whose name says which
    ;; target it is) contributes no cases and no gaps.
    (is (= {:cases 0 :gaps []}
           (browser/parity (browser/decode-result
                            {:results [{:name "Wasm pool host" :passed? true}]}))))))

(deftest views-are-attached-by-name-or-refused
  (let [decoded (browser/decode-result page-result)
        attached (browser/attach-views decoded [:parity :failures])]
    (is (= (browser/parity decoded) (:parity attached)))
    (is (= (browser/failures decoded) (:failures attached)))
    (is (not (contains? attached :coverage)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown browser result view"
                          (browser/attach-views decoded [:parityy])))))

(deftest one-row-vocabulary-reads-both-halves
  ;; The interpreter/JVM rows and the browser rows are read by the same two
  ;; functions, which is what lets one table cover all four targets: the keys a
  ;; target's verdict lives under are the only thing `conformance` has to know
  ;; about either half.
  (let [jvm-rows [{:case :gain :precision :f32 :targets [:interpreter :jvm]
                   :interpreter true :jvm true :passed? true}
                  {:case :gain :precision :f64 :targets [:interpreter :jvm]
                   :interpreter true :jvm false :passed? false}]
        browser-rows (browser/case-rows (browser/decode-result page-result))]
    (is (= {:gain {:f32 #{:interpreter :jvm} :f64 #{:interpreter}}}
           (conformance/coverage jvm-rows)))
    (is (= {:gain {:f32 #{:js :wasm} :f64 #{:js}}
            :region-buffers {:f32 #{:wasm}}}
           (conformance/coverage browser-rows)))
    (is (= [{:case :gain :precision :f64 :target :jvm}]
           (:gaps (conformance/parity jvm-rows))))
    (is (= 2 (:cases (conformance/parity jvm-rows))))))

(def ^:private page-result-with-a-targetless-check
  "A result carrying the compiler equivalence check beside a matrix: the
  equivalence check reports cases but no targets, because no kernel ran."
  (update page-result
          :results
          conj
          {:name "compiler equivalence"
           :passed? false
           :case-count 1
           :case-failures 1
           :skipped []
           :cases [{:case ":gain" :passed? false
                    :failures [{:detail "{:path [:locals 2 :name]}"}]}]}))

(deftest only-a-check-that-declares-targets-contributes-parity-rows
  ;; A case that was never run and a case that ran and failed must not look
  ;; alike, and the compiler-equivalence rows ran no kernel at all.
  (let [decoded (browser/decode-result page-result-with-a-targetless-check)
        rows (browser/case-rows decoded)]
    (is (= ["shared process matrix f32" "shared process matrix f64"]
           (distinct (map :check rows))))
    (is (every? seq (map :targets rows)))))

(deftest a-failure-without-a-target-reports-no-targets
  ;; The equivalence check's rows name a case and a path; they have no target to
  ;; name, and a nil in the set would be a target that does not exist.
  (let [decoded (browser/decode-result page-result-with-a-targetless-check)
        rows (browser/case-failures decoded)
        row (first (filter #(= "compiler equivalence" (:check %)) rows))]
    (is (= :gain (:case row)))
    (is (= #{} (:targets row)))
    (is (= 1 (count (:failures row))))))

(deftest a-text-difference-points-at-a-place
  ;; A WebAssembly module is one string, so a difference in it has to arrive as a
  ;; line and a window rather than as the line, which is unreadable, or the whole
  ;; module, which is useless.
  (let [actual "(module\n  (func $a (f64.const 0.5))\n  (memory 1)\n)"
        expected "(module\n  (func $a (f64.const 0.6))\n  (memory 1)\n"
        difference (diff/text-difference actual expected)]
    (is (= [1] (:path difference)))
    ;; The line is short enough to report whole: a window is for a line too long
    ;; to read, which an emitted line usually is and this one is not.
    (is (= "  (func $a (f64.const 0.5))" (:actual difference)))
    (is (= "  (func $a (f64.const 0.6))" (:expected difference)))))

(deftest an-identical-text-is-not-a-difference
  (is (nil? (diff/text-difference "(module)" "(module)")))
  (is (nil? (diff/text-difference "" ""))))

(deftest a-text-that-only-differs-in-length-says-which-line
  (let [difference (diff/text-difference "(module)\n(memory 1)" "(module)")]
    (is (= [1] (:path difference)))
    (is (= [2 1] (:lengths difference)))))

(deftest a-window-is-cut-around-the-difference
  ;; Long enough to show the number that moved, short enough to read, and marked
  ;; where it was cut: 48 characters either side of the difference, with the
  ;; difference itself in the middle.
  (let [prefix (apply str (repeat 200 "x"))
        difference (diff/text-difference (str prefix "1" prefix)
                                         (str prefix "2" prefix))]
    (is (= [0] (:path difference)))
    (is (= 98 (count (:actual difference))))
    (is (= "…" (subs (:actual difference) 0 1)))
    (is (= "…" (subs (:actual difference) 97 98)))
    ;; 48 either side of the difference, so the difference is the 49th character
    ;; of the window — the first one after the leading ellipsis.
    (is (= "1" (subs (:actual difference) 49 50)))
    (is (= "2" (subs (:expected difference) 49 50)))))

;;; The worklet render path's static zero-allocation arm -------------------------

(deftest the-worklet-adapters-allocate-nothing-their-render-path-can-see
  ;; The static half of `PLAN.md` §7's zero-allocation arm: what a scan of the
  ;; emitted JavaScript can say, which is less than the runtime arm says and needs
  ;; no browser. Scoped to `process()`, because a module-level closure or literal
  ;; is the module's shape rather than the path that runs per block (`D103`).
  (doseq [kind [:js :wasm]]
    (let [source (worklet/adapter-source kind)]
      (is (some? (worklet/process-body source))
          (str (name kind) " has a process() to inspect"))
      (is (= [] (worklet/allocation-findings source))
          (str (name kind) " render path: "
               (pr-str (worklet/allocation-findings source)))))))

(deftest an-allocating-render-path-is-found-named-and-located
  ;; The R5 the check needs, and the reason its pattern list is the one it is: an
  ;; allocating path has to be caught, by pattern, with the line it is on.
  (let [source (str "(class A {\n"
                    "  process(inputs, outputs) {\n"
                    "    const first = 0;\n"
                    "    return this.x.subarray(0, 4);\n"
                    "  }\n"
                    "})")
        findings (worklet/allocation-findings source)]
    (is (= [:subarray] (mapv :pattern findings)))
    (is (= [4] (mapv :line findings))
        "the line is the line in the module, not in the body")
    (is (= ["return this.x.subarray(0, 4);"] (mapv :text findings))))
  ;; A module with no process() is unreadable, not clean: a check that reads
  ;; nothing must not report nothing.
  (is (= [:no-process]
         (mapv :pattern (worklet/allocation-findings "(class A { render() {} })"))))
  ;; And the patterns that were dropped are dropped on purpose: Squint emits an
  ;; IIFE for a `let`, and the adapters call `.apply` with a reused array, so a
  ;; scan that flagged either would fire on every adapter and mean nothing.
  (is (= [] (worklet/allocation-findings
             "(class A { process() { return (() => { return 1; })(); } })")))
  (is (= [] (worklet/allocation-findings
             "(class A { process() { return f.apply(null, reused); } })"))))

;;; One owner for the browser world's blob URLs (P16) ----------------------------

(defn- source-text
  "A DSP source file's text, read from the repository root the suite runs in."
  [path]
  (slurp (io/file (str "src/omkamra/dsp/" path))))

(defn- blob-url-sites
  "How many blob-URL sites a source text spells out for itself.

  A *site* is a place that makes a module URL, and each is one decision about a
  URL's lifetime; the count is what makes this checkable rather than a matter of
  taste. The revoke count is reported beside the create count because a URL that
  is made and never revoked, and one that is revoked where it was made, are not
  the same mistake -- the harness had both."
  [text]
  {:creates (count (re-seq #"createObjectURL" text))
   :revokes (count (re-seq #"revokeObjectURL" text))
   :blobs (count (re-seq #"js/Blob\." text))
   :imports (count (re-seq #"import\(~\{\}\)" text))})

(deftest the-browser-world-owns-its-blob-urls
  ;; P16's testbed dedup. A blob URL is made in one place and revoked by the
  ;; loader that made it, and those loaders are `hosts.browser`'s: the page used
  ;; to spell out 29 of them -- make a blob, make a URL, import it, revoke it in a
  ;; `finally` -- and the point of the check is that the thirtieth is a red test
  ;; rather than one more copy.
  (let [host (source-text "hosts/browser.cljs")
        page (source-text "harness/testbed.cljs")]
    (testing "the page makes no blob URL of its own"
      (is (= {:creates 0 :revokes 0 :blobs 0 :imports 0}
             (blob-url-sites page))
          "the page loads modules through the host, not through its own blobs"))
    (testing "the host owns them, in one place"
      ;; One creation site, one import primitive, and revocation only inside the
      ;; four loaders that make a URL: fewer creations than revocations is the
      ;; shape a helper owning the lifetime has.
      (is (= 1 (:creates (blob-url-sites host))))
      ;; Three of them, one per loader: `import-module!` revokes the one URL it
      ;; made, `import-modules!` revokes each in a loop, and the worklet loader
      ;; revokes after `addModule` settles.
      (is (= 3 (:revokes (blob-url-sites host))))
      (is (= 1 (:blobs (blob-url-sites host))))
      (is (= 1 (:imports (blob-url-sites host))))
      (doseq [loader ["(defn module-url"
                      "(defn import-module!"
                      "(defn import-modules!"
                      "(defn add-module-text!"]]
        (is (str/includes? host loader) (str loader " is the host's, not a copy"))))))

(deftest a-blob-url-site-is-counted-wherever-it-appears
  ;; The R5 the check above needs: it can only be green because there is nothing
  ;; to count, so a site the scan cannot see would read as a clean page. This is
  ;; the shape it must see -- the four steps the page used to repeat -- and it is
  ;; counted, blobs and revocation included.
  (is (= {:creates 1 :revokes 1 :blobs 1 :imports 1}
         (blob-url-sites (str "(let [blob (js/Blob. #js [source] #js {:type \"text/javascript\"})\n"
                              "      url (js/URL.createObjectURL blob)]\n"
                              "  (-> (js* \"import(~{})\" url)\n"
                              "      (.finally #(js/URL.revokeObjectURL url))))")))))
