(ns omkamra.dsp.harness.testbed
  "Browser conformance testbed.

  Every shared case is run as a differential test against the portable
  reference interpreter, which is compiled into this bundle from
  `omkamra.dsp.targets.interpreter` (`.cljc`).  The JVM serves a target-neutral plan
  (compiled IR, controls, and the invocation sequence); this page runs the
  interpreter on that IR to compute expected outputs, runs the generated
  JavaScript or Wasm kernel, and compares the two.  No expected vectors are
  shipped from the JVM."
  (:require [clojure.string :as str]
            [cljs.reader :as reader]
            [goog.object :as gobj]
            [omkamra.dsp.harness.catalog :as catalog]
            [omkamra.dsp.harness.compare :as compare]
            [omkamra.dsp.harness.vectors :as vectors]
            [omkamra.dsp :as dsp]
            [omkamra.dsp.layout :as layout]
            [omkamra.dsp.event :as event]
            [omkamra.dsp.ir :as ir]
            [omkamra.dsp.modulation :as modulation]
            [omkamra.dsp.synth :as synth]
            [omkamra.dsp.examples.reference-synth :as reference-synth]
            [omkamra.dsp.fusion :as fusion]
            [omkamra.dsp.harness.equivalence :as equivalence]
            [omkamra.dsp.harness.formatting :as formatting]
            [omkamra.dsp.hosts.browser :as browser-host]
            [omkamra.dsp.offline :as offline]
            [omkamra.dsp.error :as error]
            [omkamra.dsp.instrument.program :as inst-program]
            [omkamra.dsp.kernels.interpreter :as interpreter-kernels]
            [omkamra.dsp.kernels.js :as js-kernels]
            [omkamra.dsp.kernels.wasm :as wasm-kernels]
            [omkamra.dsp.targets.interpreter :as interpreter]
            [omkamra.dsp.reference :as reference]
            [omkamra.dsp.schedule :as schedule]
            [omkamra.dsp.source :as source]
            [omkamra.dsp.synth.pool :as pool]))

(defonce app-state (atom nil))
(defonce ^:private last-results (atom nil))

(def ^:private scope-reply-deadline
  "How long a page waits for a reply from a worker or an AudioWorklet scope.

  Neither runs in the page: a worker is its own thread and the AudioWorkletGlobalScope
  lives in the audio service, a separate Chromium utility process. So a wait is
  needed, and one place to keep it is better than five.

  **5s is not the variable.** Measured: a live scope answers a `status` in tens of
  milliseconds even in a freshly launched browser (a 50ms deadline was tried on
  purpose and passed), while the one failure this suite has shown -- twice in ~13
  full runs, both times the first worklet check of a run -- had no reply at all
  within 5s, a hundred times the observed reply time. Raising this would buy
  nothing; what the failure needs is to say how silent the scope was, which is why
  the barrier counts the polls it sent and reports them."
  5000)

;; Bound around a run to request a non-default Wasm math strategy.
(def ^:dynamic *wasm-math* nil)

(def block-lengths catalog/block-lengths)

;; ---------------------------------------------------------------------------
;; Small utilities
;; ---------------------------------------------------------------------------

(defn- response-text
  [url]
  (-> (js/fetch url) (.then (fn [response] (.text response)))))

(defn- fetch-json
  [url]
  (-> (js/fetch url)
      (.then (fn [response]
               (if (.-ok response)
                 (.json response)
                 (js/Promise.reject
                  (js/Error. (str "endpoint returned " (.-status response)))))))
      (.then #(js->clj % :keywordize-keys true))))

(defn- fetch-edn
  "Fetch a URL and read its body as EDN (the wire format `edn-response` serves)."
  [url]
  (-> (js/fetch url)
      (.then (clojure.core/fn [response] (.text response)))
      (.then (clojure.core/fn [text] (reader/read-string text)))))

(defn- real-array
  [precision values]
  (if (= :f64 precision)
    (js/Float64Array. (clj->js values))
    (js/Float32Array. (clj->js values))))

(defn- require!
  [condition message]
  (when-not condition
    (throw (js/Error. message))))

(defn- region-offset
  "A region's byte offset in a Wasm memory layout, from the canonical `:regions`.

  The layout carries no flat `:input-offset`/`:output-offset`/`:lanes-offset`
  copies beside `:regions` (P14)."
  [layout region]
  (long (get-in layout [:regions region :offset] 0)))

(defn- show-number
  "A number as a failure should read it, with the sign of a zero spelled out:
  `-0` against `+0` is the difference that `=` cannot see."
  [x]
  (if (and (number? x) (zero? x))
    (if (js/Object.is x -0.0) "-0" "+0")
    (str x)))

(defn- describe-mismatch
  "Where the first difference between a target's result and the interpreter's is:
  the path, the kind, and both values with their signs.

  The path is the point of it. A block index and a sample index say where in a
  result a difference is; a report says the same thing for any shape of result, in
  the vocabulary `omkamra.dsp.harness.compare` defines, so a check on blocks and a
  check on a compiled artifact print the same kind of sentence."
  [target precision actual expected]
  ;; The count is read through the report and never bound: any binding named
  ;; `count` -- a `:keys` entry or a plain one -- shadows `clojure.core/count` for
  ;; the whole `let`, and the lengths below are why this sentence exists.
  (let [report (compare/report actual expected {:target target :precision precision})
        {:keys [match? first max-abs-diff]} report]
    (if match?
      ;; The tolerance forgave every leaf, so all that is left is the shape --
      ;; the one thing a report does not count as a leaf difference.
      (str "block count actual " (count actual) " expected " (count expected))
      (str "at " (pr-str (:path first)) " (" (name (:kind first)) ") actual "
           (show-number (:actual first)) " expected " (show-number (:expected first))
           (when max-abs-diff (str ", largest absolute difference " max-abs-diff))
           (when (> (:count report) 1)
             (str ", " (:count report) " differences"))))))

;; ---------------------------------------------------------------------------
;; Plan decoding and the browser-side interpreter oracle
;; ---------------------------------------------------------------------------

(defn- decode-number
  [value]
  (cond
    (= value "NaN") js/NaN
    (= value "Inf") js/Infinity
    (= value "-Inf") (- js/Infinity)
    :else (js/parseFloat value)))

(defn- decode-value
  [value]
  (if (string? value) (decode-number value) value))

(defn- decode-values
  [xs]
  (mapv decode-value xs))

(defn- process-case?
  [case]
  (not (catalog/function-case? case)))

(defn- plan-ir
  [plan]
  (reader/read-string (:ir plan)))

(defn- lane-values-by-name
  "The lane values one invocation supplies, decoded and keyed by lane name.

  The plan travels as JSON, so a name arrives as a string where the source wrote
  a symbol or a keyword; accept any spelling rather than silently reading zeros."
  [precision lanes]
  (when (seq lanes)
    (into {}
          (map (fn [[name values]] [name (real-array precision (decode-values values))]))
          lanes)))

(defn- lane-value-for
  [values name]
  (or (get values (keyword name)) (get values (symbol name)) (get values name)))

(defn- lane-region
  "Build the flat lane region a JavaScript kernel takes.

  Each lane occupies one `:lane-stride`-frame slice at the offset the ABI gives
  it, so the region is the whole of it — the same region a real-time host keeps
  and refills instead of reallocating per block."
  [plan precision lanes]
  (when (seq (:lane-layout plan))
    (let [stride (long (:lane-stride plan))
          layout (:lane-layout plan)
          region (real-array precision (repeat (* stride (count layout)) 0.0))
          values (lane-values-by-name precision lanes)]
      (doseq [{:keys [name offset]} layout
              :let [supplied (lane-value-for values name)]
              :when supplied]
        ;; A lane's values are a JS typed array, which `count` and `nth` do not
        ;; implement; read its length and elements directly.
        (dotimes [i (min (.-length supplied) stride)]
          (aset region (+ (long offset) i) (aget supplied i))))
      region)))

(defn- port-buffer
  "One audio port for one block: a flat buffer for a mono process, one buffer per
  channel for a multi-channel one — the shape every adapter checks. The channel
  count is passed in because the input and output widths are independent
  (N6/R7e): a mono->stereo process takes one channel and returns two."
  [channels precision values]
  (if (= 1 (long (or channels 1)))
    (real-array precision values)
    (into-array (map (fn [_] (real-array precision values))
                     (range channels)))))

(defn- input-buffer
  "The process's input port for one block, sized by the plan's input width."
  [plan precision values]
  (port-buffer (long (or (:input-channels plan) 1)) precision values))

(defn- port-output
  "The port buffer a target returned, in the plan's shape: a vector of samples for
  a mono process, a vector of channels for a multi-channel one."
  [plan out]
  (if (= 1 (long (or (:channels plan) 1))) (vec out) (mapv vec out)))

(defn- interpreter-process-outputs
  "Run the portable IR in the browser, which is the oracle every target is
  compared against. It takes the plan because a lane has to be flattened into a
  region the same way the generated-target drivers do it."
  [plan]
  (let [ir (plan-ir plan)
        precision (:precision ir)
        state (interpreter/create-state ir)
        controls (decode-values (:controls plan))
        sample-rate (decode-value (:sample-rate plan))]
    (reduce (fn [outputs {:keys [op input frames lanes]}]
              (case op
                "reset" (do (interpreter/reset-state! ir state) outputs)
                "process" (let [samples (when input (decode-values input))
                                region (lane-region plan precision lanes)
                                out (port-buffer (:channels plan) precision
                                                 (repeat frames 0.0))]
                            (interpreter/process-context
                             ir (cond-> {:output out :frames frames
                                         :sample-rate sample-rate
                                         :controls controls :state state}
                                  samples (assoc :input (input-buffer plan precision samples))
                                  region (assoc :lanes region)))
                            (conj outputs (port-output plan out)))))
            [] (:invocations plan))))

(defn- interpreter-function-values
  [ir vectors]
  (mapv (fn [args] (interpreter/invoke ir (decode-values args))) vectors))

;; ---------------------------------------------------------------------------
;; Kernel runners
;; ---------------------------------------------------------------------------

(defn- js-process-runner
  [module precision plan]
  (let [kernel ((gobj/get module "createKernel"))
        reset (.bind (gobj/get kernel "reset") kernel)
        process (gobj/get kernel "process")]
    {:reset reset
     ;; `samples` is nil for a generator (D23), whose kernel `process` takes no
     ;; input argument; the frame count always comes from the plan.
     :process (fn [samples frames controls lanes]
                (let [out (port-buffer (:channels plan) precision
                                       (repeat frames 0.0))
                      ;; Any number of lanes is one flat region, and the kernel
                      ;; takes it as one final argument.
                      region (lane-region plan precision lanes)]
                  (.apply process kernel
                          (to-array (concat (when samples
                                              [(input-buffer plan precision samples)])
                                            [out frames catalog/sample-rate]
                                            controls
                                            (when region [region]))))
                  (port-output plan out)))}))

(defn- replay-process
  [plan {:keys [reset process]}]
  (let [controls (decode-values (:controls plan))]
    (reset)
    (reduce (fn [outputs {:keys [op input frames lanes]}]
              (case op
                "reset" (do (reset) outputs)
                "process" (conj outputs (process (when input (decode-values input))
                                                 frames controls lanes))))
            [] (:invocations plan))))

;; ---------------------------------------------------------------------------
;; Case runners
;; ---------------------------------------------------------------------------

(defn- acceptance-query
  [c precision]
  (str "?case=" (name (:id c)) "&precision=" (name precision)
       (when *wasm-math* (str "&wasm-math=" (name *wasm-math*)))))

(defn- js-process-outputs
  "Import a JS source string and run the plan, returning the raw outputs."
  [source plan precision]
  (-> (browser-host/import-module! source)
      (.then
       (clojure.core/fn [module]
         (replay-process plan (js-process-runner module precision plan))))))

(defn- run-process-case-on-js
  [c precision]
  (let [query (acceptance-query c precision)
        source-url (str "/omkamra/dsp/harness/testbed/source" query)
        plan-url (str "/omkamra/dsp/harness/testbed/plan" query)]
    (-> (js/Promise.all #js [(response-text source-url) (fetch-json plan-url)])
        (.then
         (clojure.core/fn [[source plan]]
           (-> (js-process-outputs source plan precision)
               (.then
                (clojure.core/fn [actual]
                  (let [expected (interpreter-process-outputs plan)]
                    (require! (compare/results-match? :js precision actual expected)
                              (str (:id c) " " (name precision)
                                   " JavaScript mismatch: "
                                   (describe-mismatch :js precision actual expected)))
                    {:target :js :passed? true})))))))))

(defn- wasm-process-outputs
  "Instantiate a Wasm module and run its plan, returning the raw outputs.

  The outputs are returned uncompared, so a caller compares them with whatever
  standard it holds: the conformance check does so with the interpreter under the
  documented Wasm tolerance (D14)."
  [wat metadata plan precision]
  (-> (browser-host/assemble-wasm! wat)
      (.then
       (clojure.core/fn [bytes]
         (-> (js/WebAssembly.instantiate bytes)
             (.then
              (clojure.core/fn [result]
                (let [exports (.-exports (.-instance result))
                      memory (gobj/get exports "memory")
                      reset (gobj/get exports "reset")
                      process (gobj/get exports "process")
                      layout metadata
                      input-offset (region-offset layout :input)
                      output-offset (region-offset layout :output)
                      lanes-offset (region-offset layout :lanes)
                      width (if (= :f64 precision) 8 4)
                      channels (long (or (:channels plan) 1))
                      input-channels (long (or (:input-channels plan) 1))
                      controls (decode-values (:controls plan))
                      ;; Lane bases are element offsets, so a byte position
                      ;; scales them by the element width.
                      lane-view (fn [byte-offset frames]
                                  (if (= :f64 precision)
                                    (js/Float64Array. (.-buffer memory) byte-offset (max 1 frames))
                                    (js/Float32Array. (.-buffer memory) byte-offset (max 1 frames))))
                      ;; One audio port per channel, a `:channel-stride`-byte
                      ;; slice apart: the module's own declaration, not a guess.
                      channel-stride (long (:channel-stride layout))
                      input-view (partial lane-view input-offset)
                      output-view (partial lane-view output-offset)
                      input-view-at (fn [channel frames]
                                      (lane-view (+ input-offset
                                                    (* (long channel) channel-stride))
                                                 frames))
                      output-view-at (fn [channel frames]
                                       (lane-view (+ output-offset
                                                     (* (long channel) channel-stride))
                                                  frames))
                      write-lanes! (fn [lanes frames]
                                     (when (seq (:lane-layout plan))
                                       (let [values (lane-values-by-name precision lanes)]
                                         (doseq [{:keys [name offset]} (:lane-layout plan)
                                                 :let [supplied (lane-value-for values name)]
                                                 :when supplied]
                                           (.set (lane-view (+ lanes-offset
                                                               (* (long offset) width))
                                                            frames)
                                                 (.subarray supplied 0
                                                            (min (.-length supplied)
                                                                 frames)))))))]
                  (.call reset nil)
                  (reduce
                   (fn [outputs {:keys [op input frames lanes]}]
                     (case op
                       "reset" (do (.call reset nil) outputs)
                       "process"
                       (let [samples (when input (decode-values input))]
                         (when samples
                           (if (= 1 input-channels)
                             (.set (input-view frames)
                                   (real-array precision samples))
                             (doseq [channel (range input-channels)]
                               (.set (input-view-at channel frames)
                                     (real-array precision samples)))))
                         (write-lanes! lanes frames)
                         (.apply process nil
                                 (to-array (concat (when samples [input-offset])
                                                   [output-offset frames
                                                    catalog/sample-rate]
                                                   controls
                                                   (when (seq (:lane-layout plan))
                                                     [lanes-offset]))))
                         (conj outputs
                               (cond
                                 (zero? frames)
                                 (if (= 1 channels) [] (vec (repeat channels [])))
                                 (= 1 channels)
                                 (vec (output-view frames))
                                 :else
                                 (mapv (fn [channel]
                                         (vec (output-view-at channel frames)))
                                       (range channels)))))))
                   [] (:invocations plan))))))))))

(defn- run-process-case-on-wasm
  [c precision]
  (let [query (acceptance-query c precision)
        plan-url (str "/omkamra/dsp/harness/testbed/plan" query)
        wat-url (str "/omkamra/dsp/harness/testbed/wasm-source" query)
        ;; The linear-memory layout is the module's, so read it from the module
        ;; rather than repeating its offsets here.
        metadata-url (str "/omkamra/dsp/harness/testbed/wasm-metadata" query)]
    (-> (js/Promise.all #js [(fetch-json plan-url) (response-text wat-url)
                             (fetch-json metadata-url)])
        (.then
         (clojure.core/fn [[plan wat metadata]]
           (-> (wasm-process-outputs wat metadata plan precision)
               (.then
                (clojure.core/fn [actual]
                  (let [expected (interpreter-process-outputs plan)]
                    (require! (compare/results-match? :wasm precision actual expected)
                              (str (:id c) " " (name precision)
                                   " Wasm mismatch: "
                                   (describe-mismatch :wasm precision actual expected)))
                    {:target :wasm :passed? true})))))))))

(defn- run-process-case!
  [c precision]
  (-> (js/Promise.all
       #js [(-> (run-process-case-on-js c precision)
                (.catch (fn [error]
                          {:target :js :passed? false
                           :detail (str (:id c) " | " (or (.-message error) (str error))
                                        " | " (or (.-stack error) ""))})))
            (-> (run-process-case-on-wasm c precision)
                (.catch (fn [error]
                          {:target :wasm :passed? false
                           :detail (str (:id c) " | " (or (.-message error) (str error))
                                        " | " (or (.-stack error) ""))})))])
      (.then (fn [[js wasm]]
               (let [;; Which target failed, in its own words. The row already says
                     ;; *that* something failed; a reader should not have to parse
                     ;; the prose below — or this check's summary — to learn that it
                     ;; was Wasm, or that it was not JavaScript. Each verdict is
                     ;; already `{:target :js ...}` or `{:target :wasm ...}`.
                     failures (into []
                                    (comp (remove :passed?)
                                          (map #(select-keys % [:target :detail])))
                                    [js wasm])]
                 {:case (:id c)
                  :precision precision
                  :javascript (:passed? js)
                  :wasm (:passed? wasm)
                  :passed? (empty? failures)
                  :failures failures
                  :detail (or (:detail js) (:detail wasm))})))))

(defn- js-function-outputs
  "Import a JS function module and apply it to every vector in the plan."
  [source plan]
  (-> (browser-host/import-module! source)
      (.then
       (clojure.core/fn [module]
         (let [invoke (gobj/get module "invoke")]
           (mapv (fn [args] (apply invoke (decode-values args)))
                 (:vectors plan)))))))

(defn- run-function-case!
  [c precision]
  (let [query (acceptance-query c precision)
        source-url (str "/omkamra/dsp/harness/testbed/source" query)
        plan-url (str "/omkamra/dsp/harness/testbed/plan" query)]
    (-> (js/Promise.all #js [(response-text source-url) (fetch-json plan-url)])
        (.then
         (clojure.core/fn [[source plan]]
           (-> (js-function-outputs source plan)
               (.then
                (clojure.core/fn [actual]
                  (let [expected (interpreter-function-values (plan-ir plan) (:vectors plan))]
                    (require! (compare/results-match? :js precision actual expected)
                              (str (:id c) " " (name precision)
                                   " function mismatch"))
                    {:target :js :passed? true})))))))))

;; ---------------------------------------------------------------------------
(defn- native-conversion-arm
  "Run the `:native` `float->int` conversion at `precision` on the JavaScript
  host and hold it against truncation over the in-range list."
  [precision]
  (-> (response-text
       (str "/omkamra/dsp/harness/testbed/source"
            "?case=vector-float-to-int-exact&precision=" (name precision)
            "&float-%3Eint=native"))
      (.then
       (clojure.core/fn [source]
         (-> (browser-host/import-module! source)
             (.then
              (clojure.core/fn [module]
                (let [invoke (gobj/get module "invoke")
                      inputs (get vectors/float-to-int-native-inputs precision)
                      truncated (clojure.core/fn [x]
                                  (let [t (js/Math.trunc x)]
                                    (if (zero? t) 0.0 t)))
                      expected (mapv truncated inputs)
                      actual (mapv (clojure.core/fn [x] (invoke x)) inputs)]
                  (require! (= expected actual)
                            (str "the JavaScript host's :native conversion at "
                                 (name precision) " produced " (pr-str actual)
                                 " for " (pr-str inputs) ", not "
                                 (pr-str expected)))
                  precision))))))))

(defn- native-conversion-js-test
  "Follow-up 2.4: `:float->int :native` executes on the JavaScript host.

  The Wasm host serves only `:process` entries (D29), so a function case cannot
  be run there; the JVM test pins the contract and this covers the one browser
  host that can execute it. The inputs are the in-range list `vectors` declares,
  because outside the integer range `:native` is host-defined."
  []
  (-> (js/Promise.all (clj->js (mapv native-conversion-arm [:f32 :f64])))
      (.then
       (clojure.core/fn [rows]
         {:name "JavaScript native float->int"
          :passed? true
          :detail (str "the JavaScript host's :native float->int conversion"
                       " agreed with truncation on the in-range list at "
                       (count rows) " precisions")}))))

;; Matrices
;; ---------------------------------------------------------------------------

(defn- run-process-matrix-precision!
  [precision cases]
  (letfn [(run [remaining results]
            (if-let [c (first remaining)]
              (-> (run-process-case! c precision)
                  (.then #(run (next remaining) (conj results %))))
              (js/Promise.resolve results)))]
    (run cases [])))

(defn- run-function-matrix-precision!
  [precision cases]
  (letfn [(run [remaining results]
            (if-let [c (first remaining)]
              (-> (run-function-case! c precision)
                  (.then (fn [result]
                           (run (next remaining)
                                (conj results
                                      (assoc result
                                             :case (:id c)
                                             :precision precision
                                             :javascript
                                             (not (false? (:passed? result)))))))))
              (js/Promise.resolve results)))]
    (run (filterv #(some #{precision} (:precisions %)) cases) [])))

(defn- matrix-result
  [label targets cases]
  (let [failed (filterv (complement :passed?) cases)]
    {:name label
     :passed? (empty? failed)
     :targets targets
     ;; Counts in the vocabulary of what actually ran. A matrix check runs one case
     ;; per catalog case at one precision and two targets, so its case count is not
     ;; comparable with the suite's *check* count, and saying which is which costs
     ;; nothing — a reader who compares 95 with 50 has to guess otherwise.
     :case-count (count cases)
     :case-failures (count failed)
     :detail (str "ran " (count cases) " cases on " (count targets) " targets"
                  (when-let [failure (first failed)]
                    (str "; first failure: " (:case failure)
                         " (" (name (:precision failure)) ") — " (:detail failure))))
     :cases (mapv (fn [entry]
                    (-> entry
                        (select-keys [:case :precision :javascript :wasm :passed?
                                      :failures])
                        (update :case str)
                        (update :precision str)))
                  cases)}))

(defn- run-process-matrix!
  [cases]
  (-> (run-process-matrix-precision! :f32 cases)
      (.then (fn [f32]
               (-> (run-process-matrix-precision! :f64 cases)
                   (.then (fn [f64]
                            [(matrix-result "shared process matrix f32" [:js :wasm] f32)
                             (matrix-result "shared process matrix f64" [:js :wasm] f64)])))))))

(defn- run-vector-matrix!
  "The systematic operator vectors, on JavaScript and Wasm at both precisions.

  A check of its own rather than more cases in the shared matrices: a vector is
  one operator swept over its whole operand pool, so folding them in would stop
  the catalog's counts from describing what the catalog proves, and an operator
  that regressed would be one case among a hundred and fifty. Named so `:only
  [\"operator vectors\"]` runs the sweep alone and `:only [\"vector-mul\"]` runs
  one operator through it."
  [cases]
  (-> (run-process-matrix-precision! :f32 cases)
      (.then
       (clojure.core/fn [f32]
         (-> (run-process-matrix-precision! :f64 cases)
             (.then
              (clojure.core/fn [f64]
                [(matrix-result "operator vectors f32" [:js :wasm] f32)
                 (matrix-result "operator vectors f64" [:js :wasm] f64)])))))))

(defn- run-function-matrix!
  [cases]
  (-> (run-function-matrix-precision! :f32 cases)
      (.then (fn [f32]
               (-> (run-function-matrix-precision! :f64 cases)
                   (.then (fn [f64]
                            [(matrix-result "shared function matrix f32" [:js] f32)
                             (matrix-result "shared function matrix f64" [:js] f64)])))))))

;; ---------------------------------------------------------------------------
;; DOM
;; ---------------------------------------------------------------------------

(defn- make-element
  [tag]
  (.createElement js/document tag))

(defn- append!
  [parent child]
  (.appendChild parent child)
  child)

(defn- text!
  [element value]
  (set! (.-textContent element) value)
  element)

(defn- style!
  [element property value]
  (gobj/set (.-style element) property value)
  element)

(defn- render-results!
  [summary results-list results]
  (reset! last-results results)
  (let [passed (count (filter :passed? results))
        total (count results)]
    (text! summary (str passed "/" total " checks passed"))
    (set! (.-textContent results-list) "")
    (doseq [{:keys [name passed? detail]} results]
      (let [item (make-element "li")]
        (text! item (str (if passed? "PASS" "FAIL") "  " name " — " detail))
        (style! item "color" (if passed? "#166534" "#b91c1c"))
        (append! results-list item)))))

;; ---------------------------------------------------------------------------
;; Worklet and Wasm trap checks
;; ---------------------------------------------------------------------------

(defn- worklet-ready
  [node]
  (js/Promise.
   (fn [resolve reject]
     (let [timeout (js/setTimeout
                    #(reject (js/Error. "worklet kernel did not become ready"))
                    scope-reply-deadline)]
       (set! (.-onmessage (.-port node))
             (fn [event]
               (let [message (.-data event)]
                 (cond
                   (= "ready" (.-type message))
                   (do (js/clearTimeout timeout) (resolve))
                   (= "error" (.-type message))
                   (do (js/clearTimeout timeout)
                       (reject (js/Error. (.-message message))))))))
       (.postMessage (.-port node) #js {:type "status"})))))

(defn- worklet-reset!
  [node]
  (js/Promise.
   (fn [resolve reject]
     (let [timeout (js/setTimeout
                    #(reject (js/Error. "worklet reset was not acknowledged"))
                    scope-reply-deadline)]
       (set! (.-onmessage (.-port node))
             (fn [event]
               (let [message (.-data event)]
                 (when (= "reset" (.-type message))
                   (js/clearTimeout timeout)
                   (resolve)))))
       (.postMessage (.-port node) #js {:type "reset"})))))

(defn- worklet-message!
  "Post `message` to `node`'s port and resolve with the reply whose `type` is
  `reply-type`.

  `worklet-reset!` is the one reply this page needs too often to spell out; a
  lifecycle check needs several, and each must wait for *its* reply rather than
  overwrite the handler for the next."
  [node message reply-type]
  (js/Promise.
   (fn [resolve reject]
     (let [timeout (js/setTimeout
                    (fn []
                      (reject (js/Error. (str "no " reply-type " reply"))))
                    scope-reply-deadline)]
       (set! (.-onmessage (.-port node))
             (fn [event]
               (let [reply (.-data event)]
                 (when (= reply-type (.-type reply))
                   (js/clearTimeout timeout)
                   (resolve reply)))))
       (.postMessage (.-port node) message)))))

(defn- transport-test
  "M1's browser transport: a Web Worker posts timestamped events on a
  `MessageChannel` to the AudioWorklet, which buffers them and applies each at
  its exact frame.

  The kernel is `follow-amount`, a generator whose samples equal the `amount`
  control, so the rendered block is a step function of the events: silence until
  frame 17, then 0.5, 0.9, and 0.6 at 17, 40, and 155.

  The worklet is installed entirely through `omkamra.dsp.hosts.browser`: the base
  adapter is served, and the per-artifact shim (which carries the kernel) is
  generated from the artifact (P14)."
  []
  (let [timeline #js [#js [17 0.5] #js [40 0.9] #js [155 0.6]]]
    (-> (fetch-edn "/omkamra/dsp/harness/testbed/transport-artifact")
        (.then
         (clojure.core/fn [artifact]
           (let [context (js/OfflineAudioContext. 1 256 44100)]
             (-> (browser-host/install-worklet!
                  context artifact
                  {:base-url "/omkamra/dsp/harness/testbed/worklet-base-js"
                   :processor-name "omkamra-dsp-transport"
                   :kernel-source (:source artifact)})
                 (.then
                  (clojure.core/fn [{:keys [processor-name processor-options]}]
                    (let [node (js/AudioWorkletNode.
                                context processor-name
                                #js {:numberOfInputs 0
                                     :numberOfOutputs 1
                                     :channelCount 1
                                     :channelCountMode "explicit"
                                     :outputChannelCount #js [1]
                                     :processorOptions processor-options})
                          worker (js/Worker. "/omkamra/dsp/worker/main.js")
                          channel (js/MessageChannel.)
                          ready (js/Promise.
                                 (clojure.core/fn [resolve reject]
                                   (let [timeout (js/setTimeout
                                                  #(reject (js/Error. "events did not reach the worklet"))
                                                  scope-reply-deadline)]
                                     (set! (.-onmessage (.-port node))
                                           (clojure.core/fn [event]
                                             (when (= "events-ready" (.-type (.-data event)))
                                               (js/clearTimeout timeout)
                                               (resolve)))))))]
                      (.connect node (.-destination context))
                      (.postMessage (.-port node) #js {:type "connect"}
                                    #js [(.-port2 channel)])
                      (.postMessage worker #js {:control "amount" :timeline timeline}
                                    #js [(.-port1 channel)])
                      (.then ready (clojure.core/fn [_] (.startRendering context))))))))))
        (.then
         (clojure.core/fn [buffer]
           (let [data (.getChannelData buffer 0)
                 close? (clojure.core/fn [expected index]
                          (< (js/Math.abs (- (aget data index) expected)) 1.0e-6))
                 at (clojure.core/fn [expected from to]
                      (every? (clojure.core/fn [index] (close? expected index)) (range from to)))]
             (require! (and (at 0.0 0 17) (at 0.5 17 40)
                            (at 0.9 40 155) (at 0.6 155 256))
                       "the worklet did not apply the worker's events at their exact frames")
             {:name "worker event transport"
              :passed? true
              :detail "worker posted 3 events; the worklet stepped the control at frames 17, 40, and 155"}))))))

(defn- gain-events-test
  "P14 regression: event splitting must lay the kernel's ABI out correctly when
  the block has an input (`inputChannels > 0`).

  The old adapter wrote the output sub-block into the *input* slot when an input
  was present, so the kernel was handed the wrong buffers. `gain` is
  `(* sample amount)`, so a constant 1.0 input makes the rendered block the
  applied control: 1.0 up to the event frame and 0.5 after it. The event arrives
  over a `MessageChannel` from the worker the transport check uses, so the split
  happens inside `process()` rather than at the block boundary."
  []
  (let [timeline #js [#js [17 0.5]]]
    (-> (fetch-edn "/omkamra/dsp/harness/testbed/gain-worklet-artifact")
        (.then
         (clojure.core/fn [artifact]
           (let [context (js/OfflineAudioContext. 1 256 44100)]
             (-> (browser-host/install-worklet!
                  context artifact
                  {:base-url "/omkamra/dsp/harness/testbed/worklet-base-js"
                   :processor-name "omkamra-dsp-gain-events"
                   :kernel-source (:source artifact)})
                 (.then
                  (clojure.core/fn [{:keys [processor-name processor-options]}]
                    (let [node (js/AudioWorkletNode.
                                context processor-name
                                #js {:numberOfInputs 1
                                     :numberOfOutputs 1
                                     :channelCount 1
                                     :channelCountMode "explicit"
                                     :outputChannelCount #js [1]
                                     :processorOptions processor-options
                                     :parameterData #js {:amount 1.0}})
                          source (.createConstantSource context)
                          worker (js/Worker. "/omkamra/dsp/worker/main.js")
                          channel (js/MessageChannel.)
                          ready (js/Promise.
                                 (clojure.core/fn [resolve reject]
                                   (let [timeout (js/setTimeout
                                                  #(reject (js/Error. "events did not reach the worklet"))
                                                  scope-reply-deadline)]
                                     (set! (.-onmessage (.-port node))
                                           (clojure.core/fn [event]
                                             (when (= "events-ready" (.-type (.-data event)))
                                               (js/clearTimeout timeout)
                                               (resolve)))))))]
                      (.connect node (.-destination context))
                      (.connect source node)
                      (set! (.-value (.-offset source)) 1.0)
                      (.start source 0)
                      (.postMessage (.-port node) #js {:type "connect"}
                                    #js [(.-port2 channel)])
                      (.postMessage worker #js {:control "amount" :timeline timeline}
                                    #js [(.-port1 channel)])
                      (.then ready (clojure.core/fn [_] (.startRendering context))))))))))
        (.then
         (clojure.core/fn [buffer]
           (let [data (.getChannelData buffer 0)
                 at (clojure.core/fn [expected from to]
                      (every? (clojure.core/fn [index]
                                (< (js/Math.abs (- (aget data index) expected)) 1.0e-6))
                              (range from to)))]
             (require! (and (at 1.0 0 17) (at 0.5 17 256))
                       "the worklet did not apply an event at its exact frame with an input present")
             {:name "worklet event splitting with an input"
              :passed? true
              :detail "1.0 up to frame 17, 0.5 after, with a constant input connected"}))))))

(defn- abi-parameter-data
  "An `AudioWorkletNode`'s `parameterData` from an artifact's ABI: every control
  at the default the compiler recorded for it.

  A check drives the interface the artifact *declares* rather than a number
  written into the page, so an artifact whose defaults move moves the check with
  it."
  [artifact]
  (clj->js (into {}
                 (map (clojure.core/fn [control]
                        [(clojure.core/name (:name control))
                         (double (:default control))]))
                 (:controls (:abi artifact)))))

(defn- audio-worklet-test
  ([] (audio-worklet-test :f32))
  ([precision]
   (let [context (js/OfflineAudioContext. 2 256 44100)
         f64? (= :f64 precision)
         label (if f64?
                 "Squint AudioWorklet f64 adapter"
                 "Squint AudioWorklet adapter")]
     (-> (fetch-edn (str "/omkamra/dsp/harness/testbed/worklet-artifact?target=js&precision="
                         (name precision)))
         (.then
          (clojure.core/fn [artifact]
            (-> (browser-host/install-worklet!
                 context artifact
                 {:base-url "/omkamra/dsp/harness/testbed/worklet-base-js"
                  :processor-name (str "omkamra-dsp-kernel-" (name precision))
                  :kernel-source (:source artifact)})
                (.then
                 (clojure.core/fn [{:keys [processor-name processor-options]}]
                   (let [node (js/AudioWorkletNode.
                               context processor-name
                               #js {:numberOfInputs 1
                                    :numberOfOutputs 1
                                    :channelCount 2
                                    :channelCountMode "explicit"
                                    :outputChannelCount #js [2]
                                    :processorOptions processor-options
                                    :parameterData (abi-parameter-data artifact)})
                         oscillator (.createOscillator context)]
                     (.connect node (.-destination context))
                     (.connect oscillator node)
                     (set! (.-value (.-frequency oscillator)) 440)
                     (.start oscillator 0)
                     (-> (worklet-ready node)
                         (.then (clojure.core/fn [_] (.startRendering context))))))))))
         (.then
          (clojure.core/fn [buffer]
            (let [data (.getChannelData buffer 0)
                  peak (reduce max 0 (map #(js/Math.abs %) (array-seq data)))]
              (require! (> peak 0.0001) "AudioWorklet output was silent")
              (require! (= 2 (.-numberOfChannels buffer))
                        "JavaScript worklet did not preserve configured channels")
              {:name label
               :passed? true
               :detail (str "rendered 256 frames across "
                            (.-numberOfChannels buffer) " channels, peak " peak)})))))))

(defn- wasm-audio-worklet-test
  "Assemble and render through the Wasm AudioWorklet adapter installed from
  `artifact`.

  The base adapter is served and the per-artifact shim is generated from the ABI;
  the module bytes are assembled here by the adapter's `assemble-wasm!`."
  [artifact]
  (let [context (js/OfflineAudioContext. 2 256 44100)
        precision (get-in artifact [:physical-type :precision])
        label (if (= :f64 precision)
                "Wasm AudioWorklet f64 adapter"
                "Wasm AudioWorklet adapter")]
    (-> (browser-host/install-worklet!
         context artifact
         {:base-url "/omkamra/dsp/harness/testbed/worklet-base-wasm"
          :processor-name (str "omkamra-dsp-wasm-kernel-" (name precision))})
        (.then
         (clojure.core/fn [{:keys [processor-name processor-options]}]
           (let [node (js/AudioWorkletNode.
                       context processor-name
                       #js {:numberOfInputs 1
                            :numberOfOutputs 1
                            :channelCount 2
                            :channelCountMode "explicit"
                            :outputChannelCount #js [2]
                            :processorOptions processor-options
                            :parameterData (abi-parameter-data artifact)})
                 oscillator (.createOscillator context)]
             (.connect node (.-destination context))
             (.connect oscillator node)
             (set! (.-value (.-frequency oscillator)) 440)
             (.start oscillator 0)
             (-> (worklet-ready node)
                 (.then (clojure.core/fn [_] (worklet-reset! node)))
                 (.then (clojure.core/fn [_] (.startRendering context)))))))
        (.then
         (clojure.core/fn [buffer]
           (let [data (.getChannelData buffer 0)
                 peak (reduce max 0 (map #(js/Math.abs %) (array-seq data)))]
             (require! (> peak 0.0001) "Wasm AudioWorklet output was silent")
             (require! (= 2 (.-numberOfChannels buffer))
                       "Wasm worklet did not preserve configured channels")
             {:name label
              :passed? true
              :detail (str "rendered 256 frames across "
                           (.-numberOfChannels buffer) " channels, peak " peak)}))))))

(defn- bounded-loop-wasm-test
  []
  (-> (js/Promise.all
       #js [(response-text "/omkamra/dsp/harness/testbed/wasm-bounded-loop-source")
            (fetch-json "/omkamra/dsp/harness/testbed/wasm-bounded-loop-metadata")])
      (.then
       (fn [[wat metadata]]
         (let [layout metadata
               input-offset (region-offset layout :input)
               output-offset (region-offset layout :output)]
           (-> (browser-host/assemble-wasm! wat)
               (.then
                (fn [bytes]
                  (-> (js/WebAssembly.instantiate bytes)
                      (.then
                       (fn [result]
                         (let [exports (.-exports (.-instance result))
                               memory (gobj/get exports "memory")
                               init (gobj/get exports "init")
                               reset (gobj/get exports "reset")
                               process (gobj/get exports "process")
                               input (js/Float32Array. (.-buffer memory) input-offset 1)
                               output (js/Float32Array. (.-buffer memory) output-offset 1)]
                           (.call init nil)
                           (.set input #js [1.0])
                           (.call process nil input-offset output-offset 1 44100.0 1)
                           (require! (compare/matches? (aget output 0) 2.0)
                                     (str "expected bounded-loop output 2, got "
                                          (aget output 0)))
                           (.call reset nil)
                           (let [trapped? (try
                                            (.call process nil input-offset
                                                   output-offset 1 44100.0 3)
                                            false
                                            (catch :default _ true))]
                             (require! trapped?
                                       "bounded Wasm loop did not trap on exhaustion")
                             {:name "WAT bounded-loop module"
                              :passed? true
                              :detail (str "compiled WAT; completed within bound and"
                                           " trapped on exhaustion")})))))))))))
      (.catch
       (fn [error]
         {:name "WAT bounded-loop module"
          :passed? false
          :detail (or (.-message error) (str error))}))))

(defn- wasm-table-test
  "Run the f32 sine case on Wasm with the lookup-table math strategy."
  []
  (let [c (catalog/case-by-id :sin)
        name "Wasm sin lookup table f32"]
    (-> (binding [*wasm-math* :table]
          (run-process-case-on-wasm c :f32))
        (.then (fn [_]
                 {:name name
                  :passed? true
                  :detail "table strategy matched the interpreter within tolerance"}))
        (.catch (fn [error]
                  {:name name
                   :passed? false
                   :detail (str (:id c) " | " (or (.-message error) (str error)))})))))

;; ---------------------------------------------------------------------------
;; Suite
;; ---------------------------------------------------------------------------

;; ---------------------------------------------------------------------------
;; Instance independence (P8)
;; ---------------------------------------------------------------------------

;; A delay line with a delay far longer than one block, because the state has to
;; survive *across* block boundaries for sharing to be detectable at all. A
;; 1-sample delay flushes itself inside a 4-frame block, and a shared instance
;; then looks exactly like two independent ones — which is what the negative
;; control caught.
(def ^:private independence-case :delay-line-wrap)

(def ^:private independence-block 4)

;; Long enough for the impulse to emerge through a 30.25-sample delay (~block 8),
;; so the comparison can never pass vacuously.
(def ^:private independence-rounds 12)

(defn- silence?
  [outputs]
  (every? (fn [block] (every? zero? block)) outputs))

(defn- independence-problems
  "Run the independence protocol over `[alone impulse silent]` instances and
  return the violations it finds.

  The impulse instance runs once on its own and once with the silent instance
  driven between its blocks; the two sequences must agree exactly, and the
  silent instance must stay silent. The impulse must leave observable state, or
  the comparison would pass vacuously."
  [[alone-instance impulse-instance silent-instance]]
  (let [impulse [1.0 0.0 0.0 0.0]
        silence [0.0 0.0 0.0 0.0]
        rounds independence-rounds
        alone (mapv (fn [_] ((:process alone-instance) impulse independence-block))
                    (range rounds))
        ;; Interleaved: impulse instance, then the silent one, each round.
        interleaved (mapv (fn [_] [((:process impulse-instance) impulse independence-block)
                                   ((:process silent-instance) silence independence-block)])
                          (range rounds))
        impulse-out (mapv first interleaved)
        silent-out (mapv second interleaved)]
    (cond-> []
      (not= impulse-out alone)
      (conj (str "the impulse instance's output changed when a second instance "
                 "ran between its blocks"))
      (not (silence? silent-out))
      (conj (str "a silent instance produced output, so it observed another "
                 "instance's state"))
      (silence? alone)
      (conj (str "the impulse left no observable state, so the comparison "
                 "proves nothing")))))

(defn- instance-independence
  "Prove that instances of one compiled kernel do not share state.

  The protocol is run twice. Once over genuinely distinct instances, which must
  find no sharing; and once over a single instance handed to all three roles,
  which *is* sharing and therefore must be caught. A check that cannot fail its
  own negative control cannot detect sharing at all, so a silent control is
  reported as a failure rather than ignored."
  [target create-instances]
  (-> (js/Promise.all
       #js [(-> (create-instances 3)
                (.then (fn [instances] (independence-problems instances))))
            (-> (create-instances 1)
                (.then (fn [[instance]]
                         (independence-problems [instance instance instance]))))])
      (.then
       (fn [reports]
         (let [[problems control] (array-seq reports)
               result (fn [passed? detail]
                        {:name (str "instance independence (" (name target) ")")
                         :passed? passed?
                         :targets [target]
                         :detail detail})]
           (cond
             (empty? control)
             (result false
                     (str "the check failed its own negative control: sharing one "
                          "instance between all three roles went undetected"))

             (seq problems)
             (result false (str/join "; " problems))

             :else
             (result true
                     (str independence-rounds " interleaved rounds at a "
                          "30.25-sample delay: the impulse instance was identical "
                          "alone and alongside a second instance, the silent instance "
                          "stayed all zeros, and one shared instance was correctly "
                          "rejected — " (str/join "; " control) ")"))))))))

(defn- js-process-instance
  "One independent JavaScript kernel from a compiled module."
  [module precision controls]
  (let [kernel ((gobj/get module "createKernel"))
        reset (gobj/get kernel "reset")
        process (gobj/get kernel "process")]
    {:reset (fn [] (.call reset kernel))
     :process (fn [samples frames]
                (let [out (real-array precision (repeat frames 0.0))
                      in (real-array precision samples)]
                  (.apply process kernel
                          (to-array (concat [in out frames catalog/sample-rate]
                                            controls)))
                  (vec out)))
     ;; Context-style entry so `schedule/render-block!` can drive it directly.
     :process! (fn [{:keys [input output frames controls]}]
                 (.apply process kernel
                         (to-array (concat (when input [input])
                                           [output frames catalog/sample-rate]
                                           controls))))}))

(defn- wasm-process-instance
  "One independent Wasm instance, with its own linear memory.

  The two region offsets come from the module's ABI rather than from a constant:
  they move with the declared frame capacity (P12)."
  [^js instance precision controls input-offset output-offset]
  (let [exports (.-exports instance)
        memory (gobj/get exports "memory")
        reset (gobj/get exports "reset")
        process (gobj/get exports "process")
        view (fn [offset frames]
               (if (= :f64 precision)
                 (js/Float64Array. (.-buffer memory) offset (max 1 frames))
                 (js/Float32Array. (.-buffer memory) offset (max 1 frames))))]
    {:reset (fn [] (.call reset nil))
     :process (fn [samples frames]
                (.set (view input-offset frames) (real-array precision samples))
                (.apply process nil
                        (to-array (concat [input-offset output-offset frames
                                           catalog/sample-rate] controls)))
                (if (zero? frames) [] (vec (view output-offset frames))))
     ;; The kernel writes into linear memory, so the rendered frames are copied
     ;; into the caller's array to match the JavaScript driver's shape.
     :process! (fn [{:keys [input output frames controls]}]
                 ;; Only `frames` elements of the caller's buffer are valid: the
                 ;; scratch may be longer than the segment being rendered.
                 (when input
                   (.set (view input-offset frames) (.subarray input 0 frames)))
                 (.apply process nil
                         (to-array (concat (when input [input-offset])
                                           [output-offset frames catalog/sample-rate]
                                           controls)))
                 (.set output (view output-offset frames)))}))

(defn- wasm-table-probe
  "Instantiate a catalog case as an f32 lookup-table kernel.

  Returns its `process`, so a test can drive it with its own inputs rather than
  the catalog's block plan."
  [c]
  (let [query (binding [*wasm-math* :table] (acceptance-query c :f32))]
    (-> (js/Promise.all
         #js [(response-text (str "/omkamra/dsp/harness/testbed/wasm-source" query))
              (fetch-json (str "/omkamra/dsp/harness/testbed/wasm-metadata" query))])
        (.then
         (fn [[wat metadata]]
           (let [layout metadata]
             (-> (browser-host/assemble-wasm! wat)
                 (.then (fn [bytes] (js/WebAssembly.instantiate bytes)))
                 (.then
                  (fn [result]
                    (let [instance (wasm-process-instance
                                    (.-instance result) :f32 []
                                    (region-offset layout :input)
                                    (region-offset layout :output))]
                      (:reset instance)
                      (:process instance)))))))))))

(defn- wasm-table-cos-accuracy-test
  "Under the lookup-table strategy, cosine must be no worse than sine.

  Cosine was obtained by looking up `sin(x + pi/2)`, which rounds the argument
  *before* the range reduction — an error of order `ulp(x)`. At |x| ~ 1e10 that
  doubled the strategy's error (2.0e-6 against 1.0e-6 for sine at the same
  inputs). Applying the quarter period after reduction, in index space where it
  is exactly `entry-count / 4`, removes the term, so the two errors become the
  same one: the table's, plus the range reduction's.

  So the assertion is relational, `cos <= 1.2 x sin`. That is sharper than an
  absolute bound, whose margin here is a few percent: the term being removed is
  at most ~1/6 of the total error, because the range reduction is ~2*pi times
  larger and dominates. A max over sampled arguments overstates the ratio (the
  errors oscillate), which is why both constants were measured: the shift gives
  1.415 at |x| ~ 1e10 and the fix gives 0.986 to 1.017, so the bound separates
  them with ~18% margin on the passing side and ~18% on the failing side. The
  inputs, the table and the arithmetic are all deterministic, so those numbers
  are reproducible rather than statistical.

  The absolute bound on sine is the calibration that keeps the ratio honest: it
  fails if the table itself is broken, which would otherwise let a ratio of two
  large errors pass.

  Arguments are rounded to f32 before *either* the kernel or the reference sees
  them. Comparing an f32 kernel against a reference computed on the unrounded
  double is a different argument — at |x| ~ 1e10 one f32 step is ~1024, an error
  of order 1."
  []
  (let [name "Wasm lookup table cos accuracy"
        frames 1024
        bounds [[1.0e3 5.0e-7] [1.0e10 1.5e-6]]
        inputs (fn [magnitude]
                 (mapv (fn [index]
                         (js/Math.fround (* magnitude (+ 0.5 (/ index frames)))))
                       (range frames)))
        error (fn [process magnitude reference]
                (let [xs (inputs magnitude)]
                  (apply max
                         (map (fn [a b] (js/Math.abs (- a b)))
                              (process xs frames)
                              (map reference xs)))))]
    (-> (js/Promise.all
         #js [(wasm-table-probe (catalog/case-by-id :cos))
              (wasm-table-probe (catalog/case-by-id :sin))])
        (.then
         (fn [[cos-process sin-process]]
           (let [measured (mapv (fn [[magnitude bound]]
                                  {:magnitude magnitude
                                   :bound bound
                                   :sin (error sin-process magnitude js/Math.sin)
                                   :cos (error cos-process magnitude js/Math.cos)})
                                bounds)
                 violated (filter (fn [{:keys [sin cos bound]}]
                                    (or (> sin bound)
                                        (> cos (+ (* 1.2 sin) 1.0e-9))))
                                  measured)
                 detail (fn [{:keys [magnitude sin cos]}]
                          (str magnitude ": cos/sin " (js/Math.round (* 1000 (/ cos sin))) "e-3"))]
             (require! (empty? violated)
                       (str name ": "
                            (str/join
                             "; "
                             (map (fn [{:keys [magnitude sin cos bound]}]
                                    (str "at |x| ~ " magnitude " sine " sin
                                         " (bound " bound ") cosine " cos
                                         " vs " (* 1.2 sin)))
                                  violated))))
             {:name name
              :passed? true
              :detail (str "error ratios " (str/join ", " (map detail measured)))})))
        (.catch (fn [error]
                  {:name name
                   :passed? false
                   :detail (or (.-message error) (str error))})))))

(defn- js-independence-test
  [precision]
  (let [query (str "?case=" (name independence-case) "&precision=" (name precision))
        source-url (str "/omkamra/dsp/harness/testbed/source" query)
        plan-url (str "/omkamra/dsp/harness/testbed/plan" query)]
    (-> (js/Promise.all #js [(response-text source-url) (fetch-json plan-url)])
        (.then
         (fn [[source plan]]
           (let [controls (decode-values (:controls plan))]
             (-> (browser-host/import-module! source)
                 (.then (fn [module]
                          (instance-independence
                           :js
                           (fn [count]
                             (js/Promise.resolve
                              (mapv (fn [_] (js-process-instance module precision controls))
                                    (range count))))))))))))))

(defn- wasm-independence-test
  [precision]
  (let [query (str "?case=" (name independence-case) "&precision=" (name precision))
        plan-url (str "/omkamra/dsp/harness/testbed/plan" query)
        wat-url (str "/omkamra/dsp/harness/testbed/wasm-source" query)
        ;; The linear-memory layout is the module's; take the offsets from it,
        ;; because the target-neutral plan has none (CURRENT_STATUS bug 19).
        metadata-url (str "/omkamra/dsp/harness/testbed/wasm-metadata" query)]
    (-> (js/Promise.all #js [(fetch-json plan-url) (response-text wat-url)
                             (fetch-json metadata-url)])
        (.then
         (fn [[plan wat layout]]
           (let [controls (decode-values (:controls plan))]
             (-> (browser-host/assemble-wasm! wat)
                 (.then
                  (fn [bytes]
                    (instance-independence
                     :wasm
                     (fn [count]
                       ;; `mapv`, not `repeat`: each instantiation must be a
                       ;; distinct instance with its own memory.
                       (-> (js/Promise.all
                            (to-array (mapv (fn [_] (js/WebAssembly.instantiate bytes))
                                            (range count))))
                           (.then (fn [results]
                                    (mapv (fn [result]
                                            (wasm-process-instance
                                             (.-instance result) precision controls
                                             (region-offset layout :input)
                                             (region-offset layout :output)))
                                          (array-seq results))))))))))))))))

;; ---------------------------------------------------------------------------
;; Sample-accurate scheduling (P9)
;; ---------------------------------------------------------------------------

(def ^:private schedule-case :delay-line-wrap)

;; Parameter changes at frames that are deliberately not block boundaries.
(def ^:private schedule-timeline [[17 0.1] [40 0.9] [155 0.6]])

(def ^:private schedule-frames 200)

(defn- schedule-queue
  [control-name timeline]
  (let [queue (event/event-queue (max 4 (count timeline)))]
    (doseq [[frame value] timeline]
      (event/push-event! queue {:frame frame :sequence frame :type :parameter
                                :name control-name :value value} 0))
    queue))

(defn- render-scheduled
  "Render the 200-frame timeline in blocks of `block-size`, splitting each block
  at event boundaries. One instance, one pass: state is not reset between
  blocks, so a fresh instance must be used per pass."
  [instance precision control-name timeline block-size controls]
  (let [total schedule-frames
        input (mapv #(Math/sin (* 0.05 %)) (range total))
        zeros (fn [n] (real-array precision (repeat n 0.0)))
        output (zeros total)
        block-in (zeros block-size)
        block-out (zeros block-size)
        input-scratch (zeros block-size)
        output-scratch (zeros block-size)
        scheduler (schedule/scheduler (schedule-queue control-name timeline))
        process! (:process! instance)]
    (loop [start 0
           controls controls]
      (if (>= start total)
        (vec output)
        (let [length (min block-size (- total start))]
          (dotimes [index length]
            (aset block-in index (nth input (+ start index))))
          (let [result (schedule/render-block!
                        scheduler
                        {:start start
                         :frames length
                         :input block-in
                         :output block-out
                         :input-scratch input-scratch
                         :output-scratch output-scratch
                         :sample-rate catalog/sample-rate
                         :controls controls
                         :control-index {control-name 0}
                         :process! process!})]
            (dotimes [index length]
              (aset output (+ start index) (aget block-out index)))
            (recur (+ start length) (:controls result))))))))

(defn- schedule-verdict
  [target create-instances]
  (-> (create-instances 4)
      (.then
       (fn [[long-block short-block tiny-block quantised-block]]
         (let [control-name (:control-name long-block)
               controls (:controls long-block)
               precision (:precision long-block)
               reference (render-scheduled long-block precision control-name
                                           schedule-timeline schedule-frames controls)
               ;; Three partitionings of the same timeline, each on its own
               ;; instance, must agree exactly...
               short (render-scheduled short-block precision control-name
                                       schedule-timeline 64 controls)
               tiny (render-scheduled tiny-block precision control-name
                                      schedule-timeline 7 controls)
               ;; ...and the control: the same block with the events *quantised*
               ;; to the block boundary, which is what a host that ignores frame
               ;; offsets would produce. If it matched, the comparison would be
               ;; proving nothing about sample accuracy.
               quantised (render-scheduled quantised-block precision control-name
                                           [] schedule-frames [(second (last schedule-timeline))])
               problems (cond-> []
                          (not= reference short)
                          (conj "a 64-frame partitioning differs from a 200-frame one")
                          (not= reference tiny)
                          (conj "a 7-frame partitioning differs from a 200-frame one")
                          (= reference quantised)
                          (conj (str "quantising the events to the block boundary "
                                     "changed nothing, so the check is not sensitive "
                                     "to frame offsets"))
                          (every? zero? reference)
                          (conj "the timeline rendered silence"))]
           {:name (str "sample-accurate scheduling (" (name target) ")")
            :passed? (empty? problems)
            :targets [target]
            :detail (if (empty? problems)
                      (str "3 partitionings of a 200-frame timeline agree exactly, "
                           "and quantising the events to the block boundary changes "
                           "the output")
                      (str/join "; " problems))})))))

(defn- js-invariance-test
  [precision]
  (let [query (str "?case=" (name schedule-case) "&precision=" (name precision))
        source-url (str "/omkamra/dsp/harness/testbed/source" query)
        plan-url (str "/omkamra/dsp/harness/testbed/plan" query)]
    (-> (js/Promise.all #js [(response-text source-url) (fetch-json plan-url)])
        (.then
         (fn [[source plan]]
           (let [controls (decode-values (:controls plan))
                 control-name (get-in (plan-ir plan) [:controls 0 :name])]
             (-> (browser-host/import-module! source)
                 (.then
                  (fn [module]
                    (schedule-verdict
                     :js
                     (fn [count]
                       (js/Promise.resolve
                        (mapv (fn [_]
                                (assoc (js-process-instance module precision controls)
                                       :control-name control-name
                                       :controls controls
                                       :precision precision))
                              (range count))))))))))))))

(defn- wasm-invariance-test
  [precision]
  (let [query (str "?case=" (name schedule-case) "&precision=" (name precision))
        plan-url (str "/omkamra/dsp/harness/testbed/plan" query)
        wat-url (str "/omkamra/dsp/harness/testbed/wasm-source" query)
        ;; The layout is the module's, not the target-neutral plan's
        ;; (CURRENT_STATUS bug 19).
        metadata-url (str "/omkamra/dsp/harness/testbed/wasm-metadata" query)]
    (-> (js/Promise.all #js [(fetch-json plan-url) (response-text wat-url)
                             (fetch-json metadata-url)])
        (.then
         (fn [[plan wat layout]]
           (let [controls (decode-values (:controls plan))
                 control-name (get-in (plan-ir plan) [:controls 0 :name])]
             (-> (browser-host/assemble-wasm! wat)
                 (.then
                  (fn [bytes]
                    (schedule-verdict
                     :wasm
                     (fn [count]
                       (-> (js/Promise.all
                            (to-array (mapv (fn [_] (js/WebAssembly.instantiate bytes))
                                            (range count))))
                           (.then (fn [results]
                                    (mapv (fn [result]
                                            (assoc (wasm-process-instance
                                                    (.-instance result) precision controls
                                                    (region-offset layout :input)
                                                    (region-offset layout :output))
                                                   :control-name control-name
                                                   :controls controls
                                                   :precision precision))
                                          (array-seq results))))))))))))))))

(defn- schedule-invariance-tests
  []
  (-> (js/Promise.all
       #js [(js-invariance-test :f32)
            (js-invariance-test :f64)
            (wasm-invariance-test :f32)
            (wasm-invariance-test :f64)])
      (.then (fn [results] (vec results)))))

(defn- instance-independence-tests
  []
  (-> (js/Promise.all
       #js [(js-independence-test :f32)
            (js-independence-test :f64)
            (wasm-independence-test :f32)
            (wasm-independence-test :f64)])
      (.then (fn [results] (vec results)))))

(defn- run-promise-sequence
  [summary results-list previous-results steps]
  (reduce (fn [promise step]
            (.then promise
                   (fn [results]
                     (-> (step)
                         (.then (fn [new-results]
                                  (let [results (into results new-results)]
                                    (render-results! summary results-list results)
                                    results)))))))
          (js/Promise.resolve previous-results)
          steps))

(defn- wasm-worklet-step
  "Render through the Wasm AudioWorklet adapter at one precision.

  Both precisions matter, and the f64 one is the interesting case: the adapter
  reads its element type and width from processor options, so *the same adapter
  source* has to work for f64 as well as f32, and only the module behind it
  changes. Checking f32 alone would leave that untested."
  [precision results]
  (-> (fetch-edn (str "/omkamra/dsp/harness/testbed/worklet-artifact?target=wasm&precision="
                      (name precision)))
      (.then (clojure.core/fn [artifact] (wasm-audio-worklet-test artifact)))
      (.then (clojure.core/fn [worklet] (conj results worklet)))))

;; ---------------------------------------------------------------------------
;; The browser pool host (P10d)
;; ---------------------------------------------------------------------------

(defn- planar-block
  "A planar `channels` x `frames` block: the shape a pool renders into, and the
  shape an audio callback hands over."
  [channels frames]
  (let [block (js/Array. channels)]
    (dotimes [channel channels]
      (aset block channel (js/Float32Array. frames)))
    block))

(defn- real->vector
  "A JS typed array as a vector of reals.

  `array-seq` does not walk a typed array under the Squint compiler — it yields
  nothing — so every sample comparison in this harness goes through an explicit
  index loop. A check that compares two blocks of nothing passes, which is the
  one failure mode the harness must not have."
  [values]
  (mapv (clojure.core/fn [index] (aget values index))
        (range (.-length values))))

(defn- render-block
  "The output buffer `pool/render!` wants for `channels` and `frames`.

  A mono voice's block *is* the sample array, which is what `mixing/channel-of`
  means; only a multi-channel one is planar. A planar block handed to a mono
  runtime is written through as if it were the samples themselves."
  [channels frames]
  (if (= 1 channels)
    (js/Float32Array. frames)
    (planar-block channels frames)))

(defn- block->vectors
  "A rendered block as a vector of per-channel sample vectors."
  [block channels]
  (if (= 1 channels)
    [(real->vector block)]
    (mapv (clojure.core/fn [channel] (real->vector (aget block channel)))
          (range channels))))

(defn- render-pool
  "Render `frames` through `pool`, as a vector of channel sample vectors."
  [pool channels frames]
  (let [block (render-block channels frames)]
    (pool/render! pool block frames 48000.0)
    (block->vectors block channels)))

(defn- play-note
  "Play one note through `pool`: a held block, then the block after release.

  The voice writes `:activity`, so the release block is also what frees it."
  [pool channels]
  (pool/note-on! pool 60 1.0)
  (let [held (render-pool pool channels 4)]
    (pool/note-off! pool 60)
    (let [released (render-pool pool channels 1)]
      {:held held
       :released released
       :voices (count (pool/voice-snapshot pool))})))

(defn- check-host-pool
  "Compare a pool over a browser kernel against the interpreter pool, over the
  same note and the same block, and report the result as a check.

  The pools differ only in their kernel — the runtime configuration, the events,
  and the block are identical — so any difference is the host's."
  [name runtime abi ir channels kernel]
  (let [actual (play-note (pool/voice-pool runtime kernel) channels)
        expected (play-note (pool/voice-pool runtime
                                             (interpreter-kernels/interpreter-kernel ir abi))
                            channels)]
    (require! (= actual expected)
              (str name " drifted from the interpreter: "
                   (pr-str actual) " vs " (pr-str expected)))
    (require! (zero? (:voices actual))
              (str name ": a declared :activity should free the released voice"))
    {:name name
     :passed? true
     :detail (str "stereo pool matched the interpreter over "
                  (count (first (:held actual))) " frames across "
                  channels " channels")}))

(defn- javascript-pool-test
  "The JavaScript host: the kernel is handed the callback's own arrays."
  []
  (-> (js/Promise.all
       #js [(fetch-edn "/omkamra/dsp/harness/testbed/synth-bundle")
            (response-text "/omkamra/dsp/harness/testbed/synth-source")])
      (.then
       (clojure.core/fn [[bundle source]]
         (-> (browser-host/import-module! source)
             (.then
              (clojure.core/fn [module]
                (let [abi (:abi bundle)]
                  (check-host-pool
                   "JavaScript pool host"
                   (:runtime bundle) abi (reader/read-string (:ir bundle))
                   (get-in abi [:channels :count])
                   (js-kernels/js-kernel (gobj/get module "createKernel") abi
                                         {:precision (:precision bundle)}))))))))))

(defn- wasm-pool-test
  "The Wasm host: the same differential check over a kernel that writes into its
  own linear memory, which is the one way the two browser hosts differ."
  []
  (-> (fetch-edn "/omkamra/dsp/harness/testbed/synth-bundle?target=wasm")
      (.then
       (clojure.core/fn [bundle]
         (-> (browser-host/assemble-wasm! (:wat bundle))
             (.then
              (clojure.core/fn [bytes]
                (let [module (js/WebAssembly.Module. bytes)
                      abi (:abi bundle)]
                  (check-host-pool
                   "Wasm pool host"
                   (:runtime bundle) abi (reader/read-string (:ir bundle))
                   (get-in abi [:channels :count])
                   (wasm-kernels/wasm-kernel module abi (:memory bundle)
                                             {:precision (:precision bundle)}))))))))))

(defn- play-browser-host-block
  "Play one note on a pool over `kernel` and return the rendered block.

  The check that consumes this plays the *same* note on two pools — one over a
  kernel assembled through `omkamra.dsp.hosts.browser`, one over the interpreter
  oracle — so the block is the only thing that varies."
  [runtime channels kernel]
  (let [p (pool/voice-pool runtime kernel)
        block (render-block channels 4)]
    (pool/note-on! p 60 1.0)
    (pool/render! p block 4 48000.0)
    (block->vectors block channels)))

(defn- check-browser-host-assembly
  "Assemble one browser kernel through `omkamra.dsp.hosts.browser` and compare it
  with the interpreter oracle over the same artifact.

  This is the check that proves the browser host assembler itself: the artifact
  is the one `dsp/compile` produced (served whole, not reconstructed from
  flattened pieces), and `voice-kernel!` is what builds the kernel over it —
  importing a JavaScript module, or assembling WAT with WABT."
  [target artifact runtime]
  (let [label (if (= :wasm target) "Wasm" "JavaScript")
        channels (long (or (get-in artifact [:abi :channels :count]) 1))
        expected (play-browser-host-block
                  runtime channels
                  (interpreter-kernels/interpreter-kernel
                   (:ir artifact) (:abi artifact) {:containment :off}))
        nm (str label " browser host assembly")]
    (-> (browser-host/voice-kernel! artifact {:containment :off})
        (.then
         (clojure.core/fn [kernel]
           (let [actual (play-browser-host-block runtime channels kernel)]
             (require! (= actual expected)
                       (str nm " drifted from the interpreter: "
                            (pr-str actual) " vs " (pr-str expected)))
             {:name nm :passed? true
              :detail (str "a " label " kernel assembled through "
                           "omkamra.dsp.hosts.browser matched the interpreter")}))))))

(defn- browser-host-assembly-test
  "Fetch a whole artifact and assemble it through the browser host."
  [target]
  (-> (fetch-edn (str "/omkamra/dsp/harness/testbed/browser-host-bundle?target="
                      (name target)))
      (.then
       (clojure.core/fn [bundle]
         (check-browser-host-assembly target (:artifact bundle) (:runtime bundle))))))

;; ---------------------------------------------------------------------------
;; The synchronous offline runner (E1) with the portable bounce (E2)
;; ---------------------------------------------------------------------------
;;
;; Loading a generated JavaScript module or assembling a Wasm one is the
;; asynchronous part; once that is done, `omkamra.dsp.hosts.browser/process-runner`
;; drives a block synchronously, so `omkamra.dsp.offline/bounce-process!` can
;; render a browser target with no `OfflineAudioContext`. This compares that
;; render against the interpreter, at both precisions, for a stateful effect and
;; for a process with a required per-frame lane.

(dsp/defn offline-runner-gain
  "A mono, stateful process: an input, one control, one state slot."
  {:state [{:name previous :init 0.0}]
   :process {:input :sample :controls [{:name amount}]}}
  [sample amount]
  (let [next (+ sample (* amount previous))]
    (set! previous next)
    next))

(dsp/defn offline-runner-lane
  "A mono process whose control is a *required* per-frame lane."
  {:process {:input :sample :controls [{:name amount}]}
   :options {:control-bindings {amount {:scope :voice
                                        :rate :frame
                                        :combine :replace}}}}
  [sample amount]
  (* sample amount))

(dsp/defn offline-runner-generator
  "A mono generator (no input) with a control and a *non-zero* initial state, so
  a Wasm instance that skipped its seed would render zero."
  {:state [{:name bias :init 0.5}]
   :process {:input false :controls [{:name amount}]}}
  [amount]
  (* amount bias))

(dsp/defn offline-runner-stereo
  "A planar (stereo) effect with a *required shared* control and a non-zero state
  slot: the planar handoff and the Wasm seed, together."
  {:state [{:name gain :init 0.75}]
   :process {:input :sample :channels 2
             :controls [{:name amount}]}
   :options {:control-bindings {amount {:scope :pool
                                        :rate :frame
                                        :combine :replace}}}}
  [sample amount]
  (do (buffer-store :output 0 0 (* (buffer-load :input 0 0) amount gain))
      (buffer-store :output 1 0 (* (buffer-load :input 1 0) amount gain))))

(dsp/defn data-buffer-fixture
  "Ext 1 (P1b): sum a `u8` external region, report its length, and write an
  `i32` read-write region, echoing the result."
  {:process {:input false
             :data [{:name :tbl :type :u8}
                    {:name :work :type :i32 :access :read-write}]}}
  []
  (let [a (data-load :tbl 0)
        b (data-load :tbl 1)
        c (data-load :tbl 2)
        n (data-length :tbl)]
    (data-store :work 0 (+ a b c n))
    (int->float (data-load :work 0))))

(defn- offline-input
  ([precision frames] (offline-input precision frames Math/sin))
  ([precision frames f]
   (let [block (if (= :f64 precision)
                 (js/Float64Array. frames)
                 (js/Float32Array. frames))]
     (dotimes [index frames]
       (aset block index (f (* 0.1 index))))
     block)))

(defn- offline-stereo-input
  [precision frames]
  (let [block (js/Array. 2)]
    (aset block 0 (offline-input precision frames Math/sin))
    (aset block 1 (offline-input precision frames Math/cos))
    block))

(defn- offline-lane
  [precision frames]
  (let [values (if (= :f64 precision)
                 (js/Float64Array. frames)
                 (js/Float32Array. frames))]
    (dotimes [index frames]
      (aset values index (/ (inc index) frames)))
    {:amount values}))

(defn- offline-block->vector
  "An offline output block as channel sample vectors: one vector when mono, one
  per channel when planar."
  [block channels]
  (if (= 1 (long channels))
    (real->vector block)
    (mapv (clojure.core/fn [channel] (real->vector (aget block channel)))
          (range channels))))

(defn- offline-interpreter-output
  [definition precision options]
  (let [artifact (dsp/compile definition {:target :interpreter :entry :process
                                          :precision precision})]
    (:output (offline/bounce-process! artifact options))))

(defn- offline-runner-output
  [artifact loaded options]
  (:output (offline/bounce-process! (browser-host/process-runner artifact loaded)
                                    options)))

(defn- offline-loaded
  "The already-loaded module for `artifact` and `target`, as a Promise."
  [artifact target]
  (case target
    :js (-> (browser-host/import-module! (:source artifact))
            (.then (clojure.core/fn [module] (gobj/get module "createKernel"))))
    :wasm (-> (browser-host/assemble-wasm! (:wat artifact))
              (.then (clojure.core/fn [bytes] (js/WebAssembly.Module. bytes))))))

(defn- offline-case-problem
  "The mismatch for one offline case, or nil."
  [target precision {:keys [label definition channels options]} artifact module]
  (let [actual (offline-block->vector (offline-runner-output artifact module options)
                                      channels)
        expected (offline-block->vector
                  (offline-interpreter-output definition precision options) channels)]
    (when (not= actual expected)
      (str "the " label " drifted on " (name target) " " (name precision)
           ": " (pr-str actual) " vs " (pr-str expected)))))

(defn- offline-precision-verdict
  "Bounce every offline case at one precision against the interpreter, then drive
  the instance lifecycle and the runner's refusals."
  [target precision]
  (let [frames 64
        base {:sample-rate 48000.0 :frames frames :block-size 32}
        input-mono (offline-input precision frames)
        input-stereo (offline-stereo-input precision frames)
        lane (offline-lane precision frames)
        cases
        [{:label "stateful effect"
          :definition offline-runner-gain
          :channels 1
          :options (assoc base :controls [0.25] :input input-mono)}
         {:label "required-lane effect"
          :definition offline-runner-lane
          :channels 1
          :options (assoc base :controls [] :input input-mono :lanes lane)}
         {:label "generator with non-zero init"
          :definition offline-runner-generator
          :channels 1
          :options (assoc base :controls [0.5])}
         {:label "stereo shared effect with non-zero init"
          :definition offline-runner-stereo
          :channels 2
          :options (assoc base :controls [] :input input-stereo
                          :shared {:amount 0.5})}]
        artifacts (mapv (fn [definition]
                          (dsp/compile definition {:target target :entry :process
                                                   :precision precision}))
                        (mapv :definition cases))
        problems (volatile! [])
        note! (fn [message] (vswap! problems conj message))]
    (-> (js/Promise.all
         (to-array (mapv (fn [artifact] (offline-loaded artifact target)) artifacts)))
        (.then
         (clojure.core/fn [modules]
           (doseq [[case artifact module] (mapv vector cases artifacts modules)]
             (when-let [problem (offline-case-problem target precision case
                                                      artifact module)]
               (note! problem)))
           ;; The instance lifecycle rides on the first (mono) runner.
           (let [gain (nth artifacts 0)
                 gain-module (nth modules 0)
                 runner (browser-host/process-runner gain gain-module)
                 instance (dsp/create-instance runner)
                 small (offline-input precision 4)
                 output (if (= :f64 precision)
                          (js/Float64Array. 4)
                          (js/Float32Array. 4))
                 context {:output output :frames 4 :sample-rate 48000.0
                          :controls [0.25] :input small}]
             (dsp/initialize! instance)
             (dsp/process! instance context)
             (dsp/reset! instance)
             (dsp/destroy! instance)
             (when-not (try (dsp/process! instance context) false
                            (catch :default _ true))
               (note! "a destroyed offline instance accepted a block"))
             ;; The runner refuses a bad call loudly, on both targets.
             (doseq [[label bad] [["negative frame count" (assoc context :frames -1)]
                                  ["wrong control count" (assoc context :controls [])]]]
               (when-not (try (dsp/process! runner bad) false
                              (catch :default _ true))
                 (note! (str "a " label " was accepted by the " (name target)
                             " runner"))))
             (when (= :wasm target)
               (let [capacity (long (:frame-capacity (:memory gain)))
                     big (inc capacity)
                     block (if (= :f64 precision)
                             (js/Float64Array. big)
                             (js/Float32Array. big))
                     too-big {:output block :frames big :sample-rate 48000.0
                              :controls [0.25]
                              :input (offline-input precision big)}]
                 (when-not (try (dsp/process! runner too-big) false
                                (catch :default _ true))
                   (note! "a Wasm runner accepted more frames than its capacity")))))
           {:problems @problems})))))

(defn- offline-runner-target-test
  [target]
  (let [label (if (= :wasm target) "Wasm" "JavaScript")
        ;; The row names carry the target in a suffix, not a prefix: a shared
        ;; check builds both targets' rows, and a `"Wasm "`/`"JavaScript "`
        ;; needle must not also claim them (DSP-T5).
        row-name (str "offline process runner (" (if (= :wasm target) "wasm" "js") ")")]
    (-> (js/Promise.all
         (to-array (mapv (fn [precision] (offline-precision-verdict target precision))
                         [:f32 :f64])))
        (.then
         (clojure.core/fn [verdicts]
           (let [problems (vec (mapcat :problems verdicts))]
             (require! (empty? problems)
                       (str label " offline runner: " (str/join "; " problems)))
             {:name row-name
              :passed? true
              :detail (str "the " label " runner bounced a stateful effect, a"
                           " required-lane effect, a generator, and a stereo"
                           " shared effect at f32 and f64 against the interpreter,"
                           " and refused a block after destroy!")}))))))

(defn- offline-runner-tests
  []
  (-> (js/Promise.all #js [(offline-runner-target-test :js)
                           (offline-runner-target-test :wasm)])
      (.then (clojure.core/fn [results] (vec results)))))

;; ---------------------------------------------------------------------------
;; External typed data buffers on the JavaScript target (Ext 1, P1b)
;; ---------------------------------------------------------------------------

(defn- loaded-module
  "The already-loaded module for a process artifact and target, as a Promise:
  its `createKernel` factory for JavaScript, its `WebAssembly.Module` for Wasm."
  [artifact target]
  (case target
    :js (-> (browser-host/import-module! (:source artifact))
            (.then (clojure.core/fn [module] (gobj/get module "createKernel"))))
    :wasm (-> (browser-host/assemble-wasm! (:wat artifact))
              (.then (clojure.core/fn [bytes] (js/WebAssembly.Module. bytes))))))

(defn- data-buffer-target-test
  "Compile the data-using fixture for one target in the page, upload typed regions
  through the runner's `set-data!` (the JavaScript kernel's `setBuffer`, the Wasm
  memory copy), run one frame, and compare against the interpreter oracle."
  [target]
  (let [label (if (= :wasm target) "Wasm" "JavaScript")
        row-name (str label " external data buffers")
        tbl (js/Uint8Array. #js [1 2 3])
        interpreter-art (dsp/compile data-buffer-fixture
                                     {:target :interpreter :entry :process
                                      :precision :f32})
        _ (dsp/set-data! interpreter-art :tbl tbl)
        _ (dsp/set-data! interpreter-art :work (js/Int32Array. 4))
        iout (js/Float32Array. 1)
        _ (dsp/process! interpreter-art {:output iout :frames 1
                                         :sample-rate 48000.0})
        expected (real->vector iout)
        artifact (dsp/compile data-buffer-fixture
                              {:target target :entry :process :precision :f32})]
    (-> (loaded-module artifact target)
        (.then
         (clojure.core/fn [loaded]
           (let [runner (browser-host/process-runner artifact loaded)
                 work (js/Int32Array. 4)
                 out (js/Float32Array. 1)]
             (dsp/set-data! runner :tbl tbl)
             (dsp/set-data! runner :work work)
             (dsp/process! runner {:output out :frames 1 :sample-rate 48000.0})
             ;; The fixture's output is `(data-load :work 0)` after the store, so
             ;; it proves the read-write region round-tripped inside the engine.
             ;; The uploaded `work` array stays a JS copy on Wasm (the store goes
             ;; to linear memory), so it is not read back here.
             (let [actual (real->vector out)]
               (require! (= actual expected)
                         (str "the " label " data-buffer check drifted: "
                              (pr-str actual) " vs " (pr-str expected)))
               {:name row-name
                :passed? true
                :detail (str "summed a Uint8Array region, read its length, and"
                             " round-tripped an Int32Array region from the page")})))))))

;; ---------------------------------------------------------------------------
;; A struct-typed data region on the JavaScript and Wasm targets (§3.9)
;; ---------------------------------------------------------------------------

;; The shape is declared with `omkamra.dsp.layout/defstruct` — the runtime-only
;; half a host packer shares — so the page exercises the `:cljs` self-macro and
;; the same flattening the kernel's `data-field` reads.
(layout/defstruct packed-header
  [{:name version :type :int}
   {:name count :type :int}
   {:name name :type :int}])

(dsp/defn struct-data-fixture
  "Read a field by name and store one back into a struct-typed `:data` region."
  {:process {:input false
             :data [{:name :header :type :i32 :struct packed-header
                     :access :read-write}]}}
  []
  (data-field-set! :header :version (+ (data-field :header :version) 1))
  (int->float (+ (data-field :header :version)
                 (data-field :header 1 :count))))

(defn- packed-header-array
  "A fresh upload: a store mutates it, so the interpreter oracle and the target
  must not share one, as with the external-data check above."
  []
  (js/Int32Array. #js [10 2 7 100 5 6]))

(defn- struct-data-target-test
  "Compile the struct-typed data fixture for one target, upload an `Int32Array`,
  run one frame, and compare the field read/write with the interpreter oracle."
  [target]
  (let [label (if (= :wasm target) "Wasm" "JavaScript")
        row-name (str label " struct-typed data region")
        interpreter-art (dsp/compile struct-data-fixture
                                     {:target :interpreter :entry :process
                                      :precision :f32})
        _ (dsp/set-data! interpreter-art :header (packed-header-array))
        iout (js/Float32Array. 1)
        _ (dsp/process! interpreter-art {:output iout :frames 1
                                         :sample-rate 48000.0})
        expected (real->vector iout)
        artifact (dsp/compile struct-data-fixture
                              {:target target :entry :process :precision :f32})]
    (-> (loaded-module artifact target)
        (.then
         (clojure.core/fn [loaded]
           (let [runner (browser-host/process-runner artifact loaded)
                 out (js/Float32Array. 1)]
             (dsp/set-data! runner :header (packed-header-array))
             (dsp/process! runner {:output out :frames 1 :sample-rate 48000.0})
             (let [actual (real->vector out)]
               (require! (= actual expected)
                         (str "the " label " struct-typed data check drifted: "
                              (pr-str actual) " vs " (pr-str expected)))
               {:name row-name
                :passed? true
                :detail (str "read version, stored version+1, and read record 1's"
                             " count by field name on " label)})))))))

;; ---------------------------------------------------------------------------
;; Exported telemetry slots on the JavaScript and Wasm targets (Ext 5, P3)
;; ---------------------------------------------------------------------------

(dsp/defn telemetry-fixture
  "Ext 5: publish `order`/`row` as ints and `peak` as a float each frame, and
  return `peak` as the sample so a run has an output too."
  {:process {:input false
             :controls []
             :telemetry [{:name order :type :int}
                         {:name row :type :int}
                         {:name peak :type :float}]}}
  []
  (do (set! order 3)
      (set! row 7)
      (set! peak 0.25)
      peak))

(defn- telemetry-target-test
  "Run the telemetry fixture on one target at one precision, read the exported
  slots back through `dsp/read-exported`, and compare with the interpreter.

  Run at f64 as well as f32: an int slot in an f64 block is four bytes, not a
  whole block, so an f64 run is where a Wasm slot-offset regression would show
  (Ext 2)."
  [target precision]
  (let [label (str (if (= :wasm target) "Wasm" "JavaScript")
                   (if (= :f64 precision) " f64" ""))
        row-name (str label " telemetry slots")
        options {:entry :process :precision precision}
        real (if (= :f64 precision)
               (clojure.core/fn [n] (js/Float64Array. n))
               (clojure.core/fn [n] (js/Float32Array. n)))
        interpreter-art (dsp/compile telemetry-fixture
                                     (assoc options :target :interpreter))
        _ (dsp/process! interpreter-art {:output (real 1) :frames 1
                                         :sample-rate 48000.0})
        expected (dsp/read-exported interpreter-art)
        artifact (dsp/compile telemetry-fixture (assoc options :target target))]
    (-> (loaded-module artifact target)
        (.then
         (clojure.core/fn [loaded]
           (let [runner (browser-host/process-runner artifact loaded)
                 out (real 1)]
             (dsp/process! runner {:output out :frames 1 :sample-rate 48000.0})
             (let [actual (dsp/read-exported runner)]
               (require! (= actual expected)
                         (str "the " label " telemetry check drifted: "
                              (pr-str actual) " vs " (pr-str expected)))
               (require! (= {:order 3.0 :row 7.0 :peak 0.25} actual)
                         (str "the " label " telemetry slots did not round-trip: "
                              (pr-str actual)))
               {:name row-name
                :passed? true
                :detail (str "read order/row/peak back through the ABI on "
                             label)})))))))

(defn- telemetry-tests
  "Both precisions for one target, as two rows."
  [target]
  (-> (telemetry-target-test target :f32)
      (.then (clojure.core/fn [f32]
               (-> (telemetry-target-test target :f64)
                   (.then (clojure.core/fn [f64] [f32 f64])))))))

;; ---------------------------------------------------------------------------
;; Block-mode execution on the JavaScript and Wasm targets (Ext 4, P4)
;; ---------------------------------------------------------------------------

(dsp/defn block-ramp-fixture
  "Ext 4: a block body runs once, writes each absolute frame of a ramp, and
  advances its own `frame` itself."
  {:process {:input false :execution :block :controls []}}
  []
  (while (< frame frames)
    (do (buffer-store :output 0 frame (int->float frame))
        (set! frame (+ frame 1)))))

(defn- block-target-test
  "Run the block fixture on one browser target and compare the ramp with the
  interpreter. The target emits no frame loop, so a body that only runs once
  would leave everything past frame 0 at zero."
  [target]
  (let [label (if (= :wasm target) "Wasm" "JavaScript")
        row-name (str label " block mode")
        frames 8
        options {:entry :process :precision :f32}
        interpreter-art (dsp/compile block-ramp-fixture
                                     (assoc options :target :interpreter))
        iout (js/Float32Array. frames)
        _ (dsp/process! interpreter-art {:output iout :frames frames
                                         :sample-rate 48000.0})
        expected (real->vector iout)
        artifact (dsp/compile block-ramp-fixture (assoc options :target target))]
    (-> (loaded-module artifact target)
        (.then
         (clojure.core/fn [loaded]
           (let [runner (browser-host/process-runner artifact loaded)
                 out (js/Float32Array. frames)]
             (dsp/process! runner {:output out :frames frames :sample-rate 48000.0})
             (let [actual (real->vector out)]
               (require! (= actual expected)
                         (str "the " label " block-mode check drifted: "
                              (pr-str actual) " vs " (pr-str expected)))
               (require! (= (vec (range frames)) (mapv long actual))
                         (str "the " label " block ramp is not 0..n: "
                              (pr-str actual)))
               {:name row-name
                :passed? true
                :detail (str "ran one block body once and wrote absolute frames on "
                             label)})))))))

;; ---------------------------------------------------------------------------
;; Shared external data from callees (Ext 3, P5a)
;; ---------------------------------------------------------------------------

(dsp/defn shared-data-callee
  "A callee reading the entry's shared data region by name (Ext 3)."
  [x]
  (+ x (int->float (data-load :tbl 0))))

(dsp/defn sharing-fixture
  {:process {:input false
             :controls []
             :data [{:name :tbl :type :u8}]}}
  []
  (shared-data-callee 1.0))

(defn- sharing-target-test
  "Run the sharing fixture on one browser target, upload its region, and compare
  with the interpreter. The region is uploaded once and the *callee* reads it, so
  the call path — not an inlined copy — is what is exercised."
  [target]
  (let [label (if (= :wasm target) "Wasm" "JavaScript")
        row-name (str label " shared data callee")
        tbl (js/Uint8Array. #js [10 20 30 40])
        interpreter-art (dsp/compile sharing-fixture
                                     {:target :interpreter :entry :process
                                      :precision :f32})
        _ (dsp/set-data! interpreter-art :tbl tbl)
        iout (js/Float32Array. 1)
        _ (dsp/process! interpreter-art {:output iout :frames 1
                                         :sample-rate 48000.0})
        expected (real->vector iout)
        artifact (dsp/compile sharing-fixture
                              {:target target :entry :process :precision :f32})]
    (-> (loaded-module artifact target)
        (.then
         (clojure.core/fn [loaded]
           (let [runner (browser-host/process-runner artifact loaded)
                 out (js/Float32Array. 1)]
             (dsp/set-data! runner :tbl tbl)
             (dsp/process! runner {:output out :frames 1 :sample-rate 48000.0})
             (let [actual (real->vector out)]
               (require! (= actual expected)
                         (str "the " label " shared-data check drifted: "
                              (pr-str actual) " vs " (pr-str expected)))
               (require! (= [11.0] actual)
                         (str "the " label " callee did not read the entry's data: "
                              (pr-str actual)))
               {:name row-name
                :passed? true
                :detail (str "a callee read the entry's host-uploaded region"
                             " through a call on " label)})))))))

;; ---------------------------------------------------------------------------
;; Shared process-level state from callees (Ext 3, P5b)
;; ---------------------------------------------------------------------------

;; A record-parameter callee (`§3.2`) addresses the entry's own record through an
;; explicit parameter; this replaced `^:process-scoped`.
(dsp/defstruct counter-state
  [{:name n :type :int :init 0}])

(dsp/defn bump-shared-counter
  "A record-parameter callee reading and writing the entry's `counter` record."
  {:return-type :float}
  [{:name c :struct counter-state}]
  (let [next (+ (:n c) 1)]
    (do (set! (:n c) next)
        (int->float next))))

(dsp/defn shared-state-fixture
  {:state [{:name counter :struct counter-state}]
   :process {:input false :controls []}}
  []
  (bump-shared-counter counter))

(defn- shared-state-target-test
  "Run the record-parameter fixture on one browser target and compare the running
  counter with the interpreter. A frame-mode body calls the callee once per
  frame, so the counter is the frame number only if the callee really addresses
  the entry's own slot."
  [target]
  (let [label (if (= :wasm target) "Wasm" "JavaScript")
        row-name (str label " record parameter state")
        frames 4
        options {:entry :process :precision :f32}
        interpreter-art (dsp/compile shared-state-fixture
                                     (assoc options :target :interpreter))
        iout (js/Float32Array. frames)
        _ (dsp/process! interpreter-art {:output iout :frames frames
                                         :sample-rate 48000.0})
        expected (real->vector iout)
        artifact (dsp/compile shared-state-fixture (assoc options :target target))]
    (-> (loaded-module artifact target)
        (.then
         (clojure.core/fn [loaded]
           (let [runner (browser-host/process-runner artifact loaded)
                 out (js/Float32Array. frames)]
             (dsp/process! runner {:output out :frames frames :sample-rate 48000.0})
             (let [actual (real->vector out)]
               (require! (= actual expected)
                         (str "the " label " record parameter state check drifted: "
                              (pr-str actual) " vs " (pr-str expected)))
               (require! (= [1.0 2.0 3.0 4.0] actual)
                         (str "the " label " callee did not share the entry's"
                              " counter: " (pr-str actual)))
               {:name row-name
                :passed? true
                :detail (str "a record-parameter callee read and advanced the"
                             " entry's state on " label)})))))))

;; ---------------------------------------------------------------------------
;; Dynamic Wasm linear memory (Ext 6, P6)
;; ---------------------------------------------------------------------------

(dsp/defn pool-tail-fixture
  "Ext 6: report the last element of a host-uploaded `i32` region. The length is
  whatever the host uploaded, so this answers correctly only if the buffer was
  placed and the memory grown to hold it."
  {:process {:input false
             :data [{:name :pool :type :i32}]}}
  []
  (int->float (data-load :pool (- (data-length :pool) 1))))

(defn- wasm-growth-target-test
  "Upload an `i32` region far larger than the module's initial linear memory and
  read its tail back. A static region could not hold it, so this passes only if
  the host grew the memory and the module read the host-chosen offset from the
  directory (Ext 6)."
  []
  (let [row-name "Wasm data growth"
        elements 40000                       ;; 160000 bytes over a 64 KiB page
        pool (js/Int32Array. elements)
        _ (aset pool (dec elements) 12345)
        artifact (dsp/compile pool-tail-fixture
                              {:target :wasm :entry :process :precision :f32})
        initial-bytes (* (long (get-in artifact [:memory :initial-pages])) 65536)]
    (-> (loaded-module artifact :wasm)
        (.then
         (clojure.core/fn [loaded]
           (let [runner (browser-host/process-runner artifact loaded)
                 out (js/Float32Array. 1)]
             (require! (< initial-bytes (.-byteLength pool))
                       (str "this check only means something when the upload ("
                            (.-byteLength pool) " bytes) exceeds the initial memory ("
                            initial-bytes " bytes)"))
             (dsp/set-data! runner :pool pool)
             (dsp/process! runner {:output out :frames 1 :sample-rate 48000.0})
             (let [actual (real->vector out)]
               (require! (= [12345.0] actual)
                         (str "the Wasm module did not read the grown buffer's"
                              " tail: " (pr-str actual)))
               {:name row-name
                :passed? true
                :detail (str "uploaded " (.-byteLength pool) " bytes over a "
                             initial-bytes "-byte initial memory and read its tail"
                             " back")})))))))

(defn- wasm-refresh-target-test
  "Upload a small region, run, then a much larger one (forcing growth and a new
  `memory.buffer`), reset, and run again. The later run must see the new data —
  a view over the detached old buffer would not — and a reset must leave the
  uploaded region alone (Ext 1 keeps it out of `init`/`reset`)."
  []
  (let [row-name "Wasm data survives growth and reset"
        small (js/Int32Array. #js [111])
        large (js/Int32Array. 40000)
        _ (aset large (dec (.-length large)) 22222)
        artifact (dsp/compile pool-tail-fixture
                              {:target :wasm :entry :process :precision :f32})
        read-out (fn [runner]
                   (let [out (js/Float32Array. 1)]
                     (dsp/process! runner {:output out :frames 1
                                           :sample-rate 48000.0})
                     (real->vector out)))]
    (-> (loaded-module artifact :wasm)
        (.then
         (clojure.core/fn [loaded]
           (let [runner (browser-host/process-runner artifact loaded)
                 memory (gobj/get (.-exports (:instance runner)) "memory")
                 before (.-buffer memory)]
             (dsp/set-data! runner :pool small)
             (let [first-actual (read-out runner)]
               (dsp/set-data! runner :pool large)
               (let [after (.-buffer memory)]
                 (require! (not (identical? before after))
                           "the larger upload must have replaced the memory buffer")
                 (dsp/reset! runner)
                 (let [second-actual (read-out runner)]
                   (require! (= [111.0] first-actual)
                             (str "the small upload did not read back: "
                                  (pr-str first-actual)))
                   (require! (= [22222.0] second-actual)
                             (str "the run after growth and reset did not read the"
                                  " new buffer: " (pr-str second-actual)))
                   {:name row-name
                    :passed? true
                    :detail (str "read a small region, grew the memory for a"
                                 " larger one, reset, and still read the larger"
                                 " region's tail")})))))))))

(defn- wasm-out-of-memory-target-test
  "Ask a real Wasm memory to grow past the 32-bit limit and take the refusal as a
  structured error rather than letting a later store walk past the end of memory
  (Ext 6)."
  []
  (let [memory (js/WebAssembly.Memory. #js {:initial 1})
        before (.-byteLength (.-buffer memory))
        failure (try
                  (wasm-kernels/grow-memory! memory (* 5 1024 1024 1024) 65536 :pool)
                  nil
                  (catch :default error (ex-data error)))]
    (require! (some? failure) "an impossible growth must throw")
    (require! (= :data-out-of-memory (:kind failure))
              (str "the refusal must be structured, not a bare host error: "
                   (pr-str failure)))
    (require! (= :pool (:data-id failure))
              (str "the error must name the buffer that did not fit: "
                   (pr-str failure)))
    (require! (<= (* 5 1024 1024 1024) (long (:required-bytes failure)))
              (str "the error must carry the size that was refused: "
                   (pr-str failure)))
    (require! (= before (.-byteLength (.-buffer memory)))
              "a refused growth must leave the memory as it was")
    {:name "Wasm data out-of-memory"
     :passed? true
     :detail (str "a 5 GiB request was refused as " (pr-str (:kind failure))
                  " and left the memory at " before " bytes")}))

(defn- check-lane-pool
  "Compare a pool's lane delivery on a browser kernel against the interpreter
  pool: the same shared lane, the same note, the same block.

  The JavaScript host hands the region to the generated process; the Wasm host
  copies it into each instance's linear memory. Both must render what the
  interpreter pool renders (M4b)."
  [name runtime abi ir channels kernel]
  (let [lane (js/Float32Array. #js [1.0 2.0 3.0 4.0])
        play (clojure.core/fn [k]
               (let [p (pool/voice-pool runtime k)
                     block (render-block channels 4)]
                 (pool/set-shared-lane! p "amount" lane)
                 (pool/note-on! p 60 1.0)
                 (pool/render! p block 4 48000.0)
                 (block->vectors block channels)))
        actual (play kernel)
        expected (play (interpreter-kernels/interpreter-kernel ir abi))]
    (require! (= actual expected)
              (str name " drifted from the interpreter: "
                   (pr-str actual) " vs " (pr-str expected)))
    (require! (= expected [[11.0 12.0 13.0 14.0]])
              (str name ": a lane of 1,2,3,4 beside a scalar of 10 must render"
                   " 11..14, not " (pr-str expected)))
    {:name name
     :passed? true
     :detail (str "a shared lane rendered " (count (first actual))
                  " frames across " channels " channels, matching the interpreter")}))

(defn- javascript-lane-test
  "The JavaScript host: the region is handed to the generated process."
  []
  (-> (js/Promise.all
       #js [(fetch-edn "/omkamra/dsp/harness/testbed/lane-bundle")
            (response-text "/omkamra/dsp/harness/testbed/lane-source")])
      (.then
       (clojure.core/fn [[bundle source]]
         (-> (browser-host/import-module! source)
             (.then
              (clojure.core/fn [module]
                (let [abi (:abi bundle)]
                  (check-lane-pool
                   "JavaScript lane delivery"
                   (:runtime bundle) abi (reader/read-string (:ir bundle))
                   (or (get-in abi [:channels :count]) 1)
                   (js-kernels/js-kernel (gobj/get module "createKernel") abi
                                         {:precision (:precision bundle)}))))))))))

(defn- wasm-lane-test
  "The Wasm host: the region is copied into each instance's linear memory."
  []
  (-> (fetch-edn "/omkamra/dsp/harness/testbed/lane-bundle?target=wasm")
      (.then
       (clojure.core/fn [bundle]
         (-> (browser-host/assemble-wasm! (:wat bundle))
             (.then
              (clojure.core/fn [bytes]
                (let [module (js/WebAssembly.Module. bytes)
                      abi (:abi bundle)]
                  (check-lane-pool
                   "Wasm lane delivery"
                   (:runtime bundle) abi (reader/read-string (:ir bundle))
                   (or (get-in abi [:channels :count]) 1)
                   (wasm-kernels/wasm-kernel module abi (:memory bundle)
                                             {:precision (:precision bundle)}))))))))))

(defn- check-voice-lane-pool
  "Compare a pool's *per-voice* lane delivery on a browser kernel against the
  interpreter pool: two voices, two different curves, one block.

  A per-voice lane needs a region per voice, which the JavaScript host hands to
  each kernel and the Wasm host writes straight into each instance's own memory
  (M4c). The values are the ones `omkamra.dsp.tests.synth` uses on the JVM, so
  the two sides of the project pin the same numbers."
  [name runtime abi ir channels kernel]
  (let [first-lane (js/Float32Array. #js [1.0 2.0 3.0 4.0])
        second-lane (js/Float32Array. #js [10.0 10.0 10.0 10.0])
        play (clojure.core/fn [k]
               (let [p (pool/voice-pool runtime k)
                     block (render-block channels 4)]
                 (pool/set-voice-lane! p 0 "amount" first-lane)
                 (pool/set-voice-lane! p 1 "amount" second-lane)
                 (pool/note-on! p 60 1.0)
                 (pool/note-on! p 64 1.0)
                 (pool/render! p block 4 48000.0)
                 (block->vectors block channels)))
        actual (play kernel)
        expected (play (interpreter-kernels/interpreter-kernel ir abi))]
    (require! (= actual expected)
              (str name " drifted from the interpreter: "
                   (pr-str actual) " vs " (pr-str expected)))
    (require! (= expected [[31.0 32.0 33.0 34.0]])
              (str name ": (10+1..4) + (10+10) must render 31..34, not "
                   (pr-str expected)))
    {:name name
     :passed? true
     :detail (str "two voices, each with its own lane, matched the interpreter"
                  " over " (* (count actual) 4) " frames")}))

(defn- check-channel-lane-pool
  "Compare a pool's *per-channel* lane delivery on a browser kernel against the
  interpreter pool (H3).

  `bend` is the pool's global source bank indexed by *channel*, so the lane
  beside it is a curve per channel and a voice reads the curve of the channel it
  is on: one voice takes three channels in turn (its region must follow it), and
  a curve published while it sounds must reach it. The numbers are the ones
  `omkamra.dsp.tests.synth` pins on the JVM, so the two sides of the project pin
  the same samples."
  [name runtime abi ir channels kernel]
  (let [play (clojure.core/fn [k steps]
               (let [p (pool/voice-pool runtime k)
                     render (clojure.core/fn []
                              (let [block (render-block channels 4)]
                                (pool/render! p block 4 48000.0)
                                (first (block->vectors block channels))))]
                 (mapv (clojure.core/fn [step]
                         (case (first step)
                           :lane (do (pool/set-channel-lane!
                                      p (nth step 1) "bend"
                                      (js/Float32Array. (clj->js (nth step 2))))
                                     nil)
                           :note (do (pool/note-on! p (nth step 1) 1.0 (nth step 2)) nil)
                           :render (render)))
                       steps)))
        steps [[:lane 0 [1.0 2.0 3.0 4.0]]
               [:lane 1 [10.0 20.0 30.0 40.0]]
               [:note 60 0] [:render]
               [:note 62 1] [:render]
               [:note 64 5] [:render]
               [:lane 5 [5.0 5.0 5.0 5.0]] [:render]]
        actual (filterv some? (play kernel steps))
        expected (filterv some? (play (interpreter-kernels/interpreter-kernel ir abi)
                                      steps))]
    (require! (= actual expected)
              (str name " drifted from the interpreter: "
                   (pr-str actual) " vs " (pr-str expected)))
    (require! (= [[1.0 2.0 3.0 4.0] [10.0 20.0 30.0 40.0] [0.0 0.0 0.0 0.0]
                  [5.0 5.0 5.0 5.0]]
                 actual)
              (str name ": one voice on channels 0, 1 and 5, then a curve"
                   " published under it, must render [1..4] [10..40] [0] [5], not "
                   (pr-str actual)))
    {:name name
     :passed? true
     :detail (str "one voice followed its channel's curve, its channel change and"
                  " a curve published while it sounded")}))

(defn- javascript-channel-lane-test
  "The JavaScript host over a pool whose lane is per channel."
  []
  (-> (js/Promise.all
       #js [(fetch-edn "/omkamra/dsp/harness/testbed/bend-lane-bundle")
            (response-text "/omkamra/dsp/harness/testbed/bend-lane-source")])
      (.then
       (clojure.core/fn [[bundle source]]
         (-> (browser-host/import-module! source)
             (.then
              (clojure.core/fn [module]
                (let [abi (:abi bundle)]
                  (check-channel-lane-pool
                   "JavaScript channel lane"
                   (:runtime bundle) abi (reader/read-string (:ir bundle))
                   (or (get-in abi [:channels :count]) 1)
                   (js-kernels/js-kernel (gobj/get module "createKernel") abi
                                         {:precision (:precision bundle)}))))))))))

(defn- wasm-channel-lane-test
  "The Wasm host over the same pool: each instance owns its memory, so the curve
  is written into the voice's own region either way."
  []
  (-> (fetch-edn "/omkamra/dsp/harness/testbed/bend-lane-bundle?target=wasm")
      (.then
       (clojure.core/fn [bundle]
         (-> (browser-host/assemble-wasm! (:wat bundle))
             (.then
              (clojure.core/fn [bytes]
                (let [module (js/WebAssembly.Module. bytes)
                      abi (:abi bundle)]
                  (check-channel-lane-pool
                   "Wasm channel lane"
                   (:runtime bundle) abi (reader/read-string (:ir bundle))
                   (or (get-in abi [:channels :count]) 1)
                   (wasm-kernels/wasm-kernel module abi (:memory bundle)
                                             {:precision (:precision bundle)}))))))))))

(defn- check-shared-pool
  "Compare a pool's shared-region delivery on a browser kernel against the
  interpreter pool: one parameter, two voices, one block.

  A shared control is not a voice's storage — the kernel owns one region for the
  whole pool — so one `set-shared-parameter!` reaches both voices, including a voice that
  starts after it (M5). The numbers are literal as well as differential, so a
  comparison of two blocks of nothing cannot pass.
  "
  [name runtime abi ir channels kernel]
  (let [play (clojure.core/fn [k]
               (let [p (pool/voice-pool runtime k)
                     default-block (render-block channels 4)
                     block (render-block channels 4)]
                 (pool/note-on! p 60 1.0)
                 (pool/note-on! p 64 1.0)
                 (pool/render! p default-block 4 48000.0)
                 (pool/set-shared-parameter! p "amount" 0.5)
                 (pool/render! p block 4 48000.0)
                 [(block->vectors default-block channels)
                  (block->vectors block channels)]))
        [default-actual actual] (play kernel)
        [default-expected expected] (play (interpreter-kernels/interpreter-kernel ir abi))]
    (require! (= default-actual default-expected)
              (str name " drifted from the interpreter on the default: "
                   (pr-str default-actual) " vs " (pr-str default-expected)))
    (require! (= actual expected)
              (str name " drifted from the interpreter: "
                   (pr-str actual) " vs " (pr-str expected)))
    (require! (= expected [[3.0 3.0 3.0 3.0]])
              (str name ": one write of 0.5 must drive two voices of 0.5 + 1.0"
                   " to 3.0, not " (pr-str expected)))
    {:name name
     :passed? true
     :detail (str "the declared default, then one shared write, drove "
                  (count (first actual)) " frames of two voices")}))

(defn- javascript-shared-test
  "The JavaScript host: the shared region is a trailing argument, one per pool."
  []
  (-> (js/Promise.all
       #js [(fetch-edn "/omkamra/dsp/harness/testbed/shared-voice-bundle")
            (response-text "/omkamra/dsp/harness/testbed/shared-voice-source")])
      (.then
       (clojure.core/fn [[bundle source]]
         (-> (browser-host/import-module! source)
             (.then
              (clojure.core/fn [module]
                (let [abi (:abi bundle)]
                  (check-shared-pool
                   "JavaScript shared parameter"
                   (:runtime bundle) abi (reader/read-string (:ir bundle))
                   (or (get-in abi [:channels :count]) 1)
                   (js-kernels/js-kernel (gobj/get module "createKernel") abi
                                         {:precision (:precision bundle)}))))))))))

(defn- wasm-shared-test
  "The Wasm host: the pool's region is copied into each instance's memory."
  []
  (-> (fetch-edn "/omkamra/dsp/harness/testbed/shared-voice-bundle?target=wasm")
      (.then
       (clojure.core/fn [bundle]
         (-> (browser-host/assemble-wasm! (:wat bundle))
             (.then
              (clojure.core/fn [bytes]
                (let [module (js/WebAssembly.Module. bytes)
                      abi (:abi bundle)]
                  (check-shared-pool
                   "Wasm shared parameter"
                   (:runtime bundle) abi (reader/read-string (:ir bundle))
                   (or (get-in abi [:channels :count]) 1)
                   (wasm-kernels/wasm-kernel module abi (:memory bundle)
                                             {:precision (:precision bundle)}))))))))))

(defn- javascript-voice-lane-test
  "The JavaScript host: one region per voice, handed to each generated process."
  []
  (-> (js/Promise.all
       #js [(fetch-edn "/omkamra/dsp/harness/testbed/voice-lane-bundle")
            (response-text "/omkamra/dsp/harness/testbed/voice-lane-source")])
      (.then
       (clojure.core/fn [[bundle source]]
         (-> (browser-host/import-module! source)
             (.then
              (clojure.core/fn [module]
                (let [abi (:abi bundle)]
                  (check-voice-lane-pool
                   "JavaScript voice lane delivery"
                   (:runtime bundle) abi (reader/read-string (:ir bundle))
                   (or (get-in abi [:channels :count]) 1)
                   (js-kernels/js-kernel (gobj/get module "createKernel") abi
                                         {:precision (:precision bundle)}))))))))))

(defn- wasm-voice-lane-test
  "The Wasm host: the region is each instance's own, in its own memory."
  []
  (-> (fetch-edn "/omkamra/dsp/harness/testbed/voice-lane-bundle?target=wasm")
      (.then
       (clojure.core/fn [bundle]
         (-> (browser-host/assemble-wasm! (:wat bundle))
             (.then
              (clojure.core/fn [bytes]
                (let [module (js/WebAssembly.Module. bytes)
                      abi (:abi bundle)]
                  (check-voice-lane-pool
                   "Wasm voice lane delivery"
                   (:runtime bundle) abi (reader/read-string (:ir bundle))
                   (or (get-in abi [:channels :count]) 1)
                   (wasm-kernels/wasm-kernel module abi (:memory bundle)
                                             {:precision (:precision bundle)}))))))))))

;; ---------------------------------------------------------------------------
;; A fused worklet node: one node, `slots` voices (F5)
;; ---------------------------------------------------------------------------
;;
;; A fused voice is one process holding `slots` voices, so one worklet node
;; renders all of them in one call, and its parameters are the *fused* interface:
;; a per-slot parameter for every per-slot control (`gate_0`, `frequency_0`,
;; `gate_1`, ...), because the adapter writes a parameter into the kernel's
;; control array at the parameter's own index and has no pool to map through.
;;
;; The check drives the two slots apart -- 220 on one, 440 on the other -- and
;; renders three times: slot 0 alone, slot 1 alone, and both. The voice scales its
;; output by `frequency`, so:
;;
;; - slot 1's block has to be twice slot 0's, which is what shows a parameter
;;   reached the slot it names rather than a neighbour's control block;
;; - the both-slots block has to be their sum, which is what shows one node
;;   rendered both voices rather than one.

(defn- render-fused-worklet
  "Render one block on a fresh fused worklet node and return its first channel.

  `context` is the node's; `install` is
  `omkamra.dsp.hosts.browser/install-worklet!`'s result (the processor name and
  its ABI-derived options); `parameters` are the node's own parameter values;
  `reset?` asks for a reset, which a Wasm adapter needs after instantiation so
  its first block is a fresh pool's."
  [context {:keys [processor-name processor-options]} parameters reset?]
  (let [node-options (clj->js {:numberOfInputs 0
                               :numberOfOutputs 1
                               :channelCount 1
                               :channelCountMode "explicit"
                               :outputChannelCount [1]
                               :parameterData parameters
                               :processorOptions processor-options})
        node (js/AudioWorkletNode. context processor-name node-options)]
    (.connect node (.-destination context))
    (-> (worklet-ready node)
        (.then
         (clojure.core/fn [_]
           (if reset? (worklet-reset! node) (js/Promise.resolve nil))))
        (.then (clojure.core/fn [_] (.startRendering context)))
        (.then (clojure.core/fn [buffer]
                 (vec (array-seq (.getChannelData buffer 0))))))))

(defn- fused-worklet-parameters
  "The fused interface's per-slot values: each slot's own `gate` and `frequency`,
  indexed by slot."
  [gates frequencies]
  (into {}
        (mapcat (clojure.core/fn [slot]
                  [[(str "gate_" slot) (if (nth gates slot) 1.0 0.0)]
                   [(str "frequency_" slot) (nth frequencies slot)]]))
        (range (count gates))))

(defn- peak-of
  [block]
  (reduce clojure.core/max 0.0 (map #(js/Math.abs %) block)))

(defn- check-fused-worklet
  "Render a fused worklet node as one slot, the other, and both; ask that the
  parameters reached the right slots and that both were rendered."
  [name render]
  (-> (js/Promise.all
       #js [(render (fused-worklet-parameters [true false] [220.0 440.0]))
            (render (fused-worklet-parameters [false true] [220.0 440.0]))
            (render (fused-worklet-parameters [true true] [220.0 440.0]))])
      (.then
       (clojure.core/fn [[first-slot second-slot both]]
         (let [first-peak (peak-of first-slot)
               second-peak (peak-of second-slot)
               sum (mapv + first-slot second-slot)
               worst (reduce clojure.core/max 0.0
                             (map (clojure.core/fn [a b] (js/Math.abs (- a b)))
                                  both sum))]
           (require! (> first-peak 1e-4)
                     (str name " rendered silence for a gated slot: " first-peak))
           (require! (compare/matches? (/ second-peak first-peak) 2.0)
                     (str name ": slot 1's frequency is twice slot 0's, so its block"
                          " should be too, but the peaks were " first-peak " and "
                          second-peak))
           (require! (< worst 1e-3)
                     (str name " rendered both slots as something other than their"
                          " sum: worst sample differs by " worst))
           {:name name
            :passed? true
            :detail (str "one node rendered both slots: slot 1 at twice slot 0's"
                         " frequency, and both together as their sum (worst " worst
                         ")")})))))

;; `fused-worklet-options` was removed in P14: the processor options are now
;; derived from the fused artifact by `omkamra.dsp.hosts.browser/processor-options`.

(defn- javascript-fused-worklet-test
  "The JavaScript host: one worklet node over the fused kernel, driven by the
  fused interface's per-slot parameters (F5)."
  []
  (-> (fetch-edn "/omkamra/dsp/harness/testbed/fused-worklet-artifact?slots=2")
      (.then
       (clojure.core/fn [artifact]
         (check-fused-worklet
          "JavaScript fused worklet"
          (clojure.core/fn [parameters]
            (let [context (js/OfflineAudioContext. 1 256 44100)]
              (-> (browser-host/install-worklet!
                   context artifact
                   {:base-url "/omkamra/dsp/harness/testbed/worklet-base-js"
                    :processor-name "omkamra-dsp-fused-kernel"
                    :kernel-source (:source artifact)})
                  (.then (clojure.core/fn [install]
                           (render-fused-worklet context install parameters false)))))))))))

(defn- wasm-fused-worklet-test
  "The Wasm host: one worklet node over the fused module, driven by the fused
  interface's per-slot parameters (F5)."
  []
  (-> (fetch-edn "/omkamra/dsp/harness/testbed/fused-worklet-artifact?target=wasm&slots=2")
      (.then
       (clojure.core/fn [artifact]
         (check-fused-worklet
          "Wasm fused worklet"
          (clojure.core/fn [parameters]
            (let [context (js/OfflineAudioContext. 1 256 44100)]
              (-> (browser-host/install-worklet!
                   context artifact
                   {:base-url "/omkamra/dsp/harness/testbed/worklet-base-wasm"
                    :processor-name "omkamra-dsp-wasm-fused-kernel"})
                  (.then (clojure.core/fn [install]
                           (render-fused-worklet context install parameters true)))))))))))

;; ---------------------------------------------------------------------------
;; A fused pool: one process, slots voices (M6c)
;; ---------------------------------------------------------------------------
;;
;; A fused bundle is `slots` copies of a voice compiled as one `(poly slots
;; voice)` process (D52), which the host is handed as a `fusion/fused-mapping`.
;; The pool stays base-shaped, so these checks drive the fused pool and a plain
;; interpreter pool over the *base* voice with the same operations and compare
;; what they render -- the differential the JVM suite runs, now on the browser
;; kernels. Two seams are visible here: a steal resets one slot's call partition
;; (M6a, seam 3), and a released voice is freed from its own slot's `:activity`
;; (M6 seam 4).

(defn- shut-gate
  "Write gate 0 for voice `index`, leaving its other controls alone."
  [p index control-count]
  (let [values (js/Float32Array. control-count)]
    (pool/read-controls! p index values)
    (aset values 0 0.0)
    (pool/set-voice-controls! p index values)))

(defn- audible?
  "True when a rendered block (a vector of channel vectors) has any non-zero
  sample -- so a comparison cannot pass on two blocks of nothing."
  [block]
  (boolean (some (clojure.core/fn [channel]
                   (some (clojure.core/fn [sample] (not (zero? sample))) channel))
                 block)))

(defn- fused-steal
  "Render a two-slot pool through a steal: gate slot 0 shut, sound slot 1 over two
  blocks, steal the oldest (slot 0), sound on. Returns the rendered blocks.

  Slot 0 is silent, so a fused kernel that reset the whole instance instead of
  slot 0's call partition would restart slot 1's envelope and delay line, and the
  third block -- the one after the steal -- would differ."
  [runtime kernel channels control-count]
  (let [p (pool/voice-pool runtime kernel)
        render (clojure.core/fn []
                 (let [block (render-block channels 128)]
                   (pool/render! p block 128 48000.0)
                   (block->vectors block channels)))]
    (pool/note-on! p 72 1.0)
    (pool/note-on! p 69 1.0)
    (shut-gate p 0 control-count)
    (let [first-block (render)
          second-block (render)
          stolen (pool/note-on! p 60 1.0)
          _ (shut-gate p 0 control-count)
          after (render)]
      {:stolen stolen
       :blocks [first-block second-block after]})))

(defn- fused-activity
  "Render a pool through a release, reporting whether the voice is held for its
  tail and then freed from its own `:activity`.

  The voice reports active for a few blocks after its gate closes, so a fused
  kernel that could not read its slot's special (and saw a stale zero) would free
  on the first release block; a pool that never read activity would hold it
  forever. Both differ from the interpreter pool."
  [runtime kernel channels]
  (let [p (pool/voice-pool runtime kernel)
        render (clojure.core/fn []
                 (pool/render! p (render-block channels 128) 128 48000.0))]
    (pool/note-on! p 69 1.0)
    (render)
    (pool/note-off! p 69)
    (render)
    (let [held (count (pool/voice-snapshot p))]
      (dotimes [_ 4] (render))
      {:held held
       :freed (count (pool/voice-snapshot p))
       :released (:released (pool/pool-stats p))})))

(defn- check-fused-pool
  "Compare a fused pool on a browser kernel against the interpreter pool over the
  base voice: the same runtime, the same operations, block for block."
  [name runtime base-abi base-ir channels kernel]
  (let [control-count (clojure.core/count (:controls base-abi))
        oracle (interpreter-kernels/interpreter-kernel base-ir base-abi)
        actual-steal (fused-steal runtime kernel channels control-count)
        expected-steal (fused-steal runtime oracle channels control-count)]
    (require! (= actual-steal expected-steal)
              (str name " drifted from the interpreter through a steal: "
                   (pr-str actual-steal) " vs " (pr-str expected-steal)))
    (require! (= 0 (:stolen actual-steal))
              (str name ": the oldest slot should be the one stolen"))
    (require! (audible? (last (:blocks actual-steal)))
              (str name ": the pool should render sound, not silence"))
    (let [actual (fused-activity runtime kernel channels)
          expected (fused-activity runtime oracle channels)]
      (require! (= actual expected)
                (str name " freed differently from the interpreter: "
                     (pr-str actual) " vs " (pr-str expected)))
      (require! (= 1 (:held actual))
                (str name ": the release tail should be held for a block"))
      (require! (zero? (:freed actual))
                (str name ": the voice should be freed once the envelope ends")))
    {:name name
     :passed? true
     :detail (str "two slots matched the interpreter across a steal, and a released"
                  " voice held its tail then freed from its own :activity")}))

(defn- check-stateless-fused-pool
  "H4: a fused pool whose slots have no state at all.

  `:gate-latch false` means nothing supplies a per-call-site latch, so each slot owns an
  *empty* call partition: a slot is only an identity, and a reset is a no-op
  because there is nothing of its own to restore. The interpreter pool over the
  base voice is the oracle, and the samples are literal too — 60*1.0 + 64*0.5 is
  92 — so a comparison of two blocks of nothing cannot pass."
  [name runtime base-abi base-ir channels kernel]
  (let [play (clojure.core/fn [k]
               (let [p (pool/voice-pool runtime k)
                     block (render-block channels 4)]
                 (pool/note-on! p 60 1.0)
                 (pool/note-on! p 64 0.5)
                 (pool/render! p block 4 48000.0)
                 (block->vectors block channels)))
        actual (play kernel)
        expected (play (interpreter-kernels/interpreter-kernel base-ir base-abi))]
    (require! (= actual expected)
              (str name " drifted from the interpreter: "
                   (pr-str actual) " vs " (pr-str expected)))
    (require! (= [[92.0 92.0 92.0 92.0]] actual)
              (str name " should render 92 per frame (60*1.0 + 64*0.5), not "
                   (pr-str actual)))
    {:name name
     :passed? true
     :detail "two stateless slots shared one instance and matched the interpreter"}))

(defn- javascript-stateless-fused-test
  "The JavaScript host over a fused pool with nothing to reset."
  []
  (-> (js/Promise.all
       #js [(fetch-edn "/omkamra/dsp/harness/testbed/stateless-fused-bundle")
            (response-text "/omkamra/dsp/harness/testbed/stateless-fused-source")])
      (.then
       (clojure.core/fn [[bundle source]]
         (-> (browser-host/import-module! source)
             (.then
              (clojure.core/fn [module]
                (let [abi (:abi bundle)]
                  (check-stateless-fused-pool
                   "JavaScript stateless fused pool"
                   (:runtime bundle) (:base-abi bundle)
                   (reader/read-string (:base-ir bundle))
                   (or (get-in abi [:channels :count]) 1)
                   (js-kernels/js-kernel
                    (gobj/get module "createKernel") abi
                    {:precision (:precision bundle)
                     :mapping (fusion/runtime-mapping (:controls abi)
                                                      (:fusion bundle))}))))))))))

(defn- wasm-stateless-fused-test
  "The Wasm host over the same pool: an empty partition has no layout segments in
  the instance's memory, so the range resolution must accept that rather than
  fail on an empty set."
  []
  (-> (fetch-edn "/omkamra/dsp/harness/testbed/stateless-fused-bundle?target=wasm")
      (.then
       (clojure.core/fn [bundle]
         (-> (browser-host/assemble-wasm! (:wat bundle))
             (.then
              (clojure.core/fn [bytes]
                (let [module (js/WebAssembly.Module. bytes)
                      abi (:abi bundle)]
                  (check-stateless-fused-pool
                   "Wasm stateless fused pool"
                   (:runtime bundle) (:base-abi bundle)
                   (reader/read-string (:base-ir bundle))
                   (or (get-in abi [:channels :count]) 1)
                   (wasm-kernels/wasm-kernel
                    module abi (:memory bundle)
                    {:precision (:precision bundle)
                     :mapping (fusion/runtime-mapping (:controls abi)
                                                      (:fusion bundle))}))))))))))

(defn- javascript-fused-pool-test
  "The JavaScript host: the fused instance is the generated kernel object, and its
  arena is the state a per-slot reset restores."
  []
  (-> (js/Promise.all
       #js [(fetch-edn "/omkamra/dsp/harness/testbed/fused-pool-bundle")
            (response-text "/omkamra/dsp/harness/testbed/fused-pool-source")])
      (.then
       (clojure.core/fn [[bundle source]]
         (let [run (clojure.core/fn [module]
                     (let [abi (:abi bundle)
                           kernel (js-kernels/js-kernel
                                   (gobj/get module "createKernel") abi
                                   {:precision (:precision bundle)
                                    :mapping (fusion/runtime-mapping
                                              (:controls abi) (:fusion bundle))})]
                       (check-fused-pool
                        "JavaScript fused pool"
                        (:runtime bundle) (:base-abi bundle)
                        (reader/read-string (:base-ir bundle))
                        (or (get-in abi [:channels :count]) 1)
                        kernel)))]
           (-> (browser-host/import-module! source)
               (.then run)))))))

(defn- wasm-fused-pool-test
  "The Wasm host: the fused instance is one module instance, and a per-slot reset
  copies that slot's call partition back from the instance's initial state."
  []
  (-> (fetch-edn "/omkamra/dsp/harness/testbed/fused-pool-bundle?target=wasm")
      (.then
       (clojure.core/fn [bundle]
         (-> (browser-host/assemble-wasm! (:wat bundle))
             (.then
              (clojure.core/fn [bytes]
                (let [module (js/WebAssembly.Module. bytes)
                      abi (:abi bundle)
                      kernel (wasm-kernels/wasm-kernel
                              module abi (:memory bundle)
                              {:precision (:precision bundle)
                               :mapping (fusion/runtime-mapping
                                         (:controls abi) (:fusion bundle))})]
                  (check-fused-pool
                   "Wasm fused pool"
                   (:runtime bundle) (:base-abi bundle)
                   (reader/read-string (:base-ir bundle))
                   (or (get-in abi [:channels :count]) 1)
                   kernel)))))))))

(defn- worst-abs-diff
  "The largest absolute difference between two block sequences, flattened."
  [actual expected]
  (letfn [(flat [x]
            (cond (sequential? x) (mapcat flat x)
                  (number? x) [x]
                  :else []))]
    (reduce clojure.core/max 0.0
            (map (clojure.core/fn [a e] (js/Math.abs (- a e)))
                 (flat actual) (flat expected)))))

;; ---------------------------------------------------------------------------
;; The pool worklet (H1, D123)
;; ---------------------------------------------------------------------------
;;
;; The pool itself, inside an AudioWorklet: a Shadow ES module (the `:esm` build
;; `:omkamra.dsp.pool-worklet`) loaded with `audioWorklet.addModule`, rendering
;; the same scripted notes the host pools do. A worklet scope has no `document`,
;; no script tags, and no `importScripts`, so a compiled kernel cannot be
;; imported: a JavaScript one is published on the scope's `globalThis` by a
;; second module, and a Wasm one is handed over as bytes in the processor
;; options. The rendered buffer is compared with the interpreter pool's own
;; replay of the script, which is the same differential the host pools get.

(def pool-worklet-events
  "The notes the pool worklet renders, by absolute frame.

  The pool's capacity is 2, so the third note-on *steals* -- deterministically, by
  the pool's own rule. The frames are multiples of the render quantum because this
  artifact is *planar*: a planar pool applies its events at the block boundary,
  and splitting a planar block at an event's exact frame needs one scratch per
  channel, which is 5c. A mono artifact is where 5b's sample accuracy lives, and
  the differential below states the boundary rule it shares with the oracle."
  [{:type :note-on :frame 0 :note 69 :velocity 1.0}
   {:type :note-on :frame 512 :note 72 :velocity 0.5}
   {:type :note-on :frame 1024 :note 76 :velocity 0.25}
   {:type :note-off :frame 4096 :note 69}
   {:type :note-off :frame 5120 :note 72}])

(def ^:private pool-worklet-total 8192)
(def ^:private pool-worklet-tolerance 1.0e-5)

(defn- apply-event-to-pool!
  "Apply one scripted event to a pool, the way the runtime applies a message."
  [pool event]
  (case (:type event)
    :note-on (pool/note-on! pool (:note event) (double (:velocity event))
                            (long (or (:channel event) 0)))
    :note-off (pool/note-off! pool (:note event) (long (or (:channel event) 0)))
    :all-notes-off (pool/all-notes-off! pool)))

(defn- pool-worklet-config
  "The one EDN string a pool worklet reads its whole configuration from.

  One string rather than several structured-cloned objects: reading it is also
  what proves the scope has a reader, protocol dispatch, and persistent data.
  The bundle is the *flattened* one (`synth-bundle`), not the artifact: a
  compiler artifact carries functions, which no EDN route can serve."
  [target bundle kernel-id]
  (let [abi (:abi bundle)]
    (pr-str (cond-> {:runtime (:runtime bundle)
                     :abi abi
                     :target target
                     :precision (get-in abi [:physical-type :precision])
                     :containment :reset}
              (= :interpreter target) (assoc :ir (reader/read-string (:ir bundle)))
              (some? kernel-id) (assoc :kernel-id kernel-id)
              (= :wasm target) (assoc :memory (:memory bundle))))))

(defn- pool-worklet-oracle
  "The same events, replayed through the interpreter pool, split at exactly the
  frames the worklet splits at.

  `block-frames` is the partition to render with. The events land at the same
  absolute frames either way -- that is the property sample-accurate dispatch
  claims -- so the output must not depend on it."
  ([runtime abi ir channels events block-frames]
   (pool-worklet-oracle runtime abi ir channels events block-frames nil nil))
  ([runtime abi ir channels events block-frames setup]
   (pool-worklet-oracle runtime abi ir channels events block-frames setup nil))
  ([runtime abi ir channels events block-frames setup lanes]
   (let [pool (pool/voice-pool runtime (interpreter-kernels/interpreter-kernel ir abi))
         _ (when setup (setup pool))
         block (render-block channels block-frames)
         events (vec (sort-by :frame events))]
     (loop [index 0
            frame 0
            samples (vec (repeat channels []))]
       (if (>= frame pool-worklet-total)
         {:samples samples
          :stats (pool/pool-stats pool)
          :voices (count (pool/voice-snapshot pool))}
         (let [index (loop [i index]
                       (if (and (< i (count events))
                                (<= (:frame (nth events i)) frame))
                         (do (apply-event-to-pool! pool (nth events i))
                             (recur (inc i)))
                         i))
               ;; The replay renders *blocks*, and splits each one at the events
               ;; inside it: an event-to-event window would run past the end of
               ;; the block it started in, which cannot matter to a lane-free
               ;; render -- the samples of a concatenation do not depend on how it
               ;; is segmented -- but does matter to a lane, whose curve belongs to
               ;; one block and is read from the block's own start.
               block-end (min pool-worklet-total
                              (+ frame (- block-frames (mod frame block-frames))))
               next-frame (let [event-frame (when (< index (count events))
                                              (:frame (nth events index)))]
                            (if (and event-frame
                                     (< event-frame block-end)
                                     (< event-frame pool-worklet-total))
                              event-frame
                              block-end))
               length (- next-frame frame)]
          ;; A lane curve is published for a *block*, so a fragment reads it at
          ;; its own offset -- `:values` is the curve's slice for this fragment,
          ;; which is the rule the worklet runtime implements. A replay whose
          ;; `:values` ignores the offset models a runtime that restarts the curve
          ;; at every fragment, and is what the check uses as a control.
           ;; A lane's *scope* is whose curve it is: a per-voice one is a curve
           ;; per voice, a shared one is one curve every voice reads, and a
           ;; per-channel one is the curve a voice reads for the channel it is
           ;; on -- the same three deliveries the pool runtime publishes.
           (doseq [{:keys [lane scope channel voices values]} lanes]
             (let [array (values (mod frame block-frames) length)]
               (case scope
                 :shared (pool/set-shared-lane! pool lane array)
                 :channel (pool/set-channel-lane! pool channel lane array)
                 (doseq [voice voices]
                   (pool/set-voice-lane! pool voice lane array)))))
         ;; Render first, then read: `block->vectors` copies, so reading before
         ;; the render would append the *previous* segment's samples.
           (pool/render! pool block length 44100.0)
           (recur index next-frame
                  (mapv (clojure.core/fn [channel-values acc]
                          (into acc (subvec channel-values 0 length)))
                        (block->vectors block channels)
                        samples))))))))

(defn- pool-worklet-messages
  "The messages a page posts to render `events`.

  A live page schedules against the runtime's `position` reports, one block ahead
  of the playhead; a check that renders offline knows the whole timeline and
  queues it before the first block, waiting for the runtime to confirm it."
  [events]
  (mapv (clojure.core/fn [event]
          (clj->js (cond-> {:type (name (:type event)) :frame (:frame event)}
                     (:note event) (assoc :note (:note event))
                     (:velocity event) (assoc :velocity (:velocity event)))))
        events))

(defn- pool-worklet-render!
  "Create the node, queue the timeline, wait until the scope holds it, and render.

  The barrier matters. An offline render starts on its first block, so an event
  message that arrives after that has missed its frame; the runtime answers a
  `status` with the number of events it has queued, so the page waits for exactly
  what it sent rather than guessing at a delay."
  [context {:keys [config channel-count kernel-bytes target processor-name
                   events parameter debug-segments extra-messages]
            :or {processor-name "omkamra-dsp-pool"
                 events pool-worklet-events}}]
  ;; `debugReports` because the check reads the scope's counters and voice count,
  ;; which the runtime posts only in diagnostic mode: the default audio path
  ;; allocates nothing (1.3).
  (let [processor-options (clj->js (cond-> {:config config :debugReports true}
                                     (= :wasm target)
                                     (assoc :kernelBytes kernel-bytes)
                                     debug-segments
                                     (assoc :debugSegments true)))
        node (js/AudioWorkletNode.
              context processor-name
              #js {:numberOfInputs 0
                   :numberOfOutputs 1
                   :channelCount channel-count
                   :channelCountMode "explicit"
                   :outputChannelCount #js [channel-count]
                   :processorOptions processor-options})
        messages (pool-worklet-messages events)
        ;; An AudioWorklet parameter is k-rate here: one value per block, which is
        ;; what the runtime reads (index 0 of the parameter's array).
        _ (when parameter
            (set! (.-value (.get (.-parameters node) (:name parameter)))
                  (:value parameter)))
        failures (atom [])
        report (atom nil)
        last-message (atom nil)
        ;; The runtime reports every 32 blocks, and a compiled kernel renders
        ;; 8192 frames in a few milliseconds -- fast enough that the *last*
        ;; reports are still in the port's queue when `startRendering` resolves.
        ;; The arm waits for the report that covers the whole context, or the
        ;; counters it reads are the ones from mid-render.
        final (js/Promise.
               (clojure.core/fn [resolve]
                 (let [handle (volatile! nil)
                       started (js/Date.now)
                       watch (js/setInterval
                              (clojure.core/fn []
                                (cond
                                  (and @report
                                       (= (.-frames @report) pool-worklet-total))
                                  (do (js/clearInterval @handle) (resolve true))

                                  (> (- (js/Date.now) started) 5000)
                                  (do (js/clearInterval @handle) (resolve false))))
                              10)]
                   (vreset! handle watch))))
        barrier (js/Promise.
                 (clojure.core/fn [resolve]
                   (let [polls (atom 0)
                         ;; Asked once before the interval, so a failure can
                         ;; always say how many requests went unanswered -- and so
                         ;; the scope is asked as soon as the node exists rather
                         ;; than a tick later.
                         ask (clojure.core/fn []
                               (swap! polls inc)
                               (.postMessage (.-port node) #js {:type "status"}))
                         poll (do (ask) (js/setInterval ask 10))
                         timer (js/setTimeout
                                (clojure.core/fn []
                                  (js/clearInterval poll)
                                  (resolve #js {:type "timeout"
                                                :lastStatus (when @last-message
                                                              (.-type @last-message))
                                                :lastQueued (when @last-message
                                                              (.-queuedEvents
                                                               ^js @last-message))
                                                ;; How many requests went
                                                ;; unanswered is the measurement a
                                                ;; failure here never had: the
                                                ;; context's own state says nothing,
                                                ;; because an offline context is
                                                ;; `suspended` until
                                                ;; `startRendering` -- and the scope
                                                ;; is supposed to answer before that.
                                                :polls @polls}))
                                scope-reply-deadline)]
                     (set! (.-onmessage (.-port node))
                           (clojure.core/fn [event]
                             (let [message (.-data event)]
                               (reset! last-message message)
                               (cond
                                 (= "report" (.-type message))
                                 (reset! report message)

                                 (= "error" (.-type message))
                                 (do (swap! failures conj
                                            (str (.-message message)
                                                 (when (.-data message)
                                                   (str " " (.-data message)))
                                                 (when (.-stack message)
                                                   (str " | " (.-stack message)))))
                                     (js/clearTimeout timer)
                                     (js/clearInterval poll)
                                     (resolve message))

                                 (and (= "ready" (.-type message))
                                      (= (count messages)
                                         (.-queuedEvents ^js message)))
                                 (do (js/clearTimeout timer)
                                     (js/clearInterval poll)
                                     (resolve message)))))))))]
    ;; A node that dies where no port message says why reports it here instead of
    ;; going quiet: an exception in `process` reaches the engine before our own
    ;; boundary can post, and a deactivated node renders silence forever.
    (set! (.-onprocessorerror node)
          (clojure.core/fn [_]
            (swap! failures conj "the scope raised processorerror")))
    (.connect node (.-destination context))
    ;; Lanes first: they are the runtime's own state rather than queued events, and
    ;; the barrier below only counts the events -- so what proves they arrived is
    ;; that the `status` which resolved it was answered after them, in order.
    (doseq [message (concat (or extra-messages []) messages)]
      (.postMessage (.-port node) message))
    (-> barrier
        (.then
         (clojure.core/fn [^js answer]
           (if (= "ready" (.-type answer))
             (-> (.startRendering context)
                 (.then
                  (clojure.core/fn [buffer]
                    (-> final
                        (.then
                         (clojure.core/fn [_]
                           {:rendered (mapv (clojure.core/fn [index]
                                              (real->vector
                                               (.getChannelData buffer index)))
                                            (range channel-count))
                            :failures @failures
                            :report @report
                            ;; What the runtime made of the artifact's controls: a
                            ;; name the description does not declare as a
                            ;; parameter is not addressable by an AudioParam, and
                            ;; the runtime says so rather than guessing a scope.
                            :parameters (js->clj (or (.-parameters answer) #js {}))
                            :unknown-parameters (js->clj
                                                 (or (.-unknownParameters answer)
                                                     #js []))
                            ;; The lane curves the runtime owns, by name: what a
                            ;; page can see of what it has been given.
                            :lanes (js->clj (or (.-lanes answer) #js []))
                            :dropped-lanes (or (.-droppedLanes answer) 0)
                            :queued-events (.-queuedEvents answer)}))))))
             {:failures (conj @failures
                              (str "the timeline was never queued: "
                                   (.-type answer)
                                   " ("
                                   (if (.-lastStatus answer)
                                     (str "the scope last answered "
                                          (.-lastStatus answer) " with "
                                          (.-lastQueued answer) " events queued")
                                     (str "the scope never answered any of the "
                                          (.-polls answer) " status polls"))
                                   "; " (count messages) " events were sent)"))}))))))

(defn- pool-worklet-arm
  "Render the scripted pool inside an AudioWorklet for `target`.

  Returns the rendered sample vectors and post-render diagnostics, and the
  interpreter's replay of the same events at three block partitions: the worklet's
  own 128-frame quantum, and two the Web Audio API cannot be asked for."
  [target]
  (let [query (str "?target=" (name target) "&precision=f32")]
    (-> (js/Promise.all
         #js [(fetch-edn (str "/omkamra/dsp/harness/testbed/synth-bundle" query))
              (if (= :js target)
                (response-text (str "/omkamra/dsp/harness/testbed/synth-source"
                                    "?precision=f32"))
                (js/Promise.resolve nil))])
        (.then
         (clojure.core/fn [[bundle kernel-source]]
           (let [abi (:abi bundle)
                 channels (or (get-in abi [:channels :count]) 1)
                 context (js/OfflineAudioContext. channels pool-worklet-total 44100)
                 kernel-id "__omkamra_pool_worklet_kernel"
                 config (pool-worklet-config target bundle kernel-id)
                 prepared (case target
                            :interpreter (js/Promise.resolve nil)
                            :js (browser-host/add-module-text!
                                 context
                                 (browser-host/kernel-registration-module
                                  {:kernel-id kernel-id
                                   :kernel-source kernel-source}))
                            :wasm (browser-host/assemble-wasm! (:wat bundle)))
                 ir (reader/read-string (:ir bundle))
                 oracle (clojure.core/fn [block-frames]
                          (pool-worklet-oracle (:runtime bundle) abi ir channels
                                               pool-worklet-events block-frames))]
             (-> (js/Promise.all
                  #js [prepared
                       (.addModule (.-audioWorklet context)
                                   "/omkamra/dsp/pool-worklet/main.js")])
                 (.then
                  (clojure.core/fn [[kernel-bytes _]]
                    (-> (pool-worklet-render! context {:config config
                                                       :channel-count channels
                                                       :kernel-bytes kernel-bytes
                                                       :target target})
                        (.then
                         (clojure.core/fn [{:keys [rendered failures report]}]
                           (let [expected (oracle 128)
                                 report-stats (when report
                                                (js->clj (.-stats ^js report)
                                                         :keywordize-keys true))]
                             {:target target
                              :diff (when rendered
                                      (worst-abs-diff rendered (:samples expected)))
                              :first-diff (when rendered
                                            (first (keep-indexed
                                                    (clojure.core/fn [index [a e]]
                                                      (when (> (js/Math.abs (- a e))
                                                               pool-worklet-tolerance)
                                                        [index a e]))
                                                    (map vector (first rendered)
                                                         (first (:samples expected))))))
                              :partition-32 (worst-abs-diff (:samples (oracle 32))
                                                            (:samples expected))
                              :partition-64 (worst-abs-diff (:samples (oracle 64))
                                                            (:samples expected))
                              :counters (mapv (clojure.core/fn [k]
                                                [k (get report-stats k)
                                                 (get (:stats expected) k)])
                                              (sort (keys (:stats expected))))
                              :voices (when report (.-voices ^js report))
                              :oracle-voices (:voices expected)
                              :frames (when report (.-frames report))
                              :failures (or failures [])})))))))))))))

;; --- 5b: mono sample-accurate dispatch and AudioWorklet parameters ---------

(def pool-event-timeline
  "Notes at frames no block boundary can be relied on to fall on.

  The fixture's capacity is 2 and it steals oldest, so the third note-on steals;
  the note-offs land inside a block (4096 is a boundary, 5003 is not). This is the
  timeline 5b's sample-accurate claim is about, and it is *mono*: a planar pool
  applies its events at the block boundary until 5c gives it per-channel scratch."
  [{:type :note-on :frame 0 :note 69 :velocity 1.0}
   {:type :note-on :frame 37 :note 72 :velocity 0.5}
   {:type :note-on :frame 1000 :note 76 :velocity 0.25}
   {:type :note-off :frame 4096 :note 69}
   {:type :note-off :frame 5003 :note 72}])

(def ^:private pool-event-parameter "delay")
(def ^:private pool-event-parameter-value 1.0)

(defn- pool-event-setup
  "What the page's AudioParam write means to the pool, done to the oracle.

  A parameter is pool-wide in the runtime, so the oracle applies the same value to
  every voice before the first block -- which is also the moment the runtime reads
  it."
  [capacity]
  (clojure.core/fn [pool]
    (dotimes [voice capacity]
      (pool/set-voice-parameter! pool voice pool-event-parameter
                                 pool-event-parameter-value))))

(defn- pool-event-install!
  "Load the pool runtime, then a per-artifact shim for it.

  The shim is the P14 one, used for the *pool* processor the runtime publishes: it
  subclasses it, supplies the artifact's `parameterDescriptors` -- which is what
  makes `node.parameters` exist at all -- and carries the generated JavaScript
  kernel into the scope. Order matters: the shim reads the global the runtime
  sets, so the runtime's module is added first."
  [context target {:keys [abi runtime]} kernel-id kernel-source]
  (let [source (browser-host/registration-module
                {:abi abi}
                {:base-name "__omkamraDspPoolProcessor"
                 :processor-name (str "omkamra-dsp-pool-" (name target))
                 :kernel-id kernel-id
                 :kernel-source kernel-source
                 ;; The description's declarations, so an untouched AudioParam
                 ;; starts where the voice's parameter starts rather than at
                 ;; zero -- and carries the range the description declared.
                 :parameter-defaults (into {}
                                           (map (clojure.core/fn [[name slot]]
                                                  [(clojure.core/name name) slot]))
                                           (:parameters runtime))})]
    (-> (.addModule (.-audioWorklet context) "/omkamra/dsp/pool-worklet/main.js")
        (.then (clojure.core/fn [_]
                 (browser-host/add-module-text! context source))))))

(defn- pool-event-arm
  "Render the mono timeline inside an AudioWorklet for `target`, and compare it
  with the interpreter's own replay at three partitions."
  [target]
  (let [query (str "?target=" (name target) "&precision=f32")]
    (-> (js/Promise.all
         #js [(fetch-edn (str "/omkamra/dsp/harness/testbed/pool-worklet-bundle"
                              query))
              (if (= :js target)
                (response-text "/omkamra/dsp/harness/testbed/pool-worklet-source")
                (js/Promise.resolve nil))])
        (.then
         (clojure.core/fn [[bundle kernel-source]]
           (let [abi (:abi bundle)
                 channels (or (get-in abi [:channels :count]) 1)
                 capacity (long (:capacity (:runtime bundle)))
                 context (js/OfflineAudioContext. channels pool-worklet-total 44100)
                 kernel-id "__omkamra_pool_event_kernel"
                 config (pool-worklet-config target bundle kernel-id)
                 ir (reader/read-string (:ir bundle))
                 oracle (clojure.core/fn [block-frames]
                          (pool-worklet-oracle (:runtime bundle) abi ir channels
                                               pool-event-timeline block-frames
                                               (pool-event-setup capacity)))
                 prepared (case target
                            :wasm (browser-host/assemble-wasm! (:wat bundle))
                            (js/Promise.resolve nil))]
             (-> (js/Promise.all
                  #js [prepared
                       (pool-event-install! context target bundle kernel-id
                                            kernel-source)])
                 (.then
                  (clojure.core/fn [[kernel-bytes _]]
                    (-> (pool-worklet-render!
                         context
                         {:config config
                          :channel-count channels
                          :kernel-bytes kernel-bytes
                          :target target
                          :processor-name (str "omkamra-dsp-pool-" (name target))
                          :events pool-event-timeline
                          :debug-segments true
                          :parameter {:name pool-event-parameter
                                      :value pool-event-parameter-value}})
                        (.then
                         (clojure.core/fn [{:keys [rendered failures report
                                                   parameters]}]
                           (let [expected (oracle 128)]
                             {:target target
                              :diff (when rendered
                                      (worst-abs-diff rendered (:samples expected)))
                              :first-diff (when rendered
                                            (first (keep-indexed
                                                    (clojure.core/fn [index [a e]]
                                                      (when (> (js/Math.abs (- a e))
                                                               pool-worklet-tolerance)
                                                        [index a e]))
                                                    (map vector (first rendered)
                                                         (first (:samples expected))))))
                              :partition-32 (worst-abs-diff (:samples (oracle 32))
                                                            (:samples expected))
                              :partition-64 (worst-abs-diff (:samples (oracle 64))
                                                            (:samples expected))
                              :counters (mapv (clojure.core/fn [k]
                                                [k (get (when report
                                                          (js->clj (.-stats ^js report)
                                                                   :keywordize-keys true))
                                                        k)
                                                 (get (:stats expected) k)])
                                              (sort (keys (:stats expected))))
                              :voices (when report (.-voices ^js report))
                              :oracle-voices (:voices expected)
                              :frames (when report (.-frames report))
                              :parameters parameters
                              :segments (when report
                                          (some->> (.-segments ^js report)
                                                   js->clj
                                                   (filter (clojure.core/fn [[frame _]]
                                                             (< frame 1200)))
                                                   vec))
                              :failures (or failures [])})))))))))))))

(defn- pool-event-test
  "H1's step 5b: sample-accurate mono note dispatch, verified by differential.

  The events land at frames that are not block boundaries, and the runtime splits
  its block at exactly those frames; the interpreter replays the same timeline
  with the same rule. The two extra partitions are the claim itself: the output
  does not depend on where the boundary falls. Only the compiled kernels run here
  -- the portable interpreter arm is `pool-worklet-test`'s -- because a parameter
  needs the per-artifact shim, which is the P14 installation path."
  []
  (-> (js/Promise.all
       #js [(-> (pool-event-arm :js)
                (.catch (clojure.core/fn [error]
                          {:target :js :error (str error)})))
            (-> (pool-event-arm :wasm)
                (.catch (clojure.core/fn [error]
                          {:target :wasm :error (str error)})))])
      (.then
       (clojure.core/fn [rows]
         (doseq [{:keys [target error diff first-diff partition-32 partition-64
                         counters voices oracle-voices frames failures
                         parameters segments]} rows]
           ;; An arm that *throws* (rather than reporting a failed check) must say
           ;; which arm and why: a rejected `Promise.all` loses both.
           (require! (nil? error)
                     (str "the " (name target) " mono pool worklet threw: " error))
           (require! (empty? failures)
                     (str "the " (name target) " mono pool worklet reported: "
                          (pr-str failures)
                          "; AudioParam controls: " (pr-str parameters)
                          "; segments [frame length] under 1200: "
                          (pr-str segments)))
           (require! (and diff (<= diff pool-worklet-tolerance))
                     (str "the " (name target) " mono pool worklet drifted from the"
                          " interpreter replay by " diff
                          " (the interpreter against itself: 32 frames -> "
                          partition-32 ", 64 frames -> " partition-64 ")"
                          "; first difference [frame actual expected]: "
                          (pr-str first-diff)
                          "; segments [frame length] under 1200: "
                          (pr-str segments)))
           (require! (<= partition-32 pool-worklet-tolerance)
                     (str "the " (name target) " timeline is not"
                          " partition-independent at 32 frames: " partition-32))
           (require! (<= partition-64 pool-worklet-tolerance)
                     (str "the " (name target) " timeline is not"
                          " partition-independent at 64 frames: " partition-64))
           (require! (every? (clojure.core/fn [[_ actual expected]]
                               (= actual expected))
                             counters)
                     (str "the " (name target) " mono pool worklet's counters"
                          " differ from the interpreter's: " (pr-str counters)))
           (require! (= voices oracle-voices)
                     (str "the " (name target) " mono pool worklet has " voices
                          " voices sounding where the interpreter has "
                          oracle-voices))
           (require! (= frames pool-worklet-total)
                     (str "the " (name target) " mono pool worklet rendered "
                          frames " frames, not " pool-worklet-total)))
         {:name "pool worklet events"
          :passed? true
          :detail (str "JavaScript and Wasm pools each rendered " (count pool-event-timeline)
                       " notes at frames no boundary falls on (under a per-artifact"
                       " shim, so AudioWorklet parameters exist and one is driven),"
                       " beat-identical to the interpreter's own split replay, with"
                       " counters and voice count agreeing and the same timeline"
                       " rendering identically at 32, 64, and 128 frames")}))))

;; --- 5c: planar sample-accurate dispatch, and a lane a split consumes -------

(def pool-split-timeline
  "Notes at frames no block boundary falls on, in a *planar* artifact.

  The fixture's capacity is 2 and it steals oldest, so the third note-on steals;
  the note-offs land inside a block (4096 is a boundary, 5003 is not). The
  artifact has two channels *and* a per-voice lane, so this timeline carries both
  of 5c's claims: events land where the messages say in every channel, and the
  lane's curve is consumed by the fragments of the block it was published for."
  [{:type :note-on :frame 0 :note 69 :velocity 1.0}
   {:type :note-on :frame 37 :note 72 :velocity 0.5}
   {:type :note-on :frame 1000 :note 76 :velocity 0.25}
   {:type :note-off :frame 4096 :note 69}
   {:type :note-off :frame 5003 :note 72}])

(def pool-split-block-frames
  "The partition the worklet renders with -- Web Audio's quantum, which is also the
  fixture's `:max-block-frames`."
  128)

(def ^:private pool-split-lane "amount")

(defn- pool-split-curve
  "The lane curve the check publishes, one value per frame of a block.

  It *varies* inside a block, which is the whole point: a fragment that restarts
  the curve instead of continuing it renders a different sample, so the check can
  tell a runtime that consumes a curve from one that ignores the fragment's
  offset. The values are the fixture's own units (its `amount` lane scales the
  gain as `1 + 2 * amount`)."
  [frames]
  (vec (map (clojure.core/fn [frame] (+ 1.0 (* 0.25 (mod frame 8))))
            (range frames))))

(defn- pool-split-lane-messages
  "One lane message per voice: the fixture's lane is per voice, and both voices
  sound, so both curves are part of what the mix follows."
  [voices curve]
  (mapv (clojure.core/fn [voice]
          (clj->js {:type "set-lane" :lane pool-split-lane :scope "voice"
                    :index voice :values curve}))
        (range voices)))

(defn- pool-split-lanes
  "The lane publication an oracle replays, either consuming the block's curve
  fragment by fragment or restarting it at each one.

  `:consume` is the rule the runtime implements. `:restart` is a runtime that
  ignores the fragment's offset -- the negative control, so the comparison cannot
  pass by matching two replays that both ignore the lane."
  [curve stride rule]
  (let [slice (clojure.core/fn [offset length]
                (let [start (if (= :restart rule) 0 offset)
                      values (subvec curve start (+ start length))
                      array (js/Float32Array. stride)]
                  (dotimes [index (count values)]
                    (aset array index (double (nth values index))))
                  array))]
    [{:lane pool-split-lane :voices [0 1] :values slice}]))

(defn- pool-split-render
  "Render the planar timeline in a fresh context, with `lane-messages` published
  for it or not.

  A fresh context per arm, because `startRendering` runs once: the lane is
  published once for the whole render, exactly as a page that sets a curve and
  leaves it would."
  [target bundle kernel-source kernel-bytes lane-messages]
  (let [abi (:abi bundle)
        channels (or (get-in abi [:channels :count]) 1)
        context (js/OfflineAudioContext. channels pool-worklet-total 44100)
        kernel-id "__omkamra_pool_split_kernel"
        config (pool-worklet-config target bundle kernel-id)]
    (-> (pool-event-install! context target bundle kernel-id kernel-source)
        (.then
         (clojure.core/fn [_]
           (pool-worklet-render!
            context
            {:config config
             :channel-count channels
             :kernel-bytes kernel-bytes
             :target target
             :processor-name (str "omkamra-dsp-pool-" (name target))
             :events pool-split-timeline
             :extra-messages lane-messages}))))))

(defn- pool-split-arm
  "Render the planar timeline inside an AudioWorklet for `target`, twice -- with
  no lane, and with one published for every voice -- and compare each render with
  the interpreter's own split replay.

  The lane-free arm is the planar half of 5b's claim, so it is checked at 32, 64
  and 128 frames: events land where the messages say whatever the boundary is.
  The lane arm is checked at the quantum alone, and could not be checked
  otherwise -- a lane curve is per *block*, so a different partition is a
  different curve, not a different rendering of the same one."
  [target]
  (let [query (str "?target=" (name target) "&precision=f32")]
    (-> (js/Promise.all
         #js [(fetch-edn (str "/omkamra/dsp/harness/testbed/pool-split-bundle"
                              query))
              (if (= :js target)
                (response-text "/omkamra/dsp/harness/testbed/pool-split-source")
                (js/Promise.resolve nil))])
        (.then
         (clojure.core/fn [[bundle kernel-source]]
           (let [abi (:abi bundle)
                 channels (or (get-in abi [:channels :count]) 1)
                 runtime (:runtime bundle)
                 capacity (long (or (:capacity runtime) 1))
                 stride (long (or (:lane-stride runtime) pool-split-block-frames))
                 ir (reader/read-string (:ir bundle))
                 curve (pool-split-curve pool-split-block-frames)
                 replay (clojure.core/fn [lanes block-frames]
                          (pool-worklet-oracle runtime abi ir channels
                                               pool-split-timeline block-frames
                                               nil lanes))
                 expected (replay nil pool-split-block-frames)
                 consuming (replay (pool-split-lanes curve stride :consume)
                                   pool-split-block-frames)
                 restarting (replay (pool-split-lanes curve stride :restart)
                                    pool-split-block-frames)
                 prepared (case target
                            :wasm (browser-host/assemble-wasm! (:wat bundle))
                            (js/Promise.resolve nil))]
             (-> prepared
                 (.then
                  (clojure.core/fn [kernel-bytes]
                    (-> (pool-split-render target bundle kernel-source
                                           kernel-bytes nil)
                        (.then
                         (clojure.core/fn [plain]
                           (-> (pool-split-render
                                target bundle kernel-source kernel-bytes
                                (pool-split-lane-messages capacity curve))
                               (.then
                                (clojure.core/fn [laned]
                                  (let [counters
                                        (clojure.core/fn [rendered expected-stats]
                                          (mapv (clojure.core/fn [k]
                                                  [k
                                                   (get (when (:report rendered)
                                                          (js->clj (.-stats
                                                                    ^js (:report rendered))
                                                                   :keywordize-keys
                                                                   true))
                                                        k)
                                                   (get expected-stats k)])
                                                (sort (keys expected-stats))))]
                                    {:target target
                                     :plain {:diff (worst-abs-diff (:rendered plain)
                                                                   (:samples expected))
                                             :partition-32
                                             (worst-abs-diff
                                              (:samples (replay nil 32))
                                              (:samples expected))
                                             :partition-64
                                             (worst-abs-diff
                                              (:samples (replay nil 64))
                                              (:samples expected))
                                             :counters (counters plain (:stats expected))
                                             :voices (when (:report plain)
                                                       (.-voices ^js (:report plain)))
                                             :oracle-voices (:voices expected)
                                             :frames (when (:report plain)
                                                       (.-frames (:report plain)))
                                             :failures (or (:failures plain) [])}
                                     :laned
                                     {:diff (worst-abs-diff (:rendered laned)
                                                            (:samples consuming))
                                      :restart-diff (worst-abs-diff
                                                     (:rendered laned)
                                                     (:samples restarting))
                                      :consume-vs-restart
                                      (worst-abs-diff (:samples consuming)
                                                      (:samples restarting))
                                      :counters (counters laned (:stats consuming))
                                      :voices (when (:report laned)
                                                (.-voices ^js (:report laned)))
                                      :oracle-voices (:voices consuming)
                                      :frames (when (:report laned)
                                                (.-frames (:report laned)))
                                      :lanes (or (:lanes laned) [])
                                      :dropped-lanes (or (:dropped-lanes laned) 0)
                                      :failures (or (:failures laned) [])}}))))))))))))))))

(defn- pool-split-test
  "H1's step 5c: a *planar* block split at the events' exact frames, and a lane
  curve the fragments of a block consume.

  Two arms, because they can claim different things. Without a lane curve, the
  planar claim is 5b's mono claim in two channels: the events land where the
  messages say, and the rendered output does not depend on where the block
  boundary falls -- so the interpreter replays the same timeline at 32, 64 and
  128 frames. With a lane published once for the whole render, the claim is that
  a fragment reads the curve *where the previous fragment stopped*: the
  differential is the interpreter's replay of that same rule, and a replay that
  restarts the curve at every fragment must differ, or the check would pass on a
  runtime that had ignored the lane entirely."
  []
  (-> (js/Promise.all
       #js [(-> (pool-split-arm :js)
                (.catch (clojure.core/fn [error]
                          {:target :js
                           :error (str error " | " (.-stack error))})))
            (-> (pool-split-arm :wasm)
                (.catch (clojure.core/fn [error]
                          {:target :wasm
                           :error (str error " | " (.-stack error))})))])
      (.then
       (clojure.core/fn [rows]
         (doseq [{:keys [target error plain laned]} rows]
           ;; An arm that *throws* (rather than reporting a failed check) must say
           ;; which arm and why: a rejected `Promise.all` loses both.
           (require! (nil? error)
                     (str "the " (name target) " planar pool worklet threw: "
                          error))
           ;; The lane-free arm: two channels, events at exact frames, and a
           ;; result that does not depend on the partition.
           (require! (empty? (:failures plain))
                     (str "the " (name target) " lane-free planar pool worklet"
                          " reported: " (pr-str (:failures plain))))
           (require! (and (:diff plain) (<= (:diff plain) pool-worklet-tolerance))
                     (str "the " (name target) " lane-free planar pool worklet"
                          " drifted from the interpreter replay by " (:diff plain)
                          " (the interpreter against itself: 32 frames -> "
                          (:partition-32 plain) ", 64 frames -> "
                          (:partition-64 plain) ")"))
           (require! (<= (:partition-32 plain) pool-worklet-tolerance)
                     (str "the " (name target) " planar timeline is not"
                          " partition-independent at 32 frames: "
                          (:partition-32 plain)))
           (require! (<= (:partition-64 plain) pool-worklet-tolerance)
                     (str "the " (name target) " planar timeline is not"
                          " partition-independent at 64 frames: "
                          (:partition-64 plain)))
           (require! (every? (clojure.core/fn [[_ actual expected]]
                               (= actual expected))
                             (:counters plain))
                     (str "the " (name target) " lane-free planar pool worklet's"
                          " counters differ from the interpreter's: "
                          (pr-str (:counters plain))))
           (require! (= (:voices plain) (:oracle-voices plain))
                     (str "the " (name target) " lane-free planar pool worklet has"
                          " " (:voices plain) " voices sounding where the"
                          " interpreter has " (:oracle-voices plain)))
           (require! (= (:frames plain) pool-worklet-total)
                     (str "the " (name target) " lane-free planar pool worklet"
                          " rendered " (:frames plain) " frames, not "
                          pool-worklet-total))
           ;; The lane arm: the curve is *consumed*, so the fragments of a split
           ;; block continue it.
           (require! (empty? (:failures laned))
                     (str "the " (name target) " lane-driven planar pool worklet"
                          " reported: " (pr-str (:failures laned))))
           (require! (and (:diff laned) (<= (:diff laned) pool-worklet-tolerance))
                     (str "the " (name target) " lane-driven planar pool worklet"
                          " drifted from the interpreter's consuming replay by "
                          (:diff laned) "; a replay that restarts the curve at"
                          " every fragment is " (:restart-diff laned) " away, and"
                          " the two replays differ from each other by "
                          (:consume-vs-restart laned)))
           (require! (> (:restart-diff laned) pool-worklet-tolerance)
                     (str "the " (name target) " lane-driven planar pool worklet"
                          " matches a replay that *restarts* the lane curve at"
                          " every fragment (" (:restart-diff laned) "), so this"
                          " check cannot tell whether the curve was consumed"))
           (require! (= 2 (count (:lanes laned)))
                     (str "the " (name target) " planar pool worklet owns "
                          (pr-str (:lanes laned)) " lane curves, not one per"
                          " voice; " (:dropped-lanes laned) " were dropped"))
           (require! (= (:frames laned) pool-worklet-total)
                     (str "the " (name target) " lane-driven planar pool worklet"
                          " rendered " (:frames laned) " frames, not "
                          pool-worklet-total))
           (require! (every? (clojure.core/fn [[_ actual expected]]
                               (= actual expected))
                             (:counters laned))
                     (str "the " (name target) " lane-driven planar pool worklet's"
                          " counters differ from the interpreter's: "
                          (pr-str (:counters laned)))))
         {:name "pool worklet planar split"
          :passed? true
          :detail (str "JavaScript and Wasm pools each rendered "
                       (count pool-split-timeline) " notes in two channels at"
                       " frames no boundary falls on, beat-identical to the"
                       " interpreter's split replay and partition-independent at"
                       " 32, 64 and 128 frames; with a per-voice lane published"
                       " for the whole render, the fragments of each split block"
                       " consumed the curve where the previous one stopped --"
                       " matching the consuming replay and differing from one that"
                       " restarts it")}))))

(defn- pool-worklet-test
  "H1's pool worklet: one event timeline, inside the scope.

  The differential is the interpreter's own replay of the same messages with the
  same event rule, and the two extra partitions say the rule is what it claims:
  the rendered output does not depend on where the block boundary falls.

  An engine-level fault is captured too: a `process` that throws where no port
  message can explain it still raises `processorerror` on the node."
  []
  (-> (js/Promise.all #js [(pool-worklet-arm :interpreter)
                           (pool-worklet-arm :js)
                           (pool-worklet-arm :wasm)])
      (.then
       (clojure.core/fn [rows]
         (doseq [{:keys [target diff first-diff partition-32 partition-64
                         counters voices oracle-voices frames failures]} rows]
           (require! (empty? failures)
                     (str "the " (name target) " pool worklet reported: "
                          (pr-str failures)))
           (require! (and diff (<= diff pool-worklet-tolerance))
                     (str "the " (name target) " pool worklet drifted from the"
                          " interpreter replay by " diff
                          " (the interpreter against itself: 32 frames -> "
                          partition-32 ", 64 frames -> " partition-64 ")"
                          "; first difference [frame actual expected]: "
                          (pr-str first-diff)))
           ;; The pool declares `:max-block-frames 128`, which is also Web
           ;; Audio's quantum, so 32 and 64 are the partitions below it that can
           ;; be asked for -- and being *below* the quantum is the interesting
           ;; direction: the events land where the messages say regardless.
           (require! (<= partition-32 pool-worklet-tolerance)
                     (str "the " (name target) " timeline is not"
                          " partition-independent at 32 frames: " partition-32))
           (require! (<= partition-64 pool-worklet-tolerance)
                     (str "the " (name target) " timeline is not"
                          " partition-independent at 64 frames: " partition-64))
           (require! (every? (clojure.core/fn [[_ actual expected]]
                               (= actual expected))
                             counters)
                     (str "the " (name target) " pool worklet's counters differ"
                          " from the interpreter's: " (pr-str counters)))
           (require! (= voices oracle-voices)
                     (str "the " (name target) " pool worklet has " voices
                          " voices sounding where the interpreter has "
                          oracle-voices))
           (require! (= frames pool-worklet-total)
                     (str "the " (name target) " pool worklet rendered " frames
                          " frames, not " pool-worklet-total)))
         {:name "pool worklet"
          :passed? true
          :detail (str "interpreter, JavaScript, and Wasm pools each rendered "
                       (count pool-worklet-events)
                       " framed messages inside an AudioWorklet ES module; largest"
                       " sample difference from the interpreter's own replay "
                       (reduce clojure.core/max (map :diff rows))
                       ", counters and voice count agree, and the same timeline"
                       " renders identically at 32, 64, and 128 frames")}))))

;; --- C6: the pool worklet's region delivery --------------------------------
;;
;; `pool worklet` and `pool worklet planar split` prove notes and one lane. This
;; carries the rest of the region delivery the plan's acceptance list names: a
;; curve in every scope the pool writes (per-voice, shared, and per-channel) and
;; a shared *control*, published once for the whole render, on a voice that also
;; publishes its own `:activity` -- so a released voice is freed from its own
;; slot's readback. The differential is the interpreter replaying the same
;; messages with the same scope dispatch.

(defn- pool-region-curve
  "A lane curve that varies inside a block, scaled so two lanes cannot be
  confused. `scale` is the curve's magnitude in the voice's own units."
  [scale]
  (vec (map (clojure.core/fn [frame]
              (* scale (+ 1.0 (* 0.25 (mod frame 8)))))
            (range pool-split-block-frames))))

(defn- pool-region-fragment
  "The `:values` function `pool-worklet-oracle` calls for a fragment starting at
  `offset`: the slice of `curve` that starts there, as a real array the pool reads
  frame by frame. This is the `consume` rule a split needs, and the rule the
  runtime implements."
  [curve stride]
  (clojure.core/fn [offset length]
    (let [array (js/Float32Array. stride)]
      (dotimes [index length]
        (aset array index (double (nth curve (+ offset index)))))
      array)))

(def ^:private pool-region-shared-value 0.004)

(defn- pool-region-lane-messages
  "The lane and shared-control messages the region check publishes once, for the
  whole render: a per-voice curve for each voice, a shared curve, a per-channel
  curve, and the shared scalar."
  [capacity]
  (let [voice-curve (js/Float32Array. (clj->js (pool-region-curve 0.001)))
        shared-curve (js/Float32Array. (clj->js (pool-region-curve 0.002)))
        bend-curve (js/Float32Array. (clj->js (pool-region-curve 1.0)))]
    (vec
     (concat
      (map (clojure.core/fn [voice]
             (clj->js {:type "set-lane" :lane "voice-amount"
                       :scope "voice" :index voice :values voice-curve}))
           (range capacity))
      [(clj->js {:type "set-lane" :lane "shared-amount"
                 :values shared-curve})
       (clj->js {:type "set-lane" :lane "bend"
                 :scope "channel" :channel 0 :values bend-curve})
       (clj->js {:type "set-parameter" :name "shared"
                 :value pool-region-shared-value})]))))

(defn- pool-region-lanes
  "The oracle's replay of the published curves, one entry per lane scope."
  [capacity stride]
  (into
   (vec (map (clojure.core/fn [voice]
               {:lane "voice-amount" :scope :per-voice :voices [voice]
                :values (pool-region-fragment (pool-region-curve 0.001) stride)})
             (range capacity)))
   [{:lane "shared-amount" :scope :shared
     :values (pool-region-fragment (pool-region-curve 0.002) stride)}
    {:lane "bend" :scope :channel :channel 0
     :values (pool-region-fragment (pool-region-curve 1.0) stride)}]))

(defn- pool-region-arm
  "Render the region fixture inside a pool worklet for `target` and compare it
  with the interpreter's replay of the same messages."
  [target]
  (let [query (str "?target=" (name target) "&precision=f32")]
    (-> (js/Promise.all
         #js [(fetch-edn (str "/omkamra/dsp/harness/testbed/pool-controls-bundle"
                              query))
              (if (= :js target)
                (response-text "/omkamra/dsp/harness/testbed/pool-controls-source")
                (js/Promise.resolve nil))])
        (.then
         (clojure.core/fn [[bundle kernel-source]]
           (let [abi (:abi bundle)
                 channels (or (get-in abi [:channels :count]) 1)
                 capacity (long (or (:capacity (:runtime bundle)) 1))
                 stride (long (or (:lane-stride (:runtime bundle))
                                  pool-split-block-frames))
                 context (js/OfflineAudioContext. channels pool-worklet-total 44100)
                 kernel-id "__omkamra_pool_region_kernel"
                 config (pool-worklet-config target bundle kernel-id)
                 ir (reader/read-string (:ir bundle))
                 oracle (clojure.core/fn []
                          (pool-worklet-oracle
                           (:runtime bundle) abi ir channels
                           pool-split-timeline pool-split-block-frames
                           (clojure.core/fn [voice-pool]
                             (pool/set-shared-parameter! voice-pool "shared"
                                                         pool-region-shared-value))
                           (pool-region-lanes capacity stride)))
                 prepared (case target
                            :interpreter (js/Promise.resolve nil)
                            :js (browser-host/add-module-text!
                                 context
                                 (browser-host/kernel-registration-module
                                  {:kernel-id kernel-id
                                   :kernel-source kernel-source}))
                            :wasm (browser-host/assemble-wasm! (:wat bundle)))]
             (-> (js/Promise.all
                  #js [prepared
                       (.addModule (.-audioWorklet context)
                                   "/omkamra/dsp/pool-worklet/main.js")])
                 (.then
                  (clojure.core/fn [[kernel-bytes _]]
                    (-> (pool-worklet-render!
                         context
                         {:config config
                          :channel-count channels
                          :kernel-bytes kernel-bytes
                          :target target
                          :events pool-split-timeline
                          :extra-messages (pool-region-lane-messages capacity)})
                        (.then
                         (clojure.core/fn [{:keys [rendered failures report
                                                   lanes dropped-lanes]}]
                           (let [expected (oracle)
                                 report-stats (when report
                                                (js->clj (.-stats ^js report)
                                                         :keywordize-keys true))]
                             {:target target
                              :diff (when rendered
                                      (worst-abs-diff rendered (:samples expected)))
                              :counters (mapv (clojure.core/fn [k]
                                                [k (get report-stats k)
                                                 (get (:stats expected) k)])
                                              (sort (keys (:stats expected))))
                              :voices (when report (.-voices ^js report))
                              :oracle-voices (:voices expected)
                              :frames (when report (.-frames report))
                              :lanes (vec (sort lanes))
                              :dropped-lanes dropped-lanes
                              :failures (or failures [])})))))))))))))

(defn- pool-region-test
  "H1's region delivery: every scope a pool runtime writes, in one render.

  The fixture declares a per-voice lane, a shared lane, a per-channel lane, and a
  shared control; the check publishes a curve in each scope once, renders a
  timeline that steals and releases, and holds the result against the
  interpreter's replay of the same messages. `:activity` is published by the
  voice, so the final voice count is a tail-aware freeing the differential
  checks."
  []
  (-> (js/Promise.all
       #js [(-> (pool-region-arm :js)
                (.catch (clojure.core/fn [error]
                          {:target :js
                           :error (str error " | " (.-stack error))})))
            (-> (pool-region-arm :wasm)
                (.catch (clojure.core/fn [error]
                          {:target :wasm
                           :error (str error " | " (.-stack error))})))])
      (.then
       (clojure.core/fn [rows]
         (doseq [{:keys [target error diff counters voices oracle-voices frames
                         lanes dropped-lanes failures]} rows]
           (require! (nil? error)
                     (str "the " (name target) " region pool worklet threw: "
                          error))
           (require! (empty? failures)
                     (str "the " (name target) " region pool worklet reported: "
                          (pr-str failures)))
           (require! (and diff (<= diff pool-worklet-tolerance))
                     (str "the " (name target) " region pool worklet drifted from"
                          " the interpreter replay by " diff
                          " (counters " (pr-str counters) ")"))
           (require! (= ["bend" "shared-amount" "voice-amount" "voice-amount"]
                        lanes)
                     (str "the " (name target) " region pool worklet owns "
                          (pr-str lanes) " lane curves, not one per scope; "
                          dropped-lanes " were dropped"))
           (require! (= voices oracle-voices)
                     (str "the " (name target) " region pool worklet has " voices
                          " voices sounding where the interpreter has "
                          oracle-voices))
           (require! (= frames pool-worklet-total)
                     (str "the " (name target) " region pool worklet rendered "
                          frames " frames, not " pool-worklet-total)))
         {:name "pool worklet regions"
          :passed? true
          :detail (str "JavaScript and Wasm pools each rendered a timeline"
                       " through a voice reading a per-voice lane, a shared"
                       " lane, a per-channel lane, and a shared control --"
                       " beat-identical to the interpreter's replay, with the"
                       " voice freed from its own :activity and the runtime"
                       " owning one curve per scope")}))))

;; --- Follow-up 2.2: one lane past the runtime's budget ---------------------

(def ^:private pool-lane-budget-capacity 16)

(defn- pool-lane-budget-messages
  "`count` distinct per-voice lane messages; one more than the runtime's budget
  is one message too many."
  [count]
  (let [curve (js/Float32Array. (clj->js (pool-region-curve 0.001)))]
    (vec (map (clojure.core/fn [voice]
                (clj->js {:type "set-lane" :lane "voice-amount"
                          :scope "voice" :index voice :values curve}))
              (range count)))))

(defn- pool-lane-budget-arm
  "Publish one lane more than the runtime consumes and report the status.

  The extra lane is posted before the (empty) event barrier, and the status that
  resolves that barrier is answered after it -- in port order -- so
  `droppedLanes` is the runtime's answer to the overrun."
  [target]
  (let [query (str "?target=" (name target) "&precision=f32")]
    (-> (js/Promise.all
         #js [(fetch-edn (str "/omkamra/dsp/harness/testbed/pool-controls-bundle"
                              query))
              (if (= :js target)
                (response-text "/omkamra/dsp/harness/testbed/pool-controls-source")
                (js/Promise.resolve nil))])
        (.then
         (clojure.core/fn [[bundle kernel-source]]
           (let [abi (:abi bundle)
                 channels (or (get-in abi [:channels :count]) 1)
                 context (js/OfflineAudioContext. channels pool-worklet-total 44100)
                 kernel-id "__omkamra_pool_lane_budget_kernel"
                 config (pool-worklet-config target bundle kernel-id)
                 prepared (case target
                            :js (browser-host/add-module-text!
                                 context
                                 (browser-host/kernel-registration-module
                                  {:kernel-id kernel-id
                                   :kernel-source kernel-source}))
                            :wasm (browser-host/assemble-wasm! (:wat bundle)))]
             (-> (js/Promise.all
                  #js [prepared
                       (.addModule (.-audioWorklet context)
                                   "/omkamra/dsp/pool-worklet/main.js")])
                 (.then
                  (clojure.core/fn [[kernel-bytes _]]
                    (-> (pool-worklet-render!
                         context
                         {:config config
                          :channel-count channels
                          :kernel-bytes kernel-bytes
                          :target target
                          ;; Non-empty: an empty timeline makes the event
                          ;; barrier resolve on the *first* status, before the
                          ;; lanes have been processed.
                          :events pool-split-timeline
                          :extra-messages
                          (pool-lane-budget-messages
                           (inc pool-lane-budget-capacity))})
                        (.then
                         (clojure.core/fn [{:keys [failures lanes dropped-lanes]}]
                           {:target target
                            :failures (or failures [])
                            :lanes (vec (sort lanes))
                            :dropped-lanes dropped-lanes}))))))))))))

(defn- pool-lane-budget-test
  "Follow-up 2.2: publishing past the runtime's lane budget is a *counted* drop,
  not a message posted on the audio thread."
  []
  (-> (js/Promise.all
       #js [(-> (pool-lane-budget-arm :js)
                (.catch (clojure.core/fn [error]
                          {:target :js
                           :error (str error " | " (.-stack error))})))
            (-> (pool-lane-budget-arm :wasm)
                (.catch (clojure.core/fn [error]
                          {:target :wasm
                           :error (str error " | " (.-stack error))})))])
      (.then
       (clojure.core/fn [rows]
         (doseq [{:keys [target error failures lanes dropped-lanes]} rows]
           (require! (nil? error)
                     (str "the " (name target) " lane-budget pool worklet threw: "
                          error))
           (require! (empty? failures)
                     (str "the " (name target) " pool worklet posted "
                          (pr-str failures) " when one lane was published past"
                          " its budget; the drop must be counted in `status`,"
                          " not posted on the audio thread"))
           (require! (= pool-lane-budget-capacity (count lanes))
                     (str "the " (name target) " pool worklet owns "
                          (count lanes) " lane curves, not "
                          pool-lane-budget-capacity))
           (require! (= 1 dropped-lanes)
                     (str "the " (name target) " pool worklet dropped "
                          dropped-lanes " lanes, not 1")))
         {:name "pool worklet lane budget"
          :passed? true
          :detail (str "JavaScript and Wasm pools each owned "
                       pool-lane-budget-capacity " lane curves and counted the"
                       " next one as dropped, with no message posted on the"
                       " audio thread")}))))

;; --- C6: the pool worklet's lifecycle messages -----------------------------
;;
;; An offline render's message loop stops with the render, so `voice-snapshot`,
;; `stats`, `reset`, and `destroy` cannot be asked for *after* it. They are asked
;; for at a suspend frame instead: `OfflineAudioContext.suspend` stops the render
;; at an exact frame while the scope still answers, which makes sending a message
;; at that frame deterministic. The check then proves `reset` emptied the pool and
;; that the remaining frames are silence, and that `destroy` was acknowledged.

(def ^:private pool-lifecycle-total 2048)
(def ^:private pool-lifecycle-frame 1280)
(def ^:private pool-lifecycle-survival-frame 1536)

(defn- pool-lifecycle-render!
  "Render a pool worklet, run each `:suspends` action at its frame, and return the
  rendered channels, the actions' results, and any failures.

  Each entry of `:suspends` is `{:frame f :action fn}`; `action` is called with
  the node and an `await` function -- `(await pred label)` resolves with the next
  port message matching `pred`, or rejects after the scope deadline -- so it can
  post a message and wait for the reply before resuming. Every suspension is
  scheduled before rendering starts, so one render can be asked several questions."
  [context {:keys [config channel-count kernel-bytes target processor-name
                   events suspends]
            :or {processor-name "omkamra-dsp-pool"}}]
  (let [processor-options (clj->js (cond-> {:config config}
                                     (= :wasm target)
                                     (assoc :kernelBytes kernel-bytes)))
        node (js/AudioWorkletNode.
              context processor-name
              #js {:numberOfInputs 0
                   :numberOfOutputs 1
                   :channelCount channel-count
                   :channelCountMode "explicit"
                   :outputChannelCount #js [channel-count]
                   :processorOptions processor-options})
        failures (atom [])
        outcome (atom {})
        waiters (atom [])
        deliver (clojure.core/fn [message]
                  (let [matching (filter (clojure.core/fn [{:keys [pred]}]
                                           (pred message))
                                         @waiters)]
                    (swap! waiters
                           (clojure.core/fn [ws]
                             (remove (clojure.core/fn [{:keys [pred]}]
                                       (pred message))
                                     ws)))
                    (doseq [{:keys [resolve]} matching] (resolve message))))
        await (clojure.core/fn [pred label]
                (js/Promise.
                 (clojure.core/fn [resolve reject]
                   (let [timer (js/setTimeout
                                (clojure.core/fn []
                                  (reject (js/Error.
                                           (str label " did not arrive within "
                                                scope-reply-deadline " ms"))))
                                scope-reply-deadline)]
                     (swap! waiters conj
                            {:pred pred
                             :resolve (clojure.core/fn [message]
                                        (js/clearTimeout timer)
                                        (resolve message))})))))
        queued (pool-worklet-messages events)]
    (set! (.-onmessage (.-port node))
          (clojure.core/fn [event] (deliver (.-data event))))
    (set! (.-onprocessorerror node)
          (clojure.core/fn [_]
            (swap! failures conj "the scope raised processorerror")))
    (.connect node (.-destination context))
    (doseq [message queued] (.postMessage (.-port node) message))
    ;; Ask for the *actual* queue depth rather than guessing a delay: port
    ;; messages are ordered, so a `status` posted after the timeline is answered
    ;; only once the timeline has been enqueued.
    (.postMessage (.-port node) #js {:type "status"})
    (-> (await (clojure.core/fn [message]
                 (and (= "ready" (.-type message))
                      (= (count queued) (.-queuedEvents ^js message))))
               "the timeline")
        (.then
         (clojure.core/fn [_]
           (let [started (.startRendering context)]
             ;; Schedule every suspension before the render starts: each action
             ;; posts its questions, waits for the replies, then resumes.
             (doseq [{:keys [frame action]} suspends]
               (-> (.suspend context (/ frame (.-sampleRate context)))
                   (.then
                    (clojure.core/fn [_]
                      (-> (action node await)
                          (.then
                           (clojure.core/fn [result]
                             (swap! outcome merge result)
                             (.resume context)))
                          (.catch
                           (clojure.core/fn [error]
                             (swap! failures conj (str "lifecycle action: " error))
                             (.resume context))))))))
             (-> started
                 (.then
                  (clojure.core/fn [buffer]
                    {:rendered (mapv (clojure.core/fn [index]
                                       (real->vector
                                        (.getChannelData buffer index)))
                                     (range channel-count))
                     :failures @failures
                     :outcome @outcome})))))))))

(defn- pool-lifecycle-action
  "What the lifecycle check asks the scope at the suspend frame: the voices
  sounding, the counters, `reset`, the voices after it, and `destroy`."
  [node await]
  (-> (do (.postMessage (.-port node) #js {:type "voice-snapshot"})
          (await (clojure.core/fn [message]
                   (= "voice-snapshot" (.-type message)))
                 "voice-snapshot"))
      (.then
       (clojure.core/fn [snapshot]
         (-> (do (.postMessage (.-port node) #js {:type "stats"})
                 (await (clojure.core/fn [message] (= "stats" (.-type message)))
                        "stats"))
             (.then
              (clojure.core/fn [stats]
                (-> (do (.postMessage (.-port node) #js {:type "reset"})
                        (await (clojure.core/fn [message] (= "reset" (.-type message)))
                               "reset acknowledgement"))
                    (.then
                     (clojure.core/fn [_]
                       (-> (do (.postMessage (.-port node)
                                             #js {:type "voice-snapshot"})
                               (await (clojure.core/fn [message]
                                        (= "voice-snapshot" (.-type message)))
                                      "voice-snapshot after reset"))
                           (.then
                            (clojure.core/fn [after]
                              (-> (do (.postMessage (.-port node)
                                                    #js {:type "destroy"})
                                      (await (clojure.core/fn [message]
                                               (= "destroyed" (.-type message)))
                                             "destroy acknowledgement"))
                                  (.then
                                   (clojure.core/fn [_]
                                     {:snapshot-before
                                      (reader/read-string (.-edn ^js snapshot))
                                      :snapshot-after
                                      (reader/read-string (.-edn ^js after))
                                      :stats (reader/read-string (.-edn ^js stats))
                                      :reset? true
                                      :destroy? true}))))))))))))))))

(defn- pool-lifecycle-survival-action
  "After a `destroy`, exercise the messages that would reach the cleared pool and
  ask the scope a `status`.

  A node that kept serving a destroyed pool would answer `ready`; one whose
  handler threw on the nil pool answers `error` (or, worse, goes silent). A node
  that ended cleanly answers `destroyed`, and the `set-parameter`/`report`/`reset`
  messages before the status -- each of which would dereference the pool -- must
  not make it throw (follow-up 2.1). This is what makes the destroy guard
  observable when silence alone cannot."
  [node await]
  (doseq [message [#js {:type "set-parameter" :name "amount" :value 1.0}
                   #js {:type "report"}
                   #js {:type "reset"}]]
    (.postMessage (.-port node) message))
  (.postMessage (.-port node) #js {:type "status"})
  (-> (await (clojure.core/fn [message]
               (#{"destroyed" "ready" "pending" "error"} (.-type message)))
             "the status reply after destroy")
      (.then (clojure.core/fn [message]
               {:alive (.-type message)}))))

(defn- pool-lifecycle-arm
  "Render the pool worklet for `target`, run the lifecycle action at the suspend
  frame and the survival action after it, and report."
  [target]
  (let [query (str "?target=" (name target) "&precision=f32")]
    (-> (js/Promise.all
         #js [(fetch-edn (str "/omkamra/dsp/harness/testbed/pool-worklet-bundle"
                              query))
              (if (= :js target)
                (response-text "/omkamra/dsp/harness/testbed/pool-worklet-source")
                (js/Promise.resolve nil))])
        (.then
         (clojure.core/fn [[bundle kernel-source]]
           (let [abi (:abi bundle)
                 channels (or (get-in abi [:channels :count]) 1)
                 context (js/OfflineAudioContext. channels pool-lifecycle-total 44100)
                 kernel-id "__omkamra_pool_lifecycle_kernel"
                 config (pool-worklet-config target bundle kernel-id)
                 events [{:type :note-on :frame 0 :note 69 :velocity 1.0}
                         {:type :note-on :frame 0 :note 72 :velocity 1.0}]
                 prepared (case target
                            :wasm (browser-host/assemble-wasm! (:wat bundle))
                            :js (browser-host/add-module-text!
                                 context
                                 (browser-host/kernel-registration-module
                                  {:kernel-id kernel-id
                                   :kernel-source kernel-source})))]
             (-> (js/Promise.all
                  #js [prepared
                       (.addModule (.-audioWorklet context)
                                   "/omkamra/dsp/pool-worklet/main.js")])
                 (.then
                  (clojure.core/fn [[kernel-bytes _]]
                    (-> (pool-lifecycle-render!
                         context
                         {:config config
                          :channel-count channels
                          :kernel-bytes kernel-bytes
                          :target target
                          :events events
                          :suspends [{:frame pool-lifecycle-frame
                                      :action pool-lifecycle-action}
                                     {:frame pool-lifecycle-survival-frame
                                      :action pool-lifecycle-survival-action}]})
                        (.then
                         (clojure.core/fn [{:keys [rendered failures outcome]}]
                           (let [channel0 (first rendered)
                                 silent? (clojure.core/fn [from to]
                                           (every? (clojure.core/fn [index]
                                                     (zero? (nth channel0 index)))
                                                   (range from to)))]
                             {:target target
                              :failures failures
                              :outcome outcome
                              :before-silent? (silent? 0 pool-lifecycle-frame)
                              :after-silent? (silent? pool-lifecycle-frame
                                                      pool-lifecycle-total)
                              :frames (count channel0)})))))))))))))

(defn- pool-lifecycle-test
  "H1's lifecycle messages: `stats`, `voice-snapshot`, `reset`, and `destroy`,
  asked at an exact frame because an offline render's message loop stops with the
  render."
  []
  (-> (js/Promise.all
       #js [(-> (pool-lifecycle-arm :js)
                (.catch (clojure.core/fn [error]
                          {:target :js
                           :error (str error " | " (.-stack error))})))
            (-> (pool-lifecycle-arm :wasm)
                (.catch (clojure.core/fn [error]
                          {:target :wasm
                           :error (str error " | " (.-stack error))})))])
      (.then
       (clojure.core/fn [rows]
         (doseq [{:keys [target error failures outcome before-silent?
                         after-silent? frames]} rows]
           (require! (nil? error)
                     (str "the " (name target) " lifecycle pool worklet threw: "
                          error))
           (require! (empty? failures)
                     (str "the " (name target) " lifecycle pool worklet reported: "
                          (pr-str failures)))
           (require! (= 2 (count (:snapshot-before outcome)))
                     (str "the " (name target) " lifecycle pool worklet had "
                          (count (:snapshot-before outcome))
                          " voices sounding before reset, not 2: "
                          (pr-str (:snapshot-before outcome))))
           (require! (empty? (:snapshot-after outcome))
                     (str "the " (name target) " lifecycle pool worklet still had "
                          (pr-str (:snapshot-after outcome))
                          " voices after reset"))
           (require! (and (false? before-silent?) (true? after-silent?))
                     (str "the " (name target) " lifecycle pool worklet rendered"
                          " silence before the reset (before-silent "
                          before-silent? ") or sound after it (after-silent "
                          after-silent? ")"))
           (require! (= "destroyed" (:alive outcome))
                     (str "the " (name target) " lifecycle pool worklet did not"
                          " answer a status with \"destroyed\" after destroy: "
                          (pr-str (:alive outcome))
                          " -- a crash on the cleared pool leaves the node in"
                          " error, and an unguarded pool call leaves it crashed"))
           (require! (= frames pool-lifecycle-total)
                     (str "the " (name target) " lifecycle pool worklet rendered "
                          frames " frames, not " pool-lifecycle-total)))
         {:name "pool worklet lifecycle"
          :passed? true
          :detail (str "JavaScript and Wasm pools answered voice-snapshot (2"
                       " voices), stats, reset (0 voices), and destroy at frame "
                       pool-lifecycle-frame ", and the frames after the reset"
                       " were silence")}))))

;; --- Follow-up 1.1 / 1.3: the pool worklet's `connect`, and no default reports --

(def ^:private pool-connect-frame 128)
(def ^:private pool-connect-total 4352)

(defn- pool-connect-arm
  "Connect a `MessageChannel` to a pool worklet node and post a note over it.

  The `connect` message transfers one end of the channel; the runtime keeps the
  other and treats what arrives on it as messages. If `connect` read the *message
  data* instead of the event, `(.-ports data)` is `undefined` and the transferred
  port is never wired -- so the note posted over it reaches nothing and the block
  after the suspend is silent.

  The node is built *without* `debugReports`, so the check also confirms a default
  node posts no periodic `report` (follow-up 1.3)."
  [target]
  (let [query (str "?target=" (name target) "&precision=f32")]
    (-> (js/Promise.all
         #js [(fetch-edn (str "/omkamra/dsp/harness/testbed/pool-worklet-bundle"
                              query))
              (if (= :js target)
                (response-text "/omkamra/dsp/harness/testbed/pool-worklet-source")
                (js/Promise.resolve nil))])
        (.then
         (clojure.core/fn [[bundle kernel-source]]
           (let [abi (:abi bundle)
                 channels (or (get-in abi [:channels :count]) 1)
                 context (js/OfflineAudioContext. channels pool-connect-total 44100)
                 kernel-id "__omkamra_pool_connect_kernel"
                 config (pool-worklet-config target bundle kernel-id)
                 prepared (case target
                            :wasm (browser-host/assemble-wasm! (:wat bundle))
                            :js (browser-host/add-module-text!
                                 context
                                 (browser-host/kernel-registration-module
                                  {:kernel-id kernel-id
                                   :kernel-source kernel-source})))]
             (-> (js/Promise.all
                  #js [prepared
                       (.addModule (.-audioWorklet context)
                                   "/omkamra/dsp/pool-worklet/main.js")])
                 (.then
                  (clojure.core/fn [[kernel-bytes _]]
                    (let [options (clj->js (cond-> {:config config}
                                             (= :wasm target)
                                             (assoc :kernelBytes kernel-bytes)))
                          node (js/AudioWorkletNode.
                                context "omkamra-dsp-pool"
                                #js {:numberOfInputs 0
                                     :numberOfOutputs 1
                                     :channelCount channels
                                     :channelCountMode "explicit"
                                     :outputChannelCount #js [channels]
                                     :processorOptions options})
                          failures (atom [])
                          reports (atom 0)
                          channel (js/MessageChannel.)
                          note-posted (js/Promise.
                                       (clojure.core/fn [resolve]
                                         (-> (.suspend
                                              context
                                              (/ pool-connect-frame
                                                 (.-sampleRate context)))
                                             (.then
                                              (clojure.core/fn [_]
                                                (.postMessage (.-port1 channel)
                                                              #js {:type "note-on"
                                                                   :note 69
                                                                   :velocity 1.0})
                                                (js/setTimeout
                                                 (clojure.core/fn []
                                                   (.resume context)
                                                   (resolve))
                                                 50))))))]
                      (set! (.-onmessage (.-port node))
                            (clojure.core/fn [event]
                              (when (= "report" (.-type (.-data event)))
                                (swap! reports inc))))
                      (set! (.-onprocessorerror node)
                            (clojure.core/fn [_]
                              (swap! failures conj "the scope raised processorerror")))
                      (.connect node (.-destination context))
                      (.postMessage (.-port node) #js {:type "connect"}
                                    #js [(.-port2 channel)])
                      (-> (js/Promise.all
                           #js [note-posted (.startRendering context)])
                          (.then
                           (clojure.core/fn [[_ buffer]]
                             (let [data (real->vector (.getChannelData buffer 0))]
                               {:target target
                                :rendered data
                                :failures @failures
                                :reports @reports}))))))))))))))

(defn- pool-connect-test
  "Follow-up 1.1: the pool worklet's `connect` must wire the transferred port,
  and 1.3: a default node must not post periodic reports."
  []
  (-> (js/Promise.all
       #js [(-> (pool-connect-arm :js)
                (.catch (clojure.core/fn [error]
                          {:target :js
                           :error (str error " | " (.-stack error))})))
            (-> (pool-connect-arm :wasm)
                (.catch (clojure.core/fn [error]
                          {:target :wasm
                           :error (str error " | " (.-stack error))})))])
      (.then
       (clojure.core/fn [rows]
         (doseq [{:keys [target error rendered failures reports]} rows]
           (require! (nil? error)
                     (str "the " (name target) " connect pool worklet threw: " error))
           (require! (empty? failures)
                     (str "the " (name target) " connect pool worklet reported: "
                          (pr-str failures)))
           (require! (every? zero? (subvec rendered 0 pool-connect-frame))
                     (str "the " (name target) " connect pool worklet sounded"
                          " before the note was posted over the channel"))
           (require! (some (clojure.core/fn [sample] (not (zero? sample)))
                           (subvec rendered pool-connect-frame pool-connect-total))
                     (str "the " (name target) " connect pool worklet was silent"
                          " after a note posted over the MessageChannel -- the"
                          " transferred port was not wired"))
           (require! (zero? reports)
                     (str "the " (name target) " default pool worklet posted "
                          reports " periodic report(s); a node without"
                          " debugReports must keep its audio path allocation-free")))
         {:name "pool worklet connect"
          :passed? true
          :detail (str "JavaScript and Wasm pool nodes took a note over a"
                       " connected MessageChannel (silent before the suspend,"
                       " sounding after it) and posted no periodic reports")}))))

;; --- Follow-up 1.4: pool worklet `status` honesty --------------------------

(defn- pool-status-error-arm
  "Build a pool worklet node with no processor options and report what its
  `status` says.

  The constructor's own error is the first message it posts and the `status`
  reply is the next; waiting for the error first is what makes this a check on
  the status handler, which must answer `error` -- and must exist at all, which it
  only does because it is installed before the options are parsed (follow-up 1.4)."
  []
  (let [context (js/OfflineAudioContext. 1 128 44100)]
    (-> (.addModule (.-audioWorklet context) "/omkamra/dsp/pool-worklet/main.js")
        (.then
         (clojure.core/fn [_]
           (let [node (js/AudioWorkletNode.
                       context "omkamra-dsp-pool"
                       #js {:numberOfInputs 0
                            :numberOfOutputs 1
                            :channelCount 1
                            :channelCountMode "explicit"
                            :outputChannelCount #js [1]
                            :processorOptions #js {}})
                 posted (js/Promise.
                         (clojure.core/fn [resolve reject]
                           (let [timer (js/setTimeout
                                        (clojure.core/fn []
                                          (reject (js/Error.
                                                   "the constructor posted nothing")))
                                        scope-reply-deadline)]
                             (set! (.-onmessage (.-port node))
                                   (clojure.core/fn [event]
                                     (js/clearTimeout timer)
                                     (resolve (.-data event)))))))]
             (.connect node (.-destination context))
             (-> posted
                 (.then
                  (clojure.core/fn [constructor-message]
                    (let [reply (js/Promise.
                                 (clojure.core/fn [resolve reject]
                                   (let [timer (js/setTimeout
                                                (clojure.core/fn []
                                                  (reject (js/Error.
                                                           "the status reply never came")))
                                                scope-reply-deadline)]
                                     (set! (.-onmessage (.-port node))
                                           (clojure.core/fn [event]
                                             (js/clearTimeout timer)
                                             (resolve (.-data event)))))))]
                      (.postMessage (.-port node) #js {:type "status"})
                      (.then reply
                             (clojure.core/fn [message]
                               {:posted (.-type constructor-message)
                                :status (.-type message)}))))))))))))

(defn- pool-status-error-test
  "Follow-up 1.4: a pool worklet whose construction failed answers `status` with
  `error`, not with silence or an unconditional `ready`."
  []
  (-> (pool-status-error-arm)
      (.then
       (clojure.core/fn [{:keys [posted status]}]
         (require! (= "error" posted)
                   (str "a pool worklet built without processor options reported "
                        (pr-str posted) " from its constructor, not an error"))
         (require! (= "error" status)
                   (str "a pool worklet built without processor options answered"
                        " a status with " (pr-str status) ", not \"error\""))
         {:name "pool worklet status"
          :passed? true
          :detail (str "a pool worklet without processor options posted its"
                       " constructor error and answered status \"error\"")}))))

(defn- wasm-status-error-test
  "Follow-up 1.6: a Wasm adapter whose construction failed posts an error and
  answers `status` with `error` (not `pending` forever, and not nothing)."
  []
  (-> (fetch-edn "/omkamra/dsp/harness/testbed/worklet-artifact?target=wasm&precision=f32")
      (.then
       (clojure.core/fn [artifact]
         (let [context (js/OfflineAudioContext. 1 128 44100)]
           (-> (browser-host/install-worklet!
                context artifact
                {:base-url "/omkamra/dsp/harness/testbed/worklet-base-wasm"
                 :processor-name "omkamra-dsp-wasm-status"})
               (.then
                (clojure.core/fn [{:keys [processor-name]}]
                  (let [node (js/AudioWorkletNode.
                              context processor-name
                              #js {:numberOfInputs 1
                                   :numberOfOutputs 1
                                   :channelCount 1
                                   :channelCountMode "explicit"
                                   :outputChannelCount #js [1]
                                   :processorOptions #js {}})
                        posted (js/Promise.
                                (clojure.core/fn [resolve reject]
                                  (let [timer (js/setTimeout
                                               (clojure.core/fn []
                                                 (reject (js/Error.
                                                          "the constructor posted nothing")))
                                               scope-reply-deadline)]
                                    (set! (.-onmessage (.-port node))
                                          (clojure.core/fn [event]
                                            (js/clearTimeout timer)
                                            (resolve (.-data event)))))))]
                    (.connect node (.-destination context))
                    (-> posted
                        (.then
                         (clojure.core/fn [constructor-message]
                           (let [reply (js/Promise.
                                        (clojure.core/fn [resolve reject]
                                          (let [timer (js/setTimeout
                                                       (clojure.core/fn []
                                                         (reject (js/Error.
                                                                  "the status reply never came")))
                                                       scope-reply-deadline)]
                                            (set! (.-onmessage (.-port node))
                                                  (clojure.core/fn [event]
                                                    (js/clearTimeout timer)
                                                    (resolve (.-data event)))))))]
                             (.postMessage (.-port node) #js {:type "status"})
                             (.then reply
                                    (clojure.core/fn [message]
                                      {:posted (.-type constructor-message)
                                       :status (.-type message)})))))))))))))
      (.then
       (clojure.core/fn [{:keys [posted status]}]
         (require! (= "error" posted)
                   (str "a Wasm worklet built without processor options reported "
                        (pr-str posted) " from its constructor, not an error"))
         (require! (= "error" status)
                   (str "a Wasm worklet built without processor options answered"
                        " a status with " (pr-str status) ", not \"error\""))
         {:name "Wasm worklet status"
          :passed? true
          :detail (str "a Wasm worklet without processor options posted its"
                       " constructor error and answered status \"error\"")}))))

;; --- Follow-up 1.5: the per-voice adapter with a disconnected input --------

(defn- js-disconnected-input-test
  "Follow-up 1.5: event splitting with `inputChannels > 0` and a *disconnected*
  input (`inputs[0] = []`) must not throw on the audio thread.

  Web Audio hands an empty `inputs[0]` once nothing is connected, and the
  splitting path indexed it as a buffer; the fix treats the block as silent. The
  event is queued and `events-done` sent so the next block takes the splitting
  path."
  []
  (-> (fetch-edn "/omkamra/dsp/harness/testbed/gain-worklet-artifact")
      (.then
       (clojure.core/fn [artifact]
         (let [context (js/OfflineAudioContext. 1 256 44100)]
           (-> (browser-host/install-worklet!
                context artifact
                {:base-url "/omkamra/dsp/harness/testbed/worklet-base-js"
                 :processor-name "omkamra-dsp-disconnected"
                 :kernel-source (:source artifact)})
               (.then
                (clojure.core/fn [{:keys [processor-name processor-options]}]
                  (let [node (js/AudioWorkletNode.
                              context processor-name
                              #js {:numberOfInputs 1
                                   :numberOfOutputs 1
                                   :channelCount 1
                                   :channelCountMode "explicit"
                                   :outputChannelCount #js [1]
                                   :processorOptions processor-options})
                        failures (atom [])]
                    (.connect node (.-destination context))
                    (set! (.-onprocessorerror node)
                          (clojure.core/fn [_]
                            (swap! failures conj "the scope raised processorerror")))
                    (.postMessage (.-port node)
                                  #js {:frame 0 :name "amount" :value 0.25})
                    (.postMessage (.-port node) #js {:type "events-done"})
                    (-> (.startRendering context)
                        (.then
                         (clojure.core/fn [buffer]
                           (let [data (real->vector (.getChannelData buffer 0))]
                             {:silent? (every? zero? data)
                              :failures @failures
                              :frames (count data)})))))))))))))

(defn- js-disconnected-input-check
  "Follow-up 1.5's check."
  []
  (-> (js-disconnected-input-test)
      (.then
       (clojure.core/fn [{:keys [silent? failures frames]}]
         (require! (empty? failures)
                   (str "a JavaScript worklet with a disconnected input reported: "
                        (pr-str failures)))
         (require! silent?
                   "a JavaScript worklet with a disconnected input did not render silence")
         (require! (= frames 256)
                   (str "the disconnected-input worklet rendered " frames
                        " frames, not 256"))
         {:name "JavaScript worklet disconnected input"
          :passed? true
          :detail (str "a JavaScript worklet with inputChannels 1, a disconnected"
                       " inputs[0] and a queued event rendered 256 frames of"
                       " silence without a processorerror")}))))

(defn- check-fused-reference
  "Compare a fused reference-voice pool against the *plain* pool on the same
  browser kernel.

  The reference voice is stereo and process-shaped, so this is the browser end of
  F2: a per-slot region, the frame a region-writing callee needs, the stereo sum,
  and a steal that resets one slot's region on its own. Comparing within one
  target makes the transcendentals cancel, where the host interpreter would only
  agree to a tolerance on Wasm (D14)."
  [name runtime channels plain-kernel fused-kernel]
  (let [blocks (clojure.core/fn [k]
                 (let [p (pool/voice-pool runtime k)]
                   (pool/note-on! p 60 1.0)
                   (pool/note-on! p 64 1.0)
                   (mapv (clojure.core/fn [index]
                           ;; A third note-on past the two-slot capacity steals the
                           ;; oldest voice -- the one path that resets a single
                           ;; slot (M6a), so the region a fused slot restores is
                           ;; exercised rather than merely written.
                           (when (= 1 index)
                             (pool/note-on! p 67 1.0))
                           (let [block (render-block channels 128)]
                             (pool/render! p block 128 48000.0)
                             (block->vectors block channels)))
                         (range 3))))
        actual (blocks fused-kernel)
        expected (blocks plain-kernel)
        worst (worst-abs-diff actual expected)]
    (require! (= actual expected)
              (str name " drifted from the plain voice: max-abs " worst
                   " fused " (pr-str (vec (take 5 (first (first actual)))))
                   " plain " (pr-str (vec (take 5 (first (first expected)))))))
    (require! (audible? (last actual))
              (str name ": the fused voice should render sound, not silence"))
    {:name name
     :passed? true
     :detail (str "the fused reference voice rendered what the plain voice"
                  " rendered, block for block and through a steal")}))

(defn- javascript-fused-reference-test
  "The JavaScript host over the fused reference voice: the fused kernel must
  render what the plain kernel renders, on the same target."
  []
  (-> (js/Promise.all
       #js [(fetch-edn "/omkamra/dsp/harness/testbed/fused-reference-bundle")
            (response-text "/omkamra/dsp/harness/testbed/fused-reference-source")])
      (.then
       (clojure.core/fn [[bundle source]]
         (let [abi (:abi bundle)
               build (clojure.core/fn [source module-abi mapping]
                       (-> (browser-host/import-module! source)
                           (.then
                            (clojure.core/fn [module]
                              (js-kernels/js-kernel
                               (gobj/get module "createKernel") module-abi
                               (cond-> {:precision (:precision bundle)}
                                 mapping (assoc :mapping mapping)))))))
               fused (build source abi
                            (fusion/runtime-mapping (:controls abi) (:fusion bundle)))
               plain (build (:base-source bundle) (:base-abi bundle) nil)]
           (-> (js/Promise.all #js [fused plain])
               (.then
                (clojure.core/fn [[fused-kernel plain-kernel]]
                  (check-fused-reference
                   "JavaScript fused reference voice"
                   (:runtime bundle) (or (get-in abi [:channels :count]) 1)
                   plain-kernel fused-kernel)))))))))

(defn- wasm-fused-reference-test
  "The Wasm host over the fused reference voice."
  []
  (-> (fetch-edn "/omkamra/dsp/harness/testbed/fused-reference-bundle?target=wasm")
      (.then
       (clojure.core/fn [bundle]
         (-> (js/Promise.all #js [(browser-host/assemble-wasm! (:wat bundle))
                                  (browser-host/assemble-wasm! (:base-wat bundle))])
             (.then
              (clojure.core/fn [[fused-bytes base-bytes]]
                (let [build (clojure.core/fn [bytes page-abi memory mapping]
                              (wasm-kernels/wasm-kernel
                               (js/WebAssembly.Module. bytes) page-abi memory
                               (cond-> {:precision (:precision bundle)}
                                 mapping (assoc :mapping mapping))))
                      abi (:abi bundle)]
                  (check-fused-reference
                   "Wasm fused reference voice"
                   (:runtime bundle) (or (get-in abi [:channels :count]) 1)
                   (build base-bytes (:base-abi bundle) (:base-memory bundle) nil)
                   (build fused-bytes abi (:memory bundle)
                          (fusion/runtime-mapping (:controls abi) (:fusion bundle))))))))))))

;; ---------------------------------------------------------------------------
;; A pool of N against one fused process (D45)
;; ---------------------------------------------------------------------------
;;
;; The same voice, lowered two ways, timed in the page: `voices` independent
;; kernel instances mixed by the pool, against one `(poly voices voice)` process.
;; This is what D45's "would one fused process be faster?" needs as data rather
;; than as reasoning. It is deliberately *not* a conformance check: timing is
;; machine-dependent, so it reports numbers instead of passing or failing.

(def ^:private bench-frames 128)
(def ^:private bench-blocks 1000)

(defn- bench-ms
  "Milliseconds per block for `run`, after a warmup."
  [run]
  (dotimes [_ 200] (run))
  (let [t0 (.now js/performance)]
    (dotimes [_ bench-blocks] (run))
    (/ (- (.now js/performance) t0) bench-blocks)))

(defn- bench-controls
  "The fused artifact's controls: every slot sounding, shared controls sane."
  [abi]
  (mapv (clojure.core/fn [control]
          (let [name (clojure.core/name (:name control))]
            (cond (re-find #"^gate" name) 1.0
                  (= name "frequency") 220.0
                  (= name "attack") 0.005
                  (= name "decay") 0.1
                  (= name "sustain") 0.7
                  (= name "release") 0.2
                  :else 0.0)))
        (:controls abi)))

(defn- bench-pool-ms
  "The pool side: `voices` independent kernel instances, mixed by the pool."
  [bundle kernel voices]
  (let [pool (pool/voice-pool (:runtime bundle) kernel)
        block (planar-block (or (get-in (:abi bundle) [:channels :count]) 1)
                            bench-frames)]
    (dotimes [index voices]
      (pool/note-on! pool (+ 60 index) 1.0))
    (bench-ms (clojure.core/fn []
                (pool/render! pool block bench-frames 48000.0)))))

(defn- bench-fused-js-ms
  "The fused side on JavaScript: one kernel object for all `voices`."
  [module bundle]
  (let [kernel ((gobj/get module "createKernel"))
        controls (bench-controls (:abi bundle))
        output (js/Float32Array. bench-frames)
        arguments (js/Array. (+ 3 (count controls)))]
    (aset arguments 0 output)
    (aset arguments 1 bench-frames)
    (aset arguments 2 48000.0)
    (dotimes [index (count controls)]
      (aset arguments (+ 3 index) (nth controls index)))
    (bench-ms (clojure.core/fn []
                (.apply (.-process kernel) kernel arguments)))))

(defn- bench-fused-wasm-ms
  "The fused side on Wasm: one instance for all `voices`."
  [module bundle]
  (let [instance (js/WebAssembly.Instance. module)
        process (gobj/get (.-exports instance) "process")
        controls (bench-controls (:abi bundle))
        output-offset (long (get-in (:memory bundle) [:regions :output :offset] 0))
        arguments (js/Array. (+ 3 (count controls)))]
    (aset arguments 0 output-offset)
    (aset arguments 1 bench-frames)
    (aset arguments 2 48000.0)
    (dotimes [index (count controls)]
      (aset arguments (+ 3 index) (nth controls index)))
    (bench-ms (clojure.core/fn [] (.apply process nil arguments)))))

(defn- attempt
  "Run `f`, turning a failure into data.

  A measurement that cannot run is a result, not a crash: the driver has to be able
  to say *which* lowering failed and why, and a bare exception out of a promise chain
  cannot."
  [f]
  (try
    (f)
    (catch :default error {:error (str error)})))

(defn- bench-js
  "Time the three lowerings on the JavaScript host.

  The pool is D45's other axis. `:fused` is the fused process as it compiles now —
  one function per definition, called — and `:fused-inlined` is the same process
  with every definition copied into its call sites (`?inline=1`), which is what
  every target did before D47 and what D45 measured."
  [voices]
  (-> (js/Promise.all
       #js [(fetch-edn (str "/omkamra/dsp/harness/testbed/bench-bundle?voices=" voices))
            (response-text (str "/omkamra/dsp/harness/testbed/bench-source?voices=" voices))
            (fetch-edn (str "/omkamra/dsp/harness/testbed/fused-bundle?voices=" voices))
            (response-text (str "/omkamra/dsp/harness/testbed/fused-source?voices=" voices))
            (fetch-edn (str "/omkamra/dsp/harness/testbed/fused-bundle?voices=" voices
                            "&inline=1"))
            (response-text (str "/omkamra/dsp/harness/testbed/fused-source?voices=" voices
                                "&inline=1"))])
      (.then
       (clojure.core/fn [[pool-bundle pool-source fused-bundle fused-source
                          inlined-bundle inlined-source]]
         (-> (browser-host/import-modules! [pool-source fused-source inlined-source])
             (.then
              (clojure.core/fn [[pool-module fused-module inlined-module]]
                {:pool (attempt
                        (clojure.core/fn []
                          (bench-pool-ms
                           pool-bundle
                           (js-kernels/js-kernel (gobj/get pool-module "createKernel")
                                                 (:abi pool-bundle)
                                                 {:precision (:precision pool-bundle)})
                           voices)))
                 :fused (attempt (clojure.core/fn []
                                   (bench-fused-js-ms fused-module fused-bundle)))
                 :fused-inlined (attempt
                                 (clojure.core/fn []
                                   (bench-fused-js-ms inlined-module inlined-bundle)))})))))))

(defn- bench-wasm
  "Time the three lowerings on the Wasm host."
  [voices]
  (-> (js/Promise.all
       #js [(fetch-edn (str "/omkamra/dsp/harness/testbed/bench-bundle?target=wasm&voices=" voices))
            (fetch-edn (str "/omkamra/dsp/harness/testbed/fused-bundle?target=wasm&voices=" voices))
            (fetch-edn (str "/omkamra/dsp/harness/testbed/fused-bundle?target=wasm&voices=" voices
                            "&inline=1"))])
      (.then
       (clojure.core/fn [[pool-bundle fused-bundle inlined-bundle]]
         (-> (js/Promise.all #js [(browser-host/assemble-wasm! (:wat pool-bundle))
                                  (browser-host/assemble-wasm! (:wat fused-bundle))
                                  (browser-host/assemble-wasm! (:wat inlined-bundle))])
             (.then
              (clojure.core/fn [[pool-bytes fused-bytes inlined-bytes]]
                {:pool (attempt
                        (clojure.core/fn []
                          (bench-pool-ms
                           pool-bundle
                           (wasm-kernels/wasm-kernel (js/WebAssembly.Module. pool-bytes)
                                                     (:abi pool-bundle)
                                                     (:memory pool-bundle)
                                                     {:precision (:precision pool-bundle)})
                           voices)))
                 :fused (attempt
                         (clojure.core/fn []
                           (bench-fused-wasm-ms (js/WebAssembly.Module. fused-bytes)
                                                fused-bundle)))
                 :fused-inlined
                 (attempt
                  (clojure.core/fn []
                    (bench-fused-wasm-ms (js/WebAssembly.Module. inlined-bytes)
                                         inlined-bundle)))})))))))

(defn- bench-concurrency
  "Time a pool of `voices` against one `(poly voices voice)` on both browser
  hosts. Returns a promise of milliseconds per 128-frame block for each."
  [voices]
  (let [voices (long voices)]
    (-> (bench-js voices)
        (.then
         (clojure.core/fn [js-result]
           (-> (bench-wasm voices)
               (.then
                (clojure.core/fn [wasm-result]
                  (clj->js {:js js-result :wasm wasm-result})))))))))

(defn- render-one!
  "Render one frame through `pool` and return the sample."
  [pool]
  (let [output (js/Float32Array. 1)]
    (pool/render! pool output 1 48000.0)
    (aget output 0)))

(defn- check-containment-scenarios
  "Exercise all three containment policies over browser kernels built by
  `make-kernel` (a function of the mode) and `make-loud-kernel` (the
  finite-runaway voice). Throws on the first mismatch."
  [name runtime make-kernel loud-runtime make-loud-kernel]
  (let [reset-pool (pool/voice-pool runtime (make-kernel :reset))]
    (pool/note-on! reset-pool 60 1.0)
    (require! (zero? (render-one! reset-pool))
              (str name ": :reset should silence the non-finite block"))
    (require! (= 1 (:containment (pool/pool-stats reset-pool)))
              (str name ": :reset should count the containment"))
    (require! (zero? (render-one! reset-pool))
              (str name ": :reset should reset the voice, not let it advance"))
    (require! (= 2 (:containment (pool/pool-stats reset-pool)))
              (str name ": :reset should keep counting")))
  (let [sanitize-pool (pool/voice-pool runtime (make-kernel :sanitize))]
    (pool/note-on! sanitize-pool 60 1.0)
    (require! (zero? (render-one! sanitize-pool))
              (str name ": :sanitize should contain the non-finite sample"))
    (require! (zero? (:containment (pool/pool-stats sanitize-pool)))
              (str name ": :sanitize should not count a containment"))
    (require! (= 1.0 (render-one! sanitize-pool))
              (str name ": :sanitize should let the state advance")))
  (let [loud-pool (pool/voice-pool loud-runtime (make-loud-kernel :sanitize))]
    (pool/note-on! loud-pool 60 1.0)
    (require! (= 1.0e6 (render-one! loud-pool))
              (str name ": :sanitize should clamp a finite runaway to the ceiling")))
  (let [off-pool (pool/voice-pool runtime (make-kernel :off))]
    (pool/note-on! off-pool 60 1.0)
    (require! (not (js/Number.isFinite (render-one! off-pool)))
              (str name ": :off should let a non-finite sample through")))
  {:name name
   :passed? true
   :detail ":reset silenced and counted, :sanitize contained and advanced and clamped a finite runaway, :off passed non-finite through"})

(defn- javascript-containment-test
  []
  (-> (js/Promise.all
       #js [(fetch-edn "/omkamra/dsp/harness/testbed/containment-bundle")
            (response-text "/omkamra/dsp/harness/testbed/containment-source")
            (fetch-edn "/omkamra/dsp/harness/testbed/containment-bundle?case=loud")
            (response-text "/omkamra/dsp/harness/testbed/containment-source?case=loud")])
      (.then
       (clojure.core/fn [[bundle source loud-bundle loud-source]]
         (-> (browser-host/import-modules! [source loud-source])
             (.then
              (clojure.core/fn [[module loud-module]]
                (check-containment-scenarios
                 "JavaScript containment"
                 (:runtime bundle)
                 (clojure.core/fn [mode]
                   (js-kernels/js-kernel (gobj/get module "createKernel") (:abi bundle)
                                         {:precision (:precision bundle) :containment mode}))
                 (:runtime loud-bundle)
                 (clojure.core/fn [mode]
                   (js-kernels/js-kernel (gobj/get loud-module "createKernel") (:abi loud-bundle)
                                         {:precision (:precision loud-bundle) :containment mode}))))))))))

(defn- wasm-containment-test
  []
  (-> (js/Promise.all
       #js [(fetch-edn "/omkamra/dsp/harness/testbed/containment-bundle?target=wasm")
            (fetch-edn "/omkamra/dsp/harness/testbed/containment-bundle?case=loud&target=wasm")])
      (.then
       (clojure.core/fn [[bundle loud-bundle]]
         (-> (js/Promise.all #js [(browser-host/assemble-wasm! (:wat bundle))
                                  (browser-host/assemble-wasm! (:wat loud-bundle))])
             (.then
              (clojure.core/fn [[voice-bytes loud-bytes]]
                (let [voice-module (js/WebAssembly.Module. voice-bytes)
                      loud-module (js/WebAssembly.Module. loud-bytes)]
                  (check-containment-scenarios
                   "Wasm containment"
                   (:runtime bundle)
                   (clojure.core/fn [mode]
                     (wasm-kernels/wasm-kernel voice-module (:abi bundle) (:memory bundle)
                                               {:precision (:precision bundle) :containment mode}))
                   (:runtime loud-bundle)
                   (clojure.core/fn [mode]
                     (wasm-kernels/wasm-kernel loud-module (:abi loud-bundle) (:memory loud-bundle)
                                               {:precision (:precision loud-bundle) :containment mode})))))))))))

;; ---------------------------------------------------------------------------
;; The browser instrument host: a voice pool plus a post-mix bus (P11c)
;; ---------------------------------------------------------------------------

(defn- channel-concat
  "Concatenate a sequence of per-block channel vectors into one channel vector
  per channel, so renders with different block sizes are comparable."
  [blocks]
  (apply mapv (clojure.core/fn [& channels] (vec (apply concat channels)))
         blocks))

(defn- reference-host
  "Build the reference synthesizer's portable host over a browser or interpreter
  kernel, from the served bundle: the runtime plan and the modulation matrix."
  [bundle kernel]
  (reference/new-host (pool/voice-pool (:runtime bundle) kernel)
                      (:routes bundle)))

(defn- reference-bus-controls
  "The bus control values for the reference post-mix chain, in the bundle's ABI
  order. `delay-time` is small so the feedback tail is reached within the phrase,
  which is what exercises the large-state bus on every backend."
  [bundle]
  (let [settings {"chorus-rate" 0.6 "chorus-depth" 12.0 "chorus-mix" 0.35
                  "drive" 1.5 "delay-time" 8.0 "delay-feedback" 0.45
                  "delay-mix" 0.35}]
    (mapv (clojure.core/fn [control] (get settings (name control) 0.0))
          (:bus-control-names bundle))))

(defn- render-reference-block
  "One block through the reference host: publish the matrix's modulated controls,
  render the pool into a scratch block of the *pool's* width, run the **one**
  multi-channel bus over it, and return the output channel vectors (N2).

  The pool and the bus have independent widths: a mono pool through a stereo bus
  is the widened case, and it is the reason the bus reads a separate scratch
  rather than the output."
  [host bus bus-runner bus-controls channels bus-channels frames]
  (let [scratch (render-block channels frames)
        output (render-block bus-channels frames)]
    (reference/apply-modulation! host)
    (pool/render! (:pool host) scratch frames 48000.0)
    ((:run-bus! bus-runner) bus scratch output frames 48000.0 bus-controls)
    (block->vectors output bus-channels)))

(defn- play-reference-phrase
  "Run `events` through a fresh reference host over `kernel`, plus the post-mix
  bus, and return the concatenated per-channel samples.

  Events: `[:on note velocity]`, `[:off note]`, `[:controller n value]`,
  `[:pan index value]`, `[:render frames]`."
  [bundle kernel bus-runner bus-controls events]
  (let [host (reference-host bundle kernel)
        channels (long (get-in bundle [:voice-abi :channels :count]))
        bus-channels (long (or (get-in bundle [:bus-abi :channels :count])
                               channels))
        bus ((:create-bus bus-runner))]
    (channel-concat
     (reduce
      (clojure.core/fn [blocks [event & args]]
        (case event
          :on (do (reference/note-on! host (first args) (second args)) blocks)
          :off (do (reference/note-off! host (first args)) blocks)
          :controller (do (reference/set-controller! host (first args) (second args))
                          blocks)
          :pan (do (reference/set-pan! host (first args) (second args)) blocks)
          :render (conj blocks
                        (render-reference-block host bus bus-runner bus-controls
                                                channels bus-channels
                                                (first args)))))
      []
      events))))

(defn- reference-phrase
  "The reference acceptance phrase: two controllers, with every render block the
  same size so a second run can split each block and compare."
  [block repeats]
  (vec (concat [[:on 60 0.8] [:controller 1 0.7] [:controller 74 0.5]]
               (repeat repeats [:render block]))))

(defn- first-mismatch
  "The first [channel index actual expected] where two channel-vector sequences
  differ, or nil when they agree."
  [a b]
  (some (clojure.core/fn [channel]
          (let [ca (nth a channel) cb (nth b channel)]
            (some (clojure.core/fn [index]
                    (when (not= (nth ca index) (nth cb index))
                      [channel index (nth ca index) (nth cb index)]))
                  (range (min (count ca) (count cb))))))
        (range (min (count a) (count b)))))

(defn- all-finite?
  "True when every rendered sample is finite. Containment is off in these checks,
  so a filter that runs away shows up here instead of being silenced by the
  `:reset` policy one whole block at a time."
  [channels]
  (every? (clojure.core/fn [samples]
            (every? js/Number.isFinite samples))
          channels))

(defn- max-abs-diff
  "The largest absolute sample difference between two channel-vector sequences."
  [a b]
  (reduce max 0.0
          (for [channel (range (min (count a) (count b)))
                index (range (min (count (nth a channel)) (count (nth b channel))))]
            (Math/abs (- (double (nth (nth a channel) index))
                         (double (nth (nth b channel) index)))))))

(defn- check-reference-host
  "Render the reference acceptance phrase over a browser kernel, check that it is
  finite and block-size invariant, and — when `tolerance` is non-nil — compare it
  to the in-page interpreter, both with containment off.

  The interpreter differential is exact on JavaScript (both use `Math`). On Wasm
  the transcendentals are approximated, and a long oscillator run through the
  resonant voice drifts, so there is no meaningful sample tolerance; per-operation
  equivalence is covered by the shared process matrix, and this check covers what
  the host adds — that the whole instrument runs, stays finite, and is invariant."
  [name bundle browser-kernel bus-runner tolerance]
  (let [voice-ir (reader/read-string (:voice-ir bundle))
        bus-ir (reader/read-string (:bus-ir bundle))
        bus-controls (reference-bus-controls bundle)
        js-controls (clj->js bus-controls)
        phrase (reference-phrase 64 4)
        split (reference-phrase 32 8)
        actual (play-reference-phrase bundle browser-kernel bus-runner
                                      js-controls phrase)
        split-actual (play-reference-phrase bundle browser-kernel bus-runner
                                            js-controls split)
        expected (when tolerance
                   (play-reference-phrase
                    bundle
                    (interpreter-kernels/interpreter-kernel
                     voice-ir (:voice-abi bundle) {:containment :off})
                    (interpreter-kernels/interpreter-bus-kernel bus-ir (:bus-abi bundle)
                                                                (:precision bundle))
                    bus-controls phrase))]
    (require! (all-finite? actual)
              (str name " rendered a non-finite sample"))
    (when tolerance
      (require! (<= (max-abs-diff actual expected) tolerance)
                (str name " drifted from the interpreter: "
                     (pr-str (first-mismatch actual expected))
                     " (max absolute difference " (max-abs-diff actual expected) ")")))
    (require! (= actual split-actual)
              (str name " changed when its held blocks were split: "
                   (pr-str (first-mismatch actual split-actual))))
    {:name name
     :passed? true
     :detail (str "reference synth (voice + matrix + post-mix bus) ran over "
                  (count (first actual)) " frames across " (count actual)
                  " channels, finite and block-size invariant"
                  (when tolerance
                    (str "; interpreter match (max difference "
                         (max-abs-diff actual expected) ")")))}))

(defn- javascript-instrument-test
  []
  (-> (js/Promise.all
       #js [(fetch-edn "/omkamra/dsp/harness/testbed/instrument-bundle")
            (fetch-edn "/omkamra/dsp/harness/testbed/instrument-source")])
      (.then
       (clojure.core/fn [[bundle sources]]
         (-> (browser-host/import-modules! [(:voice sources) (:bus sources)])
             (.then
              (clojure.core/fn [[voice-module bus-module]]
                (let [voice-kernel
                      (js-kernels/js-kernel (gobj/get voice-module "createKernel")
                                            (:voice-abi bundle)
                                            {:precision (:precision bundle)
                                             :containment :off})
                      bus-runner
                      (js-kernels/js-bus-kernel (gobj/get bus-module "createKernel")
                                                (:bus-abi bundle))]
                  (check-reference-host "JavaScript instrument host"
                                        bundle voice-kernel bus-runner 0.0)))))))))

(defn- wasm-instrument-test
  []
  (-> (fetch-edn "/omkamra/dsp/harness/testbed/instrument-bundle?target=wasm")
      (.then
       (clojure.core/fn [bundle]
         (-> (js/Promise.all #js [(browser-host/assemble-wasm! (:voice-wat bundle))
                                  (browser-host/assemble-wasm! (:bus-wat bundle))])
             (.then
              (clojure.core/fn [[voice-bytes bus-bytes]]
                (let [voice-module (js/WebAssembly.Module. voice-bytes)
                      bus-module (js/WebAssembly.Module. bus-bytes)
                      voice-kernel
                      (wasm-kernels/wasm-kernel voice-module (:voice-abi bundle)
                                                (:voice-memory bundle)
                                                {:precision (:precision bundle)
                                                 :containment :off})
                      bus-runner
                      (wasm-kernels/wasm-bus-kernel bus-module (:bus-abi bundle)
                                                    (:bus-memory bundle)
                                                    (:precision bundle))]
                  (check-reference-host "Wasm instrument host"
                                        bundle voice-kernel bus-runner nil)))))))))

(defn- browser-instrument-compilation-test
  "Compile the reference instrument *in the page* and play it.

  The instrument-host checks consume a program the JVM compiled; this is the one
  that says the page can produce that program itself — the portable
  `omkamra.dsp.instrument.program` lowering, folding the post-mix chain and
  compiling it with the compiler that lives in this bundle, plus
  `omkamra.dsp.hosts.browser`'s own kernels. It asserts the built instrument
  plays finite, non-silent audio."
  [target]
  (let [label (if (= :wasm target) "Wasm" "JavaScript")
        nm (str label " instrument compilation")]
    (-> (reference-synth/build-instrument!
         reference-synth/reference-instrument
         {:target target :containment :off})
        (.then
         (clojure.core/fn [instrument]
           (let [block (planar-block 2 64)]
             (reference-synth/note-on! instrument 60 0.8)
             (reference-synth/set-controller! instrument 1 0.7)
             (dotimes [_ 4]
               (reference-synth/render! instrument block 64))
             (let [channels (block->vectors block 2)]
               (require! (all-finite? channels)
                         (str nm " rendered a non-finite sample"))
               (require! (audible? channels)
                         (str nm " rendered silence"))
               {:name nm
                :passed? true
                :detail (str "the page folded, compiled, and played the reference "
                             "instrument (" label ") for "
                             (count (first channels)) " frames")})))))))

;; ---------------------------------------------------------------------------
;; The post-mix chain's own regions (H2)
;; ---------------------------------------------------------------------------
;;
;; A post-mix stage may declare a lane or a shared control exactly as a voice's
;; may. The chain is one multi-channel processor (N2), so its regions are
;; instrument-level: one lane region and one shared region for the whole
;; instrument, read by the single instance. The fixture voice renders
;; exactly 1.0 while it sounds, so the samples *are* the chain's gain — a kernel
;; that never got the region renders silence, which no other check would notice.

(defn- render-bus-instrument
  "One render through a fresh live instrument and the chain, after writing a
  region.

  The live instrument is the shared, portable host
  (`omkamra.dsp.instrument.program`): a program is data (the served runtime and the
  bus ABI), and the kernels are the ones this check built. So the page runs the
  *same* host code as the JVM, over a browser kernel — which is what makes the
  host portable rather than merely described.

  `region` is `[:lane values]` or `[:shared values]`, or nil to write nothing."
  [bundle kernel bus-runner region frames]
  (let [channels (long (or (get-in bundle [:voice-abi :channels :count]) 1))
        bus-channels (long (or (get-in bundle [:bus-abi :channels :count])
                               channels))
        live (inst-program/instrument-pool
              {:bundle {:runtime (:runtime bundle)}
               :bus {:abi (:bus-abi bundle)}
               ;; The program a browser builds from a served bundle is plain
               ;; data; the host reads the chain's output width off it, exactly
               ;; as `compile-instrument` would have stored it (N2).
               :bus-channels bus-channels}
              {:kernel kernel :bus-kernel bus-runner})
        block (render-block bus-channels frames)]
    (when region
      (let [[kind values] region]
        (if (= :lane kind)
          ((:write-lane! bus-runner) "post-amount" values)
          ((:write-shared! bus-runner) "post-amount" values))))
    (inst-program/note-on! live 60 1.0)
    (inst-program/render! live block frames)
    (block->vectors block bus-channels)))

(defn- check-bus-region
  "H2: read one of the chain's own regions back through a browser kernel.

  Compares against the in-page interpreter host over the same voice and bus IR,
  and asserts the curve itself: the fixture's voice contributes exactly 1.0, so
  the samples *are* the gain the region carries."
  [name bundle kernel bus-runner kind values expected]
  (let [bus-ir (reader/read-string (:bus-ir bundle))
        oracle-kernel (interpreter-kernels/interpreter-kernel
                       (reader/read-string (:voice-ir bundle))
                       (:voice-abi bundle) {:containment :off})
        oracle-bus (interpreter-kernels/interpreter-bus-kernel bus-ir (:bus-abi bundle)
                                                               (:precision bundle))
        frames (count expected)
        region [kind values]
        actual (render-bus-instrument bundle kernel bus-runner region frames)
        oracle (render-bus-instrument bundle oracle-kernel oracle-bus region frames)]
    (require! (= actual oracle)
              (str name " drifted from the interpreter: "
                   (pr-str actual) " vs " (pr-str oracle)))
    (require! (= [expected] actual)
              (str name " should render the chain's own gain " (pr-str expected)
                   ", not " (pr-str actual)))
    {:name name
     :passed? true
     :detail (str "the chain's " (clojure.core/name kind)
                  " region reached the instance (" frames " frames, "
                  (pr-str (first actual)) ")")}))

(defn- bus-region-cases
  "The two regions the fixtures declare, as `[kind values expected]` triples.

  The lane is a different value in every frame, which a host that wrote one
  constant cannot pass; the shared control is the broadcast a shared region
  usually is."
  [precision]
  [[:lane (real-array precision [1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0])
    [1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0]]
   [:shared 2.5 [2.5 2.5 2.5 2.5 2.5 2.5 2.5 2.5]]])

(defn- javascript-bus-region-test
  "The JavaScript host over a chain whose stage reads its own lane and shared
  region. The JS kernel hands the region the host owns to every instance."
  []
  (-> (js/Promise.all
       #js [(fetch-edn "/omkamra/dsp/harness/testbed/bus-lane-bundle")
            (fetch-edn "/omkamra/dsp/harness/testbed/bus-lane-source")
            (fetch-edn "/omkamra/dsp/harness/testbed/bus-shared-bundle")
            (fetch-edn "/omkamra/dsp/harness/testbed/bus-shared-source")])
      (.then
       (clojure.core/fn [[lane-bundle lane-sources shared-bundle shared-sources]]
         (-> (browser-host/import-modules! [(:voice lane-sources) (:bus lane-sources)
                                            (:voice shared-sources) (:bus shared-sources)])
             (.then
              (clojure.core/fn [[lane-voice-module lane-bus-module
                                 shared-voice-module shared-bus-module]]
                (let [run (clojure.core/fn [bundle voice-module bus-module kind values expected]
                            (check-bus-region
                             (str "JavaScript post-mix " (clojure.core/name kind))
                             bundle
                             (js-kernels/js-kernel (gobj/get voice-module "createKernel")
                                                   (:voice-abi bundle)
                                                   {:precision (:precision bundle)
                                                    :containment :off})
                             (js-kernels/js-bus-kernel (gobj/get bus-module "createKernel")
                                                       (:bus-abi bundle))
                             kind values expected))
                      [[lane-kind lane-values lane-expected]
                       [shared-kind shared-values shared-expected]]
                      (bus-region-cases (:precision lane-bundle))]
                  [(run lane-bundle lane-voice-module lane-bus-module
                        lane-kind lane-values lane-expected)
                   (run shared-bundle shared-voice-module shared-bus-module
                        shared-kind shared-values shared-expected)]))))))))

(defn- wasm-bus-region-test
  "The Wasm host over the same two chains. A Wasm instance owns its memory, so the
  host's region is copied into the instance before each call."
  []
  (-> (js/Promise.all
       #js [(fetch-edn "/omkamra/dsp/harness/testbed/bus-lane-bundle?target=wasm")
            (fetch-edn "/omkamra/dsp/harness/testbed/bus-shared-bundle?target=wasm")])
      (.then
       (clojure.core/fn [[lane-bundle shared-bundle]]
         (-> (js/Promise.all
              #js [(browser-host/assemble-wasm! (:voice-wat lane-bundle))
                   (browser-host/assemble-wasm! (:bus-wat lane-bundle))
                   (browser-host/assemble-wasm! (:voice-wat shared-bundle))
                   (browser-host/assemble-wasm! (:bus-wat shared-bundle))])
             (.then
              (clojure.core/fn [[lane-voice-bytes lane-bus-bytes
                                 shared-voice-bytes shared-bus-bytes]]
                (let [run (clojure.core/fn [bundle voice-bytes bus-bytes kind values expected]
                            (check-bus-region
                             (str "Wasm post-mix " (clojure.core/name kind))
                             bundle
                             (wasm-kernels/wasm-kernel
                              (js/WebAssembly.Module. voice-bytes) (:voice-abi bundle)
                              (:voice-memory bundle)
                              {:precision (:precision bundle) :containment :off})
                             (wasm-kernels/wasm-bus-kernel
                              (js/WebAssembly.Module. bus-bytes) (:bus-abi bundle)
                              (:bus-memory bundle) (:precision bundle))
                             kind values expected))
                      [[lane-kind lane-values lane-expected]
                       [shared-kind shared-values shared-expected]]
                      (bus-region-cases (:precision lane-bundle))]
                  [(run lane-bundle lane-voice-bytes lane-bus-bytes
                        lane-kind lane-values lane-expected)
                   (run shared-bundle shared-voice-bytes shared-bus-bytes
                        shared-kind shared-values shared-expected)]))))))))

;; ---------------------------------------------------------------------------
;; The fused instrument host (F1's browser half)
;; ---------------------------------------------------------------------------

(defn- wasm-bus-initial-state-test
  "CURRENT_STATUS bug 2's browser half: a Wasm bus kernel must run the module's
  `reset` export when it instantiates, or a stage whose state starts non-zero
  begins at zero.

  The fixture's stage adds a state that starts at 0.25, and its voice renders
  exactly 1.0, so the samples are 1.25 -- for a kernel that ran `reset`."
  []
  (-> (fetch-edn "/omkamra/dsp/harness/testbed/bus-initial-bundle?target=wasm")
      (.then
       (clojure.core/fn [bundle]
         (-> (js/Promise.all
              #js [(browser-host/assemble-wasm! (:voice-wat bundle))
                   (browser-host/assemble-wasm! (:bus-wat bundle))])
             (.then
              (clojure.core/fn [[voice-bytes bus-bytes]]
                (let [frames 8
                      wasm-voice (wasm-kernels/wasm-kernel
                                  (js/WebAssembly.Module. voice-bytes)
                                  (:voice-abi bundle) (:voice-memory bundle)
                                  {:precision (:precision bundle)
                                   :containment :off})
                      wasm-bus (wasm-kernels/wasm-bus-kernel
                                (js/WebAssembly.Module. bus-bytes)
                                (:bus-abi bundle) (:bus-memory bundle)
                                (:precision bundle))
                      interp-voice (interpreter-kernels/interpreter-kernel
                                    (reader/read-string (:voice-ir bundle))
                                    (:voice-abi bundle) {:containment :off})
                      interp-bus (interpreter-kernels/interpreter-bus-kernel
                                  (reader/read-string (:bus-ir bundle))
                                  (:bus-abi bundle) (:precision bundle))
                      actual (render-bus-instrument bundle wasm-voice wasm-bus
                                                    nil frames)
                      expected (render-bus-instrument bundle interp-voice interp-bus
                                                      nil frames)]
                  (require! (= actual expected)
                            (str "the Wasm bus kernel's initial state differs from"
                                 " the interpreter's: " (pr-str actual)
                                 " vs " (pr-str expected)))
                  (require! (every? (clojure.core/fn [value]
                                      (< (js/Math.abs (- value 1.25)) 1.0e-6))
                                    (first actual))
                            (str "the Wasm bus stage's `:init 0.25` state did not"
                                 " seed the first block: " (pr-str actual)))
                  {:name "Wasm bus kernel initial state"
                   :passed? true
                   :detail (str "a post-mix stage whose state starts at 0.25"
                                " seeded it through the Wasm module's `reset`"
                                " export: " frames " frames at 1.25")}))))))))

(defn- javascript-worklet-status-arm
  "Ask a JavaScript worklet node built with no processor options what its `status`
  says.

  The constructor's own error is the *first* message such a node posts, and the
  `status` reply is the next one. Waiting for the error first, and only then
  asking, is what makes this a check on the status *handler*: an unconditional
  `ready` looks correct if the constructor's error is mistaken for the reply."
  [artifact]
  (let [context (js/OfflineAudioContext. 1 128 44100)]
    (-> (browser-host/install-worklet!
         context artifact
         {:base-url "/omkamra/dsp/harness/testbed/worklet-base-js"
          :processor-name "omkamra-dsp-js-status"
          :kernel-source (:source artifact)})
        (.then
         (clojure.core/fn [{:keys [processor-name]}]
           (let [node (js/AudioWorkletNode.
                       context processor-name
                       #js {:numberOfInputs 1
                            :numberOfOutputs 1
                            :channelCount 1
                            :channelCountMode "explicit"
                            :outputChannelCount #js [1]
                            :processorOptions #js {}})
                 posted (js/Promise.
                         (clojure.core/fn [resolve reject]
                           (let [timer (js/setTimeout
                                        (clojure.core/fn []
                                          (reject (js/Error.
                                                   "the constructor posted nothing")))
                                        scope-reply-deadline)]
                             (set! (.-onmessage (.-port node))
                                   (clojure.core/fn [event]
                                     (js/clearTimeout timer)
                                     (resolve (.-data event)))))))]
             (.connect node (.-destination context))
             (-> posted
                 (.then
                  (clojure.core/fn [constructor-message]
                    (let [reply (js/Promise.
                                 (clojure.core/fn [resolve reject]
                                   (let [timer (js/setTimeout
                                                (clojure.core/fn []
                                                  (reject (js/Error.
                                                           "the status reply never came")))
                                                scope-reply-deadline)]
                                     (set! (.-onmessage (.-port node))
                                           (clojure.core/fn [event]
                                             (js/clearTimeout timer)
                                             (resolve (.-data event)))))))]
                      (.postMessage (.-port node) #js {:type "status"})
                      (.then reply
                             (clojure.core/fn [message]
                               {:posted (.-type constructor-message)
                                :status (.-type message)
                                :message (.-message message)}))))))))))))

(defn- javascript-worklet-reset-arm
  "Build a JavaScript worklet node whose `amount` AudioParam is 1.0 and whose
  event sets `amount` to 0.25 at frame 0, render 256 frames, and reset at frame
  128. Returns the sample before and after the reset."
  [artifact]
  (let [context (js/OfflineAudioContext. 1 256 44100)]
    (-> (browser-host/install-worklet!
         context artifact
         {:base-url "/omkamra/dsp/harness/testbed/worklet-base-js"
          :processor-name "omkamra-dsp-js-reset"
          :kernel-source (:source artifact)})
        (.then
         (clojure.core/fn [{:keys [processor-name processor-options]}]
           (let [node (js/AudioWorkletNode.
                       context processor-name
                       #js {:numberOfInputs 1
                            :numberOfOutputs 1
                            :channelCount 1
                            :channelCountMode "explicit"
                            :outputChannelCount #js [1]
                            :processorOptions processor-options
                            :parameterData #js {:amount 1.0}})
                 source (.createConstantSource context)]
             (.connect node (.-destination context))
             (.connect source node)
             (set! (.-value (.-offset source)) 1.0)
             (.start source 0)
             ;; Wait for the event to *arrive* before rendering starts: an event
             ;; message is asynchronous, and a block rendered before it lands
             ;; applies it late (the transport check's barrier, in miniature).
             (-> (js/Promise.
                  (clojure.core/fn [resolve reject]
                    (let [timer (js/setTimeout
                                 (clojure.core/fn []
                                   (reject (js/Error.
                                            "the events-ready reply never came")))
                                 scope-reply-deadline)]
                      (set! (.-onmessage (.-port node))
                            (clojure.core/fn [event]
                              (when (= "events-ready" (.-type (.-data event)))
                                (js/clearTimeout timer)
                                (resolve))))
                      (.postMessage (.-port node)
                                    #js {:frame 0 :name "amount" :value 0.25})
                      (.postMessage (.-port node) #js {:type "events-done"}))))
                 (.then
                  (clojure.core/fn [_]
                    (let [ack (js/Promise.
                               (clojure.core/fn [resolve reject]
                                 (let [timer
                                       (js/setTimeout
                                        (clojure.core/fn []
                                          (reject (js/Error.
                                                   "the reset reply never came")))
                                        scope-reply-deadline)]
                                   (set! (.-onmessage (.-port node))
                                         (clojure.core/fn [event]
                                           (when (= "reset" (.-type (.-data event)))
                                             (js/clearTimeout timer)
                                             (resolve)))))))]
                      (-> (.suspend context (/ 128 (.-sampleRate context)))
                          (.then
                           (clojure.core/fn [_]
                             (.postMessage (.-port node) #js {:type "reset"})
                             (-> ack
                                 (.then
                                  (clojure.core/fn [_] (.resume context)))
                                 (.catch
                                  (clojure.core/fn [_] (.resume context)))))))
                      (-> (.startRendering context)
                          (.then
                           (clojure.core/fn [buffer]
                             (let [data (.getChannelData buffer 0)]
                               {:before (aget data 64)
                                :after (aget data 192)}))))))))))))))

(defn- javascript-worklet-status-and-reset-test
  "CURRENT_STATUS bug 3's browser half: the JavaScript adapter's `status` must
  report the *actual* state, and `reset` must clear the event set it latched.

  A node built without processor options must answer a `status` with `error`, not
  `ready` -- the constructor's catch is otherwise invisible. A node whose
  block-rate `amount` parameter is 1.0 and whose event sets `amount` to 0.25 must
  render 0.25 until a `reset`, and 1.0 after it: the parameter is only read again
  once the event set that masked it is cleared."
  []
  (-> (fetch-edn "/omkamra/dsp/harness/testbed/gain-worklet-artifact")
      (.then
       (clojure.core/fn [artifact]
         (-> (js/Promise.all
              #js [(javascript-worklet-status-arm artifact)
                   (javascript-worklet-reset-arm artifact)])
             (.then
              (clojure.core/fn [[honest latched]]
                (require! (= "error" (:status honest))
                          (str "a JavaScript worklet built without processor"
                               " options answered a status with "
                               (pr-str (:status honest))
                               ", not \"error\"; it reported "
                               (pr-str (:message honest))))
                (require! (< (js/Math.abs (- (:before latched) 0.25)) 1.0e-6)
                          (str "the event-set control should render 0.25 before"
                               " the reset, not " (:before latched)))
                (require! (< (js/Math.abs (- (:after latched) 1.0)) 1.0e-6)
                          (str "after reset the AudioParam should apply again"
                               " (1.0), not " (:after latched)
                               " -- the event set was not cleared"))
                {:name "JavaScript worklet status and reset"
                 :passed? true
                 :detail (str "a JavaScript worklet without processor options"
                              " answered status \"error\" (not \"ready\"); an"
                              " event-set control rendered 0.25 before reset and"
                              " 1.0 after it, so the latched event set was"
                              " cleared")})))))))

;; --- Follow-up 2.2: the description's declared range, and the js lifecycle ---

(defn- quiet!
  "Post `message` and resolve true when *no* reply arrives within `ms`.

  The post-destroy `init`/`reset` are no-ops, so a page that asks for them gets
  nothing back; a node that still answered would be one that had not really
  ended (follow-up 1.4)."
  [node message ms]
  (js/Promise.
   (clojure.core/fn [resolve]
     (let [timer (js/setTimeout (clojure.core/fn [] (resolve true)) ms)]
       (set! (.-onmessage (.-port node))
             (clojure.core/fn [_]
               (js/clearTimeout timer)
               (resolve false)))
       (.postMessage (.-port node) message)))))

(defn- javascript-worklet-parameters-and-lifecycle-test
  "Follow-up 2.2: the shim's descriptors carry the *description's* declared
  default and range, the adapter's control defaults agree, and the JavaScript
  adapter's `init`/`destroy` handlers answer.

  The one-pole artifact declares `coefficient`, and the page supplies a
  declaration whose default (0.25) and range (0..1) differ from the ABI's (0.5,
  none), so the node's own AudioParam must show the declaration. The lifecycle
  then has to answer `init`, answer `destroy`, and report `destroyed` -- not the
  `pending` a cleared `ready` flag alone would give -- on a status afterwards."
  []
  (-> (fetch-edn
       "/omkamra/dsp/harness/testbed/worklet-artifact?target=js&precision=f32")
      (.then
       (clojure.core/fn [artifact]
         (let [defaults {"coefficient" {:default 0.25 :min 0.0 :max 1.0}}
               context (js/OfflineAudioContext. 1 128 44100)]
           (-> (browser-host/install-worklet!
                context artifact
                {:base-url "/omkamra/dsp/harness/testbed/worklet-base-js"
                 :processor-name "omkamra-dsp-parameters"
                 :kernel-source (:source artifact)
                 :parameter-defaults defaults})
               (.then
                (clojure.core/fn [{:keys [processor-name processor-options]}]
                  (let [node (js/AudioWorkletNode.
                              context processor-name
                              #js {:numberOfInputs 1
                                   :numberOfOutputs 1
                                   :channelCount 1
                                   :channelCountMode "explicit"
                                   :outputChannelCount #js [1]
                                   :processorOptions processor-options})
                        parameter (.get (.-parameters node) "coefficient")
                        control-defaults (js->clj
                                          (aget processor-options
                                                "controlDefaults"))]
                    (.connect node (.-destination context))
                    (require! (= 0.25 (.-value parameter))
                              (str "the coefficient AudioParam's default should"
                                   " be the description's 0.25, not "
                                   (.-value parameter)))
                    (require! (= 0.0 (.-minValue parameter))
                              (str "the coefficient AudioParam's minimum should"
                                   " be the description's 0, not "
                                   (.-minValue parameter)))
                    (require! (= 1.0 (.-maxValue parameter))
                              (str "the coefficient AudioParam's maximum should"
                                   " be the description's 1, not "
                                   (.-maxValue parameter)))
                    (require! (= [0.25] control-defaults)
                              (str "the adapter's control defaults should be"
                                   " the description's [0.25], not "
                                   (pr-str control-defaults)))
                    (-> (worklet-ready node)
                        (.then
                         (clojure.core/fn [_]
                           (worklet-message! node #js {:type "init"} "init")))
                        (.then
                         (clojure.core/fn [_]
                           (worklet-message! node #js {:type "destroy"}
                                             "destroyed")))
                        (.then
                         (clojure.core/fn [_]
                           (worklet-message! node #js {:type "status"}
                                             "destroyed")))
                        (.then
                         (clojure.core/fn [_]
                           (quiet! node #js {:type "reset"} 250)))
                        (.then
                         (clojure.core/fn [quiet-reset]
                           (-> (quiet! node #js {:type "init"} 250)
                               (.then (clojure.core/fn [quiet-init]
                                        [quiet-reset quiet-init])))))
                        (.then
                         (clojure.core/fn [[quiet-reset quiet-init]]
                           (require! (and quiet-reset quiet-init)
                                     (str "a destroyed adapter answered a"
                                          " post-destroy reset (" quiet-reset
                                          ") or init (" quiet-init
                                          "); both must be no-ops"))
                           {:name "JavaScript worklet parameters and lifecycle"
                            :passed? true
                            :detail (str "the coefficient AudioParam was the"
                                         " description's 0.25 over 0..1, the"
                                         " adapter's control default agreed, and"
                                         " init, destroy, a status afterwards, and"
                                         " post-destroy reset/init silence each"
                                         " behaved as documented")}))))))))))))

(defn- stereo-events-test
  "Follow-up 2.4: event splitting stages every channel, not only a mono one.

  `follow-amount-stereo` puts the `amount` control on both output planes, so an
  event at frame 17 must step *both* planes there. The split path used to be
  guarded to one channel, which left a stereo node applying its events at the
  block boundary instead of at the event's frame."
  []
  (-> (fetch-edn "/omkamra/dsp/harness/testbed/stereo-transport-artifact")
      (.then
       (clojure.core/fn [artifact]
         (let [context (js/OfflineAudioContext. 2 256 44100)]
           (-> (browser-host/install-worklet!
                context artifact
                {:base-url "/omkamra/dsp/harness/testbed/worklet-base-js"
                 :processor-name "omkamra-dsp-stereo-events"
                 :kernel-source (:source artifact)})
               (.then
                (clojure.core/fn [{:keys [processor-name processor-options]}]
                  (let [node (js/AudioWorkletNode.
                              context processor-name
                              #js {:numberOfInputs 0
                                   :numberOfOutputs 1
                                   :channelCount 2
                                   :channelCountMode "explicit"
                                   :outputChannelCount #js [2]
                                   :processorOptions processor-options})]
                    (.connect node (.-destination context))
                    (.postMessage (.-port node)
                                  #js {:frame 17 :name "amount" :value 0.25})
                    (-> (worklet-message! node #js {:type "events-done"}
                                          "events-ready")
                        (.then (clojure.core/fn [_]
                                 (.startRendering context)))))))))))
      (.then
       (clojure.core/fn [buffer]
         (let [left (.getChannelData buffer 0)
               right (.getChannelData buffer 1)
               close? (clojure.core/fn [data expected index]
                        (< (js/Math.abs (- (aget data index) expected)) 1.0e-6))
               at (clojure.core/fn [data expected from to]
                    (every? (clojure.core/fn [index]
                              (close? data expected index))
                            (range from to)))]
           (require! (and (at left 0.0 0 17) (at left 0.25 17 256)
                          (at right 0.0 0 17) (at right 0.25 17 256))
                     (str "the stereo worklet did not step both channels at the"
                          " event frame: left " (aget left 8) "/" (aget left 24)
                          ", right " (aget right 8) "/" (aget right 24)))
           {:name "JavaScript stereo event splitting"
            :passed? true
            :detail (str "a stereo node stepped both output planes from 0 to"
                         " 0.25 at frame 17, so the split path staged every"
                         " channel")})))))

(defn- check-fused-instrument
  "Compare a *fused* instrument host against the plain one on the same browser
  kernel: the fused voice kernel -- built with the `:fusion` mapping the runtime
  carries -- plus the post-mix bus must render exactly the phrase the plain voice
  kernel plus the same bus renders.

  This is F1's browser half. The instrument layer threads `:fusion` on the JVM;
  the page has to thread it the same way, and a fused artifact hosted by a plain
  kernel throws at the first note-on rather than rendering anything.

  Comparing within one target makes the transcendentals cancel (D14), as the
  fused reference voice check does."
  [name bundle plain-kernel fused-kernel bus-runner]
  (let [bus-controls (reference-bus-controls bundle)
        js-controls (clj->js bus-controls)
        phrase (reference-phrase 64 4)
        split (reference-phrase 32 8)
        ;; The two sides differ only in which runtime drives the pool: the fused
        ;; one names the expanded per-slot controls, the plain one the voice's.
        plain-view (assoc bundle
                          :runtime (:base-runtime bundle)
                          :voice-abi (:base-voice-abi bundle))
        actual (play-reference-phrase bundle fused-kernel bus-runner
                                      js-controls phrase)
        expected (play-reference-phrase plain-view plain-kernel bus-runner
                                        js-controls phrase)
        split-actual (play-reference-phrase bundle fused-kernel bus-runner
                                            js-controls split)]
    (require! (all-finite? actual)
              (str name " rendered a non-finite sample"))
    (require! (audible? actual)
              (str name ": the fused instrument should render sound, not silence"))
    (require! (= actual expected)
              (str name " drifted from the plain instrument host: "
                   (pr-str (first-mismatch actual expected))))
    (require! (= actual split-actual)
              (str name " changed when its held blocks were split: "
                   (pr-str (first-mismatch actual split-actual))))
    {:name name
     :passed? true
     :detail (str "the fused instrument rendered what the plain instrument"
                  " rendered, finite and block-size invariant")}))

;; F1's browser half: the fused instrument host. The two sides use the same bus
;; and the same phrase, so a drift is the fused voice kernel's.
(defn- javascript-fused-instrument-test
  []
  (-> (js/Promise.all
       #js [(fetch-edn "/omkamra/dsp/harness/testbed/fused-instrument-bundle")
            (fetch-edn "/omkamra/dsp/harness/testbed/fused-instrument-source")])
      (.then
       (clojure.core/fn [[bundle sources]]
         (let [build-voice (clojure.core/fn [source abi mapping]
                             (-> (browser-host/import-module! source)
                                 (.then
                                  (clojure.core/fn [module]
                                    (js-kernels/js-kernel
                                     (gobj/get module "createKernel") abi
                                     (cond-> {:precision (:precision bundle)
                                              :containment :off}
                                       mapping (assoc :mapping mapping)))))))]
           (-> (js/Promise.all
                #js [(build-voice
                      (:voice sources) (:voice-abi bundle)
                      (fusion/runtime-mapping (:controls (:voice-abi bundle))
                                              (:fusion bundle)))
                     (build-voice (:base-source bundle) (:base-voice-abi bundle) nil)
                     (-> (browser-host/import-module! (:bus sources))
                         (.then
                          (clojure.core/fn [module]
                            (js-kernels/js-bus-kernel
                             (gobj/get module "createKernel")
                             (:bus-abi bundle)))))])
               (.then
                (clojure.core/fn [[fused-kernel plain-kernel bus-runner]]
                  (check-fused-instrument "JavaScript fused instrument"
                                          bundle plain-kernel fused-kernel
                                          bus-runner)))))))))

(defn- wasm-fused-instrument-test
  []
  (-> (fetch-edn
       "/omkamra/dsp/harness/testbed/fused-instrument-bundle?target=wasm")
      (.then
       (clojure.core/fn [bundle]
         (-> (js/Promise.all #js [(browser-host/assemble-wasm! (:voice-wat bundle))
                                  (browser-host/assemble-wasm! (:base-voice-wat bundle))
                                  (browser-host/assemble-wasm! (:bus-wat bundle))])
             (.then
              (clojure.core/fn [[fused-bytes base-bytes bus-bytes]]
                (let [abi (:voice-abi bundle)
                      build (clojure.core/fn [bytes abi memory mapping]
                              (wasm-kernels/wasm-kernel
                               (js/WebAssembly.Module. bytes) abi memory
                               (cond-> {:precision (:precision bundle)
                                        :containment :off}
                                 mapping (assoc :mapping mapping))))]
                  (check-fused-instrument
                   "Wasm fused instrument"
                   bundle
                   (build base-bytes (:base-voice-abi bundle)
                          (:base-voice-memory bundle) nil)
                   (build fused-bytes abi (:voice-memory bundle)
                          (fusion/runtime-mapping (:controls abi) (:fusion bundle)))
                   (wasm-kernels/wasm-bus-kernel
                    (js/WebAssembly.Module. bus-bytes) (:bus-abi bundle)
                    (:bus-memory bundle) (:precision bundle)))))))))))

(defn- selected?
  "True when check `name` is selected. With no selection (nil or empty),
  everything runs; otherwise a check runs when some selected needle is a
  case-insensitive substring of its name — `\"instrument\"` selects both
  instrument hosts, `\"Wasm pool host\"` selects one."
  [selection name]
  (or (nil? selection)
      (empty? selection)
      (let [lower (str/lower-case (str name))]
        (boolean (some (clojure.core/fn [needle]
                         (str/includes? lower (str/lower-case (str needle))))
                       selection)))))

(defn- matrix-cases
  "The catalog cases one matrix covers for a selection.

  A needle that names the check runs its whole matrix; a needle that names a case ID
  narrows the matrix to the matching cases. Both, so `:only [\"shared process
  matrix\"]` still runs every case while `:only [\"call-int-led\"]` runs one — and a
  selection that names neither runs nothing, which `unmatched-needles` then reports."
  [selection check-name cases]
  (if (selected? selection check-name)
    cases
    (filterv (clojure.core/fn [c] (selected? selection (str (:id c)))) cases)))

(defn- unmatched-needles
  "Selection needles that named neither a check nor a catalog case.

  A selection that quietly ran nothing looks exactly like a passing suite, so a typo
  has to be loud. A needle is used when it is a substring — as `selected?` has it — of
  the name of a check that produced a result, or of a catalog case ID.

  The list of check names is only ever the checks that *ran*, which for a stray needle
  is none of them: this page builds a check when the selection asks for it, so the
  full vocabulary is not available here. `check-names` reads it off any run that
  selected something."
  [selection results]
  (let [names (mapv (clojure.core/fn [result] (str/lower-case (str (:name result))))
                    results)
        ids (mapv (clojure.core/fn [c] (str/lower-case (str (:id c))))
                  (into (vec catalog/all-cases)
                        (concat vectors/vector-cases vectors/refusals)))
        substring? (clojure.core/fn [haystacks needle]
                     (boolean (some (clojure.core/fn [haystack]
                                      (str/includes? haystack (str/lower-case (str needle))))
                                    haystacks)))]
    (into []
          (remove #(or (substring? names %) (substring? ids %)))
          (or selection []))))

(defn- selected-result?
  "True when a check's result should be reported for `selection`.

  A check is selected by its own name, or — for a matrix — by any case it ran: `:only
  [\"call-int-led\"]` names a case, and the result is still the whole matrix."
  [selection result]
  (or (selected? selection (:name result))
      (boolean (some (clojure.core/fn [c] (selected? selection (str (:case c))))
                     (:cases result)))))

(defn- check-fused-lane
  "Compare a fused pool automated per voice against the interpreter pool over the
  base voice, with two different lane curves written to the two voices."
  [name runtime base-abi base-ir channels kernel]
  (let [oracle (interpreter-kernels/interpreter-kernel base-ir base-abi)
        render (clojure.core/fn [k]
                 (let [p (pool/voice-pool runtime k)
                       block (render-block channels 4)]
                   (pool/set-voice-lane!
                    p 0 (symbol "amount") (js/Float32Array. #js [1.0 2.0 3.0 4.0]))
                   (pool/set-voice-lane!
                    p 1 (symbol "amount") (js/Float32Array. #js [10.0 10.0 10.0 10.0]))
                   (pool/note-on! p 60 1.0)
                   (pool/note-on! p 64 1.0)
                   (pool/render! p block 4 48000.0)
                   (block->vectors block channels)))
        actual (render kernel)
        expected (render oracle)]
    (require! (= actual expected)
              (str name " drifted from the interpreter on a per-voice lane: "
                   (pr-str actual) " vs " (pr-str expected)))
    (require! (= [22.0 24.0 26.0 28.0] (first actual))
              (str name " should read each slot's own slice of the lane: "
                   (pr-str actual)))
    {:name name
     :passed? true
     :detail "each fused slot read its own slice of the one lane region"}))

(defn- javascript-fused-lane-test
  "The JavaScript host over a fused pool whose voices are automated per voice."
  []
  (-> (js/Promise.all
       #js [(fetch-edn "/omkamra/dsp/harness/testbed/fused-lane-bundle")
            (response-text "/omkamra/dsp/harness/testbed/fused-lane-source")])
      (.then
       (clojure.core/fn [[bundle source]]
         (let [run (clojure.core/fn [module]
                     (let [abi (:abi bundle)
                           kernel (js-kernels/js-kernel
                                   (gobj/get module "createKernel") abi
                                   {:precision (:precision bundle)
                                    :mapping (fusion/runtime-mapping
                                              (:controls abi) (:fusion bundle))})]
                       (check-fused-lane
                        "JavaScript fused lane" (:runtime bundle) (:base-abi bundle)
                        (reader/read-string (:base-ir bundle))
                        (or (get-in abi [:channels :count]) 1)
                        kernel)))]
           (-> (browser-host/import-module! source)
               (.then run)))))))

(defn- wasm-fused-lane-test
  "The Wasm host over a fused pool whose voices are automated per voice."
  []
  (-> (fetch-edn "/omkamra/dsp/harness/testbed/fused-lane-bundle?target=wasm")
      (.then
       (clojure.core/fn [bundle]
         (-> (browser-host/assemble-wasm! (:wat bundle))
             (.then
              (clojure.core/fn [bytes]
                (let [module (js/WebAssembly.Module. bytes)
                      abi (:abi bundle)
                      kernel (wasm-kernels/wasm-kernel
                              module abi (:memory bundle)
                              {:precision (:precision bundle)
                               :mapping (fusion/runtime-mapping
                                         (:controls abi) (:fusion bundle))})]
                  (check-fused-lane
                   "Wasm fused lane" (:runtime bundle) (:base-abi bundle)
                   (reader/read-string (:base-ir bundle))
                   (or (get-in abi [:channels :count]) 1)
                   kernel)))))))))

(defn- refusal-error-data
  "The `ex-data` of what `f` throws, or `::no-throw`."
  [f]
  (try
    (f)
    ::no-throw
    (catch :default failure
      (let [data (ex-data failure)]
        (if (map? data) data {:unclassified-host-error (str (type failure))})))))

(def ^:private page-refusal-stages
  "The refusal stages a page can reach from data alone.

  The table holds the definitions themselves, so the page links and compiles them
  with the compiler compiled into it — the same pipeline the equivalence check
  uses. `:backend` is not here (it means replacing a backend with a broken one)
  and `:memory` is not either (its refusal is the artifact's own bounds check,
  which the page would have to drive through a host); the check reports how many
  refusals it did not run rather than passing quietly without them."
  #{:source :link :compile :ir :event :matrix :synth})

(defn- run-page-refusal
  "Reach one refusal the way its stage is reached, in this page."
  [{:keys [stage input]}]
  (case stage
    :source (refusal-error-data
             (clojure.core/fn []
               (source/evaluate (:source input) {:definition (:definition input)})))
    :link (refusal-error-data
           (clojure.core/fn []
             (dsp/link (:definition input) (select-keys input [:definitions]))))
    :compile (refusal-error-data
              (clojure.core/fn []
                (dsp/compile (:definition input) (:options input))))
    :ir (refusal-error-data
         (clojure.core/fn [] (ir/validate-runtime-policy! (:form input))))
    :event (refusal-error-data
            (clojure.core/fn [] (event/validate-event (:event input))))
    :matrix (refusal-error-data
             (clojure.core/fn [] (modulation/normalize-matrix (:matrix input))))
    :synth (refusal-error-data
            (clojure.core/fn [] (synth/normalize-description (:description input))))
    (throw (js/Error. (str "a refusal stage this page cannot reach: " stage)))))

(defn- page-refusal-mismatch
  "What is wrong with one refusal's answer here, or nil.

  The three questions `tests/refusals.clj` asks, in the same order: did it refuse
  at all, is it the kind written down, and does it carry the context written down.
  An `:unclassified?` entry asks the third only, and asks that the kind be absent."
  [refusal]
  (let [data (run-page-refusal refusal)
        id (:id refusal)]
    (cond
      (= data ::no-throw)
      (str id ": nothing was refused")

      (:unclassified? refusal)
      ;; The taxonomy is the authority on what counts as classified, not the
      ;; presence of the key: a stage that carried a made-up kind would be a
      ;; worse bug than one that carried none.
      (when (error/classified? data)
        (str id ": expected nothing classified, got " (:dsp/error data)))

      (not= (:kind refusal) (:dsp/error data))
      (str id ": expected " (:kind refusal) ", got " (pr-str data))

      :else
      (let [wrong (into {}
                        (remove (clojure.core/fn [[key value]]
                                  (compare/matches? (get data key) value)))
                        (:context refusal))]
        (when (seq wrong)
          (str id ": context " (pr-str wrong) " (error data: " (pr-str data) ")"))))))

(defn- selected-refusals
  "The refusals a selection names, and the ones this page can run.

  All of them when the selection names the check; otherwise the ones whose id it
  names, so `:only [\"refuse-link-cycle\"]` runs that entry through the same
  runner. Empty means the check does not run at all — which is what makes a
  selection that named nothing visible rather than a green nothing."
  [selection]
  (filterv (clojure.core/fn [refusal]
             (and (page-refusal-stages (:stage refusal))
                  (or (selected? selection "refusals")
                      (selected? selection (str (:id refusal))))))
           vectors/refusals))

(defn- refusals-test
  "Every refusal the page can reach, refused exactly as the shared table says (P16).

  The table is `omkamra.dsp.harness.vectors/refusals`, compiled into both worlds,
  and the JVM's `tests/refusals.clj` runs the same entries: a malformed source
  arrives as `:sci-error` here as there, and a malformed descriptor, an unclearable
  dependency, a cycle, a capability a target lacks, an option it does not serve, an
  unsafe path, and the three domain kinds are all refused by the page's own copy of
  the pipeline. This replaces the narrower source-error check it grew out of: those
  two cases are the table's first two entries.

  One row per refusal, so a failure names the refusal rather than the check, and so
  a selection that named a refusal id has something to match. Every row is built
  before any is reported: one refusal answering wrongly must not hide the rest."
  [reachable]
  (let [name "refusals"
        rows (mapv (clojure.core/fn [refusal]
                     (let [mismatch (page-refusal-mismatch refusal)]
                       {:case (:id refusal)
                        :stage (:stage refusal)
                        :passed? (nil? mismatch)
                        :detail mismatch}))
                   reachable)
        failed (filterv (complement :passed?) rows)
        skipped (- (count vectors/refusals)
                   (count (filterv (clojure.core/fn [refusal]
                                     (page-refusal-stages (:stage refusal)))
                                   vectors/refusals)))]
    (-> (js/Promise.resolve nil)
        (.then
         (clojure.core/fn []
           {:name name
            :passed? (empty? failed)
            :cases rows
            :detail (if (empty? failed)
                      (str (count rows) " refusals refused as documented, over "
                           (count (distinct (map :stage reachable))) " stages; "
                           skipped " are JVM-only")
                      (str (count failed) " of " (count rows) " answered wrongly; first: "
                           (:detail (first failed))))}))
        (.catch (clojure.core/fn [error]
                  {:name name
                   :passed? false
                   :cases rows
                   :detail (or (.-message error) (str error))})))))

(defn- run-suite!
  ([summary results-list] (run-suite! summary results-list nil))
  ([summary results-list selection]
   (render-results! summary results-list [])
   (-> (js/Promise.resolve [])
       (.then (fn [_]
                (let [cases (matrix-cases selection "shared process matrix"
                                          (filterv process-case? catalog/cases))]
                  (if (seq cases)
                    (run-process-matrix! cases)
                    (js/Promise.resolve [])))))
       (.then (fn [process-results]
                ;; The catalog's function cases plus the vectors' one function
                ;; case: the exact `float->int` table, whose return type is an
                ;; int and so cannot be a process vector (a process port is
                ;; floats). Selecting it by name still runs the whole matrix.
                (let [cases (matrix-cases selection "shared function matrix"
                                          (filterv catalog/function-case?
                                                   (into (vec catalog/all-cases)
                                                         vectors/vector-cases)))]
                  (-> (if (seq cases)
                        (run-function-matrix! cases)
                        (js/Promise.resolve []))
                      (.then (fn [function-results]
                               (into process-results function-results)))))))
       (.then (fn [matrix-results]
                (let [cases (matrix-cases selection "operator vectors" vectors/cases)]
                  (-> (if (seq cases)
                        (run-vector-matrix! cases)
                        (js/Promise.resolve []))
                      (.then (fn [vector-results]
                               (into matrix-results vector-results)))))))
       (.then (fn [matrix-results]
                (render-results! summary results-list matrix-results)
                matrix-results))
       (.then (fn [matrix-results]
                (run-promise-sequence
                 summary results-list matrix-results
                 (filter
                  identity
                  [;; The compiler equivalence check: the page compiles the
                   ;; catalog with the compiler compiled into it and compares
                   ;; with what the JVM compiled (P13, D79).
                   (when (selected? selection "compiler equivalence")
                     (fn [] (-> (equivalence/check!) (.then (fn [r] [r])))))
                   ;; The source equivalence check: the page compiles DSP source
                   ;; strings with SCI and compares with the JVM's own reader and
                   ;; macros (P13d).
                   (when (selected? selection "source equivalence")
                     (fn [] (-> (equivalence/source-check!) (.then (fn [r] [r])))))
                   (let [refusals (selected-refusals selection)]
                     (when (seq refusals)
                       (fn [] (-> (refusals-test refusals)
                                  (.then (clojure.core/fn [r] [r]))))))
                   ;; The reference instrument: the large, real case. The page
                   ;; compiles its *own* capture of the voice — the one Shadow
                   ;; compiled from `dsp/defn` — and the bus definition the JVM
                   ;; folded, and compares with the JVM's own compile (P13d).
                   (when (selected? selection "reference instrument equivalence")
                     (fn [] (-> (equivalence/check-definitions!
                                 "reference instrument equivalence"
                                 "/omkamra/dsp/harness/testbed/reference-instrument"
                                 reference-synth/definitions)
                                (.then (fn [r] [r])))))
                   ;; The number-formatting check: the page spells a sweep of
                   ;; floats and compares with the JVM's own spelling (P13b).
                   (when (selected? selection "number formatting")
                     (fn [] (-> (formatting/check!) (.then (fn [r] [r])))))
                   (when (selected? selection "JavaScript pool host")
                     (fn [] (-> (javascript-pool-test) (.then (fn [r] [r])))))
                   (when (selected? selection "Wasm pool host")
                     (fn [] (-> (wasm-pool-test) (.then (fn [r] [r])))))
                   (when (selected? selection "JavaScript browser host assembly")
                     (fn [] (-> (browser-host-assembly-test :js)
                                (.then (fn [r] [r])))))
                   (when (selected? selection "Wasm browser host assembly")
                     (fn [] (-> (browser-host-assembly-test :wasm)
                                (.then (fn [r] [r])))))
                   (when (selected? selection "JavaScript lane delivery")
                     (fn [] (-> (javascript-lane-test) (.then (fn [r] [r])))))
                   (when (selected? selection "Wasm lane delivery")
                     (fn [] (-> (wasm-lane-test) (.then (fn [r] [r])))))
;; A lane beside a per-channel source (`:bend`) is a curve per channel, not per
;; voice or for the pool (H3): the pool keeps its own copy and delivers the curve
;; of the channel a voice is on, including when a voice moves.

                   (when (selected? selection "JavaScript channel lane")
                     (fn [] (-> (javascript-channel-lane-test)
                                (.then (fn [r] [r])))))
                   (when (selected? selection "Wasm channel lane")
                     (fn [] (-> (wasm-channel-lane-test)
                                (.then (fn [r] [r])))))
                   (when (selected? selection "JavaScript voice lane delivery")
                     (fn [] (-> (javascript-voice-lane-test)
                                (.then (fn [r] [r])))))
                   (when (selected? selection "Wasm voice lane delivery")
                     (fn [] (-> (wasm-voice-lane-test)
                                (.then (fn [r] [r])))))
                   (when (selected? selection "JavaScript fused pool")
                     (fn [] (-> (javascript-fused-pool-test)
                                (.then (fn [r] [r])))))
                   (when (selected? selection "Wasm fused pool")
                     (fn [] (-> (wasm-fused-pool-test)
                                (.then (fn [r] [r])))))
                   ;; The pool itself, inside an AudioWorklet (H1, D123): the
                   ;; `:esm` module is served to the scope, which renders it with
                   ;; the interpreter, a JavaScript kernel, and a Wasm one.
                   (when (selected? selection "pool worklet")
                     (fn [] (-> (pool-worklet-test)
                                (.then (fn [r] [r])))))
                   ;; 5b: notes at frames no boundary falls on, under the
                   ;; per-artifact shim that gives the node AudioWorklet
                   ;; parameters.
                   (when (selected? selection "pool worklet events")
                     (fn [] (-> (pool-event-test)
                                (.then (fn [r] [r])))))
                   ;; 5c: a *planar* artifact split at its events' exact frames,
                   ;; and a lane curve the fragments of a block consume.
                   (when (selected? selection "pool worklet planar split")
                     (fn [] (-> (pool-split-test)
                                (.then (fn [r] [r])))))
                   ;; C6: a curve in every scope the pool delivers (per-voice,
                   ;; shared, per-channel) and a shared control, plus tail-aware
                   ;; freeing from the voice's own `:activity`.
                   (when (selected? selection "pool worklet regions")
                     (fn [] (-> (pool-region-test)
                                (.then (fn [r] [r])))))
                   ;; C6: the lifecycle messages, asked at an exact suspend frame
                   ;; because an offline render's message loop stops with it.
                   (when (selected? selection "pool worklet lifecycle")
                     (fn [] (-> (pool-lifecycle-test)
                                (.then (fn [r] [r])))))
                   ;; Follow-up 1.1/1.3: the transferred MessagePort, and no
                   ;; periodic reports on a default node.
                   (when (selected? selection "pool worklet connect")
                     (fn [] (-> (pool-connect-test)
                                (.then (fn [r] [r])))))
                   ;; Follow-up 1.4: a failed pool constructor answers `status`.
                   (when (selected? selection "pool worklet status")
                     (fn [] (-> (pool-status-error-test)
                                (.then (fn [r] [r])))))
                   ;; Follow-up 2.2: a lane published past the runtime's budget
                   ;; is a counted drop, not a message on the audio thread.
                   (when (selected? selection "pool worklet lane budget")
                     (fn [] (-> (pool-lane-budget-test)
                                (.then (fn [r] [r])))))
;; A fused pool whose slots have no state at all (H4): each slot owns an empty
;; call partition, so it is an identity and a reset is a no-op.

                   (when (selected? selection "JavaScript stateless fused pool")
                     (fn [] (-> (javascript-stateless-fused-test)
                                (.then (fn [r] [r])))))
                   (when (selected? selection "Wasm stateless fused pool")
                     (fn [] (-> (wasm-stateless-fused-test)
                                (.then (fn [r] [r])))))
;; A fused pool whose voices are automated apart (F4). A lane is per voice, so
;; every slot of a fused entry has to read its own slice of the one lane region:
;; two different curves make a kernel that gave every slot the same slice render
;; their sum instead, which is a wrong block rather than a missing one.

                   (when (selected? selection "JavaScript fused lane")
                     (fn [] (-> (javascript-fused-lane-test)
                                (.then (fn [r] [r])))))
                   (when (selected? selection "Wasm fused lane")
                     (fn [] (-> (wasm-fused-lane-test)
                                (.then (fn [r] [r])))))
                   (when (selected? selection "JavaScript fused reference voice")
                     (fn [] (-> (javascript-fused-reference-test)
                                (.then (fn [r] [r])))))
                   (when (selected? selection "Wasm fused reference voice")
                     (fn [] (-> (wasm-fused-reference-test)
                                (.then (fn [r] [r])))))
                   (when (selected? selection "JavaScript fused instrument")
                     (fn [] (-> (javascript-fused-instrument-test)
                                (.then (fn [r] [r])))))
                   (when (selected? selection "Wasm fused instrument")
                     (fn [] (-> (wasm-fused-instrument-test)
                                (.then (fn [r] [r])))))
                   (when (selected? selection "JavaScript shared parameter")
                     (fn [] (-> (javascript-shared-test)
                                (.then (fn [r] [r])))))
                   (when (selected? selection "Wasm shared parameter")
                     (fn [] (-> (wasm-shared-test)
                                (.then (fn [r] [r])))))
                   (when (selected? selection "JavaScript containment")
                     (fn [] (-> (javascript-containment-test) (.then (fn [r] [r])))))
                   (when (selected? selection "Wasm containment")
                     (fn [] (-> (wasm-containment-test) (.then (fn [r] [r])))))
                   (when (selected? selection "JavaScript instrument host")
                     (fn [] (-> (javascript-instrument-test) (.then (fn [r] [r])))))
                   (when (selected? selection "Wasm instrument host")
                     (fn [] (-> (wasm-instrument-test) (.then (fn [r] [r])))))
                   (when (selected? selection "JavaScript instrument compilation")
                     (fn [] (-> (browser-instrument-compilation-test :js)
                                (.then (fn [r] [r])))))
                   (when (selected? selection "Wasm instrument compilation")
                     (fn [] (-> (browser-instrument-compilation-test :wasm)
                                (.then (fn [r] [r])))))
;; The post-mix chain's own regions (H2): the chain is one processor run once
;; per channel, so its lane and shared regions are instrument-level, written once
;; and read by the one instance.

                   (when (selected? selection "JavaScript post-mix")
                     (fn [] (javascript-bus-region-test)))
                   (when (selected? selection "Wasm post-mix")
                     (fn [] (wasm-bus-region-test)))
                   ;; Bug 2's browser half: a Wasm bus kernel's initial `reset`.
                   (when (selected? selection "Wasm bus kernel initial state")
                     (fn [] (-> (wasm-bus-initial-state-test)
                                (.then (fn [r] [r])))))
                   (when (selected? selection "WAT bounded-loop module")
                     (fn [] (-> (bounded-loop-wasm-test) (.then (fn [r] [r])))))
                   (when (selected? selection "Wasm sin lookup table")
                     (fn [] (-> (wasm-table-test) (.then (fn [r] [r])))))
                   (when (selected? selection "Wasm lookup table cos")
                     (fn [] (-> (wasm-table-cos-accuracy-test) (.then (fn [r] [r])))))
                   (when (selected? selection "offline process runner")
                     (fn [] (offline-runner-tests)))
                   (when (selected? selection "JavaScript external data buffers")
                     (fn [] (-> (data-buffer-target-test :js) (.then (fn [r] [r])))))
                   (when (selected? selection "Wasm external data buffers")
                     (fn [] (-> (data-buffer-target-test :wasm) (.then (fn [r] [r])))))
                   (when (selected? selection "JavaScript struct-typed data region")
                     (fn [] (-> (struct-data-target-test :js) (.then (fn [r] [r])))))
                   (when (selected? selection "Wasm struct-typed data region")
                     (fn [] (-> (struct-data-target-test :wasm) (.then (fn [r] [r])))))
                   (when (selected? selection "JavaScript telemetry slots")
                     (fn [] (telemetry-tests :js)))
                   (when (selected? selection "Wasm telemetry slots")
                     (fn [] (telemetry-tests :wasm)))
                   (when (selected? selection "JavaScript block mode")
                     (fn [] (-> (block-target-test :js) (.then (fn [r] [r])))))
                   (when (selected? selection "Wasm block mode")
                     (fn [] (-> (block-target-test :wasm) (.then (fn [r] [r])))))
                   (when (selected? selection "JavaScript shared data callee")
                     (fn [] (-> (sharing-target-test :js) (.then (fn [r] [r])))))
                   (when (selected? selection "Wasm shared data callee")
                     (fn [] (-> (sharing-target-test :wasm) (.then (fn [r] [r])))))
                   (when (selected? selection "JavaScript record parameter state")
                     (fn [] (-> (shared-state-target-test :js) (.then (fn [r] [r])))))
                   (when (selected? selection "Wasm record parameter state")
                     (fn [] (-> (shared-state-target-test :wasm) (.then (fn [r] [r])))))
                   (when (selected? selection "Wasm data growth")
                     (fn [] (-> (wasm-growth-target-test) (.then (fn [r] [r])))))
                   (when (selected? selection "Wasm data survives growth and reset")
                     (fn [] (-> (wasm-refresh-target-test) (.then (fn [r] [r])))))
                   (when (selected? selection "Wasm data out-of-memory")
                     (fn [] (js/Promise.resolve [(wasm-out-of-memory-target-test)])))
                   (when (selected? selection "instance independence")
                     (fn [] (instance-independence-tests)))
                   (when (selected? selection "sample-accurate scheduling")
                     (fn [] (schedule-invariance-tests)))
                   (when (selected? selection "worker event transport")
                     (fn [] (-> (transport-test) (.then (fn [r] [r])))))
                   ;; Bug 3's browser half: the JavaScript adapter's `status`
                   ;; honesty and the event set `reset` has to clear.
                   (when (selected? selection "JavaScript worklet status")
                     (fn [] (-> (javascript-worklet-status-and-reset-test)
                                (.then (fn [r] [r])))))
                   ;; Follow-up 2.2: the shim's declared AudioParam range and the
                   ;; JavaScript adapter's init/destroy lifecycle.
                   (when (selected? selection "JavaScript worklet parameters and lifecycle")
                     (fn [] (-> (javascript-worklet-parameters-and-lifecycle-test)
                                (.then (fn [r] [r])))))
                   ;; Follow-up 2.4: the opt-in `:native` conversion executes on
                   ;; the JavaScript host (the Wasm host serves no function).
                   (when (selected? selection "JavaScript native float->int")
                     (fn [] (-> (native-conversion-js-test)
                                (.then (fn [r] [r])))))
                   ;; Follow-up 2.4: a stereo node's events are split per
                   ;; channel, not only on a mono node.
                   (when (selected? selection "JavaScript stereo event splitting")
                     (fn [] (-> (stereo-events-test)
                                (.then (fn [r] [r])))))
                   ;; Follow-up 1.5: a disconnected input must not crash event
                   ;; splitting.
                   (when (selected? selection "JavaScript worklet disconnected input")
                     (fn [] (-> (js-disconnected-input-check)
                                (.then (fn [r] [r])))))
                   ;; Follow-up 1.6: a failed Wasm constructor answers `status`.
                   (when (selected? selection "Wasm worklet status")
                     (fn [] (-> (wasm-status-error-test)
                                (.then (fn [r] [r])))))
                   (when (selected? selection "worklet event splitting with an input")
                     (fn [] (-> (gain-events-test) (.then (fn [r] [r])))))
                   ;; Name each check specifically: with one shared needle,
                   ;; selecting the Wasm test also ran the JavaScript one
                   ;; (CURRENT_STATUS bug 19).
                   (when (selected? selection "JavaScript fused worklet")
                     (fn [] (-> (javascript-fused-worklet-test)
                                (.then (fn [r] [r])))))
                   (when (selected? selection "Wasm fused worklet")
                     (fn [] (-> (wasm-fused-worklet-test)
                                (.then (fn [r] [r])))))
                   (when (selected? selection "AudioWorklet")
                     (fn [] (-> (audio-worklet-test :f32)
                                (.then (fn [a]
                                         (-> (audio-worklet-test :f64)
                                             (.then (fn [b] [a b]))))))))]))))
       (.then (fn [results]
                (if (selected? selection "AudioWorklet")
                  (-> (wasm-worklet-step :f32 results)
                      (.then (clojure.core/fn [r] (wasm-worklet-step :f64 r))))
                  (js/Promise.resolve results))))
       (.then (fn [results]
                (let [results (if (empty? (or selection []))
                                results
                                (filterv (clojure.core/fn [result]
                                           (or (not (:passed? result))
                                               (selected-result? selection result)))
                                         results))
                      unmatched (unmatched-needles selection results)]
                  (render-results! summary results-list results)
                  (cond-> results
                    (seq unmatched)
                    (conj {:name "selection"
                           :passed? false
                           ;; The needles as data, not only as prose: a needle that
                           ;; is wrong has to be visible as a value.
                           ;; Deliberately no list of check names here: this page
                           ;; builds each check only when the selection asks for it,
                           ;; so a stray needle leaves nothing to list — an empty
                           ;; vocabulary would be worse than none. `check-names`
                           ;; reads the vocabulary off any run that selected
                           ;; something.
                           :needles unmatched
                           :detail (str "no check or case matched: " (pr-str unmatched)
                                        " (a needle matches a check name or a"
                                        " catalog case id)")})))))
       (.catch (fn [error]
                 (let [failure {:name "browser suite"
                                :passed? false
                                :detail (or (.-message error) (str error))}
                       results (conj (or @last-results []) failure)]
                   (render-results! summary results-list results)
                   results))))))

(defn run-conformance!
  "Run the browser conformance suite and resolve a structured result.

  With no argument every check runs. An optional `selection`, a collection of
  name substrings (`\"instrument\"`, `\"Wasm pool host\"`), runs and returns
  only the checks whose name matches, so a single check can be iterated on
  without paying for the rest of the suite. A bare string is accepted as one
  needle: a string is seqable, so treating it as a collection would silently
  select one needle per *character* (`DSP-T13`).

  Safe to call from `cljs-eval` or from a Playwright driver such as
  `omkamra.dsp.harness.browser`.  The result is `{:passed? :passed :total :results}`;
  each entry carries `:name`, `:passed?`, `:detail`, and, for the shared
  matrices, `:targets` and a per-case `:cases` breakdown."
  ([] (run-conformance! nil))
  ([selection]
   (reset! last-results nil)
   (let [selection (when (some? selection)
                     (let [selection (js->clj selection)]
                       (cond
                         (string? selection) [selection]
                         (seq selection) (mapv str selection)
                         :else nil)))
         summary (make-element "strong")
         results-list (make-element "ul")]
     (-> (run-suite! summary results-list selection)
         (.then
          (clojure.core/fn [results]
            (clj->js
             {:passed? (every? :passed? results)
              :passed (count (filter :passed? results))
              :total (count results)
              :results (mapv (clojure.core/fn [result]
                               (clj->js (select-keys
                                         result [:name :passed? :detail :targets :cases
                                                 :case-count :case-failures
                                                 :needles])))
                             results)})))))))

;; ---------------------------------------------------------------------------
;; Budget probes
;; ---------------------------------------------------------------------------

;; What `omkamra.dsp.harness.bench` holds a browser target to, measured here
;; because the JVM cannot reach a browser kernel at all (`D116`: measured in the
;; browser, never through Node). Three numbers are reported by the page itself --
;; how long a block took, how many it did per second, and how many blocks a
;; measured round ran -- and the fourth, the allocation, is taken from *outside*
;; the page: a page cannot read what it allocated, so `harness.cdp` measures the
;; heap across a call to `budget-run` below, and this side only makes sure the
;; call is one the kernel would recognize.

(def ^:private budget-frames
  "A fallback block length, for a plan whose own invocation does not say.

  The staged buffers are sized from the plan's `:frames`, so the sensor measures
  the block the case actually asks for; this is only what to use if that is
  missing."
  128)

(def ^:private budget-warmup-blocks
  "Blocks rendered before a timing measurement, so it reports what a settled JIT
  does rather than what the first block did (`D119`)."
  2000)

(def ^:private budget-stages
  "The staged render loops, keyed by `[target case]`, built on first use.

  Staged rather than built per call, and that is the point of the word: every
  buffer the kernel needs is allocated once, so a measurement sees the kernel's
  own allocation and not the harness's. The case is part of the key because the
  caller owns it -- the JVM's sensor names the case the browser one has to render,
  and passing it in rather than repeating it here is what keeps the two from
  drifting apart."
  (atom {}))

(defn- budget-plan-frames
  "The frame count the plan's own process invocation asks for."
  [plan]
  (long (or (:frames (first (filter #(= "process" (:op %)) (:invocations plan))))
            budget-frames)))

(defn- budget-js-stage
  "A staged JavaScript render loop for `case-name`."
  [case-name]
  (let [query (str "?case=" case-name "&precision=f32")
        source-url (str "/omkamra/dsp/harness/testbed/source" query)
        plan-url (str "/omkamra/dsp/harness/testbed/plan" query)]
    (-> (js/Promise.all #js [(response-text source-url) (fetch-json plan-url)])
        (.then
         (clojure.core/fn [[source plan]]
           (-> (browser-host/import-module! source)
               (.then
                (clojure.core/fn [module]
                  (let [kernel ((gobj/get module "createKernel"))
                        reset (gobj/get kernel "reset")
                        process (gobj/get kernel "process")
                        frames (budget-plan-frames plan)
                        input (real-array :f32 (repeat frames 0.5))
                        output (real-array :f32 (repeat frames 0.0))
                        controls (decode-values (:controls plan))
                          ;; The kernel's ABI, staged once: input, output, frames,
                          ;; sample rate, controls.
                        args (to-array (concat [input output frames
                                                catalog/sample-rate]
                                               controls))]
                    (.call reset kernel)
                    {:run (clojure.core/fn [blocks]
                            (dotimes [_ blocks] (.apply process kernel args)))})))))))))

(defn- budget-wasm-stage
  "A staged Wasm render loop for `case-name`.

  The kernel writes into linear memory, so the staged arguments are the two region
  offsets -- read from the module's own metadata (`P12`), never repeated here --
  and the input region is filled once."
  [case-name]
  (let [query (str "?case=" case-name "&precision=f32")
        plan-url (str "/omkamra/dsp/harness/testbed/plan" query)
        wat-url (str "/omkamra/dsp/harness/testbed/wasm-source" query)
        metadata-url (str "/omkamra/dsp/harness/testbed/wasm-metadata" query)]
    (-> (js/Promise.all #js [(fetch-json plan-url) (response-text wat-url)
                             (fetch-json metadata-url)])
        (.then
         (clojure.core/fn [[plan wat metadata]]
           (-> (browser-host/assemble-wasm! wat)
               (.then
                (clojure.core/fn [bytes]
                  (-> (js/WebAssembly.instantiate bytes)
                      (.then
                       (clojure.core/fn [result]
                         (let [exports (.-exports (.-instance result))
                               memory (gobj/get exports "memory")
                               reset (gobj/get exports "reset")
                               process (gobj/get exports "process")
                               frames (budget-plan-frames plan)
                               input-offset (region-offset metadata :input)
                               output-offset (region-offset metadata :output)
                               input (js/Float32Array.
                                      (.-buffer memory) input-offset (max 1 frames))
                               controls (decode-values (:controls plan))
                               args (to-array (concat [input-offset output-offset frames
                                                       catalog/sample-rate]
                                                      controls))]
                           (.fill input 0.5)
                           (.call reset nil)
                           {:run (clojure.core/fn [blocks]
                                   (dotimes [_ blocks]
                                     (.apply process nil args)))}))))))))))))

(defn- budget-stage!
  "The staged loop for `target` and `case-name`, built once and remembered."
  [target case-name]
  (if-let [stage (get @budget-stages [target case-name])]
    (js/Promise.resolve stage)
    (-> (case target
          "wasm" (budget-wasm-stage case-name)
          (budget-js-stage case-name))
        (.then (clojure.core/fn [stage]
                 (swap! budget-stages assoc [target case-name] stage)
                 stage)))))

(defn budget-run
  "Run `blocks` blocks of `case-name`'s staged loop on `target`, and return nil.

  The driver wraps this call in a CDP heap measurement -- `omkamra.dsp.harness.cdp`
  -- so it returns nothing: what a caller wants to know about this call is what it
  *allocated*, which is the one thing the page cannot see. Zero blocks is the
  instrument's own floor, measured in the same run rather than assumed."
  [target case-name blocks]
  (let [blocks (long blocks)]
    (-> (budget-stage! target case-name)
        (.then (clojure.core/fn [stage]
                 ((:run stage) blocks)
                 nil)))))

(defn budget-time
  "Time `blocks` blocks of `target`'s staged loop.

  Timed in the page with `performance.now`, because the page is the browser
  (`D116`). The warmup is the page's own (`budget-warmup-blocks`), so both sides
  of the comparison a budget makes are the page's count. Sequencing is the
  caller's business: a timing arm run beside another browser arm measures
  contention, and the driver takes this before it starts a conformance run
  rather than during one."
  [target case-name blocks]
  (-> (budget-stage! target case-name)
      (.then
       (clojure.core/fn [stage]
         (let [run (:run stage)
               blocks (long blocks)]
           (run (long budget-warmup-blocks))
           (let [started (js/performance.now)
                 _ (run blocks)
                 elapsed (- (js/performance.now) started)]
             (js-obj "blocks" blocks
                     "total-ms" elapsed
                     "latency-ms" (/ elapsed blocks)
                     "throughput-per-second" (/ (* 1000.0 blocks) elapsed))))))))

;; ---------------------------------------------------------------------------
;; The adapter on the main thread
;; ---------------------------------------------------------------------------

;; `PLAN.md` §7's runtime zero-allocation check. The subject is the *adapter's*
;; `process()` -- the code that runs on the audio thread -- and the measurement is
;; taken from outside the page (`omkamra.dsp.harness.cdp`), because a page cannot
;; read what it allocated.
;;
;; A `process()` that allocates does so in an `AudioWorkletGlobalScope`, a
;; separate V8 isolate the page's heap reading does not cover. Chromium announces
;; that scope over CDP (`Target.setAutoAttach`), and the announcement is not
;; addressable through Playwright's session (see `harness.cdp`), so the check is
;; taken the way §7 permits when the isolate cannot be reached: the same served
;; module, the same shim, the same processor options, run on the *main thread*.
;;
;; What that costs in fidelity is stated rather than hidden, and it is a shorter
;; list than it looks:
;;
;;   - the four globals the adapter reads from its scope -- `AudioWorkletProcessor`
;;     (for `this.port`), `sampleRate`, `currentFrame`, and `registerProcessor`
;;     (which the shim calls) -- are defined here for the duration of the harness
;;     and removed afterwards, so nothing else on the page sees them;
;;   - the callback's own `inputs`/`outputs`/`parameters` arrays are staged once
;;     and handed to every call, where Web Audio would build fresh ones per
;;     callback. That is deliberate and necessary: the harness must not allocate,
;;     or a measurement of the adapter would be a measurement of the harness;
;;   - everything else is the real thing. The base module is the one a worklet
;;     loads, the shim is the one `hosts.browser/registration-module` generates
;;     for that artifact, the options are its `processor-options`, and the kernel
;;     is the artifact's own compiled output.
;;
;; The R5 control is built in rather than described: `adapter-run-allocating` is
;; the same loop with one typed array per block, so a run reports both what the
;; adapter did and what the instrument reads when something *does* allocate.

(def ^:private adapter-harness-globals
  "The `AudioWorkletGlobalScope` surface the adapters read, saved before the
  harness defines it and put back after.

  A worklet scope has all four; a page has none of them. `AudioWorkletProcessor`
  is a stub whose instances carry a `port`, because that is what the adapter's
  constructor wires its error and event handling to."
  ["AudioWorkletProcessor" "sampleRate" "currentFrame" "registerProcessor"])

;; The page's own values for the four scope globals, until they are put back.
(defonce ^:private adapter-scope-saved (atom nil))

(defn- adapter-scope-on!
  "Define the four scope globals the adapter reads.

  Saved first, and put back by `adapter-scope-off!` when the measurement is over,
  so nothing else on the page runs with a worklet scope's globals defined."
  []
  (when-not @adapter-scope-saved
    (reset! adapter-scope-saved
            (mapv (fn [name] [name (aget js/globalThis name)]) adapter-harness-globals)))
  (set! (.-sampleRate js/globalThis) 44100)
  (set! (.-currentFrame js/globalThis) 0)
  ;; What the R5 control's allocations are retained by, so that not allocating
  ;; them is not an option.
  (set! (.-__omkamraHarnessSink js/globalThis) #js [])
  ;; A plain constructor function rather than a class: `extends` needs something
  ;; callable, and a `port` to post errors and events on is the whole of what the
  ;; adapter uses from its parent.
  (set! (.-AudioWorkletProcessor js/globalThis)
        (js/Function.
         (str "this.port = { postMessage: function () {}, onmessage: null,"
              " start: function () {}, close: function () {} };")))
  (set! (.-registerProcessor js/globalThis)
        (fn [_name processor-class]
          (set! (.-__omkamraHarnessProcessor js/globalThis) processor-class)))
  nil)

(defn adapter-scope-off
  "Put the page's own definitions of the scope globals back.

  Exported because the driver owns the lifetime: the adapter's `process()` reads
  `sampleRate` on every call, so the globals have to outlive the construction and
  the measurement, and it is the measurement's caller that knows when that is."
  []
  (when-let [saved @adapter-scope-saved]
    (doseq [[name value] saved]
      (aset js/globalThis name value))
    ;; Drop what the control retained, so a harness run leaves nothing behind.
    (set! (.-__omkamraHarnessSink js/globalThis) #js [])
    (reset! adapter-scope-saved nil))
  nil)

(def ^:private adapter-stages
  "The loaded adapter loops, keyed by `[target precision]`, built on first use.

  Built once for the same reason the budget loops are: the fetch, the assembly,
  the shim and the constructor are all work the measurement must not include."
  (atom {}))

(defn- adapter-build!
  "The shim source and processor options for an artifact, per target."
  [artifact target processor-name kernel-id base-name]
  (if (= :wasm target)
    (-> (browser-host/assemble-wasm! (:wat artifact))
        (.then (clojure.core/fn [bytes]
                 {:shim (browser-host/registration-module
                         artifact {:base-name base-name
                                   :processor-name processor-name})
                  :options (browser-host/processor-options artifact
                                                           {:wasm-bytes bytes})})))
    (js/Promise.resolve
     {:shim (browser-host/registration-module
             artifact {:base-name base-name
                       :processor-name processor-name
                       :kernel-id kernel-id
                       :kernel-source (:source artifact)})
      :options (browser-host/processor-options artifact {:kernel-id kernel-id})})))

(defn- adapter-load!
  "Load the base adapter and the shim as modules and construct the processor.

  Returns a promise of `{:processor processor}`. The scope globals stay defined
  while the returned processor runs -- its `process()` reads `sampleRate` -- so
  the caller puts them back with `adapter-scope-off` when it is done."
  [base-source {:keys [shim options]}]
  (let [_ (adapter-scope-on!)]
    ;; Two imports in order, not `import-modules!`: the shim subclasses the base
    ;; class at module-evaluation time, so the base must be evaluated first.
    (-> (browser-host/import-module! base-source)
        (.then (clojure.core/fn [_] (browser-host/import-module! shim)))
        (.then
         (clojure.core/fn [_]
           (let [processor-class (.-__omkamraHarnessProcessor js/globalThis)]
             (when-not processor-class
               (throw (js/Error. "the registration shim registered no processor")))
             ;; `new`, through `Reflect` because the class is a value here and
             ;; `js*` interpolation splices source names rather than emitted ones
             ;; (`T18`).
             {:processor (js/Reflect.construct
                          processor-class
                          #js [#js {:processorOptions options}])}))))))

(defn- adapter-loop
  "The staged `process()` loop for `processor`, over `channels` output channels
  and `input-channels` input ones.

  Every array is built once. `parameters` is an empty object, which is what makes
  the adapter read each control's *default* -- the path a k-rate parameter with no
  automation takes in a real node.

  Both loops **return the first output sample after the run**, and that is not a
  convenience: a loop whose result nothing ever reads is a loop V8 may delete
  outright, and a measurement of a deleted loop reports nothing and looks exactly
  like a measurement of a clean one. Returning the sample makes the kernel's writes
  observable; the driver uses it to say whether the loop ran at all."
  [processor channels input-channels]
  (let [frames 128
        inputs (into-array (map (fn [_] (js/Float32Array. frames))
                                (range (max 1 input-channels))))
        outputs (into-array (map (fn [_] (js/Float32Array. frames))
                                 (range (max 1 channels))))
        input-ports #js [inputs]
        output-ports #js [outputs]
        first-output (aget outputs 0)
        parameters (js-obj)]
    (doseq [channel (array-seq inputs)] (.fill channel 0.5))
    {:run (clojure.core/fn [blocks]
            (dotimes [_ (long blocks)]
              (.process processor input-ports output-ports parameters))
            (aget first-output 0))
     ;; The R5 control: the same loop with one typed array per block, *retained*
     ;; in a global sink. Retaining it is the whole point -- a scratch array whose
     ;; only use is a store V8 can see the end of is an array V8 does not allocate,
     ;; and the first version of this control measured 0.0096 bytes per block
     ;; because of exactly that.
     :run-allocating
     (clojure.core/fn [blocks]
       (let [sink (.-__omkamraHarnessSink js/globalThis)]
         (dotimes [i (long blocks)]
           (let [scratch (js/Float32Array. 4)]
             (aset scratch 0 i)
             (.push sink scratch)
             (.process processor input-ports output-ports parameters)))
         (aget first-output 0)))}))

;; ---------------------------------------------------------------------------
;; The runtime allocation counter
;; ---------------------------------------------------------------------------
;;
;; `harness.cdp/growth` reads `Runtime.getHeapUsage`, which is V8's heap and is
;; quantized to heap pages at this scale: the same render loop reads one page at
;; 10k blocks and the *same* page at 20k, so the per-block figure it yields is
;; `page/blocks`, not an allocation -- and it moves when the engine changes how
;; it pages, which is not a statement about the adapter. A sampling heap profiler
;; would attribute allocations by stack, but `chrome-headless-shell` answers
;; `HeapProfiler.startSampling` with an empty profile. So the render path is
;; counted directly instead: wrap the typed-array constructors and count the
;; `new`s while the loop runs. The count is exact and identical on every engine,
;; which is the property a browser upgrade cannot move.

(defonce ^:private allocation-count (atom 0))

(defn- counting-constructor
  "A `Proxy` on a constructor that increments `count` on every `new`."
  [original count]
  (js/Proxy. original
             #js {:construct (fn [target arguments _new-target]
                               (swap! count inc)
                               (js/Reflect.construct target arguments target))}))

(defn adapter-count-start
  "Wrap the typed-array constructors so a `new` inside the measured loop is
  counted, and reset the count to zero."
  []
  (reset! allocation-count 0)
  (set! (.-__omkamraSavedFloat32 js/globalThis) (aget js/globalThis "Float32Array"))
  (set! (.-__omkamraSavedFloat64 js/globalThis) (aget js/globalThis "Float64Array"))
  (aset js/globalThis "Float32Array"
        (counting-constructor (aget js/globalThis "Float32Array") allocation-count))
  (aset js/globalThis "Float64Array"
        (counting-constructor (aget js/globalThis "Float64Array") allocation-count))
  true)

(defn adapter-count-stop
  "Restore the typed-array constructors and return the `new`s counted since
  `adapter-count-start`."
  []
  (aset js/globalThis "Float32Array" (.-__omkamraSavedFloat32 js/globalThis))
  (aset js/globalThis "Float64Array" (.-__omkamraSavedFloat64 js/globalThis))
  (deref allocation-count))

(defn- adapter-stage!
  "The loaded adapter loop for `target` at `precision`, built once.

  `target` and `precision` arrive from the driver as strings and are keywords
  here: the maps that name a target's base adapter (`hosts.browser`'s) are keyed
  by keyword, so a string would look up nothing and quietly build a shim with an
  empty base name -- which is exactly what the first version of this did."
  [target precision]
  (let [target (keyword target)
        precision (keyword precision)]
    (if-let [stage (get @adapter-stages [target precision])]
      (js/Promise.resolve stage)
      (let [target-name (name target)
            precision-name (name precision)
            artifact-url (str "/omkamra/dsp/harness/testbed/worklet-artifact?target="
                              target-name "&precision=" precision-name)
            base-url (str "/omkamra/dsp/harness/testbed/worklet-base-" target-name)
            processor-name (str "omkamra-dsp-harness-" target-name "-" precision-name)
            kernel-id (str "__omkamra_dsp_harness_kernel_" target-name "_" precision-name)
            base-name (get browser-host/base-processor-globals target)
            staged
            (fn [artifact base-source]
              (-> (adapter-build! artifact target processor-name kernel-id base-name)
                  (.then
                   (fn [build]
                     (-> (adapter-load! base-source build)
                         (.then
                          (fn [{:keys [processor]}]
                            (let [channels (long (or (get-in (:abi artifact)
                                                             [:channels :count])
                                                     1))
                                  ;; The input's *channel* count, not the buffer
                                  ;; count: 0 for a generator, else per direction
                                  ;; (N6/R7e).
                                  input-channels (long
                                                  (or (get-in (:abi artifact)
                                                              [:inputs 0 :channels])
                                                      0))
                                  loop (adapter-loop processor channels input-channels)
                                  stage (assoc loop
                                               :target target
                                               :precision precision
                                               :channels channels
                                               :input-channels input-channels)]
                              (swap! adapter-stages assoc [target precision] stage)
                              stage))))))))]
        (-> (js/Promise.all #js [(fetch-edn artifact-url) (response-text base-url)])
            (.then (fn [[artifact base-source]] (staged artifact base-source))))))))

(defn worklet-probe
  "Start a real `AudioWorklet` with a trivial processor, and report its state.

  Not for its audio: an `AudioWorkletGlobalScope` exists while this promise
  resolves, which is what gives the driver's CDP attach attempt something to see.
  `PLAN.md` §7 asks for that mechanism to be *confirmed* rather than assumed, and
  this is what it is confirmed against. The context closes itself shortly after, so
  the probe leaves no running audio behind."
  []
  (let [source (str "class __OmkamraProbe extends AudioWorkletProcessor {"
                    " process () { return true; } }"
                    " registerProcessor('__omkamra-probe', __OmkamraProbe);")
        context (js/AudioContext.)]
    (-> (browser-host/add-module-text! context source)
        (.then
         (clojure.core/fn [_]
           (let [node (js/AudioWorkletNode. context "__omkamra-probe")]
             (.connect node (.-destination context))
             (js/setTimeout (clojure.core/fn [] (.close context)) 1500)
             (js-obj "state" (.-state context) "rate" (.-sampleRate context))))))))

(defn adapter-run
  "Run the adapter's `process()` `blocks` times on the main thread, and return nil.

  `target` is `\"js\"` or `\"wasm\"` and `precision` `\"f32\"` or `\"f64\"`: the
  artifact is the one a worklet would be installed from. The driver wraps this in
  a CDP heap measurement, so the number it returns is not the point -- what a
  caller wants to know is what it *allocated* -- but it is what says the loop ran:
  a kernel that rendered nothing would leave the output at zero, and a loop V8
  deleted would leave it untouched. Zero blocks is the instrument's floor,
  measured in the same run."
  [target precision blocks]
  (-> (adapter-stage! target precision)
      (.then (clojure.core/fn [stage] ((:run stage) (long blocks))))))

(defn adapter-run-allocating
  "The R5 control: `adapter-run`'s loop with one typed array per block.

  A zero-allocation check that cannot fail is not a check, and this is what says
  it can: the same adapter, the same staged arguments, one allocation added per
  block. A run reports both numbers."
  [target precision blocks]
  (-> (adapter-stage! target precision)
      (.then (clojure.core/fn [stage] ((:run-allocating stage) (long blocks))))))

(defn run-function-case-matrix!
  "Every function case, both precisions — a devtool entry point."
  []
  (-> (run-function-matrix! (filterv catalog/function-case? catalog/all-cases))
      (.then (fn [results]
               (clj->js {:passed? (every? :passed? results)
                         :results (mapv clj->js results)})))))

(defn init
  []
  (set! (.-innerHTML (.-body js/document)) "")
  (style! (.-body js/document) "fontFamily" "system-ui, sans-serif")
  (style! (.-body js/document) "lineHeight" "1.5")
  (style! (.-body js/document) "margin" "0")
  (let [main (make-element "main")
        heading (text! (make-element "h1") "omkamra.dsp browser testbed")
        intro (text! (make-element "p")
                     "Differential browser testbed: every shared case is compared against the portable reference interpreter compiled into this page, on JavaScript and Wasm.")
        button (text! (make-element "button") "Run checks")
        summary (make-element "strong")
        results-list (make-element "ul")]
    (style! button "padding" "8px 12px")
    (style! button "cursor" "pointer")
    (style! summary "display" "block")
    (style! summary "marginTop" "16px")
    (style! results-list "paddingLeft" "0")
    (style! results-list "listStyle" "none")
    (append! main heading)
    (append! main intro)
    (append! main button)
    (append! main summary)
    (append! main results-list)
    (append! (.-body js/document) main)
    (.addEventListener button "click" #(run-suite! summary results-list))
    (set! (.-omkamraDspTestbed js/window)
          #js {:runConformance run-conformance!
               :runFunctionCaseMatrix run-function-case-matrix!
               :benchConcurrency bench-concurrency
               ;; The budget probes `omkamra.dsp.harness.browser` drives: a
               ;; staged render loop for a case, and that loop's timing. The
               ;; case and the block count come from the driver, so the two
               ;; sides cannot measure different things.
               :budgetRun budget-run
               :budgetTime budget-time
               ;; `PLAN.md` §7's runtime zero-allocation check: the served
               ;; adapter's own `process()`, on this thread, for a driver-side
               ;; heap measurement.
               :adapterRun adapter-run
               :adapterRunAllocating adapter-run-allocating
               :adapterCountStart adapter-count-start
               :adapterCountStop adapter-count-stop
               :adapterScopeOff adapter-scope-off
               :workletProbe worklet-probe
               :caseIds (clj->js (mapv :id catalog/all-cases))})
    (reset! app-state {:summary summary :results-list results-list})
    (when-not (str/includes? (or (.-search (.-location js/window)) "") "autorun=0")
      (run-suite! summary results-list))))
