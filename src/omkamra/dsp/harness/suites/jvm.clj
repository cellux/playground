(ns omkamra.dsp.harness.suites.jvm
  "The JVM target suite: everything that can be proved without a browser.

  `clojure.test` over `omkamra.dsp.harness.suites/jvm-namespaces`, plus the JVM
  budgets. The namespaces are the language's own: descriptors and literals, the
  linker and the compiler, the IR and its optimizer, the interpreter (the oracle),
  the JVM backend, process/memory/ABI, the library check, the three domains, and
  the shared vectors and refusals. `tests.js` and `tests.wasm` are here rather
  than in their targets' suites: they test what the *compilers* emit, on the JVM,
  which is a JVM-side claim about a target — the target's own runtime behaviour is
  the page's business.

  This is the suite that needs neither a browser nor the on-demand server, so it
  is the one that can be run anywhere the project compiles."
  (:refer-clojure :exclude [run!])
  (:require [clojure.test :as test]
            [omkamra.dsp.harness.bench :as bench]
            [omkamra.dsp.harness.suites :as suites]))

(defn run!
  "Run the JVM suite and report its verdict.

  No options: `clojure.test` runs what it is given, and a JVM test cannot be
  narrowed by a needle the way a page check can — a namespace is the unit.

  The two arms are the tests and the JVM budgets, and the verdict is the same
  shape the browser suites answer in: `:suite`, `:passed?`, `:result`
  (`clojure.test`'s own summary, so the test/assertion/failure numbers stay in its
  vocabulary), `:budgets`, `:failures` as `[[suite name detail] ...]`, and
  `:seconds`.

  `clojure.test` prints a failure where it happened, so a test failure names
  itself above this call rather than being reconstructed here — the same choice
  `omkamra.dsp.tests.suite/run-all!` makes for the same reason."
  []
  (let [started (System/nanoTime)
        {:keys [fail error] :as summary} (apply test/run-tests (suites/namespace-list :jvm))
        budgets (bench/check-budgets! (:targets (get suites/suites :jvm)))
        tests-passed? (and (zero? (or fail 0)) (zero? (or error 0)))
        failures (into (if tests-passed?
                         []
                         [[:jvm "(the suite failed)" "see the suite output above"]])
                       (mapv (fn [[metric target reason]]
                               [:jvm (str "budget " (name metric) "/" (name target))
                                (name reason)])
                             (:failed budgets)))
        seconds (/ (double (- (System/nanoTime) started)) 1.0e9)
        report {:suite :jvm
                :passed? (and tests-passed? (true? (:passed? budgets)))
                :result (assoc summary :passed? tests-passed?)
                :budgets budgets
                :failures (vec failures)
                :seconds seconds}]
    (println
     (format "=== jvm suite: %s tests, %s assertions, %s failures, %s errors, %s (%s) ==="
             (:test summary) (:pass summary) (or fail 0) (or error 0)
             (:detail budgets) (format "%.1fs total" seconds)))
    (flush)
    report))
