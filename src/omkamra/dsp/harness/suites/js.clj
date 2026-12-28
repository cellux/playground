(ns omkamra.dsp.harness.suites.js
  "The JavaScript target suite: the JS target's verdict, from nREPL.

  Runs the page's JavaScript checks and the shared ones through
  `omkamra.dsp.harness.suites.browser/run!`, which is where what a suite *is* is
  written down. The needles are in `omkamra.dsp.harness.suites/js-checks` and
  `shared-checks`.

  A change to the JS target is what this suite is for: `(suites.js/run!)` from the
  development nREPL answers whether the target is releasable — the page checks,
  the reading that says none of them went missing, and the JS budgets — without
  the JVM suite's slower half or the Wasm rows' verdict being read as one number."
  (:refer-clojure :exclude [run!])
  (:require [omkamra.dsp.harness.suites.browser :as suites.browser]))

(defn run!
  "Run the JavaScript suite. Options are `suites.browser/run!`'s."
  ([] (run! {}))
  ([options] (suites.browser/run! :js options)))
