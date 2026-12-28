(ns omkamra.dsp.harness.suites.wasm
  "The Wasm target suite: the Wasm target's verdict, from nREPL.

  Runs the page's Wasm checks and the shared ones through
  `omkamra.dsp.harness.suites.browser/run!`. The needles are in
  `omkamra.dsp.harness.suites/wasm-checks` and `shared-checks`.

  The Wasm target is the one with an emulated math set (`D101`, `D129`, `D130`),
  so its checks are the ones worth reading on their own: the bounded-loop trap,
  the lookup tables, both worklet adapters, and the shared vectors' sweep over the
  emulated operators. Reading them as a Wasm verdict rather than as part of a
  green browser half is the whole point of the suite."
  (:refer-clojure :exclude [run!])
  (:require [omkamra.dsp.harness.suites.browser :as suites.browser]))

(defn run!
  "Run the Wasm suite. Options are `suites.browser/run!`'s."
  ([] (run! {}))
  ([options] (suites.browser/run! :wasm options)))
