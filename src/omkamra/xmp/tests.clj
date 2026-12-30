(ns omkamra.xmp.tests
  "The JVM test entrypoint for the XMP player.

  The player's app targets are `:js` and `:wasm`, but everything that does not
  need a browser — the module model, the packager, the parsers, the pre-scanner —
  is ordinary `.cljc` and runs on the JVM. This is where the whole of that runs,
  so a phase's gate is one call:

  ```clojure
  (require '[omkamra.xmp.tests :as tests])
  (tests/run-jvm)
  ```

  A phase that adds a JVM test namespace adds it to `test-namespaces` here; the
  list is explicit so a run is the same list every time and a new namespace
  cannot be silently skipped."
  (:require [clojure.test :as test]))

(def test-namespaces
  "The JVM test namespaces, in the order they are run."
  '[omkamra.xmp.fixtures-test
    omkamra.xmp.module-test
    omkamra.xmp.pack-test
    omkamra.xmp.flow-test
    omkamra.xmp.scan-test
    omkamra.xmp.kernel-test
    omkamra.xmp.formats.quirks-test
    omkamra.xmp.formats.mod-test
    omkamra.xmp.formats.s3m-test
    omkamra.xmp.formats.xm-test
    omkamra.xmp.formats.it-test
    ;; Optional: asserts only when the gitignored `test-modules/` is present.
    omkamra.xmp.formats.real-modules-test])

(defn run-jvm
  "Run every JVM test namespace. Returns the `clojure.test` summary."
  []
  ;; Load first: `clojure.test` runs a namespace, it does not find one, and a
  ;; reloaded file that nothing required is the usual way a test silently does
  ;; not run.
  (doseq [namespace test-namespaces] (require namespace))
  (apply test/run-tests test-namespaces))
