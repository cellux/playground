(ns omkamra.piano-trainer.dev.assets
  "Serve js-synthesizer's FluidSynth WASM assets to the piano trainer page.

  `omkamra.dev.on-demand-http` resolves a handler from the final URI segment,
  which cannot contain a dot, so the assets are addressed by Var name:

  - `/omkamra/piano-trainer/dev/assets/libfluidsynth` -> the single-file
    Emscripten build `externals/libfluidsynth-2.4.6.js` (embedded WASM, no
    companion `.wasm`), added to the `AudioContext`'s audio worklet global scope.
  - `/omkamra/piano-trainer/dev/assets/worklet` -> js-synthesizer's
    `dist/js-synthesizer.worklet.js` AudioWorklet processor.

  Both are read from `node_modules` on every request: development serving only,
  no binary is committed to git. This is also why Shadow never imports
  `libfluidsynth-*.js` (its Node-only `process`/`require(\"fs\")` branch would
  otherwise need a build-time resolve stub)."
  (:require [clojure.java.io :as io]))

(defn- node-modules-file
  [& path]
  (let [file (apply io/file "node_modules" path)]
    (when (.isFile file)
      file)))

(defn- javascript-response
  [file]
  (try
    (let [file (or file
                   (throw (ex-info "js-synthesizer asset not found; run `npm install`"
                                   {})))]
      {:status 200
       :headers {"content-type" "text/javascript; charset=utf-8"
                 "content-length" (str (.length file))
                 "cache-control" "no-store"}
       :body (io/input-stream file)})
    (catch Exception error
      {:status 500
       :headers {"content-type" "text/plain; charset=utf-8"}
       :body (str "piano-trainer asset unavailable: " (ex-message error))})))

(defn libfluidsynth
  "The single-file FluidSynth WASM build (embedded WASM, `.sf2` support)."
  [_request]
  (javascript-response
   (node-modules-file "js-synthesizer" "externals" "libfluidsynth-2.4.6.js")))

(defn worklet
  "js-synthesizer's AudioWorklet processor script."
  [_request]
  (javascript-response
   (node-modules-file "js-synthesizer" "dist" "js-synthesizer.worklet.js")))
