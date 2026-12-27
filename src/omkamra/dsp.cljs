(ns omkamra.dsp
  "The browser world's face of the DSP entry points (P13d).

  A browser app consumes the DSP language in two pieces, one per side of the
  macro/runtime split ClojureScript requires:

      (:require        [omkamra.dsp :as dsp])   ; runtime: dsp/compile
      (:require-macros [omkamra.dsp :as dsp])   ; macros:  dsp/defn, dsp/fn, …

  which is the same arrangement `cljs.core.async` uses for `go` and `chan`. The
  macros come from the `.clj` side, compiled into the page as data — a definition
  written statically is captured by the JVM's own macro, exactly as the library's
  definitions are. This file is the runtime side: `compile` and `link`, which
  reach a definition the app already has (or evaluate a source string), plus the
  synchronous `:interpreter` instance lifecycle, so a browser names the same
  vocabulary as the JVM.

  The world's two defaults differ from the JVM's only because ClojureScript has
  no runtime namespace resolution (`find-ns`/`ns-resolve` are macros here): a
  registry resolver stands in for the Var lookup, and the DSP library is seeded
  into both the resolver and the SCI front end."
  ;; Only `reset!`: `cljs.core` has no `compile`/`defstruct`, and `defn`/`fn` are
  ;; the macro side's, so excluding those here would name vars that do not exist
  ;; (clj-kondo's "unresolved excluded var").
  (:refer-clojure :exclude [reset!])
  (:require [omkamra.dsp.debug :as debug]
            [omkamra.dsp.instance :as instance]
            [omkamra.dsp.library-registry :as library]
            [omkamra.dsp.registry :as registry]
            [omkamra.dsp.source :as source]))

(def ^:private world
  "The browser world's defaults: the library descriptors the SCI front end seeds
  from, and a resolver over them, because a ClojureScript build has no runtime
  namespace to look a call up in."
  (let [definitions library/library-definitions]
    {:library definitions
     :resolve (registry/resolver (registry/seed definitions))}))

(defn compile
  "Compile a DSP definition — or a source string that defines one — for a target.

  `definition` is a descriptor the app captured with `dsp/defn` (or a linked
  unit), or a string of DSP forms. This is the browser world's face of
  `omkamra.dsp.source/compile`; it supplies the library seed and the registry
  resolver the world needs, and everything else is the shared pipeline.

  A definition the app wrote that calls another of its own definitions must be
  supplied through `:definitions` — `{qualified-id descriptor}` — because there
  is no namespace to resolve it in. Calls to the DSP library resolve
  automatically. A source string resolves through SCI on this side."
  ([definition]
   (compile definition {}))
  ([definition options]
   (source/compile definition (merge world options))))

(defn link
  "Link a DSP descriptor into a compilation unit.

  The browser's face of `omkamra.dsp.source/link-definition`, mirroring the JVM
  facade. Anonymous descriptors can provide reachable definitions with
  `{:definitions {qualified-id descriptor}}`."
  ([definition]
   (link definition {}))
  ([definition options]
   (source/link-definition definition (or options {}))))

;; The synchronous lifecycle helpers, re-exported from `omkamra.dsp.instance` so
;; a browser names the same vocabulary as the JVM. A JS or Wasm kernel's own
;; entry points are asynchronous and are driven by `omkamra.dsp.hosts.browser`
;; instead; these serve `:interpreter` artifacts and their instances.
(def dump debug/dump)
(def process-instance? instance/process-instance?)
(def create-instance instance/create-instance)
(def destroy! instance/destroy!)
(def invoke instance/invoke)
(def process! instance/process!)
(def initialize! instance/initialize!)
(def reset! instance/reset!)
