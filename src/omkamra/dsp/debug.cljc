(ns omkamra.dsp.debug
  "Inspect a compilation without running it (P15).

  `dump` runs the portable pipeline — the very one `dsp/compile` runs — and
  returns each stage as **pure data**, so a caller can see what the compiler saw
  and what it produced: the normalized entry definition, the linked unit, the
  canonical portable IR, the diagnostics, the ABI, and the target's own output
  (emitted JavaScript, WAT, or the interpreter's IR). Nothing here is callable:
  the artifact's `:invoke`, a target's classes, and its byte arrays are dropped,
  because a dump is for reading, not for playing. Every value is something
  `pr-str` (and EDN) carries, in both worlds.

  The map is selectable by key: take what you need and ignore the rest. A stage
  the target does not have — there are no JavaScript forms for a Wasm compile —
  is simply absent from `:target-output`."
  (:require [omkamra.dsp.compiler :as compiler]
            [omkamra.dsp.ir :as ir]
            [omkamra.dsp.source :as source]))

(defn- target-output
  "The target's own output, reduced to pure data.

  The produced bytes or a host class are not inspectable, so they are left out;
  what an author reads is the text (JavaScript, WAT), the forms, the memory
  layout, or the interpreter IR."
  [target artifact]
  (case target
    :interpreter {:ir (:ir artifact)}
    :js {:forms (:js-ir artifact)
         :source (:source artifact)}
    :wasm {:wat (:wat artifact)
           :memory (:memory artifact)
           :exports (:exports artifact)}
    :jvm {:class-name (:class-name artifact)}
    {}))

(defn dump
  "Return each stage of compiling `definition`, as pure data.

  `definition` is a descriptor, a JVM Var, a linked unit, or a source string, as
  for `dsp/compile`; `options` are the compile options (`:target`, `:entry`,
  `:precision`, …) plus the front end's (`:resolve`, `:definitions`,
  `:namespaces`, `:definition`), and they reach the pipeline through
  `omkamra.dsp.source/prepare`. The result carries:

  - `:target`, `:entry`, `:options` — what was compiled, and with what;
  - `:descriptor` — the normalized entry definition the linker produced;
  - `:unit` — the linked compilation unit;
  - `:ir` and `:ir-text` — the canonical portable IR the target received, as data
    and as stable text (the cache key both worlds agree on, D77/D78);
  - `:diagnostics` — the structured safety warnings (`:dsp/warning` entries);
  - `:realtime` — the static real-time policy flags (D107);
  - `:abi` — the ABI the target compiled against;
  - `:target-output` — the target's own output (see `target-output`).

  A dump never throws for a target that cannot run here: it is the compilation
  every target shares, plus that target's emission, so it works for all four."
  ([definition] (dump definition {}))
  ([definition options]
   (let [[unit compiler-options] (source/prepare definition options)
         {:keys [target entry options unit descriptor lowered abi artifact]}
         (compiler/stages unit compiler-options)]
     {:target target
      :entry entry
      :options options
      :descriptor descriptor
      :unit unit
      :ir (ir/canonical-form lowered)
      :ir-text (ir/canonical-text lowered)
      :diagnostics (vec (:diagnostics lowered))
      :realtime (ir/validate-runtime-policy! lowered)
      :abi abi
      :target-output (target-output target artifact)})))
