# `omkamra.dsp` Post-MVP Improvements Plan

Date: 2026-12-29
Target directory: `docs/omkamra/dsp/20261229-improvements/`
Status: Ready for implementation (reviewed)

## Goals

Following the completion of the MVP and a full 8-stage walkthrough of `src/omkamra/dsp/`, this milestone captures **19 targeted simplifications, unifications, and API improvements** to make the library leaner, more consistent, and easier to understand and maintain without sacrificing cross-target parity across `:interpreter`, `:jvm`, `:js`, and `:wasm`.

Every change preserves the core architectural rules:
- **Pure-runtime CLJS namespaces never require the compiler** (`malli`, `squint`, SCI). The pure-runtime CLJS namespaces are: `worklet_adapters/pool_worklet.cljs`, `worker.cljc`, `kernels/*.cljs`, `synth.cljc`, `synth/pool.cljc`, `event.cljc`, `schedule.cljc`, `sequencer.cljc`, and `modulation.cljc`. *(Note: `hosts/browser.cljs` already transitively requires `omkamra.dsp.compiler` via `instrument/program.cljc` and `synth/bundle.cljc`; splitting it is out of scope here.)*
- **Single source of truth** per contract (schemas, capabilities, library inventory, parity comparator).
- **Cross-target parity** verified through `omkamra.dsp.tests.suite/run-all!`.

## Non-Goals

- Adding array type syntax (e.g. `[:array n T]`) or anonymous struct syntax (e.g. `[:struct ...]`).
- Forwarding the remaining 5 event types (`:pitch-bend`, `:control-change`, `:pressure`, `:transport`, `:sample-rate`) or `:release-velocity` in `omkamra.dsp.sequencer` — defer until needed.
- Splitting `hosts/browser.cljs` into separate compile-time and runtime namespaces.
- Adding new DSP backends, new builtins, or new optimization passes.

---

## Inventory of Improvements (N1–N19)

### Area A — Authoring, Facade & Dynamic Source

#### N1. Unified namespace injection for dynamic source `require`
- **Problem:** `omkamra.dsp.sci` injects namespaces through two separate mechanisms: a hardcoded `host-namespaces` map (currently containing `omkamra.dsp.combinators`) and the `:library` option (a flat `{qualified-id descriptor}` map transformed into SCI `:namespaces`), while `omkamra.dsp.source` also accepts a separate `:definitions` option. Core and user code cannot inject namespaces uniformly.
- **Specification:**
  - Replace `:library` on `source/compile` and `source/evaluate` with **`:namespaces`**, accepting a uniform bundle map `{ns-sym entries}` (or a sequence of bundles merged left-to-right), where each namespace's `entries` is `{entry-sym value}` and each `value` is either:
    - a DSP descriptor map (`:dsp/kind` in `#{:function :struct}`), which is **both** exposed to SCI `require` **and** automatically flattened into the linker's `:definitions` (with source-defined entries winning collisions); or
    - a callable host function/value (e.g., `omkamra.dsp.combinators` functions or user-supplied pure data-transformer functions), exposed to SCI `require` only.
  - Seed `omkamra.dsp.combinators` through this exact same bundle helper instead of a hardcoded `host-namespaces` map.
  - Keep `:definitions` solely for direct descriptor-level linking (non-SCI path, e.g. anonymous descriptor maps or symbol-based synth descriptions).
- **Files:** `src/omkamra/dsp/sci.cljc`, `src/omkamra/dsp/source.cljc`, `src/omkamra/dsp/registry.cljc`, all callers passing `:library` to `source/compile` / `source/evaluate` / `dsp/compile`.

#### N2. Turn `library-registry` into a standard namespace bundle
- **Problem:** `omkamra.dsp.library-registry` is a special-purpose concept separate from user-supplied namespaces, and `omkamra.dsp.registry` is barely used outside `library-registry`, `sci.cljc`, and `harness/equivalence.cljs`.
- **Specification:**
  - Built on N1, convert `omkamra.dsp.library-registry` into a standard namespace bundle built with the exact same helper user code uses (keeping it an opt-in leaf namespace so `omkamra.dsp` never pulls in the 9 library namespaces).
  - Keep `library-namespaces` (the ordered 9-element inventory) as the single source of truth for `omkamra.dsp.library.doc/render` and `tests/library.clj`.
  - Keep `library-definitions` (or derive it from the bundle via one helper) only where flat `{qualified-id descriptor}` lookup is still needed (e.g., `harness/equivalence.cljs` linking).
  - Simplify `registry.cljc` down to the minimal bundle/descriptor helpers needed by N1 and N2.
- **Files:** `src/omkamra/dsp/library_registry.cljc`, `src/omkamra/dsp/registry.cljc`, `src/omkamra/dsp/library/doc.clj`, `src/omkamra/dsp/harness/equivalence.cljs`, `src/omkamra/dsp/tests/library.clj`, `src/omkamra/dsp/tests/literals.clj`, `src/omkamra/dsp/tests/reference.clj`.
- **Depends on:** N1.

#### N3. Unify `dsp.clj` and `dsp.cljs` into `dsp.cljc`
- **Problem:** Maintaining separate `src/omkamra/dsp.clj` and `src/omkamra/dsp.cljs` forces every `.cljc` consumer (all 9 `library/*.cljc` files, `instrument/program.cljc`, `examples/reference_synth.cljc`, `harness/call_fixture.cljc`) to duplicate `#?(:clj (:require [omkamra.dsp :as dsp]) :cljs (:require-macros [omkamra.dsp :as dsp]))`.
- **Specification:**
  - Merge `dsp.clj` and `dsp.cljs` into `src/omkamra/dsp.cljc`:
    - Use `#?(:cljs (:require-macros [omkamra.dsp]))` self-requiring macros so CLJS callers use a single `(:require [omkamra.dsp :as dsp])`.
    - Keep macro definitions (`defn`, `fn`, `defstruct`, `def`), macro-site helpers, `omkamra.dsp.targets.jvm`, and `(defmethod compiler/compile-target :jvm ...)` under `#?(:clj ...)`.
    - Keep the empty default resolver (`world`) under `#?(:cljs ...)`.
    - Set `(:refer-clojure :exclude ...)` per platform (`:clj [compile defn defstruct fn reset!]`, `:cljs [reset!]`) to avoid unresolved excluded-var warnings.
    - Use `re-export/defalias` on `:clj` and `def` on `:cljs` for lifecycle re-exports (`dump`, `process-instance?`, `create-instance`, `destroy!`, `invoke`, `process!`, `initialize!`, `reset!`).
  - Simplify consumer `:require` headers across `.cljc` files (the 9 `library/*.cljc` files, `instrument/program.cljc`, `examples/reference_synth.cljc:53-54`, `harness/call_fixture.cljc:6-7`).
  - **Accepted tradeoff (decision):** Changing `library/*.cljc`, `examples/reference_synth.cljc`, and `harness/call_fixture.cljc` to `(:require [omkamra.dsp :as dsp])` causes those namespaces (and `library_registry.cljc`) to transitively pull `omkamra.dsp.source` → `omkamra.dsp.compiler` (`malli`, `squint`) and `omkamra.dsp.sci` into CLJS builds that require them. This is explicitly accepted **provided** none of the pure-runtime CLJS namespaces (`pool_worklet.cljs`, `worker.cljc`, `kernels/*.cljs`, `synth.cljc`, `synth/pool.cljc`, `event.cljc`, `schedule.cljc`, `sequencer.cljc`, `modulation.cljc`) require `omkamra.dsp` or `library/*`.
- **Files:** `src/omkamra/dsp.cljc` (replaces `dsp.clj` and `dsp.cljs`), `.clj-kondo/hooks/dsp.clj`, consumer `.cljc` files listed above.

#### N4. Remove stale `'lane` from language symbol tables and descriptor type inference
- **Problem:** The `(lane ...)` special form was removed (`tests/automation.clj:378` asserts it is gone), yet `'lane` remains in `linker/language-symbols` (`src/omkamra/dsp/linker.cljc:22`), `harness/vectors.cljc`'s `structural-forms` (`src/omkamra/dsp/harness/vectors.cljc:574`), and `descriptor.cljc`'s `expression-type` (`src/omkamra/dsp/descriptor.cljc:677-679`).
- **Specification:** Remove `'lane` from all three locations and verify `tests/vectors.clj` continues to confirm `operators` and `structural-forms` partition `linker/language-symbols`.
- **Files:** `src/omkamra/dsp/linker.cljc`, `src/omkamra/dsp/harness/vectors.cljc`, `src/omkamra/dsp/descriptor.cljc`.

#### N6. Drop custom renaming of `:frames` and `:sample-rate` in `:process`
- **Problem:** `:process :frames` and `:process :sample-rate` only exist to rename two fixed-type ambient bindings (`:int` and `:float`) and are used in only one test (`src/omkamra/dsp/tests/process.clj:202-203`).
- **Specification:** Remove `:frames` and `:sample-rate` keys from `ProcessSource` in `descriptor.cljc` and their normalization/lowering overrides; always bind the fixed names `frames` (`:int`) and `sample-rate` (`:float`) in process bodies and publish them in `:abi`. Update `tests/process.clj`.
- **Files:** `src/omkamra/dsp/descriptor.cljc`, `src/omkamra/dsp/ir/lowering.cljc`, `src/omkamra/dsp/tests/process.clj`.

#### N7. Standardize defining forms with options map before params/fields
- **Problem:** Options maps appear in inconsistent positions across defining forms:
  - `dsp/defn`: after `[params]` OR replacing `[params]` (`{:params [...] ...}`)
  - `dsp/fn`: after `[params]` OR replacing `[params]`
  - `dsp/defstruct`: at the end, after `[fields]`
- **Specification:**
  - Standardize all three defining forms so the optional docstring and options map always precede the params/fields vector (matching `clojure.core/defn`'s `attr-map?`):
    - `(dsp/defn name doc? opts-map? [params] body...)`
    - `(dsp/fn doc? opts-map? [params] body...)`
    - `(dsp/defstruct name doc? opts-map? [fields])`
  - Drop both the post-vector options map and the `{:params [...]}` replacement map shape.
  - Typed parameters stay inside `[params]` as `{:name x :type :int}` (or bare symbols for `:float`); `:return-type`, `:state`, `:process`, `:options`, and `:inline` live in `opts-map`.
  - Change `defstruct` macro signature to `[name & args]` in **both** `src/omkamra/dsp.cljc` and `src/omkamra/dsp/sci.cljc`, and update `capture/capture-struct` (`src/omkamra/dsp/capture.cljc:198`) to parse `doc? opts-map? [fields]`.
  - Update `.clj-kondo/hooks/dsp.clj`:
    - Update `body-nodes` / `references-node` so `opts-map` (now before `[params]`) is **included** in `references-node`, keeping `:struct` and `:next` symbol references marking `:refer`/`:as` imports as used.
    - Fix `dsp-fn` so it does not reuse `body-nodes`'s assumption of a leading name token.
    - Update `dsp-defstruct` to handle `doc? opts-map? [fields]`.
  - Update all callers across `src/omkamra/dsp/`, including inline source strings in `src/omkamra/dsp/harness/source_cases.cljc:86-142` and `src/omkamra/dsp/tests/source_reader.clj:61`.
- **Files:** `src/omkamra/dsp/capture.cljc`, `src/omkamra/dsp.cljc`, `src/omkamra/dsp/sci.cljc`, `.clj-kondo/hooks/dsp.clj`, `src/omkamra/dsp/harness/source_cases.cljc`, `src/omkamra/dsp/tests/source_reader.clj`, and all defining-form callers across `src/omkamra/dsp/`.

---

### Area B — Controls, Types & Compiler

#### N5. Factor `:control-bindings` into orthogonal axes
- **Problem:** The current 4-value enum (`:scalar | :lane | :additive-lane | :shared`) conflates three orthogonal axes:
  1. **Scope:** `:voice` vs. `:pool`
  2. **Rate:** `:block` vs. `:frame`
  3. **Combination:** `:replace` vs. `:add`
- **Specification:**
  - Replace the flat mode enum in `:control-bindings` with a closed map:
    ```clojure
    {:scope   :voice | :pool    ; default :voice
     :rate    :block | :frame   ; default :block
     :combine :replace | :add   ; default :replace
     :lane    <symbol>          ; optional, fused entries only
     :slot    <nat-int>}        ; optional, fused entries only
    ```
  - Mapping from legacy modes:
    - `:scalar` → `{:scope :voice :rate :block :combine :replace}`
    - `:lane` → `{:scope :voice :rate :frame :combine :replace}`
    - `:additive-lane` → `{:scope :voice :rate :frame :combine :add}`
    - `:shared` → `{:scope :pool :rate :frame :combine :replace}`
  - Newly expressible valid combination:
    - `{:scope :pool :rate :frame :combine :add}` (scalar argument + pool-wide `:shared` per-frame region summed).
  - Validation rules (fail with `:dsp/error :invalid-definition` or `:unsupported-option`):
    - `:rate :frame` requires control type `:float` (per-frame regions remain float-only).
    - `:combine :add` requires `:rate :frame` (rejected with `:rate :block`).
    - `{:scope :pool :rate :block}` is accepted as a block-rate scalar broadcast (no separate pool region needed; uses the scalar control arg just like `{:scope :voice :rate :block}`, so no backend ABI change is required).
  - Implementation note for `synth.cljc`'s `binding-plan`: for the new `{:scope :pool :rate :frame :combine :add}` combination (where a control appears in both ABI `:controls` as a scalar and ABI `:shared` with `:required? false`), ensure `:shared-plan` only includes `:required? true` (`:combine :replace`) shared controls, so `pool/set-shared-parameter!` does not write the same value to both the scalar and `:shared` region and sum `value + value`.
  - Keep physical ABI/region keys `:lanes`, `:lane-stride`, `:shared`, and `:shared-stride` unchanged to avoid unnecessary churn in kernels and worklet adapters.
  - Update `combinators/poly` to handle `:rate :frame` (per-slot `:lane`/`:slot` metadata) and reject `:scope :pool` controls in `:per-slot`.
- **Files:** `src/omkamra/dsp/descriptor.cljc`, `src/omkamra/dsp/ir/lowering.cljc`, `src/omkamra/dsp/compiler.cljc`, `src/omkamra/dsp/combinators.cljc`, `src/omkamra/dsp/synth.cljc`, `src/omkamra/dsp/synth/bundle.cljc`, `src/omkamra/dsp/harness/vectors.cljc`, tests.

#### N8. Remove `:checks` option
- **Problem:** `:checks :development` only guards one bounds check in `targets/interpreter.cljc` (`checked-buffer-index`); `:jvm`, `:js`, and `:wasm` only accept `:checks :none`.
- **Specification:**
  - Remove `:checks` from `descriptor/default-options`, `CompilerOptions` schema, `compiler/resolve-options`, `compiler/check-capabilities!`, and `targets/capability.cljc` (`targets`, `checks-default`, `describe-one`, `problems`).
  - In `src/omkamra/dsp/targets/interpreter.cljc:649` (`checked-buffer-index`), **remove only the `(= :development (:checks context))` gate and keep buffer bounds checking unconditionally always on**. This preserves `src/omkamra/dsp/tests/memory.clj:489-493`, `:refuse-memory-buffer-index` (`src/omkamra/dsp/harness/vectors.cljc:856-879`), and `src/omkamra/dsp/tests/refusals.clj:127` with no change to `harness/vectors.cljc`.
  - Update `src/omkamra/dsp/harness/fixtures.clj:158,167` and `src/omkamra/dsp/tests/descriptor.clj`.
- **Files:** `src/omkamra/dsp/descriptor.cljc`, `src/omkamra/dsp/compiler.cljc`, `src/omkamra/dsp/targets/capability.cljc`, `src/omkamra/dsp/targets/interpreter.cljc`, `src/omkamra/dsp/harness/fixtures.clj`, `src/omkamra/dsp/tests/descriptor.clj`.

#### N15. Drop `ir/optimize.cljc` and the `:optimize` option
- **Problem:** `ir/optimize.cljc` is 805 lines of complex, bitwise-equality-constrained passes whose own docstring notes they exist for code size rather than throughput (HotSpot C2 and V8 already redo them).
- **Specification:**
  - Delete `src/omkamra/dsp/ir/optimize.cljc` and `src/omkamra/dsp/tests/optimize.clj`.
  - Remove `:optimize` from `descriptor.cljc` and `compiler.cljc`.
  - Remove `omkamra.dsp.ir.optimize` require and calls from `src/omkamra/dsp/ir/lowering.cljc:20,2528,3243`.
  - Keep `src/omkamra/dsp/ir/inline.cljc` for `^:inline` and uncallable definitions (semantically required), removing `small-definition-ids` / `optimize?` so `prepare-for-target` no longer depends on `ir/optimize.cljc`.
  - Remove `[omkamra.dsp.tests.optimize]` from `src/omkamra/dsp/tests/suite.clj:48`.
  - Remove `omkamra.dsp.tests.optimize` from `src/omkamra/dsp/harness/suites.clj:76` **and** remove the `"optimized"` needle from `shared-checks` at `src/omkamra/dsp/harness/suites.clj:132` (preventing a stale-needle failure in `suites/coverage`, per `DSP-T5`).
  - Remove `optimize-differential-test` from `src/omkamra/dsp/harness/testbed.cljs:5749-5856,5909` and `:optimize` query wiring from `src/omkamra/dsp/harness/testbed.clj:101,221`.
  - Remove `:optimize` benchmark references from `src/omkamra/dsp/harness/bench.clj`.
- **Files:** `src/omkamra/dsp/ir/optimize.cljc` (delete), `src/omkamra/dsp/tests/optimize.clj` (delete), `src/omkamra/dsp/ir/lowering.cljc`, `src/omkamra/dsp/ir/inline.cljc`, `src/omkamra/dsp/ir.cljc`, `src/omkamra/dsp/descriptor.cljc`, `src/omkamra/dsp/compiler.cljc`, `src/omkamra/dsp/tests/suite.clj`, `src/omkamra/dsp/harness/suites.clj`, `src/omkamra/dsp/harness/testbed.cljs`, `src/omkamra/dsp/harness/testbed.clj`, `src/omkamra/dsp/harness/bench.clj`.

---

### Area C — Combinators & Standard Library

#### N9. Move `:smooth` and `:slew` entirely into combinators
- **Problem:** None of the four backends know `:smooth` or `:slew` exist; `descriptor.cljc` carries ~70 lines (`ramp-modes`, `ramp-state-name`, `replace-symbol`, `ramp-update`, `ramp-states`) just to desugar them into hidden `<name>-ramped` state slots, and `graph.cljc`/`descriptor.cljc` carry `:dsp/forwarded-controls` solely to prevent double-ramping.
- **Specification:**
  - Remove `:smooth` and `:slew` from `ControlSource`, ABI `:controls`/`:lanes`, `descriptor.cljc`'s ramping desugaring, and `ir/lowering.cljc`.
  - Remove `:dsp/forwarded-controls` from `graph.cljc` and `descriptor.cljc`.
  - Reimplement `combinators/smooth` and `combinators/slew` as pure wrapper combinators using `graph/derived-definition`:
    - Call `value-returning!` to reject `:return-type :void` inputs (since `derived-definition` calls `voice`, and `linker.cljc:477-481` rejects buffer-accessing callees).
    - Use **deterministic names** — never `names/fresh`/`gensym` (which diverges between JVM and browser/SCI and breaks `reference-source-case` in `harness/conformance.clj:599-615` and `reference instrument equivalence` in `harness/equivalence.cljs:297-331`, per `D79`):
      - Wrapper `:name`: derived deterministically from `(str (name (:name voice)) "-smooth-" (name control))` (or `"-slew-"`, ensuring uniqueness when chained).
      - `:state` slot name: `(symbol (str (name control) "-ramped"))`, failing loudly if that name already exists in the wrapper.
    - Box every numeric literal inside `:next` (and `:init` where applicable) using `literals/float-literal` (`DSP-T4`, `D91`).
    - Initialize the ramped state slot from `(or (:default control) 0.0)` and invoke `voice` with the ramped state value substituted into the argument list (no body tree rewriting).
  - Rewrite `reference-voice` in `src/omkamra/dsp/examples/reference_synth.cljc:184,188,189` to wrap with `comb/smooth` (for `pulse-width`, `cutoff`, `resonance`) instead of inline `:smooth`.
  - Update `src/omkamra/dsp/tests/reference.clj:321-326` (which currently asserts `:smooth` metadata on `reference-voice`'s controls) to verify the smoothed state slots/behavior instead.
  - Remove `:smooth`/`:slew` forwarding from `src/omkamra/dsp/instrument/program.cljc:95-103`.
  - Remove `smoothed-gain` and `slewed-gain` from `library/control.cljc` (handled in N14 disposition below).
- **Files:** `src/omkamra/dsp/descriptor.cljc`, `src/omkamra/dsp/graph.cljc`, `src/omkamra/dsp/combinators.cljc`, `src/omkamra/dsp/ir/lowering.cljc`, `src/omkamra/dsp/compiler.cljc`, `src/omkamra/dsp/instrument/program.cljc`, `src/omkamra/dsp/examples/reference_synth.cljc`, `src/omkamra/dsp/tests/reference.clj`, `src/omkamra/dsp/library/control.cljc`, tests/fixtures.

#### N10. Rename `combinators/guard` → `combinators/gate-latch` (and `:fusion :guard` → `:gate-latch`)
- **Problem:** `guard` is too generic and can be misread as muting whenever `gate <= 0`, whereas it latches open on the first `gate > 0` and stays open through the release tail until reset.
- **Specification:**
  - Rename `omkamra.dsp.combinators/guard` → `gate-latch`.
  - In `src/omkamra/dsp/synth/bundle.cljc:95-99,172-175` (which calls `comb/guard` directly), rename `:fusion`'s `:guard` key → `:gate-latch`.
  - Update `src/omkamra/dsp/hosts/browser.cljs:182` docstring (`:guard?` → `:gate-latch?` / `:gate-latch`) and all call sites/tests/examples referencing `comb/guard` or `:fusion {:guard ...}`.
- **Files:** `src/omkamra/dsp/combinators.cljc`, `src/omkamra/dsp/synth/bundle.cljc`, `src/omkamra/dsp/hosts/browser.cljs`, callers/tests.

#### N11. Standardize on `[:tuple n :float]`, add mono↔stereo combinators, auto-widen
- **Problem:** Multi-channel signals use `[:tuple 2 :float]` in combinators and `instrument/program.cljc`, while `library/effect.cljc` (`pan`, `stereo-spread`) returns the named struct `stereo-pair`. There are no built-in mono↔stereo combinators, and combining mono + stereo voices fails.
- **Specification:**
  - Replace `stereo-pair` return types in `library/effect.cljc` (`pan`, `stereo-spread`) with `[:tuple 2 :float]` and remove `stereo-pair`.
  - Add `mono->stereo` and `stereo->mono` **in `omkamra.dsp.combinators` only** (minimal surface):
    - `mono->stereo`: wraps a scalar (`:float`) voice into `[:tuple 2 :float]` returning `[s s]`.
    - `stereo->mono`: wraps a `[:tuple 2 :float]` voice into `:float` returning `(* 0.5 (+ (nth p 0) (nth p 1)))`.
  - Auto-widen mono (`:float`) inputs to match any `[:tuple n :float]` input (`1 -> n` duplication, using `literals/float-literal` only where needed and deterministic naming / `value-returning!`) in `combinators/sum` and `combinators/mix`. Never silently downmix.
  - Fix `src/omkamra/dsp/library/doc.clj:45,77-80`:
    - Format `:return-record` with `{:tuple true :count n :element :float}` (no `:struct-name`) as `[:tuple n :float]` rather than ``record `` ``.
    - Format tuple parameters cleanly in `scalar-name` instead of printing raw canonical maps.
  - Repoint `src/omkamra/dsp/tests/linker.clj:62` (currently asserting `'omkamra.dsp.library.effect/stereo-pair` in `:dsp/dependencies`) to `state-variable-filter`/`svf-output` or a local fixture so struct-return `:dsp/dependencies` coverage is preserved.
  - Update all `:left`/`:right` call sites on `pan`/`stereo-spread` to `(nth ... 0)` / `(nth ... 1)`:
    - `src/omkamra/dsp/examples/reference_synth.cljc:196-206`
    - `src/omkamra/dsp/harness/catalog.cljc:652-679`
    - `src/omkamra/dsp/harness/fixtures.clj:220-221`
    - `src/omkamra/dsp/tests/library.clj:241-247`
- **Files:** `src/omkamra/dsp/library/effect.cljc`, `src/omkamra/dsp/combinators.cljc`, `src/omkamra/dsp/library/doc.clj`, `src/omkamra/dsp/tests/linker.clj`, `src/omkamra/dsp/examples/reference_synth.cljc`, `src/omkamra/dsp/harness/catalog.cljc`, `src/omkamra/dsp/harness/fixtures.clj`, `src/omkamra/dsp/tests/library.clj`, other callers/tests.

#### N12. Separate `sum` and `mix`
- **Problem:** `combinators/mix` is currently binary addition and `combinators/sum` is `(reduce mix voices)`.
- **Specification:**
  - `combinators/sum`: accepts a non-empty sequence of voices (`[voices]`, as today) and purely adds them component-wise (with `1 -> n` auto-widening per N11).
  - `combinators/mix`: blends two voices `a` and `b` using a **literal float** `ratio` (`0.0` = all `a`, `1.0` = all `b`), with optional curve map (default `:curve :linear`):
    - `(comb/mix a b ratio)` — linear crossfade: `(+ (* (- 1.0 r) a) (* r b))`
    - `(comb/mix a b ratio {:curve :equal-power})` — equal-power crossfade: `(+ (* (sqrt (- 1.0 r)) a) (* (sqrt r) b))` (with `r` clamped to `[0.0, 1.0]`, literals boxed with `literals/float-literal`).
    - Auto-widens `1 -> n` per N11.
  - Switch existing binary addition callers to `comb/sum`:
    - `src/omkamra/dsp/examples/demo_synth.clj:124-127` (`three-oscillator`)
    - `src/omkamra/dsp/tests/combinators.clj:90-108,416`
- **Files:** `src/omkamra/dsp/combinators.cljc`, `src/omkamra/dsp/examples/demo_synth.clj`, `src/omkamra/dsp/tests/combinators.clj`.

#### N13. Remove `combinators/share`
- **Problem:** `comb/share` is used in only one place (`examples/demo_synth.clj:167`), forces callers to hand-build quoted AST lists, and does not track `:dsp/dependencies` for callees introduced inside `build`.
- **Specification:** Remove `share` from `src/omkamra/dsp/combinators.cljc` and remove `shared-dry-wet` (keeping `shared-dry-wet-by-hand`) from `src/omkamra/dsp/examples/demo_synth.clj`.
- **Files:** `src/omkamra/dsp/combinators.cljc`, `src/omkamra/dsp/examples/demo_synth.clj`, tests.

#### N14. Clean up `omkamra.dsp.library.*`
- **Problem:** Thin `*-voice` wrappers and MVP test/proof fixtures live inside the standard library namespaces.
- **Per-module disposition across all 9 namespaces:**
  - **`omkamra.dsp.library.math`** — keep all (`clip`, `triangular-window`, `linear-interpolate`, `allpass-coefficient`, `cubic-interpolate`).
  - **`omkamra.dsp.library.pitch`** — keep all (`cents->ratio`, `pitch->frequency`).
  - **`omkamra.dsp.library.oscillator`** — keep all (`sine-oscillator`, `polyblep`, `saw-oscillator`, `pulse-oscillator`, `square-oscillator`, `triangle-state`, `triangle-oscillator`, `lfo`, `sync-state`, `sync-oscillator`).
  - **`omkamra.dsp.library.noise`** — keep all (`white-noise`, `pink-state`, `pink-noise`).
  - **`omkamra.dsp.library.envelope`** — keep all (`adsr-coefficient`, `exponential-adsr`, `linear-step`, `ar-envelope`, `linear-adsr`).
  - **`omkamra.dsp.library.filter`** —
    - Keep & unify: `one-pole-state` (used by moved fixture if needed, or move with `one-pole-record`), `one-pole` (add `:process`), `biquad-state`, `biquad` (add `:process`), `svf-state`, `svf-output`, `state-variable-filter` (add `:process`), `biquad-multimode`.
    - Move to `.cljc` fixture namespace (`src/omkamra/dsp/harness/call_fixture.cljc`, or a new `src/omkamra/dsp/harness/library_fixtures.cljc` registered in `harness/equivalence.cljs:37-47`): `one-pole-record`, `one-pole-voice`, `one-pole-pair`, `one-pole-pair-voice`, `filter-voice`, `svf-voice`.
  - **`omkamra.dsp.library.delay`** —
    - Keep & unify: `delay-line` (add `:process`), `allpass-delay-line` (add `:process`), `chorus`, `feedback-delay`.
    - Move to `.cljc` fixture namespace: `delay-line-voice`, `delay-line-pair-voice`, `allpass-delay-line-voice`.
  - **`omkamra.dsp.library.control`** —
    - Keep: `smoothing`, `slew-limit`.
    - Move to `.cljc` fixture namespace (rewritten via `comb/smooth` / `comb/slew` per N9, or retired if tests use `comb/smooth` / `comb/slew` directly): `smoothed-gain`, `slewed-gain`.
  - **`omkamra.dsp.library.effect`** —
    - Keep: `distortion`, `stereo-spread` (returning `[:tuple 2 :float]` per N11), `pan` (returning `[:tuple 2 :float]` per N11).
    - Remove: `stereo-pair` (per N11).
- **Critical CLJS equivalence rule:** Moved definitions that are referenced by `src/omkamra/dsp/harness/catalog.cljc:753-828` (11 catalog cases) or act as callees (e.g., `one-pole-pair`) **must** live in a **`.cljc`** fixture namespace registered in `src/omkamra/dsp/harness/equivalence.cljs:37-47` — **not** in JVM-only `harness/fixtures.clj` — so browser `compiler equivalence` continues to link them.
- **Affected references to update:**
  - `src/omkamra/dsp/harness/catalog.cljc:753-828` (11 cases)
  - `src/omkamra/dsp/tests/synth.clj:475,477,547` (`#'filter/filter-voice`)
  - `src/omkamra/dsp/tests/composition.clj:56-152`
  - `src/omkamra/dsp/tests/library.clj:173` (keeps 9 namespaces; verifies `doc/doc-file`)
  - Regenerate `docs/omkamra/dsp/20261023-mvp/LIBRARY.md` via `omkamra.dsp.library.doc/-main`.
- **Files:** `src/omkamra/dsp/library/{filter,delay,control,effect}.cljc`, `src/omkamra/dsp/harness/call_fixture.cljc` (or new `.cljc` fixture ns), `src/omkamra/dsp/harness/equivalence.cljs`, `src/omkamra/dsp/harness/catalog.cljc`, `src/omkamra/dsp/tests/{synth,composition,library}.clj`, `docs/omkamra/dsp/20261023-mvp/LIBRARY.md`.

---

### Area D — Synth Pool & Hosts

#### N16. Remove `instance/jvm.clj` and `process-checked!`
- **Problem:** `omkamra.dsp.instance.jvm` exposes `process-checked!` (used only in tests) and `process-unchecked!`, making JVM diverge from JS and Wasm at the single-instance level even though all targets share `pool/Kernel`.
- **Specification:**
  - Delete `src/omkamra/dsp/instance/jvm.clj`.
  - Delete `process-checked!` and its now-unused private validation helpers (`check-controls!`, `check-lanes!`, `check-shared!` at `src/omkamra/dsp/targets/jvm.clj:950,998,1026`).
  - Have `src/omkamra/dsp/kernels/jvm.clj` and `src/omkamra/dsp/harness/bench.clj` call `targets.jvm/process-unchecked!` directly (preserving `instance/check-live!`).
  - Port meaningful validation assertions in `src/omkamra/dsp/tests/jvm.clj:102,112,137` and `src/omkamra/dsp/tests/automation.clj:323-338` to `dsp/process!` (removing redundant raw-array assertions).
  - Update `src/omkamra/dsp/tests/process.clj` and `src/omkamra/dsp/instance.cljc` docstring.
- **Files:** `src/omkamra/dsp/instance/jvm.clj` (delete), `src/omkamra/dsp/targets/jvm.clj`, `src/omkamra/dsp/kernels/jvm.clj`, `src/omkamra/dsp/harness/bench.clj`, `src/omkamra/dsp/instance.cljc`, `src/omkamra/dsp/tests/{jvm,automation,process}.clj`.

#### N17. Factor voice mode into orthogonal options
- **Problem:** `synth/voice-modes` (`:poly | :mono | :legato | :retrigger`) flattens polyphony, held-note stack memory, and overlap retriggering into one enum.
- **Specification:**
  - Replace the 4-value `:mode` enum in `synth.cljc` and `synth/pool.cljc` with three orthogonal options:
    - `:mode` — `#{:poly :mono}` (default `:poly`; `:mono` requires `:capacity 1`).
    - `:held-notes` — int `0..64` (reusing the existing option; `0` disables the held-note stack, `1..64` enables it with that capacity; default `0` for `:poly`, `8` for `:mono`; non-zero `:held-notes` with `:poly` rejected as `:invalid-synth`).
    - `:retrigger?` — boolean (default `true`; applies to overlapping note-on in `:mono`; release fallback in `stack-note-off!` always stays smooth without retriggering; ignored/documented no-op in `:poly`).
  - Mapping from legacy modes:
    - `:poly` → `{:mode :poly :held-notes 0}`
    - `:mono` → `{:mode :mono :held-notes 0 :retrigger? true}`
    - `:legato` → `{:mode :mono :held-notes 8 :retrigger? false}`
    - `:retrigger` → `{:mode :mono :held-notes 8 :retrigger? true}`
  - Update `synth.cljc`, `synth/pool.cljc`, `examples/*`, `harness/*`, and `tests/synth.clj`.
- **Files:** `src/omkamra/dsp/synth.cljc`, `src/omkamra/dsp/synth/pool.cljc`, `src/omkamra/dsp/examples/*`, `src/omkamra/dsp/harness/*`, `src/omkamra/dsp/tests/synth.clj`.

#### N18. Rename shared setters/getters in `synth.pool` and `instrument.program`
- **Problem:** `set-parameter!`, `set-lane!`, and `parameter-value` reject non-`:shared` targets, yet their names look generic beside `set-voice-parameter!`, `set-voice-lane!`, and `set-channel-lane!`.
- **Specification:**
  - In `omkamra.dsp.synth.pool`:
    - `set-parameter!` → `set-shared-parameter!`
    - `set-lane!` → `set-shared-lane!`
    - `parameter-value` → `shared-parameter-value`
  - In `omkamra.dsp.instrument.program` (lines 606, 620, 640, 762 — identical `:shared`-only semantics):
    - `set-parameter!` → `set-shared-parameter!`
    - `parameter-value` → `shared-parameter-value`
  - Update all callers across `src/omkamra/dsp/` (including `worklet_adapters/pool_worklet.cljs`, `hosts/*`, `harness/*`, `tests/synth.clj:1785`, etc.).
- **Files:** `src/omkamra/dsp/synth/pool.cljc`, `src/omkamra/dsp/instrument/program.cljc`, and all callers.

#### N19. Rename `host-kernel` → `voice-kernel` (`host-kernel!` → `voice-kernel!`)
- **Problem:** `hosts.jvm/host-kernel` and `hosts.browser/host-kernel!` strictly build voice-pool `Kernel`s, sitting right beside `bus-kernel` / `bus-kernel!`.
- **Specification:**
  - Rename `omkamra.dsp.hosts.jvm/host-kernel` → `voice-kernel`.
  - Rename `omkamra.dsp.hosts.browser/host-kernel!` → `voice-kernel!`.
  - Update all callers across `src/omkamra/dsp/`.
- **Files:** `src/omkamra/dsp/hosts/jvm.clj`, `src/omkamra/dsp/hosts/browser.cljs`, callers/tests.

---

## Cross-Item Dependencies & Implementation Order

Ordered to minimize churn (in particular, all deletions and moves happen *before* the tree-wide N7 defining-form rewrite):

1. **Deletions & trivial renames:**
   - N4 (remove stale `'lane` from `linker.cljc`, `vectors.cljc`, `descriptor.cljc`)
   - N8 (remove `:checks` gate; keep interpreter bounds check always on)
   - N15 (drop `ir/optimize.cljc`, `:optimize`, `"optimized"` needle, testbed/suite wiring)
   - N13 (remove `combinators/share`)
   - N10 (`guard` → `gate-latch`, `:fusion :guard` → `:gate-latch`)
   - N16 (remove `instance/jvm.clj`, `process-checked!`, unused raw check helpers)
   - N18 (`set-shared-parameter!`, `set-shared-lane!`, `shared-parameter-value` in `pool` and `program`)
   - N19 (`voice-kernel` / `voice-kernel!`)
2. **Deletions/moves & API prep before N7 rewrite:**
   - N6 (drop custom `:frames`/`:sample-rate` renaming)
   - N9 (move `:smooth` / `:slew` to deterministic combinators; remove `descriptor.cljc` desugaring & `:dsp/forwarded-controls`; rewrite `reference-voice`)
   - N11 (`[:tuple 2 :float]` replacing `stereo-pair`, `mono->stereo`/`stereo->mono`, auto-widen, `library/doc.clj` tuple formatting, `tests/linker.clj:62`)
   - N12 (separate `sum` and `mix`)
   - N14 (unify `*-voice` modules, move proof definitions to `.cljc` fixture ns registered in `equivalence.cljs`)
3. **Facade, dynamic source & defining-form syntax (single tree-wide pass):**
   - N1 (unified `:namespaces` injection) → N2 (`library-registry` as standard bundle)
   - N3 (unify `dsp.clj` + `dsp.cljs` → `dsp.cljc`, single `(:require [omkamra.dsp :as dsp])` in consumers)
   - N7 (standardize defining-form options map placement across remaining live definitions, `sci.cljc`, `capture.cljc`, `source_cases.cljc`, `.clj-kondo/hooks/dsp.clj`)
4. **Orthogonalization:**
   - N5 (factor `:control-bindings` into `{:scope :rate :combine}`)
   - N17 (factor `:mode` into `:mode` / `:held-notes` / `:retrigger?`)
5. **Docs & full gate:**
   - Regenerate `docs/omkamra/dsp/20261023-mvp/LIBRARY.md` via `omkamra.dsp.library.doc/-main`.
   - Rebuild Shadow-CLJS builds and run `omkamra.dsp.tests.suite/run-all!`.

---

## Verification & Acceptance Criteria

1. **Full cross-target gate:** `omkamra.dsp.tests.suite/run-all!` passes with zero failures across `:jvm`, `:js`, and `:wasm`, including the 4-target parity table, `reference instrument equivalence`, `source equivalence`, operator-vector partition test, refusal taxonomy coverage test (including `:refuse-memory-buffer-index`), `suites/coverage`, and all benchmark/zero-alloc budgets.
2. **All three Shadow-CLJS builds:** `:omkamra.dsp.harness.testbed`, `:omkamra.dsp.pool-worklet`, and `:omkamra.dsp.worker` compile cleanly without new warnings (especially around self-requiring macros and `:refer-clojure :exclude` in `dsp.cljc`).
3. **Pure-runtime CLJS boundary:** None of `worklet_adapters/pool_worklet.cljs`, `worker.cljc`, `kernels/*.cljs`, `synth.cljc`, `synth/pool.cljc`, `event.cljc`, `schedule.cljc`, `sequencer.cljc`, or `modulation.cljc` transitively require `omkamra.dsp`, `omkamra.dsp.compiler`, `malli`, `squint`, or `omkamra.dsp.sci`.
4. **Lint & format:** `clj-kondo` reports zero errors/warnings on the updated defining-form syntax and `.clj-kondo/hooks/dsp.clj` (including no false-positive unused-refer/alias warnings from symbols inside `opts-map`); `cljfmt` passes.
5. **Library docs:** Regenerated `docs/omkamra/dsp/20261023-mvp/LIBRARY.md` matches `library-namespaces` (9 namespaces), formats tuple params/returns as `[:tuple n :float]`, and contains no `*-voice` duplicates or proof/test definitions.
6. **Clean removals:** Zero remaining references in `src/omkamra/dsp/` to removed/renamed symbols (`'lane` in `language-symbols`/`structural-forms`/`expression-type`, `:checks` as a compiler option, `ir.optimize`/`:optimize`, `"optimized"` check needle, `combinators/share`, `combinators/guard`, `:fusion` `:guard`, `instance.jvm`/`process-checked!`, `stereo-pair`, `:dsp/forwarded-controls`, `pool/set-parameter!`, `pool/set-lane!`, `pool/parameter-value`, `program/set-parameter!`, `program/parameter-value`, `host-kernel`, `host-kernel!`).
