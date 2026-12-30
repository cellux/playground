# omkamra.dsp — Post-Study Adjustments & Offline Rendering Plan

**Created:** 2026-12-30  
**Source:** 8-stage source-code study of `omkamra.dsp` (`Notes 1–23`)  
**Target directory:** `docs/omkamra/dsp/20261230-adjustments/`

---

## 1. Goals & Scope

Implement the 23 adjustments collected during a full staged study of `omkamra.dsp`:

1. **Offline rendering capabilities (Notes 3–4):** Enable Audacity-style / CLI / non-`OfflineAudioContext` offline rendering via a synchronous JS/Wasm process runner (`omkamra.dsp.hosts.browser`) and a portable chunk/bounce driver (`omkamra.dsp.offline`).
2. **Error & pipeline consistency (Notes 1, 5, 12, 18):** Emit canonical `:invalid-definition` errors from `dsp/def`, route `dsp/dump` through `source/prepare` while preserving `(identical? dsp/dump debug/dump)`, align IR-layer `:invalid-definition` vs `:invalid-ir` usage and document the rule, and mention `kernels.wasm` alongside `kernels.js` in `hosts/jvm.clj` refusal messages.
3. **Deduplication, dead code & layering cleanup (Notes 2, 6–9, 13–14, 19–20):** Remove the redundant `world` resolver and empty `instance/` directory, drop unused legacy descriptor aliases and tombstone schema keys, reuse `capture/source-of` and `linker/unwrap-reference`, consolidate the three `definition-id` helpers, document `ir/inline.cljc`'s local deterministic counter (and fix `lower-process` 1-arity missing `names/with-fresh-names`), and break the `instrument.program` ↔ `hosts.jvm` require cycle by making `instrument.program` world-independent.
4. **Naming & API symmetry (Notes 10, 16):** Rename `linker.cljc`'s nil-returning `:cljs` `jvm-resolver`, and add `compile-artifact` to `targets/jvm.clj` matching the other three backends.
5. **Documentation accuracy (Notes 11, 15, 17, 21–23):** Fix stale docstrings and comments, and move `docs/omkamra/dsp/20261227-completion/CURRENT_ARCHITECTURE.md` to `docs/omkamra/dsp/ARCHITECTURE.md`, updating it to accurately reflect the current source tree (and updating active links in `src/omkamra/dsp/AGENTS.md`).

### Out of scope

- Audio file I/O (WAV/FLAC/PCM encoders/decoders, dithering, interleaved ↔ planar file adapters)
- Non-causal / multi-pass editor effects (normalize, reverse, FFT, zero-phase filters)
- Runtime-sized external buffers / dynamic allocation inside DSP kernels
- Native/editor plugin targets (VST3/LV2/AU/CLAP/C backend)
- Widening `dsp/def` to accept `:struct` descriptors
- Macro-time `:dsp/dependencies` rewriting in `dsp/def`

### Global verification gate

Per repository rules, every code change is verified in the single running development JVM (no subprocess JVMs) via `(omkamra.dev.tools/reload)`, `clj-kondo`, `cljfmt`, and the affected test namespaces. The final completion gate is `(omkamra.dsp.tests.suite/run-all!)` passing all three target verdicts (`:jvm`, `:js`, `:wasm`), parity, coverage, and budgets.

---

## 2. Workstreams & Detailed Specifications

### Workstream A — Pipeline & Error Consistency (Notes 1, 2, 5, 6, 12, 18)

#### A1. Classified `:invalid-definition` error from `dsp/def` (Note 1)
- **Files:** `src/omkamra/dsp.cljc` (lines ~24–30, ~239–243), `src/omkamra/dsp/sci.cljc` (lines ~98–103, ~139–145), `src/omkamra/dsp/harness/vectors.cljc` (`refusals`), `src/omkamra/dsp/tests/refusals.clj`
- **Problem:**
  1. Both `dsp.cljc` and `sci.cljc` throw a bare `ex-info` (`"dsp/def expects a DSP definition value"`) without `:dsp/error`. On JVM/CLJS static code it escapes unclassified; inside SCI it runs under `(error/boundary :sci-error ...)` (`sci.cljc:148–156`), so it gets miswrapped as `:sci-error`.
  2. In `src/omkamra/dsp/sci.cljc:99–103`, `(stamped# (assoc d# :name '~name :source '~source))` executes **before** `(when-not (and (map? d#) (= :function (:dsp/kind d#))) ...)`. Passing `42` crashes in `assoc` (`ClassCastException`/`TypeError`) before reaching the check, which `error/boundary` still wraps as `:sci-error`.
- **Changes:**
  - Require `omkamra.dsp.error` **unconditionally** in `src/omkamra/dsp.cljc` (both `:clj` and `:cljs`, not `#?(:clj ...)`), so static CLJS callers that only require `[omkamra.dsp :as dsp]` resolve `error/fail` cleanly.
  - In `dsp.cljc`'s `dsp/def`, keep the `when-not` check before `assoc` and throw via `error/fail` with kind `:invalid-definition` and context `{:dsp/definition '<name> :definition definition# :dsp/source '<source>}`.
  - In `sci.cljc`'s `'omkamra.dsp.capture` bridge map, expose `'fail` (or `'invalid-definition!` wrapping `error/fail` with `:invalid-definition`).
  - In `sci.cljc`'s embedded `dsp/def` macro, **move the `when-not` check before `assoc`** (matching `dsp.cljc`) and throw a canonical `:invalid-definition` error. Because `error/boundary` passes classified errors through untouched, it will surface as `:invalid-definition` rather than `:sci-error`.
  - Add a `:source`-stage refusal entry in `src/omkamra/dsp/harness/vectors.cljc` (`refusals`) covering an invalid `dsp/def` value (e.g. `(dsp/def bad 42)` and a `:struct` descriptor) so both JVM and browser refusal suites pin this behavior.
- **Acceptance criteria:**
  - Passing `42` or a `:struct` descriptor to `dsp/def` throws `ex-info` with `(:dsp/error (ex-data e)) => :invalid-definition` on JVM, CLJS static expansion, and SCI source evaluation.
  - `omkamra.dsp.tests.refusals` and the browser refusals check pass.

#### A2. Reuse `capture/source-of` in SCI `dsp/def` bootstrap (Note 2)
- **Files:** `src/omkamra/dsp/sci.cljc` (lines ~89–97, ~139–145)
- **Problem:** SCI's embedded `dsp/def` macro manually extracts `:dsp/source-line`, `:dsp/source-column`, `:line`, and `:column`, duplicating `capture/source-of` (`src/omkamra/dsp/capture.cljc:26–44`), which already reads those exact keys.
- **Changes:**
  - Expose `'source-of capture/source-of` in `sci.cljc`'s `'omkamra.dsp.capture` namespace map.
  - Replace the manual metadata extraction in SCI's `dsp/def` bootstrap macro with `(capture/source-of &form (ns-name *ns*))`.
- **Acceptance criteria:**
  - A descriptor bound via `dsp/def` in SCI carries the exact same `:source` map shape (including original `:line` and `:column` from annotated source) as JVM macro expansion.
  - `omkamra.dsp.tests.source-reader`, `omkamra.dsp.tests.equivalence`, and browser equivalence checks pass.

#### A3. Route `dsp/dump` through `source/prepare` (Note 5)
- **Files:** `src/omkamra/dsp/source.cljc`, `src/omkamra/dsp/debug.cljc`
- **Constraint:** `src/omkamra/dsp/tests/debug.clj:49–53` asserts `(is (identical? dsp/dump debug/dump))`, so `dsp/dump` must remain an alias/direct binding to `debug/dump` (`dsp.cljc:369, 379`). There is no circular require between `debug.cljc` and `source.cljc` (`source.cljc:20–28` does not require `debug.cljc`).
- **Problem:** `debug/dump` calls `compiler/stages` directly, bypassing `source/link-definition` and `source/evaluate`. So `dsp/dump` rejects source strings and ignores `:dsp/dependencies`, `:definitions`, `:namespaces`, and `:resolve` for unlinked descriptors.
- **Changes:**
  - Factor a portable `(source/prepare definition options)` helper in `source.cljc` returning `[unit compiler-options]`:
    - rejects `:evaluator` via `reject-evaluator!`;
    - if `string?`: evaluates via `source/evaluate`, merges `bundle-definitions`, supplied `:definitions`, and captured definitions (same precedence as `source/compile* :source`), then links with `link-definition`;
    - if `:compilation-unit`: passes through directly;
    - otherwise: links via `link-definition` (collecting `:dsp/dependencies`, merging `:namespaces` and `:definitions`, passing `:resolve`);
    - strips `front-end-options` from `options` for `compiler-options`.
  - Reuse `source/prepare` from `source/compile` (preserving `compile*` multimethod behavior or dispatching inside `prepare`).
  - Have `debug/dump` require `omkamra.dsp.source` and call `(let [[unit compiler-options] (source/prepare definition options)] (compiler/stages unit compiler-options))`.
  - Leave `(defalias dump debug/dump)` / `(def dump debug/dump)` untouched in `dsp.cljc`.
- **Acceptance criteria:**
  - `(identical? dsp/dump debug/dump)` remains true (`omkamra.dsp.tests.debug` passes).
  - `(dsp/dump unlinked-desc-with-deps opts)` matches `(dsp/dump (dsp/link unlinked-desc-with-deps opts) opts)`.
  - `(dsp/dump source-string {:definition ... :namespaces ...})` returns the same `:ir-text` and `:abi` as compiling that source string.
  - New tests in `omkamra.dsp.tests.debug` cover unlinked `:dsp/dependencies`, `:namespaces`, `:definitions`, `:resolve`, and source strings.

#### A4. Remove redundant `world` resolver in `dsp.cljc` (Note 6)
- **Files:** `src/omkamra/dsp.cljc` (lines ~10–12, ~25–26, ~283–292, ~338–349)
- **Problem:** On `:cljs`, `world` constructs `(registry/resolver (registry/seed {}))` — an atom holding `{}` plus a closure that always returns `nil` — duplicating `linker.cljc`'s `:cljs` fallback resolver (`linker.cljc:117–126`). It is also the sole reason `dsp.cljc` requires `omkamra.dsp.registry` on `:cljs`.
- **Changes:**
  - Remove `world` and the `:cljs`-only `[omkamra.dsp.registry :as registry]` require from `dsp.cljc`.
  - Have `:cljs` `dsp/compile` call `(source/compile definition (or options {}))` directly (matching `:clj`).
  - Update the docstrings at `dsp.cljc:10–12` and `dsp.cljc:338–339` so they no longer say the browser facade supplies an empty default resolver.
- **Acceptance criteria:**
  - No reference to `world` or `registry` remains in `dsp.cljc`.
  - Browser suite (`:js` and `:wasm` verdicts) passes unchanged.

#### A5. Audit & document IR error-kind split (Note 12)
- **Files:** `src/omkamra/dsp/ir/lowering.cljc` (lines ~59–64), `src/omkamra/dsp/ir/policy.cljc` (lines ~24–27), `src/omkamra/dsp/ir/inline.cljc` (if any throws need review)
- **Decision:** Audit every `error/fail` / `ex-info` in `ir/*`. Keep source/descriptor authoring errors as `:invalid-definition`, reclassify any genuinely malformed lowered-IR invariant violations (e.g. unlinked call / unknown IR op / unknown effect) to `:invalid-ir`, and explicitly document the rule in both `lowering.cljc` and `policy.cljc` docstrings.
- **Acceptance criteria:**
  - Every throw in `ir/*` matches the documented rule (`:invalid-definition` = bad author input; `:invalid-ir` = invalid lowered IR invariant).
  - Every kind in `error/kinds` remains covered by `harness/vectors.cljc` `refusals`.
  - `omkamra.dsp.tests.error`, `omkamra.dsp.tests.ir`, and `omkamra.dsp.tests.refusals` pass.

#### A6. Mention `kernels.wasm` in `hosts/jvm.clj` refusal text (Note 18)
- **Files:** `src/omkamra/dsp/hosts/jvm.clj` (lines ~65–67, ~87–89)
- **Changes:** Update both `voice-kernel` and `bus-kernel` refusal messages to name both `omkamra.dsp.kernels.js` and `omkamra.dsp.kernels.wasm`.
- **Acceptance criteria:** Refusing a `:wasm` artifact in `hosts.jvm/voice-kernel` or `hosts.jvm/bus-kernel` mentions both namespaces.

---

### Workstream B — Deduplication, Dead Code & Layering Cleanup (Notes 7, 8, 9, 13, 14, 19, 20)

#### B1. Remove legacy `:compiler-options` and `:ns` aliases (Note 7)
- **Files:** `src/omkamra/dsp/descriptor.cljc` (lines ~246, ~271, ~295–296, ~1066–1072), `src/omkamra/dsp/capture.cljc` (lines ~206–207)
- **Changes:**
  - Remove `:compiler-options` from `DefinitionSource`, `descriptor/normalize`, and `capture/capture-function`.
  - Grep the entire repository for `:ns` inside DSP source metadata maps; remove `:ns` from `SourceMetadata` and `source-location` if unused (or report any caller before removing).
- **Acceptance criteria:**
  - Only `:options` (and `:namespace`, if `:ns` is unused) are accepted by `descriptor/normalize`.
  - `omkamra.dsp.tests.descriptor`, `omkamra.dsp.tests.equivalence`, and `run-all!` pass.

#### B2. Remove tombstone keys from `ControlSource` schema (Note 8)
- **Decision:** Remove the tombstone keys now and rely on Malli's closed-map refusal.
- **Files:** `src/omkamra/dsp/descriptor.cljc` (lines ~160–166, ~767–770), `src/omkamra/dsp/tests/automation.clj` (line ~389)
- **Changes:**
  - Remove `:lane`, `:has-lane`, and `:shared` from `ControlSource` in `descriptor.cljc` and the custom rejection block at lines `767–770`.
  - Update `omkamra.dsp.tests.automation` (around line 389) to assert `:dsp/error :invalid-definition` from Malli's closed-map rejection.
- **Acceptance criteria:** Writing `:lane`, `:has-lane`, or `:shared` in `:process :controls` fails with `:dsp/error :invalid-definition`; `omkamra.dsp.tests.automation` and `omkamra.dsp.tests.descriptor` pass.

#### B3. Reuse `unwrap-reference` in `linker.cljc` (Note 9)
- **Files:** `src/omkamra/dsp/linker.cljc` (lines ~298–302, ~445–447, ~472–475)
- **Changes:** Replace both inline `(= 'quote (first ...))` conditionals in `resolve-return-struct` and `resolve-structs` with `(unwrap-reference ...)`.
- **Acceptance criteria:** No duplicated `quote`-unwrapping remains in `linker.cljc`; `omkamra.dsp.tests.linker` passes.

#### B4. Document `ir/inline.cljc` local counter & wrap 1-arity `lower-process` (Note 13)
- **Files:** `src/omkamra/dsp/ir/inline.cljc` (lines ~183–187), `src/omkamra/dsp/ir/lowering.cljc` (line ~3322)
- **Decision:** Keep `ir/inline.cljc`'s local deterministic atom counter (`inl__<n>__<name>`) because `names/fresh` only formats `<prefix><n>` and `prepare-for-target` runs after lowering; changing it would churn canonical IR snapshots with no determinism gain. Add a concise comment explaining this.
- **Additional fix caught in review:** Wrap 1-arity `lower-process` (`ir/lowering.cljc:3322`) consistently with 2-arity `lower-process` so both arities execute inside `names/with-fresh-names`.
- **Acceptance criteria:** Explanatory comment present in `ir/inline.cljc`; both arities of `lower-process` produce deterministic fresh names; `omkamra.dsp.tests.ir` and equivalence checks pass.

#### B5. Remove empty `src/omkamra/dsp/instance/` directory (Note 14)
- **Files:** `src/omkamra/dsp/instance/`
- **Changes:** Remove the leftover empty directory (`rmdir`).
- **Acceptance criteria:** `src/omkamra/dsp/instance/` does not exist in the working tree.

#### B6. Make `instrument/program.cljc` world-independent & break cycle with `hosts/jvm.clj` (Note 19)
- **Decision:** Option 1 — make `instrument/program.cljc` strictly world-independent (matching `synth/bundle.cljc`), add `hosts.jvm/instrument-pool` mirroring `hosts.browser/instrument-pool!`, and migrate all 22 JVM call sites.
- **Files:**
  - `src/omkamra/dsp/instrument/program.cljc` (remove `:clj` require of `omkamra.dsp.hosts.jvm` at line ~29; require explicit `:kernel` / `:bus-kernel` in `instrument-pool` on both `:clj` and `:cljs`, updating docstrings at lines ~451–480).
  - `src/omkamra/dsp/hosts/jvm.clj` (statically require `omkamra.dsp.instrument.program`, drop `requiring-resolve` in `compile-instrument`, add `instrument-pool` defaulting `:kernel` via `voice-kernel` and `:bus-kernel` via `bus-kernel`).
  - Migrate all **22** JVM call sites currently calling `instrument-program/instrument-pool` without explicit kernels:
    - `src/omkamra/dsp/examples/reference_synth.cljc:322` (1)
    - `src/omkamra/dsp/tests/reference.clj:535, 546` (2)
    - `src/omkamra/dsp/tests/synth.clj:1713, 1751, 1772, 1794, 2060, 2084, 2109, 2124, 2135, 2151, 2162, 2179, 2191` (13)
    - `src/omkamra/dsp/tests/sequencer.clj:296, 329, 346, 387, 433, 484` (6)
  - Grep `instrument-pool` across the entire repo during implementation to confirm no 23rd caller exists.
- **Acceptance criteria:**
  - `instrument/program.cljc` does not require `hosts.jvm`.
  - `hosts/jvm.clj` statically requires `instrument.program` and contains no `requiring-resolve`.
  - `hosts.jvm/instrument-pool` mirrors `hosts.browser/instrument-pool!`.
  - `omkamra.dsp.tests.reference`, `omkamra.dsp.tests.synth`, `omkamra.dsp.tests.sequencer`, and `run-all!` pass.

#### B7. Consolidate `definition-id` helpers (Note 20)
- **Files:** `src/omkamra/dsp/registry.cljc` (lines ~38–46), `src/omkamra/dsp/linker.cljc` (lines ~38–44), `src/omkamra/dsp/graph.cljc` (lines ~16–28)
- **Changes:**
  - Use `registry/definition-id` as the single authoritative implementation (`registry.cljc` has zero `:require`s and is explicitly designed as a dependency-free leaf).
  - Delegate/replace `linker.cljc`'s private `definition-id` and `graph.cljc`'s public `definition-id` with `registry/definition-id` (preserving `some? ns-name` so a `nil` namespace yields an unqualified symbol rather than `""/foo`).
- **Acceptance criteria:**
  - Only one `definition-id` implementation exists across `registry`, `linker`, and `graph`.
  - `(graph/definition-id {:name 'foo})` returns `'foo` (no empty namespace string).
  - `linker`, `combinators`, `library`, and `reference` tests pass.

---

### Workstream C — Naming & API Symmetry (Notes 10, 16)

#### C1. Rename `:cljs` `jvm-resolver` in `linker.cljc` (Note 10)
- **Files:** `src/omkamra/dsp/linker.cljc` (lines ~101–127)
- **Changes:** Rename the default resolver cleanly (`var-resolver` on `:clj` / `empty-resolver` on `:cljs`, or a shared `default-resolver` name).
- **Acceptance criteria:** No `:cljs` function is named `jvm-resolver`; `omkamra.dsp.tests.linker` and browser suite pass.

#### C2. Add `compile-artifact` to `targets/jvm.clj` (Note 16)
- **Files:** `src/omkamra/dsp/targets/jvm.clj` (lines ~1246–1482), `src/omkamra/dsp.cljc` (lines ~294–309)
- **Changes:**
  - Add `compile-artifact` to `targets/jvm.clj` accepting `artifact-base` (`{:keys [entry ir options] :as base}` — key is **`:ir`**, matching `compiler/artifact-base` at `compiler.cljc:50–58` and the other three backends at `interpreter.cljc:915`, `js.cljc:853`, `wasm.cljc:1706`).
  - Merge the compiled JVM result from `compile` (`:function`) or `compile-process` (`:process`), setting `:initialize (:reset compiled)` both on the top-level artifact **and** on per-instance maps returned by `:create-instance` (`targets/jvm.clj:1445–1474`).
  - Keep `compile` and `compile-process` as existing public helpers so direct callers/tests stay intact.
  - Update `(defmethod compiler/compile-target :jvm ...)` in `dsp.cljc:294–309` to construct `base` with `(compiler/artifact-base :jvm entry lowered abi options)` and pass it to `jvm/compile-artifact`.
- **Acceptance criteria:** All four backends expose `compile-artifact` with the same `base -> artifact` contract; `omkamra.dsp.tests.jvm` and `run-all!` pass.

---

### Workstream D — Documentation & Comment Accuracy (Notes 11, 15, 17, 21, 22, 23)

| Note | File(s) | Change |
|---|---|---|
| **Note 11** | `src/omkamra/dsp/ir/lowering.cljc` (lines ~10–13, ~62–63) | Update both the namespace docstring and `fail`'s docstring to reflect the split into `ir/inline.cljc` and `ir/policy.cljc`, and list `path-label` among public helpers. |
| **Note 15** | `src/omkamra/dsp/targets/jvm.clj` (line ~2) | Change `"f32-audio"` to reflect both `:f32` and `:f64` precision. |
| **Note 17** | `src/omkamra/dsp/compiler.cljc` (line ~467), `src/omkamra/dsp.cljc` (line ~65) | Change stale `dsp.clj` comments to `dsp.cljc`. |
| **Note 21** | `src/omkamra/dsp/synth.cljc` (line ~15), `src/omkamra/dsp/synth/pool.cljc` (lines ~40–43, ~293) | Remove dead `omkamra.dsp.synth.jvm` references (now `hosts.jvm` + `synth.bundle`) and update the outdated P10a/P10c voice-lifetime comment (tail-aware freeing via `:activity` is implemented). |
| **Note 22** | `src/omkamra/dsp/reference.cljc` (lines ~9, ~169), `src/omkamra/dsp/examples/reference_synth.cljc` (line ~17) | Replace dead `hosts.instrument` references with `omkamra.dsp.instrument.program` / `omkamra.dsp.hosts.jvm`. |
| **Note 23** | `docs/omkamra/dsp/ARCHITECTURE.md`, `src/omkamra/dsp/AGENTS.md`, `src/omkamra/dsp/library/doc.clj` | Maintain `docs/omkamra/dsp/ARCHITECTURE.md` as the top-level architecture guide (outside dated `YYYYMMDD-*` directories). Dated `docs/omkamra/dsp/YYYYMMDD-*` directories are historical records only and must not be linked as official docs from `AGENTS.md` or `ARCHITECTURE.md` (already updated in both files). Also check `src/omkamra/dsp/library/doc.clj:135`, which currently writes generated `LIBRARY.md` into `docs/omkamra/dsp/20261023-mvp/LIBRARY.md`, and consider moving its target to `docs/omkamra/dsp/LIBRARY.md`. |

- **Acceptance criteria:**
  - `docs/omkamra/dsp/ARCHITECTURE.md` exists and matches the actual source tree; neither `src/omkamra/dsp/AGENTS.md` nor `docs/omkamra/dsp/ARCHITECTURE.md` links to any `docs/omkamra/dsp/YYYYMMDD-*` directory as official documentation.
  - Grep for `hosts.instrument`, `synth.jvm`, `ir/optimize`, and `instance/jvm` finds no misleading live references in the edited files.

---

### Workstream E — Offline Rendering Features (Notes 3, 4)

**E1** (sync JS/Wasm runner) plugs directly into **E2** (portable chunk/bounce driver), so one bounce API drives `:interpreter`, `:jvm`, `:js`, and `:wasm`.

#### E1. Synchronous JS/Wasm offline process runner (Note 4)
- **Location:** `src/omkamra/dsp/hosts/browser.cljs` (e.g., `process-runner` / `wasm-process-runner` + `js-process-runner`, or one unified `process-runner` taking a loaded JS `createKernel` factory or `WebAssembly.Module` plus the compiled artifact).
- **Context:** In JS and Wasm, *loading/assembly* (`import(blobUrl)`, WABT `parseWat`, `WebAssembly.compile`) is async, while *execution* (`createKernel()`, `new WebAssembly.Instance(module)`, `process(...)`) is already synchronous. `instance.cljc` currently cannot drive `:js` or `:wasm` directly.
- **Requirements:**
  - Accept an already-loaded JS `createKernel` factory + `:js` artifact **or** a `WebAssembly.Module` + `:wasm` artifact.
  - **Precision:** Read precision from `(get-in artifact [:abi :precision])` (or `(get-in artifact [:physical-type :precision])`) — **never** top-level `(:precision artifact)`, which does not exist and would silently run `:f64` artifacts as `:f32`.
  - **Generator vs effect detection:** Check `(seq (:inputs abi))` and `(get-in abi [:inputs 0 :channels] 0)` (never `(:input-channels abi)`, which stays `1` for generators per `compiler.cljc:154` / `descriptor.cljc:836`).
  - **Runner map contract:** Return a map implementing `instance.cljc`'s artifact contract **with a default instance merged onto the runner itself** (matching `targets/interpreter.cljc:931–935` and `targets/jvm.clj:1475–1482`):
    - `:entry :process`, `:target`, `:abi`, `:create-instance`
    - default instance's `:invoke-context`, `:initialize`, `:reset`, `:destroy` (so `(dsp/process! runner ctx)` works directly as well as `(dsp/create-instance runner)`).
  - **Wasm instance creation:** Invoke exported `init`/`reset` on creation (`new WebAssembly.Instance(module)` starts with zeroed linear memory, unlike JS's `createKernel()` which invokes `init()` per `targets/js.cljc:741`), so non-zero state initializers are seeded before the first `process!` call.
  - **I/O & regions:**
    - Wire both `:input` (mono `Float32Array`/`Float64Array` or planar channel arrays when `(seq (:inputs abi))`) and `:output`.
    - Copy `instance/process!`'s flattened `(:lanes context)` and `(:shared context)` arrays into Wasm linear memory at `lanes-offset` / `shared-offset` before calling `process`, and pass them positionally for JS.
    - Handle `frames = 0` cleanly (no-op after validation).
  - **Validation & failure modes:**
    - Reject non-`:process` artifacts.
    - Default `:controls []` and `:sample-rate 0.0` (matching `targets/jvm.clj:1120`); validate `(= (count controls) (count (:controls abi)))`.
    - Reject `frames < 0`.
    - Reject mismatched input/output channel counts or buffer lengths shorter than `frames`.
    - On Wasm, check `frames <= :frame-capacity` and throw an unclassified `ex-info` matching `kernels/wasm.cljs:61–71` (do **not** invent a new `:dsp/error` kind, because `error/kinds` is a closed taxonomy pinned by `tests/error.clj:30–42` and `tests/refusals.clj:106–114`).
    - Handle processes with no `:init` or `:reset` lifecycle hooks without throwing on `create-instance`.
    - Refuse calls after `destroy!` via `instance/check-live!`.
    - Does **not** require `OfflineAudioContext` or Web Audio APIs.
- **Acceptance criteria:**
  - Browser checks render both a **generator** (0 inputs) and a **stereo effect** (with `:input`, non-zero `:state` initializer, `:lanes`, and `:shared`) synchronously through `dsp/process!` (direct on runner) *and* `dsp/create-instance` / `dsp/initialize!` / `dsp/process!` / `dsp/reset!` / `dsp/destroy!` on **both `:js` and `:wasm`**, at both `:f32` and `:f64`.
  - Output matches `:interpreter` under `harness.compare` (exact for `:js`, within Wasm tolerance for `:wasm`).
  - Wasm `frames > :frame-capacity`, negative `frames`, wrong control count, and post-`destroy!` calls all throw loudly.

#### E2. Portable offline bounce / chunk driver (Note 3)
- **Files:**
  - New: `src/omkamra/dsp/offline.cljc` (portable `.cljc`, no file I/O or host audio deps)
  - Small addition to `src/omkamra/dsp/sequencer.cljc`: add portable public accessors `sequencer?`, `sequencer-channels`, `sequencer-f64?`, `sequencer-max-block-frames` (since `Sequencer` at `sequencer.cljc:209` is a `deftype` that does not implement `RenderTarget` and exposes no shape accessors).
- **API:**
  - `bounce-process!` — drives a `dsp/process!` holder (`:interpreter`, `:jvm`, or E1's `:js`/`:wasm` runner).
  - `bounce-target!` — drives a `RenderTarget` or `Sequencer` (via `sequencer/render!` / `render-target/target-render!`).
  - Shared internal chunk loop, tail policy, output/sink handling, and progress/cancellation.
- **Options & exact contracts:**
  - `:frames` — total nominal main-phase frames (`nat-int?`). Required unless inferred from `:input` on `bounce-process!`.
  - `:sample-rate` — positive number (required).
  - `:block-size` — positive int (default `512`). **Capped across ALL targets** to `min(block-size, capacity)`:
    - for `bounce-process!`: cap by `:frame-capacity` / `:lane-stride` / `:shared-stride` whenever the target is `:wasm` **or** `:lanes`/`:shared` are used (since `instance.cljc:139, 152, 169` truncates per-block lane/shared slices to stride on every target);
    - for `bounce-target!`: cap by `target-max-block-frames` (or `sequencer-max-block-frames`).
  - `:input` — optional mono or planar input buffer (`bounce-process!` only; rejected on generators — checked via `(seq (:inputs abi))` — and on `bounce-target!`). Sliced per chunk (reused scratch array on JVM, `subarray` views on CLJS). Validate element type matches precision (`:f32` vs `:f64`) and length `>= :frames` up front.
  - `:controls` — positional control vector for `bounce-process!`.
  - `:lanes` / `:shared` — optional per-frame automation maps/regions for `bounce-process!`. Validate main-phase per-frame lane/shared lengths `>= :frames` up front; bare numeric `:shared` values broadcast cleanly.
  - **`:output` vs `:on-chunk` (mutually exclusive — reject if both supplied):**
    - `:output` — caller-owned preallocated output buffer. Fail up front if shorter than `:frames` (+ `:fixed-frames` or `:max-frames` for `:tail`).
    - `:on-chunk` — streaming sink `(fn [chunk offset frames])` invoked after each chunk. **`chunk` is a reused scratch buffer** (may be longer than `frames` on the last chunk; sinks retaining samples must copy `[0, frames)`).
    - Neither supplied — auto-allocate and return exact-sized `:output` (mono or planar array) trimmed to `rendered-frames`. For threshold tail draining, `:max-frames` is required so allocation is bounded.
  - `:tail` — optional tail-drain policy after `:frames`:
    - `:none` (default)
    - `{:fixed-frames n}` — render `n` extra zero-input frames (`n >= 0`)
    - `{:max-frames n :threshold eps :quiet-frames q}` — render zero-input chunks until `n` tail frames elapsed or output stays quiet for `q` consecutive frames. **Quietness rule:** a frame is quiet iff **all** output channels are finite and `(<= (abs sample) eps)` (`NaN` / non-finite is non-quiet).
  - **Tail `:lanes` / `:shared`:** If a process has a required (`:combine :replace`) lane or shared control, require explicit `:tail-lanes` / `:tail-shared` (map of control -> scalar constant or per-frame curve) when `:tail` is not `:none`; otherwise default to zeroed slices during tail drain. Bare numbers broadcast across each tail chunk; curves are validated `>= tail-frames`.
  - `:on-progress` — optional `(fn [{:keys [phase offset total-frames]}])` invoked after each chunk (`:phase` is `:main` or `:tail`).
  - `:cancelled?` — optional 0-arg predicate `(fn [] bool)` checked before each chunk; stops cleanly and returns `{:frames rendered :cancelled? true ...}` (with auto-allocated `:output` trimmed to `rendered`).
- **Return value:**
  `{:frames total-rendered :main-frames main :tail-frames tail :channels ch :precision prec :cancelled? bool}` plus `:output` when materialized (either caller-supplied or auto-allocated).
- **Acceptance criteria:**
  - `src/omkamra/dsp/tests/offline.clj` verifies:
    - single-block vs chunked bit-exact equivalence (generators, stateful effects, non-multiple block sizes like `1000 / 256`, `:lanes` / `:shared` slicing, and `:block-size > :lane-stride` capping on JVM/interpreter);
    - `frames = 0` with `:tail :none` renders zero chunks;
    - `:fixed-frames` and threshold tail drain (decaying tail, `:max-frames` cap, multi-channel quietness, `NaN` treated as non-quiet, required lane with `:tail-lanes`, missing `:tail-lanes` refusal);
    - `:on-chunk` streaming sink offsets/counts summing to total (and reused scratch handling);
    - mutually exclusive `:output` + `:on-chunk`, short `:output`, missing `:frames` without `:input`, `:input` on generator / `bounce-target!`, non-positive `:sample-rate`/`:block-size`, and `:f32`/`:f64` input type mismatch refusals;
    - `:on-progress` monotonicity and early exit on `:cancelled?` (with trimmed auto-allocated `:output`);
    - `bounce-target!` driving both a `RenderTarget` and a `Sequencer` with mid-block note events produces output bit-identical to manual `sequencer/render!` loops.
  - Browser check composes E1 + E2 to bounce both `:js` and `:wasm` processes synchronously without `OfflineAudioContext` and compares against `:interpreter`.

#### Test-suite registration & coverage-partition updates (required for E1 & E2)
- Register `omkamra.dsp.tests.offline` in **both**:
  - `src/omkamra/dsp/harness/suites.clj:51–82` (`jvm-namespaces`)
  - `src/omkamra/dsp/tests/suite.clj:22–57` (`:require` list)
- For the new browser checks in `src/omkamra/dsp/harness/testbed.cljs`, update **both**:
  - `src/omkamra/dsp/harness/suites.clj:89–162` (group needles, respecting `DSP-T5` and avoiding `:doubled` overlap with `"JavaScript "` / `"Wasm "`)
  - `src/omkamra/dsp/tests/suites.clj:23–140` (`recorded-check-names` and its exact row/group/suite/needle counts)

---

## 3. Implementation Order

1. **Docs & zero-risk cleanup** — B5 (empty dir), D (Notes 11, 15, 17, 21–23 including moving `CURRENT_ARCHITECTURE.md` → `docs/omkamra/dsp/ARCHITECTURE.md` and updating `AGENTS.md`), A6 (`hosts/jvm.clj` text), B3 (`unwrap-reference`), C1 (`empty-resolver`).
2. **Core consistency & hygiene** — A1 + A2 (`dsp/def` check-order + error + `source-of` + `refusals` entry), A4 (drop `world` + update docstrings), B1 (`:compiler-options` / `:ns`), B2 (remove tombstone keys + update `tests/automation.clj`), B7 (`definition-id`), B4 (`inline` comment + `lower-process` 1-arity `with-fresh-names`), A5 (IR error-kind audit).
3. **API & layering improvements** — A3 (`source/prepare` + `debug/dump`), C2 (`targets/jvm/compile-artifact` + per-instance `:initialize`), B6 (world-independent `instrument/program.cljc` + `hosts.jvm/instrument-pool` + 22 call sites).
4. **Offline rendering features** — E1 (sync JS/Wasm runner) → `sequencer.cljc` accessors → E2 (`offline.cljc` bounce driver) → JVM & browser tests + suite/coverage registration.
5. **Final gate** — `(omkamra.dsp.tests.suite/run-all!)` green across `:jvm`, `:js`, `:wasm`, parity, coverage, and budgets.
