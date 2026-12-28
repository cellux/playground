# omkamra.dsp — Current Status (2026-12-27)

A complete snapshot of `omkamra.dsp` as of baseline commit **`b0e79fc`** (last
code commit **`1f99826`**, *P13e dropped*; `b0e79fc` only reorganized docs).
Read this before starting implementation under [`PLAN.md`](PLAN.md).

> **Since this snapshot.** Section 1's audit bugs are fixed and Section 2's option
> is in, P14 and P15 are done, H1's steps 5a–5c are done, and `ir.cljc` has been
> split into `omkamra.dsp.ir.*` (`D120`/`D121`) — so every `ir.cljc:NNNN`
> reference below names `b0e79fc`'s file rather than today's, and the line-numbered
> inventory no longer describes the tree. Bug 2 (the Wasm bus kernel's initial
> `reset`) and bug 3 (the per-voice adapter's `status` and its latched event set)
> now have browser checks, and C6's remaining acceptance items (channel lanes,
> shared controls, `:activity` freeing, per-slot reset, and the lifecycle messages)
> are checked by `D137`. What is left of the completion plan is nothing -- see
> [`PHASES.md`](PHASES.md) for the live per-slice record and the handoff at the end
> of [`DIARY.md`](DIARY.md) -- and the snapshot itself is left as it was.

---

## 1. Executive Summary

- **Completion estimate:** the compiler, its four backends, and the runtime are
  complete, the release-gate work of `PLAN.md` §7 (P16) is done, and the plan's last
  tail -- H1's remaining acceptance items and the browser halves of bugs 2 and 3
  (`D137`) -- is done.
- **Where the work stands:** [`PHASES.md`](PHASES.md) is the live per-slice record
  and the last entry of [`DIARY.md`](DIARY.md) is the handoff. C1 (bug fixes), C2,
  C3, C4, C5, **C6** (`D137`), and **C7 (P16) are done**; nothing in the plan is
  open.
- **Completed MVP workstreams** (see [`../20261023-mvp/PHASES.md`](../20261023-mvp/PHASES.md)):
  - **P0–P13:** P13a–P13d complete; P13e dropped (`D93`, error boundary moved to P15).
  - **M (M1–M5):** Instrument parameters, modulation matrix, lanes, shared controls.
  - **F (F0–F5):** Voice fusion deployed through pool, instrument, lanes, and worklets.
  - **H2–H5:** Post-mix bus lanes/shared (`D67`), per-channel lane (`D68`), stateless fused slot identity (`D70`), array fields in arrays of records (`D71`).
  - **Standard library:** 9 `.cljc` modules (`src/omkamra/dsp/library/*.cljc`, 809 lines) complete with no stubs.
- **Last recorded test run** (after the follow-up work, `D139`–`D143`):
  - JVM: **386 tests / 3,400 assertions / 0 failures / 0 errors**, over 30 test
    namespaces
  - Browser: **81/81 checks**
  - Target verdicts (`run-all!`, the gate since `D133`): **JVM 386 tests,
    JavaScript 58/58 rows, Wasm 58/58 rows, shared 1/1**, 341 parity cases with 0
    gaps, and the partition reading total (81 checks: js 22, wasm 22, shared 36,
    umbrella 1, none unowned) — 89s, against 146s for the same verdicts run as
    three page runs. Six JVM budgets met and three on each browser target, and the
    runtime zero-allocation arm green on four adapter render paths. `run-everything` was folded into it: with the
    browser verdicts read out of one page run the two calls cost the same, and one
    gate is one answer.
  - Parity: **341 cases, 0 gaps** (the parity table counts the *catalog*'s cases;
    the vectors' swept cases and 20 refusals are separate tables with their own
    checks, so adding one cannot quietly change what the quoted 341 means)
  - `clj-kondo` and `cljfmt` clean across the sources
- **What has closed since:** the note above the table, and [`PHASES.md`](PHASES.md)
  per slice. H1's acceptance list has nothing unchecked: the last items
  (channel lanes, shared controls, `:activity` freeing, per-slot reset, and the
  lifecycle messages) and the browser halves of bugs 2 and 3 are in (`D137`).
- **Not yet done:** nothing. What had been listed here is all closed:
  - **P16** — in:
    - the shared `.cljc` modules (**done**): one comparator, the systematic
      operator vectors and the refusal table;
    - the three nREPL target suites (**done**, `run-all!` as the gate) and the
      document reconciliation (**done**);
    - the budget **sensors** (**done**, `D134`/`D135`): six JVM budgets with
      measured limits — allocation over a no-op process, latency, throughput (a
      floor, `:compare :at-least`), and the pool's worst-case counters — and three
      on each browser target, measured in the page for the timings and through CDP
      for the allocation a page cannot see, with the instrument's own floor taken
      out in the same run;
    - the **static** zero-allocation arm (**done**, `D134`): the emitted worklet
      modules scan for a view, a fresh literal, a spread or a bound function in
      their `process()` path, with §7's closure and `apply` patterns dropped as
      false positives on emitted code;
    - the **worklet-isolate CDP** runtime arm (**done**, `D135`): the attach
      attempt is made and reported every run, and the adapter's `process()` is
      measured on the page's main thread — §7's documented fallback — for both
      targets and both precisions, with a retained-allocation control, a
      rendered-sample guard, and a bound expressed as a fraction of that control;
    - the **testbed dedup** (**done**, `D136`, the last P16 item): the page's 29
      `createObjectURL` sites and the host's 2 are one creation site behind four
      loaders (`module-url`, `import-module!`, `import-modules!`,
      `add-module-text!`) in `hosts/browser.cljs`; the page's private
      `dynamic-import`, `compile-wasm` and `wat->bytes!` are gone, WABT is loaded
      once per page instead of twice, and the page went 5,341 → 5,204 lines. The
      standard `WebAssembly.instantiate`/`Module` calls that remain are
      site-specific glue, not a wrapper. `tests/harness.clj` holds it (with its
      `R5`).

---

## 2. Roadmap Gap Summary vs `20261023-mvp`

| Area | Status | Notes |
|---|---|---|
| Core language, IR, linking, 4 targets | Done | Bugs in `lower-call`, `inline-value`, `:array-id`, `check-function-entry!` for `:jvm`, `f64-sin-cos`, operand re-emission |
| Browser compilation (SCI + Squint + WAT) | Done | `compiler equivalence` 60/60, `source equivalence` 8 cases + reference synth |
| Wasm ABI & memory layout (`P12`) | Done | Redundant metadata keys (`:memory` flat offsets omit `:shared-offset`; repeated `:abi`/`:module`/`:metadata`/`:wasm-abi`) |
| WABT assembly (`D73`) | Done | Pinned to `"wabt": "1.0.39"` in `package.json`; the browser host assembles (`hosts/browser.cljs`), and the page's own WABT loader is gone (`D136`) |
| Standard library (`P7`) | Done | `library/doc.clj` writes to stale nonexistent path; minor stale docstrings |
| Voice pool, fusion, bus, modulation | Done | `fused-jvm-kernel` missing `:reset!` NPE; `wasm-bus-kernel` skips initial `reset`; host modulation & sequencer allocate |
| P14 — Worklet installation | **Done** | Artifact-driven installation through `hosts/browser.cljs`; symmetric standalone JS/Wasm adapters with no `squint_core` import; canonical Wasm `:regions` metadata; a zero-allocation audio callback (`D102`/`D103`) |
| H1 — Worklet pool runtime | **Done** | The pool's own port API, lanes, AudioWorklet parameters, and sample-accurate mono and planar note dispatch (`D123`–`D125`), and the last acceptance items (`D137`): channel lanes, shared controls, `:activity` freeing, per-slot reset, and the lifecycle messages |
| P15 — Safety, diagnostics, optimization | **Done** | The `:dsp/error` envelope, static diagnostics, debug dumps, conservative `:optimize true`, and the zero-allocation host paths (`D106`–`D119`) |
| P16 — Conformance & release gates | **Done** | One comparator, the operator vectors, the refusal table, three target suites behind one gate, the budget sensors, and the testbed dedup (`D126`–`D136`) |

Every defect named in the Notes column of this table has since been fixed, and the
row's Status says which workstream owned it.

---

## 3. Concrete Bugs & Semantic Discrepancies Found

*The audit as written on 2026-12-27, kept as the input the work was planned from —
its line numbers are that baseline's, as the note above says. Every bug below has
since been fixed, and [`PHASES.md`](PHASES.md) C1 names each one's regression
test. Where a bug's behaviour is only observable in the page it has a browser
check too — including the two named in the note at the top of this file (the
per-voice adapter's `status` and its latched event set, and the pool worklet's
constructor error).*

*No `TODO`, `FIXME`, `HACK`, `XXX`, `not yet`, or `unimplemented` markers exist under `src/omkamra/dsp*`.* The following are real code defects discovered by audit:

### Critical / functional bugs

1. **`fused-jvm-kernel` NPE on containment reset** — `src/omkamra/dsp/kernels/jvm.clj:179-198`
   - In the fused branch of `create-voice`, `current` never sets `:reset!`, yet line 198 binds `:reset! (:reset! held)` → `nil`.
   - `mixing/mix-block!` (`src/omkamra/dsp/kernels/mixing.cljc:195`) calls `((:reset! voice))` on a non-finite block → `NullPointerException` on the audio thread.
   - The other 3 fused kernels (`interpreter.cljc:110`, `js.cljs:154`, `wasm.cljs:294`) set `:reset!` properly.
2. **`wasm-bus-kernel` skips `reset` on instantiation** — `src/omkamra/dsp/kernels/wasm.cljs:417-436`
   - Unlike `wasm-kernel` (lines 224–228, 254–255, `D59`), `create-bus` never invokes `reset`, so bus stages with non-zero state initializers start at zero.
3. **`worklet_adapters/js.cljs` `"status"` ignores `this.ready`** — `src/omkamra/dsp/worklet_adapters/js.cljs:104-105`
   - Replies `{type: "ready"}` unconditionally even if constructor threw into `catch` (lines 117–120).
   - Once an event sets a control, `event-set[control] = 1` (line 182) stays latched forever (no reset handler).
4. **`float->int` diverges on all 5 execution paths**
   - Interpreter (JVM) (`targets/interpreter.cljc:148-151,709-710`): `(int value)` → throws on `NaN`, `±Inf`, out-of-range.
   - Interpreter (CLJS) (`targets/interpreter.cljc:148-151,709-710`): `(bit-or value 0)` → `0` for `NaN`/`±Inf`, wraps mod 2³².
   - JVM bytecode (`targets/jvm.clj:597-599`): `d2i`/`f2i` → `0` for `NaN`, saturates to `INT_MIN`/`INT_MAX`.
   - JS (`targets/js.cljc:508-510`): `__dsp_i32(Math.trunc(x))` → `0` for `NaN`/`±Inf`, wraps mod 2³².
   - Wasm (`targets/wasm.cljc:528-529`): `i32.trunc_{f32,f64}_s` → traps on `NaN`, `±Inf`, out-of-range.
   - *Decision in `PLAN.md`:* configurable `:float->int` (`:saturating` default, `:native` opt-in).
5. **`lower-call` `:effects` truthiness bug** — `src/omkamra/dsp/ir.cljc:1567`
   - `(if partition-base #{:call :read-state :write-state} #{:call})` checks an integer `>= 0` (always truthy), tagging stateless calls as stateful. Should check `(pos? partition-size)`.
6. **`:array-id` always `nil` in `:dynamic-array-index` diagnostics** — `src/omkamra/dsp/ir.cljc:2639` vs `1141-1146,1189-1195`
   - `lower-array-load` / `lower-array-store` never attach `:array-id` (same fallback at `interpreter.cljc:573`).
7. **`inline-value` skips `:buffer-load` `:index`** — `src/omkamra/dsp/ir.cljc:2998-3053`
   - Falls through without recursing into `(:index expr)` (unlike `rebase-expression` at line 2958).
8. **`check-function-entry!` bypassed for `:jvm`** — `src/omkamra/dsp/compiler.cljc:384-394` vs `src/omkamra/dsp.clj:180-195`
   - Only runs in `compile-target :default`; stateful/local-array `:function` compiled for `:jvm` fails deep inside bytecode emission (`jvm.clj:539`).
9. **`:wasm-math` silently ignored on non-Wasm targets** — `src/omkamra/dsp/targets/capability.cljc:106`
   - Only validated when `wasm-math-at` is truthy.
10. **`targets/js.cljc` `zero-initializer?` misses `:boolean` `false`** — `src/omkamra/dsp/targets/js.cljc:614-627`
    - Unlike `ir.cljc:3315` and `targets/wasm.cljc:1161`.
11. **`targets/wasm.cljc` `f64-sin-cos` lacks huge-finite guard** — `src/omkamra/dsp/targets/wasm.cljc:740`
    - Guards `NaN` and `±Inf`, but finite `|x|` above ~`1.45e19` can trap on `i64.trunc_f64_s`.
12. **`instrument/program.cljc` `set-bus-control!` ignores `:shared` bus controls** — `src/omkamra/dsp/instrument/program.cljc:322`
    - Checks only `:bus-control-names`; `set-bus-lane!` (line 299) also does not validate lane names.
13. **`synth.cljc` bare `Math/pow` without reader conditional** — `src/omkamra/dsp/synth.cljc:168`
    - Breaks CLJS portability for `note->frequency`.

### Harness, testbed & doc bugs

14. **`harness/browser.clj:391` `bench!` throws** — passes undestructured `views` (resolves to private `def views` map at line 232 instead of option).
15. **`harness/testbed.clj:736` `?inline=1` broken** — returns `:inlined`/`:called`, while `harness/bench.clj:93` checks `(= :fused-inlined arm)`.
16. **`harness/testbed.clj:336-341` `squint-wasm-worklet`** — compiles `one-pole` at `:f32` only and uses its descriptors for both `:f32` and `:f64`.
17. **`harness/testbed.cljs:1157,1313` missing `(:memory plan)`** — `conformance/plan` (`conformance.clj:109-145`) never includes `:memory`, so `input-offset` and `output-offset` silently evaluate to `0` in `wasm-independence-test` and `wasm-invariance-test`.
18. **`harness/testbed.cljs:423,428`** — catch blocks log `(:case c)` instead of `(:id c)`.
19. **`harness/testbed.cljs:1106` vs `1117`** — `wasm-table-cos-accuracy-test` asserts `(* 1.2 sin)` while printing `(* 1.5 sin)`.
20. **`harness/testbed.cljs:3380-3385`** — duplicate `when (selected? selection "fused worklet")` check.
21. **`library/doc.clj:126` stale output path** — writes to nonexistent `src/omkamra/dsp/docs/mvp/LIBRARY.md` instead of `docs/omkamra/dsp/20261023-mvp/LIBRARY.md` (affects `tests/library.clj:189`); line 27 typo `"CSP"` instead of `"DSP"`.
22. **Stale doc refs after `b0e79fc`** — `RULES.md:9-11`, `docs/omkamra/dsp/20261023-mvp/README.md:33`, `PLAN.md` (old namespaces `omkamra.dsp.interpreter`, `acceptance`, `testbed`, P8 multi-instance, D72 WABT pin, P13b/d status, "57 tests"), `TESTING.md:191-196` & `tests/equivalence.clj:63-68` (old 8 skipped library defs), `library/{math,effect,control}.cljc` stale docstrings, `synth/pool.cljc:700` stale `set-pan!` docstring, `examples/demo_synth.clj:43-46` stale docstring.

---

## 4. Real-Time Safety Hazards & False Claims

- **`instance.clj:94-95` per-call allocation:** `real-region?` creates `(class (double-array 0))` and `(class (float-array 0))` on every `process!` call with lanes/shared instead of caching classes at top level.
- **Unhinted `alength` (reflective allocation on JVM, `D26`):**
  - `targets/jvm.clj:896,899` (`check-lanes!`) and `922,925` (`check-shared!`) — despite `real-array-length` at lines 763–770.
  - `targets/interpreter.cljc:332,335,341,344,348,352,386,389,395,398,630` — despite `buffer-length` at lines 125–131.
- **`synth/pool.cljc:25-29` claims never to throw**, yet `note-on!`, `note-off!`, `all-notes-off!`, and `render!` call `check-live!` (derefs `atom` + throws `ex-info` at lines 439–443), `poly-note-on!` throws on `(neg? index)` (line 971), and `render!` throws on negative/oversized `frames` (lines 1278–1283).
- **`examples/reference_synth.cljc:364-365` claims `render!` "Allocates nothing"**, yet calls `reference/apply-modulation!` (`reference.cljc:136-146`) → `modulation/{instrument-state,instrument-reducer,publisher}` (`modulation.cljc:222-274,323-377`), which allocate persistent maps/vectors/seqs and mutate `atom`s every block per voice.
- **`sequencer.cljc:29-31` claims `render!` "allocates nothing"**, yet allocates closures, a context map, iterates `(vals pools)`, and resets two `atom`s (`sequencer.cljc:213-249`).
- **`schedule.cljc:150-165,209-214`**: `apply-parameter-events!` allocates via `assoc`; `render-block!` allocates a fresh context map per segment.
- **`worklet_adapters/js.cljs:188`**: `(.subarray out ...)` allocates typed-array wrapper views inside `process()` on event-split sub-blocks.
- **`instrument/program.cljc:367-379`**: no non-finite containment on post-mix bus output.
- **No browser/worklet zero-alloc test exists today** (only static metadata `:realtime {:allocations? false}` is asserted in `tests/js.clj:136-137`).
- **JVM `ThreadMXBean` allocation checks are bounded, not zero** (and silently skip if unavailable): `tests/jvm.clj` (`baseline + 4 * calls`), `tests/synth.clj` (`2048` bytes/cycle), `tests/reference.clj` (`4096` bytes/cycle audio, `262144` bytes/step off-thread).
- **Positive note:** Hot loops in `mixing.cljc`, `pool.cljc`, `event.cljc`, `schedule.cljc`, and `kernels/jvm.clj` are carefully primitive-hinted; `event.cljc` is lock-free (`AtomicLong`/`AtomicReferenceArray`). No explicit locks or logging exist in runtime audio paths.

---

## 5. Domain Separation Irregularities (JVM / JS / Wasm / Shared)

1. **Missing browser host counterpart:** `src/omkamra/dsp/hosts/` only has `jvm.clj`; browser kernel/bus assembly lives ad-hoc in `harness/testbed.cljs` (`2798,2823,2943,2982,3074,3113`). Docstrings in `hosts/jvm.clj`, `synth/bundle.cljc`, and `kernels/*` mispoint callers to `kernels.js`.
2. **JVM assumptions in `.cljc`:**
   - `synth/bundle.cljc:16-19,93,133` defaults `:target` to `:jvm` and uses `#?(:clj (requiring-resolve ...))` at line 51.
   - `instrument/program.cljc:23-136` wraps all instrument/bus lowering in `#?(:clj ...)`, and lines 208–232 throw on `:cljs` for missing `:kernel`/`:bus-kernel`.
   - `examples/reference_synth.cljc:275-301` wraps `build-instrument`/`reference-synth` in `#?(:clj ...)`.
   - `synth/pool.cljc:163-173` allocates `js/Float64Array` in `make-longs` (whereas `event.cljc:72` uses `js/Int32Array`).
3. **Compiler / target coupling & asymmetry:**
   - Target list `[:interpreter :jvm :js :wasm]` repeated in `descriptor.cljc:26,198`, `targets/capability.cljc:30-46`, and `compiler.cljc:388-394`.
   - `compiler.cljc:24-27` statically requires `interpreter`, `js` (which requires `squint.compiler`), and `wasm`, while `:jvm` registers via `defmethod` in `dsp.clj:180-195` (which also pulls `malli` + `squint` just to load JVM macros).
   - `compiler.cljc:30-44` hardcodes `:views {:jvm ... :js ... :wasm ...}`.
   - `ir.cljc:14` requires `targets.capability` (inverted front-end → targets dependency).
   - `source.cljc:25` eagerly requires `sci.cljc` (pulling `sci`, `combinators`, `source-reader` even for `:evaluator :native`).
   - `targets/capability.cljc:55` hardcodes `(= :interpreter target)`.
4. **Extension / facade mismatches:**
   - `instance.clj` claims target-neutrality (`D89`) but is `.clj` and uses `double-array`/`float-array`.
   - `dsp.clj` (272 lines) re-exports `link` and `instance/*`; `dsp.cljs` (49 lines) only defines `compile`.
   - Kernel constructors take `precision` inconsistently (options map vs 3rd/4th positional arg vs read from `abi`/`ir`/`artifact`).
   - `library_registry.cljc:16-24,41-50` lists the 9 library namespaces twice.
   - `examples/demo_synth.clj` is JVM-only and uses a legacy hand-rolled modulation loop rather than `omkamra.dsp.modulation` / `omkamra.dsp.instrument`.
   - `examples/reference_synth.cljc:118` uses hardcoded `white-noise 12345` seed for every voice.
   - `combinators.cljc:113,329` and `graph.cljc:105` use `clojure.core/gensym` rather than `omkamra.dsp.names`.
   - `harness/conformance.clj` is `.clj` despite containing portable comparison/coverage/parity logic.
   - `harness/browser.clj:262-275` hardcodes Linux `chrome-headless-shell-linux64/chrome-headless-shell`.
   - `harness/testbed.cljs` hardcodes `44100.0`/`48000.0` sample rates, `js/Float32Array`, `256` frames, `5000` ms timeouts, and URL paths.

---

## 6. Code Duplication Inventory

| Area | Locations | Notes |
|---|---|---|
| **Voice kernels bypass `kernels/regions.cljc`** | `kernels/{interpreter.cljc,jvm.clj,js.cljs,wasm.cljs}` | Bus kernels reuse `regions`, voice kernels inline layout/offset/write — preventing scalar broadcast on voice `write-shared!` (forcing `pool.cljc:241-249` workaround) |
| **Fusion validation, `slot-rows`, `partition-specials`** | All 4 voice kernels | Identical checks, mapping loops, and bit-sorted specials |
| **Fused refcounted `create-voice`/`destroy-voice!`** | All 4 voice kernels | Identical `created`/`current` volatiles + `(mod @created slots)` / `(inc (quot @created slots))` |
| **`write-voice-controls!` & `read-specials!`** | All 4 voice kernels | Same indexing structure |
| **Bus kernel region/closure boilerplate** | All 4 bus kernels | Identical stride/layout/region/`:write-lane!`/`:write-shared!` setup |
| **`mix-voice!` vs `copy-region!`** | `kernels/wasm.cljs:365-370` vs `380-392` | Duplicate loop in same file |
| **Worklet adapter boilerplate** | `worklet_adapters/{js,wasm}.cljs` | Fallback `one-pole` defaults, `control-offset`, `process-args`, channel clamp/zero-fill; `wasm.cljs:100-124` duplicates validity check |
| **Identifier/ID mangling** | `targets/{js,wasm,jvm}` (6 sites) | Slight regex inconsistencies (`$` allowed in JS/JVM, not Wasm `mangle-id`) |
| **Buffer/state validation helpers** | `targets/interpreter.cljc:323-401` vs `targets/jvm.clj:757-853` | ~80 lines each, structurally parallel |
| **`zero-initializer?`** | `ir.cljc:3299-3316`, `targets/js.cljc:614-627`, `targets/wasm.cljc:1150-1161` | JS misses boolean `false` |
| **Taylor factorial coefficients** | `targets/wasm.cljc:643-650` vs `691-698` | Character-for-character identical |
| **`macro-aliases`/`macro-refers`/`source-of`** | `dsp.clj:29-41` vs `sci.cljc:49-65,93-107` | Duplicated in embedded SCI bootstrap string |
| **`buffer-access-form?`** | `linker.cljc:277-288` vs `ir.cljc:846-857` | Identical syntactic walk |
| **Callee ABI flag predicates** | `targets/{js,wasm,jvm}` (6 sites) | Same `(or (seq (:region-slots def)) (:lane-region? def))` rule |
| **`lane-region`/`shared-region` flattening** | `instance.clj:97-140` vs `142-193` | ~45 lines each |
| **Operand re-emission (no hoisting)** | `targets/js.cljc:441-449`, `wasm.cljc:540-559,585-596`, `jvm.clj:370-381` | Exponential growth on nested `copysign`/int `min`/`max` |
| **Wasm redundant artifact metadata** | `targets/wasm.cljc:1430-1444,1482-1508` | Flat offsets omit `:shared-offset`; repeated `:memory`/`:exports`/`:physical-type` |
| **Scalar comparison & Wasm tolerance** | `conformance.clj:203-250`, `testbed.cljs:68-115`, `diff.cljc:29-40` | Triplicated; `conformance.clj` `:wasm` method is dead |
| **Bundle/source endpoints** | `harness/testbed.clj` (11+ fixtures) | Repeated `{bundle, source}` boilerplate |
| **JS blob-URL / Wasm instantiate wrappers** | `harness/testbed.cljs` (~12 copies) | Identical import/revoke & compile/instantiate blocks |
| **Mismatch/diff helpers** | `harness/testbed.cljs` (`worst-abs-diff`, `max-abs-diff`, `first-mismatch`, `describe-mismatch`) | 4 overlapping helpers |
| **Duplicate fixture definitions** | `bounded-loop-definition` (`testbed.clj:18-34`, `tests/wasm.clj:122-135`); `lane-in-callee` (`call_fixture.cljc:65-72`, `fixtures.clj:598-604`) | Divergent arities on `lane-in-callee` |
| **`equivalence.cljs` loops & seeding** | `equivalence.cljs:173-208` vs `255-289`; `37-42` vs `321-323` | Duplicated JS/Wasm compile-diff and `registry/seed` |

---

## 7. Dead Code & Oversized Files

- **Dead leftovers:**
  - `targets/jvm.clj:1240-1241,1263`: unused `channel-slot` local (leftover from `D40`).
  - `targets/wasm.cljc:1249-1250`: unused `$channel` local (leftover from `D40`).
  - `targets/js.cljc:115,213`: unused `channels` parameter threaded through lowering.
  - `descriptor.cljc:31,203`: `:optimize` option validated/defaulted, never read.
  - `ir.cljc:3382-3391`: `expression-operators` has zero callers.
  - `harness/conformance.clj:239-245`: dead `:wasm` `within-tolerance?` method.
- **Oversized monolithic files:**
  - `src/omkamra/dsp/harness/testbed.cljs` — **3,521 lines** (mixes conformance, integration tests, worklets, WABT, UI, benchmarks)
  - `src/omkamra/dsp/ir.cljc` — **3,391 lines** (lowering, inlining, target-prep, canonical serialization, diagnostics, policy)
  - `src/omkamra/dsp/tests/synth.clj` — **1,720 lines** (61 deftests)
  - `src/omkamra/dsp/targets/wasm.cljc` — **1,509 lines**
  - `src/omkamra/dsp/targets/jvm.clj` — **1,406 lines**
  - `src/omkamra/dsp/harness/testbed.clj` — **1,002 lines**

---

## 8. P15 Error-Boundary Status (Per Namespace)

| Namespace | `:dsp/error` keys today | Missing |
|---|---|---|
| `capture.cljc` | `:invalid-definition` | `:target`, `:precision` (N/A at capture) |
| `descriptor.cljc` | `:invalid-definition` | consistent `:dsp/form` |
| `linker.cljc` | `:invalid-definition`, `:cyclic-dependency` | omitted on several throws (`44,53,99-116,356-365`) |
| `ir.cljc` | `:invalid-definition`, `:invalid-ir` | no `:dsp/source`, `:dsp/path`, `:dsp/definition`, `:target`, `:precision` |
| `compiler.cljc` | `:unsupported-capability`, `:invalid-definition`, `:unsupported-option` | 3 throws have no `:dsp/error` (`381,392,422`) |
| `sci.cljc` | **none** | SCI read/eval/macro exceptions propagate unwrapped |
| `targets/{interpreter,js,wasm,jvm}` | **none** | bare `ex-info` with ad-hoc maps |

---

## 9. Toolchain Wiring Snapshot

- **WABT:** `package.json:7` `"wabt": "1.0.39"` (matched by `targets/wasm.cljc:1465-1466`, guarded by `tests/wasm.clj:85-96`). Used only in `harness/testbed.cljs:28,583-595`.
- **Squint:** `deps.edn:20` `0.15.212`. Used by `targets/js.cljc:34` (standalone modules, zero `squint_core` refs) and `harness/testbed.clj:14,297-341` (compiles `worklet_adapters/{js,wasm}.cljs` on demand with `{:elide-imports true}` + prepended `squint-core`).
- **SCI:** `deps.edn:21` `0.15.59`. Used by `sci.cljc:26` → `source.cljc` (runs on both JVM and browser).
- **Shadow:** `deps.edn:129` `3.5.8`. Two builds in `shadow-cljs.edn`:
  - `:omkamra.dsp.harness.testbed` (stubs `"fs"` and `"process"` to `src/omkamra/dsp/wabt-fs-stub.js` for WABT's Emscripten bundle).
  - `:omkamra.dsp.worker` (`:devtools {:enabled false}`, `:web-worker true`, entry `omkamra.dsp.worker/init`).
- **CI / build scripts:** None (`.github/` absent; `Makefile` only starts nREPL).
