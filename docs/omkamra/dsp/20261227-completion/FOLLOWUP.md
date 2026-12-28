# omkamra.dsp — Completion Follow-up Checklist

> **Resolved.** Every item below is settled. Section 1's bugs are fixed; Section 2's
> "implement or defer" items are decided in [`DECISIONS.md`](DECISIONS.md)
> `D139`–`D143`; Section 3's documentation is reconciled. The unchecked `- [ ]`
> boxes are the audit's original state, kept as the input the work was planned
> from — they are **not** open. The second audit's tail
> ([`FOLLOWUP2.md`](FOLLOWUP2.md)) is the follow-on record.

Findings from the post-implementation audit of `b0e79fc..03fecbd` against
[`PLAN.md`](PLAN.md) (2026-12-28). Resolve every item below before declaring
the `20261227-completion` milestone closed.

## Ground rules

- Follow [`../../../../RULES.md`](../../../../RULES.md): run tests and Shadow
  rebuilds in the running dev JVM (`R1`/`R2`), reload with
  `omkamra.dev.tools/reload` (`R3`), lint/format changed paths with
  `clj-kondo`/`cljfmt` (`R4`), prove every new/changed check can fail (`R5`),
  and verify ClojureScript changes in the target browser runtime (`R8`).
- Do **not** revert completed, verified work (`D97`–`D137`, `ir/*`
  decomposition, `capabilities.cljc`, canonical Wasm `:regions`, `error.cljc`,
  `debug.cljc`, `compare.cljc`, `vectors.cljc`, `cdp.clj` fallback,
  `comb/guard` for `:void` voices).
- For Section 2 items marked **implement or defer**, do not silently skip them:
  either implement them with tests, or record an explicit deferral entry in
  [`DECISIONS.md`](DECISIONS.md) explaining why (confirming with the user if
  unsure).
- Do not modify `PLAN.md` acceptance criteria silently; record any approved
  change explicitly in `DECISIONS.md` and `DIARY.md`.

---

## 1. Concrete bugs to fix (required)

- [ ] **1.1 `pool_worklet.cljs` `"connect"` crashes with `TypeError`**
  - File: `src/omkamra/dsp/worklet_adapters/pool_worklet.cljs:526-529` (called
    from line 828)
  - Cause: `handle-message!` receives `(.-data event)`, not `event`, so
    `(aget (.-ports data) 0)` reads `undefined[0]`.
  - Fix: pass `event` (or `ports`) into `handle-message!` so `"connect"`
    receives the transferred `MessagePort`.
  - Verify: add a browser test sending `"connect"` with a `MessageChannel`
    port and verifying commands/events work over it (`R5`).

- [ ] **1.2 `pool_worklet.cljs` crashes after `"destroy"`**
  - File: `src/omkamra/dsp/worklet_adapters/pool_worklet.cljs:672-676`, `561`
  - Cause: `render-block!` calls `apply-parameters!` *before* checking
    `(not voice-pool)`. After `"destroy"` sets `this.pool = nil`, calling
    `pool/pool-capacity nil` throws `TypeError`, causing `process()` to mark the
    node errored and return `false`.
  - Fix: guard `render-block!` with `(when voice-pool ...)` before calling
    `apply-parameters!`.
  - Verify: browser test calls `"destroy"` on a node with active `AudioParam`s
    and confirms subsequent blocks render silence without erroring (`R5`).

- [ ] **1.3 `pool_worklet.cljs` allocates on the audio thread every 32 blocks**
  - File: `src/omkamra/dsp/worklet_adapters/pool_worklet.cljs:173-199, 537-547`
  - Cause: `count-block!` calls `report!` inside `render-block!` every
    `report-interval` blocks, allocating via `clj->js`, `pool/voice-snapshot`,
    `#js {...}`, and `.postMessage`.
  - Fix: remove periodic `report!` from the audio callback (keep `"report"` /
    `"stats"` / `"voice-snapshot"` strictly message-driven on demand), or
    update only primitive preallocated counters inside `process()` and let the
    main thread poll.
  - Verify: confirm no `report!`/`clj->js`/`voice-snapshot`/`postMessage` runs
    inside steady-state `process()` and add a regression check (`R5`).

- [ ] **1.4 `pool_worklet.cljs` `"reset"` and `"status"` defects**
  - File: `src/omkamra/dsp/worklet_adapters/pool_worklet.cljs:489-505`
  - Cause: `"reset"` does not clear `lane-consumed`, `lane-shifted`, or reset
    `parameter-values` back to `NaN` (so unchanged `AudioParam`s will not
    re-apply after reset). `"status"` only returns `"ready"` or `"pending"`,
    never `"error"`.
  - Fix: clear `lane-consumed`, `lane-shifted`, and fill `parameter-values`
    with `NaN` in `"reset"`; return `"error"` (with message) from `"status"`
    when the node has errored.
  - Verify: browser test covering post-reset `AudioParam` re-application,
    lane-flag reset, and `"status"` returning `"error"` on a failed node (`R5`).

- [ ] **1.5 `worklet_adapters/js.cljs` disconnected input crash & `"reset"` gap**
  - File: `src/omkamra/dsp/worklet_adapters/js.cljs:215, 246-247, 88-96`
  - Cause: guard checks `(not input-channels)` but not
    `(zero? (.-length input-channels))`. When `inputChannels > 0` and Web Audio
    passes an empty `inputs[0]` (`[]`), event splitting reads
    `input-buffer = undefined` and throws `TypeError` on the audio thread.
    Also `"reset"` clears `event-count`, `event-pointer`, `event-set`, and
    resets the kernel, but leaves `events-ready` set to `true`.
  - Fix: treat empty `inputs[0]` as silent/zeroed scratch input; reset
    `events-ready` to `false` in `"reset"`.
  - Verify: test event splitting with `inputChannels = 1` and disconnected
    `inputs[0] = []`, and verify `"reset"` clears `events-ready` (`R5`).

- [ ] **1.6 `worklet_adapters/wasm.cljs` uncaught constructor & `"error"` status**
  - File: `src/omkamra/dsp/worklet_adapters/wasm.cljs:49-65, 66-154`
  - Cause:
    1. No `try/catch` around `required(...)` in the constructor — missing
       options throw uncaught without posting `{type: "error", ...}`.
    2. On async validation failure (lines 142–154), `this.error` is never set,
       so `"status"` answers `"pending"` forever.
    3. `wasmBytes` is instantiated *before* checking `valid-config` (113–127).
  - Fix: validate config before instantiating Wasm, wrap constructor setup in
    `try/catch` setting `this.error` and posting `{type: "error", message: ...}`,
    and answer `"status"` with `"error"` whenever `this.error` is set. Also
    install the message handler at the top of setup (matching `js.cljs` `D137`)
    so bad-option nodes can answer `"status"`.
  - Verify: add browser tests covering missing-option construction, invalid
    async config, `"status"` returning `"error"`/`"pending"`/`"ready"`,
    `"init"`, and `"reset"` on Wasm (`R5`).

- [ ] **1.7 `kernels/regions.cljc` O(stride²) lazy-seq scalar broadcast**
  - File: `src/omkamra/dsp/kernels/regions.cljc:47-59`
  - Cause: scalar broadcast builds `(repeat (long stride) values)` and indexes
    it with `numbers/value-at` (`nth`), allocating a lazy seq and running in
    O(stride²) time on JVM.
  - Fix: branch once on `(number? values)` and loop directly writing
    `(double values)` / `(float values)` into the primitive target array.
  - Verify: existing region/shared tests pass; check no `repeat` allocation in
    broadcast path.

- [ ] **1.8 `ir/optimize.cljc` `fold-logical` purity bug**
  - File: `src/omkamra/dsp/ir/optimize.cljc:282-292`
  - Cause: the comment states folding must not skip an effectful operand, yet
    `(and (const? a) (false? (:value a)))` and
    `(or (const? a) (true? (:value a)))` drop `b` without checking
    `(pure? b)`. That can drop a `:call` and break `:call-partitions`.
  - Fix: require `(pure? b)` (or `(not (contains-call? b))` matching the rest
    of `optimize.cljc`) before dropping `b`.
  - Verify: add a regression test where `(and false (stateful-call ...))` and
    `(or true (stateful-call ...))` keep their call and `:call-partitions`
    under `:optimize true` (`R5`).

- [ ] **1.9 Missed audit bug #19: `(:case c)` in `testbed.cljs`**
  - File: `src/omkamra/dsp/harness/testbed.cljs:4790`
  - Cause: still checks `(selected? selection (str (:case c)))` instead of
    `(:id c)`.
  - Fix: change `(:case c)` to `(:id c)`.
  - Verify: confirm case-level selection filter matches by `:id` (`R5`).

- [ ] **1.10 Unhinted `alength` calls causing JVM reflection (`PLAN.md` §1 #8)**
  - Files:
    - `src/omkamra/dsp/targets/jvm.clj:933, 936, 959, 962` (`check-lanes!`,
      `check-shared!`)
    - `src/omkamra/dsp/targets/interpreter.cljc:347, 350, 356, 359, 363, 367,
      401, 404, 410, 413, 656`
  - Fix: replace with `real-array-length` / `buffer-length`.
  - Verify: `clj-kondo` clean and no reflective-call warnings on those lines.

---

## 2. Unmet or partial `PLAN.md` requirements (implement or formally defer)

- [ ] **2.1 `synth/pool.cljc` non-throwing steady-state totality (`PLAN.md` §1 #6)**
  - Missing: `:closed-calls`, `:invalid-indices`, `:clamped-blocks` counters;
    non-throwing `note-on!` (`-1` on closed pool), `all-notes-off!`, `render!`
    (clamp negative→`0`, oversized→`max-block-frames`), and per-voice setters;
    readable `pool-stats` / `voice-snapshot` on closed pools; updated `render!`
    docstring and `tests/synth.clj` assertions (182, 619–625, 735–743, 803,
    886); `event.cljc:73` CLJS counter array aligned with `Float64Array` (53-bit)
    if frame/sequence totals can exceed 2³¹.
  - Action: implement as specified in `PLAN.md` Locked Decision #6, or confirm
    with the user and record a superseding `DECISIONS.md` entry.

- [ ] **2.2 P14 worklet adapter symmetry & `common.cljs` (`PLAN.md` §4)**
  - Missing:
    - `src/omkamra/dsp/worklet_adapters/common.cljs` (dedup `required`,
      `control-offset`, option parsing, `process-args`, channel clamp/zero).
    - `js.cljs`: `"init"` and `"destroy"` handlers; bounded drop-oldest
      overflow policy + overflow counter (currently silently drops newest).
    - `wasm.cljs`: `"destroy"`, `"connect"`, event queue + drop-oldest +
      overflow counter (plus the Wasm lifecycle browser tests from 1.6).
    - `hosts/browser.cljs:336-403, 459-490`: `minValue`/`maxValue` in
      `parameter-descriptors`, forwarding `:parameter-defaults` through
      `install-worklet!` and `control-arrays`, and including `:lanes`,
      `:shared`, `:special-slots`, `:call-partitions`, `:required-bytes`,
      `:exports` in `processor-options`.
    - Hardcoded `:parameterData #js {:coefficient 0.5}` at
      `testbed.cljs:817, 863` and `pool_worklet.cljs` config construction at
      `testbed.cljs:2327-2343, 2438-2442` — drive from ABI metadata.
    - Note dead `:abi` map inside `targets/wasm.cljc:1684-1688` (`lower`) —
      delete if unused.
    - Note `pool_worklet.cljs:456-532` is missing 5 named messages from
      `PLAN.md` §5 (`set-control`, `set-voice-controls`, `set-voice-lane`,
      `set-channel-lane`, `set-shared`); either add aliases or document the
      multiplexed `set-lane` + `scope` API in `DECISIONS.md`.
  - Also note queue behavior in `pool_worklet.cljs:213-255`: currently drops
    newest (not drop-oldest) and only resets pointers on full drain (not a ring
    buffer), and `lane-capacity = 16` (380–384) posts errors on the audio
    thread.

- [ ] **2.3 `PLAN.md` §6 (P15) skipped deliverables**
  - `examples/demo_synth.clj`: still uses legacy hand-rolled modulation loop
    (not migrated to `omkamra.dsp.instrument` + `omkamra.dsp.modulation`).
  - `examples/reference_synth.cljc:126`: still hardcodes
    `(white-noise 12345)` — no deterministic per-voice `:seed` parameter.
  - `instrument/program.cljc:420-435`: no post-mix bus non-finite containment.
  - `schedule.cljc:166, 227-232`: still allocates via `assoc` and per-segment
    context map (`sequencer/render!` bypassed it rather than refactoring it).
    Either refactor `schedule.cljc` or document it as legacy/off-audio-path in
    `DECISIONS.md`.
  - `targets/{interpreter,jvm,js,wasm}`: zero `:dsp/error` keys on direct
    runtime/backend throws outside `compile-target`'s boundary. Either wrap or
    explicitly scope `:dsp/error` to compilation-time errors in `DECISIONS.md`.
  - `ir/optimize.cljc`:
    - `dedup-declarations` dedups identical initializers, not identical
      *inlined callee bodies*; document or extend.
    - Add an automated `R5` negative-control test in `tests/optimize.clj`
      (currently only a manual probe in `DIARY.md`).
  - Flag the unilateral edit to `PLAN.md` §8 Completion Criterion #8 (48 B/step
    and 325 B/block residual bounds from `D117`–`D119`) for explicit user
    sign-off if not already confirmed.

- [ ] **2.4 `PLAN.md` §3 & §7 cleanup / decomposition items**
  - `harness/testbed.cljs` grew from 3,521 → **5,897 lines** (+67.5%) and
    `testbed.clj` from 1,002 → **1,034 lines**. Split into focused modules
    (or record an explicit deferral decision with the user).
  - `harness/equivalence.cljs:16-21, 128-296`: deduplicate `compare-case` /
    `compare-source-case` / `compare-entry` and remove stale P13d unseeded
    library skip comments/branch.
  - Kernel constructor `precision` signature still diverges across the 8
    constructors (`interpreter`, `js`, `wasm`, `jvm` voice vs bus kernels).
  - `regions/region-offset` is not reused in voice kernels (still duplicates
    lookup + throw; wording hardcodes `"post-mix chain"`).
  - `tests/vectors.clj:190`: `:float->int :native` execution is tested only on
    `:jvm` — add JS and Wasm execution checks for finite in-range `:native`
    values.
  - `harness/budgets.edn` / `bench.clj`: 4 of 10 planned metrics have no
    sensors (`:drop-count`, `:max-frames`, `:max-events-per-block`,
    `:max-loop-iterations`). Either wire sensors or formally mark them deferred.
  - Minor JS edge: `worklet_adapters/js.cljs:232, 246-247` assumes mono output
    and single input `(aget input-channels 0)` during event splitting.

---

## 3. Documentation reconciliation (required)

Every doc below currently contradicts the codebase or its sibling docs:

- [ ] **`docs/omkamra/dsp/20261227-completion/PHASES.md`**: line 155 still
  marks **C5 `partial`** (update only once Section 2.3 is settled).
- [ ] **`docs/omkamra/dsp/20261227-completion/DIARY.md`**: append a new entry
  correcting the premature *"Nothing is outstanding"* claim and recording the
  follow-up work (never edit earlier entries).
- [ ] **`docs/omkamra/dsp/20261227-completion/CURRENT_STATUS.md`**: fix
  internal contradictions (line 52 referencing H1's unchecked items; §1 lines
  56–59 saying P16 has three open items while bullets say `done`; §2 table
  still marking P16 `Open` and H1 "not yet differentially checked" and P14 notes
  describing pre-P14 defects).
- [ ] **`docs/omkamra/dsp/20261227-completion/CURRENT_ARCHITECTURE.md`**:
  update line 5 (no longer pre-P16), line 100 (`comb/guard` now supports `:void`
  process-shaped voices), line 172 test namespace count (**30** in
  `suites/jvm-namespaces`, not 28 or 29), and lines 238–255 (`budgets.edn` and
  `cdp.clj` status).
- [ ] **`docs/omkamra/dsp/20261023-mvp/TESTING.md`**: remove stale MVP-era
  warning banner (lines 7–15), update example output (`73/73` checks, `js
  51/51`, `wasm 54/54` instead of `69/69`, lines 80–89), and remove stale claim
  that library-reaching cases are skipped in `compiler equivalence` (lines
  217–218).
- [ ] **`docs/omkamra/dsp/20261023-mvp/README.md`**: line 57 still references
  `src/omkamra/dsp/docs/modulation.md`.
- [ ] **`src/omkamra/dsp/library/{math,effect,control}.cljc`**: update stale
  docstrings mentioning pending P3/P8 work.
- [ ] **`src/omkamra/dsp/tests/suites.clj:29-99`**: update
  `recorded-check-names` comment from `69 rows` to include the 4 `D137` checks.

---

## 4. Final verification gate before closing

- [ ] `(omkamra.dsp.tests.suite/run-all!)` passes via nREPL with 0 failures
  across JVM, JS, Wasm, shared, parity, and coverage (and budgets reported).
- [ ] `clj-kondo --lint src/omkamra/dsp src/omkamra/dsp.clj src/omkamra/dsp.cljs`
  and `cljfmt check src/omkamra/dsp src/omkamra/dsp.clj src/omkamra/dsp.cljs`
  are both clean (`R4`).
- [ ] Every new/changed test or guard above was temporarily broken and
  observed to fail (`R5`), with results recorded in `DIARY.md`.
