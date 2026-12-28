# omkamra.dsp — Completion Follow-up 2 (Final Polish)

> **Resolved.** Every item below is fixed and recorded in `D144` and the dated
> `DIARY.md` entry; the gate is green. The unchecked `- [ ]` boxes are the audit's
> original state, kept as the input the work was planned from — they are **not**
> open.

Remaining minor bugs, test gaps, and stale doc numbers found during the second
independent audit after `FOLLOWUP.md` (2026-12-28). Nothing here blocks the core
architecture; resolving these seals the `20261227-completion` baseline cleanly.

## Ground rules

- Follow [`../../../../RULES.md`](../../../../RULES.md): run tests and Shadow
  rebuilds in the running dev JVM (`R1`/`R2`), reload with
  `omkamra.dev.tools/reload` (`R3`), lint/format changed paths with
  `clj-kondo`/`cljfmt` (`R4`), prove every new/changed check can fail (`R5`),
  and verify ClojureScript changes in the browser runtime (`R8`).
- Scope strictly to the items below; do not reopen settled `D97`–`D143`
  decisions.

---

## 1. Remaining minor bugs

- [ ] **1.1 `pool_worklet.cljs` post-`"destroy"` state & `set-up!` typo**
  - File: `src/omkamra/dsp/worklet_adapters/pool_worklet.cljs:509-512, 483-522, 832-835`
  - Cause:
    1. `"destroy"` sets `this.pool = nil` without clearing `this.ready` or
       setting a `destroyed` flag. After destroy, `"status"` still replies
       `"ready"`, and `"report"`/`"reset"`/`"stats"`/`"voice-snapshot"`/
       `"set-parameter"`/`"set-lane"`/unframed notes call `pool/*` on `nil`
       (`TypeError`).
    2. `set-up!` (lines 832–835) writes
       `(or (pr-str (pool/parameter-slot voice-pool name)) :unknown)`. Because
       `(pr-str nil)` is `"nil"` (truthy), `:unknown` is unreachable for
       undeclared parameters.
    3. Minor nil guard: `remember-lane!` (line 384) reads `(.-length values)`
       without guarding against `nil`.
  - Fix:
    1. Clear `this.ready` and set `this.destroyed = true` in `"destroy"`; make
       `"status"` report `"destroyed"`, and guard all pool-calling message
       handlers on `this.pool`.
    2. Bind the slot first:
       `(if-let [slot (pool/parameter-slot voice-pool name)] (pr-str slot) :unknown)`.
    3. Guard `(when values ...)` (or validate) before reading `(.-length values)`.
  - Verify: browser check sending `"status"`, `"report"`, `"reset"`, and
    `"set-parameter"` after `"destroy"` confirms `"destroyed"` status and no
    throw (`R5`).

- [ ] **1.2 `pool_worklet.cljs` `"reset"` lane-restore order**
  - File: `src/omkamra/dsp/worklet_adapters/pool_worklet.cljs:502-503`
  - Cause: `"reset"` zeroes `lane-consumed` without restoring shifted curves
    from `lane-masters` first. If a curve was shifted during a split block right
    before `"reset"`, the next block's `restore-lanes!` skips restoring it.
  - Fix: call `restore-lanes!` (or copy back from `lane-masters` for consumed
    slots) before clearing `lane-consumed` and `lane-shifted` in `"reset"`.
  - Verify: regression check splitting a lane-modulated block, sending
    `"reset"`, and confirming the next block reads the unshifted master curve
    (`R5`).

- [ ] **1.3 `instrument/program.cljc` ignores `(:containment bundle)`**
  - File: `src/omkamra/dsp/instrument/program.cljc:324` (and
    `src/omkamra/dsp/hosts/browser.cljs:301-311`)
  - Cause: `:containment (get options :containment :reset)` ignores
    `(:containment bundle)`. Because `hosts/browser/instrument-pool!` accepts
    no `options` map, browser post-mix bus containment is always `:reset` even
    when compiled with `:off` or `:sanitize`.
  - Fix: default to
    `(get options :containment (get bundle :containment :reset))` in
    `program.cljc` (and optionally accept an `options` map in
    `hosts/browser/instrument-pool!`).
  - Verify: extend `tests/reference.clj:461-484`
    (`the-post-mix-chain-contains-a-non-finite-runaway`) to assert: (a) `:reset`
    zeroes the runaway block and resets bus state for subsequent blocks, (b)
    `(:containment bundle)` is honored when `instrument-pool` receives no
    `:containment` option, and (c) mono and `:f64` paths (`R5`).

- [ ] **1.4 `worklet_adapters/js.cljs` post-destroy, disconnected input & multi-channel split edges**
  - File: `src/omkamra/dsp/worklet_adapters/js.cljs:85-124, 252-254, 272-351`
  - Cause:
    1. `"init"` (105–109) and `"reset"` (87–99) do not guard on
       `(.-ready this)` / `(.-kernel this)` after `"destroy"`, so they still
       reply `"init"` / `"reset"`. `"destroy"` also leaves `events-ready` and
       `event-set` populated.
    2. Disconnected `inputs[0] = []` (252–254) silences the whole block and
       skips kernel execution and event draining instead of feeding zeroed
       scratch input (cuts off effect tails).
    3. Multi-channel split (272–351): no `frames > max-block-frames` guard;
       missing input channels (`< input-channels-wanted`) are not zeroed (leaving
       stale data from earlier blocks); `(= 1 channels)` checks the clamped
       output count rather than the kernel's channel count (a stereo kernel
       given 1 output channel receives a flat `Float32Array` instead of a
       1-element array of arrays).
  - Fix:
    1. Guard `"init"` and `"reset"` on live kernel (`(when (.-kernel this) ...)`);
       clear `events-ready` and `event-set` in `"destroy"`.
    2. On empty `inputs[0]`, zero `scratch-in` and still run the kernel and
       drain events.
    3. Guard/clamp `frames > max-block-frames`, zero any missing input scratch
       channels, and branch `planar-out` on the kernel's channel count.
  - Verify: browser checks for post-destroy `"init"`/`"reset"`, disconnected
    input draining tails/events, missing input channel zeroing, and oversized
    block safety (`R5`).

- [ ] **1.5 `worklet_adapters/wasm.cljs` `required-bytes` input-channel calculation**
  - File: `src/omkamra/dsp/worklet_adapters/wasm.cljs:107-111`
  - Cause: computes input-region `required-bytes` using `(dec channels)`
    instead of `(dec input-channels)` (and adds input bytes even when
    `input-channels` is `0`), underestimating required memory when
    `input-channels > channels`.
  - Fix: when `(pos? input-channels)`, compute using `(dec input-channels)`;
    otherwise add `0` input bytes. Also decide whether `"reset"`/`"init"`
    (56–62) should reply with an error/ignored status when not ready instead of
    silently dropping.
  - Verify: check memory validation rejects an under-sized buffer when
    `input-channels > channels` and accepts a 0-input generator with
    `inputOffset = 0` (`R5`).

---

## 2. Minor polish & test tightening

- [ ] **2.1 `src/omkamra/dsp/synth/pool.cljc:671-672, 1142-1143`** — update
  stale docstrings on `set-voice-controls!` (still says bad index throws as a
  programming error) and `note-on!` (document `:strict?` and `-1` return on
  closed pool).
- [ ] **2.2 `src/omkamra/dsp/tests/synth.clj:746-754`** — assert in
  `render-clamps-a-block-outside-the-declared-range` that output samples past
  `max-block-frames` (`128+`) remain untouched.

---

## 3. Stale doc numbers & status markers

- [ ] **`docs/omkamra/dsp/20261227-completion/CURRENT_ARCHITECTURE.md`**:
  - Line 11: `D97–D125` → `D97–D143`.
  - Line 232: `(35 of 54 and of 57 rows)` → `(36 of 58 and of 58 rows)`.
  - Line 233: `~85s` → `~89s` (or update after the final gate run).
- [ ] **`docs/omkamra/dsp/20261227-completion/CURRENT_STATUS.md`**:
  - Line 151: remove/update stale note saying bugs 2 and 3 have no browser
    check (contradicts lines 11–14).
- [ ] **`docs/omkamra/dsp/20261023-mvp/TESTING.md`**:
  - Lines 87–88: reconcile `:seconds 80.2` with the `88.7s` stdout right above
    it (update from the final gate run).
  - Line 93: `80 checks` → `81 checks`.
  - Lines 112, 120, 140, 248, 263, 301, 327, 331, 360: update pre-P16 example
    counts (or clearly label historical examples as illustrative snapshots).
- [ ] **`docs/omkamra/dsp/20261227-completion/FOLLOWUP.md`**:
  - Add a brief top resolution note pointing to `D138`–`D143` and `FOLLOWUP2.md`
    (so unchecked `- [ ]` boxes do not read as still open).
- [ ] **`docs/omkamra/dsp/20261227-completion/DIARY.md`**:
  - Append a final dated entry recording the `FOLLOWUP2.md` fixes and gate
    output (never edit earlier entries).

---

## 4. Final verification gate

- [ ] `(omkamra.dsp.tests.suite/run-all!)` passes via nREPL with 0 failures
  across JVM, JS, Wasm, shared, parity, and coverage.
- [ ] `clj-kondo` and `cljfmt` are clean on all changed paths (`R4`).
- [ ] Every new/changed check above was temporarily broken and observed to fail
  (`R5`), with results recorded in `DIARY.md`.
