# Diary — `omkamra.xmp` initial implementation (2026-12-30)

Append-only log of completed work for [`PLAN.md`](PLAN.md).

## Rules

- Every entry must include a timestamp.
- Earlier entries must never be edited.
- Pending work is tracked in a single `HANDOFF` section at the end of the file, updated before every context flush so the agent can pick up where it left off.

## 2026-12-30T10:50Z — phase plan, baseline, and P0 scaffolding

**Plan.** [`PHASES.md`](PHASES.md) now breaks `PLAN.md` into 20 ordered,
independently testable phases (P0–P19). Ordering rationale: the `omkamra.dsp`
extensions (Ext 1–7) come first because the engine is authored in `omkamra.dsp`;
parsers/packager/scanner are host-side `.cljc` and can be developed and tested on
the JVM before the engine consumes them; the host, UI, benchmark, and
verification close the milestone. The suggested early vertical slice is
P0 → P1 → P4 → P7 → P8 → P12 → P13a.

**Baseline.** `(omkamra.dsp.tests.suite/run-jvm)` is green at commit `29d0f8d`
(the working tree already carried this plan directory):
`421 tests, 3654 assertions, 0 failures, 0 errors, 6 budgets met`.

**P0 — repository hygiene and page scaffolding.** Done:

- `/test-modules/` added to the root `.gitignore`.
- `src/omkamra/xmp.cljs` — the page shell: the four `goog-define` asset URLs
  (JS kernel, worklet JS, Wasm, ABI, worklet module), the classic
  elevated/beveled 2D styles, a recessed LCD placeholder, and an `init` that is
  safe under a Shadow hot reload.
- `:omkamra.xmp` registered in `shadow-cljs.edn` (`:target :browser`,
  `:output-dir ".dev/cljs/omkamra/xmp"`, `:asset-path "/omkamra/xmp"`,
  `:init-fn omkamra.xmp/init`), with the build ID equal to the page namespace so
  `omkamra.dev.on-demand-http` resolves `/omkamra/xmp`.
- The dev JVM was restarted after the `shadow-cljs.edn` edit (`R6`).
  `clj-kondo` and `cljfmt` are clean over `src/omkamra/xmp.cljs`.

**P0 gate.** `GET /omkamra/xmp` serves the page; `main.js` compiles and contains
`Omkamra XMP` and `xmp-styles`; a headless Playwright run renders
`title: Omkamra XMP`, `state: EMPTY`, four buttons, and **zero page errors**
(only Shadow's `#3 ready!` console line).

## 2026-12-30T11:30Z — P1a done (Ext 1: declaration, IR, interpreter, ABI)

`omkamra.dsp` Ext 1 now exists end to end on the **interpreter oracle**, with
the code targets refused until their own upload paths land. Design is recorded
in [`DECISIONS.md`](DECISIONS.md) as `D1`–`D5`.

- **Descriptor** — `:process {:data [{:name :type :access}]}` (`D1`);
  `DataSource` schema, `normalize-data`, and `data-value-type`.
- **Language/IR** — `data-load` / `data-store` / `data-length` in
  `linker/language-symbols` and `vectors/structural-forms`, lowered to
  `:data-load` / `:data-store` / `:data-length`; access and element/value types
  checked at lowering (`D2`). `(data-length :id)` is dispatched before record
  field access, which its two-element shape otherwise imitates.
- **Interpreter** — typed storage in the instance context, unsigned `:u8`/`:u16`
  reads masked, bounds checked (`D3`), `:data` threaded through
  `process-context`, and a per-instance `:set-data` that `reset!` leaves alone.
- **Host API** — `omkamra.dsp/set-data!` (re-exported through the facade; `D5`).
- **ABI** — `process-abi` publishes `:data` with each entry's `:value-type`.
- **Capability gate** — `{:interpreter {:data true} :jvm/:js/:wasm {:data
  false}}`; a definition that declares data is refused on a non-serving target
  with `:dsp/error :unsupported-capability` (`D4`). Proved the gate reports for
  `:js`/`:wasm` and stays empty for `:interpreter` and when no data is declared.
- **Inlining/policy** — `rebase-expression`/`rebase-statement`/`inline-value`/
  `inline-statement` carry the data ops; `validate-runtime-policy!` treats a
  dynamic data index as a dynamic index.
- **Tests** — new `omkamra.dsp.tests.data` (8 tests, 12 assertions):
  round-trip, `reset!` persistence, unsigned `:u8`, the written value in a
  read-write region, per-instance data, out-of-bounds refusal, unknown-id and
  read-only-store refusals, and the code-target gate. Registered in
  `harness/suites/jvm-namespaces` and `tests/suite`.

**P1a gate.** `(omkamra.dsp.tests.suite/run-jvm)` is green:
`429 tests, 3666 assertions, 0 failures, 0 errors, 6 budgets met (~85s)`.
`clj-kondo` (with `--cache false`, after a stale-cache false positive, `T14`) and
`cljfmt` are clean over `src/omkamra/dsp` and `src/omkamra/dsp.cljc`.

## 2026-12-30T12:10Z — P1b done (Ext 1 on `:js`)

The JavaScript target now serves external data buffers, and the whole
three-target gate is green.

- **Emitter** (`targets/js.cljc`) — `lower-expression`/`lower-statement` carry
  `:data-load`/`:data-store`/`:data-length`; `expression-form`/`statement-form`
  emit `__dsp_data[id][index]`, `(…).length`, and the store. `createKernel` binds
  a `data` object, defines `setBuffer(id, array)` into it, and exposes both as
  `data`/`setBuffer` properties. A `:u8` region is a `Uint8Array`, so no mask is
  needed on the JS side.
- **Browser runner** (`hosts/browser.cljs`) — the synchronous process runner's
  JS branch exposes `:set-data`, calling the kernel's `setBuffer`.
- **Capability** — `:js :data` flipped to `true`; `:wasm` and `:jvm` stay gated.
- **Tests** — the JVM refusal test now covers only `:wasm`/`:jvm`, and a new
  `js-compiles-a-data-process` asserts the emitted module carries `setBuffer`.
  A new page check, `JavaScript external data buffers`, compiles the fixture in
  the browser, uploads through the runner, runs one frame, and compares against
  the interpreter.

**P1b gate.** `(omkamra.dsp.tests.suite/run-all!)` is green:
- JVM: `430 tests, 3667 assertions, 0 failures, 6 budgets met (~104s)`;
- page: `80/80 checks`; `js 57/57`, `wasm 56/56`, shared `1/1`, 3 budgets each;
- parity `353 cases, 0 gaps`; coverage `0 unowned`; all three targets green.

`clj-kondo` (project config) and `cljfmt` are clean over the touched paths.

## 2026-12-30T12:45Z — P1c done (Ext 1 on `:wasm`); P1 complete

The Wasm target now serves external data buffers, so Ext 1 is complete on
`:interpreter`, `:js`, and `:wasm` (`:jvm` stays gated, `D4`). Design is `D6`.

- **Descriptor** — `:capacity` (required element count) added to `DataSource`
  and normalized into the description and the ABI (`D6`).
- **Memory layout** (`targets/wasm.cljc`) — a `:data` region above the static
  regions at an 8-byte aligned `:data-base`, preceded by an i32 length table
  (one slot per region). `:data-layout` maps each id to
  `{:offset :element-bytes :bytes :capacity :type :length-offset}`. The region is
  excluded from `init`/`reset` fill, so an upload survives a reset.
- **Emission** — `:data-load`/`:data-store` emit the width-matched
  `i32.load8_u`/`i32.load16_s`/`i32.load`/`f32.load`/… (converting an `:f32`/`:f64`
  region against the kernel width), and `:data-length` loads the length table.
- **Host** (`hosts/browser.cljs`) — the Wasm runner's `:set-data` copies the
  source bytes into linear memory and writes the element count into the length
  table.
- **Capability** — `:wasm :data` flipped to `true`; only `:jvm` remains gated.
- **Tests** — fixtures carry `:capacity`; `wasm-compiles-a-data-process` asserts
  the region and emitted instructions; the page check is now the
  target-parameterized `data-buffer-target-test`, registered as both
  `JavaScript external data buffers` and `Wasm external data buffers`.

**P1c gate.** `(omkamra.dsp.tests.suite/run-all!)` is green:
- JVM: `431 tests, 3671 assertions, 0 failures, 6 budgets met (~94s)`;
- page: `81/81 checks`; `js 57/57`, `wasm 57/57`, shared `1/1`, 3 budgets each;
- parity `353 cases, 0 gaps`; coverage `0 unowned`; all three targets green.

`clj-kondo` (project config) and `cljfmt` are clean over the touched paths.

## 2026-12-30T13:20Z — P2 done (Ext 2: typed state backing stores)

The JavaScript arena is now split by physical class, and Wasm aligns each state
slot by its own size. Design is `D7`.

- **JS split** (`targets/js.cljc`) — `arena-class-layout` assigns each logical
  slot a physical index in a float or int array (packed in logical order);
  `float-arena-form`/`int-arena-form` allocate them; `state-arena-access` routes
  every state/scratch load and store to the right array and adds the enclosing
  callee's base for that class. `callee-form` gives a callee two base parameters
  (`__dsp_base_f`, `__dsp_base_i`), and `call-base-form` passes the partition's
  first float and int physical offsets. A boolean load coerces the typed `0`/`1`
  back to a boolean. The kernel object exposes `state` and `stateInt`.
- **JS host** (`kernels/js.cljs`) — `arena-class-offsets`/`physical-range` derive
  the physical location of a special slot and the float/int ranges of a fused
  partition from the ABI's state declarations; `read-specials!` and the fused
  `:reset!` read the right arena.
- **Wasm** (`targets/wasm.cljc`) — `state-memory-layout` aligns a non-partition
  slot to its own element size and a partition start to the block width, so an
  int in an f64 block is four bytes while a callee's layout still translates by a
  constant (D47).
- **Tests** — `mixed-and-integer-state-arenas-are-typed` (mixed splits into
  `Float32Array` + `Int32Array`; an all-int arena is one `Int32Array`) and
  `wasm-f64-aligns-each-state-slot-by-its-own-size`; the stale single-base
  assertions in `tests/js.clj` were updated to the two-base ABI.

**P2 gate.** `(omkamra.dsp.tests.suite/run-all!)` is green:
- JVM: `433 tests, 3681 assertions, 0 failures, 6 budgets met (~96s)`;
- page: `81/81 checks`; `js 57/57`, `wasm 57/57`, shared `1/1`, 3 budgets each;
- parity `353 cases, 0 gaps`; coverage `0 unowned`; all three targets green.

`clj-kondo` and `cljfmt` are clean over the touched paths.

## 2026-12-30T14:55Z — P3 done (Ext 5: general host-readable telemetry slots)

A process can now declare named int/float output slots that the body writes and
any host reads back through the ABI. Design is `D8`.

- **Declaration** (`descriptor.cljc`) — `:process {:telemetry [{:name order
  :type :int} …]}`; the type defaults to `:float`, and the names must be unique
  and must not collide with a port or control (the existing signature-name
  check).
- **Lowering** (`ir/lowering.cljc`) — the fixed `special-slots` map became
  `builtin-special-slots`, and `definition-special-slots` merges the builtin slots
  with the definition's declared telemetry. `:activity` keeps bit 0; the declared
  slots take the bits after it in declaration order. A declared slot is part of
  the contract whether or not the body writes it, so it is always added to the
  leading special state; a *builtin* is still added only when the body uses it.
  `set!` and `store-special :order` both write a telemetry slot.
- **ABI** (`compiler.cljc`) — `:special-slots`/`:special-mask` carry the
  telemetry slots beside the builtin, and each entry is marked `:telemetry`.
- **Host read** — a new `omkamra.dsp/read-exported` returns `{id value}` on the
  interpreter and JVM targets (`targets/interpreter.cljc`, `targets/jvm.clj`) and,
  through `hosts/browser.cljs`, on JS (`kernels/js.cljs`) and Wasm
  (`kernels/wasm.cljs`).
- **Ext 2 bug fixed** — the Wasm `special-view` computed a slot's byte offset as
  `index * element-bytes`, which is wrong once an int slot in an f64 block is
  four bytes, not a whole block. It now reads the offset from the state layout.
- **Tests** — `tests/telemetry.clj` (5 tests: ABI shape, interpreter/JVM
  round-trip, a process without `:activity`, a created instance, and the
  non-process refusal); a `refuse-telemetry-name-collides` vector; and four
  browser rows (JavaScript/Wasm × f32/f64) that read the slots back.

**P3 gate.** `(omkamra.dsp.tests.suite/run-all!)` is green:
- JVM: `438 tests, 3710 assertions, 0 failures, 6 budgets met (~97s)`;
- page: `85/85 checks`; `js 59/59`, `wasm 59/59`, shared `1/1`, 3 budgets each;
- parity `353 cases, 0 gaps`; coverage `0 unowned`; all three targets green.

`clj-kondo` and `cljfmt` are clean over the touched paths.

## 2026-12-30T15:56Z — P4 done (Ext 4: block-mode execution and the `frame` binding)

A process can now opt into a body that runs **once** per `process()` call and owns
the block. Design is `D9`.

- **Declaration** (`descriptor.cljc`) — `:process {:execution :block}`, default
  `:frame`; normalized into the process map and carried on the IR as `:execution`.
- **Lowering** (`ir/lowering.cljc`) — a block body gets a mutable int `frame` local
  (declared first, initial 0) and the same `frames`/`sample-rate` bindings as
  before. `frame-index` returns the index as written in block mode — absolute, not
  `frame + offset` — while region indices, the implicit sample/lane reads, and the
  implicit output store use the `frame` local. `process-bindings` takes the
  current-frame node so the sample and lane/shared reads point at it.
- **Targets** — JS (`targets/js.cljc`) and Wasm (`targets/wasm.cljc`) emit no frame
  loop and no frame counter in block mode; the interpreter
  (`targets/interpreter.cljc`) executes the body once with `:frame` 0. The JVM
  backend's once-per-frame method is deferred, so `:jvm` is gated.
- **Capability** (`targets/capability.cljc`) — a new `:execution` capability:
  `#{:frame :block}` on interpreter/JS/Wasm, `#{:frame}` on JVM; a block-mode
  definition on `:jvm` is refused as `:unsupported-capability` before lowering.
- **Tests** — `tests/block.clj` (5 tests: the ramp, the `frame` local, the
  `sample-rate` binding, frame mode unchanged, and the JVM refusal); a
  `refuse-capability-block-on-jvm` vector; and two browser rows (JavaScript and
  Wasm) that run the ramp and compare it with the interpreter.

**Known limitation.** A block body that calls a *frame-needing* callee is untested
and not yet correct on the interpreter: a callee's `{:op :frame}` reads the shared
`:frame` context, which block mode leaves at 0. JS/Wasm are unaffected (a callee
receives the frame as a parameter, resolved to the entry's `frame` local).

**P4 gate.** `(omkamra.dsp.tests.suite/run-all!)` is green:
- JVM: `443 tests, 3720 assertions, 0 failures, 6 budgets met (~98s)`;
- page: `87/87 checks`; `js 60/60`, `wasm 60/60`, shared `1/1`, 3 budgets each;
- parity `353 cases, 0 gaps`; coverage `0 unowned`; all three targets green.

`clj-kondo` and `cljfmt` are clean over the touched paths.

## 2026-12-30T16:07Z — P5a done (Ext 3, half one: shared data buffers from callees)

Ext 3 is split: **P5a** (external data buffers) is done; **P5b** (process-level
state) is planned. External data regions are process-global, so sharing them needs
no ABI change, while state sharing needs a reference mechanism.

- **Lowering** (`ir/lowering.cljc`) — `lower-definitions` takes the entry's `:data`
  descriptors and threads them into each callee's `lower*` options; `lower*` seeds
  `env :data`, so a callee's `data-load`/`data-store`/`data-length` resolve against
  the entry's declared regions. `lower-unit` passes `nil`; `lower-process*` passes
  the entry's `data`.
- **No ABI change** — the region is one host-uploaded region in the ABI's data
  layout, so the callee emits the same global `:data-load`/`:data-store` the entry
  does, and a `calls?` target keeps the call rather than inlining it.
- **Tests** — `tests/sharing.clj` (4 tests: read, write-back to the host region, a
  data-using callee retained on `:js`/`:wasm`, and the undeclared-buffer refusal);
  and two browser rows (JavaScript/Wasm) where the callee reads the entry's
  uploaded region through a call.

**P5a gate.** `(omkamra.dsp.tests.suite/run-all!)` is green:
- JVM: `447 tests, 3727 assertions, 0 failures, 6 budgets met (~96s)`;
- page: `89/89 checks`; `js 61/61`, `wasm 61/61`, shared `1/1`, 3 budgets each;
- parity `353 cases, 0 gaps`; coverage `0 unowned`; all three targets green.

`clj-kondo` and `cljfmt` are clean over the touched paths.

## 2026-12-30T16:19Z — P5b done (Ext 3, half two: process-level state from callees)

Ext 3 is complete. A callee marked `^:process-scoped` (or `:process-scoped true`)
is compiled against the entry process's arena instead of a private call-site
partition, so it reads and writes the entry's declared state by name. Design is
`D11`.

- **Declaration** (`capture.cljc`, `descriptor.cljc`) — `^:process-scoped`
  metadata or a `:process-scoped true` spec key, carried on the descriptor.
- **Lowering** (`ir/lowering.cljc`) — the entry passes its own state *slots* and
  *bindings* to `lower-definitions`, which threads them into each callee. A
  process-scoped callee's `:state` **is** the entry's state (so every target lays
  it out identically), it declares no state or scratch of its own, returns a
  scalar, and is refused if called from anywhere but the entry. Its call site
  allocates no partition and passes `:state-base` 0, so an absolute index names
  the entry's slot. It is never inlined, because D19's inlining would rebase the
  absolute indices.
- **Targets** — no changes: the entry's layout plus base zero is already correct
  on the interpreter, JS, and Wasm, and on the JVM (`:state-base` is the only
  input each reads).
- **Tests** — `tests/sharing.clj` gained four tests (a shared counter, kept as a
  call on interpreter/JVM/JS/Wasm, no own state, entry-only call) and two browser
  rows (JavaScript and Wasm) that run the counter.

**A flaky budget, raised.** On the first full run the sequencer's allocation budget
failed at `256.754` against `256.0` while passing in isolation; the second full JVM
run was green at the same numbers, so it is JIT-timing jitter around a mean that
sits just under the line. The budget is now `260.0`, with a comment saying why.

**P5b gate.** `(omkamra.dsp.tests.suite/run-all!)` is green:
- JVM: `451 tests, 3737 assertions, 0 failures, 6 budgets met (~94s)`;
- page: `91/91 checks`; `js 62/62`, `wasm 62/62`, shared `1/1`, 3 budgets each;
- parity `353 cases, 0 gaps`; coverage `0 unowned`; all three targets green.

`clj-kondo` and `cljfmt` are clean over the touched paths.

## 2026-12-30T17:30Z — P6 done (Ext 6: dynamic Wasm linear memory)

Ext 6 is complete, the last `omkamra.dsp` extension the player needs. Design is
`D12`.

A Wasm module cannot know a host buffer's size, and it addresses external data by
byte offset, so the data area split in two:

- **`data-memory-layout`** now emits a static **directory** at `:data-base` — one
eight-byte entry per declared region (byte offset, then element length), the
only part the module's layout reserves. Buffers live above it, at host-chosen
offsets, in grown memory. `:data-layout` entries became
`{:index :directory-offset :element-bytes :type}`; `emit-data-address` loads the
base from the directory and `emit-data-length` reads `directory-offset + 4`.
- **`:process {:data …}` entries no longer declare `:capacity`** — the element
count is the host's to choose. The descriptor schema and all eight fixtures were
updated; `:required-bytes` is unchanged when a process declares no data.
- **`kernels/wasm.cljs/grow-memory!`** grows a memory to fit and converts a host
refusal (a `RangeError`, or a `-1`) into a structured
`{:kind :data-out-of-memory :data-id … :required-bytes … :pages …}` error.
- **`hosts/browser.cljs`** keeps every uploaded array, packs them above
`data-buffer-start` in declaration order, grows, re-copies all of them (a later
upload can move an earlier one), rewrites the directory, and rebuilds every
view through one `refresh-views!` — a growing module replaces `memory.buffer`.
The worklet adapter already re-viewed per block.

The directory sits outside `:state`, so `init`/`reset`'s `memory.fill` never
touches it; an uploaded buffer survives a reset.

**Tests.** `tests/data.clj` gained
`wasm-data-is-a-static-directory-over-dynamic-buffers` (directory shape, buffers
not reserved, every static region below `:data-base`), and
`wasm-compiles-a-data-process` lost its `:capacity` assertion. Three browser rows:
`Wasm data growth` (160 000 bytes over a 64 KiB initial memory, tail read back),
`Wasm data survives growth and reset` (a second upload replaces the buffer, a
reset keeps the data, a stale view is never used), and `Wasm data out-of-memory`
(a real 5 GiB request refused as `:data-out-of-memory` with the memory untouched).

**P6 gate.** `(omkamra.dsp.tests.suite/run-all!)` is green:
- JVM: `452 tests, 3753 assertions, 0 failures, 6 budgets met (~99s)`;
- page: `94/94 checks`; `js 62/62`, `wasm 65/65`, shared `1/1`, 3 budgets each;
- parity `353 cases, 0 gaps`; coverage `0 unowned`; all three targets green.

`clj-kondo` and `cljfmt` are clean over the touched paths.

## 2026-12-30T18:45Z — P7 done (module model and packager)

The first `omkamra.xmp` code. Two `.cljc` namespaces and their tests; no
`omkamra.dsp` change (P7 does not touch the engine).

- **`omkamra.xmp.module`** — the normalized, parser-independent model: header
  scalars, an order table, patterns of channel tracks of 8-integer events,
  instruments (keymap, subinstruments, three envelopes), and samples whose PCM
  is a sequence of signed 16-bit frames. Constructors complete what a parser may
  leave short (a track padded to its pattern's rows, a pattern widened to the
  module's channels, a sample's length taken from its data, envelopes and
  subinstruments filled with defaults), so the packager and the kernel can index
  without re-checking. Also the quirk/flag/sample-flag/envelope-flag keyword
  tables and `bit-mask`, and the `st3`/`ft2`/`it` quirk presets.
- **`omkamra.xmp.pack`** — the flat regions (layout `D13`): `pack` turns a model
  into named `:i32`/`:i16` arrays; identical tracks are stored once; the PCM pool
  brackets each sample with four guard frames copied from its own first and last
  frame. Decode accessors (`header`, `pattern`, `event`, `sample`, `pcm-frame`,
  `instrument`, `subinstrument`, `envelope`, `keymap-entry`, …) read the regions
  back, and the pre-scanner and the tests both go through them rather than
  spelling an offset.
- **Tests** — `omkamra.xmp.module-test` and `omkamra.xmp.pack-test` (19 tests,
  111 assertions): event shape and refusals, pattern padding/widening, order
  markers, quirk and flag bit values plus the upstream presets, sample length,
  header round-trip, track sharing, event round-trip, guard frames on both sides
  and the next sample's guard boundary, sample flags, instrument/keymap/subs/
  envelope round-trip, region types, a zero-length sample, and a stereo flag
  that is packable but left for the player to refuse.
- **Entrypoint** — `omkamra.xmp.tests/run-jvm` is the one call that runs them;
  `src/omkamra/xmp/AGENTS.md` marks the project and points at the plan, the
  decisions, and that entrypoint.

**Fixing the model, not the test.** Three failures were real model bugs found by
writing the tests: `pattern` ignored `:channels` when given `:tracks` (so a
module's patterns were not widened), a provided envelope or subinstrument was
replaced rather than completed (so a parser filling only the fields it read got
nils), and `pack` built the keymap/subinstrument/envelope/point regions but
never put them in the result. Each is now covered by an assertion.

**Gate.** `(omkamra.xmp.tests/run-jvm)` → `19 tests, 111 assertions, 0 failures,
0 errors`. The `.cljc` also compiles into the `:omkamra.xmp` browser page with 0
warnings (verified by adding the two requires temporarily and building the page,
then reverting). `clj-kondo` and `cljfmt` are clean over `src/omkamra/xmp`.

## 2026-12-30T19:30Z — P8 done (MOD / FLT / ST parser)

The first real parser. `omkamra.xmp.bytes` (buffer reads, endianness, the
`:xmp/error` envelope), `omkamra.xmp.formats.mod` (ProTracker/Noisetracker,
Startrekker `FLT4`/`FLT8`, 15-sample Soundtracker), and
`omkamra.xmp.tests.fixtures` (synthetic files assembled byte by byte).
Conventions are `D14`.

**The tests found the layout bugs, the real modules found the semantic one.**
Writing the synthetic fixtures caught an off-by-one in `FLT8`'s second-block
offset and a wrong Soundtracker period expectation. Then, with real modules from
modland, every MOD/FLT file failed with “sample data ran past the end of the
file”: **the MOD family keeps its 16-bit sample-header fields big-endian**
(`libxmp`'s `readmem16b`), and I had read them little-endian — a 1700-word sample
became 41990 words. After the fix, all seven real modules parse and their
offsets account for the file size exactly (e.g. `pt-gandalf-grace.mod`: 1084 +
13×1024 + 375302 = 389698 bytes). The same pass changed sample handling to
**truncate** a sample that runs past EOF (libxmp does), while still refusing a
file whose *pattern* data is missing.

**What landed.** ProTracker/Noisetracker (`M.K.`, `M!K!`, `N.T.`, `M&K!`), the
wide signatures (`xCHN`, `xxCH`, and `6CHN`/`8CHN`), Startrekker `FLT4`/`FLT8`
(and `EXO4`/`EXO8`) with `FLT8`'s paired 4+4 blocks and halved order table, and
Soundtracker's magic-less 600-byte heuristic header with pattern validation. The
model's order table is the *played* prefix; a period becomes a note through one
function; PCM is signed 8-bit scaled into the pool's `:i16`.

**Real modules.** Seven from modland, kept in the gitignored `test-modules/`
(ProTracker ×2, FastTracker/6CHN ×2, Startrekker FLT8, Soundtracker ×2);
`omkamra.xmp.formats.real-modules-test` parses whatever is present and asserts a
well-formed module, and reports (without failing) when the directory is absent.
To refetch: `curl` from `https://modland.com/pub/modules/<Format>/<Author>/`.

**Gate.** `(omkamra.xmp.tests/run-jvm)` → `33 tests, 210 assertions, 0 failures,
0 errors` (including the seven real modules). The `.cljc` compiles into the
`:omkamra.xmp` page build with 0 warnings (verified by temporarily requiring it
and reading the served `omkamra.xmp.formats.mod.js`; it used `u16be`, so it was
the current code). `clj-kondo` and `cljfmt` clean over `src/omkamra/xmp`.

## 2026-12-30T21:10Z — P9 done (S3M parser)

`omkamra.xmp.formats.s3m` plus a shared `omkamra.xmp.formats.pcm`, which is now
the one place that decodes a file's sample bytes into the pool's signed 16-bit
frames (`libxmp`'s `convert_signal` and its 8→16 scaling, stated once). P8's MOD
parser was moved onto it. Conventions and deviations are **D15**.

**The layout was the thing to get wrong.** An S3M stores the *order list*
immediately after the 96-byte header, and only then the instrument and pattern
parapointers; reading the pointers first yields plausible nonsense (I did, and
the first instrument "paragraph" landed inside the header). Once corrected, all
six real modules parse, and a walk over every pattern shows all 64 rows decoded
with byte budget to spare — which is the strongest evidence the packed-pattern
accounting is right.

**Two model gaps surfaced, and P9 closed them rather than dropping them.** An S3M
asks for a *mix volume* (`mv`, derived per file-format word, base 48) that the
model had nowhere to put, and for a *period range* (`S3M_AMIGA_RANGE`) that
`module/flags` had no bit for — and which `libxmp` sets for MOD and Soundtracker
too, so P8's parsers were silently not saying it. The model gained
`:master-volume` and the `:amiga-mod-range` flag; the packer's header gained it
and `:tracker-version`, and `header-version` is now 2. `flow_mode` was
deliberately *not* invented here (see D15): it selects engine behaviour, and
`:tracker-version` is carried so P13/P16 can derive it from the file.

**Deliberate deviations, both tested.** Channels routed to AdLib FM or disabled
are *dropped* and the rest renumbered, where `libxmp` keeps them silent — in this
model a channel is a voice. FM *instruments* stay, silent, with their name and
tuning (an octave up), which is what `libxmp`'s non-core build does. ADPCM and
stereo samples are refused rather than misread.

**The tests caught a fixture bug, which is the point of fixtures.** My first
`s3m-note-byte` wrote `note - 13`; an S3M packs a note as `octave·16 + semitone`,
so the round trip was off. The synthetic tests failed loudly and the fix is in
the fixture.

**Gate.** `(omkamra.xmp.tests/run-jvm)` → `64 tests, 370 assertions, 0 failures,
0 errors`, over 13 real modules (7 MOD-family, 6 S3M) and 31 synthetic ones.
`(omkamra.dsp.tests.suite/run-jvm)` is unchanged and green (452/3753). The
`.cljc` compiles into the `:omkamra.xmp` page build with 0 warnings, and the
served `omkamra.xmp.formats.s3m.js` carries the current code (`amiga-mod-range`
present, 54754 bytes). `clj-kondo` and `cljfmt` clean over `src/omkamra/xmp`.

Real modules for the smoke check, in the gitignored `test-modules/`:
ProTracker ×2, FastTracker/6CHN ×2, Startrekker FLT8, Soundtracker ×2, and S3M ×6
(Purple Motion, Skaven ×2, Necros, Basehead, Sonic).

## 2026-12-30T22:40Z — P10 done (XM parser)

`omkamra.xmp.formats.xm` plus a model cleanup it forced (**D16**) and a shared
delta decoder in `omkamra.xmp.formats.pcm`. Conventions are **D17**.

**P10 paid for P7's over-design.** The model had grown a *sample* carrying volume,
pan, finetune, relative note and a sustain range, and an *envelope* with two
sustain points — none of which `libxmp`'s `struct xmp_sample` or `xmp_envelope`
has. P8 and P9 filled them and copied the same values onto the subinstrument,
because that is where the engine will read them. XM is where that hurts: an S3M's
`c2spd` *is* its subinstrument's transpose+finetune, so an engine reading both the
sample's `c2spd` and the sub's transpose would apply one tuning twice. The model
now stores each fact once — samples hold frames, loops, a sustain range and a base
rate; subinstruments hold volume, pan, transpose and finetune; envelopes hold one
sustain point — and `pack/header-version` is 3.

**Two `libxmp` behaviours that are easy to mistake for bugs, and are not.** An XM's
header size field is measured *from itself*, so the data begins at `headersz + 60`;
and `load_patterns` allocates one pattern more than the file has, which is audible
— an order naming one past the last real pattern is *played as silence* rather than
skipped, because the count is one higher. The parser appends that pattern, so its
`:patterns` is longer than the file's on purpose.

**The tests found three real mistakes.** The fixture wrote 48 envelope points where
the file holds 24, shifting every sample header by 48 bytes; the delta decoder
scaled the running sum instead of the output frame, so the samples came out
un-integrated; and my first `:type` string dropped FT2's `%02d` zero-padding. All
three were caught by synthetic assertions against hand-computed bytes.

**Gate.** `(omkamra.xmp.tests/run-jvm)` → `94 tests, 516 assertions, 0 failures,
0 errors`, over 16 real modules (7 MOD-family, 6 S3M, 3 XM). The `.cljc` compiles
into the `:omkamra.xmp` page build with no errors and every served
`cljs-runtime/<ns>.js` carries the current code — but see the trap below.
`clj-kondo` and `cljfmt` clean over `src/omkamra/xmp`.

**A trap that cost real time here.** After a script-written edit, several `.cljc`
files were *not* recompiled: `shadow/compile` answered `0 compiled` and the served
bundle was byte-for-byte the previous output. `touch`ing the file fixed it. A
namespace that had fallen out of the build kept a stale `cljs-runtime` file that
looked like evidence. Both are now in `TRAPS.md` under `T30`, and the procedure in
`src/omkamra/xmp/AGENTS.md` requires a `touch` and a second look.

Real modules added for the smoke check: three XM files — Necros' *distant
lullaby* and Sonic's *astral motion* and *blue lotus*. `test-modules/` now holds
sixteen: seven MOD-family, six S3M and three XM.

## 2026-12-30T23:55Z — P11 done (IT parser), and stereo samples are served

`omkamra.xmp.formats.it` (the parser), `omkamra.xmp.formats.itsex` (the
IT214/IT215 block code) and `omkamra.xmp.formats.common` (loader helpers shared
with S3M, mirroring `libxmp`'s `loaders/common.c`). Conventions are **D19**, and
the model change stereo forced is **D18**.

**The one piece that needed a reference, not a document.** IT214/IT215 has no
specification outside the trackers' own source, so I transcribed `itsex.c` into a
standalone C program that decodes from memory and compared frame for frame: all
**51 compressed samples** in the real modules, plus **80 differential fuzz runs**
over {8,16}-bit × {IT214,IT215} of random block streams. All matched, after two
real bugs it located — host bytes are *signed* on the JVM, so an undmasked byte
corrupted every 32-bit word; and the C's width-change escape is a `goto next`
that lands *after* the `pos++`, so it consumes no output slot, which shifted
every later frame by one. A 32-frame golden vector from that reference is baked
into `it_test.clj` now, so the port has a hermetic regression test.

**Stereo samples: the plan said refuse, and refusing was wrong.** Two of the
eight Impulse Trackers I fetched name a stereo sample in every instrument and did
not load at all. The refusal was a scope guess wearing the project's
"never silently mis-read" rule as a justification, and the rule does not even
point that way — reading one channel is invention; reading both is not. So all
three formats that have stereo samples now serve them, in `libxmp`'s shape:
interleaved values, `:length` and every loop in *frames*, `module/channels` the
one place the flag is read (D18). `bookworm.it` and `beyond the network.it` now
parse, with 21 and 37 stereo samples each.

**Two things the IT work forced back onto P7's model.** An envelope needs *two*
sustain bounds — `libxmp`'s `struct xmp_envelope` has `sus` *and* `sue`, and IT's
`s`/`sle` are the ends of a sustain loop — so D16, which had one, is amended. And
Impulse Tracker measures global volume against **128** where every other format
uses 64, which cannot be normalized away because `Vxx`'s parameter is on the same
scale; the module gained `:global-volume-base`. `pack/header-version` is 4.

**A defect the stereo question exposed.** S3M and XM refused a stereo sample with
`{:xmp/error :unsupported-feature :feature :stereo-sample}` and the new IT parser
with `{:xmp/error :stereo-sample}` — and the real-modules smoke check keys off the
error, so an XM or S3M refusal would have been reported as one this player does
not document. All four parsers now use one shape, and the smoke check asserts the
*feature*.

**Gate.** `(omkamra.xmp.tests/run-jvm)` → `124 tests, 757 assertions, 0 failures,
0 errors` over **24 real modules** (7 MOD-family, 6 S3M, 3 XM, 8 IT) — every one
of which now parses or is refused for a *documented* feature. `.cljc` compiles
into the `:omkamra.xmp` page build and each served `cljs-runtime/<ns>.js` carries
the current code. `clj-kondo` and `cljfmt` clean.

### Recreating the `itsex.c` reference

The shim is not in the repository, so regenerating the golden vector means
building one again: transcribe `itsex.c`'s `init_block`/`read_bits` and the two
`itsex_decompress*` functions, replacing the `HIO_HANDLE` reads with reads from a
`mmap`ed buffer (`gcc -O1 -o itref itsex_ref.c`), have `main` take
`file offset frames width it215`, and compare its little-endian output with
`omkamra.xmp.formats.itsex/decompress-*`. That is ~150 lines and half an hour;
worth it again only if the port is ever changed.

## 2026-12-31T02:10Z — P12 step 0: the loader's flow mode and event type

Started P12 by reading `libxmp`'s `scan.c` against our model, and the answer to
"are we ready" was *almost*: everything the scanner reads was there except two
facts P9–P11 had each decided not to record. Their reasoning was that `flow_mode`
"selects engine behaviour, so it belongs with the engine". **That was wrong**, and
`flow.c` is the proof — in `libxmp` flow mode *is* the pattern-loop, jump and
break semantics (`libxmp_process_pattern_loop/_jump/_break` branch on exactly
these bits), and `scan.c` calls those handlers, because a duration is the sum of
where the loops went. It is also not derivable from `:tracker-version`: an S3M
claiming 3.20+ is 3.21's mode where one claiming under 3.03 is 3.01's, and the
test that decides is a fingerprint across the whole header; IT's ladder applies
only inside its `0x01`/`0x02` tracker-major branch. This is D20, and D15, D17 and
D19 are amended in place rather than rewritten.

So the model gained `:flow-mode` (a keyword set, `module/flow-modes`, with the
nine presets our formats select) and `:read-event-type`; `module/unbit-mask` is
the inverse of `bit-mask` for a consumer reading a *packed* region; the header
gained both fields and `header-version` is 5. Each parser now assigns what its
loader would: S3M from its version word (four of the five branches fire on real
files), IT from `cwt` plus the ModPlug fingerprints it already computes, XM from
the tracker name (old ModPlug's mode, Skale's one bit), MOD from its descriptor
and the larger-than-four-channels rule.

**The test that earned its keep.** The preset masks are checked against the
numbers `common.h`'s macros evaluate to, computed with C's operators. It failed
immediately: my unused-bit run was one `nil` short, so every jump bit sat a
position low — `:jump-no-row-set` at 29 instead of 30. A keyword in the wrong bit
gives the scanner a *plausible duration for the wrong loop*, which is exactly the
failure a test has to catch, and reading the vector would never have caught it.

On 24 real modules the selection comes out as the C would: the three Scream
Tracker 3.00/3.01 S3Ms get 3.01's mode (which differs from 3.21 in the loop bits),
two IT-made S3Ms get IT's, `bookworm.it` and `beyond the network.it` get ModPlug's,
and `flt8-gidion.mod` — eight channels — gets FastTracker's event reading where
`pt-*.mod` keeps MOD's.

**Deliberately left undone: MOD's CIA/VBlank timing detection.** This is the one
remaining loader fact, and its effect is bounded enough to state exactly: the
`QUIRK_NOBPM` it can infer is read in one place (the `FX_SPEED` handler), and
`compare_vblank` runs a second scan only for a module of eight minutes or more. So
it cannot move a checkpoint for a shorter module that uses a tempo anywhere but
its tail. It is in the HANDOFF rather than half-done.

**Gate.** `131 tests, 826 assertions, 0 failures, 0 errors`. `.cljc` compiles into
the `:omkamra.xmp` page build and each served `cljs-runtime/<ns>.js` carries the
new code. `clj-kondo` 0/0, `cljfmt` clean.

## 2026-12-31T04:40Z — P12 step 1: the flow handlers, and a reference to check them against

`omkamra.xmp.flow` (`.cljc`): `libxmp`'s `flow.c` — `pattern-loop`,
`pattern-jump`, `pattern-break`, and the two resets, plus `end-row`, which is the
three field writes `scan.c` does at the end of a row. Every function takes the
module's flow-mode and quirk sets and returns a new state, so the scanner can
thread one through its traversal. `libxmp_process_line_jump` is deliberately not
ported: only `FX_LINE_JUMP` reaches it, and that is Archimedes/Digital Symphony,
which none of our four formats emits.

**The verification is the interesting part.** `flow.c` turns out to compile on
its own — its only dependencies are three fields of `context_data` (the channel
count, the flow mode and the quirks) and a `flow_control` — so instead of
hand-transcribing it the way `itsex.c` had to be, I could **call the original**.
A 130-line driver feeds it a scripted sequence of operations and prints the state
after each: all eleven fields and every channel's loop target and count.

Then a script of 8,946 operations — every preset this player assigns crossed with
seven quirk masks, random channels, rows and parameters — through both. **The
first run diverged on 1,022 lines.** The cause was real: I had dropped the C's
`if (looped && pbreak != 0)` gate, so a loop jump cancelled a pending jump or
break even when *nothing was pending* — which needs a pending effect to be
observable, so no amount of reading the code had caught it. With that fixed, the
script agrees line for line, and so do three further runs of ~36,000 operations
each (seeds 7, 31337, 999983 — about 70,000 state comparisons in total).

What found it was that the reference is *executable*. The `itsex.c` harness found
two bugs for the same reason. That is now three real defects in this project
caught by running the reference rather than reading it, and it is why the recipe
below is written down.

**The committed test** is a 52-state golden script and ten tests that name what
it only exercises. The golden script's expected output *is* `flow.c`'s output;
the named tests exist because thirteen numbers a line is a poor way to learn what
a loop jump does to a pending break. Writing them re-taught me two things the
reference then settled: a finished loop does not clear its destination (the row's
end does, which is why a break later in the same row still sees a loop jump as
pending), and an Impulse Tracker loop with no target starts at row 0 rather than
at row "unset", because IT has no `:loop-init-samerow`.

**Gate.** `142 tests, 871 assertions, 0 failures, 0 errors`. `.cljc` compiles
into the `:omkamra.xmp` page build and the served `cljs-runtime/omkamra.xmp.flow.js`
carries it. `clj-kondo` 0/0, `cljfmt` clean.

### Rebuilding the `flow.c` harness

It is not in the repository (it links against the `libxmp` checkout, which is not
either), so verifying a change to `omkamra.xmp.flow` means building it again:

1. A C driver that `#include`s `"common.h"` and `"player.h"`, allocates a
   `struct context_data` and a `struct pattern_loop[XMP_MAX_CHANNELS]` (assigning
   `f.loop`), initializes the flow the way `libxmp_reset_flow` does, and reads
   operations from stdin: `mode <channels> <flow_mode mask> <quirk mask>`,
   `loop <channel> <row> <param>`, `jump <p>`, `break <p>`, `endrow`,
   `patternreset`, `print`. `endrow` and `patternreset` are `scan.c`'s and
   `player.c`'s own transitions, pasted in.
2. `gcc -O1 -I src -I include flowref.c src/flow.c -o flowref` from the `libxmp`
   checkout root (`-I` for both `src` and `include`; no configure step is
   needed — the headers pull in no generated `config.h`).
3. The Clojure side reads the same operations and prints the same format, using
   `module/unbit-mask` to turn the two masks back into the keyword sets, and the
   two outputs are diffed. `endrow` echoes the values `scan.c` reads out of the
   flow before clearing them, so those are compared too.

The operation scripts were generated with a seeded Python script over the nine
presets × seven quirk masks, so a failure is reproducible from the seed alone.

## 2026-12-31T07:30Z — P12 done: the scanner, and a reference for it

`omkamra.xmp.scan` (`.cljc`) follows `libxmp`'s `scan.c` for sequence 0 and
produces the plan's checkpoints — total duration, the point the module loops back
to, one entry per order with its first-visit time and tempo — plus **a program**:
`[order row next]` steps a player follows, with `next` the index of the step to
play after this one. That is Robin's call from D21, and it is D22: the flow
semantics live once, in `omkamra.xmp.flow`, and the kernel gets derived data
rather than a second transcription of `flow.c`. A kernel's sequencer becomes
`step = program[step]`.

Two details make the program *equivalent* to a player rather than an
approximation: a row visited twice is **two steps** (where a row goes next depends
on how it was reached), and the walk is closed into a cycle where the module
closes it, so following it loops for ever exactly as `libxmp`'s player does.

### The scan was verified by running the reference, and it found two bugs

The scan is the biggest piece of arithmetic in this project, so reading `scan.c`
was not going to be enough. `libxmp` builds with `cmake` in a couple of minutes, and
a 100-line C program then loads each module, prints
`xmp_module_info.seq_data[0].duration`, and *plays* the module recording every
`(position, row)` it reaches. The player's walk is what a player does with the
control flow a scan resolves, so it is the right thing to compare a program
against — and it needs no knowledge of `scan.c`'s internals.

On the 24 modules in the gitignored `test-modules/`: **every duration identical,
and every walk identical** — 4032 steps for one, 17958 for another, position for
position. Two real defects came out of getting there, and both were in code with
passing tests behind it:

1. **In the scanner.** All three tempo handlers folded the rows counted so far
   into frames *after* converting them to time, so the ticks since the last tempo
   change were dropped. 15 of 24 durations were right and 6 were short, the worst
   by two minutes. It is the same shape of bug as the one `flow.c` gave me: a
   chain of expressions where one reads the value another is about to change.
2. **In the Impulse Tracker parser, from P11.** Its pattern reader collected each
   channel's events into a *list*, and the model then padded that list to the
   pattern's rows — so a channel with nothing to say on a row had its next event
   pulled up into it. Every IT module's events sat on the wrong rows. The event
   count was always right, which is why 142 tests and a valid-module assertion
   never noticed: a fixture with an event on every row cannot tell a list from a
   row-indexed track. `a-channels-events-keep-the-rows-they-were-stored-on` is
   the test that now would.

Finding (2) came from a *third* tool: a C dump of `libxmp`'s own view of a
module's events, which is the ground truth a parser's output can be diffed
against. With it fixed, **all 24 modules' events match byte for byte** across all
four formats — the strongest statement yet made about the parsers.

### Two things I did not finish, and one I chose not to

`test-modules/` is gitignored, so none of the above is a committed test. What is
committed is `scan_test.clj`: eight small fixtures written to files, handed to
that same C program, with **its** durations and **its** step walks baked in — plus
tests that name what the golden values only exercise.

The IT fixtures *cannot* be handed to libxmp: it identifies mine as Impulse
Tracker and then refuses to load them, and padding does not help, where an S3M
fixture loads once it is padded. So there is no reference duration for the IT
tempo test; its arithmetic is written out in the test instead, and it is covered
on real modules anyway. **Our S3M and IT fixtures are therefore not files libxmp
would load, which is worth knowing about the synthetic suite as a whole** — it
tests our reading of bytes it was built to produce, not files a tracker wrote.
Finding out why would be a small, worthwhile piece of work.

**Amended the same evening — the diagnosis above was wrong, and the work took
twenty minutes.** See the entry below; every fixture the suite builds is one
`libxmp` loads, and the IT fixture's duration *is* now the reference's.

**Deliberately not done: MOD's CIA/VBlank timing detection** (D20). Still the one
loader fact missing, still bounded: it can only move a checkpoint for a module
over eight minutes, or one whose only tempo effects are in its last two orders.

The reference kept only the shapes of its outputs, not the tools: `scanref.c`,
`eventdump.c` and the harnesses are in `/tmp`, and the DIARY's recipes are how to
rebuild them.

**Gate.** `153 tests, 1072 assertions, 0 failures, 0 errors`. On the real modules:
24/24 durations and 24/24 walks identical to `libxmp`, and 24/24 event streams
byte for byte. `.cljc` compiles into the `:omkamra.xmp` page build. `clj-kondo`
clean, `cljfmt` clean.

## 2026-12-31T09:05Z — every fixture is a module libxmp loads

I said the synthetic S3M and IT fixtures could not be handed to `libxmp` and
guessed that something structural was wrong with them. That was wrong, and the
twenty minutes it took to find out started with building libxmp with `-DDEBUG`,
which turns its loaders' `D_` calls into a `file:line` trace. Three rules came
out of it, none of which our own parser enforces:

1. **An S3M pattern occupies sixty-four rows whatever its length field says.**
   `s3m_load.c` reads `b = hio_read8(f)` in a loop bounded by `r < 64`, not by
   `pat_len`, and `goto err3`s on `hio_error` — so a pattern that stops early
   makes the loader read on into the *next* pattern, and off the end of the file,
   where it refuses the module. `s3m-pattern` now pads a short row list to
   sixty-four (and leaves a *longer* one alone, so a test can still watch our
   parser stop at sixty-four).
2. **An S3M order list must name a pattern.** `s3m_load.c` computes `mod->pat`
   from the orders and refuses the module when it is zero. Our parser has the
   same rule and the same message, so an all-marker S3M is not a fixture either
   implementation should build, and `scan_test` builds its 0-duration case from
   the model instead.
3. **A Soundtracker module needs four words of sample data.** `st_load.c`:
   `if (smp_size < 8) return -1`. Every Soundtracker fixture the suite builds
   already brings a sample; the one I wrote for the matrix did not, and that is
   what its refusal was about.

Two smaller things came out of the traces: `s3m-file`'s default header
(`uc 0`) was one `s3m_load.c` reads as ModPlug/PlayerPRO, so it now writes
`uc 16` like Scream Tracker itself; and the IT fixture failure I saw earlier was
not structural at all — it was the one-row pattern I had written before I knew
that an IT pattern declares its own row count where an S3M's is always 64.

**Verified, not assumed**: a matrix of sixteen fixtures — one per shape our
builders produce, per format, with samples, instruments, pan tables and the
effects a scan reads — and `xmp_test_module` plus `xmp_load_module` accept every
one of them. The single exception is deliberate and correct: a Soundtracker
fixture with no sample data is not a module, and both `libxmp` and a tracker
would agree.

**`fixtures_test.clj` is the part that lasts.** Each of the three rules is a test
that reads the fixture bytes and asserts what the loader needs — citing the line
that needs it, because none of them is obvious and breaking one is silent (our
parser still reads the file; only the reference notices). The S3M one is checked
for teeth: a deliberately short pattern leaves room for fourteen rows, and the
test fails.

With that, `tempo.it` *is* reference-backed after all: libxmp says 15955 ms for
exactly the bytes `scan_test.clj` builds, and 15955 is what the scan says — a
number I had previously had to derive by hand from the formula and mark as
un-referenced. So of the eight fixtures in `scan_test.clj`, all eight now have
`libxmp`'s own duration and seven have its own walk.

**Gate.** `157 tests, 1084 assertions, 0 failures, 0 errors`. `clj-kondo` clean,
`cljfmt` clean.

## HANDOFF

P0–P12 are complete. A module parses, packs, scans, and comes out as a flat region
set plus a program a kernel can execute a step at a time. Next is **P13 — the core
engine and the MOD vertical slice**, and the pieces it needs are all in place:

1. **The sequencer is now a table lookup** (D22). `omkamra.xmp.scan`'s `:program`
   is `[order row next]` per step; the kernel follows `next`, and never needs the
   flow semantics at all. `pack`'s header has `:flow-mode` (D20) for *effects* that
   read it (the pattern-loop cancellation rules), but not for where execution goes.
2. **What the kernel still has to decide per row**: how long it lasts (speed, tempo
   and their slides — effects it applies anyway) and what its events do.
   `scan.cljc`'s `effects` map and the order of its handlers are a working
   reference for the tempo arithmetic, verified against `libxmp` on 24 modules.
3. **P13a's gate is the `:interpreter` oracle** on a synthetic MOD: finite,
   non-silent RMS with correct order/row progression. The program makes "correct
   order/row progression" checkable against the same fixtures `scan_test.clj`
   already holds.
4. The rest of P13–P19 (effects, worklet host, UI, benchmark, acceptance).

Gaps carried forward, none of which block P13: IT's MIDI macro table (`Zxx`/`SFx`
translate to `FX_MACRO`/`FX_MACRO_SET`, which the engine cannot yet apply); MOD's
CIA/VBlank timing detection (D20); and ModPlug's XM extension chunks, whose flow
mode is the one fact a parser cannot yet state.

### The reference harnesses

They are not in the repository — they link against the `libxmp` checkout — so
re-running any of them means rebuilding them. All are in `/tmp` in this session
and all are short:

* `scanref.c` — `duration` prints `seq_data[0].duration` per module; `play` plays
  it and prints every `(position, row)` with its time, which is the walk a player
  takes and so the reference for a scan's program.
* `eventdump.c` — every event of every pattern in `libxmp`'s own view, which is
  what a parser's output can be diffed against (this is what found the IT row
  bug).
* `moddump.c`, `trackdump.c` — one pattern, or one track, in detail.
* `scanref`'s build: `cmake -S libxmp -B /tmp/libxmp-build` then
  `gcc -I libxmp/include scanref.c /tmp/libxmp-build/libxmp.a -lm`.
* A **debug** build is what explained the load refusals: `-DDEBUG` makes libxmp's
  loaders print their `D_` trace, with the file and line, to stdout.

None of this needs to be rebuilt for P13. It is written down because the next
question of the form "what does `libxmp` do here" is answered by running it.
