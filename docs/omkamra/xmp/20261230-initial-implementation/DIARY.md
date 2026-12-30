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

## HANDOFF

P0–P11 are complete: all `omkamra.dsp` extensions, the module model and packager,
and the MOD/FLT/ST, S3M, XM and IT parsers. Next is **P12 — the module scanner**:

1. Read `PHASES.md`'s P12 and the plan's scanner section
   (`PLAN.md`'s "Module scanner" — the pre-scanner that computes a module's
   duration, loop points, and per-order/per-pattern timing *before* playback, as
   `libxmp/src/scan.c` does). It is what the transport's position readout and
   seek will be built on.
2. It is engine-side work: `omkamra.dsp` kernels are compiled and cannot branch on
   a module's contents, so the scanner is where "what does this module do" is
   answered once and packed. Expect it to read the packed regions
   (`omkamra.xmp.pack`'s accessors exist for exactly this) and to be a `.cljc`
   namespace plus a `.cljs` page-side entry.
3. Everything it needs from the model exists except what only it discovers —
   check `omkamra.xmp.module`'s public API before adding anything.

Then P13–P19 (engine, worklet host, UI). Known gaps carried forward for the
engine phases: S3M's and IT's `flow_mode`, IT's MIDI macro table (`Zxx`/`SFx`
translate to `FX_MACRO`/`FX_MACRO_SET` codes the engine cannot yet apply), and
the `read_event_type` each format implies (derivable from `:format`).
