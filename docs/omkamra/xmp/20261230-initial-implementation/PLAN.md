# Implementation Plan: `omkamra.xmp` — Tracker Module Player on `omkamra.dsp`

## 1. Overview and Goals

Build a ClojureScript tracker module player (`omkamra.xmp`) supporting **MOD,
S3M, XM, and IT** files, closely following upstream `libxmp`
(`/home/rb/src/libxmp/libxmp`) for playback semantics and `xmp-cli` for the
player lifecycle.

The **entire playback engine — including the sequencer, effect processor,
virtual voice allocator, envelopes, filters, and mixer — runs inside
`omkamra.dsp`** as generic compiled `:js` and `:wasm` kernels (never
module-specialized). A central goal of this project is to **discover and close
real, general-purpose feature gaps in `omkamra.dsp`** exposed by implementing a
non-trivial, data-driven, real-time audio engine.

> **Architectural Rule — Keep `omkamra.dsp` strictly general.**
> Nothing specific to XMP, tracker formats, or module playback may be added to
> `omkamra.dsp`. Whenever the player hits a limitation in `omkamra.dsp`, we
> design and implement the **general** language/IR/backend/host capability that
> serves tracker players *and* other data-driven DSP workloads (samplers,
> wavetables, convolution, granular engines, spectral processors, etc.).

### Core Deliverables

1. **General-purpose `omkamra.dsp` extensions** (runtime-uploaded typed data
   buffers, unboxed typed backing stores, shared process state/buffers across
   callees, block-mode execution, host-readable telemetry, module-vs-playback
   reset separation, and Wasm `memory.grow` ABI), implemented across `:js`,
   `:wasm`, and `:interpreter` (preserving the JVM oracle and `run-all!`
   invariants).
2. **Module parsers (pure CLJS)** for **MOD, S3M, XM, and IT**, normalizing
   into a flat typed-array representation modeled on `libxmp`'s `xmp_module`
   structs, with clean errors for unsupported sub-variants.
3. **Generic `omkamra.dsp` player kernel(s)** authored in `omkamra.dsp`,
   pre-compiled from source at dev/build time to static **`:js`** (ES module)
   and **`:wasm`** (WAT assembled via pinned WABT `1.0.39` to `.wasm` bytes)
   artifacts at `:precision :f32`.
4. **Module pre-scanner** (following `libxmp/src/scan.c`) producing song
   duration, per-order seek checkpoints (`time`, `bpm`, `speed`, `gvl`,
   `start_row`), and loop points for seeking and end-of-song detection.
5. **Browser AudioWorklet host & benchmark runner** driving either the JS or
   Wasm artifact, supporting playback controls, seeking while playing, backend
   switching, live coarse worklet CPU/underrun telemetry, and an offline
   page-side JS-vs-Wasm `performance.now()` benchmark.
6. **Beveled/elevated 2D UI ("3D-looking" controls)** served through
   `omkamra.dev.on-demand-http` at `/omkamra/xmp`, with subpath-safe asset URLs
   ready for future static deployment to `zengoerc.github.io` (matching
   `piano-trainer`).
7. **Automated & real-module verification**: committed synthetic MOD/S3M/XM/IT
   fixtures with quantitative assertions, plus optional smoke checks over real
   modules stored in a `.gitignore`d `test-modules/` directory.

### Explicit Non-Goals (for this milestone)

- **No tracker UI**: no scrolling pattern/track/event view, no channel VU meters
  or oscilloscopes.
- **No WebGL / 3D scene**: "3D-looking" means classic elevated/beveled 2D
  controls (tactile hardware-deck style).
- **No `:interpreter` or `:jvm` player app targets**: the player *app* targets
  `:js` and `:wasm` only. (New general primitives added to `omkamra.dsp` *do*
  support `:interpreter` so JVM unit tests and oracle semantics stay intact;
  `:jvm` codegen may be deferred only when cleanly gated in
  `targets/capability.cljc`.)
- **No seamless state handoff on backend switch**: toggling JS ↔ WASM stops
  playback cleanly.
- **No formats beyond MOD, S3M, XM, IT** (and no depackers, ProWizard, Paula
  cycle-accurate simulator, AdLib/OPL channels, MED/FAR/HMN extras, or full IT
  MIDI macro scripting).
- **No unsupported sub-variants** (rejected cleanly with clear error messages):
  XM v1.02/1.03 (samples stored after patterns), XM ADPCM4
  (`reserved == 0xad`), OXM (Vorbis), IT v1.xx old instruments
  (`cmwt < 0x0200`). IT stereo samples (`IT_SMP_STEREO`) were a non-goal until
  P11 found published modules that need them; the player now serves them (D18).
- **No multi-sequence subsong switching**: playback and scanning cover sequence
  0 (stopping/looping at `0xFF` end markers).
- **No module-specialized recompilation**: kernels are compiled once (or once
  per format) and play any supported module loaded at runtime.
- **No runtime in-browser compilation**: the player page loads pre-compiled
  JS/Wasm artifacts so `malli`, `squint.compiler`, and `wabt` stay out of the
  player and deploy bundles.

---

## 2. Reference Architecture

### Upstream `libxmp` Mapping

The engine follows `libxmp`'s core separation (`/home/rb/src/libxmp/libxmp/src/`):

| `libxmp` module | Responsibility in `omkamra.xmp` |
|---|---|
| `loaders/{mod,flt,st,s3m,xm,it}_load.c`, `itsex.c`, `sample.c`, `common.c` | Pure CLJS binary parsers normalizing into flat typed buffers (including guard-frame padding) + metadata |
| `scan.c` | Pre-scan (sequence 0) for total duration, per-order checkpoints (`time`, `bpm`, `speed`, `gvl`, `start_row`), and loop points |
| `player.c`, `read_event.c`, `flow.c` | Tick loop, row reading, pattern flow (jump/break/loop/delay), envelopes, fadeout, keyoff |
| `effects.c` | Core effect handling (portamento, vibrato, tremolo, volslide, panslide, arpeggio, retrig, tremor, etc.) |
| `lfo.c`, `period.c`, `rng.c` | LFO waveforms; Amiga/linear period & note-to-frequency conversion; deterministic PRNG |
| `virtual.c` | Physical-channel → virtual-voice allocation, IT NNA/DCA/DCT handling, voice stealing |
| `filter.c` | IT 2-pole resonant lowpass filter coefficient setup & resonance LUT |
| `mixer.c`, `mix_all.c` | Resampling, nearest/linear interpolation, forward/reverse/bidir loops, anticlick, panning/volume ramping, stereo mixing |
| `control.c` | Transport/seek/position semantics (`xmp_seek_time`, `xmp_get_frame_info`) |

### System Data Flow

```mermaid
flowchart LR
    subgraph Build["Dev / Build Time (.dev/xmp/kernels/)"]
        DSPSrc["omkamra.dsp player source"] --> Compile["JVM dsp/compile<br/>(:js & :wasm, :f32)"]
        Compile --> JSArt["player-kernel.js<br/>(+ worklet global wrapper)"]
        Compile --> WATArt["player-kernel.wat"]
        Compile --> ABIArt["player-kernel-abi.json<br/>(:abi + :memory metadata)"]
        WATArt --> WABT["WABT 1.0.39<br/>(assemble)"]
        WABT --> WasmArt["player-kernel.wasm"]
    end

    subgraph Browser["Browser Runtime (/omkamra/xmp)"]
        File["User File (MOD/S3M/XM/IT)<br/>File input / drag & drop"] --> Parse["CLJS Parser<br/>(mod/flt/st/s3m/xm/it)"]
        Parse --> Pack["Module Packager<br/>(flat typed arrays + guard frames)"]
        Pack --> Scan["Module Scanner<br/>(duration + order checkpoints)"]
        Pack --> Host["Browser Audio Host<br/>(JS or WASM toggle)"]
        Scan --> UI["Beveled 2D UI<br/>(controls, seek bar, metrics)"]
        JSArt & WasmArt --> Worklet["AudioWorklet (:esm)<br/>(:omkamra.xmp.worklet)"]
        Host --> Worklet
        Worklet --> Audio["Stereo Audio Output"]
        Worklet --> LiveStats["Coarse Worklet Telemetry<br/>(order/row/time, Date.now avg, slips)"]
        LiveStats --> UI
        Pack --> Bench["Offline Page Benchmark<br/>(performance.now, avg/p95/max/%)"]
        Bench --> UI
        UI -->|"play/pause/stop/seek/volume/loop/backend"| Host
    end
```

### Integration with `omkamra.dev.on-demand-http` & Future Deploy

In `shadow-cljs.edn` (note `R6`: restarting the dev JVM is required after
editing `shadow-cljs.edn`):

1. **Page build — `:omkamra.xmp`** (exact build ID required by
   `omkamra.dev.on-demand-http/core.clj` and `omkamra.dev.frontend/shadow.clj`
   so `/omkamra/xmp` resolves to namespace `omkamra.xmp`):
   - `:target :browser`
   - `:output-dir ".dev/cljs/omkamra/xmp"`
   - `:asset-path "/omkamra/xmp"`
   - `:modules {:main {:init-fn omkamra.xmp/init}}`
   - No `malli`, `squint.compiler`, or `wabt` dependency in this build (and
     therefore no `"fs"`/`"process"` WABT resolve stubs needed).
2. **Worklet build — `:omkamra.xmp.worklet`** (following the
   `:omkamra.dsp.pool-worklet` `:target :esm` pattern):
   - `:target :esm`
   - `:runtime :custom`
   - `:devtools {:enabled false :console-support false}`
   - `:output-dir ".dev/esm/omkamra/xmp/worklet"`
   - `:omkamra.dev.frontend/asset-path "/omkamra/xmp-worklet"`
   - `:modules {:main {:entries [omkamra.xmp.worklet]}}`
   - Loads the pre-compiled JS kernel module or `.wasm` binary passed/fetched
     from the page, receives uploaded module buffers over `MessagePort`, and
     avoids any `squint_core` or dynamic `import()` issues inside the worklet
     scope.
3. **Subpath-safe asset URLs (for `zengoerc.github.io`)**:
   - Declare URLs with `goog-define` (e.g., worklet URL, JS kernel URL, Wasm
     binary URL), defaulting to dev paths served under `/omkamra/xmp-worklet/...`
     and `/omkamra/xmp/...`, overridable via `:closure-defines` in
     `deploy/zengoerc.github.io/manifest.edn` to `./assets/...` (mirroring
     `:piano-trainer`).
   - Add a Ring asset handler (`omkamra.xmp.dev.assets`, mirroring
     `omkamra.piano-trainer.dev.assets`) using **dot-free Var URIs** (because
     `omkamra.dev.on-demand-http` resolves the final URI segment as a Clojure
     Var name):
     - `/omkamra/xmp/dev/assets/player-kernel-js` (`player-kernel.js`, pure ES
       module exporting `createKernel` for the page benchmark via `import(...)`)
     - `/omkamra/xmp/dev/assets/player-kernel-worklet-js`
       (`player-kernel-worklet.js`, self-contained module that assigns
       `globalThis.__omkamraXmpCreateKernel = createKernel` when loaded via
       `audioWorklet.addModule(...)`, avoiding dynamic `import()` inside
       `AudioWorkletGlobalScope` per `TRAPS.md` `T19`)
     - `/omkamra/xmp/dev/assets/player-kernel-wasm` (`player-kernel.wasm`)
     - `/omkamra/xmp/dev/assets/player-kernel-abi` (`player-kernel-abi.json`)
   - For future `zengoerc.github.io` deployment, override all URLs via
     `:closure-defines` to `./assets/...` and register the same generated files
     as `:assets` in `deploy/zengoerc.github.io/manifest.edn`.
   - **Pre-compilation pipeline**: a dev entrypoint (e.g.,
     `omkamra.xmp.build/compile-kernels!`) compiles the generic `omkamra.dsp`
     player definition(s) on the JVM via `dsp/compile` for `:js` and `:wasm`
     (`:precision :f32`), writes artifacts under `.dev/xmp/kernels/` (gitignored,
     matching `.dev/cljs/` and `.dev/esm/`):
     - `player-kernel.js` (ES module exporting `createKernel`)
     - `player-kernel-worklet.js` (standalone copy assigning
       `globalThis.__omkamraXmpCreateKernel = createKernel`, no relative or
       dynamic imports)
     - `player-kernel.wat`
     - `player-kernel.wasm` (assembled from `player-kernel.wat` using the
       pinned WABT `1.0.39` npm package; fails loudly before overwriting stale
       outputs)
     - `player-kernel-abi.json` (canonical metadata derived directly from
       `dsp/compile`'s `:abi` and `:memory` — `outputOffset`, `channelStride`,
       `frameCapacity`, `dataBase`, external buffer IDs/types, telemetry slot
       indices/offsets, control argument indices — so neither the worklet nor
       the page benchmark runner ever hardcodes offsets).

---

## 3. General-Purpose `omkamra.dsp` Extensions Required

Verified against `src/omkamra/dsp/{descriptor.cljc, compiler.cljc,
ir/lowering.cljc, ir/inline.cljc, ir/policy.cljc, targets/capability.cljc,
targets/js.cljc, targets/wasm.cljc, targets/interpreter.cljc}`:

All additions below are **domain-agnostic** — zero XMP, tracker, or module
concepts enter `omkamra.dsp`.

### Ext 1 — External Typed Data Buffers (Host-Uploaded Regions)
- **Current limitation**: `ProcessSource` only admits float `:input`, `:output`,
  `:lanes`, and `:shared` regions sized by `:frame-capacity`. `:state` arrays
  are compile-time sized and initialized from literals inside `init`.
- **General feature**:
  - Declare named external data regions on a process (`:data` or external
    `:buffers`) with element types (`:i8`, `:u8`, `:i16`, `:u16`, `:i32`, `:f32`,
    `:f64`) and read-only / read-write access mode.
  - Variable length supplied by the host at load/bind time (not baked into
    compile-time `:state`, and never wiped by `memory.fill` inside `reset()`).
  - Portable IR load/store ops (`:data-load` / `:data-store` + length query
    `:data-length` or equivalent) with explicit bounds semantics.
  - Symmetric host ABI:
    - **JS**: `kernel.setBuffer(id, typedArray)` storing the exact typed array
      (`Int8Array`, `Uint8Array`, `Int16Array`, `Uint16Array`, `Int32Array`,
      `Float32Array`, `Float64Array`) with zero boxing.
    - **Wasm**: host allocates/uploads bytes into linear memory (see Ext 6) and
      passes/binds `(offset, byteLength)` (or element count) via exported
      setters or table header.
    - **Interpreter**: holds typed/vector storage in the instance context for
      oracle testing and JVM unit tests.

### Ext 2 — Unboxed Typed State Backing Stores on JS & Compact Storage on Wasm
- **Current limitation**:
  - `targets/js.cljc` (`arena-form`) uses `Float32Array`/`Float64Array` only
    when *every* state slot is `:float`; a single `:int` or `:boolean` slot
    downgrades the **entire** arena to a boxed JS `Array(n).fill(0)`.
  - `targets/wasm.cljc` (`state-memory-layout`) aligns every slot to the block's
    float width (4 or 8 bytes).
- **General feature**:
  - Split JS state backing stores by physical type (e.g., `Float32Array` /
    `Float64Array` for floats and `Int32Array` for ints/booleans, keeping
    existing ABI compatibility where hosts inspect single-type arenas).
  - On Wasm, align each state slot by its own element alignment (4 bytes for
    `i32`/`f32`, 8 bytes for `f64`) rather than over-aligning ints to 8 bytes
    in f64 mode (and support packed element views in Ext 1).

### Ext 3 — Shared Process State & External Buffer Access from Callees
- **Current limitation**: Under `D19`/`D47`, every `dsp/defn` callee receives
  its own private per-call-site state partition and only accepts scalar or
  float-tuple parameters (`ir/lowering.cljc:1656-1671`,
  `targets/js.cljc:660-684`, `targets/wasm.cljc:1534-1586`). Attempting to
  inline a full engine into the entry hits `inlining-statement-limit` (`20000`
  in `ir/inline.cljc:18`).
- **General feature**:
  - Allow callees (within a process compilation unit) to read/write declared
    process-level **state** / **external data buffers** without copying them
    into private partitions (e.g., explicit buffer/state reference parameters or
    process-scoped helper definitions compiled with access to the entry's arena
    and external buffer descriptors).
  - Keeps call graphs clean and modular for any large DSP program (sequencers,
    filterbanks, granular engines, codecs, etc.).
  - Update linker/IR/inlining validation so recursion remains rejected and
    `calls?` targets emit real calls instead of exploding statement counts.

### Ext 4 — Block-Mode Process Execution & Explicit `frame` Binding
- **Current limitation**: `targets/js.cljc:700-718` and
  `targets/wasm.cljc:1406-1480` unconditionally wrap the entry body in
  `for (frame = 0; frame < frames; frame++)`. `context-bindings`
  (`ir/lowering.cljc:2286-2291`) does not expose `frame`, and `frame-index`
  always lowers `(buffer-store :output ch offset val)` to `frame + offset`.
- **General feature**:
  - Add an opt-in **block-mode** process shape (e.g. `:execution :block`,
    defaulting to existing `:frame` for 100% backwards compatibility) where the
    body runs **once per `process()` call**, with `frames` and `sample-rate` in
    scope, and absolute `frame`-indexed `buffer-load`/`buffer-store` access to
    `:output`/`:input`/`:lanes`/`:shared`.
  - Enables voice-outer / frame-inner mixing, once-per-block command handling,
    chunked fast-forward work, once-per-block telemetry writes, and block-based
    DSP (FFT, overlap-add, packet decoders).

### Ext 5 — General Host-Readable Telemetry / Exported State Slots
- **Current limitation**: `lowering.cljc` (`special-slots`) only supports
  `:activity` (bit 0, `:int`).
- **General feature**:
  - Generalize host-readable named state/telemetry slots (preserving `:activity`
    at bit 0 as-is) so a process can declare named scalar output slots (int or
    float) written during `process()` and read cleanly by the host via ABI
    metadata on `:js`, `:wasm`, and `:interpreter`.
  - Useful for any engine exposing playhead position, meters, voice counts,
    status flags, or diagnostics.

### Ext 6 — Wasm Dynamic Linear Memory (`data-base` + `memory.grow`)
- **Current limitation**: `targets/wasm.cljc:257-339` computes a static
  `initial-pages` layout and `emit-init` runs `memory.fill` over `:state`.
- **General feature**:
  - Place all host-uploaded external data buffers (Ext 1) *above* the static
    regions (`input`, `output`, `lanes`, `shared`, `state`, `scratch`, `table`),
    starting at an aligned `:data-base` offset exposed in `:memory` ABI
    metadata.
  - Export a helper or let the host grow linear memory via `memory.grow` when
    uploading variable-sized buffers (checking for `-1` OOM and returning a
    structured error instead of corrupting memory).
  - Never include the external data region inside `init()`/`reset()`'s
    `memory.fill`, so **uploaded data persists across `reset()`**.
  - On the host wrapper side, refresh all typed-array views (`view`, `i32View`,
    etc.) whenever `memory.buffer` changes (extending
    `worklet_adapters/wasm.cljs:224-230`).

### Ext 7 — Compiler Invariants & Oracle Compatibility (`run-all!`)
Every new `omkamra.dsp` language/IR feature must satisfy existing repo
invariants:
- **`:interpreter` oracle**: implement Ext 1–5 on `:interpreter` so JVM unit
  tests can execute them directly and `:interpreter` stays the semantic oracle.
- **`targets/capability.cljc`**: if `:jvm` codegen is deferred for any new
  feature (e.g., Ext 1/3/4/5), gate it explicitly in `targets/capability.cljc`
  so requesting it on `:jvm` produces a clear refusal rather than an internal
  compiler error.
- **`vectors` / `refusals` / `harness.suites`**:
  - Any new symbol added to `linker/language-symbols` gets an entry in
    `omkamra.dsp.harness.vectors` (or `vectors/structural-forms`).
  - Any new `:dsp/error` kind gets an entry in `vectors/refusals` (tested on
    both JVM and browser).
  - Any new browser testbed check has its selection needle registered in
    `omkamra.dsp.harness.suites` so `run-all!` coverage passes (`DSP-T5`).
- **Two-world compiler equivalence**: keep all front-end/IR/JS/Wasm changes
  portable `.cljc` so JVM and browser compilers continue to agree.
- **Keep existing tests passing**: `(omkamra.dsp.tests.suite/run-all!)` stays
  green with all existing budgets intact.

### Additional Friction to Monitor (Address Only If Hit)
- Large multi-callee modules: IR/WAT/JS code size, compile time, `case`-style
  integer dispatch ergonomics, `break`/`continue`/early return inside loops.
- `policy.cljc` `:strict-safety?` defaults to warning only for dynamic indices;
  keep it that way.
- WABT `1.0.39` validation/assembly performance and function/local limits on the
  full engine kernel.

---

## 4. Player Engine Design (`omkamra.xmp`)

### Precision, RNG & Format Representation Decisions
- **Audio & mixing precision**: `:precision :f32` on both JS and Wasm.
- **Sample phase precision**: split integer + fractional phase
  (`pos-int: i32`, `pos-frac: f32` in `[0, 1)`) so long samples and high sample
  rates do not suffer `f32` mantissa drift during playback or looping.
- **Period representation**: `:f32` (or scaled integer/fixed-point where needed
  for exact Amiga/linear period arithmetic); verify pitch accuracy on long
  samples and slides.
- **Deterministic PRNG**: port `libxmp/src/rng.c` inside `omkamra.dsp` with a
  fixed seed reset on seek/start, so random volume/pan variation (IT) and random
  vibrato match deterministically between JS and Wasm.
- **Quirk bitmask**: use bits `0..30` only (signed 32-bit `:int` in
  `omkamra.dsp` — never bit 31).

### Module Data Packaging (Flat Typed Buffers)

A pure CLJS packager converts parsed MOD, S3M, XM, and IT files into flat
external buffers (uploaded via `omkamra.dsp` Ext 1):

- **Header/meta buffer (`i32`)**: format ID, quirk bitmask (bits `0..30`),
  initial speed/BPM/global vol, channel count, order length (sequence 0),
  pattern count, instrument count, sample count, default flags, sequence-0 end
  order.
- **Order table (`u16` or `i32`)**: sequence of pattern indices (preserving
  `0xFE` skip / `0xFF` end markers).
- **Pattern index (`i32`) & packed track events (`u8`/`i32`)**: flat mapping
  `(pattern, chn)` → track offset + row count; packed events
  `(note, ins, vol, fxt, fxp, f2t, f2p, flag)` at 8 bytes/event (matching
  `struct xmp_event`).
- **Channel defaults (`i32`)**: initial pan, vol, flags (surround/mute).
- **Instruments, subinstruments & keymaps (`i32`)**: volume, fadeout, NNA/DCT/
  DCA, vibrato params, key→subinstrument note map, envelope header offsets.
- **Envelopes (`i16` / `i32`)**: volume, pan, and pitch/filter envelope point
  pairs `(x, y)` plus flags (`on`/`sus`/`loop`/`sloop`/`carry`/`filter`),
  `sus`/`sue`/`lps`/`lpe`.
- **Sample headers (`i32`)**: byte/frame offset into PCM pool (after leading
  guard frames), length, loop start/end, sustain loop start/end, volume,
  finetune/relnote/c2spd, pan, flags (16-bit, loop, bidir, sustain loop,
  reverse).
- **Sample PCM pool (`i16` or `i8`/`i16`) with guard-frame padding**:
  contiguous buffer holding decoded signed PCM frames. Following
  `libxmp/src/loaders/sample.c`, **pad each sample's start and end (and loop
  wrap points) with guard frames** (e.g., 2–4 frames) so linear interpolation
  never reads into adjacent samples or requires branching inside the hot inner
  loop.

One unified quirk-driven kernel handles all four formats (mirroring `libxmp`),
with the option to split per-format kernels later only if profiling justifies
it.

### Format Parser Scope & Known `libxmp` Variants

- **MOD / FLT4 / FLT8 / Soundtracker**:
  - Standard Protracker `M.K.`, `M!K!`, `xCHN`, `xxCH` (`mod_load.c`).
  - `FLT4` / `FLT8` (`flt_load.c`): handle `FLT8` interleaved 4+4 channel
    pattern pairs (`order[i] >> 1`), not flat 8-channel patterns.
  - 15-sample Soundtracker (`st_load.c`): no magic signature — apply strict
    header/length/sample-size/period heuristics so corrupt or random files are
    cleanly rejected instead of misparsed as MOD.
- **S3M** (`s3m_load.c`):
  - `SCRM`, 8-bit/16-bit mono PCM samples, AdLib channels skipped silently,
    shared effect memory, volume column, default pan, `C2SPD` tuning.
- **XM** (`xm_load.c`):
  - FastTracker II v1.04, instruments with multi-sample keymaps, volume/pan
    envelopes (sustain + loop), auto-vibrato, fadeout, linear & Amiga frequency
    tables, delta-encoded 8-bit/16-bit samples, volume column effects.
  - **Cleanly reject** XM v1.02/1.03, XM ADPCM4 (`reserved == 0xad`), and OXM
    (Vorbis) with descriptive error messages.
- **IT** (`it_load.c`, `itsex.c`):
  - Impulse Tracker v2.xx, instruments + sample-only mode, delta/IT214/IT215
    compressed samples, volume/pan/pitch/filter envelopes, sustain loops,
    NNA/DCA/DCT virtual channels (up to 64 physical channels, 128 virtual
    mixer voices), 2-pole resonant filter, surround panning, global/channel/
    sample volume.
  - Stereo samples (`IT_SMP_STEREO`), which P11 found in half the published
    modules fetched for the smoke check: two whole channels, kept interleaved
    with every index in frames (D18).
  - **Cleanly reject** IT v1.xx old instruments (`cmwt < 0x0200`) with
    descriptive error messages.

### Core Effects & Mixer (Initial Milestone)

- **Effects**: arpeggio, porta up/down (+ fine/extra-fine), tone portamento,
  vibrato, toneporta+volslide, vibrato+volslide, tremolo, set panning, sample
  offset, volume slide (+ fine), position jump, set volume, pattern break, set
  speed/BPM/tempo, note cut/delay/retrig/multi-retrig, tremor, fine vol slides,
  pattern loop/delay, global volume + slide, keyoff, panning slide, panbrello
  (basic), IT filter cutoff/res (basic `Zxx` macro).
- **Mixer** (voice-outer / frame-inner loop via Ext 4 block-mode execution):
  - Stereo `f32` output, nearest & linear interpolation, forward & ping-pong
    (bidirectional) loops, sustain loops, reverse play, basic volume ramping /
    anticlick, headroom scaling + saturation matching `xmp-cli` defaults.

### Pre-Scanner & Seeking State Machine

Following `libxmp/src/scan.c` and `control.c:243-342`:

- **Pre-scanner (pure CLJS, sequence 0 only)**:
  - Stops at `0xFF` end markers, skips `0xFE` markers, detects loops via visited
    `(order, row)` matrix and pattern-loop state.
  - Produces:
    - `total-duration-ms` and `total-frames` (at current sample rate)
    - `loop-order` / `loop-row` / `loop-time-ms` (if looping)
    - Per-order checkpoint table `orders[ord]`: `{time-ms, bpm, speed, gvl,
      start-row, visited?}`
  - **Edge cases**: empty, all-marker, or 0-duration modules return
    `duration-ms = 0`, disable seeking (no `0/0` NaN in the seek bar), and show
    a clear status indicator.
- **Seeking state machine** (handled via block-mode commands, Ext 4):
  1. Target seek timestamp `t` (clamped to `[0, total-duration-ms]`).
  2. Pick the latest order `ord` in `orders[]` with `time-ms <= t` (or order 0
     if seeking backward to start).
  3. **Full checkpoint reset**: clear all active virtual voices, channel
     states, effect memories, pattern-loop counters, PRNG seed, and output
     anticlick buffers; seed `order = ord`, `row = orders[ord].start-row`,
     `speed = orders[ord].speed`, `bpm = orders[ord].bpm`,
     `gvl = orders[ord].gvl`, `elapsed-ms = orders[ord].time-ms`.
  4. **Bounded chunked fast-forward**: advance sequencer ticks silently (no PCM
     mixing) until `elapsed-ms >= t`, capped at a strict tick budget per
     `process()` block (yielding silent audio while in `:seeking` state).
  5. **Pathological loop guard**: cap total fast-forward ticks (mirroring
     `libxmp`'s `1 << 13` frame cap and aborting on backward time wrap) — if
     exceeded, stop seeking at current valid state and emit a warning flag in
     telemetry rather than hanging in `:seeking`.
  6. **Re-entrant seek**: a new seek arriving while `:seeking` immediately
     cancels the old seek target and restarts from step 2 with the new target.

---

## 5. Audio Host, Backend Switching & Performance Measurement

### Audio Host Lifecycle
- Unified browser controller manages:
  - Pre-compiled `:js` and `:wasm` generic kernel assets plus
    `player-kernel-abi.json` (fetched once and cached; JS kernel loaded via
    `audioWorklet.addModule(jsWorkletKernelUrl)` for the worklet and via
    `import(jsKernelUrl)` for the page benchmark runner).
  - Current parsed/packed module buffers + scan result.
  - Selected backend (`:js` or `:wasm`). Switching backend stops playback
    cleanly, resets telemetry/metrics for the new backend, swaps the
    AudioWorkletNode processor, and re-uploads the currently loaded module
    buffers.
  - Transport state: `:empty`, `:stopped`, `:playing`, `:paused`, `:seeking`,
    plus volume and loop toggle.
  - Autoplay policy: explicitly call `audioCtx.resume()` inside the user's Play
    gesture handler.
- **AudioWorklet (`:omkamra.xmp.worklet`)**:
  - Runs the selected kernel in block mode on the audio rendering thread.
  - Commands via `MessagePort`: load buffers (using transferable
    `ArrayBuffer`s where practical; handle Wasm OOM cleanly and reply with
    status/error), play, pause, stop, seek, set-volume, set-loop.
  - Zero-allocation steady-state `process()` callback; sends throttled
    telemetry snapshots (~15–20 Hz): `order`, `row`, `elapsed-ms`,
    `duration-ms`, `state`, `active-voices`, `ended?`, `looped?`, `backend`,
    `seek-warning?`, plus coarse worklet stats.

### Performance Measurement (Grounded in `TRAPS.md` `T19`)

Because Chromium's `AudioWorkletGlobalScope` has **no `performance` global**
(`T19`, `Date.now()` is 1 ms integer ticks), performance comparison uses **two
honest, complementary mechanisms**:

1. **Live worklet indicator (during playback):**
   - Coarse rolling **avg render ms** and **avg % audio budget**, computed by
     accumulating `Date.now()` deltas across batched blocks (e.g., 64 blocks)
     so integer quantization averages down without pretending to measure sub-ms
     single-block spikes.
   - **Callback slip / gap underrun count** (detecting when the wall-clock
     interval between consecutive callbacks exceeds expected block duration by
     a clear threshold, or when a batched interval exceeds its budget).
   - Zero-allocation fixed ring/accumulator inside the worklet.
2. **Page-side "Benchmark JS vs WASM" action (accurate sub-ms comparison):**
   - Runs a fixed slice of the loaded module (e.g., 2–5 seconds or N blocks)
     through **both** the JS and Wasm pre-compiled kernels on the page using
     `performance.now()` (with a synchronous runner matching
     `hosts.browser/process-runner`), after a short warmup.
   - Reports accurate side-by-side **avg ms**, **p95 ms**, **max ms**,
     **avg/peak % audio budget** (`renderMs / (frames / sampleRate * 1000) * 100`),
     **speedup factor (JS / Wasm)**, and **blocks exceeding budget**.
   - Clearly labeled so users know live vs. offline benchmark provenance.

---

## 6. UI Design (Classic Beveled 2D Deck)

Plain ClojureScript DOM + CSS (zero WebGL, zero heavy UI framework) served at
`/omkamra/xmp`:

- **Visual style**: classic elevated/beveled 2D controls (crisp highlight/shadow
  inset & outset borders, recessed LCD readout panel, tactile active/pressed
  states, slate/metallic palette).
- **Controls & Readouts**:
  - **Open File button + drag-and-drop zone** accepting `.mod`, `.s3m`, `.xm`,
    `.it`, displaying clear error messages on invalid/corrupt files or
    unsupported sub-variants (and disabling playback on failure).
  - **Module metadata LCD**: title, format (e.g. `XM (FT2)`), channel count,
    pattern/order count, instrument/sample count, detected duration.
  - **Position LCD**: `MM:SS / MM:SS`, `Order XX/YY · Row ZZ`, active voices,
    state indicator (`EMPTY` / `STOPPED` / `PLAYING` / `PAUSED` / `SEEKING` /
    `ERROR`).
  - **Seek bar**: interactive slider spanning `0` to `total-duration-ms`
    (disabled when duration is 0); works while stopped and while playing.
  - **Transport**: Play, Pause, Stop + Loop toggle.
  - **Volume control**: beveled slider (0–100%).
  - **Backend selector**: radio group for **JS** and **WASM** (switching stops
    playback and switches the active engine).
  - **CPU / Performance panel**:
    - Live playback: coarse rolling avg ms, avg % budget (with bar), callback
      slip/underrun count, reset button.
    - Benchmark button (**"Benchmark JS vs WASM"**): displays side-by-side
      `performance.now()` avg ms, p95 ms, max ms, % budget (avg/peak), overrun
      count, and speedup ratio.

---

## 7. Testing & Verification Strategy

### Synthetic Committed Fixtures & `.gitignore`d Real Modules
- Add `test-modules/` to `.gitignore` for user-supplied real MOD, S3M, XM, and
  IT files (never committed).
- Commit small **synthetic binary test modules** (MOD, S3M, XM, IT — generated
  or tiny hand-crafted fixtures under `src/omkamra/xmp/tests/fixtures/` or
  `test/omkamra/xmp/fixtures/`) covering:
  - Note triggers, tempo/speed change, forward/bidir loops, volume & pan
    envelopes, panning, keyoff/fadeout, pattern jump/break/loop, IT resonant
    filter, IT NNA virtual voice continuation, IT214/IT215 compressed sample
    decode, a stereo sample in each of XM/S3M/IT, `FLT8` interleaved pattern
    decode, and clean rejection of unsupported sub-variants (XM ADPCM4, old IT
    instruments, corrupt/truncated files, 0-duration all-marker module).

### Automated Verification
1. **`omkamra.dsp` regression, oracle & suite invariants**:
   - Targeted JVM unit tests in `src/omkamra/dsp/tests/` exercising Ext 1–6
     (including `:interpreter` oracle execution, `:jvm` capability refusal
     when gated, `memory.grow` OOM handling, view refresh on buffer growth, and
     reset preserving uploaded buffers).
   - Register new symbols/errors/checks in `vectors`, `refusals`, and
     `harness.suites` as required; keep `(omkamra.dsp.tests.suite/run-all!)`
     green.
   - Follow `R4` (lint/format) and `R5` (prove new checks can fail).
2. **Parser & scanner tests**:
   - Verify synthetic MOD/FLT8/ST/S3M/XM/IT fixtures parse cleanly, guard
     frames are populated properly, unsupported sub-variants throw descriptive
     errors, and `scan` computes expected durations/order checkpoints/loops
     (including `0xFF` end markers and 0-duration edge cases).
   - Optional smoke pass over `test-modules/` (skipped with a clear message if
     absent/empty).
3. **JS vs. Wasm engine equivalence & seeking checks (browser)**:
   - Drive the pre-compiled **JS** and **WASM** kernels through a synchronous
     browser runner (matching `hosts.browser/process-runner`, **not**
     `OfflineAudioContext` alone — avoiding `T20`/`T31` message-lag traps, and
     never timing Wasm in Node).
   - Assert quantitative pass criteria on synthetic modules (and `test-modules/`
     when present):
     - All output finite (no NaN/Inf) and non-silent (RMS above threshold).
     - Order/row telemetry matches scanner checkpoints within 1 row.
     - Loops, envelopes, panning, and IT resonant filter change output as
       expected (e.g., spectral/RMS energy difference with filter cutoff low vs.
       high).
     - **JS-vs-Wasm equivalence**: max sample abs diff within explicit `:f32`
       tolerance (e.g. `<= 1e-4`, or tight documented tolerance for transcendentals
       / resonant filter; deterministic RNG keeps random effects identical).
     - **Seek checks**: seeking forward/backward past a tempo change lands on
       expected order/row/speed, resets voices cleanly, re-entrant seek picks
       the latest target, and pathological loop hits the tick cap cleanly.
     - Report browser `performance.now()` JS vs. Wasm timings.
4. **Reference comparison against `libxmp`**:
   - During debugging/tuning, optionally render reference WAVs with upstream
     `libxmp` / `xmp-cli` offline to compare envelope timing, pitch, panning,
     loop behavior, and RMS energy.
5. **Browser UI & AudioWorklet verification (`omkamra.dev.playwright`)**:
   - Verify `/omkamra/xmp` loads with zero console errors, renders beveled 2D
     controls (no WebGL/canvas tracker grid), signals worklet readiness via app
     state (accounting for `T13`), switches JS ↔ WASM radio buttons cleanly,
     loads a synthetic module, runs the Benchmark button and populates sub-ms
     metrics, and handles Play/Seek/Stop cleanly (with documented headless
     autoplay handling).

---

## 8. Key Risks and Mitigations

| Risk | Mitigation |
|---|---|
| `omkamra.dsp` extensions accidentally leak XMP concepts or break `run-all!` | Enforce strict domain-agnostic design (buffers, typed arenas, callee shared state, block mode, telemetry, `memory.grow`); implement on `:interpreter`, gate `:jvm` in `capability.cljc` if deferred, and run `run-all!`. |
| Pre-compiled engine kernel is slow to compile or hits Wasm/WABT limits | Build an early vertical-slice MOD kernel to measure JVM compile time, WAT size, WABT `1.0.39` assembly time, and function/local counts before adding S3M/XM/IT. |
| Large IT/XM samples trigger Wasm `memory.grow` OOM or detached view bugs | Check `memory.grow` return value `-1` and surface clean error; centralize typed-array view creation/refresh on every `memory.buffer` change; never copy PCM through `init`/`reset`. |
| `AudioWorkletGlobalScope` has no `performance.now()` (`T19`) | Use batched `Date.now()` avg + callback slip count in live mode, and a dedicated page-side `performance.now()` benchmark runner for accurate JS vs. Wasm comparison. |
| Seeking inside long or looping modules stalls or hangs the audio thread | Full checkpoint reset from `scan.c` order table, bounded fast-forward ticks per block, global tick cap matching `libxmp`, and re-entrant seek cancellation. |
| `f32` phase drift on long samples / high sample rates | Split `(pos-int: i32, pos-frac: f32)` phase inside the mixer; verify with a long-loop pitch/position synthetic fixture. |
| Deploy subpath breakage when moving to `zengoerc.github.io` | Use `goog-define` / `:closure-defines` for worklet, JS kernel, and Wasm binary URLs from day one (matching `piano-trainer`). |

---

## 9. Acceptance Criteria

The milestone is complete when all of the following hold:

1. **General-purpose `omkamra.dsp` extensions**: external typed data buffers
   (with unboxed typed arrays on JS and `data-base` + `memory.grow` on Wasm),
   split typed JS state backing stores, shared process state/buffer access from
   callees, block-mode execution with `frame` binding, and general host-readable
   telemetry slots all exist with **zero XMP/tracker-specific code in
   `omkamra.dsp`**, work on `:js`, `:wasm`, and `:interpreter` (with `:jvm`
   explicitly gated if omitted), and `(omkamra.dsp.tests.suite/run-all!)` passes.
2. **Pre-compiled generic kernels**: static `player-kernel.js`,
   `player-kernel-worklet.js`, `player-kernel.wasm`, and
   `player-kernel-abi.json` are generated under `.dev/xmp/kernels/` from
   `omkamra.dsp` source (with `.wasm` assembled via pinned WABT `1.0.39`),
   served through dot-free Var URIs in `omkamra.xmp.dev.assets`, play any
   supported module without recompiling on file load, and the `:omkamra.xmp` /
   `:omkamra.xmp.worklet` builds carry no `malli`, `squint.compiler`, or `wabt`
   runtime dependency.
3. **Full engine in `omkamra.dsp`**: the sequencer, effect state machine,
   envelope evaluation, deterministic PRNG, virtual voice allocator, IT filter,
   and mixer all live in `omkamra.dsp` source definitions.
4. **Quantitative synthetic module pass + real-module smoke**: committed
   synthetic MOD, FLT8, S3M, XM, and IT fixtures pass automated browser checks
   for finite non-silent RMS output, expected order/row progression, loops,
   envelopes, panning, IT resonant filtering, JS-vs-Wasm equivalence (within
   documented `:f32` tolerance), and clean rejection of unsupported sub-variants.
   Real modules in `.gitignore`d `test-modules/` play audibly when present.
5. **Pre-scan & seeking**: loading a module computes sequence-0 duration and
   per-order checkpoints (handling 0-duration modules without NaN); seeking
   while playing or stopped jumps to the requested timestamp with correct
   tempo/speed, resets voices/effect memory, cancels re-entrant seeks, and
   terminates cleanly even on pathological loops.
6. **Backend switching & honest CPU comparison**: toggling JS ↔ WASM stops
   playback cleanly and loads the other backend for the same module; live
   playback displays coarse batched `Date.now()` avg ms / % budget + callback
   slip underrun count, and the **"Benchmark JS vs WASM"** action runs an
   offline `performance.now()` comparison displaying avg/p95/max ms, % budget,
   overrun count, and speedup ratio.
7. **Beveled 2D UI via `on-demand-http` (deploy-ready)**: `/omkamra/xmp` loads
   cleanly through `omkamra.dev.on-demand-http` (builds `:omkamra.xmp` and
   `:omkamra.xmp.worklet`) with zero console errors, elevated/beveled 2D
   controls, no WebGL/3D rotation, no tracker pattern grid, and `goog-define`
   asset URLs ready for `zengoerc.github.io`.
8. **Repository hygiene**: `test-modules/` is gitignored; all modified/new
   Clojure(Script) files pass `clj-kondo` and `cljfmt`.
