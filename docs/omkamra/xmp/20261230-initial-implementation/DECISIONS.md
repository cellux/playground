# Decisions

This file records the design decisions that shape the implementation of
milestones in [`PLAN.md`](PLAN.md).

It is deliberately separate from [`PHASES.md`](PHASES.md) (ordered work) and
[`DIARY.md`](DIARY.md) (append-only progress log):

- A **phase** is finished and then never changes.
- A **decision** stays in force and is referenced by several phases until it is
  explicitly superseded.
- `DIARY.md` records *that* a decision was resolved, not the decision itself.

## Rules

- Decisions are never deleted.
- When a decision changes, mark the old one `superseded by Dn` and add a new
  decision entry.

## D1 — External data buffers are declared under `:process {:data …}`

`omkamra.dsp` Ext 1 (P1) adds a fourth host-supplied region kind beside `:input`,
`:output`, `:lanes`, and `:shared`: an **external typed data buffer**. It is
declared per process:

```clojure
{:process {:data [{:name :pattern :type :u8}
                  {:name :pcm     :type :i16 :access :read-write}]}}
```

Each entry is `{:name keyword, :type element-type, :access :read|:read-write}`
(`:access` defaults to `:read`). Element types are `:i8 :u8 :i16 :u16 :i32 :f32
:f64`. Length is supplied by the host at upload time and is **not** part of the
descriptor or of `:state`, so it survives `reset!`.

Rationale: data buffers are element-indexed and typed, unlike the frame-indexed
float `:buffers`; keeping them a separate declaration keeps the audio-buffer
machinery (channel strides, `:direction`, `memory.fill`) untouched.

## D2 — The language forms are `data-load`, `data-store`, `data-length`

They lower to the portable IR `:data-load`, `:data-store`, and `:data-length`.
`data-load` yields `:int` for integer storage and `:float` for float storage;
`data-store` requires the same; `data-length` yields `:int`. Writes require
`:access :read-write`; reads require any access. Access and type are checked
during lowering, where the declaration is known (as `state-load` is).

`(data-length :id)` is a two-element list whose head is a symbol and whose
argument is a keyword — the exact shape record field access uses — so it is
recognized **before** field access in `lower-value`.

## D3 — Bounds semantics: host-correct upload, body-visible length, interpreter checks

A code-generating target emits no per-access bounds check: the hot loop pays
nothing, and the host is responsible for uploading a region the definition's
indices fit. A definition that cannot assume that guards itself with
`data-length`. The **interpreter checks every access** and throws on an
out-of-range index, because it is the oracle and a silent out-of-range read is
the worst kind of green test. `:strict-safety?` additionally treats a
non-constant data index as a dynamic-index warning, like a dynamic state index.

## D4 — Ext 1 lands target by target; `:jvm` is deferred behind a capability

P1a serves `:interpreter` only. `targets/capability.cljc` declares
`{:interpreter {:data true} :jvm {:data false} :js {:data false} :wasm {:data
false}}`, so a definition that declares data is refused on a target that cannot
yet serve it (`:dsp/error :unsupported-capability`) rather than failing deep in a
backend. P1b flips `:js`, P1c flips `:wasm`; `:jvm` stays gated until a JVM host
is asked for (Ext 7 permits deferral only when gated cleanly).

## D5 — The interpreter's upload API is `dsp/set-data!`; the JS shape is `setBuffer`

`omkamra.dsp/set-data!` takes a process artifact or instance, a data id, and the
host's typed array (a primitive array on the JVM, a typed array in a browser).
It is instance-scoped, so two instances of one artifact play different modules,
and `reset!` never touches it. A target that cannot serve data refuses
`set-data!` rather than accepting it silently. The JavaScript kernel exposes the
same operation as `kernel.setBuffer(id, typedArray)`, which is the name the plan
uses; the Wasm runner copies the bytes into linear memory and writes the length.

## D6 — data buffers declare a static `:capacity` until Ext 6 *(superseded by D12)*

Ext 1's regions are **statically sized**: `:process {:data …}` entries declare
`:capacity` (element count), and the Wasm backend reserves a region of exactly
that many elements. The length a body reads with `data-length` is *not* the
descriptor capacity but the count the host actually uploaded, kept in a small
i32 length table the host writes on upload — so `data-length` agrees with the
interpreter's array length and with the JS kernel's array length, and the three
targets stay comparable.

Two consequences worth stating:

- A host uploads at most `:capacity` elements; the length table records what it
  uploaded, and the interpreter/JS see that same count. This is what makes a
  shared fixture pass unchanged on all three targets.
- The Wasm region sits **above** the static regions, starting at an 8-byte
  aligned `:data-base` exposed in the ABI's `:memory`, and is **never touched by
  `init`/`reset`'s `memory.fill`** — uploaded data survives a reset (`D1`).

**Superseded by D12 (Ext 6).** Ext 6 replaced the static bound with
`memory.grow`: `:capacity` is gone from `:data` entries, the host chooses each
buffer's size and offset at upload time, and every typed-array view is refreshed
when `memory.buffer` changes. The part of D6 that still holds is that the data
area sits **above** the static regions and is never touched by `init`/`reset`.

## D7 — Ext 2 splits the JS arena by physical class; Wasm aligns per slot

The JavaScript instance arena is **two arrays**: a `Float32Array` (f32) or
`Float64Array` (f64) for float slots, and an `Int32Array` for int and boolean
slots, each packed in logical order. A logical slot's physical index is its
position among slots of its class. The generated kernel object exposes both —
`state` (float) and `stateInt` (int) — and a host that reads a special slot or
restores a fused partition computes the physical location from the ABI's state
declarations (`kernels/js.cljs`). A typed arena stores a boolean as `0`/`1`, so a
boolean state load coerces back with `!!`.

A callee consequently takes **two** base parameters (`__dsp_base_f`,
`__dsp_base_i`), one per arena; a call site passes its partition's first float
and first int physical offsets. This replaces the single flat boxed-or-float
arena and the single base.

On Wasm, each state slot is aligned to its own element size (4 bytes for
`i32`/`:boolean`, the block width for `:float`) rather than the block width for
every slot, so an int in an f64 block is four bytes (Ext 2). A **partition
start** is aligned to the block width, which is what keeps a callee's layout the
enclosing layout translated by a constant (D47): an eight-aligned base makes
`base + align(x, a)` equal `align(base + x, a)` for the four- and eight-byte
alignments in play.

## D8 — Ext 5 exports telemetry as declared special slots, read by id

A process declares host-readable output slots with
`:process {:telemetry [{:name order :type :int} …]}`. `:type` is `:int` or
`:float` (default `:float`), and a name must be unique and must not collide with
a port or control, because each slot is bound in the body by name.

A declared slot is a **special**: it occupies one of the definition's leading
state slots, carries a fixed ABI bit, and is written with `set!` or
`store-special`. The builtin `:activity` keeps **bit 0**; declared slots take the
bits after it in declaration order, so a voice's finish signal never moves. The
ABI's `:special-slots` is keyed by the slot id and marks each declared entry
`:telemetry`; `:special-mask` sets every published bit.

`omkamra.dsp/read-exported` returns `{id value}` on the interpreter, JVM, JS, and
Wasm targets. The JS and Wasm readers resolve each slot's location from the
target's own layout rather than from `index * element-bytes`: on Wasm an int slot
in an f64 block is four bytes, not a whole block (Ext 2), so the layout's byte
offset is the only correct source.

Unlike a builtin special, a declared telemetry slot is added to the state whether
or not the body writes it — the declaration is the contract, and a host reads a
still-initial value rather than finding the slot absent.

## D9 — Ext 4 block mode runs the body once and gives it its own `frame`

`:process {:execution :block}` (default `:frame`) makes the body run **once** per
`process()` call. `frames` and `sample-rate` stay ordinary context bindings, and
the body gains an explicit, mutable int `frame` local initialised to 0. The target
emits no frame loop and no frame counter; the body advances `frame` (or its own
counter) itself. A `:frame` definition is unchanged — the target still wraps the
body in the frame loop and the body's buffer indices are relative to that loop's
frame.

Buffer indices written in a block body are **absolute**: there is no implicit
current frame to add, so `:frame-offset`/`:frame-plus` are not produced from source
indices. The ops that *are* inherently "at the current frame" — the implicit input
sample read, a frame-rate lane/shared read, and the implicit scalar/tuple output
store — resolve to the body's `frame` local instead of an implicit frame op. A body
that wants a per-frame pass therefore advances `frame` and uses it as the absolute
index (`(buffer-store :output 0 frame v)`), or keeps its own counter.

Block mode is served on `:interpreter`, `:js`, and `:wasm`. The JVM backend's
once-per-frame method is deferred: `:jvm` declares `:execution #{:frame}` in
`capability.cljc`, so a block-mode definition requested for `:jvm` is refused as
`:unsupported-capability` before lowering rather than emitting a frame loop.

## D10 — Ext 3a shares external data buffers with callees; state sharing is deferred

External data buffers (Ext 1) are **process-global**: the host uploads one region
and the ABI's data layout addresses it absolutely, exactly like the entry does.
There is therefore no per-call-site state involved, and a `dsp/defn` callee in the
unit may read/write the entry's declared regions by name with no ABI change.
`lower-definitions` threads the entry's `:data` descriptors into each callee's
`lower*` options, and `lower*` seeds its binding environment's `:data`.

A callee that uses a shared region stays an ordinary **call** on a `calls?` target
(it is not added to the inlined set), which is the point for a large engine: its
helpers need not be expanded into the entry up to `inlining-statement-limit`.

The other half of Ext 3 — a callee reading/writing process-level **state** — is
not yet implemented (`P5b`). It needs a reference mechanism (an explicit state
array parameter, or a process-scoped helper) because the per-call-site partition
convention (D19) gives a callee its own private state and rebases its indices; a
shared state reference must instead resolve to the entry's absolute indices and be
called with base 0, without being inlined and rebased. That is a larger ABI/IR
change and is planned separately.

## D11 — Ext 3b: a `^:process-scoped` callee addresses the entry's own state

Under D19 a callee gets a private per-call-site state partition and its state
indices are rebased into it. A callee marked `^:process-scoped` (or
`:process-scoped true`) inverts that: **its layout *is* the entry process's own
state**, so its state references resolve to the entry's absolute indices and its
call site passes base zero.

Mechanically, the entry passes its own state *slots* and *bindings* into callee
lowering (the same threading D10 uses for data). A process-scoped callee's IR
`:state` is a copy of the entry's state slots, which means every target lays it
out exactly as the entry does; the call site allocates no partition and sets
`:state-base` 0, so the target's `base + index` is the entry's slot. No target
needed a change — each already receives the base and the slots.

Constraints keep the convention unambiguous:

- a process-scoped callee has **no state, specials, or scratch of its own** (its
  indices would collide with the entry's at base zero), and returns a scalar (a
  record return would need out-slots in a partition it does not have);
- it may be called **only from the entry**, since at any other base zero names
  the *caller's* own slots;
- it is **never inlined**, because D19's inlining rebases state indices and would
  shift the absolute references.

It is served on the interpreter, JS, Wasm, and JVM (unlike Ext 1 data, which the
JVM declines).

## D12 — Ext 6: the Wasm data area is a static directory over host-grown buffers

A Wasm module cannot know how big a buffer a host will upload, and the module
addresses external data by byte offset. Ext 6 resolves that by splitting the data
area in two:

- a **static directory** at `:data-base` (8-aligned, above every other region),
  one eight-byte entry per declared region — a 32-bit byte offset then a 32-bit
  element length, both written by the host on upload. It is the only part of the
  data area the module's own layout reserves, so `:required-bytes` (and
  `initial-pages`) stop there;
- the **buffers themselves**, above the directory at host-chosen offsets, in
  memory the host grows with `memory.grow`.

`data-load`/`data-store` therefore load a buffer's base from the directory (one
`i32.load`) before adding the element index, and `data-length` reads the length
at `directory-offset + 4`. `:process {:data …}` entries no longer declare
`:capacity`: the element count is the host's to choose.

The host side (`hosts/browser.cljs`'s Wasm runner) keeps every uploaded array,
packs them above `:data-buffer-start` in declaration order (each aligned to its
element width), grows memory to fit, then re-copies *all* of them and rewrites
the directory — because a later, larger upload can move an earlier buffer.
Growth goes through `omkamra.dsp.kernels.wasm/grow-memory!`, which converts a
host refusal into a structured `{:kind :data-out-of-memory …}` error instead of
letting a later store walk past the end of memory.

Two invariants make the whole thing safe:

- **A growing module replaces `memory.buffer`**, detaching every view over the
  old one. The runner builds all its views through one `refresh-views!` and calls
  it again after each growth, so a stale view is never used. (The worklet
  adapter already re-viewed on `memory.buffer` change per block.)
- **The directory is outside the state region**, so `init`/`reset`'s
  `memory.fill` never clears it — an uploaded buffer survives a reset, which the
  gate checks directly.

The interpreter and JS targets are unchanged: they hold the host's array, so
their data length is already the uploaded length (Ext 1).

## D13 — the packed region layout (P7)

A parsed module becomes the external typed data regions an `omkamra.dsp`
process uploads (Ext 1). The layout is fixed here because the playback kernel
(compiled later) and the pre-scanner (JS) both read it, and a disagreement would
show up as wrong audio rather than as an error.

**Two namespaces, one boundary.** `omkamra.xmp.module` is the *normalized model*
— ordinary Clojure data, parser-independent: a module of header scalars, an
order table, patterns, instruments and samples. `omkamra.xmp.pack` is the only
namespace that knows offsets; it turns a module into named regions and also
reads them back (the accessors the scanner and the tests use). A parser produces
a model and never does offset arithmetic.

**Element types.** Every region but the PCM pool is `:i32`; the pool is `:i16`.
Integers address everything (a sample's frame offset, a track's offset, an
envelope's point offset), so the metadata is exact and signed. All PCM is
normalized to signed 16-bit on the way in (an 8-bit source is scaled by 256):
the kernel then has one sample path, not one per source width.

**Regions, by field order** (the vectors are the constants in `omkamra.xmp.pack`):

| region | type | layout |
|---|---|---|
| `header` | `i32` | `[format quirks flags initial-speed initial-bpm global-volume channels order-length end-order restart pattern-count track-count instrument-count sample-count pcm-frames version]` |
| `orders` | `i32` | one entry per order; a pattern number, or `0xfe` skip / `0xff` end |
| `patterns` | `i32` | per pattern: `[rows track-offset₁ … track-offset_channels]`; offsets index `tracks` |
| `tracks` | `i32` | 8 integers per event (`note ins vol fxt fxp f2t f2p flag`), `rows` events per track |
| `channels` | `i32` | per channel: `[pan volume flags reserved]` |
| `instruments` | `i32` | `[volume fadeout subinstrument-count subinstrument-offset keymap-offset keymap-length envelope-offset reserved×9]` |
| `keymaps` | `i32` | `[sample transpose]` per key, contiguous per instrument |
| `subinstruments` | `i32` | `[volume global-volume pan transpose finetune vibrato-waveform vibrato-depth vibrato-rate vibrato-sweep random-variation sample nna dct dca initial-filter-cutoff initial-filter-resonance]` |
| `envelopes` | `i32` | `[flags point-count scale sustain-start sustain-end loop-start loop-end points-offset]`; three contiguous per instrument (volume, pan, frequency), `points-offset` is `-1` when empty |
| `envelope-points` | `i32` | `[x y]` pairs, contiguous |
| `samples` | `i32` | `[pcm-offset length loop-start loop-end sustain-start sustain-end volume finetune relative-note c2spd pan flags reserved×4]`; `pcm-offset` is a *frame* index into `pcm`, pointing at the first real frame |
| `pcm` | `i16` | the sample frames, each bracketed by guard frames |

**Track sharing.** Identical tracks across patterns are stored once and a pattern
holds offsets (libxmp's `xxt`/`xxp` split); repeated patterns then cost the
pattern header and nothing more. This is why `header` carries `track-count`
beside `pattern-count`.

**Guard frames.** Each sample's frames are surrounded by `guard-frames` (= 4)
frames copied from its own first frame (before) and last frame (after), so a
resampler may read one frame before the start or after the end with no branch
and without hearing the next sample. libxmp reserves four *bytes* before a
sample and four (doubled for 16-bit) after; our pool is one element type, so the
same guarantee is stated as four frames each side. The pool never enters
`init`/`reset`, so a reset never clears uploaded PCM.

**Encoded keywords.** `:format` is an index into `omkamra.xmp.pack/format-ids`;
quirks, module flags, sample flags and envelope flags are bitmasks built from
the ordered keyword vectors in `omkamra.xmp.module` (`quirks`, `flags`,
`sample-flags`, `envelope-flags`) with `omkamra.xmp.module/bit-mask`. The quirk
order is libxmp's `QUIRK_*` bit order; bits `0..30` only, since the mask is a
signed 32-bit `:int`. `nna`/`dct`/`dca` keywords use libxmp's numeric codes.

**Two normalization rules make the model single-valued:** a track is always
exactly its pattern's `rows` events (padded with `no-event`), a pattern always
has exactly `channels` tracks, and a sample's `:length` is always its frame
count. A parser may leave any of those short; `omkamra.xmp.module` completes
them.

## D14 — the MOD-family parser's conventions (P8)

`omkamra.xmp.formats.mod` is the first parser. Its conventions become the family's,
so they are fixed here.

**Input and failure.** A parser takes one flat buffer of unsigned bytes (a
`byte-array` on the JVM, a `Uint8Array` in a browser) and returns a
`omkamra.xmp.module` map or throws — never a half-built module. The throw is an
`ex-info` carrying `:xmp/error` (`:unsupported-format`, `:truncated`,
`:corrupt-header`, `:corrupt-pattern`, `:corrupt-sample`) and `:xmp/format`.
`omkamra.xmp.bytes` is the only place that reaches into the buffer.

**Endianness is the format's, not the host's.** The MOD family keeps its 16-bit
sample-header fields (`words`, `loop-start`, `loop-size`) **big-endian**, the way
the Amiga wrote them (`libxmp`'s `readmem16b`); everything else in those files is
byte-sized. Little-endian formats (S3M, XM, IT) will read their own fields
little-endian. Getting this wrong does not fail loudly — it turns a 1700-word
sample into a 41990-word one and a real module into a "truncated" error.

**One event decode per tracker flavour.** An event is four bytes:
`period = (b0 & 0x0f) << 8 | b1`, `sample = (b0 & 0xf0) | (b2 >> 4)`,
`fxt = b2 & 0x0f`, `fxp = b3`. ProTracker drops effect `8x` (not a ProTracker
effect); Noisetracker accepts only `0–6` and `A–D`/`F`. Both then resolve
“effect with parameter 0 continues the last” (`libxmp_disable_continue_fx`) at
load time, so the engine sees one spelling.

**Notes are libxmp's.** `period->note(p) = round(12·log2(13696/p)) + 1`, and 0
for no note; note 1 is C-0. It is the only place a period becomes a note, so a
file's period and the engine's numbering cannot drift.

**PCM is signed 16-bit.** MOD, FLT and ST sample data is signed 8-bit (unlike
S3M's unsigned data), read up to the file's end and scaled by 256 into the pool's
one element type. A sample that runs past EOF is **truncated**, not an error
(libxmp does the same; the last sample of a real module is often short), and its
loop shrinks with it — a loop that no longer encloses anything is dropped.
Missing **pattern** data is still `:truncated`: that is structural damage.

**An order table becomes the played sequence.** The model's `:orders` is the
prefix the player walks, with `0xfe`/`0xff` markers kept where a format has them
(S3M/IT). A MOD/ST table has no marker, so only the first `song-length` bytes are
kept. An `FLT8` table counts 4-channel *blocks*, so each entry is halved before it
is kept (`libxmp` rewrites the table the same way).

**`FLT8` is paired, not wide.** A real 8-channel pattern is two 4-channel,
64-row, row-major blocks — the first four channels, then the second four — and a
pattern is `2 × 1024` bytes. This is the one place a MOD-family pattern is not
`64 × channels × 4` bytes.

**Soundtracker has no magic, so its numbers must add up.** Recognition is the
heuristic header (`st_test`): a 600-byte header of 15 sample headers whose
volume, finetune, size and loop bounds are in range, an order table of values
below `0x80`, a song length of 1–128, and a file at least as long as the declared
patterns and samples. The pattern contents are then checked too — every event's
sample number must be 1–15 and its period one Soundtracker writes — with
`st_test`'s small error budget, so a corrupt or unrelated file is refused rather
than mis-parsed as music. Soundtracker sample data skips the bytes before the
loop and keeps only the looped part.

**Deliberately out of scope:** the Soundtracker subtype and its effect
conversions, and Startrekker's AM-synth extras (a companion file the player has
no concept of).

## D15 — the S3M parser's decisions (P9), and the model fields it forced

`omkamra.xmp.formats.s3m` follows `libxmp`'s `s3m_load.c` closely. What follows is
where it had to *decide* something, and what P9 added to the model and the packer
to avoid deciding silently.

### The layout, in file order

A 96-byte header, then **the order list** (`ordnum` bytes), then one paragraph
pointer per instrument, then one per pattern, then a 32-byte default-pan table
when the header's `dp` byte is `0xfc`, then patterns, instrument headers and
sample data wherever their paragraphs point. The order list before the pointer
tables is the part that is easy to get wrong; reading the pointers first produces
plausible-looking garbage.

A pattern is a length word and a byte stream: `0` ends a row, anything else is a
flag whose low five bits name a channel and whose bits 5/6/7 say that a
note-and-instrument, a volume and an effect follow. The byte budget is
**counted honestly** — every byte, the flag bytes included, is one of it — so a
pattern cannot read past its declared length into the next region. `libxmp`
under-counts that budget and relies on the 64-row cap instead; honest counting
gives the same result for every real file (all six test modules end their
patterns with all 64 rows and budget to spare) and is safer for a damaged one.

### Channels are dropped, not silenced — a deliberate deviation

`libxmp` keeps every channel up to the last enabled one, centres the ones routed
to AdLib FM (`(setting & 0x1f) >= 0x10`) and disabled ones (`0xff`), and will
still play events written there. This player drops them instead and renumbers the
survivors, because in this model a channel *is* a voice: neither kind can sound,
so keeping one only spends a voice. The renumbering is a lookup, so an event on a
dropped channel is dropped rather than landing on a kept one. No real S3M in
`test-modules/` has such a channel; the behaviour is covered by a synthetic test.

### Samples

`ffi` 1 means the data is signed and `ffi` 2 unsigned (`SAMPLE_FLAG_UNS`); all
six real test modules are `ffi` 2 and their raw bytes really do cluster around
128, so the conversion is not a guess. 16-bit data is little-endian. A loop that
no longer encloses anything is dropped and one reaching past the frames that fit
is clamped, as `libxmp` does. A sample with no frames gets **no subinstrument**,
which is how `libxmp` spells a sample that cannot sound.

Two things are **refused** rather than misread, because this player cannot serve
them: ADPCM samples (`pack == 4`) and stereo samples. A `pack` that is neither 0
nor 4 is read as uncompressed, which is what `libxmp` does.

An **AdLib FM instrument** (`type >= 2`) keeps its name, volume and tuning (an
FM patch plays an octave up, so its transpose gains 12) but has no PCM. This is
a stated non-goal in the plan ("no AdLib/OPL channels"), and it is exactly what
`libxmp`'s non-core build leaves behind, so the instrument is present and silent
rather than absent.

### Effects

S3M numbers effects `1`–`Z` by letter, and `s3m_load.c`'s `fx` table plus
`xlat_fx` turn them into `libxmp`'s `FX_*` codes. The translation is a table and a
small function, tested case by case, including the three places it is not a plain
mapping: `Txx` below `0x20` is dropped, `SCx`/`SDx`/`SEx` keep the sub-effect
nibble whole (the S3M sub-effect number *is* the `EX_*` code), and `Xxx` doubles
its value (so the S3M range `0x00`–`0x80` covers `0x00`–`0xff`) with `XA4` meaning
surround rather than a position.

### The volume column

The file stores one less than the volume means, in a byte: a stored `0` is a
volume of `1` and a stored `255` wraps to `0`, which is how an S3M says "no
volume column". Both are reproduced.

### What P9 added to the model and the packer

Three facts a parser knows and the engine cannot derive, so the model carries
them instead of the engine guessing from `:format`:

* **`:tracker-version`** (int) — the raw tracker/version word.
* **`:master-volume`** (int) — the file's requested mix volume on a 0–127 scale
  whose base is 48 (the engine scales by `mvol / 48`; 48 is unity, which is what
  a format that has no mix volume effectively says). `libxmp`'s per-format
  `mvolbase` is 48 wherever it is set at all, so one base serves every format.
* **`:amiga-mod-range`** (a `module/flags` bit) — clamp an Amiga period to the
  MOD note range (`PERIOD_MODRNG`). `libxmp` sets it for MOD and Soundtracker
  (and for an S3M whose header asks, `S3M_AMIGA_RANGE`) but leaves Startrekker
  `FLT`/`EXO` without it, so it belongs to the file and not to the format name.

`pack/header-version` is now **2**; the header region grew these two scalars.

### Deliberately deferred, and why

`flow_mode` — the bitmask of pattern-flow behaviours (`s3m_load.c` picks
`FLOW_MODE_ST3_321`, `_ST3_301`, `MPT_116`, `ORPHEUS` or `IT_210` from the same
version tests that name the tracker) — is **not** in the model yet. It selects
engine behaviour, so it belongs with the engine (P13/P16) rather than being
guessed at in a parser; `:tracker-version` is carried precisely so that phase can
derive it without re-reading the file. The tracker *name* and the `:st3-bugs`
quirk it implies are computed now, because those are quirks the effect code uses.

**Amended in P12.** That reasoning is wrong, and P12 is where it was found out:
`flow_mode` *is* a file fact, and it had to be recorded here rather than derived
by the engine. It is not merely engine behaviour because it is the pattern-loop,
jump and break *semantics* — `libxmp`'s `flow.c` reads exactly these bits, and
the scanner calls those same handlers, so "where does an `E6x` loop return to"
is a question the scanner asks before the engine ever runs. See D20.

Also out of scope, as in P8: the Soundtracker subtype's effect conversions and
Startrekker's AM-synth companion data.

## D16 — the model stores each fact the engine reads exactly once (P10)

P7's model and pack layout had grown fields with no counterpart in `libxmp`'s
`xmp_module` — a *sample* carrying volume, pan, finetune, relative note and a
sustain range, and an *envelope* carrying two sustain points. P8 and P9 filled
them, because a MOD's or S3M's sample header is the only place those formats keep
such things, and then copied the same values onto the subinstrument, because that
is where the engine will read them.

That is a model with two answers to one question, and the second format that
keeps tuning on a real instrument (XM) makes the cost concrete: `sub->xpo`/`fin`
*is* the c2spd of an S3M sample, so an engine that read both the sample's
`c2spd` and the subinstrument's transpose would apply the same tuning twice.

So the model is now arranged the way `libxmp` arranges it, and the pack follows:

* a **sample** holds what the engine reads from a *sample* — its frames, its
  `:loop-start`/`:loop-end`, its `:sustain-start`/`:sustain-end` (libxmp's
  `xtra.sus`/`sue`), its `:c2spd` base rate (`xtra.c5spd`), its `:flags` and its
  `:data`. It has **no** `:volume`, `:pan`, `:finetune` or `:relative-note`.
* a **subinstrument** holds volume, pan, transpose (`xpo`) and finetune (`fin`),
  which is exactly `struct xmp_subinstrument`.
* an **envelope** holds one `:sustain` point, plus `:loop-start`/`:loop-end` and
  `:scale` — exactly `struct xmp_envelope`'s `sus`, `lps`, `lpe`, `scl`.

`module/instruments-for-samples` now takes the sample vector *and* one
subinstrument map per sample, because a format with no instrument layer has to
hand its sample header's parameters to the instrument explicitly. `pack`'s sample
region shrank from 16 fields to 8 and its envelope region from 8 to 7;
`pack/header-version` is **3**.

**Amended in P11.** An envelope needs *two* sustain bounds, not one: `libxmp`'s
`struct xmp_envelope` has both `sus` and `sue`, and while XM only ever sets the
first, Impulse Tracker's `slb`/`sle` are the *ends of a sustain loop*, so a model
with one point cannot hold an IT envelope. The envelope now carries `:sustain`
and `:sustain-end` exactly as it carries `:loop-start`/`:loop-end`, `pack`'s
envelope region is 8 fields, and `pack/header-version` is **4** (which is also
where the module gained `:global-volume-base`; see D18/D19).

## D17 — the XM parser's decisions (P10)

`omkamra.xmp.formats.xm` follows `libxmp`'s `xm_load.c`. What follows is where it
had to decide something.

### The header is measured from its own size field

An XM's header size field counts from the field itself, so the file's data begins
at `headersz + 60` — not at a fixed offset, and not at `80 + headersz`. The order
list is the `headersz - 20` bytes straight after the 80-byte fixed header, and the
model's order table is the first `songlen` of them, zero-padded when the header
promises more than it holds.

The ID text is `"Extended Module: "` *with* its trailing space, and it is
compared as text plus that byte rather than through `bytes/string-at`, which
trims — an XM's name fields want trimming and its ID does not.

Version 1.02/1.03 is refused (`:xm-version-102`): it stores the instruments before
the patterns and every sample's data after them, and this player reads one
layout. Reading the other would produce silence or noise, not an error.

### `libxmp` appends an empty pattern, and that is audible

`load_patterns` allocates one pattern more than the file has. It is never reached
through an in-range order, but it changes the *count*: an order naming one past
the last real pattern is skipped as out of range when the count equals the file's,
and **played as silence** when the count is one higher. The parser appends it, so
the model's `:patterns` is one longer than the file's, which is `libxmp`'s
behaviour and not a miscount.

### Effects are FT2's before they are the engine's

The translation is a table of dropped effect numbers plus three corrections, all
in `xm_load.c`: `E5x` finetune is stored biased by 8 (and `E4x`/`E7x` are off by
one), ModPlug's `X90`/`X91`/`X9E`/`X9F` become surround and reverse, and an effect
number FT2 does not have is zeroed — **the parameter is left standing**, which is
what `xm_load.c` does and means such an event becomes effect 0 (arpeggio) with its
original parameter.

### The volume column is a volume or a *second* effect

An XM event has room for two effects. A volume column byte of `0x10`–`0x50` is a
plain volume (stored one higher than it means) and goes to `:vol`; anything else in
the high nibble `0x6`–`0xf` is the event's `:f2t`/`:f2p`. The two never both
happen.

### Samples: delta-encoded, and the length is in bytes

A sample's header `length` is in *bytes*; a 16-bit sample's frame count is half of
it, and the next sample's data begins a whole declared length along either way
(which is how `libxmp` steps over a 16-bit sample of odd byte length). The data is
**delta-encoded** — each frame is the difference from the one before it, summed in
the *source* width (`uint8`/`uint16` wrap) and then read as signed — so
`omkamra.xmp.formats.pcm` gained `delta-8` and `delta-16-bit`, which integrate while
they decode. A loop is clamped to the frames that fit and dropped when it no longer
encloses anything.

Refused rather than mis-read, each with its own `:feature`: ADPCM4 samples
(`reserved == 0xad`), stereo samples, and an Ogg-Vorbis sample (an OXM), which is
recognised by an `OggS` magic four bytes into the sample's data.

### The instrument layer

An instrument with no samples is a header and nothing else. One whose header is
shorter than a full instrument — the sample-only form a depacker writes — keeps
its samples but has no keymap, envelopes or vibrato, which is exactly the zeroes
`libxmp` substitutes. A file that ends before it has declared all its instruments
keeps the ones it has and leaves the rest empty, which is what `libxmp` does when a
converter always claims 31 instruments.

The keymap is `libxmp`'s: 121 entries, keys 12 to 107 filled from the instrument's
96-entry sample map, everything else naming subinstrument 0, and an entry whose
sample is not one the instrument has written as **`0xff`** — which the engine must
read as "nothing plays for this key", not as sample 255.

An envelope whose point count is zero, or more than `libxmp` will read, is off —
points and all, because the ON flag is the only thing that says the points mean
anything. FT2's fadeout is stored halved and doubled back, and its vibrato depth
is scaled by four.

`sub->pan`, `sub->vol`, `sub->xpo` and `sub->fin` all come from the sample header,
which is why D16 moved them onto the subinstrument. The sample's `:c2spd` is left
at the base rate, as `libxmp` leaves `xtra.c5spd` at `c4rate`.

### Deliberately deferred

The extension chunks ModPlug appends to the end of a file — `xm_load.c`'s second
pass, which names a tracker “ModPlug Tracker 1.16” and selects `FLOW_MODE_MPT_116`
— are not read. They select engine behaviour, so they belong with the engine
(P13/P16), as with S3M's `flow_mode`; and the mix volume they set is the base,
unity, which is the model's default anyway.

**Amended in P12.** The flow mode half of that is wrong (see D20): the chunks are
still not read, but the mode they select is a file fact. A `ModPlug Tracker 1.16`
XM is now the one file whose flow mode this parser cannot yet state — every other
XM writer's is decided from the name in the header.

## D18 — a stereo sample is interleaved values, and every index into it is a frame (P11)

P7's model had a `:stereo` sample flag and a docstring that said the player
refuses one; P9 and P10 made S3M and XM refuse them, P11 made IT refuse them, and
the reason given was the project's standing rule that a parser must not silently
mis-read. That rule is right, but it was answering the wrong question: taking one
channel of a stereo sample *is* invention, while reading both is not. What made
the refusal look attractive was scope, not the format — and the cost was hidden
until there were real modules to measure. Two of the eight Impulse Trackers
fetched for the smoke check (`bookworm.it`, `beyond the network.it`) name a
stereo sample in *every* instrument and did not load at all.

So the player serves them, with the shape `libxmp` already has:

* **a sample's `:data` holds `channels` values per frame**, interleaved left then
  right, and `:channels` is two exactly when the `:stereo` flag is set;
* **every index into a sample is a frame** — `:length`, `:loop-start`/`:loop-end`,
  `:sustain-start`/`:sustain-end` — because that is the unit the files state them
  in and the unit `libxmp`'s `xmp_sample.len`/`lps`/`lpe` are in;
* `module/channels` is the only place the flag is read, so a count and a flag
  cannot disagree.

Two consequences, both deliberate:

* **the pool counts values while a sample header counts frames.** `pack`'s PCM
  plan sizes and fills each sample by its data's length, not by its `:length`,
  and a kernel reading a stereo sample multiplies a frame index by two —
  `libxmp`'s `ld->start <<= 1`. Putting the doubling in the kernel rather than
  the packer is what keeps the units honest: `:length` in the sample region still
  means what the model says it means.
* **the packer needs no stride and the model needs no second field.** A kernel
  reads `channels` values from `(* frame channels)` onward, which is the same
  thing the mixer does with `FLAG_STEREO`.

The layout is the same in all three formats that have stereo samples: a whole
left channel followed by a whole right one. What differs is what a channel is:

* **IT**: two channels of `length` frames. Uncompressed, they are contiguous
  PCM; *compressed, each channel is its own IT214/IT215 block stream*, one after
  the other, so the decompressor now reports where a stream ended.
* **XM**: two channels of the same byte length, **each delta-encoded on its own**
  — `convert_delta` runs its accumulator per channel — so each is integrated
  separately and then woven.
* **S3M**: two channels of `length` frames, signed or unsigned by `ffi`.

`omkamra.xmp.formats.pcm` gained `interleave-channels` (two mono buffers woven,
a short one contributing silence, as `libxmp`'s `convert_stereo_interleaved`
does) and `stereo` (read one channel, then the second where the *declared* length
of the first ends, so a truncated file still has its channels where its header
says). Nothing else moved: the mono readers, `from-8-bit`/`from-16-bit`, the
delta decoders and the model's sample schema are unchanged.

### The refusal error shape is now one shape

The three parsers disagreed: S3M and XM refused with
`{:xmp/error :unsupported-feature :feature :stereo-sample}` and the new IT parser
with `{:xmp/error :stereo-sample}`. That is not cosmetic — the real-modules smoke
check keys off the error, so an XM or S3M refusal would have been reported as one
"this player does not document". Every unsupported feature is now
`{:xmp/error :unsupported-feature :feature …}` with the feature named
(`:adpcm-sample`, `:vorbis-sample`, `:xm-version-102`, `:it-version-1xx`), and
the smoke check asserts the *feature* rather than the error.

## D19 — the Impulse Tracker parser's decisions (P11)

`omkamra.xmp.formats.it` follows `libxmp`'s `it_load.c`, and its compressed
sample code is `itsex.c`. What follows is where they had to decide something.

### Layout and pointers

A 192-byte header, the order list, then three little-endian 32-bit pointer
tables: instruments, samples, patterns. The pointers are **absolute file
offsets**, so nothing else about the order matters — which is why the loader
needs no seeking and why the *only* order-dependent fact is ModPlug's early habit
of writing patterns before samples, which is one of the things that dates a file.
The order table's position, though, does depend on the declared order count, so
the tables start at `192 + ordnum` and a file that declares more orders than it
has is `:truncated` rather than read from the wrong place.

A pattern's header is eight bytes and its length field counts the *events only*.
That is checkable rather than assumed: in real modules the next pattern begins
exactly `8 + len` bytes along, so a pattern's region is contiguous and reading
`len` bytes after the header is what `libxmp` does and is also exact.

### Packed events are a state machine, and one branch does not advance

An event's byte names a channel and a row; a second byte is a mask whose **low**
nibble says which fields are in the file and whose **high** nibble says which are
recalled from that channel's last event. A field named by neither is zero:
`libxmp` starts every event zeroed and keeps `lastevent` as a separate record, so
"absent" is not "unchanged".

The one thing a port gets wrong by default: the C's width-change escape does
`goto next`, and `next:` sits *after* the `pos++`, so a step that only changes
the field width consumes **no output slot**. Advancing the destination every step
shifts every later sample by one — which is exactly what the first working
version did.

### The C reference is what made `itsex.c` trustworthy

IT214/IT215 is a bit-level delta code with adaptive field widths whose only
specification is the trackers' own source. So the port was verified against
`libxmp` itself: a standalone transcription of `itsex.c` reading from memory,
compared frame for frame on **all 51 compressed samples** in the real modules
(8- and 16-bit, IT214) and on **80 differential fuzz runs** over
{8,16}-bit × {IT214,IT215} of random block streams. Every one matched. It found
two real bugs (signed host bytes corrupting each 32-bit word; the advancing
`goto next` above) that the tests alone would have taken much longer to localise.
A 32-frame golden vector from that reference is now in `it_test.clj`, so the port
keeps a hermetic regression test; regenerating it needs the C shim, which is not
in the repository (see the DIARY for the recipe).

### Effects

The IT effect byte becomes `libxmp`'s `FX_*` code through `it_load.c`'s table,
and `Sxx` is not one effect but sixteen: its sub-effect nibble is rewritten into
the `EX_*` encoding the player already uses, a plain `S00` recalls the channel's
last extended parameter, and a sub-effect with no code is dropped whole. Two
transcriptions are easy to get backwards: `Vxx` past `0x80` is dropped, and
`Ixx` is *incremented* only in **old**-effects mode (`if (!new_fx …)`).

The volume column is a volume or a second effect, never both: a byte up to `0x40`
is a volume stored one higher than it means, and the column's other ranges become
`f2t`/`f2p`. On recall the *raw* byte is re-translated, which is why the channel's
record keeps the byte and not the value it decoded to.

### Instruments

The key table is 120 pairs, and its map is 121 entries: the last is not in the
file and keeps the zero `libxmp` leaves there. A key's second byte is the sample
*plus one*, so zero means "this key plays nothing" and becomes `0xff`; its first
byte is a note stored as a difference from the key, in a signed byte, so the
difference wraps.

The three envelopes are volume, pan and pitch-*or*-filter, and each is scaled on
the way in: pan values are shifted by 32 to centre them, a pitch envelope's values
are hundredths of a semitone so they are multiplied by 50, and a filter
envelope's are `(y + 32) * 4` and the envelope is marked `:filter`. A sustain loop
is both `:sustain` and `:sustain-loop`, and an envelope that is on but names no
points is given one at the origin. Nothing is a guess here — the order of those
adjustments changes the result, so they are in `libxmp`'s order.

ModPlug's header claims are corrected (`cmwt 0x0200` with `cwt 0x0217` is a 1.16
file, and its instrument layout is the modern one), that correction is what
`:tracker-version` and `:type` report, and the file's master volume is scaled down
by its channel count when it is one of those. `flow-mode` is decided here too —
the version ladder, and ModPlug's own modes through the same fingerprints (D20).
The earlier note in this entry said it was playback and belonged with the engine;
that was wrong, and P12 corrected it.

### Samples and what is refused

Three encodings: uncompressed, IT214 and IT215, chosen by the `convert` byte
rather than by any version — bit 2 is the IT215 flag, bit 0 is signedness. A
loop is tested against the range the *header declares*, not the range that fits,
because dropping a wrong loop differs from clamping it; a loop or sustain range
that no longer encloses anything is dropped.

A sample-only file is read **whatever version it claims**, because with no
instrument layer there is nothing for a version to differ about: refusing was
scoped to the *old instrument layout*, which puts the same fields in different
places and is not implemented. That is the only version check, and it is
`:unsupported-feature :it-version-1xx`. ModPlug's ADPCM4 is refused for the same
reason as S3M's and XM's.

Two things are deliberately *not* read: the song message (display metadata, not
playback data) and the MIDI macro table. The macros are a real if narrow gap —
`Zxx` and `SFx` translate to `FX_MACRO`/`FX_MACRO_SET` codes whose effect the
engine cannot yet apply — and they belong with the engine, so they are recorded
in the HANDOFF rather than half-implemented here.

## D20 — flow mode and event type are file facts, and the loader decides them (P12 step 0)

P9, P10 and P11 each recorded the same judgement: that `flow_mode` "selects
engine behaviour, so it belongs with the engine", to be derived in P13/P16 from
the `:tracker-version` the parsers were careful to keep. D15, D17 and D19 all say
it. Reading the reference to plan P12 showed it to be wrong twice over.

**It is not only engine behaviour.** In `libxmp`, flow mode *is* the semantics of
pattern loops, jumps and breaks: `flow.c`'s `libxmp_process_pattern_loop`,
`_jump` and `_break` branch on exactly these bits — `FLOW_LOOP_GLOBAL_TARGET` and
`_COUNT` make S3M's loops global where MOD's are per-channel, `_END_ADVANCES`
decides where a finished loop leaves its target, `_UNSET_BREAK`/`_DELAY_BREAK`
decide whether a break on the same row survives a loop jump, and
`FLOW_JUMP_NO_ROW_SET` decides whether a jump resets the break row. P12's scanner
*calls those handlers*, because a duration is the sum of where the loops went.

**And it is not derivable from the version alone.** `s3m_load.c` picks two
different modes from one version field — an S3M claiming 3.20 or later is 3.21's
mode, and one claiming less than 3.03 is 3.01's — and the test that decides is a
fingerprint spread across the whole header, not the version. Impulse Tracker's
ladder turns on `cwt`, but only inside its `0x01`/`0x02` tracker-major branch:
unmo3, Schism, OpenMPT and BeRoTracker files keep 2.10's loops whatever version
they report. A reader of `:tracker-version` alone would get *some* of this right
by luck and none of it by construction. These are loader decisions, and the
loader is the parser.

### The shape

`module/flow-modes` is a keyword per bit, like `quirks`, with the presets our four
formats select named as `libxmp` names them — `flow-generic`, `flow-st3-301`,
`flow-st3-321`, `flow-it-100`, `flow-it-104`, `flow-it-200`, `flow-it-210`,
`flow-mpt-116`, `flow-orpheus`. Upstream's other modes (Liquid, Octalyser, DTM,
ST2) are for trackers this player does not read. `:flow-mode` is a *set* of those
keywords, `flow-mode-mask` packs it into the header, and `module/unbit-mask` is
the inverse a packed-region consumer needs — masks are what the scanner and the
engine actually read.

`module/event-types` is `[:mod :ft2 :st3 :it :med]`, and the module carries
`:read-event-type`. The scanner asks it one question (`scan.c`'s S3M rule for
`EEx`), but it is the same kind of fact and belongs in the same place; MOD's
variants genuinely differ, with anything wider than four channels read
FastTracker's way.

`pack/header-version` is **5**; the header gained `:flow-mode` and
`:read-event-type` beside `:quirks`. A test checks each preset's mask against the
number `common.h`'s macro evaluates to, because a keyword in the wrong bit would
give the scanner a plausible duration for the wrong loop rather than an error —
and it caught one, an off-by-one in the unused-bit run that put every jump bit a
position low.

### Reversal, not deletion

The four places that recorded the old judgement are amended in place rather than
rewritten, and the DIARY keeps its original entries: a decision record that
silently changes its mind is worth nothing. What the reversal cost is that the
parsers now own a fact P9–P11 believed they did not.

### The one loader fact still missing: MOD's timing detection

`mod_load.c` sets `needs_timing_detection = 1` for a plain ProTracker `M.K.` or
`M!K!`, then scans every pattern's effects to decide `QUIRK_NOBPM` and
`compare_vblank` — the CIA-versus-VBlank timing heuristic, whose *effect* is that
`libxmp_scan_sequences` scans twice for a module of eight minutes or longer and
keeps the shorter time. This is deliberately still not implemented, because it is
the one place where the effect is bounded and knowable:

* `QUIRK_NOBPM` is read in exactly one place, the `FX_SPEED` handler, so its
  heuristic branch — which fires only when a file's *only* high `Fxx` sit in its
  last two orders — can change a scan only for such a file;
* `compare_vblank` runs a second scan only for a module of 480000 ms or more.

So neither can move a checkpoint for a module shorter than eight minutes that uses
a tempo anywhere but its tail. Both are recorded in the HANDOFF, and both belong
in `mod.cljc` when they are done, because that is where the loader decides them.

## D21 — the flow semantics exist twice, and the second one is the kernel's (P12 step 1)

`omkamra.xmp.flow` is a transcription of `libxmp/src/flow.c`: the pattern loop,
jump and break state machine, with the four handlers the scanner calls and the
two resets a pattern change and a row end perform.

It is **not** shared with the player, and cannot be. The scanner is `.cljc` and
runs on the page — that is the point of it, since a module's duration and seek
checkpoints have to be known in the browser before anything plays. The engine is
a compiled `omkamra.dsp` kernel in JS and Wasm, and the plan puts the *sequencer*
in it. So P13 will transcribe the same 140 lines a second time, in the IR, and
the two copies have to agree about where a file's loops go. If they do not, a
seek lands somewhere the engine will never be, which is a class of bug that shows
up as "the seek bar is a little off" and is very hard to trace back.

Two things make that acceptable rather than sloppy:

* both are transcriptions of the *same* code, and that code is small;
* this copy is checked against the original. `flow.c` compiles and runs on its
  own — its only dependencies are three fields of `context_data` and a
  `flow_control` — so a driver can call the real handlers and print the real
  state, and `flow_test.clj` embeds the result as a golden script. That is how
  the first version of this port was caught clearing a pending jump on a loop
  jump with nothing pending, which no reading of the code had caught. The recipe
  and the seeds are in the DIARY.

**P13 should make the second copy a decision rather than a default.** The kernel
genuinely could avoid the duplication: the traversal is a deterministic function
of the module, so the scanner could pack, per order and row, where execution goes
next, and the kernel would follow that instead of re-deriving it. That is a real
option and it trades a runtime branch for a packed table. What D21 records is
that *not* choosing it means two transcriptions of `flow.c` that have to be kept
in step — so whichever P13 does, it should be because it was decided.

**Decided in P12: the second option.** See D22. `omkamra.xmp.scan` records the
walk as a program of `[order row next]` steps and the kernel follows it, so there
is one implementation of the flow semantics and it is `omkamra.xmp.flow`.

## D22 — the flow semantics live once, and the scanner hands the player a program (P12)

D21 recorded that the flow semantics would otherwise exist twice — once in
`omkamra.xmp.flow` for the scanner, once in the kernel's IR for the player — and
that P13 should choose between transcribing `flow.c` again and having the kernel
follow a schedule the scanner packs. **The choice is the second one.** There is
one implementation of the flow semantics, and the player does not get a copy.

So `omkamra.xmp.scan` walks the module exactly as a player would, through
`omkamra.xmp.flow`, and records what it did as a *program*: a list of
`[order row next]` steps (`step-fields`), where `next` is the index of the step to
play after this one. A kernel's whole sequencer is `step = program[step]` — four
integers of work per row, and no branching on a module's contents, which is
exactly the property a compiled kernel needs and the reason this design is worth
its cost.

Two things about the program are worth stating precisely, because they are what
make it *equivalent* to a player rather than an approximation of one:

* **A row visited twice is two steps.** Where a row goes next depends on how it
  was reached — a pattern loop's second pass is not its first — so the walk
  records visits, not positions.
* **The walk is closed into a cycle where the module closes it.** The scan stops
  where `libxmp` stops *scanning* (on a row already visited outside a loop, or on
  an end marker), and the last step points at the step the module returns to. So
  a player following the program loops forever, as `libxmp`'s player does,
  without re-reading an effect to decide it.

### The scan answers to the reference, and was checked against it

Everything else here was verified against `libxmp` by reading it. The scan is the
biggest piece of arithmetic in the project, so it was verified against `libxmp`
by *running* it: `cmake` a build of the checkout, and a small C program loads each
module, reports `seq_data[0].duration`, and then plays it recording every
(position, row) it visits. On the 24 modules in the gitignored `test-modules/`,
this scanner now agrees with `libxmp` on **every duration, exactly**, and produces
**exactly the walk the player takes** — 4032 steps for one module, 17958 for
another, identical in every position.

That comparison found two real defects, and both were in code that already had
passing tests:

* **in the scanner**: all three tempo handlers folded the rows counted so far into
  frames *after* converting them to time, so the rows since the last tempo change
  were dropped — every module with a tempo change mid-file came out short (the
  worst by two minutes);
* **in the Impulse Tracker parser** (P11, and not the scanner's fault at all): its
  pattern reader collected each channel's events into a list instead of a row, so
  a channel with nothing to say on a row had its next event pulled up into it.
  Every IT module's events were on the wrong rows. 142 tests did not notice,
  because a fixture that puts an event on every row cannot tell the two apart.

It also gave the scanner's tests a reference to bake in: the durations and step
programs in `scan_test.clj` are `libxmp`'s, from fixtures written to files and
handed to the same program.

### What the program does not carry

`:program` is control flow. A row's *length* is not in it, because a player
processing a row's effects already computes that — speed, tempo and their slides
are effects like any other, and the player has to apply them anyway.
`scan/duration-frames` is the one piece of arithmetic the scan cannot do, because
a module has no sample rate.

And a guard: `scan.c` stops a walk that a broken module would otherwise send round
for ever (a pattern looping within itself, a row visited 256 times). `libxmp`'s
*player* does not stop — it keeps going, and the module plays wrong but it plays.
Our program therefore ends where the scan gave up, and `:stopped` says which guard
it was, so the UI can say "this module does not scan cleanly" rather than a
listener hearing it stop. That is the one place the program is not the player, it
is documented rather than hidden, and D21's worry was about exactly this kind of
divergence.
