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

## D23 — the pitch base is a loader fact, and the program is a region (P13)

The kernel's inputs are now complete, and two of them are decisions rather than
transcriptions.

**`:c4-rate` is a loader fact (D20's kind).** A period becomes a frequency
through the rate a C-4 period plays at, and that rate follows the *tracker*, not
the format: `load_helpers.c` gives every module `C4_PAL_RATE` (8287 Hz) and
`mod_load.c` overrides it to `C4_NTSC_RATE` (8363) for what came from the PC.
The engine cannot derive it — the same note and period differ in pitch by 0.9% —
so the loader states it, exactly as it states the flow mode. `:c4-rate` joins
`:flow-mode` and `:read-event-type` on the model, and the packed header.

Period *representation* needed nothing new: `:linear-frequency` (linear or Amiga)
and `:amiga-mod-range` (a clamped MOD range) are already module flags, and
running `libxmp` confirms they are exactly what its `period_type` says — AMIGA,
MODRNG and LINEAR for all 24 real modules in `test-modules/`.

**A Startrekker module is not `mod_load.c`'s to read.** Adding the rate exposed a
wrong *existing* fact: P9 made `read-event-type` "FT2 for a module wider than
four channels", which is `mod_load.c`'s rule, but `FLT4`/`FLT8` go through
`flt_load.c`, which chooses no reading at all. So an eight-channel `FLT8` was
recorded as FT2 and is now Amiga, which matches `libxmp` (`flt8-gidion.mod`:
`read_event 0 c4rate 8287`) and matches what our own parser was already *doing*
with the events — only the recorded fact was wrong.

**The program is a region, and its layout lives in `pack`.** D22's program is
what the kernel follows; `pack/program-fields` defines the layout, `with-program`
adds a scanner's program to a packed module, and `scan/step-fields` is now that
same list rather than a second copy. The split follows the dependency: `scan`
reads a packed module, so `pack` must not know about scanning — but the *layout*
of a region belongs with every other region, and a program is only a region with
three fields.

## D24 — the kernel: one block-mode process, one arena, one clock (P13a)

The player is **one `omkamra.dsp` process**, declared in `omkamra.xmp.kernel`,
whose state is a `player` record and a `voices` record array (64 voices, sized
for `XMP_MAX_CHANNELS` because a process's state is compile-time). Everything it
reads arrives through `:data` regions — the packed module and the scanner's
program — and everything it says leaves through `:output` and six telemetry
slots that speak the outside world's language: `:order`, `:row`, `:speed`,
`:bpm`, `:playing`, `:time-ms`.

**It is one unit, not one function.** The clock is `omkamra.xmp.sequencer`, the
voices are `omkamra.xmp.voices`, the per-frame arithmetic is
`omkamra.xmp.mixer`, all as `^:process-scoped` callees (Ext 3) over the entry's
own state. Two limits shape that split, and both are recorded where they are
used: a callee cannot write the caller's `:output` port, so the block loop lives
in the entry; and until `D152` in the `dsp` project a process-scoped callee could
not call another one, which would have forced a flat fan-out instead of a graph.

**The clock is `libxmp`'s, and the scan already agrees with it.** A tick is
`trunc(rate * 2.5 / bpm)` frames (at least the 8-frame anticlick ramp) and a row
is `speed` ticks — times `1 + delay` when the row asked for a pattern delay. A
row's own length is measured *after* its effects have been read, which is what
makes a speed change apply to the row that set it, and a tick's milliseconds
(`2500 / bpm`) are added once its frames have been rendered, which is where
`xmp_play_frame` adds them. The payoff is a test rather than an assertion: on a
fixture whose first row sets both a speed and a tempo, the kernel's clock reads
**640.0 ms where `omkamra.xmp.scan` counts 640.0 ms** — the tick length, the row
length and the tempo effect are one arithmetic, not three that agree.

**Flow is not here at all.** A pattern jump, a break and a pattern loop are
never read: the scan resolved them into the program (D22) and the kernel follows
`step = program[step]`. What is left for the engine is what a *voice* does, which
is why `sequencer.cljc` is small and `voices.cljc` is not.

**Two facts the kernel could not derive, and now has.** `:c4-rate` (D23) is what
turns a period into a step, and the exact amplitude was *measured* rather than
derived: `/tmp/render` plays fixtures whose sample is a constant and shows
`sample × volume / 128`, i.e. `sample/32768 × volume/64 × 0.5` on f32 output,
with the pan law `(128 ∓ pan)/256` — so a hard-panned voice has full gain on its
own channel and silence on the other, which is what `libxmp` renders for the
Amiga `L R R L` panning that MOD channels have.

**A block body owns its output, and writes it from zero.** D151 (in `dsp`) is why
a block body's *value* is dropped rather than stored; this is the other half: a
host may hand back a buffer it has already used, so the kernel writes every frame
it renders instead of adding to what was there. Voices still sum into it within
the call — that is the mixer — but the block starts clean. (The alternative, an
ABI that *requires* a zeroed buffer, is a P14 host-contract decision; the cost
here is two stores per frame.)


## D25 — the rate a sample plays at is the sample's `:c2spd`, not the module's `:c4-rate` (P13b)

D23 made `:c4-rate` a loader fact: the rate a C-4 period plays at. It is — but
it is not the rate the *mixer* plays a sample at. `libxmp` keeps two:

- `m->c4rate`, which a loader reports (`mode.c` prints it) and which only
  `libxmp_mixer_on` ever sees, where its use is commented out;
- `m->xtra[s].c5spd`, filled from `m->c4rate` **when a sample is allocated**, and
  the only one the mixer reads (`step = C4_PERIOD * c5spd / freq / period`).

They differ exactly where a loader adjusts `m->c4rate` *after* reading samples,
which `mod_load.c` does at the end of the load: a wide `xCHN`/`xxCH` module
reports `c4rate 8363` while every sample it holds plays at the PAL default 8287
— and it is the sample's rate that is audible. `mode.c` now prints both, and
prints exactly that for the `2CHN` fixture and for the two real FastTracker
modules in `test-modules/` (`ft-bonus.mod`, `ft-castle.mod`), which the P13a
kernel played 0.9% sharp.

So the model's `Sample` gains the meaning it already had a field for: `:c2spd`
is the rate the mixer plays *this* sample at. A MOD-family parser sets it to
`pal-c4-rate` whatever the module's own rate becomes; S3M and XM keep the
default (their loaders set `m->c4rate` before reading samples, and their files
state no per-sample speed, only a note-offset that becomes transpose/finetune);
IT already states one per sample (its C5Speed) and already read it. The packed
header's `:c4-rate` is gone — `header-version` 7 — because the engine never read
it, and a frozen field nothing reads is a field that can silently rot.

## D26 — effect state is the channel's, the values the mixer reads are `final-*` (P13b)

P13a merged `libxmp`'s `struct channel_data` and `struct mixer_voice` into one
record, because with no effects the period a note set *is* the period the mixer
played. P13b ends that: an effect moves a *base* value and the mixer reads a
*derived* one, and `libxmp` keeps both for exactly that reason (`xc->period` vs
`final_period`, `xc->volume` vs `finalvol`, `xc->pan.val` vs `finalpan`).

The record keeps both, named by who owns them:

- **base** (the effect engine's state, `libxmp`'s names): `period`, `volume`,
  `pan` — what `trigger`, the slides, tone portamento and the volume/pan effects
  move;
- **final** (what the mixer reads): `final-period`, `final-volume`,
  `final-pan`, plus `step`, which is `final-period` in the mixer's own currency.

A per-tick pass (`begin-tick`, one call per channel, after the row is read)
turns one into the other, in `libxmp`'s order: the slides mutate the base, then
`process-volume`/`process-frequency`/`process-pan` produce the finals. A tick's
first frame is not a special case — it computes the finals too — which is why a
note takes effect on the same tick it is read.

Two things the split forces, and both are the reference's shape rather than a
choice made here. An effect's *active* state is not the row's event: a vibrato
continued without a parameter, or a slide that recalls its last one, is state a
later tick reads, so each channel carries `libxmp`'s `xc->fx` bitmask in an `:fx`
int. And the *memory* an effect recalls (a vibrato's depth, the parameter a
slide repeated) is per channel too — `xc->vibrato.memory` is a channel field,
not a player-wide one — so it lives in the same record.

The tick passes themselves are `omkamra.xmp.voices` functions, one per effect
family, because that is where the state they move already lives (Ext 3, D152:
they are `^:process-scoped` over the entry's arena). `begin-tick` owns *when* a
tick's pass runs and the row reader owns *what* the row said; neither knows what
an arpeggio is.

## D27 — which tracker wrote a MOD is a header fact, and the fixtures must be provably ProTracker (P13b2)

Our MOD parser decides a module's tracker from its *magic*: `M.K.` is
Protracker, `xCHN` is FastTracker, no magic is Soundtracker. That is enough to
match `libxmp` for every real module in `test-modules/` — which is why the P12
sweep passed — but it is not what `libxmp` does. `mod_load.c` decides from the
*header details*: the restart byte, whether unused samples have zero-length
loops, whether an instrument is an "empty" one (size 0, loop size 1), the sample
names, whether any pattern holds a note outside the MOD range, and whether any
pattern carries an `EFx` — ProTracker's invert-loop effect, its strongest
signature. The verdict then picks `QUIRK_PROTRACK` (or a clone's absence of it),
the C4 rate, `PERIOD_MODRNG`, and how events are read.

The difference is not academic: it is exactly the set of facts that make a
vibrato behave differently. So a *synthetic* `.M.K.` fixture — which is what
XMP-T1 is about — is not a ProTracker module to `libxmp` at all, and comparing
the two players against it compares them playing two different modules.

The rule this leaves: a fixture meant to stand for a ProTracker module must be
provably one to the reference (an `EFx` in the patterns, the `restart` byte a
ProTracker module carries), and porting `mod_load.c`'s detection into the parser
is P13c's work rather than something to fake in the kernel.

Two behaviours came with it, both the reference's and both now implemented:
`PERIOD_MODRNG`'s clamp — an Amiga tracker's period is held inside the MOD note
range, which the model already carried as the `:amiga-mod-range` flag (bit 3),
and which is why a ProTracker portamento down from C-4 does nothing — and the
range being the *voice's*, moving with its finetune.

## D28 — What wrote a MOD is a header fact, and the answer is what the player plays (P13c1)

`mod_load.c` decides a MOD's tracker from the header's *details* — the restart
byte, which samples loop and how long, which are empty, what they are called,
whether a note is out of range, whether an `EFx` invert-loop appears anywhere —
and only a magic that signs its writer's name (`N.T.`, `TDZ4`, `CD81`, `.M.K`,
…) locks the answer in (its `:detected?`). The answer is not a label: it chooses
the quirks, the C-4 rate, which event decoder each *pattern* uses, whether an
Amiga period is clamped to the MOD note range, two Atari trackers' flow modes,
and whether a loop-start-0 sample plays its whole length before it starts
looping. A parser that reads only the magic is therefore wrong about real files
in ways that are audible (this is D27, now implemented and measured).

Four consequences worth keeping. Each was verified by *running* the reference
(`.dev/xmp/ref/mode.c`, extended to print the module's type, restart row and
`compare_vblank` flag) over eighteen synthetic files that differ only in the
details, and over the real modules the sweep has:

1. **A synthetic `M.K.` is not a ProTracker.** `M.K.` with an instrument whose
   loop is empty and a restart byte of `0x7f` is a *clone* — no quirks, an Amiga
   period — and only a real `EFx` invert-loop (effect `E`, parameter's *high*
   nibble `F`) with no out-of-range note overrules that. D27's fixture rules
   stand, and this is what they mean.
2. **The details' verdicts fall through.** A restart byte under `0x7f` names a
   Noisetracker, and the sample details then *override* it: with an empty-loop
   instrument present, a four-channel module becomes FastTracker. Reading the
   C's `return`s carefully is not enough; the fall-through is the behaviour.
3. **Width is the last word.** After its tracker table, `mod_load.c` gives
   FastTracker's reading — no quirks, an NTSC rate, an Amiga period — to
   *anything wider than four channels*, so a `6CHN` whose details named no
   tracker at all is still played as FT2's ("Unknown tracker" never happens for
   a wide module). Scream Tracker 3 is the one exception, because the loader
   tests for it first.
4. **A truncated MOD is not truncated, it is unrecognized.** `mod_test` reads the
   first pattern to tell a module from a file that merely has `M.K.` at 1080, and
   a short read there means "not a MOD" (`mode` prints `load -3`), so the load
   never reaches the reader that would have called it truncated.

Two gaps this phase leaves, both in P13c's remaining list: the scan-side
`compare_vblank` refinement (the loader only *guesses* the VBlank/CIA timing;
`scan.c` scans both ways and keeps the shorter, and our scanner does not do
that), and `st_load.c`'s Soundtracker *subtype* names (`Soundtracker IX`,
`D.O.C Soundtracker 2.0`), which this parser deliberately does not choose.

## D29 — a per-sample speed is a transpose, not the rate the sample plays at (P13c2a)

**The fact.** `libxmp` gives every sample a playback rate, `xtra.c5spd`, and it
is the *module's* rate (`m->c4rate`) from the moment the sample is allocated:
`libxmp_init_instrument` and `libxmp_realloc_samples` set it, and only the
loaders that genuinely know a sample's own rate assign it afterwards
(`mod_load.c`'s MOD family, `mdl_load.c`). A format that *states* a per-sample
speed — S3M's `C2SPD`, XM's relative note and finetune, IT's `C5Speed` — does not
touch it. Instead the loader converts the stated speed to the sample's
subinstrument, with `libxmp_c2spd_to_note`, into a transpose (`xpo`) and a
finetune (`fin`). The mixer's step is then
`C4_PERIOD * c5spd / freq / period`: the module's rate, with the sample's own
speed folded into the note's period.

**The decision.** The model's `:c2spd` means what `xtra.c5spd` means — the rate
the mixer plays the sample at — and for every PC format (S3M, XM, IT) that is the
module's rate. A loader that reads a stated per-sample speed puts it in the
subinstrument's `:transpose` and `:finetune` and nowhere else. The one family
that fills `:c2spd` in per sample stays the MOD family, and for the reason D23
already gives: a MOD has no per-sample speed at all, so its loader's rate (PAL)
is what the samples were read at.

**Why it is worth a decision rather than a fix.** Storing the stated speed *as
well* as transposing by it is the obvious reading of the format — IT's field is
called `C5Speed` and holds `22050` — and it is what this parser did until P13c2a.
The sound is then wrong by the ratio of the stated speed to C-4's: `bookworm.it`'s
samples sounded **2.64× sharp** (`22050 / 8363`). Nothing in the note-on path
looked wrong, because both sides transposed the note identically — the *period*
the tick comparison reads agreed to two parts in a hundred thousand. What
disagreed was the sample's position, which is the only place a rate shows up.
`libxmp`'s reason for keeping the two apart is in the IT loader: one IT sample can
belong to several instruments, and a rate is a property of the sample while a
transpose is a property of the instrument that plays it.

**The evidence.** `mode.c` prints `xtra.c5spd` for every sample, and it prints
`8363` for all 22 of `bookworm.it`'s (they are `22050` and `44100` in the file).
Against the reference tick dump, the same module's positions now match where they
were 2.64× out, and the period's remaining 21-parts-per-million difference is the
reference's own rounding (the same family `kernel_test`'s MOD golden documents).

## D30 — a channel's period lives in the file's table; the mixer's is always Amiga (P13c2a)

**The fact.** `libxmp` gives every module a *period type* (`PERIOD_AMIGA`,
`PERIOD_MODRNG`, `PERIOD_LINEAR`, `PERIOD_CSPD`) that its loader chooses, and
`xc->period` — the number every pitch effect adds to, subtracts from and slides
towards — is in that type. Only at the end of `process_frequency` does it become
the mixer's period, and that is *always* an Amiga one:
`final = PERIOD_BASE / 2^((note + bend / 12800) / 12)`, where the bend is
`libxmp_period_to_bend` of the channel's period with the vibrato added. For an
Amiga module the two cancel — a period `p` bends by `log(d / p)` and the mixer
divides by `2^(bend / 12)`, returning `p` — which is why the pitch recorded in
`kernel_test`'s MOD golden agrees with this kernel to two parts per million
without this kernel computing a bend at all. For a *linear* module they do not
cancel: the bend is `100 * (8 * ((240 - n) * 16 - p))`, the distance from the
note's own period in sixteen-unit semitone steps, and it is fed to the same Amiga
conversion.

**The decision.** A channel's `:period` is a *state* period in the module's own
table, and `process-frequency` converts it to the Amiga period the mixer gets:
the period itself for an Amiga module (the round trip cancels, and D26's
measurements stand on that), and `linear-mix-period` for a linear one. Every
pitch effect — porta, tone porta, vibrato, the area the arpeggio is added to —
then works in the right units without knowing which table it is working in,
because that is exactly what `libxmp` does.

Which table it is, is a *file* fact and not a format name: XM's header flag
`XM_LINEAR_PERIOD_MODE` and IT's `IT_LINEAR_FREQ` both become the module's
`:linear-frequency` flag, and a MOD-family file has no flag to set. This is the
same rule D20 states for flow mode and event type, and it is why `module/flags`
exists as a packed word the engine reads rather than something the engine infers.

**What it cost to get wrong, and how the measurement found it.** With Amiga
arithmetic throughout, a linear module's effects move the pitch by the ratio of
the two tables' unit sizes — at C-4 about 1.5× too little for a slide, and the
error changes with the octave, since one table is arithmetic and the other
geometric. Clean notes are unaffected, which is why a MOD-shaped test could never
have caught it and why the tick comparison had to be pointed at an XM or an IT
with an effect on the row. Measured on one linear XM fixture with a vibrato, a
porta up, a porta down, an arpeggio and a tone porta: **24 period differences and
32 position differences** before, **0 and 0** after, with the same module's Amiga
twin unchanged (it is the same file with one header bit cleared).

## D31 — an XM's arpeggio is not a MOD's (P13c2)

`libxmp`'s `arpeggio()` walks `xc->arpeggio.val` — `[0, high, low]` — one entry
per tick and wraps to the start. A module with `QUIRK_FT2BUGS` does not walk it:
`ft2_arpeggio` counts *frames back from the end of the row*
(`i = speed - (frame % speed)`) and reads the table at `i % 3`, so the two notes
fall on the row's second and third ticks in the order **low, high** — and a row
shorter than three ticks plays a different pair of the three notes than a MOD
would.

Which one a file gets is the quirk word and not the format name: an XM carries
`:ft2-bugs` (bit 26) and an S3M does not. The model has carried that bit since
the MOD family was parsed, and the kernel tests the quirk word for exactly one
other thing (`QUIRK_PROTRACK`, bit 2) — this is the second, and the first that
is not a ProTracker habit. Measured on the linear XM fixture,
whose fourth row is `037`: the reference's periods are `0, +7, +3` semitones
across the row's first three ticks where this kernel played `0, +3, +7`, which
was the whole of the remaining difference (4 period values, 2 positions). The XM
fixture now agrees with the reference on every tick, and the MOD golden is
untouched because no MOD has the quirk.

## D32 — the volume column is a second effect slot, applied before the row's effects (P13c2b)

**The fact.** A tracker row has more than one way to say a thing. `libxmp`'s event
carries `fxt`/`fxp` and `f2t`/`f2p`, and a *loader* translates a volume column
into whichever of the two it needs: XM's `xm_load.c` turns a column byte in
`0x60`–`0xFF` into an effect code in the second slot and leaves the direct-volume
bytes in `vol`, and IT's `xlat_volfx` does the same for its own column. A direct
volume is stored *one higher than it means* — `0` is "no column at all", which is
how `set_channel_volume` guards itself with `vol >= 0` after subtracting one.
The readers then apply the column to the channel *before* the row's effects
(`read_event_it`'s "Process new volume" sits above its two `libxmp_process_fx`
calls), so `Cxx` can move what the column just set.

The two slots run in an order that is the *reader's* business:
`read_event_it` processes the first slot first, and `read_event_mod`,
`read_event_ft2` and `read_event_st3` process the second one first ("Secondary
effect handled first"). It is observable, because a slot with no effect still
runs the arpeggio's arm and would otherwise zero an arpeggio the other slot had
just set.

**The decision.** The kernel runs both slots in the reader's order, reads the
volume column, and does it in that order: reset, volume column, two effect slots,
note. The slot order comes from the packed `:read-event-type`, the same header
field the rest of the reader-specific behaviour comes from. The column's three
slide pairs are their own effect codes (`FX_VOLSLIDE_2`, `FX_VSLIDE_UP_2`/`_DN_2`,
`FX_F_VSLIDE_UP_2`/`_DN_2`) with their own value and their own memory
(`vol.memory2`), alongside the effect column's — which is why the kernel grew
`:vol-slide-2`, `:vol-fslide-2` and `:vol-memory-2` rather than reusing the ones
`Dxy` uses.

**Evidence.** Two fixtures, both agreeing with the reference tick for tick after
the change and neither before: an IT module whose column carries a direct volume,
a fine slide, a tone portamento and a note cut; and an XM whose column carries a
direct volume, a volume slide (`FX_VOLSLIDE_2`) and a pan slide
(`FX_PANSL_NOMEM`). They are `kernel_test.clj`'s
`the-volume-column-and-the-second-effect-slot-play`, 30 and 36 ticks of one
channel, period, position, volume and pan.

## D33 — a note marker is not a note, and a voice with nothing to play publishes nothing (P13c2b)

**The fact.** `0x81`, `0x82` and `0x83` are `XMP_KEY_OFF`, `XMP_KEY_CUT` and
`XMP_KEY_FADE`: values past every real note, which `read_event_*` handles before
anything else. A *cut* is the one this phase can hear — `read_event_it` marks the
note ended and zeroes `xc->period`. What the reference *reports* after a cut is
not what that line suggests: the period it publishes is the one the last note
played at, and the position freezes where it was. Both follow from
`play_channel`, which opens by clearing `info_finalvol`, returns early for a
voice with nothing to play (`VIRT_INVALID`), and only then writes
`info_position` — so an ended voice republishes nothing and its frame info is the
last one it had.

**The decision.** A key-cut *ends the voice*, which is the state this kernel
already reaches when a sample runs past its end: `:active 0`, the position frozen
where it is, the period untouched. And `voices/tick` mirrors `play_channel`'s
shape: `final-volume` is cleared at the top of every channel's tick, and a voice
that is not active runs none of the rest — no retrigger, no slides, no
`final-*`. That also settles what an idle channel reports: no volume, and the
period and pan it last had, which is what the reference's own dumps show for the
channels a module never uses.

**The corollary.** Telemetry is not state. This kernel has no published-position
slot and does not need one: what the reference *publishes* lags by exactly one
tick at a cut, and a UI reading the live position would show the same frozen
value one tick earlier. The harness that compares the two publishes for this
reason, and that is a fact about the comparison, not about the kernel.

## D34 — a parser's effect codes are a checklist, and the clock's are not the voice's (P13c2b)

**The fact.** Every effect a loader emits is one of `libxmp`'s `FX_*` codes, and
the set is finite and written down in one header. The kernel's dispatch was
missing eight of the codes the S3M, XM and IT parsers here can emit, and four of
them are not voice effects at all:

| code | name | what it moves |
|---|---|---|
| `0xa3` | `FX_S3M_SPEED` | the clock's speed (IT's `Axx`, S3M's `Axx`) |
| `0xab` | `FX_S3M_BPM` | the clock's tempo |
| `0x87` | `FX_IT_BPM` | the clock's tempo, or a *slide* of it (`T0x`/`T1x`) |
| `0x88` | `FX_IT_ROWDELAY` | how many ticks the row lasts |
| `0x89` | `FX_IT_PANSLIDE` | the channel's pan, with a fine form |
| `0xb5` | `FX_PANSL_NOMEM` | the channel's pan (the XM volume column's) |
| `0xb4` | `FX_S3M_ARPEGGIO` | the arpeggio, *with memory* |
| `0xac` | `FX_FINE_VIBRATO` | the vibrato's depth in units of one |

The first four are the clock's: the *scanner* had them (P12 counts a row's time
from the tempo it arrives at) and the kernel did not, so an IT module that moves
its own clock drifted against the scan.

**The decision.** The clock owns `0x0f`, `0xa3`, `0xab` and the two row-length
effects, and reads them from *both* slots because a loader may put a tempo
wherever it likes — in the reader's slot order. The voice owns the rest: `0x87`'s
slide forms set a channel flag the tick pass walks once per tick (which is where
`play_channel` walks it), and the pan, arpeggio and vibrato codes are ordinary
arms. A code this phase cannot sound yet is left as a no-op with its name in the
dispatch, so the gap is visible rather than silent. What is left is not the
voice's volume — `0x80`/`0x81`/`0x82` are IT's `M`/`N`, which move a *track*
volume this kernel does not have — plus `0x8d` and `0x8f` (surround and reverse)
and the MIDI macros `0x83`/`0xbd`/`0xbf`, all of them P13c4's.

**Evidence.** The clock is verified without a reference: `kernel_test.clj`'s
`the-kernel-moves-an-its-clock-the-way-the-scan-counts-it` plays a four-row IT
fixture — `A03`, `T12`, `T90`, `A01` — to its end and requires the kernel's clock
to agree with the scan's duration to half a millisecond, which is the same
arithmetic the MOD fixture already holds the two to. Measured directly, the
kernel's telemetry walks speed 6 → 3 and BPM 125 → 127 → 129 across those rows.

## D35 — the instrument half of an event runs before the row's own volume and pan (P13c2c)

**The fact.** A row's `ins` is not only "which sample to play". `libxmp`'s
`read_event_*` read it *before* the row's volume column and effects, and what
they do with it differs per reader in three places, all of them measurable:

* **Where a row's defaults come from.** MOD (`read_event_mod`), S3M
  (`read_event_st3`) and IT (`read_event_it`) read the instrument the row
  *names*; FT2 (`read_event_ft2`) reads the one the *channel* has, because
  FastTracker adopts an instrument only when a valid note arrives with it. A row
  with an `ins` and no note therefore re-applies the current instrument's volume
  and pan in FT2, and the named one's in the others.
* **What an instrument row with no note does.** In IT it replays the channel's
  current key through the new instrument — `key = xc->key + 1` when the
  instrument differs — so an instrument number on its own is a *sample trigger*.
  The other readers leave the playing voice alone: MOD, S3M and FT2 change the
  volume, and (in S3M's case) the channel's instrument, without moving the voice.
* **What an instrument the module does not have does.** IT ignores the row's
  note, S3M ignores the number and plays the note with the instrument the channel
  already has, MOD cuts the channel unless ProTracker (which queues the empty
  sample to arrive at the loop's end). The loader's own `QUIRK_PROTRACK` decides
  which MOD rule applies, and the *reader* is the packed `:read-event-type`, so
  the format name never appears in the engine.

**The decision.** The kernel has one process-scoped `select-instrument`, run
between `reset-row` and `apply-volume-column`, which does the four readers'
bookkeeping: which instrument the channel now has (`:ins`), the last one a row
*named* (`:old-ins`, which is what FT2's instrument-less notes adopt), the key a
row reads an instrument at (`:key`, `libxmp`'s `xc->key`), the volume, pan and
finetune the row's instrument hands the channel, and the sample-offset reset a
named instrument performs. It returns one of three states the caller acts on:
play the row's own note, replay the channel's current key (IT), or ignore the
note (the readers that drop it).

**The order is the whole point.** `trigger` keeps the *note*: the pitch, the
sample, the period and the voice's position and start. The volume, pan, finetune
and offset moved out of it, because `libxmp` applies them *before* the row's
volume column and effects, and each of those overrides them:

* a volume column or a `Cxx` on a note's own line wins over the instrument's
  volume (measured: an XM row with a note, `ins` and a volume column showed the
  instrument's 64 before this change where the reference reported 16);
* an `8xx` or `E8x` wins over the subinstrument's pan (measured: 128 where the
  reference reported 64);
* a `9xx` on the note's own line survives, because the offset a named instrument
  resets is reset *before* the effects rather than after them (measured: a MOD
  row with a note, its sample and `9x1` starts at frame 256);
* and an IT row clears the *low half* of the sample offset *after* the row is
  read, so the high half (`SAx`) is what survives into the next row.

**Evidence.** Four fixtures, each held to `libxmp`'s own per-tick frame info,
none of which matched before this change: an IT module whose second row names an
instrument and no note (the reference replays the key, halves the period from
3506176 to 1753088, resets the position to 0 and takes the new sample's volume
20); an XM twin of it (the volume stays at the first instrument's 40, the voice
does not retrigger, and the *next* note adopts the remembered instrument while
the volume still does not move); an S3M one (the named sample's volume 20, the
voice unchanged, the sample still the first one); and a MOD one for the offset
ordering.

**Recorded gaps.** ProTracker's *queued* sample swap (an instrument number with
no note takes effect when the current sample reaches its loop's end,
`libxmp_virt_queuepatch`) is not implemented: a MOD without the Protracker quirk
is cut as `libxmp` cuts it, and a ProTracker module keeps playing the old sample
until the next note instead of switching at the loop. `Kxx` and IT's `S7x`
instrument functions are not here either: both are *release* semantics, which is
what the envelopes P13c3 brings exist to make audible.

## D36 — a voice plays two sides, and the stereo flag is the mixer's business

**The fact.** `XMP_SAMPLE_STEREO` (bit 7 of a sample's flags) means the pool holds
*two values per frame*, left then right — `pack/sample-fields` says so, and
`libxmp`'s mixer says so with `ld->start <<= 1` and `MIX_STEREO(smpl, smpr)`.
A sample's own header counts frames; the pool counts values. The model has
carried the flag since P11; nothing in `mixer.cljc` read it, and a stereo sample
was played as though its interleaved stream were mono.

**The decision.** `sample-value` takes a *side* (0 left, 1 right) and multiplies
the frame index by the voice's stride — 2 for a stereo sample, 1 otherwise, so a
mono sample's two sides read the one value, which is what `libxmp` does with a
stereo *output* and a mono *sample* (`MIX_STEREO(smpl, smpl)`). Interpolation is
per side: a stereo sample's channels are interpolated independently, as
`VAR_LINEAR_STEREO` does. `voice-frame` computes the frame's pair and leaves it
in `:frame-left`/`:frame-right` for the entry to gain and store, because a
process-scoped definition returns a scalar — and because the advance must happen
exactly *once* per voice per frame, which a per-side call would double.

**Evidence.** An IT fixture whose 16-bit stereo sample alternates `+ramp` and
`-ramp` renders identically to `libxmp` on both channels (correlation 1.000,
±1 LSB, per-channel `wavdiff.py`). Before it, the two renders of `bookworm.it`
were not a scale of each other and no time shift aligned them — which is what a
wrong sample *content* looks like, as distinct from a wrong gain or a wrong
timing.

## D37 — the amplitude chain is the file's, on the file's own bases

**The chain.** `sample / 32768 × volume / 64 × gvol / gvolbase × mvol / 48 × 0.5
× (128 ∓ pan) / 256`, and `libxmp`'s constants are facts about *files*, not
about the mixer:

* `gvolbase` is 64 for the trackers that reserve a byte for the global volume and
  **128 for Impulse Tracker** (`it_load.c`: `m->gvolbase = 0x80`), which its own
  `Vxx` effect clamps against. `target-gain` divided by a constant 64, so every
  IT rendered at twice its level. (The first render of `bookworm.it` clipped at
  `32768` where the reference peaked at `11859`; MOD and IT fixtures then agreed
  exactly: `8192` and `4096`.)
* The **mix volume** `mvol` scales the whole mix and `libxmp` applies it in the
  *mixer*, not in its player: `vol = vol * m->mvol / m->mvolbase`. `mvolbase` is
  48 wherever it is set (`it_load.c`, `s3m_load.c`, and `xm_load.c` for ModPlug
  1.16 files) and 0 where it is not, and 48 is also the model's default — so
  the identity is the same number as the base. `bookworm.it` is a ModPlug file
  whose master volume the loader's pre-amp takes to **30**; the render was 1.62×
  the reference's everywhere until the factor was applied, and 48/30 predicts
  1.60.

Both are *loader* facts the scanner already packed (header fields 8 and 19); what
was missing was the mixer reading them. `sequencer/begin!` now lifts the mix
volume onto the player with the rest of the module's start values.

## D38 — a voice's gain ramps over the first eighth of a tick

**The fact.** `libxmp` does not jump a voice to its new volume at a tick
boundary. At the start of each tick it computes `delta_l = (vol_l - vi->old_vl)
/ rampsize` with `rampsize = s->ticksize >> ANTICLICK_SHIFT` (3, so a tick's
eighth) and walks the gain across the tick's first `rampsize` frames. And
`anticlick()` — called when a note is set, when a sample position is set, and
when the volume is set to 0 — zeroes `old_vl`, so a note *begins* at silence and
a cut is silent at once.

**The decision.** `mixer/arm-gains` arms every voice at the start of a tick
(from the gain the last tick left it at, or from zero when the tick's volume is
none) and `mixer/voice-gains` reads a frame's pair of gains and walks the ramp
one step. `voices/trigger` is the anticlick: a note sets both gains to zero,
which is what makes the ramp start from silence.

**Evidence.** Measured on the stereo fixture, whose volume never changes: the
reference's first 120 frames of a 960-frame tick are the steady value times
`frame / 120` to within a step, and agree exactly from frame 119. `ft-bonus.mod`
went from correlation 0.990 / difference RMS 213 to 0.9994 / 52 out of a signal
RMS of 1462 — the ramp was most of what was left of a four-channel MOD.

## D39 — the entry passes `libxmp`'s default interpolation, and it is a literal

`XMP_INTERP_LINEAR` is `libxmp`'s default (`mixer.c`: `s->interp =
XMP_INTERP_LINEAR`), and `mixer/next-value` does either. The kernel was passing
0 — nearest — where the reference interpolated. The entry passes 1 now, as a
literal, exactly as the mixer's contract says: the choice is a property of the
*compiled* kernel, so a host that wants nearest neighbor compiles the same
source with a zero rather than deciding it per block.

## D40 — the envelopes are the instrument's; the position is the voice's

**The facts.** An instrument carries up to three envelopes — volume, panning and
(XM and IT) pitch, which is the *filter's* cutoff instead when its `:filter`
flag is set. Each is a list of `[tick value]` points plus four indices: a sustain
point, a sustain end, a loop start and a loop end. `pack` has carried all of it
since P11; nothing in the engine read it.

A voice keeps a *position*, which is the envelope's tick — `-1` before the first
tick and after an instrument change, so that the first tick of a note plays the
envelope's first point. The position moves by `update-envelope`, and that is
where the three readers disagree, so there are three of them:

* **IT** walks a sustain loop until the key-off, which sends the position back to
  the sustain point one last time; past a loop's end it returns to the loop
  start.
* **XM** holds at the sustain point, and re-enters the loop only when the
  position lands *exactly* on the loop end.
* **Everyone else** returns to the loop start when the position *reaches* it.

All three share two escape rules taken from real modules: a position already past
the sustain point counts as released (`farewell_tear.xm`), and a sustain point
*at* the loop end lets a released key escape the loop (`EnvLoops.xm`).

**The three consumers** are one multiplication each: the volume envelope scales
the published volume, the pan envelope moves the pan by `(envelope - 32) * (128 -
|pan|) / 32` — so a centred channel swings the whole width and a hard-panned one
cannot be moved, which is what keeps an Amiga module's channels hard-panned — and
a *pitch* envelope bends the period by `2^(-value/1200)`, its values being
hundredths of a semitone, while a *filter* envelope is deliberately not a bend.

**Evidence.** `bookworm.it`'s pan diffs went from 12 to 0 with the pan envelope
alone, and its period diffs from 21 to 0 once the instrument's own vibrato
(D43) arrived. A new fixture (an envelope running full-to-nothing with a key-off
on the second row) reproduces the reference tick for tick.

**Two traps in the packing** cost an hour between them and are worth writing
down: `:points-offset` is an index into the *values* of `:envelope-points`, not
into its points, and a snippet that treats it as a point index reads the wrong
halves of two envelopes while looking entirely plausible.

## D41 — a note can end four ways, and the published volume is the reference's own arithmetic

`process-volume` is where `libxmp` decides that a note is over, and the four ways
are visible in the published volume before they are audible:

* the **volume envelope's last point**, which ends the *note* if it is zero and
  only the *envelope* if it is not;
* the **fade-out**, whose rate is the instrument's own `rxi->rls`, subtracted per
  tick from `0x10000`;
* the **key-off marker** (`0x81`), which sets the release — or, when the voice is
  sitting on a sustain *point* rather than a loop, the *sus exit*;
* **`Kxx`**, whose countdown runs per tick and fires the same release when it
  reaches zero, with FT2's two exceptions.

Which of those fades is a *file* fact and not a taste: an IT fades a released
note only when it has no volume envelope or the envelope loops (`jeff93.it`),
FT2 does not fade an envelope-less note at all, and everyone else clears the
fade-out instead. The published volume is then computed in the reference's own
integer steps — the fade at 16-bit-output scale shifted by six, the envelope and
the module's global volume over its base in one shift of eighteen — because a
frame-info comparison is exact and a floating-point re-derivation of the same
product is not.

## D42 — an IT instrument's own volume is the engine's, not the loader's

`QUIRK_INSVOL`: `libxmp` scales a note by
`(finalvol * instrument->vol * xc->gvl) >> 12` — the *instrument's* header volume
(an IT's `gbv >> 1`) times the subinstrument's global volume level. On
`bookworm.it` that is what takes a channel to 40 of 64 where the sample alone
would give 64, and it was the last twelve volume differences between two
otherwise identical renders. The loader's job was to read the two numbers; the
engine's is to multiply them, and the multiplication happens between the
fade-out and the envelope, which is why it cannot be folded into either.

## D43 — an instrument's vibrato is a voice's, and it sweeps

An IT or XM instrument can bring its own vibrato, and `libxmp` runs it beside the
effect one: an LFO whose depth a *sweep* divides — `(1 + sweep)`, shrinking by
two every tick — so a note begins with a wide vibrato that settles, and whose
rate the player quarters (`(vra + 2) >> 2`). It is read before it moves, like
every other oscillator here, and it is added to the period in the same units as
an effect vibrato's. `bookworm.it`'s six remaining period differences were this
oscillator's.

## D44 — this kernel's randomness is seeded; `libxmp`'s is not

The random LFO waveform and an instrument's volume and pan swing are draws from
one generator per module context. `libxmp` seeds its own from `time(NULL)`, so a
module that uses either renders *differently in every run* — measured, not
assumed: two `effectdump` runs of `bookworm.it` differ on one channel's volume in
16 of 24 ticks. This kernel's generator is the same xorshift32 seeded from a
constant, so a render here is reproducible; the two can never be compared
sample-for-sample on those channels (`XMP-T6`), and a `0 differences` claim on
such a module is a claim about the module, not about the engine.

## D45 — a bidirectional loop mirrors; it does not wrap

**The facts.** A sample flagged `:loop-bidir` plays forward to the loop's end,
then *backwards* to its start, then forward again. `libxmp` does not wrap the
position: it mirrors it about the boundary it reached and flips a direction bit
(`loop_reposition`), so the sample a forward pass stops *before* is the first one
the backward pass plays. Impulse Tracker subtracts one from the backward pass
(`s->bidir_adjust`, one when the player mode is IT), since its mixer would
otherwise play that sample twice; every other format's does not.

The position is therefore kept as a **floor and a fraction**, and the mirror is a
float subtraction — `2·end − adjust − pos` at the end, `2·start − pos` at the
start. This is what lets the mixer interpolate the same two frames whichever way
a voice runs: `libxmp`'s mixers take a *signed* step but always weight
`pos` and `pos + 1`, so direction never enters the interpolation itself.

**Evidence.** `bidi_sync.it` — libxmp's own crafted module for this, two samples
that cancel when they are in step — is **identical** to the reference for forty
ticks on every column of both channels. Its audio is near-silence on both sides
(peak 26 against our 578 out of 32767), which is the fixture's own point: a
mirrored position that is off by one frame is a click, not a slow drift.

**A retraction, recorded rather than edited away.** The first version of this
decision claimed a step difference: the reference's voice position for this
module appears to advance "80.5 per tick" where this kernel's advances 334.5. It
does not. The published position is a **looped** one, so an advance of
`80.52 + 2 × 127` and one of `80.52` are the same number on a channel whose loop
is 127 frames long — and the reference's mixer period for the module is 214,
exactly ours, under exactly our step formula, `428 × 8363 / (4000 × 214)` =
4.1815 per frame. The probe that gave the wrong reading (`framedump.c`) prints
`vi->pos`, which is post-wrap; the reading that settles it is the *bidirectional*
channel, whose mirrored position is not ambiguous: ours and the reference's agree
to six decimals at every tick boundary (46.48, 34.04, 12.44…), and behind them
the per-frame trace mirrors at exactly the frames the algorithm dictates.

The whole-module residual on this fixture (peak 578 against the reference's 26,
out of 32767) is therefore *not* a step difference, and the fixture is crafted to
be sensitive enough that a plausible cause is an interpolation or ramp asymmetry
rather than pitch. The linear-period modules' worse correlations (`bookworm.it`
0.65, `ne-distant.xm` 0.43) remain unexplained by this, and the honest statement
is that they are still unexplained.

## D46 — a voice's direction is one flag, and a sustain loop *is* the loop

**Direction.** `libxmp` has one `VOICE_REVERSE` for two features: a
bidirectional loop's leg (D45) and `FX_REVERSE` (`0x8f`, "play
forward/backward"). This kernel had the flag already; what it did not have was
`libxmp`'s *seek* semantics, and they are the whole of play-backward:

`libxmp_mixer_voicepos` maps a seek to zero on a **reversed** voice to the
sample's *length* — "0 maps to the end for reversed samples" — and a reader seeks
to zero on **every** note, *after* the row's effects have run. A row that carries
a note and `0x8f` therefore leaves the voice reversed and then seeks, and the
seek turns the zero into the length: that is how a one-shot plays backwards from
its end. Order is not a detail here — `setpatch` clears the direction *before*
the row's effects, which is why a note and an `0x8f` on one row end up reversed
and a note alone does not. Our note is read last, so the clear had to move out of
`trigger` and in front of the effects, guarded by the same predicate that decides
whether the note triggers at all.

A reversed voice also wraps and ends the other way round: a non-bidirectional
loop's wrap adds the loop's length instead of subtracting it, and a voice with no
loop ends at *zero* rather than at the sample's length.

**Sustain loops.** A sample with a sustain loop ignores its main loop for the
whole note — and this is a fact about the reference, not an approximation of it:
`has_active_sustain_loop` is gated on `VOICE_RELEASE`, and the only thing that
sets `VOICE_RELEASE` is `NOTE_SAMPLE_RELEASE`, which **nothing sets anywhere** in
`libxmp` (it is reset in `read_event.c` and tested in `player.c`). So the sustain
range is the loop, its own bidir bit decides the direction, and the main loop is
never reached. `adjust_voice_end` picks between the two when a voice first
enters a loop, which is what the kernel does when it reads a sample header.

**Evidence.** `reverse_it.it` went from 40 position differences to 1, and
`it_sus_after_loop_bidi.it` from 37 to 2, against the reference; `bidi_sync.it`
and `it_smooth_macro.it` are identical.

## D47 — the clock is the scan's, and it is re-seeded where `libxmp` re-seeds it

`libxmp`'s `p->current_time` is not a running total. It accumulates
`get_frame_time` per tick, but `next_order` *resets* it to `xxo_info[ord].time` —
the time the pre-scanner counted for the order the player is moving into — and it
does so on two occasions:

* the order changes (a jump, a break, the next order); and
* the order table **wraps**: `next_order` increments past the end, answers that
  by restarting the module — and forces the reset with `last_ord = -1` *even when
  the order number comes out the same*, which is the whole of the one-order
  module case.

So the kernel keeps no clock of its own: `start-row` loads the new order's time
from the `:order-times` region and resets when either occasion applies. Adding
tick lengths up instead drifts from the reference wherever orders run at
different tempi — which is 16 of the 170 corpus modules, and exactly the ones
whose orders were not written at one tempo.

**Where the walk is ambiguous.** A step back to the program's *first* step is
either a wrap (`format_it_schism.it`) or a pattern loop that happens to return to
the first row of the first order (`scan_240_seq.it`), and the program's
`[order row next]` triples cannot tell them apart — the order number is the same
either way. The kernel treats it as a wrap, which is right for sixteen modules
and wrong for that one. The scan knows which it is (a repeat it found *entering
an order* is a wrap; a repeat inside a pattern is a loop), so the fix is to carry
that one bit in the program rather than to infer it.

**And why `time` is compared with a millisecond of slack.** This one is
arithmetic, not a gap in the model. `libxmp` sums doubles; a compiled kernel's
floats are `f32` and `2500 / bpm` is not representable there — at bpm 48 the tick
is 52.083332, so twenty-four ticks sum to 1249.99963 against the reference's
1250.0000000000002. Both truncate to an integer millisecond and they land on
either side of the boundary, so a tick whose exact time is a whole millisecond
can read one millisecond apart. Raising the kernel to `f64` to fix it would
change the mixer's arithmetic for every target to buy a wall-clock readout.

## D48 — a channel's own volume is a factor in the published volume, not only in what is played

The published volume is not the envelope's output. `libxmp`'s `process_volume`
ends with one shift of eighteen that folds three factors together:

```c
finalvol = (uint32)(vol_envelope * p->gvol * xc->mastervol /
        m->gvolbase * ((int)finalvol * 0x40 / m->volbase)) >> 18;
xc->info_finalvol = TEST_NOTE(NOTE_SAMPLE_END) ? 0 : finalvol;
```

`xc->mastervol` is the channel's *own* volume — `reset_channels` sets it from the
module's channel table (`mod->xxc[i].vol`, which the packer already writes as the
`:channels` region's second field, beside the pan) and IT's `Mxx` (`FX_TRK_VOL`)
moves it. Our chain folded the first two factors but not that one, and for a
module whose channel table says 16 rather than 64 that is a factor of four: the
reference published `16` where we published `64`, for a voice whose period and
position agreed to the tick.

It is a factor in what is *played* too — `libxmp_virt_setvol(ctx, chn,
finalvol)` takes the same number — so the fix is in the chain, not in the
reporting: `:voices.channel-volume`, initialised from the channel table and moved
by `Mxx`, multiplies the published volume and therefore the mixer's gain as well.

**Why the last shift moves.** Our chain is `(envelope * faded) >> 12` where the
reference's is `>> 18`: the two extra factors are the module's global volume and
its channel volume, and both are folded here. The reference divides by
`m->volbase`, which every loader of every format this reader has sets to `0x40`,
so the shift by six more *is* the `/ 64` — a constant the code would otherwise
have to state and could get wrong.

**Two modules, and one measurement.** `G00_nosuck.it` and `L00_nosuck.it`, which
is what a channel table of 16 looks like; and the measurement that named it was a
probe printing `xc->mastervol` and `m->volbase` beside the published volume,
after reading the chain twice and guessing wrong both times.

## D49 — FT2's key-off cuts an envelope-less voice and always starts the fade

The note column's key-off is the same marker in every reader and means different
things in two of them. Both ask the envelope whether the voice sits on a sustain
point that is not also a loop, and escape it (`NOTE_SUSEXIT`) or release it
(`NOTE_ENV_RELEASE`) accordingly. FT2 asks first whether there is an envelope to
release *at all*: an instrument with none has no release state to enter, so the
voice's volume is cut to zero there and then — and it begins the fade-out on
*every* key-off, not only on a released one.

A key-off in FT2 is therefore loud where the other readers are quiet: the fade
and the envelope go on doing whatever they were doing after the note's volume
has already gone to zero, which is what `ft2_note_off_fade.xm` measures and what
took `NoteOff` fixtures from 40 to 64 in one line.

## D50 — the note's own state is the *row's instrument's* business

We reset the fade-out, the release flags and the envelopes on every note. The
reference resets them on the row's **instrument**: `if (e->ins)` in the MOD, S3M
and FT2 readers, and a `check_fadeout` decision in IT's. So a row with a note and
no instrument number keeps the fade it had — which is why such a note sounds
quieter than the one before it, the envelope not being restarted either, only the
key and the sample. FT2 goes further and asks it per *row* rather than per note,
resetting on an instrument-only row too (it reads the instrument's defaults
there even though it plays nothing), and on a *delayed* row as well.

The two cases are one predicate over four inputs (reader, instrument, note,
delay), which is why `reset-row-state` exists and why FT2 calls it from
`apply-event` and every other reader from `trigger`.

## D51 — FT2 drops a `Kxx` that outlasts the row that armed it

`Kxx` arms a countdown that `play_channel` walks one tick at a time. In FT2 the
key-off only happens if the countdown reaches zero *inside* the row that armed
it: `delayed_keyoff` compares the frame counter — which by then has counted `xx`
frames since the row began — against the row's length and breaks when it has
reached it. `ft2_kxx.xm` is that fixture, and its `K02` at speed 2 is exactly the
boundary case.

Our countdown reaches zero on frame `fxp` of the arming row, so the comparison is
`fxp >= speed` — and not arming the countdown at all is indistinguishable from
arming one that is ignored, because a key-off that is dropped never did anything
else.

## D52 — the sample's sustain loop ends with the note's release (and a retraction)

`NOTE_RELEASE` is not one flag but two: `NOTE_ENV_RELEASE | NOTE_SAMPLE_RELEASE`.
The first releases the volume envelope, the second the sample's *sustain* range,
which then gives way to the sample's own loop. Every key-off that releases a note
sets both, in one instruction, and `play_channel` hands the second to the mixer
every tick (`libxmp_virt_release(ctx, chn, TEST_NOTE(NOTE_SAMPLE_RELEASE))`),
which is what takes the voice out of `sus`/`sue` and into `lps`/`lpe` on the
loop's next turn.

We modelled the bit — `process-volume` already read it — but never *set* it, so a
released voice stayed in its sustain range for the whole note. `read-sample` said
so outright: *"`NOTE_SAMPLE_RELEASE` — the only thing that sets it — is never set
anywhere in the reference, so the gate is always open"*, and a sample with a
sustain loop therefore ignored its main loop for the whole note.

**That claim is retracted.** Nothing sets that bit *alone*, which is what the
sentence must have been trying to say; it is set as half of `NOTE_RELEASE` by
every key-off in every reader. The fixture that measures it is
`portamento_sustain.it`, whose "beep" sample has both loops — a sustain range of
eight samples inside a main loop of sixteen — and which therefore looped eight
where the reference loops sixteen.

**IT re-enters the sustain on the next note.** `read_event_it` clears the bit
when `reset_susloop && ev.note`, so a key-off's release lasts only until a note
arrives, and never across a tone portamento — which is why `trigger` clears it
(before the sample is read, since that is where the loop is chosen) and
`reset-row-state` does not.

**Where ours switches.** The reference switches inside the mixer, on the loop's
next turn, and repositions there. Here the loop is a voice *field*, so the header
is simply read again — at the key-off that releases it, and, for a voice whose
loop is still a sustain range while the release bit is set, once a tick. The two
differ only by where within the loop the switch lands, which the two fixtures
that measure it cannot see.

## D53 — the tone portamento has three readers, and FT2 is the one with opinions

The double tone portamento — a `3xx`/`5xy` in the effect column *and* a tone
portamento in the volume column — is three separate rules, and only the third
is about the rate at all.

**The volume column counts.** `IS_TONEPORTA(ev.fxt) || IS_TONEPORTA(ev.f2t)`:
our test only looked at the effect column, so a row whose tone portamento was in
the volume column of a channel with an empty effect column read as an *ordinary
note* — and ordinary notes trigger, which jumps the voice to the target period
and overwrites the key instead of sliding towards it. `ft2_double_toneporta.xm`
is written with one channel of each kind, and the second channel is what showed
it.

**`5xy` reads the memory, `3xx` writes it.** `fx_tone_vslide` uses
`EFFECT_MEMORY_GET` — the parameter's two nibbles are the *volume slide*, and the
tone portamento slides at whatever rate the last `3xx` (or the volume column) left
in the memory. `3xx` uses `EFFECT_MEMORY`, which stores the parameter on the way
in. Both share `recall-porta` here, so `5xy` passes it a zero.

**FT2's `3xx` yields to the volume column.** With `3xx` in the effect column and
a tone portamento in the volume column, FT2 reads the effect column's parameter
as *none* before processing either, so the volume column — applied first — has
already put its rate in the memory and the effect column recalls it. That is
`effect-fxp` in `apply-event`, and it is the one place the readers differ: the
volume column is processed first for FT2 and last for IT, and IT has no such
rule.

## D54 — a cut is not a reset, and FT2's note path patches the channel itself

`libxmp_virt_resetchannel` resets the *mixer voice*, not the channel: after a cut
the frame info still reports the instrument and the sample the channel was
playing. The `-1`-for-none pair comes from somewhere else entirely —
`read_event_ft2`'s note path, which writes `xc->ins` and `xc->smp` *before* it
looks for a subinstrument, and therefore also when the note is one the reader
goes on to ignore:

```c
xc->key = key - 1;
xc->ins = IS_VALID_INSTRUMENT(ins - 1) ? ins - 1 : -1;
xc->smp = IS_VALID_SAMPLE(smp) ? smp : -1;
```

Both are published as `unsigned char`, so a note through an instrument the module
does not have reports 255 in both columns rather than the pair the channel last
played. That is `ft2_note_patch` (before the row's effects, since the note path
runs before them), and `ft2_double_toneporta.xm`'s row 2 — a note through
instrument 128 — is what measures it.

**Retraction.** I first put this clearing on the *cut* paths instead — every
`resetchannel` site — and the corpus said no emphatically: 80 identical fell to
63, because a cut in a MOD or an IT leaves `xc->ins` exactly where it was, and
seventeen modules had been relying on it.

## D55 — an escape from a sustain loop becomes a release a tick later

`play_channel`'s last act, after every volume and pitch stage and immediately
before it records `info_position`:

```c
if (TEST_NOTE(NOTE_SUSEXIT)) {
	SET_NOTE(NOTE_ENV_RELEASE);
}
```

A key-off that lands *on* a sustain point escapes the loop rather than releasing
the note, and the escape bit is what the envelope stage reads — but the escape
does not become a *release* until the end of that tick. `process-volume` has
already run by then, so the release is felt from the next tick on: the reference's
`NoteOff_nosuck.it` still publishes 64 at the key-off tick and begins descending
one tick later, and we sat at 64 forever because `releasing` looks for the
release bit and only the escape bit had ever been set.

The distinction survives in `reset-row-state`, which clears both (1155 is
`NOTE_FADEOUT | NOTE_RELEASE | NOTE_SUSEXIT`), and in the fact that this sets the
release bit *alone* — never `NOTE_SAMPLE_RELEASE` with it (D52).

## D56 — `Dxy`'s three readings, and the S3M one that is not a slide at all

`fx_volslide` ends with a reading our kernel did not have. A parameter with a
`0xf` nibble *anywhere* in it is promoted to a **fine** slide under
`QUIRK_FINEFX` — which every S3M and every IT has — so `D0F` slides fifteen on
the row's first tick and then holds, instead of sliding fifteen a tick forever.
`pattern_loop_st301.s3m` is a one-row pattern loop around exactly that, and the
difference is visible as a volume that is one tick behind for the whole module.

The same function picks its nibble by quirk: `QUIRK_VOLPDN` gives the *down* half
priority and only falls back to the up half when it is zero, where the default
gives the up half priority. A module with it is one whose tracker wrote `D7` for
"down by 7" where a MOD writes "up by 7".

**Which tick a slide lands on is a quirk, not a constant.** `QUIRK_VSALL`
(`:vol-in-all`) moves the plain slides into the row's first tick as well. Both
branches are independent `if`s in the reference, so a module with it runs the
fine and the plain slide on the same tick — which is why the restructure here is
two `if`s and not an either/or. And the guard is on the *row's* frame counter,
which `update_volume` reads after the row has been read and reset, so a
`QUIRK_VSALL` module is one where a slide at the start of a row is heard at all.

**How this one was found.** Not by reading. The reference slid on the first tick
of a row while its own quirk word — printed by a probe — said `VSALL 0`. The
answer came from instrumenting a *copy* of libxmp (the source tree is mounted
read-only): a print inside `update_volume` showed `fslide -15, fine_vols 1`
where I had assumed `VOL_SLIDE`. The lesson is the one this whole comparison
keeps teaching: print the state, then read the code that produced it.

## D57 — the tremor has two state machines, and FT2's is the stranger one

`tremor_ft2` and `tremor_s3m` share the arithmetic and differ in four places,
each of which a fixture measures.

**The counter only moves while the effect is running** — but FT2's *cut test* is
outside that guard:

```c
	if (TEST(TREMOR) && p->frame != 0) { ...advance the counter... }
	if ((xc->tremor.count & (TREMOR_ON | TREMOR_SUPPRESS)) == 0) {
		finalvol = 0;
	}
```

so a tremor that has counted itself out silences the channel *until a note or a
volume sets one of those two bits again*. That is the whole of
`ft2_tremor_reset.xm`.

**FT2 leaves the counter alone on the row's first tick** (`p->frame != 0`, which
is the row's own frame counter, not `% speed`); the other readers advance it
every tick.

**`TREMOR_SUPPRESS` is FT2's fourth state.** A note *assigns* it to the counter
and a row that sets a volume *ors* it in, and an advance clears it — so a voice
that has just begun sounds even with the counter at zero. `TREMOR_ON` and
`TREMOR_SUPPRESS` are bits 7 and 6 of the counter's own byte, which is why this
needs no new field.

**A zero tremor half stays zero in FT2** and becomes one everywhere else
(`fx_tremor`), so an `I0y` in an XM has a half that never turns off.

Two modules are still open here — `ft2_tremor_delay.xm` reaches the right volumes
one tick early, and `ft2_tremor_reset.xm` only late in the module when a delay is
involved — and the instrument's own name is the specification I have not finished
implementing: *"ED2 and ED3 reveal tremor from a previous line doesn't update on
pre-delay ticks."*

## D58 — FT2's row read clears the tremor, and a delayed row re-parks its counter

Two lines of `player.c`, and they close the two fixtures D57 left open.

**`read_row` clears the tremor flag on every FT2 row**, delayed or not —
`RESET(TREMOR)`, before `check_delay` has even decided whether the row is
deferred. That flag is what `tremor_ft2`'s advance guard tests, so a delayed
row's *pre-delay* ticks keep the counter of the row before them and do not move
it, which is the premise of `ft2_tremor_delay.xm`. Our `reset-row` clears the
whole flag word, but it lives in `apply-event`, and a deferred row does not reach
`apply-event` until its delay tick. `read-channel` now clears the one flag at the
row read (a new `clear-flag`, `libxmp`'s `RESET`), which is where `read_row`
does it.

**`read_event_ft2` ends its instrument/delay block by parking the counter on
`TREMOR_SUPPRESS`** — `xc->tremor.count = TREMOR_SUPPRESS`, under the comment
"Tremor count resets with fadeout" — for any row that names an instrument other
than a key-off *or is delayed*. We already did this for a real note
(`ft2-note-patch`), which misses `ft2_tremor_delay.xm`'s delayed key-off rows:
that row applies at its delay tick, names no note, and would otherwise leave the
counter exactly where it was. The condition is copied with it.

**Evidence.** Both modules go from `9` and `7` `vol` diffs to **identical** on the
same 40-tick, 4 kHz comparison. The corpus goes from 92 to **94 identical / 56
differing / 20 refused** with no other module changing (the batch report differs
only by the two lines that disappear), and `(omkamra.xmp.tests/run-jvm)` stays
green at `175 tests, 2777 assertions, 0 failures`. Both touched `.cljc` files
compile in the `:omkamra.xmp` browser build (`171 files, 17 compiled, 0
warnings`), so R8 is satisfied for the change.

## D59 — an LFO's shape is the reader's, not a constant

`libxmp_lfo_get` dispatches on `m->read_event_type` as well as on the waveform,
and only for two cases, both of which are per-format *shapes*:

* **the square.** An S3M's or an IT's is `255 / 0` (`get_lfo_st3`, which IT
  shares); a MOD's and an FT2's is `255 / -255` (`get_lfo_mod`).
* **the ramp, and only a vibrato's.** FT2's vibrato ramp (OpenMPT's
  `VibratoWaveforms.xm`: *"the vibrato's 'ramp down' table is upside down"*) is
  the MOD ramp with a half-turn of phase and `8i - 255`; its *tremolo* keeps the
  MOD ramp (`OpenMPT does not process the ramp down waveform like
  Fasttracker 2`, `TremoloWaveforms.xm`).

Our `lfo-modulation` had the MOD shape for every reader and every oscillator.
It now takes the reader and an `is-vibrato` flag and transcribes the three
tables. **Evidence:** `openmpt/xm/VibratoWaveforms.xm` and `TremoloWaveforms.xm`
(both from libxmp's own tests, not in the corpus) are **identical** tick for
tick. The S3M/IT square is transcribed but has no fixture in hand — libxmp's own
suite does not test it either — so it is the one unmeasured corner of this
decision.

## D60 — an XM's ping-pong loop bit is independent of its forward bit

`xm_load.c` tests the two loop bits separately:

```c
xxs->flg |= xsh[j].type & XM_LOOP_FORWARD  ? XMP_SAMPLE_LOOP : 0;
xxs->flg |= xsh[j].type & XM_LOOP_PINGPONG ? XMP_SAMPLE_LOOP | XMP_SAMPLE_LOOP_BIDIR : 0;
```

so a sample whose type byte is `2` — ping-pong and *not* forward — is a loop.
Our `sample-bounds` required the forward bit before it would consider any loop,
which dropped exactly that sample. `bidi_sync.xm`'s second sample is one, which
is why that module diverged on one channel from its first tick while
`bidi_sync.it` was already identical. **Evidence:** `bidi_sync.xm` goes from 78
diffs to **identical**, a second XM module improves (90 → 88), and the corpus is
**95 identical / 56 differing / 19 refused**. `xm_test`'s loop test now pins the
ping-pong-only case.

## D61 — the packer preserves an out-of-range DCT

An IT instrument's duplicate-check *type* byte is not validated by `libxmp`: it
stores it and the player's comparisons against its four constants simply fail,
which is `:never`. The parser already says so (`duplicate-check-of`) and the
reference's own `it_note_delay_nna.it` carries a `4` — but `pack`'s `dct-codes`
had no `:never` entry, so packing that module threw "unknown code" and the whole
file was refused. The code is now preserved as a `4`, so the loader's answer
survives to the engine. The module loads; its NNA is D-next, below.

## D62 — IT's resonant filter is the voice's, with `filter.c`'s coefficients

P13c4's filter, in three places.

**The starting point is the instrument's**, read on a triggering note
(`read_event_it`'s note path, which a tone portamento never reaches): an
`ifc`/`ifr` byte at `0x80` or above sets `(byte - 0x80) * 2`, a lower one leaves
the previous value ("No change"); the envelope starts disabled (`0x100`), and
`can_disable = !is_toneporta`. A channel's cutoff starts at **`0xff`** — the
mixer's bypass (`player.c`: `filter.cutoff = 0xff` at channel init) — which is
not the zero a calloc would give and is the one number this decision cost.

**The effective pair is computed once a tick** at the tail of
`process_frequency`: the cutoff is scaled by the pitch envelope when that
envelope is a *filter* (`:filter`), clamped to `0xff`, and the coefficients are
set only while the filter is live (`cutoff < 254`, any resonance, or the note's
first tick). Once a cutoff of 255 meets no resonance the previous pair stands,
and the mixer's own bypass (`cutoff >= 0xfe && resonance == 0`) reads it.

**The coefficients are `libxmp_filter_setup` exactly**, as floats: this mixer is
f32, so the ratios libxmp scales by `1 << 22` are the whole of it, and
`filter.c`'s 128-entry resonance table is its own comment's formula
(`pow(10, -3i/320)`) computed rather than carried. Verified directly against
`libxmp_filter_setup` with a six-case probe (255/0, 192/120, 255/120, 0/0,
127/0, 254/0) — all six agree to the printed digits.

**The filter runs per frame per side, on the interpolated sample before the
gain**, with two poles of state per side and the reference's clamp (twice the
sample range). A mono sample runs the left side and mirrors its poles
(`SAVE_FILTER_MONO`).

**Evidence, and its limit.** `it_channel_filter.it`'s peak goes from 7936 to
**16384**, the reference's own — the filter is what the module's level was
missing. On the instrument-driven segment (rows 0–9, before the first macro)
correlation rises 0.9394 → 0.9429 and "beyond 1 LSB" falls 43390 → 35168. The
per-tick corpus is unchanged (the filter moves no period, volume or pan) and the
gate stays green. **But the fixture is mostly a MIDI *macro* test** — rows 10–30
are `Zxx` — and this engine does not yet execute macros, so the whole-module
correlation falls there and the module is **not yet a pass**. D63 is what closes
it.

## D63 — `Zxx`/`SFx`: the default macros, and the table a file may carry

`it_channel_filter.it`'s rows 10–30 carry `Zxx` (`0xbe`, `FX_MACRO`), so the
filter cannot be judged without them. The fortunate part is that the file
carries **no macro table** — that 4896-byte tail is read only when the IT header
sets `IT_MIDI_CONFIG` (`it_load.c`), and this file is 2832 bytes — so `libxmp`
runs its **defaults**, which is what the engine now has.

`FX_MACRO` sets `macro.val` and the `MIDI_MACRO` flag; `FX_MACRO_SET` selects a
parameter macro. `update_midi_macro` runs at the top of the tick — before every
`process_*`, and, as `play_channel` does it, before the voice-state guard — and
for a non-smooth macro on the row's first tick applies the default: a value of
`0x80..0x8f` is a resonance of `(val - 0x80) << 4`, and a value below `0x80`
under parameter macro 0 is a cutoff of `val << 1` (`apply_midi_macro_effect`
shifts again). A smooth macro (`ZBx`, `FX_MACROSMOOTH`) slides to its target.

**A file that *does* carry the table is still a gap.** `load_it_midi_config`
reads 9×32 skipped + 16×32 `SFx` + 128×32 `Zxx` bytes as NUL-terminated
strings, and `execute_midi_macro` walks one a nibble at a time (`midi_nibble`:
hex digits plus the live values `z`, `n`, `o`, `v`, `u`, `x`, `y`, …), applying
an `F0 F0 <0|1>` sequence to the filter. The default path is what the corpus
exercises; the table is written here so the next agent need not rediscover it.

## D64 — a loop's last frame interpolates into the loop's start

Our linear mixer's second tap read `pos + 1` whatever it was, so on the last
frame before a loop's end it read the frame *past* the loop. `libxmp` does not:
`set_sample_end` writes the loop start over the sample's epilogue (and, for a
bidirectional loop, the mirrored frame) for the duration of the mix, so its
interpolation crosses the wrap. On a short loop this is not a rounding detail:
`it_channel_filter.it`'s 32-frame loop wraps once every 184 output frames, and
the wrong tap made that one frame a step — which was the whole of its
whole-module difference once the filter was right. `next-value` now wraps the
second tap through the effective loop (the sample's own, or the sustain range a
release has left).

**Evidence.** `it_channel_filter.it`'s whole-module difference goes from RMS
1569 to **137** (beyond 1 LSB 122095 → **32445**, max 16935 → 2338).
`ft-bonus.mod` — the sharpest of the older snapshots — improves to a channel-0
RMS of 45 where the plan recorded 51. The per-tick corpus is unchanged
(`next-value` reads state and writes none), and the gate is green. The runs that
remained on `it_channel_filter.it` were a *separate* bug — the missing anticlick
discharge, D65 — and it too is present with the filter disabled entirely.

## D65 — a note keeps the one it replaces sounding for an eighth of a tick

`libxmp`'s `anticlick()` does two things when a note starts, and the kernel had
only one of them. The one it had is the gain ramp: the new note fades in from
silence over `ticksize / 8` frames, which `arm-gains` arms and `voice-gains`
walks. The one it did not is the *discharge*: `do_anticlick`, run at the head of
the tick, adds the voice's own last output sample — `vi->sleft`, saved at the
end of the previous tick — back into the buffer as a *squared* ramp
`sleft * (1 - (i+1)/count)^2`, so the note being replaced keeps sounding while
the new one rises under it.

Without it a retrigger cut to silence where the reference held a decaying tail.
`it_channel_filter.it` is the fixture that named it: the same note (`n61`) plays
on every even row, so every retrigger was a 454–468-frame run of difference —
the fifteen largest runs, and the whole of the file's error once the filter was
right. With the discharge those runs are gone and the whole-module difference
falls from RMS **137.40 to 2.40** and max **2338 to 35**. The larger fixture —
`ft-bonus.mod` — improves too, its channel-0 RMS from 45 to 34.

The tail is saved per side (`:last-left`/`:last-right`, the *gained* sample:
`libxmp`'s `sleft` is its mixer's own contribution, not the discharge added
beside it) and discharged by a countdown `arm-gains` starts from the tick's own
length, so `voice-gains` writes one frame of it. Decay from `(1-(i+1)/count)` is
the reference's `stepmul` ramp; the two agree to well under a 16-bit LSB.

## D66 — an opt-in faithful mixer: the two stages it must reproduce

The residual on `it_channel_filter.it` is `libxmp`'s mixer quantization, and it
is now named — in **two stages, both integer, neither needing a change to
`omkamra.dsp`**.

**The gain ramp is the larger one.** `libxmp`'s per-frame gain is `old_vl >> 8`,
where `old_vl` accumulates `delta_l = (vol_l - old_vl) / rampsize` (integer
division) once a frame and `rampsize = ticksize >> 3`. This kernel ramps a
*float* linearly instead. The difference is a sawtooth whose period is
`1 / frac(delta_l / 256)`: for the fixture's first tick `delta_l = 280`, so
`1 / frac(280/256) = 10.67` frames — exactly the period the whole-module diff
shows. Written faithfully — an integer `gain-old`/`gain-acc`/`gain-delta` per
side, the frame's gain `(gain-acc >> 8) / 2048`, a note or a `setvol(0)` setting
`gain-old` to zero — the difference falls from RMS **2.40 to 1.93** and
beyond-1-LSB from 30516 to **19943**. Stepping the compiled kernel one frame at
a time then reads its float output: it tracks `libxmp`'s `buf32 / 2048` to
**0.017** over the first 40 frames, *the resonant filter included*. So the filter
— the piece suspected of needing an `int64` — is not on this path at all.

**A loop's last frame is the smaller one, and is now understood.** Six-frame
deviations every ~184 frames (one 32-frame loop at `step = 0.174`), 4–12 units,
each with the position at `loop-end - 1` — where the sample's end-to-start jump
(`sample[31] → sample[0]`, x256) amplifies a *fraction* of a sample of position
error. `next-value` already wraps the second tap there (D64, which removed the
1569-RMS error). The error is `libxmp`'s position, which is *two* things at once:
a `double vi->pos`, re-derived at every chunk (a chunk ends at the loop end)
into `pos = (int)vi->pos` and `frac = (int)(65536 * (vi->pos - (int)vi->pos))`,
and then, *within* the chunk, a 16-bit fixed-point accumulation
(`frac += step`, `UPDATE_POS`) whose step is `(int)(step * 65536)`. So the
position is exact only at chunk boundaries and drifts from the double by up to
the chunk's length times the step's 1/65536 truncation. Our accumulator is an
exact f32 and so drifts not at all, and the two agree except at a loop's last
frame. Quantizing the step *alone* makes it worse (RMS 107), because it lets the
truncation accumulate across the whole tick instead of resetting at each loop —
which is the measurement that shows the chunking is the mechanism, not the step.

A third candidate was measured and dismissed: the host's float-to-int16
conversion. `downmix_int_16bit` truncates (`>> shift`); the harness rounds. Using
`Math/floor` instead moves the file only from RMS 2.40 to 2.36 — so the
conversion is not the residual either.

**What a `:xmp-compatible` flag would cost.** The *paths* are int32, but the
*selection* is the open question, because `dsp/defn` captures a body as data —
"DSP bodies are never executed as ordinary Clojure expressions" — and
`dsp/compile`'s `CompilerOptions` is `:closed`. There is therefore no place to
read a Clojure flag from inside the kernel. Three ways out, none needing an
`omkamra.dsp` change: **(a)** a *runtime* flag — a data region (or `player`
field) the mixer branches on, which matches "a global flag" but costs a
per-frame branch; **(b)** a *macro-generated* body — a `defkernel`-style macro
emitting both variants with the faithful call sites, one body but cascading into
`mixer.cljc`'s internal calls (`voice-frame` -> `advance-voice`/`next-value`);
**(c)** `with-redefs` around `dsp/compile`, rebinding the mixer leaves so the
linker resolves the faithful descriptors — least code, most fragile.

The default stays ideal float; the flag is worth adding once the selection is
chosen.

## D67 — a generated kernel: one body, one `dsp/defn` per config

The `:xmp-compatible` mixer needed a *compile-time* switch, and a DSP body is
captured as data — "DSP bodies are never executed as ordinary Clojure
expressions" — so it cannot consult a Clojure flag, and `dsp/compile`'s options
are `:closed`. The answer is to make the choice at *expansion* time.

`omkamra.xmp.gen/defplayer-variants` takes a seq of `[suffix config]` and one
`(dsp/defn ...)` body and emits one `dsp/defn` per config: the definition is
renamed by the suffix and the names the config selects are rewritten
(`mixer-leaves`), everything else shared. `omkamra.xmp.kernel` then defines
`kernel` (`{:mixer :ideal}`) and `kernel-faithful` (`{:mixer :faithful}`) from
one written body, and `instance/kernel` compiles whichever a caller asks for —
no runtime branch anywhere.

It lives in its own namespace because a ClojureScript build expands the macro
from *Clojure*: a `.cljc` file cannot use its own `#?(:clj ...)` macro, and the
`cljs` build reports "Can't take value of macro" when the macro is defined in
the same file that uses it. A clj-kondo hook (`.clj-kondo/hooks/xmp.clj`)
teaches the linter the names the macro defines.

**Measured.** `it_channel_filter.it` through the generated kernel is
byte-identical in `:ideal` to the pre-generator kernel (RMS 2.40, beyond-1-LSB
30516) and reproduces the faithful gain in `:faithful` (RMS 1.93 / 19943). The
gate is green at 175/2779, the browser build is clean, and lint and format pass.

**The cost.** Wrapping the ~480-line body in a macro call reindents it — about
250 lines of whitespace in this first change. That is a one-time price of the
shape. The alternative, if it is unwelcome, is a *function* that transforms the
captured descriptor (`:body` and `:dsp/dependencies`) rather than a generating
macro, at the price of reaching into DSP internals.

**Where this points.** The config is the natural home for the *format* dispatch
that is runtime data today: `:header`'s reader slot and `:quirks` are read about
thirty times across `voices` and `sequencer`. A config per module-type /
tracker-type would turn those reads into compile-time structure, which is what
this first slice opens.

## D68 — The config is a `:data` region, not a kernel per format

D67's closing paragraph pointed at a config per module-type / tracker-type. That
does not scale, and the reason is arithmetic rather than taste: the choices are
*independent*, so the artifact count is a product — formats × tracker-types ×
mixer modes — not a sum. Each variant is another artifact to build, ship, gate
and validate.

**Measured, before choosing.** `dsp/compile` of the player kernel costs
2799/2822/2779/2855 ms for `:jvm` and 2007 ms for `:interpreter` (which is close
to the lowering alone, that target's emit being trivial), while `macroexpand`ing
one `dsp/defn` costs **0.7 ms**. So *how* a variant is materialised — by a macro,
`eval`, SCI, or a walk over the captured descriptor — is 0.02% of the cost. The
compiler is the cost.

**And the compiler cannot move to the client.** `omkamra.dsp.compiler` is portable
and "a browser can compile a descriptor to a kernel itself", but P14's gate is
explicit: no `malli`, `squint.compiler` or `wabt` in the player or worklet
bundles. The JS emitter needs squint and the Wasm emitter needs wabt, so the
shipping player loads precompiled artifacts whatever is decided here. Runtime
generation can only ever be a JVM-side (dev, harness) capability.

**The mechanism already exists, and it is `:data`.** P1's Ext 1 added what a
config needs and nothing more: named host-uploaded typed regions the body reads,
outside compile-time `:state`, *surviving `reset()`*, with `data-load` /
`data-store` / `data-length` in the language and `kernel.setBuffer` on JS. So the
input-side mirror of P3's telemetry slots (Ext 5) is already here — `:telemetry`
is the host-*readable* half, added later and for scalars; `:controls` is the
per-instance parameter form, delivered as the `:lanes` / `:shared` regions. A
config is a `:data` table, or a set of controls. Closing this for the player
needs no `omkamra.dsp` change at all.

**The distinction that draws the line.** A telemetry slot and a control are both
*places*; a config is a *fact*. A control can be **read** — one load, and a branch
if you compare it — but it cannot **remove code**, and only removing code makes a
per-variant kernel worth its 2.9 s. So:

- a quirk that is *compared* → `:data` or `:controls`, one kernel for every
  format, at no cost on the hot path if the read is not there;
- a fork whose *arithmetic differs*, inside the frame loop → the D67 generator.

**Where the reads actually are** (checked, because the line depends on it). The
per-frame path — `mixer/voice-frame` (through `next-value`, `advance-voice`,
`filter-side`) and `mixer/voice-gains` — reads **only voice fields**, with exactly
two module-level constants in the whole player: `(:quirks player)`'s IT-filter
bit in `filter-on?` and `(:bidir-adjust player)` in `next-value`. Everything else
is per-tick, per-row or per-note: 11 of `sequencer.cljc`'s 15 header/quirk reads
are in `frames-per-tick` (once per tick), and `step-of` — the one header read
that looked hot — is called once per note, from `voices.cljc:206`, not per frame.
So the format dispatch is **not** in the hot path, while the mixer mode is.

**Where this leaves the shape.** The kernel no longer varies with the format at
all. `omkamra.xmp.tests.instance`'s "one kernel per target" gains the half it was
missing — "one config per module" — supplied by the module upload, which is what
its own docstring already asserts: "The kernel's *source* does not depend on the
module either: only its data regions do."

D67 is **not** superseded: generating the mixer variant from one written body is
still the decision, and `:ideal` / `:faithful` are still two artifacts. This
narrows D67's closing paragraph, the part that read as a config per format.

**If this has to change.** A second per-frame fork whose arithmetic differs would
cost ×2 and 2.9 s per artifact. That is the moment to measure the lowering/emit
split properly: if variants differ only in one leaf, an IR-level substitution
after linking could beat re-lowering a whole body.

## D69 — The kernel's config is read once, into named questions

D68 settled *where* the player's config lives — a host-uploaded region, not a
kernel per format. This is the shape that config takes inside the kernel, and the
invariant that keeps it there.

**`sequencer/begin!` is the kernel's only reader of the header region.** Every
fact the engine needs from the module is copied into the player record there and
read by name everywhere else: `grep -rn 'data-load :header' src/` returns
`begin!` and nothing else. `begin!`'s docstring already said the read has to
happen at runtime, because a process's own `:init` values are compile-time
literals. A single home is what makes the *set* of facts the kernel knows about a
module enumerable — it is the player record's field list.

**The questions are named; the encoding stays in the header.** The header packs
`omkamra.xmp.module`'s `:read-event-type` as a number (`0` `:mod`, `1` `:ft2`,
`2` `:st3`, `3` `:it`, `4` `:med`) and its quirks as a bit mask. Both are compact
forms the packer chooses and the kernel should not know: it asks
`(:reader-it player)`. `begin!` is the one place that compares an encoded value, so
a layout change is an edit there instead of a sweep.

**Why it was worth doing.** Before, `:read-event-type` was read from the region in
**25 places across 17 functions**, as `(= 1 (data-load :header 3))` and `(= 3 …)`,
with the mapping from `1`/`3` to FT2/IT written nowhere. Three of those sites
already hoisted it into a local named `reader`, and the `:quirks` sites bind
`protracker` the same way — so this was the one fact not following the codebase's
own convention. It is now four boolean fields (`:reader-mod`, `:reader-ft2`,
`:reader-st3`, `:reader-it`) resolved once. Three further reads moved with it for
the same reason: `:instrument-count` and `:sample-count` became named fields, and
one `:flags` read that went to the region while three others used `(:flags player)`
was made to agree with them.

**Verified inert, which is the only thing that makes a diff like this worth its
risk.** 151 playable modules rendered tick-by-tick before and after are
byte-identical. Getting to that measurement took two corrections, both now
`XMP-T11`: the first baseline was *stale* and five fixtures read as regressions,
and an empty diff from a *reloaded* JVM
cannot tell "inert" from "never loaded". So the baseline comes from the same tree
and the decisive run is from a fresh JVM, with positive evidence the change is live
(`:reader-ft2` in the ABI, which HEAD did not have).

**Extended to the quirks in the same change.** The 19 `(bit-and (:quirks player)
<bit>)` reads used 11 distinct bits (not the 12 first recorded here), and they
take the same pattern: the header keeps the mask, `begin!` resolves it, and the
player record carries eleven named booleans — `:quirk-env-fade` through
`:quirk-arpeggio-mem`, named after `omkamra.xmp.module/quirks`' keywords. The
`:quirks` *field* is gone rather than kept beside them, for the same reason the
raw reader value never entered the state: two representations of one fact is the
drift this removes.

**And the encodings are now bound, not merely written down.** The numbers in
`begin!` are `module/event-types`' indices and `module/quirks`' bits, and a DSP
body cannot call the functions that produce them, so the two can drift silently.
Both layout tables claimed "`kernel_test` binds every one of them back to the
layout" and nothing did. There is a test now
(`the-kernel-reads-the-modules-answers-where-the-model-puts-them`): it packs a
module carrying each reader and each quirk, plays the one frame `begin!` needs,
and reads the named questions back — with a cross-check that each sets *only* its
own field, which is what catches a wrong ordinal rather than just a missing one.
It was shown to fail (R5) by giving `:ft2` the `:st3` ordinal and `:protracker`
the wrong bit: three assertions, naming both.

## D70 — Surround is a per-voice flag, and its sides are a difference

P13c4's *spatial* item, measured before it was written: `mutepan.it` differs from
the reference in 1456 channel-ticks over the whole module, every one of them a
`pan`, and the ones on a *playing* channel are ours `255` against the reference's
`128`.

**What the reference does.** A surround channel is not panned. `libxmp`'s mixer
takes the two sides as a *difference* — `vol_l = vol * 0x80`, `vol_r = -vol *
0x80` — and `update_pan` publishes a centred pan for it (`finalpan = 0`, before
the `+0x80` the published column adds), so it reads as centred however it is
otherwise panned. `vi->pan == PAN_SURROUND` is the sentinel the mixer tests, and
**two** things get a channel there: an IT file's channel pan of 100, which the
loader keeps as the `:surround` *channel flag* rather than a pan, and the `S9x`
effect (`FX_SURROUND`, `0x8d`), whose parameter *is* the flag.

**What we had.** Nothing. The effect code was a no-op, and the packed channel
region's `:flags` field — packed since P7, and the only place a channel default's
mute/surround/split bits live — was never read by the kernel at all. That is why
`mutepan.it`'s surround channels published the pan they carry (`255`) instead of
the centred one they behave as.

**The shape.** One `:surround` boolean on the voice, set from the channel flag in
`begin!` and by `0x8d` in `apply-effect`; `process-pan` publishes 0 for it; and
`target-gain` gives its two sides `128` and `-128` where the normal path gives
`128 ∓ pan`. No new region and no new form — the flag was already packed.

**Verified.** `mutepan.it` is `identical` for 800 ticks (the whole module) where
it differed in 1456 columns, and the other three open P13c4 fixtures are
unchanged (2401 / 566 / 224). The 40-tick corpus is byte-identical to HEAD, so no
other module moves. The audio agrees: the right channel's correlation against the
reference rises **0.38 → 0.71**, which is the phase fix — the two sides were the
thing that was wrong.

**And the 2× that was left here is now solved** — see D71. Reverting this change
was how it was shown to be pre-existing (`0.5005` against `0.5000`), and it was
neither the module's volume settings (all identity) nor a mixer-level cause: it was
the module's own channel *mute*, which the reference applies in
`libxmp_virt_setvol` rather than in its mixer, and which we never read. With it in,
`mutepan.it` is `ours / ref` 1.0000 with correlation 0.999, so this decision's
centred-pan rule was the second of two independent bugs on one module.

## D71 — A muted channel is silent in the mix and unchanged in the columns

D70 closed with an unexplained 2× on `mutepan.it` whose volume settings were all
identity. The cause is one flag: **the module's own channel mute**, packed since
P7 and never read by the kernel.

**Where the reference applies it, which is not where it looked.** `XMP_CHANNEL_MUTE`
is set by the loader and copied into `p->channel_mute[]` when the player starts,
and the *mixer* never reads it — a search of `mixer.c` finds nothing, which is why
this reads like a host-facing flag for a UI. It is applied one layer up, in
`libxmp_virt_setvol` (`virtual.c:318`): every voice volume change in the engine
goes through that function, and a track voice whose root channel is muted has
`vol = 0` before the target volume is set.

**So it is a rendering fact and not a published one.** A channel's published
volume is `xc->info.vol`, which mute never touches — which is why the corpus never
moved: our columns already agreed and only the audio disagreed. A comparison that
reads a player's columns cannot see this class of bug at all; the WAV diff is what
found it, and this is the reason the phase keeps that tool.

**The shape.** One `:mute` boolean on the voice, taken from the same packed channel
flag word `:surround` comes from (bit 0 rather than bit 1), and `target-gain`
returns 0 for it. The gain ramp then slides to silence by the path it slides
anywhere, and the voice's own last output is 0, so its anticlick discharge is
silent too.

**Measured.** `mutepan.it`: `ours / ref` **2.0000 → 1.0000**, correlation
**0.705 → 0.999** on both channels, RMS 10145 → 7191 against the reference's 7198.
Every other module in a nine-module sample is unchanged to the digit, the 40-tick
corpus is byte-identical to the build without it, and the gate is green at
176/2936. **Reach: 10 of the corpus's 170 modules carry a muted channel**, so this
had been adding those channels' audio to ten renders, `storlek_10/11/16/17/20.it`
and four `pattern_loop_*` among them.

## D72 — NNA is three index tables, and our unified record is why one copy suffices

P13c4's last mechanism was carried in the handoff as "a small extension, *not* an
architecture change ... the only thing the language lacks is a whole-record
copy". That is right about the copy and wrong about the reason, and the
difference decides how big the work is.

**What libxmp actually does.** `libxmp_virt_setpatch` (`virtual.c:497`) does not
duplicate a voice. It re-links indices over three tables:

- `voice_array[]` — the mixer state: position, period, volume, pan, sample, loop,
  `act`, `key`;
- `virt_channel[]` — a track's or a virtual channel's mapping to a voice;
- `xc_data[]` — the *effect* state: envelopes, fadeout, per-row flags, indexed by
  the same virtual channel.

When a track takes a note while its voice is still `act`ing, a **fresh** voice is
allocated for the track — `alloc_voice` only assigns `chn`, `root` and the map —
and the *old* voice keeps its index and its mixer state, merely re-labelled to a
free virtual channel. **No mixer state is copied.**

**But one thing is.** `read_event.c:873`'s `copy_channel` is a real `memcpy`:
`xc_data[to] := xc_data[chn]`, so the NNA voice's new virtual channel inherits
the track's effect state and runs its own envelopes and fadeout from there. That
is the copy, and it sits one layer above the re-link — which is why a reading of
`virt_setpatch` alone concludes there is nothing to copy. (The assistant did
conclude that, once, this session.)

**Why it is a whole-record copy here.** libxmp copies only the channel half
because its halves live in different tables. Ours deliberately does not: the
`voices` record unifies `channel_data` and `mixer_voice`, on the reasoning
P13c recorded — "with one voice per channel they are the same thing". With the
halves unified, the half that moves *is* the record:

    voices[to] := voices[from]      ≡      copy_channel

so the missing primitive is exactly the `(copy-record! voices to voices from)`
the handoff named. And the unification is no longer merely tidy: a virtual voice
needs its own envelope state, and a unified record hands it that for free.

**Where this leaves the work.** The copy now exists as a language form —
`omkamra.dsp` D156, sugar over the per-leaf stores, no IR and no backend change,
green on all four targets. What remains is xmp-side and is all index management:
the pool reshape, `alloc_voice` and `free_voice`, the `setpatch` re-link, IT's
`check_dct`/DCA, and the ranges the row reader, the tick pass and the mixer
iterate.

**Two consequences worth naming before the work starts.** D71's mute rule must
key on the voice's `:root` rather than on its own index once virtual voices exist
— which is exactly what libxmp's `virt_setvol` does, so D71's field is the right
one and only its subject changes. And the published frame info keeps iterating
*tracks*: libxmp publishes `xc_data[i]` for `i < num_tracks`, so a virtual voice
is heard and not seen, as with the mute flag.

## D73 — the NNA state is one pool, one action and one owner; the track keeps its own record

D72 settled the copy. This settles the *data* the copy needs, and refines a
detail of D72's plan that only became visible once libxmp's own bookkeeping was
read closely.

**A refinement to D72's plan: no track→voice map, and the track keeps its own
record.** D72 read `libxmp_virt_setpatch` as "the old voice keeps its index and
is re-labelled to a free virtual channel, and the track gets a fresh voice",
and proposed mirroring that with a `virt_channel` region mapping a track to its
voice. It need not be mirrored. libxmp needs the map because its voices and its
channels are separate tables (`voice_array` against `xc_data`, joined by
`virt_channel[chn].map` and `voice_array[voc].chn`). Our record is both, on
purpose (D72): a track's voice *is* its channel, so the track can keep index `t`
for the whole module and the voices a replaced note leaves behind can live in
the pool's own range above the module's channels. Then:

- the row reader keeps addressing `voices[t]` (no resolution, no map);
- the tick pass, the frame mixer and `arm-gains` iterate `tracks + virtual`
  (D73's first half, already in);
- the *published* per-track values (`:row-pos` and everything a host reads) stay
  at index `t` for the whole module — which a re-labelled voice would have
  broken, since a host reads a frame info by *channel*;
- what the re-link moves is the old note's *state*, into a spare record, with
  one `copy-record!`.

**What the spare needs: `:act` and `:root`, and both are libxmp's own fields.**
`:act` is `vi->act` — the NNA action a voice will perform when the note it is
playing is replaced, *and* the status of one it already is, because
`DCA_CUT/OFF/FADE` are literally `NNA_CUT/OFF/FADE`. `:root` is `vi->root`, the
track a voice came from, and it is load-bearing in two places that only the
later reading showed: `check_dct` matches `vi->root == chn && vi->ins == ins`,
and `libxmp_virt_pastnote` walks the virtual channels looking for
`voice_array[voc].root == chn`. (`vi->chn` — the channel a voice reports as — has
no reader left in this shape; D72's plan listed it and it is not needed.)

**The semantics to implement, complete.** The note path, in `read_event.c`'s
order, and only for a format whose `QUIRK_VIRTUAL` is set:

1. `dct = sub->dct`; if the note does not play the voice's *current* sample,
   `setnna(chn, NNA_CUT)` and `dct = DCT_OFF`. (`setnna` writes the *current*
   voice's `act`; CUT is zero, so this is exactly "disable the NNA for this
   note" — it is what makes a tone portamento or a sample change cut the old
   note instead of keeping it, and it is the whole content of
   `portamento_nna_sample.it`'s first case.)
2. `check_dct` over the pool, for every voice with `root == chn && ins == ins`:
   `nna == CUT` → free the voice; otherwise set its `act = nna`, and then, when
   `dct` matches (`INST`, or `SMP` with the same sample, or `NOTE` with the same
   key): `NNA_OFF` with `DCA_FADE` → off; else `dca` if set; else free it.
3. The steal: if the track's voice has a non-zero `act`, allocate a spare from
   the pool, copy the track's record into it, set the spare's `:root` to the
   track, and let the *track's* record take the new note.
4. The new note's own `act = nna` for the next time it is replaced.

And the tick pass, per voice, which is where the action is actually *performed*
(`libxmp_virt_cstat`): a voice below the track count reports `VIRT_ACTIVE`
(0x100) — a track's voice is always playing, whatever its `act` says — and a
voice in the pool reports its own `act`. That `act` is then read by
`process_volume` as `DOENV_RELEASE = (NOTE_ENV_RELEASE || act == OFF)` and as
`NOTE_FADEOUT || act == FADE`, and on the row's *first* tick a pooled voice whose
`act` is CUT or whose instrument is invalid is reset outright. In our record that
is three flag writes at the top of `tick` (bits 2 and 1 of `:note-flags`, which
are `NOTE_RELEASE` and `NOTE_FADEOUT`) rather than an `act` parameter threaded
through six functions — the flags are per-voice state, the row cannot clear them
on a pooled voice because the row never addresses one, and `reset-row-state`
therefore leaves them alone.

The effects side is `FX_IT_INSTFUNC` (`S7x`): parameters 0-2 are past-note
cut/off/fade, which `pastnote(chn, act)` applies to every pooled voice whose
`:root` is the channel, and 3-6 set the *current* voice's `act` — i.e. the same
`setnna`.

**What is in so far.** The state and the ranges (D73's first half): `voices`
grew 64 → 192 records — `XMP_MAX_CHANNELS` + `SMIX_NUMVOC`, libxmp's own
`virt_channels` arithmetic — with `:act`, and the player gained the named
questions `:quirk-virtual` (bit 15) and `:virtual-voices` (128 or 0), read once
in `begin!` like every other header fact (D69). The tick pass, `arm-gains` and
the frame mixer iterate the live range; publishing stays per track. The kernel's
state is 28081 slots against 9327 — the predicted 3x — and every one of the 170
corpus modules dumps **byte-identically**, because with nothing re-linking yet
every pooled voice is inactive and skipped. Gate 176 tests / 2960 assertions.

## D74 — the NNA layer is live, and it is a WAV-level mechanism

D73 specified the mechanism; this is it, in the shape D73 settled.

**What is in.** `:root` on the voice (libxmp's `vi->root`), set for a module
channel and for a spare by the steal; `alloc-voice` (the pool's first inactive
voice), `free-voice` (silence, unroot, and arm the anticlick discharge, which is
what `resetvoice(voc, 1)` is), `set-nna`, `past-note`, `check-dct`; the steal and
the copy in `trigger`, guarded by `:quirk-virtual`; the action into
`:note-flags` in `tick` for a voice above the module's channels, with the row's
first-tick reset for a voice the module cut; and `S7x`'s seven parameters.

**It is live, and that had to be shown a different way than the columns.** Every
one of the 170 corpus modules dumps **byte-identically** with the layer in as
without it — 56 differing / 95 identical / 19 refused, unmoved — and that is not
a failure of the change: it is the same fact D71 found about the mute flag. A
frame info is filled from `xc_data[i]` (`player.c:2372`), the *module channel's*
effect state, and a stolen voice is not a module channel. So nothing the
reference publishes can see the layer at all. The check that can is the WAV, and
a direct instrument is what proved the steal fires: `it_note_delay_nna.it` has
one channel and its pool starts at index 1, and voice 1 is touched during
playback.

**Measured, A/B.** With the pool switched off (`:virtual-voices` forced to 0,
which disables the whole layer) and on, against libxmp's own render of the same
eight seconds:

| fixture | differing samples | max beyond 1 LSB | peak ours / ref |
|---|---|---|---|
| `it_note_delay_nna.it` | 28846 (7.51%) → **18572 (4.84%)** | 28318 → 17581 | 2048 → 6144 / 3584 |
| `portamento_nna_sample.it` | 338556 → 338501 | 337886 → 334743 | 5220 → **25700** / 25680 |

The second row is the plain result: `portamento_nna_sample.it` was rendering at a
*fifth* of the reference's level and now matches it to within 20 of 25680, because
the voices the notes left behind were the loud part and we were cutting them. The
first row is the honest one: the layer removes a third of the disagreement, but
overshoots — 6144 against the reference's 3584 — and the per-second RMS says
where (1558 1558 … against ours 1978 1555 …). Something is too loud in the first
second and only there, which is where the notes are.

**The release path is not it, and that took the reading of two functions to
settle.** `NOTE_ENV_RELEASE` is bit 1 — the bit this layer writes — and
`libxmp`'s `process_volume` starts the fade-out from a release in its own branch
(`fade = 1` when the envelope is off or loops), which `process-volume` here
already mirrors as `releasing` → `fading` (`:keyoff-fade`, from `jeff93.it`). The
flag reaches it and the branch agrees. **The leading suspect is the opposite of a
missing release: an extra voice kept**, which fits the symptom better than a
decay does — extra energy confined to where the notes change is what a voice the
reference cut and we kept looks like, and it raises the peak as well as the RMS.
`act` being non-zero where the reference's is not is the thing to check first.

## D75 — a note clears a pending delay, and that is what the fixture was for

`it_note_delay_nna.it` was carrying 224 column diffs that had nothing to do with
the NNA layer D74 built. They were one missing line.

**The file says it.** Its pattern 0 is two rows: row 0 plays `n61 i01`, row 1
plays `n73 i01` with `ED3` — a note delay of three ticks — and row 2 plays `n61`
again. With speed 2 the delayed event of row 1 is still counting when row 2's
note arrives, so it fires a tick or two later and plays a note that row has
already replaced. Our dumps showed exactly that: at tick 5 our channel 0 was on
note 72 where the reference stayed on 60.

**`libxmp` cancels it, and its comment names the fixture.** `read_event_it`'s note
block, before `setpatch`:

    /* Clear note delay before duplicating channels:
     * it_note_delay_nna.it */
    xc->delay = 0;

Two words in that comment are the whole mechanism: the clear comes *before* the
steal, because a delay that survived it would duplicate the channel it was
meant to play on. Ours had no equivalent, so the deferred event ran to its end.

**The shape.** One write in `trigger`, at the top of the note path and gated on
`:reader-it` — the clear is the IT reader's, not a shared step — setting the
voice's `:delay` to 0, which is what `run-delay` tests before reading anything.

**Measured.** `it_note_delay_nna.it` goes from 224 differing ticks to **0 — the
whole 800-tick render identical**. Across the 170-module corpus exactly **one**
module changes, that one, and the corpus against `libxmp` improves from 56
differing / 95 identical to **55 / 96**. Gate 176 tests / 2960 assertions.

**And a wrong turn worth recording.** I first compared the two dumps with `awk`
and printed columns 6, 10, 12 and 14 as `pos`, `note`, `smp` and `vol`; `smp` is
column 14 and `ins` is 12, so I was reading `ins` as `smp` and `smp` as `vol`,
and the ticks "agreed". `cmp3.py` was right and I was wrong. Parsing the columns
in two places is the hazard; the harness exists so there is only one.

## D76 — `portamento_nna_sample.it` is IT's tone portamento with an instrument change

The handoff said this module's diffs looked like *publishing*, on the strength of
688 note and 688 sample diffs against 40 period diffs. That was half right and
the wrong half was the useful one: it is real playback, and the pattern data says
so.

**The row.** Pattern 0, channel 0, row 9 — the first tick that differs — is
`[56 2 0 0 0 3 255 0]`: a note, an instrument, and `3xx` (tone portamento). So it
is a *tone portamento with an instrument change*, which is what the module is
named for. (It took a direct read of the pattern to see it: `/tmp/patdump`
truncates this module's pattern to its first two rows, so the row looked empty
and I spent a while on the wrong question. Our own parse prints every row.)

**What libxmp does with it.** `read_event_it`'s note block runs for a valid note
whatever effect the row carries, and it *first* sets the key —

    xc->key = --key;

then, because the subinstrument's sample differs from the voice's,

    if (not_same_smp) { fix_period(ctx, chn, sub); libxmp_virt_setnna(ctx, chn,
    XMP_INST_NNA_CUT); dct = XMP_INST_DCT_OFF; }

— and then `setpatch`, which changes the sample and seeks to the sample's start
while leaving the *period* to the portamento. So three things move at row 9: the
key (48 → 55), the sample (0 → 1), and the position (back to 0); the pitch slides,
which is why the period converges by the next tick in both engines and only the
first tick differs.

**What ours does: none of the three.** `apply-event` computes `triggers` as
`(and (= 0 toneporta) ...)` — correctly, a tone-portamento note does not
*trigger* — and everything that would set the key, the sample and the position
lives inside `trigger`, so a tone-portamento row updates none of them. The
published key stays the old one, and the voice keeps playing the old sample.

**Where the fix goes, and why it is one change and not two.** `select-instrument`
(which *does* run for such a row) reads its key as
`(if (= 1 plays) (- note 1) (get-field voices chn :key))` — and `plays` is zero on
a tone-portamento row for the same reason, so the *subinstrument lookup* is keyed
on the stale note as well. That is what ties the two halves together: setting the
key without also letting the lookup see it would change the published column and
leave the sample wrong, and setting the sample without the key would seek a voice
to the wrong subinstrument. Both belong in the IT-only tone-portamento path,
before `select-instrument`, with the sample change (and its seek) alongside —
which is `not_same_smp`, and it is the *sample* comparison that decides whether
the position restarts at all.

**And a second, smaller finding from the same dump: our "never played" defaults
differ from the reference's.** Channels that never play report `smp 0` and
`pan 0` in `libxmp` and `smp 255` and `pan 128` in ours (the first differences in
the whole module are exactly this, on channels 2-5 at tick 0). `libxmp`'s
`xc_data` is zeroed and its frame info is filled straight from it, so an unplayed
channel publishes *zeroes* — a valid sample number and a hard-left pan, neither of
which means anything; ours publishes its own sentinels. It is a publishing
difference and a small one (60 pan diffs across the 800-tick render, plus the
sample column), but it is the same class as D71 and D74: a number a host reads
that the reference fills from a field we initialise differently.

**Not done here, deliberately.** This was found with the budget nearly spent, and
it is a two-part change through the note path. The two landed changes around it
(D71's mute, D75's delay) were each one line with one citation; this one is not,
and an unverified note-path change is worth less than an exact one.

## D77 — the IT MIDI macro table is packed as tokens, and the kernel walks them

D63's default path was the second half of `update_midi_macro`; this is the
first. `it_smooth_macro.it` is the corpus file that carries the table, and it is
the one file in the 170 that exercises `SF1`: with no table the built-in default
does something only for `SF0` (and for a fixed value in `0x80..0x8f`), so its
whole second half was running with a resonance that never moved.

**Where the table is and what "has one" means.** `load_it_midi_config` runs when
the header flag `IT_MIDI_CONFIG` (`0x80`) *or* the special flag
`IT_SPEC_MIDICFG` (`0x08`) is set, at the file position after the pointer tables
and any edit history. It is 9×32 unused bytes + 16×32 `SFx` + 128×32 `Zxx`, each
field a C string whose last byte is forced to NUL. Presence is not the same as
content: `libxmp`'s `m->midi` is non-NULL for *any* flagged file, even one whose
macros are all empty, and that is what selects the table path over the default
one. So the model carries `:midi-macros` as a table-or-`nil`, and the header
carries a `:has-midi-macros` bit (header layout version 8) rather than the
kernel inferring presence from the region's contents.

**Why the packer expands the macro.** `execute_midi_macro` is a MIDI byte parser:
two hex nibbles make a byte, and a handful of letters (`z`, `n`, `h`, `o`, `m`,
`v`, `u`, `x`, `y`, `a`/`b`/`p`/`s`, `c`) are live channel values. Walking *that*
in a DSP body would be a character dispatch in the DSP language. Instead
`omkamra.xmp.pack` expands each macro once into its nibble stream: a hex digit is
one token, a live value is a token that emits its high nibble then its low one
(exactly `midi_stream.buffer`), and `c` is a one-nibble token. The ordering is
the binding the kernel test does not yet do for every letter, so it is stated in
one place — `pack/midi-live-tokens` and `pack/midi-live-base` — and the pack test
binds `midi-macro-tokens` to it. Two details are `midi_nibble`'s and not
intuitive: only *uppercase* `A..F` are hex (`d`/`e`/`f` are skipped), and `F0 F1`
parses to a command `>= 0x80`, which `execute_midi_macro` then rejects — so it
can never reach the filter, whatever OpenMPT meant by it.

**The layout.** One `:i32` region, `midi-macro-size` = 32 cells per macro, 144
macros (`param` then `fixed`), every cell `midi-macro-end` = -1 until a token
overwrites it. A module with no table gets the region all -1s, so a stray walk
does nothing. The kernel's `run-macro` selects `active * 32` for a value below
`0x80` and `512 + (val - 128) * 32` for a fixed one, and the `update-midi-macro`
*slide* stays where it was — the table changes which macro runs, not when.

**The two live values that needed state.** `u` reads `xc->macro.finalvol` and `x`
reads `xc->macro.notepan`, which `libxmp` fills in on the *previous* tick's
`process_volume`/`process_pan`; `update_midi_macro` runs before both. The voice
gained `:macro-finalvol` (the pre-master-scaling value, `scaled`) and
`:macro-notepan` (`pan + panbrello + 0x80`), set where the reference sets them.
`y` and `z` needed nothing new. `x`'s panbrello was hoisted into a `let` in
`process-pan` so the LFO is read once and used twice, as the C does.

**Measured.** `it_smooth_macro.it`, rendered to a WAV against libxmp's own: RMS
**1649.24 → 44.97**, max beyond one LSB **10798 → 623**, peak **8794 → 16384**
(the reference's own peak). The residual is *not* the table: the samples of the
frame-623 transient at 3.96 s are byte-identical with and without this change,
and the change only touches frames from 4.08 s (the resonance sweep's start).
The per-tick corpus is unchanged at **55 differing / 96 identical / 19 refused**,
because a filter is not published and `it_smooth_macro.it`'s columns were already
identical.

**Left open.** Every live letter except `z` is unexercised by the corpus (no file
carries a macro that uses one), so only `pack`'s token numbers bind them; a
kernel test that plays one macro per letter is the next thing worth adding. The
`it-file` fixture gained a `:midi-macros` option to build the block without a
real module.

## D78 — IT's tone portamento applies the note it names, through `trigger`'s tone-portamento mode

D76 specified this and left it unlanded. It is landed now, and the shape that
works is one the earlier note differed on in the useful direction: the note path
is not a *separate* function but `trigger` with a mode, because almost everything
a tone-portamento note does is what a normal note does.

**What the reference does, exactly.** `read_event_it`'s note block, for a valid
note and a row whose instrument is valid, marks `not_same_ins` when the
subinstrument the row names at its key is not the *sample* the channel's current
subinstrument is (its `is_same_sid`, so a sample comparison and nothing more). A
tone-portamento note whose sample does *not* change is not applied at all — the
block zeroes `key` and only the portamento's target moves. One whose sample
*does* change is applied fully: `xc->key = --key`, `setpatch` changes the sample
and seeks to it, `xc->smp` follows, and `set_effect_defaults`/`set_period`/`xc->note`
run as for any note. Two things are tone-portamento-only: `fix_period` recentres
`xc->period` on the new key — but only when the row keeps the *same instrument*
(`not_same_smp`) and its subinstrument acts with `continue` — and a
`setnna(CUT)`/`dct = DCT_OFF` beside it. The period is left *alone* otherwise:
`set_period` only writes a target while the portamento slides.

**How it is written here.** `apply-event` computes a `toneporta-key` before
`select-instrument` (the row's instrument's subinstrument at `note - 1`, and `-1`
unless its sample differs from the voice's current one), writes `:key` when it is
valid — which is what makes `select-instrument`'s subinstrument lookup read the
*new* note rather than the stale one — and later hands the note to
`trigger` in a tone-portamento mode (two new parameters, `toneporta` and the
instrument the channel had before this row). That mode (a) refuses the note
outright when the sample is unchanged, so a portamento that keeps the sample moves
nothing, and (b) assigns `:period` only through `fix_period`'s gate; every other
path keeps the existing assignment. `trigger` was chosen over a copy of its body
because a second, subtly different note path is precisely the drift hazard
`XMP-T11` describes, and because the note *is* the same note: only the
applicability and the period differ.

**Verified.** `portamento_nna_sample.it` over **1000 ticks** goes from
`{'period': 51, 'pos': 1261, 'note': 832, 'smp': 832}` to **identical** — the
whole render, all four columns. The 40-tick corpus is unmoved at **55 differing /
96 identical / 19 refused** (the first difference was tick 54, so the batch check
never saw this module), and the JVM gate is green at **180 tests / 2991
assertions** with a new `kernel_test` that plays a synthetic one-instrument IT
module whose keymap sends key 48 to one sample and key 55 to another and whose
second row is a `G` (tone portamento) to key 55. The test was proved able to fail
(`R5`): with `toneporta-key` forced to `-1` the four row-1 assertions go red and
the two row-0 ones stay green.

**One edge left unfixed, deliberately.** When the tone-portamento row names a
*different instrument* whose sample also differs, `libxmp` sets `not_same_ins` but
not `not_same_smp`, so it does **not** cut the old voice (`setnna`) and uses the
subinstrument's own `dct`. Our `trigger` still gates its NNA cut on "the sample
differs", which is the pre-existing D74 behavior for *normal* notes as well; no
corpus module reaches it, and changing it would be a separate, wider change to
the NNA layer than D76's item. Recorded here so a future session reads it as a
known gap rather than a discovery.

## D79 — The pitch path is the reference's two integer stages, and `:pitchbend` is cents

The old `process-frequency` computed the mixer's period in one closed form: for
an Amiga module `libxmp`'s bend (`log(d/p)`) and its mixer (`2^(-bend/12)`)
cancel, so it returned the period times `2^(-arpeggio/12)` and skipped both.
That is algebraically right and numerically not what the reference does, and the
difference is not a rounding curiosity — it is a *phase* difference, which is
why `ne-distant.xm` correlated at **0.284** over five seconds while every tick
column agreed.

**The two stages, written out.** `voices/period-to-bend` is
`libxmp_period_to_bend`: for a linear module `800 * ((240 - note) * 16 - period)`
truncated toward zero, and for an Amiga module `(153600 / ln 2) · log(d / p)`
where `d` is the note's own period — **rounded to the nearest unit** (half away
from zero), because the reference's `libxmp_round` does. `voices/mix-period` is
`libxmp_note_to_period_mix`: `13696 · 2^-((note·12800 + bend) / 153600)`. The
units are the reference's throughout: 12800 bend units to a semitone, 153600 to
an octave.

**Why the round trip is the point.** The bend is an **integer** — `xc->freq.slide`
is a count of these units, and `xc->period` accumulates them — so the exponent the
mixer is handed is quantized. The closed form skipped the quantization, and a
quarter of a unit of semitone is about 0.015 % of pitch: inaudible in one tick
and a growing phase error in a long sample, which is precisely the shape the old
WAV difference had.

**FT2's arpeggio hack, which needs the integer bend to exist.** With
`QUIRK_FT2BUGS` and a non-zero arpeggio, `process_frequency` discards the bend's
fractional slide (`bend - rem(bend, 12800)`), adds the sample's own finetune back
as `100 · finetune` units, and clamps the arpeggio so `note + arp` does not pass
108. `finefx_ft2.xm` is the fixture: its period column is now identical where it
was 2 differences, and the residual it used to have was this truncation.

**`:pitchbend` is a voice field now.** `xmp_frame_info.pitchbend` is
`linear_bend >> 7` — cents — and the comparison harness printed a literal `0`
there for the whole project's life, so the column could not catch this class of
error at all. `process-frequency` stores `bend >> 7` in `:voices.pitchbend` and
`tests/reference.clj` prints it.

**Measured.** `ne-distant.xm` **0.284 → 0.99999858** (max error 23 of 32768)
over five seconds; the seeded corpus comparison below is what the rest of D80–D84
bought.

## D80 — A program step says whether its edge restarts the clock

The program region gained a fourth field: `pack/program-fields` is now
`[:order :row :next :restart]`, so a step is four `:i32`s rather than three and
the kernel's `start-row` makes four loads.

**Why a field and not a rule.** The clock needs one bit of the *scan's* context
that the kernel cannot re-derive from the module: whether the transition into
this order was a wrap past the end of the order table. `libxmp`'s `next_order`
re-seeds `current_time` from `xxo_info[ord].time` whenever it walks off the last
order — it answers that by restarting the module with `last_ord = -1`, which is
the reset — while a `Bxx` that returns to the order already playing is not a
restart at all. The order number before and after a one-order module's wrap is
the *same*, so an order-number comparison cannot separate the two, and neither
can the step index: the kernel previously reset the clock on `step-index = 0`,
which is right for every module whose first step is order 0 and wrong for
`scan_240_seq.it`, whose `Bxx 00` returns to step 0 without restarting the song.

**Where it is set.** `scan/visit` records a step as `[order row -1 0]`;
`scan/scan-order` then sets field 3 to 1 on the *outgoing* edge when the walk
wrapped (`wrapped?` is `ord >= order-length`), which is exactly `next_order`'s
`last_ord = -1` branch. The kernel reads the field into `:player.restart` and
re-seeds the clock when either the order changed *or* that flag is set.

**Verified.** `a-jump-to-the-same-order-is-not-a-restart` plays a one-order IT
module at speed 1 for three ticks (240 frames at 4 kHz) twice: with an empty
last row the walk wraps and the clock reads **20.0 ms**, and with a `Bxx 00` on
that row it reads **60.0 ms** — the jump kept the running clock while the wrap
rewound it. `scan_240_seq.it`'s time column is identical now (it was the 16
differences that remained after the row-event work). The `pack_test` that pins
the region layout was extended with the field, and it is the test that fails if
`pack/program-fields` and `scan/step-fields` drift apart.

## D81 — Instrument validity is "has subinstruments", read from the packed count

`libxmp`'s `IS_VALID_INSTRUMENT(x)` is `x < mod->ins && xxi[x].nsm > 0`: an
instrument the module *has* but which maps no key to any subinstrument is not a
valid instrument, and its rows take the invalid-instrument paths (FT2 cuts the
channel, IT ignores the note, ProTracker queues an empty sample). Our
`instrument-valid?` checked only the module's count, so a zero-subinstrument
instrument was valid to us and to the reference it was not — `read_event_ft2.xm`
published instrument 2 where the reference published 255.

The fix reads the packed `:subinstrument-count` (field 2 of
`pack/instrument-fields`) as the `nsm > 0` test, in the one helper the kernel
asks. This is why the field is in the region at all: the question is a property
of the instrument, not of the keymap.

## D82 — A one-shot's end is two states, and the wrap clamps before it folds

Two sample-position corrections that only one-shot and high-pitch voices can see.

**The discharge is armed at the last mixed frame, not at the tick boundary.**
`sample-ended` used to be a flag set when the voice left its sample; now it is a
two-state value. The mixer sets **2** at the last frame it mixed and the entry
(`kernel.cljc`) calls `mixer/end-one-shot` there, which moves it to **1** and arms
the anticlick discharge with `min (tick-left - 1) discharge-length` frames —
`discharge-length` being `tick-left >> 3`, the ramp `libxmp` computes once per
tick in `begin-tick`. The old shape armed the tail at the *next* tick's start, so
a one-shot's last tick lost its decay and a replacement voice could inherit one.
`voice-discharge` is unchanged; what changed is when it can still see the value
it decays from.

**A wrap folds after the tick, not during it.** `libxmp`'s `loop_reposition`
subtracts one loop length from the position and then clamps to `length + 1`, so a
step larger than the loop leaves the position *outside* the loop, and that value
is what `xcp_get_frame_info` publishes for the tick. Our `advance-voice` folded
the position all the way back with one `mod`, so the published position was the
folded one. `mixer/prepare-position` now finishes the fold at the start of the
*next* mixing run (both `arm-gains` variants call it), and `advance-voice` leaves
the clamped value alone when it happens at the tick's last frame and the voice is
going forward. `a-step-longer-than-the-loop-clamps-before-wrapping-again` plays a
one-frame step of twice an 8-frame loop and pins `[0 9 9]`.
`prepare-position` also clamps a negative reverse position to zero once, which is
`advance-voice`'s one overshoot case.

## D83 — Voice replacement detaches the old note before the row is applied

`libxmp`'s `setpatch` runs at the *top* of `read_event_it`'s note block, before
the row's instrument, volume and effects have been written to the channel — the
old voice is copied out to a pool record while the channel still describes the
note it replaces. Our NNA layer (D74) did the copy at the *end* of the row,
inside `trigger`, by which time `select-instrument` had already overwritten the
volume, pan and instrument, so the detached voice played at the **new** note's
volume. The columns could not see it — the pool voices are not module channels,
so a frame info never reports them — and only the WAV diff did:
`portamento_nna_sample.it` correlated at **0.825** with identical foreground
columns.

`voices/replace-voice` is the new seam: `apply-row-event` calls it once, before
`select-instrument` and before the row's effects, and it (a) runs the duplicate
check unless the row suppresses it, (b) copies the voice to a spare record and
clears the channel's own last output (the detached voice owns the tail, the fresh
one has none), and (c) leaves the row's `nna` as the channel's next action. A
tone-portamento row that keeps the *same instrument* passes `suppress` 1, which
is `read_event_it`'s `not_same_smp` gate: no DCT and no steal.

Two consequences worth naming. `alloc-voice` now refuses a slot whose
`anticlick-pending` is still set, because a voice freed earlier in the *same* row
(a DCA cut) still needs its record until the mixer arms the tail. And an IT
`delayed-ins` field carries `read_event_it`'s "always read instrument" memory:
an instrument number on a row with an out-of-range `SDx` is remembered even
though the row is empty (`an-out-of-range-it-delay-remembers-only-the-instrument`,
from the task list's Storlek 08).

**Measured.** `portamento_nna_sample.it` **0.825 → 0.99999999** over five seconds
(max error 15), with the tick dump identical.

## D84 — `E`/`F` share one memory, and the column decides fine vs ordinary

`Exx` and `Fxx` are one effect with two directions in every reader this kernel
plays, and the same byte is also what `Gxx` slides at. `recall-freq` gained a
`down` parameter and the voice gained `:freq-down-memory`, because FT2 keeps a
separate memory for portamento down (`QUIRK_FT2BUGS`) and nobody else does.

**Where "fine" comes from.** `libxmp_process_fx` reads `MSN(fxp)` 0xe as
extra-fine and 0xf as fine — but only when `QUIRK_FINEFX` is set **and**
`(fnum == 0 || !QUIRK_ITVPOR)`, that is, in the *effect* column, or anywhere for a
module without IT's compatible-Gxx quirk. `voices/set-bend` is that test: it takes
the column as a parameter (the IT reader passes 0 for `fxt` and 1 for the volume
column's translated `f2t`) and either sets the float `:freq-fslide` (×0.25 for
`Exx`) or an ordinary `:freq-slide`. `an-it-fine-bend-is-an-ordinary-slide-in-
the-volume-column` is the fixture, and its second half is the part that was
missing: a volume-column `F0` recalls the full byte the effect column stored and
slides it as an *ordinary* slide.

**`QUIRK_UNISLD`.** IT's "unified" slide mode lets a `Gxx` parameter and an
ordinary `Exx`/`Fxx` share `xc->porta.memory`, and a `3xx` sets it too. That is
why `storlek_06.it` and `storlek_25.it` — the two fixtures whose subject is
exactly this sharing — now match.
