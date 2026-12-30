# `omkamra.xmp` traps

Non-obvious behaviour that has already caused a wrong answer here. Each entry
names a concrete symptom, cause and remedy. Rules live in `RULES.md`, design
facts in [`AGENTS.md`](AGENTS.md) and the project's `docs/omkamra/xmp/`.

## XMP-T1 — a synthetic M.K. fixture is not a ProTracker module to `libxmp`

**Symptom.** A fixture with the `M.K.` magic plays *differently* in `libxmp`
than in this kernel, and the difference looks like an effect bug: a vibrato
changes pitch on the row's first tick (it should not, for ProTracker), a
portamento down from C-4 does nothing, and the period range is clamped. `/tmp/mode`
shows why:

```
$ /tmp/mode /tmp/fixture.mod
/tmp/fixture.mod   c4rate 8363 period_type 1 read_event 1 chn 4 quirk 00000000
```

`quirk 00000000`. `libxmp` did not decide the file is a ProTracker module, so
none of the ProTracker quirks are on. Our parser decides the tracker from the
*magic* alone (`M.K.` → `:protracker`, PAL, `:mod` event reading), so the two
sides disagree about the same bytes.

**Cause.** `mod_load.c` decides a MOD's tracker from the *header details*, not
the magic: the restart byte, whether unused samples have zero-length loops,
whether any instrument is an "empty" one, the sample names, the note ranges in
the patterns, and whether any pattern carries an `EFx` (invert loop) — its
strongest ProTracker signature. An `.M.K.` file that fails all of those is read
as a *clone* or a Noisetracker file, and the tracker it lands on sets
`QUIRK_PROTRACK`, the C4 rate, and whether events are read as Protracker's.

**Remedy.** When writing a MOD fixture to compare against `libxmp`, make it
provably a ProTracker module: an `EFx` effect anywhere in the patterns (on an
unused channel, where it is inaudible) and the `restart` byte `0x7f` that
ProTracker writes. It is then detected as Protracker, and both sides agree. Do
not "fix" the kernel to match a mis-detected fixture: the fixture is the thing
that is unrealistic. The parser now ported `mod_load.c`'s detection (P13c1,
D28), so both sides read such a file the same way — as a *clone* — but the rules
are subtler than "add 0x7f and an EFx", and each of them has its own symptom:

* **The `EFx` parameter's high nibble is the `F`.** `E?0` looks like an invert
  loop in the byte layout and is not one; the fixture stays a clone.
* **The details' verdicts fall through.** A restart byte under `0x7f`, or one
  that equals the pattern count, names an Amiga tracker and is then *overridden*
  by the samples — with an empty-loop instrument present, a four-channel module
  becomes FastTracker. `mode.c` is the only way to know what a given file is.
* **Width is the last word.** Anything wider than four channels gets
  FastTracker's reading, no quirks and an Amiga period whatever wrote it, so a
  `6CHN` is "Fast Tracker 6CHN" and never "Unknown tracker".
* **A sample whose loop is empty makes the file a clone** if the restart byte is
  `0x7f`, which is why a fixture with unused samples is not a ProTracker even
  with an invert loop — unless the invert loop's high nibble is right, in which
  case the loop overrules the samples.

**The remedy, restated.** Ask the reference. `.dev/xmp/ref/mode.c` now prints
the type, restart row and `compare_vblank` flag as well, and `mod_test`'s
`detection-cases` records what it said for eighteen files, one per branch.

## XMP-T2 — a tick comparison that skips idle voices can verify nothing

**Symptom:** the harness reports a fixture as *identical* to the reference, tick
for tick, and nothing about the fixture is actually exercised. Weeks of
conclusions can rest on it: the first XM comparison in this phase was reported as
identical "to the last sample of position", and it had compared **zero** voices.

**Cause:** two mistakes, either of which alone would have hidden the problem.

1. **The fixture was not a module `libxmp` could play.** `fixtures/xm-events`
   packs a cell only for a channel the cell *names* (`:channel`), and an XM
   instrument takes `:samples`, not `:sample`. The fixture had neither, so
   `libxmp` loaded an empty pattern and reported every voice idle — while this
   side's parser happily returned the same empty events, which is why nothing
   looked wrong.
2. **The comparator skipped what the reference left idle.** `cmp3.py` ignores a
   voice whose reference period and volume are both zero, which is right for the
   channels a module never uses — and wrong when *our* side is playing it. A
   module the reference never played has every voice idle, so every difference
   was skipped.

**The remedy.** Count the active voices in the reference dump before believing a
comparison: `grep -c 'period [1-9]' /tmp/r-<name>.txt` must be at least the
number of voices the fixture is about. And skip an idle voice only when *both*
dumps have it idle: "this side plays and the reference does not" is the loudest
difference there is, not a rounding artefact to be tolerated.

A cheap way to prove a change matters, once the fixture does play: build the same
module twice with the one header bit that selects the behaviour, so the *old*
behaviour is still available to compare against
(`(fx/xm-file {:flags 1 …})` and `{:flags 0 …}` are the linear and Amiga twins of
D30 — the second is exactly what the kernel did before the linear table existed).

## XMP-T3 — a comparison harness must read a voice at the instant the reference publishes

**Symptom:** ten tick comparisons fail with the *same* stale position — the
kernel reports a position from two ticks ago while the reference reports the one
the voice reached before it stopped — and the same fixture, dumped through the
standalone harness, matches the reference exactly. The failing test's own
helper is the difference, not the kernel.

**Cause:** `libxmp` publishes a voice's frame info *after* `play_channel` reads
the row and *before* the tick's frames are mixed. A harness may only sample the
same instant if it renders one frame, reads, and then renders the rest of the
tick — which both harnesses do. The trap is in the *bookkeeping* afterwards: the
"what this voice last published" value (the reference's value once a voice has
stopped) must be sampled with the activity flag read at that same instant. The
test helper read the flag *after* the tick's remaining frames, so a voice that
ended *during* those frames was recorded as never having published that tick —
and every later tick then repeated the position from two ticks before.

**Remedy:** read the activity flag and publish together, before the rest of the
tick is rendered (`play-ticks` does: `playing` is captured, the published value
is stored from those flags, and only then are the remaining frames rendered). A
voice that stops mid-tick *did* publish that tick's position, and the reference
will keep repeating it.

## XMP-T4 — a tick comparison can be blind to a column it prints

**Symptom:** a per-tick comparison reports `identical` for a module, and the same
module rendered whole differs from libxmp in 89.6% of its samples starting a
quarter of a second in. The state is right — period, position, volume, pan all
agree tick for tick — and the audio is not.

**Cause:** both halves of the comparison had a blind spot, and neither showed.

1. `omkamra.xmp.tests.reference`'s per-tick dump passed *literal zeros* for
`bend`, `note`, `ins`
   and `smp` in its format string — the placeholders for the note pitch, the
   instrument and the sample index a voice is playing.
2. `/tmp/cmp3.py` parsed all nine columns and compared four (`period`, `pos`,
   `vol`, `pan`). The three it ignored were the three that say *what* the voice
   plays rather than *where* it is.

A wrong sample index, a wrong instrument or a wrong pool region therefore passed
a "identical" verdict. The instrument and sample columns are now printed for real
and compared (they agree, which is what makes the remaining difference a
difference in the sample *data*, not in which sample was chosen); `bend` stays a
zero because the model has no counterpart — the period carries the same fact.

**Remedy:** when a comparison grows a column, check both sides of it: the value
printed must be read from the engine, and the comparator must compare it. And
read a passing tick comparison as evidence for the columns that *can* differ —
`grep -o 'ref [0-9]*'` is no substitute for knowing which fields are live. The
whole-module WAV comparison (`.dev/xmp/ref/wavdump.c` + `render-wav!` +
`wavdiff.py`) exists for exactly this: it found in one run what four missing
columns had hidden.

## XMP-T5 — a comparison script that composes file names can compare the wrong file

**Symptom:** a render's own report says one thing and the comparison of "the same
file" says another. Concretely: `render-wav!` printed `peak 19183` for
`bookworm.it`, and the comparison script — which built its paths as
`"our-" + name + ".wav"` from the module's *file name* — read
`our-bookworm.it.wav`, the file a **previous** session had written there, and
reported a clipped `peak 32768` and correlation −0.05. Everything downstream of
that reading (a hypothesis about the amplitude chain, a re-check of the gvol
base) was investigating a file that had not just been produced.

**Cause:** two conventions for naming a render, `our-bookworm.wav` and
`our-bookworm.it.wav`, and a script that assumes one while the renderer uses the
other. A stale file is *exactly* as convincing as a fresh one: it has the right
format, the right length, plausible numbers, and the same name the script asked
for. Nothing in the pipeline notices.

**Remedy:** have the comparison print the *paths* it read (and their mtimes, or
the render's own reported peak next to the file's), and where two tools write
into one directory, derive both names from the same helper rather than by string
assembly in two places. When a measured number contradicts a number a tool just
printed for the same artifact, check the artifact before theorising about it.

## XMP-T6 — the reference is not deterministic, so a comparison can chase noise

**Symptom:** a module's per-tick comparison never reaches zero differences no
matter what is fixed, and the offending column moves: `bookworm.it`'s `vol` was
36 differences, then 24, then 6; its `pan` went 12 → 0 → 24. Re-running the
*reference* alone on the same tick range gives different numbers than the run
being compared against.

**Cause:** `libxmp` keeps one xorshift32 generator per context and seeds it from
`time(NULL)` (`libxmp_init_random(&ctx->rng)`), and it draws from it wherever a
module asks for randomness:

* an instrument's **volume swing** (`rvv`) and **pan swing** (`rpv`), drawn once
  at each note from the subinstrument's `rvv` field;
* the LFO's **random waveform**, drawn *every tick* an oscillator with that
  waveform is read (`lfo.c`: `libxmp_get_random(&ctx->rng, 512) - 256`).

`bookworm.it` has both — instrument 18 carries a volume swing of 7 and a pan
swing of 18, and a channel plays a tremolo on the random waveform — so two runs
of `/tmp/effectdump` on it differ on that channel's volume in 16 of 24 ticks.
Every deterministic quantity (period, position, pan, instrument, sample) agrees
between the runs.

**Remedy:** compare those columns knowing which they are. Two independent
reference runs are the cheapest way to *find* them: a difference that moves
between two reference runs is not a difference this kernel can be blamed for.
Our own generator is seeded from a constant (D44), so a render here is
reproducible — which is what makes the *other* 99% of a comparison meaningful.

**Importantly, the two-run check is unreliable within one wall-clock second.**
`libxmp_init_random` seeds from `time(NULL)`, so two runs started in the same
second get the *same* seed and compare identical — a false "deterministic"
verdict. It only produced the "differs" symptom above when the runs straddled a
second (`bookworm.it`, 2027-01-09: identical back to back, 210 field lines apart
with a `sleep 2`). Do not read "two runs agree" as proof; read "two runs
disagree" as proof, and seed when comparing.

The durable fix is to seed the reference, and the probes now take `XMP_SEED`
(see `.dev/xmp/ref/README.md`); `XMP_SEED=20250101` matches this kernel's
constant, so both sides draw the *same* sequence and those channels become
comparable exactly. The seed the comparison used — and the probe that was built
with it — is part of a claim: an unseeded run, or a seeded probe that existed
only in `/tmp`, makes the number unreproducible (2027-01-09 audit).

**A correction to this entry's example.** It records `bookworm.it`'s `vol`
differing in "16 of 24 ticks" between two runs. That is true when the runs
straddle a second; back to back they are identical. The module does draw from
the RNG (seeded and unseeded dumps differ), which is the point — but do not
quote the 16-of-24 figure without the `sleep` that produced it.

## XMP-T7 — a position reconstructed from the arena cannot see a mirror

**Symptom:** a comparison of a bidirectional sample reports a difference on
*every other tick* that is a constant multiple of the mixer's step — 8 at 4 kHz,
where a tick is 80 frames of a 4.18-frame step — while the audio says the voice
is doing the right thing (the fixture is near-silent, as designed).

**Cause:** the tick dumper in `omkamra.xmp.tests.reference` used to read the
voice's position after mixing the tick's *first* frame and then subtract one
step to recover the boundary value the reference publishes. That reconstruction
is exact for a forward voice and impossible for a mirrored one: a bidirectional
voice reflects *during* a frame, so `pos_after` is `2·end − pos_before` and no
single step takes it back. Every second loop pass then reports a position that is
off by two steps.

**Remedy:** sample the position at the boundary itself — before the tick's row
is read — and print the channels *after* the tick's frames. `XMP-T6` has the same
shape: the numbers a comparison reads have to be the numbers the reference
publishes, at the instant it publishes them.

## XMP-T8 — `note` is `xc->key`, and `ins`/`smp` are what a voice is playing

**Symptom:** the `note` column differs on *every tick* of a module that gets
everything else right — all six `storlek_*.it` fixtures, 40 differences each —
and `ins` differs on the ticks before a channel has played anything.

**Cause:** the reference prints `ci->note = xc->key`, the *key* the channel last
played in its own numbering (`0xff` before it has played one), while the harness
printed this kernel's `:note`, which is the *pitch*: the key plus the keymap's
transpose and the subinstrument's. They are equal until a keymap transposes
something, which is exactly what the `storlek` fixtures exist to do. Likewise
`ci->instrument` is `xc->ins`, zero-based and `255` when there is none, where the
model's is one-based and `0`, and `ci->sample` is `xc->smp`, which reads `0` for
a channel that has never played.

**Remedy:** print the same facts. `:voices.key` (with `255` for the initial
`-1`), `:voices.ins - 1` (`255` for none), `:voices.sample`. With that, `note`
can be *compared* — it had been skipped on purpose in `cmp3.py`, on the theory
that it was the same fact as `period`, and it is not: it is the key, and a
transpose moves one and not the other. The batch report (`corpus.py`) skips the
channels the reference itself says are not playing (`period` and `volume` both
zero), because those publish a channel's *defaults*, which are not state this
kernel has any reason to imitate.

## XMP-T9 — a `defonce` cache survives a reload, and a stale kernel outlives an edit

**Symptom:** a field added to the kernel's state is not in the ABI. The code
compiles, the gate passes, `(:state kernel/kernel)` plainly contains it — and the
harness reads a record layout from before the edit, reporting the field missing.

**Cause:** `omkamra.xmp.tests.instance` caches one compiled kernel per target
(compiling one costs about two seconds, and the kernel's *source* is
module-independent), and it did so with `defonce`. `omkamra.dev.tools/reload`
deliberately **preserves `defonce` values** across a reload — it is a documented
feature — so the cache kept an instance compiled from the *previous* source, and
every ABI read came from it.

**Remedy:** `def`, not `defonce`, for anything that caches a compiled definition.
A reload then re-evaluates the form and the cache starts empty, which is the
correct default: an instance is only valid for the source it was compiled from.
The same trap applies to any cache keyed by something that survives a reload.

## XMP-T10 — an unhinted array read is a reflective, allocating call

**Symptom:** parsing and scanning the module corpus costs tens of seconds, and a
profiler shows `clojure.lang.Reflector`, `java.lang.reflect.Array.get`,
`java_lang_boxing_object::create` and GC — with `clojure.lang.RT.nth` under
`omkamra.xmp.pack/region-value` and `aget`/`aset` under the IT pattern reader.

**Cause:** `aget`, `aset` and `nth` on a Java array take their fast path only
when the compiler knows the array's type. Unhinted they become
`clojure.lang.RT`'s reflective accessors: a method lookup by argument type per
call, `Array.get` per element, and a **boxed** element allocated per read. A
pattern reader and a region reader do this once per byte of a module, so the cost
scales with the file and the garbage with it.

**Remedy:** hint the array — `^ints`, `^longs`, `^shorts`, `^objects` — or, where
one function reads more than one array type, tell the types apart once and read
each hinted (`pack/region-value`). The compiler will say so: reloading a
namespace with `(binding [*warn-on-reflection* true] (require '… :reload))` prints
a `Reflection warning` per site, plus `Auto-boxing loop arg` for a `recur` that
boxes a primitive local. Both are worth reading before believing a "fast" path
is fast.

## XMP-T11 — an empty corpus diff is only evidence against a baseline from the same tree

**Symptom:** two mirror-image lies from the same check. A refactor of the engine
looks *provably inert* — `diff -rq` over the whole rendered corpus is empty — when
it is not; or it looks like it changed five modules it never touched.

**Cause:** two independent ways the comparison misleads, and both happened in one
session. (1) The baseline was rendered *earlier*, from a tree that predated the
last few commits: `/tmp/corpus/ours` predated D58–D61 and D64, so the five fixtures
those decisions moved — `bidi_sync.xm`, `ft2_tremor_delay.xm`,
`ft2_tremor_reset.xm`, `it_note_delay_nna.it`, `pattern_loop_mpt_breakjump.xm` —
read as regressions from the new work. (2) The JVM was *reloaded* rather than
restarted, so an empty diff cannot distinguish "the change is inert" from "the
change was never loaded" — the two produce the same evidence.

**Remedy:** render the baseline from the *same* tree (`git stash`, `tools/reload`,
dump, `git stash pop`, dump) and make the decisive run in a **fresh JVM**, so the
code that runs is necessarily the code in the tree. Then get positive evidence
that the change is live in the running process — a new ABI field, a new state slot,
anything the old code could not have produced. Only then is "identical" a
measurement rather than a coincidence.

## XMP-T12 — a fixture's `:fxt` is the raw format byte, not the kernel's own effect code

**Symptom.** A synthetic IT fixture written with `:fxt 3` to mean a tone
portamento plays a *pattern break* instead. The test still passes — because the
normal note path produces the same key, sample and period the portamento path
would — so the check is green against a completely different effect, and a later
`R5` attempt to make it fail by disabling the code path also fails to fail.

**Cause.** `fixtures/it-file`'s pattern cells carry the bytes Impulse Tracker
writes, and IT numbers its effects by *letter*: `A`=1 (speed), `B`=2 (jump),
`C`=3 (break), … `G`=7 (tone portamento). The kernel's own event model uses
`libxmp`'s `FX_*` codes, where tone portamento *is* `0x03` — and the parsers
translate the first into the second (`it.cljc`'s `it-effects`). Writing the
internal code into a fixture skips that translation, so `3` is read as `C`.

**Remedy.** When writing a raw pattern fixture, use the tracker's letter code:
tone portamento is `:fxt 7`, not `:fxt 3`. Check the parser's effect table
(`it-effects`, or the matching table for the format) rather than reaching for the
`FX_*` number, and prove a fixture measures what it names by violating the
condition the test is for (`R5`).

## XMP-T13 — libxmp's loop reposition spins, bounded by the tick's frame count

**Symptom.** A full-repeat sample on a loop much *shorter* than the sample reports
a wrap position that is not `crossed − loop length`. On a synthetic 800-frame
sample looping 0..8 played at period 856 (step 1.036 frames per output frame),
the reference's wrap tick reads **160** where a single subtraction and a fold
into the loop says `828 - 8 = 820 -> 4` — and every later tick is then a constant
`+4 (mod 8)` from this kernel. The audio is a short loop either way; only the
published position shows it.

**Cause.** `libxmp`'s softmixer advances a voice by *runs*, not frames:
`vi->pos += step * samples` with `samples = ceil((vi->end - vi->pos) / step)`, and
when a run reaches `vi->end` it calls `loop_reposition`, which subtracts
`vi->end - vi->start` **once**. A step larger than the loop length leaves the new
position still `>= end`, so the next iteration takes the `samples = 0` branch
(consuming no frames) and repositions again. That branch is bounded by `usmp`,
which starts at `s->ticksize`: **at most one reposition per tick frame**. So the
wrap tick is `crossed − length × ticksize` = `828.73 − 8×80` = `160.73`, not
`crossed − length`. This kernel advances per frame and folds the position with
`mod`, so it lands on `4`.

**Remedy.** A *realistic* full-repeat loop covers most of its sample, so the first
wrap lands well inside the loop and nothing spins — do not build a full-repeat
fixture whose loop is shorter than the distance a wrap can overshoot (a loop of
8 in an 800-frame sample is degenerate; `len - lpe` must stay well under `lpe`).
If a position difference is a constant multiple of the loop length mod the loop
and the loop is tiny relative to the sample, this bounded spin is why. `XMP-T7`
is the same lesson from the other side: the reference's number is the one a
comparison must reproduce, and a per-frame model is not a per-run one.

## XMP-T14 — a reverse one-shot ends on the reference's float epsilon, not on zero

**Symptom.** `reverse_it.it` and `reverse_xm.xm` — libxmp's own reverse-playback
fixtures — differ in exactly three and two published values. At the tick the
voice reaches position 0 the reference still publishes `vol 64` where this
kernel publishes `0`, and on the next tick it publishes a **negative** position
(`4294967294`, i.e. `-2`, and `4294967295`, i.e. `-1`; this kernel clamps to
`0`), after which both sit at 0 and agree again.

**Cause.** The voice plays a one-shot sample backwards and reaches its start
*exactly* in this kernel's integer `pos-int`/`pos-frac` arithmetic
(`mixer/advance-voice`'s `crossed` is `(< whole start)` or
`(and (= whole start) (= frac 0.0))`), so the note ends on that frame. The
reference's `vi->pos` is a `double` accumulated once per mixing run
(`vi->pos += step_dir * samples`), so after `334.52 → 167.26 → 0.0000` it holds
a tiny *positive* residue: at the start of the next tick
`pos <= vi->start` is false, one more frame is mixed (a whole step, `-2.0907`),
and only then does `set_sample_end` fire. The extra frame is why its volume
ticks one tick later and why the overshoot it publishes is `-trunc(step)`
(`-2` at period 1753088, `-1` at 3506176) rather than this kernel's exact `0`.

**Remedy.** This is the reference's *own* accumulation, like the fixed-point gain
ramp of `D66`, and reproducing it means reproducing a float that lands next to
zero. Do not "fix" it by publishing a bare `-1`: the value depends on the step,
and the volume lag would still be one tick out. Read it as a known deviation
(the corpus counts it as 3 and 2 mismatching fields), and if a module ever turns
on this, compare the *direction* and the end tick rather than the last position.

In the `2027-01-09` audit's terms: the reverse overshoot is not something
`prepare-position` can publish — its clamp runs after publication — it is a
position this kernel never produces.

## XMP-T15 — libxmp has an MD5-keyed "known module" table applied after the loader

**Symptom.** A MOD's tracker, quirks and rates as this parser computes them match
the loader code they were transcribed from, and `mode` reports something else
entirely. `ode2ptk.mod` is the example: `mod_load`'s own branch (traced with
`-DDEBUG`, and confirmed by printing inside it) sets `READ_EVENT_FT2`, NTSC and
`QUIRKS_FT2`, yet `mode` — after `xmp_load_module` — reports `read_event 0`,
`c4rate 8287` and `QUIRK_PROTRACK`, and the *player* follows `mode`. Our parser
agrees with the loader branch and differs from the player in exactly this one
file out of eleven comparable MODs.

**Cause.** `load_module` calls `libxmp_load_epilogue` after the format loader
returns, and that calls `module_quirks` (`load_helpers.c`). It sets
`p->mode = XMP_MODE_AUTO`, then **MD5s the whole file** and matches it against a
hardcoded 23-entry table of named modules (`mq[]`: "No Mercy", "Klisje paa
klisje", "((((( nebulos ))))))", "Sundance.mod", *"Asle's Ode to Protracker"*,
…), each carrying `flags` (`XMP_FLAGS_VBLANK`, `XMP_FLAGS_FIXLOOP`) and/or a
`mode`; then `libxmp_set_player_mode` *replaces* `c4rate`, `quirk`, `flow_mode`,
`read_event_type` and `period_type` for that mode. `ode2ptk.mod`'s MD5 is
`97a37d30d7ae6d50c962e9d8871b7e8a` and its entry is `XMP_MODE_PROTRACKER`.

The fingerprint that settles it: `libxmp_set_player_mode`'s `XMP_MODE_PROTRACKER`
sets `period_type = PERIOD_MODRNG`, and `PERIOD_MODRNG` is **1** while
`PERIOD_AMIGA` is **0** (`common.h`). `mode` prints `period_type 1` for
`ode2ptk.mod`, where the loader's FastTracker branch would have left it `0` — so
the last writer is the table, not the loader.

**Remedy.** This parser implements the table
(`omkamra.xmp.formats.quirks`, keyed by `omkamra.xmp.md5`) for the MOD family,
which is where every entry's file lives: `(quirks/player-mode buffer)` returns
the mode and `mod/parse` applies it over the loader's answer. 18 of the 23
entries carry only the player *flags* (`VBLANK`/`FIXLOOP`), which this kernel
does not model at all and deliberately does not pretend to — they are in the
table as data, and nothing is applied from them.

When `mode`'s values contradict a loader branch you traced, look in `mq[]`
(`grep -n 'md5\[\]' -A200 libxmp/src/load_helpers.c`) or just MD5 the file and
look it up. It is a per-file exception list, not a format rule, so a mismatch
here is not evidence of a parser bug.
