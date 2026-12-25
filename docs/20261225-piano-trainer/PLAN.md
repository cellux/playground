# Piano Trainer — Implementation Plan

## 1. Overview & Goals

Build a browser-based ClojureScript piano practice app (`:omkamra.piano-trainer` in `shadow-cljs.edn`) served by `omkamra.dev.on-demand-http` at `/omkamra/piano-trainer`.

### Core User Flow
- Two **grand staves** (treble + bass clefs with key signatures, brace, and barlines) sit side by side:
  - **Left staff**: displays the target exercise (optionally hidden for ear training) and plays it through FluidSynth.
  - **Right staff**: displays the notes the user plays on a MIDI keyboard (or computer keyboard fallback).
- Each exercise consists of `N` ordered **steps** (single notes or simultaneous note groups such as block chords, harmonic intervals, or contrary-motion scale steps).
- As the user plays each step, the right staff marks it **green** (exact pitch + octave match) or **red** (mismatch).
- After the user has played all `N` steps:
  - If **every step is green**, wait briefly, then generate and play the next exercise automatically.
  - If **any step is red**, wait briefly, clear the right staff, replay the same exercise, and let the user retry until all `N` steps are green.

### Goals
- Standard engraved music notation with **key signatures** and proper diatonic spelling via `vexflow` (v5).
- All synthesized audio via **FluidSynth compiled to WebAssembly** (`js-synthesizer`) using a user-supplied grand piano SoundFont (`.sf2`), without committing any SoundFont file to the repository.
- 10 orthogonal exercise types selectable from the top control bar.
- **Scale selector** (including `"Random"`), **difficulty tier selector**, and independent **octave range** selectors.
- **"Show target notes" checkbox** to toggle between sight-reading and ear-training mode uniformly across all exercises.
- **Web MIDI API** input plus a **classic tracker computer-keyboard fallback**.
- Persistent user settings in `localStorage` and persistent selected `.sf2` bytes in **IndexedDB** (browsers do not expose local filesystem paths or allow silent re-reading from disk on reload).

### Non-Goals (Out of Scope for v1)
- Rhythm, tempo, duration, or timing accuracy grading (matching is strictly pitch, octave, and step order).
- MIDI file import/playback or sheet-music file upload.
- Practice history analytics, streaks, accounts, or backend storage.
- Touch/mobile layout optimization (desktop browser layout is the target).
- Automatic downloading or bundling of copyrighted/large SoundFont files.

---

## 2. Repository Integration & Architecture

### `shadow-cljs.edn` & Serving
Add a browser build matching existing entries in `shadow-cljs.edn`:

```clojure
:omkamra.piano-trainer
{:target :browser
 :output-dir ".dev/cljs/omkamra/piano_trainer"
 :asset-path "/omkamra/piano_trainer"
 :modules
 {:main
  {:init-fn omkamra.piano-trainer/init}}}
```

> **Note:** Per repository rule R6, restart the development JVM after modifying `shadow-cljs.edn`.

### Asset Serving for `js-synthesizer` / FluidSynth WASM
`js-synthesizer` ships its main module, `AudioWorklet` processor (`js-synthesizer.worklet.js`), and FluidSynth loader/WASM files (`externals/libfluidsynth-*.js`, and possibly a companion `.wasm` file depending on the build variant) inside `node_modules/js-synthesizer/`.

Follow `omkamra.body.dev.assets` conventions with an important constraint from `omkamra.dev.on-demand-http/core.clj`:
- **`resolve-handler` maps the final URI segment directly to a Clojure Var name, which cannot contain `.`.** A URI such as `/omkamra/piano-trainer/dev/assets/libfluidsynth-2.4.6.wasm` will **not** resolve to a Var.
- Therefore, implement `src/omkamra/piano_trainer/dev/assets.clj` with valid Var names:
  - `/omkamra/piano-trainer/dev/assets/libfluidsynth` → serves the selected `externals/libfluidsynth-*.js` (`Content-Type: text/javascript`).
  - `/omkamra/piano-trainer/dev/assets/worklet` → serves `dist/js-synthesizer.worklet.js` (`Content-Type: text/javascript`).
  - `/omkamra/piano-trainer/dev/assets/wasm?file=<name>` (only if the installed `externals/libfluidsynth-*.js` is **not** single-file embedded WASM) → allowlists companion `.wasm` filenames from `node_modules/js-synthesizer/externals/` (no path traversal) and serves them with `Content-Type: application/wasm`, wired up via Emscripten `Module.locateFile`. *(Alternatively, copy the `.wasm` into `:output-dir` during build so `omkamra.dev.frontend.shadow/asset-response` serves it directly.)*
- Prefer the single-file embedded-WASM `externals/libfluidsynth-*.js` build if available in the installed `js-synthesizer` version, verified during the initial audio spike.
- Check during the initial Shadow CLJS build spike whether `js-synthesizer` requires `:js-options {:resolve ...}` stubs (analogous to `wabt` in `shadow-cljs.edn`).
- Serve all assets same-origin with no binaries committed to git.
- Do **not** serve `/usr/share/soundfonts/FluidR3_GM.sf2` from the server; the user loads it via the browser file picker and it is persisted locally in IndexedDB.

### npm Dependencies (`package.json`)
- `js-synthesizer` — FluidSynth WASM wrapper (`AudioWorkletNodeSynthesizer`).
- `vexflow` (v5) — SVG music notation engraving (grand staves, clefs, braces, key signatures, accidentals, colorable noteheads).

> **Note:** Target `.sf2` files explicitly in v1 (using the standard `libfluidsynth` build). Reject `.sf3` unless the `with-libsndfile` bundle is wired up and verified; show a clear error asking for an `.sf2` file if an unsupported format is selected.

### Clojure / ClojureScript Dependencies
- Reuse `no.cjohansen/replicant` (`2026.07.1`, already in `deps.edn`) for data-driven DOM rendering. *(There are no existing Replicant apps in this repo; keep usage minimal and document the imperative VexFlow bridge in §8.)*
- Keep core music theory, exercise generation, session state machine, and settings validation in **`.cljc`** namespaces so they can be tested directly on the JVM via the running dev REPL.

### Namespace & Test Layout
`deps.edn` only has `:paths ["src" "resources"]`, and repository tests live alongside their projects as `src/.../*_test.clj`.

```text
src/omkamra/piano_trainer/
  dev/assets.clj          ; Dev Ring handlers for js-synthesizer worklet/WASM assets
  music.cljc              ; Notes, MIDI math, key signatures, spelling, scales, chords, ranges
  exercises.cljc          ; Pure exercise generators for all 10 exercise types
  session.cljc            ; Pure session state machine, matching, chord windowing, grading
  persistence.cljc        ; Settings schema, validation/defaults, normalization helpers
  music_test.clj          ; JVM unit tests for music theory & spelling
  exercises_test.clj      ; JVM unit tests for all 10 generators & range adaptation
  session_test.clj        ; JVM unit tests for state machine, chord window, cancellation
  persistence_test.clj    ; JVM unit tests for settings normalization & recovery
  storage.cljs            ; localStorage wrapper + IndexedDB SF2 blob store
  audio.cljs              ; FluidSynth WASM (js-synthesizer) AudioWorklet lifecycle & playback
  midi.cljs               ; Web MIDI API adapter, device enumeration, hot-plug
  keyboard.cljs           ; Tracker computer-keyboard layout mapper & held-key tracker
  notation.cljs           ; VexFlow v5 grand-staff SVG renderer & accidental styling
  ui.cljs                 ; Replicant view components, control bar, imperative VexFlow mount
src/omkamra/piano_trainer.cljs  ; Browser entrypoint (`init`), hot-reload-safe wiring & timers
```

---

## 3. Music Theory, Scales, Spelling & Difficulty Tiers

### Scales (`scale` selector)
Include `"Random"` (picks a concrete scale uniformly for each new exercise) plus all 48 standard tonal scales:
- **Major (12):** C, G, D, A, E, B, F#, Db, Ab, Eb, Bb, F *(preferring standard key-signature spellings: Db over C#, F# over Gb, Bb/Eb/Ab over enharmonic sharp keys).*
- **Natural Minor (12):** A, E, B, F#, C#, G#, Eb, Bb, F, C, G, D *(relative major key signature).*
- **Harmonic Minor (12):** same roots as natural minor; uses relative minor key signature with inline accidental raising the 7th degree.
- **Melodic Minor (12):** same roots as natural minor; ascending raises 6th & 7th, descending reverts to natural minor with explicit cautionary/inline accidentals where needed.

Group `<select>` options with `<optgroup>` labels (`Random`, `Major`, `Natural Minor`, `Harmonic Minor`, `Melodic Minor`).

### Enharmonic Spelling & Key Signatures
- Every note in an exercise carries **both**:
  - `:midi` (integer 0–127) — authoritative for audio playback and grading.
  - `:spell` (e.g., `{:letter :f :acc :sharp :octave 4}`) — authoritative for engraving.
- Key signatures are derived from the concrete scale's key signature (number of sharps/flats and VexFlow key string such as `"G"`, `"Bb"`, `"F#m"`).
- **Inline accidentals:** only draw `#`, `b`, `♮`, `x`, or `bb` when a note's spelling differs from the active key signature or cancels a prior accidental earlier in the same exercise (matching standard single-measure engraving rules).
- **User-played notes (right staff):**
  - If a played MIDI note matches a target note in the current step, inherit that target note's `:spell` and `:clef` so correct notes match the left staff identically.
  - Otherwise (wrong or extra note), spell diatonically relative to the active key signature (preferring sharps in sharp keys, flats in flat keys, and sharp/natural default in C major / A minor) and assign clef deterministically (`>= 60` treble, `< 60` bass).

### Difficulty Tiers & Independent Octave Range
Keep **`:difficulty`** strictly as one of four complexity tiers, and keep **`minMidi` / `maxMidi`** independent in persisted settings so overriding the range never erases the complexity tier:
- Selecting a **Difficulty** preset updates `:difficulty` **and** resets `minMidi` / `maxMidi` to that preset's default range.
- Adjusting the **Low** / **High** octave selectors updates `minMidi` / `maxMidi` only (preserving `:difficulty`).
- **Range validation:** clamp `minMidi` and `maxMidi` to `[33, 96]` (`A1`–`C7`) and enforce a minimum span of **12 semitones** (`maxMidi - minMidi >= 12`). When the user sets `Low` too close to or above `High`, clamp the opposite bound automatically so the range is always valid.

| Difficulty Tier | Default Range (MIDI) | Intervals | Chords (Block & Broken) | Melodies / Motifs | Scales / Progressions |
| --- | --- | --- | --- | --- | --- |
| **Beginner** (`:beginner`) | C3–C5 (48–72) | Up to 5th | Root-position triads | 3–4 notes | 5-note pentachord (9 steps up+down); root-position triads |
| **Elementary** (`:elementary`) | F2–G5 (41–79) | Up to octave | Triads (root, 1st, 2nd inversions) | 4–5 notes | 1-octave scale (15 steps up+down); root-position triads |
| **Intermediate** (`:intermediate`) | C2–C6 (36–84) | Up to octave | Triads & 7th chords (incl. inversions) | 5–7 notes | 1–2 octave scales; voice-led progressions |
| **Advanced** (`:advanced`) | A1–C7 (33–96) | Up to 10th | Triads & 7th chords (mostly inverted, wide voicings) | 6–8 notes | 2-octave scales (29 steps up+down); voice-led progressions |

If a custom `minMidi`–`maxMidi` span is narrower than a tier's ideal exercise (e.g., `Intermediate` with only a 1-octave custom range), generators gracefully adapt (e.g., reduce 2-octave scale to 1 octave or pentachord, or pick an octave/inversion that fits) rather than looping or emitting out-of-range notes.

### Clef Assignment (Grand Staff)
- Default split point: MIDI 60 (**Middle C4**) and above → `:treble`; below 60 → `:bass`.
- For cohesive single-hand chords/scales/motifs, keep the entire group on one clef when practical (e.g., if most notes sit below C4 and span stays comfortable on bass clef, keep on bass clef).
- For contrary-motion scales, explicitly assign the left-hand voice to `:bass` and right-hand voice to `:treble`.
- All target clef choices are stored directly on each target note so left and right staves match for correct plays.

---

## 4. Exercise Types (10)

Each generated exercise produces:
```clojure
{:id monotonic-id
 :type keyword
 :scale scale-spec          ; concrete scale chosen (never :random)
 :key-signature vexflow-key ; e.g. "D", "Fm"
 :label "D major — Block Triad (1st inv.)" ; concise descriptive label
 :steps [{:notes [{:midi 62 :spell ... :clef :treble} ...]} ...]
 :playback [{:midi 62 :start-ms 0 :duration-ms 550 :velocity 92} ...]}
```

All 10 entries in the exercise-type `<select>`:

1. **Single Notes (`:single-notes`)**
   - Strictly 1 step containing 1 diatonic note inside `[minMidi, maxMidi]`.
2. **Intervals — Melodic (`:intervals-melodic`)**
   - 2 sequential steps (ascending or descending, diatonic within the scale, max span by difficulty tier).
3. **Intervals — Harmonic (`:intervals-harmonic`)**
   - 1 step containing 2 simultaneous notes played together (matched with the chord time window).
4. **Chords — Block (`:chords-block`)**
   - 1 step containing 3 notes (triad) or 4 notes (seventh chord) played simultaneously.
   - Inversion complexity scales directly with `:difficulty`:
     - `:beginner`: root-position triads only.
     - `:elementary`: triads (root, 1st, or 2nd inversion).
     - `:intermediate`: triads and 7th chords (root, 1st, 2nd, or 3rd inversion).
     - `:advanced`: predominantly inverted triads and 7th chords (1st, 2nd, 3rd inversions; occasional root).
5. **Chords — Broken / Arpeggiated (`:chords-broken`)**
   - Sequential single-note steps built from the same chord & inversion tiers as `:chords-block`:
     - `:beginner` / `:elementary`: ascending or descending (3 steps for triad).
     - `:intermediate` / `:advanced`: ascending, descending, or up-and-down arpeggio (apex played once).
6. **Short Melodies (`:melodies`)**
   - Sequential single-note steps (length by difficulty tier: 3–4, 4–5, 5–7, 6–8) using stepwise motion with occasional small leaps (≤ 5th), ending on a stable scale degree (1, 3, or 5) when practical.
7. **Scales (`:scales`)**
   - Sequential single-note steps ascending then descending with the **apex tonic played once** (9 steps for 5-note pentachord, 15 steps for 1-octave, 29 steps for 2-octave).
   - Melodic minor ascends with raised 6th/7th and descends with natural 6th/7th.
8. **Contrary-Motion Scales (`:contrary-motion-scales`)**
   - Starts on a shared tonic pitch (unison `#{tonic}`) and moves symmetrically outward in opposite diatonic directions (right hand ascends on `:treble`, left hand descends on `:bass`), then returns inward to the unison tonic (apex played once).
   - For **unison steps** (start and end, where both hands play the same MIDI pitch), the step contains two notation entries (one per clef) whose distinct MIDI set has size 1 (`#{60}`), so simultaneous-step detection uses `(> (count (set (map :midi notes))) 1)` — a single key press completes the unison step cleanly and renders cleanly on the right staff.
   - **Classically idiomatic minor rule:** For `:natural-minor`, use natural minor in both hands. For `:harmonic-minor` **and** `:melodic-minor`, use **harmonic minor** (raised 7th) in both hands — matching standard piano conservatory practice (ABRSM/RCM) where contrary-motion minor scales avoid clashing raised vs. natural 6th/7th degrees. Indicate this clearly in the exercise label (e.g., `"A harmonic minor — Contrary Motion (selected: A melodic minor)"`).
   - If the active `[minMidi, maxMidi]` range cannot fit a full 1-octave contrary span around a tonic (e.g., `Beginner` `C3–C5` with tonic near an edge), pick a tonic centered in range and fall back to a 5-note (pentachord) contrary-motion pattern so every step stays strictly in bounds.
9. **Diatonic Chord Progressions (`:progressions`)**
   - 3–4 block chord steps from common templates transposed to the active scale:
     - **Major:** `I–IV–V–I`, `I–V–vi–IV`, `ii–V–I`, `I–vi–IV–V`
     - **Natural Minor:** strictly diatonic `i–iv–v–i`, `i–VI–III–VII`, `i–iv–VII–III` (minor `v` matches the natural minor scale without unrequested accidentals)
     - **Harmonic Minor:** classical minor with raised leading-tone `V` and diminished `ii°`: `i–iv–V–i`, `ii°–V–i`, `i–VI–ii°–V`
     - **Melodic Minor:** classical cadential minor using major `V` for resolution (`i–iv–V–i`, `ii°–V–i`, `i–iv–V–VI`), raising the 7th (and 6th where idiomatic in ascending/predominant harmony) with explicit inline accidentals.
   - Root-position triads for `:beginner` / `:elementary`; smooth voice-led inversions for `:intermediate` / `:advanced`.
10. **Neighbor / Passing Tone Motifs (`:neighbor-passing`)**
    - 3–5 sequential single-note steps built around a clear tonal pattern inside the scale:
      - Upper/lower neighbor (e.g., `E–F–E`, `E–D–E`)
      - Passing tone (e.g., `C–D–E`, `G–F–E`)
      - Double neighbor / enclosure (e.g., `F–D–E`, `:intermediate` / `:advanced`)

---

## 5. Matching, Grading & Session State Machine

### Pure State Machine (`omkamra.piano-trainer.session`)
States:
- `:idle` — initial state before first exercise is created.
- `:playing-prompt` — target audio is scheduled/playing on **channel 0**.
  - On the **first user Note On**, deterministically stop remaining channel-0 prompt playback and process that Note On immediately (transitioning into `:awaiting-input` / `:collecting-chord` / committing the step).
  - When scheduled prompt playback ends naturally, transition `:playing-prompt -> :awaiting-input` **only if** still in `:playing-prompt` with a matching `:token` (never clobbering `:collecting-chord` or `:waiting-*`).
- `:awaiting-input` — waiting for the next user step (`step-idx < N`).
- `:collecting-chord` — active when the current target step expects `> 1` **distinct** MIDI pitches (`(> (count (set (map :midi notes))) 1)`) and the user has pressed at least 1 note for this step. A timer window (`chord-window-ms`, default `180 ms`) runs from the first Note On in the step, tagged with `[token step-idx]`.
- `:waiting-advance` — all `N` steps played and **all green**; wait `advance-delay-ms` (default `900 ms`), then generate & play a new exercise.
- `:waiting-retry` — all `N` steps played and **at least one red**; wait `retry-delay-ms` (default `1000 ms`), clear the right staff, keep the **same** exercise, and replay it.

### Step Matching Rules
- **Order & count:** Compare user step `i` strictly against target step `i` for `i = 0 .. N-1`.
- **Pitch & octave:** Compare sets of `:midi` integers. Rhythm, tempo, duration, and MIDI velocity are ignored.
- **Velocity 0 Note On:** Per MIDI spec, treat Note On with `velocity == 0` as Note Off (never as a played note).
- **Sustain pedal (CC 64):** Ignored for grading; forwarded to FluidSynth **channel 1** only when echo is enabled. On exercise reset/switch, send CC 64 = 0 on channel 0 (and release prompt notes on channel 0).
- **Single-pitch target step (`distinct-count == 1`, incl. unison contrary-motion steps):**
  - Each Note On immediately commits a 1-note user step `#{midi}` at `step-idx`.
  - Match iff `#{midi} == target-midi-set`.
- **Multi-pitch simultaneous target step (`distinct-count > 1`):**
  - First Note On transitions to `:collecting-chord`, schedules a `chord-window-ms` (`180 ms`) timeout tagged `[token step-idx]`, and collects distinct MIDI Note Ons received during the window into `pending-notes`.
  - Commit the step when the window timer fires (wait for the full window so a slightly rolled chord with an accidental extra key pressed 40 ms later is captured accurately as a red wrong step rather than spilling into the next step).
  - Match iff `pending-notes == target-midi-set` (missing note or extra note marks the step `:red`).
  - Duplicate Note On for the same MIDI number inside the same window is deduplicated.
- **After step `N-1` is committed:**
  - Ignore further Note Ons during `:waiting-advance` / `:waiting-retry`.
  - All `:green` → `:waiting-advance`. Any `:red` → `:waiting-retry`.
- **Control actions & stale timer protection:**
  - Every new exercise, Replay, Next, or setting change increments a monotonic `:token`, cancels all pending prompt timers, cancels any pending `[token step-idx]` chord-window timer, and cancels any transition timer. All timer callbacks are no-ops if their `:token` (and `:step-idx` for chord windows) no longer matches current state.
  - **Replay:** keeps current exercise, clears right staff, resets `step-idx` to 0, replays target audio on channel 0.
  - **Next:** generates and plays a fresh exercise.
  - **Changing Exercise Type, Scale, Difficulty, or Low/High Range:** persists settings, generates a fresh exercise, and plays it.
  - **Toggling `Show target notes`:** updates left-staff visibility immediately without resetting the current attempt.

### Ear-Training Visibility Rules
- **`Show target notes` checked (`true`):** all left-staff steps render normally.
- **`Show target notes` unchecked (`false`):**
  - Left staff still renders clefs, key signature, brace, and barlines so both staves remain aligned.
  - All target steps are masked with neutral placeholder `?` markers (without revealing pitch height on the staff).
  - On `:waiting-retry`, target stays hidden (respecting the checkbox) so the user listens again and retries by ear; checking the box reveals the target immediately at any time.

---

## 6. Audio Engine (`js-synthesizer` / FluidSynth WASM)

- Uses `js-synthesizer` backed by `AudioWorkletNodeSynthesizer` so synthesis runs off the main thread.
- **Separate MIDI channels (both initialized to GM Program 0 — Acoustic Grand Piano):**
  - **Channel 0:** exercise prompt playback (`midiProgramChange(0, 0)`). Cancelling or stopping prompt playback only sends `midiNoteOff` / `midiAllNotesOff` / CC 64 = 0 on **channel 0**, never interrupting user-held notes.
  - **Channel 1:** live user MIDI / keyboard echo (`midiProgramChange(1, 0)`).
- **Mandatory initialization order:**
  1. Create `AudioContext` (may start `"suspended"` per autoplay policy).
  2. Sequentially `await audioContext.audioWorklet.addModule(libfluidsynthUrl)` **then** `await audioContext.audioWorklet.addModule(workletUrl)`.
  3. Instantiate `new JSSynth.AudioWorkletNodeSynthesizer()`.
  4. `await synth.init(audioContext.sampleRate)`.
  5. `const node = synth.createAudioNode(audioContext)` (wires the `MessagePort`) and connect `node.connect(audioContext.destination)`.
  6. Only **after** `createAudioNode`, call `await synth.loadSFont(bufferClone)` and initialize `midiProgramChange(0, 0)` and `midiProgramChange(1, 0)`.
- **Explicit audio states:** `:no-soundfont`, `:loading-engine`, `:loading-soundfont`, `:ready`, `:suspended` (needs gesture), `:error` (with human-readable message).
- **Startup & deferred initial playback:**
  - On page load, generate the initial exercise immediately (so the UI and staves render instantly without waiting for a ~148 MB SF2 load).
  - Mark `prompt-pending? = true` with the initial exercise's `:token`.
  - When **both** the SF2 reaches `:ready` **and** `AudioContext` is `"running"`, play the current exercise's prompt **only if** `prompt-pending?` is still true and `:token` still matches (i.e., the user has not already started playing, hit Replay/Next, or switched exercises).
  - On first pointerdown, keydown, or MIDI event, resume a `"suspended"` `AudioContext`; while `:suspended`, display a subtle clickable `"Click to enable audio"` prompt.
- **Transactional SoundFont loading & `ArrayBuffer` detachment safety ("Load soundfont..."):**
  1. Read selected file into `rawBuffer` (`ArrayBuffer`).
  2. Validate non-empty and `.sf2` header (`RIFF` at bytes 0–3, `sfbk` at bytes 8–11). On failure, show error banner and leave both active synth and IndexedDB untouched.
  3. Keep the **existing** IndexedDB record untouched while testing the new SF2.
  4. **Clone** the buffer before transfer (`rawBuffer.slice(0)`) because `loadSFont` posts/transfers the buffer across the `MessagePort` and may detach the caller's `ArrayBuffer` (0 bytes).
  5. If a previous SF2 is loaded, call `unloadSFont(oldId)` before `loadSFont(clonedForSynth)` to prevent holding two ~148 MB SoundFonts in WASM memory simultaneously.
  6. **On success:** re-apply `midiProgramChange(0, 0)` and `midiProgramChange(1, 0)`, persist `rawBuffer` (not the transferred clone) + metadata to IndexedDB, update `localStorage` `soundfontMeta`, and set status `:ready`. *(If IndexedDB write hits `QuotaExceededError`, keep the loaded SF2 usable for the current session and show a warning that persistence failed.)*
  7. **On failure** (corrupt SF2 or Emscripten WASM abort/OOM): if the `AudioWorkletNode` threw a fatal/unresponsive error, tear down and recreate the `AudioWorkletNodeSynthesizer` instance; then reload the previously persisted SF2 from IndexedDB (if one exists) to restore working audio, or transition to `:no-soundfont` / `:error` with a clear message if no backup exists.
- **`Clear` soundfont button:**
  - Stop active prompt/echo notes, call `unloadSFont` (if loaded), delete the `"active-soundfont"` record from IndexedDB, remove `soundfontMeta` from `localStorage`, and transition audio state to `:no-soundfont`.
- **Early OOM verification spike:**
  - During implementation Phase 1/2, verify explicitly that `/usr/share/soundfonts/FluidR3_GM.sf2` (148,398,306 bytes) loads cleanly into `AudioWorkletNodeSynthesizer` in Chromium without Emscripten WASM memory exhaustion.
- **No soundfont loaded fallback:**
  - App remains fully usable visually (staves, MIDI/keyboard input, red/green grading, auto-advance/retry) with a clear banner prompting the user to click `"Load soundfont..."`.

---

## 7. Input Handling

### Web MIDI API (`omkamra.piano-trainer.midi`)
- Request `navigator.requestMIDIAccess({sysex: false})`.
- If unavailable or denied, degrade cleanly: show `"Web MIDI unavailable — use computer keyboard"` and keep the app fully functional.
- Listen to `onstatechange` for hot-plug/unplug updates.
- Device selector dropdown: `"All MIDI inputs"` (default) plus each connected input. If a persisted device ID is unplugged, fall back to `"All MIDI inputs"` without throwing or erasing the saved preference.
- Standard channel message parsing:
  - Note On (`0x9n`, vel > 0) → `{:type :note-on :midi note :velocity vel}`.
  - Note Off (`0x8n`) or Note On (`0x9n`, vel == 0) → `{:type :note-off :midi note}`.
  - Control Change (`0xBn`, cc == 64) → `{:type :sustain :value val}`.

### Computer Keyboard Fallback — Tracker Layout (`omkamra.piano-trainer.keyboard`)
Classic tracker layout anchored at `:base-octave` (default `3`, so `Z` = C3 / MIDI 48 and `Q` = C4 / MIDI 60), mapped via physical `event.code`:

- **Lower octave (`base-octave`, offsets 0..16):**
  - `KeyZ`=0 (C), `KeyS`=1 (C#), `KeyX`=2 (D), `KeyD`=3 (D#), `KeyC`=4 (E), `KeyV`=5 (F), `KeyG`=6 (F#), `KeyB`=7 (G), `KeyH`=8 (G#), `KeyN`=9 (A), `KeyJ`=10 (A#), `KeyM`=11 (B), `Comma`=12 (C+1), `KeyL`=13 (C#+1), `Period`=14 (D+1), `Semicolon`=15 (D#+1), `Slash`=16 (E+1)
- **Upper octave (`base-octave + 1`, offsets 12..28):**
  - `KeyQ`=12 (C+1), `Digit2`=13 (C#+1), `KeyW`=14 (D+1), `Digit3`=15 (D#+1), `KeyE`=16 (E+1), `KeyR`=17 (F+1), `Digit5`=18 (F#+1), `KeyT`=19 (G+1), `Digit6`=20 (G#+1), `KeyY`=21 (A+1), `Digit7`=22 (A#+1), `KeyU`=23 (B+1), `KeyI`=24 (C+2), `Digit9`=25 (C#+2), `KeyO`=26 (D+2), `Digit0`=27 (D#+2), `KeyP`=28 (E+2)
- **Octave shift:** `BracketLeft` (`[`, down) and `BracketRight` (`]`, up), clamped to `base-octave` in `[1..6]`. Display hint: `Keys: C3–E5 ([ / ] to shift)`.
- **Safety & focus rules (avoiding button focus traps):**
  - Ignore events when `event.repeat` is true or modifier keys (`ctrlKey`, `metaKey`, `altKey`) are held.
  - Only ignore tracker keys when `event.target` is a text/select control (`SELECT`, `TEXTAREA`, `[contenteditable]`, or text-like `INPUT` such as `text`/`search`/`number`/`file`). Do **not** ignore piano keys when focus rests on a `BUTTON` or checkbox `INPUT`, and call `.blur()` after button clicks / checkbox changes so pressing **Replay**, **Next**, or toggling checkboxes never silently disables keyboard playing. (Preserve `Space`/`Enter` activation on focused buttons.)
  - Track `code -> active-midi` so `keyup` sends `noteOff` for the exact originally-triggered MIDI pitch even if the user shifted octaves mid-hold.
  - Release all held keyboard notes on `window.blur`.

---

## 8. Grand Staff Rendering (`vexflow` v5) & Replicant Bridge

### Page Shell & Hot-Reload Hygiene
`omkamra.dev.frontend.shadow/page-response` returns a bare `<body>` containing only `<script>` tags (no `#app` div, no `<title>`, no CSS).
- `omkamra.piano-trainer/init` must:
  1. Set `document.title = "Piano Trainer"`.
  2. Idempotently ensure a single `<style id="piano-trainer-styles">` element and a single `<div id="app">` mount root exist.
  3. Store global runtime state, listener cleanup fns, and timers in `defonce` atoms so Shadow hot reloads tear down old `window` `keydown`/`keyup`/`blur` listeners before attaching new ones (no duplicate listeners or stacked timers).

### Replicant ↔ VexFlow Imperative Bridge
- Render each grand staff as an empty leaf container element with `:replicant/key` (e.g., `"target-staff"` / `"input-staff"`), `:replicant/on-mount`, and `:replicant/on-update`.
- Keep the VexFlow render input as a small pure data snapshot (`{:key-signature ... :steps ... :results ... :hidden? ... :pending-notes ... :active-idx ...}`). Skip redrawing when the snapshot is value-equal to the last rendered snapshot stored on the container (so unrelated audio/MIDI status updates never flicker or rebuild SVGs).

### VexFlow v5 Engraving Details
- **Font bundling (no external CDN):** Verify during the build spike which VexFlow v5 entry point bundles Bravura/Academico cleanly in Shadow CLJS (`vexflow` vs `vexflow-bravura` + `VexFlow.loadFonts` / `document.fonts.ready`). Re-render once fonts are ready so glyphs never appear as missing boxes.
- **Grand staff layout:**
  - Top stave: `treble` clef + active key signature.
  - Bottom stave: `bass` clef + active key signature.
  - Left connector: `brace` + single line connector; right connector: single line connector.
  - No time signature drawn (rhythm/meter is not graded).
- **Vertical alignment & empty `0 / N` right staff:**
  - Treat each exercise as `N` evenly-spaced musical slots (quarter-note ticks inside soft `Voice`s with `num_beats = N`).
  - For each slot `i`, place `:treble` notes in the treble voice and `:bass` notes in the bass voice; if a voice is empty at slot `i`, insert a `GhostNote` spacer.
  - **Empty right-staff safety:** When `0 / N` steps have been played (or when a voice has only `GhostNote`s), do **not** hand an all-`GhostNote` voice to `Formatter` (which can throw/misalign in VexFlow). Instead render faint invisible/transparent placeholder quarter notes or skip voice formatting and draw empty placeholder dots/markers positioned from stave bounds for unplayed slots (and `?` markers for hidden left-staff target slots).
- **VexFlow v5 color styling (noteheads + accidentals):**
  - `StaveNote.setStyle(...)` does **not** color attached `Accidental` modifiers in VexFlow v5. Style notehead/stem **and** every attached `Accidental` instance explicitly with `acc.setStyle({fillStyle: color, strokeStyle: color})` so green (`#15803d`) and red (`#b91c1c`) marks color the entire glyph cleanly.
  - Pending chord notes during `:collecting-chord` render in neutral blue-gray (`#475569`).
- **Dynamic width, ledger lines & auto-scroll:**
  - Compute SVG width from `N` with generous spacing (so 29-step 2-octave scales stay crisp and readable).
  - Pad top/bottom vertically so ledger lines for `A1`–`C7` never clip.
  - Inside horizontally scrollable staff cards, auto-scroll smoothly so the current/most recently played step stays visible.

---

## 9. UI Layout & Persistence

### Top Control Bar (compact wrapping header)
1. Exercise type `<select>` (10 entries)
2. Scale `<select>` (`<optgroup>`s: `Random`, `Major`, `Natural Minor`, `Harmonic Minor`, `Melodic Minor`)
3. Difficulty `<select>` (`Beginner`, `Elementary`, `Intermediate`, `Advanced`)
4. Range `<select>`s (`Low` / `High`, `A1`–`C7`, clamped to ≥ 12-semitone span)
5. `Show target notes` checkbox
6. `Play my input` checkbox (channel-1 echo toggle)
7. MIDI input `<select>`
8. `Load soundfont...` button + filename badge (+ `Clear` button when loaded)
9. `Replay` and `Next` buttons

### Status Strip & Main Area
- **Status strip:** audio state (incl. clickable `"Click to enable audio"` or `"Load soundfont..."` prompt), MIDI status, tracker key hint (`Keys: C3–E5 ([ / ] to shift)`), and exercise feedback (`Correct! Next exercise…`, `Try again — listen closely`, or descriptive label when target is visible / after completion).
- **Main area (two equal side-by-side cards):**
  - Left card: **Target** grand staff SVG
  - Right card: **Your input** grand staff SVG (with step counter e.g. `2 / 5`)

### Persistence Schema
- **`localStorage` key:** `omkamra.piano-trainer.settings.v1`
```json
{
  "version": 1,
  "exerciseType": "single-notes",
  "scaleId": "C-major",
  "difficulty": "elementary",
  "minMidi": 41,
  "maxMidi": 79,
  "showTarget": true,
  "echoInput": true,
  "midiInputId": "all",
  "keyboardBaseOctave": 3,
  "soundfontMeta": {
    "name": "FluidR3_GM.sf2",
    "size": 148398306,
    "lastModified": 1700000000000
  }
}
```
- Unknown enum values, missing keys, wrong types, invalid JSON, out-of-range MIDI bounds, or `localStorage` errors gracefully fall back to defaults.
- **`IndexedDB` database:** `omkamra-piano-trainer`, version `1`, object store `soundfonts`, record key `"active-soundfont"` storing `{name, size, lastModified, data: ArrayBuffer}`.
- On startup, if `soundfontMeta` exists and IndexedDB returns the record, load it automatically. If IndexedDB is empty or errors, clear stale `soundfontMeta` and show the `"Load soundfont..."` prompt.

---

## 10. Error Handling & Edge Cases Checklist

- **Corrupt / non-SF2 / `.sf3` file selected:** validate `RIFF`/`sfbk` header + non-empty; catch `loadSFont` errors; preserve prior working SF2 (reloading from IndexedDB if unloaded or recreating worklet on fatal abort).
- **`ArrayBuffer` detachment:** clone before `loadSFont`; persist original buffer to IndexedDB only after `loadSFont` succeeds.
- **Large SF2 (`FluidR3_GM.sf2` ~148 MB) memory / quota:** unload prior SF2 before loading new one; catch `QuotaExceededError` on IndexedDB write (still usable for current session with warning).
- **Startup race (slow SF2 load + suspended `AudioContext`):** deferred initial prompt gated by `prompt-pending?` and `:token`.
- **Prompt vs user note cutoff:** channel 0 = prompt, channel 1 = user echo.
- **Missing Web MIDI API / denied permission / unplug mid-session:** graceful degradation to keyboard mode; fallback to `"All MIDI inputs"`.
- **Button/checkbox focus trap:** tracker keys stay active after clicking Replay/Next/checkboxes; only suppressed in text/select/contenteditable inputs.
- **Key held across octave shift or window blur:** release exact originally-triggered MIDI note.
- **Rolled chords, unison steps & double strikes:** simultaneous detection uses distinct MIDI cardinality `> 1`; `180 ms` window tagged `[token step-idx]`; deduplicate identical MIDI pitches in the same window; ignore extra Note Ons during `:waiting-advance` / `:waiting-retry`.
- **Stale timers:** monotonic `:token` guards prompt playback, prompt completion, chord windows, and advance/retry transitions.
- **Narrow custom range:** generators clamp/adapt octave count or pick centered tonic without infinite loops or out-of-range notes.
- **VexFlow empty right staff & colored accidentals:** avoid all-`GhostNote` `Formatter` errors; explicitly color `Accidental` modifiers.
- **Extreme pitches / ledger lines / 29-step scales:** generous vertical padding and horizontal auto-scrolling.
- **Shadow hot reload:** `defonce` state and listener teardown prevent duplicate keyboard/MIDI listeners.

---

## 11. Testing & Verification Strategy

### Unit Tests (JVM via dev REPL / `clojure.test`)
Run `src/omkamra/piano_trainer/*_test.clj` directly in the running dev JVM:
1. **`music_test.clj`:** MIDI ↔ pitch conversion; key-signature counts & VexFlow strings for all 48 scales; diatonic spelling inside sharp & flat keys; raised 6th/7th in harmonic/melodic minor; inline accidental suppression vs natural cancellation; chord/inversion formulas.
2. **`exercises_test.clj`:** All 10 exercise types × representative scales × all 4 difficulty tiers (plus tight 12-semitone custom range): non-empty valid steps, all MIDI numbers inside bounds, expected cardinality/inversions per difficulty tier, `:playback` notes match `:steps`, apex tonic played once on scales/arpeggios, unison contrary-motion tonic has distinct MIDI set size 1, classical minor rules for progressions and contrary motion.
3. **`session_test.clj`:** Single-note green/red grading; velocity 0 treated as Note Off; unison step completes on 1 press; multi-pitch chord windowing (in-window match, missing note → red, extra note in window → red, duplicate deduplicated); first user Note On stops prompt playback; natural prompt-end transition never clobbers `:collecting-chord` / `:waiting-*`; transition to `:waiting-advance` only when all steps green; `:waiting-retry` keeps same exercise; ignores input during transition waits; Replay resets right staff without changing target; Next/settings change bumps `:token` invalidating old timers and chord windows.
4. **`persistence_test.clj`:** Round-trip valid settings; independent `:difficulty` vs `minMidi`/`maxMidi`; clamping when `Low >= High` or span < 12; recovery to defaults for missing/corrupt/out-of-range/unknown fields.

### Build, Audio Spike & Browser Verification
1. **Dependency & cache hygiene:** After adding `js-synthesizer` / `vexflow` to `package.json`, install npm packages; after editing `shadow-cljs.edn`, restart the dev JVM (per R6), and remove `.shadow-cljs` if Shadow cache is stale after dependency changes (per R7).
2. **First compile & asset check:** Start `:on-demand-http` and request `/omkamra/piano-trainer` (or run `shadow.cljs.devtools.api/compile :omkamra.piano-trainer`) before subsequent `omkamra.dev.frontend/recompile!` calls (since `recompile!` expects an active watch). Verify `/omkamra/piano-trainer` and `/omkamra/piano-trainer/dev/assets/{libfluidsynth,worklet}` (plus any `.wasm` route) return `200` with proper `Content-Type` headers.
3. **Lint & format:** Run `clj-kondo` and `cljfmt` on changed paths (per R4).
4. **FluidSynth 148 MB SF2 spike:** Confirm `/usr/share/soundfonts/FluidR3_GM.sf2` loads cleanly into `AudioWorkletNodeSynthesizer` without WASM OOM, persists into IndexedDB without `ArrayBuffer` detachment, and reloads automatically after page refresh.
5. **Automated browser checks (`omkamra.dev.playwright`):**
   - Zero console/page errors; both grand staves render treble/bass clefs, key signature, and brace with bundled VexFlow fonts.
   - Change scale to G major → 1 sharp appears on both staves; reload → G major remains selected.
   - Switch across exercise types (`:single-notes`, `:chords-block` across difficulties, `:contrary-motion-scales`, `:progressions`, `:scales`) → left staff updates with expected structure and auto-scrolls cleanly on 29-step scales.
   - Play correct notes via tracker keyboard → notes + accidentals render green, wait fires, next exercise loads.
   - Play wrong note (including after clicking **Replay** / toggling a checkbox to confirm no button focus trap) → note + accidental render red, completes remaining steps, waits, clears right staff, keeps same exercise.
   - Uncheck `Show target notes` → target notes hidden uniformly on left staff.
   - Shift keyboard octave (`[` / `]`) while holding a key → no stuck notes.
   - Upload `/usr/share/soundfonts/FluidR3_GM.sf2` via file chooser → audio status reaches `:ready` / `:suspended`, filename badge appears, persists across reload, and `Clear` button removes it cleanly and returns to `:no-soundfont`.
6. **Manual hardware check:** Test with physical MIDI keyboard (hot-plug, device selector, block chords, sustain pedal, `Play my input` echo toggle, and listening to FluidSynth grand piano output).

### Acceptance Criteria
- [ ] `:omkamra.piano-trainer` compiles cleanly in Shadow CLJS and loads at `/omkamra/piano-trainer` with zero console errors.
- [ ] Left and right grand staves render treble/bass clefs, brace, and active key signature via bundled `vexflow` v5 (no external CDN), with empty `0 / N` right staff rendering cleanly.
- [ ] All 10 exercise types generate valid, classically spelled exercises across all 48 scales + `"Random"`, with inversions scaling in `:chords-block` / `:chords-broken` by `:difficulty` and classical minor rules in `:progressions` / `:contrary-motion-scales`.
- [ ] `:difficulty` and `minMidi`/`maxMidi` persist independently, enforce ≥ 12-semitone span, and adapt cleanly to narrow ranges.
- [ ] `Show target notes` checkbox toggles visibility uniformly across all exercises without resetting the current attempt.
- [ ] Matching ignores rhythm/tempo/velocity, uses distinct-pitch cardinality `> 1` for simultaneous `180 ms` chord windows, colors noteheads **and** accidentals green/red as played, advances only when all `N` steps are green, and repeats the same exercise on any red step.
- [ ] FluidSynth WASM (`js-synthesizer`) uses channel 0 for prompt and channel 1 for echo, loads `/usr/share/soundfonts/FluidR3_GM.sf2` cleanly via `"Load soundfont..."` with safe cloning/rollback, persists in IndexedDB across reloads, supports `Clear`, commits no `.sf2` to git, and works visually with no SF2 loaded.
- [ ] Web MIDI input (with device selector, hot-plug, graceful fallback) and classic tracker keyboard fallback (with `[` / `]` octave shift, no button focus trap, blur/repeat/text-input guards) both work.
- [ ] Settings persist in `localStorage` and recover cleanly from corrupt data.
- [ ] All JVM unit tests under `src/omkamra/piano_trainer/*_test.clj` pass via the dev REPL.
