(ns omkamra.dsp.render-target
  "What the sequencing layer renders (N3).

  A sequencer drives a *render target*: something that holds voices, takes note
  and parameter events, and renders a block. There are two of them — a
  `omkamra.dsp.synth.pool` voice pool and a live instrument
  (`omkamra.dsp.instrument.program`) — and the sequencer must treat both the
  same way without reading their representation.

  It used to tell them apart by `(map? pool-or-pools)`, which is wrong in both
  directions: a live instrument *is* a map, so a single instrument was mistaken
  for a routing table, and a map is the sequencer's own shape for several pools,
  so the test could never be a capability test. A protocol is one, and it is open:
  a host with its own target implements these seven methods and the sequencer
  drives it.

  The width and precision methods are what let one sequencer hold a mono pool, a
  stereo pool, and a stereo instrument: it renders whatever the target declares,
  and refuses a set of targets that disagree rather than mixing widths by
  accident (see `omkamra.dsp.sequencer`).")

(defprotocol RenderTarget
  (target-channels [target]
    "How many output channels `target-render!` writes.

    A mono pool returns 1, a stereo pool 2, and a live instrument the width of
    its post-mix chain. Every buffer the sequencer allocates for a target is that
    many planes.")
  (target-f64? [target]
    "True when the target's buffers hold doubles rather than floats.

    A target is bound to one physical element type for its whole life, so the
    sequencer can check that a set of targets agrees before audio starts instead
    of failing inside a kernel on the first block.")
  (target-max-block-frames [target]
    "The longest block the target guarantees it can render.

    The sequencer renders blocks no longer than the smallest of its targets', so
    a section that renders whole blocks never clamps.")
  (target-note-on! [target note velocity channel]
    "Start `note` at `velocity` on `channel`. The return value is the target's
    (a pool's voice index), and is not part of the sequencing contract.")
  (target-note-off! [target note channel]
    "Release `note` on `channel`. A note no voice is playing is ignored.")
  (target-set-shared-parameter! [target name value]
    "Set shared parameter `name` to `value`, if the target declares it as
    `:shared`. A parameter the target does not declare is ignored: an event is
    broadcast to every target, and a target that does not know a name is not an
    error.")
  (target-render! [target output frames sample-rate]
    "Render `frames` samples into `output`, which is `target-channels` planes
    (mono, the one array).

    `output` is the caller's, at least `frames` long, and the target *clears* it
    before mixing, so one target renders straight into a block and the sequencer
    sums the rest."))

(defn render-target?
  "True when `value` can be rendered by a sequencer.

  A host asks this rather than `(map? value)` — a live instrument and a routing
  table are both maps, and only this distinguishes what a value *is* from what it
  contains."
  [value]
  (satisfies? RenderTarget value))
