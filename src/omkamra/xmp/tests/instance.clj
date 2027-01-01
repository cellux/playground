(ns omkamra.xmp.tests.instance
  "A compiled kernel, and how to ask it what its voices hold.

  Two things every test that plays this kernel needs, and neither of them is its
  subject: the instance itself, and a way to read a state slot out of it.

  **One instance per target.** Compiling a kernel costs about two seconds — the
  whole body is lowered to portable IR, then to bytecode, then to a class — and
  that cost has nothing to do with the module being played. The kernel's *source*
  does not depend on the module either: only its data regions do. So a target is
  compiled once and its instance is handed out again, which is what makes a
  suite that plays a hundred fixtures practical. It is `def`, not `defonce`, on
  purpose: a reload preserves `defonce` values, and an instance compiled from the
  *previous* source would outlive an edit to the kernel (XMP-T9).

  **Reading a voice.** A test wants to ask the kernel what a voice holds —
  `:voices.period`, the position, the volume — and the answer is a state slot.
  Which slot depends on the *target*, and the ABI is explicit about both halves
  of that:

  * `:records` is the physical layout: each record field's frozen `:offset`, so
    a record array's field for channel `c` is `offset + c`. Both targets agree on
    this, which is why a reader starts here;
  * the state that offset indexes is not the same shape. The interpreter's is one
    flat `^objects` array; the compiled targets keep one array per storage type,
    and `:state-layout`'s `:entries` say which logical range is in which one.

  This is test support, shared by the kernel's own tests and the reference
  comparison, so that neither has to know which target it is talking to. A test
  that wants to *be* the interpreter can still ask for it; it just has to read
  the state the same way."
  (:require [omkamra.dsp :as dsp]
            [omkamra.dsp.instance :as instance]
            [omkamra.xmp.kernel :as kernel]))

(def ^:private instances
  "One compiled kernel per target, and the reason a suite can afford to play
  hundreds of fixtures: see the namespace docstring."
  (atom {}))

(defn kernel
  "A compiled instance of the player kernel for `target` and mixer `mode`,
  compiled once per pair and handed out again.

  `mode` selects the kernel *config* the generator emits
  (`omkamra.xmp.kernel`'s `defplayer-variants`): `:ideal` is the default, and
  `:faithful` is the `xmp-compatible` one that reproduces `libxmp`'s own
  fixed-point arithmetic (D66).

  The caller uploads its own data: the instance is shared, so it is the caller's
  module that decides what is in it, and a caller reusing one must `dsp/reset!`
  before it initialises — otherwise the next module inherits the last one's
  voices and program counter."
  ([target] (kernel target :ideal))
  ([target mode]
   (or (get @instances [target mode])
       (let [definition (if (= mode :faithful)
                          #'kernel/kernel-faithful
                          #'kernel/kernel)
             artifact (dsp/compile definition {:target target :entry :process
                                               :precision :f32})]
         (swap! instances assoc [target mode] artifact)
         artifact))))

;; Reading a state field out of a kernel is `omkamra.dsp.instance`'s job now
;; (`§3.10`): one implementation serves every suite and target, handles the
;; interpreter's primitive arena and the compiled targets' typed arrays, and
;; returns `:boolean` slots as booleans on both. These are the names the xmp
;; tests have always called.

(defn record-offsets
  "Where each named state field of a kernel lives, by its dotted keyword path:
  `:voices.pos-int`, `:player.row`. Offsets are *logical* state indices — the
  interpreter's are its flat array's and the compiled targets' are the layout's
  keys."
  [artifact]
  (instance/record-offsets artifact))

(defn reader
  "A reader for one record field of one channel of `artifact`, whichever target
  is behind it: `((reader artifact) :voices.period 0)`."
  [artifact]
  (instance/state-reader artifact))
