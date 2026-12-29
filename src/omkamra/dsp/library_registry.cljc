(ns omkamra.dsp.library-registry
  "The DSP library as a registry seed (P13d).

  This is the one namespace that depends on the library *and* the registry, and
  it is deliberately a leaf: the registry stays generic so the compiler can use
  it without the library in reach, and this is the consumer that reads the
  library in. A page requires it to have the library at hand; the JVM's static
  path does not need it at all, and its dynamic path loads it lazily.

  `ns-publics` is written out once per namespace, with a *literal* symbol,
  because that is what ClojureScript's macro requires: it expands to the
  compiler's own intern list, and only a literal namespace can be named. The
  descriptors it yields are the ones the JVM links — the equivalence check says
  so per definition — so reading them this way cannot drift from the JVM's."
  (:require [omkamra.dsp.library.control]
            [omkamra.dsp.library.delay]
            [omkamra.dsp.library.effect]
            [omkamra.dsp.library.envelope]
            [omkamra.dsp.library.filter]
            [omkamra.dsp.library.math]
            [omkamra.dsp.library.noise]
            [omkamra.dsp.library.oscillator]
            [omkamra.dsp.library.pitch]
            [omkamra.dsp.registry :as registry]))

(def library-namespaces
  "The library's namespaces, in reference order.

  This is the library's inventory, and the one place the nine are written down:
  `omkamra.dsp.library.doc` renders the reference from it, and the test suites
  read it. `library-definitions` below names each namespace again, literally,
  because that is what ClojureScript's `ns-publics` macro needs (see the
  namespace docstring); `tests/library.clj` asserts the two agree, so naming them
  twice cannot drift."
  '[omkamra.dsp.library.math
    omkamra.dsp.library.pitch
    omkamra.dsp.library.oscillator
    omkamra.dsp.library.noise
    omkamra.dsp.library.envelope
    omkamra.dsp.library.filter
    omkamra.dsp.library.delay
    omkamra.dsp.library.control
    omkamra.dsp.library.effect])

(def library-bundle
  "The whole DSP library as one standard namespace bundle (N1/N2).

  Built with the same `registry/bundle` helper user code uses, one `ns-publics`
  per namespace in `library-namespaces` order. A source injects it as
  `:namespaces`, and `library-definitions` is flattened back out of it."
  (apply merge {}
         [(registry/bundle 'omkamra.dsp.library.math
                           (registry/values-of (ns-publics 'omkamra.dsp.library.math)))
          (registry/bundle 'omkamra.dsp.library.pitch
                           (registry/values-of (ns-publics 'omkamra.dsp.library.pitch)))
          (registry/bundle 'omkamra.dsp.library.oscillator
                           (registry/values-of (ns-publics 'omkamra.dsp.library.oscillator)))
          (registry/bundle 'omkamra.dsp.library.noise
                           (registry/values-of (ns-publics 'omkamra.dsp.library.noise)))
          (registry/bundle 'omkamra.dsp.library.envelope
                           (registry/values-of (ns-publics 'omkamra.dsp.library.envelope)))
          (registry/bundle 'omkamra.dsp.library.filter
                           (registry/values-of (ns-publics 'omkamra.dsp.library.filter)))
          (registry/bundle 'omkamra.dsp.library.delay
                           (registry/values-of (ns-publics 'omkamra.dsp.library.delay)))
          (registry/bundle 'omkamra.dsp.library.control
                           (registry/values-of (ns-publics 'omkamra.dsp.library.control)))
          (registry/bundle 'omkamra.dsp.library.effect
                           (registry/values-of (ns-publics 'omkamra.dsp.library.effect)))]))

(def library-definitions
  "The whole DSP library, as `{qualified-id descriptor}`.

  Flattened from `library-bundle`, so the inventory is written down once."
  (registry/bundle-definitions library-bundle))

(defn library-registry
  "A registry seeded with the whole DSP library."
  []
  (registry/seed library-definitions))
