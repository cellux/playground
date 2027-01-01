(ns omkamra.dsp.tests.constant-support
  "Ordinary `def` constants a definition reaches through a namespace alias.

  Exists so `omkamra.dsp.tests.constants` can prove an aliased constant resolves
  through the definition site's `:resolution` snapshot (`§3.5`), which a
  same-namespace constant does not exercise.")

(def rate 0.5)

(def voices 4)

(def enabled true)
