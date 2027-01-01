(ns omkamra.dsp.tests.struct-support
  "Nested `dsp/defstruct` shapes a definition reaches across namespaces.

  Exists so `omkamra.dsp.tests.structs` can prove a struct in one namespace is
  embedded by a struct in another, resolved through the defining namespace's own
  alias and refer snapshot (`§3.1`) — which a same-namespace struct does not
  exercise."
  (:require [omkamra.dsp :as dsp]))

;; A named constant a struct field's `:init` may read.
(def base-gain 1.5)

(dsp/defstruct lfo-state
  "A nested shape: two scalars."
  [phase rate])

(dsp/defstruct leaf-state
  "A shape an inline record wraps."
  [depth])
