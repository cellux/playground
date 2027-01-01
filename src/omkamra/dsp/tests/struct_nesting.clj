(ns omkamra.dsp.tests.struct-nesting
  "A `dsp/defstruct` that embeds another namespace's struct and an inline record.

  Used by `omkamra.dsp.tests.structs` to prove recursive resolution across a
  namespace alias and through an inline `:fields` record (`§3.1`)."
  (:require [omkamra.dsp :as dsp]
            [omkamra.dsp.tests.struct-support :as support]))

(dsp/defstruct voice-state
  "Two scalars and a nested `lfo-state` reached through the alias `support`."
  [{:name lfo :struct support/lfo-state}
   {:name gain :type :float :init 0.0}])

(dsp/defstruct gain-state
  "A field initializer that names another namespace's ordinary `def` constant."
  [{:name g :type :float :init support/base-gain :size 1}])

(dsp/defstruct wrapper-state
  "An inline record field that itself names another namespace's struct."
  [{:name inner :fields [{:name leaf :struct support/leaf-state}
                         {:name tag :type :int :init 0}]}])
