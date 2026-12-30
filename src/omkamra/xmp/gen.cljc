(ns omkamra.xmp.gen
  "The player kernel's generator (D66): one written body, one compiled kernel
  per *config*.

  A DSP body is captured as data, so it cannot consult a Clojure flag: the
  choice between an ideal and a faithful mixer has to be made when the body is
  *expanded*, which is what `defplayer-variants` is for. It lives in its own
  namespace because a ClojureScript build expands it from Clojure, and a
  `.cljc` file cannot use its own `#?(:clj ...)` macro."
  (:require ;; `clojure.walk` is used only by the `:clj` half below, which a
            ;; `:cljs` analysis does not read.
   #_{:clj-kondo/ignore [:unused-namespace]}
   [clojure.walk :as walk]))

#?(:clj
   (do
     (def mixer-leaves
       "Which concrete mixer leaves each mixer mode names. A kernel template
  writes the *ideal* names; a config that asks for `:faithful` rewrites those,
  which is how one written body becomes a second compiled kernel."
       {:ideal {}
        :faithful {'mixer/arm-gains 'mixer/arm-gains-faithful
                   'mixer/voice-frame 'mixer/voice-frame-faithful
                   'mixer/voice-gains 'mixer/voice-gains-faithful}})

     (defn- vary-form
       "One `(dsp/defn ...)` form for one config: the body with the config's
  leaves substituted and the definition renamed by `suffix`."
       [form suffix config]
       (walk/postwalk-replace
        (get mixer-leaves (:mixer config))
        (list* (first form) (symbol (str (nth form 1) suffix)) (drop 2 form))))

     (defmacro defplayer-variants
       "Define the player kernel once per config in `configs` — a seq of
  `[suffix config]` — from one written body.

  `form` is the whole `(dsp/defn ...)`, and this rewrites only the names a
  config selects (`mixer-leaves`) and renames the definition, so every other
  line is shared. Two kernels exist rather than one with a runtime branch
  because a DSP body is captured as data and cannot consult a Clojure flag."
       [configs form]
       `(do
          ~@(for [[suffix config] configs]
              (vary-form form suffix config))))))
