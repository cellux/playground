(ns omkamra.dsp.harness.library-fixtures
  "Proof and test fixtures moved out of the standard library (N14).

  The nine `omkamra.dsp.library.*` namespaces are the user-facing reference; the
  thin `*-voice` wrappers and the MVP proof definitions that used to live beside
  them are the harness's business and live here instead. `.cljc` on purpose: the
  browser compiles these too, and `harness/equivalence.cljs` seeds them so a
  catalog case whose unit reaches a fixture can link in the page (P13d)."
  (:require [omkamra.dsp :as dsp]
            [omkamra.dsp.combinators :as comb]
            [omkamra.dsp.library.delay]
            [omkamra.dsp.library.envelope]
            [omkamra.dsp.library.filter]))

;; ---------------------------------------------------------------------------
;; Control ramping, as combinators (N9)
;; ---------------------------------------------------------------------------
;;
;; These were once controls declaring `:smooth`/`:slew`, desugared by the
;; compiler into hidden state. `smooth`/`slew` are now pure value combinators, so
;; the proof is the wrapper's own state and the ABI carries only the raw control.

(dsp/defn smoothed-gain-base
  "The gain `smoothed-gain` wraps."
  [sample amount]
  {:process {:controls [{:name amount :default 0.0}]}}
  (* sample amount))

(dsp/def smoothed-gain
  (-> smoothed-gain-base (comb/smooth :amount 0.01)))

(dsp/defn slewed-gain-base
  "The gain `slewed-gain` wraps."
  [sample amount]
  {:process {:controls [{:name amount :default 0.0}]}}
  (* sample amount))

(dsp/def slewed-gain
  (-> slewed-gain-base (comb/slew :amount 0.01)))

;; ---------------------------------------------------------------------------
;; Filter fixtures (N14)
;; ---------------------------------------------------------------------------
;;
;; The library keeps the modules (`one-pole`, `biquad`, `state-variable-filter`)
;; and their shapes; the thin `*-voice` wrappers and the composition proofs that
;; used to sit beside them live here.

(dsp/defn one-pole-record
  "The one-pole, with its state held in a named record rather than a bare slot.
  Field access uses `(:field record)` to read and `(set! (:field record) value)`
  to write."
  [sample coefficient]
  {:state [{:name history :struct omkamra.dsp.library.filter/one-pole-state}]
   :process {:controls [{:name coefficient}]}}
  (let [previous (:previous history)]
    (do (set! (:previous history) (+ sample (* coefficient previous)))
        previous)))

(dsp/defn one-pole-voice
  "Two independent one-poles in parallel, composed only through calls."
  [sample coefficient]
  {:process {:controls [{:name coefficient}]}}
  (* 0.5 (+ (omkamra.dsp.library.filter/one-pole sample coefficient)
            (omkamra.dsp.library.filter/one-pole sample (* 0.5 coefficient)))))

(dsp/defn one-pole-pair
  "A state-free module that calls a stateful one twice, so it owns two call-site
  partitions with no state of its own."
  [sample coefficient]
  (* 0.5 (+ (omkamra.dsp.library.filter/one-pole sample coefficient)
            (omkamra.dsp.library.filter/one-pole sample (* 0.5 coefficient)))))

(dsp/defn one-pole-pair-voice
  "Two pairs, so four independent one-poles: two levels of call-site ownership."
  [sample coefficient]
  {:process {:controls [{:name coefficient}]}}
  (+ (omkamra.dsp.harness.library-fixtures/one-pole-pair sample coefficient)
     (* 0.5 (omkamra.dsp.harness.library-fixtures/one-pole-pair
             sample (* 2.0 coefficient)))))

(dsp/defn filter-voice
  "A stateful biquad and a stateful exponential ADSR composed only through calls."
  [gate cutoff q attack decay sustain release]
  {:process {:controls [{:name cutoff} {:name q}
                        {:name attack} {:name decay}
                        {:name sustain} {:name release}]}}
  (omkamra.dsp.library.filter/biquad
   (omkamra.dsp.library.envelope/exponential-adsr gate attack decay sustain release)
   cutoff q))

(dsp/defn svf-voice
  "A voice using two of the state-variable filter's three outputs."
  [sample cutoff q]
  {:process {:controls [{:name cutoff} {:name q}]}}
  (let [out (omkamra.dsp.library.filter/state-variable-filter sample cutoff q)]
    (+ (:low out) (* 0.5 (:high out)))))

;; ---------------------------------------------------------------------------
;; Delay fixtures (N14)
;; ---------------------------------------------------------------------------

(dsp/defn delay-line-voice
  "The delay-line module used as a process: the control is the port."
  [sample delay]
  {:process {:controls [{:name delay}]}}
  (omkamra.dsp.library.delay/delay-line sample delay))

(dsp/defn delay-line-pair-voice
  "Two independent lines with different delays, proving the call sites do not
  share the buffer."
  [sample delay]
  {:process {:controls [{:name delay}]}}
  (* 0.5 (+ (omkamra.dsp.library.delay/delay-line sample delay)
            (omkamra.dsp.library.delay/delay-line sample (* 2.0 delay)))))

(dsp/defn allpass-delay-line-voice
  [sample delay]
  {:process {:controls [{:name delay}]}}
  (omkamra.dsp.library.delay/allpass-delay-line sample delay))
