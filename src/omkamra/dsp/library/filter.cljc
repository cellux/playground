(ns omkamra.dsp.library.filter
  "Filters: one-pole, biquad, and state-variable."
  (:require [omkamra.dsp :as dsp]))

;; A named state-record shape, declared once and reused by a state declaration.
;; The shorthand field list gives :float fields initialised to 0.0. The linker
;; resolves the `:struct` reference and inlines the fields.
(dsp/defstruct one-pole-state
  [previous])

(dsp/defn one-pole
  "A reusable one-pole *module*. Because it is stateful, each call site owns its
  own `previous` (D19), so a voice can hold several independent one-poles. It is
  also a process entry (N14), so the module can be played directly.
"
  {:state [{:name previous
            :init 0.0
            :next (+ sample (* coefficient previous))}]
   :process {:controls [{:name coefficient}]}}
  [sample coefficient]
  (+ sample (* coefficient previous)))

;; RBJ biquad lowpass as a module. Its history lives in a named record so the
;; update order is explicit and visible: the output is computed from the current
;; history, then the history shifts. Direct Form I; the coefficients are
;; recomputed each sample, because controls are per-sample in this architecture.
(dsp/defstruct biquad-state
  [x1 x2 y1 y2])

(dsp/defn biquad
  "RBJ biquad lowpass, Direct Form I. The history lives in a record so the update
  order is explicit, and the coefficients are recomputed per sample because
  controls are per-sample in this architecture."
  {:state [{:name s :struct biquad-state}]
   :process {:controls [{:name cutoff} {:name q}]}}
  [sample cutoff q]
  (let [w0 (* 6.283185307179586 (/ cutoff sample-rate))
        cosw (cos w0)
        alpha (/ (sin w0) (* 2.0 q))
        a0 (+ 1.0 alpha)
        b0n (/ (- 1.0 cosw) (* 2.0 a0))
        b1n (/ (- 1.0 cosw) a0)
        ;; a1 = -2*cos(w0) and a2 = 1-alpha; the subtraction is folded into these
        ;; signs so the recursion is a plain sum.
        a1n (/ (* 2.0 cosw) a0)
        a2n (/ (- alpha 1.0) a0)
        y (+ (+ (+ (+ (* b0n sample)
                      (* b1n (:x1 s)))
                   (* b0n (:x2 s)))
                (* a1n (:y1 s)))
             (* a2n (:y2 s)))]
    (do
      (set! (:x2 s) (:x1 s))
      (set! (:x1 s) sample)
      (set! (:y2 s) (:y1 s))
      (set! (:y1 s) y)
      y)))

;; A module with several *outputs*. The Chamberlin state-variable filter yields
;; lowpass, bandpass, and highpass at once; the return is a named record, erased
;; at lowering, so each call site simply gets one local per output.
(dsp/defstruct svf-state
  [low band])

(dsp/defstruct svf-output
  [low band high])

(dsp/defn state-variable-filter
  "Chamberlin state-variable filter: one pass yields lowpass, bandpass, and
  highpass together (a record return), so the three outputs share one history.

  Stable while the cutoff stays below a sixth of the sample rate *and* the
  damping `q` exceeds `f / (2 - f^2/2)`, where `f = 2 sin(pi fc/fs)`. The cutoff
  bound alone is not sufficient: at `fc = fs/6`, `f` is 1 and `q` must exceed
  2/3, below which the filter can run away."
  {:state [{:name s :struct svf-state}]
   :return-type svf-output
   :process {:controls [{:name cutoff} {:name q}]}}
  [sample cutoff q]
  (let [f (* 2.0 (sin (* 3.141592653589793 (/ cutoff sample-rate))))
        q1 (/ 1.0 q)
        low (+ (:low s) (* f (:band s)))
        high (- (- sample low) (* q1 (:band s)))
        band (+ (* f high) (:band s))]
    (do
      (set! (:low s) low)
      (set! (:band s) band)
      {:low low :band band :high high})))

(dsp/defn biquad-multimode
  "One biquad, four responses. A single feedback history suffices because only
  one mode is active at a time, and all four responses share the RBJ
  denominator: `mode` selects lowpass (0), bandpass (1), highpass (2), or notch
  (3). Lowpass mode is bit-identical to `biquad`, which the tests assert.
"
  {:state [{:name s :struct biquad-state}]
   :process {:controls [{:name cutoff} {:name q} {:name mode :type :int}]}}
  [sample cutoff q mode]
  (let [w0 (* 6.283185307179586 (/ cutoff sample-rate))
        cosw (cos w0)
        alpha (/ (sin w0) (* 2.0 q))
        a0 (+ 1.0 alpha)
        a1n (/ (* 2.0 cosw) a0)
        a2n (/ (- alpha 1.0) a0)
        b0 (if (< mode 1)
             (/ (- 1.0 cosw) (* 2.0 a0))
             (if (< mode 2)
               (/ alpha a0)
               (if (< mode 3)
                 (/ (+ 1.0 cosw) (* 2.0 a0))
                 (/ 1.0 a0))))
        b1 (if (< mode 1)
             (/ (- 1.0 cosw) a0)
             (if (< mode 2)
               0.0
               (if (< mode 3)
                 (/ (- 0.0 (+ 1.0 cosw)) a0)
                 (/ (* -2.0 cosw) a0))))
        ;; Only the bandpass differs in the sign of its second numerator term.
        b2 (if (= mode 1) (- 0.0 b0) b0)
        y (+ (+ (+ (+ (* b0 sample)
                      (* b1 (:x1 s)))
                   (* b2 (:x2 s)))
                (* a1n (:y1 s)))
             (* a2n (:y2 s)))]
    (do
      (set! (:x2 s) (:x1 s))
      (set! (:x1 s) sample)
      (set! (:y2 s) (:y1 s))
      (set! (:y1 s) y)
      y)))
