(ns omkamra.dsp.forms
  "Predicates over DSP source forms.

  These are front-end, target-neutral questions asked of a body *form* before it
  is lowered. The linker asks whether a definition touches a process buffer, to
  decide whether a call needs the buffer parameter; IR lowering asks the same of
  an inlined body. One walk, one answer, so the two cannot disagree about which
  calls need the extra argument.")

(defn buffer-access-form?
  "True when `form` is, or contains, a process-buffer access.

  `buffer-load` and `buffer-store` are the only forms that name a process
  buffer, and a call is a buffer access exactly when one of them appears
  anywhere inside it."
  [form]
  (cond
    (seq? form) (or (contains? #{'buffer-load 'buffer-store} (first form))
                    (some buffer-access-form? form))
    (vector? form) (some buffer-access-form? form)
    (map? form) (some buffer-access-form? (vals form))
    (set? form) (some buffer-access-form? form)
    :else false))
