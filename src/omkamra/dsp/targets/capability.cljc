(ns omkamra.dsp.targets.capability
  "What each compilation target can actually serve (D29).

  A target that cannot honour a requested option must say so at compile time
  rather than quietly ignoring it or substituting something else. This namespace
  is the single place that fact lives: `targets` declares what each target
  serves, `problems` turns an effective option set into data, and `describe`
  renders it for a human.

  Two deliberate omissions.

  The **operator set** is absent. Every builtin is served on all four targets —
  by a native intrinsic or by an emulation (D14) — so a table whose entries all
  say `true` would be untestable code. The backends' own `:default` methods stay
  the backstop for a gap that appears later, and adding `:operators` here is a
  one-line change if one does.

  The **target** itself is absent, because the option schema already restricts it
  to `#{:interpreter :jvm :js :wasm}`. There is no reachable unknown target.

  Because `dsp/compile` derives defaults *from the target*, an effective option is
  always one the target serves, so an unsupported value can only have been asked
  for explicitly — which is exactly the condition worth failing on."
  (:require [clojure.string :as str]
            [omkamra.dsp.capabilities :as capabilities]))

(def targets
  "Per-target capabilities. Only real differences belong here.

  `:wasm-math` is precision-dependent because a lookup table is addressed by a
  byte stride and so has no f64 form; `:calls?` is whether the backend emits a
  call from a call site or evaluates the linked call graph itself (D47).
  `:float->int` is the narrowing policy each backend can emit: the interpreter
  only the bitwise-exact `:saturating`, the three code generators also the faster
  `:native`."
  {:interpreter {:entries #{:function :process}
                 :calls? false
                 :float->int #{:saturating}
                 :data true
                 :execution #{:frame :block}}
   :jvm {:entries #{:function :process}
         :calls? true
         :float->int #{:saturating :native}
         :data true
         ;; Ext 4: a block body runs once per call and owns its `frame`, so the
         ;; backend emits no loop around it. The same process method serves both
         ;; executions.
         :execution #{:frame :block}}
   :js {:entries #{:function :process}
        :calls? true
        :float->int #{:saturating :native}
        :data true
        :execution #{:frame :block}}
   :wasm {:entries #{:process}
          :calls? true
          :float->int #{:saturating :native}
          :data true
          :execution #{:frame :block}
          :wasm-math {:f32 #{:polynomial :table}
                      :f64 #{:polynomial}}}})

;; The *list* of targets is the authority in `omkamra.dsp.capabilities`; this
;; table is the authority for what each one serves. They must not drift, or a
;; target the option schema admits would have no capabilities here (or a stale
;; entry would linger). Failing loudly at load is the point: the alternative is
;; a target that silently serves nothing.
(let [declared (set capabilities/target-ids)
      tabulated (set (keys targets))]
  (when-not (= declared tabulated)
    (throw (ex-info "target capability table does not match capabilities/target-ids"
                    {:declared declared :tabulated tabulated}))))

(defn calls?
  "Whether `target`'s backend emits a call from a call site, rather than
  evaluating the linked call graph itself (D47).

  The interpreter executes the graph, so nothing is inlined for it; a
  code-generating backend emits a call and keeps the callee unless it asked to be
  copied or no method can take it."
  [target]
  (boolean (get-in targets [target :calls?])))

(defn- served-names
  [values]
  (str/join ", " (sort-by str values)))

(defn- describe-one
  [{:keys [capability requested supported precision]}]
  (case capability
    :entry
    (str "it serves " (served-names supported) " entries, not " requested)

    :wasm-math
    (str "it serves :wasm-math " (served-names supported) " at " precision
         ", not " requested)

    :float->int
    (str "it serves :float->int " (served-names supported) ", not " requested)

    :data
    "it does not yet serve external typed data buffers"

    :execution
    (str "it serves :execution " (served-names supported) ", not "
         requested)))

(defn problems
  "Unsupported requests for `target`, as data.

  Takes effective options, and returns one map per unsupported capability so a
  caller can report all of them at once rather than one compile at a time."
  [{:keys [target entry precision data?] :as options}]
  ;; The target's declarations and the caller's requests need distinct names.
  ;; Binding both to `checks` would compare the table against itself and make
  ;; the check quietly unreachable.
  (let [{:keys [entries wasm-math float->int data execution]} (targets target)
        requested-wasm-math (:wasm-math options)
        requested-float->int (:float->int options)
        requested-execution (:execution options)
        wasm-math-at (get wasm-math precision)]
    (cond-> []
      (and entry (seq entries) (not (contains? entries entry)))
      (conj {:capability :entry :requested entry :supported entries})

      ;; A target that declares no `:wasm-math` at all (every target but
      ;; `:wasm`) serves none, so a request for it must be refused rather than
      ;; silently ignored (CURRENT_STATUS bug 9).
      (and requested-wasm-math
           (not (contains? (or wasm-math-at #{}) requested-wasm-math)))
      (conj {:capability :wasm-math :requested requested-wasm-math
             :precision precision :supported (or wasm-math-at #{})})

      ;; The default `:saturating` is served everywhere, so only an explicit
      ;; `:native` on a target that cannot emit it -- the interpreter -- reaches
      ;; here.
      (and requested-float->int
           (not (contains? (or float->int #{}) requested-float->int)))
      (conj {:capability :float->int :requested requested-float->int
             :supported (or float->int #{})})

      ;; A definition that declares external data buffers (Ext 1) needs a target
      ;; that can serve them; requesting one on a target that cannot is refused
      ;; here rather than deep inside a backend.
      (and data? (not data))
      (conj {:capability :data :requested true :supported false})

      ;; A block-mode process (Ext 4) needs a target that runs the body once;
      ;; the JVM backend's once-per-frame method is deferred, so it is refused
      ;; here rather than emitting a frame loop it does not want.
      (and requested-execution
           (not (contains? (or execution #{}) requested-execution)))
      (conj {:capability :execution :requested requested-execution
             :supported (or execution #{})}))))

(defn describe
  "One sentence naming every unsupported request and what the target serves."
  [problems target]
  (str "DSP target " target " cannot serve the requested options: "
       (str/join "; " (map describe-one problems))))
