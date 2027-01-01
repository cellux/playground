(ns omkamra.dsp.harness.cdp
  "Heap measurement through the Chrome DevTools Protocol, and what it can see.

  `PLAN.md` §7 asks for two things a page cannot answer about itself: how many
  bytes a render path allocates, and whether the `AudioWorkletGlobalScope` a
  worklet renders in can be measured at all. This namespace is both, and it is
  where what Chromium *actually* exposes is written down rather than assumed.

  ## Measuring allocation

  A page's own JavaScript cannot read what it allocated: `performance.memory` is
  coarse, window-only, and needs a Chromium flag to be precise at all, and
  `performance.measureUserAgentSpecificMemory` needs a cross-origin-isolated
  page. CDP can. `HeapProfiler.collectGarbage` forces a collection and
  `Runtime.getHeapUsage` reports the heap in bytes, so the *growth* across a
  warmed loop, with a collection in front of every sample, is what that loop
  allocated. It is a coarse instrument — anything still reachable, and any
  collection the runtime schedules during the loop, moves the number — which is
  why `growth` takes the smallest of several rounds (`D119`) and why a budget
  built on it is documented next to its measurement rather than trusted.

  ## Measuring the worklet isolate

  `AudioWorkletProcessor.process` runs in an `AudioWorkletGlobalScope`, a
  separate V8 isolate in the renderer, so a page-level heap reading does not see
  it. That is why §7 hedges, and the hedge is the right one. Chromium does
  *expose* the scope: `Target.setAutoAttach` with `:flatten true` makes each
  installed adapter announce itself as a `Target.attachedToTarget` whose
  `targetInfo.type` is `\"worklet\"`, with a `sessionId` for the child session.
  It is not in `Target.getTargets`, so that announcement is the only way to learn
  it exists.

  What does not work is *addressing* it. Playwright's `CDPSession` — the whole of
  what spel exposes, through `cdp-send`/`cdp-on` — sends with the session's own
  id and takes no `sessionId` argument, so a flattened child session cannot be
  reached through it; and the legacy `Target.sendMessageToTarget` bridge is
  accepted by this Chromium and never answers, which is a measurement
  (`attachment` reports it) rather than an assumption.

  So the runtime zero-allocation check is taken the way §7 permits when the
  isolate cannot be reached: **the adapter's own `process()`, on the page's main
  thread, through the same served module and the same registration path a worklet
  uses**. `attachment` records what the attach attempt saw, so the caveat is part
  of the result instead of a footnote."
  (:refer-clojure :exclude [send])
  (:require [clojure.data.json :as json]
            [com.blockether.spel.core :as spel]
            [com.blockether.spel.page :as page]))

(defn session
  "A CDP session bound to `page`, or a spel anomaly map."
  [page]
  (page/new-cdp-session page))

(defn send
  "Send a CDP command, returning its result with string keys."
  ([session method] (spel/cdp-send session method))
  ([session method params] (spel/cdp-send session method params)))

(defn detach!
  "Detach `session`."
  [session]
  (spel/cdp-detach! session))

(defn collect-garbage!
  "Force a V8 collection on `session`'s isolate."
  [session]
  (send session "HeapProfiler.collectGarbage"))

(defn heap-used
  "The isolate's used heap in bytes, or `nil` when CDP did not answer."
  [session]
  (get (send session "Runtime.getHeapUsage") "usedSize"))

(defn growth
  "Bytes `run!` allocated, as the smallest of `rounds` measured rounds.

  `run!` is a no-argument function that performs the work *once* — for a browser
  call, a thunk that evaluates one round in the page. Every round is measured the
  same way: force a collection, read the heap, run, read it again. The difference
  is what the work allocated, and the smallest difference is the least
  contaminated one, for the reason `D119` gives — a collection the runtime
  happens to schedule during one round, or a round that ran while something else
  in the page also allocated, only ever makes a round read *higher*.

  Returns `{:bytes n :rounds [...]}`; `:bytes` is `nil` when CDP never answered,
  which is unsupported rather than zero."
  ([session run!] (growth session run! 3))
  ([session run! rounds]
   (let [samples (mapv (fn [_]
                         (collect-garbage! session)
                         (let [before (heap-used session)
                               _ (run!)
                               after (heap-used session)]
                           (when (and before after) (- after before))))
                       (range rounds))]
     {:bytes (when (every? some? samples) (apply min samples))
      :rounds samples})))

(defn version
  "The browser's own version, or nil.

  Recorded beside a measurement so a browser upgrade is a fact in the result
  rather than a mystery in a change: an allocation figure taken from V8's heap
  moves with the engine (Trap `DSP-T12`), and a counter that is engine-independent
  still wants say *which* engine produced the run."
  [session]
  (let [v (send session "Browser.getVersion")]
    (when (and (map? v) (not (spel/anomaly? v)))
      (select-keys (into {} (map (fn [[k val]] [(keyword k) val]) v))
                   [:product :revision :userAgent :jsVersion]))))

(defn attachment
  "Attach to `session`'s subordinate targets and report what answered.

  `Target.setAutoAttach` with `:flatten true` announces every child target,
  AudioWorklet global scopes included, as `Target.attachedToTarget` events. This
  collects them for the lifetime of the returned function — call it after the
  page has installed whatever worklets it wants, then call `detach!` on the
  session.

  The result is a map:

  - `:types`      the `targetInfo.type` of every announcement, in order;
  - `:sessions`   how many announcements carried a `sessionId`;
  - `:worklets`   the ids of the announcements that were `\"worklet\"` targets,
    which is what says the isolate exists;
  - `:addressable?` always `false`: Playwright's `CDPSession` cannot send to a
    child session (see the namespace docstring), so the ids are evidence and not
    a handle. The key is here so a caller reads the limitation rather than
    discovering it.

  Returns a function of no arguments that reports what was seen so far, so a
  caller can read it after the page has done its work."
  [session]
  (let [seen (atom [])]
    (spel/cdp-on session "Target.attachedToTarget"
                 (fn [event] (swap! seen conj event)))
    (send session "Target.setAutoAttach"
          {"autoAttach" true "waitForDebuggerOnStart" false "flatten" true})
    (fn []
      (let [events @seen
            types (mapv #(get-in % ["targetInfo" "type"]) events)
            worklets (keep #(when (= "worklet" (get-in % ["targetInfo" "type"]))
                              (get-in % ["targetInfo" "targetId"]))
                           events)]
        {:types types
         :sessions (count (filter #(get % "sessionId") events))
         :worklets (vec worklets)
         :addressable? false}))))

(defn message-to-target
  "Try the legacy bridge to a child session, and say whether it answered.

  `Target.sendMessageToTarget` is how a *non*-flattened child session was driven
  before the flattened protocol existed. This Chromium accepts the command and
  never delivers `Target.receivedMessageFromTarget`, so the bridge is dead here;
  the request/response pair is measured rather than remembered, because a future
  Chromium could revive it and a future Playwright could expose child sessions
  properly. Returns `{:accepted? :answered?}`."
  [session session-id expression]
  (let [received (atom [])]
    (spel/cdp-on session "Target.receivedMessageFromTarget"
                 (fn [event] (swap! received conj (get event "message"))))
    (let [result (send session "Target.sendMessageToTarget"
                       {"sessionId" session-id
                        "message" (json/write-str
                                   {"id" 1
                                    "method" "Runtime.evaluate"
                                    "params" {"expression" expression}})})]
      (Thread/sleep 250)
      {:accepted? (and (map? result) (not (spel/anomaly? result)))
       :answered? (boolean (seq @received))})))
