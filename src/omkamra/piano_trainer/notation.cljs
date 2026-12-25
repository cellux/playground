(ns omkamra.piano-trainer.notation
  "VexFlow v5 grand-staff engraving for the target and input staves.

  The renderer is imperative (VexFlow owns the SVG) and is driven by a small
  pure snapshot built by `ui`:

      {:key-signature \"C\"
       :slots [{:treble [{:midi 60 :spell {...} :clef :treble}]
                :bass []
                :color :green} ...]
       :active-idx 2}

  A `:hidden` note (e.g. `{:hidden true}`) is drawn as a transparent
  placeholder carrying a `?` annotation, so ear-training mode keeps both staves
  aligned without revealing pitch height."
  (:require ["vexflow" :as vf]
            [omkamra.piano-trainer.music :as music]))

(def colors
  {:green "#15803d"
   :red "#b91c1c"
   :pending "#475569"})

(def step-spacing 64)
(def left-margin 140)

(defn- transparent-style []
  #js {:fillStyle "transparent" :strokeStyle "transparent"})

(defn- plain-note [clef notes]
  (vf/StaveNote.
   #js {:keys (clj->js (mapv #(music/note-key (:spell %)) notes))
        :duration "q"
        :clef (name clef)
        :autoStem true}))

(defn- placeholder-note [clef]
  (let [key (if (= clef :treble) "b/4" "d/3")
        note (vf/StaveNote. #js {:keys #js [key] :duration "q"
                                 :clef (name clef) :autoStem true})]
    (.setStyle note (transparent-style))
    note))

(defn- hidden-note [clef]
  (let [note (placeholder-note clef)
        annotation (vf/Annotation. "?")]
    (.setVerticalJustification annotation 1)
    (.addModifier note annotation)
    note))

(defn- ghost-note []
  (vf/GhostNote. #js {:duration "q"}))

(defn- slot-note [clef slot real?]
  (let [notes (get slot clef)]
    (cond
      (some :hidden notes) (hidden-note clef)
      (seq notes) (plain-note clef notes)
      real? (ghost-note)
      :else (placeholder-note clef))))

(defn- style-note! [^js note color]
  (let [style #js {:fillStyle color :strokeStyle color}]
    (.setStyle note style)
    (doseq [^js modifier (.getModifiers note)]
      (when (= "Accidental" (.getCategory modifier))
        (.setStyle modifier style)))))

(defn- style-voice! [^js voice slots]
  (doseq [[note slot] (map vector (.getTickables voice) slots)]
    (when-let [color (:color slot)]
      (style-note! note (get colors color color)))))

(defn- draw-voices! [context slots ^js treble-stave bass-stave key-signature _width]
  (let [treble-real? (boolean (some (comp seq :treble) slots))
        bass-real? (boolean (some (comp seq :bass) slots))
        slot-count (count slots)
        treble-notes (mapv #(slot-note :treble % treble-real?) slots)
        bass-notes (mapv #(slot-note :bass % bass-real?) slots)
        make-voice (fn [] (vf/Voice. #js {:numBeats slot-count :beatValue 4}))
        treble-voice (doto (make-voice)
                       (.setMode (.-SOFT (.-Mode vf/Voice)))
                       (.setStave treble-stave))
        bass-voice (doto (make-voice)
                     (.setMode (.-SOFT (.-Mode vf/Voice)))
                     (.setStave bass-stave))]
    (doseq [note treble-notes] (.addTickable treble-voice note))
    (doseq [note bass-notes] (.addTickable bass-voice note))
    (doseq [[voice real?] [[treble-voice treble-real?] [bass-voice bass-real?]]]
      (when real?
        (.applyAccidentals vf/Accidental (clj->js [voice]) key-signature)))
    (style-voice! treble-voice slots)
    (style-voice! bass-voice slots)
    (let [formatter (vf/Formatter.)
          note-width (max 120 (- (.getNoteEndX treble-stave)
                                 (.getNoteStartX treble-stave)
                                 16))]
      (.joinVoices formatter (clj->js [treble-voice bass-voice]))
      (.format formatter (clj->js [treble-voice bass-voice]) note-width)
      (.draw treble-voice context)
      (.draw bass-voice context))))

(defn render-grand-staff!
  "Render `snapshot` into DOM element `el`. Returns the SVG width used."
  [^js el {:keys [key-signature slots active-idx] :or {slots []}}]
  (let [slot-count (max 1 (count slots))
        width (max 480 (+ left-margin 60 (* slot-count step-spacing)))
        height 320]
    ;; The Renderer constructor appends its SVG to `el`, so clear first.
    (set! (.-innerHTML el) "")
    (let [renderer (vf/Renderer. el (.-SVG (.-Backends vf/Renderer)))
          _ (.resize renderer width height)
          context (.getContext renderer)
          treble-stave (vf/Stave. 20 30 (- width 40))
          bass-stave (vf/Stave. 20 150 (- width 40))]
      (doto treble-stave
        (.addClef "treble")
        (.addKeySignature (or key-signature "C"))
        (.setContext context))
      (doto bass-stave
        (.addClef "bass")
        (.addKeySignature (or key-signature "C"))
        (.setContext context))
      (let [brace (vf/StaveConnector. treble-stave bass-stave)
            right (vf/StaveConnector. treble-stave bass-stave)]
        (doto brace (.setType "brace") (.setContext context) (.draw))
        (doto right (.setType "singleRight") (.setContext context) (.draw)))
      (.draw treble-stave context)
      (.draw bass-stave context)
      (when (seq slots)
        (draw-voices! context slots treble-stave bass-stave key-signature width)
        (when (some? active-idx)
          (let [index (max 0 (min (dec (count slots)) active-idx))
                x (+ left-margin (* index step-spacing))]
            (.setAttribute el "data-active-x" (str x))))))
    width))
