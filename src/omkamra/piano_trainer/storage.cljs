(ns omkamra.piano-trainer.storage
  "Browser persistence: localStorage for settings and IndexedDB for the
  user-supplied .sf2 bytes.

  Browsers never expose a local filesystem path, so the SoundFont the user picks
  is persisted with `put` and re-loaded on startup. Every operation is guarded so
  a denied/absent storage API degrades to in-memory defaults."
  (:require [omkamra.piano-trainer.persistence :as persistence]))

;;; ---------------------------------------------------------------------------
;;; localStorage
;;; ---------------------------------------------------------------------------

(defn load-settings
  "Read and normalize persisted settings, falling back to defaults."
  []
  (try
    (if-let [raw (.getItem js/localStorage persistence/storage-key)]
      (persistence/normalize (js->clj (js/JSON.parse raw) :keywordize-keys true))
      persistence/default-settings)
    (catch :default _error
      persistence/default-settings)))

(defn save-settings!
  "Persist settings; storage failures are non-fatal."
  [settings]
  (try
    (.setItem js/localStorage
              persistence/storage-key
              (js/JSON.stringify (clj->js (persistence/encode settings))))
    (catch :default _error
      nil)))

;;; ---------------------------------------------------------------------------
;;; IndexedDB
;;; ---------------------------------------------------------------------------

(defn- supported? []
  (exists? js/indexedDB))

(defn- request->promise [^js request & [^js transaction]]
  (js/Promise.
   (fn [resolve reject]
     (let [settled (atom false)
           done (fn [f v]
                  (when-not @settled
                    (reset! settled true)
                    (f v)))]
       (set! (.-onsuccess request) (fn [_] (done resolve (.-result request))))
       (set! (.-onerror request) (fn [_] (done reject (or (.-error request)
                                                          (js/Error. "IndexedDB request failed")))))
       (when transaction
         (set! (.-onerror transaction)
               (fn [_] (done reject (or (.-error transaction)
                                        (js/Error. "IndexedDB transaction failed")))))
         (set! (.-onabort transaction)
               (fn [_] (done reject (or (.-error transaction)
                                        (js/Error. "IndexedDB transaction aborted"))))))))))

(defn- open-db []
  (js/Promise.
   (fn [resolve reject]
     (if-not (supported?)
       (reject (js/Error. "IndexedDB is unavailable"))
       (let [request (.open js/indexedDB
                            persistence/indexeddb-name
                            persistence/indexeddb-version)]
         (set! (.-onupgradeneeded request)
               (fn [_]
                 (let [db (.-result request)]
                   (when-not (.contains (.-objectStoreNames db)
                                        persistence/soundfont-store)
                     (.createObjectStore db persistence/soundfont-store)))))
         (set! (.-onsuccess request) (fn [_] (resolve (.-result request))))
         (set! (.-onerror request) (fn [_] (reject (.-error request)))))))))

(defn- with-store
  "Run `f` with an IndexedDB object store and transaction. Rejections propagate."
  [mode f]
  (-> (open-db)
      (.then (fn [db]
               (let [transaction (.transaction db persistence/soundfont-store mode)
                     store (.objectStore transaction persistence/soundfont-store)]
                 (f store transaction))))))

(defn- normalize-loaded-record [^js record]
  (if-not (and record (.-data record))
    (js/Promise.resolve nil)
    (let [data (.-data record)]
      (if (instance? js/Blob data)
        (.then (.arrayBuffer data)
               (fn [buf]
                 #js {:name (.-name record)
                      :size (.-size record)
                      :lastModified (.-lastModified record)
                      :data buf}))
        (js/Promise.resolve record)))))

(defn load-soundfont
  "Return a Promise of the persisted `{name, size, lastModified, data ArrayBuffer}`
  JS record, or nil when none is stored or IndexedDB is unavailable."
  []
  (-> (with-store
        "readonly"
        (fn [store tx]
          (request->promise (.get store persistence/active-soundfont-key) tx)))
      (.then normalize-loaded-record)
      (.catch (fn [_error] nil))))

(defn save-soundfont!
  "Persist `{:name :size :lastModified :data ArrayBuffer}` as a Blob so large
  SoundFonts (e.g. 148 MB FluidR3_GM.sf2) bypass Chromium's ~128 MB inline
  IndexedDB value limit. Resolves true on success and false on failure."
  [{:keys [name size lastModified data]}]
  (-> (with-store
        "readwrite"
        (fn [store tx]
          (let [blob (if (instance? js/Blob data)
                       data
                       (js/Blob. #js [data]))]
            (request->promise
             (.put store
                   #js {:name name
                        :size size
                        :lastModified lastModified
                        :data blob}
                   persistence/active-soundfont-key)
             tx))))
      (.then (fn [_] true)
             (fn [_error] false))))

(defn clear-soundfont!
  "Delete the persisted SoundFont record."
  []
  (-> (with-store
        "readwrite"
        (fn [store tx]
          (request->promise (.delete store persistence/active-soundfont-key) tx)))
      (.catch (fn [_error] nil))))
