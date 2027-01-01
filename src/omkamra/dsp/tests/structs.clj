(ns omkamra.dsp.tests.structs
  "Recursive `dsp/defstruct` composition and cross-namespace struct dependencies
  (`§3.1`).

  A `dsp/defstruct` may embed another `dsp/defstruct`, in the same namespace or
  through an alias into another one, and the linker resolves the reference
  recursively using the *defining* struct's namespace. The resolved shape keeps
  each nested sub-record's `:struct-name` and refuses a cycle. Verified on the
  JVM through the macro path and through a SCI source string; JavaScript and Wasm
  are checked to lower."
  (:require [clojure.test :refer [deftest is]]
            [omkamra.dsp :as dsp]
            [omkamra.dsp.capture :as capture]
            [omkamra.dsp.linker :as linker]
            [omkamra.dsp.tests.struct-nesting :as nesting]
            [omkamra.dsp.tests.struct-support :as support]))

(defn- render
  [artifact frames]
  (let [out (float-array frames)]
    (dsp/process! artifact {:output out :frames frames
                            :sample-rate 48000.0 :controls []})
    (vec out)))

(defn- refusal
  "The `ex-message` and `ex-data` of compiling `definition`, or `::no-throw`."
  [definition options]
  (try
    (dsp/compile definition options)
    ::no-throw
    (catch clojure.lang.ExceptionInfo failure
      [(ex-message failure) (dissoc (ex-data failure) :dsp/source :dsp/path :form)])))

;; ---------------------------------------------------------------------------
;; Cross-namespace nesting, captured by the macro
;; ---------------------------------------------------------------------------

(dsp/defn nested-accumulator
  "A state record whose struct (`nesting/voice-state`) embeds another
  namespace's struct (`support/lfo-state`), read and written by nested path."
  {:state [{:name v :struct nesting/voice-state}]
   :process {:input false :controls []}}
  []
  (do
    (set-field! v :lfo :rate 2.0)
    (set-field! v :gain 3.0)
    (+ (:gain v) (get-field v :lfo :rate))))

(deftest a-struct-embeds-another-namespaces-struct
  (doseq [target [:interpreter :jvm]]
    (let [artifact (dsp/compile #'nested-accumulator
                                {:target target :entry :process})]
      (is (= [5.0 5.0] (render artifact 2))
          (str (name target) " read and wrote the nested sub-record")))))

(deftest the-nested-struct-runs-on-javascript-and-wasm
  (doseq [target [:js :wasm]]
    (is (some? (dsp/compile #'nested-accumulator {:target target :entry :process}))
        (str (name target) " lowered the nested sub-record"))))

(deftest nested-struct-names-survive-lowering
  (let [artifact (dsp/compile #'nested-accumulator
                              {:target :interpreter :entry :process})
        [record] (get-in artifact [:ir :records])]
    (is (= 'omkamra.dsp.tests.struct-nesting/voice-state (:struct-name record))
        "the top-level record names the struct it was resolved from")
    (is (= 'omkamra.dsp.tests.struct-support/lfo-state
           (get-in record [:sub-records [:lfo]]))
        "the nested sub-record keeps its own struct name")
    (is (= #{[:lfo :phase] [:lfo :rate] [:gain]}
           (set (map :path (:leaves record))))
        "the nested struct's leaves are flattened into the record")))

(deftest a-struct-carries-its-nested-structs-as-dependencies
  (is (= {'omkamra.dsp.tests.struct-support/lfo-state
          'omkamra.dsp.tests.struct-support/lfo-state}
         (linker/external-dependencies nesting/voice-state))
      "a `:struct` field resolves to a real definition dependency")
  (is (= {'omkamra.dsp.tests.struct-support/leaf-state
          'omkamra.dsp.tests.struct-support/leaf-state}
         (linker/external-dependencies nesting/wrapper-state))
      "a `:struct` inside an inline `:fields` record is found too"))

(dsp/defn constant-init-reader
  "A struct whose field `:init` names another namespace's ordinary `def`."
  {:state [{:name g :struct nesting/gain-state}]
   :process {:input false :controls []}}
  []
  (:g g))

(deftest a-struct-field-init-may-name-a-constant-from-another-namespace
  (let [artifact (dsp/compile #'constant-init-reader
                              {:target :interpreter :entry :process})]
    (is (= [support/base-gain support/base-gain]
           (render artifact 2))
        "the field's constant initializer was substituted into the layout")))

;; ---------------------------------------------------------------------------
;; Inline records and array-like shapes
;; ---------------------------------------------------------------------------

(dsp/defn wrapper-reader
  {:state [{:name w :struct nesting/wrapper-state}]
   :process {:input false :controls []}}
  []
  (+ (int->float (get-field w :inner :tag))
     (get-field w :inner :leaf :depth)))

(deftest a-struct-inside-an-inline-record-resolves
  (doseq [target [:interpreter :jvm]]
    (let [artifact (dsp/compile #'wrapper-reader
                                {:target target :entry :process})
          [record] (get-in artifact [:ir :records])]
      (is (= [0.0 0.0] (render artifact 2)))
      (is (nil? (get-in record [:sub-records [:inner]]))
          "the inline record is anonymous")
      (is (= 'omkamra.dsp.tests.struct-support/leaf-state
             (get-in record [:sub-records [:inner :leaf]]))
          "the `:struct` inside it keeps its struct name"))))

;; ---------------------------------------------------------------------------
;; SCI source evaluation
;; ---------------------------------------------------------------------------

(def ^:private sci-nested-source
  (str "(ns user (:require [omkamra.dsp :as dsp]))\n"
       "(dsp/defstruct lfo-state [phase rate])\n"
       "(dsp/defstruct voice-state\n"
       "  [{:name lfo :struct lfo-state} {:name gain :type :float :init 0.0}])\n"
       "(dsp/defn src-nested\n"
       "  {:state [{:name v :struct voice-state}]\n"
       "   :process {:input false :controls []}}\n"
       "  []\n"
       "  (do (set-field! v :lfo :rate 2.0)\n"
       "      (set-field! v :gain 3.0)\n"
       "      (+ (:gain v) (get-field v :lfo :rate))))\n"))

(deftest a-sci-source-nests-structs
  (let [artifact (dsp/compile sci-nested-source
                              {:definition 'user/src-nested
                               :target :interpreter :entry :process})]
    (is (= [5.0 5.0] (render artifact 2)))
    (is (= 'user/voice-state (get-in artifact [:ir :records 0 :struct-name])))
    (is (= 'user/lfo-state
           (get-in artifact [:ir :records 0 :sub-records [:lfo]])))))

(def ^:private sci-cyclic-source
  (str "(ns user (:require [omkamra.dsp :as dsp]))\n"
       "(dsp/defstruct a-state [{:name b :struct b-state}])\n"
       "(dsp/defstruct b-state [{:name a :struct a-state}])\n"
       "(dsp/defn cyc-entry\n"
       "  {:state [{:name x :struct a-state}]\n"
       "   :process {:input false :controls []}}\n"
       "  [] 0.0)"))

(deftest a-struct-cycle-is-refused
  (let [[message data] (refusal sci-cyclic-source
                                {:definition 'user/cyc-entry
                                 :target :interpreter :entry :process})]
    (is (re-find #"cycle" message))
    (is (= :invalid-definition (:dsp/error data)))
    (is (= '[user/a-state user/b-state user/a-state] (:dsp/cycle data))
        "the cycle names the chain of structs")))

(def ^:private sci-missing-source
  (str "(ns user (:require [omkamra.dsp :as dsp]))\n"
       "(dsp/defstruct outer-state [{:name inner :struct missing-state}])\n"
       "(dsp/defn missing-entry\n"
       "  {:state [{:name x :struct outer-state}]\n"
       "   :process {:input false :controls []}}\n"
       "  [] 0.0)"))

(deftest a-missing-nested-struct-is-refused
  (let [[message data] (refusal sci-missing-source
                                {:definition 'user/missing-entry
                                 :target :interpreter :entry :process})]
    (is (re-find #"missing struct" message))
    (is (= :invalid-definition (:dsp/error data)))
    (is (= 'user/missing-state (:resolved-id data)))))

;; ---------------------------------------------------------------------------
;; The ClojureScript definition-site resolution
;; ---------------------------------------------------------------------------

(deftest a-cljs-struct-resolves-through-analyzer-aliases
  ;; The ClojureScript analyzer hands the definition site its `:requires`; the
  ;; capture stores the alias snapshot and the linker resolves the field's
  ;; `:struct` through it, exactly as it does a call (`§3.1`).
  (let [descriptor (capture/capture-struct 'voice nil 'app.voice
                                           {'lib 'app.helpers} {}
                                           (list '[{:name l :struct lib/lfo}]))]
    (is (= {:aliases {'lib 'app.helpers} :refers {}}
           (:resolution descriptor)))
    (is (empty? (:dsp/value-symbols descriptor))
        "a `:struct` reference is not mistaken for a constant")
    (is (= {'app.helpers/lfo 'app.helpers/lfo}
           (linker/external-dependencies descriptor)))))
