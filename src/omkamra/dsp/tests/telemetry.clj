(ns omkamra.dsp.tests.telemetry
  "Exported telemetry slots (Ext 5, P3).

  A process declares named int-or-float slots with `:process {:telemetry …}`; the
  body writes them with `set!` or `store-special`, and a host reads them back
  through the ABI and `dsp/read-exported`. The builtin `:activity` keeps bit 0,
  and the declared slots take the bits after it in declaration order, so a voice's
  finish signal never moves."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.dsp :as dsp]))

(dsp/defn telemetry-process
  "Publishes `order`/`row` as ints and `peak` as a float, and writes the builtin
  `:activity` too, so the builtin keeps bit 0 and the declared slots follow."
  {:process {:input false
             :controls []
             :telemetry [{:name order :type :int}
                         {:name row :type :int}
                         {:name peak :type :float}]}}
  []
  (do (set! order 3)
      (set! row 7)
      (set! peak 0.25)
      (store-special :activity 1)
      peak))

(dsp/defn telemetry-only
  "Declares telemetry without the builtin `:activity`, so bit 0 goes unused."
  {:process {:input false
             :controls []
             :telemetry [{:name position :type :int}
                         {:name level :type :float}]}}
  []
  (do (store-special :position 42)
      (set! level 0.5)
      level))

(defn- artifact-for
  [definition target & [precision]]
  (dsp/compile definition (cond-> {:target target :entry :process}
                            precision (assoc :precision precision))))

(defn- render!
  "Run `frames` from a freshly compiled artifact and return the exported slots."
  [definition target frames]
  (let [artifact (artifact-for definition target)
        out (float-array frames)]
    (dsp/process! artifact {:output out :frames frames
                            :sample-rate 48000.0 :controls []})
    {:slots (dsp/read-exported artifact)
     :output (vec out)}))

(deftest telemetry-slots-are-offered-in-the-abi
  (doseq [target [:interpreter :jvm]]
    (let [artifact (artifact-for #'telemetry-process target)
          specials (:special-slots (:abi artifact))]
      (testing (str target)
        (is (= #{:activity :order :row :peak} (set (keys specials))))
        (is (= [0 1 2 3] (mapv #(get-in specials [% :bit])
                               [:activity :order :row :peak]))
            "the builtin keeps bit 0 and the declared slots follow")
        (is (= [0 1 2 3] (mapv #(get-in specials [% :index])
                               [:activity :order :row :peak]))
            "the specials occupy the leading state slots")
        (is (= :int (get-in specials [:order :type])))
        (is (= :float (get-in specials [:peak :type])))
        (is (true? (get-in specials [:row :telemetry]))
            "a declared slot is marked as telemetry")
        (is (false? (get-in specials [:activity :telemetry]))
            "the builtin is not a declared telemetry slot")
        ;; 0b1111: bits 0 (activity), 1 (order), 2 (row), 3 (peak).
        (is (= 15 (long (:special-mask (:abi artifact)))))))))

(deftest a-host-reads-the-declared-slots-back
  (doseq [target [:interpreter :jvm]]
    (testing (str target)
      (let [{:keys [slots output]} (render! #'telemetry-process target 2)]
        (is (= {:activity 1.0 :order 3.0 :row 7.0 :peak 0.25} slots))
        (is (= [0.25 0.25] output) "the body's return value is still the sample")))))

(deftest a-process-need-not-declare-the-builtin-activity
  (let [artifact (artifact-for #'telemetry-only :interpreter)
        specials (:special-slots (:abi artifact))]
    (is (= #{:position :level} (set (keys specials))))
    (is (= [1 2] (mapv #(get-in specials [% :bit]) [:position :level]))
        "bit 0 is unused when `:activity` is not written")
    ;; 0b110: bits 1 (position) and 2 (level); bit 0 is unused.
    (is (= 6 (long (:special-mask (:abi artifact)))))
    (let [{:keys [slots]} (render! #'telemetry-only :interpreter 1)]
      (is (= {:position 42.0 :level 0.5} slots)))))

(deftest an-instance-owns-its-own-telemetry
  (let [artifact (artifact-for #'telemetry-process :jvm)
        first (dsp/create-instance artifact)
        second (dsp/create-instance artifact)]
    (dsp/process! first {:output (float-array 1) :frames 1
                         :sample-rate 48000.0 :controls []})
    (is (= {:activity 1.0 :order 3.0 :row 7.0 :peak 0.25}
           (dsp/read-exported first))
        "a *created* instance can be read, not only the artifact's default one")
    (is (= {:activity 1.0 :order 0.0 :row 0.0 :peak 0.0}
           (dsp/read-exported second))
        "a second instance owns its own, still-initial state")))

(deftest read-exported-refuses-a-non-process
  (let [artifact (dsp/compile {:dsp/kind :function
                               :name 'no-telemetry
                               :params [{:name 'sample :type :float}]
                               :return-type :float
                               :body ['sample]}
                              {:target :interpreter :entry :function})]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"only process artifacts"
                          (dsp/read-exported artifact)))))
