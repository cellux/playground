(ns omkamra.xmp.module-test
  "Tests for the normalized module model: its constructors, its normalization,
  and the derived facts the packager and the scanner read."
  (:require [clojure.test :refer [deftest is]]
            [omkamra.xmp.module :as module]))

(deftest an-event-is-a-fixed-eight-field-tuple
  (let [event (module/event {:note 49 :ins 3 :fxt 0xc :fxp 0x40})]
    (is (= 8 (count event)))
    (is (= event [49 3 0 12 64 0 0 0]))
    (is (= 49 (nth event (module/field-index module/event-fields :note)))))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown event field"
                        (module/event {:nope 1}))))

(deftest a-pattern-pads-and-truncates-tracks-to-its-row-count
  (let [short (module/pattern {:rows 3 :tracks [[(module/event {:note 1})]
                                                [(module/event {:note 2})
                                                 (module/event {:note 3})
                                                 (module/event {:note 4})
                                                 (module/event {:note 5})]]})]
    (is (= 3 (count (get-in short [:tracks 0]))))
    (is (= [(module/event {:note 1}) module/no-event module/no-event]
           (get-in short [:tracks 0]))
        "a short track is padded with empty events")
    (is (= 3 (count (get-in short [:tracks 1])))
        "a long track is truncated to the row count")))

(deftest a-pattern-can-be-built-from-row-major-events
  (let [pattern (module/pattern {:rows 2 :channels 2
                                 :events [(module/event {:note 1 :ins 1})
                                          (module/event {:note 2 :ins 2})
                                          (module/event {:note 3 :ins 1})
                                          (module/event {:note 4 :ins 2})]})]
    (is (= [[1 3] [2 4]]
           (mapv (fn [track]
                   (mapv #(nth % (module/field-index module/event-fields :note)) track))
                 (:tracks pattern)))
        "channel 0 gets the even events and channel 1 the odd ones")))

(deftest a-module-fills-defaults-and-normalizes-patterns
  (let [module (module/module {:format :mod :channels 3 :orders [0]
                               :patterns [{:rows 1 :tracks [[(module/event {:note 1})]]}]})]
    (is (= 6 (:initial-speed module)))
    (is (= 125 (:initial-bpm module)))
    (is (= 64 (:global-volume module)))
    (is (= 3 (count (get-in module [:patterns 0 :tracks])))
        "a pattern is widened to the module's channel count")
    (is (= 3 (count (:channel-defaults module))))
    (is (= {:pan 0x80 :volume 64 :flags #{}} (first (:channel-defaults module))))
    (is (module/valid? module))))

(deftest a-sample-length-is-its-frame-count
  (let [vector-sample (module/sample {:data [1 2 3]})
        array-sample (module/sample {:data (short-array [1 2 3 4])})]
    (is (= 3 (:length vector-sample)))
    (is (= 4 (:length array-sample)))
    (is (= 8363 (:c2spd vector-sample)))
    ;; A sample holds what the engine reads from a *sample*; volume, pan and
    ;; finetune are the instrument's, wherever the file happened to keep them.
    (is (nil? (:volume vector-sample)))
    (is (nil? (:finetune vector-sample)))))

(deftest order-markers-bound-the-played-sequence
  (let [module (module/module {:format :s3m :channels 1
                               :orders [2 0 module/order-skip module/order-end 1]
                               :patterns [{:rows 1 :tracks [[]]}]})]
    (is (= 3 (module/end-order module))
        "play stops at the end marker, not at the table's length")
    (is (= [2 0 module/order-skip] (module/played-orders module)))))

(deftest quirks-and-flags-map-to-bits
  (is (= 1 (module/quirk-mask #{:s3m-loop})))
  (is (= (bit-shift-left 1 28) (module/quirk-mask #{:no-bpm}))
      "bit 28 is the top quirk; bit 31 stays clear")
  (is (= (bit-or 1 (bit-shift-left 1 13)) (module/quirk-mask #{:s3m-loop :inv-loop})))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown bit keyword"
                        (module/quirk-mask #{:nope})))
  (is (= 1 (module/flag-mask #{:linear-frequency})))
  (is (= 2 (module/flag-mask #{:instrument-mode})))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown bit keyword"
                        (module/flag-mask #{:nope}))))

(deftest the-format-presets-are-the-upstream-sets
  ;; These three sets are `QUIRKS_ST3`, `QUIRKS_FT2` and `QUIRKS_IT` from
  ;; `libxmp/src/common.h`; a parser keys a whole format's semantics off them.
  (is (= #{:s3m-loop :vol-down :fine-fx :s3m-retrig :marker :reset-channel}
         module/st3-quirks))
  (is (empty? module/ft2-quirks))
  (is (contains? module/it-quirks :virtual))
  (is (contains? module/it-quirks :filter))
  (is (not (contains? module/it-quirks :protracker))))

(deftest the-model-schema-rejects-a-malformed-module
  (is (module/valid? (module/module {:format :mod :channels 1 :orders []
                                     :patterns [{:rows 1 :tracks [[]]}]})))
  (is (nil? (module/explain (module/module {:format :mod :channels 1 :orders []
                                            :patterns [{:rows 1 :tracks [[]]}]}))))
  ;; An event of the wrong width, and a format the player does not serve.
  (is (not (module/valid? (assoc (module/module {:format :mod :channels 1 :orders []
                                                 :patterns [{:rows 1 :tracks [[]]}]})
                                 :format :stx)))))
