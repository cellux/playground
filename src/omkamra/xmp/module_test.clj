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

(deftest flow-mode-preset-masks-are-the-upstream-numbers
  ;; A flow mode is a loader's answer to "where does an `E6x` loop return to,
  ;; and does a jump or break on the same row still happen" — so a keyword in
  ;; the wrong bit would give the scanner a plausible duration for the wrong
  ;; loop rather than an error. The numbers below are `common.h`'s
  ;; `FLOW_MODE_*` macros evaluated the way C evaluates them, over the `1 << n`
  ;; bit defines in the same header.
  (is (= 0 (module/flow-mode-mask module/flow-generic)))
  (is (= 1073741879 (module/flow-mode-mask module/flow-st3-301)))
  (is (= 1073749527 (module/flow-mode-mask module/flow-st3-321)))
  (is (= 1073747971 (module/flow-mode-mask module/flow-it-100)))
  (is (= 1073747968 (module/flow-mode-mask module/flow-it-104)))
  (is (= 1073748480 (module/flow-mode-mask module/flow-it-200)))
  (is (= 1073748484 (module/flow-mode-mask module/flow-it-210)))
  (is (= 1073749632 (module/flow-mode-mask module/flow-mpt-116)))
  (is (= 268445712 (module/flow-mode-mask module/flow-orpheus)))
  (is (= 7947 (module/flow-mode-mask module/flow-octalyser)))
  (is (= 7747 (module/flow-mode-mask module/flow-dtm-2015)))
  ;; The bits `scan.c` reads by name.
  (is (= 16 (module/flow-mode-mask #{:loop-pattern-reset})))
  (is (= 3 (module/flow-mode-mask #{:loop-global-target :loop-global-count})))
  (is (= (bit-shift-left 1 30) (module/flow-mode-mask #{:jump-no-row-set}))
      "bit 30 is the top flow bit; bit 31 stays clear")
  (is (contains? module/flow-st3-321 :loop-pattern-reset)
      "Scream Tracker resets a loop target on a pattern change…")
  (is (not (contains? module/flow-it-210 :loop-pattern-reset))
      "…and Impulse Tracker does not")
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown bit keyword"
                        (module/flow-mode-mask #{:nope}))))

(deftest a-mask-comes-back-as-the-keywords-that-made-it
  ;; `unbit-mask` is what the scanner needs: it reads the *packed* module, whose
  ;; quirks and flow mode are masks.
  (doseq [flow [module/flow-generic module/flow-st3-301 module/flow-st3-321
                module/flow-it-100 module/flow-it-104 module/flow-it-200
                module/flow-it-210 module/flow-mpt-116 module/flow-orpheus]]
    (is (= flow (module/unbit-mask module/flow-modes (module/flow-mode-mask flow)))))
  (doseq [quirk [module/st3-quirks module/ft2-quirks module/it-quirks
                 #{:marker :no-bpm :fine-fx :vol-in-all}]]
    (is (= quirk (module/unbit-mask module/quirks (module/quirk-mask quirk)))))
  (is (= #{:a} (module/unbit-mask [:a] (bit-or 1 0xf0)))
      "bits past the vector's end contribute no keyword"))

(deftest a-module-defaults-to-no-flow-quirks-and-mod-event-reading
  (let [module (module/module {:format :mod :channels 4 :orders [0]
                               :patterns [{:rows 1 :tracks [[]]}]})]
    (is (= #{} (:flow-mode module)))
    (is (= :mod (:read-event-type module))))
  ;; The packed header stores the index into this vector, so its order is load
  ;; bearing, and `:med` is a tracker this player does not read.
  (is (= [:mod :ft2 :st3 :it :med] module/event-types)))

(deftest the-model-schema-rejects-a-malformed-module
  (is (module/valid? (module/module {:format :mod :channels 1 :orders []
                                     :patterns [{:rows 1 :tracks [[]]}]})))
  (is (nil? (module/explain (module/module {:format :mod :channels 1 :orders []
                                            :patterns [{:rows 1 :tracks [[]]}]}))))
  ;; An event of the wrong width, and a format the player does not serve.
  (is (not (module/valid? (assoc (module/module {:format :mod :channels 1 :orders []
                                                 :patterns [{:rows 1 :tracks [[]]}]})
                                 :format :stx)))))
