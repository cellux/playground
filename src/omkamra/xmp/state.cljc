(ns omkamra.xmp.state
  "The shapes of the typed regions an `omkamra.xmp` module is packed into, as
  `omkamra.dsp.layout` structs shared by the packer and the kernel (`§3.9`).

  `omkamra.xmp.pack` and the playback kernel used to agree on the layout of
  `:header`, `:channels`, `:instruments`, `:subinstruments`, `:envelopes`,
  `:samples`, `:program` and `:tracks` by a comment, an offset constant and a
  latitude giveaway: a field inserted into a region would silently misread the
  region rather than fail. Naming the shape here, in one place, lets the packer
  write and the kernel read a field by name — `layout/field-index` on this side,
  `data-field` on that side — and the linker refuses a shape whose leaf type
  disagrees with its region's storage type.

  This namespace requires only `omkamra.dsp.layout`, never `omkamra.dsp` or its
  compiler, so requiring it pulls no `malli`/`squint`/`sci` into a player bundle
  (`D77`). A field is a single `:i32` element: every region but the `:i16` PCM
  pool is integer, and a kernel reads a packed field as an int. `event-layout`
  has the same field order as `omkamra.xmp.module/event-fields`; a test pins the
  two together, because the model's event order is a model fact that cannot
  depend on a layout namespace."
  (:require [omkamra.dsp.layout :as layout]))

;; The header region (22 fields).
(layout/defstruct header-layout
  [{:name :format :type :int}
   {:name :quirks :type :int}
   {:name :flow-mode :type :int}
   {:name :read-event-type :type :int}
   {:name :flags :type :int}
   {:name :initial-speed :type :int}
   {:name :initial-bpm :type :int}
   {:name :global-volume :type :int}
   {:name :global-volume-base :type :int}
   {:name :channels :type :int}
   {:name :order-length :type :int}
   {:name :end-order :type :int}
   {:name :restart :type :int}
   {:name :pattern-count :type :int}
   {:name :track-count :type :int}
   {:name :instrument-count :type :int}
   {:name :sample-count :type :int}
   {:name :pcm-frames :type :int}
   {:name :tracker-version :type :int}
   {:name :master-volume :type :int}
   {:name :has-midi-macros :type :int}
   {:name :version :type :int}])

;; One channel's defaults.
(layout/defstruct channel-layout
  [{:name :pan :type :int}
   {:name :volume :type :int}
   {:name :flags :type :int}
   {:name :reserved :type :int}])

;; One instrument header. The three envelopes are contiguous, so
;; `:envelope-offset` names the volume envelope and `+1`/`+2` are pan/frequency.
(layout/defstruct instrument-layout
  [{:name :volume :type :int}
   {:name :fadeout :type :int}
   {:name :subinstrument-count :type :int}
   {:name :subinstrument-offset :type :int}
   {:name :keymap-offset :type :int}
   {:name :keymap-length :type :int}
   {:name :envelope-offset :type :int}
   {:name :reserved-0 :type :int}
   {:name :reserved-1 :type :int}
   {:name :reserved-2 :type :int}
   {:name :reserved-3 :type :int}
   {:name :reserved-4 :type :int}
   {:name :reserved-5 :type :int}
   {:name :reserved-6 :type :int}
   {:name :reserved-7 :type :int}
   {:name :reserved-8 :type :int}])

(layout/defstruct subinstrument-layout
  [{:name :volume :type :int}
   {:name :global-volume :type :int}
   {:name :pan :type :int}
   {:name :transpose :type :int}
   {:name :finetune :type :int}
   {:name :vibrato-waveform :type :int}
   {:name :vibrato-depth :type :int}
   {:name :vibrato-rate :type :int}
   {:name :vibrato-sweep :type :int}
   {:name :random-variation :type :int}
   {:name :sample :type :int}
   {:name :nna :type :int}
   {:name :dct :type :int}
   {:name :dca :type :int}
   {:name :initial-filter-cutoff :type :int}
   {:name :initial-filter-resonance :type :int}])

;; One envelope header; `:points-offset` indexes `:envelope-points` (-1 for an
;; empty envelope).
(layout/defstruct envelope-layout
  [{:name :flags :type :int}
   {:name :point-count :type :int}
   {:name :scale :type :int}
   {:name :sustain :type :int}
   {:name :sustain-end :type :int}
   {:name :loop-start :type :int}
   {:name :loop-end :type :int}
   {:name :points-offset :type :int}])

;; One sample header. `:pcm-offset`, `:length` and the loop bounds are in the
;; units `omkamra.xmp.pack` documents: a value index into the pool and frame
;; counts.
(layout/defstruct sample-layout
  [{:name :pcm-offset :type :int}
   {:name :length :type :int}
   {:name :loop-start :type :int}
   {:name :loop-end :type :int}
   {:name :sustain-start :type :int}
   {:name :sustain-end :type :int}
   {:name :c2spd :type :int}
   {:name :flags :type :int}])

;; One step of the program a scan produces.
(layout/defstruct program-layout
  [{:name :order :type :int}
   {:name :row :type :int}
   {:name :next :type :int}
   {:name :restart :type :int}])

;; One packed track event, in `omkamra.xmp.module/event-fields` order.
(layout/defstruct event-layout
  [{:name :note :type :int}
   {:name :ins :type :int}
   {:name :vol :type :int}
   {:name :fxt :type :int}
   {:name :fxp :type :int}
   {:name :f2t :type :int}
   {:name :f2p :type :int}
   {:name :flag :type :int}])

(defn fields
  "A layout's field names in order, from the `omkamra.dsp.layout` shape.

  The packer's public `*fields` vectors (`pack/header-fields`, …) are these, so
  a host that walks a region by name and the kernel that reads it by name are
  reading one shape."
  [struct]
  (mapv :name (:fields struct)))
