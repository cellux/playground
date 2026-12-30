(ns omkamra.xmp
  "Browser entrypoint for the XMP tracker-module player.

  This is the page shell. It establishes the build wiring, the asset URL
  `goog-define`s, and the classic elevated/beveled control styling; the player
  engine, parsers, scanner, host, and transport controls are added by later
  phases (see docs/omkamra/xmp/20261230-initial-implementation/PHASES.md)."
  ;; Every namespace of the player, listed even though this shell does not call
  ;; them yet. A `.cljc` has two compilers, and the browser's is the one that
  ;; catches a `#?(:cljs …)` branch that no longer compiles — but only for the
  ;; namespaces the build reaches, so the list *is* the check (R8). The player's
  ;; engine, host and controls join them here as later phases add them.
  (:require [omkamra.xmp.bytes]
            [omkamra.xmp.flow]
            [omkamra.xmp.kernel]
            [omkamra.xmp.md5]
            [omkamra.xmp.mixer]
            [omkamra.xmp.module]
            [omkamra.xmp.pack]
            [omkamra.xmp.scan]
            [omkamra.xmp.sequencer]
            [omkamra.xmp.voices]
            [omkamra.xmp.formats.common]
            [omkamra.xmp.formats.it]
            [omkamra.xmp.formats.itsex]
            [omkamra.xmp.formats.mod]
            [omkamra.xmp.formats.pcm]
            [omkamra.xmp.formats.quirks]
            [omkamra.xmp.formats.s3m]
            [omkamra.xmp.formats.xm]))

;; ---------------------------------------------------------------------------
;; Asset URLs (subpath-safe for future `zengoerc.github.io` deployment)
;; ---------------------------------------------------------------------------
;;
;; These default to the development paths served by
;; `omkamra.xmp.dev.assets` / `omkamra.dev.on-demand-http`, and are overridden
;; through `:closure-defines` at deploy time (mirroring `:piano-trainer`).

(goog-define playerKernelJsUrl "/omkamra/xmp/dev/assets/player-kernel-js")
(goog-define playerKernelWorkletJsUrl
             "/omkamra/xmp/dev/assets/player-kernel-worklet-js")
(goog-define playerKernelWasmUrl "/omkamra/xmp/dev/assets/player-kernel-wasm")
(goog-define playerKernelAbiUrl "/omkamra/xmp/dev/assets/player-kernel-abi")
(goog-define workletModuleUrl "/omkamra/xmp-worklet/main.js")

;; ---------------------------------------------------------------------------
;; Styles
;; ---------------------------------------------------------------------------

(def styles
  "Classic elevated/beveled 2D deck: crisp highlight/shadow insets and outsets,
   a recessed LCD readout panel, and a slate/metallic palette. No WebGL."
  "html, body { margin: 0; height: 100%; }
   body { font: 14px/1.45 system-ui, sans-serif; background: #2b3038; color: #e6e9ef; }
   #app { max-width: 960px; margin: 0 auto; padding: 20px 16px 40px; }

   .deck { background: linear-gradient(#3b424d, #2f353e);
           border: 1px solid #1c2026; border-radius: 10px;
           box-shadow: 0 2px 0 #565f6d inset, 0 -2px 0 #171b21 inset,
                       0 10px 24px rgba(0,0,0,.45);
           padding: 18px; }
   .deck h1 { margin: 0 0 2px; font-size: 20px; letter-spacing: .04em;
              text-shadow: 0 1px 0 #111; }
   .deck .subtitle { color: #9aa4b2; font-size: 12px; margin-bottom: 16px; }

   .lcd { background: #10151b; border-radius: 6px; padding: 12px 14px;
          border: 2px solid #0a0d11;
          box-shadow: 0 2px 6px rgba(0,0,0,.6) inset, 0 1px 0 #5a6472;
          color: #7ff0c0; font-family: ui-monospace, monospace;
          text-shadow: 0 0 6px rgba(127,240,192,.5); margin-bottom: 16px; }
   .lcd .row { display: flex; gap: 24px; flex-wrap: wrap; }
   .lcd .field-label { color: #4f8f76; font-size: 10px; text-transform: uppercase;
                       letter-spacing: .08em; }

   .row-controls { display: flex; gap: 10px; flex-wrap: wrap; align-items: center;
                   margin-bottom: 16px; }

   .bevel { font: inherit; color: #eef1f6; padding: 8px 16px; cursor: pointer;
            border-radius: 6px; border: 1px solid #171b21;
            background: linear-gradient(#4a525e, #343a43);
            box-shadow: 0 1px 0 #6b7683 inset, 0 -2px 0 #1b1f25 inset,
                        0 2px 4px rgba(0,0,0,.4); }
   .bevel:hover { background: linear-gradient(#525b68, #3a414b); }
   .bevel:active, .bevel[aria-pressed=true] {
            background: linear-gradient(#2c313a, #3a414b);
            box-shadow: 0 -1px 0 #6b7683 inset, 0 2px 0 #1b1f25 inset; }
   .bevel.primary { background: linear-gradient(#3f7d63, #2c5a48); }

   .placeholder { border: 1px dashed #5a6472; border-radius: 8px; padding: 22px;
                  text-align: center; color: #9aa4b2; }")

(defn- ensure-styles! []
  (when-not (.getElementById js/document "xmp-styles")
    (let [style (.createElement js/document "style")]
      (set! (.-id style) "xmp-styles")
      (set! (.-textContent style) styles)
      (.appendChild (.-head js/document) style))))

(defn- ensure-root! []
  (when-not (.getElementById js/document "app")
    (let [root (.createElement js/document "div")]
      (set! (.-id root) "app")
      (.appendChild (.-body js/document) root))))

;; ---------------------------------------------------------------------------
;; Render
;; ---------------------------------------------------------------------------

(defn- render! []
  (let [root (.getElementById js/document "app")]
    (set! (.-innerHTML root)
          (str "<div class=\"deck\">"
               "<h1>Omkamra XMP</h1>"
               "<div class=\"subtitle\">Tracker module player &middot; MOD / S3M / XM / IT</div>"
               "<div class=\"lcd\"><div class=\"row\">"
               "<div><div class=\"field-label\">Module</div>"
               "<div id=\"lcd-title\">No module loaded</div></div>"
               "<div><div class=\"field-label\">Position</div>"
               "<div id=\"lcd-position\">--:-- / --:--</div></div>"
               "<div><div class=\"field-label\">State</div>"
               "<div id=\"lcd-state\">EMPTY</div></div>"
               "</div></div>"
               "<div class=\"row-controls\">"
               "<button class=\"bevel primary\" type=\"button\" disabled>Play</button>"
               "<button class=\"bevel\" type=\"button\" disabled>Pause</button>"
               "<button class=\"bevel\" type=\"button\" disabled>Stop</button>"
               "<button class=\"bevel\" type=\"button\" disabled>Loop</button>"
               "</div>"
               "<div class=\"placeholder\">"
               "Engine, parsers, scanner, and host are wired up by later phases."
               "</div></div>"))))

(defn init
  "Mount the page. Safe to call again on a Shadow hot reload."
  []
  (set! (.-title js/document) "Omkamra XMP")
  (ensure-styles!)
  (ensure-root!)
  (render!))
