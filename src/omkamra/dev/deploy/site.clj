(ns omkamra.dev.deploy.site
  "Generate the per-app HTML shell and the deploy target's root landing page.

  Both documents use `hiccup2.core` and reference every asset relatively, so a
  bundle works unchanged under any subpath (a GitHub Pages project site or a
  local `http://127.0.0.1:<port>/<app>/`)."
  (:require [hiccup2.core :as hiccup]
            [clojure.string :as str]))

(def ^:private doctype "<!doctype html>\n")

(def ^:private landing-style
  (str "  :root { color-scheme: light dark; }\n"
       "  * { box-sizing: border-box; }\n"
       "  body {\n"
       "    margin: 0;\n"
       "    font-family: system-ui, -apple-system, BlinkMacSystemFont, \"Segoe UI\", sans-serif;\n"
       "    line-height: 1.5;\n"
       "    background: #f6f7f9;\n"
       "    color: #16202b;\n"
       "  }\n"
       "  main { max-width: 46rem; margin: 0 auto; padding: 3rem 1.25rem 4rem; }\n"
       "  h1 { font-size: 1.9rem; margin: 0 0 0.25rem; }\n"
       "  .tagline { margin: 0 0 2.25rem; color: #5b6672; }\n"
       "  ul { list-style: none; margin: 0; padding: 0; display: grid; gap: 1rem; }\n"
       "  li { border: 1px solid #d9dee4; border-radius: 0.6rem; background: #fff; }\n"
       "  a.card { display: block; padding: 1.1rem 1.25rem; text-decoration: none; color: inherit; }\n"
       "  a.card:hover, a.card:focus { border-color: #8aa0b6; }\n"
       "  .card-title { font-size: 1.1rem; font-weight: 600; margin: 0 0 0.2rem; }\n"
       "  .card-description { margin: 0; color: #5b6672; }\n"
       "  footer { margin-top: 2.5rem; color: #7a838d; font-size: 0.85rem; }\n"
       "  @media (prefers-color-scheme: dark) {\n"
       "    body { background: #14181d; color: #e7eaee; }\n"
       "    .tagline, .card-description, footer { color: #9aa4ae; }\n"
       "    li { background: #1c2229; border-color: #2c343d; }\n"
       "    a.card:hover, a.card:focus { border-color: #55697e; }\n"
       "  }\n"))

(defn app-html
  "Render the per-app `index.html`.

  `scripts` are Shadow's emitted module output names in dependency order, each
  referenced as `./<output-name>` relative to the app directory."
  [{:keys [title html]} scripts]
  (str doctype
       (hiccup/html
        {:mode :html}
        [:html {:lang (get html :lang "en")}
         [:head
          [:meta {:charset "utf-8"}]
          [:meta {:name "viewport"
                  :content "width=device-width, initial-scale=1"}]
          [:title (str title)]]
         [:body
          (for [script scripts]
            [:script {:src (str "./" script)}])]])))

(defn landing-html
  "Render the target's root `index.html` linking every published app.

  `apps` are the manifest app entries whose `<repo>/<app-path>/index.html`
  exists (or is part of the dry-run preview), in manifest order."
  [{:keys [site]} apps]
  (str doctype
       (hiccup/html
        {:mode :html}
        [:html {:lang "en"}
         [:head
          [:meta {:charset "utf-8"}]
          [:meta {:name "viewport"
                  :content "width=device-width, initial-scale=1"}]
          [:title (str (:title site))]
          [:style (hiccup/raw landing-style)]]
         [:body
          [:main
           [:h1 (str (:title site))]
           (when-let [description (:description site)]
             (when-not (str/blank? description)
               [:p.tagline description]))
           [:ul
            (for [{:keys [path title description]} apps]
              [:li
               [:a.card {:href (str "./" path "/")}
                [:p.card-title (str title)]
                (when-not (str/blank? description)
                  [:p.card-description description])]])]
           [:footer "Built with ClojureScript."]]]])))
