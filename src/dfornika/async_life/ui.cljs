(ns dfornika.async-life.ui
  (:require [reagent.core :as r]
            [dfornika.async-life.persist :as persist]
            [dfornika.async-life.render :as render]
            [dfornika.async-life.rules :as rules]
            [dfornika.async-life.sim :as sim]
            [dfornika.async-life.state :as state]))

(defn- fmt-fixed [digits]
  (fn [v] (.toFixed (js/Number v) digits)))

(defn stage
  "Host element for the Pixi canvas."
  []
  ;; Created once so React doesn't detach/reattach on every render.
  ;; Returns nil on purpose: in React 19 a returned function is a cleanup.
  (let [ref-fn (fn [el]
                 (if el (render/attach! el) (render/detach!))
                 nil)]
    (fn []
      [:div.stage {:ref ref-fn}])))

;; ---------------------------------------------------------------------------
;; Controls tab

(defn slider
  "A range input bound to `path` in the rule map, or to `value` and
  `on-change` when given."
  [{:keys [label path value min max step fmt on-change]}]
  (let [v (if path (get-in (state/current-rules) path) value)]
    [:label.control
     [:span.control-label
      [:span label]
      [:span.value ((or fmt str) v)]]
     [:input {:type      "range"
              :min       min
              :max       max
              :step      step
              :value     v
              :on-change (fn [e]
                           (let [x (js/parseFloat (.. e -target -value))]
                             (if on-change
                               (on-change x)
                               (state/set-rule! path x))))}]]))

(defn- cell-style [v]
  {:background (if (pos? v)
                 (str "rgba(80, 230, 140, " (js/Math.abs v) ")")
                 (str "rgba(255, 70, 110, " (js/Math.abs v) ")"))})

(defn matrix-editor []
  (let [{:keys [colors matrix]} (state/current-rules)
        k      (count colors)
        swatch (fn [i] [:div.swatch {:style {:background (nth colors i)
                                             :color      (nth colors i)}}])]
    [:div
     (into [:div.matrix {:style {:grid-template-columns (str "repeat(" (inc k) ", 1fr)")}}
            [:div.corner]]
           (concat
            (map swatch (range k))
            (mapcat
             (fn [i]
               (cons
                (swatch i)
                (for [j (range k)
                      :let [v (get-in matrix [i j])]]
                  [:button.cell
                   {:style           (cell-style v)
                    :title           (str "Attraction " (.toFixed v 2))
                    :on-click        (fn [e]
                                       (if (.-shiftKey e)
                                         (state/zero-cell! i j)
                                         (state/nudge-cell! i j 0.2)))
                    :on-context-menu (fn [e]
                                       (.preventDefault e)
                                       (state/nudge-cell! i j -0.2))}
                   (.toFixed v 1)])))
             (range k))))
     [:p.hint
      "Row: how that colour reacts to each column. Green pulls, red pushes. "
      "Click +, right-click −, shift-click 0."]]))

(defn generators []
  (let [current (:generator @state/app)]
    (into [:div.presets]
          (for [[id label] sim/presets]
            [:button {:class    (when (= id current) "active")
                      :title    (str "New " label " colours and matrix")
                      :on-click #(state/new-rules! id)}
             label]))))

(defn controls-tab []
  [:<>
   [:section
    [:h2 "Rules"]
    [generators]
    [matrix-editor]]
   [:section
    [:h2 "World"]
    [slider {:label "Particles" :path [:world :particles] :min 200 :max 3000 :step 100}]
    [slider {:label     "Colours"
             :value     (rules/color-count (state/current-rules))
             :min       rules/min-colors
             :max       rules/max-colors
             :step      1
             :on-change state/set-colors!}]
    [slider {:label "Reach" :path [:physics :reach] :min 0.04 :max 0.2 :step 0.005
             :fmt (fmt-fixed 3)}]
    [slider {:label "Force" :path [:physics :force] :min 1 :max 30 :step 0.5
             :fmt (fmt-fixed 1)}]
    [slider {:label "Friction half-life" :path [:physics :friction] :min 0.005 :max 0.2
             :step 0.005 :fmt (fmt-fixed 3)}]
    [:h2 "Look"]
    [slider {:label "Trails" :path [:look :trail] :min 0 :max 0.95 :step 0.05
             :fmt (fmt-fixed 2)}]
    [slider {:label "Glow size" :path [:look :glow] :min 4 :max 32 :step 1}]]])

;; ---------------------------------------------------------------------------
;; Rules (EDN) tab

(defn- apply-shortcut? [^js e]
  (and (= "Enter" (.-key e)) (or (.-metaKey e) (.-ctrlKey e))))

(defn edn-editor []
  (let [{:keys [editor] rs :rules} @state/app
        dirty?   (:dirty? editor)
        text     (if dirty? (:text editor) (rules/format-edn rs))
        result   (if dirty? (rules/parse text) (rules/validate rs))
        errors   (:errors result)
        warnings (:warnings result)]
    [:section.wide
     [:h2 "Rules as EDN"]
     [:textarea.edn {:value       text
                     :spell-check false
                     :auto-complete "off"
                     :rows        15
                     :on-change   #(state/edit-text! (.. % -target -value))
                     :on-key-down (fn [e]
                                    (when (apply-shortcut? e)
                                      (.preventDefault e)
                                      (state/apply-text!)))}]
     [:div.edn-actions
      [:button.primary {:disabled (or (not dirty?) (seq errors))
                        :on-click state/apply-text!}
       "Apply"]
      [:button {:disabled (not dirty?) :on-click state/revert-text!} "Revert"]
      [:span.edn-status
       (cond
         (not dirty?)  "Showing the rules that are running."
         (seq errors)  (str (count errors) (if (= 1 (count errors)) " problem" " problems")
                            " to fix before applying.")
         :else         "Ready to apply (⌘/Ctrl+Enter).")]]
     (when (or (seq errors) (seq warnings))
       (into [:ul.problems]
             (concat (for [msg errors] [:li.error msg])
                     (for [msg warnings] [:li.warning msg]))))]))

(defn library []
  (let [!name (r/atom nil)]
    (fn []
      (let [{:keys [saved] rs :rules} @state/app
            nm (or @!name (:name rs))]
        [:section
         [:h2 "Saved rules"]
         [:form.save-row {:on-submit (fn [e]
                                       (.preventDefault e)
                                       (when-not (empty? nm)
                                         (state/save-current! nm)
                                         (reset! !name nil)))}
          [:input {:type        "text"
                   :value       nm
                   :placeholder "Name"
                   :on-change   #(reset! !name (.. % -target -value))}]
          [:button {:type "submit"} "Save"]]
         (if (empty? saved)
           [:p.hint "Saved rules stay in this browser."]
           (into [:ul.saved]
                 (for [n (sort (keys saved))]
                   [:li
                    [:button.link {:on-click #(state/load-saved! n) :title "Load"} n]
                    [:button.delete {:on-click #(when (js/confirm (str "Delete \"" n "\"?"))
                                                  (state/delete-saved! n))
                                     :title    "Delete"}
                     "×"]])))]))))

(defn share []
  (let [notice (:notice @state/app)]
    [:section
     [:h2 "Share"]
     [:div.toolbar
      [:button {:on-click state/share!} "Copy link"]
      [:button {:on-click #(persist/download! (state/current-rules))} "Download .edn"]
      [:label.button
       "Open .edn"
       [:input.hidden {:type      "file"
                       :accept    ".edn,text/plain"
                       :on-change (fn [e]
                                    (let [^js input (.-target e)]
                                      (when-let [file (aget (.-files input) 0)]
                                        (-> (persist/read-file file)
                                            (.then (fn [text]
                                                     (state/edit-text! text)
                                                     (state/notify! "Loaded into the editor. Apply to use it.")))))
                                      (set! (.-value input) "")))}]]]
     [:p.hint (or notice "The link carries the whole rule map, so it works without saving.")]]))

(defn edn-tab []
  [:<>
   [edn-editor]
   [library]
   [share]])

;; ---------------------------------------------------------------------------
;; Layout

(defn toolbar []
  (let [{:keys [running?]} @state/app]
    [:div.toolbar
     [:button.primary {:on-click state/toggle-running!}
      (if running? "Pause" "Play")]
     [:button {:on-click #(state/new-rules!)} "New rules"]
     [:button {:on-click state/respawn!} "Respawn"]]))

(defn tabs []
  (let [tab (:tab @state/app)]
    (into [:div.tabs]
          (for [[id label] [[:controls "Controls"] [:edn "Rules (EDN)"]]]
            [:button {:class    (when (= id tab) "active")
                      :on-click #(state/set-tab! id)}
             label]))))

(defn fps []
  [:span.fps (:fps @state/stats) " fps"])

;; The panel is a grid. Its sections sit side by side when there's room
;; beside the canvas (most laptop and desktop windows), so the controls are
;; visible without scrolling; on narrow windows they stack. It can be hidden
;; (button or H) so the canvas fills the window.
(defn panel []
  [:aside.panel
   [:header
    [:div.panel-title
     [:h1 "async-life " [fps]]
     [:button.hide-panel {:title      "Hide controls (H)"
                          :aria-label "Hide controls"
                          :on-click   state/toggle-panel!}
      "Hide"]]
    [:p.subtitle (:name (state/current-rules))]
    [toolbar]
    [tabs]]
   (case (:tab @state/app)
     :edn [edn-tab]
     [controls-tab])])

(defn show-panel-button []
  [:button.show-panel {:title      "Show controls (H)"
                       :aria-label "Show controls"
                       :on-click   state/toggle-panel!}
   "Controls"])

(defn app []
  (let [open? (:panel-open? @state/app)]
    [:main.layout {:class (when-not open? "panel-hidden")}
     [:div.stage-wrap
      [stage]
      (when-not open? [show-panel-button])]
     (when open? [panel])]))
