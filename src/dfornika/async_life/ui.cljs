(ns dfornika.async-life.ui
  (:require [dfornika.async-life.palette :as palette]
            [dfornika.async-life.render :as render]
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
      [:div.stage-wrap [:div.stage {:ref ref-fn}]])))

(defn slider [{:keys [label k min max step fmt on-change]}]
  (let [v (get @state/settings k)]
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
                               (state/set-param! k x))))}]]))

(defn- cell-style [v]
  {:background (if (pos? v)
                 (str "rgba(80, 230, 140, " (js/Math.abs v) ")")
                 (str "rgba(255, 70, 110, " (js/Math.abs v) ")"))})

(defn matrix-editor []
  (let [{:keys [k matrix]} @state/settings
        swatch (fn [i] [:div.swatch {:style {:background (palette/color-css i k)
                                             :color      (palette/color-css i k)}}])]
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
                    :title           (str "Attraction " (.toFixed v 1))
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

(defn presets []
  (let [current (:preset @state/settings)]
    (into [:div.presets]
          (for [[id label] sim/presets]
            [:button {:class    (when (= id current) "active")
                      :on-click #(state/new-rules! id)}
             label]))))

(defn toolbar []
  (let [{:keys [running?]} @state/settings]
    [:div.toolbar
     [:button.primary {:on-click state/toggle-running!}
      (if running? "Pause" "Play")]
     [:button {:on-click #(state/new-rules!)} "New rules"]
     [:button {:on-click state/respawn!} "Respawn"]]))

(defn fps []
  [:span.fps (:fps @state/stats) " fps"])

;; The panel is two sections. When there's room beside the canvas (most
;; laptop and desktop windows) they sit side by side, so every control is
;; visible without scrolling; on narrow windows they stack.
(defn panel []
  [:aside.panel
   [:section
    [:header
     [:h1 "async-life " [fps]]
     [:p.subtitle "Simple attraction rules, surprisingly lifelike motion."]]
    [toolbar]
    [:h2 "Rules"]
    [presets]
    [matrix-editor]]
   [:section
    [:h2 "World"]
    [slider {:label "Particles" :k :n :min 200 :max 3000 :step 100}]
    [slider {:label "Colours" :k :k :min 2 :max 8 :step 1 :on-change state/set-colors!}]
    [slider {:label "Reach" :k :r-max :min 0.04 :max 0.2 :step 0.005 :fmt (fmt-fixed 3)}]
    [slider {:label "Force" :k :force-factor :min 1 :max 30 :step 0.5 :fmt (fmt-fixed 1)}]
    [slider {:label "Friction half-life" :k :friction-half-life :min 0.005 :max 0.2 :step 0.005
             :fmt (fmt-fixed 3)}]
    [:h2 "Look"]
    [slider {:label "Trails" :k :trail :min 0 :max 0.95 :step 0.05 :fmt (fmt-fixed 2)}]
    [slider {:label "Glow size" :k :particle-size :min 4 :max 32 :step 1}]]])

(defn app []
  [:main.layout
   [stage]
   [panel]])
