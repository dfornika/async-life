(ns dfornika.async-life.ui
  (:require [reagent.core :as r]
            [shadow.lazy :as lazy]
            [dfornika.async-life.palette :as palette]
            [dfornika.async-life.persist :as persist]
            [dfornika.async-life.render :as render]
            [dfornika.async-life.rules :as rules]
            [dfornika.async-life.script :as script]
            [dfornika.async-life.audio :as audio]
            [dfornika.async-life.script-runtime :as script-rt]
            [dfornika.async-life.sim :as sim]
            [clojure.string :as str]
            [dfornika.async-life.brush :as brush]
            [dfornika.async-life.control :as control]
            [dfornika.async-life.history :as history]
            [dfornika.async-life.state :as state]
            [dfornika.async-life.view :as view]))

(defn- fmt-fixed [digits]
  (fn [v] (.toFixed (js/Number v) digits)))

(defn- spray-count
  "Particles added per spray tick (20 a second) for a brush of `size` px."
  [size]
  (max 2 (js/Math.round (/ size 8))))

(defn- attach-view-controls!
  "Pointer controls on the canvas. Scroll zooms toward the cursor. Dragging
  pans the view, grabs particles or sprays new ones, depending on the tool;
  right- or middle-dragging always pans. Two fingers pinch to zoom and
  move together to pan, whatever the tool. Double-click resets the view.
  Native listeners, because React's wheel listener is passive and can't
  stop the browser from zooming the page on a trackpad pinch. Returns a
  function that removes them."
  [^js el]
  (let [!drag  (atom nil)
        ;; pointers down on the canvas: id -> [px py], for pinching
        !down  (atom {})
        ;; a circle that shows the brush under the pointer
        ^js ring (doto (js/document.createElement "div")
                   (-> .-className (set! "brush-ring")))
        _      (.appendChild el ring)
        local  (fn [^js e]
                 (let [^js r (.getBoundingClientRect el)]
                   [(- (.-clientX e) (.-left r)) (- (.-clientY e) (.-top r))
                    (.-width r) (.-height r)]))
        ;; pointer position and brush radii in world units
        at     (fn [px py w h]
                 (let [world   @state/!world
                       [fx fy] (view/to-world @state/!view w h px py)]
                   [(* fx (sim/width world)) (* fy (sim/height world))]))
        radii  (fn [w h]
                 (let [world @state/!world
                       z     (:zoom @state/!view)
                       size  (get-in @state/app [:brush :size])]
                   [(/ (* size (sim/width world)) (* w z))
                    (/ (* size (sim/height world)) (* h z))]))
        show-ring! (fn [px py]
                     (let [tool (:tool @state/app)
                           size (get-in @state/app [:brush :size])
                           ^js st (.-style ring)]
                       (if (= tool :pan)
                         (set! (.-display st) "none")
                         (do (set! (.-display st) "block")
                             (set! (.-width st) (str (* 2 size) "px"))
                             (set! (.-height st) (str (* 2 size) "px"))
                             (set! (.-left st) (str (- px size) "px"))
                             (set! (.-top st) (str (- py size) "px"))
                             (.toggle (.-classList ring) "adding" (= tool :add))))))
        spray! (fn []
                 (when-let [{:keys [px py w h]} @!drag]
                   (let [[x y]   (at px py w h)
                         [rx ry] (radii w h)
                         {:keys [size color]} (:brush @state/app)
                         k       (rules/color-count (state/current-rules))]
                     (swap! state/!world brush/spray (min color (dec k))
                            (spray-count size) x y rx ry))))
        wheel  (fn [^js e]
                 (.preventDefault e)
                 (let [[px py w h] (local e)
                       ;; deltaMode 1 is lines (some mice in Firefox)
                       dy (* (.-deltaY e) (if (= 1 (.-deltaMode e)) 16 1))]
                   (swap! state/!view view/zoom-at w h px py (view/wheel-factor dy))
                   (show-ring! px py)))
        end-drag! (fn []
                    (when-let [{:keys [timer]} @!drag]
                      (when timer (js/clearInterval timer)))
                    (reset! !drag nil)
                    ;; held particles keep the pointer's last velocity
                    (reset! state/!grab nil))
        pinch-start! (fn [^js e]
                       ;; a second finger: whatever the first was doing
                       ;; stops, and the two pinch
                       (let [[_ _ w h] (local e)]
                         (end-drag!)
                         (.preventDefault e)
                         (.setPointerCapture el (.-pointerId e))
                         (reset! !drag {:mode :pinch :w w :h h})))
        drag-down! (fn [^js e]
                     (let [[px py w h] (local e)
                           button (.-button e)
                           tool   (:tool @state/app)
                           world  @state/!world
                           [x y]  (when world (at px py w h))
                           held   (when (and world (= tool :grab) (zero? button))
                                    (let [[rx ry] (radii w h)
                                          ids     (brush/pick world x y rx ry)]
                                      (when (pos? (.-length ids))
                                        (brush/grab world ids x y))))
                           mode   (cond
                                    (not (zero? button)) :pan
                                    held                 :grab
                                    (and world (= tool :add)) :add
                                    :else                :pan)]
                       (when (#{0 1 2} button)
                         (.preventDefault e)
                         (.setPointerCapture el (.-pointerId e))
                         (reset! !drag {:mode mode :cx (.-clientX e) :cy (.-clientY e)
                                        :px px :py py :w w :h h})
                         (.add (.-classList el) "dragging")
                         (case mode
                           :grab (reset! state/!grab {:held held :x x :y y :vx 0.0 :vy 0.0
                                                      :t (js/performance.now)})
                           :add  (do (spray!)
                                     (swap! !drag assoc :timer (js/setInterval spray! 50)))
                           nil))))
        down   (fn [^js e]
                 ;; the first finger of a new touch is primary: forget any
                 ;; pointer whose release we missed
                 (when (.-isPrimary e) (reset! !down {}))
                 (swap! !down assoc (.-pointerId e) (vec (take 2 (local e))))
                 (cond
                   ;; a third finger takes no part
                   (= :pinch (:mode @!drag)) nil
                   (= 2 (count @!down))      (pinch-start! e)
                   :else                     (drag-down! e)))
        drag-move! (fn [^js e px py w h]
                     (when-let [{:keys [mode cx cy]} @!drag]
                       (let [x (.-clientX e)
                             y (.-clientY e)]
                         (swap! !drag assoc :cx x :cy y :px px :py py :w w :h h)
                         (case mode
                           :pan  (swap! state/!view view/pan-by w h (- x cx) (- y cy))
                           :grab (when-let [g @state/!grab]
                                   (let [world   @state/!world
                                         [wx wy] (at px py w h)
                                         now     (js/performance.now)
                                         dt      (max 0.004 (/ (- now (:t g)) 1000))
                                         ;; pointer velocity, smoothed and capped
                                         inst    (fn [d len v]
                                                   (let [u (/ (sim/wrap-delta d len) dt)]
                                                     (-> (+ (* 0.5 v) (* 0.5 u)) (max -2.0) (min 2.0))))]
                                     (reset! state/!grab
                                             (assoc g :x wx :y wy :t now
                                                    :vx (inst (- wx (:x g)) (sim/width world) (:vx g))
                                                    :vy (inst (- wy (:y g)) (sim/height world) (:vy g))))))
                           nil))))
        move   (fn [^js e]
                 (let [[px py w h] (local e)
                       id     (.-pointerId e)
                       before @!down]
                   (when (contains? before id)
                     (swap! !down assoc id [px py]))
                   (if (= :pinch (:mode @!drag))
                     (when (and (= 2 (count before)) (contains? before id))
                       (let [ids (keys before)]
                         (swap! state/!view view/pinch w h
                                (mapv before ids) (mapv @!down ids))))
                     (do (show-ring! px py)
                         (drag-move! e px py w h)))))
        up     (fn [^js e]
                 (swap! !down dissoc (.-pointerId e))
                 (when (.hasPointerCapture el (.-pointerId e))
                   (.releasePointerCapture el (.-pointerId e)))
                 (if (= :pinch (:mode @!drag))
                   ;; after a pinch, the finger left behind does nothing
                   ;; until every finger is up
                   (when (empty? @!down)
                     (end-drag!)
                     (.remove (.-classList el) "dragging"))
                   (when @!drag
                     (end-drag!)
                     (.remove (.-classList el) "dragging"))))
        leave  (fn [_]
                 (when-not @!drag
                   (set! (.. ring -style -display) "none")))
        dbl    (fn [_]
                 (when (= :pan (:tool @state/app))
                   (state/reset-view!)))
        menu   (fn [^js e] (.preventDefault e))
        events [["wheel" wheel #js {:passive false}]
                ["pointerdown" down nil]
                ["pointermove" move nil]
                ["pointerup" up nil]
                ["pointercancel" up nil]
                ["pointerleave" leave nil]
                ["dblclick" dbl nil]
                ["contextmenu" menu nil]]]
    (doseq [[ev f opts] events]
      (.addEventListener el ev f opts))
    (fn []
      (when-let [{:keys [timer]} @!drag]
        (when timer (js/clearInterval timer)))
      (.remove ring)
      (doseq [[ev f] events]
        (.removeEventListener el ev f)))))

(def ^:private tool-names
  [[:pan  "Move" "Drag to move the view (Esc)"]
   [:grab "Grab" "Drag particles under the brush; let go to throw them (G)"]
   [:add  "Add"  "Drag to spray new particles of the chosen colour (A)"]])

(defn- shown
  "The panel's paint for each of `colors`: CSS variables that follow the
  colours the particles are showing, cycling included (the render loop
  sets them; see `palette/set-css-colors!`)."
  [colors]
  (mapv palette/css-var (range (count colors))))

(defn tools
  "Tool picker over the top-left corner of the canvas."
  []
  (let [{:keys [tool brush]} @state/app
        colors (shown (:colors (state/current-rules)))
        color  (min (:color brush) (dec (count colors)))]
    [:div.tools
     (-> [:div.tool-buttons]
         (into (for [[id label title] tool-names]
                 [:button {:class    (when (= tool id) "active")
                           :title    title
                           :on-click #(state/set-tool! id)}
                  label]))
         ;; toggles, set a little apart from the tools, or on a row of
         ;; their own on phones, clear of the floating matrix
         (conj [:span.row-break.phone-only])
         (conj [:button.toggle {:class    (when (:chart? @state/app) "active")
                                :title    "Show or hide the population chart (C)"
                                :on-click state/toggle-chart!}
                "Chart"])
         ;; phones only: the matrix floats over the canvas
         (conj [:button.phone-only.toggle {:class    (when (:matrix-widget? @state/app) "active")
                                    :title    "Show or hide the matrix"
                                    :on-click state/toggle-matrix-widget!}
                "Matrix"]))
     (when (not= tool :pan)
       [:label.brush-size {:title "Brush size"}
        [:span "Size"]
        [:input {:type      "range" :min 8 :max 160 :step 2
                 :value     (:size brush)
                 :on-change #(state/set-brush-size! (js/parseFloat (.. % -target -value)))}]])
     (when (= tool :add)
       (into [:div.brush-colors]
             (map-indexed (fn [i c]
                            [:button.swatch-button
                             {:class      (when (= i color) "active")
                              :style      {:background c :color c}
                              :title      (str "Add colour " (inc i))
                              :aria-label (str "Add colour " (inc i))
                              :on-click   #(state/set-brush-color! i)}])
                          colors)))]))

(defn stage
  "Host element for the Pixi canvas."
  []
  ;; Created once so React doesn't detach/reattach on every render.
  ;; Returns nil on purpose: in React 19 a returned function is a cleanup.
  (let [!detach (atom nil)
        ref-fn  (fn [el]
                  (when-let [f @!detach] (f))
                  (reset! !detach nil)
                  (if el
                    (do (render/attach! el)
                        (reset! !detach (attach-view-controls! el)))
                    (render/detach!))
                  nil)]
    (fn []
      [:div.stage {:ref ref-fn}])))

(defn population-chart
  "Each colour's share of the particles over the last stretch of simulated
  time, stacked, over the corner of the canvas."
  []
  (when (:chart? @state/app)
    (let [samples @state/!history
          colors  (shown (:colors (state/current-rules)))
          w 300 h 72]
      [:div.chart
       [:div.chart-head
        [:span "Population"
         (when-let [gone (seq (history/extinct samples))]
           [:span.extinct (str " · " (count gone) " died out")])]
        [:button.chart-close {:on-click   state/toggle-chart!
                              :title      "Hide the chart (C)"
                              :aria-label "Hide the population chart"}
         "×"]]
       (if (and (< 1 (count samples)) (= (count colors) (count (peek samples))))
         (into [:svg {:view-box              (str "0 0 " w " " h)
                      :preserve-aspect-ratio "none"}]
               (map (fn [c path] [:path {:d path :style {:fill c}}])
                    colors
                    (history/stacked-areas samples w h)))
         [:div.chart-empty "Collecting…"])])))

(defn view-badge
  "Shown over the canvas while zoomed or panned."
  []
  (let [v @state/!view]
    (when-not (view/default-view? v)
      [:button.reset-view {:on-click state/reset-view!
                           :title    "Back to the whole world (or double-click)"}
       (str "Reset view · " (.toFixed (:zoom v) 1) "×")])))

;; ---------------------------------------------------------------------------
;; Controls tab

(defn group
  "A titled group of controls that folds away with a click on its title;
  folded groups stay folded next time."
  [id title & body]
  (let [open? (not (contains? (:folded @state/app) id))]
    (into [:div.group {:class (when-not open? "folded")}
           [:h2 [:button.group-title {:on-click      #(state/toggle-group! id)
                                      :aria-expanded open?
                                      :title         (if open? "Fold away" "Show")}
                 [:span.chevron (if open? "▾" "▸")] title]]]
          (when open? body))))

(defn fold-section
  "A panel section that is one foldable `group`. Opts: :id, :title,
  :wide? (spans the panel's columns)."
  [{:keys [id title wide?]} & body]
  [:section {:class (when wide? "wide")}
   (into [group id title] body)])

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

(defn live-matrix
  "What the world is using now, when a running script or evolution has
  moved it away from your settings (see `script/live-matrix`)."
  []
  (script/live-matrix (state/current-rules) @state/stats))

(defn- moved? [live saved] (> (js/Math.abs (- live saved)) 0.05))

(defn matrix-editor
  "The one attraction matrix. Each cell shows the value in effect: your
  setting, or what a running script or evolution has made of it, with
  your setting small in the corner where they differ. Clicking changes
  your setting."
  []
  (let [{:keys [colors matrix]} (state/current-rules)
        live   (:matrix (live-matrix))
        k      (count colors)
        swatch (fn [i] [:div.swatch {:style {:background (palette/css-var i)
                                             :color      (palette/css-var i)}}])]
    (into [:div.matrix.compact {:style {:grid-template-columns (str "repeat(" (inc k) ", 1fr)")}}
           [:div.corner]]
          (concat
           (map swatch (range k))
           (mapcat
            (fn [i]
              (cons
               (swatch i)
               (for [j (range k)
                     :let [saved (get-in matrix [i j])
                           v     (if live (get-in live [i j] saved) saved)
                           diff? (and live (moved? v saved))]]
                 [:button.cell
                  {:class           (when diff? "moved")
                   :style           (cell-style v)
                   :title           (if live
                                      (str "Now " (.toFixed v 2) ", your setting "
                                           (.toFixed saved 2)
                                           ". Click +, right-click −, shift-click 0 "
                                           "change your setting.")
                                      (str "Attraction " (.toFixed v 2)))
                   :on-click        (fn [e]
                                      (if (.-shiftKey e)
                                        (state/zero-cell! i j)
                                        (state/nudge-cell! i j 0.2)))
                   :on-context-menu (fn [e]
                                      (.preventDefault e)
                                      (state/nudge-cell! i j -0.2))}
                  (.toFixed v 1)
                  (when diff? [:span.saved-value (.toFixed saved 1)])])))
            (range k))))))

(defn generators []
  (let [current (:generator @state/app)]
    (into [:div.presets]
          (for [[id label] sim/presets]
            [:button {:class    (when (= id current) "active")
                      :title    (str "New " label " colours and matrix")
                      :on-click #(state/new-rules! id)}
             label]))))

(defn checker-slider
  "While the matrix is a checkerboard: one slider from one phase, through
  neutral, to the other. Gone once a cell is edited by hand."
  []
  (when-let [level (rules/checker-level (:matrix (state/current-rules)))]
    [slider {:label     "Checkerboard"
             :value     level
             :min       -1
             :max       1
             :step      0.05
             :fmt       #(cond (zero? %) "neutral"
                               (pos? %)  (str "+" (.toFixed % 2) " (own colour pulls)")
                               :else     (str (.toFixed % 2) " (own colour pushes)"))
             :on-change state/set-checker!}]))

(defn color-cycle
  "Rotate which colour each type shows, without changing what it does."
  []
  (let [current (:cycle @state/app)]
    [:div.cycle
     [:span.cycle-label "Colour cycle"]
     (into [:span.segmented]
           (for [[id label] palette/cycle-speeds]
             [:button {:class    (when (= id current) "active")
                       :title    (if (= id :off)
                                   "Every colour back in its place"
                                   "Slide the colours round, each type taking the next one's colour")
                       :on-click #(state/set-cycle! id)}
              label]))]))

(defn sound-controls
  "Sound on/off (M) and volume. Off by default."
  []
  (let [{:keys [on? volume groove]} (:sound @state/app)
        status @audio/!status]
    [:<>
     [:label.check
      [:input {:type      "checkbox"
               :checked   (boolean on?)
               :disabled  (= status :unsupported)
               :on-change #(state/set-sound! (not on?))}]
      " Sound (M)"]
     (when on?
       [slider {:label     "Volume"
                :value     volume
                :min       0
                :max       1
                :step      0.05
                :fmt       #(str (js/Math.round (* 100 %)) "%")
                :on-change state/set-volume!}])
     (when on?
       [slider {:label     "Groove"
                :value     (or groove 0.5)
                :min       0
                :max       1
                :step      0.05
                :fmt       #(cond (zero? %) "straight"
                                  :else     (str (js/Math.round (* 100 %)) "%"))
                :on-change state/set-groove!}])
     (case status
       :waiting     [:p.hint "Sound starts with your next click or key press."]
       :unsupported [:p.hint "This browser can't play the sound."]
       nil)]))

(defn physics-sliders []
  [:<>
   [slider {:label "Force" :path [:physics :force] :min 1 :max 30 :step 0.5
            :fmt (fmt-fixed 1)}]
   [slider {:label "Friction half-life" :path [:physics :friction] :min 0.005 :max 0.2
            :step 0.005 :fmt (fmt-fixed 3)}]
   [slider {:label "Reach" :path [:physics :reach] :min 0.04 :max 0.2 :step 0.005
            :fmt (fmt-fixed 3)}]])

(defn pinned
  "The matrix and the physics sliders, above the tabs so they stay in view
  whichever tab is open. Folds to one line."
  []
  (let [open? (:pinned-open? @state/app)]
    [:div.pinned {:class (when-not open? "folded")}
     [:button.pinned-toggle {:on-click state/toggle-pinned!
                             :aria-expanded (boolean open?)
                             :title (if open? "Fold the matrix and physics away" "Show the matrix and physics")}
      [:span.chevron (if open? "▾" "▸")] " Matrix and physics"]
     (when open?
       (let [{:keys [by]} (live-matrix)]
         [:div.pinned-body
          [:div.pinned-matrix
           (when by [:p.live-label "Live: " by " running"])
           [matrix-editor]
           [:p.hint
            (if by
              "Showing what's in effect now; small corner numbers are your settings, which clicks change."
              "Row reacts to column: green pulls, red pushes. Click +, right-click −, shift-click 0.")]]
          [:div.pinned-sliders
           [physics-sliders]]]))]))

(defn matrix-widget
  "Phones: the matrix in a small floating box over the canvas, like the
  population chart, instead of above the tabs."
  []
  (when (:matrix-widget? @state/app)
    (let [{:keys [by]} (live-matrix)]
      [:div.matrix-widget.phone-only
       [:div.chart-head
        [:span "Matrix" (when by [:span.live-label (str " · live, " by)])]
        [:button.chart-close {:on-click   state/toggle-matrix-widget!
                              :title      "Hide the matrix"
                              :aria-label "Hide the matrix"}
         "×"]]
       [matrix-editor]])))

(defn world-tab []
  [:<>
   ;; phones: the physics sliders live here, the matrix floats over the canvas
   [:section.phone-only
    [group :physics "Physics"
     [physics-sliders]]]
   [:section
    [group :new-rules "New rules"
     [generators]
     [checker-slider]]
    [group :world "World"
     [slider {:label "Particles" :path [:world :particles] :min 200 :max 3000 :step 100}]
     [slider {:label     "Colours"
              :value     (rules/color-count (state/current-rules))
              :min       rules/min-colors
              :max       rules/max-colors
              :step      1
              :on-change state/set-colors!}]]]
   [:section
    [group :look "Look and sound"
     [slider {:label "Trails" :path [:look :trail] :min 0 :max 0.95 :step 0.05
              :fmt (fmt-fixed 2)}]
     [slider {:label "Glow size" :path [:look :glow] :min 4 :max 32 :step 1}]
     [color-cycle]
     [sound-controls]
     [:p.hint "On the canvas: scroll to zoom, drag to pan, double-click to "]
     "reset. Grab (G) drags particles, Add (A) sprays new ones."]]])

;; ---------------------------------------------------------------------------
;; Evolution tab

(defn- fmt-percent [v] (str (js/Math.round (* 100 v)) "%"))

(defn fitness-choice []
  (let [current (:fitness (rules/evolution (state/current-rules)))]
    (into [:div.presets]
          (for [[id label title] sim/fitness-kinds]
            [:button {:class    (when (= id current) "active")
                      :title    title
                      :on-click #(state/set-rule! [:layers :evolution :fitness] id)}
             label]))))

(defn evolution-status []
  (let [{:keys [colors]} (state/current-rules)
        {:keys [generation mean]} (:evolution @state/stats)]
    (when (and mean (= (count colors) (count mean)))
      [:<>
       [:p.generation "Generation " generation]
       [:p.hint "The matrix at the top shows each colour's average genome "
        "while evolution runs, with your starting values in the corners."]
       [:div.toolbar
        [:button {:on-click state/keep-evolved!
                  :title    "Make the evolved averages your matrix, so you can save or share them"}
         "Keep evolved rules"]]])))

(defn evolution-settings []
  (let [on? (some? (rules/evolution (state/current-rules)))]
    [fold-section {:id :evolution :title "Evolution"}
     [:p.hint
      "Each particle carries its own copy of its colour's row of the matrix. "
      "Every so often the least fit of each colour are replaced by mutated "
      "copies of the fittest, born beside their parent."]
     [:div.toolbar
      [:button {:class    (when on? "active")
                :on-click #(state/set-evolution! (not on?))}
       (if on? "Evolution on" "Turn on evolution")]]
     (when on?
       [:<>
        [:h2 "Fittest means"]
        [fitness-choice]
        (when (= :none (:fitness (rules/evolution (state/current-rules))))
          [:p.hint "Nothing evolves yet: pick what counts as fit to start."])
        [slider {:label "Mutation" :path [:layers :evolution :mutation]
                 :min 0 :max 0.3 :step 0.01 :fmt (fmt-fixed 2)}]
        [slider {:label "Select every" :path [:layers :evolution :interval]
                 :min 0.2 :max 5 :step 0.1 :fmt #(str (.toFixed % 1) " s")}]
        [slider {:label "Replaced each time" :path [:layers :evolution :replace]
                 :min 0.01 :max 0.25 :step 0.01 :fmt fmt-percent}]
        [evolution-status]])]))

(defn- change-style [delta]
  ;; outline cells that moved away from the starting matrix
  (let [a (min 1 (* 2 (js/Math.abs delta)))]
    {:box-shadow (str "inset 0 0 0 2px rgba(255, 255, 255, " a ")")}))

(defn evolution-tab []
  [evolution-settings])

;; ---------------------------------------------------------------------------
;; Transmutation tab

(defn population
  "A bar of how many particles each colour has."
  []
  (let [colors (shown (:colors (state/current-rules)))
        counts (:counts @state/stats)
        total  (reduce + counts)]
    (if (and (pos? total) (= (count colors) (count counts)))
      (into [:div.population]
            (map (fn [c n]
                   [:div {:style {:flex-grow  n
                                  :background c}
                          :title (str n " particles")}])
                 colors counts))
      [:div.population])))

(defn transmutation-settings []
  (let [on? (some? (rules/transmutation (state/current-rules)))]
    [fold-section {:id :transmutation :title "Transmutation"}
     [:p.hint
      "When two colours touch, one can turn into the other, taking the "
      "toucher's genome with it. The table says which colours convert which."]
     [:div.toolbar
      [:button {:class    (when on? "active")
                :on-click #(state/set-transmutation! (not on?))}
       (if on? "Transmutation on" "Turn on transmutation")]]
     (when on?
       [:<>
        [slider {:label "Rate" :path [:layers :transmutation :rate]
                 :min 0 :max 10 :step 0.1 :fmt (fmt-fixed 1)}]
        [slider {:label "Touching within" :path [:layers :transmutation :contact]
                 :min 0.1 :max 1 :step 0.05
                 :fmt #(str (js/Math.round (* 100 %)) "% of reach")}]
        [slider {:label "Spontaneous" :path [:layers :transmutation :spontaneous]
                 :min 0 :max 0.1 :step 0.001
                 :fmt #(if (zero? %) "off" (str (.toFixed % 3) " per second"))}]
        [:p.hint
         "Spontaneous switches let any particle change colour on its own, "
         "now and then, so a colour that died out can come back. Clear the "
         "table below to keep only these."]
        [:h2 "Colours now"]
        [population]])]))

(defn- table-style [v]
  {:background (str "rgba(124, 156, 255, " v ")")})

(defn transmutation-table []
  (let [{:keys [colors] :as rs} (state/current-rules)
        table  (:table (rules/transmutation rs))
        k      (count colors)
        swatch (fn [i] [:div.swatch {:style {:background (palette/css-var i)
                                             :color      (palette/css-var i)}}])]
    (when (and table (= k (count table)))
      [fold-section {:id :conversion :title "Conversion table"}
       (into [:div.presets]
             (for [[id label title] rules/table-patterns]
               [:button {:title title :on-click #(state/fill-table! id)} label]))
       (into [:div.matrix {:style {:grid-template-columns (str "repeat(" (inc k) ", 1fr)")}}
              [:div.corner]]
             (concat
              (map swatch (range k))
              (mapcat
               (fn [i]
                 (cons
                  (swatch i)
                  (for [j (range k)
                        :let [v (get-in table [i j])]]
                    (if (= i j)
                      [:div.cell.readonly.self]
                      [:button.cell
                       {:style           (table-style v)
                        :title           (str "How fast this row's colour turns into "
                                              "this column's when touched by it: "
                                              (.toFixed v 2))
                        :on-click        (fn [e]
                                           (if (.-shiftKey e)
                                             (state/zero-table-cell! i j)
                                             (state/nudge-table-cell! i j 0.1)))
                        :on-context-menu (fn [e]
                                           (.preventDefault e)
                                           (state/nudge-table-cell! i j -0.1))}
                       (if (zero? v) "" (.toFixed v 2))]))))
               (range k))))
       [:p.hint
        "Row: the colour that changes. Column: what touches it and what it "
        "becomes. Click +, right-click −, shift-click 0."]])))

(defn transmutation-tab []
  [:<>
   [transmutation-settings]
   [transmutation-table]])

;; ---------------------------------------------------------------------------
;; Script tab

(defn- apply-shortcut? [^js e]
  (and (= "Enter" (.-key e)) (or (.-metaKey e) (.-ctrlKey e))))

(def ^:private editor-api
  (lazy/loadable dfornika.async-life.editor/api))

(defn- plain-editor
  "The textarea `code-editor` falls back to."
  [{:keys [value read-only? on-change on-submit rows placeholder class]}]
  [:textarea.edn.code {:class         class
                       :value         (or value "")
                       :read-only     read-only?
                       :spell-check   false
                       :auto-complete "off"
                       :rows          (or rows 12)
                       :placeholder   placeholder
                       :on-change     #(when on-change (on-change (.. % -target -value)))
                       :on-key-down   (fn [e]
                                        (when (and on-submit (apply-shortcut? e))
                                          (.preventDefault e)
                                          (on-submit (.. e -target -value))))}])

(defn error-boundary
  "Shows `child`, or `fallback` once anything under `child` throws while
  rendering or updating, so one broken part can't blank the page."
  [_fallback _child]
  (let [!error (r/atom nil)]
    (r/create-class
     {:display-name                 "error-boundary"
      :get-derived-state-from-error (fn [e] (reset! !error e) #js {})
      :component-did-catch          (fn [_ e _info]
                                      (js/console.warn "Part of the panel failed; showing a simpler version" e))
      :reagent-render               (fn [fallback child]
                                      (if @!error fallback child))})))

(defn- cm-editor
  "CodeMirror once its module has loaded; the plain textarea until then,
  if it can't load, or if it fails."
  [_]
  (let [!ready  (r/atom (lazy/ready? editor-api))
        !failed (r/atom false)
        !el     (atom nil)
        !ed     (atom nil)
        drop!   (fn []
                  (when-let [ed @!ed]
                    (reset! !ed nil)
                    (try ((:destroy! @editor-api) ed) (catch :default _ nil))))
        sync!   (fn [this]
                  (let [{:keys [value read-only? on-change on-submit rows]} (r/props this)
                        api (when (and @!ready (not @!failed)) @editor-api)]
                    (when (and api @!el)
                      (try
                        (if-let [ed @!ed]
                          (do ((:set-handlers! api) ed {:on-change on-change :on-submit on-submit})
                              ((:set-read-only! api) ed read-only?)
                              ((:set-value! api) ed (or value "")))
                          (reset! !ed ((:mount! api) @!el
                                                     {:value      (or value "")
                                                      :read-only? read-only?
                                                      :on-change  on-change
                                                      :on-submit  on-submit
                                                      :min-height (str (* 1.45 12.5 (or rows 12)) "px")})))
                        (catch :default e
                          (js/console.warn "The code editor failed; using a plain one" e)
                          (drop!)
                          (reset! !failed true))))))]
    (when-not @!ready
      (-> (lazy/load editor-api)
          (.then #(reset! !ready true))
          (.catch (fn [e]
                    (js/console.warn "The code editor didn't load; using a plain one" e)
                    (reset! !failed true)))))
    (r/create-class
     {:display-name           "code-editor"
      :component-did-mount    sync!
      :component-did-update   sync!
      :component-will-unmount (fn [_] (drop!))
      :reagent-render
      (fn [{:keys [class] :as props}]
        (if (and @!ready (not @!failed))
          [:div.code-editor {:class class :ref #(reset! !el %)}]
          [plain-editor props]))})))

(defn code-editor
  "A code editor: CodeMirror (syntax colours, matching brackets) once its
  module has loaded, a plain textarea until then or if anything about it
  fails. Props: :value, :read-only?, :on-change (gets the text),
  :on-submit (⌘/Ctrl+Enter), :rows (height), :placeholder, :class."
  [props]
  [error-boundary [plain-editor props] [cm-editor props]])

(defn- color-name [i] (str "Colour " (inc i)))

(defn- script-status-line []
  (let [{:keys [status message]} @script-rt/!status
        t (get-in @state/stats [:script :t])]
    [:span.edn-status {:class (when (= status :error) "error")}
     (case status
       :loading "Loading the interpreter…"
       :running (str "Running" (when t (str ", t = " (.toFixed t 1) " s")) ".")
       :error   message
       "Off.")]))

(defn- code-box
  "A code textarea with its own draft, so typing doesn't restart the
  script. `on-run` gets the edited code."
  [_code _on-run]
  ;; give it a key that changes with the code, so a new example or colour
  ;; starts without a draft
  (let [!draft (r/atom nil)]
    (fn [code on-run]
      (let [text   (or @!draft code "")
            dirty? (and (some? @!draft) (not= @!draft code))
            ;; reads the draft when called, so ⌘/Ctrl+Enter straight
            ;; after typing runs what was typed
            run!   (fn []
                     (let [d @!draft]
                       (when (and (some? d) (not= d code)) (on-run d)))
                     (reset! !draft nil))]
        [:<>
         [code-editor {:value       text
                       :rows        10
                       :placeholder "(fn [{:keys [row]}] row)"
                       :on-change   #(reset! !draft %)
                       :on-submit   (fn [text] (reset! !draft text) (run!))}]
         [:div.edn-actions
          [:button.primary {:disabled (not dirty?) :on-click run!} "Run"]
          [:button {:disabled (not dirty?) :on-click #(reset! !draft nil)} "Revert"]
          (if dirty?
            [:span.edn-status "Edited: run it with ⌘/Ctrl+Enter."]
            [script-status-line])]]))))

(defn- per-color-editor
  "Pick a colour, give it a personality or write its function."
  []
  (let [!selected (r/atom 0)]
    (fn []
      (let [{:keys [colors] :as rs} (state/current-rules)
            per-color (:per-color (rules/script-layer rs))
            k         (count colors)
            sel       (min @!selected (dec k))
            code      (get per-color sel)
            label-of  (fn [c] (if-let [id (script/personality-of c)]
                                (some (fn [[i l]] (when (= i id) l)) script/personalities)
                                (if c "Custom" "Matrix")))]
        [:<>
         (into [:div.color-picks]
               (map-indexed
                (fn [i c]
                  [:button.color-pick {:class    (when (= i sel) "active")
                                       :on-click #(reset! !selected i)
                                       :title    (str (color-name i) ": " (label-of (get per-color i)))}
                   [:span.dot {:style {:background (palette/css-var i) :color (palette/css-var i)}}]
                   (label-of (get per-color i))])
                colors))
         [:div.presets
          [:button {:class    (when (nil? code) "active")
                    :title    "No function: this colour follows its matrix row"
                    :on-click #(state/set-color-code! sel nil)}
           "Matrix"]
          (for [[id label] script/personalities]
            ^{:key id}
            [:button {:class    (when (= code (script/personality-code id)) "active")
                      :on-click #(state/set-color-code! sel (script/personality-code id))}
             label])]
         ^{:key (str sel ":" (hash code))}
         [code-box code #(state/set-color-code! sel (when-not (str/blank? %) %))]
         [:div.toolbar
          [:button {:on-click state/cast-personalities!
                    :title    "Give each colour a different example"}
           "Mix personalities"]]]))))

(defn script-editor []
  (let [rs    (state/current-rules)
        layer (rules/script-layer rs)
        on?   (some? layer)
        mode  (or (:mode layer) :whole)
        code  (:code layer)
        {:keys [warnings]} @script-rt/!status]
    [fold-section {:id :script :title "Rules as ClojureScript" :wide? true}
     [:p.hint
      "A function, run every so often (not for every particle), that "
      "gets the time and how many particles each colour has, and returns "
      "changes to the rules. Use one function for the whole matrix, or give "
      "each colour its own, which gets that colour's row and returns a new one."]
     ;; The mode switch shows even while the script is off; picking a
     ;; mode turns the script on in that mode.
     [:div.toolbar
      [:button {:class    (when on? "active")
                :on-click #(state/set-script! (not on?))}
       (if on? "Script on" "Turn on script")]
      [:span.segmented
       [:button {:class    (when (and on? (= mode :whole)) "active")
                 :title    "One function returns the whole matrix"
                 :on-click #(state/set-script-mode! :whole)}
        "Whole matrix"]
       [:button {:class    (when (and on? (= mode :per-color)) "active")
                 :title    "Each colour gets its own function"
                 :on-click #(state/set-script-mode! :per-color)}
        "Per colour"]]
      (when on?
        [:button {:on-click script-rt/restart!
                  :title    "Run it again from t = 0"}
         "Restart"])]
     (when on?
       [:<>
        (if (= mode :per-color)
          [per-color-editor]
          [:<>
           (into [:div.presets]
                 (for [[id label] script/presets]
                   [:button {:class    (when (= code (script/preset-code id)) "active")
                             :on-click #(state/set-script-code! (script/preset-code id))}
                    label]))
           ^{:key (hash code)}
           [code-box code state/set-script-code!]])
        (when (seq warnings)
          (into [:ul.problems] (for [msg warnings] [:li.warning msg])))
        [slider {:label "Runs every" :path [:layers :script :every]
                 :min 0.02 :max 2 :step 0.02
                 :fmt #(str (.toFixed % 2) " s")}]])]))

(defn- readonly-matrix
  "A k×k grid of `live` values, outlined where they differ from `base`."
  [colors live base]
  (let [k      (count colors)
        swatch (fn [i] [:div.swatch {:style {:background (palette/css-var i)
                                             :color      (palette/css-var i)}}])]
    (into [:div.matrix {:style {:grid-template-columns (str "repeat(" (inc k) ", 1fr)")}}
           [:div.corner]]
          (concat
           (map swatch (range k))
           (mapcat
            (fn [i]
              (cons
               (swatch i)
               (for [j (range k)
                     :let [v (get-in live [i j] 0)
                           b (get-in base [i j] 0)]]
                 [:div.cell.readonly
                  {:style (merge (cell-style v) (change-style (- v b)))
                   :title (str "Rules " (.toFixed b 2) ", script " (.toFixed v 2))}
                  (.toFixed v 1)])))
            (range k))))))

;; Settings a script can change besides the matrix: label, where the rule
;; map keeps it, where the script's output has it, decimals to show.
(def ^:private script-settings
  [["Force"              [:physics :force]                  [:physics :force]    1]
   ["Friction half-life" [:physics :friction]               [:physics :friction] 3]
   ["Reach"              [:physics :reach]                  [:physics :reach]    3]
   ["Inner"              [:physics :inner]                  [:physics :inner]    2]
   ["Transmutation rate" [:layers :transmutation :rate]        [:rate]           2]
   ["Spontaneous"        [:layers :transmutation :spontaneous] [:spontaneous]    3]])

(defn script-now
  "Everything the running script is using right now: the matrix, the
  physics and transmutation settings, and the transmutation table, each
  next to the rule map's own value."
  []
  (let [{:keys [colors] :as rs} (state/current-rules)
        {live :matrix out :out} (:script @state/stats)
        k     (count colors)
        fmt   (fn [v d] (if (number? v) (.toFixed v d) "off"))]
    [fold-section {:id :script-now :title "What the script is using now"}
     (if-not (and live (= k (count live)))
       [:p.hint "While a script runs, the matrix and settings it's using show here."]
       [:<>
        [:p.hint "The matrix it's using shows at the top, with your settings in the corners."]
        (into [:table.settings-now
               [:thead [:tr [:th] [:th "Rules"] [:th "Now"]]]]
              [(into [:tbody]
                     (for [[label rule-path out-path d] script-settings
                           :let [base (get-in rs rule-path)
                                 v    (get-in out out-path)
                                 set? (some? v)]]
                       [:tr {:class (when set? "changed")}
                        [:td label]
                        [:td (fmt base d)]
                        [:td (if set? (fmt v d) "same")]]))])
        (if-let [table (:table out)]
          [:<>
           [:h3 "Transmutation table now"]
           [readonly-matrix colors table
            (or (:table (rules/transmutation rs)) (vec (repeat k (vec (repeat k 0)))))]]
          (when (empty? out)
            [:p.hint "This script only changes the matrix."]))])]))

(defn script-help []
  [:section
   [:h2 "What the function gets"]
   [:details
    [:summary "Inputs, outputs and helpers"]
    [:pre.help
     "Gets a map:
  :t       seconds since the script started
  :dt      seconds since its last call
  :k       number of colours
  :base    the matrix (rows of numbers)
  :table   transmutation table, or nil
  :counts  particles per colour
  :shares  the same as fractions
  :total   all particles
  :state   what it returned as :state last time

Returns a map, every key optional:
  :matrix      k×k, -1 to 1
  :table       k×k, 0 to 1
  :rate :spontaneous
  :physics     {:force :friction :reach :inner}
  :state       anything, handed back next call

Per colour, each function also gets:
  :me      its colour's index
  :row     its row of the matrix
  :count :share   its own
  :evolved its colour's average genome
           (with evolution on, else nil)
and returns a row of k numbers, nil for
the matrix row, or {:row r :state s}.

Helpers: sin cos tan abs sqrt exp log pow
  floor ceil round pi tau
  (clamp x lo hi) (lerp a b f) (wave t period)
  (mat k (fn [i j] ...)) (mmap f m)
  (blend m1 m2 f) (shift m n)"]]])

(defn script-tab []
  [:<>
   [script-editor]
   [script-now]
   [script-help]])

;; ---------------------------------------------------------------------------
;; Rules (EDN) tab

(defn edn-editor
  "The rule map as EDN. It follows the running rules as they change (the
  sliders, the brush's colour count, loading a preset) until Edit freezes
  it for editing; Apply or Cancel goes back to following them."
  []
  (let [{:keys [editor edn-view] rs :rules} @state/app
        editing? (:dirty? editor)
        ;; what a script or evolution is doing right now, if anything
        {sc :script ev :evolution} @state/stats
        changing? (boolean (or sc (:mean ev)))
        live?    (and changing? (not editing?) (not= edn-view :rules))
        live-rs  (when live?
                   (script/in-effect rs {:out     (:out sc)
                                         :matrix  (:matrix sc)
                                         :evolved (:mean ev)}))
        text     (cond editing? (:text editor)
                       live?    (rules/format-edn live-rs)
                       :else    (rules/format-edn rs))
        result   (if editing? (rules/parse text) (rules/validate rs))
        errors   (:errors result)
        warnings (:warnings result)]
    [:section.wide
     [:h2 "Rules as EDN"]
     (when (and changing? (not editing?))
       [:<>
        [:div.toolbar.edn-view
         [:span.segmented
          [:button {:class    (when live? "active")
                    :on-click #(state/set-edn-view! :live)}
           "Live values"]
          [:button {:class    (when-not live? "active")
                    :on-click #(state/set-edn-view! :rules)}
           "Your settings"]]]
        [:p.hint
         (if live?
           (str "What's running right now, with the "
                (cond (and sc (:mean ev)) "script's and evolution's"
                      sc                  "script's"
                      :else               "evolution's")
                " changes, updated as they happen.")
           (str "The rules as you set them, before the "
                (cond (and sc (:mean ev)) "script and evolution change"
                      sc                  "script changes"
                      :else               "evolution changes")
                " them. Edit, links and saving use these."))]])
     [code-editor {:class      (when-not editing? "live")
                   :value      text
                   :read-only? (not editing?)
                   :rows       15
                   :on-change  #(when editing? (state/edit-text! %))
                   :on-submit  (fn [text]
                                 (when editing?
                                   (state/edit-text! text)
                                   (state/apply-text!)))}]
     [:div.edn-actions
      (if editing?
        [:<>
         [:button.primary {:disabled (seq errors) :on-click state/apply-text!} "Apply"]
         [:button {:on-click state/revert-text!} "Cancel"]]
        [:button.primary {:on-click #(state/edit-text! (rules/format-edn rs))
                          :title    "Stop following the running rules and edit the rule map"}
         "Edit"])
      [:span.edn-status
       (cond
         live?          "Edit opens your settings for editing."
         (not editing?) "Follows your settings as they change."
         (seq errors)   (str (count errors) (if (= 1 (count errors)) " problem" " problems")
                             " to fix before applying.")
         :else          "Editing, paused. Apply (⌘/Ctrl+Enter) or Cancel.")]]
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
  (let [{:keys [running? speed]} @state/app]
    [:div.controls
     [:div.toolbar
      [:button.primary {:on-click state/toggle-running!}
       (if running? "Pause" "Play")]
      [:button {:on-click #(state/new-rules!)} "New rules"]
      [:button {:on-click state/respawn!} "Respawn"]]
     [:div.speed
      [slider {:label     "Speed"
               :value     (or speed 1.0)
               :min       0
               :max       state/max-speed
               :step      0.05
               :fmt       #(if (zero? %) "stopped" (str (.toFixed % 2) "×"))
               :on-change state/set-speed!}]
      [:button.link {:on-click #(state/set-speed! 1.0)
                     :disabled (== 1.0 (or speed 1.0))
                     :title    "Back to normal speed"}
       "1×"]]]))

(defn tabs []
  (let [tab (:tab @state/app)]
    (into [:div.tabs]
          ;; phones show the short labels, so the tabs fit on one line
          (for [[id label short] [[:controls "World" "World"]
                                  [:evolution "Evolution" "Evolve"]
                                  [:transmutation "Transmutation" "Transmute"]
                                  [:script "Script" "Script"]
                                  [:edn "Rules (EDN)" "EDN"]]]
            [:button {:class    (when (= id tab) "active")
                      :title    label
                      :on-click #(state/set-tab! id)}
             [:span.long label] [:span.short short]]))))

(defn fps []
  [:span.fps (:fps @state/stats) " fps"])

;; The panel is a grid. Its sections sit side by side when there's room
;; beside the canvas (most laptop and desktop windows), so the controls are
;; visible without scrolling; on narrow windows they stack. It can be hidden
;; (button or H) so the canvas fills the window.
(defn panel [width]
  [:aside.panel (when width {:style {:flex-basis (str width "px")}})
   [:header
    [:div.panel-title
     [:h1 "async-life " [fps]]
     [:button.hide-panel {:title      "Hide controls (H)"
                          :aria-label "Hide controls"
                          :on-click   state/toggle-panel!}
      "Hide"]]
    (let [rs (state/current-rules)]
      [:p.subtitle (:name rs)
       (when (rules/evolution rs)
         [:span.evolving " · evolving, generation "
          (get-in @state/stats [:evolution :generation] 0)])])
    [toolbar]
    [pinned]]
   ;; outside the header so it can stick to the top while the panel scrolls
   [tabs]
   ;; on desktop this wrapper is invisible to the layout; on phones it's
   ;; the part that scrolls, under the tabs, when a tab doesn't fit
   [:div.tab-body
    (let [tab (:tab @state/app)]
     ;; keyed by tab, so a tab that failed gets a fresh try when you come back
      ^{:key tab}
      [error-boundary
       [:p.hint.error "This tab hit an error (details in the browser console). "
        "The simulation keeps running; try another tab and come back."]
       (case tab
         :edn           [edn-tab]
         :evolution     [evolution-tab]
         :transmutation [transmutation-tab]
         :script        [script-tab]
         [world-tab])])]])

(defn show-panel-button []
  [:button.show-panel {:title      "Show controls (H)"
                       :aria-label "Show controls"
                       :on-click   state/toggle-panel!}
   "Controls"])

(defn panel-resizer
  "The strip on the panel's left edge: drag it to change the panel's width,
  double-click it to go back to the default. The width is kept for next
  time."
  []
  (let [!drag (r/atom false)
        width (fn [e] (- js/window.innerWidth (.-clientX e)))]
    (fn []
      [:div.panel-resizer
       {:class            (when @!drag "dragging")
        :role             "separator"
        :aria-orientation "vertical"
        :title            "Drag to resize the panel, double-click to reset"
        :on-pointer-down  (fn [e]
                            (.preventDefault e)
                            (.setPointerCapture (.-currentTarget e) (.-pointerId e))
                            (reset! !drag true))
        :on-pointer-move  (fn [e] (when @!drag (state/set-panel-width! (width e) false)))
        :on-pointer-up    (fn [e]
                            (when @!drag
                              (reset! !drag false)
                              (state/set-panel-width! (width e) true)))
        :on-pointer-cancel #(reset! !drag false)
        :on-double-click  #(state/set-panel-width! nil true)}])))

(defn app []
  (let [{open? :panel-open? tool :tool w :panel-width} @state/app]
    [:main.layout {:class (when-not open? "panel-hidden")}
     [:div.stage-wrap {:class (str "tool-" (name (or tool :pan)))}
      [stage]
      [view-badge]
      [tools]
      [population-chart]
      [matrix-widget]
      [control/caption-view]
      (when-not open? [show-panel-button])]
     (when open? [panel-resizer])
     (when open? [panel w])]))
