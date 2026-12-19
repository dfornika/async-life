(ns dfornika.async-life.state
  "App state. Everything the simulation does is driven by one rule map
  (see `dfornika.async-life.rules`) at [:rules]. The rest is UI state.
  The simulation world itself (typed arrays, mutated in place) lives in a
  plain atom."
  (:require [reagent.core :as r]
            [dfornika.async-life.audio :as audio]
            [dfornika.async-life.persist :as persist]
            [dfornika.async-life.rules :as rules]
            [dfornika.async-life.script :as script]
            [dfornika.async-life.sim :as sim]
            [dfornika.async-life.view :as view]))

(defonce app
  (r/atom {:running?  true
           ;; simulation speed: 1 is normal, below 1 is slow motion (smaller
           ;; time steps), above 1 runs extra steps per frame, 0 holds still
           :speed     1.0
           ;; false hides the control panel so the canvas fills the window
           :panel-open? true
           ;; the matrix and physics above the tabs, open or folded
           :pinned-open? true
           ;; ids of the groups folded away in the panel (kept in localStorage)
           :folded    #{}
           ;; colour cycling: :off, :slow, :medium or :fast (see
           ;; palette/cycle-speeds); kept in localStorage
           :cycle     :off
           ;; phones: the matrix floats over the canvas, closable
           :matrix-widget? true
           ;; the population chart over the canvas (C toggles it)
           :chart?    true
           ;; what dragging on the canvas does: :pan the view, :grab
           ;; particles, or :add particles of the brush colour
           :tool      :pan
           ;; brush radius in screen pixels, and the colour :add sprays
           :brush     {:size 40 :color 0}
           :tab       :controls
           ;; which matrix generator "New rules" and the colour slider use
           :generator :random
           :rules     (rules/generate :random 6)
           ;; EDN editor: when dirty, holds text that hasn't been applied
           :editor    {:dirty? false :text ""}
           ;; saved rule maps, by name (kept in localStorage)
           :saved     {}
           ;; short message shown under the share buttons
           :notice    nil
           ;; sound is off until turned on (M toggles it); kept in
           ;; localStorage
           :sound     {:on? false :volume 0.4 :groove 0.5}}))

(defonce !world (atom nil))

;; How far the colours have cycled, in colours (see palette/shown-colors).
;; Advanced by the render loop; not reactive, the panel reads the colours
;; through CSS variables.
(defonce !hue-phase (atom 0.0))

;; particles per colour over time, for the chart (see history.cljs)
(defonce !history (r/atom []))

;; particles held by the grab tool, and where the pointer is:
;; {:held (brush/grab ...) :x :y :vx :vy :t}, in world units. Not reactive:
;; it changes on every pointer move and only the frame loop reads it.
(defonce !grab (atom nil))

(defonce stats (r/atom {:fps 0}))

;; zoom and pan; kept apart from `app` because it changes on every mouse move
(defonce !view (r/atom view/default-view))

(defn reset-view! []
  (reset! !view view/default-view))

(defn current-rules [] (:rules @app))

(defn respawn!
  "Throw a fresh set of particles into the world."
  []
  (let [rs     (current-rules)
        ;; keep the current shape so the new world fits the canvas at once
        aspect (if-let [w @!world] (/ (sim/width w) (sim/height w)) 1.0)]
    (reset! !history [])
    (reset! !grab nil)
    (reset! !world (-> (sim/make-world (get-in rs [:world :particles])
                                       (rules/color-count rs)
                                       aspect)
                       (sim/set-matrix! (:matrix rs))))))

;; ---------------------------------------------------------------------------
;; Changing the rules

(defn set-rule!
  "Set one value in the rule map, e.g. (set-rule! [:physics :reach] 0.12)."
  [path v]
  (swap! app assoc-in (into [:rules] path) v))

(defn set-rules!
  "Replace the whole rule map. It should already be validated."
  [rs]
  (swap! app assoc :rules rs))

(defn new-rules!
  "New colours and matrix from `generator` (default: the last one used),
  keeping physics, world and look."
  ([] (new-rules! (:generator @app)))
  ([generator]
   (swap! app (fn [s]
                (assoc s
                       :generator generator
                       :rules (rules/generate generator
                                              (rules/color-count (:rules s))
                                              (:rules s)))))))

(defn set-checker!
  "Make the matrix a checkerboard at `level` (-1..1, 0 neutral)."
  [level]
  (swap! app update :rules
         (fn [rs] (assoc rs :matrix (rules/generate-checker (rules/color-count rs) level)))))

(defn set-colors!
  "Change the number of particle types. Needs a new matrix of the right size."
  [k]
  (swap! app (fn [s] (update s :rules rules/with-color-count (:generator s) k))))

(defn nudge-cell!
  "Add `delta` to how strongly type i reacts to type j."
  [i j delta]
  (swap! app update-in [:rules :matrix i j]
         (fn [v] (-> (rules/round-to (+ v delta) 0.1) (max -1.0) (min 1.0)))))

(defn zero-cell! [i j]
  (swap! app assoc-in [:rules :matrix i j] 0.0))

(defn set-evolution!
  "Turn the evolution layer on (default settings) or off."
  [on?]
  (swap! app update :rules rules/with-evolution on?))

(defn set-script!
  "Turn the script layer on or off."
  [on?]
  (swap! app update :rules rules/with-script on?))

(defn set-script-code! [code]
  (swap! app assoc-in [:rules :layers :script :code] code))

(defn set-script-mode!
  "Switch between one function for the whole matrix (:whole) and one per
  colour (:per-color)."
  [mode]
  (swap! app update :rules rules/with-script-mode mode))

(defn set-color-code!
  "Set colour i's function in per-colour mode (nil: use its matrix row)."
  [i code]
  (swap! app assoc-in [:rules :layers :script :per-color i] code))

(defn cast-personalities!
  "Give every colour a different example personality."
  []
  (swap! app (fn [s]
               (assoc-in s [:rules :layers :script :per-color]
                         (script/default-cast (rules/color-count (:rules s)))))))

(defn set-transmutation!
  "Turn the transmutation layer on (default settings, cycle table) or off."
  [on?]
  (swap! app update :rules rules/with-transmutation on?))

(defn fill-table!
  "Replace the transmutation table with one of `rules/table-patterns`."
  [pattern]
  (swap! app (fn [s]
               (assoc-in s [:rules :layers :transmutation :table]
                         (rules/transmutation-table pattern (rules/color-count (:rules s)))))))

(defn nudge-table-cell!
  "Add `delta` to how fast type i turns into type j, within 0..1."
  [i j delta]
  (when (not= i j)
    (swap! app update-in [:rules :layers :transmutation :table i j]
           (fn [v] (-> (rules/round-to (+ v delta) 0.05) (max 0.0) (min 1.0))))))

(defn zero-table-cell! [i j]
  (swap! app assoc-in [:rules :layers :transmutation :table i j] 0.0))

(defn keep-evolved!
  "Make the population's average genomes the new matrix. Every particle
  then starts again from that, so evolution carries on from there."
  []
  (when-let [mean (:mean (:evolution @stats))]
    (swap! app assoc-in [:rules :matrix]
           (mapv (fn [row] (mapv #(rules/round-to % 0.01) row)) mean))
    (swap! stats dissoc :evolution)))

;; ---------------------------------------------------------------------------
;; UI state

(def max-speed 4.0)

(defn set-speed! [v]
  (swap! app assoc :speed (-> v (max 0.0) (min max-speed))))

(defn toggle-running! []
  (swap! app update :running? not))

(defn set-tool! [tool]
  (reset! !grab nil)
  (swap! app assoc :tool tool))

(defn set-brush-size! [px]
  (swap! app assoc-in [:brush :size] px))

(defn set-brush-color! [i]
  (swap! app assoc-in [:brush :color] i))

(defn toggle-chart! []
  (swap! app update :chart? not))

(defn toggle-panel! []
  (swap! app update :panel-open? not)
  (persist/write-panel-open! (:panel-open? @app)))

(def min-panel-width 300)

(defn clamp-panel-width
  "A panel width that leaves the canvas at least 200px of a window
  `window-width` wide, and isn't narrower than `min-panel-width`."
  [w window-width]
  (max min-panel-width (min w (- window-width 200))))

(defn set-panel-width!
  "Set the panel's width in pixels, or nil for the default. `save?` keeps
  it for next time (at the end of a drag, not on every move)."
  [w save?]
  (let [w (when w (clamp-panel-width w js/window.innerWidth))]
    (swap! app assoc :panel-width w)
    (when save? (persist/write-panel-width! w))))

(defn toggle-matrix-widget! []
  (swap! app update :matrix-widget? not)
  (persist/write-matrix-widget! (:matrix-widget? @app)))

(defn set-cycle!
  "Set the colour-cycling speed. Off puts every colour back."
  [id]
  (swap! app assoc :cycle id)
  (when (= id :off) (reset! !hue-phase 0.0))
  (persist/write-cycle! id))

(defn toggle-group!
  "Fold or unfold the panel group `id`; remembered for next time."
  [id]
  (swap! app update :folded (fn [s] (let [s (or s #{})] (if (s id) (disj s id) (conj s id)))))
  (persist/write-folded! (:folded @app)))

(defn toggle-pinned! []
  (swap! app update :pinned-open? not)
  (persist/write-pinned-open! (:pinned-open? @app)))

(defn set-sound!
  "Turn sound on or off. Call from a click or key press, since browsers
  only start audio then."
  [on?]
  (swap! app assoc-in [:sound :on?] (boolean on?))
  (let [{:keys [volume] :as sound} (:sound @app)]
    (if on? (audio/start! volume) (audio/stop!))
    (persist/write-sound! sound)))

(defn toggle-sound! []
  (set-sound! (not (get-in @app [:sound :on?]))))

(defn set-volume! [v]
  (swap! app assoc-in [:sound :volume] v)
  (audio/set-volume! v)
  (persist/write-sound! (:sound @app)))

(defn set-groove!
  "How loose the pings' rhythm is, 0 (straight) .. 1."
  [g]
  (swap! app assoc-in [:sound :groove] g)
  (persist/write-sound! (:sound @app)))

(defn- start-sound-on-gesture!
  "Sound left on from last time can only start after a click or key press
  on the page; this is called on each one and starts it then. Not for
  M, which toggles the sound itself."
  [^js e]
  (let [{:keys [on? volume]} (:sound @app)]
    (when (and on? (= :waiting @audio/!status)
               (not= "m" (some-> (.-key e) .toLowerCase)))
      (audio/start! volume))))

(defn set-edn-view!
  "Show the rules as :live (what's in effect, script and evolution
  included) or :rules (the rule map itself) on the Rules (EDN) tab."
  [view]
  (swap! app assoc :edn-view view))

(defn set-tab! [tab]
  (swap! app assoc :tab tab))

(defn notify!
  "Show a short message for a few seconds."
  [msg]
  (swap! app assoc :notice msg)
  (js/setTimeout #(swap! app (fn [s] (if (= msg (:notice s)) (assoc s :notice nil) s)))
                 4000))

;; ---------------------------------------------------------------------------
;; EDN editor

(defn edit-text! [text]
  (swap! app assoc :editor {:dirty? true :text text}))

(defn revert-text! []
  (swap! app assoc :editor {:dirty? false :text ""}))

(defn apply-text!
  "Apply the editor's text if it reads and validates. Returns the parse
  result either way."
  []
  (let [result (rules/parse (get-in @app [:editor :text]))]
    (when (empty? (:errors result))
      (swap! app assoc
             :rules (:rules result)
             :editor {:dirty? false :text ""}))
    result))

;; ---------------------------------------------------------------------------
;; Saving and sharing

(defn save-current!
  "Save the current rules under `name`, and rename them to match."
  [name]
  (let [rs (assoc (current-rules) :name name)]
    (swap! app (fn [s] (-> s
                           (assoc :rules rs)
                           (assoc-in [:saved name] rs))))
    (persist/write-saved! (:saved @app))
    (notify! (str "Saved \"" name "\""))))

(defn load-saved! [name]
  (when-let [rs (get-in @app [:saved name])]
    (set-rules! rs)
    (revert-text!)))

(defn delete-saved! [name]
  (swap! app update :saved dissoc name)
  (persist/write-saved! (:saved @app)))

(defn share! []
  (let [url (persist/share-url (current-rules))]
    (persist/show-url! url)
    (-> (persist/copy-text! url)
        (.then #(notify! "Link copied. Anyone who opens it gets these rules."))
        (.catch #(notify! "Couldn't copy, but the link is now in the address bar.")))))

(defn load-from-url!
  "If the page address carries rules, use them. If they don't validate,
  put them in the editor so the problems are visible."
  []
  (when-let [text (persist/url-rules-text)]
    (let [{:keys [errors] :as result} (rules/parse text)]
      (if (empty? errors)
        (do (set-rules! (:rules result))
            (revert-text!))
        (do (swap! app assoc
                   :tab :edn
                   :editor {:dirty? true :text text})
            (notify! "The rules in this link have problems; see the editor."))))))

;; ---------------------------------------------------------------------------
;; Keeping the world in step with the rules

(defn- on-change [_ _ old new]
  (let [ro (:rules old)
        rn (:rules new)]
    (cond
      (or (not= (get-in ro [:world :particles]) (get-in rn [:world :particles]))
          (not= (rules/color-count ro) (rules/color-count rn)))
      (respawn!)

      ;; a new matrix, or evolution switched on or off, starts every
      ;; genome again from the matrix
      (or (not= (:matrix ro) (:matrix rn))
          (not= (some? (rules/evolution ro)) (some? (rules/evolution rn))))
      (some-> @!world (sim/set-matrix! (:matrix rn))))))

(defn- typing? [^js e]
  (let [^js el (.-target e)
        tag    (some-> el .-tagName .toLowerCase)]
    (or (#{"input" "textarea" "select"} tag)
        (and el (.-isContentEditable el)))))

(defn- on-key-down
  "H shows or hides the panel, C the population chart, M the sound; G picks the grab
  tool, A the add tool, Escape goes back to moving the view. Ignored while
  typing or with modifier keys."
  [^js e]
  (when-let [action (and (not (or (.-metaKey e) (.-ctrlKey e) (.-altKey e)))
                         (not (typing? e))
                         (case (some-> (.-key e) .toLowerCase)
                           "h" toggle-panel!
                           "c" toggle-chart!
                           "m" toggle-sound!
                           "g" #(set-tool! (if (= :grab (:tool @app)) :pan :grab))
                           "a" #(set-tool! (if (= :add (:tool @app)) :pan :add))
                           "escape" #(set-tool! :pan)
                           nil))]
    (.preventDefault e)
    (action)))

(defonce ^:private started? (atom false))

(defn init! []
  (add-watch app ::sync on-change)
  (when-not @started?
    (reset! started? true)
    (swap! app assoc
           :saved (persist/read-saved)
           :panel-open? (persist/read-panel-open)
           :panel-width (persist/read-panel-width)
           :sound (persist/read-sound)
           :pinned-open? (persist/read-pinned-open)
           :folded (persist/read-folded)
           :cycle (persist/read-cycle)
           :matrix-widget? (persist/read-matrix-widget))
    (load-from-url!)
    (.addEventListener js/window "hashchange" #(load-from-url!))
    ;; look the handler up each time so hot reload picks up edits
    (.addEventListener js/window "keydown" #(on-key-down %))
    ;; sound remembered as on waits for the first click or key press
    (when (get-in @app [:sound :on?])
      (reset! audio/!status :waiting))
    (doseq [ev ["pointerdown" "keydown"]]
      (.addEventListener js/window ev #(start-sound-on-gesture! %) true)))
  (when-not @!world
    (respawn!)))
