(ns dfornika.async-life
  (:require [reagent.dom.client :as rdomc]
            [dfornika.async-life.audio :as audio]
            [dfornika.async-life.brush :as brush]
            [dfornika.async-life.control :as control]
            [dfornika.async-life.history :as history]
            [dfornika.async-life.palette :as palette]
            [dfornika.async-life.render :as render]
            [dfornika.async-life.rules :as rules]
            [dfornika.async-life.script-runtime :as script-rt]
            [dfornika.async-life.sim :as sim]
            [dfornika.async-life.state :as state]
            [dfornika.async-life.ui :as ui]))

(defonce root (delay (rdomc/create-root (js/document.getElementById "app"))))

(defonce !frame (atom 0))

;; fractional steps owed when running faster than one step per frame
(defonce !step-debt (atom 0.0))

;; simulated seconds since the population chart's last sample
(defonce !since-sample (atom 0.0))

(defn- sample-population!
  "Every `history/sample-every` simulated seconds, add the colour counts to
  the chart's history."
  [world sim-dt]
  (when (>= (swap! !since-sample + sim-dt) history/sample-every)
    (reset! !since-sample 0.0)
    (swap! state/!history history/add-sample (sim/type-counts world))))

(defn- advance!
  "Step the world for one frame at `speed`. Up to 1, one step with the time
  step scaled down, so slow motion stays smooth. Above 1, whole extra
  steps at the normal time step. Returns the simulated seconds that passed."
  [world params speed]
  (cond
    (<= speed 0.0) 0.0
    (<= speed 1.0) (do (sim/step! world (update params :dt * speed))
                       (* speed (:dt params)))
    :else (let [owed  (+ @!step-debt speed)
                steps (js/Math.floor owed)]
            (reset! !step-debt (- owed steps))
            (dotimes [_ steps] (sim/step! world params))
            (* steps (:dt params)))))

(defn tick!
  "One animation frame: step the physics, then draw. Both read the
  current rule map, so edits take effect on the next frame."
  [^js ticker]
  (let [{:keys [running? speed cycle] rs :rules} @state/app
        world                          @state/!world
        ;; colour cycling turns with the clock, paused or not
        rate   (palette/cycle-rate cycle)
        phase  (if (pos? rate)
                 (swap! state/!hue-phase
                        #(mod (+ % (* rate (/ (.-deltaMS ticker) 1000)))
                              (max 1 (count (:colors rs)))))
                 @state/!hue-phase)
        shown  (palette/shown-colors (:colors rs) phase)]
    (palette/set-css-colors! shown)
    (when world
      ;; keep the world the same shape as the canvas
      (when-let [a (render/aspect)]
        (sim/reshape! world a))
      ;; a script (if any) adjusts the rules and the matrix as time passes
      (script-rt/sync! world rs)
      (when running?
        (let [sim-dt (advance! world (rules/sim-params (script-rt/effective-rules rs))
                               (or speed 1.0))]
          (when (pos? sim-dt)
            (sample-population! world sim-dt)
            (script-rt/run-due! world rs sim-dt))))
      ;; particles held by the grab tool follow the pointer, even when
      ;; paused, and stop when the pointer has stopped
      (when-let [{:keys [held x y vx vy t]} @state/!grab]
        (let [still? (> (- (js/performance.now) t) 80)]
          (brush/hold! world held x y (if still? 0.0 vx) (if still? 0.0 vy))))
      (render/draw! world (assoc rs :colors shown) @state/!view (:ids (:held @state/!grab))))
    ;; the sound follows the world a few times a second
    (when (zero? (mod @!frame 6))
      (audio/update! world (and running? (pos? (or speed 1.0)))
                     (get-in @state/app [:sound :groove])
                     ;; a colour keeps its tone as the colours cycle
                     #(palette/shown-index % phase (count (:colors rs)))))
    (when (zero? (mod (swap! !frame inc) 30))
      (swap! state/stats assoc
             :fps (js/Math.round (.-FPS ticker))
             ;; what evolution has done so far, for the Evolution tab
             :evolution (when (and world (rules/evolution rs))
                          {:generation (sim/generation world)
                           :mean       (sim/mean-genomes world)})
             ;; particles per colour, which transmutation changes
             :counts (when world (sim/type-counts world))
             ;; the matrix a script is using right now, for the Script tab
             :script (when (and world (script-rt/running?))
                       {:matrix (sim/matrix-of world)
                        :out    (script-rt/output)
                        :t      (script-rt/clock)})))))

(defn mount! []
  (rdomc/render @root [ui/app]))

(defn init []
  (state/init!)
  ;; window.asyncLife, for programs driving the page
  (control/install!)
  ;; Pass a fn that looks tick! up each frame, so hot reload picks up edits.
  (render/create! (fn [ticker] (tick! ticker)))
  (mount!))

(defn ^:dev/after-load reload! []
  (state/init!)
  (mount!))
