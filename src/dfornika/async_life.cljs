(ns dfornika.async-life
  (:require [reagent.dom.client :as rdomc]
            [dfornika.async-life.brush :as brush]
            [dfornika.async-life.history :as history]
            [dfornika.async-life.render :as render]
            [dfornika.async-life.rules :as rules]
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
  steps at the normal time step."
  [world params speed]
  (cond
    (<= speed 0.0) nil
    (<= speed 1.0) (do (sim/step! world (update params :dt * speed))
                       (sample-population! world (* speed (:dt params))))
    :else (let [owed  (+ @!step-debt speed)
                steps (js/Math.floor owed)]
            (reset! !step-debt (- owed steps))
            (dotimes [_ steps] (sim/step! world params))
            (sample-population! world (* steps (:dt params))))))

(defn tick!
  "One animation frame: step the physics, then draw. Both read the
  current rule map, so edits take effect on the next frame."
  [^js ticker]
  (let [{:keys [running? speed] rs :rules} @state/app
        world                          @state/!world]
    (when world
      ;; keep the world the same shape as the canvas
      (when-let [a (render/aspect)]
        (sim/reshape! world a))
      (when running?
        (advance! world (rules/sim-params rs) (or speed 1.0)))
      ;; particles held by the grab tool follow the pointer, even when
      ;; paused, and stop when the pointer has stopped
      (when-let [{:keys [held x y vx vy t]} @state/!grab]
        (let [still? (> (- (js/performance.now) t) 80)]
          (brush/hold! world held x y (if still? 0.0 vx) (if still? 0.0 vy))))
      (render/draw! world rs @state/!view (:ids (:held @state/!grab))))
    (when (zero? (mod (swap! !frame inc) 30))
      (swap! state/stats assoc
             :fps (js/Math.round (.-FPS ticker))
             ;; what evolution has done so far, for the Evolution tab
             :evolution (when (and world (rules/evolution rs))
                          {:generation (sim/generation world)
                           :mean       (sim/mean-genomes world)})
             ;; particles per colour, which transmutation changes
             :counts (when world (sim/type-counts world))))))

(defn mount! []
  (rdomc/render @root [ui/app]))

(defn init []
  (state/init!)
  ;; Pass a fn that looks tick! up each frame, so hot reload picks up edits.
  (render/create! (fn [ticker] (tick! ticker)))
  (mount!))

(defn ^:dev/after-load reload! []
  (state/init!)
  (mount!))
