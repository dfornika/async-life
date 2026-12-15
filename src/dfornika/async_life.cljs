(ns dfornika.async-life
  (:require [reagent.dom.client :as rdomc]
            [dfornika.async-life.render :as render]
            [dfornika.async-life.rules :as rules]
            [dfornika.async-life.sim :as sim]
            [dfornika.async-life.state :as state]
            [dfornika.async-life.ui :as ui]))

(defonce root (delay (rdomc/create-root (js/document.getElementById "app"))))

(defonce !frame (atom 0))

;; fractional steps owed when running faster than one step per frame
(defonce !step-debt (atom 0.0))

(defn- advance!
  "Step the world for one frame at `speed`. Up to 1, one step with the time
  step scaled down, so slow motion stays smooth. Above 1, whole extra
  steps at the normal time step."
  [world params speed]
  (cond
    (<= speed 0.0) nil
    (<= speed 1.0) (sim/step! world (update params :dt * speed))
    :else (let [owed  (+ @!step-debt speed)
                steps (js/Math.floor owed)]
            (reset! !step-debt (- owed steps))
            (dotimes [_ steps] (sim/step! world params)))))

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
      (render/draw! world rs @state/!view))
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
