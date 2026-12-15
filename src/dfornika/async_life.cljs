(ns dfornika.async-life
  (:require [reagent.dom.client :as rdomc]
            [dfornika.async-life.render :as render]
            [dfornika.async-life.sim :as sim]
            [dfornika.async-life.state :as state]
            [dfornika.async-life.ui :as ui]))

(defonce root (delay (rdomc/create-root (js/document.getElementById "app"))))

(defonce !frame (atom 0))

(defn tick!
  "One animation frame: step the physics, then draw."
  [^js ticker]
  (let [settings @state/settings
        world    @state/!world]
    (when world
      (when (:running? settings)
        (sim/step! world settings))
      (render/draw! world settings))
    (when (zero? (mod (swap! !frame inc) 30))
      (swap! state/stats assoc :fps (js/Math.round (.-FPS ticker))))))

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
