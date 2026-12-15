(ns dfornika.async-life.state
  "App state: user settings in a Reagent atom, and the simulation world
  (typed arrays, mutated in place) in a plain atom."
  (:require [reagent.core :as r]
            [dfornika.async-life.sim :as sim]))

(defonce settings
  (r/atom (merge sim/default-params
                 {:running?      true
                  :preset        :random
                  :matrix        (sim/matrix-preset :random (:k sim/default-params))
                  :trail         0.6
                  :particle-size 12})))

(defonce !world (atom nil))

(defonce stats (r/atom {:fps 0}))

(defn respawn!
  "Throw a fresh set of particles into the world."
  []
  (let [{:keys [n k matrix]} @settings]
    (reset! !world (-> (sim/make-world n k)
                       (sim/set-matrix! matrix)))))

(defn set-param! [k v]
  (swap! settings assoc k v))

(defn toggle-running! []
  (swap! settings update :running? not))

(defn new-rules!
  "New attraction matrix from `preset` (default: the current one)."
  ([] (new-rules! (:preset @settings)))
  ([preset]
   (swap! settings (fn [s]
                     (assoc s
                            :preset preset
                            :matrix (sim/matrix-preset preset (:k s)))))))

(defn set-colors!
  "Change the number of particle types. Needs a new matrix of the right size."
  [k]
  (swap! settings (fn [s]
                    (assoc s
                           :k k
                           :matrix (sim/matrix-preset (:preset s) k)))))

(defn- clamp-unit [v]
  (-> v (max -1.0) (min 1.0)))

(defn- round-to [v step]
  (* step (js/Math.round (/ v step))))

(defn nudge-cell!
  "Add `delta` to how strongly type i reacts to type j."
  [i j delta]
  (swap! settings update-in [:matrix i j]
         (fn [v] (clamp-unit (round-to (+ v delta) 0.1)))))

(defn zero-cell! [i j]
  (swap! settings assoc-in [:matrix i j] 0.0))

(defn- on-settings-change [_ _ old new]
  (cond
    (or (not= (:n old) (:n new))
        (not= (:k old) (:k new)))
    (respawn!)

    (not= (:matrix old) (:matrix new))
    (some-> @!world (sim/set-matrix! (:matrix new)))))

(defn init! []
  (add-watch settings ::sync on-settings-change)
  (when-not @!world
    (respawn!)))
