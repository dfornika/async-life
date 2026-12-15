(ns dfornika.async-life.brush
  "Reaching into the world with the pointer: grab the particles under a
  circle and drag them, or spray new ones. Positions here are in world
  units; the brush circle is an ellipse in world units because the world
  can be stretched a little differently from the canvas. Pure, apart from
  writing positions into the world's arrays, so it's tested under node."
  (:require [dfornika.async-life.sim :as sim]))

(def max-particles
  "Spraying stops here, so the frame rate stays usable."
  6000)

(defn pick
  "Indices of the particles within the ellipse of radii (rx, ry) around
  (x, y), across the wrap-around edges."
  [world x y rx ry]
  (let [{:keys [n xs ys]} world
        w   (sim/width world)
        h   (sim/height world)
        out #js []]
    (dotimes [i n]
      (let [dx (/ (sim/wrap-delta (- (aget xs i) x) w) rx)
            dy (/ (sim/wrap-delta (- (aget ys i) y) h) ry)]
        (when (<= (+ (* dx dx) (* dy dy)) 1.0)
          (.push out i))))
    (js/Int32Array.from out)))

(defn grab
  "Hold particles `ids`, keeping where each sits relative to the pointer at
  (x, y)."
  [world ids x y]
  (let [{:keys [xs ys]} world
        w   (sim/width world)
        h   (sim/height world)
        m   (.-length ids)
        dxs (js/Float64Array. m)
        dys (js/Float64Array. m)]
    (dotimes [j m]
      (let [i (aget ids j)]
        (aset dxs j (sim/wrap-delta (- (aget xs i) x) w))
        (aset dys j (sim/wrap-delta (- (aget ys i) y) h))))
    {:ids ids :dxs dxs :dys dys}))

(defn hold!
  "Put held particles back around the pointer at (x, y), moving at the
  pointer's velocity (vx, vy), so letting go mid-drag throws them."
  [world {:keys [ids dxs dys]} x y vx vy]
  (let [{:keys [n xs ys vxs vys]} world
        w (sim/width world)
        h (sim/height world)]
    (dotimes [j (.-length ids)]
      (let [i (aget ids j)]
        (when (< i n)
          (aset xs i (sim/wrap-pos (+ x (aget dxs j)) w))
          (aset ys i (sim/wrap-pos (+ y (aget dys j)) h))
          (aset vxs i vx)
          (aset vys i vy))))
    world))

(defn spray-points
  "`m` random points spread evenly over the ellipse of radii (rx, ry)
  around (x, y), or fewer if that would pass `max-particles`."
  [world m x y rx ry]
  (let [m (max 0 (min m (- max-particles (:n world))))]
    (vec (repeatedly m (fn []
                         (let [r (js/Math.sqrt (rand))
                               a (* 2 js/Math.PI (rand))]
                           [(+ x (* rx r (js/Math.cos a)))
                            (+ y (* ry r (js/Math.sin a)))]))))))

(defn spray
  "The world with up to `m` new particles of `type` around (x, y)."
  [world type m x y rx ry]
  (let [points (spray-points world m x y rx ry)]
    (if (seq points)
      (sim/add-particles world type points)
      world)))
