(ns dfornika.async-life.sim-test
  (:require [cljs.test :refer [deftest is testing]]
            [dfornika.async-life.palette :as palette]
            [dfornika.async-life.sim :as sim]))

(defn- close? [a b]
  (< (js/Math.abs (- a b)) 1e-9))

(deftest force-kernel-shape
  (let [beta 0.3]
    (testing "everything repels up close"
      (is (close? -1.0 (sim/force-kernel 0.0 1.0 beta)))
      (is (neg? (sim/force-kernel 0.1 1.0 beta))))
    (testing "force is zero at the inner and outer radius"
      (is (close? 0.0 (sim/force-kernel beta 0.7 beta)))
      (is (close? 0.0 (sim/force-kernel 1.0 0.7 beta)))
      (is (close? 0.0 (sim/force-kernel 1.5 0.7 beta))))
    (testing "peak attraction halfway between"
      (is (close? 0.7 (sim/force-kernel (/ (+ 1 beta) 2) 0.7 beta)))
      (is (close? -0.4 (sim/force-kernel (/ (+ 1 beta) 2) -0.4 beta))))))

(deftest torus-wrapping
  (is (close? -0.1 (sim/wrap-delta 0.9)))
  (is (close? 0.1 (sim/wrap-delta -0.9)))
  (is (close? 0.25 (sim/wrap-delta 0.25)))
  (is (close? 0.2 (sim/wrap-pos 1.2)))
  (is (close? 0.8 (sim/wrap-pos -0.2)))
  (testing "sides other than 1"
    (is (close? -0.2 (sim/wrap-delta 1.8 2.0)))
    (is (close? 0.5 (sim/wrap-delta 0.5 2.0)))
    (is (close? 0.1 (sim/wrap-pos 0.6 0.5)))
    (is (close? 0.4 (sim/wrap-pos -0.1 0.5)))
    (is (< (sim/wrap-pos 0.5 0.5) 0.5))))

(deftest world-shape
  (testing "area stays 1 and the aspect is clamped"
    (doseq [a [0.1 0.5 1.0 1.8 9.0]]
      (let [[w h] (sim/dims a)]
        (is (close? 1.0 (* w h)))
        (is (<= sim/min-aspect (/ w h) sim/max-aspect)))))
  (testing "reshape! stretches positions to the new shape"
    (let [world (sim/make-world 300 3)
          x0    (aget (:xs world) 0)
          y0    (aget (:ys world) 0)
          [w h] (sim/dims 2.0)]
      (sim/reshape! world 2.0)
      (is (close? w (sim/width world)))
      (is (close? h (sim/height world)))
      (is (close? (* w x0) (aget (:xs world) 0)))
      (is (close? (* h y0) (aget (:ys world) 0)))
      (is (every? #(and (<= 0.0 %) (< % w)) (array-seq (:xs world))))
      (is (every? #(and (<= 0.0 %) (< % h)) (array-seq (:ys world)))))))

(deftest presets-are-k-by-k-and-in-range
  (doseq [[preset _] sim/presets
          k [2 5 8]]
    (let [m (sim/matrix-preset preset k)]
      (is (= k (count m)))
      (is (every? #(= k (count %)) m))
      (is (every? #(<= -1.0 % 1.0) (flatten m)) (str preset)))))

(deftest symmetric-preset-is-symmetric
  (let [m (sim/matrix-preset :symmetric 6)]
    (is (= m (apply mapv vector m)))))

(defn- forces [world]
  [(vec (array-seq (:fxs world))) (vec (array-seq (:fys world)))])

(deftest grid-matches-brute-force
  (doseq [aspect [1.0 1.8 0.5]
          r-max  [0.1 0.15 0.22]]
    (let [params (assoc sim/default-params :r-max r-max)
          world  (-> (sim/make-world 600 5 aspect)
                     (sim/set-matrix! (sim/matrix-preset :random 5)))
          label  (str "aspect " aspect ", r-max " r-max)
          [bx by] (forces (sim/compute-forces-brute! world params))
          [gx gy] (forces (sim/compute-forces-grid! world params))]
      (is (some #(not (zero? %)) bx) "particles actually interact")
      (is (every? true? (map close? bx gx)) (str "x forces, " label))
      (is (every? true? (map close? by gy)) (str "y forces, " label)))))

(deftest stepping-keeps-particles-on-the-torus
  (doseq [aspect [1.0 1.6]]
    (let [params (assoc sim/default-params :force-factor 30.0)
          world  (-> (sim/make-world 500 4 aspect)
                     (sim/set-matrix! (sim/matrix-preset :random 4)))
          w      (sim/width world)
          h      (sim/height world)]
      (dotimes [_ 50] (sim/step! world params))
      (is (every? #(and (<= 0.0 %) (< % w)) (array-seq (:xs world))))
      (is (every? #(and (<= 0.0 %) (< % h)) (array-seq (:ys world))))
      (is (every? js/isFinite (array-seq (:vxs world)))))))

(deftest palette-colours
  (is (= 0xff0000 (palette/hsl->int 0 1 0.5)))
  (is (= 0x00ff00 (palette/hsl->int 120 1 0.5)))
  (is (= 0x0000ff (palette/hsl->int 240 1 0.5)))
  (is (= 8 (count (distinct (map #(palette/color-int % 8) (range 8)))))))
