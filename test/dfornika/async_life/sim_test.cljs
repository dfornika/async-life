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
  (is (close? 0.8 (sim/wrap-pos -0.2))))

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
  (doseq [r-max [0.1 0.15 0.3]]
    (let [params (assoc sim/default-params :r-max r-max)
          world  (-> (sim/make-world 600 5)
                     (sim/set-matrix! (sim/matrix-preset :random 5)))
          [bx by] (forces (sim/compute-forces-brute! world params))
          [gx gy] (forces (sim/compute-forces-grid! world params))]
      (is (some #(not (zero? %)) bx) "particles actually interact")
      (is (every? true? (map close? bx gx)) (str "x forces, r-max " r-max))
      (is (every? true? (map close? by gy)) (str "y forces, r-max " r-max)))))

(deftest stepping-keeps-particles-on-the-torus
  (let [params (assoc sim/default-params :force-factor 30.0)
        world  (-> (sim/make-world 500 4)
                   (sim/set-matrix! (sim/matrix-preset :random 4)))]
    (dotimes [_ 50] (sim/step! world params))
    (is (every? #(and (<= 0.0 %) (< % 1.0)) (array-seq (:xs world))))
    (is (every? #(and (<= 0.0 %) (< % 1.0)) (array-seq (:ys world))))
    (is (every? js/isFinite (array-seq (:vxs world))))))

(deftest palette-colours
  (is (= 0xff0000 (palette/hsl->int 0 1 0.5)))
  (is (= 0x00ff00 (palette/hsl->int 120 1 0.5)))
  (is (= 0x0000ff (palette/hsl->int 240 1 0.5)))
  (is (= 8 (count (distinct (map #(palette/color-int % 8) (range 8)))))))
