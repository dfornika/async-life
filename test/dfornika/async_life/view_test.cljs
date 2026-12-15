(ns dfornika.async-life.view-test
  (:require [cljs.test :refer [deftest is testing]]
            [dfornika.async-life.view :as view]))

(defn- near? [a b]
  (< (js/Math.abs (view/offset1 (- a b))) 1e-9))

(deftest default-view-shows-the-whole-world
  (let [v view/default-view]
    (is (view/default-view? v))
    (is (= [0.0 0.0] (view/to-screen v 800 600 0.0 0.0)) "the corner of the world is the corner of the canvas")
    (is (= [400.0 300.0] (view/to-screen v 800 600 0.5 0.5)))))

(deftest screen-and-world-are-inverses
  (let [v {:zoom 3.5 :cx 0.9 :cy 0.1}]
    (doseq [[px py] [[0 0] [123 456] [799 599] [400 300]]]
      (let [[fx fy] (view/to-world v 800 600 px py)
            [px' py'] (view/to-screen v 800 600 fx fy)]
        (is (< (js/Math.abs (- px px')) 1e-6))
        (is (< (js/Math.abs (- py py')) 1e-6))))))

(deftest zooming-keeps-the-cursor-point-fixed
  (doseq [v      [view/default-view {:zoom 2.0 :cx 0.95 :cy 0.02}]
          factor [1.5 0.7 4.0]
          [px py] [[100 80] [640 500] [400 300]]]
    (let [before (view/to-world v 800 600 px py)
          v'     (view/zoom-at v 800 600 px py factor)
          after  (view/to-world v' 800 600 px py)]
      (when (< 1.0 (* (:zoom v) factor) view/max-zoom)
        (is (near? (first before) (first after)) (pr-str v factor px py))
        (is (near? (second before) (second after)) (pr-str v factor px py))))))

(deftest zoom-is-clamped
  (is (= 1.0 (:zoom (view/zoom-at view/default-view 800 600 10 10 0.1))))
  (is (= view/max-zoom (:zoom (view/zoom-at view/default-view 800 600 10 10 1000.0))))
  (is (< 1.0 (view/wheel-factor -100)) "scrolling up zooms in")
  (is (> 1.0 (view/wheel-factor 100))))

(deftest panning-follows-the-drag-and-wraps
  (let [v  {:zoom 2.0 :cx 0.5 :cy 0.5}
        v' (view/pan-by v 800 600 80 -60)]
    (testing "the world point under the cursor moves with it"
      (let [[fx fy] (view/to-world v 800 600 200 200)
            [px py] (view/to-screen v' 800 600 fx fy)]
        (is (< (js/Math.abs (- px 280)) 1e-6))
        (is (< (js/Math.abs (- py 140)) 1e-6))))
    (testing "the centre stays in [0, 1)"
      (let [far (view/pan-by v 800 600 100000 -100000)]
        (is (<= 0 (:cx far) 1))
        (is (<= 0 (:cy far) 1))))
    (is (not (view/default-view? v')))))
