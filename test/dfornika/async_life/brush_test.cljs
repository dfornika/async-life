(ns dfornika.async-life.brush-test
  (:require [cljs.test :refer [deftest is testing]]
            [dfornika.async-life.brush :as brush]
            [dfornika.async-life.sim :as sim]))

(defn- world-with [points]
  (let [w (-> (sim/make-world (count points) 3) (sim/set-matrix! (sim/matrix-preset :random 3)))]
    (doseq [[i [x y]] (map-indexed vector points)]
      (aset (:xs w) i x)
      (aset (:ys w) i y))
    w))

(deftest picking-reaches-across-the-edges
  (let [world (world-with [[0.5 0.5] [0.55 0.5] [0.7 0.5] [0.99 0.02] [0.02 0.98]])]
    (is (= [0 1] (vec (array-seq (brush/pick world 0.5 0.5 0.1 0.1)))))
    (is (= [3 4] (vec (array-seq (brush/pick world 0.0 0.0 0.05 0.05)))) "the corner wraps")
    (is (= [] (vec (array-seq (brush/pick world 0.2 0.2 0.05 0.05)))))))

(deftest dragging-keeps-the-shape-and-throws
  (let [world (world-with [[0.5 0.5] [0.55 0.5] [0.1 0.1]])
        held  (brush/grab world (brush/pick world 0.5 0.5 0.1 0.1) 0.5 0.5)]
    (brush/hold! world held 0.98 0.2 1.5 -2.0)
    (is (< (js/Math.abs (- 0.98 (aget (:xs world) 0))) 1e-9))
    (is (< (js/Math.abs (- 0.03 (aget (:xs world) 1))) 1e-9) "wrapped past the right edge")
    (is (= 0.1 (aget (:xs world) 2)) "others stay put")
    (is (= 1.5 (aget (:vxs world) 0)))
    (is (= -2.0 (aget (:vys world) 1)))))

(deftest spraying-adds-particles-of-one-colour
  (let [world  (-> (sim/make-world 100 3) (sim/set-matrix! (sim/matrix-preset :random 3)))
        _      (aset (:xs world) 7 0.123)
        types0 (vec (array-seq (:types world)))
        world' (brush/spray world 2 25 0.3 0.4 0.05 0.05)
        m      (:matrix world')]
    (is (= 125 (:n world')))
    (is (= 125 (reduce + (sim/type-counts world'))))
    (is (= types0 (vec (take 100 (array-seq (:types world'))))) "old particles keep their place")
    (is (= 0.123 (aget (:xs world') 7)))
    (is (every? #(= 2 %) (drop 100 (array-seq (:types world')))))
    (is (every? (fn [i] (< (+ (js/Math.pow (/ (- (aget (:xs world') i) 0.3) 0.05) 2)
                              (js/Math.pow (/ (- (aget (:ys world') i) 0.4) 0.05) 2))
                           1.0000001))
                (range 100 125)))
    (is (= (vec (for [c (range 3)] (aget m (+ 6 c))))
           (vec (for [c (range 3)] (aget (:genes world') (+ (* 3 110) c)))))
        "new particles take their colour's matrix row")
    (is (= 125 (.-length (:touch-by world'))))
    (testing "the grown world still steps"
      (dotimes [_ 5] (sim/step! world' (assoc sim/default-params
                                              :transmutation {:rate 2.0 :contact 0.5 :spontaneous 0.1
                                                              :table [[0 1 0] [0 0 1] [1 0 0]]}
                                              :evolution {:fitness :kin :mutation 0.1 :interval 0.04 :replace 0.2})))
      (is (= 125 (reduce + (sim/type-counts world')))))
    (testing "stops at the cap"
      (let [big (sim/make-world (- brush/max-particles 3) 3)]
        (is (= brush/max-particles (:n (brush/spray big 0 50 0.5 0.5 0.1 0.1))))))))
