(ns dfornika.async-life.sound-test
  (:require [cljs.test :refer [deftest is testing]]
            [dfornika.async-life.sound :as sound]))

(defn- close? [a b] (< (js/Math.abs (- a b)) 1e-6))

(deftest tones
  (testing "pentatonic from A3, up an octave after five"
    (is (close? 220 (sound/freq 0)))
    (is (close? (* 220 (js/Math.pow 2 (/ 2 12))) (sound/freq 1)))
    (is (close? 440 (sound/freq 5)))
    (is (apply < (map sound/freq (range 8))) "each colour higher than the last"))
  (testing "volume follows share; extinct colours are silent"
    (is (zero? (sound/tone-gain 0)))
    (is (< (sound/tone-gain 0.1) (sound/tone-gain 0.5)))
    (is (<= (reduce + (map sound/tone-gain [0.2 0.3 0.5])) (+ sound/tone-level 1e-9)))))

(deftest drone-and-pan
  (is (close? 180 (sound/drone-cutoff 0.01)))
  (is (close? 360 (sound/drone-cutoff 0.04)))
  (is (< (sound/drone-cutoff 100) 2100) "capped")
  (is (close? 180 (sound/drone-cutoff 0)) "no movement, no crash")
  (is (= 0.0 (sound/pan 0.5)))
  (is (= -0.8 (sound/pan 0)))
  (is (= 0.8 (sound/pan 1)))
  (is (= 0.0 (sound/pan js/NaN))))

(deftest chiming
  (testing "colours that gained chime, biggest first, at most max-chimes"
    (let [{:keys [chimes last]} (sound/chimes [10 10 10 10] [15 40 10 12] 5.0 {})]
      (is (= [1 0] (mapv first chimes)))
      (is (= {1 5.0 0 5.0} last))
      (is (every? #(<= 0.15 (second %) 1) chimes))))
  (testing "not again within the gap"
    (let [{:keys [chimes]} (sound/chimes [10 10] [20 20] 5.3 {0 5.0})]
      (is (= [1] (mapv first chimes)))))
  (testing "losses and no change are quiet"
    (is (empty? (:chimes (sound/chimes [10 10] [5 10] 1.0 {})))))
  (testing "a change in the number of colours starts over"
    (is (= {:chimes [] :last {}} (sound/chimes [1 2] [1 2 3] 1.0 {0 0.5})))))
