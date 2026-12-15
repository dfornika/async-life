(ns dfornika.async-life.sound-test
  (:require [cljs.test :refer [deftest is testing]]
            [dfornika.async-life.sim :as sim]
            [dfornika.async-life.sound :as sound]))

(defn- close? [a b] (< (js/Math.abs (- a b)) 1e-6))

(defn- rands
  "A fn returning the numbers in `xs` in turn, then 0.5."
  [xs]
  (let [!xs (atom xs)]
    (fn [] (let [x (or (first @!xs) 0.5)] (swap! !xs rest) x))))

(deftest pitches-and-pan
  (testing "pentatonic from A3, up an octave after five"
    (is (close? 220 (sound/freq 0)))
    (is (close? (* 220 (js/Math.pow 2 (/ 2 12))) (sound/freq 1)))
    (is (close? 440 (sound/freq 5)))
    (is (apply < (map sound/freq (range 8))) "each colour higher than the last"))
  (is (= 0.0 (sound/pan 0.5)))
  (is (= -0.8 (sound/pan 0)))
  (is (= 0.8 (sound/pan 1)))
  (is (= 0.0 (sound/pan js/NaN)))
  (is (every? #(and (string? (:wave %)) (pos? (:decay %))) (map sound/voice (range 8)))))

(deftest pending-changes
  (let [p (sound/add-changes [] [nil {:n 2 :x 0.2} nil])]
    (is (= [{:n 0 :x 0.5} {:n 2 :x 0.2} {:n 0 :x 0.5}] p) "starts over for a new colour count")
    (let [p (sound/add-changes p [nil {:n 2 :x 0.6} {:n 100 :x 0.9}])]
      (is (close? 0.4 (get-in p [1 :x])) "x is a running mean")
      (is (= 4 (get-in p [1 :n])))
      (is (= sound/max-pending (get-in p [2 :n])) "capped"))))

(deftest stepping
  (testing "a still world is silent and stays so"
    (let [{:keys [notes pending]} (sound/step [{:n 0 :x 0.5} {:n 0 :x 0.5}] rand)]
      (is (empty? notes))
      (is (every? zero? (map :n pending)))))
  (testing "pending changes ring notes of their colour, which use them up and fade"
    (let [p [{:n 0 :x 0.5} {:n 8 :x 0.3}]
          {:keys [notes pending]} (sound/step p (rands [0.9 0.1 0.9]))]
      (is (= [1] (map :color notes)))
      (is (= 0.3 (:x (first notes))))
      (is (<= 0 (:loudness (first notes)) 1))
      (is (close? (* 7 sound/fade) (get-in pending [1 :n])))))
  (testing "at most max-notes, one per colour"
    (dotimes [_ 50]
      (let [{:keys [notes]} (sound/step (vec (repeat 6 {:n 12 :x 0.5})) rand)]
        (is (<= (count notes) sound/max-notes))
        (is (= (count notes) (count (distinct (map :color notes))))))))
  (testing "without new changes the pulse goes quiet"
    (let [p (loop [p [{:n 12 :x 0.5}] i 0]
              (if (< i 30) (recur (:pending (sound/step p rand)) (inc i)) p))]
      (is (< (get-in p [0 :n]) 0.5)))))

(deftest changes-are-counted-in-the-world
  (let [w (sim/make-world 400 3)]
    (sim/set-matrix! w [[0 0 0] [0 0 0] [0 0 0]])
    (is (every? nil? (sim/take-changes! w)) "none yet")
    (sim/switch-spontaneously! w {:dt 0.1} 5.0)
    (let [ch (sim/take-changes! w)]
      (is (pos? (reduce + (keep :n ch))))
      (is (every? #(<= 0 (:x %) 1) (remove nil? ch))))
    (is (every? nil? (sim/take-changes! w)) "taking them resets the count")))
