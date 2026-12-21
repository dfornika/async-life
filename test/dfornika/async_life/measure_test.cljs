(ns dfornika.async-life.measure-test
  (:require [cljs.test :refer [deftest is testing]]
            [dfornika.async-life.lab :as lab]
            [dfornika.async-life.measure :as measure]
            [dfornika.async-life.rules :as rules]
            [dfornika.async-life.sim :as sim]))

(defn- world-at
  "A square world of particles of type 0 at `points`, standing still."
  [points]
  (let [w (sim/make-world (count points) 2 1.0)]
    (doseq [[i [x y]] (map-indexed vector points)]
      (aset (:xs w) i x)
      (aset (:ys w) i y)
      (aset (:types w) i 0))
    w))

(def ^:private params {:r-max 0.1 :beta 0.3})

(defn- blob [cx cy n]
  (for [i (range n)] [(+ cx (* 0.01 (mod i 4))) (+ cy (* 0.01 (quot i 4)))]))

(deftest clusters-are-chains-of-near-neighbours
  (is (< (js/Math.abs (- 0.015 (measure/default-link params 1000))) 1e-12))
  (is (< (measure/default-link params 6000) 0.008) "denser scatters need a shorter link")
  (let [w (world-at (concat (blob 0.2 0.2 12) (blob 0.6 0.6 8) [[0.9 0.1] [0.4 0.9]]))]
    (testing "two blobs; lone particles and the smallest groups don't count"
      (is (= [12 8] (mapv :size (measure/clusters w params))))
      (is (= [[12 0] [8 0]] (mapv :types (measure/clusters w params)))))
    (testing "a wider link joins more"
      (is (= 1 (count (measure/clusters w params {:link 0.6})))))
    (testing "the reading adds them up"
      (let [r (measure/reading w params)]
        (is (= 2 (:clusters r)))
        (is (= [12 8] (:biggest r)))
        (is (< (js/Math.abs (- (:clumped r) (/ 20 22))) 1e-9))
        (is (zero? (:speed r)))))))

(deftest clusters-carry-on-across-the-edges
  (let [w (world-at (concat (for [i (range 4)] [0.995 (+ 0.5 (* 0.01 i))])
                            (for [i (range 4)] [0.005 (+ 0.5 (* 0.01 i))])))]
    (is (= [8] (mapv :size (measure/clusters w params))))))

(deftest the-lab-runs-a-rule-map
  (let [rs  (rules/generate :random 3)
        out (lab/run rs {:seconds 2 :every 1 :particles 300})]
    (is (= [0 1 2] (mapv #(js/Math.round (:t %)) (:readings out))))
    (is (= 300 (reduce + (:counts (first (:readings out))))))
    (is (false? (:script-ignored out))))
  (testing "a share link's rules"
    (is (= "{:a 1}" (lab/rules-text "https://x.example/async-life/#rules=%7B%3Aa%201%7D")))
    (is (= "{:a 1}" (lab/rules-text "{:a 1}")))))
