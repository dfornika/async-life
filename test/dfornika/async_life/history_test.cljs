(ns dfornika.async-life.history-test
  (:require [cljs.test :refer [deftest is testing]]
            [clojure.string :as str]
            [dfornika.async-life.history :as history]))

(deftest samples-roll
  (let [s (reduce history/add-sample [] (repeat (+ 50 history/max-samples) [1 2 3]))]
    (is (= history/max-samples (count s))))
  (testing "a new number of colours starts over"
    (let [s (-> [] (history/add-sample [1 2 3]) (history/add-sample [4 5 6])
                (history/add-sample [1 1 1 1]))]
      (is (= [[1 1 1 1]] s)))))

(deftest stacked-areas-cover-the-box
  (is (= [] (history/stacked-areas [[1 2]] 300 80)) "needs two samples")
  (let [paths (history/stacked-areas [[10 30] [20 20] [0 40]] 300 80)]
    (is (= 2 (count paths)))
    (is (every? #(str/starts-with? % "M") paths))
    (is (every? #(str/ends-with? % "Z") paths))
    (testing "the first colour sits on the bottom edge, the last reaches the top"
      (is (str/includes? (first paths) ",80.0"))
      (is (str/includes? (second paths) ",0.0")))
    (testing "an extinct colour has zero height"
      ;; third sample: colour 0 has none, so its top equals its bottom (80)
      (is (= #{0} (history/extinct [[10 30] [20 20] [0 40]]))))))

(deftest full-history-ends-at-the-right-edge
  (let [s     (reduce history/add-sample [] (repeat history/max-samples [1 1]))
        path  (first (history/stacked-areas s 300 80))
        nums  (map js/parseFloat (re-seq #"[0-9.]+" path))
        xs    (take-nth 2 nums)]
    (is (< (js/Math.abs (- 300 (apply max xs))) 1e-6))
    (is (< (js/Math.abs (apply min xs)) 1e-6))))
