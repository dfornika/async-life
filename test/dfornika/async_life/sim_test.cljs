(ns dfornika.async-life.sim-test
  (:require [cljs.test :refer [deftest is testing]]
            [dfornika.async-life.palette :as palette]
            [dfornika.async-life.rules :as rules]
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
  (is (close? -0.1 (sim/wrap-delta 0.9 1.0)))
  (is (close? 0.1 (sim/wrap-delta -0.9 1.0)))
  (is (close? 0.25 (sim/wrap-delta 0.25 1.0)))
  (is (close? 0.2 (sim/wrap-pos 1.2 1.0)))
  (is (close? 0.8 (sim/wrap-pos -0.2 1.0)))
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

(defn- counts [world]
  [(vec (array-seq (:nbrs world))) (vec (array-seq (:kins world)))])

(deftest grid-matches-brute-force
  (doseq [aspect [1.0 1.8 0.5]
          r-max  [0.1 0.15 0.22]]
    (let [params (assoc sim/default-params :r-max r-max)
          world  (-> (sim/make-world 600 5 aspect)
                     (sim/set-matrix! (sim/matrix-preset :random 5)))
          label  (str "aspect " aspect ", r-max " r-max)
          [bx by] (forces (sim/compute-forces-brute! world params))
          [bn bk] (counts world)
          [gx gy] (forces (sim/compute-forces-grid! world params))
          [gn gk] (counts world)]
      (is (some #(not (zero? %)) bx) "particles actually interact")
      (is (= bn gn) (str "neighbour counts, " label))
      (is (= bk gk) (str "same-colour counts, " label))
      (is (every? true? (map <= bk bn)))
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

(defn- genome [world i]
  (let [k (:k world)]
    (vec (array-seq (.subarray (:genes world) (* k i) (* k (inc i)))))))

(defn- matrix-row [world t]
  (let [k (:k world)]
    (vec (array-seq (.subarray (:matrix world) (* k t) (* k (inc t)))))))

(deftest every-genome-starts-as-its-matrix-row
  (let [world (-> (sim/make-world 200 4)
                  (sim/set-matrix! (sim/matrix-preset :random 4)))]
    (dotimes [i 200]
      (is (= (genome world i) (matrix-row world (aget (:types world) i)))))
    (is (every? true? (map close?
                           (flatten (sim/mean-genomes world))
                           (flatten (map #(matrix-row world %) (range 4))))))))

(deftest selection-copies-the-fittest-within-each-colour
  (let [n     400
        world (-> (sim/make-world n 3)
                  (sim/set-matrix! (sim/matrix-preset :random 3)))
        types (vec (array-seq (:types world)))
        score (:score world)
        _     (dotimes [i n] (aset score i i))  ;; higher index = fitter
        ;; give every particle a distinct genome so copies are traceable
        _     (dotimes [i n] (aset (:genes world) (* 3 i) (/ i n)))
        before (mapv #(genome world %) (range n))
        params (assoc sim/default-params :r-max 0.1)]
    (sim/select! world params {:mutation 0.0 :replace 0.1})
    (is (= types (vec (array-seq (:types world)))) "colours never change")
    (doseq [t (range 3)]
      (let [idx     (filterv #(= t (types %)) (range n))
            m       (count idx)
            r       (js/Math.floor (* 0.1 m))
            losers  (take r idx)                ;; lowest scores
            winners (take r (reverse idx))]     ;; highest scores
        (is (= (map before winners) (map #(genome world %) losers))
            (str "colour " t " losers became copies of the winners"))
        (is (= (map before (drop r idx)) (map #(genome world %) (drop r idx)))
            (str "colour " t " everyone else unchanged"))
        (doseq [[w l] (map vector winners losers)]
          (is (< (js/Math.abs (sim/wrap-delta (- (aget (:xs world) l) (aget (:xs world) w)) 1.0))
                 0.1)
              "born next to the parent"))))
    (is (every? zero? (array-seq score)) "scores reset")))

(deftest evolving-keeps-genes-in-range
  (doseq [fitness [:crowd :kin :mixed :speed :still]]
    (let [evo    {:fitness fitness :mutation 0.5 :interval 0.1 :replace 0.2}
          params (assoc sim/default-params :evolution evo)
          world  (-> (sim/make-world 500 4 1.5)
                     (sim/set-matrix! (sim/matrix-preset :random 4)))]
      (dotimes [_ 60] (sim/step! world params))
      (is (<= 10 (sim/generation world)) (str fitness " ran selections"))
      (is (every? #(<= -1.0 % 1.0) (array-seq (:genes world))))
      (is (not= (sim/mean-genomes world)
                (mapv #(matrix-row world %) (range 4)))
          (str fitness " genomes drifted"))
      (testing "set-matrix! puts everyone back"
        (sim/set-matrix! world (sim/matrix-preset :clusters 4))
        (is (zero? (sim/generation world)))
        (is (= (genome world 0) (matrix-row world (aget (:types world) 0))))))))

(def ^:private cycle3 [[0.0 1.0 0.0] [0.0 0.0 1.0] [1.0 0.0 0.0]])

(deftest grid-matches-brute-force-on-touches
  (let [params (assoc sim/default-params
                      :transmutation {:rate 2.0 :contact 0.5 :table cycle3})
        world  (-> (sim/make-world 600 3 1.4)
                   (sim/set-matrix! (sim/matrix-preset :random 3)))
        snap   (fn [w] [(vec (array-seq (:touch-w w))) (vec (array-seq (:touch-by w)))])
        [bw bb] (snap (sim/compute-forces-brute! world params))
        [gw gb] (snap (sim/compute-forces-grid! world params))
        types  (:types world)]
    (is (some pos? bw) "some particles touch")
    (is (every? true? (map close? bw gw)) "same total rates")
    (doseq [[tw by] [[bw bb] [gw gb]]]
      (dotimes [i 600]
        (if (pos? (nth tw i))
          (let [j (nth by i)
                ti (aget types i)]
            (is (= (mod (inc ti) 3) (aget types j)) "picked a toucher that converts it"))
          (is (= -1 (nth by i))))))))

(deftest transmutation-converts-touched-particles
  (testing "off: types never change"
    (let [world (-> (sim/make-world 400 3) (sim/set-matrix! (sim/matrix-preset :random 3)))
          before (vec (array-seq (:types world)))]
      (dotimes [_ 30] (sim/step! world sim/default-params))
      (is (= before (vec (array-seq (:types world)))))))
  (testing "on: touched particles take the toucher's type and genome"
    (let [params (assoc sim/default-params
                        :transmutation {:rate 20.0 :contact 1.0 :table cycle3})
          world  (-> (sim/make-world 400 3)
                     (sim/set-matrix! (sim/matrix-preset :random 3)))
          ;; tag genomes so copies can be traced
          _      (dotimes [i 400] (aset (:genes world) (* 3 i) (/ i 400)))
          before (vec (array-seq (:types world)))
          genes0 (vec (array-seq (:genes world)))
          _      (sim/compute-forces! world params)
          by     (vec (array-seq (:touch-by world)))
          n      (sim/transmute! world params (:transmutation params))
          after  (vec (array-seq (:types world)))]
      (is (pos? n) "some converted")
      (is (= 400 (reduce + (sim/type-counts world))))
      (is (= n (count (filter true? (map not= before after)))))
      (dotimes [i 400]
        (when (not= (before i) (after i))
          (let [j (by i)]
            (is (= (after i) (before j)) "became its converter's type")
            (is (= (mod (inc (before i)) 3) (after i)) "only along the table")
            (is (= (subvec genes0 (* 3 j) (* 3 (inc j)))
                   (genome world i)) "took its converter's genome"))))))
  (testing "a clear table converts nothing"
    (let [params (assoc sim/default-params
                        :transmutation {:rate 20.0 :contact 1.0
                                        :table [[0.0 0.0 0.0] [0.0 0.0 0.0] [0.0 0.0 0.0]]})
          world  (-> (sim/make-world 400 3) (sim/set-matrix! (sim/matrix-preset :random 3)))
          before (vec (array-seq (:types world)))]
      (dotimes [_ 20] (sim/step! world params))
      (is (= before (vec (array-seq (:types world))))))))

(deftest transmutation-with-evolution
  (let [params (assoc sim/default-params
                      :evolution {:fitness :kin :mutation 0.2 :interval 0.1 :replace 0.2}
                      :transmutation {:rate 5.0 :contact 0.5 :table cycle3})
        world  (-> (sim/make-world 500 3 1.2)
                   (sim/set-matrix! (sim/matrix-preset :random 3)))]
    (dotimes [_ 80] (sim/step! world params))
    (is (= 500 (reduce + (sim/type-counts world))))
    (is (every? #(<= -1.0 % 1.0) (array-seq (:genes world))))
    (is (every? #(< % 3) (array-seq (:types world))))))

(deftest spontaneous-switching
  (testing "switched particles take a different colour and that colour's matrix row"
    (let [world  (-> (sim/make-world 600 4) (sim/set-matrix! (sim/matrix-preset :random 4)))
          before (vec (array-seq (:types world)))
          n      (sim/switch-spontaneously! world {:dt 1.0} 0.5)
          after  (vec (array-seq (:types world)))
          m      (:matrix world)]
      (is (< 150 n 450) "about 1 - e^-0.5 of them switched")
      (is (= n (count (filter true? (map not= before after)))))
      (is (= 600 (reduce + (sim/type-counts world))))
      (dotimes [i 600]
        (when (not= (before i) (after i))
          (let [t (after i)]
            (is (< -1 t 4))
            (is (= (vec (for [c (range 4)] (aget m (+ (* 4 t) c))))
                   (genome world i))))))))
  (testing "every other colour gets picked"
    (let [world (-> (sim/make-world 2000 4) (sim/set-matrix! (sim/matrix-preset :random 4)))]
      (dotimes [i 2000] (aset (:types world) i 0))
      (sim/switch-spontaneously! world {:dt 1.0} 5.0)
      (let [counts (vec (sim/type-counts world))]
        (is (every? #(> % 400) (subvec counts 1)) (pr-str counts)))))
  (testing "zero chance switches nothing"
    (let [world  (sim/make-world 300 3)
          before (vec (array-seq (:types world)))]
      (is (zero? (sim/switch-spontaneously! world {:dt 1.0} 0.0)))
      (is (= before (vec (array-seq (:types world)))))))
  (testing "with a clear table, step! still brings back an extinct colour"
    (let [params (assoc sim/default-params
                        :transmutation {:rate 2.0 :contact 0.5 :spontaneous 0.5
                                        :table [[0.0 0.0 0.0] [0.0 0.0 0.0] [0.0 0.0 0.0]]})
          world  (-> (sim/make-world 400 3) (sim/set-matrix! (sim/matrix-preset :random 3)))]
      (dotimes [i 400] (when (= 2 (aget (:types world) i)) (aset (:types world) i 0)))
      (is (zero? (nth (sim/type-counts world) 2)))
      (dotimes [_ 50] (sim/step! world params))
      (is (pos? (nth (sim/type-counts world) 2)))
      (is (= 400 (reduce + (sim/type-counts world)))))))

(deftest default-physics
  (is (= 5.0 (:force-factor sim/default-params)))
  (is (= 0.025 (:friction-half-life sim/default-params))))

(deftest palette-colours
  (is (= 0xff0000 (palette/hsl->int 0 1 0.5)))
  (is (= 0x00ff00 (palette/hsl->int 120 1 0.5)))
  (is (= 0x0000ff (palette/hsl->int 240 1 0.5)))
  (is (= 8 (count (distinct (map #(palette/color-int % 8) (range 8)))))))

(deftest checkerboard
  (let [m (sim/checkerboard 4 0.7)]
    (is (= [0.7 -0.7 0.7 -0.7] (first m)))
    (is (= [-0.7 0.7 -0.7 0.7] (second m)))
    (is (= 0.7 (rules/checker-level m)))
    (is (= -0.4 (rules/checker-level (rules/generate-checker 5 -0.4))) "the other phase")
    (is (zero? (rules/checker-level (rules/generate-checker 3 0))) "neutral")
    (is (nil? (rules/checker-level (assoc-in m [1 2] 0.1))) "an edited cell isn't a checkerboard")
    (is (nil? (rules/checker-level (sim/matrix-preset :clusters 4))))))

(deftest colour-cycling
  (let [cs (palette/colors 4)]
    (is (= cs (palette/shown-colors cs 0)) "phase 0: every colour in place")
    (is (= (vec (concat (rest cs) [(first cs)])) (palette/shown-colors cs 1))
        "phase 1: each type shows the next type's colour")
    (is (= cs (palette/shown-colors cs 4)) "a full turn comes back")
    (testing "halfway, hues sit halfway between neighbours"
      (let [[h0] (palette/hex->hsl (nth cs 0))
            [h1] (palette/hex->hsl (nth cs 1))
            [hm] (palette/hex->hsl (first (palette/shown-colors cs 0.5)))
            want (mod (+ h0 (/ (mod (- h1 h0) 360) 2)) 360)]
        (is (< (js/Math.abs (- hm want)) 2))))
    (testing "hex and hsl round trip"
      (doseq [c cs]
        (is (= c (apply palette/hsl->hex (palette/hex->hsl c))))))
    (is (= [1 2 3 0] (mapv #(palette/shown-index % 1 4) (range 4))) "tones follow the colours")
    (is (= [0 1 2 3] (mapv #(palette/shown-index % 0.3 4) (range 4))))
    (is (zero? (palette/cycle-rate :off)))
    (is (pos? (palette/cycle-rate :fast)))))

(deftest no-pressure-means-no-selection
  (let [params (assoc sim/default-params
                      :evolution {:fitness :none :mutation 0.5 :interval 0.1 :replace 0.2})
        world  (-> (sim/make-world 300 3)
                   (sim/set-matrix! (sim/matrix-preset :random 3)))
        before (vec (array-seq (:genes world)))]
    (dotimes [_ 30] (sim/step! world params))
    (is (zero? (sim/generation world)) "no selections")
    (is (= before (vec (array-seq (:genes world)))) "every genome is still its row")))

(deftest stillness-favours-the-slow
  (let [world  (-> (sim/make-world 200 1) (sim/set-matrix! [[0.0]]))
        {:keys [vxs genes]} world]
    ;; the first half moves, the second half is still; tag genomes by half
    (dotimes [i 200]
      (aset vxs i (if (< i 100) 0.5 0.0))
      (aset genes i (if (< i 100) -1.0 1.0)))
    (sim/evolve! world {:dt 1.0 :r-max 0.1 :beta 0.3}
                 {:fitness :still :interval 1.0 :replace 0.3 :mutation 0.0})
    (is (= 1 (sim/generation world)))
    (is (= 160 (count (filter pos? (array-seq genes))))
        "the 30% least still became copies of still ones")))
