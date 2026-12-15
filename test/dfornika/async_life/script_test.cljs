(ns dfornika.async-life.script-test
  (:require [cljs.test :refer [deftest is testing]]
            [clojure.string :as str]
            [dfornika.async-life.rules :as rules]
            [dfornika.async-life.script :as script]
            [dfornika.async-life.sim :as sim]))

(deftest matrix-helpers
  (is (= [[0 1] [10 11]] (script/mat 2 (fn [i j] (+ (* 10 i) j)))))
  (is (= [[2 4] [6 8]] (script/mmap #(* 2 %) [[1 2] [3 4]])))
  (is (= [[0.5 0.5] [0.5 0.5]] (script/blend [[0 0] [0 0]] [[1 1] [1 1]] 0.5)))
  (testing "shift renames colours: new colour 1 acts like old colour 0"
    (let [m [[1 2 3] [4 5 6] [7 8 9]]
          s (script/shift m 1)]
      (is (= (get-in m [0 0]) (get-in s [1 1])))
      (is (= (get-in m [0 1]) (get-in s [1 2])))
      (is (= m (script/shift m 3)))))
  (is (= 1 (script/clamp 5 -1 1)))
  (is (< (js/Math.abs (script/wave 2.5 10)) 1.0000001)))

(deftest input-describes-the-world
  (let [rs (rules/generate :random 3)
        in (script/input rs [10 30 60] 12.5 0.1 :hello)]
    (is (= 3 (:k in)))
    (is (= (:matrix rs) (:base in)))
    (is (= [0.1 0.3 0.6] (:shares in)))
    (is (= 100 (:total in)))
    (is (nil? (:table in)) "transmutation off")
    (is (= :hello (:state in)))
    (is (= [0 0] (:shares (script/input (rules/generate :random 2) [0 0] 0 0 nil))))))

(deftest output-is-checked-and-clamped
  (testing "good output passes, clamped"
    (let [{:keys [out errors]} (script/check-output
                                {:matrix [[2 0] [0 -3]] :table [[1 1] [0.5 9]]
                                 :rate 99 :spontaneous 0.5
                                 :physics {:force 100 :friction 0.01}
                                 :state {:n 1}}
                                2)]
      (is (empty? errors))
      (is (= [[1 0] [0 -1]] (:matrix out)))
      (is (= [[0.0 1] [0.5 0.0]] (:table out)) "the diagonal is always 0")
      (is (= 20.0 (:rate out)))
      (is (= {:force 50.0 :friction 0.01} (:physics out)))
      (is (= {:n 1} (:state out)))))
  (testing "nil is fine and does nothing"
    (is (= {:out {} :errors []} (script/check-output nil 3))))
  (testing "bad parts are reported, good parts kept"
    (let [{:keys [out errors]} (script/check-output
                                {:matrix [[1 0] [0]] :rate "fast" :physics {:gravity 1 :force 4}
                                 :colour 3}
                                2)]
      (is (nil? (:matrix out)))
      (is (= {:force 4} (:physics out)))
      (is (some #(str/includes? % ":matrix should be 2×2") errors))
      (is (some #(str/includes? % ":rate should be a number") errors))
      (is (some #(str/includes? % ":gravity") errors))
      (is (some #(str/includes? % "Unknown key :colour") errors))))
  (is (seq (:errors (script/check-output 42 2))))
  (is (seq (:errors (script/check-output {:matrix [[js/NaN 0] [0 0]]} 2)))))

(deftest output-over-the-rules
  (let [rs (rules/generate :random 3)]
    (is (= rs (script/apply-to-rules rs {})))
    (is (= 9.0 (get-in (script/apply-to-rules rs {:physics {:force 9.0}}) [:physics :force])))
    (testing "transmutation turns on with no conversions but the script's"
      (let [r (script/apply-to-rules rs {:spontaneous 0.02})]
        (is (= 0.02 (get-in r [:layers :transmutation :spontaneous])))
        (is (every? zero? (flatten (get-in r [:layers :transmutation :table]))))
        (is (empty? (:errors (rules/validate r))))))
    (testing "an existing transmutation layer keeps its other settings"
      (let [on (rules/with-transmutation rs true)
            r  (script/apply-to-rules on {:rate 7.0})]
        (is (= 7.0 (get-in r [:layers :transmutation :rate])))
        (is (= (get-in on [:layers :transmutation :table])
               (get-in r [:layers :transmutation :table])))))))

(deftest shifting-the-matrix-keeps-evolved-differences
  (let [world (-> (sim/make-world 200 3) (sim/set-matrix! [[0.1 0.2 0.3] [0 0 0] [0.5 -0.5 0]]))
        _     (aset (:genes world) 0 (+ 0.05 (aget (:genes world) 0)))
        g0    (vec (array-seq (:genes world)))
        t0    (aget (:types world) 0)
        m'    [[0.2 0.2 0.3] [0 0 0.4] [0.5 -0.5 1]]]
    (sim/shift-matrix! world m')
    (is (= (mapv #(js/Math.fround %) (flatten m')) (vec (array-seq (:matrix world)))))
    (dotimes [c 3]
      (let [want (-> (+ (g0 c) (- (get-in m' [t0 c]) (get-in [[0.1 0.2 0.3] [0 0 0] [0.5 -0.5 0]] [t0 c])))
                     (max -1) (min 1))]
        (is (< (js/Math.abs (- want (aget (:genes world) c))) 1e-6))))
    (testing "without evolved differences, genomes are the new rows"
      (dotimes [i 200]
        (when (pos? i)
          (let [t (aget (:types world) i)]
            (dotimes [c 3]
              (is (< (js/Math.abs (- (get-in m' [t c]) (aget (:genes world) (+ (* 3 i) c)))) 1e-6)))))))
    (is (= 3 (count (sim/matrix-of world))))))

(deftest script-layer-in-the-rule-map
  (let [rs (rules/generate :random 3)]
    (testing "off unless present; on fills in defaults"
      (is (nil? (rules/script-layer rs)))
      (let [on (rules/with-script rs true)]
        (is (= script/defaults (rules/script-layer on)))
        (is (nil? (rules/script-layer (rules/with-script on false))))
        (is (empty? (:errors (rules/validate on))))
        (is (empty? (:warnings (rules/validate on))))))
    (testing "validation"
      (is (some #(str/includes? % ":every should be")
                (:errors (rules/validate (assoc-in rs [:layers :script] {:every 99 :code "(fn [_])"})))))
      (is (some #(str/includes? % ":code should be a string")
                (:errors (rules/validate (assoc-in rs [:layers :script] {:code 3}))))))
    (testing "code keeps its line breaks in the editor and round-trips"
      (let [code "(fn [{:keys [t]}]\n  ;; a \"quoted\" word and a \\ backslash\n  {:physics {:force 5}})"
            r    (assoc-in rs [:layers :script] {:every 0.2 :code code})
            text (rules/format-edn r)
            back (rules/parse text)]
        (is (empty? (:errors back)) text)
        (is (= r (:rules back)))
        (is (str/includes? text "\n  ;; a \\\"quoted\\\"") text)
        (testing "and in a share link"
          (is (= r (:rules (rules/parse (rules/compact-edn r))))))))
    (testing "every example is valid in a rule map"
      (doseq [[id _ code] script/presets]
        (is (empty? (:errors (rules/validate (assoc-in rs [:layers :script] {:every 0.1 :code code}))))
            (str id))))))
