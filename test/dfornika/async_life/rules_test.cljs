(ns dfornika.async-life.rules-test
  (:require [cljs.reader :as reader]
            [cljs.test :refer [deftest is testing]]
            [clojure.string :as str]
            [dfornika.async-life.rules :as rules]))

(defn- valid? [result]
  (empty? (:errors result)))

(deftest generated-rules-are-valid
  (doseq [[generator _] [[:random] [:symmetric] [:snakes] [:chase] [:clusters]]
          k [2 6 8]]
    (let [r (rules/generate generator k)]
      (is (valid? (rules/validate r)) (str generator " " k))
      (is (= k (rules/color-count r))))))

(deftest generate-keeps-the-other-settings
  (let [base (assoc-in rules/defaults [:physics :force] 22.0)
        r    (rules/generate :snakes 4 base)]
    (is (= 22.0 (get-in r [:physics :force])))
    (is (= "Snakes" (:name r)))))

(deftest missing-sections-get-defaults
  (let [{:keys [rules errors]} (rules/validate {:colors ["#ff0000" "#00ff00"]
                                                :matrix [[1 0] [0 1]]
                                                :physics {:force 3}})]
    (is (empty? errors))
    (is (= 3 (get-in rules [:physics :force])))
    (is (= 0.1 (get-in rules [:physics :reach])) "other physics keys filled in")
    (is (= 1500 (get-in rules [:world :particles])))))

(deftest catches-mistakes
  (testing "not a map"
    (is (not (valid? (rules/validate [1 2 3])))))
  (testing "bad colour"
    (is (some #(str/includes? % ":colors entry 1")
              (:errors (rules/validate {:colors ["#ff0000" "red"] :matrix [[0 0] [0 0]]})))))
  (testing "matrix the wrong size"
    (is (some #(str/includes? % "2×2")
              (:errors (rules/validate {:colors ["#ff0000" "#00ff00"] :matrix [[0 0 0] [0 0 0]]})))))
  (testing "matrix value out of range"
    (is (some #(str/includes? % "row 1 column 0")
              (:errors (rules/validate {:colors ["#ff0000" "#00ff00"] :matrix [[0 0] [2 0]]})))))
  (testing "number out of range"
    (is (some #(str/includes? % ":world :particles")
              (:errors (rules/validate (assoc-in (rules/generate :random 3) [:world :particles] 99999))))))
  (testing "too many colours"
    (is (not (valid? (rules/validate (rules/generate :random 9)))))))

(deftest layers-are-kept-but-flagged
  (let [{:keys [rules errors warnings]}
        (rules/validate (assoc (rules/generate :random 3) :layers {:drift {:speed 0.1} :wobble {}}))]
    (is (empty? errors))
    (is (= {:speed 0.1} (get-in rules [:layers :drift])))
    (is (some #(str/includes? % "isn't implemented yet") warnings))
    (is (some #(str/includes? % "Unknown layer :wobble") warnings))))

(deftest evolution-layer
  (let [base (rules/generate :random 3)]
    (testing "off unless present"
      (is (nil? (:evolution (rules/sim-params base)))))
    (testing "an empty map turns it on with defaults, and it isn't flagged"
      (let [{:keys [rules errors warnings]} (rules/validate (assoc base :layers {:evolution {}}))]
        (is (empty? errors))
        (is (empty? warnings))
        (is (= rules/evolution-defaults (get-in rules [:layers :evolution])))
        (is (= rules/evolution-defaults (:evolution (rules/sim-params rules))))))
    (testing "settings are checked"
      (let [errs (:errors (rules/validate (assoc base :layers {:evolution {:fitness :luck
                                                                           :mutation 2}})))]
        (is (some #(str/includes? % ":fitness should be one of") errs))
        (is (some #(str/includes? % ":mutation should be a number") errs)))
      (is (seq (:errors (rules/validate (assoc base :layers {:evolution true}))))))
    (testing "with-evolution turns it on and off, keeping settings"
      (let [on (rules/with-evolution (assoc base :layers {:evolution {:mutation 0.2}}) true)]
        (is (= 0.2 (get-in on [:layers :evolution :mutation])))
        (is (= :none (get-in on [:layers :evolution :fitness])) "no pressure until one is picked")
        (is (nil? (rules/evolution (rules/with-evolution on false))))))))

(deftest transmutation-layer
  (let [base (rules/generate :random 3)]
    (testing "off unless present"
      (is (nil? (:transmutation (rules/sim-params base)))))
    (testing "an empty map turns it on with defaults and a cycle table"
      (let [{:keys [rules errors warnings]} (rules/validate (assoc base :layers {:transmutation {}}))]
        (is (empty? errors))
        (is (empty? warnings))
        (is (= {:rate 2.0 :contact 0.5 :spontaneous 0.0 :table [[0.0 1.0 0.0] [0.0 0.0 1.0] [1.0 0.0 0.0]]}
               (rules/transmutation rules)))))
    (testing "the table has to fit the colours and stay in 0..1"
      (is (some #(str/includes? % "should be 3×3")
                (:errors (rules/validate (assoc base :layers {:transmutation {:table [[0 1] [1 0]]}})))))
      (is (some #(str/includes? % "row 0 column 1")
                (:errors (rules/validate (assoc base :layers {:transmutation {:table [[0 2 0] [0 0 1] [1 0 0]]}})))))
      (is (some #(str/includes? % ":rate should be")
                (:errors (rules/validate (assoc base :layers {:transmutation {:rate -1}})))))
      (is (some #(str/includes? % ":spontaneous should be")
                (:errors (rules/validate (assoc base :layers {:transmutation {:spontaneous 2}})))))
      (is (= 0.05 (:spontaneous (rules/transmutation
                                 (:rules (rules/validate (assoc base :layers {:transmutation {:spontaneous 0.05}}))))))))
    (testing "patterns"
      (doseq [[p _] rules/table-patterns
              k [2 5 8]]
        (let [t (rules/transmutation-table p k)]
          (is (= k (count t)))
          (is (every? #(= k (count %)) t))
          (is (every? zero? (map #(get-in t [% %]) (range k))) "diagonal is 0")
          (is (every? #(<= 0 % 1) (flatten t)))))
      (is (= [[0.0 0.0 1.0] [1.0 0.0 0.0] [0.0 1.0 0.0]] (rules/transmutation-table :reverse 3))))
    (testing "on, off, and changing the colour count resizes the table"
      (let [on (rules/with-transmutation base true)]
        (is (= 3 (count (:table (rules/transmutation on)))))
        (is (every? zero? (flatten (:table (rules/transmutation on)))) "starts clear")
        (is (nil? (rules/transmutation (rules/with-transmutation on false))))
        (is (= 5 (count (:table (rules/transmutation (rules/with-color-count on :random 5))))))
        (is (empty? (:errors (rules/validate (rules/with-color-count on :random 5)))))))
    (testing "formatted EDN round-trips, with the table one row per line"
      (let [r      (-> (rules/generate :snakes 4)
                       (rules/with-evolution true)
                       (rules/with-transmutation true)
                       (assoc-in [:layers :transmutation :table 0 2] 0.5)
                       (assoc-in [:layers :transmutation :spontaneous] 0.01))
            text   (rules/format-edn r)
            parsed (rules/parse text)]
        (is (valid? parsed) text)
        (is (= r (:rules parsed)) text)
        (is (str/includes? text ":table [[ 0.00  0.00  0.50  0.00]\n") text)))))

(deftest parse-reports-bad-edn
  (is (some #(str/includes? % "Couldn't read") (:errors (rules/parse "{:colors ["))))
  (is (not (valid? (rules/parse "")))))

(deftest formatted-edn-round-trips
  (doseq [k [2 5 8]]
    (let [r      (assoc (rules/generate :random k)
                          :layers {:drift     {:speed 0.1}
                                   :evolution {:fitness :kin :mutation 0.12 :interval 2.5 :replace 0.1}}
                          :notes "hi")
          text   (rules/format-edn r)
          parsed (rules/parse text)]
      (is (valid? parsed) text)
      (is (= r (:rules parsed)) text)
      (is (= (count (:matrix r)) (count (filter #(re-find #"\[[ -]\d\.\d\d" %) (str/split-lines text))))
          "one matrix row per line"))))

(deftest compact-edn-round-trips
  (let [r (rules/generate :chase 6)]
    (is (= r (reader/read-string (rules/compact-edn r))))
    (is (not (str/includes? (rules/compact-edn r) "\n")))))

(deftest round-to-avoids-float-fuzz
  (is (= 0.3 (rules/round-to 0.30000000000000004 0.01)))
  (is (= -0.4 (rules/round-to -0.4 0.1)))
  (is (= 1.2 (rules/round-to 1.16 0.1))))
