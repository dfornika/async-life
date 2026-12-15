(ns dfornika.async-life.scripting-test
  "Runs every example script through SCI. Needs SCI on the classpath, so it
  runs in the shadow-cljs test build."
  (:require [cljs.test :refer [deftest is testing]]
            [clojure.string :as str]
            [dfornika.async-life.rules :as rules]
            [dfornika.async-life.script :as script]
            [dfornika.async-life.scripting :as scripting]))

(deftest examples-compile-and-give-valid-output
  (doseq [[id _ code] script/presets
          k           [2 3 6 8]
          :let [
                {:keys [f error]} (scripting/compile-script code)]]
    (is (nil? error) (str id ": " error))
    (when f
      (doseq [[rules-map counts] [[(rules/generate :random k) (vec (repeat k 100))]
                                  [(rules/with-transmutation (rules/generate :random k) true)
                                   (vec (cons 1000 (repeat (dec k) 1)))]]
              t [0 0.1 7.3 33 61.5 200]]
        (let [{:keys [result error]} (scripting/call f (script/input rules-map counts t 0.1 nil))
              {:keys [errors]}       (script/check-output result k)]
          (is (nil? error) (str id " k=" k " t=" t ": " error))
          (is (empty? errors) (str id " k=" k " t=" t ": " errors))
          (is (map? result) (str id)))))))

(deftest the-drift-example-changes-over-time
  (let [{:keys [f]} (scripting/compile-script (script/preset-code :drift))
        rs          (rules/generate :random 4)
        at          #(:matrix (:result (scripting/call f (script/input rs [1 1 1 1] % 0.1 nil))))]
    (is (not= (at 0) (at 10)))))

(deftest state-is-handed-back
  (let [{:keys [f]} (scripting/compile-script "(fn [{:keys [state]}] {:state (inc (or state 0))})")
        rs          (rules/generate :random 2)
        once        (:state (:result (scripting/call f (script/input rs [1 1] 0 0 nil))))]
    (is (= 1 once))
    (is (= 2 (:state (:result (scripting/call f (script/input rs [1 1] 0 0 once))))))))

(deftest errors-are-reported-not-thrown
  (testing "a read error says where"
    (let [{:keys [error]} (scripting/compile-script "(fn [x]\n  {:matrix (mat 2 (fn [i j] 0)})")]
      (is (string? error))))
  (testing "not a function"
    (is (str/includes? (:error (scripting/compile-script "{:matrix [[1]]}")) "should give a function")))
  (testing "an unknown name"
    (is (string? (:error (scripting/compile-script "(fn [_] (no-such-thing 1))")))))
  (testing "a runtime error"
    (let [{:keys [f]} (scripting/compile-script "(fn [_] (throw (ex-info \"boom\" {})))")]
      (is (str/includes? (:error (scripting/call f {})) "boom"))))
  (testing "no way out to JavaScript"
    (is (string? (:error (scripting/compile-script "(fn [_] (js/alert 1))"))))
    (is (string? (:error (scripting/compile-script "(fn [_] (.-document js/window))"))))))
