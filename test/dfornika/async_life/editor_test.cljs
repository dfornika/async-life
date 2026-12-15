(ns dfornika.async-life.editor-test
  "The editor's setup and update path, built as an editor state (Node has
  no DOM, so no view). A wrong CodeMirror call here fails the same way it
  would blank the page."
  (:require [cljs.test :refer [deftest is testing]]
            ["@codemirror/state" :refer [Compartment]]
            [dfornika.async-life.editor :as editor]))

(defn- fresh [opts]
  (let [ro (Compartment.)]
    {:ro ro :state (editor/create-state opts ro (atom {}))}))

(deftest builds-a-state
  (doseq [ro? [true false]]
    (let [{:keys [^js state]} (fresh {:value "{:a 1}" :read-only? ro?})]
      (is (= "{:a 1}" (.. state -doc toString)))
      (is (= ro? (.-readOnly state)))))
  (is (= "" (.. ^js (:state (fresh {})) -doc toString)) "nil value is empty"))

(deftest updates
  (let [{:keys [ro state]} (fresh {:value "{:a 1}" :read-only? true})]
    (testing "new text"
      (let [tx (editor/value-tx state "{:b 2}")
            ^js s2 (.-state (.update ^js state tx))]
        (is (= "{:b 2}" (.. s2 -doc toString)))
        (is (nil? (editor/value-tx s2 "{:b 2}")) "same text, nothing to do")))
    (testing "read-only switched off and on again"
      (let [^js s2 (.-state (.update ^js state (editor/read-only-tx ro false)))
            ^js s3 (.-state (.update s2 (editor/read-only-tx ro true)))]
        (is (false? (.-readOnly s2)))
        (is (true? (.-readOnly s3)))))))
