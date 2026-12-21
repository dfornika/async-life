(ns dfornika.async-life.lab
  "The simulation without a page, for experiments: run a rule map for a
  while under node, as fast as the machine goes, and read what happened.
  Built as a node library (`npx shadow-cljs release lab`, to out/lab.js);
  scripts/lab.mjs runs it from the command line.

  Evolution and transmutation run as they do in the page. A `:script`
  layer doesn't: scripts run in SCI, a separate module the page loads, so
  here the rule map's own matrix is used and the result says so."
  (:require [clojure.string :as str]
            [dfornika.async-life.measure :as measure]
            [dfornika.async-life.rules :as rules]
            [dfornika.async-life.sim :as sim]))

(defn rules-text
  "The rule map's EDN from `s`: EDN itself, or a share link (#rules=...)."
  [s]
  (if-let [i (str/index-of s "#rules=")]
    (js/decodeURIComponent (subs s (+ i (count "#rules="))))
    s))

(defn run
  "Run `rules` (a validated rule map) for `seconds` of simulated time,
  reading the world every `every` seconds (measure/reading, plus :t).
  `particles` and `aspect` (width / height) override the map's."
  [rules {:keys [seconds every particles aspect] :or {seconds 30 every 1 aspect 1.0}}]
  (let [params (rules/sim-params rules)
        n      (or particles (get-in rules [:world :particles]))
        world  (-> (sim/make-world n (rules/color-count rules) aspect)
                   (sim/set-matrix! (:matrix rules)))
        dt     (:dt params)
        steps  (js/Math.round (/ seconds dt))
        per    (max 1 (js/Math.round (/ every dt)))]
    (loop [i 0 out []]
      (let [out (if (zero? (mod i per))
                  (conj out (assoc (measure/reading world params) :t (* i dt)))
                  out)]
        (if (< i steps)
          (do (sim/step! world params) (recur (inc i) out))
          {:rules     (:name rules)
           :particles n
           :colors    (rules/color-count rules)
           :script-ignored (some? (rules/script-layer rules))
           :readings  out})))))

(defn ^:export runEdn
  "From JavaScript: run the rules in `text` (EDN or a share link) with
  options {seconds, every, particles, aspect}. Returns a plain object;
  throws an Error listing the problems if the rules don't validate."
  [text opts]
  (let [{:keys [errors] rs :rules} (rules/parse (rules-text text))]
    (when (seq errors)
      (throw (js/Error. (str "The rules have problems: " (str/join "; " errors)))))
    (clj->js (run rs (js->clj (or opts #js {}) :keywordize-keys true)))))

(defn ^:export presetEdn
  "From JavaScript: the EDN of a fresh random rule map with `k` colours,
  as the World tab's New rules makes, for trying things."
  [k]
  (rules/format-edn (rules/generate :random k)))

