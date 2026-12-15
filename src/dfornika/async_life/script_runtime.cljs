(ns dfornika.async-life.script-runtime
  "Runs the `:script` layer from the frame loop: loads the interpreter
  module when a script is first turned on, compiles the code whenever it
  changes, calls the function every `:every` seconds of simulated time,
  and lays its output over the rules. See `dfornika.async-life.script`."
  (:require [reagent.core :as r]
            [shadow.lazy :as lazy]
            [dfornika.async-life.rules :as rules]
            [dfornika.async-life.script :as script]
            [dfornika.async-life.sim :as sim]))

(def ^:private compiler
  (lazy/loadable dfornika.async-life.scripting/compile-script))

;; For the UI: {:status :off|:loading|:running|:error, :message "...",
;; :warnings [...]}
(defonce !status (r/atom {:status :off}))

;; {:key what's being run (see `script-key`), :f the compiled function (or
;;  :fs, one per colour, in per-colour mode), :t simulated
;;  seconds since it started, :since seconds since its last call, :out its
;;  last checked output, :state what it asked to be handed back,
;;  :shifted? whether the world's matrix differs from the rule map's}
(defonce !rt (atom {}))

(defn- set-status! [m]
  (when (not= m @!status)
    (reset! !status m)))

(defn- restore-matrix!
  "Put the rule map's own matrix back into the world, if a script changed it."
  [world rs]
  (when (and world (:shifted? @!rt))
    (sim/shift-matrix! world (:matrix rs)))
  (swap! !rt assoc :shifted? false))

(defn- script-key
  "What identifies the running script: the mode and its code."
  [layer]
  (when layer
    (if (= :per-color (:mode layer))
      [:per-color (:per-color layer)]
      [:whole (:code layer)])))

(defn- color-name [i] (str "Colour " (inc i)))

(defn- compile-all
  "Compile the script for `key` with `compile`, and start it."
  [compile [mode code]]
  (if (= mode :whole)
    (let [{:keys [f error]} (compile code)]
      (if f
        (do (swap! !rt assoc :f f :t 0.0 :since js/Infinity :out {})
            (set-status! {:status :running}))
        (set-status! {:status :error :message error})))
    (let [results (mapv #(when % (compile %)) code)
          fs      (mapv :f results)
          errors  (vec (keep-indexed (fn [i r] (when-let [e (:error r)] (str (color-name i) ": " e)))
                                     results))]
      (if (or (some some? fs) (empty? errors))
        (do (swap! !rt assoc :fs fs :f ::per-color :t 0.0 :since js/Infinity :out {}
                   :states (vec (repeat (count fs) nil)) :dead errors)
            (set-status! {:status :running :warnings errors}))
        (set-status! {:status :error :message (first errors) :warnings (rest errors)})))))

(defn- start! [key]
  (reset! !rt {:key key})
  (set-status! {:status :loading})
  (let [go (fn [compile]
             ;; skip if the code changed again while the module loaded
             (when (= key (:key @!rt))
               (compile-all compile key)))]
    (if (lazy/ready? compiler)
      (go @compiler)
      (-> (lazy/load compiler)
          (.then go)
          (.catch (fn [e]
                    (set-status! {:status  :error
                                  :message (str "Couldn't load the interpreter: "
                                                (or (ex-message e) e))})))))))

(defn sync!
  "Start, restart or stop the script to match the rule map. Cheap when
  nothing changed, so it's called every frame."
  [world rs]
  (let [key (script-key (rules/script-layer rs))]
    (when (not= key (:key @!rt))
      (restore-matrix! world rs)
      (if key
        (start! key)
        (do (reset! !rt {})
            (set-status! {:status :off}))))))

(defn restart!
  "Run the script again from t = 0, with no state."
  []
  (swap! !rt assoc :key ::restart))

(defn running? [] (some? (:f @!rt)))

(defn- call-safely [f input]
  (try {:value (f input)}
       (catch :default e {:error (or (ex-message e) (str e))})))

(defn- run-per-color!
  "Call each colour's function and put the rows they return into the
  world's matrix. A function that throws is stopped; the others go on."
  [world rs input]
  (let [{:keys [fs states]} @!rt
        k       (count fs)
        evolved (when (rules/evolution rs) (sim/mean-genomes world))
        outs    (mapv (fn [i f]
                        (when f
                          (let [res (call-safely f (script/color-input
                                                    (assoc input :state (get states i))
                                                    i (get evolved i)))]
                            (if-let [err (:error res)]
                              {:error (str (color-name i) " stopped at t = "
                                           (.toFixed (:t input) 1) "s: " err)
                               :dead? true}
                              (let [{:keys [error] :as checked} (script/check-row (:value res) k)]
                                (if error
                                  (assoc checked :error (str (color-name i) ": " error))
                                  checked))))))
                      (range k) fs)
        rows    (mapv :row outs)
        dead    (keep-indexed (fn [i o] (when (:dead? o) i)) outs)]
    (swap! !rt (fn [rt]
                 (-> rt
                     (assoc :states (mapv (fn [o s] (if (contains? o :state) (:state o) s))
                                          outs states))
                     (update :fs #(reduce (fn [fs i] (assoc fs i nil)) % dead))
                     (update :dead into (keep #(when (:dead? %) (:error %)) outs)))))
    (if (some some? rows)
      (do (sim/shift-matrix! world (script/assemble (:matrix rs) rows))
          (swap! !rt assoc :shifted? true))
      (restore-matrix! world rs))
    (set-status! {:status   :running
                  :warnings (vec (concat (:dead @!rt)
                                         (keep #(when-not (:dead? %) (:error %)) outs)))})))

(defn run-due!
  "Advance the script's clock by `sim-dt` and call it if it's due."
  [world rs sim-dt]
  (when-let [f (:f @!rt)]
    (let [{:keys [t since state]} (swap! !rt #(-> % (update :t + sim-dt) (update :since + sim-dt)))
          every (:every (rules/script-layer rs) 0.1)]
      (when (>= since every)
        (swap! !rt assoc :since 0.0)
        (let [input  (script/input rs (sim/type-counts world) t
                                   (if (js/isFinite since) since 0.0) state)
              result (when-not (= f ::per-color) (call-safely f input))]
          (cond
            (= f ::per-color)
            (run-per-color! world rs input)

            (:error result)
            (do (restore-matrix! world rs)
                (swap! !rt assoc :f nil :out {})
                (set-status! {:status  :error
                              :message (str "The function stopped with an error at t = "
                                            (.toFixed t 1) "s: " (:error result))}))
            :else
            (let [{:keys [out errors]} (script/check-output (:value result) (count (:colors rs)))]
              (if-let [m (:matrix out)]
                (do (sim/shift-matrix! world m)
                    (swap! !rt assoc :shifted? true))
                (restore-matrix! world rs))
              (swap! !rt assoc :out (dissoc out :matrix :state) :state (:state out))
              (set-status! {:status :running :warnings errors}))))))))

(defn effective-rules
  "The rule map with the script's latest output laid over it."
  [rs]
  (if (running?)
    (script/apply-to-rules rs (:out @!rt))
    rs))

(defn clock
  "Seconds since the script started, or nil when it isn't running."
  []
  (when (running?) (:t @!rt)))

(defn output
  "The settings (other than the matrix) that the script's last call
  returned and that are in effect now: any of :physics, :table, :rate and
  :spontaneous. Empty when it isn't running or changed none."
  []
  (if (running?) (or (:out @!rt) {}) {}))
