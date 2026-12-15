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

;; {:code the code being run, :f the compiled function, :t simulated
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

(defn- start! [code]
  (reset! !rt {:code code})
  (set-status! {:status :loading})
  (let [go (fn [compile]
             ;; skip if the code changed again while the module loaded
             (when (= code (:code @!rt))
               (let [{:keys [f error]} (compile code)]
                 (if f
                   (do (swap! !rt assoc :f f :t 0.0 :since js/Infinity :out {})
                       (set-status! {:status :running}))
                   (set-status! {:status :error :message error})))))]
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
  (let [code (:code (rules/script-layer rs))]
    (when (not= code (:code @!rt))
      (restore-matrix! world rs)
      (if code
        (start! code)
        (do (reset! !rt {})
            (set-status! {:status :off}))))))

(defn restart!
  "Run the script again from t = 0, with no state."
  []
  (swap! !rt assoc :code ::restart))

(defn running? [] (some? (:f @!rt)))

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
              result (try {:value (f input)}
                          (catch :default e {:error (or (ex-message e) (str e))}))]
          (if-let [err (:error result)]
            (do (restore-matrix! world rs)
                (swap! !rt assoc :f nil :out {})
                (set-status! {:status  :error
                              :message (str "The function stopped with an error at t = "
                                            (.toFixed t 1) "s: " err)}))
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
