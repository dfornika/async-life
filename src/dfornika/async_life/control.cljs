(ns dfornika.async-life.control
  "A handle on the running page for programs: `window.asyncLife`, so a
  script in the browser console, a test driving a browser, or an AI agent
  driving one can read the world and change the rules without clicking
  through the panel. Everything goes through the same paths the panel
  uses (rule maps are validated as the EDN editor validates them), so the
  page stays in step: the matrix, sliders and share link all follow.

  From the console, `asyncLife.help()` lists what it can do.

  `caption` shows a line over the canvas, so whoever is watching can see
  what a program driving the page is trying."
  (:require [clojure.string :as str]
            [reagent.core :as r]
            [dfornika.async-life.measure :as measure]
            [dfornika.async-life.rules :as rules]
            [dfornika.async-life.script-runtime :as script-rt]
            [dfornika.async-life.sim :as sim]
            [dfornika.async-life.state :as state]))

(defonce !caption (r/atom nil))

(def help-text
  "asyncLife: a handle on this page for programs.
  rules()              the rule map, as EDN text
  setRules(edn)        use a whole rule map (EDN text, or a share link);
                       {ok, errors, warnings}, and nothing changes on errors
  set(path, value)     one setting, e.g. set('physics.reach', 0.12) or
                       set(['matrix', 0, 1], -0.5); {ok, errors}
  read()               what the particles are doing now: counts per colour,
                       mean particle speed, clusters, the share clumped,
                       and the biggest clusters; plus running, simSpeed
                       (the clock's, as speed(v) sets it) and fps
  particles()          {w, h, xs, ys, types}: every particle's place
  pause(), play()      stop or start the clock
  speed(v)             0 (still) to 4
  step(n)              n steps now, paused or not; returns seconds passed
  respawn()            a fresh scatter of particles, same rules
  caption(text, ms)    a line over the canvas for whoever's watching (null
                       clears it; it fades after ms, 6000 by default)")

(defn- result [ok errors warnings]
  (clj->js (cond-> {:ok ok}
             (seq errors) (assoc :errors (vec errors))
             (seq warnings) (assoc :warnings (vec warnings)))))

(defn- use-rules!
  "Validate rule map `rs` and use it if it's sound. -> {ok errors warnings}"
  [rs]
  (let [{:keys [errors warnings] valid :rules} (rules/validate rs)]
    (when (empty? errors)
      (state/set-rules! valid)
      (state/revert-text!))
    (result (empty? errors) errors warnings)))

(defn- rules-text
  "EDN text from `s`, which may be EDN or a share link (#rules=...)."
  [s]
  (if-let [i (str/index-of s "#rules=")]
    (js/decodeURIComponent (subs s (+ i (count "#rules="))))
    s))

(defn- path-of
  "A rule-map path from 'physics.reach' or ['matrix', 0, 1]."
  [p]
  (mapv (fn [x] (if (string? x) (if (re-matches #"\d+" x) (js/parseInt x) (keyword x)) x))
        (if (string? p) (str/split p #"\.") (js->clj p))))

(defn- params []
  (rules/sim-params (script-rt/effective-rules (state/current-rules))))

(defn- step! [n]
  (let [world @state/!world
        ps    (params)]
    (if-not world
      0
      (do (dotimes [_ (max 0 (or n 1))] (sim/step! world ps))
          (* (max 0 (or n 1)) (:dt ps))))))

(defn caption!
  "Show `text` over the canvas for `ms` milliseconds (nil clears it)."
  ([text] (caption! text 6000))
  ([text ms]
   (let [c (when text {:text (str text) :id (random-uuid)})]
     (reset! !caption c)
     (when c
       (js/setTimeout #(swap! !caption (fn [now] (if (= (:id now) (:id c)) nil now))) (or ms 6000)))
     nil)))

(defn caption-view
  "The caption, over the bottom of the canvas."
  []
  (when-let [{:keys [text id]} @!caption]
    ^{:key id} [:div.caption {:role "status"} text]))

(defn api []
  #js {:version   1
       :help      (fn [] help-text)
       :rules     (fn [] (rules/format-edn (state/current-rules)))
       :setRules  (fn [text]
                    (let [{:keys [errors warnings] rs :rules} (rules/parse (rules-text (str text)))]
                      (if (seq errors) (result false errors warnings) (use-rules! rs))))
       :set       (fn [p v]
                    (use-rules! (assoc-in (state/current-rules) (path-of p) (js->clj v :keywordize-keys true))))
       :read      (fn []
                    (let [{:keys [running? speed]} @state/app]
                      (clj->js (merge (when-let [w @state/!world] (measure/reading w (params)))
                                      {:running running? :simSpeed speed :fps (:fps @state/stats)}))))
       :particles (fn []
                    (when-let [w @state/!world]
                      (let [n (:n w)]
                        #js {:w (sim/width w) :h (sim/height w)
                             :xs (js/Array.from (.subarray (:xs w) 0 n))
                             :ys (js/Array.from (.subarray (:ys w) 0 n))
                             :types (js/Array.from (.subarray (:types w) 0 n))})))
       :pause     (fn [] (swap! state/app assoc :running? false) nil)
       :play      (fn [] (swap! state/app assoc :running? true) nil)
       :speed     (fn [v] (state/set-speed! v) nil)
       :step      step!
       :respawn   (fn [] (state/respawn!) nil)
       :caption   (fn [text ms] (caption! text ms))})

(defn install!
  "Put the handle on `window.asyncLife`."
  []
  (set! (.-asyncLife js/window) (api)))
