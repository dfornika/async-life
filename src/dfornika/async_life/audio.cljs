(ns dfornika.async-life.audio
  "Plays the world through Web Audio, as `dfornika.async-life.sound`
  describes. Silent and costs nothing until sound is turned on. Browsers
  only start audio after a click or key press, so `start!` is called from
  one; when sound was left on from last time, the first click or key on
  the page starts it.

  The graph: one oscillator per colour (gain, then stereo pan) into a soft
  low-pass, a two-oscillator drone through its own low-pass, and short
  chimes, all into a master gain and a compressor. `update!` sets their
  levels a few times a second; Web Audio glides between the values."
  (:require [reagent.core :as r]
            [dfornika.async-life.sound :as sound]
            [dfornika.async-life.sim :as sim]))

;; For the UI: :off, :waiting (on, but no click or key yet), :playing, or
;; :unsupported.
(defonce !status (r/atom :off))

;; {:ctx :master :bus :tones [{:osc :gain :pan}] :drone {:filter :gain}
;;  :counts last counts :chimed {colour time} :level volume 0..1}
(defonce ^:private !a (atom nil))

(def ^:private master-scale
  "The master gain at full volume: everything stays quiet."
  0.3)

(def ^:private glide
  "Seconds Web Audio takes to drift most of the way to a new level."
  0.25)

(defn- now [^js ctx] (.-currentTime ctx))

(defn- set-param!
  "Glide an AudioParam to `v`."
  [^js param v ^js ctx]
  (.setTargetAtTime param v (now ctx) glide))

(defn- make-tone [^js ctx ^js bus i]
  (let [osc  (.createOscillator ctx)
        gain (.createGain ctx)
        pan  (when (.-createStereoPanner ctx) (.createStereoPanner ctx))]
    (set! (.-type osc) "triangle")
    (set! (.. osc -frequency -value) (sound/freq i))
    (set! (.. gain -gain -value) 0)
    (.connect osc gain)
    (if pan
      (do (.connect gain pan) (.connect pan bus))
      (.connect gain bus))
    (.start osc)
    {:osc osc :gain gain :pan pan}))

(defn- stop-tone! [{:keys [^js osc ^js gain ^js pan]}]
  (try (.stop osc) (catch :default _ nil))
  (.disconnect osc)
  (.disconnect gain)
  (when pan (.disconnect pan)))

(defn- set-tones!
  "Make sure there's one tone per colour, `k` of them."
  [k]
  (let [{:keys [ctx bus tones]} @!a]
    (when (not= k (count tones))
      (run! stop-tone! tones)
      (swap! !a assoc
             :tones (mapv #(make-tone ctx bus %) (range k))
             :counts nil
             :chimed {}))))

(defn- make-drone [^js ctx ^js master]
  (let [filter (.createBiquadFilter ctx)
        gain   (.createGain ctx)]
    (set! (.-type filter) "lowpass")
    (set! (.. filter -frequency -value) 180)
    (set! (.. filter -Q -value) 3)
    (set! (.. gain -gain -value) 0)
    (doseq [f [55.0 55.3 82.5]]
      (let [osc (.createOscillator ctx)]
        (set! (.-type osc) "sawtooth")
        (set! (.. osc -frequency -value) f)
        (.connect osc filter)
        (.start osc)))
    (.connect filter gain)
    (.connect gain master)
    {:filter filter :gain gain}))

(defn- build! []
  (let [Ctx (or (.-AudioContext js/window) (.-webkitAudioContext js/window))]
    (if-not Ctx
      (do (reset! !status :unsupported) nil)
      (let [^js ctx (Ctx.)
            comp    (.createDynamicsCompressor ctx)
            master  (.createGain ctx)
            bus     (.createBiquadFilter ctx)
            bus-out (.createGain ctx)]
        (set! (.. master -gain -value) 0)
        (.connect master comp)
        (.connect comp (.-destination ctx))
        ;; the colour tones share one soft low-pass, which takes the edge
        ;; off the triangle waves
        (set! (.-type bus) "lowpass")
        (set! (.. bus -frequency -value) 1400)
        (set! (.. bus-out -gain -value) 1)
        (.connect bus bus-out)
        (.connect bus-out master)
        (reset! !a {:ctx ctx :master master :bus bus :tones []
                    :drone (make-drone ctx master) :chimed {} :level 0})
        ctx))))

(defn- running-ctx? []
  (when-let [^js ctx (:ctx @!a)]
    (= "running" (.-state ctx))))

(defn- refresh-status! [on?]
  (reset! !status (cond (= :unsupported @!status) :unsupported
                        (not on?)                 :off
                        (running-ctx?)            :playing
                        :else                     :waiting)))

(defn set-volume!
  "Set the volume, 0..1. Glides, so a slider drag doesn't click."
  [v]
  (let [{:keys [ctx master]} @!a]
    (when ctx
      (swap! !a assoc :level v)
      (set-param! (.-gain ^js master) (* master-scale v) ctx))))

(defn start!
  "Turn sound on at `volume`. Call from a click or key press: that's when
  browsers allow audio to start."
  [volume]
  (when-not (= :unsupported @!status)
    (let [^js ctx (or (:ctx @!a) (build!))]
      (when ctx
        (-> (.resume ctx)
            (.then #(refresh-status! true))
            (.catch #(refresh-status! true)))
        (set-volume! volume)
        (refresh-status! true)))))

(defn stop!
  "Fade the sound out. The audio graph stays, suspended, for next time."
  []
  (let [{:keys [^js ctx master]} @!a]
    (when ctx
      (set-param! (.-gain ^js master) 0 ctx)
      (js/setTimeout #(when (= :off @!status) (.suspend ctx)) 600)))
  (when-not (= :unsupported @!status)
    (reset! !status :off)))

(defn- chime! [i loudness]
  (let [{:keys [^js ctx master]} @!a
        t    (now ctx)
        osc  (.createOscillator ctx)
        gain (.createGain ctx)]
    (set! (.-type osc) "sine")
    (set! (.. osc -frequency -value) (* 2 (sound/freq i)))
    (set! (.. gain -gain -value) 0)
    (.setValueAtTime (.-gain gain) 0 t)
    (.linearRampToValueAtTime (.-gain gain) (* 0.12 loudness) (+ t 0.01))
    (.exponentialRampToValueAtTime (.-gain gain) 0.0001 (+ t 0.9))
    (.connect osc gain)
    (.connect gain master)
    (.start osc t)
    (.stop osc (+ t 1.0))
    (set! (.-onended osc) #(.disconnect gain))))

(defn- world-summary
  "Counts per type, mean speed, and where each type sits across the world
  (0..1, a circular mean, since the world wraps)."
  [world]
  (let [{:keys [n k types xs vxs vys]} world
        w      (sim/width world)
        counts (js/Int32Array. k)
        cx     (js/Float64Array. k)
        sx     (js/Float64Array. k)
        tau    (* 2 js/Math.PI)]
    (loop [i 0 speed 0.0]
      (if (< i n)
        (let [t (aget types i)
              a (* tau (/ (aget xs i) w))]
          (aset counts t (inc (aget counts t)))
          (aset cx t (+ (aget cx t) (js/Math.cos a)))
          (aset sx t (+ (aget sx t) (js/Math.sin a)))
          (recur (inc i) (+ speed (js/Math.hypot (aget vxs i) (aget vys i)))))
        {:counts (vec (array-seq counts))
         :speed  (if (pos? n) (/ speed n) 0.0)
         :xs     (mapv (fn [t]
                         (when (pos? (aget counts t))
                           (let [a (js/Math.atan2 (aget sx t) (aget cx t))]
                             (/ (mod a tau) tau))))
                       (range k))}))))

(defn update!
  "Set the sound from the world. Call a few times a second. `running?`
  false (paused) lets the tones and drone fade and stops the chimes."
  [world running?]
  (when (and world (= :playing @!status) (running-ctx?))
    (let [{:keys [ctx drone]} @!a
          {:keys [counts speed xs]} (world-summary world)
          k     (count counts)
          total (max 1 (reduce + counts))]
      (set-tones! k)
      (doseq [[i {:keys [gain pan]}] (map-indexed vector (:tones @!a))]
        (set-param! (.-gain ^js gain)
                    (if running? (sound/tone-gain (/ (nth counts i) total)) 0)
                    ctx)
        (when pan
          (set-param! (.-pan ^js pan) (sound/pan (nth xs i)) ctx)))
      (set-param! (.-frequency ^js (:filter drone)) (sound/drone-cutoff speed) ctx)
      (set-param! (.-gain ^js (:gain drone)) (if running? 0.05 0) ctx)
      (when-let [before (:counts @!a)]
        (when running?
          (let [{:keys [chimes last]} (sound/chimes before counts (now ctx) (:chimed @!a))]
            (swap! !a assoc :chimed last)
            (doseq [[i loudness] chimes] (chime! i loudness)))))
      (swap! !a assoc :counts counts))))
