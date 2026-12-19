(ns dfornika.async-life.audio
  "Plays the world through Web Audio, as `dfornika.async-life.sound`
  describes: soft notes on a slow pulse whenever particles change colour.
  Silent and costs nothing until sound is turned on. Browsers only start
  audio after a click or key press, so `start!` is called from one; when
  sound was left on from last time, the first click or key on the page
  starts it.

  `update!`, called a few times a second, collects the colour changes and
  schedules the pulse's next steps a little ahead on the audio clock, so
  the timing stays steady whatever the frame rate. Each note is a short
  oscillator (plus an overtone for some colours) with its own envelope
  and stereo pan, into a master gain and a compressor."
  (:require [reagent.core :as r]
            [dfornika.async-life.sound :as sound]
            [dfornika.async-life.sim :as sim]))

;; For the UI: :off, :waiting (on, but no click or key yet), :playing, or
;; :unsupported.
(defonce !status (r/atom :off))

;; {:ctx :master :pending per-colour changes waiting to be played (see
;;  `sound/add-changes`) :next-step audio time of the pulse's next step
;;  :last-call audio time of the last `update!` :flush? drop the changes
;;  made while sound was off :level volume 0..1}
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

(defn- build! []
  (let [Ctx (or (.-AudioContext js/window) (.-webkitAudioContext js/window))]
    (if-not Ctx
      (do (reset! !status :unsupported) nil)
      (let [^js ctx (Ctx.)
            comp    (.createDynamicsCompressor ctx)
            master  (.createGain ctx)]
        (set! (.. master -gain -value) 0)
        (.connect master comp)
        (.connect comp (.-destination ctx))
        (reset! !a {:ctx ctx :master master :pending [] :beat {:index 0}
                    :next-step nil :level 0})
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
        (swap! !a assoc :flush? true)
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

(defn- note!
  "Ring one note at audio time `t`."
  [t {:keys [color octave x loudness]}]
  (let [{:keys [^js ctx master]} @!a
        {:keys [wave decay bell]} (sound/voice color)
        f      (* (sound/freq color) (if (pos? octave) 2 1))
        env    (.createGain ctx)
        pan    (when (.-createStereoPanner ctx) (.createStereoPanner ctx))
        out    (or pan env)
        peak   (* 0.22 loudness)
        oscs   (cond-> [[wave f 1.0]]
                 (pos? bell) (conj ["sine" (* f 2.76) bell]))]
    (.setValueAtTime (.-gain env) 0 t)
    (.linearRampToValueAtTime (.-gain env) peak (+ t 0.008))
    (.exponentialRampToValueAtTime (.-gain env) 0.0001 (+ t decay))
    (when pan
      (set! (.. pan -pan -value) (sound/pan x))
      (.connect env pan))
    (.connect out master)
    (doseq [[w freq level] oscs]
      (let [osc  (.createOscillator ctx)
            gain (.createGain ctx)]
        (set! (.-type osc) w)
        (set! (.. osc -frequency -value) freq)
        (set! (.. gain -gain -value) level)
        (.connect osc gain)
        (.connect gain env)
        (.start osc t)
        (.stop osc (+ t decay 0.05))
        (set! (.-onended osc) #(.disconnect gain))))
    (js/setTimeout #(do (.disconnect env) (when pan (.disconnect pan)))
                   (* 1000 (+ (- t (now ctx)) decay 0.2)))))

(def ^:private lookahead
  "Seconds of steps scheduled ahead of the audio clock."
  0.25)

(defn update!
  "Collect the colour changes since the last call and schedule the
  pulse's steps up to `lookahead` ahead, with `groove` (0..1, see
  `sound/feel`). `running?` false (paused) lets the pending changes fade
  without playing. `tone-of` maps a particle type to the colour it's
  showing, whose tone it plays."
  [world running? groove tone-of]
  (when (and world (= :playing @!status) (running-ctx?))
    (let [{:keys [^js ctx pending beat next-step last-call flush?]} @!a
          changes (sim/take-changes! world)
          pending (if (and changes (not flush?)) (sound/add-changes pending changes) pending)
          t-now   (now ctx)
          ;; schedule far enough ahead to cover the gap to the next call,
          ;; which grows when the frame rate drops
          ahead   (max lookahead (* 1.5 (- t-now (or last-call t-now))))
          ;; after a long gap (a hidden tab), start again from now
          start   (if (and next-step (> next-step (- t-now 0.05))) next-step (+ t-now 0.05))]
      (swap! !a assoc :flush? false :last-call t-now)
      (loop [t start pending pending beat (or beat {:index 0})]
        (if (< t (+ t-now (min ahead 2)))
          (let [{:keys [notes pending beat]} (sound/groove-step pending beat groove rand)]
            (when running?
              (doseq [{:keys [delay color] :as note} notes]
                (note! (+ t (or delay 0)) (assoc note :color (tone-of color)))))
            (recur (+ t sound/step-seconds) pending beat))
          (swap! !a assoc :pending pending :beat beat :next-step t))))))
