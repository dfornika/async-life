(ns dfornika.async-life.sound
  "What the world sounds like, as plain numbers, so it can be tested
  without a browser. `dfornika.async-life.audio` turns these into Web Audio
  nodes.

  The sound is a soft, randomised sequencer driven by colour changes.
  Every particle that changes colour (by transmutation or a spontaneous
  switch) adds to that colour's pending count. On each step of a slow
  pulse, a colour with changes pending may ring one note: its own step of
  a major pentatonic scale, sometimes an octave up, panned to where the
  changes happened, in that colour's own timbre. Pending counts fade from
  step to step, so the music follows what's happening now. A still world
  is silent; a busy one plinks along.")

(def base-freq
  "The lowest colour's tone, in Hz (A3)."
  220.0)

(def ^:private pentatonic
  "Semitones above the root of each step of a major pentatonic scale."
  [0 2 4 7 9])

(defn freq
  "The tone of colour `i`: step `i` of the pentatonic scale from
  `base-freq`, climbing into the next octave after five colours."
  [i]
  (let [octave (quot i 5)
        semis  (+ (* 12 octave) (nth pentatonic (mod i 5)))]
    (* base-freq (js/Math.pow 2 (/ semis 12)))))

(defn clamp [x lo hi] (-> x (max lo) (min hi)))

(defn pan
  "Stereo position (-0.8 left .. 0.8 right) for a colour whose particles
  sit, on average, at fraction `x` (0..1) across the world."
  [x]
  (if (and (number? x) (js/isFinite x))
    (clamp (* 1.6 (- x 0.5)) -0.8 0.8)
    0.0))

(def step-seconds
  "Time between steps of the pulse: eighth notes at 96 beats a minute."
  (/ 60 96 2))

(def max-notes
  "Notes started at most per step."
  2)

(def fade
  "How much of each colour's pending count is left after a step."
  0.6)

(def max-pending
  "Pending changes kept per colour, so a burst doesn't ring for long."
  12.0)

(defn add-changes
  "Add `changes` (from `sim/take-changes!`: per colour nil or {:n :x}) to
  `pending` (per colour {:n :x}, :x a running mean). A different number
  of colours starts over."
  [pending changes]
  (let [k       (count changes)
        pending (if (= k (count pending)) pending (vec (repeat k {:n 0 :x 0.5})))]
    (mapv (fn [{pn :n px :x :as p} c]
            (if-let [{cn :n cx :x} c]
              (let [n (+ pn cn)]
                {:n (min max-pending n) :x (/ (+ (* pn px) (* cn cx)) n)})
              p))
          pending changes)))

(defn- pick
  "Index picked from `weights` with probability proportional to its
  weight, given a uniform `r` in [0, 1)."
  [weights r]
  (let [total (reduce + weights)]
    (loop [i 0 acc 0.0]
      (let [acc (+ acc (nth weights i))]
        (if (or (< (* r total) acc) (= i (dec (count weights))))
          i
          (recur (inc i) acc))))))

(defn step
  "One step of the pulse. `rand` gives uniform numbers in [0, 1). Rings
  up to `max-notes` notes, more likely the more changes are pending: a
  colour with pending count n plays with chance 1 - e^-n, and each note
  uses up one of its count. Then every pending count fades. Returns
  {:notes [{:color :octave :x :loudness}] :pending pending'}."
  [pending rand]
  (let [play (loop [pending pending notes [] tries max-notes]
               (let [played  (set (map :color notes))
                     ;; one note per colour per step
                     weights (vec (map-indexed (fn [i p] (if (played i) 0 (:n p))) pending))
                     total   (reduce + 0 weights)]
                 (if (or (zero? tries) (< total 0.5))
                   [pending notes]
                   (let [i (pick weights (rand))
                         n (:n (nth pending i))]
                     (if (< (rand) (- 1 (js/Math.exp (- n))))
                       (recur (update-in pending [i :n] #(max 0 (dec %)))
                              (conj notes {:color    i
                                           :octave   (if (< (rand) 0.25) 1 0)
                                           :x        (:x (nth pending i))
                                           :loudness (clamp (+ 0.45 (* 0.12 (js/Math.log2 (+ 1 n)))) 0 1)})
                              (dec tries))
                       [pending notes])))))
        [pending notes] play]
    {:notes   notes
     :pending (mapv #(update % :n * fade) pending)}))

(defn voice
  "The timbre of colour `i`: an oscillator wave, how long the note rings
  (seconds), and how loud a bell-like overtone is (0 for none). The
  colours cycle through five voices."
  [i]
  (nth [{:wave "sine"     :decay 1.1 :bell 0.25}
        {:wave "triangle" :decay 0.6 :bell 0}
        {:wave "sine"     :decay 0.45 :bell 0}
        {:wave "triangle" :decay 1.4 :bell 0.15}
        {:wave "sine"     :decay 0.8 :bell 0.4}]
       (mod i 5)))
