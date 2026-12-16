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
  is silent; a busy one plinks along.

  The groove (0 straight .. 1 loose) keeps the pulse from sounding
  mechanical: off-beats swing late, every note drifts a little in time,
  some steps rest and let the notes pile onto the next one, a note now and
  then rings twice, and an accent pattern that changes from bar to bar
  makes some steps louder and likelier to play.")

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

;; ---------------------------------------------------------------------------
;; Groove

(def default-groove 0.5)

(def bar-steps
  "Steps in a bar: the accent pattern repeats over this many."
  8)

(def accent-patterns
  "Accented steps (1) in a bar of eighth notes. A new one is picked for
  each bar, so the stress moves around: straight, a few syncopated ones
  (3+3+2 and friends) and some sparse ones."
  [[1 0 0 0 1 0 0 0]
   [1 0 0 1 0 0 1 0]
   [1 0 0 1 0 0 0 1]
   [0 0 1 0 0 1 0 1]
   [1 0 1 0 0 1 0 0]
   [0 1 0 0 1 0 1 0]
   [1 0 0 0 0 0 1 0]])

(defn feel
  "How step number `index` of the pulse lands, for a `groove` 0..1.
  `pattern` is the bar's accent pattern (nil picks one); `rand` gives
  uniform numbers in [0, 1). Returns
  {:offset seconds late (or early) :rest? :accent loudness factor
   :pattern for the next step}.
  Groove 0 is a straight, even pulse with no rests."
  [{:keys [index pattern]} groove rand]
  (let [g       (clamp (or groove 0) 0 1)
        pos     (mod index bar-steps)
        pattern (if (or (nil? pattern) (zero? pos))
                  (nth accent-patterns (min (dec (count accent-patterns))
                                            (js/Math.floor (* (rand) (count accent-patterns)))))
                  pattern)
        accent? (= 1 (nth pattern pos))
        ;; off-beats late: up to a triplet feel (a third of a step)
        swing   (if (odd? index) (* g 0.33 step-seconds) 0)
        jitter  (* g 0.03 (- (* 2 (rand)) 1))
        rest?   (and (not accent?) (< (rand) (* g 0.3)))]
    {:offset  (max (- (* 0.5 step-seconds)) (+ swing jitter))
     :rest?   rest?
     :accent  (+ 1 (* g (if accent? 0.35 -0.2)))
     :pattern pattern}))

(defn decorate
  "Apply a step's `feel` to its `notes`: accent the loudness, add each
  note a few milliseconds of its own drift, and now and then (more with
  more groove) ring a note twice, the echo half a step later and softer.
  Notes get :delay, seconds after the step's own time."
  [notes {:keys [offset accent]} groove rand]
  (let [g (clamp (or groove 0) 0 1)]
    (into []
          (mapcat (fn [{:keys [loudness] :as note}]
                    (let [delay (max 0 (+ offset (* g 0.012 (rand))))
                          note  (assoc note
                                       :delay delay
                                       :loudness (clamp (* loudness accent) 0 1))]
                      (if (< (rand) (* g 0.15))
                        [note (assoc note
                                     :delay (+ delay (* 0.5 step-seconds))
                                     :loudness (* 0.55 (:loudness note)))]
                        [note]))))
          notes)))

(defn groove-step
  "One step of the pulse with the groove: `beat` is {:index :pattern}
  (start with {:index 0}). On a rest nothing plays and the pending notes
  wait, unfaded, for the next step. Returns {:notes (with :delay)
  :pending :beat}."
  [pending beat groove rand]
  (let [{:keys [rest? pattern] :as f} (feel beat groove rand)
        beat' {:index (inc (:index beat 0)) :pattern pattern}]
    (if rest?
      {:notes [] :pending pending :beat beat'}
      (let [{:keys [notes pending]} (step pending rand)]
        {:notes   (decorate notes f groove rand)
         :pending pending
         :beat    beat'}))))
