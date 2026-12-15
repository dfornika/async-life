(ns dfornika.async-life.sound
  "What the world sounds like, as plain numbers, so it can be tested
  without a browser. `dfornika.async-life.audio` turns these into Web Audio
  nodes.

  - Each colour hums a soft tone on a major pentatonic scale, louder the
    bigger its share of the particles, silent once it dies out, panned to
    where its particles are on the screen.
  - A low drone underneath gets brighter as the particles move faster.
  - A colour that gains particles (by conversion, a spontaneous switch or
    the Add brush) rings a short chime an octave above its tone. Chimes are
    rate-limited, so a burst of conversions stays a sprinkle.")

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

(def tone-level
  "How loud all the colour tones are together, before the master volume."
  0.5)

(defn tone-gain
  "The volume of a colour with `share` (0..1) of the particles. Grows with
  the share, so the colours that dominate dominate the sound too, and is
  zero for a colour with none left, so extinctions and comebacks are
  heard. The gains of all colours add up to at most `tone-level`."
  [share]
  (if (pos? share)
    (* tone-level (clamp share 0 1))
    0.0))

(defn drone-cutoff
  "Low-pass cutoff in Hz for the drone, from the particles' average speed
  (world units per second). Doubles for each doubling of speed above
  0.02, from 180 Hz up to about 2 kHz."
  [speed]
  (let [octaves (clamp (/ (js/Math.log (/ (max speed 1e-6) 0.02)) (js/Math.log 2)) 0 3.5)]
    (* 180.0 (js/Math.pow 2 octaves))))

(defn pan
  "Stereo position (-0.8 left .. 0.8 right) for a colour whose particles
  sit, on average, at fraction `x` (0..1) across the world."
  [x]
  (if (and (number? x) (js/isFinite x))
    (clamp (* 1.6 (- x 0.5)) -0.8 0.8)
    0.0))

(def chime-gap
  "Seconds before the same colour may chime again."
  0.6)

(def max-chimes
  "Chimes started at most per update."
  2)

(defn chimes
  "Which colours chime now. `before` and `after` are particle counts per
  colour; `now` is the time in seconds; `last` maps colour to the time it
  last chimed. Colours that gained particles chime, biggest gain first, at
  most `max-chimes` of them and none within `chime-gap` of its last chime.
  Each chime's loudness (0..1) grows with the gain. Returns
  {:chimes [[colour loudness] ...] :last updated-last}. Counts of
  different lengths (the colours changed) mean no chimes."
  [before after now last]
  (if (not= (count before) (count after))
    {:chimes [] :last {}}
    (let [gains  (->> (map - after before)
                      (map-indexed vector)
                      (filter (fn [[i g]] (and (pos? g)
                                               (>= (- now (get last i js/-Infinity)) chime-gap))))
                      (sort-by (comp - second))
                      (take max-chimes))
          picked (mapv (fn [[i g]] [i (clamp (/ (js/Math.sqrt g) 5) 0.15 1)]) gains)]
      {:chimes picked
       :last   (reduce (fn [m [i]] (assoc m i now)) last picked)})))
