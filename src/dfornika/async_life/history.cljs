(ns dfornika.async-life.history
  "Population over time, for the chart: a rolling list of samples, each the
  number of particles of every colour, and the stacked-area shapes that draw
  them. Pure, so it's tested under node.")

(def max-samples
  "How many samples the chart keeps. At one sample every quarter second of
  simulated time, that's the last 100 seconds."
  400)

(def sample-every
  "Seconds of simulated time between samples."
  0.25)

(defn add-sample
  "Add `counts` (particles per colour) to `samples`, dropping the oldest past
  `max-samples`. A different number of colours starts over, since the old
  samples no longer line up."
  [samples counts]
  (let [samples (if (and (seq samples) (not= (count (peek samples)) (count counts)))
                  []
                  samples)
        samples (conj samples (vec counts))]
    (if (> (count samples) max-samples)
      (subvec samples (- (count samples) max-samples))
      samples)))

(defn- fmt [x] (.toFixed x 1))

(defn stacked-areas
  "One SVG path per colour, stacking each colour's share of the particles
  from the bottom, on a `w`×`h` box. Samples fill the box from the left at a
  fixed spacing for `max-samples`, so the chart scrolls once it's full."
  [samples w h]
  (let [n (count samples)]
    (if (< n 2)
      []
      (let [k      (count (first samples))
            dx     (/ w (dec max-samples))
            ;; x of each sample, the newest at the right edge once full
            x0     (if (< n max-samples) 0.0 (- w (* dx (dec n))))
            xs     (mapv #(+ x0 (* dx %)) (range n))
            ;; cumulative shares per sample: (k+1) boundaries from 0 to 1
            bounds (mapv (fn [counts]
                           (let [total (reduce + counts)]
                             (if (pos? total)
                               (vec (reductions + 0.0 (map #(/ % total) counts)))
                               (vec (repeat (inc k) 0.0)))))
                         samples)
            y      (fn [share] (* h (- 1.0 share)))]
        (vec
         (for [c (range k)]
           (let [top    (map (fn [x b] (str (fmt x) "," (fmt (y (b (inc c)))))) xs bounds)
                 bottom (map (fn [x b] (str (fmt x) "," (fmt (y (b c)))))
                             (rseq xs) (rseq bounds))]
             (str "M" (first top)
                  (apply str (map #(str "L" %) (rest top)))
                  (apply str (map #(str "L" %) bottom))
                  "Z"))))))))

(defn extinct
  "Colours with no particles in the newest sample."
  [samples]
  (when-let [last-counts (peek samples)]
    (set (keep-indexed (fn [i n] (when (zero? n) i)) last-counts))))
