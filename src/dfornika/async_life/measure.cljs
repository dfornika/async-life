(ns dfornika.async-life.measure
  "Readings of a world, for scripts and experiments that look at what the
  particles are doing rather than draw them: how many of each colour, how
  fast they move, and the clusters they form. Plain functions of a world
  (see `dfornika.async-life.sim`), with no page or npm deps, so they run
  in the page (`dfornika.async-life.control`) and under node
  (`dfornika.async-life.lab`) alike."
  (:require [dfornika.async-life.sim :as sim]))

(defn mean-speed
  "Mean particle speed, in world units per second."
  [world]
  (let [{:keys [n vxs vys]} world]
    (if (zero? n)
      0.0
      (loop [i 0 s 0.0]
        (if (< i n)
          (let [vx (aget vxs i) vy (aget vys i)]
            (recur (inc i) (+ s (js/Math.sqrt (+ (* vx vx) (* vy vy))))))
          (/ s n))))))

(defn- root
  "The union-find root of `i`, halving the path as it goes."
  [^js parent i]
  (loop [i i]
    (let [p (aget parent i)]
      (if (== p i)
        i
        (let [gp (aget parent p)]
          (aset parent i gp)
          (recur gp))))))

(defn cluster-ids
  "For each particle, the index of a particle standing for its cluster:
  particles closer than `link` (world units) are in the same one, and so
  is everything joined to them by a chain of such links. On the torus, so
  clusters carry on across the edges."
  [world link]
  (let [{:keys [n xs ys]} world
        w      (sim/width world)
        h      (sim/height world)
        ;; a grid of squares at least `link` across, so links only reach
        ;; the next square over
        gx     (max 1 (js/Math.floor (/ w link)))
        gy     (max 1 (js/Math.floor (/ h link)))
        cell   (fn [i] (+ (* gx (min (dec gy) (js/Math.floor (* gy (/ (aget ys i) h)))))
                          (min (dec gx) (js/Math.floor (* gx (/ (aget xs i) w))))))
        ;; counting sort of the particles by square
        starts (js/Int32Array. (inc (* gx gy)))
        order  (js/Int32Array. n)
        cells  (js/Int32Array. n)
        parent (js/Int32Array. n)
        link2  (* link link)]
    (dotimes [i n]
      (let [c (cell i)]
        (aset cells i c)
        (aset starts (inc c) (inc (aget starts (inc c))))
        (aset parent i i)))
    (dotimes [c (* gx gy)]
      (aset starts (inc c) (+ (aget starts (inc c)) (aget starts c))))
    (let [fill (js/Int32Array. (* gx gy))]
      (dotimes [i n]
        (let [c (aget cells i)]
          (aset order (+ (aget starts c) (aget fill c)) i)
          (aset fill c (inc (aget fill c))))))
    (dotimes [i n]
      (let [c  (aget cells i)
            cx (mod c gx)
            cy (quot c gx)
            xi (aget xs i)
            yi (aget ys i)]
        (doseq [nc (distinct (for [dy [-1 0 1] dx [-1 0 1]]
                               (+ (* gx (mod (+ cy dy) gy)) (mod (+ cx dx) gx))))]
          (loop [s (aget starts nc)]
            (when (< s (aget starts (inc nc)))
              (let [j (aget order s)]
                (when (< i j)
                  (let [rx (sim/wrap-delta (- (aget xs j) xi) w)
                        ry (sim/wrap-delta (- (aget ys j) yi) h)]
                    (when (< (+ (* rx rx) (* ry ry)) link2)
                      (let [a (root parent i) b (root parent j)]
                        (when-not (== a b) (aset parent a b)))))))
              (recur (inc s)))))))
    ;; point every particle straight at its root (halving alone leaves
    ;; some a step short)
    (dotimes [i n] (aset parent i (root parent i)))
    parent))

(defn default-link
  "How close two particles must be to count as holding together, for the
  simulation parameters `params` (rules/sim-params) and `n` particles: half
  the distance inside which everything repels (beta times r-max), about
  how far apart particles in a clump sit, but no more than a scatter of
  `n` particles at random would have about one neighbour within (more
  particles sit closer together by chance). A random scatter then reads
  as about 10% clumped, and anything that has formed as 60% and up."
  [{:keys [r-max beta]} n]
  (min (* 0.5 beta r-max)
       ;; n·π·link² ≈ 1 on a world of area 1
       (/ 0.58 (js/Math.sqrt (max 1 n)))))

(defn clusters
  "The clusters of at least `min-size` particles, biggest first, each
  {:size :types (particles of each colour)}. `link` is in world units, by
  default `default-link` for `params`."
  ([world params] (clusters world params {}))
  ([world params {:keys [link min-size] :or {min-size 5}}]
   (let [{:keys [n k types]} world
         ids (cluster-ids world (or link (default-link params n)))
         by  (group-by #(aget ids %) (range n))]
     (->> (vals by)
          (filter #(>= (count %) min-size))
          (map (fn [members]
                 {:size  (count members)
                  :types (let [c (vec (repeat k 0))]
                           (reduce #(update %1 (aget types %2) inc) c members))}))
          (sort-by (comp - :size))
          vec))))

(defn reading
  "Everything at once: counts per colour, mean speed, and cluster figures
  (how many, the biggest few, and the share of particles in one)."
  [world params]
  (let [cs (clusters world params)
        n  (:n world)]
    {:n        n
     :counts   (sim/type-counts world)
     :speed    (mean-speed world)
     :clusters (count cs)
     :biggest  (mapv :size (take 5 cs))
     :clumped  (if (pos? n) (/ (reduce + (map :size cs)) n) 0.0)}))
