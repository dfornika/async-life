(ns dfornika.async-life.sim
  "Particle-life physics on a torus.

  Every particle has a type (a colour). An attraction matrix says how
  strongly a particle of type i is pulled toward (positive) or pushed
  away from (negative) a particle of type j. Up close, everything repels,
  so particles don't collapse onto each other.

  The world is a w×h rectangle whose edges wrap. Its area is always 1, so
  a rule map behaves the same whatever the shape of the window: `reshape!`
  stretches it to match the canvas without changing particle density.

  The state lives in typed arrays and is updated in place, so the hot loop
  stays allocation-free. This namespace has no rendering or npm deps, so
  it can be tested under node.")

(def default-params
  {:n                  1500  ;; number of particles
   :k                  6     ;; number of types (colours)
   :r-max              0.1   ;; interaction radius, as a fraction of the world
   :beta               0.3   ;; inner radius (fraction of r-max) where repulsion ends
   :friction-half-life 0.04  ;; seconds for velocity to halve
   :force-factor       10.0
   :dt                 0.02})

;; ---------------------------------------------------------------------------
;; Force law

(defn force-kernel
  "Force at normalised distance `r` (0..1, where 1 is r-max) for attraction
  `a` in [-1, 1]. Below `beta` there is universal repulsion; between `beta`
  and 1 a triangular bump peaks at `a` halfway across."
  [r a beta]
  (cond
    (< r beta) (- (/ r beta) 1.0)
    (< r 1.0)  (* a (- 1.0 (/ (js/Math.abs (- (* 2.0 r) 1.0 beta))
                             (- 1.0 beta))))
    :else      0.0))

(defn wrap-delta
  "Shortest signed difference between two coordinates on a torus whose side
  is `len` (default 1)."
  ([d] (- d (js/Math.round d)))
  ([d len] (- d (* len (js/Math.round (/ d len))))))

(defn wrap-pos
  "Wrap a coordinate back into [0, len) (default [0, 1))."
  ([x] (- x (js/Math.floor x)))
  ([x len] (let [p (- x (* len (js/Math.floor (/ x len))))]
             ;; float rounding can land exactly on len
             (if (< p len) p 0.0))))

;; ---------------------------------------------------------------------------
;; Attraction matrices

(defn- rand-unit [] (- (* 2.0 (rand)) 1.0))

(def presets
  "Matrix presets, in the order the UI shows them."
  [[:random    "Random"]
   [:symmetric "Symmetric"]
   [:snakes    "Snakes"]
   [:chase     "Chase"]
   [:clusters  "Clusters"]])

(defn- build-matrix [k f]
  (mapv (fn [i] (mapv (fn [j] (double (f i j))) (range k))) (range k)))

(defn matrix-preset
  "A k×k attraction matrix (vector of vectors) for `preset`."
  [preset k]
  (let [nxt (fn [i] (mod (inc i) k))
        prv (fn [i] (mod (dec i) k))]
    (case preset
      :symmetric (let [m (build-matrix k (fn [_ _] (rand-unit)))]
                   (build-matrix k (fn [i j] (get-in m [(min i j) (max i j)]))))
      :snakes    (build-matrix k (fn [i j] (cond (= i j)       1.0
                                                 (= j (nxt i)) 0.2
                                                 :else         0.0)))
      :chase     (build-matrix k (fn [i j] (cond (= i j)       0.3
                                                 (= j (nxt i)) 0.7
                                                 (= j (prv i)) -0.7
                                                 :else         0.0)))
      :clusters  (build-matrix k (fn [i j] (if (= i j) 1.0 -0.4)))
      (build-matrix k (fn [_ _] (rand-unit))))))

;; ---------------------------------------------------------------------------
;; World

(defn- random-array [n len]
  (let [a (js/Float64Array. n)]
    (dotimes [i n] (aset a i (* len (rand))))
    a))

(def min-aspect 0.25)
(def max-aspect 4.0)

(defn dims
  "World [w h] with area 1 and w/h = `aspect` (clamped to 1:4..4:1)."
  [aspect]
  (let [a (-> aspect (max min-aspect) (min max-aspect))
        s (js/Math.sqrt a)]
    [s (/ 1.0 s)]))

(defn width [world] (aget (:size world) 0))
(defn height [world] (aget (:size world) 1))

(defn make-world
  "A fresh world with `n` particles of `k` random types at random positions,
  shaped for `aspect` (width / height, default 1)."
  ([n k] (make-world n k 1.0))
  ([n k aspect]
   (let [types  (js/Uint8Array. n)
         [w h]  (dims aspect)
         size   (js/Float64Array. 2)]
     (dotimes [i n] (aset types i (rand-int k)))
     (aset size 0 w)
     (aset size 1 h)
     {:n       n
      :k       k
      ;; [w h], in an array so `reshape!` can change it in place
      :size    size
      :xs      (random-array n w)
      :ys      (random-array n h)
      :vxs     (js/Float64Array. n)
      :vys     (js/Float64Array. n)
      :fxs     (js/Float64Array. n)
      :fys     (js/Float64Array. n)
      :types   types
      :cell-of (js/Int32Array. n)
      :order   (js/Int32Array. n)
      :matrix  (js/Float32Array. (* k k))})))

(defn reshape!
  "Stretch the world to `aspect` (width / height), moving every particle
  proportionally. Does nothing when the shape already matches."
  [world aspect]
  (let [{:keys [n xs ys size]} world
        w      (aget size 0)
        h      (aget size 1)
        [w' h'] (dims aspect)]
    (when (> (js/Math.abs (- w w')) 1e-6)
      (let [sx (/ w' w)
            sy (/ h' h)]
        (dotimes [i n]
          (aset xs i (wrap-pos (* sx (aget xs i)) w'))
          (aset ys i (wrap-pos (* sy (aget ys i)) h')))
        (aset size 0 w')
        (aset size 1 h')))
    world))

(defn set-matrix!
  "Copy attraction matrix `m` (vector of vectors) into the world."
  [world m]
  (let [{:keys [k matrix]} world]
    (dotimes [i k]
      (dotimes [j k]
        (aset matrix (+ (* i k) j) (double (get-in m [i j] 0.0)))))
    world))

;; ---------------------------------------------------------------------------
;; Forces

(defn compute-forces-brute!
  "O(n²) reference implementation. Writes un-scaled forces into :fxs/:fys."
  [world {:keys [r-max beta]}]
  (let [{:keys [n k xs ys types matrix fxs fys]} world
        w (width world)
        h (height world)]
    (dotimes [i n]
      (let [xi  (aget xs i)
            yi  (aget ys i)
            row (* k (aget types i))]
        (loop [j 0 fx 0.0 fy 0.0]
          (if (< j n)
            (if (== i j)
              (recur (inc j) fx fy)
              (let [rx (wrap-delta (- (aget xs j) xi) w)
                    ry (wrap-delta (- (aget ys j) yi) h)
                    r  (js/Math.sqrt (+ (* rx rx) (* ry ry)))]
                (if (and (> r 0.0) (< r r-max))
                  (let [f (force-kernel (/ r r-max)
                                        (aget matrix (+ row (aget types j)))
                                        beta)]
                    (recur (inc j) (+ fx (* (/ rx r) f)) (+ fy (* (/ ry r) f))))
                  (recur (inc j) fx fy))))
            (do (aset fxs i fx)
                (aset fys i fy))))))
    world))

(defn grid-size
  "Cells along a side of length `len` (default 1) for a uniform grid whose
  cells are at least r-max wide."
  ([r-max] (grid-size r-max 1.0))
  ([r-max len] (int (js/Math.floor (/ len r-max)))))

(defn- cell-coord [g per-unit x]
  (min (dec g) (int (* x per-unit))))

(defn- build-grid!
  "Counting-sort particles into a gx×gy grid. Fills :cell-of and :order and
  returns the cell start offsets (length gx·gy+1)."
  [world gx gy]
  (let [{:keys [n xs ys cell-of order]} world
        px     (/ gx (width world))
        py     (/ gy (height world))
        ncells (* gx gy)
        starts (js/Int32Array. (inc ncells))
        filled (js/Int32Array. ncells)]
    (dotimes [i n]
      (let [c (+ (* gx (cell-coord gy py (aget ys i)))
                 (cell-coord gx px (aget xs i)))]
        (aset cell-of i c)
        (aset starts (inc c) (inc (aget starts (inc c))))))
    (dotimes [c ncells]
      (aset starts (inc c) (+ (aget starts (inc c)) (aget starts c))))
    (dotimes [i n]
      (let [c    (aget cell-of i)
            slot (+ (aget starts c) (aget filled c))]
        (aset order slot i)
        (aset filled c (inc (aget filled c)))))
    starts))

(defn compute-forces-grid!
  "Same result as `compute-forces-brute!`, but only looks at the 3×3 block
  of grid cells around each particle. Needs at least 3 cells per side."
  [world {:keys [r-max beta]}]
  (let [{:keys [n k xs ys types matrix fxs fys cell-of order]} world
        w      (width world)
        h      (height world)
        gx     (grid-size r-max w)
        gy     (grid-size r-max h)
        starts (build-grid! world gx gy)]
    (dotimes [i n]
      (let [xi  (aget xs i)
            yi  (aget ys i)
            row (* k (aget types i))
            c   (aget cell-of i)
            cx  (js-mod c gx)
            cy  (quot c gx)]
        (aset fxs i 0.0)
        (aset fys i 0.0)
        (dotimes [oy 3]
          (dotimes [ox 3]
            (let [nc  (+ (* gx (js-mod (+ cy oy -1 gy) gy))
                         (js-mod (+ cx ox -1 gx) gx))
                  end (aget starts (inc nc))]
              (loop [s (aget starts nc) fx (aget fxs i) fy (aget fys i)]
                (if (< s end)
                  (let [j (aget order s)]
                    (if (== i j)
                      (recur (inc s) fx fy)
                      (let [rx (wrap-delta (- (aget xs j) xi) w)
                            ry (wrap-delta (- (aget ys j) yi) h)
                            r  (js/Math.sqrt (+ (* rx rx) (* ry ry)))]
                        (if (and (> r 0.0) (< r r-max))
                          (let [f (force-kernel (/ r r-max)
                                                (aget matrix (+ row (aget types j)))
                                                beta)]
                            (recur (inc s) (+ fx (* (/ rx r) f)) (+ fy (* (/ ry r) f))))
                          (recur (inc s) fx fy)))))
                  (do (aset fxs i fx)
                      (aset fys i fy)))))))))
    world))

(defn compute-forces!
  "Uses the grid when the radius allows at least 3 cells per side."
  [world params]
  (if (and (>= (grid-size (:r-max params) (width world)) 3)
           (>= (grid-size (:r-max params) (height world)) 3))
    (compute-forces-grid! world params)
    (compute-forces-brute! world params)))

;; ---------------------------------------------------------------------------
;; Integration

(defn step!
  "Advance the world by one time step, in place."
  [world {:keys [r-max dt friction-half-life force-factor] :as params}]
  (compute-forces! world params)
  (let [{:keys [n xs ys vxs vys fxs fys]} world
        w        (width world)
        h        (height world)
        friction (js/Math.pow 0.5 (/ dt friction-half-life))
        scale    (* dt r-max force-factor)]
    (dotimes [i n]
      (let [vx (+ (* friction (aget vxs i)) (* scale (aget fxs i)))
            vy (+ (* friction (aget vys i)) (* scale (aget fys i)))]
        (aset vxs i vx)
        (aset vys i vy)
        (aset xs i (wrap-pos (+ (aget xs i) (* dt vx)) w))
        (aset ys i (wrap-pos (+ (aget ys i) (* dt vy)) h))))
    world))
