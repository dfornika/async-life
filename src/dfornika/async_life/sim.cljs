(ns dfornika.async-life.sim
  "Particle-life physics on a torus.

  Every particle has a type (a colour). An attraction matrix says how
  strongly a particle of type i is pulled toward (positive) or pushed
  away from (negative) a particle of type j. Up close, everything repels,
  so particles don't collapse onto each other.

  The world is a w×h rectangle whose edges wrap. Its area is always 1, so
  a rule map behaves the same whatever the shape of the window: `reshape!`
  stretches it to match the canvas without changing particle density.

  Each particle carries its own copy of its type's matrix row, its genome,
  and forces are read from that. Normally every genome equals the matrix.
  With evolution on, `evolve!` scores particles and replaces the least fit
  of each type with mutated copies of the fittest, so genomes drift apart
  from the matrix they started as.

  With transmutation on, a particle touched by another type can turn into
  it (`transmute!`), taking the toucher's genome. A k×k table of rates says
  which types convert which. Particles can also switch type on their own
  now and then (`switch-spontaneously!`), so extinct types can return.

  The state lives in typed arrays and is updated in place, so the hot loop
  stays allocation-free. This namespace has no rendering or npm deps, so
  it can be tested under node.")

(def default-params
  {:n                  1500  ;; number of particles
   :k                  6     ;; number of types (colours)
   :r-max              0.1   ;; interaction radius, as a fraction of the world
   :beta               0.3   ;; inner radius (fraction of r-max) where repulsion ends
   :friction-half-life 0.025 ;; seconds for velocity to halve
   :force-factor       5.0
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

;; These are single-arity on purpose: a multi-arity fn called from the hot
;; loop goes through an `arguments` dispatcher in non-static builds, which
;; halves the speed.

(defn wrap-delta
  "Shortest signed difference between two coordinates on a torus whose side
  is `len`."
  [d len]
  (- d (* len (js/Math.round (/ d len)))))

(defn wrap-pos
  "Wrap a coordinate back into [0, len)."
  [x len]
  (let [p (- x (* len (js/Math.floor (/ x len))))]
    ;; float rounding can land exactly on len
    (if (< p len) p 0.0)))

;; ---------------------------------------------------------------------------
;; Attraction matrices

(defn- rand-unit [] (- (* 2.0 (rand)) 1.0))

(def presets
  "Matrix presets, in the order the UI shows them."
  [[:random    "Random"]
   [:symmetric "Symmetric"]
   [:snakes    "Snakes"]
   [:chase     "Chase"]
   [:clusters  "Clusters"]
   [:checker   "Checkerboard"]])

(defn- build-matrix [k f]
  (mapv (fn [i] (mapv (fn [j] (double (f i j))) (range k))) (range k)))

(defn checkerboard
  "A k×k matrix of alternating cells: `level` where row + column is even
  (each colour's own cell included), -`level` where it's odd. 0 is
  neutral; -`level` is the other phase."
  [k level]
  (build-matrix k (fn [i j] (if (even? (+ i j)) level (- level)))))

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
      :checker   (checkerboard k 0.7)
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
      :matrix  (js/Float32Array. (* k k))
      ;; particle i's genome is genes[i*k .. i*k+k): how it reacts to each
      ;; type. All zero until `set-matrix!` fills them in.
      :genes   (js/Float32Array. (* n k))
      ;; neighbours within reach in the last step: all, and same type
      :nbrs    (js/Float32Array. n)
      :kins    (js/Float32Array. n)
      ;; fitness gathered since the last selection
      :score   (js/Float64Array. n)
      ;; [seconds since the last selection, generations so far]
      :clock   (js/Float64Array. 2)
      ;; transmutation: total conversion rate from touching particles in the
      ;; last step, and the one picked to convert this particle (-1: none)
      :touch-w  (js/Float32Array. n)
      :touch-by (js/Int32Array. n)
      ;; type changes since `take-changes!` last read them: how many
      ;; particles became each type (0..k), then the sum of their x
      ;; positions as a fraction of the width (k..2k). For the sound.
      :changes  (js/Float64Array. (* 2 k))})))

(defn- note-change!
  "Count particle `i` becoming type `t`, for `take-changes!`."
  [world i t]
  (when-let [^js c (:changes world)]
    (let [k (:k world)]
      (aset c t (inc (aget c t)))
      (aset c (+ k t) (+ (aget c (+ k t))
                         (/ (aget (:xs world) i) (aget (:size world) 0)))))))

(defn take-changes!
  "The type changes (conversions and spontaneous switches) since the last
  call, and reset the count: a vector with, for each type, nil or
  {:n how many particles became that type, :x their mean position across
  the world, 0..1}."
  [world]
  (when-let [^js c (:changes world)]
    (let [k   (:k world)
          out (mapv (fn [t]
                      (let [n (aget c t)]
                        (when (pos? n) {:n n :x (/ (aget c (+ k t)) n)})))
                    (range k))]
      (.fill c 0)
      out)))

(def ^:private per-particle
  "The world's per-particle arrays, with how many slots each particle has."
  [[:xs 1] [:ys 1] [:vxs 1] [:vys 1] [:fxs 1] [:fys 1] [:types 1]
   [:cell-of 1] [:order 1] [:nbrs 1] [:kins 1] [:score 1]
   [:touch-w 1] [:touch-by 1]])

(defn add-particles
  "A new world with the particles of `world` plus one of `type` at each
  (x, y) in `points`, at rest, each with its type's matrix row as genome.
  The old particles keep their indices."
  [world type points]
  (let [{:keys [n k matrix]} world
        m      (count points)
        n'     (+ n m)
        grow   (fn [^js a stride]
                 (let [b (new (.-constructor a) (* stride n'))]
                   (.set b a)
                   b))
        world' (reduce (fn [w [key stride]] (assoc w key (grow (get world key) stride)))
                       (assoc world :n n' :genes (grow (:genes world) k))
                       per-particle)
        {:keys [xs ys types genes touch-by]} world'
        w      (width world)
        h      (height world)]
    (doseq [[j [x y]] (map-indexed vector points)]
      (let [i (+ n j)]
        (aset xs i (wrap-pos x w))
        (aset ys i (wrap-pos y h))
        (aset types i type)
        (aset touch-by i -1)
        (dotimes [c k]
          (aset genes (+ (* k i) c) (aget matrix (+ (* k type) c))))))
    world'))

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

(defn reset-genes!
  "Give every particle its type's row of the matrix, and restart evolution."
  [world]
  (let [{:keys [n k types matrix genes score clock]} world]
    (dotimes [i n]
      (let [row (* k (aget types i))
            gi  (* k i)]
        (dotimes [c k]
          (aset genes (+ gi c) (aget matrix (+ row c))))
        (aset score i 0.0)))
    (aset clock 0 0.0)
    (aset clock 1 0.0)
    world))

(defn set-matrix!
  "Copy attraction matrix `m` (vector of vectors) into the world. Every
  genome is reset to it, so this also restarts evolution."
  [world m]
  (let [{:keys [k matrix]} world]
    (dotimes [i k]
      (dotimes [j k]
        (aset matrix (+ (* i k) j) (double (get-in m [i j] 0.0)))))
    (reset-genes! world)))

(defn shift-matrix!
  "Change the world's matrix to `m` (vector of vectors) without restarting
  evolution: every genome moves by the change in its type's row, so evolved
  differences between particles survive. Without evolution, genomes simply
  become the new rows."
  [world m]
  (let [{:keys [n k types matrix genes]} world
        delta (js/Float32Array. (* k k))]
    (dotimes [i k]
      (dotimes [j k]
        (let [idx (+ (* i k) j)
              v   (double (get-in m [i j] 0.0))]
          (aset delta idx (- v (aget matrix idx)))
          (aset matrix idx v))))
    (dotimes [i n]
      (let [row (* k (aget types i))
            gi  (* k i)]
        (dotimes [c k]
          (let [g (+ (aget genes (+ gi c)) (aget delta (+ row c)))]
            (aset genes (+ gi c) (-> g (max -1.0) (min 1.0)))))))
    world))

(defn matrix-of
  "The world's current matrix as a vector of rows."
  [world]
  (let [{:keys [k matrix]} world]
    (mapv (fn [i] (mapv #(aget matrix (+ (* i k) %)) (range k))) (range k))))

;; ---------------------------------------------------------------------------
;; Forces

(defn- touch-table
  "The transmutation table as a flat k×k array, or nil when it's off."
  [k {:keys [transmutation]}]
  (when-let [table (:table transmutation)]
    (let [a (js/Float32Array. (* k k))]
      (dotimes [i k]
        (dotimes [j k]
          (aset a (+ (* i k) j) (double (get-in table [i j] 0.0)))))
      a)))

(defn- touch-radius [{:keys [r-max transmutation]}]
  (* r-max (:contact transmutation 0.0)))

(defn- record-touch!
  "Particle j (type tj) touches particle i (type ti). Adds the rate at which
  j's type converts i's to i's total, and keeps j as the converter with
  probability proportional to that rate (reservoir sampling)."
  [touch-w touch-by tt k i ti j tj]
  (let [rate (aget tt (+ (* k ti) tj))]
    (when (> rate 0.0)
      (let [total (+ (aget touch-w i) rate)]
        (aset touch-w i total)
        (when (< (* (rand) total) rate)
          (aset touch-by i j))))))

(defn compute-forces-brute!
  "O(n²) reference implementation. Writes un-scaled forces into :fxs/:fys
  and neighbour counts into :nbrs/:kins, and transmutation touches into
  :touch-w/:touch-by."
  [world {:keys [r-max beta] :as params}]
  (let [{:keys [n k xs ys types genes fxs fys nbrs kins touch-w touch-by]} world
        w       (width world)
        h       (height world)
        tt      (touch-table k params)
        touch-r (touch-radius params)]
    (dotimes [i n]
      (let [xi (aget xs i)
            yi (aget ys i)
            ti (aget types i)
            gi (* k i)]
        (aset touch-w i 0.0)
        (aset touch-by i -1)
        (loop [j 0 fx 0.0 fy 0.0 nb 0 kn 0]
          (if (< j n)
            (if (== i j)
              (recur (inc j) fx fy nb kn)
              (let [rx (wrap-delta (- (aget xs j) xi) w)
                    ry (wrap-delta (- (aget ys j) yi) h)
                    r  (js/Math.sqrt (+ (* rx rx) (* ry ry)))]
                (if (and (> r 0.0) (< r r-max))
                  (let [tj (aget types j)
                        f  (force-kernel (/ r r-max) (aget genes (+ gi tj)) beta)]
                    (when (and tt (< r touch-r))
                      (record-touch! touch-w touch-by tt k i ti j tj))
                    (recur (inc j) (+ fx (* (/ rx r) f)) (+ fy (* (/ ry r) f))
                           (inc nb) (if (== ti tj) (inc kn) kn)))
                  (recur (inc j) fx fy nb kn))))
            (do (aset fxs i fx)
                (aset fys i fy)
                (aset nbrs i nb)
                (aset kins i kn))))))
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
  "Same result as `compute-forces-brute!`, but only looks at the 5×5 block
  of grid cells (each half of r-max wide) around each particle. Needs at
  least 5 cells per side."
  [world {:keys [r-max beta] :as params}]
  (let [{:keys [n k xs ys types genes fxs fys nbrs kins touch-w touch-by
                cell-of order]} world
        w       (width world)
        h       (height world)
        tt      (touch-table k params)
        touch-r (touch-radius params)
        r-max2  (* r-max r-max)
        ;; cells half of r-max wide, searched in a 5×5 block: a smaller
        ;; area around each particle than a 3×3 block of r-max cells
        gx     (grid-size (/ r-max 2) w)
        gy     (grid-size (/ r-max 2) h)
        starts (build-grid! world gx gy)]
    (dotimes [i n]
      (let [xi  (aget xs i)
            yi  (aget ys i)
            ti  (aget types i)
            gi  (* k i)
            c   (aget cell-of i)
            cx  (js-mod c gx)
            cy  (quot c gx)]
        (aset fxs i 0.0)
        (aset fys i 0.0)
        (aset nbrs i 0)
        (aset kins i 0)
        (aset touch-w i 0.0)
        (aset touch-by i -1)
        (dotimes [oy 5]
          (dotimes [ox 5]
            (let [nc  (+ (* gx (js-mod (+ cy oy -2 gy) gy))
                         (js-mod (+ cx ox -2 gx) gx))
                  end (aget starts (inc nc))]
              (loop [s  (aget starts nc)
                     fx (aget fxs i)
                     fy (aget fys i)
                     nb (aget nbrs i)
                     kn (aget kins i)]
                (if (< s end)
                  (let [j (aget order s)]
                    (if (== i j)
                      (recur (inc s) fx fy nb kn)
                      (let [rx (wrap-delta (- (aget xs j) xi) w)
                            ry (wrap-delta (- (aget ys j) yi) h)
                            r2 (+ (* rx rx) (* ry ry))]
                        ;; many candidates in the 5×5 block are out of
                        ;; reach: compare squares, and only take the root
                        ;; of those in reach
                        (if (and (> r2 0.0) (< r2 r-max2))
                          (let [r  (js/Math.sqrt r2)
                                tj (aget types j)
                                f  (/ (force-kernel (/ r r-max) (aget genes (+ gi tj)) beta) r)]
                            (when (and tt (< r touch-r))
                              (record-touch! touch-w touch-by tt k i ti j tj))
                            (recur (inc s) (+ fx (* rx f)) (+ fy (* ry f))
                                   (inc nb) (if (== ti tj) (inc kn) kn)))
                          (recur (inc s) fx fy nb kn)))))
                  (do (aset fxs i fx)
                      (aset fys i fy)
                      (aset nbrs i nb)
                      (aset kins i kn)))))))))
    world))

(defn compute-forces!
  "Uses the grid when the radius allows at least 5 cells per side."
  [world params]
  (if (and (>= (grid-size (/ (:r-max params) 2) (width world)) 5)
           (>= (grid-size (/ (:r-max params) 2) (height world)) 5))
    (compute-forces-grid! world params)
    (compute-forces-brute! world params)))

;; ---------------------------------------------------------------------------
;; Evolution

(def fitness-kinds
  "Ways to score a particle, in the order the UI shows them. With :none,
  nothing is selected, so evolution waits until a pressure is chosen."
  [[:none   "None yet"      "No selection until you pick what counts as fit"]
   [:crowd  "Crowds"        "Most neighbours of any colour"]
   [:kin    "Own colour"    "Most neighbours of its own colour"]
   [:mixed  "Other colours" "Most neighbours of other colours"]
   [:speed  "Speed"         "Moves the most"]
   [:still  "Stillness"     "Moves the least"]])

(defn- clamp-unit [v] (-> v (max -1.0) (min 1.0)))

(defn select!
  "One round of selection. Within each type, the `replace` fraction with the
  lowest :score are replaced by copies of the same number with the highest:
  genome plus up to ±`mutation` noise per gene, born next to the parent with
  its velocity. Types (so colour counts) never change. Scores are reset."
  [world {:keys [r-max beta]} {:keys [mutation] fraction :replace}]
  (let [{:keys [n k types genes score xs ys vxs vys]} world
        w      (width world)
        h      (height world)
        spread (* 0.5 beta r-max)
        groups (let [a (make-array k)]
                 (dotimes [t k] (aset a t #js []))
                 a)]
    (dotimes [i n]
      (.push (aget groups (aget types i)) i))
    (dotimes [t k]
      (let [^js g (aget groups t)
            m     (.-length g)
            r     (min (js/Math.floor (* fraction m)) (quot m 2))]
        (when (pos? r)
          (.sort g (fn [a b] (- (aget score b) (aget score a))))
          (dotimes [q r]
            (let [parent (aget g q)
                  child  (aget g (- m 1 q))
                  gp     (* k parent)
                  gc     (* k child)]
              (dotimes [c k]
                (aset genes (+ gc c)
                      (clamp-unit (+ (aget genes (+ gp c))
                                     (* mutation (rand-unit))))))
              (aset xs child (wrap-pos (+ (aget xs parent) (* spread (rand-unit))) w))
              (aset ys child (wrap-pos (+ (aget ys parent) (* spread (rand-unit))) h))
              (aset vxs child (aget vxs parent))
              (aset vys child (aget vys parent)))))))
    (dotimes [i n] (aset score i 0.0))
    world))

(defn evolve!
  "Add this step's fitness to every particle's score, and run `select!`
  once every `interval` seconds of simulated time."
  [world {:keys [dt] :as params} {:keys [fitness interval] :as evolution}]
  (let [{:keys [n nbrs kins vxs vys score clock]} world
        speed (fn [i] (let [vx (aget vxs i) vy (aget vys i)]
                        (js/Math.sqrt (+ (* vx vx) (* vy vy)))))]
    (when-not (= fitness :none)
      (case fitness
        :kin   (dotimes [i n] (aset score i (+ (aget score i) (aget kins i))))
        :mixed (dotimes [i n] (aset score i (+ (aget score i) (- (aget nbrs i) (aget kins i)))))
        :speed (dotimes [i n] (aset score i (+ (aget score i) (speed i))))
        ;; the highest score wins, so the slowest score highest
        :still (dotimes [i n] (aset score i (- (aget score i) (speed i))))
        (dotimes [i n] (aset score i (+ (aget score i) (aget nbrs i)))))
      (aset clock 0 (+ (aget clock 0) dt))
      (when (>= (aget clock 0) interval)
        (select! world params evolution)
        (aset clock 0 0.0)
        (aset clock 1 (inc (aget clock 1)))))
    world))

(defn generation [world] (aget (:clock world) 1))

(defn mean-genomes
  "The average genome of each type, as a k×k matrix. A type with no
  particles keeps its matrix row."
  [world]
  (let [{:keys [n k types genes matrix]} world
        sums   (js/Float64Array. (* k k))
        counts (js/Int32Array. k)]
    (dotimes [i n]
      (let [t (aget types i)]
        (aset counts t (inc (aget counts t)))
        (dotimes [c k]
          (aset sums (+ (* k t) c) (+ (aget sums (+ (* k t) c)) (aget genes (+ (* k i) c)))))))
    (mapv (fn [t]
            (mapv (fn [c]
                    (let [cnt (aget counts t)]
                      (if (pos? cnt)
                        (/ (aget sums (+ (* k t) c)) cnt)
                        (aget matrix (+ (* k t) c)))))
                  (range k)))
          (range k))))

;; ---------------------------------------------------------------------------
;; Transmutation

(defn transmute!
  "Convert touched particles. Particle i, touched with total rate W this
  step, converts with probability 1 - e^(-rate·W·dt) into the type of the
  particle `compute-forces!` picked, and takes that particle's genome.
  Decided from the types at the start of the step, so a chain of
  conversions doesn't ripple through in one step. Returns how many
  converted."
  [world {:keys [dt]} {:keys [rate]}]
  (let [{:keys [n k types genes touch-w touch-by]} world]
    ;; 1. decide, from this step's types
    (dotimes [i n]
      (let [total (aget touch-w i)]
        (when-not (and (> total 0.0)
                       (>= (aget touch-by i) 0)
                       (< (rand) (- 1.0 (js/Math.exp (- (* rate total dt))))))
          (aset touch-by i -1))))
    ;; 2. apply. Skip a particle whose converter is itself converting, so
    ;; its new genome always matches the type it copies.
    (loop [i 0 converted 0]
      (if (< i n)
        (let [j (aget touch-by i)]
          (if (and (>= j 0) (neg? (aget touch-by j)))
            (do (aset types i (aget types j))
                (note-change! world i (aget types j))
                (dotimes [c k]
                  (aset genes (+ (* k i) c) (aget genes (+ (* k j) c))))
                (recur (inc i) (inc converted)))
            (recur (inc i) converted)))
        converted))))

(defn switch-spontaneously!
  "Each particle switches, with probability 1 - e^(-p·dt), to a random other
  type, with that type's matrix row as its genome, as if it had just
  appeared. Lets types that died out come back. Returns how many switched."
  [world {:keys [dt]} p]
  (let [{:keys [n k types genes matrix]} world
        chance (- 1.0 (js/Math.exp (- (* p dt))))]
    (if (or (<= chance 0.0) (< k 2))
      0
      (loop [i 0 switched 0]
        (if (< i n)
          (if (< (rand) chance)
            (let [old (aget types i)
                  ;; uniform over the other k-1 types
                  t   (let [r (rand-int (dec k))] (if (>= r old) (inc r) r))]
              (aset types i t)
              (note-change! world i t)
              (dotimes [c k]
                (aset genes (+ (* k i) c) (aget matrix (+ (* k t) c))))
              (recur (inc i) (inc switched)))
            (recur (inc i) switched))
          switched)))))

(defn type-counts
  "How many particles of each type, as a vector."
  [world]
  (let [{:keys [n k types]} world
        counts (js/Int32Array. k)]
    (dotimes [i n]
      (let [t (aget types i)]
        (aset counts t (inc (aget counts t)))))
    (vec (array-seq counts))))

;; ---------------------------------------------------------------------------
;; Integration

(defn step!
  "Advance the world by one time step, in place. With an :evolution map in
  `params`, also runs `evolve!`; with a :transmutation map, `transmute!`."
  [world {:keys [r-max dt friction-half-life force-factor evolution transmutation]
          :as params}]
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
    (when transmutation
      (transmute! world params transmutation)
      (when-let [p (:spontaneous transmutation)]
        (when (pos? p)
          (switch-spontaneously! world params p))))
    (when evolution
      (evolve! world params evolution))
    world))
