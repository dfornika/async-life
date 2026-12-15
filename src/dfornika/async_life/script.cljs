(ns dfornika.async-life.script
  "Rules as ClojureScript functions (the `:script` layer).

  The layer holds the source of one function:

      :layers {:script {:every 0.1     ; seconds of simulated time between calls
                        :code \"(fn [{:keys [t k base]}] {:matrix ...})\"}}

  The code is run by SCI, a Clojure interpreter, which is loaded only when
  the layer is on (see `scripting`). The function is called every `:every`
  seconds with a map describing the world, and returns a map of things to
  change until its next call. It runs a few times a second, not once per
  pair of particles, so it can be as slow as it likes within reason.

  Input:
    :t       seconds of simulated time since the script started
    :dt      seconds since the last call
    :k       number of colours
    :base    the rule map's matrix (vector of rows)
    :table   the transmutation table, or nil when transmutation is off
    :counts  particles per colour, :shares the same as fractions,
    :total   all particles
    :state   whatever the last call returned as :state (nil at first)

  Output, every key optional:
    :matrix      k×k attraction matrix, -1 to 1, used instead of :base
    :table       k×k transmutation table, 0 to 1
    :rate :spontaneous   transmutation settings
                 (any of these three turns transmutation on if it's off,
                 with no conversions but what the script asks for)
    :physics     {:force :friction :reach :inner}
    :state       anything, handed back next time

  Helpers available in the code: sin cos tan abs sqrt exp log pow floor
  ceil round pi tau, (clamp x lo hi), (lerp a b f), (wave t period),
  (mat k f) to build a k×k matrix from (f i j), (mmap f m) to map over a
  matrix, (blend m1 m2 f), and (shift m n) to rotate a matrix's colours.

  Everything here is pure (no SCI), so it's tested under node.")

;; ---------------------------------------------------------------------------
;; Example presets

(def presets
  "[id label code], in the order the UI shows them."
  [[:drift "Drift"
    ";; Drift: every attraction wanders slowly around its value in the
;; matrix, each at its own pace, so creatures form, dissolve and re-form
;; without anyone touching the controls.
(fn [{:keys [t k base]}]
  {:matrix (mat k (fn [i j]
                    (clamp (+ (get-in base [i j])
                              (* 0.6 (sin (+ (* 0.07 t (inc i))
                                             (* 1.7 j)))))
                           -1 1)))})"]

   [:breathe "Breathe"
    ";; Breathe: the whole matrix fades out, flips sign and comes back over
;; 40 seconds, so clusters explode into a fog and then condense again,
;; usually into something different.
(fn [{:keys [t base]}]
  {:matrix (mmap #(* % (cos (* tau (/ t 40)))) base)})"]

   [:chase-wheel "Chase wheel"
    ";; Chase wheel: colour i chases the colours a little ahead of it round
;; the colour wheel and flees those behind. The wheel turns slowly, so
;; who chases whom keeps changing.
(fn [{:keys [t k]}]
  {:matrix (mat k (fn [i j]
                    (* 0.8 (cos (- (* tau (/ (- j i) k))
                                   (/ t 8))))))})"]

   [:seasons "Seasons"
    ";; Seasons: a predator and prey cycle with a 60 second year. In summer
;; each colour hunts the next one, flees the one before, and turns its
;; prey into its own colour on contact. In winter everyone huddles with
;; its own kind and the hunting stops.
(fn [{:keys [t k]}]
  (let [summer (* 0.5 (+ 1 (sin (* tau (/ t 60)))))]
    {:matrix (mat k (fn [i j]
                      (cond
                        (= j i)               (lerp 0.9 0.2 summer)
                        (= j (mod (inc i) k)) (* 0.8 summer)
                        (= j (mod (dec i) k)) (* -0.7 summer)
                        :else                 -0.1)))
     ;; row i, column j: colour i turns into j when touched by j
     :table (mat k (fn [i j] (if (= j (mod (dec i) k)) 1 0)))
     :rate (* 3 summer summer)}))"]

   [:rescue "Rescue the rare"
    ";; Rescue the rare: a colour down to under a third of its fair share
;; pulls its own kind into a tight huddle, stops being converted, and
;; gets a trickle of new members, so nothing dies out for good.
(fn [{:keys [k base shares table]}]
  (let [rare? (fn [i] (< (shares i) (/ 1 (* 3 k))))]
    {:matrix (mat k (fn [i j]
                      (if (and (rare? i) (= i j)) 1 (get-in base [i j]))))
     :table (when table
              (mat k (fn [i j] (if (rare? i) 0 (get-in table [i j])))))
     :spontaneous (when (some rare? (range k)) 0.01)}))"]

   [:mob "Mob the leader"
    ";; Mob the leader: whichever colour is most common becomes everyone's
;; enemy, while it clings to itself. Leadership keeps changing hands.
(fn [{:keys [k base counts]}]
  (let [top (apply max-key counts (range k))]
    {:matrix (mat k (fn [i j]
                      (cond
                        (= i j top) 0.7
                        (= j top)   -0.8
                        :else       (get-in base [i j]))))}))"]

   [:heartbeat "Heartbeat"
    ";; Heartbeat: the force pulses twice in quick succession every four
;; seconds, and friction loosens with each beat. Uses :state to count
;; beats, and every 8 beats swaps who attracts whom.
(fn [{:keys [t k base state]}]
  (let [phase (mod t 4)
        beat  (+ (exp (* -30 (pow (- phase 0.3) 2)))
                 (* 0.6 (exp (* -30 (pow (- phase 0.75) 2)))))
        beats (floor (/ t 4))]
    {:physics {:force (+ 3 (* 12 beat))
               :friction (+ 0.02 (* 0.08 beat))}
     :matrix (shift base (mod (floor (/ beats 8)) k))
     :state beats}))"]])

(def preset-code (into {} (map (fn [[id _ code]] [id code]) presets)))

(def defaults
  {:every 0.1 :code (preset-code :drift)})

(def every-limits [0.02 5.0])

(def max-code-length 20000)

;; ---------------------------------------------------------------------------
;; Helpers for scripts. Plain functions, so SCI can expose them and tests
;; can use them.

(def tau (* 2 js/Math.PI))

(defn clamp [x lo hi] (-> x (max lo) (min hi)))

(defn lerp [a b f] (+ a (* f (- b a))))

(defn wave
  "A sine wave of `period` seconds, from -1 to 1."
  [t period]
  (js/Math.sin (* tau (/ t period))))

(defn mat
  "A k×k matrix whose row i, column j is (f i j)."
  [k f]
  (mapv (fn [i] (mapv (fn [j] (f i j)) (range k))) (range k)))

(defn mmap
  "Apply f to every entry of matrix m."
  [f m]
  (mapv #(mapv f %) m))

(defn blend
  "Between matrices m1 (f = 0) and m2 (f = 1)."
  [m1 m2 f]
  (mapv (fn [r1 r2] (mapv #(lerp %1 %2 f) r1 r2)) m1 m2))

(defn shift
  "Matrix m with every colour renamed to the one n steps on, so colour i
  now behaves the way colour i-n did."
  [m n]
  (let [k (count m)
        n (js/Math.round n)]
    (mat k (fn [i j]
             (get-in m [(mod (- i n) k) (mod (- j n) k)])))))

(def helpers
  "Symbol -> value, for the script's namespace."
  {'sin   #(js/Math.sin %)
   'cos   #(js/Math.cos %)
   'tan   #(js/Math.tan %)
   'abs   #(js/Math.abs %)
   'sqrt  #(js/Math.sqrt %)
   'exp   #(js/Math.exp %)
   'log   #(js/Math.log %)
   'pow   #(js/Math.pow %1 %2)
   'floor #(js/Math.floor %)
   'ceil  #(js/Math.ceil %)
   'round #(js/Math.round %)
   'pi    js/Math.PI
   'tau   tau
   'clamp clamp
   'lerp  lerp
   'wave  wave
   'mat   mat
   'mmap  mmap
   'blend blend
   'shift shift})

;; ---------------------------------------------------------------------------
;; Calling a script

(defn input
  "The map a script is called with."
  [rules counts t dt state]
  (let [total (reduce + 0 counts)
        k     (count (:colors rules))]
    {:t      t
     :dt     dt
     :k      k
     :base   (:matrix rules)
     :table  (get-in rules [:layers :transmutation :table])
     :counts (vec counts)
     :shares (mapv #(if (pos? total) (/ % total) 0) counts)
     :total  total
     :state  state}))

(def physics-limits
  {:force    [0.0 50.0]
   :friction [0.001 1.0]
   :reach    [0.02 0.3]
   :inner    [0.05 0.9]})

(def transmutation-limits
  {:rate [0.0 20.0] :spontaneous [0.0 1.0]})

(defn- finite? [v] (and (number? v) (js/isFinite v)))

(defn- square
  "Matrix `m` as a k×k vector of numbers clamped to [lo, hi], or a reason
  it isn't one."
  [m k lo hi what]
  (cond
    (not (and (sequential? m) (= k (count m))
              (every? #(and (sequential? %) (= k (count %))) m)))
    {:error (str what " should be " k "×" k ", one row and one column per colour")}

    (not (every? #(every? finite? %) m))
    {:error (str what " should hold only numbers")}

    :else
    {:value (mapv (fn [row] (mapv #(clamp % lo hi) row)) m)}))

(defn check-output
  "Check what a script returned, for `k` colours. Returns {:out map
  :errors [...]}: :out holds only the parts that were valid, clamped into
  range, so a bad key doesn't stop the rest."
  [result k]
  (if-not (or (nil? result) (map? result))
    {:out {} :errors [(str "The function should return a map, like {:matrix ...}, not "
                           (pr-str result))]}
    (let [errors (atom [])
          err!   #(swap! errors conj %)
          known  #{:matrix :table :rate :spontaneous :physics :state}
          out    (atom (select-keys result [:state]))]
      (when-let [m (:matrix result)]
        (let [{:keys [value error]} (square m k -1 1 ":matrix")]
          (if error (err! error) (swap! out assoc :matrix value))))
      (when-let [t (:table result)]
        (let [{:keys [value error]} (square t k 0 1 ":table")]
          (if error
            (err! error)
            (swap! out assoc :table (vec (map-indexed (fn [i row] (assoc row i 0.0)) value))))))
      (doseq [[key [lo hi]] transmutation-limits
              :let [v (get result key)]
              :when (some? v)]
        (if (finite? v)
          (swap! out assoc key (clamp v lo hi))
          (err! (str (pr-str key) " should be a number"))))
      (when-let [p (:physics result)]
        (if-not (map? p)
          (err! ":physics should be a map, like {:force 5}")
          (doseq [[key v] p]
            (if-let [[lo hi] (physics-limits key)]
              (if (finite? v)
                (swap! out assoc-in [:physics key] (clamp v lo hi))
                (err! (str ":physics " (pr-str key) " should be a number")))
              (err! (str ":physics " (pr-str key) " isn't something a script can set; use "
                         "one of :force :friction :reach :inner"))))))
      (doseq [key (keys result)
              :when (not (contains? known key))]
        (err! (str "Unknown key " (pr-str key) " in the result, so it has no effect")))
      {:out @out :errors @errors})))

(defn apply-to-rules
  "The rule map with a script's checked output laid over it: physics
  settings replaced, and transmutation settings replaced. When the rule map
  has transmutation off, the script turns it on with default settings and
  a table with no conversions, so only what the script sets has an effect.
  The matrix isn't touched here; it goes into the world with
  `sim/shift-matrix!`."
  [rules {:keys [table rate spontaneous physics]}]
  (let [k (count (:colors rules))]
    (cond-> rules
      physics
      (update :physics merge physics)

      (or table rate spontaneous)
      (update-in [:layers :transmutation]
                 (fn [tm]
                   (cond-> (or tm {:rate 2.0 :contact 0.5 :spontaneous 0.0
                                   :table (mat k (constantly 0.0))})
                     table       (assoc :table table)
                     rate        (assoc :rate rate)
                     spontaneous (assoc :spontaneous spontaneous)))))))
