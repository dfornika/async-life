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

  Per-colour mode (`:mode :per-color`) gives each colour a function of its
  own, kept in `:per-color` (one code string per colour, nil to leave a
  colour's row as the matrix has it). Each gets its colour's row of the
  matrix and returns a new row, so colours can have different
  personalities:

      :layers {:script {:mode :per-color
                        :every 0.1
                        :per-color [\"(fn [{:keys [row]}] row)\" nil ...]}}

  Input: :me (its colour's index), :row (its row of the matrix), :evolved
  (its colour's average genome when evolution is on, else nil), :count and
  :share (its own), plus :t :dt :k :base :counts :shares :total and :state
  as above. Output: a row of k numbers from -1 to 1, or nil for the
  matrix's row, or {:row row :state anything}.

  Everything here is pure (no SCI), so it's tested under node.")

;; ---------------------------------------------------------------------------
;; Example presets

(def presets
  "[id label code], in the order the UI shows them."
  [[:blank "Blank"
    ";; Blank: changes nothing yet. Pick an example above, or write your own.
;; It gets {:keys [t dt k base table counts shares total state]} and can
;; return any of :matrix :table :rate :spontaneous :physics :state.
(fn [{:keys [t k base]}]
  {})"]
   [:drift "Drift"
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
    ";; Breathe: the whole matrix fades out, flips sign and comes back, so
;; clusters explode into a fog and then condense again, usually into
;; something different. On the Checkerboard preset it swings from one
;; phase, through neutral, to the other and back.
(def period 40) ; seconds for one breath: change it to swing faster or slower

(fn [{:keys [t base]}]
  {:matrix (mmap #(* % (cos (* tau (/ t period)))) base)})"]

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

;; ---------------------------------------------------------------------------
;; Per-colour personalities

(def personalities
  "[id label code] for per-colour mode, in the order the UI shows them.
  Each is the function for one colour."
  [[:shy "Shy"
    ";; Shy: while my colour is below its fair share, I keep close to my
;; own kind and back away from everyone else. Once we're back to strength
;; I act as the matrix says.
(fn [{:keys [me k row share]}]
  (if (< share (/ 1 k))
    (mapv (fn [j v] (if (= j me) 0.8 (min v -0.5))) (range k) row)
    row))"]

   [:social "Social"
    ";; Social: I warm to whichever colour is most common right now, and
;; keep a little of my usual feelings for the rest.
(fn [{:keys [me k row counts]}]
  (let [top (apply max-key counts (range k))]
    (mapv (fn [j v] (if (= j top) 0.9 (* 0.6 v))) (range k) row)))"]

   [:fickle "Fickle"
    ";; Fickle: every 8 seconds I fall for a different colour, round the
;; colour wheel, and lose interest in the others.
(fn [{:keys [t me k row]}]
  (let [crush (mod (+ me 1 (floor (/ t 8))) k)]
    (mapv (fn [j v] (if (= j crush) 1 (* 0.3 v))) (range k) row)))"]

   [:loyal "Loyal"
    ";; Loyal: I stick to my own colour and keep everyone else at a
;; polite distance.
(fn [{:keys [me k]}]
  (mapv (fn [j] (if (= j me) 0.9 -0.2)) (range k)))"]

   [:hunter "Hunter"
    ";; Hunter: I chase the rarest other colour and steer clear of the most
;; common one, so I keep picking on whoever is weakest.
(fn [{:keys [me k row counts]}]
  (let [others (remove #{me} (range k))
        prey   (apply min-key counts others)
        threat (apply max-key counts others)]
    (-> row
        (assoc prey 1)
        (assoc threat -0.7))))"]

   [:restless "Restless"
    ";; Restless: my feelings drift, each towards a different colour at its
;; own pace, and I count how many times I've gone round (in :state).
(fn [{:keys [t me k row state]}]
  {:row   (mapv (fn [j v]
                  (clamp (+ v (* 0.7 (sin (+ (* 0.3 t) (* 2 j) me)))) -1 1))
                (range k) row)
   :state (floor (/ (* 0.3 t) tau))})"]

   [:copycat "Copycat"
    ";; Copycat: I feel about everyone the way the most common colour does,
;; so I tend to join whatever is winning.
(fn [{:keys [me k base counts]}]
  (let [top (apply max-key counts (remove #{me} (range k)))]
    (assoc (base top) me (get-in base [top top]))))"]

   [:evolver "Evolver"
    ";; Evolver: with evolution on, I lean towards what evolution has found
;; for my colour, pulling the matrix after it. Without evolution I act as
;; the matrix says.
(fn [{:keys [row evolved]}]
  (if evolved
    (mapv (fn [r e] (+ r (* 0.5 (- e r)))) row evolved)
    row))"]])

(def personality-code (into {} (map (fn [[id _ code]] [id code]) personalities)))

(defn personality-of
  "The id of the personality whose code is exactly `code`, or nil."
  [code]
  (some (fn [[id _ c]] (when (= c code) id)) personalities))

(defn default-cast
  "Code for `k` colours, each with a different personality where possible."
  [k]
  (let [order [:shy :social :fickle :hunter :loyal :restless :copycat :evolver]]
    (mapv #(personality-code (nth order (mod % (count order)))) (range k))))

(defn fit-per-color
  "`per-color` padded with nils or cut to `k` entries."
  [per-color k]
  (let [v (vec (take k per-color))]
    (into v (repeat (- k (count v)) nil))))

(def modes #{:whole :per-color})

(def defaults
  "What a rule map's script layer means where it leaves a setting out."
  {:every 0.1 :mode :whole :code (preset-code :drift)})

(def fresh
  "The script as the Script tab turns it on: a blank function, so nothing
  changes until you choose."
  (assoc defaults :code (preset-code :blank)))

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

(defn color-input
  "The map colour `me`'s function is called with: `whole` (from `input`)
  plus its own row, counts and average genome."
  [whole me evolved]
  (assoc whole
         :me      me
         :row     (get (:base whole) me)
         :evolved evolved
         :count   (get (:counts whole) me)
         :share   (get (:shares whole) me)))

(defn check-row
  "Check what a colour's function returned, for `k` colours. Returns
  {:row clamped-row-or-nil :state s :error message-or-nil}."
  [result k]
  (let [[row state] (if (map? result) [(:row result) (:state result)] [result nil])]
    (cond
      (and (map? result) (seq (remove #{:row :state} (keys result))))
      {:error (str "The result map should have only :row and :state, not "
                   (pr-str (vec (remove #{:row :state} (keys result)))))}

      (nil? row) {:row nil :state state}

      (not (and (sequential? row) (= k (count row))))
      {:error (str "It should return a row of " k " numbers (one per colour), not "
                   (pr-str row))}

      (not (every? finite? row))
      {:error "The row should hold only numbers"}

      :else {:row (mapv #(clamp % -1 1) row) :state state})))

(defn assemble
  "The matrix with row i replaced by `rows` i wherever that isn't nil."
  [base rows]
  (vec (map-indexed (fn [i row] (or (get rows i) row)) base)))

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

(defn in-effect
  "The rule map as it's in effect right now: `rules` with a running
  script's latest output laid over it (`out`, as `check-output` gives it),
  and the matrix replaced by what the world is using. That's `evolved`, the
  average genome of each colour, when evolution is on (it already includes
  any shift a script made), or else the script's `matrix`. Each is
  optional; with none of them this is `rules` unchanged."
  [rules {:keys [out matrix evolved]}]
  (let [k  (count (:colors rules))
        ok (fn [m] (and (sequential? m) (= k (count m)) (every? #(= k (count %)) m)))
        m  (cond (ok evolved) evolved
                 (ok matrix)  matrix)]
    (cond-> (apply-to-rules rules (or out {}))
      m (assoc :matrix (mapv (fn [row] (mapv #(clamp % -1 1) row)) m)))))

(defn live-matrix
  "The matrix the world is using now, when a running script or evolution
  has taken over from the rule map's: {:matrix m :by label}, else nil.
  `stats` holds :script {:matrix :out} and :evolution {:mean}, as the
  render loop collects them; a layer that's off in `rules` is ignored.
  Reckoned by `in-effect`, like the Rules tab's Live values, so the two
  always agree."
  [rules {sc :script ev :evolution}]
  (let [k   (count (:colors rules))
        ok? (fn [m] (and (sequential? m) (= k (count m))))
        sm  (when (:script (:layers rules)) (:matrix sc))
        em  (when (:evolution (:layers rules)) (:mean ev))]
    (when (or (ok? sm) (ok? em))
      {:matrix (:matrix (in-effect rules {:out     (when (ok? sm) (:out sc))
                                          :matrix  sm
                                          :evolved em}))
       :by     (cond (and (ok? sm) (ok? em)) "script and evolution"
                     (ok? em)                "evolution"
                     :else                   "script")})))
