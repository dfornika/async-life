(ns dfornika.async-life.rules
  "The whole ruleset as one EDN map.

  A rule map looks like this:

      {:name    \"Snakes\"
       :colors  [\"#33b8ff\" \"#ff5c8a\" ...]   ; one per particle type, 2-8
       :matrix  [[1.0 0.2 0.0] ...]          ; row i: how type i reacts to type j
       :physics {:reach 0.1                   ; interaction radius, fraction of the world
                 :inner 0.3                   ; where universal repulsion ends, fraction of reach
                 :force 5.0
                 :friction 0.025              ; seconds for velocity to halve
                 :dt 0.02}
       :world   {:particles 1500}
       :look    {:trail 0.6 :glow 12}
       :layers  {:evolution {:fitness :crowd   ; :none, :crowd, :kin, :mixed, :speed or :still
                             :mutation 0.05    ; max change per gene per copy
                             :interval 1.0     ; seconds between selections
                             :replace 0.05}    ; fraction replaced each time
                 :transmutation
                 {:rate 2.0                    ; conversions per second per touch, at 1.0
                  :contact 0.5                 ; how close counts as touching, fraction of reach
                  :spontaneous 0.0             ; chance per second of switching colour unprompted
                  :table [[0 1 0] ...]}       ; row i: how fast type i turns into type j
                                               ; when touched by it, 0 to 1
                 :script {:every 0.1          ; seconds between calls
                          :code \"(fn [...] ...)\"}}} ; see dfornika.async-life.script

  `:layers` holds optional dynamic rules, one key per layer. A layer is on
  when its key is present. `:evolution`, `:transmutation` and `:script`
  are implemented; other planned layers (`:drift`, `:energy`) are kept in the
  map but have no effect yet, and the editor says so.

  Everything here is pure, so it's tested under node."
  (:require [cljs.reader :as reader]
            [clojure.string :as str]
            [dfornika.async-life.palette :as palette]
            [dfornika.async-life.script :as script]
            [dfornika.async-life.sim :as sim]))

;; ---------------------------------------------------------------------------
;; Shape and limits

(def defaults
  {:name    "Untitled"
   :physics {:reach 0.1 :inner 0.3 :force 5.0 :friction 0.025 :dt 0.02}
   :world   {:particles 1500}
   :look    {:trail 0.6 :glow 12}
   :layers  {}})

(def min-colors 2)
(def max-colors 8)

(def limits
  "Allowed range for each numeric setting, by path."
  {[:physics :reach]    [0.02 0.3]
   [:physics :inner]    [0.05 0.9]
   [:physics :force]    [0.0 50.0]
   [:physics :friction] [0.001 1.0]
   [:physics :dt]       [0.001 0.05]
   [:world :particles]  [50 3000]
   [:look :trail]       [0.0 0.95]
   [:look :glow]        [2 40]})

(def known-layers
  "Dynamic layers that are implemented."
  #{:evolution :transmutation :script})

(def planned-layers #{:drift :energy})

(def evolution-defaults
  "What a rule map's evolution layer means where it leaves a setting out."
  {:fitness :crowd :mutation 0.05 :interval 1.0 :replace 0.05})

(def evolution-fresh
  "Evolution as the Evolution tab turns it on: no pressure yet, so nothing
  happens until one is chosen."
  (assoc evolution-defaults :fitness :none))

(def evolution-limits
  {:mutation [0.0 0.5]
   :interval [0.1 10.0]
   :replace  [0.01 0.5]})

(def fitness-ids (set (map first sim/fitness-kinds)))

(def transmutation-defaults {:rate 2.0 :contact 0.5 :spontaneous 0.0})

(def transmutation-limits
  {:rate        [0.0 20.0]
   :contact     [0.05 1.0]
   :spontaneous [0.0 1.0]})

(def table-patterns
  "Ways to fill the transmutation table, in the order the UI shows them."
  [[:cycle   "Cycle"   "Each colour turns into the next one when touched by it, like rock, paper, scissors"]
   [:reverse "Reverse" "Each colour turns into the previous one when touched by it"]
   [:random  "Random"  "Random conversions"]
   [:clear   "Clear"   "No conversions"]])

(defn transmutation-table
  "A k×k table for `pattern`. Row i, column j: how fast type i turns into
  type j when touched by it, from 0 to 1. The diagonal is always 0."
  [pattern k]
  (mapv (fn [i]
          (mapv (fn [j]
                  (if (= i j)
                    0.0
                    (case pattern
                      :cycle   (if (= j (mod (inc i) k)) 1.0 0.0)
                      :reverse (if (= j (mod (dec i) k)) 1.0 0.0)
                      :random  (rand-nth [0.0 0.0 0.0 0.5 1.0])
                      0.0)))
                (range k)))
        (range k)))

;; ---------------------------------------------------------------------------
;; Building rule maps

(defn round-to
  "Round `v` to the nearest multiple of `step`, without float fuzz."
  [v step]
  (let [digits (max 0 (js/Math.ceil (- (js/Math.log10 step))))]
    (js/parseFloat (.toFixed (* step (js/Math.round (/ v step))) digits))))

(defn generate-matrix
  "Attraction matrix from one of the `sim/presets` generators, rounded
  to two decimals so it reads well as EDN."
  [generator k]
  (mapv (fn [row] (mapv #(round-to % 0.01) row))
        (sim/matrix-preset generator k)))

(defn generate-checker
  "A checkerboard matrix at `level`, rounded like the other presets."
  [k level]
  (mapv (fn [row] (mapv #(round-to % 0.01) row)) (sim/checkerboard k level)))

(defn generate
  "A complete rule map using `generator` for the matrix. Settings that
  aren't about the matrix or colours are taken from `base` when given."
  ([generator k] (generate generator k defaults))
  ([generator k base]
   (let [label (some (fn [[id l]] (when (= id generator) l)) sim/presets)]
     (merge defaults
            (select-keys base [:physics :world :look :layers])
            {:name   (or label "Random")
             :colors (palette/colors k)
             :matrix (generate-matrix generator k)}))))

(defn color-count [rules] (count (:colors rules)))

(defn checker-level
  "The level of `matrix` when it's a checkerboard (see
  `sim/checkerboard`), from -1 to 1, or nil when it isn't one."
  [matrix]
  (let [k (count matrix)
        l (get-in matrix [0 0])]
    (when (and (> k 1) (number? l)
               (every? (fn [i]
                         (every? (fn [j]
                                   (let [want (if (even? (+ i j)) l (- l))]
                                     (< (js/Math.abs (- (get-in matrix [i j]) want)) 1e-9)))
                                 (range k)))
                       (range k)))
      l)))

(defn evolution
  "The evolution layer's settings, or nil when it's off."
  [rules]
  (get-in rules [:layers :evolution]))

(defn sim-params
  "The parameter map `sim/step!` expects."
  [rules]
  (let [{:keys [reach inner force friction dt]} (:physics rules)]
    {:r-max              reach
     :beta               inner
     :force-factor       force
     :friction-half-life friction
     :dt                 dt
     :evolution          (evolution rules)
     :transmutation      (get-in rules [:layers :transmutation])}))

(defn transmutation
  "The transmutation layer's settings, or nil when it's off."
  [rules]
  (get-in rules [:layers :transmutation]))

(defn- table-fits? [table k]
  (and (vector? table) (= k (count table)) (every? #(and (vector? %) (= k (count %))) table)))

(defn with-transmutation
  "Turn the transmutation layer on (default settings, and a clear table so
  nothing converts until you choose; spontaneous switching can then be
  turned up without upsetting the world) or off."
  [rules on?]
  (if on?
    (let [k (count (:colors rules))]
      (update-in rules [:layers :transmutation]
                 (fn [t]
                   (cond-> (merge transmutation-defaults t)
                     (not (table-fits? (:table t) k))
                     (assoc :table (transmutation-table :clear k))))))
    (update rules :layers dissoc :transmutation)))

(defn script-layer
  "The script layer's settings, or nil when it's off."
  [rules]
  (get-in rules [:layers :script]))

(defn with-script
  "Turn the script layer on (keeping any code it had, else a blank
  function that changes nothing) or off."
  [rules on?]
  (if on?
    (update-in rules [:layers :script] #(merge script/fresh %))
    (update rules :layers dissoc :script)))

(defn with-script-mode
  "Switch the script between :whole (one function for the matrix) and
  :per-color (one per colour). Both keep their code, so switching back
  loses nothing."
  [rules mode]
  (let [k (count (:colors rules))]
    (update-in rules [:layers :script]
               (fn [sc]
                 (cond-> (assoc (merge script/fresh sc) :mode mode)
                   ;; every colour starts on its matrix row
                   (and (= mode :per-color) (nil? (:per-color sc)))
                   (assoc :per-color (vec (repeat k nil))))))))

(defn with-evolution
  "Turn the evolution layer on (keeping any settings it had, else with no
  pressure chosen yet) or off."
  [rules on?]
  (if on?
    (update-in rules [:layers :evolution] #(merge evolution-fresh %))
    (update rules :layers dissoc :evolution)))

(defn with-color-count
  "Change the number of types: new colours and a new matrix of the right size."
  [rules generator k]
  (cond-> (assoc rules
                 :colors (palette/colors k)
                 :matrix (generate-matrix generator k))
    (get-in rules [:layers :transmutation])
    (assoc-in [:layers :transmutation :table] (transmutation-table :clear k))

    (get-in rules [:layers :script :per-color])
    (update-in [:layers :script :per-color] script/fit-per-color k)))

;; ---------------------------------------------------------------------------
;; Validation

(def ^:private hex-re #"^#[0-9a-fA-F]{6}$")

(defn- number-in? [v [lo hi]]
  (and (number? v) (js/isFinite v) (<= lo v hi)))

(defn- fmt-path [path]
  (str/join " " (map str path)))

(defn- check-numbers [rules]
  (for [[path lim] limits
        :let [v (get-in rules path)]
        :when (not (number-in? v lim))]
    (str (fmt-path path) " should be a number from " (first lim) " to " (second lim)
         (when (some? v) (str ", not " (pr-str v))))))

(defn- check-colors [{:keys [colors]}]
  (cond
    (not (vector? colors))
    [":colors should be a vector of \"#rrggbb\" strings"]

    (not (<= min-colors (count colors) max-colors))
    [(str ":colors should have " min-colors " to " max-colors " entries, not " (count colors))]

    :else
    (for [[i c] (map-indexed vector colors)
          :when (not (and (string? c) (re-matches hex-re c)))]
      (str ":colors entry " i " should look like \"#33b8ff\", not " (pr-str c)))))

(defn- check-matrix [{:keys [matrix colors]}]
  (let [k (count colors)]
    (cond
      (not (and (vector? matrix) (every? vector? matrix)))
      [":matrix should be a vector of row vectors"]

      (or (not= k (count matrix)) (not-every? #(= k (count %)) matrix))
      [(str ":matrix should be " k "×" k ", one row and one column per colour")]

      :else
      (for [[i row] (map-indexed vector matrix)
            [j v]   (map-indexed vector row)
            :when (not (number-in? v [-1 1]))]
        (str ":matrix row " i " column " j " should be a number from -1 to 1, not " (pr-str v))))))

(defn- check-evolution [evo]
  (cond
    (nil? evo) []
    (not (map? evo)) [":layers :evolution should be a map, like {:fitness :crowd}"]
    :else
    (concat
     (when-not (contains? fitness-ids (:fitness evo))
       [(str ":layers :evolution :fitness should be one of "
             (str/join ", " (map pr-str (map first sim/fitness-kinds)))
             ", not " (pr-str (:fitness evo)))])
     (for [[k lim] evolution-limits
           :let [v (get evo k)]
           :when (not (number-in? v lim))]
       (str ":layers :evolution " (pr-str k) " should be a number from "
            (first lim) " to " (second lim)
            (when (some? v) (str ", not " (pr-str v))))))))

(defn- check-transmutation [tm k]
  (cond
    (nil? tm) []
    (not (map? tm)) [":layers :transmutation should be a map, like {:rate 2.0}"]
    :else
    (concat
     (for [[key lim] transmutation-limits
           :let [v (get tm key)]
           :when (not (number-in? v lim))]
       (str ":layers :transmutation " (pr-str key) " should be a number from "
            (first lim) " to " (second lim)
            (when (some? v) (str ", not " (pr-str v)))))
     (let [table (:table tm)]
       (cond
         (not (table-fits? table k))
         [(str ":layers :transmutation :table should be " k "×" k
               ", one row and one column per colour")]
         :else
         (for [[i row] (map-indexed vector table)
               [j v]   (map-indexed vector row)
               :when (not (number-in? v [0 1]))]
           (str ":layers :transmutation :table row " i " column " j
                " should be a number from 0 to 1, not " (pr-str v))))))))

(defn- check-script [sc k]
  (cond
    (nil? sc) []
    (not (map? sc)) [":layers :script should be a map, like {:every 0.1 :code \"(fn ...)\"}"]
    :else
    (concat
     (when-not (number-in? (:every sc) script/every-limits)
       [(str ":layers :script :every should be a number from "
             (first script/every-limits) " to " (second script/every-limits)
             (when (some? (:every sc)) (str ", not " (pr-str (:every sc)))))])
     (when-not (contains? script/modes (:mode sc))
       [(str ":layers :script :mode should be :whole or :per-color, not " (pr-str (:mode sc)))])
     (cond
       (not (string? (:code sc)))
       [":layers :script :code should be a string holding a function"]
       (> (count (:code sc)) script/max-code-length)
       [(str ":layers :script :code is longer than " script/max-code-length " characters")])
     (let [pc (:per-color sc)]
       (cond
         (nil? pc) []
         (not (vector? pc))
         [":layers :script :per-color should be a vector with one code string (or nil) per colour"]
         (not= k (count pc))
         [(str ":layers :script :per-color should have " k " entries, one per colour")]
         :else
         (for [[i c] (map-indexed vector pc)
               :when (not (or (nil? c)
                              (and (string? c) (<= (count c) script/max-code-length))))]
           (str ":layers :script :per-color entry " i " should be a code string or nil")))))))

(defn- check-layers [{:keys [layers colors]}]
  (if (map? layers)
    (concat (check-evolution (:evolution layers))
            (check-transmutation (:transmutation layers) (count colors))
            (check-script (:script layers) (count colors)))
    [":layers should be a map"]))

(defn- fill-layers
  "Fill in missing settings of the layers that have defaults. A missing
  transmutation table becomes the cycle pattern."
  [rules]
  (cond-> rules
    (map? (get-in rules [:layers :evolution]))
    (update-in [:layers :evolution] #(merge evolution-defaults %))

    (map? (get-in rules [:layers :script]))
    (update-in [:layers :script]
               (fn [sc]
                 (cond-> (merge script/defaults sc)
                   ;; per-colour mode with no functions yet: a cast of
                   ;; personalities
                   (and (= :per-color (:mode sc)) (nil? (:per-color sc))
                        (vector? (:colors rules)))
                   (assoc :per-color (script/default-cast (count (:colors rules)))))))

    (and (map? (get-in rules [:layers :transmutation]))
         (vector? (:colors rules)))
    (update-in [:layers :transmutation]
               (fn [t]
                 (cond-> (merge transmutation-defaults t)
                   (not (contains? t :table))
                   (assoc :table (transmutation-table :cycle (count (:colors rules)))))))))

(defn- layer-warnings [{:keys [layers]}]
  (when (map? layers)
    (for [id (keys layers)
          :when (not (contains? known-layers id))]
      (if (contains? planned-layers id)
        (str "Layer " (pr-str id) " isn't implemented yet, so it has no effect.")
        (str "Unknown layer " (pr-str id) ", so it has no effect.")))))

(defn validate
  "Check a rule map. Missing sections are filled from `defaults` first.
  Returns {:rules filled-in-map :errors [...] :warnings [...]}; the rules
  can be used only when :errors is empty."
  [rules]
  (if-not (map? rules)
    {:rules nil :errors ["The rules should be a map, {...}"] :warnings []}
    (let [filled (-> (merge-with (fn [d v] (if (and (map? d) (map? v)) (merge d v) v))
                                 defaults
                                 rules)
                     fill-layers)
          errors (vec (concat (check-colors filled)
                              (when (vector? (:colors filled)) (check-matrix filled))
                              (check-numbers filled)
                              (check-layers filled)
                              (when-not (string? (:name filled)) [":name should be a string"])))]
      {:rules    (cond-> filled
                   (number? (get-in filled [:world :particles]))
                   (update-in [:world :particles] js/Math.round))
       :errors   errors
       :warnings (vec (layer-warnings filled))})))

;; ---------------------------------------------------------------------------
;; EDN in and out

(defn parse
  "Read EDN text and validate it. Adds a read error to :errors when the
  text isn't valid EDN."
  [text]
  (let [result (try
                 {:value (reader/read-string text)}
                 (catch :default e
                   {:error (str "Couldn't read the EDN: " (.-message e))}))]
    (if (:error result)
      {:rules nil :errors [(:error result)] :warnings []}
      (validate (:value result)))))

(defn- fmt-num [v]
  (pr-str (round-to v 0.001)))

(defn- fmt-cell [v]
  (let [s (.toFixed (round-to v 0.01) 2)]
    (if (neg? v) s (str " " s))))

(defn- fmt-map
  "One-line map with keys in the given order, then any others."
  [m order]
  (let [ks (concat (filter #(contains? m %) order)
                   (sort (remove (set order) (keys m))))]
    (str "{" (str/join " " (map (fn [k]
                                  (let [v (get m k)]
                                    (str (pr-str k) " " (if (number? v) (fmt-num v) (pr-str v)))))
                                ks))
         "}")))

(defn- literal-string
  "A string literal that keeps its line breaks, so code reads as code in
  the editor. EDN allows raw newlines inside strings."
  [s]
  (str "\"" (-> s (str/replace "\\" "\\\\") (str/replace "\"" "\\\"")) "\""))

(defn- format-layers [layers]
  (str "{"
       (str/join "\n          "
                 (for [[k v] (sort-by key layers)]
                   (str (pr-str k) " "
                        (cond
                          (and (= k :evolution) (map? v))
                          (fmt-map v [:fitness :mutation :interval :replace])

                          (and (= k :transmutation) (map? v) (vector? (:table v))
                               (every? #(and (vector? %) (every? number? %)) (:table v)))
                          (str (let [head (fmt-map (dissoc v :table) [:rate :contact :spontaneous])]
                                 ;; drop the closing brace; :table follows
                                 (subs head 0 (dec (count head))))
                               "\n           :table ["
                               (str/join "\n                   "
                                         (map #(str "[" (str/join " " (map fmt-cell %)) "]")
                                              (:table v)))
                               "]}")

                          (and (= k :script) (map? v) (string? (:code v)))
                          (let [pc   (:per-color v)
                                head (fmt-map (dissoc v :code :per-color) [:mode :every])]
                            (str (subs head 0 (dec (count head)))
                                 "\n           :code " (literal-string (:code v))
                                 (when (vector? pc)
                                   (str "\n           :per-color ["
                                        (str/join "\n                       "
                                                  (map #(if (string? %) (literal-string %) "nil") pc))
                                        "]"))
                                 "}"))

                          :else (pr-str v)))))
       "}"))

(defn format-edn
  "Readable EDN for the editor: fixed key order, one matrix row per line,
  colours four to a line."
  [rules]
  (let [{:keys [name colors matrix physics world look layers]} rules
        color-lines (map #(str/join " " (map pr-str %)) (partition-all 4 colors))
        rows        (map #(str "[" (str/join " " (map fmt-cell %)) "]") matrix)
        known       #{:name :colors :matrix :physics :world :look :layers}
        extra       (apply dissoc rules known)]
    (str "{:name " (pr-str name) "\n"
         " :colors [" (str/join "\n          " color-lines) "]\n"
         " :matrix [" (str/join "\n          " rows) "]\n"
         " :physics " (fmt-map physics [:reach :inner :force :friction :dt]) "\n"
         " :world " (fmt-map world [:particles]) "\n"
         " :look " (fmt-map look [:trail :glow]) "\n"
         " :layers " (format-layers layers)
         (apply str (for [[k v] (sort-by key extra)]
                      (str "\n " (pr-str k) " " (pr-str v))))
         "}")))

(defn compact-edn
  "Short single-line EDN, for sharing in a URL."
  [rules]
  (pr-str (-> rules
              (update :matrix (fn [m] (mapv (fn [row] (mapv #(round-to % 0.01) row)) m))))))
