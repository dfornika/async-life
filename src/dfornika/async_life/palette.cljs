(ns dfornika.async-life.palette
  "Evenly spaced, saturated colours, one per particle type.")

(def ^:private saturation 0.9)
(def ^:private lightness 0.6)
(def ^:private hue-offset 200)

(defn hue
  "Hue in degrees for type `i` of `k`."
  [i k]
  (mod (+ hue-offset (* 360.0 (/ i k))) 360.0))

(defn hsl->int
  "HSL (h in degrees, s and l in 0..1) to a 0xRRGGBB integer."
  [h s l]
  (let [c  (* s (- 1.0 (js/Math.abs (- (* 2.0 l) 1.0))))
        hp (/ (mod h 360.0) 60.0)
        x  (* c (- 1.0 (js/Math.abs (- (mod hp 2.0) 1.0))))
        [r g b] (cond (< hp 1) [c x 0]
                      (< hp 2) [x c 0]
                      (< hp 3) [0 c x]
                      (< hp 4) [0 x c]
                      (< hp 5) [x 0 c]
                      :else    [c 0 x])
        m  (- l (/ c 2.0))
        to (fn [v] (js/Math.round (* 255 (+ v m))))]
    (+ (* 65536 (to r)) (* 256 (to g)) (to b))))

(defn color-int
  "Colour of type `i` of `k`, as 0xRRGGBB for Pixi."
  [i k]
  (hsl->int (hue i k) saturation lightness))

(defn color-css
  "Colour of type `i` of `k`, as a CSS string."
  [i k]
  (str "hsl(" (hue i k) " " (* 100 saturation) "% " (* 100 lightness) "%)"))

(defn int->hex
  "0xRRGGBB integer to a \"#rrggbb\" string."
  [n]
  (str "#" (.padStart (.toString n 16) 6 "0")))

(defn hex->int
  "\"#rrggbb\" string to a 0xRRGGBB integer."
  [s]
  (js/parseInt (subs s 1) 16))

(defn color-hex
  "Colour of type `i` of `k`, as a \"#rrggbb\" string."
  [i k]
  (int->hex (color-int i k)))

(defn colors
  "Default colours for `k` types."
  [k]
  (mapv #(color-hex % k) (range k)))

;; ---------------------------------------------------------------------------
;; Colour cycling: which colour each particle type shows can rotate,
;; without changing what the types do.

(defn hex->hsl
  "\"#rrggbb\" to [h s l], h in degrees, s and l in 0..1."
  [s]
  (let [n (hex->int s)
        r (/ (bit-and (bit-shift-right n 16) 255) 255)
        g (/ (bit-and (bit-shift-right n 8) 255) 255)
        b (/ (bit-and n 255) 255)
        mx (max r g b)
        mn (min r g b)
        l  (/ (+ mx mn) 2)
        d  (- mx mn)]
    (if (zero? d)
      [0.0 0.0 l]
      [(mod (* 60 (cond (= mx r) (mod (/ (- g b) d) 6)
                        (= mx g) (+ (/ (- b r) d) 2)
                        :else    (+ (/ (- r g) d) 4)))
            360)
       (/ d (- 1 (js/Math.abs (- (* 2 l) 1))))
       l])))

(defn hsl->hex [h s l] (int->hex (hsl->int h s l)))

(defn- blend
  "Colour part way (`f`, 0..1) from hex `a` to hex `b`, the hue always
  turning the same way round the wheel, so a whole set of colours turns
  together."
  [a b f]
  (let [[h1 s1 l1] (hex->hsl a)
        [h2 s2 l2] (hex->hsl b)
        dh (mod (- h2 h1) 360)]
    (hsl->hex (+ h1 (* f dh)) (+ s1 (* f (- s2 s1))) (+ l1 (* f (- l2 l1))))))

(def cycle-speeds
  "Colour-cycling speeds: [id label colours-per-second]. Each type takes
  the next type's colour every 4 s, 1 s or 0.3 s."
  [[:off    "Off"    0]
   [:slow   "Slow"   (/ 1 4)]
   [:medium "Medium" 1]
   [:fast   "Fast"   (/ 1 0.3)]])

(defn cycle-rate
  "Colours per second for a cycling speed id."
  [id]
  (or (some (fn [[i _ r]] (when (= i id) r)) cycle-speeds) 0))

(defn shown-colors
  "The colours the `colors` types show at cycling `phase` (in colours:
  at phase 1 each type shows the next type's colour). Between whole
  numbers the hues slide from one colour to the next."
  [colors phase]
  (let [k (count colors)]
    (if (or (< k 2) (zero? phase))
      colors
      (let [p    (mod phase k)
            base (js/Math.floor p)
            f    (- p base)]
        (mapv (fn [i]
                (let [a (nth colors (mod (+ i base) k))]
                  (if (< f 1e-6)
                    a
                    (blend a (nth colors (mod (+ i base 1) k)) f))))
              (range k))))))

(defn shown-index
  "Which type's own colour type `i` is showing (the nearest one, mid
  slide), at cycling `phase` with `k` types. The sound uses it, so a
  colour always has the same tone."
  [i phase k]
  (if (pos? k) (mod (+ i (js/Math.round phase)) k) i))

(defn css-var
  "The CSS variable the panel paints type `i` with."
  [i]
  (str "var(--c" i ")"))

(defonce ^:private !css (atom nil))

(defn set-css-colors!
  "Point the panel's colour variables (--c0, --c1, …) at `colors`.
  Cheap to call every frame: it only touches the page when they change."
  [colors]
  (when (and (not= colors @!css) (exists? js/document))
    (reset! !css colors)
    (let [style (.. js/document -documentElement -style)]
      (doseq [[i c] (map-indexed vector colors)]
        (.setProperty style (str "--c" i) c)))))
