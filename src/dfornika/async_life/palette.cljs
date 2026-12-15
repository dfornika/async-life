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
