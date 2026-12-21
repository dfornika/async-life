(ns dfornika.async-life.view
  "Zoom and pan. A view is {:zoom z :cx cx :cy cy}: the canvas shows the
  part of the world centred on (cx, cy), given as fractions of the world's
  width and height, magnified z times. The world wraps, so panning never
  runs into an edge, and the view needs no bounds beyond zoom >= 1.

  A particle at fraction (fx, fy) of the world is drawn at
      px = W · (1/2 + z · offset(fx − cx))
  on a W-pixel-wide canvas (likewise for y), where `offset` is the shortest
  wrapped difference. Pure, so it's tested under node.")

(def default-view {:zoom 1.0 :cx 0.5 :cy 0.5})

(def max-zoom 20.0)

(defn wrap1
  "Into [0, 1)."
  [x]
  (let [p (- x (js/Math.floor x))]
    (if (< p 1.0) p 0.0)))

(defn offset1
  "Shortest signed difference on a wrap-around line of length 1."
  [d]
  (- d (js/Math.round d)))

(defn to-screen
  "Pixel position of world fraction (fx, fy) on a w×h-pixel canvas."
  [{:keys [zoom cx cy]} w h fx fy]
  [(* w (+ 0.5 (* zoom (offset1 (- fx cx)))))
   (* h (+ 0.5 (* zoom (offset1 (- fy cy)))))])

(defn to-world
  "World fraction under pixel (px, py) on a w×h-pixel canvas."
  [{:keys [zoom cx cy]} w h px py]
  [(wrap1 (+ cx (/ (- (/ px w) 0.5) zoom)))
   (wrap1 (+ cy (/ (- (/ py h) 0.5) zoom)))])

(defn zoom-at
  "Zoom by `factor` (above 1 zooms in), keeping the point under pixel
  (px, py) where it is. Zoom stays between 1 and `max-zoom`."
  [{:keys [zoom cx cy] :as view} w h px py factor]
  (let [z' (-> (* zoom factor) (max 1.0) (min max-zoom))
        ux (- (/ px w) 0.5)
        uy (- (/ py h) 0.5)]
    (assoc view
           :zoom z'
           ;; the world point under the cursor, before and after, must match:
           ;; cx + ux/zoom = cx' + ux/z'
           :cx (wrap1 (+ cx (/ ux zoom) (- (/ ux z'))))
           :cy (wrap1 (+ cy (/ uy zoom) (- (/ uy z')))))))

(defn pan-by
  "Move the view so the world follows a drag of (dx, dy) pixels."
  [{:keys [zoom cx cy] :as view} w h dx dy]
  (assoc view
         :cx (wrap1 (- cx (/ dx (* w zoom))))
         :cy (wrap1 (- cy (/ dy (* h zoom))))))

(defn default-view?
  [{:keys [zoom cx cy]}]
  (and (< (js/Math.abs (- zoom 1.0)) 1e-6)
       (< (js/Math.abs (offset1 (- cx 0.5))) 1e-6)
       (< (js/Math.abs (offset1 (- cy 0.5))) 1e-6)))

(defn wheel-factor
  "Zoom factor for a wheel event's deltaY (pixels; negative scrolls up)."
  [delta-y]
  (js/Math.exp (* -0.0015 delta-y)))

(defn pinch
  "The view after two fingers move from pixels [a b] to [a' b'] (each an
  [x y] pair): the zoom follows the change in the distance between them,
  around their midpoint, and the view follows the midpoint as it moves."
  [view w h [[ax ay] [bx by]] [[ax' ay'] [bx' by']]]
  (let [d  (js/Math.hypot (- bx ax) (- by ay))
        d' (js/Math.hypot (- bx' ax') (- by' ay'))
        mx (* 0.5 (+ ax bx))   my (* 0.5 (+ ay by))
        mx' (* 0.5 (+ ax' bx')) my' (* 0.5 (+ ay' by'))]
    (-> view
        (zoom-at w h mx my (if (and (pos? d) (pos? d')) (/ d' d) 1.0))
        (pan-by w h (- mx' mx) (- my' my)))))
