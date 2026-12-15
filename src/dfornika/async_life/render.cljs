(ns dfornika.async-life.render
  "Draws the world with PixiJS: one additive-blended glow sprite per
  particle in a ParticleContainer, plus an optional fading rectangle that
  leaves motion trails.

  The Pixi app is created once and kept across hot reloads. React only
  supplies a host element; the canvas is moved into whichever host is
  mounted, and follows that element's size (not just the window's), so
  hiding the panel lets the canvas grow."
  (:require ["pixi.js" :as pixi]
            [dfornika.async-life.palette :as palette]
            [dfornika.async-life.sim :as sim]))

(def background-color 0x05050a)

;; {:app :container :fade :texture :world}
(defonce !pixi (atom nil))
(defonce !host (atom nil))
(defonce !observer (atom nil))

(defn- glow-texture
  "A soft white dot on a transparent background. Tinted per particle."
  []
  (let [size   64
        half   (/ size 2)
        ^js canvas (js/document.createElement "canvas")
        _      (set! (.-width canvas) size)
        _      (set! (.-height canvas) size)
        ^js ctx (.getContext canvas "2d")
        ^js grad (.createRadialGradient ctx half half 0 half half half)]
    (.addColorStop grad 0.0 "rgba(255,255,255,1)")
    (.addColorStop grad 0.2 "rgba(255,255,255,0.85)")
    (.addColorStop grad 0.5 "rgba(255,255,255,0.25)")
    (.addColorStop grad 1.0 "rgba(255,255,255,0)")
    (set! (.-fillStyle ctx) grad)
    (.fillRect ctx 0 0 size size)
    (.from pixi/Texture canvas)))

(defn- resize-now! []
  (when-let [^js app (:app @!pixi)]
    (when (.-resize app)
      (.resize app))))

(defn- watch-host!
  "Pixi's resizeTo only listens for window resizes. Watch the host element
  too, so the canvas follows layout changes like hiding the panel."
  [^js host]
  (some-> ^js @!observer (.disconnect))
  (reset! !observer nil)
  (when (and host (exists? js/ResizeObserver))
    (let [^js obs (js/ResizeObserver. (fn [_] (resize-now!)))]
      (.observe obs host)
      (reset! !observer obs))))

(defn- show-in-host! []
  (when-let [^js app (:app @!pixi)]
    (when-let [^js host @!host]
      (.appendChild host (.-canvas app))
      (set! (.-resizeTo app) host)
      (watch-host! host))))

(defn attach!
  "Called by the React stage component when its element mounts."
  [el]
  (reset! !host el)
  (show-in-host!))

(defn detach!
  "Called by the React stage component when its element unmounts."
  []
  (reset! !host nil)
  (watch-host! nil)
  (when-let [^js app (:app @!pixi)]
    (set! (.-resizeTo app) nil)
    (.remove (.-canvas app))))

(defn create!
  "Start Pixi once. `on-tick` is called every frame with the Pixi ticker."
  [on-tick]
  (when-not @!pixi
    (let [^js app (pixi/Application.)]
      (reset! !pixi {:app nil})
      (-> (.init app #js {:background            background-color
                          :antialias             true
                          :preference            "webgl"
                          ;; needed so trails can draw over the last frame
                          :preserveDrawingBuffer true
                          :autoDensity           true
                          :resolution            (or js/window.devicePixelRatio 1)
                          :width                 800
                          :height                800})
          (.then
           (fn []
             (let [^js fade      (-> (pixi/Graphics.)
                                     (.rect 0 0 1 1)
                                     (.fill #js {:color background-color}))
                   ^js container (pixi/ParticleContainer.
                                  #js {:dynamicProperties #js {:position true
                                                               :vertex   true
                                                               :color    false}})
                   ^js stage     (.-stage app)]
               (set! (.-blendMode container) "add")
               (.addChild stage fade)
               (.addChild stage container)
               (reset! !pixi {:app       app
                              :fade      fade
                              :container container
                              :texture   (glow-texture)
                              :world     nil})
               (.add (.-ticker app) (fn [ticker] (on-tick ticker)))
               (show-in-host!))))))))

(defn aspect
  "Width / height of the canvas, or nil before it has a size."
  []
  (when-let [^js app (:app @!pixi)]
    (let [^js screen (.-screen app)
          w          (.-width screen)
          h          (.-height screen)]
      (when (and (pos? w) (pos? h))
        (/ w h)))))

(defn- sync-particles!
  "Match the sprites to a new world (respawned, grown by the brush) or new
  colours. Sprites are reused and re-tinted; only the difference in number
  is added or removed, so spraying particles in stays cheap."
  [world colors]
  (let [{:keys [n types]} world
        state             @!pixi
        tints             (if (= colors (:colors state))
                            (:tints state)
                            (mapv palette/hex->int colors))
        texture           (:texture state)
        ^js container     (:container state)
        particles         (.-particleChildren container)
        m                 (.-length particles)]
    (when (> m n)
      (.removeParticles container n m))
    (dotimes [i (min m n)]
      (set! (.-tint ^js (aget particles i)) (nth tints (aget types i) 0xffffff)))
    (loop [i m]
      (when (< i n)
        (.addParticle container
                      (pixi/Particle. #js {:texture texture
                                           :anchorX 0.5
                                           :anchorY 0.5
                                           :tint    (nth tints (aget types i) 0xffffff)}))
        (recur (inc i))))
    (.update container)
    (swap! !pixi assoc
           :world world
           :colors colors
           :tints tints
           ;; the types the sprites are tinted for, to spot transmutations
           :drawn (js/Uint8Array.from types))))

(defn- retint-changed!
  "Re-tint sprites whose particle changed type since the last frame. Tint
  is a static property, so the container needs an update when any did."
  [world]
  (let [state         @!pixi
        tints         (:tints state)
        ^js drawn     (:drawn state)
        ^js container (:container state)
        {:keys [n types]} world
        particles (.-particleChildren container)]
    (loop [i 0 changed? false]
      (if (< i n)
        (let [t (aget types i)]
          (if (== t (aget drawn i))
            (recur (inc i) changed?)
            (do (aset drawn i t)
                (set! (.-tint ^js (aget particles i)) (nth tints t 0xffffff))
                (recur (inc i) true))))
        (when changed?
          (.update container))))))

(defn draw!
  "Copy positions from the world onto the sprites, styled by the rule map's
  :colors and :look, through `view` (see `dfornika.async-life.view`).
  Particles in `held` (indices, or nil) are drawn larger."
  [world {:keys [colors look]} {:keys [zoom cx cy]} held]
  (let [state         @!pixi
        ^js app       (:app state)
        ^js container (:container state)
        ^js fade      (:fade state)]
    (when container
      (if-not (and (identical? world (:world state))
                   (= colors (:colors state)))
        (sync-particles! world colors)
        (retint-changed! world))
      (let [{:keys [n xs ys]} world
            {:keys [trail glow]} look
            ^js screen     (.-screen app)
            w              (.-width screen)
            h              (.-height screen)
            ^js background (.. app -renderer -background)
            particles      (.-particleChildren container)
            ww             (sim/width world)
            wh             (sim/height world)
            ;; pixels per world unit, across and down (equal unless the
            ;; window is more extreme than the world's aspect limits)
            sx             (/ w ww)
            sy             (/ h wh)
            ;; glow is in pixels on an 800px-wide square world, and grows
            ;; with the zoom
            scale          (/ (* glow zoom (/ (min sx sy) 800.0)) 64.0)
            zw             (* w zoom)
            zh             (* h zoom)
            half-w         (* 0.5 w)
            half-h         (* 0.5 h)]
        ;; Trails: instead of clearing, paint a translucent rectangle over
        ;; the previous frame.
        (if (pos? trail)
          (do (set! (.-clearBeforeRender background) false)
              (set! (.-visible fade) true)
              (set! (.-alpha fade) (- 1.0 trail))
              (.set (.-scale fade) w h))
          (do (set! (.-clearBeforeRender background) true)
              (set! (.-visible fade) false)))
        ;; px = W·(1/2 + zoom·offset(x/ww − cx)), with offset the shortest
        ;; wrapped difference, inlined from view/to-screen
        (dotimes [i n]
          (let [^js p (aget particles i)
                dx    (- (/ (aget xs i) ww) cx)
                dy    (- (/ (aget ys i) wh) cy)]
            (set! (.-x p) (+ half-w (* zw (- dx (js/Math.round dx)))))
            (set! (.-y p) (+ half-h (* zh (- dy (js/Math.round dy)))))
            (set! (.-scaleX p) scale)
            (set! (.-scaleY p) scale)))
        (when held
          (let [big (* 1.8 scale)]
            (dotimes [j (.-length held)]
              (let [i (aget held j)]
                (when (< i n)
                  (let [^js p (aget particles i)]
                    (set! (.-scaleX p) big)
                    (set! (.-scaleY p) big)))))))))))
