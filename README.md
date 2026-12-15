# async-life

Particle life in ClojureScript. A few thousand coloured particles follow
one simple rule: each colour is attracted to, or repelled by, each other
colour. From that, cells, snakes, chasers and membranes emerge.

Live: https://dfornika.github.io/async-life/

## How it works

- **Physics** (`src/dfornika/async_life/sim.cljs`): particles live on a
  wrap-around rectangle of area 1 that takes the canvas's shape, so the
  same rules behave the same in any window. Within a radius `r-max`, everything repels up
  close; further out, a triangular force pulls or pushes according to the
  attraction matrix. A uniform grid keeps neighbour lookups cheap. State is
  kept in typed arrays and updated in place.
- **Rendering** (`render.cljs`): [PixiJS](https://pixijs.com/) v8 draws
  each particle as an additive-blended glow sprite in a `ParticleContainer`
  (WebGL). Trails come from painting a translucent rectangle over the last
  frame instead of clearing it.
- **Rules as data** (`rules.cljs`): everything that shapes the simulation
  is one EDN map. The panel's sliders and matrix grid edit that map, and
  the simulation reads it every frame.
- **UI** (`ui.cljs`, `state.cljs`, `persist.cljs`): Reagent 2 on React 19.
  The Controls tab has rule generators, a clickable attraction-matrix
  editor and sliders. The Rules (EDN) tab has a live editor for the whole
  rule map, saved rule sets (kept in the browser), share links and
  .edn files. The panel hides with its Hide button or the H key, and the
  canvas then fills the window.

## The rule map

```clojure
{:name    "Snakes"
 :colors  ["#3db8f5" "#c43df5" "#f53d7a" "#f5c43d"]   ; one per type, 2 to 8
 :matrix  [[ 1.00  0.20  0.00  0.00]                  ; row i: how type i
           [ 0.00  1.00  0.20  0.00]                  ; reacts to type j,
           [ 0.00  0.00  1.00  0.20]                  ; from -1 (push)
           [ 0.20  0.00  0.00  1.00]]                 ; to 1 (pull)
 :physics {:reach 0.1      ; interaction radius, as a fraction of the world
           :inner 0.3      ; where universal repulsion ends, as a fraction of reach
           :force 10
           :friction 0.04  ; seconds for velocity to halve
           :dt 0.02}
 :world   {:particles 1500}
 :look    {:trail 0.6 :glow 12}
 :layers  {}}
```

Missing sections are filled with defaults, and the editor lists anything
out of range before it lets you apply. A share link carries the whole map
in the URL fragment (`#rules=...`), so it needs no server.

`:layers` is reserved for optional dynamic rules layered on top of the
matrix: one key per layer, such as `:drift` (the matrix wanders over
time), `:evolution` (particles carry and mutate their own rules),
`:energy` (food, birth and death) and `:transmutation` (colours convert
on contact). None are implemented yet; a layer key is kept in the map,
and the editor notes that it has no effect.

## Development

Needs Node 22+ and a JDK (17+).

    npm install
    npm run dev        # shadow-cljs watch, serves http://localhost:8080

Tests (the physics and palette, under node):

    npm test

Production build into `public/`:

    npm run release

The editor config in `.dir-locals.el` points CIDER at the shadow-cljs
`:app` build (`cider-jack-in-cljs`).

## Deploy

`.github/workflows/build-and-deploy.yml` runs the tests and a release
build on every push to any branch, and deploys `public/` to GitHub
Pages on pushes to `main`. In the repository settings, Pages needs its
source set to **GitHub Actions**.

## License

Copyright © 2018–2026 dfornika

Distributed under the Eclipse Public License either version 1.0 or (at
your option) any later version.
