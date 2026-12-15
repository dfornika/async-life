# async-life

Particle life in ClojureScript. A few thousand coloured particles follow
one simple rule: each colour is attracted to, or repelled by, each other
colour. From that, cells, snakes, chasers and membranes emerge.

Live: https://dfornika.github.io/async-life/

## How it works

- **Physics** (`src/dfornika/async_life/sim.cljs`): particles live on a
  wrap-around unit square. Within a radius `r-max`, everything repels up
  close; further out, a triangular force pulls or pushes according to the
  attraction matrix. A uniform grid keeps neighbour lookups cheap. State is
  kept in typed arrays and updated in place.
- **Rendering** (`render.cljs`): [PixiJS](https://pixijs.com/) v8 draws
  each particle as an additive-blended glow sprite in a `ParticleContainer`
  (WebGL). Trails come from painting a translucent rectangle over the last
  frame instead of clearing it.
- **UI** (`ui.cljs`, `state.cljs`): Reagent 2 on React 19. The panel has
  rule presets, a clickable attraction-matrix editor and sliders for the
  world and the look.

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
build on every push and pull request, and deploys `public/` to GitHub
Pages on pushes to `main`. In the repository settings, Pages needs its
source set to **GitHub Actions**.

## License

Copyright © 2018–2026 dfornika

Distributed under the Eclipse Public License either version 1.0 or (at
your option) any later version.
