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
  The clickable attraction matrix and the force, friction and reach
  sliders sit above the tabs, so they stay in view on every tab (they
  fold away to one line). It is the only matrix in the panel: while a
  script or evolution is running it shows what's in effect, with your own
  setting small in the corner of each cell they've moved, and clicks
  change your settings. The tab bar stays at the top while the panel
  scrolls, and each group of controls folds away from its title (folded
  groups stay folded next time). The World tab has rule generators (one is a
  Checkerboard, with a slider from one phase through neutral to the
  other; the Breathe script swings it on its own), the
  particle and colour counts, and the look and sound settings. The
  Rules (EDN) tab shows the whole rule map in a code editor
  (CodeMirror, with Clojure syntax colours and bracket matching, loaded
  only when needed) and follows it as the rules change; Edit pauses it so
  you can edit the text, then Apply or Cancel. While a script or
  evolution is running, a switch picks between the live values (their
  changes included, updated twice a second) and your own settings. It
  also has saved rule sets (kept in the browser), share links and .edn
  files. The Script tab uses the same code editor. The Evolution and
  Transmutation tabs turn on and tune those layers. The panel hides with
  its Hide button or the H key, and the canvas then fills the window.
  Drag the panel's left edge to resize it (double-click to reset); the
  width is kept for next time.
  On a phone the page doesn't scroll: the canvas fills the top half,
  the matrix floats over it (the Matrix button shows or hides it), the
  physics sliders sit on the World tab, and only a tab's own contents
  scroll when they don't fit.
- **Colour cycle** (under Look and sound on the World tab): Slow, Medium
  or Fast slides every colour's hue round to the next colour's, so the
  colours travel through the particles while what they do stays the same.
  The matrix, chart and population bar follow along, and each colour
  keeps its own tone.
- **Sound** (`sound.cljs`, `audio.cljs`): off by default; turn it on
  under Look and sound on the World tab, or with M. A soft, randomised sequencer:
  each particle that changes colour (transmutation or a spontaneous
  switch) queues a note in that colour's pitch on a pentatonic scale and
  its own timbre, and a slow pulse plays a few of them, panned to where
  the changes happened. A still world is silent. A Groove slider (0 is
  straight) swings the off-beats, loosens the timing a little, adds the odd
  rest and repeated note, and moves the accents around from bar to bar. Plain Web Audio, no
  library; it costs nothing while off. A Speed slider under the toolbar runs the
  simulation from stopped to 4× (below 1× each step is shorter, above it
  more steps run per frame).
- **Zoom and pan** (`view.cljs`): scroll on the canvas to zoom toward the
  cursor (up to 20×), or pinch with two fingers on a touch screen; drag to pan (the world wraps, so there is no edge),
  and double-click or press "Reset view" to see the whole world again.
- **Brush** (`brush.cljs`): tools over the top-left corner of the
  canvas. Grab (G) picks up the particles under the brush circle and drags
  them; letting go mid-drag throws them. Add (A) sprays new particles of a
  chosen colour, up to 6000 in all. Move (Esc) is the default, where
  dragging pans. Right- or middle-dragging always pans, and the brush size
  is in screen pixels, so it works at any zoom.
- **Population chart** (`history.cljs`): a stacked chart over the canvas
  of each colour's share of the particles over the last 100 seconds of
  simulated time, sampled every quarter second, so booms and extinctions
  show. The Chart button by the canvas tools, or C, toggles it.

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
           :force 5
           :friction 0.025 ; seconds for velocity to halve
           :dt 0.02}
 :world   {:particles 1500}
 :look    {:trail 0.6 :glow 12}
 :layers  {}}
```

Missing sections are filled with defaults, and the editor lists anything
out of range before it lets you apply. A share link carries the whole map
in the URL fragment (`#rules=...`), so it needs no server.

`:layers` holds optional dynamic rules layered on top of the matrix, one
key per layer. A layer is on when its key is present, so existing rule
maps behave as before.

**Evolution** (the Evolution tab, or the `:evolution` key):

```clojure
:layers {:evolution {:fitness :crowd   ; :crowd, :kin (own colour), :mixed (other
                                       ; colours), :speed, :still, or :none
                     :mutation 0.05    ; up to ± this much change per gene per copy
                     :interval 1.0     ; seconds of simulated time between selections
                     :replace 0.05}}   ; fraction of each colour replaced each time
```

Each particle carries its own genome: a copy of its colour's row of the
matrix, which is what it actually uses. Fitness builds up between
selections (neighbours within reach, neighbours of its own colour,
neighbours of other colours, distance moved, or how little it moved).
Turned on from the tab, evolution starts with no pressure (`:none`), so
nothing changes until you pick one. At each selection, within every colour, the least fit
are replaced by copies of the fittest with small random mutations, born
beside their parent. Colour counts never change. While it runs, the matrix
above the tabs shows the average genome of each colour, with the starting
values in the corners, and "Keep evolved rules" on the Evolution tab makes that average the new matrix so it can be saved or
shared. Changing the matrix restarts evolution from it.

**Transmutation** (the Transmutation tab, or the `:transmutation` key):

```clojure
:layers {:transmutation {:rate 2.0       ; conversions per second per touch at a table value of 1
                         :contact 0.5    ; how close counts as touching, as a fraction of reach
                         :spontaneous 0.0 ; chance per second that a particle switches colour on its own
                         :table [[0 1 0] ; row i, column j: how fast colour i turns into
                                 [0 0 1] ; colour j when touched by it, from 0 to 1
                                 [1 0 0]]}}
```

Each step, a particle touched by colours that can convert it changes, with
a probability that grows with the summed rates, into the colour of one of
those particles (picked in proportion to its rate). It also takes that
particle's genome, so transmutation and evolution work together: a
successful colour spreads its rules. The table above is the "cycle"
pattern, like rock, paper, scissors, which makes travelling waves and
spirals; the tab also has reverse, random and clear patterns, a clickable
table and a live bar of how many particles each colour has. Turning
transmutation on, or changing the number of colours, starts with a
clear table, so nothing converts until you pick a pattern; spontaneous
switching can be turned up on its own without upsetting the world.

`:spontaneous` lets any particle switch, now and then, to a random other
colour, whoever it touches. It takes that colour's matrix row as its
genome. This keeps colours from dying out for good: one that loses
everywhere still gets a trickle of new members. With the "clear" table,
spontaneous switches are the only changes.

**Script** (the Script tab, or the `:script` key): rules as a
ClojureScript function.

```clojure
:layers {:script {:every 0.1   ; seconds of simulated time between calls
                  :code "(fn [{:keys [t k base]}]
  {:matrix (mmap #(* % (cos (* tau (/ t 40)))) base)})"}}
```

The function is called a few times a second, not once per pair of
particles, with the time, the matrix, the transmutation table and how
many particles each colour has. It returns any of `:matrix`, `:table`,
`:rate`, `:spontaneous` and `:physics` to use until its next call, and
`:state` to be handed back next time. A new matrix shifts every genome by
the same amount, so it works with evolution. Turned on from the tab, a
script starts blank (a function that changes nothing), and each colour
in per-colour mode starts on its own matrix row. The tab has seven examples
(Drift, Breathe, Chase wheel, Seasons, Rescue the rare, Mob the leader,
Heartbeat), a live view of everything the script is using (the matrix,
the physics and transmutation settings, and the transmutation table, next
to the rule map's own values), and a list of the inputs, outputs and
helpers. `src/dfornika/async_life/script.cljs`
documents them in full.

The Script tab has a second mode, **Per colour**, where each colour gets
its own small function instead of one function for the whole matrix:

```clojure
:layers {:script {:mode :per-color
                  :every 0.1
                  :per-color ["(fn [{:keys [me row shares]}] ...)" ; colour 0
                              nil                                  ; colour 1 keeps its matrix row
                              ...]}}
```

Each function gets its own row of the matrix (`:row`), which colour it is
(`:me`), its `:count` and `:share`, plus everything the whole-matrix
function gets, and returns a new row (or `{:row ... :state ...}`, or nil
to leave the row alone). The rows are put back together into the matrix.
The tab offers eight personalities to give colours: Shy, Social, Fickle,
Hunter, Loyal, Restless, Copycat and Evolver, and a button that gives
every colour a different one. The whole-matrix code is kept while you use
per-colour mode, and the other way round.

With evolution on, each colour's function moves its whole colour: every
particle keeps its own evolved difference from the colour's row. Each
function also gets `:evolved`, the average evolved row of its colour, so
a function can follow evolution or push against it (Evolver leans toward
it). A function that throws an error is switched off by itself, and the
tab says which colour it was.

The code runs in [SCI](https://github.com/babashka/sci), a Clojure
interpreter, sandboxed: no JavaScript, page or network access, since rule
maps travel in share links. SCI is a separate build module that the page
fetches only when a script is turned on, so it costs nothing otherwise.

Planned layers: `:drift` (the matrix wanders over time) and `:energy`
(food, birth and death). Their keys are kept in the map, and the editor
notes that they have no effect yet.

## Driving it from a program

**In the page**: `window.asyncLife` is a handle for programs: a script in
the browser console, a test driving a browser, or an AI agent driving one.
It reads the world and changes the rules through the same paths the panel
uses, so the matrix, sliders and share link follow along. Try
`asyncLife.help()` in the console.

```js
asyncLife.setRules(link)              // a rule map, as EDN or a share link
asyncLife.set('physics.reach', 0.12)  // {ok: true}; bad values give {ok: false, errors}
asyncLife.set(['matrix', 0, 1], -0.5)
asyncLife.read()      // {counts, speed, clusters, clumped, biggest, running, simSpeed, fps}
asyncLife.pause(); asyncLife.step(50); asyncLife.play()
asyncLife.caption('Trying a longer reach')  // a line over the canvas for whoever's watching
```

`read()`'s clusters (`measure.cljs`) are particles joined by chains of
near neighbours; a fresh random scatter reads about 13% clumped, and
anything that has formed 60% or more.

**Without the page**: the same simulation runs under node, as fast as the
machine goes, for experiments (`lab.cljs`, `scripts/lab.mjs`):

    npx shadow-cljs release lab
    node scripts/lab.mjs rules.edn --seconds 60
    node scripts/lab.mjs 'https://dfornika.github.io/async-life/#rules=...'
    node scripts/lab.mjs --random 5 --particles 3000 --json

It prints the readings once a simulated second. Evolution and
transmutation run as in the page; a script layer doesn't (it needs SCI,
which only the page loads). 1500 particles run at about 4× real time on a
desktop; 3000 at well under real time once big clusters form, since every
particle in one has many neighbours to feel.

## Development

Needs Node 22+ and a JDK (17+).

    npm install
    npm run dev        # shadow-cljs watch, serves http://localhost:8080

Tests (the physics and palette, under node):

    npm test

Production build into `public/`:

    npm run release

Release files carry a hash in their names (`main.1A2B3C4D.js`), so a
deploy never leaves a browser running an old copy. CI then runs
`node scripts/stamp-index.mjs` to point `public/index.html` at them; to
preview a release build locally, run it too (it edits `index.html`, so
don't commit that change).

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
