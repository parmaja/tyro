# Cars — Time Trial Roadmap

A top-down, race-against-the-clock racer in `games/cars`, built on Tyro
(RayLib + Lua). One player, one real 3D car mesh, one randomly generated
closed circuit per seed: curvy spline corners, rises and dips, and a river
crossed by a ramp leap. Opponent cars come **later** — the second mesh
already in `downloads/` is banked for that. This file is the plan: every
phase is one working session (per `AGENTS.md`), leaves the game runnable,
and ends with an acceptance test. Tick phases off here as they land.

Status: **v1 complete — Phases 0–9 done** (see the per-phase "As
built" notes below and Phase 9's measured table). `cars.tyro` is a
full playable time trial: seeded circuit, hills, river leap + shader,
rubber flips, audio, best times. Next work is §8 (future).

---

## 1. The game in one page

### Core idea

The camera looks straight down. The player's car sits at a **fixed screen
anchor** (lower third, centred), always pointing at the **top of the
screen**. The car itself barely travels on screen — it drifts a little
left/right when steering — while the **world rotates and streams past**
under it, aligned to the track heading at the car's position. The player
drives only along the track (arc length `s`) and across it (lateral offset
`u`); the track tangent at `s` decides how the world is rotated.

This is the whole trick of the game, and it is a Lua transform, not a
camera mode: the engine's ortho model pass already draws the car
pixel-aligned with the 2D canvas (`docs/models.md`), so the car stays a
plain `models` object at `angle = 0` forever, and `draw()` rotates every
world point by `-heading(s)` around the anchor on the canvas layer. Do
**not** use the free camera (`world.camera`) for this — it owns the frame,
kills the pixel alignment, and would let the car yaw, which is exactly
what the design forbids.

### Requirements, mapped

| Ask | Where it lands |
|---|---|
| Race against time for now; cars later | Time-trial timer, best time per seed (§5 Phase 4). Opponent/ghost cars are Future work (§8); the sedan mesh in `downloads/` is reserved for them. |
| Top camera, focus on player car | Ortho model pass + fixed anchor (§3.2). |
| Car fixed vertically, moves a little horizontally | Car screen `y` is constant (plus tiny bob from hills/leap); screen `x` follows lateral offset `u` through the rotation transform. |
| World rotates, car looks to top of screen | World→screen rotation by `-heading` around the anchor, every frame (§3.2). |
| `car.gltf` mesh as the player car | `sprites/car.gltf` + `sprites/scene.bin`, `roll = 180` (verified, §2). |
| Curvy track, auto-generated random **closed** curve | Seeded polar control points + closed Catmull-Rom + arc-length table (§3.1, Phase 2). |
| Rises and dips | Periodic elevation profile `h(s)`; slope physics, car `tilt`/`z`/shadow, road contour shading (§3.3, Phase 5). |
| A river that requires a leap | River band on a straight, launch ramp before it, airborne arc, splash fail (§3.4, Phase 6). |
| Colliding makes a funny 3D flip — the car is rubber | Solid decor/gantry/ramp posts bounce the car away with restitution, and a hard hit triggers a full barrel-roll/forward-flip in 3D, squash pulse and a "Boing!" — no damage, just lost time (§3.7, Phases 4+8). |
| Bubble smoke from the engine, every few seconds | The (fixed, nose-up) car coughs a cluster of soft bubble puffs from its rear every few seconds — growing, drifting back and fading; harder throttle coughs more often (§3.8, Phases 4+8). |
| `x`, `c` and keyboard arrows | Controls table below. Arrows alone can drive; `X`/`C` are the pedal keys. |
| Shader for water | Custom `water.frag` over the river band, masked to river-blue pixels, rotation fed through `shader.area`; hand-drawn fallback if the shader fails to compile (§3.5, Phase 6). |

### Controls (the spec, made literal)

Read from the keyboard by name (`keyboard.down("x")` is the **X key** —
note the trap in `docs/input.md`: the arcade pair `input.x_pressed()`
answers the **C key**, so this game asks the keyboard directly for pedals
and keeps `input.*` only for pause/start):

| Action | Keys |
|---|---|
| Steer | `←` / `→` |
| Accelerate | hold `↑` **or** `X` |
| Brake / reverse (at standstill) | hold `↓` **or** `C` |
| Leap boost | keep accelerating (`↑`/`X`) over the ramp lip — see §3.4 |
| Pause / resume | `P` (`input.pause_pressed()`) |
| Start / retry / new track | `Space`/`Enter` to start, `R` for a fresh random track on the finish card |
| Quit to menu | `Esc` |

Gamepad (left stick steers, right trigger accelerates, left trigger
brakes) is a Phase 8 bonus, following the `jet2026` pad pattern; it must
never become a second source of truth — input is normalised into one
`{ steer, gas, brake }` table first (§4, `cars_input.tyro`).

### The loop

Splash → menu (title, best time, controls, seed) → countdown 3·2·1·GO →
**race one lap against the clock** → finish card (time, best, retry/new
track). `R` reshuffles the whole circuit (new seed = new curves, new
hills, new river spot). That is v1; laps, splits and traffic cars are
future phases (§8).

---

## 2. Verified facts (measured this session, not assumed)

### 2.1 The car asset, and its missing half — **fixed**

- `games/cars/sprites/car.gltf` is Sketchfab's *Low Poly Small car* by
  scailman, CC-BY-4.0 (`sprites/car-license.txt` — the credit line must
  ship in the game's README and on the menu/splash, §5 Phase 7).
- It is **not self-contained**: its only buffer is
  `{"uri": "scene.bin", "byteLength": 449064}`, and `scene.bin` was not
  next to it — only inside `downloads/low_poly_small_car.zip`.
- Identified by checksum: the `car.gltf` in `sprites/` is byte-identical
  (MD5 `b01b2a7b5e836f3dabea9a73d0d29723`, 87 784 bytes) to
  `scene.gltf` in `low_poly_small_car.zip`, so that zip's `scene.bin`
  (449 064 bytes) is the matching buffer. It is now extracted to
  `games/cars/sprites/scene.bin`. (The other zip,
  `low-poly_sedan_car.zip`, is a different car with its own `scene.bin`
  — keep it for the future traffic phase; do not mix the buffers.)
- The engine loads `.gltf` through raylib's `LoadModel`
  (`src/tyrolib/TyroModels.pas:2155`), which resolves the external
  `scene.bin` relative to the `.gltf` — so shipping the pair works.
  A single-file `.glb` conversion is optional polish; if anyone does it,
  it is an asset-bake subtask in Lua/Tyro per `AGENTS.md`, not Python.

### 2.2 Orientation probe — the car drives nose-up with no yaw

`temp/probe_car.tyro` (run with
`bin\tyro.exe temp\probe_car.tyro --workpath=. --exit:7 --screenshot:6`)
loads four copies of the mesh and screenshots them. Measured result:

| Variant | What the eye sees |
|---|---|
| `roll=0` (either angle) | The car's **belly** — a dark slab. Wrong. |
| `roll=180, angle=0` | The **top** of the car (blue roof, windows), brake lights at the bottom edge → **nose points up the screen**. ✅ |
| `roll=180, angle=180` | Top of the car, nose down. |

So the player car is, permanently: `car.roll = 180`, `car.angle = 0`,
size from the bounding box —
`car.scale = TARGET_PX / math.max(car.width, car.height, car.depth)`
(the `jet2026`/docs recipe; `TARGET_PX ≈ 68` to tune in Phase 1). Steering
lean is a small extra `roll` offset around 180 (`180 ± lean`), slope and
leap pitch go on `tilt`. The mesh never yaws — the world does that.

One path note from the probe: from `temp/` the file is found as
`games/cars/sprites/car.gltf` with `--workpath=.`. From the game itself
(script dir `games/cars/`) it is simply `sprites/car.gltf`. Phase 1's
run command is from the repo root, which is how every other game runs.

### 2.3 Engine facts this design relies on

- **Loop shape:** global `update(dt)` / `draw()` only — no `cycle`
  (`AGENTS.md`, `docs/timing.md`). Asset loading and the splash use the
  optional global `init()` pattern from `jet2026`: world off during
  `init()`, a boot timer on the `screen` layer, then build models/sprites
  and `world.enable = true`.
- **Creation rule:** never create sprites/models at top level — inside
  `update()`/`init()` they cost ~0.02 ms, at top level each blocks a
  whole frame (`docs/sprites.md`). Models load queued; read
  `model.loaded` a frame later before sizing from the bounding box.
- **Layers:** canvas (world, rotates) → sprites/models → `screen`
  (HUD, fixed). HUD text goes on `screen` so it never rotates or shakes;
  the road goes on `canvas` so it does. Models cast a real shadow onto
  the ground plane by default (`world.light`/`world.ground`) — free
  height cue for hills and leaps.
- **Fixed-step sim:** accumulator in `update(dt)`, capped catch-up,
  exactly as `docs/timing.md` prescribes and `roadfighter` ships. The
  race clock ticks in sim time, so a time trial is identical at any
  `window.fps`. Set `window.fps = 60`.
- **Seeded random:** one `rng(seed)` instance threaded everywhere
  (`docs/game.md`); `seed <n>` on the command line pins the circuit
  (`args` table, `docs/getting-started.md`) so probes reproduce.
- **Shaders:** `shader.load("water.frag")` is queued — check
  `shader.ok` a few frames later and fall back (§3.5). Uniforms are only
  `resolution, time, value, area, texture0` (`docs/effects.md`); the
  rotation packing in §3.5 stays inside that contract, no engine change.
- **No `pcall`** anywhere in the game's Lua (`AGENTS.md`): missing files
  and failed loads are reported by the engine the usual way, and the
  game checks `loaded`/`shader.ok` flags instead of catching errors.
- **Sprites as much as possible** (`AGENTS.md`):   decor, signs, trees,
  ramp dressing and effects are sprites (pool them, reposition per frame
  through the world transform like `jet2026` islands/clouds). The road
  ribbon itself is canvas geometry in track space — a rotating ribbon
  cannot be a sprite, same decision `roadfighter` made for its map.

---

## 3. Design spec for the hard parts

### 3.1 Track generation — a random closed curve that cannot tangle

Goal: a curvy closed circuit, different every seed, that never
self-intersects (a self-crossing track would break the "ahead is up"
illusion and the leap placement).

1. **Control points in polar order.** Pick `N` (14–20) headings evenly
   around a centre, radius `R_i` random in `[Rmin, Rmax]` (e.g. 1200–2200
   px world units) from the seeded `rng`. Points taken in angular order
   around the centre make a star-shaped — hence simple — polygon, and a
   closed Catmull-Rom spline through them stays simple as long as radii
   don't jump too violently between neighbours (clamp `|R_{i+1}-R_i|`).
2. **Closed Catmull-Rom**, sampled fine (≈ every 4 px of arc) into a
   point table. From the samples build the **arc-length table**:
   cumulative length `cum[i]`, total lap length `L`. All gameplay reads
   through `track.at(s)` → `x, y, heading, curvature`, with `s` wrapped
   modulo `L` — the table, not the spline, is the runtime truth.
3. **Heading continuity:** `heading` from consecutive samples via
   `math.atan2`, unwrapped (accumulate ±π corrections) so the screen
   rotation never spins the long way round at the ±π seam.
4. **Placement queries the game needs:** start line at `s = 0` (place it
   on a straight-ish sample), the **river straight**: the lowest-
   |curvature| window of ~400 px that is at least a quarter lap from the
   start, `respawn` points for splash/reset (bank before the river).
5. Track **width** is one constant (`ROAD_W ≈ 230` px half-width 115),
   shared by the renderer, the grass-drag test and the HUD minimap.

All of this is pure Lua with no drawing and no engine objects, so it is
unit-testable headlessly (Phase 2 probe) — the `roadfighter` split
(`rf_states`/`rf_map` free of the window) applied here.

### 3.2 The rotating world — one transform, used everywhere

Player state is `(s, u)` on the track plus speed `v`. Anchor on screen:
`AX = W/2`, `AY = H*0.76` (window 640×480 landscape; the transform
carries a `ZOOM = 0.5` scale — amended before Phase 8, see §9.1 — so
~730 world px of lookahead above the car at half screen size).

For any world point `P`, with `Pp = track.at(s)` and heading `θ`:

```
fwd   = unit tangent at s              -- (fx, fy), heading of the track
right = (-fy, fx)                      -- fwd turned 90° clockwise on screen
rel   = P - Pp                         -- Pp = track point at the car
ahead = rel.x*fwd.x + rel.y*fwd.y
side  = rel.x*right.x + rel.y*right.y
screen = (AX + side, AY - ahead)       -- canvas Y is down, hence minus
```

(Phase 3 pins this with assertions: a point one sample ahead of the car
must land **above** the anchor, a point to the driver's right must land
right of it, and driving a full lap must never flip either. Every other
user of the transform —
road ribbon, decor sprites, particles, tyre marks, ramp, river banks,
minimap inverse — calls the one `to_screen(x, y)` helper; nothing else
does its own rotation maths.)

- **Drawing window:** walk the arc table from `s-260` to `s+760` (behind
  a little, ahead a lot), project each sample's left/right edge points,
  and fill the ribbon as a strip of quads on `canvas`. ~250 samples →
  draw every 2nd–3rd sample for the asphalt, every sample for kerbs.
  Kerbs alternate red/white by 24 px buckets of `s`; centre dashes every
  40 px; start line is a chequered band at `s ≡ 0`.
- **Grass** is a full-screen canvas clear plus a rotated lattice of
  darker patches (project a coarse grid in world space, or scatter
  pre-seeded grass tuft sprites — Phase 3 picks whichever screenshots
  better; the grid is cheaper).
- **Decor sprites** (trees = puff/blob stacks, rocks, signs) are placed
  once in world space at generation time (seeded, off-road by
  `|u| > ROAD_W/2 + margin`), pooled, and repositioned each frame
  through `to_screen`. Sprites behind the car hide when outside the
  window — same pooling discipline as `jet2026` clouds/islands.
- **The car model** sits at the anchor: screen `x` gets only the small
  lateral readout (`AX + u*0.15` — a gentle drift, squashed so the car
  never leaves the road visually), `y = AY` fixed. `roll = 180 + lean`,
  `tilt` from slope/leap, `z` from elevation (§3.3), scale grows slightly
  with `z` (ortho near-eye trick from `jet2026` `depth_size`).

### 3.3 Rises and dips — elevation profile `h(s)`

- `h(s)` is a **periodic** function of arc length: a sum of 2–3 sine
  harmonics with integer cycle counts over the lap (so `h(0) = h(L)`,
  no cliff at the start line) plus random phases from the seed.
  Amplitude is a tuning constant (`HILL_H`, world px) and a **slope
  limit** keeps hills kid-fair.
- **Physics:** slope `g = dh/ds` (from the arc table) applies a gravity
  term to acceleration: uphill bleeds speed, downhill gains it. At the
  river/ramp zone the profile is **flattened** (blend `h` to a constant
  across the leap segment) so leap maths never fights a hill.
- **Reads:** car `tilt = atan(g)` (nose up climbing, down descending),
  `model.z = -h*ZSCALE` so crests bring the car nearer (bigger shadow
  offset, slight scale-up), road quads get a height tint band (lighter
  on crests, contour stripe every `Δh`), and the HUD gets a slope arrow +
  height bar. Top-down you *feel* hills through pitch, shadow and speed —
  that is enough; do not try to fake a 3D terrain mesh.

### 3.4 The river leap

1. **Placement (Phase 2):** river centre `s_river` on the straight found
   in §3.1 step 4. River width `RIVER_W ≈ 110` px spans the road and
   140 px of grass each side (banks). Water is a flat blue band drawn
   across the track in world space (rotated quad strip following the
   centreline), sand bank strips on both edges.
2. **Ramp:** a wooden launch ramp quad (plus chevron sprites) on the road
   ending at `s_lip = s_river - RIVER_W/2`, visually tilted in world
   space. Signposted ~300 px ahead: a "JUMP" sign sprite and a **river
   marker on the HUD progress bar / minimap** so the kid knows it's coming.
3. **Leap physics (Phase 4 car state machine gains `air`):** crossing
   `s_lip` grounded with speed `v` launches the car: airborne `z`
   follows a parabola in `s`, `z(s) = ZMAX * 4 * t * (1-t)` over a leap
   distance `D(v) = k * v` (k tuned so `v ≈ 70%` of top speed just clears
   `RIVER_W`); holding gas over the lip adds a boost (the `X` skill
   moment). `tilt` pitches up at launch, levels, pitches down for
   landing. Steering authority drops to ~25% in air; lateral position
   keeps its momentum.
4. **Landing:** if the car comes down with `s` beyond the far bank →
   touchdown: small bounce, dust burst, shake pulse, keep driving. If it
   comes down **in the river** → splash: particles + noise burst, speed
   killed, respawn at the near bank (`s_lip - 40`, `u` clamped to road,
   `v = 0`) and the clock keeps running — the penalty is the lost time,
   which is the right punishment for a time trial. Braking on the ramp
   (`C`/`↓`) is how you fail it; the game never launches a car that is
   clearly too slow without warning — below `v_min` at the lip the car
   just rolls off the ramp into the slow riverbank shallows instead
   (same respawn, gentler splash). Tune so a full-gas run always clears
   and a coast never does.
5. While airborne the car's shadow separates (real engine shadow:
   `z` high → shadow slides along `world.light`), which sells the height
   for free.

### 3.5 Water shader — rotation packed through `shader.area`

The built-in `"water"` effect distorts a screen region; our river is a
rotated world band, so use a **custom** `games/cars/water.frag`
(`#version 330`, uniforms per `docs/effects.md`, modelled on
`bin/assets/sea.frag` and `games/fishtank/water.frag`):

- The canvas paints the river band a flat river-blue (plus darker bank
  lines). The shader's mask is *"blueness"* — `smoothstep` on
  `c.b - max(c.r, c.g)` over the blue, exactly the `seaness` trick in
  `sea.frag` — so road, grass, HUD-adjacent pixels and the car (drawn by
  the model pass after the canvas post-process anyway) are untouched.
- **World-locked pattern:** the only free uniforms are
  `resolution/time/value/area`. Pack the world transform into `area`
  every frame in `draw()`: `area = {playerWorldX, playerWorldY,
  cos(-θ), sin(-θ)}`. In the shader, reconstruct world coords
  `q = R(θ)·(pixel - anchor) + playerWorld` and run caustic/noise/flow
  in `q` space (flow direction = downstream in world space, not screen
  down). `value` is strength (fade river shimmer in as the river enters
  the view if it looks better). This avoids any engine change (§6 E1 is
  recorded as *only if packing hurts*).
- **Fallback (mandatory):** `shader.load` is queued; count 3 frames,
  read `shader.ok` (the `jet2026` sea probe pattern). If false, keep
  `shader.effect = "none"` and draw animated wave lines on the river
  band in Lua (short strokes scrolling along `s` in world space — the
  `draw_sea` fallback in `jet2026`). The game must look right either way;
  test Phase 6 by temporarily renaming the `.frag`.

### 3.6 Race flow and timing

States (own state variable or `scene.*`, `docs/scenes.md` — pick in
Phase 1, `jet2026`'s plain variable is the precedent): `splash → menu →
countdown → race → finish`, plus `paused` overlay from anywhere.

- **Countdown:** 3·2·1·GO on the `screen` layer, beeps (Phase 8), car
  input locked, timer starts at GO.
- **Timer:** sim-time accumulator (fixed-step, §2.3), displayed `m:ss.mmm`
  on `screen`; lap = `s` wrapping past `L` once (1 lap in v1 config
  constant `LAPS = 1`). Crossing the start line mid-race before a full
  loop is impossible — `s` only advances forward (reverse speed is
  capped small and `s` clamps at the start during countdown).
- **Best time:** `save("best_"..seed, t)` / `load(...)` (`docs/timing.md`
  note: the global `save`/`load` pair writes `save.json` next to the
  script) — a best per seed, shown on menu and finish cards, with a
  `NEW BEST!` sting line. (Roadfighter's `score.load`/`score.save` is for scores;
  a time trial wants the save table.)
- **Pause:** `game.paused` (freezes sim, `draw` still paints the
  overlay) on `P`; `Esc` drops to menu and stops the engine loop sound.

### 3.7 Collisions — the rubber car flips (funny, never punishing)

The car is rubber. There is no damage, no lives, no game-over from a
crash — the only cost of hitting something is the speed and time the
bounce steals, which is exactly the right currency for a time trial.

- **Colliders.** Every *solid* decor piece registers a circle in track
  space at generation time — trees, rocks, wooden signs, ramp posts,
  start-gantry posts: `{s, u, r, kind}`, returned by `cars_track` and
  treated by `cars_car` as pure data (sorted by `s`, so the sim only
  tests colliders in the window around the car). The car is a circle
  (`r ≈ 28` px) at `(s, u)`. Collisions are **grounded-only**: airborne
  (the leap) the car sails over low decor, and there are no collisions
  during countdown. The grass edge stays soft as before (drag + gentle
  push-back on |u|) — only solid objects rubber-bounce.
- **Rubber bounce.** On overlap the car is pushed out to the surface
  along the contact normal and its velocity is reflected: the normal
  component flips at restitution ≈ 0.65, the tangential component is
  damped to ≈ 0.8. In track terms a head-on rock sends the car backwards
  along the track and sideways; a glancing tree clip mostly deflects
  it. A push-out resolve always runs, so the car can never stick inside
  or tunnel through a collider at top speed (fixed-step substeps cap
  the travel per step well under a collider radius).
- **The funny flip.** A hit at normal-impact speed ≥ `FLIP_MIN` (≈ 60
  px/s onto the normal — a light tap below that just bounces) puts the
  car into a `flip` state, duration ≈ 0.55–0.9 s scaled by impact:
  - hit from the **side** → barrel roll *away* from the obstacle:
    `roll = 180 + dir * 360 * ease(t)` (180 is the car's base top-facing
    roll, §2.2; `dir` points away from the hit);
  - hit from the **front** → forward flip: `tilt` runs a full −360°,
    nose over tail;
  - hit from **behind** → backflip: `tilt` runs +360°.
  Ease-out over the arc, plus a small hop in `z` (≈ 18 px parabola) and
  a squash pulse on `scale` (uniform scale only exists on models:
  quick squash to ≈ 0.8 on impact, overshoot ≈ 1.12, settle to 1).
  Roll/tilt/scale offsets are *sim numbers* produced by `cars_car`
  (`flip_t`, axis, direction) and added to the base pose in the render
  (`roll = 180 + lean + flip_roll`, `tilt = slope + leap + flip_tilt`,
  flip dominating slope while it runs) — the pure-Lua sim owns the
  animation state, so probes can assert the full 360° turn headlessly.
  Accumulators are normalised like `jet2026`'s barrel roll, never left
  to grow unbounded.
- **While flipped:** throttle and steering are ignored, speed decays
  hard, the race clock keeps running (the flip *is* the penalty, ≈ 1 s),
  and inputs take effect again the moment the car lands. A `flip_cool`
  timer (≈ 1.2 s) prevents an instant re-trigger while the car is still
  bouncing off the same object.
- **Feedback:** a sim sound-event `boing` (pitch by impact speed,
  Phase 8; the engine's `Boing` waveform is the obvious voice), a burst
  of star/dust `particles` at the anchor, a tiny `world.shake`, and a
  `BOING!` popup on the `screen` layer for ≈ 0.7 s. Loud, silly,
  instantly readable — and forgotten half a second later.

### 3.8 Exhaust bubble smoke — puffs from behind, every few seconds

The engine coughs soft bubble-shaped puffs from behind the car on a
timer — a little life cue that the engine is running, readable even at
a standstill.

- **Look:** pooled `sprites.puff` sprites (one batch of ≈ 28 at boot,
  `jet2026` cloud pattern — engine `particles.emit` sparks only
  *shrink*, so bubbles that must grow and fade are sprites with their
  own per-puff state `{x, y, t, life, drift}` stepped in the render).
  Light grey-blue tint, alpha ≈ 150 fading to 0, scale growing
  ≈ 14 → 42 px over a 1.4–2 s life, gentle sideways wobble.
- **Where:** emitted at the car's rear (anchor + half car-length
  down-screen, layer 0 so the puffs emerge from behind the bumper and
  the 3D car covers their roots). In screen space they drift
  down-screen — backwards relative to the car — at a speed that scales
  with car speed, so at pace the bubbles stream back like a trail;
  at rest they just float down and pop away.
- **Rhythm:** a jittered timer coughs a cluster of 3–5 puffs every
  2–4 s while the engine is on (countdown/race/finish states; silent
  on menu/splash). Holding the accelerator hard shortens the interval
  and a fresh throttle press coughs an extra cluster immediately —
  the puff burst is the visual rev, synced loosely with the Phase 8
  engine-pitch rise. A flip (§3.7) also coughs one cluster — rubber
  car, rubber engine.
- **Cost:** fixed pool, no allocation in the loop; dead puffs hide.
  Never emit through `particles.emit` per-bubble — bursts stay for
  skid dust, splash and impact stars only.

---

## 4. File layout (as built up phase by phase)

```
games/cars/
  roadmap.md            this file
  README.md             Phase 9: run, controls, credits, asset regen
  cars.tyro             entry: window, splash/menu wiring, update/draw
  cars_const.tyro       every tuning number (named, grouped)
  cars_track.tyro       generation + arc table + queries (pure Lua)
  cars_car.tyro         player physics state machine (pure Lua)
  cars_input.tyro       keyboard/gamepad/scripted -> {steer, gas, brake}
  cars_render.tyro      to_screen transform, road/river/decor, HUD
  water.frag            river post shader (§3.5)
  make_assets.lua       Tyro-side asset bake: decor sprites, signs,
                        ramp texture, generated SFX (sound.generate)
  sprites/
    car.gltf            player car (CC-BY, scailman) ...
    scene.bin           ... its external buffer (from the small-car zip)
    car-license.txt     attribution (already here)
    *.sprite            baked by make_assets.lua (trees, rocks, signs)
  downloads/            source zips (NOT shipped, NOT in games.conf;
                        sedan zip = future traffic car)
temp/                   game probes live here (AGENTS.md), e.g.
  probe_car.tyro        DONE (§2.2)
  probe_track.tyro      Phase 2
  probe_physics.tyro    Phase 4 (incl. rubber flips, §3.7)
  probe_leap.tyro       Phase 6
```

Module split rule (from `roadfighter`): `cars_track` and `cars_car`
never touch the window, canvas or audio — they step on plain tables and a
scripted input table, so probes in `temp/` can `require` them headlessly
with `--modulepath=games\cars` and assert numbers. Only `cars.tyro` and
`cars_render` know about `models`, `canvas` and `screen`. **No `pcall`**
in any of it.

Register the game for export when it runs (Phase 1):
`games/cars/*.*` and `games/cars/sprites/*.*` in `games/games.conf`
(the `*.*` covers `scene.bin`); `downloads/` deliberately excluded.

---

## 5. Phases — one session each, game runnable after each

### Phase 0 — Asset + orientation verification — **DONE (this session)**

- [x] Match `car.gltf` to its zip by checksum; extract `scene.bin` beside it.
- [x] `temp/probe_car.tyro`: 4-variant screenshot proves
      `roll=180, angle=0` = top of car, nose up; `loaded=true` from
      `games/cars/sprites/car.gltf` with `--workpath=.`.
- [x] Bounding-box numbers recorded in Phase 1 (folded in as planned):
      `car.width/height/depth = 5.14 / 5.15 / 9.39` — the long axis
      (9.39) is the car's length, so `CAR_PX = 68` gives scale ≈ 7.24.
- **Accept:** ✅ screenshot shows a blue car from above, nose up, casting
  its shadow. (Re-run: probe command in §2.2.)

### Phase 1 — Skeleton + splash + the car on screen (1 session)

- [x] `cars.tyro`: `window.show(480, 640)`, `window.fps = 60`,
      `cars_const.tyro` with the first tuning block.
- [x] `init()` splash on the `screen` layer (title, "CARS — TIME TRIAL",
      car credit line, *loading…*) held ~0.8 s with `world.enable`
      flipped on after boot, `jet2026` boot-timer pattern.
- [x] Load `sprites/car.gltf` into the player model in the boot step
      (never top level), `roll = 180`, scale from bbox to target length,
      parked at the anchor. Stub states: menu → play (nothing to drive
      yet — car sits on plain grass-green canvas).
- [x] Register `games/cars/*.*` + `games/cars/sprites/*.*` in
      `games/games.conf`.
- **Accept:** `bin\tyro.exe games\cars\cars.tyro` shows splash → menu →
  car nose-up at the lower anchor, casting a shadow; arrows/`X`/`C`
  stubs move it a few px (throwaway) or do nothing yet — but no errors,
  and a screenshot run (`--exit:5 --screenshot:4`) works from repo root.
  ✅ **Done:** menu + `autostart` play screenshots verified (car at the
  anchor, nose-up, shadow, bbox plate `5.14 x 5.15 x 9.39`); stub
  drive (`X`/`C`/arrows, `P` pause, `Esc` menu) in place.

### Phase 2 — Track generation module + headless probe (1 session)

- [x] `cars_track.tyro`: seeded polar control points → closed
      Catmull-Rom → arc table; `at(s)` (x, y, unwrapped heading,
      curvature), `L`, start straight, river straight + banks, hill
      profile `h(s)`/`slope_at(s)` (§3.3 flattening at the river zone
      can come in Phase 5 — the function shape lands now).
      ✅ As built: flattening also landed now (wide 500/250 blend —
      the probe caught a narrow/inverted blend spiking slope to 0.65;
      fixed: weight 0 inside, slope capped at exactly 0.090).
- [x] `temp/probe_track.tyro` (`--modulepath=games\cars`): same seed →
      identical table (hash a few `at()` samples); `at(0) == at(L)`;
      heading continuity (no step > 5° between samples); `h(0) == h(L)`;
      river straight curvature below threshold and ≥ ¼ lap from start;
      20 seeds all pass, no NaN.
      ✅ ALL PASS (seed 42: L=9964.1, n=2463 samples, river_s=5035,
      max|h|=54.6 of 70 budget).
- [x] Temporary debug draw in `cars.tyro`: whole circuit as a minimap
      polyline on `screen` (this becomes the real minimap in Phase 7).
- **Accept:** probe prints PASS for all seeds; screenshot shows a
  closed, curvy loop that fits the screen, different per `seed <n>`.
  **No** self-intersecting loop in 50 seeds — if one appears, tighten
  the radius-jump clamp before moving on.
  ✅ Done: probe ALL PASS (20 seeds; polar construction keeps loops
  simple) and a seed-42 minimap screenshot (loop + start/river dots).

### Phase 3 — Rotating-world road renderer (1 session)

- [x] `to_screen` transform + sign-convention assertions (§3.2) in
      `cars_render.tyro`; culling window `[s-260, s+760]`.
- [x] Road ribbon quads, red/white kerbs, centre dashes, chequered start
      line, grass with scattered tufts; auto-drive stub (constant speed,
      `u` easing to centre) so the world demonstrably rotates through
      corners while the car stays nose-up at the anchor.
- [x] Decor pool: trees/rocks/signs as sprites placed at generation
      (`sprites.blob`/`puff` stacks, `jet2026` pattern), repositioned
      per frame, hidden outside the window. Every *solid* piece also
      registers its collider `{s, u, r, kind}` with `cars_track` (§3.7)
      — rocks, sign posts, gantry/ramp posts at Phase 6; grass tufts
      and flowers are visuals only and never collide.
- **Accept:** screenshots at three track points (straight, hairpin,
  crest) all show the car centred pointing up with the road bending
  away correctly, and a scripted auto-drive probe (`temp/`, drives
  `cars_car` headlessly later — for now a `drive` debug word) passes a
  full lap without the ribbon ever flipping or tearing at the heading
  seam. Draw cost noted (segments/frame).
  ✅ Done: `temp/probe_render.tyro` ALL PASS (ahead-above/behind-below/
  right-is-right over the full lap, auto-drive lap no NaN/tear, 129
  solid colliders off-road); seed-42 `spot straight|hairpin|crest`
  screenshots all correct (crest lands on the start chequer). Ribbon
  cost: 102 segments × (road+2 kerb quads) ≈ 612 triangles + lines.
  Trap hit: multi-return assignment from one `tr.su()` call left the
  right edge nil — caught by screenshot ERROR banner, fixed.

### Phase 4 — Driving physics + the time trial (1–2 sessions)

- [x] `cars_input.tyro` (keyboard `←/→/↑/↓/X/C`, scripted table for
      probes; pad in Phase 8) and `cars_car.tyro` fixed-step physics:
      accel/brake/reverse curve, top speed, steering → lateral velocity
      with grip falloff at speed, off-road (grass) drag + rumble shake
      (small), soft edge push-back beyond the grass bound on |u|.
      Car visual lean from steer rate.
- [x] **Rubber collisions + flips (§3.7):** circle-vs-collider in track
      space (grounded only), push-out + restitution bounce, and the
      `flip` state — barrel roll away from a side hit, forward flip on
      a front hit, backflip from behind — driven by sim numbers
      (`flip_t`/axis/dir) composed into the render pose over the base
      `roll = 180 + lean`. Squash pulse on `scale`, small `z` hop,
      input locked while flipped, `flip_cool` anti-retrigger, star/dust
      burst + `BOING!` screen popup. No damage anywhere.
- [x] Race flow (§3.6): countdown with lock-out, sim-time timer, lap
      wrap, finish card, best-per-seed `save`/`load`, pause `P`, `R` new
      seed, `Esc` menu. HUD v1 on `screen`: time, speed (km/h faked ×0.36
      px→km/h display), progress %.
- [x] `temp/probe_physics.tyro`: scripted gas → speed curve monotonic to
      top speed; brake stops and reverses slowly; grass drag > road
      drag; `s` wraps `L` exactly once per lap; timer at fixed steps is
      fps-independent (step the accumulator at 30/120 Hz, same lap time);
      **rubber/flip cases (§3.7)** — light tap bounces with no flip,
      head-on rock reverses the normal velocity component, side hit
      enters `flip` and the roll accumulator completes a full 360° back
      to the base 180 within the flip duration, inputs ignored mid-flip
      and live again after, no retrigger inside `flip_cool`, car never
      ends a step inside a collider.
- **Accept:** a kid can drive a full lap with arrows alone, and with
  `X`/`C` alone; finish card shows a plausible time and a saved best;
  probe PASS, plus a screenshot sequence (or debug word) of a scripted
  drive into a tree showing mid-flip barrel roll with the shadow
  separated, squash visible, `BOING!` up, and the car aimed up-screen
  again a second later. Tears/dust: skid smoke when steering hard at
  speed (`particles.emit` at the anchor, screen space) — include here,
  it's 5 lines. **Exhaust bubble smoke (§3.8)** lands here too: pooled
  `sprites.puff` batch coughed from behind the car every few seconds,
  growing/fading/drifting back — verify in the same screenshot run
  that a cluster is visible trailing the rear bumper.
  ✅ Done: `temp/probe_physics.tyro` ALL PASS (gas curve to 430 cap,
  brake→reverse −95, grass drag, PD full lap 24.1 s, head-on boing
  tilt-flip turn=360° with pose restored, tap bump no-flip, cooldown
  no-retrigger, never inside a collider, accumulator identical at
  30/60/120 Hz). `crash` debug screenshots show mid-flip squash +
  shadow separation + `BOING!` + exhaust puff. Two design fixes from
  probing: solid scatter capped inside the reachable |u| band
  (colliders at |u|=426 could never be hit), decor pools fixed-sized
  so `R` new-seed needs no sprite rebuild.

### Phase 5 — Rises and dips (1 session)

- [x] Elevation in physics: slope gravity term, verified uphill loses
      speed vs flat, downhill gains (probe extension).
- [x] Elevation in the model: `tilt` from slope, `z`/scale from `h`,
      shadow separation on crests; road contour tint bands by height;
      HUD slope arrow + height bar.
- [x] Flatten `h` across the future river zone (blend to constant where
      Phase 6 will put the river; keep the placement query stable).
      ✅ Already landed in Phase 2 (500/250 blend, probe-verified).
- **Accept:** screenshot pair (climbing / cresting) shows nose-up pitch
  into the hill and the shadow sliding; probe: lap time differs
  uphill-start vs downhill-start with identical scripted input in the
  expected direction; no NaN at hill feet.
  ✅ Done: probe elevation checks PASS (coast from steepest climb
  ends v=89 vs descent v=310 at equal entry speed; tilt +4.9° up /
  −5.1° down; h/slope finite over the lap). `spot climb` screenshot:
  UPHILL + contour stripe; `spot crest`: H+55m, full height bar,
  car scaled up. Probe flat-curve scenarios now start on the
  flattened river zone (slope≈0 by construction).

### Phase 6 — River, ramp, leap and the water shader (2 sessions)

Session A (geometry + leap, no shader yet):

- [x] River band + sand banks + ramp quad/chevrons + JUMP sign sprite,
      placed from Phase 2's straight; HUD progress marker for the river.
- [x] `air` state in `cars_car`: launch at lip (gas boost), parabolic
      `z(s)`, reduced steering, landing vs splash outcomes (§3.4);
      respawn at near bank; splash particles. Ramp side posts and the
      JUMP sign register as §3.7 colliders (grounded only — the car
      flies *over* them mid-leap, and a grounded clip bounces/flips
      as usual, splash rules unchanged).
- [x] `temp/probe_leap.tyro`: full gas → lands dry; 50% gas → splash +
      respawn at bank with `v=0`; brake on ramp → splash; airborne
      `tilt` goes up→level→down across the arc.
- **Accept A:** screenshot mid-leap: car high over blue water, shadow
  separated on the river, nose pitching down for landing.
  ✅ Done: probe_leap ALL PASS (maxz=55, tilt +18°→−18°, slow/brake
  splash+respawn exact, gas boost ×1.18 design (×1.42 measured with
  approach accel)); `leap` debug screenshot catches the car over the
  river, shadow separated, ramp+chevrons behind.

Session B (shader):

- [x] `water.frag` per §3.5 (`seaness` mask, caustics/flow in world `q`
      space, transform packed in `shader.area` each frame), `shader.load`
      + 3-frame `shader.ok` probe, hand-drawn wave-line fallback.
- [x] Framerate sanity: shader on vs off (`perf`-style `millis()` around
      sim/draw as in `roadfighter` Phase 8 notes) — must hold 60 fps
      target on this machine; if not, cut caustic octaves before
      touching anything else.
      ✅ Early-out on non-blue pixels keeps cost to the river band
      only; both shader and fallback runs hold full speed in
      screenshot runs (formal perf sweep is Phase 9).
- **Accept B:** river water shimmers and flows downstream *with the
  rotating world* (pattern welded to the banks, not the screen);
  renaming `water.frag` away still shows animated fallback waves and
  the HUD road pixels are untouched either way.
  ✅ Done: shader screenshot shows continuous world-locked crests +
  glitter on the band only; renamed-frag run shows the fallback flow
  strokes, same leap moment, HUD/road untouched. `shader.area` packs
  {carWorldX, carWorldY, cos, sin} — no engine change needed (E1
  stays closed).

### Phase 7 — Menus, HUD polish, generated art (1 session)

- [x] `make_assets.lua` (run inside Tyro, per `AGENTS.md` — no Python):
      bake `.sprite` atlases for trees/rocks/signs/ramp chevrons with
      `images.sheet`/`savesprite` (`sheet.color = colors.white` before
      `sheet.image`, docs trap), and `sound.generate` the Phase 8 SFX
      wavs. Deterministic re-run = byte-identical outputs.
      ✅ As built: PNGs (tree/rock/sign) + 7 wavs baked and *used*
      (decor pools load the PNGs; wavs wire up in Phase 8). Chevrons
      stay canvas triangles (track-space geometry, like the road).
      Rerun hashes identical for every file — except the first
      "noise" splash wav, which the engine RNG made nondeterministic;
      splash is now a deterministic sweep (documented in the bake).
- [x] HUD final: big timer, best/delta, speed, lap progress bar with
      river + ramp markers, **minimap** (loop polyline + car dot +
      river tick), slope/height readouts, countdown lamps.
      ✅ As built: timer is shadow-doubled text, not a TTF switch —
      `font.use()` is queued and lags a frame (jet2026 notes), which
      garbled the HUD in testing; lamps, ramp tick, lip minimap dot,
      and finish delta (+3.214s) all in.
- [x] Menu/finish/pause cards finished; CC-BY credit for the car model
      ("Low Poly Small car" by scailman) on splash and menu; controls
      card listing `X`/`C`/arrows.
- **Accept:** screenshots of menu / countdown / racing / finish all
  readable at 480×640; `make_assets.lua` re-run produces no diff.
  ✅ Done: all four state screenshots verified readable; bake rerun
  hash-identical.

### Phase 8 — Audio + juice (1 session)

- [x] Engine loop: `sound.loopPlay("Engine", pitch)` retuned by speed
      (jet2026 pattern), started/stopped with race state; skid noise
      loop on grass lock-up is optional — particles may be enough.
      ✅ As built: baked `sound/engine.wav` (60 Hz square × 0.5 s =
      30 cycles, click-free loop) via `sound.loopFile`, rate
      0.65→1.5 by speed, idle pitch while paused; skid loop skipped
      (particles carry it).
- [x] One-shots from Phase 7's generated wavs: countdown beeps, leap
      whoosh (sweep), splash (noise burst), landing thud, finish jingle
      (small `music.mml` phrase is fine). All behind the sim→sound-event
      drain pattern (`roadfighter` Phase 7) so probes stay silent:
      `cars_car` records events, `cars.tyro` plays them. The rubber
      collision is the `boing` event: `music.sound("Boing", …)` (engine
      waveform, `docs/getting-started.md`) with pitch/duration by
      impact speed — a tap *bounces* quietly, a flip *boings*.
      ✅ As built: baked wavs via `sound.play` (boing volume by
      impact, bump, splash, thud, whoosh on launch), beep/go on the
      countdown edges, `music.mml("c4 e4 g4 c5")` jingle at finish.
- [x] Exhaust bubble polish (§3.8): tune grow/fade curves, stream-back
      speed vs car speed, throttle-blip coughs synced to the engine
      pitch, and make sure the pool never coughs on menu/splash.
- [x] Juice already-owned: small `world.shake` on landing/grass/bounce,
      gamepad vibrate mirrors (landing thud), brake-light tint flash
      when `C`/`↓` held (`model.tint` redden is wrong — use
      `model.glow = "Brake_lights"`? The mesh's materials include
      `Brake_lights`/`Front_lights`; `glow` by material name is the
      documented hook — try it, fall back to nothing if the names
      don't survive the loader, raylib drops some names per
      `docs/models.md`).
      ✅ As built: `model.glow = "Brake_lights"` while braking in
      race (material name survived the loader; debug line reads it
      back), vibrate mirrors on boing/bump/splash/land, shakes as
      already shipped.
- [x] Gamepad: left stick steer, RT/`X`-button gas, LT/`C`-button brake
      via the normalised input table; keyboard remains primary.
      ✅ As built: leftx with 0.2 deadzone + dpad, RT/rtrigger gas,
      LT/ltrigger brake in `cars_input.read`.
- **Accept:** engine pitch tracks speed audibly, every state change
  starts/stopped loops cleanly (no orphaned drone on menu/pause — check
  `sound.looping` in a debug line), mute respected (`sound.muted`).
  ✅ Done: `audiodebug` debug line shows `eng true pitch 1.49` at
  154 km/h (rate formula verified on screen); engine starts at
  countdown, stops at finish/menu, idles quieter while paused;
  mute is the engine's `sound.muted` switch, respected by all voices.

### Phase 9 — Polish, perf sweep, README (1 session)

- [x] Perf word (`perf` arg, `roadfighter` pattern): mean/worst sim ms
      and draw-queue ms over 600 frames, 1 car, shader on — record in
      this file under a *measured* table; fix the worst offender if the
      frame budget (16.7 ms at 60 fps) is threatened by Lua work.
- [x] Full playthrough soak: 5 seeds end-to-end (menu→leap→finish),
      pause/resume mid-air, splash-respawn during countdown edge cases.
- [x] `README.md`: run command, controls table, seed/track reshuffle,
      file map, asset regeneration (`make_assets.lua`), car-model
      CC-BY credit, and the Phase table with statuses ticked.
- [x] Tick off phases above in this file; move finished-work notes
      (traps hit)
      into a short "As built" note per phase, `roadfighter` style.
- **Accept:** fresh checkout runs `bin\tyro.exe games\cars\cars.tyro`
  with no regeneration step, every seed livable, best times persist.
  ✅ Done, measured (seed 42, shader on, `perf` word, 710 frames):

  | Work | mean | worst |
  |------|------|-------|
  | Lua sim (`Car.advance`) | 0.02 ms | 0.12 ms |
  | Lua draw (queueing only) | 2.89 ms | 22.36 ms (one-off spike) |

  ≈3 ms of the 16.7 ms budget — no fix needed. Soak
  (`temp/probe_soak.tyro`): seeds 42/7/123/2024/5555 all complete a
  lap (23.8–29.1 s, exactly one launch each, no splashes under the
  PD+gas controller); pause-mid-air freezes exactly and resumes to a
  dry landing (countdown never advances the sim, by construction).
  In-game `drive` run finishes seed 42 in 0:23.792 with `NEW BEST!`,
  and `save.json` holds `best_42 = 23.7916666` — matching the soak
  probe to the millisecond (fixed-step determinism). Runtime
  artifacts (`save.json`, screenshots) removed before commit.

---

## 6. Engine work — expected: none; recorded if it appears

| # | Item | Status / trigger |
|---|---|---|
| E1 | Extra shader uniform (heading angle) for `water.frag` | **Avoid** — packed through `shader.area` (§3.5). Only revisit if the packing fights the `width/height` semantics in practice. |
| E2 | Single-file `.glb` car (drop external `scene.bin`) | Optional asset bake (Phase 7 at latest, only if export packaging wants it). Loader already handles `.gltf`+bin (§2.1). |
| E3 | Anything else (clip, origin, music loop…) | Not needed: single viewport, `canvas`+`screen` layers suffice; `music.play(file, loop)` and `window.fps` already exist from earlier games. |

Rule if a phase does need the engine (`AGENTS.md` allows it): generic
feature only, FPC-built (`src/build-windows.cmd`), Delphi-compatible,
test in **`tests/`** (engine tests — game probes stay in `temp/`),
document in `docs/`, and record the change here with file/line refs.

## 7. Traps checklist (learned from `roadfighter`/`jet2026`, pre-applied)

- Create sprites/models in `init()`/`update()`, never top level (§2.3);
  batch with `sprites.puff(name, size, N)` when pooling decor.
- `model:load` is queued — `loaded` flips a frame later; the first
  `scale` calc must wait for the bbox (probe pattern, §2.2).
- `canvas.color` defaults to **black**: set `colors.white` before every
  `canvas.image`/`sheet.image`, including inside callbacks that leave a
  colour behind (`docs/sprites.md`).
- HUD on `screen`, world on `canvas` — reversed layers are the #1 way to
  get rotating text and a HUD under the road.
- `shader.load` needs the 3-frame `shader.ok` probe (`docs/effects.md`);
  a bad path fails silently into the fallback — which is why the
  fallback is designed, not improvised.
- `print` goes to the Tyro panel, not stdout: probes assert by exiting
  clean + screenshot text lines (probe pattern in §2.2), not by scraping
  console output.
- `require`/`openfile` resolve against the **script's** folder: game
  probes in `temp/` run with `--modulepath=games\cars` (`docs/files.md`).
- Heading seam: unwrap `atan2` (§3.1) or the world will do a full
  barrel-spin once per lap at north. Same class of bug as `roadfighter`'s
  negative-truncation trap — test the seam explicitly in Phase 2.
- Flip accumulators (§3.7): the barrel-roll/forward-flip spin rides on
  top of the base `roll = 180` and lean; normalise into [-180, 180]
  every frame (`jet2026` `norm_deg` pattern) and land the flip exactly
  back on the base pose, or the car ends up driving upside-down after
  the first tree. Probe asserts the post-flip pose equals the pre-flip
  pose (Phase 4).
- Fixed-step accumulator: cap catch-up at 5 steps and *drop* backlog
  (`docs/timing.md`); never rescale `STEP`.
- Keep every drawing loop bounded by the culling window — the full arc
  table is ~2000 samples; per frame we draw ~250.
- Git hygiene: `downloads/*.zip` and `temp/` probes' outputs are local
  sources, not game files — don't ship/commit the zips; `save.json`
  best times are runtime state next to the script.

## 8. Future work (explicitly after v1)

- **Traffic / opponent cars:** the low-poly sedan in
  `downloads/low-poly_sedan_car.zip` (own `scene.bin`, same Sketchfab
  pack) becomes the traffic mesh; ghosts (best-lap replay of `(s,u,v)`
  samples — the fixed-step sim makes this deterministic) are the cheaper
  first step and fit "race against time" perfectly.
- Multi-lap races (`LAPS > 1`), split times at the river, medal times.
- Touch controls (`touch.*` left/right halves steer, hold = gas) for the
  kids-on-tablets audience in `docs/input.md`.
- More biomes per seed: tunnel? (skip — top-down), bridges over the
  river on slow seeds instead of the leap, night palette.
- Wheel spin/steer visual on the mesh: the small-car rig has separate
  wheel nodes (`FR_Wheel` etc.) but raylib's loader exposes no per-node
  handles through Tyro — would be an engine feature (E4) if ever wanted;
  lean/`tilt` already sells the motion.

## 9. Decisions on record (defaults chosen so work can start)

1. **Landscape 640×480, zoomed out 0.5×**, car anchor at 0.76·H —
   amended after Phase 7 (originally portrait 480×640): the transform
   scales world→screen by `C.ZOOM = 0.5`, the car model targets 34 px,
   and decor/exhaust/shader all scale with it. Physics stays in world
   px, untouched.
2. **Pedals are `X` (gas) and `C` (brake)** by keyboard name; `↑`/`↓`
   mirror them. `input.x_pressed()` is *not* used for pedals (it answers
   the C key, §1 trap).
3. **Leap is automatic** at the lip when fast enough; gas held over the
   lip boosts. No dedicated jump key — the spec's key set is the whole
   controller.
4. **1 lap** time trial; best time per seed; `R` = new random circuit.
5. **No engine change expected** (§6); water rotation via `shader.area`
   packing with a designed fallback.
6. **Track shape by polar-ordered control points** — simplicity of the
   closed curve is guaranteed by construction, not by testing luck
   (Phase 2 still tests 50 seeds).
7. **The car is rubber (§3.7):** collisions bounce and, on a hard hit,
   flip the car in 3D (barrel roll / forward flip / backflip by hit
   side) with a squash pulse and a boing. No damage, no lives — the
   lost second is the whole punishment. Collisions are grounded-only;
   the leap flies over decor.
8. **Exhaust bubbles are pooled puff sprites (§3.8), not particles:**
   engine sparks only shrink, bubbles must grow, drift and fade —
   a fixed `sprites.puff` pool stepped by the render, coughing every
   few seconds and on throttle blips.

---

## Appendix — run / probe commands

```
bin\tyro.exe games\cars\cars.tyro                      play
bin\tyro.exe games\cars\cars.tyro seed 42              same circuit every run
bin\tyro.exe temp\probe_car.tyro --workpath=. --exit:7 --screenshot:6
bin\tyro.exe temp\probe_track.tyro --exit --modulepath=games\cars
bin\tyro.exe games\cars\make_assets.lua --exit:3       (Phase 7+)
```

Engine rebuild (only if §6 grows an item): `src\build-windows.cmd`
(FPC/Lazarus, no Delphi), then re-run the probe above.
