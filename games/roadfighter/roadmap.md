# Road Fighter — Port Roadmap

A faithful Tyro port of the Python/SDL2 **Road Fighter** remake
(`D:\lab\python\roadfighter`) as a Lua game in `games/roadfighter`.

Status: **planning only** — nothing but this document exists yet. Every
performance number below was measured on this machine against `bin/tyro.exe`,
not estimated.

---

## 1. What the source game is

A 512×384, **~37 Hz**, single-screen vertical racer. The Python source is a
near-complete remake of the 1984 Konami coin-op.

> **Frame rate, measured:** `constants.py:39` sets `REDRAWING_PERIOD = 27` and
> `main.py:336` only steps the game when 27 ms have elapsed — that is **37 Hz,
> not 30**. All movement in the game is a *per-frame increment*
> (`MAX_SPEED = 24<<8`, `MAX_ACCEL_RATE = -48`, `SEMAPHORE_TIME = 25` ticks,
> `CAR_INTERVAL = 38` ticks). A port that runs the same numbers at 60 Hz would
> play **1.6× too fast**. See §2.5 for how the port handles this.

### Feature inventory (all verified in the Python source)

| Area | Detail | Source |
|------|--------|--------|
| Screen | 512×384, 32 bpp, redraw period 27 ms (**37 Hz**) | `constants.py:36-39` |
| Players | 1 or 2, side-by-side split viewports | `roadfighter.py` |
| Levels | 6 maps, `maps/level1..6.mg2` | `constants.MAPS` |
| Map size | 352 px wide, 57 632–65 664 px tall | measured |
| Map content | 3 202–4 003 free-positioned tile quads per level | measured |
| Difficulty | 4 game modes (`game_mode` 0–3) altering fuel & spawn rate | `game.py:323-340` |
| Fuel | `MAX_FUEL`, recharge from fuel pickups, loss on crash | `constants.py` |
| Speed | 8.8 fixed-point, `MAX_SPEED = 24<<8`, `MAX_ACCEL_RATE = -48` | `constants.py` |
| Semaphore | 5-tile start light, `SEMAPHORE_TIME = 25` ticks | `semaphore_object.py` |
| Tyre marks | Persistent skid surface, 2 px wide lines | `game.py:428-442` |
| Obstacles | oil, water, rock — per-level probability tables | `constants.py` |
| Enemies | 4 car types + fast car, each with distinct AI | `source/objects/` |
| Explosions | 12-frame 64×64 animation + particle bursts | `explosion_object.py` |
| HUD | Scoreboard, speed bars, fuel gauge, minimap, per-player score | `roadfighter.py:279-353` |
| States | presentation → konami → menu → playing → interlevel → gameover | `source/states/` |
| Audio | 23 SFX + 3 music tracks (OGG/WAV) | `sound/` |
| Extras | Key redefinition, config save | `playing_state.py` |

### The map format (reverse-engineered and verified)

`.mg2` is a whitespace token stream:

```
TILE_SOURCES n {filename}*
TILES ×256        {bankname} count {file x y w h mask_type collision_mask}*
OBJECTS n         object records (semaphore tiles are pulled from here)
MAPS n            (header words, then dx dy)
BACKGROUND n      {x y bank num}*
BACKGROUND_OBJECTS n
MIDDLEGROUND n    {x y bank num}*
MIDDLEGROUND_OBJECTS n
FOREGROUND n      {x y bank num}*
FOREGROUND_OBJECTS n
```

**The critical finding:** the level is **not a tile grid**. It is a flat list of
freely positioned quads with pixel coordinates over a 352 × ~64 000 px strip,
drawn in three layers (background / middleground / foreground). Each quad is a
source rectangle cut from one of 1–3 PNGs.

Per-level measurements:

| Level | dx × dy | Quads | Unique source rects | Worst quads in a 384 px window (bg/mid/fg) |
|-------|---------|-------|---------------------|--------------------------------------------|
| 1 | 352×64 768 | 4 003 | 25 | 28 / 12 / 5 |
| 2 | 352×63 616 | 3 857 | 22 | 9 / 12 / 6 |
| 3 | 352×65 664 | 3 669 | 6 | 17 / 9 / 0 |
| 4 | 352×57 632 | 3 202 | 12 | 9 / 12 / 2 |
| 5 | 352×61 952 | 3 740 | 18 | 9 / 12 / 12 |
| 6 | 352×63 648 | 3 770 | 14 | 9 / 12 / 5 |

So a frame needs to draw **at most ~50 quads**, never 4 000. The Python game
achieves this with a 256-bucket y-index (`quick_background` etc.) and
`get_quick_min_max()`. The port must do the same, or better.

---

## 2. Measured engine costs (this machine, `bin/tyro.exe`, Tyro 0.8)

All figures from probes in `temp/` (`probe_rf_*.tyro`). **Read the caveat
first** — it changes the whole design.

### 2.1 The `fps=30` cap distorts every timing measurement

`bin/tyro.conf` sets `fps=30`. A `Synchronize` round-trip blocks the script
thread until the main loop reaches its next frame, so **one round-trip costs
exactly one frame tick = 33.3 ms**. This is not work; it is waiting.

Measured with the cap at 30 and then at 1000, same script:

| Operation | at fps=30 | at fps=1000 | Verdict |
|-----------|-----------|-------------|---------|
| 20 × `sprites.new()` **at top level** | 636 ms | 24 ms | one blocked frame each |
| 20 × `sprites.new()` **inside `update()`** | 0.50 ms | 0.23 ms | **0.02 ms each — cheap** |
| 20 × `new()` + `load()` inside `update()` | 29.4 ms | 25.0 ms | ~1.25 ms each, real work |
| 40 × `load()` on pooled sprites | 20.0 ms | 19.9 ms | ~0.5 ms each, real work |
| `sprites.puff(name, size, 200)` | 25.2 ms | 19.4 ms | **one** round-trip for 200 |
| `images.sheet(32,32)` | 11.6 ms | 0.98 ms | one round-trip |
| `sprite:fromimage(sheet)` | 0.28 ms / 200 | 0.29 ms / 200 | **queued, ~0.0015 ms each** |
| `sprite.frame = n` | — | 0.0013 ms | free |
| `sprite.move()` | — | 0.001 ms | free |

**Conclusion:** the earlier "33 ms per sprite" reading was an artefact of the
frame cap plus top-level calls. The real rules are:

1. **Never create sprites at top level.** Create them inside `update()` (or
   after the first frame), where a round-trip costs 0.02 ms.
2. **Batch anyway.** `sprites.puff(name, size, N)` allocates N sprites in one
   round-trip and caps at 512 per call.
3. **`sprite:fromimage(sheet)` is the free path** — queue-only, no round-trip.

### 2.2 Rendering cost (cap lifted, so the numbers are real headroom)

**These are a synthetic estimate, not this game.** They were measured before
the port existed, with a microbenchmark of 40 quads, 24 cars and a HUD — the
right shape, but not the real thing. The measured figures for the finished
game are in Phase 8 below; use those. This table is kept because it is what
justified the architecture (render is not the bottleneck), and that
conclusion held.

| Scene | Result |
|-------|--------|
| 50 sprites | 885 fps |
| 150 sprites | 724 fps |
| 300 sprites | 473 fps |
| 500 sprites | 250 fps |
| Realistic Road Fighter frame (40 level quads + 24 cars + 200 tyre rects + HUD) | **664 fps** |
| 120 `canvas.image()` blits + 60 rects | 949 fps |

Rendering is **not** the bottleneck. A 30 Hz game has ~15× headroom over the
worst-case frame; a 60 Hz render still has ~7×.

### 2.3 The one real rendering gap: sub-rectangle blitting

`TSprites.DrawSprite` always maps the **whole** texture
(`TyroSprites.pas:2263-2287`), and `TTyroCanvas.DrawImage` does the same
(`TyroClasses.pas:1076`). There is no `sprite.region(x,y,w,h)` and no
`canvas.image(x, y, file, srcX, srcY, srcW, srcH)`.

**But the engine already has the feature, under another name.** A `.sprite`
atlas loaded with `sprite:load()` becomes an animation, and `sprite.frame = n`
selects any frame — including frames of **different sizes**, which is exactly
what the map needs:

```
framecount = 4
frame 0 -> 32 x 128      <- road.png vertical tile
frame 1 -> 128 x 32      <- road.png horizontal tile
frame 2 -> 96 x 96
frame 3 -> 36 x 72
40 frame swaps = 0.053 ms
```

So: **bake every source rectangle into one `.sprite` atlas per level, and give
each map quad a pooled sprite whose `frame` is its rect index.** No new engine
API needed for the level.

### 2.4 The other real gap: no clipping / viewports

The Python game calls `SDL_SetClipRect` per viewport (`game.py:727,761`) and
renders 1–2 split viewports plus a scoreboard panel
(`playing_state.py:100-104`). Tyro has `TTyroCanvas.BeginClip`/`EndClip`
(scissor) in Pascal (`TyroClasses.pas:1009-1017`) but **no Lua binding** —
grepping `TyroLua.pas` for `clip`/`scissor` returns nothing.

Split-screen is a *core* feature of this game (2 players), so this is the one
engine addition the port genuinely needs.

### 2.5 Frame rate model — decision: 60 Hz render, 37 Hz fixed-step sim

The Python game's physics is **per-frame**, at 37 Hz. Three options were
considered; the port takes the third:

| Option | Effect |
|--------|--------|
| Run the per-frame numbers at 60 Hz | Plays **1.6× too fast**; fuel, semaphore and spawn timing all wrong |
| Run everything at 30 Hz | Correct speed, but 19 % choppier than the source |
| **60 Hz render + 37 Hz fixed-step sim** | **Correct speed, smoother than the source** |

The implementation is a standard accumulator inside `update(dt)`:

```lua
local STEP = 27 / 1000         -- 27 ms = REDRAWING_PERIOD, i.e. 37.04 Hz
local acc  = 0

function update(dt)
  acc = acc + dt
  local steps = 0
  while acc >= STEP and steps < 5 do   -- cap: never spiral after a stall
    step_game()                        -- one Python-equivalent tick
    acc = acc - STEP
    steps = steps + 1
  end
  if steps >= 5 then acc = 0 end       -- dropped frames: give up, do not lag
end

function draw()
  render()                             -- runs at the render rate
end
```

The accumulator must be **exact**: `dt` is a float from raylib, and the
accumulator must subtract exactly `STEP` per tick, never rescale it. If a tick
ever runs at a slightly different length than 27 ms, the 8.8 fixed-point
physics and the `SEMAPHORE_TIME`/`CAR_INTERVAL` counters drift from the
original — which the scripted cross-check in §8.5 item 16 is designed to catch.

Consequences, all of them good:

- **Every constant in `constants.py` transfers unchanged** — no rescaling, no
  re-tuning, and the game feels exactly like the original.
- Rendering is decoupled, so a slow frame costs a dropped *sim* step at worst,
  never a wrong speed.
- The `steps < 5` clamp prevents the classic death spiral: after a 1 s stall the
  game catches up at most 5 ticks instead of trying to replay 37.
- Tyre-mark and particle lifetimes, which are tick counters in the Python,
  stay tick counters here.

This needs **suggestion #8** (a per-script `fps` override) so the game can
render at 60 while `bin/tyro.conf` keeps `fps=30` for every other game.
`world.timescale` (`TyroLua.pas`, `TyroWorld.Setter`) is *not* a substitute —
it stretches `dt` uniformly and cannot decouple sim from render.

---

## 3. Gap analysis

| Python capability | Tyro today | Action |
|-------------------|-----------|--------|
| `SDL_SetClipRect` per viewport | `BeginClip` exists in Pascal only | **Add `canvas.clip(x,y,w,h)` / `canvas.clip()`** |
| Free-positioned quad draw | sprites with per-frame atlas selection | Use pooled sprites + `.sprite` frames |
| 256-bucket y-index for culling | must be written in Lua | Write it in Lua (trivial, ~20 lines) |
| `.mg2` map parsing | `openfile()` + Lua string ops | Parse in Lua at load, or pre-bake to a Lua table |
| `sprite:fromimage` for generated art | present | Use for tyre marks, HUD, particles |
| Batched sprite creation | `sprites.puff(name, size, N)` | Use it (512 max per call) |
| Per-player 8.8 fixed point | plain Lua numbers | Use integers scaled ×256 |
| OGG music | `music.mml`, `sound.play(.wav)`, `sound.generate` | Generate SFX; MML for music |
| Looping an OGG track | `music.play` is one-shot (`Looping := False`) | **Add a `loop` flag (E8)** |
| Fade overlays | `world.color` + `rectangle` with alpha, or `shader` | Use alpha rects |
| Screenshot | `screenshot()` | present |
| High scores | `score.load` / `score.save` / `top` / `add` | present |
| Config save | `save`/`load` | present |

**Engine work needed: three small bindings** — `clip` (E1), `image` on paint
sheets (E4), and a `loop` flag for `music.play` (E8) — plus documentation (E3).
Everything else exists.

---

## 4. Engine changes (Phase 0) — **implemented**

**Status: E1, E4, E8, E9, E3 and `window.fps` are all implemented, built, tested
and documented.** The notes below are the design record, kept because they
explain *why* each patch looks the way it does — and because two of them
recorded traps that cost a debugging round each. The "as built" summary with
file/line references is §6 Phase 0 (E9 is Phase 1).

Priority was strict: **E1, E4 and E8 are required; E3 is documentation that
rides along; E2 and E5–E7 are suggestions, not assumed** (all four were
rejected — see the individual notes). **E9** was added later, when Phase 1
found it.

### E1 — `canvas.clip(x, y, w, h)` / `canvas.clip()` — **required**

`TTyroCanvas.BeginClip`/`EndClip` already exist (`TyroClasses.pas:1009-1017`,
scissor mode) and are used internally by `TyroControls.pas:2679-2687`. But there
is **no Lua binding**: grepping `TyroLua.pas` for `clip`/`scissor` returns
nothing. The game needs it because the Python original calls `SDL_SetClipRect`
per viewport (`game.py:727,761`) and renders 1–2 split viewports plus a
scoreboard panel (`playing_state.py:100-104`).

Implementation — two queue objects next to `TDrawRectangleObject` in
`TyroScripts.pas`:

- `TBeginClipObject.Create(ACanvas, X, Y, W, H)` → `Canvas.BeginClip(Rect)`
- `TEndClipObject.Create(ACanvas)` → `Canvas.EndClip`

Register once in `TLuaCustomCanvas.Init` (`TyroLua.pas:2411`):

```pascal
State.Register(Name, 'clip', Self, Self.Clip_func);
```

`canvas.clip(x, y, w, h)` queues `TBeginClipObject`; `canvas.clip()` queues
`TEndClipObject`. Because it lives in `TLuaCustomCanvas`, it is available on
`canvas`, `screen` **and** paint sheets for free.

⚠️ **Trap — `BeginClip` does not honour the canvas origin.** Every draw call
offsets by the canvas origin (`DrawRectangle` → `OffsetRectangle`,
`FillRectangle` → `OffsetRectangle`, `TyroClasses.pas:1021,1030`), but
`BeginClip` passes its rect straight to `BeginScissorMode` with no offset
(`TyroClasses.pas:1009-1012`). So the queue object must offset the rect itself
before calling `BeginClip`:

```pascal
procedure TBeginClipObject.DoExecute;
begin
  Canvas.BeginClip(RectOf(fX + Canvas.Origin.X, fY + Canvas.Origin.Y, fW, fH));
end;
```

`Origin` is a public read-only `TPoint` property (`TyroClasses.pas:388`), so
this is legal. Without the offset, clipping a paint sheet or an offset canvas
would cut the wrong region — and the bug would be invisible on `screen`, whose
origin is `(0,0)`, only to appear in split-screen. The `tests/clip.tyro` probe
must therefore include a **non-zero-origin** canvas case, not just `screen`.

Also note the scissor state is **not stack-safe**: `BeginClip`/`EndClip` wrap
raylib's `BeginScissorMode`/`EndScissorMode`, so nested clips do not compose.
The port must use a strict begin/end pairing (which the Python's
`SDL_SetClipRect`-per-viewport pattern also does), and `canvas.clip()` with no
arguments must restore the full screen.

Cost: ~40 lines. Queued, so per-frame cost is just the scissor set/reset.

### E2 — `sprite:region(x, y, w, h)` — **not needed, do not build**

`TSprites.DrawSprite` maps the whole texture (`TyroSprites.pas:2263-2287`), so
this looked like a gap. It is not: a `.sprite` atlas plus `sprite.frame = n`
selects arbitrary frames **including mixed sizes**, verified round-tripping
32×128, 128×32, 96×96 and 36×72 in one atlas at 0.053 ms for 40 swaps (§2.3).
Documenting this is worth more than a new API.

### E3 — document the `update()`-only creation rule — **required docs fix**

This is the trap that produced the wrong "33 ms per sprite" number earlier in
the project. `sprites.new()` at top level blocks one whole frame (636 ms for 20
calls at 30 fps); inside `update()` it is 0.02 ms. Add to `docs/sprites.md`:
*create sprites in `update()` (or with `sprites.puff()`), never at top level —
the main loop is not pumping yet, so each call waits for a frame tick.*

### E4 — `sheet.image(x, y, file)` on paint sheets — **required for the GPLv2 plan**

This is the asymmetry that decides how the assets get converted. `canvas.image`
exists (`TyroLua.pas:4637`, registered at `:2422`), but `TLuaImage.RegisterImage`
(`TyroLua.pas:8663-8670`) registers only `clear/text/text_center/circle/
triangle/rectangle/line/point` — **no `image`**. So a paint sheet cannot
composite an external PNG, which means `make_assets.lua` cannot bake the
original art into atlases.

The fix is one line, because `Image_func` is defined on `TLuaCustomCanvas` and
already uses `Self.Canvas`:

```pascal
// in TLuaImage.RegisterImage, beside the other RegisterMethod calls
Lua.State.RegisterMethod('image', Self.Image_func);
```

Then `images.savesprite` can cut real rectangles out of the real PNGs, entirely
from Lua — satisfying `AGENTS.md` ("create assets from Lua/Tyro, not Python")
*and* the GPLv2 decision. Verify with a probe: paint sheet → `sheet.image(...)`
→ `images.savesprite` → `sprite:load` → frame sizes match the source rects.

### E5 — suggestion: `sprite:region()` **or** per-sprite `frame` for pooled map quads

Not an engine fix — a decision to make in Phase 2. With E4 in place, the level
quads come from one `.sprite` atlas per level and pooled sprites, so no API is
needed. Revisit only if profiling disagrees.

### E6 — suggestion: visible-window tilemap draw

`map.draw()` snapshots the whole grid every call (`TTiles.Capture` copies the
full `Data` array under a lock; `TyroTiles.pas` `Capture`), measured at 104 ms
per 200 queued draws on a 22×4048 map. **This game does not need it** — the
level is 3 200–4 003 free quads, not a grid, and only ~50 are visible. Worth
adding for other games, not for this one.

### E7 — suggestion: batched sprite creation

`sprites.puff(name, size, N)` already creates N sprites in one round-trip
(measured: 200 in 19.4 ms, capped at 512). Combined with the E3 rule, there is
no need for a new batching API. Do not build one.

### E8 — `music.play` cannot loop a file — **required for the port's music**

Found while checking the audio plan. `music.play(file)` is hard-wired to
**one-shot**:

```pascal
// RayClasses.pas:852
Music.MusicStream.Looping := False;
```

The Python game loops its theme forever — `Sound_create_music("sound/game_theme",
-1)` (`game.py:630`), where `-1` means infinite. There is **no** Lua way to loop
an audio file today: `sound.loopPlay(wave, freq)` only takes a *synthesised*
waveform name and frequency (`TyroLua.pas`, `LoopPlay_func`), not a file, and
`music.mml(..., true)` loops only MML melodies, not OGG streams.

So without a fix the port's music either plays once and stops (wrong) or must be
rebuilt as an MML transcription (a big, lossy job for three ~14-minute tracks).

Recommended fix — the smallest one that matches the existing API shape:

```pascal
// music.play(file [, loop])   -- loop defaults to false, so nothing else changes
Music.MusicStream.Looping := (ArgsCount >= 2) and L.ToBoolean(2);
```

That is a one-line change in `TPlayMusicFileObject` plus passing the flag
through `TLuaMusic.Play_func`. **Note:** `TRayMusic.Update` reclaims finished
streams, so a looping stream must not be reclaimed — verify that a
`Looping := True` stream is never freed while playing.

Alternative (more invasive, do not do first): add `sound.loopFile(file)` backed
by a real streaming voice. Only worth it if per-track volume control is needed.

**Done later, for the engine sound:** `sound.loopFile(file [, volume])` now
exists (the engine's loop voice decodes the file into mono floats and resamples
them with the same cursor as a waveform loop), so `sound/car_running.ogg` is the
actual engine sample rather than a synthesised `"Engine"` drone. For a file loop
`sound.loopPitch(rate)` is a speed multiplier - 1.0 is the file's own rate - so
`car.engine_pitch` is now the Python's resample factor itself. `music.play`'s
loop flag (the fix above) is still what the themes use.

### E9 — `require` cannot see past the script's own folder — **found in Phase 1**

Not foreseen when the roadmap was written; it surfaced the first time the
state machine was probed. `TLuaScript.Require_func` searches two roots:

```pascal
Roots[0] := Res.WorkPath;   // forced to the SCRIPT's folder by LoadScriptThread
Roots[1] := Res.AppPath;    // bin/
```

`--workpath=` does not help: `TTyroEngine.LoadScriptThread` overwrites
`Res.WorkPath` with `ExtractFilePath(ScriptFile)`, so the sandbox always
follows the script, not the shell. That is the right default — `require` exists
in this engine precisely to stop a script loading code from anywhere on disk.

It stranded one case that this project requires: `AGENTS.md` says a game's
tests live in `temp/`, and a game's modules live in `games/<game>/`. A probe in
`temp/` therefore could not `require` the game it was testing —
`probe_states.tyro` failed with *"'rf_states' is not a .tyro or .lua file inside
the workspace or the app folder"*.

Fix: an opt-in third root.

- `TTyroResources.ModulePath`, read from `--modulepath=<dir>` (the argument
  parser keeps the leading dash, so it lands under `-modulepath`; a
  `modulepath=` line in `tyro.conf` lands without one — both are read).
- `TTyroResources.ModuleRoot` resolves it lazily: absolute as typed, else
  relative to the shell's folder, else relative to the workspace — the same
  two-step rule `FindScriptOnCommandLine` uses for the script itself. It
  answers `''` when the folder is missing, so a typo grants nothing.
- `Require_func` appends it as `Roots[2]`.

Opt-in, appended last (so it can never shadow a workspace module), and
existence-checked. The sandbox is intact: `tests/modulepath.tyro` runs **twice**
in the suite, once with the switch (the module loads) and once without (the
same module is refused) — the second half is the point.

---

## 5. Asset plan

Two rules from `AGENTS.md` that now both apply:

- *"Use for creating assets lua/tyro from game not python, as possible"* — the
  conversion runs **inside Tyro**, in Lua, not with Python/Pillow.
- The game is GPLv2 (§5.3), so the original assets **may** be used.

Together these mean: **`make_assets.lua` reads the original PNGs and cuts them
into Tyro `.sprite` atlases**, using `sheet.image()` from **E4**. No Python is
involved at any point, and no art is redrawn by hand.

```
bin\tyro.exe games/roadfighter/make_assets.lua --exit:3
```

Pass `probe` after the script name to write `probe_rf_*` files instead of
touching the shipped art.

### 5.1 What gets generated

| Asset | From | Method |
|-------|------|--------|
| `img/road.sprite` | `graphics/road.png` | `savesprite` cutting the 25 used rects |
| `img/level1..6.sprite` | `graphics/level1..6.png` | `savesprite`, one atlas per level, rects taken from the `.mg2` |
| `img/cars.sprite` | `graphics/car1.png`, `car2.png`, `enemycars.png` | 9 player states + 4 enemy types |
| `img/fx.sprite` | `graphics/explosion.png`, `semaphore.png`, `obstacles.png`, `fuel.png` | 12-frame explosion, 5 semaphore states, 3 obstacles |
| `img/hud.sprite` | `graphics/scoreboard*.png`, `s_board*.png`, `minicar*.png` | panels, gauges, minimap |
| `img/screens.png` | `graphics/title.jpg`, `disclaimer.jpg`, `retroremakes.png`, `gameover.jpg` | full-screen art |
| `maps/level*.lua` | `maps/level1..6.mg2` | one-off bake: token stream → compact Lua tables |
| `sfx/*` | `sound/*.ogg`, `*.wav` | **copy as-is** — `sound.load`/`sound.play` decode via `RayLib.LoadSound` |
| `music/*` | `sound/game_theme*.ogg`, `menu_theme.ogg` | **copy as-is** — needs the E8 loop flag |

Only `graphics/road.png` and the level PNGs need *cropping*; the rest map to
whole files or simple grid slices.

### 5.2 Asset pipeline constraints (verified)

- `images.atlas(name, tw, th, count, dur, fn)` builds a **uniform** grid atlas.
- `images.savesprite(file, frames)` builds a **mixed-size** atlas and is the
  one to use for the level quads (verified: 4 frames of 32×128, 128×32, 96×96,
  36×72 all round-trip correctly).
- `savesprite` writes through the queue: the file does not exist until a later
  frame. **Load atlases in `update()`, not immediately after saving** (or
  `sleep(200)` between, as the probe does).
- ~~A paint sheet currently has **no** `image()` method (**E4**)~~ — **fixed.**
  `sheet.image(x, y, file [, scale])` is now registered on paint sheets (E4,
  done in Phase 0), so `make_assets.lua` can composite an external PNG.
  Two traps, both verified by `tests/sheet_image.tyro`:
  - it tints by `sheet.color`, which **defaults to black** — set
    `sheet.color = colors.white` first or the composite is a black rectangle;
  - it is queued, so a PNG written by `images.save()` earlier in the *same*
    frame does not exist on disk yet for a following `sheet.image()` to read.
    Split the bake across frames when one step feeds the next.
- `images.savesprite` wrote nothing at all when the engine ran with a window
  (its `SaveSpriteAtlas` call was gated behind `if IsConsole`). **Fixed** in
  Phase 0 — the write is now unconditional, only the failure message is gated.

### 5.3 Licensing — decision: the game is GPLv2

**The engine stays MIT. The game is GPLv2.** These are two separate works and
two separate licences, which is exactly how this is normally done:

| Work | Licence | Why |
|------|---------|-----|
| Tyro engine (`src/`, `bin/`) | **MIT**, unchanged | Already is; nothing here changes it |
| `games/roadfighter/` | **GPLv2** | It derives from the GPLv2 Python game |

A GPLv2 application on an MIT engine is a well-established, permitted
combination: MIT is GPL-compatible, so the engine can be combined with GPLv2
code and the combined *game* ships under GPLv2. The engine's own source keeps
its MIT terms — you are not re-licensing Tyro, and no other game in `games/`
is affected.

Concretely:

- [x] Add `games/roadfighter/LICENSE` = GPLv2 (copy of the Python project's).
- [x] Add a `README.md` note: "Road Fighter — GPLv2. Uses the Tyro engine
      (MIT). Original game © its authors."
- [x] Do **not** touch the root `LICENSE` (MIT).
- [x] Keep the port's Lua in `games/roadfighter/` so the licence boundary is a
      directory boundary. Engine patches stay generic (see §4) and carry no
      Road Fighter code, so they remain MIT.

**What this unlocks** — the port can now convert the original assets directly
instead of re-painting them:

| Asset | Before (regenerate) | Now (convert, GPLv2) |
|-------|--------------------|----------------------|
| Maps | rebuild 6 levels by hand | parse `.mg2` once → bake to Lua tables |
| Art | repaint every tile, car, HUD | crop the existing PNGs into atlases |
| Audio | synthesize every SFX | ship the `.ogg`/`.wav` as-is |

That is a large reduction in work and a large increase in fidelity. It also
removes the main reason the art would have looked "homage-ish" rather than
faithful.

⚠️ One engine fix is still needed to do the conversion *inside Tyro* rather
than with Python — see **E4** in §4. It is a one-line binding.

---

## 6. Milestones

Each milestone is one working session (per `AGENTS.md`), leaves the game
runnable, and has a concrete acceptance test.

### Phase 0 — Engine fixes (1 session) — **DONE**

Four engine patches, all small and generic (no Road Fighter code in them, so
the engine stays MIT):

- [x] **E1** — `TClipBeginObject` / `TClipEndObject` in `TyroScripts.pas`;
      `Clip_func` in `TLuaCustomCanvas`, registered for `canvas`/`screen`/sheets
- [x] **E4** — register `image` (and `clip`) in `TLuaImage.RegisterImage`
- [x] **E8** — `music.play(file [, loop])`, passing the flag to
      `TPlayMusicFileObject` → `MusicStream.Looping`; plus
      `TRayLibSound.StopMusicFiles` so `music.stop()` also silences file music
      (a looping stream was otherwise unstoppable)
- [x] **`window.fps`** — per-script fps override (suggestion #9), queued onto
      the engine thread; required for the 60 Hz render target in §2.5
- [x] **E3** — document the `update()`-only sprite-creation rule in
      `docs/sprites.md`
- [x] Document `canvas.clip` (`docs/getting-started.md`), `sheet.image`
      (`docs/sprites.md`), `window.fps` (`docs/timing.md`) and
      `music.play(file, loop)` (`help/mml.md`)
- [x] Test in `tests/` — all three pass, and all three are wired into
      `tests/run_roadmap02.ps1`:
      - `tests/clip.tyro` — a red bar drawn while clipped to x 10..29 must stay
        inside, and a green bar drawn after `clip()` must span the full width.
        The proof sheet is a **paint sheet**, i.e. the non-zero-origin case that
        a missing offset in `BeginClip` breaks. Verified pixel by pixel with
        `temp/verify_clip.py`.
      - `tests/sheet_image.tyro` — paint sheet ← `sheet.image(png)` →
        `images.savesprite` → `sprite:load` → frame count matches. Verified with
        `temp/verify_sheet_image.py` (256 red + 256 blue pixels = both copies of
        the composited PNG).
      - `tests/music_loop.tyro` — `music.play(file, true)` and
        `music.play(file)` both accepted, `music.stop()` silences the looping
        stream.
- [x] Build with `src/build-windows.cmd` (`lazbuild`), FPC only
- **Accept:** all probes pass, the rest of `games/` still runs, no MIT header
  changes.

Two pre-existing engine bugs were found and fixed on the way, because Phase 0
could not be verified without them:

- `images.savesprite` only wrote the atlas `if IsConsole`, so it silently wrote
  nothing at all in windowed mode — exactly when a script bakes assets.
  (`images.save` already did it right: write unconditionally, gate the message.)
- `RectOf(X, Y, W, H)` is misnamed: it forwards its 3rd/4th arguments into
  `TRect.Right`/`Bottom`, so `RectOf(10, 10, 20, 40)` is a 10×30 box, not a
  20×40 one. The clip builds its rect with `Rect()` explicitly.

### Phase 1 — Skeleton + splash (1 session) — **DONE**

- [x] `games/roadfighter/roadfighter.tyro` with the state machine
      (`presentation → konami → menu → interlevel → playing → gameover`)
      — the machine itself lives in `rf_states.tyro`, free of drawing, so it
      can be stepped headlessly
- [x] Splash/loading screen: a painted boot card held for 0.6 s, then the
      presentation cards the original opens with (disclaimer → fade →
      retroremakes → fade → Konami logo → fade → menu)
- [x] `window.show(512, 384)`, `window.fps = 60`, `world.title`
- [x] Register in `games/games.conf`
- [x] Placeholder coloured boxes for everything (the road, the fuel gauge)
- [x] The two clocks of §2.5: a 60 Hz render loop over a 37.04 Hz fixed-step
      simulation, with the catch-up capped at 5 steps and the backlog dropped
      rather than lagged
- [x] One seeded `rng(seed)` instance (`G.rand`), chosen by `seed <n>`
- [x] `level <n>` and `state <name>` command-line words, so a screenshot run
      can reach any state without playing through the cards
- [x] High score through `score.load`/`score.save` into
      `roadfighter.hi`, like every other Tyro game
- **Accept:** runs, cycles every state, no errors. Verified by
  `temp/probe_states.tyro` (17 checks: every transition, its tick count, the
  fuel drain, the exact state trail, and seed reproducibility) and by a
  screenshot of each state.

**As built, and one engine gap found on the way.** The Python original's
`interlevel_cycle()` has four sub-states; for level 1 it jumps straight to
sub-state 3, which holds `INTERLEVEL_TIME * 5` ticks. The slice keeps the card
and that hold, so the card is 125 ticks, not the 75 a first guess assumed —
the probe caught it.

The gap: `require()` searched only the workspace (which the engine forces to
the **script's own folder**) and the app folder. That is the right sandbox,
but it stranded the exact case this project mandates — `AGENTS.md` says a
game's tests live in `temp/`, so a test could not `require` the game's own
modules in `games/<game>/`. Fixed with a generic, opt-in **`--modulepath=<dir>`**
(the roadmap's `E9`): one extra root appended after the two existing ones,
existence-checked so a typo widens nothing. Documented in `docs/files.md` and
`docs/getting-started.md`, tested by `tests/modulepath.tyro` run **both with
and without** the switch — the "without" half is what proves the sandbox still
holds.

### Phase 2 — Map data + level rendering (2 sessions) — **done**

- [x] `make_assets.lua`: bake all six `.mg2` maps to `maps/levelN.lua`, quads as
      `{x, y, bank, num}` per layer plus a rect table. Verified quad-for-quad
      against the Python at 30 camera positions per level (`temp/rf_verify_bake.py`).
- [x] `rf_map.tyro`: `M.load`, `M.quick_min_max` (the 256-bucket y-index), and
      `M.draw(L, sx, sy, vp_w, vp_h, on_middle)` painting background →
      on_middle → foreground in the original's order (`game.py:731-745`).
- [x] Camera follow with the Python's `fy` formula (`game.py:709-712`).
- [x] Tile masks: 47 of the 55 rects need one; the baker emits each rect's mask
      corner (`mx = sx + w`) and `rf_map` draws those through `canvas.image`'s
      9-argument masked form.
- **Not** a pooled sprite layer per viewport. The Python interleaves layers with
  the cars and tyre marks (`game.py:731-745`), and the engine composites the
  canvas *below* sprites — so a sprite pool cannot reproduce the order. The map
  draws through the canvas queue instead, which is also cheaper: one cached
  texture per PNG rather than an atlas.
- **Accept:** ✅ all six levels are **pixel-exact** against an independent
  Python reference compositor (`temp/rf_verify_levels.py`): each differs from
  the reference by exactly 2048 px, which is precisely the 32×64 stand-in box
  where the car will go, and **zero** pixels outside it.

### Phase 3 — Player car (1 session) — **physics done, visuals pending**

- [x] 8.8 fixed-point physics (`MAX_SPEED 24<<8`, `MAX_ACCEL_RATE -48`,
      `BRAKE_RATE 16`, `MAX_HSPEED 768`, `BOUNCE_HSPEED 880`). Verified
      tick-for-tick against the Python original's own `CPlayerCarObject` over a
      300-tick scripted run (`temp/probe_drive.tyro` + `temp/probe_drive_py.py`
      + `temp/probe_drive_diff.py`): **all 300 ticks identical** on position,
      both speeds, both fixed-point residues, fuel and score.
- [x] Fuel: `MAX_FUEL`, `FUEL_RECHARGE`, `FUEL_LOSS`, empty-fuel braking.
- [x] 9 visual states (straight, left/right ×1/2, crash, explosion, spin) —
      all seven car states ported (`rf_states.step_car`) and verified by
      `temp/probe_carstates.tyro`: bounce 10 ticks, explosion 75 + blink 32,
      spin angle ±45°, collision-side mapping correct. Sprites are the real
      32×32 frames from column 0 of `img/car1.png` (8 angles + wreck).
- [x] Tyre marks: a 512-entry ring buffer of segments in map space, culled by
      y and drawn between middleground and cars (`game.py:737-742`). The
      original paints into one `dx × dy` surface — 22 M px for level 1 — which
      is why the port keeps a ring instead. `M.tyre_coordinates` matches the
      original's `_TYRE_COORDS_TABLE` interpolation on **all 360 angles**
      (`temp/probe_tyrecoords_diff.py`), and marks go down *before* the
      position advance, as the original does.
- [x] Engine audio pitch tied to speed via `sound.loopPitch` — `rf_states`
      computes `car.engine_pitch` from the original's ±1-semitone factor
      (`sound.py:EngineSoundPlayer.update_pitch`), applied to the ~50 Hz
      fundamental of `sound/car_running.wav`. `roadfighter.tyro` starts the
      loop once and retunes it in place, so the drone is gapless. Checked
      against a Python recomputation on 23 ratios including both clamps:
      **0 mismatches** (`temp/probe_enginepitch_diff.py`).
- [x] **One seeded `rng(seed)` instance threaded through the game** — never call
      the global `rand()`. This outlived the replay feature it was written for
      (§9 #4): it is what makes the headless probes reproducible, and they are
      the regression suite.
- [x] Scripted input (`rf_input.script`) so a headless probe drives the
      simulation through exactly the same code path as a live keyboard.
- **Accept:** car accelerates, steers, brakes and runs dry ✅; all seven states,
      sprites, scoreboard, tyre marks and the speed-tied engine drone all
      render. Phase 3 is complete.

> Two fidelity traps found by the tick-for-tick diff, both now fixed:
> Python's `int()` **truncates toward zero** while Lua's `math.floor` rounds
> down, so every negative acceleration drifted a whole unit per tick; and the
> original clamps the car at `y = -33` at the finish line
> (`player_car_object.py:328-329`).
>
> The port has no `x` clamp in the original — the car is stopped by solid-tile
> collisions (`player_car_object.py:438-467`), which Phase 4 has now supplied:
> `step_car_collisions` tests fuel, solid, car, oil and water in the original's
> order, and the world is built by `M.set_level` so `rf_states` still never
> touches the disk.

### Phase 4 ✅ — Enemies + collision (2 sessions)

- [x] 5 enemy behaviours: normal, racer, slidder, truck, fast car
- [x] Spawn patterns per level (`_spawn_race_objects` tables)
- [x] Collision: per-pixel masks as run-lists, resolved per candidate
- [x] Explosions (12-frame) + particles
- **Accept:** traffic appears, collides, explodes; render stays ≥60 fps. ✅

Phase 4 verification (all in `temp/`, all diffed against the real Python):

| Probe | Result |
|-------|--------|
| `probe_crashseq.tyro` vs `probe_crashseq_ref.py` | **430 ticks identical** across 5 scenarios (wall crash, car crash, fuel pickup, side swipe, full explosion lifecycle), sounds included |
| `probe_enemy.tyro` vs `probe_enemy_ref.py` | 6 scenarios, 720 ticks, 0 differing |
| `probe_gap3.tyro` vs `probe_gap_ref.py` | 8 rows × 352 cells, 0 differing |
| `probe_masks.tyro` vs `probe_masks_diff.py` | 34 masks, 19 008 offsets, 0 mismatches |
| `probe_pattern.tyro` vs `probe_pattern_ref.py` | 6 level tables + 4 chance tables byte-identical |
| `probe_drive.tyro` vs `probe_drive_diff.py` | 300 ticks identical (physics unchanged) |

Three bugs the crash-sequence diff caught, all invisible to the unit probes:

1. **The player's collision mask is per-rotation-frame.** All nine frames of
   `car1.png` carry different masks; the port pinned frame 0, so a spinning
   car collided with a shape it was no longer showing. Fixed by making `rect`
   a frame strip (`O.PLAYER_TILES`) resolved through `O.object_rect`.
2. **`car_tile` divided by `8 - 1` instead of `9 - 1`.** `ntiles` is 9 (8
   angles plus the wreck) and `EXPLOSION_TILES` is 1, so the divisor is 8.
   The port put 315° on frame 6 instead of 7.
3. **The fuel constants were the pre-`init_game` ones.** `constants.py` says
   2048/384/256, but `CGame.init_game` unconditionally overwrites them to
   2500/400/225 for mode 0 — and differently per mode — before scaling by the
   fuel factor. Added `C.MODE_FUEL` + `C.apply_mode`.

### Phase 5 ✅ — Obstacles, fuel (1 session)

- [x] Oil (spins), water (slows), rock (solid) with per-level probability
- [x] Fuel pickups + gauge + bonus ladder (300 → 500 → 800 → 1000)
- [x] Semaphore 5-state start sequence, `SEMAPHORE_TIME * 7` start delay
- **Accept:** full race start-to-goal works.

**Notes.** The standing start is three things, and only two of them belong
to the light. The `.mg2` records where a semaphore sits (only level 1 has
one, `places = {{80, 64400}}`), which is what sets `start_delay` to
`SEMAPHORE_TIME * 7` = 175 instead of the default 50; the semaphore and the
ten-racer grid hang off that same placement. The player's own hold does
not: `CPlayerCarObject` is constructed with `init_delay = start_delay + 8`
on every level, so `start_grid` puts the car in `CAR_STATE_WAITING` even
where there is no light to watch. Getting that wrong left levels 2–6
driving off the line instantly while level 1 waited out the countdown.

### Phase 6 — HUD + 2 players + clipping (1 session)

- [x] `canvas.clip` split viewports for 1 and 2 players
- [x] Player 2 input, per-player camera
- [x] Scoreboard panel, speed bars, fuel gauge, minimap, per-player score
- **Accept:** 2-player split screen is correct, HUD readable, nothing bleeds
  across viewports.

**Done.** The split is in (`8f56b2b`): the play area divides right-to-left
with player 1 on the right, a 1 px divider, and each view scrolled by its
own camera. `fy` moved onto the car, because it is eased over three frames
and two cameras cannot share one smoothed value.

The clip needed an engine feature. `canvas.clip` takes absolute screen
coordinates while the draw calls do not, so the two viewports could not be
drawn from one set of coordinates. `canvas.origin(x, y)` / `canvas.origin()`
(`83f210d`, generic, MIT) sets a per-canvas offset that every draw call
*and* `clip` apply, so a viewport is drawn as if it started at (0, 0).

Per-player input is `8e03939`: one edge snapshot per slot, the binding
table carrying its slot as `__slot`, and `player_slot` / `keys_for` in
`rf_states` routing each car its own keys. A scripted table may carry
per-slot fields (`fire2`, `left2`) for probes.

The HUD is `e80e8a9`, and it turned up a geometry bug that had been there
since the panel was first drawn. The panel is not at a fixed x: the
original puts it at `desired_scoreboard_x`, the screen width minus 144 for
one player and minus 128 for two (`interlevel_state.py:45`), so 368 and 384
on a 512 px screen. The play area is what is left over
(`playing_state.py:100-104`) — a fixed 352 px view for one player starting
at x=16, with `scoreboard_left.png` filling the gap, and the whole 384 px
split 191/191 for two. The port had 352 and 0 for both, which left a 16 px
black band down the right edge and made the 2P views 176 px instead of 191.
`layout(n)` now computes all of it once and both the painter and the
viewport split read it.

The minimap is the window picture (`s_board11p`/`12p`, or the 2x variants
once level 6 is in sight) plus one minicar per player, blinking on
alternate eight-tick blocks and clamped to the track by `M.positions`
(`game.py:383-387`). `canvas.image` tints by `canvas.color`, so the
minicars have to set white first or the score text's red leaves them black.

The scoreboard's numbers got their own face. The original renders them with
a 16 px Comic Sans, right-aligned at `x + 103` (`roadfighter.py:328-334` -
`render_score` blits at `x - width`). The port had been drawing them
*left*-aligned from that anchor in the engine's default Terminus-18, which
is 10 px per digit: a five-digit score ran 50 px past the anchor and off the
edge of the 512 px screen, so the number was clipped and unreadable.

Terminus-14 (`bin/assets/terminus/ter-u14b.bdf`) is the face that matches
the original's metrics - 8 px advance, 7x10 ink, where Comic Sans measures
8 px and 10 px tall at this scale. The advance is a constant
(`SCORE_ADVANCE = 8`) rather than a `textwidth()` call, because
`textwidth()` reports the face the renderer is currently on and `font.use()`
is queued: inside one `draw()` it would still answer the previous frame's
font. `canvas.text` is not queued that way and does use the new face in the
same frame.

Two traps worth remembering. A `local` declared *below* a closure is
invisible to it - it resolves to a nil global, and `font.use(nil)` fails
quietly, so the numbers kept drawing in the old face. The font constants and
`score_font_id` therefore sit above the painters, near the top of the file.
And the value *band* in `scoreboard.png` is panel-relative x 23..112, not
the 18 px box the label's rule suggests: the label art is baked into the
rows above it, so a wide score has the whole band to run into.

### Phase 7 — States + audio (1 session)

- [x] Presentation, konami code, menu (with key redefinition), interlevel,
      gameover — the six states were already simulated and painted; see the
      note below on what Phase 7 actually had left to do
- [x] All SFX via `sound.load`/`sound.play` on the original `sound/*.ogg`/`*.wav`
- [x] Music via `music.play(file, true)` — the E8 loop flag
- [x] Fade transitions (`world.color` alpha rects)
- [x] High scores via `score.load` / `score.save`
- **Accept:** the whole game loop plays through 6 levels with sound.

**Audio is in.** The simulation never touches the audio device. It writes
down what should be heard - `G.sound_events` for one-shots, `G.music` /
`G.music_volume` for the track - and `roadfighter.tyro` drains both. That is
what keeps a probe headless and silent, and it is why the
music layer is idempotent: `drain_music()` compares the wanted track against
what is actually playing and only touches the device when they differ, so a
state may set `G.music` on every tick for free.

| State | Track | Loops |
| --- | --- | --- |
| menu | `menu_theme.ogg` | yes |
| interlevel | `start.ogg` | no |
| playing | `game_theme.ogg` (odd levels) / `game_theme2.ogg` (even) | yes |
| gameover | `gameover.ogg` | no |
| — (on crossing the line) | `levelcomplete.ogg` | no |

Level completion was the one piece of simulation genuinely missing, and the
sting needed it: `game.py:393-400` completes a level when no car is left on
the road with fuel (`y >= -32 and fuel > 0` cancels, `y < -32` sets). That is
`step_playing`'s `completed` scan now, and `G.reached_end` latches so the
sting fires once.

**Crossing the line also had to advance the level**, which nothing did -
the game sat on level 1 forever, so "plays through 6 levels" was not
actually true. Finishing level *n* increments `G.level` and returns to the
interlevel card (`playing_state.py:66-71`); finishing level 6 ends the game,
because there is no seventh map to load. `ensure_level()` already keys on
`G.level`, so the new map builds itself on the card's first playing tick.
The latch is cleared when the card starts (`step_interlevel`), or the second
finish would be swallowed as a repeat of the first.

Two things worth remembering about verifying audio here. A bad music path
does **not** surface: `TRayLibSound.PlayMusicFile` raises, but `ProcessQueue`
catches it and only logs `EX-QUEUE`, and even that did not reach the console
in testing - so a run with no errors proves nothing about whether the paths
were right. `temp/probe_audiofiles.tyro` reads the 21 files instead. And
`openfile()` resolves against the *script's* directory, not the working
directory, so that probe reports every file missing when run from `temp/`;
it has to be run from `games/roadfighter/`.

**Fades were already there.** The presentation and Konami cards fade with
`fade_black()` (a black rect at a `canvas.alpha`), which is what the
original's `surface_fader()` does for a uniform fade - it blends a cached
black overlay rather than touching pixels.

**The high score is a deliberate departure.** The original keeps
`high_score` in memory and starts every run from 0 (`roadfighter.py:57`), so
a player's best dies with the window. This persists it: `score.load` at
startup, `score.save` when the gameover card comes up and on the way out.
`score.save` writes only when the number is a genuine new best and answers the
best either way, so calling it repeatedly is safe. A score of 0 is never
written - that would only litter the folder on a run that never played.
`roadfighter.hi` is gitignored: it is per-machine state, not source.

Phase 7 verification (all in `temp/`):

| Probe | Result |
|-------|--------|
| `probe_music.tyro` | every state asks for the right track (menu, start, theme1/theme2 by level parity, gameover) |
| `probe_levelcomplete.tyro` | the `game.py:393-400` rule in all three cases - crossed, still driving, dry but short |
| `probe_levels.tyro` | levels 1-5 advance by one to the interlevel card, level 6 ends the game, the latch clears |
| `probe_alllevels.tyro` | all six baked maps load, build a world, and render geometry with the right theme |
| `probe_loop.tyro` | menu -> interlevel -> playing with a real map, driven by `K.script` |
| `probe_audiofiles.tyro` | 21 sound/music paths resolve from `games/roadfighter/` |
| `probe_hiscore.tyro` | the `score.load`/`score.save` round trip, and a lower score not clobbering the champion |

`probe_audiofiles` and `probe_hiscore` must be run **from
`games/roadfighter/`**, not from `temp/`: `openfile()` and the `.hi` file
resolve against the script's own directory, so from `temp/` the first
reports all 21 files missing and the second writes its champion file in the
wrong place.

### Phase 8 — Polish + optimisation (1 session)

- [x] Profile each phase; keep ≥60 fps render with 2 players (sim stays 37 Hz)
- [x] `README.md` with controls and how to regenerate art
- **Accept:** 2-player, level 1–6, 60 fps render / 37 Hz sim, no leaks.

Replay is **dropped** (decision #4). `rf_input.script` stays — it is what
lets every probe drive the simulation with no window — but nothing records a
run or plays one back.

**The budget is measured now, and the roadmap's earlier number was wrong.**
§2.2's "664 fps realistic frame" was a synthetic estimate made before the
game existed — 40 quads, 24 cars and a HUD in a microbenchmark. It never
measured this game, and `window.fps` cannot either: that is the target the
engine was asked for, not what the machine achieved.

`perf` on the command line measures the real thing. One `update()` call is
one presented frame, so the mean of the `dt` the engine hands it *is* the
achieved rate; `millis()` around the sim and the painter separates the game's
cost from the engine's. Two players, level 1:

| | mean | worst |
|---|---|---|
| Lua simulation | 0.12 ms | 2.8 ms |
| Lua draw (queueing only) | 0.16 ms | 0.9 ms |
| frame interval `dt` | 16.67 ms on a quiet machine | 18–21 ms |

About **0.3 ms of a 16.67 ms budget**, so the game is not what limits the
frame rate. On an idle machine the loop holds 60.0 fps with p95 at exactly
16.67 ms; a 120 Hz target still sustains 109–113 fps. Two players cost what
one does (0.153 vs 0.116 ms of draw): the split screen is two viewports
through `canvas.origin`, not twice the work.

**The frame tail is the host, not the port.** A control script drawing one
black rectangle shows the same bimodal distribution — p95 16.67 ms on some
runs, 40–70 ms on others, 238 ms once — and the game sits inside that
envelope. Interleaved trials make it plain: game 60.0 fps, control 48.0;
game 44.8, control 59.4. So "25% of frames over budget" was measuring the
machine. Judge the port by the sim and draw columns, and run the control
before blaming the game.

Two dead ends worth not repeating. `queue.drainms` and `queue.frames` would
give the engine's true render cost, but both are filled under
`{$ifdef diagnose}` and read 0 in Release. And pushing the target to 1000 Hz
starves the script thread — the splash never accumulates enough to boot — so
120–240 is the useful range.

The sim half is `probe_simrate`: 370 ticks per 10 s at 30, 60, 120, 144 and
240 Hz alike, and 374 after a one-second stall because the catch-up is
capped. That is the invariant the fixed-step design exists for.

---

## 7. Performance budget

Target: **60 Hz render = 16.7 ms/frame**, with the sim stepping at 37 Hz
(27 ms) via the accumulator in §2.5. Measured headroom on the realistic frame:
**664 fps = 1.5 ms/frame**, i.e. ~9 % of the 60 Hz budget.

| Item | Budget | Basis |
|------|--------|-------|
| Level quads (≤50 visible) | 0.1 ms | 150 sprites = 724 fps |
| Cars + obstacles (≤20) | 0.05 ms | measured sprite cost |
| Tyre marks (≤200 rects) | 0.3 ms | 200 rects in the 664 fps probe |
| HUD (≤20 draws) | 0.05 ms | 120 blits = 949 fps |
| Lua logic (37 Hz step) | 0.5 ms | estimate, to be profiled |
| **Total** | **~1.5 ms** | leaves ~15 ms idle at 60 Hz |

Because the sim is decoupled, a heavy *render* frame cannot slow the game down —
it can only drop a rendered frame. The sim budget is the one that matters for
correctness: 0.5 ms of Lua per 27 ms step is ~2 % of the step.

Hard rules that keep it there:

1. **Cull in Lua, not in the GPU.** Only visible quads get `visible = true`.
2. **Never touch a sprite outside the viewport.** `sprite.x = …` is cheap
   (0.001 ms) but 4 000 of them is 4 ms of pure waste.
3. **Create once, reuse forever.** `sprites.puff()` a pool in `update()`, then
   only ever change `frame`, `x`, `y`, `visible`.
4. **No `sprite:load()` in the game loop.** It is ~0.5 ms each — fine at boot,
   fatal per frame.
5. **Do not raise `fps` in `bin/tyro.conf`.** It is a global engine setting and
   other games depend on 30. The port asks for 60 per-script instead
   (suggestion #8), and runs its sim on the fixed 37 Hz step from §2.5.

---

## 8. Suggestions

Recommendations that came out of the measurement work, in priority order.

### 8.0 Engine suggestions, in one line each

Answering "any suggestions?" directly — ordered by value, with the ones I would
*not* do called out:

| # | Suggestion | Verdict |
|---|-----------|---------|
| 1 | `canvas.clip` Lua binding (**E1**) | **Do it** — 40 lines, unblocks all split-screen |
| 2 | `image` on paint sheets (**E4**) | **Do it** — one line, unblocks asset baking |
| 3 | Loop flag for `music.play` (**E8**) | **Do it** — one line, the original loops its theme |
| 4 | Document `update()`-only sprite creation (**E3**) | **Do it** — the trap that fooled us |
| 5 | Make `sprites.new()` cheap at top level | Consider — see note below |
| 6 | `sprite:region(x,y,w,h)` | **Don't** — atlas frames already do it |
| 7 | Visible-window tilemap draw | **Not for this game** — no grid here |
| 8 | Batched sprite creation API | **Don't** — `sprites.puff` exists |
| 9 | A `fps` override per script | **Needed** — the 60 Hz render target depends on it |

**On #5 (`sprites.new` at top level).** Today it blocks one frame per call
because the script runs on a worker thread and `Synchronize` waits for the main
loop. That is surprising, and a newcomer will hit it. But *fixing* it means
either creating the handle without touching GL (then loading lazily) or making
the top-level chunk run on the main thread. Both are invasive. The cheap 90%
is the documentation in #4 — recommend that first and revisit only if it keeps
biting.

**On #9 (`fps` per script) — now required, not optional.** `fps` is
engine-global (`TyroEngines.pas:2336`, `TyroClasses.pas:644` default 60,
`bin/tyro.conf` 30). The port needs 60 Hz *render* while other games keep 30, so
a per-script override is on the critical path for §2.5.

The clean shape is a write-through property that queues the change onto the
engine thread, because `SetFPS` calls raylib's `SetTargetFPS`
(`TyroEngines.pas:815-818`) and must not run on the script thread:

```lua
window.fps = 60            -- TLuaWindow.Setter -> queue -> Engine.SetFPS
```

`TLuaWindow` already has a `Setter`/`Getter` pair (`TyroLua.pas`, handling
`sizable` and `margin`), so this is a new field plus a `TQueueObject` that calls
`Engine.SetFPS` — roughly 25 lines, and it follows the existing
`TRadioPlayObject`/`TLoadSoundFileObject` pattern. Do **not** use
`world.timescale` as a substitute: it scales `dt` uniformly and cannot decouple
sim from render.

### 8.1 Do these first — they are cheap and unblock everything

1. **Bake the level as data, not as parsed `.mg2`.** The maps are a 6.5 MB
   token stream that takes real time to parse in Lua. Convert each level once
   (at authoring time) into a compact Lua table — or better, a flat
   `string.pack`-style blob — and `require` it. Loading then costs a
   `require` instead of a 16 000-token scan.
2. **One `.sprite` atlas per level, one pooled sprite per visible quad.** This
   is the single biggest architectural win: it makes the level a pool of ~60
   sprites that only change `frame`/`x`/`y`, at 0.0013 ms per frame swap.
3. **Write the culling index once, generically.** A `visible(x, y, h)` helper
   over a sorted quad list (binary search on `y`) beats the Python's 256-bucket
   table and is ~15 lines.

### 8.2 Things the Python game does that are worth *not* copying

4. **Per-pixel collision masks.** `CollisionMap` builds a `width × height`
   Python list-of-lists per tile and tests pixel-by-pixel. That is the single
   slowest thing in the Python game. Use AABB first, and only if a real overlap
   is found, test a handful of sampled points. Players will not notice.
5. **A `tyre_marks` surface the size of the whole level** (`dx × dy` = 352 ×
   64 768 = 22 M pixels per level, allocated as an SDL surface). Replace it
   with a fixed-size ring buffer of marks that follow the camera — 200 queued
   `world.rectangle` calls cost 0.3 ms and never grow.
6. **`surface_fader` on whole surfaces.** Every fade allocates and blits a full
   screen surface. A single alpha-tinted `world.rectangle` over the viewport is
   one draw call.

### 8.3 Design freedoms the engine hands you

7. **`sprite.tint` + `sprite.alpha` instead of art variants.** The Python game
   ships `car1.png` *and* `car2.png`, `sboard11p/12p/21p/22p`. Generate one set
   and tint it — `sprite.tint` is free and costs no texture memory.
8. **`particles.emit()` for the explosion debris.** The Python game has a
   hand-rolled `CParticleExplosionObject`. The engine's particle system already
   does gravity/drag/life/spread and steps itself — no per-frame code at all.
9. **`shader.effect = "glow"`** is a free, convincing arcade bloom for
   explosions and the semaphore lights. One line, no cost measured.
10. **`world.shake`** on crash is one line and adds a lot of feel the Python
    game lacks.
11. **`score.add()` / `score.top()`** already give a proper sorted high-score
    table — the Python game only keeps a single `high_score` integer.

### 8.4 Layout suggestion

12. **Keep the Python's screen geometry** (512×384, 352 px play area, 145 px
    scoreboard, 352 px split viewports). It is tuned and the art depends on it.
    Do not "improve" it to widescreen.
13. **Split the Lua into modules** — `roadfighter.tyro` (states + main),
    `rf_map.tyro` (level data + culling), `rf_car.tyro` (player physics),
    `rf_enemy.tyro`, `rf_hud.tyro`, `make_assets.lua`. `require` works and
    keeps each file readable. The Python game's `source/` split is a good model.

### 8.5 Process

14. **Land Phase 0 as its own engine commit** with tests in `tests/`. The four
    engine patches (E1, E4, E8, `window.fps`) are generic and should not ride
    along with game work — that keeps the MIT/GPLv2 boundary clean and
    reviewable.
15. **Keep the probes.** `temp/probe_rf_*.tyro` are the evidence for the budget
    in §7; rerun them after any rendering change to catch regressions.
16. **Verify the 37 Hz equivalence explicitly.** Once Phase 3 is playable,
    drive the Python game and the port with the same scripted accelerate and
    compare the distance travelled over 10 s. Any drift means the accumulator
    in §2.5 is wrong.

---

## 9. Decisions

All four open questions have been answered; the plan below reflects them.

| # | Question | Decision |
|---|----------|----------|
| 1 | Licensing | **Resolved** — game GPLv2, engine MIT (§5.3). Assets and `.mg2` maps are **converted**, not regenerated. |
| 2 | Fidelity | **Pixel-faithful.** Convert the original PNGs into `.sprite` atlases; bake the `.mg2` maps to Lua tables. |
| 3 | Scope | **Vertical slice first** — Phases 0–3 (engine fixes, splash, level 1 rendering, one drivable car), then widen. |
| 4 | Replay | **Dropped** — not wanted. The seeded RNG and scripted input stay, because the headless probes depend on them. |
| 5 | Frame rate | **60 Hz render + 37 Hz fixed-step sim** via an accumulator (§2.5). Needs the `window.fps` override. |

What each decision changes:

- **#2 (pixel-faithful)** makes **E4** mandatory and turns `make_assets.lua`
  from a painting tool into a cropping tool. It also removes the "homage" caveat
  that the earlier draft of §5 carried.
- **#3 (vertical slice)** means Phase 3 is the first *playable* milestone. Do
  not start Phase 4 until a car drives convincingly up level 1.
- **#4 (replay)** is dropped, but the RNG contract it argued for stays: all
  randomness must come from one `rng(seed)` instance threaded through the game,
  never from the global `rand()`. That is what makes the headless probes
  reproducible, and they are the regression suite — so the rule outlives the
  feature that motivated it.
- **#5 (frame rate)** promotes the per-script `fps` override from "consider" to
  **required in Phase 0**, and fixes a bug in the original plan: the Python game
  is 37 Hz, so naively running its per-frame constants at 60 would be 1.6× too
  fast.

Still worth confirming later, but not blocking:

- Key **redefinition** and config save (`configuration.py`) — port or drop?
  Default: port the config save, drop the redefinition UI.

---

## 10. Appendix — probe index

Kept in `temp/` per `AGENTS.md` (game probes live there; engine tests go in
`tests/`, which is where the 150 existing test scripts are):

| File | Answers |
|------|---------|
| `probe_rf_toplevel.tyro` | top-level vs `update()` round-trip cost |
| `probe_rf_roundtrip.tyro` | batch costs at fps 30 vs 1000 |
| `probe_rf_quant.tyro` | frame-quantisation confirmation |
| `probe_rf_scale.tyro` | draw cost vs sprite count |
| `probe_rf_frame.tyro` | realistic full-frame budget |
| `probe_rf_blit.tyro` | `canvas.image` blit cost |
| `probe_rf_mixframes3.tyro` | mixed-size `.sprite` frames |
| `probe_rf_atlasframe.tyro` | `sprite.frame` selection cost |
| `probe_rf_drain.tyro` | `fromimage` drain cost |
| `rf_mg2_full.py`, `rf_visible_max.py`, `rf_art_dims.py` | map/art analysis |

`bin/tyro.conf` was temporarily set to `fps=1000` for the uncapped runs and
**restored to `fps=30`** afterwards.
