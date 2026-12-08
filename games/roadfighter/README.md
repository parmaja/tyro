# Road Fighter — a Tyro port

A port of the 1984 Konami arcade game, following the Python/SDL2 remake in
`D:\lab\python\roadfighter`.

**This game is GPLv2** (see [`LICENSE`](LICENSE) in this folder). The Tyro
engine it runs on stays MIT — the two are compatible, and the engine patches
this port needed are generic features with no Road Fighter code in them.

## Run it

```
bin\tyro.exe games\roadfighter\roadfighter.tyro
```

Optional words after the script name:

| Word | Effect |
|------|--------|
| `seed <n>` | Pin the random stream. Same seed, same game — this is what makes the headless probes reproduce exactly |
| `level <n>` | Start at level 1..6, like the original's `--start-level` |
| `state <name>` | Start in `presentation`, `konami`, `menu`, `interlevel`, `playing` or `gameover` — skips the cards, which is how a screenshot run reaches a state |
| `players <n>` | Start a 1- or 2-player match — reaches the split screen without the menu |
| `perf` | Measure the frame budget for 600 frames, print it, and exit (see below) |
| `fps <n>` | Raise the render target — `perf` with `fps 120` shows the headroom past 60 |

```
bin\tyro.exe games\roadfighter\roadfighter.tyro state menu --exit:5 --screenshot:4
```

## Controls

| | Player 1 | Player 2 |
|---|---|---|
| Steer | `←` `→` | `A` `D` |
| Accelerate | `SPACE` | `SHIFT` |
| Pause / back | `ESC` | |
| Quit | `F12` | |

The menu's **TWO PLAYERS** entry starts a two-player race. The screen splits
down the middle with player 1 on the right, each half following its own car —
the original's layout (`game.py:689-698`).

## The two clocks

This is the one design decision worth knowing before reading the code.

The Python original ticks at **27 ms** (`REDRAWING_PERIOD`), i.e. **37.04 Hz**,
and every constant is counted in ticks of that length: fuel, the semaphore, the
car spawn interval, every fade. Running those numbers at 60 Hz would play the
whole game **1.62× too fast**.

So the port runs two clocks:

| Clock | Rate | What it drives |
|-------|------|----------------|
| render | 60 Hz (`window.fps`) | `update(dt)` and `draw()` — smoother than the source |
| simulation | 37.04 Hz (`rf_const.STEP`) | one tick of the original game per accumulator step |

`update(dt)` feeds an accumulator that steps the simulation in exact 27 ms
slices; `draw()` paints whatever the last tick produced. A "tick" in this code
always means a simulation tick, never a drawn frame.

The two rates are independent, which is the point: `probe_simrate` steps the
accumulator at 30, 60, 120, 144 and 240 Hz and gets **370 ticks per 10 s
every time** (37.037 Hz), and a one-second stall yields 374 rather than 407
because the catch-up is capped instead of replaying the backlog late.

The render budget is measured, not estimated. `perf` on the command line
reports it for two players on level 1:

```
bin\tyro.exe games\roadfighter\roadfighter.tyro state playing level 1 players 2 perf
```

| | mean | worst |
|---|---|---|
| Lua simulation | 0.12 ms | 2.8 ms |
| Lua draw (queueing only) | 0.16 ms | 0.9 ms |
| frame interval `dt` | 16.67 ms on a quiet machine | 18–21 ms |

The stable number is the work: the game spends roughly **0.3 ms of a
16.67 ms budget**, so it is not what limits the frame rate. On an idle
machine the loop holds 60.0 fps with p95 at exactly 16.67 ms; two players
cost the same as one (0.153 vs 0.116 ms of draw), because the split screen is
two viewports through `canvas.origin`, not twice the work. Pushing the target
to 120 Hz still sustains 109–113 fps, which is the real headroom.

The frame interval is the one number that moves, and it moves with the host.
A control script that draws a single rectangle shows the same bimodal
distribution — p95 16.67 ms on some runs, 40–70 ms on others — and the game
sits inside that envelope. Interleaved trials make it plain: game 60.0 fps
then control 48.0; game 44.8 then control 59.4. So judge the port by the sim
and draw columns, and compare against the control before blaming the game.
`queue.drainms` / `queue.frames` look like they would give the engine's true
render cost, but both are compiled out in Release and always read 0.

## Audio

Sound effects are data: `rf_states` appends names to `G.sound_events`, and
`roadfighter.tyro` drains them into `sound.play` through `SOUND_FILES`; the
music works the same way through `G.music` / `G.music_volume` and `MUSIC_FILES`.
Nothing in the simulation touches the audio device, so probes run silent.

The engine drone is the original's own sample, not a synthesised tone:
`sound/car_running.ogg` is looped gaplessly by the engine's `sound.loopFile` /
`sound.loopPitch` voice, and `car.engine_pitch` (set in `rf_states`) is the
Python's resample factor — 1.0 at the sample's own rate, ±1 semitone across the
speed range. The sample is quiet (peak ~0.23), so it is played at full volume,
as the original does, to stay audible over the music and effects.

The horn is the original's `sound/horn.ogg`, held down on the select key for as
long as it is pressed (game.py:643-653). `rf_states` records the held state as
`G.horn_on` (through `rf_input`'s `horn` script field, so a probe can honk
headlessly), and `roadfighter.tyro` runs it as an independent loop voice —
`sound.loopAdd` appends it to the engine's loop list, and `sound.loopStop(handle)`
removes just that voice — so the horn plays over the engine drone instead of
replacing it. The menu blips `sound/menu_move.wav` whenever the selected item
actually changes, silent at the ends of the list, matching the original.

The skid is the original's `sound/car_brake.ogg` (its `S_carskid`). While the
car spins — the two SPIN states — `rf_states` records `car.skid_on` and
`car.skid_pitch`, and `roadfighter.tyro` runs it as a third loop voice over the
drone. The original resamples the sample at 1.0 for the first 16 ticks of the
spin and 1.5 after (player_car_object.py:357-370), so the screech rises as the
spin drags on; the port retunes the live voice with `sound.loopPitch`. That is
why `car_brake.ogg` is heard as the car slides out of a collision rather than
on a plain brake key — the original has no brake sound.

## Files

| File | What is in it |
|------|---------------|
| `roadfighter.tyro` | the window, the loop, the accumulator, and every `draw_*` painter |
| `rf_const.tyro` | every number, copied name-for-name from the original's `source/constants.py` |
| `rf_input.tyro` | key bindings, press edges, "any key", key names, and scripted input for probes |
| `rf_states.tyro` | the state machine — **no drawing**, so it can be stepped and tested headlessly |
| `rf_objects.tyro` | the world: object kinds, the five enemy behaviours, the spawner, pattern and chance tables |
| `rf_collide.tyro` | per-pixel collision masks, read out of the tile sheets as run-lists |
| `rf_map.tyro` | level loading, culling, and the per-layer draw through the canvas queue |
| `make_assets.lua` | bakes the original `.mg2` maps into `maps/levelN.lua` |
| `make_sprites.lua` | splits the packed sprite sheets into transparent `img/sprites/*.png` |
| `roadmap.md` | the port plan: measurements, engine gaps, phases, decisions |

The split exists so the brain can be tested without a window:
`temp/probe_states.tyro` drives the whole state machine, asserts every
transition and its timing, and checks that a seed reproduces.

```
bin\tyro.exe temp\probe_states.tyro --exit --modulepath=games\roadfighter
```

(`--modulepath=` is there because the probe lives in `temp/` while the modules
live here — see [`docs/files.md`](../../docs/files.md#modules-require).)

## State of the port

| Phase | What | Status |
|-------|------|--------|
| 0 | engine fixes (`canvas.clip`, `canvas.origin`, `sheet.image`, `music.play` loop, `window.fps`) | **done** |
| 1 | skeleton + splash: state machine, every state drawn, menu, seeds | **done** |
| 2 | map data + level rendering — all six levels pixel-exact | **done** |
| 3 | the player car: physics, all 7 states, sprites, scoreboard, tyre marks | **done** |
| 4 | enemies, obstacles, fuel, collisions, the standing start | **done** |
| 5 | two players: per-player fuel/score/input, split viewport | **done** |
| 6 | HUD: scoreboard geometry, minimap, per-player score | **done** |
| 7 | audio, music, level progression, persisted high score | **done** |
| 8 | polish: measured 60 fps budget, art regeneration | **done** |

The level renderer is not a placeholder: all six maps are baked from the
original art and drawn quad-for-quad, and each one is **pixel-exact** against an
independent Python reference compositor (`temp/rf_verify_levels.py`), car sprite
included. The car's driving physics is likewise verified tick-for-tick against
the original's own `CPlayerCarObject` over a 300-tick scripted run
(`temp/probe_drive*.py`), and its seven-state machine against
`temp/probe_carstates.tyro`.

The standing start is verified the same way, and it is the fiddliest thing in
the port because it is three clocks that have to agree. The semaphore's five
lamps run their own 175-tick cycle; the game-level `start_delay` counts the
same 175 ticks down and fires `greenlight` at zero; and the player's
`CAR_STATE_WAITING` hold is `start_delay + 8`, one tick past the green, so the
car sees the light change before it is allowed to move. That `+8` applies on
**every** level, including the five with no semaphore to look at — only the
light and the ten-racer grid need a placement in the `.mg2`.
`temp/probe_start*.py` steps both implementations for 241 ticks with the
accelerator held from tick 0 and reports every column identical.

Two players are verified by `temp/probe_2pkeys.tyro`, which drives both cars
from one scripted table with per-slot fields and checks that fire, left and
right each move only their own car.

The HUD's geometry is not a constant, and that is easy to get wrong. The
panel sits at `desired_scoreboard_x` — the screen width minus 144 for one
player, minus 128 for two (`interlevel_state.py:45`) — and the play area is
whatever is left (`playing_state.py:100-104`): 352 px from x=16 for one
player, with `scoreboard_left.png` in the gap, and 384 px split 191/191 for
two. The minimap window is a picture per player count and level, with one
blinking minicar per player plotted from `M.positions`
(`temp/probe_minimap.tyro` checks the clamping and that both markers land
inside the window).

## Regenerating the art

Nothing in `img/`, `maps/` or `sound/` is painted by Tyro: they are the
original game's own files, converted where a conversion is needed. They are
all committed, so a fresh checkout runs without regenerating anything. This
section is for when one of them changes.

Two kinds of file are generated. **The maps:** `maps/levelN.mg2` is the
original Mappy map, and `maps/levelN.lua` is the baked form `rf_map.tyro`
requires. **The sprites:** the original sheets pack their masks into extra
columns beside the picture — picture, alpha mask, collision mask for the cars
and obstacles; picture, alpha mask for the explosion, semaphore and minimap
markers — and `img/sprites/*.png` is the picture rebuilt as real transparent
art. Regenerate both from the Tyro folder:

```
bin\tyro.exe games\roadfighter\make_assets.lua --exit:3
bin\tyro.exe games\roadfighter\make_sprites.lua --exit:5
```

Both are deterministic — rerunning them on unchanged input reproduces their
outputs byte for byte, so a diff afterwards means the input really changed.
They are also strict on purpose: a malformed `.mg2` stops the bake, and a
sheet that will not load is reported, rather than producing a level or sprite
that is subtly wrong. No Python is involved; both run inside Tyro, in Lua.

`make_sprites.lua` deliberately does *not* use the soft alpha column: that
column carries a painted drop shadow (the car, the rock and the fuel can all
have one). Where a sheet has a collision column — the hard silhouette beside
the picture — the tool takes that as the alpha, so the sprite comes out clean.
The semaphore has no collision column, so its alpha is thresholded at 128
instead (the same cut `rf_collide` uses to call a mask pixel solid), which
removes the 3 px shadow band down its right side. The explosion and the
minimap markers keep their soft alpha because it is the art, not a shadow.

The in-game shadow is the port's own: `roadfighter.tyro` blits each sprite
once in translucent black at +2,+2 and then the sprite on top. The frame grid
is unchanged — a frame stays at the same `(sx, sy)` — so every tile rectangle
in the game and the baked maps works. The original packed sheets stay in
`img/`: the game reads their collision column for collision
(`M.MASK_SHEETS` in `rf_objects.tyro`), while drawing uses the transparent
copy (`M.SHEETS`).

The rest are copied verbatim from the original and need no tooling:

| What | Where | Notes |
|------|-------|-------|
| Packed sprite sheets | `img/*.png` | original packed layout (two or three columns); kept for collision masks |
| Transparent sprites | `img/sprites/*.png` | generated from the packed sheets; what gets drawn |
| Level maps | `maps/*.mg2` | Mappy format, one per level; the `.lua` beside it is the bake |
| Sound and music | `sound/*.ogg`, `*.wav` | `SOUND_FILES` / `MUSIC_FILES` in `roadfighter.tyro` name them |

Two things that are *not* assets but do live here: the scoreboard font comes
from the engine's `bin/assets/terminus/ter-u14b.bdf` (Terminus-14, chosen
because its 8 px advance matches the original's 16 px Comic Sans metrics),
and `roadfighter.hi` is runtime state written by the game — it is gitignored
and must not be committed.

Everything here is GPLv2, because it is derived from the GPLv2 original. The
Tyro engine stays MIT; the licence boundary is this directory.

