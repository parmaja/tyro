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
| 8 | polish: 60 fps budget, README | |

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

What is still a placeholder: the scoreboard font — the original ships its own
16 px TTF and the built-in font is used instead.
