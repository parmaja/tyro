# Console

[<< Tyro docs index](README.md)

## Built-in Terminal Commands

When the graphical console is visible, you can type commands at the `> ` prompt.
The following commands are built in:

| Command | Description |
|---------|-------------|
| `list`, `ls` | List files in the current directory |
| `clear`, `cls` | Clear the console output |
| `help`, `?` | Show available commands |
| `load <script>` | Load a script from the current directory (F4 to pick one) |
| `save <name> [yes]` | Write the current script source to `<name>.tyro`; append `yes` to overwrite an existing file |
| `run` | Run the loaded script (like `F5`; reruns it when it is already running) |
| `stop` | Stop the running script |
| `state` | Show which script is loaded and whether it is running |
| `debug [on\|off]` | Toggle the DBGp auto-connect (same switch as `--debug`); a bare `debug` reports the current state. Connects to the debug server at the next run |
| `new [game\|draw\|sprite] [name]` | Create a starter script in the editor |
| `edit` | Open the script editor (like `F2`) |
| `sprite` | Open the sprite editor (like `F3`) |
| `exit`, `quit` | Hide the console and stop the engine |
| `ESC` | Hide the console (keybinding) |

Example:
```
tyro demos/terminal_demo.tyro
# then type "list" at the console prompt
```

Holding a key auto-repeats it at the prompt: typed characters, `BACKSPACE`,
`DELETE`, the arrow keys and `HOME`/`END` keep repeating after a short delay.
`ENTER`, `ESC` and `CTRL` shortcuts stay one-shot.

Text at the prompt can be selected with `SHIFT`+`LEFT`/`RIGHT`/`HOME`/`END` (a
plain arrow press jumps to the edge of the selection), with `CTRL`+`A`, or by
dragging with the mouse. Typing, `BACKSPACE`, `DELETE` or pasting replaces the
selection, and it is copied/pasted with `CTRL`+`C` / `CTRL`+`V` or with the
traditional console keys `CTRL`+`INSERT` / `SHIFT`+`INSERT`.

### Console API

| Function | Description |
|----------|-------------|
| `console.show([w, h])` | Show the console (optionally sized in characters) |
| `console.print(text)` | Print text to the console (no newline) |
| `console.println(text)` | Print text to the console (with newline) |
| `console.read([prompt])` | **Block** and read a line of input from the user |
| `console.active` | Read-only boolean — `true` while the console is visible |

### Interactive Reading (console.read)

`console.read()` displays a prompt on the console and blocks the script until
the user types a line and presses Enter. It returns the typed string.

```lua
console.show()
local name = console.read("Your name? ")
println("Hello, " .. name .. "!")
```

See `demos/terminal_demo.tyro` and `demos/console_read_demo.tyro` for examples.

### Debug messages (debug.log)

| Function | Description |
|----------|-------------|
| `debug.log(msg [, msg2 ...])` | Push a debug message to the editor's message list while debugging |

`debug.log` sends its arguments (joined with tabs) to **miniEdit's message list**
as a DBGp `<message>` packet, but only while a debugger session is live (the
script was started with `-debug` / Debug Mode). It never resumes or pauses the
script — it is a pure log channel, so you can sprinkle it anywhere. With no
debugger attached it falls back to the local log, so the call is never a silent
no-op.

```lua
function update(dt)
  if player.hp <= 0 then
    debug.log("player died at", player.x, player.y)
  end
end
```

Messages sent while the script is running freely are buffered by the editor and
surface at the next breakpoint stop (or when the script ends).

