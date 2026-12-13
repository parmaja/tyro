# Lua Debugger (DBGp client) for Tyro

> **Status: Subtasks 0-8 done; 6a/6b/6c passed.** `miniLua/LuaDebugger.pas`
> (protocol core), `miniLua/LuaDebuggerHook.pas` (Lua hook integration),
> `miniLua/LuaDbgpVars.pas` (variables/eval layer) and the Tyro host glue
> (`src/tyrolib/TyroDebugger.pas`, transport adapter + pause session) exist and
> are wired behind `IsDebug`. A full DBGp session (connect, attach, breakpoint,
> step, inspect, detach) runs end-to-end against a test listener (6a), a minilib
> `TmnListener` demo (6b), and the real miniEdit GUI (6c). Subtask 7 adds
> `debug.log(msg)` → editor message list over DBGp `<message>`; Subtask 8 adds the
> console `debug [on|off]` toggle. The debugger roadmap is complete.
>
> Rewritten 2026-12-10 to match the current code layout and a new placement decision:
> the client lives in **miniLua** so it is reusable by any project that embeds Lua.

Add an Xdebug/**DBGp** debugger so Tyro's embedded Lua scripts can be debugged from
**miniEdit** (the user's editor). Tyro plays the role of the DBGp **client / debuggee**:
it connects to miniEdit's DBGp **listener** (port 9000) and answers commands.

> **Naming:** "XDebug client" here really means a **DBGp** client. XDebug itself is
> PHP/Zend-specific; the reusable part is the language-agnostic **DBGp wire protocol**,
> which miniEdit already implements as the listener. We are building the *debuggee* side
> for Lua — not porting XDebug. Because we own both ends (miniEdit + Tyro), this is
> low-risk compared to chasing a third-party IDE.

## Where the code lives (changed)

**The DBGp client lives in `miniLua`, not in Tyro** (user requirement, 2026-12-10), so any
project that embeds Lua can reuse it.

- `miniLua` ships only `LuaAPI.pas` + `LuaClasses.pas` (`minilua.lpk`) and has **no sockets**.
  So the client must be **transport-agnostic**: it speaks over an injected read/write
  abstraction, and each host (Tyro, or another project) supplies the concrete transport.
- **Decision (2026-12-10, chosen by the user): Option B** — add `LuaDebugger.pas` as a unit of
  the existing `minilua.lpk` (registered in `minilua.lpk` / `minilua.dpk` / `minilua.pas`), rather
  than a separate `luadebugger.lpk`. This keeps one package to manage and the debugger travels with
  miniLua. (The separate-package alternative remains possible later if miniLua core must stay lean.)
  - The unit is still **transport-agnostic** (injected `ILuaDbgpTransport`), so adding it to the
    package does not drag sockets into miniLua.
- **Tyro keeps only host-side glue:** a transport adapter over MiniSockets, the `IsDebug`
  gate, engine freeze/overlay, and the quit path. **No protocol logic in Tyro.**

## Design decisions (asked & answered)

- Editor: **miniEdit** (`D:\lab\pascal\miniEdit`) — confirmed by the user. Not VS Code / PhpStorm.
- Client location: **miniLua** (reusable); Tyro = host glue only.
- Transport: **injectable abstraction** (miniLua has no sockets). Tyro implements it with
  `TmnClientSocket` (minilib `MiniSockets`).
- Pause behavior: **freeze the whole engine** (main raylib loop stops while Lua is paused at
  a breakpoint), not just the Lua script thread.
- Scope: full basics —
  - continue (`run`), `step_into`, `step_over`, `step_out`
  - line breakpoints: `breakpoint_set` / `breakpoint_remove`
  - `stack_get`, `context_get` (locals + globals)
  - `property_get` / `property_set` (and `property_value` used by miniEdit watches)
  - `eval`
- **Lua version: 5.5** (`LUA_RELEASE = 'Lua 5.5.1'`, per `miniLua/LuaAPI.pas` and the miniLua
  README). *(An earlier draft said "Lua 5.3" — that was wrong; miniLua was upgraded to 5.5.
  See "Lua 5.5 caveats" below.)*

## Roles / wire protocol

miniEdit's listener (`dbgpServers.pas`) is the protocol contract. All messages are
NULL (`#0`) terminated. Every command from the editor carries `-i <transaction_id>`;
the engine reply `<response ...>` MUST echo the same `transaction_id`.

**Confirmed wire framing (Subtask 1, read from `dbgpServers.pas` + `mnStreams.ReadUntil`):**
- Commands (editor -> debuggee) are a SINGLE NULL-terminated text message:
  `<command> -i <txn>` optionally followed by ` -- <data>` (`TdbgpAction.SendCommand`).
- Debuggee -> editor messages are read by `TdbgpAction.ReadRespond` as a PAIR of NULL-terminated
  chunks; the first chunk is a non-empty gate that is discarded, and the SECOND is parsed as XML.
  So the engine must emit `[<?xml ...?>]#0[root-element]#0` for the `init` packet and for every
  `<response>`. A single-chunk write would make the editor block on its second read.
  (This double-read is a miniEdit quirk, not standard DBGp; a real editor using a normal DBGp
  client library would expect one message. Verified against the loopback harness.)

Editor command flow on connect (`TdbgpConnection.Prepare`):
1. (engine sends `init` packet first — editor reads it without sending anything)
2. `feature_set -n show_hidden -v 1`
3. `feature_set -n max_depth -v <N>`
4. `feature_set -n max_children -v 100`
5. `breakpoint_set -t exception -X Error -s enabled`
6. `breakpoint_set -t exception -X Warning -s enabled`
7. existing user line breakpoints:
   - add:   `breakpoint_set -t line -n <line> -f <fileuri>`
   - remove: `breakpoint_remove -d <id>`
8. `run` (or `step_into` when BreakOnFirstLine)
9. after each stop, editor sends controls:
   - `run` | `step_into` | `step_over` | `step_out`
   - watches: `property_value -n "<name>" -m 1024`
   - eval:    `eval -- echo <expr>`  (expr is everything after the leading `echo `)
   - `stack_get`
   - `detach`, `stop`

Response shape (XML, `xmlns="urn:debugger_protocol_v1"`), root = `<response>` with
attributes `command`, `transaction_id`, optional `status`, `id` (breakpoint_set).

miniEdit response attribute uses:
- `response.id`           -> breakpoint id assigned by engine
- `response.status`       -> `stopping` disconnects the editor; `stoped` is ignored
- `stack_get`             -> `<stack where level type="file" filename fileuri lineno/>`
  children; `filename` passed through `URIToFileName`, `lineno` as int
- `property_value`/`eval` -> scalar: base64 CDATA in `<response>` (attributes
  `type`, `encoding="base64"`, `size`); composite: `<property name fullname type
  size encoding="base64">` children under the response + `children`/`numchildren`
- `CheckError` fails unless `transaction_id` matches.

The engine must parse the `-f file:///...` file argument the same way miniEdit's
`URIToFileName` does (`file:///` URI decode). The miniLua client does its own minimal
percent-encode/decode for this — **it must not depend on minilib** (see Key files).

## Tyro-side vs miniLua-side architecture

### miniLua side (reusable) — `miniLua/LuaDebugger.pas`

- `TLuaDebugger` — connection state machine, breakpoint list, step state, command dispatch.
- Transport through an **injected interface** (e.g. `ILuaDbgpTransport` with `Connect`,
  `Read`, `Write`, `Close`, `Connected`). **No socket code inside miniLua.**
- Lua hook integration (see "Hook composition" below).
- Breakpoint matching, stepping, `stack_get`, `context_get`, `property_get/set`,
  `property_value`, `eval` — built on `lua_getstack/getinfo/getlocal/setlocal/getupvalue`.
- Self-contained minimal URI encode/decode for `fileuri` / `-f file:///...` (percent-encoding,
  ~20 lines) — do **not** depend on minilib for this.
- Hand-built XML responses (the protocol is simple); **no fcl-xml / minilib dependency**, so
  the unit stays portable and lean.

Execution states (mirror `TLuaStatus`):
- **running**: Lua executes; hook returns immediately (only breakpoint check)
- **stopped**: Lua blocked in hook; engine answers commands (`stack_get`, `context_get`,
  `property_get/set`, `eval`, breakpoint changes); main thread frozen
- **step kinds**: step_into / step_over / step_out tracked in the hook
- **finished**: after the script ends, engine sends `status="stopping"` then closes

Command loop inside the paused hook:
- `feature_get`, `feature_set` -> immediate reply, stay stopped
- `breakpoint_set` / `remove` -> update list, reply with `id`, stay stopped
- `property_value`, `context_get`, `property_get/set`, `eval`, `stack_get` -> build reply,
  stay stopped
- `run` / `step_*` -> set new state, break out of the loop (resume Lua)
- `stop` / `detach` -> disable hook, terminate run, reply, close

Before any script execution when debugging, connect to `127.0.0.1:9000` and send init:
```
<?xml version="1.0" encoding="iso-8859-1"?>
<init xmlns="urn:debugger_protocol_v1" fileuri="file:///..." language="Lua"
      appid="tyro" idekey="..." engine_version="Tyro">...</init>
```
(`idekey` is read by the editor; `fileuri` = URI of the running script.)

### Tyro side (host glue)

- A **transport adapter** (`src/tyrolib/TyroDebugger.pas`, built in Subtask 4) implementing
  `ILuaDbgpTransport` over `TmnClientSocket` (minilib `MiniSockets`), connecting to
  `127.0.0.1:9000`. `TTyrDbgpSession` is the pause handler the hook calls on a stop.
- Gate everything on the existing `IsDebug` flag (`src/TyroEngines.pas:54`, loaded from the
  `debug` config key at `:2365`).
- Engine freeze / overlay / quit path in `TTyroMain` (Subtask 5).
- Scripts run on `TTyroScriptThread` (lower priority) or on the main thread when `RunInMain`
  (`TyroEngines.pas` `TTyroMain.Init`). `TTyroScript` lifecycle: `Start -> BeforeRun -> Run ->
  AfterRun`. The hook runs on whichever thread executes Lua.

### Freezing the engine (whole engine pauses) — Tyro side

- The Lua thread blocks in the hook at a stop; the main loop must also stop advancing. Add a
  `TDebuggerHalt` flag / `Sleep` in the `TTyroMain` draw/update loop: while the debugger is in
  the `stopped` state, keep processing the window loop but skip game update/draw (still draw a
  "paused" overlay), `Sleep(15)`.
- Script-thread -> main-loop communication via a plain `Boolean` (interlocked) — the hook sets
  `Stopped` on entry, clears on resume; the main loop polls each frame.
- Avoid deadlock: while stopped, do NOT call `TTyroScript.RunQueueObject` (Synchronize) from the
  hook; socket work is done directly in the hook thread.

## Hook composition (the key technical risk)

Lua allows only **one** hook function per state, and the slot is already used two ways:

1. **miniLua termination hook** — `TLua.Init(SafeMode, HookCount)` installs `HookCallback` with
   `LUA_MASKCOUNT, HookCount` (default 100) to abort runaway scripts
   (`miniLua/LuaClasses.pas:603`, install at `:655`).
2. **Tyro callback watchdog** — `TyroLua.pas` `BeginCallbackWatch`/`EndCallbackWatch` *swap in*
   `CallbackWatchHook` (`LUA_MASKCOUNT, 100`) around each engine callback to abort callbacks
   over 3 s, then restore the previous hook (`src/tyrolib/TyroLua.pas:1267-1295`).

A DBGp **line** hook (`LUA_MASKLINE`) cannot simply be installed on top — it would clobber one
of the above. **Solution: one composed dispatcher hook**, installed as the base hook only when
the debugger is active:

- Mask = `LUA_MASKLINE OR LUA_MASKCOUNT` (count = the termination interval).
- The dispatcher routes on `ar.event`:
  - `LUA_HOOKCOUNT` -> script-termination / status check **and** the callback-deadline check
    (absorbing today's `HookCallback` + `CallbackWatchHook` roles).
  - `LUA_HOOKLINE` -> breakpoint / step inspection (current line, `short_src`).
- When the debugger is **inactive**, fall back to the existing termination-only count hook so
  non-debug builds behave exactly as today.
- Refactor `BeginCallbackWatch`/`EndCallbackWatch` so the watchdog **composes with** (does not
  clobber) the debugger hook — e.g. the dispatcher owns the slot and the watchdog only sets a
  deadline the dispatcher checks, instead of replacing the hook.

> This is the riskiest part. Prototype the dispatcher in **Subtask 2** before building the rest
> of the hook logic on top of it.

## Lua 5.5 caveats

- The debug API used here exists in 5.5 (confirmed in `miniLua/LuaAPI.pas`): `lua_sethook`,
  `lua_gethook`, `lua_gethookmask`, `lua_gethookcount`, `LUA_MASKLINE`, `LUA_MASKCOUNT`,
  `lua_getstack`, `lua_getinfo`, `lua_getlocal`, `lua_setlocal`, `lua_getupvalue`, `lua_Debug`,
  `lua_Hook`.
- **`lua_setupvalue` does not exist in 5.2+.** To *set* an upvalue (for `property_set` on an
  upvalue), use `lua_getupvalue` to obtain the index, then `lua_replace`. Verify against
  `LuaAPI.pas` before relying on it.
- Tail calls / line attribution in 5.4/5.5 can make `step_out`/`step_over` slightly surprising
  at edge cases; acceptable for Lua-level stepping.
- You **cannot step into** engine/native (Pascal) calls — `game.*`, `sprite.*`, raylib bindings.
  `step_over` across them works; `step_into` does not. Set expectations accordingly.

## Key files (corrected)

**miniLua (reusable client):**
- `D:\lab\pascal\miniLua\LuaAPI.pas` — Lua 5.5 C API: `lua_sethook` (`:490`), `lua_gethook`
  (`:491`), hook mask/count consts (`:429-430`), `lua_getstack` (`:482`), `lua_getinfo`
  (`:483`), `lua_getlocal/setlocal` (`:484-485`), `lua_getupvalue` (`:486`), `lua_Debug`,
  `lua_Hook`.
- `D:\lab\pascal\miniLua\LuaClasses.pas` — `TLua.Init` (`:603`) + hook install (`:655`),
  `TLuaStatus` (`:36`), `SetTerminated` (`:598`), `TLuaHelper.GetStack` (`:1166`) / `GetInfo`
  (`:1171`) / `SetHook` (`:1112`) / `GetHookCount` (`:1127`).
- `D:\lab\pascal\miniLua\minilua.lpk` — package to extend (or the new `luadebugger.lpk`).
- `D:\lab\pascal\miniLua\LuaDebugger.pas` — **NEW**: the DBGp client (protocol core, Subtask 1).
- `D:\lab\pascal\miniLua\LuaDebuggerHook.pas` — **NEW**: the Lua-side hook layer (Subtask 2):
  composed dispatcher, breakpoint matching, stepping, stack XML, `ILuaDbgpPauseHandler`.
- `D:\lab\pascal\miniLua\LuaDbgpVars.pas` — **NEW**: the Lua-dependent variable/eval layer
  (Subtask 3): `context_get`, `property_get/set`, `property_value`, `eval`, base64, type names,
  table recursion with depth/children bounds.

**Tyro (host glue):**
- `D:\lab\pascal\tyro\src\tyrolib\TyroDebugger.pas` — **NEW** (Subtask 4): `TTyrDbgpTransport`
  (ILuaDbgpTransport over `TmnClientSocket`) + `TTyrDbgpSession` (pause handler).
- `D:\lab\pascal\tyro\src\TyroEngines.pas` — `IsDebug` (`:54`), config load (`:2365`), main loop.
- `D:\lab\pascal\tyro\src\tyrolib\TyroLua.pas` — callback watchdog `BeginCallbackWatch` /
  `EndCallbackWatch` / `CallbackWatchHook` (`:1267-1295`) to reconcile with the debugger hook;
  `TLuaScript.DebuggerStart`/`DebuggerStop` session lifecycle (Subtask 4).
- `D:\lab\pascal\tyro\src\tyrolib\TyroScripts.pas` — `TTyroScriptThread`, script lifecycle.
- `D:\lab\pascal\tyro\src\tyro.lpi` — add MiniSockets (+ the transport-adapter unit); already
  references `..\..\miniLua` and requires the `miniLua` package.

**Transport (Tyro side, minilib):**
- `D:\lab\pascal\minilib\socket\source\mnClients.pas` — `TmnClientSocket`.
- `D:\lab\pascal\minilib\socket\source\mnSockets.pas`, `mnConnections.pas` — socket framework.
- `D:\lab\pascal\minilib\socket\package\MiniSockets.lpk` — package to add to Tyro.

**URI helpers (only if a host wants them; the miniLua client does its own minimal version):**
- `D:\lab\pascal\minilib\xml\source\mnXMLUtils.pas` — `FileNameToURI` / `URIToFileName`
  (decl `:56-57`, impl `:169`, `:203`). *(An earlier draft wrongly said `mnUtils.pas`.)*

**Editor (protocol contract):**
- `D:\lab\pascal\miniEdit\source\lib\dbgpServers.pas` — editor-side DBGp **server** = contract.
- `D:\lab\pascal\miniEdit\source\test\DebugServer\` — 2006 stub (`mnDBGServers.pas`,
  `MainForm.pas`, readme); **obsolete** — does not compile against current minilib.
  Superseded for 6b by `minilib\socket\demo\dbgp\dbgpserver_demo.lpr`.

## Subtasks (each = one commit; confirm before the next)

- [x] **Subtask 0 — this doc.** Correct paths/version, miniLua placement + transport
  abstraction, hook composition, subtask plan.
- [x] **Subtask 1 — miniLua: transport-agnostic DBGp core.** New `LuaDebugger.pas` (+ package
  decision). Transport interface, NULL-terminated message I/O, `<init>` packet, command-dispatch
  skeleton, `feature_set/get`, `run/stop/detach`, self-contained URI encode/decode, hand-built
  XML. Verify with an in-memory/loopback harness (no miniEdit yet).
  - Done 2026-12-10. `LuaDebugger.pas` registered in `minilua.lpk`/`.dpk`/`.pas` (Option B).
    Loopback harness `miniLua/test/dbgp_loopback.lpr` — 14/14 checks pass. Lua-dependent commands
    (`stack_get`, `context_get`, `property_*`, `eval`) stubbed for Subtasks 2-3.
  - **Wire framing confirmed** (see "Roles / wire protocol"): the editor reads a *pair* of
    NULL-terminated chunks per message and parses the second, so `LuaDebugger` emits
    `[XML declaration]#0[root-element]#0`. Commands are single NULL-terminated messages.
- [x] **Subtask 2 — miniLua: Lua hook integration.** Compose the single dispatcher hook
  (termination + callback-deadline + line breakpoint/step), breakpoint table, step
  into/over/out, `stack_get`. Verify with a standalone script harness.
  - Done 2026-12-10. New unit `miniLua/LuaDebuggerHook.pas`, registered in
    `minilua.lpk`/`.dpk`/`.pas`. Harness `miniLua/test/dbgp_hook.lpr` — all checks pass
    (breakpoint stop, free run, step into/over/out, `BuildStackXml`, hook restore).
  - **Scope:** the Lua-dependent layer (dispatcher hook, breakpoint matching, stepping,
    stack XML) lives here; wire/transport integration (backend injection + serve loop over a
    socket) is deferred to Subtask 4. `LuaDebugger.pas` is untouched.
  - **Mask deviation:** stepping needs call-depth tracking, so the dispatcher masks
    `LUA_MASKCALL OR LUA_MASKRET OR LUA_MASKLINE OR LUA_MASKCOUNT` — a deliberate refinement
    of the `LUA_MASKLINE OR LUA_MASKCOUNT` suggested above. `ar.what='C'` frames are skipped
    (no Lua line to break on; step_over steps across native calls).
  - **Pause callback is an interface** (`ILuaDbgpPauseHandler`), not a procedural type: FPC
    3.3.1 `{$mode objfpc}` rejects direct procedural assignment on this toolchain, and an
    interface is the one callback form portable to both FPC and Delphi. The hook blocks inside
    the callback loop, driven by a pre-programmed verdict queue in tests (no transport yet).
  - **Pluto hook quirk (root-caused):** the hook's `lua_Debug` only carries `event` +
    `currentline`; `what`/`source`/`short_src`/`name` are nil. They must be resolved with
    `lua_getinfo(L, 'lSfln', ar)` after copying `ar.i_ci` from the frame. The leading
    level-digit form (`"0l..."`) is NOT supported by Pluto and crashes. Breakpoint matching
    uses `ar.source` (the chunk name), not `ar.short_src` (which is `[string "name"]`).
  - **Hook context** is stored in the Lua registry keyed by the address of `LuaDbgpContextKey`
    (per-state, multi-state safe); no changes to `LuaClasses.pas`.
- [x] **Subtask 3 — miniLua: variables + eval.** `context_get`, `property_get/set`,
  `property_value` (watches), `eval` via `lua_getlocal/setlocal` (+ the 5.5 upvalue approach).
  - Done 2026-12-10. New unit `miniLua/LuaDbgpVars.pas`, registered in
    `minilua.lpk`/`.dpk`/`.pas`. Harness `miniLua/test/dbgp_vars.lpr` — all checks pass
    (context_get locals, property_get, property_set, property_value, eval).
  - **Scope:** the Lua-dependent variable/eval layer lives here and is called by the host's
    pause handler (via `TLuaDbgpHook.CurrentFrame`/`HasFrame`); it is not wired into
    `TLuaDebugger` yet (that happens in Subtask 4). `LuaDebugger.pas` is untouched.
  - **`TLuaDbgpHook` exposes `CurrentFrame`/`HasFrame`** so the pause handler can inspect
    locals/upvalues/globals while stopped.
  - **Circular-globals recursion:** `context_get` enumerates the global table, which is
    self-referential (`_G` -> `package` -> `package.loaded` -> main chunk -> `_G` ...). The
    table recursion is bounded by `MaxDepth`/`MaxChildren` (DBGp `feature_set` knobs) and each
    `LuaDbgpValueXml` call restores the stack top defensively, so deep/circular globals terminate.
  - **`lua_tolstring` converts in place (root-caused):** rendering a child whose KEY is a number
    (e.g. `package.searchers[1]`) turned the numeric key into a string, so the next `lua_next`
    raised "invalid key to 'next'". `LuaDbgpChildName` now reads numbers with `lua_tonumberx` +
    `FloatToStr` instead of `lua_tolstring`, leaving the stack slot untouched.
  - **`luaL_loadstring` compiles a chunk, not an expression:** `property_set`/`eval` wrap the
    right-hand side in `return (...)` so the expression's value is captured.
  - **Number typing:** integral values render as `type="int"`, else `float`, decided by
    `lua_tointegerx` (avoids `Trunc`'s invalid-op on NaN/Inf/`maxinteger`).
- [x] **Subtask 4 — Tyro: transport adapter + gating.** Implement `ILuaDbgpTransport` over
  `TmnClientSocket`; add MiniSockets to `tyro.lpi`; wire behind `IsDebug`.
  - Done 2026-12-11. New unit `src/tyrolib/TyroDebugger.pas` (registered in `tyro.lpi`):
    `TTyrDbgpTransport` (ILuaDbgpTransport over `TmnClientSocket`, connects to
    `127.0.0.1:9000`) and `TTyrDbgpSession` (the `ILuaDbgpPauseHandler` the hook calls on a
    stop; serves the wire commands and the Lua-dependent ones through the miniLua layer).
  - `TLuaScript` (TyroLua.pas) owns the session: `FDebugger` field, `DebuggerStart`/
    `DebuggerStop`, `BeforeRun`/`AfterRun` overrides, `Destroy` cleanup. Gated on `IsDebug`;
    a failed connect leaves the run untouched.
  - `LuaDebugger.pas` opened up for the host: `ReadCommand`/`SendResponse`/`SendComplete`/
    `SendStop`/`SendBreakpointId`/`Handle*` moved to public, plus `MaxDepth`/`MaxChildren`/
    `MaxData`/`ShowHidden` properties. `LuaDebuggerHook.pas` gained `SourceFileName`
    (breakpoint filenames matched by normalised path-suffix against `ar.source` OR the real
    file, since Pluto names the chunk `@tyro_script`), `InitialPause`/`InInitialPause` (the
    first stop serves the editor's init commands without announcing a `<stop>`), and a
    borrowed (non-refcounted) `PauseHandler` pointer.
  - **`ppDetach` no longer aborts the run** (root-caused): raising `luaL_error` on detach set
    `FLastError`, so the engine reported `ssFailed` and exited 1. Detach now lets the script
    run to completion; the session is torn down by `AfterRun -> DebuggerStop`.
  - **Transport read fix:** `TTyrDbgpTransport.Read` uses the stream's own `FSocket.Read`
    (the IRC-proven path) with `ReadBufferSize := 0`, so `ReadChunk` gets the actual available
    bytes instead of blocking to fill a 1024-byte request.
  - **`ReadChunk` pointer fix:** `FRecvBuf` is a managed string, so `NativeUInt(FRecvBuf)`
    pointed at the string header, not the data; the append now uses `PAnsiChar(FRecvBuf)`.
  - **`IsDebug` config fix** (TyroEngines.pas): the `-debug` switch wins over a `debug=` config
    line (config can turn it on, never off). **`LoadFile` fix:** `RunScriptThread` now calls
    `aScript.LoadFile(ScriptFile)` so the session reports the real file URI.
  - **`TyroPhysics.pas` `DbgLn` helper:** guards `WriteLn` when stdout is closed in
    headless/CLI runs (was raising `EInOutError: File not open`).
  - Verified end-to-end with a test listener (`temp/dbgp_listener.lpr`, `temp/dbgp_test.lua`):
    connect, attach, `breakpoint_set`+`run`, `stop`, `stack_get`, `context_get`,
    `property_get/set/value`, `eval`, `detach` all served; `tyro -debug --exit` exits 0.
- [x] **Subtask 5 — Tyro: engine freeze + overlay + quit + status.** Freeze `TTyroMain` while
  stopped, draw a paused overlay, keep quit working, send `status="stopping"` on script end.
  - `TTyrDbgpSession.DebuggerStopped` is an interlocked flag set on `Pause` entry and cleared on
    the resume verdict (or transport close); it stays True across all the requests served at one
    stop. Exposed through virtual `TTyroScript.DebuggerStopped` (overridden by `TLuaScript`).
  - `TTyroEngine.GetDebuggerStopped` polls the script each frame. `Update` folds it into the
    existing `ScriptPaused` early exit (audio/controls still run); the engine-driven callbacks
    and the whole scene draw (including `Screen.PostDraw`) are skipped while stopped; the main
    loop `Sleep(15)`s instead of spinning. `WindowShouldClose()` is checked before every gate, so
    closing the window still quits. `DrawDebuggerPausedOverlay` paints a dim + "DEBUGGER PAUSED"
    notice as the last layer.
  - `TTyrDbgpSession.NotifyFinished` sends an unsolicited `<response status="stopping">` when the
    script ends without a stop/detach (a stop/detach already sent it, guarded by `FStoppingSent`),
    so miniEdit disconnects. Verified: `tyro -debug --exit` exits 0 with a full listener session.
- [x] **Subtask 6 — Verify end-to-end with miniEdit.** Breakpoint/step/continue/watches/eval in a
  real Lua script; also check against the `DebugServer` stub. Test files live in `temp/`.
  - Done 2026-12-11: **6a — emulator verification passed.** `temp/dbgp_listener.lpr`
    (faithful miniEdit emulator over minilib `TmnClientSocket`) ran a full session
    against `tyro -debug`: `fail=0`, `detach=True`. init (`idekey="tyro"`),
    feature_set x3, `breakpoint_set -t line -n 8` -> `id="1"`, exception bps, run,
    `property_value -n total` -> `type="int" encoding="base64"` (decodes to 10),
    `stack_get` -> `file:///...` URI + `lineno="8"`, step_over, detach
    `status="stopping"`; tyro exited on its own. Fixes landed along the way:
    - miniLua: `LuaDbgpUriToPath` (convert `-f` URIs to local paths before storing
      breakpoints); `DbgpUriEncode` keep-set widened (`/` and `:` stay literal so
      FPC `uriparser.URIToFilename` round-trips) and `BuildStackXml` emits the
      filename from `FSourceFileName`; `LuaDbgpValueString`/`LuaDbgpLookupValue`/
      `LuaDbgpEvalValue` + bounded `LuaDbgpTableString` for watch/eval values.
    - Tyro: `ServeBreakpointSet` reads `-n` first (with `-l` fallback) and maps the
      `-f` URI back to a path; `ServePropertyValue`/`ServeEval` use miniEdit
      "path 1" — `type` + `encoding="base64"` on the response root with the value
      as its direct text (miniEdit does not parse `<property><contents>` children).
    - **Unsolicited `<stop>` removed** from `TTyrDbgpSession.Pause`: miniEdit reads
      exactly two chunks per command (`ReadRespond`) and never consumes a `<stop>`
      (`TdbgpRun.DoExecute` is empty), so an extra `<stop>` shifted every later
      response by one message. `ServeRun`/`ServeStep` alone keep the editor in step.
  - Done 2026-12-11: **6b — headless listener demo passed.** The 2006 `DebugServer`
    stub (`miniEdit\source\test\DebugServer\mnDebugServer.dpr`) no longer compiles
    against current minilib (API drift: `TmnServer` is no longer `TComponent`-based,
    `DoCreateConnection(vStream)` instead of `CreateConnection(socket)`, 4-arg
    `ReadUntil`, no `WriteLn`/`KeepAlive`, `mnConsts` removed). Rebuilt a fresh
    console listener instead, patterned on miniEdit's real `dbgpServers.pas`:
    `minilib\socket\demo\dbgp\dbgpserver_demo.lpr` (+ `build.bat`). It uses the
    current `TmnServer`/`TmnListener`/`TmnConnectionStream` stack — the same stack
    miniEdit's production listener runs on (6a used a raw `TmnClientSocket`
    emulator). Verified end-to-end against `tyro -debug`: listened on
    `127.0.0.1:9000`, read tyro's two-chunk init (`fileuri`, `idekey="tyro"`),
    sent `step_over` -> `<response command="step_over" transaction_id="1">`,
    `detach` -> `status="stopping"`; tyro exited on its own and the listener kept
    accepting. Wire encoding note: in `{$mode objfpc}` `string` is AnsiString, so
    `TStreamHelper.WriteString` emits one byte/char (ANSI) — exactly what the
    debuggee expects.
  - Done 2026-12-11: **6c — real miniEdit GUI test passed.** miniEdit wiring:
    the Lua tendency (`mneLuaClasses.pas`, commit d072c62) and the Tyro tendency
    (`mneTyroClasses.pas`, commit b7823cd) both return `TdbgpDebugger.Create`
    (port 9000 listener) from `CreateDebugger`, and `DoRun` adds `-debug` so
    tyro.exe connects back as the debuggee. GUI test with `temp/dbgp_test.tyro`:
    Debug Mode listener on 9000, breakpoint pause, live watch (`total`), step
    over across all lines, step_into/step_out with the correct call stack. One
    bug found and fixed here (commit df81516): an idle editor made the blocking
    command read time out and the session drop/resume; `TTyrDbgpTransport.Read`
    now waits out idle timeouts while the socket is connected (verified: a 25s
    pause survived and stepping stayed correct).
- [x] **Subtask 7 — `debug.log(msg)` → editor message list (DBGp `<message>`).**
  A script can now push debug text into miniEdit's log while a session is live.
  - **Protocol:** DBGp's xdebug log channel — an unsolicited `<message
    xmlns="urn:debugger_protocol_v1">text</message>` packet, same two-chunk
    framing as every other packet, no `transaction_id`, does not resume the script.
  - **miniLua** (`LuaDebugger.pas`): new public `TLuaDebugger.SendMessage(AText)`
    emits the `<message>` packet via the existing `WriteMessage`.
  - **Tyro glue** (`TyroDebugger.pas`): `TTyrDbgpSession.SendLog(AText)` forwards
    to `SendMessage`.
  - **TyroLua** (`TyroLua.pas`): new global `debug` table (`TLuaDebug`) with
    `debug.log(msg [, msg2 ...])` — joins args with tabs and calls
    `TLuaScript.DebugLog`. `DebugLog` sends via the live session, or falls back to
    `Log.WriteLn` when there is no debugger, so the call is never a silent no-op.
    Registered beside `score`; freed in `TLuaScript.Destroy`.
  - **miniEdit** (`dbgpServers.pas`): `TdbgpAction.ReadRespond` now **drains**
    unsolicited `<message>` packets — each is staged on the connection
    (`TdbgpConnection.PostMessage`) and flushed to the log (`DeliverMessage` →
    `Engine.SendLog`, `msgtLog`) via the same `Synchronize` pattern `ShowFile`
    uses — then keeps reading until a real `<response>` arrives, so a message can
    never shift the command/response pairing. Messages sent during a free run are
    buffered and surface at the next stop (or at script end); that is the intended
    behaviour for a command-driven editor that only reads when it has a command.
  - **Verified** (`temp/dbgp_msg_test.lpr` + `temp/dbgp_log_test.tyro`): a listener
    ran the full handshake, then drained **5/5** `<message>` packets with the exact
    text (multi-arg tab join and XML escaping intact), `fail=0`; the same script run
    **without** `-debug` exits 0 via the local-log fallback.
- [x] **Subtask 8 — console `debug [on|off]` toggle (2026-12-12).** The DBGp
  auto-connect can now be flipped from the interactive console without restarting.
  - **Tyro** (`TyroEngines.pas`): new `Debug_Command` registered as `debug`.
    `debug on`/`debug off` set the `IsDebug` global — the same switch `--debug`
    sets — which gates `TLuaScript.DebuggerStart`; a bare `debug` reports the
    current state, a bad argument prints usage. The toggle only takes effect at a
    run boundary (`BeforeRun`/`AfterRun`), never mid-run, so it cannot race the
    worker thread's Lua state.
  - **Verified** (`temp/debug_cmd_test.lpr`): 8 checks — on/off toggle, case
    insensitivity, bare-state report, usage path, and registration — `fail=0`.
  - Documented in `docs/console.md`.
- [x] **Subtask 9 — `--debug` + `--exit` hang fix (2026-12-13).** A top-level
  `while true` script (e.g. `demos/collision.tyro`) never exited under
  `--debug --exit:N`: the worker spun forever and `StopScriptThread` waited on
  it. Two races, neither of them hook overhead:
  - **Tyro** (`TyroLua.pas`): `Run` calls `Lua.SetReady`, which resets the Lua
    status the abort hook reads. `--debug` runs `DebuggerStart` (a DBGp connect)
    in `BeforeRun`, delaying the worker past the main thread's `Terminate`, so
    `Stop`'s `SetTerminated` landed before `Run` and `SetReady` wiped it. `Run`
    now bails when a stop is already pending (`Stopped`), and `Stop` marks
    `FStopRequested` before the status write so that check is race-free.
  - **miniLua** (`LuaDebuggerHook.pas`): while attached, `TLuaDbgpHook` replaces
    the base `HookCallback`, hiding the engine's `SetTerminated`. `HandleCount`
    now also invokes the saved base hook (`FOldHook`) so the status check still
    runs during a debugged run.
  - **Verified**: `collision.tyro` exits under `--debug` and without it; an
    attached run (listener on port 9000) exits at the `--exit` mark; the
    callback-model physics/trivial probes still exit; `debug` command test 8/8.