unit TyroEngines;
{$ifdef FPC}
{$MODE DELPHI} {$H+}
{$endif}
 {**
 *  This file is part of the "Tyro"
 *
 * @license   MIT
 *
 * @author    Zaher Dirkey
 *
 *}

{
  +---------------------------+-------------------------------------------------+----------------------------------------------------------+
  | Mechanism                 | What It Does to the CPU                         | Effect on Background Threads                             |
  +---------------------------+-------------------------------------------------+----------------------------------------------------------+
  | VSync Block               | Spins or polls the GPU driver until             | Starves threads.                                         |
  |                           | the monitor refreshes.                          | The CPU core stays at 100% utilization.                  |
  +---------------------------+-------------------------------------------------+----------------------------------------------------------+
  | std::this_thread::yield() | Gives up the current CPU time slice             | Good balance. Immediate relief                           |
  |                           | to any thread waiting in line.                  | for other threads with minimal lag.                      |
  +---------------------------+-------------------------------------------------+----------------------------------------------------------+
  | sleep(1) / SetTargetFPS() | Puts the thread into a low-power "Wait" state   | Great for threads. Frees up the CPU completely, but can  |
  |                           | for a set time.                                 | cause minor frame stutter if the sleep overshoots.       |
  +---------------------------+-------------------------------------------------+----------------------------------------------------------+
}

interface

uses
  {$ifdef MSWINDOWS}
  //Has to come before Classes: its RECT record would otherwise hide the Rect()
  //function of Classes, FPC being case insensitive.
  Windows,
  {$endif}
  Classes, SysUtils, SyncObjs, StrUtils,
  mnLogs, mnUtils, mnClasses, mnConfigs,
  RayLib, RayClasses, TyroInput, TyroScripts, TyroSounds,
  TyroClasses, TyroControls, TyroTerminal,
  TyroSprites, TyroTiles, TyroModels, TyroParticles, TyroPhysics, TyroEditors, TyroParallax,
  TyroSpriteEditor, SpriteAtlas;

const
  TyroVersion: Double = 0.8;
  TyroVersionString = '0.8';

  //* Autosave (P1-5): while the F2 editor holds unsaved changes, the buffer is
  //* mirrored to a hidden file this often, so a crash cannot lose it. The next
  //* start restores it when it is newer than the script on disk.
  cAutosaveInterval = 5.0;
  cAutosaveDir = '.autosave';

  sPromptChar: UTF8string = '>';
  sPromptDOT: UTF8string = '*';

var
  // Debug switch: when True, DBG messages are written to the console.
  // Off by default (globals are zero-initialized) to keep the output clean.
  IsDebug: Boolean = False;
  //* Set by StopScriptRun so script-side blocking calls (sleep/pause) can
  //* return early when the player presses F5 or the engine stops the run.
  StopScriptRequested: Boolean = False;

type

  { TScriptState }

  //* One run of a script. Kept together so the lifecycle flags cannot drift
  //* apart: a failed run is always a finished one, and a rerun clears all of
  //* them at once.
  TScriptState = set of (ssStarted, ssFailed, ssFinished);

  { TTyroScoreEntry }

  //One row of a score board. The Lua 'scores' table only translates these to
  //and from Lua tables; the file, sort and limit rules live in TTyroEngine so
  //a Delphi/FPC game gets the very same board.
  TTyroScoreEntry = record
    Name: string;
    Score: Int64;
  end;
  TTyroScoreEntries = array of TTyroScoreEntry;

  { TTyroState }

  //One scalar field of a snapshot. The state manager stores only engine-level
  //values; the Lua wrapper translates a table to and from these records, so a
  //Delphi/FPC game can use the very same remember/undo rules without Lua.
  TTyroStateField = record
    IsNumberKey: Boolean;
    NumberKey: Double;
    TextKey: string;
    IsNumber: Boolean;
    IsString: Boolean;
    Number: Double;
    Text: string;
    BoolValue: Boolean;
  end;
  TTyroStateFields = array of TTyroStateField;

  TTyroState = class
  private
    FStacks: TList; //of TTyroStateStack
    function Find(APtr: Pointer; ACreate: Boolean): TObject;
  public
    constructor Create;
    destructor Destroy; override;
    //snapshot/restore: plain field-list copies, no script state involved.
    function Snapshot(const AFields: TTyroStateFields): TTyroStateFields;
    function Restore(const AFrom, ATo: TTyroStateFields): TTyroStateFields;
    //remember/undo/count/clear: one undo stack per table pointer.
    function Remember(APtr: Pointer; const AFields: TTyroStateFields): Boolean;
    function Undo(APtr: Pointer; const AFields: TTyroStateFields;
      out AResult: TTyroStateFields): Boolean;
    function Count(APtr: Pointer): Integer;
    procedure Clear(APtr: Pointer);
    procedure ClearAll;
  end;

  { TTyroScenes }

  //A host (the Lua script) supplies the four callbacks as events. The engine
  //owns the names, the current scene and the add/go/remove/clear rules, so
  //Game.Scene and Lua `scene` both address the same place.
  TTyroSceneEvent = procedure(const AName: string; AContext: Pointer) of object;
  TTyroSceneUpdateEvent = procedure(const AName: string; AContext: Pointer;
    ADeltaTime: Double) of object;

  TTyroScenes = class
  private
    FNames: TStringList;
    FCurrent: string;
    FOnEnter: TTyroSceneEvent;
    FOnLeave: TTyroSceneEvent;
    FOnUpdate: TTyroSceneUpdateEvent;
    FOnDraw: TTyroSceneEvent;
    function IndexOf(const AName: string): Integer;
  public
    constructor Create;
    destructor Destroy; override;
    function Add(const AName: string): Boolean;
    function Go(const AName: string; AContext: Pointer): Boolean;
    function Current: string;
    procedure List(ANames: TStrings);
    function Remove(const AName: string): Boolean;
    procedure Clear;
    function Count: Integer;
    procedure Update(AContext: Pointer; ADeltaTime: Double);
    procedure Draw(AContext: Pointer);
    property OnEnter: TTyroSceneEvent read FOnEnter write FOnEnter;
    property OnLeave: TTyroSceneEvent read FOnLeave write FOnLeave;
    property OnUpdate: TTyroSceneUpdateEvent read FOnUpdate write FOnUpdate;
    property OnDraw: TTyroSceneEvent read FOnDraw write FOnDraw;
  end;

  { TTyroScores }

  //The Lua `scores` table is this engine object; TTyroEngine's Scores* methods
  //stay as thin aliases for callers that used them before the object existed.
  TTyroScores = class
  public
    function Top(const AFileName: string; ALimit: Integer;
      out AEntries: TTyroScoreEntries; out AError: string): Boolean;
    function Add(const AFileName, AName: string; AScore: Int64;
      ALimit: Integer; out AEntries: TTyroScoreEntries; out AError: string): Boolean;
    function Best(const AFileName: string; out ABest: Int64;
      out AError: string): Boolean;
  end;

  { TTyroConsoleLog }

  TTyroConsoleLog = class(TInterfacedPersistent, ILog)
  private
    procedure LogWrite(LogLevel: TLogLevel; S: string);
  public
  end;

  TProcedureObject = procedure(Params: TStrings) of object;

  TConsoleCommand = class(TmnNamedObject)
  public
    Alts: TArray<string>;
    Proc: TProcedureObject;
    Note: string;
    SyncIt: Boolean;
    procedure Execute;
  end;

  TExecuteCommand = class(TObject)
  public
    Command: TConsoleCommand;
    Params: TStrings;
    procedure Execute;
  end;

  { TConsoleCommands }

  TConsoleCommands = class(TmnNamedObjectList<TConsoleCommand>)
  public
    function Add(Sync: Boolean; Name: UTF8String; Alts: TArray<string>; Proc: TProcedureObject; ANote: string = ''): TConsoleCommand; overload;
    function Add(Name: UTF8String; Alts: TArray<string>; Proc: TProcedureObject; ANote: string = ''): TConsoleCommand; overload;
    function Find(const Name: string): TConsoleCommand; overload;
    function Execute(Name: UTF8String; Params: TStrings = nil): Boolean; overload;
  end;

  { TTyroFileList }

  TFilePickEvent = procedure(Sender: TObject; const AFileName: string) of object;

  //The F4 script picker: a list of loadable files (default *.tyro and *.lua)
  //shown centered over the main window. Keyboard: Up/Down/PageUp/PageDown/Home/End
  //select (from TTyroListBox), Enter picks, Escape cancels.
  //Clicking a row selects it; clicking the selected row again picks it.
  TTyroFileList = class(TTyroListBox)
  private
    FDirectory: string;
    FOnPick: TFilePickEvent;
    FOnDismiss: TNotifyEvent;
  protected
  public
    destructor Destroy; override;
    procedure KeyDown(var Key: TKeyboardKey; Shift: TShiftState); override;
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState; x, y: integer); override;
    //Rebuild the item list from ADirectory using AMasks (one FindFirst each, so
    //several endings can be listed together); returns the number of files found,
    //sorted by name and without duplicates. The file names stored here are later
    //resolved against this directory by SelectedFile.
    function Refresh(const ADirectory: string; const AMasks: array of string): Integer;
    //Fully qualified name of the selected item, '' when nothing is selected.
    function SelectedFile: string;
    property Directory: string read FDirectory;
    //Fired when an item is confirmed (Enter, or a click on the selected row).
    property OnPick: TFilePickEvent read FOnPick write FOnPick;
    //Fired when the user cancels the picker (Escape).
    property OnDismiss: TNotifyEvent read FOnDismiss write FOnDismiss;
  end;

  { TTyroEngine }

  TTyroEngineOption = (moMainWindow, moShowTerminal, moShowFPS);
  TTyroEngineOptions = set of TTyroEngineOption;

  {
    Queue/frame diagnostics for the "black box, then the text" partial-frame
    flicker. A script on the worker thread keeps queueing draw commands while
    the main loop drains them once per frame; when a ProcessQueue pass stops at
    the per-frame time budget with commands still waiting, the frame is drawn
    with only part of the batch the script built, which shows as a black
    rectangle that gets its text a frame later. Read from Lua through the
    'queue' table (queue.consumed, queue.deferred, ...).

    Most of the counters below are filled only when the 'diagnose' conditional
    is defined (debug builds, see the top of the unit): a release build reports
    0 for them. Consumed, Depth, Holds and Limit are always live.
  }
  TQueueStats = record
    //* Commands waiting in the queue right now.
    Depth: Integer;
    //* Open enter() calls (the queue hold depth).
    Holds: Integer;
    //* Drawing cycles presented since the engine started.
    Frames: Integer;
    //* Duration of the most recent drain pass, in milliseconds.
    DrainMs: Double;
    //* Milliseconds the script spent between the last two queued commands, and
    //* the largest such gap seen. A big value is the script stalling between
    //* two queue calls (a blocking getter, file I/O, ...) without yielding, so
    //* e.g. a rectangle and the text queued right after it land in the same
    //* group but seconds apart. Reset at every yield (sleep/read), so
    //* frame waits are not counted.
    LastGap: Integer;
    MaxGap: Integer;
    //* Admission limit on the queue (0 = unlimited). See ThrottleQueue.
    Limit: Integer;
    //* Times a producer had to wait for room at the limit.
    Waits: Integer;
    //* Producers waiting for room right now.
    Blocked: Integer;
  end;

  TConsoleReadEvent = procedure(AInput: UTF8String) of object;

  { TTyroMain }

  TTyroEngine = class(TObject)
  private
    FSizable: Boolean;
    FFPS: Integer;
    FOptions: TTyroEngineOptions;
    //* The control which captured the mouse (e.g. dragging a sizable border).
    //* It keeps receiving MouseMove/MouseUp until the left button is released.
    FControlCapture: TTyroControl;
    function GetActive: Boolean;

    procedure Help_Command(Params: TStrings);
    procedure Dir_Command(Params: TStrings);
    procedure Clear_Command(Params: TStrings);
    procedure Exit_Command(Params: TStrings);
    procedure Load_Command(Params: TStrings);
    procedure Save_Command(Params: TStrings);
    procedure State_Command(Params: TStrings);
    procedure Run_Command(Params: TStrings);
    procedure Stop_Command(Params: TStrings);
    procedure Edit_Command(Params: TStrings);
    procedure Sprite_Command(Params: TStrings);
    procedure New_Command(Params: TStrings);
    //* Console `debug [on|off]`: toggle the DBGp auto-connect (IsDebug), the
    //* same switch the --debug command-line option sets. See Debug_Command.
    procedure Debug_Command(Params: TStrings);

    procedure EditorClosed(Sender: TObject);
    procedure EditorSave(Sender: TObject);

    procedure SaveEditorSource;
    //* Autosave (P1-5): mirror the editor buffer to a hidden file so a crash
    //* cannot lose unsaved work, and restore it on the next start. See
    //* AutosaveTick / RecoverAutosave.
    function AutosaveFileName: string;
    procedure SaveAutosaveFile(const ASource: string);
    procedure AutosaveTick;
    procedure RecoverAutosave;
    procedure ClearAutosave;
    //* Safe mode (P1-5): load the [safe] allow-list and push the policy into
    //* the radio player. Called once per run, after LoadConfig.
    procedure ApplySafeMode;
    procedure LoadScriptThread;
    procedure RunScriptThread;
    procedure StopScriptRun;
    procedure StopScriptThread;
    procedure Clear;
    procedure ClearCanvas(ACanvas: TTyroCanvas);
    procedure ClearScriptSprites;
    procedure ClearScriptImages;
    procedure ClearScriptTiles;
    procedure ClearScriptModels;
    procedure ClearScriptParticles;
    procedure ShowWindowAfterScript;
    //* Service the command line lifecycle (--exit / --screenshot) once per
    //* frame. Returns True when this call terminated the session, so the main
    //* loop can stop after the current frame.
    function AutoLifecycle: Boolean;
    function GetScriptFailed: Boolean;

    procedure ShowFileList;
    procedure HideFileList;
    procedure ToggleFileList;
    procedure RefreshFileList;
    procedure FileListPicked(Sender: TObject; const AFileName: string);
    procedure FileListDismissed(Sender: TObject);
  protected
    IsTerminated: Boolean;
    FCanvasLock: TmnCriticalSection;
    Camera2D: TCamera2D;
    procedure Terminate;

  protected
    FPrepared: Boolean; //InitWindow is used
    FQueue: TQueueObjects;
    //* The current worker. It owns the script clone it executes and frees it
    //* with the thread, hence a run is always a fresh clone + a fresh thread.
    FScriptThread: TTyroScriptThread;
    //* Engine-driven mode. When the worker's top-level chunk returns normally
    //* and the script defines update()/draw(), the engine keeps the worker's
    //* script (and its Lua state) alive and calls those callbacks on the main
    //* thread each frame (see OnScriptFinished). Main thread.
    FEngineDriven: Boolean;
    //* A finished run exposed no frame callbacks (or errored): the main loop
    //* releases its worker, which closes the Lua state. Main thread.
    FPendingDispose: Boolean;
    //Command line script, should run in main thread only
    FScriptREPL: TTyroScript;
    //F4 script picker: lists the *.tyro and *.lua files of the current directory;
    //picking
    FFileList: TTyroFileList;
    FReadCallback: TConsoleReadEvent;
    FWaitingQueueObject: TQueueObject; //the queue object a script thread is blocked waiting on
    FQueuedScreenshot: String; //filename requested by Lua screenshot(); captured after the next present
    FPresentedFrame: Boolean;
    //* ssStarted: a worker was launched for the current run.
    //* ssFinished: latched by OnScriptFinished (worker -> main thread)
    //* before the worker can be disposed; AutoLifecycle must not look at
    //* FScriptThread.Started/Completed alone because the error path frees the
    //* thread after CheckSynchronize, so a bare --exit could hang forever.
    //* ssFailed: the finished run raised a Lua error.
    FScriptState: TScriptState;
    //* Kid-level helpers (P1-4): a soft pause freezes the scene but keeps
    //* drawing, restart requests are serviced at a safe point in the frame,
    //* and level drives the difficulty multiplier.
    FGamePaused: Boolean;
    FRestartRequested: Boolean;
    FGameLevel: Integer;
    FLastErrorRaw: string;
    FLastErrorLine: Integer;
    FLastErrorMsg: string;
    FErrorBaseMsg: string; //first line of the current error, for repeat counts
    FErrorRepeat: Integer;
    //* Command line lifecycle (see AutoLifecycle): --exit ends the session
    //* after FExitAfterSeconds, a bare --exit once the main script thread
    //* finished, and --screenshot captures the screen after
    //* FScreenshotAfterSeconds. Zero/False keeps the interactive behaviour.
    FExitAfterSeconds: Integer;
    FExitAfterScript: Boolean;
    FScreenshotAfterSeconds: Integer;
    FScreenshotFile: string;
    FScreenshotDone: Boolean;
    //* GetTime() (seconds) when the current run started, so the deadlines above
    //* are measured from the run and not from process start.
    FRunStart: Double;
    //* Autosave (P1-5): seconds accumulated since the last mirror of the editor
    //* buffer, and the text last written, so an unchanged buffer is not rewritten
    //* every interval.
    FAutoSaveTimer: Double;
    FAutoSaveLast: string;
    //* Safe mode (P1-5, --safe): a classroom switch that tightens the sandbox.
    //* FSafeAllow lists the hosts http_get/http_post/radio may reach; empty
    //* blocks all network while SafeMode is on.
    FSafeMode: Boolean;
    FSafeAllow: TStringList;
    //Cached width of the '999 FPS' label (moShowFPS), measured once.
    FFpsLabelWidth: Integer;
    //* Set once the engine has shown the window by itself after a headless
    //script finished without asking for one, so it happens a single time.
    FWindowAutoShown: Boolean;
    //* True while the queue/frame statistics panel is drawn in the top-left
    //* corner. Toggled with Ctrl+F10 or through the ShowQueueStats property.
    //* Diagnostics-facing: the counters it reports are only populated in debug
    //* builds, so a release build shows 0 for most of them.
    FShowQueueStats: Boolean;
    //* True while the keyboard shortcuts help panel is drawn over the window.
    //* Toggled with F1 or through the ShowHelp property.
    FShowHelp: Boolean;
    //* F9 toggles a short API cheat sheet in the window (see DrawApiHelpPanel).
    FShowApiHelp: Boolean;
    //* Lua enter()/leave() queue grouping. FQueueHold counts the open enter()
    //* calls: while it is above zero ProcessQueue stops executing commands, so
    //* a whole group of draw calls is drawn at one drawing cycle instead of
    //* being spread over frames. FQueueFlush is the one-shot flag leave() sets
    //* to let the next ProcessQueue pass drain the held group without the
    //* per-frame time budget. Both are touched from the script thread, so all
    //* access goes through TInterlocked.
    FQueueHold: LongInt;
    FQueueFlush: LongInt;
    //* Count of active Lua pause() calls. While > 0 the main loop skips the
    //* scene simulation (physics, sprite animation/scripts, controls) so a
    //* paused script keeps showing a still frame; audio and input keep running.
    //* Raised/lowered on the script thread, read on the main thread, so access
    //* goes through TInterlocked.
    FScriptPause: LongInt;
    FRunning: LongInt;
    function GetRunning: Boolean;
    procedure SetRunning(AValue: Boolean);
  protected
    Commands: TConsoleCommands;
    //* Free the controls a finished run left in the window. Every run calls this
    //* before it starts the next one; it is protected so a test can drive the
    //* same step without starting a worker.
    procedure ClearScriptControls;
    procedure ConsoleInput(AInput: UTF8String);
    procedure ExecuteCommand(ACommand: string);
    //If the word typed is not a builtin command it is treated as a one line
    //Lua script run on FScriptREPL's Lua state, so variables assigned in the
    //console survive across lines (and are shared with the main script).
    function RunLuaLine(const ALine: string): Boolean;
    procedure RegisterCommands;

  public
    constructor Create;
    destructor Destroy; override;

    //* TextureMode create texture with canvas
    procedure PrepareWindow(AWidth, AHeight: Integer); overload;
    //* Load optional gamepad mappings next to the executable: the SDL
    //* 'gamecontrollerdb.txt' database first, then 'gamepadmappings.txt' so the
    //* user's own lines win. Generic controllers need an entry here or every
    //* button and axis reads as released.
    procedure LoadGamepadMappings;
    procedure ShowWindow(AWidth, AHeight: Integer); overload;
    procedure ShowWindow; overload;
    procedure SetFPS(FPS: Integer); virtual;
    procedure HideWindow; virtual;

    //* Resize the window (and canvas) to the given size; canvas is inset by margin + border
    procedure ResizeWindow(AWidth, AHeight: Integer); virtual;

    //* Before Show window
    procedure Load; virtual;
    procedure Run(AOptions: TTyroEngineOptions = [moMainWindow, moShowFPS]);
    procedure Unload; virtual;
    //* After window initialized and other resource, load your resources here
    procedure Start; virtual;
    procedure Update; virtual;
    procedure Draw; virtual;

    //When application exit, unload your resources
    procedure ProcessQueue;
    //The scene's shared slow-motion factor (world.timescale), 1 when there
    //is no world yet. Every scene step multiplies its frame time by it.
    function TimeScale: Single;

    //* Snapshot of the queue/frame diagnostics (see TQueueStats). Safe to call
    //* from any thread; backs the Lua 'queue' table.
    function QueueStats: TQueueStats;

    //* Handle files dropped onto the window (from Explorer). Processes .tyro/.lua
    //* to open and run them, and .bdf to load a custom font.
    procedure HandleDroppedFiles;

    function Terminated: Boolean; virtual;
    procedure ProcessInput; virtual;
    //* Draw the queue/frame statistics panel (see FShowQueueStats) in the
    //* window's top-left corner. A no-op when the panel is hidden. Called from
    //* the drawing cycle, after the world and the controls, so it stays on top.
    procedure DrawQueueStats;
    //* Draw the keyboard shortcuts help panel (see FShowHelp), centered on the
    //* screen. Called from the drawing cycle after DrawQueueStats, so it is the
    //* top-most layer.
    procedure DrawHelpPanel;
    procedure DrawApiHelpPanel;
    //* A red strip at the top of the window while the last script failure is
    //* unfixed. Drawn last so no game layer can hide it; cleared on rerun.
    procedure DrawErrorBanner;
    //* Small bottom-right badge with a semi-alpha red background while a
    //* DBGp script is stopped; the frozen scene stays visible behind it.
    //* Drawn last so no game layer can hide it.
    procedure DrawDebuggerPausedOverlay;

    procedure LoadConfig;
    procedure Stop; //and wait
    procedure Shutdown; virtual;

    //* Called on the main thread (queued by the worker) after a script's
    //* top-level chunk returned. Decides the run's fate: when the script exposes
    //* update()/draw() the engine keeps its state and drives it from the main
    //* loop (FEngineDriven); otherwise (or on a Lua error) the completed worker
    //* is released, which closes the Lua state. See TTyroScriptThread.Execute.
    procedure OnScriptFinished(AScript: TTyroScript);

    //* Register the queue object a script thread is about to block on, so Stop
    //* can signal its event and unblock the thread (e.g. console read()).
    //* Returns False when the engine is stopping: the caller must not block.
    function RegisterWaiting(AQueueObject: TQueueObject): Boolean;
    //* Clear the registration made by RegisterWaiting.
    procedure UnregisterWaiting(AQueueObject: TQueueObject);
    //* Signal the event of the registered waiting queue object (used by Stop).
    procedure CancelWaiting;

    procedure StartConsoleRead;
    procedure StartConsoleReadEx(const Prompt: string; ACallback: TConsoleReadEvent);
    procedure CancelConsoleRead(AReader: TReadConsoleObject);
    //* Request a screenshot of the next presented frame. Safe to call from any
    //* thread (e.g. the Lua script thread); the file is written right after
    //* EndDrawing on the main thread.
    procedure QueueScreenshot(const AFileName: String);

    //* Lua enter(): hold the processing queue. Commands keep being queued by
    //* the script, but ProcessQueue stops executing them until ReleaseQueue
    //* balances the hold, so the group is drawn at one drawing cycle. Nested
    //* enter() calls count up; safe to call from any thread.
    procedure HoldQueue;
    //* Lua leave(): release the hold taken by HoldQueue. When the last hold is
    //* released the next ProcessQueue pass drains the whole held group in one
    //* go (no per-frame time budget). Safe to call from any thread; an
    //* unbalanced leave() (more leaves than enters) is ignored.
    procedure ReleaseQueue;

    //* Lua pause(): mark the engine as paused so the main loop freezes the
    //* scene (physics, sprite animation/on_update, controls) while it waits.
    //* The caller makes the matching EndScriptPause call in a finally. Audio
    //* and input are untouched, so music keeps playing and the window stays
    //* responsive. Safe to call from any thread; nested pauses count up.
    procedure BeginScriptPause;
    procedure EndScriptPause;
    //* True while at least one script pause() is active.
    function GetScriptPaused: Boolean;
    //* True while a Lua pause() has frozen the scene (see BeginScriptPause).
    property ScriptPaused: Boolean read GetScriptPaused;
    //* True while the DBGp debugger has the running script stopped in its hook.
    function GetDebuggerStopped: Boolean;
    //* The main loop polls this to freeze the scene and show the paused overlay.
    property DebuggerStopped: Boolean read GetDebuggerStopped;

    //The arcade button pairs moved to Engine.Input (TTyroInput); only the
    //non-input game.* helpers stay here so the Lua table remains a thin
    //binding (see TLuaGame in TyroLua).
    //* Reads the integer kept in AFileName (a plain text file resolved against
    //* the engine's data folder, Res.DataPath), or ADefault when the file
    //* does not exist or does not hold a number. Backs score.hi_load().
    function LoadHighScore(const AFileName: string; ADefault: Int64): Int64;
    //* Stores AScore in AFileName only when it beats the stored value and
    //* returns the best score, creating the file when it is missing. When the
    //* path lands outside the data folder the score is not written and AScore
    //* is returned as-is. Backs score.hi_save().
    function SaveHighScore(const AFileName: string; AScore: Int64): Int64;
    //* Read a score board (name<TAB>score lines, one per row) and return it
    //* sorted best first, at most ALimit rows (clamped 1..100). A missing
    //* board is an empty list, not an error. Backs score.top().
    function ScoresTop(const AFileName: string; ALimit: Integer;
      out AEntries: TTyroScoreEntries; out AError: string): Boolean;
    //* Append AName/AScore to the board, re-sort, keep the best ALimit rows and
    //* write it back. Backs score.add().
    function ScoresAdd(const AFileName, AName: string; AScore: Int64;
      ALimit: Integer; out AEntries: TTyroScoreEntries; out AError: string): Boolean;
    //* Highest score on the board, or 0 for an empty board. Backs score.best().
    function ScoresBest(const AFileName: string; out ABest: Int64; out AError: string): Boolean;
    //* One step of the small linear congruential generator behind rng():
    //* advances AState (keep it in the caller, e.g. a Lua table field) and
    //* returns the new value scaled to 0..<1.
    function RngNext(var AState: Int64): Double;
    //* clamp(): keeps V inside the Lo..Hi range.
    function ClampValue(V, Lo, Hi: Double): Double;
    //* lerp(): the point T (0..1) of the way from A to B.
    function LerpValue(A, B, T: Double): Double;
    //* sign(): -1, 0 or 1 for the sign of V.
    function SignValue(V: Double): Integer;
    //* dist(): straight-line distance between (X1,Y1) and (X2,Y2).
    function PointsDist(X1, Y1, X2, Y2: Double): Double;
    //* aabb(): whether two boxes given as (x, y, width, height) overlap.
    function BoxesOverlap(X1, Y1, W1, H1, X2, Y2, W2, H2: Double): Boolean;
    //* game.difficulty([level]): clamp the level to 1..10, store it and set
    //* the scene timescale that goes with it. Backs game.difficulty().
    function Difficulty(ALevel: Integer): Integer;
    //* sound.generate(file, freq, ms [, wave [, volume]]): resolve the file
    //* inside the workspace and write the WAV. AError explains a refusal.
    //* Backs sound.generate().
    function SoundGenerate(const AFileName: string; AFrequency, ADurationMs: Integer; const AWaveform: string; AVolume: Double; out AError: string): Boolean;
    //* sound.play(...) argument handling without any Lua in it. The engine
    //* clamps the duration, checks that the file or waveform exists and hands
    //* back the ready-to-enqueue command; the Lua wrapper only collects args.
    function SoundPlayFreq(AFreq, APeriod: Integer; out AObject: TQueueObject): Boolean;
    function SoundPlayFile(const AFileName: string; AVolume: Single; out AObject: TQueueObject): Boolean;
    function SoundPlayWave(const AWaveName: string; AFreq, APeriod: Integer; out AObject: TQueueObject): Boolean;
  public
    ScriptFile: string;//Full file name , that to run in ScriptThread
    ScriptSource: string; //Shout pass to Thread to run it

    //Board where Lua drawing on it
    Board: TTyroCanvas;

    //Paint sheets made by images.new() (of TTyroTextureCanvas, engine owns
    //them): the game script draws on them, sprites copy their pixels with
    //sprite:fromimage(). A script thread can neither create nor free GL
    //memory, so they live and die on the Engine thread (see ClearScriptImages).
    Images: TList;

    World: TTyroWorld;

    //Window for UI controls
    Window: TTyroWindow;

    Console: TTyroTerminal;
    Output: TTyroOutput;
    Editor: TyroEditor;
    //* Sprite editor opened with "edit file.sprite", "edit file.png",
    //* the "sprite" command, or F3.
    SpriteEditor: TSpriteEditor;

    //* Lua `state` and `scene` tables are bound to these engine objects: the
    //* same methods an FPC/Delphi game calls, with only the Lua translation in
    //* TyroLua.pas.
    //* Lua 'game' button helpers live here (Engine.Input.PausePressed, ...).
    Input: TTyroInput;
    State: TTyroState;
    Scene: TTyroScenes;
    Scores: TTyroScores;
    Sprites: TSprites;
    Tiles: TTiles;
    //* 3D models the script created (see TyroModels); drawn by the engine in a
    //* top-down pixel pass between the 2D scene and the controls.
    Models: TModels3D;
    //* Engine-owned particle sparks (see TyroParticles); the script throws a
    //* burst with particles.emit() and the engine steps and draws it, on top
    //* of the 3D models (under them when emitted with under = true), until
    //* the last spark fades.
    Particles: TParticles;
    Physics: TPhysics;
    //* Scrolling parallax backgrounds the script created (see TyroParallax).
    Parallaxes: TParallaxes;

    Screen: TTyroCanvas; //Top most texture

    property Running: Boolean read GetRunning write SetRunning;
    property Active: Boolean read GetActive;
    //* game.paused / game.level - see TLuaGame in TyroLua.
    property GamePaused: Boolean read FGamePaused write FGamePaused;
    property GameLevel: Integer read FGameLevel write FGameLevel;
    procedure ToggleGamePause;
    procedure RequestRestart;
    //* Show/hide the queue/frame statistics panel (also Ctrl+F10). See
    //* FShowQueueStats: the diagnostic counters read 0 outside debug builds.
    property ShowQueueStats: Boolean read FShowQueueStats write FShowQueueStats;
    //* Show/hide the keyboard shortcuts help panel (also F1).
    property ShowHelp: Boolean read FShowHelp write FShowHelp;
    property ShowApiHelp: Boolean read FShowApiHelp write FShowApiHelp;
    //* A non-blocking console.read() never calls Wait(), so the reader must
    //* be unregistered here before its owner frees it.
    procedure ReleaseWaiting(AQueueObject: TQueueObject);

    procedure ShowConsole(AX, AY, AWidth, AHeight: Integer); overload;
    procedure ShowConsole; overload;
    procedure HideConsole;
    procedure ToggleConsole;
    procedure ToggleOutput;
    //* A plain-language hint shown in the visible Output panel (and recorded
    //* in the console). Used for typo suggestions and missing assets, which
    //* used to go only to the hidden terminal.
    procedure Notice(const S: string);
    procedure ShowEditor;
    procedure HideEditor;
    procedure ToggleEditor;
    procedure ShowSpriteEditor(const AFileName: string = '');
    procedure HideSpriteEditor;
    procedure ToggleSpriteEditor;

    procedure LogWrite(Msg: string);
    procedure ReportScriptError(const AError: string);

    //* Fetch a URL over HTTP/HTTPS and return the response body as text.
    //* The request runs on the calling thread (the script worker), so a script
    //* that calls it blocks its own thread while the render loop keeps drawing.
    //* Returns False and fills AError when the request fails. Backs the Lua
    //* global http_get(url).
    function HttpGet(const AUrl: string; out ABody: string; out AError: string): Boolean;
    //* POST a request body to a URL and read the answer back as a string.
    //* AContentType goes out as the Content-Type header (empty sends none).
    //* Same thread rules as HttpGet: one client per call, the caller blocks
    //* while the render loop keeps drawing. Backs the Lua global
    //* http_post(url, body [, content_type]).
    function HttpPost(const AUrl, AData, AContentType: string; out ABody: string; out AError: string): Boolean;
    //* True when AUrl's host may be reached while SafeMode is on: the host must
    //* be in FSafeAllow (exact, or a subdomain of an entry). With SafeMode off
    //* every host is allowed. Backs the --safe classroom switch.
    function NetAllowed(const AUrl: string): Boolean;
    //* Add a host to the safe-mode allow-list. The config [safe] allow= line is
    //* the normal source; this lets tools and tests configure it directly.
    procedure AddSafeAllow(const AHost: string);

    property CanvasLock: TmnCriticalSection read FCanvasLock;
    property Options: TTyroEngineOptions read FOptions write FOptions;
    //* --safe: tighten the sandbox (network allow-list). Set by TyroApp from
    //* the command line, or by a safe=true line in the config.
    property SafeMode: Boolean read FSafeMode write FSafeMode;
    property FPS: Integer read FFPS write SetFPS;
    property Queue: TQueueObjects read FQueue;
    //* True when the last run-and-exit script finished with a Lua error. Reset
    //* at the start of every run; only meaningful for the --exit/--execute CLI
    //* lifecycle where the main loop inspects it before releasing the worker.
    property ScriptFailed: Boolean read GetScriptFailed;

    //* --exit:N: end the session after N seconds of running (0 = never).
    property ExitAfterSeconds: Integer read FExitAfterSeconds write FExitAfterSeconds;
    //* Bare --exit: end the session once the main script thread has finished.
    property ExitAfterScript: Boolean read FExitAfterScript write FExitAfterScript;
    //* --screenshot:N: capture the screen N seconds into the run (0 = never).
    property ScreenshotAfterSeconds: Integer read FScreenshotAfterSeconds write FScreenshotAfterSeconds;
    //* File the timed screenshot is written to; empty picks screenshot.png in
    //* the working path.
    property ScreenshotFile: String read FScreenshotFile write FScreenshotFile;

    property Sizable: Boolean read FSizable write FSizable;
  end;
{
  function IntToFPColor(I: Integer): TFPColor;
  function FPColorToInt(C: TFPColor): Integer;
  function RayColorOf(Color: TFPColor): TRGBAColor;
}
var
  Engine : TTyroEngine = nil;

// The window icon of the engine is the application's own icon: tyro.ico is
// linked into the executable by the {$R *.res} of tyro.lpr, so nothing has to
// ship beside the exe. Returns the biggest PNG picture of those icon resources
// decoded by raylib, or an empty image (Data = nil) when the executable carries
// none; in that case a tyro.png next to the executable, if there is one, is
// used instead.
function LoadApplicationIconImage: TImage;

//* True when a file name carries a drive or a UNC root and must be used as it
//* stands. Shared with the Lua wrappers so script paths are checked in one
//* place, not twice with slightly different rules.
function IsRootedName(const FileName: string): Boolean;
//* Resolve a script-supplied file name inside the workspace, or '' when no
//* candidate is contained. Backs every Lua API that takes a file name.
function ResolveAndValidatePath(const FileName, ABasePath: string): string;
//* Cap a Lua sound duration at 10 s before it reaches the sample allocator.
function ClampSoundPeriod(APeriod: Integer): Integer;

implementation

uses
  TyroRadio, TyroSpectrum, mnHttpClient, mnModules, Math;

procedure EngineAssetMissing(const S: string); forward;

const
  //* "tyro player.sprite" opens a window with room for the editor's tool
  //* column and side panels; the default script window is too narrow.
  cSpriteEditorWindowWidth = 1000;
  cSpriteEditorWindowHeight = 680;

{$IFDEF MMLDEBUG}
var
  FDebugFrameCount: Integer = 0;
{$ENDIF}

{
function IntToFPColor(I: Integer): TFPColor;
begin
  Result.Alpha := I and $ff;
  Result.Alpha := Result.Alpha + (Result.Alpha shl 8);

  I := I shr 8;
  Result.Blue := I and $ff;
  Result.Blue := Result.Blue + (Result.Blue shl 8);
  I := I shr 8;
  Result.Green := I and $ff;
  Result.Green := Result.Green + (Result.Green shl 8);
  I := I shr 8;
  Result.Red := I and $ff;
  Result.Red := Result.Red + (Result.Red shl 8);
end;

function FPColorToInt(C: TFPColor): Integer;
begin
  Result := hi(C.Red);
  Result := Result shl 8;
  Result := Result or hi(C.Green);
  Result := Result shl 8;
  Result := Result or hi(C.Blue);
  Result := Result shl 8;
  Result := Result or hi(C.Alpha);
end;

function RayColorOf(Color: TFPColor): TRGBAColor;
begin
  Result.Alpha := hi(Color.Alpha);
  Result.Red := hi(Color.Red);
  Result.Green := hi(Color.Green);
  Result.Blue := hi(Color.Blue);
end;
}

{ TTyroEngine }

{ Convert a Unicode codepoint to a UTF-8 encoded short string (TUTF8Char) }
function CodePointToUTF8(Ch: Integer): TUTF8Char;
begin
  if Ch < $80 then
    Result := TUTF8Char(Chr(Ch))
  else if Ch < $800 then
    Result := TUTF8Char(Chr($C0 or (Ch shr 6)) + Chr($80 or (Ch and $3F)))
  else if Ch < $10000 then
    Result := TUTF8Char(Chr($E0 or (Ch shr 12)) + Chr($80 or ((Ch shr 6) and $3F)) + Chr($80 or (Ch and $3F)))
  else
    Result := TUTF8Char('');
end;

function TTyroEngine.Terminated: Boolean;
begin
  Result := IsTerminated;
end;

procedure TTyroEngine.SetFPS(FPS: Integer);
begin
  FFPS := FPS;
  SetTargetFPS(FPS);
end;

procedure TTyroEngine.ShowWindow;
begin
  ShowWindow(cDefaultWindowWidth, cDefaultWindowHeight);
end;

procedure TTyroEngine.HideWindow;
begin
  if RayLib.IsWindowReady then
    RayLib.SetWindowState([FLAG_WINDOW_HIDDEN]);
end;

procedure TTyroEngine.Run(AOptions: TTyroEngineOptions);
var
  aSpriteStart: Boolean;
  DebuggerStopped: Boolean;
begin
  PrepareWindow(cDefaultWindowWidth, cDefaultWindowHeight);

  LoadConfig;
  //Safe mode policy: load the allow-list and hand it to the radio player before
  //any script can reach the network.
  ApplySafeMode;
  //ShowWindow(ScreenWidth, ScreenHeight); //with option to show window /w
  Running := True;
  Load;
  Res.Load;
  //A sprite document opens the sprite editor instead of running as a script.
  //Remembered before LoadScriptThread clears ScriptFile, because the window
  //is shown bigger for it a few lines below.
  aSpriteStart := IsSpriteDocument(ScriptFile);
  LoadScriptThread;
  //Restore any unsaved buffer a previous session crashed with, before the first
  //run, so the recovered work is what executes and what the editor opens on.
  RecoverAutosave;
  Log.WriteLn('WorkPath: ' + Res.WorkPath);
  Log.WriteLn('DataPath: ' + Res.DataPath);
  Options := Options + AOptions;
  Start;
  //The --exit/--screenshot deadlines are measured from now, when the script
  //starts, not from process start.
  FRunStart := GetTime();
  FScreenshotDone := False;
  if moMainWindow in AOptions then
  begin
    //The default script window is too narrow for the editor's tool and side
    //panels, so a sprite document opens a roomier one.
    if aSpriteStart then
      ShowWindow(cSpriteEditorWindowWidth, cSpriteEditorWindowHeight)
    else
      ShowWindow;
  end;
  {if Res.Config.Sections.ReadBool('show', 'console', False) then
  begin
    ShowConsole(0, 0, 0, 0);
    StartConsoleRead;
  end;

  if Res.Config.Sections.ReadBool('show', 'log', False) then
    Output.Show;}
  repeat
    if WindowShouldClose() then
    begin
      Shutdown;
      Terminate;
    end
    else
    begin
      { The hook blocks the script thread at a debugger stop. Publish that to
        this frame once so every freeze gate below sees the same value. }
      DebuggerStopped := (FScriptThread <> nil) and (FScriptThread.Script <> nil) and
        FScriptThread.Script.DebuggerStopped;
      //The touch frame is stepped before anything reads it, so the script's
      //update(), the on("touch") bindings and a polling script thread all see
      //the same set of fingers and the same press/release edge this frame.
      TyroInput.TouchStep;
      //The joystick direction edges are stepped on the same beat, so a stick
      //push reads as one press no matter how many times a script polls it.
      TyroInput.JoyStep;
      // Engine-driven mode: the top-level chunk returned but the script defined
      // update()/draw(), so run them here on the main thread. They queue their
      // drawing commands like any script code, and the ProcessQueue pass below
      // drains them in this same frame. pause() freezes the scene (the script's
      // own update is part of that scene, so it is skipped while paused).
      if FEngineDriven and (FScriptThread <> nil) then
      begin
        if FScriptThread.Script.Stopped then
          //exit() (or Stop) ended the run: release the worker and its state.
          FPendingDispose := True
        else if (not ScriptPaused) and (not DebuggerStopped) then
        begin
          //game.paused freezes the scene (timers, tweens, physics) but draw()
          //still runs so the script can paint its own PAUSED overlay.
          //world.timescale (slow motion) stretches the frame time the script
          //sees, so update() and every timer inside it crawl together with
          //the physics, sprite animations and sparks stepped below.
          if not GamePaused then
            FScriptThread.Script.EngineUpdate(RayLib.GetFrameTime() * TimeScale);
          //update() may have called exit(); do not call into a terminated state.
          if (not FScriptThread.Script.Stopped) and (not ScriptPaused) then
            FScriptThread.Script.EngineDraw;
        end;
      end;

      // Queue work and media updates are independent of presentation. Hidden
      // mode still owns a live graphics/audio context and must service accepted
      // script commands before --exit can shut it down.
      ProcessQueue;
      //restart() from a script is serviced here, never from inside the queue
      //drain (RunScriptThread clears the queue and would break iteration).
      if FRestartRequested and
         ((FScriptThread = nil) or (ssFinished in FScriptState)) then
      begin
        FRestartRequested := False;
        RunScriptThread;
      end;

      Update;
      RayUpdates.Update;
      //A script file passed on the command line runs headless, so it can finish
      //without ever showing a window. Nothing would be on screen then, so show
      //the window after all and let the session continue.
      ShowWindowAfterScript;

      if not IsWindowHidden and IsWindowReady then
      begin
        if IsWindowHidden then
          break;

        if RayLib.IsWindowResized then
          ResizeWindow(RayLib.GetScreenWidth(), RayLib.GetScreenHeight());

        RayLib.BeginDrawing;
        if World.Opaque then
          World.Clear;

        try
          //Debugger stop: the scene keeps being presented. The script's
          //update()/draw() are skipped above, so the frame stays frozen in
          //state, but the board canvas, sprites and window controls keep
          //painting every frame; the corner badge marks the pause.
          //world.enable = false: the scene keeps running - the queue drains
          //above, so loads of sprites, textures and models still land - but
          //nothing of the world is presented: the board, sprites, models,
          //particles and controls all sit out the frame, and only the screen
          //canvas (the loading splash over the background) reaches the window.
          if World.Enabled then
          begin
            //The 2D world camera (the Lua `camera` table): the world point
            //parked on the window origin and the zoom it is painted at. Every
            //layer inside the Mode2D pass - parallax, board, sprites, sprite
            //scripts - rides it for free; the models and sparks passes get
            //the same numbers handed down so the whole world moves as one.
            //The screen canvas and the controls stay outside, as the HUD they
            //carry.
            Camera2D.Target := Vector2Of(World.CameraX, World.CameraY);
            Camera2D.Offset := Vector2Of(Window.Margin, Window.Margin);
            Camera2D.Zoom := World.CameraZoom;
            Camera2D.Rotation := 0;

            //A running shake (accident/error feedback) jitters the world camera,
            //so the canvas and the sprites move together while the terminal and
            //the other controls stay glued to the window.
            if World.UpdateShake(RayLib.GetFrameTime()) then
              Camera2D.Offset := Vector2Of(World.ShakeX, World.ShakeY);

            //3D models whose layer is negative sink UNDER the 2D world: their
            //pass runs before the board and the sprites, so everything on the
            //canvas covers them (their shade too). The default layer 0 never
            //comes here, so a world that does not opt in draws as ever.
            if (Models <> nil) and Models.HasUnder then
              Models.Draw(Camera2D.Offset.X, Camera2D.Offset.Y, Screen.Width, Screen.Height, True,
                Camera2D.Target.X, Camera2D.Target.Y, Camera2D.Zoom);

            RayLib.BeginMode2D(Camera2D);

            if Parallaxes <> nil then
              Parallaxes.Draw(Screen.Width, Screen.Height);

            //Canvas layer: normally at the bottom (its opaque background must not cover
            //the sprites); when BoardOnTop is set the script uses the canvas as a HUD and
            //it is composited after the sprites instead.
            Board.PostDraw;
            try
              Sprites.Draw;
            except
              on E: Exception do
              begin
                if IsConsole then
                  WriteLn('EX-DRAW: ' + E.ClassName + ': ' + E.Message);
                raise;
              end;
            end;
            Sprites.DrawScripts;
            Draw;
            EndMode2D;

            //Sparks whose layer stays below cLayerTop3D burn UNDER the jets:
            //they take a pass before the 3D models, so a model covers the
            //exhaust flame riding at its own tail. They take the same
            //margin/shake offset as everything else on this frame.
            if (Particles <> nil) and Particles.HasUnder then
              Particles.Draw(Camera2D.Offset.X, Camera2D.Offset.Y, True,
                Camera2D.Target.X, Camera2D.Target.Y, Camera2D.Zoom);

            //The 3D models ride above the 2D scene but below the controls, so the
            //pass sits between EndMode2D and the control tree. Camera2D.Offset is
            //the same margin/shake offset the board and sprites got, so everything
            //shakes together; the camera inside Draw maps it onto the models.
            if (Models <> nil) and Models.HasTop then
              Models.Draw(Camera2D.Offset.X, Camera2D.Offset.Y,
                RayLib.GetScreenWidth, RayLib.GetScreenHeight, False,
                Camera2D.Target.X, Camera2D.Target.Y, Camera2D.Zoom);

            //The top sprite band (layer >= cLayerTop3D) rides over the 3D pass:
            //the same 2D camera hands the sprites their margin/shake offset
            //again, so only the sprites the game lifted above the models come
            //back through here. The sparks stay painted after it, so an
            //explosion still reads over everything that made it.
            if (Sprites <> nil) and Sprites.HasTop then
            begin
              BeginMode2D(Camera2D);
              try
                Sprites.Draw(False);
              finally
                EndMode2D;
              end;
            end;

            //The sparks whose layer reaches cLayerTop3D ride on top of the 3D
            //models, so an explosion lifted that high reads over the jets and
            //sprites that made it; they take the same margin/shake offset the
            //models got and shake together with them.
            if (Particles <> nil) and Particles.HasTop then
              Particles.Draw(Camera2D.Offset.X, Camera2D.Offset.Y, False,
                Camera2D.Target.X, Camera2D.Target.Y, Camera2D.Zoom);

            if Window <> nil then
              Window.Paint;
          end;

          //The screen canvas is the one layer that survives world.enable =
          //false, so a splash can own the window while the world stays dark.
          Screen.PostDraw;

          if moShowFPS in Options then
          begin
            //The label width never changes ('999 FPS', default font), so pay
            //for MeasureText once instead of every frame.
            if FFpsLabelWidth = 0 then
              FFpsLabelWidth := RayLib.MeasureText('999 FPS', 20) + 5;
            RayLib.DrawFPS(RayLib.GetScreenWidth - FFpsLabelWidth, 5);
          end;

          //Queue/frame statistics panel (Ctrl+F10), on top of the controls.
          if FShowQueueStats then
            DrawQueueStats;
          //Keyboard shortcuts help panel (F1), then the error banner: the
          //banner stays visible even while the help panel is open.
          if FShowHelp then
            DrawHelpPanel;
          DrawApiHelpPanel;
          DrawErrorBanner;
          if DebuggerStopped then
            DrawDebuggerPausedOverlay;
        finally
          RayLib.EndDrawing;
          FPresentedFrame := True;
          {$ifdef diagnose}
          TInterlocked.Increment(FFrameCount);
          {$endif}
          //A screenshot requested by Lua screenshot() is captured right after
          //the frame has been presented, so it sees the finished image.
          if FQueuedScreenshot <> '' then
          begin
            Lock.Enter;
            try
              if FQueuedScreenshot <> '' then
              begin
                RayLib.TakeScreenshot(PUTF8Char(UTF8String(FQueuedScreenshot)));
                FQueuedScreenshot := '';
              end;
            finally
              Lock.Leave;
            end;
          end;
        end;
        HandleDroppedFiles;
        ProcessInput;
      end;
      //Command line lifecycle runs after the frame has been processed, so a
      //finishing script's last commands still land before --exit ends the
      //session; a screenshot armed here is captured at the next present.
      AutoLifecycle;
    end;
    //Run the worker->main-thread notifications (OnScriptFinished) first, so a
    //run that just ended is reflected in the flags before they are acted on.
    CheckSynchronize;
    //A finished run that exposed no frame callbacks (or errored) is released
    //here, which closes its Lua state. Done outside CheckSynchronize so the
    //worker (the source of the notification) is never freed from its own
    //callback. Engine-driven runs keep their worker and are released on the
    //next run/Stop.
    if FPendingDispose then
      StopScriptThread;
    {$ifdef FPC}
    {$else}
    //YieldProcessor;
    {$endif}
    //Yield;
    //ThreadSwitch;
    //Sleep(1); //Why do i need it here, for Radio thread starting?!!!
    //Do not spin while the script thread is parked in the debugger hook.
    if DebuggerStopped then
      Sleep(15);
  until Terminated;

  Unload;
end;

function TTyroEngine.GetActive: Boolean;
begin
  Result := Running;
end;

function TTyroEngine.GetRunning: Boolean;
begin
  Result := TInterlocked.Add(FRunning, 0) <> 0;
end;

procedure TTyroEngine.SetRunning(AValue: Boolean);
begin
  if AValue then
    TInterlocked.Exchange(FRunning, 1)
  else
    TInterlocked.Exchange(FRunning, 0);
end;

procedure TTyroEngine.CancelWaiting;
begin
  Lock.Enter;
  try
    // Keep the lock while cancelling so the waiter cannot unregister and
    // destroy the object before this call completes.
    if FWaitingQueueObject <> nil then
      FWaitingQueueObject.Cancel;
    FWaitingQueueObject := nil;
  finally
    Lock.Leave;
  end;
end;

procedure TTyroEngine.ReleaseWaiting(AQueueObject: TQueueObject);
begin
  UnregisterWaiting(AQueueObject);
end;

procedure TTyroEngine.UnregisterWaiting(AQueueObject: TQueueObject);
begin
  if AQueueObject = nil then
    Exit;
  Lock.Enter;
  try
    if FWaitingQueueObject = AQueueObject then
      FWaitingQueueObject := nil;
  finally
    Lock.Leave;
  end;
end;

function TTyroEngine.RegisterWaiting(AQueueObject: TQueueObject): Boolean;
begin
  Lock.Enter;
  try
    //When the engine is stopping do not register: the caller must not block.
    if Running then
      FWaitingQueueObject := AQueueObject
    else
      FWaitingQueueObject := nil;
    Result := FWaitingQueueObject = AQueueObject;
  finally
    Lock.Leave;
  end;
end;

procedure TTyroEngine.BeginScriptPause;
begin
  TInterlocked.Increment(FScriptPause);
end;

procedure TTyroEngine.EndScriptPause;
begin
  TInterlocked.Decrement(FScriptPause);
end;

function TTyroEngine.GetScriptPaused: Boolean;
begin
  Result := TInterlocked.Add(FScriptPause, 0) > 0;
end;

function TTyroEngine.GetDebuggerStopped: Boolean;
begin
  Result := (FScriptThread <> nil) and (FScriptThread.Script <> nil) and
    FScriptThread.Script.DebuggerStopped;
end;

procedure TTyroEngine.QueueScreenshot(const AFileName: String);
begin
  Lock.Enter;
  try
    FQueuedScreenshot := AFileName;
  finally
    Lock.Leave;
  end;
end;

procedure TTyroEngine.HoldQueue;
begin
  //Only the transition from an open gate to a closed one marks a commit
  //boundary: nested enter() calls must not move the watermark past the outer
  //hold's commands.
  TInterlocked.Increment(FQueueHold);
  //if TInterlocked.Increment(FQueueHold) = 1 then
  //  MarkQueueCommit;
end;

procedure TTyroEngine.ReleaseQueue;
begin
  if TInterlocked.Decrement(FQueueHold) <= 0 then
  begin
    //Clamp an unbalanced leave() back to zero ...
    TInterlocked.Exchange(FQueueHold, 0);
    //... and arm the one-shot flush: the next ProcessQueue pass drains the
    //whole held group in a single drawing cycle, without stopping at the
    //per-frame time budget the streaming drain uses.
    TInterlocked.Exchange(FQueueFlush, 1);
  end;
end;

procedure TTyroEngine.ProcessQueue;
var
  p: TQueueObject;
  fpd: Double;
  ft, ft2: Double;
  flush: Boolean;
  Consumed: Integer;
  Depth: Integer;
  Hold0: LongInt;
  //The render target actually bound right now, and the one the next object
  //wants. Raylib paints on whatever texture is bound, not on the Canvas a
  //draw object carries, so the pass has to re-bind between buffers.
  Bound, Target: TTyroCanvas;
begin
  Bound := Board;
  if Board <> nil then
  begin
    //A script that called enter() holds the queue: commands keep piling up,
    //but nothing is drawn until leave() releases the hold. A holder that has
    //already gone (a script that errored or was stopped between enter and
    //leave) is released here so it cannot lock drawing forever; the console
    //REPL has no worker thread, so it is not covered by that self-healing.
    Hold0 := TInterlocked.Add(FQueueHold, 0);
    if Hold0 > 0 then
    begin
      if (FScriptThread = nil) or (not FScriptThread.Active) then
      begin
        TInterlocked.Exchange(FQueueHold, 0);
        Hold0 := 0;
      end;
    end;

    //leave() asked for it: this pass ignores the frame time budget, so the
    //whole group queued between enter() and leave() lands in one cycle.
    flush := TInterlocked.Exchange(FQueueFlush, 0) <> 0;
    CanvasLock.Enter;
    try
      //Nothing queued: skip the whole texture-mode switch. Binding and
      //unbinding the render texture (BeginTextureMode/EndTextureMode) twice
      //per frame just to draw nothing costs GL state churn on every cycle.
      Lock.Enter;
      try
        Depth := Queue.Count;
        if Depth > 0 then
          p := Queue.Extract(Queue[0])
        else
          p := nil;
      finally
        Lock.Leave;
      end;

      if p = nil then
        Exit;

      {$ifdef diagnose}
      //Remember the backlog this pass starts with. A high-water mark that keeps
      //growing means the script thread queues commands faster than the main
      //loop drains them (see TQueueStats).
      if Depth > FQueueMaxDepth then
        FQueueMaxDepth := Depth;
      {$endif}

      ft := GetTime();
      fpd := (1 / FPS);
      Consumed := 0;
      {$ifdef diagnose}
      BudgetHit := False;
      {$endif}
      //The queue mixes draw commands for different buffers: world and canvas
      //commands paint on Board's texture, screen commands own their texture.
      //Raylib draws on the bound render texture - whatever a TDrawObject's
      //Canvas points at is meaningless unless it is bound - so the pass starts
      //on Board and re-binds every time an object asks for another canvas.
      //Without this the whole HUD lands on Board, below the sprites, models
      //and controls, and screen.clear() wipes the game scene instead.
      Bound := Board;
      Board.BeginDraw;
      while True do
      begin
        if p is TDrawObject then
        begin
          Target := TDrawObject(p).Canvas;
          if not (Target is TTyroTextureCanvas) then
            //The World canvas has no texture of its own: it paints on Board,
            //on top of whatever the screen commands left in the queue.
            Target := Board;
          if Target <> Bound then
          begin
            Bound.EndDraw;
            Target.BeginDraw;
            Bound := Target;
          end;
        end;
        try
          p.Execute;
        except
          on E: Exception do
          begin
            Notice('EX-QUEUE: ' + ClassName + ', ' + E.ClassName + ', ' + E.Message);
            //A failing queue object must not leak, abort the rest of the queue,
            //or leave the canvas half-drawn (EndDraw below still runs); log and
            //move on to the next queued object.
          end;
        end;
        FreeAndNil(p);
        Inc(Consumed);

        ft2 := GetTime() - ft;
        //Stop the pass at the frame time budget unless a flush was armed, and
        //also as soon as a fresh enter() is seen, so a command queued after
        //the hold began is never executed by this already-running pass.
        if (not flush) and (ft2 >= fpd) then
        begin
          //Budget exhausted while more commands may be waiting: the frame is
          //about to be drawn with a partial batch.
          {$ifdef diagnose}
          BudgetHit := True;
          {$endif}
          break;
        end;
        if TInterlocked.Add(FQueueHold, 0) > 0 then
          break;

        Lock.Enter;
        try
          if Queue.Count > 0 then
            p := Queue.Extract(Queue[0])
          else
            p := nil;
        finally
          Lock.Leave;
        end;
        if p = nil then
          Break;

      end;
      //Close whichever buffer the pass ended on, not necessarily Board.
      Bound.EndDraw;
    finally
      CanvasLock.Leave;
    end;
  end;
end;

function TTyroEngine.QueueStats: TQueueStats;
begin
  //Zero first: the diagnose-only counters below stay 0 when compiled out, so
  //the Lua 'queue' table keeps its shape and reports 0 for them.
  Result := Default(TQueueStats);
  Result.Holds := TInterlocked.Add(FQueueHold, 0);
  Lock.Enter;
  try
    Result.Depth := Queue.Count;
  finally
    Lock.Leave;
  end;
end;

{ Shared script path rules }

function IsRootedName(const FileName: string): Boolean;
begin
  Result := (Length(FileName) > 1) and ((FileName[2] = ':') or
    ((FileName[1] = '\') and (FileName[2] = '\')));
end;

function ResolveAndValidatePath(const FileName, ABasePath: string): string;
var
  Candidates: array[0..2] of string;
  Candidate: string;
  i: Integer;
begin
  Result := '';
  if (FileName = '') or (Res = nil) then
    Exit;
  if IsRootedName(FileName) then
  begin
    Candidate := ExpandFileName(FileName);
    if Res.IsPathInsideWorkspace(Candidate) then
      Result := Candidate;
    Exit;
  end;
  Candidates[0] := FileName;
  Candidates[1]:= IncludePathDelimiter(ABasePath) + FileName;
  Candidates[2]:= IncludePathDelimiter(Res.WorkPath) + FileName;
  for i := Low(Candidates) to High(Candidates) do
    if Candidates[i] <> '' then
      // ExpandFileName collapses "..", relative and UNC forms, so the
      // containment test can trust a plain prefix comparison.
      if Res.IsPathInsideWorkspace(ExpandFileName(Candidates[i])) then
        Exit(ExpandFileName(Candidates[i]));
end;

//A sound duration from Lua is milliseconds; the waveform generator allocates
//SampleRate * Seconds samples, so an outrageous value must never reach it.
const
  cMaxSoundPeriodMs = 10000;

function ClampSoundPeriod(APeriod: Integer): Integer;
begin
  if APeriod > cMaxSoundPeriodMs then
  begin
    Log.WriteLn(Format('Hint: sound duration %d ms is too long; using %d ms',
      [APeriod, cMaxSoundPeriodMs]));
    Result := cMaxSoundPeriodMs;
  end
  else
    Result := APeriod;
end;

{ State — the engine half of the Lua `state` table }

type
  TTyroStateSnap = class
  public
    Fields: TTyroStateFields;
  end;

  TTyroStateStack = class
  public
    Ptr: Pointer;
    Items: TList; //of TTyroStateSnap, oldest first
    constructor Create(APtr: Pointer);
    destructor Destroy; override;
  end;

constructor TTyroStateStack.Create(APtr: Pointer);
begin
  inherited Create;
  Ptr := APtr;
  Items := TList.Create;
end;

destructor TTyroStateStack.Destroy;
var
  I: Integer;
begin
  for I := 0 to Items.Count - 1 do
    TTyroStateSnap(Items[I]).Free;
  Items.Free;
  inherited;
end;

function CopyStateFields(const AFields: TTyroStateFields): TTyroStateFields;
var
  I: Integer;
begin
  SetLength(Result, Length(AFields));
  for I := 0 to High(AFields) do
    Result[I] := AFields[I];
end;

function SameStateKey(const A, B: TTyroStateField): Boolean;
begin
  Result := (A.IsNumberKey = B.IsNumberKey) and
    ((A.IsNumberKey and (A.NumberKey = B.NumberKey)) or
     ((not A.IsNumberKey) and (A.TextKey = B.TextKey)));
end;

constructor TTyroState.Create;
begin
  inherited;
  FStacks := TList.Create;
end;

destructor TTyroState.Destroy;
begin
  ClearAll;
  FStacks.Free;
  inherited;
end;

function TTyroState.Find(APtr: Pointer; ACreate: Boolean): TObject;
var
  I: Integer;
  Stack: TTyroStateStack;
begin
  Result := nil;
  for I := 0 to FStacks.Count - 1 do
  begin
    Stack := TTyroStateStack(FStacks[I]);
    if Stack.Ptr = APtr then
      Exit(Stack);
  end;
  if ACreate then
  begin
    Stack := TTyroStateStack.Create(APtr);
    FStacks.Add(Stack);
    Result := Stack;
  end;
end;

function TTyroState.Snapshot(const AFields: TTyroStateFields): TTyroStateFields;
begin
  Result := CopyStateFields(AFields);
end;

function TTyroState.Restore(const AFrom, ATo: TTyroStateFields): TTyroStateFields;
var
  I, J, N: Integer;
begin
  Result := CopyStateFields(ATo);
  for I := 0 to High(AFrom) do
  begin
    N := -1;
    for J := 0 to High(Result) do
      if SameStateKey(AFrom[I], Result[J]) then
      begin
        N := J;
        Break;
      end;
    if N < 0 then
    begin
      N := Length(Result);
      SetLength(Result, N + 1);
      Result[N].IsNumberKey := AFrom[I].IsNumberKey;
      Result[N].NumberKey := AFrom[I].NumberKey;
      Result[N].TextKey := AFrom[I].TextKey;
    end;
    Result[N].IsNumber := AFrom[I].IsNumber;
    Result[N].IsString := AFrom[I].IsString;
    Result[N].Number := AFrom[I].Number;
    Result[N].Text := AFrom[I].Text;
    Result[N].BoolValue := AFrom[I].BoolValue;
  end;
end;

function TTyroState.Remember(APtr: Pointer; const AFields: TTyroStateFields): Boolean;
var
  Stack: TTyroStateStack;
  Snap: TTyroStateSnap;
begin
  Stack := TTyroStateStack(Find(APtr, True));
  Snap := TTyroStateSnap.Create;
  Snap.Fields := CopyStateFields(AFields);
  Stack.Items.Add(Snap);
  Result := True;
end;

function TTyroState.Undo(APtr: Pointer; const AFields: TTyroStateFields;
  out AResult: TTyroStateFields): Boolean;
var
  Stack: TTyroStateStack;
  Snap: TTyroStateSnap;
begin
  AResult := nil;
  Result := False;
  Stack := TTyroStateStack(Find(APtr, False));
  if (Stack = nil) or (Stack.Items.Count = 0) then
    Exit;
  Snap := TTyroStateSnap(Stack.Items[Stack.Items.Count - 1]);
  AResult := Restore(Snap.Fields, AFields);
  Stack.Items.Delete(Stack.Items.Count - 1);
  Snap.Free;
  Result := True;
end;

function TTyroState.Count(APtr: Pointer): Integer;
var
  Stack: TTyroStateStack;
begin
  Stack := TTyroStateStack(Find(APtr, False));
  if Stack = nil then
    Result := 0
  else
    Result := Stack.Items.Count;
end;

procedure TTyroState.Clear(APtr: Pointer);
var
  I: Integer;
  Stack: TTyroStateStack;
begin
  for I := FStacks.Count - 1 downto 0 do
  begin
    Stack := TTyroStateStack(FStacks[I]);
    if Stack.Ptr = APtr then
    begin
      Stack.Free;
      FStacks.Delete(I);
    end;
  end;
end;

procedure TTyroState.ClearAll;
var
  I: Integer;
begin
  for I := FStacks.Count - 1 downto 0 do
  begin
    TObject(FStacks[I]).Free;
    FStacks.Delete(I);
  end;
end;

{ Scene — the engine half of the Lua `scene` table }

constructor TTyroScenes.Create;
begin
  inherited;
  FNames := TStringList.Create;
  FNames.CaseSensitive := False;
end;

destructor TTyroScenes.Destroy;
begin
  Clear;
  FNames.Free;
  inherited;
end;

function TTyroScenes.IndexOf(const AName: string): Integer;
begin
  Result := FNames.IndexOf(LowerCase(AName));
end;

function TTyroScenes.Add(const AName: string): Boolean;
var
  Key: string;
begin
  Key := LowerCase(AName);
  Result := Key <> '';
  if Result and (IndexOf(Key) < 0) then
    FNames.Add(Key);
end;

function TTyroScenes.Go(const AName: string; AContext: Pointer): Boolean;
var
  Key, Old: string;
begin
  Key := LowerCase(AName);
  Result := IndexOf(Key) >= 0;
  if not Result then
    Exit;
  Old := FCurrent;
  if (Old <> '') and Assigned(FOnLeave) then
    FOnLeave(Old, AContext);
  FCurrent := Key;
  if Assigned(FOnEnter) then
    FOnEnter(Key, AContext);
end;

function TTyroScenes.Current: string;
begin
  Result := FCurrent;
end;

procedure TTyroScenes.List(ANames: TStrings);
begin
  ANames.Assign(FNames);
end;

function TTyroScenes.Remove(const AName: string): Boolean;
var
  I: Integer;
begin
  I := IndexOf(AName);
  Result := I >= 0;
  if not Result then
    Exit;
  if FCurrent = FNames[I] then
    FCurrent := '';
  FNames.Delete(I);
end;

procedure TTyroScenes.Clear;
begin
  FNames.Clear;
  FCurrent := '';
end;

function TTyroScenes.Count: Integer;
begin
  Result := FNames.Count;
end;

procedure TTyroScenes.Update(AContext: Pointer; ADeltaTime: Double);
begin
  if (FCurrent <> '') and Assigned(FOnUpdate) then
    FOnUpdate(FCurrent, AContext, ADeltaTime);
end;

procedure TTyroScenes.Draw(AContext: Pointer);
begin
  if (FCurrent <> '') and Assigned(FOnDraw) then
    FOnDraw(FCurrent, AContext);
end;

{ Score boards }

function ScoreBoardPath(const AFileName: string): string;
begin
  //Same home as the high scores (Res.DataPath), same containment rule as
  //HighScorePath: a name that walks out of the data folder is refused.
  Result := '';
  if (AFileName = '') or (Res = nil) or (Res.DataPath = '') then
    Exit;
  Result := ExpandToPath(AFileName, Res.DataPath);
  if not Res.IsPathInside(Result, Res.DataPath) then
    Result := '';
end;

function ReadScoreBoard(const AFileName: string; out AEntries: TTyroScoreEntries;
  out AError: string): Boolean;
var
  Full: string;
  Lines: TStringList;
  I, Tab, N: Integer;
  Line, Name: string;
  Value: Int64;
begin
  Result := False;
  AError := '';
  SetLength(AEntries, 0);
  Full := ScoreBoardPath(AFileName);
  if Full = '' then
  begin
    AError := 'scores: ''' + AFileName + ''' resolves outside the data folder';
    Exit;
  end;
  if not SysUtils.FileExists(Full) then
    Exit(True); //no board yet is not an error
  Lines := TStringList.Create;
  try
    try
      Lines.LoadFromFile(Full);
    except
      on E: Exception do
      begin
        AError := 'scores: ' + E.Message;
        Exit;
      end;
    end;
    for I := 0 to Lines.Count - 1 do
    begin
      Line := Lines[I];
      Tab := Pos(#9, Line);
      if Tab < 2 then
        Continue;
      Name := Copy(Line, 1, Tab - 1);
      if not TryStrToInt64(Trim(Copy(Line, Tab + 1, MaxInt)), Value) then
        Continue;
      N := Length(AEntries);
      SetLength(AEntries, N + 1);
      AEntries[N].Name := Name;
      AEntries[N].Score := Value;
    end;
  finally
    Lines.Free;
  end;
  Result := True;
end;

function WriteScoreBoard(const AFileName: string; const AEntries: TTyroScoreEntries;
  out AError: string): Boolean;
var
  Full: string;
  Lines: TStringList;
  I: Integer;
begin
  Result := False;
  AError := '';
  Full := ScoreBoardPath(AFileName);
  if Full = '' then
  begin
    AError := 'scores: ''' + AFileName + ''' resolves outside the data folder';
    Exit;
  end;
  Lines := TStringList.Create;
  try
    for I := 0 to High(AEntries) do
      Lines.Add(AEntries[I].Name + #9 + IntToStr(AEntries[I].Score));
    try
      Lines.SaveToFile(Full);
      Result := True;
    except
      on E: Exception do
        AError := 'scores: ' + E.Message;
    end;
  finally
    Lines.Free;
  end;
end;

procedure SortScoreBoard(var AEntries: TTyroScoreEntries);
var
  I, J: Integer;
  Tmp: TTyroScoreEntry;
begin
  for I := 0 to High(AEntries) do
    for J := I + 1 to High(AEntries) do
      if AEntries[J].Score > AEntries[I].Score then
      begin
        Tmp := AEntries[I];
        AEntries[I] := AEntries[J];
        AEntries[J] := Tmp;
      end;
end;

function TTyroScores.Top(const AFileName: string; ALimit: Integer;
  out AEntries: TTyroScoreEntries; out AError: string): Boolean;
begin
  if ALimit < 1 then ALimit := 1;
  if ALimit > 100 then ALimit := 100;
  if not ReadScoreBoard(AFileName, AEntries, AError) then
    Exit(False);
  SortScoreBoard(AEntries);
  if Length(AEntries) > ALimit then
    SetLength(AEntries, ALimit);
  Result := True;
end;

function TTyroScores.Add(const AFileName, AName: string; AScore: Int64;
  ALimit: Integer; out AEntries: TTyroScoreEntries; out AError: string): Boolean;
var
  N: Integer;
begin
  if ALimit < 1 then ALimit := 1;
  if ALimit > 100 then ALimit := 100;
  if not ReadScoreBoard(AFileName, AEntries, AError) then
    Exit(False);
  N := Length(AEntries);
  SetLength(AEntries, N + 1);
  AEntries[N].Name := AName;
  AEntries[N].Score := AScore;
  SortScoreBoard(AEntries);
  if Length(AEntries) > ALimit then
    SetLength(AEntries, ALimit);
  if not WriteScoreBoard(AFileName, AEntries, AError) then
    Exit(False);
  Result := True;
end;

function TTyroScores.Best(const AFileName: string; out ABest: Int64;
  out AError: string): Boolean;
var
  Entries: TTyroScoreEntries;
begin
  ABest := 0;
  if not ReadScoreBoard(AFileName, Entries, AError) then
    Exit(False);
  SortScoreBoard(Entries);
  if Length(Entries) > 0 then
    ABest := Entries[0].Score;
  Result := True;
end;

function TTyroEngine.ScoresTop(const AFileName: string; ALimit: Integer;
  out AEntries: TTyroScoreEntries; out AError: string): Boolean;
begin
  Result := Scores.Top(AFileName, ALimit, AEntries, AError);
end;

function TTyroEngine.ScoresAdd(const AFileName, AName: string; AScore: Int64;
  ALimit: Integer; out AEntries: TTyroScoreEntries; out AError: string): Boolean;
begin
  Result := Scores.Add(AFileName, AName, AScore, ALimit, AEntries, AError);
end;

function TTyroEngine.ScoresBest(const AFileName: string; out ABest: Int64; out AError: string): Boolean;
begin
  Result := Scores.Best(AFileName, ABest, AError);
end;

function TTyroEngine.Difficulty(ALevel: Integer): Integer;
begin
  if ALevel < 1 then ALevel := 1;
  if ALevel > 10 then ALevel := 10;
  FGameLevel := ALevel;
  //One level is normal speed; higher levels crawl faster, lower never slow.
  World.TimeScale := 1.0 + (FGameLevel - 1) * 0.08;
  Result := FGameLevel;
end;

function TTyroEngine.SoundGenerate(const AFileName: string; AFrequency, ADurationMs: Integer; const AWaveform: string; AVolume: Double;
  out AError: string): Boolean;
var
  Full: string;
begin
  AError := '';
  if AFileName = '' then
  begin
    AError := 'sound.generate: missing file name';
    Exit(False);
  end;
  Full := ResolveAndValidatePath(AFileName, Res.WorkPath);
  if Full = '' then
  begin
    AError := 'sound.generate: ''' + AFileName + ''' resolves outside the workspace';
    Exit(False);
  end;
  if not GenerateWaveFile(Full, AFrequency, ADurationMs, AWaveform, AVolume) then
  begin
    AError := 'sound.generate: bad arguments or cannot write ' + AFileName;
    Exit(False);
  end;
  Result := True;
end;

function TTyroEngine.SoundPlayFreq(AFreq, APeriod: Integer;
  out AObject: TQueueObject): Boolean;
begin
  AObject := nil;
  if AFreq <= 0 then
    Exit(False);
  if APeriod <= 0 then
    APeriod := 500;
  AObject := TPlaySoundObject.Create(AFreq, ClampSoundPeriod(APeriod), '');
  Result := True;
end;

function TTyroEngine.SoundPlayFile(const AFileName: string; AVolume: Single;
  out AObject: TQueueObject): Boolean;
var
  Full: string;
begin
  AObject := nil;
  Full := Res.GuessFileName(AFileName, Res.WorkPath);
  if (Full = '') or not (SysUtils.FileExists(Full) or
    ((SoundCache <> nil) and (SoundCache.Find(Full) <> nil))) then
    Exit(False);
  AObject := TPlaySoundFileObject.Create(Full, AVolume);
  Result := True;
end;

function TTyroEngine.SoundPlayWave(const AWaveName: string; AFreq, APeriod: Integer;
  out AObject: TQueueObject): Boolean;
begin
  AObject := nil;
  if AWaveName = '' then
    Exit(False);
  if AFreq <= 0 then
    AFreq := 440;
  if APeriod <= 0 then
    APeriod := 500;
  if (WaveForms <> nil) and (WaveForms.Find(AWaveName) = nil) then
    Exit(False);
  AObject := TPlaySoundObject.Create(AFreq, ClampSoundPeriod(APeriod), AWaveName);
  Result := True;
end;

//A high-score file lives in the engine's data folder (Res.DataPath: the
//datapath= config key, or the user's data folder with a `tyro` subdirectory)
//so scores survive anywhere the game runs, not just beside the script.
//Relative names are resolved against it and a rooted name is taken as it
//stands; either way the result must stay inside it, so a script cannot use
//these helpers to touch arbitrary files. '' when the name is unusable.
function HighScorePath(const AFileName: string): string;
begin
  Result := '';
  if (AFileName = '') or (Res = nil) or (Res.DataPath = '') then
    Exit;
  Result := ExpandToPath(AFileName, Res.DataPath);
  if not Res.IsPathInside(Result, Res.DataPath) then
    Result := '';
end;

function TTyroEngine.LoadHighScore(const AFileName: string; ADefault: Int64): Int64;
var
  Full: string;
  F: TextFile;
  Line: string;
begin
  Result := ADefault;
  Full := HighScorePath(AFileName);
  if (Full = '') or not SysUtils.FileExists(Full) then
    Exit;
  //The board is one number on the first line; anything else reads as missing.
  AssignFile(F, Full);
  try
    Reset(F);
  except
    Exit;
  end;
  try
    if not EOF(F) then
      ReadLn(F, Line);
  finally
    CloseFile(F);
  end;
  if not TryStrToInt64(Trim(Line), Result) then
    Result := ADefault;
end;

function TTyroEngine.SaveHighScore(const AFileName: string; AScore: Int64): Int64;
var
  Full: string;
  Best: Int64;
  F: TextFile;
begin
  Full := HighScorePath(AFileName);
  if Full = '' then
    Exit(AScore); //cannot write inside the data folder: report, do not store
  Best := LoadHighScore(AFileName, Low(Int64));
  if (Best <> Low(Int64)) and (Best >= AScore) then
    Exit(Best); //the board already holds a better score
  AssignFile(F, Full);
  try
    Rewrite(F);
    try
      WriteLn(F, AScore);
    finally
      CloseFile(F);
    end;
  except
    //best effort, like play(): a failed write never breaks the game
  end;
  Result := AScore;
end;

function TTyroEngine.RngNext(var AState: Int64): Double;
begin
  //Borland's classic LCG: cheap, good enough for level layouts and effects,
  //and repeating exactly for a given seed, unlike the global rand().
  AState := (AState * 1103515245 + 12345) and $7FFFFFFF;
  Result := AState / 2147483648.0;
end;

function TTyroEngine.ClampValue(V, Lo, Hi: Double): Double;
begin
  if V < Lo then
    Result := Lo
  else if V > Hi then
    Result := Hi
  else
    Result := V;
end;

function TTyroEngine.LerpValue(A, B, T: Double): Double;
begin
  Result := A + (B - A) * T;
end;

function TTyroEngine.SignValue(V: Double): Integer;
begin
  if V > 0 then
    Result := 1
  else if V < 0 then
    Result := -1
  else
    Result := 0;
end;

function TTyroEngine.PointsDist(X1, Y1, X2, Y2: Double): Double;
var
  DX, DY: Double;
begin
  DX := X2 - X1;
  DY := Y2 - Y1;
  Result := Sqrt(DX * DX + DY * DY);
end;

function TTyroEngine.BoxesOverlap(X1, Y1, W1, H1, X2, Y2, W2, H2: Double): Boolean;
begin
  Result := (X1 < X2 + W2) and (X2 < X1 + W1) and
            (Y1 < Y2 + H2) and (Y2 < Y1 + H1);
end;

procedure TTyroEngine.DrawQueueStats;
const
  cPad = 8;
  cFont = 16;
  cLine = 17;
var
  Stats: TQueueStats;
  Lines: TArray<string>;
  i: Integer;
  w, maxW, x, y, h: Integer;
begin
  Stats := QueueStats;
  //Two label/value columns per row to keep the panel short enough for a small
  //window; the header row names the panel and its shortcut.
  Lines := [
    Format('%-8s %-6d   %-8s %-6d', ['LastGap', Stats.LastGap, 'Maxgap', Stats.MaxGap]),
    Format('%-8s %-6d', ['FPS', RayLib.GetFPS])
  ];
  //Size the panel to its widest line, measured with the default font.
  x := cPad;
  y := cPad;
  h := cPad * 2 + Length(Lines) * cLine;
  maxW := 0;
  for i := 0 to High(Lines) do
  begin
    w := Length(Lines[i]) * Res.Font.Width;
    if w > maxW then
      maxW := w;
  end;
  //Translucent backdrop so the text stays readable over any drawing.
  RayLib.DrawRectangle(x - cPad, y - cPad, maxW + cPad * 2, h, clBlack.ReplaceAlpha(200));
  RayLib.DrawRectangleLines(x - cPad, y - cPad, maxW + cPad * 2, h, clGray);

  for i := 0 to High(Lines) do
    RayLib.DrawTextEx(Res.Font.Data, PUTF8Char(UTF8String(Lines[i])), Vector2Of(x, y + i * cLine), Res.Font.Height, 0, clWhite);
end;

procedure TTyroEngine.DrawHelpPanel;
const
  cPad = 10;
  cLine = 18;
  cKeyCol = 11; //column where the descriptions start, in characters
  cTitle = 'Keyboard shortcuts (F1 to close)';
type
  THotkey = record
    Key: string;
    Desc: string;
  end;
const
  cKeys: array[0..12] of THotkey = (
    (Key: 'F1';       Desc: 'Show / hide this help'),
    (Key: 'F9';       Desc: 'API cheat sheet'),
    (Key: 'F2';       Desc: 'Code editor'),
    (Key: 'F3';       Desc: 'Sprite editor'),
    (Key: 'F4';       Desc: 'Open a script file'),
    (Key: 'F5';       Desc: 'Run the script'),
    (Key: 'F7';       Desc: 'Output panel'),
    (Key: 'F8';       Desc: 'Console'),
    (Key: 'F8 > new'; Desc: 'Type "new game" for a starter script'),
    (Key: 'F8 > save'; Desc: 'Type "save mygame" to keep your work'),
    (Key: 'Ctrl+F10'; Desc: 'Stats panel'),
    (Key: 'Ctrl+S';   Desc: 'Save the file (then F5 to run)'),
    (Key: 'ESC';      Desc: 'Close the editor or file list'));
var
  i: Integer;
  w, maxW, x, y, h: Integer;
begin
  //Size the panel to its widest row, measured with the default font, then
  //center it on the screen so it stays readable over any scene.
  maxW := Length(cTitle);
  for i := Low(cKeys) to High(cKeys) do
  begin
    w := cKeyCol + Length(cKeys[i].Desc);
    if w > maxW then
      maxW := w;
  end;
  w := maxW * Res.Font.Width + cPad * 2;
  h := (Length(cKeys) + 1) * cLine + cPad * 2;
  x := (RayLib.GetScreenWidth - w) div 2;
  y := (RayLib.GetScreenHeight - h) div 2;
  //Translucent backdrop so the text stays readable over any drawing.
  RayLib.DrawRectangle(x, y, w, h, clBlack.ReplaceAlpha(220));
  RayLib.DrawRectangleLines(x, y, w, h, clGray);

  RayLib.DrawTextEx(Res.Font.Data, PUTF8Char(UTF8String(cTitle)),
    Vector2Of(x + cPad, y + cPad), Res.Font.Height, 0, clYellow);
  for i := Low(cKeys) to High(cKeys) do
  begin
    //The key name is yellow so it stands out from its white description.
    RayLib.DrawTextEx(Res.Font.Data, PUTF8Char(UTF8String(cKeys[i].Key)),
      Vector2Of(x + cPad, y + cPad + (i + 1) * cLine), Res.Font.Height, 0, clYellow);
    RayLib.DrawTextEx(Res.Font.Data, PUTF8Char(UTF8String(cKeys[i].Desc)),
      Vector2Of(x + cPad + cKeyCol * Res.Font.Width, y + cPad + (i + 1) * cLine),
      Res.Font.Height, 0, clWhite);
  end;
end;

procedure TTyroEngine.DrawApiHelpPanel;
const
  cPad = 10;
  cLine = 17;
  cTitle = 'API cheat sheet (F9 to close) - full docs: docs/README.md';
  cRows: array[0..13] of string = (
    'window.show(w, h)          set the window size',
    'world.backcolor = "navy"   background colour',
    'update(dt) / draw()        your frame callbacks (globals!)',
    'keyboard.down("left")      held key; .pressed() = once',
    'input.start_pressed()      space/enter or pad start',
    'canvas.color = colors.red  then circle/rect/line/text',
    'screen.text(x, y, s)       draw on the top HUD layer',
    'sprites.blob("b", 48)      a sprite with no image file',
    's.x, s.y, s.tint, s.scale  sprite properties',
    'scene.add/go               menu, play and over states',
    'game.paused / restart()    freeze the scene / rerun',
    'tween(o,"x",v,ms,"out")    glide a property',
    'save("k", v) / load("k")   keep progress between runs',
    'F2 edit | F5 run | F8 console | help api in console'
  );
var
  i, W, H: Integer;
begin
  if not FShowApiHelp then
    Exit;
  W := RayLib.GetScreenWidth;
  H := RayLib.GetScreenHeight;
  RayLib.DrawRectangle(0, 0, W, H, clBlack.ReplaceAlpha(220));
  RayLib.DrawTextEx(Res.Font.Data, PUTF8Char(UTF8String(cTitle)),
    Vector2Of(cPad, cPad), Res.Font.Height, 0, clYellow);
  for i := 0 to High(cRows) do
    RayLib.DrawTextEx(Res.Font.Data, PUTF8Char(UTF8String(cRows[i])),
      Vector2Of(cPad, cPad + (i + 1) * cLine), Res.Font.Height, 0, clWhite);
end;

procedure TTyroEngine.DrawErrorBanner;
const
  cPad = 10;
var
  Msg: UTF8String;
  MaxChars, W, H: Integer;
begin
  if FLastErrorMsg = '' then
    Exit;
  W := RayLib.GetScreenWidth;
  H := Res.Font.Height + cPad * 2;
  //Bottom of the window: the Output panel's first lines live at the top, so
  //the banner must not cover the very message it is summarising.
  RayLib.DrawRectangle(0, RayLib.GetScreenHeight - H, W, H, clRed.ReplaceAlpha(220));
  MaxChars := (W - cPad * 2) div Res.Font.Width;
  Msg := UTF8String(Copy(FLastErrorMsg, 1, MaxChars));
  RayLib.DrawTextEx(Res.Font.Data, PUTF8Char(Msg),
    Vector2Of(cPad, RayLib.GetScreenHeight - H + cPad), Res.Font.Height, 0, clWhite);
end;

procedure TTyroEngine.DrawDebuggerPausedOverlay;
const
  cTitle = 'DEBUGGER PAUSED';
  cHint = 'Resume or detach to continue.';
  cPad = 8;
  cMargin = 12;
var
  W, H, TitleH, BoxW, BoxH, X, Y: Integer;
begin
  W := RayLib.GetScreenWidth;
  H := RayLib.GetScreenHeight;
  TitleH := Round(Res.Font.Height * 1.5);
  BoxW := Max(RayLib.MeasureText(cTitle, TitleH),
    RayLib.MeasureText(cHint, Res.Font.Height)) + cPad * 2;
  BoxH := TitleH + Res.Font.Height + cPad * 2;
  //Keep the badge inside the window even on a very narrow one.
  if BoxW > W - cMargin * 2 then
    BoxW := W - cMargin * 2;
  X := W - BoxW - cMargin;
  if X < cMargin then
    X := cMargin;
  Y := H - BoxH - cMargin;
  { Small corner badge instead of a full-screen wash: the frozen scene behind
    it (board canvas, window controls) stays visible. }
  RayLib.DrawRectangle(X, Y, BoxW, BoxH, clRed.ReplaceAlpha(160));
  RayLib.DrawTextEx(Res.Font.Data, PUTF8Char(UTF8String(cTitle)),
    Vector2Of(X + cPad, Y + cPad), TitleH, 0, clYellow);
  RayLib.DrawTextEx(Res.Font.Data, PUTF8Char(UTF8String(cHint)),
    Vector2Of(X + cPad, Y + cPad + TitleH), Res.Font.Height, 0, clWhite);
end;

procedure TTyroEngine.Start;
begin
  FScriptState := [];
  FGamePaused := False;
  FRestartRequested := False;
  FGameLevel := 1;
  //A rerun starts with empty scenes and undo stacks, like the old script-side
  //lists did; the objects themselves stay alive for the whole engine session.
  Scene.Clear;
  State.ClearAll;
  FWindowAutoShown := False;
  RunScriptThread;
end;

procedure TTyroEngine.ToggleGamePause;
begin
  FGamePaused := not FGamePaused;
end;

procedure TTyroEngine.RequestRestart;
begin
  //The queue is being drained on this thread; restarting inline would clear
  //it underneath ProcessQueue. Service the request between frames instead.
  FRestartRequested := True;
end;

{function TTyroEngine.CloneScript(AScript: TTyroScript): TTyroScript;
begin
  Result := nil;
  if AScript = nil then
    Exit;
  Result := TTyroScriptClass(AScript.ClassType).Create;
  Result.Path := AScript.Path;
  Result.FileName := AScript.FileName;
  Result.Source.Assign(AScript.Source);
end;}

procedure TTyroEngine.StopScriptThread;
begin
  //Releasing the worker also releases any engine-driven script it still holds
  //(its script clone, and with it the Lua state). Drop the mode flags first so
  //no frame can call into a script that is on its way out.
  FEngineDriven := False;
  FPendingDispose := False;
  if FScriptThread = nil then
    Exit;
  FScriptThread.Terminate;
  CancelWaiting;
  //A suspended thread must enter ThreadProc after Terminate; ThreadProc then
  //The worker can be blocked in TThread.Synchronize. Keep servicing callbacks
  //until it has actually exited; Script.Active changes too early for this.
  while not FScriptThread.Completed do
    CheckSynchronize(10);
  FScriptThread.WaitFor;
  FreeAndNil(FScriptThread);
  Exclude(FScriptState, ssStarted);
end;

//Runs on the main thread, queued by the worker (TTyroScriptThread.Execute) once
//its top-level chunk returned. The worker is done executing Lua, so from here on
//the main thread is the only one touching that lua_State. When the script exposed
//update()/draw() the engine keeps the completed worker alive and calls the
//callbacks each frame (FEngineDriven); otherwise the state is disposed.
procedure TTyroEngine.OnScriptFinished(AScript: TTyroScript);
begin
  //The engine is going away, or a rerun already replaced/stopped this worker:
  //the notification is stale (its Script may even have been freed) so drop it.
  if IsTerminated then
    Exit;
  if (FScriptThread = nil) or (FScriptThread.Script <> AScript) then
    Exit;
  //Latch before any early exit: a failed run leaves here through the error
  //branch below, and AutoLifecycle still has to see that it finished.
  Include(FScriptState, ssFinished);
  if AScript.LastError <> '' then
  begin
    //The chunk raised: surface the failure for the --exit CLI lifecycle, then
    //dispose the state.
    Include(FScriptState, ssFailed);
    ReportScriptError(AScript.LastError);
    FPendingDispose := True;
    Exit;
  end;
  //init() is the script's one-time setup hook, run on the main thread after the
  //top-level chunk and before the first update()/draw(). The world is switched
  //off around it so a half-built scene is never presented; the script turns it
  //back on (world.enable = true) when its loading screen or level is ready.
  //A script that already called exit() at top level is stopping, not booting.
  if AScript.HasInit and (not AScript.Stopped) then
  begin
    if World <> nil then
      World.Enabled := False;
    AScript.RunInit;
    if AScript.LastError <> '' then
    begin
      Include(FScriptState, ssFailed);
      ReportScriptError(AScript.LastError);
      FPendingDispose := True;
      Exit;
    end;
    //init() itself may have called exit(): do not hand a stopped run to the
    //callback loop just because its update()/draw() globals exist.
    if AScript.Stopped then
    begin
      FPendingDispose := True;
      Exit;
    end;
  end;
  if AScript.HasEngineCallbacks then
  begin
    //Active is already False (the top-level chunk returned); Handoff keeps the
    //script's queued drawing commands admitted while the engine drives it.
    AScript.Handoff := True;
    FEngineDriven := True;
  end
  else
    FPendingDispose := True;
end;

procedure TTyroEngine.LoadConfig;
var
  aColor: string;
  aRunFile: string;
begin
  with Res do
  begin
    FPS := Config.ReadInteger('fps', cFramePerSeconds);
    aRunFile := ExpandToPath(Config.ReadString('run', ScriptFile), Res.WorkPath);
    if (aRunFile <> '') and (SysUtils.FileExists(aRunFile)) then
      ScriptFile := aRunFile;
    //A -debug switch on the command line wins over a debug= line in the
    //config file: TyroApp already set IsDebug from the switch, so only let the
    //config turn it on, never off.
    if IsDebug then
      Config.ReadBool('debug', True)
    else
      IsDebug := Config.ReadBool('debug', IsDebug);
    //The --safe switch sets FSafeMode before Run; a safe=true line in the
    //config turns it on too (only on, never off), same rule as debug.
    if Config.ReadBool('safe', False) then
      FSafeMode := True;
    //A packaged game can carry its own window title in fuse.conf.
    World.Title := Config.ReadString('title', World.Title);
    aColor := Config.ReadString('backcolor', '');
    if aColor <> '' then
      World.BackColor := StrToColor(aColor);

    //Only 'show.fps' has an option behind it; a second block that read
    //'show.window' here also toggled moShowFPS, so show.window=false silently
    //hid the counter that show.fps=true had just enabled.
    if Config.Sections.ReadBool('show', 'fps', True) then
      Options := Options + [moShowFPS]
    else
      Options := Options - [moShowFPS];
  end;
end;

procedure TTyroEngine.Shutdown;
begin
  Stop;
end;

constructor TTyroEngine.Create;
begin
  inherited;
  RayLibrary.Load;
  OnAssetMissing := @EngineAssetMissing;
  Res := TTyroResources.Create;
  FControlCapture := nil;
  FOptions := [];
  FAutoSaveTimer := 0;
  FAutoSaveLast := '';
  FSafeMode := False;
  FSafeAllow := TStringList.Create;
  FCanvasLock := TmnCriticalSection.Create;
  World := TTyroWorld.Create(ScreenWidth, ScreenHeight);
  World.Name := 'World';
  //Auto-reset, set after every ProcessQueue pass: a producer throttled by
  //FQueueLimit waits on it. Unlimited by default (Lua queuelimit turns it on).

  //SetTraceLog(LOG_DEBUG or LOG_INFO or LOG_WARNING);
  SetTraceLogLevel([LOG_ERROR, LOG_FATAL]);
  FQueue := TQueueObjects.Create(True);
  {$IFDEF DARWIN}
  SetExceptionMask([exDenormalized,exInvalidOp,exOverflow,exPrecision,exUnderflow,exZeroDivide]);
  {$IFEND}
  Window := TTyroWindow.Create(nil);
  Window.Name := 'Main';
  Window.Border := brdNone;
  Window.Padding := 0;
  //Configured margin only; absent key must not clobber the default with 0.
  Window.Margin := Res.Config.Sections['window'].ReadInteger('margin', cMainMargin);
  Window.BoundsRect := Rect(0, 0, World.Width, World.Height);
  Window.Show;

  {with TTyroLabel.Create(Main) do
  begin
    Important := True;
    Name := 'Label';
    Caption := 'Label';
    Border:= brdThick;
    BackColor := clBlue;
    BoundsRect := Rect(0, cDefaultWindowHeight-50, 50, cDefaultWindowHeight);
    Show;
  end;}

  Output := TTyroOutput.Create(Window);
  Output.Important := True;
  Output.Name := 'Output';
  Output.BoundsRect := Rect(0, 0, World.Width, World.Height);
  Output.Margin:= 5;
  Output.Padding:= 5;
  Output.Align := alClient;
  Output.Show;

  Console := TTyroTerminal.Create(Window);
  Console.BoundsRect := Rect(0, 0, World.Width, World.Height div 2);
  Console.Important := True;
  Console.Border:= brdThick;
  Console.Visible := False;
  Console.OnInput := ConsoleInput;
  Console.Margin:= 5;
  Console.Padding:= 5;
  Console.Align := alBottom;
  Console.Name := 'Console';

  Editor := TyroEditor.Create(Window);
  Editor.Name := 'Editor';
  Editor.Important := True;
  Editor.BoundsRect := Rect(0, 0, 200, 200);
  Editor.Visible := False;
  Editor.OnClose := EditorClosed;
  Editor.Border:= brdThick;
  Editor.Margin:= 5;
  Editor.Padding := 5;
  Editor.Align := alClient;
  Editor.OnSave := EditorSave;

  //Sprite editor shares the whole client area with the script editor; only one
  //of them is visible at a time. It is opened from the console or with F3.
  SpriteEditor := TSpriteEditor.Create(Window);
  SpriteEditor.Name := 'SpriteEditor';
  SpriteEditor.Important := True;
  SpriteEditor.BoundsRect := Rect(0, 0, World.Width, World.Height);
  SpriteEditor.Visible := False;
  SpriteEditor.Border := brdThick;
  SpriteEditor.Margin := 5;
  SpriteEditor.Padding := 5;
  SpriteEditor.Align := alClient;

  //F4 script picker; BoundsRect is recentered every time it is shown so it
  //follows window resizes. Hidden until the user presses F4.
  FFileList := TTyroFileList.Create(Window);
  FFileList.Name := 'FileList';
  FFileList.Important := True;
  FFileList.PlaceHolder := 'No Files';
  FFileList.BoundsRect := Rect(0, 0, 360, 280);
  FFileList.Visible := False;
  FFileList.OnPick := FileListPicked;
  FFileList.OnDismiss := FileListDismissed;

  Input := TTyroInput.Create;
  State := TTyroState.Create;
  Scene := TTyroScenes.Create;
  Scores := TTyroScores.Create;
  Sprites := TSprites.Create;
  Tiles := TTiles.Create;
  Models := TModels3D.Create;
  Particles := TParticles.Create;
  Physics := TPhysics.Create(Sprites);
  //The space reads the tile store too: a map that asks for collide = true
  //gets its solid cells as static walls in the physics Step.
  Physics.Tiles := Tiles;
  Parallaxes := TParallaxes.Create;
  Commands := TConsoleCommands.Create();
  RegisterCommands;
end;

destructor TTyroEngine.Destroy;
begin
  Stop;
  FreeAndNil(FScriptREPL);

  //Detach callbacks and release audio objects while their backing device and
  //the raylib update list are still alive.
  if RadioPlayer <> nil then
    RadioPlayer.Stop;
  if Spectrum <> nil then
    Spectrum.Shutdown;
  ShutdownMelodies;
  ShutdownWaveforms;
  if RayLibSound <> nil then
    RayLibSound.Shutdown;

  //Every object below owns raylib GPU Res. Destroy all of them while
  //the window/OpenGL context is still alive.
  FreeAndNil(Physics);
  FreeAndNil(Input);
  FreeAndNil(Scene);
  FreeAndNil(State);
  FreeAndNil(Scores);
  FreeAndNil(Sprites);
  FreeAndNil(Tiles);
  //Models own GPU meshes: unload them while the GL context is alive.
  FreeAndNil(Models);
  FreeAndNil(Particles);
  //Parallaxes own layer textures: unload them while the GL context is alive.
  FreeAndNil(Parallaxes);
  //Paint sheets own render textures too: same rule.
  ClearScriptImages;
  FreeAndNil(Images);
  //x.image() caches textures on the GPU: release them while the context lives.
  if ImageStore <> nil then
    ImageStore.Clear;
  FreeAndNil(Board);
  FreeAndNil(Res);
  FreeAndNil(FQueue);
  FreeAndNil(Commands);
  FreeAndNil(Window);
  FreeAndNil(Screen);
  inherited;
  if RayLib.IsWindowReady then
    RayLib.CloseWindow;
  FreeAndNil(FCanvasLock);
  FreeAndNil(FSafeAllow);
  FreeAndNil(World);
end;

procedure TTyroEngine.LoadGamepadMappings;

  procedure LoadMappingsFile(const AFileName: string);
  var
    aList: TStringList;
  begin
    if not SysUtils.FileExists(AFileName) then
      Exit;
    aList := TStringList.Create;
    try
      aList.LoadFromFile(AFileName);
      if Trim(aList.Text) = '' then
        Exit;
      if TyroInput.SetGamepadMappings(aList.Text) <> 0 then
        Log.WriteLn('Gamepad: loaded mappings from ' + ExtractFileName(AFileName));
    finally
      aList.Free;
    end;
  end;

begin
  //Generic controllers have no entry in the library's built-in database, so
  //every button and axis reads as released. Optional files next to the
  //executable (SDL/GLFW format, one mapping per line; SDL 2.0.5+ GUIDs are
  //converted to the form GLFW matches) fix that without touching any script.
  if not Assigned(RayLib.SetGamepadMappings) then
    Exit;
  //Order matters: the SDL database first, the user's own file after it, so a
  //line in gamepadmappings.txt overrides the database entry for the same GUID.
  LoadMappingsFile(Res.AppPath + 'gamecontrollerdb.txt');
  LoadMappingsFile(Res.AppPath + 'gamepadmappings.txt');
end;

// Reads the icon resources of the executable and returns the biggest PNG image
// found in them. ImageMagick stores the large sizes of tyro.ico as PNG and the
// small ones as DIB: PNG needs no decoder of ours (raylib has one) and a window
// icon only cares about the large sizes anyway. The images of an icon are
// resources of type 3 (RT_ICON) named by ordinal 1..N, no matter whether
// Lazarus or windres wrote the .res.
{$ifdef MSWINDOWS}
function LoadEmbeddedIconImage: TImage;
var
  i: Integer;
  hRes: Windows.HRSRC;
  hData: HGLOBAL;
  p: PByte;
  Size: Cardinal;
  W, H, Area: Integer;
  BestData: Pointer;
  BestSize, BestArea: Integer;
  PngType: UTF8String;
begin
  Result := Default(TImage);
  PngType := '.png';
  BestData := nil;
  BestSize := 0;
  BestArea := -1;
  for i := 1 to 32 do
  begin
    hRes := FindResource(HInstance, MakeIntResource(i), MakeIntResource(3));
    if hRes = 0 then
      Continue;
    hData := LoadResource(HInstance, hRes);
    if hData = 0 then
      Continue;
    p := LockResource(hData);
    Size := SizeofResource(HInstance, hRes);
    if (p = nil) or (Size < 24) then
      Continue;
    //PNG signature
    if (p^ = $89) and ((p + 1)^ = $50) and ((p + 2)^ = $4E) and ((p + 3)^ = $47) and
      ((p + 4)^ = $0D) and ((p + 5)^ = $0A) and ((p + 6)^ = $1A) and ((p + 7)^ = $0A) then
    begin
      //IHDR width/height, stored big endian
      W := (Integer((p + 16)^) shl 24) or (Integer((p + 17)^) shl 16) or
        (Integer((p + 18)^) shl 8) or Integer((p + 19)^);
      H := (Integer((p + 20)^) shl 24) or (Integer((p + 21)^) shl 16) or
        (Integer((p + 22)^) shl 8) or Integer((p + 23)^);
      Area := W * H;
      if Area > BestArea then
      begin
        BestArea := Area;
        BestData := p;
        BestSize := Size;
      end;
    end;
  end;
  if BestData <> nil then
    Result := RayLib.LoadImageFromMemory(PUTF8Char(PUTF8String(PngType)), BestData, BestSize);
end;
{$endif}

function LoadApplicationIconImage: TImage;
begin
  Result := Default(TImage);
  {$ifdef MSWINDOWS}
  Result := LoadEmbeddedIconImage;
  if Result.Data <> nil then
    Exit;
  {$endif}
  //Fallback: the png that was the only icon source before the icon got embedded
  //in the executable, a non Windows build gets its icon this way (Res is the
  //engine's global, nil until the engine is created)
  if (Res <> nil) and SysUtils.FileExists(Res.AppPath + 'tyro.png') then
    Result := RayLib.LoadImage(PUTF8Char(PUTF8String(Res.AppPath + 'tyro.png')));
end;

procedure TTyroEngine.PrepareWindow(AWidth, AHeight: Integer);
var
  Icon: RayLib.TImage;
begin
  if AWidth = 0 then
    raise exception.Create('Screen width can not be 0');
  if AHeight = 0 then
    raise exception.Create('Screen height can not be 0');

  //Do not use FLAG_VSYNC_HINT it block the other threads, or use YieldProcess, TODO
  RayLib.SetConfigFlags([FLAG_WINDOW_HIDDEN, FLAG_WINDOW_RESIZABLE]);
  RayLib.InitWindow(AWidth, AHeight, PUTF8Char(UTF8String(World.Title)));
  //Board is a render-texture: script draw commands run inside Board.BeginDraw
  //during ProcessQueue and are composited by Board.PostDraw inside the camera.
  Board := TTyroTextureCanvas.Create(AWidth, AHeight);
  Board.Name := 'Board';
  //The list behind images.new(): paint sheets are born here, on the Engine
  //thread, and are freed by ClearScriptImages (rerun) or Unload.
  Images := TList.Create;
  //Board.BackColor := Res.Theme.Window.BackColor;
  //Screen is top most texture used for HUD or Status
  Screen := TTyroTextureCanvas.Create(AWidth, AHeight);
  Screen.Name := 'Screen';

  LoadGamepadMappings;
  //The window, taskbar and alt-tab icon is the application's own icon, the one
  //Explorer shows for the executable, no icon file has to ship with it.
  Icon := LoadApplicationIconImage;
  if Icon.Data <> nil then
  begin
    RayLib.SetWindowIcon(Icon);
    RayLib.UnloadImage(Icon);
  end;
  World.Width := AWidth;
  World.Height := AHeight;
  Window.BoundsRect := Rect(0, 0, AWidth, AHeight);
  //The script draws through Engine.Window.Canvas during ProcessQueue, which runs
  //before the first Paint: make sure the canvas exists (and is sized) now.
  FPrepared := True;
end;

procedure TTyroEngine.Load;
begin
end;

procedure TTyroEngine.Unload;
begin
end;

procedure TTyroEngine.Draw;
begin
end;

function TTyroEngine.TimeScale: Single;
begin
  Result := 1;
  if World <> nil then
    Result := World.Timescale;
end;

procedure TTyroEngine.Update;
var
  Scripted: array[0..1023] of TCollisionEvent;
  Enough: Integer;
  I: Integer;
  ev: TCollisionEvent;
  AState: string;
  DT: Single;
begin
  {$IFDEF MMLDEBUG}
  Inc(FDebugFrameCount);
  if FDebugFrameCount mod 120 = 0 then
    WriteLn(Format('FPSLOG tick=%d frames=%d fps=%d ft=%.3fms',
      [TThread.GetTickCount64, FDebugFrameCount, RayLib.GetFPS, RayLib.GetFrameTime * 1000]));
  {$ENDIF}
  //Mirror the editor buffer before the pause gate below: a paused scene must
  //still protect unsaved work.
  AutosaveTick;
  try
    //Audio is never frozen: a pause() must not stall music/radio/waveform
    //playback, which is advanced here and by RayUpdates.Update.
    UpdateMelodies;
    UpdateWaveforms;
    //Lua pause(): freeze the scene. Physics, sprite animation, per-sprite
    //on_update/on_collide and control work are all skipped while a pause is
    //active, so the last drawn frame stays as it is. Only the scene stops
    //changing; the window keeps presenting frames and audio keeps streaming.
    if ScriptPaused or DebuggerStopped then
      Exit;
    //One shared slow-motion factor for the whole scene step: the script's
    //update() got the same stretched frame time in the run loop above, so
    //everything below stays in step with it.
    DT := RayLib.GetFrameTime() * TimeScale;
    if Physics <> nil then
      Physics.Step(DT);
    // Advance every playing sprite animation (frame textures swap here)
    if Sprites <> nil then
      Sprites.UpdateAnims(DT);
    // Live particle sparks ride the same step, so a paused scene freezes them
    // with the rest of the world (the early Exit above skips this).
    if Particles <> nil then
      Particles.Step(DT);
    //Skeletal model animations step in the same beat for the same reason: a
    //paused scene holds a walking character mid-stride with everything else.
    if Models <> nil then
      Models.Step(DT);
  except
    on E: Exception do
    begin
      if IsConsole then
        WriteLn('EX-STEP: ' + E.ClassName + ': ' + E.Message + ' @' + IntToHex(NativeUInt(ExceptAddr), 16));
      raise;
    end;
  end;
  // Fire per-sprite on_collide handlers (main thread) for events touching scripted sprites
  try
    if Physics <> nil then
    begin
      Physics.SplitScriptedEvents;
      Physics.PollScripted(Scripted, Enough);
      for I := 0 to Enough - 1 do
      begin
        ev := Scripted[I];
        if ev.State = csBegin then
          AState := 'enter'
        else
          AState := 'leave';
        if Sprites.HasScript(ev.HandleA) then
          Sprites.GetScript(ev.HandleA).OnCollide(ev.HandleB, AState);
        if Sprites.HasScript(ev.HandleB) then
          Sprites.GetScript(ev.HandleB).OnCollide(ev.HandleA, AState);
      end;
    end;
    if Sprites <> nil then
      Sprites.UpdateScripts;
  except
    on E: Exception do
    begin
      if IsConsole then
        WriteLn('EX-SCRIPT: ' + E.ClassName + ': ' + E.Message);
      raise;
    end;
  end;
  inherited;

  // Per-frame work of every control (key auto-repeat, caret blink, mouse)
  try
    Window.UpdateControls;
  except
    on E: Exception do
    begin
      if IsConsole then
        WriteLn('EX-CONTROL: ' + E.ClassName + ': ' + E.Message);
      raise;
    end;
  end;
end;


procedure TTyroEngine.ProcessInput;
var
  Shift: TShiftState;
  Key: TKeyboardKey;
  ch: Integer;
  aChar: TUTF8Char;
  aFocused: TTyroControl;
  mp: TVector2;
  mx, my, x, y: Integer;
  i: Integer;
  aControl: TTyroControl;
begin
  // Build shift state from RayLib key queries
  Shift := [];
  if RayLib.IsKeyDown(KEY_LEFT_SHIFT) or RayLib.IsKeyDown(KEY_RIGHT_SHIFT) then
    Shift := Shift + [ssShift];
  if RayLib.IsKeyDown(KEY_LEFT_CONTROL) or RayLib.IsKeyDown(KEY_RIGHT_CONTROL) then
    Shift := Shift + [ssCtrl];
  if RayLib.IsKeyDown(KEY_LEFT_ALT) or RayLib.IsKeyDown(KEY_RIGHT_ALT) then
    Shift := Shift + [ssAlt];
  if RayLib.IsMouseButtonDown(MOUSE_BUTTON_LEFT) then
    Shift := Shift + [ssLeft];
  if RayLib.IsMouseButtonDown(MOUSE_BUTTON_RIGHT) then
    Shift := Shift + [ssRight];

  //* Mouse routing: move is sent to the control under the cursor every frame;
  //* once a left press lands inside a control the pointer is captured to it
  //* (keeps tracking the cursor while dragging a sizable border) until release.
  RayLib.SetMouseCursor(MOUSE_CURSOR_DEFAULT);
  mp := RayLib.GetMousePosition;

  mx := Round(mp.X);
  my := Round(mp.Y);

  if FControlCapture <> nil then
  begin
    //The captured control can be hidden (F8 console, F2 editor) or destroyed
    //while the button is still down; a stale pointer must never be dereferenced.
    if (FControlCapture.Parent = nil) or (not FControlCapture.Visible) then
    begin
      //Drop the capture and fall through to normal mouse hit-testing below.
      FControlCapture := nil;
    end
    else
    begin
      x := mx - FControlCapture.WindowRect.Left;
      y := my - FControlCapture.WindowRect.Top;
      FControlCapture.MouseMove(Shift, x, y);
      if not (ssLeft in Shift) then
      begin
        x := mx - FControlCapture.WindowRect.Left;
        y := my - FControlCapture.WindowRect.Top;
        FControlCapture.MouseUp(mbLeft, Shift, x, y);
        FControlCapture := nil;
      end;
    end;
  end
  else
  begin
    for i := Window.Controls.Count - 1 downto 0 do
    begin
      if Window.Controls[i] is TTyroControl then
      begin
        aControl := TTyroControl(Window.Controls[i]).MouseTargetAt(mx, my);
        if aControl <> nil then
        begin
          x := mx - aControl.WindowRect.Left;
          y := my - aControl.WindowRect.Top;
          aControl.MouseMove(Shift, x, y);
          if RayLib.IsMouseButtonPressed(MOUSE_BUTTON_LEFT) then
          begin
            aControl.MouseDown(mbLeft, Shift, x, y);
            FControlCapture := aControl;
          end;
          Break;
        end;
      end;
    end;
  end;

  //* Global UI shortcuts work whether or not a control is focused.
  // F1 toggles the keyboard shortcuts help panel.
  if RayLib.IsKeyPressed(KEY_F1) then
    FShowHelp := not FShowHelp;
  // F9 toggles the API cheat sheet (shortcuts stay on F1).
  if RayLib.IsKeyPressed(KEY_F9) then
    FShowApiHelp := not FShowApiHelp;
  // F5 reruns the loaded script on a new script thread. Like the console's
  // "run", the restart hides the console and the editor - the fresh run owns
  // the whole window - and hiding the editor also copies its edited buffer
  // into the source, so F5 never executes a stale template.
  if RayLib.IsKeyPressed(KEY_F5) then
  begin
    HideConsole;
    HideEditor;
    RunScriptThread;
  end;
  // F2 toggles the script editor
  if RayLib.IsKeyPressed(KEY_F2) then
    ToggleEditor;
  // F3 toggles the sprite editor
  if RayLib.IsKeyPressed(KEY_F3) then
    ToggleSpriteEditor;
  // F7 toggles the output control
  if RayLib.IsKeyPressed(KEY_F7) then
    ToggleOutput;
  // F8 toggles the console
  if RayLib.IsKeyPressed(KEY_F8) then
    ToggleConsole;
  // F4 toggles the script picker (*.tyro / *.lua): pick a file, then type "run"
  // to execute it in the script thread.
  if RayLib.IsKeyPressed(KEY_F4) then
    ToggleFileList;
  // Ctrl+F10 toggles the queue/frame statistics panel in the top-left corner.
  if (ssCtrl in Shift) and RayLib.IsKeyPressed(KEY_F10) then
    FShowQueueStats := not FShowQueueStats;

  if Window.FocusedControl = nil then
    Exit;

  // Process key codes (function keys, arrows, etc.)
  Key := RayLib.GetKeyPressed;
  while Key <> KEY_NULL do
  begin
    case Key of
      KEY_LEFT_SHIFT, KEY_RIGHT_SHIFT, KEY_LEFT_CONTROL, KEY_RIGHT_CONTROL,
      KEY_LEFT_ALT, KEY_RIGHT_ALT:
        begin
          // Shift keys themselves - skip to avoid sending as regular key
        end;
    else
      if Assigned(Window.FocusedControl) then
        Window.FocusedControl.KeyDown(Key, Shift);
    end;
    Key := RayLib.GetKeyPressed;
  end;

  // Process character input (printable text, respecting modifiers for shortcuts)
  ch := RayLib.GetCharPressed;
  while ch > 0 do
  begin
    if ch >= 32 then
    begin
      // If Ctrl is held, treat as key shortcut (e.g. Ctrl+V) not text
      if not (ssCtrl in Shift) then
      begin
        aFocused := Window.FocusedControl;
        if Assigned(aFocused) then
        begin
          aChar := CodePointToUTF8(ch);
          aFocused.KeyPress(aChar);
        end;
      end;
    end;
    ch := RayLib.GetCharPressed;
  end;
end;

procedure TTyroEngine.ShowWindow(AWidth, AHeight: Integer);
begin
  if AWidth = 0 then
    raise exception.Create('Screen width can not be 0');
  if AHeight = 0 then
    raise exception.Create('Screen height can not be 0');

  if Sizable then
    SetConfigFlags([FLAG_WINDOW_RESIZABLE]);

  ResizeWindow(AWidth, AHeight);

  ClearWindowState([FLAG_WINDOW_HIDDEN]);
  ShowCursor();
end;

procedure TTyroEngine.ResizeWindow(AWidth, AHeight: Integer);
begin
  if (AWidth <= 0) or (AHeight <= 0) then
    Exit;

  RayLib.SetWindowSize(AWidth, AHeight);

  World.Width := AWidth;
  World.Height := AHeight;

  Window.BoundsRect := Rect(0, 0, AWidth , AHeight);
    //Keep the script canvas in step with the window so a resize does not leave
    //script draw commands hitting a canvas sized for the old window.
  Board.Resize(AWidth, AHeight, True);
  Screen.Resize(AWidth, AHeight, True);
end;

procedure TTyroEngine.Stop;
begin
  Running := False;
  //Signal the event of any queue object the script thread is blocked waiting
  //on (e.g. console read()), so the blocked Wait returns and the thread can
  //finish instead of hanging the WaitFor below.
  CancelWaiting;
  StopScriptThread;
  // StopScriptThread can race with a final asynchronous enqueue. Drain only
  // after it has fully exited so no stale command survives into the next run.
  Lock.Enter;
  try
    FQueue.CancelAll;
    FQueue.Clear;
  finally
    Lock.Leave;
  end;
  //A run stopped between enter() and leave() must not leave the hold behind:
  //the next run would find its drawing frozen.
  TInterlocked.Exchange(FQueueHold, 0);
  TInterlocked.Exchange(FQueueFlush, 0);
end;

procedure TTyroEngine.Terminate;
begin
  Stop;
  HideWindow;
  IsTerminated := True;
end;

//Service the command line lifecycle (--exit / --screenshot) once per frame.
//Returns True when this call terminated the session, so the main loop can stop.
//A screenshot armed on the same frame defers the exit by one frame, so the
//capture still gets presented before the window goes away.
function TTyroEngine.AutoLifecycle: Boolean;
var
  Elapsed: Double;
  Queued: Boolean;
begin
  Result := False;
  Queued := False;
  Elapsed := GetTime() - FRunStart;

  if (FScreenshotAfterSeconds > 0) and (not FScreenshotDone) and (Elapsed >= FScreenshotAfterSeconds) then
  begin
    FScreenshotDone := True;
    if FScreenshotFile = '' then
    begin
      FScreenshotFile := 'screenshot.png';
      if Res.WorkPath <> '' then
        //raylib's TakeScreenshot cannot open an absolute path on Windows, so
        //keep the file relative to the current directory (the working path).
        FScreenshotFile := ExtractRelativePath(IncludeTrailingPathDelimiter(GetCurrentDir), IncludeTrailingPathDelimiter(CorrectPath(Res.WorkPath))) + FScreenshotFile;
    end;
    QueueScreenshot(FScreenshotFile);
    Queued := True;
  end;
  if Queued then
    Exit;

  if (FExitAfterSeconds > 0) and (Elapsed >= FExitAfterSeconds) then
  begin
    Terminate;
    Exit(True);
  end;

  //Bare --exit: OnScriptFinished adds ssFinished on the main thread after
  //CheckSynchronize has published the error (if any). Checking the worker's
  //flags here used to race with the error path disposing that worker one line
  //later, so a failing script never terminated the session.
  if FExitAfterScript and (ssFinished in FScriptState) then
  begin
    Terminate;
    Exit(True);
  end;
end;

function TTyroEngine.GetScriptFailed: Boolean;
begin
  Result := ssFailed in FScriptState;
end;

procedure TTyroEngine.ShowConsole(AX, AY, AWidth, AHeight: Integer);
begin
  Console.BoundsRect := Rect(AX, AY, AX + AWidth, AY + AHeight);
  ShowConsole;
end;

procedure TTyroEngine.ShowConsole;
begin
  Console.CharWidth := Res.Font.Width;
  Console.CharHeight := Res.Font.Height;
  Console.Show;
  Console.BringToFront;
  //Route typed input to the console now that it is visible.
  Console.Focused := True;
  StartConsoleRead;
end;

procedure TTyroEngine.HideConsole;
begin
  Console.StopRead;
  Console.Hide;
  //Release keyboard focus so input doesn't feed an invisible console.
  Console.Focused := False;
end;

procedure TTyroEngine.ToggleConsole;
begin
  if Console.Visible then
    HideConsole
  else
    ShowConsole;
end;

procedure TTyroEngine.RefreshFileList;
begin
  //List the scripts of the current directory first (same source as the console
  //"list" and "load" commands); fall back to the workspace so F4 still finds
  //demos when the engine was launched without a script from an empty folder.
  FFileList.Refresh(Res.WorkPath, ['*.tyro', '*.lua']);
end;

procedure TTyroEngine.ShowFileList;
var
  LW, LH, W, H: Integer;
begin
  RefreshFileList;
  //Center the picker over the main window, keeping a small margin around it.
  LW := 420;
  LH := 300;
  W := World.Width;
  H := World.Height;
  if LW > W - 40 then
    LW := W - 40;
  if LH > H - 40 then
    LH := H - 40;
  FFileList.BoundsRect := Rect((W - LW) div 2, (H - LH) div 2,
                              (W + LW) div 2, (H + LH) div 2);
  FFileList.Show;
  FFileList.Important := True;
  FFileList.BringToFront;
  FFileList.SetFocus;
end;

procedure TTyroEngine.HideFileList;
begin
  FFileList.Hide;
  //Return keyboard focus (and a read prompt) to the console when it is shown.
  if Console.Visible then
  begin
    Console.Focused := True;
    StartConsoleRead;
  end;
end;

procedure TTyroEngine.ToggleFileList;
begin
  if FFileList.Visible then
    HideFileList
  else
    ShowFileList;
end;

procedure TTyroEngine.FileListPicked(Sender: TObject; const AFileName: string);
begin
  if (AFileName = '') or not SysUtils.FileExists(AFileName) then
  begin
    Log.WriteLn('Script not found: ' + AFileName);
    Exit;
  end;
  if ScriptTypes.FindByExtension(ExtractFileExt(AFileName)) = nil then
  begin
    Log.WriteLn('Unknown script type for: ' + ExtractFileName(AFileName));
    Exit;
  end;
  //Replace the current template with the picked file: LoadScriptThread stops the
  //worker and swaps FScriptMain, leaving it stopped so the user types "run" to
  //start it (or F2 to edit it first, which reruns it).
  ScriptFile := AFileName;
  try
    LoadScriptThread;
  except
    on E: Exception do
    begin
      Log.WriteLn('Unable to load ' + ExtractFileName(AFileName) + ': ' + E.Message);
      Exit;
    end;
  end;
  HideFileList;
  Log.WriteLn('Loaded: ' + ExtractFileName(AFileName) + '. Type "run" to execute it.');
  if not Console.Visible then
    ShowConsole;
end;

procedure TTyroEngine.FileListDismissed(Sender: TObject);
begin
  HideFileList;
end;

procedure TTyroEngine.ToggleOutput;
begin
  Output.Visible := not Output.Visible;
  if Output.Visible then
    Output.BringToFront;
end;

procedure TTyroEngine.ShowEditor;
begin
  //The sprite editor and the script editor share the same client area, so only
  //one of them is visible at a time.
  if (SpriteEditor <> nil) and SpriteEditor.Visible then
    HideSpriteEditor;
  //Edit the template, not the running script: the worker executes a clone, so
  //the source stays safe to change. Stop the run so it is not executing while
  //the source is being edited.
  StopScriptRun;
  Editor.FileName := ScriptFile;
  Editor.LoadSource(ScriptSource);
  Editor.ErrorLine := FLastErrorLine;
  Editor.ErrorMessage := FLastErrorMsg;
  if FLastErrorLine > 0 then
    Editor.GotoLine(FLastErrorLine);
  Editor.BoundsRect := Rect(0, 0, World.Width, World.Height);
  Editor.Margin := 10;
  Editor.BackColor := clBlack;
  Editor.Show;
  Editor.Focused := True;
end;

procedure TTyroEngine.HideEditor;
begin
  if Editor.Visible then
  begin
    //Copy the buffer back first: it is the script source from here on, and it
    //is what the rerun below has to execute.
    SaveEditorSource;
    Editor.Hide;
    //Run the edited source, exactly like F5 does.
    //RunScriptThread;
  end;
end;

procedure TTyroEngine.ToggleEditor;
begin
  if Editor.Visible then
    HideEditor
  else
    ShowEditor;
end;

procedure TTyroEngine.ShowSpriteEditor(const AFileName: string);
var
  LFileName: string;
begin
  //Only one full-screen editor is visible at a time.
  if Editor.Visible then
    HideEditor;

  if Trim(AFileName) <> '' then
  begin
    LFileName := Res.GuessFileName(AFileName);
    if not SpriteEditor.LoadFile(LFileName) then
      LogWrite('Cannot open sprite: ' + AFileName);
  end
  else if not SpriteEditor.HasDocument then
    SpriteEditor.NewDocument(32, 32,
      IncludePathDelimiter(Res.WorkPath) + 'untitled.sprite');

  SpriteEditor.BoundsRect := Rect(0, 0, World.Width, World.Height);
  SpriteEditor.Margin := 10;
  SpriteEditor.Show;
  SpriteEditor.BringToFront;
  SpriteEditor.Focused := True;
end;

procedure TTyroEngine.HideSpriteEditor;
begin
  if SpriteEditor.Visible then
    SpriteEditor.Hide;
end;

procedure TTyroEngine.ToggleSpriteEditor;
begin
  if SpriteEditor.Visible then
    HideSpriteEditor
  else
    ShowSpriteEditor('');
end;

procedure TTyroEngine.LogWrite(Msg: string);
begin
  Console.Write(Msg);
  //Output.Writeln(Trim(Msg));
end;

procedure TTyroEngine.Notice(const S: string);
begin
  if S = '' then
    Exit;
  if Output <> nil then
    Output.Writeln(S);
  if Console <> nil then
    Console.Writeln(S);
end;

procedure EngineAssetMissing(const S: string);
begin
  if Engine <> nil then
    Engine.Notice(S);
end;

function ParseLuaErrorLine(const AError: string; out ALine: Integer; out ACleanMsg: string): Boolean;
var
  I, J, NumStart: Integer;
begin
  Result := False;
  ALine := 0;
  ACleanMsg := Trim(AError);
  for I := 1 to Length(AError) - 2 do
  begin
    if AError[I] = ':' then
    begin
      NumStart := I + 1;
      J := NumStart;
      while (J <= Length(AError)) and (AError[J] >= '0') and (AError[J] <= '9') do
        Inc(J);
      if (J > NumStart) and (J <= Length(AError)) and (AError[J] = ':') then
      begin
        ALine := StrToIntDef(Copy(AError, NumStart, J - NumStart), 0);
        if ALine > 0 then
        begin
          ACleanMsg := Trim(Copy(AError, J + 1, MaxInt));
          Result := True;
          Exit;
        end;
      end;
    end;
  end;
end;

procedure TTyroEngine.ReportScriptError(const AError: string);
var
  ALine: Integer;
  ACleanMsg: string;
begin
  if AError = '' then
    Exit;
  Include(FScriptState, ssFailed);
  if AError = FLastErrorRaw then
  begin
    //Same failure from the next frame: keep the banner honest instead of
    //de-duplicating the error into silence.
    Inc(FErrorRepeat);
    FLastErrorMsg := FErrorBaseMsg + Format(' (still failing x%d)', [FErrorRepeat]);
    if Editor <> nil then
      Editor.ErrorMessage := FLastErrorMsg;
    Exit;
  end;
  FLastErrorRaw := AError;
  if ParseLuaErrorLine(AError, ALine, ACleanMsg) then
  begin
    FLastErrorLine := ALine;
    FLastErrorMsg := StringReplace(ACleanMsg, #10, ' ', [rfReplaceAll]);
  end
  else
  begin
    FLastErrorLine := 0;
    FLastErrorMsg := StringReplace(Trim(AError), #10, ' ', [rfReplaceAll]);
  end;
  FErrorBaseMsg := FLastErrorMsg;
  FErrorRepeat := 1;
  if Editor <> nil then
  begin
    Editor.ErrorLine := FLastErrorLine;
    Editor.ErrorMessage := FLastErrorMsg;
  end;
  if Console <> nil then
  begin
    Console.Writeln('Error: ' + AError);
    if FLastErrorLine > 0 then
      Console.Writeln(Format('  -> Line %d: %s (Press F2 to edit)', [FLastErrorLine, FLastErrorMsg]));
  end;
  //The console is hidden until F8, so in a normal GUI run the message above
  //is invisible. Mirror the first failure into Output, which is visible by
  //default, with the two keys that actually help a kid recover.
  if Output <> nil then
  begin
    Output.Writeln('ERROR: ' + FLastErrorMsg);
    if FLastErrorLine > 0 then
      Output.Writeln(Format('  at line %d', [FLastErrorLine]));
    Output.Writeln('  Press F2 to edit, F5 to run again.');
  end;
end;

{* Lower-case host of a URL: scheme, userinfo, path, query, fragment and port
  stripped, so "HTTP://User:Pass@Api.Example.COM:8080/x" yields "api.example.com".
  Returns '' when there is no host. }
function URLHost(const AUrl: string): string;
var
  S: string;
  I: Integer;
begin
  Result := '';
  S := AUrl;
  I := Pos('://', S);
  if I > 0 then
    Delete(S, 1, I + 2);
  //cut the authority off at the first path/query/fragment delimiter
  I := 1;
  while I <= Length(S) do
  begin
    if S[I] in ['/', '?', '#'] then
    begin
      SetLength(S, I - 1);
      Break;
    end;
    Inc(I);
  end;
  //drop userinfo
  I := Pos('@', S);
  if I > 0 then
    Delete(S, 1, I);
  //drop the port
  I := Pos(':', S);
  if I > 0 then
    SetLength(S, I - 1);
  Result := LowerCase(S);
end;

function TTyroEngine.NetAllowed(const AUrl: string): Boolean;
var
  Host, Entry: string;
  I: Integer;
begin
  //Safe mode off: everything is allowed.
  if not FSafeMode then
    Exit(True);
  Host := URLHost(AUrl);
  if Host = '' then
    Exit(False);
  Result := False;
  for I := 0 to FSafeAllow.Count - 1 do
  begin
    Entry := LowerCase(Trim(FSafeAllow[I]));
    if Entry = '' then
      Continue;
    //* exact host, or a subdomain of an allow-listed entry
    if (Host = Entry) or
       (Length(Host) > Length(Entry)) and
       (Copy(Host, Length(Host) - Length(Entry), Length(Entry) + 1) = '.' + Entry) then
    begin
      Result := True;
      Exit;
    end;
  end;
end;

procedure TTyroEngine.AddSafeAllow(const AHost: string);
begin
  if Trim(AHost) <> '' then
    FSafeAllow.Add(Trim(AHost));
  //keep the radio player's copy in sync
  if RadioPlayer <> nil then
    RadioPlayer.AllowHosts.Assign(FSafeAllow);
end;

{* Load the safe-mode allow-list from the config ([safe] allow=a,b,c) and push
  the policy into the radio player. Called once per run, after LoadConfig. }
procedure TTyroEngine.ApplySafeMode;
var
  S, Part: string;
  P: Integer;
begin
  FSafeAllow.Clear;
  if FSafeMode then
  begin
    S := Res.Config.Sections['safe'].ReadString('allow', '');
    //* accept commas or semicolons as separators
    S := StringReplace(S, ';', ',', [rfReplaceAll]);
    while S <> '' do
    begin
      P := Pos(',', S);
      if P = 0 then
      begin
        Part := S;
        S := '';
      end
      else
      begin
        Part := Copy(S, 1, P - 1);
        Delete(S, 1, P);
      end;
      if Trim(Part) <> '' then
        FSafeAllow.Add(Trim(Part));
    end;
  end;
  if RadioPlayer <> nil then
  begin
    RadioPlayer.SafeMode := FSafeMode;
    RadioPlayer.AllowHosts.Assign(FSafeAllow);
  end;
end;

function TTyroEngine.HttpGet(const AUrl: string; out ABody: string; out AError: string): Boolean;
var
  Client: TmnHttpClient;
begin
  //Safe mode: the host must be on the allow-list before any socket opens.
  if not NetAllowed(AUrl) then
  begin
    AError := 'host not allowed in safe mode: ' + URLHost(AUrl);
    Exit;
  end;
  //One client per call: TmnHttpClient owns a socket, so sharing one instance
  //between the script thread and the main thread would need locking. A fresh
  //instance keeps this call thread-safe and lets the caller block freely.
  Result := False;
  ABody := '';
  AError := '';
  Client := TmnHttpClient.Create;
  try
    try
      //Ask for an uncompressed answer: the client advertises "gzip, deflate"
      //by default but only inflates gzip responses, so a server that picks
      //deflate (open-meteo does) would hand back bytes the JSON parser
      //rejects. ovNo drops the Accept-Encoding header entirely.
      Client.Request.Use.AcceptCompressing := ovNo;
      Client.ConnectTimeout := 10000;
      Client.ReadTimeout := 15000;
      Client.GetString(UTF8String(AUrl), ABody);
      Result := True;
    except
      on E: Exception do
      begin
        ABody := '';
        AError := E.Message;
      end;
    end;
  finally
    Client.Free;
  end;
end;

function TTyroEngine.HttpPost(const AUrl, AData, AContentType: string;
  out ABody: string; out AError: string): Boolean;
var
  Client: TmnHttpClient;
  Data, Resp: TBytes;
  m: TMemoryStream;
begin
  //Safe mode: the host must be on the allow-list before any socket opens.
  if not NetAllowed(AUrl) then
  begin
    AError := 'host not allowed in safe mode: ' + URLHost(AUrl);
    Exit;
  end;
  //One client per call, same as HttpGet: TmnHttpClient owns a socket, so a
  //shared instance would need locking between the script and main threads.
  Result := False;
  ABody := '';
  AError := '';
  Client := TmnHttpClient.Create;
  try
    try
      //The answer rides the same rule as HttpGet: ask for no compression so
      //a deflate-picking server cannot hand back bytes the JSON parser
      //rejects. The request body itself always goes out plain.
      Client.Request.Use.AcceptCompressing := ovNo;
      Client.ConnectTimeout := 10000;
      Client.ReadTimeout := 15000;
      if AContentType <> '' then
        Client.Request.PutHeader('Content-Type', AContentType);
      Data := TEncoding.UTF8.GetBytes(AData);
      if not Client.Post(UTF8String(AUrl), PByte(Data), Length(Data)) then
      begin
        AError := 'could not post to ' + AUrl;
        Exit;
      end;
      m := TMemoryStream.Create;
      try
        Client.ReceiveStream(m);
        SetLength(Resp, m.Size);
        if m.Size <> 0 then
          Move(PByte(m.Memory)^, Resp[0], m.Size);
        ABody := TEncoding.UTF8.GetString(Resp);
      finally
        m.Free;
      end;
      Result := True;
    except
      on E: Exception do
      begin
        ABody := '';
        AError := E.Message;
      end;
    end;
  finally
    Client.Free;
  end;
end;

procedure TTyroEngine.EditorClosed(Sender: TObject);
begin
  HideEditor;
end;

procedure TTyroEngine.EditorSave(Sender: TObject);
begin
  //Straight into the script rather than through SaveEditorSource, which only
  //copies while the editor is showing: what is being written has to be what the
  //editor holds, not what the script held before the editor was opened.
  Editor.SaveSource(ScriptSource);
  if ScriptFile = '' then
  begin
    ScriptFile := IncludePathDelimiter(Res.WorkPath) + 'main.tyro';
    Editor.FileName := ScriptFile;
    World.Title := ScriptFile;
  end;
  try
    SaveFileUTF8String(ScriptFile, ScriptSource);
    Log.WriteLn('Saved ' + ScriptFile);
    Editor.SetStatusMessage('Saved ' + ExtractFileName(ScriptFile));
    //The file now holds the buffer: the crash mirror is redundant, drop it.
    ClearAutosave;
  except
    on E: Exception do
    begin
      Log.WriteLn('Could not save ' + ScriptFile + ': ' + E.Message);
      Editor.SetStatusMessage('Save failed: ' + E.Message);
    end;
  end;
end;

procedure TTyroEngine.Edit_Command(Params: TStrings);
var
  aFile: string;
begin
  //"edit player.sprite" and "edit player.png" open the sprite editor on that
  //file; everything else opens the script editor.
  if (Params.Count > 0) and IsSpriteDocument(Params[0]) then
  begin
    ShowSpriteEditor(Params[0]);
    Exit;
  end;
  if Params.Count > 0 then
  begin
    aFile := Params[0];
    if ExtractFilePath(aFile) = '' then
      aFile := IncludePathDelimiter(Res.WorkPath) + aFile;
    if ExtractFileExt(aFile) = '' then
      aFile := aFile + '.tyro';
    ScriptFile := aFile;
    World.Title := ScriptFile;
    if SysUtils.FileExists(aFile) then
      ScriptSource := mnUtils.LoadFileString(aFile)
    else
      ScriptSource := '';
  end;
  ShowEditor;
end;

procedure TTyroEngine.New_Command(Params: TStrings);
var
  Kind, aFile: string;
begin
  Kind := 'game';
  aFile := '';
  if Params.Count >= 1 then
  begin
    if SameText(Params[0], 'game') or SameText(Params[0], 'draw') or SameText(Params[0], 'sprite') then
    begin
      Kind := LowerCase(Params[0]);
      if Params.Count >= 2 then
        aFile := Params[1];
    end
    else
    begin
      aFile := Params[0];
      if Params.Count >= 2 then
        Kind := LowerCase(Params[1]);
    end;
  end;

  if aFile <> '' then
  begin
    if ExtractFilePath(aFile) = '' then
      aFile := IncludePathDelimiter(Res.WorkPath) + aFile;
    if ExtractFileExt(aFile) = '' then
      aFile := aFile + '.tyro';
    ScriptFile := aFile;
    World.Title := ScriptFile;
  end
  else if ScriptFile = '' then
  begin
    ScriptFile := IncludePathDelimiter(Res.WorkPath) + 'main.tyro';
    World.Title := ScriptFile;
  end;

  if Kind = 'draw' then
    ScriptSource :=
      '-- Starter Drawing Script (Press F5 to run, F2 to edit)' + sLineBreak +
      'window.show(640, 480)' + sLineBreak +
      'world.backcolor = "skyblue"' + sLineBreak +
      '' + sLineBreak +
      'canvas.color = "gold"' + sLineBreak +
      'canvas.circle(320, 200, 60, true)' + sLineBreak +
      '' + sLineBreak +
      'canvas.color = "navy"' + sLineBreak +
      'canvas.text_center(320, "Hello Tyro!")' + sLineBreak
  else if Kind = 'sprite' then
    ScriptSource :=
      '-- Starter Sprite Game (Press F5 to run, F2 to edit)' + sLineBreak +
      'window.show(640, 480)' + sLineBreak +
      'world.backcolor = "navy"' + sLineBreak +
      '' + sLineBreak +
      '-- Paint a 32x32 player ship onto an image sheet' + sLineBreak +
      'local sheet = images.new(32, 32)' + sLineBreak +
      'sheet.color = "cyan"' + sLineBreak +
      'sheet.triangle(16, 2, 2, 30, 30, 30, true)' + sLineBreak +
      '' + sLineBreak +
      'player = sprites.new("player")' + sLineBreak +
      'player:fromimage(sheet)' + sLineBreak +
      'player.x = 320' + sLineBreak +
      'player.y = 240' + sLineBreak +
      'local speed = 220' + sLineBreak +
      '' + sLineBreak +
      'function update(dt)' + sLineBreak +
      '  if keyboard.down("left")  then player.x = player.x - speed * dt end' + sLineBreak +
      '  if keyboard.down("right") then player.x = player.x + speed * dt end' + sLineBreak +
      '  if keyboard.down("up")    then player.y = player.y - speed * dt end' + sLineBreak +
      '  if keyboard.down("down")  then player.y = player.y + speed * dt end' + sLineBreak +
      'end' + sLineBreak +
      '' + sLineBreak +
      'function draw()' + sLineBreak +
      '  screen.clear("blank")' + sLineBreak +
      '  screen.color = "white"' + sLineBreak +
      '  screen.text(10, 10, "Use Arrow Keys to fly!")' + sLineBreak +
      'end' + sLineBreak
  else
    ScriptSource :=
      '-- Starter Game Loop (Press F5 to run, F2 to edit)' + sLineBreak +
      'window.show(640, 480)' + sLineBreak +
      'world.backcolor = "darkblue"' + sLineBreak +
      '' + sLineBreak +
      'local x, y = 320, 240' + sLineBreak +
      'local speed = 200' + sLineBreak +
      '' + sLineBreak +
      'function update(dt)' + sLineBreak +
      '  if keyboard.down("left")  then x = x - speed * dt end' + sLineBreak +
      '  if keyboard.down("right") then x = x + speed * dt end' + sLineBreak +
      '  if keyboard.down("up")    then y = y - speed * dt end' + sLineBreak +
      '  if keyboard.down("down")  then y = y + speed * dt end' + sLineBreak +
      '  x = clamp(x, 20, 620)' + sLineBreak +
      '  y = clamp(y, 20, 460)' + sLineBreak +
      'end' + sLineBreak +
      '' + sLineBreak +
      'function draw()' + sLineBreak +
      '  world.color = "gold"' + sLineBreak +
      '  world.circle(x, y, 20, true)' + sLineBreak +
      '' + sLineBreak +
      '  screen.clear("blank")' + sLineBreak +
      '  screen.color = "white"' + sLineBreak +
      '  screen.text(10, 10, "Arrow keys to move | F2: Edit | F5: Run")' + sLineBreak +
      'end' + sLineBreak;

  HideConsole;
  ShowEditor;
  Editor.SetStatusMessage('Created ' + Kind + ' template (Press F5 to run, Ctrl+S to save)');
end;

procedure TTyroEngine.Sprite_Command(Params: TStrings);
begin
  if Params.Count > 0 then
    ShowSpriteEditor(Params[0])
  else
    ShowSpriteEditor('');
end;

procedure TTyroEngine.ConsoleInput(AInput: UTF8String);
begin
  // The terminal echoes the submitted command line itself, so only execute it
  if Assigned(FReadCallback) then
  begin
    FReadCallback(AInput);
    Exit;
  end;

  ExecuteCommand(AInput);
  // Re-arm the console for the next line of input
  if Console.Visible then
    StartConsoleRead;
end;

procedure TTyroEngine.ExecuteCommand(ACommand: string);
var
  Params: TStringList;
  OriginalLine: string;
begin
  ACommand := Trim(ACommand);
  if ACommand <> '' then
  begin
    OriginalLine := ACommand;
    Params := TStringList.Create;
    ParseArguments(ACommand, Params, ['-', '/']);
    if (Params.Count>0) then
    try
      ACommand := Params[0];
      Params.Delete(0);
//          Write(#8);
      if not Commands.Execute(ACommand, Params) then
      begin
        if not RunLuaLine(OriginalLine) then
        begin
          Console.Writeln('Unknown command: ' + ACommand);
          Console.Writeln('Type "help" for available commands.');
          Console.Writeln('');
        end;
      end;
    finally
      FreeAndNil(Params);
    end;
  end;
end;

//Load ScriptFile into the editable template. The worker is not created here:
//RunScriptThread clones the template for every run.
procedure TTyroEngine.LoadScriptThread;
var
  aScriptType: TScriptType;
  aSprite: string;
begin
  if ScriptFile = '' then
    exit;

  //"tyro player.sprite" (and "load player.png") opens the sprite editor on
  //that document instead of trying to run it as a script.
  if IsSpriteDocument(ScriptFile) then
  begin
    aSprite := ScriptFile;
    ScriptFile := '';
    ShowSpriteEditor(aSprite);
    Exit;
  end;

  if EndsDelimiter(ScriptFile) and SysUtils.DirectoryExists(ScriptFile) then
  begin
    Res.WorkPath := ScriptFile;
    ScriptFile := '';
  end
  else
  begin
    aScriptType := ScriptTypes.FindByExtension(ExtractFileExt(ScriptFile));
    if (aScriptType <> nil) and SysUtils.FileExists(ScriptFile) then
    begin
      Log.WriteLn('File: ' + ScriptFile);
      if LeftStr(ScriptFile, 1) = '.' then
        ScriptFile := ExpandFileName(Res.WorkPath + ScriptFile);
      Res.WorkPath := ExtractFilePath(ScriptFile);
      World.Title := ScriptFile;

      ScriptSource := mnUtils.LoadFileString(ScriptFile);
    end
    else
    begin
      World.Title := ScriptFile;
      Log.WriteLn('Type of file not found: ' + ScriptFile);
    end;
  end;
end;

//(Re)start the loaded script: stop whatever is running, then hand a fresh clone
//of the template to a new worker. A thread can only be started once and it owns
//the script it runs, so a rerun is always a new thread (F5, "run", and hiding the
//editor all come through here).
procedure TTyroEngine.RunScriptThread;
var
  aScriptType: TScriptType;
  aScript: TTyroScript;
begin
  //With the editor open its buffer is the current source: take it over first so
  //a rerun never executes a stale template.
//  SaveEditorSource;
  StopScriptRun;
  //The finished run left the window full of its own controls, a sprite store full
  //of its own sprites and canvases full of its own pixels. Drop all three, or the
  //new script inherits them.
  ClearScriptControls;
  ClearScriptSprites;
  ClearScriptImages;
  ClearScriptTiles;
  ClearScriptModels;
  ClearScriptParticles;
  Clear;
  FScriptState := [];
  StopScriptRequested := False;
  FGamePaused := False;
  FRestartRequested := False;
  FGameLevel := 1;
  Scene.Clear;
  State.ClearAll;
  FLastErrorRaw := '';
  FLastErrorLine := 0;
  FLastErrorMsg := '';
  FErrorBaseMsg := '';
  FErrorRepeat := 0;
  if Editor <> nil then
  begin
    Editor.ErrorLine := 0;
    Editor.ErrorMessage := '';
  end;
  if World <> nil then
  begin
    World.TimeScale := 1;
    //the camera too: every run parks its own eye on its own world
    World.ResetCamera;
  end;
  if Board <> nil then
    Board.SetEffect('');
  StopMML;
  StopLoop;
  if RadioPlayer <> nil then
    RadioPlayer.Stop;
  if (ScriptFile = '') and (Trim(ScriptSource) = '') then
    Exit;
  //A song the finished run left playing belongs to that run, not to the next one.
  aScriptType := ScriptTypes.FindByExtension(ExtractFileExt(ScriptFile));
  if (aScriptType = nil) and (ScriptFile = '') then
    aScriptType := ScriptTypes.FindByExtension('.tyro');
  if (aScriptType <> nil) then
  begin
    aScript := aScriptType.ScriptClass.Create(ScriptSource);
    //The script must know its own file: the DBGp session reports the file URI
    //to the editor, and the editor maps breakpoints back by path. LoadFile also
    //re-reads the source from disk, which is what the editor has open.
    if ScriptFile <> '' then
      aScript.LoadFile(ScriptFile);
    //Compile on the main thread before the worker exists: a syntax error is
    //reported here, in the source view, and no thread is started just to die.
    if not aScript.Prepare then
    begin
      //No worker will reach DoError, so mirror the console line it would have
      //printed for a failed chunk.
      if IsConsole then
        WriteLn(aScript.LastError);
      ReportScriptError(aScript.LastError);
      Include(FScriptState, ssStarted);
      Include(FScriptState, ssFinished);
      aScript.Free;
      Exit;
    end;
    {$ifdef diagnose}
    //Fresh enqueue-gap measurement for this run (queue.maxgap/lastgap).
    TInterlocked.Exchange(FQueueGapStamp, 0);
    TInterlocked.Exchange(FQueueGapLast, 0);
    TInterlocked.Exchange(FQueueGapMax, 0);
    {$endif}
    FScriptThread := TTyroScriptThread.Create(aScript);
    FScriptThread.Start;
    Include(FScriptState, ssStarted);
  end
  else
    Log.WriteLn('Type of file not found: ' + ScriptFile);
end;

//Free the controls the previous run created, so a rerun does not draw the old UI
//under the new one. Only the controls the engine owns (console, output, editor,
//file picker) are kept: they are created once and hold engine state, not script
//state, while everything else parented to the window came from the script.
procedure TTyroEngine.ClearScriptControls;
var
  i: Integer;
begin
  //Keyboard focus and the mouse capture can point at a control that is about to
  //disappear. SetFocusedControl calls FocusChanged on the control it replaces, so
  //the focus has to go while the old control is still alive. An engine control is
  //staying, and so keeps both.
  if (Window.FocusedControl <> nil) and not Window.FocusedControl.Important then
    Window.FocusedControl := nil;
  if (FControlCapture <> nil) and not FControlCapture.Important then
    FControlCapture := nil;
  //A freed control removes itself from Controls (TTyroControl.Destroy clears its
  //parent), so walking backwards keeps the remaining indexes valid.
  for i := Window.Controls.Count - 1 downto 0 do
    if not Window.Controls[i].Important then
      Window.Controls[i].Free;
end;

//Free the sprites the previous run created, so a rerun does not keep animating and
//colliding with them. Physics goes first: its bodies are keyed by the sprite
//handles that are about to disappear. The store hands out fresh handles, so the
//new run starts from an empty one.
procedure TTyroEngine.ClearScriptSprites;
begin
  if Physics <> nil then
    Physics.RemoveAll;
  if Sprites <> nil then
    Sprites.Clear;
end;

//Paint sheets (images.new) belong to the run that made them: a rerun has to
//unload their render textures while the GL context is alive, or every F5
//leaks one. Sprites keep their own copies of the pixels, so dropping a sheet
//never breaks a sprite that was already painted from it.
procedure TTyroEngine.ClearScriptImages;
var
  i: Integer;
begin
  if Images = nil then
    Exit;
  for i := Images.Count - 1 downto 0 do
  begin
    TTyroTextureCanvas(Images[i]).Free;
    Images.Delete(i);
  end;
end;

//Free the tilemaps the previous run created and unload their tileset textures.
//The store hands out fresh handles, so the new run starts from an empty one.
procedure TTyroEngine.ClearScriptTiles;
begin
  if Tiles <> nil then
    Tiles.Clear;
end;

//Free the 3D models the previous run created and unload their meshes. The store
//hands out fresh handles, so the new run starts from an empty one.
procedure TTyroEngine.ClearScriptModels;
begin
  if Models <> nil then
    Models.Clear;
end;

//Drop the sparks the previous run threw. They belong to that run's scene, and
//a burst still fading when the user hits rerun would otherwise rain on the
//new script for its first second.
procedure TTyroEngine.ClearScriptParticles;
begin
  if Particles <> nil then
    Particles.Clear;
end;

//Wipe the pixels the previous run left on the two canvases it draws through:
//Board, the texture the script's drawing queue fills, and Canvas, the window
//canvas it is blitted to. Both keep their content between frames, so without this
//the new script starts on top of the old one.
procedure TTyroEngine.Clear;
begin
  //Same lock the queue processing takes while it draws into Board.
  CanvasLock.Enter;
  try
    ClearCanvas(Board);
    ClearCanvas(Screen);
    //Drop the finished run's parallax backgrounds and their textures too.
    if Parallaxes <> nil then
      Parallaxes.Clear;
  finally
    CanvasLock.Leave;
  end;
end;

//Clear one canvas in place. A texture canvas is only bound to its render texture
//between BeginDraw and EndDraw, so the clear has to happen inside that pair:
//outside it ClearBackground would wipe the window backbuffer and leave the canvas
//content on screen.
procedure TTyroEngine.ClearCanvas(ACanvas: TTyroCanvas);
begin
  if ACanvas = nil then
    Exit;
  ACanvas.BeginDraw;
  try
    ACanvas.Clear;
  finally
    ACanvas.EndDraw;
  end;
end;

//Copy the editor buffer back into the script it edits. The worker runs a clone,
//so this is the only place where the edited source reaches the template.
procedure TTyroEngine.SaveEditorSource;
begin
  Editor.SaveSource(ScriptSource);
end;

{* Autosave (P1-5) ------------------------------------------------------------

  A crash while the F2 editor holds unsaved work used to lose that work. These
  mirror the buffer to a hidden file every few seconds and restore it on the
  next start. The mirror is best-effort: it never breaks the frame and never
  clears the editor's modified flag, so "unsaved changes" stays truthful. *}

//The hidden file the current script's buffer is mirrored to. Keyed on the
//script being edited (falling back to the editor's file, then main.tyro) so an
//untitled script and its saved form share one autosave.
function TTyroEngine.AutosaveFileName: string;
var
  aBase: string;
begin
  Result := '';
  if (Res = nil) or (Res.WorkPath = '') then
    Exit;
  aBase := ScriptFile;
  if (aBase = '') and (Editor <> nil) then
    aBase := Editor.FileName;
  if aBase = '' then
    aBase := 'main.tyro';
  Result := IncludeTrailingPathDelimiter(Res.WorkPath) + cAutosaveDir +
    PathDelim + ExtractFileName(aBase) + '.autosave';
end;

procedure TTyroEngine.SaveAutosaveFile(const ASource: string);
var
  aPath: string;
begin
  aPath := AutosaveFileName;
  if aPath = '' then
    Exit;
  ForceDirectories(ExtractFilePath(aPath));
  SaveFileUTF8String(aPath, ASource);
end;

//Called every frame from Update: once the interval elapses while the editor
//holds unsaved changes, mirror the buffer. An unchanged buffer is not rewritten.
procedure TTyroEngine.AutosaveTick;
var
  aSource: string;
begin
  if (Editor = nil) or (not Editor.Modified) then
    Exit;
  FAutoSaveTimer := FAutoSaveTimer + RayLib.GetFrameTime();
  if FAutoSaveTimer < cAutosaveInterval then
    Exit;
  aSource := Editor.Source;
  if aSource = FAutoSaveLast then
    Exit;
  FAutoSaveTimer := 0;
  FAutoSaveLast := aSource;
  try
    SaveAutosaveFile(aSource);
  except
    //Best-effort: a failed mirror must not break the frame.
  end;
end;

//Called once at start, after the script is loaded from disk: if the mirror is
//newer than the file (it holds work that was never saved), restore it into the
//template so the run and the editor both pick it up.
procedure TTyroEngine.RecoverAutosave;
var
  aPath, aContent: string;
  aAutoAge, aFileAge: Integer;
begin
  if ScriptFile = '' then
    Exit;
  aPath := AutosaveFileName;
  if aPath = '' then
    Exit;
  if not SysUtils.FileExists(aPath) then
    Exit;
  aAutoAge := SysUtils.FileAge(aPath);
  if aAutoAge = -1 then
    Exit;
  if SysUtils.FileExists(ScriptFile) then
    aFileAge := SysUtils.FileAge(ScriptFile)
  else
    aFileAge := 0;
  if not ((aFileAge = 0) or (aAutoAge > aFileAge)) then
    Exit;
  aContent := mnUtils.LoadFileString(aPath);
  if aContent = ScriptSource then
    Exit;
  //Restore the lost work: put it back into the template and, because the run
  //re-reads the file from disk (RunScriptThread -> LoadFile), into the file
  //itself, so the run, the editor and the disk all agree on the recovered
  //source. The mirror is then redundant and is dropped.
  ScriptSource := aContent;
  FAutoSaveLast := aContent;
  try
    SaveFileUTF8String(ScriptFile, aContent);
    ClearAutosave;
  except
    //Best-effort: if the folder is read-only the mirror stays for next time.
  end;
  Log.WriteLn('Recovered unsaved changes from autosave: ' + aPath);
  Notice('Recovered unsaved changes (autosave) - press F2 to edit, F5 to run');
end;

//Drop the mirror once the script is saved for real: the file now holds the same
//work, so there is nothing left to recover.
procedure TTyroEngine.ClearAutosave;
var
  aPath: string;
begin
  aPath := AutosaveFileName;
  if (aPath <> '') and SysUtils.FileExists(aPath) then
    try
      SysUtils.DeleteFile(aPath);
    except
      //Best-effort.
    end;
  FAutoSaveLast := '';
end;

//Stop the running worker and drop the main-thread work it may still have queued,
//so a following run starts from a clean slate.
procedure TTyroEngine.StopScriptRun;
begin
  StopScriptRequested := True;
  CancelWaiting;
  StopScriptThread;
  Lock.Enter;
  try
    FQueue.CancelAll;
    FQueue.Clear;
  finally
    Lock.Leave;
  end;
  //A rerun must not inherit a hold the stopped run never balanced with leave().
  TInterlocked.Exchange(FQueueHold, 0);
  TInterlocked.Exchange(FQueueFlush, 0);
end;

//Called from the main loop while the window is still hidden. A script file given
//on the command line runs without moMainWindow, so it is free to finish without
//showing anything; if it does, nothing is on screen and the process just sits
//there. Show the window after all so the session stays usable.
procedure TTyroEngine.HandleDroppedFiles;
var
  DropList: TFilePathList;
  i: Integer;
  FilePath: string;
  Ext: string;
  aFont: TRayFont;
begin
  if not RayLib.IsWindowReady then
    Exit;
  if not RayLib.IsFileDropped then
    Exit;
  DropList := RayLib.LoadDroppedFiles;
  if DropList.count <= 0 then
  begin
    RayLib.UnloadDroppedFiles(DropList);
    Exit;
  end;
  try
    for i := 0 to DropList.count - 1 do
    begin
      // TFilePathList.paths is PPUTF8Char (array of PUTF8Char)
      FilePath := UTF8String(DropList.paths[i]);
      if FilePath = '' then
        Continue;
      Ext := LowerCase(ExtractFileExt(FilePath));
      if (Ext = '.tyro') or (Ext = '.lua') then
      begin
        // Stop any running script and prepare to run the dropped script
        StopScriptRun;
        ScriptFile := FilePath;
        try
          LoadScriptThread;
          RunScriptThread;
          // Ensure window is shown when running a dropped script
          if IsWindowHidden then
            ShowWindow;
        except
          on E: Exception do
          begin
            if Console <> nil then
              Console.Writeln('Unable to open dropped script: ' + E.Message);
            Log.WriteLn('Unable to open dropped script: ' + FilePath + ' - ' + E.Message);
          end;
        end;
        Break; // Only handle one script drop at a time
      end
      else if (Ext = '.bdf') then
      begin
        // Try to load font from BDF file
        try
          //through the font book, so the dropped font gets an id like every
          //other and the entry in use is never rewritten in place
          aFont := Res.FontShell(FilePath, 0, '');
          Res.FontLoadShell(aFont);
          Res.FontUse(aFont);
          // Update UI components with new font if available
          if (Console <> nil) then
          begin
            Console.CharWidth := Res.Font.Width;
            Console.CharHeight := Res.Font.Height;
          end;
          Log.WriteLn('Loaded font: ' + FilePath);
        except
          on E: Exception do
          begin
            if Console <> nil then
              Console.Writeln('Unable to load font: ' + FilePath + ' - ' + E.Message);
            Log.WriteLn('Unable to load font: ' + FilePath + ' - ' + E.Message);
          end;
        end;
        Break;
      end;
    end;
  finally
    RayLib.UnloadDroppedFiles(DropList);
  end;
end;

procedure TTyroEngine.ShowWindowAfterScript;
begin
  //Bare --exit ends the session as soon as the script is done, so showing the
  //window here would only flash it for the one remaining frame.
  if FWindowAutoShown or (not IsWindowHidden) or IsTerminated or FExitAfterScript then
    Exit;
  //Only a real script run can end on its own: Started excludes a thread that was
  //never launched and Completed is published by the worker just before it exits.
  if (FScriptThread = nil) or (not FScriptThread.Started) or (not FScriptThread.Completed) then
    Exit;
  FWindowAutoShown := True;
  Log.WriteLn('Script finished without showing a window, showing it now');
  ShowWindow;
end;

//Treat an unknown console line as a one line Lua script run on the main
//script's Lua state (FScriptREPL). A fresh Lua state is created on demand so
//variables assigned in the console (e.g. x = 42) persist between lines.
function TTyroEngine.RunLuaLine(const ALine: string): Boolean;
var
  aScriptType: TScriptType;
  Output: string;
  aError: Boolean;
begin
  Output := '';
  if FScriptREPL = nil then
  begin
    aScriptType := ScriptTypes.FindByExtension('.tyro');
    if aScriptType = nil then
      aScriptType := ScriptTypes.FindByExtension('.lua');
    if aScriptType = nil then
    begin
      Console.Writeln('No Lua environment available. Use "load <script>" first.');
      Exit(True);
    end;
    FScriptREPL := aScriptType.ScriptClass.Create('');
  end;

  Result := FScriptREPL.RunLine(ALine, Output);
  if Output <> '' then
  begin
    Console.Writeln(sPromptChar + Output);
    //Console.Writeln('');
    //Result := True; //handled: it was the Lua line that failed
  end;
end;

procedure TTyroEngine.RegisterCommands;
var
  aCommand: TConsoleCommand;
begin
  Commands.Add('help', ['?'], Help_Command, 'Show help');
  Commands.Add('list', ['ls'], Dir_Command, 'Show current directory');
  Commands.Add('clear', ['cls'], Clear_Command, 'Clear console screen');
  Commands.Add('exit', ['quit', 'q'], Exit_Command, 'Hide console and stop');
  Commands.Add('stop', [], Stop_Command, 'Stop current script');
  Commands.Add('load', [], Load_Command, 'Load script name from current directory (F4 to pick)');
  Commands.Add('save', [], Save_Command, 'Save script name to current directory');
  Commands.Add('state', [], State_Command, 'State of current directory');
  Commands.Add('run', [], Run_Command, 'Run current loaded script');
  Commands.Add('new', [], New_Command, 'New starter script: new [game|draw|sprite] [name]');
  Commands.Add('edit', [], Edit_Command, 'Edit a script, .png or .sprite (F2)');
  Commands.Add('sprite', [], Sprite_Command, 'Open the sprite editor (F3)');
  Commands.Add('debug', [], Debug_Command, 'Toggle DBGp auto-connect: debug [on|off]');
  Console.CommandNames.Clear;
  for aCommand in Commands do
  begin
    Console.CommandNames.Add(aCommand.Name);
    if aCommand.Alts <> nil then
      Console.CommandNames.AddStrings(aCommand.Alts);
  end;
end;

procedure TTyroEngine.StartConsoleRead;
begin
  // Clear any script callback so built-in commands are executed
  FReadCallback := nil;
  Console.OnInput := ConsoleInput;
  Console.StartRead(sPromptChar);
end;

procedure TTyroEngine.StartConsoleReadEx(const Prompt: string; ACallback: TConsoleReadEvent);
begin
  //console.read() from a script: make sure the console is visible and focused
  //so the user can actually type a reply. (Do not call StartConsoleRead here;
  //it would clear the callback we are installing.)
  CheckSynchronize;
  if not Console.Visible then
  begin
    Console.CharWidth := Res.Font.Width;
    Console.CharHeight := Res.Font.Height;
    Console.Show;
  end;
  Console.Focused := True;
  FReadCallback := ACallback;
  Console.OnInput := ACallback;
  if Prompt <> '' then
    Console.StartRead(Prompt)
  else
    Console.StartRead(sPromptChar);
end;

procedure TTyroEngine.CancelConsoleRead(AReader: TReadConsoleObject);
begin
  // Only detach this reader when it still owns the terminal callback. This
  // avoids an old reader cancelling a newer read request.
  if (AReader <> nil) and (TMethod(FReadCallback).Data = AReader) then
  begin
    Console.StopRead;
    StartConsoleRead;
  end;
end;

procedure TTyroEngine.Help_Command(Params: TStrings);
var
  Command: TConsoleCommand;
begin
  if (Params.Count > 0) and SameText(Params[0], 'api') then
  begin
    Console.Writeln('API cheat sheet (F9 shows this in the window):');
    Console.Writeln('  window.show(w,h) / world.backcolor = "navy"');
    Console.Writeln('  function update(dt) / draw()   -- globals, not local');
    Console.Writeln('  keyboard.down("left") / keyboard.pressed("space")');
    Console.Writeln('  canvas.color = colors.red; canvas.circle(x,y,r,true)');
    Console.Writeln('  sprites.blob("b",48) / s.x / s.y / s.tint');
    Console.Writeln('  scene.add(name, opts) / scene.go(name)');
    Console.Writeln('  game.paused / restart() / game.difficulty(1..10)');
    Console.Writeln('  tween(o,"x",v,ms,"out") / after(ms, fn) / on(name, fn)');
    Console.Writeln('  save("key", value) / load("key")');
    Console.Writeln('  Full docs: docs/README.md and help/course/README.md');
    Exit;
  end;
  Console.Writeln('New to Tyro? Type "new game", then F2 to edit and F5 to run.');
  Console.Writeln('Available commands:');
  for Command in Commands do
    if Command.Note <> '' then
      Console.Writeln(' '+sPromptDOT+' '+ Command.Name + ' : '+ Command.Note)
    else
      Console.Writeln(' '+sPromptDOT+' '+ Command.Name);
  Console.Writeln('');
end;

procedure TTyroEngine.Dir_Command(Params: TStrings);
var
  DirPath: string;
  sr: TSearchRec;
  aFile: string;
begin
  Console.Writeln('Directory: ' + Res.WorkPath);
  DirPath := ExcludeTrailingPathDelimiter(Res.WorkPath);
  if Params.Count > 0 then
    aFile := Params[0]
  else
      aFile := '*.*';
  if FindFirst(DirPath + PathDelim + aFile, faAnyFile, sr) = 0 then
  begin
    try
      repeat
        Console.Writeln('  ' + sr.Name);
      until FindNext(sr) <> 0;
    finally
      FindClose(sr);
    end;
  end
  else
  begin
    Console.Writeln('  (empty)');
  end;
  Console.Writeln('');
end;

procedure TTyroEngine.Clear_Command(Params: TStrings);
begin
  Console.Clear;
end;

procedure TTyroEngine.Exit_Command(Params: TStrings);
begin
  HideConsole;
  Terminate;
end;

procedure TTyroEngine.Run_Command(Params: TStrings);
begin
  HideConsole;
  HideEditor;
  RunScriptThread;
end;

procedure TTyroEngine.Stop_Command(Params: TStrings);
begin
  StopScriptRun;
end;

//Console `debug [on|off]`: toggle the DBGp auto-connect, the same switch the
//--debug command-line option sets. IsDebug gates TLuaScript.DebuggerStart, so
//the session connects to the editor listener (127.0.0.1:9000) at the start of
//the next run; `debug off` stops it. A bare `debug` reports the current state.
//The toggle only takes effect at a run boundary (BeforeRun/AfterRun), never
//mid-run, so it cannot race the worker thread's Lua state.
procedure TTyroEngine.Debug_Command(Params: TStrings);
begin
  if (Params.Count = 0) then
  begin
    if IsDebug then
      Console.Writeln('debug is on - DBGp auto-connects at the next run (127.0.0.1:9000)')
    else
      Console.Writeln('debug is off');
    Exit;
  end;

  if SameText(Params[0], 'on') then
  begin
    IsDebug := True;
    Console.Writeln('debug on - DBGp will auto-connect at the next run (127.0.0.1:9000)');
  end
  else if SameText(Params[0], 'off') then
  begin
    IsDebug := False;
    Console.Writeln('debug off - DBGp auto-connect disabled');
  end
  else
    Console.Writeln('Usage: debug [on|off]');
end;

procedure TTyroEngine.Load_Command(Params: TStrings);
var
  aFile: string;
begin
  if (Params.Count = 0) then
  begin
    Console.Writeln('Usage: load <script_name>');
    Exit;
  end;

  aFile := Params[0];
  aFile := IncludePathDelimiter(Res.WorkPath) + aFile;

  if (ExtractFileExt(aFile) = '') and not SysUtils.FileExists(aFile) then
    aFile := aFile + '.tyro';

  if SysUtils.FileExists(aFile) then
  begin
    ScriptFile := aFile;
    try
      LoadScriptThread;
    except
      on E: Exception do
        Console.Writeln('Unable to load ' + aFile + ': ' + E.Message);
    end;
  end
  else
  begin
    Console.Writeln('Script not found: ' + aFile);
    Exit;
  end;
end;

procedure TTyroEngine.Save_Command(Params: TStrings);
var
  aFile, aFileName: string;
  aConfirm: Boolean;
begin
  if (Params.Count = 0) then
  begin
    Console.Writeln('Usage: save <script_name>, [yes]');
    Exit;
  end;

  aFile := Params[0];

  if (ExtractFileExt(aFile) = '') then
    aFile := aFile + '.tyro';

  aFileName := IncludePathDelimiter(Res.WorkPath) + aFile;

  if Params.Count > 1 then
    aConfirm := IsStrInArray(Params[1], ['1', 'yes', 'true', 'ok'])
  else
    aConfirm := False;
  //"load demo" loads demo.tyro: a name without an extension that does not exist
  //on its own is taken as a script. An explicit extension is never second-guessed.

  if SysUtils.FileExists(aFileName) and not aConfirm then
    Console.Writeln('Unable to save, file is exits, add yes after file name ' + aFile)
  else
  begin
    ScriptFile := aFileName;
    try
      SaveFileUTF8String(aFileName, ScriptSource);
    except
      on E: Exception do
      begin
        //A read-only folder must not throw to the top-level handler: report it
        //like the editor's Ctrl+S does and leave the loaded script alone.
        ScriptFile := '';
        Console.Writeln('Could not save ' + aFile + ': ' + E.Message);
        Exit;
      end;
    end;
    Console.Writeln('File saved to ' + aFile);
    //The file now holds the work: drop the crash mirror for it.
    ClearAutosave;

    LoadScriptThread;
  end;
end;

procedure TTyroEngine.State_Command(Params: TStrings);
begin
  if not Active then
    Exit;
  if (FScriptThread <> nil) and
     ((FScriptThread.Active) or ((FScriptThread.Script <> nil) and FScriptThread.Script.Handoff)) then
    Console.Writeln(ScriptFile + ' is running')
  else
    Console.Writeln(ScriptFile + ' is loaded');
end;

{ TTyroFileList }

function TTyroFileList.Refresh(const ADirectory: string; const AMasks: array of string): Integer;
var
  sr: TSearchRec;
  DirPath: string;
  Temp: TStringList;
  m, i: Integer;
begin
  Clear;
  FDirectory := ExcludeTrailingPathDelimiter(ADirectory);
  Temp := TStringList.Create;
  try
    Temp.Sorted := True;
    Temp.Duplicates := dupIgnore;
    DirPath := FDirectory;
    if DirPath <> '' then
    begin
      for m := 0 to High(AMasks) do
        if AMasks[m] <> '' then
          if FindFirst(DirPath + PathDelim + AMasks[m], faAnyFile, sr) = 0 then
          begin
            try
              repeat
                if (sr.Attr and faDirectory) = 0 then
                  Temp.Add(sr.Name);
              until FindNext(sr) <> 0;
            finally
              FindClose(sr);
            end;
          end;
    end;
    for i := 0 to Temp.Count - 1 do
      AddItem(Temp[i]);
  finally
    Temp.Free;
  end;
  Result := Items.Count;
end;

function TTyroFileList.SelectedFile: string;
begin
  Result := '';
  if (ItemIndex >= 0) and (ItemIndex < Items.Count) and (FDirectory <> '') then
    Result := IncludePathDelimiter(FDirectory) + Items[ItemIndex];
end;

destructor TTyroFileList.Destroy;
begin
  inherited;
end;

procedure TTyroFileList.KeyDown(var Key: TKeyboardKey; Shift: TShiftState);
var
  aFile: string;
begin
  //Up/Down/PageUp/PageDown/Home/End and the clipboard keys come from
  //TTyroListBox; this adds what only the picker needs.
  inherited;
  case Key of
    KEY_ENTER:
    begin
      if ItemIndex >= 0 then
      begin
        aFile := SelectedFile;
        if aFile <> '' then
        begin
          Key := KEY_NULL;
          if Assigned(FOnPick) then
            FOnPick(Self, aFile);
        end;
      end;
    end;
    KEY_ESCAPE:
    begin
      Key := KEY_NULL;
      if Assigned(FOnDismiss) then
        FOnDismiss(Self);
    end;
  else
    begin
      //Other keys are not handled by the picker.
    end;
  end;
end;

procedure TTyroFileList.MouseDown(Button: TMouseButton; Shift: TShiftState; x, y: integer);
var
  i, prevIndex: Integer;
begin
  //A click selects the row; clicking the selected row again picks it. Take the
  //selection before the inherited handler runs, because that handler moves
  //ItemIndex to the row under the mouse: comparing after it would make every
  //click, including the first one on a fresh row, look like a second click.
  prevIndex := ItemIndex;
  inherited;
  if (Button = mbLeft) and (HitScrollBar(x, y) = []) then
  begin
    i := ItemIndexAt(y - OuterSize);
    if (i >= 0) and (i = prevIndex) and Assigned(FOnPick) then
      FOnPick(Self, SelectedFile);
  end;
end;

{ TTyroConsoleLog }

procedure TTyroConsoleLog.LogWrite(LogLevel: TLogLevel; S: string);
begin
  Engine.LogWrite(S);
end;

{ TConsoleCommand }

procedure TConsoleCommand.Execute;
begin
end;

{ TExecuteCommand }

procedure TExecuteCommand.Execute;
begin
  Command.Proc(Params);
  Free;
end;

{ TConsoleCommands }

function TConsoleCommands.Add(Sync: Boolean; Name: UTF8String; Alts: TArray<string>; Proc: TProcedureObject; ANote: string): TConsoleCommand;
begin
  Result := TConsoleCommand.Create;
  Result.Name := Name;
  Result.Alts := Alts;
  Result.Proc := proc;
  Result.Note := ANote;
  Result.SyncIt := Sync;
  inherited Add(Result);
end;

function TConsoleCommands.Add(Name: UTF8String; Alts: TArray<string>; Proc: TProcedureObject; ANote: string): TConsoleCommand;
begin
  Result := Add(False, Name, Alts, Proc, ANote);
end;

function TConsoleCommands.Find(const Name: string): TConsoleCommand;
var
  i: integer;
begin
    if Name <> '' then
    for i := 0 to Count - 1 do
    begin
      if SameText(Name, Items[i].Name) or IsStrInArray(Name, Items[i].Alts, True) then
        exit(Items[i]);
    end;
  Result := nil;
end;

function TConsoleCommands.Execute(Name: UTF8String; Params: TStrings): Boolean;
var
  Command: TConsoleCommand;
  Exec :TExecuteCommand;
begin
  Command := Find(Name);
  Result := Command <> nil;
  if Result then
  begin
    Exec := TExecuteCommand.Create;
    try
      Exec.Command := Command;
      Exec.Params := Params;
      Exec.Execute;
    finally
      //Exec.Free;//It is Free in Execute
    end;
  end;
end;

initialization
finalization
  //cReportLag := 20;
  FreeAndNil(Engine);
end.
