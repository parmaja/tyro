unit TyroDebugger;
{**
 *  This file is part of the "Tyro"
 *
 * @license   MIT
 *
 * @author    Zaher Dirkey
 *
 *  Tyro host glue for the DBGp debugger that lives in miniLua (LuaDebugger,
 *  LuaDebuggerHook, LuaDbgpVars). Tyro plays the DBGp client/debuggee role:
 *  it connects to the editor's listener (miniEdit, port 9000) and answers
 *  commands. This unit owns the two host-side pieces:
 *
 *  - TTyrDbgpTransport: ILuaDbgpTransport over a MiniSockets TCP client, so
 *    the transport-agnostic client never sees a socket.
 *  - TTyrDbgpSession: the pause handler the hook calls on a stop. It serves
 *    the wire commands (feature_set, breakpoint_set/remove, run/step/stop/
 *    detach) and the Lua-dependent ones (stack_get, context_get,
 *    property_get/set/value, eval) through the miniLua layer.
 *
 *  TTyrDbgpSession is created by TLuaScript (TyroLua) when IsDebug is on;
 *  nothing here references the engine, so the unit stays reusable.
 *}

{$ifdef FPC}
{$mode Delphi}{$H+}
{$endif}

interface

uses
  Classes, SysUtils, SyncObjs,
  LuaAPI, LuaDebugger, LuaDebuggerHook, LuaDbgpVars,
  mnStreams, mnSockets, mnClients, WinSock2;

const
  { miniEdit listens here; the editor side is the server, Tyro the client. }
  cDbgpDefaultPort = 9000;
  { SO_RCVTIMEO for the blocking read of the next editor command. While a stop
    is served the editor may sit idle for a long time, so the recv times out
    and returns <= 0; that is NOT a disconnect. TTyrDbgpTransport.Read treats
    the timeout as a poll and keeps waiting while the socket is still
    connected, so this value is just the wake-up interval, not a session
    lifetime. }
  cDbgpReadTimeoutMs = 15000;

type

  { ILuaDbgpTransport over a MiniSockets TCP client. Connect opens the
    socket; Read/Write are blocking with a timeout; Close disconnects. }

  TTyrDbgpTransport = class(TInterfacedObject, ILuaDbgpTransport)
  private
    FSocket: TmnClientSocket;
  public
    constructor Create;
    destructor Destroy; override;
    function Connect(const AHost: string; APort: Integer): Boolean;
    function Read(var ABuffer; ACount: Integer): Integer;
    function Write(const ABuffer; ACount: Integer): Integer;
    function Close: Boolean;
    function IsConnected: Boolean;
  end;

  { The pause handler behind the hook. Created by the script when IsDebug is
    on; owns the client and the hook, borrows neither. Every stop re-enters
    Pause: it reads one editor command, serves it and returns its verdict. }

  TTyrDbgpSession = class(TInterfacedObject, ILuaDbgpPauseHandler)
  private
    FTransport: TTyrDbgpTransport;
    FDebugger: TLuaDebugger;
    FHook: TLuaDbgpHook;
    FFileName: string;
    { True once a status="stopping" response has been sent (stop/detach, or the
      script reaching its end), so the end-of-run message is never duplicated. }
    FStoppingSent: Boolean;
    { Interlocked: True for the whole duration of a debugger stop - the hook
      blocks inside Pause, and the engine main loop polls this to freeze the
      scene and paint the paused overlay. Set on Pause entry, cleared on the
      verdict that resumes execution. }
    FDebuggerStopped: LongInt;
    function GetDebuggerStopped: Boolean;
    function Limits: TLuaDbgpVarLimits;
    function ServeBreakpointSet(const ACmd: TLuaDbgpCommand): TLuaDbgpPauseVerdict;
    function ServeBreakpointRemove(const ACmd: TLuaDbgpCommand): TLuaDbgpPauseVerdict;
    function ServeRun(const ACmd: TLuaDbgpCommand): TLuaDbgpPauseVerdict;
    function ServeStep(const ACmd: TLuaDbgpCommand; AKind: TLuaDbgpStepKind): TLuaDbgpPauseVerdict;
    function ServeStop(const ACmd: TLuaDbgpCommand): TLuaDbgpPauseVerdict;
    function ServeDetach(const ACmd: TLuaDbgpCommand): TLuaDbgpPauseVerdict;
    function ServeStackGet(const ACmd: TLuaDbgpCommand): TLuaDbgpPauseVerdict;
    function ServeContextGet(const ACmd: TLuaDbgpCommand): TLuaDbgpPauseVerdict;
    function ServePropertyGet(const ACmd: TLuaDbgpCommand): TLuaDbgpPauseVerdict;
    function ServePropertySet(const ACmd: TLuaDbgpCommand): TLuaDbgpPauseVerdict;
    function ServePropertyValue(const ACmd: TLuaDbgpCommand): TLuaDbgpPauseVerdict;
    function ServeEval(const ACmd: TLuaDbgpCommand): TLuaDbgpPauseVerdict;
    function ServeCommand(const ACmd: TLuaDbgpCommand): TLuaDbgpPauseVerdict;
  public
    constructor Create(AFileName: string; AState: Plua_State);
    destructor Destroy; override;
    { Connect and send the init packet. False when the editor is not listening. }
    function Connect(const AHost: string; APort: Integer): Boolean;
    { Installs the hook dispatcher on the state and starts serving stops. }
    procedure Attach;
    { Restores the previous hook and closes the socket. }
    procedure Detach;
    { Tells the editor the script finished without a stop/detach command, so it
      disconnects (miniEdit drops the connection on status="stopping"). Safe to
      call more than once; a stop/detach already sent the same notification. }
    procedure NotifyFinished;
    { Pushes a debug message to the editor's message list as an unsolicited DBGp
      <message> packet (tyro's debug.log). No-op when the transport is down. }
    procedure SendLog(const AText: string);
    { The hook; the host clears its PauseHandler before freeing the session so
      the interface refcount drops to the single owning reference. }
    property Hook: TLuaDbgpHook read FHook;
    { True while the script is blocked in a debugger stop. Polled by the engine
      main loop (through TLuaScript) to freeze the game and show a paused
      overlay. Interlocked: written on the script thread, read on the main one. }
    property DebuggerStopped: Boolean read GetDebuggerStopped;
    procedure Pause(AContext: Pointer; const ALocation: TLuaDbgpLocation;
      out AVerdict: TLuaDbgpPauseVerdict);
  end;

implementation

{ TTyrDbgpTransport }

constructor TTyrDbgpTransport.Create;
begin
  inherited Create;
  FSocket := nil;
end;

destructor TTyrDbgpTransport.Destroy;
begin
  if FSocket <> nil then
  begin
    FSocket.Free;
    FSocket := nil;
  end;
  inherited Destroy;
end;

function TTyrDbgpTransport.Connect(const AHost: string; APort: Integer): Boolean;
begin
  Result := False;
  if FSocket <> nil then
  begin
    FSocket.Free;
    FSocket := nil;
  end;
  FSocket := TmnClientSocket.Create(AHost, IntToStr(APort), []);
  FSocket.ReadTimeout := cDbgpReadTimeoutMs;
  { Disable the stream's read buffer. The buffered TmnReadWriteBuffer.Read loops
    until it has filled the whole requested count, so a 1024-byte request blocks
    for the full read timeout after the first short NULL-terminated command
    arrives. With Size = 0 the stream calls DoRead once and returns the bytes
    recv actually handed back, which is what ReadChunk's NULL framing needs. }
  FSocket.ReadBufferSize := 0;
  try
    FSocket.Connect;
    Result := FSocket.Connected;
  except
    on E: Exception do
    begin
      FSocket.Free;
      FSocket := nil;
      Result := False;
    end;
  end;
end;

{ Read goes through the stream's own Read (the same path IRC/Radio clients
  use), which layers a read buffer over the socket and fills it via DoRead.
  ReadChunk scans the returned bytes for the NULL terminator and keeps any
  over-read remainder in its own buffer, so a short NULL-terminated command
  is framed correctly no matter how many bytes the stream hands back.

  A served stop blocks here waiting for the editor's next command, and the
  editor may sit idle for a long time. The blocking recv then hits SO_RCVTIMEO
  and returns <= 0, but a timeout does NOT close the socket (minilib only
  closes on erClosed/erInvalid, not erTimeout), so Connected stays True.
  Treat the timeout as a poll: keep reading while the socket is still
  connected. Only a real peer disconnect flips Connected to False and ends
  the read with 0, which is what lets the session notice the editor is gone. }
function TTyrDbgpTransport.Read(var ABuffer; ACount: Integer): Integer;
var
  Local: array[0..1023] of Byte;
  R: Integer;
begin
  Result := 0;
  if (FSocket = nil) or (not FSocket.Connected) then
    Exit;
  while True do
  begin
    FillChar(Local, SizeOf(Local), 0);
    R := FSocket.Read(Local, SizeOf(Local));
    if R > 0 then
    begin
      Move(Local, ABuffer, R);
      Exit(R);
    end;
    { R <= 0: idle timeout (keep waiting) or real disconnect (stop). }
    if not FSocket.Connected then
      Exit(0);
  end;
end;

function TTyrDbgpTransport.Write(const ABuffer; ACount: Integer): Integer;
begin
  if (FSocket = nil) or (not FSocket.Connected) then
    Exit(0);
  Result := FSocket.Write(ABuffer, ACount);
  if Result < 0 then
    Result := 0;
end;

function TTyrDbgpTransport.Close: Boolean;
begin
  Result := True;
  if FSocket <> nil then
  begin
    FSocket.Disconnect;
    Result := True;
  end;
end;

function TTyrDbgpTransport.IsConnected: Boolean;
begin
  Result := (FSocket <> nil) and FSocket.Connected;
end;

{ TTyrDbgpSession }

constructor TTyrDbgpSession.Create(AFileName: string; AState: Plua_State);
begin
  inherited Create;
  FFileName := AFileName;
  FStoppingSent := False;
  FDebuggerStopped := 0;
  FTransport := TTyrDbgpTransport.Create;
  FDebugger := TLuaDebugger.Create(FTransport);
  FHook := TLuaDbgpHook.Create(AState);
  { Breakpoint filenames arrive as paths/URIs; the chunk name is '@tyro_script',
    so give the hook the real file to match against. }
  FHook.SourceFileName := AFileName;
  FHook.PauseHandler := Self;
  FHook.Context := Self;
end;

destructor TTyrDbgpSession.Destroy;
begin
  if FHook <> nil then
  begin
    FHook.Detach;
    FHook.Free;
  end;
  FDebugger.Free;
  { The transport is owned by TLuaDebugger.FTransport (an interface field):
    freeing the debugger released it. Do not free it again here. }
  inherited Destroy;
end;

function TTyrDbgpSession.Connect(const AHost: string; APort: Integer): Boolean;
begin
  Result := FDebugger.ConnectAndInit(AHost, APort, FFileName);
end;

procedure TTyrDbgpSession.Attach;
begin
  FHook.Attach;
end;

procedure TTyrDbgpSession.Detach;
begin
  FHook.Detach;
  if FTransport <> nil then
    FTransport.Close;
end;

procedure TTyrDbgpSession.NotifyFinished;
begin
  if FStoppingSent then
    Exit;
  { Normal end of script: the editor may still be waiting for the run/step it
    last sent. An unsolicited response with status="stopping" satisfies it and
    makes miniEdit close the connection; DebuggerStop closes it right after. }
  FDebugger.SendResponse('run', '-1', 'stopping', '', '');
  FStoppingSent := True;
end;

procedure TTyrDbgpSession.SendLog(const AText: string);
begin
  { Unsolicited <message> packet; the editor routes it to its message list. Safe
    to call from the running script thread at any time (not only at a stop). }
  FDebugger.SendMessage(AText);
end;

function TTyrDbgpSession.Limits: TLuaDbgpVarLimits;
begin
  Result.MaxDepth := FDebugger.MaxDepth;
  Result.MaxChildren := FDebugger.MaxChildren;
  Result.MaxData := FDebugger.MaxData;
  Result.ShowHidden := FDebugger.ShowHidden;
end;

function TTyrDbgpSession.ServeBreakpointSet(const ACmd: TLuaDbgpCommand): TLuaDbgpPauseVerdict;
var
  SFile, SLine, SType: string;
  Line: Integer;
  Id: Integer;
begin
  { miniEdit sends -t line -n <line> -f <file:///URI>; some debuggers use -l for
    the line. Read -n first, fall back to -l. The -f value is a file URI (miniEdit
    FileNameToURI), so map it back to a local path before storing it - the hook's
    DbgpFileMatches then compares paths (suffix-tolerant), not raw URIs. }
  ACmd.GetOption('t', SType);
  ACmd.GetOption('f', SFile);
  if not ACmd.GetOption('n', SLine) then
    ACmd.GetOption('l', SLine);
  SFile := LuaDbgpUriToPath(SFile);
  Line := StrToIntDef(SLine, -1);
  if (SType = '') or SameText(SType, 'line') then
  begin
    Id := FHook.AddBreakpoint(SFile, Line);
    FDebugger.SendBreakpointId(ACmd, Id);
  end
  else
    FDebugger.SendComplete(ACmd.Name, IntToStr(ACmd.TransactionId));
  Result := ppResume;
end;

function TTyrDbgpSession.ServeBreakpointRemove(const ACmd: TLuaDbgpCommand): TLuaDbgpPauseVerdict;
var
  SId: string;
  Id: Integer;
begin
  ACmd.GetOption('d', SId);
  Id := StrToIntDef(SId, -1);
  FHook.RemoveBreakpoint(Id);
  FDebugger.SendComplete(ACmd.Name, IntToStr(ACmd.TransactionId));
  Result := ppResume;
end;

function TTyrDbgpSession.ServeRun(const ACmd: TLuaDbgpCommand): TLuaDbgpPauseVerdict;
begin
  FDebugger.SendComplete(ACmd.Name, IntToStr(ACmd.TransactionId));
  Result := ppRun;
end;

function TTyrDbgpSession.ServeStep(const ACmd: TLuaDbgpCommand;
  AKind: TLuaDbgpStepKind): TLuaDbgpPauseVerdict;
begin
  FDebugger.SendComplete(ACmd.Name, IntToStr(ACmd.TransactionId));
  case AKind of
    skInto: Result := ppStepInto;
    skOver: Result := ppStepOver;
    skOut:  Result := ppStepOut;
  else
    Result := ppRun;
  end;
end;

function TTyrDbgpSession.ServeStop(const ACmd: TLuaDbgpCommand): TLuaDbgpPauseVerdict;
begin
  FDebugger.SendResponse(ACmd.Name, IntToStr(ACmd.TransactionId), 'stopping', '', '');
  FStoppingSent := True;
  Result := ppStop;
end;

function TTyrDbgpSession.ServeDetach(const ACmd: TLuaDbgpCommand): TLuaDbgpPauseVerdict;
begin
  FDebugger.SendResponse(ACmd.Name, IntToStr(ACmd.TransactionId), 'stopping', '', '');
  FStoppingSent := True;
  Result := ppDetach;
end;

function TTyrDbgpSession.ServeStackGet(const ACmd: TLuaDbgpCommand): TLuaDbgpPauseVerdict;
begin
  FDebugger.SendResponse(ACmd.Name, IntToStr(ACmd.TransactionId), '', '',
    FHook.BuildStackXml);
  Result := ppResume;
end;

function TTyrDbgpSession.ServeContextGet(const ACmd: TLuaDbgpCommand): TLuaDbgpPauseVerdict;
begin
  FDebugger.SendResponse(ACmd.Name, IntToStr(ACmd.TransactionId), '', '',
    LuaDbgpContextGet(FHook.State, FHook.CurrentFrame, Limits));
  Result := ppResume;
end;

function TTyrDbgpSession.ServePropertyGet(const ACmd: TLuaDbgpCommand): TLuaDbgpPauseVerdict;
var
  SName: string;
begin
  ACmd.GetOption('n', SName);
  FDebugger.SendResponse(ACmd.Name, IntToStr(ACmd.TransactionId), '', '',
    LuaDbgpPropertyGet(FHook.State, FHook.CurrentFrame, SName, Limits));
  Result := ppResume;
end;

function TTyrDbgpSession.ServePropertySet(const ACmd: TLuaDbgpCommand): TLuaDbgpPauseVerdict;
begin
  { The payload is "name=expr"; the vars layer splits, evaluates and assigns. }
  LuaDbgpPropertySet(FHook.State, FHook.CurrentFrame, ACmd.Data, Limits);
  FDebugger.SendComplete(ACmd.Name, IntToStr(ACmd.TransactionId));
  Result := ppResume;
end;

function TTyrDbgpSession.ServePropertyValue(const ACmd: TLuaDbgpCommand): TLuaDbgpPauseVerdict;
var
  SName, SValue, SType: string;
begin
  { miniEdit reads a watch value as the response root's OWN text (base64) with
    type/encoding attributes on the root - it does not parse <property>/<contents>
    children here. See TdbgpCustomGetWatch.DoExecute in miniEdit
    source/lib/dbgpServers.pas. So emit path-1: type + encoding="base64" on the
    root, the base64 value as the root's text. }
  ACmd.GetOption('n', SName);
  if LuaDbgpLookupValue(FHook.State, FHook.CurrentFrame, SName, Limits, SValue, SType) then
    FDebugger.SendResponse(ACmd.Name, IntToStr(ACmd.TransactionId), '',
      'type="' + SType + '" encoding="base64"', LuaDbgpBase64(SValue))
  else
    FDebugger.SendResponse(ACmd.Name, IntToStr(ACmd.TransactionId), '', '', '');
  Result := ppResume;
end;

function TTyrDbgpSession.ServeEval(const ACmd: TLuaDbgpCommand): TLuaDbgpPauseVerdict;
var
  SValue, SType: string;
begin
  { ACmd.Data carries "echo <expr>"; LuaDbgpEvalValue strips the echo prefix and
    evaluates it. Same path-1 shape as property_value so the result is readable
    text (miniEdit's eval DoExecute is empty, but keep the response valid). }
  if LuaDbgpEvalValue(FHook.State, ACmd.Data, Limits, SValue, SType) then
    FDebugger.SendResponse(ACmd.Name, IntToStr(ACmd.TransactionId), '',
      'type="' + SType + '" encoding="base64"', LuaDbgpBase64(SValue))
  else
    FDebugger.SendResponse(ACmd.Name, IntToStr(ACmd.TransactionId), '', '', '');
  Result := ppResume;
end;

function TTyrDbgpSession.ServeCommand(const ACmd: TLuaDbgpCommand): TLuaDbgpPauseVerdict;
begin
  Result := ppResume;
  if SameText(ACmd.Name, 'feature_set') then
    FDebugger.HandleFeatureSet(ACmd)
  else if SameText(ACmd.Name, 'feature_get') then
    FDebugger.HandleFeatureGet(ACmd)
  else if SameText(ACmd.Name, 'breakpoint_set') then
    Result := ServeBreakpointSet(ACmd)
  else if SameText(ACmd.Name, 'breakpoint_remove') then
    Result := ServeBreakpointRemove(ACmd)
  else if SameText(ACmd.Name, 'run') then
    Result := ServeRun(ACmd)
  else if SameText(ACmd.Name, 'step_into') then
    Result := ServeStep(ACmd, skInto)
  else if SameText(ACmd.Name, 'step_over') then
    Result := ServeStep(ACmd, skOver)
  else if SameText(ACmd.Name, 'step_out') then
    Result := ServeStep(ACmd, skOut)
  else if SameText(ACmd.Name, 'stop') then
    Result := ServeStop(ACmd)
  else if SameText(ACmd.Name, 'detach') then
    Result := ServeDetach(ACmd)
  else if SameText(ACmd.Name, 'stack_get') then
    Result := ServeStackGet(ACmd)
  else if SameText(ACmd.Name, 'context_get') then
    Result := ServeContextGet(ACmd)
  else if SameText(ACmd.Name, 'property_get') then
    Result := ServePropertyGet(ACmd)
  else if SameText(ACmd.Name, 'property_set') then
    Result := ServePropertySet(ACmd)
  else if SameText(ACmd.Name, 'property_value') then
    Result := ServePropertyValue(ACmd)
  else if SameText(ACmd.Name, 'eval') then
    Result := ServeEval(ACmd)
  else
  begin
    FDebugger.SendResponse(ACmd.Name, IntToStr(ACmd.TransactionId), 'error', '', '');
    Result := ppResume;
  end;
end;

function TTyrDbgpSession.GetDebuggerStopped: Boolean;
begin
  Result := TInterlocked.Add(FDebuggerStopped, 0) <> 0;
end;

procedure TTyrDbgpSession.Pause(AContext: Pointer;
  const ALocation: TLuaDbgpLocation; out AVerdict: TLuaDbgpPauseVerdict);
var
  Cmd: TLuaDbgpCommand;
begin
  { Publish the stop to the engine's main loop before any socket work. The
    script thread is about to block here until the editor resumes it. }
  TInterlocked.Exchange(FDebuggerStopped, 1);
  AVerdict := ppResume;
  //AContext/ALocation are unused: the hook already resolved the frame into
  //FHook.CurrentFrame, and the session is its own context.
  { No unsolicited <stop> notification here. miniEdit's queue model reads
    exactly one two-chunk message per command (run, property_value, stack_get,
    ...) and never consumes a <stop>: TdbgpRun.DoExecute is empty and
    ReadRespond treats whatever second chunk arrives as that command's answer.
    An extra <stop> would shift every later response by one message, so run and
    step are answered by ServeRun/ServeStep alone and the editor stays in step. }
  { Read one editor command and serve it. The transport waits out idle read
    timeouts, so ReadCommand only returns False when the editor really
    disconnected; that falls through to ppRun below and lets the script run on. }
  while FDebugger.ReadCommand(Cmd) do
  begin
    try
      AVerdict := ServeCommand(Cmd);
    finally
      Cmd.Free;
    end;
    if AVerdict <> ppResume then
    begin
      TInterlocked.Exchange(FDebuggerStopped, 0);
      Exit;
    end;
  end;
  { Transport closed while stopped: let the script run on unimpeded. }
  TInterlocked.Exchange(FDebuggerStopped, 0);
  AVerdict := ppRun;
end;

end.