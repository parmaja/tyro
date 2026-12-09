unit TyroSprites;
{$IFDEF FPC}
{$mode delphi}
{$ENDIF}
{$H+}{$M+}

interface

uses
  Classes, SysUtils, SyncObjs, Generics.Collections,
  mnClasses,
  RayLib, RayClasses,
  TyroScripts, TyroClasses, SpriteAtlas;

const
  cSpriteInvalid: Integer = 0;

type
  { Physics kind of a sprite body }
  TSpriteKind = (
    skDynamic,
    skKinematic,
    skStatic
  );

  { Snapshot of everything TPhysics needs to build/sync a body for one sprite }
  TSpritePhysicsState = record
    Collides: Boolean;
    Kind: TSpriteKind;
    X: single;
    Y: single;
    Angle: single;
    Scale: single;
    Width: single;   // texture width * scale
    Height: single;  // texture height * scale
    Mass: single;
    Friction: single;
    Bouncy: single;
    Radius: single;
    // Sensor bodies only report touches, never push; Group/Category/Mask
    // mirror chipmunk's cpShapeFilter (see TSprites.SetSensor).
    Sensor: Boolean;
    Group: Cardinal;
    Category: Cardinal;
    Mask: Cardinal;
    VX: single;      // velocity, px/s (dynamic bodies; set by script or written back)
    VY: single;
  end;

  { Per-sprite script hook (implemented by TyroLua; run on the main thread) }
  ISpriteScript = interface(ITyroUpdate)
    procedure OnCollide(AOtherHandle: Integer; const AState: string);
  end;

  { TSprite }

  TSprite = class(TTyroAnimatedObject)
  public
    Texture: TTexture2D;
    FlipH: boolean;    //mirror the texture horizontally (right-facing art from a left-facing sheet)
    FlipV: boolean;    //mirror the texture vertically
    Collides: boolean;
    Kind: TSpriteKind;
    Mass: single;
    Friction: single;
    Bouncy: single;
    Radius: single;
    // Sensor: report touches without pushing. Group/Category/Mask: the
    // cpShapeFilter parts - shapes sharing a non-zero Group never touch,
    // and two shapes touch only when each Category bit lives in the
    // other's Mask (both default to "everything").
    Sensor: boolean;
    Group: Cardinal;
    Category: Cardinal;
    Mask: Cardinal;
    VX: single;      // linear velocity in px/s (applied to a dynamic body each step)
    VY: single;
    Script: ISpriteScript;
    // Animation state: when the sprite was loaded from an Aseprite file that
    // has more than one frame, AnimFrames holds one texture per frame and
    // Texture is swapped to the current frame by UpdateAnims / SetAnimFrame.
    AnimFrames: array of TTexture2D;
    AnimFrameMs: array of Integer;  // per-frame duration in ms (from the file)
    FrameCount: Integer;            // 0 = not animated (single image)
    AnimFrame: Integer;             // current frame index
    AnimTime: Single;               // seconds spent on the current frame
    AnimSpeed: Single;              // frames-per-second override; 0 = file durations
    Looping: Boolean;
    // Named animations from the file (meta.tyro.actions in a .sprite). Empty
    // for plain sheets; ActionIndex is -1 while the whole frame list plays.
    Actions: TSpriteAtlasActions;
    ActionIndex: Integer;
    // Play order: texture indices, either 0..FrameCount-1 or the frames of the
    // selected action. AnimPos is the position in this list.
    AnimSeq: array of Integer;
    AnimPos: Integer;
    Shader: TShader;
    ShaderName: string;
    ShaderTimeLoc: Integer;
    ShaderResLoc: Integer;
    ShaderValueLoc: Integer;
    ShaderValue: Single;
    constructor Create(AHandle: Integer; ATexture: TTexture2D; const AName: string);
    destructor Destroy; override;
  end;

  { TSpriteShaderEntry }

  TSpriteShaderEntry = class
  public
    Shader: TShader;
    TimeLoc: Integer;
    ResLoc: Integer;
    ValueLoc: Integer;
    destructor Destroy; override;
  end;

  { TSpriteStore }

  TSprites = class(TObject)
  private
    FLock: TmnCriticalSection;
    FItems: TDictionary<Integer, TSprite>;
    FShaders: TObjectDictionary<string, TSpriteShaderEntry>;
    FNextHandle: Integer;
    function GetCount: integer;
    function GetItems(Index: Integer): TSprite;
    function AcquireShader(const AShaderName: string): TSpriteShaderEntry;
    // Unloads the GPU textures owned by a sprite (its animation frames and, if
    // distinct, its single frame texture) and resets the sprite to unloaded.
    procedure FreeSpriteFrames(ASprite: TSprite);
  public
    constructor Create;
    destructor Destroy; override;
    //* Free every sprite: the GPU textures it owns are unloaded and the store is
    //* empty again (an engine rerun does this to leave no sprite of the finished
    //* run behind). Handles are not reused, so a handle a script still holds can
    //* never address a sprite of a later run.
    procedure Clear;
    //* Free one sprite now: its GPU textures are unloaded and it leaves the
    //* store (sprite:free()). Like Clear the textures go only on the main
    //* thread, so scripts call this through TFreeSpriteObject. The handle is
    //* never reused, so a stale Lua table or physics body simply stops
    //* resolving. Returns False for an unknown handle.
    function Remove(Handle: integer): boolean;
    // Add a loaded texture to the store, returns a handle
    function Add(ATexture: TTexture2D; const AName: string = ''): integer;
    // Add a texture-less sprite (script-only markers, etc.), returns a handle
    function AddEmpty(const AName: string = ''): integer;
    // Replace the texture of an existing sprite in place, returns success
    function SetTexture(Handle: integer; ATexture: TTexture2D): boolean;
    function FindByName(const AName: string): integer;

    function GetTexture(Handle: integer): TTexture2D;
    procedure SetPosition(Handle: integer; X, Y: single);
    //Set one position component ("bg.x = v" / "bg.y = v"): the other axis is
    //read under the same lock, so a write is one lock round-trip, not three.
    procedure SetPositionComponent(Handle: integer; IsX: Boolean; Value: single);
    procedure SetAngle(Handle: integer; Angle: single);
    procedure SetScale(Handle: integer; Scale: single);
    procedure SetVisible(Handle: integer; AVisible: boolean);
    procedure SetFlipH(Handle: integer; AFlip: boolean);
    procedure SetFlipV(Handle: integer; AFlip: boolean);
    //Visual style: the tint multiplies the texture (alpha included, so a tint
    //with alpha < 255 fades the sprite); the layer picks the draw order.
    procedure SetTint(Handle: integer; ATint: TColor);
    procedure SetAlpha(Handle: integer; AAlpha: Integer);
    procedure SetLayer(Handle: integer; ALayer: Integer);
    procedure SetShader(Handle: integer; const AShaderName: string);
    function GetShader(Handle: integer): string;
    procedure SetShaderValue(Handle: integer; AValue: single);
    function GetShaderValue(Handle: integer): single;
    function GetX(Handle: integer): single;
    function GetY(Handle: integer): single;
    function GetAngle(Handle: integer): single;
    function GetScale(Handle: integer): single;
    function GetVisible(Handle: integer): boolean;
    function GetFlipH(Handle: integer): boolean;
    function GetFlipV(Handle: integer): boolean;
    function GetTint(Handle: integer): TColor;
    function GetAlpha(Handle: integer): Integer;
    function GetLayer(Handle: integer): Integer;
    function GetWidth(Handle: integer): integer;
    function GetHeight(Handle: integer): integer;
    function GetName(Handle: integer): string;
    procedure SetName(Handle: integer; const AName: string);

    // Animation: installs a set of frames (one texture per animation frame)
    // onto a sprite, replacing whatever texture/frames it had. The textures
    // become owned by the sprite; do not free them afterwards.
    function InstallFrames(Handle: integer; const AFrames: array of TTexture2D; const AFrameMs: array of Integer): boolean;
    // Animation: named actions read from the file (meta.tyro.actions). They
    // select a subset of the installed frames in their own play order.
    function InstallActions(Handle: integer; const AActions: TSpriteAtlasActions): boolean;
    // Selects an action by name and rewinds it to its first frame. Returns
    // False (and leaves the current action alone) when the name is unknown.
    function SetAction(Handle: integer; const AName: string): boolean;
    function GetActionName(Handle: integer): string;
    function GetActionCount(Handle: integer): integer;
    // Number of frames in the current action (or the whole list when none).
    function GetActionFrameCount(Handle: integer): integer;
    // Rewinds the current sequence (the action, or the whole frame list) to
    // its first frame without changing the playing state.
    procedure RestartAnim(Handle: integer);
    procedure SetAnimFrame(Handle: integer; AFrame: integer);
    function GetAnimFrame(Handle: integer): integer;
    function GetFrameCount(Handle: integer): integer;
    function GetFrameMs(Handle: integer; AFrame: integer): integer;
    procedure SetAnimSpeed(Handle: integer; AFPS: single);
    function GetAnimSpeed(Handle: integer): single;
    procedure SetPlaying(Handle: integer; APlaying: boolean);
    function GetPlaying(Handle: integer): boolean;
    procedure SetLooping(Handle: integer; ALooping: boolean);
    function GetLooping(Handle: integer): boolean;
    // Advances all playing animations by DT seconds and swaps each sprite's
    // Texture to the current frame (called every frame on the main thread).
    procedure UpdateAnims(DT: single);

    // Physics configuration (safely callable from the script thread)
    procedure SetCollide(Handle: integer; ACollide: boolean);
    procedure SetKind(Handle: integer; AKind: TSpriteKind);
    procedure SetMass(Handle: integer; AMass: single);
    procedure SetFriction(Handle: integer; AFriction: single);
    procedure SetBouncy(Handle: integer; ABouncy: single);
    procedure SetRadius(Handle: integer; ARadius: single);
    // Sensor/filter knobs (see TSprite): read back what the last step was
    // given, exactly like the other physics setters.
    procedure SetSensor(Handle: integer; ASensor: boolean);
    procedure SetGroup(Handle: integer; AGroup: Cardinal);
    procedure SetCategory(Handle: integer; ACategory: Cardinal);
    procedure SetMask(Handle: integer; AMask: Cardinal);
    // Velocity of a dynamic body in px/s. A script write sets the body velocity
    // for the next physics step; after each step TPhysics writes the simulated
    // velocity back here, so a plain read reports the current motion.
    procedure SetVelocity(Handle: integer; AVelocityX, AVelocityY: single);
    function GetVelocityX(Handle: integer): single;
    function GetVelocityY(Handle: integer): single;
    function GetCollide(Handle: integer): boolean;
    function GetKind(Handle: integer): TSpriteKind;
    function GetMass(Handle: integer): single;
    function GetFriction(Handle: integer): single;
    function GetBouncy(Handle: integer): single;
    function GetRadius(Handle: integer): single;
    function GetSensor(Handle: integer): boolean;
    function GetGroup(Handle: integer): Cardinal;
    function GetCategory(Handle: integer): Cardinal;
    function GetMask(Handle: integer): Cardinal;

    // Collects handles of colliding sprites (used by TPhysics before stepping)
    procedure GetCollideList(var AHandles: TArray<Integer>);
    function GetPhysicsState(Handle: integer; out AState: TSpritePhysicsState): boolean;

    // Per-sprite Lua script (safe from any thread; callbacks fire on the main thread)
    procedure SetScript(Handle: integer; AScript: ISpriteScript);
    function GetScript(Handle: integer): ISpriteScript;
    function HasScript(Handle: integer): boolean;

    // Update all scripted sprites (called on the main thread after physics step)
    procedure UpdateScripts;

    // True when a sprite sits on the top band (layer >= cLayerTop3D), so the
    // caller can skip the second draw pass on a world that never opts in.
    function HasTop: boolean;
    // Draw all valid sprites (called in the engine's draw loop). ABelow3D
    // picks the side of the 3D pass (see cLayerTop3D): True (the default)
    // draws the sprites that ride under the models - the whole 2D world as
    // ever - and False draws only the top band, the sprites that opt to sit
    // over them.
    procedure Draw(ABelow3D: boolean = True);
    // Dispatch on_draw() for visible scripted sprites (called after the
    // legacy Graphic layer is blitted, so script overlays stay on top)
    procedure DrawScripts;
    // Draw a single sprite (queued from Lua)
    procedure DrawSprite(Handle: integer; ACanvas: TTyroCanvas; AX, AY: single; AAngle: single; AScale: single; ATint: TColor);
    property Count: integer read GetCount;
    property Items[Index: Integer]: TSprite read GetItems; default;
  end;

  { TCreateSpriteObject }

  { Creates a texture-less sprite on the main thread and returns its handle. }
  TCreateSpriteObject = class(TQueueObject)
  private
    FName: string;
    FHandleResult: integer;
  public
    constructor Create(const AName: string);
    procedure DoExecute; override;
    property HandleResult: integer read FHandleResult;
  end;

  { TFreeSpriteObject }

  { Frees one sprite (sprite:free) on the main thread, where its GPU textures
    can be unloaded. The script thread waits (Run synchronizes), so after the
    call the sprite is really gone: drawing, lookups and the script hooks all
    stop at once. TPhysics drops the body on the next step. }
  TFreeSpriteObject = class(TQueueObject)
  private
    FHandle: integer;
    FRemoved: boolean;
  public
    constructor Create(AHandle: integer);
    procedure DoExecute; override;
    property Removed: boolean read FRemoved;
  end;

  { TPuffSpriteObject }

  { Builds engine-generated puff sprites on the main thread. Soft mode (the
    classic arcade cloud trick): solid core with a feathered, lumpy rim -
    stacking a few of these fuses them into a fluffy mass with no hard
    silhouette anywhere. Hard mode (the BLOB flag): the same lumpy, wobbled
    rim but alpha cuts off within a couple of pixels at the coast, giving an
    organic silhouette with a crisp edge - islands, rocks and hard decor that
    must not look fluffy. A COUNT of sprites is built in ONE round-trip: a
    sky full of clouds otherwise stalls the script thread on a frame wait for
    every single sprite. }
  TPuffSpriteObject = class(TQueueObject)
  private
    FName: string;
    FSize: integer;
    FCount: integer;
    FHard: boolean;
    FHandles: TArray<integer>;
  protected
    procedure DoExecute; override;
  public
    constructor Create(const AName: string; ASize, ACount: integer; AHard: boolean = False);
    property Handles: TArray<integer> read FHandles;
  end;

  { TLoadSpriteObject }

  TLoadSpriteObject = class(TQueueObject)
  private
    FFileName: string;
    FName: string;
    FExistingHandle: integer;
    FHandleResult: integer;
  protected
    procedure DoExecute; override;
  public
    constructor Create(AFileName: string; const AName: string; AExistingHandle: integer = 0);
    destructor Destroy; override;
    property FileName: string read FFileName;
    property Name: string read FName;
    property HandleResult: integer read FHandleResult;
  end;

  { TCreateImageObject }

  { Makes the render texture of a paint sheet (images.new) on the Engine
    thread, where GL calls belong, and registers it with Engine.Images so the
    engine can unload it while the context is still alive. The script thread
    that asked for it waits (Run synchronizes) and takes the canvas back. }
  TCreateImageObject = class(TQueueObject)
  private
    FWidth: integer;
    FHeight: integer;
    FCanvas: TTyroTextureCanvas;
  protected
    procedure DoExecute; override;
  public
    constructor Create(AWidth, AHeight: integer);
    property Canvas: TTyroTextureCanvas read FCanvas;
  end;

  { TSpriteImageObject }

  { Bakes a paint sheet into a sprite. It is a TDrawObject so the queue binds
    and flushes the sheet's own texture around DoExecute, which then downloads
    the sheet's pixels whole (LoadImageFromTexture keeps true alpha; the screen
    readback cannot). Those pixels are copied into a fresh texture owned by the
    sprite store (SetTexture/Add), so the sheet survives and can dress more
    sprites, or be redrawn and baked again. }
  TSpriteImageObject = class(TDrawObject)
  private
    FName: string;
    FHandle: integer;
    FHandleResult: integer;
  protected
    procedure DoExecute; override;
  public
    constructor Create(ASheet: TTyroCanvas; const AName: string;
      AHandle: integer);
    property HandleResult: integer read FHandleResult;
  end;

  { TImageSaveObject }

  { Writes one paint sheet out as a PNG file (images.save). Like
    TSpriteImageObject it is a TDrawObject, so the queue binds the sheet and
    its draw calls have landed before the pixels are downloaded. }
  TImageSaveObject = class(TDrawObject)
  private
    FFileName: string;
  protected
    procedure DoExecute; override;
  public
    constructor Create(ASheet: TTyroCanvas; const AFileName: string);
  end;

  { One frame cut out of a paint sheet for images.savesprite. }
  TSheetFrame = record
    Name: string;
    X, Y, W, H: integer;
    DurationMs: integer;
  end;
  TSheetFrameArray = array of TSheetFrame;

  { TSaveSpriteObject }

  { Bakes a paint sheet into a .sprite atlas: the sheet's pixels are read
    back once, every frame rectangle is cropped out of them, and the pieces
    are packed with SaveSpriteAtlas (one PNG plus its JSON descriptor, in a
    ZIP). Frames come from the single sheet this object carries. }
  TSaveSpriteObject = class(TDrawObject)
  private
    FFileName: string;
    FImageName: string;
    FFrames: TSheetFrameArray;
  protected
    procedure DoExecute; override;
  public
    constructor Create(ASheet: TTyroCanvas; const AFileName, AImageName: string;
      const AFrames: array of TSheetFrame);
  end;

  //* Downloads a paint sheet's pixels as an RGBA8 CPU image (flipped
  // top-down, straight alpha restored). The caller owns the image and must
  // UnloadImage() it; Data = nil means the readback failed. The sheet is
  // left bound for drawing again, so the queue pass can continue on it.
  function SheetToImage(ASheet: TTyroCanvas): TImage;

  { TDrawSpriteObject }

  {TDrawSpriteObject = class(TDrawObject)
  private
    FSpriteStore: TSprites;
    FHandle: integer;
    fX, fY: single;
    fAngle: single;
    fScale: single;
    fTint: TColor;
  public
    constructor Create(ASpriteStore: TSprites; AHandle: integer; AX, AY: single; ACanvas: TTyroCanvas; AAngle: single; AScale: single; ATint: TColor);
    procedure DoExecute; override;
  end;}

implementation

uses
  TyroEngines, Aseprites;

//A fresh magenta/black checker for a sprite whose file is missing. Unlike
//ImageStore's cached copy this one is owned by the sprite that receives it.
function MissingSpriteTexture: TTexture2D;
var
  Img: TImage;
begin
  Result := Default(TTexture2D);
  Img := RayLib.GenImageChecked(32, 32, 4, 4,
    TColor.CreateRGBA($FFFF00FF), TColor.CreateRGBA($FF000000));
  if RayLib.IsImageValid(Img) then
  begin
    Result := RayLib.LoadTextureFromImage(Img);
    RayLib.UnloadImage(Img);
    if not RayLib.IsTextureValid(Result) then
      Result := Default(TTexture2D);
  end;
end;

{ TSprite }

constructor TSprite.Create(AHandle: Integer; ATexture: TTexture2D; const AName: string);
begin
  inherited Create(AHandle, AName);
  //New sprites start hidden: a script shows one with show()/visible = true once
  //its texture is in place, so a half-built sprite never flashes on screen.
  Visible := False;
  Texture := ATexture;
  FlipH := False;
  FlipV := False;
  Collides := False;
  Kind := skDynamic;
  Mass := 1.0;
  Friction := 0.5;
  Bouncy := 0.0;
  Radius := 0.0;
  Sensor := False;
  Group := 0;
  Category := $FFFFFFFF;
  Mask := $FFFFFFFF;
  VX := 0.0;
  VY := 0.0;
  Script := nil;
  AnimFrames := nil;
  AnimFrameMs := nil;
  FrameCount := 0;
  AnimFrame := 0;
  AnimTime := 0;
  AnimSpeed := 0;
  Actions := nil;
  ActionIndex := -1;
  AnimSeq := nil;
  AnimPos := 0;
  Looping := True;
  Shader := Default(TShader);
  ShaderName := '';
  ShaderTimeLoc := -1;
  ShaderResLoc := -1;
  ShaderValueLoc := -1;
  ShaderValue := 1.0;
end;

destructor TSprite.Destroy;
begin
  Script := nil;
  inherited;
end;

{ TSpriteShaderEntry }

destructor TSpriteShaderEntry.Destroy;
begin
  if (Shader.ID <> 0) and RayLib.IsShaderValid(Shader) then
    RayLib.UnloadShader(Shader);
  inherited;
end;

{ TSprites }

constructor TSprites.Create;
begin
  inherited Create;
  FLock := TmnCriticalSection.Create;
  FItems := TDictionary<Integer, TSprite>.Create;
  FShaders := TObjectDictionary<string, TSpriteShaderEntry>.Create([doOwnsValues]);
  FNextHandle := 1;
end;

destructor TSprites.Destroy;
begin
  Clear;
  FShaders.Free;
  FItems.Free;
  FLock.Free;
  inherited;
end;

procedure TSprites.Clear;
var
  Sprite: TSprite;
begin
  //The dictionary is emptied after the walk, not while iterating it. Frames go
  //first: they are the sprite's own GPU textures.
  FLock.Enter;
  try
    FShaders.Clear;
    for Sprite in FItems.Values do
    begin
      FreeSpriteFrames(Sprite);
      Sprite.Free;
    end;
    FItems.Clear;
  finally
    FLock.Leave;
  end;
end;

function TSprites.Remove(Handle: integer): boolean;
var
  Sprite: TSprite;
begin
  Result := False;
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
    begin
      FreeSpriteFrames(Sprite);
      FItems.Remove(Handle);
      Sprite.Free; //drops the script hook with the object
      Result := True;
    end;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetCount: integer;
begin
  Result := FItems.Count;
end;

function TSprites.GetItems(Index: Integer): TSprite;
begin
  Result := FItems[Index];
end;

function TSprites.GetName(Handle: integer): string;
var
  Sprite: TSprite;
begin
  Result := '';
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.Name;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetName(Handle: integer; const AName: string);
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Sprite.Name := AName;
  finally
    FLock.Leave;
  end;
end;

{ Animation helpers }

procedure TSprites.FreeSpriteFrames(ASprite: TSprite);
var
  Unloaded: TList<Cardinal>;
  I: Integer;
begin
  if ASprite = nil then
    Exit;
  Unloaded := TList<Cardinal>.Create;
  try
    for I := 0 to Length(ASprite.AnimFrames) - 1 do
      if (ASprite.AnimFrames[I].id > 0) and (Unloaded.IndexOf(ASprite.AnimFrames[I].id) < 0) then
      begin
        Unloaded.Add(ASprite.AnimFrames[I].id);
        RayLib.UnloadTexture(ASprite.AnimFrames[I]);
      end;
    if (ASprite.Texture.id > 0) and (Unloaded.IndexOf(ASprite.Texture.id) < 0) then
      RayLib.UnloadTexture(ASprite.Texture);
    ASprite.AnimFrames := nil;
    ASprite.AnimFrameMs := nil;
    ASprite.FrameCount := 0;
    ASprite.AnimFrame := 0;
    ASprite.AnimTime := 0;
    ASprite.Playing := False;
    ASprite.Texture := Default(TTexture2D);
  finally
    Unloaded.Free;
  end;
end;

function TSprites.InstallFrames(Handle: integer; const AFrames: array of TTexture2D; const AFrameMs: array of Integer): boolean;
var
  Sprite: TSprite;
  I: Integer;
  aMs: Integer;
begin
  Result := False;
  FLock.Enter;
  try
    if not FItems.TryGetValue(Handle, Sprite) then
      Exit;
    if Length(AFrames) <= 0 then
      Exit;
    FreeSpriteFrames(Sprite);
    SetLength(Sprite.AnimFrames, Length(AFrames));
    SetLength(Sprite.AnimFrameMs, Length(AFrames));
    for I := 0 to Length(AFrames) - 1 do
    begin
      Sprite.AnimFrames[I] := AFrames[I];
      if I < Length(AFrameMs) then
        aMs := AFrameMs[I]
      else
        aMs := 100;
      if aMs < 1 then
        aMs := 100;
      Sprite.AnimFrameMs[I] := aMs;
    end;
    Sprite.FrameCount := Length(AFrames);
    Sprite.AnimFrame := 0;
    Sprite.AnimTime := 0;
    Sprite.Playing := False;
    Sprite.Looping := True;
    Sprite.ActionIndex := -1;
    Sprite.AnimPos := 0;
    SetLength(Sprite.AnimSeq, Sprite.FrameCount);
    for I := 0 to Sprite.FrameCount - 1 do
      Sprite.AnimSeq[I] := I;
    Sprite.Texture := Sprite.AnimFrames[0];
    Result := True;
  finally
    FLock.Leave;
  end;
end;

function TSprites.InstallActions(Handle: integer; const AActions: TSpriteAtlasActions): boolean;
var
  Sprite: TSprite;
begin
  Result := False;
  FLock.Enter;
  try
    if not FItems.TryGetValue(Handle, Sprite) then
      Exit;
    Sprite.Actions := AActions;
    Sprite.ActionIndex := -1;
    Result := True;
  finally
    FLock.Leave;
  end;
end;

function TSprites.SetAction(Handle: integer; const AName: string): boolean;
var
  Sprite: TSprite;
  I, Idx, aFrame: Integer;
begin
  Result := False;
  FLock.Enter;
  try
    if not FItems.TryGetValue(Handle, Sprite) then
      Exit;
    if Sprite.FrameCount <= 0 then
      Exit;
    Idx := -1;
    for I := 0 to High(Sprite.Actions) do
      if SameText(Sprite.Actions[I].Name, AName) then
      begin
        Idx := I;
        Break;
      end;
    if Idx < 0 then
      Exit;
    SetLength(Sprite.AnimSeq, Length(Sprite.Actions[Idx].Frames));
    for I := 0 to High(Sprite.Actions[Idx].Frames) do
    begin
      //A stale index (the frames were re-saved) must not read past the end.
      aFrame := Sprite.Actions[Idx].Frames[I];
      if aFrame < 0 then
        aFrame := 0;
      if aFrame >= Sprite.FrameCount then
        aFrame := Sprite.FrameCount - 1;
      Sprite.AnimSeq[I] := aFrame;
    end;
    if Length(Sprite.AnimSeq) <= 0 then
    begin
      Sprite.ActionIndex := -1;
      Exit;
    end;
    Sprite.ActionIndex := Idx;
    Sprite.AnimPos := 0;
    Sprite.AnimFrame := Sprite.AnimSeq[0];
    Sprite.AnimTime := 0;
    Sprite.Looping := Sprite.Actions[Idx].Loop;
    Sprite.Texture := Sprite.AnimFrames[Sprite.AnimFrame];
    Result := True;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetActionName(Handle: integer): string;
var
  Sprite: TSprite;
begin
  Result := '';
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      if (Sprite.ActionIndex >= 0) and (Sprite.ActionIndex < Length(Sprite.Actions)) then
        Result := Sprite.Actions[Sprite.ActionIndex].Name;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetActionCount(Handle: integer): integer;
var
  Sprite: TSprite;
begin
  Result := 0;
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Length(Sprite.Actions);
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetActionFrameCount(Handle: integer): integer;
var
  Sprite: TSprite;
begin
  Result := 0;
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Length(Sprite.AnimSeq);
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.RestartAnim(Handle: integer);
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
    begin
      if Length(Sprite.AnimSeq) <= 0 then
        Exit;
      Sprite.AnimPos := 0;
      Sprite.AnimFrame := Sprite.AnimSeq[0];
      Sprite.AnimTime := 0;
      Sprite.Texture := Sprite.AnimFrames[Sprite.AnimFrame];
    end;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetAnimFrame(Handle: integer; AFrame: integer);
var
  Sprite: TSprite;
  I: Integer;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
    begin
      if (Sprite.FrameCount > 0) and (AFrame >= 0) then
      begin
        if AFrame >= Sprite.FrameCount then
          AFrame := Sprite.FrameCount - 1;
        Sprite.AnimFrame := AFrame;
        Sprite.AnimTime := 0;
        //Keep the sequence position in step so an explicit frame jump does not
        //snap back to the old action position on the next tick.
        for I := 0 to High(Sprite.AnimSeq) do
          if Sprite.AnimSeq[I] = AFrame then
          begin
            Sprite.AnimPos := I;
            Break;
          end;
        Sprite.Texture := Sprite.AnimFrames[AFrame];
      end;
    end;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetAnimFrame(Handle: integer): integer;
var
  Sprite: TSprite;
begin
  Result := 0;
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.AnimFrame;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetFrameCount(Handle: integer): integer;
var
  Sprite: TSprite;
begin
  Result := 0;
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.FrameCount;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetFrameMs(Handle: integer; AFrame: integer): integer;
var
  Sprite: TSprite;
begin
  Result := 0;
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) and (AFrame >= 0) and (AFrame < Length(Sprite.AnimFrameMs)) then
      Result := Sprite.AnimFrameMs[AFrame];
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetAnimSpeed(Handle: integer; AFPS: single);
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Sprite.AnimSpeed := AFPS;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetAnimSpeed(Handle: integer): single;
var
  Sprite: TSprite;
begin
  Result := 0;
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.AnimSpeed;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetPlaying(Handle: integer; APlaying: boolean);
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Sprite.Playing := APlaying;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetPlaying(Handle: integer): boolean;
var
  Sprite: TSprite;
begin
  Result := False;
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.Playing;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetLooping(Handle: integer; ALooping: boolean);
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Sprite.Looping := ALooping;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetLooping(Handle: integer): boolean;
var
  Sprite: TSprite;
begin
  Result := True;
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.Looping;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.UpdateAnims(DT: single);
var
  Sprite: TSprite;
  TimePer: single;
begin
  if DT <= 0 then
    Exit;
  FLock.Enter;
  try
    //Iterate the values directly: Keys.ToArray would allocate a fresh array
    //every frame for a dictionary that does not change while we hold the lock.
    for Sprite in FItems.Values do
    begin
      if Sprite = nil then
        Continue;
      if not Sprite.Playing then
        Continue;
      if Sprite.FrameCount <= 0 then
        Continue;
      if Length(Sprite.AnimSeq) <= 0 then
        Continue;
      if (Sprite.AnimPos < 0) or (Sprite.AnimPos >= Length(Sprite.AnimSeq)) then
        Sprite.AnimPos := 0;
      Sprite.AnimFrame := Sprite.AnimSeq[Sprite.AnimPos];
      if Sprite.AnimSpeed > 0 then
        TimePer := 1 / Sprite.AnimSpeed
      else
        TimePer := Sprite.AnimFrameMs[Sprite.AnimFrame] / 1000;
      if TimePer <= 0 then
        TimePer := 0.1;
      Sprite.AnimTime := Sprite.AnimTime + DT;
      //Clamp catch-up: after a stall (pause, resize, lag) a large DT must not
      //fast-forward many animation frames in a single tick - advance at most
      //one frame and drop the excess time.
      if Sprite.AnimTime >= TimePer then
      begin
        Sprite.AnimTime := 0;
        if Sprite.AnimPos + 1 < Length(Sprite.AnimSeq) then
          Inc(Sprite.AnimPos)
        else if Sprite.Looping then
          Sprite.AnimPos := 0
        else
        begin
          Sprite.AnimPos := Length(Sprite.AnimSeq) - 1;
          Sprite.Playing := False;
        end;
        Sprite.AnimFrame := Sprite.AnimSeq[Sprite.AnimPos];
      end;
      Sprite.Texture := Sprite.AnimFrames[Sprite.AnimFrame];
    end;
  finally
    FLock.Leave;
  end;
end;

function TSprites.Add(ATexture: TTexture2D; const AName: string): integer;
begin
  Result := cSpriteInvalid;
  FLock.Enter;
  try
    if (ATexture.id > 0) then
    begin
      FItems.Add(FNextHandle, TSprite.Create(FNextHandle, ATexture, AName));
      Result := FNextHandle;
      Inc(FNextHandle);
    end;
  finally
    FLock.Leave;
  end;
end;

function TSprites.AddEmpty(const AName: string): integer;
var
  EmptyTexture: TTexture2D;
begin
//  Result := cSpriteInvalid;
  EmptyTexture := Default(TTexture2D);
  FLock.Enter;
  try
    FItems.Add(FNextHandle, TSprite.Create(FNextHandle, EmptyTexture, AName));
    Result := FNextHandle;
    Inc(FNextHandle);
  finally
    FLock.Leave;
  end;
end;

function TSprites.SetTexture(Handle: integer; ATexture: TTexture2D): boolean;
var
  Sprite: TSprite;
begin
  Result := False;
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
    begin
      if (ATexture.id > 0) and (ATexture.id = Sprite.Texture.id) then
      begin
        //Re-installing the very texture this sprite already owns: freeing it
        //first would leave a dangling id (self-texture use-after-free).
        Result := True;
        Exit;
      end;
      // The store owns every installed texture, including a previous
      // non-animated one. Drop it before taking ownership of the replacement.
      FreeSpriteFrames(Sprite);
      Sprite.Texture := ATexture;
      Result := True;
    end;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetTexture(Handle: integer): TTexture2D;
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.Texture
    else
    begin
      Result.ID := 0;
      Result.Width := 0;
      Result.Height := 0;
      Result.Mipmaps := 1;
      Result.Format := 0;
    end;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetPosition(Handle: integer; X, Y: single);
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
    begin
      Sprite.X := X;
      Sprite.Y := Y;
    end;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetPositionComponent(Handle: integer; IsX: Boolean; Value: single);
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
    begin
      if IsX then
        Sprite.X := Value
      else
        Sprite.Y := Value;
    end;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetAngle(Handle: integer; Angle: single);
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Sprite.Angle := Angle;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetScale(Handle: integer; Scale: single);
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Sprite.Scale := Scale;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetVisible(Handle: integer; AVisible: boolean);
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Sprite.Visible := AVisible;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetFlipH(Handle: integer; AFlip: boolean);
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Sprite.FlipH := AFlip;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetFlipV(Handle: integer; AFlip: boolean);
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Sprite.FlipV := AFlip;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetTint(Handle: integer; ATint: TColor);
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Sprite.Tint := ATint;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetAlpha(Handle: integer; AAlpha: Integer);
var
  Sprite: TSprite;
begin
  if AAlpha < 0 then
    AAlpha := 0
  else if AAlpha > 255 then
    AAlpha := 255;
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Sprite.Tint.RGBA.Alpha := AAlpha;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetLayer(Handle: integer; ALayer: Integer);
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Sprite.Layer := ALayer;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetShader(Handle: integer; const AShaderName: string);
var
  Sprite: TSprite;
  SName: string;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
    begin
      SName := Trim(AShaderName);
      if (SName = '') or SameText(SName, 'none') then
      begin
        Sprite.Shader := Default(TShader);
        Sprite.ShaderName := '';
        Sprite.ShaderTimeLoc := -1;
        Sprite.ShaderResLoc := -1;
        Sprite.ShaderValueLoc := -1;
      end
      else
      begin
        Sprite.ShaderName := SName;
        // Invalidate compiled shader so Draw acquires it with active OpenGL context
        Sprite.Shader := Default(TShader);
        Sprite.ShaderTimeLoc := -1;
        Sprite.ShaderResLoc := -1;
        Sprite.ShaderValueLoc := -1;
      end;
    end;
  finally
    FLock.Leave;
  end;
end;

function TSprites.AcquireShader(const AShaderName: string): TSpriteShaderEntry;
var
  SName, Code, RealFile: string;
  Sh: TShader;
begin
  Result := nil;
  SName := Trim(AShaderName);
  if (SName = '') or SameText(SName, 'none') then
    Exit;

  if FShaders.TryGetValue(LowerCase(SName), Result) then
    Exit;

  Sh := Default(TShader);
  if SameText(SName, 'glow') then
  begin
    Code :=
      '#version 330' + #10 +
      'in vec2 fragTexCoord;' + #10 +
      'in vec4 fragColor;' + #10 +
      'out vec4 finalColor;' + #10 +
      'uniform sampler2D texture0;' + #10 +
      'uniform vec4 colDiffuse;' + #10 +
      'uniform float time;' + #10 +
      'uniform vec2 resolution;' + #10 +
      'uniform float value;' + #10 +
      'void main()' + #10 +
      '{' + #10 +
      '    vec2 uv = fragTexCoord;' + #10 +
      '    vec4 col = texture(texture0, uv) * fragColor * colDiffuse;' + #10 +
            '    float strength = (value > 0.0) ? value : 1.0;' + #10 +
            '    vec2 fromCenter = (uv - vec2(0.5)) * resolution;' + #10 +
            '    float dist = length(fromCenter);' + #10 +
            '    float pulse = 0.82 + 0.28 * sin(time * 5.0 - dist * 0.12);' + #10 +
            '    float orbR = min(resolution.x, resolution.y) * 0.22;' + #10 +
            '    float lightR = orbR * 2.1;' + #10 +
            '    float lightFactor = clamp((lightR - dist) / (lightR - orbR * 0.75), 0.0, 1.0);' + #10 +
            '    float lightField = pow(lightFactor, 1.5) * pulse * strength;' + #10 +
            '    vec3 lightTint = vec3(0.0, 0.90, 1.0);' + #10 +
            '    if (colDiffuse.r > colDiffuse.b * 1.3)' + #10 +
            '        lightTint = vec3(1.0, 0.22, 0.28);' + #10 +
            '    else if (colDiffuse.r > 0.7 && colDiffuse.g > 0.6)' + #10 +
            '        lightTint = vec3(1.0, 0.82, 0.15);' + #10 +
            '    if (col.a > 0.05)' + #10 +
            '    {' + #10 +
            '        vec3 coreGlow = col.rgb * (1.0 + 0.60 * pulse * strength);' + #10 +
            '        finalColor = vec4(coreGlow, col.a);' + #10 +
            '    }' + #10 +
            '    else' + #10 +
            '    {' + #10 +
            '        float alpha = lightField * 0.70;' + #10 +
            '        finalColor = vec4(lightTint * lightField, alpha);' + #10 +
            '    }' + #10 +
            '}';
    Sh := RayLib.LoadShaderFromMemory(nil, PUTF8Char(UTF8String(Code)));
  end
  else
  begin
    RealFile := Res.GuessFileName(SName, Res.WorkPath);
    if SysUtils.FileExists(RealFile) then
      Sh := RayLib.LoadShader(nil, PUTF8Char(UTF8String(RealFile)));
    if (Sh.ID = 0) or not RayLib.IsShaderValid(Sh) then
      if Assigned(OnAssetMissing) then
        OnAssetMissing('Shader not found or invalid: ' + SName +
          ' - running without this effect.');
  end;

  if (Sh.ID <> 0) and RayLib.IsShaderValid(Sh) then
  begin
    Result := TSpriteShaderEntry.Create;
    Result.Shader := Sh;
    Result.TimeLoc := RayLib.GetShaderLocation(Sh, 'time');
    Result.ResLoc := RayLib.GetShaderLocation(Sh, 'resolution');
    Result.ValueLoc := RayLib.GetShaderLocation(Sh, 'value');
    FShaders.Add(LowerCase(SName), Result);
  end;
end;

function TSprites.GetShader(Handle: integer): string;
var
  Sprite: TSprite;
begin
  Result := '';
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.ShaderName;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetShaderValue(Handle: integer; AValue: single);
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Sprite.ShaderValue := AValue;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetShaderValue(Handle: integer): single;
var
  Sprite: TSprite;
begin
  Result := 1.0;
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.ShaderValue;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetX(Handle: integer): single;
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.X
    else
      Result := 0;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetY(Handle: integer): single;
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.Y
    else
      Result := 0;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetAngle(Handle: integer): single;
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.Angle
    else
      Result := 0;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetScale(Handle: integer): single;
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.Scale
    else
      Result := 1;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetVisible(Handle: integer): boolean;
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.Visible
    else
      Result := False;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetFlipH(Handle: integer): boolean;
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.FlipH
    else
      Result := False;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetFlipV(Handle: integer): boolean;
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.FlipV
    else
      Result := False;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetTint(Handle: integer): TColor;
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.Tint
    else
      Result := clWhite;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetAlpha(Handle: integer): Integer;
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.Tint.RGBA.Alpha
    else
      Result := 255;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetLayer(Handle: integer): Integer;
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.Layer
    else
      Result := 0;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetWidth(Handle: integer): integer;
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.Texture.width
    else
      Result := 0;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetHeight(Handle: integer): integer;
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.Texture.height
    else
      Result := 0;
  finally
    FLock.Leave;
  end;
end;

{ Physics helpers }

procedure TSprites.SetCollide(Handle: integer; ACollide: boolean);
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Sprite.Collides := ACollide;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetKind(Handle: integer; AKind: TSpriteKind);
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Sprite.Kind := AKind;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetMass(Handle: integer; AMass: single);
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Sprite.Mass := AMass;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetFriction(Handle: integer; AFriction: single);
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Sprite.Friction := AFriction;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetBouncy(Handle: integer; ABouncy: single);
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Sprite.Bouncy := ABouncy;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetRadius(Handle: integer; ARadius: single);
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Sprite.Radius := ARadius;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetSensor(Handle: integer; ASensor: boolean);
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Sprite.Sensor := ASensor;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetGroup(Handle: integer; AGroup: Cardinal);
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Sprite.Group := AGroup;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetCategory(Handle: integer; ACategory: Cardinal);
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Sprite.Category := ACategory;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetMask(Handle: integer; AMask: Cardinal);
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Sprite.Mask := AMask;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetSensor(Handle: integer): boolean;
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.Sensor
    else
      Result := False;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetGroup(Handle: integer): Cardinal;
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.Group
    else
      Result := 0;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetCategory(Handle: integer): Cardinal;
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.Category
    else
      Result := $FFFFFFFF;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetMask(Handle: integer): Cardinal;
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.Mask
    else
      Result := $FFFFFFFF;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetVelocity(Handle: integer; AVelocityX, AVelocityY: single);
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
    begin
      Sprite.VX := AVelocityX;
      Sprite.VY := AVelocityY;
    end;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetVelocityX(Handle: integer): single;
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.VX
    else
      Result := 0;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetVelocityY(Handle: integer): single;
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.VY
    else
      Result := 0;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetCollide(Handle: integer): boolean;
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.Collides
    else
      Result := False;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetKind(Handle: integer): TSpriteKind;
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.Kind
    else
      Result := skDynamic;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetMass(Handle: integer): single;
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.Mass
    else
      Result := 0;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetFriction(Handle: integer): single;
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.Friction
    else
      Result := 0;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetBouncy(Handle: integer): single;
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.Bouncy
    else
      Result := 0;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetRadius(Handle: integer): single;
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.Radius
    else
      Result := 0;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.GetCollideList(var AHandles: TArray<Integer>);
var
  Sprite: TSprite;
  N: Integer;
begin
  AHandles := nil;
  FLock.Enter;
  try
    //One preallocated array filled while walking the values directly (the
    //store cannot change while we hold the lock), then trimmed to N.
    SetLength(AHandles, FItems.Count);
    N := 0;
    for Sprite in FItems.Values do
      if (Sprite <> nil) and Sprite.Collides then
      begin
        AHandles[N] := Sprite.Handle;
        Inc(N);
      end;
    SetLength(AHandles, N);
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetPhysicsState(Handle: integer; out AState: TSpritePhysicsState): boolean;
var
  Sprite: TSprite;
begin
  Result := False;
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
    begin
      AState.Collides := Sprite.Collides;
      AState.Kind := Sprite.Kind;
      AState.X := Sprite.X;
      AState.Y := Sprite.Y;
      AState.Angle := Sprite.Angle;
      AState.Scale := Sprite.Scale;
      AState.Width := Sprite.Texture.width * Sprite.Scale;
      AState.Height := Sprite.Texture.height * Sprite.Scale;
      AState.Mass := Sprite.Mass;
      AState.Friction := Sprite.Friction;
      AState.Bouncy := Sprite.Bouncy;
      AState.Radius := Sprite.Radius;
      AState.Sensor := Sprite.Sensor;
      AState.Group := Sprite.Group;
      AState.Category := Sprite.Category;
      AState.Mask := Sprite.Mask;
      AState.VX := Sprite.VX;
      AState.VY := Sprite.VY;
      Result := True;
    end;
  finally
    FLock.Leave;
  end;
end;

function TSprites.FindByName(const AName: string): integer;
var
  Sprite: TSprite;
begin
  Result := cSpriteInvalid;
  FLock.Enter;
  try
    for Sprite in FItems.Values do
      if (Sprite.Name = AName) then
      begin
        Result := Sprite.Handle;
        Exit;
      end;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.SetScript(Handle: integer; AScript: ISpriteScript);
var
  Sprite: TSprite;
begin
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Sprite.Script := AScript;
  finally
    FLock.Leave;
  end;
end;

function TSprites.GetScript(Handle: integer): ISpriteScript;
var
  Sprite: TSprite;
begin
  Result := nil;
  FLock.Enter;
  try
    if FItems.TryGetValue(Handle, Sprite) then
      Result := Sprite.Script;
  finally
    FLock.Leave;
  end;
end;

function TSprites.HasScript(Handle: integer): boolean;
begin
  Result := GetScript(Handle) <> nil;
end;

procedure TSprites.UpdateScripts;
var
  Sprite: TSprite;
  Scripts: TList<ISpriteScript>;
  I: Integer;
begin
  Scripts := TList<ISpriteScript>.Create;
  try
    FLock.Enter;
    try
      for Sprite in FItems.Values do
        if Sprite.Script <> nil then
          Scripts.Add(Sprite.Script);
    finally
      FLock.Leave;
    end;
    for I := 0 to Scripts.Count - 1 do
      Scripts[I].Update;
  finally
    Scripts.Free;
  end;
end;

//Draw order of two drawable sprites: the lower layer goes behind, and sprites
//that share a layer keep a stable order by handle so the frame never flickers
//between two arrangements.
function SpriteDrawBefore(A, B: TSprite): Boolean;
begin
  if A.Layer <> B.Layer then
    Result := A.Layer < B.Layer
  else
    Result := A.Handle < B.Handle;
end;

function TSprites.HasTop: boolean;
var
  Sprite: TSprite;
begin
  Result := False;
  FLock.Enter;
  try
    for Sprite in FItems.Values do
      if Sprite.Visible and (Sprite.Texture.id > 0)
        and (Sprite.Layer >= cLayerTop3D) then
        Exit(True);
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.Draw(ABelow3D: boolean);
var
  Sprite: TSprite;
  Order: array of TSprite;
  Count, I, J: Integer;
  Key: TSprite;
  W, H: Single;
  sx, sy, sw, sh: Single;
  Src, Dst: TRectangle;
  vTime, vVal: Single;
  vRes: TVector2;
  Entry: TSpriteShaderEntry;
begin
  FLock.Enter;
  try
    //Collect the drawable sprites on this side of the 3D pass (see
    //cLayerTop3D): the call inside Draw takes the ones that ride under the
    //models - the whole 2D world as ever - and the engine's second pass after
    //the models takes only the top band, the sprites that ride over them.
    //Then sort them by layer so a script can stack its world
    //deterministically (distant decor first, effects last).
    //The lists are tiny, so an insertion sort into one small array beats
    //allocating a comparer every frame (same trick as TParallax.Draw).
    Count := 0;
    SetLength(Order, FItems.Count);
    for Sprite in FItems.Values do
      if Sprite.Visible and (Sprite.Texture.id > 0)
        and (ABelow3D = (Sprite.Layer < cLayerTop3D)) then
      begin
        Order[Count] := Sprite;
        Inc(Count);
      end;
    for I := 1 to Count - 1 do
    begin
      Key := Order[I];
      J := I - 1;
      while (J >= 0) and SpriteDrawBefore(Key, Order[J]) do
      begin
        Order[J + 1] := Order[J];
        Dec(J);
      end;
      Order[J + 1] := Key;
    end;

    for I := 0 to Count - 1 do
    begin
      Sprite := Order[I];
      // Draw the texture centred on (X, Y) with its rotation pivot at the
      // centre, matching the physics body (whose origin is the centre) and
      // the documented "sprite.x/y = position" model.
      W := Sprite.Texture.width * Sprite.Scale;
      H := Sprite.Texture.height * Sprite.Scale;
      // FlipH/FlipV mirror the texture by reversing the source rectangle:
      // the UVs run from the far edge back to the near one (raylib renders
      // negative source dimensions as a flip).
      if Sprite.FlipH then
      begin
        sx := Sprite.Texture.width;
        sw := -Sprite.Texture.width;
      end
      else
      begin
        sx := 0;
        sw := Sprite.Texture.width;
      end;
      if Sprite.FlipV then
      begin
        sy := Sprite.Texture.height;
        sh := -Sprite.Texture.height;
      end
      else
      begin
        sy := 0;
        sh := Sprite.Texture.height;
      end;
      Src := RectangleOf(sx, sy, sw, sh);
      Dst := RectangleOf(Sprite.X, Sprite.Y, W, H);

      if (Sprite.ShaderName <> '') and ((Sprite.Shader.ID = 0) or not RayLib.IsShaderValid(Sprite.Shader)) then
      begin
        Entry := AcquireShader(Sprite.ShaderName);
        if Entry <> nil then
        begin
          Sprite.Shader := Entry.Shader;
          Sprite.ShaderTimeLoc := Entry.TimeLoc;
          Sprite.ShaderResLoc := Entry.ResLoc;
          Sprite.ShaderValueLoc := Entry.ValueLoc;
        end;
      end;

      if (Sprite.Shader.ID <> 0) and RayLib.IsShaderValid(Sprite.Shader) then
      begin
        RayLib.BeginShaderMode(Sprite.Shader);
        if Sprite.ShaderTimeLoc >= 0 then
        begin
          vTime := RayLib.GetTime();
          RayLib.SetShaderValue(Sprite.Shader, Sprite.ShaderTimeLoc, @vTime, Ord(SHADER_UNIFORM_FLOAT));
        end;
        if Sprite.ShaderResLoc >= 0 then
        begin
          vRes := Vector2Of(Sprite.Texture.width, Sprite.Texture.height);
          RayLib.SetShaderValue(Sprite.Shader, Sprite.ShaderResLoc, @vRes, Ord(SHADER_UNIFORM_VEC2));
        end;
        if Sprite.ShaderValueLoc >= 0 then
        begin
          vVal := Sprite.ShaderValue;
          RayLib.SetShaderValue(Sprite.Shader, Sprite.ShaderValueLoc, @vVal, Ord(SHADER_UNIFORM_FLOAT));
        end;
      end;

      //The tint multiplies the texture; its alpha channel fades the sprite.
      RayLib.DrawTexturePro(Sprite.Texture, Src, Dst,
        Vector2Of(W / 2, H / 2), Sprite.Angle, Sprite.Tint);

      if (Sprite.Shader.ID <> 0) and RayLib.IsShaderValid(Sprite.Shader) then
        RayLib.EndShaderMode;
    end;
  finally
    FLock.Leave;
  end;
end;

procedure TSprites.DrawScripts;
var
  Sprite: TSprite;
  Scripts: TList<ISpriteScript>;
  I: Integer;
begin
  Scripts := TList<ISpriteScript>.Create;
  try
    FLock.Enter;
    try
      for Sprite in FItems.Values do
        if Sprite.Visible and (Sprite.Script <> nil) then
          Scripts.Add(Sprite.Script);
    finally
      FLock.Leave;
    end;
    // on_draw runs after the Graphic layer blit, outside the store lock
    for I := 0 to Scripts.Count - 1 do
      Scripts[I].Draw;
  finally
    Scripts.Free;
  end;
end;

procedure TSprites.DrawSprite(Handle: integer; ACanvas: TTyroCanvas; AX, AY: single; AAngle: single; AScale: single; ATint: TColor);
var
  Sprite: TSprite;
  W, H: Single;
  Texture: TTexture2D;
  Angle: Single;
  sx, sy, sw, sh: Single;
  Src, Dst: TRectangle;
  AShader: TShader;
  ShTimeLoc, ShResLoc, ShValueLoc: Integer;
  ShVal: Single;
  vTime, vVal: Single;
  vRes: TVector2;
begin
  AShader := Default(TShader);
  ShTimeLoc := -1;
  ShResLoc := -1;
  ShValueLoc := -1;
  ShVal := 1.0;
  FLock.Enter;
  try
    if (not FItems.TryGetValue(Handle, Sprite)) then
      Exit;
    if (AX > -1) or (AY > -1) then
    begin
      Sprite.X := AX;
      Sprite.Y := AY;
    end;
    if AAngle >= 0 then
      Sprite.Angle := AAngle;
    if AScale >= 0 then
      Sprite.Scale := AScale;
    Texture := Sprite.Texture;
    AShader := Sprite.Shader;
    ShTimeLoc := Sprite.ShaderTimeLoc;
    ShResLoc := Sprite.ShaderResLoc;
    ShValueLoc := Sprite.ShaderValueLoc;
    ShVal := Sprite.ShaderValue;
    // Snapshot under the lock; the DrawTexturePro call happens outside it.
    W := Texture.width * Sprite.Scale;
    H := Texture.height * Sprite.Scale;
    // FlipH/FlipV mirror the texture via a reversed source rectangle.
    if Sprite.FlipH then
    begin
      sx := Texture.width;
      sw := -Texture.width;
    end
    else
    begin
      sx := 0;
      sw := Texture.width;
    end;
    if Sprite.FlipV then
    begin
      sy := Texture.height;
      sh := -Texture.height;
    end
    else
    begin
      sy := 0;
      sh := Texture.height;
    end;
    Src := RectangleOf(sx, sy, sw, sh);
    Dst := RectangleOf(Sprite.X, Sprite.Y, W, H);
    Angle := Sprite.Angle;
  finally
    FLock.Leave;
  end;

  if (AShader.ID <> 0) and RayLib.IsShaderValid(AShader) then
  begin
    RayLib.BeginShaderMode(AShader);
    if ShTimeLoc >= 0 then
    begin
      vTime := RayLib.GetTime();
      RayLib.SetShaderValue(AShader, ShTimeLoc, @vTime, Ord(SHADER_UNIFORM_FLOAT));
    end;
    if ShResLoc >= 0 then
    begin
      vRes := Vector2Of(Texture.width, Texture.height);
      RayLib.SetShaderValue(AShader, ShResLoc, @vRes, Ord(SHADER_UNIFORM_VEC2));
    end;
    if ShValueLoc >= 0 then
    begin
      vVal := ShVal;
      RayLib.SetShaderValue(AShader, ShValueLoc, @vVal, Ord(SHADER_UNIFORM_FLOAT));
    end;
  end;

  RayLib.DrawTexturePro(Texture, Src, Dst,
    Vector2Of(W / 2, H / 2), Angle, ATint);

  if (AShader.ID <> 0) and RayLib.IsShaderValid(AShader) then
    RayLib.EndShaderMode;
end;

{ TCreateSpriteObject }

constructor TCreateSpriteObject.Create(const AName: string);
begin
  inherited Create;
  FName := AName;
  FHandleResult := cSpriteInvalid;
  //EventNeeded;
end;

procedure TCreateSpriteObject.DoExecute;
begin
  FHandleResult := Engine.Sprites.AddEmpty(FName);
end;

{ TFreeSpriteObject }

constructor TFreeSpriteObject.Create(AHandle: integer);
begin
  inherited Create;
  FHandle := AHandle;
  FRemoved := False;
end;

procedure TFreeSpriteObject.DoExecute;
begin
  FRemoved := Engine.Sprites.Remove(FHandle);
end;

{ TPuffSpriteObject }

constructor TPuffSpriteObject.Create(const AName: string; ASize, ACount: integer;
  AHard: boolean);
begin
  inherited Create;
  FName := AName;
  FSize := ASize;
  FHard := AHard;
  if ACount < 1 then
    ACount := 1
  else if ACount > 512 then
    ACount := 512;
  FCount := ACount;
end;

procedure TPuffSpriteObject.DoExecute;
var
  Img: TImage;
  Tex: TTexture2D;
  Px: PColor;
  X, Y, I: integer;
  NX, NY, D, W, A, E: single;
  aName: string;
begin
  if FSize < 32 then
    FSize := 32
  else if FSize > 512 then
    FSize := 512;
  // GenImageColor lets raylib own the RGBA buffer; we only repaint it once,
  // then upload the same pixels once per sprite and free the image.
  Img := RayLib.GenImageColor(FSize, FSize, clBlank);
  if (Img.data = nil) or (Img.width <> FSize) then
    Exit;
  Px := PColor(Img.data);
  for Y := 0 to FSize - 1 do
  begin
    for X := 0 to FSize - 1 do
    begin
      NX := (X + 0.5) / FSize * 2 - 1;
      NY := (Y + 0.5) / FSize * 2 - 1;
      D := Sqrt(NX * NX + NY * NY);
      // Folded sine octaves wobble the rim in and out: cauliflower lumps,
      // not a ball. The core stays solid because the wobble only shifts D.
      W := Sin(NX * 3.1 + Sin(NY * 2.3) * 1.4) * 0.6 +
           Sin(NY * 3.7 + Sin(NX * 2.9) * 1.2) * 0.4;
      D := D - W * 0.10;
      if FHard then
      begin
        // Blob mode: the wobbled rim IS the coast and alpha falls off within
        // a pixel or two of it - an organic silhouette with a crisp edge, for
        // islands and decor that must never look fluffy.
        E := 4 / FSize;
        if D <= 1 - E then
          A := 1
        else if D >= 1 + E then
          A := 0
        else
        begin
          A := (1 + E - D) / (2 * E);
          A := A * A * (3 - 2 * A); // a whisker of anti-aliasing
        end;
      end
      else
      begin
        A := 1 - D;
        if A <= 0 then
          A := 0
        else if A >= 1 then
          A := 1;
        A := A * A * (3 - 2 * A); // smoothstep falloff: this is where fluff lives
      end;
      // TColor packs as r | g<<8 | b<<16 | a<<24 (little endian): white with
      // the falloff as alpha.
      Px.Value := $00FFFFFF or (Cardinal(Round(A * 255)) shl 24);
      Inc(Px);
    end;
  end;
  SetLength(FHandles, FCount);
  for I := 0 to FCount - 1 do
  begin
    Tex := RayLib.LoadTextureFromImage(Img);
    if (FName <> '') and (FCount > 1) then
      aName := FName + IntToStr(I + 1)
    else
      aName := FName;
    // The store owns every uploaded texture; one texture per sprite keeps
    // unloading simple even when dozens of identical puffs share the sky.
    if Tex.id > 0 then
      FHandles[I] := Engine.Sprites.Add(Tex, aName)
    else
      FHandles[I] := cSpriteInvalid;
  end;
  RayLib.UnloadImage(Img);
end;

{ TLoadSpriteObject }

constructor TLoadSpriteObject.Create(AFileName: string; const AName: string; AExistingHandle: integer);
begin
  inherited Create;
  FFileName := AFileName;
  FName := AName;
  FExistingHandle := AExistingHandle;
  FHandleResult := cSpriteInvalid;
end;

destructor TLoadSpriteObject.Destroy;
begin
  inherited;
end;

procedure TLoadSpriteObject.DoExecute;
var
  aTexture: TTexture2D;
  aFrames: TAseTextures;
  aFrameMs: TAseFrameDurations;
  aActions: TSpriteAtlasActions;
  aCount: Integer;
  aHandle: integer;
begin
  aTexture := Default(TTexture2D);
  aFrames := nil;
  aFrameMs := nil;
  aActions := nil;
  aCount := 0;
  if IsAsepriteFile(FFileName) then
  begin
    aCount := AsepriteLoadFrameTextures(FFileName, aFrames, aFrameMs);
    if aCount = 1 then
    begin
      //A single-frame .aseprite is a static sprite: hand its frame to the
      //single-texture path below (nil the slot so a rollback free skips it).
      aTexture := aFrames[0];
      aFrames[0] := Default(TTexture2D);
    end;
  end
  else if IsSpriteFile(FFileName) then
  begin
    //A .sprite archive (ZIP with a PNG atlas + JSON descriptor, as written by
    //TexturePacker / Phaser / PixiJS) yields one frame per atlas entry, so it
    //loads through the same animation path as Aseprite.
    aCount := SpriteLoadFrameTextures(FFileName, aFrames, aFrameMs, aActions);
    if aCount = 1 then
    begin
      aTexture := aFrames[0];
      aFrames[0] := Default(TTexture2D);
    end;
  end
  else
  begin
    aTexture := RayLib.LoadTexture(PUTF8Char(UTF8String(FFileName)));
    if not RayLib.IsTextureValid(aTexture) then
    begin
      if Assigned(OnAssetMissing) then
        OnAssetMissing('Sprite not loaded: ' + FFileName +
          ' - put the file next to your script (showing a placeholder).')
      else if IsConsole then
        WriteLn('Sprite not loaded: ' + FFileName);
      aTexture := MissingSpriteTexture;
    end;
  end;

  if aCount > 1 then
  begin
    // animated sprite: install every frame (textures become sprite-owned)
    if FExistingHandle > cSpriteInvalid then
    begin
      if Engine.Sprites.InstallFrames(FExistingHandle, aFrames, aFrameMs) then
        FHandleResult := FExistingHandle
      else
        FHandleResult := cSpriteInvalid;
    end
    else
    begin
      aHandle := Engine.Sprites.AddEmpty(FName);
      if (aHandle > cSpriteInvalid) and Engine.Sprites.InstallFrames(aHandle, aFrames, aFrameMs) then
        FHandleResult := aHandle
      else
        FHandleResult := cSpriteInvalid;
    end;
    if FHandleResult <= cSpriteInvalid then
      AsepriteFreeTextures(aFrames) // rollback the GPU uploads
    else if Length(aActions) > 0 then
      //Named actions (walk/idle/...) pick a subset of these frames; a file
      //without editor metadata simply keeps the whole list.
      Engine.Sprites.InstallActions(FHandleResult, aActions);
  end
  else if aTexture.id > 0 then
  begin
    if FExistingHandle > cSpriteInvalid then
    begin
      // materialize a texture created by Sprites.new() in place
      if Engine.Sprites.SetTexture(FExistingHandle, aTexture) then
        FHandleResult := FExistingHandle
      else
      begin
        RayLib.UnloadTexture(aTexture); //store did not take ownership
        FHandleResult := cSpriteInvalid;
      end;
    end
    else
      FHandleResult := Engine.Sprites.Add(aTexture, FName); //takes ownership
  end
  else
  begin
    if aFrames <> nil then
      AsepriteFreeTextures(aFrames); //should be empty; free defensively
    if IsConsole then
      WriteLn('Sprite not loaded: ' + FFileName);
    FHandleResult := 0;
  end;
end;

{ TCreateImageObject }

constructor TCreateImageObject.Create(AWidth, AHeight: integer);
begin
  inherited Create;
  FWidth := AWidth;
  FHeight := AHeight;
end;

//LoadRenderTexture hands over undefined GPU memory (on many drivers it reads
//back as opaque black), so the sheet is cleared to clBlank once here: until the
//script paints on it, a paint sheet must be a sheet of glass.
procedure TCreateImageObject.DoExecute;
begin
  FCanvas := TTyroTextureCanvas.Create(FWidth, FHeight);
  FCanvas.Name := 'Image';
  FCanvas.BeginDraw;
  try
    FCanvas.Clear; //FBackColor is clBlank: start as a sheet of glass
  finally
    FCanvas.EndDraw;
  end;
  Engine.Images.Add(FCanvas);
end;

{ TSpriteImageObject }

constructor TSpriteImageObject.Create(ASheet: TTyroCanvas; const AName: string;
  AHandle: integer);
begin
  inherited Create(ASheet);
  FName := AName;
  FHandle := AHandle;
end;

//raylib blends every draw with SRC_ALPHA/ONE_MINUS_SRC_ALPHA on ALL channels,
//the alpha channel included, so a shape of alpha a painted on the transparent
//sheet lands as (rgb * a/255, a*a/255): the red 128 of a test reads back as
//(115,21,28,64). A render texture must hand the sprite store ordinary straight
//alpha, so undo one round of that: a = sqrt(a*255), rgb = rgb*255/a. Empty and
//fully opaque pixels pass through untouched; a shape painted over an already
//opaque area lands a hair under 255 (200 over white gives 212, and this makes
//it 233), close enough for hand-painted sheets and invisible at these sizes.
//PByteArray (FPC's Types unit) is array[Word] of Byte, so i*4+3 walks out of
//its index range on big painted sheets and raises a range check error. The
//readback must cover any sheet up to the render texture limit, so use an
//open-sized byte array the pointer can span.
type
  PPixBytes = ^TPixBytes;
  TPixBytes = array[0..MaxInt - 1] of Byte;

//Converts the render texture's premultiplied pixels back to straight alpha.
//
//A render texture starts fully transparent, so the RGB that lands in it is
//already multiplied by the shape's coverage (raylib's RGB blend is
//SRC_ALPHA, ONE_MINUS_SRC_ALPHA). Dividing by the stored alpha undoes that,
//which is what a texture handed to LoadTextureFromImage expects.
//
//Note there is no square root here: the coverage used to decay as
//a*a + A*(1-a) because the blend applied SRC_ALPHA to the alpha channel too,
//and this function used to undo that with sqrt(A*255). TTyroTextureCanvas.
//BeginDraw now asks for a separate alpha blend, so the stored alpha is the real
//coverage and only the RGB needs un-premultiplying.
procedure UnpremultiplyAlpha(Data: PPixBytes; Count: Integer);
var
  i, A, R: Integer;
begin
  for i := 0 to Count - 1 do
  begin
    A := Data^[i*4 + 3];
    if (A = 0) or (A = 255) then
      Continue;
    R := Round(Data^[i*4] * 255 / A);
    if R > 255 then
      R := 255;
    Data^[i*4] := R;
    R := Round(Data^[i*4 + 1] * 255 / A);
    if R > 255 then
      R := 255;
    Data^[i*4 + 1] := R;
    R := Round(Data^[i*4 + 2] * 255 / A);
    if R > 255 then
      R := 255;
    Data^[i*4 + 2] := R;
  end;
end;

//Downloads a paint sheet's pixels as an RGBA8 CPU image. The sheet's draw
//batch is flushed by EndDraw and the sheet is re-bound afterwards, so the
//queue pass can keep painting on it. The caller owns the returned image.
function SheetToImage(ASheet: TTyroCanvas): TImage;
var
  Sheet: TTyroTextureCanvas;
begin
  Result := Default(TImage);
  Result.Data := nil;
  if not (ASheet is TTyroTextureCanvas) then
    Exit;
  Sheet := TTyroTextureCanvas(ASheet);
  //EndDraw flushes raylib's draw batch into the sheet's texture and detaches
  //it, which is what makes the texture safe to download; LoadImageFromTexture
  //(glGetTexImage) then copies the true RGBA out. The screen path is not
  //usable here: raylib's screen readback forces every alpha byte to 255, so
  //it cannot carry a painted sprite's transparency.
  Sheet.EndDraw;
  try
    Result := RayLib.LoadImageFromTexture(Sheet.Texture.Texture);
    if Result.Data <> nil then
    begin
      //glGetTexImage returns the rows as the texture stores them, bottom-up;
      //flip to the top-down order every sprite texture uses.
      RayLib.ImageFlipVertical(Result);
      if Result.Format <> Ord(PIXELFORMAT_UNCOMPRESSED_R8G8B8A8) then
        RayLib.ImageFormat(Result, Ord(PIXELFORMAT_UNCOMPRESSED_R8G8B8A8));
      UnpremultiplyAlpha(PPixBytes(Result.Data), Result.Width * Result.Height);
    end;
  finally
    //rebind: ProcessQueue still counts this sheet as the bound target
    Sheet.BeginDraw;
  end;
end;

procedure TSpriteImageObject.DoExecute;
var
  Img: TImage;
  Tex: TTexture2D;
begin
  FHandleResult := cSpriteInvalid;
  Img := SheetToImage(Canvas);
  if Img.Data = nil then
  begin
    if IsConsole then
      WriteLn('Sprite image: readback failed');
    Exit;
  end;
  try
    Tex := RayLib.LoadTextureFromImage(Img);
  finally
    RayLib.UnloadImage(Img);
  end;
  if Tex.ID = 0 then
  begin
    if IsConsole then
      WriteLn('Sprite image: readback failed');
    Exit;
  end;
  if FHandle > cSpriteInvalid then
  begin
    //swap the texture of an existing sprite (works repeatedly: pooled
    //sprites can change their look with it)
    if Engine.Sprites.SetTexture(FHandle, Tex) then
      FHandleResult := FHandle
    else
    begin
      RayLib.UnloadTexture(Tex); //store did not take ownership
      if IsConsole then
        WriteLn('Sprite image: handle ' + IntToStr(FHandle) + ' is gone');
    end;
  end
  else
    FHandleResult := Engine.Sprites.Add(Tex, FName); //takes ownership
end;

{ TImageSaveObject }

constructor TImageSaveObject.Create(ASheet: TTyroCanvas; const AFileName: string);
begin
  inherited Create(ASheet);
  FFileName := AFileName;
end;

procedure TImageSaveObject.DoExecute;
var
  Img: TImage;
begin
  Img := SheetToImage(Canvas);
  if Img.Data = nil then
  begin
    if IsConsole then
      WriteLn('images.save: readback failed');
    Exit;
  end;
  try
    RayLib.ExportImage(Img, PUTF8Char(UTF8String(FFileName)));
    if IsConsole and not SysUtils.FileExists(FFileName) then
      WriteLn('images.save: cannot write ' + FFileName);
  finally
    RayLib.UnloadImage(Img);
  end;
end;

{ TSaveSpriteObject }

constructor TSaveSpriteObject.Create(ASheet: TTyroCanvas; const AFileName,
  AImageName: string; const AFrames: array of TSheetFrame);
var
  I: integer;
begin
  inherited Create(ASheet);
  FFileName := AFileName;
  FImageName := AImageName;
  SetLength(FFrames, Length(AFrames));
  for I := 0 to High(AFrames) do
    FFrames[I] := AFrames[I];
end;

procedure TSaveSpriteObject.DoExecute;
var
  I: integer;
  Img: TImage;
  Rec: TRectangle;
  Writer: array of TSpriteAtlasWriteFrame;
begin
  Img := SheetToImage(Canvas);
  if Img.Data = nil then
  begin
    if IsConsole then
      WriteLn('images.savesprite: readback failed');
    Exit;
  end;
  try
    SetLength(Writer, Length(FFrames));
    for I := 0 to High(FFrames) do
    begin
      Rec := TRectangle.Create(FFrames[I].X, FFrames[I].Y,
        FFrames[I].W, FFrames[I].H);
      Writer[I].Name := FFrames[I].Name;
      Writer[I].DurationMs := FFrames[I].DurationMs;
      Writer[I].Image := RayLib.ImageFromImage(Img, Rec);
    end;
    //The write is unconditional - IsConsole only decides whether a failure is
    //reported. Gating the call itself (as this did) meant images.savesprite
    //silently wrote nothing at all when the engine ran with a window, which is
    //exactly when a script bakes assets.
    if not SaveSpriteAtlas(FFileName, Writer, FImageName) then
      if IsConsole then
        WriteLn('images.savesprite: cannot write ' + FFileName);
    for I := 0 to High(Writer) do
      RayLib.UnloadImage(Writer[I].Image);
  finally
    RayLib.UnloadImage(Img);
  end;
end;

{ TDrawSpriteObject }

{constructor TDrawSpriteObject.Create(ASpriteStore: TSprites; AHandle: integer; AX, AY: single; ACanvas: TTyroCanvas; AAngle: single; AScale: single; ATint: TColor);
begin
  inherited Create(ACanvas);
  FSpriteStore := ASpriteStore;
  fHandle := AHandle;
  fX := AX;
  fY := AY;
  fAngle := AAngle;
  fScale := AScale;
  fTint := ATint;
end;

procedure TDrawSpriteObject.DoExecute;
begin
  if not Assigned(FSpriteStore) then
    Exit;
  FSpriteStore.DrawSprite(fHandle, Canvas, fX, fY, fAngle, fScale, fTint);
end;}

end.
