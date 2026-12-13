unit TyroClasses;
{**
 *  This file is part of the "Tyro"
 *
 * @license   MIT
 *
 * @author    Zaher Dirkey 
 *
 *}

{
  TRect is Integer, Left and Right ...
  TRectangle is Single (float),  X, Width ...
}

{$ifdef FPC}
{$mode delphi}
{$H+}{$M+}
{$endif}

interface

uses
  Classes, SysUtils, Types, Character, SyncObjs, Generics.Collections,
  mnClasses, mnUtils, mnLogs, mnConfigs, mnTypes,
  RayLib, RayClasses,
  Melodies, TyroSounds;

const
  cTyroDefaultFont = 'spleen-8x16.bdf';
  clFrenchSkyBlue: TRGBAColor = (Red: $77; Green: $B5; Blue: $FE; Alpha: $FF);
  clCornflowerBlue: TRGBAColor = (Red: $5d; Green: $9f; Blue: $f9; Alpha: $FF);
  clTeal: TRGBAColor = (Red: 0; Green: 128; Blue: 128; Alpha: $FF);
  clNavy: TRGBAColor = (Red: 0; Green: 0; Blue: 128; Alpha: $FF);
  clOlive: TRGBAColor = (Red: 128; Green: 128; Blue: 0; Alpha: $FF);
  clCyan: TRGBAColor = (Red: 0; Green: 255; Blue: 255; Alpha: $FF);

  cMainMargin = 0;
  cDefaultWindowWidth = 640;
  cDefaultWindowHeight = 480;
  //OpenGL blend factors and equations, for the separate-alpha blend that keeps
  //a render texture's coverage from decaying (see TTyroTextureCanvas.BeginDraw).
  //rlgl takes the raw GL enums here, and they are stable across GL versions.
  cGLSrcAlpha = $0302;
  cGLOne = 1;
  cGLOneMinusSrcAlpha = $0303;
  cGLFuncAdd = $8006;
  //Default screen shake amplitude in pixels (used when Shake gets no power)
  cShakePower = 10;

  // Built-in post-processing shaders (GLSL 330 fragment sources).
  // All share two uniforms:
  //   value - a 0..1 effect parameter (water height, glow boundary, intensity...)
  //   area  - optional rectangle {x, y, w, h} in canvas pixels (y from the top)
  //           that restricts where the effect applies (w <= 0 = full canvas)
  cShaderPreamble =
    '#version 330' + #10 +
    'uniform vec2 resolution;' + #10 +
    'uniform float time;' + #10 +
    'uniform float value;' + #10 +
    'uniform vec4 area;' + #10 +
    'uniform sampler2D texture0;' + #10 +
    'uniform vec4 colDiffuse;' + #10 +
    'in vec2 fragTexCoord;' + #10 +
    'in vec4 fragColor;' + #10 +
    'out vec4 finalColor;' + #10;

  // Common region setup:
  //   px      canvas pixel position (y grows upward, 0 = bottom)
  //   localY  0..1 height within the area measured from its bottom (or canvas)
  //   soft    soft mask of the area rectangle (1 inside, fades on the border)
  cShaderRegion =
    'vec2 px = fragTexCoord * resolution;' + #10 +
    'float localY = fragTexCoord.y;' + #10 +
    'float soft = 1.0;' + #10 +
    'if (area.z > 0.0)' + #10 +
    '{' + #10 +
    '    vec2 d = abs(px - (area.xy + area.zw * 0.5)) - area.zw * 0.5;' + #10 +
    '    float dist = max(d.x, d.y);' + #10 +
    '    soft = 1.0 - smoothstep(0.0, 3.0, dist);' + #10 +
    '    localY = clamp((px.y - area.y) / area.w, 0.0, 1.0);' + #10 +
    '}' + #10;

  cWaterEffectShader =
    cShaderPreamble +
    'void main()' + #10 +
    '{' + #10 +
    cShaderRegion +
    '    // water fills the bottom of the canvas/area; value = water surface height' + #10 +
    '    float waterTop = clamp(value, 0.001, 1.0);' + #10 +
    '    float region = 1.0 - smoothstep(max(0.0, waterTop - 0.22), waterTop, localY);' + #10 +
    '' + #10 +
    '    // horizontal wave displacement, growing closer to the surface' + #10 +
    '    vec2 tc = fragTexCoord;' + #10 +
    '    float wave = 0.0;' + #10 +
    '    wave += sin(localY * 40.0 + time * 2.2) * 0.012;' + #10 +
    '    wave += sin(localY * 25.0 - time * 1.6) * 0.009;' + #10 +
    '    wave += sin(localY * 12.0 + time * 0.9) * 0.006;' + #10 +
    '    tc.x += wave * region * soft;' + #10 +
    '' + #10 +
    '    vec4 color = texture(texture0, tc);' + #10 +
    '' + #10 +
    '    // blue water tint over the region' + #10 +
    '    vec4 water = vec4(0.10, 0.35, 0.75, 1.0);' + #10 +
    '    color.rgb = mix(color.rgb, color.rgb * 0.5 + water.rgb * 0.6, region * 0.45 * soft);' + #10 +
    '' + #10 +
    '    // foam line around the water surface' + #10 +
    '    float band = 1.0 - smoothstep(0.0, 0.035, abs(localY - waterTop));' + #10 +
    '    float foam = (0.5 + 0.5 * sin(tc.x * 50.0 + time * 3.0)) * (0.5 + 0.5 * sin(tc.x * 31.0 - time * 2.3));' + #10 +
    '    color.rgb += vec3(0.95, 0.98, 1.0) * band * foam * 0.4 * soft;' + #10 +
    '' + #10 +
    '    finalColor = color;' + #10 +
    '}';

  cGlowEffectShader =
    cShaderPreamble +
    'void main()' + #10 +
    '{' + #10 +
    cShaderRegion +
    '    vec2 texelSize = 1.0 / resolution;' + #10 +
    '    vec4 color = texture(texture0, fragTexCoord);' + #10 +
    '' + #10 +
    '    // small blurred sample' + #10 +
    '    vec4 blur = vec4(0.0);' + #10 +
    '    blur += texture(texture0, fragTexCoord + vec2(-2.0, -2.0) * texelSize);' + #10 +
    '    blur += texture(texture0, fragTexCoord + vec2( 0.0, -2.0) * texelSize);' + #10 +
    '    blur += texture(texture0, fragTexCoord + vec2( 2.0, -2.0) * texelSize);' + #10 +
    '    blur += texture(texture0, fragTexCoord + vec2(-2.0,  0.0) * texelSize);' + #10 +
    '    blur += texture(texture0, fragTexCoord + vec2( 0.0,  0.0) * texelSize);' + #10 +
    '    blur += texture(texture0, fragTexCoord + vec2( 2.0,  0.0) * texelSize);' + #10 +
    '    blur += texture(texture0, fragTexCoord + vec2(-2.0,  2.0) * texelSize);' + #10 +
    '    blur += texture(texture0, fragTexCoord + vec2( 0.0,  2.0) * texelSize);' + #10 +
    '    blur += texture(texture0, fragTexCoord + vec2( 2.0,  2.0) * texelSize);' + #10 +
    '    blur /= 9.0;' + #10 +
    '' + #10 +
    '    // bright pixels leak light into the blur; value limits the region height' + #10 +
    '    float bright = dot(color.rgb, vec3(0.2126, 0.7152, 0.0722));' + #10 +
    '    float pulse = 0.75 + 0.25 * sin(time * 2.0);' + #10 +
    '    vec3 glow = blur.rgb * bright * bright * pulse * 1.8;' + #10 +
    '    float region = 1.0 - smoothstep(value - 0.02, value, localY);' + #10 +
    '    glow *= region * soft;' + #10 +
    '' + #10 +
    '    finalColor = vec4(color.rgb + glow, color.a);' + #10 +
    '}';

  cGrayEffectShader =
    cShaderPreamble +
    'void main()' + #10 +
    '{' + #10 +
    cShaderRegion +
    '    vec4 color = texture(texture0, fragTexCoord);' + #10 +
    '    float lum = dot(color.rgb, vec3(0.299, 0.587, 0.114));' + #10 +
    '    vec3 gray = mix(color.rgb, vec3(lum), clamp(value, 0.0, 1.0));' + #10 +
    '    finalColor = mix(color, vec4(gray, color.a), soft);' + #10 +
    '}';

  cSepiaEffectShader =
    cShaderPreamble +
    'void main()' + #10 +
    '{' + #10 +
    cShaderRegion +
    '    vec4 color = texture(texture0, fragTexCoord);' + #10 +
    '    vec3 sep = vec3(' + #10 +
    '        dot(color.rgb, vec3(0.393, 0.769, 0.189)),' + #10 +
    '        dot(color.rgb, vec3(0.349, 0.686, 0.168)),' + #10 +
    '        dot(color.rgb, vec3(0.272, 0.534, 0.131)));' + #10 +
    '    vec3 outC = mix(color.rgb, sep, clamp(value, 0.0, 1.0));' + #10 +
    '    finalColor = mix(color, vec4(outC, color.a), soft);' + #10 +
    '}';

  cInvertEffectShader =
    cShaderPreamble +
    'void main()' + #10 +
    '{' + #10 +
    cShaderRegion +
    '    vec4 color = texture(texture0, fragTexCoord);' + #10 +
    '    vec3 inv = mix(color.rgb, 1.0 - color.rgb, clamp(value, 0.0, 1.0));' + #10 +
    '    finalColor = mix(color, vec4(inv, color.a), soft);' + #10 +
    '}';

  cVignetteEffectShader =
    cShaderPreamble +
    'void main()' + #10 +
    '{' + #10 +

  cShaderRegion +
    '    vec4 color = texture(texture0, fragTexCoord);' + #10 +
    '    float dist = distance(fragTexCoord, vec2(0.5, 0.5));' + #10 +
    '    float vig = 1.0 - smoothstep(0.25, 0.75, dist) * clamp(value, 0.0, 1.0);' + #10 +
    '    vec3 dark = color.rgb * vig;' + #10 +
    '    finalColor = mix(color, vec4(dark, color.a), soft);' + #10 +
    '}';

  cPixelateEffectShader =
    cShaderPreamble +
    'void main()' + #10 +
    '{' + #10 +
    cShaderRegion +
    '    vec4 color = texture(texture0, fragTexCoord);' + #10 +
    '    float block = clamp(value, 0.002, 1.0) * 16.0;' + #10 +
    '    vec2 cells = resolution / block;' + #10 +
    '    vec2 q = floor(fragTexCoord * cells) / cells;' + #10 +
    '    finalColor = mix(color, texture(texture0, q), soft);' + #10 +
    '}';

type
  ITyroUpdate = interface
    procedure Update;
    procedure Draw;
  end;

  { TTyroObject }

  { The base of the store objects (sprites, 3D models, tilemaps, parallaxes):
    the handle the script holds, the name it can find the object back by, and
    the visible flag every draw loop respects. The store hands out handles from
    its own counter, so the object only carries the number it was born with. }
  TTyroObject = class(TObject)
  public
    Handle: Integer;
    Name: string;
    Visible: Boolean;
    constructor Create(AHandle: Integer = 0; const AName: string = ''); virtual;
  end;

const
  //Where the 2D drawables (sprites and particle bursts) cross the 3D pass: a
  //layer below this stays with the 2D world (under every model, as always),
  //and one at or above it is drawn after the models - the sprite way to ride
  //over a jet, the spark way to rain debris. The models answer with their own
  //Layer: negative sinks the whole body under the 2D world, 0 (the default)
  //keeps it on top, exactly the old order.
  cLayerTop3D = 1000;

type
  { TTyroAnimatedObject }

  { A TTyroObject the engine draws and can bring to life: the screen-pixel
    transform every 2D/3D pass reads, the tint (alpha included, so it fades),
    the layer that orders it against every other drawable (see cLayerTop3D for
    where the 3D pass cuts the line), and the play flag the store's per-frame
    animation step advances. The animation data itself (frame list, skeletal
    clips) stays with the kind that owns it. }
  TTyroAnimatedObject = class(TTyroObject)
  public
    X: Single;              // screen pixel position
    Y: Single;
    Angle: Single;          // rotation degrees, clockwise on screen
    Scale: Single;
    Tint: TColor;           // multiplied colour, alpha included: tint and fade
    Layer: Integer;         // draw order: lower layers are drawn first (behind), 0 = default
    Playing: Boolean;       // true while the animation advances each frame
    constructor Create(AHandle: Integer = 0; const AName: string = ''); override;
  end;

  TTyroCanvas = class;

  { TTyroImageStore }

  // Texture cache behind x.image(): a HUD paints the same file every frame, so
  // the picture is read once and kept on the GPU. Files are resolved and loaded
  // while the draw queue drains, which runs on the main thread - the same place
  // every other raylib texture is uploaded - so the dictionary needs no lock.
  // A name that could not be read stays in the store with an empty texture: a
  // missing file is then looked up (and reported) once, not every frame.
  TTyroImageStore = class
  private
    FItems: TDictionary<string, TTexture2D>;
  public
    constructor Create;
    destructor Destroy; override;
    function Texture(const AFileName: string): TTexture2D;
    //A texture for one rectangle of a file, with its alpha replaced by the
    //greyscale of AMask (see DrawImageMasked). Built once and cached under the
    //two rects, so a masked atlas pays the per-pixel work once, not per frame.
    function MaskedTexture(const AFileName: string; const ARect, AMask: TRect): TTexture2D;
    //Unloads every cached texture; the engine calls it while the GL context is
    //still alive (see TTyroEngine.Destroy).
    procedure Clear;
  end;

  { TTyroCanvas }

  TTyroEffect = (fxNone, fxWater, fxGlow, fxGray, fxSepia, fxInvert, fxVignette, fxPixelate, fxCustom);

  { TTyroCanvas }
  {
    All drawing methods take arguments in canvas coordinates, i.e. the origin
    set by SetOrigin is applied by the drawing method itself and never by the
    caller. FLastX/FLastY is the "current point" left behind by a draw call and
    is stored in the same canvas coordinates, so DrawLineTo can pass it straight
    to DrawLine without applying the origin twice.
  }
  TTyroCanvas = class(TObject)
  private
    FName: string;
    FOrigin: TPoint;
    FCurrentPoint: TPoint;
    FColor: TColor;
    FBackColor: TColor;
    FPen: Integer;
    FWidth, FHeight: Integer;
    function GetPenAlpha: Byte;
    procedure SetPenAlpha(AValue: Byte);
    procedure SetHeight(AValue: Integer);
    procedure SetColor(AValue: TColor);
    procedure SetPen(AValue: Integer);
    procedure SetWidth(AValue: Integer);
    procedure SetBackColor(const Value: TColor);
  protected
    procedure DoResized; virtual;
    function OffsetRect(const ARect: TRect): TRect; overload;
    function OffsetRectangle(const ARect: TRectangle): TRectangle; overload;
  public
    constructor Create(AWidth, AHeight: Integer); virtual;
    destructor Destroy; override;

    procedure Resize(AWidth, AHeight: Integer; Force: Boolean = False);

    procedure SetCurrent(X, Y: Integer);

    procedure SetOrigin(X, Y: Integer); overload;
    procedure SetOrigin(D: Integer); overload;
    procedure ResetOrigin;

    //Draw/Fill Functions must care about Origin
    procedure FillCircle(X, Y, R: Integer; Color: TColor);
    procedure DrawCircle(X, Y, R: Integer; Color: TColor);

    procedure DrawText(X, Y: Integer; S: utf8string; Color: TColor); overload;
    procedure DrawText(X, Y: Single; S: utf8string; Color: TColor); overload;
    procedure DrawPixel(X, Y: Integer; Color: TColor);
    procedure DrawLine(X1, Y1, X2, Y2: Integer; Color: TColor); overload;
    procedure DrawLine(X1, Y1, X2, Y2: Integer); overload;
    procedure DrawLineF(X1, Y1, X2, Y2: Single; Color: TColor); overload;
    procedure DrawLineF(X1, Y1, X2, Y2: Single); overload;
    procedure DrawLineTo(X2, Y2: Integer; Color: TColor);

    procedure DrawRect(const ARect: TRect; Size: Integer; const Color: TColor); overload;
    procedure FillRect(Rect: TRect; Color: TColor); overload;
    procedure FillRect(X: Integer; Y: Integer; AWidth: Integer; AHeight: Integer; Color: TColor); overload;

    procedure DrawRectangle(X: Single; Y: Single; AWidth: Single; AHeight: Single; Color: TColor); overload;
    procedure DrawRectangle(ARectangle: TRectangle; Color: TColor); overload;

    procedure FillRectangle(X: Single; Y: Single; AWidth: Single; AHeight: Single; Color: TColor); overload;
    procedure FillRectangle(ARectangle: TRectangle; Color: TColor); overload;

    //Gradient fills: StartColor is at the top (V) or the left (H), EndColor at
    //the bottom (V) or the right (H).
    procedure FillGradientV(X: Integer; Y: Integer; AWidth: Integer; AHeight: Integer; StartColor, EndColor: TColor); overload;
    procedure FillGradientV(ARect: TRect; StartColor, EndColor: TColor); overload;
    procedure FillGradientH(X: Integer; Y: Integer; AWidth: Integer; AHeight: Integer; StartColor, EndColor: TColor); overload;
    procedure FillGradientH(ARect: TRect; StartColor, EndColor: TColor); overload;

    //Radial gradient circle: InnerColor at the centre, OuterColor at the edge.
    procedure FillCircleGradient(X, Y, R: Integer; InnerColor, OuterColor: TColor);

    //Triangle: filled uses raylib's 2D triangle, an outline follows the pen size
    //so canvas.Pen / the thickness argument control how heavy it looks.
    procedure DrawTriangle(X1, Y1, X2, Y2, X3, Y3: Integer; Color: TColor);
    procedure FillTriangle(X1, Y1, X2, Y2, X3, Y3: Integer; Color: TColor);

    procedure FillRectangleRounded(ARectangle: TRectangle; Roundness: Single; Segments: Integer; Color: TColor); overload;
    procedure DrawRectangleRounded(ARectangle: TRectangle; Roundness: Single; Segments: Integer; Thick: Single; Color: TColor); overload;

    //Image: the picture's top-left corner lands on (X, Y) and the file grows by
    //AScale (1 = its own pixels). The color tints the texture, alpha included,
    //so x.alpha fades an image just like it fades a rectangle.
    procedure DrawImage(X, Y: Integer; const AFileName: string; AScale: Single; Color: TColor);

    //Image region: the same picture, but only the ARect part of it, drawn at
    //(X, Y) and grown by AScale. One texture stays cached for every rectangle
    //cut from it, so an atlas of small pieces costs one upload rather than one
    //per piece - and the color tints it exactly as DrawImage does.
    procedure DrawImageRegion(X, Y: Integer; const AFileName: string; const ARect: TRect;
      AScale: Single; Color: TColor);

    //Image region with a mask: the ARect part of the picture, but its alpha
    //comes from AMask - the mean of that pixel's red, green and blue. This is
    //the masked-atlas layout Mappy and friends write: a tile sits at its rect
    //and the very same rectangle repeated beside it holds a greyscale
    //silhouette. Without the mask the tile's own alpha is whatever the artist
    //left behind, which for a packed atlas is usually solid.
    procedure DrawImageMasked(X, Y: Integer; const AFileName: string; const ARect,
      AMask: TRect; AScale: Single; Color: TColor);
    //End of drawing functions

    function MeasureText(const Text: string): Single;

    //Screen coordinate
    procedure BeginClip(const ARect: TRect);
    procedure EndClip;

    procedure BeginDraw; virtual;
    procedure EndDraw; virtual;
    procedure PostDraw(AX: Integer = 0; AY: Integer = 0); virtual;

    procedure Clear;
    procedure ClearBackground(const AColor: TColor); virtual;

    //Post-processing shader effect ("water", "glow", "gray", "sepia",
    //"invert", "vignette", "pixelate", "custom", "none")
    procedure SetEffect(const AEffectName: string); virtual;
    procedure LoadCustomEffect(const AFileName: string); virtual;
    function GetEffectName: string; virtual;
    //True only when a shader is compiled and actually in effect. Scripts
    //read it one frame after shader.load: the load is queued.
    function EffectOK: Boolean; virtual;
    procedure SetEffectValue(AValue: Single); virtual;
    function GetEffectValue: Single; virtual;
    procedure SetEffectArea(const AArea: TRectangle); virtual;
    function GetEffectArea: TRectangle; virtual;

    property Origin:TPoint read FOrigin;

    property PenAlpha: Byte read GetPenAlpha write SetPenAlpha;
    property Pen: Integer read FPen write SetPen;
    property Color: TColor read FColor write SetColor;
    //Maybe TextColor
    property BackColor: TColor read FBackColor write SetBackColor;
    property Width: Integer read FWidth write SetWidth;
    property Height: Integer read FHeight write SetHeight;

    property Name: string read FName write FName;
  end;

  { TTyroTextureCanvas }

  TTyroTextureCanvas = class(TTyroCanvas)
  private
    FTexture: TRenderTexture2D;
    FEffect: TTyroEffect;
    FShader: TShader;
    FShaderTimeLoc: Integer;
    FShaderResLoc: Integer;
    FShaderValueLoc: Integer;
    FShaderAreaLoc: Integer;
    FEffectValue: Single;
    FValueExplicit: Boolean;
    FEffectArea: TRectangle;
    FAreaExplicit: Boolean;
    FCustomShaderFile: string;
    procedure LoadEffect(ACode: rawbytestring; AEffect: TTyroEffect);
    procedure UnloadEffect;
    procedure SetValueUniform;
    procedure SetAreaUniform;
  public
    constructor Create(AWidth, AHeight: Integer); override;
    destructor Destroy; override;

    procedure BeginDraw; override;
    procedure PostDraw(AX: Integer = 0; AY: Integer = 0); override;
    procedure EndDraw; override;

    procedure DoResized; override;
    procedure SetEffect(const AEffectName: string); override;
    procedure LoadCustomEffect(const AFileName: string); override;
    function GetEffectName: string; override;
    function EffectOK: Boolean; override;
    procedure SetEffectValue(AValue: Single); override;
    function GetEffectValue: Single; override;
    procedure SetEffectArea(const AArea: TRectangle); override;
    function GetEffectArea: TRectangle; override;

    property Texture: TRenderTexture2D read FTexture;
  end;

  { TTyroWorld }

  TTyroWorld = class(TTyroCanvas)
  private
    FOpaque: Boolean;
    FEnabled: Boolean;
    FTitle: string;
    FTimescale: Single;
    // Screen shake state
    FShakeTime, FShakeDuration: Double;
    FShakePower: Integer;
    FShakeX, FShakeY: Integer;
    // 2D world camera (the Lua `camera` table): the world point that lands
    // on the window origin and the scale everything is painted at. The whole
    // world pass - board, parallax, sprites, sprite scripts, models, sparks -
    // rides it; the screen canvas and the controls stay fixed like the HUD
    // they carry. A rerun puts it back at (0,0) zoom 1.
    FCameraX, FCameraY: Single;
    FCameraZoom: Single;
    procedure SetCameraZoom(AValue: Single);
    procedure SetBackColor(AValue: TColor);
    function GetShaking: Boolean;
    // Getters/setters for Engine access
    procedure SetTitle(AValue: string);
    procedure SetWidth(AValue: Integer);
    procedure SetHeight(AValue: Integer);
    procedure SetTimescale(AValue: Single);
    function GetShakeX: Integer;
    function GetShakeY: Integer;
  public
    constructor Create(AWidth, AHeight: Integer); override;

    // Screen shake
    procedure Shake(ATimeMS: Integer; APower: Integer = 0);
    procedure StopShake;
    function UpdateShake(ADeltaTime: Double): Boolean;
    property Shaking: Boolean read GetShaking;

    property Title: string read FTitle write SetTitle;

    // Slow motion: the factor every scene step multiplies its frame time by
    // - the script's update(), sprite animations, physics and the particle
    // sparks all crawl (or sprint) together, so the world stays consistent.
    // Audio and presentation keep running at full speed.
    property Timescale: Single read FTimescale write SetTimescale;

    property Opaque: Boolean read FOpaque write FOpaque;
    // The presentation switch (the Lua world.enable): while disabled the
    // engine keeps living - the queue still drains, so loads of sprites,
    // textures and models land - but it presents nothing of the world: the
    // board, sprites, models, particles and controls all sit out the frame
    // and only the Screen canvas reaches the window. A loading splash owns
    // the screen while this is false.
    property Enabled: Boolean read FEnabled write FEnabled;
    property ShakeX: Integer read GetShakeX;
    property ShakeY: Integer read GetShakeY;

    // 2D camera: the world point parked on the window origin, and the zoom
    // (clamped 0.05..32; 1 keeps the classic pixel-perfect mapping).
    property CameraX: Single read FCameraX write FCameraX;
    property CameraY: Single read FCameraY write FCameraY;
    property CameraZoom: Single read FCameraZoom write SetCameraZoom;
    // Put the camera back home (an engine rerun does this with the rest of
    // the run's state).
    procedure ResetCamera;
  end;

  TTyroResource = class(TmnNamedObject)
  public
    ResType: string;
    ResData: rawbytestring;
    constructor Create(const AResName, AResType: string; const AResData: rawbytestring);
  end;

  TColorSet = record
    TextColor: TColor;
    BackColor: TColor;
  end;

  TThemeControl = record
    TextColor: TColor;
    BackColor: TColor;
    BorderColor: TColor;
  end;

  TThemeEditor = record
    TextColor: TColor;
    BackColor: TColor;
    BorderColor: TColor;
    GutterColor: TColor;
    SelectionColor: TColor;
  end;

  TThemeBorder = record
    Thin: Integer;
    Thick: Integer;
  end;

  { TTyroTheme }

  TTyroTheme = class(TObject)
  public
    Control: TThemeControl;
    Window: TThemeControl;
    World: TColorSet;
    Button: TThemeControl;
    Editor: TThemeEditor;
    Border: TThemeBorder;
    HighlightColor: TColor; //Or Active
    SelectionColor: TColor;
    constructor Create;
  end;

  { TTyroFontBook }

  //The one owner of every loaded font (TRayFont). The font scripts draw with
  //is TTyroResources.Font, borrowed from here, so a font the script is not
  //drawing with can be freed any time, and a cached one is reused by
  //FindOrAdd instead of baked into the GPU twice. Ids are handed out once
  //and never reused, which makes them safe handles to keep in a script.
  TTyroFontBook = class
  private
    FList: TList;          //of TRayFont, owns them
    FLock: TmnCriticalSection; //the script thread reserves, the main thread loads
    FNextId: Integer;
  public
    constructor Create;
    destructor Destroy; override;
    function Add(AFont: TRayFont): Integer; //assigns and answers AFont.FontId
    function Item(AId: Integer): TRayFont;  //nil when gone
    function Find(const ASourceName: string; ASourceSize: Integer; const ACodePage: string): TRayFont;
    procedure Remove(AId: Integer);         //frees the entry
    function Count: Integer;
  end;

  { TTyroResources }

  TTyroResources = class(TmnNamedObjectList<TTyroResource>)
  protected
    procedure LoadConfig;
  public
    Theme: TTyroTheme;
    //The font the text commands draw with. Borrowed from Fonts — the book
    //owns every entry, this slot only points at one of them.
    Font: TRayFont;
    Fonts: TTyroFontBook;
    Config: TConfFile;
    WorkPath: utf8string;
    //Where the engine keeps its own data (high scores today). Taken from the
    //datapath= config key, resolved against WorkPath like workpath= is; when
    //the key is absent it falls back to the user's data folder with a `tyro`
    //subdirectory (%APPDATA%\tyro on Windows, ~/.local/share/tyro elsewhere).
    //Unlike WorkPath it never follows the running script's folder.
    DataPath: utf8string;
    //One extra folder `require` may load modules from, on top of the
    //workspace and the app folder. It exists so a script can load modules
    //that live beside *another* script: a game's rules in games/<game>/,
    //driven by a test kept in tests/ or temp/ the way this project's own
    //rules require. Set from --modulepath= and resolved against WorkPath
    //by ResolveModulePath once the script's own folder is known.
    ModulePath: utf8string;
    AppPath: utf8string;
    AppName: utf8string;
    //The raw command line parameters, without the executable (tyro.exe).
    //Exposed to scripts as the global `args` table; see TLuaScript.Init.
    Args: TStringList;
    function GuessFileName(const FileName: string; InDirectory: string = ''): string;
    function IsPathInside(const AFileName, ARoot: string): Boolean;
    function IsPathInsideWorkspace(const AFileName: string): Boolean;
    //The extra require() root as an absolute path, or '' when none was
    //asked for or the folder is not there. Resolved on every call because
    //--modulepath= is read before the script's own folder is known, and a
    //typo must widen the sandbox by nothing at all.
    function ModuleRoot: string;
    function Find(const ResName, ResType: string): TTyroResource; overload;
    procedure Load; virtual;
    procedure Add(const ResName, ResType: string; const ResData: rawbytestring); overload;
    //The font story behind font.load / font.use / font.free: FontShell
    //finds or reserves a list entry for a source (never loads, safe to call
    //from the script thread); FontLoadShell bakes a reserved entry on the
    //main thread and raises on a bad file; FontUse makes one the active
    //font. A font.load therefore never discards what it replaces — the book
    //keeps every entry until font.free says otherwise.
    function FontShell(const AName: string; ASize: Integer; const ACodePage: string): TRayFont;
    procedure FontLoadShell(AShell: TRayFont);
    procedure FontUse(AShell: TRayFont);
    constructor Create; virtual;
    destructor Destroy; override;
  end;

function IsNumber(const Value: string): Boolean;
function StrToColor(Value: String): TColor;
function IntToColor(I: Integer): TColor;
function Int64ToColor(I: Int64): TColor;
function ColorToInt(C: TColor): Integer;

{ Codepoint helpers for UTF-8 strings }

function UTF8SubStr(const S: string; AStart, ACount: Integer): string; //AStart is 0-based codepoint
function UTF8SizeAt(const S: string; ACol: Integer): Integer; //bytes of the char at codepoint ACol
function UTF8Insert(const S: string; ACol: Integer; const AIns: string): string;
function UTF8Delete(const S: string; ACol, ACount: Integer): string;

const
  ScreenCharWidth = 40;
  ScreenCharHeight = 30;
  ScreenFontSize = 16;
  ScreenWidth: Integer = ScreenCharWidth * ScreenFontSize;
  ScreenHeight: Integer = ScreenCharHeight * ScreenFontSize;

var
  Res: TTyroResources = nil;
  Lock: TmnCriticalSection = nil;
  //The x.image() texture cache; owned by this unit's initialization section.
  ImageStore: TTyroImageStore = nil;
  //Set by TTyroEngine so asset loaders can report a miss in the visible
  //Output panel instead of only WriteLn into a console nobody opened.
  OnAssetMissing: procedure(const S: string) = nil;

const
  cFramePerSeconds: Integer = 60;

implementation

uses
  minibidi;

{ TTyroObject }

constructor TTyroObject.Create(AHandle: Integer; const AName: string);
begin
  inherited Create;
  Handle := AHandle;
  Name := AName;
  Visible := True;
end;

{ TTyroAnimatedObject }

constructor TTyroAnimatedObject.Create(AHandle: Integer; const AName: string);
begin
  inherited Create(AHandle, AName);
  X := 0;
  Y := 0;
  Angle := 0;
  Scale := 1.0;
  Tint := clWhite;
  Layer := 0;
  Playing := False;
end;

function IsNumber(const Value: string): Boolean;
var
  I: Integer;
begin
  if Value = '' then
    Exit(False);

  Result := True;
  for I := 1 to Length(Value) do
  begin
    if not CharInSet(Value[I], ['0'..'9', '-', '+', '_', '.']) then
    begin
      Result := False;
      Break;
    end;
  end;
end;

function StrToColor(Value: String): TColor;
var
  s: string;
  v: Integer;
begin
  Result := clBlank;
  s := Trim(Value);
  if s = '' then
    Exit;
  if s[1] = '#' then
    s := Copy(s, 2, MaxInt);
  if Length(s) = 3 then
    s := s[1] + s[1] + s[2] + s[2] + s[3] + s[3];
  if Length(s) = 6 then
  begin
    v := StrToIntDef('$' + s, -1);
    if v >= 0 then
    begin
      Result.RGBA.Red := (v shr 16) and $FF;
      Result.RGBA.Green := (v shr 8) and $FF;
      Result.RGBA.Blue := v and $FF;
      Result.RGBA.Alpha := $FF;
      Exit;
    end;
  end;
  if IsNumber(Value) then
    Result := Int64ToColor(StrToInt64Def(Value, 0))
  else if SameText(Value, 'black') then
    Result := clBlack
  else if SameText(Value, 'white') then
    Result := clWhite
  else if SameText(Value, 'gray') or SameText(Value, 'grey') then
    Result := clGray
  else if SameText(Value, 'lightgray') then
    Result := clLightgray
  else if SameText(Value, 'darkgray') then
    Result := clDarkGray
  else if SameText(Value, 'red') then
    Result := clRed
  else if SameText(Value, 'maroon') then
    Result := clMaroon
  else if SameText(Value, 'green') then
    Result := clGreen
  else if SameText(Value, 'lime') then
    Result := clLime
  else if SameText(Value, 'darkgreen') then
    Result := clDarkgreen
  else if SameText(Value, 'blue') then
    Result := clBlue
  else if SameText(Value, 'skyblue') then
    Result := clSkyBlue
  else if SameText(Value, 'darkblue') then
    Result := clDarkblue
  else if SameText(Value, 'yellow') then
    Result := clYellow
  else if SameText(Value, 'gold') then
    Result := clGold
  else if SameText(Value, 'orange') then
    Result := clOrange
  else if SameText(Value, 'pink') then
    Result := clPink
  else if SameText(Value, 'purple') then
    Result := clPurple
  else if SameText(Value, 'violet') then
    Result := clViolet
  else if SameText(Value, 'darkpurple') then
    Result := clDarkpurple
  else if SameText(Value, 'brown') then
    Result := clBrown
  else if SameText(Value, 'darkbrown') then
    Result := clDarkbrown
  else if SameText(Value, 'beige') then
    Result := clBeige
  else if SameText(Value, 'magenta') or SameText(Value, 'fuchsia') then
    Result := clMagenta
  else if SameText(Value, 'teal') then
    Result := clTeal
  else if SameText(Value, 'navy') then
    Result := clNavy
  else if SameText(Value, 'olive') then
    Result := clOlive
  else if SameText(Value, 'cyan') or SameText(Value, 'aqua') then
    Result := clCyan
  else if SameText(Value, 'silver') then
    Result := clLightgray
  else if SameText(Value, 'blank') or SameText(Value, 'transparent') then
    Result := clBlank
  else if SameText(Value, 'raywhite') then
    Result := clRayWhite;
end;

function IntToColor(I: Integer): TColor;
begin
  Result.RGBA.Red := I and $ff;
  I := I shr 8;
  Result.RGBA.Green := I and $ff;
  I := I shr 8;
  Result.RGBA.Blue := I and $ff;
  I := I shr 8;
  Result.RGBA.Alpha := I and $ff;
end;

{ Reads the low 32 bits of a 64-bit number as the RRGGBBAA pattern.
  Scripts pack a color as r + g*256 + b*65536 + a*16777216, so any alpha from
  128 up passes High(Integer), and a signed parse of it (StrToColor's number
  branch, for one) answers 0: a blank, fully transparent pen that paints
  nothing at all. Taking the bits off an unsigned value keeps the alpha. }
function Int64ToColor(I: Int64): TColor;
var
  v: Cardinal;
begin
  v := Cardinal(I and Int64($FFFFFFFF));
  Result.RGBA.Red := v and $FF;
  Result.RGBA.Green := (v shr 8) and $FF;
  Result.RGBA.Blue := (v shr 16) and $FF;
  Result.RGBA.Alpha := (v shr 24) and $FF;
end;

function ColorToInt(C: TColor): Integer;
begin
  Result := C.RGBA.Alpha;
  Result := Result shl 8;
  Result := Result or C.RGBA.Blue;
  Result := Result shl 8;
  Result := Result or C.RGBA.Green;
  Result := Result shl 8;
  Result := Result or C.RGBA.Red;
end;

{ Codepoint helpers for UTF-8 strings }

function UTF8SubStr(const S: string; AStart, ACount: Integer): string; //AStart is 0-based codepoint
begin
  if (ACount <= 0) or (AStart < 0) then
    Result := ''
  else
    Result := UTF8Copy(S, AStart + 1, ACount);
end;

function UTF8SizeAt(const S: string; ACol: Integer): Integer; //bytes of the char at codepoint ACol
var
  P, I, L: Integer;
begin
  Result := 0;
  L := Length(S);
  if (ACol < 0) or (S = '') then
    Exit;
  P := 1;
  I := 0;
  while (I < ACol) and (P <= L) do
  begin
    Inc(P, UTF8CodepointSize(@S[P]));
    Inc(I);
  end;
  if P <= L then
    Result := UTF8CodepointSize(@S[P]);
end;

function UTF8Insert(const S: string; ACol: Integer; const AIns: string): string;
begin
  if AIns = '' then
    Result := S
  else
    Result := UTF8SubStr(S, 0, ACol) + AIns + UTF8SubStr(S, ACol, UTF8Length(S) - ACol);
end;

function UTF8Delete(const S: string; ACol, ACount: Integer): string;
begin
  Result := UTF8SubStr(S, 0, ACol) + UTF8SubStr(S, ACol + ACount, UTF8Length(S) - ACol - ACount);
end;

{ TTyroCanvas }

procedure TTyroCanvas.SetBackColor(const Value: TColor);
begin
  FBackColor := Value;
end;

procedure TTyroCanvas.DoResized;
begin
end;

procedure TTyroCanvas.SetHeight(AValue: Integer);
begin
  if FHeight =AValue then Exit;
  FHeight :=AValue;
end;

procedure TTyroCanvas.SetColor(AValue: TColor);
begin
  FColor := AValue;
end;

procedure TTyroCanvas.SetPen(AValue: Integer);
begin
  if FPen =AValue then
    Exit;
  FPen :=AValue;
end;

function TTyroCanvas.GetPenAlpha: Byte;
begin
  Result := FColor.RGBA.Alpha;
end;

procedure TTyroCanvas.SetPenAlpha(AValue: Byte);
begin
  FColor.RGBA.Alpha := AValue;
end;

procedure TTyroCanvas.SetWidth(AValue: Integer);
begin
  if FWidth =AValue then Exit;
  FWidth :=AValue;
end;

constructor TTyroCanvas.Create(AWidth, AHeight: Integer);
begin
  inherited Create;
  SetOrigin(0, 0);
  SetCurrent(0 ,0);
  FWidth := AWidth;
  FHeight := AHeight;
  FPen := 1;
  FColor := clBlack;
  FBackColor := clBlank;

  {BeginTextureMode(FTexture);
  ClearBackground(BackColor);
  DrawText(10, 10, 'Ready!');
  EndTextureMode();}
end;

destructor TTyroCanvas.Destroy;
begin
  inherited;
end;

procedure TTyroCanvas.SetOrigin(X, Y: Integer);
begin
  FOrigin := Point(X, Y);
end;

procedure TTyroCanvas.SetOrigin(D: Integer);
begin
  SetOrigin(D, D);
end;

procedure TTyroCanvas.ResetOrigin;
begin
  FOrigin := Point(0, 0);
end;

function TTyroCanvas.OffsetRect(const ARect: TRect): TRect;
begin
  Result := RectOf(ARect.Left + FOrigin.X, ARect.Top + FOrigin.Y, ARect.Width, ARect.Height);
end;

function TTyroCanvas.OffsetRectangle(const ARect: TRectangle): TRectangle;
begin
  Result := RectangleOf(ARect.X + FOrigin.X, ARect.Y + FOrigin.Y, ARect.Width, ARect.Height);
end;

procedure TTyroCanvas.SetCurrent(X, Y: Integer);
begin
  FCurrentPoint := Point(X, Y);
end;

procedure TTyroCanvas.BeginDraw;
begin
end;

procedure TTyroCanvas.EndDraw;
begin
end;

procedure TTyroCanvas.DrawCircle(X, Y, R: Integer; Color: TColor);
begin
  RayLib.DrawCircleLinesEx(Vector2Of(X + FOrigin.X, Y + FOrigin.Y), R, Pen, Color);
  SetCurrent(X, Y);
end;

procedure TTyroCanvas.DrawTriangle(X1, Y1, X2, Y2, X3, Y3: Integer; Color: TColor);
begin
  RayLib.DrawTriangleLines(Vector2Of(X1 + FOrigin.X, Y1 + FOrigin.Y),
    Vector2Of(X2 + FOrigin.X, Y2 + FOrigin.Y),
    Vector2Of(X3 + FOrigin.X, Y3 + FOrigin.Y), Color);
  SetCurrent(X3, Y3);
end;

procedure TTyroCanvas.FillTriangle(X1, Y1, X2, Y2, X3, Y3: Integer; Color: TColor);
var
  AX, AY, BX, BY, CX, CY, Tmp: Integer;
begin
  // raylib fills only counter-clockwise triangles. Normalise the winding so
  // both clockwise and counter-clockwise scripts (images.poly) get a fill.
  AX := X1; AY := Y1;
  BX := X2; BY := Y2;
  CX := X3; CY := Y3;
  if (BX - AX) * (CY - AY) - (BY - AY) * (CX - AX) > 0 then
  begin
    Tmp := BX; BX := CX; CX := Tmp;
    Tmp := BY; BY := CY; CY := Tmp;
  end;
  RayLib.DrawTriangle(Vector2Of(AX + FOrigin.X, AY + FOrigin.Y),
    Vector2Of(BX + FOrigin.X, BY + FOrigin.Y),
    Vector2Of(CX + FOrigin.X, CY + FOrigin.Y), Color);
  SetCurrent(X3, Y3);
end;

procedure TTyroCanvas.DrawRect(const ARect: TRect; Size: Integer; const Color: TColor);
begin
  RayLib.DrawRectangleLinesEx(RectangleOf(ARect.Left + FOrigin.X, ARect.Top + FOrigin.Y, ARect.Width, ARect.Height), Size, Color);
  SetCurrent(ARect.Right, ARect.Bottom);
end;

procedure TTyroCanvas.BeginClip(const ARect: TRect);
begin
  BeginScissorMode(ARect.Left, ARect.Top, ARect.Width, ARect.Height);
end;

procedure TTyroCanvas.EndClip;
begin
  EndScissorMode;
end;

procedure TTyroCanvas.DrawRectangle(ARectangle: TRectangle; Color: TColor);
begin
  RayLib.DrawRectangleLinesEx(OffsetRectangle(ARectangle), Pen, Color);
  SetCurrent(Round(ARectangle.X + ARectangle.Width), Round(ARectangle.Y + ARectangle.Height));
end;

procedure TTyroCanvas.FillRectangle(X: Single; Y: Single; AWidth: Single; AHeight: Single; Color: TColor);
begin
  FillRectangle(RectangleOf(X, Y, AWidth, AHeight), Color);
end;

procedure TTyroCanvas.FillRectangle(ARectangle: TRectangle; Color: TColor);
begin
  RayLib.DrawRectangleRec(OffsetRectangle(ARectangle), Color)
end;

procedure TTyroCanvas.FillGradientV(X: Integer; Y: Integer; AWidth: Integer; AHeight: Integer; StartColor, EndColor: TColor);
begin
  FillGradientV(RectOf(X, Y, AWidth, AHeight), StartColor, EndColor);
end;

procedure TTyroCanvas.FillGradientV(ARect: TRect; StartColor, EndColor: TColor);
var
  R: TRect;
begin
  R := OffsetRect(ARect);
  RayLib.DrawRectangleGradientV(R.Left, R.Top, R.Width, R.Height, StartColor, EndColor);
end;

procedure TTyroCanvas.FillGradientH(X: Integer; Y: Integer; AWidth: Integer; AHeight: Integer; StartColor, EndColor: TColor);
begin
  FillGradientH(RectOf(X, Y, AWidth, AHeight), StartColor, EndColor);
end;

procedure TTyroCanvas.FillGradientH(ARect: TRect; StartColor, EndColor: TColor);
var
  R: TRect;
begin
  R := OffsetRect(ARect);
  RayLib.DrawRectangleGradientH(R.Left, R.Top, R.Width, R.Height, StartColor, EndColor);
end;

procedure TTyroCanvas.FillCircleGradient(X, Y, R: Integer; InnerColor, OuterColor: TColor);
begin
  RayLib.DrawCircleGradient(Vector2Of(X + FOrigin.X, Y + FOrigin.Y), R, InnerColor, OuterColor);
end;

procedure TTyroCanvas.FillRectangleRounded(ARectangle: TRectangle; Roundness: Single; Segments: Integer; Color: TColor);
begin
  RayLib.DrawRectangleRounded(OffsetRectangle(ARectangle), Roundness, Segments, Color)
end;

procedure TTyroCanvas.DrawRectangleRounded(ARectangle: TRectangle; Roundness: Single; Segments: Integer; Thick: Single; Color: TColor);
begin
  RayLib.DrawRectangleRoundedLinesEx(OffsetRectangle(ARectangle), Roundness, Segments, Thick, Color);
end;

procedure TTyroCanvas.DrawImage(X, Y: Integer; const AFileName: string; AScale: Single; Color: TColor);
var
  Tex: TTexture2D;
  Dest: TRectangle;
begin
  Tex := ImageStore.Texture(AFileName);
  if Tex.id <= 0 then
    Exit;
  if AScale <= 0 then
    AScale := 1;
  // The whole texture maps onto the destination rectangle, so the picture keeps
  // its own pixels at scale 1 and grows from its top-left corner beyond it.
  Dest := RectangleOf(X, Y, Tex.Width * AScale, Tex.Height * AScale);
  RayLib.DrawTexturePro(Tex, RectangleOf(0, 0, Tex.Width, Tex.Height),
    OffsetRectangle(Dest), Vector2Of(0, 0), 0, Color);
end;

procedure TTyroCanvas.DrawImageRegion(X, Y: Integer; const AFileName: string; const ARect: TRect;
  AScale: Single; Color: TColor);
var
  Tex: TTexture2D;
  Src, Dest: TRectangle;
  Sx, Sy, Sw, Sh: Integer;
begin
  Tex := ImageStore.Texture(AFileName);
  if Tex.id <= 0 then
    Exit;
  if AScale <= 0 then
    AScale := 1;
  // The source rectangle is clamped to the texture so a rect taken from a stale
  // .mg2 cannot read past the image (raylib would sample outside the atlas).
  Sx := ARect.Left;
  if Sx < 0 then
    Sx := 0
  else if Sx > Tex.Width then
    Sx := Tex.Width;
  Sy := ARect.Top;
  if Sy < 0 then
    Sy := 0
  else if Sy > Tex.Height then
    Sy := Tex.Height;
  Sw := ARect.Width;
  if Sw <= 0 then
    Sw := Tex.Width - Sx;
  if Sw > Tex.Width - Sx then
    Sw := Tex.Width - Sx;
  Sh := ARect.Height;
  if Sh <= 0 then
    Sh := Tex.Height - Sy;
  if Sh > Tex.Height - Sy then
    Sh := Tex.Height - Sy;
  if (Sw <= 0) or (Sh <= 0) then
    Exit;
  Src := RectangleOf(Sx, Sy, Sw, Sh);
  Dest := RectangleOf(X, Y, Sw * AScale, Sh * AScale);
  RayLib.DrawTexturePro(Tex, Src, OffsetRectangle(Dest), Vector2Of(0, 0), 0, Color);
end;

procedure TTyroCanvas.DrawImageMasked(X, Y: Integer; const AFileName: string; const ARect,
  AMask: TRect; AScale: Single; Color: TColor);
var
  Tex: TTexture2D;
  Dest: TRectangle;
begin
  Tex := ImageStore.MaskedTexture(AFileName, ARect, AMask);
  if Tex.id <= 0 then
    Exit;
  if AScale <= 0 then
    AScale := 1;
  Dest := RectangleOf(X, Y, Tex.Width * AScale, Tex.Height * AScale);
  RayLib.DrawTexturePro(Tex, RectangleOf(0, 0, Tex.Width, Tex.Height),
    OffsetRectangle(Dest), Vector2Of(0, 0), 0, Color);
end;

function TTyroCanvas.MeasureText(const Text: string): Single;
begin
  Result := RayLib.MeasureTextEx(Res.Font.Data, PUTF8Char(Text), Res.Font.Height, 0).x;
end;

procedure TTyroCanvas.DrawRectangle(X: Single; Y: Single; AWidth: Single; AHeight: Single; Color: TColor);
begin
  DrawRectangle(RectangleOf(X, Y, AWidth, AHeight), Color)
end;

procedure TTyroCanvas.DrawText(X, Y: Integer; S: utf8string; Color: TColor);
begin
  RayLib.DrawTextEx(Res.Font.Data, PUTF8Char(S), Vector2Of(x + FOrigin.X, y + FOrigin.Y), Res.Font.Height, 0, Color);
end;

procedure TTyroCanvas.DrawText(X, Y: Single; S: utf8string; Color: TColor);
begin
  RayLib.DrawTextEx(Res.Font.Data, PUTF8Char(S), Vector2Of(x + FOrigin.X, y + FOrigin.Y), Res.Font.Height, 0, Color);
end;

procedure TTyroCanvas.DrawPixel(X, Y: Integer; Color: TColor);
begin
  RayLib.DrawPixel(X + FOrigin.X, Y + FOrigin.Y, Color);
  SetCurrent(X, Y);
end;

procedure TTyroCanvas.DrawLine(X1, Y1, X2, Y2: Integer; Color: TColor);
begin
  RayLib.DrawLineEx(Vector2Of(X1 + FOrigin.X, Y1 + FOrigin.Y), Vector2Of(X2 + FOrigin.X, Y2 + FOrigin.Y), Pen, Color);
  SetCurrent(X2, Y2);
end;

procedure TTyroCanvas.DrawLine(X1, Y1, X2, Y2: Integer);
begin
  DrawLine(X1, Y1, X2, Y2, Color);
end;

procedure TTyroCanvas.DrawLineF(X1, Y1, X2, Y2: Single);
begin
  DrawLineF(X1, Y1, X2, Y2, Color);
end;

procedure TTyroCanvas.DrawLineF(X1, Y1, X2, Y2: Single; Color: TColor);
begin
  DrawLineEx(TVector2.Create(X1 + FOrigin.X, Y1 + FOrigin.Y), TVector2.Create(X2 + FOrigin.X, Y2 + FOrigin.Y), Pen, Color);
  SetCurrent(Round(X2), Round(Y2));
end;

procedure TTyroCanvas.DrawLineTo(X2, Y2: Integer; Color: TColor);
begin
  {FLastX/FLastY and (X2, Y2) are both in canvas coordinates, so DrawLine
   applies the origin to both endpoints and no correction is needed here.}
  DrawLine(FCurrentPoint.X, FCurrentPoint.Y, X2, Y2, Color);
end;

procedure TTyroCanvas.FillRect(X: Integer; Y: Integer; AWidth: Integer; AHeight: Integer; Color: TColor);
begin
  RayLib.DrawRectangle(X + FOrigin.X, Y + FOrigin.Y, AWidth, AHeight, Color);
  SetCurrent(X + AWidth, Y + AHeight);
end;

procedure TTyroCanvas.FillRect(Rect: TRect; Color: TColor);
begin
  RayLib.DrawRectangle(Rect.Left + FOrigin.X, Rect.Top + FOrigin.Y, Rect.Width, Rect.Height, Color);
  SetCurrent(Rect.Right, Rect.Bottom);
end;

procedure TTyroCanvas.PostDraw(AX: Integer = 0; AY: Integer = 0);
begin
end;

procedure TTyroCanvas.Resize(AWidth, AHeight: Integer; Force: Boolean);
begin
  if not Force and (FWidth = AWidth) and (FHeight = AHeight) then
    Exit;
  FWidth := AWidth;
  FHeight := AHeight;
  DoResized;
end;

procedure TTyroCanvas.FillCircle(X, Y, R: Integer; Color: TColor);
begin
  RayLib.DrawCircle(X + FOrigin.X, Y + FOrigin.Y, R, Color);
  SetCurrent(X, Y);
end;

procedure TTyroCanvas.Clear;
begin
  ClearBackground(FBackColor);
end;

procedure TTyroCanvas.ClearBackground(const AColor: TColor);
begin
  RayLib.ClearBackground(AColor);
  SetCurrent(0, 0);
end;

procedure TTyroCanvas.SetEffect(const AEffectName: string);
begin
end;

procedure TTyroCanvas.LoadCustomEffect(const AFileName: string);
begin
end;

function TTyroCanvas.GetEffectName: string;
begin
  Result := 'none';
end;

function TTyroCanvas.EffectOK: Boolean;
begin
  Result := False;
end;

procedure TTyroCanvas.SetEffectValue(AValue: Single);
begin
end;

function TTyroCanvas.GetEffectValue: Single;
begin
  Result := 1.0;
end;

procedure TTyroCanvas.SetEffectArea(const AArea: TRectangle);
begin
end;

function TTyroCanvas.GetEffectArea: TRectangle;
begin
  Result := TRectangle.Create(0, 0, 0, 0);
end;

{ TTyroTextureCanvas }

procedure TTyroTextureCanvas.BeginDraw;
begin
  inherited;
  RayLib.BeginTextureMode(FTexture);
  //A render texture is an offscreen canvas, so what it stores is the drawing
  //*and* its coverage - that coverage is what lets the texture be composited
  //later without a hard edge. raylib's default blend applies SRC_ALPHA to every
  //channel, alpha included, so painting a 50% shape into it leaves
  //    A = a*a + A*(1-a)     instead of     A = a + A*(1-a)
  //and the coverage decays with every layer painted on top. The final composite
  //then multiplies the colour by that decayed alpha, so the picture dims in
  //proportion to how many translucent layers it took. Asking for the alpha
  //channel to use (ONE, ONE_MINUS_SRC_ALPHA) instead keeps the RGB blend exactly
  //as before and only fixes the coverage.
  RayLib.rlSetBlendFactorsSeparate(cGLSrcAlpha, cGLOneMinusSrcAlpha,
    cGLOne, cGLOneMinusSrcAlpha, cGLFuncAdd, cGLFuncAdd);
  RayLib.BeginBlendMode(Ord(BLEND_CUSTOM_SEPARATE));
end;

constructor TTyroTextureCanvas.Create(AWidth, AHeight: Integer);
begin
  inherited Create(AWidth, AHeight);
  FTexture := RayLib.LoadRenderTexture(Width, Height);
end;

destructor TTyroTextureCanvas.Destroy;
begin
  UnloadEffect;
  UnloadRenderTexture(FTexture);
  inherited;
end;

procedure TTyroTextureCanvas.LoadEffect(ACode: rawbytestring; AEffect: TTyroEffect);
begin
  if ACode <> '' then
  begin
    FShader := RayLib.LoadShaderFromMemory(nil, PUTF8Char(ACode));
    if RayLib.IsShaderValid(FShader) then
    begin
      FShaderTimeLoc := RayLib.GetShaderLocation(FShader, 'time');
      FShaderResLoc := RayLib.GetShaderLocation(FShader, 'resolution');
      FShaderValueLoc := RayLib.GetShaderLocation(FShader, 'value');
      FShaderAreaLoc := RayLib.GetShaderLocation(FShader, 'area');
      FEffect := AEffect;
      SetValueUniform;
      SetAreaUniform;
    end;
  end;
end;

procedure TTyroTextureCanvas.UnloadEffect;
begin
  if FShader.ID <> 0 then
    RayLib.UnloadShader(FShader);
  FShader := Default(TShader);
  FShaderTimeLoc := -1;
  FShaderResLoc := -1;
  FShaderValueLoc := -1;
  FShaderAreaLoc := -1;
  FEffect := fxNone;
end;

procedure TTyroTextureCanvas.SetValueUniform;
var
  v: Single;
begin
  if (FShader.ID <> 0) and RayLib.IsShaderValid(FShader) and (FShaderValueLoc >= 0) then
  begin
    v := GetEffectValue;
    RayLib.SetShaderValue(FShader, FShaderValueLoc, PUTF8Char(Pointer(@v)), Ord(SHADER_UNIFORM_FLOAT));
  end;
end;

procedure TTyroTextureCanvas.SetAreaUniform;
var
  vArea: TRectangle;
  A: TRectangle;
begin
  if (FShader.ID <> 0) and RayLib.IsShaderValid(FShader) and (FShaderAreaLoc >= 0) then
  begin
    A := GetEffectArea;
    //canvas y grows down, shader px.y grows up -> flip vertically
    vArea.x := A.x;
    vArea.y := Height - (A.y + A.height);
    vArea.width := A.width;
    vArea.height := A.height;
    RayLib.SetShaderValue(FShader, FShaderAreaLoc, PUTF8Char(Pointer(@vArea)), Ord(SHADER_UNIFORM_VEC4));
  end;
end;

procedure TTyroTextureCanvas.PostDraw(AX: Integer = 0; AY: Integer = 0);
var
  Shader: TShader;
  vTime: Single;
  vRes: TVector2;
begin
  inherited;
  Shader := FShader;
  if (Shader.ID <> 0) and RayLib.IsShaderValid(Shader) then
  begin
    RayLib.BeginShaderMode(Shader);
    vTime := RayLib.GetTime();
    if FShaderTimeLoc >= 0 then
      RayLib.SetShaderValue(Shader, FShaderTimeLoc, PUTF8Char(Pointer(@vTime)), Ord(SHADER_UNIFORM_FLOAT));
    vRes := Vector2Of(Width, Height);
    if FShaderResLoc >= 0 then
      RayLib.SetShaderValue(Shader, FShaderResLoc, PUTF8Char(Pointer(@vRes)), Ord(SHADER_UNIFORM_VEC2));
    if FShaderValueLoc >= 0 then
    begin
      vTime := GetEffectValue;
      RayLib.SetShaderValue(Shader, FShaderValueLoc, PUTF8Char(Pointer(@vTime)), Ord(SHADER_UNIFORM_FLOAT));
    end;
    if FShaderAreaLoc >= 0 then
      SetAreaUniform;
  end;
  with FTexture do
    RayLib.DrawTextureRec(Texture, TRectangle.Create(0, 0, Texture.Width, -Texture.Height), Vector2Of(AX, AY), clWhite);
  if (Shader.ID <> 0) and RayLib.IsShaderValid(Shader) then
    RayLib.EndShaderMode;
end;

procedure TTyroTextureCanvas.SetEffect(const AEffectName: string);
begin
  if SameText(AEffectName, GetEffectName) then
    Exit;
  UnloadEffect;
  if SameText(AEffectName, 'water') then
    LoadEffect(cWaterEffectShader, fxWater)
  else if SameText(AEffectName, 'glow') then
    LoadEffect(cGlowEffectShader, fxGlow)
  else if SameText(AEffectName, 'gray') then
    LoadEffect(cGrayEffectShader, fxGray)
  else if SameText(AEffectName, 'sepia') then
    LoadEffect(cSepiaEffectShader, fxSepia)
  else if SameText(AEffectName, 'invert') then
    LoadEffect(cInvertEffectShader, fxInvert)
  else if SameText(AEffectName, 'vignette') then
    LoadEffect(cVignetteEffectShader, fxVignette)
  else if SameText(AEffectName, 'pixelate') then
    LoadEffect(cPixelateEffectShader, fxPixelate);
end;

function TTyroTextureCanvas.GetEffectName: string;
begin
  case FEffect of
    fxWater: Result := 'water';
    fxGlow: Result := 'glow';
    fxGray: Result := 'gray';
    fxSepia: Result := 'sepia';
    fxInvert: Result := 'invert';
    fxVignette: Result := 'vignette';
    fxPixelate: Result := 'pixelate';
    fxCustom: Result := FCustomShaderFile;
  else
    Result := 'none';
  end;
end;

function TTyroTextureCanvas.EffectOK: Boolean;
begin
  //FEffect only leaves fxNone inside LoadEffect, after IsShaderValid said
  //yes on the GL thread. Only plain field reads here: the script thread has
  //no current OpenGL context, so never call RayLib.IsShaderValid from it.
  Result := (FEffect <> fxNone) and (FShader.ID <> 0);
end;

procedure TTyroTextureCanvas.LoadCustomEffect(const AFileName: string);
var
  s: string;
  fs: TFileStream;
  Code: rawbytestring;
begin
  s := Res.GuessFileName(AFileName, '');
  if not SysUtils.FileExists(s) then
    Exit;
  fs := TFileStream.Create(s, fmOpenRead or fmShareDenyNone);
  try
    SetLength(Code, fs.Size);
    if fs.Size > 0 then
      fs.Read(Code[1], fs.Size);
  finally
    fs.Free;
  end;
  if Code <> '' then
  begin
    UnloadEffect;
    FCustomShaderFile := AFileName;
    LoadEffect(Code, fxCustom);
  end;
end;

procedure TTyroTextureCanvas.SetEffectValue(AValue: Single);
begin
  if AValue < 0.0 then
    AValue := 0.0
  else if AValue > 1.0 then
    AValue := 1.0;
  FEffectValue := AValue;
  FValueExplicit := True;
  SetValueUniform;
end;

function TTyroTextureCanvas.GetEffectValue: Single;
begin
  if FValueExplicit then
    Result := FEffectValue
  else
    case FEffect of
      fxWater: Result := 0.34;
      fxVignette: Result := 0.5;
      fxPixelate: Result := 0.06;
      fxGlow: Result := 1.0;
    else
      Result := 1.0;
    end;
end;

procedure TTyroTextureCanvas.SetEffectArea(const AArea: TRectangle);
begin
  FEffectArea := AArea;
  FAreaExplicit := True;
  SetAreaUniform;
end;

function TTyroTextureCanvas.GetEffectArea: TRectangle;
begin
  if FAreaExplicit then
    Result := FEffectArea
  else
    Result := TRectangle.Create(0, 0, Width, Height);
end;

procedure TTyroTextureCanvas.EndDraw;
begin
  //Back to raylib's default alpha blend before leaving the texture: the blend
  //mode is global state, and the code that composites the canvas to the screen
  //(and everything drawn after it) expects the ordinary one.
  RayLib.EndBlendMode;
  RayLib.EndTextureMode();
  inherited;
end;

procedure TTyroTextureCanvas.DoResized;
begin
  inherited;
  UnloadRenderTexture(FTexture);
  FTexture := LoadRenderTexture(Width, Height);
end;

{ TTyroWorld }

constructor TTyroWorld.Create;
begin
  inherited;
  FOpaque := True;
  FEnabled := True;
  FTimescale := 1;
  FCameraZoom := 1;
  FWidth := cDefaultWindowWidth;
  FHeight := cDefaultWindowHeight;
  FBackColor := Res.Theme.World.BackColor;
end;

procedure TTyroWorld.SetTimescale(AValue: Single);
begin
  //A scene can crawl for effect, never stand still (0 would freeze the
  //frame clock and every timer in it) and never run away to absurd speed.
  if AValue < 0.05 then
    AValue := 0.05
  else if AValue > 4 then
    AValue := 4;
  FTimescale := AValue;
end;

procedure TTyroWorld.SetBackColor(AValue: TColor);
begin
  if FBackColor = AValue then Exit;
  FBackColor := AValue;
end;

procedure TTyroWorld.SetTitle(AValue: string);
begin
  AValue := 'Tyro - ' + AValue;
  RayLib.SetWindowTitle(PUTF8Char(UTF8String(AValue)));
end;

function TTyroWorld.GetShaking: Boolean;
begin
  Result := FShakeTime > 0;
end;

procedure TTyroWorld.Shake(ATimeMS: Integer; APower: Integer);
 begin
  if ATimeMS <= 0 then
  begin
    StopShake;
    Exit;
  end;
  FShakeTime := ATimeMS / 1000;
  FShakeDuration := FShakeTime;
  if APower > 0 then
    FShakePower := APower
  else
    FShakePower := cShakePower;
end;

procedure TTyroWorld.StopShake;
begin
  FShakeTime := 0;
  FShakeDuration := 0;
  FShakeX := 0;
  FShakeY := 0;
end;

procedure TTyroWorld.SetCameraZoom(AValue: Single);
begin
  //Never inverted, never invisible, never absurd: the same spirit as the
  //timescale clamp. 1 is the classic one-pixel world.
  if AValue < 0.05 then
    AValue := 0.05
  else if AValue > 32 then
    AValue := 32;
  FCameraZoom := AValue;
end;

procedure TTyroWorld.ResetCamera;
begin
  FCameraX := 0;
  FCameraY := 0;
  FCameraZoom := 1;
end;

function TTyroWorld.UpdateShake(ADeltaTime: Double): Boolean;
var
  a: Integer;
begin
  Result := False;
  if FShakeTime <= 0 then
  begin
    FShakeX := 0;
    FShakeY := 0;
    Exit;
  end;
  FShakeTime := FShakeTime - ADeltaTime;
  if FShakeTime <= 0 then
  begin
    // Time is up: leave the world exactly where it started.
    FShakeTime := 0;
    FShakeDuration := 0;
    FShakeX := 0;
    FShakeY := 0;
    Exit;
  end;
  Result := True;
  // Amplitude fades out with the remaining time, so the shake settles instead
  // of stopping dead. Random(a * 2) - a gives an offset in [-a, a).
  a := Round(FShakePower * FShakeTime / FShakeDuration);
  FShakeX := Random(a * 2) - a;
  FShakeY := Random(a * 2) - a;
end;

procedure TTyroWorld.SetWidth(AValue: Integer);
begin
  FWidth := AValue;
end;

procedure TTyroWorld.SetHeight(AValue: Integer);
begin
  FHeight := AValue;
end;

function TTyroWorld.GetShakeX: Integer;
begin
  Result := FShakeX;
end;

function TTyroWorld.GetShakeY: Integer;
begin
  Result := FShakeY;
end;

{ TTyroResources }

procedure TTyroResources.Add(const ResName, ResType: string; const ResData: rawbytestring);
begin
  Add(TTyroResource.Create(ResName, ResType, ResData));
end;

{ TTyroFontBook }

constructor TTyroFontBook.Create;
begin
  inherited Create;
  FList := TList.Create;
  FLock := TmnCriticalSection.Create;
  FNextId := 1; //id 0 stays "no font", so font.use(0) always answers honestly
end;

destructor TTyroFontBook.Destroy;
var
  I: Integer;
begin
  for I := FList.Count - 1 downto 0 do
    TRayFont(FList[I]).Free;
  FList.Free;
  FLock.Free;
  inherited Destroy;
end;

function TTyroFontBook.Add(AFont: TRayFont): Integer;
begin
  FLock.Enter;
  try
    AFont.FontId := FNextId;
    Inc(FNextId);
    Result := AFont.FontId;
    FList.Add(AFont);
  finally
    FLock.Leave;
  end;
end;

function TTyroFontBook.Item(AId: Integer): TRayFont;
var
  I: Integer;
begin
  Result := nil;
  if AId <= 0 then
    Exit;
  FLock.Enter;
  try
    for I := 0 to FList.Count - 1 do
      if TRayFont(FList[I]).FontId = AId then
        Exit(TRayFont(FList[I]));
  finally
    FLock.Leave;
  end;
end;

function TTyroFontBook.Find(const ASourceName: string; ASourceSize: Integer; const ACodePage: string): TRayFont;
var
  I: Integer;
  F: TRayFont;
begin
  Result := nil;
  FLock.Enter;
  try
    for I := 0 to FList.Count - 1 do
    begin
      F := TRayFont(FList[I]);
      if SameFileName(F.SourceName, ASourceName) and (F.SourceSize = ASourceSize) and
        SameText(F.SourceCodePage, ACodePage) then
        Exit(F);
    end;
  finally
    FLock.Leave;
  end;
end;

procedure TTyroFontBook.Remove(AId: Integer);
var
  I: Integer;
begin
  FLock.Enter;
  try
    for I := 0 to FList.Count - 1 do
      if TRayFont(FList[I]).FontId = AId then
      begin
        TRayFont(FList[I]).Free;
        FList.Delete(I);
        Exit;
      end;
  finally
    FLock.Leave;
  end;
end;

function TTyroFontBook.Count: Integer;
begin
  FLock.Enter;
  try
    Result := FList.Count;
  finally
    FLock.Leave;
  end;
end;

{ TTyroResources }

constructor TTyroResources.Create;
var
  i: Integer;
begin
  inherited;
  AppPath:= IncludePathDelimiter(ExtractFilePath(ParamStr(0)));
  AppName := ChangeFileExt(ExtractFileName(ParamStr(0)), '');
  WorkPath := GetCurrentDir;
  //Keep the raw command line (tyro.exe excluded) so scripts can read `args`.
  Args := TStringList.Create;
  for i := 1 to ParamCount do
    Args.Add(ParamStr(i));
  Config := TConfFile.Create;
  Theme := TTyroTheme.Create;
  Fonts := TTyroFontBook.Create;
  Font := TRayFont.Create; //the startup slot; Load bakes it in place
  Fonts.Add(Font);         //so a game can always come back: font.use(font.current())
  {$include 'tyrofont.inc'}
  LoadConfig;
end;

destructor TTyroResources.Destroy;
begin
  Font := nil;          //borrowed; the book owns and frees it
  FreeAndNil(Fonts);
  FreeAndNil(Theme);
  FreeAndNil(Config);
  if Res = Self then
    Res := nil;
  inherited;
end;

function TTyroResources.FontShell(const AName: string; ASize: Integer; const ACodePage: string): TRayFont;
var
  aPage: string;
begin
  //Find or reserve: the answer is always in the book, but a fresh one is
  //only a promise — Ready turns on when FontLoadShell has baked it.
  //The codepage is canonicalized first so 'cp864' finds the 'arabic' entry.
  aPage := NormalizeCodePage(ACodePage);
  Result := Fonts.Find(AName, ASize, aPage);
  if Result = nil then
  begin
    Result := TRayFont.Create;
    Result.SourceName := AName;
    Result.SourceSize := ASize;
    Result.SourceCodePage := aPage;
    Fonts.Add(Result);
  end;
end;

procedure TTyroResources.FontLoadShell(AShell: TRayFont);
begin
  if (AShell = nil) or AShell.Ready then
    Exit; //already baked, or already gone: the queue can race a font.free
  AShell.LoadFromFile(AShell.SourceName, AShell.SourceSize, AShell.SourceCodePage);
end;

procedure TTyroResources.FontUse(AShell: TRayFont);
begin
  if AShell = nil then
    raise Exception.Create('font: no such font (freed already?)');
  if not AShell.Ready then
    raise Exception.Create('font.use: "' + AShell.SourceName + '" did not load');
  Font := AShell; //the book keeps owning it; the slot only borrows
end;

//The fallback data folder when no datapath= is configured: the user's own
//data area with a `tyro` subdirectory, so games of every project share one
//place and never write into the game folder. %APPDATA%\tyro on Windows,
//$XDG_DATA_HOME/tyro (or ~/.local/share/tyro) elsewhere.
function DefaultDataPath: string;
var
  aHome: string;
begin
  {$IFDEF MSWINDOWS}
  aHome := GetEnvironmentVariable('APPDATA');
  if (aHome = '') then
    aHome := GetEnvironmentVariable('USERPROFILE');
  if (aHome = '') then
    Exit(GetCurrentDir);
  Result := IncludeTrailingPathDelimiter(aHome) + 'tyro';
  {$ELSE}
  aHome := GetEnvironmentVariable('XDG_DATA_HOME');
  if (aHome = '') then
  begin
    aHome := GetEnvironmentVariable('HOME');
    if (aHome = '') then
      Exit(GetCurrentDir);
    aHome := IncludeTrailingPathDelimiter(aHome) + '.local' + PathDelim + 'share';
  end;
  Result := IncludeTrailingPathDelimiter(aHome) + 'tyro';
  {$ENDIF}
end;

procedure TTyroResources.LoadConfig;
var
  aConfigFile: string;
  aFileName, aFileNameEx: string;
begin
  aConfigFile := AppName + '.conf';
  aFileName := IncludePathDelimiter(AppPath) + aConfigFile;
  if SysUtils.FileExists(aFileName) then
    Config.MergeFromFile(aFileName);
  aFileNameEx:= IncludePathDelimiter(WorkPath) + aConfigFile;
  if not SameFileName(aFileNameEx, aFileName) and SysUtils.FileExists(aFileNameEx) then
    Config.MergeFromFile(aFileNameEx);
  aFileNameEx:= IncludePathDelimiter(WorkPath) + 'fuse.conf';
  if SysUtils.FileExists(aFileNameEx) then
    Config.MergeFromFile(aFileNameEx);
  Config.MergeArguments;
  WorkPath := ExpandToPath(Config.ReadString('workpath', WorkPath), WorkPath);
  //The data folder: datapath= works like workpath= (relative names are read
  //from WorkPath); without the key the user's own data folder is used, and it
  //is made right away so the first high score never races the folder.
  DataPath := Trim(Config.ReadString('datapath', ''));
  if DataPath <> '' then
    DataPath := ExpandToPath(DataPath, WorkPath)
  else
    DataPath := DefaultDataPath;
  //Best effort: a datapath= that cannot be made must not stop the engine from
  //starting; the high-score writers are already best effort, so a missing
  //folder simply means scores are not stored this session.
  try
    ForceDirectories(DataPath);
  except
    //ignore: the folder stays missing and saves quietly do nothing
  end;
  //The extra module root for require(), exactly as typed. It is resolved
  //later, by ModuleRoot, because at this point the script's own folder is
  //not known yet - and a relative --modulepath= should be read the way the
  //user typed it, from the shell's folder.
  //The argument parser keeps a switch's leading dash, so --modulepath= lands
  //under '-modulepath'; a modulepath= line in tyro.conf lands without one.
  ModulePath := Trim(Config.ReadString('-modulepath', ''));
  if ModulePath = '' then
    ModulePath := Trim(Config.ReadString('modulepath', ''));
end;

function TTyroResources.GuessFileName(const FileName: string; InDirectory: string): string;
var
  s: string;
begin
  if not SysUtils.FileExists(FileName) or (ExtractFileDir(FileName) = '') then
  begin
    if (InDirectory <> '') then
    begin
      s := IncludePathDelimiter(InDirectory) + FileName;
      if SysUtils.FileExists(s) then
        exit(s);
    end;

    if (InDirectory = '') or (not SameFileName(Res.WorkPath, InDirectory)) then
    begin
      s := IncludePathDelimiter(Res.WorkPath) + FileName;
      if SysUtils.FileExists(s) then
        exit(s);
    end;

    s := IncludePathDelimiter(Res.WorkPath) + IncludePathDelimiter('assets') + FileName;
    if SysUtils.FileExists(s) then
      Exit(s);

    s := IncludePathDelimiter(Res.AppPath) + IncludePathDelimiter('assets') + FileName;
    if SysUtils.FileExists(s) then
      Exit(s);

    Result := FileName;
  end
  else
    Result := FileName;
end;

// True when AFileName resolves to a location inside ARoot. The name is fully
// expanded first, so relative names, "." / ".." segments and drive-relative forms
// cannot smuggle the target outside the root: the containment test is a plain
// case-insensitive prefix match on the two expanded paths, with a separator check
// so "C:\work" never matches "C:\workspace".
function TTyroResources.IsPathInside(const AFileName, ARoot: string): Boolean;
var
  AbsPath: string;
  AbsRoot: string;
begin
  Result := False;
  if (AFileName = '') or (ARoot = '') then
    Exit;
  // ExpandFileName resolves "..", relative and UNC forms to one absolute path
  AbsPath := ExcludeTrailingPathDelimiter(ExpandFileName(AFileName));
  AbsRoot := ExcludeTrailingPathDelimiter(ExpandFileName(IncludePathDelimiter(ARoot)));
  if SameFileName(AbsPath, AbsRoot) then
  begin
    // The root itself counts as inside
    Result := True;
    Exit;
  end;
  Result := (Length(AbsPath) > Length(AbsRoot)) and
    SameFileName(Copy(AbsPath, 1, Length(AbsRoot)), AbsRoot) and
    (AbsPath[Length(AbsRoot) + 1] = PathDelim);
end;

// True when AFileName resolves to a location inside the workspace (WorkPath).
function TTyroResources.IsPathInsideWorkspace(const AFileName: string): Boolean;
begin
  Result := IsPathInside(AFileName, WorkPath);
end;

// The extra require() root, resolved and existence-checked. A relative
// --modulepath= is read from where the shell stands first (which is what a
// user typing "tyro temp/x.tyro --modulepath=games/roadfighter" means), then
// from the workspace - the same two-step FindScriptOnCommandLine uses for the
// script itself.
function TTyroResources.ModuleRoot: string;
var
  aCandidate: string;
begin
  Result := '';
  if Trim(ModulePath) = '' then
    Exit;
  aCandidate := ExpandFileName(ModulePath);
  if not SysUtils.DirectoryExists(aCandidate) then
    aCandidate := ExpandToPath(ModulePath, WorkPath);
  if SysUtils.DirectoryExists(aCandidate) then
    Result := aCandidate;
end;

function TTyroResources.Find(const ResName, ResType: string): TTyroResource;
var
  i: Integer;
begin
  Result := nil;
  for i := 0 to Count - 1 do
  begin
    if SameText(Items[i].Name, ResName) and SameText(Items[i].ResType, ResType)  then
    begin
      Result := Items[i];
      break;
    end;
  end;
end;

procedure TTyroResources.Load;
var
  res: TTyroResource;
  aFontName: string;
  aFontSize: integer;
begin
  aFontName := Config.Sections.ReadString('font', 'font', cTyroDefaultFont);
  aFontName := GuessFileName(aFontName);
  if (aFontName = '') or not (SysUtils.FileExists(aFontName)) then
  begin
    res := Find('font', 'png');
    if res <> nil then
      Font.LoadFromString(res.ResData, 16)
    else
      Font.LoadDefault;
  end
  else
  begin
    aFontSize := Config.Sections.ReadInt64('font', 'size', 0);
    Font.LoadFromFile(aFontName, aFontSize);
  end;
end;

{ TTyroResource }

constructor TTyroResource.Create(const AResName, AResType: string; const AResData: rawbytestring);
begin
  inherited Create;
  Name := AResName;
  ResType := AResType;
  ResData := AResData;
end;

{ TTyroImageStore }

constructor TTyroImageStore.Create;
begin
  inherited Create;
  FItems := TDictionary<string, TTexture2D>.Create;
end;

destructor TTyroImageStore.Destroy;
begin
  Clear;
  FreeAndNil(FItems);
  inherited;
end;

function TTyroImageStore.Texture(const AFileName: string): TTexture2D;
var
  FileName: string;
  Img, Placeholder: TImage;
begin
  Result := Default(TTexture2D);
  if AFileName = '' then
    Exit;
  // The resolved path is the key, so two names for one file share one texture.
  FileName := Res.GuessFileName(AFileName);
  if FItems.TryGetValue(FileName, Result) then
    Exit;
  Result := Default(TTexture2D);
  Img := RayLib.LoadImage(PUTF8Char(UTF8String(FileName)));
  if RayLib.IsImageValid(Img) then
  begin
    Result := RayLib.LoadTextureFromImage(Img);
    if not RayLib.IsTextureValid(Result) then
      Result := Default(TTexture2D);
  end
  else
  begin
    //A magenta/black checker is impossible to miss in a kid's game, and it
    //keeps the game running so one missing PNG does not blank the screen.
    if Assigned(OnAssetMissing) then
      OnAssetMissing('Image not loaded: ' + AFileName +
        ' - put the file next to your script (showing a placeholder).')
    else
      WriteLn('Image not loaded: ' + AFileName);
    Placeholder := RayLib.GenImageChecked(32, 32, 4, 4,
      TColor.CreateRGBA($FFFF00FF), TColor.CreateRGBA($FF000000));
    if RayLib.IsImageValid(Placeholder) then
    begin
      Result := RayLib.LoadTextureFromImage(Placeholder);
      if not RayLib.IsTextureValid(Result) then
        Result := Default(TTexture2D);
      RayLib.UnloadImage(Placeholder);
    end;
  end;
  RayLib.UnloadImage(Img);
  // Even a failed file is kept (with the placeholder texture): the miss is
  // then reported once instead of once per frame.
  FItems.Add(FileName, Result);
end;

procedure TTyroImageStore.Clear;
var
  Tex: TTexture2D;
begin
  for Tex in FItems.Values do
    if Tex.id > 0 then
      RayLib.UnloadTexture(Tex);
  FItems.Clear;
end;

// Builds (once) the texture for one rectangle of a file with its alpha taken
// from a greyscale mask rectangle - the packed-atlas layout where a tile's
// silhouette sits beside it in the same image. Alpha is the mean of the mask
// pixel's red, green and blue, so a white mask is opaque and a black one is
// invisible, with greys in between.
//
// The result is cached under the file plus both rects: a level that draws the
// same 20 tiles thousands of times pays this per-pixel pass 20 times, at the
// first frame each tile appears, and never again.
function TTyroImageStore.MaskedTexture(const AFileName: string;
  const ARect, AMask: TRect): TTexture2D;
var
  FileName, Key: string;
  Source, Cropped, Masked: TImage;
  SrcData, MaskData: PByte;
  Sx, Sy, Mx, My, I, J, Alpha, RowBytes: Integer;
  P: PByte;
begin
  Result := Default(TTexture2D);
  if AFileName = '' then
    Exit;
  FileName := Res.GuessFileName(AFileName);
  Key := FileName + '|' + IntToStr(ARect.Left) + ',' + IntToStr(ARect.Top) + ',' +
    IntToStr(ARect.Width) + ',' + IntToStr(ARect.Height) + '|' +
    IntToStr(AMask.Left) + ',' + IntToStr(AMask.Top);
  if FItems.TryGetValue(Key, Result) then
    Exit;

  Result := Default(TTexture2D);
  Source := RayLib.LoadImage(PUTF8Char(UTF8String(FileName)));
  if not RayLib.IsImageValid(Source) then
  begin
    RayLib.UnloadImage(Source);
    FItems.Add(Key, Result);
    Exit;
  end;
  try
    // raylib only guarantees the byte order of a known format; ask for RGBA8
    // so the pointer arithmetic below is four bytes a pixel, red first.
    RayLib.ImageFormat(Source, Ord(PIXELFORMAT_UNCOMPRESSED_R8G8B8A8));
    SrcData := Source.Data;

    // Clamp the tile and the mask into the picture, so a stale .mg2 cannot
    // read outside it.
    Sx := ARect.Left;
    Sy := ARect.Top;
    if Sx < 0 then Sx := 0;
    if Sy < 0 then Sy := 0;
    if Sx >= Source.Width then Sx := Source.Width - 1;
    if Sy >= Source.Height then Sy := Source.Height - 1;
    Mx := AMask.Left;
    My := AMask.Top;
    if Mx < 0 then Mx := 0;
    if My < 0 then My := 0;

    Cropped := RayLib.ImageFromImage(Source,
      RectangleOf(Sx, Sy, ARect.Width, ARect.Height));
    if not RayLib.IsImageValid(Cropped) then
    begin
      RayLib.UnloadImage(Cropped);
      Exit;
    end;
    try
      RayLib.ImageFormat(Cropped, Ord(PIXELFORMAT_UNCOMPRESSED_R8G8B8A8));
      RowBytes := Source.Width * 4;
      for J := 0 to Cropped.Height - 1 do
      begin
        for I := 0 to Cropped.Width - 1 do
        begin
          Alpha := 255;
          if (Mx + I < Source.Width) and (My + J < Source.Height) then
          begin
            MaskData := SrcData + (My + J) * RowBytes + (Mx + I) * 4;
            // mean of red, green and blue - the original's own rule
            Alpha := (Integer(MaskData[0]) + Integer(MaskData[1]) +
              Integer(MaskData[2])) div 3;
          end;
          P := PByte(Cropped.Data) + J * Cropped.Width * 4 + I * 4;
          P[3] := Byte(Alpha);
        end;
      end;
      Result := RayLib.LoadTextureFromImage(Cropped);
      if not RayLib.IsTextureValid(Result) then
        Result := Default(TTexture2D);
    finally
      RayLib.UnloadImage(Cropped);
    end;
  finally
    RayLib.UnloadImage(Source);
  end;
  FItems.Add(Key, Result);
end;

{ TTyroTheme }

constructor TTyroTheme.Create;
begin
  //FBackgroundColor := TColor.CreateRGBA($0892D0FF);
  //FBackgroundColor := TColor.CreateRGBA($B0C4DEFF); //Light Steel Blue
  //FBackColor := TColor.CreateRGBA($77B5FEFF); //French Sky Blue
  World.BackColor := clCornflowerBlue;
  World.TextColor := clBlack;

  Window.BackColor := clFrenchSkyBlue;
  Window.TextColor := clBlack;
  Window.BorderColor := clBlack;

  Control.BackColor := clWhite;
  Control.TextColor := clBlack;
  Control.BorderColor := clBlue;

  Button.BackColor := clLightGray;
  Button.TextColor := clBlack;
  Button.BorderColor := clDarkGray;

  Editor.TextColor := clWhite;
  Editor.BackColor := clNearBlack;
  Editor.BorderColor := Control.BorderColor;
  Editor.GutterColor := clBlack;

  Border.Thin := 1;
  Border.Thick := 2;

  HighlightColor := clBlue;
  SelectionColor := clSkyBlue;
end;

initialization
  Lock := TmnCriticalSection.Create;
  ImageStore := TTyroImageStore.Create;
finalization
  FreeAndNil(ImageStore);
  FreeAndNil(Lock);
end.

