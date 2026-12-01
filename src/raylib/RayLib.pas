unit RayLib;
{$ifdef fpc}
{$mode delphi}
{.$packrecords c} //NO
{$else}
{$endif}
{$POINTERMATH ON}
{$M+}{$H+}{$A8}
{$MINENUMSIZE 4} //{$Z4} All enum must be sized as Integer
{**********************************************************************************************
*
*   raylib v6.2 - A simple and easy-to-use library to enjoy videogames programming (www.raylib.com)
*
*   FEATURES:
*       - NO external dependencies, all required libraries included with raylib
*       - Multiplatform: Windows, Linux, macOS, FreeBSD, Web, Android, Raspberry Pi, DRM native...
*       - Written in plain C code (C99) in PascalCase/camelCase notation
*       - Hardware accelerated with OpenGL (1.1, 2.1, 3.3, 4.3, ES2, ES3 - choose at compile)
*       - Software renderer optional, for systems with no GPU: [rlsw]
*       - Custom OpenGL abstraction layer (usable as standalone module): [rlgl]
*       - Multiple Fonts formats supported (TTF, OTF, FNT, BDF, Sprite fonts)
*       - Many texture formats supported, including compressed formats (DXT, ETC, ASTC)
*       - Full 3d support for 3d Shapes, Models, Billboards, Heightmaps and more!
*       - Flexible Materials system, supporting classic maps and PBR maps
*       - Animated 3D models supported (skeletal bones animation) (IQM, M3D, GLTF)
*       - Shaders support, including Model shaders and Postprocessing shaders
*       - Powerful math module for Vector, Matrix and Quaternion operations: [raymath]
*       - Audio loading and playing with streaming support (WAV, OGG, MP3, FLAC, QOA, XM, MOD)
*       - VR stereo rendering with configurable HMD device parameters
*       - Bindings to multiple programming languages available!
*
*   NOTES:
*       - One default Font is loaded on InitWindow()->LoadFontDefault() [core, text]
*       - One default Texture2D is loaded on rlglInit(), 1x1 white pixel R8G8B8A8 [rlgl] (OpenGL 3.3 or ES2)
*       - One default Shader is loaded on rlglInit()->rlLoadShaderDefault() [rlgl] (OpenGL 3.3 or ES2)
*       - One default RenderBatch is loaded on rlglInit()->rlLoadRenderBatch() [rlgl] (OpenGL 3.3 or ES2)
*
*   DEPENDENCIES:
*       [rcore] Depends on the selected platform backend, check rcore.c header for details
*       [rlgl] glad/glad_gles2 (David Herberth - github.com/Dav1dde/glad) for OpenGL extensions loading
*       [raudio] miniaudio (David Reid - github.com/mackron/miniaudio) for audio device/context management
*
*   OPTIONAL DEPENDENCIES (included):
*       [rcore] sinfl (Micha Mettke) for DEFLATE decompression algorithm
*       [rcore] sdefl (Micha Mettke) for DEFLATE compression algorithm
*       [rcore] rprand (Ramon Santamaria) for pseudo-random numbers generation
*       [rtextures] qoi (Dominic Szablewski - https://phoboslab.org) for QOI image management
*       [rtextures] stb_image (Sean Barrett) for images loading (BMP, TGA, PNG, JPEG, HDR...)
*       [rtextures] stb_image_write (Sean Barrett) for image writing (BMP, TGA, PNG, JPG)
*       [rtextures] stb_image_resize2 (Sean Barrett) for image resizing algorithms
*       [rtextures] stb_perlin (Sean Barrett) for Perlin Noise image generation
*       [rtextures] rltexgpu (Ramon Santamaria) for GPU-compressed texture formats
*       [rtext] stb_truetype (Sean Barrett) for ttf fonts loading
*       [rtext] stb_rect_pack (Sean Barrett) for rectangles packing
*       [rmodels] par_shapes (Philip Rideout) for parametric 3d shapes generation
*       [rmodels] tinyobj_loader_c (Syoyo Fujita) for models loading (OBJ, MTL)
*       [rmodels] cgltf (Johannes Kuhlmann) for models loading (glTF)
*       [rmodels] m3d (bzt) for models loading (M3D, https://bztsrc.gitlab.io/model3d)
*       [rmodels] vox_loader (Johann Nadalutti) for models loading (VOX)
*       [raudio] dr_wav (David Reid) for WAV audio file loading
*       [raudio] dr_flac (David Reid) for FLAC audio file loading
*       [raudio] dr_mp3 (David Reid) for MP3 audio file loading
*       [raudio] stb_vorbis (Sean Barrett) for OGG audio loading
*       [raudio] jar_xm (Joshua Reisenauer) for XM audio module loading
*       [raudio] jar_mod (Joshua Reisenauer) for MOD audio module loading
*       [raudio] qoa (Dominic Szablewski - https://phoboslab.org) for QOA audio management
*
*
*   LICENSE: zlib/libpng
*
*   raylib is licensed under an unmodified zlib/libpng license, which is an OSI-certified,
*   BSD-like license that allows static linking with closed source software:
*
 *   Copyright (c) 2013-2026 Ramon Santamaria (@raysan5)
*
*   This software is provided "as-is", without any express or implied warranty. In no event
*   will the authors be held liable for any damages arising from the use of this software.
*
*   Permission is granted to anyone to use this software for any purpose, including commercial
*   applications, and to alter it and redistribute it freely, subject to the following restrictions:
*
*     1. The origin of this software must not be misrepresented; you must not claim that you
*     wrote the original software. If you use this software in a product, an acknowledgment
*     in the product documentation would be appreciated but is not required.
*
*     2. Altered source versions must be plainly marked as such, and must not be misrepresented
*     as being the original software.
*
*     3. This notice may not be removed or altered from any source distribution.
***********************************************************************************************}

interface

{*
* I removed `packed` from records due Music example crashed
*
* TODO:
*       Change to use enum types inside functions
*}

{
  NOTICES: C to Pas
    float = single
    double = double
    long = LongInt
    unsigned int -> Cardinal
    const char *x -> const x: PUTF8Char
    unsigned char * -> PByte
}

uses
  Types, Classes, SysUtils,
  mnLibraries; // take it from github/parmaja/minilib

const
  RAYLIB_VERSION_MAJOR = 6;
  RAYLIB_VERSION_MINOR = 2;
  RAYLIB_VERSION_PATCH = 0;
  RAYLIB_VERSION = '6.2';

type
  PPUTF8Char = ^PUTF8Char;

  { TRGBAColor }

  // Color, 4 components, R8G8B8A8 (32bit)
  TRGBAColor = record
    Red: Byte; // Color red value
    Green: Byte; // Color green value
    Blue: Byte; // Color blue value
    Alpha: Byte; // Color alpha value
  end;

  { TColor }

  // Color, 4 components, R8G8B8A8 (32bit)
  //AColor := TColor.Create($010203FF);
  TColor = record
    class operator Implicit(a: Cardinal): TColor;
    class operator Implicit(a: TRGBAColor): TColor;

    class operator Explicit(a: TRGBAColor): TColor;
    class operator Explicit(a: Cardinal): TColor;

    class operator Equal(a, b: TColor) : Boolean;

    procedure SetRGB(AColor: TColor);

    case Cardinal of
      0: (Value: Cardinal);
      1: (RGBA: TRGBAColor);
  end;

  PColor = ^TColor;

  { TRGBAColorHelper }

  TRGBAColorHelper = record helper for TRGBAColor
    function ReplaceAlpha(AAlpha: Byte): TColor;
    function ReplaceRGB(AColor: TColor): TColor; //without alpha
  end;

  { TColorHelper }

  TColorHelper = record helper for TColor
    function SetAlpha(AAlpha: Byte): TColor;
    constructor Create(ARed, AGreen, ABlue, AAlpha: Byte);overload;
    constructor Create(RGBAColor: TRGBAColor); overload;
    //constructor Create(AValue: Cardinal); overload;
    constructor CreateRGBA(RGBA: Cardinal); overload; //stupid idea, but ok :P
    procedure Clear;
  end;

const
  // NOTE: We set some defines with some data types declared by raylib
  // Other modules (raymath, rlgl) also require some of those types, so,
  // to be able to use those other modules as standalone (not depending on raylib)
  // this defines are very useful for internal check and avoid type (re)definitions
{
  RL_COLOR_TYPE
  RL_RECTANGLE_TYPE
  RL_VECTOR2_TYPE
  RL_VECTOR3_TYPE
  RL_VECTOR4_TYPE
  RL_QUATERNION_TYPE
  RL_MATRIX_TYPE
}

  clLightGray: TRGBAColor = (Red: 200; Green: 200; Blue: 200; Alpha: 255);   // Light Gray
  clGray:      TRGBAColor = (Red: 130; Green: 130; Blue: 130; Alpha: 255);   // Gray
  clDarkGray:  TRGBAColor = (Red: 80; Green: 80; Blue: 80; Alpha: 255);      // Dark Gray
  clNearBlack: TRGBAColor = (Red: 15; Green: 15; Blue: 15; Alpha: 255);      // Near Black
  clYellow:    TRGBAColor = (Red: 253; Green: 249; Blue: 0; Alpha: 255);     // Yellow
  clGold:      TRGBAColor = (Red: 255; Green: 203; Blue: 0; Alpha: 255);     // Gold
  clOrange:    TRGBAColor = (Red: 255; Green: 161; Blue: 0; Alpha: 255);     // Orange
  clPink:      TRGBAColor = (Red: 255; Green: 109; Blue: 194; Alpha: 255);   // Pink
  clRed:       TRGBAColor = (Red: 230; Green: 41; Blue: 55; Alpha: 255);     // Red
  clMaroon:    TRGBAColor = (Red: 190; Green: 33; Blue: 55; Alpha: 255);     // Maroon
  clGreen:     TRGBAColor = (Red: 0; Green: 228; Blue: 48; Alpha: 255);      // Green
  clLime:      TRGBAColor = (Red: 0; Green: 158; Blue: 47; Alpha: 255);      // Lime
  clDarkgreen: TRGBAColor = (Red: 0; Green: 117; Blue: 44; Alpha: 255);      // Dark Green
  clSkyBlue:   TRGBAColor = (Red: 102; Green: 191; Blue: 255; Alpha: 255);   // Sky Blue
  clBlue:      TRGBAColor = (Red: 0; Green: 121; Blue: 241; Alpha: 255);     // Blue
  clDarkblue:  TRGBAColor = (Red: 0; Green: 82; Blue: 172; Alpha: 255);      // Dark Blue
  clPurple:    TRGBAColor = (Red: 200; Green: 122; Blue: 255; Alpha: 255);   // Purple
  clViolet:    TRGBAColor = (Red: 135; Green: 60; Blue: 190; Alpha: 255);    // Violet
  clDarkpurple:TRGBAColor = (Red: 112; Green: 31; Blue: 126; Alpha: 255);    // Dark Purple
  clBeige:     TRGBAColor = (Red: 211; Green: 176; Blue: 131; Alpha: 255);   // Beige
  clBrown:     TRGBAColor = (Red: 127; Green: 106; Blue: 79; Alpha: 255);    // Brown
  clDarkbrown: TRGBAColor = (Red: 76; Green: 63; Blue: 47; Alpha: 255);      // Dark Brown

  clWhite:     TRGBAColor = (Red: 255; Green: 255; Blue: 255; Alpha: 255);   // White
  clBlack:     TRGBAColor = (Red: 0; Green: 0; Blue: 0; Alpha: 255);         // Black
  clBlank:     TRGBAColor = (Red: 0; Green: 0; Blue: 0; Alpha: 0);           // Blank (Transparent)
  clMagenta:   TRGBAColor = (Red: 255; Green: 0; Blue: 255; Alpha: 255);     // Magenta
  clRayWhite:  TRGBAColor = (Red: 245; Green: 245; Blue: 245; Alpha: 255);   // My own White (raylib logo)

type
  // Vector2 type

  { TVector2 }

  // Vector2, 2 components
  TVector2 = record
    X: Single; // Vector x component
    Y: Single; // Vector y component
    constructor Create(AX, AY: Single); overload;
  end;
  PVector2 = ^TVector2;

  { TVector3 }

  // Vector3, 3 components
  TVector3 = record
    x: Single; // Vector x component
    y: Single; // Vector y component
    z: Single; // Vector z component
    constructor Create(AX, AY, AZ: Single); overload;
  end;
  PVector3 = ^TVector3;

  { TVector4 }

  // Vector4, 4 components
  TVector4 = record
    x: Single; // Vector x component
    y: Single; // Vector y component
    z: Single; // Vector z component
    w: Single; // Vector w component
  end;
  PVector4 = ^TVector4;

  // Quaternion, 4 components (Vector4 alias)
  TQuaternion = PVector4;

  // Matrix, 4x4 components, column major, OpenGL style, right-handed
  TMatrix = record
    m0, m4, m8, m12: Single; // Matrix first row (4 components)
    m1, m5, m9, m13: Single; // Matrix second row (4 components)
    m2, m6, m10, m14: Single; // Matrix third row (4 components)
    m3, m7, m11, m15: Single; // Matrix fourth row (4 components)
  end;
  PMatrix = ^TMatrix;

  { TRectangle }

  // Rectangle, 4 components
  TRectangle = record
    X: Single;       // Rectangle top-left corner position x
    Y: Single;       // Rectangle top-left corner position y
    Width: Single;   // Rectangle width
    Height: Single;  // Rectangle height
    constructor Create(AX, AY, AWidth, AHeight: Single);
  end;
  PRectangle = ^TRectangle;
  PPRectangle = ^PRectangle;

  // Image, pixel data stored in CPU memory (RAM)
  TImage = record
    Data: Pointer;     // Image raw data
    Width: Integer;    // Image base width
    Height: Integer;   // Image base height
    Mipmaps: Integer;  // Mipmap levels, 1 by default
    Format: Integer;   // Data format (PixelFormat type)
  end;
  PImage = ^TImage;

  // Texture, tex data stored in GPU memory (VRAM)
  TTexture = record
    ID: Cardinal;      // OpenGL texture id
    Width: Integer;    // Texture base width
    Height: Integer;   // Texture base height
    Mipmaps: Integer;  // Mipmap levels, 1 by default
    Format: Integer;   // Data format (PixelFormat type)
  end;
  PTexture = ^TTexture;

  // Texture2D, same as Texture
  TTexture2D = TTexture;
  PTexture2D = ^TTexture2D;

  // TextureCubemap, same as Texture
  TTextureCubemap = TTexture;
  PTextureCubemap = ^TTextureCubemap;

  // RenderTexture, fbo for texture rendering
  TRenderTexture = record
    ID: Cardinal;        // OpenGL Framebuffer Object (FBO) id
    Texture: TTexture;   // Color buffer attachment texture
    Depth: TTexture;     // Depth buffer attachment texture
  end;
  PRenderTexture = ^TRenderTexture;

  // RenderTexture2D, same as RenderTexture
  TRenderTexture2D = TRenderTexture;
  PRenderTexture2D = ^TRenderTexture;

  // NPatchInfo, n-patch layout info
  TNPatchInfo = record
    Source: TRectangle; // Texture source rectangle
    Left: Integer;         // Left border offset
    Top: Integer;          // Top border offset
    Right: Integer;        // Right border offset
    Bottom: Integer;       // Bottom border offset
    AType: Integer;        // Layout of the n-patch: 3x3, 1x3 or 3x1
  end;
  PNPatchInfo = ^TNPatchInfo;

  // GlyphInfo, font characters glyphs info
  TGlyphInfo = record
    Value: Integer;    // Character value (Unicode)
    OffsetX: Integer;  // Character offset X when drawing
    OffsetY: Integer;  // Character offset Y when drawing
    AdvanceX: Integer; // Character advance position X
    Image: TImage;     // Character image data
  end;
  PGlyphInfo = ^TGlyphInfo;

  // Font, font texture and GlyphInfo array data
  TFont = record
    BaseSize: Integer;       // Base size (default chars height)
    GlyphCount: Integer;     // Number of glyph characters
    GlyphPadding: Integer;   // Padding around the glyph characters
    Texture: TTexture2D;     // Texture atlas containing the glyphs
    Recs: PRectangle;        // Rectangles in texture for the glyphs
    Glyphs: PGlyphInfo;      // Glyphs info data
  end;
  PFont = ^TFont;

  // Camera, defines position/orientation in 3d space
  TCamera3D = record
    Position: TVector3;    // Camera position
    Target: TVector3;      // Camera target it looks-at
    Up: TVector3;          // Camera up vector (rotation over its axis)
    Fovy: Single;          // Camera field-of-view aperture in Y (degrees) in perspective, used as near plane height in world units in orthographic
    Projection: Integer;   // Camera projection: CAMERA_PERSPECTIVE or CAMERA_ORTHOGRAPHIC
  end;
  PCamera3D = ^TCamera3D;

  TCamera = TCamera3D;      // Camera type fallback, defaults to Camera3D
  PCamera = ^TCamera;

  // Camera2D, defines position/orientation in 2d space
  TCamera2D = record
    Offset: TVector2;       // Camera offset (screen space offset from window origin, unscaled by DPI, real pixel size)
    Target: TVector2;       // Camera target (world space target point that is mapped to screen space offset)
    Rotation: Single;       // Camera rotation in degrees (pivots around target)
    Zoom: Single;           // Camera zoom (scaling around target), must not be set to 0, set to 1.0f for no scale
  end;
  PCamera2D = ^TCamera2D;

  // Mesh, vertex data and vao/vbo
  TMesh = record
      VertexCount: Integer;        // Number of vertices stored in arrays
      TriangleCount: integer;      // Number of triangles stored (indexed or not)

      // Vertex attributes data
      Vertices: PSingle;        // Vertex position (XYZ - 3 components per vertex) (shader-location = 0)
      Texcoords: PSingle;       // Vertex texture coordinates (UV - 2 components per vertex) (shader-location = 1)
      Texcoords2: PSingle;      // Vertex texture second coordinates (UV - 2 components per vertex) (shader-location = 5)
      Normals: PSingle;         // Vertex normals (XYZ - 3 components per vertex) (shader-location = 2)
      Tangents: PSingle;        // Vertex tangents (XYZW - 4 components per vertex) (shader-location = 4)
      Colors: PByte;            // Vertex colors (RGBA - 4 components per vertex) (shader-location = 3)
      Indices: PWord;           // Vertex indices (in case vertex data comes indexed)

      // Skin data for animation
      BoneCount: Integer;       // Number of bones (MAX: 256 bones)
      BoneIndices: PByte;       // Vertex bone indices, up to 4 bones influence by vertex (skinning) (shader-location = 6)
      BoneWeights: PSingle;     // Vertex bone weight, up to 4 bones influence by vertex (skinning) (shader-location = 7)

      // Runtime animation vertex data (CPU skinning)
      // NOTE: In case of GPU skinning, not used, pointers are NULL
      AnimVertices: PSingle;    // Animated vertex positions (after bones transformations)
      AnimNormals: PSingle;     // Animated normals (after bones transformations)

      // OpenGL identifiers
      VaoID: Cardinal;     // OpenGL Vertex Array Object id
      VboID: PCardinal;    // OpenGL Vertex Buffer Objects id (default vertex data)
  end;
  PMesh = ^TMesh;

  // Shader
  TShader = record
    ID: Cardinal;         // Shader program id
    Locs: PInteger;       // Shader locations array (RL_MAX_SHADER_LOCATIONS)
  end;
  PShader = ^TShader;

  // MaterialMap
  TMaterialMap = record
    Texture: TTexture2D;   // Material map texture
    Color: TColor;         // Material map color
    Value: Single;         // Material map value
  end;
  PMaterialMap = ^TMaterialMap;

  // Material, includes shader and maps
  TMaterial = record
    Shader: TShader;        // Material shader
    Maps: PMaterialMap;     // Material maps array (MAX_MATERIAL_MAPS)
    Params: array[0..3] of Single;   // Material generic parameters (if required)
  end;
  PMaterial = ^TMaterial;

  // Transform, vertex transformation data
  TTransform = record
    Translation: TVector3;   // Translation
    Rotation: TQuaternion;   // Rotation
    Scale: TVector3;         // Scale
  end;
  PTransform = ^TTransform;
  PPTransform = ^PTransform;

  // Transform pointer, model animation pose
  // Anim pose, an array of Transform[]
  TModelAnimPose = PTransform;

  // Bone, skeletal animation bone
  TBoneInfo = record
    Name: array[0..31] of AnsiChar;  // Bone name
    Parent: Integer;                 // Bone parent
  end;
  PBoneInfo = ^TBoneInfo;

  // Skeleton, animation bones hierarchy
  TModelSkeleton = record
    BoneCount: Cardinal;       // Number of bones
    Bones: PBoneInfo;          // Bones information (skeleton)
    BindPose: TModelAnimPose;  // Bones base transformation (Transform[])
  end;
  PModelSkeleton = ^TModelSkeleton;

  // Model, meshes, materials and animation data
  TModel = record
    Transform: TMatrix;        // Local transform matrix

    MeshCount: Integer;        // Number of meshes
    MaterialCount: Integer;    // Number of materials
    Meshes: PMesh;             // Meshes array

    Materials: PMaterial;      // Materials array
    MeshMaterial: PInteger;    // Mesh material number

    // Animation data
    Skeleton: TModelSkeleton;  // Skeleton for animation

    // Runtime animation data (CPU/GPU skinning)
    CurrentPose: TModelAnimPose; // Current animation pose (Transform[])
    BoneMatrices: PMatrix;     // Bones animated transformation matrices
  end;
  PModel = ^TModel;

  // ModelAnimation, contains a full animation sequence
  TModelAnimation = record
    Name: array[0..31] of AnsiChar; // Animation name

    BoneCount: Cardinal;       // Number of bones (per pose)
    KeyframeCount: Integer;    // Number of animation key frames
    KeyframePoses: PPTransform; // Animation sequence keyframe poses [keyframe][pose]
  end;
  PModelAnimation = ^TModelAnimation;

  // Ray, ray for raycasting
  TRay = record
    Position: TVector3;        // Ray position (origin)
    Direction: TVector3;       // Ray direction (normalized)
  end;
  PRay = ^TRay;

  // RayCollision, ray hit information
  TRayCollision = record
    Hit: Boolean;              // Did the ray hit something?
    Distance: Single;          // Distance to the nearest hit
    Point: TVector3;           // Point of the nearest hit
    Normal: TVector3;          // Surface normal of hit
  end;
  PRayCollision = ^TRayCollision;

  // BoundingBox
  TBoundingBox = record
    Min: TVector3;             // Minimum vertex box-corner
    Max: TVector3;             // Maximum vertex box-corner
  end;
  PBoundingBox = ^TBoundingBox;

  // Wave, audio wave data
  TWave = record
    FrameCount: Cardinal;      // Total number of frames (considering channels)
    SampleRate: Cardinal;      // Frequency (samples per second)
    SampleSize: Cardinal;      // Bit depth (bits per sample): 8, 16, 32 (24 not supported)
    Channels: Cardinal;        // Number of channels (1-mono, 2-stereo, ...)
    Data: Pointer;             // Buffer data pointer
  end;
  PWave = ^TWave;

  // Opaque structs declaration
  // NOTE: Actual structs are defined internally in raudio module
  TrAudioBuffer = record
  end;
  PrAudioBuffer = ^TrAudioBuffer;

	TrAudioProcessor = record
	end;
	PrAudioProcessor = ^TrAudioProcessor;

  // AudioStream, custom audio stream
  TAudioStream = record
    Buffer: PrAudioBuffer;     // Pointer to internal data used by the audio system
    Processor: PrAudioProcessor; // Pointer to internal data processor, useful for audio effects

    SampleRate: Cardinal;       // Frequency (samples per second)
    SampleSize: Cardinal;       // Bit depth (bits per sample): 8, 16, 32 (24 not supported)
    Channels: Cardinal;         // Number of channels (1-mono, 2-stereo, ...)
  end;
  PAudioStream = ^TAudioStream;

  // Sound
  TSound = record
    Stream: TAudioStream;       // Audio stream
    FrameCount: Cardinal;       // Total number of frames (considering channels)
  end;
  PSound = ^TSound;

  // Music, audio stream, anything longer than ~10 seconds should be streamed
  TMusic = record
    Stream: TAudioStream;      // Audio stream
    FrameCount: Cardinal;      // Total number of frames (considering channels)
    Looping: Boolean;          // Music looping enable

    CtxType: Integer;          // Type of music context (audio filetype)
    CtxData: Pointer;          // Audio context data, depends on type
  end;
  PMusic = ^TMusic;

  // VrDeviceInfo, Head-Mounted-Display device parameters
  TVrDeviceInfo = record
    hResolution: Integer;                            // Horizontal resolution in pixels
    vResolution: Integer;                            // Vertical resolution in pixels
    hScreenSize: Single;                             // Horizontal size in meters
    vScreenSize: Single;                             // Vertical size in meters

    EyeToScreenDistance: Single;                     // Distance between eye and display in meters
    LensSeparationDistance: Single;                  // Lens separation distance in meters
    InterpupillaryDistance: Single;                  // IPD (distance between pupils) in meters
    LensDistortionValues: array[0..3] of Single;     // Lens distortion constant parameters
    ChromaAbCorrection: array[0..3] of Single;       // Chromatic aberration correction parameters
  end;
  PVrDeviceInfo = ^TVrDeviceInfo;

  // VrStereoConfig, VR stereo rendering configuration for simulator
  TVrStereoConfig = record
      projection: array[0..1] of TMatrix;           // VR projection matrices (per eye)
      ViewOffset: array[0..1] of TMatrix;           // VR view offset matrices (per eye)
      LeftLensCenter: array[0..1] of Single;        // VR left lens center
      RightLensCenter: array[0..1] of Single;       // VR right lens center
      LeftScreenCenter: array[0..1] of Single;      // VR left screen center
      RightScreenCenter: array[0..1] of Single;     // VR right screen center
      Scale: array[0..1] of Single;                 // VR distortion scale
      ScaleIn: array[0..1] of Single;               // VR distortion scale in
  end;
  PVrStereoConfig = ^TVrStereoConfig;

  // File path list
  TFilePathList = record
      Count: Cardinal;             // Filepaths entries count
      Paths: PPUTF8Char;           // Filepaths entries
  end;
	PFilePathList = ^TFilePathList;

  // Automation event
  TAutomationEvent = record
      Frame: Cardinal;                 // Event frame
      EventType: Cardinal;             // Event type (AutomationEventType)
      Params: array[0..3] of Integer;  // Event parameters (if required)
  end;
  PAutomationEvent = ^TAutomationEvent;

  // Automation event list
  TAutomationEventList = record
      Capacity: Cardinal;          // Events max entries (MAX_AUTOMATION_EVENTS)
      Count: Cardinal;             // Events entries count
      Events: PAutomationEvent;    // Events entries
  end;
  PAutomationEventList = ^TAutomationEventList;
  //----------------------------------------------------------------------------------
  // Enumerators Definition
  //----------------------------------------------------------------------------------
  // System/Window config flags
  // NOTE: Every bit registers one state (use it with bit masks)
  // By default all flags are set to 0
  TConfigFlag = (
	  FLAG_NONE               = 0,  // Not used
    FLAG_FULLSCREEN_MODE    = 1,  // $00000002,   // Set to run program in fullscreen
    FLAG_WINDOW_RESIZABLE   = 2,  // $00000004,   // Set to allow resizable window
    FLAG_WINDOW_UNDECORATED = 3,  // $00000008,   // Set to disable window decoration (frame and buttons)
    FLAG_WINDOW_TRANSPARENT = 4,  // $00000010,   // Set to allow transparent framebuffer
    FLAG_MSAA_4X_HINT       = 5,  // $00000020,   // Set to try enabling MSAA 4X
    FLAG_VSYNC_HINT         = 6,  // $00000040,   // Set to try enabling V-Sync on GPU
    FLAG_WINDOW_HIDDEN      = 7,  // $00000080,   // Set to hide window
    FLAG_WINDOW_ALWAYS_RUN  = 8,  // $00000100,   // Set to allow windows running while minimized
    FLAG_WINDOW_MINIMIZED   = 9,  // $00000200,   // Set to minimize window (iconify)
    FLAG_WINDOW_MAXIMIZED   = 10, // $00000400,   // Set to maximize window (expanded to monitor)
    FLAG_WINDOW_UNFOCUSED   = 11, // $00000800,   // Set to window non focused
    FLAG_WINDOW_TOPMOST     = 12, // $00001000,   // Set to window always on top
    FLAG_WINDOW_HIGHDPI     = 13, // $00002000,   // Set to support HighDPI
    FLAG_WINDOW_MOUSE_PASSTHROUGH = 14, // $00004000, // Set to support mouse passthrough, only supported when FLAG_WINDOW_UNDECORATED
    FLAG_BORDERLESS_WINDOWED_MODE = 15, // $00008000, // Set to run program in borderless windowed mode
    FLAG_INTERLACED_HINT    = 16 // $00010000    // Set to try enabling interlaced video format (for V3D)
  );
  TConfigFlags = set of TConfigFlag;

  // Trace log level
  // NOTE: Organized by priority level
  TTraceLogLevel = (
    LOG_ALL = 0,        // Display all logs
    LOG_TRACE,          // Trace logging, intended for internal use only
    LOG_DEBUG,          // Debug logging, used for internal debugging, it should be disabled on release builds
    LOG_INFO,           // Info logging, used for program execution info
    LOG_WARNING,        // Warning logging, used on recoverable failures
    LOG_ERROR,          // Error logging, used on unrecoverable failures
    LOG_FATAL,          // Fatal logging, used to abort program: exit(EXIT_FAILURE)
    LOG_NONE            // Disable logging
  );
  TTraceLogLevels = set of TTraceLogLevel;
  PTraceLogLevels = ^TTraceLogLevels;

//TKeyboardKey
  TKeyboardKey = (
    KEY_NULL            = 0,        // Key: NULL, used for no key pressed
    KEY_APOSTROPHE      = 39,       // Key: '
    KEY_COMMA           = 44,       // Key: ,
    KEY_MINUS           = 45,       // Key: -
    KEY_PERIOD          = 46,       // Key: .
    KEY_SLASH           = 47,       // Key: /
    KEY_ZERO            = 48,       // Key: 0
    KEY_ONE             = 49,       // Key: 1
    KEY_TWO             = 50,       // Key: 2
    KEY_THREE           = 51,       // Key: 3
    KEY_FOUR            = 52,       // Key: 4
    KEY_FIVE            = 53,       // Key: 5
    KEY_SIX             = 54,       // Key: 6
    KEY_SEVEN           = 55,       // Key: 7
    KEY_EIGHT           = 56,       // Key: 8
    KEY_NINE            = 57,       // Key: 9
    KEY_SEMICOLON       = 59,       // Key: ;
    KEY_EQUAL           = 61,       // Key: =
    KEY_A               = 65,       // Key: A | a
    KEY_B               = 66,       // Key: B | b
    KEY_C               = 67,       // Key: C | c
    KEY_D               = 68,       // Key: D | d
    KEY_E               = 69,       // Key: E | e
    KEY_F               = 70,       // Key: F | f
    KEY_G               = 71,       // Key: G | g
    KEY_H               = 72,       // Key: H | h
    KEY_I               = 73,       // Key: I | i
    KEY_J               = 74,       // Key: J | j
    KEY_K               = 75,       // Key: K | k
    KEY_L               = 76,       // Key: L | l
    KEY_M               = 77,       // Key: M | m
    KEY_N               = 78,       // Key: N | n
    KEY_O               = 79,       // Key: O | o
    KEY_P               = 80,       // Key: P | p
    KEY_Q               = 81,       // Key: Q | q
    KEY_R               = 82,       // Key: R | r
    KEY_S               = 83,       // Key: S | s
    KEY_T               = 84,       // Key: T | t
    KEY_U               = 85,       // Key: U | u
    KEY_V               = 86,       // Key: V | v
    KEY_W               = 87,       // Key: W | w
    KEY_X               = 88,       // Key: X | x
    KEY_Y               = 89,       // Key: Y | y
    KEY_Z               = 90,       // Key: Z | z
    KEY_LEFT_BRACKET    = 91,       // Key: [
    KEY_BACKSLASH       = 92,       // Key: '\'
    KEY_RIGHT_BRACKET   = 93,       // Key: ]
    KEY_GRAVE           = 96,       // Key: `
    // Function keys
    KEY_SPACE           = 32,       // Key: Space
    KEY_ESCAPE          = 256,      // Key: Esc
    KEY_ENTER           = 257,      // Key: Enter
    KEY_TAB             = 258,      // Key: Tab
    KEY_BACKSPACE       = 259,      // Key: Backspace
    KEY_INSERT          = 260,      // Key: Ins
    KEY_DELETE          = 261,      // Key: Del
    KEY_RIGHT           = 262,      // Key: Cursor right
    KEY_LEFT            = 263,      // Key: Cursor left
    KEY_DOWN            = 264,      // Key: Cursor down
    KEY_UP              = 265,      // Key: Cursor up
    KEY_PAGE_UP         = 266,      // Key: Page up
    KEY_PAGE_DOWN       = 267,      // Key: Page down
    KEY_HOME            = 268,      // Key: Home
    KEY_END             = 269,      // Key: End
    KEY_CAPS_LOCK       = 280,      // Key: Caps lock
    KEY_SCROLL_LOCK     = 281,      // Key: Scroll down
    KEY_NUM_LOCK        = 282,      // Key: Num lock
    KEY_PRINT_SCREEN    = 283,      // Key: Print screen
    KEY_PAUSE           = 284,      // Key: Pause
    KEY_F1              = 290,      // Key: F1
    KEY_F2              = 291,      // Key: F2
    KEY_F3              = 292,      // Key: F3
    KEY_F4              = 293,      // Key: F4
    KEY_F5              = 294,      // Key: F5
    KEY_F6              = 295,      // Key: F6
    KEY_F7              = 296,      // Key: F7
    KEY_F8              = 297,      // Key: F8
    KEY_F9              = 298,      // Key: F9
    KEY_F10             = 299,      // Key: F10
    KEY_F11             = 300,      // Key: F11
    KEY_F12             = 301,      // Key: F12
    KEY_LEFT_SHIFT      = 340,      // Key: Shift left
    KEY_LEFT_CONTROL    = 341,      // Key: Control left
    KEY_LEFT_ALT        = 342,      // Key: Alt left
    KEY_LEFT_SUPER      = 343,      // Key: Super left
    KEY_RIGHT_SHIFT     = 344,      // Key: Shift right
    KEY_RIGHT_CONTROL   = 345,      // Key: Control right
    KEY_RIGHT_ALT       = 346,      // Key: Alt right
    KEY_RIGHT_SUPER     = 347,      // Key: Super right
    KEY_KB_MENU         = 348,      // Key: KB menu
    // Keypad keys
    KEY_KP_0            = 320,      // Key: Keypad 0
    KEY_KP_1            = 321,      // Key: Keypad 1
    KEY_KP_2            = 322,      // Key: Keypad 2
    KEY_KP_3            = 323,      // Key: Keypad 3
    KEY_KP_4            = 324,      // Key: Keypad 4
    KEY_KP_5            = 325,      // Key: Keypad 5
    KEY_KP_6            = 326,      // Key: Keypad 6
    KEY_KP_7            = 327,      // Key: Keypad 7
    KEY_KP_8            = 328,      // Key: Keypad 8
    KEY_KP_9            = 329,      // Key: Keypad 9
    KEY_KP_DECIMAL      = 330,      // Key: Keypad .
    KEY_KP_DIVIDE       = 331,      // Key: Keypad /
    KEY_KP_MULTIPLY     = 332,      // Key: Keypad *
    KEY_KP_SUBTRACT     = 333,      // Key: Keypad -
    KEY_KP_ADD          = 334,      // Key: Keypad +
    KEY_KP_ENTER        = 335,      // Key: Keypad Enter
    KEY_KP_EQUAL        = 336,      // Key: Keypad =
    // Android key buttons
    KEY_BACK            = 4,        // Key: Android back button
    KEY_MENU            = 5,       // Key: Android menu button
    KEY_VOLUME_UP       = 24,       // Key: Android volume up button
    KEY_VOLUME_DOWN     = 25        // Key: Android volume down button
  );

type
  // Mouse buttons
  TMouseButton = (
    MOUSE_BUTTON_LEFT    = 0,       // Mouse button left
    MOUSE_BUTTON_RIGHT   = 1,       // Mouse button right
    MOUSE_BUTTON_MIDDLE  = 2,       // Mouse button middle (pressed wheel)
    MOUSE_BUTTON_SIDE    = 3,       // Mouse button side (advanced mouse device)
    MOUSE_BUTTON_EXTRA   = 4,       // Mouse button extra (advanced mouse device)
    MOUSE_BUTTON_FORWARD = 5,       // Mouse button forward (advanced mouse device)
    MOUSE_BUTTON_BACK    = 6       // Mouse button back (advanced mouse device)
  );

  // Mouse cursor
  TMouseCursor = (
    MOUSE_CURSOR_DEFAULT       = 0,     // Default pointer shape
    MOUSE_CURSOR_ARROW         = 1,     // Arrow shape
    MOUSE_CURSOR_IBEAM         = 2,     // Text writing cursor shape
    MOUSE_CURSOR_CROSSHAIR     = 3,     // Cross shape
    MOUSE_CURSOR_POINTING_HAND = 4,     // Pointing hand cursor
    MOUSE_CURSOR_RESIZE_EW     = 5,     // Horizontal resize/move arrow shape
    MOUSE_CURSOR_RESIZE_NS     = 6,     // Vertical resize/move arrow shape
    MOUSE_CURSOR_RESIZE_NWSE   = 7,     // Top-left to bottom-right diagonal resize/move arrow shape
    MOUSE_CURSOR_RESIZE_NESW   = 8,     // The top-right to bottom-left diagonal resize/move arrow shape
    MOUSE_CURSOR_RESIZE_ALL    = 9,     // The omnidirectional resize/move cursor shape
    MOUSE_CURSOR_NOT_ALLOWED   = 10     // The operation-not-allowed shape
  );

  // Gamepad Buttons
  TGamepadButton = (
    GAMEPAD_BUTTON_UNKNOWN = 0,         // Unknown button, just for error checking
    GAMEPAD_BUTTON_LEFT_FACE_UP,        // Gamepad left DPAD up button
    GAMEPAD_BUTTON_LEFT_FACE_RIGHT,     // Gamepad left DPAD right button
    GAMEPAD_BUTTON_LEFT_FACE_DOWN,      // Gamepad left DPAD down button
    GAMEPAD_BUTTON_LEFT_FACE_LEFT,      // Gamepad left DPAD left button
    GAMEPAD_BUTTON_RIGHT_FACE_UP,       // Gamepad right button up (i.e. PS3: Triangle, Xbox: Y)
    GAMEPAD_BUTTON_RIGHT_FACE_RIGHT,    // Gamepad right button right (i.e. PS3: Circle, Xbox: B)
    GAMEPAD_BUTTON_RIGHT_FACE_DOWN,     // Gamepad right button down (i.e. PS3: Cross, Xbox: A)
    GAMEPAD_BUTTON_RIGHT_FACE_LEFT,     // Gamepad right button left (i.e. PS3: Square, Xbox: X)
    GAMEPAD_BUTTON_LEFT_TRIGGER_1,      // Gamepad top/back trigger left (first), it could be a trailing button
    GAMEPAD_BUTTON_LEFT_TRIGGER_2,      // Gamepad top/back trigger left (second), it could be a trailing button
    GAMEPAD_BUTTON_RIGHT_TRIGGER_1,     // Gamepad top/back trigger right (first), it could be a trailing button
    GAMEPAD_BUTTON_RIGHT_TRIGGER_2,     // Gamepad top/back trigger right (second), it could be a trailing button
    GAMEPAD_BUTTON_MIDDLE_LEFT,         // Gamepad center buttons, left one (i.e. PS3: Select)
    GAMEPAD_BUTTON_MIDDLE,              // Gamepad center buttons, middle one (i.e. PS3: PS, Xbox: XBOX)
    GAMEPAD_BUTTON_MIDDLE_RIGHT,        // Gamepad center buttons, right one (i.e. PS3: Start)
    GAMEPAD_BUTTON_LEFT_THUMB,          // Gamepad joystick pressed button left
    GAMEPAD_BUTTON_RIGHT_THUMB          // Gamepad joystick pressed button right
  );

  // Gamepad axis
  TGamepadAxis = (
    GAMEPAD_AXIS_LEFT_X        = 0,     // Gamepad left stick X axis
    GAMEPAD_AXIS_LEFT_Y        = 1,     // Gamepad left stick Y axis
    GAMEPAD_AXIS_RIGHT_X       = 2,     // Gamepad right stick X axis
    GAMEPAD_AXIS_RIGHT_Y       = 3,     // Gamepad right stick Y axis
    GAMEPAD_AXIS_LEFT_TRIGGER  = 4,     // Gamepad back trigger left, pressure level: [1..-1]
    GAMEPAD_AXIS_RIGHT_TRIGGER = 5      // Gamepad back trigger right, pressure level: [1..-1]
  );

  // Material map index
  TMaterialMapIndex = (
      MATERIAL_MAP_ALBEDO = 0,        // Albedo material (same as: MATERIAL_MAP_DIFFUSE)
      MATERIAL_MAP_METALNESS,         // Metalness material (same as: MATERIAL_MAP_SPECULAR)
      MATERIAL_MAP_NORMAL,            // Normal material
      MATERIAL_MAP_ROUGHNESS,         // Roughness material
      MATERIAL_MAP_OCCLUSION,         // Ambient occlusion material
      MATERIAL_MAP_EMISSION,          // Emission material
      MATERIAL_MAP_HEIGHT,            // Heightmap material
      MATERIAL_MAP_CUBEMAP,           // Cubemap material (NOTE: Uses GL_TEXTURE_CUBE_MAP)
      MATERIAL_MAP_IRRADIANCE,        // Irradiance material (NOTE: Uses GL_TEXTURE_CUBE_MAP)
      MATERIAL_MAP_PREFILTER,         // Prefilter material (NOTE: Uses GL_TEXTURE_CUBE_MAP)
      MATERIAL_MAP_BRDF               // Brdf material
  );

  //MATERIAL_MAP_DIFFUSE  =    MATERIAL_MAP_ALBEDO;
  //MATERIAL_MAP_SPECULAR =    MATERIAL_MAP_METALNESS;

  // Shader location index
  TShaderLocationIndex = (
    SHADER_LOC_VERTEX_POSITION = 0, // Shader location: vertex attribute: position
    SHADER_LOC_VERTEX_TEXCOORD01,   // Shader location: vertex attribute: texcoord01
    SHADER_LOC_VERTEX_TEXCOORD02,   // Shader location: vertex attribute: texcoord02
    SHADER_LOC_VERTEX_NORMAL,       // Shader location: vertex attribute: normal
    SHADER_LOC_VERTEX_TANGENT,      // Shader location: vertex attribute: tangent
    SHADER_LOC_VERTEX_COLOR,        // Shader location: vertex attribute: color
    SHADER_LOC_MATRIX_MVP,          // Shader location: matrix uniform: model-view-projection
    SHADER_LOC_MATRIX_VIEW,         // Shader location: matrix uniform: view (camera transform)
    SHADER_LOC_MATRIX_PROJECTION,   // Shader location: matrix uniform: projection
    SHADER_LOC_MATRIX_MODEL,        // Shader location: matrix uniform: model (transform)
    SHADER_LOC_MATRIX_NORMAL,       // Shader location: matrix uniform: normal
    SHADER_LOC_VECTOR_VIEW,         // Shader location: vector uniform: view
    SHADER_LOC_COLOR_DIFFUSE,       // Shader location: vector uniform: diffuse color
    SHADER_LOC_COLOR_SPECULAR,      // Shader location: vector uniform: specular color
    SHADER_LOC_COLOR_AMBIENT,       // Shader location: vector uniform: ambient color
    SHADER_LOC_MAP_ALBEDO,          // Shader location: sampler2d texture: albedo (same as: SHADER_LOC_MAP_DIFFUSE)
    SHADER_LOC_MAP_METALNESS,       // Shader location: sampler2d texture: metalness (same as: SHADER_LOC_MAP_SPECULAR)
    SHADER_LOC_MAP_NORMAL,          // Shader location: sampler2d texture: normal
    SHADER_LOC_MAP_ROUGHNESS,       // Shader location: sampler2d texture: roughness
    SHADER_LOC_MAP_OCCLUSION,       // Shader location: sampler2d texture: occlusion
    SHADER_LOC_MAP_EMISSION,        // Shader location: sampler2d texture: emission
    SHADER_LOC_MAP_HEIGHT,          // Shader location: sampler2d texture: height
    SHADER_LOC_MAP_CUBEMAP,         // Shader location: samplerCube texture: cubemap
    SHADER_LOC_MAP_IRRADIANCE,      // Shader location: samplerCube texture: irradiance
    SHADER_LOC_MAP_PREFILTER,       // Shader location: samplerCube texture: prefilter
    SHADER_LOC_MAP_BRDF,             // Shader location: sampler2d texture: brdf
    SHADER_LOC_VERTEX_BONEIDS,      // Shader location: vertex attribute: bone indices
    SHADER_LOC_VERTEX_BONEWEIGHTS,  // Shader location: vertex attribute: bone weights
    SHADER_LOC_MATRIX_BONETRANSFORMS, // Shader location: matrix attribute: bone transforms (animation)
    SHADER_LOC_VERTEX_INSTANCETRANSFORM // Shader location: vertex attribute: instance transforms
  );

{const
  LOC_MAP_DIFFUSE  =    TShaderLocationIndex.LOC_MAP_ALBEDO;
  LOC_MAP_SPECULAR =    TShaderLocationIndex.LOC_MAP_METALNESS;} //TODO

  // Shader uniform data types
  TShaderUniformDataType = (
    SHADER_UNIFORM_FLOAT = 0,       // Shader uniform type: float
    SHADER_UNIFORM_VEC2,            // Shader uniform type: vec2 (2 float)
    SHADER_UNIFORM_VEC3,            // Shader uniform type: vec3 (3 float)
    SHADER_UNIFORM_VEC4,            // Shader uniform type: vec4 (4 float)
    SHADER_UNIFORM_INT,             // Shader uniform type: int
    SHADER_UNIFORM_IVEC2,           // Shader uniform type: ivec2 (2 int)
    SHADER_UNIFORM_IVEC3,           // Shader uniform type: ivec3 (3 int)
    SHADER_UNIFORM_IVEC4,           // Shader uniform type: ivec4 (4 int)
    SHADER_UNIFORM_UINT,            // Shader uniform type: unsigned int
    SHADER_UNIFORM_UIVEC2,          // Shader uniform type: uivec2 (2 unsigned int)
    SHADER_UNIFORM_UIVEC3,          // Shader uniform type: uivec3 (3 unsigned int)
    SHADER_UNIFORM_UIVEC4,          // Shader uniform type: uivec4 (4 unsigned int)
    SHADER_UNIFORM_SAMPLER2D        // Shader uniform type: sampler2d
  );

  // Shader attribute data types
  TShaderAttributeDataType = (
      SHADER_ATTRIB_FLOAT = 0,        // Shader attribute type: float
      SHADER_ATTRIB_VEC2,             // Shader attribute type: vec2 (2 float)
      SHADER_ATTRIB_VEC3,             // Shader attribute type: vec3 (3 float)
      SHADER_ATTRIB_VEC4              // Shader attribute type: vec4 (4 float)
  );

  // Pixel formats
  // NOTE: Support depends on OpenGL version and platform
  TPixelFormat = (
    PIXELFORMAT_UNCOMPRESSED_GRAYSCALE = 1, // 8 bit per pixel (no alpha)
    PIXELFORMAT_UNCOMPRESSED_GRAY_ALPHA,    // 8*2 bpp (2 channels)
    PIXELFORMAT_UNCOMPRESSED_R5G6B5,        // 16 bpp
    PIXELFORMAT_UNCOMPRESSED_R8G8B8,        // 24 bpp
    PIXELFORMAT_UNCOMPRESSED_R5G5B5A1,      // 16 bpp (1 bit alpha)
    PIXELFORMAT_UNCOMPRESSED_R4G4B4A4,      // 16 bpp (4 bit alpha)
    PIXELFORMAT_UNCOMPRESSED_R8G8B8A8,      // 32 bpp
    PIXELFORMAT_UNCOMPRESSED_R32,           // 32 bpp (1 channel - float)
    PIXELFORMAT_UNCOMPRESSED_R32G32B32,     // 32*3 bpp (3 channels - float)
    PIXELFORMAT_UNCOMPRESSED_R32G32B32A32,  // 32*4 bpp (4 channels - float)
    PIXELFORMAT_UNCOMPRESSED_R16,           // 16 bpp (1 channel - half float)
    PIXELFORMAT_UNCOMPRESSED_R16G16B16,     // 16*3 bpp (3 channels - half float)
    PIXELFORMAT_UNCOMPRESSED_R16G16B16A16,  // 16*4 bpp (4 channels - half float)
    PIXELFORMAT_COMPRESSED_DXT1_RGB,        // 4 bpp (no alpha)
    PIXELFORMAT_COMPRESSED_DXT1_RGBA,       // 4 bpp (1 bit alpha)
    PIXELFORMAT_COMPRESSED_DXT3_RGBA,       // 8 bpp
    PIXELFORMAT_COMPRESSED_DXT5_RGBA,       // 8 bpp
    PIXELFORMAT_COMPRESSED_ETC1_RGB,        // 4 bpp
    PIXELFORMAT_COMPRESSED_ETC2_RGB,        // 4 bpp
    PIXELFORMAT_COMPRESSED_ETC2_EAC_RGBA,   // 8 bpp
    PIXELFORMAT_COMPRESSED_PVRT_RGB,        // 4 bpp
    PIXELFORMAT_COMPRESSED_PVRT_RGBA,       // 4 bpp
    PIXELFORMAT_COMPRESSED_ASTC_4x4_RGBA,   // 8 bpp
    PIXELFORMAT_COMPRESSED_ASTC_8x8_RGBA    // 2 bpp
  );

  // Texture parameters: filter mode
  // NOTE 1: Filtering considers mipmaps if available in the texture
  // NOTE 2: Filter is accordingly set for minification and magnification
  TTextureFilter = (
    TEXTURE_FILTER_POINT = 0,               // No filter, just pixel approximation
    TEXTURE_FILTER_BILINEAR,                // Linear filtering
    TEXTURE_FILTER_TRILINEAR,               // Trilinear filtering (linear with mipmaps)
    TEXTURE_FILTER_ANISOTROPIC_4X,          // Anisotropic filtering 4x
    TEXTURE_FILTER_ANISOTROPIC_8X,          // Anisotropic filtering 8x
    TEXTURE_FILTER_ANISOTROPIC_16X         // Anisotropic filtering 16x
  );

  // Texture parameters: wrap mode
  TTextureWrap = (
    TEXTURE_WRAP_REPEAT = 0,                // Repeats texture in tiled mode
    TEXTURE_WRAP_CLAMP,                     // Clamps texture to edge pixel in tiled mode
    TEXTURE_WRAP_MIRROR_REPEAT,             // Mirrors and repeats the texture in tiled mode
    TEXTURE_WRAP_MIRROR_CLAMP               // Mirrors and clamps to border the texture in tiled mode
  );

  // Cubemap layout
  TCubemapLayout = (
    CUBEMAP_LAYOUT_AUTO_DETECT = 0,         // Automatically detect layout type
    CUBEMAP_LAYOUT_LINE_VERTICAL,           // Layout is defined by a vertical line with faces
    CUBEMAP_LAYOUT_LINE_HORIZONTAL,         // Layout is defined by a horizontal line with faces
    CUBEMAP_LAYOUT_CROSS_THREE_BY_FOUR,     // Layout is defined by a 3x4 cross with cubemap faces
    CUBEMAP_LAYOUT_CROSS_FOUR_BY_THREE     // Layout is defined by a 4x3 cross with cubemap faces
  );

  // Font type, defines generation method
  TFontType = (
    FONT_DEFAULT = 0,       // Default font generation, anti-aliased
    FONT_BITMAP,            // Bitmap font generation, no anti-aliasing
    FONT_SDF                // SDF font generation, requires external shader
  );

  // Color blending modes (pre-defined)
  TBlendMode = (
    BLEND_ALPHA = 0,        // Blend textures considering alpha (default)
    BLEND_ADDITIVE,         // Blend textures adding colors
    BLEND_MULTIPLIED,       // Blend textures multiplying colors
    BLEND_ADD_COLORS,       // Blend textures adding colors (alternative)
    BLEND_SUBTRACT_COLORS,  // Blend textures subtracting colors (alternative)
    BLEND_ALPHA_PREMULTIPLY,// Blend premultiplied textures considering alpha
    BLEND_CUSTOM,           // Blend textures using custom src/dst factors (use rlSetBlendFactors())
    BLEND_CUSTOM_SEPARATE   // Blend textures using custom rgb/alpha separate src/dst factors (use rlSetBlendFactorsSeparate())
  );

  // Gesture
  // NOTE: Provided as bit-wise flags to enable only desired gestures
  TGestureType = (
    GESTURE_NONE        = 0,        // No gesture
    GESTURE_TAP         = 1,        // Tap gesture
    GESTURE_DOUBLETAP   = 2,        // Double tap gesture
    GESTURE_HOLD        = 4,        // Hold gesture
    GESTURE_DRAG        = 8,        // Drag gesture
    GESTURE_SWIPE_RIGHT = 16,       // Swipe right gesture
    GESTURE_SWIPE_LEFT  = 32,       // Swipe left gesture
    GESTURE_SWIPE_UP    = 64,       // Swipe up gesture
    GESTURE_SWIPE_DOWN  = 128,      // Swipe down gesture
    GESTURE_PINCH_IN    = 256,      // Pinch in gesture
    GESTURE_PINCH_OUT   = 512       // Pinch out gesture
  );

  // Camera system modes
  TCameraMode = (
    CAMERA_CUSTOM = 0,              // Camera custom, controlled by user (UpdateCamera() does nothing)
    CAMERA_FREE,                    // Camera free mode
    CAMERA_ORBITAL,                 // Camera orbital, around target, zoom supported// Camera orbital, around target, zoom supported
    CAMERA_FIRST_PERSON,            // Camera first person
    CAMERA_THIRD_PERSON             // Camera third person
  );

  // Camera projection
  TCameraProjection = (
    CAMERA_PERSPECTIVE = 0,         // Perspective projection
    CAMERA_ORTHOGRAPHIC             // Orthographic projection
  );

  // N-patch layout
  TNPatchLayout = (
    NPATCH_NINE_PATCH = 0,          // Npatch layout: 3x3 tiles
    NPATCH_THREE_PATCH_VERTICAL,    // Npatch layout: 1x3 tiles
    NPATCH_THREE_PATCH_HORIZONTAL   // Npatch layout: 3x1 tiles
  );

  //TODO zaher, check params/arg please
  // Callbacks to hook some internal functions
  // WARNING: These callbacks are intended for advanced users
  TTraceLogCallback = procedure(LogType: Integer; Text: PUTF8Char; Args: Pointer); cdecl;
  // FileIO: Load binary data
  TLoadFileDataCallback = function(FileName: PUTF8Char; var dataSize: Integer): PByte; cdecl;
  // FileIO: Save binary data
  TSaveFileDataCallback = function(FileName: PUTF8Char; const data: Pointer; dataSize: Integer): Boolean; cdecl;
  // FileIO: Load text data
  TLoadFileTextCallback = function(FileName: PUTF8Char): PUTF8Char; cdecl;
  // FileIO: Save text data
  TSaveFileTextCallback = procedure(FileName: PUTF8Char; text: PUTF8Char); cdecl;

//------------------------------------------------------------------------------------
// Global Variables Definition
//------------------------------------------------------------------------------------
// It's lonely here...

//------------------------------------------------------------------------------------
// Window and Graphics Device Functions (Module: core)
//------------------------------------------------------------------------------------

var
  { Window-related functions }

  // Initialize window and OpenGL context
  InitWindow: procedure(Width: Integer; Height: Integer; const Title: PUTF8Char); cdecl = nil;
  // Close window and unload OpenGL context
  CloseWindow: procedure; cdecl = nil;
  // Check if application should close (KEY_ESCAPE pressed or windows close icon clicked)
  WindowShouldClose: function: Boolean; cdecl = nil;
  // Check if window has been initialized successfully
  IsWindowReady: function: Boolean; cdecl = nil;
  // Check if window is currently fullscreen
  IsWindowFullscreen: function: Boolean; cdecl = nil;
  // Check if window is currently hidden
  IsWindowHidden: function: Boolean; cdecl = nil;
  // Check if window is currently minimized
  IsWindowMinimized: function: Boolean; cdecl = nil;
  // Check if window is currently maximized
  IsWindowMaximized: function: Boolean; cdecl = nil;
  // Check if window is currently focused
  IsWindowFocused: function: Boolean; cdecl = nil;
  // Check if window has been resized last frame
  IsWindowResized: function: Boolean; cdecl = nil;
  // Check if one specific window flag is enabled
  IsWindowState: function(flag: TConfigFlags): Boolean; cdecl = nil;
  // Set window configuration state using flags
  SetWindowState: procedure(flag: TConfigFlags); cdecl = nil;
  // Clear window configuration state flags
  ClearWindowState: procedure(flag: TConfigFlags); cdecl = nil;
  // Toggle window state: fullscreen/windowed, resizes monitor to match window resolution
  ToggleFullscreen: procedure; cdecl = nil;
  // Toggle window state: borderless windowed, resizes window to match monitor resolution
  ToggleBorderlessWindowed: procedure; cdecl = nil;
  // Set window state: maximized, if resizable
  MaximizeWindow: procedure; cdecl = nil;
  // Set window state: minimized, if resizable
  MinimizeWindow: procedure; cdecl = nil;
  // Restore window from being minimized/maximized
  RestoreWindow : procedure; cdecl = nil;
  // Set icon for window (single image, RGBA 32bit)
  SetWindowIcon: procedure(image: TImage); cdecl = nil;
  // Set icon for window (multiple images, RGBA 32bit)
  SetWindowIcons: procedure(images: PImage; Count: Integer); cdecl = nil;
  // Set title for window
  SetWindowTitle: procedure(const title: PUTF8Char); cdecl = nil;
  // Set window position on screen
  SetWindowPosition: procedure(x: Integer; y: Integer); cdecl = nil;
  // Set monitor for the current window
  SetWindowMonitor: procedure(monitor: Integer); cdecl = nil;
  // Set window minimum dimensions (for FLAG_WINDOW_RESIZABLE)
  SetWindowMinSize: procedure(width: Integer; height: Integer); cdecl = nil;
  // Set window maximum dimensions (for FLAG_WINDOW_RESIZABLE)
  SetWindowMaxSize: procedure(width: Integer; height: Integer); cdecl = nil;
  // Set window dimensions
  SetWindowSize: procedure(width: Integer; height: Integer); cdecl = nil;
  // Set window opacity [0.0f..1.0f] (only PLATFORM_DESKTOP)
  SetWindowOpacity: procedure(Opacity: Single); cdecl = nil;
  // Set window focused
  SetWindowFocused: procedure; cdecl = nil;
  // Get native window handle
  GetWindowHandle: function: Pointer; cdecl = nil;
  // Get current screen width
  GetScreenWidth: function: Integer; cdecl = nil;
  // Get current screen height
  GetScreenHeight: function: Integer; cdecl = nil;
  // Get current render width (it considers HiDPI)
  GetRenderWidth: function: Integer; cdecl = nil;
  // Get current render height (it considers HiDPI)
  GetRenderHeight: function: Integer; cdecl = nil;
  // Get number of connected monitors
  GetMonitorCount: function: Integer; cdecl = nil;
  // Get current monitor where window is placed
  GetCurrentMonitor: function(): Integer; cdecl = nil;
  // Get specified monitor position
  GetMonitorPosition: function(monitor: Integer): TVector2; cdecl = nil;
  // Get specified monitor width (current video mode used by monitor)
  GetMonitorWidth: function(monitor: Integer): Integer; cdecl = nil;
  // Get specified monitor height (current video mode used by monitor)
  GetMonitorHeight: function(monitor: Integer): Integer; cdecl = nil;
  // Get primary monitor physical width in millimetres
  GetMonitorPhysicalWidth: function(monitor: Integer): Integer; cdecl = nil;
  // Get primary monitor physical height in millimetres
  GetMonitorPhysicalHeight: function(monitor: Integer): Integer; cdecl = nil;
  // Get specified monitor refresh rate
  GetMonitorRefreshRate: function(monitor: Integer): Integer; cdecl = nil;
  // Get window position XY on monitor
  GetWindowPosition: function(monitor: Integer): TVector2; cdecl = nil;
  // Get window scale DPI factor
  GetWindowScaleDPI: function(monitor: Integer): TVector2; cdecl = nil;
  // Get the human-readable, UTF-8 encoded name of the specified monitor
  GetMonitorName: function(monitor: Integer): PUTF8Char; cdecl = nil;
  // Set clipboard text content
  SetClipboardText: procedure(const text: PUTF8Char); cdecl = nil;
  // Get clipboard text content
  GetClipboardText: function: PUTF8Char; cdecl = nil;
  // Get clipboard image content
  GetClipboardImage: function(): TImage; cdecl = nil;

  // Enable waiting for events on EndDrawing(), no automatic event polling
  EnableEventWaiting: procedure(); cdecl = nil;
  // Disable waiting for events on EndDrawing(), automatic events polling
  DisableEventWaiting: procedure(); cdecl = nil;

  { Cursor-related functions }

  // Show cursor
  ShowCursor: procedure; cdecl = nil;
  // Hide cursor
  HideCursor: procedure; cdecl = nil;
  // Check if cursor is not visible
  IsCursorHidden: function: Boolean; cdecl = nil;
  // Enable cursor (unlock cursor)
  EnableCursor: procedure; cdecl = nil;
  // Disable cursor (lock cursor)
  DisableCursor: procedure; cdecl = nil;
  // Check if cursor is on the current screen.
  IsCursorOnScreen: function: Boolean; cdecl = nil;

  { Drawing-related functions }

  // Clear background (framebuffer) to color
  ClearBackground: procedure(color: TColor); cdecl = nil;
  // Begin canvas (framebuffer) drawing
  BeginDrawing: procedure; cdecl = nil;
  // End canvas (framebuffer) drawing and swap buffers (double buffering)
  EndDrawing: procedure; cdecl = nil;
  // Begin 2D mode with custom camera (2D)
  BeginMode2D: procedure(Camera: TCamera2D); cdecl = nil;
  // End 2D mode with custom camera
  EndMode2D: procedure; cdecl = nil;
  // Begin 3D mode with custom camera (3D)
  BeginMode3D: procedure(Camera: TCamera3D); cdecl = nil;
  // End 3D mode and returns to default 2D orthographic mode
  EndMode3D: procedure; cdecl = nil;
  // Begin drawing to render texture
  BeginTextureMode: procedure(Target: TRenderTexture2D); cdecl = nil;
  // End drawing to render texture
  EndTextureMode: procedure; cdecl = nil;

  // Begin custom shader drawing
  BeginShaderMode: procedure(Shader: TShader); cdecl = nil;
  // End custom shader drawing (use default shader)
  EndShaderMode: procedure; cdecl = nil;
  // Begin blending mode (alpha, additive, multiplied, subtract, custom)
  BeginBlendMode: procedure(mode: integer); cdecl = nil;
  // End blending mode (reset to default: alpha blending)
  EndBlendMode: procedure; cdecl = nil;
  // Separate blend factors: the RGB channels and the alpha channel get their
  // own source/destination factors. The single-factor form above applies
  // SRC_ALPHA to the alpha channel too, which squares the coverage when
  // painting into a render texture (a + A(1-a) becomes a*a + A(1-a)).
  rlSetBlendFactorsSeparate: procedure(glSrcRGB, glDstRGB, glSrcAlpha,
    glDstAlpha, glEqRGB, glEqAlpha: Integer); cdecl = nil;
  // Begin scissor mode (define screen area for following drawing)
  BeginScissorMode: procedure(x: Integer; y: Integer; width: Integer; height: Integer); cdecl = nil;
  // End scissor mode
  EndScissorMode: procedure; cdecl = nil;
  // Begin stereo rendering (requires VR simulator)
  BeginVrStereoMode: procedure(Config: TVrStereoConfig); cdecl = nil;
  // End stereo rendering (requires VR simulator)
  EndVrStereoMode: procedure; cdecl = nil;

  // VR stereo config functions for VR simulator
  // Load VR stereo config for VR simulator device parameters
  LoadVrStereoConfig: function(Device: TVrDeviceInfo): TVrStereoConfig; cdecl = nil;
  // Unload VR stereo config
  UnloadVrStereoConfig: procedure(Config: TVrStereoConfig); cdecl = nil;

  // Shader management functions
  // NOTE: Shader functionality is not available on OpenGL 1.1
  // Load shader from files and bind default locations
  LoadShader: function(vsFileName: PUTF8Char; fsFileName: PUTF8Char): TShader; cdecl = nil;
  // Load shader from code strings and bind default locations
  LoadShaderFromMemory: function(vsCode: PUTF8Char; fsCode: PUTF8Char): TShader; cdecl = nil;
  // Check if shader is valid (loaded on GPU)
  IsShaderValid: function(Shader: TShader): Boolean; cdecl = nil;
  // Get shader uniform location
  GetShaderLocation: function(Shader: TShader; UniformName: PUTF8Char): integer; cdecl = nil;
  // Get shader attribute location
  GetShaderLocationAttrib: function(Shader: TShader; AttribName: PUTF8Char): integer; cdecl = nil;
  // Set shader uniform value
  SetShaderValue: procedure(Shader: TShader; LocIndex: Integer; Value: PUTF8Char; uniformType: Integer); cdecl = nil;
  // Set shader uniform value vector
  SetShaderValueV: procedure(Shader: TShader; LocIndex: Integer; var Value, UniformType: Integer; Count: Integer); cdecl = nil;
  // Set shader uniform value (matrix 4x4)
  SetShaderValueMatrix: procedure(Shader: TShader; locIndex: Integer; mat: TMatrix); cdecl = nil;
  // Set shader uniform value and bind the texture (sampler2d)
  SetShaderValueTexture: procedure(Shader: TShader; LocIndex: Integer; Texture: TTexture2D); cdecl = nil;
  // Unload shader from GPU memory (VRAM)
  UnloadShader: procedure(Shader: TShader); cdecl = nil;

  // Screen-space-related functions

  // Returns a ray trace from mouse position
  //GetMouseRay: function(mousePosition: TVector2; camera: TCamera): TRay; cdecl = nil;
  // Get a ray trace from screen position (i.e mouse)
  GetScreenToWorldRay: function(Position: TVector2; Camera: TCamera): TRay; cdecl = nil;
  // Get a ray trace from screen position (i.e mouse) in a viewport
  GetScreenToWorldRayEx: function(Position: TVector2; Camera: TCamera; Width, Height: Integer): TRay; cdecl = nil;

  // Get screen space position for a 3d world space position
  GetWorldToScreen: function(Position: TVector3; camera: TCamera): TVector2; cdecl = nil;
  // Get sized screen space position for a 3d world space position
  GetWorldToScreenEx: function(position: TVector3; camera: TCamera; width: Integer; height: Integer): TVector2; cdecl = nil;
  // Get screen space position for a 2d camera world space position
  GetWorldToScreen2D: function(position: TVector2; camera: TCamera2D): TVector2; cdecl = nil;
  // Get world space position for a 2d camera screen space position
  GetScreenToWorld2D: function(Position: TVector2; Camera: TCamera2D): TVector2; cdecl = nil;
  // Get camera transform matrix (view matrix)
  GetCameraMatrix: function(Camera: TCamera): TMatrix; cdecl = nil;
  // Get camera 2d transform matrix
  GetCameraMatrix2D: function(Camera: TCamera2D): TMatrix; cdecl = nil;

  { Timing-related functions }

  // Set target FPS (maximum)
  SetTargetFPS: procedure(fps: Integer); cdecl = nil;
  // Get time in seconds for last frame drawn (delta time)
  GetFrameTime: function: Single; cdecl = nil;
  // Get elapsed time in seconds since InitWindow()
  GetTime: function: Double; cdecl = nil;
  // Get current FPS
  GetFPS: function: Integer; cdecl = nil;

  // Custom frame control functions
  // NOTE: Those functions are intended for advanced users that want full control over the frame processing
  // By default EndDrawing() does this job: draws everything + SwapScreenBuffer() + manage frame timing + PollInputEvents()
  // To avoid that behaviour and control frame processes manually, enable in config.h: SUPPORT_CUSTOM_FRAME_CONTROL
  SwapScreenBuffer: procedure; cdecl = nil;                               // Swap back buffer with front buffer (screen drawing)
  PollInputEvents: procedure; cdecl = nil;                                // Register all input events
  WaitTime: procedure(seconds: Double); cdecl = nil;                      // Wait for some time (halt program execution)

  { Random values generation functions }

  // Set the seed for the random number generator
  SetRandomSeed: procedure(Seed: Cardinal); cdecl = nil;
  // Get a random value between min and max (both included)
  GetRandomValue: function(min: Integer; max: Integer): Integer; cdecl = nil;
  // Load random values sequence, no values repeated
  LoadRandomSequence: function(count: Cardinal;min: Integer; max: Integer): PInteger; cdecl = nil;
  // Unload random values sequence
  UnloadRandomSequence: procedure(sequence: PInteger); cdecl = nil;

  { Misc. functions }

  // Takes a screenshot of current screen (filename extension defines format)
  TakeScreenshot: procedure(const fileName: PUTF8Char); cdecl = nil;
  // Set init configuration flags (view FLAGS)
  SetConfigFlags: procedure(flags: TConfigFlags); cdecl = nil;
  // Open URL with default system browser (if available)
  OpenURL: procedure(const url: PUTF8Char); cdecl = nil;

  // NOTE: Following functions implemented in module [utils]
  //------------------------------------------------------------------
  // Show trace log messages (LOG_DEBUG, LOG_INFO, LOG_WARNING, LOG_ERROR)
  TraceLog: procedure(logType: Integer; const text: PUTF8Char) varargs; cdecl = nil;
  // Set the current threshold (minimum) log level
  SetTraceLogLevel: procedure(logType: TTraceLogLevels); cdecl = nil;

  // Internal memory allocator
  MemAlloc: function(Size: Cardinal): Pointer; cdecl = nil;
  // Internal memory reallocator
  MemRealloc: procedure(Ptr: Pointer; Size: Cardinal); cdecl = nil;
  // Internal memory free
  MemFree: procedure(ptr: Pointer); cdecl = nil;

  // Set custom callbacks
  // WARNING: Callbacks setup is intended for advanced users
  // Set custom trace log
  SetTraceLogCallback: procedure(callback: TTraceLogCallback); cdecl = nil;
  // Set custom file binary data loader
  SetLoadFileDataCallback: procedure(callback: TLoadFileDataCallback); cdecl = nil;
  // Set custom file binary data saver
  SetSaveFileDataCallback: procedure(callback: TSaveFileDataCallback); cdecl = nil;
  // Set custom file text data loader
  SetLoadFileTextCallback: procedure(callback: TLoadFileTextCallback); cdecl = nil;
  // Set custom file text data saver
  SetSaveFileTextCallback: procedure(callback: TSaveFileTextCallback); cdecl = nil;

  { Files management functions }

  // Load file data as byte array (read)
  LoadFileData: function(const fileName: PUTF8Char; var dataSize: Integer): PByte; cdecl = nil;
  // Unload file data allocated by LoadFileData()
  UnloadFileData: procedure(Data: PByte); cdecl = nil;
  // Save data to file from byte array (write), returns true on success
  SaveFileData: procedure(const fileName: PUTF8Char; const data: Pointer; dataSize: Integer); cdecl = nil;
  // Export data to code (.h), returns true on success
  ExportDataAsCode: function(Data: PByte; dataSize: Integer; const fileName: PUTF8Char): Boolean; cdecl = nil;
  // Load text data from file (read), returns a '\0' terminated string
  LoadFileText: function(const fileName: PUTF8Char): PUTF8Char; cdecl = nil;
  // Unload file text data allocated by LoadFileText()
  UnloadFileText: procedure(Text: PUTF8Char); cdecl = nil;
  // Save text data to file (write), string must be '\0' terminated
  SaveFileText: procedure(const fileName: PUTF8Char; text: PUTF8Char); cdecl = nil;
  //------------------------------------------------------------------

  // File system functions
  // Rename file (if exists), returns 0 on success
  FileRename: function(const fileName: PUTF8Char; const fileRename: PUTF8Char): Integer; cdecl = nil;
  // Remove file (if exists), returns 0 on success
  FileRemove: function(const fileName: PUTF8Char): Integer; cdecl = nil;
  // Copy file from one path to another, dstPath created if it doesn't exist, returns 0 on success
  FileCopy: function(const srcPath: PUTF8Char; const dstPath: PUTF8Char): Integer; cdecl = nil;
  // Move file from one directory to another, dstPath created if it doesn't exist, returns 0 on success
  FileMove: function(const srcPath: PUTF8Char; const dstPath: PUTF8Char): Integer; cdecl = nil;
  // Replace text in an existing file, returns 0 on success
  FileTextReplace: function(const fileName: PUTF8Char; const search: PUTF8Char; const replacement: PUTF8Char): Integer; cdecl = nil;
  // Find text in existing file, returns -1 if index not found or index otherwise
  FileTextFindIndex: function(const fileName: PUTF8Char; const search: PUTF8Char): Integer; cdecl = nil;
  // Check if file exists
  FileExists: function(const fileName: PUTF8Char): Boolean; cdecl = nil;
  // Check if directory path exists
  DirectoryExists: function(const dirPath: PUTF8Char): Boolean; cdecl = nil;
  // Check file extension (recommended include point: .png, .wav)
  IsFileExtension: function(const fileName: PUTF8Char; const ext: PUTF8Char): Boolean; cdecl = nil;
  // Check if file path (file or directory) is hidden by OS
  IsFileHidden: function(const filePath: PUTF8Char): Boolean; cdecl = nil;
  // Get file length in bytes (NOTE: GetFileSize() conflicts with windows.h)
  GetFileLength: function(const fileName: PUTF8Char): Integer; cdecl = nil;
  // Get pointer to extension for a filename string (includes dot: '.png')
  GetFileExtension: function(const fileName: PUTF8Char): PUTF8Char; cdecl = nil;
  // Get pointer to filename for a path string
  GetFileName: function(const filePath: PUTF8Char): PUTF8Char; cdecl = nil;
  // Get filename string without extension (uses static string)
  GetFileNameWithoutExt: function(const filePath: PUTF8Char): PUTF8Char; cdecl = nil;
  // Get full path for a provided fileName with path (uses static string)
  GetDirectoryPath: function(const filePath: PUTF8Char): PUTF8Char; cdecl = nil;
  // Get previous directory path for a provided path (uses static string)
  GetPrevDirectoryPath: function(const dirPath: PUTF8Char): PUTF8Char; cdecl = nil;
  // Get current working directory (uses static string)
  GetWorkingDirectory: function: PUTF8Char; cdecl = nil;
  // Get the directory of the running application (uses static string)
  GetApplicationDirectory: function: PUTF8Char; cdecl = nil;
  // Create directories (including full path requested), returns 0 on success
  MakeDirectory: function(const dirPath: PUTF8Char): Integer; cdecl = nil;
  // Change working directory, returns 0 on success
  ChangeDirectory: function(const dir: PUTF8Char): Integer; cdecl = nil;
  // Check if provided path points to a file
  IsPathFile: function(const Dir: PUTF8Char): Boolean; cdecl = nil;
  // Check if provided path points to a directory
  IsPathDirectory: function(const Dir: PUTF8Char): Boolean; cdecl = nil;
  // Check if provided path is an absolute path
  IsPathAbsolute: function(const Dir: PUTF8Char): Boolean; cdecl = nil;
  // Check if fileName is valid for the platform/OS
  IsFileNameValid: function(const FileName: PUTF8Char): Boolean; cdecl = nil;
  // Load directory filepaths, files and directories, no subdirs scan
  LoadDirectoryFiles: function(const dirPath: PUTF8Char): TFilePathList; cdecl = nil;
  // Load directory filepaths with extension filtering and subdir scan; some filters available: '*.*','FILES*','DIRS*'
  LoadDirectoryFilesEx: function(const basePath:PUTF8Char; const filter: PUTF8Char; scanSubdirs: Boolean): TFilePathList; cdecl = nil;
  // Unload filepaths
  UnloadDirectoryFiles: procedure(files: TFilePathList); cdecl = nil;
  // Check if file has been dropped into window
  IsFileDropped: function: Boolean; cdecl = nil;
  // Load dropped filepaths
  LoadDroppedFiles: function: TFilePathList; cdecl = nil;
  // Unload dropped filepaths
  UnloadDroppedFiles: procedure(files: TFilePathList); cdecl = nil;
  // Get file modification time (last write time)
  GetFileModTime: function(const fileName: PUTF8Char): LongInt; cdecl = nil;
  // Get the file count in a directory
  GetDirectoryFileCount: function(const dirPath: PUTF8Char): Cardinal; cdecl = nil;
  // Get the file count in a directory with extension filtering and recursive directory scan. Use 'DIR' in the filter string to include directories in the result
  GetDirectoryFileCountEx: function(const basePath: PUTF8Char; const filter: PUTF8Char; scanSubdirs: Boolean): Cardinal; cdecl = nil;

  // Compression/Encoding functionality
  // Compress data (DEFLATE algorithm), memory must be MemFree()
  CompressData: function(data: PByte; dataSize: Integer; compDataSize: PInteger): PByte; cdecl = nil;
  // Decompress data (DEFLATE algorithm), memory must be MemFree()
  DecompressData: function(compData: PByte; compDataSize: Integer; dataSize: PInteger): PByte; cdecl = nil;
  // Encode data to Base64 string, memory must be MemFree()
  EncodeDataBase64: function({$ifdef fpc}constref{$else}const[ref]{$endif} Data; dataSize: Integer; OutputSize: PInteger): PByte; cdecl = nil;  //TODO zaher, check it by example please
  // Decode Base64 string data, memory must be MemFree()
  DecodeDataBase64: function(Data: PByte; outputSize: PInteger): PByte; cdecl = nil;  //TODO zaher, check it by example please
  // Compute CRC32 hash code
  ComputeCRC32: function(const Data: PByte; dataSize: Integer): Cardinal; cdecl = nil;
  // Compute MD5 hash code, returns static int[4] (16 bytes)
  ComputeMD5: function(const Data: PByte; dataSize: Integer): PCardinal; cdecl = nil;
  // Compute SHA1 hash code, returns static int[5] (20 bytes)
  ComputeSHA1: function(const Data: PByte; dataSize: Integer): PCardinal; cdecl = nil;
  // Compute SHA256 hash code, returns static int[8] (32 bytes)
  ComputeSHA256: function(const Data: PByte; dataSize: Integer): PCardinal; cdecl = nil;

  { Automation events functionality }

  // Load automation events list from file, NULL for empty list, capacity = MAX_AUTOMATION_EVENTS
  LoadAutomationEventList: function(const FileName: PUTF8Char): TAutomationEventList; cdecl = nil;
  // Unload automation events list from file
  UnloadAutomationEventList: procedure(List: TAutomationEventList); cdecl = nil;
  // Export automation events list as text file
  ExportAutomationEventList: function(List: TAutomationEventList; FileName: PUTF8char): Boolean; cdecl = nil;
  // Set automation event list to record to
  SetAutomationEventList: procedure(List: PAutomationEventList); cdecl = nil;
  // Set automation event internal base frame to start recording
  SetAutomationEventBaseFrame: procedure(Frame: Integer); cdecl = nil;
  // Start recording automation events (AutomationEventList must be set)
  StartAutomationEventRecording: procedure; cdecl = nil;
  // Stop recording automation events
  StopAutomationEventRecording: procedure; cdecl = nil;
  // Play a recorded automation event
  PlayAutomationEvent: procedure(Event: TAutomationEvent); cdecl = nil;

//------------------------------------------------------------------------------------
// Input Handling Functions (Module: core)
//------------------------------------------------------------------------------------

  { Input-related functions: keyboard }

  // Check if key has been pressed once
  IsKeyPressed: function(key: TKeyboardKey): Boolean; cdecl = nil;
  // Check if key has been pressed again
  IsKeyPressedRepeat: function(key: TKeyboardKey): Boolean; cdecl = nil;
  // Check if key is being pressed
  IsKeyDown: function(key: TKeyboardKey): Boolean; cdecl = nil;
  // Check if key has been released once
  IsKeyReleased: function(key: TKeyboardKey): Boolean; cdecl = nil;
  // Check if key is NOT being pressed
  IsKeyUp: function(key: TKeyboardKey): Boolean; cdecl = nil;
  // Get key pressed, call it multiple times for chars queued, returns 0 when the queue is empty
  GetKeyPressed: function: TKeyboardKey; cdecl = nil;
  // Get char pressed (unicode), call it multiple times for chars queued, returns 0 when the queue is empty
  GetCharPressed: function: Integer; cdecl = nil;
  // Get name of a QWERTY key on the current keyboard layout (eg returns string 'q' for KEY_A on an AZERTY keyboard)
  GetKeyName: function(key: Integer): PUTF8Char; cdecl = nil;
  // Set a custom key to exit program (default is ESC)
  SetExitKey: procedure(key: Integer); cdecl = nil;

  // Input-related functions: gamepads

  // Check if gamepad is available
  IsGamepadAvailable: function(gamepad: Integer): Boolean; cdecl = nil;
  // Get gamepad internal name id
  GetGamepadName: function(gamepad: Integer): PUTF8Char; cdecl = nil;
  // Check if gamepad button has been pressed once
  IsGamepadButtonPressed: function(gamepad: Integer; button: Integer): Boolean; cdecl = nil;
   // Check if gamepad button is being pressed
  IsGamepadButtonDown: function(gamepad: Integer; button: Integer): Boolean; cdecl = nil;
  // Check if gamepad button has been released once
  IsGamepadButtonReleased: function(gamepad: Integer; button: Integer): Boolean; cdecl = nil;
  // Check if gamepad button is NOT being pressed
  IsGamepadButtonUp: function(gamepad: Integer; button: Integer): Boolean; cdecl = nil;
  // Get the last gamepad button pressed
  GetGamepadButtonPressed: function: Integer; cdecl = nil;
  // Return gamepad axis count for a gamepad
  GetGamepadAxisCount: function(gamepad: Integer): Integer; cdecl = nil;
  // Return axis movement value for a gamepad axis
  GetGamepadAxisMovement: function(gamepad: Integer; axis: Integer): Single; cdecl = nil;
  // Set internal gamepad mappings (SDL_GameControllerDB)
  SetGamepadMappings: function(mappings: PUTF8Char): Integer; cdecl = nil;
  // Set gamepad vibration for both motors (duration in seconds)
  SetGamepadVibration: procedure(gamepad: Integer; leftMotor: Single; rightMotor: Single; duration: Single); cdecl = nil;

  { Input-related functions: mouse }

  // Check if mouse button has been pressed once
  IsMouseButtonPressed: function(button: TMouseButton): Boolean; cdecl = nil;
  // Check if mouse button is being pressed
  IsMouseButtonDown: function(button: TMouseButton): Boolean; cdecl = nil;
  // Check if mouse button has been released once
  IsMouseButtonReleased: function(button: TMouseButton): Boolean; cdecl = nil;
  // Check if mouse button is NOT being pressed
  IsMouseButtonUp: function(button: TMouseButton): Boolean; cdecl = nil;
  // Get mouse position X
  GetMouseX: function: Integer; cdecl = nil;
  // Get mouse position Y
  GetMouseY: function: Integer; cdecl = nil;
  // Get mouse position XY
  GetMousePosition: function: TVector2; cdecl = nil;
  // Get mouse delta between frames
  GetMouseDelta: function: TVector2; cdecl = nil;
  // Set mouse position XY
  SetMousePosition: procedure(x: Integer; y: Integer); cdecl = nil;
  // Set mouse offset
  SetMouseOffset: procedure(offsetX: Integer; offsetY: Integer); cdecl = nil;
  // Set mouse scaling
  SetMouseScale: procedure(scaleX: Single; scaleY: Single); cdecl = nil;
  // Get mouse wheel movement for X or Y, whichever is larger
  GetMouseWheelMove: function: Single; cdecl = nil;
  // Get mouse wheel movement for both X and Y
  GetMouseWheelMoveV: function: TVector2; cdecl = nil;
  // Set mouse cursor
  SetMouseCursor: procedure(Cursor: TMouseCursor); cdecl = nil;

  { Input-related functions: touch }

  // Get touch position X for touch point 0 (relative to screen size)
  GetTouchX: function: Integer; cdecl = nil;
  // Get touch position Y for touch point 0 (relative to screen size)
  GetTouchY: function: Integer; cdecl = nil;
  // Get touch position XY for a touch point index (relative to screen size)
  GetTouchPosition: function(index: Integer): TVector2; cdecl = nil;
  // Get touch point identifier for provided index
  GetTouchPointId: function(index: Integer): Integer; cdecl = nil;
  // Get number of touch points
  GetTouchPointCount: function: Integer; cdecl = nil;

//------------------------------------------------------------------------------------
// Gestures and Touch Handling Functions (Module: rgestures)
//------------------------------------------------------------------------------------

  // Enable a set of gestures using flags
  SetGesturesEnabled: procedure(Flags: Cardinal); cdecl = nil;
  // Check if gesture has been detected
  IsGestureDetected: function(gesture: Cardinal): Boolean; cdecl = nil;
  // Get latest detected gesture
  GetGestureDetected: function: Integer; cdecl = nil;
  // Get gesture hold time in seconds
  GetGestureHoldDuration: function: Single; cdecl = nil;
  // Get gesture drag vector
  GetGestureDragVector: function: TVector2; cdecl = nil;
  // Get gesture drag angle
  GetGestureDragAngle: function: Single; cdecl = nil;
  // Get gesture pinch delta
  GetGesturePinchVector: function: TVector2; cdecl = nil;
  // Get gesture pinch angle
  GetGesturePinchAngle: function: Single; cdecl = nil;

//------------------------------------------------------------------------------------
// Camera System Functions (Module: rcamera)
//------------------------------------------------------------------------------------

  // Update camera position for selected mode
  UpdateCamera: procedure(Camera: PCamera; Mode: TCameraMode); cdecl = nil;
  // Update camera movement/rotation
  UpdateCameraPro: procedure(Camera: PCamera; Movement, Rotation: TVector3; Zoom: Single); cdecl = nil;

//------------------------------------------------------------------------------------
// Basic Shapes Drawing Functions (Module: shapes)
//------------------------------------------------------------------------------------
  // Set texture and rectangle to be used on shapes drawing
  // NOTE: It can be useful when using basic shapes and one single font,
  // defining a font char white rectangle would allow drawing everything in a single draw call

  // Set texture and rectangle to be used on shapes drawing
  SetShapesTexture: procedure(texture: TTexture2D; rec: TRectangle); cdecl = nil;
  // Get texture that is used for shapes drawing
  GetShapesTexture: function(): TTexture2D; cdecl = nil;
  // Get texture source rectangle that is used for shapes drawing
  GetShapesTextureRectangle: function(): TRectangle; cdecl = nil;

  { Basic shapes drawing functions }

  // Draw a pixel using geometry [Can be slow, use with care]
  DrawPixel: procedure(posX: Integer; posY: Integer; color: TColor); cdecl = nil;
  // Draw a pixel using geometry (Vector version) [Can be slow, use with care]
  DrawPixelV: procedure(position: TVector2; color: TColor); cdecl = nil;
  // Draw a line
  DrawLine: procedure(startPosX: Integer; startPosY: Integer; endPosX: Integer; endPosY: Integer; color: TColor); cdecl = nil;
  // Draw a line (using gl lines)
  DrawLineV: procedure(startPos: TVector2; endPos: TVector2; color: TColor); cdecl = nil;
  // Draw a line (using triangles/quads)
  DrawLineEx: procedure(startPos: TVector2; endPos: TVector2; thick: Single; color: TColor); cdecl = nil;
  // Draw lines sequence (using gl lines)
  DrawLineStrip: procedure(points: PVector2; pointCount: Integer; Color: TColor); cdecl = nil;
  // Draw line segment cubic-bezier in-out interpolation
  DrawLineBezier: procedure(startPos: TVector2; endPos: TVector2; thick: Single; color: TColor); cdecl = nil;
  // Draw a dashed line
  DrawLineDashed: procedure(startPos: TVector2; endPos: TVector2; dashSize: Integer; spaceSize: Integer; color: TColor); cdecl = nil;
  // Draw a color-filled triangle, counter-clockwise vertex order
  DrawTriangle: procedure(v1: TVector2; v2: TVector2; v3: TVector2; color: TColor); cdecl = nil;
  // Draw triangle with interpolated colors, counter-clockwise vertex/color order
  DrawTriangleGradient: procedure(v1: TVector2; v2: TVector2; v3: TVector2; c1: TColor; c2: TColor; c3: TColor); cdecl = nil;
  // Draw triangle outline, counter-clockwise vertex order
  DrawTriangleLines: procedure(v1: TVector2; v2: TVector2; v3: TVector2; color: TColor); cdecl = nil;
  // Draw triangle outline with line thickness, counter-clockwise vertex order
  DrawTriangleLinesEx: procedure(v1: TVector2; v2: TVector2; v3: TVector2; thick: Single; color: TColor); cdecl = nil;
  // Draw a triangle fan defined by points (first vertex is the center)
  DrawTriangleFan: procedure(const points: PVector2; PointCount: Integer; color: TColor); cdecl = nil;
  // Draw a triangle strip defined by points
  DrawTriangleStrip: procedure(const points: PVector2; pointCount: Integer; color: TColor); cdecl = nil;
  // Draw a color-filled rectangle
  DrawRectangle: procedure(posX: Integer; posY: Integer; Width: Integer; Height: Integer; Color: TColor); cdecl = nil;
  // Draw a color-filled rectangle (Vector version)
  DrawRectangleV: procedure(position: TVector2; size: TVector2; color: TColor); cdecl = nil;
  // Draw a color-filled rectangle
  DrawRectangleRec: procedure(rec: TRectangle; color: TColor); cdecl = nil;
  // Draw a color-filled rectangle with pro parameters
  DrawRectanglePro: procedure(rec: TRectangle; origin: TVector2; rotation: Single; color: TColor); cdecl = nil;
  // Draw a vertical-gradient-filled rectangle
  DrawRectangleGradientV: procedure(posX: Integer; posY: Integer; width: Integer; height: Integer; top: TColor; bottom: TColor); cdecl = nil;
  // Draw a horizontal-gradient-filled rectangle
  DrawRectangleGradientH: procedure(posX: Integer; posY: Integer; width: Integer; height: Integer; left: TColor; right: TColor); cdecl = nil;
  // Draw a gradient-filled rectangle with custom vertex colors, counter-clockwise color order
  DrawRectangleGradientEx: procedure(rec: TRectangle; col1: TColor; col2: TColor; col3: TColor; col4: TColor); cdecl = nil;
  // Draw rectangle outline
  DrawRectangleLines: procedure(posX: Integer; posY: Integer; width: Integer; height: Integer; color: TColor); cdecl = nil;
  // Draw rectangle outline with line thickness
  DrawRectangleLinesEx: procedure(rec: TRectangle; thick: Single; color: TColor); cdecl = nil;
  // Draw rectangle with rounded edges
  DrawRectangleRounded: procedure(rec: TRectangle; roundness: Single; segments: Integer; color: TColor); cdecl = nil;
  // Draw rectangle lines with rounded edges
  DrawRectangleRoundedLines: procedure(rec: TRectangle; roundness: Single; segments: Integer; color: TColor); cdecl = nil;
  // Draw rectangle lines with rounded edges outline and line thickness
  DrawRectangleRoundedLinesEx: procedure(rec: TRectangle; roundness: Single; segments: Integer; thick: Single; color: TColor); cdecl = nil;
  // Draw a polygon of n sides
  DrawPoly: procedure(center: TVector2; sides: Integer; radius: Single; rotation: Single; color: TColor); cdecl = nil;
  // Draw a polygon outline of n sides
  DrawPolyLines: procedure(center: TVector2; sides: Integer; radius: Single; rotation: Single; color: TColor); cdecl = nil;
  // Draw a polygon outline of n sides with line thickness
  DrawPolyLinesEx: procedure(center: TVector2; Sides: Integer; Radius: Single; Rotation: Single; thick: Single; Color: TColor); cdecl = nil;
  // Draw a color-filled circle
  DrawCircle: procedure(centerX: Integer; centerY: Integer; radius: Single; color: TColor); cdecl = nil;
  // Draw a color-filled circle (Vector version)
  DrawCircleV: procedure(center: TVector2; radius: Single; color: TColor); cdecl = nil;
  // Draw a gradient-filled circle
  DrawCircleGradient: procedure(center: TVector2; radius: Single; inner: TColor; outer: TColor); cdecl = nil;
  // Draw a piece of a circle
  DrawCircleSector: procedure(center: TVector2; radius: Single; startAngle: Single; endAngle: Single; segments: Integer; color: TColor); cdecl = nil;
  // Draw circle sector outline
  DrawCircleSectorLines: procedure(center: TVector2; radius: Single; startAngle: Single; endAngle: Single; segments: Integer; color: TColor); cdecl = nil;
  // Draw circle sector outline with thickness
  DrawCircleSectorLinesEx: procedure(center: TVector2; radius: Single; startAngle: Single; endAngle: Single; segments: Integer; thick: Single; color: TColor); cdecl = nil;
  // Draw circle outline
  DrawCircleLines: procedure(centerX: Integer; centerY: Integer; radius: Single; color: TColor); cdecl = nil;
  // Draw circle outline (Vector version)
  DrawCircleLinesV: procedure(Center: TVector2; radius: Single; color: TColor); cdecl = nil;
  // Draw circle outline with line thickness
  DrawCircleLinesEx: procedure(center: TVector2; radius: Single; thick: Single; color: TColor); cdecl = nil;
  // Draw ellipse
  DrawEllipse: procedure(centerX: Integer; centerY: Integer; radiusH: Single; radiusV: Single; color: TColor); cdecl = nil;
  // Draw ellipse (Vector version)
  DrawEllipseV: procedure(center: TVector2; radiusH: Single; radiusV: Single; color: TColor); cdecl = nil;
  // Draw ellipse outline
  DrawEllipseLines: procedure(centerX: Integer; centerY: Integer; radiusH: Single; radiusV: Single; color: TColor); cdecl = nil;
  // Draw ellipse outline (Vector version)
  DrawEllipseLinesV: procedure(center: TVector2; radiusH: Single; radiusV: Single; color: TColor); cdecl = nil;
  // Draw ellipse outline with line thickness
  DrawEllipseLinesEx: procedure(center: TVector2; radiusH: Single; radiusV: Single; thick: Single; color: TColor); cdecl = nil;
  // Draw ring
  DrawRing: procedure(center: TVector2; innerRadius: Single; outerRadius: Single; startAngle: Single; endAngle: Single; segments: Integer; color: TColor); cdecl = nil;
  // Draw ring outline
  DrawRingLines: procedure(center: TVector2; innerRadius: Single; outerRadius: Single; startAngle: Single; endAngle: Single; segments: Integer; color: TColor); cdecl = nil;
  // Draw ring outline with line thickness
  DrawRingLinesEx: procedure(center: TVector2; innerRadius: Single; outerRadius: Single; startAngle: Single; endAngle: Single; segments: Integer; thick: Single; color: TColor); cdecl = nil;

  { Splines drawing functions }
  // Draw spline: Linear, minimum 2 points
  DrawSplineLinear: procedure(const points: PVector2; pointCount: Integer; thick: Single; color: TColor); cdecl = nil;
  // Draw spline: B-Spline, minimum 4 points
  DrawSplineBasis: procedure(const points: PVector2; pointCount: Integer; thick: Single; color: TColor); cdecl = nil;
  // Draw spline: Catmull-Rom, minimum 4 points
  DrawSplineCatmullRom: procedure(const points: PVector2; pointCount: Integer; thick: Single; color: TColor); cdecl = nil;
  // Draw spline: Quadratic Bezier, minimum 3 points (1 control point): [p1, c2, p3, c4...]
  DrawSplineBezierQuadratic: procedure(const points: PVector2; pointCount: Integer; thick: Single; color: TColor); cdecl = nil;
  // Draw spline: Cubic Bezier, minimum 4 points (2 control points): [p1, c2, c3, p4, c5, c6...]
  DrawSplineBezierCubic: procedure(const points: PVector2; pointCount: Integer; thick: Single; color: TColor); cdecl = nil;
  // Draw spline segment: Linear, 2 points
  DrawSplineSegmentLinear: procedure(p1, p2: TVector2; thick: Single; color: TColor); cdecl = nil;
  // Draw spline segment: B-Spline, 4 points
  DrawSplineSegmentBasis: procedure(p1, p2, p3, p4: TVector2; thick: Single; color: TColor); cdecl = nil;
  // Draw spline segment: Catmull-Rom, 4 points
  DrawSplineSegmentCatmullRom: procedure(p1, p2, p3, p4: TVector2; thick: Single; color: TColor); cdecl = nil;
  // Draw spline segment: Quadratic Bezier, 2 points, 1 control point
  DrawSplineSegmentBezierQuadratic: procedure(p1, c2, p3: TVector2; thick: Single; color: TColor); cdecl = nil;
  // Draw spline segment: Cubic Bezier, 2 points, 2 control points
  DrawSplineSegmentBezierCubic: procedure(p1, c2, c3, p4: TVector2; thick: Single; color: TColor); cdecl = nil;

  { Spline segment point evaluation functions, for a provided t [0.0 .. 1.0] }

  // Get (evaluate) spline point: Linear
  GetSplinePointLinear: function(startPos, endPos: TVector2; t: Single): TVector2; cdecl = nil;
  // Get (evaluate) spline point: B-Spline
  GetSplinePointBasis: function(p1, p2, p3, p4: TVector2; t: Single): TVector2; cdecl = nil;
  // Get (evaluate) spline point: Catmull-Rom
  GetSplinePointCatmullRom: function(p1, p2, p3, p4: TVector2; t: Single): TVector2; cdecl = nil;
  // Get (evaluate) spline point: Quadratic Bezier
  GetSplinePointBezierQuadratic: function(p1, c2, p3: TVector2; t: Single): TVector2; cdecl = nil;
  // Get (evaluate) spline point: Cubic Bezier
  GetSplinePointBezierCubic: function(p1, c2, c3, p4: TVector2; t: Single): TVector2; cdecl = nil;

  { Basic shapes collision detection functions }

  // Check collision between two rectangles
  CheckCollisionRecs: function(rec1: TRectangle; rec2: TRectangle): Boolean; cdecl = nil;
  // Check collision between two circles
  CheckCollisionCircles: function(center1: TVector2; radius1: Single; center2: TVector2; radius2: Single): Boolean; cdecl = nil;
  // Check collision between circle and rectangle
  CheckCollisionCircleRec: function(center: TVector2; radius: Single; rec: TRectangle): Boolean; cdecl = nil;
  // Check if circle collides with a line created between two points [p1] and [p2]
  CheckCollisionCircleLine: function(center: TVector2; radius: Single; p1, p2: TVector2): Boolean; cdecl = nil;

  { Check if circle collides with a line created between two points [p1] and [p2] }

  // Check if point is inside rectangle
  CheckCollisionPointRec: function(point: TVector2; rec: TRectangle): Boolean; cdecl = nil;
  // Check if point is inside circle
  CheckCollisionPointCircle: function(point: TVector2; center: TVector2; radius: Single): Boolean; cdecl = nil;
  // Check if point is inside a triangle
  CheckCollisionPointTriangle: function(point: TVector2; p1: TVector2; p2: TVector2; p3: TVector2): Boolean; cdecl = nil;
  // Check if point belongs to line created between two points [p1] and [p2] with defined margin in pixels [threshold]
  CheckCollisionPointLine: function(point: TVector2; p1: TVector2; p2: TVector2; threshold: Integer): Boolean; cdecl = nil;
  // Check if point is within a polygon described by array of vertices
  CheckCollisionPointPoly: function(point: TVector2; points: PVector2; PointCount: integer): Boolean; cdecl = nil;
  // Check the collision between two lines defined by two points each, returns collision point by reference
  CheckCollisionLines: function(startPos1, endPos1, startPos2, endPos2: TVector2; collisionPoint: PVector2): Boolean; cdecl = nil;
  // Get collision rectangle for two rectangles collision
  GetCollisionRec: function(rec1: TRectangle; rec2: TRectangle): TRectangle; cdecl = nil;

//------------------------------------------------------------------------------------
// Texture Loading and Drawing Functions (Module: textures)
//------------------------------------------------------------------------------------

  { Image loading functions }
  // NOTE: These functions do not require GPU access

  // Load image from file into CPU memory (RAM)
  LoadImage: function(const fileName: PUTF8Char): TImage; cdecl = nil;
  // Load image from RAW file data
  LoadImageRaw: function(const fileName: PUTF8Char; width: Integer; height: Integer; format: Integer; headerSize: Integer): TImage; cdecl = nil;
  // Load image sequence from file (frames appended to image.data)
  LoadImageAnim: function(const fileName: PUTF8Char; frames: Integer): TImage; cdecl = nil;
  // Load image sequence from memory buffer
  LoadImageAnimFromMemory: function(fileType: PAnsiChar; const fileData: PByte; dataSize: Integer; var frames: Integer): TImage; cdecl = nil;
  // Load image from memory buffer, fileType refers to extension: i.e. "png"
  LoadImageFromMemory: function(const fileType: PUTF8Char; fileData: Pointer; dataSize: Integer): TImage; cdecl = nil;
  // Load image from GPU texture data
  LoadImageFromTexture: function(texture: TTexture2D): TImage; cdecl = nil;
  // Load image from screen buffer (screenshot)
  LoadImageFromScreen: function(): TImage; cdecl = nil;
  // Check if an image is valid (data and parameters)
  IsImageValid: function(image: TImage): Boolean; cdecl = nil;
  // Unload image from CPU memory (RAM)
  UnloadImage: procedure(image: TImage); cdecl = nil;
  // Export image data to file
  ExportImage: procedure(image: TImage; const fileName: PUTF8Char); cdecl = nil;
  // Export image to memory buffer, memory must be MemFree()
  ExportImageToMemory: function(image: TImage; const fileName: PUTF8Char; var FileSize: Integer): PByte; cdecl = nil;
  // Export image as code file defining an array of bytes
  ExportImageAsCode: procedure(image: TImage; const fileName: PUTF8Char); cdecl = nil;

  { Image generation functions }

  // Generate image: plain color
  GenImageColor: function(width: Integer; height: Integer; color: TColor): TImage; cdecl = nil;
  // Generate image: linear gradient, direction in degrees [0..360], 0=Vertical gradient
  GenImageGradientLinear: function(width: Integer; height: Integer; Direction: Integer; ColorStart: TColor; ColorEnd: TColor): TImage; cdecl = nil;
  // Generate image: radial gradient
  GenImageGradientRadial: function(width: Integer; height: Integer; density: Single; inner: TColor; outer: TColor): TImage; cdecl = nil;
  // Generate image: square gradient
  GenImageGradientSquare: function(width: Integer; height: Integer; density: Single; inner: TColor; outer: TColor): TImage; cdecl = nil;
  // Generate image: checked
  GenImageChecked: function(width: Integer; height: Integer; checksX: Integer; checksY: Integer; col1: TColor; col2: TColor): TImage; cdecl = nil;
  // Generate image: white noise
  GenImageWhiteNoise: function(width: Integer; height: Integer; factor: Single): TImage; cdecl = nil;
  // Generate image: perlin noise
  GenImagePerlinNoise: function(width, height, offsetX, offsetY: Integer; scale: Single): TImage; cdecl = nil;
  // Generate image: cellular algorithm, bigger tileSize means bigger cells
  GenImageCellular: function(width: Integer; height: Integer; tileSize: Integer): TImage; cdecl = nil;
  // Generate image: grayscale image from text data
  GenImageText: function(width: Integer; height: Integer; text: PUTF8Char): TImage; cdecl = nil;

  { Image manipulation functions }

  // Create an image duplicate (useful for transformations)
  ImageCopy: function(image: TImage): TImage; cdecl = nil;
  // Create an image from another image piece
  ImageFromImage: function(image: TImage; rec: TRectangle): TImage; cdecl = nil;
  // Create an image from a selected channel of another image (GRAYSCALE)
  ImageFromChannel: function(image: TImage; selectedChannel: Integer): TImage; cdecl = nil;
  // Create an image from text (default font)
  ImageText: function(const text: PUTF8Char; fontSize: Integer; color: TColor): TImage; cdecl = nil;
  // Create an image from text (custom sprite font)
  ImageTextEx: function(font: TFont; const text: PUTF8Char; fontSize: Single; spacing: Single; tint: TColor): TImage; cdecl = nil;
  // Convert image to POT (power-of-two)
  ImageToPOT: procedure(var image: TImage; fillColor: TColor); cdecl = nil;
  // Convert image data to desired format
  ImageFormat: procedure(var image: TImage; newFormat: Integer); cdecl = nil;
  // Crop an image to a defined rectangle
  ImageCrop: procedure(var image: TImage; crop: TRectangle); cdecl = nil;
  // Crop image depending on alpha value
  ImageAlphaCrop: procedure(var image: TImage; threshold: Single); cdecl = nil;
  // Clear alpha channel to desired color
  ImageAlphaClear: procedure(var image: TImage; color: TColor; threshold: Single); cdecl = nil;
  // Apply alpha mask to image
  ImageAlphaMask: procedure(var image: TImage; alphaMask: TImage); cdecl = nil;
  // Premultiply alpha channel
  ImageAlphaPremultiply: procedure(var image: TImage); cdecl = nil;
  // Apply Gaussian blur using a box blur approximation
  ImageBlurGaussian: procedure(var image: TImage; blurSize: integer); cdecl = nil;
  // Apply custom square convolution kernel to image
  ImageKernelConvolution: procedure(var image: TImage; Kernel: PSingle; kernelSize: Integer); cdecl = nil;
  // Resize image (Bicubic scaling algorithm)
  ImageResize: procedure(var image: TImage; newWidth: Integer; newHeight: Integer); cdecl = nil;
  // Resize image (Nearest-Neighbor scaling algorithm)
  ImageResizeNN: procedure(var image: TImage; newWidth: Integer; newHeight: Integer); cdecl = nil;
  // Resize canvas and fill with color
  ImageResizeCanvas: procedure(var image: TImage; newWidth: Integer; newHeight: Integer; offsetX: Integer; offsetY: Integer; color: TColor); cdecl = nil;
  // Compute all mipmap levels for a provided image
  ImageMipmaps: procedure(var image: TImage); cdecl = nil;
  // Dither image data to 16bpp or lower (Floyd-Steinberg dithering)
  ImageDither: procedure(var image: TImage; rBpp: Integer; gBpp: Integer; bBpp: Integer; aBpp: Integer); cdecl = nil;
  // Flip image vertically
  ImageFlipVertical: procedure(var image: TImage); cdecl = nil;
  // Flip image horizontally
  ImageFlipHorizontal: procedure(var image: TImage); cdecl = nil;
  // Rotate image by input angle in degrees (-359 to 359)
  ImageRotate: procedure(var image: TImage; degrees: Integer); cdecl = nil;
  // Rotate image clockwise 90deg
  ImageRotateCW: procedure(var image: TImage); cdecl = nil;
  // Rotate image counter-clockwise 90deg
  ImageRotateCCW: procedure(var image: TImage); cdecl = nil;
  // Modify image color: tint
  ImageColorTint: procedure(var image: TImage; color: TColor); cdecl = nil;
  // Modify image color: invert
  ImageColorInvert: procedure(var image: TImage); cdecl = nil;
  // Modify image color: grayscale
  ImageColorGrayscale: procedure(var image: TImage); cdecl = nil;
  // Modify image color: contrast (-100 to 100)
  ImageColorContrast: procedure(var image: TImage; contrast: Integer); cdecl = nil;
  // Modify image color: brightness (-255 to 255)
  ImageColorBrightness: procedure(var image: TImage; brightness: Integer); cdecl = nil;
  // Modify image color: replace color
  ImageColorReplace: procedure(var image: TImage; color: TColor; replace: TColor); cdecl = nil;
  // Get pixel data from image as a Color struct array
  LoadImageColors: function(image: TImage): PColor; cdecl = nil;
  // Extract color palette from image to maximum size (memory should be freed)
  LoadImagePalette: function(image: TImage; maxPaletteSize: Integer; colorCount: PInteger): PColor; cdecl = nil;
  // Unload color data loaded with LoadImageColors()
  UnloadImageColors: procedure(Colors: PColor); cdecl = nil;
  // Unload colors palette loaded with LoadImagePalette()
  UnloadImagePalette: procedure(Colors: PColor); cdecl = nil;
  // Get image alpha border rectangle
  GetImageAlphaBorder: function(image: TImage; threshold: Single): TRectangle; cdecl = nil;
  // Get image pixel color at (x, y) position
  GetImageColor: function(Image: TImage; x, y: Integer): TColor; cdecl = nil;

  { Image drawing functions }
  // NOTE: Image software-rendering functions (CPU)

  // Clear image background with provided color
  ImageClearBackground: procedure(dst: PImage; color: TColor); cdecl = nil;
  // Draw pixel within an image
  ImageDrawPixel: procedure(dst: PImage; posX: Integer; posY: Integer; color: TColor); cdecl = nil;
  // Draw pixel within an image (Vector version)
  ImageDrawPixelV: procedure(dst: PImage; position: TVector2; color: TColor); cdecl = nil;
  // Draw line within an image
  ImageDrawLine: procedure(dst: PImage; startPosX: Integer; startPosY: Integer; endPosX: Integer; endPosY: Integer; color: TColor); cdecl = nil;
  // Draw line within an image (Vector version)
  ImageDrawLineV: procedure(dst: PImage; StartPos: TVector2; EndPos: TVector2; color: TColor); cdecl = nil;
  // Draw a line defining thickness within an image
  ImageDrawLineEx: procedure(dst: PImage; start: TVector2; &end: TVector2; thick: Integer; color: TColor); cdecl = nil;
  // Draw a lines sequence within an image
  ImageDrawLineStrip: procedure(dst: PImage; const points: PVector2; pointCount: Integer; color: TColor); cdecl = nil;
  // Draw triangle within an image
  ImageDrawTriangle: procedure(dst: PImage; v1, v2, v3: TVector2; color: TColor); cdecl = nil;
  // Draw triangle with interpolated colors within an image
  ImageDrawTriangleGradient: procedure(dst: PImage; v1, v2, v3: TVector2; c1, c2, c3: TColor); cdecl = nil;
  // Draw triangle outline within an image
  ImageDrawTriangleLines: procedure(dst: PImage; v1, v2, v3: TVector2; color: TColor); cdecl = nil;
  // Draw a triangle fan defined by points within an image (first vertex is the center)
  ImageDrawTriangleFan: procedure(dst: PImage; const points: PVector2; pointCount: Integer; color: TColor); cdecl = nil;
  // Draw a triangle strip defined by points within an image
  ImageDrawTriangleStrip: procedure(dst: PImage; const points: PVector2; pointCount: Integer; color: TColor); cdecl = nil;
  // Draw rectangle within an image
  ImageDrawRectangle: procedure(dst: PImage; posX: Integer; posY: Integer; width: Integer; height: Integer; color: TColor); cdecl = nil;
  // Draw rectangle within an image (Vector version)
  ImageDrawRectangleV: procedure(dst: PImage; position: TVector2; size: TVector2; color: TColor); cdecl = nil;
  // Draw rectangle within an image
  ImageDrawRectangleRec: procedure(dst: PImage; rec: TRectangle; color: TColor); cdecl = nil;
  // Draw a color-filled rectangle with pro parameters within and image
  ImageDrawRectanglePro: procedure(dst: PImage; rec: TRectangle; origin: TVector2; rotation: Single; color: TColor); cdecl = nil;
  // Draw rectangle lines within an image
  ImageDrawRectangleLines: procedure(dst: PImage; posX, posY, width, height: Integer; color: TColor); cdecl = nil;
  // Draw rectangle lines within an image with line thickness
  ImageDrawRectangleLinesEx: procedure(dst: PImage; rec: TRectangle; thick: Integer; color: TColor); cdecl = nil;
  // Draw rectangle with gradient colors within an image, counter-clockwise color order
  ImageDrawRectangleGradientEx: procedure(dst: PImage; rec: TRectangle; col1, col2, col3, col4: TColor); cdecl = nil;
  // Draw a filled circle within an image
  ImageDrawCircle: procedure(dst: PImage; centerX, centerY, radius: Integer; color: TColor); cdecl = nil;
  // Draw a filled circle within an image (Vector version)
  ImageDrawCircleV: procedure(dst: PImage; Center: TVector2; Radius: Integer; Color: TColor); cdecl = nil;
  // Draw circle outline within an image
  ImageDrawCircleLines: procedure(dst: PImage; CenterX, CenterY, Radius: Integer; Color: TColor); cdecl = nil;
  // Draw circle outline within an image (Vector version)
  ImageDrawCircleLinesV: procedure (dst: PImage; Center: TVector2; Radius: Integer; Color: TColor); cdecl = nil;
  // Draw a gradient-filled circle within an image
  ImageDrawCircleGradient: procedure(dst: PImage; center: TVector2; radius: Single; inner, outer: TColor); cdecl = nil;

  // Draw an image within an image
  ImageDrawImage: procedure(dst: PImage; src: TImage; posX, posY: Integer; tint: TColor); cdecl = nil;
  // Draw an image with scaling and rotation within an image
  ImageDrawImageEx: procedure(dst: PImage; src: TImage; position: TVector2; rotation: Single; scale: Single; tint: TColor); cdecl = nil;
  // Draw a part of an image defined by a rectangle within an image
  ImageDrawImageRec: procedure(dst: PImage; src: TImage; srcRec: TRectangle; position: TVector2; tint: TColor); cdecl = nil;
  // Draw a part of an image defined by a rectangle into destination rectangle, with scaling and rotation, within an image
  ImageDrawImagePro: procedure(dst: PImage; src: TImage; srcRec: TRectangle; dstRec: TRectangle; origin: TVector2; rotation: Single; tint: TColor); cdecl = nil;
  // Draw text (using default font) within an image (destination)
  ImageDrawText: procedure(dst: PImage; const text: PUTF8Char; posX, posY: Integer; fontSize: Integer; color: TColor); cdecl = nil;
  // Draw text (custom sprite font) within an image (destination)
  ImageDrawTextEx: procedure(dst: PImage; font: TFont; const text: PUTF8Char; position: TVector2; fontSize: Single; spacing: Single; color: TColor); cdecl = nil;
  // Draw text using Font and pro parameters (rotation)
  ImageDrawTextPro: procedure(dst: PImage; font: TFont; const text: PUTF8Char; position: TVector2; origin: TVector2; rotation: Single; fontSize: Single; spacing: Single; tint: TColor); cdecl = nil;

  { Texture loading functions }
  // NOTE: These functions require GPU access

  // Load texture from file into GPU memory (VRAM)
  LoadTexture: function(const FileName: PUTF8Char): TTexture2D; cdecl = nil;
  // Load texture from image data
  LoadTextureFromImage: function(Image: TImage): TTexture2D; cdecl = nil;
  // Load cubemap from image, multiple image cubemap layouts supported
  LoadTextureCubemap: function(Image: TImage; Layout: Integer): TTextureCubemap; cdecl = nil;
  // Load texture for rendering (framebuffer)
  LoadRenderTexture: function(Width: Integer; Height: Integer): TRenderTexture2D; cdecl = nil;
  // Load texture for rendering (framebuffer), with specific format
  LoadRenderTextureEx: function(Width: Integer; Height: Integer; format: TPixelFormat): TRenderTexture2D; cdecl = nil;
  // Check if texture is valid (loaded in GPU)
  IsTextureValid: function(Texture: TTexture2D): Boolean; cdecl = nil;
  // Unload texture from GPU memory (VRAM)
  UnloadTexture: procedure(Texture: TTexture2D); cdecl = nil;
  // Check if render texture is valid (loaded in GPU)
  IsRenderTextureValid: function(Target: TRenderTexture2D): Boolean; cdecl = nil;
  // Unload render texture from GPU memory (VRAM)
  UnloadRenderTexture: procedure(Target: TRenderTexture2D); cdecl = nil;
  // Update GPU texture with new data (pixels should be able to fill texture)
  UpdateTexture: procedure(Texture: TTexture2D; const pixels: Pointer); cdecl = nil;
  // Update GPU texture rectangle with new data (pixels and rec should fit in texture)
  UpdateTextureRec: procedure(Texture: TTexture2D; rec: TRectangle; const pixels: Pointer); cdecl = nil;

  { Texture configuration functions }

  // Generate GPU mipmaps for a texture
  GenTextureMipmaps: procedure(var texture: TTexture2D); cdecl = nil;
  // Set texture scaling filter mode
  SetTextureFilter: procedure(texture: TTexture2D; Filter: TTextureFilter); cdecl = nil;
  // Set texture wrapping mode
  SetTextureWrap: procedure(texture: TTexture2D; Wrap: Integer); cdecl = nil;

  { Texture drawing functions }

  // Draw a Texture2D
  DrawTexture: procedure(Texture: TTexture2D; posX: Integer; posY: Integer; tint: TColor); cdecl = nil;
  // Draw a Texture2D with position defined as Vector2
  DrawTextureV: procedure(Texture: TTexture2D; position: TVector2; tint: TColor); cdecl = nil;
  // Draw a Texture2D with rotation and scale
  DrawTextureEx: procedure(Texture: TTexture2D; position: TVector2; rotation: Single; scale: Single; tint: TColor); cdecl = nil;
  // Draw a part of a texture defined by a rectangle
  DrawTextureRec: procedure(Texture: TTexture2D; rec: TRectangle; Position: TVector2; tint: TColor); cdecl = nil;
  // Draw a part of a texture defined by a source rectangle to destination rectangle, with scaling and rotation
  DrawTexturePro: procedure(Texture: TTexture2D; srcrec: TRectangle; dstrec: TRectangle; origin: TVector2; rotation: Single; tint: TColor); cdecl = nil;
  // Draw a texture (or part of it) that stretches or shrinks nicely
  DrawTextureNPatch: procedure(Texture: TTexture2D; nPatchInfo: TNPatchInfo; dstrec: TRectangle; origin: TVector2; rotation: Single; tint: TColor); cdecl = nil;

  { Image/Texture misc functions }

  { Color-related functions }

  // Check if two colors are equal
  ColorIsEqual: function(col1, col2: TColor): Boolean; cdecl = nil;
  // Color fade-in or fade-out, alpha goes from 0.0f to 1.0f
  Fade: function(color: TColor; Alpha: Single): TColor; cdecl = nil;
  // Get hexadecimal value for a Color (0xRRGGBBAA)
  ColorToInt: function(color: TColor): Integer; cdecl = nil;
  // Get color normalized as float [0..1]
  ColorNormalize: function(color: TColor): TVector4; cdecl = nil;
  // Get color from normalized values [0..1]
  ColorFromNormalized: function(normalized: TVector4): TColor; cdecl = nil;
  // Get HSV values for a Color, hue [0..360], saturation/value [0..1]
  ColorToHSV: function(color: TColor): TVector3; cdecl = nil;
  // Get a Color from HSV values, hue [0..360], saturation/value [0..1]
  ColorFromHSV: function(hsv: TVector3): TColor; cdecl = nil;
  // Get color multiplied with another color
  ColorTint: function(Color: TColor; tint: TColor): TColor; cdecl = nil;
  // Get color with brightness correction, brightness factor goes from -1.0f to 1.0f
  ColorBrightness: function(Color: TColor; factor: Single): TColor; cdecl = nil;
  // Get color with contrast correction, contrast values between -1.0f and 1.0f
  ColorContrast: function(Color: TColor; contrast: Single): TColor; cdecl = nil;
  // Get color with alpha applied, alpha goes from 0.0f to 1.0f
  ColorAlpha: function(Color: TColor; Alpha: Single): TColor; cdecl = nil;
  // Get src alpha-blended into dst color with tint
  ColorAlphaBlend: function(dst, src, tint: TColor): TColor; cdecl = nil;
  // Get color lerp interpolation between two colors, factor [0.0f..1.0f]
  ColorLerp: function(color1: TColor; color2: TColor; factor: Single): TColor; cdecl = nil;
  // Get a Color struct from hexadecimal value
  GetColor: function(hexValue: Cardinal): TColor; cdecl = nil;
  // Get Color from a source pixel pointer of certain format
  GetPixelColor: function(const srcPtr: Pointer; format: Integer): TColor; cdecl = nil;
  // Set color formatted into destination pixel pointer
  SetPixelColor: function(dstPtr: Pointer; Color: TColor; format: Integer): TColor; cdecl = nil;
  // Get pixel data size in bytes (image or texture)
  GetPixelDataSize: function(width: Integer; height: Integer; format: Integer): Integer; cdecl = nil;

//------------------------------------------------------------------------------------
// Font Loading and Text Drawing Functions (Module: text)
//------------------------------------------------------------------------------------

  { Font loading/unloading functions }

  // Get the default Font
  GetFontDefault: function: TFont; cdecl = nil;
  // Load font from file into GPU memory (VRAM)
  LoadFont: function(const fileName: PUTF8Char): TFont; cdecl = nil;
  // Load font from file with defined codepoints and generation size, use NULL for codepoints and 0 for codepointCount to load the default character set, font size is provided in pixels height
  LoadFontEx: function(const fileName: PUTF8Char; fontSize: Integer; codepoints: PInteger; codepointCount: Integer): TFont; cdecl = nil;
  // Load font from Image (XNA style)
  LoadFontFromImage: function(image: TImage; key: TColor; firstChar: Integer): TFont; cdecl = nil;
  // Load font from memory buffer, fileType refers to extension: i.e. "ttf"
  LoadFontFromMemory: function(const fileType: PUTF8Char; fileData: PByte; dataSize: Integer; fontSize: Integer; codepoints: PInteger; codepointCount: Integer): TFont; cdecl = nil;
  // Check if font is valid (font data loaded, WARNING: GPU texture not checked)
  IsFontValid: function(Font: TFont): Boolean; cdecl = nil;
  // Load font data for further use
  LoadFontData: function(fileData: PByte; dataSize, fontSize: Integer; codepoints: PInteger; codepointCount: Integer; &type: TFontType; glyphCount: PInteger): PGlyphInfo; cdecl = nil;
  // Generate image font atlas using chars info
  GenImageFontAtlas: function(const glyphs: PGlyphInfo; glyphsRecs: PPRectangle; glyphCount: Integer; fontSize: Integer; padding: Integer; packMethod: Integer): TImage; cdecl = nil;
  // Unload font chars info data (RAM)
  UnloadFontData: procedure(glyphs: PGlyphInfo; glyphCount: Integer); cdecl = nil;
  // Unload Font from GPU memory (VRAM)
  UnloadFont: procedure(Font: TFont); cdecl = nil;
  // Export font as code file, returns true on success
  ExportFontAsCode: function(Font: TFont; const FileName: PUTF8Char): Boolean; cdecl = nil;

  { Text drawing functions }

  // Draw current FPS
  DrawFPS: procedure(posX: Integer; posY: Integer); cdecl = nil;
  // Draw text (using default font)
  DrawText: procedure(const Text: PUTF8Char; posX: Integer; posY: Integer; FontSize: Integer; Color: TColor); cdecl = nil;
  // Draw text using font and additional parameters
  DrawTextEx: procedure(font: TFont; const text: PUTF8Char; position: TVector2; fontSize: Single; spacing: Single; tint: TColor); cdecl = nil;
  // Draw text using Font and pro parameters (rotation)
  DrawTextPro: procedure(Font: TFont; const text: PUTF8Char; Position: TVector2; origin: TVector2; Rotation: Single; fontSize: Single; spacing: Single; tint: TColor); cdecl = nil;

  // Draw text using font inside rectangle limits with support for text selection
  DrawTextCodepoint: procedure(font: TFont; codepoint: Integer; position: TVector2; fontSize: Single; tint: TColor); cdecl = nil;
  // Draw multiple characters (codepoint)
  DrawTextCodepoints: procedure(Font: TFont; const codepoints: PInteger; codepointCount: integer; position: TVector2; fontSize, spacing: Single; tint: TColor); cdecl = nil;

  // Text font info functions

  { Measure string width for default font }

  // Set vertical line spacing when drawing with line-breaks
  SetTextLineSpacing: procedure(spacing: Integer); cdecl = nil;
  // Measure string width for default font
  MeasureText: function(const text: PUTF8Char; fontSize: Integer): Integer; cdecl = nil;
  // Measure string size for Font
  MeasureTextEx: function(font: TFont; const text: PUTF8Char; fontSize: Single; spacing: Single): TVector2; cdecl = nil;
  // Measure string size for an existing array of codepoints for Font
  MeasureTextCodepoints: function(font: TFont; const codepoints: PInteger; length: Integer; fontSize: Single; spacing: Single): TVector2; cdecl = nil;
  // Get glyph index position in font for a codepoint (unicode character), fallback to '?' if not found
  GetGlyphIndex: function(font: TFont; codepoint: Integer): Integer; cdecl = nil;
  // Get glyph font info data for a codepoint (unicode character), fallback to '?' if not found
  GetGlyphInfo: function(Font: TFont; codepoint: Integer): TGlyphInfo; cdecl = nil;
  // Get glyph rectangle in font atlas for a codepoint (unicode character), fallback to '?' if not found
  GetGlyphAtlasRec: function(Font: TFont; codepoint: integer): TRectangle; cdecl = nil;

  // Text codepoints management functions (unicode characters)
  // Load UTF-8 text encoded from codepoints array
  LoadUTF8: function(const codepoints: PInteger; length: Integer): PUTF8Char; cdecl = nil;
  // Unload UTF-8 text encoded from codepoints array
  UnloadUTF8: procedure(text: PUTF8Char); cdecl = nil;
  // Load all codepoints from a UTF-8 text string, codepoints count returned by parameter
  LoadCodepoints: function(text: PUtf8Char; count: PInteger): PInteger; cdecl = nil;
  // Unload codepoints data from memory
  UnloadCodepoints: procedure(codepoints: PInteger); cdecl = nil;
  // Get total number of codepoints in a UTF-8 encoded string
  GetCodepointCount: function(text: PUTF8Char): Integer; cdecl = nil;
  // Get next codepoint in a UTF-8 encoded string, 0x3f('?') is returned on failure
  GetCodepoint: function(text: PUTF8Char; bytesProcessed: PInteger): Integer; cdecl = nil;
  // Get next codepoint in a UTF-8 encoded string, 0x3f('?') is returned on failure
  GetCodepointNext: function(const Text: PUTF8Char; codepointSize: PInteger): Integer; cdecl = nil;
  // Get previous codepoint in a UTF-8 encoded string, 0x3f('?') is returned on failure
  GetCodepointPrevious: function(const Text: PUTF8Char; codepointSize: PInteger): Integer; cdecl = nil;
  // Encode one codepoint into UTF-8 byte array (array length returned as parameter)
  CodepointToUTF8: function(codepoint: Integer; byteSize: PInteger): PUtf8Char; cdecl = nil;

  // Text strings management functions (no UTF-8 strings, only byte chars)
  // WARNING 1: Most of these functions use internal static buffers[], it's recommended to store returned data on user-side for re-use
  // WARNING 2: Some functions allocate memory internally for the returned strings, those strings must be freed by user using MemFree()
  // Load text as separate lines ('\n')
  LoadTextLines: function(const text: PUTF8Char; count: PInteger): PPUTF8Char; cdecl = nil;
  // Unload text lines
  UnloadTextLines: procedure(text: PPUTF8Char; lineCount: Integer); cdecl = nil;
  // Copy one string to another, returns bytes copied
  TextCopy: function(dst: PUTF8Char; const src: PUTF8Char): Integer; cdecl = nil;
  // Check if two text strings are equal
  TextIsEqual: function(const text1: PUTF8Char; const text2: PUTF8Char): Boolean; cdecl = nil;
  // Get text length, checks for '\0' ending
  TextLength: function(const text: PUTF8Char): Cardinal; cdecl = nil;
  // Text formatting with variables (sprintf() style)
  TextFormat: function(const text: PUTF8Char): PUTF8Char varargs; cdecl = nil;
  // Get a piece of a text string
  TextSubtext: function(const text: PUTF8Char; position: Integer; length: Integer): PUTF8Char; cdecl = nil;
  // Remove text spaces, concat words
  TextRemoveSpaces: function(const text: PUTF8Char): PUTF8Char; cdecl = nil;
  // Get text between two strings
  GetTextBetween: function(const text: PUTF8Char; const beginStr: PUTF8Char; const endStr: PUTF8Char): PUTF8Char; cdecl = nil;
  // Replace text string with new string
  TextReplace: function(const text: PUTF8Char; const search: PUTF8Char; const replacement: PUTF8Char): PUTF8Char; cdecl = nil;
  // Replace text string with new string, memory must be MemFree()
  TextReplaceAlloc: function(const text: PUTF8Char; const search: PUTF8Char; const replacement: PUTF8Char): PUTF8Char; cdecl = nil;
  // Replace text between two specific strings
  TextReplaceBetween: function(const text: PUTF8Char; const beginStr: PUTF8Char; const endStr: PUTF8Char; const replacement: PUTF8Char): PUTF8Char; cdecl = nil;
  // Replace text between two specific strings, memory must be MemFree()
  TextReplaceBetweenAlloc: function(const text: PUTF8Char; const beginStr: PUTF8Char; const endStr: PUTF8Char; const replacement: PUTF8Char): PUTF8Char; cdecl = nil;
  // Insert text in a defined byte position
  TextInsert: function(const text: PUTF8Char; const insert: PUTF8Char; position: Integer): PUTF8Char; cdecl = nil;
  // Insert text in a defined byte position, memory must be MemFree()
  TextInsertAlloc: function(const text: PUTF8Char; const insert: PUTF8Char; position: Integer): PUTF8Char; cdecl = nil;
  // Join text strings with delimiter
  TextJoin: function(textList: PPUTF8Char; count: Integer; const delimiter: PUTF8Char): PUTF8Char; cdecl = nil;
  // Split text into multiple strings
  TextSplit: function(const text: PUTF8Char; delimiter: UTF8Char; count: PInteger): PPUTF8Char; cdecl = nil;
  // Append text at specific position and move cursor!
  TextAppend: procedure(text: PUTF8Char; const append: PUTF8Char; position: PInteger); cdecl = nil;
  // Find first text occurrence within a string
  TextFindIndex: function(const text: PUTF8Char; const find: PUTF8Char): Integer; cdecl = nil;
  // Get upper case version of provided string
  TextToUpper: function(const text: PUTF8Char): PUTF8Char; cdecl = nil;
  // Get lower case version of provided string
  TextToLower: function(const text: PUTF8Char): PUTF8Char; cdecl = nil;
  // Get Pascal case notation version of provided string
  TextToPascal: function(const text: PUTF8Char): PUTF8Char; cdecl = nil;
  // Get Snake case notation version of provided string
  TextToSnake: function(const text: PUTF8Char): PUTF8Char; cdecl = nil;
  // Get Camel case notation version of provided string
  TextToCamel: function(const text: PUTF8Char): PUTF8Char; cdecl = nil;

  // Get integer value from text
  TextToInteger: function(const text: PUTF8Char): Integer; cdecl = nil;
  // Get float value from text
  TextToFloat: function(const text: PUTF8Char): Single; cdecl = nil;

//------------------------------------------------------------------------------------
// Basic 3d Shapes Drawing Functions (Module: models)
//------------------------------------------------------------------------------------

  { Basic geometric 3D shapes drawing functions }

  // Draw a line in 3D world space
  DrawLine3D: procedure(startPos: TVector3; endPos: TVector3; color: TColor); cdecl = nil;
  // Draw a point in 3D space, actually a small line
  DrawPoint3D: procedure(position: TVector3; color: TColor); cdecl = nil;
  // Draw a circle in 3D world space
  DrawCircle3D: procedure(center: TVector3; radius: Single; rotationAxis: TVector3; rotationAngle: Single; color: TColor); cdecl = nil;
  // Draw a color-filled triangle, counter-clockwise vertex order
  DrawTriangle3D: procedure(v1: TVector3; v2: TVector3; v3: TVector3; color: TColor); cdecl = nil;
  // Draw a triangle strip defined by points
  DrawTriangleStrip3D: procedure(const Points: PVector3; pointCount: integer; Color: TColor); cdecl = nil;
  // Draw cube
  DrawCube: procedure(position: TVector3; width: Single; height: Single; length: Single; color: TColor); cdecl = nil;
  // Draw cube (Vector version)
  DrawCubeV: procedure(position: TVector3; size: TVector3; color: TColor); cdecl = nil;
  // Draw cube wires
  DrawCubeWires: procedure(position: TVector3; width: Single; height: Single; length: Single; color: TColor); cdecl = nil;
  // Draw cube wires (Vector version)
  DrawCubeWiresV: procedure(position: TVector3; size: TVector3; color: TColor); cdecl = nil;
  // Draw sphere
  DrawSphere: procedure(centerPos: TVector3; radius: Single; color: TColor); cdecl = nil;
  // Draw sphere with defined rings and slices
  DrawSphereEx: procedure(centerPos: TVector3; radius: Single; rings: Integer; slices: Integer; color: TColor); cdecl = nil;
  // Draw sphere wires
  DrawSphereWires: procedure(centerPos: TVector3; radius: Single; rings: Integer; slices: Integer; color: TColor); cdecl = nil;
  // Draw a cylinder/cone
  DrawCylinder: procedure(position: TVector3; radiusTop: Single; radiusBottom: Single; height: Single; sides: Integer; color: TColor); cdecl = nil;
  // Draw a cylinder with base at startPos and top at endPos
  DrawCylinderEx: procedure(startPos: TVector3; endPos: TVector3; startRadius: Single; endRadius: Single; sides: Integer; Color: TColor); cdecl = nil;
  // Draw a cylinder/cone wires
  DrawCylinderWires: procedure(position: TVector3; radiusTop: Single; radiusBottom: Single; height: Single; sides: Integer; color: TColor); cdecl = nil;
  // Draw a cylinder wires with base at startPos and top at endPos
  DrawCylinderWiresEx: procedure(startPos: TVector3; endPos: TVector3; startRadius: Single; endRadius: Single; sides: Integer; Color: TColor); cdecl = nil;
  // Draw a capsule with the center of its sphere caps at startPos and endPos
  DrawCapsule: procedure(startPos: TVector3; endPos: TVector3; Radius: Single; rings, slices: Integer; Color: TColor); cdecl = nil;
  // Draw capsule wireframe with the center of its sphere caps at startPos and endPos
  DrawCapsuleWires: procedure(startPos: TVector3; endPos: TVector3; radius: Single; rings, slices: Integer; Color: TColor); cdecl = nil;
  // Draw a plane XZ
  DrawPlane: procedure(centerPos: TVector3; size: TVector2; color: TColor); cdecl = nil;
  // Draw a ray line
  DrawRay: procedure(ray: TRay; color: TColor); cdecl = nil;
  // Draw a grid (centered at (0, 0, 0))
  DrawGrid: procedure(slices: Integer; spacing: Single); cdecl = nil;

//------------------------------------------------------------------------------------
// Model 3d Loading and Drawing Functions (Module: models)
//------------------------------------------------------------------------------------

  { Model loading/unloading functions }

  // Load model from files (meshes and materials)
  LoadModel: function(const fileName: PUTF8Char): TModel; cdecl = nil;
  // Check if model is valid (loaded in GPU, VAO/VBOs)
  IsModelValid: function(Model: TModel): Boolean; cdecl = nil;
  // Load model from generated mesh (default material)
  LoadModelFromMesh: function(mesh: TMesh): TModel; cdecl = nil;
  // Unload model from memory (RAM and/or VRAM)
  UnloadModel: procedure(model: TModel); cdecl = nil;
  // Compute model bounding box limits (considers all meshes)
  GetModelBoundingBox: function(Model: TModel): TBoundingBox; cdecl = nil;

  { Model drawing functions }

  // Draw a model (with texture if set)
  DrawModel: procedure(model: TModel; position: TVector3; scale: Single; tint: TColor); cdecl = nil;
  // Draw a model with custom transform
  DrawModelEx: procedure(model: TModel; position: TVector3; rotationAxis: TVector3; rotationAngle: Single; scale: TVector3; tint: TColor); cdecl = nil;
  // Draw a model wires (with texture if set)
  DrawModelWires: procedure(model: TModel; position: TVector3; scale: Single; tint: TColor); cdecl = nil;
  // Draw a model wires with custom transform
  DrawModelWiresEx: procedure(model: TModel; position: TVector3; rotationAxis: TVector3; rotationAngle: Single; scale: TVector3; tint: TColor); cdecl = nil;
  // -- rlgl matrix stack (float-only args) for rotating models in a 2D pass --
  // These multiply the current modelview matrix; used to rotate/pivot a model
  // without DrawModelEx's by-value records (see TyroModels).
  rlPushMatrix: procedure; cdecl = nil;
  rlPopMatrix: procedure; cdecl = nil;
  rlTranslatef: procedure(x, y, z: Single); cdecl = nil;
  rlRotatef: procedure(angleDegrees, x, y, z: Single); cdecl = nil;
  rlScalef: procedure(x, y, z: Single); cdecl = nil;
  //Multiply the current matrix by a full 4x4 (raylib layout, float array).
  //Used to apply the shadow's plane-projection shear - translate/rotate/scale
  //alone cannot express a projection.
  rlMultMatrixf: procedure(m: PSingle); cdecl = nil;
  //Depth-buffer writes on/off: shadows are flat coplanar geometry and must
  //not write depth, or they would clip each other where they overlap.
  rlEnableDepthMask: procedure; cdecl = nil;
  rlDisableDepthMask: procedure; cdecl = nil;
  //Backface culling on/off: the shadow pass wants it ON, or a solid mesh lays
  //its ink twice - once for the skin the light hits, once for the one behind
  //it - and the doubled shade draws the model's own relief inside its shadow.
  rlEnableBackfaceCulling: procedure; cdecl = nil;
  rlDisableBackfaceCulling: procedure; cdecl = nil;
  //Depth-test on/off: the 3D pass needs it to hide a model's far faces, but
  //it must be OFF again when the frame continues into 2D land - otherwise
  //the depth the models wrote would punch holes in everything painted after
  //them (controls, the screen buffer), hiding a HUD behind a passing cloud.
  rlEnableDepthTest: procedure; cdecl = nil;
  rlDisableDepthTest: procedure; cdecl = nil;
  // Draw bounding box (wires)
  DrawBoundingBox: procedure(box: TBoundingBox; color: TColor); cdecl = nil;
  // Draw a billboard texture
  DrawBillboard: procedure(camera: TCamera; texture: TTexture2D; center: TVector3; scale: Single; tint: TColor); cdecl = nil;
  // Draw a billboard texture defined by rectangle
  DrawBillboardRec: procedure(camera: TCamera; texture: TTexture2D; rec: TRectangle; center: TVector3; size: Single; tint: TColor); cdecl = nil;
  // Draw a billboard texture defined by source rectangle with scaling and rotation
  DrawBillboardPro: procedure(camera: TCamera; Texture: TTexture2D; rec: TRectangle; position: TVector3; up: TVector3; size: TVector2; origin: TVector2; Rotation: Single; tint: TColor); cdecl = nil;

  // Mesh management functions
  // Upload mesh vertex data in GPU and provide VAO/VBO ids
  UploadMesh: procedure(Mesh: PMesh; Dynamic: Boolean); cdecl = nil;
  // Update mesh vertex data in GPU for a specific buffer index
  UpdateMeshBuffer: procedure(mesh: TMesh; index: Integer; data: PByte; dataSize: Integer; offset: Integer); cdecl = nil;
  // Unload mesh data from CPU and GPU
  UnloadMesh: procedure(mesh: TMesh); cdecl = nil;
  // Draw a 3d mesh with material and transform
  DrawMesh: procedure(mesh: TMesh; material: TMaterial; transform: TMatrix); cdecl = nil;
  // Draw multiple mesh instances with material and different transforms
  DrawMeshInstanced: procedure(Mesh: TMesh; Material: TMaterial; transforms: PMatrix; instances: Integer); cdecl = nil;
  // Compute mesh bounding box limits
  GetMeshBoundingBox: function(Mesh: TMesh): TBoundingBox; cdecl = nil;
  // Compute mesh tangents
  GenMeshTangents: procedure(Mesh: PMesh); cdecl = nil;
  // Export mesh data to file, returns true on success
  ExportMesh: function(Mesh: TMesh; fileName: PUTF8Char): Boolean; cdecl = nil;
  // Export mesh as code file (.h) defining multiple arrays of vertex attributes
  ExportMeshAsCode: function(Mesh: TMesh; fileName: PUTF8Char): Boolean; cdecl = nil;

  { Mesh generation functions }

  // Generate polygonal mesh
  GenMeshPoly: function(sides: Integer; radius: Single): TMesh; cdecl = nil;
  // Generate plane mesh (with subdivisions)
  GenMeshPlane: function(width: Single; length: Single; resX: Integer; resZ: Integer): TMesh; cdecl = nil;
  // Generate cuboid mesh
  GenMeshCube: function(width: Single; height: Single; length: Single): TMesh; cdecl = nil;
  // Generate sphere mesh (standard sphere)
  GenMeshSphere: function(radius: Single; rings: Integer; slices: Integer): TMesh; cdecl = nil;
  // Generate half-sphere mesh (no bottom cap)
  GenMeshHemiSphere: function(radius: Single; rings: Integer; slices: Integer): TMesh; cdecl = nil;
  // Generate cylinder mesh
  GenMeshCylinder: function(radius: Single; height: Single; slices: Integer): TMesh; cdecl = nil;
  // Generate cone/pyramid mesh
  GenMeshCone: function(radius: Single; height: Single; slices: Integer): TMesh; cdecl = nil;
  // Generate torus mesh
  GenMeshTorus: function(radius: Single; size: Single; radSeg: Integer; sides: Integer): TMesh; cdecl = nil;
  // Generate trefoil knot mesh
  GenMeshKnot: function(radius: Single; size: Single; radSeg: Integer; sides: Integer): TMesh; cdecl = nil;
  // Generate heightmap mesh from image data
  GenMeshHeightmap: function(heightmap: TImage; size: TVector3): TMesh; cdecl = nil;
  // Generate cubes-based map mesh from image data
  GenMeshCubicmap: function(cubicmap: TImage; cubeSize: TVector3): TMesh; cdecl = nil;

  { Material loading/unloading functions }

  // Load materials from model file
  LoadMaterials: function(const fileName: PUTF8Char; materialCount: PInteger): PMaterial; cdecl = nil;
  // Check if material is valid (shader assigned, map textures loaded in GPU)
  IsMaterialValid: function(Material: TMaterial): Boolean; cdecl = nil;
  // Load default material (Supports: DIFFUSE, SPECULAR, NORMAL maps)
  LoadMaterialDefault: function: TMaterial; cdecl = nil;
  // Unload material from GPU memory (VRAM)
  UnloadMaterial: procedure(material: TMaterial); cdecl = nil;
  // Set texture for a material map type (MAP_DIFFUSE, MAP_SPECULAR...)
  SetMaterialTexture: procedure(material: PMaterial; mapType: Integer; texture: TTexture2D); cdecl = nil;
  // Set material for a mesh
  SetModelMeshMaterial: procedure(model: PModel; meshId: Integer; materialId: Integer); cdecl = nil;

  { Model animations loading/unloading functions }

  // Load model animations from file
  LoadModelAnimations: function(const fileName: PUTF8Char; var animsCount: Integer): PModelAnimation; cdecl = nil;
  // Update model animation pose (vertex buffers and bone matrices)
  UpdateModelAnimation: procedure(model: TModel; anim: TModelAnimation; frame: Single); cdecl = nil;
  // Update model animation pose, blending two animations
  UpdateModelAnimationEx: procedure(model: TModel; animA: TModelAnimation; frameA: Single; animB: TModelAnimation; frameB: Single; blend: Single); cdecl = nil;
  // Unload animation array data
  UnloadModelAnimations: procedure(anim: TModelAnimation; animCount: Integer); cdecl = nil;
  // Check model animation skeleton match
  IsModelAnimationValid: function(model: TModel; anim: TModelAnimation): Boolean; cdecl = nil;

  { Collision detection functions }

  // Check collision between two spheres
  CheckCollisionSpheres: function(centerA: TVector3; radiusA: Single; centerB: TVector3; radiusB: Single): Boolean; cdecl = nil;
  // Check collision between two bounding boxes
  CheckCollisionBoxes: function(box1: TBoundingBox; box2: TBoundingBox): Boolean; cdecl = nil;
  // Check collision between box and sphere
  CheckCollisionBoxSphere: function(box: TBoundingBox; center: TVector3; radius: Single): Boolean; cdecl = nil;
  // Get collision info between ray and sphere
  GetRayCollisionSphere: function(ray: TRay; center: TVector3; radius: Single): TRayCollision; cdecl = nil;
  // Get collision info between ray and box
  GetRayCollisionBox: function(ray: TRay; box: TBoundingBox): TRayCollision; cdecl = nil;
  // Get collision info between ray and mesh
  GetRayCollisionMesh: function(ray: TRay; mesh: TMesh; transform: TMatrix): TRayCollision; cdecl = nil;
  // Get collision info between ray and triangle
  GetRayCollisionTriangle: function(ray: TRay; p1: TVector3; p2: TVector3; p3: TVector3): TRayCollision; cdecl = nil;
  // Get collision info between ray and quad
  GetRayCollisionQuad: function(ray: TRay; p1: TVector3; p2: TVector3; p3: TVector3; p4: TVector3): TRayCollision;  cdecl = nil;

//------------------------------------------------------------------------------------
// Audio Loading and Playing Functions (Module: audio)
//------------------------------------------------------------------------------------

type
  //typedef void (*AudioCallback)(void *bufferData, unsigned int frames); //zaher
  TAudioCallback = procedure(var bufferData; frames: Cardinal); cdecl;

var
  { Audio device management functions }

  // Initialize audio device and context
  InitAudioDevice: procedure; cdecl = nil;
  // Close the audio device and context
  CloseAudioDevice: procedure; cdecl = nil;
  // Check if audio device has been initialized successfully
  IsAudioDeviceReady: function: Boolean; cdecl = nil;
  // Set master volume (listener)
  SetMasterVolume: procedure(volume: Single); cdecl = nil;
  // Get master volume (listener)
  GetMasterVolume: function(): Single; cdecl = nil;

  { Wave/Sound loading/unloading functions }

  // Load wave data from file
  LoadWave: function(const fileName: PUTF8Char): TWave; cdecl = nil;
  // Load wave from memory buffer, fileType refers to extension: i.e. "wav"
  LoadWaveFromMemory: function(const fileType: PUTF8Char; fileData: PByte; dataSize: Integer): TWave; cdecl = nil;
  // Check if wave data is valid (data loaded and parameters)
  IsWaveValid: function(Wave: TWave): Boolean; cdecl = nil;
  // Load sound from file
  LoadSound: function(const fileName: PUTF8Char): TSound; cdecl = nil;
  // Load sound from wave data
  LoadSoundFromWave: function(Wave: TWave): TSound; cdecl = nil;
  // Load sound alias, new sound that shares the same sample data as the source sound, does not own the sound data
  LoadSoundAlias: function(Source: TSound): TSound; cdecl = nil;
  // Check if sound is valid (data loaded and buffers initialized)
  IsSoundValid: function(Sound: TSound): Boolean; cdecl = nil;
  // Update sound buffer with new data (default data format: 32 bit float, stereo)
  UpdateSound: procedure(sound: TSound; const data: Pointer; frameCount: Integer); cdecl = nil;
  // Unload wave data
  UnloadWave: procedure(wave: TWave); cdecl = nil;
  // Unload sound
  UnloadSound: procedure(sound: TSound); cdecl = nil;
  // Unload sound alias (does not deallocate sample data)
  UnloadSoundAlias: procedure(alias: TSound); cdecl = nil;
  // Export wave data to file
  ExportWave: function(wave: TWave; const fileName: PUTF8Char): Boolean; cdecl = nil;
  // Export wave sample data to code (.h)
  ExportWaveAsCode: function(wave: TWave; const fileName: PUTF8Char): Boolean; cdecl = nil;

  { Wave/Sound management functions }

  // Play a sound
  PlaySound: procedure(Sound: TSound); cdecl = nil;
  // Stop playing a sound
  StopSound: procedure(Sound: TSound); cdecl = nil;
  // Pause a sound
  PauseSound: procedure(Sound: TSound); cdecl = nil;
  // Resume a paused sound
  ResumeSound: procedure(Sound: TSound); cdecl = nil;
  // Check if sound is currently playing
  IsSoundPlaying: function(Sound: TSound): Boolean; cdecl = nil;
  // Set volume for a sound (1.0 is max level)
  SetSoundVolume: procedure(Sound: TSound; volume: Single); cdecl = nil;
  // Set pitch for a sound (1.0 is base level)
  SetSoundPitch: procedure(Sound: TSound; pitch: Single); cdecl = nil;
  // Set pan for a sound (-1.0 left, 0.0 center, 1.0 right)
  SetSoundPan: procedure(Sound: TSound; pan: Single); cdecl = nil;
  // Copy a wave to a new wave
  WaveCopy: function(Wave: TWave): TWave; cdecl = nil;
  // Crop a wave to defined frames range
  WaveCrop: procedure(Wave: PWave; initFrame: Integer; finalFrame: Integer); cdecl = nil;
  // Convert wave data to desired format
  WaveFormat: procedure(Wave: PWave; sampleRate: Integer; sampleSize: Integer; channels: Integer); cdecl = nil;
  // Load samples data from wave as a 32bit float data array
  LoadWaveSamples: function(Wave: TWave): PSingle; cdecl = nil;
  // Unload samples data loaded with LoadWaveSamples()
  UnloadWaveSamples: procedure(samples: PSingle); cdecl = nil;

  { Music management functions }

  // Load music stream from file
  LoadMusicStream: function(const FileName: PUTF8Char): TMusic; cdecl = nil;
  // Load music stream from data
  LoadMusicStreamFromMemory: function(fileType: PUTF8Char; data:PByte; dataSize: Integer): TMusic; cdecl = nil;
  // Check if music stream is valid (context and buffers initialized)
  IsMusicValid: function(Music: TMusic): Boolean; cdecl = nil;
  // Unload music stream
  UnloadMusicStream: procedure(Music: TMusic); cdecl = nil;
  // Start music playing
  PlayMusicStream: procedure(Music: TMusic); cdecl = nil;
  // Check if music is playing
  IsMusicStreamPlaying:function(music: TMusic): Boolean; cdecl = nil;
  // Update buffers for music streaming
  UpdateMusicStream: procedure(Music: TMusic); cdecl = nil;
  // Stop music playing
  StopMusicStream: procedure(Music: TMusic); cdecl = nil;
  // Pause music playing
  PauseMusicStream: procedure(Music: TMusic); cdecl = nil;
  // Resume playing paused music
  ResumeMusicStream: procedure(Music: TMusic); cdecl = nil;
  // Seek music to a position (in seconds)
  SeekMusicStream: procedure(music:TMusic; position: Single); cdecl = nil;
  // Set volume for music (1.0 is max level)
  SetMusicVolume: procedure(Music: TMusic; volume: Single); cdecl = nil;
  // Set pitch for music (1.0 is base level)
  SetMusicPitch: procedure(Music: TMusic; pitch: Single); cdecl = nil;
  // Set pan for music (-1.0 left, 0.0 center, 1.0 right)
  SetMusicPan: procedure(Music: TMusic; pan: Single); cdecl = nil;
  // Get music time length (in seconds)
  GetMusicTimeLength: function(Music: TMusic): Single; cdecl = nil;
  // Get current music time played (in seconds)
  GetMusicTimePlayed: function(Music: TMusic): Single; cdecl = nil;

  { AudioStream management functions }

  // Load audio stream (to stream raw audio pcm data)
  LoadAudioStream: function(SampleRate: Cardinal; SampleSize: Cardinal; Channels: Cardinal): TAudioStream; cdecl = nil;
  // Check if audio stream is valid (buffers initialized)
  IsAudioStreamValid: function(Stream: TAudioStream): Boolean; cdecl = nil;
  // Unload audio stream and free memory
  UnloadAudioStream: procedure(stream: TAudioStream); cdecl = nil;
  // Update audio stream buffers with data
  UpdateAudioStream: procedure(Stream: TAudioStream; const Data: Pointer; FrameCount: Integer); cdecl = nil;
  // Check if any audio stream buffers requires refill
  IsAudioStreamProcessed: function(Stream: TAudioStream): Boolean; cdecl = nil;
  // Play audio stream
  PlayAudioStream: procedure(stream: TAudioStream); cdecl = nil;
  // Pause audio stream
  PauseAudioStream: procedure(stream: TAudioStream); cdecl = nil;
  // Resume audio stream
  ResumeAudioStream: procedure(stream: TAudioStream); cdecl = nil;
  // Check if audio stream is playing
  IsAudioStreamPlaying: function(stream: TAudioStream): Boolean; cdecl = nil;
  // Stop audio stream
  StopAudioStream: procedure(stream: TAudioStream); cdecl = nil;
  // Set volume for audio stream (1.0 is max level)
  SetAudioStreamVolume: procedure(stream: TAudioStream; volume: Single); cdecl = nil;
  // Set pitch for audio stream (1.0 is base level)
  SetAudioStreamPitch: procedure(stream: TAudioStream; pitch: Single); cdecl = nil;
  // Set pan for audio stream (-1.0 left, 0.0 center, 1.0 right)
  SetAudioStreamPan: procedure(stream: TAudioStream; pan: Single); cdecl = nil;
  // Default size for new audio streams
  SetAudioStreamBufferSizeDefault: procedure(size: Integer); cdecl = nil;
  // Audio thread callback to request new data
  SetAudioStreamCallback: procedure(Stream: TAudioStream; callback: TAudioCallback); cdecl = nil;

  // Attach audio stream processor to stream, receives frames x 2 samples as 'float' (stereo)
  AttachAudioStreamProcessor: procedure(Stream: TAudioStream; processor: TAudioCallback); cdecl = nil;
  // Detach audio stream processor from stream
  DetachAudioStreamProcessor: procedure(Stream: TAudioStream; processor: TAudioCallback); cdecl = nil;

  // Attach audio stream processor to the entire audio pipeline, receives frames x 2 samples as 'float' (stereo)
  AttachAudioMixedProcessor: procedure(processor: TAudioCallback); cdecl = nil;
  // Detach audio stream processor from the entire audio pipeline
  DetachAudioMixedProcessor: procedure(processor: TAudioCallback); cdecl = nil;

//------------------------------------------------------------------------------------
// Network (Module: network)
//------------------------------------------------------------------------------------

// IN PROGRESS: Check rnet.h for reference

{*
  Load library dynamically, use RayLibrary.Load to load it
*}

type

  { TmncRayLib }

  TmncRayLib = class(TmnLibrary)
  public
  protected
    procedure Link; override;
  end;

var
  RayLibrary: TmncRayLib = nil;

function Vector2Of(X, Y: Single): TVector2;
function Vector3Of(X, Y, Z: Single): TVector3;
function RectangleOf(X, Y, W, H: Single): TRectangle; overload;
function RectangleOf(ARect: TRect): TRectangle; overload;
function RectOf(X, Y, W, H: Integer): TRect; overload;
function PointOf(Vector2: TVector2): TPoint;

procedure InitLibrary;

implementation

function Vector2Of(X, Y: Single): TVector2;
begin
  Result := TVector2.Create(X, Y);
end;

function Vector3Of(X, Y, Z: Single): TVector3;
begin
  Result := TVector3.Create(X, Y, Z);
end;

function RectangleOf(X, Y, W, H: Single): TRectangle;
begin
  Result := TRectangle.Create(X, Y, W, H);
end;

function RectangleOf(ARect: TRect): TRectangle; overload;
begin
  Result := TRectangle.Create(ARect.Left, ARect.Top, ARect.Width, ARect.Height);
end;

function RectOf(X, Y, W, H: Integer): TRect;
begin
  Result := Rect(X, Y, W, H);
end;

function PointOf(Vector2: TVector2): TPoint;
begin
  Result := Point(Round(Vector2.X), Round(Vector2.Y));
end;

function TColorHelper.SetAlpha(AAlpha: Byte): TColor;
begin
  Result := Self;
  Result.RGBA.Alpha := AAlpha;
end;

{ TColor }

class operator TColor.Explicit(a: TRGBAColor): TColor;
begin
  Result.RGBA := a;
end;

class operator TColor.Explicit(a: Cardinal): TColor;
begin
  Result.Value := a;
end;

class operator TColor.Equal(a, b: TColor): Boolean;
begin
  Result := a.Value = b.Value;
end;

procedure TColor.SetRGB(AColor: TColor);
begin
  RGBA.Red := AColor.RGBA.Red;
  RGBA.Green := AColor.RGBA.Green;
  RGBA.Blue := AColor.RGBA.Blue;
end;

class operator TColor.Implicit(a: TRGBAColor): TColor;
begin
  Result.RGBA := a;
end;

class operator TColor.Implicit(a: Cardinal): TColor;
begin
  Result.Value := a;
end;

{ TRectangle }

constructor TRectangle.Create(AX, AY, AWidth, AHeight: Single);
begin
  X:= AX;
  Y:= AY;
  Width := AWidth;
  Height := AHeight;
end;

{ TColor }

function TRGBAColorHelper.ReplaceAlpha(AAlpha: Byte): TColor;
begin
  Result := Self;
  Result.RGBA.Alpha := AAlpha;
end;

function TRGBAColorHelper.ReplaceRGB(AColor: TColor): TColor;
begin
  Result := Self;
  Result.RGBA.Red := AColor.RGBA.Red;
  Result.RGBA.Green := AColor.RGBA.Green;
  Result.RGBA.Blue := AColor.RGBA.Blue;
end;

constructor TColorHelper.Create(ARed, AGreen, ABlue, AAlpha: Byte);
var
  aRGBAColor: TRGBAColor;
  aColor: TColor absolute aRGBAColor;
begin
  with aRGBAColor do
  begin
    Red := ARed;
    Green := AGreen;
    Blue := ABlue;
    Alpha := AAlpha;
  end;
  Self := aColor;
end;

constructor TColorHelper.Create(RGBAColor: TRGBAColor);
var
  aColor: TColor absolute RGBAColor;
begin
  Self := aColor;
end;

constructor TColorHelper.CreateRGBA(RGBA: Cardinal);
begin
  {$ifdef ENDIAN_LITTLE}
  Self := SwapEndian(RGBA);
  {$else}
  Self := RGBA; //TODO Swap it SwapEndian()
  {$endif}
end;

procedure TColorHelper.Clear;
begin
  Self := clBlank;
end;

{ TVector2 }

constructor TVector2.Create(AX, AY: Single);
begin
  X := AX;
  Y := AY;
end;

constructor TVector3.Create(AX, AY, AZ: Single);
begin
  X := AX;
  Y := AY;
  Z := AZ;
end;

{ TmncRayLib }

procedure TmncRayLib.Link;
begin
  RaiseError := True; //Raise error of one of this functions not exists
  GetAddress(@InitWindow, 'InitWindow');
  GetAddress(@WindowShouldClose, 'WindowShouldClose');
  GetAddress(@CloseWindow, 'CloseWindow');
  GetAddress(@IsWindowReady, 'IsWindowReady');
  GetAddress(@IsWindowFullscreen, 'IsWindowFullscreen');
  GetAddress(@IsWindowHidden, 'IsWindowHidden');
  GetAddress(@IsWindowMinimized, 'IsWindowMinimized');
  GetAddress(@IsWindowMaximized, 'IsWindowMaximized');
  GetAddress(@IsWindowFocused, 'IsWindowFocused');
  GetAddress(@IsWindowResized, 'IsWindowResized');
  GetAddress(@IsWindowState, 'IsWindowState');
  GetAddress(@SetWindowState, 'SetWindowState');
  GetAddress(@ClearWindowState, 'ClearWindowState');
  GetAddress(@ToggleFullscreen, 'ToggleFullscreen');
  GetAddress(@ToggleBorderlessWindowed, 'ToggleBorderlessWindowed');
  GetAddress(@MaximizeWindow, 'MaximizeWindow');
  GetAddress(@MinimizeWindow, 'MinimizeWindow');
  GetAddress(@RestoreWindow, 'RestoreWindow');
  GetAddress(@SetWindowIcon, 'SetWindowIcon');
  GetAddress(@SetWindowIcons, 'SetWindowIcons');

  GetAddress(@SetWindowTitle, 'SetWindowTitle');
  GetAddress(@SetWindowPosition, 'SetWindowPosition');
  GetAddress(@SetWindowMonitor, 'SetWindowMonitor');
  GetAddress(@SetWindowMinSize, 'SetWindowMinSize');
  GetAddress(@SetWindowMaxSize, 'SetWindowMaxSize');
  GetAddress(@SetWindowSize, 'SetWindowSize');
  GetAddress(@SetWindowOpacity, 'SetWindowOpacity');
  GetAddress(@SetWindowFocused, 'SetWindowFocused');
  GetAddress(@GetWindowHandle, 'GetWindowHandle');
  GetAddress(@GetScreenWidth, 'GetScreenWidth');
  GetAddress(@GetScreenHeight, 'GetScreenHeight');
  GetAddress(@GetRenderWidth, 'GetRenderWidth');
  GetAddress(@GetRenderHeight, 'GetRenderHeight');
  GetAddress(@GetMonitorCount, 'GetMonitorCount');
  GetAddress(@GetCurrentMonitor, 'GetCurrentMonitor');
  GetAddress(@GetMonitorPosition, 'GetMonitorPosition');
  GetAddress(@GetMonitorWidth, 'GetMonitorWidth');
  GetAddress(@GetMonitorHeight, 'GetMonitorHeight');
  GetAddress(@GetMonitorPhysicalWidth, 'GetMonitorPhysicalWidth');
  GetAddress(@GetMonitorPhysicalHeight, 'GetMonitorPhysicalHeight');
  GetAddress(@GetMonitorRefreshRate, 'GetMonitorRefreshRate');
  GetAddress(@GetWindowPosition, 'GetWindowPosition');
  GetAddress(@GetMonitorName, 'GetMonitorName');
  GetAddress(@GetWindowScaleDPI, 'GetWindowScaleDPI');
  GetAddress(@SetClipboardText, 'SetClipboardText');
  GetAddress(@GetClipboardText, 'GetClipboardText');
  GetAddress(@GetClipboardImage, 'GetClipboardImage');
  GetAddress(@EnableEventWaiting, 'EnableEventWaiting');
  GetAddress(@DisableEventWaiting, 'DisableEventWaiting');
  GetAddress(@ShowCursor, 'ShowCursor');
  GetAddress(@HideCursor, 'HideCursor');
  GetAddress(@IsCursorHidden, 'IsCursorHidden');
  GetAddress(@EnableCursor, 'EnableCursor');
  GetAddress(@DisableCursor, 'DisableCursor');
  GetAddress(@IsCursorOnScreen, 'IsCursorOnScreen');
  GetAddress(@ClearBackground, 'ClearBackground');
  GetAddress(@BeginDrawing, 'BeginDrawing');
  GetAddress(@EndDrawing, 'EndDrawing');
  GetAddress(@BeginMode2D, 'BeginMode2D');
  GetAddress(@EndMode2D, 'EndMode2D');
  GetAddress(@BeginMode3D, 'BeginMode3D');
  GetAddress(@EndMode3D, 'EndMode3D');
  GetAddress(@BeginTextureMode, 'BeginTextureMode');
  GetAddress(@EndTextureMode, 'EndTextureMode');
  GetAddress(@BeginShaderMode, 'BeginShaderMode');
  GetAddress(@EndShaderMode, 'EndShaderMode');
  GetAddress(@BeginBlendMode, 'BeginBlendMode');
  GetAddress(@EndBlendMode, 'EndBlendMode');
  GetAddress(@rlSetBlendFactorsSeparate, 'rlSetBlendFactorsSeparate');
  GetAddress(@BeginScissorMode, 'BeginScissorMode');
  GetAddress(@EndScissorMode, 'EndScissorMode');
  GetAddress(@BeginVrStereoMode, 'BeginVrStereoMode');
  GetAddress(@EndVrStereoMode, 'EndVrStereoMode');
  GetAddress(@LoadVrStereoConfig, 'LoadVrStereoConfig');
  GetAddress(@UnloadVrStereoConfig, 'UnloadVrStereoConfig');
  GetAddress(@LoadShader, 'LoadShader');
  GetAddress(@LoadShaderFromMemory, 'LoadShaderFromMemory');
  GetAddress(@IsShaderValid, 'IsShaderValid');
  GetAddress(@GetShaderLocation, 'GetShaderLocation');
  GetAddress(@GetShaderLocationAttrib, 'GetShaderLocationAttrib');
  GetAddress(@SetShaderValue, 'SetShaderValue');
  GetAddress(@SetShaderValueV, 'SetShaderValueV');
  GetAddress(@SetShaderValueMatrix, 'SetShaderValueMatrix');
  GetAddress(@SetShaderValueTexture, 'SetShaderValueTexture');
  GetAddress(@UnloadShader, 'UnloadShader');
  //GetAddress(@GetMouseRay, 'GetMouseRay');
  GetAddress(@GetScreenToWorldRay, 'GetScreenToWorldRay');
  GetAddress(@GetScreenToWorldRayEx, 'GetScreenToWorldRayEx');
  GetAddress(@GetCameraMatrix, 'GetCameraMatrix');
  GetAddress(@GetCameraMatrix2D, 'GetCameraMatrix2D');
  GetAddress(@GetWorldToScreen, 'GetWorldToScreen');
  GetAddress(@GetWorldToScreen2D, 'GetWorldToScreen2D');
  GetAddress(@GetScreenToWorld2D, 'GetScreenToWorld2D');
  GetAddress(@GetWorldToScreenEx, 'GetWorldToScreenEx');
  GetAddress(@SetTargetFPS, 'SetTargetFPS');
  GetAddress(@GetFPS, 'GetFPS');
  GetAddress(@GetFrameTime, 'GetFrameTime');
  GetAddress(@GetTime, 'GetTime');

  GetAddress(@SwapScreenBuffer, 'SwapScreenBuffer');
  GetAddress(@PollInputEvents, 'PollInputEvents');
  GetAddress(@WaitTime, 'WaitTime');

  GetAddress(@SetRandomSeed, 'SetRandomSeed');
  GetAddress(@GetRandomValue, 'GetRandomValue');
  GetAddress(@LoadRandomSequence, 'LoadRandomSequence');
  GetAddress(@UnloadRandomSequence, 'UnloadRandomSequence');

  GetAddress(@TakeScreenshot, 'TakeScreenshot');
  GetAddress(@SetConfigFlags, 'SetConfigFlags');
  GetAddress(@OpenURL, 'OpenURL');

  GetAddress(@TraceLog, 'TraceLog');
  GetAddress(@SetTraceLogLevel, 'SetTraceLogLevel');
  GetAddress(@MemAlloc, 'MemAlloc');
  GetAddress(@MemRealloc, 'MemRealloc');
  GetAddress(@MemFree, 'MemFree');

  GetAddress(@SetTraceLogCallback, 'SetTraceLogCallback');
  GetAddress(@SetLoadFileDataCallback, 'SetLoadFileDataCallback');
  GetAddress(@SetSaveFileDataCallback, 'SetSaveFileDataCallback');
  GetAddress(@SetLoadFileTextCallback, 'SetLoadFileTextCallback');
  GetAddress(@SetSaveFileTextCallback, 'SetSaveFileTextCallback');

  GetAddress(@ColorIsEqual, 'ColorIsEqual');
  GetAddress(@ColorToInt, 'ColorToInt');
  GetAddress(@ColorNormalize, 'ColorNormalize');
  GetAddress(@ColorFromNormalized, 'ColorFromNormalized');
  GetAddress(@ColorToHSV, 'ColorToHSV');
  GetAddress(@ColorFromHSV, 'ColorFromHSV');
  GetAddress(@ColorTint, 'ColorTint');
  GetAddress(@ColorBrightness, 'ColorBrightness');
  GetAddress(@ColorContrast, 'ColorContrast');
  GetAddress(@ColorAlpha, 'ColorAlpha');
  GetAddress(@ColorAlphaBlend, 'ColorAlphaBlend');
  GetAddress(@GetColor, 'GetColor');
  GetAddress(@Fade, 'Fade');
  GetAddress(@ColorLerp, 'ColorLerp');
  GetAddress(@LoadFileData, 'LoadFileData');
  GetAddress(@UnloadFileData, 'UnloadFileData');
  GetAddress(@SaveFileData, 'SaveFileData');
  GetAddress(@ExportDataAsCode, 'ExportDataAsCode');
  GetAddress(@LoadFileText, 'LoadFileText');
  GetAddress(@UnloadFileText, 'UnloadFileText');
  GetAddress(@SaveFileText, 'SaveFileText');
  GetAddress(@FileRename, 'FileRename');
  GetAddress(@FileRemove, 'FileRemove');
  GetAddress(@FileCopy, 'FileCopy');
  GetAddress(@FileMove, 'FileMove');
  GetAddress(@FileTextReplace, 'FileTextReplace');
  GetAddress(@FileTextFindIndex, 'FileTextFindIndex');
  GetAddress(@FileExists, 'FileExists');
  GetAddress(@IsFileExtension, 'IsFileExtension');
  GetAddress(@IsFileHidden, 'IsFileHidden');
  GetAddress(@GetFileLength, 'GetFileLength');
  GetAddress(@DirectoryExists, 'DirectoryExists');
  GetAddress(@GetFileExtension, 'GetFileExtension');
  GetAddress(@GetFileName, 'GetFileName');
  GetAddress(@GetFileNameWithoutExt, 'GetFileNameWithoutExt');
  GetAddress(@GetDirectoryPath, 'GetDirectoryPath');
  GetAddress(@GetPrevDirectoryPath, 'GetPrevDirectoryPath');
  GetAddress(@GetWorkingDirectory, 'GetWorkingDirectory');
  GetAddress(@GetApplicationDirectory, 'GetApplicationDirectory');
  GetAddress(@MakeDirectory, 'MakeDirectory');
  GetAddress(@ChangeDirectory, 'ChangeDirectory');
  GetAddress(@IsPathFile, 'IsPathFile');
  GetAddress(@IsPathDirectory, 'IsPathDirectory');
  GetAddress(@IsPathAbsolute, 'IsPathAbsolute');
  GetAddress(@IsFileNameValid, 'IsFileNameValid');
  GetAddress(@LoadDirectoryFiles, 'LoadDirectoryFiles');
  GetAddress(@LoadDirectoryFilesEx, 'LoadDirectoryFilesEx');
  GetAddress(@UnloadDirectoryFiles, 'UnloadDirectoryFiles');
  GetAddress(@IsFileDropped, 'IsFileDropped');
  GetAddress(@LoadDroppedFiles, 'LoadDroppedFiles');
  GetAddress(@UnloadDroppedFiles, 'UnloadDroppedFiles');
  GetAddress(@GetFileModTime, 'GetFileModTime');
  GetAddress(@GetDirectoryFileCount, 'GetDirectoryFileCount');
  GetAddress(@GetDirectoryFileCountEx, 'GetDirectoryFileCountEx');
  GetAddress(@CompressData, 'CompressData');
  GetAddress(@DecompressData, 'DecompressData');
  GetAddress(@EncodeDataBase64, 'EncodeDataBase64');
  GetAddress(@DecodeDataBase64, 'DecodeDataBase64');
  GetAddress(@ComputeCRC32, 'ComputeCRC32');
  GetAddress(@ComputeMD5, 'ComputeMD5');
  GetAddress(@ComputeSHA1, 'ComputeSHA1');
  GetAddress(@ComputeSHA256, 'ComputeSHA256');

  GetAddress(@LoadAutomationEventList, 'LoadAutomationEventList');
  GetAddress(@UnloadAutomationEventList, 'UnloadAutomationEventList');
  GetAddress(@ExportAutomationEventList, 'ExportAutomationEventList');
  GetAddress(@SetAutomationEventList, 'SetAutomationEventList');
  GetAddress(@SetAutomationEventBaseFrame, 'SetAutomationEventBaseFrame');
  GetAddress(@StartAutomationEventRecording, 'StartAutomationEventRecording');
  GetAddress(@StopAutomationEventRecording, 'StopAutomationEventRecording');
  GetAddress(@PlayAutomationEvent, 'PlayAutomationEvent');

  GetAddress(@IsKeyPressed, 'IsKeyPressed');
  GetAddress(@IsKeyPressedRepeat, 'IsKeyPressedRepeat');
  GetAddress(@IsKeyDown, 'IsKeyDown');
  GetAddress(@IsKeyReleased, 'IsKeyReleased');
  GetAddress(@IsKeyUp, 'IsKeyUp');
  GetAddress(@GetKeyPressed, 'GetKeyPressed');
  GetAddress(@GetCharPressed, 'GetCharPressed');
  GetAddress(@GetKeyName, 'GetKeyName');
  GetAddress(@SetExitKey, 'SetExitKey');

  GetAddress(@IsGamepadAvailable, 'IsGamepadAvailable');
  GetAddress(@GetGamepadName, 'GetGamepadName');
  GetAddress(@IsGamepadButtonPressed, 'IsGamepadButtonPressed');
  GetAddress(@IsGamepadButtonDown, 'IsGamepadButtonDown');
  GetAddress(@IsGamepadButtonReleased, 'IsGamepadButtonReleased');
  GetAddress(@IsGamepadButtonUp, 'IsGamepadButtonUp');
  GetAddress(@GetGamepadButtonPressed, 'GetGamepadButtonPressed');
  GetAddress(@GetGamepadAxisCount, 'GetGamepadAxisCount');
  GetAddress(@GetGamepadAxisMovement, 'GetGamepadAxisMovement');
  GetAddress(@SetGamepadMappings, 'SetGamepadMappings');
  GetAddress(@SetGamepadVibration, 'SetGamepadVibration');
  GetAddress(@IsMouseButtonPressed, 'IsMouseButtonPressed');
  GetAddress(@IsMouseButtonDown, 'IsMouseButtonDown');
  GetAddress(@IsMouseButtonReleased, 'IsMouseButtonReleased');
  GetAddress(@IsMouseButtonUp, 'IsMouseButtonUp');
  GetAddress(@GetMouseX, 'GetMouseX');
  GetAddress(@GetMouseY, 'GetMouseY');
  GetAddress(@GetMousePosition, 'GetMousePosition');
  GetAddress(@GetMouseDelta, 'GetMouseDelta');
  GetAddress(@SetMousePosition, 'SetMousePosition');
  GetAddress(@SetMouseOffset, 'SetMouseOffset');
  GetAddress(@SetMouseScale, 'SetMouseScale');
  GetAddress(@GetMouseWheelMove, 'GetMouseWheelMove');
  GetAddress(@GetMouseWheelMoveV, 'GetMouseWheelMoveV');
  GetAddress(@SetMouseCursor, 'SetMouseCursor');
  GetAddress(@GetTouchX, 'GetTouchX');
  GetAddress(@GetTouchY, 'GetTouchY');
  GetAddress(@GetTouchPosition, 'GetTouchPosition');
  GetAddress(@GetTouchPointId, 'GetTouchPointId');
  GetAddress(@GetTouchPointCount, 'GetTouchPointCount');
  GetAddress(@SetGesturesEnabled, 'SetGesturesEnabled');
  GetAddress(@IsGestureDetected, 'IsGestureDetected');
  GetAddress(@GetGestureDetected, 'GetGestureDetected');
  GetAddress(@GetGestureHoldDuration, 'GetGestureHoldDuration');
  GetAddress(@GetGestureDragVector, 'GetGestureDragVector');
  GetAddress(@GetGestureDragAngle, 'GetGestureDragAngle');
  GetAddress(@GetGesturePinchVector, 'GetGesturePinchVector');
  GetAddress(@GetGesturePinchAngle, 'GetGesturePinchAngle');
  GetAddress(@UpdateCamera, 'UpdateCamera');
  GetAddress(@UpdateCameraPro, 'UpdateCameraPro');
  GetAddress(@SetShapesTexture, 'SetShapesTexture');
  GetAddress(@GetShapesTexture, 'GetShapesTexture');
  GetAddress(@GetShapesTextureRectangle, 'GetShapesTextureRectangle');
  GetAddress(@DrawPixel, 'DrawPixel');
  GetAddress(@DrawPixelV, 'DrawPixelV');
  GetAddress(@DrawLine, 'DrawLine');
  GetAddress(@DrawLineV, 'DrawLineV');
  GetAddress(@DrawLineEx, 'DrawLineEx');
  GetAddress(@DrawLineStrip, 'DrawLineStrip');
  GetAddress(@DrawLineBezier, 'DrawLineBezier');
  GetAddress(@DrawLineDashed, 'DrawLineDashed');
  GetAddress(@DrawCircle, 'DrawCircle');
  GetAddress(@DrawCircleSector, 'DrawCircleSector');
  GetAddress(@DrawCircleSectorLines, 'DrawCircleSectorLines');
  GetAddress(@DrawCircleSectorLinesEx, 'DrawCircleSectorLinesEx');
  GetAddress(@DrawCircleGradient, 'DrawCircleGradient');
  GetAddress(@DrawCircleV, 'DrawCircleV');
  GetAddress(@DrawCircleLines, 'DrawCircleLines');
  GetAddress(@DrawCircleLinesV, 'DrawCircleLinesV');
  GetAddress(@DrawCircleLinesEx, 'DrawCircleLinesEx');
  GetAddress(@DrawEllipse, 'DrawEllipse');
  GetAddress(@DrawEllipseV, 'DrawEllipseV');
  GetAddress(@DrawEllipseLines, 'DrawEllipseLines');
  GetAddress(@DrawEllipseLinesV, 'DrawEllipseLinesV');
  GetAddress(@DrawEllipseLinesEx, 'DrawEllipseLinesEx');
  GetAddress(@DrawRing, 'DrawRing');
  GetAddress(@DrawRingLines, 'DrawRingLines');
  GetAddress(@DrawRingLinesEx, 'DrawRingLinesEx');
  GetAddress(@DrawRectangle, 'DrawRectangle');
  GetAddress(@DrawRectangleV, 'DrawRectangleV');
  GetAddress(@DrawRectangleRec, 'DrawRectangleRec');
  GetAddress(@DrawRectanglePro, 'DrawRectanglePro');
  GetAddress(@DrawRectangleGradientV, 'DrawRectangleGradientV');
  GetAddress(@DrawRectangleGradientH, 'DrawRectangleGradientH');
  GetAddress(@DrawRectangleGradientEx, 'DrawRectangleGradientEx');
  GetAddress(@DrawRectangleLines, 'DrawRectangleLines');
  GetAddress(@DrawRectangleLinesEx, 'DrawRectangleLinesEx');
  GetAddress(@DrawRectangleRounded, 'DrawRectangleRounded');
  GetAddress(@DrawRectangleRoundedLines, 'DrawRectangleRoundedLines');
  GetAddress(@DrawRectangleRoundedLinesEx, 'DrawRectangleRoundedLinesEx');
  GetAddress(@DrawTriangle, 'DrawTriangle');
  GetAddress(@DrawTriangleGradient, 'DrawTriangleGradient');
  GetAddress(@DrawTriangleLines, 'DrawTriangleLines');
  GetAddress(@DrawTriangleLinesEx, 'DrawTriangleLinesEx');
  GetAddress(@DrawTriangleFan, 'DrawTriangleFan');
  GetAddress(@DrawTriangleStrip, 'DrawTriangleStrip');
  GetAddress(@DrawPoly, 'DrawPoly');
  GetAddress(@DrawPolyLines, 'DrawPolyLines');
  GetAddress(@DrawPolyLinesEx, 'DrawPolyLinesEx');
  GetAddress(@DrawSplineLinear, 'DrawSplineLinear');
  GetAddress(@DrawSplineBasis, 'DrawSplineBasis');
  GetAddress(@DrawSplineCatmullRom, 'DrawSplineCatmullRom');
  GetAddress(@DrawSplineBezierQuadratic, 'DrawSplineBezierQuadratic');
  GetAddress(@DrawSplineBezierCubic, 'DrawSplineBezierCubic');
  GetAddress(@DrawSplineSegmentLinear, 'DrawSplineSegmentLinear');
  GetAddress(@DrawSplineSegmentBasis, 'DrawSplineSegmentBasis');
  GetAddress(@DrawSplineSegmentCatmullRom, 'DrawSplineSegmentCatmullRom');
  GetAddress(@DrawSplineSegmentBezierQuadratic, 'DrawSplineSegmentBezierQuadratic');
  GetAddress(@DrawSplineSegmentBezierCubic, 'DrawSplineSegmentBezierCubic');
  GetAddress(@GetSplinePointLinear, 'GetSplinePointLinear');
  GetAddress(@GetSplinePointBasis, 'GetSplinePointBasis');
  GetAddress(@GetSplinePointCatmullRom, 'GetSplinePointCatmullRom');
  GetAddress(@GetSplinePointBezierQuadratic, 'GetSplinePointBezierQuadratic');
  GetAddress(@GetSplinePointBezierCubic, 'GetSplinePointBezierCubic');
  GetAddress(@CheckCollisionRecs, 'CheckCollisionRecs');
  GetAddress(@CheckCollisionCircles, 'CheckCollisionCircles');
  GetAddress(@CheckCollisionCircleRec, 'CheckCollisionCircleRec');
  GetAddress(@CheckCollisionCircleLine, 'CheckCollisionCircleLine');
  GetAddress(@CheckCollisionPointRec, 'CheckCollisionPointRec');
  GetAddress(@CheckCollisionPointCircle, 'CheckCollisionPointCircle');
  GetAddress(@CheckCollisionPointTriangle, 'CheckCollisionPointTriangle');
  GetAddress(@CheckCollisionPointPoly, 'CheckCollisionPointPoly');
  GetAddress(@CheckCollisionLines, 'CheckCollisionLines');
  GetAddress(@CheckCollisionPointLine, 'CheckCollisionPointLine');
  GetAddress(@GetCollisionRec, 'GetCollisionRec');
  GetAddress(@LoadImage, 'LoadImage');
  GetAddress(@LoadImageRaw, 'LoadImageRaw');
  GetAddress(@LoadImageAnim, 'LoadImageAnim');
  GetAddress(@LoadImageAnimFromMemory, 'LoadImageAnimFromMemory');
  GetAddress(@LoadImageFromMemory, 'LoadImageFromMemory');
  GetAddress(@LoadImageFromTexture, 'LoadImageFromTexture');
  GetAddress(@LoadImageFromScreen, 'LoadImageFromScreen');
  GetAddress(@IsImageValid, 'IsImageValid');
  GetAddress(@UnloadImage, 'UnloadImage');
  GetAddress(@ExportImage, 'ExportImage');
  GetAddress(@ExportImageToMemory, 'ExportImageToMemory');
  GetAddress(@ExportImageAsCode, 'ExportImageAsCode');
  GetAddress(@LoadImageColors, 'LoadImageColors');
  GetAddress(@LoadImagePalette, 'LoadImagePalette');
  GetAddress(@UnloadImageColors, 'UnloadImageColors');
  GetAddress(@UnloadImagePalette, 'UnloadImagePalette');
  GetAddress(@GenImageColor, 'GenImageColor');
  GetAddress(@GenImageGradientLinear, 'GenImageGradientLinear');
  GetAddress(@GenImageGradientRadial, 'GenImageGradientRadial');
  GetAddress(@GenImageGradientSquare, 'GenImageGradientSquare');
  GetAddress(@GenImageChecked, 'GenImageChecked');
  GetAddress(@GenImageWhiteNoise, 'GenImageWhiteNoise');
  GetAddress(@GenImagePerlinNoise, 'GenImagePerlinNoise');
  GetAddress(@GenImageCellular, 'GenImageCellular');
  GetAddress(@GenImageText, 'GenImageText');
  GetAddress(@ImageCopy, 'ImageCopy');
  GetAddress(@ImageFromImage, 'ImageFromImage');
  GetAddress(@ImageFromChannel, 'ImageFromChannel');
  GetAddress(@ImageText, 'ImageText');
  GetAddress(@ImageTextEx, 'ImageTextEx');
  GetAddress(@ImageToPOT, 'ImageToPOT');
  GetAddress(@ImageFormat, 'ImageFormat');
  GetAddress(@ImageCrop, 'ImageCrop');
  GetAddress(@ImageAlphaCrop, 'ImageAlphaCrop');
  GetAddress(@ImageAlphaClear, 'ImageAlphaClear');
  GetAddress(@ImageAlphaMask, 'ImageAlphaMask');
  GetAddress(@ImageAlphaPremultiply, 'ImageAlphaPremultiply');
  GetAddress(@ImageBlurGaussian, 'ImageBlurGaussian');
  GetAddress(@ImageKernelConvolution, 'ImageKernelConvolution');
  GetAddress(@ImageResize, 'ImageResize');
  GetAddress(@ImageResizeNN, 'ImageResizeNN');
  GetAddress(@ImageResizeCanvas, 'ImageResizeCanvas');
  GetAddress(@ImageMipmaps, 'ImageMipmaps');
  GetAddress(@ImageDither, 'ImageDither');
  GetAddress(@ImageFlipVertical, 'ImageFlipVertical');
  GetAddress(@ImageFlipHorizontal, 'ImageFlipHorizontal');
  GetAddress(@ImageRotate, 'ImageRotate');
  GetAddress(@ImageRotateCW, 'ImageRotateCW');
  GetAddress(@ImageRotateCCW, 'ImageRotateCCW');
  GetAddress(@ImageColorTint, 'ImageColorTint');
  GetAddress(@ImageColorInvert, 'ImageColorInvert');
  GetAddress(@ImageColorGrayscale, 'ImageColorGrayscale');
  GetAddress(@ImageColorContrast, 'ImageColorContrast');
  GetAddress(@ImageColorBrightness, 'ImageColorBrightness');
  GetAddress(@ImageColorReplace, 'ImageColorReplace');
  GetAddress(@GetImageAlphaBorder, 'GetImageAlphaBorder');
  GetAddress(@GetImageColor, 'GetImageColor');
  GetAddress(@ImageClearBackground, 'ImageClearBackground');
  GetAddress(@ImageDrawPixel, 'ImageDrawPixel');
  GetAddress(@ImageDrawPixelV, 'ImageDrawPixelV');
  GetAddress(@ImageDrawLine, 'ImageDrawLine');
  GetAddress(@ImageDrawLineV, 'ImageDrawLineV');
  GetAddress(@ImageDrawLineEx, 'ImageDrawLineEx');
  GetAddress(@ImageDrawLineStrip, 'ImageDrawLineStrip');
  GetAddress(@ImageDrawTriangle, 'ImageDrawTriangle');
  GetAddress(@ImageDrawTriangleGradient, 'ImageDrawTriangleGradient');
  GetAddress(@ImageDrawTriangleLines, 'ImageDrawTriangleLines');
  GetAddress(@ImageDrawTriangleFan, 'ImageDrawTriangleFan');
  GetAddress(@ImageDrawTriangleStrip, 'ImageDrawTriangleStrip');
  GetAddress(@ImageDrawRectangle, 'ImageDrawRectangle');
  GetAddress(@ImageDrawRectangleV, 'ImageDrawRectangleV');
  GetAddress(@ImageDrawRectangleRec, 'ImageDrawRectangleRec');
  GetAddress(@ImageDrawRectanglePro, 'ImageDrawRectanglePro');
  GetAddress(@ImageDrawRectangleLines, 'ImageDrawRectangleLines');
  GetAddress(@ImageDrawRectangleLinesEx, 'ImageDrawRectangleLinesEx');
  GetAddress(@ImageDrawRectangleGradientEx, 'ImageDrawRectangleGradientEx');
  GetAddress(@ImageDrawCircle, 'ImageDrawCircle');
  GetAddress(@ImageDrawCircleV, 'ImageDrawCircleV');
  GetAddress(@ImageDrawCircleLines, 'ImageDrawCircleLines');
  GetAddress(@ImageDrawCircleLinesV, 'ImageDrawCircleLinesV');
  GetAddress(@ImageDrawCircleGradient, 'ImageDrawCircleGradient');
  GetAddress(@ImageDrawImage, 'ImageDrawImage');
  GetAddress(@ImageDrawImageEx, 'ImageDrawImageEx');
  GetAddress(@ImageDrawImageRec, 'ImageDrawImageRec');
  GetAddress(@ImageDrawImagePro, 'ImageDrawImagePro');
  GetAddress(@ImageDrawText, 'ImageDrawText');
  GetAddress(@ImageDrawTextEx, 'ImageDrawTextEx');
  GetAddress(@ImageDrawTextPro, 'ImageDrawTextPro');
  GetAddress(@LoadTexture, 'LoadTexture');
  GetAddress(@LoadTextureFromImage, 'LoadTextureFromImage');
  GetAddress(@LoadTextureCubemap, 'LoadTextureCubemap');
  GetAddress(@LoadRenderTexture, 'LoadRenderTexture');
  GetAddress(@LoadRenderTextureEx, 'LoadRenderTextureEx');
  GetAddress(@IsTextureValid, 'IsTextureValid');
  GetAddress(@UnloadTexture, 'UnloadTexture');
  GetAddress(@IsRenderTextureValid, 'IsRenderTextureValid');
  GetAddress(@UnloadRenderTexture, 'UnloadRenderTexture');
  GetAddress(@UpdateTexture, 'UpdateTexture');
  GetAddress(@UpdateTextureRec, 'UpdateTextureRec');
  GetAddress(@GenTextureMipmaps, 'GenTextureMipmaps');
  GetAddress(@SetTextureFilter, 'SetTextureFilter');
  GetAddress(@SetTextureWrap, 'SetTextureWrap');
  GetAddress(@DrawTexture, 'DrawTexture');
  GetAddress(@DrawTextureV, 'DrawTextureV');
  GetAddress(@DrawTextureEx, 'DrawTextureEx');
  GetAddress(@DrawTextureRec, 'DrawTextureRec');
  GetAddress(@DrawTexturePro, 'DrawTexturePro');
  GetAddress(@DrawTextureNPatch, 'DrawTextureNPatch');

  GetAddress(@GetPixelColor, 'GetPixelColor');
  GetAddress(@SetPixelColor, 'SetPixelColor');
  GetAddress(@GetPixelDataSize, 'GetPixelDataSize');
  GetAddress(@GetFontDefault, 'GetFontDefault');
  GetAddress(@LoadFont, 'LoadFont');
  GetAddress(@LoadFontEx, 'LoadFontEx');
  GetAddress(@LoadFontFromImage, 'LoadFontFromImage');
  GetAddress(@LoadFontFromMemory, 'LoadFontFromMemory');
  GetAddress(@IsFontValid, 'IsFontValid');
  GetAddress(@LoadFontData, 'LoadFontData');
  GetAddress(@GenImageFontAtlas, 'GenImageFontAtlas');
  GetAddress(@UnloadFontData, 'UnloadFontData');
  GetAddress(@UnloadFont, 'UnloadFont');
  GetAddress(@ExportFontAsCode, 'ExportFontAsCode');
  GetAddress(@DrawFPS, 'DrawFPS');
  GetAddress(@DrawText, 'DrawText');
  GetAddress(@DrawTextEx, 'DrawTextEx');
  GetAddress(@DrawTextPro, 'DrawTextPro');
  GetAddress(@DrawTextCodepoint, 'DrawTextCodepoint');
  GetAddress(@DrawTextCodepoints, 'DrawTextCodepoints');
  GetAddress(@SetTextLineSpacing, 'SetTextLineSpacing');
  GetAddress(@MeasureText, 'MeasureText');
  GetAddress(@MeasureTextEx, 'MeasureTextEx');
  GetAddress(@MeasureTextCodepoints, 'MeasureTextCodepoints');
  GetAddress(@GetGlyphIndex, 'GetGlyphIndex');
  GetAddress(@GetGlyphInfo, 'GetGlyphInfo');
  GetAddress(@GetGlyphAtlasRec, 'GetGlyphAtlasRec');
  GetAddress(@LoadUTF8, 'LoadUTF8');
  GetAddress(@UnloadUTF8, 'UnloadUTF8');
  GetAddress(@LoadCodepoints, 'LoadCodepoints');
  GetAddress(@UnloadCodepoints, 'UnloadCodepoints');
  GetAddress(@GetCodepointCount, 'GetCodepointCount');
  GetAddress(@GetCodepoint, 'GetCodepoint');
  GetAddress(@GetCodepointNext, 'GetCodepointNext');
  GetAddress(@GetCodepointPrevious, 'GetCodepointPrevious');
  GetAddress(@CodepointToUTF8, 'CodepointToUTF8');
  GetAddress(@LoadTextLines, 'LoadTextLines');
  GetAddress(@UnloadTextLines, 'UnloadTextLines');
  GetAddress(@TextCopy, 'TextCopy');
  GetAddress(@TextIsEqual, 'TextIsEqual');
  GetAddress(@TextLength, 'TextLength');
  GetAddress(@TextFormat, 'TextFormat');
  GetAddress(@TextSubtext, 'TextSubtext');
  GetAddress(@TextRemoveSpaces, 'TextRemoveSpaces');
  GetAddress(@GetTextBetween, 'GetTextBetween');
  GetAddress(@TextReplace, 'TextReplace');
  GetAddress(@TextReplaceAlloc, 'TextReplaceAlloc');
  GetAddress(@TextReplaceBetween, 'TextReplaceBetween');
  GetAddress(@TextReplaceBetweenAlloc, 'TextReplaceBetweenAlloc');
  GetAddress(@TextInsert, 'TextInsert');
  GetAddress(@TextInsertAlloc, 'TextInsertAlloc');
  GetAddress(@TextJoin, 'TextJoin');
  GetAddress(@TextSplit, 'TextSplit');
  GetAddress(@TextAppend, 'TextAppend');
  GetAddress(@TextFindIndex, 'TextFindIndex');
  GetAddress(@TextToUpper, 'TextToUpper');
  GetAddress(@TextToLower, 'TextToLower');
  GetAddress(@TextToPascal, 'TextToPascal');
  GetAddress(@TextToSnake, 'TextToSnake');
  GetAddress(@TextToCamel, 'TextToCamel');
  GetAddress(@TextToInteger, 'TextToInteger');
  GetAddress(@TextToFloat, 'TextToFloat');

  GetAddress(@DrawLine3D, 'DrawLine3D');
  GetAddress(@DrawPoint3D, 'DrawPoint3D');
  GetAddress(@DrawCircle3D, 'DrawCircle3D');
  GetAddress(@DrawTriangle3D, 'DrawTriangle3D');
  GetAddress(@DrawTriangleStrip3D, 'DrawTriangleStrip3D');
  GetAddress(@DrawCube, 'DrawCube');
  GetAddress(@DrawCubeV, 'DrawCubeV');
  GetAddress(@DrawCubeWires, 'DrawCubeWires');
  GetAddress(@DrawCubeWiresV, 'DrawCubeWiresV');
  GetAddress(@DrawSphere, 'DrawSphere');
  GetAddress(@DrawSphereEx, 'DrawSphereEx');
  GetAddress(@DrawSphereWires, 'DrawSphereWires');
  GetAddress(@DrawCylinder, 'DrawCylinder');
  GetAddress(@DrawCylinderEx, 'DrawCylinderEx');
  GetAddress(@DrawCylinderWires, 'DrawCylinderWires');
  GetAddress(@DrawCylinderWiresEx, 'DrawCylinderWiresEx');
  GetAddress(@DrawCapsule, 'DrawCapsule');
  GetAddress(@DrawCapsuleWires, 'DrawCapsuleWires');
  GetAddress(@DrawPlane, 'DrawPlane');
  GetAddress(@DrawRay, 'DrawRay');
  GetAddress(@DrawGrid, 'DrawGrid');

  GetAddress(@LoadModel, 'LoadModel');
  GetAddress(@IsModelValid, 'IsModelValid');
  GetAddress(@LoadModelFromMesh, 'LoadModelFromMesh');
  GetAddress(@UnloadModel, 'UnloadModel');
  GetAddress(@GetModelBoundingBox, 'GetModelBoundingBox');
  GetAddress(@DrawModel, 'DrawModel');
  GetAddress(@DrawModelEx, 'DrawModelEx');
  GetAddress(@DrawModelWires, 'DrawModelWires');
  GetAddress(@DrawModelWiresEx, 'DrawModelWiresEx');
  GetAddress(@rlPushMatrix, 'rlPushMatrix');
  GetAddress(@rlPopMatrix, 'rlPopMatrix');
  GetAddress(@rlTranslatef, 'rlTranslatef');
  GetAddress(@rlRotatef, 'rlRotatef');
  GetAddress(@rlScalef, 'rlScalef');
  GetAddress(@rlMultMatrixf, 'rlMultMatrixf');
  GetAddress(@rlEnableDepthMask, 'rlEnableDepthMask');
  GetAddress(@rlDisableDepthMask, 'rlDisableDepthMask');
  GetAddress(@rlEnableDepthTest, 'rlEnableDepthTest');
  GetAddress(@rlDisableDepthTest, 'rlDisableDepthTest');
  GetAddress(@rlEnableBackfaceCulling, 'rlEnableBackfaceCulling');
  GetAddress(@rlDisableBackfaceCulling, 'rlDisableBackfaceCulling');
  GetAddress(@DrawBoundingBox, 'DrawBoundingBox');
  GetAddress(@DrawBillboard, 'DrawBillboard');
  GetAddress(@DrawBillboardRec, 'DrawBillboardRec');
  GetAddress(@DrawBillboardPro, 'DrawBillboardPro');
  GetAddress(@UploadMesh, 'UploadMesh');
  GetAddress(@UpdateMeshBuffer, 'UpdateMeshBuffer');
  GetAddress(@UnloadMesh, 'UnloadMesh');
  GetAddress(@DrawMesh, 'DrawMesh');
  GetAddress(@DrawMeshInstanced, 'DrawMeshInstanced');
  GetAddress(@ExportMesh, 'ExportMesh');
  GetAddress(@ExportMeshAsCode, 'ExportMeshAsCode');
  GetAddress(@GetMeshBoundingBox, 'GetMeshBoundingBox');
  GetAddress(@GenMeshTangents, 'GenMeshTangents');

  GetAddress(@GenMeshPoly, 'GenMeshPoly');
  GetAddress(@GenMeshPlane, 'GenMeshPlane');
  GetAddress(@GenMeshCube, 'GenMeshCube');
  GetAddress(@GenMeshSphere, 'GenMeshSphere');
  GetAddress(@GenMeshHemiSphere, 'GenMeshHemiSphere');
  GetAddress(@GenMeshCylinder, 'GenMeshCylinder');
  GetAddress(@GenMeshCone, 'GenMeshCone');
  GetAddress(@GenMeshTorus, 'GenMeshTorus');
  GetAddress(@GenMeshKnot, 'GenMeshKnot');
  GetAddress(@GenMeshHeightmap, 'GenMeshHeightmap');
  GetAddress(@GenMeshCubicmap, 'GenMeshCubicmap');

  GetAddress(@LoadMaterials, 'LoadMaterials');
  GetAddress(@IsMaterialValid, 'IsMaterialValid');
  GetAddress(@LoadMaterialDefault, 'LoadMaterialDefault');
  GetAddress(@UnloadMaterial, 'UnloadMaterial');
  GetAddress(@SetMaterialTexture, 'SetMaterialTexture');
  GetAddress(@SetModelMeshMaterial, 'SetModelMeshMaterial');

  GetAddress(@LoadModelAnimations, 'LoadModelAnimations');
  GetAddress(@UpdateModelAnimation, 'UpdateModelAnimation');
  GetAddress(@UpdateModelAnimationEx, 'UpdateModelAnimationEx');
  GetAddress(@UnloadModelAnimations, 'UnloadModelAnimations');
  GetAddress(@IsModelAnimationValid, 'IsModelAnimationValid');

  GetAddress(@CheckCollisionSpheres, 'CheckCollisionSpheres');
  GetAddress(@CheckCollisionBoxes, 'CheckCollisionBoxes');
  GetAddress(@CheckCollisionBoxSphere, 'CheckCollisionBoxSphere');
  GetAddress(@GetRayCollisionSphere, 'GetRayCollisionSphere');
  GetAddress(@GetRayCollisionBox, 'GetRayCollisionBox');
  GetAddress(@GetRayCollisionMesh, 'GetRayCollisionMesh');
  GetAddress(@GetRayCollisionTriangle, 'GetRayCollisionTriangle');
  GetAddress(@GetRayCollisionQuad, 'GetRayCollisionQuad');

  GetAddress(@InitAudioDevice, 'InitAudioDevice');
  GetAddress(@CloseAudioDevice, 'CloseAudioDevice');
  GetAddress(@IsAudioDeviceReady, 'IsAudioDeviceReady');
  GetAddress(@SetMasterVolume, 'SetMasterVolume');
  GetAddress(@GetMasterVolume, 'GetMasterVolume');
  GetAddress(@LoadWave, 'LoadWave');
  GetAddress(@LoadWaveFromMemory, 'LoadWaveFromMemory');
  GetAddress(@IsWaveValid, 'IsWaveValid');
  GetAddress(@LoadSound, 'LoadSound');
  GetAddress(@LoadSoundAlias, 'LoadSoundAlias');
  GetAddress(@IsSoundValid, 'IsSoundValid');
  GetAddress(@LoadSoundFromWave, 'LoadSoundFromWave');
  GetAddress(@UpdateSound, 'UpdateSound');
  GetAddress(@UnloadWave, 'UnloadWave');
  GetAddress(@UnloadSound, 'UnloadSound');
  GetAddress(@UnloadSoundAlias, 'UnloadSoundAlias');
  GetAddress(@ExportWave, 'ExportWave');
  GetAddress(@ExportWaveAsCode, 'ExportWaveAsCode');
  GetAddress(@PlaySound, 'PlaySound');
  GetAddress(@StopSound, 'StopSound');
  GetAddress(@PauseSound, 'PauseSound');
  GetAddress(@ResumeSound, 'ResumeSound');
  GetAddress(@IsSoundPlaying, 'IsSoundPlaying');
  GetAddress(@SetSoundVolume, 'SetSoundVolume');
  GetAddress(@SetSoundPitch, 'SetSoundPitch');
  GetAddress(@SetSoundPan, 'SetSoundPan');
  GetAddress(@WaveCopy, 'WaveCopy');
  GetAddress(@WaveCrop, 'WaveCrop');
  GetAddress(@WaveFormat, 'WaveFormat');
  GetAddress(@LoadWaveSamples, 'LoadWaveSamples');
  GetAddress(@UnloadWaveSamples, 'UnloadWaveSamples');
  GetAddress(@LoadMusicStream, 'LoadMusicStream');
  GetAddress(@LoadMusicStreamFromMemory, 'LoadMusicStreamFromMemory');
  GetAddress(@IsMusicValid, 'IsMusicValid');
  GetAddress(@UnloadMusicStream, 'UnloadMusicStream');
  GetAddress(@PlayMusicStream, 'PlayMusicStream');
  GetAddress(@IsMusicStreamPlaying, 'IsMusicStreamPlaying');
  GetAddress(@UpdateMusicStream, 'UpdateMusicStream');
  GetAddress(@StopMusicStream, 'StopMusicStream');
  GetAddress(@PauseMusicStream, 'PauseMusicStream');
  GetAddress(@ResumeMusicStream, 'ResumeMusicStream');
  GetAddress(@SeekMusicStream, 'SeekMusicStream');
  GetAddress(@SetMusicVolume, 'SetMusicVolume');
  GetAddress(@SetMusicPitch, 'SetMusicPitch');
  GetAddress(@SetMusicPan, 'SetMusicPan');
  GetAddress(@GetMusicTimeLength, 'GetMusicTimeLength');
  GetAddress(@GetMusicTimePlayed, 'GetMusicTimePlayed');
  GetAddress(@LoadAudioStream, 'LoadAudioStream');
  GetAddress(@IsAudioStreamValid, 'IsAudioStreamValid');
  GetAddress(@UnloadAudioStream, 'UnloadAudioStream');
  GetAddress(@UpdateAudioStream, 'UpdateAudioStream');
  GetAddress(@IsAudioStreamProcessed, 'IsAudioStreamProcessed');
  GetAddress(@PlayAudioStream, 'PlayAudioStream');
  GetAddress(@PauseAudioStream, 'PauseAudioStream');
  GetAddress(@ResumeAudioStream, 'ResumeAudioStream');
  GetAddress(@IsAudioStreamPlaying, 'IsAudioStreamPlaying');
  GetAddress(@StopAudioStream, 'StopAudioStream');
  GetAddress(@SetAudioStreamVolume, 'SetAudioStreamVolume');
  GetAddress(@SetAudioStreamPitch, 'SetAudioStreamPitch');
  GetAddress(@SetAudioStreamPan, 'SetAudioStreamPan');
  GetAddress(@SetAudioStreamBufferSizeDefault, 'SetAudioStreamBufferSizeDefault');
  GetAddress(@SetAudioStreamCallback, 'SetAudioStreamCallback');
  GetAddress(@AttachAudioStreamProcessor, 'AttachAudioStreamProcessor');
  GetAddress(@DetachAudioStreamProcessor, 'DetachAudioStreamProcessor');
  GetAddress(@AttachAudioMixedProcessor, 'AttachAudioMixedProcessor');
  GetAddress(@DetachAudioMixedProcessor, 'DetachAudioMixedProcessor');
end;

procedure InitLibrary;
begin
  RayLibrary.Load;
end;

initialization
  {$ifdef WIN64}
  RayLibrary := TmncRayLib.Create('raylib-6.2-64.dll');
  {$else}
  RayLibrary := TmncRayLib.Create('raylib-6.2-32.dll');
  {$endif}
finalization
  FreeAndNil(RayLibrary);
end.
