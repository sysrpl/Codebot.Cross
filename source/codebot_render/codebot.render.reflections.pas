{ <include docs/codebot.render.reflections.txt> }
unit Codebot.Render.Reflections;

{$i render.inc}

interface

uses
  Math,
  Codebot.System,
  Codebot.Geometry,
  Codebot.Render.Contexts,
  Codebot.Render.Buffers,
  Codebot.Render.Shaders;

const
  { The range of the size of the reflection map as a part of the width and
    height of the screen }
  LeastReflectionScale = 0.25;
  MostReflectionScale = 1;
  { The most levels of blur the reflection map is made with, each half the
    width and height of the last }
  MostReflectionLevels = 7;
  { A range of how much wider the blur of a reflection grows for each unit
    of height above the floor, such as for a slider }
  LeastReflectionSpread = 0;
  MostReflectionSpread = 0.5;
  { The range of how strongly the floor reflects }
  LeastReflectionStrength = 0;
  MostReflectionStrength = 1;
  { A range of the height by which reflections fade away, in the units of
    the world, suited to things about one unit in size, such as for a
    slider, where 0 is no fade }
  LeastReflectionFade = 0;
  MostReflectionFade = 10;

{ EnvironmentLighting is GLSL source for a fragment shader which reads the
  surroundings of a scene from a TEnvironmentMap. Put it before the uniforms
  of the shader, and before SurfaceReflectionLighting, which uses it. It
  declares the uniforms environmentMap, environmentOn, and
  environmentBrightness, which the map sets for each program given to its
  AddProgram, and defines

    vec3 environmentAt(vec3 direction, float lod)

  which returns the color of the surroundings seen along a direction in the
  world, from a level of blur of the map, 0 for the sharpest.

  The map is a light probe in the angular map layout: a circle whose middle
  looks straight ahead, along -z, and whose edge looks straight behind, with
  up at the top. A direction at an angle from straight ahead is placed at
  that angle over pi of the way from the middle to the edge. }

const
  EnvironmentLighting =
    'uniform sampler2D environmentMap;'#10 +
    'uniform bool environmentOn;'#10 +
    'uniform float environmentBrightness;'#10 +
    'vec3 environmentAt(vec3 direction, float lod) {'#10 +
    '  highp vec3 d = normalize(direction);'#10 +
    '  highp float side = length(d.xy);'#10 +
    '  highp vec2 p = vec2(1.0, 0.0);'#10 +
    '  if (side > 0.00001)'#10 +
    '    p = d.xy * (acos(clamp(-d.z, -1.0, 1.0)) / (3.14159265 * side));'#10 +
    '  vec2 uv = vec2(p.x * 0.5 + 0.5, 0.5 - p.y * 0.5);'#10 +
    '  return textureLod(environmentMap, uv, lod).rgb * environmentBrightness;'#10 +
    '}'#10;

{ TCustomEnvironmentMap is the surroundings of a scene, a light probe image
  of all that is seen from one point, in the angular map layout. It draws the
  surroundings behind a scene with DrawBackground, and programs which include
  EnvironmentLighting and were given to AddProgram read them between Bind and
  Unbind, such as for reflections. The texture is made by the scene, with
  mipmaps for blurred reads, and given to SetTexture. }

type
  TCustomEnvironmentMap = class
  private
    type
      TEnvironmentProgram = record
        Prog: TShaderProgram;
        MapLocation: Integer;
        OnLocation: Integer;
        BrightnessLocation: Integer;
      end;
    var
      FBackProgram: TShaderProgram;
      FInverseLocation: Integer;
      FAlphaLocation: Integer;
      FBackMapLocation: Integer;
      FBackBrightnessLocation: Integer;
      FQuad: TFlatVertexBuffer;
      FTexture: Integer;
      FPrograms: TArray<TEnvironmentProgram>;
      FEnabled: Boolean;
      FBrightness: Float;
      FSlot: Integer;
      FBound: Boolean;
    procedure SetBrightness(Value: Float);
    procedure UpdatePrograms(Active: Boolean);
  protected
    { Whether the surroundings are drawn and read. When False nothing is
      drawn by DrawBackground and environmentOn is false. }
    property Enabled: Boolean read FEnabled write FEnabled;
    { How bright the surroundings are, from 0 up }
    property Brightness: Float read FBrightness write SetBrightness;
    { The texture slot the map is bound to while drawing }
    property Slot: Integer read FSlot write FSlot;
  public
    { Create the program which draws the surroundings. It must be created and
      freed while the render context is current. }
    constructor Create;
    destructor Destroy; override;
    { The texture of the light probe, in the angular map layout, which the
      scene makes and frees }
    procedure SetTexture(Texture: Integer);
    { Give a program which includes EnvironmentLighting the slot of the map
      and its uniforms. Its surroundings are on only between Bind and
      Unbind. }
    procedure AddProgram(Prog: TShaderProgram);
    { Draw the surroundings over everything drawn into, as seen through a
      projection times view, with an alpha written to every pixel. Depth is
      neither tested nor written, so draw it first. Nothing is drawn when
      Enabled is False or there is no texture. }
    procedure DrawBackground(const ViewProjection: TMatrix4x4; Alpha: Float = 1);
    { Bind the map to Slot and turn the surroundings of the programs on }
    procedure Bind;
    { Unbind the map and turn the surroundings of the programs off }
    procedure Unbind;
    { Whether the surroundings can be drawn, Enabled with a texture }
    function Ready: Boolean;
  end;

{ TEnvironmentMap is the surroundings of a scene with its options
  published }

  TEnvironmentMap = class(TCustomEnvironmentMap)
  public
    property Enabled;
    property Brightness;
    property Slot;
  end;

{ ReflectionLighting is GLSL source for a fragment shader which draws the
  floor and reads the reflection of a TFloorReflection. Put it before the
  uniforms of the shader. It declares the uniforms reflectionMap,
  reflectionOn, reflectionScreen, reflectionStrength, reflectionFaceOn,
  reflectionSpread, reflectionRange, reflectionFade, and reflectionMaxLod,
  which the reflection sets for each program given to its AddProgram, and
  defines

    vec4 reflectionAt(vec3 normal, vec3 toCamera)

  which returns the color reflected at the pixel being shaded in rgb, and how
  much of it shows in a, from 0 to 1. Normal is the normal of the floor and
  toCamera the direction from the pixel toward the camera, both normalized.
  Mix it over the color of the floor:

    vec4 r = reflectionAt(n, v);
    shade = mix(shade, r.rgb, r.a);

  a is 0 when the reflection is off or is not bound.

  How much shows rises from FaceOn, seen straight on, to all of Strength at a
  grazing angle, the Fresnel effect of Schlick's approximation. The blur
  grows with the height above the floor of what is reflected, so a thing
  touching the floor is sharp where it touches and blurrier higher up. The
  height is read from a blurred level of the map, so the blur changes
  smoothly across the reflection. The width of the blur is worked out in the
  units of the world and turned into pixels by the distance from the camera,
  so it looks the same close up and far away. }

const
  ReflectionLighting =
    'uniform sampler2D reflectionMap;'#10 +
    'uniform bool reflectionOn;'#10 +
    'uniform highp vec2 reflectionScreen;'#10 +
    'uniform float reflectionStrength;'#10 +
    'uniform float reflectionFaceOn;'#10 +
    'uniform highp float reflectionSpread;'#10 +
    'uniform float reflectionRange;'#10 +
    'uniform float reflectionFade;'#10 +
    'uniform float reflectionMaxLod;'#10 +
    'vec4 reflectionAt(vec3 normal, vec3 toCamera) {'#10 +
    '  if (!reflectionOn) return vec4(0.0);'#10 +
    '  highp vec2 uv = gl_FragCoord.xy / reflectionScreen;'#10 +
    '  float height = textureLod(reflectionMap, uv, min(2.0, reflectionMaxLod)).a * reflectionRange;'#10 +
    '  highp float z = 1.0 / gl_FragCoord.w;'#10 +
    '  float pixels = height * reflectionSpread / z;'#10 +
    '  float lod = clamp(log2(max(pixels, 1.0)), 0.0, reflectionMaxLod);'#10 +
    '  vec3 color = textureLod(reflectionMap, uv, lod).rgb;'#10 +
    '  float facing = 1.0 - clamp(dot(normal, toCamera), 0.0, 1.0);'#10 +
    '  float facing2 = facing * facing;'#10 +
    '  float fresnel = reflectionFaceOn + (1.0 - reflectionFaceOn) * facing2 * facing2 * facing;'#10 +
    '  float fade = reflectionFade > 0.0 ? 1.0 - smoothstep(0.0, reflectionFade, height) : 1.0;'#10 +
    '  return vec4(color, reflectionStrength * fresnel * fade);'#10 +
    '}'#10;

{ TCustomFloorReflection reflects things in a flat floor, sharp where they
  touch the floor and blurrier the higher above it they are. Things are drawn
  again mirrored in the floor, with a cheap program which has no shadows or
  occlusion, into a map smaller than the screen. The map is then made into
  levels of blur, each half the size of the last, which the floor reads from
  by the height above the floor of what it reflects.

  Each frame, between StartRecording and StopRecording, draw everything which
  should be reflected, but not the floor, with MirrorProgram, calling
  SetModel before each draw. StopRecording then makes the levels of blur.
  Draw the floor between Bind and Unbind with a program which includes
  ReflectionLighting and was given to AddProgram.

    if Reflection.StartRecording(ViewProjection, Eye, Width, Height) then
    begin
      for each thing but the floor:
        Mesh.SetProgram(Reflection.MirrorProgram.Handle);
        Reflection.SetModel(Model);
        Mesh.Draw;
      Reflection.StopRecording;
    end;
    Reflection.Bind;
    draw the scene
    Reflection.Unbind; }

type
  TCustomFloorReflection = class
  private
    type
      TReflectionProgram = record
        Prog: TShaderProgram;
        MapLocation: Integer;
        OnLocation: Integer;
        ScreenLocation: Integer;
        StrengthLocation: Integer;
        FaceOnLocation: Integer;
        SpreadLocation: Integer;
        RangeLocation: Integer;
        FadeLocation: Integer;
        MaxLodLocation: Integer;
      end;
    var
      FMirrorProgram: TShaderProgram;
      FMvpLocation: Integer;
      FModelLocation: Integer;
      FPlaneLocation: Integer;
      FLightLocation: Integer;
      FCameraLocation: Integer;
      FRangeLocation: Integer;
      FDownProgram: TShaderProgram;
      FTexelLocation: Integer;
      FQuad: TFlatVertexBuffer;
      FTexture: Integer;
      FDepthTexture: Integer;
      FFrames: TArray<Integer>;
      FLevels: Integer;
      FMapWidth: Integer;
      FMapHeight: Integer;
      FScreenWidth: Integer;
      FScreenHeight: Integer;
      FViewProjection: TMatrix4x4;
      FMirror: TMatrix4x4;
      FProjScale: Float;
      FPrograms: TArray<TReflectionProgram>;
      FEnabled: Boolean;
      FScale: Float;
      FStrength: Float;
      FFaceOn: Float;
      FSpread: Float;
      FRange: Float;
      FFade: Float;
      FSky: TVec3;
      FFloorPoint: TVec3;
      FFloorNormal: TVec3;
      FLightDirection: TVec3;
      FEnvironment: TCustomEnvironmentMap;
      FSlot: Integer;
      FMade: Boolean;
      FRecording: Boolean;
      FBound: Boolean;
      FPriorFrame: Integer;
      FPriorDepthTest: Boolean;
      FPriorFrontFace: Integer;
      FPriorClear: array[0..3] of Single;
    procedure SetScale(Value: Float);
    procedure SetStrength(Value: Float);
    procedure SetFaceOn(Value: Float);
    procedure SetSpread(Value: Float);
    procedure SetRange(Value: Float);
    procedure SetFade(Value: Float);
    procedure Resize(Width, Height: Integer);
    procedure FreeFrames;
    procedure UpdatePrograms(Active: Boolean);
  protected
    { Whether things are reflected. When False nothing is recorded and
      reflectionAt returns no reflection. }
    property Enabled: Boolean read FEnabled write FEnabled;
    { The size of the reflection map as a part of the width and height of the
      screen, from LeastReflectionScale to MostReflectionScale. Half the
      width and height takes a quarter of the memory and time. }
    property Scale: Float read FScale write SetScale;
    { How much the floor reflects at a grazing angle, from
      LeastReflectionStrength to MostReflectionStrength }
    property Strength: Float read FStrength write SetStrength;
    { How much of Strength the floor reflects seen straight on, from 0 to 1.
      A polished floor reflects little seen from above and much more seen
      at a low angle. }
    property FaceOn: Float read FFaceOn write SetFaceOn;
    { How much wider the blur of a reflection grows for each unit of height
      above the floor of what is reflected, 0 for a sharp mirror.
      LeastReflectionSpread and MostReflectionSpread suit a slider. }
    property Spread: Float read FSpread write SetSpread;
    { The greatest height above the floor, in the units of the world, which
      the reflection map can tell apart. Anything higher is blurred as if it
      were at this height. }
    property Range: Float read FRange write SetRange;
    { The height above the floor, in the units of the world, by which a
      reflection fades away, or 0 for reflections which never fade }
    property Fade: Float read FFade write SetFade;
    { The color reflected where nothing is, which is usually the color the
      scene is cleared to }
    property Sky: TVec3 read FSky write FSky;
    { A point on the floor }
    property FloorPoint: TVec3 read FFloorPoint write FFloorPoint;
    { The direction up from the floor }
    property FloorNormal: TVec3 read FFloorNormal write FFloorNormal;
    { The direction toward the light, which lights the things reflected }
    property LightDirection: TVec3 read FLightDirection write FLightDirection;
    { The surroundings reflected where nothing is, mirrored in the floor, or
      nil for the color Sky. It is not owned. }
    property Environment: TCustomEnvironmentMap read FEnvironment write FEnvironment;
    { The texture slot the reflection map is bound to while drawing }
    property Slot: Integer read FSlot write FSlot;
  public
    { Create the programs of the reflection. ColorLocation and NormalLocation
      are the attribute locations of the colors and normals of the meshes
      drawn with MirrorProgram, 1 and 2 for TLitColorVertexBuffer, while
      their positions are at location 0. It must be created and freed while
      the render context is current. }
    constructor Create(ColorLocation: Integer = 1; NormalLocation: Integer = 2);
    destructor Destroy; override;
    { Give a program which includes ReflectionLighting the slot of the map
      and its uniforms. Its reflection is on only between Bind and Unbind. }
    procedure AddProgram(Prog: TShaderProgram);
    { Start drawing things mirrored in the floor, with the perspective
      projection times view of the camera, the position of the camera, and
      the size of the screen in pixels. Returns False when Enabled is False
      and nothing needs to be drawn. }
    function StartRecording(const ViewProjection: TMatrix4x4; const Eye: TVec3;
      Width, Height: Integer): Boolean;
    { Set the model matrix of the next thing drawn with MirrorProgram, which
      is mirrored in the floor }
    procedure SetModel(const Model: TMatrix4x4);
    { Stop drawing, after StartRecording returned True, and make the levels
      of blur. The frame buffer, viewport, depth testing, winding, and clear
      color in use before StartRecording are restored. }
    procedure StopRecording;
    { Bind the reflection map to Slot and turn the reflection of the programs
      on for drawing the scene }
    procedure Bind;
    { Unbind the map after drawing the scene and turn the reflection of the
      programs off }
    procedure Unbind;
    { The program to draw things mirrored with between StartRecording and
      StopRecording }
    property MirrorProgram: TShaderProgram read FMirrorProgram;
    { The matrix which mirrors a point in the floor, as of the last
      StartRecording }
    property Mirror: TMatrix4x4 read FMirror;
    { The texture holding the reflection in rgb and the height above the
      floor of what is reflected over Range in a, with its levels of blur }
    property Map: Integer read FTexture;
    { The width of the map in pixels }
    property MapWidth: Integer read FMapWidth;
    { The height of the map in pixels }
    property MapHeight: Integer read FMapHeight;
    { The number of levels of blur of the map }
    property Levels: Integer read FLevels;
  end;

{ TFloorReflection is a blurred reflection in a flat floor with its options
  published }

  TFloorReflection = class(TCustomFloorReflection)
  public
    property Enabled;
    property Scale;
    property Strength;
    property FaceOn;
    property Spread;
    property Range;
    property Fade;
    property Sky;
    property FloorPoint;
    property FloorNormal;
    property LightDirection;
    property Environment;
    property Slot;
  end;

const
  { The range of the width and height in texels of the map of a
    TFloorCapture, such as for a slider }
  LeastCaptureSize = 128;
  MostCaptureSize = 2048;
  { The most balls a TFloorCapture reflects as spheres }
  MostCaptureBalls = 4;

{ SurfaceReflectionLighting is GLSL source for a fragment shader which draws
  shiny things standing on or above a floor, such as metal walls and steel
  balls, and reads the floor seen from above by a TFloorCapture. Put it
  before the uniforms of the shader, after EnvironmentLighting, which it
  uses. It declares the uniforms whose names start with capture, which the
  capture sets for each program given to its AddProgram, and surfaceMaterial
  and surfaceSelf, which a TSurfaceReflection sets with Apply before each
  draw, and defines

    vec4 surfaceReflectionAt(highp vec3 point, vec3 normal, vec3 toCamera)

  which returns the color reflected at a point of the surface in rgb, and
  how much of it shows in a, from 0 to 1. Point is the position of the pixel
  in the world, normal the normal of the surface, and toCamera the direction
  from the pixel toward the camera, both normalized. Mix it over the color
  of the surface, tinted by the color of the metal:

    vec4 r = surfaceReflectionAt(worldPos, n, v);
    shade = mix(shade, r.rgb * base, r.a);

  a is 0 when the capture is off or is not bound.

  The ray reflected off the surface is followed down to where it lands on
  the floor, which is found exactly with one division. On its way it is
  stepped through the heights of the map in twelve even steps, and where it
  first passes below something standing on the floor, five halvings between
  the last two steps find the edge of that thing exactly, so its reflection
  is not cut into steps. Otherwise it stops at the floor. The color is read
  from the map there, blurred by how far the ray went times the Spread of
  the material, so a surface is sharp where it meets what it reflects and
  blurrier for what is farther away, as the floor is blurred by height.

  The balls given to the capture are not in the map, as a ball would find
  itself there. The ray is tested against each of them as a sphere, and a
  ball nearer than what the ray meets below is reflected as a plain gray
  sphere, lit by the light. Its edge is blurred like the rest of the
  reflection: it fades over a width of how far the ray went to reach the
  ball times the Spread of the material, measured as how close the ray
  passes to the ball's center, so a ball near the surface is reflected
  sharply and one farther away softly, blended over what lies behind it. A
  ball drawing itself skips its own index, surfaceSelf.

  A ray going up, or landing outside the map, reflects the surroundings of
  a TEnvironmentMap when one is bound, blurred more for a surface which
  blurs more. Without one it reflects a sky: a blend from Sky at the horizon
  to Zenith straight up, with a bright spot where the ray points at the
  light. Both are worked out in captureSkyAt.

  How much shows rises from the FaceOn of the material seen straight on to
  all of its Strength at a grazing angle, by Schlick's approximation. }

const
  SurfaceReflectionLighting =
    'uniform sampler2D captureMap;'#10 +
    'uniform bool captureOn;'#10 +
    'uniform highp mat4 captureMatrix;'#10 +
    'uniform highp vec4 capturePlane;'#10 +
    'uniform float captureRange;'#10 +
    'uniform highp float captureTexel;'#10 +
    'uniform float captureMaxLod;'#10 +
    'uniform vec3 captureSky;'#10 +
    'uniform vec3 captureZenith;'#10 +
    'uniform vec3 captureLight;'#10 +
    'uniform vec2 captureSpot;'#10 +
    'uniform highp vec4 captureBalls[4];'#10 +
    'uniform int captureBallCount;'#10 +
    'uniform vec3 captureBallColor;'#10 +
    'uniform vec3 surfaceMaterial;'#10 +
    'uniform int surfaceSelf;'#10 +
    'highp vec2 captureUV(highp vec3 x) {'#10 +
    '  highp vec4 c = captureMatrix * vec4(x, 1.0);'#10 +
    '  return c.xy * 0.5 + 0.5;'#10 +
    '}'#10 +
    'highp float captureGap(highp vec3 x) {'#10 +
    '  highp float stored = textureLod(captureMap, captureUV(x), 0.0).a * captureRange;'#10 +
    '  return dot(capturePlane.xyz, x) - capturePlane.w - stored;'#10 +
    '}'#10 +
    'vec3 captureSkyAt(vec3 r, float lod) {'#10 +
    '  if (environmentOn) return environmentAt(r, lod);'#10 +
    '  float up = clamp(dot(r, capturePlane.xyz), 0.0, 1.0);'#10 +
    '  vec3 sky = mix(captureSky, captureZenith, sqrt(up));'#10 +
    '  return sky + vec3(captureSpot.x * pow(max(dot(r, captureLight), 0.0), captureSpot.y));'#10 +
    '}'#10 +
    'highp float captureBallHit(highp vec3 o, highp vec3 r, float spread,'#10 +
    '  out vec3 shade, out float cover) {'#10 +
    '  highp float best = -1.0;'#10 +
    '  shade = vec3(0.0);'#10 +
    '  cover = 0.0;'#10 +
    '  for (int i = 0; i < 4; i++) {'#10 +
    '    if (i >= captureBallCount) break;'#10 +
    '    if (i == surfaceSelf) continue;'#10 +
    '    highp vec4 b = captureBalls[i];'#10 +
    '    highp vec3 oc = o - b.xyz;'#10 +
    '    highp float tc = -dot(oc, r);'#10 +
    '    if (tc <= 0.0) continue;'#10 +
    '    highp float d = sqrt(max(dot(oc, oc) - tc * tc, 0.0));'#10 +
    '    highp float w = max(tc * spread, captureTexel);'#10 +
    '    float c = 1.0 - smoothstep(b.w - w, b.w + w, d);'#10 +
    '    if (c <= 0.0) continue;'#10 +
    '    if (best < 0.0 || tc < best) {'#10 +
    '      best = tc;'#10 +
    '      cover = c;'#10 +
    '      highp float back = sqrt(max(b.w * b.w - d * d, 0.0));'#10 +
    '      vec3 bn = normalize(o + r * (tc - back) - b.xyz);'#10 +
    '      shade = captureBallColor * (0.35 + 0.65 * max(dot(bn, captureLight), 0.0));'#10 +
    '    }'#10 +
    '  }'#10 +
    '  return best;'#10 +
    '}'#10 +
    'vec4 surfaceReflectionAt(highp vec3 point, vec3 normal, vec3 toCamera) {'#10 +
    '  if (!captureOn) return vec4(0.0);'#10 +
    '  vec3 material = surfaceMaterial;'#10 +
    '  highp vec3 r = reflect(-toCamera, normal);'#10 +
    '  highp float h0 = dot(capturePlane.xyz, point) - capturePlane.w;'#10 +
    '  highp float down = -dot(r, capturePlane.xyz);'#10 +
    '  highp float went = -1.0;'#10 +
    '  if (down > 0.0001) {'#10 +
    '    highp float t = max(h0, 0.0) / down;'#10 +
    '    went = t;'#10 +
    '    highp float prevS = 0.0;'#10 +
    '    for (int i = 1; i <= 12; i++) {'#10 +
    '      highp float s = t * float(i) / 12.0;'#10 +
    '      if (captureGap(point + r * s) <= 0.0) {'#10 +
    '        highp float lo = prevS;'#10 +
    '        highp float hi = s;'#10 +
    '        for (int j = 0; j < 5; j++) {'#10 +
    '          highp float mid = (lo + hi) * 0.5;'#10 +
    '          if (captureGap(point + r * mid) <= 0.0) hi = mid; else lo = mid;'#10 +
    '        }'#10 +
    '        went = hi;'#10 +
    '        break;'#10 +
    '      }'#10 +
    '      prevS = s;'#10 +
    '    }'#10 +
    '  }'#10 +
    '  vec3 color = captureSkyAt(r, clamp(material.z * 40.0, 0.0, 6.0));'#10 +
    '  if (went >= 0.0) {'#10 +
    '    highp vec2 uv = captureUV(point + r * went);'#10 +
    '    if (uv.x >= 0.0 && uv.x <= 1.0 && uv.y >= 0.0 && uv.y <= 1.0) {'#10 +
    '      float lod = clamp(log2(max(went * material.z / captureTexel, 1.0)), 0.0, captureMaxLod);'#10 +
    '      color = textureLod(captureMap, uv, lod).rgb;'#10 +
    '    }'#10 +
    '  }'#10 +
    '  vec3 ballShade;'#10 +
    '  float ballCover;'#10 +
    '  highp float ball = captureBallHit(point, r, material.z, ballShade, ballCover);'#10 +
    '  if (ball > 0.0 && (went < 0.0 || ball < went))'#10 +
    '    color = mix(color, ballShade, ballCover);'#10 +
    '  float facing = 1.0 - clamp(dot(normal, toCamera), 0.0, 1.0);'#10 +
    '  float facing2 = facing * facing;'#10 +
    '  float fresnel = material.y + (1.0 - material.y) * facing2 * facing2 * facing;'#10 +
    '  return vec4(color, material.x * fresnel);'#10 +
    '}'#10;

{ TCustomFloorCapture is a flat floor and what stands on it seen from
  straight above, which shiny things on or above the floor reflect, such as
  walls and balls. Each frame the floor and the things on it, but not the
  shiny things, are drawn into a small square map, with an orthographic view
  covering HalfSize to each side of FloorPoint. The map holds the color of
  each point in rgb and its height above the floor over Range in alpha, and
  is made into levels of blur, each half the size of the last.

  The capture also holds what every shiny thing reflects in common: the
  balls, reflected as spheres rather than through the map, and the sky,
  reflected by rays going up when no TEnvironmentMap is bound. It binds the
  map and all of these for the programs given to AddProgram, which include
  SurfaceReflectionLighting. Each kind of shiny thing gives its own material
  before it is drawn with a TSurfaceReflection.

  Each frame, between StartRecording and StopRecording, draw the floor and
  everything on it which should be reflected, but not the shiny things
  themselves, with CaptureProgram, calling SetModel before each draw. A draw
  given Textured True is colored by the texture given to SetSurface instead
  of its vertices, such as a floor covered by an image.

    Capture.SetBalls(Balls);
    if Capture.StartRecording then
    begin
      for each thing but the shiny things and the balls:
        Mesh.SetProgram(Capture.CaptureProgram.Handle);
        Capture.SetModel(Model, IsFloor);
        Mesh.Draw;
      Capture.StopRecording;
    end;
    Capture.Bind;
    draw the scene, applying a TSurfaceReflection before each shiny thing
    Capture.Unbind;

  The map sees things from above, so the sides of things are not in it. A
  surface reflecting the side of a thing shows the colors of its top
  stretched down. }

type
  TCustomFloorCapture = class
  private
    type
      TCaptureProgram = record
        Prog: TShaderProgram;
        MapLocation: Integer;
        OnLocation: Integer;
        MatrixLocation: Integer;
        PlaneLocation: Integer;
        RangeLocation: Integer;
        TexelLocation: Integer;
        MaxLodLocation: Integer;
        SkyLocation: Integer;
        ZenithLocation: Integer;
        LightLocation: Integer;
        SpotLocation: Integer;
        BallsLocation: Integer;
        BallCountLocation: Integer;
        BallColorLocation: Integer;
      end;
    var
      FCaptureProgram: TShaderProgram;
      FMvpLocation: Integer;
      FModelLocation: Integer;
      FPlaneLocation: Integer;
      FLightLocation: Integer;
      FRangeLocation: Integer;
      FTexturedLocation: Integer;
      FTextureMatrixLocation: Integer;
      FDownProgram: TShaderProgram;
      FTexelLocation: Integer;
      FQuad: TFlatVertexBuffer;
      FTexture: Integer;
      FDepthTexture: Integer;
      FFrames: TArray<Integer>;
      FLevels: Integer;
      FBuiltSize: Integer;
      FMatrix: TMatrix4x4;
      FPlane: TVec4;
      FPrograms: TArray<TCaptureProgram>;
      FSurface: Integer;
      FSurfaceMatrix: TMatrix4x4;
      FEnabled: Boolean;
      FMapSize: Integer;
      FHalfSize: Float;
      FRange: Float;
      FSky: TVec3;
      FZenith: TVec3;
      FSpotBrightness: Float;
      FSpotPower: Float;
      FBallColor: TVec3;
      FBalls: array[0..MostCaptureBalls - 1] of TVec4;
      FBallCount: Integer;
      FFloorPoint: TVec3;
      FFloorNormal: TVec3;
      FLightDirection: TVec3;
      FSlot: Integer;
      FMade: Boolean;
      FRecording: Boolean;
      FBound: Boolean;
      FPriorFrame: Integer;
      FPriorDepthTest: Boolean;
      FPriorClear: array[0..3] of Single;
    procedure SetMapSize(Value: Integer);
    procedure SetHalfSize(Value: Float);
    procedure SetRange(Value: Float);
    procedure Resize(Size: Integer);
    procedure FreeFrames;
    procedure UpdatePrograms(Active: Boolean);
  protected
    { Whether the map is drawn and read. When False nothing is recorded and
      surfaceReflectionAt returns no reflection. }
    property Enabled: Boolean read FEnabled write FEnabled;
    { The width and height of the map in texels, from LeastCaptureSize to
      MostCaptureSize }
    property MapSize: Integer read FMapSize write SetMapSize;
    { How far the map reaches from FloorPoint to each side, in the units of
      the world, which should cover the floor with a little to spare }
    property HalfSize: Float read FHalfSize write SetHalfSize;
    { The greatest height above the floor, in the units of the world, which
      the map records. Anything higher is left out of it. }
    property Range: Float read FRange write SetRange;
    { The color of the sky reflected at the horizon, by rays going out level
      with the floor, when no TEnvironmentMap is bound }
    property Sky: TVec3 read FSky write FSky;
    { The color of the sky reflected straight up }
    property Zenith: TVec3 read FZenith write FZenith;
    { How bright the spot in the sky where a ray points at the light is }
    property SpotBrightness: Float read FSpotBrightness write FSpotBrightness;
    { The power of the spot in the sky, higher for a smaller spot }
    property SpotPower: Float read FSpotPower write FSpotPower;
    { The color of the balls reflected as spheres }
    property BallColor: TVec3 read FBallColor write FBallColor;
    { The middle of the floor, which the map is centered on }
    property FloorPoint: TVec3 read FFloorPoint write FFloorPoint;
    { The direction up from the floor }
    property FloorNormal: TVec3 read FFloorNormal write FFloorNormal;
    { The direction toward the light, which lights what is drawn into the
      map and the balls reflected }
    property LightDirection: TVec3 read FLightDirection write FLightDirection;
    { The texture slot the map is bound to while drawing }
    property Slot: Integer read FSlot write FSlot;
  public
    { Create the programs of the capture. ColorLocation and NormalLocation
      are the attribute locations of the colors and normals of the meshes
      drawn with CaptureProgram, 1 and 2 for TLitColorVertexBuffer, while
      their positions are at location 0. It must be created and freed while
      the render context is current. }
    constructor Create(ColorLocation: Integer = 1; NormalLocation: Integer = 2);
    destructor Destroy; override;
    { Give a program which includes SurfaceReflectionLighting the slot of the
      map and its uniforms. Its reflection is on only between Bind and
      Unbind. }
    procedure AddProgram(Prog: TShaderProgram);
    { The texture which colors the draws given Textured True, such as an image
      covering the floor, and the matrix which takes a point in the world to
      its place in the texture in x and y }
    procedure SetSurface(Texture: Integer; const TextureMatrix: TMatrix4x4);
    { The balls reflected as spheres, each its center in x, y, and z and its
      radius in w, up to MostCaptureBalls. Give them each frame before Bind,
      and leave them out of the map. }
    procedure SetBalls(const Balls: array of TVec4);
    { Start drawing the floor and the things on it from above into the map.
      Returns False when Enabled is False and nothing needs to be drawn. }
    function StartRecording: Boolean;
    { Set the model matrix of the next thing drawn with CaptureProgram, and
      whether it is colored by the surface texture }
    procedure SetModel(const Model: TMatrix4x4; Textured: Boolean = False);
    { Stop drawing, after StartRecording returned True, and make the levels
      of blur. The frame buffer, viewport, depth testing, and clear color in
      use before StartRecording are restored. }
    procedure StopRecording;
    { Bind the map to Slot and give the programs the map, the balls, and the
      sky, turning their reflection on for drawing the scene }
    procedure Bind;
    { Unbind the map after drawing the scene and turn the reflection of the
      programs off }
    procedure Unbind;
    { The program to draw things into the map with between StartRecording and
      StopRecording }
    property CaptureProgram: TShaderProgram read FCaptureProgram;
    { The orthographic view from above of the last StartRecording, which takes
      a point in the world to the map }
    property Matrix: TMatrix4x4 read FMatrix;
    { The texture holding the colors from above in rgb and their heights over
      Range in a, with its levels of blur }
    property Map: Integer read FTexture;
    { The number of levels of blur of the map }
    property Levels: Integer read FLevels;
    { The number of balls given to SetBalls }
    property BallCount: Integer read FBallCount;
  end;

{ TFloorCapture is a floor and what stands on it seen from above, which
  shiny things reflect, with its options published }

  TFloorCapture = class(TCustomFloorCapture)
  public
    property Enabled;
    property MapSize;
    property HalfSize;
    property Range;
    property Sky;
    property Zenith;
    property SpotBrightness;
    property SpotPower;
    property BallColor;
    property FloorPoint;
    property FloorNormal;
    property LightDirection;
    property Slot;
  end;

{ TCustomSurfaceReflection is how a kind of shiny thing reflects what a
  TFloorCapture holds: how much it reflects at a grazing angle, Strength,
  how much of that it reflects seen straight on, FaceOn, and how much wider
  its blur grows for each unit a reflected ray goes, Spread. Several kinds
  can share one capture and one program, each giving its material with
  Apply before its things are drawn. Give it each program which includes
  SurfaceReflectionLighting with AddProgram. }

  TCustomSurfaceReflection = class
  private
    type
      TSurfaceProgram = record
        Prog: TShaderProgram;
        MaterialLocation: Integer;
        SelfLocation: Integer;
      end;
    var
      FPrograms: TArray<TSurfaceProgram>;
      FStrength: Float;
      FFaceOn: Float;
      FSpread: Float;
    procedure SetStrength(Value: Float);
    procedure SetFaceOn(Value: Float);
    procedure SetSpread(Value: Float);
  protected
    { Give the program in use the material and the index of the ball being
      drawn, or -1 }
    procedure ApplyIndex(BallIndex: Integer);
    { How much the surface reflects at a grazing angle, from
      LeastReflectionStrength to MostReflectionStrength }
    property Strength: Float read FStrength write SetStrength;
    { How much of Strength the surface reflects seen straight on, from 0 to
      1. Metal reflects much even seen straight on. }
    property FaceOn: Float read FFaceOn write SetFaceOn;
    { How much wider the blur of a reflection grows for each unit the
      reflected ray goes, 0 for a sharp mirror. LeastReflectionSpread and
      MostReflectionSpread suit a slider. }
    property Spread: Float read FSpread write SetSpread;
  public
    { Create a material with middling values. It must be used while the
      render context is current. }
    constructor Create; virtual;
    { Note a program which includes SurfaceReflectionLighting, so Apply can
      give it the material }
    procedure AddProgram(Prog: TShaderProgram);
    { Give the program in use the material, after it is pushed and before a
      surface of this kind is drawn with it }
    procedure Apply;
  end;

{ TSurfaceReflection is how a kind of shiny thing reflects, with its options
  published }

  TSurfaceReflection = class(TCustomSurfaceReflection)
  public
    property Strength;
    property FaceOn;
    property Spread;
  end;

{ TCustomWallReflection is how metal walls and rails standing on a floor
  reflect it: strongly, much even seen straight on, and blurred as brushed
  metal is }

  TCustomWallReflection = class(TCustomSurfaceReflection)
  public
    { Create a material of brushed metal }
    constructor Create; override;
  end;

{ TWallReflection is how metal walls reflect, with its options published }

  TWallReflection = class(TCustomWallReflection)
  public
    property Strength;
    property FaceOn;
    property Spread;
  end;

{ TCustomBallReflection is how polished steel balls reflect: strongly,
  nearly all of it even seen straight on, and barely blurred. A ball is
  drawn after ApplyBall with its own index in the balls given to the
  capture, so it does not see itself. }

  TCustomBallReflection = class(TCustomSurfaceReflection)
  public
    { Create a material of polished steel }
    constructor Create; override;
    { Give the program in use the material and the index of the ball about
      to be drawn in the balls given to the capture }
    procedure ApplyBall(BallIndex: Integer);
  end;

{ TBallReflection is how steel balls reflect, with its options published }

  TBallReflection = class(TCustomBallReflection)
  public
    property Strength;
    property FaceOn;
    property Spread;
  end;

implementation

uses
  SysUtils,
  Codebot.OpenGL;

{ The reflection is made in two steps.

  The mirror program draws things mirrored in the floor from the camera into
  the first level of the map. A mirror turns triangles which are counter
  clockwise on the screen clockwise, so the winding is turned around while
  drawing. The light is mirrored too, so a mirrored thing lit by the
  mirrored light and seen from the real camera is the reflection of the real
  thing lit by the real light, highlights included. It is lit simply, with
  no shadows or occlusion, as a reflection is seen blended and blurred. Its
  height above the floor is written to alpha over Range, and anything
  mirrored to the side of the floor the camera is on, the part of a thing
  which sinks into the floor, is left out.

  The down program then makes each further level from the one before it,
  half its width and height, with five lookups between texels which together
  cover four by four texels, weighted to the middle, the downsample of the
  dual filter of Marius Bjørge. The levels are a smooth chain of blurs, which
  the floor reads between with trilinear filtering. While a level is drawn
  the texture is limited to the level before it, as a level may not be read
  and drawn at once. }

const
  MirrorFragmentShader =
    'precision mediump float;'#10 +
    'uniform highp vec4 plane;'#10 +
    'uniform vec3 light;'#10 +
    'uniform vec3 camera;'#10 +
    'uniform float range;'#10 +
    'in highp vec3 worldPos;'#10 +
    'in vec3 worldNormal;'#10 +
    'in vec3 bodyColor;'#10 +
    'out vec4 fragColor;'#10 +
    'void main() {'#10 +
    '  highp float height = plane.w - dot(plane.xyz, worldPos);'#10 +
    '  if (height < 0.0) discard;'#10 +
    '  vec3 n = normalize(worldNormal);'#10 +
    '  vec3 v = normalize(camera - worldPos);'#10 +
    '  vec3 h = normalize(light + v);'#10 +
    '  float diffuse = max(dot(n, light), 0.0);'#10 +
    '  float specular = diffuse > 0.0 ? pow(max(dot(n, h), 0.0), 48.0) : 0.0;'#10 +
    '  vec3 shade = bodyColor * (0.3 + 0.7 * diffuse) + vec3(0.5 * specular);'#10 +
    '  fragColor = vec4(shade, clamp(height / range, 0.0, 1.0));'#10 +
    '}'#10;

  QuadVertexShader =
    'layout(location = 0) in vec2 position;'#10 +
    'out vec2 uv;'#10 +
    'void main() {'#10 +
    '  uv = position * 0.5 + 0.5;'#10 +
    '  gl_Position = vec4(position, 0.0, 1.0);'#10 +
    '}'#10;

  DownFragmentShader =
    'precision mediump float;'#10 +
    'uniform sampler2D source;'#10 +
    'uniform highp vec2 texel;'#10 +
    'in highp vec2 uv;'#10 +
    'out vec4 fragColor;'#10 +
    'void main() {'#10 +
    '  vec4 sum = texture(source, uv) * 4.0;'#10 +
    '  sum += texture(source, uv - texel);'#10 +
    '  sum += texture(source, uv + texel);'#10 +
    '  sum += texture(source, uv + vec2(texel.x, -texel.y));'#10 +
    '  sum += texture(source, uv - vec2(texel.x, -texel.y));'#10 +
    '  fragColor = sum / 8.0;'#10 +
    '}'#10;

{ The vertex shader of the mirror program, with the colors and normals at
  attribute locations }

function MirrorVertexShader(ColorLocation, NormalLocation: Integer): string;
begin
  Result :=
    'layout(location = 0) in vec3 position;'#10 +
    'layout(location = ' + IntToStr(ColorLocation) + ') in vec3 color;'#10 +
    'layout(location = ' + IntToStr(NormalLocation) + ') in vec3 normal;'#10 +
    'uniform mat4 mvp;'#10 +
    'uniform mat4 model;'#10 +
    'out vec3 worldPos;'#10 +
    'out vec3 worldNormal;'#10 +
    'out vec3 bodyColor;'#10 +
    'void main() {'#10 +
    '  bodyColor = color;'#10 +
    '  worldPos = (model * vec4(position, 1.0)).xyz;'#10 +
    '  worldNormal = mat3(model) * normal;'#10 +
    '  gl_Position = mvp * vec4(position, 1.0);'#10 +
    '}'#10;
end;

{ A new shader program from two sources, raising an error with its name if
  it does not compile }

function NewProgram(const Name, VertexSource, FragmentSource: string): TShaderProgram;
begin
  Result := TShaderProgram.CreateFromSource(VertexSource, FragmentSource);
  if not Result.Valid then
    raise EContextError.Create('Reflection ' + Name + ' shader: ' + Result.ErrorString);
end;

{ The matrix which mirrors points in the plane through Point facing along
  the unit vector Normal: a point P goes to P - 2 (N.P - D) N, with D = N.P
  of the plane. It is its own inverse and its own inverse transpose, so it
  mirrors normals as well. }

function MirrorMatrix(const Point, Normal: TVec3): TMatrix4x4;
var
  N: array[0..2] of Float;
  D: Float;
  C, R: Integer;
begin
  N[0] := Normal.X;
  N[1] := Normal.Y;
  N[2] := Normal.Z;
  D := Normal.Dot(Point);
  Result.Identity;
  for C := 0 to 2 do
  begin
    for R := 0 to 2 do
      Result.M[C, R] := Result.M[C, R] - 2 * N[R] * N[C];
    Result.M[3, C] := 2 * D * N[C];
  end;
end;

{ TCustomFloorReflection }

constructor TCustomFloorReflection.Create(ColorLocation: Integer = 1; NormalLocation: Integer = 2);
var
  Location: Integer;
begin
  inherited Create;
  FMirrorProgram := NewProgram('mirror', MirrorVertexShader(ColorLocation, NormalLocation),
    MirrorFragmentShader);
  Ctx.GetUniform(FMirrorProgram.Handle, 'mvp', FMvpLocation);
  Ctx.GetUniform(FMirrorProgram.Handle, 'model', FModelLocation);
  Ctx.GetUniform(FMirrorProgram.Handle, 'plane', FPlaneLocation);
  Ctx.GetUniform(FMirrorProgram.Handle, 'light', FLightLocation);
  Ctx.GetUniform(FMirrorProgram.Handle, 'camera', FCameraLocation);
  Ctx.GetUniform(FMirrorProgram.Handle, 'range', FRangeLocation);
  { The down program reads the level before from slot 0 }
  FDownProgram := NewProgram('down', QuadVertexShader, DownFragmentShader);
  FDownProgram.Push;
  Ctx.GetUniform(FDownProgram.Handle, 'source', Location);
  Ctx.SetUniform(Location, 0);
  Ctx.GetUniform(FDownProgram.Handle, 'texel', FTexelLocation);
  FDownProgram.Pop;
  { Two triangles cover a level of the map for the down program }
  FQuad := TFlatVertexBuffer.Create;
  FQuad.BeginBuffer(vertTriangles, 6);
  FQuad.Add(-1, -1).Add(1, -1).Add(1, 1);
  FQuad.Add(-1, -1).Add(1, 1).Add(-1, 1);
  FQuad.EndBuffer;
  { The map and its depth are made when they are first drawn and their size
    is known }
  FTexture := 0;
  FDepthTexture := 0;
  FMirror.Identity;
  FEnabled := True;
  FScale := 0.5;
  FStrength := 0.6;
  FFaceOn := 0.1;
  FSpread := 0.15;
  FRange := 4;
  FFade := 0;
  FSky := Vec3(0, 0, 0);
  FFloorPoint := Vec3(0, 0, 0);
  FFloorNormal := Vec3(0, 1, 0);
  FLightDirection := Vec3(0, 1, 0);
  FSlot := 5;
end;

destructor TCustomFloorReflection.Destroy;
begin
  FreeFrames;
  if FTexture <> 0 then
    glDeleteTextures(1, @FTexture);
  if FDepthTexture <> 0 then
    glDeleteTextures(1, @FDepthTexture);
  FQuad.Free;
  FDownProgram.Free;
  FMirrorProgram.Free;
  inherited Destroy;
end;

procedure TCustomFloorReflection.SetScale(Value: Float);
begin
  FScale := EnsureRange(Value, LeastReflectionScale, MostReflectionScale);
end;

procedure TCustomFloorReflection.SetStrength(Value: Float);
begin
  FStrength := EnsureRange(Value, LeastReflectionStrength, MostReflectionStrength);
end;

procedure TCustomFloorReflection.SetFaceOn(Value: Float);
begin
  FFaceOn := EnsureRange(Value, 0, 1);
end;

procedure TCustomFloorReflection.SetSpread(Value: Float);
begin
  FSpread := Max(Value, 0);
end;

procedure TCustomFloorReflection.SetRange(Value: Float);
begin
  if Value > 0 then
    FRange := Value;
end;

procedure TCustomFloorReflection.SetFade(Value: Float);
begin
  FFade := Max(Value, 0);
end;

procedure TCustomFloorReflection.FreeFrames;
begin
  if Length(FFrames) > 0 then
    glDeleteFramebuffers(Length(FFrames), @FFrames[0]);
  FFrames := nil;
end;

{ Size the map to a width and height in pixels, with a level of blur for
  each halving of its smaller side up to MostReflectionLevels, and attach
  each level to its own frame buffer, the first with the depth }

procedure TCustomFloorReflection.Resize(Width, Height: Integer);
var
  Prior, Side, I: Integer;
begin
  Width := Max(Width, 1);
  Height := Max(Height, 1);
  if (Width = FMapWidth) and (Height = FMapHeight) and (FTexture <> 0) then
    Exit;
  FMapWidth := Width;
  FMapHeight := Height;
  FLevels := 1;
  Side := Min(Width, Height);
  while (Side > 1) and (FLevels < MostReflectionLevels) do
  begin
    Side := Side div 2;
    Inc(FLevels);
  end;
  FreeFrames;
  if FTexture <> 0 then
    glDeleteTextures(1, @FTexture);
  if FDepthTexture <> 0 then
    glDeleteTextures(1, @FDepthTexture);
  { The map is filtered between its levels and clamped at its edges }
  FTexture := 0;
  glGenTextures(1, @FTexture);
  Ctx.PushTexture(FTexture);
  for I := 0 to FLevels - 1 do
    glTexImage2D(GL_TEXTURE_2D, I, GL_RGBA8, Max(Width shr I, 1), Max(Height shr I, 1), 0,
      GL_RGBA, GL_UNSIGNED_BYTE, nil);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_BASE_LEVEL, 0);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAX_LEVEL, FLevels - 1);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_LINEAR_MIPMAP_LINEAR);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_LINEAR);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_EDGE);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_EDGE);
  Ctx.PopTexture;
  { The depth of the mirrored things, only needed while they are drawn }
  FDepthTexture := 0;
  glGenTextures(1, @FDepthTexture);
  Ctx.PushTexture(FDepthTexture);
  glTexImage2D(GL_TEXTURE_2D, 0, GL_DEPTH_COMPONENT24, Width, Height, 0,
    GL_DEPTH_COMPONENT, GL_UNSIGNED_INT, nil);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_NEAREST);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_NEAREST);
  Ctx.PopTexture;
  SetLength(FFrames, FLevels);
  glGenFramebuffers(FLevels, @FFrames[0]);
  Prior := 0;
  glGetIntegerv(GL_FRAMEBUFFER_BINDING, @Prior);
  for I := 0 to FLevels - 1 do
  begin
    glBindFramebuffer(GL_FRAMEBUFFER, FFrames[I]);
    glFramebufferTexture2D(GL_FRAMEBUFFER, GL_COLOR_ATTACHMENT0, GL_TEXTURE_2D, FTexture, I);
    if I = 0 then
      glFramebufferTexture2D(GL_FRAMEBUFFER, GL_DEPTH_ATTACHMENT, GL_TEXTURE_2D, FDepthTexture, 0);
    if glCheckFramebufferStatus(GL_FRAMEBUFFER) <> GL_FRAMEBUFFER_COMPLETE then
    begin
      glBindFramebuffer(GL_FRAMEBUFFER, Prior);
      raise EContextError.Create('The reflection buffer could not be created');
    end;
  end;
  glBindFramebuffer(GL_FRAMEBUFFER, Prior);
end;

{ Give the programs their uniforms, with their reflection on or off. The
  spread is turned from units of the world to pixels of the map at a
  distance of one unit from the camera, so dividing it by the distance of a
  pixel gives pixels. Integers are assigned to Float variables before they
  are given to SetUniform, as a cast of an integer to Float keeps its bits
  rather than its value. }

procedure TCustomFloorReflection.UpdatePrograms(Active: Boolean);
var
  ScreenX, ScreenY, Spread, MaxLod: Float;
  I: Integer;
begin
  ScreenX := Max(FScreenWidth, 1);
  ScreenY := Max(FScreenHeight, 1);
  Spread := FSpread * FProjScale;
  MaxLod := Max(FLevels - 1, 0);
  for I := 0 to Length(FPrograms) - 1 do
  begin
    FPrograms[I].Prog.Push;
    Ctx.SetUniform(FPrograms[I].MapLocation, FSlot);
    Ctx.SetUniform(FPrograms[I].OnLocation, Active);
    Ctx.SetUniform(FPrograms[I].ScreenLocation, ScreenX, ScreenY);
    Ctx.SetUniform(FPrograms[I].StrengthLocation, FStrength);
    Ctx.SetUniform(FPrograms[I].FaceOnLocation, FFaceOn);
    Ctx.SetUniform(FPrograms[I].SpreadLocation, Spread);
    Ctx.SetUniform(FPrograms[I].RangeLocation, FRange);
    Ctx.SetUniform(FPrograms[I].FadeLocation, FFade);
    Ctx.SetUniform(FPrograms[I].MaxLodLocation, MaxLod);
    FPrograms[I].Prog.Pop;
  end;
end;

procedure TCustomFloorReflection.AddProgram(Prog: TShaderProgram);
var
  Item: TReflectionProgram;
begin
  Item.Prog := Prog;
  Ctx.GetUniform(Prog.Handle, 'reflectionMap', Item.MapLocation);
  Ctx.GetUniform(Prog.Handle, 'reflectionOn', Item.OnLocation);
  Ctx.GetUniform(Prog.Handle, 'reflectionScreen', Item.ScreenLocation);
  Ctx.GetUniform(Prog.Handle, 'reflectionStrength', Item.StrengthLocation);
  Ctx.GetUniform(Prog.Handle, 'reflectionFaceOn', Item.FaceOnLocation);
  Ctx.GetUniform(Prog.Handle, 'reflectionSpread', Item.SpreadLocation);
  Ctx.GetUniform(Prog.Handle, 'reflectionRange', Item.RangeLocation);
  Ctx.GetUniform(Prog.Handle, 'reflectionFade', Item.FadeLocation);
  Ctx.GetUniform(Prog.Handle, 'reflectionMaxLod', Item.MaxLodLocation);
  SetLength(FPrograms, Length(FPrograms) + 1);
  FPrograms[Length(FPrograms) - 1] := Item;
  UpdatePrograms(False);
end;

{ The floor is the plane through FloorPoint facing along FloorNormal. The
  map is cleared to the sky at the greatest height, so where nothing is
  reflected the sky shows, blurred the most. A unit at a distance of one
  unit from the camera covers projScale pixels of the map, half the height
  of the map times the length of the second row of the matrix, as the
  ambient occlusion finds it. }

function TCustomFloorReflection.StartRecording(const ViewProjection: TMatrix4x4;
  const Eye: TVec3; Width, Height: Integer): Boolean;
var
  Normal, Light: TVec3;
  M: TMatrix4x4;
begin
  FRecording := FEnabled;
  Result := FRecording;
  if not Result then
    Exit;
  FViewProjection := ViewProjection;
  FScreenWidth := Max(Width, 1);
  FScreenHeight := Max(Height, 1);
  Resize(Round(FScreenWidth * FScale), Round(FScreenHeight * FScale));
  M := ViewProjection;
  FProjScale := FMapHeight / 2 * Sqrt(Sqr(M.M[0, 1]) + Sqr(M.M[1, 1]) + Sqr(M.M[2, 1]));
  Normal := FFloorNormal;
  Normal.Normalize;
  FMirror := MirrorMatrix(FFloorPoint, Normal);
  Light := FLightDirection;
  Light.Normalize;
  Light := Light - Normal * (2 * Normal.Dot(Light));
  FPriorFrame := 0;
  glGetIntegerv(GL_FRAMEBUFFER_BINDING, @FPriorFrame);
  FPriorFrontFace := GL_CCW;
  glGetIntegerv(GL_FRONT_FACE, @FPriorFrontFace);
  FPriorDepthTest := glIsEnabled(GL_DEPTH_TEST) <> 0;
  glGetFloatv(GL_COLOR_CLEAR_VALUE, @FPriorClear[0]);
  glBindFramebuffer(GL_FRAMEBUFFER, FFrames[0]);
  Ctx.PushViewport(0, 0, FMapWidth, FMapHeight);
  glEnable(GL_DEPTH_TEST);
  glClearColor(FSky.X, FSky.Y, FSky.Z, 1);
  glClear(GL_COLOR_BUFFER_BIT or GL_DEPTH_BUFFER_BIT);
  { The surroundings as seen in the mirror, at the greatest height so they
    are blurred the most, before the winding is turned }
  if (FEnvironment <> nil) and FEnvironment.Ready then
  begin
    FEnvironment.DrawBackground(ViewProjection * FMirror, 1);
    glEnable(GL_DEPTH_TEST);
  end;
  glFrontFace(GL_CW);
  FMirrorProgram.Push;
  Ctx.SetUniform(FPlaneLocation, Normal.X, Normal.Y, Normal.Z, Normal.Dot(FFloorPoint));
  Ctx.SetUniform(FLightLocation, Light);
  Ctx.SetUniform(FCameraLocation, Eye);
  Ctx.SetUniform(FRangeLocation, FRange);
end;

procedure TCustomFloorReflection.SetModel(const Model: TMatrix4x4);
var
  Mirrored: TMatrix4x4;
begin
  Mirrored := FMirror * Model;
  Ctx.SetUniform(FMvpLocation, FViewProjection * Mirrored);
  Ctx.SetUniform(FModelLocation, Mirrored);
end;

{ Each level is drawn from the one before it, with the texture limited to
  that level while it is read }

procedure TCustomFloorReflection.StopRecording;
var
  TexelX, TexelY: Float;
  I: Integer;
begin
  if not FRecording then
    Exit;
  FMirrorProgram.Pop;
  glFrontFace(FPriorFrontFace);
  glDisable(GL_DEPTH_TEST);
  FDownProgram.Push;
  FQuad.SetProgram(FDownProgram.Handle);
  Ctx.PushTexture(FTexture, 0);
  for I := 1 to FLevels - 1 do
  begin
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_BASE_LEVEL, I - 1);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAX_LEVEL, I - 1);
    glBindFramebuffer(GL_FRAMEBUFFER, FFrames[I]);
    glViewport(0, 0, Max(FMapWidth shr I, 1), Max(FMapHeight shr I, 1));
    TexelX := 1 / Max(FMapWidth shr (I - 1), 1);
    TexelY := 1 / Max(FMapHeight shr (I - 1), 1);
    Ctx.SetUniform(FTexelLocation, TexelX, TexelY);
    FQuad.Draw;
  end;
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_BASE_LEVEL, 0);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAX_LEVEL, FLevels - 1);
  Ctx.PopTexture;
  FDownProgram.Pop;
  Ctx.PopViewport;
  glBindFramebuffer(GL_FRAMEBUFFER, FPriorFrame);
  if FPriorDepthTest then
    glEnable(GL_DEPTH_TEST);
  glClearColor(FPriorClear[0], FPriorClear[1], FPriorClear[2], FPriorClear[3]);
  FRecording := False;
  FMade := True;
end;

procedure TCustomFloorReflection.Bind;
begin
  if FBound or not (FEnabled and FMade) then
    Exit;
  Ctx.PushTexture(FTexture, FSlot);
  UpdatePrograms(True);
  FBound := True;
end;

procedure TCustomFloorReflection.Unbind;
begin
  if not FBound then
    Exit;
  Ctx.PopTexture;
  UpdatePrograms(False);
  FBound := False;
end;

{ The capture program draws the floor and the things on it from above. It
  is lit simply by the light, with no shadows, occlusion, or highlights, as
  highlights depend on where the camera is and the map is seen from every
  wall. Its height above the floor is written to alpha over Range. A draw
  marked textured takes its color from the surface texture, at the place the
  texture matrix gives for its point in the world. }

const
  CaptureFragmentShader =
    'precision mediump float;'#10 +
    'uniform highp vec4 plane;'#10 +
    'uniform vec3 light;'#10 +
    'uniform float range;'#10 +
    'uniform sampler2D surfaceMap;'#10 +
    'uniform bool textured;'#10 +
    'uniform highp mat4 textureMatrix;'#10 +
    'in highp vec3 worldPos;'#10 +
    'in vec3 worldNormal;'#10 +
    'in vec3 bodyColor;'#10 +
    'out vec4 fragColor;'#10 +
    'void main() {'#10 +
    '  highp float height = dot(plane.xyz, worldPos) - plane.w;'#10 +
    '  vec3 base = bodyColor;'#10 +
    '  if (textured) base = texture(surfaceMap, (textureMatrix * vec4(worldPos, 1.0)).xy).rgb;'#10 +
    '  float diffuse = max(dot(normalize(worldNormal), light), 0.0);'#10 +
    '  fragColor = vec4(base * (0.3 + 0.7 * diffuse), clamp(height / range, 0.0, 1.0));'#10 +
    '}'#10;

{ TCustomFloorCapture }

constructor TCustomFloorCapture.Create(ColorLocation: Integer = 1; NormalLocation: Integer = 2);
var
  Location: Integer;
begin
  inherited Create;
  FCaptureProgram := NewProgram('capture', MirrorVertexShader(ColorLocation, NormalLocation),
    CaptureFragmentShader);
  Ctx.GetUniform(FCaptureProgram.Handle, 'mvp', FMvpLocation);
  Ctx.GetUniform(FCaptureProgram.Handle, 'model', FModelLocation);
  Ctx.GetUniform(FCaptureProgram.Handle, 'plane', FPlaneLocation);
  Ctx.GetUniform(FCaptureProgram.Handle, 'light', FLightLocation);
  Ctx.GetUniform(FCaptureProgram.Handle, 'range', FRangeLocation);
  Ctx.GetUniform(FCaptureProgram.Handle, 'textured', FTexturedLocation);
  Ctx.GetUniform(FCaptureProgram.Handle, 'textureMatrix', FTextureMatrixLocation);
  { The surface texture is read from slot 0 while recording }
  FCaptureProgram.Push;
  Ctx.GetUniform(FCaptureProgram.Handle, 'surfaceMap', Location);
  Ctx.SetUniform(Location, 0);
  FCaptureProgram.Pop;
  { The down program reads the level before from slot 0 }
  FDownProgram := NewProgram('down', QuadVertexShader, DownFragmentShader);
  FDownProgram.Push;
  Ctx.GetUniform(FDownProgram.Handle, 'source', Location);
  Ctx.SetUniform(Location, 0);
  Ctx.GetUniform(FDownProgram.Handle, 'texel', FTexelLocation);
  FDownProgram.Pop;
  FQuad := TFlatVertexBuffer.Create;
  FQuad.BeginBuffer(vertTriangles, 6);
  FQuad.Add(-1, -1).Add(1, -1).Add(1, 1);
  FQuad.Add(-1, -1).Add(1, 1).Add(-1, 1);
  FQuad.EndBuffer;
  FTexture := 0;
  FDepthTexture := 0;
  FSurface := 0;
  FSurfaceMatrix.Identity;
  FMatrix.Identity;
  FEnabled := True;
  FMapSize := 512;
  FHalfSize := 1;
  FRange := 4;
  FSky := Vec3(0, 0, 0);
  FZenith := Vec3(0, 0, 0);
  FSpotBrightness := 2;
  FSpotPower := 200;
  FBallColor := Vec3(0.7, 0.71, 0.74);
  FBallCount := 0;
  FFloorPoint := Vec3(0, 0, 0);
  FFloorNormal := Vec3(0, 1, 0);
  FLightDirection := Vec3(0, 1, 0);
  FSlot := 7;
end;

destructor TCustomFloorCapture.Destroy;
begin
  FreeFrames;
  if FTexture <> 0 then
    glDeleteTextures(1, @FTexture);
  if FDepthTexture <> 0 then
    glDeleteTextures(1, @FDepthTexture);
  FQuad.Free;
  FDownProgram.Free;
  FCaptureProgram.Free;
  inherited Destroy;
end;

procedure TCustomFloorCapture.SetMapSize(Value: Integer);
begin
  FMapSize := EnsureRange(Value, LeastCaptureSize, MostCaptureSize);
end;

procedure TCustomFloorCapture.SetHalfSize(Value: Float);
begin
  if Value > 0 then
    FHalfSize := Value;
end;

procedure TCustomFloorCapture.SetRange(Value: Float);
begin
  if Value > 0 then
    FRange := Value;
end;

procedure TCustomFloorCapture.FreeFrames;
begin
  if Length(FFrames) > 0 then
    glDeleteFramebuffers(Length(FFrames), @FFrames[0]);
  FFrames := nil;
end;

{ Size the map to a square of texels, with a level of blur for each halving
  of its side up to MostReflectionLevels, and attach each level to its own
  frame buffer, the first with the depth }

procedure TCustomFloorCapture.Resize(Size: Integer);
var
  Prior, Side, I: Integer;
begin
  Size := Max(Size, 1);
  if (Size = FBuiltSize) and (FTexture <> 0) then
    Exit;
  FBuiltSize := Size;
  FLevels := 1;
  Side := Size;
  while (Side > 1) and (FLevels < MostReflectionLevels) do
  begin
    Side := Side div 2;
    Inc(FLevels);
  end;
  FreeFrames;
  if FTexture <> 0 then
    glDeleteTextures(1, @FTexture);
  if FDepthTexture <> 0 then
    glDeleteTextures(1, @FDepthTexture);
  FTexture := 0;
  glGenTextures(1, @FTexture);
  Ctx.PushTexture(FTexture);
  for I := 0 to FLevels - 1 do
    glTexImage2D(GL_TEXTURE_2D, I, GL_RGBA8, Max(Size shr I, 1), Max(Size shr I, 1), 0,
      GL_RGBA, GL_UNSIGNED_BYTE, nil);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_BASE_LEVEL, 0);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAX_LEVEL, FLevels - 1);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_LINEAR_MIPMAP_LINEAR);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_LINEAR);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_EDGE);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_EDGE);
  Ctx.PopTexture;
  FDepthTexture := 0;
  glGenTextures(1, @FDepthTexture);
  Ctx.PushTexture(FDepthTexture);
  glTexImage2D(GL_TEXTURE_2D, 0, GL_DEPTH_COMPONENT24, Size, Size, 0,
    GL_DEPTH_COMPONENT, GL_UNSIGNED_INT, nil);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_NEAREST);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_NEAREST);
  Ctx.PopTexture;
  SetLength(FFrames, FLevels);
  glGenFramebuffers(FLevels, @FFrames[0]);
  Prior := 0;
  glGetIntegerv(GL_FRAMEBUFFER_BINDING, @Prior);
  for I := 0 to FLevels - 1 do
  begin
    glBindFramebuffer(GL_FRAMEBUFFER, FFrames[I]);
    glFramebufferTexture2D(GL_FRAMEBUFFER, GL_COLOR_ATTACHMENT0, GL_TEXTURE_2D, FTexture, I);
    if I = 0 then
      glFramebufferTexture2D(GL_FRAMEBUFFER, GL_DEPTH_ATTACHMENT, GL_TEXTURE_2D, FDepthTexture, 0);
    if glCheckFramebufferStatus(GL_FRAMEBUFFER) <> GL_FRAMEBUFFER_COMPLETE then
    begin
      glBindFramebuffer(GL_FRAMEBUFFER, Prior);
      raise EContextError.Create('The floor capture buffer could not be created');
    end;
  end;
  glBindFramebuffer(GL_FRAMEBUFFER, Prior);
end;

{ Give the programs their uniforms, with their reflection on or off. The
  size of a texel of the first level in the units of the world lets the
  blur be worked out from how far a ray went. Integers are assigned to
  Float variables before they are given to SetUniform, as a cast of an
  integer to Float keeps its bits rather than its value. }

procedure TCustomFloorCapture.UpdatePrograms(Active: Boolean);
var
  Texel, MaxLod, Size: Float;
  Light: TVec3;
  I: Integer;
begin
  Size := Max(FBuiltSize, 1);
  Texel := FHalfSize * 2 / Size;
  MaxLod := Max(FLevels - 1, 0);
  Light := FLightDirection;
  Light.Normalize;
  for I := 0 to Length(FPrograms) - 1 do
  begin
    FPrograms[I].Prog.Push;
    Ctx.SetUniform(FPrograms[I].MapLocation, FSlot);
    Ctx.SetUniform(FPrograms[I].OnLocation, Active);
    Ctx.SetUniform(FPrograms[I].MatrixLocation, FMatrix);
    Ctx.SetUniform(FPrograms[I].PlaneLocation, FPlane);
    Ctx.SetUniform(FPrograms[I].RangeLocation, FRange);
    Ctx.SetUniform(FPrograms[I].TexelLocation, Texel);
    Ctx.SetUniform(FPrograms[I].MaxLodLocation, MaxLod);
    Ctx.SetUniform(FPrograms[I].SkyLocation, FSky);
    Ctx.SetUniform(FPrograms[I].ZenithLocation, FZenith);
    Ctx.SetUniform(FPrograms[I].LightLocation, Light);
    Ctx.SetUniform(FPrograms[I].SpotLocation, FSpotBrightness, FSpotPower);
    Ctx.SetUniform(FPrograms[I].BallCountLocation, FBallCount);
    Ctx.SetUniform(FPrograms[I].BallColorLocation, FBallColor);
    if FPrograms[I].BallsLocation >= 0 then
      glUniform4fv(FPrograms[I].BallsLocation, MostCaptureBalls, PGLfloat(@FBalls[0]));
    FPrograms[I].Prog.Pop;
  end;
end;

procedure TCustomFloorCapture.AddProgram(Prog: TShaderProgram);
var
  Item: TCaptureProgram;
begin
  Item.Prog := Prog;
  Ctx.GetUniform(Prog.Handle, 'captureMap', Item.MapLocation);
  Ctx.GetUniform(Prog.Handle, 'captureOn', Item.OnLocation);
  Ctx.GetUniform(Prog.Handle, 'captureMatrix', Item.MatrixLocation);
  Ctx.GetUniform(Prog.Handle, 'capturePlane', Item.PlaneLocation);
  Ctx.GetUniform(Prog.Handle, 'captureRange', Item.RangeLocation);
  Ctx.GetUniform(Prog.Handle, 'captureTexel', Item.TexelLocation);
  Ctx.GetUniform(Prog.Handle, 'captureMaxLod', Item.MaxLodLocation);
  Ctx.GetUniform(Prog.Handle, 'captureSky', Item.SkyLocation);
  Ctx.GetUniform(Prog.Handle, 'captureZenith', Item.ZenithLocation);
  Ctx.GetUniform(Prog.Handle, 'captureLight', Item.LightLocation);
  Ctx.GetUniform(Prog.Handle, 'captureSpot', Item.SpotLocation);
  Item.BallsLocation := -1;
  Ctx.GetUniform(Prog.Handle, 'captureBalls', Item.BallsLocation);
  Ctx.GetUniform(Prog.Handle, 'captureBallCount', Item.BallCountLocation);
  Ctx.GetUniform(Prog.Handle, 'captureBallColor', Item.BallColorLocation);
  SetLength(FPrograms, Length(FPrograms) + 1);
  FPrograms[Length(FPrograms) - 1] := Item;
  UpdatePrograms(False);
end;

procedure TCustomFloorCapture.SetSurface(Texture: Integer; const TextureMatrix: TMatrix4x4);
begin
  FSurface := Texture;
  FSurfaceMatrix := TextureMatrix;
end;

{ The balls are kept until the programs are given their uniforms, the
  unused places as zeros }

procedure TCustomFloorCapture.SetBalls(const Balls: array of TVec4);
var
  I: Integer;
begin
  FBallCount := Min(Length(Balls), MostCaptureBalls);
  for I := 0 to MostCaptureBalls - 1 do
    if I < FBallCount then
      FBalls[I] := Balls[I]
    else
      FBalls[I] := Vec4(0, 0, 0, 0);
end;

{ The view looks down the floor normal from twice Range above FloorPoint,
  so everything up to that height is seen, and reaches a little below the
  floor so the floor itself is not cut off. Up on the map is any direction
  along the floor. The map is cleared to the sky at the height of the
  floor. }

function TCustomFloorCapture.StartRecording: Boolean;
var
  Normal, Light, Eye, Up: TVec3;
  View, Projection: TMatrix4x4;
begin
  FRecording := FEnabled;
  Result := FRecording;
  if not Result then
    Exit;
  Resize(FMapSize);
  Normal := FFloorNormal;
  Normal.Normalize;
  FPlane := Vec4(Normal.X, Normal.Y, Normal.Z, Normal.Dot(FFloorPoint));
  if Abs(Normal.Z) < 0.9 then
    Up := Vec3(0, 0, -1)
  else
    Up := Vec3(1, 0, 0);
  Eye := FFloorPoint + Normal * (FRange * 2);
  View.LookAt(Eye, FFloorPoint, Up);
  Projection.Ortho(-FHalfSize, FHalfSize, FHalfSize, -FHalfSize, 0, FRange * 2.1);
  FMatrix := Projection * View;
  Light := FLightDirection;
  Light.Normalize;
  FPriorFrame := 0;
  glGetIntegerv(GL_FRAMEBUFFER_BINDING, @FPriorFrame);
  FPriorDepthTest := glIsEnabled(GL_DEPTH_TEST) <> 0;
  glGetFloatv(GL_COLOR_CLEAR_VALUE, @FPriorClear[0]);
  glBindFramebuffer(GL_FRAMEBUFFER, FFrames[0]);
  Ctx.PushViewport(0, 0, FBuiltSize, FBuiltSize);
  glEnable(GL_DEPTH_TEST);
  glClearColor(FSky.X, FSky.Y, FSky.Z, 0);
  glClear(GL_COLOR_BUFFER_BIT or GL_DEPTH_BUFFER_BIT);
  Ctx.PushTexture(FSurface, 0);
  FCaptureProgram.Push;
  Ctx.SetUniform(FPlaneLocation, FPlane);
  Ctx.SetUniform(FLightLocation, Light);
  Ctx.SetUniform(FRangeLocation, FRange);
  Ctx.SetUniform(FTextureMatrixLocation, FSurfaceMatrix);
end;

procedure TCustomFloorCapture.SetModel(const Model: TMatrix4x4; Textured: Boolean = False);
begin
  Ctx.SetUniform(FMvpLocation, FMatrix * Model);
  Ctx.SetUniform(FModelLocation, Model);
  Ctx.SetUniform(FTexturedLocation, Textured and (FSurface <> 0));
end;

{ Each level is drawn from the one before it, with the texture limited to
  that level while it is read }

procedure TCustomFloorCapture.StopRecording;
var
  TexelSize: Float;
  I: Integer;
begin
  if not FRecording then
    Exit;
  FCaptureProgram.Pop;
  Ctx.PopTexture;
  glDisable(GL_DEPTH_TEST);
  FDownProgram.Push;
  FQuad.SetProgram(FDownProgram.Handle);
  Ctx.PushTexture(FTexture, 0);
  for I := 1 to FLevels - 1 do
  begin
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_BASE_LEVEL, I - 1);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAX_LEVEL, I - 1);
    glBindFramebuffer(GL_FRAMEBUFFER, FFrames[I]);
    glViewport(0, 0, Max(FBuiltSize shr I, 1), Max(FBuiltSize shr I, 1));
    TexelSize := 1 / Max(FBuiltSize shr (I - 1), 1);
    Ctx.SetUniform(FTexelLocation, TexelSize, TexelSize);
    FQuad.Draw;
  end;
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_BASE_LEVEL, 0);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAX_LEVEL, FLevels - 1);
  Ctx.PopTexture;
  FDownProgram.Pop;
  Ctx.PopViewport;
  glBindFramebuffer(GL_FRAMEBUFFER, FPriorFrame);
  if FPriorDepthTest then
    glEnable(GL_DEPTH_TEST);
  glClearColor(FPriorClear[0], FPriorClear[1], FPriorClear[2], FPriorClear[3]);
  FRecording := False;
  FMade := True;
end;

procedure TCustomFloorCapture.Bind;
begin
  if FBound or not (FEnabled and FMade) then
    Exit;
  Ctx.PushTexture(FTexture, FSlot);
  UpdatePrograms(True);
  FBound := True;
end;

procedure TCustomFloorCapture.Unbind;
begin
  if not FBound then
    Exit;
  Ctx.PopTexture;
  UpdatePrograms(False);
  FBound := False;
end;

{ TCustomSurfaceReflection }

constructor TCustomSurfaceReflection.Create;
begin
  inherited Create;
  FStrength := 0.5;
  FFaceOn := 0.2;
  FSpread := 0.1;
end;

procedure TCustomSurfaceReflection.SetStrength(Value: Float);
begin
  FStrength := EnsureRange(Value, LeastReflectionStrength, MostReflectionStrength);
end;

procedure TCustomSurfaceReflection.SetFaceOn(Value: Float);
begin
  FFaceOn := EnsureRange(Value, 0, 1);
end;

procedure TCustomSurfaceReflection.SetSpread(Value: Float);
begin
  FSpread := Max(Value, 0);
end;

procedure TCustomSurfaceReflection.AddProgram(Prog: TShaderProgram);
var
  Item: TSurfaceProgram;
begin
  Item.Prog := Prog;
  Ctx.GetUniform(Prog.Handle, 'surfaceMaterial', Item.MaterialLocation);
  Ctx.GetUniform(Prog.Handle, 'surfaceSelf', Item.SelfLocation);
  SetLength(FPrograms, Length(FPrograms) + 1);
  FPrograms[Length(FPrograms) - 1] := Item;
end;

{ The material is given to whichever of the programs is in use }

procedure TCustomSurfaceReflection.ApplyIndex(BallIndex: Integer);
var
  Current, I: Integer;
begin
  Current := Ctx.GetProgram;
  for I := 0 to Length(FPrograms) - 1 do
    if FPrograms[I].Prog.Handle = Current then
    begin
      Ctx.SetUniform(FPrograms[I].MaterialLocation, FStrength, FFaceOn, FSpread);
      Ctx.SetUniform(FPrograms[I].SelfLocation, BallIndex);
      Exit;
    end;
end;

procedure TCustomSurfaceReflection.Apply;
begin
  ApplyIndex(-1);
end;

{ TCustomWallReflection }

constructor TCustomWallReflection.Create;
begin
  inherited Create;
  Strength := 0.8;
  FaceOn := 0.6;
  Spread := 0.1;
end;

{ TCustomBallReflection }

constructor TCustomBallReflection.Create;
begin
  inherited Create;
  Strength := 0.9;
  FaceOn := 0.85;
  Spread := 0.02;
end;

procedure TCustomBallReflection.ApplyBall(BallIndex: Integer);
begin
  ApplyIndex(BallIndex);
end;

{ The background program draws the surroundings over the whole of what is
  drawn into. For each pixel the points at the near and far planes are found
  through the inverse of the projection times view, and the surroundings are
  read along the direction from one to the other. Given a projection times
  view times a mirror, the direction found is already mirrored. }

const
  BackFragmentShader =
    'precision mediump float;'#10 +
    EnvironmentLighting +
    'uniform highp mat4 inverseMatrix;'#10 +
    'uniform float alpha;'#10 +
    'in highp vec2 uv;'#10 +
    'out vec4 fragColor;'#10 +
    'void main() {'#10 +
    '  highp vec2 ndc = uv * 2.0 - 1.0;'#10 +
    '  highp vec4 a = inverseMatrix * vec4(ndc, -1.0, 1.0);'#10 +
    '  highp vec4 b = inverseMatrix * vec4(ndc, 1.0, 1.0);'#10 +
    '  fragColor = vec4(environmentAt(b.xyz / b.w - a.xyz / a.w, 0.0), alpha);'#10 +
    '}'#10;

{ TCustomEnvironmentMap }

constructor TCustomEnvironmentMap.Create;
begin
  inherited Create;
  FBackProgram := NewProgram('background', QuadVertexShader, BackFragmentShader);
  Ctx.GetUniform(FBackProgram.Handle, 'inverseMatrix', FInverseLocation);
  Ctx.GetUniform(FBackProgram.Handle, 'alpha', FAlphaLocation);
  Ctx.GetUniform(FBackProgram.Handle, 'environmentMap', FBackMapLocation);
  Ctx.GetUniform(FBackProgram.Handle, 'environmentBrightness', FBackBrightnessLocation);
  FQuad := TFlatVertexBuffer.Create;
  FQuad.BeginBuffer(vertTriangles, 6);
  FQuad.Add(-1, -1).Add(1, -1).Add(1, 1);
  FQuad.Add(-1, -1).Add(1, 1).Add(-1, 1);
  FQuad.EndBuffer;
  FTexture := 0;
  FEnabled := True;
  FBrightness := 1;
  FSlot := 8;
end;

destructor TCustomEnvironmentMap.Destroy;
begin
  FQuad.Free;
  FBackProgram.Free;
  inherited Destroy;
end;

procedure TCustomEnvironmentMap.SetBrightness(Value: Float);
begin
  FBrightness := Max(Value, 0);
end;

procedure TCustomEnvironmentMap.SetTexture(Texture: Integer);
begin
  FTexture := Texture;
end;

function TCustomEnvironmentMap.Ready: Boolean;
begin
  Result := FEnabled and (FTexture <> 0);
end;

procedure TCustomEnvironmentMap.UpdatePrograms(Active: Boolean);
var
  I: Integer;
begin
  for I := 0 to Length(FPrograms) - 1 do
  begin
    FPrograms[I].Prog.Push;
    Ctx.SetUniform(FPrograms[I].MapLocation, FSlot);
    Ctx.SetUniform(FPrograms[I].OnLocation, Active);
    Ctx.SetUniform(FPrograms[I].BrightnessLocation, FBrightness);
    FPrograms[I].Prog.Pop;
  end;
end;

procedure TCustomEnvironmentMap.AddProgram(Prog: TShaderProgram);
var
  Item: TEnvironmentProgram;
begin
  Item.Prog := Prog;
  Ctx.GetUniform(Prog.Handle, 'environmentMap', Item.MapLocation);
  Ctx.GetUniform(Prog.Handle, 'environmentOn', Item.OnLocation);
  Ctx.GetUniform(Prog.Handle, 'environmentBrightness', Item.BrightnessLocation);
  SetLength(FPrograms, Length(FPrograms) + 1);
  FPrograms[Length(FPrograms) - 1] := Item;
  UpdatePrograms(False);
end;

{ The map is bound to Slot while it is drawn, and depth testing is turned
  off, then back to how it was }

procedure TCustomEnvironmentMap.DrawBackground(const ViewProjection: TMatrix4x4; Alpha: Float = 1);
var
  Inverse: TMatrix4x4;
  DepthTest: Boolean;
begin
  if not Ready then
    Exit;
  Inverse := ViewProjection;
  if not Inverse.Invert then
    Exit;
  DepthTest := glIsEnabled(GL_DEPTH_TEST) <> 0;
  glDisable(GL_DEPTH_TEST);
  Ctx.PushTexture(FTexture, FSlot);
  FBackProgram.Push;
  Ctx.SetUniform(FBackMapLocation, FSlot);
  Ctx.SetUniform(FBackBrightnessLocation, FBrightness);
  Ctx.SetUniform(FInverseLocation, Inverse);
  Ctx.SetUniform(FAlphaLocation, Alpha);
  FQuad.SetProgram(FBackProgram.Handle);
  FQuad.Draw;
  FBackProgram.Pop;
  Ctx.PopTexture;
  if DepthTest then
    glEnable(GL_DEPTH_TEST);
end;

procedure TCustomEnvironmentMap.Bind;
begin
  if FBound or not Ready then
    Exit;
  Ctx.PushTexture(FTexture, FSlot);
  UpdatePrograms(True);
  FBound := True;
end;

procedure TCustomEnvironmentMap.Unbind;
begin
  if not FBound then
    Exit;
  Ctx.PopTexture;
  UpdatePrograms(False);
  FBound := False;
end;

end.
