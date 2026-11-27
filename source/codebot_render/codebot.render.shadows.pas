{ <include docs/codebot.render.shadows.txt> }
unit Codebot.Render.Shadows;

{$i render.inc}

{ Soft shadows read the shadow map a second time through a sampler object,
  which needs OpenGL 3.3 or OpenGL ES 3.0. They are left out of earlier
  versions and of the Raspberry Pi, which has too little fill rate. }

{$if (defined(gl33) or defined(gles30)) and not defined(raspberrypi)}
  {$define softshadows}
{$endif}

interface

uses
  Math,
  Codebot.System,
  Codebot.Geometry,
  Codebot.Render.Contexts,
  Codebot.Render.Buffers,
  Codebot.Render.Shaders;

{ ShadowLightLighting is GLSL source for a fragment shader which reads the
  shadow map of a TShadowLight. Put it before the uniforms of the shader. It
  defines

    float shadowLit(sampler2DShadow map, highp vec4 c)

  which returns how lit a point is from 0 to 1, where c is the point in the
  clip space of the light, the ShadeMatrix of the light times the model
  times the vertex, passed from the vertex shader. Points outside the map
  are lit. It also declares the uniforms shadowDepths, shadowSpread, and
  shadowReach, which TShadowLight sets for each program given to
  AddProgram.

  Each lookup of the map compares four texels and blends them. shadowSmooth
  softens edges with nine lookups placed between texels so their blends do
  not overlap, weighted to make a five by five texel filter shaped like a
  bell curve. On the Raspberry Pi it is three by three texels in four
  lookups.

  A surface tilted to the light would find itself nearer the light at the
  far lookups of the filter and shadow itself in stripes. So the slope of
  the surface's depth across the map is found from how the point changes
  from one pixel to the next, and the point is pushed toward the light by
  that slope over the reach of the filter. A surface square to the light is
  not pushed, so shadows stay tight against what casts them. The slope is
  limited to 1 for each part of the map, as at the edges of things it can
  run away.

  With a shadowSpread above 0 shadows are soft, sharp where a thing touches
  what they fall on and softer the higher it is above it. Eight plain
  depths within shadowReach texels are searched for what blocks the light,
  each weighed against the surface's own plane, and the weighted average
  height of the blockers times shadowSpread is the radius of the edge. Up
  to two texels it is softened by shadowSmooth, from four by sixteen
  lookups over a disc, and between by a blend of both. The points of the
  search and of the disc are weighted as bell curves, so edges and softness
  change in small steps rather than bands. }

const
{$ifdef glesapi}
  ShadowLightPrecision = 'precision highp sampler2DShadow;'#10;
{$else}
  ShadowLightPrecision = '';
{$endif}
{$ifdef raspberrypi}
  ShadowLightSmooth =
    'const float shadowFilterReach = 1.5;'#10 +
    'float shadowSmooth(sampler2DShadow map, highp vec3 p, highp vec2 texel) {'#10 +
    '  highp vec2 uv = p.xy / texel;'#10 +
    '  highp vec2 base = floor(uv + 0.5);'#10 +
    '  float s = uv.x + 0.5 - base.x;'#10 +
    '  float t = uv.y + 0.5 - base.y;'#10 +
    '  base = (base - 0.5) * texel;'#10 +
    '  float uw0 = 3.0 - 2.0 * s;'#10 +
    '  float uw1 = 1.0 + 2.0 * s;'#10 +
    '  float u0 = (2.0 - s) / uw0 - 1.0;'#10 +
    '  float u1 = s / uw1 + 1.0;'#10 +
    '  float vw0 = 3.0 - 2.0 * t;'#10 +
    '  float vw1 = 1.0 + 2.0 * t;'#10 +
    '  float v0 = (2.0 - t) / vw0 - 1.0;'#10 +
    '  float v1 = t / vw1 + 1.0;'#10 +
    '  float sum = uw0 * vw0 * shadowTap(map, base, vec2(u0, v0), texel, p.z) +'#10 +
    '    uw1 * vw0 * shadowTap(map, base, vec2(u1, v0), texel, p.z) +'#10 +
    '    uw0 * vw1 * shadowTap(map, base, vec2(u0, v1), texel, p.z) +'#10 +
    '    uw1 * vw1 * shadowTap(map, base, vec2(u1, v1), texel, p.z);'#10 +
    '  return sum / 16.0;'#10 +
    '}'#10;
{$else}
  ShadowLightSmooth =
    'const float shadowFilterReach = 2.5;'#10 +
    'float shadowSmooth(sampler2DShadow map, highp vec3 p, highp vec2 texel) {'#10 +
    '  highp vec2 uv = p.xy / texel;'#10 +
    '  highp vec2 base = floor(uv + 0.5);'#10 +
    '  float s = uv.x + 0.5 - base.x;'#10 +
    '  float t = uv.y + 0.5 - base.y;'#10 +
    '  base = (base - 0.5) * texel;'#10 +
    '  float uw0 = 4.0 - 3.0 * s;'#10 +
    '  float uw1 = 7.0;'#10 +
    '  float uw2 = 1.0 + 3.0 * s;'#10 +
    '  float u0 = (3.0 - 2.0 * s) / uw0 - 2.0;'#10 +
    '  float u1 = (3.0 + s) / uw1;'#10 +
    '  float u2 = s / uw2 + 2.0;'#10 +
    '  float vw0 = 4.0 - 3.0 * t;'#10 +
    '  float vw1 = 7.0;'#10 +
    '  float vw2 = 1.0 + 3.0 * t;'#10 +
    '  float v0 = (3.0 - 2.0 * t) / vw0 - 2.0;'#10 +
    '  float v1 = (3.0 + t) / vw1;'#10 +
    '  float v2 = t / vw2 + 2.0;'#10 +
    '  float sum = uw0 * vw0 * shadowTap(map, base, vec2(u0, v0), texel, p.z) +'#10 +
    '    uw1 * vw0 * shadowTap(map, base, vec2(u1, v0), texel, p.z) +'#10 +
    '    uw2 * vw0 * shadowTap(map, base, vec2(u2, v0), texel, p.z) +'#10 +
    '    uw0 * vw1 * shadowTap(map, base, vec2(u0, v1), texel, p.z) +'#10 +
    '    uw1 * vw1 * shadowTap(map, base, vec2(u1, v1), texel, p.z) +'#10 +
    '    uw2 * vw1 * shadowTap(map, base, vec2(u2, v1), texel, p.z) +'#10 +
    '    uw0 * vw2 * shadowTap(map, base, vec2(u0, v2), texel, p.z) +'#10 +
    '    uw1 * vw2 * shadowTap(map, base, vec2(u1, v2), texel, p.z) +'#10 +
    '    uw2 * vw2 * shadowTap(map, base, vec2(u2, v2), texel, p.z);'#10 +
    '  return sum / 144.0;'#10 +
    '}'#10;
{$endif}
  ShadowLightLighting =
    ShadowLightPrecision +
    'uniform highp sampler2D shadowDepths;'#10 +
    'uniform highp float shadowSpread;'#10 +
    'uniform float shadowReach;'#10 +
    'const vec2 shadowDisc[16] = vec2[]('#10 +
    '  vec2(-0.942016, -0.399062), vec2(0.945586, -0.768907),'#10 +
    '  vec2(-0.094184, -0.929389), vec2(0.344959, 0.293878),'#10 +
    '  vec2(-0.915886, 0.457714), vec2(-0.815442, -0.879125),'#10 +
    '  vec2(-0.382775, 0.276768), vec2(0.974844, 0.756484),'#10 +
    '  vec2(0.443233, -0.975116), vec2(0.537430, -0.473734),'#10 +
    '  vec2(-0.264969, -0.418930), vec2(0.791975, 0.190902),'#10 +
    '  vec2(-0.241888, 0.997065), vec2(-0.814100, 0.914376),'#10 +
    '  vec2(0.199841, 0.786414), vec2(0.143832, -0.141008));'#10 +
    'const float shadowDiscWeight[16] = float[]('#10 +
    '  0.051019, 0.024890, 0.061384, 0.101127, 0.050918, 0.027721,'#10 +
    '  0.100069, 0.022672, 0.045024, 0.082789, 0.098724, 0.073830,'#10 +
    '  0.050662, 0.024086, 0.074145, 0.110942);'#10 +
    'const vec2 shadowSearch[8] = vec2[]('#10 +
    '  vec2(0.000000, 0.000000), vec2(-0.319290, 0.292496),'#10 +
    '  vec2(0.048872, -0.556877), vec2(0.402445, 0.524917),'#10 +
    '  vec2(-0.738535, -0.130636), vec2(0.699604, -0.445032),'#10 +
    '  vec2(-0.234003, 0.870484), vec2(-0.446273, -0.859268));'#10 +
    'const float shadowSearchWeight[8] = float[]('#10 +
    '  0.215517, 0.181034, 0.158046, 0.135057, 0.112069, 0.089081,'#10 +
    '  0.066092, 0.043103);'#10 +
    'float shadowTap(sampler2DShadow map, highp vec2 base, vec2 off, highp vec2 texel, highp float z) {'#10 +
    '  return texture(map, vec3(base + off * texel, z));'#10 +
    '}'#10 +
    ShadowLightSmooth +
    'float shadowWide(sampler2DShadow map, highp vec3 p, highp vec2 slope, highp vec2 texel, float radius) {'#10 +
    '  float lit = 0.0;'#10 +
    '  for (int i = 0; i < 16; i++) {'#10 +
    '    highp vec2 off = shadowDisc[i] * radius * texel;'#10 +
    '    lit += shadowDiscWeight[i] *'#10 +
    '      texture(map, vec3(p.xy + off, p.z + dot(slope, off)));'#10 +
    '  }'#10 +
    '  return lit;'#10 +
    '}'#10 +
    'float shadowLit(sampler2DShadow map, highp vec4 c) {'#10 +
    '  highp vec3 p = c.xyz / c.w * 0.5 + 0.5;'#10 +
    '  highp vec3 dx = dFdx(p);'#10 +
    '  highp vec3 dy = dFdy(p);'#10 +
    '  highp float det = dx.x * dy.y - dx.y * dy.x;'#10 +
    '  highp vec2 slope = vec2(0.0);'#10 +
    '  if (abs(det) > 1e-14)'#10 +
    '    slope = clamp(vec2(dy.y * dx.z - dx.y * dy.z, dx.x * dy.z - dy.x * dx.z) / det,'#10 +
    '      -1.0, 1.0);'#10 +
    '  if (p.x < 0.0 || p.x > 1.0 || p.y < 0.0 || p.y > 1.0 || p.z > 1.0)'#10 +
    '    return 1.0;'#10 +
    '  highp vec2 texel = 1.0 / vec2(textureSize(map, 0));'#10 +
    '  highp vec3 lifted = vec3(p.xy, p.z - (abs(slope.x) + abs(slope.y)) * texel.x * shadowFilterReach);'#10 +
    '  if (shadowSpread <= 0.0)'#10 +
    '    return shadowSmooth(map, lifted, texel);'#10 +
    '  highp float bias = (abs(slope.x) + abs(slope.y)) * texel.x + 0.00001;'#10 +
    '  float count = 0.0;'#10 +
    '  float weight = 0.0;'#10 +
    '  highp float sum = 0.0;'#10 +
    '  for (int i = 0; i < 8; i++) {'#10 +
    '    highp vec2 off = shadowSearch[i] * shadowReach * texel;'#10 +
    '    highp float d = texture(shadowDepths, p.xy + off).r;'#10 +
    '    if (d < p.z + dot(slope, off) - bias) {'#10 +
    '      sum += d * shadowSearchWeight[i];'#10 +
    '      weight += shadowSearchWeight[i];'#10 +
    '      count += 1.0;'#10 +
    '    }'#10 +
    '  }'#10 +
    '  if (count == 0.0)'#10 +
    '    return 1.0;'#10 +
    '  if (count == 8.0)'#10 +
    '    return shadowSmooth(map, lifted, texel);'#10 +
    '  float radius = clamp((p.z - sum / weight) * shadowSpread, 0.0, shadowReach);'#10 +
    '  if (radius <= 2.0)'#10 +
    '    return shadowSmooth(map, lifted, texel);'#10 +
    '  float wide = shadowWide(map, p, slope, texel, radius);'#10 +
    '  if (radius >= 4.0)'#10 +
    '    return wide;'#10 +
    '  return mix(shadowSmooth(map, lifted, texel), wide, (radius - 2.0) / 2.0);'#10 +
    '}'#10;

const
  { True when this build can draw soft shadows. Without them SoftShadows
    does nothing. }
  ShadowLightSoft = {$ifdef softshadows}True{$else}False{$endif};
  { The least and most the widest soft edge can be set to in texels }
  LeastShadowReach = 2.0;
  MostShadowReach = 32.0;

{ TCustomShadowLight is a far light which casts shadows. It owns a shadow
  map, fits the view of the light to what casts shadows where the camera
  can see them, records the map, and gives the programs which read it what
  they need. Its options are protected and published by TShadowLight.

  Each frame:

    Light.BeginFit;
    Light.AddCaster(Model, Low, High);     for each thing which casts
    Light.Fit(ViewProjection);             the camera's view and projection
    if Light.StartRecording then
    begin
      draw each caster with Light.Matrix * Model
      Light.StopRecording;
    end;
    Light.Bind;
    draw the scene, giving shaders Light.ShadeMatrix
    Light.Unbind;

  Programs which read the map include ShadowLightLighting and are given to
  AddProgram once after they are made. }

type
  TCustomShadowLight = class
  private
    type
      TShadowProgram = record
        Prog: TShaderProgram;
        Soft: Boolean;
        SpreadLocation: Integer;
        ReachLocation: Integer;
      end;
      { The corners of the box of a caster in the world }
      TCasterBox = array[0..7] of TVec3;
      { A plane of the view of the camera, with points inside where
        Normal.Dot(P) + Offset is not below zero }
      TViewPlane = record
        Normal: TVec3;
        Offset: Float;
      end;
    var
      FMap: TShadowBuffer;
      FSampler: LongWord;
      FPrograms: TArray<TShadowProgram>;
      FDirection: TVec3;
      FMiddle: TVec3;
      FDistance: Float;
      FMargin: Integer;
      FLeastHalf: Float;
      FStep: Float;
      FShadowDistance: Float;
      FFloorPoint: TVec3;
      FFloorNormal: TVec3;
      FSoftShadows: Boolean;
      FSpread: Float;
      FReach: Float;
      FEnabled: Boolean;
      FMapSlot: Integer;
      FDepthSlot: Integer;
      FView: TMatrix4x4;
      FViewChanged: Boolean;
      FMatrix: TMatrix4x4;
      FTexel: Float;
      FFound: Boolean;
      FCasters: TArray<TCasterBox>;
      FCasterCount: Integer;
      FMinX, FMinY, FMaxX, FMaxY, FTop: Float;
      FRecording: Boolean;
      FBound: Boolean;
    procedure SetDirection(const Value: TVec3);
    procedure SetMiddle(const Value: TVec3);
    procedure SetDistance(Value: Float);
    procedure SetFloorNormal(const Value: TVec3);
    procedure SetReach(Value: Float);
    procedure BuildView;
    function Height(const P: TVec3): Float;
    procedure UpdatePrograms;
  protected
    { The direction toward the light, which is normalized when it is set }
    property Direction: TVec3 read FDirection write SetDirection;
    { The point the light looks at, the middle of the scene }
    property Middle: TVec3 read FMiddle write SetMiddle;
    { How far the light is from Middle. Its depth reaches from a twentieth
      of this to twice this, which must hold everything which casts. }
    property Distance: Float read FDistance write SetDistance;
    { The texels kept spare on each side of the fitted view, so filters never
      read past what was recorded }
    property Margin: Integer read FMargin write FMargin;
    { The least distance from the middle of the fitted view to its sides }
    property LeastHalf: Float read FLeastHalf write FLeastHalf;
    { The steps the half width of the fitted view is rounded up in, so the
      size of a texel does not change each frame }
    property Step: Float read FStep write FStep;
    { How far from the camera shadows are seen. Zero uses the far plane of
      the camera. }
    property ShadowDistance: Float read FShadowDistance write FShadowDistance;
    { A point on the lowest surface which receives shadows, such as a floor
      or a table }
    property FloorPoint: TVec3 read FFloorPoint write FFloorPoint;
    { The direction up from that surface, which is normalized when it is
      set }
    property FloorNormal: TVec3 read FFloorNormal write SetFloorNormal;
    { Whether shadows are soft, sharp where a thing touches what they fall
      on and softer the higher it is. Only seen when ShadowLightSoft is
      True. }
    property SoftShadows: Boolean read FSoftShadows write FSoftShadows;
    { How far the lamp spreads in degrees, from its middle to its edge, which
      makes soft shadows softer the higher what casts them is }
    property Spread: Float read FSpread write FSpread;
    { The widest soft edge in texels of the map, which is also how far the
      search for what blocks the light looks, from LeastShadowReach to
      MostShadowReach }
    property Reach: Float read FReach write SetReach;
    { Whether shadows are recorded and read. When False every point is lit,
      as for measuring what shadows cost. }
    property Enabled: Boolean read FEnabled write FEnabled;
    { The texture slot the map is bound to while drawing }
    property MapSlot: Integer read FMapSlot write FMapSlot;
    { The texture slot the map is bound to as plain depths for soft
      shadows }
    property DepthSlot: Integer read FDepthSlot write FDepthSlot;
  public
    { Create a light with a shadow map of a size in pixels. It must be
      created and freed while the render context is current. }
    constructor Create(Size: Integer = 2048);
    destructor Destroy; override;
    { Give a program which includes ShadowLightLighting the slots of the map
      and its uniforms. A program which is not Soft never draws soft
      shadows, which saves the search over large surfaces. }
    procedure AddProgram(Prog: TShaderProgram; Soft: Boolean = True);
    { Start gathering the things which cast shadows this frame }
    procedure BeginFit;
    { Add a thing which casts shadows, the box from Low to High in its mesh
      placed by Model. Add each thing whole, and long thin things such as
      rods as their own boxes. }
    procedure AddCaster(const Model: TMatrix4x4; const Low, High: TVec3);
    { Fit the view of the light to the casters which are in the view of the
      camera with ViewProjection, out to ShadowDistance, or whose shadows
      may fall in it, cut to what the camera can see between the floor and
      the highest of them, and give the programs their uniforms. With
      nothing to cast in view the last view is kept. }
    procedure Fit(const ViewProjection: TMatrix4x4);
    { Start recording the depth of the casters, returning False when
      Enabled is False and nothing needs to be drawn. Culling is turned off,
      so thin one sided things cast too. }
    function StartRecording: Boolean;
    { Stop recording, after StartRecording returned True }
    procedure StopRecording;
    { Bind the map to MapSlot, and to DepthSlot as plain depths, for drawing
      the scene }
    procedure Bind;
    { Unbind the map after drawing the scene }
    procedure Unbind;
    { The matrix to give shaders, which is Matrix when Enabled, or one which
      sends every point outside the map, where it is lit }
    function ShadeMatrix: TMatrix4x4;
    { A matrix which sends every point outside the map, for things drawn on
      their own which should fall in no shadow }
    class function OutsideMatrix: TMatrix4x4;
    { The shadow map }
    property Map: TShadowBuffer read FMap;
    { The light matrix to record casters with, its projection times its
      view }
    property Matrix: TMatrix4x4 read FMatrix;
    { The size of a texel of the fitted map in the units of the world }
    property Texel: Float read FTexel;
  end;

{ TShadowLight is a far light which casts shadows, with its options
  published }

  TShadowLight = class(TCustomShadowLight)
  public
    property Direction;
    property Middle;
    property Distance;
    property Margin;
    property LeastHalf;
    property Step;
    property ShadowDistance;
    property FloorPoint;
    property FloorNormal;
    property SoftShadows;
    property Spread;
    property Reach;
    property Enabled;
    property MapSlot;
    property DepthSlot;
  end;

implementation

uses
  Codebot.OpenGL;

{ The corners of the view of a camera in its clip space, going around the
  view, and its near and far planes }

const
  CornerX: array[0..3] of Float = (-1, 1, 1, -1);
  CornerY: array[0..3] of Float = (-1, -1, 1, 1);
  CornerZ: array[0..1] of Float = (-1, 1);

{ Unproject takes a point in clip space back into the world through the
  inverse of a projection and view, dividing by w. Matrices are stored by
  columns. }

function Unproject(const Inverse: TMatrix4x4; X, Y, Z: Float): TVec3;
var
  W: Float;
begin
  Result.X := Inverse.M[0, 0] * X + Inverse.M[1, 0] * Y + Inverse.M[2, 0] * Z + Inverse.M[3, 0];
  Result.Y := Inverse.M[0, 1] * X + Inverse.M[1, 1] * Y + Inverse.M[2, 1] * Z + Inverse.M[3, 1];
  Result.Z := Inverse.M[0, 2] * X + Inverse.M[1, 2] * Y + Inverse.M[2, 2] * Z + Inverse.M[3, 2];
  W := Inverse.M[0, 3] * X + Inverse.M[1, 3] * Y + Inverse.M[2, 3] * Z + Inverse.M[3, 3];
  if Abs(W) > 1e-12 then
    Result := Result * (1 / W);
end;

{ TCustomShadowLight }

constructor TCustomShadowLight.Create(Size: Integer = 2048);
var
  Projection: TMatrix4x4;
begin
  inherited Create;
  FMap := TShadowBuffer.Create(Size);
  {$ifdef softshadows}
  glGenSamplers(1, @FSampler);
  glSamplerParameteri(FSampler, GL_TEXTURE_MIN_FILTER, GL_NEAREST);
  glSamplerParameteri(FSampler, GL_TEXTURE_MAG_FILTER, GL_NEAREST);
  glSamplerParameteri(FSampler, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_EDGE);
  glSamplerParameteri(FSampler, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_EDGE);
  glSamplerParameteri(FSampler, GL_TEXTURE_COMPARE_MODE, GL_NONE);
  {$endif}
  FDirection := Vec3(0.4, 1, 0.3);
  FDirection.Normalize;
  FMiddle := Vec3(0, 0, 0);
  FDistance := 100;
  FMargin := 20;
  FLeastHalf := 1;
  FStep := 0.25;
  FShadowDistance := 0;
  FFloorPoint := Vec3(0, 0, 0);
  FFloorNormal := Vec3(0, 1, 0);
  FSoftShadows := False;
  FSpread := 4;
  FReach := 6;
  FEnabled := True;
  FMapSlot := 1;
  FDepthSlot := 3;
  BuildView;
  { Until it is fitted the view covers the middle of the scene }
  Projection.Ortho(-10, 10, 10, -10, FDistance / 20, FDistance * 2);
  FMatrix := Projection * FView;
  FTexel := 20 / FMap.Size;
end;

destructor TCustomShadowLight.Destroy;
begin
  {$ifdef softshadows}
  glDeleteSamplers(1, @FSampler);
  {$endif}
  FMap.Free;
  inherited Destroy;
end;

procedure TCustomShadowLight.SetDirection(const Value: TVec3);
begin
  FDirection := Value;
  FDirection.Normalize;
  FViewChanged := True;
end;

procedure TCustomShadowLight.SetMiddle(const Value: TVec3);
begin
  FMiddle := Value;
  FViewChanged := True;
end;

procedure TCustomShadowLight.SetDistance(Value: Float);
begin
  FDistance := Max(Value, 0.001);
  FViewChanged := True;
end;

procedure TCustomShadowLight.SetFloorNormal(const Value: TVec3);
begin
  FFloorNormal := Value;
  FFloorNormal.Normalize;
end;

procedure TCustomShadowLight.SetReach(Value: Float);
begin
  FReach := EnsureRange(Value, LeastShadowReach, MostShadowReach);
end;

{ The view of the light looks at Middle from far along its direction. Up is
  any direction not along the light. }

procedure TCustomShadowLight.BuildView;
var
  Up: TVec3;
begin
  if Abs(FDirection.Y) < 0.99 then
    Up := Vec3(0, 1, 0)
  else
    Up := Vec3(0, 0, 1);
  FView.LookAt(FMiddle + FDirection * FDistance, FMiddle, Up);
  FViewChanged := False;
end;

{ Height is how far a point in the world is above the floor }

function TCustomShadowLight.Height(const P: TVec3): Float;
begin
  Result := (P - FFloorPoint).Dot(FFloorNormal);
end;

procedure TCustomShadowLight.AddProgram(Prog: TShaderProgram; Soft: Boolean = True);
var
  Item: TShadowProgram;
  Location: Integer;
begin
  Item.Prog := Prog;
  Item.Soft := Soft;
  Ctx.GetUniform(Prog.Handle, 'shadowSpread', Item.SpreadLocation);
  Ctx.GetUniform(Prog.Handle, 'shadowReach', Item.ReachLocation);
  Prog.Push;
  Ctx.GetUniform(Prog.Handle, 'shadowDepths', Location);
  Ctx.SetUniform(Location, FDepthSlot);
  Ctx.SetUniform(Item.SpreadLocation, 0.0);
  Ctx.SetUniform(Item.ReachLocation, FReach);
  Prog.Pop;
  SetLength(FPrograms, Length(FPrograms) + 1);
  FPrograms[High(FPrograms)] := Item;
end;

procedure TCustomShadowLight.BeginFit;
begin
  if FViewChanged then
    BuildView;
  FCasterCount := 0;
end;

{ The corners of each caster are kept until Fit, which knows the view of the
  camera and so which casters matter }

procedure TCustomShadowLight.AddCaster(const Model: TMatrix4x4; const Low, High: TVec3);
var
  P: TVec3;
  J: Integer;
begin
  if FCasterCount = Length(FCasters) then
    SetLength(FCasters, Max(64, FCasterCount * 2));
  for J := 0 to 7 do
  begin
    if J and 1 = 0 then P.X := Low.X else P.X := High.X;
    if J and 2 = 0 then P.Y := Low.Y else P.Y := High.Y;
    if J and 4 = 0 then P.Z := Low.Z else P.Z := High.Z;
    FCasters[FCasterCount][J] := Model * P;
  end;
  Inc(FCasterCount);
end;

{ Only casters which the camera can see, or whose shadows it can see, need
  the map. The view of the camera is cut to ShadowDistance and given as six
  planes. A caster is left out when its box and the box moved down along
  the light onto the floor, which holds every shadow it casts there, are
  both wholly outside one of the planes. Testing the shadow as well keeps a
  caster out of view whose shadow falls in view, and testing whole boxes
  keeps a long caster whose ends are out of view but whose middle is in it.

  A shadow falls on the same place in the view of the light as what casts
  it, so only the part of the view where the camera can see something which
  could be shadowed needs the map. That part of the view of the camera lies
  between the floor and the highest caster, and is a solid whose corners are
  the corners of the view between them and where the edges of the view cross
  them. The box of the casters is cut to the box around those corners seen
  from the light. The view is then the smallest square holding what is left,
  with Margin texels to spare, its half width rounded up in Steps and its
  middle moved in whole texels, so still shadows stand still. }

procedure TCustomShadowLight.Fit(const ViewProjection: TMatrix4x4);
var
  SeenMinX, SeenMinY, SeenMaxX, SeenMaxY: Float;
  Seen: Boolean;
  Corners: array[0..7] of TVec3;
  Inverse, Projection: TMatrix4x4;
  Half, CX, CY, Span: Float;
  D: TVec3;
  MinX, MinY, MaxX, MaxY: Float;
  Planes: array[0..5] of TViewPlane;
  Culling: Boolean;
  I: Integer;

  { Plane makes a plane through three corners of the view, facing the
    middle of the view }

  function Plane(A, B, C: Integer): TViewPlane;
  var
    Middle: TVec3;
    J: Integer;
  begin
    Result.Normal := (Corners[B] - Corners[A]).Cross(Corners[C] - Corners[A]);
    Result.Normal.Normalize;
    Result.Offset := -Result.Normal.Dot(Corners[A]);
    Middle := Corners[0];
    for J := 1 to 7 do
      Middle := Middle + Corners[J];
    Middle := Middle / 8;
    if Result.Normal.Dot(Middle) + Result.Offset < 0 then
    begin
      Result.Normal := -Result.Normal;
      Result.Offset := -Result.Offset;
    end;
  end;

  { InView is False when a caster and its shadow on the floor are wholly
    outside one plane of the view }

  function InView(const Box: TCasterBox): Boolean;
  var
    Points: array[0..15] of TVec3;
    Down: Float;
    J, K: Integer;
    Inside: Boolean;
  begin
    Down := FDirection.Dot(FFloorNormal);
    for J := 0 to 7 do
    begin
      Points[J] := Box[J];
      Points[J + 8] := Box[J];
      if Down > 0.01 then
        Points[J + 8] := Box[J] - FDirection * (Max(Height(Box[J]), 0) / Down);
    end;
    for K := 0 to 5 do
    begin
      Inside := False;
      for J := 0 to 15 do
        if Planes[K].Normal.Dot(Points[J]) + Planes[K].Offset >= 0 then
        begin
          Inside := True;
          Break;
        end;
      if not Inside then
        Exit(False);
    end;
    Result := True;
  end;

  { Gather finds the box seen from the light around the casters which
    matter, and the height of the highest of them }

  procedure Gather;
  var
    P: TVec3;
    J, K: Integer;
  begin
    FFound := False;
    FMinX := 0;
    FMinY := 0;
    FMaxX := 0;
    FMaxY := 0;
    FTop := 0;
    for K := 0 to FCasterCount - 1 do
    begin
      if Culling and not InView(FCasters[K]) then
        Continue;
      for J := 0 to 7 do
      begin
        FTop := Max(FTop, Height(FCasters[K][J]));
        P := FView * FCasters[K][J];
        if FFound then
        begin
          FMinX := Min(FMinX, P.X);
          FMinY := Min(FMinY, P.Y);
          FMaxX := Max(FMaxX, P.X);
          FMaxY := Max(FMaxY, P.Y);
        end
        else
        begin
          FMinX := P.X;
          FMinY := P.Y;
          FMaxX := P.X;
          FMaxY := P.Y;
          FFound := True;
        end;
      end;
    end;
  end;

  { See adds a point the camera can see, seen from the light }

  procedure See(P: TVec3);
  begin
    P := FView * P;
    if Seen then
    begin
      SeenMinX := Min(SeenMinX, P.X);
      SeenMinY := Min(SeenMinY, P.Y);
      SeenMaxX := Max(SeenMaxX, P.X);
      SeenMaxY := Max(SeenMaxY, P.Y);
    end
    else
    begin
      SeenMinX := P.X;
      SeenMinY := P.Y;
      SeenMaxX := P.X;
      SeenMaxY := P.Y;
      Seen := True;
    end;
  end;

  { Edge adds where an edge of the view of the camera from A to B crosses
    the floor and the top }

  procedure Edge(const A, B: TVec3);
  var
    HA, HB, T: Float;
  begin
    HA := Height(A);
    HB := Height(B);
    if HA = HB then
      Exit;
    T := (0 - HA) / (HB - HA);
    if (T > 0) and (T < 1) then
      See(A + (B - A) * T);
    T := (FTop - HA) / (HB - HA);
    if (T > 0) and (T < 1) then
      See(A + (B - A) * T);
  end;

begin
  Culling := False;
  Inverse := ViewProjection;
  if Inverse.Invert then
  begin
    { The corners of the view of the camera, the first four at its near
      plane and the last four at its far plane or at ShadowDistance }
    for I := 0 to 7 do
      Corners[I] := Unproject(Inverse, CornerX[I mod 4], CornerY[I mod 4],
        CornerZ[I div 4]);
    if FShadowDistance > 0 then
      for I := 0 to 3 do
      begin
        D := Corners[I + 4] - Corners[I];
        Span := D.Distance;
        if Span > FShadowDistance then
          Corners[I + 4] := Corners[I] + D * (FShadowDistance / Span);
      end;
    { The near and far planes and the four sides }
    Planes[0] := Plane(0, 1, 2);
    Planes[1] := Plane(4, 5, 6);
    for I := 0 to 3 do
      Planes[I + 2] := Plane(I, (I + 1) mod 4, I + 4);
    Culling := True;
  end;
  Gather;
  if not FFound then
  begin
    UpdatePrograms;
    Exit;
  end;
  MinX := FMinX;
  MinY := FMinY;
  MaxX := FMaxX;
  MaxY := FMaxY;
  if Culling then
  begin
    Seen := False;
    SeenMinX := 0;
    SeenMinY := 0;
    SeenMaxX := 0;
    SeenMaxY := 0;
    for I := 0 to 7 do
      if (Height(Corners[I]) >= 0) and (Height(Corners[I]) <= FTop) then
        See(Corners[I]);
    for I := 0 to 3 do
    begin
      Edge(Corners[I], Corners[(I + 1) mod 4]);
      Edge(Corners[I + 4], Corners[(I + 1) mod 4 + 4]);
      Edge(Corners[I], Corners[I + 4]);
    end;
    if not Seen then
    begin
      UpdatePrograms;
      Exit;
    end;
    MinX := Max(MinX, SeenMinX);
    MinY := Max(MinY, SeenMinY);
    MaxX := Min(MaxX, SeenMaxX);
    MaxY := Min(MaxY, SeenMaxY);
    if (MinX > MaxX) or (MinY > MaxY) then
    begin
      UpdatePrograms;
      Exit;
    end;
  end;
  Half := Max(Max(MaxX - MinX, MaxY - MinY) / 2, FLeastHalf);
  Half := Half * FMap.Size / Max(FMap.Size - 2 * FMargin, 1);
  if FStep > 0 then
    Half := Ceil(Half / FStep) * FStep;
  FTexel := Half * 2 / FMap.Size;
  CX := Round((MinX + MaxX) / 2 / FTexel) * FTexel;
  CY := Round((MinY + MaxY) / 2 / FTexel) * FTexel;
  Projection.Ortho(CX - Half, CX + Half, CY + Half, CY - Half,
    FDistance / 20, FDistance * 2);
  FMatrix := Projection * FView;
  UpdatePrograms;
end;

{ The spread of soft edges is how many texels an edge widens for each part
  of the depth of the light the blocker is above what it falls on, which is
  the full depth of the light times how far the lamp spreads, in texels }

procedure TCustomShadowLight.UpdatePrograms;
var
  Spread: Float;
  I: Integer;
begin
  Spread := 0;
  if ShadowLightSoft and FSoftShadows and (FTexel > 0) then
    Spread := (FDistance * 2 - FDistance / 20) * Tan(DegToRad(FSpread)) / FTexel;
  for I := 0 to Length(FPrograms) - 1 do
  begin
    FPrograms[I].Prog.Push;
    if FPrograms[I].Soft then
      Ctx.SetUniform(FPrograms[I].SpreadLocation, Spread)
    else
      Ctx.SetUniform(FPrograms[I].SpreadLocation, 0.0);
    Ctx.SetUniform(FPrograms[I].ReachLocation, FReach);
    FPrograms[I].Prog.Pop;
  end;
end;

function TCustomShadowLight.StartRecording: Boolean;
begin
  FRecording := FEnabled;
  Result := FRecording;
  if not Result then
    Exit;
  Ctx.PushCulling(False);
  Ctx.PushDepthTesting(True);
  FMap.StartRecording;
end;

procedure TCustomShadowLight.StopRecording;
begin
  if not FRecording then
    Exit;
  FMap.StopRecording;
  Ctx.PopDepthTesting;
  Ctx.PopCulling;
  FRecording := False;
end;

procedure TCustomShadowLight.Bind;
begin
  if FBound then
    Exit;
  Ctx.PushTexture(FMap.Texture, FMapSlot);
  {$ifdef softshadows}
  Ctx.PushTexture(FMap.Texture, FDepthSlot);
  glBindSampler(FDepthSlot, FSampler);
  {$endif}
  FBound := True;
end;

procedure TCustomShadowLight.Unbind;
begin
  if not FBound then
    Exit;
  {$ifdef softshadows}
  glBindSampler(FDepthSlot, 0);
  Ctx.PopTexture;
  {$endif}
  Ctx.PopTexture;
  FBound := False;
end;

function TCustomShadowLight.ShadeMatrix: TMatrix4x4;
begin
  if FEnabled then
    Result := FMatrix
  else
    Result := OutsideMatrix;
end;

{ Every point is sent to x = 10, far outside the map }

class function TCustomShadowLight.OutsideMatrix: TMatrix4x4;
begin
  Result.Identity;
  Result.M[0, 0] := 0;
  Result.M[3, 0] := 10;
end;

end.
