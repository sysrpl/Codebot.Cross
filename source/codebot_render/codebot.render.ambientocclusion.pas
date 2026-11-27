{ <include docs/codebot.render.ambientocclusion.txt> }
unit Codebot.Render.AmbientOcclusion;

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
  { A range of the radius, in the units of the world, within which ambient
    occlusion looks for what blocks the ambient light, suited to things
    about one unit in size, such as for a slider. Radius itself takes any
    size above zero, to suit the units of any scene. }
  LeastOcclusionRadius = 0.1;
  MostOcclusionRadius = 2;
  { The range of how strongly ambient occlusion darkens }
  LeastOcclusionStrength = 0;
  MostOcclusionStrength = 3;

{ AmbientOcclusionLighting is GLSL source for a fragment shader which reads
  the ambient occlusion of a TAmbientOcclusion. Put it before the uniforms of
  the shader. It declares the uniforms occlusionMap, occlusionOn,
  occlusionSmooth, occlusionSize, occlusionScreen, and occlusionFar, which
  the occlusion sets for each program given to its AddProgram, and defines

    float occlusionAt()

  which returns how open the pixel being shaded is, from 1 fully open to 0
  fully blocked, or 1 when the occlusion is off or is not bound. Multiply
  only the ambient part of the light by it.

  When smooth it blends the four nearest pixels of the occlusion map, each
  weighted by how near it is and by how close its distance from the camera
  is to that of the pixel being shaded, so it is smooth when the map is
  smaller than the screen and does not spread from a thing onto what is far
  behind it. Otherwise it reads the one pixel of the map under the pixel
  being shaded. }

const
  AmbientOcclusionLighting =
    'uniform highp sampler2D occlusionMap;'#10 +
    'uniform bool occlusionOn;'#10 +
    'uniform bool occlusionSmooth;'#10 +
    'uniform highp vec2 occlusionSize;'#10 +
    'uniform highp vec2 occlusionScreen;'#10 +
    'uniform highp float occlusionFar;'#10 +
    'float occlusionAt() {'#10 +
    '  if (!occlusionOn) return 1.0;'#10 +
    '  highp vec2 p = gl_FragCoord.xy / occlusionScreen * occlusionSize;'#10 +
    '  ivec2 top = ivec2(occlusionSize) - 1;'#10 +
    '  if (!occlusionSmooth)'#10 +
    '    return texelFetch(occlusionMap, clamp(ivec2(p), ivec2(0), top), 0).r;'#10 +
    '  highp float z = 1.0 / gl_FragCoord.w;'#10 +
    '  p -= 0.5;'#10 +
    '  ivec2 b = ivec2(floor(p));'#10 +
    '  highp vec2 t = p - floor(p);'#10 +
    '  float sum = 0.0;'#10 +
    '  float total = 0.0;'#10 +
    '  for (int j = 0; j < 2; j++)'#10 +
    '    for (int i = 0; i < 2; i++) {'#10 +
    '      vec4 s = texelFetch(occlusionMap, clamp(b + ivec2(i, j), ivec2(0), top), 0);'#10 +
    '      highp float zs = (s.g * (256.0 / 257.0) + s.b * (1.0 / 257.0)) * occlusionFar;'#10 +
    '      float w = (i == 0 ? 1.0 - t.x : t.x) * (j == 0 ? 1.0 - t.y : t.y);'#10 +
    '      w *= 1.0 / (0.001 + abs(zs - z) / z);'#10 +
    '      sum += s.r * w;'#10 +
    '      total += w;'#10 +
    '    }'#10 +
    '  return total > 0.0 ? sum / total : 1.0;'#10 +
    '}'#10;

{ TCustomAmbientOcclusion darkens the ambient light where a point is hemmed
  in by nearby surfaces: where a thing rests on the floor, where two things
  touch, inside holes, and in creases. It works in screen space from the
  depths and normals of what the camera sees, with Scalable Ambient
  Obscurance, so it needs nothing from the meshes and costs the same however
  many things there are.

  Each frame, between StartRecording and StopRecording, draw everything
  which blocks or is blocked, the floor included, with NormalProgram, calling
  SetModel before each draw. StopRecording then works out and blurs the
  occlusion. Draw the scene between Bind and Unbind with programs which
  include AmbientOcclusionLighting and were given to AddProgram.

    if Occlusion.StartRecording(ViewProjection, Width, Height) then
    begin
      for each thing:
        Mesh.SetProgram(Occlusion.NormalProgram.Handle);
        Occlusion.SetModel(Model);
        Mesh.Draw;
      Occlusion.StopRecording;
    end;
    Occlusion.Bind;
    draw the scene
    Occlusion.Unbind; }

type
  TCustomAmbientOcclusion = class
  private
    type
      TOcclusionProgram = record
        Prog: TShaderProgram;
        MapLocation: Integer;
        OnLocation: Integer;
        SmoothLocation: Integer;
        SizeLocation: Integer;
        ScreenLocation: Integer;
        FarLocation: Integer;
      end;
    var
      FNormalProgram: TShaderProgram;
      FMvpLocation: Integer;
      FModelLocation: Integer;
      FOcclusionProgram: TShaderProgram;
      FInverseLocation: Integer;
      FFarLocation: Integer;
      FProjScaleLocation: Integer;
      FRadiusLocation: Integer;
      FStrengthLocation: Integer;
      FSizeLocation: Integer;
      FBlurProgram: TShaderProgram;
      FAxisLocation: Integer;
      FQuad: TFlatVertexBuffer;
      FNormalFrame: Integer;
      FDepthTexture: Integer;
      FNormalTexture: Integer;
      FFrames: array[0..1] of Integer;
      FTextures: array[0..1] of Integer;
      FMapWidth: Integer;
      FMapHeight: Integer;
      FScreenWidth: Integer;
      FScreenHeight: Integer;
      FViewProjection: TMatrix4x4;
      FFar: Float;
      FPrograms: TArray<TOcclusionProgram>;
      FEnabled: Boolean;
      FHalfSize: Boolean;
      FSmooth: Boolean;
      FRadius: Float;
      FStrength: Float;
      FSlot: Integer;
      FMade: Boolean;
      FRecording: Boolean;
      FBound: Boolean;
      FPriorFrame: Integer;
      FPriorDepthTest: Boolean;
      FPriorClear: array[0..3] of Single;
    procedure SetRadius(Value: Float);
    procedure SetStrength(Value: Float);
    procedure Resize(Width, Height: Integer);
    procedure UpdatePrograms(Active: Boolean);
    function GetMap: Integer;
  protected
    { Whether the occlusion is worked out and read. When False nothing is
      recorded and occlusionAt returns 1. }
    property Enabled: Boolean read FEnabled write FEnabled;
    { How far from a point, in the units of the world, the occlusion looks
      for what blocks it, any size above zero. Small gives tight dark lines
      where things touch, large a broad dimming under and between things. }
    property Radius: Float read FRadius write SetRadius;
    { How strongly the occlusion darkens, from LeastOcclusionStrength to
      MostOcclusionStrength }
    property Strength: Float read FStrength write SetStrength;
    { Whether every map is half the width and height of the screen, which
      takes a quarter of the memory and time and is softer around the edges
      of things }
    property HalfSize: Boolean read FHalfSize write FHalfSize;
    { Whether occlusionAt blends the four nearest pixels of the map at the
      same distance from the camera, rather than reading the one pixel under
      each pixel of the screen }
    property Smooth: Boolean read FSmooth write FSmooth;
    { The texture slot the occlusion map is bound to while drawing }
    property Slot: Integer read FSlot write FSlot;
  public
    { Create the programs and maps of the occlusion. NormalLocation is the
      attribute location of the normals of the meshes drawn with
      NormalProgram, 2 for TLitColorVertexBuffer and 1 for
      TSkinVertexBuffer, while their positions are at location 0. It must be
      created and freed while the render context is current. }
    constructor Create(NormalLocation: Integer = 2);
    destructor Destroy; override;
    { Give a program which includes AmbientOcclusionLighting the slot of the
      map and its uniforms. Its occlusion is on only between Bind and Unbind,
      so things drawn by it at other times, such as alone into a texture,
      are not darkened by the occlusion of the screen. }
    procedure AddProgram(Prog: TShaderProgram);
    { Start drawing the depths and normals of what the camera sees, with the
      perspective projection times view of the camera, and the size of the
      screen in pixels. Everything else the occlusion needs, how large
      things look and how far the far plane is, is found from the matrix, so
      the units of the world may be anything. Returns False when Enabled is
      False and nothing needs to be drawn. }
    function StartRecording(const ViewProjection: TMatrix4x4;
      Width, Height: Integer): Boolean;
    { Set the model matrix of the next thing drawn with NormalProgram }
    procedure SetModel(const Model: TMatrix4x4);
    { Stop drawing, after StartRecording returned True, and work out and
      blur the occlusion. The frame buffer, viewport, depth testing, and
      clear color in use before StartRecording are restored. }
    procedure StopRecording;
    { Bind the occlusion map to Slot and turn the occlusion of the programs
      on for drawing the scene }
    procedure Bind;
    { Unbind the map after drawing the scene and turn the occlusion of the
      programs off }
    procedure Unbind;
    { The program to draw the depths and normals of things with between
      StartRecording and StopRecording }
    property NormalProgram: TShaderProgram read FNormalProgram;
    { The texture holding the occlusion in red, with the distance from the
      camera over the far plane packed into green and blue }
    property Map: Integer read GetMap;
    { The width of the maps in pixels }
    property MapWidth: Integer read FMapWidth;
    { The height of the maps in pixels }
    property MapHeight: Integer read FMapHeight;
  end;

{ TAmbientOcclusion is screen space ambient occlusion with its options
  published }

  TAmbientOcclusion = class(TCustomAmbientOcclusion)
  public
    property Enabled;
    property Radius;
    property Strength;
    property HalfSize;
    property Smooth;
    property Slot;
  end;

implementation

uses
  SysUtils,
  Codebot.OpenGL;

{ The occlusion is made in three steps.

  The normal program draws everything from the camera into a depth map and
  a map of the smooth normals of the meshes in world space, which are
  smoother than normals worked out from the depths, as those would show the
  facets of round shapes.

  The occlusion program then works out how much each pixel is blocked. It
  takes the point and its normal from the maps, and samples pixels around it
  on a spiral reaching Radius, at a turn which differs for each pixel. Each
  point is placed from the middle of its own pixel of the depth map, as a
  point placed between pixels is off its surface and would make flat
  surfaces darken themselves in bands which crawl as the camera moves. The
  turn of each pixel is interleaved gradient noise, which stays within one
  turn, as the cosine of a very large angle is too rough on graphics cards
  to spread the samples evenly. Each sample blocks more the closer it is and
  the more it is above the surface, and nothing beyond the radius. Samples
  less than about 11 degrees above the surface block nothing, as the facets
  of round shapes lean that far from their smooth normals, which would
  otherwise make a shape darken itself in stripes. The result is written to
  red, with the distance from the camera over the far plane packed into green
  and blue for the blur.

  The blur program smooths away the noise of the turns, once across and once
  down, leaving out samples at a different distance from the camera, so the
  occlusion does not spread over edges.

  At half size every map is half the width and height of the screen, the
  depth and normal maps included, so each pixel of the occlusion is still
  exactly one pixel of the depth map.

  Nothing depends on the units of the world. The distance of a pixel from
  the camera is the w of its clip space, one over the w of the point found
  through the inverse projection and view, or one over gl_FragCoord.w. The
  pixels a unit covers one unit from the camera, projScale, is half the
  height of the maps times the length of the second row of the matrix, the
  y scale of the projection times any scale of the view. The far plane,
  which the distance packed for the blur is divided by, is the w of the
  middle of the far plane. The small bias and the small number which keeps a
  sample from dividing by zero are parts of the radius. }

const
  NormalFragmentShader =
    'precision mediump float;'#10 +
    'in vec3 worldNormal;'#10 +
    'out vec4 fragColor;'#10 +
    'void main() {'#10 +
    '  fragColor = vec4(normalize(worldNormal) * 0.5 + 0.5, 1.0);'#10 +
    '}'#10;

  QuadVertexShader =
    'layout(location = 0) in vec2 position;'#10 +
    'out vec2 uv;'#10 +
    'void main() {'#10 +
    '  uv = position * 0.5 + 0.5;'#10 +
    '  gl_Position = vec4(position, 0.0, 1.0);'#10 +
    '}'#10;

  OcclusionFragmentShader =
    'precision highp float;'#10 +
    'precision highp sampler2D;'#10 +
    'uniform sampler2D depthMap;'#10 +
    'uniform sampler2D normalMap;'#10 +
    'uniform mat4 inverseViewProj;'#10 +
    'uniform float far;'#10 +
    'uniform float projScale;'#10 +
    'uniform float radius;'#10 +
    'uniform float strength;'#10 +
    'uniform vec2 mapSize;'#10 +
    'out vec4 fragColor;'#10 +
    'const int samples = 11;'#10 +
    'const float turns = 7.0;'#10 +
    'const float angleBias = 0.2;'#10 +
    'vec2 packKey(float key) {'#10 +
    '  float t = floor(key * 256.0);'#10 +
    '  return vec2(t / 256.0, key * 256.0 - t);'#10 +
    '}'#10 +
    'vec4 worldAt(ivec2 p, float d) {'#10 +
    '  vec2 ndc = (vec2(p) + 0.5) / mapSize * 2.0 - 1.0;'#10 +
    '  vec4 h = inverseViewProj * vec4(ndc, d * 2.0 - 1.0, 1.0);'#10 +
    '  return vec4(h.xyz / h.w, 1.0 / h.w);'#10 +
    '}'#10 +
    'void main() {'#10 +
    '  ivec2 px = ivec2(gl_FragCoord.xy);'#10 +
    '  ivec2 size = ivec2(mapSize);'#10 +
    '  float d = texelFetch(depthMap, px, 0).r;'#10 +
    '  if (d >= 1.0) {'#10 +
    '    fragColor = vec4(1.0, packKey(1.0), 1.0);'#10 +
    '    return;'#10 +
    '  }'#10 +
    '  vec4 cw = worldAt(px, d);'#10 +
    '  vec3 c = cw.xyz;'#10 +
    '  float z = cw.w;'#10 +
    '  vec3 normal = normalize(texelFetch(normalMap, px, 0).xyz * 2.0 - 1.0);'#10 +
    '  float reach = projScale * radius / z;'#10 +
    '  float sum = 0.0;'#10 +
    '  float r2 = radius * radius;'#10 +
    '  float bias = radius / 60.0;'#10 +
    '  float eps = r2 / 36.0;'#10 +
    '  if (reach > 2.0) {'#10 +
    '    float spin = 6.2831853 * fract(52.9829189 * fract(dot(vec2(px), vec2(0.06711056, 0.00583715))));'#10 +
    '    for (int i = 0; i < samples; i++) {'#10 +
    '      float alpha = (float(i) + 0.5) / float(samples);'#10 +
    '      float angle = alpha * turns * 6.2831853 + spin;'#10 +
    '      ivec2 q = px + ivec2(floor(vec2(cos(angle), sin(angle)) * alpha * reach + 0.5));'#10 +
    '      if (q == px || q.x < 0 || q.y < 0 || q.x >= size.x || q.y >= size.y) continue;'#10 +
    '      vec3 v = worldAt(q, texelFetch(depthMap, q, 0).r).xyz - c;'#10 +
    '      float vv = dot(v, v);'#10 +
    '      float e = max(r2 - vv, 0.0);'#10 +
    '      float above = dot(v, normal) - angleBias * sqrt(vv) - bias;'#10 +
    '      sum += e * e * e * max(above / (eps + vv), 0.0);'#10 +
    '    }'#10 +
    '  }'#10 +
    '  float ao = max(0.0, 1.0 - sum * strength / (r2 * r2 * r2) * (5.0 / float(samples)));'#10 +
    '  fragColor = vec4(ao, packKey(clamp(z / far, 0.0, 1.0)), 1.0);'#10 +
    '}'#10;

  BlurFragmentShader =
    'precision highp float;'#10 +
    'uniform sampler2D source;'#10 +
    'uniform vec2 axis;'#10 +
    'in vec2 uv;'#10 +
    'out vec4 fragColor;'#10 +
    'const float gaussian[5] = float[5](0.153170, 0.144893, 0.122649, 0.092902, 0.062970);'#10 +
    'float unpackKey(vec2 p) {'#10 +
    '  return p.x * (256.0 / 257.0) + p.y * (1.0 / 257.0);'#10 +
    '}'#10 +
    'void main() {'#10 +
    '  vec4 middle = texture(source, uv);'#10 +
    '  float key = unpackKey(middle.gb);'#10 +
    '  if (key >= 1.0) {'#10 +
    '    fragColor = middle;'#10 +
    '    return;'#10 +
    '  }'#10 +
    '  float sum = middle.r * gaussian[0];'#10 +
    '  float total = gaussian[0];'#10 +
    '  for (int r = -4; r <= 4; r++) {'#10 +
    '    if (r == 0) continue;'#10 +
    '    vec4 tap = texture(source, uv + axis * float(r * 2));'#10 +
    '    float weight = 0.3 + gaussian[abs(r)];'#10 +
    '    weight *= max(0.0, 1.0 - 2000.0 * abs(unpackKey(tap.gb) - key));'#10 +
    '    sum += tap.r * weight;'#10 +
    '    total += weight;'#10 +
    '  }'#10 +
    '  fragColor = vec4(sum / (total + 0.0001), middle.gb, 1.0);'#10 +
    '}'#10;

{ The vertex shader of the normal program, with the normals at an attribute
  location }

function NormalVertexShader(NormalLocation: Integer): string;
begin
  Result :=
    'layout(location = 0) in vec3 position;'#10 +
    'layout(location = ' + IntToStr(NormalLocation) + ') in vec3 normal;'#10 +
    'uniform mat4 mvp;'#10 +
    'uniform mat4 model;'#10 +
    'out vec3 worldNormal;'#10 +
    'void main() {'#10 +
    '  worldNormal = mat3(model) * normal;'#10 +
    '  gl_Position = mvp * vec4(position, 1.0);'#10 +
    '}'#10;
end;

{ A new texture read with a filter and clamped at its edges, given its size
  later }

function NewTexture(Filter: Integer): Integer;
begin
  Result := 0;
  glGenTextures(1, @Result);
  Ctx.PushTexture(Result);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, Filter);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, Filter);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_EDGE);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_EDGE);
  Ctx.PopTexture;
end;

{ Give a texture a size and a format with no pixels }

procedure SizeTexture(Texture, Width, Height, Format, PixelFormat, PixelType: Integer);
begin
  Ctx.PushTexture(Texture);
  glTexImage2D(GL_TEXTURE_2D, 0, Format, Width, Height, 0, PixelFormat, PixelType, nil);
  Ctx.PopTexture;
end;

{ A new shader program from two sources, raising an error with its name if
  it does not compile }

function NewProgram(const Name, VertexSource, FragmentSource: string): TShaderProgram;
begin
  Result := TShaderProgram.CreateFromSource(VertexSource, FragmentSource);
  if not Result.Valid then
    raise EContextError.Create('Ambient occlusion ' + Name + ' shader: ' + Result.ErrorString);
end;

{ TCustomAmbientOcclusion }

constructor TCustomAmbientOcclusion.Create(NormalLocation: Integer = 2);
var
  Location: Integer;
begin
  inherited Create;
  FNormalProgram := NewProgram('normal', NormalVertexShader(NormalLocation), NormalFragmentShader);
  Ctx.GetUniform(FNormalProgram.Handle, 'mvp', FMvpLocation);
  Ctx.GetUniform(FNormalProgram.Handle, 'model', FModelLocation);
  { The occlusion program reads the depth map from slot 0 and the normal
    map from slot 1 }
  FOcclusionProgram := NewProgram('occlusion', QuadVertexShader, OcclusionFragmentShader);
  FOcclusionProgram.Push;
  Ctx.GetUniform(FOcclusionProgram.Handle, 'depthMap', Location);
  Ctx.SetUniform(Location, 0);
  Ctx.GetUniform(FOcclusionProgram.Handle, 'normalMap', Location);
  Ctx.SetUniform(Location, 1);
  Ctx.GetUniform(FOcclusionProgram.Handle, 'inverseViewProj', FInverseLocation);
  Ctx.GetUniform(FOcclusionProgram.Handle, 'far', FFarLocation);
  Ctx.GetUniform(FOcclusionProgram.Handle, 'projScale', FProjScaleLocation);
  Ctx.GetUniform(FOcclusionProgram.Handle, 'radius', FRadiusLocation);
  Ctx.GetUniform(FOcclusionProgram.Handle, 'strength', FStrengthLocation);
  Ctx.GetUniform(FOcclusionProgram.Handle, 'mapSize', FSizeLocation);
  FOcclusionProgram.Pop;
  FBlurProgram := NewProgram('blur', QuadVertexShader, BlurFragmentShader);
  FBlurProgram.Push;
  Ctx.GetUniform(FBlurProgram.Handle, 'source', Location);
  Ctx.SetUniform(Location, 0);
  Ctx.GetUniform(FBlurProgram.Handle, 'axis', FAxisLocation);
  FBlurProgram.Pop;
  { Two triangles cover the maps for the occlusion and blur programs }
  FQuad := TFlatVertexBuffer.Create;
  FQuad.BeginBuffer(vertTriangles, 6);
  FQuad.Add(-1, -1).Add(1, -1).Add(1, 1);
  FQuad.Add(-1, -1).Add(1, 1).Add(-1, 1);
  FQuad.EndBuffer;
  { The maps are read pixel by pixel, except by the blur, which reads the
    middles of pixels. Their sizes are given when they are first drawn. }
  FDepthTexture := NewTexture(GL_NEAREST);
  FNormalTexture := NewTexture(GL_NEAREST);
  FTextures[0] := NewTexture(GL_LINEAR);
  FTextures[1] := NewTexture(GL_LINEAR);
  glGenFramebuffers(1, @FNormalFrame);
  glGenFramebuffers(2, @FFrames[0]);
  FEnabled := True;
  FHalfSize := True;
  FSmooth := True;
  FRadius := 0.6;
  FStrength := 1;
  FSlot := 4;
end;

destructor TCustomAmbientOcclusion.Destroy;
begin
  glDeleteFramebuffers(2, @FFrames[0]);
  glDeleteFramebuffers(1, @FNormalFrame);
  glDeleteTextures(2, @FTextures[0]);
  glDeleteTextures(1, @FNormalTexture);
  glDeleteTextures(1, @FDepthTexture);
  FQuad.Free;
  FBlurProgram.Free;
  FOcclusionProgram.Free;
  FNormalProgram.Free;
  inherited Destroy;
end;

procedure TCustomAmbientOcclusion.SetRadius(Value: Float);
begin
  if Value > 0 then
    FRadius := Value;
end;

procedure TCustomAmbientOcclusion.SetStrength(Value: Float);
begin
  FStrength := EnsureRange(Value, LeastOcclusionStrength, MostOcclusionStrength);
end;

function TCustomAmbientOcclusion.GetMap: Integer;
begin
  Result := FTextures[0];
end;

{ Size the maps to a width and height in pixels and attach them to their
  frame buffers }

procedure TCustomAmbientOcclusion.Resize(Width, Height: Integer);
var
  Prior, I: Integer;
begin
  Width := Max(Width, 1);
  Height := Max(Height, 1);
  if (Width = FMapWidth) and (Height = FMapHeight) then
    Exit;
  FMapWidth := Width;
  FMapHeight := Height;
  SizeTexture(FDepthTexture, Width, Height, GL_DEPTH_COMPONENT24, GL_DEPTH_COMPONENT, GL_UNSIGNED_INT);
  SizeTexture(FNormalTexture, Width, Height, GL_RGBA8, GL_RGBA, GL_UNSIGNED_BYTE);
  for I := 0 to 1 do
    SizeTexture(FTextures[I], Width, Height, GL_RGBA8, GL_RGBA, GL_UNSIGNED_BYTE);
  Prior := 0;
  glGetIntegerv(GL_FRAMEBUFFER_BINDING, @Prior);
  glBindFramebuffer(GL_FRAMEBUFFER, FNormalFrame);
  glFramebufferTexture2D(GL_FRAMEBUFFER, GL_COLOR_ATTACHMENT0, GL_TEXTURE_2D, FNormalTexture, 0);
  glFramebufferTexture2D(GL_FRAMEBUFFER, GL_DEPTH_ATTACHMENT, GL_TEXTURE_2D, FDepthTexture, 0);
  if glCheckFramebufferStatus(GL_FRAMEBUFFER) <> GL_FRAMEBUFFER_COMPLETE then
  begin
    glBindFramebuffer(GL_FRAMEBUFFER, Prior);
    raise EContextError.Create('The ambient occlusion normal buffer could not be created');
  end;
  for I := 0 to 1 do
  begin
    glBindFramebuffer(GL_FRAMEBUFFER, FFrames[I]);
    glFramebufferTexture2D(GL_FRAMEBUFFER, GL_COLOR_ATTACHMENT0, GL_TEXTURE_2D, FTextures[I], 0);
    if glCheckFramebufferStatus(GL_FRAMEBUFFER) <> GL_FRAMEBUFFER_COMPLETE then
    begin
      glBindFramebuffer(GL_FRAMEBUFFER, Prior);
      raise EContextError.Create('The ambient occlusion buffer could not be created');
    end;
  end;
  glBindFramebuffer(GL_FRAMEBUFFER, Prior);
end;

{ Give the programs their uniforms, with their occlusion on or off. Integers
  are assigned to Float variables before they are given to SetUniform, as a
  cast of an integer to Float keeps its bits rather than its value. }

procedure TCustomAmbientOcclusion.UpdatePrograms(Active: Boolean);
var
  SizeX, SizeY, ScreenX, ScreenY: Float;
  I: Integer;
begin
  SizeX := Max(FMapWidth, 1);
  SizeY := Max(FMapHeight, 1);
  ScreenX := Max(FScreenWidth, 1);
  ScreenY := Max(FScreenHeight, 1);
  for I := 0 to Length(FPrograms) - 1 do
  begin
    FPrograms[I].Prog.Push;
    Ctx.SetUniform(FPrograms[I].MapLocation, FSlot);
    Ctx.SetUniform(FPrograms[I].OnLocation, Active);
    Ctx.SetUniform(FPrograms[I].SmoothLocation, FSmooth);
    Ctx.SetUniform(FPrograms[I].SizeLocation, SizeX, SizeY);
    Ctx.SetUniform(FPrograms[I].ScreenLocation, ScreenX, ScreenY);
    Ctx.SetUniform(FPrograms[I].FarLocation, FFar);
    FPrograms[I].Prog.Pop;
  end;
end;

procedure TCustomAmbientOcclusion.AddProgram(Prog: TShaderProgram);
var
  Item: TOcclusionProgram;
begin
  Item.Prog := Prog;
  Ctx.GetUniform(Prog.Handle, 'occlusionMap', Item.MapLocation);
  Ctx.GetUniform(Prog.Handle, 'occlusionOn', Item.OnLocation);
  Ctx.GetUniform(Prog.Handle, 'occlusionSmooth', Item.SmoothLocation);
  Ctx.GetUniform(Prog.Handle, 'occlusionSize', Item.SizeLocation);
  Ctx.GetUniform(Prog.Handle, 'occlusionScreen', Item.ScreenLocation);
  Ctx.GetUniform(Prog.Handle, 'occlusionFar', Item.FarLocation);
  SetLength(FPrograms, Length(FPrograms) + 1);
  FPrograms[Length(FPrograms) - 1] := Item;
  UpdatePrograms(False);
end;

function TCustomAmbientOcclusion.StartRecording(const ViewProjection: TMatrix4x4;
  Width, Height: Integer): Boolean;
begin
  FRecording := FEnabled;
  Result := FRecording;
  if not Result then
    Exit;
  FViewProjection := ViewProjection;
  FScreenWidth := Max(Width, 1);
  FScreenHeight := Max(Height, 1);
  if FHalfSize then
    Resize((FScreenWidth + 1) div 2, (FScreenHeight + 1) div 2)
  else
    Resize(FScreenWidth, FScreenHeight);
  FPriorFrame := 0;
  glGetIntegerv(GL_FRAMEBUFFER_BINDING, @FPriorFrame);
  FPriorDepthTest := glIsEnabled(GL_DEPTH_TEST) <> 0;
  glGetFloatv(GL_COLOR_CLEAR_VALUE, @FPriorClear[0]);
  glBindFramebuffer(GL_FRAMEBUFFER, FNormalFrame);
  Ctx.PushViewport(0, 0, FMapWidth, FMapHeight);
  glEnable(GL_DEPTH_TEST);
  { Empty pixels face up and are as far as can be }
  glClearColor(0.5, 1, 0.5, 1);
  glClear(GL_COLOR_BUFFER_BIT or GL_DEPTH_BUFFER_BIT);
  FNormalProgram.Push;
end;

procedure TCustomAmbientOcclusion.SetModel(const Model: TMatrix4x4);
begin
  Ctx.SetUniform(FMvpLocation, FViewProjection * Model);
  Ctx.SetUniform(FModelLocation, Model);
end;

{ The occlusion is worked out into the first map, blurred across into the
  second, and blurred down back into the first. A unit at a distance of one
  unit covers projScale pixels of the maps. }

procedure TCustomAmbientOcclusion.StopRecording;
var
  Inverse, M: TMatrix4x4;
  Scale, Across, Down, Zero, SizeX, SizeY: Float;
begin
  if not FRecording then
    Exit;
  FNormalProgram.Pop;
  glDisable(GL_DEPTH_TEST);
  Inverse := FViewProjection;
  Inverse.Invert;
  M := FViewProjection;
  Scale := FMapHeight / 2 * Sqrt(Sqr(M.M[0, 1]) + Sqr(M.M[1, 1]) + Sqr(M.M[2, 1]));
  FFar := 1 / (Inverse.M[2, 3] + Inverse.M[3, 3]);
  SizeX := FMapWidth;
  SizeY := FMapHeight;
  Across := 1 / FMapWidth;
  Down := 1 / FMapHeight;
  Zero := 0;
  glBindFramebuffer(GL_FRAMEBUFFER, FFrames[0]);
  FOcclusionProgram.Push;
  Ctx.SetUniform(FInverseLocation, Inverse);
  Ctx.SetUniform(FFarLocation, FFar);
  Ctx.SetUniform(FProjScaleLocation, Scale);
  Ctx.SetUniform(FRadiusLocation, FRadius);
  Ctx.SetUniform(FStrengthLocation, FStrength);
  Ctx.SetUniform(FSizeLocation, SizeX, SizeY);
  Ctx.PushTexture(FDepthTexture, 0);
  Ctx.PushTexture(FNormalTexture, 1);
  FQuad.SetProgram(FOcclusionProgram.Handle);
  FQuad.Draw;
  Ctx.PopTexture;
  Ctx.PopTexture;
  FOcclusionProgram.Pop;
  FBlurProgram.Push;
  FQuad.SetProgram(FBlurProgram.Handle);
  glBindFramebuffer(GL_FRAMEBUFFER, FFrames[1]);
  Ctx.SetUniform(FAxisLocation, Across, Zero);
  Ctx.PushTexture(FTextures[0], 0);
  FQuad.Draw;
  Ctx.PopTexture;
  glBindFramebuffer(GL_FRAMEBUFFER, FFrames[0]);
  Ctx.SetUniform(FAxisLocation, Zero, Down);
  Ctx.PushTexture(FTextures[1], 0);
  FQuad.Draw;
  Ctx.PopTexture;
  FBlurProgram.Pop;
  Ctx.PopViewport;
  glBindFramebuffer(GL_FRAMEBUFFER, FPriorFrame);
  if FPriorDepthTest then
    glEnable(GL_DEPTH_TEST);
  glClearColor(FPriorClear[0], FPriorClear[1], FPriorClear[2], FPriorClear[3]);
  FRecording := False;
  FMade := True;
end;

procedure TCustomAmbientOcclusion.Bind;
begin
  if FBound or not (FEnabled and FMade) then
    Exit;
  Ctx.PushTexture(FTextures[0], FSlot);
  UpdatePrograms(True);
  FBound := True;
end;

procedure TCustomAmbientOcclusion.Unbind;
begin
  if not FBound then
    Exit;
  Ctx.PopTexture;
  UpdatePrograms(False);
  FBound := False;
end;

end.
