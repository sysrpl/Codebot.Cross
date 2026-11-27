{ <include docs/codebot.geometry.primitives.txt> }
unit Codebot.Geometry.Primitives;

{$i render.inc}

interface

{ Codebot.Geometry.Primitives makes lit color vertex buffers holding the
  triangles of solid shapes, such as boxes, spheres, cylinders, rounded
  cylinders, tubes, tori, pills, cones, pyramids, and gears, in one color.

  Every shape is centered on the origin and stands along the y axis, and
  sizes are given as halves and radii, such as the half extents of a box and
  the half height of a cylinder. Triangles are counter-clockwise when seen
  from outside, which is the front the render context draws.

  Round surfaces, such as spheres, the sides of cylinders and cones, and
  pills, are smooth. Each vertex has the normal of the true surface at its
  point, which is shared by the triangles meeting there, so they are shaded
  as one curved surface. Flat faces, such as the sides of a box or a pyramid
  and the caps of a cylinder, give each corner the normal of the face, so
  their edges stay sharp.

  Slices is the number of facets around the y axis, Stacks or CapStacks the
  number of facets from the side up over a round end, and Sides the number of
  facets around the ring of a torus. More facets look
  smoother and cost more triangles.

  Each function returns a new buffer filled with vertTriangles, which the
  caller frees. Buffers are created while the render context is current. }

uses
  Math,
  Codebot.System,
  Codebot.Geometry,
  Codebot.Render.Buffers;

const
  { The number of facets around the y axis of round shapes when none is
    given }
  DefaultSlices = 24;
  { The number of facets from pole to pole of a sphere when none is given }
  DefaultStacks = 16;
  { The number of facets from the side to the tip of each round end of a
    pill when none is given }
  DefaultCapStacks = 8;
  { The number of facets around the ring of a torus when none is given }
  DefaultSides = 12;
  { The number of facets of each rounded edge of a rounded box when none is
    given }
  DefaultCornerSlices = 8;
  { The number of facets across each rounded over edge of a rounded
    cylinder when none is given, few, as a small round over is hardly seen }
  DefaultRoundSteps = 3;

type
  { TBoxAxis is the axis the rounded edges of a rounded box run along }
  TBoxAxis = (axisX, axisY, axisZ);

{ A box from half of its width, height, and depth }
function GenBox(const HalfExtents, Color: TVec3): TLitColorVertexBuffer;

{ A box from half of its width, height, and depth, whose four edges along
  Axis are rounded, each by its own radius. Across the axis the corners are
  found by two other axes, called U and V: X and Y for axisZ, X and Z for
  axisY, and Z and Y for axisX. Radii.X rounds the corner at -U and -V,
  Radii.Y at +U and -V, Radii.Z at +U and +V, and Radii.W at -U and +V. A
  radius of 0 leaves its edge sharp, and a radius is never more than the
  smaller of the half sizes across the axis. The rounded edges are smooth
  and the two ends flat. Slices are the facets of each rounded edge. }
function GenRoundedBox(const HalfExtents: TVec3; const Radii: TVec4;
  Axis: TBoxAxis; const Color: TVec3;
  Slices: Integer = DefaultCornerSlices): TLitColorVertexBuffer;

{ A flat rectangle facing up at a height of 0, from half its width and depth.
  It has no back, so it is seen only from above. }
function GenPlane(HalfWidth, HalfDepth: Float; const Color: TVec3): TLitColorVertexBuffer;

{ A smooth sphere. Slices are the facets around it and Stacks the facets from
  its bottom to its top. }
function GenSphere(Radius: Float; const Color: TVec3;
  Slices: Integer = DefaultSlices; Stacks: Integer = DefaultStacks): TLitColorVertexBuffer;

{ A cylinder with a smooth side and flat caps, from half its height and its
  radius }
function GenCylinder(HalfHeight, Radius: Float; const Color: TVec3;
  Slices: Integer = DefaultSlices): TLitColorVertexBuffer;

{ A cylinder with a different radius at its top and bottom, with a smooth
  side and flat caps. A radius of 0 makes a point with no cap. }
function GenTaperedCylinder(HalfHeight, TopRadius, BottomRadius: Float; const Color: TVec3;
  Slices: Integer = DefaultSlices): TLitColorVertexBuffer;

{ A cone with a smooth side and a flat base, from half its height and the
  radius of its base, with its point at the top }
function GenCone(HalfHeight, Radius: Float; const Color: TVec3;
  Slices: Integer = DefaultSlices): TLitColorVertexBuffer;

{ A tube, a cylinder with a round hole along its middle, from half its
  height and the radii of its outside and of its hole. Its outside and inside
  are smooth and its ends are flat rings. A short tube is a ring or washer. }
function GenTube(HalfHeight, OuterRadius, InnerRadius: Float; const Color: TVec3;
  Slices: Integer = DefaultSlices): TLitColorVertexBuffer;

{ A slice of a cylinder, like a slice of a pie, from half its height, its
  radius, and the part of the whole cylinder it is, from 0 to 1, so 1 / 8
  makes a slice of pizza and 1 makes the whole cylinder. The slice is
  centered on +X. Its curved side is smooth and its top, bottom,
  and the two faces where it was cut are flat. Slices are the facets a whole
  turn would have, so a slice has as many facets as its share of a turn. }
function GenCylinderSlice(HalfHeight, Radius, Part: Float; const Color: TVec3;
  Slices: Integer = DefaultSlices): TLitColorVertexBuffer;

{ A slice of a tube, like a slice of a pie with a bite taken from its point,
  from half its height, the radii of its outside and of its hole, and the
  part of the whole tube it is, from 0 to 1, so 1 / 8 makes an eighth of the
  tube. The slice is centered on +X. Its outside and inside are smooth and its ends and the two
  faces where it was cut are flat. Slices are the facets a whole turn would
  have. }
function GenTubeSlice(HalfHeight, OuterRadius, InnerRadius, Part: Float; const Color: TVec3;
  Slices: Integer = DefaultSlices): TLitColorVertexBuffer;

{ A smooth torus, a ring with a round cross section lying flat around the y
  axis, from the distance of the middle of the ring from the axis and the
  radius of the ring. Slices are the facets around the y axis and Sides the
  facets around the ring itself. }
function GenTorus(Radius, RingRadius: Float; const Color: TVec3;
  Slices: Integer = DefaultSlices; Sides: Integer = DefaultSides): TLitColorVertexBuffer;

{ A smooth pill, a cylinder with a half sphere on each end, from half the
  height of its straight middle and its radius. Its whole height is twice
  HalfHeight plus twice Radius. CapStacks are the facets from the side to the
  tip of each end. }
function GenPill(HalfHeight, Radius: Float; const Color: TVec3;
  Slices: Integer = DefaultSlices; CapStacks: Integer = DefaultCapStacks): TLitColorVertexBuffer;

{ A cylinder with flat ends whose edges are rounded over, from half its
  height, its radius, and the radius of the round over, from 0 for sharp
  edges up to the radius, which rounds each end into a half sphere as a
  pill, and no more than half the height. Its side, round overs, and ends
  are smooth into one another. Slices are the facets around it and
  RoundSteps the facets across each round over, 1 making a bevel. }
function GenRoundedCylinder(HalfHeight, Radius, RoundOver: Float; const Color: TVec3;
  Slices: Integer = DefaultSlices; RoundSteps: Integer = DefaultRoundSteps): TLitColorVertexBuffer;

{ A smooth pill with a sphere of one radius at its top and of another at its
  bottom, their centers HalfHeight above and below the origin, joined by a
  cone touching both. The difference of the radii must be less than twice
  HalfHeight. }
function GenTaperedPill(HalfHeight, TopRadius, BottomRadius: Float; const Color: TVec3;
  Slices: Integer = DefaultSlices; CapStacks: Integer = DefaultCapStacks): TLitColorVertexBuffer;

{ A pyramid with a rectangular base, from half the width and depth of its
  base in X and Z and half its height in Y, with its point at the top }
function GenPyramid(const HalfExtents, Color: TVec3): TLitColorVertexBuffer;

{ A pyramid with a base of three equal sides, from half its height and the
  distance of the corners of its base from its middle, with its point at the
  top and one corner of its base along +X }
function GenTriangularPyramid(HalfHeight, Radius: Float; const Color: TVec3): TLitColorVertexBuffer;

{ A gear with flat faces, from half its thickness, its inner radius where
  its teeth start, its outer radius at the tips of its teeth, and its number
  of teeth. Each tooth is half as wide as the space from one tooth to the
  next at its root and a fifth as wide at its tip. HoleRadius makes a round
  hole along its middle with a smooth side, and Phase is the angle in radians
  of the first tooth around the y axis, where 0 points along +X.

  Two gears mesh when their teeth are the same size and their pitch circles
  touch. Teeth are the same size when the gears have the same module, which
  is twice the radius of the pitch circle divided by the number of teeth.
  For a gear which meshes, the outer radius is usually the pitch radius plus
  a module, and the inner radius the pitch radius less 1.25 modules. }
function GenGear(HalfHeight, InnerRadius, OuterRadius: Float; Teeth: Integer;
  const Color: TVec3; HoleRadius: Float = 0; Phase: Float = 0): TLitColorVertexBuffer;

{ A rack, a box with a row of teeth along X on its top, from half the width,
  height, and depth of the box, its number of teeth, their module, and the
  height of its pitch line above the middle of the box, where the teeth meet
  the teeth of a gear. The roots of the teeth are on the top of the box and
  their tips a module above the pitch line, so the pitch line is usually
  1.25 modules above the top. The teeth are Pi times Module apart and
  centered along X, then moved along X by Phase. }
function GenRack(const HalfExtents: TVec3; Teeth: Integer; Module, PitchLine: Float;
  const Color: TVec3; Phase: Float = 0): TLitColorVertexBuffer;

implementation

{ TBuilder collects the triangles of a shape and then fills a buffer with
  them in one color }

type
  TBuilder = record
  private
    Verts: TArray<TLitColorVertex>;
    Count: Integer;
    Color: TVec3;
    procedure AddVertex(const V, N: TVec3);
  public
    { Start a shape of a color }
    procedure Init(const AColor: TVec3);
    { Add a triangle with a normal at each corner, turned so it is
      counter-clockwise when seen from the side its normals point to.
      Triangles with no area are left out. }
    procedure Smooth(const A, NA, B, NB, C, NC: TVec3);
    { Add a flat triangle facing the side Outward points to }
    procedure Flat(const A, B, C, Outward: TVec3);
    { Add a flat quad facing the side Outward points to, with its corners in
      order around it }
    procedure FlatQuad(const A, B, C, D, Outward: TVec3);
    { Fill a new buffer with the triangles }
    function Buffer: TLitColorVertexBuffer;
  end;

procedure TBuilder.Init(const AColor: TVec3);
begin
  Verts := nil;
  Count := 0;
  Color := AColor;
end;

procedure TBuilder.AddVertex(const V, N: TVec3);
begin
  if Count = Length(Verts) then
    SetLength(Verts, Max(64, Count * 2));
  Verts[Count].Vertex := V;
  Verts[Count].Color := Color;
  Verts[Count].Normal := N;
  Inc(Count);
end;

procedure TBuilder.Smooth(const A, NA, B, NB, C, NC: TVec3);
var
  Face: TVec3;
begin
  Face := (B - A).Cross(C - A);
  if Face.Dot(Face) < 1e-20 then
    Exit;
  AddVertex(A, NA);
  if Face.Dot(NA + NB + NC) < 0 then
  begin
    AddVertex(C, NC);
    AddVertex(B, NB);
  end
  else
  begin
    AddVertex(B, NB);
    AddVertex(C, NC);
  end;
end;

procedure TBuilder.Flat(const A, B, C, Outward: TVec3);
var
  Face: TVec3;
begin
  Face := (B - A).Cross(C - A);
  if Face.Dot(Face) < 1e-20 then
    Exit;
  Face.Normalize;
  if Face.Dot(Outward) < 0 then
    Face := -Face;
  Smooth(A, Face, B, Face, C, Face);
end;

procedure TBuilder.FlatQuad(const A, B, C, D, Outward: TVec3);
begin
  Flat(A, B, C, Outward);
  Flat(A, C, D, Outward);
end;

function TBuilder.Buffer: TLitColorVertexBuffer;
var
  I: Integer;
begin
  Result := TLitColorVertexBuffer.Create;
  Result.BeginBuffer(vertTriangles, Count);
  for I := 0 to Count - 1 do
    Result.Add(Verts[I]);
  Result.EndBuffer;
end;

const
  { Normals are blended across each triangle, and the two triangles of a facet
    which is wider at one end than the other blend them unevenly, which shows
    as a stripe along each facet. The more the width changes from one end of a
    facet to the other the stronger the stripe, so a straight side whose radius
    changes is cut into this number of rings, keeping the ends of most facets
    close in width. }
  SideRings = 16;

{ Round shapes are made by turning a profile around the y axis. A profile
  point is a radius from the axis and a height, with the normal of the
  surface there given as its part away from the axis and its part along y.
  Consecutive points of a profile are joined by smooth facets, so a sharp
  edge, such as where the side of a cylinder meets its cap, is made by
  turning separate profiles which meet there. }

type
  TProfilePoint = record
    Radius, Y, NormalOut, NormalY: Float;
  end;

  TProfile = TArray<TProfilePoint>;

function ProfilePoint(Radius, Y, NormalOut, NormalY: Float): TProfilePoint;
var
  D: Float;
begin
  Result.Radius := Radius;
  Result.Y := Y;
  D := Sqrt(NormalOut * NormalOut + NormalY * NormalY);
  if D > 0 then
  begin
    NormalOut := NormalOut / D;
    NormalY := NormalY / D;
  end;
  Result.NormalOut := NormalOut;
  Result.NormalY := NormalY;
end;

{ The position and normal of a profile point turned by an angle around the
  y axis }

procedure Turn(const P: TProfilePoint; Angle: Float; out V, N: TVec3);
var
  C, S: Float;
begin
  C := Cos(Angle);
  S := Sin(Angle);
  V := Vec3(P.Radius * C, P.Y, P.Radius * S);
  N := Vec3(P.NormalOut * C, P.NormalY, P.NormalOut * S);
end;

{ Turn a profile around the y axis in a number of slices, through Sweep
  radians from the angle Start, or a whole turn with Lathe. A point on the
  axis, such as the pole of a sphere or the point of a cone, is one corner
  of a triangle in each slice, given the normal of the middle of the slice
  so the facets around it are shaded smoothly. }

procedure LatheArc(var B: TBuilder; const Profile: TProfile; Slices: Integer;
  Start, Sweep: Float);
var
  I, J: Integer;
  P, Q: TProfilePoint;
  A0, A1, AM: Float;
  V0, N0, V1, N1, V2, N2, V3, N3, VM, NM: TVec3;
begin
  for I := 0 to Length(Profile) - 2 do
  begin
    P := Profile[I];
    Q := Profile[I + 1];
    for J := 0 to Slices - 1 do
    begin
      A0 := Start + Sweep * J / Slices;
      A1 := Start + Sweep * (J + 1) / Slices;
      AM := (A0 + A1) / 2;
      Turn(P, A0, V0, N0);
      Turn(P, A1, V1, N1);
      Turn(Q, A1, V2, N2);
      Turn(Q, A0, V3, N3);
      if P.Radius = 0 then
      begin
        Turn(P, AM, VM, NM);
        B.Smooth(VM, NM, V2, N2, V3, N3);
      end
      else if Q.Radius = 0 then
      begin
        Turn(Q, AM, VM, NM);
        B.Smooth(V0, N0, V1, N1, VM, NM);
      end
      else
      begin
        B.Smooth(V0, N0, V1, N1, V2, N2);
        B.Smooth(V0, N0, V2, N2, V3, N3);
      end;
    end;
  end;
end;

procedure Lathe(var B: TBuilder; const Profile: TProfile; Slices: Integer);
begin
  LatheArc(B, Profile, Slices, 0, 2 * Pi);
end;

{ A flat disc at a height facing up or down, turned from its rim to its
  middle }

procedure Disc(var B: TBuilder; Radius, Y, Facing: Float; Slices: Integer);
var
  Profile: TProfile;
begin
  if Radius <= 0 then
    Exit;
  Profile := nil;
  SetLength(Profile, 2);
  Profile[0] := ProfilePoint(Radius, Y, 0, Facing);
  Profile[1] := ProfilePoint(0, Y, 0, Facing);
  Lathe(B, Profile, Slices);
end;

{ Add the profile points of an arc of a sphere centered at a height on the
  axis, from one latitude to another in radians, in a number of steps. The
  points at the poles are placed exactly on the axis. }

procedure AddArc(var Profile: TProfile; Radius, CenterY, Lat0, Lat1: Float; Steps: Integer);
var
  I, K: Integer;
  Lat, C, S: Float;
begin
  K := Length(Profile);
  SetLength(Profile, K + Steps + 1);
  for I := 0 to Steps do
  begin
    Lat := Lat0 + (Lat1 - Lat0) * I / Steps;
    C := Cos(Lat);
    S := Sin(Lat);
    if Abs(Lat) >= Pi / 2 - 1e-6 then
    begin
      C := 0;
      S := Sign(Lat);
    end;
    Profile[K] := ProfilePoint(Radius * C, CenterY + Radius * S, C, S);
    Inc(K);
  end;
end;

function GenBox(const HalfExtents, Color: TVec3): TLitColorVertexBuffer;
var
  B: TBuilder;
  C: array[0..7] of TVec3;
  H: TVec3;
begin
  H := HalfExtents;
  C[0] := Vec3(-H.X, -H.Y, -H.Z);
  C[1] := Vec3( H.X, -H.Y, -H.Z);
  C[2] := Vec3( H.X,  H.Y, -H.Z);
  C[3] := Vec3(-H.X,  H.Y, -H.Z);
  C[4] := Vec3(-H.X, -H.Y,  H.Z);
  C[5] := Vec3( H.X, -H.Y,  H.Z);
  C[6] := Vec3( H.X,  H.Y,  H.Z);
  C[7] := Vec3(-H.X,  H.Y,  H.Z);
  B.Init(Color);
  B.FlatQuad(C[4], C[5], C[6], C[7], Vec3(0, 0, 1));
  B.FlatQuad(C[1], C[0], C[3], C[2], Vec3(0, 0, -1));
  B.FlatQuad(C[0], C[4], C[7], C[3], Vec3(-1, 0, 0));
  B.FlatQuad(C[5], C[1], C[2], C[6], Vec3(1, 0, 0));
  B.FlatQuad(C[7], C[6], C[2], C[3], Vec3(0, 1, 0));
  B.FlatQuad(C[0], C[1], C[5], C[4], Vec3(0, -1, 0));
  Result := B.Buffer;
end;

{ A point of a rounded box given as U and V across its axis and W along it,
  placed in the space of the box }

function AxisPoint(Axis: TBoxAxis; U, V, W: Float): TVec3;
begin
  case Axis of
    axisX: Result := Vec3(W, V, U);
    axisY: Result := Vec3(U, W, V);
  else
    Result := Vec3(U, V, W);
  end;
end;

{ The outline across the axis goes around the corners in the order of
  Radii, each corner an arc about its middle through a quarter turn, the
  first from pointing to -U to pointing to -V. A sharp corner is one point.
  The straight run after each corner faces the way the end of its arc
  points. Each end is a fan from the middle of the outline, which is always
  convex. Since no radius is more than the smaller half size, two corners
  on one side never overlap. }

function GenRoundedBox(const HalfExtents: TVec3; const Radii: TVec4;
  Axis: TBoxAxis; const Color: TVec3;
  Slices: Integer = DefaultCornerSlices): TLitColorVertexBuffer;
const
  Signs: array[0..3, 0..1] of Float = ((-1, -1), (1, -1), (1, 1), (-1, 1));
var
  B: TBuilder;
  R: array[0..3] of Float;
  CU, CV: array[0..3] of Float;
  PU, PV: TArray<Float>;
  HU, HV, HW, Least, A0, A1, U0, V0, U1, V1: Float;
  N0, N1, Side: TVec3;
  Count, Next, I, J: Integer;
begin
  Slices := Max(Slices, 1);
  case Axis of
    axisX:
      begin
        HU := HalfExtents.Z;
        HV := HalfExtents.Y;
        HW := HalfExtents.X;
      end;
    axisY:
      begin
        HU := HalfExtents.X;
        HV := HalfExtents.Z;
        HW := HalfExtents.Y;
      end;
  else
    HU := HalfExtents.X;
    HV := HalfExtents.Y;
    HW := HalfExtents.Z;
  end;
  Least := Min(HU, HV);
  R[0] := EnsureRange(Radii.X, 0, Least);
  R[1] := EnsureRange(Radii.Y, 0, Least);
  R[2] := EnsureRange(Radii.Z, 0, Least);
  R[3] := EnsureRange(Radii.W, 0, Least);
  for I := 0 to 3 do
  begin
    CU[I] := Signs[I, 0] * (HU - R[I]);
    CV[I] := Signs[I, 1] * (HV - R[I]);
  end;
  B.Init(Color);
  PU := nil;
  PV := nil;
  Count := 0;
  for I := 0 to 3 do
  begin
    A0 := Pi + I * Pi / 2;
    if R[I] > 0 then
    begin
      SetLength(PU, Count + Slices + 1);
      SetLength(PV, Count + Slices + 1);
      for J := 0 to Slices do
      begin
        A1 := A0 + (Pi / 2) * J / Slices;
        PU[Count] := CU[I] + R[I] * Cos(A1);
        PV[Count] := CV[I] + R[I] * Sin(A1);
        Inc(Count);
      end;
      for J := 0 to Slices - 1 do
      begin
        A1 := A0 + (Pi / 2) * J / Slices;
        U0 := CU[I] + R[I] * Cos(A1);
        V0 := CV[I] + R[I] * Sin(A1);
        N0 := AxisPoint(Axis, Cos(A1), Sin(A1), 0);
        A1 := A0 + (Pi / 2) * (J + 1) / Slices;
        U1 := CU[I] + R[I] * Cos(A1);
        V1 := CV[I] + R[I] * Sin(A1);
        N1 := AxisPoint(Axis, Cos(A1), Sin(A1), 0);
        B.Smooth(AxisPoint(Axis, U0, V0, -HW), N0, AxisPoint(Axis, U1, V1, -HW), N1,
          AxisPoint(Axis, U1, V1, HW), N1);
        B.Smooth(AxisPoint(Axis, U0, V0, -HW), N0, AxisPoint(Axis, U1, V1, HW), N1,
          AxisPoint(Axis, U0, V0, HW), N0);
      end;
    end
    else
    begin
      SetLength(PU, Count + 1);
      SetLength(PV, Count + 1);
      PU[Count] := CU[I];
      PV[Count] := CV[I];
      Inc(Count);
    end;
    { The straight run from the end of this corner to the start of the next }
    A1 := A0 + Pi / 2;
    Next := (I + 1) mod 4;
    U0 := CU[I] + R[I] * Cos(A1);
    V0 := CV[I] + R[I] * Sin(A1);
    U1 := CU[Next] + R[Next] * Cos(A1);
    V1 := CV[Next] + R[Next] * Sin(A1);
    Side := AxisPoint(Axis, Cos(A1), Sin(A1), 0);
    B.FlatQuad(AxisPoint(Axis, U0, V0, -HW), AxisPoint(Axis, U1, V1, -HW),
      AxisPoint(Axis, U1, V1, HW), AxisPoint(Axis, U0, V0, HW), Side);
  end;
  for I := 0 to Count - 1 do
  begin
    Next := (I + 1) mod Count;
    B.Flat(AxisPoint(Axis, 0, 0, HW), AxisPoint(Axis, PU[I], PV[I], HW),
      AxisPoint(Axis, PU[Next], PV[Next], HW), AxisPoint(Axis, 0, 0, 1));
    B.Flat(AxisPoint(Axis, 0, 0, -HW), AxisPoint(Axis, PU[I], PV[I], -HW),
      AxisPoint(Axis, PU[Next], PV[Next], -HW), AxisPoint(Axis, 0, 0, -1));
  end;
  Result := B.Buffer;
end;

function GenPlane(HalfWidth, HalfDepth: Float; const Color: TVec3): TLitColorVertexBuffer;
var
  B: TBuilder;
begin
  B.Init(Color);
  B.FlatQuad(Vec3(-HalfWidth, 0, -HalfDepth), Vec3(-HalfWidth, 0, HalfDepth),
    Vec3(HalfWidth, 0, HalfDepth), Vec3(HalfWidth, 0, -HalfDepth), Vec3(0, 1, 0));
  Result := B.Buffer;
end;

function GenSphere(Radius: Float; const Color: TVec3; Slices: Integer = DefaultSlices;
  Stacks: Integer = DefaultStacks): TLitColorVertexBuffer;
var
  B: TBuilder;
  Profile: TProfile;
begin
  Slices := Max(Slices, 3);
  Stacks := Max(Stacks, 2);
  Profile := nil;
  AddArc(Profile, Radius, 0, -Pi / 2, Pi / 2, Stacks);
  B.Init(Color);
  Lathe(B, Profile, Slices);
  Result := B.Buffer;
end;

function GenTaperedCylinder(HalfHeight, TopRadius, BottomRadius: Float; const Color: TVec3;
  Slices: Integer = DefaultSlices): TLitColorVertexBuffer;
var
  B: TBuilder;
  Side: TProfile;
  Out, Up: Float;
  I, Rings: Integer;

  { The point of the side a part of the way from the bottom to the top }
  function SidePoint(Part: Float): TProfilePoint;
  begin
    Result := ProfilePoint(BottomRadius + (TopRadius - BottomRadius) * Part,
      HalfHeight * (2 * Part - 1), Out, Up);
  end;

begin
  Slices := Max(Slices, 3);
  { The side runs from the bottom rim to the top rim, and its normal is that
    direction turned a quarter turn outward }
  Out := 2 * HalfHeight;
  Up := BottomRadius - TopRadius;
  { A side whose radius changes is cut into rings so it shows no stripes.
    Only the thin row of facets meeting at a point, if there is one, is left
    uneven. }
  if TopRadius = BottomRadius then
    Rings := 1
  else
    Rings := SideRings;
  Side := nil;
  SetLength(Side, Rings + 1);
  for I := 0 to Rings do
    Side[I] := SidePoint(I / Rings);
  B.Init(Color);
  Lathe(B, Side, Slices);
  Disc(B, TopRadius, HalfHeight, 1, Slices);
  Disc(B, BottomRadius, -HalfHeight, -1, Slices);
  Result := B.Buffer;
end;

function GenCylinder(HalfHeight, Radius: Float; const Color: TVec3;
  Slices: Integer = DefaultSlices): TLitColorVertexBuffer;
begin
  Result := GenTaperedCylinder(HalfHeight, Radius, Radius, Color, Slices);
end;

function GenCone(HalfHeight, Radius: Float; const Color: TVec3;
  Slices: Integer = DefaultSlices): TLitColorVertexBuffer;
begin
  Result := GenTaperedCylinder(HalfHeight, 0, Radius, Color, Slices);
end;

{ A tube, or a cylinder when InnerRadius is 0, through Sweep radians from the
  angle Start. When it is less than a whole turn the two faces where it was
  cut are closed with flat quads from the hole, or the axis, to the outside. }

procedure TubeArc(var B: TBuilder; HalfHeight, OuterRadius, InnerRadius, Start, Sweep: Float;
  Slices: Integer);
var
  Profile: TProfile;
  A0, A1: Float;

  { A point on the face cut at an angle }
  function At(Radius, Y, Angle: Float): TVec3;
  begin
    Result := Vec3(Radius * Cos(Angle), Y, Radius * Sin(Angle));
  end;

begin
  Profile := nil;
  SetLength(Profile, 2);
  { The outside faces away from the axis and the inside toward it }
  Profile[0] := ProfilePoint(OuterRadius, -HalfHeight, 1, 0);
  Profile[1] := ProfilePoint(OuterRadius, HalfHeight, 1, 0);
  LatheArc(B, Profile, Slices, Start, Sweep);
  if InnerRadius > 0 then
  begin
    Profile[0] := ProfilePoint(InnerRadius, -HalfHeight, -1, 0);
    Profile[1] := ProfilePoint(InnerRadius, HalfHeight, -1, 0);
    LatheArc(B, Profile, Slices, Start, Sweep);
  end;
  { The ends are flat rings from the outside to the hole, or flat discs when
    there is no hole }
  Profile[0] := ProfilePoint(OuterRadius, HalfHeight, 0, 1);
  Profile[1] := ProfilePoint(InnerRadius, HalfHeight, 0, 1);
  LatheArc(B, Profile, Slices, Start, Sweep);
  Profile[0] := ProfilePoint(OuterRadius, -HalfHeight, 0, -1);
  Profile[1] := ProfilePoint(InnerRadius, -HalfHeight, 0, -1);
  LatheArc(B, Profile, Slices, Start, Sweep);
  if Sweep >= 2 * Pi - 1e-4 then
    Exit;
  { The face cut at the start faces back along the turn and the face cut at
    the end faces forward along it }
  A0 := Start;
  A1 := Start + Sweep;
  B.FlatQuad(At(InnerRadius, -HalfHeight, A0), At(OuterRadius, -HalfHeight, A0),
    At(OuterRadius, HalfHeight, A0), At(InnerRadius, HalfHeight, A0),
    Vec3(Sin(A0), 0, -Cos(A0)));
  B.FlatQuad(At(InnerRadius, -HalfHeight, A1), At(OuterRadius, -HalfHeight, A1),
    At(OuterRadius, HalfHeight, A1), At(InnerRadius, HalfHeight, A1),
    Vec3(-Sin(A1), 0, Cos(A1)));
end;

function GenTube(HalfHeight, OuterRadius, InnerRadius: Float; const Color: TVec3;
  Slices: Integer = DefaultSlices): TLitColorVertexBuffer;
var
  B: TBuilder;
begin
  B.Init(Color);
  TubeArc(B, HalfHeight, OuterRadius, Max(InnerRadius, 0), 0, 2 * Pi, Max(Slices, 3));
  Result := B.Buffer;
end;

function GenTubeSlice(HalfHeight, OuterRadius, InnerRadius, Part: Float; const Color: TVec3;
  Slices: Integer = DefaultSlices): TLitColorVertexBuffer;
var
  B: TBuilder;
  Angle: Float;
begin
  Part := EnsureRange(Part, 0, 1);
  Angle := 2 * Pi * Part;
  { A slice has its share of the facets of a whole turn, and at least one }
  Slices := Max(Math.Ceil(Max(Slices, 3) * Part), 1);
  B.Init(Color);
  if Part > 0 then
    TubeArc(B, HalfHeight, OuterRadius, Max(InnerRadius, 0), -Angle / 2, Angle, Slices);
  Result := B.Buffer;
end;

function GenCylinderSlice(HalfHeight, Radius, Part: Float; const Color: TVec3;
  Slices: Integer = DefaultSlices): TLitColorVertexBuffer;
begin
  Result := GenTubeSlice(HalfHeight, Radius, 0, Part, Color, Slices);
end;

function GenTorus(Radius, RingRadius: Float; const Color: TVec3;
  Slices: Integer = DefaultSlices; Sides: Integer = DefaultSides): TLitColorVertexBuffer;
var
  B: TBuilder;
  Profile: TProfile;
  I: Integer;
  A, C, S: Float;
begin
  Slices := Max(Slices, 3);
  Sides := Max(Sides, 3);
  { The profile is a circle around the middle of the ring, closed by
    repeating its first point }
  Profile := nil;
  SetLength(Profile, Sides + 1);
  for I := 0 to Sides do
  begin
    A := 2 * Pi * (I mod Sides) / Sides;
    C := Cos(A);
    S := Sin(A);
    Profile[I] := ProfilePoint(Radius + RingRadius * C, RingRadius * S, C, S);
  end;
  B.Init(Color);
  Lathe(B, Profile, Slices);
  Result := B.Buffer;
end;

function GenTaperedPill(HalfHeight, TopRadius, BottomRadius: Float; const Color: TVec3;
  Slices: Integer = DefaultSlices; CapStacks: Integer = DefaultCapStacks): TLitColorVertexBuffer;
var
  B: TBuilder;
  Profile, Top: TProfile;
  Tangent: Float;
  P, Q: TProfilePoint;
  I, K: Integer;
begin
  Slices := Max(Slices, 3);
  CapStacks := Max(CapStacks, 1);
  { The cone between the spheres touches both at the same latitude, whose
    sine is the difference of the radii over the distance between the
    centers. The bottom sphere is drawn below that latitude and the top
    sphere above it, and the cone joins them with no edge. }
  if HalfHeight > 0 then
    Tangent := ArcSin(EnsureRange((BottomRadius - TopRadius) / (2 * HalfHeight), -1, 1))
  else
    Tangent := 0;
  Profile := nil;
  Top := nil;
  AddArc(Profile, BottomRadius, -HalfHeight, -Pi / 2, Tangent, CapStacks);
  AddArc(Top, TopRadius, HalfHeight, Tangent, Pi / 2, CapStacks);
  { The cone between the spheres is cut into rings when its radius changes
    so it shows no stripes. Its normal is the same along its length. }
  if TopRadius <> BottomRadius then
  begin
    P := Profile[High(Profile)];
    Q := Top[0];
    K := Length(Profile);
    SetLength(Profile, K + SideRings - 1);
    for I := 1 to SideRings - 1 do
    begin
      Profile[K] := P;
      Profile[K].Radius := P.Radius + (Q.Radius - P.Radius) * I / SideRings;
      Profile[K].Y := P.Y + (Q.Y - P.Y) * I / SideRings;
      Inc(K);
    end;
  end;
  K := Length(Profile);
  SetLength(Profile, K + Length(Top));
  for I := 0 to High(Top) do
    Profile[K + I] := Top[I];
  B.Init(Color);
  Lathe(B, Profile, Slices);
  Result := B.Buffer;
end;

function GenPill(HalfHeight, Radius: Float; const Color: TVec3;
  Slices: Integer = DefaultSlices; CapStacks: Integer = DefaultCapStacks): TLitColorVertexBuffer;
begin
  Result := GenTaperedPill(HalfHeight, Radius, Radius, Color, Slices, CapStacks);
end;

{ The profile runs from the middle of the bottom out to where it rounds
  over, around the bottom round over, up the side, around the top round
  over, and in to the middle of the top, as one smooth profile, since the
  normals meet where each part ends. A part of no length, the flat of an end
  when the round over is the radius or the side when it is the half height,
  is left out. The ends of each round over are placed exactly, so a point on
  the axis is on it. }

function GenRoundedCylinder(HalfHeight, Radius, RoundOver: Float; const Color: TVec3;
  Slices: Integer = DefaultSlices; RoundSteps: Integer = DefaultRoundSteps): TLitColorVertexBuffer;
var
  B: TBuilder;
  Profile: TProfile;
  Inner, Bottom, Top: Float;
  I: Integer;

  procedure Add(const P: TProfilePoint);
  var
    K: Integer;
  begin
    K := Length(Profile);
    SetLength(Profile, K + 1);
    Profile[K] := P;
  end;

  { A point of a round over centered at a height, a part of the way from
    its start to its end, which turns a quarter turn from the angle Start }
  procedure AddRound(Middle, Start: Float; Step: Integer);
  var
    A, C, S: Float;
  begin
    A := Start + Pi / 2 * Step / RoundSteps;
    C := Cos(A);
    S := Sin(A);
    if (Step = 0) or (Step = RoundSteps) then
    begin
      C := Round(C);
      S := Round(S);
    end;
    Add(ProfilePoint(Inner + RoundOver * C, Middle + RoundOver * S, C, S));
  end;

begin
  Slices := Max(Slices, 3);
  RoundSteps := Max(RoundSteps, 1);
  RoundOver := EnsureRange(RoundOver, 0, Min(Radius, HalfHeight));
  if RoundOver <= 0 then
    Exit(GenCylinder(HalfHeight, Radius, Color, Slices));
  Inner := Radius - RoundOver;
  Bottom := -HalfHeight + RoundOver;
  Top := HalfHeight - RoundOver;
  Profile := nil;
  if Inner > 0 then
    Add(ProfilePoint(0, -HalfHeight, 0, -1));
  for I := 0 to RoundSteps do
    AddRound(Bottom, -Pi / 2, I);
  for I := 0 to RoundSteps do
    if (I > 0) or (Top > Bottom) then
      AddRound(Top, 0, I);
  if Inner > 0 then
    Add(ProfilePoint(0, HalfHeight, 0, 1));
  B.Init(Color);
  Lathe(B, Profile, Slices);
  Result := B.Buffer;
end;

{ A pyramid from the corners of its base, given in order around it at a
  height of -HalfHeight, and its point at +HalfHeight }

procedure Pyramid(var B: TBuilder; const Base: array of TVec3; HalfHeight: Float);
var
  Top, Middle: TVec3;
  I, J: Integer;
begin
  Top := Vec3(0, HalfHeight, 0);
  Middle := Vec3(0, -HalfHeight, 0);
  for I := 0 to High(Base) do
  begin
    J := (I + 1) mod Length(Base);
    { The origin is inside the pyramid, so each side faces away from it }
    B.Flat(Base[I], Base[J], Top, Base[I] + Base[J] + Top);
    B.Flat(Middle, Base[J], Base[I], Vec3(0, -1, 0));
  end;
end;

function GenPyramid(const HalfExtents, Color: TVec3): TLitColorVertexBuffer;
var
  B: TBuilder;
  H: TVec3;
begin
  H := HalfExtents;
  B.Init(Color);
  Pyramid(B, [Vec3(-H.X, -H.Y, -H.Z), Vec3(H.X, -H.Y, -H.Z), Vec3(H.X, -H.Y, H.Z),
    Vec3(-H.X, -H.Y, H.Z)], H.Y);
  Result := B.Buffer;
end;

function GenTriangularPyramid(HalfHeight, Radius: Float; const Color: TVec3): TLitColorVertexBuffer;
var
  B: TBuilder;
  Base: array[0..2] of TVec3;
  I: Integer;
begin
  for I := 0 to 2 do
    Base[I] := Vec3(Radius * Cos(2 * Pi * I / 3), -HalfHeight, Radius * Sin(2 * Pi * I / 3));
  B.Init(Color);
  Pyramid(B, Base, HalfHeight);
  Result := B.Buffer;
end;

function GenGear(HalfHeight, InnerRadius, OuterRadius: Float; Teeth: Integer;
  const Color: TVec3; HoleRadius: Float = 0; Phase: Float = 0): TLitColorVertexBuffer;
var
  B: TBuilder;
  Outline, Hole: TArray<TVec3>;
  Step, Center: Float;
  P0, P1, H0, H1, N0, N1, Out, Up, Down: TVec3;
  I, J, K: Integer;

  procedure Add(Radius, Angle: Float);
  begin
    Outline[K] := Vec3(Radius * Cos(Angle), 0, Radius * Sin(Angle));
    Hole[K] := Vec3(HoleRadius * Cos(Angle), 0, HoleRadius * Sin(Angle));
    Inc(K);
  end;

begin
  Teeth := Max(Teeth, 3);
  Step := 2 * Pi / Teeth;
  { The outline goes around by increasing angle, each tooth wider at its root
    than at its tip, and then the middle of the gap after it. The hole has a
    point at the angle of each point of the outline, so the faces of the ends
    join them in quads. }
  Outline := nil;
  Hole := nil;
  SetLength(Outline, Teeth * 5);
  SetLength(Hole, Teeth * 5);
  K := 0;
  for I := 0 to Teeth - 1 do
  begin
    Center := Phase + I * Step;
    Add(InnerRadius, Center - Step * 0.25);
    Add(OuterRadius, Center - Step * 0.1);
    Add(OuterRadius, Center + Step * 0.1);
    Add(InnerRadius, Center + Step * 0.25);
    Add(InnerRadius, Center + Step * 0.5);
  end;
  Up := Vec3(0, HalfHeight, 0);
  Down := Vec3(0, -HalfHeight, 0);
  B.Init(Color);
  for I := 0 to Length(Outline) - 1 do
  begin
    J := (I + 1) mod Length(Outline);
    P0 := Outline[I];
    P1 := Outline[J];
    H0 := Hole[I];
    H1 := Hole[J];
    { Along an outline going around by increasing angle the outside of an
      edge is the edge turned a quarter turn the same way }
    Out := Vec3(P1.Z - P0.Z, 0, P0.X - P1.X);
    B.FlatQuad(P0 + Down, P1 + Down, P1 + Up, P0 + Up, Out);
    { Without a hole the points of the hole are all the middle, and the quads
      of the ends lose a corner and become triangles }
    B.FlatQuad(H0 + Up, P0 + Up, P1 + Up, H1 + Up, Vec3(0, 1, 0));
    B.FlatQuad(H0 + Down, H1 + Down, P1 + Down, P0 + Down, Vec3(0, -1, 0));
    { The side of the hole is smooth and faces the axis }
    if HoleRadius > 0 then
    begin
      N0 := -H0 / HoleRadius;
      N1 := -H1 / HoleRadius;
      B.Smooth(H0 + Down, N0, H1 + Down, N1, H1 + Up, N1);
      B.Smooth(H0 + Down, N0, H1 + Up, N1, H0 + Up, N0);
    end;
  end;
  Result := B.Buffer;
end;

function GenRack(const HalfExtents: TVec3; Teeth: Integer; Module, PitchLine: Float;
  const Color: TVec3; Phase: Float = 0): TLitColorVertexBuffer;
var
  B: TBuilder;
  C: array[0..7] of TVec3;
  H, BL, BR, TR, TL, Front, Back: TVec3;
  Step, X, Base, Top: Float;
  I: Integer;
begin
  H := HalfExtents;
  C[0] := Vec3(-H.X, -H.Y, -H.Z);
  C[1] := Vec3( H.X, -H.Y, -H.Z);
  C[2] := Vec3( H.X,  H.Y, -H.Z);
  C[3] := Vec3(-H.X,  H.Y, -H.Z);
  C[4] := Vec3(-H.X, -H.Y,  H.Z);
  C[5] := Vec3( H.X, -H.Y,  H.Z);
  C[6] := Vec3( H.X,  H.Y,  H.Z);
  C[7] := Vec3(-H.X,  H.Y,  H.Z);
  B.Init(Color);
  B.FlatQuad(C[4], C[5], C[6], C[7], Vec3(0, 0, 1));
  B.FlatQuad(C[1], C[0], C[3], C[2], Vec3(0, 0, -1));
  B.FlatQuad(C[0], C[4], C[7], C[3], Vec3(-1, 0, 0));
  B.FlatQuad(C[5], C[1], C[2], C[6], Vec3(1, 0, 0));
  B.FlatQuad(C[7], C[6], C[2], C[3], Vec3(0, 1, 0));
  B.FlatQuad(C[0], C[1], C[5], C[4], Vec3(0, -1, 0));
  Step := Pi * Module;
  Base := H.Y;
  Top := PitchLine + Module;
  Front := Vec3(0, 0, H.Z);
  Back := Vec3(0, 0, -H.Z);
  for I := 0 to Teeth - 1 do
  begin
    X := Phase + (I - (Teeth - 1) / 2) * Step;
    BL := Vec3(X - Step * 0.25, Base, 0);
    BR := Vec3(X + Step * 0.25, Base, 0);
    TR := Vec3(X + Step * 0.1, Top, 0);
    TL := Vec3(X - Step * 0.1, Top, 0);
    B.FlatQuad(BL + Front, BR + Front, TR + Front, TL + Front, Vec3(0, 0, 1));
    B.FlatQuad(BL + Back, BR + Back, TR + Back, TL + Back, Vec3(0, 0, -1));
    B.FlatQuad(TL + Back, TR + Back, TR + Front, TL + Front, Vec3(0, 1, 0));
    { The sides face away from the tooth, each tilted up by its slope }
    B.FlatQuad(BL + Back, TL + Back, TL + Front, BL + Front, Vec3(BL.Y - TL.Y, TL.X - BL.X, 0));
    B.FlatQuad(TR + Back, BR + Back, BR + Front, TR + Front, Vec3(TR.Y - BR.Y, BR.X - TR.X, 0));
  end;
  Result := B.Buffer;
end;

end.
