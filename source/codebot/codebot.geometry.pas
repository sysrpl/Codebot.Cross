(********************************************************)
(*                                                      *)
(*  Codebot Pascal Library                              *)
(*  http://cross.codebot.org                            *)
(*  Modified March 2015                                 *)
(*                                                      *)
(********************************************************)

{ <include docs/codebot.geometry.txt> }
unit Codebot.Geometry;

{$i codebot.inc}

interface

uses
  SysUtils, Classes,
  Codebot.System,
  Codebot.Graphics.Types;

type
  { TVec1 is a one component vector }
  TVec1 = Float;
  {doc ignore}
  PVec1 = ^TVec1;
  {doc ignore}
  TVec1Array = TArray<TVec1>;

{ TVec2 is a two component vector
  See also
  <link Overview.Codebot.Geometry.TVec2, TVec2 members> }

  TVec2 = record
  public
    {doc off}
    class operator Implicit(const Value: TPoint): TVec2; inline;
    class operator Explicit(const Value: TVec2): TPoint; inline;
    class operator Implicit(const Value: TPointI): TVec2; inline;
    class operator Explicit(const Value: TVec2): TPointI; inline;
    class operator Implicit(const Value: TPointF): TVec2; inline;
    class operator Implicit(const Value: TVec2): TPointF; inline;
    class operator Negative(const A: TVec2): TVec2; inline;
    class operator Equal(const A, B: TVec2): Boolean; inline;
    class operator NotEqual(const A, B: TVec2): Boolean; inline;
    class operator Add(const A, B: TVec2): TVec2; inline;
    class operator Subtract(const A, B: TVec2): TVec2; inline;
    class operator Multiply(const A, B: TVec2): TVec2; overload; inline;
    class operator Multiply(const A: TVec2; B: Float): TVec2; overload; inline;
    class operator Divide(const A, B: TVec2): TVec2; overload; inline;
    class operator Divide(const A: TVec2; B: Float): TVec2; overload; inline;
    {doc on}
    { Returns true if both components match }
    function Equals(const Value: TVec2): Boolean; inline;
    { The angle in radians from the origin to this vector }
    function Angle: Float; overload;
    { The angle in radians from this vector to a point }
    function Angle(X, Y: Float): Float; overload;
    function Angle(const V: TVec2): Float; overload;
    { The length of the vector }
    function Distance: Float; overload;
    { The distance from this vector to a point }
    function Distance(X, Y: Float): Float; overload;
    function Distance(const V: TVec2): Float; overload;
    { Move this vector by an amount }
    procedure Offset(X, Y: Float); overload;
    procedure Offset(const V: TVec2); overload;
    { Return a copy of this vector moved by an amount }
    function Move(X, Y: Float): TVec2; overload;
    function Move(const V: TVec2): TVec2; overload;
    { Scale the vector to a length of 1 }
    procedure Normalize;
    { Return a copy of the vector scaled to a length of 1 }
    function Normal: TVec2;
    { Return the normal rotated 90 degrees }
    function Binormal: TVec2;
    { The point halfway between this vector and another }
    function Mid(const V: TVec2): TVec2;
    { The point a distance from this vector toward V }
    function Extend(const V: TVec2; Dist: Float): TVec2;
    { Rotate V around this vector by an angle in radians }
    function Rotate(const V: TVec2; Angle: Float): TVec2;
  public
    { Components accessible by several names }
    case Integer of
      0: (X, Y: Float);
      1: (S, T: Float);
      2: (Vec1: TVec1);
      3: (V: array[0..1] of Float);
  end;
  {doc ignore}
  PVec2 = ^TVec2;
  {doc ignore}
  TVec2Array = TArray<TVec2>;
  { A series of 2d vectors }
  TPolygon = TVec2Array;

{ TVec3 is a three component vector
  See also
  <link Overview.Codebot.Geometry.TVec3, TVec3 members> }

    TVec3 = record
    public
      {doc off}
      class operator Negative(const A: TVec3): TVec3; inline;
      class operator Equal(const A, B: TVec3): Boolean; inline;
      class operator NotEqual(const A, B: TVec3): Boolean; inline;
      class operator Add(const A, B: TVec3): TVec3; inline;
      class operator Subtract(const A, B: TVec3): TVec3; inline;
      class operator Multiply(const A, B: TVec3): TVec3; overload; inline;
      class operator Multiply(const A: TVec3; B: Float): TVec3; overload; inline;
      class operator Divide(const A, B: TVec3): TVec3; overload; inline;
      class operator Divide(const A: TVec3; B: Float): TVec3; overload; inline;
      {doc on}
      { Returns true if all components match }
      function Equals(const Value: TVec3): Boolean; inline;
      { The angles in radians of the vector in the XZ and ZY planes }
      function Angle: TVec2;
      { Mix with another vector by a percent from 0 to 1 }
      function Blend(const V: TVec3; Percent: Float): TVec3;
      { The cross product with another vector }
      function Cross(const V: TVec3): TVec3;
      { The dot product with another vector }
      function Dot(const V: TVec3): Float;
      { The length of the vector }
      function Distance: Float; overload;
      { The distance from this vector to a point }
      function Distance(X, Y, Z: Float): Float; overload;
      function Distance(const V: TVec3): Float; overload;
      { Scale the vector to a length of 1 }
      procedure Normalize;
    public
      { Components accessible by several names }
      case Integer of
        0: (X, Y, Z: Float);
        1: (R, G, B: Float);
        2: (Red, Green, Blue: Float);
        3: (Pitch, Heading, Roll: Float);
        4: (Hue, Saturation, Lightness: Float);
        5: (V1: TVec1);
        6: (V2: TVec2);
        7: (V: array[0..2] of Float);
    end;
    {doc ignore}
    PVec3 = ^TVec3;
    {doc ignore}
    TVec3Array = TArray<TVec3>;
    { TDirection represents a heading, pitch, and roll }
    TDirection = TVec3;

{ TVec4 is a four component vector
  See also
  <link Overview.Codebot.Geometry.TVec4, TVec4 members> }

  TVec4 = record
  public
    {doc off}
    class operator Implicit(Value: TColorB): TVec4;
    class operator Explicit(const Value: TVec4): TColorB;
    class operator Implicit(const Value: TColorF): TVec4;
    class operator Implicit(const Value: TVec4): TColorF;
    class operator Negative(const A: TVec4): TVec4; inline;
    class operator Equal(const A, B: TVec4): Boolean; inline;
    class operator NotEqual(const A, B: TVec4): Boolean; inline;
    {doc on}
    { Returns true if all components match }
    function Equals(const Value: TVec4): Boolean;
  public
    { Components accessible by several names }
    case Integer of
      0: (X, Y, Z, W: Float);
      1: (R, G, B, A: Float);
      2: (Blue, Green, Red, Alpha: Float);
      3: (S0, T0, S1, T1: Float);
      4: (Vec1: TVec1);
      5: (Vec2: TVec2);
      6: (Vec3: TVec3);
      7: (V: array[0..3] of Float);
  end;
  {doc ignore}
  PVec4 = ^TVec4;
  {doc ignore}
  TVec4Array = TArray<TVec4>;

{ Build a vector from components or extend a smaller vector with more
  components. The result size is determined by the number of components. }
function Vec(const X, Y: Float): TVec2; overload; inline;
function Vec(const X, Y, Z: Float): TVec3; overload; inline;
function Vec(const X, Y, Z, W: Float): TVec4; overload; inline;
function Vec(const V: TVec2; Z: Float): TVec3; overload; inline;
function Vec(const V: TVec2; Z, W: Float): TVec4; overload; inline;
function Vec(const V: TVec3; W: Float): TVec4; overload; inline;
{ Build a TVec2 from one repeated value, two components, or the first two
  components of a larger vector }
function Vec2(X: Float): TVec2; overload; inline;
function Vec2(const X, Y: Float): TVec2; overload; inline;
function Vec2(const V: TVec3): TVec2; overload; inline;
function Vec2(const V: TVec4): TVec2; overload; inline;
{ Build a TVec3 from one repeated value, three components, or the first three
  components of a TVec4 }
function Vec3(X: Float): TVec3; overload; inline;
function Vec3(const X, Y, Z: Float): TVec3; overload; inline;
function Vec3(const V: TVec4): TVec3; overload; inline;
{ Build a TVec4 from one repeated value or four components }
function Vec4(X: Float): TVec4; overload; inline;
function Vec4(const X, Y, Z, W: Float): TVec4; overload; inline;

type
  { TTransformOrder is the order translate (T), rotate (R), and scale (S)
    are applied }
  TTransformOrder = (toTRS, toRST, toSTR, toTSR, toSRT, toRTS);
  { TRotationOrder is the order axis rotations are applied }
  TRotationOrder = (roXYZ, roYZX, roZXY, roXZY, roZYX, roYXZ);

{ TMatrix4x4 is used to transform vertices
  See also
  <link Overview.Codebot.Geometry.TMatrix4x4, TMatrix4x4 members> }

  TMatrix4x4 = record
    {doc off}
    class operator Equal(const A, B: TMatrix4x4): Boolean;
    class operator NotEqual(const A, B: TMatrix4x4): Boolean;
    class operator Add(const A, B: TMatrix4x4): TMatrix4x4;
    class operator Subtract(const A, B: TMatrix4x4): TMatrix4x4;
    class operator Multiply(const A: TMatrix4x4; const B: TVec3): TVec3; overload;
    class operator Multiply(const A, B: TMatrix4x4): TMatrix4x4; overload;
    class operator Multiply(const A: TMatrix4x4; B: Float): TMatrix4x4; overload;
    class operator Divide(const A, B: TMatrix4x4): TMatrix4x4; overload;
    class operator Divide(const A: TMatrix4x4; B: Float): TMatrix4x4; overload;
    {doc on}
    { Returns true if all fields match another matrix }
    function Equals(const Value: TMatrix4x4): Boolean;
    { Reset to the identity matrix }
    procedure Identity;
    { Returns true if the matrix has an inverse }
    function CanInvert: Boolean;
    { Invert the matrix in place returning false if it cannot be inverted }
    function Invert: Boolean;
    { Swap rows and columns }
    procedure Transpose;
    { Rotate in radians around each axis using DefaultRotationOrder }
    procedure Rotate(X, Y, Z: Float); overload;
    { Rotate in radians around each axis using a rotation order }
    procedure Rotate(X, Y, Z: Float; Order: TRotationOrder); overload;
    { Rotate in radians around a pivot point using DefaultRotationOrder }
    procedure RotateAt(X, Y, Z: Float; const Pivot: TVec3); overload;
    { Rotate in radians around a pivot point using a rotation order }
    procedure RotateAt(X, Y, Z: Float; const Pivot: TVec3; Order: TRotationOrder); overload;
    { Scale along each axis }
    procedure Scale(X, Y, Z: Float);
    { Scale along each axis around a pivot point }
    procedure ScaleAt(X, Y, Z: Float; const Pivot: TVec3);
    { Move along each axis }
    procedure Translate(X, Y, Z: Float);
    { Transform a 2d point treating Z as zero }
    function Transform(const V: TVec2): TVec2; overload;
    { Transform a 3d point }
    function Transform(const V: TVec3): TVec3; overload;
    { Multiply this matrix by another matrix }
    function Transform(const M: TMatrix4x4): TMatrix4x4; overload;
    { Project transforms a point by the matrix, including the perspective
      divide, and maps it to window coordinates with the origin at the top
      left. Returns False when the point is behind the camera. }
    function Project(const V: TVec3; Width, Height: Float; out P: TVec2): Boolean;
    { Set a perspective projection given a vertical field of view in degrees }
    procedure Perspective(FoV, AspectRatio, NearPlane, FarPlane: Float);
    { Set a perspective projection given the bounds of the near plane }
    procedure Frustum(Left, Right, Top, Bottom, NearPlane, FarPlane: Float);
    { Set an orthographic projection }
    procedure Ortho(Left, Right, Top, Bottom, NearPlane, FarPlane: Float);
    { Set a view matrix looking from eye toward center }
    procedure LookAt(Eye, Center, Up: TVec3);
    case Integer of
      0: (M: array[0..3, 0..3] of Float);
      1: (M0, M1, M2, M3: array[0..3] of Float);
      2: (V: array[0..15] of Float);
  end;
  {doc ignore}
  PMatrix4x4 = ^TMatrix4x4;
  { Alias for TMatrix4x4 }
  TMatrix = TMatrix4x4;
  {doc ignore}
  PMatrix = ^TMatrix;

{ TMatrix2x2 is a two dimensional matrix without translation. Its fields are
  in rows, so a vector is transformed as (X*A + Y*B, X*C + Y*D). }

  TMatrix2x2 = record
    { Create a matrix from its fields }
    class function Create(A, B, C, D: Float): TMatrix2x2; static; inline;
    { Transform a vector }
    class operator Multiply(const M: TMatrix2x2; const V: TVec2): TVec2; inline;
    { Transform a vector }
    function Transform(const V: TVec2): TVec2; inline;
    case Integer of
      0: (A, B, C, D: Float);
      1: (V: array[0..3] of Float);
  end;
  {doc ignore}
  PMatrix2x2 = ^TMatrix2x2;

{ TMatrix2x3 is a two dimensional affine matrix, which can rotate, scale,
  skew, and translate. A point is transformed as
  (X*A + Y*C + TX, X*B + Y*D + TY), the same layout used by vector graphics
  libraries.

  A * B gives the matrix which applies B first and then A. }

  TMatrix2x3 = record
    { Create a matrix from its fields }
    class function Create(A, B, C, D, TX, TY: Float): TMatrix2x3; static; inline;
    { Create from fields given a row at a time, as they are written on paper }
    class function CreateTranspose(A, C, TX, B, D, TY: Float): TMatrix2x3; static; inline;
    { Create a translation }
    class function CreateTranslate(const V: TVec2): TMatrix2x3; static;
    { Create a scale }
    class function CreateScale(X, Y: Float): TMatrix2x3; static;
    { Create a rotation }
    class function CreateRotate(Radians: Float): TMatrix2x3; static;
    { Create a rotation followed by a translation }
    class function CreateRigid(const V: TVec2; Radians: Float): TMatrix2x3; static;
    {doc off}
    class operator Equal(const A, B: TMatrix2x3): Boolean;
    class operator NotEqual(const A, B: TMatrix2x3): Boolean;
    class operator Multiply(const A, B: TMatrix2x3): TMatrix2x3; overload;
    class operator Multiply(const M: TMatrix2x3; const V: TVec2): TVec2; overload; inline;
    {doc on}
    { A two dimensional matrix placed in the XY plane of a 4x4 matrix }
    class operator Implicit(const M: TMatrix2x3): TMatrix4x4;
    { Reset to the identity matrix }
    procedure Identity;
    { Returns the inverse of the matrix }
    function Inverse: TMatrix2x3;
    { The inverse of a matrix which only rotates and translates }
    function RigidInverse: TMatrix2x3;
    { Transform a point, which is moved by the translation }
    function Transform(const V: TVec2): TVec2; inline;
    { Transform a direction, which is not moved by the translation }
    function TransformVector(const V: TVec2): TVec2; inline;
    case Integer of
      0: (A, B, C, D, TX, TY: Float);
      1: (V: array[0..5] of Float);
  end;
  {doc ignore}
  PMatrix2x3 = ^TMatrix2x3;

{ TQuaternion represents a 3d rotation }

  TQuaternion = record
    { Convert a quaternion to a rotation matrix }
    class operator Explicit(const A: TQuaternion): TMatrix4x4;
    { Convert the rotation of a matrix to a quaternion }
    class operator Implicit(const A: TMatrix4x4): TQuaternion;
    { Combine two rotations }
    class operator Multiply(const A, B: TQuaternion): TQuaternion;
    { Invert the rotation in place }
    procedure Conjugate;
    { Scale to unit length }
    procedure Normalize;
    case Integer of
      0: (X, Y, Z, W: Float);
      1: (Q: array[0..3] of Float);
  end;
  {doc ignore}
  PQuaternion = ^TQuaternion;

{ TSlope2 is the slope and y intercept of a 2d line }

  TSlope2 = record
    { Undefined is true when the line is vertical }
    Undefined: Boolean;
    { The rise over run of the line }
    Ratio: Float;
    { The y value where the line crosses the y axis }
    Intercept: Float;
  end;
  {doc ignore}
  PSlope2 = ^TSlope2;

{ TLine2 represents a 2d line }

  TLine2 = record
  public
    { Scale both points of the line }
    class operator Multiply(const A: TLine2; B: Float): TLine2; overload;
    { Slope of the line }
    function Slope: TSlope2;
    { Normal heading of the line }
    function Normal: TVec2;
    { Find a point at a distance along the line }
    function FindPoint(Dist: Float): TVec2;
    { Total distance along the line }
    function Distance: Float;
    { Returns true if two lines intersect }
    function Intersects(const Line: TLine2): Boolean;
  public
    case Integer of
      0: (P0, P1: TVec2);
      1: (P: array[0..1] of TVec2);
  end;
  {doc ignore}
  PLine2 = ^TLine2;

{ Build a 2d line given two points }
function Line2(const P0, P1: TVec2): TLine2; overload; inline;
{ Build a 2d line given four components }
function Line2(X0, Y0, X1, Y1: Float): TLine2; overload; inline;

{ TCurve2 is a series of points which approximate a 2d bezier curve
  See also
  <link Overview.Codebot.Geometry.TCurve2, TCurve2 members>
  <link Codebot.Geometry.TBezier2, TBezier2 record> }

type
  TCurve2 = record
  public
    { Build a curve from a polygon computing distances between points }
    class operator Implicit(const Value: TPolygon): TCurve2;
    { Return the points of the curve as a polygon }
    class operator Explicit(const Value: TCurve2): TPolygon;
    { Find a heading normal at a distance along the curve }
    function FindNormal(Dist: Float): TVec2;
    { Find a point at a distance along the curve }
    function FindPoint(Dist: Float): TVec2;
  public
    { Total distance over the curve }
    Distance: Float;
    { Distances between each point }
    D: TVec1Array;
    { Approximated points over the curve }
    P: TVec2Array;
  end;
  {doc ignore}
  PCurve2 = ^TCurve2;

{ TBezier2 represents a 2d cubic bezier curve
  Remarks
  Points 0 and 3 are the end points while points 1 and 2 are the control points
  See also
  <link Overview.Codebot.Geometry.TBezier2, TBezier2 members>
  <link Codebot.Geometry.TCurve2, TCurve2 record>
  <exref target="http://en.wikipedia.org/wiki/Bezier_curve">External: Bezier curve on wikipedia</exref> }

  TBezier2 = record
  private
    function InternalFlatten(Count: Integer): TCurve2;
  public
    { Create a bezier curve given end and control points }
    class function Create(const P0, P1, P2, P3: TVec2): TBezier2; overload; static;
    { Flatten into a 2d approximation of the curve with count points
      Remarks
      If count < 2 flatten will pick an optimal count based on the curve distance }
    function Flatten(Count: Integer = 0): TCurve2;
  public
    case Integer of
      0: (P0, P1, P2, P3: TVec2);
      1: (P: array[0..3] of TVec2);
  end;
  {doc ignore}
  PBezier2 = ^TBezier2;

{ Build a 2d cubic bezier curve given four points }

function Bezier2(const P0, P1, P2, P3: TVec2): TBezier2;

const
  { A direction with no pitch, heading, or roll }
  StockDirection: TDirection = (
    Pitch: 0; Heading: 0; Roll: 0);
  { The identity matrix }
  StockMatrix: TMatrix = (M: (
    (1, 0, 0, 0),
    (0, 1, 0, 0),
    (0, 0, 1, 0),
    (0, 0, 0, 1)));
  { A quaternion with no rotation }
  StockQuaternion: TQuaternion = (X: 0; Y: 0; Z: 0; W: 1);

{ The rotation order used when none is given }
var
  DefaultRotationOrder: TRotationOrder = roZXY;

{ Triangulate cuts a simple polygon, which may be concave, into triangles by
  clipping ears. The points are the corners of the polygon in order, wound
  either way, and the last is joined to the first. The result holds three
  points for each triangle, wound the same way as the polygon. Points which
  repeat the point before are dropped. A polygon whose edges cross is still
  cut into triangles, though they may overlap. }
function Triangulate(Points: PVec2; Count: Integer): TVec2Array; overload;
function Triangulate(const Points: TVec2Array): TVec2Array; overload;

{ PolygonArea returns the area enclosed by a polygon. The points are the
  corners of the polygon in order, wound either way, and the last is joined to
  the first. The area of a polygon whose edges cross is the area its loops
  wind around one way less the area they wind around the other. }
function PolygonArea(Points: PVec2; Count: Integer): Float; overload;
function PolygonArea(const Points: TVec2Array): Float; overload;

{ PointInPolygon returns true if a point lies inside a polygon. The points are
  the corners of the polygon in order, wound either way, and the last is joined
  to the first. Where the edges of a polygon cross, the places covered an even
  number of times are taken to be outside. }
function PointInPolygon(const P: TVec2; Points: PVec2; Count: Integer): Boolean; overload;
function PointInPolygon(const P: TVec2; const Points: TVec2Array): Boolean; overload;

implementation

{ TMatrix2x2 }

class function TMatrix2x2.Create(A, B, C, D: Float): TMatrix2x2;
begin
  Result.A := A;
  Result.B := B;
  Result.C := C;
  Result.D := D;
end;

class operator TMatrix2x2.Multiply(const M: TMatrix2x2; const V: TVec2): TVec2;
begin
  Result.X := V.X * M.A + V.Y * M.B;
  Result.Y := V.X * M.C + V.Y * M.D;
end;

function TMatrix2x2.Transform(const V: TVec2): TVec2;
begin
  Result.X := V.X * A + V.Y * B;
  Result.Y := V.X * C + V.Y * D;
end;

{ TMatrix2x3 }

class function TMatrix2x3.Create(A, B, C, D, TX, TY: Float): TMatrix2x3;
begin
  Result.A := A;
  Result.B := B;
  Result.C := C;
  Result.D := D;
  Result.TX := TX;
  Result.TY := TY;
end;

class function TMatrix2x3.CreateTranspose(A, C, TX, B, D, TY: Float): TMatrix2x3;
begin
  Result.A := A;
  Result.B := B;
  Result.C := C;
  Result.D := D;
  Result.TX := TX;
  Result.TY := TY;
end;

class function TMatrix2x3.CreateTranslate(const V: TVec2): TMatrix2x3;
begin
  Result := CreateTranspose(1, 0, V.X, 0, 1, V.Y);
end;

class function TMatrix2x3.CreateScale(X, Y: Float): TMatrix2x3;
begin
  Result := CreateTranspose(X, 0, 0, 0, Y, 0);
end;

class function TMatrix2x3.CreateRotate(Radians: Float): TMatrix2x3;
var
  S, C: Float;
begin
  S := Sin(Radians);
  C := Cos(Radians);
  Result := CreateTranspose(C, -S, 0, S, C, 0);
end;

class function TMatrix2x3.CreateRigid(const V: TVec2; Radians: Float): TMatrix2x3;
var
  S, C: Float;
begin
  S := Sin(Radians);
  C := Cos(Radians);
  Result := CreateTranspose(C, -S, V.X, S, C, V.Y);
end;

class operator TMatrix2x3.Equal(const A, B: TMatrix2x3): Boolean;
begin
  Result := (A.A = B.A) and (A.B = B.B) and (A.C = B.C) and (A.D = B.D) and
    (A.TX = B.TX) and (A.TY = B.TY);
end;

class operator TMatrix2x3.NotEqual(const A, B: TMatrix2x3): Boolean;
begin
  Result := not (A = B);
end;

class operator TMatrix2x3.Multiply(const A, B: TMatrix2x3): TMatrix2x3;
begin
  Result := CreateTranspose(
    A.A * B.A + A.C * B.B, A.A * B.C + A.C * B.D, A.A * B.TX + A.C * B.TY + A.TX,
    A.B * B.A + A.D * B.B, A.B * B.C + A.D * B.D, A.B * B.TX + A.D * B.TY + A.TY);
end;

class operator TMatrix2x3.Multiply(const M: TMatrix2x3; const V: TVec2): TVec2;
begin
  Result.X := M.A * V.X + M.C * V.Y + M.TX;
  Result.Y := M.B * V.X + M.D * V.Y + M.TY;
end;

class operator TMatrix2x3.Implicit(const M: TMatrix2x3): TMatrix4x4;
begin
  Result := StockMatrix;
  Result.M[0, 0] := M.A;
  Result.M[0, 1] := M.B;
  Result.M[1, 0] := M.C;
  Result.M[1, 1] := M.D;
  Result.M[3, 0] := M.TX;
  Result.M[3, 1] := M.TY;
end;

procedure TMatrix2x3.Identity;
begin
  A := 1;
  B := 0;
  C := 0;
  D := 1;
  TX := 0;
  TY := 0;
end;

function TMatrix2x3.Inverse: TMatrix2x3;
var
  I: Float;
begin
  I := 1 / (A * D - C * B);
  Result := CreateTranspose(
    D * I, -C * I, (C * TY - TX * D) * I,
    -B * I, A * I, (TX * B - A * TY) * I);
end;

function TMatrix2x3.RigidInverse: TMatrix2x3;
begin
  Result := CreateTranspose(
    D, -C, C * TY - TX * D,
    -B, A, TX * B - A * TY);
end;

function TMatrix2x3.Transform(const V: TVec2): TVec2;
begin
  Result.X := A * V.X + C * V.Y + TX;
  Result.Y := B * V.X + D * V.Y + TY;
end;

function TMatrix2x3.TransformVector(const V: TVec2): TVec2;
begin
  Result.X := A * V.X + C * V.Y;
  Result.Y := B * V.X + D * V.Y;
end;

{ TVec2 }

class operator TVec2.Implicit(const Value: TPoint): TVec2;
begin
  Result.X := Value.X;
  Result.Y := Value.Y;
end;

class operator TVec2.Explicit(const Value: TVec2): TPoint;
begin
  Result.X := Round(Value.X);
  Result.Y := Round(Value.Y);
end;

class operator TVec2.Implicit(const Value: TPointI): TVec2;
begin
  Result.X := Value.X;
  Result.Y := Value.Y;
end;

class operator TVec2.Explicit(const Value: TVec2): TPointI;
begin
  Result.X := Round(Value.X);
  Result.Y := Round(Value.Y);
end;

class operator TVec2.Implicit(const Value: TPointF): TVec2;
begin
  Result.X := Value.X;
  Result.Y := Value.Y;
end;

class operator TVec2.Implicit(const Value: TVec2): TPointF;
begin
  Result.X := Value.X;
  Result.Y := Value.Y;
end;

class operator TVec2.Negative(const A: TVec2): TVec2;
begin
  Result.X := -A.X;
  Result.Y := -A.Y;
end;

class operator TVec2.Equal(const A, B: TVec2): Boolean;
begin
  Result := (A.X = B.X) and (A.Y = B.Y);
end;

class operator TVec2.NotEqual(const A, B: TVec2): Boolean;
begin
  Result := (A.X <> B.X) or (A.Y <> B.Y);
end;

class operator TVec2.Add(const A, B: TVec2): TVec2;
begin
  Result.X := A.X + B.X;
  Result.Y := A.Y + B.Y;
end;

class operator TVec2.Subtract(const A, B: TVec2): TVec2;
begin
  Result.X := A.X - B.X;
  Result.Y := A.Y - B.Y;
end;

class operator TVec2.Multiply(const A, B: TVec2): TVec2;
begin
  Result.X := A.X * B.X;
  Result.Y := A.Y * B.Y;
end;

class operator TVec2.Multiply(const A: TVec2; B: Float): TVec2;
begin
  Result.X := A.X * B;
  Result.Y := A.Y * B;
end;

class operator TVec2.Divide(const A, B: TVec2): TVec2;
begin
  Result.X := A.X / B.X;
  Result.Y := A.Y / B.Y;
end;

class operator TVec2.Divide(const A: TVec2; B: Float): TVec2;
begin
  Result.X := A.X / B;
  Result.Y := A.Y / B;
end;

function TVec2.Equals(const Value: TVec2): Boolean;
begin
  Result := Self = Value;
end;

function TVec2.Distance: Float;
begin
  Result := Sqrt(X * X + Y * Y);
end;

function TVec2.Angle: Float;
const
  Origin: TVec2 = (X: 0; Y: 0);
begin
  Result := Origin.Angle(Self);
end;

function TVec2.Angle(X, Y: Float): Float;
begin
  Result := Angle(Vec2(X, Y){%H-});
end;

function TVec2.Angle(const V: TVec2): Float;
var
  X, Y: Float;
begin
  X := Self.X - V.X;
  Y := Self.Y - V.Y;
  if X = 0 then
    if Y < 0 then
      Exit(Pi)
    else
      Exit(0);
  Result := Arctan(Y / X) + Pi / 2;
  if X > 0 then
    Result := Result + Pi;
end;

function TVec2.Distance(X, Y: Float): Float;
var
  V: TVec2;
begin
  V := Vec2(X, Y);
  Result := (Self - V).Distance;
end;

function TVec2.Distance(const V: TVec2): Float;
begin
  Result := (Self - V).Distance;
end;

procedure TVec2.Offset(X, Y: Float);
begin
  Self.X :=  Self.X + X;
  Self.Y :=  Self.Y + Y;
end;

procedure TVec2.Offset(const V: TVec2);
begin
  X :=  X + V.X;
  Y :=  Y + V.Y;
end;

function TVec2.Move(X, Y: Float): TVec2;
begin
  Result.X := Self.X + X;
  Result.Y := Self.Y + Y;
end;

function TVec2.Move(const V: TVec2): TVec2;
begin
  Result.X := X + V.X;
  Result.Y := Y + V.Y;
end;

procedure TVec2.Normalize;
var
  Ratio: Float;
begin
  Ratio := Sqrt(X * X + Y * Y);
  if Ratio > 0 then
  begin
    Ratio := 1 / Ratio;
    X := X * Ratio;
    Y := Y * Ratio;
  end
  else
  begin
    X := 0;
    Y := 0;
  end;
end;

function TVec2.Normal: TVec2;
begin
  Result := Self;
  Result.Normalize;
end;

function TVec2.Binormal: TVec2;
begin
  Result := Normal;
  Result.X := Result.Y;
  Result.Y := -X;
end;

function TVec2.Mid(const V: TVec2): TVec2;
begin
  Result.X := (X + V.X) / 2;
  Result.Y := (Y + V.Y) / 2;
end;

function TVec2.Extend(const V: TVec2; Dist: Float): TVec2;
var
  X, Y, R: Float;
begin
  X := Self.X - V.X;
  Y := Self.Y - V.Y;
  R := Sqrt(X * X + Y * Y);
  if R = 0 then
    Exit(Self);
  R := 1 / R;
  Result.X := Self.X - X * R * Dist;
  Result.Y := Self.Y - Y * R * Dist;
end;

function TVec2.Rotate(const V: TVec2; Angle: Float): TVec2;
var
  S, C: Float;
  X, Y: Float;
begin
  if Angle = 0 then
    Exit(V);
  SinCos(Angle, S, C);
  X := Self.Y * S - Self.X * C + Self.X;
  Y := -Self.X * S - Self.Y * C + Self.Y;
  Result.X := V.X * C - V.Y * S + X;
  Result.Y := V.X * S + V.Y * C + Y;
end;

{ TVec3 }

class operator TVec3.Negative(const A: TVec3): TVec3;
begin
  Result.X := -A.X;
  Result.Y := -A.Y;
  Result.Z := -A.Z;
end;

class operator TVec3.Equal(const A, B: TVec3): Boolean;
begin
  Result := (A.X = B.X) and (A.Y = B.Y) and (A.Z = B.Z);
end;

class operator TVec3.NotEqual(const A, B: TVec3): Boolean;
begin
  Result := (A.X <> B.X) or (A.Y <> B.Y) or (A.Z <> B.Z);
end;

class operator TVec3.Add(const A, B: TVec3): TVec3;
begin
  Result.X := A.X + B.X;
  Result.Y := A.Y + B.Y;
  Result.Z := A.Z + B.Z;
end;

class operator TVec3.Subtract(const A, B: TVec3): TVec3;
begin
  Result.X := A.X - B.X;
  Result.Y := A.Y - B.Y;
  Result.Z := A.Z - B.Z;
end;

class operator TVec3.Multiply(const A, B: TVec3): TVec3;
begin
  Result.X := A.X * B.X;
  Result.Y := A.Y * B.Y;
  Result.Z := A.Z * B.Z;
end;

class operator TVec3.Multiply(const A: TVec3; B: Float): TVec3;
begin
  Result.X := A.X * B;
  Result.Y := A.Y * B;
  Result.Z := A.Z * B;
end;

class operator TVec3.Divide(const A, B: TVec3): TVec3;
begin
  Result.X := A.X / B.X;
  Result.Y := A.Y / B.Y;
  Result.Z := A.Z / B.Z;
end;

class operator TVec3.Divide(const A: TVec3; B: Float): TVec3;
begin
  Result.X := A.X / B;
  Result.Y := A.Y / B;
  Result.Z := A.Z / B;
end;

function TVec3.Equals(const Value: TVec3): Boolean;
begin
  Result := Self = Value;
end;

function TVec3.Angle: TVec2;
begin
  Result.X := Vec2(X, Z).Angle;
  Result.Y := Vec2(Z, Y).Angle;
end;

function TVec3.Blend(const V: TVec3; Percent: Float): TVec3;
begin
  Result.X := X * (1 - Percent) + V.X * Percent;
  Result.Y := Y * (1 - Percent) + V.Y * Percent;
  Result.Z := Z * (1 - Percent) + V.Z * Percent;
end;

function TVec3.Cross(const V: TVec3): TVec3;
begin
  Result.X := (Y * V.Z) - (V.Y * Z);
  Result.Y := (Z * V.X) - (V.Z * X);
  Result.Z := (X * V.Y) - (V.X * Y);
end;

function TVec3.Dot(const V: TVec3): Float;
begin
  Result := X * V.X + Y * V.Y + Z * V.Z;
end;

function TVec3.Distance: Float;
begin
  Result := Sqrt(X * X + Y * Y + Z * Z);
end;

function TVec3.Distance(X, Y, Z: Float): Float;
begin
  Result := (Self - Vec3(X, Y, Z)).Distance;
end;

function TVec3.Distance(const V: TVec3): Float;
begin
  Result := (Self - V).Distance;
end;

procedure TVec3.Normalize;
var
  D: Float;
begin
  D := Sqrt(X * X + Y * Y + Z * Z);
  if D > 0 then
  begin
    D := 1 / D;
    X := X * D;
    Y := Y * D;
    Z := Z * D;
  end
  else
  begin
    X := 0;
    Y := 0;
    Z := 0;
  end;
end;

{ TVec4 }

function VecGetColorF(const C: TColorB): TVec4;
begin
  Result.Blue := C.Blue / HiByte;
  Result.Green := C.Green / HiByte;
  Result.Red := C.Red / HiByte;
  Result.Alpha := C.Alpha / HiByte;
end;

function VecGetColorB(const C: TVec4): TColorB;
begin
  Result.Blue := Round(Clamp(C.Blue) * HiByte);
  Result.Green := Round(Clamp(C.Green) * HiByte);
  Result.Red := Round(Clamp(C.Red) * HiByte);
  Result.Alpha := Round(Clamp(C.Alpha) * HiByte);
end;

class operator TVec4.Implicit(Value: TColorB): TVec4;
begin
  Result := VecGetColorF(Value);
end;

class operator TVec4.Explicit(const Value: TVec4): TColorB;
begin
  Result := VecGetColorB(Value);
end;

class operator TVec4.Implicit(const Value: TColorF): TVec4;
begin
  Result.Blue := Value.Blue;
  Result.Green := Value.Green;
  Result.Red := Value.Red;
  Result.Alpha := Value.Alpha;
end;

class operator TVec4.Implicit(const Value: TVec4): TColorF;
begin
  Result.Blue := Value.Blue;
  Result.Green := Value.Green;
  Result.Red := Value.Red;
  Result.Alpha := Value.Alpha;
end;

class operator TVec4.Negative(const A: TVec4): TVec4;
begin
  Result.X := -A.X;
  Result.Y := -A.Y;
  Result.Z := -A.Z;
  Result.W := -A.W;
end;

class operator TVec4.Equal(const A, B: TVec4): Boolean;
begin
  Result := (A.X = B.X) and (A.Y = B.Y) and (A.Z = B.Z) and (A.W = B.W);
end;

class operator TVec4.NotEqual(const A, B: TVec4): Boolean;
begin
  Result := (A.X <> B.X) or (A.Y <> B.Y) or (A.Z <> B.Z) or (A.W <> B.W);
end;

function TVec4.Equals(const Value: TVec4): Boolean;
begin
  Result := Self = Value;
end;

{ Vec }

function Vec(const X, Y: Float): TVec2;
begin
  Result.X := X; Result.Y := Y;
end;

function Vec(const X, Y, Z: Float): TVec3;
begin
  Result.X := X; Result.Y := Y; Result.Z := Z;
end;

function Vec(const X, Y, Z, W: Float): TVec4;
begin
  Result.X := X; Result.Y := Y; Result.Z := Z; Result.W := W;
end;

function Vec(const V: TVec2; Z: Float): TVec3;
begin
  Result.X := V.X; Result.Y := V.Y; Result.Z := Z;
end;

function Vec(const V: TVec2; Z, W: Float): TVec4;
begin
  Result.X := V.X; Result.Y := V.Y; Result.Z := Z; Result.W := W;
end;

function Vec(const V: TVec3; W: Float): TVec4;
begin
  Result.X := V.X; Result.Y := V.Y; Result.Z := V.Z; Result.W := W;
end;

function Vec2(X: Float): TVec2;
begin
  Result.X := X; Result.Y := X;
end;

function Vec2(const X, Y: Float): TVec2;
begin
  Result.X := X; Result.Y := Y;
end;

function Vec2(const V: TVec3): TVec2;
begin
  Result.X := V.X; Result.Y := V.Y;
end;

function Vec2(const V: TVec4): TVec2;
begin
  Result.X := V.X; Result.Y := V.Y;
end;

function Vec3(X: Float): TVec3;
begin
  Result.X := X; Result.Y := X; Result.Z := X;
end;

function Vec3(const X, Y, Z: Float): TVec3;
begin
  Result.X := X; Result.Y := Y; Result.Z := Z;
end;

function Vec3(const V: TVec4): TVec3;
begin
  Result.X := V.X; Result.Y := V.Y; Result.Z := V.Z;
end;

function Vec4(X: Float): TVec4;
begin
  Result.X := X; Result.Y := X; Result.Z := X; Result.W := X;
end;

function Vec4(const X, Y, Z, W: Float): TVec4;
begin
  Result.X := X; Result.Y := Y; Result.Z := Z; Result.W := W;
end;

function Line2(const P0, P1: TVec2): TLine2;
begin
  Result.P0 := P0;
  Result.P1 := P1;
end;

function Line2(X0, Y0, X1, Y1: Float): TLine2;
begin
  Result.P0.X := X0;
  Result.P0.Y := Y0;
  Result.P1.X := X1;
  Result.P1.Y := Y1;
end;

{ TMatrix4x4 }

class operator TMatrix4x4.Equal(const A, B: TMatrix4x4): Boolean;
begin
  Result := CompareMem(@A, @B, SizeOf(TMatrix4x4));
end;

class operator TMatrix4x4.NotEqual(const A, B: TMatrix4x4): Boolean;
begin
  Result := not CompareMem(@A, @B, SizeOf(TMatrix4x4));
end;

class operator TMatrix4x4.Add(const A, B: TMatrix4x4): TMatrix4x4;
var
  X, Y: Integer;
begin
  for Y := 0 to 3 do
    for X := 0 to 3 do
      Result.M[X, Y] := A.M[X, Y] + B.M[X, Y];
end;

class operator TMatrix4x4.Subtract(const A, B: TMatrix4x4): TMatrix4x4;
var
  X, Y: Integer;
begin
  for Y := 0 to 3 do
    for X := 0 to 3 do
      Result.M[X, Y] := A.M[X, Y] - B.M[X, Y];
end;

class operator TMatrix4x4.Multiply(const A: TMatrix4x4; const B: TVec3): TVec3;
begin
  Result.X := A.M[0, 0] * B.X + A.M[1, 0] * B.Y + A.M[2, 0] * B.Z + A.M[3, 0];
  Result.Y := A.M[0, 1] * B.X + A.M[1, 1] * B.Y + A.M[2, 1] * B.Z + A.M[3, 1];
  Result.Z := A.M[0, 2] * B.X + A.M[1, 2] * B.Y + A.M[2, 2] * B.Z + A.M[3, 2];
end;

class operator TMatrix4x4.Multiply(const A, B: TMatrix4x4): TMatrix4x4;
var
  X, Y: Integer;
begin
  for Y := 0 to 3 do
    for X := 0 to 3 do
      Result.M[X, Y] := A.M[0, Y] * B.M[X, 0] + A.M[1, Y] * B.M[X, 1] + A.M[2, Y] *
        B.M[X, 2] + A.M[3, Y] * B.M[X, 3];
end;

class operator TMatrix4x4.Multiply(const A: TMatrix4x4; B: Float): TMatrix4x4;
var
  I: Integer;
begin
  for I := Low(A.V) to High(A.V) do
    Result.V[I] := A.V[I] * B;
end;

class operator TMatrix4x4.Divide(const A, B: TMatrix4x4): TMatrix4x4;
var
  X, Y: Integer;
begin
  for Y := 0 to 3 do
    for X := 0 to 3 do
      Result.M[X, Y] := A.M[0, Y] / B.M[X, 0] + A.M[1, Y] / B.M[X, 1] + A.M[2, Y] /
        B.M[X, 2];
end;

class operator TMatrix4x4.Divide(const A: TMatrix4x4; B: Float): TMatrix4x4;
var
  I: Integer;
begin
  for I := Low(A.V) to High(A.V) do
    Result.V[I] := A.V[I] / B;
end;

function TMatrix4x4.Equals(const Value: TMatrix4x4): Boolean;
begin
  Result := Self = Value;
end;

procedure TMatrix4x4.Identity;
begin
  Self := StockMatrix;
end;

function TMatrix4x4.CanInvert: Boolean;
var
  A0, A1, A2, A3, A4, A5, B0, B1, B2, B3, B4, B5: Float;
begin
  A0 := V[0] * V[5] - V[1] * V[4];
  A1 := V[0] * V[6] - V[2] * V[4];
  A2 := V[0] * V[7] - V[3] * V[4];
  A3 := V[1] * V[6] - V[2] * V[5];
  A4 := V[1] * V[7] - V[3] * V[5];
  A5 := V[2] * V[7] - V[3] * V[6];
  B0 := V[8] * V[13] - V[9] * V[12];
  B1 := V[8] * V[14] - V[10] * V[12];
  B2 := V[8] * V[15] - V[11] * V[12];
  B3 := V[9] * V[14] - V[10] * V[13];
  B4 := V[9] * V[15] - V[11] * V[13];
  B5 := V[10] * V[15] - V[11] * V[14];
  Result := A0 * B5 - A1 * B4 + A2 * B3 + A3 * B2 - A4 * B1 + A5 * B0 <> 0;
end;

function TMatrix4x4.Invert: Boolean;
var
  M: TMatrix4x4;
  A0, A1, A2, A3, A4, A5, B0, B1, B2, B3, B4, B5, D: Float;
begin
  A0 := V[0] * V[5] - V[1] * V[4];
  A1 := V[0] * V[6] - V[2] * V[4];
  A2 := V[0] * V[7] - V[3] * V[4];
  A3 := V[1] * V[6] - V[2] * V[5];
  A4 := V[1] * V[7] - V[3] * V[5];
  A5 := V[2] * V[7] - V[3] * V[6];
  B0 := V[8] * V[13] - V[9] * V[12];
  B1 := V[8] * V[14] - V[10] * V[12];
  B2 := V[8] * V[15] - V[11] * V[12];
  B3 := V[9] * V[14] - V[10] * V[13];
  B4 := V[9] * V[15] - V[11] * V[13];
  B5 := V[10] * V[15] - V[11] * V[14];
  D := A0 * B5 - A1 * B4 + A2 * B3 + A3 * B2 - A4 * B1 + A5 * B0;
  if D = 0 then
    Exit(False);
  M := Self;
  V[0] := M.V[5] * B5 - M.V[6] * B4 + M.V[7] * B3;
  V[4] := -M.V[4] * B5 + M.V[6] * B2 - M.V[7] * B1;
  V[8] := M.V[4] * B4 - M.V[5] * B2 + M.V[7] * B0;
  V[12] := -M.V[4] * B3 + M.V[5] * B1 - M.V[6] * B0;
  V[1] := -M.V[1] * B5 + M.V[2] * B4 - M.V[3] * B3;
  V[5] := M.V[0] * B5 - M.V[2] * B2 + M.V[3] * B1;
  V[9] := -M.V[0] * B4 + M.V[1] * B2 - M.V[3] * B0;
  V[13] := M.V[0] * B3 - M.V[1] * B1 + M.V[2] * B0;
  V[2] := M.V[13] * A5 - M.V[14] * A4 + M.V[15] * A3;
  V[6] := -M.V[12] * A5 + M.V[14] * A2 - M.V[15] * A1;
  V[10] := M.V[12] * A4 - M.V[13] * A2 + M.V[15] * A0;
  V[14] := -M.V[12] * A3 + M.V[13] * A1 - M.V[14] * A0;
  V[3] := -M.V[9] * A5 + M.V[10] * A4 - M.V[11] * A3;
  V[7] := M.V[8] * A5 - M.V[10] * A2 + M.V[11] * A1;
  V[11] := -M.V[8] * A4 + M.V[9] * A2 - M.V[11] * A0;
  V[15] := M.V[8] * A3 - M.V[9] * A1 + M.V[10] * A0;
  D := 1 / D;
  V[0] := V[0] * D;
  V[1] := V[1] * D;
  V[2] := V[2] * D;
  V[3] := V[3] * D;
  V[4] := V[4] * D;
  V[5] := V[5] * D;
  V[6] := V[6] * D;
  V[7] := V[7] * D;
  V[8] := V[8] * D;
  V[9] := V[9] * D;
  V[10] := V[10] * D;
  V[11] := V[11] * D;
  V[12] := V[12] * D;
  V[13] := V[13] * D;
  V[14] := V[14] * D;
  V[15] := V[15] * D;
  Result := True;
end;

procedure TMatrix4x4.Transpose;
var
  F: Float;
begin
  F := M[0, 1]; M[0, 1] := M[1, 0]; M[1, 0] := F;
  F := M[0, 2]; M[0, 2] := M[2, 0]; M[2, 0] := F;
  F := M[0, 3]; M[0, 3] := M[3, 0]; M[3, 0] := F;
  F := M[1, 2]; M[1, 2] := M[2, 1]; M[2, 1] := F;
  F := M[1, 3]; M[1, 3] := M[3, 1]; M[3, 1] := F;
  F := M[2, 3]; M[2, 3] := M[3, 2]; M[3, 2] := F;
end;

procedure TMatrix4x4.Rotate(X, Y, Z: Float);
begin
  Rotate(X, Y, Z, DefaultRotationOrder);
end;

procedure TMatrix4x4.Rotate(X, Y, Z: Float; Order: TRotationOrder);
var
  A, B: TMatrix;

  procedure RotateX;
  begin
    if X <> 0 then
    begin
      B := StockMatrix;
      B.M[1, 1] := Cos(X);
      B.M[1, 2] := Sin(X);
      B.M[2, 1] := -B.M[1, 2];
      B.M[2, 2] := B.M[1, 1];
      A := A * B;
    end;
  end;

  procedure RotateY;
  begin
    if Y <> 0 then
    begin
      B := StockMatrix;
      B.M[0, 0] := Cos(Y);
      B.M[2, 0] := Sin(Y);
      B.M[0, 2] := -B.M[2, 0];
      B.M[2, 2] := B.M[0, 0];
      A := A * B;
    end;
  end;

  procedure RotateZ;
  begin
    if Z <> 0 then
    begin
      B := StockMatrix;
      B.M[0, 0] := Cos(Z);
      B.M[1, 0] := Sin(Z);
      B.M[0, 1] := -B.M[1, 0];
      B.M[1, 1] := B.M[0, 0];
      A := A * B;
    end;
  end;

begin
  A := Self;
  X := X * (PI / 180);
  Y := Y * (PI / 180);
  Z := Z * (PI / 180);
  case Order of
    roXYZ:
      begin
        RotateX;
        RotateY;
        RotateZ;
      end;
    roYZX:
      begin
        RotateY;
        RotateZ;
        RotateX;
      end;
    roZXY:
      begin
        RotateZ;
        RotateX;
        RotateY;
      end;
    roXZY:
      begin
        RotateX;
        RotateZ;
        RotateY;
      end;
    roZYX:
      begin
        RotateZ;
        RotateY;
        RotateX;
      end;
    roYXZ:
      begin
        RotateY;
        RotateX;
        RotateZ;
      end;
  end;
  Self := A;
end;

procedure TMatrix4x4.RotateAt(X, Y, Z: Float; const Pivot: TVec3);
begin
  RotateAt(X, Y, Z, Pivot, DefaultRotationOrder)
end;

procedure TMatrix4x4.RotateAt(X, Y, Z: Float; const Pivot: TVec3; Order: TRotationOrder);
begin
  Translate(Pivot.X, Pivot.Y, Pivot.Z);
  Rotate(X, Y, Z, Order);
  Translate(-Pivot.X, -Pivot.Y, -Pivot.Z);
end;

procedure TMatrix4x4.Scale(X, Y, Z: Float);
var
  S: TMatrix;
begin
  S := StockMatrix;
  S.M[0, 0] := X;
  S.M[1, 1] := Y;
  S.M[2, 2] := Z;
  Self := Self * S;
end;

procedure TMatrix4x4.ScaleAt(X, Y, Z: Float; const Pivot: TVec3);
begin
  Translate(Pivot.X, Pivot.Y, Pivot.Z);
  Scale(X, Y, Z);
  Translate(-Pivot.X, -Pivot.Y, -Pivot.Z);
end;

procedure TMatrix4x4.Translate(X, Y, Z: Float);
var
  T: TMatrix;
begin
  T := StockMatrix;
  T.M[3, 0] := X;
  T.M[3, 1] := Y;
  T.M[3, 2] := Z;
  Self := Self * T;
end;

function TMatrix4x4.Transform(const V: TVec2): TVec2;
var
  A: TVec3;
begin
  A.X := V.X;
  A.Y := V.Y;
  A.Z := 0;
  A := Self * A;
  Result.X := A.X;
  Result.Y := A.Y;
end;

function TMatrix4x4.Transform(const V: TVec3): TVec3;
begin
  Result := Self * V;
end;

function TMatrix4x4.Transform(const M: TMatrix4x4): TMatrix4x4;
begin
  Result := Self * M;
end;

function TMatrix4x4.Project(const V: TVec3; Width, Height: Float; out P: TVec2): Boolean;
var
  X, Y, W: Float;
begin
  X := M[0, 0] * V.X + M[1, 0] * V.Y + M[2, 0] * V.Z + M[3, 0];
  Y := M[0, 1] * V.X + M[1, 1] * V.Y + M[2, 1] * V.Z + M[3, 1];
  W := M[0, 3] * V.X + M[1, 3] * V.Y + M[2, 3] * V.Z + M[3, 3];
  Result := W > 0.0001;
  if not Result then
  begin
    P.X := 0;
    P.Y := 0;
    Exit;
  end;
  P.X := (X / W + 1) * 0.5 * Width;
  P.Y := (1 - Y / W) * 0.5 * Height;
end;

procedure TMatrix4x4.Perspective(FoV, AspectRatio, NearPlane, FarPlane: Float);
var
  XMax, YMax: Float;
begin
  YMax := NearPlane * Tan(FoV * PI / 360);
  XMax := YMax * AspectRatio;
  Frustum(-XMax, XMax, YMax, -YMax, NearPlane, FarPlane);
end;

procedure TMatrix4x4.Frustum(Left, Right, Top, Bottom, NearPlane, FarPlane: Float);
var
  F1, F2, F3, F4: Float;
begin
  FillChar(V, SizeOf(V), 0);
  F1 := 2.0 * NearPlane;
  F2 := Right - Left;
  F3 := Top - Bottom;
  F4 := FarPlane - NearPlane;
  V[0] := F1 / F2;
  V[5] := F1 / F3;
  V[8] := (Right + Left) / F2;
  V[9] := (Top + Bottom) / F3;
  V[10] := (-FarPlane - NearPlane) / F4;
  V[11] := -1;
  V[14] := (-F1 * FarPlane) / F4;
end;

procedure TMatrix4x4.Ortho(Left, Right, Top, Bottom, NearPlane, FarPlane: Float);
begin
  FillChar(V, SizeOf(V), 0);
  V[0] := 2 / (Right - Left);
  V[5] := 2 / (Top - Bottom);
  V[10] := -2 / (FarPlane - NearPlane);
  V[12] := -(Right + left) / (Right - Left);
  V[13] := -(Top + Bottom) / (Top - Bottom);
  V[14] := -(FarPlane + NearPlane) / (FarPlane - NearPlane);
  V[15] := 1;
end;

{ from https://developer.tizen.org/community/code-snippet/native-code-snippet/set-lookat-matrix-opengl-es-2.0 }

procedure TMatrix4x4.LookAt(Eye, Center, Up: TVec3);
var
  F, S, U: TVec3;
begin
  F := Center - Eye;
  F.Normalize;
  S := F.Cross(Up);
  S.Normalize;
  if (S.V[0] = 0) and (S.V[1] = 0) and (S.V[2] = 0) then
    Exit;
  U := S.Cross(F);
  V[0] := S.X;
  V[1] := U.X;
  V[2] := -F.X;
  V[3] := 0;
  V[4] := S.Y;
  V[5] := U.Y;
  V[6] := -F.Y;
  V[7] := 0;
  V[8] := S.Z;
  V[9] := U.Z;
  V[10] := -F.Z;
  V[11] := 0;
  V[12] := 0;
  V[13] := 0;
  V[14] := 0;
  V[15] := 1;
  Translate(-Eye.X, -Eye.Y, -Eye.Z);
end;

class operator TQuaternion.Explicit(const A: TQuaternion): TMatrix4x4;
var
  SW, SX, SY, SZ, S, T: Float;
begin
  Result := StockMatrix;
  SW := A.W * A.W;
  SX := A.X * A.X;
  SY := A.Y * A.Y;
  SZ := A.Z * A.Z;
  Result.M[0, 0] :=  SX - SY - SZ + SW;
  Result.M[1, 1] := -SX + SY - SZ + SW;
  Result.M[2, 2] := -SX - SY + SZ + SW;
  S := A.X * A.Y;
  T := A.Z * A.W;
  Result.M[1, 0] := 2 * (S - T);
  Result.M[0, 1] := 2 * (S + T);
  S := A.X * A.Z;
  T := A.Y * A.W;
  Result.M[2, 0] := 2 * (S + T);
  Result.M[0, 2] := 2 * (S - T);
  S := A.Y * A.Z;
  T := A.X * A.W;
  Result.M[2, 1] := 2 * (S - T);
  Result.M[1, 2] := 2 * (S + T);
end;

class operator TQuaternion.Implicit(const A: TMatrix4x4): TQuaternion;
const
  Epsilon = 0.001;
var
  S, T: Float;
begin
  T := A.M[0, 0] + A.M[1, 1] + A.M[2, 2] + 1;
  if T > Epsilon then
  begin
    S := 0.5 / Sqrt(T);
    Result.W := 0.25 / S;
    Result.X := (A.M[1, 2] - A.M[2, 1]) * S;
    Result.Y := (A.M[2, 0] - A.M[0, 2]) * S;
    Result.Z := (A.M[0, 1] - A.M[1, 0]) * S;
  end
  else if (A.M[0, 0] > A.M[1, 1]) and (A.M[0, 0] > A.M[2, 2]) then
  begin
    S := 2 * Sqrt(1.0 + A.M[0, 0] - A.M[1, 1] - A.M[2, 2]);
    Result.W := (A.M[1, 2] - A.M[2, 1]) / S;
    Result.X := 0.25 * S;
    Result.Y := (A.M[0, 1] + A.M[1, 0]) / S;
    Result.Z := (A.M[0, 2] + A.M[2, 0]) / S;
  end
  else if A.M[1, 1] > A.M[2, 2] then
  begin
    S := 2 * Sqrt(1.0 + A.M[1, 1] - A.M[0, 0] - A.M[2, 2]);
    Result.W := (A.M[2, 0] - A.M[0, 2]) / S;
    Result.X := (A.M[0, 1] + A.M[1, 0]) / S;
    Result.Y := 0.25 * S;
    Result.Z := (A.M[1, 2] + A.M[2, 1]) / S;
  end
  else
  begin
    S := 2 * Sqrt(1.0 + A.M[2, 2] - A.M[0, 0] - A.M[1, 1]);
    Result.W := (A.M[0, 1] - A.M[1, 0]) / S;
    Result.X := (A.M[0, 2] + A.M[2, 0]) / S;
    Result.Y := (A.M[1, 2] + A.M[2, 1]) / S;
    Result.Z := 0.25 * S;
  end;
end;


class operator TQuaternion.Multiply(const A, B: TQuaternion): TQuaternion;
begin
  Result.X := A.W * B.X + A.X * B.W + A.Y * B.Z - A.Z * B.Y;
  Result.Y := A.W * B.Y - A.X * B.Z + A.Y * B.W + A.Z * B.X;
  Result.Z := A.W * B.Z + A.X * B.Y - A.Y * B.X + A.Z * B.W;
  Result.W := A.W * B.W - A.X * B.X - A.Y * B.Y - A.Z * B.Z;
  Result.Normalize;
end;

procedure TQuaternion.Conjugate;
begin
  X := -X;
  Y := -Y;
  Z := -Z;
  W := W;
end;

procedure TQuaternion.Normalize;
var
  Ratio: Float;
begin
  Ratio := Sqrt(W * W + X * X + Y * Y + Z * Z);
  if Ratio > 0 then
  begin
    Ratio := 1 / Ratio;
    W := W * Ratio;
    X := X * Ratio;
    Y := Y * Ratio;
    Z := Z * Ratio;
  end
  else
    Self := StockQuaternion;
end;

{ TLine2 }

class operator TLine2.Multiply(const A: TLine2; B: Float): TLine2;
begin
  Result.P0 := A.P0;
  Result.P1 := (A.P1 - A.P0) * B + A.P0;
end;

function TLine2.Slope: TSlope2;
begin
  Result.Undefined := False;
  Result.Ratio := 0;
  if P0.X = P1.X then
  begin
    Result.Undefined := True;
    Result.Intercept := P0.X
  end
  else if P0.Y = P1.Y then
    Result.Intercept := P0.Y
  else
  begin
    Result.Ratio := (P0.Y - P1.Y) / (P0.X - P1.X);
    Result.Intercept := P0.Y - Result.Ratio * P0.X;
  end;
end;

function TLine2.Normal: TVec2;
begin
  Result := (P1 - P0).Normal;
end;

function TLine2.FindPoint(Dist: Float): TVec2;
const
  Sigma = 0.001;
begin
  if Dist < Sigma then
    Exit(P0);
  if Dist > P0.Distance(P1) - Sigma then
    Exit(P0);
  Result := P0 + Normal * Dist;
end;

function TLine2.Distance: Float;
begin
  Result := P0.Distance(P1);
end;

function TLine2.Intersects(const Line: TLine2): Boolean;
const
  Sigma = 0.001;
var
  A, B: Single;
begin
  Result := False;
  A := (P1.X - P0.X) * (Line.P1.Y - Line.P0.Y) - (P1.Y - P0.Y) * (Line.P1.X - Line.P0.X);
  if (Abs(A) < Sigma) then
    Exit;
  B := ((P0.Y - Line.P0.Y) * (Line.P1.X - Line.P0.X) - (P0.X - Line.P0.X) * (Line.P1.Y - Line.P0.Y)) / A;
  if (B > 0.0) and (B < 1.0) then
  begin
    B := ((P0.Y - Line.P0.Y) * (P1.X - P0.X) - (P0.X - Line.P0.X) * (P1.Y - P0.Y)) / A;
    if (B > 0.0) and (B < 1.0) then
      Result := True;
  end;
end;

{ TCurve2 }

class operator TCurve2.Implicit(const Value: TPolygon): TCurve2;
var
  I: Integer;
begin
  Result.P := Value;
  SetLength(Result.P, Length(Result.P));
  Result.Distance := 0;
  Result.D := nil;
  I := Length(Result.P);
  if I > 1 then
  begin
    SetLength(Result.D, I - 1);
    for I := Low(Result.D) to High(Result.D) do
    begin
      Result.D[I] := Result.P[I].Distance(Result.P[I + 1]);
      Result.Distance := Result.Distance + Result.D[I];
    end;
  end;
end;

class operator TCurve2.Explicit(const Value: TCurve2): TPolygon;
begin
  Result := Value.P;
  SetLength(Result, Length(Result));
end;

function TCurve2.FindNormal(Dist: Float): TVec2;
const
  Sigma = 0.0001;
var
  F: Float;
  I: Integer;
begin
  if Dist < Sigma then
    Exit(Line2(P[0], P[1]).Normal);
  if Dist > Distance - Sigma then
    Exit(Line2(P[High(P) - 1], P[High(P)]).Normal);
  F := 0;
  for I := Low(D) to High(D) do
  begin
    F := F + D[I];
    if Dist < F then
      Exit(Line2(P[I], P[I + 1]).Normal);
  end;
  Result := Line2(P[High(P) - 1], P[High(P)]).Normal;
end;

function TCurve2.FindPoint(Dist: Float): TVec2;
const
  Sigma = 0.0001;
var
  A, B: Float;
  I: Integer;
begin
  if Dist < Sigma then
    Exit(P[Low(P)]);
  if Dist > Distance - Sigma then
    Exit(P[High(P)]);
  A := 0;
  B := 0;
  for I := Low(D) to High(D) do
  begin
    B := A + D[I];
    if Dist < B then
      Exit(Line2(P[I], P[I + 1]).FindPoint(Dist - A));
    A := B;
  end;
  Result := P[High(P)];
end;

{ TBezier2 }

class function TBezier2.Create(const P0, P1, P2, P3: TVec2): TBezier2;
begin
  Result.P0 := P0;
  Result.P1 := P1;
  Result.P2 := P2;
  Result.P3 := P3;
end;

function TBezier2.InternalFlatten(Count: Integer): TCurve2;
var
  X0, X1, X2: Float;
  Y0, Y1, Y2: Float;
  TD, T0, T1, T2: Float;
  C: TCurve2;
  I: Integer;
begin
  X2 := (P[1].X - P[0].X) * 3;
  Y2 := (P[1].Y - P[0].Y) * 3;
  X1 := (P[2].X - P[1].X) * 3 - X2;
  Y1 := (P[2].Y - P[1].Y) * 3 - Y2;
  X0 := P[3].X - P[0].X - X2 - X1;
  Y0 := P[3].Y - P[0].Y - Y2 - Y1;
  TD := 1 / (Count - 1);
  T0 := 0;
  C.Distance := 0;
  SetLength(C.D, Count - 1);
  SetLength(C.P, Count);
  for I := 0 to Count - 1 do
  begin
    T1 := T0 * T0;
    T2 := T1 * T0;
    C.P[I].X :=(X0 * T2) +(X1 * T1) +(X2 * T0) + P[0].X;
    C.P[I].Y :=(Y0 * T2) +(Y1 * T1) +(Y2 * T0) + P[0].Y;
    T0 := T0 + TD;
    if I > 0 then
    begin
      C.D[I - 1] := C.P[I - 1].Distance(C.P[I]);
      C.Distance := C.Distance + C.D[I - 1];
    end;
  end;
  Result := C;
end;

function TBezier2.Flatten(Count: Integer = 0): TCurve2;
const
  MinPoints = 8;
var
  Curve: TCurve2;
  I: Integer;
begin
  if Count > 1 then
    Exit(InternalFlatten(Count));
  I := MinPoints;
  Result := InternalFlatten(I);
  if Result.Distance < MinPoints then
    Exit(Result);
  if Result.Distance < 20 then
    Exit(Result);
  I := I * 2;
  Curve := InternalFlatten(I);
  while Curve.Distance - Result.Distance > 0.1 do
  begin
    Result := Curve;
    if I > 60 then
      Exit;
    I := I * 2;
    Curve := InternalFlatten(I);
  end;
end;

function Bezier2(const P0, P1, P2, P3: TVec2): TBezier2;
begin
  Result.P0 := P0;
  Result.P1 := P1;
  Result.P2 := P2;
  Result.P3 := P3;
end;

{ Twice the area of a triangle, which is positive when A, B and C turn
  counter clockwise where y points up }

function TriangleCross(const A, B, C: TVec2): Double;
begin
  Result := (B.X - A.X) * (C.Y - A.Y) - (B.Y - A.Y) * (C.X - A.X);
end;

function Triangulate(Points: PVec2; Count: Integer): TVec2Array;
const
  { Points closer than this are taken to be the same point }
  Near = 0.0001;
var
  V, T: TVec2Array;
  Remain, Tris: Integer;
  Sign: Double;

  { A corner is an ear when it turns the same way as the polygon and none of
    the other corners lie inside its triangle }
  function IsEar(I: Integer): Boolean;
  var
    A, B, C, P: TVec2;
    D1, D2, D3: Double;
    J: Integer;
  begin
    A := V[(I + Remain - 1) mod Remain];
    B := V[I];
    C := V[(I + 1) mod Remain];
    if TriangleCross(A, B, C) * Sign <= 0 then
      Exit(False);
    for J := 0 to Remain - 1 do
    begin
      P := V[J];
      { Corners of the triangle, and points which share their place, do not count }
      if ((Abs(P.X - A.X) < Near) and (Abs(P.Y - A.Y) < Near)) or
        ((Abs(P.X - B.X) < Near) and (Abs(P.Y - B.Y) < Near)) or
        ((Abs(P.X - C.X) < Near) and (Abs(P.Y - C.Y) < Near)) then
        Continue;
      D1 := TriangleCross(A, B, P) * Sign;
      D2 := TriangleCross(B, C, P) * Sign;
      D3 := TriangleCross(C, A, P) * Sign;
      if (D1 >= 0) and (D2 >= 0) and (D3 >= 0) then
        Exit(False);
    end;
    Result := True;
  end;

  procedure Clip(I: Integer);
  var
    J: Integer;
  begin
    T[Tris * 3] := V[(I + Remain - 1) mod Remain];
    T[Tris * 3 + 1] := V[I];
    T[Tris * 3 + 2] := V[(I + 1) mod Remain];
    Inc(Tris);
    for J := I to Remain - 2 do
      V[J] := V[J + 1];
    Dec(Remain);
  end;

var
  Area: Double;
  I, Ear: Integer;
begin
  Result := nil;
  if (Points = nil) or (Count < 3) then
    Exit;
  { Copy the points, without those which repeat the point before }
  SetLength(V, Count);
  Remain := 0;
  for I := 0 to Count - 1 do
  begin
    if (Remain > 0) and (Abs(Points.X - V[Remain - 1].X) < Near) and
      (Abs(Points.Y - V[Remain - 1].Y) < Near) then
    begin
      Inc(Points);
      Continue;
    end;
    V[Remain] := Points^;
    Inc(Points);
    Inc(Remain);
  end;
  if (Remain > 1) and (Abs(V[0].X - V[Remain - 1].X) < Near) and
    (Abs(V[0].Y - V[Remain - 1].Y) < Near) then
    Dec(Remain);
  if Remain < 3 then
    Exit;
  { The sign of the area tells which way the polygon is wound }
  Area := 0;
  for I := 0 to Remain - 1 do
    Area := Area + V[I].X * V[(I + 1) mod Remain].Y - V[(I + 1) mod Remain].X * V[I].Y;
  if Area >= 0 then
    Sign := 1
  else
    Sign := -1;
  SetLength(T, (Remain - 2) * 3);
  Tris := 0;
  while Remain > 3 do
  begin
    Ear := -1;
    for I := 0 to Remain - 1 do
      if IsEar(I) then
      begin
        Ear := I;
        Break;
      end;
    { A polygon whose edges cross may have no ear. A corner which turns the
      right way is clipped instead, or failing that any corner, so that the
      work always ends. }
    if Ear < 0 then
      for I := 0 to Remain - 1 do
        if TriangleCross(V[(I + Remain - 1) mod Remain], V[I], V[(I + 1) mod Remain]) * Sign > 0 then
        begin
          Ear := I;
          Break;
        end;
    if Ear < 0 then
      Ear := 0;
    Clip(Ear);
  end;
  Clip(1);
  SetLength(T, Tris * 3);
  Result := T;
end;

function Triangulate(const Points: TVec2Array): TVec2Array;
begin
  if Length(Points) < 3 then
    Result := nil
  else
    Result := Triangulate(@Points[0], Length(Points));
end;

function PolygonArea(Points: PVec2; Count: Integer): Float;
var
  Prior: PVec2;
  Sum: Double;
  I: Integer;
begin
  if (Points = nil) or (Count < 3) then
    Exit(0);
  { Start with the edge which joins the last point to the first }
  Prior := Points;
  Inc(Prior, Count - 1);
  Sum := 0;
  for I := 0 to Count - 1 do
  begin
    Sum := Sum + Prior.X * Points.Y - Points.X * Prior.Y;
    Prior := Points;
    Inc(Points);
  end;
  Result := Abs(Sum) / 2;
end;

function PolygonArea(const Points: TVec2Array): Float;
begin
  if Length(Points) < 3 then
    Result := 0
  else
    Result := PolygonArea(@Points[0], Length(Points));
end;

function PointInPolygon(const P: TVec2; Points: PVec2; Count: Integer): Boolean;
var
  Prior: PVec2;
  I: Integer;
begin
  Result := False;
  if (Points = nil) or (Count < 3) then
    Exit;
  { Count the edges crossed by a ray cast from the point to the right, flipping
    the result for each one, starting with the edge from the last point }
  Prior := Points;
  Inc(Prior, Count - 1);
  for I := 0 to Count - 1 do
  begin
    if ((Points.Y <= P.Y) and (P.Y < Prior.Y)) or
      ((Prior.Y <= P.Y) and (P.Y < Points.Y)) then
      if P.X < (Prior.X - Points.X) * (P.Y - Points.Y) /
        (Prior.Y - Points.Y) + Points.X then
        Result := not Result;
    Prior := Points;
    Inc(Points);
  end;
end;

function PointInPolygon(const P: TVec2; const Points: TVec2Array): Boolean;
begin
  if Length(Points) < 3 then
    Result := False
  else
    Result := PointInPolygon(P, @Points[0], Length(Points));
end;

end.

