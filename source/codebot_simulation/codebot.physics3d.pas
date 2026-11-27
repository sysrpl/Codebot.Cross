(********************************************************)
(*                                                      *)
(*  Codebot Pascal Library                              *)
(*  http://cross.codebot.org                            *)
(*  Modified October 2026                               *)
(*                                                      *)
(********************************************************)

{ Codebot.Physics3D assists in using the Jolt Physics library for 3D physics.

  It exposes the flat C API of Codebot.Interop.Jolt as a collection of record
  types. Each record holds one field, Ref, which is the opaque handle used by
  the C API, such as JPH_PhysicsSystem, JPH_Shape, and JPH_Body. The records
  convert to and from the handles implicitly and can be freely interchanged
  with the functions of Codebot.Interop.Jolt without penalty.

  Jolt owns its objects and manages their state and relationships, so
  nothing is duplicated in Pascal. A record is only a typed view of a handle.

  Ownership

  Shapes, paths, joints, and group filters are reference counted by
  Jolt, and their records, TShape, TPath, TJoint, and TGroupFilter,
  manage those references for you, the way interfaces do. A record holds one
  reference to its object. Copying the record adds a reference, and when the
  record goes out of scope or is overwritten its reference is released. An
  object is freed when the last reference to it is released, whether that
  reference belongs to a record or to Jolt, such as the references a body
  keeps to its shape and a joint keeps to its path.

  So a shape can be made and handed to a body in one line, and lives as long
  as the body uses it:

      Body := Space.NewBody(NewBox(0.5, 0.5, 0.5), 0, 10, 0);

  Free, or assigning nil, releases the reference of a record at once, rather
  than waiting for it to go out of scope. Free on a joint also removes it from its
  space. A joint made by TSpace.NewJoint is kept by the space,
  so the record returned only needs to be kept to change the joint
  later or to remove it. A joint is in at most one space, adding a joint
  which is already in a space does nothing, and removing one which is not
  in the space does nothing.

  TSpace, TBody, and TStateRecorder are not reference counted. A space and a
  state recorder are freed by calling Free, and a body by calling Free or by
  freeing its space. Copies of a TBody refer to nothing valid once the body
  is freed. Freeing a body removes the joints in its space which hold it,
  but a joint removed with RemoveJoint and kept still holds the body, and
  must not be added again. The views of a joint as its kind, such as
  THingeJoint from AsHinge, hold no reference, so keep the TJoint
  while using them.

  Consider the C API needed to drop a ball:

      JPH_BodySettingsInit(Settings);
      Settings.Shape := Ball;
      Settings.Position := Vec3(0, 10, 0);
      Body := JPH_BodyCreate(Space, Settings, True);

  Using records this becomes:

      Body := Space.NewBody(Ball, Vec3(0, 10, 0));

  As a further example, to list all bodies in a system you may write:

      for Body in Space.Bodies do

  Floating point values are single precision, and vectors, quaternions, and
  matrices are the TVec3, TQuaternion, and TMatrix4x4 types from
  Codebot.Geometry. Jolt is started the first time a space, shape, path,
  group filter, or state recorder is created, and stopped when the unit is
  finalized if it was started, so including the unit alone does nothing. }
{ <include docs/codebot.physics3d.txt> }
unit Codebot.Physics3D;

{$i simulation.inc}

interface

uses
  Codebot.System,
  Codebot.Geometry,
  Codebot.Interop.Jolt;

type
  { TSpaceSettings describes a physics system to create }
  TSpaceSettings = JPH_PhysicsSystemSettings;
  { TPhysicsSettings tune the simulation of a system, such as the solver
    steps and when bodies go to sleep }
  TPhysicsSettings = JPH_PhysicsSettings;
  { TBodySettings describes a body to create }
  TBodySettings = JPH_BodySettings;
  { TContact describes two bodies touching }
  TContact = JPH_Contact;
  { TContactCallbacks are called as bodies start touching, keep touching, and
    stop touching }
  TContactCallbacks = JPH_ContactCallbacks;
  { TRayHit describes where a ray hit a body }
  TRayHit = JPH_RayHit;
  { TShapeCastHit describes where a shape cast hit a body }
  TShapeCastHit = JPH_ShapeCastHit;
  { TCollideShapeHit describes where a shape overlaps a body }
  TCollideShapeHit = JPH_CollideShapeHit;
  { TPointHit describes a body containing a point }
  TPointHit = JPH_PointHit;
  { TBroadPhaseHit describes a body whose bounding box a ray or a box cast
    hit }
  TBroadPhaseHit = JPH_BroadPhaseHit;
  { TActivationCallbacks are called as bodies wake and go to sleep }
  TActivationCallbacks = JPH_ActivationCallbacks;
  { TContactSettings is how a contact behaves, which the added and persisted
    contact callbacks may change }
  TContactSettings = JPH_ContactSettings;
  { TQueryFilter decides which bodies and sub shapes a query tests }
  TQueryFilter = JPH_QueryFilter;
  { Pointer to a TQueryFilter, or nil to test every body }
  PQueryFilter = ^TQueryFilter;
  { TRayCastSettings, TShapeCastSettings, and TCollideShapeSettings tune
    queries }
  TRayCastSettings = JPH_RayCastSettings;
  PRayCastSettings = ^TRayCastSettings;
  TShapeCastSettings = JPH_ShapeCastSettings;
  PShapeCastSettings = ^TShapeCastSettings;
  TCollideShapeSettings = JPH_CollideShapeSettings;
  PCollideShapeSettings = ^TCollideShapeSettings;
  { The settings of the shapes made from settings, which hold their points,
    triangles, samples, and materials as pointers, so keep those until the
    shape is made }
  TConvexHullSettings = JPH_ConvexHullShapeSettings;
  TMeshSettings = JPH_MeshShapeSettings;
  THeightFieldSettings = JPH_HeightFieldShapeSettings;
  { TCollisionGroup is the collision group of a body }
  TCollisionGroup = JPH_CollisionGroup;
  { TSubShapeSettings places a shape inside a compound shape }
  TSubShapeSettings = JPH_SubShapeSettings;
  { TTraceFunc receives the messages the physics library writes }
  TTraceFunc = JPH_TraceFunc;
  { TCombineFunc combines the friction or restitution of two bodies where
    they touch }
  TCombineFunc = JPH_CombineFunc;
  { TStepFunc is called at the start of every collision step }
  TStepFunc = JPH_StepFunc;
  { TStepListener is a step function added to a system, which removes it }
  TStepListener = JPH_StepListener;
  { TSimShapeFilterFunc decides whether a sub shape of one body collides with
    a sub shape of another }
  TSimShapeFilterFunc = JPH_SimShapeFilterFunc;

  { TShapeKind is the kind of a shape }
  TShapeKind = LongWord;

const
  shapeOther = JPH_SHAPE_OTHER;
  shapeSphere = JPH_SHAPE_SPHERE;
  shapeBox = JPH_SHAPE_BOX;
  shapeCapsule = JPH_SHAPE_CAPSULE;
  shapeCylinder = JPH_SHAPE_CYLINDER;
  shapeConvexHull = JPH_SHAPE_CONVEX_HULL;
  shapePlane = JPH_SHAPE_PLANE;
  shapeTriangle = JPH_SHAPE_TRIANGLE;
  shapeTaperedCapsule = JPH_SHAPE_TAPERED_CAPSULE;
  shapeTaperedCylinder = JPH_SHAPE_TAPERED_CYLINDER;
  shapeMesh = JPH_SHAPE_MESH;
  shapeHeightField = JPH_SHAPE_HEIGHT_FIELD;
  shapeStaticCompound = JPH_SHAPE_STATIC_COMPOUND;
  shapeMutableCompound = JPH_SHAPE_MUTABLE_COMPOUND;
  shapeRotatedTranslated = JPH_SHAPE_ROTATED_TRANSLATED;
  shapeScaled = JPH_SHAPE_SCALED;
  shapeOffsetCenterOfMass = JPH_SHAPE_OFFSET_CENTER_OF_MASS;
  shapeEmpty = JPH_SHAPE_EMPTY;

  { A height field sample which leaves a hole }
  HeightFieldNoCollision = JPH_HEIGHT_FIELD_NO_COLLISION;

  { How faces seen from behind are treated by queries }
  backFaceIgnore = JPH_BACK_FACE_IGNORE;
  backFaceCollide = JPH_BACK_FACE_COLLIDE;

  { Which edges of meshes are collided with }
  activeEdgeCollideOnlyWithActive = JPH_ACTIVE_EDGE_COLLIDE_ONLY_WITH_ACTIVE;
  activeEdgeCollideWithAll = JPH_ACTIVE_EDGE_COLLIDE_WITH_ALL;

  { How a mesh is built }
  buildFavorRuntimePerformance = JPH_BUILD_FAVOR_RUNTIME_PERFORMANCE;
  buildFavorBuildSpeed = JPH_BUILD_FAVOR_BUILD_SPEED;

  { What a contact validate callback returns }
  validateAcceptAllContacts = JPH_VALIDATE_ACCEPT_ALL_CONTACTS;
  validateAcceptContact = JPH_VALIDATE_ACCEPT_CONTACT;
  validateRejectContact = JPH_VALIDATE_REJECT_CONTACT;
  validateRejectAllContacts = JPH_VALIDATE_REJECT_ALL_CONTACTS;

type
  { TMotionType is whether a body is static, kinematic, or dynamic }
  TMotionType = LongWord;

const
  motionStatic = JPH_MOTION_STATIC;
  motionKinematic = JPH_MOTION_KINEMATIC;
  motionDynamic = JPH_MOTION_DYNAMIC;

type
  { TMotionQuality is how well a body detects collisions when it moves fast }
  TMotionQuality = LongWord;

const
  qualityDiscrete = JPH_QUALITY_DISCRETE;
  qualityLinearCast = JPH_QUALITY_LINEAR_CAST;

type
  { TAllowedDOFs are the degrees of freedom a body may move in, combined
    with or }
  TAllowedDOFs = LongWord;

const
  dofNone = JPH_DOF_NONE;
  dofTranslationX = JPH_DOF_TRANSLATION_X;
  dofTranslationY = JPH_DOF_TRANSLATION_Y;
  dofTranslationZ = JPH_DOF_TRANSLATION_Z;
  dofRotationX = JPH_DOF_ROTATION_X;
  dofRotationY = JPH_DOF_ROTATION_Y;
  dofRotationZ = JPH_DOF_ROTATION_Z;
  dofAll = JPH_DOF_ALL;
  dofPlane2D = JPH_DOF_PLANE_2D;

  { How the mass and inertia of a body are found }
  overrideCalculateMassAndInertia = JPH_OVERRIDE_CALCULATE_MASS_AND_INERTIA;
  overrideCalculateInertia = JPH_OVERRIDE_CALCULATE_INERTIA;
  overrideMassAndInertiaProvided = JPH_OVERRIDE_MASS_AND_INERTIA_PROVIDED;

  { A collision group or sub group which is not set }
  InvalidGroup = JPH_INVALID_GROUP;

  { What is saved by TSpace.SaveState, combined with or }
  stateNone = JPH_STATE_NONE;
  stateGlobal = JPH_STATE_GLOBAL;
  stateBodies = JPH_STATE_BODIES;
  stateContacts = JPH_STATE_CONTACTS;
  stateConstraints = JPH_STATE_CONSTRAINTS;
  stateAll = JPH_STATE_ALL;

  { The object layers of a system created with the default settings }
  layerNonMoving = JPH_LAYER_NON_MOVING;
  layerMoving = JPH_LAYER_MOVING;

  { The convex radius Jolt uses when none is given }
  DefaultConvexRadius = JPH_DEFAULT_CONVEX_RADIUS;

type
  { The kind of a joint }
  TJointKind = LongWord;

const
  jointFixed = JPH_CONSTRAINT_FIXED;
  jointPoint = JPH_CONSTRAINT_POINT;
  jointHinge = JPH_CONSTRAINT_HINGE;
  jointSlider = JPH_CONSTRAINT_SLIDER;
  jointDistance = JPH_CONSTRAINT_DISTANCE;
  jointCone = JPH_CONSTRAINT_CONE;
  jointSwingTwist = JPH_CONSTRAINT_SWING_TWIST;
  jointSixDOF = JPH_CONSTRAINT_SIX_DOF;
  jointPath = JPH_CONSTRAINT_PATH;
  jointRackAndPinion = JPH_CONSTRAINT_RACK_AND_PINION;
  jointGear = JPH_CONSTRAINT_GEAR;
  jointPulley = JPH_CONSTRAINT_PULLEY;

  { What a motor drives toward }
  motorOff = JPH_MOTOR_OFF;
  motorVelocity = JPH_MOTOR_VELOCITY;
  motorPosition = JPH_MOTOR_POSITION;
  motorPositionAndVelocity = JPH_MOTOR_POSITION_AND_VELOCITY;

  { The space the points and axes of joint settings are given in }
  spaceLocal = JPH_SPACE_LOCAL_TO_BODY_COM;
  spaceWorld = JPH_SPACE_WORLD;

  { The axes of a six degrees of freedom joint }
  axisTranslationX = JPH_AXIS_TRANSLATION_X;
  axisTranslationY = JPH_AXIS_TRANSLATION_Y;
  axisTranslationZ = JPH_AXIS_TRANSLATION_Z;
  axisRotationX = JPH_AXIS_ROTATION_X;
  axisRotationY = JPH_AXIS_ROTATION_Y;
  axisRotationZ = JPH_AXIS_ROTATION_Z;

  { How a spring is given }
  springFrequencyAndDamping = JPH_SPRING_FREQUENCY_AND_DAMPING;
  springStiffnessAndDamping = JPH_SPRING_STIFFNESS_AND_DAMPING;
  springMassNormalizedStiffnessAndDamping = JPH_SPRING_MASS_NORMALIZED_STIFFNESS_AND_DAMPING;

  { How the swing of a swing twist or six degrees of freedom joint is
    limited }
  swingCone = JPH_SWING_CONE;
  swingPyramid = JPH_SWING_PYRAMID;

  { How a path joint limits the rotation of its second body }
  pathRotationFree = JPH_PATH_ROTATION_FREE;
  pathRotationAroundTangent = JPH_PATH_ROTATION_AROUND_TANGENT;
  pathRotationAroundNormal = JPH_PATH_ROTATION_AROUND_NORMAL;
  pathRotationAroundBinormal = JPH_PATH_ROTATION_AROUND_BINORMAL;
  pathRotationToPath = JPH_PATH_ROTATION_TO_PATH;
  pathRotationFullyConstrained = JPH_PATH_ROTATION_FULLY_CONSTRAINED;

type
  { TSpringSettings is a spring which makes a limit or a motor soft }
  TSpringSettings = JPH_SpringSettings;
  { TMotorSettings is how hard a motor drives }
  TMotorSettings = JPH_MotorSettings;
  { The settings of each kind of joint, which mirror those of Jolt }
  TFixedJointSettings = JPH_FixedConstraintSettings;
  TPointJointSettings = JPH_PointConstraintSettings;
  TDistanceJointSettings = JPH_DistanceConstraintSettings;
  THingeJointSettings = JPH_HingeConstraintSettings;
  TSliderJointSettings = JPH_SliderConstraintSettings;
  TConeJointSettings = JPH_ConeConstraintSettings;
  TSwingTwistJointSettings = JPH_SwingTwistConstraintSettings;
  TSixDOFJointSettings = JPH_SixDOFConstraintSettings;
  TPathJointSettings = JPH_PathConstraintSettings;
  TGearJointSettings = JPH_GearConstraintSettings;
  TRackAndPinionJointSettings = JPH_RackAndPinionConstraintSettings;
  TPulleyJointSettings = JPH_PulleyConstraintSettings;

{ Settings for creating a physics system filled with their defaults, which
  can be changed before creating a system }
function NewSpaceSettings: TSpaceSettings;
{ Settings for a dynamic body filled with their defaults, which can be
  changed before creating a body. The settings hold the shape of the body
  without a reference, so keep the shape until the body is made. }
function NewBodySettings: TBodySettings;

{ Settings for each kind of joint filled with the defaults of Jolt,
  which can be changed before creating a joint. Points and axes are in
  world space by default. The overloads also set the points and axes which
  are most often given, using the same point and axes for both bodies. }

{ Settings to glue two bodies together }
function NewFixedSettings: TFixedJointSettings; overload;
{ Settings to glue two bodies together at a point }
function NewFixedSettings(const Point: TVec3): TFixedJointSettings; overload;
{ Settings to join two bodies at a point they turn around }
function NewPointSettings: TPointJointSettings; overload;
{ Settings to join two bodies at Point }
function NewPointSettings(const Point: TVec3): TPointJointSettings; overload;
{ Settings to keep two points a distance apart }
function NewDistanceSettings: TDistanceJointSettings; overload;
{ Settings to keep Point1 on body 1 and Point2 on body 2 the distance apart
  they start at }
function NewDistanceSettings(const Point1, Point2: TVec3): TDistanceJointSettings; overload;
{ Settings to let two bodies turn around one axis }
function NewHingeSettings: THingeJointSettings; overload;
{ Settings for a hinge at Point turning around HingeAxis, with NormalAxis at
  a right angle to it }
function NewHingeSettings(const Point, HingeAxis, NormalAxis: TVec3): THingeJointSettings; overload;
{ Settings to let two bodies slide along one axis }
function NewSliderSettings: TSliderJointSettings; overload;
{ Settings for a slider at Point sliding along SliderAxis, with NormalAxis at
  a right angle to it }
function NewSliderSettings(const Point, SliderAxis, NormalAxis: TVec3): TSliderJointSettings; overload;
{ Settings to keep the twist axis of body 2 within a cone }
function NewConeSettings: TConeJointSettings; overload;
{ Settings for a cone at Point around TwistAxis, with half its angle in
  radians }
function NewConeSettings(const Point, TwistAxis: TVec3; HalfConeAngle: Float): TConeJointSettings; overload;
{ Settings to limit the swing and twist of two bodies joined at a point }
function NewSwingTwistSettings: TSwingTwistJointSettings; overload;
{ Settings for a swing twist joint at Position around TwistAxis, with
  PlaneAxis at a right angle to it }
function NewSwingTwistSettings(const Position, TwistAxis, PlaneAxis: TVec3): TSwingTwistJointSettings; overload;
{ Settings to limit each axis of body 2 against body 1 }
function NewSixDOFSettings: TSixDOFJointSettings; overload;
{ Settings for a six degrees of freedom joint at Position }
function NewSixDOFSettings(const Position: TVec3): TSixDOFJointSettings; overload;
{ Settings to keep body 2 on a path fixed to body 1. The settings hold the
  path without a reference, so keep the path until the joint is made. }
function NewPathSettings: TPathJointSettings;
{ Settings to couple the rotation of two hinged bodies }
function NewGearSettings: TGearJointSettings; overload;
{ Settings for gears turning around HingeAxis1 and HingeAxis2, where gear 1
  turns Ratio times for each turn of gear 2 }
function NewGearSettings(const HingeAxis1, HingeAxis2: TVec3; Ratio: Float): TGearJointSettings; overload;
{ Settings for gears turning around HingeAxis1 and HingeAxis2, with the ratio
  set from the number of teeth on each gear }
function NewGearSettings(const HingeAxis1, HingeAxis2: TVec3;
  TeethGear1, TeethGear2: Integer): TGearJointSettings; overload;
{ Settings to couple the rotation of a pinion to the sliding of a rack }
function NewRackAndPinionSettings: TRackAndPinionJointSettings; overload;
{ Settings for a pinion turning around HingeAxis and a rack sliding along
  SliderAxis, where the pinion turns Ratio radians for each meter the rack
  moves }
function NewRackAndPinionSettings(const HingeAxis, SliderAxis: TVec3; Ratio: Float): TRackAndPinionJointSettings; overload;
{ Settings for a pinion and a rack, with the ratio set from the number of
  teeth and length of the rack and the number of teeth of the pinion }
function NewRackAndPinionSettings(const HingeAxis, SliderAxis: TVec3; TeethRack: Integer; RackLength: Float;
  TeethPinion: Integer): TRackAndPinionJointSettings; overload;
{ Settings to hang two bodies from two fixed points on one rope }
function NewPulleySettings: TPulleyJointSettings; overload;
{ Settings for a rope from BodyPoint1 over FixedPoint1 and FixedPoint2 down
  to BodyPoint2 }
function NewPulleySettings(const BodyPoint1, FixedPoint1, BodyPoint2,
  FixedPoint2: TVec3): TPulleyJointSettings; overload;

{ TSixDOFJointSettingsHelper makes the axes of six degrees of freedom
  settings free, fixed, or limited, where an axis is one of the axis
  constants }

type
  TSixDOFJointSettingsHelper = record helper for TSixDOFJointSettings
  public
    { Let an axis move freely }
    procedure MakeFreeAxis(Axis: LongWord);
    { Stop an axis from moving }
    procedure MakeFixedAxis(Axis: LongWord);
    { Let an axis move between Min and Max }
    procedure SetLimitedAxis(Axis: LongWord; Min, Max: Float);
    { True if an axis moves freely }
    function IsFreeAxis(Axis: LongWord): Boolean;
    { True if an axis can not move }
    function IsFixedAxis(Axis: LongWord): Boolean;
  end;

{ TGearJointSettingsHelper sets the ratio of gear settings }

  TGearJointSettingsHelper = record helper for TGearJointSettings
  public
    { Set the ratio from the number of teeth on each gear }
    procedure SetRatio(TeethGear1, TeethGear2: Integer);
  end;

{ TRackAndPinionJointSettingsHelper sets the ratio of rack and pinion
  settings }

  TRackAndPinionJointSettingsHelper = record helper for TRackAndPinionJointSettings
  public
    { Set the ratio from the number of teeth and length of the rack and the
      number of teeth of the pinion }
    procedure SetRatio(TeethRack: Integer; RackLength: Float; TeethPinion: Integer);
  end;

{ A query filter which tests every body }
function NewQueryFilter: TQueryFilter; overload;
{ A query filter which tests only the bodies a body in an object layer
  collides with }
function NewQueryFilter(ObjectLayer: LongWord): TQueryFilter; overload;
{ Ray cast, shape cast, and collide shape settings filled with the defaults
  of Jolt }
function NewRayCastSettings: TRayCastSettings;
function NewShapeCastSettings: TShapeCastSettings;
function NewCollideShapeSettings: TCollideShapeSettings;
{ Settings for convex hulls, meshes, and height fields filled with the
  defaults of Jolt }
function NewConvexHullSettings: TConvexHullSettings;
function NewMeshSettings: TMeshSettings;
function NewHeightFieldSettings: THeightFieldSettings;

{ The version of the physics library as major shl 16 or minor shl 8 or
  patch }
function PhysicsVersion: LongWord;
{ Receive the messages the physics library writes, or pass nil to ignore
  them }
procedure SetPhysicsTrace(Func: TTraceFunc);

{ TGroupFilter is a reference counted filter which decides whether two bodies
  in the same collision group collide. A group filter table lets sub groups
  collide or not. }

type
  TGroupFilter = record
  public
    Ref: JPH_GroupFilter;
    class operator Implicit(const Value: TGroupFilter): JPH_GroupFilter; inline;
    class operator Implicit(const Value: JPH_GroupFilter): TGroupFilter;
    class operator Initialize(var Value: TGroupFilter);
    class operator Finalize(var Value: TGroupFilter);
    class operator AddRef(var Value: TGroupFilter);
    class operator Copy(constref Source: TGroupFilter; var Dest: TGroupFilter);
    class operator Equal(const A, B: TGroupFilter): Boolean; inline;
    class operator NotEqual(const A, B: TGroupFilter): Boolean; inline;
  private
    procedure Own(Value: JPH_GroupFilter);
    procedure Share(Value: JPH_GroupFilter);
  public
    { Release the reference held by this record. The filter is freed when no
      references are left, and bodies keep references of their own. }
    procedure Free;
    { True if this refers to nothing }
    function IsNil: Boolean; inline;
    { Stop two sub groups of a table from colliding }
    procedure DisableCollision(SubGroup1, SubGroup2: LongWord);
    { Let two sub groups of a table collide }
    procedure EnableCollision(SubGroup1, SubGroup2: LongWord);
    { True if two sub groups of a table collide }
    function IsCollisionEnabled(SubGroup1, SubGroup2: LongWord): Boolean;
  end;

{ Create a group filter table for a number of sub groups, where every sub
  group collides with every other }
function NewGroupFilterTable(SubGroupCount: LongWord): TGroupFilter;
{ A collision group with a filter, a group, and a sub group }
function CollisionGroup(Filter: TGroupFilter; GroupID: LongWord;
  SubGroupID: LongWord = InvalidGroup): TCollisionGroup; overload;
{ A collision group which is not set, so the body collides with every body }
function CollisionGroup: TCollisionGroup; overload;

{ TStateRecorder holds the saved state of a physics system or a body }

type
  TStateRecorder = record
  public
    Ref: JPH_StateRecorder;
    class operator Implicit(const Value: TStateRecorder): JPH_StateRecorder; inline;
    class operator Implicit(const Value: JPH_StateRecorder): TStateRecorder; inline;
  private
    function GetDataSize: LongWord;
    function GetEOF: Boolean;
    function GetFailed: Boolean;
    function GetValidating: Boolean;
    procedure SetValidating(Value: Boolean);
  public
    { Free the state recorder }
    procedure Free;
    { True if this refers to nothing }
    function IsNil: Boolean; inline;
    { Go back to the start, so what was saved can be restored }
    procedure Rewind;
    { Remove everything saved }
    procedure Clear;
    { A copy of the bytes saved }
    function GetData: TArray<Byte>;
    { Replace what is saved with bytes, and go back to the start }
    procedure SetData(const Data: array of Byte);
    { True if another recorder holds the same bytes }
    function IsEqual(Reference: TStateRecorder): Boolean;
    { The number of bytes saved }
    property DataSize: LongWord read GetDataSize;
    { True when reading has passed the end }
    property EOF: Boolean read GetEOF;
    { True when reading or writing failed }
    property Failed: Boolean read GetFailed;
    { When validating, restoring compares the state with what is saved
      instead of changing it, and writes the differences as trace messages }
    property Validating: Boolean read GetValidating write SetValidating;
  end;

{ Create an empty state recorder }
function NewStateRecorder: TStateRecorder;

{ TPhysicsMaterial is the reference counted material of a shape, or of the
  triangles of a mesh or height field, which manages its reference like
  TShape. Jolt gives a material only a name and a color, so anything else,
  such as a friction, is kept by the program for each material, found from
  the sub shape a body was hit on. }

type
  TPhysicsMaterial = record
  public
    Ref: JPH_PhysicsMaterial;
    class operator Implicit(const Value: TPhysicsMaterial): JPH_PhysicsMaterial; inline;
    class operator Implicit(const Value: JPH_PhysicsMaterial): TPhysicsMaterial;
    class operator Initialize(var Value: TPhysicsMaterial);
    class operator Finalize(var Value: TPhysicsMaterial);
    class operator AddRef(var Value: TPhysicsMaterial);
    class operator Copy(constref Source: TPhysicsMaterial; var Dest: TPhysicsMaterial);
    class operator Equal(const A, B: TPhysicsMaterial): Boolean; inline;
    class operator NotEqual(const A, B: TPhysicsMaterial): Boolean; inline;
  private
    procedure Own(Value: JPH_PhysicsMaterial);
    procedure Share(Value: JPH_PhysicsMaterial);
    function GetName: string;
    function GetColor: LongWord;
  public
    { Release the reference held by this record at once }
    procedure Free;
    { True if this refers to nothing }
    function IsNil: Boolean; inline;
    { The name of the material }
    property Name: string read GetName;
    { The color of the material, red in the low byte and alpha in the high
      byte }
    property Color: LongWord read GetColor;
  end;

{ Create a material with a name and a color, red in the low byte and alpha in
  the high byte }
function NewPhysicsMaterial(const Name: string; Color: LongWord = $FF808080): TPhysicsMaterial;

type

{ TShape is the reference counted collision shape of one or more bodies }

  TShape = record
  public
    Ref: JPH_Shape;
    class operator Implicit(const Value: TShape): JPH_Shape; inline;
    class operator Implicit(const Value: JPH_Shape): TShape;
    class operator Initialize(var Value: TShape);
    class operator Finalize(var Value: TShape);
    class operator AddRef(var Value: TShape);
    class operator Copy(constref Source: TShape; var Dest: TShape);
    class operator Equal(const A, B: TShape): Boolean; inline;
    class operator NotEqual(const A, B: TShape): Boolean; inline;
  private
    procedure Own(Value: JPH_Shape);
    procedure Share(Value: JPH_Shape);
    function GetKind: TShapeKind;
    function GetVolume: Float;
    function GetCenterOfMass: TVec3;
    function GetSubShapeCount: Integer;
    function GetSubShape(Index: Integer): TSubShapeSettings;
    function GetInnerShape: TShape;
    function GetTranslation: TVec3;
    function GetRotation: TQuaternion;
    function GetScale: TVec3;
    function GetOffset: TVec3;
    function GetDensity: Float;
    procedure SetDensity(Value: Float);
    function GetMaterial: TPhysicsMaterial;
    procedure SetMaterial(const Value: TPhysicsMaterial);
    function GetUserData: UInt64;
    procedure SetUserData(Value: UInt64);
    function GetMustBeStatic: Boolean;
    function GetInnerRadius: Float;
    function GetSampleCount: Integer;
    function GetBlockSize: Integer;
    function GetMinHeightValue: Float;
    function GetMaxHeightValue: Float;
  public
    { Release the reference held by this record. The shape is freed when no
      references are left, and bodies keep references of their own. }
    procedure Free;
    { True if this refers to nothing }
    function IsNil: Boolean; inline;
    { The bounding box of the shape around its center of mass }
    procedure GetBounds(out Min, Max: TVec3);
    { Add a shape to a mutable compound shape, returning its index }
    function AddShape(const Position: TVec3; const Rotation: TQuaternion; Shape: TShape;
      UserData: LongWord = 0): Integer;
    { Remove a shape from a mutable compound shape }
    procedure RemoveShape(Index: Integer);
    { Move a shape of a mutable compound shape }
    procedure ModifyShape(Index: Integer; const Position: TVec3; const Rotation: TQuaternion); overload;
    { Move and replace a shape of a mutable compound shape }
    procedure ModifyShape(Index: Integer; const Position: TVec3; const Rotation: TQuaternion;
      Shape: TShape); overload;
    { Move the shapes of a mutable compound shape so its center of mass is at
      its origin again. Call TBody.NotifyShapeChanged for each body using it
      after changing it. }
    procedure AdjustCenterOfMass;
    { The mass and inertia of the shape from its density }
    procedure GetMassProperties(out Mass: Float; out Inertia: TMatrix4x4);
    { The bounding box of the shape, scaled, at a center of mass transform }
    procedure GetWorldBounds(const Transform: TMatrix4x4; const Scale: TVec3; out Min, Max: TVec3);
    { The innermost shape a sub shape ID leads to, with the part of the ID
      left for that shape }
    function LeafShape(SubShapeID: LongWord; out Remainder: LongWord): TShape;
    { The material of a sub shape }
    function MaterialOf(SubShapeID: LongWord): TPhysicsMaterial;
    { The normal of the face of a sub shape at a point on its surface,
      relative to the center of mass }
    function SurfaceNormal(SubShapeID: LongWord; const LocalPosition: TVec3): TVec3;
    { The vertices of the face of a sub shape most facing along Direction,
      for the shape scaled at a center of mass transform }
    function SupportingFace(SubShapeID: LongWord; const Direction, Scale: TVec3;
      const Transform: TMatrix4x4): TArray<TVec3>;
    { How much of the shape, scaled at a center of mass transform, is below
      the plane where PlaneNormal.Dot(P) + PlaneConstant is 0 }
    procedure GetSubmergedVolume(const Transform: TMatrix4x4; const Scale, PlaneNormal: TVec3;
      PlaneConstant: Float; out TotalVolume, SubmergedVolume: Float; out CenterOfBuoyancy: TVec3);
    { Cast a ray at the shape relative to its center of mass, returning true
      with the fraction along the ray and the sub shape hit }
    function CastRay(const Origin, Direction: TVec3; out Fraction: Float; out SubShapeID: LongWord): Boolean;
    { True if a point relative to the center of mass is inside the shape }
    function CollidePoint(const Point: TVec3): Boolean;
    { A new shape which is this shape scaled, or a nil shape if it can not be
      scaled that way }
    function ScaleShape(const Scale: TVec3): TShape;
    { The triangles of the shape, scaled, three vertices each, relative to
      the origin of the shape as a body places it, so they can be drawn with
      the world transform of the body }
    function Triangles(const Scale: TVec3): TArray<TVec3>;
    { The index into the materials, and the number for your own use, of the
      triangle of a mesh shape a sub shape ID picks out }
    function MeshMaterialIndex(SubShapeID: LongWord): LongWord;
    function MeshTriangleUserData(SubShapeID: LongWord): LongWord;
    { The point of the sample at X and Y of a height field, relative to its
      center of mass }
    function HeightPosition(X, Y: Integer): TVec3;
    { True if the sample at X and Y of a height field is a hole }
    function IsNoCollision(X, Y: Integer): Boolean;
    { Drop a point relative to the center of mass straight down or up onto a
      height field, returning false if there is no surface under or over it }
    function ProjectOntoSurface(const LocalPosition: TVec3; out SurfacePosition: TVec3;
      out SubShapeID: LongWord): Boolean;
    { The heights of a SizeX by SizeY block of a height field, row by row }
    function GetHeights(X, Y, SizeX, SizeY: Integer): TArray<Single>;
    { Change the heights of a SizeX by SizeY block of a height field, row by
      row, within the range which can be stored. Tell each body using the
      shape with TBody.NotifyShapeChanged. }
    procedure SetHeights(X, Y, SizeX, SizeY: Integer; const Heights: array of Single;
      ActiveEdgeCosThresholdAngle: Float = 0.996195);
    { The material of the cell at X and Y of a height field }
    function HeightFieldMaterial(X, Y: Integer): TPhysicsMaterial;
    { The material indices of a SizeX by SizeY block of cells of a height
      field, row by row }
    function GetMaterials(X, Y, SizeX, SizeY: Integer): TArray<Byte>;
    { Change the material indices of a block of cells of a height field,
      keeping its list of materials, or giving a new list, returning false
      if the list is larger than the shape has room for }
    function SetMaterials(X, Y, SizeX, SizeY: Integer; const Indices: array of Byte): Boolean; overload;
    function SetMaterials(X, Y, SizeX, SizeY: Integer; const Indices: array of Byte;
      const Materials: array of TPhysicsMaterial): Boolean; overload;
    { The kind of the shape }
    property Kind: TShapeKind read GetKind;
    { The volume of the shape }
    property Volume: Float read GetVolume;
    { The center of mass of the shape }
    property CenterOfMass: TVec3 read GetCenterOfMass;
    { The number of shapes in a static or mutable compound shape }
    property SubShapeCount: Integer read GetSubShapeCount;
    { A shape in a compound shape, whose position is relative to the center
      of mass of the compound }
    property SubShapes[Index: Integer]: TSubShapeSettings read GetSubShape;
    { The shape inside a rotated and translated, scaled, or offset center of
      mass shape }
    property InnerShape: TShape read GetInnerShape;
    { The position and rotation of a rotated and translated shape }
    property Translation: TVec3 read GetTranslation;
    property Rotation: TQuaternion read GetRotation;
    { The scale of a scaled shape }
    property Scale: TVec3 read GetScale;
    { The center of mass offset of an offset center of mass shape }
    property Offset: TVec3 read GetOffset;
    { The density of a convex shape in kilograms per cubic meter, 1000 by
      default. Set it before bodies are made with the shape. }
    property Density: Float read GetDensity write SetDensity;
    { The material of a convex shape, or a nil material for the default }
    property Material: TPhysicsMaterial read GetMaterial write SetMaterial;
    { A number for your own use }
    property UserData: UInt64 read GetUserData write SetUserData;
    { True if only static bodies may use the shape }
    property MustBeStatic: Boolean read GetMustBeStatic;
    { The radius of the largest sphere which fits inside the shape }
    property InnerRadius: Float read GetInnerRadius;
    { The number of samples along each side and the size of a block of a
      height field }
    property SampleCount: Integer read GetSampleCount;
    property BlockSize: Integer read GetBlockSize;
    { The range of heights a height field can store }
    property MinHeightValue: Float read GetMinHeightValue;
    property MaxHeightValue: Float read GetMaxHeightValue;
  end;

{ Create a sphere }
function NewSphere(Radius: Float): TShape;
{ Create a box from half of its width, height, and depth }
function NewBox(const HalfExtent: TVec3; ConvexRadius: Float = DefaultConvexRadius): TShape; overload;
{ Create a box from half of its width, height, and depth along each axis }
function NewBox(HalfX, HalfY, HalfZ: Float; ConvexRadius: Float = DefaultConvexRadius): TShape; overload;
{ Create a capsule along the y axis, where HalfHeight is half the length
  of its cylinder part }
function NewCapsule(HalfHeight, Radius: Float): TShape;
{ Create a cylinder along the y axis }
function NewCylinder(HalfHeight, Radius: Float; ConvexRadius: Float = DefaultConvexRadius): TShape;
{ Create the convex hull of a number of points }
function NewConvexHull(const Points: array of TVec3;
  MaxConvexRadius: Float = DefaultConvexRadius): TShape; overload;
{ Create an infinite plane, solid on the side its normal points away
  from, where a point P is on the plane when Normal.Dot(P) + Constant is
  0. Collisions only happen within HalfExtent of the origin, and a body
  with a plane may only be static or kinematic. }
function NewPlane(const Normal: TVec3; Constant: Float; HalfExtent: Float = 1000): TShape; overload;
{ Create an infinite plane from the parts of its normal }
function NewPlane(NormalX, NormalY, NormalZ, Constant: Float; HalfExtent: Float = 1000): TShape; overload;
{ Create a triangle }
function NewTriangle(const V1, V2, V3: TVec3; ConvexRadius: Float = 0): TShape;
{ Create a capsule along the y axis whose top and bottom have different
  radii }
function NewTaperedCapsule(HalfHeight, TopRadius, BottomRadius: Float): TShape;
{ Create a cylinder along the y axis whose top and bottom have different
  radii }
function NewTaperedCylinder(HalfHeight, TopRadius, BottomRadius: Float;
  ConvexRadius: Float = DefaultConvexRadius): TShape;
{ Create a mesh of triangles, each given by three indices into vertices,
  which may only be used by static or kinematic bodies }
function NewMesh(const Vertices: array of TVec3; const Indices: array of LongWord): TShape; overload;
{ Create a height field of SampleCount by SampleCount heights, row by row
  along z, where a point is Offset + Scale * (x, height, z) and
  HeightFieldNoCollision leaves a hole. It may only be used by static or
  kinematic bodies. }
function NewHeightField(const Samples: array of Single; const Offset, Scale: TVec3;
  SampleCount: LongWord): TShape; overload;
{ Create a shape with no volume which collides with nothing }
function NewEmptyShape(const CenterOfMass: TVec3): TShape; overload;
{ Create a shape with no volume from the parts of its center of mass }
function NewEmptyShape(X, Y, Z: Float): TShape; overload;
{ Create a compound shape made of other shapes which can not be changed }
function NewStaticCompound(const SubShapes: array of TSubShapeSettings): TShape;
{ Create a compound shape made of other shapes which can be changed }
function NewMutableCompound(const SubShapes: array of TSubShapeSettings): TShape;
{ Create a shape which is another shape moved and turned }
function NewRotatedTranslated(Shape: TShape; const Position: TVec3;
  const Rotation: TQuaternion): TShape; overload;
{ Create a shape which is another shape moved to X, Y, Z and turned }
function NewRotatedTranslated(Shape: TShape; X, Y, Z: Float; const Rotation: TQuaternion): TShape; overload;
{ Create a shape which is another shape scaled along each axis }
function NewScaled(Shape: TShape; const Scale: TVec3): TShape; overload;
{ Create a shape which is another shape scaled by X, Y, and Z }
function NewScaled(Shape: TShape; X, Y, Z: Float): TShape; overload;
{ Create a shape which is another shape with its center of mass moved }
function NewOffsetCenterOfMass(Shape: TShape; const Offset: TVec3): TShape; overload;
{ Create a convex hull, mesh, or height field from settings, which hold
  their points, triangles, samples, and materials as pointers }
function NewConvexHull(const Settings: TConvexHullSettings): TShape; overload;
function NewMesh(const Settings: TMeshSettings): TShape; overload;
function NewHeightField(const Settings: THeightFieldSettings): TShape; overload;
{ Create a shape which is another shape with its center of mass moved by X,
  Y, and Z }
function NewOffsetCenterOfMass(Shape: TShape; X, Y, Z: Float): TShape; overload;
{ Place a shape inside a compound shape }
function SubShape(Shape: TShape; const Position: TVec3; const Rotation: TQuaternion;
  UserData: LongWord = 0): TSubShapeSettings;

type

{ TBody is a rigid body in a physics system }

  TBody = record
  public
    Ref: JPH_Body;
    class operator Implicit(const Value: TBody): JPH_Body; inline;
    class operator Implicit(const Value: JPH_Body): TBody; inline;
    class operator Equal(const A, B: TBody): Boolean; inline;
    class operator NotEqual(const A, B: TBody): Boolean; inline;
  private
    function GetSpace: JPH_PhysicsSystem;
    function GetID: LongWord;
    function GetUserData: Pointer;
    procedure SetUserData(Value: Pointer);
    function GetShape: TShape;
    procedure SetShape(const Value: TShape);
    function GetMotionType: TMotionType;
    procedure SetMotionType(Value: TMotionType);
    function GetObjectLayer: LongWord;
    procedure SetObjectLayer(Value: LongWord);
    function GetSensor: Boolean;
    procedure SetSensor(Value: Boolean);
    function GetActive: Boolean;
    procedure SetActive(Value: Boolean);
    function GetPosition: TVec3;
    procedure SetPosition(const Value: TVec3);
    function GetRotation: TQuaternion;
    procedure SetRotation(const Value: TQuaternion);
    function GetCenterOfMassPosition: TVec3;
    function GetWorldTransform: TMatrix4x4;
    function GetCenterOfMassTransform: TMatrix4x4;
    function GetLinearVelocity: TVec3;
    procedure SetLinearVelocity(const Value: TVec3);
    function GetAngularVelocity: TVec3;
    procedure SetAngularVelocity(const Value: TVec3);
    function GetFriction: Float;
    procedure SetFriction(Value: Float);
    function GetRestitution: Float;
    procedure SetRestitution(Value: Float);
    function GetGravityFactor: Float;
    procedure SetGravityFactor(Value: Float);
    function GetAllowSleeping: Boolean;
    procedure SetAllowSleeping(Value: Boolean);
    function GetCollisionGroup: TCollisionGroup;
    procedure SetCollisionGroup(const Value: TCollisionGroup);
    function GetCollideKinematicVsNonDynamic: Boolean;
    procedure SetCollideKinematicVsNonDynamic(Value: Boolean);
    function GetUseManifoldReduction: Boolean;
    procedure SetUseManifoldReduction(Value: Boolean);
    function GetApplyGyroscopicForce: Boolean;
    procedure SetApplyGyroscopicForce(Value: Boolean);
    function GetEnhancedInternalEdgeRemoval: Boolean;
    procedure SetEnhancedInternalEdgeRemoval(Value: Boolean);
    function GetLinearDamping: Float;
    procedure SetLinearDamping(Value: Float);
    function GetAngularDamping: Float;
    procedure SetAngularDamping(Value: Float);
    function GetMaxLinearVelocity: Float;
    procedure SetMaxLinearVelocity(Value: Float);
    function GetMaxAngularVelocity: Float;
    procedure SetMaxAngularVelocity(Value: Float);
    function GetInverseMass: Float;
    procedure SetInverseMass(Value: Float);
    function GetLocalSpaceInverseInertia: TMatrix4x4;
    function GetAllowedDOFs: TAllowedDOFs;
    function GetAccumulatedForce: TVec3;
    function GetAccumulatedTorque: TVec3;
    function GetMotionQuality: TMotionQuality;
    procedure SetMotionQuality(Value: TMotionQuality);
    function GetNumVelocityStepsOverride: LongWord;
    procedure SetNumVelocityStepsOverride(Value: LongWord);
    function GetNumPositionStepsOverride: LongWord;
    procedure SetNumPositionStepsOverride(Value: LongWord);
    function GetAdded: Boolean;
    function GetWorldInverseInertia: TMatrix4x4;
  public
    { Remove the joints in its system which hold the body, then remove the
      body from its system and destroy it. Copies of the record refer to
      nothing valid afterward. }
    procedure Free;
    { True if this refers to nothing }
    function IsNil: Boolean; inline;
    { Set the position and rotation together, waking the body }
    procedure SetPositionAndRotation(const Position: TVec3; const Rotation: TQuaternion);
    { Apply a force at the center of mass until the next step }
    procedure AddForce(const Force: TVec3); overload;
    { Apply a force at a point in world space until the next step }
    procedure AddForce(const Force, Point: TVec3); overload;
    { Apply a torque until the next step }
    procedure AddTorque(const Torque: TVec3);
    { Change the velocity at once with an impulse at the center of mass }
    procedure AddImpulse(const Impulse: TVec3); overload;
    { Change the velocity at once with an impulse at a point in world space }
    procedure AddImpulse(const Impulse, Point: TVec3); overload;
    { Change the angular velocity at once with an angular impulse }
    procedure AddAngularImpulse(const Impulse: TVec3);
    { Set the velocity of a kinematic body so that it reaches a position and
      rotation in DeltaTime seconds }
    procedure MoveKinematic(const Position: TVec3; const Rotation: TQuaternion; DeltaTime: Float);
    { True if the body is static }
    function IsStatic: Boolean;
    { True if the body is kinematic }
    function IsKinematic: Boolean;
    { True if the body is dynamic }
    function IsDynamic: Boolean;
    { True if the body can be made kinematic or dynamic }
    function CanBeKinematicOrDynamic: Boolean;
    { Start again the time the body must be still before it goes to sleep }
    procedure ResetSleepTimer;
    { Set the velocity, limited to the fastest the body may move }
    procedure SetLinearVelocityClamped(const Velocity: TVec3);
    { Set the angular velocity, limited to the fastest the body may turn }
    procedure SetAngularVelocityClamped(const Velocity: TVec3);
    { The velocity of a point in world space moving with the body }
    function PointVelocity(const Point: TVec3): TVec3;
    { The bounding box of the body in world space }
    procedure GetWorldBounds(out Min, Max: TVec3);
    { Tell the system the shape of the body changed, as when a mutable
      compound shape is changed, given its center of mass before the change }
    procedure NotifyShapeChanged(const PreviousCenterOfMass: TVec3; UpdateMass: Boolean = True;
      Activate: Boolean = True);
    { Save the state of the body }
    procedure SaveState(Recorder: TStateRecorder);
    { Restore the state of the body from what was saved }
    procedure RestoreState(Recorder: TStateRecorder);
    { One over the inertia of the body, as the diagonal of the inverse
      inertia and the rotation of its axes }
    procedure GetInverseInertia(out Diagonal: TVec3; out Rotation: TQuaternion);
    { Set one over the inertia of the body }
    procedure SetInverseInertia(const Diagonal: TVec3; const Rotation: TQuaternion);
    { Set the degrees of freedom, the mass, and the inertia of the body }
    procedure SetMassProperties(AllowedDOFs: TAllowedDOFs; Mass: Float; const Inertia: TMatrix4x4);
    { Change the mass of the body, scaling its inertia to match }
    procedure ScaleToMass(Mass: Float);
    { Remove the force added since the last step }
    procedure ResetForce;
    { Remove the torque added since the last step }
    procedure ResetTorque;
    { Remove the force, torque, and velocities of the body }
    procedure ResetMotion;
    { Add the body to its space, after it was made without being added or
      was removed }
    procedure Add(Activate: Boolean = True);
    { Remove the body from its space, keeping it to add again }
    procedure Remove;
    { Add to the velocity }
    procedure AddLinearVelocity(const Velocity: TVec3);
    { Add to the velocity and the angular velocity }
    procedure AddLinearAndAngularVelocity(const Velocity, AngularVelocity: TVec3);
    { Set the velocity and the angular velocity together }
    procedure SetLinearAndAngularVelocity(const Velocity, AngularVelocity: TVec3);
    { Set the position, rotation, and velocities together }
    procedure SetPositionRotationAndVelocity(const Position: TVec3; const Rotation: TQuaternion;
      const Velocity, AngularVelocity: TVec3);
    { Apply a force at the center of mass and a torque until the next step }
    procedure AddForceAndTorque(const Force, Torque: TVec3);
    { Forget the contacts cached for the body, which is needed after changing
      the body in a way which changes its contacts, such as its friction }
    procedure InvalidateContactCache;
    { Push the body up out of a fluid whose surface is the plane through
      SurfacePosition with normal SurfaceNormal, as an object floats.
      Buoyancy 1 floats the body like water, and the drags slow it in the
      fluid. Call it before each step, and it returns false if the body is
      not in the fluid. }
    function ApplyBuoyancyImpulse(const SurfacePosition, SurfaceNormal: TVec3;
      Buoyancy, LinearDrag, AngularDrag: Float; const FluidVelocity, Gravity: TVec3; DeltaTime: Float): Boolean;
    { The material of a sub shape of the body }
    function MaterialOf(SubShapeID: LongWord): TPhysicsMaterial;
    { The normal of the surface of a sub shape at a point in world space }
    function SurfaceNormal(SubShapeID: LongWord; const Position: TVec3): TVec3;
    { The system the body belongs to, which can be assigned to a
      TSpace }
    property Space: JPH_PhysicsSystem read GetSpace;
    { The number Jolt uses to identify the body }
    property ID: LongWord read GetID;
    { A pointer for your own use }
    property UserData: Pointer read GetUserData write SetUserData;
    { The shape of the body. Setting it updates the mass and wakes the body. }
    property Shape: TShape read GetShape write SetShape;
    { Whether the body is static, kinematic, or dynamic. Setting it wakes the
      body. }
    property MotionType: TMotionType read GetMotionType write SetMotionType;
    { The object layer of the body }
    property ObjectLayer: LongWord read GetObjectLayer write SetObjectLayer;
    { A sensor detects contacts but does not collide }
    property Sensor: Boolean read GetSensor write SetSensor;
    { True if the body is awake. Setting it wakes the body or puts it to
      sleep. }
    property Active: Boolean read GetActive write SetActive;
    { The position of the body. Setting it wakes the body. }
    property Position: TVec3 read GetPosition write SetPosition;
    { The rotation of the body. Setting it wakes the body. }
    property Rotation: TQuaternion read GetRotation write SetRotation;
    { The position of the center of mass }
    property CenterOfMassPosition: TVec3 read GetCenterOfMassPosition;
    { The position and rotation of the body as a matrix }
    property WorldTransform: TMatrix4x4 read GetWorldTransform;
    { The position of the center of mass and rotation as a matrix }
    property CenterOfMassTransform: TMatrix4x4 read GetCenterOfMassTransform;
    { The velocity of the center of mass in meters per second }
    property LinearVelocity: TVec3 read GetLinearVelocity write SetLinearVelocity;
    { The angular velocity in radians per second }
    property AngularVelocity: TVec3 read GetAngularVelocity write SetAngularVelocity;
    { Friction, usually from 0 to 1 }
    property Friction: Float read GetFriction write SetFriction;
    { Bounciness, from 0 for none to 1 for a perfect bounce }
    property Restitution: Float read GetRestitution write SetRestitution;
    { The amount of gravity applied to the body, which is 0 for a static body }
    property GravityFactor: Float read GetGravityFactor write SetGravityFactor;
    { When true the body goes to sleep when it stops moving }
    property AllowSleeping: Boolean read GetAllowSleeping write SetAllowSleeping;
    { The collision group of the body }
    property CollisionGroup: TCollisionGroup read GetCollisionGroup write SetCollisionGroup;
    { When true a kinematic body collides with static and kinematic bodies }
    property CollideKinematicVsNonDynamic: Boolean read GetCollideKinematicVsNonDynamic
      write SetCollideKinematicVsNonDynamic;
    { When true contacts with the same normal are reduced to fewer points }
    property UseManifoldReduction: Boolean read GetUseManifoldReduction write SetUseManifoldReduction;
    { When true gyroscopic forces are applied, which make a spinning body
      tumble the way a real one does }
    property ApplyGyroscopicForce: Boolean read GetApplyGyroscopicForce write SetApplyGyroscopicForce;
    { When true hits with the inner edges of meshes are smoothed }
    property EnhancedInternalEdgeRemoval: Boolean read GetEnhancedInternalEdgeRemoval
      write SetEnhancedInternalEdgeRemoval;
    { How quickly the velocity slows, which is 0 for a static body }
    property LinearDamping: Float read GetLinearDamping write SetLinearDamping;
    { How quickly the angular velocity slows, which is 0 for a static body }
    property AngularDamping: Float read GetAngularDamping write SetAngularDamping;
    { The fastest the body may move in meters per second }
    property MaxLinearVelocity: Float read GetMaxLinearVelocity write SetMaxLinearVelocity;
    { The fastest the body may turn in radians per second }
    property MaxAngularVelocity: Float read GetMaxAngularVelocity write SetMaxAngularVelocity;
    { One over the mass, which is 0 for a static or kinematic body }
    property InverseMass: Float read GetInverseMass write SetInverseMass;
    { One over the inertia as a matrix in the space of the body }
    property LocalSpaceInverseInertia: TMatrix4x4 read GetLocalSpaceInverseInertia;
    { The degrees of freedom the body may move in }
    property AllowedDOFs: TAllowedDOFs read GetAllowedDOFs;
    { The force added since the last step }
    property AccumulatedForce: TVec3 read GetAccumulatedForce;
    { The torque added since the last step }
    property AccumulatedTorque: TVec3 read GetAccumulatedTorque;
    { How well the body detects collisions when it moves fast }
    property MotionQuality: TMotionQuality read GetMotionQuality write SetMotionQuality;
    { Iterations of the solver for the body, or 0 for the defaults }
    property NumVelocityStepsOverride: LongWord read GetNumVelocityStepsOverride
      write SetNumVelocityStepsOverride;
    property NumPositionStepsOverride: LongWord read GetNumPositionStepsOverride
      write SetNumPositionStepsOverride;
    { True if the body is in its space }
    property Added: Boolean read GetAdded;
    { One over the inertia of the body as a matrix in world space }
    property WorldInverseInertia: TMatrix4x4 read GetWorldInverseInertia;
  end;

{ TPath is a reference counted path which a path joint keeps a body on }

  TPath = record
  public
    Ref: JPH_PathConstraintPath;
    class operator Implicit(const Value: TPath): JPH_PathConstraintPath; inline;
    class operator Implicit(const Value: JPH_PathConstraintPath): TPath;
    class operator Initialize(var Value: TPath);
    class operator Finalize(var Value: TPath);
    class operator AddRef(var Value: TPath);
    class operator Copy(constref Source: TPath; var Dest: TPath);
  private
    procedure Own(Value: JPH_PathConstraintPath);
    procedure Share(Value: JPH_PathConstraintPath);
    function GetLooping: Boolean;
    procedure SetLooping(Value: Boolean);
    function GetMaxFraction: Float;
  public
    { Release the reference held by this record. The path is freed when no
      references are left, and joints keep references of their own. }
    procedure Free;
    { True if this refers to nothing }
    function IsNil: Boolean; inline;
    { Add a point of a Hermite path with its tangent and its normal, which
      must be at a right angle to the tangent }
    procedure AddPoint(const Position, Tangent, Normal: TVec3);
    { When true the end of the path joins its start }
    property Looping: Boolean read GetLooping write SetLooping;
    { The largest fraction along the path }
    property MaxFraction: Float read GetMaxFraction;
  end;

{ Create an empty Hermite spline path }
function NewHermitePath: TPath;

type

{ TFixedJoint glues two bodies together }

  TFixedJoint = record
  public
    Ref: JPH_Constraint;
  private
    function GetTotalLambdaPosition: TVec3;
    function GetTotalLambdaRotation: TVec3;
    function GetSettings: TFixedJointSettings;
  public
    { The settings of the joint, with its points and axes relative to
      the centers of mass of the bodies }
    property Settings: TFixedJointSettings read GetSettings;
    { The impulses the joint applied in the last step to hold its bodies.
      Dividing one by the time of the step gives the force or torque. }
    property TotalLambdaPosition: TVec3 read GetTotalLambdaPosition;
    property TotalLambdaRotation: TVec3 read GetTotalLambdaRotation;
  end;

{ TPointJoint joins two bodies at a point they turn around, like a ball
  and socket }

  TPointJoint = record
  public
    Ref: JPH_Constraint;
  private
    function GetTotalLambdaPosition: TVec3;
    function GetSettings: TPointJointSettings;
    function GetLocalPoint1: TVec3;
    function GetLocalPoint2: TVec3;
  public
    { Move the point on body 1, given in world or local space }
    procedure SetPoint1(Space: LongWord; const Point: TVec3);
    { Move the point on body 2, given in world or local space }
    procedure SetPoint2(Space: LongWord; const Point: TVec3);
    { The settings of the joint, with its points relative to the
      centers of mass of the bodies }
    property Settings: TPointJointSettings read GetSettings;
    { The points relative to the centers of mass of the bodies }
    property LocalPoint1: TVec3 read GetLocalPoint1;
    property LocalPoint2: TVec3 read GetLocalPoint2;
    { The impulses the joint applied in the last step to hold its bodies.
      Dividing one by the time of the step gives the force or torque. }
    property TotalLambdaPosition: TVec3 read GetTotalLambdaPosition;
  end;

{ TDistanceJoint keeps two points within a range of distances, like a
  rope or a stick }

  TDistanceJoint = record
  public
    Ref: JPH_Constraint;
  private
    function GetTotalLambdaPosition: Float;
    function GetSettings: TDistanceJointSettings;
    function GetMinDistance: Float;
    function GetMaxDistance: Float;
    function GetLimitsSpring: TSpringSettings;
    procedure SetLimitsSpring(const Value: TSpringSettings);
  public
    { Set the range of distances }
    procedure SetDistance(MinDistance, MaxDistance: Float);
    { The settings of the joint, with its points and axes relative to
      the centers of mass of the bodies }
    property Settings: TDistanceJointSettings read GetSettings;
    { The range of distances }
    property MinDistance: Float read GetMinDistance;
    property MaxDistance: Float read GetMaxDistance;
    { A spring which makes the limits soft }
    property LimitsSpring: TSpringSettings read GetLimitsSpring write SetLimitsSpring;
    { The impulses the joint applied in the last step to hold its bodies.
      Dividing one by the time of the step gives the force or torque. }
    property TotalLambdaPosition: Float read GetTotalLambdaPosition;
  end;

{ THingeJoint lets two bodies turn around one axis, like a door }

  THingeJoint = record
  public
    Ref: JPH_Constraint;
  private
    function GetTotalLambdaPosition: TVec3;
    function GetTotalLambdaRotation: TVec2;
    function GetTotalLambdaRotationLimits: Float;
    function GetTotalLambdaMotor: Float;
    function GetSettings: THingeJointSettings;
    function GetCurrentAngle: Float;
    function GetMaxFrictionTorque: Float;
    procedure SetMaxFrictionTorque(Value: Float);
    function GetMotorSettings: TMotorSettings;
    procedure SetMotorSettings(const Value: TMotorSettings);
    function GetMotorState: LongWord;
    procedure SetMotorState(Value: LongWord);
    function GetTargetAngularVelocity: Float;
    procedure SetTargetAngularVelocity(Value: Float);
    function GetTargetAngle: Float;
    procedure SetTargetAngle(Value: Float);
    function GetLimitsMin: Float;
    function GetLimitsMax: Float;
    function GetHasLimits: Boolean;
    function GetLimitsSpring: TSpringSettings;
    procedure SetLimitsSpring(const Value: TSpringSettings);
    function GetLocalPoint1: TVec3;
    function GetLocalPoint2: TVec3;
    function GetLocalHingeAxis1: TVec3;
    function GetLocalHingeAxis2: TVec3;
    function GetLocalNormalAxis1: TVec3;
    function GetLocalNormalAxis2: TVec3;
  public
    { Set the range of angles in radians }
    procedure SetLimits(LimitsMin, LimitsMax: Float);
    { The settings of the joint, with its points and axes relative to
      the centers of mass of the bodies }
    property Settings: THingeJointSettings read GetSettings;
    { The points relative to the centers of mass of the bodies }
    property LocalPoint1: TVec3 read GetLocalPoint1;
    property LocalPoint2: TVec3 read GetLocalPoint2;
    { The hinge axes in the space of each body }
    property LocalHingeAxis1: TVec3 read GetLocalHingeAxis1;
    property LocalHingeAxis2: TVec3 read GetLocalHingeAxis2;
    { The normal axes in the space of each body }
    property LocalNormalAxis1: TVec3 read GetLocalNormalAxis1;
    property LocalNormalAxis2: TVec3 read GetLocalNormalAxis2;
    { The angle of the hinge in radians }
    property CurrentAngle: Float read GetCurrentAngle;
    { The torque friction applies while the motor is off }
    property MaxFrictionTorque: Float read GetMaxFrictionTorque write SetMaxFrictionTorque;
    { How hard the motor drives }
    property MotorSettings: TMotorSettings read GetMotorSettings write SetMotorSettings;
    { The motor state, such as motorVelocity }
    property MotorState: LongWord read GetMotorState write SetMotorState;
    { The angular velocity a velocity motor drives toward in radians per
      second }
    property TargetAngularVelocity: Float read GetTargetAngularVelocity write SetTargetAngularVelocity;
    { The angle a position motor drives toward in radians }
    property TargetAngle: Float read GetTargetAngle write SetTargetAngle;
    { The range of angles in radians }
    property LimitsMin: Float read GetLimitsMin;
    property LimitsMax: Float read GetLimitsMax;
    property HasLimits: Boolean read GetHasLimits;
    { A spring which makes the limits soft }
    property LimitsSpring: TSpringSettings read GetLimitsSpring write SetLimitsSpring;
    { The impulses the joint applied in the last step to hold its bodies.
      Dividing one by the time of the step gives the force or torque. }
    property TotalLambdaPosition: TVec3 read GetTotalLambdaPosition;
    property TotalLambdaRotation: TVec2 read GetTotalLambdaRotation;
    property TotalLambdaRotationLimits: Float read GetTotalLambdaRotationLimits;
    property TotalLambdaMotor: Float read GetTotalLambdaMotor;
  end;

{ TSliderJoint lets two bodies slide along one axis, like a drawer }

  TSliderJoint = record
  public
    Ref: JPH_Constraint;
  private
    function GetTotalLambdaPosition: TVec2;
    function GetTotalLambdaPositionLimits: Float;
    function GetTotalLambdaRotation: TVec3;
    function GetTotalLambdaMotor: Float;
    function GetSettings: TSliderJointSettings;
    function GetCurrentPosition: Float;
    function GetMaxFrictionForce: Float;
    procedure SetMaxFrictionForce(Value: Float);
    function GetMotorSettings: TMotorSettings;
    procedure SetMotorSettings(const Value: TMotorSettings);
    function GetMotorState: LongWord;
    procedure SetMotorState(Value: LongWord);
    function GetTargetVelocity: Float;
    procedure SetTargetVelocity(Value: Float);
    function GetTargetPosition: Float;
    procedure SetTargetPosition(Value: Float);
    function GetLimitsMin: Float;
    function GetLimitsMax: Float;
    function GetHasLimits: Boolean;
    function GetLimitsSpring: TSpringSettings;
    procedure SetLimitsSpring(const Value: TSpringSettings);
  public
    { Set the range of positions in meters }
    procedure SetLimits(LimitsMin, LimitsMax: Float);
    { The settings of the joint, with its points and axes relative to
      the centers of mass of the bodies }
    property Settings: TSliderJointSettings read GetSettings;
    { The position along the slider axis in meters }
    property CurrentPosition: Float read GetCurrentPosition;
    { The force friction applies while the motor is off }
    property MaxFrictionForce: Float read GetMaxFrictionForce write SetMaxFrictionForce;
    { How hard the motor drives }
    property MotorSettings: TMotorSettings read GetMotorSettings write SetMotorSettings;
    { The motor state, such as motorPosition }
    property MotorState: LongWord read GetMotorState write SetMotorState;
    { The velocity a velocity motor drives toward in meters per second }
    property TargetVelocity: Float read GetTargetVelocity write SetTargetVelocity;
    { The position a position motor drives toward in meters }
    property TargetPosition: Float read GetTargetPosition write SetTargetPosition;
    { The range of positions in meters }
    property LimitsMin: Float read GetLimitsMin;
    property LimitsMax: Float read GetLimitsMax;
    property HasLimits: Boolean read GetHasLimits;
    { A spring which makes the limits soft }
    property LimitsSpring: TSpringSettings read GetLimitsSpring write SetLimitsSpring;
    { The impulses the joint applied in the last step to hold its bodies.
      Dividing one by the time of the step gives the force or torque. }
    property TotalLambdaPosition: TVec2 read GetTotalLambdaPosition;
    property TotalLambdaPositionLimits: Float read GetTotalLambdaPositionLimits;
    property TotalLambdaRotation: TVec3 read GetTotalLambdaRotation;
    property TotalLambdaMotor: Float read GetTotalLambdaMotor;
  end;

{ TConeJoint joins two bodies at a point and keeps the twist axis of
  body 2 within a cone around that of body 1 }

  TConeJoint = record
  public
    Ref: JPH_Constraint;
  private
    function GetTotalLambdaPosition: TVec3;
    function GetTotalLambdaRotation: Float;
    function GetSettings: TConeJointSettings;
    function GetCosHalfConeAngle: Float;
  public
    { Set half the angle of the cone in radians }
    procedure SetHalfConeAngle(Angle: Float);
    { The settings of the joint, with its points and axes relative to
      the centers of mass of the bodies }
    property Settings: TConeJointSettings read GetSettings;
    { The cosine of half the angle of the cone }
    property CosHalfConeAngle: Float read GetCosHalfConeAngle;
    { The impulses the joint applied in the last step to hold its bodies.
      Dividing one by the time of the step gives the force or torque. }
    property TotalLambdaPosition: TVec3 read GetTotalLambdaPosition;
    property TotalLambdaRotation: Float read GetTotalLambdaRotation;
  end;

{ TSwingTwistJoint joins two bodies at a point with separate limits on
  swinging and twisting, like a shoulder }

  TSwingTwistJoint = record
  public
    Ref: JPH_Constraint;
  private
    function GetTotalLambdaPosition: TVec3;
    function GetTotalLambdaTwist: Float;
    function GetTotalLambdaSwingY: Float;
    function GetTotalLambdaSwingZ: Float;
    function GetTotalLambdaMotor: TVec3;
    function GetSettings: TSwingTwistJointSettings;
    function GetNormalHalfConeAngle: Float;
    procedure SetNormalHalfConeAngle(Value: Float);
    function GetPlaneHalfConeAngle: Float;
    procedure SetPlaneHalfConeAngle(Value: Float);
    function GetTwistMinAngle: Float;
    procedure SetTwistMinAngle(Value: Float);
    function GetTwistMaxAngle: Float;
    procedure SetTwistMaxAngle(Value: Float);
    function GetMaxFrictionTorque: Float;
    procedure SetMaxFrictionTorque(Value: Float);
    function GetSwingMotorState: LongWord;
    procedure SetSwingMotorState(Value: LongWord);
    function GetTwistMotorState: LongWord;
    procedure SetTwistMotorState(Value: LongWord);
    function GetTargetAngularVelocity: TVec3;
    procedure SetTargetAngularVelocity(const Value: TVec3);
    function GetTargetOrientation: TQuaternion;
    procedure SetTargetOrientation(const Value: TQuaternion);
    function GetRotation: TQuaternion;
    function GetLocalPosition1: TVec3;
    function GetLocalPosition2: TVec3;
    function GetSwingMotorSettings: TMotorSettings;
    procedure SetSwingMotorSettings(const Value: TMotorSettings);
    function GetTwistMotorSettings: TMotorSettings;
    procedure SetTwistMotorSettings(const Value: TMotorSettings);
  public
    { Set the angular velocity the motors drive toward in the space of
      body 2 }
    procedure SetTargetAngularVelocityBS(const Value: TVec3);
    { Set the orientation the motors drive toward in the space of body 2 }
    procedure SetTargetOrientationBS(const Value: TQuaternion);
    { The settings of the joint, with its points and axes relative to
      the centers of mass of the bodies }
    property Settings: TSwingTwistJointSettings read GetSettings;
    { The positions relative to the centers of mass of the bodies }
    property LocalPosition1: TVec3 read GetLocalPosition1;
    property LocalPosition2: TVec3 read GetLocalPosition2;
    { How hard the swing and twist motors drive }
    property SwingMotorSettings: TMotorSettings read GetSwingMotorSettings write SetSwingMotorSettings;
    property TwistMotorSettings: TMotorSettings read GetTwistMotorSettings write SetTwistMotorSettings;
    { Half the swing angles toward the normal and plane axes in radians }
    property NormalHalfConeAngle: Float read GetNormalHalfConeAngle write SetNormalHalfConeAngle;
    property PlaneHalfConeAngle: Float read GetPlaneHalfConeAngle write SetPlaneHalfConeAngle;
    { The range of twist angles in radians }
    property TwistMinAngle: Float read GetTwistMinAngle write SetTwistMinAngle;
    property TwistMaxAngle: Float read GetTwistMaxAngle write SetTwistMaxAngle;
    { The torque friction applies while the motors are off }
    property MaxFrictionTorque: Float read GetMaxFrictionTorque write SetMaxFrictionTorque;
    { The states of the swing and twist motors }
    property SwingMotorState: LongWord read GetSwingMotorState write SetSwingMotorState;
    property TwistMotorState: LongWord read GetTwistMotorState write SetTwistMotorState;
    { The angular velocity the motors drive toward in constraint space }
    property TargetAngularVelocity: TVec3 read GetTargetAngularVelocity write SetTargetAngularVelocity;
    { The orientation the motors drive toward in constraint space }
    property TargetOrientation: TQuaternion read GetTargetOrientation write SetTargetOrientation;
    { The rotation of body 2 relative to body 1 in constraint space }
    property Rotation: TQuaternion read GetRotation;
    { The impulses the joint applied in the last step to hold its bodies.
      Dividing one by the time of the step gives the force or torque. }
    property TotalLambdaPosition: TVec3 read GetTotalLambdaPosition;
    property TotalLambdaTwist: Float read GetTotalLambdaTwist;
    property TotalLambdaSwingY: Float read GetTotalLambdaSwingY;
    property TotalLambdaSwingZ: Float read GetTotalLambdaSwingZ;
    property TotalLambdaMotor: TVec3 read GetTotalLambdaMotor;
  end;

{ TSixDOFJoint limits each of the three translation and three rotation
  axes of body 2 against body 1, which are given by the axis constants }

  TSixDOFJoint = record
  public
    Ref: JPH_Constraint;
  private
    function GetTotalLambdaPosition: TVec3;
    function GetTotalLambdaRotation: TVec3;
    function GetTotalLambdaMotorTranslation: TVec3;
    function GetTotalLambdaMotorRotation: TVec3;
    function GetSettings: TSixDOFJointSettings;
    function GetLimitsMin(Axis: LongWord): Float;
    function GetLimitsMax(Axis: LongWord): Float;
    function GetFixedAxis(Axis: LongWord): Boolean;
    function GetFreeAxis(Axis: LongWord): Boolean;
    function GetMaxFriction(Axis: LongWord): Float;
    procedure SetMaxFriction(Axis: LongWord; Value: Float);
    function GetMotorSettings(Axis: LongWord): TMotorSettings;
    procedure SetMotorSettings(Axis: LongWord; const Value: TMotorSettings);
    function GetMotorState(Axis: LongWord): LongWord;
    procedure SetMotorState(Axis: LongWord; Value: LongWord);
    function GetTargetVelocity: TVec3;
    procedure SetTargetVelocity(const Value: TVec3);
    function GetTargetAngularVelocity: TVec3;
    procedure SetTargetAngularVelocity(const Value: TVec3);
    function GetTargetPosition: TVec3;
    procedure SetTargetPosition(const Value: TVec3);
    function GetTargetOrientation: TQuaternion;
    procedure SetTargetOrientation(const Value: TQuaternion);
    function GetRotation: TQuaternion;
    function GetLimitsSpring(Axis: LongWord): TSpringSettings;
    procedure SetLimitsSpring(Axis: LongWord; const Value: TSpringSettings);
    function GetTranslationLimitsMin: TVec3;
    function GetTranslationLimitsMax: TVec3;
    function GetRotationLimitsMin: TVec3;
    function GetRotationLimitsMax: TVec3;
  public
    { Set the limits of the translation and rotation axes }
    procedure SetTranslationLimits(const LimitMin, LimitMax: TVec3);
    procedure SetRotationLimits(const LimitMin, LimitMax: TVec3);
    { Set the orientation the motors drive toward in the space of body 2 }
    procedure SetTargetOrientationBS(const Value: TQuaternion);
    { The settings of the joint, with its points and axes relative to
      the centers of mass of the bodies }
    property Settings: TSixDOFJointSettings read GetSettings;
    { The limits of the translation and rotation axes }
    property TranslationLimitsMin: TVec3 read GetTranslationLimitsMin;
    property TranslationLimitsMax: TVec3 read GetTranslationLimitsMax;
    property RotationLimitsMin: TVec3 read GetRotationLimitsMin;
    property RotationLimitsMax: TVec3 read GetRotationLimitsMax;
    { A spring which makes the limits of a translation axis soft }
    property LimitsSpring[Axis: LongWord]: TSpringSettings read GetLimitsSpring write SetLimitsSpring;
    { The limits of an axis }
    property LimitsMin[Axis: LongWord]: Float read GetLimitsMin;
    property LimitsMax[Axis: LongWord]: Float read GetLimitsMax;
    { True if an axis can not move or can move freely }
    property FixedAxis[Axis: LongWord]: Boolean read GetFixedAxis;
    property FreeAxis[Axis: LongWord]: Boolean read GetFreeAxis;
    { The force or torque friction applies on an axis }
    property MaxFriction[Axis: LongWord]: Float read GetMaxFriction write SetMaxFriction;
    { How hard the motor of an axis drives, and its state }
    property MotorSettings[Axis: LongWord]: TMotorSettings read GetMotorSettings write SetMotorSettings;
    property MotorState[Axis: LongWord]: LongWord read GetMotorState write SetMotorState;
    { The velocity and angular velocity the motors drive toward in
      constraint space }
    property TargetVelocity: TVec3 read GetTargetVelocity write SetTargetVelocity;
    property TargetAngularVelocity: TVec3 read GetTargetAngularVelocity write SetTargetAngularVelocity;
    { The position and orientation the motors drive toward in joint
      space }
    property TargetPosition: TVec3 read GetTargetPosition write SetTargetPosition;
    property TargetOrientation: TQuaternion read GetTargetOrientation write SetTargetOrientation;
    { The rotation of body 2 relative to body 1 in constraint space }
    property Rotation: TQuaternion read GetRotation;
    { The impulses the joint applied in the last step to hold its bodies.
      Dividing one by the time of the step gives the force or torque. }
    property TotalLambdaPosition: TVec3 read GetTotalLambdaPosition;
    property TotalLambdaRotation: TVec3 read GetTotalLambdaRotation;
    property TotalLambdaMotorTranslation: TVec3 read GetTotalLambdaMotorTranslation;
    property TotalLambdaMotorRotation: TVec3 read GetTotalLambdaMotorRotation;
  end;

{ TPathJoint keeps body 2 on a path fixed to body 1 }

  TPathJoint = record
  public
    Ref: JPH_Constraint;
  private
    function GetTotalLambdaPosition: TVec2;
    function GetTotalLambdaPositionLimits: Float;
    function GetTotalLambdaMotor: Float;
    function GetTotalLambdaRotationHinge: TVec2;
    function GetTotalLambdaRotation: TVec3;
    function GetSettings: TPathJointSettings;
    function GetPath: TPath;
    function GetPathFraction: Float;
    function GetMaxFrictionForce: Float;
    procedure SetMaxFrictionForce(Value: Float);
    function GetMotorSettings: TMotorSettings;
    procedure SetMotorSettings(const Value: TMotorSettings);
    function GetMotorState: LongWord;
    procedure SetMotorState(Value: LongWord);
    function GetTargetVelocity: Float;
    procedure SetTargetVelocity(Value: Float);
    function GetTargetPathFraction: Float;
    procedure SetTargetPathFraction(Value: Float);
  public
    { Change the path and the fraction along it body 2 is at }
    procedure SetPath(Path: TPath; PathFraction: Float);
    { The settings of the joint, with its points and axes relative to
      the centers of mass of the bodies }
    property Settings: TPathJointSettings read GetSettings;
    { The path }
    property Path: TPath read GetPath;
    { The fraction along the path body 2 is at }
    property PathFraction: Float read GetPathFraction;
    { The force friction applies while the motor is off }
    property MaxFrictionForce: Float read GetMaxFrictionForce write SetMaxFrictionForce;
    { How hard the motor drives along the path, and its state }
    property MotorSettings: TMotorSettings read GetMotorSettings write SetMotorSettings;
    property MotorState: LongWord read GetMotorState write SetMotorState;
    { The velocity a velocity motor drives toward in meters per second }
    property TargetVelocity: Float read GetTargetVelocity write SetTargetVelocity;
    { The fraction along the path a position motor drives toward }
    property TargetPathFraction: Float read GetTargetPathFraction write SetTargetPathFraction;
    { The impulses the joint applied in the last step to hold its bodies.
      Dividing one by the time of the step gives the force or torque. }
    property TotalLambdaPosition: TVec2 read GetTotalLambdaPosition;
    property TotalLambdaPositionLimits: Float read GetTotalLambdaPositionLimits;
    property TotalLambdaMotor: Float read GetTotalLambdaMotor;
    property TotalLambdaRotationHinge: TVec2 read GetTotalLambdaRotationHinge;
    property TotalLambdaRotation: TVec3 read GetTotalLambdaRotation;
  end;

{ TGearJoint couples the rotation of two hinged bodies }

  TGearJoint = record
  public
    Ref: JPH_Constraint;
  private
    function GetTotalLambda: Float;
    function GetSettings: TGearJointSettings;
  public
    { Give the hinge joints of the two gears, which stops them drifting
      apart over time }
    procedure SetJoints(Gear1, Gear2: JPH_Constraint);
    { The settings of the joint, with its points and axes relative to
      the centers of mass of the bodies }
    property Settings: TGearJointSettings read GetSettings;
    { The impulses the joint applied in the last step to hold its bodies.
      Dividing one by the time of the step gives the force or torque. }
    property TotalLambda: Float read GetTotalLambda;
  end;

{ TRackAndPinionJoint couples the rotation of a pinion to the sliding of
  a rack }

  TRackAndPinionJoint = record
  public
    Ref: JPH_Constraint;
  private
    function GetTotalLambda: Float;
    function GetSettings: TRackAndPinionJointSettings;
  public
    { Give the hinge joint of the pinion and the slider joint of the
      rack, which stops them drifting apart over time }
    procedure SetJoints(Pinion, Rack: JPH_Constraint);
    { The settings of the joint, with its points and axes relative to
      the centers of mass of the bodies }
    property Settings: TRackAndPinionJointSettings read GetSettings;
    { The impulses the joint applied in the last step to hold its bodies.
      Dividing one by the time of the step gives the force or torque. }
    property TotalLambda: Float read GetTotalLambda;
  end;

{ TPulleyJoint hangs two bodies from two fixed points on one rope }

  TPulleyJoint = record
  public
    Ref: JPH_Constraint;
  private
    function GetTotalLambdaPosition: Float;
    function GetSettings: TPulleyJointSettings;
    function GetMinLength: Float;
    function GetMaxLength: Float;
    function GetCurrentLength: Float;
  public
    { Set the range of lengths of the rope }
    procedure SetLength(MinLength, MaxLength: Float);
    { The settings of the joint, with its points and axes relative to
      the centers of mass of the bodies }
    property Settings: TPulleyJointSettings read GetSettings;
    { The range of lengths of the rope }
    property MinLength: Float read GetMinLength;
    property MaxLength: Float read GetMaxLength;
    { The length of the rope now }
    property CurrentLength: Float read GetCurrentLength;
    { The impulses the joint applied in the last step to hold its bodies.
      Dividing one by the time of the step gives the force or torque. }
    property TotalLambdaPosition: Float read GetTotalLambdaPosition;
  end;

{ TJoint is a reference counted joint between two bodies. It is made by
  TSpace.NewJoint, which adds it to the system, and the As
  methods view it as its kind to reach the properties of that kind. }

  TJoint = record
  public
    Ref: JPH_Constraint;
    class operator Implicit(const Value: TJoint): JPH_Constraint; inline;
    class operator Implicit(const Value: JPH_Constraint): TJoint;
    class operator Initialize(var Value: TJoint);
    class operator Finalize(var Value: TJoint);
    class operator AddRef(var Value: TJoint);
    class operator Copy(constref Source: TJoint; var Dest: TJoint);
    class operator Equal(const A, B: TJoint): Boolean; inline;
    class operator NotEqual(const A, B: TJoint): Boolean; inline;
  private
    procedure Own(Value: JPH_Constraint);
    procedure Share(Value: JPH_Constraint);
    function GetKind: TJointKind;
    function GetEnabled: Boolean;
    procedure SetEnabled(Value: Boolean);
    function GetPriority: LongWord;
    procedure SetPriority(Value: LongWord);
    function GetUserData: UInt64;
    procedure SetUserData(Value: UInt64);
    function GetBody1: JPH_Body;
    function GetBody2: JPH_Body;
    function GetSpace: JPH_PhysicsSystem;
    function GetActive: Boolean;
    function GetNumVelocityStepsOverride: LongWord;
    procedure SetNumVelocityStepsOverride(Value: LongWord);
    function GetNumPositionStepsOverride: LongWord;
    procedure SetNumPositionStepsOverride(Value: LongWord);
  public
    { Remove the joint from its space, if it is in one, and release the
      reference held by this record }
    procedure Free;
    { True if this refers to nothing }
    function IsNil: Boolean; inline;
    { Tell the joint the center of mass of one of its bodies moved by
      DeltaCenterOfMass, as when the shape of the body changed }
    procedure NotifyShapeChanged(Body: TBody; const DeltaCenterOfMass: TVec3);
    { Forget the impulses of the last step, which start the solver }
    procedure ResetWarmStart;
    { The joint as its kind, which must match }
    function AsFixed: TFixedJoint; inline;
    function AsPoint: TPointJoint; inline;
    function AsDistance: TDistanceJoint; inline;
    function AsHinge: THingeJoint; inline;
    function AsSlider: TSliderJoint; inline;
    function AsCone: TConeJoint; inline;
    function AsSwingTwist: TSwingTwistJoint; inline;
    function AsSixDOF: TSixDOFJoint; inline;
    function AsPath: TPathJoint; inline;
    function AsGear: TGearJoint; inline;
    function AsRackAndPinion: TRackAndPinionJoint; inline;
    function AsPulley: TPulleyJoint; inline;
    { The kind of the joint, such as jointHinge }
    property Kind: TJointKind read GetKind;
    { When false the joint has no effect }
    property Enabled: Boolean read GetEnabled write SetEnabled;
    { Joints with a higher priority are solved last, so they win }
    property Priority: LongWord read GetPriority write SetPriority;
    { A number for your own use }
    property UserData: UInt64 read GetUserData write SetUserData;
    { The two bodies, which can be assigned to TBody. Body 1 may be the body
      fixed to the world. }
    property Body1: JPH_Body read GetBody1;
    property Body2: JPH_Body read GetBody2;
    { The space the joint was added to, or nil if it is not in one, which
      can be assigned to TSpace }
    property Space: JPH_PhysicsSystem read GetSpace;
    { True if the joint is enabled and one of its bodies is awake }
    property Active: Boolean read GetActive;
    { Iterations of the solver for the joint, or 0 for the defaults }
    property NumVelocityStepsOverride: LongWord read GetNumVelocityStepsOverride
      write SetNumVelocityStepsOverride;
    property NumPositionStepsOverride: LongWord read GetNumPositionStepsOverride
      write SetNumPositionStepsOverride;
  end;

{ TSpaceBodyEnumerator enumerates the bodies in a physics system }

  TSpaceBodyEnumerator = record
  private
    FBodies: TArray<JPH_Body>;
    FIndex: Integer;
  public
    class function Create(Space: JPH_PhysicsSystem): TSpaceBodyEnumerator; static;
    function MoveNext: Boolean;
    function GetCurrent: TBody;
    property Current: TBody read GetCurrent;
    function GetEnumerator: TSpaceBodyEnumerator;
  end;

{ TSpace contains your physics simulation }

  TSpace = record
  public
    Ref: JPH_PhysicsSystem;
    class operator Implicit(const Value: TSpace): JPH_PhysicsSystem; inline;
    class operator Implicit(const Value: JPH_PhysicsSystem): TSpace; inline;
  private
    function GetGravity: TVec3;
    procedure SetGravity(const Value: TVec3);
    function GetBodyCount: Integer;
    function GetActiveBodyCount: Integer;
    function GetBodies: TSpaceBodyEnumerator;
    function GetPhysicsSettings: TPhysicsSettings;
    procedure SetPhysicsSettings(const Value: TPhysicsSettings);
    function GetMaxBodies: Integer;
    function GetActiveBodies: TArray<TBody>;
    function GetJointCount: Integer;
    function GetJoints: TArray<TJoint>;
    function AddJoint(Joint: JPH_Constraint): TJoint; overload;
  public
    { Destroy the system with all of its bodies }
    procedure Free;
    { True if this refers to nothing }
    function IsNil: Boolean; inline;
    { Advance the simulation by DeltaTime seconds, returning 0 or the
      JPH_STEP bits of any buffers that were too small }
    function Step(DeltaTime: Float; CollisionSteps: Integer = 1): LongWord;
    { Rebuild the broad phase trees, which is worth doing after many bodies
      are added at once }
    procedure OptimizeBroadPhase;
    { Create a body from settings and add it to the system, returning a nil
      body if the system is full. When Add is false the body is made without
      being added, so it takes no part in the simulation until TBody.Add, but
      it can still hold a joint, as the anchor a body is dragged by. }
    function NewBody(const Settings: TBodySettings; Activate: Boolean = True; Add: Boolean = True): TBody; overload;
    { Create a dynamic body in the moving layer with a shape at a position }
    function NewBody(Shape: TShape; const Position: TVec3): TBody; overload;
    { Create a dynamic body in the moving layer with a shape at X, Y, Z }
    function NewBody(Shape: TShape; X, Y, Z: Float): TBody; overload;
    { Create a static body in the non moving layer with a shape at a position }
    function NewStaticBody(Shape: TShape; const Position: TVec3): TBody; overload;
    { Create a static body in the non moving layer with a shape at X, Y, Z }
    function NewStaticBody(Shape: TShape; X, Y, Z: Float): TBody; overload;
    { Destroy every body in the system }
    procedure ReleaseBodies;
    { Set the contact callbacks, which are copied }
    procedure SetContactCallbacks(const Callbacks: TContactCallbacks);
    { Remove the contact callbacks }
    procedure ClearContactCallbacks;
    { Cast a ray from Origin along Direction, where the length of Direction
      is the length of the ray, and return true with the closest hit if one
      was found. Every query takes a filter, or nil to test every body, and
      the ray, shape cast, and collide shape queries take settings, or nil
      for the defaults. }
    function CastRay(const Origin, Direction: TVec3; out Hit: TRayHit; Filter: PQueryFilter = nil;
      Settings: PRayCastSettings = nil): Boolean; overload;
    { Cast a ray and return up to MaxHits hits, closest first }
    function CastRay(const Origin, Direction: TVec3; MaxHits: Integer = 256; Filter: PQueryFilter = nil;
      Settings: PRayCastSettings = nil): TArray<TRayHit>; overload;
    { Sweep a shape, scaled by Scale, from the center of mass transform Start
      along Direction, where the length of Direction is the length of the
      cast, and return true with the closest hit if one was found }
    function CastShape(Shape: TShape; const Scale: TVec3; const Start: TMatrix4x4; const Direction: TVec3;
      out Hit: TShapeCastHit; Filter: PQueryFilter = nil; Settings: PShapeCastSettings = nil): Boolean; overload;
    { Sweep a shape and return up to MaxHits hits, closest first }
    function CastShape(Shape: TShape; const Scale: TVec3; const Start: TMatrix4x4; const Direction: TVec3;
      MaxHits: Integer = 256; Filter: PQueryFilter = nil; Settings: PShapeCastSettings = nil): TArray<TShapeCastHit>; overload;
    { Return up to MaxHits bodies a shape, scaled by Scale, at a center of
      mass transform overlaps, or is within the maximum separation distance
      of its settings. When RemoveInternalEdges is true, hits with the inner
      edges of meshes are smoothed. }
    function CollideShape(Shape: TShape; const Scale: TVec3; const Transform: TMatrix4x4;
      RemoveInternalEdges: Boolean = False; MaxHits: Integer = 256; Filter: PQueryFilter = nil;
      Settings: PCollideShapeSettings = nil): TArray<TCollideShapeHit>;
    { Return up to MaxHits bodies containing a point }
    function CollidePoint(const Point: TVec3; MaxHits: Integer = 256; Filter: PQueryFilter = nil): TArray<TPointHit>;
    { The bodies whose bounding boxes overlap the box from Min to Max. The
      broad phase queries test only bounding boxes, which is fast but finds
      bodies whose shapes may not touch what is tested. They return every
      body found, and use only the layer parts of a filter. }
    function BroadPhaseCollide(const Min, Max: TVec3; Filter: PQueryFilter = nil): TArray<TBody>; overload;
    { The bodies whose bounding boxes overlap a sphere }
    function BroadPhaseCollide(const Center: TVec3; Radius: Float; Filter: PQueryFilter = nil): TArray<TBody>; overload;
    { The bodies whose bounding boxes contain a point }
    function BroadPhaseCollide(const Point: TVec3; Filter: PQueryFilter = nil): TArray<TBody>; overload;
    { The bodies whose bounding boxes overlap a box with half extents turned
      and placed by Orientation }
    function BroadPhaseCollide(const Orientation: TMatrix4x4; const HalfExtents: TVec3;
      Filter: PQueryFilter = nil): TArray<TBody>; overload;
    { The bodies whose bounding boxes a ray from Origin along Direction hits,
      closest first }
    function BroadPhaseCast(const Origin, Direction: TVec3; Filter: PQueryFilter = nil): TArray<TBroadPhaseHit>; overload;
    { The bodies whose bounding boxes the box from Min to Max swept along
      Direction hits, closest first }
    function BroadPhaseCast(const Min, Max, Direction: TVec3; Filter: PQueryFilter = nil): TArray<TBroadPhaseHit>; overload;
    { Wake the bodies whose bounding boxes overlap the box from Min to Max }
    procedure ActivateBodiesInBox(const Min, Max: TVec3; Filter: PQueryFilter = nil);
    { Add a number of bodies made without being added at once }
    procedure AddBodies(const Bodies: array of TBody; Activate: Boolean = True);
    { Remove a number of bodies at once, keeping them to add again }
    procedure RemoveBodies(const Bodies: array of TBody);
    { Wake a number of bodies at once }
    procedure ActivateBodies(const Bodies: array of TBody);
    { Put a number of bodies to sleep at once }
    procedure DeactivateBodies(const Bodies: array of TBody);
    { The bounding box of all bodies in the system }
    procedure GetBounds(out Min, Max: TVec3);
    { True if two bodies touched in the last step }
    function WereBodiesInContact(Body1, Body2: TBody): Boolean;
    { Set how the friction of two bodies is combined, or pass nil for the
      default. It is called from the worker threads, often at the same
      time. }
    procedure SetCombineFriction(Func: TCombineFunc);
    { Set how the restitution of two bodies is combined, or pass nil for the
      default }
    procedure SetCombineRestitution(Func: TCombineFunc);
    { Add a step function which is called at the start of every collision
      step from the worker threads, returning a listener to remove it with }
    function AddStepListener(Func: TStepFunc; UserData: Pointer = nil): TStepListener;
    { Remove a step listener and free it }
    procedure RemoveStepListener(Listener: TStepListener);
    { Set the activation callbacks, which are copied }
    procedure SetActivationCallbacks(const Callbacks: TActivationCallbacks);
    { Remove the activation callbacks }
    procedure ClearActivationCallbacks;
    { Set the filter which decides which sub shapes collide }
    procedure SetSimShapeFilter(Func: TSimShapeFilterFunc; UserData: Pointer = nil);
    { Remove the sub shape filter, so all of them collide }
    procedure ClearSimShapeFilter;
    { Save the parts of the system given by the state constants }
    procedure SaveState(Recorder: TStateRecorder; State: LongWord = stateAll);
    { Restore the system from what was saved, returning false if it failed }
    function RestoreState(Recorder: TStateRecorder): Boolean;
    { A body which never moves, for attaching a body to the world with a
      joint. Only pass it to NewJoint. }
    class function FixedToWorld: TBody; static;
    { Create a joint between two bodies and add it to the system, with one
      overload for each kind of joint settings. The joint holds its own
      reference, which Free releases. }
    function NewJoint(const Settings: TFixedJointSettings; Body1, Body2: TBody): TJoint; overload;
    function NewJoint(const Settings: TPointJointSettings; Body1, Body2: TBody): TJoint; overload;
    function NewJoint(const Settings: TDistanceJointSettings; Body1, Body2: TBody): TJoint; overload;
    function NewJoint(const Settings: THingeJointSettings; Body1, Body2: TBody): TJoint; overload;
    function NewJoint(const Settings: TSliderJointSettings; Body1, Body2: TBody): TJoint; overload;
    function NewJoint(const Settings: TConeJointSettings; Body1, Body2: TBody): TJoint; overload;
    function NewJoint(const Settings: TSwingTwistJointSettings; Body1, Body2: TBody): TJoint; overload;
    function NewJoint(const Settings: TSixDOFJointSettings; Body1, Body2: TBody): TJoint; overload;
    function NewJoint(const Settings: TPathJointSettings; Body1, Body2: TBody): TJoint; overload;
    function NewJoint(const Settings: TGearJointSettings; Body1, Body2: TBody): TJoint; overload;
    function NewJoint(const Settings: TRackAndPinionJointSettings; Body1, Body2: TBody): TJoint; overload;
    function NewJoint(const Settings: TPulleyJointSettings; Body1, Body2: TBody): TJoint; overload;
    { Add a joint which was removed back to the system, which keeps its own
      reference to it. Nothing is done if the joint is already in a system. }
    procedure AddJoint(Joint: TJoint); overload;
    { Remove a joint from the system, keeping it to add again. Nothing is
      done if the joint is not in the system. }
    procedure RemoveJoint(Joint: TJoint);
    { Add a number of joints at once, skipping those already in a system }
    procedure AddJoints(const Joints: array of TJoint);
    { Remove a number of joints at once, skipping those not in the system }
    procedure RemoveJoints(const Joints: array of TJoint);
    { The gravity applied to all bodies }
    property Gravity: TVec3 read GetGravity write SetGravity;
    { The number of bodies in the system }
    property BodyCount: Integer read GetBodyCount;
    { The number of bodies which are awake }
    property ActiveBodyCount: Integer read GetActiveBodyCount;
    { The bodies of the system, for use in for in loops }
    property Bodies: TSpaceBodyEnumerator read GetBodies;
    { The settings which tune the simulation. Read them, change some fields,
      and write them back. }
    property PhysicsSettings: TPhysicsSettings read GetPhysicsSettings write SetPhysicsSettings;
    { The most bodies the system can hold }
    property MaxBodies: Integer read GetMaxBodies;
    { A copy of the bodies which are awake }
    property ActiveBodies: TArray<TBody> read GetActiveBodies;
    { The number of joints in the system }
    property JointCount: Integer read GetJointCount;
    { A copy of the joints of the system, each holding its own reference }
    property Joints: TArray<TJoint> read GetJoints;
  end;

{ Create a physics system with the default settings, which has the two object
  layers layerNonMoving and layerMoving }
function NewSpace: TSpace; overload;
{ Create a physics system with settings }
function NewSpace(const Settings: TSpaceSettings): TSpace; overload;

implementation

{ Jolt is started the first time an object of it is created, rather than
  when the unit is initialized, so a program which includes the unit but
  never uses physics never starts it }

var
  PhysicsStarted: Boolean;

procedure StartPhysics;
begin
  if PhysicsStarted then
    Exit;
  JPH_Init;
  PhysicsStarted := True;
end;

function NewSpaceSettings: TSpaceSettings;
begin
  JPH_PhysicsSystemSettingsInit(Result);
end;

function NewBodySettings: TBodySettings;
begin
  JPH_BodySettingsInit(Result);
end;

function NewFixedSettings: TFixedJointSettings;
begin
  JPH_FixedConstraintSettingsInit(Result);
end;

function NewPointSettings: TPointJointSettings;
begin
  JPH_PointConstraintSettingsInit(Result);
end;

function NewDistanceSettings: TDistanceJointSettings;
begin
  JPH_DistanceConstraintSettingsInit(Result);
end;

function NewHingeSettings: THingeJointSettings;
begin
  JPH_HingeConstraintSettingsInit(Result);
end;

function NewSliderSettings: TSliderJointSettings;
begin
  JPH_SliderConstraintSettingsInit(Result);
end;

function NewConeSettings: TConeJointSettings;
begin
  JPH_ConeConstraintSettingsInit(Result);
end;

function NewSwingTwistSettings: TSwingTwistJointSettings;
begin
  JPH_SwingTwistConstraintSettingsInit(Result);
end;

function NewSixDOFSettings: TSixDOFJointSettings;
begin
  JPH_SixDOFConstraintSettingsInit(Result);
end;

function NewPathSettings: TPathJointSettings;
begin
  JPH_PathConstraintSettingsInit(Result);
end;

function NewGearSettings: TGearJointSettings;
begin
  JPH_GearConstraintSettingsInit(Result);
end;

function NewRackAndPinionSettings: TRackAndPinionJointSettings;
begin
  JPH_RackAndPinionConstraintSettingsInit(Result);
end;

function NewPulleySettings: TPulleyJointSettings;
begin
  JPH_PulleyConstraintSettingsInit(Result);
end;

function NewFixedSettings(const Point: TVec3): TFixedJointSettings;
begin
  Result := NewFixedSettings;
  Result.Point1 := Point;
  Result.Point2 := Point;
end;

function NewPointSettings(const Point: TVec3): TPointJointSettings;
begin
  Result := NewPointSettings;
  Result.Point1 := Point;
  Result.Point2 := Point;
end;

function NewDistanceSettings(const Point1, Point2: TVec3): TDistanceJointSettings;
begin
  Result := NewDistanceSettings;
  Result.Point1 := Point1;
  Result.Point2 := Point2;
end;

function NewHingeSettings(const Point, HingeAxis, NormalAxis: TVec3): THingeJointSettings;
begin
  Result := NewHingeSettings;
  Result.Point1 := Point;
  Result.Point2 := Point;
  Result.HingeAxis1 := HingeAxis;
  Result.HingeAxis2 := HingeAxis;
  Result.NormalAxis1 := NormalAxis;
  Result.NormalAxis2 := NormalAxis;
end;

function NewSliderSettings(const Point, SliderAxis, NormalAxis: TVec3): TSliderJointSettings;
begin
  Result := NewSliderSettings;
  Result.Point1 := Point;
  Result.Point2 := Point;
  Result.SliderAxis1 := SliderAxis;
  Result.SliderAxis2 := SliderAxis;
  Result.NormalAxis1 := NormalAxis;
  Result.NormalAxis2 := NormalAxis;
end;

function NewConeSettings(const Point, TwistAxis: TVec3; HalfConeAngle: Float): TConeJointSettings;
begin
  Result := NewConeSettings;
  Result.Point1 := Point;
  Result.Point2 := Point;
  Result.TwistAxis1 := TwistAxis;
  Result.TwistAxis2 := TwistAxis;
  Result.HalfConeAngle := HalfConeAngle;
end;

function NewSwingTwistSettings(const Position, TwistAxis, PlaneAxis: TVec3): TSwingTwistJointSettings;
begin
  Result := NewSwingTwistSettings;
  Result.Position1 := Position;
  Result.Position2 := Position;
  Result.TwistAxis1 := TwistAxis;
  Result.TwistAxis2 := TwistAxis;
  Result.PlaneAxis1 := PlaneAxis;
  Result.PlaneAxis2 := PlaneAxis;
end;

function NewSixDOFSettings(const Position: TVec3): TSixDOFJointSettings;
begin
  Result := NewSixDOFSettings;
  Result.Position1 := Position;
  Result.Position2 := Position;
end;

function NewGearSettings(const HingeAxis1, HingeAxis2: TVec3; Ratio: Float): TGearJointSettings;
begin
  Result := NewGearSettings;
  Result.HingeAxis1 := HingeAxis1;
  Result.HingeAxis2 := HingeAxis2;
  Result.Ratio := Ratio;
end;

function NewRackAndPinionSettings(const HingeAxis, SliderAxis: TVec3; Ratio: Float): TRackAndPinionJointSettings;
begin
  Result := NewRackAndPinionSettings;
  Result.HingeAxis := HingeAxis;
  Result.SliderAxis := SliderAxis;
  Result.Ratio := Ratio;
end;

function NewGearSettings(const HingeAxis1, HingeAxis2: TVec3;
  TeethGear1, TeethGear2: Integer): TGearJointSettings;
begin
  Result := NewGearSettings;
  Result.HingeAxis1 := HingeAxis1;
  Result.HingeAxis2 := HingeAxis2;
  Result.SetRatio(TeethGear1, TeethGear2);
end;

function NewRackAndPinionSettings(const HingeAxis, SliderAxis: TVec3; TeethRack: Integer; RackLength: Float;
  TeethPinion: Integer): TRackAndPinionJointSettings;
begin
  Result := NewRackAndPinionSettings;
  Result.HingeAxis := HingeAxis;
  Result.SliderAxis := SliderAxis;
  Result.SetRatio(TeethRack, RackLength, TeethPinion);
end;

function NewPulleySettings(const BodyPoint1, FixedPoint1, BodyPoint2, FixedPoint2: TVec3): TPulleyJointSettings;
begin
  Result := NewPulleySettings;
  Result.BodyPoint1 := BodyPoint1;
  Result.FixedPoint1 := FixedPoint1;
  Result.BodyPoint2 := BodyPoint2;
  Result.FixedPoint2 := FixedPoint2;
end;

{ TSixDOFJointSettingsHelper }

procedure TSixDOFJointSettingsHelper.MakeFreeAxis(Axis: LongWord);
begin
  JPH_SixDOFConstraintSettingsMakeFreeAxis(Self, Axis);
end;

procedure TSixDOFJointSettingsHelper.MakeFixedAxis(Axis: LongWord);
begin
  JPH_SixDOFConstraintSettingsMakeFixedAxis(Self, Axis);
end;

procedure TSixDOFJointSettingsHelper.SetLimitedAxis(Axis: LongWord; Min, Max: Float);
begin
  JPH_SixDOFConstraintSettingsSetLimitedAxis(Self, Axis, Min, Max);
end;

function TSixDOFJointSettingsHelper.IsFreeAxis(Axis: LongWord): Boolean;
begin
  Result := JPH_SixDOFConstraintSettingsIsFreeAxis(Self, Axis);
end;

function TSixDOFJointSettingsHelper.IsFixedAxis(Axis: LongWord): Boolean;
begin
  Result := JPH_SixDOFConstraintSettingsIsFixedAxis(Self, Axis);
end;

{ TGearJointSettingsHelper }

procedure TGearJointSettingsHelper.SetRatio(TeethGear1, TeethGear2: Integer);
begin
  JPH_GearConstraintSettingsSetRatio(Self, TeethGear1, TeethGear2);
end;

{ TRackAndPinionJointSettingsHelper }

procedure TRackAndPinionJointSettingsHelper.SetRatio(TeethRack: Integer; RackLength: Float; TeethPinion: Integer);
begin
  JPH_RackAndPinionConstraintSettingsSetRatio(Self, TeethRack, RackLength, TeethPinion);
end;

function PhysicsVersion: LongWord;
begin
  Result := JPH_GetVersion;
end;

procedure SetPhysicsTrace(Func: TTraceFunc);
begin
  JPH_SetTraceFunc(Func);
end;

function NewQueryFilter: TQueryFilter;
begin
  JPH_QueryFilterInit(Result);
end;

function NewQueryFilter(ObjectLayer: LongWord): TQueryFilter;
begin
  JPH_QueryFilterInit(Result);
  Result.UseObjectLayer := True;
  Result.ObjectLayer := ObjectLayer;
end;

function NewRayCastSettings: TRayCastSettings;
begin
  JPH_RayCastSettingsInit(Result);
end;

function NewShapeCastSettings: TShapeCastSettings;
begin
  JPH_ShapeCastSettingsInit(Result);
end;

function NewCollideShapeSettings: TCollideShapeSettings;
begin
  JPH_CollideShapeSettingsInit(Result);
end;

function NewConvexHullSettings: TConvexHullSettings;
begin
  JPH_ConvexHullShapeSettingsInit(Result);
end;

function NewMeshSettings: TMeshSettings;
begin
  JPH_MeshShapeSettingsInit(Result);
end;

function NewHeightFieldSettings: THeightFieldSettings;
begin
  JPH_HeightFieldShapeSettingsInit(Result);
end;

{ TGroupFilter }

class operator TGroupFilter.Implicit(const Value: TGroupFilter): JPH_GroupFilter;
begin
  Result := Value.Ref;
end;

class operator TGroupFilter.Implicit(const Value: JPH_GroupFilter): TGroupFilter;
begin
  Result.Share(Value);
end;

class operator TGroupFilter.Initialize(var Value: TGroupFilter);
begin
  Value.Ref := nil;
end;

class operator TGroupFilter.Finalize(var Value: TGroupFilter);
begin
  if Value.Ref <> nil then
    JPH_GroupFilterRelease(Value.Ref);
  Value.Ref := nil;
end;

class operator TGroupFilter.AddRef(var Value: TGroupFilter);
begin
  if Value.Ref <> nil then
    JPH_GroupFilterAddRef(Value.Ref);
end;

{ The source reference is added before the old one is released, so a record
  copied onto itself keeps its filter }

class operator TGroupFilter.Copy(constref Source: TGroupFilter; var Dest: TGroupFilter);
begin
  if Source.Ref <> nil then
    JPH_GroupFilterAddRef(Source.Ref);
  if Dest.Ref <> nil then
    JPH_GroupFilterRelease(Dest.Ref);
  Dest.Ref := Source.Ref;
end;

{ Own takes over a reference made for this record, and Share adds a reference
  of its own. Both release the reference held before, as a function result
  may arrive holding the value of the variable it is assigned to. }

procedure TGroupFilter.Own(Value: JPH_GroupFilter);
begin
  if Ref <> nil then
    JPH_GroupFilterRelease(Ref);
  Ref := Value;
end;

procedure TGroupFilter.Share(Value: JPH_GroupFilter);
begin
  if Value <> nil then
    JPH_GroupFilterAddRef(Value);
  Own(Value);
end;

class operator TGroupFilter.Equal(const A, B: TGroupFilter): Boolean;
begin
  Result := A.Ref = B.Ref;
end;

class operator TGroupFilter.NotEqual(const A, B: TGroupFilter): Boolean;
begin
  Result := A.Ref <> B.Ref;
end;

function NewGroupFilterTable(SubGroupCount: LongWord): TGroupFilter;
begin
  StartPhysics;
  Result.Own(JPH_GroupFilterTableCreate(SubGroupCount));
end;

procedure TGroupFilter.Free;
begin
  if Ref <> nil then
    JPH_GroupFilterRelease(Ref);
  Ref := nil;
end;

function TGroupFilter.IsNil: Boolean;
begin
  Result := Ref = nil;
end;

procedure TGroupFilter.DisableCollision(SubGroup1, SubGroup2: LongWord);
begin
  JPH_GroupFilterTableDisableCollision(Ref, SubGroup1, SubGroup2);
end;

procedure TGroupFilter.EnableCollision(SubGroup1, SubGroup2: LongWord);
begin
  JPH_GroupFilterTableEnableCollision(Ref, SubGroup1, SubGroup2);
end;

function TGroupFilter.IsCollisionEnabled(SubGroup1, SubGroup2: LongWord): Boolean;
begin
  Result := JPH_GroupFilterTableIsCollisionEnabled(Ref, SubGroup1, SubGroup2);
end;

function CollisionGroup(Filter: TGroupFilter; GroupID: LongWord;
  SubGroupID: LongWord = InvalidGroup): TCollisionGroup;
begin
  Result.GroupFilter := Filter.Ref;
  Result.GroupID := GroupID;
  Result.SubGroupID := SubGroupID;
end;

function CollisionGroup: TCollisionGroup;
begin
  Result.GroupFilter := nil;
  Result.GroupID := InvalidGroup;
  Result.SubGroupID := InvalidGroup;
end;

{ TStateRecorder }

class operator TStateRecorder.Implicit(const Value: TStateRecorder): JPH_StateRecorder;
begin
  Result := Value.Ref;
end;

class operator TStateRecorder.Implicit(const Value: JPH_StateRecorder): TStateRecorder;
begin
  Result.Ref := Value;
end;

function NewStateRecorder: TStateRecorder;
begin
  StartPhysics;
  Result.Ref := JPH_StateRecorderCreate;
end;

procedure TStateRecorder.Free;
begin
  if Ref <> nil then
    JPH_StateRecorderDestroy(Ref);
  Ref := nil;
end;

function TStateRecorder.IsNil: Boolean;
begin
  Result := Ref = nil;
end;

procedure TStateRecorder.Rewind;
begin
  JPH_StateRecorderRewind(Ref);
end;

procedure TStateRecorder.Clear;
begin
  JPH_StateRecorderClear(Ref);
end;

function TStateRecorder.GetData: TArray<Byte>;
begin
  Result := nil;
  SetLength(Result, JPH_StateRecorderGetDataSize(Ref));
  if Length(Result) > 0 then
    JPH_StateRecorderGetData(Ref, @Result[0]);
end;

procedure TStateRecorder.SetData(const Data: array of Byte);
begin
  if Length(Data) = 0 then
    JPH_StateRecorderClear(Ref)
  else
    JPH_StateRecorderSetData(Ref, @Data[0], Length(Data));
end;

function TStateRecorder.IsEqual(Reference: TStateRecorder): Boolean;
begin
  Result := JPH_StateRecorderIsEqual(Ref, Reference.Ref);
end;

function TStateRecorder.GetDataSize: LongWord;
begin
  Result := JPH_StateRecorderGetDataSize(Ref);
end;

function TStateRecorder.GetEOF: Boolean;
begin
  Result := JPH_StateRecorderIsEOF(Ref);
end;

function TStateRecorder.GetFailed: Boolean;
begin
  Result := JPH_StateRecorderIsFailed(Ref);
end;

function TStateRecorder.GetValidating: Boolean;
begin
  Result := JPH_StateRecorderIsValidating(Ref);
end;

procedure TStateRecorder.SetValidating(Value: Boolean);
begin
  JPH_StateRecorderSetValidating(Ref, Value);
end;

{ TPhysicsMaterial }

class operator TPhysicsMaterial.Implicit(const Value: TPhysicsMaterial): JPH_PhysicsMaterial;
begin
  Result := Value.Ref;
end;

class operator TPhysicsMaterial.Implicit(const Value: JPH_PhysicsMaterial): TPhysicsMaterial;
begin
  Result.Share(Value);
end;

class operator TPhysicsMaterial.Initialize(var Value: TPhysicsMaterial);
begin
  Value.Ref := nil;
end;

class operator TPhysicsMaterial.Finalize(var Value: TPhysicsMaterial);
begin
  if Value.Ref <> nil then
    JPH_PhysicsMaterialRelease(Value.Ref);
  Value.Ref := nil;
end;

class operator TPhysicsMaterial.AddRef(var Value: TPhysicsMaterial);
begin
  if Value.Ref <> nil then
    JPH_PhysicsMaterialAddRef(Value.Ref);
end;

{ The source reference is added before the old one is released, so a record
  copied onto itself keeps its material }

class operator TPhysicsMaterial.Copy(constref Source: TPhysicsMaterial; var Dest: TPhysicsMaterial);
begin
  if Source.Ref <> nil then
    JPH_PhysicsMaterialAddRef(Source.Ref);
  if Dest.Ref <> nil then
    JPH_PhysicsMaterialRelease(Dest.Ref);
  Dest.Ref := Source.Ref;
end;

class operator TPhysicsMaterial.Equal(const A, B: TPhysicsMaterial): Boolean;
begin
  Result := A.Ref = B.Ref;
end;

class operator TPhysicsMaterial.NotEqual(const A, B: TPhysicsMaterial): Boolean;
begin
  Result := A.Ref <> B.Ref;
end;

{ Own takes over a reference made for this record, and Share adds a reference
  of its own. Both release the reference held before, as a function result
  may arrive holding the value of the variable it is assigned to. }

procedure TPhysicsMaterial.Own(Value: JPH_PhysicsMaterial);
begin
  if Ref <> nil then
    JPH_PhysicsMaterialRelease(Ref);
  Ref := Value;
end;

procedure TPhysicsMaterial.Share(Value: JPH_PhysicsMaterial);
begin
  if Value <> nil then
    JPH_PhysicsMaterialAddRef(Value);
  Own(Value);
end;

procedure TPhysicsMaterial.Free;
begin
  if Ref <> nil then
    JPH_PhysicsMaterialRelease(Ref);
  Ref := nil;
end;

function TPhysicsMaterial.IsNil: Boolean;
begin
  Result := Ref = nil;
end;

function TPhysicsMaterial.GetName: string;
begin
  if Ref = nil then
    Result := ''
  else
    Result := JPH_PhysicsMaterialGetDebugName(Ref);
end;

function TPhysicsMaterial.GetColor: LongWord;
begin
  if Ref = nil then
    Result := 0
  else
    Result := JPH_PhysicsMaterialGetDebugColor(Ref);
end;

function NewPhysicsMaterial(const Name: string; Color: LongWord = $FF808080): TPhysicsMaterial;
begin
  StartPhysics;
  Result.Own(JPH_PhysicsMaterialCreate(PAnsiChar(AnsiString(Name)), Color));
end;

{ TShape }

class operator TShape.Implicit(const Value: TShape): JPH_Shape;
begin
  Result := Value.Ref;
end;

class operator TShape.Implicit(const Value: JPH_Shape): TShape;
begin
  Result.Share(Value);
end;

class operator TShape.Initialize(var Value: TShape);
begin
  Value.Ref := nil;
end;

class operator TShape.Finalize(var Value: TShape);
begin
  if Value.Ref <> nil then
    JPH_ShapeRelease(Value.Ref);
  Value.Ref := nil;
end;

class operator TShape.AddRef(var Value: TShape);
begin
  if Value.Ref <> nil then
    JPH_ShapeAddRef(Value.Ref);
end;

{ The source reference is added before the old one is released, so a record
  copied onto itself keeps its shape }

class operator TShape.Copy(constref Source: TShape; var Dest: TShape);
begin
  if Source.Ref <> nil then
    JPH_ShapeAddRef(Source.Ref);
  if Dest.Ref <> nil then
    JPH_ShapeRelease(Dest.Ref);
  Dest.Ref := Source.Ref;
end;

{ Own takes over a reference made for this record, and Share adds a reference
  of its own. Both release the reference held before, as a function result
  may arrive holding the value of the variable it is assigned to. }

procedure TShape.Own(Value: JPH_Shape);
begin
  if Ref <> nil then
    JPH_ShapeRelease(Ref);
  Ref := Value;
end;

procedure TShape.Share(Value: JPH_Shape);
begin
  if Value <> nil then
    JPH_ShapeAddRef(Value);
  Own(Value);
end;

class operator TShape.Equal(const A, B: TShape): Boolean;
begin
  Result := A.Ref = B.Ref;
end;

class operator TShape.NotEqual(const A, B: TShape): Boolean;
begin
  Result := A.Ref <> B.Ref;
end;

function NewSphere(Radius: Float): TShape;
begin
  StartPhysics;
  Result.Own(JPH_SphereShapeCreate(Radius));
end;

function NewBox(const HalfExtent: TVec3; ConvexRadius: Float = DefaultConvexRadius): TShape;
begin
  StartPhysics;
  Result.Own(JPH_BoxShapeCreate(HalfExtent, ConvexRadius));
end;

function NewBox(HalfX, HalfY, HalfZ: Float; ConvexRadius: Float = DefaultConvexRadius): TShape;
begin
  Result := NewBox(Vec3(HalfX, HalfY, HalfZ), ConvexRadius);
end;

function NewCapsule(HalfHeight, Radius: Float): TShape;
begin
  StartPhysics;
  Result.Own(JPH_CapsuleShapeCreate(HalfHeight, Radius));
end;

function NewCylinder(HalfHeight, Radius: Float; ConvexRadius: Float = DefaultConvexRadius): TShape;
begin
  StartPhysics;
  Result.Own(JPH_CylinderShapeCreate(HalfHeight, Radius, ConvexRadius));
end;

function NewConvexHull(const Points: array of TVec3;
  MaxConvexRadius: Float = DefaultConvexRadius): TShape;
begin
  StartPhysics;
  if Length(Points) = 0 then
    Result.Own(nil)
  else
    Result.Own(JPH_ConvexHullShapeCreate(@Points[0], Length(Points), MaxConvexRadius));
end;

function NewPlane(const Normal: TVec3; Constant: Float; HalfExtent: Float = 1000): TShape;
begin
  StartPhysics;
  Result.Own(JPH_PlaneShapeCreate(Normal, Constant, HalfExtent));
end;

function NewPlane(NormalX, NormalY, NormalZ, Constant: Float; HalfExtent: Float = 1000): TShape;
begin
  Result := NewPlane(Vec3(NormalX, NormalY, NormalZ), Constant, HalfExtent);
end;

function NewTriangle(const V1, V2, V3: TVec3; ConvexRadius: Float = 0): TShape;
begin
  StartPhysics;
  Result.Own(JPH_TriangleShapeCreate(V1, V2, V3, ConvexRadius));
end;

function NewTaperedCapsule(HalfHeight, TopRadius, BottomRadius: Float): TShape;
begin
  StartPhysics;
  Result.Own(JPH_TaperedCapsuleShapeCreate(HalfHeight, TopRadius, BottomRadius));
end;

function NewTaperedCylinder(HalfHeight, TopRadius, BottomRadius: Float;
  ConvexRadius: Float = DefaultConvexRadius): TShape;
begin
  StartPhysics;
  Result.Own(JPH_TaperedCylinderShapeCreate(HalfHeight, TopRadius, BottomRadius, ConvexRadius));
end;

{ Each triangle takes three indices, and any indices left over are ignored }

function NewMesh(const Vertices: array of TVec3; const Indices: array of LongWord): TShape;
begin
  StartPhysics;
  if (Length(Vertices) = 0) or (Length(Indices) < 3) then
    Result.Own(nil)
  else
    Result.Own(JPH_MeshShapeCreate(@Vertices[0], Length(Vertices), @Indices[0], Length(Indices) div 3));
end;

function NewHeightField(const Samples: array of Single; const Offset, Scale: TVec3;
  SampleCount: LongWord): TShape;
begin
  StartPhysics;
  if (SampleCount = 0) or (LongWord(Length(Samples)) < SampleCount * SampleCount) then
    Result.Own(nil)
  else
    Result.Own(JPH_HeightFieldShapeCreate(@Samples[0], Offset, Scale, SampleCount));
end;

function NewEmptyShape(const CenterOfMass: TVec3): TShape;
begin
  StartPhysics;
  Result.Own(JPH_EmptyShapeCreate(CenterOfMass));
end;

function NewEmptyShape(X, Y, Z: Float): TShape;
begin
  Result := NewEmptyShape(Vec3(X, Y, Z));
end;

function NewStaticCompound(const SubShapes: array of TSubShapeSettings): TShape;
begin
  StartPhysics;
  if Length(SubShapes) = 0 then
    Result.Own(nil)
  else
    Result.Own(JPH_StaticCompoundShapeCreate(@SubShapes[0], Length(SubShapes)));
end;

function NewMutableCompound(const SubShapes: array of TSubShapeSettings): TShape;
begin
  StartPhysics;
  if Length(SubShapes) = 0 then
    Result.Own(JPH_MutableCompoundShapeCreate(nil, 0))
  else
    Result.Own(JPH_MutableCompoundShapeCreate(@SubShapes[0], Length(SubShapes)));
end;

function NewRotatedTranslated(Shape: TShape; const Position: TVec3;
  const Rotation: TQuaternion): TShape;
begin
  StartPhysics;
  Result.Own(JPH_RotatedTranslatedShapeCreate(Shape.Ref, Position, Rotation));
end;

function NewRotatedTranslated(Shape: TShape; X, Y, Z: Float; const Rotation: TQuaternion): TShape;
begin
  Result := NewRotatedTranslated(Shape, Vec3(X, Y, Z), Rotation);
end;

function NewScaled(Shape: TShape; const Scale: TVec3): TShape;
begin
  StartPhysics;
  Result.Own(JPH_ScaledShapeCreate(Shape.Ref, Scale));
end;

function NewScaled(Shape: TShape; X, Y, Z: Float): TShape;
begin
  Result := NewScaled(Shape, Vec3(X, Y, Z));
end;

function NewOffsetCenterOfMass(Shape: TShape; const Offset: TVec3): TShape;
begin
  StartPhysics;
  Result.Own(JPH_OffsetCenterOfMassShapeCreate(Shape.Ref, Offset));
end;

function NewOffsetCenterOfMass(Shape: TShape; X, Y, Z: Float): TShape;
begin
  Result := NewOffsetCenterOfMass(Shape, Vec3(X, Y, Z));
end;

function NewConvexHull(const Settings: TConvexHullSettings): TShape;
begin
  StartPhysics;
  Result.Own(JPH_ConvexHullShapeCreateFromSettings(Settings));
end;

function NewMesh(const Settings: TMeshSettings): TShape;
begin
  StartPhysics;
  Result.Own(JPH_MeshShapeCreateFromSettings(Settings));
end;

function NewHeightField(const Settings: THeightFieldSettings): TShape;
begin
  StartPhysics;
  Result.Own(JPH_HeightFieldShapeCreateFromSettings(Settings));
end;

procedure TShape.Free;
begin
  if Ref <> nil then
    JPH_ShapeRelease(Ref);
  Ref := nil;
end;

function TShape.IsNil: Boolean;
begin
  Result := Ref = nil;
end;

procedure TShape.GetBounds(out Min, Max: TVec3);
begin
  JPH_ShapeGetLocalBounds(Ref, Min, Max);
end;

function TShape.AddShape(const Position: TVec3; const Rotation: TQuaternion; Shape: TShape;
  UserData: LongWord = 0): Integer;
begin
  Result := JPH_MutableCompoundShapeAddShape(Ref, Position, Rotation, Shape.Ref, UserData);
end;

procedure TShape.RemoveShape(Index: Integer);
begin
  JPH_MutableCompoundShapeRemoveShape(Ref, Index);
end;

procedure TShape.ModifyShape(Index: Integer; const Position: TVec3; const Rotation: TQuaternion);
begin
  JPH_MutableCompoundShapeModifyShape(Ref, Index, Position, Rotation, nil);
end;

procedure TShape.ModifyShape(Index: Integer; const Position: TVec3; const Rotation: TQuaternion;
  Shape: TShape);
begin
  JPH_MutableCompoundShapeModifyShape(Ref, Index, Position, Rotation, Shape.Ref);
end;

procedure TShape.AdjustCenterOfMass;
begin
  JPH_MutableCompoundShapeAdjustCenterOfMass(Ref);
end;

function TShape.GetKind: TShapeKind;
begin
  Result := JPH_ShapeGetKind(Ref);
end;

function TShape.GetVolume: Float;
begin
  Result := JPH_ShapeGetVolume(Ref);
end;

function TShape.GetCenterOfMass: TVec3;
begin
  JPH_ShapeGetCenterOfMass(Ref, Result);
end;

function TShape.GetSubShapeCount: Integer;
begin
  Result := JPH_CompoundShapeGetSubShapeCount(Ref);
end;

function TShape.GetSubShape(Index: Integer): TSubShapeSettings;
begin
  JPH_CompoundShapeGetSubShape(Ref, Index, Result);
end;

function TShape.GetInnerShape: TShape;
begin
  Result.Share(JPH_DecoratedShapeGetInnerShape(Ref));
end;

function TShape.GetTranslation: TVec3;
begin
  JPH_RotatedTranslatedShapeGetPosition(Ref, Result);
end;

function TShape.GetRotation: TQuaternion;
begin
  JPH_RotatedTranslatedShapeGetRotation(Ref, Result);
end;

function TShape.GetScale: TVec3;
begin
  JPH_ScaledShapeGetScale(Ref, Result);
end;

function TShape.GetOffset: TVec3;
begin
  JPH_OffsetCenterOfMassShapeGetOffset(Ref, Result);
end;

function TShape.GetDensity: Float;
begin
  Result := JPH_ConvexShapeGetDensity(Ref);
end;

procedure TShape.SetDensity(Value: Float);
begin
  JPH_ConvexShapeSetDensity(Ref, Value);
end;

function TShape.GetMaterial: TPhysicsMaterial;
begin
  Result.Share(JPH_ConvexShapeGetMaterial(Ref));
end;

procedure TShape.SetMaterial(const Value: TPhysicsMaterial);
begin
  JPH_ConvexShapeSetMaterial(Ref, Value.Ref);
end;

function TShape.GetUserData: UInt64;
begin
  Result := JPH_ShapeGetUserData(Ref);
end;

procedure TShape.SetUserData(Value: UInt64);
begin
  JPH_ShapeSetUserData(Ref, Value);
end;

function TShape.GetMustBeStatic: Boolean;
begin
  Result := JPH_ShapeMustBeStatic(Ref);
end;

function TShape.GetInnerRadius: Float;
begin
  Result := JPH_ShapeGetInnerRadius(Ref);
end;

function TShape.GetSampleCount: Integer;
begin
  Result := JPH_HeightFieldShapeGetSampleCount(Ref);
end;

function TShape.GetBlockSize: Integer;
begin
  Result := JPH_HeightFieldShapeGetBlockSize(Ref);
end;

function TShape.GetMinHeightValue: Float;
begin
  Result := JPH_HeightFieldShapeGetMinHeightValue(Ref);
end;

function TShape.GetMaxHeightValue: Float;
begin
  Result := JPH_HeightFieldShapeGetMaxHeightValue(Ref);
end;

procedure TShape.GetMassProperties(out Mass: Float; out Inertia: TMatrix4x4);
begin
  JPH_ShapeGetMassProperties(Ref, Mass, Inertia);
end;

procedure TShape.GetWorldBounds(const Transform: TMatrix4x4; const Scale: TVec3; out Min, Max: TVec3);
begin
  JPH_ShapeGetWorldSpaceBounds(Ref, Transform, Scale, Min, Max);
end;

function TShape.LeafShape(SubShapeID: LongWord; out Remainder: LongWord): TShape;
begin
  Result.Share(JPH_ShapeGetLeafShape(Ref, SubShapeID, Remainder));
end;

function TShape.MaterialOf(SubShapeID: LongWord): TPhysicsMaterial;
begin
  Result.Share(JPH_ShapeGetMaterial(Ref, SubShapeID));
end;

function TShape.SurfaceNormal(SubShapeID: LongWord; const LocalPosition: TVec3): TVec3;
begin
  JPH_ShapeGetSurfaceNormal(Ref, SubShapeID, LocalPosition, Result);
end;

{ A supporting face has at most 32 vertices }

function TShape.SupportingFace(SubShapeID: LongWord; const Direction, Scale: TVec3;
  const Transform: TMatrix4x4): TArray<TVec3>;
begin
  Result := nil;
  SetLength(Result, 32);
  SetLength(Result, JPH_ShapeGetSupportingFace(Ref, SubShapeID, Direction, Scale, Transform, @Result[0], 32));
end;

procedure TShape.GetSubmergedVolume(const Transform: TMatrix4x4; const Scale, PlaneNormal: TVec3;
  PlaneConstant: Float; out TotalVolume, SubmergedVolume: Float; out CenterOfBuoyancy: TVec3);
begin
  JPH_ShapeGetSubmergedVolume(Ref, Transform, Scale, PlaneNormal, PlaneConstant, TotalVolume, SubmergedVolume,
    CenterOfBuoyancy);
end;

function TShape.CastRay(const Origin, Direction: TVec3; out Fraction: Float; out SubShapeID: LongWord): Boolean;
begin
  Result := JPH_ShapeCastRay(Ref, Origin, Direction, Fraction, SubShapeID);
end;

function TShape.CollidePoint(const Point: TVec3): Boolean;
begin
  Result := JPH_ShapeCollidePoint(Ref, Point);
end;

function TShape.ScaleShape(const Scale: TVec3): TShape;
begin
  Result.Own(JPH_ShapeScaleShape(Ref, Scale));
end;

{ The triangles are counted first, then copied into an array of that size }

function TShape.Triangles(const Scale: TVec3): TArray<TVec3>;
var
  Count: LongWord;
begin
  Result := nil;
  Count := JPH_ShapeGetTriangles(Ref, Scale, nil, 0);
  if Count = 0 then
    Exit;
  SetLength(Result, Count * 3);
  JPH_ShapeGetTriangles(Ref, Scale, @Result[0], Count);
end;

function TShape.MeshMaterialIndex(SubShapeID: LongWord): LongWord;
begin
  Result := JPH_MeshShapeGetMaterialIndex(Ref, SubShapeID);
end;

function TShape.MeshTriangleUserData(SubShapeID: LongWord): LongWord;
begin
  Result := JPH_MeshShapeGetTriangleUserData(Ref, SubShapeID);
end;

function TShape.HeightPosition(X, Y: Integer): TVec3;
begin
  JPH_HeightFieldShapeGetPosition(Ref, X, Y, Result);
end;

function TShape.IsNoCollision(X, Y: Integer): Boolean;
begin
  Result := JPH_HeightFieldShapeIsNoCollision(Ref, X, Y);
end;

function TShape.ProjectOntoSurface(const LocalPosition: TVec3; out SurfacePosition: TVec3;
  out SubShapeID: LongWord): Boolean;
begin
  Result := JPH_HeightFieldShapeProjectOntoSurface(Ref, LocalPosition, SurfacePosition, SubShapeID);
end;

function TShape.GetHeights(X, Y, SizeX, SizeY: Integer): TArray<Single>;
begin
  Result := nil;
  if (SizeX < 1) or (SizeY < 1) then
    Exit;
  SetLength(Result, SizeX * SizeY);
  JPH_HeightFieldShapeGetHeights(Ref, X, Y, SizeX, SizeY, @Result[0]);
end;

procedure TShape.SetHeights(X, Y, SizeX, SizeY: Integer; const Heights: array of Single;
  ActiveEdgeCosThresholdAngle: Float = 0.996195);
begin
  if (SizeX < 1) or (SizeY < 1) or (Length(Heights) < SizeX * SizeY) then
    Exit;
  JPH_HeightFieldShapeSetHeights(Ref, X, Y, SizeX, SizeY, @Heights[0], ActiveEdgeCosThresholdAngle);
end;

function TShape.HeightFieldMaterial(X, Y: Integer): TPhysicsMaterial;
begin
  Result.Share(JPH_HeightFieldShapeGetMaterial(Ref, X, Y));
end;

function TShape.GetMaterials(X, Y, SizeX, SizeY: Integer): TArray<Byte>;
begin
  Result := nil;
  if (SizeX < 1) or (SizeY < 1) then
    Exit;
  SetLength(Result, SizeX * SizeY);
  JPH_HeightFieldShapeGetMaterials(Ref, X, Y, SizeX, SizeY, @Result[0]);
end;

function TShape.SetMaterials(X, Y, SizeX, SizeY: Integer; const Indices: array of Byte): Boolean;
begin
  Result := (SizeX > 0) and (SizeY > 0) and (Length(Indices) >= SizeX * SizeY);
  if Result then
    Result := JPH_HeightFieldShapeSetMaterials(Ref, X, Y, SizeX, SizeY, @Indices[0], nil, 0);
end;

{ TPhysicsMaterial holds only the handle of a material, so an array of
  materials can be passed as an array of handles }

function TShape.SetMaterials(X, Y, SizeX, SizeY: Integer; const Indices: array of Byte;
  const Materials: array of TPhysicsMaterial): Boolean;
begin
  Result := (SizeX > 0) and (SizeY > 0) and (Length(Indices) >= SizeX * SizeY) and (Length(Materials) > 0);
  if Result then
    Result := JPH_HeightFieldShapeSetMaterials(Ref, X, Y, SizeX, SizeY, @Indices[0], @Materials[0], Length(Materials));
end;

function SubShape(Shape: TShape; const Position: TVec3; const Rotation: TQuaternion;
  UserData: LongWord = 0): TSubShapeSettings;
begin
  Result.Shape := Shape.Ref;
  Result.Position := Position;
  Result.Rotation := Rotation;
  Result.UserData := UserData;
end;

{ TBody }

class operator TBody.Implicit(const Value: TBody): JPH_Body;
begin
  Result := Value.Ref;
end;

class operator TBody.Implicit(const Value: JPH_Body): TBody;
begin
  Result.Ref := Value;
end;

class operator TBody.Equal(const A, B: TBody): Boolean;
begin
  Result := A.Ref = B.Ref;
end;

class operator TBody.NotEqual(const A, B: TBody): Boolean;
begin
  Result := A.Ref <> B.Ref;
end;

procedure TBody.Free;
begin
  if Ref <> nil then
    JPH_BodyDestroy(Ref);
  Ref := nil;
end;

function TBody.IsNil: Boolean;
begin
  Result := Ref = nil;
end;

procedure TBody.SetPositionAndRotation(const Position: TVec3; const Rotation: TQuaternion);
begin
  JPH_BodySetPositionAndRotation(Ref, Position, Rotation, True);
end;

procedure TBody.AddForce(const Force: TVec3);
begin
  JPH_BodyAddForce(Ref, Force);
end;

procedure TBody.AddForce(const Force, Point: TVec3);
begin
  JPH_BodyAddForceAtPoint(Ref, Force, Point);
end;

procedure TBody.AddTorque(const Torque: TVec3);
begin
  JPH_BodyAddTorque(Ref, Torque);
end;

procedure TBody.AddImpulse(const Impulse: TVec3);
begin
  JPH_BodyAddImpulse(Ref, Impulse);
end;

procedure TBody.AddImpulse(const Impulse, Point: TVec3);
begin
  JPH_BodyAddImpulseAtPoint(Ref, Impulse, Point);
end;

procedure TBody.AddAngularImpulse(const Impulse: TVec3);
begin
  JPH_BodyAddAngularImpulse(Ref, Impulse);
end;

procedure TBody.MoveKinematic(const Position: TVec3; const Rotation: TQuaternion; DeltaTime: Float);
begin
  JPH_BodyMoveKinematic(Ref, Position, Rotation, DeltaTime);
end;

function TBody.GetSpace: JPH_PhysicsSystem;
begin
  Result := JPH_BodyGetSystem(Ref);
end;

function TBody.GetID: LongWord;
begin
  Result := JPH_BodyGetID(Ref);
end;

function TBody.GetUserData: Pointer;
begin
  Result := JPH_BodyGetUserData(Ref);
end;

procedure TBody.SetUserData(Value: Pointer);
begin
  JPH_BodySetUserData(Ref, Value);
end;

function TBody.GetShape: TShape;
begin
  Result.Share(JPH_BodyGetShape(Ref));
end;

procedure TBody.SetShape(const Value: TShape);
begin
  JPH_BodySetShape(Ref, Value.Ref, True, True);
end;

function TBody.GetMotionType: TMotionType;
begin
  Result := JPH_BodyGetMotionType(Ref);
end;

procedure TBody.SetMotionType(Value: TMotionType);
begin
  JPH_BodySetMotionType(Ref, Value, True);
end;

function TBody.GetObjectLayer: LongWord;
begin
  Result := JPH_BodyGetObjectLayer(Ref);
end;

procedure TBody.SetObjectLayer(Value: LongWord);
begin
  JPH_BodySetObjectLayer(Ref, Value);
end;

function TBody.GetSensor: Boolean;
begin
  Result := JPH_BodyIsSensor(Ref);
end;

procedure TBody.SetSensor(Value: Boolean);
begin
  JPH_BodySetSensor(Ref, Value);
end;

function TBody.GetActive: Boolean;
begin
  Result := JPH_BodyIsActive(Ref);
end;

procedure TBody.SetActive(Value: Boolean);
begin
  if Value then
    JPH_BodyActivate(Ref)
  else
    JPH_BodyDeactivate(Ref);
end;

function TBody.GetPosition: TVec3;
begin
  JPH_BodyGetPosition(Ref, Result);
end;

procedure TBody.SetPosition(const Value: TVec3);
begin
  JPH_BodySetPosition(Ref, Value, True);
end;

function TBody.GetRotation: TQuaternion;
begin
  JPH_BodyGetRotation(Ref, Result);
end;

procedure TBody.SetRotation(const Value: TQuaternion);
begin
  JPH_BodySetRotation(Ref, Value, True);
end;

function TBody.GetCenterOfMassPosition: TVec3;
begin
  JPH_BodyGetCenterOfMassPosition(Ref, Result);
end;

function TBody.GetWorldTransform: TMatrix4x4;
begin
  JPH_BodyGetWorldTransform(Ref, Result);
end;

function TBody.GetCenterOfMassTransform: TMatrix4x4;
begin
  JPH_BodyGetCenterOfMassTransform(Ref, Result);
end;

function TBody.GetLinearVelocity: TVec3;
begin
  JPH_BodyGetLinearVelocity(Ref, Result);
end;

procedure TBody.SetLinearVelocity(const Value: TVec3);
begin
  JPH_BodySetLinearVelocity(Ref, Value);
end;

function TBody.GetAngularVelocity: TVec3;
begin
  JPH_BodyGetAngularVelocity(Ref, Result);
end;

procedure TBody.SetAngularVelocity(const Value: TVec3);
begin
  JPH_BodySetAngularVelocity(Ref, Value);
end;

function TBody.GetFriction: Float;
begin
  Result := JPH_BodyGetFriction(Ref);
end;

procedure TBody.SetFriction(Value: Float);
begin
  JPH_BodySetFriction(Ref, Value);
end;

function TBody.GetRestitution: Float;
begin
  Result := JPH_BodyGetRestitution(Ref);
end;

procedure TBody.SetRestitution(Value: Float);
begin
  JPH_BodySetRestitution(Ref, Value);
end;

function TBody.GetGravityFactor: Float;
begin
  Result := JPH_BodyGetGravityFactor(Ref);
end;

procedure TBody.SetGravityFactor(Value: Float);
begin
  JPH_BodySetGravityFactor(Ref, Value);
end;

function TBody.IsStatic: Boolean;
begin
  Result := JPH_BodyIsStatic(Ref);
end;

function TBody.IsKinematic: Boolean;
begin
  Result := JPH_BodyIsKinematic(Ref);
end;

function TBody.IsDynamic: Boolean;
begin
  Result := JPH_BodyIsDynamic(Ref);
end;

function TBody.CanBeKinematicOrDynamic: Boolean;
begin
  Result := JPH_BodyCanBeKinematicOrDynamic(Ref);
end;

procedure TBody.ResetSleepTimer;
begin
  JPH_BodyResetSleepTimer(Ref);
end;

procedure TBody.SetLinearVelocityClamped(const Velocity: TVec3);
begin
  JPH_BodySetLinearVelocityClamped(Ref, Velocity);
end;

procedure TBody.SetAngularVelocityClamped(const Velocity: TVec3);
begin
  JPH_BodySetAngularVelocityClamped(Ref, Velocity);
end;

function TBody.PointVelocity(const Point: TVec3): TVec3;
begin
  JPH_BodyGetPointVelocity(Ref, Point, Result);
end;

procedure TBody.GetWorldBounds(out Min, Max: TVec3);
begin
  JPH_BodyGetWorldSpaceBounds(Ref, Min, Max);
end;

procedure TBody.NotifyShapeChanged(const PreviousCenterOfMass: TVec3; UpdateMass: Boolean = True;
  Activate: Boolean = True);
begin
  JPH_BodyNotifyShapeChanged(Ref, PreviousCenterOfMass, UpdateMass, Activate);
end;

procedure TBody.SaveState(Recorder: TStateRecorder);
begin
  JPH_BodySaveState(Ref, Recorder.Ref);
end;

procedure TBody.RestoreState(Recorder: TStateRecorder);
begin
  JPH_BodyRestoreState(Ref, Recorder.Ref);
end;

procedure TBody.GetInverseInertia(out Diagonal: TVec3; out Rotation: TQuaternion);
begin
  JPH_BodyGetInverseInertia(Ref, Diagonal, Rotation);
end;

procedure TBody.SetInverseInertia(const Diagonal: TVec3; const Rotation: TQuaternion);
begin
  JPH_BodySetInverseInertia(Ref, Diagonal, Rotation);
end;

procedure TBody.SetMassProperties(AllowedDOFs: TAllowedDOFs; Mass: Float; const Inertia: TMatrix4x4);
begin
  JPH_BodySetMassProperties(Ref, AllowedDOFs, Mass, Inertia);
end;

procedure TBody.ScaleToMass(Mass: Float);
begin
  JPH_BodyScaleToMass(Ref, Mass);
end;

procedure TBody.ResetForce;
begin
  JPH_BodyResetForce(Ref);
end;

procedure TBody.ResetTorque;
begin
  JPH_BodyResetTorque(Ref);
end;

procedure TBody.ResetMotion;
begin
  JPH_BodyResetMotion(Ref);
end;

function TBody.GetAllowSleeping: Boolean;
begin
  Result := JPH_BodyGetAllowSleeping(Ref);
end;

procedure TBody.SetAllowSleeping(Value: Boolean);
begin
  JPH_BodySetAllowSleeping(Ref, Value);
end;

function TBody.GetCollisionGroup: TCollisionGroup;
begin
  JPH_BodyGetCollisionGroup(Ref, Result);
end;

procedure TBody.SetCollisionGroup(const Value: TCollisionGroup);
begin
  JPH_BodySetCollisionGroup(Ref, Value);
end;

function TBody.GetCollideKinematicVsNonDynamic: Boolean;
begin
  Result := JPH_BodyGetCollideKinematicVsNonDynamic(Ref);
end;

procedure TBody.SetCollideKinematicVsNonDynamic(Value: Boolean);
begin
  JPH_BodySetCollideKinematicVsNonDynamic(Ref, Value);
end;

function TBody.GetUseManifoldReduction: Boolean;
begin
  Result := JPH_BodyGetUseManifoldReduction(Ref);
end;

procedure TBody.SetUseManifoldReduction(Value: Boolean);
begin
  JPH_BodySetUseManifoldReduction(Ref, Value);
end;

function TBody.GetApplyGyroscopicForce: Boolean;
begin
  Result := JPH_BodyGetApplyGyroscopicForce(Ref);
end;

procedure TBody.SetApplyGyroscopicForce(Value: Boolean);
begin
  JPH_BodySetApplyGyroscopicForce(Ref, Value);
end;

function TBody.GetEnhancedInternalEdgeRemoval: Boolean;
begin
  Result := JPH_BodyGetEnhancedInternalEdgeRemoval(Ref);
end;

procedure TBody.SetEnhancedInternalEdgeRemoval(Value: Boolean);
begin
  JPH_BodySetEnhancedInternalEdgeRemoval(Ref, Value);
end;

function TBody.GetLinearDamping: Float;
begin
  Result := JPH_BodyGetLinearDamping(Ref);
end;

procedure TBody.SetLinearDamping(Value: Float);
begin
  JPH_BodySetLinearDamping(Ref, Value);
end;

function TBody.GetAngularDamping: Float;
begin
  Result := JPH_BodyGetAngularDamping(Ref);
end;

procedure TBody.SetAngularDamping(Value: Float);
begin
  JPH_BodySetAngularDamping(Ref, Value);
end;

function TBody.GetMaxLinearVelocity: Float;
begin
  Result := JPH_BodyGetMaxLinearVelocity(Ref);
end;

procedure TBody.SetMaxLinearVelocity(Value: Float);
begin
  JPH_BodySetMaxLinearVelocity(Ref, Value);
end;

function TBody.GetMaxAngularVelocity: Float;
begin
  Result := JPH_BodyGetMaxAngularVelocity(Ref);
end;

procedure TBody.SetMaxAngularVelocity(Value: Float);
begin
  JPH_BodySetMaxAngularVelocity(Ref, Value);
end;

function TBody.GetInverseMass: Float;
begin
  Result := JPH_BodyGetInverseMass(Ref);
end;

procedure TBody.SetInverseMass(Value: Float);
begin
  JPH_BodySetInverseMass(Ref, Value);
end;

function TBody.GetLocalSpaceInverseInertia: TMatrix4x4;
begin
  JPH_BodyGetLocalSpaceInverseInertia(Ref, Result);
end;

function TBody.GetAllowedDOFs: TAllowedDOFs;
begin
  Result := JPH_BodyGetAllowedDOFs(Ref);
end;

function TBody.GetAccumulatedForce: TVec3;
begin
  JPH_BodyGetAccumulatedForce(Ref, Result);
end;

function TBody.GetAccumulatedTorque: TVec3;
begin
  JPH_BodyGetAccumulatedTorque(Ref, Result);
end;

function TBody.GetMotionQuality: TMotionQuality;
begin
  Result := JPH_BodyGetMotionQuality(Ref);
end;

procedure TBody.SetMotionQuality(Value: TMotionQuality);
begin
  JPH_BodySetMotionQuality(Ref, Value);
end;

function TBody.GetNumVelocityStepsOverride: LongWord;
begin
  Result := JPH_BodyGetNumVelocityStepsOverride(Ref);
end;

procedure TBody.SetNumVelocityStepsOverride(Value: LongWord);
begin
  JPH_BodySetNumVelocityStepsOverride(Ref, Value);
end;

function TBody.GetNumPositionStepsOverride: LongWord;
begin
  Result := JPH_BodyGetNumPositionStepsOverride(Ref);
end;

procedure TBody.SetNumPositionStepsOverride(Value: LongWord);
begin
  JPH_BodySetNumPositionStepsOverride(Ref, Value);
end;

procedure TBody.Add(Activate: Boolean = True);
begin
  JPH_BodyAdd(Ref, Activate);
end;

procedure TBody.Remove;
begin
  JPH_BodyRemove(Ref);
end;

function TBody.GetAdded: Boolean;
begin
  Result := JPH_BodyIsAdded(Ref);
end;

procedure TBody.AddLinearVelocity(const Velocity: TVec3);
begin
  JPH_BodyAddLinearVelocity(Ref, Velocity);
end;

procedure TBody.AddLinearAndAngularVelocity(const Velocity, AngularVelocity: TVec3);
begin
  JPH_BodyAddLinearAndAngularVelocity(Ref, Velocity, AngularVelocity);
end;

procedure TBody.SetLinearAndAngularVelocity(const Velocity, AngularVelocity: TVec3);
begin
  JPH_BodySetLinearAndAngularVelocity(Ref, Velocity, AngularVelocity);
end;

procedure TBody.SetPositionRotationAndVelocity(const Position: TVec3; const Rotation: TQuaternion;
  const Velocity, AngularVelocity: TVec3);
begin
  JPH_BodySetPositionRotationAndVelocity(Ref, Position, Rotation, Velocity, AngularVelocity);
end;

procedure TBody.AddForceAndTorque(const Force, Torque: TVec3);
begin
  JPH_BodyAddForceAndTorque(Ref, Force, Torque);
end;

procedure TBody.InvalidateContactCache;
begin
  JPH_BodyInvalidateContactCache(Ref);
end;

function TBody.ApplyBuoyancyImpulse(const SurfacePosition, SurfaceNormal: TVec3;
  Buoyancy, LinearDrag, AngularDrag: Float; const FluidVelocity, Gravity: TVec3; DeltaTime: Float): Boolean;
begin
  Result := JPH_BodyApplyBuoyancyImpulse(Ref, SurfacePosition, SurfaceNormal, Buoyancy, LinearDrag, AngularDrag,
    FluidVelocity, Gravity, DeltaTime);
end;

function TBody.MaterialOf(SubShapeID: LongWord): TPhysicsMaterial;
begin
  Result.Share(JPH_BodyGetMaterial(Ref, SubShapeID));
end;

function TBody.SurfaceNormal(SubShapeID: LongWord; const Position: TVec3): TVec3;
begin
  JPH_BodyGetWorldSpaceSurfaceNormal(Ref, SubShapeID, Position, Result);
end;

function TBody.GetWorldInverseInertia: TMatrix4x4;
begin
  JPH_BodyGetWorldInverseInertia(Ref, Result);
end;

{ TSpaceBodyEnumerator }

{ The bodies are copied when the loop starts, so bodies may be freed while
  looping over them }

class function TSpaceBodyEnumerator.Create(Space: JPH_PhysicsSystem): TSpaceBodyEnumerator;
var
  Count: LongWord;
begin
  Result.FIndex := -1;
  Count := JPH_PhysicsSystemGetBodyCount(Space);
  SetLength(Result.FBodies, Count);
  if Count > 0 then
    Count := JPH_PhysicsSystemGetBodies(Space, @Result.FBodies[0], Count);
  SetLength(Result.FBodies, Count);
end;

function TSpaceBodyEnumerator.MoveNext: Boolean;
begin
  Inc(FIndex);
  Result := FIndex < Length(FBodies);
end;

function TSpaceBodyEnumerator.GetCurrent: TBody;
begin
  Result.Ref := FBodies[FIndex];
end;

function TSpaceBodyEnumerator.GetEnumerator: TSpaceBodyEnumerator;
begin
  Result := Self;
end;

{ TSpace }

class operator TSpace.Implicit(const Value: TSpace): JPH_PhysicsSystem;
begin
  Result := Value.Ref;
end;

class operator TSpace.Implicit(const Value: JPH_PhysicsSystem): TSpace;
begin
  Result.Ref := Value;
end;

procedure TSpace.Free;
begin
  if Ref <> nil then
    JPH_PhysicsSystemDestroy(Ref);
  Ref := nil;
end;

function TSpace.IsNil: Boolean;
begin
  Result := Ref = nil;
end;

function TSpace.Step(DeltaTime: Float; CollisionSteps: Integer = 1): LongWord;
begin
  Result := JPH_PhysicsSystemStep(Ref, DeltaTime, CollisionSteps);
end;

procedure TSpace.OptimizeBroadPhase;
begin
  JPH_PhysicsSystemOptimizeBroadPhase(Ref);
end;

function TSpace.NewBody(const Settings: TBodySettings; Activate: Boolean = True; Add: Boolean = True): TBody;
begin
  if Add then
    Result.Ref := JPH_BodyCreate(Ref, Settings, Activate)
  else
    Result.Ref := JPH_BodyCreateWithoutAdding(Ref, Settings);
end;

function TSpace.NewBody(Shape: TShape; const Position: TVec3): TBody;
var
  Settings: TBodySettings;
begin
  Settings := NewBodySettings;
  Settings.Shape := Shape.Ref;
  Settings.Position := Position;
  Result := NewBody(Settings);
end;

function TSpace.NewBody(Shape: TShape; X, Y, Z: Float): TBody;
begin
  Result := NewBody(Shape, Vec3(X, Y, Z));
end;

function TSpace.NewStaticBody(Shape: TShape; const Position: TVec3): TBody;
var
  Settings: TBodySettings;
begin
  Settings := NewBodySettings;
  Settings.Shape := Shape.Ref;
  Settings.Position := Position;
  Settings.MotionType := motionStatic;
  Settings.ObjectLayer := layerNonMoving;
  Result := NewBody(Settings, False);
end;

function TSpace.NewStaticBody(Shape: TShape; X, Y, Z: Float): TBody;
begin
  Result := NewStaticBody(Shape, Vec3(X, Y, Z));
end;

procedure TSpace.ReleaseBodies;
var
  Body: TBody;
begin
  for Body in Bodies do
    JPH_BodyDestroy(Body.Ref);
end;

procedure TSpace.SetContactCallbacks(const Callbacks: TContactCallbacks);
begin
  JPH_PhysicsSystemSetContactCallbacks(Ref, @Callbacks);
end;

procedure TSpace.ClearContactCallbacks;
begin
  JPH_PhysicsSystemSetContactCallbacks(Ref, nil);
end;

function TSpace.CastRay(const Origin, Direction: TVec3; out Hit: TRayHit; Filter: PQueryFilter = nil;
  Settings: PRayCastSettings = nil): Boolean;
begin
  Result := JPH_PhysicsSystemCastRay(Ref, Origin, Direction, Settings, Filter, Hit);
end;

{ The queries which return arrays make room for the most results asked for,
  and then shorten the array to the number found }

function TSpace.CastRay(const Origin, Direction: TVec3; MaxHits: Integer = 256; Filter: PQueryFilter = nil;
  Settings: PRayCastSettings = nil): TArray<TRayHit>;
begin
  Result := nil;
  if MaxHits < 1 then
    Exit;
  SetLength(Result, MaxHits);
  SetLength(Result, JPH_PhysicsSystemCastRayAll(Ref, Origin, Direction, Settings, Filter, @Result[0], MaxHits));
end;

function TSpace.CastShape(Shape: TShape; const Scale: TVec3; const Start: TMatrix4x4; const Direction: TVec3;
  out Hit: TShapeCastHit; Filter: PQueryFilter = nil; Settings: PShapeCastSettings = nil): Boolean;
begin
  Result := JPH_PhysicsSystemCastShape(Ref, Shape.Ref, Scale, Start, Direction, Settings, Filter, Hit);
end;

function TSpace.CastShape(Shape: TShape; const Scale: TVec3; const Start: TMatrix4x4; const Direction: TVec3;
  MaxHits: Integer = 256; Filter: PQueryFilter = nil; Settings: PShapeCastSettings = nil): TArray<TShapeCastHit>;
begin
  Result := nil;
  if MaxHits < 1 then
    Exit;
  SetLength(Result, MaxHits);
  SetLength(Result, JPH_PhysicsSystemCastShapeAll(Ref, Shape.Ref, Scale, Start, Direction, Settings, Filter,
    @Result[0], MaxHits));
end;

function TSpace.CollideShape(Shape: TShape; const Scale: TVec3; const Transform: TMatrix4x4;
  RemoveInternalEdges: Boolean = False; MaxHits: Integer = 256; Filter: PQueryFilter = nil;
  Settings: PCollideShapeSettings = nil): TArray<TCollideShapeHit>;
begin
  Result := nil;
  if MaxHits < 1 then
    Exit;
  SetLength(Result, MaxHits);
  SetLength(Result, JPH_PhysicsSystemCollideShape(Ref, Shape.Ref, Scale, Transform, Settings, RemoveInternalEdges,
    Filter, @Result[0], MaxHits));
end;

function TSpace.CollidePoint(const Point: TVec3; MaxHits: Integer = 256; Filter: PQueryFilter = nil): TArray<TPointHit>;
begin
  Result := nil;
  if MaxHits < 1 then
    Exit;
  SetLength(Result, MaxHits);
  SetLength(Result, JPH_PhysicsSystemCollidePoint(Ref, Point, Filter, @Result[0], MaxHits));
end;

{ TBody holds only the handle of a body, so an array of bodies can be filled
  as an array of handles. A broad phase query finds each body at most once,
  so the arrays have room for every body in the system. }

function TSpace.BroadPhaseCollide(const Min, Max: TVec3; Filter: PQueryFilter = nil): TArray<TBody>;
begin
  Result := nil;
  SetLength(Result, BodyCount);
  if Length(Result) > 0 then
    SetLength(Result, JPH_PhysicsSystemBroadPhaseCollideAABox(Ref, Min, Max, Filter, @Result[0], Length(Result)));
end;

function TSpace.BroadPhaseCollide(const Center: TVec3; Radius: Float; Filter: PQueryFilter = nil): TArray<TBody>;
begin
  Result := nil;
  SetLength(Result, BodyCount);
  if Length(Result) > 0 then
    SetLength(Result, JPH_PhysicsSystemBroadPhaseCollideSphere(Ref, Center, Radius, Filter, @Result[0], Length(Result)));
end;

function TSpace.BroadPhaseCollide(const Point: TVec3; Filter: PQueryFilter = nil): TArray<TBody>;
begin
  Result := nil;
  SetLength(Result, BodyCount);
  if Length(Result) > 0 then
    SetLength(Result, JPH_PhysicsSystemBroadPhaseCollidePoint(Ref, Point, Filter, @Result[0], Length(Result)));
end;

function TSpace.BroadPhaseCollide(const Orientation: TMatrix4x4; const HalfExtents: TVec3;
  Filter: PQueryFilter = nil): TArray<TBody>;
begin
  Result := nil;
  SetLength(Result, BodyCount);
  if Length(Result) > 0 then
    SetLength(Result, JPH_PhysicsSystemBroadPhaseCollideOrientedBox(Ref, Orientation, HalfExtents, Filter,
      @Result[0], Length(Result)));
end;

function TSpace.BroadPhaseCast(const Origin, Direction: TVec3; Filter: PQueryFilter = nil): TArray<TBroadPhaseHit>;
begin
  Result := nil;
  SetLength(Result, BodyCount);
  if Length(Result) > 0 then
    SetLength(Result, JPH_PhysicsSystemBroadPhaseCastRay(Ref, Origin, Direction, Filter, @Result[0], Length(Result)));
end;

function TSpace.BroadPhaseCast(const Min, Max, Direction: TVec3; Filter: PQueryFilter = nil): TArray<TBroadPhaseHit>;
begin
  Result := nil;
  SetLength(Result, BodyCount);
  if Length(Result) > 0 then
    SetLength(Result, JPH_PhysicsSystemBroadPhaseCastAABox(Ref, Min, Max, Direction, Filter, @Result[0], Length(Result)));
end;

procedure TSpace.ActivateBodiesInBox(const Min, Max: TVec3; Filter: PQueryFilter = nil);
begin
  JPH_PhysicsSystemActivateBodiesInAABox(Ref, Min, Max, Filter);
end;

procedure TSpace.AddBodies(const Bodies: array of TBody; Activate: Boolean = True);
begin
  if Length(Bodies) > 0 then
    JPH_PhysicsSystemAddBodies(Ref, @Bodies[0], Length(Bodies), Activate);
end;

procedure TSpace.RemoveBodies(const Bodies: array of TBody);
begin
  if Length(Bodies) > 0 then
    JPH_PhysicsSystemRemoveBodies(Ref, @Bodies[0], Length(Bodies));
end;

procedure TSpace.ActivateBodies(const Bodies: array of TBody);
begin
  if Length(Bodies) > 0 then
    JPH_PhysicsSystemActivateBodies(Ref, @Bodies[0], Length(Bodies));
end;

procedure TSpace.DeactivateBodies(const Bodies: array of TBody);
begin
  if Length(Bodies) > 0 then
    JPH_PhysicsSystemDeactivateBodies(Ref, @Bodies[0], Length(Bodies));
end;

procedure TSpace.GetBounds(out Min, Max: TVec3);
begin
  JPH_PhysicsSystemGetBounds(Ref, Min, Max);
end;

function TSpace.WereBodiesInContact(Body1, Body2: TBody): Boolean;
begin
  Result := JPH_PhysicsSystemWereBodiesInContact(Ref, Body1.Ref, Body2.Ref);
end;

procedure TSpace.SetCombineFriction(Func: TCombineFunc);
begin
  JPH_PhysicsSystemSetCombineFriction(Ref, Func);
end;

procedure TSpace.SetCombineRestitution(Func: TCombineFunc);
begin
  JPH_PhysicsSystemSetCombineRestitution(Ref, Func);
end;

function TSpace.AddStepListener(Func: TStepFunc; UserData: Pointer = nil): TStepListener;
begin
  Result := JPH_PhysicsSystemAddStepListener(Ref, Func, UserData);
end;

procedure TSpace.RemoveStepListener(Listener: TStepListener);
begin
  JPH_PhysicsSystemRemoveStepListener(Ref, Listener);
end;

procedure TSpace.SetActivationCallbacks(const Callbacks: TActivationCallbacks);
begin
  JPH_PhysicsSystemSetActivationCallbacks(Ref, @Callbacks);
end;

procedure TSpace.ClearActivationCallbacks;
begin
  JPH_PhysicsSystemSetActivationCallbacks(Ref, nil);
end;

procedure TSpace.SetSimShapeFilter(Func: TSimShapeFilterFunc; UserData: Pointer = nil);
begin
  JPH_PhysicsSystemSetSimShapeFilter(Ref, Func, UserData);
end;

procedure TSpace.ClearSimShapeFilter;
begin
  JPH_PhysicsSystemSetSimShapeFilter(Ref, nil, nil);
end;

procedure TSpace.SaveState(Recorder: TStateRecorder; State: LongWord = stateAll);
begin
  JPH_PhysicsSystemSaveState(Ref, Recorder.Ref, State);
end;

function TSpace.RestoreState(Recorder: TStateRecorder): Boolean;
begin
  Result := JPH_PhysicsSystemRestoreState(Ref, Recorder.Ref);
end;

function TSpace.GetMaxBodies: Integer;
begin
  Result := JPH_PhysicsSystemGetMaxBodies(Ref);
end;

function TSpace.GetActiveBodies: TArray<TBody>;
var
  Count: LongWord;
begin
  Result := nil;
  Count := JPH_PhysicsSystemGetActiveBodyCount(Ref);
  SetLength(Result, Count);
  if Count > 0 then
    SetLength(Result, JPH_PhysicsSystemGetActiveBodies(Ref, @Result[0], Count));
end;

function TSpace.GetJointCount: Integer;
begin
  Result := JPH_PhysicsSystemGetConstraintCount(Ref);
end;

{ The handles of the joints are copied with no references added, so
  each record in the result adds its own }

function TSpace.GetJoints: TArray<TJoint>;
var
  Handles: TArray<JPH_Constraint>;
  Count, I: LongWord;
begin
  Result := nil;
  Count := JPH_PhysicsSystemGetConstraintCount(Ref);
  if Count = 0 then
    Exit;
  SetLength(Handles, Count);
  Count := JPH_PhysicsSystemGetConstraints(Ref, @Handles[0], Count);
  SetLength(Result, Count);
  for I := 0 to Count - 1 do
    Result[I].Share(Handles[I]);
end;

function TSpace.GetGravity: TVec3;
begin
  JPH_PhysicsSystemGetGravity(Ref, Result);
end;

procedure TSpace.SetGravity(const Value: TVec3);
begin
  JPH_PhysicsSystemSetGravity(Ref, Value);
end;

function TSpace.GetBodyCount: Integer;
begin
  Result := JPH_PhysicsSystemGetBodyCount(Ref);
end;

function TSpace.GetActiveBodyCount: Integer;
begin
  Result := JPH_PhysicsSystemGetActiveBodyCount(Ref);
end;

function TSpace.GetBodies: TSpaceBodyEnumerator;
begin
  Result := TSpaceBodyEnumerator.Create(Ref);
end;

function TSpace.GetPhysicsSettings: TPhysicsSettings;
begin
  JPH_PhysicsSystemGetPhysicsSettings(Ref, Result);
end;

procedure TSpace.SetPhysicsSettings(const Value: TPhysicsSettings);
begin
  JPH_PhysicsSystemSetPhysicsSettings(Ref, Value);
end;

{ TPath }

class operator TPath.Implicit(const Value: TPath): JPH_PathConstraintPath;
begin
  Result := Value.Ref;
end;

class operator TPath.Implicit(const Value: JPH_PathConstraintPath): TPath;
begin
  Result.Share(Value);
end;

class operator TPath.Initialize(var Value: TPath);
begin
  Value.Ref := nil;
end;

class operator TPath.Finalize(var Value: TPath);
begin
  if Value.Ref <> nil then
    JPH_PathConstraintPathRelease(Value.Ref);
  Value.Ref := nil;
end;

class operator TPath.AddRef(var Value: TPath);
begin
  if Value.Ref <> nil then
    JPH_PathConstraintPathAddRef(Value.Ref);
end;

{ The source reference is added before the old one is released, so a record
  copied onto itself keeps its path }

class operator TPath.Copy(constref Source: TPath; var Dest: TPath);
begin
  if Source.Ref <> nil then
    JPH_PathConstraintPathAddRef(Source.Ref);
  if Dest.Ref <> nil then
    JPH_PathConstraintPathRelease(Dest.Ref);
  Dest.Ref := Source.Ref;
end;

{ Own takes over a reference made for this record, and Share adds a reference
  of its own. Both release the reference held before, as a function result
  may arrive holding the value of the variable it is assigned to. }

procedure TPath.Own(Value: JPH_PathConstraintPath);
begin
  if Ref <> nil then
    JPH_PathConstraintPathRelease(Ref);
  Ref := Value;
end;

procedure TPath.Share(Value: JPH_PathConstraintPath);
begin
  if Value <> nil then
    JPH_PathConstraintPathAddRef(Value);
  Own(Value);
end;

function NewHermitePath: TPath;
begin
  StartPhysics;
  Result.Own(JPH_PathConstraintPathHermiteCreate);
end;

procedure TPath.Free;
begin
  if Ref <> nil then
    JPH_PathConstraintPathRelease(Ref);
  Ref := nil;
end;

function TPath.IsNil: Boolean;
begin
  Result := Ref = nil;
end;

procedure TPath.AddPoint(const Position, Tangent, Normal: TVec3);
begin
  JPH_PathConstraintPathHermiteAddPoint(Ref, Position, Tangent, Normal);
end;

function TPath.GetLooping: Boolean;
begin
  Result := JPH_PathConstraintPathIsLooping(Ref);
end;

procedure TPath.SetLooping(Value: Boolean);
begin
  JPH_PathConstraintPathSetIsLooping(Ref, Value);
end;

function TPath.GetMaxFraction: Float;
begin
  Result := JPH_PathConstraintPathGetPathMaxFraction(Ref);
end;

{ TFixedJoint }

function TFixedJoint.GetSettings: TFixedJointSettings;
begin
  JPH_FixedConstraintGetSettings(Ref, Result);
end;

{ TPointJoint }

function TPointJoint.GetLocalPoint1: TVec3;
begin
  JPH_PointConstraintGetLocalSpacePoint1(Ref, Result);
end;

function TPointJoint.GetLocalPoint2: TVec3;
begin
  JPH_PointConstraintGetLocalSpacePoint2(Ref, Result);
end;

function TPointJoint.GetSettings: TPointJointSettings;
begin
  JPH_PointConstraintGetSettings(Ref, Result);
end;

procedure TPointJoint.SetPoint1(Space: LongWord; const Point: TVec3);
begin
  JPH_PointConstraintSetPoint1(Ref, Space, Point);
end;

procedure TPointJoint.SetPoint2(Space: LongWord; const Point: TVec3);
begin
  JPH_PointConstraintSetPoint2(Ref, Space, Point);
end;

{ TDistanceJoint }

procedure TDistanceJoint.SetDistance(MinDistance, MaxDistance: Float);
begin
  JPH_DistanceConstraintSetDistance(Ref, MinDistance, MaxDistance);
end;

function TDistanceJoint.GetMinDistance: Float;
begin
  Result := JPH_DistanceConstraintGetMinDistance(Ref);
end;

function TDistanceJoint.GetMaxDistance: Float;
begin
  Result := JPH_DistanceConstraintGetMaxDistance(Ref);
end;

function TDistanceJoint.GetLimitsSpring: TSpringSettings;
begin
  JPH_DistanceConstraintGetLimitsSpringSettings(Ref, Result);
end;

procedure TDistanceJoint.SetLimitsSpring(const Value: TSpringSettings);
begin
  JPH_DistanceConstraintSetLimitsSpringSettings(Ref, Value);
end;

function TDistanceJoint.GetSettings: TDistanceJointSettings;
begin
  JPH_DistanceConstraintGetSettings(Ref, Result);
end;

{ THingeJoint }

procedure THingeJoint.SetLimits(LimitsMin, LimitsMax: Float);
begin
  JPH_HingeConstraintSetLimits(Ref, LimitsMin, LimitsMax);
end;

function THingeJoint.GetCurrentAngle: Float;
begin
  Result := JPH_HingeConstraintGetCurrentAngle(Ref);
end;

function THingeJoint.GetMaxFrictionTorque: Float;
begin
  Result := JPH_HingeConstraintGetMaxFrictionTorque(Ref);
end;

procedure THingeJoint.SetMaxFrictionTorque(Value: Float);
begin
  JPH_HingeConstraintSetMaxFrictionTorque(Ref, Value);
end;

function THingeJoint.GetMotorSettings: TMotorSettings;
begin
  JPH_HingeConstraintGetMotorSettings(Ref, Result);
end;

procedure THingeJoint.SetMotorSettings(const Value: TMotorSettings);
begin
  JPH_HingeConstraintSetMotorSettings(Ref, Value);
end;

function THingeJoint.GetMotorState: LongWord;
begin
  Result := JPH_HingeConstraintGetMotorState(Ref);
end;

procedure THingeJoint.SetMotorState(Value: LongWord);
begin
  JPH_HingeConstraintSetMotorState(Ref, Value);
end;

function THingeJoint.GetTargetAngularVelocity: Float;
begin
  Result := JPH_HingeConstraintGetTargetAngularVelocity(Ref);
end;

procedure THingeJoint.SetTargetAngularVelocity(Value: Float);
begin
  JPH_HingeConstraintSetTargetAngularVelocity(Ref, Value);
end;

function THingeJoint.GetTargetAngle: Float;
begin
  Result := JPH_HingeConstraintGetTargetAngle(Ref);
end;

procedure THingeJoint.SetTargetAngle(Value: Float);
begin
  JPH_HingeConstraintSetTargetAngle(Ref, Value);
end;

function THingeJoint.GetLimitsMin: Float;
begin
  Result := JPH_HingeConstraintGetLimitsMin(Ref);
end;

function THingeJoint.GetLimitsMax: Float;
begin
  Result := JPH_HingeConstraintGetLimitsMax(Ref);
end;

function THingeJoint.GetHasLimits: Boolean;
begin
  Result := JPH_HingeConstraintHasLimits(Ref);
end;

function THingeJoint.GetLimitsSpring: TSpringSettings;
begin
  JPH_HingeConstraintGetLimitsSpringSettings(Ref, Result);
end;

procedure THingeJoint.SetLimitsSpring(const Value: TSpringSettings);
begin
  JPH_HingeConstraintSetLimitsSpringSettings(Ref, Value);
end;

function THingeJoint.GetSettings: THingeJointSettings;
begin
  JPH_HingeConstraintGetSettings(Ref, Result);
end;

function THingeJoint.GetLocalPoint1: TVec3;
begin
  JPH_HingeConstraintGetLocalSpacePoint1(Ref, Result);
end;

function THingeJoint.GetLocalPoint2: TVec3;
begin
  JPH_HingeConstraintGetLocalSpacePoint2(Ref, Result);
end;

function THingeJoint.GetLocalHingeAxis1: TVec3;
begin
  JPH_HingeConstraintGetLocalSpaceHingeAxis1(Ref, Result);
end;

function THingeJoint.GetLocalHingeAxis2: TVec3;
begin
  JPH_HingeConstraintGetLocalSpaceHingeAxis2(Ref, Result);
end;

function THingeJoint.GetLocalNormalAxis1: TVec3;
begin
  JPH_HingeConstraintGetLocalSpaceNormalAxis1(Ref, Result);
end;

function THingeJoint.GetLocalNormalAxis2: TVec3;
begin
  JPH_HingeConstraintGetLocalSpaceNormalAxis2(Ref, Result);
end;

{ TSliderJoint }

procedure TSliderJoint.SetLimits(LimitsMin, LimitsMax: Float);
begin
  JPH_SliderConstraintSetLimits(Ref, LimitsMin, LimitsMax);
end;

function TSliderJoint.GetCurrentPosition: Float;
begin
  Result := JPH_SliderConstraintGetCurrentPosition(Ref);
end;

function TSliderJoint.GetMaxFrictionForce: Float;
begin
  Result := JPH_SliderConstraintGetMaxFrictionForce(Ref);
end;

procedure TSliderJoint.SetMaxFrictionForce(Value: Float);
begin
  JPH_SliderConstraintSetMaxFrictionForce(Ref, Value);
end;

function TSliderJoint.GetMotorSettings: TMotorSettings;
begin
  JPH_SliderConstraintGetMotorSettings(Ref, Result);
end;

procedure TSliderJoint.SetMotorSettings(const Value: TMotorSettings);
begin
  JPH_SliderConstraintSetMotorSettings(Ref, Value);
end;

function TSliderJoint.GetMotorState: LongWord;
begin
  Result := JPH_SliderConstraintGetMotorState(Ref);
end;

procedure TSliderJoint.SetMotorState(Value: LongWord);
begin
  JPH_SliderConstraintSetMotorState(Ref, Value);
end;

function TSliderJoint.GetTargetVelocity: Float;
begin
  Result := JPH_SliderConstraintGetTargetVelocity(Ref);
end;

procedure TSliderJoint.SetTargetVelocity(Value: Float);
begin
  JPH_SliderConstraintSetTargetVelocity(Ref, Value);
end;

function TSliderJoint.GetTargetPosition: Float;
begin
  Result := JPH_SliderConstraintGetTargetPosition(Ref);
end;

procedure TSliderJoint.SetTargetPosition(Value: Float);
begin
  JPH_SliderConstraintSetTargetPosition(Ref, Value);
end;

function TSliderJoint.GetLimitsMin: Float;
begin
  Result := JPH_SliderConstraintGetLimitsMin(Ref);
end;

function TSliderJoint.GetLimitsMax: Float;
begin
  Result := JPH_SliderConstraintGetLimitsMax(Ref);
end;

function TSliderJoint.GetHasLimits: Boolean;
begin
  Result := JPH_SliderConstraintHasLimits(Ref);
end;

function TSliderJoint.GetLimitsSpring: TSpringSettings;
begin
  JPH_SliderConstraintGetLimitsSpringSettings(Ref, Result);
end;

procedure TSliderJoint.SetLimitsSpring(const Value: TSpringSettings);
begin
  JPH_SliderConstraintSetLimitsSpringSettings(Ref, Value);
end;

function TSliderJoint.GetSettings: TSliderJointSettings;
begin
  JPH_SliderConstraintGetSettings(Ref, Result);
end;

{ TConeJoint }

procedure TConeJoint.SetHalfConeAngle(Angle: Float);
begin
  JPH_ConeConstraintSetHalfConeAngle(Ref, Angle);
end;

function TConeJoint.GetCosHalfConeAngle: Float;
begin
  Result := JPH_ConeConstraintGetCosHalfConeAngle(Ref);
end;

function TConeJoint.GetSettings: TConeJointSettings;
begin
  JPH_ConeConstraintGetSettings(Ref, Result);
end;

{ TSwingTwistJoint }

function TSwingTwistJoint.GetNormalHalfConeAngle: Float;
begin
  Result := JPH_SwingTwistConstraintGetNormalHalfConeAngle(Ref);
end;

procedure TSwingTwistJoint.SetNormalHalfConeAngle(Value: Float);
begin
  JPH_SwingTwistConstraintSetNormalHalfConeAngle(Ref, Value);
end;

function TSwingTwistJoint.GetPlaneHalfConeAngle: Float;
begin
  Result := JPH_SwingTwistConstraintGetPlaneHalfConeAngle(Ref);
end;

procedure TSwingTwistJoint.SetPlaneHalfConeAngle(Value: Float);
begin
  JPH_SwingTwistConstraintSetPlaneHalfConeAngle(Ref, Value);
end;

function TSwingTwistJoint.GetTwistMinAngle: Float;
begin
  Result := JPH_SwingTwistConstraintGetTwistMinAngle(Ref);
end;

procedure TSwingTwistJoint.SetTwistMinAngle(Value: Float);
begin
  JPH_SwingTwistConstraintSetTwistMinAngle(Ref, Value);
end;

function TSwingTwistJoint.GetTwistMaxAngle: Float;
begin
  Result := JPH_SwingTwistConstraintGetTwistMaxAngle(Ref);
end;

procedure TSwingTwistJoint.SetTwistMaxAngle(Value: Float);
begin
  JPH_SwingTwistConstraintSetTwistMaxAngle(Ref, Value);
end;

function TSwingTwistJoint.GetMaxFrictionTorque: Float;
begin
  Result := JPH_SwingTwistConstraintGetMaxFrictionTorque(Ref);
end;

procedure TSwingTwistJoint.SetMaxFrictionTorque(Value: Float);
begin
  JPH_SwingTwistConstraintSetMaxFrictionTorque(Ref, Value);
end;

function TSwingTwistJoint.GetSwingMotorState: LongWord;
begin
  Result := JPH_SwingTwistConstraintGetSwingMotorState(Ref);
end;

procedure TSwingTwistJoint.SetSwingMotorState(Value: LongWord);
begin
  JPH_SwingTwistConstraintSetSwingMotorState(Ref, Value);
end;

function TSwingTwistJoint.GetTwistMotorState: LongWord;
begin
  Result := JPH_SwingTwistConstraintGetTwistMotorState(Ref);
end;

procedure TSwingTwistJoint.SetTwistMotorState(Value: LongWord);
begin
  JPH_SwingTwistConstraintSetTwistMotorState(Ref, Value);
end;

function TSwingTwistJoint.GetTargetAngularVelocity: TVec3;
begin
  JPH_SwingTwistConstraintGetTargetAngularVelocityCS(Ref, Result);
end;

procedure TSwingTwistJoint.SetTargetAngularVelocity(const Value: TVec3);
begin
  JPH_SwingTwistConstraintSetTargetAngularVelocityCS(Ref, Value);
end;

function TSwingTwistJoint.GetTargetOrientation: TQuaternion;
begin
  JPH_SwingTwistConstraintGetTargetOrientationCS(Ref, Result);
end;

procedure TSwingTwistJoint.SetTargetOrientation(const Value: TQuaternion);
begin
  JPH_SwingTwistConstraintSetTargetOrientationCS(Ref, Value);
end;

function TSwingTwistJoint.GetRotation: TQuaternion;
begin
  JPH_SwingTwistConstraintGetRotationInConstraintSpace(Ref, Result);
end;

function TSwingTwistJoint.GetSettings: TSwingTwistJointSettings;
begin
  JPH_SwingTwistConstraintGetSettings(Ref, Result);
end;

procedure TSwingTwistJoint.SetTargetAngularVelocityBS(const Value: TVec3);
begin
  JPH_SwingTwistConstraintSetTargetAngularVelocityBS(Ref, Value);
end;

procedure TSwingTwistJoint.SetTargetOrientationBS(const Value: TQuaternion);
begin
  JPH_SwingTwistConstraintSetTargetOrientationBS(Ref, Value);
end;

function TSwingTwistJoint.GetLocalPosition1: TVec3;
begin
  JPH_SwingTwistConstraintGetLocalSpacePosition1(Ref, Result);
end;

function TSwingTwistJoint.GetLocalPosition2: TVec3;
begin
  JPH_SwingTwistConstraintGetLocalSpacePosition2(Ref, Result);
end;

function TSwingTwistJoint.GetSwingMotorSettings: TMotorSettings;
begin
  JPH_SwingTwistConstraintGetSwingMotorSettings(Ref, Result);
end;

procedure TSwingTwistJoint.SetSwingMotorSettings(const Value: TMotorSettings);
begin
  JPH_SwingTwistConstraintSetSwingMotorSettings(Ref, Value);
end;

function TSwingTwistJoint.GetTwistMotorSettings: TMotorSettings;
begin
  JPH_SwingTwistConstraintGetTwistMotorSettings(Ref, Result);
end;

procedure TSwingTwistJoint.SetTwistMotorSettings(const Value: TMotorSettings);
begin
  JPH_SwingTwistConstraintSetTwistMotorSettings(Ref, Value);
end;

{ TSixDOFJoint }

procedure TSixDOFJoint.SetTranslationLimits(const LimitMin, LimitMax: TVec3);
begin
  JPH_SixDOFConstraintSetTranslationLimits(Ref, LimitMin, LimitMax);
end;

procedure TSixDOFJoint.SetRotationLimits(const LimitMin, LimitMax: TVec3);
begin
  JPH_SixDOFConstraintSetRotationLimits(Ref, LimitMin, LimitMax);
end;

function TSixDOFJoint.GetLimitsMin(Axis: LongWord): Float;
begin
  Result := JPH_SixDOFConstraintGetLimitsMin(Ref, Axis);
end;

function TSixDOFJoint.GetLimitsMax(Axis: LongWord): Float;
begin
  Result := JPH_SixDOFConstraintGetLimitsMax(Ref, Axis);
end;

function TSixDOFJoint.GetFixedAxis(Axis: LongWord): Boolean;
begin
  Result := JPH_SixDOFConstraintIsFixedAxis(Ref, Axis);
end;

function TSixDOFJoint.GetFreeAxis(Axis: LongWord): Boolean;
begin
  Result := JPH_SixDOFConstraintIsFreeAxis(Ref, Axis);
end;

function TSixDOFJoint.GetMaxFriction(Axis: LongWord): Float;
begin
  Result := JPH_SixDOFConstraintGetMaxFriction(Ref, Axis);
end;

procedure TSixDOFJoint.SetMaxFriction(Axis: LongWord; Value: Float);
begin
  JPH_SixDOFConstraintSetMaxFriction(Ref, Axis, Value);
end;

function TSixDOFJoint.GetMotorSettings(Axis: LongWord): TMotorSettings;
begin
  JPH_SixDOFConstraintGetMotorSettings(Ref, Axis, Result);
end;

procedure TSixDOFJoint.SetMotorSettings(Axis: LongWord; const Value: TMotorSettings);
begin
  JPH_SixDOFConstraintSetMotorSettings(Ref, Axis, Value);
end;

function TSixDOFJoint.GetMotorState(Axis: LongWord): LongWord;
begin
  Result := JPH_SixDOFConstraintGetMotorState(Ref, Axis);
end;

procedure TSixDOFJoint.SetMotorState(Axis: LongWord; Value: LongWord);
begin
  JPH_SixDOFConstraintSetMotorState(Ref, Axis, Value);
end;

function TSixDOFJoint.GetTargetVelocity: TVec3;
begin
  JPH_SixDOFConstraintGetTargetVelocityCS(Ref, Result);
end;

procedure TSixDOFJoint.SetTargetVelocity(const Value: TVec3);
begin
  JPH_SixDOFConstraintSetTargetVelocityCS(Ref, Value);
end;

function TSixDOFJoint.GetTargetAngularVelocity: TVec3;
begin
  JPH_SixDOFConstraintGetTargetAngularVelocityCS(Ref, Result);
end;

procedure TSixDOFJoint.SetTargetAngularVelocity(const Value: TVec3);
begin
  JPH_SixDOFConstraintSetTargetAngularVelocityCS(Ref, Value);
end;

function TSixDOFJoint.GetTargetPosition: TVec3;
begin
  JPH_SixDOFConstraintGetTargetPositionCS(Ref, Result);
end;

procedure TSixDOFJoint.SetTargetPosition(const Value: TVec3);
begin
  JPH_SixDOFConstraintSetTargetPositionCS(Ref, Value);
end;

function TSixDOFJoint.GetTargetOrientation: TQuaternion;
begin
  JPH_SixDOFConstraintGetTargetOrientationCS(Ref, Result);
end;

procedure TSixDOFJoint.SetTargetOrientation(const Value: TQuaternion);
begin
  JPH_SixDOFConstraintSetTargetOrientationCS(Ref, Value);
end;

function TSixDOFJoint.GetRotation: TQuaternion;
begin
  JPH_SixDOFConstraintGetRotationInConstraintSpace(Ref, Result);
end;

function TSixDOFJoint.GetSettings: TSixDOFJointSettings;
begin
  JPH_SixDOFConstraintGetSettings(Ref, Result);
end;

procedure TSixDOFJoint.SetTargetOrientationBS(const Value: TQuaternion);
begin
  JPH_SixDOFConstraintSetTargetOrientationBS(Ref, Value);
end;

function TSixDOFJoint.GetLimitsSpring(Axis: LongWord): TSpringSettings;
begin
  JPH_SixDOFConstraintGetLimitsSpringSettings(Ref, Axis, Result);
end;

procedure TSixDOFJoint.SetLimitsSpring(Axis: LongWord; const Value: TSpringSettings);
begin
  JPH_SixDOFConstraintSetLimitsSpringSettings(Ref, Axis, Value);
end;

function TSixDOFJoint.GetTranslationLimitsMin: TVec3;
begin
  JPH_SixDOFConstraintGetTranslationLimitsMin(Ref, Result);
end;

function TSixDOFJoint.GetTranslationLimitsMax: TVec3;
begin
  JPH_SixDOFConstraintGetTranslationLimitsMax(Ref, Result);
end;

function TSixDOFJoint.GetRotationLimitsMin: TVec3;
begin
  JPH_SixDOFConstraintGetRotationLimitsMin(Ref, Result);
end;

function TSixDOFJoint.GetRotationLimitsMax: TVec3;
begin
  JPH_SixDOFConstraintGetRotationLimitsMax(Ref, Result);
end;

{ TPathJoint }

procedure TPathJoint.SetPath(Path: TPath; PathFraction: Float);
begin
  JPH_PathConstraintSetPath(Ref, Path.Ref, PathFraction);
end;

function TPathJoint.GetPath: TPath;
begin
  Result.Share(JPH_PathConstraintGetPath(Ref));
end;

function TPathJoint.GetPathFraction: Float;
begin
  Result := JPH_PathConstraintGetPathFraction(Ref);
end;

function TPathJoint.GetMaxFrictionForce: Float;
begin
  Result := JPH_PathConstraintGetMaxFrictionForce(Ref);
end;

procedure TPathJoint.SetMaxFrictionForce(Value: Float);
begin
  JPH_PathConstraintSetMaxFrictionForce(Ref, Value);
end;

function TPathJoint.GetMotorSettings: TMotorSettings;
begin
  JPH_PathConstraintGetPositionMotorSettings(Ref, Result);
end;

procedure TPathJoint.SetMotorSettings(const Value: TMotorSettings);
begin
  JPH_PathConstraintSetPositionMotorSettings(Ref, Value);
end;

function TPathJoint.GetMotorState: LongWord;
begin
  Result := JPH_PathConstraintGetPositionMotorState(Ref);
end;

procedure TPathJoint.SetMotorState(Value: LongWord);
begin
  JPH_PathConstraintSetPositionMotorState(Ref, Value);
end;

function TPathJoint.GetTargetVelocity: Float;
begin
  Result := JPH_PathConstraintGetTargetVelocity(Ref);
end;

procedure TPathJoint.SetTargetVelocity(Value: Float);
begin
  JPH_PathConstraintSetTargetVelocity(Ref, Value);
end;

function TPathJoint.GetTargetPathFraction: Float;
begin
  Result := JPH_PathConstraintGetTargetPathFraction(Ref);
end;

procedure TPathJoint.SetTargetPathFraction(Value: Float);
begin
  JPH_PathConstraintSetTargetPathFraction(Ref, Value);
end;

function TPathJoint.GetSettings: TPathJointSettings;
begin
  JPH_PathConstraintGetSettings(Ref, Result);
end;

{ TGearJoint }

procedure TGearJoint.SetJoints(Gear1, Gear2: JPH_Constraint);
begin
  JPH_GearConstraintSetConstraints(Ref, Gear1, Gear2);
end;

function TGearJoint.GetSettings: TGearJointSettings;
begin
  JPH_GearConstraintGetSettings(Ref, Result);
end;

{ TRackAndPinionJoint }

procedure TRackAndPinionJoint.SetJoints(Pinion, Rack: JPH_Constraint);
begin
  JPH_RackAndPinionConstraintSetConstraints(Ref, Pinion, Rack);
end;

function TRackAndPinionJoint.GetSettings: TRackAndPinionJointSettings;
begin
  JPH_RackAndPinionConstraintGetSettings(Ref, Result);
end;

{ TPulleyJoint }

procedure TPulleyJoint.SetLength(MinLength, MaxLength: Float);
begin
  JPH_PulleyConstraintSetLength(Ref, MinLength, MaxLength);
end;

function TPulleyJoint.GetMinLength: Float;
begin
  Result := JPH_PulleyConstraintGetMinLength(Ref);
end;

function TPulleyJoint.GetMaxLength: Float;
begin
  Result := JPH_PulleyConstraintGetMaxLength(Ref);
end;

function TPulleyJoint.GetCurrentLength: Float;
begin
  Result := JPH_PulleyConstraintGetCurrentLength(Ref);
end;

function TPulleyJoint.GetSettings: TPulleyJointSettings;
begin
  JPH_PulleyConstraintGetSettings(Ref, Result);
end;

{ The impulses of the joints }

function TFixedJoint.GetTotalLambdaPosition: TVec3;
begin
  JPH_FixedConstraintGetTotalLambdaPosition(Ref, Result);
end;

function TFixedJoint.GetTotalLambdaRotation: TVec3;
begin
  JPH_FixedConstraintGetTotalLambdaRotation(Ref, Result);
end;

function TPointJoint.GetTotalLambdaPosition: TVec3;
begin
  JPH_PointConstraintGetTotalLambdaPosition(Ref, Result);
end;

function TDistanceJoint.GetTotalLambdaPosition: Float;
begin
  Result := JPH_DistanceConstraintGetTotalLambdaPosition(Ref);
end;

function THingeJoint.GetTotalLambdaPosition: TVec3;
begin
  JPH_HingeConstraintGetTotalLambdaPosition(Ref, Result);
end;

function THingeJoint.GetTotalLambdaRotation: TVec2;
begin
  JPH_HingeConstraintGetTotalLambdaRotation(Ref, Result);
end;

function THingeJoint.GetTotalLambdaRotationLimits: Float;
begin
  Result := JPH_HingeConstraintGetTotalLambdaRotationLimits(Ref);
end;

function THingeJoint.GetTotalLambdaMotor: Float;
begin
  Result := JPH_HingeConstraintGetTotalLambdaMotor(Ref);
end;

function TSliderJoint.GetTotalLambdaPosition: TVec2;
begin
  JPH_SliderConstraintGetTotalLambdaPosition(Ref, Result);
end;

function TSliderJoint.GetTotalLambdaPositionLimits: Float;
begin
  Result := JPH_SliderConstraintGetTotalLambdaPositionLimits(Ref);
end;

function TSliderJoint.GetTotalLambdaRotation: TVec3;
begin
  JPH_SliderConstraintGetTotalLambdaRotation(Ref, Result);
end;

function TSliderJoint.GetTotalLambdaMotor: Float;
begin
  Result := JPH_SliderConstraintGetTotalLambdaMotor(Ref);
end;

function TConeJoint.GetTotalLambdaPosition: TVec3;
begin
  JPH_ConeConstraintGetTotalLambdaPosition(Ref, Result);
end;

function TConeJoint.GetTotalLambdaRotation: Float;
begin
  Result := JPH_ConeConstraintGetTotalLambdaRotation(Ref);
end;

function TSwingTwistJoint.GetTotalLambdaPosition: TVec3;
begin
  JPH_SwingTwistConstraintGetTotalLambdaPosition(Ref, Result);
end;

function TSwingTwistJoint.GetTotalLambdaTwist: Float;
begin
  Result := JPH_SwingTwistConstraintGetTotalLambdaTwist(Ref);
end;

function TSwingTwistJoint.GetTotalLambdaSwingY: Float;
begin
  Result := JPH_SwingTwistConstraintGetTotalLambdaSwingY(Ref);
end;

function TSwingTwistJoint.GetTotalLambdaSwingZ: Float;
begin
  Result := JPH_SwingTwistConstraintGetTotalLambdaSwingZ(Ref);
end;

function TSwingTwistJoint.GetTotalLambdaMotor: TVec3;
begin
  JPH_SwingTwistConstraintGetTotalLambdaMotor(Ref, Result);
end;

function TSixDOFJoint.GetTotalLambdaPosition: TVec3;
begin
  JPH_SixDOFConstraintGetTotalLambdaPosition(Ref, Result);
end;

function TSixDOFJoint.GetTotalLambdaRotation: TVec3;
begin
  JPH_SixDOFConstraintGetTotalLambdaRotation(Ref, Result);
end;

function TSixDOFJoint.GetTotalLambdaMotorTranslation: TVec3;
begin
  JPH_SixDOFConstraintGetTotalLambdaMotorTranslation(Ref, Result);
end;

function TSixDOFJoint.GetTotalLambdaMotorRotation: TVec3;
begin
  JPH_SixDOFConstraintGetTotalLambdaMotorRotation(Ref, Result);
end;

function TPathJoint.GetTotalLambdaPosition: TVec2;
begin
  JPH_PathConstraintGetTotalLambdaPosition(Ref, Result);
end;

function TPathJoint.GetTotalLambdaPositionLimits: Float;
begin
  Result := JPH_PathConstraintGetTotalLambdaPositionLimits(Ref);
end;

function TPathJoint.GetTotalLambdaMotor: Float;
begin
  Result := JPH_PathConstraintGetTotalLambdaMotor(Ref);
end;

function TPathJoint.GetTotalLambdaRotationHinge: TVec2;
begin
  JPH_PathConstraintGetTotalLambdaRotationHinge(Ref, Result);
end;

function TPathJoint.GetTotalLambdaRotation: TVec3;
begin
  JPH_PathConstraintGetTotalLambdaRotation(Ref, Result);
end;

function TGearJoint.GetTotalLambda: Float;
begin
  Result := JPH_GearConstraintGetTotalLambda(Ref);
end;

function TRackAndPinionJoint.GetTotalLambda: Float;
begin
  Result := JPH_RackAndPinionConstraintGetTotalLambda(Ref);
end;

function TPulleyJoint.GetTotalLambdaPosition: Float;
begin
  Result := JPH_PulleyConstraintGetTotalLambdaPosition(Ref);
end;

{ TJoint }

class operator TJoint.Implicit(const Value: TJoint): JPH_Constraint;
begin
  Result := Value.Ref;
end;

class operator TJoint.Implicit(const Value: JPH_Constraint): TJoint;
begin
  Result.Share(Value);
end;

class operator TJoint.Initialize(var Value: TJoint);
begin
  Value.Ref := nil;
end;

class operator TJoint.Finalize(var Value: TJoint);
begin
  if Value.Ref <> nil then
    JPH_ConstraintRelease(Value.Ref);
  Value.Ref := nil;
end;

class operator TJoint.AddRef(var Value: TJoint);
begin
  if Value.Ref <> nil then
    JPH_ConstraintAddRef(Value.Ref);
end;

{ The source reference is added before the old one is released, so a record
  copied onto itself keeps its joint }

class operator TJoint.Copy(constref Source: TJoint; var Dest: TJoint);
begin
  if Source.Ref <> nil then
    JPH_ConstraintAddRef(Source.Ref);
  if Dest.Ref <> nil then
    JPH_ConstraintRelease(Dest.Ref);
  Dest.Ref := Source.Ref;
end;

{ Own takes over a reference made for this record, and Share adds a reference
  of its own. Both release the reference held before, as a function result
  may arrive holding the value of the variable it is assigned to. }

procedure TJoint.Own(Value: JPH_Constraint);
begin
  if Ref <> nil then
    JPH_ConstraintRelease(Ref);
  Ref := Value;
end;

procedure TJoint.Share(Value: JPH_Constraint);
begin
  if Value <> nil then
    JPH_ConstraintAddRef(Value);
  Own(Value);
end;

class operator TJoint.Equal(const A, B: TJoint): Boolean;
begin
  Result := A.Ref = B.Ref;
end;

class operator TJoint.NotEqual(const A, B: TJoint): Boolean;
begin
  Result := A.Ref <> B.Ref;
end;

{ A joint is removed from the system of its second body, as the first
  may be the body fixed to the world, which belongs to no system }

{ The space of the joint is looked up rather than found through a body, as a
  body may be the body fixed to the world, which has no space, or may have
  been freed }

procedure TJoint.Free;
var
  Owner: JPH_PhysicsSystem;
begin
  if Ref = nil then
    Exit;
  Owner := JPH_ConstraintGetSystem(Ref);
  if Owner <> nil then
    JPH_PhysicsSystemRemoveConstraint(Owner, Ref);
  JPH_ConstraintRelease(Ref);
  Ref := nil;
end;

function TJoint.IsNil: Boolean;
begin
  Result := Ref = nil;
end;

procedure TJoint.NotifyShapeChanged(Body: TBody; const DeltaCenterOfMass: TVec3);
begin
  JPH_ConstraintNotifyShapeChanged(Ref, Body.Ref, DeltaCenterOfMass);
end;

procedure TJoint.ResetWarmStart;
begin
  JPH_ConstraintResetWarmStart(Ref);
end;

function TJoint.AsFixed: TFixedJoint;
begin
  Result.Ref := Ref;
end;

function TJoint.GetActive: Boolean;
begin
  Result := JPH_ConstraintIsActive(Ref);
end;

function TJoint.GetNumVelocityStepsOverride: LongWord;
begin
  Result := JPH_ConstraintGetNumVelocityStepsOverride(Ref);
end;

procedure TJoint.SetNumVelocityStepsOverride(Value: LongWord);
begin
  JPH_ConstraintSetNumVelocityStepsOverride(Ref, Value);
end;

function TJoint.GetNumPositionStepsOverride: LongWord;
begin
  Result := JPH_ConstraintGetNumPositionStepsOverride(Ref);
end;

procedure TJoint.SetNumPositionStepsOverride(Value: LongWord);
begin
  JPH_ConstraintSetNumPositionStepsOverride(Ref, Value);
end;

function TJoint.AsPoint: TPointJoint;
begin
  Result.Ref := Ref;
end;

function TJoint.AsDistance: TDistanceJoint;
begin
  Result.Ref := Ref;
end;

function TJoint.AsHinge: THingeJoint;
begin
  Result.Ref := Ref;
end;

function TJoint.AsSlider: TSliderJoint;
begin
  Result.Ref := Ref;
end;

function TJoint.AsCone: TConeJoint;
begin
  Result.Ref := Ref;
end;

function TJoint.AsSwingTwist: TSwingTwistJoint;
begin
  Result.Ref := Ref;
end;

function TJoint.AsSixDOF: TSixDOFJoint;
begin
  Result.Ref := Ref;
end;

function TJoint.AsPath: TPathJoint;
begin
  Result.Ref := Ref;
end;

function TJoint.AsGear: TGearJoint;
begin
  Result.Ref := Ref;
end;

function TJoint.AsRackAndPinion: TRackAndPinionJoint;
begin
  Result.Ref := Ref;
end;

function TJoint.AsPulley: TPulleyJoint;
begin
  Result.Ref := Ref;
end;

function TJoint.GetKind: TJointKind;
begin
  Result := JPH_ConstraintGetSubType(Ref);
end;

function TJoint.GetEnabled: Boolean;
begin
  Result := JPH_ConstraintGetEnabled(Ref);
end;

procedure TJoint.SetEnabled(Value: Boolean);
begin
  JPH_ConstraintSetEnabled(Ref, Value);
end;

function TJoint.GetPriority: LongWord;
begin
  Result := JPH_ConstraintGetConstraintPriority(Ref);
end;

procedure TJoint.SetPriority(Value: LongWord);
begin
  JPH_ConstraintSetConstraintPriority(Ref, Value);
end;

function TJoint.GetUserData: UInt64;
begin
  Result := JPH_ConstraintGetUserData(Ref);
end;

procedure TJoint.SetUserData(Value: UInt64);
begin
  JPH_ConstraintSetUserData(Ref, Value);
end;

function TJoint.GetBody1: JPH_Body;
begin
  Result := JPH_ConstraintGetBody1(Ref);
end;

function TJoint.GetBody2: JPH_Body;
begin
  Result := JPH_ConstraintGetBody2(Ref);
end;

function TJoint.GetSpace: JPH_PhysicsSystem;
begin
  Result := JPH_ConstraintGetSystem(Ref);
end;

{ TSpace joints }

class function TSpace.FixedToWorld: TBody;
begin
  StartPhysics;
  Result.Ref := JPH_BodyGetFixedToWorld;
end;

{ Add a joint which was just created to the system, keeping the
  reference it was created with in the result }

function TSpace.AddJoint(Joint: JPH_Constraint): TJoint;
begin
  if Joint <> nil then
    JPH_PhysicsSystemAddConstraint(Ref, Joint);
  Result.Own(Joint);
end;

function TSpace.NewJoint(const Settings: TFixedJointSettings; Body1, Body2: TBody): TJoint;
begin
  Result := AddJoint(JPH_FixedConstraintCreate(Settings, Body1.Ref, Body2.Ref));
end;

function TSpace.NewJoint(const Settings: TPointJointSettings; Body1, Body2: TBody): TJoint;
begin
  Result := AddJoint(JPH_PointConstraintCreate(Settings, Body1.Ref, Body2.Ref));
end;

function TSpace.NewJoint(const Settings: TDistanceJointSettings; Body1, Body2: TBody): TJoint;
begin
  Result := AddJoint(JPH_DistanceConstraintCreate(Settings, Body1.Ref, Body2.Ref));
end;

function TSpace.NewJoint(const Settings: THingeJointSettings; Body1, Body2: TBody): TJoint;
begin
  Result := AddJoint(JPH_HingeConstraintCreate(Settings, Body1.Ref, Body2.Ref));
end;

function TSpace.NewJoint(const Settings: TSliderJointSettings; Body1, Body2: TBody): TJoint;
begin
  Result := AddJoint(JPH_SliderConstraintCreate(Settings, Body1.Ref, Body2.Ref));
end;

function TSpace.NewJoint(const Settings: TConeJointSettings; Body1, Body2: TBody): TJoint;
begin
  Result := AddJoint(JPH_ConeConstraintCreate(Settings, Body1.Ref, Body2.Ref));
end;

function TSpace.NewJoint(const Settings: TSwingTwistJointSettings; Body1, Body2: TBody): TJoint;
begin
  Result := AddJoint(JPH_SwingTwistConstraintCreate(Settings, Body1.Ref, Body2.Ref));
end;

function TSpace.NewJoint(const Settings: TSixDOFJointSettings; Body1, Body2: TBody): TJoint;
begin
  Result := AddJoint(JPH_SixDOFConstraintCreate(Settings, Body1.Ref, Body2.Ref));
end;

function TSpace.NewJoint(const Settings: TPathJointSettings; Body1, Body2: TBody): TJoint;
begin
  Result := AddJoint(JPH_PathConstraintCreate(Settings, Body1.Ref, Body2.Ref));
end;

function TSpace.NewJoint(const Settings: TGearJointSettings; Body1, Body2: TBody): TJoint;
begin
  Result := AddJoint(JPH_GearConstraintCreate(Settings, Body1.Ref, Body2.Ref));
end;

function TSpace.NewJoint(const Settings: TRackAndPinionJointSettings; Body1, Body2: TBody): TJoint;
begin
  Result := AddJoint(JPH_RackAndPinionConstraintCreate(Settings, Body1.Ref, Body2.Ref));
end;

function TSpace.NewJoint(const Settings: TPulleyJointSettings; Body1, Body2: TBody): TJoint;
begin
  Result := AddJoint(JPH_PulleyConstraintCreate(Settings, Body1.Ref, Body2.Ref));
end;

procedure TSpace.AddJoint(Joint: TJoint);
begin
  JPH_PhysicsSystemAddConstraint(Ref, Joint.Ref);
end;

procedure TSpace.RemoveJoint(Joint: TJoint);
begin
  JPH_PhysicsSystemRemoveConstraint(Ref, Joint.Ref);
end;

procedure TSpace.AddJoints(const Joints: array of TJoint);
begin
  if Length(Joints) > 0 then
    JPH_PhysicsSystemAddConstraints(Ref, @Joints[0], Length(Joints));
end;

procedure TSpace.RemoveJoints(const Joints: array of TJoint);
begin
  if Length(Joints) > 0 then
    JPH_PhysicsSystemRemoveConstraints(Ref, @Joints[0], Length(Joints));
end;

function NewSpace: TSpace;
begin
  Result := NewSpace(NewSpaceSettings);
end;

function NewSpace(const Settings: TSpaceSettings): TSpace;
begin
  StartPhysics;
  Result.Ref := JPH_PhysicsSystemCreate(Settings);
end;

finalization
  if PhysicsStarted then
    JPH_Shutdown;
end.
