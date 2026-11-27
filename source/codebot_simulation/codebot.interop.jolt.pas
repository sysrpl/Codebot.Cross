(********************************************************)
(*                                                      *)
(*  Codebot Pascal Library                              *)
(*  http://cross.codebot.org                            *)
(*  Modified October 2026                               *)
(*                                                      *)
(********************************************************)

{ Codebot.Interop.Jolt declares jolted.h, the flat C API of the Jolt Physics
  library version 5.6.0 by Jorrit Rouwe.

  About this unit

  This unit links libjolted.a statically, which holds Jolt and its C API in
  one library built at single precision. Run build.sh in
  Libraries/Codebot/C/jolt to build it into the libs/<cpu>-<os> folder of the
  codebot_simulation package, which the package adds to the library path.

  The functions, types, and constants keep their names from jolted.h. The
  differences are:

    JPH_Vec3, JPH_Vec4, JPH_Quat, and JPH_Matrix4x4 are TVec3, TVec4,
      TQuaternion, and TMatrix4x4 from Codebot.Geometry, which have the same
      memory layout as the C types
    A handle such as JPH_Body is a pointer to JPH_BodyStruct, a record with
      no fields, so it can only be passed back to the functions of this unit
    The fields of records are in PascalCase, such as MotionType for
      motionType, while parameters keep their names from jolted.h
    A C parameter that is a pointer to one value is constref when it is read
      and out when it is written, while a pointer to many values or one that
      may be nil is a pointer type
    bool is Boolean
    Callbacks are passed to C and must be declared cdecl

  Floating point exceptions are masked by the C library while Jolt code runs,
  so unlike Codebot.Interop.Chipmunk2D this unit does not mask them. Jolt is
  C++, so programs using this unit also link the C++ runtime. }
{ <include docs/codebot.interop.jolt.txt> }
unit Codebot.Interop.Jolt;

{$i simulation.inc}
{$packrecords c}

interface

uses
  Codebot.Geometry;

{ Math types }

type
  { JPH_Vec3 is a three component vector }
  JPH_Vec3 = TVec3;
  { Pointer to a JPH_Vec3, used for arrays of points }
  PJPH_Vec3 = PVec3;
  { JPH_Vec4 is a four component vector }
  JPH_Vec4 = TVec4;
  { JPH_Vec2 is a two component vector }
  JPH_Vec2 = TVec2;
  { JPH_Quat is a rotation stored in X, Y, Z, W order }
  JPH_Quat = TQuaternion;
  { JPH_Matrix4x4 is 16 floats in column major order, with the translation in
    floats 12 to 14 }
  JPH_Matrix4x4 = TMatrix4x4;

{ Opaque handles }

type
  { JPH_PhysicsSystemStruct is never defined, only pointed to }
  JPH_PhysicsSystemStruct = record end;
  { JPH_PhysicsSystem is a simulated world with its bodies, layers, and threads }
  JPH_PhysicsSystem = ^JPH_PhysicsSystemStruct;
  { JPH_ShapeStruct is never defined, only pointed to }
  JPH_ShapeStruct = record end;
  { JPH_Shape is the reference counted collision shape of one or more bodies }
  JPH_Shape = ^JPH_ShapeStruct;
  { JPH_BodyStruct is never defined, only pointed to }
  JPH_BodyStruct = record end;
  { JPH_Body is a rigid body in a physics system }
  JPH_Body = ^JPH_BodyStruct;
  { Pointer to a JPH_Body, used for arrays of bodies }
  PJPH_Body = ^JPH_Body;
  { JPH_ConstraintStruct is never defined, only pointed to }
  JPH_ConstraintStruct = record end;
  { JPH_Constraint is a reference counted constraint, a joint, between two
    bodies }
  JPH_Constraint = ^JPH_ConstraintStruct;
  { Pointer to a JPH_Constraint, used for arrays of constraints }
  PJPH_Constraint = ^JPH_Constraint;
  { JPH_PathConstraintPathStruct is never defined, only pointed to }
  JPH_PathConstraintPathStruct = record end;
  { JPH_PathConstraintPath is a reference counted path for a path
    constraint }
  JPH_PathConstraintPath = ^JPH_PathConstraintPathStruct;
  { JPH_GroupFilterStruct is never defined, only pointed to }
  JPH_GroupFilterStruct = record end;
  { JPH_GroupFilter is a reference counted filter which decides whether two
    bodies of the same collision group collide }
  JPH_GroupFilter = ^JPH_GroupFilterStruct;
  { JPH_StepListenerStruct is never defined, only pointed to }
  JPH_StepListenerStruct = record end;
  { JPH_StepListener is called each step of a physics system }
  JPH_StepListener = ^JPH_StepListenerStruct;
  { JPH_StateRecorderStruct is never defined, only pointed to }
  JPH_StateRecorderStruct = record end;
  { JPH_StateRecorder holds the saved state of a physics system or a body }
  JPH_StateRecorder = ^JPH_StateRecorderStruct;
  { JPH_PhysicsMaterialStruct is never defined, only pointed to }
  JPH_PhysicsMaterialStruct = record end;
  { JPH_PhysicsMaterial is the reference counted material of a shape or of
    the triangles of a mesh or height field }
  JPH_PhysicsMaterial = ^JPH_PhysicsMaterialStruct;
  { Pointer to a JPH_PhysicsMaterial, used for arrays of materials }
  PJPH_PhysicsMaterial = ^JPH_PhysicsMaterial;
{ Library }

type
  { Callback which receives the messages Jolt writes }
  JPH_TraceFunc = procedure(message: PAnsiChar); cdecl;

{ Start Jolt before any other function is called, returning false if it could
  not be started. Calls may be nested, each matched by JPH_Shutdown. }
function JPH_Init: Boolean; cdecl; external;
{ Stop Jolt after every physics system and shape has been freed }
procedure JPH_Shutdown; cdecl; external;
{ The Jolt version as major shl 16 or minor shl 8 or patch }
function JPH_GetVersion: LongWord; cdecl; external;
{ Receive the messages Jolt writes, or pass nil to ignore them }
procedure JPH_SetTraceFunc(func: JPH_TraceFunc); cdecl; external;

{ Physics system }

const
  { The object layers used when a physics system is created with no layers of
    its own, where non moving bodies collide only with moving bodies }
  JPH_LAYER_NON_MOVING = 0;
  JPH_LAYER_MOVING = 1;

  { Bits returned by JPH_PhysicsSystemStep when a buffer was too small and
    some contacts were ignored }
  JPH_STEP_MANIFOLD_CACHE_FULL = 1;
  JPH_STEP_BODY_PAIR_CACHE_FULL = 2;
  JPH_STEP_CONTACT_CONSTRAINTS_FULL = 4;

type
  { JPH_PhysicsSystemSettings describes a physics system to create. Fill it
    with JPH_PhysicsSystemSettingsInit before changing any fields. }
  JPH_PhysicsSystemSettings = record
    { The most bodies the system can hold }
    MaxBodies: LongWord;
    { The number of mutexes protecting bodies, where 0 picks a default }
    NumBodyMutexes: LongWord;
    { The most pairs of bodies whose bounding boxes may overlap at once }
    MaxBodyPairs: LongWord;
    { The most contact constraints that may exist at once }
    MaxContactConstraints: LongWord;
    { The number of worker threads, where a negative number uses one less
      than the number of processors }
    ThreadCount: LongInt;
    { The size in bytes of the memory used for temporary data in a step }
    TempAllocatorSize: LongWord;
    { The number of object layers, where 0 uses the two default layers,
      JPH_LAYER_NON_MOVING and JPH_LAYER_MOVING }
    ObjectLayerCount: LongWord;
    { The number of broad phase layers, which group object layers into trees.
      It is ignored when ObjectLayerCount is 0. }
    BroadPhaseLayerCount: LongWord;
    { ObjectLayerCount bytes giving the broad phase layer of each object
      layer, or nil to put every object layer in broad phase layer 0 }
    BroadPhaseLayers: PByte;
    { ObjectLayerCount by ObjectLayerCount bytes, row by row, where a nonzero
      byte lets two object layers collide, or nil to let every layer collide
      with every other }
    CollisionTable: PByte;
  end;

{ Fill settings with the defaults }
procedure JPH_PhysicsSystemSettingsInit(out settings: JPH_PhysicsSystemSettings); cdecl; external;
{ Create a physics system, returning nil if it could not be created }
function JPH_PhysicsSystemCreate(constref settings: JPH_PhysicsSystemSettings): JPH_PhysicsSystem; cdecl; external;
{ Destroy a physics system with all of its bodies }
procedure JPH_PhysicsSystemDestroy(system: JPH_PhysicsSystem); cdecl; external;
{ Advance the simulation by deltaTime seconds in a number of collision steps,
  returning 0 or the JPH_STEP bits of any buffers that were too small }
function JPH_PhysicsSystemStep(system: JPH_PhysicsSystem; deltaTime: Single; collisionSteps: LongInt): LongWord; cdecl; external;
{ Rebuild the broad phase trees, which is worth doing after many bodies are
  added at once and before the first step }
procedure JPH_PhysicsSystemOptimizeBroadPhase(system: JPH_PhysicsSystem); cdecl; external;
{ The gravity applied to all bodies }
procedure JPH_PhysicsSystemGetGravity(system: JPH_PhysicsSystem; out result: JPH_Vec3); cdecl; external;
procedure JPH_PhysicsSystemSetGravity(system: JPH_PhysicsSystem; constref gravity: JPH_Vec3); cdecl; external;
{ The number of bodies in the system }
function JPH_PhysicsSystemGetBodyCount(system: JPH_PhysicsSystem): LongWord; cdecl; external;
{ The number of bodies which are awake }
function JPH_PhysicsSystemGetActiveBodyCount(system: JPH_PhysicsSystem): LongWord; cdecl; external;
{ Copy up to maxCount bodies of the system into bodies, returning the number
  copied }
function JPH_PhysicsSystemGetBodies(system: JPH_PhysicsSystem; bodies: PJPH_Body; maxCount: LongWord): LongWord; cdecl; external;
{ Add or remove a number of bodies of the system at once, which is faster
  than one at a time }
procedure JPH_PhysicsSystemAddBodies(system: JPH_PhysicsSystem; bodies: PJPH_Body; count: LongWord; activate: Boolean); cdecl; external;
procedure JPH_PhysicsSystemRemoveBodies(system: JPH_PhysicsSystem; bodies: PJPH_Body; count: LongWord); cdecl; external;
{ Wake or put to sleep a number of bodies at once }
procedure JPH_PhysicsSystemActivateBodies(system: JPH_PhysicsSystem; bodies: PJPH_Body; count: LongWord); cdecl; external;
procedure JPH_PhysicsSystemDeactivateBodies(system: JPH_PhysicsSystem; bodies: PJPH_Body; count: LongWord); cdecl; external;
{ The most bodies the system can hold }
function JPH_PhysicsSystemGetMaxBodies(system: JPH_PhysicsSystem): LongWord; cdecl; external;
{ Copy up to maxCount bodies which are awake into bodies, returning the
  number copied }
function JPH_PhysicsSystemGetActiveBodies(system: JPH_PhysicsSystem; bodies: PJPH_Body; maxCount: LongWord): LongWord; cdecl; external;
{ The bounding box of all bodies in the system }
procedure JPH_PhysicsSystemGetBounds(system: JPH_PhysicsSystem; out min, max: JPH_Vec3); cdecl; external;
{ True if two bodies touched in the last step }
function JPH_PhysicsSystemWereBodiesInContact(system: JPH_PhysicsSystem; body1, body2: JPH_Body): Boolean; cdecl; external;

type
  { Callback which combines the friction or restitution of two bodies where
    they touch, given the sub shape of each body which touches }
  JPH_CombineFunc = function(body1: JPH_Body; subShapeID1: LongWord; body2: JPH_Body; subShapeID2: LongWord): Single; cdecl;

{ Set how the friction and restitution of two bodies are combined, or pass
  nil for the Jolt default, which is the square root of the product of the
  frictions and the larger of the restitutions. They are called during
  JPH_PhysicsSystemStep from the worker threads, often at the same time. }
procedure JPH_PhysicsSystemSetCombineFriction(system: JPH_PhysicsSystem; func: JPH_CombineFunc); cdecl; external;
procedure JPH_PhysicsSystemSetCombineRestitution(system: JPH_PhysicsSystem; func: JPH_CombineFunc); cdecl; external;

type
  { Callback for a step listener, called with the time of one collision step,
    and whether it is the first and the last collision step of a call to
    JPH_PhysicsSystemStep. Step listeners are called from the worker threads,
    often at the same time, and may change the velocities of bodies but must
    not add or remove them. }
  JPH_StepFunc = procedure(userData: Pointer; system: JPH_PhysicsSystem; deltaTime: Single;
    isFirstStep, isLastStep: Boolean); cdecl;

{ Add a step listener which is called at the start of every collision step,
  returning a handle to remove it with }
function JPH_PhysicsSystemAddStepListener(system: JPH_PhysicsSystem; func: JPH_StepFunc; userData: Pointer): JPH_StepListener; cdecl; external;
{ Remove a step listener and free it }
procedure JPH_PhysicsSystemRemoveStepListener(system: JPH_PhysicsSystem; listener: JPH_StepListener); cdecl; external;

type
  { Callback for a body which woke or went to sleep }
  JPH_ActivationFunc = procedure(userData: Pointer; body: JPH_Body); cdecl;

  { JPH_ActivationCallbacks are called as bodies wake and go to sleep. They
    are called from the worker threads, often at the same time, while bodies
    are locked, and must not read or change any body. Either callback may be
    nil. }
  JPH_ActivationCallbacks = record
    { Passed to every callback }
    UserData: Pointer;
    { A body woke }
    Activated: JPH_ActivationFunc;
    { A body went to sleep }
    Deactivated: JPH_ActivationFunc;
  end;
  { Pointer to a JPH_ActivationCallbacks }
  PJPH_ActivationCallbacks = ^JPH_ActivationCallbacks;

{ Set the activation callbacks of a system, which are copied, or pass nil to
  remove them }
procedure JPH_PhysicsSystemSetActivationCallbacks(system: JPH_PhysicsSystem; callbacks: PJPH_ActivationCallbacks); cdecl; external;

type
  { Callback which decides whether a sub shape of one body collides with a
    sub shape of another, called during JPH_PhysicsSystemStep from the worker
    threads, often at the same time }
  JPH_SimShapeFilterFunc = function(userData: Pointer; body1: JPH_Body; shape1: JPH_Shape; subShapeID1: LongWord;
    body2: JPH_Body; shape2: JPH_Shape; subShapeID2: LongWord): Boolean; cdecl;

{ Set the filter which decides which sub shapes collide, or pass nil to let
  all of them collide }
procedure JPH_PhysicsSystemSetSimShapeFilter(system: JPH_PhysicsSystem; func: JPH_SimShapeFilterFunc; userData: Pointer); cdecl; external;

{ Physics system state }

const
  { What is saved by JPH_PhysicsSystemSaveState, the same as
    EStateRecorderState in Jolt, combined with or }
  JPH_STATE_NONE = 0;
  JPH_STATE_GLOBAL = 1;
  JPH_STATE_BODIES = 2;
  JPH_STATE_CONTACTS = 4;
  JPH_STATE_CONSTRAINTS = 8;
  JPH_STATE_ALL = 15;

{ Create an empty state recorder }
function JPH_StateRecorderCreate: JPH_StateRecorder; cdecl; external;
{ Free a state recorder }
procedure JPH_StateRecorderDestroy(recorder: JPH_StateRecorder); cdecl; external;
{ Go back to the start, so what was saved can be restored }
procedure JPH_StateRecorderRewind(recorder: JPH_StateRecorder); cdecl; external;
{ Remove everything saved }
procedure JPH_StateRecorderClear(recorder: JPH_StateRecorder); cdecl; external;
{ The number of bytes saved }
function JPH_StateRecorderGetDataSize(recorder: JPH_StateRecorder): LongWord; cdecl; external;
{ Copy the bytes saved into data, which must hold
  JPH_StateRecorderGetDataSize bytes }
procedure JPH_StateRecorderGetData(recorder: JPH_StateRecorder; data: Pointer); cdecl; external;
{ Replace what is saved with size bytes of data, and go back to the start }
procedure JPH_StateRecorderSetData(recorder: JPH_StateRecorder; data: Pointer; size: LongWord); cdecl; external;
{ True when reading has passed the end, and when reading or writing failed }
function JPH_StateRecorderIsEOF(recorder: JPH_StateRecorder): Boolean; cdecl; external;
function JPH_StateRecorderIsFailed(recorder: JPH_StateRecorder): Boolean; cdecl; external;
{ True if two recorders hold the same bytes }
function JPH_StateRecorderIsEqual(recorder, reference: JPH_StateRecorder): Boolean; cdecl; external;
{ When validating, restoring compares the state with what is saved instead
  of changing it, and reports differences to the trace function }
function JPH_StateRecorderIsValidating(recorder: JPH_StateRecorder): Boolean; cdecl; external;
procedure JPH_StateRecorderSetValidating(recorder: JPH_StateRecorder; validating: Boolean); cdecl; external;

{ Save the JPH_STATE parts of a system }
procedure JPH_PhysicsSystemSaveState(system: JPH_PhysicsSystem; recorder: JPH_StateRecorder; state: LongWord); cdecl; external;
{ Restore a system from what was saved, returning false if it failed }
function JPH_PhysicsSystemRestoreState(system: JPH_PhysicsSystem; recorder: JPH_StateRecorder): Boolean; cdecl; external;

{ Physics settings }

type
  { JPH_PhysicsSettings mirrors the PhysicsSettings of Jolt, which tune the
    simulation of a system. Read them with JPH_PhysicsSystemGetPhysicsSettings,
    change some fields, and write them back with
    JPH_PhysicsSystemSetPhysicsSettings. }
  JPH_PhysicsSettings = record
    { Size of the body pair queue, which limits how many pairs of bodies are
      checked for collision at once }
    MaxInFlightBodyPairs: LongInt;
    { How many step listeners are run in a batch, and how many batches in a
      job }
    StepListenersBatchSize: LongInt;
    StepListenerBatchesPerJob: LongInt;
    { How much of the position error is fixed each step, from 0 to 1 }
    Baumgarte: Single;
    { Distance at which contacts are found before the bodies touch, in meters }
    SpeculativeContactDistance: Single;
    { How far bodies may sink into each other before they are pushed apart, in
      meters }
    PenetrationSlop: Single;
    { Fraction of its inner radius a body must move in a step before linear
      casting is used }
    LinearCastThreshold: Single;
    { Fraction of its inner radius a body may sink into another when linear
      casting }
    LinearCastMaxPenetration: Single;
    { Distance under which contact points are treated as on the same plane, in
      meters }
    ManifoldTolerance: Single;
    { The most a body may be moved apart from another in one step, in meters }
    MaxPenetrationDistance: Single;
    { How far bodies may move, squared, and turn before cached contacts
      between them are worked out again }
    BodyPairCacheMaxDeltaPositionSq: Single;
    BodyPairCacheCosMaxDeltaRotationDiv2: Single;
    { How far a contact normal may turn before a cached contact is not used }
    ContactNormalCosMaxDeltaRotation: Single;
    { How far a contact point may move, squared, before its impulse is not
      reused }
    ContactPointPreserveLambdaMaxDistSq: Single;
    { How close, squared, vertices must be to count as the same when removing
      internal edges }
    InternalEdgeRemovalVertexToleranceSq: Single;
    { Iterations of the solver for velocities and for positions each step }
    NumVelocitySteps: LongWord;
    NumPositionSteps: LongWord;
    { Bodies colliding slower than this do not bounce, in meters per second }
    MinVelocityForRestitution: Single;
    { Seconds a body must be still before it goes to sleep }
    TimeBeforeSleep: Single;
    { A body is still when every point on it moves slower than this, in
      meters per second }
    PointVelocitySleepThreshold: Single;
    { When true the simulation is the same each time it is run }
    DeterministicSimulation: Boolean;
    { When true the impulses of the last step are used to start the solver }
    ConstraintWarmStart: Boolean;
    { When true contacts are cached between bodies which barely moved }
    UseBodyPairContactCache: Boolean;
    { When true contacts with the same normal are reduced to fewer points }
    UseManifoldReduction: Boolean;
    { When true large islands are split so they can be solved in parallel }
    UseLargeIslandSplitter: Boolean;
    { When true bodies may go to sleep }
    AllowSleeping: Boolean;
    { When true contacts with the inner edges of meshes are smoothed }
    CheckActiveEdges: Boolean;
  end;

{ The physics settings of a system }
procedure JPH_PhysicsSystemGetPhysicsSettings(system: JPH_PhysicsSystem; out result: JPH_PhysicsSettings); cdecl; external;
procedure JPH_PhysicsSystemSetPhysicsSettings(system: JPH_PhysicsSystem; constref settings: JPH_PhysicsSettings); cdecl; external;

{ Physics system queries

  Queries find the bodies which a ray, a swept shape, a shape, or a point
  touches. Each takes a JPH_QueryFilter, or nil to test every body, and the
  ray, shape cast, and collide shape queries take their settings, or nil for
  the defaults of Jolt. }

const
  { How faces seen from behind are treated, the same as EBackFaceMode in
    Jolt }
  JPH_BACK_FACE_IGNORE = 0;
  JPH_BACK_FACE_COLLIDE = 1;

  { Which edges of meshes are collided with, the same as EActiveEdgeMode in
    Jolt }
  JPH_ACTIVE_EDGE_COLLIDE_ONLY_WITH_ACTIVE = 0;
  JPH_ACTIVE_EDGE_COLLIDE_WITH_ALL = 1;

type
  { Callback which returns true to test bodies in an object layer }
  JPH_QueryLayerFunc = function(userData: Pointer; objectLayer: LongWord): Boolean; cdecl;
  { Callback which returns true to test a body }
  JPH_QueryBodyFunc = function(userData: Pointer; body: JPH_Body): Boolean; cdecl;
  { Callback which returns true to test a sub shape of a body }
  JPH_QueryShapeFunc = function(userData: Pointer; body: JPH_Body; shape: JPH_Shape; subShapeID: LongWord): Boolean; cdecl;

  { JPH_QueryFilter decides which bodies and sub shapes a query tests, made
    of the filters Jolt's queries take. Fill it with JPH_QueryFilterInit
    before changing any fields. The callbacks are called on the thread
    running the query and must not change bodies. }
  JPH_QueryFilter = record
    { Passed to every callback }
    UserData: Pointer;
    { When true the query tests only the object layers a body in
      ObjectLayer collides with, using the layer tables of the system, the
      same as GetDefaultBroadPhaseLayerFilter and GetDefaultLayerFilter in
      Jolt }
    UseObjectLayer: Boolean;
    ObjectLayer: LongWord;
    { ObjectLayerFilter, or nil to test every layer }
    ShouldCollideLayer: JPH_QueryLayerFunc;
    { BodyFilter, or nil to test every body. Bodies are locked while it is
      called. }
    ShouldCollideBody: JPH_QueryBodyFunc;
    { ShapeFilter, or nil to test every sub shape }
    ShouldCollideShape: JPH_QueryShapeFunc;
    { IgnoreMultipleBodiesFilter, a number of bodies which are not tested }
    IgnoreBodies: PJPH_Body;
    IgnoreBodyCount: LongWord;
  end;
  { Pointer to a JPH_QueryFilter }
  PJPH_QueryFilter = ^JPH_QueryFilter;

  { JPH_RayCastSettings mirrors RayCastSettings }
  JPH_RayCastSettings = record
    { The JPH_BACK_FACE mode for the triangles of meshes and for convex
      shapes }
    BackFaceModeTriangles: LongWord;
    BackFaceModeConvex: LongWord;
    { When true a ray starting inside a convex shape hits it at its start }
    TreatConvexAsSolid: Boolean;
  end;
  { Pointer to a JPH_RayCastSettings }
  PJPH_RayCastSettings = ^JPH_RayCastSettings;

  { JPH_ShapeCastSettings mirrors ShapeCastSettings }
  JPH_ShapeCastSettings = record
    { The JPH_ACTIVE_EDGE mode for the edges of meshes }
    ActiveEdgeMode: LongWord;
    { Distances closer than this are treated as touching }
    CollisionTolerance: Single;
    { How far apart two shapes must be to be treated as not overlapping }
    PenetrationTolerance: Single;
    { The direction a shape moves, used to collide with inactive edges it
      moves into }
    ActiveEdgeMovementDirection: JPH_Vec3;
    { The JPH_BACK_FACE mode for the triangles of meshes and for convex
      shapes }
    BackFaceModeTriangles: LongWord;
    BackFaceModeConvex: LongWord;
    { When true the shape is shrunk by its convex radius and the radius
      added back, which is faster but less exact }
    UseShrunkenShapeAndConvexRadius: Boolean;
    { When true a hit at the start of the cast returns its deepest point }
    ReturnDeepestPoint: Boolean;
  end;
  { Pointer to a JPH_ShapeCastSettings }
  PJPH_ShapeCastSettings = ^JPH_ShapeCastSettings;

  { JPH_CollideShapeSettings mirrors CollideShapeSettings }
  JPH_CollideShapeSettings = record
    { The JPH_ACTIVE_EDGE mode for the edges of meshes }
    ActiveEdgeMode: LongWord;
    { Distances closer than this are treated as touching }
    CollisionTolerance: Single;
    { How far apart two shapes must be to be treated as not overlapping }
    PenetrationTolerance: Single;
    { The direction a shape moves, used to collide with inactive edges it
      moves into }
    ActiveEdgeMovementDirection: JPH_Vec3;
    { Bodies within this distance are found, with a negative penetration
      depth, as well as bodies overlapping }
    MaxSeparationDistance: Single;
    { The JPH_BACK_FACE mode }
    BackFaceMode: LongWord;
    { How close, squared, vertices must be to count as the same when
      removing internal edges }
    InternalEdgeRemovalVertexToleranceSq: Single;
  end;
  { Pointer to a JPH_CollideShapeSettings }
  PJPH_CollideShapeSettings = ^JPH_CollideShapeSettings;

  { JPH_RayHit describes where a ray hit a body }
  JPH_RayHit = record
    { The body hit }
    Body: JPH_Body;
    { How far along the ray the hit is, from 0 at the origin to 1 at the end }
    Fraction: Single;
    { The point hit in world space }
    Point: JPH_Vec3;
    { The surface normal at the point hit }
    Normal: JPH_Vec3;
    { The sub shape of the body hit }
    SubShapeID: LongWord;
  end;
  { Pointer to a JPH_RayHit, used for arrays of hits }
  PJPH_RayHit = ^JPH_RayHit;

  { JPH_ShapeCastHit describes where a shape cast hit a body }
  JPH_ShapeCastHit = record
    { The body hit }
    Body: JPH_Body;
    { How far along the cast the hit is, from 0 at the start to 1 at the end }
    Fraction: Single;
    { The contact points on the cast shape and on the body, in world space }
    ContactPoint1: JPH_Vec3;
    ContactPoint2: JPH_Vec3;
    { The direction to move the body out of the shape }
    PenetrationAxis: JPH_Vec3;
    { How far the shape and the body overlap }
    PenetrationDepth: Single;
    { The sub shapes of the cast shape and of the body which were hit }
    SubShapeID1: LongWord;
    SubShapeID2: LongWord;
    { True if the back of a face was hit }
    IsBackFaceHit: Boolean;
  end;
  { Pointer to a JPH_ShapeCastHit, used for arrays of hits }
  PJPH_ShapeCastHit = ^JPH_ShapeCastHit;

  { JPH_CollideShapeHit describes where a shape overlaps a body }
  JPH_CollideShapeHit = record
    { The body overlapped }
    Body: JPH_Body;
    { The contact points on the shape and on the body, in world space }
    ContactPoint1: JPH_Vec3;
    ContactPoint2: JPH_Vec3;
    { The direction to move the body out of the shape }
    PenetrationAxis: JPH_Vec3;
    { How far the shape and the body overlap }
    PenetrationDepth: Single;
    { The sub shapes of the shape and of the body which overlap }
    SubShapeID1: LongWord;
    SubShapeID2: LongWord;
  end;
  { Pointer to a JPH_CollideShapeHit, used for arrays of hits }
  PJPH_CollideShapeHit = ^JPH_CollideShapeHit;

  { JPH_PointHit describes a body containing a point }
  JPH_PointHit = record
    { The body }
    Body: JPH_Body;
    { The sub shape of the body containing the point }
    SubShapeID: LongWord;
  end;
  { Pointer to a JPH_PointHit, used for arrays of hits }
  PJPH_PointHit = ^JPH_PointHit;

  { JPH_BroadPhaseHit describes a body whose bounding box a ray or a box cast
    hit }
  JPH_BroadPhaseHit = record
    { The body }
    Body: JPH_Body;
    { How far along the cast the hit is, from 0 at the start to 1 at the end }
    Fraction: Single;
  end;
  { Pointer to a JPH_BroadPhaseHit, used for arrays of hits }
  PJPH_BroadPhaseHit = ^JPH_BroadPhaseHit;

{ Fill a query filter so it tests every body }
procedure JPH_QueryFilterInit(out filter: JPH_QueryFilter); cdecl; external;
{ Fill ray cast, shape cast, and collide shape settings with the defaults of
  Jolt }
procedure JPH_RayCastSettingsInit(out settings: JPH_RayCastSettings); cdecl; external;
procedure JPH_ShapeCastSettingsInit(out settings: JPH_ShapeCastSettings); cdecl; external;
procedure JPH_CollideShapeSettingsInit(out settings: JPH_CollideShapeSettings); cdecl; external;

{ Cast a ray from origin along direction, where the length of direction is
  the length of the ray, and return true with the closest hit if one was
  found }
function JPH_PhysicsSystemCastRay(system: JPH_PhysicsSystem; constref origin, direction: JPH_Vec3;
  settings: PJPH_RayCastSettings; filter: PJPH_QueryFilter; out hit: JPH_RayHit): Boolean; cdecl; external;
{ Cast a ray and copy up to maxCount hits into hits, closest first, returning
  the number copied }
function JPH_PhysicsSystemCastRayAll(system: JPH_PhysicsSystem; constref origin, direction: JPH_Vec3;
  settings: PJPH_RayCastSettings; filter: PJPH_QueryFilter; hits: PJPH_RayHit; maxCount: LongWord): LongWord; cdecl; external;
{ Sweep a shape, scaled by scale, from the center of mass transform start
  along direction, where the length of direction is the length of the cast,
  and return true with the closest hit if one was found }
function JPH_PhysicsSystemCastShape(system: JPH_PhysicsSystem; shape: JPH_Shape; constref scale: JPH_Vec3;
  constref start: JPH_Matrix4x4; constref direction: JPH_Vec3; settings: PJPH_ShapeCastSettings;
  filter: PJPH_QueryFilter; out hit: JPH_ShapeCastHit): Boolean; cdecl; external;
{ Sweep a shape and copy up to maxCount hits into hits, closest first,
  returning the number copied }
function JPH_PhysicsSystemCastShapeAll(system: JPH_PhysicsSystem; shape: JPH_Shape; constref scale: JPH_Vec3;
  constref start: JPH_Matrix4x4; constref direction: JPH_Vec3; settings: PJPH_ShapeCastSettings;
  filter: PJPH_QueryFilter; hits: PJPH_ShapeCastHit; maxCount: LongWord): LongWord; cdecl; external;
{ Find the bodies a shape, scaled by scale, at a center of mass transform
  overlaps, or is within the maximum separation distance of its settings,
  and copy up to maxCount of them into hits, returning the number copied.
  When removeInternalEdges is true, hits with the inner edges of meshes are
  smoothed. }
function JPH_PhysicsSystemCollideShape(system: JPH_PhysicsSystem; shape: JPH_Shape; constref scale: JPH_Vec3;
  constref transform: JPH_Matrix4x4; settings: PJPH_CollideShapeSettings; removeInternalEdges: Boolean;
  filter: PJPH_QueryFilter; hits: PJPH_CollideShapeHit; maxCount: LongWord): LongWord; cdecl; external;
{ Find the bodies containing a point and copy up to maxCount of them into
  hits, returning the number copied }
function JPH_PhysicsSystemCollidePoint(system: JPH_PhysicsSystem; constref point: JPH_Vec3;
  filter: PJPH_QueryFilter; hits: PJPH_PointHit; maxCount: LongWord): LongWord; cdecl; external;

{ Broad phase queries test only the bounding boxes of bodies, which is fast
  but finds bodies whose shapes may not touch what is tested. Jolt's broad
  phase filters only by object layer, so only the layer parts of a filter
  are used. Each copies up to maxCount bodies or hits and returns the number
  copied. }

{ The bodies whose bounding boxes overlap a box }
function JPH_PhysicsSystemBroadPhaseCollideAABox(system: JPH_PhysicsSystem; constref min, max: JPH_Vec3;
  filter: PJPH_QueryFilter; bodies: PJPH_Body; maxCount: LongWord): LongWord; cdecl; external;
{ The bodies whose bounding boxes overlap a sphere }
function JPH_PhysicsSystemBroadPhaseCollideSphere(system: JPH_PhysicsSystem; constref center: JPH_Vec3; radius: Single;
  filter: PJPH_QueryFilter; bodies: PJPH_Body; maxCount: LongWord): LongWord; cdecl; external;
{ The bodies whose bounding boxes contain a point }
function JPH_PhysicsSystemBroadPhaseCollidePoint(system: JPH_PhysicsSystem; constref point: JPH_Vec3;
  filter: PJPH_QueryFilter; bodies: PJPH_Body; maxCount: LongWord): LongWord; cdecl; external;
{ The bodies whose bounding boxes overlap a box with half extents turned and
  placed by orientation }
function JPH_PhysicsSystemBroadPhaseCollideOrientedBox(system: JPH_PhysicsSystem; constref orientation: JPH_Matrix4x4;
  constref halfExtents: JPH_Vec3; filter: PJPH_QueryFilter; bodies: PJPH_Body; maxCount: LongWord): LongWord; cdecl; external;
{ The bodies whose bounding boxes a ray hits, closest first }
function JPH_PhysicsSystemBroadPhaseCastRay(system: JPH_PhysicsSystem; constref origin, direction: JPH_Vec3;
  filter: PJPH_QueryFilter; hits: PJPH_BroadPhaseHit; maxCount: LongWord): LongWord; cdecl; external;
{ The bodies whose bounding boxes a box swept along direction hits, closest
  first }
function JPH_PhysicsSystemBroadPhaseCastAABox(system: JPH_PhysicsSystem; constref min, max, direction: JPH_Vec3;
  filter: PJPH_QueryFilter; hits: PJPH_BroadPhaseHit; maxCount: LongWord): LongWord; cdecl; external;
{ Wake the bodies whose bounding boxes overlap a box }
procedure JPH_PhysicsSystemActivateBodiesInAABox(system: JPH_PhysicsSystem; constref min, max: JPH_Vec3;
  filter: PJPH_QueryFilter); cdecl; external;

{ Physics system contacts }

const
  { What a validate callback returns, the same as ValidateResult in Jolt }
  JPH_VALIDATE_ACCEPT_ALL_CONTACTS = 0;
  JPH_VALIDATE_ACCEPT_CONTACT = 1;
  JPH_VALIDATE_REJECT_CONTACT = 2;
  JPH_VALIDATE_REJECT_ALL_CONTACTS = 3;

type
  { JPH_Contact describes two bodies touching, from the contact manifold of
    Jolt }
  JPH_Contact = record
    { The two bodies }
    Body1: JPH_Body;
    Body2: JPH_Body;
    { The sub shapes of the bodies which touch }
    SubShapeID1: LongWord;
    SubShapeID2: LongWord;
    { The direction to move Body2 out of Body1 }
    Normal: JPH_Vec3;
    { The first contact point in world space, on the surface of Body1 }
    Point: JPH_Vec3;
    { How far the bodies overlap }
    Depth: Single;
    { The number of contact points }
    PointCount: LongWord;
    { The contact points in world space on the surface of each body, which
      are only valid during the callback }
    PointsOn1: PJPH_Vec3;
    PointsOn2: PJPH_Vec3;
  end;
  { Pointer to a JPH_Contact }
  PJPH_Contact = ^JPH_Contact;

  { JPH_ContactSettings mirrors ContactSettings, how a contact behaves,
    which the added and persisted callbacks may change }
  JPH_ContactSettings = record
    { The friction and restitution of the contact, combined from the bodies }
    CombinedFriction: Single;
    CombinedRestitution: Single;
    { Scales of the inverse mass and inertia of each body, where 0 makes a
      body act as if it had infinite mass, 1 uses its mass, and 2 halves it }
    InvMassScale1: Single;
    InvInertiaScale1: Single;
    InvMassScale2: Single;
    InvInertiaScale2: Single;
    { When true the contact is reported but the bodies do not push apart }
    IsSensor: Boolean;
    { The surface velocity of body 2 relative to body 1, which moves what
      rests on a body, like a conveyor belt }
    RelativeLinearSurfaceVelocity: JPH_Vec3;
    RelativeAngularSurfaceVelocity: JPH_Vec3;
  end;
  { Pointer to a JPH_ContactSettings }
  PJPH_ContactSettings = ^JPH_ContactSettings;

  { Callback which decides whether a contact found between two bodies is
    kept, returning a JPH_VALIDATE value. Hit gives the contact with body1 as
    the first shape, and its body is body2. }
  JPH_ContactValidateFunc = function(userData: Pointer; body1, body2: JPH_Body;
    hit: PJPH_CollideShapeHit): LongWord; cdecl;
  { Callback for two bodies which started or are still touching, whose
    contact settings may be changed }
  JPH_ContactFunc = procedure(userData: Pointer; contact: PJPH_Contact; settings: PJPH_ContactSettings); cdecl;
  { Callback for two sub shapes of two bodies which stopped touching, where
    a body is nil if it was destroyed }
  JPH_ContactRemovedFunc = procedure(userData: Pointer; body1: JPH_Body; subShapeID1: LongWord;
    body2: JPH_Body; subShapeID2: LongWord); cdecl;

  { JPH_ContactCallbacks are called as bodies start touching, keep touching,
    and stop touching. They are called during JPH_PhysicsSystemStep from the
    worker threads, often at the same time, and must not add, remove, or
    change bodies. Any callback may be nil. }
  JPH_ContactCallbacks = record
    { Passed to every callback }
    UserData: Pointer;
    { Decide whether a contact is kept }
    Validate: JPH_ContactValidateFunc;
    { Two bodies started touching }
    Added: JPH_ContactFunc;
    { Two bodies are still touching }
    Persisted: JPH_ContactFunc;
    { Two sub shapes stopped touching }
    Removed: JPH_ContactRemovedFunc;
  end;
  { Pointer to a JPH_ContactCallbacks }
  PJPH_ContactCallbacks = ^JPH_ContactCallbacks;

{ Set the contact callbacks of a system, which are copied, or pass nil to
  remove them }
procedure JPH_PhysicsSystemSetContactCallbacks(system: JPH_PhysicsSystem; callbacks: PJPH_ContactCallbacks); cdecl; external;

{ Shapes }

const
  { The kind of a shape }
  JPH_SHAPE_OTHER = 0;
  JPH_SHAPE_SPHERE = 1;
  JPH_SHAPE_BOX = 2;
  JPH_SHAPE_CAPSULE = 3;
  JPH_SHAPE_CYLINDER = 4;
  JPH_SHAPE_CONVEX_HULL = 5;
  JPH_SHAPE_PLANE = 6;
  JPH_SHAPE_TRIANGLE = 7;
  JPH_SHAPE_TAPERED_CAPSULE = 8;
  JPH_SHAPE_TAPERED_CYLINDER = 9;
  JPH_SHAPE_MESH = 10;
  JPH_SHAPE_HEIGHT_FIELD = 11;
  JPH_SHAPE_STATIC_COMPOUND = 12;
  JPH_SHAPE_MUTABLE_COMPOUND = 13;
  JPH_SHAPE_ROTATED_TRANSLATED = 14;
  JPH_SHAPE_SCALED = 15;
  JPH_SHAPE_OFFSET_CENTER_OF_MASS = 16;
  JPH_SHAPE_EMPTY = 17;

  { A height field sample which leaves a hole, the same as cNoCollisionValue
    in Jolt }
  JPH_HEIGHT_FIELD_NO_COLLISION = 3.402823466e+38;

  { The convex radius Jolt uses when none is given, which rounds the corners
    of boxes, cylinders, and convex hulls slightly to speed up collisions }
  JPH_DEFAULT_CONVEX_RADIUS = 0.05;

{ Create shapes, each returned with a reference count of 1, or nil if the
  shape could not be created. Free a shape with JPH_ShapeRelease. }
function JPH_SphereShapeCreate(radius: Single): JPH_Shape; cdecl; external;
function JPH_BoxShapeCreate(constref halfExtent: JPH_Vec3; convexRadius: Single): JPH_Shape; cdecl; external;
{ A capsule along the y axis, where halfHeight is half the length of its
  cylinder part }
function JPH_CapsuleShapeCreate(halfHeight, radius: Single): JPH_Shape; cdecl; external;
{ A cylinder along the y axis }
function JPH_CylinderShapeCreate(halfHeight, radius, convexRadius: Single): JPH_Shape; cdecl; external;
{ The convex hull of a number of points }
function JPH_ConvexHullShapeCreate(points: PJPH_Vec3; count: LongWord; maxConvexRadius: Single): JPH_Shape; cdecl; external;
{ An infinite plane, solid on the side its normal points away from, where a
  point p is on the plane when dot(normal, p) + constant = 0. Collisions only
  happen within halfExtent of the origin along each axis, and a body with a
  plane shape may only be static or kinematic. }
function JPH_PlaneShapeCreate(constref normal: JPH_Vec3; constant, halfExtent: Single): JPH_Shape; cdecl; external;
{ A triangle }
function JPH_TriangleShapeCreate(constref v1, v2, v3: JPH_Vec3; convexRadius: Single): JPH_Shape; cdecl; external;
{ A capsule along the y axis whose top and bottom have different radii }
function JPH_TaperedCapsuleShapeCreate(halfHeight, topRadius, bottomRadius: Single): JPH_Shape; cdecl; external;
{ A cylinder along the y axis whose top and bottom have different radii }
function JPH_TaperedCylinderShapeCreate(halfHeight, topRadius, bottomRadius, convexRadius: Single): JPH_Shape; cdecl; external;
{ A mesh of triangles, each given by three indices into vertices, which may
  only be used by static or kinematic bodies }
function JPH_MeshShapeCreate(vertices: PJPH_Vec3; vertexCount: LongWord; indices: PLongWord;
  triangleCount: LongWord): JPH_Shape; cdecl; external;
{ A height field of sampleCount by sampleCount heights, row by row along z,
  where a point is offset + scale * (x, samples[z * sampleCount + x], z) and
  JPH_HEIGHT_FIELD_NO_COLLISION leaves a hole. It may only be used by static
  or kinematic bodies. }
function JPH_HeightFieldShapeCreate(samples: PSingle; constref offset, scale: JPH_Vec3;
  sampleCount: LongWord): JPH_Shape; cdecl; external;
{ A shape with no volume which collides with nothing, with a center of mass }
function JPH_EmptyShapeCreate(constref centerOfMass: JPH_Vec3): JPH_Shape; cdecl; external;

type
  { JPH_SubShapeSettings places a shape inside a compound shape }
  JPH_SubShapeSettings = record
    { The shape, which the compound keeps a reference to }
    Shape: JPH_Shape;
    { The position and rotation of the shape in the compound }
    Position: JPH_Vec3;
    Rotation: JPH_Quat;
    { A number for your own use }
    UserData: LongWord;
  end;
  { Pointer to a JPH_SubShapeSettings, used for arrays of sub shapes }
  PJPH_SubShapeSettings = ^JPH_SubShapeSettings;

{ A compound shape made of other shapes which can not be changed }
function JPH_StaticCompoundShapeCreate(subShapes: PJPH_SubShapeSettings; count: LongWord): JPH_Shape; cdecl; external;
{ A compound shape made of other shapes which can be changed }
function JPH_MutableCompoundShapeCreate(subShapes: PJPH_SubShapeSettings; count: LongWord): JPH_Shape; cdecl; external;
{ A shape moved and turned }
function JPH_RotatedTranslatedShapeCreate(shape: JPH_Shape; constref position: JPH_Vec3;
  constref rotation: JPH_Quat): JPH_Shape; cdecl; external;
{ A shape scaled along each axis }
function JPH_ScaledShapeCreate(shape: JPH_Shape; constref scale: JPH_Vec3): JPH_Shape; cdecl; external;
{ A shape whose center of mass is moved by offset }
function JPH_OffsetCenterOfMassShapeCreate(shape: JPH_Shape; constref offset: JPH_Vec3): JPH_Shape; cdecl; external;
{ Add a reference to a shape }
procedure JPH_ShapeAddRef(shape: JPH_Shape); cdecl; external;
{ Remove a reference from a shape, which is freed when none are left. Bodies
  keep their own references to their shapes. }
procedure JPH_ShapeRelease(shape: JPH_Shape); cdecl; external;
{ The JPH_SHAPE kind of a shape }
function JPH_ShapeGetKind(shape: JPH_Shape): LongWord; cdecl; external;
{ The volume of a shape }
function JPH_ShapeGetVolume(shape: JPH_Shape): Single; cdecl; external;
{ The center of mass of a shape }
procedure JPH_ShapeGetCenterOfMass(shape: JPH_Shape; out result: JPH_Vec3); cdecl; external;
{ The bounding box of a shape around its center of mass }
procedure JPH_ShapeGetLocalBounds(shape: JPH_Shape; out min, max: JPH_Vec3); cdecl; external;
{ The number of shapes in a static or mutable compound shape }
function JPH_CompoundShapeGetSubShapeCount(shape: JPH_Shape): LongWord; cdecl; external;
{ A shape in a compound shape, whose position is relative to the center of
  mass of the compound }
procedure JPH_CompoundShapeGetSubShape(shape: JPH_Shape; index: LongWord; out result: JPH_SubShapeSettings); cdecl; external;
{ Add a shape to a mutable compound shape, returning its index }
function JPH_MutableCompoundShapeAddShape(shape: JPH_Shape; constref position: JPH_Vec3; constref rotation: JPH_Quat;
  subShape: JPH_Shape; userData: LongWord): LongWord; cdecl; external;
{ Remove a shape from a mutable compound shape }
procedure JPH_MutableCompoundShapeRemoveShape(shape: JPH_Shape; index: LongWord); cdecl; external;
{ Move a shape of a mutable compound shape, and replace it unless subShape
  is nil }
procedure JPH_MutableCompoundShapeModifyShape(shape: JPH_Shape; index: LongWord; constref position: JPH_Vec3;
  constref rotation: JPH_Quat; subShape: JPH_Shape); cdecl; external;
{ Move the shapes of a mutable compound shape so its center of mass is at its
  origin again. Call JPH_BodyNotifyShapeChanged for each body using it after
  changing it. }
procedure JPH_MutableCompoundShapeAdjustCenterOfMass(shape: JPH_Shape); cdecl; external;
{ The shape inside a rotated and translated, scaled, or offset center of mass
  shape }
function JPH_DecoratedShapeGetInnerShape(shape: JPH_Shape): JPH_Shape; cdecl; external;
{ The position and rotation of a rotated and translated shape }
procedure JPH_RotatedTranslatedShapeGetPosition(shape: JPH_Shape; out result: JPH_Vec3); cdecl; external;
procedure JPH_RotatedTranslatedShapeGetRotation(shape: JPH_Shape; out result: JPH_Quat); cdecl; external;
{ The scale of a scaled shape }
procedure JPH_ScaledShapeGetScale(shape: JPH_Shape; out result: JPH_Vec3); cdecl; external;
{ The offset of the center of mass of an offset center of mass shape }
procedure JPH_OffsetCenterOfMassShapeGetOffset(shape: JPH_Shape; out result: JPH_Vec3); cdecl; external;

{ Physics materials

  A physics material marks a shape, or the triangles of a mesh or height
  field, so the material a body was hit on can be found from the sub shape
  hit, as in JPH_ShapeGetMaterial. Jolt gives a material only a name and a
  color for debugging; anything else, such as a friction, is kept by the
  program for each material. A shape keeps a reference to its materials. }

{ Create a material with a name and a color, red in the low byte and alpha in
  the high byte, returned with a reference count of 1 }
function JPH_PhysicsMaterialCreate(name: PAnsiChar; color: LongWord): JPH_PhysicsMaterial; cdecl; external;
{ Add a reference to a material }
procedure JPH_PhysicsMaterialAddRef(material: JPH_PhysicsMaterial); cdecl; external;
{ Remove a reference from a material, which is freed when none are left }
procedure JPH_PhysicsMaterialRelease(material: JPH_PhysicsMaterial); cdecl; external;
{ The name and the color of a material }
function JPH_PhysicsMaterialGetDebugName(material: JPH_PhysicsMaterial): PAnsiChar; cdecl; external;
function JPH_PhysicsMaterialGetDebugColor(material: JPH_PhysicsMaterial): LongWord; cdecl; external;

{ Convex shapes

  Spheres, boxes, capsules, cylinders, tapered capsules and cylinders,
  triangles, and convex hulls are convex. Set the density or material of a
  convex shape before bodies are made with it, as a body finds its mass when
  it is made. }

{ The density in kilograms per cubic meter, 1000 by default }
function JPH_ConvexShapeGetDensity(shape: JPH_Shape): Single; cdecl; external;
procedure JPH_ConvexShapeSetDensity(shape: JPH_Shape; density: Single); cdecl; external;
{ The material of the shape, or nil for the default material }
function JPH_ConvexShapeGetMaterial(shape: JPH_Shape): JPH_PhysicsMaterial; cdecl; external;
procedure JPH_ConvexShapeSetMaterial(shape: JPH_Shape; material: JPH_PhysicsMaterial); cdecl; external;

{ Shapes made from settings }

const
  { How a mesh is built, the same as MeshShapeSettings::EBuildQuality in
    Jolt }
  JPH_BUILD_FAVOR_RUNTIME_PERFORMANCE = 0;
  JPH_BUILD_FAVOR_BUILD_SPEED = 1;

type
  { JPH_ConvexHullShapeSettings mirrors ConvexHullShapeSettings. Fill it
    with JPH_ConvexHullShapeSettingsInit before changing any fields. }
  JPH_ConvexHullShapeSettings = record
    { The points the hull is built around }
    Points: PJPH_Vec3;
    PointCount: LongWord;
    { The largest convex radius, which rounds the corners of the hull }
    MaxConvexRadius: Single;
    { How far the rounded hull may stray from the points }
    MaxErrorConvexRadius: Single;
    { How far a point may be outside the hull and still be left out of it }
    HullTolerance: Single;
  end;

  { JPH_MeshShapeSettings mirrors MeshShapeSettings. Fill it with
    JPH_MeshShapeSettingsInit before changing any fields. }
  JPH_MeshShapeSettings = record
    { The vertices, and three indices into them for each triangle }
    Vertices: PJPH_Vec3;
    VertexCount: LongWord;
    Indices: PLongWord;
    TriangleCount: LongWord;
    { An index into Materials for each triangle, or nil to use the first
      material for all of them }
    MaterialIndices: PLongWord;
    { The materials of the triangles, which the shape keeps references to,
      or nil for the default material }
    Materials: PJPH_PhysicsMaterial;
    MaterialCount: LongWord;
    { A number for your own use for each triangle, or nil for none }
    TriangleUserData: PLongWord;
    { The most triangles in a leaf of the tree the mesh is kept in }
    MaxTrianglesPerLeaf: LongWord;
    { The cosine of the angle under which an edge between two triangles is
      treated as smooth }
    ActiveEdgeCosThresholdAngle: Single;
    { The JPH_BUILD quality }
    BuildQuality: LongWord;
  end;

  { JPH_HeightFieldShapeSettings mirrors HeightFieldShapeSettings. Fill it
    with JPH_HeightFieldShapeSettingsInit before changing any fields. }
  JPH_HeightFieldShapeSettings = record
    { SampleCount by SampleCount heights, row by row along z, where
      JPH_HEIGHT_FIELD_NO_COLLISION leaves a hole }
    Samples: PSingle;
    SampleCount: LongWord;
    { A point is Offset + Scale * (x, height, z) }
    Offset: JPH_Vec3;
    Scale: JPH_Vec3;
    { The range of heights which can be stored, found from the samples when
      min is greater than max }
    MinHeightValue: Single;
    MaxHeightValue: Single;
    { The size of the blocks the heights are stored in, from 2 to 8, and the
      bits used for each sample, from 1 to 8 }
    BlockSize: LongWord;
    BitsPerSample: LongWord;
    { An index into Materials for each cell, (SampleCount - 1) by
      (SampleCount - 1), or nil to use the first material for all }
    MaterialIndices: PByte;
    { The materials of the cells, which the shape keeps references to }
    Materials: PJPH_PhysicsMaterial;
    MaterialCount: LongWord;
    { Room for this many materials, so more can be set later }
    MaterialsCapacity: LongWord;
    { The cosine of the angle under which an edge between two triangles is
      treated as smooth }
    ActiveEdgeCosThresholdAngle: Single;
  end;

procedure JPH_ConvexHullShapeSettingsInit(out settings: JPH_ConvexHullShapeSettings); cdecl; external;
function JPH_ConvexHullShapeCreateFromSettings(constref settings: JPH_ConvexHullShapeSettings): JPH_Shape; cdecl; external;
procedure JPH_MeshShapeSettingsInit(out settings: JPH_MeshShapeSettings); cdecl; external;
function JPH_MeshShapeCreateFromSettings(constref settings: JPH_MeshShapeSettings): JPH_Shape; cdecl; external;
{ The index into the materials of the triangle hit, and its number for your
  own use }
function JPH_MeshShapeGetMaterialIndex(shape: JPH_Shape; subShapeID: LongWord): LongWord; cdecl; external;
function JPH_MeshShapeGetTriangleUserData(shape: JPH_Shape; subShapeID: LongWord): LongWord; cdecl; external;
procedure JPH_HeightFieldShapeSettingsInit(out settings: JPH_HeightFieldShapeSettings); cdecl; external;
function JPH_HeightFieldShapeCreateFromSettings(constref settings: JPH_HeightFieldShapeSettings): JPH_Shape; cdecl; external;

{ Height fields }

{ The number of samples along each side and the size of a block }
function JPH_HeightFieldShapeGetSampleCount(shape: JPH_Shape): LongWord; cdecl; external;
function JPH_HeightFieldShapeGetBlockSize(shape: JPH_Shape): LongWord; cdecl; external;
{ The range of heights which can be stored }
function JPH_HeightFieldShapeGetMinHeightValue(shape: JPH_Shape): Single; cdecl; external;
function JPH_HeightFieldShapeGetMaxHeightValue(shape: JPH_Shape): Single; cdecl; external;
{ The point of the sample at x and y, relative to the center of mass }
procedure JPH_HeightFieldShapeGetPosition(shape: JPH_Shape; x, y: LongWord; out result: JPH_Vec3); cdecl; external;
{ True if the sample at x and y is a hole }
function JPH_HeightFieldShapeIsNoCollision(shape: JPH_Shape; x, y: LongWord): Boolean; cdecl; external;
{ Drop a point relative to the center of mass straight down or up onto the
  surface, returning false if there is no surface under or over it }
function JPH_HeightFieldShapeProjectOntoSurface(shape: JPH_Shape; constref localPosition: JPH_Vec3;
  out surfacePosition: JPH_Vec3; out subShapeID: LongWord): Boolean; cdecl; external;
{ Read or change the heights of a sizeX by sizeY block starting at x and y,
  row by row. Changed heights must be within the range which can be stored,
  and each body using the shape is then told with
  JPH_BodyNotifyShapeChanged. }
procedure JPH_HeightFieldShapeGetHeights(shape: JPH_Shape; x, y, sizeX, sizeY: LongWord; heights: PSingle); cdecl; external;
procedure JPH_HeightFieldShapeSetHeights(shape: JPH_Shape; x, y, sizeX, sizeY: LongWord; heights: PSingle;
  activeEdgeCosThresholdAngle: Single); cdecl; external;
{ The material of the cell at x and y }
function JPH_HeightFieldShapeGetMaterial(shape: JPH_Shape; x, y: LongWord): JPH_PhysicsMaterial; cdecl; external;
{ Read or change the material indices of a sizeX by sizeY block of cells,
  row by row. Setting them may give a new list of materials, or nil to keep
  the list, and returns false if the list is larger than the shape has room
  for. }
procedure JPH_HeightFieldShapeGetMaterials(shape: JPH_Shape; x, y, sizeX, sizeY: LongWord; materialIndices: PByte); cdecl; external;
function JPH_HeightFieldShapeSetMaterials(shape: JPH_Shape; x, y, sizeX, sizeY: LongWord; materialIndices: PByte;
  materials: PJPH_PhysicsMaterial; materialCount: LongWord): Boolean; cdecl; external;

{ Shape queries

  These work on a shape alone, relative to its center of mass. A sub shape
  ID picks out a part of a shape, such as one shape of a compound or one
  triangle of a mesh, and is found by the queries and contacts. }

{ A number for your own use }
function JPH_ShapeGetUserData(shape: JPH_Shape): UInt64; cdecl; external;
procedure JPH_ShapeSetUserData(shape: JPH_Shape; userData: UInt64); cdecl; external;
{ True if only static bodies may use the shape }
function JPH_ShapeMustBeStatic(shape: JPH_Shape): Boolean; cdecl; external;
{ The radius of the largest sphere which fits inside the shape }
function JPH_ShapeGetInnerRadius(shape: JPH_Shape): Single; cdecl; external;
{ The mass and inertia of the shape from its density }
procedure JPH_ShapeGetMassProperties(shape: JPH_Shape; out mass: Single; out inertia: JPH_Matrix4x4); cdecl; external;
{ The bounding box of the shape, scaled, at a center of mass transform }
procedure JPH_ShapeGetWorldSpaceBounds(shape: JPH_Shape; constref transform: JPH_Matrix4x4; constref scale: JPH_Vec3;
  out min, max: JPH_Vec3); cdecl; external;
{ The innermost shape a sub shape ID leads to, with the part of the ID left
  for that shape }
function JPH_ShapeGetLeafShape(shape: JPH_Shape; subShapeID: LongWord; out remainder: LongWord): JPH_Shape; cdecl; external;
{ The material of a sub shape }
function JPH_ShapeGetMaterial(shape: JPH_Shape; subShapeID: LongWord): JPH_PhysicsMaterial; cdecl; external;
{ The normal of the face of a sub shape at a point on its surface }
procedure JPH_ShapeGetSurfaceNormal(shape: JPH_Shape; subShapeID: LongWord; constref localPosition: JPH_Vec3;
  out result: JPH_Vec3); cdecl; external;
{ The vertices of the face of a sub shape most facing along direction, for
  the shape scaled at a center of mass transform, copying up to maxCount
  into vertices and returning the number copied, at most 32 }
function JPH_ShapeGetSupportingFace(shape: JPH_Shape; subShapeID: LongWord; constref direction, scale: JPH_Vec3;
  constref transform: JPH_Matrix4x4; vertices: PJPH_Vec3; maxCount: LongWord): LongWord; cdecl; external;
{ How much of the shape, scaled at a center of mass transform, is below the
  plane where dot(normal, p) + constant = 0, for floating }
procedure JPH_ShapeGetSubmergedVolume(shape: JPH_Shape; constref transform: JPH_Matrix4x4; constref scale: JPH_Vec3;
  constref planeNormal: JPH_Vec3; planeConstant: Single; out totalVolume, submergedVolume: Single;
  out centerOfBuoyancy: JPH_Vec3); cdecl; external;
{ Cast a ray at the shape, returning true with the fraction along the ray
  and the sub shape hit }
function JPH_ShapeCastRay(shape: JPH_Shape; constref origin, direction: JPH_Vec3; out fraction: Single;
  out subShapeID: LongWord): Boolean; cdecl; external;
{ True if a point is inside the shape }
function JPH_ShapeCollidePoint(shape: JPH_Shape; constref point: JPH_Vec3): Boolean; cdecl; external;
{ A new shape which is the shape scaled, returned with a reference count of
  1, or nil if it can not be scaled that way }
function JPH_ShapeScaleShape(shape: JPH_Shape; constref scale: JPH_Vec3): JPH_Shape; cdecl; external;
{ Copy up to maxTriangles triangles of the shape, scaled, as three vertices
  each into vertices, returning the number of triangles the shape has. The
  vertices are relative to the origin of the shape, as a body places it, so
  they can be drawn with the world transform of the body. Pass nil to only
  count them. }
function JPH_ShapeGetTriangles(shape: JPH_Shape; constref scale: JPH_Vec3; vertices: PJPH_Vec3;
  maxTriangles: LongWord): LongWord; cdecl; external;

{ Collision groups

  Bodies in the same collision group, with the same group filter and group
  id, collide only when their group filter lets their sub groups collide.
  Bodies in different groups always collide. This is how bodies held by
  joints are kept from colliding with each other. }

const
  { A group or sub group which is not set, the same as cInvalidGroup and
    cInvalidSubGroup in Jolt }
  JPH_INVALID_GROUP = $FFFFFFFF;

type
  { JPH_CollisionGroup is the collision group of a body }
  JPH_CollisionGroup = record
    { The filter, which the body keeps a reference to, or nil for none }
    GroupFilter: JPH_GroupFilter;
    { The group, or JPH_INVALID_GROUP for none }
    GroupID: LongWord;
    { The sub group within the group, or JPH_INVALID_GROUP for none }
    SubGroupID: LongWord;
  end;

{ Create a group filter table for a number of sub groups, where every sub
  group collides with every other, returned with a reference count of 1 }
function JPH_GroupFilterTableCreate(subGroupCount: LongWord): JPH_GroupFilter; cdecl; external;
{ Stop or let two sub groups collide }
procedure JPH_GroupFilterTableDisableCollision(filter: JPH_GroupFilter; subGroup1, subGroup2: LongWord); cdecl; external;
procedure JPH_GroupFilterTableEnableCollision(filter: JPH_GroupFilter; subGroup1, subGroup2: LongWord); cdecl; external;
function JPH_GroupFilterTableIsCollisionEnabled(filter: JPH_GroupFilter; subGroup1, subGroup2: LongWord): Boolean; cdecl; external;
{ Add a reference to a group filter }
procedure JPH_GroupFilterAddRef(filter: JPH_GroupFilter); cdecl; external;
{ Remove a reference from a group filter, which is freed when none are left }
procedure JPH_GroupFilterRelease(filter: JPH_GroupFilter); cdecl; external;

{ Bodies }

const
  { The motion type of a body }
  JPH_MOTION_STATIC = 0;
  JPH_MOTION_KINEMATIC = 1;
  JPH_MOTION_DYNAMIC = 2;

  { The motion quality of a body, where linear cast stops fast bodies from
    passing through thin objects }
  JPH_QUALITY_DISCRETE = 0;
  JPH_QUALITY_LINEAR_CAST = 1;

  { The degrees of freedom a body may move in, the same as EAllowedDOFs in
    Jolt, combined with or }
  JPH_DOF_NONE = 0;
  JPH_DOF_TRANSLATION_X = 1;
  JPH_DOF_TRANSLATION_Y = 2;
  JPH_DOF_TRANSLATION_Z = 4;
  JPH_DOF_ROTATION_X = 8;
  JPH_DOF_ROTATION_Y = 16;
  JPH_DOF_ROTATION_Z = 32;
  JPH_DOF_ALL = 63;
  JPH_DOF_PLANE_2D = 35;

  { How the mass and inertia of a body are found, the same as
    EOverrideMassProperties in Jolt }
  JPH_OVERRIDE_CALCULATE_MASS_AND_INERTIA = 0;
  JPH_OVERRIDE_CALCULATE_INERTIA = 1;
  JPH_OVERRIDE_MASS_AND_INERTIA_PROVIDED = 2;

type
  { JPH_BodySettings describes a body to create. Fill it with
    JPH_BodySettingsInit before changing any fields. }
  JPH_BodySettings = record
    { The shape of the body, which the body keeps a reference to }
    Shape: JPH_Shape;
    { A pointer for your own use }
    UserData: Pointer;
    { The position of the body }
    Position: JPH_Vec3;
    { The rotation of the body }
    Rotation: JPH_Quat;
    { The starting velocity of the center of mass in meters per second }
    LinearVelocity: JPH_Vec3;
    { The starting angular velocity in radians per second }
    AngularVelocity: JPH_Vec3;
    { The object layer of the body }
    ObjectLayer: LongWord;
    { The JPH_MOTION type of the body }
    MotionType: LongWord;
    { The JPH_QUALITY of motion of the body }
    MotionQuality: LongWord;
    { Friction, usually from 0 to 1 }
    Friction: Single;
    { Bounciness, from 0 for none to 1 for a perfect bounce }
    Restitution: Single;
    { How quickly the velocity of the body slows }
    LinearDamping: Single;
    { How quickly the angular velocity of the body slows }
    AngularDamping: Single;
    { The amount of gravity applied to the body }
    GravityFactor: Single;
    { The mass of the body in kilograms, or 0 to compute it from the shape }
    Mass: Single;
    { A sensor detects contacts but does not collide }
    IsSensor: Boolean;
    { When true the body goes to sleep when it stops moving }
    AllowSleeping: Boolean;
    { When true a static body can later become kinematic or dynamic }
    AllowMotionChange: Boolean;
    { The collision group of the body }
    CollisionGroup: JPH_CollisionGroup;
    { The JPH_DOF degrees of freedom the body may move in }
    AllowedDOFs: LongWord;
    { When true a kinematic body collides with static and kinematic bodies }
    CollideKinematicVsNonDynamic: Boolean;
    { When true contacts with the same normal are reduced to fewer points }
    UseManifoldReduction: Boolean;
    { When true gyroscopic forces are applied, which make a spinning body
      tumble the way a real one does }
    ApplyGyroscopicForce: Boolean;
    { When true hits with the inner edges of meshes are smoothed }
    EnhancedInternalEdgeRemoval: Boolean;
    { The fastest the body may move in meters per second and turn in radians
      per second }
    MaxLinearVelocity: Single;
    MaxAngularVelocity: Single;
    { Iterations of the solver for the body, or 0 for the defaults }
    NumVelocityStepsOverride: LongWord;
    NumPositionStepsOverride: LongWord;
    { The JPH_OVERRIDE way the mass and inertia are found. When it is
      JPH_OVERRIDE_CALCULATE_MASS_AND_INERTIA and Mass is greater than 0, the
      inertia is calculated for that mass. }
    OverrideMassProperties: LongWord;
    { The inertia calculated from the shape is multiplied by this }
    InertiaMultiplier: Single;
    { The inertia used with JPH_OVERRIDE_MASS_AND_INERTIA_PROVIDED }
    Inertia: JPH_Matrix4x4;
  end;

{ Fill settings with the defaults for a dynamic body }
procedure JPH_BodySettingsInit(out settings: JPH_BodySettings); cdecl; external;
{ Create a body and add it to a system, returning nil if the system is full }
function JPH_BodyCreate(system: JPH_PhysicsSystem; constref settings: JPH_BodySettings; activate: Boolean): JPH_Body; cdecl; external;
{ Create a body without adding it to the system, as CreateBody in Jolt,
  returning nil if the system is full. It takes no part in the simulation
  until it is added with JPH_BodyAdd, but can hold a constraint, as the
  anchor a body is dragged by. }
function JPH_BodyCreateWithoutAdding(system: JPH_PhysicsSystem; constref settings: JPH_BodySettings): JPH_Body; cdecl; external;
{ Add a body to its system, or remove it, keeping the body to add again }
procedure JPH_BodyAdd(body: JPH_Body; activate: Boolean); cdecl; external;
procedure JPH_BodyRemove(body: JPH_Body); cdecl; external;
{ True if a body is in its system }
function JPH_BodyIsAdded(body: JPH_Body): Boolean; cdecl; external;
{ Remove the constraints in its system which hold a body, then remove the body
  from its system and destroy it }
procedure JPH_BodyDestroy(body: JPH_Body); cdecl; external;
{ The system the body belongs to }
function JPH_BodyGetSystem(body: JPH_Body): JPH_PhysicsSystem; cdecl; external;
{ The number Jolt uses to identify the body }
function JPH_BodyGetID(body: JPH_Body): LongWord; cdecl; external;
{ A pointer for your own use }
function JPH_BodyGetUserData(body: JPH_Body): Pointer; cdecl; external;
procedure JPH_BodySetUserData(body: JPH_Body; userData: Pointer); cdecl; external;
{ The shape of the body, which the body keeps a reference to }
function JPH_BodyGetShape(body: JPH_Body): JPH_Shape; cdecl; external;
procedure JPH_BodySetShape(body: JPH_Body; shape: JPH_Shape; updateMass, activate: Boolean); cdecl; external;
{ The JPH_MOTION type of the body }
function JPH_BodyGetMotionType(body: JPH_Body): LongWord; cdecl; external;
procedure JPH_BodySetMotionType(body: JPH_Body; motionType: LongWord; activate: Boolean); cdecl; external;
{ The object layer of the body }
function JPH_BodyGetObjectLayer(body: JPH_Body): LongWord; cdecl; external;
procedure JPH_BodySetObjectLayer(body: JPH_Body; objectLayer: LongWord); cdecl; external;
{ A sensor detects contacts but does not collide }
function JPH_BodyIsSensor(body: JPH_Body): Boolean; cdecl; external;
procedure JPH_BodySetSensor(body: JPH_Body; isSensor: Boolean); cdecl; external;
{ True if the body is awake }
function JPH_BodyIsActive(body: JPH_Body): Boolean; cdecl; external;
{ Wake the body }
procedure JPH_BodyActivate(body: JPH_Body); cdecl; external;
{ Put the body to sleep }
procedure JPH_BodyDeactivate(body: JPH_Body); cdecl; external;
{ The position of the body }
procedure JPH_BodyGetPosition(body: JPH_Body; out result: JPH_Vec3); cdecl; external;
procedure JPH_BodySetPosition(body: JPH_Body; constref position: JPH_Vec3; activate: Boolean); cdecl; external;
{ The rotation of the body }
procedure JPH_BodyGetRotation(body: JPH_Body; out result: JPH_Quat); cdecl; external;
procedure JPH_BodySetRotation(body: JPH_Body; constref rotation: JPH_Quat; activate: Boolean); cdecl; external;
{ Set the position and rotation of the body together }
procedure JPH_BodySetPositionAndRotation(body: JPH_Body; constref position: JPH_Vec3; constref rotation: JPH_Quat;
  activate: Boolean); cdecl; external;
{ The position of the center of mass of the body }
procedure JPH_BodyGetCenterOfMassPosition(body: JPH_Body; out result: JPH_Vec3); cdecl; external;
{ The position and rotation of the body as a matrix }
procedure JPH_BodyGetWorldTransform(body: JPH_Body; out result: JPH_Matrix4x4); cdecl; external;
{ The position of the center of mass and rotation of the body as a matrix }
procedure JPH_BodyGetCenterOfMassTransform(body: JPH_Body; out result: JPH_Matrix4x4); cdecl; external;
{ The velocity of the center of mass in meters per second }
procedure JPH_BodyGetLinearVelocity(body: JPH_Body; out result: JPH_Vec3); cdecl; external;
procedure JPH_BodySetLinearVelocity(body: JPH_Body; constref velocity: JPH_Vec3); cdecl; external;
{ The angular velocity in radians per second }
procedure JPH_BodyGetAngularVelocity(body: JPH_Body; out result: JPH_Vec3); cdecl; external;
procedure JPH_BodySetAngularVelocity(body: JPH_Body; constref velocity: JPH_Vec3); cdecl; external;
{ Apply a force at the center of mass or at a point in world space until the
  next step }
procedure JPH_BodyAddForce(body: JPH_Body; constref force: JPH_Vec3); cdecl; external;
procedure JPH_BodyAddForceAtPoint(body: JPH_Body; constref force, point: JPH_Vec3); cdecl; external;
{ Apply a torque until the next step }
procedure JPH_BodyAddTorque(body: JPH_Body; constref torque: JPH_Vec3); cdecl; external;
{ Change the velocity at once with an impulse at the center of mass or at a
  point in world space }
procedure JPH_BodyAddImpulse(body: JPH_Body; constref impulse: JPH_Vec3); cdecl; external;
procedure JPH_BodyAddImpulseAtPoint(body: JPH_Body; constref impulse, point: JPH_Vec3); cdecl; external;
{ Change the angular velocity at once with an angular impulse }
procedure JPH_BodyAddAngularImpulse(body: JPH_Body; constref impulse: JPH_Vec3); cdecl; external;
{ Set the velocity of a kinematic body so that it reaches a position and
  rotation in deltaTime seconds }
procedure JPH_BodyMoveKinematic(body: JPH_Body; constref position: JPH_Vec3; constref rotation: JPH_Quat;
  deltaTime: Single); cdecl; external;
{ Friction, usually from 0 to 1 }
function JPH_BodyGetFriction(body: JPH_Body): Single; cdecl; external;
procedure JPH_BodySetFriction(body: JPH_Body; friction: Single); cdecl; external;
{ Bounciness, from 0 for none to 1 for a perfect bounce }
function JPH_BodyGetRestitution(body: JPH_Body): Single; cdecl; external;
procedure JPH_BodySetRestitution(body: JPH_Body; restitution: Single); cdecl; external;
{ The amount of gravity applied to the body, which is 0 for a static body }
function JPH_BodyGetGravityFactor(body: JPH_Body): Single; cdecl; external;
procedure JPH_BodySetGravityFactor(body: JPH_Body; gravityFactor: Single); cdecl; external;
{ True if the body is static, kinematic, or dynamic }
function JPH_BodyIsStatic(body: JPH_Body): Boolean; cdecl; external;
function JPH_BodyIsKinematic(body: JPH_Body): Boolean; cdecl; external;
function JPH_BodyIsDynamic(body: JPH_Body): Boolean; cdecl; external;
{ True if the body can be made kinematic or dynamic }
function JPH_BodyCanBeKinematicOrDynamic(body: JPH_Body): Boolean; cdecl; external;
{ When true the body goes to sleep when it stops moving }
function JPH_BodyGetAllowSleeping(body: JPH_Body): Boolean; cdecl; external;
procedure JPH_BodySetAllowSleeping(body: JPH_Body; allow: Boolean); cdecl; external;
{ Start again the time the body must be still before it goes to sleep }
procedure JPH_BodyResetSleepTimer(body: JPH_Body); cdecl; external;
{ The collision group of the body }
procedure JPH_BodyGetCollisionGroup(body: JPH_Body; out result: JPH_CollisionGroup); cdecl; external;
procedure JPH_BodySetCollisionGroup(body: JPH_Body; constref group: JPH_CollisionGroup); cdecl; external;
{ When true a kinematic body collides with static and kinematic bodies }
function JPH_BodyGetCollideKinematicVsNonDynamic(body: JPH_Body): Boolean; cdecl; external;
procedure JPH_BodySetCollideKinematicVsNonDynamic(body: JPH_Body; collide: Boolean); cdecl; external;
{ When true contacts with the same normal are reduced to fewer points }
function JPH_BodyGetUseManifoldReduction(body: JPH_Body): Boolean; cdecl; external;
procedure JPH_BodySetUseManifoldReduction(body: JPH_Body; useReduction: Boolean); cdecl; external;
{ When true gyroscopic forces are applied }
function JPH_BodyGetApplyGyroscopicForce(body: JPH_Body): Boolean; cdecl; external;
procedure JPH_BodySetApplyGyroscopicForce(body: JPH_Body; apply: Boolean); cdecl; external;
{ When true hits with the inner edges of meshes are smoothed }
function JPH_BodyGetEnhancedInternalEdgeRemoval(body: JPH_Body): Boolean; cdecl; external;
procedure JPH_BodySetEnhancedInternalEdgeRemoval(body: JPH_Body; apply: Boolean); cdecl; external;
{ Set the velocities, limited to the fastest the body may move and turn }
procedure JPH_BodySetLinearVelocityClamped(body: JPH_Body; constref velocity: JPH_Vec3); cdecl; external;
procedure JPH_BodySetAngularVelocityClamped(body: JPH_Body; constref velocity: JPH_Vec3); cdecl; external;
{ The velocity of a point in world space moving with the body }
procedure JPH_BodyGetPointVelocity(body: JPH_Body; constref point: JPH_Vec3; out result: JPH_Vec3); cdecl; external;
{ The bounding box of the body in world space }
procedure JPH_BodyGetWorldSpaceBounds(body: JPH_Body; out min, max: JPH_Vec3); cdecl; external;
{ Tell the system the shape of the body changed, as when a mutable compound
  shape is changed, given its center of mass before the change }
procedure JPH_BodyNotifyShapeChanged(body: JPH_Body; constref previousCenterOfMass: JPH_Vec3;
  updateMass, activate: Boolean); cdecl; external;
{ Save the state of the body, or restore it from what was saved }
procedure JPH_BodySaveState(body: JPH_Body; recorder: JPH_StateRecorder); cdecl; external;
procedure JPH_BodyRestoreState(body: JPH_Body; recorder: JPH_StateRecorder); cdecl; external;
{ Add to the velocity, or to the velocity and the angular velocity }
procedure JPH_BodyAddLinearVelocity(body: JPH_Body; constref velocity: JPH_Vec3); cdecl; external;
procedure JPH_BodyAddLinearAndAngularVelocity(body: JPH_Body; constref velocity, angularVelocity: JPH_Vec3); cdecl; external;
{ Set the velocity and the angular velocity together }
procedure JPH_BodySetLinearAndAngularVelocity(body: JPH_Body; constref velocity, angularVelocity: JPH_Vec3); cdecl; external;
{ Set the position, rotation, and velocities together }
procedure JPH_BodySetPositionRotationAndVelocity(body: JPH_Body; constref position: JPH_Vec3; constref rotation: JPH_Quat;
  constref velocity, angularVelocity: JPH_Vec3); cdecl; external;
{ Apply a force at the center of mass and a torque until the next step }
procedure JPH_BodyAddForceAndTorque(body: JPH_Body; constref force, torque: JPH_Vec3); cdecl; external;
{ Forget the contacts cached for the body, which is needed after changing
  the body in a way which changes its contacts, such as its friction }
procedure JPH_BodyInvalidateContactCache(body: JPH_Body); cdecl; external;
{ Push the body up out of a fluid whose surface is the plane through
  surfacePosition with normal surfaceNormal, as an object floats. Buoyancy
  1 floats the body like water, and the drags slow it in the fluid. Call it
  before each step, and it returns false if the body is not in the fluid. }
function JPH_BodyApplyBuoyancyImpulse(body: JPH_Body; constref surfacePosition, surfaceNormal: JPH_Vec3;
  buoyancy, linearDrag, angularDrag: Single; constref fluidVelocity, gravity: JPH_Vec3;
  deltaTime: Single): Boolean; cdecl; external;
{ One over the inertia of the body as a matrix in world space }
procedure JPH_BodyGetWorldInverseInertia(body: JPH_Body; out result: JPH_Matrix4x4); cdecl; external;
{ The material of a sub shape of the body }
function JPH_BodyGetMaterial(body: JPH_Body; subShapeID: LongWord): JPH_PhysicsMaterial; cdecl; external;
{ The normal of the surface of a sub shape of the body at a point in world
  space }
procedure JPH_BodyGetWorldSpaceSurfaceNormal(body: JPH_Body; subShapeID: LongWord; constref position: JPH_Vec3;
  out result: JPH_Vec3); cdecl; external;

{ Motion of bodies

  These read and change the motion of kinematic and dynamic bodies. A static
  body has no motion, so for a static body the getters return 0 and the
  setters do nothing. }

{ How quickly the velocity and angular velocity of the body slow }
function JPH_BodyGetLinearDamping(body: JPH_Body): Single; cdecl; external;
procedure JPH_BodySetLinearDamping(body: JPH_Body; damping: Single); cdecl; external;
function JPH_BodyGetAngularDamping(body: JPH_Body): Single; cdecl; external;
procedure JPH_BodySetAngularDamping(body: JPH_Body; damping: Single); cdecl; external;
{ The fastest the body may move in meters per second and turn in radians per
  second }
function JPH_BodyGetMaxLinearVelocity(body: JPH_Body): Single; cdecl; external;
procedure JPH_BodySetMaxLinearVelocity(body: JPH_Body; velocity: Single); cdecl; external;
function JPH_BodyGetMaxAngularVelocity(body: JPH_Body): Single; cdecl; external;
procedure JPH_BodySetMaxAngularVelocity(body: JPH_Body; velocity: Single); cdecl; external;
{ One over the mass of the body, which is 0 for a kinematic body }
function JPH_BodyGetInverseMass(body: JPH_Body): Single; cdecl; external;
procedure JPH_BodySetInverseMass(body: JPH_Body; inverseMass: Single); cdecl; external;
{ One over the inertia of the body, as the diagonal of the inverse inertia
  and the rotation of its axes }
procedure JPH_BodyGetInverseInertia(body: JPH_Body; out diagonal: JPH_Vec3; out rotation: JPH_Quat); cdecl; external;
procedure JPH_BodySetInverseInertia(body: JPH_Body; constref diagonal: JPH_Vec3; constref rotation: JPH_Quat); cdecl; external;
{ One over the inertia of the body as a matrix in the space of the body }
procedure JPH_BodyGetLocalSpaceInverseInertia(body: JPH_Body; out result: JPH_Matrix4x4); cdecl; external;
{ Set the JPH_DOF degrees of freedom, the mass, and the inertia of the body }
procedure JPH_BodySetMassProperties(body: JPH_Body; allowedDOFs: LongWord; mass: Single;
  constref inertia: JPH_Matrix4x4); cdecl; external;
{ Change the mass of the body, scaling its inertia to match }
procedure JPH_BodyScaleToMass(body: JPH_Body; mass: Single); cdecl; external;
{ The JPH_DOF degrees of freedom the body may move in }
function JPH_BodyGetAllowedDOFs(body: JPH_Body): LongWord; cdecl; external;
{ The force and torque added since the last step }
procedure JPH_BodyGetAccumulatedForce(body: JPH_Body; out result: JPH_Vec3); cdecl; external;
procedure JPH_BodyGetAccumulatedTorque(body: JPH_Body; out result: JPH_Vec3); cdecl; external;
{ Remove the force, the torque, or the force, torque, and velocities of the
  body }
procedure JPH_BodyResetForce(body: JPH_Body); cdecl; external;
procedure JPH_BodyResetTorque(body: JPH_Body); cdecl; external;
procedure JPH_BodyResetMotion(body: JPH_Body); cdecl; external;
{ The JPH_QUALITY of motion of the body }
function JPH_BodyGetMotionQuality(body: JPH_Body): LongWord; cdecl; external;
procedure JPH_BodySetMotionQuality(body: JPH_Body; quality: LongWord); cdecl; external;
{ Iterations of the solver for the body, or 0 for the defaults }
function JPH_BodyGetNumVelocityStepsOverride(body: JPH_Body): LongWord; cdecl; external;
procedure JPH_BodySetNumVelocityStepsOverride(body: JPH_Body; count: LongWord); cdecl; external;
function JPH_BodyGetNumPositionStepsOverride(body: JPH_Body): LongWord; cdecl; external;
procedure JPH_BodySetNumPositionStepsOverride(body: JPH_Body; count: LongWord); cdecl; external;

{ Constraints

  A constraint is a joint between two bodies. Each kind has a settings
  record, filled with the defaults of Jolt by its Init procedure, and a
  Create function which makes a constraint between two bodies, returned with
  a reference count of 1. Add it to a system with
  JPH_PhysicsSystemAddConstraint to make it work, remove it with
  JPH_PhysicsSystemRemoveConstraint, and free it with JPH_ConstraintRelease.
  A constraint is in at most one system, and JPH_ConstraintGetSystem tells
  which. Adding a constraint already in a system and removing one which is
  not in the system do nothing. JPH_BodyDestroy removes the constraints in
  its system which hold the body, but a constraint which was removed and kept
  still holds a body after it is destroyed, and must not be added again.
  JPH_BodyGetFixedToWorld gives a body which never moves, to attach a body to
  the world.

  The functions of a kind of constraint may only be given a constraint of
  that kind.

  Codebot.Physics3D calls constraints joints, so JPH_HingeConstraintCreate
  is TSpace.NewJoint there, and a JPH_Constraint is held in a TJoint. }

const
  { The kind of a constraint, the same as EConstraintSubType in Jolt }
  JPH_CONSTRAINT_FIXED = 0;
  JPH_CONSTRAINT_POINT = 1;
  JPH_CONSTRAINT_HINGE = 2;
  JPH_CONSTRAINT_SLIDER = 3;
  JPH_CONSTRAINT_DISTANCE = 4;
  JPH_CONSTRAINT_CONE = 5;
  JPH_CONSTRAINT_SWING_TWIST = 6;
  JPH_CONSTRAINT_SIX_DOF = 7;
  JPH_CONSTRAINT_PATH = 8;
  JPH_CONSTRAINT_VEHICLE = 9;
  JPH_CONSTRAINT_RACK_AND_PINION = 10;
  JPH_CONSTRAINT_GEAR = 11;
  JPH_CONSTRAINT_PULLEY = 12;

  { The space the points and axes of constraint settings are given in, the
    same as EConstraintSpace in Jolt. Local positions are relative to the
    center of mass of each body. }
  JPH_SPACE_LOCAL_TO_BODY_COM = 0;
  JPH_SPACE_WORLD = 1;

  { How a spring is given, the same as ESpringMode in Jolt }
  JPH_SPRING_FREQUENCY_AND_DAMPING = 0;
  JPH_SPRING_STIFFNESS_AND_DAMPING = 1;
  JPH_SPRING_MASS_NORMALIZED_STIFFNESS_AND_DAMPING = 2;

  { What a motor drives toward, the same as EMotorState in Jolt }
  JPH_MOTOR_OFF = 0;
  JPH_MOTOR_VELOCITY = 1;
  JPH_MOTOR_POSITION = 2;
  JPH_MOTOR_POSITION_AND_VELOCITY = 3;

  { How the swing of a swing twist or six degrees of freedom constraint is
    limited, the same as ESwingType in Jolt }
  JPH_SWING_CONE = 0;
  JPH_SWING_PYRAMID = 1;

  { The axes of a six degrees of freedom constraint, the same as EAxis in
    Jolt }
  JPH_AXIS_TRANSLATION_X = 0;
  JPH_AXIS_TRANSLATION_Y = 1;
  JPH_AXIS_TRANSLATION_Z = 2;
  JPH_AXIS_ROTATION_X = 3;
  JPH_AXIS_ROTATION_Y = 4;
  JPH_AXIS_ROTATION_Z = 5;

  { How a path constraint limits the rotation of its second body, the same as
    EPathRotationConstraintType in Jolt }
  JPH_PATH_ROTATION_FREE = 0;
  JPH_PATH_ROTATION_AROUND_TANGENT = 1;
  JPH_PATH_ROTATION_AROUND_NORMAL = 2;
  JPH_PATH_ROTATION_AROUND_BINORMAL = 3;
  JPH_PATH_ROTATION_TO_PATH = 4;
  JPH_PATH_ROTATION_FULLY_CONSTRAINED = 5;

type
  { JPH_SpringSettings mirrors SpringSettings, a spring which makes a limit or
    a motor soft. A frequency of 0 makes it rigid. The frequency and the
    stiffness share their place, which is read as one or the other depending
    on the mode, as in the union of the C struct. }
  JPH_SpringSettings = record
    { The JPH_SPRING mode }
    Mode: LongWord;
    case Integer of
      { The frequency in hertz, and the damping, from 0 for none }
      0: (Frequency: Single; Damping: Single);
      { The stiffness, for the stiffness modes }
      1: (Stiffness: Single);
  end;
  { Pointer to a JPH_SpringSettings }
  PJPH_SpringSettings = ^JPH_SpringSettings;

  { JPH_MotorSettings mirrors MotorSettings, how hard a motor drives }
  JPH_MotorSettings = record
    { The spring which drives a motor toward a position }
    SpringSettings: JPH_SpringSettings;
    { The force limits of a linear motor in newtons }
    MinForceLimit: Single;
    MaxForceLimit: Single;
    { The torque limits of an angular motor in newton meters }
    MinTorqueLimit: Single;
    MaxTorqueLimit: Single;
  end;

  { JPH_ConstraintSettings mirrors ConstraintSettings, the fields every kind
    of constraint has, which start each settings record }
  JPH_ConstraintSettings = record
    { When false the constraint has no effect }
    Enabled: Boolean;
    { Constraints with a higher priority are solved last, so they win }
    ConstraintPriority: LongWord;
    { Iterations of the solver for this constraint, or 0 for the defaults }
    NumVelocityStepsOverride: LongWord;
    NumPositionStepsOverride: LongWord;
    { The size of the constraint when drawn for debugging }
    DrawConstraintSize: Single;
    { A number for your own use }
    UserData: UInt64;
  end;

  { JPH_FixedConstraintSettings glues two bodies together }
  JPH_FixedConstraintSettings = record
    Base: JPH_ConstraintSettings;
    { The JPH_SPACE of the points and axes }
    Space: LongWord;
    { When true the point between the centers of mass of the bodies is used
      and the points and axes are ignored }
    AutoDetectPoint: Boolean;
    { The point and axes on body 1 }
    Point1: JPH_Vec3;
    AxisX1: JPH_Vec3;
    AxisY1: JPH_Vec3;
    { The point and axes on body 2 }
    Point2: JPH_Vec3;
    AxisX2: JPH_Vec3;
    AxisY2: JPH_Vec3;
  end;

  { JPH_PointConstraintSettings joins two bodies at a point they turn around,
    like a ball and socket }
  JPH_PointConstraintSettings = record
    Base: JPH_ConstraintSettings;
    Space: LongWord;
    { The point on body 1 and on body 2 }
    Point1: JPH_Vec3;
    Point2: JPH_Vec3;
  end;

  { JPH_DistanceConstraintSettings keeps two points within a range of
    distances, like a rope or a stick }
  JPH_DistanceConstraintSettings = record
    Base: JPH_ConstraintSettings;
    Space: LongWord;
    { The point on body 1 and on body 2 }
    Point1: JPH_Vec3;
    Point2: JPH_Vec3;
    { The range of distances, where -1 uses the starting distance }
    MinDistance: Single;
    MaxDistance: Single;
    { A spring which makes the limits soft }
    LimitsSpringSettings: JPH_SpringSettings;
  end;

  { JPH_HingeConstraintSettings lets two bodies turn around one axis, like a
    door }
  JPH_HingeConstraintSettings = record
    Base: JPH_ConstraintSettings;
    Space: LongWord;
    { The point, the hinge axis, and an axis at a right angle to it on body 1 }
    Point1: JPH_Vec3;
    HingeAxis1: JPH_Vec3;
    NormalAxis1: JPH_Vec3;
    { The same on body 2 }
    Point2: JPH_Vec3;
    HingeAxis2: JPH_Vec3;
    NormalAxis2: JPH_Vec3;
    { The range of angles in radians, from -pi to pi }
    LimitsMin: Single;
    LimitsMax: Single;
    { A spring which makes the limits soft }
    LimitsSpringSettings: JPH_SpringSettings;
    { The torque friction applies while the motor is off }
    MaxFrictionTorque: Single;
    { How hard the motor drives }
    MotorSettings: JPH_MotorSettings;
  end;

  { JPH_SliderConstraintSettings lets two bodies slide along one axis, like a
    drawer }
  JPH_SliderConstraintSettings = record
    Base: JPH_ConstraintSettings;
    Space: LongWord;
    { When true the point between the centers of mass of the bodies is used }
    AutoDetectPoint: Boolean;
    { The point, the slider axis, and an axis at a right angle to it on
      body 1 }
    Point1: JPH_Vec3;
    SliderAxis1: JPH_Vec3;
    NormalAxis1: JPH_Vec3;
    { The same on body 2 }
    Point2: JPH_Vec3;
    SliderAxis2: JPH_Vec3;
    NormalAxis2: JPH_Vec3;
    { The range of positions along the axis in meters }
    LimitsMin: Single;
    LimitsMax: Single;
    { A spring which makes the limits soft }
    LimitsSpringSettings: JPH_SpringSettings;
    { The force friction applies while the motor is off }
    MaxFrictionForce: Single;
    { How hard the motor drives }
    MotorSettings: JPH_MotorSettings;
  end;

  { JPH_ConeConstraintSettings joins two bodies at a point and keeps the
    twist axis of body 2 within a cone around that of body 1 }
  JPH_ConeConstraintSettings = record
    Base: JPH_ConstraintSettings;
    Space: LongWord;
    { The point and twist axis on body 1 }
    Point1: JPH_Vec3;
    TwistAxis1: JPH_Vec3;
    { The point and twist axis on body 2 }
    Point2: JPH_Vec3;
    TwistAxis2: JPH_Vec3;
    { Half the angle of the cone in radians }
    HalfConeAngle: Single;
  end;

  { JPH_SwingTwistConstraintSettings joins two bodies at a point with
    separate limits on swinging and twisting, like a shoulder }
  JPH_SwingTwistConstraintSettings = record
    Base: JPH_ConstraintSettings;
    Space: LongWord;
    { The point, twist axis, and plane axis on body 1 }
    Position1: JPH_Vec3;
    TwistAxis1: JPH_Vec3;
    PlaneAxis1: JPH_Vec3;
    { The same on body 2 }
    Position2: JPH_Vec3;
    TwistAxis2: JPH_Vec3;
    PlaneAxis2: JPH_Vec3;
    { The JPH_SWING type of the swing limit }
    SwingType: LongWord;
    { Half the swing angles toward the normal and plane axes in radians }
    NormalHalfConeAngle: Single;
    PlaneHalfConeAngle: Single;
    { The range of twist angles in radians }
    TwistMinAngle: Single;
    TwistMaxAngle: Single;
    { The torque friction applies while the motors are off }
    MaxFrictionTorque: Single;
    { How hard the swing and twist motors drive }
    SwingMotorSettings: JPH_MotorSettings;
    TwistMotorSettings: JPH_MotorSettings;
  end;

  { JPH_SixDOFConstraintSettings limits each of the three translation and
    three rotation axes of body 2 against body 1, indexed by JPH_AXIS }
  JPH_SixDOFConstraintSettings = record
    Base: JPH_ConstraintSettings;
    Space: LongWord;
    { The position and axes on body 1 }
    Position1: JPH_Vec3;
    AxisX1: JPH_Vec3;
    AxisY1: JPH_Vec3;
    { The position and axes on body 2 }
    Position2: JPH_Vec3;
    AxisX2: JPH_Vec3;
    AxisY2: JPH_Vec3;
    { The force or torque friction applies on each axis }
    MaxFriction: array[0..5] of Single;
    { The JPH_SWING type of the rotation limits }
    SwingType: LongWord;
    { The limits of each axis, from -MaxSingle to MaxSingle for a free axis
      and MaxSingle to -MaxSingle for a fixed axis }
    LimitMin: array[0..5] of Single;
    LimitMax: array[0..5] of Single;
    { Springs which make the translation limits soft }
    LimitsSpringSettings: array[0..2] of JPH_SpringSettings;
    { How hard the motor of each axis drives }
    MotorSettings: array[0..5] of JPH_MotorSettings;
  end;

  { JPH_PathConstraintSettings keeps body 2 on a path fixed to body 1 }
  JPH_PathConstraintSettings = record
    Base: JPH_ConstraintSettings;
    { The path, which the constraint keeps a reference to }
    Path: JPH_PathConstraintPath;
    { The position and rotation of the path relative to body 1 }
    PathPosition: JPH_Vec3;
    PathRotation: JPH_Quat;
    { The fraction along the path body 2 starts at }
    PathFraction: Single;
    { The force friction applies while the motor is off }
    MaxFrictionForce: Single;
    { How hard the motor drives along the path }
    PositionMotorSettings: JPH_MotorSettings;
    { The JPH_PATH_ROTATION type of the rotation of body 2 }
    RotationConstraintType: LongWord;
  end;

  { JPH_GearConstraintSettings couples the rotation of two hinged bodies }
  JPH_GearConstraintSettings = record
    Base: JPH_ConstraintSettings;
    Space: LongWord;
    { The axes the two gears turn around }
    HingeAxis1: JPH_Vec3;
    HingeAxis2: JPH_Vec3;
    { How many times gear 1 turns for each turn of gear 2, which is the
      number of teeth of gear 2 over that of gear 1 }
    Ratio: Single;
  end;

  { JPH_RackAndPinionConstraintSettings couples the rotation of a pinion,
    body 1, to the sliding of a rack, body 2 }
  JPH_RackAndPinionConstraintSettings = record
    Base: JPH_ConstraintSettings;
    Space: LongWord;
    { The axis the pinion turns around and the axis the rack slides along }
    HingeAxis: JPH_Vec3;
    SliderAxis: JPH_Vec3;
    { How many radians the pinion turns for each meter the rack moves }
    Ratio: Single;
  end;

  { JPH_PulleyConstraintSettings hangs two bodies from two fixed points on
    one rope }
  JPH_PulleyConstraintSettings = record
    Base: JPH_ConstraintSettings;
    Space: LongWord;
    { Where the rope meets body 1, and the fixed point it hangs from }
    BodyPoint1: JPH_Vec3;
    FixedPoint1: JPH_Vec3;
    { The same for body 2 }
    BodyPoint2: JPH_Vec3;
    FixedPoint2: JPH_Vec3;
    { How much the rope on side 1 counts against side 2 }
    Ratio: Single;
    { The range of lengths of the rope, where -1 uses the starting length }
    MinLength: Single;
    MaxLength: Single;
  end;

{ A body which never moves, for attaching a body to the world. Only pass it
  to the Create functions of constraints. }
function JPH_BodyGetFixedToWorld: JPH_Body; cdecl; external;

{ Add a constraint to a system, which keeps its own reference to it. Nothing
  is done if the constraint is already in a system. }
procedure JPH_PhysicsSystemAddConstraint(system: JPH_PhysicsSystem; constraint: JPH_Constraint); cdecl; external;
{ Remove a constraint from a system, releasing the reference of the system.
  Nothing is done if the constraint is not in the system. }
procedure JPH_PhysicsSystemRemoveConstraint(system: JPH_PhysicsSystem; constraint: JPH_Constraint); cdecl; external;
{ Add or remove a number of constraints at once, skipping those which are
  already in a system or not in the system }
procedure JPH_PhysicsSystemAddConstraints(system: JPH_PhysicsSystem; constraints: PJPH_Constraint; count: LongWord); cdecl; external;
procedure JPH_PhysicsSystemRemoveConstraints(system: JPH_PhysicsSystem; constraints: PJPH_Constraint; count: LongWord); cdecl; external;
{ The number of constraints in a system }
function JPH_PhysicsSystemGetConstraintCount(system: JPH_PhysicsSystem): LongWord; cdecl; external;
{ Copy up to maxCount constraints of a system into constraints, returning
  the number copied, with no references added }
function JPH_PhysicsSystemGetConstraints(system: JPH_PhysicsSystem; constraints: PJPH_Constraint;
  maxCount: LongWord): LongWord; cdecl; external;

{ The system a constraint was added to, or nil if it is not in one }
function JPH_ConstraintGetSystem(constraint: JPH_Constraint): JPH_PhysicsSystem; cdecl; external;
{ Add a reference to a constraint }
procedure JPH_ConstraintAddRef(constraint: JPH_Constraint); cdecl; external;
{ Remove a reference from a constraint, which is freed when none are left }
procedure JPH_ConstraintRelease(constraint: JPH_Constraint); cdecl; external;
{ The JPH_CONSTRAINT kind of a constraint }
function JPH_ConstraintGetSubType(constraint: JPH_Constraint): LongWord; cdecl; external;
{ When false the constraint has no effect }
function JPH_ConstraintGetEnabled(constraint: JPH_Constraint): Boolean; cdecl; external;
procedure JPH_ConstraintSetEnabled(constraint: JPH_Constraint; enabled: Boolean); cdecl; external;
{ Constraints with a higher priority are solved last, so they win }
function JPH_ConstraintGetConstraintPriority(constraint: JPH_Constraint): LongWord; cdecl; external;
procedure JPH_ConstraintSetConstraintPriority(constraint: JPH_Constraint; priority: LongWord); cdecl; external;
{ Iterations of the solver for this constraint, or 0 for the defaults }
function JPH_ConstraintGetNumVelocityStepsOverride(constraint: JPH_Constraint): LongWord; cdecl; external;
procedure JPH_ConstraintSetNumVelocityStepsOverride(constraint: JPH_Constraint; count: LongWord); cdecl; external;
function JPH_ConstraintGetNumPositionStepsOverride(constraint: JPH_Constraint): LongWord; cdecl; external;
procedure JPH_ConstraintSetNumPositionStepsOverride(constraint: JPH_Constraint; count: LongWord); cdecl; external;
{ A number for your own use }
function JPH_ConstraintGetUserData(constraint: JPH_Constraint): UInt64; cdecl; external;
procedure JPH_ConstraintSetUserData(constraint: JPH_Constraint; userData: UInt64); cdecl; external;
{ The two bodies of a constraint }
function JPH_ConstraintGetBody1(constraint: JPH_Constraint): JPH_Body; cdecl; external;
function JPH_ConstraintGetBody2(constraint: JPH_Constraint): JPH_Body; cdecl; external;
{ True if the constraint is enabled and one of its bodies is awake }
function JPH_ConstraintIsActive(constraint: JPH_Constraint): Boolean; cdecl; external;
{ Each kind of constraint has GetTotalLambda functions, which give the
  impulses the constraint applied in the last step to hold its bodies, such
  as to keep its points together or within its limits, or to drive its
  motor. Dividing one by the time of the step gives the force or torque, so
  a joint can be broken when it grows too large. }
{ Tell the constraint the center of mass of one of its bodies moved by
  deltaCenterOfMass, as when the shape of the body changed }
procedure JPH_ConstraintNotifyShapeChanged(constraint: JPH_Constraint; body: JPH_Body;
  constref deltaCenterOfMass: JPH_Vec3); cdecl; external;
{ Forget the impulses of the last step, which start the solver }
procedure JPH_ConstraintResetWarmStart(constraint: JPH_Constraint); cdecl; external;

{ Each kind of constraint has a GetSettings procedure, which fills its
  settings record from a constraint. The points and axes are given relative
  to the centers of mass of the bodies, in JPH_SPACE_LOCAL_TO_BODY_COM. }

{ Fixed constraint }

procedure JPH_FixedConstraintSettingsInit(out settings: JPH_FixedConstraintSettings); cdecl; external;
function JPH_FixedConstraintCreate(constref settings: JPH_FixedConstraintSettings; body1, body2: JPH_Body): JPH_Constraint; cdecl; external;
procedure JPH_FixedConstraintGetSettings(constraint: JPH_Constraint; out result: JPH_FixedConstraintSettings); cdecl; external;
{ The impulses applied in the last step }
procedure JPH_FixedConstraintGetTotalLambdaPosition(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
procedure JPH_FixedConstraintGetTotalLambdaRotation(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;

{ Point constraint }

procedure JPH_PointConstraintSettingsInit(out settings: JPH_PointConstraintSettings); cdecl; external;
function JPH_PointConstraintCreate(constref settings: JPH_PointConstraintSettings; body1, body2: JPH_Body): JPH_Constraint; cdecl; external;
procedure JPH_PointConstraintGetSettings(constraint: JPH_Constraint; out result: JPH_PointConstraintSettings); cdecl; external;
{ The impulses applied in the last step }
procedure JPH_PointConstraintGetTotalLambdaPosition(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
{ Move the point on body 1 or body 2, given in a JPH_SPACE }
procedure JPH_PointConstraintSetPoint1(constraint: JPH_Constraint; space: LongWord; constref point: JPH_Vec3); cdecl; external;
procedure JPH_PointConstraintSetPoint2(constraint: JPH_Constraint; space: LongWord; constref point: JPH_Vec3); cdecl; external;
{ The points relative to the centers of mass of the bodies }
procedure JPH_PointConstraintGetLocalSpacePoint1(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
procedure JPH_PointConstraintGetLocalSpacePoint2(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;

{ Distance constraint }

procedure JPH_DistanceConstraintSettingsInit(out settings: JPH_DistanceConstraintSettings); cdecl; external;
function JPH_DistanceConstraintCreate(constref settings: JPH_DistanceConstraintSettings; body1, body2: JPH_Body): JPH_Constraint; cdecl; external;
procedure JPH_DistanceConstraintGetSettings(constraint: JPH_Constraint; out result: JPH_DistanceConstraintSettings); cdecl; external;
{ The impulses applied in the last step }
function JPH_DistanceConstraintGetTotalLambdaPosition(constraint: JPH_Constraint): Single; cdecl; external;
{ The range of distances }
procedure JPH_DistanceConstraintSetDistance(constraint: JPH_Constraint; minDistance, maxDistance: Single); cdecl; external;
function JPH_DistanceConstraintGetMinDistance(constraint: JPH_Constraint): Single; cdecl; external;
function JPH_DistanceConstraintGetMaxDistance(constraint: JPH_Constraint): Single; cdecl; external;
{ A spring which makes the limits soft }
procedure JPH_DistanceConstraintGetLimitsSpringSettings(constraint: JPH_Constraint; out result: JPH_SpringSettings); cdecl; external;
procedure JPH_DistanceConstraintSetLimitsSpringSettings(constraint: JPH_Constraint; constref settings: JPH_SpringSettings); cdecl; external;

{ Hinge constraint }

procedure JPH_HingeConstraintSettingsInit(out settings: JPH_HingeConstraintSettings); cdecl; external;
function JPH_HingeConstraintCreate(constref settings: JPH_HingeConstraintSettings; body1, body2: JPH_Body): JPH_Constraint; cdecl; external;
procedure JPH_HingeConstraintGetSettings(constraint: JPH_Constraint; out result: JPH_HingeConstraintSettings); cdecl; external;
{ The impulses applied in the last step }
procedure JPH_HingeConstraintGetTotalLambdaPosition(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
procedure JPH_HingeConstraintGetTotalLambdaRotation(constraint: JPH_Constraint; out result: JPH_Vec2); cdecl; external;
function JPH_HingeConstraintGetTotalLambdaRotationLimits(constraint: JPH_Constraint): Single; cdecl; external;
function JPH_HingeConstraintGetTotalLambdaMotor(constraint: JPH_Constraint): Single; cdecl; external;
{ The points and axes relative to the centers of mass of the bodies }
procedure JPH_HingeConstraintGetLocalSpacePoint1(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
procedure JPH_HingeConstraintGetLocalSpacePoint2(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
procedure JPH_HingeConstraintGetLocalSpaceHingeAxis1(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
procedure JPH_HingeConstraintGetLocalSpaceHingeAxis2(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
procedure JPH_HingeConstraintGetLocalSpaceNormalAxis1(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
procedure JPH_HingeConstraintGetLocalSpaceNormalAxis2(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
{ The angle of the hinge in radians }
function JPH_HingeConstraintGetCurrentAngle(constraint: JPH_Constraint): Single; cdecl; external;
{ The torque friction applies while the motor is off }
function JPH_HingeConstraintGetMaxFrictionTorque(constraint: JPH_Constraint): Single; cdecl; external;
procedure JPH_HingeConstraintSetMaxFrictionTorque(constraint: JPH_Constraint; frictionTorque: Single); cdecl; external;
{ How hard the motor drives }
procedure JPH_HingeConstraintGetMotorSettings(constraint: JPH_Constraint; out result: JPH_MotorSettings); cdecl; external;
procedure JPH_HingeConstraintSetMotorSettings(constraint: JPH_Constraint; constref settings: JPH_MotorSettings); cdecl; external;
{ The JPH_MOTOR state }
function JPH_HingeConstraintGetMotorState(constraint: JPH_Constraint): LongWord; cdecl; external;
procedure JPH_HingeConstraintSetMotorState(constraint: JPH_Constraint; state: LongWord); cdecl; external;
{ The angular velocity a velocity motor drives toward in radians per second }
function JPH_HingeConstraintGetTargetAngularVelocity(constraint: JPH_Constraint): Single; cdecl; external;
procedure JPH_HingeConstraintSetTargetAngularVelocity(constraint: JPH_Constraint; angularVelocity: Single); cdecl; external;
{ The angle a position motor drives toward in radians }
function JPH_HingeConstraintGetTargetAngle(constraint: JPH_Constraint): Single; cdecl; external;
procedure JPH_HingeConstraintSetTargetAngle(constraint: JPH_Constraint; angle: Single); cdecl; external;
{ The range of angles in radians }
procedure JPH_HingeConstraintSetLimits(constraint: JPH_Constraint; limitsMin, limitsMax: Single); cdecl; external;
function JPH_HingeConstraintGetLimitsMin(constraint: JPH_Constraint): Single; cdecl; external;
function JPH_HingeConstraintGetLimitsMax(constraint: JPH_Constraint): Single; cdecl; external;
function JPH_HingeConstraintHasLimits(constraint: JPH_Constraint): Boolean; cdecl; external;
{ A spring which makes the limits soft }
procedure JPH_HingeConstraintGetLimitsSpringSettings(constraint: JPH_Constraint; out result: JPH_SpringSettings); cdecl; external;
procedure JPH_HingeConstraintSetLimitsSpringSettings(constraint: JPH_Constraint; constref settings: JPH_SpringSettings); cdecl; external;

{ Slider constraint }

procedure JPH_SliderConstraintSettingsInit(out settings: JPH_SliderConstraintSettings); cdecl; external;
function JPH_SliderConstraintCreate(constref settings: JPH_SliderConstraintSettings; body1, body2: JPH_Body): JPH_Constraint; cdecl; external;
procedure JPH_SliderConstraintGetSettings(constraint: JPH_Constraint; out result: JPH_SliderConstraintSettings); cdecl; external;
{ The impulses applied in the last step }
procedure JPH_SliderConstraintGetTotalLambdaPosition(constraint: JPH_Constraint; out result: JPH_Vec2); cdecl; external;
function JPH_SliderConstraintGetTotalLambdaPositionLimits(constraint: JPH_Constraint): Single; cdecl; external;
procedure JPH_SliderConstraintGetTotalLambdaRotation(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
function JPH_SliderConstraintGetTotalLambdaMotor(constraint: JPH_Constraint): Single; cdecl; external;
{ The position along the slider axis in meters }
function JPH_SliderConstraintGetCurrentPosition(constraint: JPH_Constraint): Single; cdecl; external;
{ The force friction applies while the motor is off }
function JPH_SliderConstraintGetMaxFrictionForce(constraint: JPH_Constraint): Single; cdecl; external;
procedure JPH_SliderConstraintSetMaxFrictionForce(constraint: JPH_Constraint; frictionForce: Single); cdecl; external;
{ How hard the motor drives }
procedure JPH_SliderConstraintGetMotorSettings(constraint: JPH_Constraint; out result: JPH_MotorSettings); cdecl; external;
procedure JPH_SliderConstraintSetMotorSettings(constraint: JPH_Constraint; constref settings: JPH_MotorSettings); cdecl; external;
{ The JPH_MOTOR state }
function JPH_SliderConstraintGetMotorState(constraint: JPH_Constraint): LongWord; cdecl; external;
procedure JPH_SliderConstraintSetMotorState(constraint: JPH_Constraint; state: LongWord); cdecl; external;
{ The velocity a velocity motor drives toward in meters per second }
function JPH_SliderConstraintGetTargetVelocity(constraint: JPH_Constraint): Single; cdecl; external;
procedure JPH_SliderConstraintSetTargetVelocity(constraint: JPH_Constraint; velocity: Single); cdecl; external;
{ The position a position motor drives toward in meters }
function JPH_SliderConstraintGetTargetPosition(constraint: JPH_Constraint): Single; cdecl; external;
procedure JPH_SliderConstraintSetTargetPosition(constraint: JPH_Constraint; position: Single); cdecl; external;
{ The range of positions in meters }
procedure JPH_SliderConstraintSetLimits(constraint: JPH_Constraint; limitsMin, limitsMax: Single); cdecl; external;
function JPH_SliderConstraintGetLimitsMin(constraint: JPH_Constraint): Single; cdecl; external;
function JPH_SliderConstraintGetLimitsMax(constraint: JPH_Constraint): Single; cdecl; external;
function JPH_SliderConstraintHasLimits(constraint: JPH_Constraint): Boolean; cdecl; external;
{ A spring which makes the limits soft }
procedure JPH_SliderConstraintGetLimitsSpringSettings(constraint: JPH_Constraint; out result: JPH_SpringSettings); cdecl; external;
procedure JPH_SliderConstraintSetLimitsSpringSettings(constraint: JPH_Constraint; constref settings: JPH_SpringSettings); cdecl; external;

{ Cone constraint }

procedure JPH_ConeConstraintSettingsInit(out settings: JPH_ConeConstraintSettings); cdecl; external;
function JPH_ConeConstraintCreate(constref settings: JPH_ConeConstraintSettings; body1, body2: JPH_Body): JPH_Constraint; cdecl; external;
procedure JPH_ConeConstraintGetSettings(constraint: JPH_Constraint; out result: JPH_ConeConstraintSettings); cdecl; external;
{ The impulses applied in the last step }
procedure JPH_ConeConstraintGetTotalLambdaPosition(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
function JPH_ConeConstraintGetTotalLambdaRotation(constraint: JPH_Constraint): Single; cdecl; external;
{ Half the angle of the cone in radians }
procedure JPH_ConeConstraintSetHalfConeAngle(constraint: JPH_Constraint; halfConeAngle: Single); cdecl; external;
{ The cosine of half the angle of the cone }
function JPH_ConeConstraintGetCosHalfConeAngle(constraint: JPH_Constraint): Single; cdecl; external;

{ Swing twist constraint }

procedure JPH_SwingTwistConstraintSettingsInit(out settings: JPH_SwingTwistConstraintSettings); cdecl; external;
function JPH_SwingTwistConstraintCreate(constref settings: JPH_SwingTwistConstraintSettings; body1, body2: JPH_Body): JPH_Constraint; cdecl; external;
procedure JPH_SwingTwistConstraintGetSettings(constraint: JPH_Constraint; out result: JPH_SwingTwistConstraintSettings); cdecl; external;
{ The impulses applied in the last step }
procedure JPH_SwingTwistConstraintGetTotalLambdaPosition(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
function JPH_SwingTwistConstraintGetTotalLambdaTwist(constraint: JPH_Constraint): Single; cdecl; external;
function JPH_SwingTwistConstraintGetTotalLambdaSwingY(constraint: JPH_Constraint): Single; cdecl; external;
function JPH_SwingTwistConstraintGetTotalLambdaSwingZ(constraint: JPH_Constraint): Single; cdecl; external;
procedure JPH_SwingTwistConstraintGetTotalLambdaMotor(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
{ The positions relative to the centers of mass of the bodies }
procedure JPH_SwingTwistConstraintGetLocalSpacePosition1(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
procedure JPH_SwingTwistConstraintGetLocalSpacePosition2(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
{ Half the swing angles toward the normal and plane axes in radians }
function JPH_SwingTwistConstraintGetNormalHalfConeAngle(constraint: JPH_Constraint): Single; cdecl; external;
procedure JPH_SwingTwistConstraintSetNormalHalfConeAngle(constraint: JPH_Constraint; angle: Single); cdecl; external;
function JPH_SwingTwistConstraintGetPlaneHalfConeAngle(constraint: JPH_Constraint): Single; cdecl; external;
procedure JPH_SwingTwistConstraintSetPlaneHalfConeAngle(constraint: JPH_Constraint; angle: Single); cdecl; external;
{ The range of twist angles in radians }
function JPH_SwingTwistConstraintGetTwistMinAngle(constraint: JPH_Constraint): Single; cdecl; external;
procedure JPH_SwingTwistConstraintSetTwistMinAngle(constraint: JPH_Constraint; angle: Single); cdecl; external;
function JPH_SwingTwistConstraintGetTwistMaxAngle(constraint: JPH_Constraint): Single; cdecl; external;
procedure JPH_SwingTwistConstraintSetTwistMaxAngle(constraint: JPH_Constraint; angle: Single); cdecl; external;
{ How hard the swing and twist motors drive }
procedure JPH_SwingTwistConstraintGetSwingMotorSettings(constraint: JPH_Constraint; out result: JPH_MotorSettings); cdecl; external;
procedure JPH_SwingTwistConstraintSetSwingMotorSettings(constraint: JPH_Constraint; constref settings: JPH_MotorSettings); cdecl; external;
procedure JPH_SwingTwistConstraintGetTwistMotorSettings(constraint: JPH_Constraint; out result: JPH_MotorSettings); cdecl; external;
procedure JPH_SwingTwistConstraintSetTwistMotorSettings(constraint: JPH_Constraint; constref settings: JPH_MotorSettings); cdecl; external;
{ The torque friction applies while the motors are off }
function JPH_SwingTwistConstraintGetMaxFrictionTorque(constraint: JPH_Constraint): Single; cdecl; external;
procedure JPH_SwingTwistConstraintSetMaxFrictionTorque(constraint: JPH_Constraint; frictionTorque: Single); cdecl; external;
{ The JPH_MOTOR states of the swing and twist motors }
function JPH_SwingTwistConstraintGetSwingMotorState(constraint: JPH_Constraint): LongWord; cdecl; external;
procedure JPH_SwingTwistConstraintSetSwingMotorState(constraint: JPH_Constraint; state: LongWord); cdecl; external;
function JPH_SwingTwistConstraintGetTwistMotorState(constraint: JPH_Constraint): LongWord; cdecl; external;
procedure JPH_SwingTwistConstraintSetTwistMotorState(constraint: JPH_Constraint; state: LongWord); cdecl; external;
{ The angular velocity the motors drive toward, in constraint space or in the
  space of body 2 }
procedure JPH_SwingTwistConstraintGetTargetAngularVelocityCS(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
procedure JPH_SwingTwistConstraintSetTargetAngularVelocityCS(constraint: JPH_Constraint; constref angularVelocity: JPH_Vec3); cdecl; external;
procedure JPH_SwingTwistConstraintSetTargetAngularVelocityBS(constraint: JPH_Constraint; constref angularVelocity: JPH_Vec3); cdecl; external;
{ The orientation the motors drive toward, in constraint space or in the
  space of body 2 }
procedure JPH_SwingTwistConstraintGetTargetOrientationCS(constraint: JPH_Constraint; out result: JPH_Quat); cdecl; external;
procedure JPH_SwingTwistConstraintSetTargetOrientationCS(constraint: JPH_Constraint; constref orientation: JPH_Quat); cdecl; external;
procedure JPH_SwingTwistConstraintSetTargetOrientationBS(constraint: JPH_Constraint; constref orientation: JPH_Quat); cdecl; external;
{ The rotation of body 2 relative to body 1 in constraint space }
procedure JPH_SwingTwistConstraintGetRotationInConstraintSpace(constraint: JPH_Constraint; out result: JPH_Quat); cdecl; external;

{ Six degrees of freedom constraint }

procedure JPH_SixDOFConstraintSettingsInit(out settings: JPH_SixDOFConstraintSettings); cdecl; external;
{ Make a JPH_AXIS free, fixed, or limited to a range in the settings }
procedure JPH_SixDOFConstraintSettingsMakeFreeAxis(var settings: JPH_SixDOFConstraintSettings; axis: LongWord); cdecl; external;
procedure JPH_SixDOFConstraintSettingsMakeFixedAxis(var settings: JPH_SixDOFConstraintSettings; axis: LongWord); cdecl; external;
procedure JPH_SixDOFConstraintSettingsSetLimitedAxis(var settings: JPH_SixDOFConstraintSettings; axis: LongWord; min, max: Single); cdecl; external;
function JPH_SixDOFConstraintSettingsIsFreeAxis(constref settings: JPH_SixDOFConstraintSettings; axis: LongWord): Boolean; cdecl; external;
function JPH_SixDOFConstraintSettingsIsFixedAxis(constref settings: JPH_SixDOFConstraintSettings; axis: LongWord): Boolean; cdecl; external;
function JPH_SixDOFConstraintCreate(constref settings: JPH_SixDOFConstraintSettings; body1, body2: JPH_Body): JPH_Constraint; cdecl; external;
procedure JPH_SixDOFConstraintGetSettings(constraint: JPH_Constraint; out result: JPH_SixDOFConstraintSettings); cdecl; external;
{ The impulses applied in the last step }
procedure JPH_SixDOFConstraintGetTotalLambdaPosition(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
procedure JPH_SixDOFConstraintGetTotalLambdaRotation(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
procedure JPH_SixDOFConstraintGetTotalLambdaMotorTranslation(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
procedure JPH_SixDOFConstraintGetTotalLambdaMotorRotation(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
{ The limits of the translation and rotation axes }
procedure JPH_SixDOFConstraintSetTranslationLimits(constraint: JPH_Constraint; constref limitMin, limitMax: JPH_Vec3); cdecl; external;
procedure JPH_SixDOFConstraintSetRotationLimits(constraint: JPH_Constraint; constref limitMin, limitMax: JPH_Vec3); cdecl; external;
function JPH_SixDOFConstraintGetLimitsMin(constraint: JPH_Constraint; axis: LongWord): Single; cdecl; external;
function JPH_SixDOFConstraintGetLimitsMax(constraint: JPH_Constraint; axis: LongWord): Single; cdecl; external;
procedure JPH_SixDOFConstraintGetTranslationLimitsMin(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
procedure JPH_SixDOFConstraintGetTranslationLimitsMax(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
procedure JPH_SixDOFConstraintGetRotationLimitsMin(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
procedure JPH_SixDOFConstraintGetRotationLimitsMax(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
function JPH_SixDOFConstraintIsFixedAxis(constraint: JPH_Constraint; axis: LongWord): Boolean; cdecl; external;
function JPH_SixDOFConstraintIsFreeAxis(constraint: JPH_Constraint; axis: LongWord): Boolean; cdecl; external;
{ A spring which makes the limits of a translation axis soft }
procedure JPH_SixDOFConstraintGetLimitsSpringSettings(constraint: JPH_Constraint; axis: LongWord; out result: JPH_SpringSettings); cdecl; external;
procedure JPH_SixDOFConstraintSetLimitsSpringSettings(constraint: JPH_Constraint; axis: LongWord; constref settings: JPH_SpringSettings); cdecl; external;
{ The force or torque friction applies on an axis }
function JPH_SixDOFConstraintGetMaxFriction(constraint: JPH_Constraint; axis: LongWord): Single; cdecl; external;
procedure JPH_SixDOFConstraintSetMaxFriction(constraint: JPH_Constraint; axis: LongWord; friction: Single); cdecl; external;
{ The rotation of body 2 relative to body 1 in constraint space }
procedure JPH_SixDOFConstraintGetRotationInConstraintSpace(constraint: JPH_Constraint; out result: JPH_Quat); cdecl; external;
{ How hard the motor of an axis drives, and its JPH_MOTOR state }
procedure JPH_SixDOFConstraintGetMotorSettings(constraint: JPH_Constraint; axis: LongWord; out result: JPH_MotorSettings); cdecl; external;
procedure JPH_SixDOFConstraintSetMotorSettings(constraint: JPH_Constraint; axis: LongWord; constref settings: JPH_MotorSettings); cdecl; external;
function JPH_SixDOFConstraintGetMotorState(constraint: JPH_Constraint; axis: LongWord): LongWord; cdecl; external;
procedure JPH_SixDOFConstraintSetMotorState(constraint: JPH_Constraint; axis, state: LongWord); cdecl; external;
{ The velocity and angular velocity the motors drive toward in constraint
  space }
procedure JPH_SixDOFConstraintGetTargetVelocityCS(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
procedure JPH_SixDOFConstraintSetTargetVelocityCS(constraint: JPH_Constraint; constref velocity: JPH_Vec3); cdecl; external;
procedure JPH_SixDOFConstraintGetTargetAngularVelocityCS(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
procedure JPH_SixDOFConstraintSetTargetAngularVelocityCS(constraint: JPH_Constraint; constref angularVelocity: JPH_Vec3); cdecl; external;
{ The position and orientation the motors drive toward, in constraint space
  or, for the orientation, in the space of body 2 }
procedure JPH_SixDOFConstraintGetTargetPositionCS(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
procedure JPH_SixDOFConstraintSetTargetPositionCS(constraint: JPH_Constraint; constref position: JPH_Vec3); cdecl; external;
procedure JPH_SixDOFConstraintGetTargetOrientationCS(constraint: JPH_Constraint; out result: JPH_Quat); cdecl; external;
procedure JPH_SixDOFConstraintSetTargetOrientationCS(constraint: JPH_Constraint; constref orientation: JPH_Quat); cdecl; external;
procedure JPH_SixDOFConstraintSetTargetOrientationBS(constraint: JPH_Constraint; constref orientation: JPH_Quat); cdecl; external;

{ Paths for path constraints }

{ Create an empty Hermite spline path, returned with a reference count of 1 }
function JPH_PathConstraintPathHermiteCreate: JPH_PathConstraintPath; cdecl; external;
{ Add a point to a Hermite path with its tangent and its normal, which must
  be at a right angle to the tangent }
procedure JPH_PathConstraintPathHermiteAddPoint(path: JPH_PathConstraintPath; constref position, tangent, normal: JPH_Vec3); cdecl; external;
{ When true the end of the path joins its start }
function JPH_PathConstraintPathIsLooping(path: JPH_PathConstraintPath): Boolean; cdecl; external;
procedure JPH_PathConstraintPathSetIsLooping(path: JPH_PathConstraintPath; isLooping: Boolean); cdecl; external;
{ The largest fraction along the path }
function JPH_PathConstraintPathGetPathMaxFraction(path: JPH_PathConstraintPath): Single; cdecl; external;
{ Add a reference to a path }
procedure JPH_PathConstraintPathAddRef(path: JPH_PathConstraintPath); cdecl; external;
{ Remove a reference from a path, which is freed when none are left }
procedure JPH_PathConstraintPathRelease(path: JPH_PathConstraintPath); cdecl; external;

{ Path constraint }

procedure JPH_PathConstraintSettingsInit(out settings: JPH_PathConstraintSettings); cdecl; external;
function JPH_PathConstraintCreate(constref settings: JPH_PathConstraintSettings; body1, body2: JPH_Body): JPH_Constraint; cdecl; external;
procedure JPH_PathConstraintGetSettings(constraint: JPH_Constraint; out result: JPH_PathConstraintSettings); cdecl; external;
{ The impulses applied in the last step }
procedure JPH_PathConstraintGetTotalLambdaPosition(constraint: JPH_Constraint; out result: JPH_Vec2); cdecl; external;
function JPH_PathConstraintGetTotalLambdaPositionLimits(constraint: JPH_Constraint): Single; cdecl; external;
function JPH_PathConstraintGetTotalLambdaMotor(constraint: JPH_Constraint): Single; cdecl; external;
procedure JPH_PathConstraintGetTotalLambdaRotationHinge(constraint: JPH_Constraint; out result: JPH_Vec2); cdecl; external;
procedure JPH_PathConstraintGetTotalLambdaRotation(constraint: JPH_Constraint; out result: JPH_Vec3); cdecl; external;
{ Change the path and the fraction along it body 2 is at }
procedure JPH_PathConstraintSetPath(constraint: JPH_Constraint; path: JPH_PathConstraintPath; pathFraction: Single); cdecl; external;
function JPH_PathConstraintGetPath(constraint: JPH_Constraint): JPH_PathConstraintPath; cdecl; external;
{ The fraction along the path body 2 is at }
function JPH_PathConstraintGetPathFraction(constraint: JPH_Constraint): Single; cdecl; external;
{ The force friction applies while the motor is off }
function JPH_PathConstraintGetMaxFrictionForce(constraint: JPH_Constraint): Single; cdecl; external;
procedure JPH_PathConstraintSetMaxFrictionForce(constraint: JPH_Constraint; frictionForce: Single); cdecl; external;
{ How hard the motor drives along the path, and its JPH_MOTOR state }
procedure JPH_PathConstraintGetPositionMotorSettings(constraint: JPH_Constraint; out result: JPH_MotorSettings); cdecl; external;
procedure JPH_PathConstraintSetPositionMotorSettings(constraint: JPH_Constraint; constref settings: JPH_MotorSettings); cdecl; external;
function JPH_PathConstraintGetPositionMotorState(constraint: JPH_Constraint): LongWord; cdecl; external;
procedure JPH_PathConstraintSetPositionMotorState(constraint: JPH_Constraint; state: LongWord); cdecl; external;
{ The velocity a velocity motor drives toward in meters per second }
function JPH_PathConstraintGetTargetVelocity(constraint: JPH_Constraint): Single; cdecl; external;
procedure JPH_PathConstraintSetTargetVelocity(constraint: JPH_Constraint; velocity: Single); cdecl; external;
{ The fraction along the path a position motor drives toward }
function JPH_PathConstraintGetTargetPathFraction(constraint: JPH_Constraint): Single; cdecl; external;
procedure JPH_PathConstraintSetTargetPathFraction(constraint: JPH_Constraint; fraction: Single); cdecl; external;

{ Gear constraint }

procedure JPH_GearConstraintSettingsInit(out settings: JPH_GearConstraintSettings); cdecl; external;
{ Set the ratio from the number of teeth on each gear }
procedure JPH_GearConstraintSettingsSetRatio(var settings: JPH_GearConstraintSettings; numTeethGear1, numTeethGear2: LongInt); cdecl; external;
function JPH_GearConstraintCreate(constref settings: JPH_GearConstraintSettings; body1, body2: JPH_Body): JPH_Constraint; cdecl; external;
procedure JPH_GearConstraintGetSettings(constraint: JPH_Constraint; out result: JPH_GearConstraintSettings); cdecl; external;
{ The impulses applied in the last step }
function JPH_GearConstraintGetTotalLambda(constraint: JPH_Constraint): Single; cdecl; external;
{ Give the hinge constraints of the two gears, which stops them drifting
  apart over time }
procedure JPH_GearConstraintSetConstraints(constraint, gear1, gear2: JPH_Constraint); cdecl; external;

{ Rack and pinion constraint }

procedure JPH_RackAndPinionConstraintSettingsInit(out settings: JPH_RackAndPinionConstraintSettings); cdecl; external;
{ Set the ratio from the number of teeth and length of the rack and the
  number of teeth of the pinion }
procedure JPH_RackAndPinionConstraintSettingsSetRatio(var settings: JPH_RackAndPinionConstraintSettings;
  numTeethRack: LongInt; rackLength: Single; numTeethPinion: LongInt); cdecl; external;
function JPH_RackAndPinionConstraintCreate(constref settings: JPH_RackAndPinionConstraintSettings; body1, body2: JPH_Body): JPH_Constraint; cdecl; external;
procedure JPH_RackAndPinionConstraintGetSettings(constraint: JPH_Constraint; out result: JPH_RackAndPinionConstraintSettings); cdecl; external;
{ The impulses applied in the last step }
function JPH_RackAndPinionConstraintGetTotalLambda(constraint: JPH_Constraint): Single; cdecl; external;
{ Give the hinge constraint of the pinion and the slider constraint of the
  rack, which stops them drifting apart over time }
procedure JPH_RackAndPinionConstraintSetConstraints(constraint, pinion, rack: JPH_Constraint); cdecl; external;

{ Pulley constraint }

procedure JPH_PulleyConstraintSettingsInit(out settings: JPH_PulleyConstraintSettings); cdecl; external;
function JPH_PulleyConstraintCreate(constref settings: JPH_PulleyConstraintSettings; body1, body2: JPH_Body): JPH_Constraint; cdecl; external;
procedure JPH_PulleyConstraintGetSettings(constraint: JPH_Constraint; out result: JPH_PulleyConstraintSettings); cdecl; external;
{ The impulses applied in the last step }
function JPH_PulleyConstraintGetTotalLambdaPosition(constraint: JPH_Constraint): Single; cdecl; external;
{ The range of lengths of the rope }
procedure JPH_PulleyConstraintSetLength(constraint: JPH_Constraint; minLength, maxLength: Single); cdecl; external;
function JPH_PulleyConstraintGetMinLength(constraint: JPH_Constraint): Single; cdecl; external;
function JPH_PulleyConstraintGetMaxLength(constraint: JPH_Constraint): Single; cdecl; external;
{ The length of the rope now }
function JPH_PulleyConstraintGetCurrentLength(constraint: JPH_Constraint): Single; cdecl; external;

implementation

{ Prebuilt in the libs folder of the package for x86_64-linux }
{$if defined(linux) and defined(cpux86_64)}
  {$linklib libjolted.a}
{$else}
  {$error libjolted.a is not built for this target, run build.sh in Libraries/Codebot/C/jolt to build it}
{$endif}

{ Jolt is C++, so the C++ runtime is linked along with the C runtime. The
  math library gives the float functions and the floating point environment,
  and pthread gives the locks and threads of the worker threads, which newer
  versions of glibc keep in the C runtime itself. }

{$ifdef unix}
  {$linklib stdc++}
  {$linklib m}
  {$linklib pthread}
  {$linklib c}
{$endif}

end.
