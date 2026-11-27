(********************************************************)
(*                                                      *)
(*  Codebot Pascal Library                              *)
(*  http://cross.codebot.org                            *)
(*  Modified November 2026                              *)
(*                                                      *)
(********************************************************)

{ Codebot.Interop.QuickJS declares quickjs.h, the C API of the quickjs-ng
  JavaScript engine version 0.18.0, a fork of QuickJS by Fabrice Bellard.

  About this unit

  This unit links libquickjs.a statically, which holds quickjs-ng without
  its quickjs-libc, and a shim exporting the static inline functions of
  quickjs.h. Run build.sh in Libraries/Codebot/C/quickjs-ng to build it into
  the libs/<cpu>-<os> folder of the codebot_scripting package, which the
  package adds to the library path.

  The functions, types, and constants keep their names from quickjs.h. The
  differences are:

    A handle such as JSContext is a pointer to JSContextStruct, a record with
      no fields, so it can only be passed back to the functions of this unit
    The fields of records are in PascalCase, such as ClassName for
      class_name, while parameters keep their names from quickjs.h
    The uint64 field of JSValueUnion is Bits, the get and set fields of
      JSCFunctionListEntry are Getter and Setter, the constructor fields of
      JSCFunctionType are ConstructorFunc, ConstructorMagic, and
      ConstructorOrFunc, and the type parameter of JSPromiseHook is
      hook_type, as their C names are Pascal types or reserved words
    A C parameter that is a pointer to one value is constref when it is read,
      out when it is written, and var when it is both, while a pointer to many
      values or one that may be nil is a pointer type
    bool is Boolean, int is LongInt, size_t is NativeUInt, and a C enum is a
      LongInt with its values as constants
    Callbacks are passed to C and must be declared cdecl
    Floating point exceptions must be masked while quickjs-ng code runs,
      as it relies on IEEE arithmetic such as 0 / 0 giving NaN; this unit
      does not mask them, while the SDL application of Codebot masks them for
      the whole program
    The function types of the fields of the union JSCFunctionType, which C
      writes in place, are named types here, such as JSCFunctionGetter

  The static inline functions of quickjs.h, such as JS_NewInt32 and
  JS_IsString, are declared by their own names and call the shim, whose
  functions are named qjs_ followed by those names. The macros which read and
  make a JSValue, such as JS_VALUE_GET_TAG and JS_MKVAL, and the special
  values, such as JS_UNDEFINED, are written in Pascal from the layout of
  JSValue.

  JSValue is the struct of a 64 bit build, without NaN boxing, which is what
  quickjs.h uses on every 64 bit cpu. JSValueConst is the same type, written
  where quickjs.h writes it to mark a value which is not owned: a function
  taking a JSValue frees it, while one taking a JSValueConst does not, and a
  JSValue returned must be freed with JS_FreeValue. }
{ <include docs/codebot.interop.quickjs.txt> }
unit Codebot.Interop.QuickJS;

{$i scripting.inc}
{$packrecords c}

interface

{$ifndef cpu64}
  {$error Codebot.Interop.QuickJS declares the JSValue of 64 bit builds only}
{$endif}

{ Opaque handles }

type
  { JSRuntimeStruct is never defined, only pointed to }
  JSRuntimeStruct = record end;
  { JSRuntime is a JavaScript runtime with its own heap and garbage collector,
    used by one thread at a time }
  JSRuntime = ^JSRuntimeStruct;
  { JSContextStruct is never defined, only pointed to }
  JSContextStruct = record end;
  { JSContext is a realm of a runtime, with its own global object and
    intrinsic objects }
  JSContext = ^JSContextStruct;
  { Pointer to a JSContext }
  PJSContext = ^JSContext;
  { JSObjectStruct is never defined, only pointed to }
  JSObjectStruct = record end;
  { JSObject is an object of a runtime }
  JSObject = ^JSObjectStruct;
  { JSGCObjectHeaderStruct is never defined, only pointed to }
  JSGCObjectHeaderStruct = record end;
  { JSGCObjectHeader is the header the garbage collector keeps for an object }
  JSGCObjectHeader = ^JSGCObjectHeaderStruct;
  { JSModuleDefStruct is never defined, only pointed to }
  JSModuleDefStruct = record end;
  { JSModuleDef is a module, written in JavaScript or in C }
  JSModuleDef = ^JSModuleDefStruct;
  { JSClassID identifies a class of objects in a runtime }
  JSClassID = LongWord;
  { Pointer to a JSClassID }
  PJSClassID = ^JSClassID;
  { JSAtom is a string interned by a runtime, such as a property name }
  JSAtom = LongWord;
  { Pointer to a JSAtom, used for arrays of atoms }
  PJSAtom = ^JSAtom;
  { Pointer to a C file, used only to dump memory usage }
  PFILE = Pointer;

{ Values }

const
  { The first tag of the values with a reference count, which are all
    negative }
  JS_TAG_FIRST = -9;
  { A big integer stored in the heap }
  JS_TAG_BIG_INT = -9;
  { A symbol }
  JS_TAG_SYMBOL = -8;
  { A string }
  JS_TAG_STRING = -7;
  { A string made of joined strings, not yet flattened }
  JS_TAG_STRING_ROPE = -6;
  { A module, used internally }
  JS_TAG_MODULE = -3;
  { Compiled bytecode, used internally }
  JS_TAG_FUNCTION_BYTECODE = -2;
  { An object }
  JS_TAG_OBJECT = -1;
  { A 32 bit integer }
  JS_TAG_INT = 0;
  { A boolean }
  JS_TAG_BOOL = 1;
  { null }
  JS_TAG_NULL = 2;
  { undefined }
  JS_TAG_UNDEFINED = 3;
  { An uninitialized value, used internally }
  JS_TAG_UNINITIALIZED = 4;
  { A catch offset, used internally }
  JS_TAG_CATCH_OFFSET = 5;
  { An exception was thrown, which JS_GetException returns }
  JS_TAG_EXCEPTION = 6;
  { A big integer small enough to fit in 32 bits }
  JS_TAG_SHORT_BIG_INT = 7;
  { A 64 bit floating point number }
  JS_TAG_FLOAT64 = 8;

type
  { JSValueUnion is the payload of a JSValue, read by its tag }
  JSValueUnion = record
    case LongInt of
      { All 64 bits, written in full when an integer or boolean is made }
      0: (Bits: UInt64);
      { A number when the tag is JS_TAG_FLOAT64 }
      1: (Float64: Double);
      { The heap object of a value with a reference count }
      2: (Ptr: Pointer);
      { A big integer when the tag is JS_TAG_SHORT_BIG_INT }
      3: (ShortBigInt: LongInt);
  end;

  { JSValue is any JavaScript value, 16 bytes passed and returned in
    registers }
  JSValue = record
    { The payload of the value }
    U: JSValueUnion;
    { The kind of value, one of the JS_TAG constants }
    Tag: Int64;
  end;
  { Pointer to a JSValue, used for arrays of values }
  PJSValue = ^JSValue;
  { JSValueConst is a JSValue the function it is given to does not own }
  JSValueConst = JSValue;
  { Pointer to a JSValueConst, used for arrays of values }
  PJSValueConst = ^JSValueConst;

const
  { null }
  JS_NULL: JSValue = (U: (Bits: 0); Tag: JS_TAG_NULL);
  { undefined }
  JS_UNDEFINED: JSValue = (U: (Bits: 0); Tag: JS_TAG_UNDEFINED);
  { false }
  JS_FALSE: JSValue = (U: (Bits: 0); Tag: JS_TAG_BOOL);
  { true }
  JS_TRUE: JSValue = (U: (Bits: 1); Tag: JS_TAG_BOOL);
  { Returned by a function when an exception was thrown }
  JS_EXCEPTION: JSValue = (U: (Bits: 0); Tag: JS_TAG_EXCEPTION);
  { An uninitialized value, used internally }
  JS_UNINITIALIZED: JSValue = (U: (Bits: 0); Tag: JS_TAG_UNINITIALIZED);
  { Not a number, the quiet NaN of a 64 bit float }
  JS_NAN: JSValue = (U: (Bits: $7FF8000000000000); Tag: JS_TAG_FLOAT64);

{ The tag of a value, one of the JS_TAG constants }
function JS_VALUE_GET_TAG(v: JSValue): LongInt; inline;
{ The tag of a value, the same as JS_VALUE_GET_TAG without NaN boxing }
function JS_VALUE_GET_NORM_TAG(v: JSValue): LongInt; inline;
{ The integer of a value tagged JS_TAG_INT }
function JS_VALUE_GET_INT(v: JSValue): LongInt; inline;
{ The boolean of a value tagged JS_TAG_BOOL, 0 or 1 }
function JS_VALUE_GET_BOOL(v: JSValue): LongInt; inline;
{ The number of a value tagged JS_TAG_FLOAT64 }
function JS_VALUE_GET_FLOAT64(v: JSValue): Double; inline;
{ The integer of a value tagged JS_TAG_SHORT_BIG_INT }
function JS_VALUE_GET_SHORT_BIG_INT(v: JSValue): LongInt; inline;
{ The heap object of a value with a reference count }
function JS_VALUE_GET_PTR(v: JSValue): Pointer; inline;
{ Make a value of a tag and a 32 bit integer }
function JS_MKVAL(tag: Int64; val: LongInt): JSValue; inline;
{ Make a value of a tag and a pointer }
function JS_MKPTR(tag: Int64; ptr: Pointer): JSValue; inline;
{ Returns true if a tag is JS_TAG_FLOAT64 }
function JS_TAG_IS_FLOAT64(tag: LongInt): Boolean; inline;
{ Returns true if a value is a number which is not a number }
function JS_VALUE_IS_NAN(v: JSValue): Boolean; inline;
{ Returns true if both values are tagged JS_TAG_INT }
function JS_VALUE_IS_BOTH_INT(v1, v2: JSValue): Boolean; inline;
{ Returns true if both values are tagged JS_TAG_FLOAT64 }
function JS_VALUE_IS_BOTH_FLOAT(v1, v2: JSValue): Boolean; inline;
{ Returns true if a value has a reference count, so it must be freed }
function JS_VALUE_HAS_REF_COUNT(v: JSValue): Boolean; inline;

{ Flags }

const
  { Properties: the property can be deleted and its attributes changed }
  JS_PROP_CONFIGURABLE = 1 shl 0;
  { Properties: the value of the property can be changed }
  JS_PROP_WRITABLE = 1 shl 1;
  { Properties: the property is listed by for in and Object.keys }
  JS_PROP_ENUMERABLE = 1 shl 2;
  { Properties: configurable, writable, and enumerable }
  JS_PROP_C_W_E = JS_PROP_CONFIGURABLE or JS_PROP_WRITABLE or JS_PROP_ENUMERABLE;
  { Properties: used internally in arrays }
  JS_PROP_LENGTH = 1 shl 3;
  { Properties: the mask of the kinds of property }
  JS_PROP_TMASK = 3 shl 4;
  { Properties: a property with a value }
  JS_PROP_NORMAL = 0 shl 4;
  { Properties: a property with a getter and a setter }
  JS_PROP_GETSET = 1 shl 4;
  { Properties: used internally }
  JS_PROP_VARREF = 2 shl 4;
  { Properties: used internally }
  JS_PROP_AUTOINIT = 3 shl 4;
  { JS_DefineProperty: the shift of the flags which say which attributes are
    given }
  JS_PROP_HAS_SHIFT = 8;
  { JS_DefineProperty: configurable is given }
  JS_PROP_HAS_CONFIGURABLE = 1 shl 8;
  { JS_DefineProperty: writable is given }
  JS_PROP_HAS_WRITABLE = 1 shl 9;
  { JS_DefineProperty: enumerable is given }
  JS_PROP_HAS_ENUMERABLE = 1 shl 10;
  { JS_DefineProperty: a getter is given }
  JS_PROP_HAS_GET = 1 shl 11;
  { JS_DefineProperty: a setter is given }
  JS_PROP_HAS_SET = 1 shl 12;
  { JS_DefineProperty: a value is given }
  JS_PROP_HAS_VALUE = 1 shl 13;
  { Throw an exception rather than return false from JS_DefineProperty and
    JS_SetProperty }
  JS_PROP_THROW = 1 shl 14;
  { Throw an exception rather than return false from JS_SetProperty in strict
    mode }
  JS_PROP_THROW_STRICT = 1 shl 15;
  { Used internally }
  JS_PROP_NO_ADD = 1 shl 16;
  { Used internally }
  JS_PROP_NO_EXOTIC = 1 shl 17;
  { Used internally }
  JS_PROP_DEFINE_PROPERTY = 1 shl 18;
  { Used internally }
  JS_PROP_REFLECT_DEFINE_PROPERTY = 1 shl 19;

  { The stack size of a new runtime in bytes }
  JS_DEFAULT_STACK_SIZE = 1024 * 1024;

  { JS_Eval: global code, the default }
  JS_EVAL_TYPE_GLOBAL = 0 shl 0;
  { JS_Eval: module code }
  JS_EVAL_TYPE_MODULE = 1 shl 0;
  { JS_Eval: a direct call, used internally }
  JS_EVAL_TYPE_DIRECT = 2 shl 0;
  { JS_Eval: an indirect call, used internally }
  JS_EVAL_TYPE_INDIRECT = 3 shl 0;
  { JS_Eval: the mask of the types }
  JS_EVAL_TYPE_MASK = 3 shl 0;
  { JS_Eval: force strict mode }
  JS_EVAL_FLAG_STRICT = 1 shl 3;
  { JS_Eval: unused }
  JS_EVAL_FLAG_UNUSED = 1 shl 4;
  { JS_Eval: compile but do not run, returning a value tagged
    JS_TAG_FUNCTION_BYTECODE or JS_TAG_MODULE to run with JS_EvalFunction }
  JS_EVAL_FLAG_COMPILE_ONLY = 1 shl 5;
  { JS_Eval: leave the stack frames before this eval out of the backtraces of
    errors }
  JS_EVAL_FLAG_BACKTRACE_BARRIER = 1 shl 6;
  { JS_Eval: allow top level await in global code, returning a promise }
  JS_EVAL_FLAG_ASYNC = 1 shl 7;

  { Dumps: the final bytecode }
  JS_DUMP_BYTECODE_FINAL = $01;
  { Dumps: the bytecode of pass 2 }
  JS_DUMP_BYTECODE_PASS2 = $02;
  { Dumps: the bytecode of pass 1 }
  JS_DUMP_BYTECODE_PASS1 = $04;
  { Dumps: bytecode in hexadecimal }
  JS_DUMP_BYTECODE_HEX = $10;
  { Dumps: the line number table }
  JS_DUMP_BYTECODE_PC2LINE = $20;
  { Dumps: the stack size worked out }
  JS_DUMP_BYTECODE_STACK = $40;
  { Dumps: each bytecode run }
  JS_DUMP_BYTECODE_STEP = $80;
  { Dumps: objects read at load time }
  JS_DUMP_READ_OBJECT = $100;
  { Dumps: every object freed }
  JS_DUMP_FREE = $200;
  { Dumps: each automatic garbage collection }
  JS_DUMP_GC = $400;
  { Dumps: objects freed by the garbage collector }
  JS_DUMP_GC_FREE = $800;
  { Dumps: the steps of module resolution }
  JS_DUMP_MODULE_RESOLVE = $1000;
  { Dumps: the steps of promises }
  JS_DUMP_PROMISE = $2000;
  { Dumps: objects and strings leaked when the runtime is freed }
  JS_DUMP_LEAKS = $4000;
  { Dumps: atoms leaked when the runtime is freed }
  JS_DUMP_ATOM_LEAKS = $8000;
  { Dumps: memory usage when the runtime is freed }
  JS_DUMP_MEM = $10000;
  { Dumps: objects when the runtime is freed }
  JS_DUMP_OBJECTS = $20000;
  { Dumps: atoms when the runtime is freed }
  JS_DUMP_ATOMS = $40000;
  { Dumps: shapes when the runtime is freed }
  JS_DUMP_SHAPES = $80000;
  { Dumps: abort on leaks, for testing }
  JS_ABORT_ON_LEAKS = $10C000;

{ Callbacks }

type
  { A function written in C or Pascal which a script calls }
  JSCFunction = function(ctx: JSContext; this_val: JSValueConst; argc: LongInt;
    argv: PJSValueConst): JSValue; cdecl;
  { A JSCFunction given the magic number it was made with }
  JSCFunctionMagic = function(ctx: JSContext; this_val: JSValueConst; argc: LongInt;
    argv: PJSValueConst; magic: LongInt): JSValue; cdecl;
  { A JSCFunction given its magic number and the values it was made with }
  JSCFunctionData = function(ctx: JSContext; this_val: JSValueConst; argc: LongInt;
    argv: PJSValueConst; magic: LongInt; func_data: PJSValueConst): JSValue; cdecl;
  { A JSCFunction given its magic number and the pointer it was made with }
  JSCClosure = function(ctx: JSContext; this_val: JSValueConst; argc: LongInt;
    argv: PJSValueConst; magic: LongInt; opaque: Pointer): JSValue; cdecl;
  { Frees the pointer of a JSCClosure when its function is freed }
  JSCClosureFinalizerFunc = procedure(opaque: Pointer); cdecl;
  { Called at the very end of JS_FreeRuntime, last added first }
  JSRuntimeFinalizer = procedure(rt: JSRuntime; arg: Pointer); cdecl;
  { Marks an object for the garbage collector }
  JS_MarkFunc = procedure(rt: JSRuntime; gp: JSGCObjectHeader); cdecl;
  { Frees what an object of a class holds when the object is freed }
  JSClassFinalizer = procedure(rt: JSRuntime; val: JSValueConst); cdecl;
  { Marks the values an object of a class holds }
  JSClassGCMark = procedure(rt: JSRuntime; val: JSValueConst;
    mark_func: JS_MarkFunc); cdecl;
  { Called when an object of a class is called as a function, with flags
    JS_CALL_FLAG_CONSTRUCTOR when it is called as a constructor }
  JSClassCall = function(ctx: JSContext; func_obj: JSValueConst;
    this_val: JSValueConst; argc: LongInt; argv: PJSValueConst;
    flags: LongInt): JSValue; cdecl;
  { Manages the memory of an ArrayBuffer made outside the runtime: when size
    is 0 ptr is freed and nil returned, otherwise the block is resized to
    size bytes and returned, or nil returned if it can not be }
  JSReallocArrayBufferDataFunc = function(rt: JSRuntime; opaque: Pointer;
    ptr: Pointer; size: NativeUInt): Pointer; cdecl;
  { Called on the steps of promises, with parent_promise given only for
    JS_PROMISE_HOOK_INIT }
  JSPromiseHook = procedure(ctx: JSContext; hook_type: LongInt;
    promise: JSValueConst; parent_promise: JSValueConst; opaque: Pointer); cdecl;
  { Called when a promise is rejected with no handler, and again with
    is_handled true if a handler is added later }
  JSHostPromiseRejectionTracker = procedure(ctx: JSContext; promise: JSValueConst;
    reason: JSValueConst; is_handled: Boolean; opaque: Pointer); cdecl;
  { Called now and then while code runs, returning non zero to stop it with
    an uncatchable error }
  JSInterruptHandler = function(ctx: JSContext; opaque: Pointer): LongInt; cdecl;
  { Returns the name of a module imported by another, allocated with
    js_malloc, or nil if an exception was thrown }
  JSModuleNormalizeFunc = function(ctx: JSContext; module_base_name: PAnsiChar;
    module_name: PAnsiChar; opaque: Pointer): PAnsiChar; cdecl;
  { A JSModuleNormalizeFunc given the import attributes }
  JSModuleNormalizeFunc2 = function(ctx: JSContext; module_base_name: PAnsiChar;
    module_name: PAnsiChar; attributes: JSValueConst; opaque: Pointer): PAnsiChar; cdecl;
  { Loads a module by its name, returning nil if an exception was thrown }
  JSModuleLoaderFunc = function(ctx: JSContext; module_name: PAnsiChar;
    opaque: Pointer): JSModuleDef; cdecl;
  { Called for import() with a token which must be passed to
    JS_FinishDynamicImport, even on an error }
  JSDynamicImportFunc = procedure(ctx: JSContext; basename: PAnsiChar;
    filename: PAnsiChar; token: JSValue; attributes: JSValueConst;
    opaque: Pointer); cdecl;
  { A JSModuleLoaderFunc given the import attributes }
  JSModuleLoaderFunc2 = function(ctx: JSContext; module_name: PAnsiChar;
    opaque: Pointer; attributes: JSValueConst): JSModuleDef; cdecl;
  { Checks the import attributes, returning -1 if an exception was thrown and
    0 if they are supported }
  JSModuleCheckSupportedImportAttributes = function(ctx: JSContext;
    opaque: Pointer; attributes: JSValueConst): LongInt; cdecl;
  { A job run by JS_ExecutePendingJob }
  JSJobFunc = function(ctx: JSContext; argc: LongInt;
    argv: PJSValueConst): JSValue; cdecl;
  { Sets the exports of a C module when it is instantiated }
  JSModuleInitFunc = function(ctx: JSContext; m: JSModuleDef): LongInt; cdecl;

{ Records }

type
  { JSMallocFunctions replaces the memory allocator of a runtime }
  JSMallocFunctions = record
    { Allocate count items of size bytes, cleared to zero }
    JsCalloc: function(opaque: Pointer; count, size: NativeUInt): Pointer; cdecl;
    { Allocate size bytes }
    JsMalloc: function(opaque: Pointer; size: NativeUInt): Pointer; cdecl;
    { Free a block }
    JsFree: procedure(opaque: Pointer; ptr: Pointer); cdecl;
    { Resize a block }
    JsRealloc: function(opaque: Pointer; ptr: Pointer; size: NativeUInt): Pointer; cdecl;
    { The size usable in a block, or nil if not known }
    JsMallocUsableSize: function(ptr: Pointer): NativeUInt; cdecl;
  end;

  { JSMemoryUsage holds the memory used by a runtime, filled in by
    JS_ComputeMemoryUsage }
  JSMemoryUsage = record
    MallocSize, MallocLimit, MemoryUsedSize: Int64;
    MallocCount: Int64;
    MemoryUsedCount: Int64;
    AtomCount, AtomSize: Int64;
    StrCount, StrSize: Int64;
    ObjCount, ObjSize: Int64;
    PropCount, PropSize: Int64;
    ShapeCount, ShapeSize: Int64;
    JsFuncCount, JsFuncSize, JsFuncCodeSize: Int64;
    JsFuncPc2lineCount, JsFuncPc2lineSize: Int64;
    CFuncCount, ArrayCount: Int64;
    FastArrayCount, FastArrayElements: Int64;
    BinaryObjectCount, BinaryObjectSize: Int64;
  end;

  { JSPropertyEnum is a property of an object, listed by
    JS_GetOwnPropertyNames }
  JSPropertyEnum = record
    { Whether the property is enumerable, set only with JS_GPN_SET_ENUM }
    IsEnumerable: Boolean;
    { The name of the property }
    Atom: JSAtom;
  end;
  { Pointer to a JSPropertyEnum, used for arrays of properties }
  PJSPropertyEnum = ^JSPropertyEnum;

  { JSPropertyDescriptor describes a property, filled in by
    JS_GetOwnProperty }
  JSPropertyDescriptor = record
    { The JS_PROP flags of the property }
    Flags: LongInt;
    { The value of a normal property }
    Value: JSValue;
    { The getter of a JS_PROP_GETSET property }
    Getter: JSValue;
    { The setter of a JS_PROP_GETSET property }
    Setter: JSValue;
  end;
  { Pointer to a JSPropertyDescriptor }
  PJSPropertyDescriptor = ^JSPropertyDescriptor;

  { JSClassExoticMethods replace how the properties of the objects of a class
    are found, each returning -1 if an exception was thrown }
  JSClassExoticMethods = record
    { Returns 1 and fills in desc if not nil when the property exists, else 0 }
    GetOwnProperty: function(ctx: JSContext; desc: PJSPropertyDescriptor;
      obj: JSValueConst; prop: JSAtom): LongInt; cdecl;
    { Sets ptab to plen property names, returning 0 }
    GetOwnPropertyNames: function(ctx: JSContext; out ptab: PJSPropertyEnum;
      out plen: LongWord; obj: JSValueConst): LongInt; cdecl;
    { Returns 1 if deleted, else 0 }
    DeleteProperty: function(ctx: JSContext; obj: JSValueConst;
      prop: JSAtom): LongInt; cdecl;
    { Returns 1 if defined, else 0 }
    DefineOwnProperty: function(ctx: JSContext; this_obj: JSValueConst;
      prop: JSAtom; val: JSValueConst; getter: JSValueConst;
      setter: JSValueConst; flags: LongInt): LongInt; cdecl;
    { Returns 1 if the property exists, else 0, and may be nil }
    HasProperty: function(ctx: JSContext; obj: JSValueConst;
      atom: JSAtom): LongInt; cdecl;
    { Returns the value of a property, and may be nil }
    GetProperty: function(ctx: JSContext; obj: JSValueConst; atom: JSAtom;
      receiver: JSValueConst): JSValue; cdecl;
    { Returns 1 if set, else 0, and may be nil }
    SetProperty: function(ctx: JSContext; obj: JSValueConst; atom: JSAtom;
      value: JSValueConst; receiver: JSValueConst; flags: LongInt): LongInt; cdecl;
  end;
  { Pointer to a JSClassExoticMethods }
  PJSClassExoticMethods = ^JSClassExoticMethods;

  { JSClassDef defines a class of objects, registered by JS_NewClass }
  JSClassDef = record
    { The name of the class, ASCII only }
    ClassName: PAnsiChar;
    { Frees what an object holds, or nil }
    Finalizer: JSClassFinalizer;
    { Marks the values an object holds, or nil }
    GcMark: JSClassGCMark;
    { Makes the objects functions when not nil }
    Call: JSClassCall;
    { Replaces how properties are found when not nil }
    Exotic: PJSClassExoticMethods;
  end;

  { JSEvalOptions are the options of JS_Eval2 and JS_EvalThis2 }
  JSEvalOptions = record
    { JS_EVAL_OPTIONS_VERSION }
    Version: LongInt;
    { The JS_EVAL flags }
    EvalFlags: LongInt;
    { The file name shown in errors }
    Filename: PAnsiChar;
    { The line number of the first line }
    LineNum: LongInt;
  end;

  { JSSharedArrayBufferFunctions replace how the memory of SharedArrayBuffers
    is managed }
  JSSharedArrayBufferFunctions = record
    { Allocate size bytes }
    SabAlloc: function(opaque: Pointer; size: NativeUInt): Pointer; cdecl;
    { Free a block }
    SabFree: procedure(opaque: Pointer; ptr: Pointer); cdecl;
    { Add a reference to a block }
    SabDup: procedure(opaque: Pointer; ptr: Pointer); cdecl;
    { The pointer passed to each function }
    SabOpaque: Pointer;
  end;

  { JSSABTab holds the SharedArrayBuffers of a written or read object }
  JSSABTab = record
    { The buffers }
    Tab: PPByte;
    { The number of buffers }
    Len: NativeUInt;
  end;
  { Pointer to a JSSABTab }
  PJSSABTab = ^JSSABTab;

const
  { JSClassDef: the version of JSEvalOptions }
  JS_EVAL_OPTIONS_VERSION = 1;
  { JSClassCall: the object is called as a constructor }
  JS_CALL_FLAG_CONSTRUCTOR = 1 shl 0;
  { No class }
  JS_INVALID_CLASS_ID = 0;
  { No atom }
  JS_ATOM_NULL = 0;

{ C functions and property lists }

const
  { JSCFunctionEnum, the kinds of function made by JS_NewCFunction2 }
  JS_CFUNC_generic = 0;
  JS_CFUNC_generic_magic = 1;
  JS_CFUNC_constructor = 2;
  JS_CFUNC_constructor_magic = 3;
  JS_CFUNC_constructor_or_func = 4;
  JS_CFUNC_constructor_or_func_magic = 5;
  JS_CFUNC_f_f = 6;
  JS_CFUNC_f_f_f = 7;
  JS_CFUNC_getter = 8;
  JS_CFUNC_setter = 9;
  JS_CFUNC_getter_magic = 10;
  JS_CFUNC_setter_magic = 11;
  JS_CFUNC_iterator_next = 12;

type
  { JSCFunctionEnum is one of the JS_CFUNC constants }
  JSCFunctionEnum = LongInt;

  { The generic_magic kind of JSCFunctionType }
  JSCFunctionGenericMagic = function(ctx: JSContext; this_val: JSValueConst;
    argc: LongInt; argv: PJSValueConst; magic: LongInt): JSValue; cdecl;
  { The constructor_magic kind of JSCFunctionType }
  JSCFunctionConstructorMagic = function(ctx: JSContext; new_target: JSValueConst;
    argc: LongInt; argv: PJSValueConst; magic: LongInt): JSValue; cdecl;
  { The f_f kind of JSCFunctionType, a math function of one number }
  JSCFunctionFF = function(a: Double): Double; cdecl;
  { The f_f_f kind of JSCFunctionType, a math function of two numbers }
  JSCFunctionFFF = function(a, b: Double): Double; cdecl;
  { The getter kind of JSCFunctionType }
  JSCFunctionGetter = function(ctx: JSContext; this_val: JSValueConst): JSValue; cdecl;
  { The setter kind of JSCFunctionType }
  JSCFunctionSetter = function(ctx: JSContext; this_val: JSValueConst;
    val: JSValueConst): JSValue; cdecl;
  { The getter_magic kind of JSCFunctionType }
  JSCFunctionGetterMagic = function(ctx: JSContext; this_val: JSValueConst;
    magic: LongInt): JSValue; cdecl;
  { The setter_magic kind of JSCFunctionType }
  JSCFunctionSetterMagic = function(ctx: JSContext; this_val: JSValueConst;
    val: JSValueConst; magic: LongInt): JSValue; cdecl;
  { The iterator_next kind of JSCFunctionType }
  JSCFunctionIteratorNext = function(ctx: JSContext; this_val: JSValueConst;
    argc: LongInt; argv: PJSValueConst; out pdone: LongInt;
    magic: LongInt): JSValue; cdecl;

  { JSCFunctionType is a C function of any of the kinds of JSCFunctionEnum }
  JSCFunctionType = record
    case LongInt of
      0: (Generic: JSCFunction);
      1: (GenericMagic: JSCFunctionGenericMagic);
      2: (ConstructorFunc: JSCFunction);
      3: (ConstructorMagic: JSCFunctionConstructorMagic);
      4: (ConstructorOrFunc: JSCFunction);
      5: (FF: JSCFunctionFF);
      6: (FFF: JSCFunctionFFF);
      7: (Getter: JSCFunctionGetter);
      8: (Setter: JSCFunctionSetter);
      9: (GetterMagic: JSCFunctionGetterMagic);
      10: (SetterMagic: JSCFunctionSetterMagic);
      11: (IteratorNext: JSCFunctionIteratorNext);
  end;

  { Pointer to a JSCFunctionListEntry, used for arrays of entries }
  PJSCFunctionListEntry = ^JSCFunctionListEntry;

  { JSCFunctionListEntry is one property of a list set at once by
    JS_SetPropertyFunctionList, its kind given by DefType }
  JSCFunctionListEntry = record
    { The name of the property, ASCII or UTF-8 }
    Name: PAnsiChar;
    { The JS_PROP flags of the property }
    PropFlags: Byte;
    { The kind of entry, one of the JS_DEF constants }
    DefType: Byte;
    { The magic number of a function }
    Magic: SmallInt;
    { The payload of the entry, read by DefType }
    U: record
      case LongInt of
        { JS_DEF_CFUNC }
        0: (Func: record
          Length: Byte;
          CProto: Byte;
          CFunc: JSCFunctionType;
        end);
        { JS_DEF_CGETSET and JS_DEF_CGETSET_MAGIC }
        1: (GetSet: record
          Getter: JSCFunctionType;
          Setter: JSCFunctionType;
        end);
        { JS_DEF_ALIAS }
        2: (Alias: record
          Name: PAnsiChar;
          Base: LongInt;
        end);
        { JS_DEF_OBJECT }
        3: (PropList: record
          Tab: PJSCFunctionListEntry;
          Len: LongInt;
        end);
        { JS_DEF_PROP_STRING }
        4: (Str: PAnsiChar);
        { JS_DEF_PROP_INT32, JS_DEF_PROP_SYMBOL, and JS_DEF_PROP_BOOL }
        5: (I32: LongInt);
        { JS_DEF_PROP_INT64 }
        6: (I64: Int64);
        { JS_DEF_PROP_DOUBLE written as bits }
        7: (U64: UInt64);
        { JS_DEF_PROP_DOUBLE }
        8: (F64: Double);
    end;
  end;

const
  { JSCFunctionListEntry: a function }
  JS_DEF_CFUNC = 0;
  { JSCFunctionListEntry: a getter and setter }
  JS_DEF_CGETSET = 1;
  { JSCFunctionListEntry: a getter and setter with a magic number }
  JS_DEF_CGETSET_MAGIC = 2;
  { JSCFunctionListEntry: a string }
  JS_DEF_PROP_STRING = 3;
  { JSCFunctionListEntry: a 32 bit integer }
  JS_DEF_PROP_INT32 = 4;
  { JSCFunctionListEntry: a 64 bit integer }
  JS_DEF_PROP_INT64 = 5;
  { JSCFunctionListEntry: a number }
  JS_DEF_PROP_DOUBLE = 6;
  { JSCFunctionListEntry: undefined }
  JS_DEF_PROP_UNDEFINED = 7;
  { JSCFunctionListEntry: an object of more entries }
  JS_DEF_OBJECT = 8;
  { JSCFunctionListEntry: another name of a property }
  JS_DEF_ALIAS = 9;
  { JSCFunctionListEntry: a well known symbol }
  JS_DEF_PROP_SYMBOL = 10;
  { JSCFunctionListEntry: a boolean }
  JS_DEF_PROP_BOOL = 11;

{ Other enums and flags }

const
  { JSTypedArrayEnum, the kinds of typed array }
  JS_TYPED_ARRAY_UINT8C = 0;
  JS_TYPED_ARRAY_INT8 = 1;
  JS_TYPED_ARRAY_UINT8 = 2;
  JS_TYPED_ARRAY_INT16 = 3;
  JS_TYPED_ARRAY_UINT16 = 4;
  JS_TYPED_ARRAY_INT32 = 5;
  JS_TYPED_ARRAY_UINT32 = 6;
  JS_TYPED_ARRAY_BIG_INT64 = 7;
  JS_TYPED_ARRAY_BIG_UINT64 = 8;
  JS_TYPED_ARRAY_FLOAT16 = 9;
  JS_TYPED_ARRAY_FLOAT32 = 10;
  JS_TYPED_ARRAY_FLOAT64 = 11;

  { JSPromiseStateEnum, the states of a promise }
  JS_PROMISE_NOT_A_PROMISE = -1;
  JS_PROMISE_PENDING = 0;
  JS_PROMISE_FULFILLED = 1;
  JS_PROMISE_REJECTED = 2;

  { JSPromiseHookType, the steps a JSPromiseHook is called on }
  JS_PROMISE_HOOK_INIT = 0;
  JS_PROMISE_HOOK_BEFORE = 1;
  JS_PROMISE_HOOK_AFTER = 2;
  JS_PROMISE_HOOK_RESOLVE = 3;

  { JS_GetOwnPropertyNames: string names }
  JS_GPN_STRING_MASK = 1 shl 0;
  { JS_GetOwnPropertyNames: symbol names }
  JS_GPN_SYMBOL_MASK = 1 shl 1;
  { JS_GetOwnPropertyNames: private names }
  JS_GPN_PRIVATE_MASK = 1 shl 2;
  { JS_GetOwnPropertyNames: only the enumerable properties }
  JS_GPN_ENUM_ONLY = 1 shl 4;
  { JS_GetOwnPropertyNames: set IsEnumerable }
  JS_GPN_SET_ENUM = 1 shl 5;

  { JS_WriteObject: allow functions and modules }
  JS_WRITE_OBJ_BYTECODE = 1 shl 0;
  { JS_WriteObject: obsolete }
  JS_WRITE_OBJ_BSWAP = 0;
  { JS_WriteObject: allow SharedArrayBuffers }
  JS_WRITE_OBJ_SAB = 1 shl 2;
  { JS_WriteObject: allow references, to write any graph of objects }
  JS_WRITE_OBJ_REFERENCE = 1 shl 3;
  { JS_WriteObject: leave out the source code }
  JS_WRITE_OBJ_STRIP_SOURCE = 1 shl 4;
  { JS_WriteObject: leave out the debug information }
  JS_WRITE_OBJ_STRIP_DEBUG = 1 shl 5;

  { JS_ReadObject: allow functions and modules, only from a trusted writer }
  JS_READ_OBJ_BYTECODE = 1 shl 0;
  { JS_ReadObject: obsolete }
  JS_READ_OBJ_ROM_DATA = 0;
  { JS_ReadObject: allow SharedArrayBuffers, only from the same process }
  JS_READ_OBJ_SAB = 1 shl 2;
  { JS_ReadObject: allow references }
  JS_READ_OBJ_REFERENCE = 1 shl 3;

  { The version of quickjs.h these declarations follow }
  QJS_VERSION_MAJOR = 0;
  QJS_VERSION_MINOR = 18;
  QJS_VERSION_PATCH = 0;

type
  { JSTypedArrayEnum is one of the JS_TYPED_ARRAY constants }
  JSTypedArrayEnum = LongInt;
  { JSPromiseStateEnum is one of the JS_PROMISE constants }
  JSPromiseStateEnum = LongInt;
  { JSPromiseHookType is one of the JS_PROMISE_HOOK constants }
  JSPromiseHookType = LongInt;

{ Runtime }

{ Make a runtime }
function JS_NewRuntime: JSRuntime; cdecl; external;
{ Set the text shown about a runtime in dumps, which must outlive it }
procedure JS_SetRuntimeInfo(rt: JSRuntime; info: PAnsiChar); cdecl; external;
{ The most memory a runtime may allocate in bytes, 0 for no limit }
procedure JS_SetMemoryLimit(rt: JSRuntime; limit: NativeUInt); cdecl; external;
{ The JS_DUMP flags of a runtime, used only by debug builds }
procedure JS_SetDumpFlags(rt: JSRuntime; flags: UInt64); cdecl; external;
function JS_GetDumpFlags(rt: JSRuntime): UInt64; cdecl; external;
{ The memory allocated after which the garbage collector runs }
function JS_GetGCThreshold(rt: JSRuntime): NativeUInt; cdecl; external;
procedure JS_SetGCThreshold(rt: JSRuntime; gc_threshold: NativeUInt); cdecl; external;
{ The largest stack code may use in bytes, 0 for no check }
procedure JS_SetMaxStackSize(rt: JSRuntime; stack_size: NativeUInt); cdecl; external;
{ Update the top of the stack used to check for stack overflow, after the
  runtime is used from another thread }
procedure JS_UpdateStackTop(rt: JSRuntime); cdecl; external;
{ Make a runtime with an allocator of its own }
function JS_NewRuntime2(constref mf: JSMallocFunctions; opaque: Pointer): JSRuntime; cdecl; external;
{ Free a runtime after its contexts and values are freed }
procedure JS_FreeRuntime(rt: JSRuntime); cdecl; external;
{ A pointer for your own use }
function JS_GetRuntimeOpaque(rt: JSRuntime): Pointer; cdecl; external;
procedure JS_SetRuntimeOpaque(rt: JSRuntime; opaque: Pointer); cdecl; external;
{ Add a function called at the very end of JS_FreeRuntime }
function JS_AddRuntimeFinalizer(rt: JSRuntime; finalizer: JSRuntimeFinalizer;
  arg: Pointer): LongInt; cdecl; external;
{ Mark a value for the garbage collector, from a JSClassGCMark }
procedure JS_MarkValue(rt: JSRuntime; val: JSValueConst; mark_func: JS_MarkFunc); cdecl; external;
{ Run the garbage collector }
procedure JS_RunGC(rt: JSRuntime); cdecl; external;
{ Returns true if an object has not been freed }
function JS_IsLiveObject(rt: JSRuntime; obj: JSValueConst): Boolean; cdecl; external;

{ Context }

{ Make a context with every intrinsic object }
function JS_NewContext(rt: JSRuntime): JSContext; cdecl; external;
{ Release a reference to a context }
procedure JS_FreeContext(s: JSContext); cdecl; external;
{ Add a reference to a context }
function JS_DupContext(ctx: JSContext): JSContext; cdecl; external;
{ A pointer for your own use }
function JS_GetContextOpaque(ctx: JSContext): Pointer; cdecl; external;
procedure JS_SetContextOpaque(ctx: JSContext; opaque: Pointer); cdecl; external;
{ The runtime of a context }
function JS_GetRuntime(ctx: JSContext): JSRuntime; cdecl; external;
{ The prototype of the objects of a class, which JS_SetClassProto takes }
procedure JS_SetClassProto(ctx: JSContext; class_id: JSClassID; obj: JSValue); cdecl; external;
function JS_GetClassProto(ctx: JSContext; class_id: JSClassID): JSValue; cdecl; external;
{ The prototype of functions }
function JS_GetFunctionProto(ctx: JSContext): JSValue; cdecl; external;
{ Make a context with no intrinsic objects, which the JS_AddIntrinsic
  functions add one by one }
function JS_NewContextRaw(rt: JSRuntime): JSContext; cdecl; external;
function JS_AddIntrinsicBaseObjects(ctx: JSContext): LongInt; cdecl; external;
function JS_AddIntrinsicDate(ctx: JSContext): LongInt; cdecl; external;
function JS_AddIntrinsicEval(ctx: JSContext): LongInt; cdecl; external;
procedure JS_AddIntrinsicRegExpCompiler(ctx: JSContext); cdecl; external;
function JS_AddIntrinsicRegExp(ctx: JSContext): LongInt; cdecl; external;
function JS_AddIntrinsicJSON(ctx: JSContext): LongInt; cdecl; external;
function JS_AddIntrinsicProxy(ctx: JSContext): LongInt; cdecl; external;
function JS_AddIntrinsicMapSet(ctx: JSContext): LongInt; cdecl; external;
function JS_AddIntrinsicTypedArrays(ctx: JSContext): LongInt; cdecl; external;
function JS_AddIntrinsicPromise(ctx: JSContext): LongInt; cdecl; external;
function JS_AddIntrinsicBigInt(ctx: JSContext): LongInt; cdecl; external;
function JS_AddIntrinsicWeakRef(ctx: JSContext): LongInt; cdecl; external;
function JS_AddPerformance(ctx: JSContext): LongInt; cdecl; external;
function JS_AddIntrinsicDOMException(ctx: JSContext): LongInt; cdecl; external;
function JS_AddIntrinsicAToB(ctx: JSContext): LongInt; cdecl; external;

{ Comparing values }

{ Compare with ==, returning -1 if an exception was thrown }
function JS_IsEqual(ctx: JSContext; op1, op2: JSValueConst): LongInt; cdecl; external;
{ Compare with === }
function JS_IsStrictEqual(ctx: JSContext; op1, op2: JSValueConst): Boolean; cdecl; external;
{ Compare as Object.is }
function JS_IsSameValue(ctx: JSContext; op1, op2: JSValueConst): Boolean; cdecl; external;
{ Compare as Object.is, with +0 and -0 equal }
function JS_IsSameValueZero(ctx: JSContext; op1, op2: JSValueConst): Boolean; cdecl; external;

{ Memory }

{ Allocate memory of a runtime }
function js_calloc_rt(rt: JSRuntime; count, size: NativeUInt): Pointer; cdecl; external;
function js_malloc_rt(rt: JSRuntime; size: NativeUInt): Pointer; cdecl; external;
procedure js_free_rt(rt: JSRuntime; ptr: Pointer); cdecl; external;
function js_realloc_rt(rt: JSRuntime; ptr: Pointer; size: NativeUInt): Pointer; cdecl; external;
function js_malloc_usable_size_rt(rt: JSRuntime; ptr: Pointer): NativeUInt; cdecl; external;
function js_mallocz_rt(rt: JSRuntime; size: NativeUInt): Pointer; cdecl; external;
{ Allocate memory of the runtime of a context, throwing an exception when out
  of memory }
function js_calloc(ctx: JSContext; count, size: NativeUInt): Pointer; cdecl; external;
function js_malloc(ctx: JSContext; size: NativeUInt): Pointer; cdecl; external;
procedure js_free(ctx: JSContext; ptr: Pointer); cdecl; external;
function js_realloc(ctx: JSContext; ptr: Pointer; size: NativeUInt): Pointer; cdecl; external;
function js_malloc_usable_size(ctx: JSContext; ptr: Pointer): NativeUInt; cdecl; external;
function js_mallocz(ctx: JSContext; size: NativeUInt): Pointer; cdecl; external;
function js_strdup(ctx: JSContext; str: PAnsiChar): PAnsiChar; cdecl; external;
function js_strndup(ctx: JSContext; s: PAnsiChar; n: NativeUInt): PAnsiChar; cdecl; external;
{ Fill in the memory used by a runtime }
procedure JS_ComputeMemoryUsage(rt: JSRuntime; out s: JSMemoryUsage); cdecl; external;
{ Write the memory used by a runtime to a C file }
procedure JS_DumpMemoryUsage(fp: PFILE; constref s: JSMemoryUsage; rt: JSRuntime); cdecl; external;

{ Atoms }

{ Make an atom of a string, which JS_FreeAtom frees }
function JS_NewAtomLen(ctx: JSContext; str: PAnsiChar; len: NativeUInt): JSAtom; cdecl; external;
function JS_NewAtom(ctx: JSContext; str: PAnsiChar): JSAtom; cdecl; external;
function JS_NewAtomUInt32(ctx: JSContext; n: LongWord): JSAtom; cdecl; external;
{ Add a reference to an atom }
function JS_DupAtom(ctx: JSContext; v: JSAtom): JSAtom; cdecl; external;
function JS_DupAtomRT(rt: JSRuntime; v: JSAtom): JSAtom; cdecl; external;
{ Release a reference to an atom }
procedure JS_FreeAtom(ctx: JSContext; v: JSAtom); cdecl; external;
procedure JS_FreeAtomRT(rt: JSRuntime; v: JSAtom); cdecl; external;
{ The value of an atom, a string or a symbol }
function JS_AtomToValue(ctx: JSContext; atom: JSAtom): JSValue; cdecl; external;
{ The string of an atom }
function JS_AtomToString(ctx: JSContext; atom: JSAtom): JSValue; cdecl; external;
{ The UTF-8 text of an atom, which JS_FreeCString frees, with its length in
  plen if not nil }
function JS_AtomToCStringLen(ctx: JSContext; plen: PNativeUInt; atom: JSAtom): PAnsiChar; cdecl; external;
function JS_AtomToCString(ctx: JSContext; atom: JSAtom): PAnsiChar; cdecl; external name 'qjs_JS_AtomToCString';
{ Make an atom of a value }
function JS_ValueToAtom(ctx: JSContext; val: JSValueConst): JSAtom; cdecl; external;

{ Classes }

{ Allocate a class id in pclass_id if it is 0, returning it }
function JS_NewClassID(rt: JSRuntime; var pclass_id: JSClassID): JSClassID; cdecl; external;
{ The class of an object, or JS_INVALID_CLASS_ID if it is not one }
function JS_GetClassID(v: JSValueConst): JSClassID; cdecl; external;
{ Register a class }
function JS_NewClass(rt: JSRuntime; class_id: JSClassID; constref class_def: JSClassDef): LongInt; cdecl; external;
{ Returns true if a class is registered }
function JS_IsRegisteredClass(rt: JSRuntime; class_id: JSClassID): Boolean; cdecl; external;
{ The name of a class, which JS_FreeAtom frees, or JS_ATOM_NULL }
function JS_GetClassName(rt: JSRuntime; class_id: JSClassID): JSAtom; cdecl; external;

{ Making values }

function JS_NewBool(ctx: JSContext; val: Boolean): JSValue; cdecl; external name 'qjs_JS_NewBool';
function JS_NewInt32(ctx: JSContext; val: LongInt): JSValue; cdecl; external name 'qjs_JS_NewInt32';
function JS_NewFloat64(ctx: JSContext; val: Double): JSValue; cdecl; external name 'qjs_JS_NewFloat64';
function JS_NewCatchOffset(ctx: JSContext; val: LongInt): JSValue; cdecl; external name 'qjs_JS_NewCatchOffset';
{ An integer, or a number when it does not fit in 32 bits }
function JS_NewInt64(ctx: JSContext; val: Int64): JSValue; cdecl; external name 'qjs_JS_NewInt64';
function JS_NewUint32(ctx: JSContext; val: LongWord): JSValue; cdecl; external name 'qjs_JS_NewUint32';
function JS_NewUint64(ctx: JSContext; val: UInt64): JSValue; cdecl; external name 'qjs_JS_NewUint64';
{ A number, an integer when it is a whole number which fits in 32 bits }
function JS_NewNumber(ctx: JSContext; d: Double): JSValue; cdecl; external;
{ A big integer }
function JS_NewBigInt64(ctx: JSContext; v: Int64): JSValue; cdecl; external;
function JS_NewBigUint64(ctx: JSContext; v: UInt64): JSValue; cdecl; external;

{ Testing values }

function JS_IsNumber(v: JSValueConst): Boolean; cdecl; external name 'qjs_JS_IsNumber';
function JS_IsBigInt(v: JSValueConst): Boolean; cdecl; external name 'qjs_JS_IsBigInt';
function JS_IsBool(v: JSValueConst): Boolean; cdecl; external name 'qjs_JS_IsBool';
function JS_IsNull(v: JSValueConst): Boolean; cdecl; external name 'qjs_JS_IsNull';
function JS_IsUndefined(v: JSValueConst): Boolean; cdecl; external name 'qjs_JS_IsUndefined';
function JS_IsException(v: JSValueConst): Boolean; cdecl; external name 'qjs_JS_IsException';
function JS_IsUninitialized(v: JSValueConst): Boolean; cdecl; external name 'qjs_JS_IsUninitialized';
function JS_IsString(v: JSValueConst): Boolean; cdecl; external name 'qjs_JS_IsString';
function JS_IsSymbol(v: JSValueConst): Boolean; cdecl; external name 'qjs_JS_IsSymbol';
function JS_IsObject(v: JSValueConst): Boolean; cdecl; external name 'qjs_JS_IsObject';
function JS_IsModule(v: JSValueConst): Boolean; cdecl; external name 'qjs_JS_IsModule';

{ Exceptions }

{ Throw a value, which it takes, returning JS_EXCEPTION }
function JS_Throw(ctx: JSContext; obj: JSValue): JSValue; cdecl; external;
{ Take the exception thrown, leaving none }
function JS_GetException(ctx: JSContext): JSValue; cdecl; external;
{ Returns true if an exception is thrown }
function JS_HasException(ctx: JSContext): Boolean; cdecl; external;
{ Returns true if a value is an Error }
function JS_IsError(val: JSValueConst): Boolean; cdecl; external;
{ Returns true if a value is an error scripts can not catch, such as the one
  of an interrupt }
function JS_IsUncatchableError(val: JSValueConst): Boolean; cdecl; external;
procedure JS_SetUncatchableError(ctx: JSContext; val: JSValueConst); cdecl; external;
procedure JS_ClearUncatchableError(ctx: JSContext; val: JSValueConst); cdecl; external;
{ Make the exception thrown catchable again }
procedure JS_ResetUncatchableError(ctx: JSContext); cdecl; external;
{ Make an Error }
function JS_NewError(ctx: JSContext): JSValue; cdecl; external;
{ Make an error with a message formatted as printf does }
function JS_NewInternalError(ctx: JSContext; fmt: PAnsiChar): JSValue; cdecl; varargs; external;
function JS_NewPlainError(ctx: JSContext; fmt: PAnsiChar): JSValue; cdecl; varargs; external;
function JS_NewRangeError(ctx: JSContext; fmt: PAnsiChar): JSValue; cdecl; varargs; external;
function JS_NewReferenceError(ctx: JSContext; fmt: PAnsiChar): JSValue; cdecl; varargs; external;
function JS_NewSyntaxError(ctx: JSContext; fmt: PAnsiChar): JSValue; cdecl; varargs; external;
function JS_NewTypeError(ctx: JSContext; fmt: PAnsiChar): JSValue; cdecl; varargs; external;
{ Throw an error with a message formatted as printf does, returning
  JS_EXCEPTION. An InternalError can not be caught by scripts. }
function JS_ThrowInternalError(ctx: JSContext; fmt: PAnsiChar): JSValue; cdecl; varargs; external;
function JS_ThrowPlainError(ctx: JSContext; fmt: PAnsiChar): JSValue; cdecl; varargs; external;
function JS_ThrowRangeError(ctx: JSContext; fmt: PAnsiChar): JSValue; cdecl; varargs; external;
function JS_ThrowReferenceError(ctx: JSContext; fmt: PAnsiChar): JSValue; cdecl; varargs; external;
function JS_ThrowSyntaxError(ctx: JSContext; fmt: PAnsiChar): JSValue; cdecl; varargs; external;
function JS_ThrowTypeError(ctx: JSContext; fmt: PAnsiChar): JSValue; cdecl; varargs; external;
function JS_ThrowDOMException(ctx: JSContext; name: PAnsiChar; fmt: PAnsiChar): JSValue; cdecl; varargs; external;
function JS_ThrowOutOfMemory(ctx: JSContext): JSValue; cdecl; external;

{ Owning values }

{ Release a reference to a value }
procedure JS_FreeValue(ctx: JSContext; v: JSValue); cdecl; external;
procedure JS_FreeValueRT(rt: JSRuntime; v: JSValue); cdecl; external;
{ Add a reference to a value, returning it }
function JS_DupValue(ctx: JSContext; v: JSValueConst): JSValue; cdecl; external;
function JS_DupValueRT(rt: JSRuntime; v: JSValueConst): JSValue; cdecl; external;

{ Converting values }

{ Convert to a boolean, returning -1 if an exception was thrown }
function JS_ToBool(ctx: JSContext; val: JSValueConst): LongInt; cdecl; external;
function JS_ToBoolean(ctx: JSContext; val: JSValueConst): JSValue; cdecl; external name 'qjs_JS_ToBoolean';
{ Convert to a number }
function JS_ToNumber(ctx: JSContext; val: JSValueConst): JSValue; cdecl; external;
{ Convert to an integer in pres, returning -1 if an exception was thrown }
function JS_ToInt32(ctx: JSContext; out pres: LongInt; val: JSValueConst): LongInt; cdecl; external;
function JS_ToUint32(ctx: JSContext; out pres: LongWord; val: JSValueConst): LongInt; cdecl; external name 'qjs_JS_ToUint32';
function JS_ToInt64(ctx: JSContext; out pres: Int64; val: JSValueConst): LongInt; cdecl; external;
function JS_ToIndex(ctx: JSContext; out plen: UInt64; val: JSValueConst): LongInt; cdecl; external;
function JS_ToFloat64(ctx: JSContext; out pres: Double; val: JSValueConst): LongInt; cdecl; external;
{ Convert a big integer, throwing an exception if val is a number }
function JS_ToBigInt64(ctx: JSContext; out pres: Int64; val: JSValueConst): LongInt; cdecl; external;
function JS_ToBigUint64(ctx: JSContext; out pres: UInt64; val: JSValueConst): LongInt; cdecl; external;
{ JS_ToInt64 which also takes big integers }
function JS_ToInt64Ext(ctx: JSContext; out pres: Int64; val: JSValueConst): LongInt; cdecl; external;

{ Strings }

{ Make a string of UTF-8 text }
function JS_NewStringLen(ctx: JSContext; str1: PAnsiChar; len1: NativeUInt): JSValue; cdecl; external;
function JS_NewString(ctx: JSContext; str: PAnsiChar): JSValue; cdecl; external name 'qjs_JS_NewString';
{ Make a string of UTF-16 text, copied and not checked }
function JS_NewStringUTF16(ctx: JSContext; buf: PWord; len: NativeUInt): JSValue; cdecl; external;
{ Make a string which is also an atom }
function JS_NewAtomString(ctx: JSContext; str: PAnsiChar): JSValue; cdecl; external;
{ Convert to a string }
function JS_ToString(ctx: JSContext; val: JSValueConst): JSValue; cdecl; external;
{ Convert to a string or a symbol }
function JS_ToPropertyKey(ctx: JSContext; val: JSValueConst): JSValue; cdecl; external;
{ The UTF-8 text of a value converted to a string, which JS_FreeCString
  frees, with its length in plen if not nil, or nil if an exception was
  thrown }
function JS_ToCStringLen2(ctx: JSContext; plen: PNativeUInt; val1: JSValueConst; cesu8: Boolean): PAnsiChar; cdecl; external;
function JS_ToCStringLen(ctx: JSContext; plen: PNativeUInt; val1: JSValueConst): PAnsiChar; cdecl; external name 'qjs_JS_ToCStringLen';
function JS_ToCString(ctx: JSContext; val1: JSValueConst): PAnsiChar; cdecl; external name 'qjs_JS_ToCString';
{ The UTF-16 text of a value converted to a string, not ended by a zero,
  which JS_FreeCStringUTF16 frees, with its length in 16 bit units in plen if
  not nil }
function JS_ToCStringLenUTF16(ctx: JSContext; plen: PNativeUInt; val1: JSValueConst): PWord; cdecl; external;
function JS_ToCStringUTF16(ctx: JSContext; val1: JSValueConst): PWord; cdecl; external name 'qjs_JS_ToCStringUTF16';
{ Free text returned by the functions above }
procedure JS_FreeCString(ctx: JSContext; ptr: PAnsiChar); cdecl; external;
procedure JS_FreeCStringRT(rt: JSRuntime; ptr: PAnsiChar); cdecl; external;
procedure JS_FreeCStringUTF16(ctx: JSContext; ptr: PWord); cdecl; external;
procedure JS_FreeCStringRT_UTF16(rt: JSRuntime; ptr: PWord); cdecl; external;

{ Objects }

{ Make an object of a class with a prototype }
function JS_NewObjectProtoClass(ctx: JSContext; proto: JSValueConst; class_id: JSClassID): JSValue; cdecl; external;
{ Make an object of a class }
function JS_NewObjectClass(ctx: JSContext; class_id: JSClassID): JSValue; cdecl; external;
{ Make an object with a prototype }
function JS_NewObjectProto(ctx: JSContext; proto: JSValueConst): JSValue; cdecl; external;
{ Make an empty object }
function JS_NewObject(ctx: JSContext): JSValue; cdecl; external;
{ Make an object of count properties, taking the values }
function JS_NewObjectFrom(ctx: JSContext; count: LongInt; props: PJSAtom; values: PJSValue): JSValue; cdecl; external;
function JS_NewObjectFromStr(ctx: JSContext; count: LongInt; props: PPAnsiChar; values: PJSValue): JSValue; cdecl; external;
{ Convert to an object }
function JS_ToObject(ctx: JSContext; val: JSValueConst): JSValue; cdecl; external;
{ The string of Object.prototype.toString }
function JS_ToObjectString(ctx: JSContext; val: JSValueConst): JSValue; cdecl; external;
{ Tests of the kind of object }
function JS_IsFunction(ctx: JSContext; val: JSValueConst): Boolean; cdecl; external;
function JS_IsAsyncFunction(val: JSValueConst): Boolean; cdecl; external;
function JS_IsConstructor(ctx: JSContext; val: JSValueConst): Boolean; cdecl; external;
{ Set whether a function may be called as a constructor }
function JS_SetConstructorBit(ctx: JSContext; func_obj: JSValueConst; val: Boolean): Boolean; cdecl; external;
function JS_IsRegExp(val: JSValueConst): Boolean; cdecl; external;
function JS_IsMap(val: JSValueConst): Boolean; cdecl; external;
function JS_IsSet(val: JSValueConst): Boolean; cdecl; external;
function JS_IsWeakRef(val: JSValueConst): Boolean; cdecl; external;
function JS_IsWeakSet(val: JSValueConst): Boolean; cdecl; external;
function JS_IsWeakMap(val: JSValueConst): Boolean; cdecl; external;
function JS_IsDataView(val: JSValueConst): Boolean; cdecl; external;
{ Make an empty array }
function JS_NewArray(ctx: JSContext): JSValue; cdecl; external;
{ Make an array of count values, taking them }
function JS_NewArrayFrom(ctx: JSContext; count: LongInt; values: PJSValue): JSValue; cdecl; external;
{ Returns true if a value is an array, not looking through proxies }
function JS_IsArray(val: JSValueConst): Boolean; cdecl; external;
{ Proxies }
function JS_IsProxy(val: JSValueConst): Boolean; cdecl; external;
function JS_GetProxyTarget(ctx: JSContext; proxy: JSValueConst): JSValue; cdecl; external;
function JS_GetProxyHandler(ctx: JSContext; proxy: JSValueConst): JSValue; cdecl; external;
function JS_NewProxy(ctx: JSContext; target: JSValueConst; handler: JSValueConst): JSValue; cdecl; external;
{ Make a Date of milliseconds since 1970 }
function JS_NewDate(ctx: JSContext; epoch_ms: Double): JSValue; cdecl; external;
function JS_IsDate(v: JSValueConst): Boolean; cdecl; external;

{ Properties }

{ Get a property }
function JS_GetProperty(ctx: JSContext; this_obj: JSValueConst; prop: JSAtom): JSValue; cdecl; external;
function JS_GetPropertyUint32(ctx: JSContext; this_obj: JSValueConst; idx: LongWord): JSValue; cdecl; external;
function JS_GetPropertyInt64(ctx: JSContext; this_obj: JSValueConst; idx: Int64): JSValue; cdecl; external;
function JS_GetPropertyStr(ctx: JSContext; this_obj: JSValueConst; prop: PAnsiChar): JSValue; cdecl; external;
{ Get a property named by a value, which it takes }
function JS_GetPropertyValue(ctx: JSContext; this_obj: JSValueConst; prop: JSValue): JSValue; cdecl; external;
{ Set a property, taking the value, returning -1 if an exception was thrown }
function JS_SetProperty(ctx: JSContext; this_obj: JSValueConst; prop: JSAtom; val: JSValue): LongInt; cdecl; external;
function JS_SetPropertyUint32(ctx: JSContext; this_obj: JSValueConst; idx: LongWord; val: JSValue): LongInt; cdecl; external;
function JS_SetPropertyInt64(ctx: JSContext; this_obj: JSValueConst; idx: Int64; val: JSValue): LongInt; cdecl; external;
function JS_SetPropertyStr(ctx: JSContext; this_obj: JSValueConst; prop: PAnsiChar; val: JSValue): LongInt; cdecl; external;
{ Set a property named by a value with JS_PROP flags, taking both }
function JS_SetPropertyValue(ctx: JSContext; this_obj: JSValueConst; prop: JSValue; val: JSValue; flags: LongInt): LongInt; cdecl; external;
{ Returns 1 if an object has a property, 0 if not, or -1 if an exception
  was thrown }
function JS_HasProperty(ctx: JSContext; this_obj: JSValueConst; prop: JSAtom): LongInt; cdecl; external;
function JS_IsExtensible(ctx: JSContext; obj: JSValueConst): LongInt; cdecl; external;
function JS_PreventExtensions(ctx: JSContext; obj: JSValueConst): LongInt; cdecl; external;
function JS_DeleteProperty(ctx: JSContext; obj: JSValueConst; prop: JSAtom; flags: LongInt): LongInt; cdecl; external;
{ The prototype of an object }
function JS_SetPrototype(ctx: JSContext; obj: JSValueConst; proto_val: JSValueConst): LongInt; cdecl; external;
function JS_GetPrototype(ctx: JSContext; val: JSValueConst): JSValue; cdecl; external;
{ The length property of an object }
function JS_GetLength(ctx: JSContext; obj: JSValueConst; out pres: Int64): LongInt; cdecl; external;
function JS_SetLength(ctx: JSContext; obj: JSValueConst; len: Int64): LongInt; cdecl; external;
{ Seal or freeze an object }
function JS_SealObject(ctx: JSContext; obj: JSValueConst): LongInt; cdecl; external;
function JS_FreezeObject(ctx: JSContext; obj: JSValueConst): LongInt; cdecl; external;
{ The names of the properties of an object in ptab and plen, which
  JS_FreePropertyEnum frees, with JS_GPN flags }
function JS_GetOwnPropertyNames(ctx: JSContext; out ptab: PJSPropertyEnum; out plen: LongWord;
  obj: JSValueConst; flags: LongInt): LongInt; cdecl; external;
{ Fill in desc if not nil, returning 1 if the property exists, 0 if not, or
  -1 if an exception was thrown }
function JS_GetOwnProperty(ctx: JSContext; desc: PJSPropertyDescriptor; obj: JSValueConst; prop: JSAtom): LongInt; cdecl; external;
procedure JS_FreePropertyEnum(ctx: JSContext; tab: PJSPropertyEnum; len: LongWord); cdecl; external;
{ Define a property with JS_PROP flags }
function JS_DefineProperty(ctx: JSContext; this_obj: JSValueConst; prop: JSAtom; val: JSValueConst;
  getter: JSValueConst; setter: JSValueConst; flags: LongInt): LongInt; cdecl; external;
{ Define a property, taking the value }
function JS_DefinePropertyValue(ctx: JSContext; this_obj: JSValueConst; prop: JSAtom; val: JSValue; flags: LongInt): LongInt; cdecl; external;
function JS_DefinePropertyValueUint32(ctx: JSContext; this_obj: JSValueConst; idx: LongWord; val: JSValue; flags: LongInt): LongInt; cdecl; external;
function JS_DefinePropertyValueStr(ctx: JSContext; this_obj: JSValueConst; prop: PAnsiChar; val: JSValue; flags: LongInt): LongInt; cdecl; external;
{ Define a property with a getter and a setter, taking them }
function JS_DefinePropertyGetSet(ctx: JSContext; this_obj: JSValueConst; prop: JSAtom; getter: JSValue;
  setter: JSValue; flags: LongInt): LongInt; cdecl; external;
{ The pointer of an object of a class of your own, returning 0 when set }
function JS_SetOpaque(obj: JSValueConst; opaque: Pointer): LongInt; cdecl; external;
{ The pointer of an object of a class, or nil if it is another class }
function JS_GetOpaque(obj: JSValueConst; class_id: JSClassID): Pointer; cdecl; external;
{ JS_GetOpaque which throws a TypeError when the class does not match }
function JS_GetOpaque2(ctx: JSContext; obj: JSValueConst; class_id: JSClassID): Pointer; cdecl; external;
{ The pointer of an object of any class, with the class in class_id }
function JS_GetAnyOpaque(obj: JSValueConst; out class_id: JSClassID): Pointer; cdecl; external;

{ Calling and evaluating }

{ Call a function }
function JS_Call(ctx: JSContext; func_obj: JSValueConst; this_obj: JSValueConst; argc: LongInt;
  argv: PJSValueConst): JSValue; cdecl; external;
{ Call a method of an object by its name }
function JS_Invoke(ctx: JSContext; this_val: JSValueConst; atom: JSAtom; argc: LongInt;
  argv: PJSValueConst): JSValue; cdecl; external;
{ Call a function as a constructor }
function JS_CallConstructor(ctx: JSContext; func_obj: JSValueConst; argc: LongInt;
  argv: PJSValueConst): JSValue; cdecl; external;
function JS_CallConstructor2(ctx: JSContext; func_obj: JSValueConst; new_target: JSValueConst;
  argc: LongInt; argv: PJSValueConst): JSValue; cdecl; external;
{ Returns true if source text parses as a module }
function JS_DetectModule(input: PAnsiChar; input_len: NativeUInt): Boolean; cdecl; external;
{ Evaluate source text, which must end in a zero after input_len, with
  JS_EVAL flags }
function JS_Eval(ctx: JSContext; input: PAnsiChar; input_len: NativeUInt; filename: PAnsiChar;
  eval_flags: LongInt): JSValue; cdecl; external;
function JS_Eval2(ctx: JSContext; input: PAnsiChar; input_len: NativeUInt;
  var options: JSEvalOptions): JSValue; cdecl; external;
{ Evaluate source text with this_obj as this }
function JS_EvalThis(ctx: JSContext; this_obj: JSValueConst; input: PAnsiChar; input_len: NativeUInt;
  filename: PAnsiChar; eval_flags: LongInt): JSValue; cdecl; external;
function JS_EvalThis2(ctx: JSContext; this_obj: JSValueConst; input: PAnsiChar; input_len: NativeUInt;
  var options: JSEvalOptions): JSValue; cdecl; external;
{ The global object of a context }
function JS_GetGlobalObject(ctx: JSContext): JSValue; cdecl; external;
{ Returns 1 if val is an instance of obj, 0 if not, or -1 if an exception was
  thrown }
function JS_IsInstanceOf(ctx: JSContext; val: JSValueConst; obj: JSValueConst): LongInt; cdecl; external;

{ JSON }

{ Parse JSON text, which must end in a zero after buf_len }
function JS_ParseJSON(ctx: JSContext; buf: PAnsiChar; buf_len: NativeUInt; filename: PAnsiChar): JSValue; cdecl; external;
{ Convert to JSON text as JSON.stringify does }
function JS_JSONStringify(ctx: JSContext; obj: JSValueConst; replacer: JSValueConst; space0: JSValueConst): JSValue; cdecl; external;

{ Array buffers and typed arrays }

{ Make an ArrayBuffer of memory of your own, resizable when max_len is not 0 }
function JS_NewArrayBuffer(ctx: JSContext; buf: PByte; len: NativeUInt; max_len: NativeUInt;
  realloc_func: JSReallocArrayBufferDataFunc; opaque: Pointer; is_shared: Boolean): JSValue; cdecl; external;
{ Make an ArrayBuffer of a copy of memory }
function JS_NewArrayBufferCopy(ctx: JSContext; buf: PByte; len: NativeUInt): JSValue; cdecl; external;
procedure JS_DetachArrayBuffer(ctx: JSContext; obj: JSValueConst); cdecl; external;
{ The memory of an ArrayBuffer and its size in psize }
function JS_GetArrayBuffer(ctx: JSContext; out psize: NativeUInt; obj: JSValueConst): PByte; cdecl; external;
function JS_IsArrayBuffer(obj: JSValueConst): Boolean; cdecl; external;
{ Returns 1 or 0 if obj is an ArrayBuffer, or -1 }
function JS_IsImmutableArrayBuffer(obj: JSValueConst): LongInt; cdecl; external;
function JS_SetImmutableArrayBuffer(obj: JSValueConst; immutable: Boolean): LongInt; cdecl; external;
{ The memory of a Uint8Array and its size in psize }
function JS_GetUint8Array(ctx: JSContext; out psize: NativeUInt; obj: JSValueConst): PByte; cdecl; external;
{ Make a typed array as its constructor does with argc arguments }
function JS_NewTypedArray(ctx: JSContext; argc: LongInt; argv: PJSValueConst; array_type: JSTypedArrayEnum): JSValue; cdecl; external;
{ The ArrayBuffer of a typed array, with its place in it in the pointers
  which are not nil }
function JS_GetTypedArrayBuffer(ctx: JSContext; obj: JSValueConst; pbyte_offset: PNativeUInt;
  pbyte_length: PNativeUInt; pbytes_per_element: PNativeUInt): JSValue; cdecl; external;
{ Make a Uint8Array of memory of your own }
function JS_NewUint8Array(ctx: JSContext; buf: PByte; len: NativeUInt;
  realloc_func: JSReallocArrayBufferDataFunc; opaque: Pointer; is_shared: Boolean): JSValue; cdecl; external;
{ The JS_TYPED_ARRAY kind of a typed array, or -1 }
function JS_GetTypedArrayType(obj: JSValueConst): LongInt; cdecl; external;
{ Make a Uint8Array of a copy of memory }
function JS_NewUint8ArrayCopy(ctx: JSContext; buf: PByte; len: NativeUInt): JSValue; cdecl; external;
procedure JS_SetSharedArrayBufferFunctions(rt: JSRuntime; constref sf: JSSharedArrayBufferFunctions); cdecl; external;

{ Promises }

{ Make a promise, its resolve and reject functions written to the two values
  of resolving_funcs }
function JS_NewPromiseCapability(ctx: JSContext; resolving_funcs: PJSValue): JSValue; cdecl; external;
function JS_PromiseThen(ctx: JSContext; promise: JSValueConst; on_fulfilled: JSValueConst;
  on_rejected: JSValueConst): JSValue; cdecl; external;
{ The JS_PROMISE state of a promise }
function JS_PromiseState(ctx: JSContext; promise: JSValueConst): JSPromiseStateEnum; cdecl; external;
{ The value or reason of a settled promise }
function JS_PromiseResult(ctx: JSContext; promise: JSValueConst): JSValue; cdecl; external;
function JS_IsPromise(val: JSValueConst): Boolean; cdecl; external;
procedure JS_PromiseMarkAsHandled(ctx: JSContext; promise: JSValueConst); cdecl; external;
function JS_NewSettledPromise(ctx: JSContext; is_reject: Boolean; value: JSValueConst): JSValue; cdecl; external;
procedure JS_SetPromiseHook(rt: JSRuntime; promise_hook: JSPromiseHook; opaque: Pointer); cdecl; external;
procedure JS_SetHostPromiseRejectionTracker(rt: JSRuntime; cb: JSHostPromiseRejectionTracker; opaque: Pointer); cdecl; external;

{ Symbols }

{ Make a symbol scripts can see, global as Symbol.for makes when is_global }
function JS_NewSymbol(ctx: JSContext; description: PAnsiChar; is_global: Boolean): JSValue; cdecl; external;
{ Make a symbol only C and Pascal can see }
function JS_NewPrivateSymbol(ctx: JSContext; description: PAnsiChar): JSValue; cdecl; external;

{ Interrupts }

{ Set a function called now and then while code runs, which can stop it }
procedure JS_SetInterruptHandler(rt: JSRuntime; cb: JSInterruptHandler; opaque: Pointer); cdecl; external;
{ Allow Atomics.wait }
procedure JS_SetCanBlock(rt: JSRuntime; can_block: Boolean); cdecl; external;
{ Set the IsHTMLDDA slot of an object }
procedure JS_SetIsHTMLDDA(ctx: JSContext; obj: JSValueConst); cdecl; external;

{ Modules }

{ Set how modules are named and loaded, module_normalize nil for the default }
procedure JS_SetModuleLoaderFunc(rt: JSRuntime; module_normalize: JSModuleNormalizeFunc;
  module_loader: JSModuleLoaderFunc; opaque: Pointer); cdecl; external;
procedure JS_SetModuleLoaderFunc2(rt: JSRuntime; module_normalize: JSModuleNormalizeFunc;
  module_loader: JSModuleLoaderFunc2; module_check_attrs: JSModuleCheckSupportedImportAttributes;
  opaque: Pointer); cdecl; external;
procedure JS_SetDynamicImportFunc(rt: JSRuntime; func: JSDynamicImportFunc; opaque: Pointer); cdecl; external;
procedure JS_SetModuleNormalizeFunc2(rt: JSRuntime; module_normalize: JSModuleNormalizeFunc2); cdecl; external;
{ Finish an import() with the token given to a JSDynamicImportFunc }
function JS_FinishDynamicImport(ctx: JSContext; token: JSValue; promise: JSValue; exception: JSValue): LongInt; cdecl; external;
{ The import.meta object of a module }
function JS_GetImportMeta(ctx: JSContext; m: JSModuleDef): JSValue; cdecl; external;
{ The name of a module, which JS_FreeAtom frees }
function JS_GetModuleName(ctx: JSContext; m: JSModuleDef): JSAtom; cdecl; external;
{ The namespace object of a module, holding its exports }
function JS_GetModuleNamespace(ctx: JSContext; m: JSModuleDef): JSValue; cdecl; external;
{ A value kept with a C module }
function JS_SetModulePrivateValue(ctx: JSContext; m: JSModuleDef; val: JSValue): LongInt; cdecl; external;
function JS_GetModulePrivateValue(ctx: JSContext; m: JSModuleDef): JSValue; cdecl; external;
{ Load the dependencies of a module read by JS_ReadObject }
function JS_ResolveModule(ctx: JSContext; obj: JSValueConst): LongInt; cdecl; external;
{ The name of the script or module n_stack_levels up the stack }
function JS_GetScriptOrModuleName(ctx: JSContext; n_stack_levels: LongInt): JSAtom; cdecl; external;
{ Load and run a module, not from within another load }
function JS_LoadModule(ctx: JSContext; basename: PAnsiChar; filename: PAnsiChar; attributes: JSValueConst): JSValue; cdecl; external;
{ Make a module written in C or Pascal }
function JS_NewCModule(ctx: JSContext; name_str: PAnsiChar; func: JSModuleInitFunc): JSModuleDef; cdecl; external;
{ Add an export to a C module before it is instantiated }
function JS_AddModuleExport(ctx: JSContext; m: JSModuleDef; name_str: PAnsiChar): LongInt; cdecl; external;
function JS_AddModuleExportList(ctx: JSContext; m: JSModuleDef; tab: PJSCFunctionListEntry; len: LongInt): LongInt; cdecl; external;
{ Set an export of a C module after it is instantiated, taking the value }
function JS_SetModuleExport(ctx: JSContext; m: JSModuleDef; export_name: PAnsiChar; val: JSValue): LongInt; cdecl; external;
function JS_SetModuleExportList(ctx: JSContext; m: JSModuleDef; tab: PJSCFunctionListEntry; len: LongInt): LongInt; cdecl; external;

{ Jobs }

{ Add a job to the queue }
function JS_EnqueueJob(ctx: JSContext; job_func: JSJobFunc; argc: LongInt; argv: PJSValueConst): LongInt; cdecl; external;
{ Returns true if a job is waiting }
function JS_IsJobPending(rt: JSRuntime): Boolean; cdecl; external;
{ The context of the next job, or nil }
function JS_GetPendingJobContext(rt: JSRuntime): JSContext; cdecl; external;
{ Run the next job, returning 1 if one ran, 0 if none was waiting, or -1 if
  it threw an exception, with its context in pctx }
function JS_ExecutePendingJob(rt: JSRuntime; out pctx: JSContext): LongInt; cdecl; external;

{ Writing and reading objects }

{ Write an object as bytes, which js_free frees, with JS_WRITE_OBJ flags }
function JS_WriteObject(ctx: JSContext; out psize: NativeUInt; obj: JSValueConst; flags: LongInt): PByte; cdecl; external;
function JS_WriteObject2(ctx: JSContext; out psize: NativeUInt; obj: JSValueConst; flags: LongInt;
  psab_tab: PJSSABTab): PByte; cdecl; external;
{ Read an object written by JS_WriteObject, with JS_READ_OBJ flags }
function JS_ReadObject(ctx: JSContext; buf: PByte; buf_len: NativeUInt; flags: LongInt): JSValue; cdecl; external;
function JS_ReadObject2(ctx: JSContext; buf: PByte; buf_len: NativeUInt; flags: LongInt;
  psab_tab: PJSSABTab): JSValue; cdecl; external;
{ Run a function or module compiled with JS_EVAL_FLAG_COMPILE_ONLY or read,
  taking it }
function JS_EvalFunction(ctx: JSContext; fun_obj: JSValue): JSValue; cdecl; external;

{ Functions }

{ Make a function of a JSCFunction of the kind cproto }
function JS_NewCFunction2(ctx: JSContext; func: JSCFunction; name: PAnsiChar; length: LongInt;
  cproto: JSCFunctionEnum; magic: LongInt): JSValue; cdecl; external;
function JS_NewCFunction3(ctx: JSContext; func: JSCFunction; name: PAnsiChar; length: LongInt;
  cproto: JSCFunctionEnum; magic: LongInt; proto_val: JSValueConst; n_fields: LongInt): JSValue; cdecl; external;
{ Make a function of a JSCFunctionData, keeping data_len values of data }
function JS_NewCFunctionData(ctx: JSContext; func: JSCFunctionData; length: LongInt; magic: LongInt;
  data_len: LongInt; data: PJSValueConst): JSValue; cdecl; external;
function JS_NewCFunctionData2(ctx: JSContext; func: JSCFunctionData; name: PAnsiChar; length: LongInt;
  magic: LongInt; data_len: LongInt; data: PJSValueConst): JSValue; cdecl; external;
{ Make a function of a JSCClosure with a pointer, freed by opaque_finalize if
  not nil when the function is freed }
function JS_NewCClosure(ctx: JSContext; func: JSCClosure; name: PAnsiChar;
  opaque_finalize: JSCClosureFinalizerFunc; length: LongInt; magic: LongInt; opaque: Pointer): JSValue; cdecl; external;
{ Make a function of a JSCFunction, length its number of arguments }
function JS_NewCFunction(ctx: JSContext; func: JSCFunction; name: PAnsiChar; length: LongInt): JSValue; cdecl; external name 'qjs_JS_NewCFunction';
function JS_NewCFunctionMagic(ctx: JSContext; func: JSCFunctionMagic; name: PAnsiChar; length: LongInt;
  cproto: JSCFunctionEnum; magic: LongInt): JSValue; cdecl; external name 'qjs_JS_NewCFunctionMagic';
{ Link a constructor and its prototype }
function JS_SetConstructor(ctx: JSContext; func_obj: JSValueConst; proto: JSValueConst): LongInt; cdecl; external;
{ Set a list of properties of an object }
function JS_SetPropertyFunctionList(ctx: JSContext; obj: JSValueConst; tab: PJSCFunctionListEntry; len: LongInt): LongInt; cdecl; external;

{ Version }

{ The version of the library, such as 0.18.0 }
function JS_GetVersion: PAnsiChar; cdecl; external;

implementation

function JS_VALUE_GET_TAG(v: JSValue): LongInt;
begin
  Result := LongInt(v.Tag);
end;

function JS_VALUE_GET_NORM_TAG(v: JSValue): LongInt;
begin
  Result := LongInt(v.Tag);
end;

function JS_VALUE_GET_INT(v: JSValue): LongInt;
begin
  Result := LongInt(v.U.Bits);
end;

function JS_VALUE_GET_BOOL(v: JSValue): LongInt;
begin
  Result := LongInt(v.U.Bits);
end;

function JS_VALUE_GET_FLOAT64(v: JSValue): Double;
begin
  Result := v.U.Float64;
end;

function JS_VALUE_GET_SHORT_BIG_INT(v: JSValue): LongInt;
begin
  Result := LongInt(v.U.Bits);
end;

function JS_VALUE_GET_PTR(v: JSValue): Pointer;
begin
  Result := v.U.Ptr;
end;

function JS_MKVAL(tag: Int64; val: LongInt): JSValue;
begin
  Result.U.Bits := LongWord(val);
  Result.Tag := tag;
end;

function JS_MKPTR(tag: Int64; ptr: Pointer): JSValue;
begin
  Result.U.Ptr := ptr;
  Result.Tag := tag;
end;

function JS_TAG_IS_FLOAT64(tag: LongInt): Boolean;
begin
  Result := LongWord(tag) = JS_TAG_FLOAT64;
end;

function JS_VALUE_IS_NAN(v: JSValue): Boolean;
begin
  if v.Tag <> JS_TAG_FLOAT64 then
    Exit(False);
  Result := (v.U.Bits and $7FFFFFFFFFFFFFFF) > $7FF0000000000000;
end;

function JS_VALUE_IS_BOTH_INT(v1, v2: JSValue): Boolean;
begin
  Result := (JS_VALUE_GET_TAG(v1) or JS_VALUE_GET_TAG(v2)) = 0;
end;

function JS_VALUE_IS_BOTH_FLOAT(v1, v2: JSValue): Boolean;
begin
  Result := JS_TAG_IS_FLOAT64(JS_VALUE_GET_TAG(v1)) and JS_TAG_IS_FLOAT64(JS_VALUE_GET_TAG(v2));
end;

function JS_VALUE_HAS_REF_COUNT(v: JSValue): Boolean;
begin
  { JS_TAG_FIRST, -9, as an unsigned 32 bit number, so every negative tag is
    at least it and every other tag is less }
  Result := LongWord(JS_VALUE_GET_TAG(v)) >= $FFFFFFF7;
end;

{ Prebuilt in the libs folder of the package for x86_64-linux }
{$if defined(linux) and defined(cpux86_64)}
  {$linklib libquickjs.a}
{$else}
  {$error libquickjs.a is not built for this target, run build.sh in Libraries/Codebot/C/quickjs-ng to build it}
{$endif}

{ quickjs-ng is C, so only the C runtime is linked. The math library gives
  the float functions, and pthread the locks and atomics of the runtime,
  which newer versions of glibc keep in the C runtime itself. }

{$ifdef unix}
  {$linklib m}
  {$linklib pthread}
  {$linklib c}
{$endif}

end.
