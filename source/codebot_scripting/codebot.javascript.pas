(********************************************************)
(*                                                      *)
(*  Codebot Pascal Library                              *)
(*  http://cross.codebot.org                            *)
(*  Modified November 2026                              *)
(*                                                      *)
(********************************************************)

{ Codebot.JavaScript runs JavaScript from Pascal, safely, using the C API of
  Codebot.Interop.QuickJS.

  TJavaScript is an engine, one runtime and one context, which evaluates
  scripts, imports modules, makes values, and lets scripts call Pascal
  methods. TJsValue is a JavaScript value, a managed record which holds a
  reference to its value for as long as Pascal holds the record, so no value
  is ever freed by hand:

      Engine := TJavaScript.Create;
      Engine.Define('add', Add, 2);
      WriteLn(Engine.Evaluate('add(20, 22)').AsInteger);

  Safety

  An error thrown by a script is raised in Pascal as EJavaScriptError, with
  the name, message, and stack of the error. A Pascal exception raised in a
  method a script calls is caught and thrown into the script as an Error, so
  no exception ever unwinds through C.

  Floating point exceptions are masked when the engine runs, as quickjs-ng
  relies on IEEE arithmetic, and left masked after.

  A script which runs longer than Timeout milliseconds is stopped with an
  EJavaScriptError, so an endless loop can not freeze the program. Modules,
  and files given to EvaluateFile and Import, are only read from under Root
  when Root is set. Scripts have no file, process, or system access of their
  own; they reach only what Pascal defines for them. console.log and its
  siblings write to OnPrint.

  An engine may be made on one thread and used on another, but only by one
  thread at a time. Every TJsValue must be released before its engine is
  freed. Destroy raises an EJavaScriptError and leaves the engine allocated
  if any are still held, rather than free memory they still refer to. A
  value used without a variable, such as the result of Evaluate above, is
  held by a hidden temporary until the routine using it ends, so an engine
  is freed in another routine than the ones which use its values. }
{ <include docs/codebot.javascript.txt> }
unit Codebot.JavaScript;

{$i scripting.inc}
{$pointermath on}

interface

uses
  SysUtils,
  Math,
  Codebot.System,
  Codebot.Interop.QuickJS;

type
  TJavaScript = class;

{ EJavaScriptError is an error thrown by a script, or a misuse of the engine }

  EJavaScriptError = class(Exception)
  private
    FErrorName: string;
    FErrorMessage: string;
    FStack: string;
  public
    { Create an error from the name, message, and stack of a script error }
    constructor CreateError(const ErrorName, ErrorMessage, Stack: string);
    { The name of the error, such as TypeError, or empty when the script threw
      something other than an Error }
    property ErrorName: string read FErrorName;
    { The message of the error alone, without its name }
    property ErrorMessage: string read FErrorMessage;
    { The stack of the script when the error was made, a line for each
      function with its file and line, or empty }
    property Stack: string read FStack;
  end;

{ TJsKind is the kind of a JavaScript value }

  TJsKind = (kindUndefined, kindNull, kindBoolean, kindNumber, kindBigInt,
    kindString, kindSymbol, kindObject, kindArray, kindFunction);

{ TJsValue is a JavaScript value of an engine. It holds a reference to its
  value, which copies of the record share, released when the record goes out
  of scope or is given another value. A record which was never given a value
  is undefined and belongs to no engine. }

  TJsValue = record
  private
    FEngine: TJavaScript;
    FValue: JSValue;
    procedure Own(Engine: TJavaScript; const Value: JSValue);
    procedure Share(Engine: TJavaScript; const Value: JSValue);
    procedure Need;
    function GetKind: TJsKind;
    function GetProperty(const Name: string): TJsValue;
    procedure SetProperty(const Name: string; const Value: TJsValue);
    function GetItem(Index: Integer): TJsValue;
    procedure SetItem(Index: Integer; const Value: TJsValue);
    function GetLength: Integer;
  public
    class operator Initialize(var Value: TJsValue);
    class operator Finalize(var Value: TJsValue);
    class operator AddRef(var Value: TJsValue);
    class operator Copy(constref Source: TJsValue; var Dest: TJsValue);
    { Returns true if the value is undefined }
    function IsUndefined: Boolean;
    { Returns true if the value is null }
    function IsNull: Boolean;
    { Returns true if the value is true or false }
    function IsBoolean: Boolean;
    { Returns true if the value is a number }
    function IsNumber: Boolean;
    { Returns true if the value is a string }
    function IsString: Boolean;
    { Returns true if the value is an object, which arrays and functions are }
    function IsObject: Boolean;
    { Returns true if the value is an array }
    function IsArray: Boolean;
    { Returns true if the value is a function }
    function IsFunction: Boolean;
    { Returns true if the value is an Error }
    function IsError: Boolean;
    { The value converted to a boolean as JavaScript does }
    function AsBoolean: Boolean;
    { The value converted to a whole number as JavaScript does, its fraction
      dropped }
    function AsInteger: Int64;
    { The value converted to a number as JavaScript does }
    function AsFloat: Double;
    { The value converted to a string as JavaScript does }
    function AsString: string;
    { Returns true if the object has a property, its own or inherited }
    function Has(const Name: string): Boolean;
    { Call the value as a function with no arguments }
    function Call: TJsValue; overload;
    { Call the value as a function, each argument converted from a Pascal
      integer, float, boolean, string, or nil for null }
    function Call(const Args: array of const): TJsValue; overload;
    { Call the value as a function with values as its arguments }
    function Call(const Args: array of TJsValue): TJsValue; overload;
    { Call a method of the object by its name, with the object as this }
    function CallMethod(const Name: string; const Args: array of const): TJsValue; overload;
    { Call a method of the object by its name with values as its arguments }
    function CallMethod(const Name: string; const Args: array of TJsValue): TJsValue; overload;
    { The engine of the value, or nil if it was never given a value }
    property Engine: TJavaScript read FEngine;
    { The kind of the value }
    property Kind: TJsKind read GetKind;
    { A property of the object by its name }
    property Properties[const Name: string]: TJsValue read GetProperty write SetProperty; default;
    { An item of the array by its index }
    property Items[Index: Integer]: TJsValue read GetItem write SetItem;
    { The length property of the array or string }
    property Length: Integer read GetLength;
    { The value of the C API, still owned by this record }
    property Value: JSValue read FValue;
  end;

{ TJsArguments are the arguments given to a Pascal method a script calls,
  valid only while the method runs }

  TJsArguments = record
  private
    FEngine: TJavaScript;
    FCount: Integer;
    FArgs: PJSValueConst;
    function GetItem(Index: Integer): TJsValue;
  public
    { The number of arguments given }
    property Count: Integer read FCount;
    { An argument by its index, undefined beyond the arguments given }
    property Items[Index: Integer]: TJsValue read GetItem; default;
  end;

{ TJsFunction is a Pascal method a script calls, given this and its
  arguments, which returns a value or undefined by leaving its result as it
  is. An exception it raises is thrown into the script as an Error. }

  TJsFunction = function(const This: TJsValue; const Args: TJsArguments): TJsValue of object;

{ TJsPrintLevel is the console function a script printed with }

  TJsPrintLevel = (printLog, printInfo, printWarn, printError, printDebug);

{ TJsPrintEvent receives the text a script prints with console.log and its
  siblings, and unhandled promise rejections }

  TJsPrintEvent = procedure(Sender: TObject; Level: TJsPrintLevel; const Text: string) of object;

{ TJavaScript is a JavaScript engine }

  TJavaScript = class
  private
    FRuntime: JSRuntime;
    FContext: JSContext;
    FValues: Integer;
    FDepth: Integer;
    FStart: Double;
    FTimeout: Integer;
    FTimedOut: Boolean;
    FMemoryLimit: Int64;
    FStackSize: Integer;
    FRoot: string;
    FOnPrint: TJsPrintEvent;
    procedure Enter;
    procedure Leave;
    procedure Hold(const Value: JSValue);
    procedure Release(const Value: JSValue);
    function Take(const Value: JSValue): TJsValue;
    procedure RaiseError;
    function RawString(const Value: JSValueConst): string;
    function RawProperty(const Value: JSValueConst; const Name: string): string;
    function Describe(const Value: JSValueConst; out ErrorName, Stack: string): string;
    function DescribeText(const Value: JSValueConst): string;
    function NewRaw(const Arg: TVarRec): JSValue;
    function CallConst(const Func, This: JSValueConst; const Args: array of const): TJsValue;
    function CallValues(const Func, This: JSValueConst; const Args: array of TJsValue): TJsValue;
    procedure SetRaw(const Target: JSValueConst; const Name: string; const Value: TJsValue);
    function FindFile(const FileName: string): string;
    function Allowed(const FileName: string): Boolean;
    procedure RunPending;
    procedure PrintText(Level: TJsPrintLevel; const Text: string);
    procedure Print(Level: TJsPrintLevel; const Args: TJsArguments);
    function ConsoleLog(const This: TJsValue; const Args: TJsArguments): TJsValue;
    function ConsoleInfo(const This: TJsValue; const Args: TJsArguments): TJsValue;
    function ConsoleWarn(const This: TJsValue; const Args: TJsArguments): TJsValue;
    function ConsoleError(const This: TJsValue; const Args: TJsArguments): TJsValue;
    function ConsoleDebug(const This: TJsValue; const Args: TJsArguments): TJsValue;
    function GetGlobal: TJsValue;
    procedure SetMemoryLimit(Value: Int64);
    procedure SetStackSize(Value: Integer);
  public
    { Create an engine with every built in object of JavaScript and a console }
    constructor Create;
    { Free the engine, raising an EJavaScriptError instead if any of its values
      are still held }
    destructor Destroy; override;
    { Evaluate a script, returning the value of its last statement }
    function Evaluate(const Source: string; const FileName: string = '<eval>'): TJsValue;
    { Evaluate a script read from a file }
    function EvaluateFile(const FileName: string): TJsValue;
    { Import a module from a file, as compiled by tsc, running it and the
      modules it imports, and return its namespace, which holds its exports }
    function Import(const FileName: string): TJsValue;
    { Run the jobs waiting, such as the reactions of promises and the rest of
      async functions, raising the first error one throws }
    procedure RunJobs;
    { Run the garbage collector }
    procedure Collect;
    { Make an empty object }
    function NewObject: TJsValue;
    { Make an empty array }
    function NewArray: TJsValue;
    { Make a string }
    function NewString(const S: string): TJsValue;
    { Make a number }
    function NewNumber(Value: Double): TJsValue;
    { Make a whole number, exact up to 2 to the power of 53 }
    function NewInteger(Value: Int64): TJsValue;
    { Make true or false }
    function NewBoolean(Value: Boolean): TJsValue;
    { Make null }
    function NewNull: TJsValue;
    { Make a function which calls a Pascal method, ArgCount its number of
      arguments as its length property shows }
    function NewFunction(const Name: string; Func: TJsFunction; ArgCount: Integer = 0): TJsValue;
    { Define a function of the global object which calls a Pascal method }
    procedure Define(const Name: string; Func: TJsFunction; ArgCount: Integer = 0); overload;
    { Define a function of an object which calls a Pascal method }
    procedure Define(const Target: TJsValue; const Name: string; Func: TJsFunction; ArgCount: Integer = 0); overload;
    { The global object }
    property Global: TJsValue read GetGlobal;
    { The folder files are read from, relative names taken from it, and no
      file read outside it, or empty to read from anywhere }
    property Root: string read FRoot write FRoot;
    { The most memory the engine may allocate in bytes, or 0 for no limit }
    property MemoryLimit: Int64 read FMemoryLimit write SetMemoryLimit;
    { The largest stack scripts may use in bytes, 1 MB at first }
    property StackSize: Integer read FStackSize write SetStackSize;
    { The longest a call into the engine may run in milliseconds before it is
      stopped, or 0 for no limit }
    property Timeout: Integer read FTimeout write FTimeout;
    { The number of TJsValue records holding values of the engine }
    property Values: Integer read FValues;
    { The context of the C API }
    property Context: JSContext read FContext;
    { The runtime of the C API }
    property Runtime: JSRuntime read FRuntime;
    { Receives what scripts print, written to the console when not set }
    property OnPrint: TJsPrintEvent read FOnPrint write FOnPrint;
  end;

implementation

const
  AllMasked = [exInvalidOp, exDenormalized, exZeroDivide, exOverflow, exUnderflow, exPrecision];

{ EJavaScriptError }

constructor EJavaScriptError.CreateError(const ErrorName, ErrorMessage, Stack: string);
begin
  if ErrorName = '' then
    inherited Create(ErrorMessage)
  else
    inherited Create(ErrorName + ': ' + ErrorMessage);
  FErrorName := ErrorName;
  FErrorMessage := ErrorMessage;
  FStack := Stack;
end;

{ Callbacks given to C, none of which lets an exception out }

type
  { TJsCallback holds a Pascal method for the function a script calls, and is
    freed with the function }
  TJsCallback = class
  public
    Engine: TJavaScript;
    Func: TJsFunction;
  end;

function CallbackFunc(ctx: JSContext; this_val: JSValueConst; argc: LongInt;
  argv: PJSValueConst; magic: LongInt; opaque: Pointer): JSValue; cdecl;
var
  Callback: TJsCallback;
  This, R: TJsValue;
  Args: TJsArguments;
  S: string;
begin
  Callback := TJsCallback(opaque);
  try
    This.Share(Callback.Engine, this_val);
    Args.FEngine := Callback.Engine;
    Args.FCount := argc;
    Args.FArgs := argv;
    R := Callback.Func(This, Args);
    if R.FEngine = nil then
      Result := JS_UNDEFINED
    else
      Result := JS_DupValue(ctx, R.FValue);
  except
    on E: Exception do
    begin
      S := E.Message;
      Result := JS_ThrowPlainError(ctx, '%s', PAnsiChar(S));
    end
    else
      Result := JS_ThrowPlainError(ctx, '%s', PAnsiChar('Unknown Pascal exception'));
  end;
end;

procedure CallbackFinalize(opaque: Pointer); cdecl;
begin
  TJsCallback(opaque).Free;
end;

function InterruptHandler(ctx: JSContext; opaque: Pointer): LongInt; cdecl;
var
  Engine: TJavaScript;
begin
  Result := 0;
  Engine := TJavaScript(opaque);
  if (Engine.FTimeout > 0) and (Engine.FDepth > 0) and
    ((TimeQuery - Engine.FStart) * 1000 > Engine.FTimeout) then
  begin
    Engine.FTimedOut := True;
    Result := 1;
  end;
end;

procedure RejectionTracker(ctx: JSContext; promise: JSValueConst; reason: JSValueConst;
  is_handled: Boolean; opaque: Pointer); cdecl;
var
  Engine: TJavaScript;
begin
  if is_handled then
    Exit;
  Engine := TJavaScript(opaque);
  try
    Engine.PrintText(printError, 'Unhandled promise rejection: ' + Engine.DescribeText(reason));
  except
  end;
end;

function ModuleLoader(ctx: JSContext; module_name: PAnsiChar; opaque: Pointer): JSModuleDef; cdecl;
var
  Engine: TJavaScript;
  FileName, Source: string;
  F: JSValue;
begin
  Result := nil;
  Engine := TJavaScript(opaque);
  try
    FileName := Engine.FindFile(module_name);
    if (not FileExists(FileName)) and FileExists(FileName + '.js') then
      FileName := FileName + '.js';
    if (not Engine.Allowed(FileName)) or (not FileExists(FileName)) then
    begin
      JS_ThrowReferenceError(ctx, 'Could not load module "%s"', module_name);
      Exit;
    end;
    Source := FileReadStr(FileName);
  except
    on E: Exception do
    begin
      Source := E.Message;
      JS_ThrowReferenceError(ctx, 'Could not load module "%s": %s', module_name, PAnsiChar(Source));
      Exit;
    end;
  end;
  F := JS_Eval(ctx, PAnsiChar(Source), System.Length(Source), PAnsiChar(FileName),
    JS_EVAL_TYPE_MODULE or JS_EVAL_FLAG_COMPILE_ONLY);
  if JS_IsException(F) then
    Exit;
  Result := JS_VALUE_GET_PTR(F);
  JS_FreeValue(ctx, F);
end;

function IsAbsolutePath(const Path: string): Boolean;
begin
  {$ifdef windows}
  Result := ((System.Length(Path) > 1) and (Path[2] = ':')) or Path.BeginsWith('\\');
  {$else}
  Result := Path.BeginsWith('/');
  {$endif}
end;

{ TJsValue }

class operator TJsValue.Initialize(var Value: TJsValue);
begin
  Value.FEngine := nil;
  Value.FValue := JS_UNDEFINED;
end;

class operator TJsValue.Finalize(var Value: TJsValue);
begin
  if Value.FEngine <> nil then
    Value.FEngine.Release(Value.FValue);
  Value.FEngine := nil;
  Value.FValue := JS_UNDEFINED;
end;

class operator TJsValue.AddRef(var Value: TJsValue);
begin
  if Value.FEngine <> nil then
    Value.FEngine.Hold(Value.FValue);
end;

{ The source reference is added before the old one is released, so a record
  copied onto itself keeps its value }

class operator TJsValue.Copy(constref Source: TJsValue; var Dest: TJsValue);
begin
  if Source.FEngine <> nil then
    Source.FEngine.Hold(Source.FValue);
  if Dest.FEngine <> nil then
    Dest.FEngine.Release(Dest.FValue);
  Dest.FEngine := Source.FEngine;
  Dest.FValue := Source.FValue;
end;

{ Own takes over a reference made for this record, and Share adds a reference
  of its own. Both release the reference held before, as a function result
  may arrive holding the value of the variable it is assigned to. }

procedure TJsValue.Own(Engine: TJavaScript; const Value: JSValue);
begin
  if FEngine <> nil then
    FEngine.Release(FValue);
  FEngine := Engine;
  if Engine = nil then
    FValue := JS_UNDEFINED
  else
  begin
    FValue := Value;
    Inc(Engine.FValues);
  end;
end;

procedure TJsValue.Share(Engine: TJavaScript; const Value: JSValue);
begin
  if Engine <> nil then
    Engine.Hold(Value);
  if FEngine <> nil then
    FEngine.Release(FValue);
  FEngine := Engine;
  if Engine = nil then
    FValue := JS_UNDEFINED
  else
    FValue := Value;
end;

procedure TJsValue.Need;
begin
  if FEngine = nil then
    raise EJavaScriptError.CreateError('', 'The value is undefined and belongs to no engine', '');
end;

function TJsValue.GetKind: TJsKind;
begin
  case JS_VALUE_GET_TAG(FValue) of
    JS_TAG_NULL: Result := kindNull;
    JS_TAG_BOOL: Result := kindBoolean;
    JS_TAG_INT, JS_TAG_FLOAT64: Result := kindNumber;
    JS_TAG_BIG_INT, JS_TAG_SHORT_BIG_INT: Result := kindBigInt;
    JS_TAG_STRING, JS_TAG_STRING_ROPE: Result := kindString;
    JS_TAG_SYMBOL: Result := kindSymbol;
    JS_TAG_OBJECT:
      if JS_IsArray(FValue) then
        Result := kindArray
      else if JS_IsFunction(FEngine.FContext, FValue) then
        Result := kindFunction
      else
        Result := kindObject;
  else
    Result := kindUndefined;
  end;
end;

function TJsValue.IsUndefined: Boolean;
begin
  Result := GetKind = kindUndefined;
end;

function TJsValue.IsNull: Boolean;
begin
  Result := JS_VALUE_GET_TAG(FValue) = JS_TAG_NULL;
end;

function TJsValue.IsBoolean: Boolean;
begin
  Result := JS_VALUE_GET_TAG(FValue) = JS_TAG_BOOL;
end;

function TJsValue.IsNumber: Boolean;
begin
  Result := GetKind = kindNumber;
end;

function TJsValue.IsString: Boolean;
begin
  Result := GetKind = kindString;
end;

function TJsValue.IsObject: Boolean;
begin
  Result := JS_VALUE_GET_TAG(FValue) = JS_TAG_OBJECT;
end;

function TJsValue.IsArray: Boolean;
begin
  Result := IsObject and JS_IsArray(FValue);
end;

function TJsValue.IsFunction: Boolean;
begin
  Result := IsObject and JS_IsFunction(FEngine.FContext, FValue);
end;

function TJsValue.IsError: Boolean;
begin
  Result := IsObject and JS_IsError(FValue);
end;

function TJsValue.AsBoolean: Boolean;
var
  B: LongInt;
begin
  if FEngine = nil then
    Exit(False);
  FEngine.Enter;
  try
    B := JS_ToBool(FEngine.FContext, FValue);
    if B < 0 then
      FEngine.RaiseError;
    Result := B <> 0;
  finally
    FEngine.Leave;
  end;
end;

function TJsValue.AsInteger: Int64;
begin
  Result := 0;
  if FEngine = nil then
    Exit;
  FEngine.Enter;
  try
    if JS_ToInt64(FEngine.FContext, Result, FValue) < 0 then
      FEngine.RaiseError;
  finally
    FEngine.Leave;
  end;
end;

function TJsValue.AsFloat: Double;
begin
  if FEngine = nil then
    Exit(NaN);
  FEngine.Enter;
  try
    if JS_ToFloat64(FEngine.FContext, Result, FValue) < 0 then
      FEngine.RaiseError;
  finally
    FEngine.Leave;
  end;
end;

function TJsValue.AsString: string;
var
  P: PAnsiChar;
  Len: NativeUInt;
begin
  if FEngine = nil then
    Exit('undefined');
  FEngine.Enter;
  try
    Len := 0;
    P := JS_ToCStringLen2(FEngine.FContext, @Len, FValue, False);
    if P = nil then
      FEngine.RaiseError;
    SetString(Result, P, Len);
    JS_FreeCString(FEngine.FContext, P);
  finally
    FEngine.Leave;
  end;
end;

function TJsValue.Has(const Name: string): Boolean;
var
  Atom: JSAtom;
  R: LongInt;
begin
  if not IsObject then
    Exit(False);
  FEngine.Enter;
  try
    Atom := JS_NewAtom(FEngine.FContext, PAnsiChar(Name));
    R := JS_HasProperty(FEngine.FContext, FValue, Atom);
    JS_FreeAtom(FEngine.FContext, Atom);
    if R < 0 then
      FEngine.RaiseError;
    Result := R > 0;
  finally
    FEngine.Leave;
  end;
end;

function TJsValue.GetProperty(const Name: string): TJsValue;
begin
  Need;
  FEngine.Enter;
  try
    Result := FEngine.Take(JS_GetPropertyStr(FEngine.FContext, FValue, PAnsiChar(Name)));
  finally
    FEngine.Leave;
  end;
end;

procedure TJsValue.SetProperty(const Name: string; const Value: TJsValue);
begin
  Need;
  FEngine.SetRaw(FValue, Name, Value);
end;

function TJsValue.GetItem(Index: Integer): TJsValue;
begin
  Need;
  FEngine.Enter;
  try
    Result := FEngine.Take(JS_GetPropertyUint32(FEngine.FContext, FValue, Index));
  finally
    FEngine.Leave;
  end;
end;

procedure TJsValue.SetItem(Index: Integer; const Value: TJsValue);
begin
  Need;
  if (Value.FEngine <> nil) and (Value.FEngine <> FEngine) then
    raise EJavaScriptError.CreateError('', 'A value can not be given to another engine', '');
  FEngine.Enter;
  try
    if JS_SetPropertyUint32(FEngine.FContext, FValue, Index,
      JS_DupValue(FEngine.FContext, Value.FValue)) < 0 then
      FEngine.RaiseError;
  finally
    FEngine.Leave;
  end;
end;

function TJsValue.GetLength: Integer;
var
  L: Int64;
begin
  Need;
  FEngine.Enter;
  try
    if JS_GetLength(FEngine.FContext, FValue, L) < 0 then
      FEngine.RaiseError;
    Result := Integer(L);
  finally
    FEngine.Leave;
  end;
end;

function TJsValue.Call: TJsValue;
begin
  Need;
  Result := FEngine.CallConst(FValue, JS_UNDEFINED, []);
end;

function TJsValue.Call(const Args: array of const): TJsValue;
begin
  Need;
  Result := FEngine.CallConst(FValue, JS_UNDEFINED, Args);
end;

function TJsValue.Call(const Args: array of TJsValue): TJsValue;
begin
  Need;
  Result := FEngine.CallValues(FValue, JS_UNDEFINED, Args);
end;

function TJsValue.CallMethod(const Name: string; const Args: array of const): TJsValue;
var
  F: TJsValue;
begin
  F := GetProperty(Name);
  Result := FEngine.CallConst(F.FValue, FValue, Args);
end;

function TJsValue.CallMethod(const Name: string; const Args: array of TJsValue): TJsValue;
var
  F: TJsValue;
begin
  F := GetProperty(Name);
  Result := FEngine.CallValues(F.FValue, FValue, Args);
end;

{ TJsArguments }

function TJsArguments.GetItem(Index: Integer): TJsValue;
begin
  if (Index < 0) or (Index >= FCount) then
    Result.Own(nil, JS_UNDEFINED)
  else
    Result.Share(FEngine, FArgs[Index]);
end;

{ TJavaScript }

constructor TJavaScript.Create;
var
  G, Console: TJsValue;
begin
  inherited Create;
  FStackSize := JS_DEFAULT_STACK_SIZE;
  FRuntime := JS_NewRuntime;
  if FRuntime = nil then
    raise EJavaScriptError.CreateError('', 'Could not make a JavaScript runtime', '');
  FContext := JS_NewContext(FRuntime);
  if FContext = nil then
  begin
    JS_FreeRuntime(FRuntime);
    FRuntime := nil;
    raise EJavaScriptError.CreateError('', 'Could not make a JavaScript context', '');
  end;
  JS_SetRuntimeOpaque(FRuntime, Self);
  JS_SetContextOpaque(FContext, Self);
  JS_SetInterruptHandler(FRuntime, InterruptHandler, Self);
  JS_SetHostPromiseRejectionTracker(FRuntime, RejectionTracker, Self);
  JS_SetModuleLoaderFunc(FRuntime, nil, ModuleLoader, Self);
  Console := NewObject;
  Define(Console, 'log', ConsoleLog);
  Define(Console, 'info', ConsoleInfo);
  Define(Console, 'warn', ConsoleWarn);
  Define(Console, 'error', ConsoleError);
  Define(Console, 'debug', ConsoleDebug);
  G := GetGlobal;
  G['console'] := Console;
end;

destructor TJavaScript.Destroy;
begin
  if FValues > 0 then
    raise EJavaScriptError.CreateError('', IntToStr(FValues) +
      ' values are still held, so the engine was not freed', '');
  if FContext <> nil then
    JS_FreeContext(FContext);
  if FRuntime <> nil then
    JS_FreeRuntime(FRuntime);
  inherited Destroy;
end;

{ Enter and Leave go around every call into the engine which may run a script
  or do arithmetic. The outermost masks floating point exceptions, which are
  left masked, tells the engine where the stack of this thread is, and starts
  the timeout. }

procedure TJavaScript.Enter;
begin
  if FDepth = 0 then
  begin
    if GetExceptionMask <> AllMasked then
      SetExceptionMask(AllMasked);
    JS_UpdateStackTop(FRuntime);
    FStart := TimeQuery;
    FTimedOut := False;
  end;
  Inc(FDepth);
end;

procedure TJavaScript.Leave;
begin
  Dec(FDepth);
end;

procedure TJavaScript.Hold(const Value: JSValue);
begin
  if JS_VALUE_HAS_REF_COUNT(Value) then
    JS_DupValue(FContext, Value);
  Inc(FValues);
end;

procedure TJavaScript.Release(const Value: JSValue);
begin
  if JS_VALUE_HAS_REF_COUNT(Value) then
    JS_FreeValue(FContext, Value);
  Dec(FValues);
end;

{ Take gives a value returned by the C API to a record, or raises the
  exception thrown if it is JS_EXCEPTION. It is called between Enter and
  Leave. }

function TJavaScript.Take(const Value: JSValue): TJsValue;
begin
  if JS_IsException(Value) then
    RaiseError;
  Result.Own(Self, Value);
end;

procedure TJavaScript.RaiseError;
var
  E: JSValue;
  ErrorName, ErrorMessage, Stack: string;
begin
  E := JS_GetException(FContext);
  ErrorMessage := Describe(E, ErrorName, Stack);
  JS_FreeValue(FContext, E);
  if FTimedOut then
  begin
    ErrorName := 'TimeoutError';
    ErrorMessage := 'The script ran longer than its timeout of ' + IntToStr(FTimeout) + ' ms';
  end;
  raise EJavaScriptError.CreateError(ErrorName, ErrorMessage, Stack);
end;

function TJavaScript.RawString(const Value: JSValueConst): string;
var
  P: PAnsiChar;
  Len: NativeUInt;
begin
  Len := 0;
  P := JS_ToCStringLen2(FContext, @Len, Value, False);
  if P = nil then
  begin
    JS_FreeValue(FContext, JS_GetException(FContext));
    Exit('');
  end;
  SetString(Result, P, Len);
  JS_FreeCString(FContext, P);
end;

function TJavaScript.RawProperty(const Value: JSValueConst; const Name: string): string;
var
  P: JSValue;
begin
  P := JS_GetPropertyStr(FContext, Value, PAnsiChar(Name));
  if JS_IsException(P) then
  begin
    JS_FreeValue(FContext, JS_GetException(FContext));
    Exit('');
  end;
  if JS_IsUndefined(P) then
    Result := ''
  else
    Result := RawString(P);
  JS_FreeValue(FContext, P);
end;

function TJavaScript.Describe(const Value: JSValueConst; out ErrorName, Stack: string): string;
begin
  if JS_IsError(Value) then
  begin
    ErrorName := RawProperty(Value, 'name');
    Result := RawProperty(Value, 'message');
    Stack := RawProperty(Value, 'stack');
  end
  else
  begin
    ErrorName := '';
    Result := RawString(Value);
    Stack := '';
  end;
end;

function TJavaScript.DescribeText(const Value: JSValueConst): string;
var
  ErrorName, Stack: string;
begin
  Enter;
  try
    Result := Describe(Value, ErrorName, Stack);
    if ErrorName <> '' then
      Result := ErrorName + ': ' + Result;
    if Stack <> '' then
      Result := Result + LineEnding + Stack;
  finally
    Leave;
  end;
end;

function TJavaScript.NewRaw(const Arg: TVarRec): JSValue;
var
  S: string;
begin
  case Arg.VType of
    vtInteger: Exit(JS_NewInt32(FContext, Arg.VInteger));
    vtInt64: Exit(JS_NewInt64(FContext, Arg.VInt64^));
    vtQWord: Exit(JS_NewUint64(FContext, Arg.VQWord^));
    vtBoolean: Exit(JS_NewBool(FContext, Arg.VBoolean));
    vtExtended: Exit(JS_NewFloat64(FContext, Arg.VExtended^));
    vtCurrency: Exit(JS_NewFloat64(FContext, Arg.VCurrency^));
    vtChar: S := Arg.VChar;
    vtWideChar: S := UTF8Encode(UnicodeString(Arg.VWideChar));
    vtString: S := Arg.VString^;
    vtAnsiString: S := AnsiString(Arg.VAnsiString);
    vtUnicodeString: S := UTF8Encode(UnicodeString(Arg.VUnicodeString));
    vtWideString: S := UTF8Encode(WideString(Arg.VWideString));
    vtPChar: S := Arg.VPChar;
    vtPWideChar: S := UTF8Encode(UnicodeString(Arg.VPWideChar));
    vtPointer:
      if Arg.VPointer = nil then
        Exit(JS_NULL)
      else
        raise EJavaScriptError.CreateError('', 'Only nil may be passed as a pointer, as null', '');
  else
    raise EJavaScriptError.CreateError('', 'An argument can not be converted to a JavaScript value', '');
  end;
  Result := JS_NewStringLen(FContext, PAnsiChar(S), System.Length(S));
end;

function TJavaScript.CallConst(const Func, This: JSValueConst; const Args: array of const): TJsValue;
var
  Raw: array of JSValue;
  Made, I: Integer;
begin
  Raw := nil;
  Made := 0;
  Enter;
  try
    SetLength(Raw, System.Length(Args));
    for I := 0 to High(Args) do
    begin
      Raw[I] := NewRaw(Args[I]);
      Inc(Made);
    end;
    Result := Take(JS_Call(FContext, Func, This, Made, PJSValueConst(Raw)));
  finally
    for I := 0 to Made - 1 do
      JS_FreeValue(FContext, Raw[I]);
    Leave;
  end;
end;

function TJavaScript.CallValues(const Func, This: JSValueConst; const Args: array of TJsValue): TJsValue;
var
  Raw: array of JSValue;
  I: Integer;
begin
  Raw := nil;
  SetLength(Raw, System.Length(Args));
  for I := 0 to High(Args) do
  begin
    if (Args[I].FEngine <> nil) and (Args[I].FEngine <> Self) then
      raise EJavaScriptError.CreateError('', 'A value can not be given to another engine', '');
    Raw[I] := Args[I].FValue;
  end;
  Enter;
  try
    Result := Take(JS_Call(FContext, Func, This, System.Length(Raw), PJSValueConst(Raw)));
  finally
    Leave;
  end;
end;

procedure TJavaScript.SetRaw(const Target: JSValueConst; const Name: string; const Value: TJsValue);
begin
  if (Value.FEngine <> nil) and (Value.FEngine <> Self) then
    raise EJavaScriptError.CreateError('', 'A value can not be given to another engine', '');
  Enter;
  try
    if JS_SetPropertyStr(FContext, Target, PAnsiChar(Name),
      JS_DupValue(FContext, Value.FValue)) < 0 then
      RaiseError;
  finally
    Leave;
  end;
end;

function TJavaScript.FindFile(const FileName: string): string;
begin
  if (FRoot <> '') and not IsAbsolutePath(FileName) then
    Result := PathExpand(PathCombine(FRoot, FileName))
  else
    Result := PathExpand(FileName);
end;

function TJavaScript.Allowed(const FileName: string): Boolean;
begin
  if FRoot = '' then
    Exit(True);
  Result := PathExpand(FileName).BeginsWith(PathIncludeDelimiter(PathExpand(FRoot)));
end;

procedure TJavaScript.RunPending;
var
  Ctx: JSContext;
  R: LongInt;
begin
  repeat
    R := JS_ExecutePendingJob(FRuntime, Ctx);
    if R < 0 then
      RaiseError;
  until R = 0;
end;

procedure TJavaScript.PrintText(Level: TJsPrintLevel; const Text: string);
begin
  if Assigned(FOnPrint) then
    FOnPrint(Self, Level, Text)
  else if IsConsole then
    WriteLn(Text);
end;

procedure TJavaScript.Print(Level: TJsPrintLevel; const Args: TJsArguments);
var
  Text: string;
  I: Integer;
begin
  Text := '';
  for I := 0 to Args.Count - 1 do
  begin
    if I > 0 then
      Text := Text + ' ';
    Text := Text + Args[I].AsString;
  end;
  PrintText(Level, Text);
end;

function TJavaScript.ConsoleLog(const This: TJsValue; const Args: TJsArguments): TJsValue;
begin
  Print(printLog, Args);
end;

function TJavaScript.ConsoleInfo(const This: TJsValue; const Args: TJsArguments): TJsValue;
begin
  Print(printInfo, Args);
end;

function TJavaScript.ConsoleWarn(const This: TJsValue; const Args: TJsArguments): TJsValue;
begin
  Print(printWarn, Args);
end;

function TJavaScript.ConsoleError(const This: TJsValue; const Args: TJsArguments): TJsValue;
begin
  Print(printError, Args);
end;

function TJavaScript.ConsoleDebug(const This: TJsValue; const Args: TJsArguments): TJsValue;
begin
  Print(printDebug, Args);
end;

function TJavaScript.GetGlobal: TJsValue;
begin
  Enter;
  try
    Result := Take(JS_GetGlobalObject(FContext));
  finally
    Leave;
  end;
end;

procedure TJavaScript.SetMemoryLimit(Value: Int64);
begin
  if Value < 0 then
    Value := 0;
  FMemoryLimit := Value;
  JS_SetMemoryLimit(FRuntime, FMemoryLimit);
end;

procedure TJavaScript.SetStackSize(Value: Integer);
begin
  if Value < 0 then
    Value := 0;
  FStackSize := Value;
  JS_SetMaxStackSize(FRuntime, FStackSize);
end;

function TJavaScript.Evaluate(const Source: string; const FileName: string): TJsValue;
begin
  Enter;
  try
    Result := Take(JS_Eval(FContext, PAnsiChar(Source), System.Length(Source),
      PAnsiChar(FileName), JS_EVAL_TYPE_GLOBAL));
  finally
    Leave;
  end;
end;

function TJavaScript.EvaluateFile(const FileName: string): TJsValue;
var
  Path: string;
begin
  Path := FindFile(FileName);
  if not Allowed(Path) then
    raise EJavaScriptError.CreateError('', 'The file "' + Path + '" is outside the root folder', '');
  Result := Evaluate(FileReadStr(Path), Path);
end;

{ A module is compiled, then run, which gives a promise settled once it and
  the modules it imports have run, after the jobs waiting are run }

function TJavaScript.Import(const FileName: string): TJsValue;
var
  Path, Source: string;
  F, P, R: JSValue;
  M: JSModuleDef;
begin
  Path := FindFile(FileName);
  if not Allowed(Path) then
    raise EJavaScriptError.CreateError('', 'The file "' + Path + '" is outside the root folder', '');
  Source := FileReadStr(Path);
  Enter;
  try
    F := JS_Eval(FContext, PAnsiChar(Source), System.Length(Source), PAnsiChar(Path),
      JS_EVAL_TYPE_MODULE or JS_EVAL_FLAG_COMPILE_ONLY);
    if JS_IsException(F) then
      RaiseError;
    M := JS_VALUE_GET_PTR(F);
    P := JS_EvalFunction(FContext, F);
    if JS_IsException(P) then
      RaiseError;
    try
      RunPending;
      if JS_PromiseState(FContext, P) = JS_PROMISE_REJECTED then
      begin
        R := JS_PromiseResult(FContext, P);
        JS_Throw(FContext, R);
        RaiseError;
      end;
    finally
      JS_FreeValue(FContext, P);
    end;
    Result := Take(JS_GetModuleNamespace(FContext, M));
  finally
    Leave;
  end;
end;

procedure TJavaScript.RunJobs;
begin
  Enter;
  try
    RunPending;
  finally
    Leave;
  end;
end;

procedure TJavaScript.Collect;
begin
  Enter;
  try
    JS_RunGC(FRuntime);
  finally
    Leave;
  end;
end;

function TJavaScript.NewObject: TJsValue;
begin
  Enter;
  try
    Result := Take(JS_NewObject(FContext));
  finally
    Leave;
  end;
end;

function TJavaScript.NewArray: TJsValue;
begin
  Enter;
  try
    Result := Take(JS_NewArray(FContext));
  finally
    Leave;
  end;
end;

function TJavaScript.NewString(const S: string): TJsValue;
begin
  Enter;
  try
    Result := Take(JS_NewStringLen(FContext, PAnsiChar(S), System.Length(S)));
  finally
    Leave;
  end;
end;

function TJavaScript.NewNumber(Value: Double): TJsValue;
begin
  Result.Own(Self, JS_NewFloat64(FContext, Value));
end;

function TJavaScript.NewInteger(Value: Int64): TJsValue;
begin
  Result.Own(Self, JS_NewInt64(FContext, Value));
end;

function TJavaScript.NewBoolean(Value: Boolean): TJsValue;
begin
  Result.Own(Self, JS_NewBool(FContext, Value));
end;

function TJavaScript.NewNull: TJsValue;
begin
  Result.Own(Self, JS_NULL);
end;

function TJavaScript.NewFunction(const Name: string; Func: TJsFunction; ArgCount: Integer): TJsValue;
var
  Callback: TJsCallback;
begin
  if not Assigned(Func) then
    raise EJavaScriptError.CreateError('', 'A function needs a Pascal method', '');
  Callback := TJsCallback.Create;
  Callback.Engine := Self;
  Callback.Func := Func;
  Enter;
  try
    Result := Take(JS_NewCClosure(FContext, CallbackFunc, PAnsiChar(Name), CallbackFinalize,
      ArgCount, 0, Callback));
  finally
    Leave;
  end;
end;

procedure TJavaScript.Define(const Name: string; Func: TJsFunction; ArgCount: Integer);
var
  G: TJsValue;
begin
  G := GetGlobal;
  SetRaw(G.FValue, Name, NewFunction(Name, Func, ArgCount));
end;

procedure TJavaScript.Define(const Target: TJsValue; const Name: string; Func: TJsFunction;
  ArgCount: Integer);
begin
  if Target.FEngine <> Self then
    raise EJavaScriptError.CreateError('', 'A function can only be defined on an object of this engine', '');
  SetRaw(Target.FValue, Name, NewFunction(Name, Func, ArgCount));
end;

end.
