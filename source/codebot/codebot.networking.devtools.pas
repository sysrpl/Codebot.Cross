(********************************************************)
(*                                                      *)
(*  Codebot Pascal Library                              *)
(*  http://cross.codebot.org                            *)
(*  Modified October 2026                               *)
(*                                                      *)
(********************************************************)

{ <include docs/codebot.networking.devtools.txt> }
unit Codebot.Networking.DevTools;

{$i codebot.inc}

interface

uses
  SysUtils,
  Classes,
  Codebot.System,
  Codebot.Text.Json,
  Codebot.Networking.Web,
  Codebot.Networking.WebSocket;

{ EDevToolsError is raised when the browser returns an error, a JavaScript
  exception is thrown, a call times out, or the connection is lost }

type
  EDevToolsError = class(Exception);

{ TDevToolsTarget describes a tab, frame, worker, or other target which the
  browser reports through its /json/list endpoint }

  TDevToolsTarget = record
    { The unique identifier of the target }
    Id: string;
    { The kind of target such as page, iframe, worker, service_worker, or
      background_page }
    Kind: string;
    { The title of the target }
    Title: string;
    { The url the target is showing }
    Url: string;
    { The web socket url used to debug the target }
    WebSocketUrl: string;
    { The url of the favicon of the target }
    FaviconUrl: string;
    { The identifier of the target which owns this target, if any }
    ParentId: string;
  end;

{ TDevToolsTargets is a list of targets }

  TDevToolsTargets = TArrayList<TDevToolsTarget>;

{ TDevToolsEvent is a notification sent by the browser, such as
  Page.loadEventFired or Runtime.consoleAPICalled }

  TDevToolsEvent = record
    { The name of the event in the form Domain.event }
    Method: string;
    { The parameters of the event as json }
    Params: string;
    { The time in seconds when the event was received, see TimeQuery }
    Time: Double;
  end;

{ TDevToolsEvents is a list of events }

  TDevToolsEvents = TArrayList<TDevToolsEvent>;

{ TDevToolsBrowser talks to the http endpoints of a Chromium based browser,
  such as Google Chrome, Microsoft Edge, Brave, or Chromium, which was started
  with --remote-debugging-port. It lists, opens, activates, and closes tabs.
  See also
  <link Overview.Codebot.Networking.DevTools.TDevToolsBrowser, TDevToolsBrowser members> }

  TDevToolsBrowser = class
  private
    FHost: string;
    FPort: Word;
    function Request(const Method, Path: string; out Response: string): Boolean;
    function ParseTarget(Node: TJsonNode): TDevToolsTarget;
  public
    { Create a browser connection which uses a host and debugging port }
    constructor Create(const Host: string = '127.0.0.1'; Port: Word = 9222);
    { Returns true if a browser answers on the host and port }
    function Available: Boolean;
    { The browser version information as json, or an empty string }
    function Version: string;
    { The web socket url used to debug the browser as a whole }
    function BrowserWebSocketUrl: string;
    { The full protocol description as json, which lists every domain,
      method, and event the browser supports }
    function Protocol: string;
    { Every target the browser reports }
    function Targets: TDevToolsTargets;
    { Only the targets which are pages, which are the tabs of the browser }
    function Pages: TDevToolsTargets;
    { Find a page given a spec, which may be empty for the first page that is
      not an extension or devtools page, a one based index into Pages, a
      target id, or text found in the url or title. Returns true if a page was
      found. }
    function FindPage(const Spec: string; out Target: TDevToolsTarget): Boolean;
    { Open a new tab showing a url and return its target }
    function NewPage(const Url: string; out Target: TDevToolsTarget): Boolean;
    { Bring a tab to the front }
    function ActivatePage(const Id: string): Boolean;
    { Close a tab }
    function ClosePage(const Id: string): Boolean;
    { The host where the browser listens, usually 127.0.0.1 }
    property Host: string read FHost write FHost;
    { The remote debugging port of the browser, usually 9222 }
    property Port: Word read FPort write FPort;
  end;

{ TDevToolsSession connects to one target using the Chrome DevTools Protocol.
  Call sends any protocol method, events are queued as they arrive, and the
  remaining methods are shortcuts for common tasks such as evaluating
  JavaScript, navigating, taking screenshots, and clicking on elements.
  See also
  <link Overview.Codebot.Networking.DevTools.TDevToolsSession, TDevToolsSession members> }

  TDevToolsSession = class
  private
    FSocket: TWebSocketClient;
    FTarget: TDevToolsTarget;
    FNextId: Integer;
    FEvents: TDevToolsEvents;
    FMaxEvents: Integer;
    FTimeout: LongWord;
    function GetConnected: Boolean;
    function ReadMessage(Timeout: LongWord; out Node: TJsonNode): Boolean;
    procedure QueueEvent(Node: TJsonNode);
    function ElementCenter(const Selector: string; out X, Y: Double): Boolean;
    procedure MouseClick(X, Y: Double; ClickCount: Integer);
  public
    { Create a disconnected session }
    constructor Create;
    { Disconnect and destroy the session }
    destructor Destroy; override;
    { Connect to a target using its web socket url }
    function Connect(const WebSocketUrl: string): Boolean; overload;
    { Connect to a target returned by TDevToolsBrowser }
    function Connect(const Target: TDevToolsTarget): Boolean; overload;
    { Close the connection }
    procedure Disconnect;
    { Send a protocol method with optional parameters as json and wait for the
      reply. The whole reply is returned, with the result member holding the
      values returned by the method, and the caller must free it. An error
      reply raises EDevToolsError. }
    function Call(const Method: string; const Params: string = ''): TJsonNode;
    { Send a protocol method and return its result member as json }
    function CallJson(const Method: string; const Params: string = ''): string;
    { Read messages for up to Timeout milliseconds and queue any events,
      returning the number of events queued }
    function PollEvents(Timeout: LongWord): Integer;
    { Wait up to Timeout milliseconds for an event with a method name, or any
      event when Method is empty. Queued events are searched first, and
      other events received while waiting stay queued. }
    function WaitEvent(const Method: string; out Event: TDevToolsEvent; Timeout: LongWord): Boolean;
    { Remove the oldest queued event returning false if there are none }
    function NextEvent(out Event: TDevToolsEvent): Boolean;
    { Remove all queued events }
    procedure ClearEvents;
    { Evaluate JavaScript in the page and return the result as json. Promises
      are awaited, top level await is allowed, the console utilities such as
      $ and $$ are available, and undefined is returned as the text undefined.
      A thrown exception raises EDevToolsError. }
    function Evaluate(const Expression: string; AwaitPromise: Boolean = True): string;
    { Evaluate JavaScript and return a string result as plain text, or other
      results as json }
    function EvaluateText(const Expression: string; AwaitPromise: Boolean = True): string;
    { Navigate to a url, optionally waiting for the load event }
    procedure Navigate(const Url: string; WaitForLoad: Boolean = True);
    { Reload the page, optionally waiting for the load event }
    procedure Reload(IgnoreCache: Boolean = False; WaitForLoad: Boolean = True);
    { Move back with a negative delta or forward with a positive delta through
      the history of the tab, returning false if there is no such entry }
    function History(Delta: Integer; WaitForLoad: Boolean = True): Boolean;
    { The title of the page }
    function Title: string;
    { The url of the page }
    function Url: string;
    { The outer html of the first element matching a css selector, or of the
      whole document when Selector is empty }
    function Html(const Selector: string = ''): string;
    { The visible text of the first element matching a css selector, or of the
      whole body when Selector is empty }
    function Text(const Selector: string = ''): string;
    { Returns true if an element matches a css selector }
    function Exists(const Selector: string): Boolean;
    { Wait up to Timeout milliseconds for an element to match a css selector }
    function WaitSelector(const Selector: string; Timeout: LongWord): Boolean;
    { Scroll an element into view and click its center using real mouse
      events }
    procedure Click(const Selector: string; ClickCount: Integer = 1);
    { Click a point in the viewport using real mouse events }
    procedure ClickAt(X, Y: Double; ClickCount: Integer = 1);
    { Give focus to the first element matching a css selector }
    procedure Focus(const Selector: string);
    { Insert text at the cursor as if it were typed }
    procedure InsertText(const Text: string);
    { Focus an element, optionally clear its value, and type text into it }
    procedure TypeText(const Selector, Text: string; Clear: Boolean = False);
    { Press and release a key such as Enter, Tab, Escape, Backspace, Delete,
      ArrowUp, ArrowDown, ArrowLeft, ArrowRight, Home, End, PageUp, PageDown,
      Space, or a single character }
    procedure PressKey(const Key: string);
    { Save a screenshot of the viewport, or of the whole page when FullPage is
      true. Format may be png, jpeg, or webp, and Quality applies to jpeg and
      webp. }
    procedure Screenshot(const FileName: string; FullPage: Boolean = False;
      const Format: string = 'png'; Quality: Integer = 90);
    { Save the page as a pdf, which some browsers only support when headless }
    procedure PrintPdf(const FileName: string);
    { List the scripts loaded by the page as a json array. Scripts are
      gathered until none arrive for QuietTime milliseconds. }
    function Scripts(QuietTime: LongWord = 500): string;
    { The source code of a script given its id from Scripts }
    function ScriptSource(const ScriptId: string): string;
    { The cookies of the page as a json array }
    function Cookies: string;
    { The target this session is connected to, when connected using a target }
    property Target: TDevToolsTarget read FTarget;
    { Connected is true while the session is connected }
    property Connected: Boolean read GetConnected;
    { The number of milliseconds to wait for a reply, which defaults to 30 seconds }
    property Timeout: LongWord read FTimeout write FTimeout;
    { The largest number of events kept in the queue, after which the oldest
      are dropped, which defaults to 10000 }
    property MaxEvents: Integer read FMaxEvents write FMaxEvents;
    { The queued events }
    property Events: TDevToolsEvents read FEvents;
  end;

{ Convert text to a json string literal, which is also a valid JavaScript
  string literal }
function JsQuote(const S: string): string;

implementation

uses
  Codebot.Text;

function JsQuote(const S: string): string;
begin
  Result := JsonStringEncode(S);
end;

function IsDigits(const S: string): Boolean;
var
  C: Char;
begin
  if S = '' then
    Exit(False);
  for C in S do
    if not (C in ['0'..'9']) then
      Exit(False);
  Result := True;
end;

function FloatJson(Value: Double): string;
var
  F: TFormatSettings;
begin
  F := DefaultFormatSettings;
  F.DecimalSeparator := '.';
  Result := FloatToStr(Value, F);
end;

{ TDevToolsBrowser }

constructor TDevToolsBrowser.Create(const Host: string = '127.0.0.1'; Port: Word = 9222);
begin
  inherited Create;
  FHost := Host;
  FPort := Port;
end;

function TDevToolsBrowser.Request(const Method, Path: string; out Response: string): Boolean;
var
  Client: THttpClient;
  Headers: TNamedStrings;
begin
  Response := '';
  Headers.Clear;
  Client := THttpClient.Create;
  try
    Result := Client.Send(Method, 'http://' + FHost + ':' + IntToStr(FPort) + Path, Headers) and
      (Client.Code = 200);
    Response := Client.ResponseText;
  finally
    Client.Free;
  end;
end;

function TDevToolsBrowser.ParseTarget(Node: TJsonNode): TDevToolsTarget;
begin
  Result.Id := JsonFindString(Node, 'id');
  Result.Kind := JsonFindString(Node, 'type');
  Result.Title := JsonFindString(Node, 'title');
  Result.Url := JsonFindString(Node, 'url');
  Result.WebSocketUrl := JsonFindString(Node, 'webSocketDebuggerUrl');
  Result.FaviconUrl := JsonFindString(Node, 'faviconUrl');
  Result.ParentId := JsonFindString(Node, 'parentId');
end;

function TDevToolsBrowser.Available: Boolean;
begin
  Result := Version <> '';
end;

function TDevToolsBrowser.Version: string;
begin
  if not Request('GET', '/json/version', Result) then
    Result := '';
end;

function TDevToolsBrowser.BrowserWebSocketUrl: string;
var
  N: TJsonNode;
begin
  Result := '';
  N := TJsonNode.Create;
  try
    if N.TryParse(Version) then
      Result := JsonFindString(N, 'webSocketDebuggerUrl');
  finally
    N.Free;
  end;
end;

function TDevToolsBrowser.Protocol: string;
begin
  if not Request('GET', '/json/protocol', Result) then
    Result := '';
end;

function TDevToolsBrowser.Targets: TDevToolsTargets;
var
  S: string;
  N, Item: TJsonNode;
begin
  Result.Clear;
  if not Request('GET', '/json/list', S) then
    Exit;
  N := TJsonNode.Create;
  try
    if N.TryParse(S) and (N.Kind = nkArray) then
      for Item in N do
        Result.Push(ParseTarget(Item));
  finally
    N.Free;
  end;
end;

function TDevToolsBrowser.Pages: TDevToolsTargets;
var
  All: TDevToolsTargets;
  T: TDevToolsTarget;
begin
  Result.Clear;
  All := Targets;
  for T in All do
    if T.Kind = 'page' then
      Result.Push(T);
end;

function TDevToolsBrowser.FindPage(const Spec: string; out Target: TDevToolsTarget): Boolean;
var
  List: TDevToolsTargets;
  T: TDevToolsTarget;
  I: Integer;
begin
  Result := False;
  Target := Default(TDevToolsTarget);
  List := Pages;
  if List.IsEmpty then
    Exit;
  { Extensions can open hidden pages such as offscreen documents, which the
    browser also reports as pages, so the default skips them }
  if Spec = '' then
  begin
    for T in List do
      if not (T.Url.BeginsWith('chrome-extension://') or T.Url.BeginsWith('devtools://')) then
      begin
        Target := T;
        Exit(True);
      end;
    Target := List[0];
    Exit(True);
  end;
  if IsDigits(Spec) and (Length(Spec) < 6) then
  begin
    I := StrToInt(Spec);
    if (I > 0) and (I <= List.Length) then
    begin
      Target := List[I - 1];
      Exit(True);
    end;
  end;
  for T in List do
    if T.Id.Equals(Spec, True) then
    begin
      Target := T;
      Exit(True);
    end;
  for T in List do
    if T.Url.Contains(Spec, True) or T.Title.Contains(Spec, True) then
    begin
      Target := T;
      Exit(True);
    end;
end;

function TDevToolsBrowser.NewPage(const Url: string; out Target: TDevToolsTarget): Boolean;
var
  S: string;
  N: TJsonNode;
begin
  Target := Default(TDevToolsTarget);
  { Newer browsers require the PUT method for /json/new }
  Result := Request('PUT', '/json/new?' + UrlEncode(Url), S);
  if not Result then
    Exit;
  N := TJsonNode.Create;
  try
    Result := N.TryParse(S);
    if Result then
      Target := ParseTarget(N);
  finally
    N.Free;
  end;
end;

function TDevToolsBrowser.ActivatePage(const Id: string): Boolean;
var
  S: string;
begin
  Result := Request('GET', '/json/activate/' + Id, S);
end;

function TDevToolsBrowser.ClosePage(const Id: string): Boolean;
var
  S: string;
begin
  Result := Request('GET', '/json/close/' + Id, S);
end;

{ TDevToolsSession }

constructor TDevToolsSession.Create;
const
  DefaultTimeout = 30000;
  DefaultMaxEvents = 10000;
begin
  inherited Create;
  FSocket := TWebSocketClient.Create;
  FTimeout := DefaultTimeout;
  FMaxEvents := DefaultMaxEvents;
end;

destructor TDevToolsSession.Destroy;
begin
  Disconnect;
  FSocket.Free;
  inherited Destroy;
end;

function TDevToolsSession.GetConnected: Boolean;
begin
  Result := FSocket.Connected;
end;

function TDevToolsSession.Connect(const WebSocketUrl: string): Boolean;
begin
  Disconnect;
  FTarget := Default(TDevToolsTarget);
  FTarget.WebSocketUrl := WebSocketUrl;
  { No Origin header is sent, which Chrome requires unless it was started
    with --remote-allow-origins }
  Result := FSocket.Connect(WebSocketUrl);
end;

function TDevToolsSession.Connect(const Target: TDevToolsTarget): Boolean;
begin
  Result := Connect(Target.WebSocketUrl);
  if Result then
    FTarget := Target;
end;

procedure TDevToolsSession.Disconnect;
begin
  FSocket.Close;
  FEvents.Clear;
  FNextId := 0;
end;

function TDevToolsSession.ReadMessage(Timeout: LongWord; out Node: TJsonNode): Boolean;
var
  Data: string;
begin
  Node := nil;
  case FSocket.Receive(Data, Timeout) of
    wrText, wrBinary:
      begin
        Node := TJsonNode.Create;
        if not Node.TryParse(Data) then
        begin
          FreeAndNil(Node);
          Exit(False);
        end;
        Result := True;
      end;
    wrTimeout:
      Result := False;
  else
    raise EDevToolsError.Create('The connection to the browser was closed');
  end;
end;

procedure TDevToolsSession.QueueEvent(Node: TJsonNode);
var
  Event: TDevToolsEvent;
  Params: TJsonNode;
begin
  Event.Method := JsonFindString(Node, 'method');
  if Event.Method = '' then
    Exit;
  Params := Node.Child('params');
  if Params <> nil then
    Event.Params := Params.AsJson
  else
    Event.Params := '{}';
  Event.Time := TimeQuery;
  if (FMaxEvents > 0) and (FEvents.Length >= FMaxEvents) then
    FEvents.Delete(0);
  FEvents.Push(Event);
end;

function TDevToolsSession.Call(const Method: string; const Params: string = ''): TJsonNode;
var
  Id: Integer;
  Message: string;
  Deadline, Remaining: Double;
  Node, Item: TJsonNode;
  Found: Boolean;
begin
  Result := nil;
  if not Connected then
    raise EDevToolsError.Create('Not connected to a browser target');
  Inc(FNextId);
  Id := FNextId;
  Message := '{"id":' + IntToStr(Id) + ',"method":' + JsQuote(Method);
  if Params.Trim <> '' then
    Message := Message + ',"params":' + Params;
  Message := Message + '}';
  if not FSocket.SendText(Message) then
    raise EDevToolsError.Create('Could not send ' + Method + ' to the browser');
  Deadline := TimeQuery + FTimeout / 1000;
  Node := nil;
  Found := False;
  repeat
    Remaining := Deadline - TimeQuery;
    if Remaining <= 0 then
      raise EDevToolsError.Create(Method + ' timed out');
    if not ReadMessage(Round(Remaining * 1000), Node) then
      Continue;
    Found := False;
    try
      Item := Node.Child('id');
      if Item <> nil then
      begin
        { Replies to earlier calls which timed out are skipped }
        if JsonFindNumber(Node, 'id', -1) <> Id then
          Continue;
        Item := Node.Child('error');
        if Item <> nil then
          raise EDevToolsError.Create((Method + ' failed: ' + JsonFindString(Item, 'message') +
            ' ' + JsonFindString(Item, 'data')).Trim);
        Found := True;
      end
      else
        QueueEvent(Node);
    finally
      if not Found then
        Node.Free;
    end;
  until Found;
  Result := Node;
end;

function TDevToolsSession.CallJson(const Method: string; const Params: string = ''): string;
var
  N, R: TJsonNode;
begin
  N := Call(Method, Params);
  try
    R := N.Child('result');
    if R <> nil then
      Result := R.AsJson
    else
      Result := '{}';
  finally
    N.Free;
  end;
end;

function TDevToolsSession.PollEvents(Timeout: LongWord): Integer;
var
  Deadline, Remaining: Double;
  Node: TJsonNode;
  Count: Integer;
begin
  Result := 0;
  if not Connected then
    Exit;
  Deadline := TimeQuery + Timeout / 1000;
  repeat
    Remaining := Deadline - TimeQuery;
    if Remaining < 0 then
      Remaining := 0;
    if ReadMessage(Round(Remaining * 1000), Node) then
    try
      Count := FEvents.Length;
      QueueEvent(Node);
      if FEvents.Length <> Count then
        Inc(Result);
    finally
      Node.Free;
    end;
  until TimeQuery >= Deadline;
end;

function TDevToolsSession.WaitEvent(const Method: string; out Event: TDevToolsEvent; Timeout: LongWord): Boolean;

  function TakeQueued: Boolean;
  var
    I: Integer;
  begin
    for I := 0 to FEvents.Length - 1 do
      if (Method = '') or (FEvents[I].Method = Method) then
      begin
        Event := FEvents[I];
        FEvents.Delete(I);
        Exit(True);
      end;
    Result := False;
  end;

var
  Deadline, Remaining: Double;
  Node: TJsonNode;
begin
  Event := Default(TDevToolsEvent);
  if TakeQueued then
    Exit(True);
  Result := False;
  if not Connected then
    Exit;
  Deadline := TimeQuery + Timeout / 1000;
  repeat
    Remaining := Deadline - TimeQuery;
    if Remaining < 0 then
      Remaining := 0;
    if ReadMessage(Round(Remaining * 1000), Node) then
    try
      QueueEvent(Node);
      if TakeQueued then
        Exit(True);
    finally
      Node.Free;
    end;
  until TimeQuery >= Deadline;
end;

function TDevToolsSession.NextEvent(out Event: TDevToolsEvent): Boolean;
begin
  Result := not FEvents.IsEmpty;
  if Result then
  begin
    Event := FEvents[0];
    FEvents.Delete(0);
  end
  else
    Event := Default(TDevToolsEvent);
end;

procedure TDevToolsSession.ClearEvents;
begin
  FEvents.Clear;
end;

{ Convert a reply holding a remote object to json, raising EDevToolsError if
  the reply holds an exception }

function RemoteValue(N: TJsonNode): string;
var
  R: TJsonNode;
  S: string;
begin
  if N.Find('result/exceptionDetails') <> nil then
  begin
    S := JsonFindString(N, 'result/exceptionDetails/exception/description');
    if S = '' then
      S := JsonFindString(N, 'result/exceptionDetails/text');
    raise EDevToolsError.Create(S);
  end;
  R := N.Find('result/result');
  if R = nil then
    Exit('undefined');
  if R.Child('value') <> nil then
    Result := R.Child('value').AsJson
  else if R.Child('unserializableValue') <> nil then
    Result := JsonFindString(R, 'unserializableValue')
  else if JsonFindString(R, 'type') = 'undefined' then
    Result := 'undefined'
  else
    Result := JsQuote(JsonFindString(R, 'description'));
end;

function TDevToolsSession.Evaluate(const Expression: string; AwaitPromise: Boolean = True): string;
const
  Bools: array[Boolean] of string = ('false', 'true');
var
  N: TJsonNode;
  Id, Subtype: string;
begin
  { The expression is evaluated once and its result kept by reference, because
    repl mode returns a promise value itself rather than awaiting it }
  N := Call('Runtime.evaluate', '{"expression":' + JsQuote(Expression) +
    ',"returnByValue":false,"awaitPromise":' + Bools[AwaitPromise] +
    ',"userGesture":true,"replMode":true,"includeCommandLineAPI":true,' +
    '"objectGroup":"codebot"}');
  try
    Id := JsonFindString(N, 'result/result/objectId');
    Subtype := JsonFindString(N, 'result/result/subtype');
    if (Id <> '') and (N.Find('result/exceptionDetails') = nil) then
    try
      N.Free;
      N := nil;
      if AwaitPromise and (Subtype = 'promise') then
        N := Call('Runtime.awaitPromise', '{"promiseObjectId":' + JsQuote(Id) +
          ',"returnByValue":true}')
      else
        N := Call('Runtime.callFunctionOn', '{"functionDeclaration":"function() { return this; }",' +
          '"objectId":' + JsQuote(Id) + ',"returnByValue":true}');
    finally
      Call('Runtime.releaseObjectGroup', '{"objectGroup":"codebot"}').Free;
    end;
    Result := RemoteValue(N);
  finally
    N.Free;
  end;
end;

function TDevToolsSession.EvaluateText(const Expression: string; AwaitPromise: Boolean = True): string;
begin
  Result := Evaluate(Expression, AwaitPromise);
  if (Length(Result) > 1) and (Result[1] = '"') then
    Result := JsonStringDecode(Result);
end;

procedure TDevToolsSession.Navigate(const Url: string; WaitForLoad: Boolean = True);
var
  N: TJsonNode;
  Event: TDevToolsEvent;
  S: string;
begin
  if WaitForLoad then
  begin
    Call('Page.enable').Free;
    ClearEvents;
  end;
  N := Call('Page.navigate', '{"url":' + JsQuote(Url) + '}');
  try
    S := JsonFindString(N, 'result/errorText');
    if S <> '' then
      raise EDevToolsError.Create('Navigation failed: ' + S);
  finally
    N.Free;
  end;
  if WaitForLoad then
    WaitEvent('Page.loadEventFired', Event, FTimeout);
end;

procedure TDevToolsSession.Reload(IgnoreCache: Boolean = False; WaitForLoad: Boolean = True);
const
  Bools: array[Boolean] of string = ('false', 'true');
var
  Event: TDevToolsEvent;
begin
  if WaitForLoad then
  begin
    Call('Page.enable').Free;
    ClearEvents;
  end;
  Call('Page.reload', '{"ignoreCache":' + Bools[IgnoreCache] + '}').Free;
  if WaitForLoad then
    WaitEvent('Page.loadEventFired', Event, FTimeout);
end;

function TDevToolsSession.History(Delta: Integer; WaitForLoad: Boolean = True): Boolean;
var
  N, Entries: TJsonNode;
  Event: TDevToolsEvent;
  Index, Count: Integer;
  Id: string;
begin
  N := Call('Page.getNavigationHistory');
  try
    Index := Round(JsonFindNumber(N, 'result/currentIndex')) + Delta;
    Entries := N.Find('result/entries');
    if Entries <> nil then
      Count := Entries.Count
    else
      Count := 0;
    if (Delta = 0) or (Index < 0) or (Index >= Count) then
      Exit(False);
    Id := JsonFindString(N, 'result/entries/' + IntToStr(Index) + '/id');
  finally
    N.Free;
  end;
  if WaitForLoad then
  begin
    Call('Page.enable').Free;
    ClearEvents;
  end;
  Call('Page.navigateToHistoryEntry', '{"entryId":' + Id + '}').Free;
  if WaitForLoad then
    WaitEvent('Page.loadEventFired', Event, FTimeout);
  Result := True;
end;

function TDevToolsSession.Title: string;
begin
  Result := EvaluateText('document.title');
end;

function TDevToolsSession.Url: string;
begin
  Result := EvaluateText('location.href');
end;

function TDevToolsSession.Html(const Selector: string = ''): string;
begin
  if Selector = '' then
    Exit(EvaluateText('document.documentElement.outerHTML'));
  Result := Evaluate('(() => { const e = document.querySelector(' + JsQuote(Selector) +
    '); return e ? e.outerHTML : null; })()');
  if Result = 'null' then
    raise EDevToolsError.Create('No element matches ' + Selector);
  Result := JsonStringDecode(Result);
end;

function TDevToolsSession.Text(const Selector: string = ''): string;
begin
  if Selector = '' then
    Exit(EvaluateText('document.body ? document.body.innerText : ""'));
  Result := Evaluate('(() => { const e = document.querySelector(' + JsQuote(Selector) +
    '); return e ? e.innerText : null; })()');
  if Result = 'null' then
    raise EDevToolsError.Create('No element matches ' + Selector);
  Result := JsonStringDecode(Result);
end;

function TDevToolsSession.Exists(const Selector: string): Boolean;
begin
  Result := Evaluate('document.querySelector(' + JsQuote(Selector) + ') !== null') = 'true';
end;

function TDevToolsSession.WaitSelector(const Selector: string; Timeout: LongWord): Boolean;
const
  Interval = 100;
var
  Deadline: Double;
begin
  Deadline := TimeQuery + Timeout / 1000;
  repeat
    if Exists(Selector) then
      Exit(True);
    { Waiting on the socket keeps events flowing into the queue }
    PollEvents(Interval);
  until TimeQuery >= Deadline;
  Result := Exists(Selector);
end;

function TDevToolsSession.ElementCenter(const Selector: string; out X, Y: Double): Boolean;
var
  S: string;
  N: TJsonNode;
begin
  X := 0;
  Y := 0;
  S := Evaluate('(() => { const e = document.querySelector(' + JsQuote(Selector) +
    '); if (!e) return null; e.scrollIntoView({ block: "center", inline: "center" }); ' +
    'const r = e.getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2 }; })()');
  if S = 'null' then
    Exit(False);
  N := TJsonNode.Create;
  try
    Result := N.TryParse(S);
    if Result then
    begin
      X := JsonFindNumber(N, 'x');
      Y := JsonFindNumber(N, 'y');
    end;
  finally
    N.Free;
  end;
end;

procedure TDevToolsSession.MouseClick(X, Y: Double; ClickCount: Integer);
var
  Point: string;
begin
  Point := '"x":' + FloatJson(X) + ',"y":' + FloatJson(Y);
  Call('Input.dispatchMouseEvent', '{"type":"mouseMoved",' + Point + '}').Free;
  Call('Input.dispatchMouseEvent', '{"type":"mousePressed",' + Point +
    ',"button":"left","buttons":1,"clickCount":' + IntToStr(ClickCount) + '}').Free;
  Call('Input.dispatchMouseEvent', '{"type":"mouseReleased",' + Point +
    ',"button":"left","buttons":0,"clickCount":' + IntToStr(ClickCount) + '}').Free;
end;

procedure TDevToolsSession.Click(const Selector: string; ClickCount: Integer = 1);
var
  X, Y: Double;
begin
  if not ElementCenter(Selector, X, Y) then
    raise EDevToolsError.Create('No element matches ' + Selector);
  MouseClick(X, Y, ClickCount);
end;

procedure TDevToolsSession.ClickAt(X, Y: Double; ClickCount: Integer = 1);
begin
  MouseClick(X, Y, ClickCount);
end;

procedure TDevToolsSession.Focus(const Selector: string);
begin
  if Evaluate('(() => { const e = document.querySelector(' + JsQuote(Selector) +
    '); if (!e) return false; e.focus(); return true; })()') <> 'true' then
    raise EDevToolsError.Create('No element matches ' + Selector);
end;

procedure TDevToolsSession.InsertText(const Text: string);
begin
  Call('Input.insertText', '{"text":' + JsQuote(Text) + '}').Free;
end;

procedure TDevToolsSession.TypeText(const Selector, Text: string; Clear: Boolean = False);
begin
  Focus(Selector);
  { Select the current contents so the typed text replaces them }
  if Clear then
    Evaluate('(() => { const e = document.activeElement; if (e && e.select) e.select(); ' +
      'else document.execCommand("selectAll"); })()');
  InsertText(Text);
end;

procedure TDevToolsSession.PressKey(const Key: string);
type
  TKeyInfo = record
    Name: string;
    Code: Integer;
    Text: string;
  end;
const
  Keys: array[0..13] of TKeyInfo = (
    (Name: 'Enter'; Code: 13; Text: #13),
    (Name: 'Tab'; Code: 9; Text: ''),
    (Name: 'Escape'; Code: 27; Text: ''),
    (Name: 'Backspace'; Code: 8; Text: ''),
    (Name: 'Delete'; Code: 46; Text: ''),
    (Name: 'ArrowUp'; Code: 38; Text: ''),
    (Name: 'ArrowDown'; Code: 40; Text: ''),
    (Name: 'ArrowLeft'; Code: 37; Text: ''),
    (Name: 'ArrowRight'; Code: 39; Text: ''),
    (Name: 'Home'; Code: 36; Text: ''),
    (Name: 'End'; Code: 35; Text: ''),
    (Name: 'PageUp'; Code: 33; Text: ''),
    (Name: 'PageDown'; Code: 34; Text: ''),
    (Name: 'Space'; Code: 32; Text: ' '));
var
  Name, Text, Params: string;
  Code, I: Integer;
begin
  Name := Key;
  Code := 0;
  Text := '';
  for I := Low(Keys) to High(Keys) do
    if Keys[I].Name.Equals(Key, True) then
    begin
      Name := Keys[I].Name;
      Code := Keys[I].Code;
      Text := Keys[I].Text;
      Break;
    end;
  if Code = 0 then
  begin
    if Length(Key) <> 1 then
      raise EDevToolsError.Create('Unknown key ' + Key);
    Text := Key;
    Code := Ord(UpCase(Key[1]));
  end;
  if Name = 'Space' then
    Name := ' ';
  Params := '"key":' + JsQuote(Name) + ',"windowsVirtualKeyCode":' + IntToStr(Code);
  if Text <> '' then
    Call('Input.dispatchKeyEvent', '{"type":"keyDown",' + Params + ',"text":' + JsQuote(Text) + '}').Free
  else
    Call('Input.dispatchKeyEvent', '{"type":"rawKeyDown",' + Params + '}').Free;
  Call('Input.dispatchKeyEvent', '{"type":"keyUp",' + Params + '}').Free;
end;

procedure SaveBase64(const Data, FileName: string);
begin
  if Data = '' then
    raise EDevToolsError.Create('The browser returned no data');
  Base64Decode(Data).SaveToFile(FileName);
end;

procedure TDevToolsSession.Screenshot(const FileName: string; FullPage: Boolean = False;
  const Format: string = 'png'; Quality: Integer = 90);
var
  N: TJsonNode;
  Params, Size: string;
  W, H: Double;
begin
  Params := '"format":' + JsQuote(Format.ToLower);
  if not Format.Equals('png', True) then
    Params := Params + ',"quality":' + IntToStr(Quality);
  if FullPage then
  begin
    N := Call('Page.getLayoutMetrics');
    try
      Size := 'result/cssContentSize';
      if N.Find(Size) = nil then
        Size := 'result/contentSize';
      W := JsonFindNumber(N, Size + '/width');
      H := JsonFindNumber(N, Size + '/height');
    finally
      N.Free;
    end;
    Params := Params + ',"captureBeyondViewport":true,"clip":{"x":0,"y":0,"width":' +
      FloatJson(W) + ',"height":' + FloatJson(H) + ',"scale":1}';
  end;
  N := Call('Page.captureScreenshot', '{' + Params + '}');
  try
    SaveBase64(JsonFindString(N, 'result/data'), FileName);
  finally
    N.Free;
  end;
end;

procedure TDevToolsSession.PrintPdf(const FileName: string);
var
  N: TJsonNode;
begin
  N := Call('Page.printToPDF', '{"printBackground":true}');
  try
    SaveBase64(JsonFindString(N, 'result/data'), FileName);
  finally
    N.Free;
  end;
end;

function TDevToolsSession.Scripts(QuietTime: LongWord = 500): string;
var
  List, Item: TJsonNode;
  Event: TDevToolsEvent;
begin
  ClearEvents;
  Call('Debugger.enable').Free;
  { Never let a debugger statement in the page pause it }
  Call('Debugger.setSkipAllPauses', '{"skip":true}').Free;
  { Enabling the debugger reports every script already loaded as an event,
    so gather events until they stop arriving }
  while PollEvents(QuietTime) > 0 do;
  List := TJsonNode.Create;
  try
    List.AsArray;
    while NextEvent(Event) do
      if Event.Method = 'Debugger.scriptParsed' then
      begin
        Item := List.Add;
        Item.Parse(Event.Params);
      end;
    Result := List.AsJson;
  finally
    List.Free;
  end;
  Call('Debugger.disable').Free;
end;

function TDevToolsSession.ScriptSource(const ScriptId: string): string;
var
  N: TJsonNode;
begin
  Call('Debugger.enable').Free;
  Call('Debugger.setSkipAllPauses', '{"skip":true}').Free;
  try
    N := Call('Debugger.getScriptSource', '{"scriptId":' + JsQuote(ScriptId) + '}');
    try
      Result := JsonFindString(N, 'result/scriptSource');
    finally
      N.Free;
    end;
  finally
    Call('Debugger.disable').Free;
    ClearEvents;
  end;
end;

function TDevToolsSession.Cookies: string;
var
  N, R: TJsonNode;
begin
  N := Call('Network.getCookies');
  try
    R := N.Find('result/cookies');
    if R <> nil then
      Result := R.AsJson
    else
      Result := '[]';
  finally
    N.Free;
  end;
end;

end.
