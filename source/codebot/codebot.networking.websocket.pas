(********************************************************)
(*                                                      *)
(*  Codebot Pascal Library                              *)
(*  http://cross.codebot.org                            *)
(*  Modified October 2026                               *)
(*                                                      *)
(********************************************************)

{ <include docs/codebot.networking.websocket.txt> }
unit Codebot.Networking.WebSocket;

{$i codebot.inc}

interface

uses
  SysUtils,
  Classes,
  Codebot.System,
  Codebot.Networking,
  Codebot.Networking.Web;

{ WaitForever can be passed as a timeout to wait without a time limit }

const
  WaitForever = High(LongWord);

{ TWebSocketResult is returned by TWebSocketClient.Receive }

type
  TWebSocketResult = (
    { A complete text message was received }
    wrText,
    { A complete binary message was received }
    wrBinary,
    { No message arrived before the timeout period ended }
    wrTimeout,
    { The connection was closed by either side or failed }
    wrClosed);

{ TWebSocketClient connects to a web socket server using the ws or wss
  protocols and sends and receives whole text or binary messages. Ping frames
  are answered automatically and fragmented messages are joined together.
  See also
  <link Overview.Codebot.Networking.WebSocket.TWebSocketClient, TWebSocketClient members> }

  TWebSocketClient = class
  private
    FSocket: TSocket;
    FUrl: string;
    FPending: string;
    FPendingIndex: Integer;
    FResponseHeader: THttpResponseHeader;
    FCloseSent: Boolean;
    FCloseCode: Word;
    FCloseReason: string;
    FTimeout: LongWord;
    FMaxMessageSize: LongWord;
    FUserAgent: string;
    function GetConnected: Boolean;
    function ReadBytes(var Buffer; Size: LongWord): Boolean;
    function WaitData(Timeout: LongWord): Boolean;
    function ReadFrame(out Fin: Boolean; out Opcode: Byte; out Payload: string): Boolean;
    function WriteFrame(Opcode: Byte; const Payload: string): Boolean;
    procedure Shutdown(Code: Word; const Reason: string);
  public
    { Create a disconnected web socket client }
    constructor Create;
    { Close the connection and destroy the client }
    destructor Destroy; override;
    { Connect to a ws:// or wss:// url and perform the opening handshake.
      Origin is sent only when it is not empty, and Headers are added to the
      handshake request. Returns true if the server accepted the upgrade. }
    function Connect(const Url: string; const Origin: string = ''): Boolean; overload;
    function Connect(const Url: string; const Origin: string; const Headers: TNamedStrings): Boolean; overload;
    { Send a close frame with a status code and reason, then close the
      connection }
    procedure Close(Code: Word = 1000; const Reason: string = '');
    { Send a text message, which should be utf8 encoded }
    function SendText(const Text: string): Boolean;
    { Send a binary message }
    function SendBinary(const Data: string): Boolean; overload;
    { Send a binary message from a buffer }
    function SendBinary(var Buffer; Size: LongWord): Boolean; overload;
    { Send a ping frame with optional data }
    function Ping(const Data: string = ''): Boolean;
    { Wait up to Timeout milliseconds for a whole message to arrive. Use
      WaitForever to wait forever, or zero to return at once when no message
      has started arriving. }
    function Receive(out Data: string; Timeout: LongWord = WaitForever): TWebSocketResult;
    { Connected is true after a successful handshake until the connection
      closes }
    property Connected: Boolean read GetConnected;
    { The url passed to Connect }
    property Url: string read FUrl;
    { The response header returned by the server during the handshake }
    property ResponseHeader: THttpResponseHeader read FResponseHeader;
    { The status code of the close frame received from the server, or zero }
    property CloseCode: Word read FCloseCode;
    { The reason text of the close frame received from the server }
    property CloseReason: string read FCloseReason;
    { The number of milliseconds to wait for the rest of a frame once it has
      started arriving, which defaults to 10 seconds }
    property Timeout: LongWord read FTimeout write FTimeout;
    { The largest message in bytes the client accepts before it closes the
      connection, which defaults to 512 megabytes }
    property MaxMessageSize: LongWord read FMaxMessageSize write FMaxMessageSize;
    { The user agent sent with the handshake, which is left out when empty }
    property UserAgent: string read FUserAgent write FUserAgent;
  end;

{ WebSocketAccept computes the Sec-WebSocket-Accept value a server must return
  for a Sec-WebSocket-Key value }
function WebSocketAccept(const Key: string): string;

implementation

uses
  Codebot.Text,
  Codebot.Cryptography;

const
  { Frame opcodes defined by RFC 6455 }
  OpContinuation = $0;
  OpText = $1;
  OpBinary = $2;
  OpClose = $8;
  OpPing = $9;
  OpPong = $A;
  { The guid every web socket server appends to the key before hashing }
  WebSocketGuid = '258EAFA5-E914-47DA-95CA-C5AB0DC85B11';

function WebSocketAccept(const Key: string): string;
begin
  Result := HashString(hashSHA1, Key + WebSocketGuid).AsBase64;
end;

function RandomBytes(Count: Integer): string;
var
  I: Integer;
begin
  SetLength(Result, Count);
  for I := 1 to Count do
    Result[I] := Chr(Random(256));
end;

{ TWebSocketClient }

constructor TWebSocketClient.Create;
const
  DefaultTimeout = 10000;
  DefaultMaxMessageSize = 512 * 1024 * 1024;
begin
  inherited Create;
  Randomize;
  FSocket := TSocket.Create;
  FTimeout := DefaultTimeout;
  FMaxMessageSize := DefaultMaxMessageSize;
end;

destructor TWebSocketClient.Destroy;
begin
  Close;
  FSocket.Free;
  inherited Destroy;
end;

function TWebSocketClient.GetConnected: Boolean;
begin
  Result := FSocket.Connected and FResponseHeader.Valid;
end;

function TWebSocketClient.Connect(const Url: string; const Origin: string = ''): Boolean;
var
  Headers: TNamedStrings;
begin
  Headers.Clear;
  Result := Connect(Url, Origin, Headers);
end;

function TWebSocketClient.Connect(const Url: string; const Origin: string;
  const Headers: TNamedStrings): Boolean;
var
  U: TUrl;
  Key, Request, Buffer, Data: string;
  I: Integer;
begin
  Result := False;
  Shutdown(0, '');
  FUrl := Url;
  FCloseCode := 0;
  FCloseReason := '';
  U := TUrl.Create(Url);
  if not U.Valid then
    Exit;
  FSocket.Secure := U.Secure;
  FSocket.Timeout := FTimeout;
  if not FSocket.Connect(U.Domain, U.Port) then
    Exit;
  Key := Base64Encode(RandomBytes(16));
  Request :=
    'GET ' + U.Resource + ' HTTP/1.1'#13#10 +
    'Host: ' + HttpHost(U) + #13#10 +
    'Upgrade: websocket'#13#10 +
    'Connection: Upgrade'#13#10 +
    'Sec-WebSocket-Key: ' + Key + #13#10 +
    'Sec-WebSocket-Version: 13'#13#10;
  { Chrome refuses DevTools connections which send an Origin header unless it
    was started with --remote-allow-origins, so Origin is optional }
  if Origin <> '' then
    Request := Request + 'Origin: ' + Origin + #13#10;
  if FUserAgent <> '' then
    Request := Request + 'User-Agent: ' + FUserAgent + #13#10;
  for I := 0 to Headers.Count - 1 do
    Request := Request + Headers.Names[I] + ': ' + Headers.ValueByIndex[I] + #13#10;
  Request := Request + #13#10;
  if not FSocket.WriteAll(Pointer(Request)^, Length(Request)) then
  begin
    FSocket.Close;
    Exit;
  end;
  Buffer := '';
  repeat
    if not FSocket.Wait(FTimeout) then
    begin
      FSocket.Close;
      Exit;
    end;
    if FSocket.Read(Data) < 1 then
    begin
      FSocket.Close;
      Exit;
    end;
    Buffer := Buffer + Data;
  until FResponseHeader.Extract(Buffer);
  if (FResponseHeader.Code <> 101) or
    (FResponseHeader.Keys.Values['Sec-WebSocket-Accept'] <> WebSocketAccept(Key)) then
  begin
    FResponseHeader.Valid := False;
    FSocket.Close;
    Exit;
  end;
  { Frames sent right after the handshake may have arrived with the header }
  FPending := Buffer;
  FPendingIndex := 1;
  FCloseSent := False;
  Result := True;
end;

procedure TWebSocketClient.Shutdown(Code: Word; const Reason: string);
var
  S: string;
begin
  if Connected and (not FCloseSent) and (Code > 0) then
  begin
    FCloseSent := True;
    S := Chr(Code shr 8) + Chr(Code and $FF) + Reason;
    WriteFrame(OpClose, S);
  end;
  FSocket.Close;
  FResponseHeader.Clear;
  FPending := '';
  FPendingIndex := 1;
end;

procedure TWebSocketClient.Close(Code: Word = 1000; const Reason: string = '');
begin
  Shutdown(Code, Reason);
end;

function TWebSocketClient.ReadBytes(var Buffer; Size: LongWord): Boolean;
var
  B: PByte;
  Count: LongWord;
begin
  if Size = 0 then
    Exit(True);
  B := @Buffer;
  Count := Length(FPending) - FPendingIndex + 1;
  if Count > 0 then
  begin
    if Count > Size then
      Count := Size;
    Move(FPending[FPendingIndex], B^, Count);
    Inc(FPendingIndex, Count);
    if FPendingIndex > Length(FPending) then
    begin
      FPending := '';
      FPendingIndex := 1;
    end;
    Inc(B, Count);
    Dec(Size, Count);
  end;
  if Size = 0 then
    Exit(True);
  FSocket.Timeout := FTimeout;
  Result := FSocket.ReadAll(B^, Size);
end;

function TWebSocketClient.WaitData(Timeout: LongWord): Boolean;
begin
  if FPendingIndex <= Length(FPending) then
    Exit(True);
  Result := FSocket.Wait(Timeout);
end;

function TWebSocketClient.ReadFrame(out Fin: Boolean; out Opcode: Byte; out Payload: string): Boolean;
var
  Header: array[0..1] of Byte;
  Ext: array[0..7] of Byte;
  Mask: array[0..3] of Byte;
  Masked: Boolean;
  Size: QWord;
  I: Integer;
begin
  Result := False;
  Fin := False;
  Opcode := 0;
  Payload := '';
  if not ReadBytes(Header, 2) then
    Exit;
  Fin := Header[0] and $80 <> 0;
  Opcode := Header[0] and $0F;
  Masked := Header[1] and $80 <> 0;
  Size := Header[1] and $7F;
  if Size = 126 then
  begin
    if not ReadBytes(Ext, 2) then
      Exit;
    Size := QWord(Ext[0]) shl 8 or Ext[1];
  end
  else if Size = 127 then
  begin
    if not ReadBytes(Ext, 8) then
      Exit;
    Size := 0;
    for I := 0 to 7 do
      Size := Size shl 8 or Ext[I];
  end;
  if Size > FMaxMessageSize then
    Exit;
  if Masked and (not ReadBytes(Mask, 4)) then
    Exit;
  SetLength(Payload, Size);
  if (Size > 0) and (not ReadBytes(Payload[1], Size)) then
    Exit;
  if Masked then
    for I := 1 to Length(Payload) do
      Payload[I] := Chr(Ord(Payload[I]) xor Mask[(I - 1) and 3]);
  Result := True;
end;

function TWebSocketClient.WriteFrame(Opcode: Byte; const Payload: string): Boolean;
var
  Frame: string;
  Mask: string;
  Size: QWord;
  Start, I: Integer;
begin
  if not FSocket.Connected then
    Exit(False);
  Size := Length(Payload);
  { Every frame is final, and frames sent by a client must be masked }
  Frame := Chr($80 or Opcode);
  if Size < 126 then
    Frame := Frame + Chr($80 or Size)
  else if Size <= $FFFF then
    Frame := Frame + Chr($80 or 126) + Chr(Size shr 8) + Chr(Size and $FF)
  else
  begin
    Frame := Frame + Chr($80 or 127);
    for I := 7 downto 0 do
      Frame := Frame + Chr((Size shr (I * 8)) and $FF);
  end;
  Mask := RandomBytes(4);
  Frame := Frame + Mask;
  Start := Length(Frame);
  SetLength(Frame, Start + Length(Payload));
  for I := 1 to Length(Payload) do
    Frame[Start + I] := Chr(Ord(Payload[I]) xor Ord(Mask[((I - 1) and 3) + 1]));
  FSocket.Timeout := FTimeout;
  Result := FSocket.WriteAll(Pointer(Frame)^, Length(Frame));
end;

function TWebSocketClient.SendText(const Text: string): Boolean;
begin
  Result := Connected and WriteFrame(OpText, Text);
end;

function TWebSocketClient.SendBinary(const Data: string): Boolean;
begin
  Result := Connected and WriteFrame(OpBinary, Data);
end;

function TWebSocketClient.SendBinary(var Buffer; Size: LongWord): Boolean;
var
  S: string;
begin
  SetLength(S, Size);
  if Size > 0 then
    Move(Buffer, S[1], Size);
  Result := SendBinary(S);
end;

function TWebSocketClient.Ping(const Data: string = ''): Boolean;
begin
  Result := Connected and WriteFrame(OpPing, Data);
end;

function TWebSocketClient.Receive(out Data: string; Timeout: LongWord = WaitForever): TWebSocketResult;
var
  Deadline, Remaining: Double;
  Fin: Boolean;
  Opcode, MessageOpcode: Byte;
  Payload: string;
  Wait: LongWord;
begin
  Data := '';
  if not Connected then
    Exit(wrClosed);
  if Timeout = WaitForever then
    Deadline := 0
  else
    Deadline := TimeQuery + Timeout / 1000;
  MessageOpcode := OpContinuation;
  while True do
  begin
    { Only wait for the start of a message, as the remaining frames of a
      fragmented message are read using the frame timeout }
    if MessageOpcode = OpContinuation then
    begin
      if Timeout = WaitForever then
        Wait := WaitForever
      else
      begin
        Remaining := Deadline - TimeQuery;
        if Remaining < 0 then
          Remaining := 0;
        Wait := Round(Remaining * 1000);
      end;
      if not WaitData(Wait) then
        Exit(wrTimeout);
    end;
    if not ReadFrame(Fin, Opcode, Payload) then
    begin
      Shutdown(1009, '');
      Exit(wrClosed);
    end;
    case Opcode of
      OpPing:
        WriteFrame(OpPong, Payload);
      OpPong: ;
      OpClose:
        begin
          if Length(Payload) >= 2 then
          begin
            FCloseCode := Ord(Payload[1]) shl 8 or Ord(Payload[2]);
            FCloseReason := Copy(Payload, 3, Length(Payload) - 2);
          end;
          Shutdown(1000, '');
          Exit(wrClosed);
        end;
      OpText, OpBinary:
        begin
          MessageOpcode := Opcode;
          Data := Payload;
        end;
      OpContinuation:
        begin
          if MessageOpcode = OpContinuation then
          begin
            Shutdown(1002, '');
            Exit(wrClosed);
          end;
          if QWord(Length(Data)) + QWord(Length(Payload)) > FMaxMessageSize then
          begin
            Shutdown(1009, '');
            Exit(wrClosed);
          end;
          Data := Data + Payload;
        end;
    else
      Shutdown(1002, '');
      Exit(wrClosed);
    end;
    if Fin and (Opcode in [OpText, OpBinary, OpContinuation]) then
      if MessageOpcode = OpText then
        Exit(wrText)
      else
        Exit(wrBinary);
  end;
end;

end.
