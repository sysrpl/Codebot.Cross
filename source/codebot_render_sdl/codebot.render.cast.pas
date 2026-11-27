(********************************************************)
(*                                                      *)
(*  Codebot Pascal Library                              *)
(*  http://cross.codebot.org                            *)
(*  Modified November 2026                              *)
(*                                                      *)
(********************************************************)

{ Codebot.Render.Cast streams the frames and sound of a program to a server
  which shares them, such as with a TV. TApplication uses it when Casting is
  set to True.

  Each frame is scaled on the graphics card to a fixed size, turned into NV12,
  the form of YUV video encoders take, and read back a frame later so the
  program never waits on it. The frames and the sound sent to the audio device
  are given to ffmpeg, which encodes them as H.264 and AAC in fragmented MP4
  and sends that to the server at 127.0.0.1:9026. ffmpeg encodes on a graphics
d  card through VA-API when one can, and with libx264 otherwise.

  ffmpeg reads the frames from 127.0.0.1:9027 and the sound from
  127.0.0.1:9028, where it listens once it has started. }
unit Codebot.Render.Cast;

{$i ../codebot_render/render.inc}

{ OpenGL ES 2.0 has no pixel buffers or framebuffer blits, and casting is
  then not available }

{$if defined(glesapi) and not defined(gles30)}
  {$define nocast}
{$endif}

interface

uses
  SysUtils, Math,
  Codebot.System,
  Classes, SyncObjs, Process,
  Codebot.OpenGL,
  Codebot.Hardware,
  Codebot.Networking;

{ TGameCast is one stream of frames and sound. It is created and used on the
  thread which owns the OpenGL context, and must be freed there while the
  context is current, as it deletes the OpenGL objects it made. }

type
  TCastVideoThread = class;
  TCastAudioThread = class;

  TGameCast = class
  private
    FWidth: Integer;
    FHeight: Integer;
    FFrameRate: Integer;
    FPort: Word;
    FFailed: Boolean;
    FReady: Boolean;
    FClock: IStopwatch;
    FNextTime: Double;
    FProcess: TProcess;
    FVideo: TCastVideoThread;
    FAudio: TCastAudioThread;
    FListening: Boolean;
    FSourceWidth: Integer;
    FSourceHeight: Integer;
    FSourceFramebuffer: GLuint;
    FSourceTexture: GLuint;
    FYuvFramebuffer: GLuint;
    FYuvTexture: GLuint;
    FProgram: GLuint;
    FVertexArray: GLuint;
    FSourceLocation: GLint;
    FAreaLocation: GLint;
    FSizeLocation: GLint;
    FPack: array[0..1] of GLuint;
    FPacked: array[0..1] of Boolean;
    FPackIndex: Integer;
    function YuvSize: Integer;
    function CreateObjects: Boolean;
    procedure DestroyObjects;
    procedure SizeSource(W, H: Integer);
    procedure Convert(W, H: Integer);
    procedure Fail(const Reason: string);
    procedure Stop;
  public
    constructor Create;
    destructor Destroy; override;
    { Start ffmpeg and the threads which feed it. It returns False if ffmpeg
      could not be started. }
    function Start: Boolean;
    { Capture the frame drawn to the window, which is W by H pixels, when it
      is time for the next frame of the stream. Call it after a frame is
      drawn and before the buffers are swapped. }
    procedure Capture(W, H: Integer);
    { Active is False once the stream has stopped, such as when ffmpeg could
      not reach the server or has ended }
    function Active: Boolean;
    { The size of the frames streamed, 1920 by 1080 by default. Set before
      Start. }
    property Width: Integer read FWidth write FWidth;
    property Height: Integer read FHeight write FHeight;
    { The most frames streamed each second, 30 by default. Set before Start. }
    property FrameRate: Integer read FFrameRate write FFrameRate;
    { The port of the server on 127.0.0.1, 9026 by default. ffmpeg listens on
      the two ports after it. Set before Start. }
    property Port: Word read FPort write FPort;
  end;

{ TCastVideoThread sends frames to ffmpeg. Only the newest frame posted is
  kept, so frames are dropped rather than the program waiting when ffmpeg
  falls behind. }

  TCastVideoThread = class(TThread)
  private
    FPort: Word;
    FSize: Integer;
    FLock: TCriticalSection;
    FSignal: TEvent;
    FPosted: Pointer;
    FSending: Pointer;
    FHasPost: Boolean;
    FFailed: Boolean;
  protected
    procedure Execute; override;
  public
    constructor Create(Port: Word; Size: Integer);
    destructor Destroy; override;
    { Copy a frame of Size bytes to be sent, replacing one not sent yet }
    procedure Post(Data: Pointer);
    { Ask the thread to stop }
    procedure Stop;
    { True if ffmpeg could not be reached or stopped reading }
    property Failed: Boolean read FFailed;
  end;

{ TCastAudioThread sends the sound of the program to ffmpeg at the pace of
  the clock. Silence fills in when no sound arrives, such as while audio is
  paused, and sound arriving well ahead of the clock is dropped, so the sound
  stays with the frames. }

  TCastAudioThread = class(TThread)
  private
    FPort: Word;
    FRing: array of SmallInt;
    FRingFrames: Int64;
    FHead: Int64;
    FTail: Int64;
    FFailed: Boolean;
  protected
    procedure Execute; override;
  public
    constructor Create(Port: Word);
    { Output is assigned to Audio.OnOutput and runs on the audio thread }
    procedure Output(Sender: TObject; Samples: PSmallInt; Count: Integer);
    { Ask the thread to stop }
    procedure Stop;
    { True if ffmpeg could not be reached or stopped reading }
    property Failed: Boolean read FFailed;
  end;

implementation

const
  { How long the threads try to reach ffmpeg while it starts }
  ConnectTimeout = 10;

{ Connect a blocking socket to ffmpeg, trying until it listens, the thread is
  asked to stop, or the time runs out }

function ConnectFFmpeg(Socket: TSocket; Port: Word; Thread: TThread): Boolean;
var
  Clock: IStopwatch;
begin
  Result := False;
  Clock := StopwatchCreate;
  Socket.Blocking := True;
  while not Thread.CheckTerminated do
  begin
    if Socket.Connect('127.0.0.1', Port) then
      Exit(True);
    if Clock.Calculate > ConnectTimeout then
      Exit(False);
    Sleep(50);
  end;
end;

{ TCastVideoThread }

constructor TCastVideoThread.Create(Port: Word; Size: Integer);
begin
  FPort := Port;
  FSize := Size;
  FLock := TCriticalSection.Create;
  FSignal := TEvent.Create(nil, False, False, '');
  FPosted := GetMem(Size);
  FSending := GetMem(Size);
  inherited Create(False);
end;

destructor TCastVideoThread.Destroy;
begin
  inherited Destroy;
  FreeMem(FSending);
  FreeMem(FPosted);
  FSignal.Free;
  FLock.Free;
end;

procedure TCastVideoThread.Post(Data: Pointer);
begin
  FLock.Enter;
  try
    Move(Data^, FPosted^, FSize);
    FHasPost := True;
  finally
    FLock.Leave;
  end;
  FSignal.SetEvent;
end;

procedure TCastVideoThread.Stop;
begin
  Terminate;
  FSignal.SetEvent;
end;

procedure TCastVideoThread.Execute;
var
  Socket: TSocket;
  Swap: Pointer;
  Take: Boolean;
begin
  Socket := TSocket.Create;
  try
    if not ConnectFFmpeg(Socket, FPort, Self) then
    begin
      FFailed := not Terminated;
      Exit;
    end;
    while not Terminated do
    begin
      FSignal.WaitFor(100);
      if Terminated then
        Break;
      FLock.Enter;
      try
        Take := FHasPost;
        if Take then
        begin
          Swap := FPosted;
          FPosted := FSending;
          FSending := Swap;
          FHasPost := False;
        end;
      finally
        FLock.Leave;
      end;
      if Take and (not Socket.WriteAll(FSending^, FSize)) then
      begin
        FFailed := True;
        Break;
      end;
    end;
  finally
    Socket.Free;
  end;
end;

{ TCastAudioThread }

constructor TCastAudioThread.Create(Port: Word);
begin
  FPort := Port;
  { One second of sound can wait to be sent }
  FRingFrames := DefSampleRate;
  SetLength(FRing, FRingFrames * DefChannels);
  inherited Create(False);
end;

{ The ring is written only here and read only by Execute. Sound which does
  not fit is dropped, as the audio thread must never wait. }

procedure TCastAudioThread.Output(Sender: TObject; Samples: PSmallInt; Count: Integer);
var
  Head, I, J: Int64;
begin
  Head := FHead;
  ReadBarrier;
  if Count > FRingFrames - (Head - FTail) then
    Exit;
  J := (Head mod FRingFrames) * DefChannels;
  for I := 0 to Count * DefChannels - 1 do
  begin
    FRing[J] := Samples[I];
    Inc(J);
    if J = FRingFrames * DefChannels then
      J := 0;
  end;
  WriteBarrier;
  FHead := Head + Count;
end;

procedure TCastAudioThread.Stop;
begin
  Terminate;
end;

procedure TCastAudioThread.Execute;
var
  Socket: TSocket;
  Clock: IStopwatch;
  Buffer: array of SmallInt;
  Written, Due, Behind, Ahead, Head, Count, I, J: Int64;
begin
  Socket := TSocket.Create;
  try
    if not ConnectFFmpeg(Socket, FPort, Self) then
    begin
      FFailed := not Terminated;
      Exit;
    end;
    SetLength(Buffer, FRingFrames * DefChannels);
    Behind := DefSampleRate div 10;
    Ahead := DefSampleRate div 4;
    Clock := StopwatchCreate;
    Written := 0;
    while not Terminated do
    begin
      Due := Round(Clock.Calculate * DefSampleRate);
      Head := FHead;
      ReadBarrier;
      Count := Head - FTail;
      if Count > 0 then
      begin
        if Written > Due + Ahead then
          FTail := Head
        else
        begin
          J := (FTail mod FRingFrames) * DefChannels;
          for I := 0 to Count * DefChannels - 1 do
          begin
            Buffer[I] := FRing[J];
            Inc(J);
            if J = FRingFrames * DefChannels then
              J := 0;
          end;
          WriteBarrier;
          FTail := Head;
          if not Socket.WriteAll(Buffer[0], Count * DefChannels * SizeOf(SmallInt)) then
          begin
            FFailed := True;
            Break;
          end;
          Inc(Written, Count);
        end;
      end;
      { The program has fallen behind, so silence fills the gap }
      if Written < Due - Behind then
      begin
        Count := Min(Due - Written, FRingFrames);
        FillChar(Buffer[0], Count * DefChannels * SizeOf(SmallInt), 0);
        if not Socket.WriteAll(Buffer[0], Count * DefChannels * SizeOf(SmallInt)) then
        begin
          FFailed := True;
          Break;
        end;
        Inc(Written, Count);
      end;
      Sleep(10);
    end;
  finally
    Socket.Free;
  end;
end;

{ VA-API encoders }

type
  TVaapiEncoder = record
    Found: Boolean;
    Device: string;
    LowPower: Boolean;
  end;

{ Find the first render device which can encode H.264 through VA-API, asking
  vainfo what each can do. Some, such as recent Intel graphics, offer only
  the low power encoder, which ffmpeg must then be told to use. }

function FindVaapiEncoder: TVaapiEncoder;
var
  Device, Output, Line: string;
  Full, Low: Boolean;
  I: Integer;
begin
  Result := Default(TVaapiEncoder);
  for I := 128 to 135 do
  begin
    Device := '/dev/dri/renderD' + IntToStr(I);
    if not FileExists(Device) then
      Continue;
    Output := '';
    if not RunCommand('vainfo', ['--display', 'drm', '--device', Device], Output, [poStderrToOutPut]) then
      Continue;
    Full := False;
    Low := False;
    for Line in Output.Lines do
      if Line.Contains('VAProfileH264') then
        if Line.Contains('VAEntrypointEncSliceLP') then
          Low := True
        else if Line.Contains('VAEntrypointEncSlice') then
          Full := True;
    if Full or Low then
    begin
      Result.Found := True;
      Result.Device := Device;
      Result.LowPower := not Full;
      Exit;
    end;
  end;
end;

{ Shaders }

const
{$if defined(gles30)}
  ShaderHeader = '#version 300 es'#10'precision highp float;'#10;
{$elseif defined(gl33)}
  ShaderHeader = '#version 330 core'#10;
{$else}
  ShaderHeader = '#version 140'#10;
{$endif}

  { A triangle covering the whole target, made without vertex data }
  VertexSource =
    'void main()'#10 +
    '{'#10 +
    '  vec2 p = vec2(float((gl_VertexID << 1) & 2), float(gl_VertexID & 2));'#10 +
    '  gl_Position = vec4(p * 2.0 - 1.0, 0.0, 1.0);'#10 +
    '}'#10;

  { The target is one channel, Size.x wide and Size.y * 1.5 high. Its rows,
    which glReadPixels returns from the bottom up, are the rows of the NV12
    frame from the top down: Size.y rows of luma, then Size.y / 2 rows of
    blue and red difference pairs, each for a block of 2 by 2 pixels. The
    picture is placed in Area, given in target pixels from the top left, and
    the rest is black. Values use the limited range of BT.709 HD video. }
  FragmentSource =
    'uniform sampler2D Source;'#10 +
    'uniform vec4 Area;'#10 +
    'uniform vec2 Size;'#10 +
    'out vec4 Color;'#10 +
    'vec3 Pixel(vec2 p)'#10 +
    '{'#10 +
    '  vec2 t = (p - Area.xy) / Area.zw;'#10 +
    '  if (t.x < 0.0 || t.y < 0.0 || t.x > 1.0 || t.y > 1.0)'#10 +
    '    return vec3(0.0);'#10 +
    '  return texture(Source, vec2(t.x, 1.0 - t.y)).rgb;'#10 +
    '}'#10 +
    'void main()'#10 +
    '{'#10 +
    '  const vec3 Luma = vec3(0.2126, 0.7152, 0.0722);'#10 +
    '  float x = floor(gl_FragCoord.x);'#10 +
    '  float r = floor(gl_FragCoord.y);'#10 +
    '  float v;'#10 +
    '  if (r < Size.y)'#10 +
    '  {'#10 +
    '    vec3 c = Pixel(vec2(x + 0.5, r + 0.5));'#10 +
    '    v = (16.0 + 219.0 * dot(c, Luma)) / 255.0;'#10 +
    '  }'#10 +
    '  else'#10 +
    '  {'#10 +
    '    vec3 c = Pixel(vec2(floor(x / 2.0) * 2.0 + 1.0, (r - Size.y) * 2.0 + 1.0));'#10 +
    '    float y = dot(c, Luma);'#10 +
    '    if (mod(x, 2.0) < 1.0)'#10 +
    '      v = (128.0 + 224.0 * (c.b - y) / 1.8556) / 255.0;'#10 +
    '    else'#10 +
    '      v = (128.0 + 224.0 * (c.r - y) / 1.5748) / 255.0;'#10 +
    '  }'#10 +
    '  Color = vec4(v, 0.0, 0.0, 1.0);'#10 +
    '}'#10;

function CompileShader(Kind: GLenum; const Source: string; out Shader: GLuint): string;
var
  S: string;
  P: PGLchar;
  Status, Size: GLint;
begin
  Result := '';
  S := ShaderHeader + Source;
  P := PGLchar(S);
  Shader := glCreateShader(Kind);
  glShaderSource(Shader, 1, @P, nil);
  glCompileShader(Shader);
  glGetShaderiv(Shader, GL_COMPILE_STATUS, @Status);
  if Status <> GL_FALSE then
    Exit;
  glGetShaderiv(Shader, GL_INFO_LOG_LENGTH, @Size);
  SetLength(Result, Max(Size, 1));
  glGetShaderInfoLog(Shader, Size, nil, PGLchar(Result));
  Result := 'Shader: ' + Result.Trim;
  glDeleteShader(Shader);
  Shader := 0;
end;

{ TGameCast }

constructor TGameCast.Create;
begin
  inherited Create;
  FWidth := 1920;
  FHeight := 1080;
  FFrameRate := 30;
  FPort := 9026;
end;

destructor TGameCast.Destroy;
begin
  Stop;
  DestroyObjects;
  inherited Destroy;
end;

function TGameCast.YuvSize: Integer;
begin
  Result := FWidth * FHeight * 3 div 2;
end;

procedure TGameCast.Fail(const Reason: string);
begin
  if not FFailed then
    WriteLn('Casting stopped: ', Reason);
  FFailed := True;
end;

function TGameCast.Start: Boolean;
var
  Vaapi: TVaapiEncoder;
  Keyframes, Rate, Size: string;

  procedure Add(const Args: array of string);
  var
    S: string;
  begin
    for S in Args do
      FProcess.Parameters.Add(S);
  end;

begin
  Result := False;
  if FProcess <> nil then
    Exit(not FFailed);
  {$ifdef nocast}
  Fail('OpenGL ES 3.0 is needed');
  Exit;
  {$endif}
  FWidth := FWidth and not 1;
  FHeight := FHeight and not 1;
  FFrameRate := EnsureRange(FFrameRate, 1, 60);
  Keyframes := IntToStr(Max(1, FFrameRate div 3));
  Rate := IntToStr(FFrameRate);
  Size := Format('%dx%d', [FWidth, FHeight]);
  Vaapi := FindVaapiEncoder;
  FProcess := TProcess.Create(nil);
  FProcess.Executable := 'ffmpeg';
  Add(['-hide_banner', '-nostdin', '-loglevel', 'warning']);
  if Vaapi.Found then
    Add(['-vaapi_device', Vaapi.Device]);
  { The frames, timed by when they arrive, so a program drawing fewer frames
    than FrameRate still plays at the right speed }
  Add(['-thread_queue_size', '64', '-use_wallclock_as_timestamps', '1',
    '-f', 'rawvideo', '-pix_fmt', 'nv12', '-video_size', Size, '-framerate', Rate,
    '-i', Format('tcp://127.0.0.1:%d?listen=1', [FPort + 1])]);
  { The sound, paced by TCastAudioThread }
  Add(['-thread_queue_size', '1024',
    '-f', 's16le', '-ar', IntToStr(DefSampleRate), '-ac', IntToStr(DefChannels),
    '-i', Format('tcp://127.0.0.1:%d?listen=1', [FPort + 2])]);
  Add(['-map', '0:v', '-map', '1:a']);
  { A keyframe three times a second, each starting a fragment, so a viewer
    joins at any fragment and waits little for one }
  if Vaapi.Found then
  begin
    Add(['-vf', Format('fps=%s,format=nv12,hwupload', [Rate]), '-c:v', 'h264_vaapi']);
    { The low power encoder of Intel graphics may offer only constant quality,
      without the firmware a bit rate needs, so it is given a quality }
    if Vaapi.LowPower then
      Add(['-low_power', '1', '-rc_mode', 'CQP', '-qp', '24'])
    else
      Add(['-b:v', '6M', '-maxrate', '6M']);
    Add(['-profile:v', 'high', '-g', Keyframes, '-bf', '0']);
  end
  else
    Add(['-vf', Format('fps=%s', [Rate]), '-c:v', 'libx264', '-preset', 'veryfast',
      '-tune', 'zerolatency', '-profile:v', 'high', '-g', Keyframes,
      '-keyint_min', Keyframes, '-sc_threshold', '0', '-bf', '0',
      '-b:v', '6M', '-maxrate', '6M', '-bufsize', '3M']);
  Add(['-colorspace', 'bt709', '-color_primaries', 'bt709', '-color_trc', 'bt709',
    '-color_range', 'tv']);
  Add(['-c:a', 'aac', '-b:a', '160k']);
  Add(['-f', 'mp4', '-movflags', 'frag_keyframe+empty_moov+default_base_moof',
    '-flush_packets', '1', Format('tcp://127.0.0.1:%d', [FPort])]);
  try
    FProcess.Execute;
  except
    on E: Exception do
    begin
      Fail('ffmpeg could not be started, ' + E.Message);
      FreeAndNil(FProcess);
      Exit;
    end;
  end;
  if Vaapi.Found then
    WriteLn('Casting with VA-API on ', Vaapi.Device)
  else
    WriteLn('Casting with libx264');
  FVideo := TCastVideoThread.Create(FPort + 1, YuvSize);
  FAudio := TCastAudioThread.Create(FPort + 2);
  if Audio.Available and (not Assigned(Audio.OnOutput)) then
  begin
    Audio.OnOutput := FAudio.Output;
    FListening := True;
  end;
  FClock := StopwatchCreate;
  FNextTime := 0;
  Result := True;
end;

{ ffmpeg ends once both of its inputs are closed. It is given a moment to
  finish the stream, and is ended if it does not. }

procedure TGameCast.Stop;
var
  Clock: IStopwatch;
begin
  if FListening then
    Audio.OnOutput := nil;
  FListening := False;
  if FVideo <> nil then
    FVideo.Stop;
  if FAudio <> nil then
    FAudio.Stop;
  if FProcess <> nil then
  begin
    Clock := StopwatchCreate;
    while ((FVideo <> nil) and (not FVideo.Finished)) or
      ((FAudio <> nil) and (not FAudio.Finished)) do
    begin
      if Clock.Calculate > 3 then
        Break;
      Sleep(10);
    end;
    while FProcess.Running and (Clock.Calculate < 3) do
      Sleep(10);
    if FProcess.Running then
      FProcess.Terminate(0);
  end;
  if FVideo <> nil then
    FVideo.WaitFor;
  if FAudio <> nil then
    FAudio.WaitFor;
  FreeAndNil(FVideo);
  FreeAndNil(FAudio);
  FreeAndNil(FProcess);
end;

function TGameCast.Active: Boolean;
begin
  if FFailed or (FProcess = nil) then
    Exit(False);
  if not FProcess.Running then
    Fail('ffmpeg ended, is the game server running?')
  else if FVideo.Failed or FAudio.Failed then
    Fail('ffmpeg could not be reached');
  Result := not FFailed;
end;

{$ifdef nocast}
function TGameCast.CreateObjects: Boolean;
begin
  Result := False;
end;

procedure TGameCast.DestroyObjects;
begin
end;

procedure TGameCast.SizeSource(W, H: Integer);
begin
end;

procedure TGameCast.Convert(W, H: Integer);
begin
end;

procedure TGameCast.Capture(W, H: Integer);
begin
end;
{$else}
function TGameCast.CreateObjects: Boolean;
var
  Vertex, Fragment: GLuint;
  Status, Size: GLint;
  S: string;
  I: Integer;
begin
  Result := False;
  FReady := True;
  S := CompileShader(GL_VERTEX_SHADER, VertexSource, Vertex);
  if S = '' then
    S := CompileShader(GL_FRAGMENT_SHADER, FragmentSource, Fragment);
  if S <> '' then
  begin
    if Vertex <> 0 then
      glDeleteShader(Vertex);
    Fail(S);
    Exit;
  end;
  FProgram := glCreateProgram;
  glAttachShader(FProgram, Vertex);
  glAttachShader(FProgram, Fragment);
  glLinkProgram(FProgram);
  glDeleteShader(Vertex);
  glDeleteShader(Fragment);
  glGetProgramiv(FProgram, GL_LINK_STATUS, @Status);
  if Status = GL_FALSE then
  begin
    glGetProgramiv(FProgram, GL_INFO_LOG_LENGTH, @Size);
    SetLength(S, Max(Size, 1));
    glGetProgramInfoLog(FProgram, Size, nil, PGLchar(S));
    Fail('Program: ' + S.Trim);
    Exit;
  end;
  FSourceLocation := glGetUniformLocation(FProgram, 'Source');
  FAreaLocation := glGetUniformLocation(FProgram, 'Area');
  FSizeLocation := glGetUniformLocation(FProgram, 'Size');
  glGenVertexArrays(1, @FVertexArray);
  { The picture drawn to the window is copied to a texture the shader reads }
  glGenTextures(1, @FSourceTexture);
  glGenFramebuffers(1, @FSourceFramebuffer);
  FSourceWidth := 0;
  FSourceHeight := 0;
  { The shader draws the NV12 frame to a one channel texture }
  glGenTextures(1, @FYuvTexture);
  glBindTexture(GL_TEXTURE_2D, FYuvTexture);
  glTexImage2D(GL_TEXTURE_2D, 0, GL_R8, FWidth, FHeight * 3 div 2, 0, GL_RED,
    GL_UNSIGNED_BYTE, nil);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_NEAREST);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_NEAREST);
  glGenFramebuffers(1, @FYuvFramebuffer);
  glBindFramebuffer(GL_DRAW_FRAMEBUFFER, FYuvFramebuffer);
  glFramebufferTexture2D(GL_DRAW_FRAMEBUFFER, GL_COLOR_ATTACHMENT0, GL_TEXTURE_2D,
    FYuvTexture, 0);
  if glCheckFramebufferStatus(GL_DRAW_FRAMEBUFFER) <> GL_FRAMEBUFFER_COMPLETE then
  begin
    Fail('The NV12 framebuffer could not be made');
    Exit;
  end;
  { Two pixel buffers take turns, one read while the other fills }
  glGenBuffers(2, @FPack[0]);
  for I := 0 to 1 do
  begin
    glBindBuffer(GL_PIXEL_PACK_BUFFER, FPack[I]);
    glBufferData(GL_PIXEL_PACK_BUFFER, YuvSize, nil, GL_STREAM_READ);
    FPacked[I] := False;
  end;
  FPackIndex := 0;
  Result := True;
end;

procedure TGameCast.DestroyObjects;
begin
  if not FReady then
    Exit;
  FReady := False;
  if FPack[0] <> 0 then
    glDeleteBuffers(2, @FPack[0]);
  if FYuvFramebuffer <> 0 then
    glDeleteFramebuffers(1, @FYuvFramebuffer);
  if FYuvTexture <> 0 then
    glDeleteTextures(1, @FYuvTexture);
  if FSourceFramebuffer <> 0 then
    glDeleteFramebuffers(1, @FSourceFramebuffer);
  if FSourceTexture <> 0 then
    glDeleteTextures(1, @FSourceTexture);
  if FVertexArray <> 0 then
    glDeleteVertexArrays(1, @FVertexArray);
  if FProgram <> 0 then
    glDeleteProgram(FProgram);
  FPack[0] := 0;
  FPack[1] := 0;
  FYuvFramebuffer := 0;
  FYuvTexture := 0;
  FSourceFramebuffer := 0;
  FSourceTexture := 0;
  FVertexArray := 0;
  FProgram := 0;
end;

{ The source texture follows the size of the window }

procedure TGameCast.SizeSource(W, H: Integer);
begin
  if (W = FSourceWidth) and (H = FSourceHeight) then
    Exit;
  FSourceWidth := W;
  FSourceHeight := H;
  glBindTexture(GL_TEXTURE_2D, FSourceTexture);
  glTexImage2D(GL_TEXTURE_2D, 0, GL_RGBA8, W, H, 0, GL_RGBA, GL_UNSIGNED_BYTE, nil);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_LINEAR);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_LINEAR);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_EDGE);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_EDGE);
  glBindFramebuffer(GL_DRAW_FRAMEBUFFER, FSourceFramebuffer);
  glFramebufferTexture2D(GL_DRAW_FRAMEBUFFER, GL_COLOR_ATTACHMENT0, GL_TEXTURE_2D,
    FSourceTexture, 0);
end;

{ Copy the window to the source texture, which also resolves multisampling,
  draw it as NV12, and start reading that back. The frame read back the time
  before is complete, as the application waits for the card at the end of
  every frame, and is sent to ffmpeg. }

procedure TGameCast.Convert(W, H: Integer);
var
  Scale, DW, DH: Single;
  Data: Pointer;
  Other: Integer;
begin
  SizeSource(W, H);
  glBindFramebuffer(GL_READ_FRAMEBUFFER, 0);
  glBindFramebuffer(GL_DRAW_FRAMEBUFFER, FSourceFramebuffer);
  glBlitFramebuffer(0, 0, W, H, 0, 0, W, H, GL_COLOR_BUFFER_BIT, GL_NEAREST);
  glBindFramebuffer(GL_DRAW_FRAMEBUFFER, FYuvFramebuffer);
  glViewport(0, 0, FWidth, FHeight * 3 div 2);
  glUseProgram(FProgram);
  glBindVertexArray(FVertexArray);
  glBindTexture(GL_TEXTURE_2D, FSourceTexture);
  Scale := Min(FWidth / W, FHeight / H);
  DW := W * Scale;
  DH := H * Scale;
  glUniform1i(FSourceLocation, 0);
  glUniform4f(FAreaLocation, (FWidth - DW) / 2, (FHeight - DH) / 2, DW, DH);
  glUniform2f(FSizeLocation, FWidth, FHeight);
  glDrawArrays(GL_TRIANGLES, 0, 3);
  glBindFramebuffer(GL_READ_FRAMEBUFFER, FYuvFramebuffer);
  glPixelStorei(GL_PACK_ALIGNMENT, 1);
  glBindBuffer(GL_PIXEL_PACK_BUFFER, FPack[FPackIndex]);
  glReadPixels(0, 0, FWidth, FHeight * 3 div 2, GL_RED, GL_UNSIGNED_BYTE, nil);
  FPacked[FPackIndex] := True;
  Other := 1 - FPackIndex;
  if FPacked[Other] then
  begin
    glBindBuffer(GL_PIXEL_PACK_BUFFER, FPack[Other]);
    Data := glMapBufferRange(GL_PIXEL_PACK_BUFFER, 0, YuvSize, GL_MAP_READ_BIT);
    if Data <> nil then
    begin
      FVideo.Post(Data);
      glUnmapBuffer(GL_PIXEL_PACK_BUFFER);
    end;
    FPacked[Other] := False;
  end;
  FPackIndex := Other;
end;

{ The OpenGL state Convert changes is saved first and put back after, so the
  program draws its next frame as if nothing had happened }

procedure TGameCast.Capture(W, H: Integer);
var
  ReadFramebuffer, DrawFramebuffer, Prog, VertexArray, ActiveTexture,
  Texture, PackBuffer, PackAlignment: GLint;
  {$if defined(gl33) or defined(gles30)}
  Sampler: GLint;
  {$endif}
  Viewport: array[0..3] of GLint;
  Mask: array[0..3] of GLboolean;
  Blend, Depth, Cull, Scissor, Stencil: GLboolean;
  Time: Double;

  procedure Enable(Cap: GLenum; Value: GLboolean);
  begin
    if Value <> GL_FALSE then
      glEnable(Cap)
    else
      glDisable(Cap);
  end;

begin
  if (FProcess = nil) or FFailed or (W < 2) or (H < 2) then
    Exit;
  { A frame a little early for its turn is taken, as a program drawing at
    twice FrameRate would otherwise often miss the turn by a fraction of a
    millisecond and wait a whole frame more. The turns still come every
    1 / FrameRate seconds, so no more than FrameRate frames are taken. }
  Time := FClock.Calculate;
  if Time < FNextTime - 0.25 / FFrameRate then
    Exit;
  if Time - FNextTime > 1 / FFrameRate then
    FNextTime := Time;
  FNextTime := FNextTime + 1 / FFrameRate;
  glGetIntegerv(GL_READ_FRAMEBUFFER_BINDING, @ReadFramebuffer);
  glGetIntegerv(GL_DRAW_FRAMEBUFFER_BINDING, @DrawFramebuffer);
  glGetIntegerv(GL_VIEWPORT, @Viewport[0]);
  glGetIntegerv(GL_CURRENT_PROGRAM, @Prog);
  glGetIntegerv(GL_VERTEX_ARRAY_BINDING, @VertexArray);
  glGetIntegerv(GL_ACTIVE_TEXTURE, @ActiveTexture);
  glActiveTexture(GL_TEXTURE0);
  glGetIntegerv(GL_TEXTURE_BINDING_2D, @Texture);
  {$if defined(gl33) or defined(gles30)}
  glGetIntegerv(GL_SAMPLER_BINDING, @Sampler);
  glBindSampler(0, 0);
  {$endif}
  glGetIntegerv(GL_PIXEL_PACK_BUFFER_BINDING, @PackBuffer);
  glGetIntegerv(GL_PACK_ALIGNMENT, @PackAlignment);
  glGetBooleanv(GL_COLOR_WRITEMASK, @Mask[0]);
  Blend := glIsEnabled(GL_BLEND);
  Depth := glIsEnabled(GL_DEPTH_TEST);
  Cull := glIsEnabled(GL_CULL_FACE);
  Scissor := glIsEnabled(GL_SCISSOR_TEST);
  Stencil := glIsEnabled(GL_STENCIL_TEST);
  glDisable(GL_BLEND);
  glDisable(GL_DEPTH_TEST);
  glDisable(GL_CULL_FACE);
  glDisable(GL_SCISSOR_TEST);
  glDisable(GL_STENCIL_TEST);
  glColorMask(GL_TRUE, GL_TRUE, GL_TRUE, GL_TRUE);
  try
    if (not FReady) and (not CreateObjects) then
      Exit;
    if not FFailed then
      Convert(W, H);
  finally
    glBindFramebuffer(GL_READ_FRAMEBUFFER, ReadFramebuffer);
    glBindFramebuffer(GL_DRAW_FRAMEBUFFER, DrawFramebuffer);
    glViewport(Viewport[0], Viewport[1], Viewport[2], Viewport[3]);
    glUseProgram(Prog);
    glBindVertexArray(VertexArray);
    glBindTexture(GL_TEXTURE_2D, Texture);
    {$if defined(gl33) or defined(gles30)}
    glBindSampler(0, Sampler);
    {$endif}
    glActiveTexture(ActiveTexture);
    glBindBuffer(GL_PIXEL_PACK_BUFFER, PackBuffer);
    glPixelStorei(GL_PACK_ALIGNMENT, PackAlignment);
    glColorMask(Mask[0], Mask[1], Mask[2], Mask[3]);
    Enable(GL_BLEND, Blend);
    Enable(GL_DEPTH_TEST, Depth);
    Enable(GL_CULL_FACE, Cull);
    Enable(GL_SCISSOR_TEST, Scissor);
    Enable(GL_STENCIL_TEST, Stencil);
  end;
end;
{$endif}

end.
