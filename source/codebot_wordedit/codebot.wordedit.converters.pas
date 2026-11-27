(********************************************************)
(*                                                      *)
(*  Codebot Pascal Library                              *)
(*  http://cross.codebot.org                            *)
(*  Modified October 2026                               *)
(*                                                      *)
(********************************************************)

unit Codebot.WordEdit.Converters;

{$i wordedit.inc}

interface

uses
  Classes, SysUtils;

{ OdtToHtml reads an OpenDocument text file and returns the html of its
  body. Images in the file are placed in the html as data uris.

  Paragraphs, headings, character and paragraph formatting, lists, tables,
  links, line breaks, tabs, page breaks, images, and footnotes are kept.
  Page layout, headers and footers, comments, tracked changes, and fields
  other than their displayed text are not. }

function OdtToHtml(const FileName: string): string;

{ HtmlToOdt writes an OpenDocument text file from xhtml. Xhtml must be well
  formed xml holding the body of a document, such as a body element written
  by XMLSerializer in a browser. Images must be data uris, and images with
  any other source are left out. }

procedure HtmlToOdt(const Xhtml, FileName: string);

implementation

uses
  Math, ZStream, Zipper,
  Codebot.System,
  Codebot.Text,
  Codebot.Text.Xml;

const
  OdtMimeType = 'application/vnd.oasis.opendocument.text';
  { The width of the text on a letter page with one inch margins }
  TextWidthInches = 6.5;
  { Pixels are converted to lengths at 96 per inch }
  PixelsPerInch = 96;

var
  Invariant: TFormatSettings;

{ TTextBuffer collects text without copying it each time text is added }

type
  TTextBuffer = class
  private
    FData: string;
    FLength: Integer;
  public
    procedure Add(const S: string);
    function Text: string;
  end;

procedure TTextBuffer.Add(const S: string);
var
  N: Integer;
begin
  N := Length(S);
  if N = 0 then
    Exit;
  if FLength + N > Length(FData) then
    SetLength(FData, (FLength + N) * 2 + 1024);
  Move(S[1], FData[FLength + 1], N);
  Inc(FLength, N);
end;

function TTextBuffer.Text: string;
begin
  Result := Copy(FData, 1, FLength);
end;

{ Text helpers }

{ XmlEscape escapes text for xml and html, and removes control characters
  which xml does not allow }

function XmlEscape(const S: string): string;
var
  R: string;
  I, J: Integer;

  procedure Put(const T: string);
  begin
    Move(T[1], R[J], Length(T));
    Inc(J, Length(T));
  end;

begin
  J := 0;
  for I := 1 to Length(S) do
    case S[I] of
      '&': Inc(J, 5);
      '<', '>': Inc(J, 4);
      '"': Inc(J, 6);
      #0..#8, #11, #12, #14..#31: ;
    else
      Inc(J);
    end;
  R := '';
  SetLength(R, J);
  J := 1;
  for I := 1 to Length(S) do
    case S[I] of
      '&': Put('&amp;');
      '<': Put('&lt;');
      '>': Put('&gt;');
      '"': Put('&quot;');
      #0..#8, #11, #12, #14..#31: ;
    else
      R[J] := S[I];
      Inc(J);
    end;
  Result := R;
end;

{ Runs of white space become a single space, as in html and OpenDocument }

function CollapseSpace(const S: string): string;
var
  R: string;
  I, J: Integer;
  Space: Boolean;
begin
  R := '';
  SetLength(R, Length(S));
  J := 0;
  Space := False;
  for I := 1 to Length(S) do
    if S[I] in [' ', #9, #10, #13] then
    begin
      if not Space then
      begin
        Inc(J);
        R[J] := ' ';
      end;
      Space := True;
    end
    else
    begin
      Inc(J);
      R[J] := S[I];
      Space := False;
    end;
  SetLength(R, J);
  Result := R;
end;

function FloatStr(Value: Double): string;
begin
  Result := FormatFloat('0.####', Value, Invariant);
end;

function StrToFloatInv(const S: string; out Value: Double): Boolean;
begin
  Result := TryStrToFloat(Trim(S), Value, Invariant);
end;

{ SplitLength separates a css or OpenDocument length such as 12pt into its
  number and lowercase unit }

function SplitLength(const S: string; out Value: Double; out Units: string): Boolean;
var
  T: string;
  I: Integer;
begin
  T := LowerCase(Trim(S));
  I := 1;
  while (I <= Length(T)) and (T[I] in ['0'..'9', '.', '-', '+']) do
    Inc(I);
  Units := Trim(Copy(T, I, Length(T)));
  Result := StrToFloatInv(Copy(T, 1, I - 1), Value);
end;

{ LengthToInches converts a length to inches. Em lengths are relative to a
  12 point font. The result is false for unknown units and percentages. }

function LengthToInches(const S: string; out Inches: Double): Boolean;
var
  V: Double;
  U: string;
begin
  Inches := 0;
  Result := SplitLength(S, V, U);
  if not Result then
    Exit;
  if U = 'in' then
    Inches := V
  else if U = 'cm' then
    Inches := V / 2.54
  else if U = 'mm' then
    Inches := V / 25.4
  else if U = 'pt' then
    Inches := V / 72
  else if U = 'pc' then
    Inches := V / 6
  else if (U = 'px') or (U = '') then
    Inches := V / PixelsPerInch
  else if (U = 'em') or (U = 'rem') then
    Inches := V * 12 / 72
  else
    Result := False;
end;

function InchStr(Inches: Double): string;
begin
  Result := FloatStr(Inches) + 'in';
end;

{ Data uris }

function MimeTypeOfName(const Name: string): string;
var
  Ext: string;
begin
  Ext := LowerCase(ExtractFileExt(Name));
  if Ext = '.png' then
    Result := 'image/png'
  else if (Ext = '.jpg') or (Ext = '.jpeg') then
    Result := 'image/jpeg'
  else if Ext = '.gif' then
    Result := 'image/gif'
  else if Ext = '.svg' then
    Result := 'image/svg+xml'
  else if Ext = '.bmp' then
    Result := 'image/bmp'
  else if Ext = '.webp' then
    Result := 'image/webp'
  else
    Result := '';
end;

function ExtOfMimeType(const MimeType: string): string;
begin
  if MimeType = 'image/png' then
    Result := '.png'
  else if MimeType = 'image/jpeg' then
    Result := '.jpg'
  else if MimeType = 'image/gif' then
    Result := '.gif'
  else if MimeType = 'image/svg+xml' then
    Result := '.svg'
  else if MimeType = 'image/bmp' then
    Result := '.bmp'
  else if MimeType = 'image/webp' then
    Result := '.webp'
  else
    Result := '';
end;

{ DecodeDataUri returns the bytes and mime type of a base64 data uri }

function DecodeDataUri(const Uri: string; out MimeType, Data: string): Boolean;
var
  Header: string;
  I: Integer;
begin
  Result := False;
  MimeType := '';
  Data := '';
  if not StrBeginsWith(Uri, 'data:', True) then
    Exit;
  I := Pos(',', Uri);
  if I < 1 then
    Exit;
  Header := LowerCase(Copy(Uri, 6, I - 6));
  if Pos(';base64', Header) < 1 then
    Exit;
  MimeType := Copy(Header, 1, Pos(';', Header) - 1);
  Data := Base64Decode(Copy(Uri, I + 1, Length(Uri))).AsString;
  Result := Data <> '';
end;

{ ImagePixelSize reads the size of png, gif, jpeg, and bmp images from their
  headers }

function ImagePixelSize(const Data: string; out Width, Height: Integer): Boolean;

  function B(I: Integer): Integer;
  begin
    if I <= Length(Data) then
      Result := Ord(Data[I])
    else
      Result := 0;
  end;

var
  I, Marker, Size: Integer;
begin
  Width := 0;
  Height := 0;
  Result := False;
  if Length(Data) < 26 then
    Exit;
  if Copy(Data, 1, 8) = #$89'PNG'#13#10#26#10 then
  begin
    Width := (B(17) shl 24) or (B(18) shl 16) or (B(19) shl 8) or B(20);
    Height := (B(21) shl 24) or (B(22) shl 16) or (B(23) shl 8) or B(24);
  end
  else if Copy(Data, 1, 3) = 'GIF' then
  begin
    Width := B(7) or (B(8) shl 8);
    Height := B(9) or (B(10) shl 8);
  end
  else if Copy(Data, 1, 2) = 'BM' then
  begin
    Width := B(19) or (B(20) shl 8) or (B(21) shl 16) or (B(22) shl 24);
    Height := Abs(LongInt(B(23) or (B(24) shl 8) or (B(25) shl 16) or (B(26) shl 24)));
  end
  else if (B(1) = $FF) and (B(2) = $D8) then
  begin
    I := 3;
    while I + 8 <= Length(Data) do
    begin
      if B(I) <> $FF then
        Exit;
      Marker := B(I + 1);
      Size := (B(I + 2) shl 8) or B(I + 3);
      if (Marker in [$C0..$CF]) and not (Marker in [$C4, $C8, $CC]) then
      begin
        Height := (B(I + 5) shl 8) or B(I + 6);
        Width := (B(I + 7) shl 8) or B(I + 8);
        Break;
      end;
      Inc(I, Size + 2);
    end;
  end;
  Result := (Width > 0) and (Height > 0);
end;

{ Colors }

function HexByte(Value: Integer): string;
begin
  Result := LowerCase(IntToHex(EnsureRange(Value, 0, 255), 2));
end;

{ CssColor converts a css color to the #rrggbb form OpenDocument uses, and
  returns an empty string for colors it does not know }

function CssColor(const S: string): string;
const
  Names: array[0..15] of string = ('black', 'silver', 'gray', 'white',
    'maroon', 'red', 'purple', 'fuchsia', 'green', 'lime', 'olive',
    'yellow', 'navy', 'blue', 'teal', 'aqua');
  Values: array[0..15] of string = ('#000000', '#c0c0c0', '#808080',
    '#ffffff', '#800000', '#ff0000', '#800080', '#ff00ff', '#008000',
    '#00ff00', '#808000', '#ffff00', '#000080', '#0000ff', '#008080',
    '#00ffff');
var
  T: string;
  Parts: TStringList;
  V: Double;
  I: Integer;
begin
  Result := '';
  T := LowerCase(Trim(S));
  if (Length(T) = 7) and (T[1] = '#') then
    Result := T
  else if (Length(T) = 4) and (T[1] = '#') then
    Result := '#' + T[2] + T[2] + T[3] + T[3] + T[4] + T[4]
  else if StrBeginsWith(T, 'rgb') then
  begin
    I := Pos('(', T);
    if I < 1 then
      Exit;
    T := Copy(T, I + 1, Length(T));
    I := Pos(')', T);
    if I > 0 then
      T := Copy(T, 1, I - 1);
    Parts := TStringList.Create;
    try
      Parts.StrictDelimiter := True;
      Parts.Delimiter := ',';
      Parts.DelimitedText := T;
      if Parts.Count < 3 then
        Exit;
      if (Parts.Count > 3) and StrToFloatInv(Parts[3], V) and (V = 0) then
        Exit;
      Result := '#';
      for I := 0 to 2 do
        if StrToFloatInv(Parts[I], V) then
          Result := Result + HexByte(Round(V))
        else
          Exit('');
    finally
      Parts.Free;
    end;
  end
  else
    for I := Low(Names) to High(Names) do
      if T = Names[I] then
        Exit(Values[I]);
end;

{ Xml helpers which work with both the libxml2 and MSXML backends of
  Codebot.Text.Xml. Names are compared without their namespace prefix. }

function LocalName(const Name: string): string;
var
  I: Integer;
begin
  I := Pos(':', Name);
  if I > 0 then
    Result := Copy(Name, I + 1, Length(Name))
  else
    Result := Name;
end;

function NameOf(N: INode): string;
begin
  Result := LocalName(N.Name);
end;

function AttrOf(N: INode; const Name: string): string;
var
  A: INode;
begin
  Result := '';
  if (N = nil) or (N.Kind <> nkElement) then
    Exit;
  for A in N.Attributes do
    if LocalName(A.Name) = Name then
      Exit(A.Text);
end;

{ All child nodes in order, including text and comments }

function ChildNodes(N: INode): INodeList;
begin
  Result := N.SelectList('node()');
end;

function FirstElement(N: INode; const Name: string): INode;
var
  C: INode;
begin
  Result := nil;
  if N = nil then
    Exit;
  for C in N.Nodes do
    if NameOf(C) = Name then
      Exit(C);
end;

function ParseXml(const Xml: string): IDocument;
begin
  Result := DocumentCreate;
  Result.Xml := Xml;
end;

{ Zip files }

type
  TZipContents = class
  private
    FFiles: TStringList;
    procedure CreateStream(Sender: TObject; var AStream: TStream; AItem: TFullZipFileEntry);
    procedure DoneStream(Sender: TObject; var AStream: TStream; AItem: TFullZipFileEntry);
  public
    constructor Create(const FileName: string);
    destructor Destroy; override;
    function Read(const Name: string): string;
  end;

constructor TZipContents.Create(const FileName: string);
var
  Unzipper: TUnZipper;
begin
  inherited Create;
  FFiles := TStringList.Create;
  FFiles.OwnsObjects := True;
  Unzipper := TUnZipper.Create;
  try
    Unzipper.FileName := FileName;
    Unzipper.OnCreateStream := CreateStream;
    Unzipper.OnDoneStream := DoneStream;
    Unzipper.UnZipAllFiles;
  finally
    Unzipper.Free;
  end;
end;

destructor TZipContents.Destroy;
begin
  FFiles.Free;
  inherited Destroy;
end;

procedure TZipContents.CreateStream(Sender: TObject; var AStream: TStream;
  AItem: TFullZipFileEntry);
begin
  AStream := TMemoryStream.Create;
end;

{ The unzipper leaves the stream to this handler, which keeps it }

procedure TZipContents.DoneStream(Sender: TObject; var AStream: TStream;
  AItem: TFullZipFileEntry);
begin
  FFiles.AddObject(AItem.ArchiveFileName, AStream);
end;

function TZipContents.Read(const Name: string): string;
var
  Stream: TMemoryStream;
  I: Integer;
begin
  Result := '';
  I := FFiles.IndexOf(Name);
  if I < 0 then
    Exit;
  Stream := TMemoryStream(FFiles.Objects[I]);
  SetLength(Result, Stream.Size);
  if Stream.Size > 0 then
    Move(Stream.Memory^, Result[1], Stream.Size);
end;

{ OpenDocument to html }

type
  TOdtStyle = class
  public
    Name: string;
    Family: string;
    Parent: string;
    ListStyle: string;
    Props: TStringList;
    constructor Create;
    destructor Destroy; override;
  end;

constructor TOdtStyle.Create;
begin
  inherited Create;
  Props := TStringList.Create;
end;

destructor TOdtStyle.Destroy;
begin
  Props.Free;
  inherited Destroy;
end;

{ TOdtReader converts the content of an OpenDocument text file to html.
  Styles are turned into inline css. Internal property names starting with
  a dash record things css properties cannot, such as page breaks. }

type
  TOdtReader = class
  private
    FZip: TZipContents;
    FStyles: TStringList;
    FFonts: TStringList;
    FListStyles: TStringList;
    FOut: TTextBuffer;
    FNotes: TTextBuffer;
    FNoteCount: Integer;
    procedure ReadFonts(Root: INode);
    procedure ReadStyles(Root: INode);
    procedure ReadStyle(N: INode);
    procedure ReadListStyle(N: INode);
    procedure ReadProps(N: INode; Props: TStringList);
    function FindStyle(const Family, Name: string): TOdtStyle;
    procedure Resolve(const Family, Name: string; Props: TStringList; Depth: Integer = 0);
    function StyleCss(const Family, Name: string; out PageBreak: Boolean): string;
    function ListTag(const ListStyle: string; Level: Integer; out Css: string): string;
    procedure Blocks(N: INode; Dest: TTextBuffer; const ListStyle: string; Level: Integer);
    procedure Paragraph(N: INode; Dest: TTextBuffer; const Tag: string);
    procedure List(N: INode; Dest: TTextBuffer; ListStyle: string; Level: Integer);
    procedure Table(N: INode; Dest: TTextBuffer);
    procedure Rows(N: INode; Dest: TTextBuffer);
    procedure Cells(N: INode; Dest: TTextBuffer);
    procedure Inlines(N: INode; Dest: TTextBuffer);
    procedure Frame(N: INode; Dest: TTextBuffer);
    procedure Note(N: INode; Dest: TTextBuffer);
  public
    constructor Create(const FileName: string);
    destructor Destroy; override;
    function Convert: string;
  end;

constructor TOdtReader.Create(const FileName: string);
begin
  inherited Create;
  FZip := TZipContents.Create(FileName);
  FStyles := TStringList.Create;
  FStyles.OwnsObjects := True;
  FStyles.Sorted := True;
  FStyles.Duplicates := dupIgnore;
  FFonts := TStringList.Create;
  FListStyles := TStringList.Create;
  FListStyles.OwnsObjects := True;
  FOut := TTextBuffer.Create;
  FNotes := TTextBuffer.Create;
end;

destructor TOdtReader.Destroy;
begin
  FNotes.Free;
  FOut.Free;
  FListStyles.Free;
  FFonts.Free;
  FStyles.Free;
  FZip.Free;
  inherited Destroy;
end;

{ Font names used by styles are looked up in the font face declarations to
  find the family of the font }

procedure TOdtReader.ReadFonts(Root: INode);
var
  Decls, F: INode;
  Family: string;
begin
  Decls := FirstElement(Root, 'font-face-decls');
  if Decls = nil then
    Exit;
  for F in Decls.Nodes do
    if NameOf(F) = 'font-face' then
    begin
      Family := AttrOf(F, 'font-family');
      if Family = '' then
        Family := AttrOf(F, 'name');
      FFonts.Values[AttrOf(F, 'name')] := Family;
    end;
end;

procedure TOdtReader.ReadStyles(Root: INode);
var
  Group, N: INode;
  Name: string;
begin
  for Group in Root.Nodes do
  begin
    Name := NameOf(Group);
    if (Name <> 'styles') and (Name <> 'automatic-styles') then
      Continue;
    for N in Group.Nodes do
      if NameOf(N) = 'style' then
        ReadStyle(N)
      else if NameOf(N) = 'list-style' then
        ReadListStyle(N);
  end;
end;

procedure TOdtReader.ReadStyle(N: INode);
var
  Style: TOdtStyle;
  I: Integer;
begin
  Style := TOdtStyle.Create;
  Style.Name := AttrOf(N, 'name');
  Style.Family := AttrOf(N, 'family');
  Style.Parent := AttrOf(N, 'parent-style-name');
  Style.ListStyle := AttrOf(N, 'list-style-name');
  ReadProps(N, Style.Props);
  { A style in content.xml replaces one of the same name in styles.xml }
  I := FStyles.IndexOf(Style.Family + ':' + Style.Name);
  if I > -1 then
    FStyles.Delete(I);
  FStyles.AddObject(Style.Family + ':' + Style.Name, Style);
end;

{ A list style is kept as one line per level, holding n for numbers or b for
  bullets followed by the css list style type }

procedure TOdtReader.ReadListStyle(N: INode);
var
  Levels: TStringList;
  L: INode;
  NumFormat, Kind: string;
  I: Integer;
begin
  Levels := TStringList.Create;
  for L in N.Nodes do
  begin
    I := StrToIntDef(AttrOf(L, 'level'), 0);
    if (I < 1) or (I > 10) then
      Continue;
    if NameOf(L) = 'list-level-style-number' then
    begin
      NumFormat := AttrOf(L, 'num-format');
      if NumFormat = 'a' then
        Kind := 'lower-alpha'
      else if NumFormat = 'A' then
        Kind := 'upper-alpha'
      else if NumFormat = 'i' then
        Kind := 'lower-roman'
      else if NumFormat = 'I' then
        Kind := 'upper-roman'
      else if NumFormat = '' then
        Kind := 'none'
      else
        Kind := 'decimal';
      Levels.Values[IntToStr(I)] := 'n' + Kind;
    end
    else if NameOf(L) = 'list-level-style-bullet' then
      Levels.Values[IntToStr(I)] := 'b';
  end;
  I := FListStyles.IndexOf(AttrOf(N, 'name'));
  if I > -1 then
    FListStyles.Delete(I);
  FListStyles.AddObject(AttrOf(N, 'name'), Levels);
end;

{ ReadProps converts the properties of a style to css }

procedure TOdtReader.ReadProps(N: INode; Props: TStringList);
var
  P, A: INode;
  Kind, Name, Value, S: string;
begin
  for P in N.Nodes do
  begin
    Kind := NameOf(P);
    if (Kind <> 'text-properties') and (Kind <> 'paragraph-properties') and
      (Kind <> 'table-cell-properties') then
      Continue;
    for A in P.Attributes do
    begin
      Name := LocalName(A.Name);
      Value := A.Text;
      if Name = 'font-weight' then
        Props.Values['font-weight'] := Value
      else if Name = 'font-style' then
        Props.Values['font-style'] := Value
      else if Name = 'text-underline-style' then
      begin
        if Value = 'none' then
          Props.Values['-underline'] := '0'
        else
          Props.Values['-underline'] := '1';
      end
      else if Name = 'text-line-through-style' then
      begin
        if Value = 'none' then
          Props.Values['-strike'] := '0'
        else
          Props.Values['-strike'] := '1';
      end
      else if Name = 'text-position' then
      begin
        S := LowerCase(Value);
        if StrBeginsWith(S, 'super') or ((S <> '') and (S[1] in ['1'..'9'])) then
          Props.Values['vertical-align'] := 'super'
        else if StrBeginsWith(S, 'sub') or StrBeginsWith(S, '-') then
          Props.Values['vertical-align'] := 'sub'
        else
          Props.Values['vertical-align'] := 'baseline';
      end
      else if Name = 'color' then
        Props.Values['color'] := Value
      else if (Name = 'background-color') and (Value <> 'transparent') then
        Props.Values['background-color'] := Value
      else if Name = 'font-name' then
      begin
        S := FFonts.Values[Value];
        if S = '' then
          S := Value;
        Props.Values['font-family'] := S;
      end
      else if (Name = 'font-family') and (Kind = 'text-properties') then
        Props.Values['font-family'] := Value
      else if Name = 'font-size' then
        Props.Values['font-size'] := Value
      else if Name = 'text-align' then
      begin
        if (Value = 'start') or (Value = 'left') then
          Props.Values['text-align'] := 'left'
        else if (Value = 'end') or (Value = 'right') then
          Props.Values['text-align'] := 'right'
        else
          Props.Values['text-align'] := Value;
      end
      else if (Name = 'margin-left') or (Name = 'text-indent') or (Name = 'line-height') then
        Props.Values[Name] := Value
      else if (Name = 'border') and (Kind = 'table-cell-properties') then
        Props.Values['border'] := Value
      else if (Name = 'break-before') and (Value = 'page') then
        Props.Values['-break'] := '1';
    end;
  end;
end;

function TOdtReader.FindStyle(const Family, Name: string): TOdtStyle;
var
  I: Integer;
begin
  Result := nil;
  if Name = '' then
    Exit;
  I := FStyles.IndexOf(Family + ':' + Name);
  if I > -1 then
    Result := TOdtStyle(FStyles.Objects[I]);
end;

{ Resolve merges a style with its parents, parents first. Font sizes given
  as percentages are made relative to the size of the parent. }

procedure TOdtReader.Resolve(const Family, Name: string; Props: TStringList;
  Depth: Integer = 0);
var
  Style: TOdtStyle;
  Key, Value, Old: string;
  Percent, Size: Double;
  Units: string;
  I: Integer;
begin
  Style := FindStyle(Family, Name);
  if (Style = nil) or (Depth > 20) then
    Exit;
  Resolve(Family, Style.Parent, Props, Depth + 1);
  for I := 0 to Style.Props.Count - 1 do
  begin
    Key := Style.Props.Names[I];
    Value := Style.Props.ValueFromIndex[I];
    if (Key = 'font-size') and StrEndsWith(Value, '%') then
    begin
      Old := Props.Values['font-size'];
      if StrToFloatInv(Copy(Value, 1, Length(Value) - 1), Percent) and
        SplitLength(Old, Size, Units) and (Units = 'pt') then
        Value := FloatStr(Size * Percent / 100) + 'pt';
    end;
    Props.Values[Key] := Value;
  end;
end;

function PropsToCss(Props: TStringList; out PageBreak: Boolean): string;
var
  Key, Value, Decoration: string;
  I: Integer;
begin
  Result := '';
  Decoration := '';
  PageBreak := Props.Values['-break'] = '1';
  if Props.Values['-underline'] = '1' then
    Decoration := 'underline';
  if Props.Values['-strike'] = '1' then
    Decoration := Trim(Decoration + ' line-through');
  for I := 0 to Props.Count - 1 do
  begin
    Key := Props.Names[I];
    Value := Props.ValueFromIndex[I];
    if (Key = '') or (Key[1] = '-') or (Value = '') then
      Continue;
    Result := Result + Key + ': ' + Value + '; ';
  end;
  if Decoration <> '' then
    Result := Result + 'text-decoration: ' + Decoration + '; ';
  Result := Trim(Result);
end;

function TOdtReader.StyleCss(const Family, Name: string; out PageBreak: Boolean): string;
var
  Props: TStringList;
begin
  Props := TStringList.Create;
  try
    Resolve(Family, Name, Props);
    Result := PropsToCss(Props, PageBreak);
  finally
    Props.Free;
  end;
end;

function StyleAttr(const Css: string): string;
begin
  if Css = '' then
    Result := ''
  else
    Result := ' style="' + XmlEscape(Css) + '"';
end;

{ ListTag returns ul or ol for a level of a list style }

function TOdtReader.ListTag(const ListStyle: string; Level: Integer; out Css: string): string;
var
  Levels: TStringList;
  S: string;
  I: Integer;
begin
  Result := 'ul';
  Css := '';
  I := FListStyles.IndexOf(ListStyle);
  if I < 0 then
    Exit;
  Levels := TStringList(FListStyles.Objects[I]);
  S := Levels.Values[IntToStr(EnsureRange(Level, 1, 10))];
  if (S <> '') and (S[1] = 'n') then
  begin
    Result := 'ol';
    S := Copy(S, 2, Length(S));
    if S <> 'decimal' then
      Css := 'list-style-type: ' + S + ';';
  end;
end;

procedure TOdtReader.Blocks(N: INode; Dest: TTextBuffer; const ListStyle: string;
  Level: Integer);
var
  C: INode;
  Name: string;
begin
  for C in ChildNodes(N) do
  begin
    if C.Kind <> nkElement then
      Continue;
    Name := NameOf(C);
    if Name = 'p' then
      Paragraph(C, Dest, 'p')
    else if Name = 'h' then
      Paragraph(C, Dest, 'h' + IntToStr(EnsureRange(StrToIntDef(AttrOf(C, 'outline-level'), 1), 1, 6)))
    else if Name = 'list' then
      List(C, Dest, ListStyle, Level + 1)
    else if Name = 'table' then
      Table(C, Dest)
    else if Name = 'frame' then
      Frame(C, Dest)
    else if (Name = 'sequence-decls') or (Name = 'tracked-changes') or
      (Name = 'forms') or (Name = 'soft-page-break') or
      (Name = 'table-of-content-source') or (Name = 'index-title-template') or
      (Name = 'annotation') then
      Continue
    else
      Blocks(C, Dest, ListStyle, Level);
  end;
end;

procedure TOdtReader.Paragraph(N: INode; Dest: TTextBuffer; const Tag: string);
var
  Css: string;
  PageBreak: Boolean;
  Inner: TTextBuffer;
  S: string;
begin
  Css := StyleCss('paragraph', AttrOf(N, 'style-name'), PageBreak);
  if PageBreak then
    Dest.Add('<!-- pagebreak -->');
  Inner := TTextBuffer.Create;
  try
    Inlines(N, Inner);
    S := Inner.Text;
  finally
    Inner.Free;
  end;
  if Trim(S) = '' then
    S := '&nbsp;';
  Dest.Add('<' + Tag + StyleAttr(Css) + '>' + S + '</' + Tag + '>');
end;

{ The list style of a list is passed on to the lists inside it unless they
  name one of their own }

procedure TOdtReader.List(N: INode; Dest: TTextBuffer; ListStyle: string; Level: Integer);
var
  Item, C: INode;
  Tag, Css, S: string;
  Count: Integer;
begin
  S := AttrOf(N, 'style-name');
  if S <> '' then
    ListStyle := S;
  Tag := ListTag(ListStyle, Level, Css);
  Dest.Add('<' + Tag + StyleAttr(Css) + '>');
  for Item in N.Nodes do
  begin
    if (NameOf(Item) <> 'list-item') and (NameOf(Item) <> 'list-header') then
      Continue;
    Dest.Add('<li>');
    { An item holding one paragraph is written without the paragraph }
    Count := 0;
    for C in Item.Nodes do
      if (NameOf(C) = 'p') or (NameOf(C) = 'h') then
        Inc(Count);
    if Count = 1 then
      for C in Item.Nodes do
        if (NameOf(C) = 'p') or (NameOf(C) = 'h') then
          Inlines(C, Dest)
        else if NameOf(C) = 'list' then
          List(C, Dest, ListStyle, Level + 1)
        else
          Blocks(C, Dest, ListStyle, Level)
    else
      Blocks(Item, Dest, ListStyle, Level);
    Dest.Add('</li>');
  end;
  Dest.Add('</' + Tag + '>');
end;

procedure TOdtReader.Table(N: INode; Dest: TTextBuffer);
begin
  Dest.Add('<table border="1" style="border-collapse: collapse; width: 100%;"><tbody>');
  Rows(N, Dest);
  Dest.Add('</tbody></table>');
end;

{ Rows may be inside header rows and row groups }

procedure TOdtReader.Rows(N: INode; Dest: TTextBuffer);
var
  R: INode;
  Name: string;
  Repeated, I: Integer;
begin
  for R in N.Nodes do
  begin
    Name := NameOf(R);
    if Name = 'table-row' then
    begin
      { Repeated rows are usually the empty rows at the end of a table }
      Repeated := EnsureRange(StrToIntDef(AttrOf(R, 'number-rows-repeated'), 1), 1, 100);
      for I := 1 to Repeated do
      begin
        Dest.Add('<tr>');
        Cells(R, Dest);
        Dest.Add('</tr>');
      end;
    end
    else if (Name = 'table-header-rows') or (Name = 'table-rows') or
      (Name = 'table-row-group') then
      Rows(R, Dest);
  end;
end;

procedure TOdtReader.Cells(N: INode; Dest: TTextBuffer);
var
  C, P: INode;
  Css, Span, S: string;
  PageBreak: Boolean;
  Count, Repeated, I: Integer;
  Inner: TTextBuffer;
begin
  for C in N.Nodes do
  begin
    if NameOf(C) <> 'table-cell' then
      Continue;
    Css := StyleCss('table-cell', AttrOf(C, 'style-name'), PageBreak);
    Span := '';
    S := AttrOf(C, 'number-columns-spanned');
    if StrToIntDef(S, 1) > 1 then
      Span := Span + ' colspan="' + S + '"';
    S := AttrOf(C, 'number-rows-spanned');
    if StrToIntDef(S, 1) > 1 then
      Span := Span + ' rowspan="' + S + '"';
    Inner := TTextBuffer.Create;
    try
      Count := 0;
      for P in C.Nodes do
        if (NameOf(P) = 'p') or (NameOf(P) = 'h') then
          Inc(Count);
      if (Count = 1) and (C.Nodes.Count = 1) then
        Inlines(C.Nodes[0], Inner)
      else
        Blocks(C, Inner, '', 0);
      S := Inner.Text;
    finally
      Inner.Free;
    end;
    if Trim(S) = '' then
      S := '&nbsp;';
    Repeated := EnsureRange(StrToIntDef(AttrOf(C, 'number-columns-repeated'), 1), 1, 100);
    for I := 1 to Repeated do
      Dest.Add('<td' + Span + StyleAttr(Css) + '>' + S + '</td>');
  end;
end;

procedure TOdtReader.Inlines(N: INode; Dest: TTextBuffer);
var
  C: INode;
  Name, Css: string;
  PageBreak: Boolean;
  I: Integer;
begin
  for C in ChildNodes(N) do
  begin
    if C.Kind = nkText then
    begin
      Dest.Add(XmlEscape(CollapseSpace(C.Text)));
      Continue;
    end;
    if C.Kind <> nkElement then
      Continue;
    Name := NameOf(C);
    if Name = 'span' then
    begin
      Css := StyleCss('text', AttrOf(C, 'style-name'), PageBreak);
      if Css <> '' then
      begin
        Dest.Add('<span' + StyleAttr(Css) + '>');
        Inlines(C, Dest);
        Dest.Add('</span>');
      end
      else
        Inlines(C, Dest);
    end
    else if Name = 'a' then
    begin
      Dest.Add('<a href="' + XmlEscape(AttrOf(C, 'href')) + '">');
      Inlines(C, Dest);
      Dest.Add('</a>');
    end
    else if Name = 's' then
    begin
      for I := 1 to EnsureRange(StrToIntDef(AttrOf(C, 'c'), 1), 1, 1000) do
        Dest.Add('&nbsp;');
    end
    else if Name = 'tab' then
      Dest.Add('&emsp;')
    else if Name = 'line-break' then
      Dest.Add('<br>')
    else if Name = 'frame' then
      Frame(C, Dest)
    else if Name = 'note' then
      Note(C, Dest)
    else if (Name = 'annotation') or (Name = 'annotation-end') or
      (Name = 'bookmark') or (Name = 'bookmark-start') or (Name = 'bookmark-end') or
      (Name = 'reference-mark') or (Name = 'reference-mark-start') or
      (Name = 'reference-mark-end') or (Name = 'soft-page-break') or
      (Name = 'change') or (Name = 'change-start') or (Name = 'change-end') then
      Continue
    else
      { Fields and other elements show their text }
      Inlines(C, Dest);
  end;
end;

{ A frame holds an image or a text box. A frame may hold several images in
  different formats, and the first one a browser can show is used. }

procedure TOdtReader.Frame(N: INode; Dest: TTextBuffer);
var
  C, B: INode;
  Href, MimeType, Data, Size: string;
  Inches: Double;
begin
  for C in N.Nodes do
  begin
    if NameOf(C) = 'text-box' then
    begin
      Blocks(C, Dest, '', 0);
      Exit;
    end;
    if NameOf(C) <> 'image' then
      Continue;
    Href := AttrOf(C, 'href');
    MimeType := AttrOf(C, 'mime-type');
    if MimeType = '' then
      MimeType := MimeTypeOfName(Href);
    if ExtOfMimeType(MimeType) = '' then
      Continue;
    B := FirstElement(C, 'binary-data');
    if B <> nil then
      Data := Base64Decode(StringReplace(StringReplace(B.Text, #10, '', [rfReplaceAll]),
        #13, '', [rfReplaceAll])).AsString
    else if (Href <> '') and (Pos(':', Href) = 0) then
      Data := FZip.Read(Href)
    else
      Data := '';
    if Data = '' then
      Continue;
    Size := '';
    if LengthToInches(AttrOf(N, 'width'), Inches) and (Inches > 0) then
      Size := Size + ' width="' + IntToStr(Round(Inches * PixelsPerInch)) + '"';
    if LengthToInches(AttrOf(N, 'height'), Inches) and (Inches > 0) then
      Size := Size + ' height="' + IntToStr(Round(Inches * PixelsPerInch)) + '"';
    Dest.Add('<img src="data:' + MimeType + ';base64,' + Base64Encode(Data) + '"' + Size + '>');
    Exit;
  end;
end;

{ Footnotes and endnotes are shown as numbers, with their text collected
  after the document }

procedure TOdtReader.Note(N: INode; Dest: TTextBuffer);
var
  Citation, Body: INode;
  S: string;
begin
  Inc(FNoteCount);
  Citation := FirstElement(N, 'note-citation');
  if Citation <> nil then
    S := Trim(Citation.Text)
  else
    S := '';
  if S = '' then
    S := IntToStr(FNoteCount);
  Dest.Add('<sup>' + XmlEscape(S) + '</sup>');
  Body := FirstElement(FirstElement(N, 'note-body'), 'p');
  if Body = nil then
    Exit;
  FNotes.Add('<p><sup>' + XmlEscape(S) + '</sup> ');
  Inlines(Body, FNotes);
  FNotes.Add('</p>');
end;

function TOdtReader.Convert: string;
var
  Doc: IDocument;
  Root, Body, Text: INode;
begin
  Result := '';
  Doc := ParseXml(FZip.Read('styles.xml'));
  Root := Doc.Root;
  if Root <> nil then
  begin
    ReadFonts(Root);
    ReadStyles(Root);
  end;
  Doc := ParseXml(FZip.Read('content.xml'));
  Root := Doc.Root;
  if Root = nil then
    raise Exception.Create('The file is not an OpenDocument text document');
  ReadFonts(Root);
  ReadStyles(Root);
  Body := FirstElement(Root, 'body');
  Text := FirstElement(Body, 'text');
  if Text = nil then
    raise Exception.Create('The file is not an OpenDocument text document');
  Blocks(Text, FOut, '', 0);
  if FNoteCount > 0 then
  begin
    FOut.Add('<hr>');
    FOut.Add(FNotes.Text);
  end;
  Result := FOut.Text;
end;

function OdtToHtml(const FileName: string): string;
var
  Reader: TOdtReader;
begin
  Reader := TOdtReader.Create(FileName);
  try
    Result := Reader.Convert;
  finally
    Reader.Free;
  end;
end;

{ Html to OpenDocument }

const
  XmlHeader = '<?xml version="1.0" encoding="UTF-8"?>'#10;

  OfficeNamespaces =
    ' xmlns:office="urn:oasis:names:tc:opendocument:xmlns:office:1.0"' +
    ' xmlns:style="urn:oasis:names:tc:opendocument:xmlns:style:1.0"' +
    ' xmlns:text="urn:oasis:names:tc:opendocument:xmlns:text:1.0"' +
    ' xmlns:table="urn:oasis:names:tc:opendocument:xmlns:table:1.0"' +
    ' xmlns:draw="urn:oasis:names:tc:opendocument:xmlns:drawing:1.0"' +
    ' xmlns:fo="urn:oasis:names:tc:opendocument:xmlns:xsl-fo-compatible:1.0"' +
    ' xmlns:xlink="http://www.w3.org/1999/xlink"' +
    ' xmlns:svg="urn:oasis:names:tc:opendocument:xmlns:svg-compatible:1.0"' +
    ' xmlns:meta="urn:oasis:names:tc:opendocument:xmlns:meta:1.0"' +
    ' office:version="1.2"';

  HeadingSizes: array[1..6] of string = ('24pt', '18pt', '14pt', '12pt', '10pt', '8pt');

  StylesXml =
    XmlHeader +
    '<office:document-styles' + OfficeNamespaces + '>' +
    '<office:styles>' +
    '<style:default-style style:family="paragraph">' +
    '<style:paragraph-properties style:tab-stop-distance="0.5in"/>' +
    '<style:text-properties fo:font-family="''Liberation Serif''" ' +
    'style:font-family-generic="roman" fo:font-size="12pt"/>' +
    '</style:default-style>' +
    '<style:style style:name="Standard" style:family="paragraph" style:class="text">' +
    '<style:paragraph-properties fo:margin-top="0in" fo:margin-bottom="0.0835in" fo:line-height="140%"/>' +
    '</style:style>' +
    '<style:style style:name="Heading" style:family="paragraph" style:parent-style-name="Standard" ' +
    'style:next-style-name="Standard" style:class="text">' +
    '<style:paragraph-properties fo:margin-top="0.1665in" fo:margin-bottom="0.0835in" fo:keep-with-next="always"/>' +
    '<style:text-properties fo:font-weight="bold"/>' +
    '</style:style>' +
    '{headings}' +
    '<style:style style:name="Preformatted_20_Text" style:display-name="Preformatted Text" ' +
    'style:family="paragraph" style:parent-style-name="Standard" style:class="html">' +
    '<style:paragraph-properties fo:margin-top="0in" fo:margin-bottom="0in" fo:line-height="100%"/>' +
    '<style:text-properties fo:font-family="''Liberation Mono''" style:font-family-generic="modern" fo:font-size="10pt"/>' +
    '</style:style>' +
    '<style:style style:name="Horizontal_20_Line" style:display-name="Horizontal Line" ' +
    'style:family="paragraph" style:parent-style-name="Standard" style:class="html">' +
    '<style:paragraph-properties fo:margin-top="0in" fo:margin-bottom="0.1965in" ' +
    'fo:border-bottom="0.75pt solid #808080" fo:padding="0in"/>' +
    '<style:text-properties fo:font-size="6pt"/>' +
    '</style:style>' +
    '</office:styles>' +
    '<office:automatic-styles>' +
    '<style:page-layout style:name="pm1">' +
    '<style:page-layout-properties fo:page-width="8.5in" fo:page-height="11in" ' +
    'style:print-orientation="portrait" fo:margin-top="1in" fo:margin-bottom="1in" ' +
    'fo:margin-left="1in" fo:margin-right="1in"/>' +
    '</style:page-layout>' +
    '</office:automatic-styles>' +
    '<office:master-styles>' +
    '<style:master-page style:name="Standard" style:page-layout-name="pm1"/>' +
    '</office:master-styles>' +
    '</office:document-styles>';

  MetaXml =
    XmlHeader +
    '<office:document-meta' + OfficeNamespaces + '>' +
    '<office:meta><meta:generator>Codebot WordEdit</meta:generator></office:meta>' +
    '</office:document-meta>';

function HeadingStyles: string;
var
  I: Integer;
begin
  Result := '';
  for I := 1 to 6 do
    Result := Result +
      '<style:style style:name="Heading_20_' + IntToStr(I) + '" style:display-name="Heading ' +
      IntToStr(I) + '" style:family="paragraph" style:parent-style-name="Heading" ' +
      'style:next-style-name="Standard" style:default-outline-level="' + IntToStr(I) +
      '" style:class="text">' +
      '<style:text-properties fo:font-size="' + HeadingSizes[I] + '" fo:font-weight="bold"/>' +
      '</style:style>';
end;

{ TOdtWriter converts xhtml to OpenDocument. Text and paragraph formatting
  is collected as OpenDocument style properties, and each distinct set of
  properties becomes an automatic style. }

type
  TOdtWriter = class
  private
    FOut: TTextBuffer;
    FStyles: TTextBuffer;
    FParaStyles: TStringList;
    FTextStyles: TStringList;
    FCellStyles: TStringList;
    FListStyles: TStringList;
    FPictures: TStringList;
    FPictureTypes: TStringList;
    FPictureData: TStringList;
    FTableCount: Integer;
    FInPara: Boolean;
    FParaTag: string;
    FLastSpace: Boolean;
    FPreserve: Boolean;
    FPageBreak: Boolean;
    FListDepth: Integer;
    function StyleKey(Props: TStringList): string;
    function ParaStyle(const Parent: string; Props: TStringList): string;
    function TextStyle(Props: TStringList): string;
    function CellStyle(Border: Boolean; const Background: string): string;
    function ListStyle(Numbered: Boolean; const Kind: string): string;
    procedure ParseCss(const Css: string; Para, Text: TStringList);
    procedure OpenPara(const Parent: string; Props: TStringList; Heading: Integer = 0);
    procedure ClosePara;
    procedure EnsurePara(Props: TStringList);
    procedure Container(N: INode; Para, Text: TStringList);
    procedure Block(N: INode; Para, Text: TStringList);
    procedure List(N: INode; Para, Text: TStringList);
    procedure Table(N: INode; Para, Text: TStringList);
    procedure Inlines(N: INode; Para, Text: TStringList);
    procedure TextRun(const S: string; Text: TStringList);
    procedure Image(N: INode);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Convert(const Xhtml, FileName: string);
  end;

constructor TOdtWriter.Create;
begin
  inherited Create;
  FOut := TTextBuffer.Create;
  FStyles := TTextBuffer.Create;
  FParaStyles := TStringList.Create;
  FTextStyles := TStringList.Create;
  FCellStyles := TStringList.Create;
  FListStyles := TStringList.Create;
  FPictures := TStringList.Create;
  FPictureTypes := TStringList.Create;
  FPictureData := TStringList.Create;
end;

destructor TOdtWriter.Destroy;
begin
  FPictureData.Free;
  FPictureTypes.Free;
  FPictures.Free;
  FListStyles.Free;
  FCellStyles.Free;
  FTextStyles.Free;
  FParaStyles.Free;
  FStyles.Free;
  FOut.Free;
  inherited Destroy;
end;

function IsBlockName(const Name: string): Boolean;
const
  Names: array[0..27] of string = ('p', 'h1', 'h2', 'h3', 'h4', 'h5', 'h6',
    'div', 'blockquote', 'pre', 'ul', 'ol', 'li', 'table', 'figure',
    'figcaption', 'hr', 'address', 'section', 'article', 'header', 'footer',
    'nav', 'aside', 'main', 'details', 'summary', 'dl');
var
  I: Integer;
begin
  for I := Low(Names) to High(Names) do
    if Name = Names[I] then
      Exit(True);
  Result := (Name = 'dt') or (Name = 'dd');
end;

function CopyProps(Props: TStringList): TStringList;
begin
  Result := TStringList.Create;
  if Props <> nil then
    Result.Assign(Props);
end;

{ Properties are written as attributes, so the key of a set of properties is
  the attributes in sorted order }

function TOdtWriter.StyleKey(Props: TStringList): string;
var
  Sorted: TStringList;
  I: Integer;
begin
  Sorted := TStringList.Create;
  try
    for I := 0 to Props.Count - 1 do
      if Props.ValueFromIndex[I] <> '' then
        Sorted.Add(Props.Names[I] + '="' + XmlEscape(Props.ValueFromIndex[I]) + '"');
    Sorted.Sort;
    Result := '';
    for I := 0 to Sorted.Count - 1 do
      Result := Result + ' ' + Sorted[I];
  finally
    Sorted.Free;
  end;
end;

{ Paragraph properties are kept under a p. prefix and text properties under
  a t. prefix so one set can hold both }

function SplitProps(Props: TStringList; const Prefix: string): string;
var
  Part: TStringList;
  I: Integer;
begin
  Part := TStringList.Create;
  try
    for I := 0 to Props.Count - 1 do
      if StrBeginsWith(Props.Names[I], Prefix) and (Props.ValueFromIndex[I] <> '') then
        Part.Add(Copy(Props.Names[I], Length(Prefix) + 1, Length(Props.Names[I])) +
          '="' + XmlEscape(Props.ValueFromIndex[I]) + '"');
    Part.Sort;
    Result := '';
    for I := 0 to Part.Count - 1 do
      Result := Result + ' ' + Part[I];
  finally
    Part.Free;
  end;
end;

function TOdtWriter.ParaStyle(const Parent: string; Props: TStringList): string;
var
  Key, Para, Text: string;
  I: Integer;
begin
  Para := SplitProps(Props, 'p.');
  Text := SplitProps(Props, 't.');
  if (Para = '') and (Text = '') then
    Exit(Parent);
  Key := Parent + '|' + Para + '|' + Text;
  I := FParaStyles.IndexOf(Key);
  if I > -1 then
    Exit('P' + IntToStr(I + 1));
  FParaStyles.Add(Key);
  Result := 'P' + IntToStr(FParaStyles.Count);
  FStyles.Add('<style:style style:name="' + Result + '" style:family="paragraph" ' +
    'style:parent-style-name="' + Parent + '">');
  if Para <> '' then
    FStyles.Add('<style:paragraph-properties' + Para + '/>');
  if Text <> '' then
    FStyles.Add('<style:text-properties' + Text + '/>');
  FStyles.Add('</style:style>');
end;

function TOdtWriter.TextStyle(Props: TStringList): string;
var
  Key: string;
  I: Integer;
begin
  Key := StyleKey(Props);
  if Key = '' then
    Exit('');
  I := FTextStyles.IndexOf(Key);
  if I > -1 then
    Exit('T' + IntToStr(I + 1));
  FTextStyles.Add(Key);
  Result := 'T' + IntToStr(FTextStyles.Count);
  FStyles.Add('<style:style style:name="' + Result + '" style:family="text">' +
    '<style:text-properties' + Key + '/></style:style>');
end;

function TOdtWriter.CellStyle(Border: Boolean; const Background: string): string;
var
  Key, Props: string;
  I: Integer;
begin
  Key := BoolToStr(Border, True) + '|' + Background;
  I := FCellStyles.IndexOf(Key);
  if I > -1 then
    Exit('C' + IntToStr(I + 1));
  FCellStyles.Add(Key);
  Result := 'C' + IntToStr(FCellStyles.Count);
  Props := ' fo:padding="0.0417in"';
  if Border then
    Props := Props + ' fo:border="0.5pt solid #000000"'
  else
    Props := Props + ' fo:border="none"';
  if Background <> '' then
    Props := Props + ' fo:background-color="' + Background + '"';
  FStyles.Add('<style:style style:name="' + Result + '" style:family="table-cell">' +
    '<style:table-cell-properties' + Props + '/></style:style>');
end;

{ A list style is made for bullets and for each kind of numbering used }

function TOdtWriter.ListStyle(Numbered: Boolean; const Kind: string): string;
const
  Bullets: array[0..2] of string = (#$E2#$80#$A2, #$E2#$97#$A6, #$E2#$96#$AA);
var
  Key, NumFormat, Indent: string;
  I: Integer;
begin
  if Numbered then
    Key := 'n' + Kind
  else
    Key := 'b';
  I := FListStyles.IndexOf(Key);
  if I > -1 then
    Exit('L' + IntToStr(I + 1));
  FListStyles.Add(Key);
  Result := 'L' + IntToStr(FListStyles.Count);
  if Kind = 'lower-alpha' then
    NumFormat := 'a'
  else if Kind = 'upper-alpha' then
    NumFormat := 'A'
  else if Kind = 'lower-roman' then
    NumFormat := 'i'
  else if Kind = 'upper-roman' then
    NumFormat := 'I'
  else
    NumFormat := '1';
  FStyles.Add('<text:list-style style:name="' + Result + '">');
  for I := 1 to 10 do
  begin
    Indent := InchStr(0.25 * I + 0.25);
    if Numbered then
      FStyles.Add('<text:list-level-style-number text:level="' + IntToStr(I) +
        '" style:num-suffix="." style:num-format="' + NumFormat + '">')
    else
      FStyles.Add('<text:list-level-style-bullet text:level="' + IntToStr(I) +
        '" text:bullet-char="' + Bullets[(I - 1) mod 3] + '">');
    FStyles.Add('<style:list-level-properties text:list-level-position-and-space-mode="label-alignment">' +
      '<style:list-level-label-alignment text:label-followed-by="listtab" text:list-tab-stop-position="' +
      Indent + '" fo:text-indent="-0.25in" fo:margin-left="' + Indent + '"/>' +
      '</style:list-level-properties>');
    if Numbered then
      FStyles.Add('</text:list-level-style-number>')
    else
      FStyles.Add('</text:list-level-style-bullet>');
  end;
  FStyles.Add('</text:list-style>');
end;

{ ParseCss adds the css of a style attribute to paragraph and text
  properties. Either list may be nil. }

procedure TOdtWriter.ParseCss(const Css: string; Para, Text: TStringList);
var
  Items: TStringList;
  Name, Value, S: string;
  Inches, V, Margin: Double;
  Units: string;
  I, J: Integer;
begin
  Items := TStringList.Create;
  try
    Items.StrictDelimiter := True;
    Items.Delimiter := ';';
    Items.DelimitedText := Css;
    for I := 0 to Items.Count - 1 do
    begin
      J := Pos(':', Items[I]);
      if J < 1 then
        Continue;
      Name := LowerCase(Trim(Copy(Items[I], 1, J - 1)));
      Value := Trim(Copy(Items[I], J + 1, Length(Items[I])));
      if Value = '' then
        Continue;
      if Text <> nil then
      begin
        if Name = 'font-weight' then
        begin
          if (Value = 'bold') or (Value = 'bolder') or (StrToIntDef(Value, 400) >= 600) then
            Text.Values['fo:font-weight'] := 'bold'
          else
            Text.Values['fo:font-weight'] := 'normal';
        end
        else if Name = 'font-style' then
        begin
          if (Value = 'italic') or (Value = 'oblique') then
            Text.Values['fo:font-style'] := 'italic'
          else
            Text.Values['fo:font-style'] := 'normal';
        end
        else if (Name = 'text-decoration') or (Name = 'text-decoration-line') then
        begin
          S := LowerCase(Value);
          if Pos('underline', S) > 0 then
          begin
            Text.Values['style:text-underline-style'] := 'solid';
            Text.Values['style:text-underline-width'] := 'auto';
            Text.Values['style:text-underline-color'] := 'font-color';
          end;
          if Pos('line-through', S) > 0 then
            Text.Values['style:text-line-through-style'] := 'solid';
          if S = 'none' then
          begin
            Text.Values['style:text-underline-style'] := 'none';
            Text.Values['style:text-line-through-style'] := 'none';
          end;
        end
        else if Name = 'color' then
        begin
          S := CssColor(Value);
          if S <> '' then
            Text.Values['fo:color'] := S;
        end
        else if (Name = 'background-color') or (Name = 'background') then
        begin
          S := CssColor(Value);
          if S <> '' then
            Text.Values['fo:background-color'] := S;
        end
        else if Name = 'font-family' then
          Text.Values['fo:font-family'] := Value
        else if Name = 'font-size' then
        begin
          S := LowerCase(Value);
          if StrEndsWith(S, '%') then
            Text.Values['fo:font-size'] := S
          else if SplitLength(S, V, Units) and (Units = 'pt') then
            Text.Values['fo:font-size'] := FloatStr(V) + 'pt'
          else if LengthToInches(S, Inches) and (Units <> '') then
            Text.Values['fo:font-size'] := FloatStr(Inches * 72) + 'pt'
          else if S = 'xx-small' then
            Text.Values['fo:font-size'] := '7pt'
          else if S = 'x-small' then
            Text.Values['fo:font-size'] := '7.5pt'
          else if S = 'small' then
            Text.Values['fo:font-size'] := '10pt'
          else if S = 'medium' then
            Text.Values['fo:font-size'] := '12pt'
          else if S = 'large' then
            Text.Values['fo:font-size'] := '13.5pt'
          else if S = 'x-large' then
            Text.Values['fo:font-size'] := '18pt'
          else if S = 'xx-large' then
            Text.Values['fo:font-size'] := '24pt';
        end
        else if Name = 'vertical-align' then
        begin
          if Value = 'super' then
            Text.Values['style:text-position'] := 'super 58%'
          else if Value = 'sub' then
            Text.Values['style:text-position'] := 'sub 58%';
        end;
      end;
      if Para <> nil then
      begin
        if Name = 'text-align' then
        begin
          S := LowerCase(Value);
          if (S = 'left') or (S = 'right') or (S = 'center') or (S = 'justify') then
            Para.Values['p.fo:text-align'] := S;
        end
        else if (Name = 'margin-left') or (Name = 'padding-left') then
        begin
          if LengthToInches(Value, Inches) then
          begin
            if not StrToFloatInv(StringReplace(Para.Values['p.fo:margin-left'], 'in', '', []), Margin) then
              Margin := 0;
            Para.Values['p.fo:margin-left'] := InchStr(Margin + Inches);
          end;
        end
        else if Name = 'text-indent' then
        begin
          if LengthToInches(Value, Inches) then
            Para.Values['p.fo:text-indent'] := InchStr(Inches);
        end
        else if Name = 'line-height' then
        begin
          S := LowerCase(Value);
          if StrEndsWith(S, '%') then
            Para.Values['p.fo:line-height'] := S
          else if StrToFloatInv(S, V) then
            Para.Values['p.fo:line-height'] := FloatStr(V * 100) + '%'
          else if LengthToInches(S, Inches) then
            Para.Values['p.fo:line-height'] := InchStr(Inches);
        end;
      end;
    end;
  finally
    Items.Free;
  end;
end;

procedure TOdtWriter.OpenPara(const Parent: string; Props: TStringList;
  Heading: Integer = 0);
var
  P: TStringList;
  Name: string;
begin
  ClosePara;
  P := CopyProps(Props);
  try
    if FPageBreak then
      P.Values['p.fo:break-before'] := 'page';
    FPageBreak := False;
    Name := ParaStyle(Parent, P);
  finally
    P.Free;
  end;
  if Heading > 0 then
  begin
    FParaTag := 'text:h';
    FOut.Add('<text:h text:style-name="' + Name + '" text:outline-level="' +
      IntToStr(Heading) + '">');
  end
  else
  begin
    FParaTag := 'text:p';
    FOut.Add('<text:p text:style-name="' + Name + '">');
  end;
  FInPara := True;
  FLastSpace := True;
end;

procedure TOdtWriter.ClosePara;
begin
  if not FInPara then
    Exit;
  FOut.Add('</' + FParaTag + '>');
  FInPara := False;
end;

procedure TOdtWriter.EnsurePara(Props: TStringList);
begin
  if not FInPara then
    OpenPara('Standard', Props);
end;

{ Container writes the children of an element which can hold both blocks
  and inline content. Inline content outside a block is placed in a
  paragraph of its own. }

procedure TOdtWriter.Container(N: INode; Para, Text: TStringList);
var
  C: INode;
begin
  for C in ChildNodes(N) do
  begin
    if C.Kind = nkElement then
    begin
      if IsBlockName(NameOf(C)) then
      begin
        ClosePara;
        Block(C, Para, Text);
        Continue;
      end;
    end
    else if C.Kind = nkText then
    begin
      if (not FInPara) and (Trim(C.Text) = '') then
        Continue;
    end
    else
    begin
      if Pos('pagebreak', LowerCase(C.Text)) > 0 then
      begin
        ClosePara;
        FPageBreak := True;
      end;
      Continue;
    end;
    EnsurePara(Para);
    Inlines(C, Para, Text);
  end;
  ClosePara;
end;

procedure TOdtWriter.Block(N: INode; Para, Text: TStringList);
var
  Name: string;
  P, T: TStringList;
  Level: Integer;
begin
  Name := NameOf(N);
  if (Name = 'script') or (Name = 'style') then
    Exit;
  P := CopyProps(Para);
  T := CopyProps(Text);
  try
    ParseCss(AttrOf(N, 'style'), P, T);
    if Name = 'p' then
    begin
      OpenPara('Standard', P);
      Inlines(N, P, T);
      ClosePara;
    end
    else if (Length(Name) = 2) and (Name[1] = 'h') and (Name[2] in ['1'..'6']) then
    begin
      Level := Ord(Name[2]) - Ord('0');
      OpenPara('Heading_20_' + IntToStr(Level), P, Level);
      Inlines(N, P, T);
      ClosePara;
    end
    else if Name = 'pre' then
    begin
      OpenPara('Preformatted_20_Text', P);
      FPreserve := True;
      try
        Inlines(N, P, T);
      finally
        FPreserve := False;
      end;
      ClosePara;
    end
    else if Name = 'hr' then
    begin
      OpenPara('Horizontal_20_Line', nil);
      ClosePara;
    end
    else if (Name = 'ul') or (Name = 'ol') then
      List(N, P, T)
    else if Name = 'table' then
      Table(N, P, T)
    else if Name = 'blockquote' then
    begin
      ParseCss('margin-left: 0.5in', P, nil);
      Container(N, P, T);
    end
    else if (Name = 'figcaption') or (Name = 'summary') or (Name = 'dt') then
    begin
      if Name = 'figcaption' then
        T.Values['fo:font-style'] := 'italic'
      else
        T.Values['fo:font-weight'] := 'bold';
      Container(N, P, T);
    end
    else if Name = 'dd' then
    begin
      ParseCss('margin-left: 0.5in', P, nil);
      Container(N, P, T);
    end
    else
      Container(N, P, T);
  finally
    T.Free;
    P.Free;
  end;
end;

procedure TOdtWriter.List(N: INode; Para, Text: TStringList);
var
  Item: INode;
  Css, Kind: string;
  Items: TStringList;
  I: Integer;
begin
  ClosePara;
  Kind := '';
  Css := LowerCase(AttrOf(N, 'style'));
  I := Pos('list-style-type:', StringReplace(Css, ' ', '', [rfReplaceAll]));
  if I > 0 then
  begin
    Items := TStringList.Create;
    try
      Items.Delimiter := ';';
      Items.StrictDelimiter := True;
      Items.DelimitedText := StringReplace(Css, ' ', '', [rfReplaceAll]);
      Kind := Items.Values['list-style-type'];
      if Kind = '' then
        for I := 0 to Items.Count - 1 do
          if StrBeginsWith(Items[I], 'list-style-type:') then
            Kind := Copy(Items[I], 17, Length(Items[I]));
    finally
      Items.Free;
    end;
  end;
  { Only the outer list names a style, and lists inside it use its levels }
  if FListDepth = 0 then
    FOut.Add('<text:list text:style-name="' + ListStyle(NameOf(N) = 'ol', Kind) + '">')
  else
    FOut.Add('<text:list>');
  Inc(FListDepth);
  try
    for Item in N.Nodes do
    begin
      if NameOf(Item) <> 'li' then
        Continue;
      FOut.Add('<text:list-item>');
      Container(Item, Para, Text);
      FOut.Add('</text:list-item>');
    end;
  finally
    Dec(FListDepth);
  end;
  FOut.Add('</text:list>');
end;

{ Tables are laid out on a grid, so cells spanning rows and columns can be
  given the covered cells OpenDocument expects }

type
  TGridCell = record
    Node: INode;
    Start: Boolean;
    Covered: Boolean;
  end;
  TGridRow = array of TGridCell;

procedure TOdtWriter.Table(N: INode; Para, Text: TStringList);
var
  Rows: array of INode;
  Grid: array of TGridRow;
  Columns, R, C, Col, ColSpan, RowSpan, I, J: Integer;
  Border: Boolean;
  Cell: INode;
  Css, Background, Span: string;
  T: TStringList;
  Saved: Integer;

  procedure AddRows(Parent: INode);
  var
    Child: INode;
    Name: string;
  begin
    for Child in Parent.Nodes do
    begin
      Name := NameOf(Child);
      if Name = 'tr' then
      begin
        SetLength(Rows, Length(Rows) + 1);
        Rows[High(Rows)] := Child;
      end
      else if (Name = 'thead') or (Name = 'tbody') or (Name = 'tfoot') then
        AddRows(Child);
    end;
  end;

  procedure Need(Row, Column: Integer);
  var
    K: Integer;
  begin
    if Row >= Length(Grid) then
      SetLength(Grid, Row + 1);
    if Column >= Length(Grid[Row]) then
    begin
      K := Length(Grid[Row]);
      SetLength(Grid[Row], Column + 1);
      while K <= Column do
      begin
        Grid[Row][K].Node := nil;
        Grid[Row][K].Start := False;
        Grid[Row][K].Covered := False;
        Inc(K);
      end;
    end;
  end;

  function Taken(Row, Column: Integer): Boolean;
  begin
    Result := (Row < Length(Grid)) and (Column < Length(Grid[Row])) and
      (Grid[Row][Column].Start or Grid[Row][Column].Covered);
  end;

begin
  ClosePara;
  Rows := nil;
  Grid := nil;
  AddRows(N);
  if Length(Rows) = 0 then
    Exit;
  SetLength(Grid, Length(Rows));
  Columns := 0;
  for R := 0 to High(Rows) do
  begin
    Col := 0;
    for Cell in Rows[R].Nodes do
    begin
      if (NameOf(Cell) <> 'td') and (NameOf(Cell) <> 'th') then
        Continue;
      while Taken(R, Col) do
        Inc(Col);
      ColSpan := EnsureRange(StrToIntDef(AttrOf(Cell, 'colspan'), 1), 1, 1000);
      RowSpan := EnsureRange(StrToIntDef(AttrOf(Cell, 'rowspan'), 1), 1, Length(Rows) - R);
      for I := R to R + RowSpan - 1 do
        for J := Col to Col + ColSpan - 1 do
        begin
          Need(I, J);
          Grid[I][J].Covered := (I <> R) or (J <> Col);
        end;
      Grid[R][Col].Start := True;
      Grid[R][Col].Covered := False;
      Grid[R][Col].Node := Cell;
      Inc(Col, ColSpan);
      Columns := Max(Columns, Col);
    end;
  end;
  if Columns = 0 then
    Exit;
  Border := StrToIntDef(AttrOf(N, 'border'), 0) > 0;
  if not Border then
    Border := Pos('border', LowerCase(AttrOf(N, 'style'))) > 0;
  Inc(FTableCount);
  FOut.Add('<table:table table:name="Table' + IntToStr(FTableCount) + '">');
  FOut.Add('<table:table-column table:number-columns-repeated="' + IntToStr(Columns) + '"/>');
  { Lists do not continue into tables }
  Saved := FListDepth;
  FListDepth := 0;
  try
    for R := 0 to High(Grid) do
    begin
      FOut.Add('<table:table-row>');
      for C := 0 to Columns - 1 do
      begin
        if (C < Length(Grid[R])) and Grid[R][C].Covered then
        begin
          FOut.Add('<table:covered-table-cell/>');
          Continue;
        end;
        if (C >= Length(Grid[R])) or (not Grid[R][C].Start) then
        begin
          FOut.Add('<table:table-cell table:style-name="' + CellStyle(Border, '') +
            '" office:value-type="string"><text:p/></table:table-cell>');
          Continue;
        end;
        Cell := Grid[R][C].Node;
        Css := LowerCase(AttrOf(Cell, 'style'));
        Background := '';
        I := Pos('background-color', Css);
        if I > 0 then
        begin
          Background := Copy(Css, I, Length(Css));
          Background := Copy(Background, Pos(':', Background) + 1, Length(Background));
          J := Pos(';', Background);
          if J > 0 then
            Background := Copy(Background, 1, J - 1);
          Background := CssColor(Background);
        end;
        Span := '';
        ColSpan := StrToIntDef(AttrOf(Cell, 'colspan'), 1);
        RowSpan := StrToIntDef(AttrOf(Cell, 'rowspan'), 1);
        if ColSpan > 1 then
          Span := Span + ' table:number-columns-spanned="' + IntToStr(ColSpan) + '"';
        if RowSpan > 1 then
          Span := Span + ' table:number-rows-spanned="' + IntToStr(Min(RowSpan, Length(Grid) - R)) + '"';
        FOut.Add('<table:table-cell table:style-name="' + CellStyle(Border, Background) +
          '" office:value-type="string"' + Span + '>');
        T := CopyProps(Text);
        try
          if NameOf(Cell) = 'th' then
            T.Values['fo:font-weight'] := 'bold';
          ParseCss(AttrOf(Cell, 'style'), nil, T);
          J := FOut.FLength;
          Container(Cell, Para, T);
          { A cell holds at least one paragraph }
          if FOut.FLength = J then
            FOut.Add('<text:p/>');
        finally
          T.Free;
        end;
        FOut.Add('</table:table-cell>');
      end;
      FOut.Add('</table:table-row>');
    end;
  finally
    FListDepth := Saved;
  end;
  FOut.Add('</table:table>');
end;

procedure TOdtWriter.Inlines(N: INode; Para, Text: TStringList);
var
  C: INode;
  Name, Href: string;
  T: TStringList;
begin
  for C in ChildNodes(N) do
  begin
    if C.Kind = nkText then
    begin
      TextRun(C.Text, Text);
      Continue;
    end;
    if C.Kind <> nkElement then
    begin
      if Pos('pagebreak', LowerCase(C.Text)) > 0 then
        FPageBreak := True;
      Continue;
    end;
    Name := NameOf(C);
    if IsBlockName(Name) then
    begin
      { A block inside inline content ends the paragraph }
      ClosePara;
      Block(C, Para, Text);
      Continue;
    end;
    if (Name = 'script') or (Name = 'style') then
      Continue;
    EnsurePara(Para);
    if Name = 'br' then
    begin
      FOut.Add('<text:line-break/>');
      FLastSpace := True;
      Continue;
    end;
    if Name = 'img' then
    begin
      Image(C);
      FLastSpace := False;
      Continue;
    end;
    T := CopyProps(Text);
    try
      if (Name = 'strong') or (Name = 'b') then
        T.Values['fo:font-weight'] := 'bold'
      else if (Name = 'em') or (Name = 'i') or (Name = 'cite') or (Name = 'dfn') then
        T.Values['fo:font-style'] := 'italic'
      else if (Name = 'u') or (Name = 'ins') then
      begin
        T.Values['style:text-underline-style'] := 'solid';
        T.Values['style:text-underline-width'] := 'auto';
        T.Values['style:text-underline-color'] := 'font-color';
      end
      else if (Name = 's') or (Name = 'strike') or (Name = 'del') then
        T.Values['style:text-line-through-style'] := 'solid'
      else if Name = 'sub' then
        T.Values['style:text-position'] := 'sub 58%'
      else if Name = 'sup' then
        T.Values['style:text-position'] := 'super 58%'
      else if (Name = 'code') or (Name = 'kbd') or (Name = 'samp') or (Name = 'tt') then
        T.Values['fo:font-family'] := '''Liberation Mono'''
      else if Name = 'mark' then
        T.Values['fo:background-color'] := '#ffff00';
      ParseCss(AttrOf(C, 'style'), nil, T);
      if Name = 'a' then
      begin
        Href := AttrOf(C, 'href');
        FOut.Add('<text:a xlink:type="simple" xlink:href="' + XmlEscape(Href) + '">');
        Inlines(C, Para, T);
        FOut.Add('</text:a>');
      end
      else
        Inlines(C, Para, T);
    finally
      T.Free;
    end;
  end;
end;

{ TextRun writes text with the current text properties. Outside of
  preformatted text white space collapses as it does in html. }

procedure TOdtWriter.TextRun(const S: string; Text: TStringList);
var
  Buffer: TTextBuffer;
  Run, Style: string;
  I, Spaces: Integer;

  procedure Flush;
  begin
    if Run <> '' then
      Buffer.Add(XmlEscape(Run));
    Run := '';
  end;

begin
  if S = '' then
    Exit;
  EnsurePara(nil);
  Buffer := TTextBuffer.Create;
  try
    Run := '';
    if FPreserve then
    begin
      I := 1;
      while I <= Length(S) do
      begin
        if S[I] = ' ' then
        begin
          Spaces := 0;
          while (I <= Length(S)) and (S[I] = ' ') do
          begin
            Inc(Spaces);
            Inc(I);
          end;
          Run := Run + ' ';
          if Spaces > 1 then
          begin
            Flush;
            Buffer.Add('<text:s text:c="' + IntToStr(Spaces - 1) + '"/>');
          end;
          Continue;
        end;
        if S[I] = #9 then
        begin
          Flush;
          Buffer.Add('<text:tab/>');
        end
        else if S[I] = #10 then
        begin
          Flush;
          Buffer.Add('<text:line-break/>');
        end
        else if S[I] <> #13 then
          Run := Run + S[I];
        Inc(I);
      end;
      Flush;
    end
    else
    begin
      Run := CollapseSpace(S);
      if FLastSpace and (Run <> '') and (Run[1] = ' ') then
        Delete(Run, 1, 1);
      if Run = '' then
        Exit;
      FLastSpace := Run[Length(Run)] = ' ';
      Flush;
    end;
    Style := '';
    if Text <> nil then
      Style := TextStyle(Text);
    if Style <> '' then
      FOut.Add('<text:span text:style-name="' + Style + '">' + Buffer.Text + '</text:span>')
    else
      FOut.Add(Buffer.Text);
  finally
    Buffer.Free;
  end;
end;

{ Images are stored in the Pictures folder of the file and placed in the
  text as characters. Their size comes from their attributes or style, or
  from the image itself, and is limited to the width of the text. }

procedure TOdtWriter.Image(N: INode);
var
  MimeType, Data, Name, Css, S: string;
  PixelWidth, PixelHeight: Integer;
  Width, Height, Ratio, Inches: Double;
  P: TStringList;
begin
  if not DecodeDataUri(AttrOf(N, 'src'), MimeType, Data) then
    Exit;
  if ExtOfMimeType(MimeType) = '' then
    Exit;
  Width := 0;
  Height := 0;
  if LengthToInches(AttrOf(N, 'width'), Inches) then
    Width := Inches;
  if LengthToInches(AttrOf(N, 'height'), Inches) then
    Height := Inches;
  Css := AttrOf(N, 'style');
  if Css <> '' then
  begin
    P := TStringList.Create;
    try
      P.StrictDelimiter := True;
      P.Delimiter := ';';
      P.DelimitedText := StringReplace(LowerCase(Css), ' ', '', [rfReplaceAll]);
      S := P.Values['width'];
      if (S <> '') and LengthToInches(S, Inches) then
        Width := Inches;
      S := P.Values['height'];
      if (S <> '') and LengthToInches(S, Inches) then
        Height := Inches;
    finally
      P.Free;
    end;
  end;
  if ImagePixelSize(Data, PixelWidth, PixelHeight) then
  begin
    Ratio := PixelHeight / PixelWidth;
    if (Width = 0) and (Height = 0) then
    begin
      Width := PixelWidth / PixelsPerInch;
      Height := PixelHeight / PixelsPerInch;
    end
    else if Width = 0 then
      Width := Height / Ratio
    else if Height = 0 then
      Height := Width * Ratio;
  end
  else
  begin
    if Width = 0 then
      Width := 2;
    if Height = 0 then
      Height := Width;
  end;
  if Width > TextWidthInches then
  begin
    Height := Height * TextWidthInches / Width;
    Width := TextWidthInches;
  end;
  Name := 'Pictures/image' + IntToStr(FPictures.Count + 1) + ExtOfMimeType(MimeType);
  FPictures.Add(Name);
  FPictureTypes.Add(MimeType);
  FPictureData.Add(Data);
  FOut.Add('<draw:frame draw:style-name="fr1" draw:name="Image' + IntToStr(FPictures.Count) +
    '" text:anchor-type="as-char" svg:width="' + InchStr(Width) + '" svg:height="' +
    InchStr(Height) + '" draw:z-index="0"><draw:image xlink:href="' + Name +
    '" xlink:type="simple" xlink:show="embed" xlink:actuate="onLoad" draw:mime-type="' +
    MimeType + '"/></draw:frame>');
end;

{ The mimetype entry comes first and is stored without compression, so the
  type of the file can be recognized from its first bytes }

procedure TOdtWriter.Convert(const Xhtml, FileName: string);
var
  Doc: IDocument;
  Body: INode;
  Content, Manifest: string;
  Zipper: TZipper;
  Streams: TList;
  I: Integer;

  procedure AddEntry(const Name, Data: string; Store: Boolean);
  var
    Stream: TMemoryStream;
    Entry: TZipFileEntry;
  begin
    Stream := TMemoryStream.Create;
    Streams.Add(Stream);
    if Data <> '' then
      Stream.WriteBuffer(Data[1], Length(Data));
    Stream.Position := 0;
    Entry := Zipper.Entries.AddFileEntry(Stream, Name);
    if Store then
      Entry.CompressionLevel := clnone;
  end;

  function ManifestEntry(const Path, MimeType: string): string;
  begin
    Result := '<manifest:file-entry manifest:full-path="' + Path +
      '" manifest:media-type="' + MimeType + '"/>';
  end;

begin
  Doc := ParseXml(Xhtml);
  Body := Doc.Root;
  if (Body <> nil) and (NameOf(Body) = 'html') then
    Body := FirstElement(Body, 'body');
  if Body = nil then
    raise Exception.Create('The document could not be read as xhtml');
  FStyles.Add('<style:style style:name="fr1" style:family="graphic">' +
    '<style:graphic-properties style:vertical-pos="top" style:vertical-rel="baseline"/>' +
    '</style:style>');
  Container(Body, nil, nil);
  Content := XmlHeader +
    '<office:document-content' + OfficeNamespaces + '>' +
    '<office:automatic-styles>' + FStyles.Text + '</office:automatic-styles>' +
    '<office:body><office:text>' + FOut.Text + '</office:text></office:body>' +
    '</office:document-content>';
  Manifest := XmlHeader +
    '<manifest:manifest xmlns:manifest="urn:oasis:names:tc:opendocument:xmlns:manifest:1.0" ' +
    'manifest:version="1.2">' +
    '<manifest:file-entry manifest:full-path="/" manifest:version="1.2" ' +
    'manifest:media-type="' + OdtMimeType + '"/>' +
    ManifestEntry('content.xml', 'text/xml') +
    ManifestEntry('styles.xml', 'text/xml') +
    ManifestEntry('meta.xml', 'text/xml');
  for I := 0 to FPictures.Count - 1 do
    Manifest := Manifest + ManifestEntry(FPictures[I], FPictureTypes[I]);
  Manifest := Manifest + '</manifest:manifest>';
  Streams := TList.Create;
  Zipper := TZipper.Create;
  try
    Zipper.FileName := FileName;
    AddEntry('mimetype', OdtMimeType, True);
    AddEntry('META-INF/manifest.xml', Manifest, False);
    AddEntry('content.xml', Content, False);
    AddEntry('styles.xml', StringReplace(StylesXml, '{headings}', HeadingStyles, []), False);
    AddEntry('meta.xml', MetaXml, False);
    { Images are already compressed }
    for I := 0 to FPictures.Count - 1 do
      AddEntry(FPictures[I], FPictureData[I], True);
    Zipper.ZipAllFiles;
  finally
    Zipper.Free;
    for I := 0 to Streams.Count - 1 do
      TObject(Streams[I]).Free;
    Streams.Free;
  end;
end;

procedure HtmlToOdt(const Xhtml, FileName: string);
var
  Writer: TOdtWriter;
begin
  Writer := TOdtWriter.Create;
  try
    Writer.Convert(Xhtml, FileName);
  finally
    Writer.Free;
  end;
end;

initialization
  Invariant := DefaultFormatSettings;
  Invariant.DecimalSeparator := '.';
  Invariant.ThousandSeparator := ',';
end.
