(********************************************************)
(*                                                      *)
(*  Codebot Pascal Library                              *)
(*  http://cross.codebot.org                            *)
(*  Modified October 2026                               *)
(*                                                      *)
(********************************************************)

unit Codebot.WordEdit.Controls;

{$i wordedit.inc}

interface

uses
  Classes, SysUtils, Graphics, Controls, Forms, Dialogs, URIParser,
  Codebot.System,
  Codebot.Text,
  Codebot.Text.Json,
  Codebot.Graphics.Types,
  Codebot.WebKit.Controls,
  Codebot.WordEdit.Converters;

type
  TWordEditTheme = (
    { Follow the light or dark preference of the system }
    wtSystem,
    { Always use the light theme }
    wtLight,
    { Always use the dark theme }
    wtDark);

{ Options for finding text in the document }

  TWordEditSearchOption = (
    { Match upper and lower case letters exactly }
    soMatchCase,
    { Match only whole words }
    soWholeWord);
  TWordEditSearchOptions = set of TWordEditSearchOption;

{ How an image is placed among the text around it }

  TWordEditImageAlign = (
    { The image sits in the line of text like a character }
    iaInline,
    { Text wraps around the right side of the image }
    iaLeft,
    { The image is centered on a line of its own }
    iaCenter,
    { Text wraps around the left side of the image }
    iaRight);

{ An image as the image dialog edits it. Source is a data uri for an image
  stored in the document. Width and Height are 0 when they are not set. The
  margins are in pixels. A centered image has automatic left and right
  margins, which center it, so its MarginLeft and MarginRight are ignored. }

  TWordEditImage = record
    Source: string;
    Description: string;
    Width: Integer;
    Height: Integer;
    Align: TWordEditImageAlign;
    MarginTop: Integer;
    MarginRight: Integer;
    MarginBottom: Integer;
    MarginLeft: Integer;
  end;

{ The vertical position of text }

  TWordEditFontPosition = (
    { Text on the line }
    fpNormal,
    { Smaller text raised above the line }
    fpSuperscript,
    { Smaller text lowered below the line }
    fpSubscript);

{ A font as the font dialog edits it. Size and Spacing are in points, and
  Spacing is the space added between letters. A Color or Background with
  an alpha of 0 is not set, which is the automatic color of the text, or no
  highlight. }

  TWordEditFont = record
    Family: string;
    Size: Double;
    Bold: Boolean;
    Italic: Boolean;
    Underline: Boolean;
    Strikethrough: Boolean;
    SmallCaps: Boolean;
    AllCaps: Boolean;
    Position: TWordEditFontPosition;
    Spacing: Double;
    Color: TColorB;
    Background: TColorB;
  end;

{ Pick image events occur when the user browses for an image to insert.
  Set FileName to the image to insert, or set Accept to False to cancel. }

  TWordEditPickImageEvent = procedure(Sender: TObject; var FileName: string;
    var Accept: Boolean) of object;

{ TCustomWordEdit is a rich text editor control. It hosts the HugeRTE editor
  inside a TWebBrowser and works without a network.

  The page and HugeRTE are stored in wordeditassets.res. They are written to
  a cache folder of the user the first time an editor is created, under a
  folder named after a checksum of the assets, and loaded from there with
  file://.

  The page talks to the control through javascript prompt dialogs, which are
  handled in BrowserScriptDialog, and the control calls the page using
  ExecuteScript. ExecuteScript returns nothing, so values the control needs
  right away, such as the html of the document, are requested from the page,
  and the control processes messages until the reply arrives.

  Settings the editor is created with, such as the toolbar and the theme,
  reload the page when they change after it is loaded. The content is kept.

  Nothing is loaded at design time, where the control paints some fake rich
  text instead. }

  TCustomWordEdit = class(TCustomControl)
  private
    FBrowser: TWebBrowser;
    FEditorUri: string;
    FReady: Boolean;
    FHtml: string;
    FStale: Boolean;
    FModified: Boolean;
    FRequesting: Boolean;
    FRequestId: Integer;
    FReplied: Boolean;
    FReply: string;
    FContentStyle: string;
    FDeveloperTools: Boolean;
    FMenuBar: Boolean;
    FPageView: Boolean;
    FPlaceholder: string;
    FReadOnly: Boolean;
    FSpellCheck: Boolean;
    FStatusBar: Boolean;
    FTheme: TWordEditTheme;
    FToolBar: Boolean;
    FOnChange: TNotifyEvent;
    FOnModifiedChange: TNotifyEvent;
    FOnPickImage: TWordEditPickImageEvent;
    FOnReady: TNotifyEvent;
    FOnSelectionChange: TNotifyEvent;
    FSearchIndex: Integer;
    FSearchCount: Integer;
    FFindDialog: TComponent;
    FImageDialog: TComponent;
    FImageRequest: string;
    FColorRequest: string;
    FFontDialog: TComponent;
    FFontRequest: string;
    procedure CreateBrowser;
    procedure BrowserContextMenu(Sender: TObject; X, Y: Integer;
      HitTest: TWebHitTest; const Link, Media: string; var Handled: Boolean);
    procedure BrowserNavigate(Sender: TObject; const Uri: string;
      var Action: TWebNavigateAction);
    procedure BrowserScriptDialog(Sender: TObject; Dialog: TWebScriptDialog;
      const Message: string; var Input: string; var Accepted: Boolean;
      var Handled: Boolean);
    function ExecuteCommand(const Command: string; var Data: string): Boolean;
    function Config: string;
    function Request(const What: string; out Value: string): Boolean;
    procedure Script(const S: string);
    procedure Reinitialize;
    procedure SetModifiedState(Value: Boolean);
    function GetHtml: string;
    procedure SetHtml(const Value: string);
    function GetText: string;
    procedure SetContentStyle(const Value: string);
    procedure SetDeveloperTools(Value: Boolean);
    procedure SetMenuBar(Value: Boolean);
    procedure SetModified(Value: Boolean);
    procedure SetPageView(Value: Boolean);
    procedure SetPlaceholder(const Value: string);
    procedure SetReadOnly(Value: Boolean);
    procedure SetSpellCheck(Value: Boolean);
    procedure SetStatusBar(Value: Boolean);
    procedure SetTheme(Value: TWordEditTheme);
    procedure SetToolBar(Value: Boolean);
    function Search(const Op, Text: string; Options: TWordEditSearchOptions): Boolean;
    procedure ShowFindAsync(Data: PtrInt);
    procedure ShowImageAsync(Data: PtrInt);
    procedure ShowColorAsync(Data: PtrInt);
    procedure ShowFontAsync(Data: PtrInt);
    procedure ClipboardAsync(Data: PtrInt);
  protected
    procedure Paint; override;
    procedure DoEnter; override;
    { The methods below are called in response to changes in the editor }
    procedure DoReady; virtual;
    procedure DoChange; virtual;
    procedure DoModifiedChange; virtual;
    procedure DoSelectionChange; virtual;
    procedure DoPickImage(var FileName: string; var Accept: Boolean); virtual;
    { The browser hosting the editor, or nil at design time }
    property Browser: TWebBrowser read FBrowser;
    { Css added to the styles of the document }
    property ContentStyle: string read FContentStyle write SetContentStyle;
    { When DeveloperTools is true the inspector can be shown from the context
      menu of the browser }
    property DeveloperTools: Boolean read FDeveloperTools write SetDeveloperTools default False;
    { Show the menu bar of the editor }
    property MenuBar: Boolean read FMenuBar write SetMenuBar default False;
    { Show the document as a page on a gray background, or fill the control }
    property PageView: Boolean read FPageView write SetPageView default True;
    { Text shown while the document is empty }
    property Placeholder: string read FPlaceholder write SetPlaceholder;
    { When ReadOnly is true the user cannot edit the document }
    property ReadOnly: Boolean read FReadOnly write SetReadOnly default False;
    { Use the spell checker of the browser }
    property SpellCheck: Boolean read FSpellCheck write SetSpellCheck default True;
    { Show the status bar of the editor with the element path and word count }
    property StatusBar: Boolean read FStatusBar write SetStatusBar default False;
    { The light or dark theme of the editor }
    property Theme: TWordEditTheme read FTheme write SetTheme default wtSystem;
    { Show the toolbar of the editor }
    property ToolBar: Boolean read FToolBar write SetToolBar default True;
    { OnChange is invoked when the user changes the document }
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
    { OnModifiedChange is invoked when Modified changes }
    property OnModifiedChange: TNotifyEvent read FOnModifiedChange write FOnModifiedChange;
    { OnPickImage is invoked when the user browses for an image. When it is
      not assigned an open dialog is shown. }
    property OnPickImage: TWordEditPickImageEvent read FOnPickImage write FOnPickImage;
    { OnReady is invoked each time the editor has loaded }
    property OnReady: TNotifyEvent read FOnReady write FOnReady;
    { OnSelectionChange is invoked when the selection moves or its
      formatting changes }
    property OnSelectionChange: TNotifyEvent read FOnSelectionChange write FOnSelectionChange;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    { Remove the content of the document }
    procedure Clear;
    { Load a document from an html file, or from an OpenDocument text file
      when its extension is .odt }
    procedure LoadFromFile(const FileName: string);
    { Save the document as a complete html file, or as an OpenDocument text
      file when its extension is .odt. Saving an OpenDocument file requires
      the editor to be ready. }
    procedure SaveToFile(const FileName: string);
    { Run a HugeRTE command, such as Bold, Indent, or FontName, with an
      optional value }
    procedure ExecCommand(const Command: string; const Value: string = '');
    { Insert html at the selection }
    procedure InsertHtml(const Html: string);
    { Undo the last change }
    procedure Undo;
    { Redo the last change which was undone }
    procedure Redo;
    { Select the whole document }
    procedure SelectAll;
    { Print the document without the editor around it }
    procedure Print;
    { Move the selection to the clipboard }
    procedure CutToClipboard;
    { Copy the selection to the clipboard as html and text }
    procedure CopyToClipboard;
    { Insert the html, image, or text on the clipboard at the selection }
    procedure PasteFromClipboard;
    { Show the advanced color dialog starting with the color of the selection,
      and apply the color to the text, or to the background of the text }
    procedure ChooseColor(Background: Boolean);
    { Show the font dialog starting with the font of the selection, and apply
      the properties the user changed to the selection }
    procedure ChooseFont;
    { Show the font dialog for Font, previewing it with Sample, or with some
      letters when Sample is empty. The result is false when the user
      cancelled. }
    function ShowFontDialog(var Font: TWordEditFont; const Sample: string = ''): Boolean;
    { Highlight every match of Text and select the first. The result is the
      number of matches. }
    function Find(const Text: string; Options: TWordEditSearchOptions = []): Integer;
    { Select the next match, wrapping around to the first }
    function FindNext: Boolean;
    { Select the previous match, wrapping around to the last }
    function FindPrevious: Boolean;
    { Replace the selected match with Text and select the next one. The
      result is false when no match was replaced. }
    function Replace(const Text: string): Boolean;
    { Replace every match of Text with ReplaceWith. The result is the number
      of matches replaced. }
    function ReplaceAll(const Text, ReplaceWith: string;
      Options: TWordEditSearchOptions = []): Integer;
    { Remove the highlights of a search, leaving the selected match selected }
    procedure EndSearch;
    { Show the find dialog, or the replace dialog when Replace is true }
    procedure ShowFindDialog(Replace: Boolean = False);
    { Show the image dialog for Image. The result is false when the user
      cancelled. Insert > Image and double clicking an image show it with
      the selected image. }
    function ShowImageDialog(var Image: TWordEditImage): Boolean;
    { Ask the user for an image file, using OnPickImage when it is assigned
      or an open dialog. The result is false when the user cancelled. }
    function BrowseImage(out FileName: string): Boolean;
    { The position of the selected match, counting from 1, or 0 when there
      is none }
    property SearchIndex: Integer read FSearchIndex;
    { The number of matches of the last search }
    property SearchCount: Integer read FSearchCount;
    { Ready is true when the editor has loaded and can be used }
    property Ready: Boolean read FReady;
    { The html of the document body }
    property Html: string read GetHtml write SetHtml;
    { The document as plain text }
    property Text: string read GetText;
    { Modified is true when the document has changes. Set it to False after
      saving the document. }
    property Modified: Boolean read FModified write SetModified;
  end;

{ TWordEdit }

  TWordEdit = class(TCustomWordEdit)
  published
    property Align;
    property Anchors;
    property BorderSpacing;
    property Constraints;
    property Enabled;
    property TabOrder;
    property TabStop default True;
    property Visible;
    property ContentStyle;
    property DeveloperTools;
    property MenuBar;
    property PageView;
    property Placeholder;
    property ReadOnly;
    property SpellCheck;
    property StatusBar;
    property Theme;
    property ToolBar;
    property OnChange;
    property OnEnter;
    property OnExit;
    property OnModifiedChange;
    property OnPickImage;
    property OnReady;
    property OnSelectionChange;
  end;

{ The data uri of an image file, which stores the image in the document }

function ImageFileToUri(const FileName: string): string;

implementation

uses
  Clipbrd,
  Codebot.Forms.ColorDialog,
  Codebot.WordEdit.Dialogs;

{$r wordeditassets.res}

const
  CommandPrefix = 'wordedit:';
  AssetNames = 'wordeditnames';
  AssetPrefix = 'wordeditasset';
  AssetPage = 'editor.html';
  AssetComplete = '.complete';
  { How long the control waits for the page to reply to a request }
  RequestTimeout = 5000;

{ A saved document is a complete html page, with styles matching the editor
  so it looks the same when opened in a web browser }

  DocumentTemplate =
    '<!DOCTYPE html>'#10 +
    '<html>'#10 +
    '<head>'#10 +
    '<meta charset="utf-8">'#10 +
    '<title>%s</title>'#10 +
    '<style>'#10 +
    'body { font-family: "Liberation Serif", "Times New Roman", serif; font-size: 12pt; line-height: 1.4; }'#10 +
    'table { border-collapse: collapse; }'#10 +
    'table:not([cellpadding]) th, table:not([cellpadding]) td { padding: 0.4rem; }'#10 +
    'table[border]:not([border="0"]):not([style*="border-width"]) th,'#10 +
    'table[border]:not([border="0"]):not([style*="border-width"]) td { border: 1px solid #ccc; }'#10 +
    'img { max-width: 100%%; height: auto; }'#10 +
    '.mce-pagebreak { break-after: page; border: 0; height: 0; }'#10 +
    '</style>'#10 +
    '</head>'#10 +
    '<body>'#10 +
    '%s'#10 +
    '</body>'#10 +
    '</html>'#10;

  MissingAssets =
    '<html><body style="font-family: sans-serif; padding: 2em;">' +
    '<h2>The editor could not be prepared</h2>' +
    '<p>%s</p>' +
    '</body></html>';

{ Assets }

function ResourceText(const Name: string): string;
var
  Stream: TResourceStream;
begin
  { lazres stores resource names in upper case }
  Stream := TResourceStream.Create(HInstance, UpperCase(Name), RT_RCDATA);
  try
    SetLength(Result, Stream.Size);
    if Stream.Size > 0 then
      Stream.ReadBuffer(Result[1], Stream.Size);
  finally
    Stream.Free;
  end;
end;

{ The cache folder of the user, which assets are written to }

function CacheFolder: string;
begin
  {$ifdef windows}
  Result := GetEnvironmentVariable('LOCALAPPDATA');
  if Result = '' then
    Result := GetTempDir(False);
  {$else}
  Result := GetEnvironmentVariable('XDG_CACHE_HOME');
  if Result = '' then
    Result := GetUserDir + '.cache';
  {$endif}
  Result := IncludeTrailingPathDelimiter(Result) + 'codebot' + DirectorySeparator +
    'wordedit' + DirectorySeparator;
end;

{ A 32 bit FNV-1a hash used to name the folder of a set of assets, so
  programs built with different assets do not write over each other }

{$push}{$q-}{$r-}
function Checksum(Hash: LongWord; const S: string): LongWord;
var
  I: Integer;
begin
  Result := Hash;
  for I := 1 to Length(S) do
  begin
    Result := Result xor Ord(S[I]);
    Result := Result * 16777619;
  end;
end;
{$pop}

var
  AssetUri: string;
  AssetError: string;

{ The assets are written once for each program run. The folder holding them
  is complete once its marker file exists, and is not written again. The
  result is the uri of the editor page, or an empty string if the assets
  could not be written. }

function PrepareAssets: string;
var
  Lines: TStringList;
  Names, Paths, Data: TStringList;
  Folder, Line, FileName: string;
  Hash: LongWord;
  I, J: Integer;
begin
  if (AssetUri <> '') or (AssetError <> '') then
    Exit(AssetUri);
  Lines := TStringList.Create;
  Names := TStringList.Create;
  Paths := TStringList.Create;
  Data := TStringList.Create;
  try
    try
      Lines.Text := ResourceText(AssetNames);
      Hash := 2166136261;
      for I := 0 to Lines.Count - 1 do
      begin
        Line := Trim(Lines[I]);
        if not StrBeginsWith(Line, AssetPrefix) then
          Continue;
        J := Pos(' ', Line);
        if J < 1 then
          Continue;
        Names.Add(Copy(Line, 1, J - 1));
        Paths.Add(Trim(Copy(Line, J + 1, Length(Line))));
        Data.Add(ResourceText(Names[Names.Count - 1]));
        Hash := Checksum(Hash, Paths[Paths.Count - 1]);
        Hash := Checksum(Hash, Data[Data.Count - 1]);
      end;
      Folder := CacheFolder + IntToHex(Hash, 8) + DirectorySeparator;
      if not FileExists(Folder + AssetComplete) then
      begin
        for I := 0 to Names.Count - 1 do
        begin
          FileName := Folder + StringReplace(Paths[I], '/', DirectorySeparator, [rfReplaceAll]);
          ForceDirectories(ExtractFileDir(FileName));
          FileWriteStr(FileName, Data[I]);
        end;
        FileWriteStr(Folder + AssetComplete, '');
      end;
      if not FileExists(Folder + AssetPage) then
        raise Exception.Create('The editor page is missing from the assets');
      AssetUri := FilenameToURI(Folder + AssetPage);
    except
      on E: Exception do
        AssetError := E.Message;
    end;
  finally
    Data.Free;
    Paths.Free;
    Names.Free;
    Lines.Free;
  end;
  Result := AssetUri;
end;

function ImageMimeType(const FileName: string): string;
var
  Ext: string;
begin
  Ext := StrLower(FileExtractExt(FileName));
  if Ext = '.png' then
    Result := 'image/png'
  else if (Ext = '.jpg') or (Ext = '.jpeg') then
    Result := 'image/jpeg'
  else if Ext = '.gif' then
    Result := 'image/gif'
  else if Ext = '.webp' then
    Result := 'image/webp'
  else if Ext = '.bmp' then
    Result := 'image/bmp'
  else if Ext = '.svg' then
    Result := 'image/svg+xml'
  else
    Result := 'application/octet-stream';
end;

function HtmlEscape(const S: string): string;
begin
  Result := StringReplace(S, '&', '&amp;', [rfReplaceAll]);
  Result := StringReplace(Result, '<', '&lt;', [rfReplaceAll]);
  Result := StringReplace(Result, '>', '&gt;', [rfReplaceAll]);
end;

function ImageFileToUri(const FileName: string): string;
begin
  Result := 'data:' + ImageMimeType(FileName) + ';base64,' +
    Base64Encode(FileReadStr(FileName));
end;

function JsonBool(Value: Boolean): string;
begin
  if Value then
    Result := 'true'
  else
    Result := 'false';
end;

{ TCustomWordEdit }

constructor TCustomWordEdit.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  ControlStyle := ControlStyle - [csSetCaption];
  Width := 400;
  Height := 300;
  TabStop := True;
  FMenuBar := False;
  FPageView := True;
  FSpellCheck := True;
  FStatusBar := False;
  FToolBar := True;
  if not (csDesigning in ComponentState) then
    CreateBrowser;
end;

destructor TCustomWordEdit.Destroy;
begin
  Application.RemoveAsyncCalls(Self);
  FReady := False;
  inherited Destroy;
end;

{ The browser is a child of the control and is owned by it, so it is not
  stored with the form }

procedure TCustomWordEdit.CreateBrowser;
begin
  FBrowser := TWebBrowser.Create(Self);
  FBrowser.Align := alClient;
  FBrowser.OnContextMenu := BrowserContextMenu;
  FBrowser.OnNavigate := BrowserNavigate;
  FBrowser.OnScriptDialog := BrowserScriptDialog;
  FBrowser.Parent := Self;
  FEditorUri := PrepareAssets;
  if FEditorUri <> '' then
    FBrowser.Load(FEditorUri)
  else
    FBrowser.LoadHtml(Format(MissingAssets, [HtmlEscape(AssetError)]));
end;

{ At design time some fake rich text shows how the editor will look }

procedure TCustomWordEdit.Paint;
var
  R: TRect;
  X, Y: Integer;

  procedure Run(const S: string; Style: TFontStyles);
  begin
    Canvas.Font.Style := Style;
    Canvas.TextOut(X, Y, S);
    Inc(X, Canvas.TextWidth(S));
  end;

  procedure Bar(Height: Integer; const S: string);
  begin
    Canvas.Brush.Color := $F0F0F0;
    Canvas.FillRect(Rect(0, Y, ClientWidth, Y + Height));
    Canvas.Font.Color := $505050;
    Canvas.Font.Style := [];
    Canvas.Font.Size := 9;
    Canvas.TextOut(8, Y + (Height - Canvas.TextHeight(S)) div 2, S);
    Inc(Y, Height);
    Canvas.Pen.Color := $D0D0D0;
    Canvas.Line(0, Y, ClientWidth, Y);
    Inc(Y);
  end;

begin
  R := ClientRect;
  Canvas.Brush.Style := bsSolid;
  Canvas.Brush.Color := clWhite;
  Canvas.FillRect(R);
  { At runtime the browser covers this, so only white shows until it loads }
  if not (csDesigning in ComponentState) then
    Exit;
  Canvas.Font.Name := 'default';
  Y := 0;
  if FMenuBar then
    Bar(24, 'File   Edit   View   Insert   Format   Tools   Table   Help');
  Canvas.Brush.Color := clWhite;
  Canvas.Brush.Style := bsClear;
  Canvas.Font.Color := clBlack;
  X := 24;
  Inc(Y, 16);
  Canvas.Font.Size := 18;
  Run('Document Title', [fsBold]);
  Inc(Y, Canvas.TextHeight('Wg') + 10);
  Canvas.Font.Size := 11;
  X := 24;
  Run('This is a paragraph of ', []);
  Run('bold', [fsBold]);
  Run(' and ', []);
  Run('italic', [fsItalic]);
  Run(' text with some ', []);
  Run('underlined', [fsUnderline]);
  Run(' words.', []);
  Inc(Y, Canvas.TextHeight('Wg') + 10);
  X := 40;
  Run(#$E2#$80#$A2'  The first item of a list', []);
  Inc(Y, Canvas.TextHeight('Wg') + 4);
  X := 40;
  Run(#$E2#$80#$A2'  The second item of a list', []);
  if FStatusBar then
  begin
    Canvas.Brush.Style := bsSolid;
    Y := ClientHeight - 22;
    Canvas.Pen.Color := $D0D0D0;
    Canvas.Line(0, Y, ClientWidth, Y);
    Inc(Y);
    Bar(21, 'p');
  end;
  Canvas.Brush.Style := bsClear;
  Canvas.Pen.Color := clGray;
  Canvas.Pen.Style := psDash;
  Canvas.Rectangle(R);
  Canvas.Pen.Style := psSolid;
  Canvas.Brush.Style := bsSolid;
end;

procedure TCustomWordEdit.DoEnter;
begin
  inherited DoEnter;
  if (FBrowser <> nil) and FBrowser.CanFocus then
    FBrowser.SetFocus;
  if FReady then
    Script('wordedit.focus();');
end;

procedure TCustomWordEdit.Script(const S: string);
begin
  if FBrowser <> nil then
    FBrowser.ExecuteScript(S);
end;

{ The menu of the web view offers to reload the page, which would lose the
  document, so it is only shown where the user can type. HugeRTE shows its
  own menu for links, images, and tables. }

procedure TCustomWordEdit.BrowserContextMenu(Sender: TObject; X, Y: Integer;
  HitTest: TWebHitTest; const Link, Media: string; var Handled: Boolean);
begin
  Handled := not (htEditable in HitTest);
end;

{ Only the editor page is shown. Links and dropped files are not followed,
  which also keeps the control from going online. }

procedure TCustomWordEdit.BrowserNavigate(Sender: TObject; const Uri: string;
  var Action: TWebNavigateAction);
begin
  if ((FEditorUri <> '') and StrBeginsWith(Uri, FEditorUri)) or
    StrBeginsWith(Uri, 'about:', True) or StrBeginsWith(Uri, 'data:', True) or
    StrBeginsWith(Uri, 'blob:', True) then
    Action := naAllow
  else
    Action := naDeny;
end;

procedure TCustomWordEdit.BrowserScriptDialog(Sender: TObject; Dialog: TWebScriptDialog;
  const Message: string; var Input: string; var Accepted: Boolean;
  var Handled: Boolean);
begin
  if (Dialog <> sdPrompt) or (not StrBeginsWith(Message, CommandPrefix)) then
    Exit;
  Handled := True;
  if csDestroying in ComponentState then
  begin
    Accepted := False;
    Exit;
  end;
  Accepted := ExecuteCommand(Copy(Message, Length(CommandPrefix) + 1, Length(Message)), Input);
end;

{ ExecuteCommand carries out a command from the page. Data holds the text
  sent by the page and receives the text returned to it. The result is false
  when the command was declined, which the page receives as null. }

function TCustomWordEdit.ExecuteCommand(const Command: string; var Data: string): Boolean;
var
  I: Integer;
begin
  Result := True;
  if Command = 'config' then
  begin
    FReady := False;
    Data := Config;
  end
  else if Command = 'ready' then
  begin
    Data := FHtml;
    FStale := False;
    FReady := True;
    { The page clears the modified state when it loads the content, which is
      put back once the prompt has returned }
    if FModified then
      Script('wordedit.setModified(true);');
    DoReady;
  end
  else if Command = 'change' then
  begin
    FStale := True;
    DoChange;
  end
  else if Command = 'modified' then
    SetModifiedState(Data = '1')
  else if Command = 'selection' then
    DoSelectionChange
  else if Command = 'reply' then
  begin
    I := Pos(#10, Data);
    if (I > 0) and (StrToIntDef(Copy(Data, 1, I - 1), -1) = FRequestId) then
    begin
      FReply := Copy(Data, I + 1, Length(Data));
      FReplied := True;
    end;
  end
  else if Command = 'imagedialog' then
  begin
    FImageRequest := Data;
    Application.QueueAsyncCall(ShowImageAsync, 0);
  end
  else if Command = 'colordialog' then
  begin
    FColorRequest := Data;
    Application.QueueAsyncCall(ShowColorAsync, 0);
  end
  else if Command = 'fontdialog' then
  begin
    FFontRequest := Data;
    Application.QueueAsyncCall(ShowFontAsync, 0);
  end
  { The cut, copy, and paste keys of the page use the clipboard of the
    control, the same as the menu. Copying requests the selection from the
    page, which cannot reply while it waits for this prompt. }
  else if Command = 'cut' then
    Application.QueueAsyncCall(ClipboardAsync, 0)
  else if Command = 'copy' then
    Application.QueueAsyncCall(ClipboardAsync, 1)
  else if Command = 'paste' then
    Application.QueueAsyncCall(ClipboardAsync, 2)
  { Dialogs are never shown while a prompt is waiting. The browser can hold
    the mouse grab during the click which sent the prompt, and a modal
    dialog would keep it, locking the desktop. They are shown once the
    prompt has returned. }
  else if Command = 'find' then
    Application.QueueAsyncCall(ShowFindAsync, 0)
  else if Command = 'replace' then
    Application.QueueAsyncCall(ShowFindAsync, 1)
  else
    Result := False;
end;

{ The settings the editor is created with }

function TCustomWordEdit.Config: string;
const
  Themes: array[TWordEditTheme] of string = ('system', 'light', 'dark');
begin
  Result := '{' +
    '"menuBar":' + JsonBool(FMenuBar) + ',' +
    '"toolBar":' + JsonBool(FToolBar) + ',' +
    '"statusBar":' + JsonBool(FStatusBar) + ',' +
    '"pageView":' + JsonBool(FPageView) + ',' +
    '"readOnly":' + JsonBool(FReadOnly) + ',' +
    '"spellCheck":' + JsonBool(FSpellCheck) + ',' +
    '"theme":' + JsonStringEncode(Themes[FTheme]) + ',' +
    '"placeholder":' + JsonStringEncode(FPlaceholder) + ',' +
    '"contentStyle":' + JsonStringEncode(FContentStyle) +
    '}';
end;

{ Request asks the page for a value and processes messages until the page
  replies or the request times out }

function TCustomWordEdit.Request(const What: string; out Value: string): Boolean;
var
  Start: QWord;
begin
  Value := '';
  Result := False;
  if (not FReady) or FRequesting or (csDestroying in ComponentState) then
    Exit;
  FRequesting := True;
  try
    Inc(FRequestId);
    FReplied := False;
    FReply := '';
    Script(Format('wordedit.request(%d, %s);', [FRequestId, JsonStringEncode(What)]));
    Start := GetTickCount64;
    while (not FReplied) and FReady and (GetTickCount64 - Start < RequestTimeout) do
    begin
      Application.ProcessMessages;
      if not FReplied then
        Sleep(1);
    end;
    Result := FReplied;
    if Result then
      Value := FReply;
    FReply := '';
  finally
    FRequesting := False;
  end;
end;

{ Settings which the editor is created with are applied by loading the page
  again. The content is fetched first so it is kept. }

procedure TCustomWordEdit.Reinitialize;
begin
  if not FReady then
    Exit;
  GetHtml;
  FReady := False;
  FBrowser.Reload;
end;

function TCustomWordEdit.BrowseImage(out FileName: string): Boolean;
begin
  FileName := '';
  Result := True;
  DoPickImage(FileName, Result);
  Result := Result and (FileName <> '') and FileExists(FileName);
end;

procedure TCustomWordEdit.DoReady;
begin
  if Assigned(FOnReady) then
    FOnReady(Self);
end;

procedure TCustomWordEdit.DoChange;
begin
  if Assigned(FOnChange) then
    FOnChange(Self);
end;

procedure TCustomWordEdit.DoModifiedChange;
begin
  if Assigned(FOnModifiedChange) then
    FOnModifiedChange(Self);
end;

procedure TCustomWordEdit.DoSelectionChange;
begin
  if Assigned(FOnSelectionChange) then
    FOnSelectionChange(Self);
end;

procedure TCustomWordEdit.DoPickImage(var FileName: string; var Accept: Boolean);
var
  Dialog: TOpenDialog;
begin
  if Assigned(FOnPickImage) then
  begin
    FOnPickImage(Self, FileName, Accept);
    Exit;
  end;
  Dialog := TOpenDialog.Create(nil);
  try
    Dialog.Title := 'Insert Image';
    Dialog.Filter := 'Images (*.png;*.jpg;*.jpeg;*.gif;*.webp;*.bmp;*.svg)|' +
      '*.png;*.jpg;*.jpeg;*.gif;*.webp;*.bmp;*.svg|All files (*)|*';
    Dialog.Options := [ofFileMustExist, ofEnableSizing, ofViewDetail];
    Accept := Dialog.Execute;
    if Accept then
      FileName := Dialog.FileName;
  finally
    Dialog.Free;
  end;
end;

procedure TCustomWordEdit.SetModifiedState(Value: Boolean);
begin
  if Value = FModified then
    Exit;
  FModified := Value;
  DoModifiedChange;
end;

{ TCustomWordEdit methods }

procedure TCustomWordEdit.Clear;
begin
  Html := '';
end;

function IsOdtFile(const FileName: string): Boolean;
begin
  Result := StrLower(FileExtractExt(FileName)) = '.odt';
end;

procedure TCustomWordEdit.LoadFromFile(const FileName: string);
begin
  if IsOdtFile(FileName) then
    Html := OdtToHtml(FileName)
  else
    Html := FileReadStr(FileName);
end;

{ OpenDocument files are written from the body as well formed xml, which
  only the page can provide }

procedure TCustomWordEdit.SaveToFile(const FileName: string);
var
  Xhtml: string;
begin
  if IsOdtFile(FileName) then
  begin
    if not Request('xhtml', Xhtml) then
      raise Exception.Create('The document can only be saved as OpenDocument text once the editor is ready');
    HtmlToOdt(Xhtml, FileName);
  end
  else
    FileWriteStr(FileName, Format(DocumentTemplate,
      [HtmlEscape(ChangeFileExt(ExtractFileName(FileName), '')), Html]));
end;

procedure TCustomWordEdit.ExecCommand(const Command: string; const Value: string = '');
begin
  if FReady then
    Script(Format('wordedit.exec(%s, %s);', [JsonStringEncode(Command), JsonStringEncode(Value)]));
end;

procedure TCustomWordEdit.InsertHtml(const Html: string);
begin
  if FReady then
    Script(Format('wordedit.insertHtml(%s);', [JsonStringEncode(Html)]));
end;

procedure TCustomWordEdit.Undo;
begin
  ExecCommand('Undo');
end;

procedure TCustomWordEdit.Redo;
begin
  ExecCommand('Redo');
end;

procedure TCustomWordEdit.SelectAll;
begin
  ExecCommand('SelectAll');
end;

procedure TCustomWordEdit.Print;
begin
  if FReady then
    Script('wordedit.print();');
end;

{ The html is kept by the control and fetched from the page only when the
  document has changed since it was last fetched }

function TCustomWordEdit.GetHtml: string;
var
  S: string;
begin
  if FReady and FStale and Request('html', S) then
  begin
    FHtml := S;
    FStale := False;
  end;
  Result := FHtml;
end;

{ Html may be a complete document or only the body of one. The page keeps
  only the body, so it is fetched again the next time it is read. }

procedure TCustomWordEdit.SetHtml(const Value: string);
begin
  FHtml := Value;
  FStale := FReady;
  SetModifiedState(False);
  if FReady then
    Script(Format('wordedit.load(%s);', [JsonStringEncode(Value)]));
end;

function TCustomWordEdit.GetText: string;
begin
  if not Request('text', Result) then
    Result := '';
end;

procedure TCustomWordEdit.SetModified(Value: Boolean);
begin
  if FReady then
    Script('wordedit.setModified(' + JsonBool(Value) + ');');
  SetModifiedState(Value);
end;

procedure TCustomWordEdit.SetReadOnly(Value: Boolean);
begin
  if Value = FReadOnly then
    Exit;
  FReadOnly := Value;
  if FReady then
    Script('wordedit.setReadOnly(' + JsonBool(FReadOnly) + ');');
end;

procedure TCustomWordEdit.SetDeveloperTools(Value: Boolean);
begin
  if Value = FDeveloperTools then
    Exit;
  FDeveloperTools := Value;
  if FBrowser <> nil then
    FBrowser.DeveloperTools := FDeveloperTools;
end;

procedure TCustomWordEdit.SetContentStyle(const Value: string);
begin
  if Value = FContentStyle then
    Exit;
  FContentStyle := Value;
  Reinitialize;
end;

procedure TCustomWordEdit.SetMenuBar(Value: Boolean);
begin
  if Value = FMenuBar then
    Exit;
  FMenuBar := Value;
  Reinitialize;
  Invalidate;
end;

procedure TCustomWordEdit.SetPageView(Value: Boolean);
begin
  if Value = FPageView then
    Exit;
  FPageView := Value;
  Reinitialize;
end;

procedure TCustomWordEdit.SetPlaceholder(const Value: string);
begin
  if Value = FPlaceholder then
    Exit;
  FPlaceholder := Value;
  Reinitialize;
end;

procedure TCustomWordEdit.SetSpellCheck(Value: Boolean);
begin
  if Value = FSpellCheck then
    Exit;
  FSpellCheck := Value;
  Reinitialize;
end;

procedure TCustomWordEdit.SetStatusBar(Value: Boolean);
begin
  if Value = FStatusBar then
    Exit;
  FStatusBar := Value;
  Reinitialize;
  Invalidate;
end;

procedure TCustomWordEdit.SetTheme(Value: TWordEditTheme);
begin
  if Value = FTheme then
    Exit;
  FTheme := Value;
  Reinitialize;
end;

procedure TCustomWordEdit.SetToolBar(Value: Boolean);
begin
  if Value = FToolBar then
    Exit;
  FToolBar := Value;
  Reinitialize;
  Invalidate;
end;

{ Browsers do not let scripts use the clipboard, so the clipboard commands
  are carried out by the control }

procedure TCustomWordEdit.CopyToClipboard;
var
  S, T: string;
begin
  if Request('selectionhtml', S) and (S <> '') and Request('selectiontext', T) then
    Clipboard.SetAsHtml(S, T);
end;

procedure TCustomWordEdit.PasteFromClipboard;
var
  Picture: TPicture;
  Png: TPortableNetworkGraphic;
  Stream: TStringStream;
  S: string;
begin
  if (not FReady) or FReadOnly then
    Exit;
  S := Clipboard.GetAsHtml(True);
  if S <> '' then
  begin
    InsertHtml(S);
    Exit;
  end;
  if Clipboard.HasPictureFormat then
  begin
    Picture := TPicture.Create;
    Png := TPortableNetworkGraphic.Create;
    Stream := TStringStream.Create('');
    try
      Picture.Assign(Clipboard);
      Png.Assign(Picture.Graphic);
      Png.SaveToStream(Stream);
      InsertHtml('<img src="data:image/png;base64,' + Base64Encode(Stream.DataString) + '">');
    finally
      Stream.Free;
      Png.Free;
      Picture.Free;
    end;
    Exit;
  end;
  S := Clipboard.AsText;
  if S <> '' then
  begin
    S := HtmlEscape(S);
    S := StringReplace(S, #13#10, '<br>', [rfReplaceAll]);
    S := StringReplace(S, #10, '<br>', [rfReplaceAll]);
    InsertHtml(S);
  end;
end;

procedure TCustomWordEdit.CutToClipboard;
begin
  if FReadOnly then
    Exit;
  CopyToClipboard;
  ExecCommand('Delete');
end;

procedure TCustomWordEdit.ClipboardAsync(Data: PtrInt);
begin
  if not FReady then
    Exit;
  case Data of
    0: CutToClipboard;
    1: CopyToClipboard;
    2: PasteFromClipboard;
  end;
end;

{ The page asks for the color through the colordialog command, the same way
  as the custom color item of the color buttons }

procedure TCustomWordEdit.ChooseColor(Background: Boolean);
const
  Formats: array[Boolean] of string = ('forecolor', 'hilitecolor');
begin
  if (not FReady) or FReadOnly then
    Exit;
  Script('wordedit.chooseColor(' + JsonStringEncode(Formats[Background]) + ');');
end;

{ Fonts }

const
  FontPositions: array[TWordEditFontPosition] of string = ('', 'superscript', 'subscript');

function JsonFloat(Value: Double): string;
var
  F: TFormatSettings;
begin
  F := DefaultFormatSettings;
  F.DecimalSeparator := '.';
  Result := FloatToStrF(Value, ffGeneral, 6, 0, F);
end;

procedure TCustomWordEdit.ChooseFont;
begin
  if (not FReady) or FReadOnly then
    Exit;
  Script('wordedit.openFont();');
end;

function TCustomWordEdit.ShowFontDialog(var Font: TWordEditFont; const Sample: string = ''): Boolean;
begin
  Result := False;
  if csDesigning in ComponentState then
    Exit;
  if FFontDialog = nil then
    FFontDialog := TWordEditFontDialog.Create(Self);
  Result := TWordEditFontDialog(FFontDialog).Execute(Font, Sample);
end;

{ The page sends the font of the selection as json, with the colors as css
  text, and receives the font chosen the same way, or null when the dialog
  was cancelled. The page applies only the properties which changed, so a
  color the user did not change is sent back as the text it came as. }

procedure TCustomWordEdit.ShowFontAsync(Data: PtrInt);
var
  Json, Node: TJsonNode;
  Font: TWordEditFont;
  P: TWordEditFontPosition;
  Sample, ColorText, BackgroundText, S: string;
  Color, Background: TColorB;

  function ReadText(const Name: string): string;
  begin
    if Json.Find(Name, Node) then
      Result := Node.AsString
    else
      Result := '';
  end;

  function ReadNumber(const Name: string): Double;
  begin
    if Json.Find(Name, Node) then
      Result := Node.AsNumber
    else
      Result := 0;
  end;

  function ReadBool(const Name: string): Boolean;
  begin
    Result := Json.Find(Name, Node) and Node.AsBoolean;
  end;

  function ReadColor(const Text: string): TColorB;
  begin
    Result := colorBlack;
    if (Text = '') or not TextToColor(Text, Result) then
      Result := clTransparent;
  end;

  function SameColor(const A, B: TColorB): Boolean;
  begin
    Result := ((A.Alpha = 0) and (B.Alpha = 0)) or ((A.Red = B.Red) and
      (A.Green = B.Green) and (A.Blue = B.Blue) and (A.Alpha = B.Alpha));
  end;

  function WriteColor(const Value, Original: TColorB; const Text: string): string;
  begin
    if SameColor(Value, Original) then
      Result := Text
    else if Value.Alpha = 0 then
      Result := ''
    else
      Result := ColorToHtmlText(Value);
  end;

begin
  if not FReady then
    Exit;
  Json := TJsonNode.Create;
  try
    if not Json.TryParse(FFontRequest) then
      Exit;
    FFontRequest := '';
    Sample := ReadText('sample');
    Font.Family := ReadText('family');
    Font.Size := ReadNumber('size');
    Font.Bold := ReadBool('bold');
    Font.Italic := ReadBool('italic');
    Font.Underline := ReadBool('underline');
    Font.Strikethrough := ReadBool('strikethrough');
    Font.SmallCaps := ReadBool('smallCaps');
    Font.AllCaps := ReadBool('allCaps');
    Font.Position := fpNormal;
    S := ReadText('position');
    for P := Low(FontPositions) to High(FontPositions) do
      if S = FontPositions[P] then
        Font.Position := P;
    Font.Spacing := ReadNumber('spacing');
    ColorText := ReadText('color');
    BackgroundText := ReadText('background');
  finally
    Json.Free;
  end;
  Color := ReadColor(ColorText);
  Background := ReadColor(BackgroundText);
  Font.Color := Color;
  Font.Background := Background;
  if ShowFontDialog(Font, Sample) then
    S := '{"family":' + JsonStringEncode(Font.Family) +
      ',"size":' + JsonFloat(Font.Size) +
      ',"bold":' + JsonBool(Font.Bold) +
      ',"italic":' + JsonBool(Font.Italic) +
      ',"underline":' + JsonBool(Font.Underline) +
      ',"strikethrough":' + JsonBool(Font.Strikethrough) +
      ',"smallCaps":' + JsonBool(Font.SmallCaps) +
      ',"allCaps":' + JsonBool(Font.AllCaps) +
      ',"position":' + JsonStringEncode(FontPositions[Font.Position]) +
      ',"spacing":' + JsonFloat(Font.Spacing) +
      ',"color":' + JsonStringEncode(WriteColor(Font.Color, Color, ColorText)) +
      ',"background":' + JsonStringEncode(WriteColor(Font.Background, Background, BackgroundText)) + '}'
  else
    S := 'null';
  Script('wordedit.applyFont(' + S + ');');
end;

{ Search }

function TCustomWordEdit.Search(const Op, Text: string;
  Options: TWordEditSearchOptions): Boolean;
var
  S: string;
  I: Integer;
begin
  Result := Request(Format('{"op":%s,"text":%s,"matchCase":%s,"wholeWord":%s}',
    [JsonStringEncode(Op), JsonStringEncode(Text), JsonBool(soMatchCase in Options),
    JsonBool(soWholeWord in Options)]), S);
  if not Result then
  begin
    FSearchIndex := 0;
    FSearchCount := 0;
    Exit;
  end;
  I := Pos(' ', S);
  FSearchIndex := StrToIntDef(Copy(S, 1, I - 1), 0);
  FSearchCount := StrToIntDef(Copy(S, I + 1, Length(S)), 0);
end;

function TCustomWordEdit.Find(const Text: string; Options: TWordEditSearchOptions = []): Integer;
begin
  Search('find', Text, Options);
  Result := FSearchCount;
end;

function TCustomWordEdit.FindNext: Boolean;
begin
  Result := (FSearchCount > 0) and Search('next', '', []);
end;

function TCustomWordEdit.FindPrevious: Boolean;
begin
  Result := (FSearchCount > 0) and Search('prev', '', []);
end;

function TCustomWordEdit.Replace(const Text: string): Boolean;
var
  Count: Integer;
begin
  Count := FSearchCount;
  Result := (Count > 0) and (not FReadOnly) and Search('replace', Text, []) and
    (FSearchCount < Count);
end;

function TCustomWordEdit.ReplaceAll(const Text, ReplaceWith: string;
  Options: TWordEditSearchOptions = []): Integer;
begin
  Result := 0;
  if FReadOnly or (Find(Text, Options) = 0) then
    Exit;
  { The page replies with the number replaced as the count }
  if Search('replaceall', ReplaceWith, []) then
    Result := FSearchCount;
  FSearchIndex := 0;
  FSearchCount := 0;
end;

procedure TCustomWordEdit.EndSearch;
begin
  if FReady then
    Search('done', '', []);
  FSearchIndex := 0;
  FSearchCount := 0;
end;

procedure TCustomWordEdit.ShowFindDialog(Replace: Boolean = False);
var
  S: string;
begin
  if csDesigning in ComponentState then
    Exit;
  if FFindDialog = nil then
    FFindDialog := TWordEditFindDialog.Create(Self);
  { A short selection on one line becomes the text to find }
  if (not Request('selectiontext', S)) or (Length(S) > 100) or
    (Pos(#10, S) > 0) then
    S := '';
  TWordEditFindDialog(FFindDialog).Execute(Replace, S);
end;

{ Images }

const
  ImageAligns: array[TWordEditImageAlign] of string = ('', 'left', 'center', 'right');

function TCustomWordEdit.ShowImageDialog(var Image: TWordEditImage): Boolean;
begin
  Result := False;
  if csDesigning in ComponentState then
    Exit;
  if FImageDialog = nil then
    FImageDialog := TWordEditImageDialog.Create(Self);
  Result := TWordEditImageDialog(FImageDialog).Execute(Image);
end;

{ The page sends the selected image as json and receives the result of the
  dialog the same way, or null when it was cancelled }

procedure TCustomWordEdit.ShowImageAsync(Data: PtrInt);
var
  Json, Node: TJsonNode;
  Image: TWordEditImage;
  A: TWordEditImageAlign;
  S: string;
begin
  if not FReady then
    Exit;
  Image.Source := '';
  Image.Description := '';
  Image.Width := 0;
  Image.Height := 0;
  Image.Align := iaInline;
  Image.MarginTop := 0;
  Image.MarginRight := 0;
  Image.MarginBottom := 0;
  Image.MarginLeft := 0;
  Json := TJsonNode.Create;
  try
    if Json.TryParse(FImageRequest) then
    begin
      if Json.Find('src', Node) then
        Image.Source := Node.AsString;
      if Json.Find('alt', Node) then
        Image.Description := Node.AsString;
      if Json.Find('width', Node) then
        Image.Width := Round(Node.AsNumber);
      if Json.Find('height', Node) then
        Image.Height := Round(Node.AsNumber);
      if Json.Find('marginTop', Node) then
        Image.MarginTop := Round(Node.AsNumber);
      if Json.Find('marginRight', Node) then
        Image.MarginRight := Round(Node.AsNumber);
      if Json.Find('marginBottom', Node) then
        Image.MarginBottom := Round(Node.AsNumber);
      if Json.Find('marginLeft', Node) then
        Image.MarginLeft := Round(Node.AsNumber);
      if Json.Find('align', Node) then
        for A := Low(ImageAligns) to High(ImageAligns) do
          if Node.AsString = ImageAligns[A] then
            Image.Align := A;
    end;
  finally
    Json.Free;
  end;
  FImageRequest := '';
  if ShowImageDialog(Image) then
    S := Format('{"src":%s,"alt":%s,"width":%d,"height":%d,"align":%s,' +
      '"marginTop":%d,"marginRight":%d,"marginBottom":%d,"marginLeft":%d}',
      [JsonStringEncode(Image.Source), JsonStringEncode(Image.Description),
      Image.Width, Image.Height, JsonStringEncode(ImageAligns[Image.Align]),
      Image.MarginTop, Image.MarginRight, Image.MarginBottom, Image.MarginLeft])
  else
    S := 'null';
  Script('wordedit.applyImage(' + S + ');');
end;

{ The page sends a title and the current color as text separated by a line
  feed, and receives the chosen color as html text, or null when the dialog
  was cancelled }

procedure TCustomWordEdit.ShowColorAsync(Data: PtrInt);
var
  Dialog: TAdvancedColorDialog;
  C: TColorB;
  S: string;
  I: Integer;
begin
  if not FReady then
    Exit;
  I := Pos(#10, FColorRequest);
  Dialog := TAdvancedColorDialog.Create(nil);
  try
    Dialog.Title := Copy(FColorRequest, 1, I - 1);
    C := colorBlack;
    if TextToColor(Trim(Copy(FColorRequest, I + 1, Length(FColorRequest))), C) then
      Dialog.ColorValue := C;
    FColorRequest := '';
    if Dialog.Execute then
      S := JsonStringEncode(ColorToHtmlText(Dialog.ColorValue))
    else
      S := 'null';
  finally
    Dialog.Free;
  end;
  Script('wordedit.applyColor(' + S + ');');
end;

procedure TCustomWordEdit.ShowFindAsync(Data: PtrInt);
begin
  ShowFindDialog(Data <> 0);
end;

end.
