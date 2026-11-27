(********************************************************)
(*                                                      *)
(*  Codebot Pascal Library                              *)
(*  http://cross.codebot.org                            *)
(*  Modified October 2026                               *)
(*                                                      *)
(********************************************************)

{ <include docs/codebot.controls.inspector.editors.txt> }
unit Codebot.Controls.Inspector.Editors;

{$i ../codebot/codebot.inc}

interface

uses
  Classes, SysUtils, Graphics, Controls, StdCtrls, ExtCtrls, Forms, Dialogs,
  ExtDlgs,
  Codebot.System,
  Codebot.Graphics,
  Codebot.Graphics.Types,
  Codebot.Controls.Scrolling,
  Codebot.Controls.Edits,
  Codebot.Controls.Colors,
  Codebot.Controls.ColorEdit,
  Codebot.Controls.Calendar,
  Codebot.Controls.Inspector,
  Codebot.Forms.Popup;

{ The kinds of the standard editors. Kind 8 was the fill pattern editor of the
  old library, which was not carried over. }

const
  ekString = 0;
  ekInteger = 1;
  ekFloat = 2;
  ekDate = 3;
  ekMoney = 4;
  ekPicklist = 5;
  ekBoolean = 6;
  ekColorGrid = 7;
  ekLineType = 9;
  ekFont = 10;
  ekStrings = 11;
  ekFolder = 12;
  ekImage = 13;

{ TStringInspectorEditor edits text, and any text is a value }

type
  TStringInspectorEditor = class(TInspectorEditor)
  private
    FEditorValue: string;
    procedure SetEditorValue(const Value: string);
  protected
    function GetText: string; override;
    function TrySetText(const Value: string): Boolean; override;
  public
    { The value }
    property EditorValue: string read FEditorValue write SetEditorValue;
  end;

{ TIntegerInspectorEditor edits a whole number }

  TIntegerInspectorEditor = class(TInspectorEditor)
  private
    FEditorValue: Integer;
    procedure SetEditorValue(Value: Integer);
  protected
    function GetText: string; override;
    function TrySetText(const Value: string): Boolean; override;
  public
    { The value }
    property EditorValue: Integer read FEditorValue write SetEditorValue;
  end;

{ TFloatInspectorEditor edits a number }

  TFloatInspectorEditor = class(TInspectorEditor)
  private
    FEditorValue: Double;
    procedure SetEditorValue(const Value: Double);
  protected
    function GetText: string; override;
    function TrySetText(const Value: string): Boolean; override;
  public
    { The value }
    property EditorValue: Double read FEditorValue write SetEditorValue;
  end;

{ TMoneyInspectorEditor edits an amount of money shown in the currency format
  of the system. Text typed with or without the currency symbol and thousand
  separators is accepted. }

  TMoneyInspectorEditor = class(TFloatInspectorEditor)
  protected
    function GetText: string; override;
    function TrySetText(const Value: string): Boolean; override;
  end;

{ TPopupInspectorEditor is the base class for editors whose button drops down
  a popup. Descendants create the popup, show the value in it in DropDown,
  and call Select when the user picks a value in it. }

  TPopupInspectorEditor = class(TInspectorEditor)
  private
    FPopup: TPopupForm;
  protected
    { Create the popup, which belongs to the editor }
    function CreatePopup: TPopupForm; virtual; abstract;
    { The popup created by CreatePopup }
    function GetPopup: TPopupForm; override;
    { Adds a button to the attributes }
    function GetAttributes: TEditorAttributes; override;
    { Accept the value picked in the popup, then hide the popup and give the
      focus back to the value }
    procedure Select; virtual;
  public
    { Create the popup and the editor }
    constructor Create(AOwner: TInspectorEditors); override;
    { Destroy the editor and its popup }
    destructor Destroy; override;
  end;

{ TDateInspectorEditor edits a date with a date picker in its popup. The date
  is shown in the form 2026-10-24 so it reads the same on every system, and
  text in that form or in the short date format of the system is accepted. A
  new editor holds today. }

  TDateInspectorEditor = class(TPopupInspectorEditor)
  private
    FEditorValue: TDateTime;
    function GetDatePopup: TPopupDateForm;
    procedure SetEditorValue(const Value: TDateTime);
    procedure PickerSelect(Sender: TObject);
  protected
    function CreatePopup: TPopupForm; override;
    procedure DropDown; override;
    function PopupSize(Width: Integer): TPointI; override;
    procedure Initialize; override;
    function GetText: string; override;
    function TrySetText(const Value: string): Boolean; override;
    { The popup holding the date picker }
    property Popup: TPopupDateForm read GetDatePopup;
  public
    { The value }
    property EditorValue: TDateTime read FEditorValue write SetEditorValue;
  end;

{ TCustomPickInspectorEditor edits a value picked from a list of strings in
  its popup. Only the strings in the list are values, and when Nullable is
  true an empty string is also a value. }

  TCustomPickInspectorEditor = class(TPopupInspectorEditor)
  private
    FItems: TStringList;
    FItemIndex: Integer;
    FNullable: Boolean;
    function GetListPopup: TPopupListForm;
    function GetItems: TStrings;
    procedure SetItems(Value: TStrings);
    procedure SetItemIndex(Value: Integer);
    function GetEditorValue: string;
    procedure SetEditorValue(const Value: string);
    procedure ListAccept(Sender: TObject);
  protected
    function CreatePopup: TPopupForm; override;
    procedure DropDown; override;
    function PopupSize(Width: Integer): TPointI; override;
    procedure Initialize; override;
    function GetText: string; override;
    function TrySetText(const Value: string): Boolean; override;
    { The popup holding the list }
    property Popup: TPopupListForm read GetListPopup;
    { The strings to pick from }
    property Items: TStrings read GetItems write SetItems;
    { The picked string or -1 }
    property ItemIndex: Integer read FItemIndex write SetItemIndex;
    { When true an empty string is a value }
    property Nullable: Boolean read FNullable write FNullable;
    { The picked string }
    property EditorValue: string read GetEditorValue write SetEditorValue;
  public
    { Destroy the editor and its strings }
    destructor Destroy; override;
  end;

{ TPickInspectorEditor publishes the properties of TCustomPickInspectorEditor }

  TPickInspectorEditor = class(TCustomPickInspectorEditor)
  public
    property Items;
    property ItemIndex;
    property Nullable;
    property EditorValue;
  end;

{ TBooleanInspectorEditor edits a value of True or False picked from its
  popup. Text such as 1, 0, yes, and no is also accepted. A check box to the
  left of the text changes the value when it is clicked, and space changes it
  while the value has the focus. }

  TBooleanInspectorEditor = class(TCustomPickInspectorEditor)
  private
    function GetEditorValue: Boolean;
    procedure SetEditorValue(Value: Boolean);
  protected
    procedure Initialize; override;
    function GetAttributes: TEditorAttributes; override;
    function GetChecked: Boolean; override;
    procedure Toggle; override;
    procedure KeyPress(var Key: Char); override;
    function TrySetText(const Value: string): Boolean; override;
  public
    { The value }
    property EditorValue: Boolean read GetEditorValue write SetEditorValue;
  end;

{ TColorGridInspectorEditor edits a color picked from a grid of twenty colors
  in its popup, with an Other button which opens a TAdvancedColorDialog. A
  swatch of the color is drawn beside its text. Named and system colors are
  shown by name, such as Red or BtnFace, and other colors as html text, such
  as #3B2B33. }

  TColorGridInspectorEditor = class(TPopupInspectorEditor)
  private
    FEditorValue: TColor;
    function GetColorPopup: TPopupColorForm;
    procedure SetEditorValue(Value: TColor);
    procedure GridSelect(Sender: TObject; Index: Integer);
    procedure CurrentSelect(Sender: TObject; Index: Integer);
    procedure OtherClick(Sender: TObject);
  protected
    function CreatePopup: TPopupForm; override;
    procedure DropDown; override;
    function PopupSize(Width: Integer): TPointI; override;
    procedure DrawInline(Surface: ISurface; const Rect: TRectI; Color: TColorB); override;
    function GetAttributes: TEditorAttributes; override;
    function GetText: string; override;
    function TrySetText(const Value: string): Boolean; override;
    { The popup holding the colors }
    property Popup: TPopupColorForm read GetColorPopup;
  public
    { The value }
    property EditorValue: TColor read FEditorValue write SetEditorValue;
  end;

{ TListMode chooses what a line type editor shows in its popup. A brief list
  shows a sample of each line, and a verbose list shows the name of each line
  beside its sample. }

  TListMode = (lmBrief, lmVerbose);

{ TLineTypeInspectorEditor edits the pattern of a Codebot pen, picked from a
  list in its popup. A sample of the line is drawn beside its name. }

  TLineTypeInspectorEditor = class(TPopupInspectorEditor)
  private
    FEditorValue: TLinePattern;
    FMode: TListMode;
    function GetListPopup: TPopupListForm;
    procedure SetEditorValue(Value: TLinePattern);
    procedure ListAccept(Sender: TObject);
    procedure ListDrawItem(Sender: TObject; Surface: ISurface; Index: Integer;
      Rect: TRectI; State: TDrawState);
  protected
    function CreatePopup: TPopupForm; override;
    procedure DropDown; override;
    function PopupSize(Width: Integer): TPointI; override;
    procedure DrawInline(Surface: ISurface; const Rect: TRectI; Color: TColorB); override;
    function GetAttributes: TEditorAttributes; override;
    function GetText: string; override;
    function TrySetText(const Value: string): Boolean; override;
    { The popup holding the list of lines }
    property Popup: TPopupListForm read GetListPopup;
  public
    { The value }
    property EditorValue: TLinePattern read FEditorValue write SetEditorValue;
    { What the popup shows }
    property Mode: TListMode read FMode write FMode;
  end;

{ TFontInspectorEditor edits a font with a font dialog opened by its button.
  The font is shown as its name, size, and styles, such as Sans, 10, Bold, and
  text in that form is accepted, but text cannot be typed. }

  TFontInspectorEditor = class(TInspectorEditor)
  private
    FFont: TFont;
    procedure SetFont(Value: TFont);
  protected
    procedure Click; override;
    procedure Initialize; override;
    function GetAttributes: TEditorAttributes; override;
    function GetText: string; override;
    function TrySetText(const Value: string): Boolean; override;
  public
    { Destroy the editor and its font }
    destructor Destroy; override;
    { The value }
    property Font: TFont read FFont write SetFont;
  end;

{ TStringsInspectorEditor edits lines of text in a dialog opened by its button.
  The lines are shown as comma text, and text in that form is accepted, but
  text cannot be typed. }

  TStringsInspectorEditor = class(TInspectorEditor)
  private
    FStrings: TStringList;
    function GetStrings: TStrings;
    procedure SetStrings(Value: TStrings);
  protected
    procedure Click; override;
    procedure Initialize; override;
    function GetAttributes: TEditorAttributes; override;
    function GetText: string; override;
    function TrySetText(const Value: string): Boolean; override;
  public
    { Destroy the editor and its lines }
    destructor Destroy; override;
    { The value }
    property Strings: TStrings read GetStrings write SetStrings;
  end;

{ TFolderInspectorEditor edits the path of a folder, which can be typed or
  picked with a folder dialog opened by its button }

  TFolderInspectorEditor = class(TInspectorEditor)
  private
    FPath: string;
    procedure SetPath(const Value: string);
  protected
    procedure Click; override;
    function GetAttributes: TEditorAttributes; override;
    function GetText: string; override;
    function TrySetText(const Value: string): Boolean; override;
  public
    { The value }
    property Path: string read FPath write SetPath;
  end;

{ TImageInspectorEditor edits an image, loaded from a file picked with a
  picture dialog opened by its button, or typed as a path. A small preview is
  drawn beside the name of the file. An image assigned in code is shown by
  its size, such as 64 x 64. }

  TImageInspectorEditor = class(TInspectorEditor)
  private
    FImage: TSurfaceBitmap;
    FFileName: string;
    function Load(const FileName: string): Boolean;
    procedure SetImage(Value: TSurfaceBitmap);
  protected
    procedure Click; override;
    procedure DrawInline(Surface: ISurface; const Rect: TRectI; Color: TColorB); override;
    procedure Initialize; override;
    function GetAttributes: TEditorAttributes; override;
    function GetText: string; override;
    function TrySetText(const Value: string): Boolean; override;
  public
    { Destroy the editor and its image }
    destructor Destroy; override;
    { The value. Assigning an image copies it. }
    property Image: TSurfaceBitmap read FImage write SetImage;
    { The file the image was loaded from, or an empty string }
    property FileName: string read FFileName;
  end;

{ Show a dialog to edit lines of text returning true if they were changed }
function EditStrings(Strings: TStrings; const Title: string): Boolean;

implementation

uses
  Codebot.Forms.ColorDialog;

{ TStringInspectorEditor }

procedure TStringInspectorEditor.SetEditorValue(const Value: string);
begin
  if Value <> FEditorValue then
  begin
    FEditorValue := Value;
    Change;
  end;
end;

function TStringInspectorEditor.GetText: string;
begin
  Result := FEditorValue;
end;

function TStringInspectorEditor.TrySetText(const Value: string): Boolean;
begin
  EditorValue := Value;
  Result := True;
end;

{ TIntegerInspectorEditor }

procedure TIntegerInspectorEditor.SetEditorValue(Value: Integer);
begin
  if Value <> FEditorValue then
  begin
    FEditorValue := Value;
    Change;
  end;
end;

function TIntegerInspectorEditor.GetText: string;
begin
  Result := IntToStr(FEditorValue);
end;

function TIntegerInspectorEditor.TrySetText(const Value: string): Boolean;
var
  I: Integer;
begin
  Result := TryStrToInt(Trim(Value), I);
  if Result then
    EditorValue := I;
end;

{ TFloatInspectorEditor }

procedure TFloatInspectorEditor.SetEditorValue(const Value: Double);
begin
  if Value <> FEditorValue then
  begin
    FEditorValue := Value;
    Change;
  end;
end;

function TFloatInspectorEditor.GetText: string;
begin
  Result := FloatToStr(FEditorValue);
end;

function TFloatInspectorEditor.TrySetText(const Value: string): Boolean;
var
  D: Double;
begin
  Result := TryStrToFloat(Trim(Value), D);
  if Result then
    EditorValue := D;
end;

{ TMoneyInspectorEditor }

function TMoneyInspectorEditor.GetText: string;
begin
  Result := Format('%.2m', [EditorValue]);
end;

function TMoneyInspectorEditor.TrySetText(const Value: string): Boolean;
var
  S: string;
begin
  { Remove the currency symbol and thousand separators the text may hold }
  S := Value;
  if DefaultFormatSettings.CurrencyString <> '' then
    S := StringReplace(S, DefaultFormatSettings.CurrencyString, '', [rfReplaceAll]);
  if DefaultFormatSettings.ThousandSeparator <> DefaultFormatSettings.DecimalSeparator then
    S := StringReplace(S, DefaultFormatSettings.ThousandSeparator, '', [rfReplaceAll]);
  Result := inherited TrySetText(Trim(S));
end;

{ TPopupInspectorEditor }

constructor TPopupInspectorEditor.Create(AOwner: TInspectorEditors);
begin
  FPopup := CreatePopup;
  inherited Create(AOwner);
end;

destructor TPopupInspectorEditor.Destroy;
begin
  { Stop the edit using the popup before destroying it }
  Active := False;
  FreeAndNil(FPopup);
  inherited Destroy;
end;

function TPopupInspectorEditor.GetPopup: TPopupForm;
begin
  Result := FPopup;
end;

function TPopupInspectorEditor.GetAttributes: TEditorAttributes;
begin
  Result := inherited GetAttributes + [eaButton];
end;

procedure TPopupInspectorEditor.Select;
begin
  Change;
  DoSubmit;
  if Inspector <> nil then
  begin
    Inspector.InplaceEdit.CloseUp;
    Inspector.InplaceEdit.FocusText;
  end;
end;

{ TDateInspectorEditor }

function TDateInspectorEditor.CreatePopup: TPopupForm;
var
  P: TPopupDateForm;
begin
  P := TPopupDateForm.Create(nil);
  P.Picker.OnSelect := PickerSelect;
  Result := P;
end;

function TDateInspectorEditor.GetDatePopup: TPopupDateForm;
begin
  Result := TPopupDateForm(GetPopup);
end;

procedure TDateInspectorEditor.Initialize;
begin
  inherited Initialize;
  FEditorValue := SysUtils.Date;
end;

procedure TDateInspectorEditor.DropDown;
begin
  if Inspector <> nil then
    Popup.Picker.Font := Inspector.Font;
  Popup.Picker.Date := FEditorValue;
  Popup.Picker.Month := FEditorValue;
end;

function TDateInspectorEditor.PopupSize(Width: Integer): TPointI;
begin
  Result := Popup.FitSize;
end;

procedure TDateInspectorEditor.PickerSelect(Sender: TObject);
begin
  EditorValue := Popup.Picker.Date;
  Select;
end;

procedure TDateInspectorEditor.SetEditorValue(const Value: TDateTime);
var
  D: TDateTime;
begin
  D := Trunc(Value);
  if D <> FEditorValue then
  begin
    FEditorValue := D;
    Change;
  end;
end;

function TDateInspectorEditor.GetText: string;
begin
  Result := DateToIsoText(FEditorValue);
end;

function TDateInspectorEditor.TrySetText(const Value: string): Boolean;
var
  D: TDateTime;
begin
  Result := TryTextToDate(Value, D);
  if Result then
    EditorValue := D;
end;

{ TCustomPickInspectorEditor }

const
  { The most strings a pick list shows before it scrolls }
  PickDropDownCount = 8;

procedure TCustomPickInspectorEditor.Initialize;
begin
  inherited Initialize;
  FItems := TStringList.Create;
  FItemIndex := -1;
end;

destructor TCustomPickInspectorEditor.Destroy;
begin
  inherited Destroy;
  FItems.Free;
end;

function TCustomPickInspectorEditor.CreatePopup: TPopupForm;
var
  P: TPopupListForm;
begin
  P := TPopupListForm.Create(nil);
  P.OnAccept := ListAccept;
  Result := P;
end;

function TCustomPickInspectorEditor.GetListPopup: TPopupListForm;
begin
  Result := TPopupListForm(GetPopup);
end;

{ Give a popup list the font and row height of an inspector }

procedure MatchInspector(List: TDrawTextList; Inspector: TCustomInspector);
begin
  if Inspector = nil then
    Exit;
  List.AutoHeight := False;
  List.Font := Inspector.Font;
  List.ItemHeight := Inspector.RowHeight;
end;

procedure TCustomPickInspectorEditor.DropDown;
begin
  MatchInspector(Popup.List, Inspector);
  Popup.List.Items := FItems;
  Popup.List.ItemIndex := FItemIndex;
end;

function TCustomPickInspectorEditor.PopupSize(Width: Integer): TPointI;
begin
  Result := ListPopupSize(Popup.List, Width, FItems.Count, PickDropDownCount);
end;

procedure TCustomPickInspectorEditor.ListAccept(Sender: TObject);
begin
  ItemIndex := Popup.List.ItemIndex;
  Select;
end;

function TCustomPickInspectorEditor.GetItems: TStrings;
begin
  Result := FItems;
end;

procedure TCustomPickInspectorEditor.SetItems(Value: TStrings);
begin
  FItems.Assign(Value);
  if FItemIndex >= FItems.Count then
    FItemIndex := -1;
  Change;
end;

procedure TCustomPickInspectorEditor.SetItemIndex(Value: Integer);
begin
  if (Value < -1) or (Value >= FItems.Count) then
    Value := -1;
  if Value <> FItemIndex then
  begin
    FItemIndex := Value;
    Change;
  end;
end;

function TCustomPickInspectorEditor.GetEditorValue: string;
begin
  if FItemIndex > -1 then
    Result := FItems[FItemIndex]
  else
    Result := '';
end;

procedure TCustomPickInspectorEditor.SetEditorValue(const Value: string);
begin
  TrySetText(Value);
end;

function TCustomPickInspectorEditor.GetText: string;
begin
  Result := EditorValue;
end;

function TCustomPickInspectorEditor.TrySetText(const Value: string): Boolean;
var
  I: Integer;
begin
  if (Value = '') and FNullable then
  begin
    ItemIndex := -1;
    Exit(True);
  end;
  I := FItems.IndexOf(Value);
  Result := I > -1;
  if Result then
    ItemIndex := I;
end;

{ TBooleanInspectorEditor }

procedure TBooleanInspectorEditor.Initialize;
begin
  inherited Initialize;
  Items.Add('False');
  Items.Add('True');
  ItemIndex := 0;
end;

function TBooleanInspectorEditor.GetEditorValue: Boolean;
begin
  Result := ItemIndex = 1;
end;

procedure TBooleanInspectorEditor.SetEditorValue(Value: Boolean);
begin
  ItemIndex := Ord(Value);
end;

function TBooleanInspectorEditor.GetAttributes: TEditorAttributes;
begin
  Result := inherited GetAttributes + [eaCheckBox];
end;

function TBooleanInspectorEditor.GetChecked: Boolean;
begin
  Result := EditorValue;
end;

procedure TBooleanInspectorEditor.Toggle;
begin
  if not Editable then
    Exit;
  EditorValue := not EditorValue;
  DoSubmit;
end;

procedure TBooleanInspectorEditor.KeyPress(var Key: Char);
begin
  if Key = ' ' then
  begin
    Key := #0;
    Toggle;
  end
  else
    inherited KeyPress(Key);
end;

function TBooleanInspectorEditor.TrySetText(const Value: string): Boolean;
var
  B: Boolean;
begin
  Result := TryStrToBool(Trim(Value), B);
  if Result then
    EditorValue := B;
end;

{ TColorGridInspectorEditor }

function TColorGridInspectorEditor.CreatePopup: TPopupForm;
var
  P: TPopupColorForm;
begin
  P := TPopupColorForm.Create(nil);
  P.Grid.OnSelect := GridSelect;
  P.Current.OnSelect := CurrentSelect;
  P.OtherButton.OnClick := OtherClick;
  Result := P;
end;

function TColorGridInspectorEditor.GetColorPopup: TPopupColorForm;
begin
  Result := TPopupColorForm(GetPopup);
end;

procedure TColorGridInspectorEditor.DropDown;
begin
  { Nothing in the grid is selected, and the swatch of the current color
    starts out highlighted }
  Popup.Grid.Selected := -1;
  Popup.Current[0] := FEditorValue;
  Popup.Current.Selected := 0;
end;

function TColorGridInspectorEditor.PopupSize(Width: Integer): TPointI;
begin
  Result := Popup.FitSize;
end;

procedure TColorGridInspectorEditor.GridSelect(Sender: TObject; Index: Integer);
begin
  EditorValue := Popup.ColorOf(Index);
  Select;
end;

procedure TColorGridInspectorEditor.CurrentSelect(Sender: TObject; Index: Integer);
begin
  { Choosing the current color leaves it unchanged }
  if Inspector <> nil then
  begin
    Inspector.InplaceEdit.CloseUp;
    Inspector.InplaceEdit.FocusText;
  end;
end;

procedure TColorGridInspectorEditor.OtherClick(Sender: TObject);
var
  Dialog: TAdvancedColorDialog;
  Picked: Boolean;
begin
  { The popup stays on top of other windows, so hide it before the dialog
    is shown }
  if Inspector <> nil then
    Inspector.InplaceEdit.CloseUp;
  Dialog := TAdvancedColorDialog.Create(nil);
  try
    Dialog.Color := FEditorValue;
    Picked := Dialog.Execute;
    if Picked then
      EditorValue := Dialog.Color;
  finally
    Dialog.Free;
  end;
  { The dialog activates the popup again when it closes, which shows it }
  Popup.HideWindow;
  if Picked then
    Select
  else if Inspector <> nil then
    Inspector.InplaceEdit.FocusText;
end;

procedure TColorGridInspectorEditor.SetEditorValue(Value: TColor);
begin
  if Value <> FEditorValue then
  begin
    FEditorValue := Value;
    Change;
  end;
end;

procedure TColorGridInspectorEditor.DrawInline(Surface: ISurface;
  const Rect: TRectI; Color: TColorB);
var
  B, R: TRectI;
  S: Integer;
  C: TColorB;
begin
  { A swatch of the color then its text }
  S := Rect.Height - 6;
  if S < 4 then
    S := 4;
  B := TRectI.Create(Rect.Left, Rect.Top + (Rect.Height - S) div 2, S, S);
  FillRectColor(Surface, B, FEditorValue);
  C := clBlack;
  StrokeRectColor(Surface, B, C);
  R := Rect;
  R.Left := B.Right + 4;
  DrawText(Surface, Text, R, Color);
end;

function TColorGridInspectorEditor.GetAttributes: TEditorAttributes;
begin
  Result := inherited GetAttributes + [eaDrawInline];
end;

function TColorGridInspectorEditor.GetText: string;
var
  S: string;
begin
  if ColorToIdent(FEditorValue, S) then
  begin
    if SameText(Copy(S, 1, 2), 'cl') then
      S := Copy(S, 3, Length(S));
    Result := S;
  end
  else
    Result := ColorToHtmlText(FEditorValue);
end;

function TColorGridInspectorEditor.TrySetText(const Value: string): Boolean;
var
  T: string;
  C: TColorB;
  L: LongInt;
begin
  T := Trim(Value);
  Result := False;
  if T = '' then
    Exit;
  { Html, Delphi, and css text }
  if (T[1] in ['#', '$']) or SameText(Copy(T, 1, 3), 'rgb') then
  begin
    C := FEditorValue;
    Result := TextToColor(T, C);
    if Result then
    begin
      C.Alpha := HiByte;
      EditorValue := C.Color;
    end;
    Exit;
  end;
  { Color names with or without the cl prefix }
  if IdentToColor('cl' + T, L) or IdentToColor(T, L) then
  begin
    EditorValue := L;
    Result := True;
  end;
end;

{ TLineTypeInspectorEditor }

const
  LineNames: array[TLinePattern] of string = ('Solid', 'Dash', 'Dot', 'Dash Dot');

{ Draw a line across the middle of a rect with a pattern }

procedure DrawLinePattern(Surface: ISurface; const Rect: TRectI;
  Pattern: TLinePattern; Color: TColorB);
var
  P: IPen;
  Y: Float;
begin
  P := NewPen(Color, 2);
  P.LinePattern := Pattern;
  Y := Rect.Top + Rect.Height / 2;
  Surface.MoveTo(Rect.Left, Y);
  Surface.LineTo(Rect.Right, Y);
  Surface.Stroke(P);
end;

function TLineTypeInspectorEditor.CreatePopup: TPopupForm;
var
  P: TPopupListForm;
  L: TLinePattern;
begin
  P := TPopupListForm.Create(nil);
  P.OnAccept := ListAccept;
  P.List.OnDrawItem := ListDrawItem;
  for L := Low(TLinePattern) to High(TLinePattern) do
    P.List.Items.Add(LineNames[L]);
  Result := P;
end;

function TLineTypeInspectorEditor.GetListPopup: TPopupListForm;
begin
  Result := TPopupListForm(GetPopup);
end;

procedure TLineTypeInspectorEditor.DropDown;
begin
  MatchInspector(Popup.List, Inspector);
  Popup.List.ItemIndex := Ord(FEditorValue);
end;

function TLineTypeInspectorEditor.PopupSize(Width: Integer): TPointI;
begin
  Result := ListPopupSize(Popup.List, Width, Ord(High(TLinePattern)) + 1,
    Ord(High(TLinePattern)) + 1);
end;

procedure TLineTypeInspectorEditor.ListAccept(Sender: TObject);
begin
  EditorValue := TLinePattern(Popup.List.ItemIndex);
  Select;
end;

procedure TLineTypeInspectorEditor.ListDrawItem(Sender: TObject;
  Surface: ISurface; Index: Integer; Rect: TRectI; State: TDrawState);
var
  List: TDrawTextList;
  R: TRectI;
begin
  List := Sender as TDrawTextList;
  List.DrawRectState(Surface, Rect, State);
  R := Rect;
  R.Inflate(-4, 0);
  if FMode = lmVerbose then
    R.Width := Rect.Height * 3;
  DrawLinePattern(Surface, R, TLinePattern(Index), clWindowText);
  if FMode = lmVerbose then
  begin
    R.Left := R.Right + 6;
    R.Right := Rect.Right - 4;
    List.DrawText(Surface, LineNames[TLinePattern(Index)], R, drLeft);
  end;
end;

procedure TLineTypeInspectorEditor.DrawInline(Surface: ISurface;
  const Rect: TRectI; Color: TColorB);
var
  R: TRectI;
begin
  { A sample of the line then its name }
  R := Rect;
  R.Width := Rect.Height * 3;
  DrawLinePattern(Surface, R, FEditorValue, Color);
  R.Left := R.Right + 6;
  R.Right := Rect.Right;
  DrawText(Surface, Text, R, Color);
end;

function TLineTypeInspectorEditor.GetAttributes: TEditorAttributes;
begin
  Result := inherited GetAttributes + [eaDrawInline];
end;

procedure TLineTypeInspectorEditor.SetEditorValue(Value: TLinePattern);
begin
  if Value <> FEditorValue then
  begin
    FEditorValue := Value;
    Change;
  end;
end;

function TLineTypeInspectorEditor.GetText: string;
begin
  Result := LineNames[FEditorValue];
end;

function TLineTypeInspectorEditor.TrySetText(const Value: string): Boolean;
var
  L: TLinePattern;
begin
  for L := Low(TLinePattern) to High(TLinePattern) do
    if SameText(Trim(Value), LineNames[L]) then
    begin
      EditorValue := L;
      Exit(True);
    end;
  Result := False;
end;

{ TFontInspectorEditor }

procedure TFontInspectorEditor.Initialize;
begin
  inherited Initialize;
  FFont := TFont.Create;
end;

destructor TFontInspectorEditor.Destroy;
begin
  inherited Destroy;
  FFont.Free;
end;

procedure TFontInspectorEditor.Click;
var
  Dialog: TFontDialog;
begin
  if not Editable then
    Exit;
  Dialog := TFontDialog.Create(nil);
  try
    Dialog.Font := FFont;
    if Dialog.Execute then
    begin
      FFont.Assign(Dialog.Font);
      Change;
      DoSubmit;
    end;
  finally
    Dialog.Free;
  end;
end;

function TFontInspectorEditor.GetAttributes: TEditorAttributes;
begin
  Result := inherited GetAttributes + [eaButton, eaEllipseButton, eaReadOnly];
end;

const
  StyleNames: array[TFontStyle] of string = ('Bold', 'Italic', 'Underline', 'Strikeout');

function TFontInspectorEditor.GetText: string;
var
  S: TFontStyle;
begin
  Result := FFont.Name + ', ' + IntToStr(FFont.Size);
  for S := Low(TFontStyle) to High(TFontStyle) do
    if S in FFont.Style then
      Result := Result + ', ' + StyleNames[S];
end;

function TFontInspectorEditor.TrySetText(const Value: string): Boolean;
var
  Parts: StringArray;
  FontName: string;
  Size, I: Integer;
  Styles: TFontStyles;
  S: TFontStyle;
  Found: Boolean;
begin
  Result := False;
  Parts := Value.Split(',');
  if Parts.Length < 2 then
    Exit;
  FontName := Trim(Parts[0]);
  if (FontName = '') or not TryStrToInt(Trim(Parts[1]), Size) then
    Exit;
  Styles := [];
  for I := 2 to Parts.Length - 1 do
  begin
    Found := False;
    for S := Low(TFontStyle) to High(TFontStyle) do
      if SameText(Trim(Parts[I]), StyleNames[S]) then
      begin
        Include(Styles, S);
        Found := True;
      end;
    if not Found then
      Exit;
  end;
  FFont.Name := FontName;
  FFont.Size := Size;
  FFont.Style := Styles;
  Change;
  Result := True;
end;

procedure TFontInspectorEditor.SetFont(Value: TFont);
begin
  FFont.Assign(Value);
  Change;
end;

{ EditStrings }

function EditStrings(Strings: TStrings; const Title: string): Boolean;
const
  Margin = 8;
  ButtonWidth = 80;
  ButtonHeight = 30;
var
  Form: TForm;
  Memo: TMemo;
  Bottom: TPanel;
  Ok, Cancel: TButton;
begin
  Form := TForm.CreateNew(nil);
  try
    Form.Caption := Title;
    Form.Position := poOwnerFormCenter;
    Form.SetBounds(0, 0, 420, 320);
    Bottom := TPanel.Create(Form);
    Bottom.BevelOuter := bvNone;
    Bottom.Height := ButtonHeight + Margin * 2;
    Bottom.Align := alBottom;
    Bottom.Parent := Form;
    Cancel := TButton.Create(Form);
    Cancel.Caption := 'Cancel';
    Cancel.ModalResult := mrCancel;
    Cancel.Cancel := True;
    Cancel.SetBounds(Bottom.ClientWidth - Margin - ButtonWidth, Margin,
      ButtonWidth, ButtonHeight);
    Cancel.Anchors := [akTop, akRight];
    Cancel.Parent := Bottom;
    Ok := TButton.Create(Form);
    Ok.Caption := 'OK';
    Ok.ModalResult := mrOK;
    Ok.SetBounds(Cancel.Left - Margin - ButtonWidth, Margin,
      ButtonWidth, ButtonHeight);
    Ok.Anchors := [akTop, akRight];
    Ok.Parent := Bottom;
    Memo := TMemo.Create(Form);
    Memo.Align := alClient;
    Memo.BorderSpacing.Around := Margin;
    Memo.ScrollBars := ssAutoBoth;
    Memo.WordWrap := False;
    Memo.WantReturns := True;
    Memo.Lines.Assign(Strings);
    Memo.Parent := Form;
    Form.ActiveControl := Memo;
    Result := Form.ShowModal = mrOK;
    if Result then
      Strings.Assign(Memo.Lines);
  finally
    Form.Free;
  end;
end;

{ TStringsInspectorEditor }

procedure TStringsInspectorEditor.Initialize;
begin
  inherited Initialize;
  FStrings := TStringList.Create;
end;

destructor TStringsInspectorEditor.Destroy;
begin
  inherited Destroy;
  FStrings.Free;
end;

procedure TStringsInspectorEditor.Click;
begin
  if not Editable then
    Exit;
  if EditStrings(FStrings, Name) then
  begin
    Change;
    DoSubmit;
  end;
end;

function TStringsInspectorEditor.GetAttributes: TEditorAttributes;
begin
  Result := inherited GetAttributes + [eaButton, eaEllipseButton, eaReadOnly];
end;

function TStringsInspectorEditor.GetText: string;
begin
  Result := FStrings.CommaText;
end;

function TStringsInspectorEditor.TrySetText(const Value: string): Boolean;
begin
  if FStrings.CommaText <> Value then
  begin
    FStrings.CommaText := Value;
    Change;
  end;
  Result := True;
end;

function TStringsInspectorEditor.GetStrings: TStrings;
begin
  Result := FStrings;
end;

procedure TStringsInspectorEditor.SetStrings(Value: TStrings);
begin
  FStrings.Assign(Value);
  Change;
end;

{ TFolderInspectorEditor }

procedure TFolderInspectorEditor.Click;
var
  Dialog: TSelectDirectoryDialog;
begin
  if not Editable then
    Exit;
  Dialog := TSelectDirectoryDialog.Create(nil);
  try
    Dialog.InitialDir := FPath;
    if Dialog.Execute then
    begin
      Path := Dialog.FileName;
      DoSubmit;
    end;
  finally
    Dialog.Free;
  end;
end;

function TFolderInspectorEditor.GetAttributes: TEditorAttributes;
begin
  Result := inherited GetAttributes + [eaButton, eaEllipseButton];
end;

function TFolderInspectorEditor.GetText: string;
begin
  Result := FPath;
end;

function TFolderInspectorEditor.TrySetText(const Value: string): Boolean;
begin
  Path := Value;
  Result := True;
end;

procedure TFolderInspectorEditor.SetPath(const Value: string);
begin
  if Value <> FPath then
  begin
    FPath := Value;
    Change;
  end;
end;

{ TImageInspectorEditor }

procedure TImageInspectorEditor.Initialize;
begin
  inherited Initialize;
  FImage := TSurfaceBitmap.Create;
end;

destructor TImageInspectorEditor.Destroy;
begin
  inherited Destroy;
  FImage.Free;
end;

function TImageInspectorEditor.Load(const FileName: string): Boolean;
begin
  { A file which is not an image leaves the image unchanged }
  try
    FImage.LoadFromFile(FileName);
    FFileName := FileName;
    Change;
    Result := True;
  except
    Result := False;
  end;
end;

procedure TImageInspectorEditor.Click;
var
  Dialog: TOpenPictureDialog;
begin
  if not Editable then
    Exit;
  Dialog := TOpenPictureDialog.Create(nil);
  try
    Dialog.FileName := FFileName;
    if Dialog.Execute and Load(Dialog.FileName) then
      DoSubmit;
  finally
    Dialog.Free;
  end;
end;

procedure TImageInspectorEditor.DrawInline(Surface: ISurface;
  const Rect: TRectI; Color: TColorB);
var
  S, W, H: Float;
  R: TRectI;
  T: string;
begin
  R := Rect;
  { A preview which fits a square as tall as the row, then the file name }
  if not FImage.Empty then
  begin
    S := Rect.Height - 4;
    W := FImage.Width;
    H := FImage.Height;
    if W > H then
    begin
      H := S * H / W;
      W := S;
    end
    else
    begin
      W := S * W / H;
      H := S;
    end;
    FImage.Draw(Surface, TRectF.Create(0, 0, FImage.Width, FImage.Height),
      TRectF.Create(Rect.Left + (S - W) / 2, Rect.Top + (Rect.Height - H) / 2, W, H));
    R.Left := Rect.Left + Round(S) + 4;
  end;
  if FFileName <> '' then
    T := ExtractFileName(FFileName)
  else
    T := Text;
  DrawText(Surface, T, R, Color);
end;

function TImageInspectorEditor.GetAttributes: TEditorAttributes;
begin
  Result := inherited GetAttributes + [eaButton, eaEllipseButton, eaDrawInline];
end;

function TImageInspectorEditor.GetText: string;
begin
  if FFileName <> '' then
    Result := FFileName
  else if FImage.Empty then
    Result := ''
  else
    Result := Format('%d x %d', [FImage.Width, FImage.Height]);
end;

function TImageInspectorEditor.TrySetText(const Value: string): Boolean;
var
  T: string;
begin
  T := Trim(Value);
  if T = GetText then
    Exit(True);
  if T = '' then
  begin
    FImage.Clear;
    FFileName := '';
    Change;
    Exit(True);
  end;
  Result := FileExists(T) and Load(T);
end;

procedure TImageInspectorEditor.SetImage(Value: TSurfaceBitmap);
begin
  FImage.Assign(Value);
  FFileName := '';
  Change;
end;

initialization
  RegisterEditorKind(ekString, TStringInspectorEditor, 'Text');
  RegisterEditorKind(ekInteger, TIntegerInspectorEditor, 'Integer');
  RegisterEditorKind(ekFloat, TFloatInspectorEditor, 'Number');
  RegisterEditorKind(ekDate, TDateInspectorEditor, 'Date');
  RegisterEditorKind(ekMoney, TMoneyInspectorEditor, 'Money');
  RegisterEditorKind(ekPicklist, TPickInspectorEditor, 'Pick');
  RegisterEditorKind(ekBoolean, TBooleanInspectorEditor, 'Boolean');
  RegisterEditorKind(ekColorGrid, TColorGridInspectorEditor, 'Color Grid');
  RegisterEditorKind(ekLineType, TLineTypeInspectorEditor, 'Line Type');
  RegisterEditorKind(ekFont, TFontInspectorEditor, 'Font');
  RegisterEditorKind(ekStrings, TStringsInspectorEditor, 'Strings');
  RegisterEditorKind(ekFolder, TFolderInspectorEditor, 'Folder');
  RegisterEditorKind(ekImage, TImageInspectorEditor, 'Image');
end.
