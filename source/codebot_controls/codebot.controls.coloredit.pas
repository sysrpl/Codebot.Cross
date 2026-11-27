(********************************************************)
(*                                                      *)
(*  Codebot Pascal Library                              *)
(*  http://cross.codebot.org                            *)
(*  Modified October 2026                               *)
(*                                                      *)
(********************************************************)

{ <include docs/codebot.controls.coloredit.txt> }
unit Codebot.Controls.ColorEdit;

{$i ../codebot/codebot.inc}

interface

uses
  SysUtils, Classes, Graphics, Controls, Forms, LCLType,
  Codebot.System,
  Codebot.Graphics,
  Codebot.Graphics.Types,
  Codebot.Controls,
  Codebot.Controls.Buttons,
  Codebot.Controls.Edits,
  Codebot.Controls.Colors,
  Codebot.Forms.Popup;

{ TPopupColorForm is the popup of a TCustomColorEdit, laid out as the color
  grid popup of the old library. It shows twenty colors in four columns, and
  under a divider an Other button beside a swatch of the current color. The
  Other button picks any color using a TAdvancedColorDialog. }

type
  TPopupColorForm = class(TPopupForm)
  private
    FGrid: TColorSwatchGrid;
    FOtherButton: TThinButton;
    FCurrent: TColorSwatchGrid;
  protected
    { Draw the border and the divider above the other button }
    procedure Paint; override;
  public
    { Create a popup holding the colors, the other button, and the swatch }
    constructor Create(AOwner: TComponent); override;
    { The size which fits the controls. This is measured from the controls,
      as showing the popup changes its size. }
    function FitSize: TPointI;
    { The color of a cell in the grid as it was given, which keeps system
      colors such as clBtnFace from being converted to fixed colors }
    function ColorOf(Index: Integer): TColor;
    { The grid of twenty colors }
    property Grid: TColorSwatchGrid read FGrid;
    { The button to pick any color using a dialog }
    property OtherButton: TThinButton read FOtherButton;
    { A swatch with one cell showing the current color }
    property Current: TColorSwatchGrid read FCurrent;
  end;

{ TCustomColorEdit is an edit for a color with alpha. A swatch of the color
  is shown at the left of the edit, and the color is shown as html text, which
  can be typed. The button drops down a TPopupColorForm of twenty colors, and
  its Other button opens a TAdvancedColorDialog to pick any color.
  See also
  <link Overview.Codebot.Controls.Colors.TCustomColorEdit, TCustomColorEdit members> }

  TCustomColorEdit = class(TCustomPopupEdit)
  private
    FColorValue: TColorB;
    FCustomColorsFile: string;
    FDialogTitle: string;
    FOnColorChange: TNotifyEvent;
    function GetColorPopup: TPopupColorForm;
    procedure SetColorValue(const Value: TColorB);
    function GetSelectedColor: TColor;
    procedure SetSelectedColor(Value: TColor);
    function GetAlpha: Byte;
    procedure SetAlpha(Value: Byte);
    procedure GridSelect(Sender: TObject; Index: Integer);
    procedure CurrentSelect(Sender: TObject; Index: Integer);
    procedure OtherClick(Sender: TObject);
  protected
    { Create the popup holding the twenty colors }
    function CreatePopup: TPopupForm; override;
    { The size which fits the grid and button of the popup }
    function PopupSize: TPointI; override;
    { Show the current color in the swatch beside the other button }
    procedure DoDropDown; override;
    { Use the text typed by the user when the edit loses the focus }
    procedure DoEditExit; override;
    { Use the text typed by the user when return is pressed }
    procedure DoEditKeyDown(var Key: Word; Shift: TShiftState); override;
    { Convert the text typed by the user to the color, or show the color again
      if the text is not a color }
    procedure ApplyText;
    { Invoke OnColorChange }
    procedure DoColorChange; virtual;
    { The bounds of the color swatch at the left of the edit }
    function GetSwatchRect: TRectI;
    { The bounds of the inner edit to the right of the swatch }
    function GetEditRect: TRectI; override;
    { Draw the edit and the color swatch }
    procedure Draw; override;
    { Show the color as html text }
    procedure UpdateText;
    { The popup holding the twenty colors }
    property Popup: TPopupColorForm read GetColorPopup;
    { The color without alpha }
    property SelectedColor: TColor read GetSelectedColor write SetSelectedColor default clBlack;
    { The alpha of the color from 0 for transparent to 255 for opaque }
    property Alpha: Byte read GetAlpha write SetAlpha default 255;
    { The file where the color dialog saves custom colors, or a file in the
      application config directory when empty }
    property CustomColorsFile: string read FCustomColorsFile write FCustomColorsFile;
    { The caption of the color dialog, or the default caption when empty }
    property DialogTitle: string read FDialogTitle write FDialogTitle;
    { OnColorChange is invoked when the color changes }
    property OnColorChange: TNotifyEvent read FOnColorChange write FOnColorChange;
  public
    { Create a new color edit with black as the color }
    constructor Create(AOwner: TComponent); override;
    { The color including alpha }
    property ColorValue: TColorB read FColorValue write SetColorValue;
  end;

{ TColorEdit publishes the properties of TCustomColorEdit }

  TColorEdit = class(TCustomColorEdit)
  published
    property Alpha;
    property AutoHeight;
    property CustomColorsFile;
    property DialogTitle;
    property SelectedColor;
    property OnCloseUp;
    property OnColorChange;
    property OnDropDown;
    property Align;
    property Anchors;
    property BorderSpacing;
    property Constraints;
    property Enabled;
    property Font;
    property ParentFont;
    property ParentShowHint;
    property PopupMenu;
    property ShowHint;
    property TabOrder;
    property Visible;
    property OnEnter;
    property OnExit;
    property OnResize;
  end;

implementation

uses
  Codebot.Forms.ColorDialog;

{ TPopupColorForm }

const
  { The colors of the old library, in rows of four }
  PopupColors: array[0..19] of TColor = (clWhite, clBlack, clGray, clSilver,
    clRed, clMaroon, clYellow, clOlive, clLime, clGreen, clAqua, clTeal, clBlue,
    clNavy, clFuchsia, clPurple, clBtnFace, clBackground, clInfoText,
    clBtnShadow);
  PopupColumns = 4;
  PopupCell = 21;
  PopupSpacing = 2;
  { Room for the popup border and the margin inside it }
  PopupMargin = 2;
  { The distances from the bottom of the grid to the divider and to the
    other button }
  DividerGap = 3;
  OtherGap = 7;
  OtherWidth = 67;
  OtherHeight = 22;

constructor TPopupColorForm.Create(AOwner: TComponent);
var
  I: Integer;
begin
  inherited Create(AOwner);
  FGrid := TColorSwatchGrid.Create(Self);
  FGrid.Columns := PopupColumns;
  FGrid.SetCellSize(PopupCell, PopupCell, PopupSpacing);
  FGrid.Count := Length(PopupColors);
  for I := 0 to High(PopupColors) do
    FGrid[I] := PopupColors[I];
  FGrid.Left := PopupMargin;
  FGrid.Top := PopupMargin;
  FGrid.Parent := Self;
  FOtherButton := TThinButton.Create(Self);
  FOtherButton.Caption := 'Other ...';
  FOtherButton.ShowCaption := True;
  FOtherButton.SetBounds(PopupMargin, FGrid.Top + FGrid.Height + OtherGap,
    OtherWidth, OtherHeight);
  FOtherButton.Parent := Self;
  { The swatch of the current color lines up with the last column }
  FCurrent := TColorSwatchGrid.Create(Self);
  FCurrent.Columns := 1;
  FCurrent.SetCellSize(PopupCell, PopupCell, 0);
  FCurrent.Count := 1;
  FCurrent.Left := FGrid.Left + FGrid.Width - PopupCell;
  FCurrent.Top := FOtherButton.Top;
  FCurrent.Parent := Self;
  Width := FitSize.X;
  Height := FitSize.Y;
end;

function TPopupColorForm.ColorOf(Index: Integer): TColor;
begin
  Result := PopupColors[Index];
end;

function TPopupColorForm.FitSize: TPointI;
begin
  Result := TPointI.Create(FGrid.Width + PopupMargin * 2,
    FOtherButton.Top + FOtherButton.Height + PopupMargin);
end;

procedure TPopupColorForm.Paint;
var
  S: ISurface;
  R: TRectI;
begin
  inherited Paint;
  { An etched line between the grid and the other button }
  S := NewSurface(Canvas);
  R := TRectI.Create(FGrid.Left, FGrid.Top + FGrid.Height + DividerGap,
    FGrid.Width, 1);
  FillRectColor(S, R, clBtnShadow);
  R.Offset(0, 1);
  FillRectColor(S, R, clBtnHighlight);
end;

{ TCustomColorEdit }

constructor TCustomColorEdit.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FColorValue := clBlack;
  UpdateText;
end;

function TCustomColorEdit.CreatePopup: TPopupForm;
var
  P: TPopupColorForm;
begin
  P := TPopupColorForm.Create(Self);
  P.Grid.OnSelect := GridSelect;
  P.Current.OnSelect := CurrentSelect;
  P.OtherButton.OnClick := OtherClick;
  Result := P;
end;

function TCustomColorEdit.GetColorPopup: TPopupColorForm;
begin
  Result := TPopupColorForm(GetPopup);
end;

function TCustomColorEdit.PopupSize: TPointI;
begin
  Result := Popup.FitSize;
end;

procedure TCustomColorEdit.DoDropDown;
begin
  inherited DoDropDown;
  { As in the old library nothing in the grid is selected, and the swatch of
    the current color starts out highlighted }
  Popup.Grid.Selected := -1;
  Popup.Current[0] := FColorValue;
  Popup.Current.Selected := 0;
end;

procedure TCustomColorEdit.GridSelect(Sender: TObject; Index: Integer);
begin
  ColorValue := Popup.Grid[Index];
  CloseUp;
  FocusEdit;
end;

procedure TCustomColorEdit.CurrentSelect(Sender: TObject; Index: Integer);
begin
  { Choosing the current color leaves it unchanged }
  CloseUp;
  FocusEdit;
end;

procedure TCustomColorEdit.OtherClick(Sender: TObject);
var
  Dialog: TAdvancedColorDialog;
begin
  { The popup stays on top of other windows, so hide it before the dialog
    is shown }
  CloseUp;
  Dialog := TAdvancedColorDialog.Create(nil);
  try
    Dialog.Title := FDialogTitle;
    Dialog.CustomColorsFile := FCustomColorsFile;
    Dialog.ColorValue := FColorValue;
    if Dialog.Execute then
      ColorValue := Dialog.ColorValue;
  finally
    Dialog.Free;
  end;
  { The dialog activates the popup again when it closes, which shows it }
  Popup.HideWindow;
  FocusEdit;
end;

procedure TCustomColorEdit.ApplyText;
var
  C: TColorB;
begin
  { The text is only read when it is finished, as partial text such as #123
    is already a color }
  C := FColorValue;
  if TextToColor(Text, C) then
    ColorValue := C;
  UpdateText;
end;

procedure TCustomColorEdit.DoEditExit;
begin
  ApplyText;
end;

procedure TCustomColorEdit.DoEditKeyDown(var Key: Word; Shift: TShiftState);
begin
  if Key = VK_RETURN then
    ApplyText;
end;

procedure TCustomColorEdit.DoColorChange;
begin
  if Assigned(FOnColorChange) then
    FOnColorChange(Self);
end;

procedure TCustomColorEdit.UpdateText;
begin
  Text := ColorToHtmlText(FColorValue);
end;

function TCustomColorEdit.GetSwatchRect: TRectI;
const
  SwatchWidth = 22;
begin
  Result := ClientRect;
  Result.Inflate(-4, -4);
  Result.Width := SwatchWidth;
end;

function TCustomColorEdit.GetEditRect: TRectI;
begin
  Result := inherited GetEditRect;
  Result.Left := GetSwatchRect.Right + 4;
end;

procedure TCustomColorEdit.Draw;
var
  R: TRectI;
  C: TColorB;
begin
  inherited Draw;
  R := GetSwatchRect;
  if FColorValue.Alpha < HiByte then
    Surface.FillRect(Brushes.Checker(clSilver, clWhite, 1, 3), R);
  FillRectColor(Surface, R, FColorValue);
  C := clBlack;
  StrokeRectColor(Surface, R, C.Fade(0.4));
end;

procedure TCustomColorEdit.SetColorValue(const Value: TColorB);
begin
  if FColorValue = Value then Exit;
  FColorValue := Value;
  UpdateText;
  Invalidate;
  DoColorChange;
end;

function TCustomColorEdit.GetSelectedColor: TColor;
var
  C: TColorB;
begin
  C := FColorValue;
  C.Alpha := HiByte;
  Result := C.Color;
end;

procedure TCustomColorEdit.SetSelectedColor(Value: TColor);
var
  C: TColorB;
begin
  C := Value;
  C.Alpha := FColorValue.Alpha;
  ColorValue := C;
end;

function TCustomColorEdit.GetAlpha: Byte;
begin
  Result := FColorValue.Alpha;
end;

procedure TCustomColorEdit.SetAlpha(Value: Byte);
var
  C: TColorB;
begin
  C := FColorValue;
  C.Alpha := Value;
  ColorValue := C;
end;

end.
