(********************************************************)
(*                                                      *)
(*  Codebot Pascal Library                              *)
(*  http://cross.codebot.org                            *)
(*  Modified October 2026                               *)
(*                                                      *)
(********************************************************)

{ <include docs/codebot.controls.calendar.txt> }
unit Codebot.Controls.Calendar;

{$i ../codebot/codebot.inc}

interface

uses
  Classes, SysUtils, Graphics, Controls, Forms, LCLType, LMessages,
  Codebot.System,
  Codebot.Graphics,
  Codebot.Graphics.Types,
  Codebot.Controls,
  Codebot.Controls.Edits,
  Codebot.Forms.Popup;

{ Convert a date to text which reads the same everywhere, such as 2026-10-24 }
function DateToIsoText(const Value: TDateTime): string;
{ Convert text in the form 2026-10-24, or in the short date format of the
  system, to a date returning false if the text is not a date }
function TryTextToDate(const S: string; out Value: TDateTime): Boolean;

{ TCustomDatePicker shows the days of a month in a grid to pick a date from.
  A header shows the month and year between buttons to show the month before
  and after. Today is outlined and the picked date is highlighted. Days from
  the months before and after fill the grid and are grayed.

  The arrow keys move the date by a day or a week, page up and page down by a
  month, and home and end to the first or last day of the month. Clicking a
  day or pressing return invokes OnSelect, and the mouse wheel shows the month
  before or after.
  See also
  <link Overview.Codebot.Controls.Calendar.TCustomDatePicker, TCustomDatePicker members> }

type
  TCustomDatePicker = class(TSurfaceCustomControl)
  private
    FDate: TDateTime;
    FMonth: TDateTime;
    FMondayFirst: Boolean;
    FHotCell: Integer;
    FOnChange: TNotifyEvent;
    FOnSelect: TNotifyEvent;
    function GetDate: TDate;
    procedure SetDate(const Value: TDate);
    function GetMonth: TDate;
    procedure SetMonth(const Value: TDate);
    procedure SetMondayFirst(Value: Boolean);
    procedure SetHotCell(Value: Integer);
    function GridStart: TDateTime;
    function HeaderHeight: Integer;
    function NamesHeight: Integer;
    function PrevRect: TRectI;
    function NextRect: TRectI;
    function CellRect(Index: Integer): TRectI;
    function CellAt(X, Y: Integer): Integer;
    procedure WMGetDlgCode(var Message: TLMNoParams); message LM_GETDLGCODE;
  protected
    { Invoke OnChange }
    procedure DoChange; virtual;
    { Invoke OnSelect }
    procedure DoSelect; virtual;
    procedure KeyDown(var Key: Word; Shift: TShiftState); override;
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState;
      X, Y: Integer); override;
    procedure MouseMove(Shift: TShiftState; X, Y: Integer); override;
    procedure MouseLeave; override;
    function DoMouseWheel(Shift: TShiftState; WheelDelta: Integer;
      MousePos: TPoint): Boolean; override;
    { Draw the header, the names of the days, and the grid of days }
    procedure Draw; override;
    { The picked date }
    property Date: TDate read GetDate write SetDate;
    { When true weeks start on Monday, otherwise on Sunday }
    property MondayFirst: Boolean read FMondayFirst write SetMondayFirst default False;
    { OnChange is invoked when the picked date changes }
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
    { OnSelect is invoked when a day is clicked or return is pressed }
    property OnSelect: TNotifyEvent read FOnSelect write FOnSelect;
  public
    { Create a date picker showing today }
    constructor Create(AOwner: TComponent); override;
    { Move the date for a navigation key returning true and setting Key to
      zero if the key was used. Return selects the date. This lets a popup
      pass on keys pressed in the edit which owns it. }
    function NavigateKey(var Key: Word; Shift: TShiftState): Boolean;
    { The size which fits the grid of days in the current font }
    function PreferredSize: TPointI;
    { The first day of the month shown, which changes to show the picked date }
    property Month: TDate read GetMonth write SetMonth;
  end;

{ TDatePicker publishes the properties of TCustomDatePicker }

  TDatePicker = class(TCustomDatePicker)
  published
    property Date;
    property MondayFirst;
    property OnChange;
    property OnSelect;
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
    property TabStop default True;
    property Visible;
    property OnEnter;
    property OnExit;
    property OnResize;
  end;

{ TPopupDateForm is a popup holding a date picker. Keys pressed in the edit
  which owns the popup move the date in the picker. }

  TPopupDateForm = class(TPopupForm)
  private
    FPicker: TDatePicker;
  protected
    { Pass navigation keys to the picker }
    procedure PopupKeyDown(var Key: Word; Shift: TShiftState); override;
  public
    { Create a popup filled by a date picker }
    constructor Create(AOwner: TComponent); override;
    { The size which fits the picker and the popup border }
    function FitSize: TPointI;
    { The date picker shown in the popup }
    property Picker: TDatePicker read FPicker;
  end;

{ TCustomDatePopupEdit is an edit for a date which drops down a date picker. The
  date is shown in the short date format of the system. Text typed in either
  that format or in the form 2026-10-24 changes the date when return is pressed
  or the edit loses the focus, and text which is not a date is replaced by the
  date.
  See also
  <link Overview.Codebot.Controls.Calendar.TCustomDatePopupEdit, TCustomDatePopupEdit members> }

  TCustomDatePopupEdit = class(TCustomPopupEdit)
  private
    FDate: TDateTime;
    FOnDateChange: TNotifyEvent;
    function GetDatePopup: TPopupDateForm;
    function GetDate: TDate;
    procedure SetDate(const Value: TDate);
    procedure PickerSelect(Sender: TObject);
  protected
    { Create the popup holding the date picker }
    function CreatePopup: TPopupForm; override;
    { The size which fits the date picker }
    function PopupSize: TPointI; override;
    { Show the date in the picker }
    procedure DoDropDown; override;
    { Use the text typed by the user when the edit loses the focus }
    procedure DoEditExit; override;
    { Use the text typed by the user when return is pressed }
    procedure DoEditKeyDown(var Key: Word; Shift: TShiftState); override;
    { Convert the text typed by the user to the date, or show the date again
      if the text is not a date }
    procedure ApplyText;
    { Invoke OnDateChange }
    procedure DoDateChange; virtual;
    procedure Loaded; override;
    { Show the date as text }
    procedure UpdateText;
    { The popup holding the date picker }
    property Popup: TPopupDateForm read GetDatePopup;
    { The date }
    property Date: TDate read GetDate write SetDate;
    { OnDateChange is invoked when the date changes }
    property OnDateChange: TNotifyEvent read FOnDateChange write FOnDateChange;
  public
    { Create a new date edit showing today }
    constructor Create(AOwner: TComponent); override;
  end;

{ TDatePopupEdit publishes the properties of TCustomDatePopupEdit }

  TDatePopupEdit = class(TCustomDatePopupEdit)
  published
    property AutoHeight;
    property Date;
    property ReadOnly;
    property OnChange;
    property OnCloseUp;
    property OnDateChange;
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

{ Date text }

function DateToIsoText(const Value: TDateTime): string;
begin
  Result := FormatDateTime('yyyy-mm-dd', Value);
end;

{ Read text in the form 2026-10-24, with a year of four digits and a month and
  day of one or two digits }

function TryIsoTextToDate(const S: string; out Value: TDateTime): Boolean;
var
  Parts: StringArray;
  Y, M, D: Integer;
begin
  Result := False;
  Value := 0;
  Parts := S.Split('-');
  if (Parts.Length <> 3) or (Length(Parts[0]) <> 4) or
    (Length(Parts[1]) < 1) or (Length(Parts[1]) > 2) or
    (Length(Parts[2]) < 1) or (Length(Parts[2]) > 2) then
    Exit;
  if not (TryStrToInt(Parts[0], Y) and TryStrToInt(Parts[1], M) and
    TryStrToInt(Parts[2], D)) then
    Exit;
  if (Y < 1) or (M < 1) or (D < 1) then
    Exit;
  Result := TryEncodeDate(Y, M, D, Value);
end;

function TryTextToDate(const S: string; out Value: TDateTime): Boolean;
var
  T: string;
begin
  T := Trim(S);
  Value := 0;
  if T = '' then
    Exit(False);
  Result := TryIsoTextToDate(T, Value) or TryStrToDate(T, Value);
  if Result then
    Value := Trunc(Value);
end;

{ TCustomDatePicker }

const
  { The number of cells in the grid of days, six weeks of seven days }
  CellCount = 42;
  { Values of the hot cell for the buttons in the header }
  HotPrev = -2;
  HotNext = -3;

constructor TCustomDatePicker.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  ControlStyle := ControlStyle + [csClickEvents, csDoubleClicks, csOpaque];
  TabStop := True;
  FDate := SysUtils.Date;
  FMonth := FDate.FirstOfMonth;
  FHotCell := -1;
  Width := 220;
  Height := 200;
end;

procedure TCustomDatePicker.WMGetDlgCode(var Message: TLMNoParams);
begin
  Message.Result := DLGC_WANTARROWS;
end;

function TCustomDatePicker.GetDate: TDate;
begin
  Result := FDate;
end;

procedure TCustomDatePicker.SetDate(const Value: TDate);
var
  D: TDateTime;
begin
  D := Trunc(Value);
  if D = FDate then
    Exit;
  FDate := D;
  { Show the month holding the date }
  if D.FirstOfMonth <> FMonth then
    FMonth := D.FirstOfMonth;
  Invalidate;
  DoChange;
end;

function TCustomDatePicker.GetMonth: TDate;
begin
  Result := FMonth;
end;

procedure TCustomDatePicker.SetMonth(const Value: TDate);
var
  D: TDateTime;
begin
  D := Value;
  D := D.FirstOfMonth;
  if D = FMonth then
    Exit;
  FMonth := D;
  Invalidate;
end;

procedure TCustomDatePicker.SetMondayFirst(Value: Boolean);
begin
  if FMondayFirst = Value then Exit;
  FMondayFirst := Value;
  Invalidate;
end;

procedure TCustomDatePicker.SetHotCell(Value: Integer);
begin
  if FHotCell = Value then Exit;
  FHotCell := Value;
  Invalidate;
end;

function TCustomDatePicker.GridStart: TDateTime;
var
  Offset: Integer;
begin
  { DayOfWeek is 1 for Sunday }
  Offset := DayOfWeek(FMonth) - 1;
  if FMondayFirst then
    Offset := (Offset + 6) mod 7;
  Result := FMonth - Offset;
end;

function TCustomDatePicker.HeaderHeight: Integer;
begin
  Result := TextHeight + 10;
end;

function TCustomDatePicker.NamesHeight: Integer;
begin
  Result := TextHeight + 4;
end;

function TCustomDatePicker.PrevRect: TRectI;
begin
  Result := TRectI.Create(0, 0, HeaderHeight, HeaderHeight);
end;

function TCustomDatePicker.NextRect: TRectI;
begin
  Result := TRectI.Create(ClientWidth - HeaderHeight, 0, HeaderHeight, HeaderHeight);
end;

function TCustomDatePicker.CellRect(Index: Integer): TRectI;
var
  Top, Col, Row, X, Y: Integer;
begin
  Top := HeaderHeight + NamesHeight;
  Col := Index mod 7;
  Row := Index div 7;
  { Spread any extra pixels across the columns and rows }
  X := Col * ClientWidth div 7;
  Y := Top + Row * (ClientHeight - Top) div 6;
  Result := TRectI.Create(X, Y, (Col + 1) * ClientWidth div 7 - X,
    Top + (Row + 1) * (ClientHeight - Top) div 6 - Y);
end;

function TCustomDatePicker.CellAt(X, Y: Integer): Integer;
var
  I: Integer;
begin
  if PrevRect.Contains(X, Y) then
    Exit(HotPrev);
  if NextRect.Contains(X, Y) then
    Exit(HotNext);
  for I := 0 to CellCount - 1 do
    if CellRect(I).Contains(X, Y) then
      Exit(I);
  Result := -1;
end;

function TCustomDatePicker.PreferredSize: TPointI;
var
  CellWidth, CellHeight, W, M: Integer;
begin
  CellWidth := TextSize('00').X + 14;
  CellHeight := TextHeight + 8;
  W := CellWidth * 7;
  { Leave room for the longest month name beside the two buttons }
  for M := 1 to 12 do
    if TextSize(DefaultFormatSettings.LongMonthNames[M] + ' 0000').X + HeaderHeight * 2 > W then
      W := TextSize(DefaultFormatSettings.LongMonthNames[M] + ' 0000').X + HeaderHeight * 2;
  Result := TPointI.Create(W, HeaderHeight + NamesHeight + CellHeight * 6);
end;

procedure TCustomDatePicker.DoChange;
begin
  if Assigned(FOnChange) then
    FOnChange(Self);
end;

procedure TCustomDatePicker.DoSelect;
begin
  if Assigned(FOnSelect) then
    FOnSelect(Self);
end;

function TCustomDatePicker.NavigateKey(var Key: Word; Shift: TShiftState): Boolean;
var
  D: TDateTime;
begin
  Result := True;
  D := FDate;
  case Key of
    VK_LEFT: D := D - 1;
    VK_RIGHT: D := D + 1;
    VK_UP: D := D - 7;
    VK_DOWN: D := D + 7;
    VK_PRIOR: D := IncMonth(D, -1);
    VK_NEXT: D := IncMonth(D, 1);
    VK_HOME: D := D.FirstOfMonth;
    VK_END: D := Trunc(D.LastOfMonth);
    VK_RETURN:
      begin
        Key := 0;
        DoSelect;
        Exit;
      end;
  else
    Exit(False);
  end;
  Key := 0;
  Date := D;
end;

procedure TCustomDatePicker.KeyDown(var Key: Word; Shift: TShiftState);
begin
  inherited KeyDown(Key, Shift);
  NavigateKey(Key, Shift);
end;

procedure TCustomDatePicker.MouseDown(Button: TMouseButton; Shift: TShiftState;
  X, Y: Integer);
var
  I: Integer;
begin
  inherited MouseDown(Button, Shift, X, Y);
  if Button <> mbLeft then
    Exit;
  if TabStop and CanFocus then
    SetFocus;
  I := CellAt(X, Y);
  if I = HotPrev then
    Month := FMonth.PrevMonth
  else if I = HotNext then
    Month := FMonth.NextMonth
  else if I > -1 then
  begin
    Date := GridStart + I;
    DoSelect;
  end;
end;

procedure TCustomDatePicker.MouseMove(Shift: TShiftState; X, Y: Integer);
begin
  inherited MouseMove(Shift, X, Y);
  SetHotCell(CellAt(X, Y));
end;

procedure TCustomDatePicker.MouseLeave;
begin
  inherited MouseLeave;
  SetHotCell(-1);
end;

function TCustomDatePicker.DoMouseWheel(Shift: TShiftState; WheelDelta: Integer;
  MousePos: TPoint): Boolean;
begin
  Result := inherited DoMouseWheel(Shift, WheelDelta, MousePos);
  if Result then
    Exit;
  if WheelDelta > 0 then
    Month := FMonth.PrevMonth
  else
    Month := FMonth.NextMonth;
  Result := True;
end;

procedure TCustomDatePicker.Draw;

  procedure DrawArrow(const R: TRectI; Left: Boolean; Hot: Boolean; C: TColorB);
  var
    X, Y: Float;
  begin
    if Hot then
      FillRectColor(Surface, R, C.Fade(0.1));
    X := R.X + R.Width / 2;
    Y := R.Y + R.Height / 2;
    if Left then
    begin
      Surface.MoveTo(X + 2, Y - 4);
      Surface.LineTo(X - 2, Y);
      Surface.LineTo(X + 2, Y + 4);
    end
    else
    begin
      Surface.MoveTo(X - 2, Y - 4);
      Surface.LineTo(X + 2, Y);
      Surface.LineTo(X - 2, Y + 4);
    end;
    Surface.Path.Close;
    Surface.Fill(NewBrush(C));
  end;

var
  R: TRectI;
  C: TColorB;
  F: IFont;
  D, Today: TDateTime;
  State: TDrawState;
  I, Day: Integer;
begin
  FillRectColor(Surface, ClientRect, clWindow);
  C := clWindowText;
  if not Enabled then
    C := clGrayText;
  { The header with the month and year between the two buttons }
  R := TRectI.Create(0, 0, ClientWidth, HeaderHeight);
  DrawText(Surface, DefaultFormatSettings.LongMonthNames[FMonth.Month] + ' ' +
    IntToStr(FMonth.Year), R, drCenter);
  DrawArrow(PrevRect, True, FHotCell = HotPrev, C);
  DrawArrow(NextRect, False, FHotCell = HotNext, C);
  { The names of the days with a line under them }
  F := NewFont(Font);
  F.Color := clGrayText;
  for I := 0 to 6 do
  begin
    Day := I + 1;
    if FMondayFirst then
      Day := (I + 1) mod 7 + 1;
    R := CellRect(I);
    R.Top := HeaderHeight;
    R.Bottom := HeaderHeight + NamesHeight;
    Surface.TextOut(F, Copy(DefaultFormatSettings.ShortDayNames[Day], 1, 2), R, drCenter);
  end;
  R := TRectI.Create(0, HeaderHeight + NamesHeight - 1, ClientWidth, 1);
  FillRectColor(Surface, R, C.Fade(0.2));
  { The grid of days }
  Today := SysUtils.Date;
  D := GridStart;
  for I := 0 to CellCount - 1 do
  begin
    R := CellRect(I);
    State := [];
    if D = FDate then
      State := [dsSelected, dsFocused];
    if I = FHotCell then
      Include(State, dsHot);
    if State <> [] then
      DrawRectState(Surface, R, State);
    if D = Today then
    begin
      R.Inflate(-1, -1);
      StrokeRectColor(Surface, R, clHighlight);
      R.Inflate(1, 1);
    end;
    F := NewFont(Font);
    if (D.Month <> FMonth.Month) or not Enabled then
      F.Color := clGrayText;
    Surface.TextOut(F, IntToStr(D.Day), R, drCenter);
    D := D + 1;
  end;
end;

{ TPopupDateForm }

constructor TPopupDateForm.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FPicker := TDatePicker.Create(Self);
  { The edit which owns the popup keeps the focus }
  FPicker.TabStop := False;
  AlignFull(FPicker);
end;

function TPopupDateForm.FitSize: TPointI;
begin
  Result := FPicker.PreferredSize;
  { Room for the border of the popup on each side }
  Result.X := Result.X + 2;
  Result.Y := Result.Y + 2;
end;

procedure TPopupDateForm.PopupKeyDown(var Key: Word; Shift: TShiftState);
begin
  { Alt with the down arrow key closes the popup in the edit }
  if ssAlt in Shift then
    Exit;
  FPicker.NavigateKey(Key, Shift);
end;

{ TCustomDatePopupEdit }

constructor TCustomDatePopupEdit.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FDate := SysUtils.Date;
  UpdateText;
end;

function TCustomDatePopupEdit.CreatePopup: TPopupForm;
var
  P: TPopupDateForm;
begin
  P := TPopupDateForm.Create(Self);
  P.Picker.OnSelect := PickerSelect;
  Result := P;
end;

function TCustomDatePopupEdit.GetDatePopup: TPopupDateForm;
begin
  Result := TPopupDateForm(GetPopup);
end;

function TCustomDatePopupEdit.PopupSize: TPointI;
begin
  Result := Popup.FitSize;
end;

procedure TCustomDatePopupEdit.DoDropDown;
begin
  inherited DoDropDown;
  Popup.Picker.Font := Font;
  Popup.Picker.Date := FDate;
  Popup.Picker.Month := FDate;
end;

procedure TCustomDatePopupEdit.PickerSelect(Sender: TObject);
begin
  Date := Popup.Picker.Date;
  CloseUp;
  FocusEdit;
end;

procedure TCustomDatePopupEdit.ApplyText;
var
  D: TDateTime;
begin
  { The text is only read when it is finished, as partial text such as a
    single number is read as a day of the current month }
  if TryTextToDate(Text, D) then
    Date := D;
  UpdateText;
end;

procedure TCustomDatePopupEdit.DoEditExit;
begin
  ApplyText;
end;

procedure TCustomDatePopupEdit.DoEditKeyDown(var Key: Word; Shift: TShiftState);
begin
  if Key = VK_RETURN then
    ApplyText;
end;

procedure TCustomDatePopupEdit.DoDateChange;
begin
  if Assigned(FOnDateChange) then
    FOnDateChange(Self);
end;

procedure TCustomDatePopupEdit.Loaded;
begin
  inherited Loaded;
  UpdateText;
end;

procedure TCustomDatePopupEdit.UpdateText;
begin
  Text := DateToStr(FDate);
end;

function TCustomDatePopupEdit.GetDate: TDate;
begin
  Result := FDate;
end;

procedure TCustomDatePopupEdit.SetDate(const Value: TDate);
var
  D: TDateTime;
begin
  D := Trunc(Value);
  if D = FDate then
    Exit;
  FDate := D;
  UpdateText;
  DoDateChange;
end;

end.
