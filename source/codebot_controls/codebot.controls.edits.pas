(********************************************************)
(*                                                      *)
(*  Codebot Pascal Library                              *)
(*  http://cross.codebot.org                            *)
(*  Modified October 2026                               *)
(*                                                      *)
(********************************************************)

{ <include docs/codebot.controls.edits.txt> }
unit Codebot.Controls.Edits;

{$i ../codebot/codebot.inc}

interface

uses
  Classes, SysUtils, Graphics, Controls, StdCtrls, Forms, LCLType, ExtCtrls,
  Codebot.System,
  Codebot.Graphics,
  Codebot.Graphics.Types,
  Codebot.Controls,
  Codebot.Controls.Sliders,
  Codebot.Controls.Scrolling,
  Codebot.Forms.Popup;

{ TCustomRenderEdit is an unfinished edit control drawn using a surface }

type
  TCustomRenderEdit = class(TSurfaceCustomControl)
  protected
    { Draw the edit }
    procedure Draw; override;
  public
    { Create a new render edit }
    constructor Create(AOwner: TComponent); override;
  end;

{ TPopupButtonKind is the button of a TCustomPopupEdit. A drop down button shows
  the popup, an ellipsis button invokes OnButtonClick, and an edit with no
  button gives all of its width to the text. }

  TPopupButtonKind = (pbDropDown, pbEllipsis, pbNone);

{ TCustomPopupEdit is the base class for edits with a button on their right
  which drops down a popup form under the edit. Text is typed in an inner
  edit. Pressing the button, or alt and the down arrow key, or F4 shows and
  hides the popup. When ReadOnly is true clicking the text also shows the
  popup. Descendants create their popup in CreatePopup, fill it in
  DoDropDown, and size it in PopupSize.
  See also
  <link Overview.Codebot.Controls.Edits.TCustomPopupEdit, TCustomPopupEdit members> }

  TCustomPopupEdit = class(TSurfaceCustomControl)
  private
    FEdit: TEdit;
    FPopup: TPopupForm;
    FAutoHeight: Boolean;
    FButtonDown: Boolean;
    FButtonHot: Boolean;
    FAdjusting: Boolean;
    FClosing: Boolean;
    FMeasureTimer: TTimer;
    FMeasureCount: Integer;
    FDismissTime: QWord;
    FButtonKind: TPopupButtonKind;
    FOnButtonClick: TNotifyEvent;
    FOnChange: TNotifyEvent;
    FOnDropDown: TNotifyEvent;
    FOnCloseUp: TNotifyEvent;
    function GetDroppedDown: Boolean;
    function GetReadOnly: Boolean;
    procedure SetReadOnly(Value: Boolean);
    procedure SetAutoHeight(Value: Boolean);
    procedure SetButtonHot(Value: Boolean);
    procedure SetButtonKind(Value: TPopupButtonKind);
    procedure EditChange(Sender: TObject);
    procedure EditClick(Sender: TObject);
    procedure EditResize(Sender: TObject);
    procedure EditExit(Sender: TObject);
    procedure EditKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure PopupDismiss(Sender: TObject);
    procedure MeasureTimer(Sender: TObject);
  protected
    { Return the text of the inner edit }
    function RealGetText: TCaption; override;
    { Set the text of the inner edit }
    procedure RealSetText(const Value: TCaption); override;
    procedure CreateWnd; override;
    procedure DoEnter; override;
    procedure FontChanged(Sender: TObject); override;
    procedure Loaded; override;
    procedure Resize; override;
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    { Create the popup form, which is done the first time it is needed. The
      default returns nil, for edits which are given a popup with SetPopup. }
    function CreatePopup: TPopupForm; virtual;
    { Return the popup form, creating it if needed, or nil if there is none }
    function GetPopup: TPopupForm;
    { Use a popup form which may belong to another component, hiding the popup
      used before. The edit is notified if the popup is destroyed. }
    procedure SetPopup(Value: TPopupForm);
    { The height the inner edit needs to show its text }
    function EditHeight: Integer;
    { Extra height reserved below the inner edit by descendants }
    function ExtraHeight: Integer; virtual;
    { The bounds of the button }
    function GetButtonRect: TRectI; virtual;
    { The bounds of the inner edit }
    function GetEditRect: TRectI; virtual;
    { Position the inner edit inside the edit rect }
    procedure AdjustEdit; virtual;
    { Set the height to fit the font when AutoHeight is true }
    procedure AdjustHeight; virtual;
    { Give the focus to the inner edit and select its text }
    procedure FocusEdit;
    { Returns true if the popup can be shown, by default when enabled }
    function CanDropDown: Boolean; virtual;
    { The width and height of the popup, by default as wide as the edit }
    function PopupSize: TPointI; virtual;
    { Place the popup under the edit, or above it if there is no room below,
      after it is shown }
    procedure PlacePopup; virtual;
    { Invoked when the button is pressed, showing or hiding the popup, or
      invoking OnButtonClick for an ellipsis button }
    procedure DoButtonPress; virtual;
    { Invoke OnButtonClick }
    procedure DoButtonClick; virtual;
    { Invoked before the popup is shown so its contents can be updated,
      invoking OnDropDown }
    procedure DoDropDown; virtual;
    { Invoked after the popup is hidden, invoking OnCloseUp }
    procedure DoCloseUp; virtual;
    { Invoked when the text of the inner edit changes, invoking OnChange }
    procedure DoEditChange; virtual;
    { Invoked when the inner edit loses the focus }
    procedure DoEditExit; virtual;
    { Invoked for keys pressed in the inner edit which do not show or hide
      the popup }
    procedure DoEditKeyDown(var Key: Word; Shift: TShiftState); virtual;
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState;
      X, Y: Integer); override;
    procedure MouseMove(Shift: TShiftState; X, Y: Integer); override;
    procedure MouseUp(Button: TMouseButton; Shift: TShiftState;
      X, Y: Integer); override;
    procedure MouseLeave; override;
    { Draw the background, border, and button }
    procedure Draw; override;
    { Draw the glyph on the button, by default an arrow pointing down, or
      three dots for an ellipsis button }
    procedure DrawButtonGlyph(const Rect: TRectI; Color: TColorB); virtual;
    { The edit where text is typed }
    property InnerEdit: TEdit read FEdit;
    { The popup form, created the first time it is used }
    property Popup: TPopupForm read GetPopup;
    { ButtonDown is true while the button is pressed }
    property ButtonDown: Boolean read FButtonDown;
    { ButtonHot is true while the mouse is over the button }
    property ButtonHot: Boolean read FButtonHot;
    { When true the height follows the font }
    property AutoHeight: Boolean read FAutoHeight write SetAutoHeight default True;
    { When true text cannot be typed, and clicking the text shows the popup }
    property ReadOnly: Boolean read GetReadOnly write SetReadOnly default False;
    { The kind of button on the right of the edit }
    property ButtonKind: TPopupButtonKind read FButtonKind write SetButtonKind default pbDropDown;
    { OnButtonClick is invoked when an ellipsis button is pressed }
    property OnButtonClick: TNotifyEvent read FOnButtonClick write FOnButtonClick;
    { OnChange is invoked when the text changes }
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
    { OnDropDown is invoked before the popup is shown }
    property OnDropDown: TNotifyEvent read FOnDropDown write FOnDropDown;
    { OnCloseUp is invoked after the popup is hidden }
    property OnCloseUp: TNotifyEvent read FOnCloseUp write FOnCloseUp;
  public
    { Create a new popup edit }
    constructor Create(AOwner: TComponent); override;
    { Show the popup }
    procedure DropDown;
    { Hide the popup }
    procedure CloseUp;
    { DroppedDown is true while the popup is shown }
    property DroppedDown: Boolean read GetDroppedDown;
    { The text in the edit }
    property Text;
  end;

{ TPopupSlideForm is the popup holding the slide bar of a TCustomSlideEdit }

  TPopupSlideForm = class(TPopupForm)
  private
    FSlide: TSlideBar;
  public
    { Create a popup with a horizontal slide bar }
    constructor Create(AOwner: TComponent); override;
    { The slide bar shown in the popup }
    property Slide: TSlideBar read FSlide;
  end;

{ TCustomSlideEdit is an edit for a number between Min and Max with a spin
  button on its right. Pressing the button pops up a slide bar under the
  mouse, and dragging while the button is held moves the slide bar. The up
  and down arrow keys change the value by Step. Text typed in the edit is
  converted to a number, and the text is formatted when the edit loses focus.
  See also
  <link Overview.Codebot.Controls.Edits.TCustomSlideEdit, TCustomSlideEdit members> }

  TCustomSlideEdit = class(TCustomPopupEdit)
  private
    FJustPopped: Boolean;
    FChanging: Boolean;
    FOnFormat: TFormatTextEvent;
    FOnValueChange: TNotifyEvent;
    function GetSlidePopup: TPopupSlideForm;
    function PopupValid: Boolean;
    function GetMin: Double;
    procedure SetMin(const Value: Double);
    function GetMax: Double;
    procedure SetMax(const Value: Double);
    function GetPosition: Double;
    procedure SetPosition(const Value: Double);
    function GetStep: Double;
    procedure SetStep(const Value: Double);
    function GetOnDrawBackground: TDrawStateEvent;
    procedure SetOnDrawBackground(Value: TDrawStateEvent);
    function GetOnDrawThumb: TDrawStateEvent;
    procedure SetOnDrawThumb(Value: TDrawStateEvent);
    procedure SlideChange(Sender: TObject);
  protected
    { Create the popup holding the slide bar }
    function CreatePopup: TPopupForm; override;
    { The slide bar is only shown while the button is held, and only when Max
      is greater than Min }
    function CanDropDown: Boolean; override;
    procedure Loaded; override;
    { Place the popup so the thumb of the slide bar is under the mouse }
    procedure PlacePopup; override;
    { Pop up the slide bar under the mouse }
    procedure DoButtonPress; override;
    { Convert the text typed by the user to a position }
    procedure DoChange; virtual;
    { Return the text shown for a position, invoking OnFormat }
    function DoFormat(const Value: Double): string; virtual;
    { Invoke OnValueChange }
    procedure DoValueChange; virtual;
    procedure DoEditChange; override;
    procedure DoEditExit; override;
    procedure DoEditKeyDown(var Key: Word; Shift: TShiftState); override;
    procedure MouseMove(Shift: TShiftState; X, Y: Integer); override;
    procedure MouseUp(Button: TMouseButton; Shift: TShiftState;
      X, Y: Integer); override;
    { Draw a spin glyph of a left and right arrow }
    procedure DrawButtonGlyph(const Rect: TRectI; Color: TColorB); override;
    { The popup holding the slide bar }
    property Popup: TPopupSlideForm read GetSlidePopup;
    { The smallest value }
    property Min: Double read GetMin write SetMin;
    { The largest value }
    property Max: Double read GetMax write SetMax;
    { The current value }
    property Position: Double read GetPosition write SetPosition;
    { The amount the arrow keys change the value, and when greater than zero
      the value snaps to multiples of step }
    property Step: Double read GetStep write SetStep;
    { OnDrawBackground allows custom drawing of the popup slide bar track }
    property OnDrawBackground: TDrawStateEvent read GetOnDrawBackground write SetOnDrawBackground;
    { OnDrawThumb allows custom drawing of the popup slide bar thumb }
    property OnDrawThumb: TDrawStateEvent read GetOnDrawThumb write SetOnDrawThumb;
    { OnFormat allows the text shown for a value to be changed }
    property OnFormat: TFormatTextEvent read FOnFormat write FOnFormat;
    { OnValueChange is invoked when the position changes }
    property OnValueChange: TNotifyEvent read FOnValueChange write FOnValueChange;
  public
    { Create a new slide edit }
    constructor Create(AOwner: TComponent); override;
  end;

{ TSlideEdit publishes the properties of TCustomSlideEdit }

  TSlideEdit = class(TCustomSlideEdit)
  published
    property AutoHeight;
    property Min;
    property Max;
    property Position;
    property Step;
    property OnDrawBackground;
    property OnDrawThumb;
    property OnFormat;
    property OnValueChange;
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

{ TPopupListForm is a popup holding a list of strings. Clicking an item, or
  pressing return, invokes OnAccept with the item index of the list. }

  TPopupListForm = class(TPopupForm)
  private
    FList: TDrawTextList;
    FOnAccept: TNotifyEvent;
    procedure ListMouseUp(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
  protected
    { Invoke OnAccept if an item is selected }
    procedure Accept;
    { Move through the list with the arrow and paging keys, and accept the
      selected item with return }
    procedure PopupKeyDown(var Key: Word; Shift: TShiftState); override;
  public
    { Create a popup filled by a list }
    constructor Create(AOwner: TComponent); override;
    { The list shown in the popup }
    property List: TDrawTextList read FList;
    { OnAccept is invoked when the user chooses an item }
    property OnAccept: TNotifyEvent read FOnAccept write FOnAccept;
  end;

{ ListPopupSize measures the popup of a list holding a number of items, showing
  at most DropDownCount of them before it scrolls }

function ListPopupSize(List: TDrawTextList; Width, Count, DropDownCount: Integer): TPointI;

{ TCustomListEdit is an edit which drops down a list of strings to choose
  from. The up and down arrow keys choose the item before or after without
  dropping down the list. Set ReadOnly to true to allow only the strings in
  the list.
  See also
  <link Overview.Codebot.Controls.Edits.TCustomListEdit, TCustomListEdit members> }

type
  TCustomListEdit = class(TCustomPopupEdit)
  private
    FItems: TStringList;
    FItemIndex: Integer;
    FDropDownCount: Integer;
    FOnSelect: TNotifyEvent;
    function GetListPopup: TPopupListForm;
    function GetItems: TStrings;
    procedure SetItems(Value: TStrings);
    procedure SetItemIndex(Value: Integer);
    procedure SetDropDownCount(Value: Integer);
    procedure ListAccept(Sender: TObject);
  protected
    { Create the popup holding the list }
    function CreatePopup: TPopupForm; override;
    { The height of the visible items, and the width of the edit }
    function PopupSize: TPointI; override;
    { Place the popup and scroll the selected item into view }
    procedure PlacePopup; override;
    { Copy the items and the font into the popup list }
    procedure DoDropDown; override;
    { Find the item matching the text which was typed }
    procedure DoEditChange; override;
    { Choose the item before or after with the arrow keys }
    procedure DoEditKeyDown(var Key: Word; Shift: TShiftState); override;
    { Invoke OnSelect }
    procedure DoSelect; virtual;
    { The popup holding the list }
    property Popup: TPopupListForm read GetListPopup;
    { The strings to choose from }
    property Items: TStrings read GetItems write SetItems;
    { The most items the popup shows before it scrolls }
    property DropDownCount: Integer read FDropDownCount write SetDropDownCount default 8;
    { OnSelect is invoked when the user chooses an item }
    property OnSelect: TNotifyEvent read FOnSelect write FOnSelect;
  public
    { Create a new list edit }
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    { The item matching the text, or -1 if no item matches }
    property ItemIndex: Integer read FItemIndex write SetItemIndex;
  end;

{ TListEdit publishes the properties of TCustomListEdit }

  TListEdit = class(TCustomListEdit)
  published
    property AutoHeight;
    property DropDownCount;
    property Items;
    property ReadOnly;
    property Text;
    property OnChange;
    property OnCloseUp;
    property OnDropDown;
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
    property Visible;
    property OnEnter;
    property OnExit;
    property OnResize;
  end;

{ TPopupCheckListForm is a popup holding a list of strings with check boxes.
  Clicking an item, or pressing space, invokes OnAccept to check or uncheck
  the selected item, and return closes the popup. }

  TPopupCheckListForm = class(TPopupListForm)
  protected
    { Accept the selected item with space instead of return }
    procedure PopupKeyDown(var Key: Word; Shift: TShiftState); override;
  end;

{ TCustomCheckListEdit is an edit which drops down a list of strings with
  check boxes. The edit shows the checked strings joined by commas, and its
  text cannot be typed. Checks belong to the position of an item, so they do
  not move when items are inserted or deleted.
  See also
  <link Overview.Codebot.Controls.Edits.TCustomCheckListEdit, TCustomCheckListEdit members> }

  TCustomCheckListEdit = class(TCustomPopupEdit)
  private
    FItems: TStringList;
    FChecks: BoolArray;
    FDropDownCount: Integer;
    FOnItemCheck: TNotifyIndexEvent;
    function GetCheckPopup: TPopupCheckListForm;
    function GetItems: TStrings;
    procedure SetItems(Value: TStrings);
    function GetChecked(Index: Integer): Boolean;
    procedure SetChecked(Index: Integer; Value: Boolean);
    function GetCheckedCount: Integer;
    procedure SetDropDownCount(Value: Integer);
    procedure ItemsChange(Sender: TObject);
    procedure ListAccept(Sender: TObject);
    procedure ListDrawItem(Sender: TObject; Surface: ISurface; Index: Integer;
      Rect: TRectI; State: TDrawState);
  protected
    { Create the popup holding the list }
    function CreatePopup: TPopupForm; override;
    { The height of the visible items, and the width of the edit }
    function PopupSize: TPointI; override;
    { Copy the items and the font into the popup list }
    procedure DoDropDown; override;
    { Invoke OnItemCheck }
    procedure DoItemCheck(Index: Integer); virtual;
    { Set the text to the checked items }
    procedure UpdateText;
    { The popup holding the list }
    property Popup: TPopupCheckListForm read GetCheckPopup;
    { The strings to check }
    property Items: TStrings read GetItems write SetItems;
    { The most items the popup shows before it scrolls }
    property DropDownCount: Integer read FDropDownCount write SetDropDownCount default 8;
    { OnItemCheck is invoked when the user checks or unchecks an item }
    property OnItemCheck: TNotifyIndexEvent read FOnItemCheck write FOnItemCheck;
  public
    { Create a new check list edit }
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    { The checked state of each item }
    property Checked[Index: Integer]: Boolean read GetChecked write SetChecked;
    { The number of checked items }
    property CheckedCount: Integer read GetCheckedCount;
  end;

{ TCheckListEdit publishes the properties of TCustomCheckListEdit }

  TCheckListEdit = class(TCustomCheckListEdit)
  published
    property AutoHeight;
    property DropDownCount;
    property Items;
    property OnChange;
    property OnCloseUp;
    property OnDropDown;
    property OnItemCheck;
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

  { THotShiftState }

  {THotkeyName = type string;
  THotkeyValue = type Word;

  THotkeyModifiers = set of (ssShift, ssAlt, ssCtrl, ssSuper);

  THotkey = class(TComponent)
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure Clear;
    procedure Apply;
    procedure Cancel;
    property Valid: Boolean read GetValid;
    property Editing: Boolean read GetEditing;
    property KeyValue: THotkeyValue read GetValue write SetValue;
  published
    property AssociateEdit:
    property Active: Boolean read FActive write SetActive;
    property Editing: Boolean read FEditing write SetEditing;
    property KeyName: THotkeyKey string read GetKeyName write SetKeyName;
    property Modifiers: THotkeyModifiers read GetModifiers write SetModifiers;
    property OnExecute: TNotifyEvent read FOnExecute write FOnExecute;
  end;}

implementation

{ TCustomRenderEdit }

constructor TCustomRenderEdit.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  Color := clWhite;
  Width := 100;
  Height := TextHeight + 8;
end;

procedure TCustomRenderEdit.Draw;
begin
end;

{ TCustomPopupEdit }

const
  ButtonWidth = 17;
  EditMargin = 3;
  { The inner edit is measured again every MeasureInterval milliseconds,
    MeasureTimes times, after the font changes }
  MeasureInterval = 5;
  MeasureTimes = 100;
  { A press of the button this soon after the popup was dismissed by a click
    outside of it is the same click, so it must not show the popup again }
  DismissDelay = 500;

constructor TCustomPopupEdit.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  ControlStyle := ControlStyle - [csSetCaption];
  FAutoHeight := True;
  FEdit := TEdit.Create(Self);
  FEdit.BorderStyle := bsNone;
  FEdit.ParentFont := True;
  FEdit.Color := clWindow;
  FEdit.OnChange := EditChange;
  FEdit.OnClick := EditClick;
  FEdit.OnResize := EditResize;
  FEdit.OnExit := EditExit;
  FEdit.OnKeyDown := EditKeyDown;
  FEdit.Parent := Self;
  Width := 120;
  Height := 26;
end;

procedure TCustomPopupEdit.Notification(AComponent: TComponent;
  Operation: TOperation);
begin
  inherited Notification(AComponent, Operation);
  if (Operation = opRemove) and (AComponent = FPopup) then
    FPopup := nil;
end;

function TCustomPopupEdit.CreatePopup: TPopupForm;
begin
  Result := nil;
end;

function TCustomPopupEdit.GetPopup: TPopupForm;
begin
  if FPopup = nil then
    SetPopup(CreatePopup);
  Result := FPopup;
end;

procedure TCustomPopupEdit.SetPopup(Value: TPopupForm);
begin
  if Value = FPopup then
    Exit;
  CloseUp;
  if FPopup <> nil then
  begin
    FPopup.OnDismiss := nil;
    FPopup.RemoveFreeNotification(Self);
  end;
  FPopup := Value;
  if FPopup <> nil then
  begin
    FPopup.FreeNotification(Self);
    FPopup.OnDismiss := PopupDismiss;
  end;
end;

function TCustomPopupEdit.GetDroppedDown: Boolean;
begin
  Result := (FPopup <> nil) and FPopup.Visible;
end;

function TCustomPopupEdit.GetReadOnly: Boolean;
begin
  Result := FEdit.ReadOnly;
end;

procedure TCustomPopupEdit.SetReadOnly(Value: Boolean);
begin
  FEdit.ReadOnly := Value;
end;

function TCustomPopupEdit.RealGetText: TCaption;
begin
  if FEdit = nil then
    Result := ''
  else
    Result := FEdit.Text;
end;

procedure TCustomPopupEdit.RealSetText(const Value: TCaption);
begin
  if FEdit <> nil then
    FEdit.Text := Value;
end;

procedure TCustomPopupEdit.CreateWnd;
begin
  inherited CreateWnd;
  { The inner edit knows its real height once the window exists }
  AdjustHeight;
end;

procedure TCustomPopupEdit.DoEnter;
begin
  inherited DoEnter;
  { The inner edit is where the focus belongs }
  if (not FEdit.Focused) and FEdit.CanFocus then
    FEdit.SetFocus;
end;

procedure TCustomPopupEdit.FontChanged(Sender: TObject);
begin
  inherited FontChanged(Sender);
  AdjustHeight;
  { On gtk3 the inner edit takes on its new font only after a moment, until
    then reporting the height of the old font. A larger font grows the edit
    when it is laid out, but a smaller one leaves it as tall as it was, so it
    is measured again every few milliseconds for a short while after the font
    changes. }
  if csDestroying in ComponentState then
    Exit;
  if FMeasureTimer = nil then
  begin
    FMeasureTimer := TTimer.Create(Self);
    FMeasureTimer.Interval := MeasureInterval;
    FMeasureTimer.OnTimer := MeasureTimer;
  end;
  FMeasureCount := 0;
  FMeasureTimer.Enabled := False;
  FMeasureTimer.Enabled := True;
end;

procedure TCustomPopupEdit.MeasureTimer(Sender: TObject);
var
  HadFocus: Boolean;
  W, H: Integer;
begin
  Inc(FMeasureCount);
  if FMeasureCount >= MeasureTimes then
    FMeasureTimer.Enabled := False;
  if not FEdit.HandleAllocated then
    Exit;
  { The first time, hide and show the inner edit so it is laid out again with
    its new font, giving the focus back if it had it }
  if FMeasureCount = 1 then
  begin
    HadFocus := FEdit.Focused;
    FEdit.Visible := False;
    FEdit.Visible := True;
    if HadFocus and FEdit.CanFocus then
      FEdit.SetFocus;
  end;
  { Ask the inner edit for the height of its font again, which is the height
    of the old font until gtk3 takes on the new one, and size it to fit when
    it differs }
  FEdit.InvalidatePreferredSize;
  W := 0;
  H := 0;
  FEdit.GetPreferredSize(W, H);
  if (H < 1) or (H = FEdit.Height) then
    Exit;
  FEdit.Height := H;
  AdjustHeight;
  { Paint the edit and the inner edit at their new size }
  FEdit.Invalidate;
  Invalidate;
end;

procedure TCustomPopupEdit.Loaded;
begin
  inherited Loaded;
  AdjustHeight;
end;

procedure TCustomPopupEdit.Resize;
begin
  inherited Resize;
  AdjustEdit;
end;

function TCustomPopupEdit.GetButtonRect: TRectI;
begin
  if FButtonKind = pbNone then
  begin
    { An empty rect at the right which contains no points }
    Result := TRectI.Create(ClientWidth, 0, 0, 0);
    Exit;
  end;
  Result := ClientRect;
  Result.Left := Result.Right - ButtonWidth - 1;
  Result.Inflate(0, -1);
  Result.Width := ButtonWidth;
end;

function TCustomPopupEdit.GetEditRect: TRectI;
begin
  Result := ClientRect;
  Result.Inflate(-EditMargin, -EditMargin);
  if FButtonKind <> pbNone then
    Result.Right := GetButtonRect.Left - 1;
end;

function TCustomPopupEdit.EditHeight: Integer;
begin
  { The inner edit sizes its own height to fit its text, which on some
    widgetsets such as gtk3 is much taller than the font. Until its window
    exists use the text height. }
  if (FEdit <> nil) and FEdit.HandleAllocated then
    Result := FEdit.Height
  else
    Result := TextHeight + 4;
end;

function TCustomPopupEdit.ExtraHeight: Integer;
begin
  Result := 0;
end;

procedure TCustomPopupEdit.AdjustEdit;
var
  R: TRectI;
  H: Integer;
begin
  if FEdit = nil then
    Exit;
  R := GetEditRect;
  { Keep the height the inner edit chose and center it vertically }
  H := FEdit.Height;
  if H < R.Height then
    R.Y := R.Y + (R.Height - H) div 2;
  FEdit.SetBounds(R.X, R.Y, R.Width, H);
end;

procedure TCustomPopupEdit.AdjustHeight;
begin
  if FAdjusting then
    Exit;
  FAdjusting := True;
  try
    if FAutoHeight and (not (csLoading in ComponentState)) then
      Height := EditHeight + EditMargin * 2 + ExtraHeight;
    AdjustEdit;
  finally
    FAdjusting := False;
  end;
end;

procedure TCustomPopupEdit.FocusEdit;
begin
  if FEdit.CanFocus then
  begin
    FEdit.SetFocus;
    FEdit.SelectAll;
  end;
end;

procedure TCustomPopupEdit.EditResize(Sender: TObject);
begin
  { Grow or shrink to fit when the inner edit changes its own height }
  AdjustHeight;
end;

function TCustomPopupEdit.CanDropDown: Boolean;
begin
  Result := Enabled and (FButtonKind = pbDropDown) and (GetPopup <> nil);
end;

function TCustomPopupEdit.PopupSize: TPointI;
begin
  Result := TPointI.Create(Width, 100);
end;

procedure TCustomPopupEdit.PlacePopup;
var
  S, P: TPointI;
  R: TRectI;
begin
  S := PopupSize;
  P := ClientToScreen(TPointI.Create(0, Height));
  R := Screen.MonitorFromPoint(P).WorkareaRect;
  { Show the popup above the edit when it does not fit below }
  if (P.Y + S.Y > R.Bottom) and (ClientToScreen(TPointI.Create(0, 0)).Y - S.Y >= R.Top) then
    P.Y := ClientToScreen(TPointI.Create(0, 0)).Y - S.Y;
  if P.X + S.X > R.Right then
    P.X := R.Right - S.X;
  if P.X < R.Left then
    P.X := R.Left;
  FPopup.SetBounds(P.X, P.Y, S.X, S.Y);
end;

procedure TCustomPopupEdit.DropDown;
begin
  if DroppedDown or (not CanDropDown) then
    Exit;
  DoDropDown;
  { A handler of OnDropDown may have removed the popup }
  if FPopup = nil then
    Exit;
  FPopup.Popup(Self);
  { The popup is not shown when the edit is not on a form }
  if not FPopup.Visible then
    Exit;
  PlacePopup;
  Invalidate;
end;

procedure TCustomPopupEdit.CloseUp;
begin
  if not DroppedDown then
    Exit;
  FClosing := True;
  try
    FPopup.Dismiss;
  finally
    FClosing := False;
  end;
end;

procedure TCustomPopupEdit.PopupDismiss(Sender: TObject);
begin
  { Remember when the popup was dismissed by something other than CloseUp,
    such as a click outside of it }
  if FClosing then
    FDismissTime := 0
  else
    FDismissTime := GetTickCount64;
  Invalidate;
  DoCloseUp;
end;

procedure TCustomPopupEdit.DoButtonPress;
begin
  if FButtonKind = pbEllipsis then
    DoButtonClick
  else if DroppedDown then
    CloseUp
  else if GetTickCount64 - FDismissTime > DismissDelay then
    DropDown;
end;

procedure TCustomPopupEdit.DoButtonClick;
begin
  if Assigned(FOnButtonClick) then
    FOnButtonClick(Self);
end;

procedure TCustomPopupEdit.DoDropDown;
begin
  if Assigned(FOnDropDown) then
    FOnDropDown(Self);
end;

procedure TCustomPopupEdit.DoCloseUp;
begin
  if Assigned(FOnCloseUp) then
    FOnCloseUp(Self);
end;

procedure TCustomPopupEdit.DoEditChange;
begin
  if Assigned(FOnChange) then
    FOnChange(Self);
end;

procedure TCustomPopupEdit.DoEditExit;
begin
end;

procedure TCustomPopupEdit.DoEditKeyDown(var Key: Word; Shift: TShiftState);
begin
end;

procedure TCustomPopupEdit.EditChange(Sender: TObject);
begin
  DoEditChange;
end;

procedure TCustomPopupEdit.EditClick(Sender: TObject);
begin
  if ReadOnly and Enabled then
    DoButtonPress;
end;

procedure TCustomPopupEdit.EditExit(Sender: TObject);
begin
  DoEditExit;
end;

procedure TCustomPopupEdit.EditKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if ((Key = VK_DOWN) and (ssAlt in Shift)) or (Key = VK_F4) then
  begin
    if DroppedDown then
      CloseUp
    else
      DropDown;
    Key := 0;
  end
  else
    DoEditKeyDown(Key, Shift);
end;

procedure TCustomPopupEdit.SetButtonHot(Value: Boolean);
begin
  if FButtonHot = Value then Exit;
  FButtonHot := Value;
  Invalidate;
end;

procedure TCustomPopupEdit.MouseDown(Button: TMouseButton; Shift: TShiftState;
  X, Y: Integer);
begin
  inherited MouseDown(Button, Shift, X, Y);
  if (Button = mbLeft) and Enabled and GetButtonRect.Contains(X, Y) then
  begin
    FButtonDown := True;
    Invalidate;
    DoButtonPress;
  end;
end;

procedure TCustomPopupEdit.MouseMove(Shift: TShiftState; X, Y: Integer);
begin
  inherited MouseMove(Shift, X, Y);
  SetButtonHot(GetButtonRect.Contains(X, Y));
end;

procedure TCustomPopupEdit.MouseUp(Button: TMouseButton; Shift: TShiftState;
  X, Y: Integer);
begin
  inherited MouseUp(Button, Shift, X, Y);
  if (Button = mbLeft) and FButtonDown then
  begin
    FButtonDown := False;
    Invalidate;
  end;
end;

procedure TCustomPopupEdit.MouseLeave;
begin
  inherited MouseLeave;
  SetButtonHot(False);
end;

procedure TCustomPopupEdit.Draw;
var
  R: TRectI;
  C: TColorB;
begin
  R := ClientRect;
  FillRectColor(Surface, R, clWindow);
  C := clWindowText;
  StrokeRectColor(Surface, R, C.Fade(0.35));
  if FButtonKind = pbNone then
    Exit;
  R := GetButtonRect;
  if FButtonDown or DroppedDown then
    FillRectColor(Surface, R, C.Fade(0.2))
  else if FButtonHot then
    FillRectColor(Surface, R, C.Fade(0.1));
  if not Enabled then
    C := clGrayText;
  DrawButtonGlyph(R, C);
end;

procedure TCustomPopupEdit.DrawButtonGlyph(const Rect: TRectI; Color: TColorB);
var
  X, Y: Float;
  I: Integer;
begin
  X := Rect.X + Rect.Width / 2;
  Y := Rect.Y + Rect.Height / 2;
  if FButtonKind = pbEllipsis then
  begin
    for I := -1 to 1 do
      FillRectColor(Surface, TRectI.Create(Round(X) - 1 + I * 4, Round(Y), 2, 2), Color);
    Exit;
  end;
  Surface.MoveTo(X - 4, Y - 2);
  Surface.LineTo(X + 4, Y - 2);
  Surface.LineTo(X, Y + 2);
  Surface.Path.Close;
  Surface.Fill(NewBrush(Color));
end;

procedure TCustomPopupEdit.SetButtonKind(Value: TPopupButtonKind);
begin
  if FButtonKind = Value then Exit;
  CloseUp;
  FButtonKind := Value;
  AdjustEdit;
  Invalidate;
end;

procedure TCustomPopupEdit.SetAutoHeight(Value: Boolean);
begin
  if FAutoHeight = Value then Exit;
  FAutoHeight := Value;
  AdjustHeight;
end;

{ TPopupSlideForm }

const
  SlideMargin = 4;
  SlidePopupWidth = 150;
  SlidePopupHeight = 30;

constructor TPopupSlideForm.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  Width := SlidePopupWidth;
  Height := SlidePopupHeight;
  FSlide := TSlideBar.Create(Self);
  FSlide.Kind := sbHorizontal;
  FSlide.Max := 1000;
  FSlide.SetBounds(SlideMargin, SlideMargin, SlidePopupWidth - SlideMargin * 2,
    SlidePopupHeight - SlideMargin * 2);
  FSlide.Anchors := [akLeft, akTop, akRight, akBottom];
  FSlide.Parent := Self;
end;

{ TCustomSlideEdit }

constructor TCustomSlideEdit.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  Width := 80;
  FChanging := True;
  InnerEdit.Text := DoFormat(Position);
  FChanging := False;
end;

function TCustomSlideEdit.CreatePopup: TPopupForm;
var
  P: TPopupSlideForm;
begin
  P := TPopupSlideForm.Create(Self);
  P.Slide.OnChange := SlideChange;
  Result := P;
end;

function TCustomSlideEdit.GetSlidePopup: TPopupSlideForm;
begin
  Result := TPopupSlideForm(GetPopup);
end;

function TCustomSlideEdit.PopupValid: Boolean;
begin
  Result := Popup.Slide.Max > Popup.Slide.Min;
end;

function TCustomSlideEdit.CanDropDown: Boolean;
begin
  Result := inherited CanDropDown and ButtonDown and PopupValid;
end;

procedure TCustomSlideEdit.Loaded;
begin
  FChanging := True;
  InnerEdit.Text := DoFormat(Position);
  FChanging := False;
  inherited Loaded;
end;

procedure TCustomSlideEdit.PlacePopup;
var
  P: TPointI;
  Thumb, A: Float;
begin
  Thumb := Theme.MeasureThumbThin(toHorizontal).X;
  P := Mouse.CursorPos;
  { Place the popup so the thumb is under the mouse }
  A := (Popup.Slide.Position - Popup.Slide.Min) / (Popup.Slide.Max - Popup.Slide.Min) *
    (Popup.Slide.Width - Thumb) + Thumb / 2 + SlideMargin;
  Popup.SetBounds(P.X - Round(A), ClientToScreen(TPointI.Create(0, Height)).Y,
    SlidePopupWidth, SlidePopupHeight);
end;

procedure TCustomSlideEdit.DoButtonPress;
begin
  if not PopupValid then
    Exit;
  FJustPopped := True;
  DropDown;
  { Showing the popup may take the mouse capture, so take it back to keep
    receiving mouse moves while the button is held }
  MouseCapture := True;
end;

procedure TCustomSlideEdit.DoChange;
var
  S: string;
begin
  if FChanging or DroppedDown then
    Exit;
  S := Trim(InnerEdit.Text);
  if (S = '') or (S = '.') or (S = '-') then
    Exit;
  FChanging := True;
  try
    Position := StrToFloatDef(S, Position);
  finally
    FChanging := False;
  end;
end;

function TCustomSlideEdit.DoFormat(const Value: Double): string;
var
  I: Integer;
begin
  { Show up to two decimals without trailing zeros }
  Result := Format('%.2f', [Value]);
  I := Length(Result);
  while (I > 0) and (Result[I] = '0') do
    Dec(I);
  if (I > 0) and (Result[I] = DefaultFormatSettings.DecimalSeparator) then
    Dec(I);
  SetLength(Result, I);
  if Assigned(FOnFormat) then
    FOnFormat(Self, Result);
end;

procedure TCustomSlideEdit.DoValueChange;
begin
  if Assigned(FOnValueChange) then
    FOnValueChange(Self);
end;

procedure TCustomSlideEdit.SlideChange(Sender: TObject);
begin
  { Show the new value unless it came from the text being typed }
  if not FChanging then
  begin
    FChanging := True;
    try
      InnerEdit.Text := DoFormat(Position);
    finally
      FChanging := False;
    end;
  end;
  DoValueChange;
end;

procedure TCustomSlideEdit.DoEditChange;
begin
  inherited DoEditChange;
  DoChange;
end;

procedure TCustomSlideEdit.DoEditExit;
begin
  FChanging := True;
  try
    InnerEdit.Text := DoFormat(Position);
  finally
    FChanging := False;
  end;
end;

procedure TCustomSlideEdit.DoEditKeyDown(var Key: Word; Shift: TShiftState);
begin
  if Key = VK_UP then
  begin
    Position := Position + Step;
    InnerEdit.SelStart := Length(InnerEdit.Text);
    Key := 0;
  end
  else if Key = VK_DOWN then
  begin
    Position := Position - Step;
    InnerEdit.SelStart := Length(InnerEdit.Text);
    Key := 0;
  end;
end;

procedure TCustomSlideEdit.MouseMove(Shift: TShiftState; X, Y: Integer);
var
  P: TPointI;
  Thumb, R: Float;
begin
  inherited MouseMove(Shift, X, Y);
  if DroppedDown and PopupValid then
  begin
    if FJustPopped then
    begin
      FJustPopped := False;
      Exit;
    end;
    Thumb := Theme.MeasureThumbThin(toHorizontal).X;
    P := ClientToScreen(TPointI.Create(X, Y));
    P := Popup.Slide.ScreenToClient(P);
    R := (P.X - Thumb / 2) / (Popup.Slide.Width - Thumb) *
      (Popup.Slide.Max - Popup.Slide.Min) + Popup.Slide.Min;
    Popup.Slide.Position := R;
  end;
end;

procedure TCustomSlideEdit.MouseUp(Button: TMouseButton; Shift: TShiftState;
  X, Y: Integer);
begin
  inherited MouseUp(Button, Shift, X, Y);
  { The slide bar is only shown while the button is held }
  if Button = mbLeft then
    CloseUp;
end;

procedure TCustomSlideEdit.DrawButtonGlyph(const Rect: TRectI; Color: TColorB);
var
  X, Y: Float;
begin
  X := Rect.X + Rect.Width / 2;
  Y := Rect.Y + Rect.Height / 2;
  Surface.MoveTo(X - 1, Y - 4);
  Surface.LineTo(X - 5, Y);
  Surface.LineTo(X - 1, Y + 4);
  Surface.Path.Close;
  Surface.MoveTo(X + 1, Y - 4);
  Surface.LineTo(X + 5, Y);
  Surface.LineTo(X + 1, Y + 4);
  Surface.Path.Close;
  Surface.Fill(NewBrush(Color));
end;

function TCustomSlideEdit.GetMin: Double;
begin
  Result := Popup.Slide.Min;
end;

procedure TCustomSlideEdit.SetMin(const Value: Double);
begin
  Popup.Slide.Min := Value;
end;

function TCustomSlideEdit.GetMax: Double;
begin
  Result := Popup.Slide.Max;
end;

procedure TCustomSlideEdit.SetMax(const Value: Double);
begin
  Popup.Slide.Max := Value;
end;

function TCustomSlideEdit.GetPosition: Double;
begin
  Result := Popup.Slide.Position;
end;

procedure TCustomSlideEdit.SetPosition(const Value: Double);
begin
  Popup.Slide.Position := Value;
end;

function TCustomSlideEdit.GetStep: Double;
begin
  Result := Popup.Slide.Step;
end;

procedure TCustomSlideEdit.SetStep(const Value: Double);
begin
  Popup.Slide.Step := Value;
end;

function TCustomSlideEdit.GetOnDrawBackground: TDrawStateEvent;
begin
  Result := Popup.Slide.OnDrawBackground;
end;

procedure TCustomSlideEdit.SetOnDrawBackground(Value: TDrawStateEvent);
begin
  Popup.Slide.OnDrawBackground := Value;
end;

function TCustomSlideEdit.GetOnDrawThumb: TDrawStateEvent;
begin
  Result := Popup.Slide.OnDrawThumb;
end;

procedure TCustomSlideEdit.SetOnDrawThumb(Value: TDrawStateEvent);
begin
  Popup.Slide.OnDrawThumb := Value;
end;

{ TPopupListForm }

constructor TPopupListForm.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FList := TDrawTextList.Create(Self);
  FList.Items.Clear;
  FList.BorderStyle := bsNone;
  FList.HotTrack := True;
  FList.OnMouseUp := ListMouseUp;
  AlignFull(FList);
end;

procedure TPopupListForm.Accept;
begin
  if (FList.ItemIndex > -1) and Assigned(FOnAccept) then
    FOnAccept(Self);
end;

procedure TPopupListForm.ListMouseUp(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
var
  R: TRectI;
  I: Integer;
begin
  if Button <> mbLeft then
    Exit;
  { The mouse can be released outside of the list after dragging, which
    chooses nothing }
  R := FList.ClientRect;
  if not R.Contains(X, Y) then
    Exit;
  I := FList.ItemAtPos(TPointI.Create(X, Y), True);
  if I < 0 then
    Exit;
  FList.ItemIndex := I;
  Accept;
end;

procedure TPopupListForm.PopupKeyDown(var Key: Word; Shift: TShiftState);
var
  Page, I: Integer;
begin
  { Alt with the down arrow key closes the popup in the edit }
  if (FList.Items.Count = 0) or (ssAlt in Shift) then
    Exit;
  Page := FList.ClientHeight div FList.ItemHeight;
  if Page < 1 then
    Page := 1;
  I := FList.ItemIndex;
  case Key of
    VK_UP: Dec(I);
    VK_DOWN: Inc(I);
    VK_PRIOR: Dec(I, Page);
    VK_NEXT: Inc(I, Page);
    VK_HOME: I := 0;
    VK_END: I := FList.Items.Count - 1;
    VK_RETURN:
      begin
        Accept;
        Exit;
      end;
  else
    Exit;
  end;
  if I < 0 then
    I := 0;
  if I > FList.Items.Count - 1 then
    I := FList.Items.Count - 1;
  FList.ItemIndex := I;
  FList.ScrollToSelection;
  Key := 0;
end;

function ListPopupSize(List: TDrawTextList; Width, Count, DropDownCount: Integer): TPointI;
begin
  if Count > DropDownCount then
    Count := DropDownCount;
  if Count < 1 then
    Count := 1;
  { Room for the border of the popup on each side }
  Result := TPointI.Create(Width, Count * List.ItemHeight + 2);
end;

{ TCustomListEdit }

constructor TCustomListEdit.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FItems := TStringList.Create;
  FItemIndex := -1;
  FDropDownCount := 8;
end;

destructor TCustomListEdit.Destroy;
begin
  FItems.Free;
  inherited Destroy;
end;

function TCustomListEdit.CreatePopup: TPopupForm;
var
  P: TPopupListForm;
begin
  P := TPopupListForm.Create(Self);
  P.OnAccept := ListAccept;
  Result := P;
end;

function TCustomListEdit.GetListPopup: TPopupListForm;
begin
  Result := TPopupListForm(GetPopup);
end;

function TCustomListEdit.PopupSize: TPointI;
begin
  Result := ListPopupSize(Popup.List, Width, FItems.Count, FDropDownCount);
end;

procedure TCustomListEdit.PlacePopup;
begin
  inherited PlacePopup;
  { The list keeps its scroll position from the last time it was shown, so
    the selected item may be above or below what is visible }
  Popup.List.ScrollToSelection;
end;

procedure TCustomListEdit.DoDropDown;
begin
  inherited DoDropDown;
  Popup.List.Font := Font;
  Popup.List.Items := FItems;
  Popup.List.ItemIndex := FItemIndex;
end;

procedure TCustomListEdit.ListAccept(Sender: TObject);
begin
  ItemIndex := Popup.List.ItemIndex;
  CloseUp;
  FocusEdit;
  DoSelect;
end;

procedure TCustomListEdit.DoEditChange;
begin
  FItemIndex := FItems.IndexOf(Text);
  { Follow the text being typed in the list while it is shown }
  if DroppedDown then
    Popup.List.ItemIndex := FItemIndex;
  inherited DoEditChange;
end;

procedure TCustomListEdit.DoEditKeyDown(var Key: Word; Shift: TShiftState);
var
  I: Integer;
begin
  if FItems.Count = 0 then
    Exit;
  I := FItemIndex;
  if Key = VK_UP then
    Dec(I)
  else if Key = VK_DOWN then
    Inc(I)
  else
    Exit;
  Key := 0;
  if I < 0 then
    I := 0;
  if I > FItems.Count - 1 then
    I := FItems.Count - 1;
  if I = FItemIndex then
    Exit;
  ItemIndex := I;
  InnerEdit.SelectAll;
  DoSelect;
end;

procedure TCustomListEdit.DoSelect;
begin
  if Assigned(FOnSelect) then
    FOnSelect(Self);
end;

function TCustomListEdit.GetItems: TStrings;
begin
  Result := FItems;
end;

procedure TCustomListEdit.SetItems(Value: TStrings);
begin
  FItems.Assign(Value);
  FItemIndex := FItems.IndexOf(Text);
end;

procedure TCustomListEdit.SetItemIndex(Value: Integer);
begin
  if (Value < -1) or (Value >= FItems.Count) then
    Value := -1;
  if Value > -1 then
    Text := FItems[Value];
  { Set after the text, as changing the text finds the first matching item,
    and the item set may be a later duplicate }
  FItemIndex := Value;
end;

procedure TCustomListEdit.SetDropDownCount(Value: Integer);
begin
  if Value < 1 then
    Value := 1;
  FDropDownCount := Value;
end;

{ TPopupCheckListForm }

procedure TPopupCheckListForm.PopupKeyDown(var Key: Word; Shift: TShiftState);
begin
  if Key = VK_SPACE then
  begin
    Accept;
    Key := 0;
  end
  else if Key <> VK_RETURN then
    inherited PopupKeyDown(Key, Shift);
end;

{ TCustomCheckListEdit }

constructor TCustomCheckListEdit.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FItems := TStringList.Create;
  FItems.OnChange := ItemsChange;
  FDropDownCount := 8;
  ReadOnly := True;
end;

destructor TCustomCheckListEdit.Destroy;
begin
  FItems.Free;
  inherited Destroy;
end;

function TCustomCheckListEdit.CreatePopup: TPopupForm;
var
  P: TPopupCheckListForm;
begin
  P := TPopupCheckListForm.Create(Self);
  P.OnAccept := ListAccept;
  P.List.OnDrawItem := ListDrawItem;
  Result := P;
end;

function TCustomCheckListEdit.GetCheckPopup: TPopupCheckListForm;
begin
  Result := TPopupCheckListForm(GetPopup);
end;

function TCustomCheckListEdit.PopupSize: TPointI;
begin
  Result := ListPopupSize(Popup.List, Width, FItems.Count, FDropDownCount);
end;

procedure TCustomCheckListEdit.DoDropDown;
begin
  inherited DoDropDown;
  Popup.List.Font := Font;
  Popup.List.Items := FItems;
  if FItems.Count > 0 then
    Popup.List.ItemIndex := 0;
end;

procedure TCustomCheckListEdit.ListAccept(Sender: TObject);
var
  I: Integer;
begin
  I := Popup.List.ItemIndex;
  Checked[I] := not Checked[I];
  Popup.List.InvalidateItem(I);
  DoItemCheck(I);
end;

procedure TCustomCheckListEdit.ListDrawItem(Sender: TObject; Surface: ISurface;
  Index: Integer; Rect: TRectI; State: TDrawState);
const
  BoxSize = 13;
var
  List: TDrawTextList;
  B, R: TRectI;
  C: TColorB;
begin
  List := Sender as TDrawTextList;
  List.DrawRectState(Surface, Rect, State);
  { A check box at the left of the item }
  B := TRectI.Create(Rect.X + 4, Rect.Y + (Rect.Height - BoxSize) div 2,
    BoxSize, BoxSize);
  C := clWindowText;
  FillRectColor(Surface, B, clWindow);
  StrokeRectColor(Surface, B, C.Fade(0.6));
  if Checked[Index] then
  begin
    Surface.MoveTo(B.X + 3, B.Y + B.Height / 2);
    Surface.LineTo(B.X + B.Width * 0.42, B.Bottom - 3);
    Surface.LineTo(B.Right - 3, B.Y + 3);
    Surface.Stroke(NewPen(C, 2));
  end;
  R := Rect;
  R.Left := B.Right + 6;
  List.DrawText(Surface, FItems[Index], R, drLeft);
end;

procedure TCustomCheckListEdit.DoItemCheck(Index: Integer);
begin
  if Assigned(FOnItemCheck) then
    FOnItemCheck(Self, Index);
end;

procedure TCustomCheckListEdit.ItemsChange(Sender: TObject);
begin
  { Keep a check for each item, where new items are unchecked }
  FChecks.Length := FItems.Count;
  UpdateText;
end;

procedure TCustomCheckListEdit.UpdateText;
var
  S: string;
  I: Integer;
begin
  S := '';
  for I := 0 to FItems.Count - 1 do
    if FChecks[I] then
      if S = '' then
        S := FItems[I]
      else
        S := S + ', ' + FItems[I];
  Text := S;
end;

function TCustomCheckListEdit.GetItems: TStrings;
begin
  Result := FItems;
end;

procedure TCustomCheckListEdit.SetItems(Value: TStrings);
begin
  FItems.Assign(Value);
end;

function TCustomCheckListEdit.GetChecked(Index: Integer): Boolean;
begin
  Result := FChecks[Index];
end;

procedure TCustomCheckListEdit.SetChecked(Index: Integer; Value: Boolean);
begin
  if FChecks[Index] = Value then Exit;
  FChecks[Index] := Value;
  UpdateText;
end;

function TCustomCheckListEdit.GetCheckedCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FChecks.Length - 1 do
    if FChecks[I] then
      Inc(Result);
end;

procedure TCustomCheckListEdit.SetDropDownCount(Value: Integer);
begin
  if Value < 1 then
    Value := 1;
  FDropDownCount := Value;
end;

end.
