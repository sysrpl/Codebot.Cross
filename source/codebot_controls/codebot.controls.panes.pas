(********************************************************)
(*                                                      *)
(*  Codebot Pascal Library                              *)
(*  http://cross.codebot.org                            *)
(*  Modified October 2026                               *)
(*                                                      *)
(********************************************************)

{ <include docs/codebot.controls.panes.txt> }
unit Codebot.Controls.Panes;

{$i ../codebot/codebot.inc}

interface

uses
  Classes, SysUtils, Graphics, Controls, Forms, LCLType, LMessages,
  Codebot.System,
  Codebot.Graphics,
  Codebot.Graphics.Types,
  Codebot.Controls;

type
  TCustomPaneControl = class;

{ TPaneSheet is a page of a pane control which holds other controls. Only the
  active pane of a pane control is shown. A pane can be closed, which removes
  its tab without destroying it, and opened again later.
  See also
  <link Overview.Codebot.Controls.Panes.TPaneSheet, TPaneSheet members> }

  TPaneSheet = class(TCustomControl)
  private
    FPaneControl: TCustomPaneControl;
    FOpened: Boolean;
    FData: Pointer;
    FImageIndex: Integer;
    FOnClose: TCloseEvent;
    FOnCloseQuery: TCloseQueryEvent;
    procedure SetImageIndex(Value: Integer);
    procedure SetOpened(Value: Boolean);
    function GetPaneIndex: Integer;
    procedure SetPaneIndex(Value: Integer);
    function FocusFirst: Boolean;
  protected
    { Show the caption in the tab }
    procedure TextChanged; override;
    { Fill the pane with its color }
    procedure Paint; override;
  public
    { Create a new pane which is opened }
    constructor Create(AOwner: TComponent); override;
    { Show the tab of the pane and make it the active pane }
    procedure Open;
    { Ask OnCloseQuery if the pane can close, invoke OnClose, and remove the tab
      of the pane. The pane is freed if OnClose sets the action to caFree. }
    procedure Close;
    { The pane control which holds the pane }
    property PaneControl: TCustomPaneControl read FPaneControl;
    { The position of the pane among the panes of its pane control }
    property PaneIndex: Integer read GetPaneIndex write SetPaneIndex;
    { Data is a value for your own use }
    property Data: Pointer read FData write FData;
  published
    { The text shown in the tab }
    property Caption;
    { The index of an image in the Images of the pane control shown in the tab,
      or -1 for no image }
    property ImageIndex: Integer read FImageIndex write SetImageIndex default -1;
    { When false the pane has no tab and is not shown }
    property Opened: Boolean read FOpened write SetOpened default True;
    { OnClose is invoked when the pane is closed. Set the action to caNone to
      keep it open or to caFree to free it. }
    property OnClose: TCloseEvent read FOnClose write FOnClose;
    { OnCloseQuery is invoked before the pane is closed. Set CanClose to false
      to keep it open. }
    property OnCloseQuery: TCloseQueryEvent read FOnCloseQuery write FOnCloseQuery;
    property BorderSpacing;
    property ChildSizing;
    property Color;
    property Enabled;
    property Font;
    property ParentColor;
    property ParentFont;
    property ParentShowHint;
    property PopupMenu;
    property ShowHint;
    property OnContextPopup;
    property OnEnter;
    property OnExit;
    property OnMouseDown;
    property OnMouseMove;
    property OnMouseUp;
    property OnResize;
  end;

{ TPaneChangeEvent is invoked when the active pane changes }

  TPaneChangeEvent = procedure(Sender: TObject; OldPane, NewPane: TPaneSheet) of object;

{ TPaneButton is a button in the header of a pane control }

  TPaneButton = (
    { No button }
    pbNone,
    { Scroll the tabs to the left }
    pbLeftArrow,
    { Scroll the tabs to the right }
    pbRightArrow,
    { Close the active pane }
    pbClose);

{ TCustomPaneControl shows a header of tabs above the active pane, one tab for
  each opened pane. Buttons at the right of the header scroll the tabs when
  they do not fit, and close the active pane.

  Clicking a tab shows its pane, and control tab and control shift tab show the
  next and prior panes. Panes are added at design time from the context menu
  of the control, and at run time with AddPane.
  See also
  <link Overview.Codebot.Controls.Panes.TCustomPaneControl, TCustomPaneControl members> }

  TCustomPaneControl = class(TSurfaceCustomControl)
  private
    FPanes: TList;
    FActivePane: TPaneSheet;
    FBorderStyle: TBorderStyle;
    FImages: TImageStrip;
    FLeftIndex: Integer;
    FHotButton: TPaneButton;
    FDownButton: TPaneButton;
    FHotTab: TPaneSheet;
    FMeasure: IBitmap;
    FOnCloseClick: TNotifyEvent;
    FOnPaneChange: TPaneChangeEvent;
    procedure ImagesChanged(Sender: TObject);
    procedure SetActivePane(Value: TPaneSheet);
    procedure SetPaneBorderStyle(Value: TBorderStyle);
    procedure SetImages(Value: TImageStrip);
    procedure SetLeftIndex(Value: Integer);
    procedure SetHotButton(Value: TPaneButton);
    procedure SetHotTab(Value: TPaneSheet);
    function GetPane(Index: Integer): TPaneSheet;
    function GetPaneCount: Integer;
    function GetOpenedCount: Integer;
    function OpenedIndex(Pane: TPaneSheet): Integer;
    function BorderSize: Integer;
    function TabWidth(Pane: TPaneSheet): Integer;
    function TabLimit: Integer;
    function ButtonEnabled(Button: TPaneButton): Boolean;
    procedure MakeVisible(Pane: TPaneSheet);
    procedure ShowPane(Pane: TPaneSheet; Shown: Boolean);
    procedure Modified;
    procedure CMDesignHitTest(var Message: TCMDesignHitTest); message CM_DESIGNHITTEST;
  protected
    { Invoked when a button in the header is clicked }
    procedure ButtonClick(Button: TPaneButton); virtual;
    { Invoke OnPaneChange }
    procedure DoPaneChange(OldPane, NewPane: TPaneSheet); virtual;
    { The height of the header which holds the tabs and buttons }
    function HeaderHeight: Integer;
    { Return the bounds of a button in the header }
    function ButtonRect(Button: TPaneButton): TRectI;
    { Return the button at a point or pbNone }
    function ButtonFromPoint(X, Y: Integer): TPaneButton;
    { Return the bounds of the tab of a pane, which is empty when the pane is
      closed or scrolled out of the header }
    function TabRect(Pane: TPaneSheet): TRectI;
    { Return the pane whose tab is at a point or nil }
    function PaneFromPoint(X, Y: Integer): TPaneSheet;
    { Panes are placed below the header and inside the border }
    procedure AdjustClientRect(var ARect: TRect); override;
    { Only panes can be placed in a pane control }
    function ChildClassAllowed(ChildClass: TClass): Boolean; override;
    { Panes are written in the order of their tabs }
    procedure GetChildren(Proc: TGetChildProc; Root: TComponent); override;
    { Handle control tab pressed in a control inside a pane }
    function ChildKey(var Message: TLMKey): Boolean; override;
    procedure FontChanged(Sender: TObject); override;
    procedure KeyDown(var Key: Word; Shift: TShiftState); override;
    procedure Loaded; override;
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState;
      X, Y: Integer); override;
    procedure MouseMove(Shift: TShiftState; X, Y: Integer); override;
    procedure MouseUp(Button: TMouseButton; Shift: TShiftState;
      X, Y: Integer); override;
    procedure MouseLeave; override;
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    { Draw the header with its tabs and buttons, and the border }
    procedure Draw; override;
    { When bsSingle a line is drawn around the control }
    property BorderStyle: TBorderStyle read FBorderStyle write SetPaneBorderStyle default bsSingle;
    { An image strip holding the images shown in the tabs }
    property Images: TImageStrip read FImages write SetImages;
    { OnCloseClick is invoked when the close button is clicked and there is no
      active pane }
    property OnCloseClick: TNotifyEvent read FOnCloseClick write FOnCloseClick;
    { OnPaneChange is invoked when the active pane changes }
    property OnPaneChange: TPaneChangeEvent read FOnPaneChange write FOnPaneChange;
  public
    { Create a new pane control with no panes }
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    { Add a pane when it is placed in the pane control }
    procedure InsertControl(AControl: TControl; Index: Integer); override;
    { Remove a pane when it leaves the pane control }
    procedure RemoveControl(AControl: TControl); override;
    { Create a new pane in the pane control owned by the owner of the control }
    function AddPane(const Caption: string = ''): TPaneSheet;
    { Make the next opened pane the active pane, starting over at the first }
    procedure NextPane;
    { Make the prior opened pane the active pane, starting over at the last }
    procedure PriorPane;
    { The panes in the order of their tabs }
    property Panes[Index: Integer]: TPaneSheet read GetPane;
    { The number of panes, opened or closed }
    property PaneCount: Integer read GetPaneCount;
    { The pane which is shown }
    property ActivePane: TPaneSheet read FActivePane write SetActivePane;
    { The number of opened tabs scrolled out of the left of the header }
    property LeftIndex: Integer read FLeftIndex write SetLeftIndex;
  end;

{ TPaneControl publishes the properties of TCustomPaneControl }

  TPaneControl = class(TCustomPaneControl)
  published
    property ActivePane;
    property BorderStyle;
    property Images;
    property OnCloseClick;
    property OnPaneChange;
    property Align;
    property Anchors;
    property BorderSpacing;
    property Color;
    property Constraints;
    property Enabled;
    property Font;
    property ParentColor;
    property ParentFont;
    property ParentShowHint;
    property PopupMenu;
    property ShowHint;
    property TabOrder;
    property TabStop;
    property Visible;
    property OnContextPopup;
    property OnEnter;
    property OnExit;
    property OnResize;
  end;

{ TPaneDesignChange is invoked when the active pane of a pane control in the
  form designer changes }

  TPaneDesignChange = procedure(PaneControl: TCustomPaneControl;
    OldPane, NewPane: TPaneSheet);

var
  { PaneDesignChange is set by the design time package so the selection in
    the form designer can move off a pane which is hidden }
  PaneDesignChange: TPaneDesignChange;

implementation

{ TPaneSheet }

constructor TPaneSheet.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  { Without csNoDesignVisible the form designer shows panes which are not
    visible. The pane control removes it from the pane it shows. The flag
    csDesignFixedBounds keeps a pane from being moved or sized away from its
    pane control in the designer. }
  ControlStyle := ControlStyle + [csAcceptsControls, csNoDesignVisible,
    csDesignFixedBounds];
  { A pane is not shown until its pane control makes it the active pane }
  Visible := False;
  Align := alClient;
  Color := clBtnFace;
  FOpened := True;
  FImageIndex := -1;
end;

procedure TPaneSheet.Open;
begin
  Opened := True;
end;

procedure TPaneSheet.Close;
begin
  Opened := False;
end;

procedure TPaneSheet.TextChanged;
begin
  inherited TextChanged;
  if FPaneControl <> nil then
  begin
    FPaneControl.MakeVisible(FPaneControl.ActivePane);
    FPaneControl.Invalidate;
  end;
end;

{ SelectFirst is protected in TWinControl, so the pane control asks the pane
  to move the focus to its first control. It returns false when the pane has
  no control which can take the focus. }

function TPaneSheet.FocusFirst: Boolean;
var
  C: TWinControl;
begin
  C := FindNextControl(nil, True, True, False);
  if C = nil then
    C := FindNextControl(nil, True, False, False);
  Result := C <> nil;
  if Result then
    SelectFirst;
end;

procedure TPaneSheet.Paint;
begin
  { The color is resolved the same way as the active tab drawn by the pane
    control, so the two join }
  Canvas.Brush.Color := GetRGBColorResolvingParent;
  Canvas.FillRect(ClientRect);
  inherited Paint;
end;

procedure TPaneSheet.SetImageIndex(Value: Integer);
begin
  if Value < 0 then
    Value := -1;
  if FImageIndex = Value then Exit;
  FImageIndex := Value;
  if FPaneControl <> nil then
    FPaneControl.Invalidate;
end;

procedure TPaneSheet.SetOpened(Value: Boolean);
var
  CanClose: Boolean;
  Action: TCloseAction;
  P: TCustomPaneControl;
begin
  if FOpened = Value then Exit;
  P := FPaneControl;
  { While loading only the value is kept, and the pane control shows the
    opened panes when it is loaded }
  if csLoading in ComponentState then
  begin
    FOpened := Value;
    Exit;
  end;
  if Value then
  begin
    FOpened := True;
    if P <> nil then
    begin
      P.ActivePane := Self;
      P.Invalidate;
    end;
    Exit;
  end;
  CanClose := True;
  if Assigned(FOnCloseQuery) then
    FOnCloseQuery(Self, CanClose);
  if not CanClose then
    Exit;
  Action := caHide;
  if Assigned(FOnClose) then
    FOnClose(Self, Action);
  if Action = caNone then
    Exit;
  FOpened := False;
  if P <> nil then
  begin
    if P.ActivePane = Self then
    begin
      P.NextPane;
      { NextPane leaves this pane active when no other pane is opened }
      if P.ActivePane = Self then
        P.ActivePane := nil;
    end;
    P.LeftIndex := P.LeftIndex;
    P.Invalidate;
  end;
  { The pane is freed after the current event, as it may have been closed from
    one of its own event handlers }
  if Action = caFree then
    Application.ReleaseComponent(Self);
end;

function TPaneSheet.GetPaneIndex: Integer;
begin
  if FPaneControl <> nil then
    Result := FPaneControl.FPanes.IndexOf(Self)
  else
    Result := -1;
end;

procedure TPaneSheet.SetPaneIndex(Value: Integer);
var
  I: Integer;
begin
  if FPaneControl = nil then
    Exit;
  if Value < 0 then
    Value := 0;
  if Value > FPaneControl.FPanes.Count - 1 then
    Value := FPaneControl.FPanes.Count - 1;
  I := PaneIndex;
  if I = Value then Exit;
  FPaneControl.FPanes.Move(I, Value);
  FPaneControl.MakeVisible(FPaneControl.ActivePane);
  FPaneControl.Invalidate;
  FPaneControl.Modified;
end;

{ TCustomPaneControl }

const
  { The glyphs of the buttons are chevron left $F0141, chevron right $F0142,
    and close $F0156 from the Material Design Icons font encoded as utf8 }
  GlyphFont = 'Material Design Icons';
  GlyphLeft = #$F3#$B0#$85#$81;
  GlyphRight = #$F3#$B0#$85#$82;
  GlyphClose = #$F3#$B0#$85#$96;
  { The space before the first tab and between the tabs and the buttons }
  TabMargin = 4;
  { The space on each side of the text of a tab }
  TabPadding = 8;
  { The space between the image and the text of a tab }
  ImageGap = 4;
  { The color blended evenly with the color of the control behind the tabs }
  HeaderTint = TColor($B3DEF5);

constructor TCustomPaneControl.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  ControlStyle := ControlStyle + [csClickEvents, csOpaque];
  FPanes := TList.Create;
  FBorderStyle := bsSingle;
  Color := clBtnFace;
  Width := 300;
  Height := 200;
end;

destructor TCustomPaneControl.Destroy;
var
  I: Integer;
begin
  { The inherited destructor removes the panes without telling the pane
    control, so the panes are let go of first }
  for I := 0 to FPanes.Count - 1 do
    TPaneSheet(FPanes[I]).FPaneControl := nil;
  FActivePane := nil;
  FHotTab := nil;
  FreeAndNil(FPanes);
  Images := nil;
  inherited Destroy;
end;

function TCustomPaneControl.AddPane(const Caption: string = ''): TPaneSheet;
begin
  { A pane control with no owner owns its panes, so they are freed with it }
  if Owner <> nil then
    Result := TPaneSheet.Create(Owner)
  else
    Result := TPaneSheet.Create(Self);
  Result.Caption := Caption;
  Result.Parent := Self;
end;

procedure TCustomPaneControl.Modified;
var
  Form: TCustomForm;
begin
  if not (csDesigning in ComponentState) then
    Exit;
  Form := GetParentForm(Self);
  if (Form <> nil) and (Form.Designer <> nil) then
    Form.Designer.Modified;
end;

function TCustomPaneControl.GetPane(Index: Integer): TPaneSheet;
begin
  Result := TPaneSheet(FPanes[Index]);
end;

function TCustomPaneControl.GetPaneCount: Integer;
begin
  Result := FPanes.Count;
end;

function TCustomPaneControl.GetOpenedCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FPanes.Count - 1 do
    if Panes[I].Opened then
      Inc(Result);
end;

{ The position of a pane among the opened panes, or -1 if it is closed }

function TCustomPaneControl.OpenedIndex(Pane: TPaneSheet): Integer;
var
  I: Integer;
begin
  Result := -1;
  if (Pane = nil) or (not Pane.Opened) then
    Exit;
  for I := 0 to FPanes.Count - 1 do
    if Panes[I].Opened then
    begin
      Inc(Result);
      if Panes[I] = Pane then
        Exit;
    end;
  Result := -1;
end;

procedure TCustomPaneControl.NextPane;
var
  Start, I: Integer;
begin
  if FPanes.Count = 0 then
    Exit;
  Start := FPanes.IndexOf(FActivePane);
  for I := 1 to FPanes.Count do
    if Panes[(Start + I) mod FPanes.Count].Opened then
    begin
      ActivePane := Panes[(Start + I) mod FPanes.Count];
      Exit;
    end;
end;

procedure TCustomPaneControl.PriorPane;
var
  Start, I: Integer;
begin
  if FPanes.Count = 0 then
    Exit;
  Start := FPanes.IndexOf(FActivePane);
  if Start < 0 then
    Start := 0;
  for I := 1 to FPanes.Count do
    if Panes[(Start - I + FPanes.Count) mod FPanes.Count].Opened then
    begin
      ActivePane := Panes[(Start - I + FPanes.Count) mod FPanes.Count];
      Exit;
    end;
end;

function TCustomPaneControl.BorderSize: Integer;
begin
  if FBorderStyle = bsSingle then
    Result := 1
  else
    Result := 0;
end;

function TCustomPaneControl.HeaderHeight: Integer;
begin
  Result := TextHeight + 12;
  if (FImages <> nil) and (FImages.Size + 10 > Result) then
    Result := FImages.Size + 10;
end;

function TCustomPaneControl.TabWidth(Pane: TPaneSheet): Integer;
begin
  { Text is measured with a surface as it is drawn with one, and the canvas of
    the control measures it narrower. Surface is only valid in Draw, so a small
    bitmap is kept for measuring. }
  if FMeasure = nil then
    FMeasure := NewBitmap(1, 1);
  Result := Round(FMeasure.Surface.TextSize(NewFont(Font), Pane.Caption).X) + 1 +
    TabPadding * 2;
  if (FImages <> nil) and (Pane.ImageIndex > -1) then
    Inc(Result, FImages.Size + ImageGap);
end;

{ The right edge of the area where tabs are drawn, left of the buttons }

function TCustomPaneControl.TabLimit: Integer;
begin
  Result := ButtonRect(pbLeftArrow).Left - TabMargin;
end;

function TCustomPaneControl.ButtonRect(Button: TPaneButton): TRectI;
var
  S, X: Integer;
begin
  if Button = pbNone then
    Exit(TRectI.Create(0, 0, 0, 0));
  { The buttons are square and centered in the header from the right }
  S := HeaderHeight - 8;
  X := ClientWidth - BorderSize - 3 - S;
  case Button of
    pbRightArrow: Dec(X, S);
    pbLeftArrow: Dec(X, S * 2);
  end;
  Result := TRectI.Create(X, BorderSize + 4, S, S);
end;

function TCustomPaneControl.ButtonFromPoint(X, Y: Integer): TPaneButton;
var
  B: TPaneButton;
begin
  for B := pbLeftArrow to High(TPaneButton) do
    if ButtonRect(B).Contains(X, Y) then
      Exit(B);
  Result := pbNone;
end;

function TCustomPaneControl.ButtonEnabled(Button: TPaneButton): Boolean;
var
  Last: TPaneSheet;
  I: Integer;
begin
  Result := False;
  if not Enabled then
    Exit;
  case Button of
    pbLeftArrow:
      Result := FLeftIndex > 0;
    pbRightArrow:
      begin
        { Scroll right while the last tab does not fit }
        Last := nil;
        for I := FPanes.Count - 1 downto 0 do
          if Panes[I].Opened then
          begin
            Last := Panes[I];
            Break;
          end;
        Result := (Last <> nil) and (FLeftIndex < GetOpenedCount - 1) and
          (TabRect(Last).Right > TabLimit);
      end;
    pbClose:
      Result := (FActivePane <> nil) or Assigned(FOnCloseClick);
  end;
end;

function TCustomPaneControl.TabRect(Pane: TPaneSheet): TRectI;
var
  Index, X, I: Integer;
  P: TPaneSheet;
begin
  Result := TRectI.Create(0, 0, 0, 0);
  Index := OpenedIndex(Pane);
  if (Index < 0) or (Index < FLeftIndex) then
    Exit;
  X := BorderSize + TabMargin;
  Index := -1;
  for I := 0 to FPanes.Count - 1 do
  begin
    P := Panes[I];
    if not P.Opened then
      Continue;
    Inc(Index);
    if Index < FLeftIndex then
      Continue;
    if P = Pane then
    begin
      Result := TRectI.Create(X, BorderSize + 3, TabWidth(P), HeaderHeight - BorderSize - 3);
      Exit;
    end;
    Inc(X, TabWidth(P));
  end;
end;

function TCustomPaneControl.PaneFromPoint(X, Y: Integer): TPaneSheet;
var
  R: TRectI;
  I: Integer;
begin
  Result := nil;
  if X >= TabLimit then
    Exit;
  for I := 0 to FPanes.Count - 1 do
  begin
    R := TabRect(Panes[I]);
    if (not R.Empty) and R.Contains(X, Y) then
      Exit(Panes[I]);
  end;
end;

{ Scroll the tabs so the tab of a pane can be seen }

procedure TCustomPaneControl.MakeVisible(Pane: TPaneSheet);
var
  Index: Integer;
begin
  Index := OpenedIndex(Pane);
  if Index < 0 then
    Exit;
  if Index < FLeftIndex then
    LeftIndex := Index
  else
    while (FLeftIndex < Index) and (TabRect(Pane).Right > TabLimit) do
      LeftIndex := FLeftIndex + 1;
end;

{ The form designer finds no control with csNoDesignVisible, even a visible
  one, so only the shown pane is without it and controls can be dropped on it }

procedure TCustomPaneControl.ShowPane(Pane: TPaneSheet; Shown: Boolean);
begin
  if Shown then
    Pane.ControlStyle := Pane.ControlStyle - [csNoDesignVisible]
  else
    Pane.ControlStyle := Pane.ControlStyle + [csNoDesignVisible];
  Pane.Visible := Shown;
end;

procedure TCustomPaneControl.AdjustClientRect(var ARect: TRect);
var
  B: Integer;
begin
  inherited AdjustClientRect(ARect);
  B := BorderSize;
  Inc(ARect.Top, HeaderHeight);
  Inc(ARect.Left, B);
  Dec(ARect.Right, B);
  Dec(ARect.Bottom, B);
end;

function TCustomPaneControl.ChildClassAllowed(ChildClass: TClass): Boolean;
begin
  Result := (ChildClass <> nil) and ChildClass.InheritsFrom(TPaneSheet);
end;

procedure TCustomPaneControl.GetChildren(Proc: TGetChildProc; Root: TComponent);
var
  I: Integer;
begin
  for I := 0 to FPanes.Count - 1 do
    if Panes[I].Owner = Root then
      Proc(Panes[I]);
end;

procedure TCustomPaneControl.InsertControl(AControl: TControl; Index: Integer);
var
  P: TPaneSheet;
begin
  inherited InsertControl(AControl, Index);
  if not (AControl is TPaneSheet) then
    Exit;
  P := TPaneSheet(AControl);
  if FPanes.IndexOf(P) > -1 then
    Exit;
  P.FPaneControl := Self;
  FPanes.Add(P);
  { While loading the active pane is not yet known, so the panes are shown
    when the pane control is loaded }
  if csLoading in ComponentState then
    Exit;
  ShowPane(P, False);
  if (FActivePane = nil) and P.Opened then
    ActivePane := P;
  Invalidate;
end;

procedure TCustomPaneControl.RemoveControl(AControl: TControl);
var
  P: TPaneSheet;
  I: Integer;
begin
  if (AControl is TPaneSheet) and (FPanes <> nil) then
  begin
    P := TPaneSheet(AControl);
    I := FPanes.IndexOf(P);
    if I > -1 then
    begin
      { When the form is freed no other pane is shown }
      if (FActivePane = P) and (csDestroying in ComponentState) then
        FActivePane := nil
      else if FActivePane = P then
      begin
        NextPane;
        if FActivePane = P then
          ActivePane := nil;
      end;
      if FHotTab = P then
        FHotTab := nil;
      FPanes.Remove(P);
      P.FPaneControl := nil;
      LeftIndex := FLeftIndex;
      Invalidate;
    end;
  end;
  inherited RemoveControl(AControl);
end;

procedure TCustomPaneControl.Loaded;
var
  P: TPaneSheet;
  I: Integer;
begin
  inherited Loaded;
  P := FActivePane;
  if (P <> nil) and ((P.FPaneControl <> Self) or (not P.Opened)) then
    P := nil;
  if P = nil then
    for I := 0 to FPanes.Count - 1 do
      if Panes[I].Opened then
      begin
        P := Panes[I];
        Break;
      end;
  FActivePane := P;
  for I := 0 to FPanes.Count - 1 do
    ShowPane(Panes[I], Panes[I] = P);
  MakeVisible(P);
  Invalidate;
end;

procedure TCustomPaneControl.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited Notification(AComponent, Operation);
  if (Operation = opRemove) and (AComponent = FImages) then
    Images := nil;
end;

procedure TCustomPaneControl.ImagesChanged(Sender: TObject);
begin
  DoAdjustClientRectChange;
  ReAlign;
  Invalidate;
end;

procedure TCustomPaneControl.FontChanged(Sender: TObject);
begin
  inherited FontChanged(Sender);
  { The header follows the height of the font }
  DoAdjustClientRectChange;
  ReAlign;
  Invalidate;
end;

procedure TCustomPaneControl.DoPaneChange(OldPane, NewPane: TPaneSheet);
begin
  if Assigned(FOnPaneChange) then
    FOnPaneChange(Self, OldPane, NewPane);
end;

procedure TCustomPaneControl.SetActivePane(Value: TPaneSheet);
var
  Old: TPaneSheet;
  HadFocus: Boolean;
begin
  { A pane of another pane control is ignored }
  if (Value <> nil) and (Value.FPaneControl <> Self) and
    not (csLoading in ComponentState) then
    Exit;
  if FActivePane = Value then Exit;
  { The pane is kept until the pane control is loaded }
  if csLoading in ComponentState then
  begin
    FActivePane := Value;
    Exit;
  end;
  { A closed pane is opened when it is made the active pane }
  if (Value <> nil) and (not Value.Opened) then
    Value.FOpened := True;
  Old := FActivePane;
  HadFocus := (Screen.ActiveControl <> nil) and ContainsControl(Screen.ActiveControl);
  FActivePane := Value;
  if FActivePane <> nil then
    ShowPane(FActivePane, True);
  if Old <> nil then
    ShowPane(Old, False);
  { The focus moves to the new pane when it was inside the old one }
  { With no control to take it the focus moves to the pane control }
  if HadFocus then
    if not ((FActivePane <> nil) and FActivePane.CanFocus and
      FActivePane.FocusFirst) and CanFocus then
      SetFocus;
  MakeVisible(FActivePane);
  Invalidate;
  Modified;
  if (csDesigning in ComponentState) and Assigned(PaneDesignChange) then
    PaneDesignChange(Self, Old, FActivePane);
  DoPaneChange(Old, FActivePane);
end;

procedure TCustomPaneControl.SetPaneBorderStyle(Value: TBorderStyle);
begin
  if FBorderStyle = Value then Exit;
  FBorderStyle := Value;
  DoAdjustClientRectChange;
  ReAlign;
  Invalidate;
end;

procedure TCustomPaneControl.SetImages(Value: TImageStrip);
begin
  if FImages = Value then Exit;
  if FImages <> nil then
  begin
    FImages.RemoveFreeNotification(Self);
    FImages.OnChange.Remove(ImagesChanged);
  end;
  FImages := Value;
  if FImages <> nil then
  begin
    FImages.FreeNotification(Self);
    FImages.OnChange.Add(ImagesChanged);
  end;
  if not (csDestroying in ComponentState) then
    ImagesChanged(Self);
end;

procedure TCustomPaneControl.SetLeftIndex(Value: Integer);
var
  C: Integer;
begin
  C := GetOpenedCount;
  if Value > C - 1 then
    Value := C - 1;
  if Value < 0 then
    Value := 0;
  if FLeftIndex = Value then Exit;
  FLeftIndex := Value;
  Invalidate;
end;

procedure TCustomPaneControl.SetHotButton(Value: TPaneButton);
begin
  if FHotButton = Value then Exit;
  FHotButton := Value;
  Invalidate;
end;

procedure TCustomPaneControl.SetHotTab(Value: TPaneSheet);
begin
  if FHotTab = Value then Exit;
  FHotTab := Value;
  Invalidate;
end;

procedure TCustomPaneControl.ButtonClick(Button: TPaneButton);
begin
  case Button of
    pbLeftArrow:
      LeftIndex := FLeftIndex - 1;
    pbRightArrow:
      LeftIndex := FLeftIndex + 1;
    pbClose:
      if FActivePane <> nil then
        FActivePane.Close
      else if Assigned(FOnCloseClick) then
        FOnCloseClick(Self);
  end;
end;

procedure TCustomPaneControl.CMDesignHitTest(var Message: TCMDesignHitTest);
var
  B: TPaneButton;
begin
  { Let the tabs and the arrows be clicked in the form designer }
  B := ButtonFromPoint(Message.XPos, Message.YPos);
  Message.Result := Ord((B in [pbLeftArrow, pbRightArrow]) or
    (PaneFromPoint(Message.XPos, Message.YPos) <> nil));
end;

function TCustomPaneControl.ChildKey(var Message: TLMKey): Boolean;
var
  Shift: TShiftState;
begin
  Shift := KeyDataToShiftState(Message.KeyData);
  if (Message.CharCode = VK_TAB) and (ssCtrl in Shift) then
  begin
    if ssShift in Shift then
      PriorPane
    else
      NextPane;
    Exit(True);
  end;
  Result := inherited ChildKey(Message);
end;

procedure TCustomPaneControl.KeyDown(var Key: Word; Shift: TShiftState);
begin
  inherited KeyDown(Key, Shift);
  if (Key = VK_TAB) and (ssCtrl in Shift) then
  begin
    if ssShift in Shift then
      PriorPane
    else
      NextPane;
    Key := 0;
  end;
end;

procedure TCustomPaneControl.MouseDown(Button: TMouseButton; Shift: TShiftState;
  X, Y: Integer);
var
  B: TPaneButton;
  P: TPaneSheet;
begin
  inherited MouseDown(Button, Shift, X, Y);
  if Button <> mbLeft then
    Exit;
  B := ButtonFromPoint(X, Y);
  if B <> pbNone then
  begin
    if ButtonEnabled(B) then
    begin
      FDownButton := B;
      Invalidate;
    end;
    Exit;
  end;
  P := PaneFromPoint(X, Y);
  if P <> nil then
    ActivePane := P;
end;

procedure TCustomPaneControl.MouseMove(Shift: TShiftState; X, Y: Integer);
begin
  inherited MouseMove(Shift, X, Y);
  SetHotButton(ButtonFromPoint(X, Y));
  SetHotTab(PaneFromPoint(X, Y));
end;

procedure TCustomPaneControl.MouseUp(Button: TMouseButton; Shift: TShiftState;
  X, Y: Integer);
var
  B: TPaneButton;
begin
  inherited MouseUp(Button, Shift, X, Y);
  if Button <> mbLeft then
    Exit;
  B := FDownButton;
  FDownButton := pbNone;
  Invalidate;
  if (B <> pbNone) and (ButtonFromPoint(X, Y) = B) and ButtonEnabled(B) then
    ButtonClick(B);
end;

procedure TCustomPaneControl.MouseLeave;
begin
  inherited MouseLeave;
  SetHotButton(pbNone);
  SetHotTab(nil);
end;

procedure TCustomPaneControl.Draw;
const
  Glyphs: array[TPaneButton] of string = ('', GlyphLeft, GlyphRight, GlyphClose);
var
  Body, Back, Line, Tint: TColorB;
  R, T: TRectI;
  F, G: IFont;
  P: TPaneSheet;
  B: TPaneButton;
  State: TDrawState;
  M: TPoint;
  I: Integer;
begin
  { The hot tab and button are found from where the mouse is now. The mouse
    can move from the header into a pane, or a pane can be changed with the
    keyboard, without the pane control being told the mouse has left it. }
  FHotTab := nil;
  FHotButton := pbNone;
  if FindControlAtPosition(Mouse.CursorPos, True) = Self then
  begin
    M := ScreenToClient(Mouse.CursorPos);
    FHotTab := PaneFromPoint(M.X, M.Y);
    FHotButton := ButtonFromPoint(M.X, M.Y);
  end;
  Body := CurrentColor;
  if FActivePane <> nil then
    Body := FActivePane.GetRGBColorResolvingParent;
  Tint := HeaderTint;
  Back := CurrentColor.Blend(Tint, 0.5);
  Line := CurrentColor.Darken(0.25);
  { The header behind the tabs }
  R := ClientRect;
  FillRectColor(Surface, R, Body);
  R.Height := HeaderHeight;
  FillRectColor(Surface, R, Back);
  R.Top := R.Bottom - 1;
  R.Height := 1;
  FillRectColor(Surface, R, Line);
  { The tabs, clipped so they do not run under the buttons }
  Surface.Save;
  R := TRectI.Create(0, 0, TabLimit, HeaderHeight);
  Surface.Rectangle(R);
  Surface.Path.Clip;
  for I := 0 to FPanes.Count - 1 do
  begin
    P := Panes[I];
    T := TabRect(P);
    if T.Empty then
      Continue;
    if P = FActivePane then
    begin
      { The active tab joins the pane below it }
      FillRectColor(Surface, T, Body);
      Surface.MoveTo(T.Left + 0.5, T.Bottom);
      Surface.LineTo(T.Left + 0.5, T.Top + 0.5);
      Surface.LineTo(T.Right - 0.5, T.Top + 0.5);
      Surface.LineTo(T.Right - 0.5, T.Bottom);
      Surface.Stroke(NewPen(Line));
    end
    else if (P = FHotTab) and Enabled then
    begin
      { A hot tab stops above the line under the header }
      R := T;
      R.Height := R.Height - 1;
      FillRectColor(Surface, R, Back.Darken(0.06));
    end;
    T.Inflate(-TabPadding, 0);
    if (FImages <> nil) and (P.ImageIndex > -1) then
    begin
      if Enabled then
        State := []
      else
        State := [dsDisabled];
      FImages.Draw(Surface, P.ImageIndex, T.Left, T.Top + (T.Height - FImages.Size) div 2, State);
      T.Left := T.Left + FImages.Size + ImageGap;
    end;
    { The text of a tab which is not active is black, except while hot }
    F := NewFont(Font);
    if not Enabled then
      F.Color := clGrayText
    else if (P <> FActivePane) and (P <> FHotTab) then
      F.Color := clBlack;
    Surface.TextOut(F, P.Caption, T, drLeft);
  end;
  Surface.Restore;
  { The buttons, framed while hot and pressed while held down }
  for B := pbLeftArrow to High(TPaneButton) do
  begin
    R := ButtonRect(B);
    G := NewFont(Font);
    G.Name := GlyphFont;
    if not ButtonEnabled(B) then
      G.Color := clGrayText
    else
    begin
      { The glyph of a button is black, except while hot }
      if B <> FHotButton then
        G.Color := clBlack;
      State := [];
      if B = FHotButton then
        Include(State, dsHot);
      if (B = FDownButton) and (B = FHotButton) then
        Include(State, dsPressed);
      if State <> [] then
      begin
        Theme.Select(State);
        Theme.DrawButtonThin(R);
      end;
    end;
    Surface.TextOut(G, Glyphs[B], R, drCenter);
  end;
  { The border around the control }
  if FBorderStyle = bsSingle then
    StrokeRectColor(Surface, ClientRect, Line);
end;

initialization
  { Panes are found by class name when a form is loaded }
  RegisterClass(TPaneSheet);
end.
