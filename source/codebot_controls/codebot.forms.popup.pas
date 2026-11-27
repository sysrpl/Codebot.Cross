(********************************************************)
(*                                                      *)
(*  Codebot Pascal Library                              *)
(*  http://cross.codebot.org                            *)
(*  Modified October 2026                               *)
(*                                                      *)
(********************************************************)

{ <include docs/codebot.forms.popup.txt> }
unit Codebot.Forms.Popup;

{$i ../codebot/codebot.inc}

interface

uses
  Classes, SysUtils, Controls, Graphics, Forms,
  LCLType, LCLIntf,
  Codebot.System,
  Codebot.Graphics,
  Codebot.Graphics.Types,
  Codebot.Input.MouseMonitor;

{ TPopupForm is a borderless form shown below a control, such as a drop down
  list. It is dismissed when the user clicks outside it. Key events of the
  owning form are routed to the popup while it is shown. }

type
  TPopupForm = class(TCustomForm)
  private
    FAssociate: TControl;
    FForm: TCustomForm;
    FKeyPreview: Boolean;
    FKeyDown: TKeyEvent;
    FKeyUp: TKeyEvent;
    FOnDismiss: TNotifyEvent;
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormKeyUp(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure MouseNotify(Kind: TMouseNotifyKind; Button: TMouseButton; X,
      Y: Integer);
  protected
    { Place a control inside the popup border and anchor it to every side }
    procedure AlignFull(Control: TControl);
    { Invoked for keys pressed while the popup is shown, before escape and
      return dismiss it. Set Key to zero to keep it from the owning form. }
    procedure PopupKeyDown(var Key: Word; Shift: TShiftState); virtual;
    { Draw the popup border }
    procedure Paint; override;
  public
    { Create a new popup form }
    constructor Create(AOwner: TComponent); override;
    { Dismiss the popup if it is shown and destroy it }
    destructor Destroy; override;
    { Show the popup below a control }
    procedure Popup(Associate: TControl);
    { Hide the popup and restore the key events of the owning form }
    procedure Dismiss;
    { Hide the window of a dismissed popup which the system has shown again.
      A modal form opened while the popup was the active window activates it
      again when it closes, and on gtk3 activating a window also shows it,
      while the popup still believes it is hidden. }
    procedure HideWindow;
    { OnDismiss is invoked after the popup is hidden for any reason }
    property OnDismiss: TNotifyEvent read FOnDismiss write FOnDismiss;
  end;

implementation

{ TPopupForm }

constructor TPopupForm.Create(AOwner: TComponent);
begin
  inherited CreateNew(AOwner);
  Visible := False;
  FormStyle := fsSystemStayOnTop;
  BorderStyle := bsNone;
  { Clicking a control inside the popup can give it the focus, so the popup
    must handle keys itself as well as through the owning form }
  KeyPreview := True;
  OnKeyDown := FormKeyDown;
end;

destructor TPopupForm.Destroy;
begin
  { A popup destroyed while it is shown must stop receiving mouse activity
    and give back the key events of the owning form, but its owner may be
    being destroyed too, so OnDismiss is not invoked }
  FOnDismiss := nil;
  Dismiss;
  inherited Destroy;
end;

procedure TPopupForm.AlignFull(Control: TControl);
var
  R: TRectI;
begin
  Control.Parent := Self;
  R := ClientRect;
  R.Inflate(-1, -1);
  Control.BoundsRect := R;
  Control.Anchors := [akLeft, akTop, akRight, akBottom];
end;

procedure TPopupForm.Popup(Associate: TControl);
var
  W: TWinControl;
  R: TRectI;
  P: TPointI;
begin
  if Visible then
    Exit;
  W := Associate.Parent;
  while W <> nil do
  begin
    if W is TCustomForm then
      FForm := W as TCustomForm;
    W := W.Parent;
  end;
  if FForm = nil then
    Exit;
  FAssociate := Associate;
  FKeyPreview := FForm.KeyPreview;
  FForm.KeyPreview := True;
  FKeyDown := FForm.OnKeyDown;
  FForm.OnKeyDown := FormKeyDown;
  FKeyUp := FForm.OnKeyUp;
  FForm.OnKeyUp := FormKeyUp;
  P := TPointI.Create;
  P := FAssociate.ClientToScreen(P);
  R := FAssociate.BoundsRect;
  R.Offset(-R.TopLeft);
  R.Offset(P);
  R.Offset(-1, R.Height);
  R.Height := 100;
  BoundsRect := R;
  W := FForm.ActiveControl;
  Visible := True;
  FForm.BringToFront;
  FForm.SetFocus;
  if W <> nil then
    W.SetFocus;
  MouseMonitor.Add(MouseNotify);
end;

procedure TPopupForm.MouseNotify(Kind: TMouseNotifyKind;
  Button: TMouseButton; X, Y: Integer);
var
  R: TRectI;
begin
  if Kind = nkButtonDown then
  begin
    R := BoundsRect;
    if not R.Contains(X, Y) then
      Dismiss;
  end;
end;

procedure TPopupForm.Dismiss;
begin
  if not Visible then
    Exit;
  MouseMonitor.Remove(MouseNotify);
  FForm.OnKeyDown := FKeyDown;
  FForm.OnKeyUp := FKeyUp;
  FForm.KeyPreview := FKeyPreview;
  FAssociate := nil;
  Mouse.Capture := 0;
  Visible := False;
  if Assigned(FOnDismiss) then
    FOnDismiss(Self);
end;

procedure TPopupForm.HideWindow;
begin
  if (not Visible) and HandleAllocated then
    ShowWindow(Handle, SW_HIDE);
end;

procedure TPopupForm.PopupKeyDown(var Key: Word; Shift: TShiftState);
begin
end;

procedure TPopupForm.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
var
  A: TControl;
  Refocus: Boolean;
begin
  { Give the popup the first chance to handle the key }
  PopupKeyDown(Key, Shift);
  A := FAssociate;
  { The popup has the focus when a control inside it was clicked }
  Refocus := Active;
  if (Key = VK_ESCAPE) or (Key = VK_RETURN) then
  begin
    { Keep escape and return from pressing the cancel or default button of
      the owning form }
    Key := 0;
    Dismiss;
    { Give the focus back to the associated control if the popup took it.
      Otherwise the focus is already inside the associated control, and
      setting it again would move it away from a child control. }
    if Refocus and (A is TWinControl) and TWinControl(A).CanFocus then
      TWinControl(A).SetFocus;
  end
  else if Key = VK_TAB then
    Dismiss;
end;

procedure TPopupForm.FormKeyUp(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  //TDrawListHack(FList).KeyUp(Key, Shift);
end;

procedure TPopupForm.Paint;
var
  S: ISurface;
begin
  S := NewSurface(Canvas);
  StrokeRectColor(S, ClientRect, CurrentColor.Darken(0.5));
end;

end.

