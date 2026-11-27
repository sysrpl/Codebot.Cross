(********************************************************)
(*                                                      *)
(*  Codebot Pascal Library                              *)
(*  http://cross.codebot.org                            *)
(*  Modified October 2026                               *)
(*                                                      *)
(********************************************************)

unit Codebot.WordEdit.Dialogs;

{$i wordedit.inc}

interface

uses
  Classes, SysUtils, Graphics, Controls, StdCtrls, ExtCtrls, Spin, Forms,
  Codebot.Graphics.Types,
  Codebot.WordEdit.Controls;

{ TWordEditFindDialog finds and replaces text in a word editor. It is built
  in code and stays open beside the form of the editor while the user works
  in the document. The matches are highlighted in the editor until the
  dialog closes.

  Each editor creates its own dialog the first time ShowFindDialog is
  called, and owns it. }

type
  TWordEditFindDialog = class(TForm)
  private
    FEditor: TCustomWordEdit;
    FReplace: Boolean;
    FSearched: Boolean;
    FFindLabel: TLabel;
    FFindEdit: TEdit;
    FReplaceLabel: TLabel;
    FReplaceEdit: TEdit;
    FMatchCase: TCheckBox;
    FWholeWord: TCheckBox;
    FStatus: TLabel;
    FFindNextButton: TButton;
    FFindPreviousButton: TButton;
    FReplaceButton: TButton;
    FReplaceAllButton: TButton;
    FCloseButton: TButton;
    function AddButton(const Caption: string; Click: TNotifyEvent): TButton;
    procedure Arrange;
    function Options: TWordEditSearchOptions;
    function DoFind: Boolean;
    procedure UpdateStatus;
    procedure SearchChange(Sender: TObject);
    procedure FindNextClick(Sender: TObject);
    procedure FindPreviousClick(Sender: TObject);
    procedure ReplaceClick(Sender: TObject);
    procedure ReplaceAllClick(Sender: TObject);
    procedure CloseClick(Sender: TObject);
  protected
    procedure DoClose(var CloseAction: TCloseAction); override;
  public
    constructor Create(AOwner: TComponent); override;
    { Show the dialog for finding, or for replacing when Replace is true.
      Text, when it is not empty, becomes the text to find. }
    procedure Execute(Replace: Boolean; const Text: string = '');
    { The editor the dialog searches, which is its owner }
    property Editor: TCustomWordEdit read FEditor;
  end;

{ TWordEditImageDialog inserts an image, or changes the selected one. It
  shows a preview, browses for the image file with the open dialog of the
  system, and sets the description, size, and placement of the image. The
  image is stored in the document as a data uri.

  The open dialog of the system is never shown on top of this dialog. On
  GTK a modal system dialog shown over a modal form can leave the form
  hidden while it is still modal, which stops the whole program. Inserting
  an image shows the open dialog first, and Browse closes this dialog,
  shows the open dialog, and shows this dialog again.

  Each editor creates its own dialog the first time it is needed, and owns
  it. }

  TWordEditImageDialog = class(TForm)
  private
    FEditor: TCustomWordEdit;
    FSource: string;
    FNaturalWidth: Integer;
    FNaturalHeight: Integer;
    FUpdating: Boolean;
    FPreviewFrame: TPanel;
    FPreview: TImage;
    FFileLabel: TLabel;
    FFileName: TLabel;
    FBrowseButton: TButton;
    FDescriptionLabel: TLabel;
    FDescription: TEdit;
    FWidthLabel: TLabel;
    FWidth: TSpinEdit;
    FHeightLabel: TLabel;
    FHeight: TSpinEdit;
    FKeepProportions: TCheckBox;
    FOriginalSizeButton: TButton;
    FPlacementLabel: TLabel;
    FPlacement: TComboBox;
    FMarginLabel: TLabel;
    FMarginNames: array[0..3] of TLabel;
    FMargins: array[0..3] of TSpinEdit;
    FOkButton: TButton;
    FCancelButton: TButton;
    function AddLabel(const Caption: string): TLabel;
    procedure Arrange;
    function LoadPreview: Boolean;
    procedure UpdateState;
    function Browse: Boolean;
    procedure OriginalSizeClick(Sender: TObject);
    procedure PlacementChange(Sender: TObject);
    procedure WidthChange(Sender: TObject);
    procedure HeightChange(Sender: TObject);
  public
    constructor Create(AOwner: TComponent); override;
    { Show the dialog for Image, which has an empty Source for a new image.
      The result is false when the user cancelled. }
    function Execute(var Image: TWordEditImage): Boolean;
    { The editor the dialog belongs to, which is its owner }
    property Editor: TCustomWordEdit read FEditor;
  end;

{ TWordEditFontDialog sets the font of the selection in a word editor. It
  lists the fonts installed on the system, each drawn in itself, with the
  style and size beside them, then the effects, spacing, and colors of the
  text, and a preview of the text with all of them.

  Each editor creates its own dialog the first time it is needed, and owns
  it. }

  TWordEditFontDialog = class(TForm)
  private
    FEditor: TCustomWordEdit;
    FSample: string;
    FUpdating: Boolean;
    FColor: TColorB;
    FBackground: TColorB;
    FFamilyLabel: TLabel;
    FFamilyEdit: TEdit;
    FFamilyList: TListBox;
    FStyleLabel: TLabel;
    FStyleList: TListBox;
    FSizeLabel: TLabel;
    FSizeEdit: TEdit;
    FSizeList: TListBox;
    FEffectsLabel: TLabel;
    FUnderline: TCheckBox;
    FStrikethrough: TCheckBox;
    FSmallCaps: TCheckBox;
    FAllCaps: TCheckBox;
    FPositionLabel: TLabel;
    FPosition: TComboBox;
    FSpacingLabel: TLabel;
    FSpacing: TFloatSpinEdit;
    FColorLabel: TLabel;
    FColorSwatch: TPanel;
    FColorButton: TButton;
    FColorAutoButton: TButton;
    FBackgroundLabel: TLabel;
    FBackgroundSwatch: TPanel;
    FBackgroundButton: TButton;
    FBackgroundNoneButton: TButton;
    FPreviewLabel: TLabel;
    FPreviewFrame: TPanel;
    FPreview: TPaintBox;
    FOkButton: TButton;
    FCancelButton: TButton;
    function AddLabel(const Caption: string): TLabel;
    function AddButton(const Caption: string; Click: TNotifyEvent): TButton;
    function AddCheckBox(const Caption: string): TCheckBox;
    function AddSwatch: TPanel;
    procedure Arrange;
    function Size: Double;
    procedure UpdateSwatch(Swatch: TPanel; const Value: TColorB; const Empty: string);
    procedure Changed(Sender: TObject);
    procedure FamilyEditChange(Sender: TObject);
    procedure FamilyListClick(Sender: TObject);
    procedure FamilyListDrawItem(Control: TWinControl; Index: Integer;
      ARect: TRect; State: TOwnerDrawState);
    procedure SizeEditChange(Sender: TObject);
    procedure SizeListClick(Sender: TObject);
    procedure ColorClick(Sender: TObject);
    procedure ColorAutoClick(Sender: TObject);
    procedure BackgroundClick(Sender: TObject);
    procedure BackgroundNoneClick(Sender: TObject);
    procedure PreviewPaint(Sender: TObject);
  public
    constructor Create(AOwner: TComponent); override;
    { Show the dialog for Font, previewing it with Sample, or with some
      letters when Sample is empty. The result is false when the user
      cancelled. }
    function Execute(var Font: TWordEditFont; const Sample: string = ''): Boolean;
    { The editor the dialog belongs to, which is its owner }
    property Editor: TCustomWordEdit read FEditor;
  end;

implementation

uses
  Math, LCLType, LCLIntf, LazUTF8,
  Codebot.System,
  Codebot.Text,
  Codebot.Forms.ColorDialog;

const
  { Sizes at 96 pixels per inch }
  Margin = 8;
  LabelWidth = 96;
  EditWidth = 240;
  ButtonWidth = 112;
  ButtonHeight = 28;
  RowHeight = 32;

constructor TWordEditFindDialog.Create(AOwner: TComponent);
begin
  { The dialog has no form file, so it is created with CreateNew }
  inherited CreateNew(AOwner);
  if AOwner is TCustomWordEdit then
    FEditor := TCustomWordEdit(AOwner);
  BorderStyle := bsDialog;
  BorderIcons := [biSystemMenu];
  Position := poOwnerFormCenter;
  ShowInTaskBar := stNever;
  FFindLabel := TLabel.Create(Self);
  FFindLabel.Caption := 'Find:';
  FFindLabel.Parent := Self;
  FFindEdit := TEdit.Create(Self);
  FFindEdit.OnChange := SearchChange;
  FFindEdit.Parent := Self;
  FFindLabel.FocusControl := FFindEdit;
  FReplaceLabel := TLabel.Create(Self);
  FReplaceLabel.Caption := 'Replace with:';
  FReplaceLabel.Parent := Self;
  FReplaceEdit := TEdit.Create(Self);
  FReplaceEdit.Parent := Self;
  FReplaceLabel.FocusControl := FReplaceEdit;
  FMatchCase := TCheckBox.Create(Self);
  FMatchCase.Caption := 'Match case';
  FMatchCase.OnChange := SearchChange;
  FMatchCase.Parent := Self;
  FWholeWord := TCheckBox.Create(Self);
  FWholeWord.Caption := 'Whole words';
  FWholeWord.OnChange := SearchChange;
  FWholeWord.Parent := Self;
  FStatus := TLabel.Create(Self);
  FStatus.Parent := Self;
  FFindNextButton := AddButton('Find next', FindNextClick);
  FFindNextButton.Default := True;
  FFindPreviousButton := AddButton('Find previous', FindPreviousClick);
  FReplaceButton := AddButton('Replace', ReplaceClick);
  FReplaceAllButton := AddButton('Replace all', ReplaceAllClick);
  FCloseButton := AddButton('Close', CloseClick);
  FCloseButton.Cancel := True;
end;

function TWordEditFindDialog.AddButton(const Caption: string; Click: TNotifyEvent): TButton;
begin
  Result := TButton.Create(Self);
  Result.Caption := Caption;
  Result.OnClick := Click;
  Result.Parent := Self;
end;

{ The edits and options are on the left and the buttons on the right. The
  replace row and buttons are shown only when replacing. }

procedure TWordEditFindDialog.Arrange;
var
  M, L, E, B, H, R, X, Y: Integer;

  procedure PlaceRow(Lbl: TLabel; Edit: TEdit);
  begin
    Edit.SetBounds(M + L, Y, E, Edit.Height);
    Lbl.SetBounds(M, Y + (Edit.Height - Lbl.Height) div 2, L, Lbl.Height);
    Inc(Y, R);
  end;

  procedure PlaceButton(Button: TButton);
  begin
    Button.SetBounds(X, Y, B, H);
    Inc(Y, H + M div 2);
  end;

begin
  M := Scale96ToForm(Margin);
  L := Scale96ToForm(LabelWidth);
  E := Scale96ToForm(EditWidth);
  B := Scale96ToForm(ButtonWidth);
  H := Scale96ToForm(ButtonHeight);
  R := Scale96ToForm(RowHeight);
  FReplaceLabel.Visible := FReplace;
  FReplaceEdit.Visible := FReplace;
  FReplaceButton.Visible := FReplace;
  FReplaceAllButton.Visible := FReplace;
  Y := M;
  PlaceRow(FFindLabel, FFindEdit);
  if FReplace then
    PlaceRow(FReplaceLabel, FReplaceEdit);
  FMatchCase.SetBounds(M + L, Y, E div 2, FMatchCase.Height);
  FWholeWord.SetBounds(M + L + E div 2, Y, E div 2, FWholeWord.Height);
  Inc(Y, R);
  FStatus.SetBounds(M + L, Y, E, FStatus.Height);
  X := M + L + E + M;
  Y := M;
  PlaceButton(FFindNextButton);
  PlaceButton(FFindPreviousButton);
  if FReplace then
  begin
    PlaceButton(FReplaceButton);
    PlaceButton(FReplaceAllButton);
  end;
  PlaceButton(FCloseButton);
  ClientWidth := X + B + M;
  ClientHeight := Max(Y + M div 2, FStatus.Top + FStatus.Height + M);
end;

function TWordEditFindDialog.Options: TWordEditSearchOptions;
begin
  Result := [];
  if FMatchCase.Checked then
    Include(Result, soMatchCase);
  if FWholeWord.Checked then
    Include(Result, soWholeWord);
end;

procedure TWordEditFindDialog.Execute(Replace: Boolean; const Text: string = '');
begin
  FReplace := Replace;
  if FReplace then
    Caption := 'Replace'
  else
    Caption := 'Find';
  if Text <> '' then
    FFindEdit.Text := Text;
  Arrange;
  if (FEditor <> nil) and (PopupParent = nil) then
  begin
    PopupMode := pmExplicit;
    PopupParent := GetParentForm(FEditor);
  end;
  Show;
  FFindEdit.SetFocus;
  FFindEdit.SelectAll;
end;

{ A new search starts when the text or the options change }

procedure TWordEditFindDialog.SearchChange(Sender: TObject);
begin
  FSearched := False;
  FStatus.Caption := '';
end;

function TWordEditFindDialog.DoFind: Boolean;
begin
  Result := False;
  if (FEditor = nil) or (FFindEdit.Text = '') then
    Exit;
  FEditor.Find(FFindEdit.Text, Options);
  FSearched := True;
  UpdateStatus;
  Result := FEditor.SearchCount > 0;
end;

procedure TWordEditFindDialog.UpdateStatus;
begin
  if FEditor = nil then
    FStatus.Caption := ''
  else if FEditor.SearchCount = 0 then
    FStatus.Caption := 'No matches'
  else
    FStatus.Caption := Format('%d of %d', [FEditor.SearchIndex, FEditor.SearchCount]);
end;

procedure TWordEditFindDialog.FindNextClick(Sender: TObject);
begin
  if not FSearched then
    DoFind
  else if FEditor.FindNext then
    UpdateStatus;
end;

procedure TWordEditFindDialog.FindPreviousClick(Sender: TObject);
begin
  { A new search selects the first match, so the previous one is the last }
  if (FSearched or DoFind) and FEditor.FindPrevious then
    UpdateStatus;
end;

{ The first press finds and selects a match, so the user sees what will be
  replaced. Each press after that replaces the selected match and selects
  the next one. }

procedure TWordEditFindDialog.ReplaceClick(Sender: TObject);
begin
  if not FSearched then
    DoFind
  else
  begin
    FEditor.Replace(FReplaceEdit.Text);
    UpdateStatus;
  end;
end;

procedure TWordEditFindDialog.ReplaceAllClick(Sender: TObject);
var
  Count: Integer;
begin
  if (FEditor = nil) or (FFindEdit.Text = '') then
    Exit;
  Count := FEditor.ReplaceAll(FFindEdit.Text, FReplaceEdit.Text, Options);
  FSearched := False;
  if Count = 0 then
    FStatus.Caption := 'No matches'
  else if Count = 1 then
    FStatus.Caption := 'Replaced 1 match'
  else
    FStatus.Caption := Format('Replaced %d matches', [Count]);
end;

procedure TWordEditFindDialog.CloseClick(Sender: TObject);
begin
  Close;
end;

{ Closing hides the dialog, removes the highlights, and returns to the
  editor with the last match selected }

procedure TWordEditFindDialog.DoClose(var CloseAction: TCloseAction);
begin
  inherited DoClose(CloseAction);
  CloseAction := caHide;
  FSearched := False;
  FStatus.Caption := '';
  if (FEditor <> nil) and not (csDestroying in FEditor.ComponentState) then
  begin
    FEditor.EndSearch;
    if FEditor.CanFocus then
      FEditor.SetFocus;
  end;
end;

{ TWordEditImageDialog }

const
  { Sizes at 96 pixels per inch }
  PreviewSize = 200;
  FieldWidth = 260;
  SpinWidth = 80;
  ImageLabelWidth = 88;
  MaxImageSize = 10000;
  PlacementNames: array[TWordEditImageAlign] of string = (
    'In line with text', 'Left, with text wrapping', 'Centered',
    'Right, with text wrapping');
  { The margins are in the order top, right, bottom, left, like css }
  MarginNames: array[0..3] of string = ('Top', 'Right', 'Bottom', 'Left');
  MarginWidth = 59;
  MaxMargin = 1000;
  { The margins each placement starts with, in pixels }
  DefaultMargins: array[TWordEditImageAlign, 0..3] of Integer = (
    (0, 0, 0, 0), (0, 16, 8, 0), (8, 0, 8, 0), (0, 0, 8, 16));

constructor TWordEditImageDialog.Create(AOwner: TComponent);
var
  A: TWordEditImageAlign;
  I: Integer;
begin
  { The dialog has no form file, so it is created with CreateNew }
  inherited CreateNew(AOwner);
  if AOwner is TCustomWordEdit then
    FEditor := TCustomWordEdit(AOwner);
  BorderStyle := bsDialog;
  Position := poOwnerFormCenter;
  ShowInTaskBar := stNever;
  FPreviewFrame := TPanel.Create(Self);
  FPreviewFrame.BevelOuter := bvLowered;
  FPreviewFrame.Color := clWindow;
  FPreviewFrame.Caption := '';
  FPreviewFrame.Parent := Self;
  FPreview := TImage.Create(Self);
  FPreview.Align := alClient;
  FPreview.Center := True;
  FPreview.Proportional := True;
  FPreview.Stretch := True;
  FPreview.Parent := FPreviewFrame;
  FFileLabel := AddLabel('Image:');
  FFileName := AddLabel('');
  FBrowseButton := TButton.Create(Self);
  FBrowseButton.Caption := 'Browse...';
  FBrowseButton.ModalResult := mrRetry;
  FBrowseButton.Parent := Self;
  FDescriptionLabel := AddLabel('Description:');
  FDescription := TEdit.Create(Self);
  FDescription.Parent := Self;
  FDescriptionLabel.FocusControl := FDescription;
  FWidthLabel := AddLabel('Width:');
  FWidth := TSpinEdit.Create(Self);
  FWidth.MaxValue := MaxImageSize;
  FWidth.OnChange := WidthChange;
  FWidth.Parent := Self;
  FWidthLabel.FocusControl := FWidth;
  FHeightLabel := AddLabel('Height:');
  FHeight := TSpinEdit.Create(Self);
  FHeight.MaxValue := MaxImageSize;
  FHeight.OnChange := HeightChange;
  FHeight.Parent := Self;
  FHeightLabel.FocusControl := FHeight;
  FKeepProportions := TCheckBox.Create(Self);
  FKeepProportions.Caption := 'Keep proportions';
  FKeepProportions.Checked := True;
  FKeepProportions.Parent := Self;
  FOriginalSizeButton := TButton.Create(Self);
  FOriginalSizeButton.Caption := 'Original size';
  FOriginalSizeButton.OnClick := OriginalSizeClick;
  FOriginalSizeButton.Parent := Self;
  FPlacementLabel := AddLabel('Placement:');
  FPlacement := TComboBox.Create(Self);
  FPlacement.Style := csDropDownList;
  for A := Low(PlacementNames) to High(PlacementNames) do
    FPlacement.Items.Add(PlacementNames[A]);
  FPlacement.OnChange := PlacementChange;
  FPlacement.Parent := Self;
  FPlacementLabel.FocusControl := FPlacement;
  FMarginLabel := AddLabel('Margins:');
  for I := Low(FMargins) to High(FMargins) do
  begin
    FMarginNames[I] := AddLabel(MarginNames[I]);
    FMargins[I] := TSpinEdit.Create(Self);
    FMargins[I].MaxValue := MaxMargin;
    FMargins[I].Parent := Self;
    FMarginNames[I].FocusControl := FMargins[I];
  end;
  FMarginLabel.FocusControl := FMargins[0];
  FOkButton := TButton.Create(Self);
  FOkButton.Caption := 'OK';
  FOkButton.Default := True;
  FOkButton.ModalResult := mrOk;
  FOkButton.Parent := Self;
  FCancelButton := TButton.Create(Self);
  FCancelButton.Caption := 'Cancel';
  FCancelButton.Cancel := True;
  FCancelButton.ModalResult := mrCancel;
  FCancelButton.Parent := Self;
end;

function TWordEditImageDialog.AddLabel(const Caption: string): TLabel;
begin
  Result := TLabel.Create(Self);
  Result.Caption := Caption;
  Result.Parent := Self;
end;

{ The preview is on the left and the fields on the right, with the buttons
  along the bottom }

procedure TWordEditImageDialog.Arrange;
var
  M, P, L, F, S, B, H, X, Y, G, I: Integer;

  procedure PlaceLabel(Lbl: TLabel; Control: TControl);
  begin
    Lbl.SetBounds(X, Control.Top + (Control.Height - Lbl.Height) div 2, L, Lbl.Height);
  end;

begin
  M := Scale96ToForm(Margin);
  P := Scale96ToForm(PreviewSize);
  L := Scale96ToForm(ImageLabelWidth);
  F := Scale96ToForm(FieldWidth);
  S := Scale96ToForm(SpinWidth);
  B := Scale96ToForm(ButtonWidth);
  H := Scale96ToForm(ButtonHeight);
  FPreviewFrame.SetBounds(M, M, P, P);
  X := M + P + M;
  Y := M;
  FBrowseButton.SetBounds(X + L + F - B, Y, B, H);
  FFileName.SetBounds(X + L, Y + (H - FFileName.Height) div 2, F - B - M, FFileName.Height);
  FFileLabel.SetBounds(X, FFileName.Top, L, FFileLabel.Height);
  Inc(Y, H + M);
  FDescription.SetBounds(X + L, Y, F, FDescription.Height);
  PlaceLabel(FDescriptionLabel, FDescription);
  Inc(Y, FDescription.Height + M);
  FWidth.SetBounds(X + L, Y, S, FWidth.Height);
  PlaceLabel(FWidthLabel, FWidth);
  Inc(Y, FWidth.Height + M);
  FHeight.SetBounds(X + L, Y, S, FHeight.Height);
  PlaceLabel(FHeightLabel, FHeight);
  Inc(Y, FHeight.Height + M);
  FKeepProportions.SetBounds(X + L, Y, F div 2, FKeepProportions.Height);
  FOriginalSizeButton.SetBounds(X + L + F - B, Y + (FKeepProportions.Height - H) div 2, B, H);
  Inc(Y, Max(FKeepProportions.Height, H) + M);
  FPlacement.SetBounds(X + L, Y, F, FPlacement.Height);
  PlaceLabel(FPlacementLabel, FPlacement);
  Inc(Y, FPlacement.Height + M);
  { The names of the margins are above their edits }
  G := Scale96ToForm(MarginWidth);
  for I := Low(FMargins) to High(FMargins) do
    FMarginNames[I].SetBounds(X + L + I * (G + M div 2), Y, G, FMarginNames[I].Height);
  Inc(Y, FMarginNames[0].Height + M div 2);
  for I := Low(FMargins) to High(FMargins) do
    FMargins[I].SetBounds(X + L + I * (G + M div 2), Y, G, FMargins[I].Height);
  PlaceLabel(FMarginLabel, FMargins[0]);
  Inc(Y, FMargins[0].Height + M);
  Y := Max(Y, M + P + M);
  ClientWidth := X + L + F + M;
  FCancelButton.SetBounds(ClientWidth - M - B, Y, B, H);
  FOkButton.SetBounds(FCancelButton.Left - M - B, Y, B, H);
  ClientHeight := Y + H + M;
end;

{ Only images stored in the document as data uris can be shown }

function TWordEditImageDialog.LoadPreview: Boolean;
var
  Data: string;
  I: Integer;
  Stream: TStringStream;
begin
  Result := False;
  FPreview.Picture.Clear;
  FNaturalWidth := 0;
  FNaturalHeight := 0;
  I := Pos(';base64,', FSource);
  if (I < 1) or (not StrBeginsWith(FSource, 'data:')) then
    Exit;
  Data := Base64Decode(Copy(FSource, I + 8, Length(FSource))).AsString;
  Stream := TStringStream.Create(Data);
  try
    try
      FPreview.Picture.LoadFromStream(Stream);
      FNaturalWidth := FPreview.Picture.Width;
      FNaturalHeight := FPreview.Picture.Height;
      Result := True;
    except
      { Formats the picture classes cannot read, such as svg, show no
        preview }
      FPreview.Picture.Clear;
    end;
  finally
    Stream.Free;
  end;
end;

procedure TWordEditImageDialog.UpdateState;
var
  Centered: Boolean;
begin
  FOkButton.Enabled := FSource <> '';
  FOriginalSizeButton.Enabled := FNaturalWidth > 0;
  { Centering uses automatic left and right margins }
  Centered := FPlacement.ItemIndex = Ord(iaCenter);
  FMargins[1].Enabled := not Centered;
  FMargins[3].Enabled := not Centered;
  FMarginNames[1].Enabled := not Centered;
  FMarginNames[3].Enabled := not Centered;
end;

{ Choosing a placement fills in the margins it usually has, which can then
  be changed }

procedure TWordEditImageDialog.PlacementChange(Sender: TObject);
var
  A: TWordEditImageAlign;
  I: Integer;
begin
  A := TWordEditImageAlign(Max(FPlacement.ItemIndex, 0));
  for I := Low(FMargins) to High(FMargins) do
    FMargins[I].Value := DefaultMargins[A, I];
  UpdateState;
end;

function TWordEditImageDialog.Execute(var Image: TWordEditImage): Boolean;
var
  Choice: TModalResult;
begin
  if Image.Source = '' then
    Caption := 'Insert Image'
  else
    Caption := 'Image Properties';
  FSource := Image.Source;
  LoadPreview;
  if FSource = '' then
    FFileName.Caption := 'No image chosen'
  else if StrBeginsWith(FSource, 'data:') then
    FFileName.Caption := 'Stored in the document'
  else
    FFileName.Caption := FSource;
  FDescription.Text := Image.Description;
  FUpdating := True;
  try
    FWidth.Value := Image.Width;
    FHeight.Value := Image.Height;
  finally
    FUpdating := False;
  end;
  FPlacement.ItemIndex := Ord(Image.Align);
  FMargins[0].Value := Image.MarginTop;
  FMargins[1].Value := Image.MarginRight;
  FMargins[2].Value := Image.MarginBottom;
  FMargins[3].Value := Image.MarginLeft;
  Arrange;
  UpdateState;
  if (FEditor <> nil) and (PopupParent = nil) then
  begin
    PopupMode := pmExplicit;
    PopupParent := GetParentForm(FEditor);
  end;
  { A new image is chosen before the dialog is shown }
  if (FSource = '') and not Browse then
    Exit(False);
  repeat
    ActiveControl := FBrowseButton;
    Choice := ShowModal;
    if Choice = mrRetry then
      Browse;
  until Choice <> mrRetry;
  Result := Choice = mrOk;
  if not Result then
    Exit;
  Image.Source := FSource;
  Image.Description := FDescription.Text;
  Image.Width := FWidth.Value;
  Image.Height := FHeight.Value;
  Image.Align := TWordEditImageAlign(Max(FPlacement.ItemIndex, 0));
  Image.MarginTop := FMargins[0].Value;
  Image.MarginRight := FMargins[1].Value;
  Image.MarginBottom := FMargins[2].Value;
  Image.MarginLeft := FMargins[3].Value;
  if (FEditor <> nil) and FEditor.CanFocus then
    FEditor.SetFocus;
end;

{ Browse is called while the dialog is hidden. The result is false when the
  user cancelled. }

function TWordEditImageDialog.Browse: Boolean;
var
  FileName: string;
begin
  Result := (FEditor <> nil) and FEditor.BrowseImage(FileName);
  if not Result then
    Exit;
  FSource := ImageFileToUri(FileName);
  FFileName.Caption := ExtractFileName(FileName);
  if LoadPreview then
    OriginalSizeClick(nil);
  if FDescription.Text = '' then
    FDescription.Text := ChangeFileExt(ExtractFileName(FileName), '');
  UpdateState;
end;

procedure TWordEditImageDialog.OriginalSizeClick(Sender: TObject);
begin
  if FNaturalWidth < 1 then
    Exit;
  FUpdating := True;
  try
    FWidth.Value := FNaturalWidth;
    FHeight.Value := FNaturalHeight;
  finally
    FUpdating := False;
  end;
end;

{ With Keep proportions checked, changing one side changes the other to
  keep the shape of the image }

procedure TWordEditImageDialog.WidthChange(Sender: TObject);
begin
  if FUpdating or (not FKeepProportions.Checked) or (FNaturalWidth < 1) then
    Exit;
  FUpdating := True;
  try
    FHeight.Value := Round(FWidth.Value * FNaturalHeight / FNaturalWidth);
  finally
    FUpdating := False;
  end;
end;

procedure TWordEditImageDialog.HeightChange(Sender: TObject);
begin
  if FUpdating or (not FKeepProportions.Checked) or (FNaturalHeight < 1) then
    Exit;
  FUpdating := True;
  try
    FWidth.Value := Round(FHeight.Value * FNaturalWidth / FNaturalHeight);
  finally
    FUpdating := False;
  end;
end;

{ TWordEditFontDialog }

const
  { Sizes at 96 pixels per inch }
  FamilyWidth = 264;
  StyleWidth = 136;
  SizeWidth = 88;
  ListHeight = 176;
  FamilyItemHeight = 26;
  FamilyItemFont = 16;
  EffectWidth = 108;
  FontLabelWidth = 76;
  SwatchWidth = 48;
  PreviewHeight = 104;
  StyleNames: array[0..3] of string = ('Regular', 'Italic', 'Bold', 'Bold Italic');
  SizeNames: array[0..15] of string = ('8', '9', '10', '11', '12', '14', '16',
    '18', '20', '22', '24', '26', '28', '36', '48', '72');
  PositionNames: array[TWordEditFontPosition] of string = ('Normal',
    'Superscript', 'Subscript');
  DefaultSample = 'AaBbCcYyZz 123';
  MinSize = 1;
  MaxSize = 400;

function InvariantFloat(const S: string; Default: Double): Double;
var
  F: TFormatSettings;
begin
  F := DefaultFormatSettings;
  F.DecimalSeparator := '.';
  Result := SysUtils.StrToFloatDef(StringReplace(Trim(S), ',', '.', []), Default, F);
end;

function FloatText(Value: Double): string;
var
  F: TFormatSettings;
begin
  F := DefaultFormatSettings;
  F.DecimalSeparator := '.';
  Result := FloatToStrF(Value, ffGeneral, 6, 0, F);
end;

{ A partly transparent color is shown over the window color }

function ShownColor(const Value: TColorB; Over: TColor): TColor;
var
  C: TColor;
  A: Integer;
begin
  C := ColorToRGB(Over);
  A := Value.Alpha;
  Result := RGBToColor(
    (Value.Red * A + Red(C) * (255 - A)) div 255,
    (Value.Green * A + Green(C) * (255 - A)) div 255,
    (Value.Blue * A + Blue(C) * (255 - A)) div 255);
end;

constructor TWordEditFontDialog.Create(AOwner: TComponent);
var
  P: TWordEditFontPosition;
  I: Integer;
begin
  { The dialog has no form file, so it is created with CreateNew }
  inherited CreateNew(AOwner);
  if AOwner is TCustomWordEdit then
    FEditor := TCustomWordEdit(AOwner);
  Caption := 'Font';
  BorderStyle := bsDialog;
  Position := poOwnerFormCenter;
  ShowInTaskBar := stNever;
  FFamilyLabel := AddLabel('&Font:');
  FFamilyEdit := TEdit.Create(Self);
  FFamilyEdit.OnChange := FamilyEditChange;
  FFamilyEdit.Parent := Self;
  FFamilyLabel.FocusControl := FFamilyEdit;
  FFamilyList := TListBox.Create(Self);
  FFamilyList.Style := lbOwnerDrawFixed;
  FFamilyList.Sorted := True;
  { Fonts starting with @ are the vertical fonts of Windows }
  for I := 0 to Screen.Fonts.Count - 1 do
    if (Screen.Fonts[I] <> '') and (Screen.Fonts[I][1] <> '@') and
      (FFamilyList.Items.IndexOf(Screen.Fonts[I]) < 0) then
      FFamilyList.Items.Add(Screen.Fonts[I]);
  FFamilyList.OnDrawItem := FamilyListDrawItem;
  FFamilyList.OnClick := FamilyListClick;
  FFamilyList.Parent := Self;
  FStyleLabel := AddLabel('St&yle:');
  FStyleList := TListBox.Create(Self);
  for I := Low(StyleNames) to High(StyleNames) do
    FStyleList.Items.Add(StyleNames[I]);
  FStyleList.OnClick := Changed;
  FStyleList.Parent := Self;
  FStyleLabel.FocusControl := FStyleList;
  FSizeLabel := AddLabel('&Size:');
  FSizeEdit := TEdit.Create(Self);
  FSizeEdit.OnChange := SizeEditChange;
  FSizeEdit.Parent := Self;
  FSizeLabel.FocusControl := FSizeEdit;
  FSizeList := TListBox.Create(Self);
  for I := Low(SizeNames) to High(SizeNames) do
    FSizeList.Items.Add(SizeNames[I]);
  FSizeList.OnClick := SizeListClick;
  FSizeList.Parent := Self;
  FEffectsLabel := AddLabel('Effects:');
  FUnderline := AddCheckBox('&Underline');
  FStrikethrough := AddCheckBox('Stri&kethrough');
  FSmallCaps := AddCheckBox('S&mall caps');
  FAllCaps := AddCheckBox('&All caps');
  FPositionLabel := AddLabel('&Position:');
  FPosition := TComboBox.Create(Self);
  FPosition.Style := csDropDownList;
  for P := Low(PositionNames) to High(PositionNames) do
    FPosition.Items.Add(PositionNames[P]);
  FPosition.OnChange := Changed;
  FPosition.Parent := Self;
  FPositionLabel.FocusControl := FPosition;
  FSpacingLabel := AddLabel('Spa&cing:');
  FSpacing := TFloatSpinEdit.Create(Self);
  FSpacing.DecimalPlaces := 1;
  FSpacing.Increment := 0.5;
  FSpacing.MinValue := -10;
  FSpacing.MaxValue := 100;
  FSpacing.OnChange := Changed;
  FSpacing.Parent := Self;
  FSpacingLabel.FocusControl := FSpacing;
  FColorLabel := AddLabel('Color:');
  FColorSwatch := AddSwatch;
  FColorButton := AddButton('C&hange...', ColorClick);
  FColorAutoButton := AddButton('Au&tomatic', ColorAutoClick);
  FBackgroundLabel := AddLabel('Highlight:');
  FBackgroundSwatch := AddSwatch;
  FBackgroundButton := AddButton('Cha&nge...', BackgroundClick);
  FBackgroundNoneButton := AddButton('N&one', BackgroundNoneClick);
  FPreviewLabel := AddLabel('Preview:');
  FPreviewFrame := TPanel.Create(Self);
  FPreviewFrame.BevelOuter := bvLowered;
  FPreviewFrame.Color := clWindow;
  FPreviewFrame.Caption := '';
  FPreviewFrame.Parent := Self;
  FPreview := TPaintBox.Create(Self);
  FPreview.Align := alClient;
  FPreview.OnPaint := PreviewPaint;
  FPreview.Parent := FPreviewFrame;
  FOkButton := TButton.Create(Self);
  FOkButton.Caption := 'OK';
  FOkButton.Default := True;
  FOkButton.ModalResult := mrOk;
  FOkButton.Parent := Self;
  FCancelButton := TButton.Create(Self);
  FCancelButton.Caption := 'Cancel';
  FCancelButton.Cancel := True;
  FCancelButton.ModalResult := mrCancel;
  FCancelButton.Parent := Self;
end;

function TWordEditFontDialog.AddLabel(const Caption: string): TLabel;
begin
  Result := TLabel.Create(Self);
  Result.Caption := Caption;
  Result.Parent := Self;
end;

function TWordEditFontDialog.AddButton(const Caption: string; Click: TNotifyEvent): TButton;
begin
  Result := TButton.Create(Self);
  Result.Caption := Caption;
  Result.OnClick := Click;
  Result.Parent := Self;
end;

function TWordEditFontDialog.AddCheckBox(const Caption: string): TCheckBox;
begin
  Result := TCheckBox.Create(Self);
  Result.Caption := Caption;
  Result.OnChange := Changed;
  Result.Parent := Self;
end;

function TWordEditFontDialog.AddSwatch: TPanel;
begin
  Result := TPanel.Create(Self);
  Result.BevelOuter := bvLowered;
  Result.Parent := Self;
end;

{ The font, style, and size are in columns along the top like the font
  dialogs of most systems, with the effects and colors in rows below them,
  and the preview across the bottom }

procedure TWordEditFontDialog.Arrange;
var
  M, F, T, Z, E, L, W, B, H, X, Y: Integer;

  procedure PlaceLabel(Lbl: TLabel; Left: Integer; Control: TControl);
  begin
    Lbl.SetBounds(Left, Control.Top + (Control.Height - Lbl.Height) div 2,
      Lbl.Width, Lbl.Height);
  end;

  procedure PlaceColor(Lbl: TLabel; Swatch: TPanel; Change, Clear: TButton);
  begin
    Swatch.SetBounds(M + L, Y, W, H);
    Change.SetBounds(M + L + W + M, Y, B, H);
    Clear.SetBounds(M + L + W + M + B + M, Y, B, H);
    PlaceLabel(Lbl, M, Swatch);
    Inc(Y, H + M);
  end;

begin
  M := Scale96ToForm(Margin);
  F := Scale96ToForm(FamilyWidth);
  T := Scale96ToForm(StyleWidth);
  Z := Scale96ToForm(SizeWidth);
  E := Scale96ToForm(EffectWidth);
  L := Scale96ToForm(FontLabelWidth);
  W := Scale96ToForm(SwatchWidth);
  B := Scale96ToForm(ButtonWidth);
  H := Scale96ToForm(ButtonHeight);
  ClientWidth := M + F + M + T + M + Z + M;
  FFamilyList.ItemHeight := Scale96ToForm(FamilyItemHeight);
  Y := M;
  FFamilyLabel.SetBounds(M, Y, F, FFamilyLabel.Height);
  FStyleLabel.SetBounds(M + F + M, Y, T, FStyleLabel.Height);
  FSizeLabel.SetBounds(M + F + M + T + M, Y, Z, FSizeLabel.Height);
  Inc(Y, FFamilyLabel.Height + M div 2);
  FFamilyEdit.SetBounds(M, Y, F, FFamilyEdit.Height);
  FSizeEdit.SetBounds(M + F + M + T + M, Y, Z, FSizeEdit.Height);
  { The style list has no edit above it, so it starts level with the edits }
  X := FFamilyEdit.Height + M div 2;
  FStyleList.SetBounds(M + F + M, Y, T, X + Scale96ToForm(ListHeight));
  Inc(Y, X);
  FFamilyList.SetBounds(M, Y, F, Scale96ToForm(ListHeight));
  FSizeList.SetBounds(M + F + M + T + M, Y, Z, Scale96ToForm(ListHeight));
  Inc(Y, FFamilyList.Height + M + M);
  FEffectsLabel.SetBounds(M, Y, L, FEffectsLabel.Height);
  FUnderline.SetBounds(M + L, Y, E, FUnderline.Height);
  FStrikethrough.SetBounds(M + L + E, Y, E, FStrikethrough.Height);
  FSmallCaps.SetBounds(M + L + E * 2, Y, E, FSmallCaps.Height);
  FAllCaps.SetBounds(M + L + E * 3, Y, E, FAllCaps.Height);
  Inc(Y, FUnderline.Height + M + M);
  FPosition.SetBounds(M + L, Y, E + E - M, FPosition.Height);
  PlaceLabel(FPositionLabel, M, FPosition);
  FSpacing.SetBounds(M + L + E * 3, Y, Scale96ToForm(SpinWidth), FSpacing.Height);
  PlaceLabel(FSpacingLabel, FSpacing.Left - M - FSpacingLabel.Width, FSpacing);
  Inc(Y, Max(FPosition.Height, FSpacing.Height) + M);
  PlaceColor(FColorLabel, FColorSwatch, FColorButton, FColorAutoButton);
  PlaceColor(FBackgroundLabel, FBackgroundSwatch, FBackgroundButton, FBackgroundNoneButton);
  ClientWidth := Max(ClientWidth, M + L + E * 4 + M);
  Inc(Y, M);
  FPreviewLabel.SetBounds(M, Y, FPreviewLabel.Width, FPreviewLabel.Height);
  Inc(Y, FPreviewLabel.Height + M div 2);
  FPreviewFrame.SetBounds(M, Y, ClientWidth - M * 2, Scale96ToForm(PreviewHeight));
  Inc(Y, FPreviewFrame.Height + M + M);
  FCancelButton.SetBounds(ClientWidth - M - B, Y, B, H);
  FOkButton.SetBounds(FCancelButton.Left - M - B, Y, B, H);
  ClientHeight := Y + H + M;
end;

{ The size typed in, or the size listed when the text is not a number }

function TWordEditFontDialog.Size: Double;
begin
  Result := InvariantFloat(FSizeEdit.Text, 0);
  if (Result <= 0) and (FSizeList.ItemIndex > -1) then
    Result := InvariantFloat(FSizeList.Items[FSizeList.ItemIndex], 12);
  if Result <= 0 then
    Result := 12;
  Result := EnsureRange(Result, MinSize, MaxSize);
end;

procedure TWordEditFontDialog.UpdateSwatch(Swatch: TPanel; const Value: TColorB;
  const Empty: string);
begin
  if Value.Alpha = 0 then
  begin
    Swatch.Color := clBtnFace;
    Swatch.Caption := Empty;
  end
  else
  begin
    Swatch.Color := ShownColor(Value, clWindow);
    Swatch.Caption := '';
  end;
end;

procedure TWordEditFontDialog.Changed(Sender: TObject);
begin
  FPreview.Invalidate;
end;

{ Typing a name selects the first font starting with it, without changing
  what was typed }

procedure TWordEditFontDialog.FamilyEditChange(Sender: TObject);
var
  S: string;
  I: Integer;
begin
  if FUpdating then
    Exit;
  S := UTF8LowerCase(FFamilyEdit.Text);
  FUpdating := True;
  try
    FFamilyList.ItemIndex := -1;
    if S <> '' then
      for I := 0 to FFamilyList.Count - 1 do
        if Copy(UTF8LowerCase(FFamilyList.Items[I]), 1, Length(S)) = S then
        begin
          FFamilyList.ItemIndex := I;
          FFamilyList.MakeCurrentVisible;
          Break;
        end;
  finally
    FUpdating := False;
  end;
  FPreview.Invalidate;
end;

procedure TWordEditFontDialog.FamilyListClick(Sender: TObject);
begin
  if FUpdating or (FFamilyList.ItemIndex < 0) then
    Exit;
  FUpdating := True;
  try
    FFamilyEdit.Text := FFamilyList.Items[FFamilyList.ItemIndex];
  finally
    FUpdating := False;
  end;
  FPreview.Invalidate;
end;

{ Each font is drawn in itself }

procedure TWordEditFontDialog.FamilyListDrawItem(Control: TWinControl;
  Index: Integer; ARect: TRect; State: TOwnerDrawState);
var
  Canvas: TCanvas;
  S: string;
begin
  Canvas := FFamilyList.Canvas;
  S := FFamilyList.Items[Index];
  if odSelected in State then
  begin
    Canvas.Brush.Color := clHighlight;
    Canvas.Font.Color := clHighlightText;
  end
  else
  begin
    Canvas.Brush.Color := clWindow;
    Canvas.Font.Color := clWindowText;
  end;
  Canvas.FillRect(ARect);
  Canvas.Font.Name := S;
  Canvas.Font.Style := [];
  Canvas.Font.Height := -Scale96ToForm(FamilyItemFont);
  Canvas.Brush.Style := bsClear;
  Canvas.TextRect(ARect, ARect.Left + Scale96ToForm(4),
    ARect.Top + (ARect.Height - Canvas.TextHeight(S)) div 2, S);
  Canvas.Brush.Style := bsSolid;
end;

procedure TWordEditFontDialog.SizeEditChange(Sender: TObject);
begin
  if FUpdating then
    Exit;
  FUpdating := True;
  try
    FSizeList.ItemIndex := FSizeList.Items.IndexOf(Trim(FSizeEdit.Text));
  finally
    FUpdating := False;
  end;
  FPreview.Invalidate;
end;

procedure TWordEditFontDialog.SizeListClick(Sender: TObject);
begin
  if FUpdating or (FSizeList.ItemIndex < 0) then
    Exit;
  FUpdating := True;
  try
    FSizeEdit.Text := FSizeList.Items[FSizeList.ItemIndex];
  finally
    FUpdating := False;
  end;
  FPreview.Invalidate;
end;

procedure TWordEditFontDialog.ColorClick(Sender: TObject);
var
  Dialog: TAdvancedColorDialog;
begin
  Dialog := TAdvancedColorDialog.Create(nil);
  try
    Dialog.Title := 'Text Color';
    if FColor.Alpha > 0 then
      Dialog.ColorValue := FColor
    else
      Dialog.ColorValue := colorBlack;
    if Dialog.Execute then
    begin
      FColor := Dialog.ColorValue;
      UpdateSwatch(FColorSwatch, FColor, 'Auto');
      FPreview.Invalidate;
    end;
  finally
    Dialog.Free;
  end;
end;

procedure TWordEditFontDialog.ColorAutoClick(Sender: TObject);
begin
  FColor := clTransparent;
  UpdateSwatch(FColorSwatch, FColor, 'Auto');
  FPreview.Invalidate;
end;

procedure TWordEditFontDialog.BackgroundClick(Sender: TObject);
var
  Dialog: TAdvancedColorDialog;
begin
  Dialog := TAdvancedColorDialog.Create(nil);
  try
    Dialog.Title := 'Highlight Color';
    if FBackground.Alpha > 0 then
      Dialog.ColorValue := FBackground
    else
      Dialog.ColorValue := colorYellow;
    if Dialog.Execute then
    begin
      FBackground := Dialog.ColorValue;
      UpdateSwatch(FBackgroundSwatch, FBackground, 'None');
      FPreview.Invalidate;
    end;
  finally
    Dialog.Free;
  end;
end;

procedure TWordEditFontDialog.BackgroundNoneClick(Sender: TObject);
begin
  FBackground := clTransparent;
  UpdateSwatch(FBackgroundSwatch, FBackground, 'None');
  FPreview.Invalidate;
end;

{ The preview draws the sample one letter at a time, so letter spacing and
  small caps can be shown, with a faint line along the baseline of normal
  text to show the position }

procedure TWordEditFontDialog.PreviewPaint(Sender: TObject);
var
  Canvas: TCanvas;
  Text: string;
  Pixels, Small, Spacing, Ascent, Descent, Baseline, Shift, Width, X, Y, N: Integer;
  Style: TFontStyles;
  Scale: Double;

  { Set the height of the font in pixels returning its ascent }
  function UseSize(Height: Integer): Integer;
  var
    Metrics: TTextMetric;
  begin
    Canvas.Font.Height := -Max(Height, 1);
    Metrics := Default(TTextMetric);
    GetTextMetrics(Canvas.Handle, Metrics);
    Result := Metrics.tmAscent;
  end;

  { Measure the text, or draw it when Draw is true, returning its width.
    Each letter sits on the same baseline whatever its size. }
  function Run(Draw: Boolean; Left: Integer): Integer;
  var
    P: PChar;
    Ch, Upper: string;
    Len, A: Integer;
  begin
    Result := 0;
    P := PChar(Text);
    while P^ <> #0 do
    begin
      Len := UTF8CodepointSize(P);
      SetString(Ch, P, Len);
      Upper := UTF8UpperCase(Ch);
      if FSmallCaps.Checked and (Upper <> Ch) then
      begin
        A := UseSize(Small);
        Ch := Upper;
      end
      else
        A := UseSize(Pixels);
      if Draw then
        Canvas.TextOut(Left + Result, Baseline - Shift - A, Ch);
      Inc(Result, Canvas.TextWidth(Ch) + Spacing);
      Inc(P, Len);
    end;
    if Result > 0 then
      Dec(Result, Spacing);
  end;

begin
  Canvas := FPreview.Canvas;
  Canvas.Brush.Color := clWindow;
  Canvas.FillRect(FPreview.ClientRect);
  Text := FSample;
  if Text = '' then
    Text := DefaultSample;
  if FAllCaps.Checked then
    Text := UTF8UpperCase(Text);
  Style := [];
  if FStyleList.ItemIndex in [1, 3] then
    Include(Style, fsItalic);
  if FStyleList.ItemIndex in [2, 3] then
    Include(Style, fsBold);
  if Trim(FFamilyEdit.Text) = '' then
    Canvas.Font.Name := 'default'
  else
    Canvas.Font.Name := Trim(FFamilyEdit.Text);
  Canvas.Font.Style := Style;
  if FColor.Alpha = 0 then
    Canvas.Font.Color := clWindowText
  else
    Canvas.Font.Color := ShownColor(FColor, clWindow);
  { Points become pixels on this screen, shrunk to fit the preview }
  Pixels := Round(Size * Screen.PixelsPerInch / 72);
  N := FPreview.Height * 2 div 3;
  Scale := 1;
  if Pixels > N then
  begin
    Scale := N / Pixels;
    Pixels := N;
  end;
  if FPosition.ItemIndex > 0 then
    Pixels := Round(Pixels * 0.7);
  Small := Round(Pixels * 0.78);
  Spacing := Round(FSpacing.Value * Screen.PixelsPerInch / 72 * Scale);
  { The baseline is placed for text of the full size }
  Ascent := UseSize(Round(Size * Screen.PixelsPerInch / 72 * Scale));
  Descent := Canvas.TextHeight('Wg') - Ascent;
  Baseline := (FPreview.Height + Ascent - Descent) div 2;
  case FPosition.ItemIndex of
    1: Shift := Round(Ascent * 0.45);
    2: Shift := -Round(Ascent * 0.2);
  else
    Shift := 0;
  end;
  Canvas.Pen.Color := clBtnShadow;
  Canvas.Pen.Style := psDot;
  Canvas.Line(0, Baseline, FPreview.Width, Baseline);
  Canvas.Pen.Style := psSolid;
  Ascent := UseSize(Pixels);
  Descent := Canvas.TextHeight('Wg') - Ascent;
  Width := Run(False, 0);
  X := Max((FPreview.Width - Width) div 2, Scale96ToForm(Margin));
  if FBackground.Alpha > 0 then
  begin
    Canvas.Brush.Color := ShownColor(FBackground, clWindow);
    Canvas.FillRect(X, Baseline - Shift - Ascent, X + Width, Baseline - Shift + Descent);
  end;
  Canvas.Brush.Style := bsClear;
  Run(True, X);
  Canvas.Brush.Style := bsSolid;
  { The lines run across the whole text, including the spacing }
  N := Max(1, Pixels div 14);
  Canvas.Pen.Color := Canvas.Font.Color;
  Canvas.Pen.Width := N;
  if FUnderline.Checked then
  begin
    Y := Baseline - Shift + Max(Descent div 3, N);
    Canvas.Line(X, Y, X + Width, Y);
  end;
  if FStrikethrough.Checked then
  begin
    Y := Baseline - Shift - Ascent * 3 div 10;
    Canvas.Line(X, Y, X + Width, Y);
  end;
  Canvas.Pen.Width := 1;
end;

function TWordEditFontDialog.Execute(var Font: TWordEditFont; const Sample: string = ''): Boolean;
var
  S: string;
  I: Integer;
begin
  FSample := Sample;
  FUpdating := True;
  try
    FFamilyEdit.Text := Font.Family;
    FFamilyList.ItemIndex := FFamilyList.Items.IndexOf(Font.Family);
    I := 0;
    if Font.Italic then
      Inc(I);
    if Font.Bold then
      Inc(I, 2);
    FStyleList.ItemIndex := I;
    S := FloatText(Font.Size);
    if Font.Size <= 0 then
      S := '12';
    FSizeEdit.Text := S;
    FSizeList.ItemIndex := FSizeList.Items.IndexOf(S);
  finally
    FUpdating := False;
  end;
  FUnderline.Checked := Font.Underline;
  FStrikethrough.Checked := Font.Strikethrough;
  FSmallCaps.Checked := Font.SmallCaps;
  FAllCaps.Checked := Font.AllCaps;
  FPosition.ItemIndex := Ord(Font.Position);
  FSpacing.Value := Font.Spacing;
  FColor := Font.Color;
  FBackground := Font.Background;
  UpdateSwatch(FColorSwatch, FColor, 'Auto');
  UpdateSwatch(FBackgroundSwatch, FBackground, 'None');
  Arrange;
  if (FEditor <> nil) and (PopupParent = nil) then
  begin
    PopupMode := pmExplicit;
    PopupParent := GetParentForm(FEditor);
  end;
  ActiveControl := FFamilyEdit;
  if FFamilyList.ItemIndex > -1 then
    FFamilyList.MakeCurrentVisible;
  Result := ShowModal = mrOk;
  if not Result then
    Exit;
  if Trim(FFamilyEdit.Text) <> '' then
    Font.Family := Trim(FFamilyEdit.Text);
  Font.Size := Size;
  Font.Italic := FStyleList.ItemIndex in [1, 3];
  Font.Bold := FStyleList.ItemIndex in [2, 3];
  Font.Underline := FUnderline.Checked;
  Font.Strikethrough := FStrikethrough.Checked;
  Font.SmallCaps := FSmallCaps.Checked;
  Font.AllCaps := FAllCaps.Checked;
  Font.Position := TWordEditFontPosition(Max(FPosition.ItemIndex, 0));
  Font.Spacing := FSpacing.Value;
  Font.Color := FColor;
  Font.Background := FBackground;
  if (FEditor <> nil) and FEditor.CanFocus then
    FEditor.SetFocus;
end;

end.
