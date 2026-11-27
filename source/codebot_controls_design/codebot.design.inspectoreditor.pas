(********************************************************)
(*                                                      *)
(*  Codebot Pascal Library                              *)
(*  http://cross.codebot.org                            *)
(*  Modified October 2026                               *)
(*                                                      *)
(********************************************************)

{ <include docs/codebot.design.inspectoreditor.txt> }
unit Codebot.Design.InspectorEditor;

{$mode delphi}

interface

uses
  Classes, SysUtils, Controls, Forms, StdCtrls, Dialogs, LCLType,
  Codebot.System,
  Codebot.Controls.Banner,
  Codebot.Controls.Inspector;

{ TInspectorEditorsForm edits a copy of the rows of a TInspector. Each row has
  a kind, a name, and a value. The kind of a row can be changed, which keeps
  its name and keeps its value when the value suits the new kind. }

type
  TInspectorEditorsForm = class(TBannerForm)
    RowList: TListBox;
    AddButton: TButton;
    RemoveButton: TButton;
    UpButton: TButton;
    DownButton: TButton;
    KindLabel: TLabel;
    KindCombo: TComboBox;
    NameLabel: TLabel;
    NameEdit: TEdit;
    ValueLabel: TLabel;
    ValueEdit: TEdit;
    OKButton: TButton;
    CancelButton: TButton;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure RowListSelectionChange(Sender: TObject; User: Boolean);
    procedure KindComboSelect(Sender: TObject);
    procedure NameEditChange(Sender: TObject);
    procedure ValueEditExit(Sender: TObject);
    procedure ValueEditKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure AddButtonClick(Sender: TObject);
    procedure RemoveButtonClick(Sender: TObject);
    procedure UpButtonClick(Sender: TObject);
    procedure DownButtonClick(Sender: TObject);
  private
    FEditors: TInspectorEditors;
    FShown: TInspectorEditor;
    FUpdating: Boolean;
    function Selected: TInspectorEditor;
    procedure LoadList(Index: Integer);
    procedure LoadSelected;
    function ApplyValue(Warn: Boolean): Boolean;
    function Validate: Boolean;
  end;

{ EditInspectorEditors shows the editor and returns True if the rows were
  changed }

function EditInspectorEditors(Inspector: TCustomInspector): Boolean;

implementation

{$R *.lfm}

type
  TInspectorAccess = class(TCustomInspector);
  TEditorAccess = class(TInspectorEditor);

function EditInspectorEditors(Inspector: TCustomInspector): Boolean;
var
  F: TInspectorEditorsForm;
begin
  F := TInspectorEditorsForm.Create(nil);
  try
    F.FEditors.Assign(TInspectorAccess(Inspector).Editors);
    F.Caption := 'Editing: ' + StrCompPath(Inspector);
    F.LoadList(0);
    Result := F.ShowModal = mrOk;
    if Result then
      TInspectorAccess(Inspector).Editors := F.FEditors;
  finally
    F.Free;
  end;
end;

{ TInspectorEditorsForm }

procedure TInspectorEditorsForm.FormCreate(Sender: TObject);
begin
  { The rows are edited without an inspector }
  FEditors := TInspectorEditors.Create(nil);
  GetEditorKindStrings(KindCombo.Items);
end;

procedure TInspectorEditorsForm.FormDestroy(Sender: TObject);
begin
  FEditors.Free;
end;

procedure TInspectorEditorsForm.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  if ModalResult = mrOk then
    CanClose := ApplyValue(True) and Validate;
end;

procedure TInspectorEditorsForm.FormKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if Key = VK_ESCAPE then
    ModalResult := mrCancel;
end;

function TInspectorEditorsForm.Selected: TInspectorEditor;
begin
  if (RowList.ItemIndex < 0) or (RowList.ItemIndex >= FEditors.Count) then
    Result := nil
  else
    Result := FEditors[RowList.ItemIndex];
end;

{ Fill the list with the row names and select a row by index }

procedure TInspectorEditorsForm.LoadList(Index: Integer);
var
  I: Integer;
begin
  RowList.Items.BeginUpdate;
  try
    RowList.Items.Clear;
    for I := 0 to FEditors.Count - 1 do
      RowList.Items.Add(FEditors[I].Name);
  finally
    RowList.Items.EndUpdate;
  end;
  if Index > FEditors.Count - 1 then
    Index := FEditors.Count - 1;
  { Selecting the row here must not apply the value of a row which may have
    been destroyed }
  FUpdating := True;
  try
    RowList.ItemIndex := Index;
  finally
    FUpdating := False;
  end;
  LoadSelected;
end;

{ Show the kind, name, and value of the selected row }

procedure TInspectorEditorsForm.LoadSelected;
var
  Editor: TInspectorEditor;
begin
  Editor := Selected;
  { Remember the row whose value is shown, as the selection can change before
    the value edit loses the focus }
  FShown := Editor;
  FUpdating := True;
  try
    if Editor = nil then
    begin
      KindCombo.ItemIndex := -1;
      NameEdit.Text := '';
      ValueEdit.Text := '';
    end
    else
    begin
      KindCombo.ItemIndex := KindCombo.Items.IndexOfObject(TObject(PtrInt(Editor.Kind)));
      NameEdit.Text := Editor.Name;
      ValueEdit.Text := Editor.Text;
    end;
  finally
    FUpdating := False;
  end;
  KindCombo.Enabled := Editor <> nil;
  NameEdit.Enabled := Editor <> nil;
  ValueEdit.Enabled := Editor <> nil;
  RemoveButton.Enabled := Editor <> nil;
  UpButton.Enabled := (Editor <> nil) and (Editor.Index > 0);
  DownButton.Enabled := (Editor <> nil) and (Editor.Index < FEditors.Count - 1);
end;

{ Use the typed value for the row it was typed for, returning false if it is
  not a value of the row. When Warn is true the reason is shown and the focus
  goes back to the value, otherwise the value is left as typed. Messages are
  only shown when Warn is true, which is never while the focus is moving. }

function TInspectorEditorsForm.ApplyValue(Warn: Boolean): Boolean;
var
  Editor: TInspectorEditor;
begin
  Result := True;
  Editor := FShown;
  if (Editor = nil) or (ValueEdit.Text = Editor.Text) then
    Exit;
  if not TEditorAccess(Editor).TrySetText(ValueEdit.Text) then
  begin
    if Warn then
    begin
      MessageDlg('''' + ValueEdit.Text + ''' is not a value of the ' +
        EditorKindToString(Editor.Kind) + ' kind', mtError, [mbOK], 0);
      ValueEdit.SetFocus;
    end;
    Exit(False);
  end;
  if Editor = Selected then
    ValueEdit.Text := Editor.Text;
end;

{ Rows must have names so they can be told apart in the inspector }

function TInspectorEditorsForm.Validate: Boolean;
var
  I: Integer;
begin
  for I := 0 to FEditors.Count - 1 do
    if Trim(FEditors[I].Name) = '' then
    begin
      RowList.ItemIndex := I;
      LoadSelected;
      MessageDlg('Every row must have a name', mtError, [mbOK], 0);
      NameEdit.SetFocus;
      Exit(False);
    end;
  Result := True;
end;

procedure TInspectorEditorsForm.RowListSelectionChange(Sender: TObject; User: Boolean);
begin
  if FUpdating then
    Exit;
  { Keep the value typed for the row being left, if it is a value of that row }
  ApplyValue(False);
  LoadSelected;
end;

procedure TInspectorEditorsForm.KindComboSelect(Sender: TObject);
var
  Editor: TInspectorEditor;
  Kind: TEditorKind;
begin
  if FUpdating or (KindCombo.ItemIndex < 0) then
    Exit;
  Editor := Selected;
  if Editor = nil then
    Exit;
  Kind := TEditorKind(PtrInt(KindCombo.Items.Objects[KindCombo.ItemIndex]));
  ApplyValue(False);
  { The row is replaced, so forget it before it is destroyed }
  FShown := nil;
  Editor := FEditors.ChangeKind(Editor, Kind);
  if Editor <> nil then
    LoadList(Editor.Index)
  else
    LoadSelected;
end;

procedure TInspectorEditorsForm.NameEditChange(Sender: TObject);
var
  Editor: TInspectorEditor;
begin
  if FUpdating then
    Exit;
  Editor := Selected;
  if Editor = nil then
    Exit;
  Editor.Name := NameEdit.Text;
  RowList.Items[RowList.ItemIndex] := Editor.Name;
end;

procedure TInspectorEditorsForm.ValueEditExit(Sender: TObject);
begin
  ApplyValue(False);
end;

procedure TInspectorEditorsForm.ValueEditKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if Key = VK_RETURN then
  begin
    ApplyValue(True);
    Key := 0;
  end;
end;

procedure TInspectorEditorsForm.AddButtonClick(Sender: TObject);
var
  Editor: TInspectorEditor;
  Kind: TEditorKind;
  S: string;
  I: Integer;
begin
  if (KindCombo.Items.Count = 0) or not ApplyValue(True) then
    Exit;
  { New rows are of the kind shown, or the first kind }
  if KindCombo.ItemIndex > -1 then
    Kind := TEditorKind(PtrInt(KindCombo.Items.Objects[KindCombo.ItemIndex]))
  else
    Kind := TEditorKind(PtrInt(KindCombo.Items.Objects[0]));
  Editor := FEditors.Add(Kind);
  if Editor = nil then
    Exit;
  { Name the row with a number no other row uses }
  I := FEditors.Count;
  repeat
    S := 'Row' + IntToStr(I);
    Inc(I);
  until RowList.Items.IndexOf(S) < 0;
  Editor.Name := S;
  LoadList(Editor.Index);
  NameEdit.SetFocus;
  NameEdit.SelectAll;
end;

procedure TInspectorEditorsForm.RemoveButtonClick(Sender: TObject);
var
  I: Integer;
begin
  I := RowList.ItemIndex;
  if Selected = nil then
    Exit;
  FShown := nil;
  Selected.Free;
  LoadList(I);
end;

procedure TInspectorEditorsForm.UpButtonClick(Sender: TObject);
var
  Editor: TInspectorEditor;
begin
  Editor := Selected;
  if (Editor = nil) or (Editor.Index = 0) then
    Exit;
  Editor.Index := Editor.Index - 1;
  LoadList(Editor.Index);
end;

procedure TInspectorEditorsForm.DownButtonClick(Sender: TObject);
var
  Editor: TInspectorEditor;
begin
  Editor := Selected;
  if (Editor = nil) or (Editor.Index = FEditors.Count - 1) then
    Exit;
  Editor.Index := Editor.Index + 1;
  LoadList(Editor.Index);
end;

end.
