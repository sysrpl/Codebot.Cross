(********************************************************)
(*                                                      *)
(*  Codebot Pascal Library                              *)
(*  http://cross.codebot.org                            *)
(*  Modified October 2026                               *)
(*                                                      *)
(********************************************************)

{ <include docs/codebot.design.foldervieweditor.txt> }
unit Codebot.Design.FolderViewEditor;

{$mode delphi}

interface

uses
  Classes, SysUtils, Graphics, Controls, Forms, StdCtrls, ExtCtrls, ComCtrls,
  Spin, LCLType, LazUTF8,
  Codebot.System,
  Codebot.Controls.Banner,
  Codebot.Controls.Containers;

{ TFolderViewEditorForm edits a copy of the folders of a TFolderView and the
  items inside them. The folders and items are shown in a tree, and a preview
  of the folder view shows them as they will look. }

type
  TFolderViewEditorForm = class(TBannerForm)
    FolderTree: TTreeView;
    NewFolderButton: TButton;
    NewItemButton: TButton;
    RemoveButton: TButton;
    UpButton: TButton;
    DownButton: TButton;
    CaptionLabel: TLabel;
    CaptionEdit: TEdit;
    GlyphLabel: TLabel;
    GlyphEdit: TEdit;
    GlyphBox: TPaintBox;
    GlyphHint: TLabel;
    ImageIndexLabel: TLabel;
    ImageIndexEdit: TSpinEdit;
    SelectedIndexLabel: TLabel;
    SelectedIndexEdit: TSpinEdit;
    VisibleBox: TCheckBox;
    EnabledBox: TCheckBox;
    PreviewLabel: TLabel;
    OKButton: TButton;
    CancelButton: TButton;
    procedure FormCreate(Sender: TObject);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FolderTreeSelectionChanged(Sender: TObject);
    procedure NewFolderButtonClick(Sender: TObject);
    procedure NewItemButtonClick(Sender: TObject);
    procedure RemoveButtonClick(Sender: TObject);
    procedure UpButtonClick(Sender: TObject);
    procedure DownButtonClick(Sender: TObject);
    procedure CaptionEditChange(Sender: TObject);
    procedure GlyphEditChange(Sender: TObject);
    procedure GlyphBoxPaint(Sender: TObject);
    procedure ImageIndexEditChange(Sender: TObject);
    procedure SelectedIndexEditChange(Sender: TObject);
    procedure VisibleBoxChange(Sender: TObject);
    procedure EnabledBoxChange(Sender: TObject);
  private
    FPreview: TFolderView;
    FUpdating: Boolean;
    function Selected: TCollectionItem;
    function SelectedFolder: TFolderBar;
    function NodeText(Item: TCollectionItem): string;
    function UniqueCaption(const Prefix: string): string;
    procedure LoadTree(Select: TCollectionItem);
    procedure LoadSelected;
    procedure ShowInPreview(Item: TCollectionItem);
    procedure PreviewChange(Sender: TObject);
    procedure PreviewItemClick(Sender: TObject; Item: TFolderItem);
  end;

{ EditFolderView shows the editor and returns True if the folders were
  changed }

function EditFolderView(View: TCustomFolderView): Boolean;

implementation

{$R *.lfm}

type
  TFolderViewAccess = class(TCustomFolderView);

const
  GlyphFont = 'Material Design Icons';

function EditFolderView(View: TCustomFolderView): Boolean;
var
  F: TFolderViewEditorForm;
  V: TFolderViewAccess;
begin
  V := TFolderViewAccess(View);
  F := TFolderViewEditorForm.Create(nil);
  try
    { The preview looks like the folder view being edited }
    F.FPreview.FolderImages := V.FolderImages;
    F.FPreview.ItemImages := V.ItemImages;
    F.FPreview.ItemGlyphSize := V.ItemGlyphSize;
    F.FPreview.Color := V.Color;
    F.FPreview.Font := V.Font;
    F.FPreview.Folders := V.Folders;
    F.FPreview.ActiveIndex := V.ActiveIndex;
    F.Caption := 'Editing: ' + StrCompPath(View);
    F.LoadTree(F.FPreview.Selected);
    Result := F.ShowModal = mrOk;
    if Result then
    begin
      V.Folders := F.FPreview.Folders;
      { The folder last shown in the editor is selected }
      V.ActiveIndex := F.FPreview.ActiveIndex;
    end;
  finally
    F.Free;
  end;
end;

{ TFolderViewEditorForm }

procedure TFolderViewEditorForm.FormCreate(Sender: TObject);
begin
  { The preview holds the copy of the folders which is edited }
  FPreview := TFolderView.Create(Self);
  FPreview.SetBounds(PreviewLabel.Left, PreviewLabel.Top + PreviewLabel.Height + 4,
    PreviewLabel.Width, CancelButton.Top - PreviewLabel.Top - PreviewLabel.Height - 12);
  FPreview.Anchors := [akTop, akRight, akBottom];
  FPreview.TabStop := False;
  FPreview.OnChange := PreviewChange;
  FPreview.OnItemClick := PreviewItemClick;
  FPreview.Parent := Self;
end;

procedure TFolderViewEditorForm.FormKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if Key = VK_ESCAPE then
    ModalResult := mrCancel;
end;

function TFolderViewEditorForm.Selected: TCollectionItem;
begin
  if FolderTree.Selected = nil then
    Result := nil
  else
    Result := TCollectionItem(FolderTree.Selected.Data);
end;

{ The selected folder, or the folder of the selected item }

function TFolderViewEditorForm.SelectedFolder: TFolderBar;
var
  Item: TCollectionItem;
begin
  Item := Selected;
  if Item is TFolderBar then
    Result := TFolderBar(Item)
  else if Item is TFolderItem then
    Result := TFolderItem(Item).Folder
  else
    Result := nil;
end;

function TFolderViewEditorForm.NodeText(Item: TCollectionItem): string;
begin
  if Item is TFolderBar then
    Result := TFolderBar(Item).Caption
  else
    Result := TFolderItem(Item).Caption;
  if Result = '' then
    Result := '(no caption)';
end;

{ A caption with a number no other folder or item uses }

function TFolderViewEditorForm.UniqueCaption(const Prefix: string): string;
var
  Used: TStringList;
  Folder: TFolderBar;
  I, J: Integer;
begin
  Used := TStringList.Create;
  try
    for I := 0 to FPreview.Folders.Count - 1 do
    begin
      Folder := FPreview.Folders[I];
      Used.Add(Folder.Caption);
      for J := 0 to Folder.Items.Count - 1 do
        Used.Add(Folder.Items[J].Caption);
    end;
    I := 1;
    repeat
      Result := Prefix + IntToStr(I);
      Inc(I);
    until Used.IndexOf(Result) < 0;
  finally
    Used.Free;
  end;
end;

{ Fill the tree with the folders and their items and select one of them }

procedure TFolderViewEditorForm.LoadTree(Select: TCollectionItem);
var
  Folder: TFolderBar;
  Item: TFolderItem;
  Parent, Node, Found: TTreeNode;
  I, J: Integer;
begin
  FUpdating := True;
  try
    Found := nil;
    FolderTree.Items.BeginUpdate;
    try
      FolderTree.Items.Clear;
      for I := 0 to FPreview.Folders.Count - 1 do
      begin
        Folder := FPreview.Folders[I];
        Parent := FolderTree.Items.AddObject(nil, NodeText(Folder), Folder);
        if Folder = Select then
          Found := Parent;
        for J := 0 to Folder.Items.Count - 1 do
        begin
          Item := Folder.Items[J];
          Node := FolderTree.Items.AddChildObject(Parent, NodeText(Item), Item);
          if Item = Select then
            Found := Node;
        end;
        Parent.Expanded := True;
      end;
    finally
      FolderTree.Items.EndUpdate;
    end;
    if (Found = nil) and (FolderTree.Items.Count > 0) then
      Found := FolderTree.Items[0];
    FolderTree.Selected := Found;
  finally
    FUpdating := False;
  end;
  LoadSelected;
end;

{ Show the properties of the selected folder or item }

procedure TFolderViewEditorForm.LoadSelected;
var
  Item: TCollectionItem;
  Folder: TFolderBar;
  Entry: TFolderItem;
  Collection: TCollection;
begin
  Item := Selected;
  Folder := nil;
  Entry := nil;
  if Item is TFolderBar then
    Folder := TFolderBar(Item)
  else if Item is TFolderItem then
    Entry := TFolderItem(Item);
  FUpdating := True;
  try
    if Folder <> nil then
    begin
      CaptionEdit.Text := Folder.Caption;
      if Folder.Glyph > 0 then
        GlyphEdit.Text := IntToHex(Folder.Glyph, 5)
      else
        GlyphEdit.Text := '';
      ImageIndexEdit.Value := Folder.ImageIndex;
      SelectedIndexEdit.Value := Folder.SelectedIndex;
      VisibleBox.Checked := Folder.Visible;
      EnabledBox.Checked := True;
    end
    else if Entry <> nil then
    begin
      CaptionEdit.Text := Entry.Caption;
      if Entry.Glyph > 0 then
        GlyphEdit.Text := IntToHex(Entry.Glyph, 5)
      else
        GlyphEdit.Text := '';
      ImageIndexEdit.Value := Entry.ImageIndex;
      SelectedIndexEdit.Value := -1;
      VisibleBox.Checked := Entry.Visible;
      EnabledBox.Checked := Entry.Enabled;
    end
    else
    begin
      CaptionEdit.Text := '';
      GlyphEdit.Text := '';
      ImageIndexEdit.Value := -1;
      SelectedIndexEdit.Value := -1;
      VisibleBox.Checked := False;
      EnabledBox.Checked := False;
    end;
  finally
    FUpdating := False;
  end;
  CaptionEdit.Enabled := Item <> nil;
  GlyphEdit.Enabled := Item <> nil;
  ImageIndexEdit.Enabled := Item <> nil;
  { Only folders have a selected image, and only items can be disabled }
  SelectedIndexEdit.Enabled := Folder <> nil;
  VisibleBox.Enabled := Item <> nil;
  EnabledBox.Enabled := Entry <> nil;
  NewItemButton.Enabled := Item <> nil;
  RemoveButton.Enabled := Item <> nil;
  if Item <> nil then
    Collection := Item.Collection
  else
    Collection := nil;
  UpButton.Enabled := (Item <> nil) and (Item.Index > 0);
  DownButton.Enabled := (Collection <> nil) and (Item.Index < Collection.Count - 1);
  GlyphBox.Invalidate;
  ShowInPreview(Item);
end;

{ Select the folder of a folder or item in the preview, and scroll an item
  into view }

procedure TFolderViewEditorForm.ShowInPreview(Item: TCollectionItem);
var
  Entry: TFolderItem;
  Folder: TFolderBar;
  I: Integer;
begin
  FUpdating := True;
  try
    if Item is TFolderBar then
      FPreview.Selected := TFolderBar(Item)
    else if Item is TFolderItem then
    begin
      Entry := TFolderItem(Item);
      Folder := Entry.Folder;
      FPreview.Selected := Folder;
      if (FPreview.Selected = Folder) and Entry.Visible then
      begin
        if Entry.DisplayRect.Empty then
          Folder.TopIndex := 0;
        I := 0;
        while Entry.DisplayRect.Empty and (I < Folder.Items.Count) do
        begin
          Folder.TopIndex := Folder.TopIndex + 1;
          Inc(I);
        end;
      end;
    end;
  finally
    FUpdating := False;
  end;
end;

{ Clicking a header or an item in the preview selects it in the tree }

procedure TFolderViewEditorForm.PreviewChange(Sender: TObject);
var
  I: Integer;
begin
  if FUpdating or (FPreview.Selected = nil) then
    Exit;
  for I := 0 to FolderTree.Items.Count - 1 do
    if FolderTree.Items[I].Data = Pointer(FPreview.Selected) then
    begin
      FolderTree.Selected := FolderTree.Items[I];
      Exit;
    end;
end;

procedure TFolderViewEditorForm.PreviewItemClick(Sender: TObject; Item: TFolderItem);
var
  I: Integer;
begin
  for I := 0 to FolderTree.Items.Count - 1 do
    if FolderTree.Items[I].Data = Pointer(Item) then
    begin
      FolderTree.Selected := FolderTree.Items[I];
      Exit;
    end;
end;

procedure TFolderViewEditorForm.FolderTreeSelectionChanged(Sender: TObject);
begin
  if FUpdating then
    Exit;
  LoadSelected;
end;

{ A new folder is added after the selected folder }

procedure TFolderViewEditorForm.NewFolderButtonClick(Sender: TObject);
var
  Folder: TFolderBar;
begin
  Folder := SelectedFolder;
  if Folder = nil then
    Folder := FPreview.Folders.Add
  else
    Folder := FPreview.Folders.Insert(Folder.Index + 1);
  Folder.Caption := UniqueCaption('Folder');
  LoadTree(Folder);
  CaptionEdit.SetFocus;
  CaptionEdit.SelectAll;
end;

{ A new item is added after the selected item, or to the end of the selected
  folder }

procedure TFolderViewEditorForm.NewItemButtonClick(Sender: TObject);
var
  Folder: TFolderBar;
  Item: TFolderItem;
begin
  Folder := SelectedFolder;
  if Folder = nil then
    Exit;
  if Selected is TFolderItem then
    Item := Folder.Items.Insert(Selected.Index + 1)
  else
    Item := Folder.Items.Add;
  Item.Caption := UniqueCaption('Item');
  LoadTree(Item);
  CaptionEdit.SetFocus;
  CaptionEdit.SelectAll;
end;

{ After removing a folder or item the one in its place is selected, or the one
  before it, or its folder }

procedure TFolderViewEditorForm.RemoveButtonClick(Sender: TObject);
var
  Item, Next: TCollectionItem;
  Collection: TCollection;
  I: Integer;
begin
  Item := Selected;
  if Item = nil then
    Exit;
  Collection := Item.Collection;
  I := Item.Index;
  Next := nil;
  if I < Collection.Count - 1 then
    Next := Collection.Items[I + 1]
  else if I > 0 then
    Next := Collection.Items[I - 1]
  else if Item is TFolderItem then
    Next := TFolderItem(Item).Folder;
  FolderTree.Selected := nil;
  Item.Free;
  LoadTree(Next);
end;

procedure TFolderViewEditorForm.UpButtonClick(Sender: TObject);
var
  Item: TCollectionItem;
begin
  Item := Selected;
  if (Item = nil) or (Item.Index = 0) then
    Exit;
  Item.Index := Item.Index - 1;
  LoadTree(Item);
end;

procedure TFolderViewEditorForm.DownButtonClick(Sender: TObject);
var
  Item: TCollectionItem;
begin
  Item := Selected;
  if (Item = nil) or (Item.Index = Item.Collection.Count - 1) then
    Exit;
  Item.Index := Item.Index + 1;
  LoadTree(Item);
end;

procedure TFolderViewEditorForm.CaptionEditChange(Sender: TObject);
var
  Item: TCollectionItem;
begin
  if FUpdating then
    Exit;
  Item := Selected;
  if Item is TFolderBar then
    TFolderBar(Item).Caption := CaptionEdit.Text
  else if Item is TFolderItem then
    TFolderItem(Item).Caption := CaptionEdit.Text
  else
    Exit;
  FolderTree.Selected.Text := NodeText(Item);
end;

{ A glyph is typed as the hexadecimal code of a character, such as F0140, and
  may start with $, 0x, or U+. Text which is not a code is not used. }

function TryTextToGlyph(const Text: string; out Glyph: Integer): Boolean;
var
  S: string;
begin
  S := UpperCase(Trim(Text));
  if S = '' then
  begin
    Glyph := 0;
    Exit(True);
  end;
  if (Length(S) > 0) and (S[1] = '$') then
    Delete(S, 1, 1)
  else if (Copy(S, 1, 2) = '0X') or (Copy(S, 1, 2) = 'U+') then
    Delete(S, 1, 2);
  Result := (S <> '') and (Length(S) <= 6) and
    TryStrToInt('$' + S, Glyph) and (Glyph >= 0) and (Glyph <= $10FFFF);
end;

procedure TFolderViewEditorForm.GlyphEditChange(Sender: TObject);
var
  Item: TCollectionItem;
  Glyph: Integer;
begin
  if FUpdating then
    Exit;
  if not TryTextToGlyph(GlyphEdit.Text, Glyph) then
    Exit;
  Item := Selected;
  if Item is TFolderBar then
    TFolderBar(Item).Glyph := Glyph
  else if Item is TFolderItem then
    TFolderItem(Item).Glyph := Glyph;
  GlyphBox.Invalidate;
end;

procedure TFolderViewEditorForm.GlyphBoxPaint(Sender: TObject);
var
  Glyph: Integer;
  Style: TTextStyle;
  R: TRect;
begin
  R := GlyphBox.ClientRect;
  GlyphBox.Canvas.Brush.Style := bsSolid;
  GlyphBox.Canvas.Brush.Color := clWindow;
  GlyphBox.Canvas.Pen.Color := clBtnShadow;
  GlyphBox.Canvas.Rectangle(R);
  if (not TryTextToGlyph(GlyphEdit.Text, Glyph)) or (Glyph = 0) then
    Exit;
  Style := GlyphBox.Canvas.TextStyle;
  Style.Alignment := taCenter;
  Style.Layout := tlCenter;
  Style.SingleLine := True;
  GlyphBox.Canvas.Brush.Style := bsClear;
  GlyphBox.Canvas.Font.Name := GlyphFont;
  GlyphBox.Canvas.Font.Color := clWindowText;
  GlyphBox.Canvas.Font.Height := -((R.Bottom - R.Top) * 3 div 4);
  GlyphBox.Canvas.TextRect(R, R.Left, R.Top, UnicodeToUTF8(Cardinal(Glyph)), Style);
end;

procedure TFolderViewEditorForm.ImageIndexEditChange(Sender: TObject);
var
  Item: TCollectionItem;
begin
  if FUpdating then
    Exit;
  Item := Selected;
  if Item is TFolderBar then
    TFolderBar(Item).ImageIndex := ImageIndexEdit.Value
  else if Item is TFolderItem then
    TFolderItem(Item).ImageIndex := ImageIndexEdit.Value;
end;

procedure TFolderViewEditorForm.SelectedIndexEditChange(Sender: TObject);
begin
  if FUpdating then
    Exit;
  if Selected is TFolderBar then
    TFolderBar(Selected).SelectedIndex := SelectedIndexEdit.Value;
end;

procedure TFolderViewEditorForm.VisibleBoxChange(Sender: TObject);
var
  Item: TCollectionItem;
begin
  if FUpdating then
    Exit;
  Item := Selected;
  if Item is TFolderBar then
    TFolderBar(Item).Visible := VisibleBox.Checked
  else if Item is TFolderItem then
    TFolderItem(Item).Visible := VisibleBox.Checked;
  { A folder which is shown again is selected in the preview }
  ShowInPreview(Item);
end;

procedure TFolderViewEditorForm.EnabledBoxChange(Sender: TObject);
begin
  if FUpdating then
    Exit;
  if Selected is TFolderItem then
    TFolderItem(Selected).Enabled := EnabledBox.Checked;
end;

end.
