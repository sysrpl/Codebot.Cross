(********************************************************)
(*                                                      *)
(*  Codebot Pascal Library                              *)
(*  http://cross.codebot.org                            *)
(*  Modified October 2026                               *)
(*                                                      *)
(********************************************************)

{ <include docs/codebot.design.editors.txt> }
unit Codebot.Design.Editors;

{$i ../codebot/codebot.inc}

interface

uses
  SysUtils, Classes, Graphics, Controls, PropEdits, GraphPropEdits, ComponentEditors,
  ProjectIntf, LazIDEIntf, TypInfo,
  Codebot.Graphics,
  Codebot.Graphics.Types,
  Codebot.Controls.Containers,
  Codebot.Controls.Extras,
  Codebot.Controls.Panes,
  Codebot.Text.Store,
  Codebot.Design.SurfaceBitmapEditor,
  Codebot.Design.ImageListEditor,
  Codebot.Design.TextStorageEditor,
  Codebot.Design.InspectorEditor,
  Codebot.Design.FolderViewEditor,
  Codebot.Controls.Inspector,
  { Registers the standard kinds of inspector editor in the IDE }
  Codebot.Controls.Inspector.Editors;

{ TImageStripIndexPropertyEditor }

type
  TImageStripIndexPropertyEditor = class(TIntegerPropertyEditor)
  private
    FImages: TImageStrip;
    FFont: IFont;
    FBrush: IBrush;
  public
    procedure Activate; override;
    procedure Deactivate; override;
    function GetAttributes: TPropertyAttributes; override;
    procedure GetValues(Proc: TGetStrProc); override;
    procedure ListDrawValue(const AValue: string; Index: Integer;
      ACanvas: TCanvas; const ARect: TRect; AState: TPropEditDrawState); override;
    procedure ListMeasureHeight(const AValue: string; Index: Integer;
      ACanvas:TCanvas; var AHeight: Integer); override;
  end;

{ TThemeNamePropertyEditor }

  TThemeNamePropertyEditor = class(TStringPropertyEditor)
  public
    function GetAttributes: TPropertyAttributes; override;
    procedure GetValues(Proc: TGetStrProc); override;
  end;

{ TSurfaceBitmapPropertyEditor }

  TSurfaceBitmapPropertyEditor = class(TClassPropertyEditor)
  public
    procedure Edit; override;
    function GetAttributes: TPropertyAttributes; override;
  end;

{ TTextItemsPropertyEditor opens the text storage editor from the Items
  property of a TTextStorage }

  TTextItemsPropertyEditor = class(TClassPropertyEditor)
  public
    procedure Edit; override;
    function GetAttributes: TPropertyAttributes; override;
  end;

{ TAdvancedColorPropertyEditor replaces the color dialog of the default TColor
  property editor with a TAdvancedColorDialog. The custom colors are kept in
  the Lazarus configuration directory. }

  TAdvancedColorPropertyEditor = class(TColorPropertyEditor)
  public
    procedure Edit; override;
  end;

{ TSizingPanelEditor }

  TSizingPanelEditor = class(TComponentEditor)
  public
    procedure Edit; override;
    procedure ExecuteVerb(Index: Integer); override;
    function GetVerb(Index: Integer): string; override;
    function GetVerbCount: Integer; override;
  end;

{ TRenderImageEditor }

  TRenderImageEditor = class(TComponentEditor)
  public
    procedure Edit; override;
    procedure ExecuteVerb(Index: Integer); override;
    function GetVerb(Index: Integer): string; override;
    function GetVerbCount: Integer; override;
  end;

{ TImageStripEditor }

  TImageStripEditor = class(TComponentEditor)
  public
    procedure Edit; override;
    procedure ExecuteVerb(Index: Integer); override;
    function GetVerb(Index: Integer): string; override;
    function GetVerbCount: Integer; override;
  end;

{ TTextStorageComponentEditor opens the text storage editor when a
  TTextStorage is double clicked or from its context menu }

  TTextStorageComponentEditor = class(TComponentEditor)
  public
    procedure Edit; override;
    procedure ExecuteVerb(Index: Integer); override;
    function GetVerb(Index: Integer): string; override;
    function GetVerbCount: Integer; override;
  end;

{ TInspectorEditorsPropertyEditor opens the inspector editors dialog from the
  Editors property of a TInspector }

  TInspectorEditorsPropertyEditor = class(TClassPropertyEditor)
  public
    procedure Edit; override;
    function GetAttributes: TPropertyAttributes; override;
  end;

{ TInspectorRequirements adds the unit of the standard inspector editors to
  the uses clause of a form when a TInspector is placed on it, so the kinds of
  its rows are registered when the program runs }

  TInspectorRequirements = class(TComponentRequirements)
  public
    procedure RequiredUnits(Units: TStrings); override;
  end;

{ TInspectorComponentEditor opens the inspector editors dialog when a
  TInspector is double clicked or from its context menu }

  TInspectorComponentEditor = class(TComponentEditor)
  public
    procedure Edit; override;
    procedure ExecuteVerb(Index: Integer); override;
    function GetVerb(Index: Integer): string; override;
    function GetVerbCount: Integer; override;
  end;

{ TPaneControlEditor adds, shows, moves, and deletes the panes of a
  TPaneControl from its context menu, or the context menu of one of its panes }

  TPaneControlEditor = class(TComponentEditor)
  private
    function PaneControl: TCustomPaneControl;
    procedure NewPane;
    procedure MovePane(Delta: Integer);
    procedure DeletePane;
  public
    procedure ExecuteVerb(Index: Integer); override;
    function GetVerb(Index: Integer): string; override;
    function GetVerbCount: Integer; override;
  end;

{ TFolderBarsPropertyEditor opens the folder view designer from the Folders
  property of a TFolderView }

  TFolderBarsPropertyEditor = class(TClassPropertyEditor)
  public
    procedure Edit; override;
    function GetAttributes: TPropertyAttributes; override;
  end;

{ TFolderViewEditor opens the folder view designer when a TFolderView is
  double clicked or from its context menu, and shows the next and previous
  folders }

  TFolderViewEditor = class(TComponentEditor)
  public
    procedure Edit; override;
    procedure ExecuteVerb(Index: Integer); override;
    function GetVerb(Index: Integer): string; override;
    function GetVerbCount: Integer; override;
  end;

{ When the active pane of a pane control changes in the form designer and a
  selected component is on the pane which was hidden, select the pane which is
  shown instead, or the pane control if no pane is shown. The registration
  unit sets PaneDesignChange of Codebot.Controls.Panes to this routine. }
procedure PaneDesignChanged(PaneControl: TCustomPaneControl;
  OldPane, NewPane: TPaneSheet);

implementation

uses
  Codebot.Forms.ColorDialog;

{ TAdvancedColorPropertyEditor }

{ The custom colors file in the Lazarus configuration directory, ~/.lazarus on
  Linux and %LOCALAPPDATA%\lazarus on Windows unless the IDE was started with
  another --primary-config-path }

function CustomColorsFile: string;
begin
  Result := '';
  if LazarusIDE <> nil then
    Result := LazarusIDE.GetPrimaryConfigPath;
  if Result = '' then
    Exit;
  Result := IncludeTrailingPathDelimiter(Result) + 'codebot_customcolors.txt';
end;

procedure TAdvancedColorPropertyEditor.Edit;
var
  Dialog: TAdvancedColorDialog;
begin
  Dialog := TAdvancedColorDialog.Create(nil);
  try
    Dialog.Color := TColor(GetOrdValue);
    { An empty name makes the dialog use its own default file }
    Dialog.CustomColorsFile := CustomColorsFile;
    { A TColor has no alpha, the alpha picked in the dialog is ignored }
    if Dialog.Execute then
      SetOrdValue(Dialog.Color);
  finally
    Dialog.Free;
  end;
end;

{ TImageStripIndexPropertyEditor }

procedure TImageStripIndexPropertyEditor.Activate;
var
  Obj: TObject;
begin
  inherited Activate;
  Obj := GetComponent(0);
  Obj := GetObjectProp(Obj, 'Images');
  if Obj is TImageStrip then
    FImages := Obj as TImageStrip;
end;

procedure TImageStripIndexPropertyEditor.Deactivate;
begin
  FImages := nil;
  FFont := nil;
  FBrush := nil;
  inherited Deactivate;
end;

function TImageStripIndexPropertyEditor.GetAttributes: TPropertyAttributes;
begin
  Result := [paValueList, paNotNestable, paCustomDrawn];
end;

procedure TImageStripIndexPropertyEditor.GetValues(Proc: TGetStrProc);
var
  I: Integer;
begin
  Proc('-1');
  if FImages <> nil then
    for I := 0 to FImages.Count - 1 do
      Proc(IntToStr(I));
end;

procedure TImageStripIndexPropertyEditor.ListDrawValue(const AValue: string; Index: Integer;
  ACanvas: TCanvas; const ARect: TRect; AState: TPropEditDrawState);
var
  Surface: ISurface;
  C: TColorB;
  R: TRectI;
begin
  if (FImages <> nil) and (pedsInComboList in AState) and not (pedsInEdit in AState) then
  begin
    Surface := NewSurface(ACanvas);
    R := ARect;
    if pedsSelected in AState then
    begin
      C := clHighlight;
      Surface.FillRect(NewBrush(C.Blend(clWindow, 0.3)), R);
      Surface.StrokeRect(NewPen(C), R);
    end
    else
      Surface.FillRect(FBrush, R);
    if Index < 1 then
    begin
      R.Left := R.Height;
      R.Inflate(-6, 0);
      Surface.TextOut(FFont, 'No image', R, drLeft);
    end
    else
    begin
      FImages.Draw(Surface, Index - 1, 2, R.MidPoint.Y - FImages.Size div 2);
      R.Left := R.Height;
      R.Inflate(-6, 0);
      Surface.TextOut(FFont, IntToStr(Index - 1), R, drLeft);
    end;
  end
  else
    inherited ListDrawValue(AValue, Index, ACanvas, ARect, AState);
end;

procedure TImageStripIndexPropertyEditor.ListMeasureHeight(
  const AValue: string; Index: Integer; ACanvas: TCanvas; var AHeight: Integer);
begin
  if (Index > -1) and (FImages <> nil) then
  begin
    AHeight := FImages.Size + 6;
    if AHeight < 20 then
      AHeight := 20;
    if FFont = nil then
    begin
      FFont := NewFont(ACanvas.Font);
      FFont.Color := clWindowText;
    end;
    if FBrush = nil then
      FBrush := NewBrush(clWindow);
  end;
end;

{ TThemeNamePropertyEditor }

function TThemeNamePropertyEditor.GetAttributes: TPropertyAttributes;
begin
  Result := inherited GetAttributes;
  Result := Result + [paValueList];
end;

procedure TThemeNamePropertyEditor.GetValues(Proc: TGetStrProc);
var
  S: TStrings;
  I: Integer;
begin
  S := TStringList.Create;
  try
    ThemeNames(S);
    for I := 0 to S.Count - 1 do
      Proc(S[I]);
  finally
    S.Free;
  end;
end;

{ TSurfaceBitmapPropertyEditor }

function TSurfaceBitmapPropertyEditor.GetAttributes: TPropertyAttributes;
begin
  Result := [paDialog, paRevertable, paReadOnly];
end;

procedure TSurfaceBitmapPropertyEditor.Edit;
var
  Bitmap: TSurfaceBitmap;
begin
  Bitmap := TSurfaceBitmap(GetObjectValue(TSurfaceBitmap));
  if Bitmap <> nil then
  begin
    if EditSurfaceBitmap(Bitmap) then
      Modified;
    if GlobalDesignHook <> nil then
      GlobalDesignHook.AddDependency(Bitmap.ClassType, '');
  end;
end;

{ TTextItemsPropertyEditor }

function TTextItemsPropertyEditor.GetAttributes: TPropertyAttributes;
begin
  Result := [paDialog, paReadOnly];
end;

procedure TTextItemsPropertyEditor.Edit;
var
  Obj: TPersistent;
begin
  Obj := GetComponent(0);
  if (Obj is TTextStorage) and EditTextStorage(TTextStorage(Obj)) then
    Modified;
end;

{ TSizingPanelEditor }

function TSizingPanelEditor.GetVerb(Index: Integer): string;
begin
  Result := 'Arrange controls';
end;

function TSizingPanelEditor.GetVerbCount: Integer;
begin
  Result := 1;
end;

procedure TSizingPanelEditor.Edit;
var
  Panel: TSizingPanel;
begin
  if Component is TSizingPanel then
  begin
    Panel := Component as TSizingPanel;
    Panel.ArrangeControls;
    Designer.Modified;
  end;
end;

procedure TSizingPanelEditor.ExecuteVerb(Index: Integer);
begin
  Edit;
end;

{ TRenderImageEditor }

function TRenderImageEditor.GetVerb(Index: Integer): string;
begin
  Result := 'Edit render image ...';
end;

function TRenderImageEditor.GetVerbCount: Integer;
begin
  Result := 1;
end;

procedure TRenderImageEditor.Edit;
var
  Image: TDrawImage;
begin
  if Component is TDrawImage then
  begin
    Image := Component as TDrawImage;
    if EditRenderImage(Image) then
      Modified;
    if GlobalDesignHook <> nil then
      GlobalDesignHook.AddDependency(Image.ClassType, '');
  end;
end;

procedure TRenderImageEditor.ExecuteVerb(Index: Integer);
begin
  Edit;
end;

{ TImageStripEditor }

function TImageStripEditor.GetVerb(Index: Integer): string;
begin
  Result := 'Edit images ...';
end;

function TImageStripEditor.GetVerbCount: Integer;
begin
  Result := 1;
end;

procedure TImageStripEditor.Edit;
var
  Images: TImageStrip;
begin
  if Component is TImageStrip then
  begin
    Images := Component as TImageStrip;
    if EditImageStrip(Images) then
      Designer.Modified;
  end;
end;

procedure TImageStripEditor.ExecuteVerb(Index: Integer);
begin
  Edit;
end;

{ TTextStorageComponentEditor }

function TTextStorageComponentEditor.GetVerb(Index: Integer): string;
begin
  Result := 'Edit items ...';
end;

function TTextStorageComponentEditor.GetVerbCount: Integer;
begin
  Result := 1;
end;

procedure TTextStorageComponentEditor.Edit;
begin
  if (Component is TTextStorage) and EditTextStorage(TTextStorage(Component)) then
    Designer.Modified;
end;

procedure TTextStorageComponentEditor.ExecuteVerb(Index: Integer);
begin
  Edit;
end;

{ TInspectorEditorsPropertyEditor }

function TInspectorEditorsPropertyEditor.GetAttributes: TPropertyAttributes;
begin
  Result := [paDialog, paReadOnly];
end;

procedure TInspectorEditorsPropertyEditor.Edit;
var
  Obj: TPersistent;
begin
  Obj := GetComponent(0);
  if (Obj is TCustomInspector) and EditInspectorEditors(TCustomInspector(Obj)) then
    Modified;
end;

{ TInspectorRequirements }

procedure TInspectorRequirements.RequiredUnits(Units: TStrings);
begin
  Units.Add('Codebot.Controls.Inspector.Editors');
end;

{ TInspectorComponentEditor }

function TInspectorComponentEditor.GetVerb(Index: Integer): string;
begin
  Result := 'Editors Designer ...';
end;

function TInspectorComponentEditor.GetVerbCount: Integer;
begin
  Result := 1;
end;

procedure TInspectorComponentEditor.Edit;
begin
  if (Component is TCustomInspector) and EditInspectorEditors(TCustomInspector(Component)) then
    Designer.Modified;
end;

procedure TInspectorComponentEditor.ExecuteVerb(Index: Integer);
begin
  Edit;
end;

{ PaneDesignChanged }

procedure PaneDesignChanged(PaneControl: TCustomPaneControl;
  OldPane, NewPane: TPaneSheet);
var
  Selection: TPersistentSelectionList;
  Item: TPersistent;
  Hidden: Boolean;
  I: Integer;
begin
  { A pane which is being deleted is taken out of the selection by the IDE }
  if (GlobalDesignHook = nil) or (OldPane = nil) or
    (csDestroying in OldPane.ComponentState) then
    Exit;
  Hidden := False;
  Selection := TPersistentSelectionList.Create;
  try
    GlobalDesignHook.GetSelection(Selection);
    for I := 0 to Selection.Count - 1 do
    begin
      Item := Selection[I];
      if (Item = OldPane) or ((Item is TControl) and
        OldPane.ContainsControl(TControl(Item))) then
      begin
        Hidden := True;
        Break;
      end;
    end;
  finally
    Selection.Free;
  end;
  if not Hidden then
    Exit;
  if NewPane <> nil then
    GlobalDesignHook.SelectOnlyThis(NewPane)
  else
    GlobalDesignHook.SelectOnlyThis(PaneControl);
end;

{ TPaneControlEditor }

function TPaneControlEditor.PaneControl: TCustomPaneControl;
begin
  if Component is TCustomPaneControl then
    Result := TCustomPaneControl(Component)
  else if Component is TPaneSheet then
    Result := TPaneSheet(Component).PaneControl
  else
    Result := nil;
end;

{ A new pane is owned by the form, named like other new components, and shown }

procedure TPaneControlEditor.NewPane;
var
  Hook: TPropertyEditorHook;
  P: TCustomPaneControl;
  S: TPaneSheet;
  N: string;
begin
  P := PaneControl;
  if (P = nil) or (not GetHook(Hook)) then
    Exit;
  S := TPaneSheet.Create(P.Owner);
  N := GetDesigner.CreateUniqueComponentName(S.ClassName);
  S.Name := N;
  S.Caption := N;
  S.Parent := P;
  P.ActivePane := S;
  Hook.PersistentAdded(S, True);
  Modified;
end;

procedure TPaneControlEditor.MovePane(Delta: Integer);
var
  P: TCustomPaneControl;
begin
  P := PaneControl;
  if (P = nil) or (P.ActivePane = nil) then
    Exit;
  P.ActivePane.PaneIndex := P.ActivePane.PaneIndex + Delta;
  Modified;
end;

procedure TPaneControlEditor.DeletePane;
var
  Hook: TPropertyEditorHook;
  P: TCustomPaneControl;
  S: TPersistent;
begin
  P := PaneControl;
  if (P = nil) or (P.ActivePane = nil) or (not GetHook(Hook)) then
    Exit;
  S := P.ActivePane;
  Hook.DeletePersistent(S);
end;

function TPaneControlEditor.GetVerb(Index: Integer): string;
begin
  case Index of
    0: Result := 'New Pane';
    1: Result := 'Next Pane';
    2: Result := 'Previous Pane';
    3: Result := 'Move Pane Left';
    4: Result := 'Move Pane Right';
    5: Result := 'Delete Pane';
  else
    Result := '';
  end;
end;

function TPaneControlEditor.GetVerbCount: Integer;
begin
  Result := 6;
end;

procedure TPaneControlEditor.ExecuteVerb(Index: Integer);
var
  P: TCustomPaneControl;
begin
  P := PaneControl;
  if P = nil then
    Exit;
  case Index of
    0: NewPane;
    1: P.NextPane;
    2: P.PriorPane;
    3: MovePane(-1);
    4: MovePane(1);
    5: DeletePane;
  end;
end;

{ TFolderBarsPropertyEditor }

function TFolderBarsPropertyEditor.GetAttributes: TPropertyAttributes;
begin
  Result := [paDialog, paReadOnly];
end;

procedure TFolderBarsPropertyEditor.Edit;
var
  Obj: TPersistent;
begin
  Obj := GetComponent(0);
  if (Obj is TCustomFolderView) and EditFolderView(TCustomFolderView(Obj)) then
    Modified;
end;

{ TFolderViewEditor }

function TFolderViewEditor.GetVerb(Index: Integer): string;
begin
  case Index of
    0: Result := 'Folder View Designer ...';
    1: Result := 'Next Folder';
    2: Result := 'Previous Folder';
  else
    Result := '';
  end;
end;

function TFolderViewEditor.GetVerbCount: Integer;
begin
  Result := 3;
end;

procedure TFolderViewEditor.Edit;
begin
  if (Component is TCustomFolderView) and EditFolderView(TCustomFolderView(Component)) then
    Designer.Modified;
end;

procedure TFolderViewEditor.ExecuteVerb(Index: Integer);
var
  V: TCustomFolderView;
begin
  if not (Component is TCustomFolderView) then
    Exit;
  V := TCustomFolderView(Component);
  case Index of
    0: Edit;
    1: V.NextFolder;
    2: V.PriorFolder;
  end;
end;

end.
