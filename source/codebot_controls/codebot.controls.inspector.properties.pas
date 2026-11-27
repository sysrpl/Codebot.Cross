(********************************************************)
(*                                                      *)
(*  Codebot Pascal Library                              *)
(*  http://cross.codebot.org                            *)
(*  Modified October 2026                               *)
(*                                                      *)
(********************************************************)

{ <include docs/codebot.controls.inspector.properties.txt> }
unit Codebot.Controls.Inspector.Properties;

{$i ../codebot/codebot.inc}

interface

uses
  Classes, SysUtils, TypInfo, Graphics, Forms,
  Codebot.Controls.Inspector,
  Codebot.Controls.Inspector.Editors;

type
{ TPropertyRow is how a property is shown in a row of a property inspector.

  prString is text, prChar a single character, prInteger a whole number, and
  prLargeInteger a whole number too large for an integer editor, typed as text.
  prColor is a color, prFloat a number, prMoney a currency, prDate a date, and
  prDateTime a date which keeps its time when the date is changed. prEnum is
  a name picked from an enumeration, prBoolean is True or False, prSet is a
  set with a prMember row for each of its members. prFont, prStrings,
  prPicture, and prGraphic are objects edited with dialogs, prComponent is a
  component picked by name, and prObject is any other object, shown by its
  class name with its properties nested under it. }

  TPropertyRow = (prString, prChar, prInteger, prLargeInteger, prColor,
    prFloat, prMoney, prDate, prDateTime, prEnum, prBoolean, prSet, prMember,
    prFont, prStrings, prPicture, prGraphic, prComponent, prObject);

{ TPropertyNode ties a row of a property inspector to the property it edits.
  It is held in the Data of the row. }

  TPropertyNode = class
  public
    { The node of the object property holding the property, or nil for a
      property of the inspected object }
    Container: TPropertyNode;
    { The path of names of the property, such as Font.Color. A member of a set
      has the path of its set. }
    Path: string;
    { The type information of the property }
    PropInfo: PPropInfo;
    { How the property is shown }
    Row: TPropertyRow;
    { The ordinal of the member of a set shown by a prMember row }
    Member: Integer;
    { The object or graphic the row showed last, used to tell when it is
      replaced }
    Seen: Pointer;
  end;

{ TFilterPropertyEvent is invoked for each property before its row is added.
  Instance is the object which has the property, Path is its path of names,
  such as Font.Color, and setting Accept to false leaves the property out. }

  TFilterPropertyEvent = procedure(Sender: TObject; Instance: TObject;
    const Path: string; PropInfo: PPropInfo; var Accept: Boolean) of object;

{ TPropertyChangedEvent is invoked after the value of a row is written to its
  property. Instance is the object which has the property, and Path is its
  path of names, such as Font.Color. }

  TPropertyChangedEvent = procedure(Sender: TObject; Instance: TObject;
    const Path: string; PropInfo: PPropInfo) of object;

{ TPropertyOrder chooses whether the rows of a property inspector are sorted
  by name or are in the order the properties are declared }

  TPropertyOrder = (poAlphabetical, poDeclared);

{ TCustomPropertyInspector is an inspector which shows the published
  properties of an object. Set Instance to any object, and a row is added for
  each property which can be read. Objects such as Font have their properties
  nested under them, and sets have a True or False row nested for each member.
  When a value is accepted it is written to the property, then every row reads
  its value again, as writing one property can change others.

  Only classes compiled with $M+, such as TPersistent and its descendants,
  have published properties, so other objects show no rows. The inspector is
  not notified when the object is destroyed, so set Instance to nil before
  destroying it.
  See also
  <link Overview.Codebot.Controls.Inspector.Properties.TCustomPropertyInspector, TCustomPropertyInspector members> }

  TCustomPropertyInspector = class(TCustomInspector)
  private
    FInstance: TObject;
    FNodes: TList;
    FOrder: TPropertyOrder;
    FTypedSets: Boolean;
    FWriting: Integer;
    FStale: Boolean;
    FRefreshQueued: Boolean;
    FOnFilterProperty: TFilterPropertyEvent;
    FOnPropertyChanged: TPropertyChangedEvent;
    procedure ClearNodes;
    function NodeInstance(Node: TPropertyNode): TObject;
    function ReferenceOwner: TComponent;
    function ReferenceName(Component: TComponent): string;
    function FindRow(Instance: TObject; PropInfo: PPropInfo; out Row: TPropertyRow): Boolean;
    procedure AddProperties(Editors: TInspectorEditors; Instance: TObject;
      Container: TPropertyNode; const Prefix: string; Depth: Integer; Visited: TList);
    procedure AddMembers(Editor: TInspectorEditor; Node: TPropertyNode);
    procedure SetupRow(Editor: TInspectorEditor; Instance: TObject);
    function ReadRow(Editor: TInspectorEditor): Boolean;
    function ReadRows(Editors: TInspectorEditors): Boolean;
    procedure WriteRow(Editor: TInspectorEditor);
    procedure UpdateValues;
    procedure Rebuild(KeepState: Boolean);
    procedure QueueRefresh;
    procedure AsyncRefresh(Data: PtrInt);
    procedure SetInstance(Value: TObject);
    procedure SetOrder(Value: TPropertyOrder);
    procedure SetTypedSets(Value: Boolean);
  protected
    { Write the value of an accepted row to its property. If the property
      raises an exception the row is restored and OnInvalidValue is invoked. }
    procedure EditorValidated(Editor: TInspectorEditor); override;
    { Invoke OnFilterProperty }
    procedure DoFilterProperty(Instance: TObject; const Path: string;
      PropInfo: PPropInfo; var Accept: Boolean); virtual;
    { Invoke OnPropertyChanged }
    procedure DoPropertyChanged(Instance: TObject; const Path: string;
      PropInfo: PPropInfo); virtual;
    { Whether the rows are sorted by name or in the order the properties are
      declared }
    property Order: TPropertyOrder read FOrder write SetOrder default poAlphabetical;
    { When true the row of a set also accepts typed text, such as
      [akLeft,akTop]. The members can always be changed with their nested
      rows. }
    property TypedSets: Boolean read FTypedSets write SetTypedSets default False;
    { OnFilterProperty is invoked for each property before its row is added,
      and can leave the property out }
    property OnFilterProperty: TFilterPropertyEvent read FOnFilterProperty write FOnFilterProperty;
    { OnPropertyChanged is invoked after a value is written to a property }
    property OnPropertyChanged: TPropertyChangedEvent read FOnPropertyChanged write FOnPropertyChanged;
  public
    { Create a new property inspector }
    constructor Create(AOwner: TComponent); override;
    { Destroy the inspector and its rows }
    destructor Destroy; override;
    { Build the rows again from the properties of Instance, keeping the rows
      which are expanded and the selected row. Use it after properties are
      changed outside of the inspector. }
    procedure Refresh;
    { The object whose properties are shown, or nil }
    property Instance: TObject read FInstance write SetInstance;
  end;

{ TPropertyInspector publishes the properties of TCustomPropertyInspector }

  TPropertyInspector = class(TCustomPropertyInspector)
  public
    property Selected;
    property Text;
  published
    property Align;
    property Anchors;
    property AutoPopup;
    property BorderSpacing;
    property BorderStyle;
    property CharCase;
    property Color;
    property Constraints;
    property DragCursor;
    property DragKind;
    property DragMode;
    property Enabled;
    property ExpandChildren;
    property Font;
    property IncrementalSearch;
    property ItemIndex;
    property Order;
    property ParentColor;
    property ParentFont;
    property ParentShowHint;
    property PopupMenu;
    property ReadOnly;
    property ShowHint;
    property SplitPos;
    property Style;
    property TabOrder;
    property TabStop;
    property TypedSets;
    property Visible;
    property WantEnter;
    property OnClick;
    property OnContextPopup;
    property OnDblClick;
    property OnDragDrop;
    property OnDragOver;
    property OnEndDrag;
    property OnEnter;
    property OnExit;
    property OnFilterProperty;
    property OnInvalidValue;
    property OnKeyDown;
    property OnKeyPress;
    property OnKeyUp;
    property OnMouseDown;
    property OnMouseMove;
    property OnMouseUp;
    property OnPropertyChanged;
    property OnResize;
    property OnSelectItem;
    property OnStartDrag;
  end;

implementation

uses
  DateUtils,
  Codebot.Graphics;

resourcestring
  SNoInstance = 'The object holding %s is gone';
  SInvalidProperty = '%s is not a value of %s';

const
  { The deepest objects are nested under the inspected object }
  MaxNesting = 4;
  { The kind of editor of each kind of row }
  RowKinds: array[TPropertyRow] of TEditorKind = (
    ekString, ekString, ekInteger, ekString, ekColorGrid,
    ekFloat, ekMoney, ekDate, ekDate, ekPicklist, ekBoolean, ekString, ekBoolean,
    ekFont, ekStrings, ekImage, ekImage, ekPicklist, ekString);

{ Sort a list of properties by name }

procedure SortProperties(List: PPropList; Count: Integer);
var
  P: PPropInfo;
  I, J: Integer;
begin
  for I := 1 to Count - 1 do
  begin
    P := List^[I];
    J := I - 1;
    while (J >= 0) and (CompareText(List^[J]^.Name, P^.Name) > 0) do
    begin
      List^[J + 1] := List^[J];
      Dec(J);
    end;
    List^[J + 1] := P;
  end;
end;

{ Read an object property, returning nil if its getter raises an exception }

function ObjectValue(Instance: TObject; PropInfo: PPropInfo): TObject;
begin
  try
    Result := GetObjectProp(Instance, PropInfo);
  except
    Result := nil;
  end;
end;

{ The path of names of a row, such as Font.Color }

function EditorPath(Editor: TInspectorEditor): string;
var
  P: TInspectorEditor;
begin
  Result := Editor.Name;
  P := Editor.Parent;
  while P <> nil do
  begin
    Result := P.Name + '.' + Result;
    P := P.Parent;
  end;
end;

{ Add the expanded state of each row with nested rows to a list of path=1 or
  path=0 }

procedure SaveExpanded(Editors: TInspectorEditors; const Prefix: string;
  States: TStrings);
var
  E: TInspectorEditor;
  I: Integer;
begin
  for I := 0 to Editors.Count - 1 do
  begin
    E := Editors[I];
    if E.HasChildren then
    begin
      States.Add(Prefix + E.Name + '=' + IntToStr(Ord(E.Expanded)));
      SaveExpanded(E.Children, Prefix + E.Name + '.', States);
    end;
  end;
end;

{ Expand or collapse the rows found in a list made by SaveExpanded }

procedure LoadExpanded(Editors: TInspectorEditors; const Prefix: string;
  States: TStrings);
var
  E: TInspectorEditor;
  I, J: Integer;
begin
  for I := 0 to Editors.Count - 1 do
  begin
    E := Editors[I];
    if E.HasChildren then
    begin
      J := States.IndexOfName(Prefix + E.Name);
      if J > -1 then
        E.Expanded := States.ValueFromIndex[J] = '1';
      LoadExpanded(E.Children, Prefix + E.Name + '.', States);
    end;
  end;
end;

{ Show a graphic in an image editor, or nothing if it is nil or empty }

procedure ShowGraphic(Editor: TImageInspectorEditor; Graphic: TGraphic);
var
  B: TSurfaceBitmap;
begin
  if (Graphic = nil) or Graphic.Empty then
  begin
    Editor.Text := '';
    Exit;
  end;
  B := TSurfaceBitmap.Create;
  try
    B.Assign(Graphic);
    Editor.Image := B;
  finally
    B.Free;
  end;
end;

{ TCustomPropertyInspector }

constructor TCustomPropertyInspector.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FNodes := TList.Create;
  FOrder := poAlphabetical;
end;

destructor TCustomPropertyInspector.Destroy;
begin
  Application.RemoveAsyncCalls(Self);
  FInstance := nil;
  inherited Destroy;
  { The rows are destroyed by now, so their nodes can go }
  ClearNodes;
  FNodes.Free;
end;

procedure TCustomPropertyInspector.ClearNodes;
var
  I: Integer;
begin
  for I := 0 to FNodes.Count - 1 do
    TObject(FNodes[I]).Free;
  FNodes.Clear;
end;

{ The object which has the property of a node, found again from the inspected
  object each time, as an object holding it may have been replaced }

function TCustomPropertyInspector.NodeInstance(Node: TPropertyNode): TObject;
begin
  if Node.Container = nil then
    Result := FInstance
  else
  begin
    Result := NodeInstance(Node.Container);
    if Result <> nil then
      Result := ObjectValue(Result, Node.Container.PropInfo);
  end;
end;

{ The component whose components can be picked for a component property. It
  is the owner of the inspected component, unless the inspected component is
  a form or data module, which owns the components placed on it. }

function TCustomPropertyInspector.ReferenceOwner: TComponent;
begin
  if (FInstance is TCustomForm) or (FInstance is TDataModule) then
    Result := TComponent(FInstance)
  else if FInstance is TComponent then
    Result := TComponent(FInstance).Owner
  else
    Result := nil;
end;

{ The name a component is shown by. A component with another owner is shown
  with the name of its owner, such as DataModule1.ImageList1. }

function TCustomPropertyInspector.ReferenceName(Component: TComponent): string;
begin
  Result := Component.Name;
  if (Component.Owner <> nil) and (Component.Owner <> ReferenceOwner) and
    (Component.Owner.Name <> '') then
    Result := Component.Owner.Name + '.' + Result;
  if Result = '' then
    Result := '(' + Component.ClassName + ')';
end;

{ Choose how a property is shown, returning false for kinds of properties
  which are not shown, such as events }

function TCustomPropertyInspector.FindRow(Instance: TObject; PropInfo: PPropInfo;
  out Row: TPropertyRow): Boolean;
var
  T: PTypeInfo;
  C: TClass;
  O: TObject;
begin
  Result := True;
  Row := prString;
  T := PropInfo^.PropType;
  case T^.Kind of
    tkSString, tkLString, tkAString, tkWString, tkUString:
      Row := prString;
    tkChar, tkWChar, tkUChar:
      Row := prChar;
    tkBool:
      Row := prBoolean;
    tkEnumeration:
      if T = TypeInfo(Boolean) then
        Row := prBoolean
      else
        Row := prEnum;
    tkInteger:
      if T = TypeInfo(Graphics.TColor) then
        Row := prColor
      else if GetTypeData(T)^.OrdType = otULong then
        Row := prLargeInteger
      else
        Row := prInteger;
    tkInt64, tkQWord:
      Row := prLargeInteger;
    tkFloat:
      if T = TypeInfo(TDate) then
        Row := prDate
      else if T = TypeInfo(TDateTime) then
        Row := prDateTime
      else if GetTypeData(T)^.FloatType = ftCurr then
        Row := prMoney
      else
        Row := prFloat;
    tkSet:
      Row := prSet;
    tkClass:
      begin
        C := GetTypeData(T)^.ClassType;
        if C.InheritsFrom(TFont) then
          Row := prFont
        else if C.InheritsFrom(TStrings) then
          Row := prStrings
        else if C.InheritsFrom(TPicture) then
          Row := prPicture
        else if C.InheritsFrom(TGraphic) then
          Row := prGraphic
        else if C.InheritsFrom(TComponent) then
        begin
          { A subcomponent is part of the object holding it, so its properties
            are nested rather than it being picked }
          O := ObjectValue(Instance, PropInfo);
          if (O <> nil) and (csSubComponent in TComponent(O).ComponentStyle) then
            Row := prObject
          else
            Row := prComponent;
        end
        else
          Row := prObject;
      end;
  else
    Result := False;
  end;
end;

procedure TCustomPropertyInspector.AddProperties(Editors: TInspectorEditors;
  Instance: TObject; Container: TPropertyNode; const Prefix: string;
  Depth: Integer; Visited: TList);
var
  List: PPropList;
  P: PPropInfo;
  Row: TPropertyRow;
  Path: string;
  Accept: Boolean;
  Node: TPropertyNode;
  E: TInspectorEditor;
  O: TObject;
  Count, I: Integer;
begin
  List := nil;
  Count := GetPropList(Instance, List);
  try
    if FOrder = poAlphabetical then
      SortProperties(List, Count);
    for I := 0 to Count - 1 do
    begin
      P := List^[I];
      if (P^.GetProc = nil) or (not FindRow(Instance, P, Row)) then
        Continue;
      Path := Prefix + P^.Name;
      Accept := True;
      DoFilterProperty(Instance, Path, P, Accept);
      if not Accept then
        Continue;
      E := Editors.Add(RowKinds[Row]);
      if E = nil then
        Continue;
      Node := TPropertyNode.Create;
      FNodes.Add(Node);
      Node.Container := Container;
      Node.Path := Path;
      Node.PropInfo := P;
      Node.Row := Row;
      { Objects with nested rows remember the object they show, and graphics
        start out with nothing seen so they are read }
      if Row in [prFont, prObject] then
        Node.Seen := ObjectValue(Instance, P)
      else
        Node.Seen := Node;
      E.Name := P^.Name;
      E.Data := Node;
      SetupRow(E, Instance);
      ReadRow(E);
      if Row = prSet then
        AddMembers(E, Node)
      else if Row in [prFont, prObject] then
      begin
        O := TObject(Node.Seen);
        if (O <> nil) and (Depth < MaxNesting) and (Visited.IndexOf(O) < 0) then
        begin
          Visited.Add(O);
          AddProperties(E.Children, O, Node, Path + '.', Depth + 1, Visited);
          Visited.Remove(O);
        end;
      end;
    end;
  finally
    FreeMem(List);
  end;
end;

{ Add a True or False row under the row of a set for each of its members }

procedure TCustomPropertyInspector.AddMembers(Editor: TInspectorEditor;
  Node: TPropertyNode);
var
  T: PTypeInfo;
  D: PTypeData;
  M: TPropertyNode;
  E: TInspectorEditor;
  I: Integer;
begin
  T := GetTypeData(Node.PropInfo^.PropType)^.CompType;
  D := GetTypeData(T);
  { Sets are read as the bits of an integer }
  if (D^.MinValue < 0) or (D^.MaxValue > 31) then
    Exit;
  for I := D^.MinValue to D^.MaxValue do
  begin
    E := Editor.Children.Add(ekBoolean);
    if E = nil then
      Exit;
    M := TPropertyNode.Create;
    FNodes.Add(M);
    M.Container := Node.Container;
    M.Path := Node.Path;
    M.PropInfo := Node.PropInfo;
    M.Row := prMember;
    M.Member := I;
    M.Seen := M;
    if T^.Kind = tkEnumeration then
      E.Name := GetEnumName(T, I)
    else
      E.Name := IntToStr(I);
    E.Data := M;
    E.ReadOnly := Node.PropInfo^.SetProc = nil;
    ReadRow(E);
  end;
end;

{ Set whether a new row is read only, and fill the list of a row which picks
  from one }

procedure TCustomPropertyInspector.SetupRow(Editor: TInspectorEditor;
  Instance: TObject);
var
  Node: TPropertyNode;
  P: PPropInfo;
  D: PTypeData;
  C: TClass;
  Root: TComponent;
  Items: TStringList;
  I: Integer;
begin
  Node := TPropertyNode(Editor.Data);
  P := Node.PropInfo;
  case Node.Row of
    prSet:
      Editor.ReadOnly := (P^.SetProc = nil) or (not FTypedSets);
    prObject:
      Editor.ReadOnly := True;
    { These objects are changed by assigning to them, which needs no setter }
    prFont, prStrings, prPicture, prGraphic:
      Editor.ReadOnly := ObjectValue(Instance, P) = nil;
    prEnum:
      begin
        Editor.ReadOnly := P^.SetProc = nil;
        D := GetTypeData(P^.PropType);
        Items := TStringList.Create;
        try
          for I := D^.MinValue to D^.MaxValue do
            Items.Add(GetEnumName(P^.PropType, I));
          TPickInspectorEditor(Editor).Items := Items;
        finally
          Items.Free;
        end;
      end;
    prComponent:
      begin
        Root := ReferenceOwner;
        Editor.ReadOnly := (P^.SetProc = nil) or (Root = nil);
        TPickInspectorEditor(Editor).Nullable := True;
        if Root = nil then
          Exit;
        C := GetTypeData(P^.PropType)^.ClassType;
        Items := TStringList.Create;
        try
          for I := 0 to Root.ComponentCount - 1 do
            if (Root.Components[I].Name <> '') and
              Root.Components[I].InheritsFrom(C) then
              Items.Add(Root.Components[I].Name);
          Items.Sort;
          TPickInspectorEditor(Editor).Items := Items;
        finally
          Items.Free;
        end;
      end;
  else
    Editor.ReadOnly := P^.SetProc = nil;
  end;
end;

{ Read the value of a property into its row. Returns false if an object with
  nested rows was replaced, in which case the rows must be built again. A
  getter which raises an exception leaves the row as it was. }

function TCustomPropertyInspector.ReadRow(Editor: TInspectorEditor): Boolean;
var
  Node: TPropertyNode;
  Instance, O: TObject;
  P: PPropInfo;
  G: TGraphic;
  Pick: TPickInspectorEditor;
  S: string;
begin
  Result := True;
  Node := TPropertyNode(Editor.Data);
  if Node = nil then
    Exit;
  Instance := NodeInstance(Node);
  if Instance = nil then
    Exit;
  P := Node.PropInfo;
  try
    case Node.Row of
      prString:
        TStringInspectorEditor(Editor).EditorValue := GetStrProp(Instance, P);
      prChar:
        if P^.PropType^.Kind = tkChar then
          TStringInspectorEditor(Editor).EditorValue := Char(GetOrdProp(Instance, P))
        else
          TStringInspectorEditor(Editor).EditorValue :=
            string(UnicodeString(WideChar(GetOrdProp(Instance, P))));
      prInteger:
        TIntegerInspectorEditor(Editor).EditorValue := GetOrdProp(Instance, P);
      prLargeInteger:
        case P^.PropType^.Kind of
          tkInt64:
            TStringInspectorEditor(Editor).EditorValue := IntToStr(GetInt64Prop(Instance, P));
          tkQWord:
            TStringInspectorEditor(Editor).EditorValue := UIntToStr(QWord(GetInt64Prop(Instance, P)));
        else
          TStringInspectorEditor(Editor).EditorValue := IntToStr(GetOrdProp(Instance, P));
        end;
      prColor:
        TColorGridInspectorEditor(Editor).EditorValue := Graphics.TColor(GetOrdProp(Instance, P));
      prFloat, prMoney:
        TFloatInspectorEditor(Editor).EditorValue := GetFloatProp(Instance, P);
      prDate, prDateTime:
        TDateInspectorEditor(Editor).EditorValue := GetFloatProp(Instance, P);
      prEnum:
        TPickInspectorEditor(Editor).ItemIndex := GetOrdProp(Instance, P) -
          GetTypeData(P^.PropType)^.MinValue;
      prBoolean:
        TBooleanInspectorEditor(Editor).EditorValue := GetOrdProp(Instance, P) <> 0;
      prMember:
        TBooleanInspectorEditor(Editor).EditorValue :=
          (GetOrdProp(Instance, P) shr Node.Member) and 1 <> 0;
      prSet:
        TStringInspectorEditor(Editor).EditorValue := GetSetProp(Instance, P, True);
      prFont:
        begin
          O := GetObjectProp(Instance, P);
          if Pointer(O) <> Node.Seen then
            Exit(False);
          if O <> nil then
            TFontInspectorEditor(Editor).Font := TFont(O);
        end;
      prStrings:
        begin
          O := GetObjectProp(Instance, P);
          if O <> nil then
            TStringsInspectorEditor(Editor).Strings := TStrings(O)
          else
            Editor.Text := '';
        end;
      prPicture, prGraphic:
        begin
          O := GetObjectProp(Instance, P);
          if (Node.Row = prPicture) and (O <> nil) then
            G := TPicture(O).Graphic
          else
            G := TGraphic(O);
          { Converting an image is slow, so it is only done when the graphic
            is replaced or the row was written }
          if Pointer(G) = Node.Seen then
            Exit;
          Node.Seen := G;
          ShowGraphic(TImageInspectorEditor(Editor), G);
        end;
      prComponent:
        begin
          O := GetObjectProp(Instance, P);
          Pick := TPickInspectorEditor(Editor);
          if O = nil then
            Pick.ItemIndex := -1
          else
          begin
            { A component which can not be picked is still shown }
            S := ReferenceName(TComponent(O));
            if Pick.Items.IndexOf(S) < 0 then
              Pick.Items.Add(S);
            Pick.EditorValue := S;
          end;
        end;
      prObject:
        begin
          O := GetObjectProp(Instance, P);
          if Pointer(O) <> Node.Seen then
            Exit(False);
          if O = nil then
            TStringInspectorEditor(Editor).EditorValue := ''
          else
            TStringInspectorEditor(Editor).EditorValue := '(' + O.ClassName + ')';
        end;
    end;
  except
    { The row keeps the value it had }
  end;
end;

{ Read the values of rows and the rows nested under them, returning false if
  the rows must be built again }

function TCustomPropertyInspector.ReadRows(Editors: TInspectorEditors): Boolean;
var
  E: TInspectorEditor;
  I: Integer;
begin
  Result := True;
  for I := 0 to Editors.Count - 1 do
  begin
    E := Editors[I];
    if not ReadRow(E) then
      Result := False
    else if E.HasChildren and (not ReadRows(E.Children)) then
      Result := False;
  end;
end;

{ Write the value of a row to its property, raising an exception if the value
  is not a value of the property }

procedure TCustomPropertyInspector.WriteRow(Editor: TInspectorEditor);
var
  Node: TPropertyNode;
  Instance, O: TObject;
  P: PPropInfo;
  T: PTypeInfo;
  D: PTypeData;
  Image: TImageInspectorEditor;
  Root, C: TComponent;
  S: string;
  W: UnicodeString;
  V: Int64;
  Q: QWord;
  I: Integer;

  procedure Invalid;
  begin
    raise EPropertyError.CreateFmt(SInvalidProperty, [Editor.Text, Node.Path]);
  end;

begin
  Node := TPropertyNode(Editor.Data);
  Instance := NodeInstance(Node);
  if Instance = nil then
    raise EPropertyError.CreateFmt(SNoInstance, [Node.Path]);
  P := Node.PropInfo;
  T := P^.PropType;
  case Node.Row of
    prString:
      SetStrProp(Instance, P, TStringInspectorEditor(Editor).EditorValue);
    prChar:
      if T^.Kind = tkChar then
      begin
        S := Editor.Text;
        if Length(S) <> 1 then
          Invalid;
        SetOrdProp(Instance, P, Ord(S[1]));
      end
      else
      begin
        W := UnicodeString(Editor.Text);
        if Length(W) <> 1 then
          Invalid;
        SetOrdProp(Instance, P, Ord(W[1]));
      end;
    prInteger:
      begin
        V := TIntegerInspectorEditor(Editor).EditorValue;
        D := GetTypeData(T);
        if (V < D^.MinValue) or (V > D^.MaxValue) then
          Invalid;
        SetOrdProp(Instance, P, V);
      end;
    prLargeInteger:
      begin
        S := Trim(Editor.Text);
        D := GetTypeData(T);
        case T^.Kind of
          tkInt64:
            begin
              V := StrToInt64(S);
              if (V < D^.MinInt64Value) or (V > D^.MaxInt64Value) then
                Invalid;
              SetInt64Prop(Instance, P, V);
            end;
          tkQWord:
            begin
              Q := StrToQWord(S);
              if (Q < D^.MinQWordValue) or (Q > D^.MaxQWordValue) then
                Invalid;
              SetInt64Prop(Instance, P, Int64(Q));
            end;
        else
          V := StrToInt64(S);
          if (V < 0) or (V > High(Cardinal)) then
            Invalid;
          SetOrdProp(Instance, P, V);
        end;
      end;
    prColor:
      SetOrdProp(Instance, P, TColorGridInspectorEditor(Editor).EditorValue);
    prFloat, prMoney:
      SetFloatProp(Instance, P, TFloatInspectorEditor(Editor).EditorValue);
    prDate:
      SetFloatProp(Instance, P, TDateInspectorEditor(Editor).EditorValue);
    prDateTime:
      { The editor holds only a date, so the time of the property is kept }
      SetFloatProp(Instance, P, ComposeDateTime(TDateInspectorEditor(Editor).EditorValue,
        TimeOf(GetFloatProp(Instance, P))));
    prEnum:
      begin
        I := TPickInspectorEditor(Editor).ItemIndex;
        if I < 0 then
          Invalid;
        SetOrdProp(Instance, P, GetTypeData(T)^.MinValue + I);
      end;
    prBoolean:
      SetOrdProp(Instance, P, Ord(TBooleanInspectorEditor(Editor).EditorValue));
    prMember:
      begin
        V := GetOrdProp(Instance, P);
        if TBooleanInspectorEditor(Editor).EditorValue then
          V := V or (Int64(1) shl Node.Member)
        else
          V := V and not (Int64(1) shl Node.Member);
        SetOrdProp(Instance, P, V);
      end;
    prSet:
      SetSetProp(Instance, P, Editor.Text);
    prFont, prStrings:
      begin
        O := GetObjectProp(Instance, P);
        if O = nil then
          Invalid;
        if Node.Row = prFont then
          TFont(O).Assign(TFontInspectorEditor(Editor).Font)
        else
          TStrings(O).Assign(TStringsInspectorEditor(Editor).Strings);
      end;
    prPicture, prGraphic:
      begin
        O := GetObjectProp(Instance, P);
        if O = nil then
          Invalid;
        { The image is read again from the property after it is written }
        Node.Seen := Node;
        Image := TImageInspectorEditor(Editor);
        if Image.FileName <> '' then
        begin
          if Node.Row = prPicture then
            TPicture(O).LoadFromFile(Image.FileName)
          else
            TGraphic(O).LoadFromFile(Image.FileName);
        end
        else if Image.Image.Empty then
        begin
          if Node.Row = prPicture then
            TPicture(O).Clear
          else
            TGraphic(O).Clear;
        end;
      end;
    prComponent:
      begin
        S := Editor.Text;
        O := GetObjectProp(Instance, P);
        if S = '' then
          SetObjectProp(Instance, P, nil)
        { The name of a component which can not be picked leaves it as it is }
        else if (O = nil) or (S <> ReferenceName(TComponent(O))) then
        begin
          Root := ReferenceOwner;
          C := nil;
          if Root <> nil then
            C := Root.FindComponent(S);
          if (C = nil) or (not C.InheritsFrom(GetTypeData(T)^.ClassType)) then
            Invalid;
          SetObjectProp(Instance, P, C);
        end;
      end;
    prObject: ;
  end;
end;

{ Read the value of every row again, building the rows again later if an
  object with nested rows was replaced }

procedure TCustomPropertyInspector.UpdateValues;
begin
  if FStale then
    Exit;
  if not ReadRows(Editors) then
    QueueRefresh;
end;

procedure TCustomPropertyInspector.Rebuild(KeepState: Boolean);
var
  States: TStringList;
  Visited: TList;
  Path: string;
  E: TInspectorEditor;
begin
  FStale := False;
  States := TStringList.Create;
  Visited := TList.Create;
  try
    Path := '';
    if KeepState then
    begin
      SaveExpanded(Editors, '', States);
      if Selected <> nil then
        Path := EditorPath(Selected);
    end;
    Editors.BeginUpdate;
    try
      Editors.Clear;
      ClearNodes;
      if FInstance <> nil then
      begin
        Visited.Add(FInstance);
        AddProperties(Editors, FInstance, nil, '', 0, Visited);
      end;
    finally
      Editors.EndUpdate;
    end;
    if KeepState then
    begin
      LoadExpanded(Editors, '', States);
      if Path <> '' then
      begin
        E := Editors.Find(Path);
        if E <> nil then
          Selected := E;
      end;
    end;
  finally
    Visited.Free;
    States.Free;
  end;
end;

{ Rows are not built again while a row is being written, as the row writing
  is still in use, so it is done after the current event }

procedure TCustomPropertyInspector.QueueRefresh;
begin
  if FRefreshQueued then
    Exit;
  FRefreshQueued := True;
  Application.QueueAsyncCall(AsyncRefresh, 0);
end;

procedure TCustomPropertyInspector.AsyncRefresh(Data: PtrInt);
begin
  FRefreshQueued := False;
  { Rows of an object which is no longer inspected start out as new }
  Rebuild(not FStale);
end;

procedure TCustomPropertyInspector.Refresh;
begin
  if FWriting > 0 then
    QueueRefresh
  else
    Rebuild(True);
end;

procedure TCustomPropertyInspector.EditorValidated(Editor: TInspectorEditor);
var
  Node: TPropertyNode;
  Holder: TObject;
  Value: string;
begin
  Node := TPropertyNode(Editor.Data);
  { The rows of an object which is no longer inspected are not written }
  if (Node = nil) or FStale then
    Exit;
  Value := Editor.Text;
  Holder := NodeInstance(Node);
  Inc(FWriting);
  try
    try
      WriteRow(Editor);
    except
      UpdateValues;
      Revert(Editor);
      DoInvalidValue(Editor, Value);
      Exit;
    end;
    inherited EditorValidated(Editor);
    DoPropertyChanged(Holder, Node.Path, Node.PropInfo);
    UpdateValues;
  finally
    Dec(FWriting);
  end;
end;

procedure TCustomPropertyInspector.DoFilterProperty(Instance: TObject;
  const Path: string; PropInfo: PPropInfo; var Accept: Boolean);
begin
  if Assigned(FOnFilterProperty) then
    FOnFilterProperty(Self, Instance, Path, PropInfo, Accept);
end;

procedure TCustomPropertyInspector.DoPropertyChanged(Instance: TObject;
  const Path: string; PropInfo: PPropInfo);
begin
  if Assigned(FOnPropertyChanged) then
    FOnPropertyChanged(Self, Instance, Path, PropInfo);
end;

procedure TCustomPropertyInspector.SetInstance(Value: TObject);
begin
  if Value = FInstance then
    Exit;
  FInstance := Value;
  { While a row is being written the rows are built later, and until then the
    old rows are left alone }
  if FWriting > 0 then
  begin
    FStale := True;
    QueueRefresh;
  end
  else
    Rebuild(False);
end;

procedure TCustomPropertyInspector.SetOrder(Value: TPropertyOrder);
begin
  if Value <> FOrder then
  begin
    FOrder := Value;
    Refresh;
  end;
end;

procedure TCustomPropertyInspector.SetTypedSets(Value: Boolean);
begin
  if Value <> FTypedSets then
  begin
    FTypedSets := Value;
    Refresh;
  end;
end;

end.
