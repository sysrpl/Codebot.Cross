(********************************************************)
(*                                                      *)
(*  Codebot Pascal Library                              *)
(*  http://cross.codebot.org                            *)
(*  Modified October 2026                               *)
(*                                                      *)
(********************************************************)

{ <include docs/codebot.controls.inspector.txt> }
unit Codebot.Controls.Inspector;

{$i ../codebot/codebot.inc}

interface

uses
  Classes, SysUtils, Graphics, Controls, StdCtrls, Forms, LCLType, LMessages,
  Codebot.System,
  Codebot.Graphics,
  Codebot.Graphics.Types,
  Codebot.Controls,
  Codebot.Controls.Scrolling,
  Codebot.Controls.Edits,
  Codebot.Forms.Popup;

type
  TCustomInspector = class;
  TInspectorEditors = class;

{ TEditorAttribute describes how a row of an inspector is edited.

  eaButton shows a button in the value. A popup editor drops down its popup
  from the button, and other editors are clicked.
  eaEllipseButton shows the button as an ellipsis.
  eaDrawButton lets the editor draw the glyph of the button with DrawButton.
  eaDrawInline lets the editor draw the value with DrawInline.
  eaKeyPress passes keys pressed in the value to the editor, so return accepts
  the value.
  eaReadOnly keeps text from being typed in the value. The value can still be
  changed another way, such as with a dialog.
  eaCheckBox shows a check box to the left of the text of the value, checked
  when GetChecked returns true. Clicking it invokes Toggle. }

  TEditorAttribute = (eaButton, eaEllipseButton, eaDrawButton, eaDrawInline,
    eaKeyPress, eaReadOnly, eaCheckBox);
  TEditorAttributes = set of TEditorAttribute;

{ TEditorKind identifies a class of inspector editor registered with
  RegisterEditorKind }

  TEditorKind = type Integer;

{ TInspectorEditor is a row of an inspector. It has a name, holds a value,
  and converts the value to and from text. Descendants hold values of
  different types, and are registered as editor kinds.

  Text is converted to a value with TrySetText, which returns false if the
  text is not a value of the editor. Setting Text ignores text which is not a
  value of the editor.
  See also
  <link Overview.Codebot.Controls.Inspector.TInspectorEditor, TInspectorEditor members> }

  TInspectorEditor = class(TPersistent)
  private
    FActive: Boolean;
    FData: Pointer;
    FName: string;
    FKind: TEditorKind;
    FReadOnly: Boolean;
    FOwner: TInspectorEditors;
    FChildren: TInspectorEditors;
    FExpanded: Boolean;
    function IsEqual(Editor: TInspectorEditor): Boolean;
    function GetChildren: TInspectorEditors;
    function GetHasChildren: Boolean;
    function GetLevel: Integer;
    function GetParent: TInspectorEditor;
    procedure SetExpanded(Value: Boolean);
    procedure SetName(const Value: string);
    function GetIndex: Integer;
    procedure SetIndex(Value: Integer);
    procedure SetOwner(Value: TInspectorEditors);
    procedure SetReadOnly(Value: Boolean);
    procedure SetText(const Value: string);
  protected
    { Notify the inspector the value or name has changed }
    procedure Change;
    { Invoked when a button which does not drop down a popup is clicked }
    procedure Click; virtual;
    { Submit the text of the editor to the inspector, which invokes
      OnEditorValidated }
    procedure DoSubmit;
    { Draw the glyph of the button when eaDrawButton is an attribute }
    procedure DrawButton(Surface: ISurface; const Rect: TRectI; Color: TColorB); virtual;
    { Draw the value when eaDrawInline is an attribute. Color is the color the
      inspector uses for the text of values. }
    procedure DrawInline(Surface: ISurface; const Rect: TRectI; Color: TColorB); virtual;
    { Draw text in the font of the inspector, vertically centered }
    procedure DrawText(Surface: ISurface; const Text: string; const Rect: TRectI; Color: TColorB);
    { Returns true if the check box is checked when eaCheckBox is an attribute }
    function GetChecked: Boolean; virtual;
    { Invoked when the check box is clicked when eaCheckBox is an attribute }
    procedure Toggle; virtual;
    { Invoked before the popup is shown so it can show the value }
    procedure DropDown; virtual;
    { The popup the button drops down, or nil if the editor has no popup }
    function GetPopup: TPopupForm; virtual;
    { The size of the popup given the width of the value }
    function PopupSize(Width: Integer): TPointI; virtual;
    { Invoked when the editor is created to set the starting value }
    procedure Initialize; virtual;
    { Invoked for keys typed in the value when eaKeyPress is an attribute.
      Return submits the text and moves to the next row unless WantEnter is
      true. }
    procedure KeyPress(var Key: Char); virtual;
    { Set up the edit of the inspector when the editor becomes the selected
      row }
    procedure SetActive(Value: Boolean); virtual;
    { The attributes of the editor }
    function GetAttributes: TEditorAttributes; virtual;
    { Return the value as text }
    function GetText: string; virtual;
    { Convert text to the value returning false if the text is not a value of
      the editor, in which case the value is unchanged }
    function TrySetText(const Value: string): Boolean; virtual;
    { The inspector showing the editor, or nil if there is none }
    function Inspector: TCustomInspector;
    { Returns true if the user can change the value, which is when neither
      the editor nor its inspector is read only }
    function Editable: Boolean;
    { Active is true while the editor is the selected row of an inspector }
    property Active: Boolean read FActive write SetActive;
    { The attributes of the editor }
    property Attributes: TEditorAttributes read GetAttributes;
    { The list holding the editor }
    property Owner: TInspectorEditors read FOwner write SetOwner;
  public
    { Create an editor and add it to a list, which may be nil }
    constructor Create(AOwner: TInspectorEditors); virtual;
    { Remove the editor from its list and destroy it }
    destructor Destroy; override;
    { Copy the name, read only state, data, value, expanded state, and nested
      rows of another editor. The value is copied as text, which is ignored if
      it is not a value of this editor. }
    procedure Assign(Source: TPersistent); override;
    { Data you can use to tie the editor to something else }
    property Data: Pointer read FData write FData;
    { The rows nested under this row, created the first time it is used }
    property Children: TInspectorEditors read GetChildren;
    { HasChildren is true if rows are nested under this row }
    property HasChildren: Boolean read GetHasChildren;
    { When true the rows nested under this row are shown }
    property Expanded: Boolean read FExpanded write SetExpanded;
    { The depth of the row, which is zero for a row which is not nested }
    property Level: Integer read GetLevel;
    { The row this row is nested under, or nil }
    property Parent: TInspectorEditor read GetParent;
    { The position of the editor in its list }
    property Index: Integer read GetIndex write SetIndex;
    { The kind the editor was created as. Use TInspectorEditors.ChangeKind to
      change it. }
    property Kind: TEditorKind read FKind;
  published
    { The name shown in the left column }
    property Name: string read FName write SetName;
    { The value as text }
    property Text: string read GetText write SetText;
    { When true the value cannot be changed by the user. This is separate
      from the eaReadOnly attribute, which only keeps text from being typed. }
    property ReadOnly: Boolean read FReadOnly write SetReadOnly;
  end;

  TInspectorEditorClass = class of TInspectorEditor;

{ TInspectorEditors is a list of rows of an inspector, either the rows of the
  inspector or the rows nested under a row. The rows are stored in the form
  with their names, kinds, values as text, and nested rows. Rows of a kind
  which is not registered are skipped when the form is loaded.
  See also
  <link Overview.Codebot.Controls.Inspector.TInspectorEditors, TInspectorEditors members> }

  TInspectorEditors = class(TPersistent)
  private
    FInspector: TCustomInspector;
    FParent: TInspectorEditor;
    FList: TList;
    FUpdateCount: Integer;
    function GetInspector: TCustomInspector;
    function Updating: Boolean;
    procedure Added;
    function GetCount: Integer;
    function GetEditor(Index: Integer): TInspectorEditor;
    procedure SetEditor(Index: Integer; Value: TInspectorEditor);
  protected
    { Notify the inspector an editor changed, or the list changed when Item
      is nil }
    procedure Change(Item: TInspectorEditor);
    procedure DefineProperties(Filer: TFiler); override;
    { Read the rows stored in a form }
    procedure ReadData(Stream: TStream);
    { Write the rows to a form }
    procedure WriteData(Stream: TStream);
    { The inspector showing the rows, or nil if there is none }
    property Inspector: TCustomInspector read GetInspector;
    { The number of calls to BeginUpdate not yet matched by EndUpdate }
    property UpdateCount: Integer read FUpdateCount;
  public
    { Create a list of rows for an inspector, which may be nil }
    constructor Create(AOwner: TCustomInspector);
    { Destroy the rows and the list }
    destructor Destroy; override;
    { Add a row of a kind, returning nil if the kind is not registered }
    function Add(Kind: TEditorKind): TInspectorEditor;
    { Replace a row with a row of another kind at the same position, copying
      its name, read only state, data, value, and nested rows. The value is copied as text,
      and the new row keeps its starting value if the text is not a value of
      the new kind. The old row is destroyed, and if it was selected the new
      row is selected. Returns the new row, or nil if the kind is not
      registered, in which case the row is unchanged. }
    function ChangeKind(Editor: TInspectorEditor; Kind: TEditorKind): TInspectorEditor;
    { Replace the rows with copies of the rows of another list }
    procedure Assign(Source: TPersistent); override;
    { Stop notifying the inspector until EndUpdate }
    procedure BeginUpdate;
    { Destroy all the rows }
    procedure Clear;
    { Resume notifying the inspector, which then shows the rows again }
    procedure EndUpdate;
    { Move a row from another list into this list at a position }
    procedure Insert(Item: TInspectorEditor; Index: Integer);
    { Remove a row from the list without destroying it }
    procedure Remove(Item: TInspectorEditor);
    { Find a row by name ignoring case, or nil. Nested rows are found with
      a path of names separated by dots, such as Font.Size. }
    function Find(const Path: string): TInspectorEditor;
    { The row these rows are nested under, or nil for the rows of an
      inspector }
    property Parent: TInspectorEditor read FParent;
    { The number of rows }
    property Count: Integer read GetCount;
    { The rows by position. Setting a row copies another row into it. }
    property Editor[Index: Integer]: TInspectorEditor read GetEditor write SetEditor; default;
  end;

{ TInspectObject connects your data to an inspector. Set the InspectObject of
  an inspector to it, and the inspector calls BuildEditors to add a row for
  each field you want to edit. When a value is accepted the inspector calls
  UpdateField so you can copy the value back to your data. Use SetEditorText
  to show a new value of a field.
  See also
  <link Overview.Codebot.Controls.Inspector.TInspectObject, TInspectObject members> }

  TInspectObject = class(TPersistent)
  private
    FChanged: Boolean;
    FInspector: TCustomInspector;
    FOnChange: TNotifyEvent;
    FOnDisconnect: TNotifyEvent;
    FOnEdit: TNotifyEvent;
    procedure EditorValidated(Editor: TInspectorEditor);
  protected
    { Add the rows which edit your data }
    procedure BuildEditors(Editors: TInspectorEditors); virtual;
    { Mark the object as changed and invoke OnChange }
    procedure Change;
    { Invoked when an inspector starts showing the object }
    procedure ConnectInspector; virtual;
    { Invoked when an inspector stops showing the object, invoking
      OnDisconnect }
    procedure DisconnectInspector; virtual;
    { Find a row by name ignoring case, or return nil. Nested rows are found
      with a path of names separated by dots, such as Font.Size. }
    function EditorByName(const EditorName: string): TInspectorEditor;
    { Copy the value of an accepted row back to your data }
    procedure UpdateField(Editor: TInspectorEditor); virtual;
    { The caption of the object }
    function GetCaption: string; virtual;
    { Set the text of a row by name while the object is being inspected }
    procedure SetEditorText(const EditorName: string; const EditorText: string);
    { Changed is true after Change is called }
    property Changed: Boolean read FChanged write FChanged;
    { The inspector showing the object, or nil if there is none }
    property Inspector: TCustomInspector read FInspector;
  public
    { Create a new inspect object }
    constructor Create; virtual;
    { Stop being inspected and destroy the object }
    destructor Destroy; override;
    { Invoke OnEdit }
    procedure Edit; virtual;
    { The caption of the object }
    property Caption: string read GetCaption;
    { OnChange is invoked when Change is called }
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
    { OnDisconnect is invoked when an inspector stops showing the object }
    property OnDisconnect: TNotifyEvent read FOnDisconnect write FOnDisconnect;
    { OnEdit is invoked when Edit is called }
    property OnEdit: TNotifyEvent read FOnEdit write FOnEdit;
  end;

  TInspectClass = class of TInspectObject;

{ TInspectContainer is an inspect object holding a list of other objects,
  which it destroys when it is cleared or destroyed if OwnsObjects is true }

  TInspectContainer = class(TInspectObject)
  private
    FClearing: Boolean;
    FList: TList;
    function GetCount: Integer;
  protected
    { Remove an object from the list without destroying it }
    procedure RemoveItem(Instance: TObject);
    { Add an object to the list }
    procedure InsertItem(Instance: TObject);
    { Return an object by position }
    function Get(Index: Integer): TObject;
    { Return the position of an object }
    function GetIndex(Instance: TObject): Integer;
    { Move an object to a position }
    procedure SetIndex(Instance: TObject; Index: Integer);
    { Returns true if the objects are destroyed with the list, which is the
      default }
    function GetOwnsObjects: Boolean; virtual;
  public
    { Create an empty container }
    constructor Create; override;
    { Clear the list and destroy the container }
    destructor Destroy; override;
    { Remove all objects, destroying them if OwnsObjects is true }
    procedure Clear;
    { Return the position of an object or -1 }
    function IndexOf(Instance: TObject): Integer;
    { The number of objects }
    property Count: Integer read GetCount;
    { When true the objects are destroyed with the list }
    property OwnsObjects: Boolean read GetOwnsObjects;
  end;

{ TInspectorEdit is the edit placed over the value of the selected row of an
  inspector. Its button, popup, and read only state are set by the editor of
  the selected row. }

  TInspectorEdit = class(TCustomPopupEdit)
  private
    FInspector: TCustomInspector;
    function GetCharCase: TEditCharCase;
    procedure SetCharCase(Value: TEditCharCase);
    procedure InnerClick(Sender: TObject);
    procedure InnerKeyPress(Sender: TObject; var Key: Char);
  protected
    { Ask the editor of the selected row for the size of its popup }
    function PopupSize: TPointI; override;
    { Let the editor of the selected row show its value in the popup }
    procedure DoDropDown; override;
    { Drop down the popup if the editor has one, otherwise click the editor }
    procedure DoButtonPress; override;
    { Pass keys to the inspector to move between rows }
    procedure DoEditKeyDown(var Key: Word; Shift: TShiftState); override;
    { Accept a changed value when the focus leaves the value, unless the
      focus went to the popup }
    procedure DoEditExit; override;
    { Let the inspector make its rows tall enough for the edit }
    procedure AdjustHeight; override;
    { A square button as tall as the row }
    function GetButtonRect: TRectI; override;
    { Use the whole height of the row for the text }
    function GetEditRect: TRectI; override;
    { Draw the background and button without a border }
    procedure Draw; override;
    { Let the editor draw the glyph when eaDrawButton is an attribute }
    procedure DrawButtonGlyph(const Rect: TRectI; Color: TColorB); override;
  public
    { Create the edit for an inspector, which must be its owner }
    constructor Create(AOwner: TComponent); override;
    { Set up the button, popup, and read only state for an editor }
    procedure Configure(Editor: TInspectorEditor);
    { Give the focus to the text and select it }
    procedure FocusText;
    { The height the text needs }
    function TextHeightNeeded: Integer;
    { The case of the text typed }
    property CharCase: TEditCharCase read GetCharCase write SetCharCase;
  end;

{ TInspectorEditorEvent is invoked for an editor of an inspector }

  TInspectorEditorEvent = procedure(Sender: TObject; Editor: TInspectorEditor) of object;

{ TInspectorInvalidEvent is invoked when text which is not a value of an
  editor is entered. The value of the editor has already been restored. }

  TInspectorInvalidEvent = procedure(Sender: TObject; Editor: TInspectorEditor;
    const Value: string) of object;

{ TInspectorExpand chooses whether rows start out showing the rows nested
  under them. They can start out collapsed, expanded, or expanded only for rows
  which are not nested themselves. }

  TInspectorExpand = (ieCollapsed, ieExpanded, ieFirstLevel);

{ TInspectorStyle is the look of an inspector. The classic style sets the
  selected row in and shows values in the highlight color, and the flat style
  shows the name of the selected row in bold. }

  TInspectorStyle = (isClassic, isFlat);

{ TInspectorHint shows a name or value which does not fit in its column. It is
  placed over the row, as tall as the row, with its text exactly over the text
  it shows, so the row looks as if it grew to fit. Clicking it clicks the row
  beneath it. }

  TInspectorHint = class(THintWindow)
  private
    FInspector: TCustomInspector;
    FIndex: Integer;
    FValue: Boolean;
    FTextLeft: Integer;
    FBold: Boolean;
  protected
    { Draw the text in the font of the inspector }
    procedure Paint; override;
    { Hide the hint and click the row beneath it }
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState;
      X, Y: Integer); override;
    { Hide the hint when the mouse leaves it and is not over the inspector }
    procedure MouseLeave; override;
  public
    { Create the hint of an inspector, which must be its owner }
    constructor Create(AOwner: TComponent); override;
    { Show text over a row. Bounds is the place of the hint in the client
      coordinates of the inspector, and TextLeft is the distance from its left
      side to the text. Value is true for a value and false for a name. }
    procedure ShowText(const Text: string; Index: Integer; Value: Boolean;
      const Bounds: TRectI; TextLeft: Integer; Bold: Boolean);
  end;

{ TCustomInspector shows a list of named values in two columns which the user
  can edit. Each row is an editor in Editors. The value of the selected row is
  edited in place. Up and down move between rows, return accepts the value
  and moves to the next row, and escape restores the value. The line between
  the columns can be dragged.

  Rows can have rows nested under them, added with the Children of a row. A
  row with nested rows shows a chevron, and is expanded or collapsed by
  clicking the chevron, double clicking its name, or pressing right or left
  while the names have the focus or the value can not be typed. Left on a row
  which is collapsed selects the row it is nested under. ExpandChildren
  chooses how rows start out.

  When IncrementalSearch is true clicking a name gives the focus to the
  inspector itself, and typing then selects the first row whose name starts
  with what was typed. Letters typed less than a second apart are searched
  for together. When AutoPopup is true clicking the value of a row with a
  popup drops down the popup.

  Values are not accepted if their text is not a value of the editor. The
  value is restored and OnInvalidValue is invoked.
  See also
  <link Overview.Codebot.Controls.Inspector.TCustomInspector, TCustomInspector members> }

  TCustomInspector = class(TScrollList)
  private
    FActive: TInspectorEditor;
    FAutoPopup: Boolean;
    FEditors: TInspectorEditors;
    FRows: TList;
    FHasNesting: Boolean;
    FRebuilding: Boolean;
    FExpandChildren: TInspectorExpand;
    FDownOnGlyph: Boolean;
    FDownX: Integer;
    FHint: TInspectorHint;
    FIncrementalSearch: Boolean;
    FInplaceEdit: TInspectorEdit;
    FInspectObject: TInspectObject;
    FReadOnly: Boolean;
    FSearch: string;
    FSearchTime: QWord;
    FSplitPos: Integer;
    FSplitting: Boolean;
    FHeightQueued: Boolean;
    FPressing: Boolean;
    FPressIndex: Integer;
    FPressValue: Boolean;
    FStyle: TInspectorStyle;
    FWantEnter: Boolean;
    FOnEditorValidated: TInspectorEditorEvent;
    FOnInspect: TNotifyEvent;
    FOnInvalidValue: TInspectorInvalidEvent;
    procedure ActivateRow(Index: Integer);
    function RowEditor(Index: Integer): TInspectorEditor;
    function LevelIndent: Integer;
    function NameOffset(Editor: TInspectorEditor): Integer;
    function GlyphRect(const Row: TRectI; Editor: TInspectorEditor): TRectI;
    function CheckRect(const Row: TRectI): TRectI;
    function ValueOffset(Editor: TInspectorEditor): Integer;
    function InitialExpanded(Level: Integer): Boolean;
    procedure ApplyInitialExpand(Editors: TInspectorEditors);
    procedure ToggleRow(Index: Integer);
    function ExpandKey(var Key: Word): Boolean;
    procedure ApplyItemHeight;
    procedure AsyncItemHeight(Data: PtrInt);
    procedure ShowHintText(const Text: string; Index: Integer; Value: Boolean;
      Left, TextLeft: Integer; Bold: Boolean);
    procedure HideHintText;
    function TextWidthOf(const Text: string; Bold: Boolean): Integer;
    procedure ClickAction(SameRow: Boolean);
    procedure ClickRow(Index: Integer; Value: Boolean);
    function NearSplit(X: Integer): Boolean;
    procedure SetEditors(Value: TInspectorEditors);
    procedure SetInspectObject(Value: TInspectObject);
    procedure SetReadOnly(Value: Boolean);
    function GetSelected: TInspectorEditor;
    procedure SetSelected(Value: TInspectorEditor);
    function GetRowHeight: Integer;
    procedure SetSplitPos(Value: Integer);
    procedure SetStyle(Value: TInspectorStyle);
    function GetCharCase: TEditCharCase;
    procedure SetCharCase(Value: TEditCharCase);
    procedure CMDesignHitTest(var Message: TCMDesignHitTest); message CM_DESIGNHITTEST;
  protected
    procedure CreateWnd; override;
    procedure DblClick; override;
    procedure DoEnter; override;
    procedure Loaded; override;
    procedure FontChanged(Sender: TObject); override;
    procedure KeyDown(var Key: Word; Shift: TShiftState); override;
    procedure KeyPress(var Key: Char); override;
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState;
      X, Y: Integer); override;
    procedure MouseMove(Shift: TShiftState; X, Y: Integer); override;
    procedure MouseUp(Button: TMouseButton; Shift: TShiftState;
      X, Y: Integer); override;
    procedure MouseLeave; override;
    procedure Resize; override;
    procedure Scroll(Delta: Integer); override;
    { Return the text of the edit }
    function RealGetText: TCaption; override;
    { Fill the area behind the rows }
    procedure DrawBackground(const Rect: TRectI); override;
    { Draw the name and value of a row }
    procedure DrawItem(Index: Integer; var Rect: TRectI; State: TDrawState); override;
    { Accept the value of the row being left and set up the edit for the
      row being selected }
    procedure SelectItem(PriorIndex: Integer; NewIndex: Integer;
      var CanSelect: Boolean); override;
    { Show the value of an editor in the edit again }
    procedure Revert(Editor: TInspectorEditor);
    { Invoked by the editors when an editor changes, or when the list changes
      if Item is nil }
    procedure EditorChange(Item: TInspectorEditor);
    { Invoked when a row is expanded or collapsed }
    procedure ExpandChange(Editor: TInspectorEditor);
    { Fill the list of the rows which are shown, the rows of the inspector and
      the rows nested under expanded rows, selecting a row again. A row which
      is no longer shown is replaced by the nearest row it is nested under. }
    procedure BuildRows(Keep: TInspectorEditor);
    { Invoke the inspect object and OnEditorValidated }
    procedure EditorValidated(Editor: TInspectorEditor); virtual;
    { Invoke OnInvalidValue }
    procedure DoInvalidValue(Editor: TInspectorEditor; const Value: string); virtual;
    { Handle keys pressed in the edit, moving between rows and restoring the
      value with escape }
    procedure EditKeyDown(var Key: Word; Shift: TShiftState); virtual;
    { Place the edit over the value of a row }
    procedure UpdateControls(Index: Integer);
    { Make the rows tall enough for the font and the edit. Once the window
      exists this is done after the current event, as changing the height of
      the rows hides and shows the inspector. }
    procedure UpdateItemHeight;
    { When true clicking the value of a row with a popup drops it down }
    property AutoPopup: Boolean read FAutoPopup write FAutoPopup default True;
    { The case of the text typed in values }
    property CharCase: TEditCharCase read GetCharCase write SetCharCase default ecNormal;
    { The rows of the inspector }
    property Editors: TInspectorEditors read FEditors write SetEditors;
    { Whether rows start out showing the rows nested under them }
    property ExpandChildren: TInspectorExpand read FExpandChildren write FExpandChildren default ieCollapsed;
    { When true typing while the inspector has the focus selects a row by name }
    property IncrementalSearch: Boolean read FIncrementalSearch write FIncrementalSearch default False;
    { The object providing the rows, or nil }
    property InspectObject: TInspectObject read FInspectObject write SetInspectObject;
    { When true no values can be changed }
    property ReadOnly: Boolean read FReadOnly write SetReadOnly default False;
    { The position of the line between the names and the values }
    property SplitPos: Integer read FSplitPos write SetSplitPos;
    { The look of the inspector }
    property Style: TInspectorStyle read FStyle write SetStyle default isClassic;
    { When true return accepts the value but stays on the row }
    property WantEnter: Boolean read FWantEnter write FWantEnter default False;
    { The editor of the selected row, or nil }
    property Selected: TInspectorEditor read GetSelected write SetSelected;
    { OnEditorValidated is invoked when a value is accepted }
    property OnEditorValidated: TInspectorEditorEvent read FOnEditorValidated write FOnEditorValidated;
    { OnInspect is invoked when InspectObject changes }
    property OnInspect: TNotifyEvent read FOnInspect write FOnInspect;
    { OnInvalidValue is invoked when text which is not a value of an editor is
      entered, after the value has been restored }
    property OnInvalidValue: TInspectorInvalidEvent read FOnInvalidValue write FOnInvalidValue;
  public
    { Create a new inspector }
    constructor Create(AOwner: TComponent); override;
    { Destroy the inspector and its rows }
    destructor Destroy; override;
    { Accept text as the value of an editor, returning false if the text is not
      a value of the editor. Rows which are read only are not changed. }
    function Submit(Editor: TInspectorEditor; const Value: string): Boolean;
    { The edit placed over the value of the selected row }
    property InplaceEdit: TInspectorEdit read FInplaceEdit;
    { The height of the rows, which follows the font and the edit. Popups use
      it so their rows match the rows of the inspector. }
    property RowHeight: Integer read GetRowHeight;
  end;

{ TInspector publishes the properties of TCustomInspector }

  TInspector = class(TCustomInspector)
  public
    property InspectObject;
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
    property Editors;
    property Enabled;
    property ExpandChildren;
    property Font;
    property IncrementalSearch;
    property ItemIndex;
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
    property Visible;
    property WantEnter;
    property OnClick;
    property OnContextPopup;
    property OnDblClick;
    property OnDragDrop;
    property OnDragOver;
    property OnEditorValidated;
    property OnEndDrag;
    property OnEnter;
    property OnExit;
    property OnInspect;
    property OnInvalidValue;
    property OnKeyDown;
    property OnKeyPress;
    property OnKeyUp;
    property OnMouseDown;
    property OnMouseMove;
    property OnMouseUp;
    property OnResize;
    property OnSelectItem;
    property OnStartDrag;
  end;

{ TEditorKindEnumProc is invoked for each registered editor kind }

  TEditorKindEnumProc = procedure(Kind: TEditorKind; Data: Pointer);

{ Register a class of editor as a kind with a name. If the kind or the name is
  already registered the first registration is kept. }
procedure RegisterEditorKind(Kind: TEditorKind; EditorClass: TInspectorEditorClass; const Name: string);
{ Invoke a procedure for each registered kind }
procedure EnumEditorKinds(EnumProc: TEditorKindEnumProc; Data: Pointer);
{ Return the class of a kind, or nil if the kind is not registered }
function EditorKindToClass(Kind: TEditorKind): TInspectorEditorClass;
{ Return the name of a kind, or an empty string if the kind is not registered }
function EditorKindToString(Kind: TEditorKind): string;
{ Fill strings with the names of the registered kinds, with each kind stored
  as the object of its name }
procedure GetEditorKindStrings(Strings: TStrings);

implementation

{ The standard editors are in Codebot.Controls.Inspector.Editors, which uses
  this unit and registers their kinds when it is linked. This unit does not use
  it, as the two units would then use each other, which a package library
  can not be built from. }

{ TInspectorEditor }

constructor TInspectorEditor.Create(AOwner: TInspectorEditors);
begin
  inherited Create;
  FOwner := AOwner;
  Initialize;
  if FOwner <> nil then
  begin
    FOwner.FList.Add(Self);
    FOwner.Added;
    FOwner.Change(nil);
  end;
end;

destructor TInspectorEditor.Destroy;
var
  I: TCustomInspector;
begin
  Active := False;
  I := Inspector;
  if (I <> nil) and (I.FActive = Self) then
    I.FActive := nil;
  { The nested rows go first, while they can still find the inspector }
  FreeAndNil(FChildren);
  SetOwner(nil);
  inherited Destroy;
end;

procedure TInspectorEditor.Assign(Source: TPersistent);
var
  E: TInspectorEditor;
begin
  if Source is TInspectorEditor then
  begin
    E := TInspectorEditor(Source);
    FName := E.Name;
    FData := E.Data;
    FReadOnly := E.ReadOnly;
    TrySetText(E.Text);
    if E.HasChildren then
      Children.Assign(E.Children)
    else if FChildren <> nil then
      FChildren.Clear;
    { Set after the nested rows are copied, as adding the first nested row
      sets it to how the inspector starts rows }
    FExpanded := E.FExpanded;
    Change;
  end
  else
    inherited Assign(Source);
end;

function TInspectorEditor.Inspector: TCustomInspector;
begin
  if FOwner = nil then
    Result := nil
  else
    Result := FOwner.Inspector;
end;

function TInspectorEditor.GetChildren: TInspectorEditors;
begin
  if FChildren = nil then
  begin
    FChildren := TInspectorEditors.Create(nil);
    FChildren.FParent := Self;
  end;
  Result := FChildren;
end;

function TInspectorEditor.GetHasChildren: Boolean;
begin
  Result := (FChildren <> nil) and (FChildren.Count > 0);
end;

function TInspectorEditor.GetParent: TInspectorEditor;
begin
  if FOwner = nil then
    Result := nil
  else
    Result := FOwner.FParent;
end;

function TInspectorEditor.GetLevel: Integer;
var
  P: TInspectorEditor;
begin
  Result := 0;
  P := Parent;
  while P <> nil do
  begin
    Inc(Result);
    P := P.Parent;
  end;
end;

procedure TInspectorEditor.SetExpanded(Value: Boolean);
begin
  if FExpanded = Value then Exit;
  FExpanded := Value;
  if HasChildren and (Inspector <> nil) then
    Inspector.ExpandChange(Self);
end;

function TInspectorEditor.Editable: Boolean;
begin
  Result := (not FReadOnly) and ((Inspector = nil) or (not Inspector.ReadOnly));
end;

procedure TInspectorEditor.Change;
begin
  if FOwner <> nil then
    FOwner.Change(Self);
end;

procedure TInspectorEditor.Click;
begin
end;

procedure TInspectorEditor.DoSubmit;
begin
  if Inspector <> nil then
    Inspector.Submit(Self, Text);
end;

procedure TInspectorEditor.DrawButton(Surface: ISurface; const Rect: TRectI;
  Color: TColorB);
begin
end;

procedure TInspectorEditor.DrawInline(Surface: ISurface; const Rect: TRectI;
  Color: TColorB);
begin
  DrawText(Surface, Text, Rect, Color);
end;

procedure TInspectorEditor.DrawText(Surface: ISurface; const Text: string;
  const Rect: TRectI; Color: TColorB);
var
  F: IFont;
begin
  if Inspector = nil then
    Exit;
  F := NewFont(Inspector.Font);
  F.Color := Color;
  Surface.TextOut(F, Text, Rect, drLeft);
end;

function TInspectorEditor.GetChecked: Boolean;
begin
  Result := False;
end;

procedure TInspectorEditor.Toggle;
begin
end;

procedure TInspectorEditor.DropDown;
begin
end;

function TInspectorEditor.GetPopup: TPopupForm;
begin
  Result := nil;
end;

function TInspectorEditor.PopupSize(Width: Integer): TPointI;
begin
  Result := TPointI.Create(Width, 100);
end;

procedure TInspectorEditor.Initialize;
begin
end;

function TInspectorEditor.IsEqual(Editor: TInspectorEditor): Boolean;
var
  I: Integer;
begin
  Result := (Editor <> nil) and (Editor.Name = Name) and
    (Editor.Text = Text) and (Editor.Kind = Kind) and
    (Editor.HasChildren = HasChildren);
  if Result and HasChildren then
  begin
    Result := Editor.Children.Count = Children.Count;
    I := 0;
    while Result and (I < Children.Count) do
    begin
      Result := Children[I].IsEqual(Editor.Children[I]);
      Inc(I);
    end;
  end;
end;

procedure TInspectorEditor.KeyPress(var Key: Char);
var
  I: TCustomInspector;
  F: TCustomForm;
begin
  I := Inspector;
  if (I = nil) or (not Editable) then
    Exit;
  if Key = #13 then
  begin
    Key := #0;
    if I.Submit(Self, I.InplaceEdit.Text) and (not I.WantEnter) then
      if I.ItemIndex < I.Count - 1 then
        I.ItemIndex := I.ItemIndex + 1
      else
      begin
        { Move the focus to the control after the inspector }
        F := GetParentForm(I);
        if F <> nil then
          F.SelectNext(I, True, True);
      end;
  end;
end;

procedure TInspectorEditor.SetActive(Value: Boolean);
var
  I: TCustomInspector;
begin
  I := Inspector;
  if I = nil then
  begin
    FActive := False;
    Exit;
  end;
  if Value then
  begin
    FActive := True;
    I.InplaceEdit.Configure(Self);
  end
  else if FActive then
  begin
    { Only the active row releases the edit, so rows which are moved or
      destroyed leave the edit of the selected row alone }
    FActive := False;
    I.InplaceEdit.Configure(nil);
  end;
end;

function TInspectorEditor.GetIndex: Integer;
begin
  if FOwner <> nil then
    Result := FOwner.FList.IndexOf(Self)
  else
    Result := -1;
end;

procedure TInspectorEditor.SetIndex(Value: Integer);
var
  I: Integer;
begin
  I := GetIndex;
  if (I > -1) and (Value > -1) and (Value < FOwner.Count) and (I <> Value) then
  begin
    Active := False;
    FOwner.FList.Move(I, Value);
    FOwner.Change(nil);
  end;
end;

function TInspectorEditor.GetAttributes: TEditorAttributes;
begin
  Result := [eaKeyPress];
end;

procedure TInspectorEditor.SetName(const Value: string);
begin
  if FName = Value then Exit;
  FName := Value;
  Change;
end;

procedure TInspectorEditor.SetOwner(Value: TInspectorEditors);
begin
  if Value <> FOwner then
  begin
    Active := False;
    if FOwner <> nil then
      FOwner.Remove(Self);
    FOwner := Value;
    if FOwner <> nil then
    begin
      FOwner.FList.Add(Self);
      FOwner.Added;
      FOwner.Change(nil);
    end;
  end;
end;

function TInspectorEditor.GetText: string;
begin
  Result := '';
end;

function TInspectorEditor.TrySetText(const Value: string): Boolean;
begin
  Result := True;
end;

procedure TInspectorEditor.SetText(const Value: string);
begin
  TrySetText(Value);
end;

procedure TInspectorEditor.SetReadOnly(Value: Boolean);
begin
  if Value <> FReadOnly then
  begin
    FReadOnly := Value;
    if FActive then
      SetActive(True);
    Change;
  end;
end;

{ TInspectorEditors }

constructor TInspectorEditors.Create(AOwner: TCustomInspector);
begin
  inherited Create;
  FInspector := AOwner;
  FList := TList.Create;
end;

destructor TInspectorEditors.Destroy;
begin
  FUpdateCount := 1;
  Clear;
  FList.Free;
  inherited Destroy;
end;

function TInspectorEditors.Add(Kind: TEditorKind): TInspectorEditor;
var
  EditorClass: TInspectorEditorClass;
begin
  Result := nil;
  EditorClass := EditorKindToClass(Kind);
  if EditorClass <> nil then
  begin
    Result := EditorClass.Create(Self);
    Result.FKind := Kind;
  end;
end;

function TInspectorEditors.GetInspector: TCustomInspector;
begin
  if FParent <> nil then
    Result := FParent.Inspector
  else
    Result := FInspector;
end;

{ A list is updating while it or the list holding the row it is nested under
  is updating }

function TInspectorEditors.Updating: Boolean;
begin
  Result := (FUpdateCount > 0) or ((FParent <> nil) and
    (FParent.FOwner <> nil) and FParent.FOwner.Updating);
end;

{ Invoked after a row is added, so a row which gets its first nested row
  starts out expanded or collapsed as the inspector chooses }

procedure TInspectorEditors.Added;
begin
  if (FParent <> nil) and (FList.Count = 1) then
    if FParent.Inspector <> nil then
      FParent.FExpanded := FParent.Inspector.InitialExpanded(FParent.Level)
    else
      FParent.FExpanded := False;
end;

function TInspectorEditors.Find(const Path: string): TInspectorEditor;
var
  Name, Rest: string;
  I, P: Integer;
begin
  Result := nil;
  P := Pos('.', Path);
  if P > 0 then
  begin
    Name := Copy(Path, 1, P - 1);
    Rest := Copy(Path, P + 1, Length(Path));
  end
  else
  begin
    Name := Path;
    Rest := '';
  end;
  for I := 0 to Count - 1 do
    if SameText(Editor[I].Name, Name) then
    begin
      if Rest = '' then
        Exit(Editor[I]);
      if Editor[I].HasChildren then
        Exit(Editor[I].Children.Find(Rest));
      Exit(nil);
    end;
end;

function TInspectorEditors.ChangeKind(Editor: TInspectorEditor;
  Kind: TEditorKind): TInspectorEditor;
var
  WasSelected: Boolean;
  I: Integer;
begin
  Result := Editor;
  if (Editor = nil) or (Editor.FOwner <> Self) or (Editor.Kind = Kind) then
    Exit;
  if EditorKindToClass(Kind) = nil then
    Exit(nil);
  WasSelected := (Inspector <> nil) and (Inspector.FActive = Editor);
  I := Editor.Index;
  BeginUpdate;
  try
    Result := Add(Kind);
    Result.Assign(Editor);
    Result.Index := I;
    Editor.Free;
  finally
    EndUpdate;
  end;
  if WasSelected then
    Inspector.Selected := Result;
end;

procedure TInspectorEditors.Assign(Source: TPersistent);
var
  Editors: TInspectorEditors;
  E: TInspectorEditor;
  I: Integer;
begin
  if Source is TInspectorEditors then
  begin
    Editors := TInspectorEditors(Source);
    BeginUpdate;
    try
      Clear;
      for I := 0 to Editors.Count - 1 do
      begin
        E := Add(Editors[I].Kind);
        if E <> nil then
          E.Assign(Editors[I]);
      end;
    finally
      EndUpdate;
    end;
  end
  else
    inherited Assign(Source);
end;

procedure TInspectorEditors.Insert(Item: TInspectorEditor; Index: Integer);
begin
  if Item.Owner <> Self then
  begin
    Item.Owner := nil;
    Item.FOwner := Self;
    if Index < 0 then
      Index := 0;
    if Index > FList.Count then
      Index := FList.Count;
    FList.Insert(Index, Item);
    Added;
    Change(nil);
  end;
end;

procedure TInspectorEditors.Remove(Item: TInspectorEditor);
begin
  FList.Remove(Item);
  Change(nil);
end;

procedure TInspectorEditors.Change(Item: TInspectorEditor);
begin
  if (not Updating) and (Inspector <> nil) then
    Inspector.EditorChange(Item);
end;

procedure TInspectorEditors.DefineProperties(Filer: TFiler);

  function WriteEditors: Boolean;
  var
    Editors: TInspectorEditors;
    I: Integer;
  begin
    Editors := TInspectorEditors(Filer.Ancestor);
    if Editors = nil then
      Result := Count > 0
    else if Editors.Count <> Count then
      Result := True
    else
    begin
      Result := False;
      for I := 0 to Count - 1 do
      begin
        Result := not Editor[I].IsEqual(Editors[I]);
        if Result then
          Break;
      end
    end;
  end;

begin
  inherited DefineProperties(Filer);
  Filer.DefineBinaryProperty('Data', ReadData, WriteData, WriteEditors);
end;

{ Rows are stored after a marker as a count followed by the name, text, kind,
  and nested rows of each row, where nested rows are stored the same way.
  Text is stored as a length followed by its UTF-8 bytes. Rows stored before
  rows could be nested have no marker and no nested rows. }

const
  { A count can not be negative, so a negative first number marks rows which
    can be nested }
  NestedRowsMarker = -2;

function ReadInt(Stream: TStream): Int32;
begin
  Stream.ReadBuffer(Result, SizeOf(Result));
end;

procedure WriteInt(Stream: TStream; Value: Int32);
begin
  Stream.WriteBuffer(Value, SizeOf(Value));
end;

function ReadText(Stream: TStream): string;
var
  Len: Int32;
begin
  Result := '';
  Len := ReadInt(Stream);
  if Len > 0 then
  begin
    SetLength(Result, Len);
    Stream.ReadBuffer(Pointer(Result)^, Len);
  end;
end;

procedure WriteText(Stream: TStream; const Text: string);
begin
  WriteInt(Stream, Length(Text));
  if Length(Text) > 0 then
    Stream.WriteBuffer(Pointer(Text)^, Length(Text));
end;

{ Read a number of rows into a list. The list is nil for the nested rows of a
  row of a kind which is not registered, which are read and skipped. }

procedure ReadRows(Stream: TStream; Editors: TInspectorEditors; Count: Integer;
  Nested: Boolean);
var
  EditorName, EditorText: string;
  E: TInspectorEditor;
  I: Integer;
begin
  for I := 0 to Count - 1 do
  begin
    EditorName := ReadText(Stream);
    EditorText := ReadText(Stream);
    E := nil;
    if Editors <> nil then
      E := Editors.Add(ReadInt(Stream))
    else
      ReadInt(Stream);
    if E <> nil then
    begin
      E.Name := EditorName;
      E.Text := EditorText;
    end;
    if Nested then
      if E <> nil then
        ReadRows(Stream, E.Children, ReadInt(Stream), True)
      else
        ReadRows(Stream, nil, ReadInt(Stream), True);
  end;
end;

procedure WriteRows(Stream: TStream; Editors: TInspectorEditors);
var
  I: Integer;
begin
  WriteInt(Stream, Editors.Count);
  for I := 0 to Editors.Count - 1 do
  begin
    WriteText(Stream, Editors[I].Name);
    WriteText(Stream, Editors[I].Text);
    WriteInt(Stream, Editors[I].Kind);
    if Editors[I].HasChildren then
      WriteRows(Stream, Editors[I].Children)
    else
      WriteInt(Stream, 0);
  end;
end;

procedure TInspectorEditors.ReadData(Stream: TStream);
var
  N: Int32;
begin
  BeginUpdate;
  try
    Clear;
    N := ReadInt(Stream);
    if N = NestedRowsMarker then
      ReadRows(Stream, Self, ReadInt(Stream), True)
    else
      ReadRows(Stream, Self, N, False);
  finally
    EndUpdate;
  end;
end;

procedure TInspectorEditors.WriteData(Stream: TStream);
begin
  WriteInt(Stream, NestedRowsMarker);
  WriteRows(Stream, Self);
end;

procedure TInspectorEditors.BeginUpdate;
begin
  Inc(FUpdateCount);
end;

procedure TInspectorEditors.EndUpdate;
begin
  Dec(FUpdateCount);
  Change(nil);
end;

procedure TInspectorEditors.Clear;
var
  I: Integer;
begin
  BeginUpdate;
  try
    for I := FList.Count - 1 downto 0 do
      TObject(FList[I]).Free;
  finally
    EndUpdate;
  end;
end;

function TInspectorEditors.GetCount: Integer;
begin
  Result := FList.Count;
end;

function TInspectorEditors.GetEditor(Index: Integer): TInspectorEditor;
begin
  Result := TInspectorEditor(FList[Index]);
end;

procedure TInspectorEditors.SetEditor(Index: Integer; Value: TInspectorEditor);
begin
  TInspectorEditor(FList[Index]).Assign(Value);
end;

{ TInspectObject }

constructor TInspectObject.Create;
begin
  inherited Create;
end;

destructor TInspectObject.Destroy;
begin
  if FInspector <> nil then
    FInspector.InspectObject := nil;
  inherited Destroy;
end;

procedure TInspectObject.Change;
begin
  FChanged := True;
  if Assigned(FOnChange) then
    FOnChange(Self);
end;

procedure TInspectObject.Edit;
begin
  if Assigned(FOnEdit) then
    FOnEdit(Self);
end;

procedure TInspectObject.EditorValidated(Editor: TInspectorEditor);
begin
  UpdateField(Editor);
end;

procedure TInspectObject.BuildEditors(Editors: TInspectorEditors);
begin
end;

procedure TInspectObject.ConnectInspector;
begin
  if FInspector <> nil then
    BuildEditors(FInspector.FEditors);
end;

procedure TInspectObject.DisconnectInspector;
begin
  if Assigned(FOnDisconnect) then
    FOnDisconnect(Self);
end;

function TInspectObject.EditorByName(const EditorName: string): TInspectorEditor;
begin
  if FInspector <> nil then
    Result := FInspector.FEditors.Find(EditorName)
  else
    Result := nil;
end;

procedure TInspectObject.UpdateField(Editor: TInspectorEditor);
begin
end;

function TInspectObject.GetCaption: string;
begin
  Result := '';
end;

procedure TInspectObject.SetEditorText(const EditorName: string;
  const EditorText: string);
var
  Editor: TInspectorEditor;
begin
  if (FInspector <> nil) and (FInspector.InspectObject = Self) then
  begin
    Editor := EditorByName(EditorName);
    if Editor <> nil then
      Editor.Text := EditorText;
  end;
end;

{ TInspectContainer }

constructor TInspectContainer.Create;
begin
  inherited Create;
  FList := TList.Create;
end;

destructor TInspectContainer.Destroy;
begin
  Clear;
  FList.Free;
  inherited Destroy;
end;

procedure TInspectContainer.Clear;
var
  I: Integer;
begin
  FClearing := True;
  try
    if OwnsObjects then
      for I := 0 to FList.Count - 1 do
        TObject(FList[I]).Free;
    FList.Clear;
  finally
    FClearing := False;
  end;
end;

function TInspectContainer.IndexOf(Instance: TObject): Integer;
begin
  Result := FList.IndexOf(Instance);
end;

function TInspectContainer.Get(Index: Integer): TObject;
begin
  Result := TObject(FList[Index]);
end;

function TInspectContainer.GetCount: Integer;
begin
  Result := FList.Count;
end;

procedure TInspectContainer.RemoveItem(Instance: TObject);
begin
  if not FClearing then
    FList.Remove(Instance);
end;

procedure TInspectContainer.InsertItem(Instance: TObject);
begin
  FList.Add(Instance);
end;

function TInspectContainer.GetIndex(Instance: TObject): Integer;
begin
  Result := FList.IndexOf(Instance);
end;

procedure TInspectContainer.SetIndex(Instance: TObject; Index: Integer);
begin
  FList.Move(FList.IndexOf(Instance), Index);
end;

function TInspectContainer.GetOwnsObjects: Boolean;
begin
  Result := True;
end;

{ TInspectorEdit }

constructor TInspectorEdit.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FInspector := AOwner as TCustomInspector;
  ControlStyle := ControlStyle + [csNoDesignSelectable];
  AutoHeight := False;
  ButtonKind := pbNone;
  InnerEdit.OnClick := InnerClick;
  InnerEdit.OnKeyPress := InnerKeyPress;
end;

procedure TInspectorEdit.Configure(Editor: TInspectorEditor);
var
  A: TEditorAttributes;
  R: Boolean;
  C: TColorB;
begin
  if Editor = nil then
  begin
    SetPopup(nil);
    Exit;
  end;
  A := Editor.Attributes;
  R := (not Editor.Editable) or (eaReadOnly in A);
  ReadOnly := R;
  { Use the resolved color of the inspector, as its Color may be clDefault }
  C := FInspector.CurrentColor;
  if R then
    InnerEdit.Color := C.Color
  else
    InnerEdit.Color := clWindow;
  SetPopup(Editor.GetPopup);
  { A value which cannot be changed has no button }
  if (not (eaButton in A)) or (not Editor.Editable) then
    ButtonKind := pbNone
  else if eaEllipseButton in A then
    ButtonKind := pbEllipsis
  else
    ButtonKind := pbDropDown;
  Invalidate;
end;

procedure TInspectorEdit.FocusText;
begin
  FocusEdit;
end;

function TInspectorEdit.TextHeightNeeded: Integer;
begin
  Result := EditHeight;
end;

function TInspectorEdit.GetCharCase: TEditCharCase;
begin
  Result := InnerEdit.CharCase;
end;

procedure TInspectorEdit.SetCharCase(Value: TEditCharCase);
begin
  InnerEdit.CharCase := Value;
end;

procedure TInspectorEdit.InnerClick(Sender: TObject);
begin
  { Clicking the value drops down the popup when the inspector auto pops up,
    and clicking text which cannot be typed presses the button }
  if (not Enabled) or (ButtonKind = pbNone) then
    Exit;
  if ReadOnly or (FInspector.AutoPopup and (ButtonKind = pbDropDown) and
    (GetPopup <> nil)) then
    DoButtonPress;
end;

procedure TInspectorEdit.InnerKeyPress(Sender: TObject; var Key: Char);
var
  E: TInspectorEditor;
begin
  E := FInspector.FActive;
  if (E <> nil) and (eaKeyPress in E.Attributes) then
    E.KeyPress(Key);
end;

function TInspectorEdit.PopupSize: TPointI;
begin
  if FInspector.FActive <> nil then
    Result := FInspector.FActive.PopupSize(Width)
  else
    Result := inherited PopupSize;
end;

procedure TInspectorEdit.DoDropDown;
begin
  inherited DoDropDown;
  if FInspector.FActive <> nil then
    FInspector.FActive.DropDown;
end;

procedure TInspectorEdit.DoButtonPress;
begin
  if (ButtonKind = pbDropDown) and (GetPopup <> nil) then
    inherited DoButtonPress
  else if FInspector.FActive <> nil then
    FInspector.FActive.Click;
end;

procedure TInspectorEdit.DoEditKeyDown(var Key: Word; Shift: TShiftState);
begin
  FInspector.EditKeyDown(Key, Shift);
end;

procedure TInspectorEdit.DoEditExit;
var
  E: TInspectorEditor;
begin
  inherited DoEditExit;
  E := FInspector.FActive;
  if (E <> nil) and (not DroppedDown) and (Text <> E.Text) then
    FInspector.Submit(E, Text);
end;

procedure TInspectorEdit.AdjustHeight;
begin
  inherited AdjustHeight;
  if FInspector <> nil then
    FInspector.UpdateItemHeight;
end;

function TInspectorEdit.GetButtonRect: TRectI;
begin
  if ButtonKind = pbNone then
    Exit(inherited GetButtonRect);
  { Inside a margin of one pixel, as wide as it is tall }
  Result := ClientRect;
  Result.Inflate(-1, -1);
  Result.Left := Result.Right - Result.Height;
end;

function TInspectorEdit.GetEditRect: TRectI;
begin
  Result := ClientRect;
  Result.Left := Result.Left + 2;
  if ButtonKind <> pbNone then
    Result.Right := GetButtonRect.Left - 1;
end;

procedure TInspectorEdit.Draw;
var
  R: TRectI;
  C: TColorB;
begin
  R := ClientRect;
  if ReadOnly then
    FillRectColor(Surface, R, FInspector.CurrentColor)
  else
    FillRectColor(Surface, R, clWindow);
  if ButtonKind = pbNone then
    Exit;
  C := clWindowText;
  R := GetButtonRect;
  if ButtonDown or DroppedDown then
    FillRectColor(Surface, R, C.Fade(0.2))
  else if ButtonHot then
    FillRectColor(Surface, R, C.Fade(0.1));
  if not Enabled then
    C := clGrayText;
  DrawButtonGlyph(R, C);
end;

procedure TInspectorEdit.DrawButtonGlyph(const Rect: TRectI; Color: TColorB);
var
  E: TInspectorEditor;
begin
  E := FInspector.FActive;
  if (E <> nil) and (eaDrawButton in E.Attributes) then
    E.DrawButton(Surface, Rect, Color)
  else
    inherited DrawButtonGlyph(Rect, Color);
end;

{ TInspectorHint }

constructor TInspectorHint.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FInspector := AOwner as TCustomInspector;
  FIndex := -1;
end;

procedure TInspectorHint.ShowText(const Text: string; Index: Integer;
  Value: Boolean; const Bounds: TRectI; TextLeft: Integer; Bold: Boolean);
var
  P: TPoint;
  R: TRect;
begin
  if Visible and (Caption = Text) and (FIndex = Index) and (FValue = Value) then
    Exit;
  FIndex := Index;
  FValue := Value;
  FTextLeft := TextLeft;
  FBold := Bold;
  P := FInspector.ClientToScreen(Point(Bounds.Left, Bounds.Top));
  R := Rect(P.X, P.Y, P.X + Bounds.Width, P.Y + Bounds.Height);
  { Exactly where it is asked to be, not moved to fit the monitor, so its text
    stays over the text of the row }
  ActivateWithBounds(R, Text);
  Invalidate;
end;

procedure TInspectorHint.Paint;
var
  S: ISurface;
  R: TRectI;
  C: TColorB;
  F: IFont;
begin
  S := NewSurface(Canvas);
  R := ClientRect;
  FillRectColor(S, R, clInfoBk);
  C := clInfoText;
  StrokeRectColor(S, R, C.Fade(0.5));
  F := NewFont(FInspector.Font);
  if FBold then
    F.Style := F.Style + [fsBold];
  F.Color := clInfoText;
  { The same rect and direction the inspector draws the text with }
  R.Left := FTextLeft;
  S.TextOut(F, Caption, R, drLeft);
end;

procedure TInspectorHint.MouseDown(Button: TMouseButton; Shift: TShiftState;
  X, Y: Integer);
begin
  inherited MouseDown(Button, Shift, X, Y);
  Hide;
  if Button = mbLeft then
    FInspector.ClickRow(FIndex, FValue);
end;

procedure TInspectorHint.MouseLeave;
var
  P: TPoint;
  R: TRectI;
begin
  inherited MouseLeave;
  P := FInspector.ScreenToClient(Mouse.CursorPos);
  R := FInspector.ClientRect;
  if not R.Contains(P.X, P.Y) then
    Hide;
end;

{ TCustomInspector }

const
  { The distance from the line between the columns where it can be dragged }
  SplitGrab = 3;
  { The least width of each column when the line is dragged }
  SplitMargin = 50;
  { The longest pause between letters typed in an incremental search }
  SearchDelay = 1000;
  { The distance from the line between the columns to the drawn values. It
    lines them up with the text of the edit placed over the selected value,
    which the edit draws inside its own padding, so values do not shift
    sideways as rows are selected. It was measured on gtk3. }
  ValueIndent = 7;
  { The size of the check box of a row with eaCheckBox, and the space between
    it and the text of the value }
  CheckSize = 13;
  CheckGap = 6;
  { The distance from the left of a row to its name when no row has nested
    rows }
  NameIndent = 5;
  { The glyphs of rows with nested rows are chevron down $F0140 and chevron
    right $F0142 from the material design icons font encoded as utf8 }
  GlyphFont = 'Material Design Icons';
  GlyphExpanded = #$F3#$B0#$85#$80;
  GlyphCollapsed = #$F3#$B0#$85#$82;

constructor TCustomInspector.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FAutoPopup := True;
  FEditors := TInspectorEditors.Create(Self);
  FRows := TList.Create;
  FInplaceEdit := TInspectorEdit.Create(Self);
  FInplaceEdit.Visible := False;
  FInplaceEdit.Parent := Self;
  FSplitPos := Width div 2;
end;

destructor TCustomInspector.Destroy;
begin
  Application.RemoveAsyncCalls(Self);
  InspectObject := nil;
  FActive := nil;
  FEditors.Free;
  FEditors := nil;
  FRows.Free;
  FRows := nil;
  inherited Destroy;
end;

procedure TCustomInspector.CreateWnd;
begin
  inherited CreateWnd;
  { The item index can be set before the window exists, such as when it is
    loaded from a form, without the row being set up for editing }
  if Selected <> FActive then
    ActivateRow(ItemIndex);
  UpdateItemHeight;
end;

procedure TCustomInspector.UpdateItemHeight;
begin
  if not HandleAllocated then
    ApplyItemHeight
  else if not FHeightQueued then
  begin
    FHeightQueued := True;
    Application.QueueAsyncCall(AsyncItemHeight, 0);
  end;
end;

procedure TCustomInspector.AsyncItemHeight(Data: PtrInt);
begin
  FHeightQueued := False;
  ApplyItemHeight;
end;

procedure TCustomInspector.ApplyItemHeight;
var
  H: Integer;
begin
  H := TextHeight + 6;
  { On some widgetsets an edit needs more height than its text. The edit does
    not exist yet when the font is set while the inspector is created. }
  if (FInplaceEdit <> nil) and FInplaceEdit.HandleAllocated and
    (FInplaceEdit.TextHeightNeeded + 1 > H) then
    H := FInplaceEdit.TextHeightNeeded + 1;
  if H <> ItemHeight then
    ItemHeight := H;
  UpdateControls(ItemIndex);
end;

procedure TCustomInspector.FontChanged(Sender: TObject);
begin
  inherited FontChanged(Sender);
  UpdateItemHeight;
  Invalidate;
end;

function TCustomInspector.NearSplit(X: Integer): Boolean;
begin
  Result := (Count > 0) and (X > FSplitPos - SplitGrab) and (X < FSplitPos + SplitGrab);
end;

procedure TCustomInspector.CMDesignHitTest(var Message: TCMDesignHitTest);
begin
  { Let the line between the columns be dragged in the form designer }
  Message.Result := Ord(NearSplit(Message.XPos));
end;

procedure TCustomInspector.DoEnter;
begin
  inherited DoEnter;
  { While the mouse is pressed the focus stays on the list, as the list stops
    tracking the mouse when it loses the focus. MouseUp moves it later. }
  if FPressing then
    Exit;
  { Without incremental search the focus belongs in the value }
  if (not FIncrementalSearch) and (FActive <> nil) and
    (not FInplaceEdit.ContainsControl(Screen.ActiveControl)) then
    FInplaceEdit.FocusText;
end;

procedure TCustomInspector.KeyDown(var Key: Word; Shift: TShiftState);
begin
  { Right and left expand and collapse rows while the names have the focus }
  if (Shift = []) and ExpandKey(Key) then
    Exit;
  { Return or F2 moves the focus from the names to the value }
  if ((Key = VK_RETURN) or (Key = VK_F2)) and (FActive <> nil) then
  begin
    FInplaceEdit.FocusText;
    Key := 0;
    Exit;
  end;
  inherited KeyDown(Key, Shift);
end;

procedure TCustomInspector.KeyPress(var Key: Char);
var
  T: QWord;
  I: Integer;
begin
  if FIncrementalSearch and (Key >= ' ') then
  begin
    T := GetTickCount64;
    if T - FSearchTime > SearchDelay then
      FSearch := '';
    FSearchTime := T;
    FSearch := FSearch + Key;
    for I := 0 to FRows.Count - 1 do
      if RowEditor(I).Name.BeginsWith(FSearch, True) then
      begin
        ItemIndex := I;
        Break;
      end;
    Key := #0;
  end;
  inherited KeyPress(Key);
end;

procedure TCustomInspector.MouseDown(Button: TMouseButton; Shift: TShiftState;
  X, Y: Integer);
var
  R: TRectI;
  I: Integer;
begin
  HideHintText;
  if (Button = mbLeft) and NearSplit(X) then
  begin
    FSplitting := True;
    MouseCapture := True;
    Exit;
  end;
  { The list selects rows while the mouse is dragged, but stops when it loses
    the focus, so the focus is not moved to the value until MouseUp }
  if Button = mbLeft then
    FPressing := True;
  inherited MouseDown(Button, Shift, X, Y);
  if Button = mbLeft then
  begin
    { Clicking the glyph of a row with nested rows expands or collapses it }
    FDownX := X;
    FDownOnGlyph := False;
    I := ItemAtPos(TPointI.Create(X, Y), True);
    if (I > -1) and RowEditor(I).HasChildren and
      GlyphRect(ItemRect(I), RowEditor(I)).Contains(X, Y) then
    begin
      FDownOnGlyph := True;
      ToggleRow(I);
    end;
    FPressIndex := ItemIndex;
    FPressValue := X > FSplitPos;
    { Clicking a check box toggles it, a little outside the box included.
      The press then counts as a press on the name, so a popup of the value
      is not dropped down. }
    if (I > -1) and (I = ItemIndex) and (not (csDesigning in ComponentState)) and
      (eaCheckBox in RowEditor(I).Attributes) and RowEditor(I).Editable then
    begin
      R := CheckRect(ItemRect(I));
      R.Inflate(2, 2);
      if R.Contains(X, Y) then
      begin
        FPressValue := False;
        RowEditor(I).Toggle;
      end;
    end;
  end;
end;

procedure TCustomInspector.DblClick;
begin
  inherited DblClick;
  { Double clicking a name expands or collapses its row, unless the glyph was
    clicked, which has already done so }
  if (FDownX < FSplitPos) and (not FDownOnGlyph) and (ItemIndex > -1) then
    ToggleRow(ItemIndex);
end;

procedure TCustomInspector.MouseMove(Shift: TShiftState; X, Y: Integer);
var
  I, Offset: Integer;
  S: string;
  R: TRectI;
  Bold: Boolean;
begin
  if FSplitting then
  begin
    if X < SplitMargin then
      X := SplitMargin;
    if X > ClientWidth - SplitMargin then
      X := ClientWidth - SplitMargin;
    SplitPos := X;
    Exit;
  end;
  inherited MouseMove(Shift, X, Y);
  if NearSplit(X) then
    Cursor := crHSplit
  else
    Cursor := crDefault;
  if MouseCapture or (csDesigning in ComponentState) then
    Exit;
  { Show the whole name or value when it does not fit }
  I := ItemAtPos(TPointI.Create(X, Y), True);
  if I < 0 then
  begin
    HideHintText;
    Exit;
  end;
  R := ItemRect(I);
  if X < FSplitPos then
  begin
    { The hint starts just before the name, leaving the glyph of a row with
      nested rows uncovered }
    S := RowEditor(I).Name;
    Bold := (FStyle = isFlat) and (I = ItemIndex);
    Offset := NameOffset(RowEditor(I));
    if R.Left + Offset + TextWidthOf(S, Bold) > FSplitPos - 2 then
      ShowHintText(S, I, False, R.Left + Offset - 2, 2, Bold)
    else
      HideHintText;
  end
  else
  begin
    { Values drawn by their editors do not have their text in a fixed place }
    S := RowEditor(I).Text;
    Offset := ValueOffset(RowEditor(I));
    if (not (eaDrawInline in RowEditor(I).Attributes)) and
      (FSplitPos + Offset + TextWidthOf(S, False) > ClientWidth) then
      ShowHintText(S, I, True, FSplitPos, Offset, False)
    else
      HideHintText;
  end;
end;

procedure TCustomInspector.MouseUp(Button: TMouseButton; Shift: TShiftState;
  X, Y: Integer);
var
  F: TCustomForm;
begin
  if FSplitting then
  begin
    FSplitting := False;
    MouseCapture := False;
    { Tell the form designer the split position changed }
    if csDesigning in ComponentState then
    begin
      F := GetParentForm(Self);
      if (F <> nil) and (F.Designer <> nil) then
        F.Designer.Modified;
    end;
    Exit;
  end;
  inherited MouseUp(Button, Shift, X, Y);
  if (Button <> mbLeft) or (not FPressing) then
    Exit;
  FPressing := False;
  ClickAction(ItemIndex = FPressIndex);
end;

{ Act on a click once the row is selected. Clicking a value moves the focus to
  it, and drops down its popup when the inspector auto pops up and the mouse
  was not dragged to another row. }

procedure TCustomInspector.ClickAction(SameRow: Boolean);
begin
  if (csDesigning in ComponentState) or (FActive = nil) then
    Exit;
  if FPressValue then
  begin
    FInplaceEdit.FocusText;
    if FAutoPopup and SameRow and
      (eaButton in FActive.Attributes) and (FActive.GetPopup <> nil) then
      FInplaceEdit.DropDown;
  end
  else if not FIncrementalSearch then
    FInplaceEdit.FocusText;
end;

{ Click the name or value of a row, for a click on the hint over it }

procedure TCustomInspector.ClickRow(Index: Integer; Value: Boolean);
begin
  if (Index < 0) or (Index >= Count) then
    Exit;
  if CanFocus then
    SetFocus;
  ItemIndex := Index;
  FPressIndex := Index;
  FPressValue := Value;
  ClickAction(True);
end;

procedure TCustomInspector.MouseLeave;
var
  R: TRectI;
begin
  inherited MouseLeave;
  { The hint is placed under the mouse, so moving onto it is not leaving }
  if (FHint <> nil) and FHint.Visible then
  begin
    R := FHint.BoundsRect;
    if R.Contains(Mouse.CursorPos.X, Mouse.CursorPos.Y) then
      Exit;
  end;
  HideHintText;
end;

procedure TCustomInspector.ShowHintText(const Text: string; Index: Integer;
  Value: Boolean; Left, TextLeft: Integer; Bold: Boolean);
const
  { Room after the text, as the text is measured with the canvas but drawn
    with the surface, which can be a little wider }
  TextRight = 6;
var
  R: TRectI;
begin
  if FHint = nil then
    FHint := TInspectorHint.Create(Self);
  R := ItemRect(Index);
  R := TRectI.Create(Left, R.Top, TextLeft + TextWidthOf(Text, Bold) + TextRight,
    ItemHeight);
  FHint.ShowText(Text, Index, Value, R, TextLeft, Bold);
end;

procedure TCustomInspector.HideHintText;
begin
  if (FHint <> nil) and FHint.Visible then
    FHint.Hide;
end;

function TCustomInspector.TextWidthOf(const Text: string; Bold: Boolean): Integer;
var
  B: TBitmap;
begin
  if not Bold then
    Exit(TextSize(Text).X);
  B := TBitmap.Create;
  try
    B.Canvas.Font := Font;
    B.Canvas.Font.Style := B.Canvas.Font.Style + [fsBold];
    Result := B.Canvas.TextWidth(Text);
  finally
    B.Free;
  end;
end;

procedure TCustomInspector.Resize;
begin
  inherited Resize;
  UpdateControls(ItemIndex);
end;

procedure TCustomInspector.Scroll(Delta: Integer);
begin
  HideHintText;
  { While the shown rows are rebuilt the top row can change and change back,
    so the window is not scrolled, and the rows are drawn again afterwards }
  if FRebuilding then
    Exit;
  inherited Scroll(Delta);
  { Scrolling the window does not move the edit }
  UpdateControls(ItemIndex);
end;

function TCustomInspector.RealGetText: TCaption;
begin
  if FInplaceEdit = nil then
    Result := ''
  else
    Result := FInplaceEdit.Text;
end;

procedure TCustomInspector.DrawBackground(const Rect: TRectI);
begin
  FillRectColor(Surface, Rect, CurrentColor);
end;

procedure TCustomInspector.DrawItem(Index: Integer; var Rect: TRectI;
  State: TDrawState);
var
  Editor: TInspectorEditor;
  Selected: Boolean;
  R: TRectI;
  C, Grid: TColorB;
  F, G: IFont;
  P: IPen;
  Y: Float;
begin
  Editor := RowEditor(Index);
  Selected := Index = ItemIndex;
  { The grid lines are halfway between the button shadow color and the
    background, so they are visible but faint on light and dark themes }
  Grid := CurrentColor;
  Grid := Grid.Blend(clBtnShadow, 0.5);
  { The background of the name, in the highlight color for the selected row,
    and of the value }
  R := Rect;
  R.Right := FSplitPos;
  if Selected then
    FillRectColor(Surface, R, clHighlight)
  else
    FillRectColor(Surface, R, CurrentColor);
  R := Rect;
  R.Left := FSplitPos;
  if (FStyle = isFlat) or (Selected and not FReadOnly) then
    FillRectColor(Surface, R, clWindow)
  else
    FillRectColor(Surface, R, CurrentColor);
  { The line between the columns }
  FillRectColor(Surface, TRectI.Create(FSplitPos - 1, Rect.Top, 1, Rect.Height), Grid);
  { The classic style draws a line along the top of the selected row }
  if (FStyle = isClassic) and Selected then
    FillRectColor(Surface, TRectI.Create(Rect.Left, Rect.Top, Rect.Width, 1), Grid);
  { The dotted line which separates every row from the row below it }
  P := NewPen(Grid);
  P.LinePattern := pnDot;
  Y := Rect.Bottom - 0.5;
  Surface.MoveTo(Rect.Left, Y);
  Surface.LineTo(Rect.Right, Y);
  Surface.Stroke(P);
  { The name }
  F := NewFont(Font);
  if (FStyle = isFlat) and Selected then
    F.Style := F.Style + [fsBold];
  if not Enabled then
    F.Color := clGrayText
  else if Selected then
    F.Color := clHighlightText;
  { A row with nested rows has a chevron glyph from the material design icons
    font, pointing down when it is expanded and right when collapsed }
  if Editor.HasChildren then
  begin
    G := NewFont(Font);
    G.Name := GlyphFont;
    G.Color := F.Color;
    if Editor.Expanded then
      Surface.TextOut(G, GlyphExpanded, GlyphRect(Rect, Editor), drCenter)
    else
      Surface.TextOut(G, GlyphCollapsed, GlyphRect(Rect, Editor), drCenter);
  end;
  R := Rect;
  R.Left := Rect.Left + NameOffset(Editor);
  R.Right := FSplitPos - 2;
  Surface.TextOut(F, Editor.Name, R, drLeft);
  { The value, grayed when it cannot be changed }
  if (not Editor.Editable) or (not Enabled) then
    C := clGrayText
  else if FStyle = isClassic then
    C := clHighlight
  else
    C := clWindowText;
  { A check box to the left of the text }
  if eaCheckBox in Editor.Attributes then
  begin
    R := CheckRect(Rect);
    Grid := clWindowText;
    if Editor.Editable and Enabled then
      FillRectColor(Surface, R, clWindow)
    else
      Grid := clGrayText;
    StrokeRectColor(Surface, R, Grid.Fade(0.6));
    if Editor.GetChecked then
    begin
      Surface.MoveTo(R.X + 3, R.Y + R.Height / 2);
      Surface.LineTo(R.X + R.Width * 0.42, R.Bottom - 3);
      Surface.LineTo(R.Right - 3, R.Y + 3);
      Surface.Stroke(NewPen(Grid, 2));
    end;
  end;
  R := Rect;
  R.Left := FSplitPos + ValueOffset(Editor);
  if eaDrawInline in Editor.Attributes then
    Editor.DrawInline(Surface, R, C)
  else
    Editor.DrawText(Surface, Editor.Text, R, C);
end;

procedure TCustomInspector.ActivateRow(Index: Integer);
begin
  if FActive <> nil then
    FActive.Active := False;
  FActive := nil;
  if (Index > -1) and (Index < FRows.Count) then
  begin
    FActive := RowEditor(Index);
    FActive.Active := True;
    FInplaceEdit.Text := FActive.Text;
  end;
  UpdateControls(Index);
end;

procedure TCustomInspector.SelectItem(PriorIndex: Integer; NewIndex: Integer;
  var CanSelect: Boolean);
begin
  { While the shown rows are rebuilt the row is selected again afterwards }
  if FRebuilding then
  begin
    inherited SelectItem(PriorIndex, NewIndex, CanSelect);
    Exit;
  end;
  { Accept the value of the row being left if it was changed. Return and the
    popups have already accepted values which were not changed since. }
  if (FActive <> nil) and (FInplaceEdit.Text <> FActive.Text) then
    Submit(FActive, FInplaceEdit.Text);
  if PriorIndex > 0 then
    InvalidateItem(PriorIndex - 1);
  if PriorIndex > -1 then
    InvalidateItem(PriorIndex);
  if NewIndex > 0 then
    InvalidateItem(NewIndex - 1);
  inherited SelectItem(PriorIndex, NewIndex, CanSelect);
  if CanSelect then
    ActivateRow(NewIndex);
end;

function TCustomInspector.Submit(Editor: TInspectorEditor; const Value: string): Boolean;
begin
  if Editor = nil then
    Exit(False);
  { Rows which cannot be changed keep their value }
  if not Editor.Editable then
    Exit(True);
  { Text which has not changed is always accepted, and text which can not be
    typed was changed some other way, such as with a dialog }
  Result := (Value = Editor.Text) or (eaReadOnly in Editor.Attributes) or
    Editor.TrySetText(Value);
  if Result then
  begin
    Editor.Change;
    EditorValidated(Editor);
  end
  else
  begin
    Revert(Editor);
    DoInvalidValue(Editor, Value);
  end;
end;

procedure TCustomInspector.Revert(Editor: TInspectorEditor);
begin
  if (Editor = nil) or (Editor <> FActive) then
    Exit;
  FInplaceEdit.Text := Editor.Text;
  if FInplaceEdit.ContainsControl(Screen.ActiveControl) then
    FInplaceEdit.FocusText;
end;

procedure TCustomInspector.EditorValidated(Editor: TInspectorEditor);
begin
  if FInspectObject <> nil then
    FInspectObject.EditorValidated(Editor);
  if Assigned(FOnEditorValidated) then
    FOnEditorValidated(Self, Editor);
end;

procedure TCustomInspector.DoInvalidValue(Editor: TInspectorEditor; const Value: string);
begin
  if Assigned(FOnInvalidValue) then
    FOnInvalidValue(Self, Editor, Value);
end;

procedure TCustomInspector.EditKeyDown(var Key: Word; Shift: TShiftState);
begin
  if ssAlt in Shift then
    Exit;
  { A value which can not be typed has no caret to move, so right and left
    expand and collapse its row }
  if FInplaceEdit.ReadOnly and (Shift = []) and ExpandKey(Key) then
    Exit;
  case Key of
    VK_UP:
      begin
        if ItemIndex > 0 then
          ItemIndex := ItemIndex - 1;
        Key := 0;
      end;
    VK_DOWN:
      begin
        if ItemIndex < Count - 1 then
          ItemIndex := ItemIndex + 1;
        Key := 0;
      end;
    VK_ESCAPE:
      Revert(FActive);
  end;
end;

procedure TCustomInspector.UpdateControls(Index: Integer);
var
  R: TRectI;
  L: Integer;
begin
  if FInplaceEdit = nil then
    Exit;
  if (Index > -1) and (Index < Count) then
  begin
    R := ItemRect(Index);
    { The edit starts after the check box of a row which has one, so the box
      stays visible and the text lines up with the text drawn in other rows }
    L := FSplitPos + 1;
    if (Index < FRows.Count) and (eaCheckBox in RowEditor(Index).Attributes) then
      L := L + ValueOffset(RowEditor(Index)) - ValueIndent;
    FInplaceEdit.SetBounds(L, R.Top, R.Right - L, ItemHeight - 1);
    FInplaceEdit.Visible := True;
  end
  else
    FInplaceEdit.Visible := False;
end;

procedure TCustomInspector.EditorChange(Item: TInspectorEditor);
var
  I: Integer;
begin
  if (FEditors = nil) or (FRows = nil) or (csDestroying in ComponentState) then
    Exit;
  if Item <> nil then
  begin
    if (Item = FActive) and (Item.Text <> FInplaceEdit.Text) then
      FInplaceEdit.Text := Item.Text;
    I := FRows.IndexOf(Item);
    if I > -1 then
      InvalidateItem(I);
  end
  else
    { The rows changed, so keep the selected row if it is still there }
    BuildRows(FActive);
end;

procedure TCustomInspector.ExpandChange(Editor: TInspectorEditor);
begin
  if (FEditors = nil) or (FRows = nil) or (csDestroying in ComponentState) then
    Exit;
  BuildRows(FActive);
end;

procedure TCustomInspector.BuildRows(Keep: TInspectorEditor);

  procedure AddRows(Editors: TInspectorEditors);
  var
    E: TInspectorEditor;
    I: Integer;
  begin
    for I := 0 to Editors.Count - 1 do
    begin
      E := Editors[I];
      FRows.Add(E);
      if E.HasChildren then
      begin
        FHasNesting := True;
        if E.Expanded then
          AddRows(E.Children);
      end;
    end;
  end;

var
  T, I: Integer;
begin
  FRows.Clear;
  FHasNesting := False;
  AddRows(FEditors);
  { Changing the count selects the first row, which scrolls to the top. The
    top row is put back, and nothing is scrolled on the screen while this is
    done, so the rows do not jump. }
  T := TopIndex;
  FRebuilding := True;
  try
    Count := FRows.Count;
    TopIndex := T;
  finally
    FRebuilding := False;
  end;
  { A row which is no longer shown is replaced by the row it is nested under }
  while (Keep <> nil) and (FRows.IndexOf(Keep) < 0) do
    Keep := Keep.Parent;
  I := FRows.IndexOf(Keep);
  if (I < 0) and (FRows.Count > 0) then
    I := 0;
  if I <> ItemIndex then
    ItemIndex := I;
  if I < 0 then
    ActivateRow(-1)
  else if FActive <> RowEditor(I) then
    ActivateRow(I)
  else
    UpdateControls(I);
  Invalidate;
end;

function TCustomInspector.RowEditor(Index: Integer): TInspectorEditor;
begin
  Result := TInspectorEditor(FRows[Index]);
end;

{ Rows are indented by the width of the glyph, which is as wide as a line of
  text is tall }

function TCustomInspector.LevelIndent: Integer;
begin
  Result := TextHeight;
end;

function TCustomInspector.NameOffset(Editor: TInspectorEditor): Integer;
begin
  { Without nested rows there are no glyphs, and names keep their place }
  if FHasNesting then
    Result := 2 + (Editor.Level + 1) * LevelIndent + 2
  else
    Result := NameIndent;
end;

function TCustomInspector.GlyphRect(const Row: TRectI;
  Editor: TInspectorEditor): TRectI;
begin
  Result := TRectI.Create(Row.Left + 2 + Editor.Level * LevelIndent, Row.Top,
    LevelIndent, Row.Height);
end;

{ The check box of a row with eaCheckBox, at the left of the value }

function TCustomInspector.CheckRect(const Row: TRectI): TRectI;
begin
  Result := TRectI.Create(FSplitPos + ValueIndent,
    Row.Top + (Row.Height - CheckSize) div 2, CheckSize, CheckSize);
end;

{ The distance from the line between the columns to the text of a value }

function TCustomInspector.ValueOffset(Editor: TInspectorEditor): Integer;
begin
  Result := ValueIndent;
  if eaCheckBox in Editor.Attributes then
    Result := Result + CheckSize + CheckGap;
end;

function TCustomInspector.InitialExpanded(Level: Integer): Boolean;
begin
  case FExpandChildren of
    ieExpanded: Result := True;
    ieFirstLevel: Result := Level = 0;
  else
    Result := False;
  end;
end;

{ Rows loaded from a form get their nested rows before ExpandChildren may have
  been loaded, so they are expanded or collapsed again once it is }

procedure TCustomInspector.ApplyInitialExpand(Editors: TInspectorEditors);
var
  E: TInspectorEditor;
  I: Integer;
begin
  for I := 0 to Editors.Count - 1 do
  begin
    E := Editors[I];
    if E.HasChildren then
    begin
      E.FExpanded := InitialExpanded(E.Level);
      ApplyInitialExpand(E.Children);
    end;
  end;
end;

procedure TCustomInspector.Loaded;
begin
  inherited Loaded;
  ApplyInitialExpand(FEditors);
  BuildRows(FActive);
end;

procedure TCustomInspector.ToggleRow(Index: Integer);
var
  E: TInspectorEditor;
begin
  if (Index < 0) or (Index >= FRows.Count) then
    Exit;
  E := RowEditor(Index);
  if E.HasChildren then
    E.Expanded := not E.Expanded;
end;

{ Right expands the selected row, and left collapses it or selects the row it
  is nested under. Returns true and clears Key if the key was used. }

function TCustomInspector.ExpandKey(var Key: Word): Boolean;
var
  E: TInspectorEditor;
begin
  Result := False;
  E := Selected;
  if E = nil then
    Exit;
  if Key = VK_RIGHT then
  begin
    if E.HasChildren and not E.Expanded then
    begin
      E.Expanded := True;
      Result := True;
    end;
  end
  else if Key = VK_LEFT then
  begin
    if E.HasChildren and E.Expanded then
    begin
      E.Expanded := False;
      Result := True;
    end
    else if E.Parent <> nil then
    begin
      Selected := E.Parent;
      Result := True;
    end;
  end;
  if Result then
    Key := 0;
end;

function TCustomInspector.GetCharCase: TEditCharCase;
begin
  Result := FInplaceEdit.CharCase;
end;

procedure TCustomInspector.SetCharCase(Value: TEditCharCase);
begin
  FInplaceEdit.CharCase := Value;
end;

procedure TCustomInspector.SetEditors(Value: TInspectorEditors);
begin
  FEditors.Assign(Value);
end;

procedure TCustomInspector.SetInspectObject(Value: TInspectObject);
begin
  if Value <> FInspectObject then
  begin
    FEditors.BeginUpdate;
    try
      FEditors.Clear;
      if FInspectObject <> nil then
      begin
        FInspectObject.DisconnectInspector;
        FInspectObject.FInspector := nil;
      end;
      FInspectObject := Value;
      if FInspectObject <> nil then
      begin
        FInspectObject.FInspector := Self;
        FInspectObject.ConnectInspector;
      end;
    finally
      FEditors.EndUpdate;
    end;
    if Assigned(FOnInspect) then
      FOnInspect(Self);
  end;
end;

procedure TCustomInspector.SetReadOnly(Value: Boolean);
begin
  if Value <> FReadOnly then
  begin
    FReadOnly := Value;
    if FActive <> nil then
      FInplaceEdit.Configure(FActive);
    Invalidate;
  end;
end;

function TCustomInspector.GetRowHeight: Integer;
begin
  Result := ItemHeight;
end;

function TCustomInspector.GetSelected: TInspectorEditor;
begin
  if (FRows <> nil) and (ItemIndex > -1) and (ItemIndex < FRows.Count) then
    Result := RowEditor(ItemIndex)
  else
    Result := nil;
end;

procedure TCustomInspector.SetSelected(Value: TInspectorEditor);
var
  P: TInspectorEditor;
  Changed: Boolean;
  I: Integer;
begin
  if Value = nil then
    Exit;
  { Expand the rows the row is nested under so it is shown }
  Changed := False;
  P := Value.Parent;
  while P <> nil do
  begin
    if not P.FExpanded then
    begin
      P.FExpanded := True;
      Changed := True;
    end;
    P := P.Parent;
  end;
  if Changed then
    BuildRows(FActive);
  I := FRows.IndexOf(Value);
  if I > -1 then
    ItemIndex := I;
end;

procedure TCustomInspector.SetSplitPos(Value: Integer);
begin
  if Value < 0 then
    Value := 0;
  if Value <> FSplitPos then
  begin
    FSplitPos := Value;
    Invalidate;
    UpdateControls(ItemIndex);
  end;
end;

procedure TCustomInspector.SetStyle(Value: TInspectorStyle);
begin
  if Value <> FStyle then
  begin
    FStyle := Value;
    Invalidate;
  end;
end;

{ Editor kinds }

type
  TEditorKindItem = record
    Kind: TEditorKind;
    EditorClass: TInspectorEditorClass;
    Name: string;
  end;

var
  EditorKinds: array of TEditorKindItem;

procedure RegisterEditorKind(Kind: TEditorKind;
  EditorClass: TInspectorEditorClass; const Name: string);
var
  I: Integer;
begin
  for I := 0 to High(EditorKinds) do
    if (EditorKinds[I].Kind = Kind) or SameText(EditorKinds[I].Name, Name) then
      Exit;
  I := Length(EditorKinds);
  SetLength(EditorKinds, I + 1);
  EditorKinds[I].Kind := Kind;
  EditorKinds[I].EditorClass := EditorClass;
  EditorKinds[I].Name := Name;
end;

procedure EnumEditorKinds(EnumProc: TEditorKindEnumProc; Data: Pointer);
var
  I: Integer;
begin
  for I := 0 to High(EditorKinds) do
    EnumProc(EditorKinds[I].Kind, Data);
end;

function EditorKindToClass(Kind: TEditorKind): TInspectorEditorClass;
var
  I: Integer;
begin
  for I := 0 to High(EditorKinds) do
    if EditorKinds[I].Kind = Kind then
      Exit(EditorKinds[I].EditorClass);
  Result := nil;
end;

function EditorKindToString(Kind: TEditorKind): string;
var
  I: Integer;
begin
  for I := 0 to High(EditorKinds) do
    if EditorKinds[I].Kind = Kind then
      Exit(EditorKinds[I].Name);
  Result := '';
end;

procedure GetEditorKindStrings(Strings: TStrings);
var
  I: Integer;
begin
  Strings.BeginUpdate;
  try
    Strings.Clear;
    for I := 0 to High(EditorKinds) do
      Strings.AddObject(EditorKinds[I].Name, TObject(PtrInt(EditorKinds[I].Kind)));
  finally
    Strings.EndUpdate;
  end;
end;

end.
