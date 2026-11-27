(********************************************************)
(*                                                      *)
(*  Codebot Pascal Library                              *)
(*  http://cross.codebot.org                            *)
(*  Modified March 2015                                 *)
(*                                                      *)
(********************************************************)

{ <include docs/codebot.controls.containers.txt> }
unit Codebot.Controls.Containers;

{$i ../codebot/codebot.inc}

interface

uses
  Classes, SysUtils, Graphics, Controls, Forms, ExtCtrls, LCLType, LMessages,
  Codebot.System,
  Codebot.Controls,
  Codebot.Graphics,
  Codebot.Graphics.Types;

{ TSplitter allows containers to be drag resized
  See also
  <link Overview.Codebot.Controls.Containers.TSplitter, TSplitter members> }

type
  TSplitter = class(TChangeNotifier)
  private
    FEnabled: Boolean;
    FMinSize: Integer;
    FMinRemain: Integer;
    FVisible: Boolean;
    FMargin: Integer;
    procedure SetEnabled(Value: Boolean);
    procedure SetMinSize(Value: Integer);
    procedure SetMinRemain(Value: Integer);
    procedure SetVisible(Value: Boolean);
    procedure SetMargin(Value: Integer);
  public
    { Create a new splitter }
    constructor Create;
    { Assign the object from a source }
    procedure Assign(Source: TPersistent); override;
  published
    { The control can be resized with the mouse }
    property Enabled: Boolean read FEnabled write SetEnabled default False;
    { The minimum size the control can be resized to with the mouse }
    property MinSize: Integer read FMinSize write SetMinSize default 10;
    { The minimum space remaining in the parent control }
    property MinRemain: Integer read FMinRemain write SetMinRemain default 10;
    { When visible is true child controls are arranged to not occupy the splitter area }
    property Visible: Boolean read FVisible write SetVisible default True;
    { The size of the splitter area when visible }
    property Margin: Integer read FMargin write SetMargin default 4;
  end;

{ TPanelBackground determines the kind of background }

  TPanelBackground = (
    { Solid color }
    pbColor,
    { Gradient header }
    pbToolbar,
    { Brush pattern }
    pbPattern,
    { Image with clamped edges }
    pbImage);

{ TSizingPanel holds controls, pads edges, allows mouse resizing, and paints backgrounds
  See also
  <link Overview.Codebot.Controls.Containers.TSizingPanel, TSizingPanel members> }

  TSizingPanel = class(TSurfaceCustomControl)
  private
    FBackground: TPanelBackground;
    FImage: TSurfaceBitmap;
    FBorders: TEdges;
    FPadding: TEdgeOffset;
    FShadows: TEdges;
    FSplitter: TSplitter;
    FPriorCursor: TCursor;
    FDragging: Boolean;
    procedure ImageChanged(Sender: TObject);
    procedure PaddingChanged(Sender: TObject);
    procedure SetBackground(Value: TPanelBackground);
    procedure SetBorders(Value: TEdges);
    procedure SetImage(Value: TSurfaceBitmap);
    procedure SetPadding(Value: TEdgeOffset);
    procedure SetShadows(Value: TEdges);
    procedure SplitterChanged(Sender: TObject);
    function SplitterArea: TRectI;
    procedure SetSplitter(Value: TSplitter);
    procedure SplitterSized(Size: Integer);
  protected
    procedure Draw; override;
    procedure Resize; override;
    function GetLogicalClientRect: TRect; override;
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState;
      X, Y: Integer); override;
    procedure MouseMove(Shift: TShiftState; X, Y: Integer); override;
    procedure MouseUp(Button: TMouseButton; Shift: TShiftState;
      X, Y: Integer); override;
  public
    { Create a new sizing panel }
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    { Arrange child controls in a single row using Codebot.Controls.ArrangeControls }
    procedure ArrangeControls;
  published
    { Background controls the background styling of a panel }
    property Background: TPanelBackground read FBackground write SetBackground default pbColor;
    { When background is set to pbImage this value is painted in the background and its
      edges are clamped }
    property Image: TSurfaceBitmap read FImage write SetImage;
    { Borders apply a single pixel border to an edge }
    property Borders: TEdges read FBorders write SetBorders;
    { Shadows apply a drop shadow to an edge }
    property Shadows: TEdges read FShadows write SetShadows;
    { Padding indents the placement of aligned child controls }
    property Padding: TEdgeOffset read FPadding write SetPadding;
    { Splitter allows the panel to be resized using the mouse }
    property Splitter: TSplitter read FSplitter write SetSplitter;
    property Align;
    property Anchors;
    property AutoSize;
    property BorderSpacing;
    property BidiMode;
    property BorderWidth;
    property BorderStyle;
    property ChildSizing;
    property ClientHeight;
    property ClientWidth;
    property Color;
    property Constraints;
    property DockSite;
    property DragCursor;
    property DragKind;
    property DragMode;
    property Enabled;
    property Font;
    property ParentBidiMode;
    property ParentColor;
    property ParentFont;
    property ParentShowHint;
    property PopupMenu;
    property ShowHint;
    property TabOrder;
    property TabStop;
    property UseDockManager default True;
    property Visible;
    property OnClick;
    property OnContextPopup;
    property OnDockDrop;
    property OnDockOver;
    property OnDblClick;
    property OnDragDrop;
    property OnDragOver;
    property OnDraw;
    property OnEndDock;
    property OnEndDrag;
    property OnEnter;
    property OnExit;
    property OnGetSiteInfo;
    property OnGetDockCaption;
    property OnMouseDown;
    property OnMouseEnter;
    property OnMouseLeave;
    property OnMouseMove;
    property OnMouseUp;
    property OnMouseWheel;
    property OnMouseWheelDown;
    property OnMouseWheelUp;
    property OnResize;
    property OnStartDock;
    property OnStartDrag;
    property OnUnDock;
  end;

{ TCaptionBox is a panel with a caption area along its top.

  The caption area is painted using the system caption colors. It uses the
  active caption colors while a control inside the box has the input focus
  and the inactive caption colors otherwise. Clicking the caption area gives
  the input focus to the first control inside the box, if it has one.

  When ShowClose is true a close button is shown at the right of the caption
  area, which hides the box when clicked. The close button is an icon from
  the Material Design Icons font. }

  TCaptionBox = class(TCustomControl)
  private
    FActive: Boolean;
    FCaptionHeight: Integer;
    FShowClose: Boolean;
    FCloseHot: Boolean;
    FCloseDown: Boolean;
    FOnClose: TNotifyEvent;
    function CaptionRect: TRect;
    function CloseRect: TRect;
    function CloseHit(X, Y: Integer): Boolean;
    procedure FocusChild;
    procedure SetActive(Value: Boolean);
    procedure SetCaptionHeight(Value: Integer);
    procedure SetCloseState(Hot, Down: Boolean);
    procedure SetShowClose(Value: Boolean);
  protected
    procedure AdjustClientRect(var ARect: TRect); override;
    procedure DoEnter; override;
    procedure DoExit; override;
    procedure FontChanged(Sender: TObject); override;
    procedure TextChanged; override;
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState;
      X, Y: Integer); override;
    procedure MouseMove(Shift: TShiftState; X, Y: Integer); override;
    procedure MouseUp(Button: TMouseButton; Shift: TShiftState;
      X, Y: Integer); override;
    procedure MouseLeave; override;
    procedure Paint; override;
  public
    { Create a new caption box }
    constructor Create(AOwner: TComponent); override;
    { Hide the box and invoke OnClose }
    procedure Close;
    { Active is true while a control inside the box has the input focus }
    property Active: Boolean read FActive;
  published
    { The height of the caption area }
    property CaptionHeight: Integer read FCaptionHeight write SetCaptionHeight default 28;
    { When ShowClose is true a button which hides the box is shown in the caption area }
    property ShowClose: Boolean read FShowClose write SetShowClose default False;
    { OnClose is invoked after the box is hidden by its close button }
    property OnClose: TNotifyEvent read FOnClose write FOnClose;
    property Align;
    property Anchors;
    property BorderSpacing;
    property Caption;
    property ChildSizing;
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
    property Visible;
    property OnClick;
    property OnContextPopup;
    property OnEnter;
    property OnExit;
    property OnResize;
  end;

  TCustomFolderView = class;
  TFolderBar = class;

{ TFolderItem is an item in a folder of a folder view, shown as a large image
  above its caption
  See also
  <link Overview.Codebot.Controls.Containers.TFolderItem, TFolderItem members> }

  TFolderItem = class(TCollectionItem)
  private
    FCaption: string;
    FData: Pointer;
    FEnabled: Boolean;
    FGlyph: Integer;
    FImageIndex: Integer;
    FVisible: Boolean;
    function GetDisplayRect: TRectI;
    function GetFolder: TFolderBar;
    procedure SetCaption(const Value: string);
    procedure SetEnabled(Value: Boolean);
    procedure SetGlyph(Value: Integer);
    procedure SetImageIndex(Value: Integer);
    procedure SetVisible(Value: Boolean);
  public
    { Create a new item which is enabled and visible }
    constructor Create(ACollection: TCollection); override;
    { Copy the properties of another item }
    procedure Assign(Source: TPersistent); override;
    { Invoke OnItemClick of the folder view }
    procedure Click;
    { The folder which holds the item }
    property Folder: TFolderBar read GetFolder;
    { The bounds of the item in the folder view, which are empty when its folder
      is not selected or the item is scrolled out of view }
    property DisplayRect: TRectI read GetDisplayRect;
    { Data is a value for your own use }
    property Data: Pointer read FData write FData;
  published
    { The text shown below the image }
    property Caption: string read FCaption write SetCaption;
    { When false the item is grayed and can not be clicked }
    property Enabled: Boolean read FEnabled write SetEnabled default True;
    { A character from the Material Design Icons font, such as $F0140, shown
      when there is no image for the item, or 0 for no glyph }
    property Glyph: Integer read FGlyph write SetGlyph default 0;
    { The index of an image in the ItemImages of the folder view, or -1 for no
      image }
    property ImageIndex: Integer read FImageIndex write SetImageIndex default -1;
    { When false the item is not shown }
    property Visible: Boolean read FVisible write SetVisible default True;
  end;

{ TFolderItems holds the items of a folder
  See also
  <link Overview.Codebot.Controls.Containers.TFolderItems, TFolderItems members> }

  TFolderItems = class(TCollection)
  private
    FFolder: TFolderBar;
    FView: TCustomFolderView;
    function Get(Index: Integer): TFolderItem;
    procedure Put(Index: Integer; Value: TFolderItem);
  protected
    { The folder which owns the items, so the object inspector can find them }
    function GetOwner: TPersistent; override;
    { Tell the folder view an item is added or removed }
    procedure Notify(Item: TCollectionItem; Action: TCollectionNotification); override;
    { Tell the folder view an item has changed }
    procedure Update(Item: TCollectionItem); override;
  public
    { Create the items of a folder }
    constructor Create(View: TCustomFolderView; Folder: TFolderBar);
    { Add a new item to the end }
    function Add: TFolderItem;
    { Insert a new item at an index }
    function Insert(Index: Integer): TFolderItem;
    { The items indexed by an integer }
    property Items[Index: Integer]: TFolderItem read Get write Put; default;
    { The folder which holds the items }
    property Folder: TFolderBar read FFolder;
    { The folder view which holds the folder }
    property View: TCustomFolderView read FView;
  end;

{ TFolderBar is a folder of a folder view. Its header shows a small image and
  a caption, and its items are shown below the header while it is selected.
  See also
  <link Overview.Codebot.Controls.Containers.TFolderBar, TFolderBar members> }

  TFolderBar = class(TCollectionItem)
  private
    FCaption: string;
    FData: Pointer;
    FGlyph: Integer;
    FImageIndex: Integer;
    FItems: TFolderItems;
    FSelectedIndex: Integer;
    FTopIndex: Integer;
    FVisible: Boolean;
    function GetDisplayRect: TRectI;
    function GetView: TCustomFolderView;
    procedure SetCaption(const Value: string);
    procedure SetGlyph(Value: Integer);
    procedure SetImageIndex(Value: Integer);
    procedure SetItems(Value: TFolderItems);
    procedure SetSelectedIndex(Value: Integer);
    procedure SetTopIndex(Value: Integer);
    procedure SetVisible(Value: Boolean);
  public
    { Create a new folder with no items which is visible }
    constructor Create(ACollection: TCollection); override;
    destructor Destroy; override;
    { Copy the properties and items of another folder }
    procedure Assign(Source: TPersistent); override;
    { The folder view which holds the folder }
    property View: TCustomFolderView read GetView;
    { The bounds of the header of the folder, which are empty when the folder
      is not visible }
    property DisplayRect: TRectI read GetDisplayRect;
    { The number of visible items scrolled out of the top of the folder }
    property TopIndex: Integer read FTopIndex write SetTopIndex;
    { Data is a value for your own use }
    property Data: Pointer read FData write FData;
  published
    { The text shown in the header }
    property Caption: string read FCaption write SetCaption;
    { A character from the Material Design Icons font, such as $F024B, shown
      in the header when there is no image for the folder, or 0 for no glyph }
    property Glyph: Integer read FGlyph write SetGlyph default 0;
    { The index of an image in the FolderImages of the folder view shown in
      the header, or -1 for no image }
    property ImageIndex: Integer read FImageIndex write SetImageIndex default -1;
    { The items shown while the folder is selected }
    property Items: TFolderItems read FItems write SetItems;
    { The index of an image in the FolderImages of the folder view shown in
      the header while the folder is selected, or -1 to use ImageIndex }
    property SelectedIndex: Integer read FSelectedIndex write SetSelectedIndex default -1;
    { When false the folder is not shown }
    property Visible: Boolean read FVisible write SetVisible default True;
  end;

{ TFolderBars holds the folders of a folder view
  See also
  <link Overview.Codebot.Controls.Containers.TFolderBars, TFolderBars members> }

  TFolderBars = class(TCollection)
  private
    FView: TCustomFolderView;
    function Get(Index: Integer): TFolderBar;
    procedure Put(Index: Integer; Value: TFolderBar);
  protected
    { The folder view which owns the folders, so the object inspector can find
      them }
    function GetOwner: TPersistent; override;
    { Tell the folder view a folder is added or removed }
    procedure Notify(Item: TCollectionItem; Action: TCollectionNotification); override;
    { Tell the folder view a folder has changed }
    procedure Update(Item: TCollectionItem); override;
  public
    { Create the folders of a folder view }
    constructor Create(View: TCustomFolderView);
    { Add a new folder to the end }
    function Add: TFolderBar;
    { Insert a new folder at an index }
    function Insert(Index: Integer): TFolderBar;
    { The folders indexed by an integer, or nil if the index is out of range }
    property Items[Index: Integer]: TFolderBar read Get write Put; default;
    { The folder view which holds the folders }
    property View: TCustomFolderView read FView;
  end;

{ TFolderItemEvent is invoked when an item of a folder view is clicked }

  TFolderItemEvent = procedure(Sender: TObject; Item: TFolderItem) of object;

{ TFolderScrollButton is a button which scrolls the items of a folder view }

  TFolderScrollButton = (
    { No button }
    fbNone,
    { Scroll the items up }
    fbScrollUp,
    { Scroll the items down }
    fbScrollDown);

{ TCustomFolderView shows a stack of folders in the style of the Outlook bar.
  The headers of the folders up to the selected folder are at the top and the
  headers of the folders after it are at the bottom. The items of the selected
  folder are shown between them, each as a large image above its caption.

  Clicking a header selects its folder, and the up and down arrow keys select
  the prior and next folders. Buttons at the right scroll the items when they
  do not fit, as does the mouse wheel. Folders and their items are added with
  the Folders property.
  See also
  <link Overview.Codebot.Controls.Containers.TCustomFolderView, TCustomFolderView members> }

  TCustomFolderView = class(TSurfaceCustomControl)
  private
    FActiveIndex: Integer;
    FBorderStyle: TBorderStyle;
    FFolderImages: TImageStrip;
    FFolders: TFolderBars;
    FItemImages: TImageStrip;
    FItemGlyphSize: Integer;
    FSelected: TFolderBar;
    FHotFolder: TFolderBar;
    FHotItem: TFolderItem;
    FDownItem: TFolderItem;
    FHotButton: TFolderScrollButton;
    FDownButton: TFolderScrollButton;
    FTimer: TTimer;
    FMeasure: IBitmap;
    FOnChange: TNotifyEvent;
    FOnItemClick: TFolderItemEvent;
    procedure ImagesChanged(Sender: TObject);
    procedure TimerExpired(Sender: TObject);
    function GetActiveIndex: Integer;
    procedure SetActiveIndex(Value: Integer);
    function GetButtonRect(Button: TFolderScrollButton): TRectI;
    procedure SetFolderBorderStyle(Value: TBorderStyle);
    procedure SetFolderImages(Value: TImageStrip);
    procedure SetFolders(Value: TFolderBars);
    procedure SetItemImages(Value: TImageStrip);
    procedure SetItemGlyphSize(Value: Integer);
    procedure SetSelected(Value: TFolderBar);
    procedure SetHotFolder(Value: TFolderBar);
    procedure SetHotItem(Value: TFolderItem);
    procedure SetHotButton(Value: TFolderScrollButton);
    function BorderSize: Integer;
    function InnerRect: TRectI;
    function VisibleCount: Integer;
    function NearestFolder(Folder: TFolderBar): TFolderBar;
    function MaxTopIndex(Folder: TFolderBar): Integer;
    function FolderImageSize: Integer;
    function ItemImageSize: Integer;
    function ItemBox(Item: TFolderItem; const Rect: TRectI): TRectI;
    procedure DrawPicture(Images: TImageStrip; Index, Glyph, X, Y, Size: Integer;
      Color: TColorB; State: TDrawState);
    procedure Scroll(Button: TFolderScrollButton);
    procedure Modified;
    procedure CMDesignHitTest(var Message: TCMDesignHitTest); message CM_DESIGNHITTEST;
    procedure WMGetDlgCode(var Message: TLMNoParams); message LM_GETDLGCODE;
  protected
    { Invoked by the folders when a folder or item is added, removed, or
      changed }
    procedure FoldersChanged; virtual;
    { Invoked by the folders before a folder or item is removed }
    procedure FolderRemoving(Item: TCollectionItem); virtual;
    { Invoke OnChange }
    procedure DoChange; virtual;
    { Invoke OnItemClick }
    procedure DoItemClick(Item: TFolderItem); virtual;
    { Return the bounds of the header of a folder, which are empty when the
      folder is not visible }
    function FolderRect(Folder: TFolderBar): TRectI;
    { Return the bounds of an item, which are empty when its folder is not
      selected or the item is scrolled out of view }
    function ItemRect(Item: TFolderItem): TRectI;
    { Return the area between the headers where the items of the selected
      folder are shown }
    function ItemArea: TRectI;
    { Return the button at a point or fbNone }
    function ButtonFromPoint(X, Y: Integer): TFolderScrollButton;
    procedure DoEnter; override;
    procedure DoExit; override;
    function DoMouseWheel(Shift: TShiftState; WheelDelta: Integer; MousePos: TPoint): Boolean; override;
    procedure EnabledChanged; override;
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
    procedure Resize; override;
    { Draw the headers, the items of the selected folder, the scroll buttons,
      and the border }
    procedure Draw; override;
    { The index of the selected folder, or -1 for no folder }
    property ActiveIndex: Integer read GetActiveIndex write SetActiveIndex default -1;
    { When bsSingle a line is drawn around the control }
    property BorderStyle: TBorderStyle read FBorderStyle write SetFolderBorderStyle default bsSingle;
    { The bounds of a scroll button, which are empty when the button is not
      shown }
    property ButtonRect[Button: TFolderScrollButton]: TRectI read GetButtonRect;
    { An image strip of small images shown in the headers of the folders }
    property FolderImages: TImageStrip read FFolderImages write SetFolderImages;
    { The folders and their items }
    property Folders: TFolderBars read FFolders write SetFolders;
    { An image strip of large images shown in the items }
    property ItemImages: TImageStrip read FItemImages write SetItemImages;
    { The size of the glyphs of the items when there are no item images }
    property ItemGlyphSize: Integer read FItemGlyphSize write SetItemGlyphSize default 32;
    { OnChange is invoked when the selected folder changes }
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
    { OnItemClick is invoked when an item is clicked }
    property OnItemClick: TFolderItemEvent read FOnItemClick write FOnItemClick;
  public
    { Create a new folder view with no folders }
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    { Return the folder whose header is at a point or nil }
    function FolderFromPoint(X, Y: Integer): TFolderBar;
    { Return the item at a point or nil }
    function ItemFromPoint(X, Y: Integer): TFolderItem;
    { Select the next visible folder }
    procedure NextFolder;
    { Select the prior visible folder }
    procedure PriorFolder;
    { The height of the header of a folder, which follows the font and the
      size of the folder images }
    function FolderHeight: Integer;
    { The height of an item, which follows the font and the size of the item
      images }
    function ItemHeight: Integer;
    { The folder whose items are shown, or nil for no folder. Only a visible
      folder can be selected. }
    property Selected: TFolderBar read FSelected write SetSelected;
  end;

{ TFolderView publishes the properties of TCustomFolderView }

  TFolderView = class(TCustomFolderView)
  published
    property ActiveIndex;
    property BorderStyle;
    property FolderImages;
    property Folders;
    property ItemGlyphSize;
    property ItemImages;
    property OnChange;
    property OnItemClick;
    property Align;
    property Anchors;
    property BorderSpacing;
    property Color;
    property Constraints;
    property DragCursor;
    property DragMode;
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
    property OnDblClick;
    property OnDragDrop;
    property OnDragOver;
    property OnEndDrag;
    property OnEnter;
    property OnExit;
    property OnMouseDown;
    property OnMouseMove;
    property OnMouseUp;
    property OnResize;
    property OnStartDrag;
  end;

implementation

{ TSplitter }

constructor TSplitter.Create;
begin
  inherited Create;
  FVisible := True;
  FMinSize := 10;
  FMinRemain := 10;
  FMargin:= 4;
end;

procedure TSplitter.Assign(Source: TPersistent);
var
  S: TSplitter;
begin
  if Source is TSplitter then
  begin
    S := Source as TSplitter;
    FEnabled := S.Enabled;
    FMinSize := S.MinSize;
    FMinRemain := S.MinRemain;
    FVisible := S.Visible;
    FMargin := S.Margin;
    Change;
  end
  else
    inherited Assign(Source);
end;

procedure TSplitter.SetEnabled(Value: Boolean);
begin
  if FEnabled = Value then Exit;
  FEnabled := Value;
  Change;
end;

procedure TSplitter.SetMinRemain(Value: Integer);
begin
  if Value < 10 then
    Value := 10;
  if FMinRemain = Value then Exit;
  FMinRemain := Value;
  Change;
end;

procedure TSplitter.SetMinSize(Value: Integer);
begin
  if Value < 10 then
    Value := 10;
  if FMinSize = Value then Exit;
  FMinSize := Value;
  Change;
end;

procedure TSplitter.SetVisible(Value: Boolean);
begin
  if FVisible = Value then Exit;
  FVisible := Value;
  Change;
end;

procedure TSplitter.SetMargin(Value: Integer);
begin
  if Value < 0 then
    Value := 0;
  if FMargin = Value then Exit;
  FMargin := Value;
  Change;
end;

{ TSizingPanel }

constructor TSizingPanel.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FImage := TSurfaceBitmap.Create;
  FImage.OnChange := ImageChanged;
  FPadding := TEdgeOffset.Create;
  FPadding.OnChange.Add(PaddingChanged);
  FSplitter := TSplitter.Create;
  FSplitter.OnChange.Add(SplitterChanged);
  ControlStyle := ControlStyle + [csAcceptsControls];
  Color := clBtnFace;
  Width := 160;
  Height := 160;
end;

destructor TSizingPanel.Destroy;
begin
  { The inherited destructor can still resize and realign the panel, so the
    fields are set to nil when freed }
  FreeAndNil(FSplitter);
  FreeAndNil(FPadding);
  FreeAndNil(FImage);
  inherited Destroy;
end;

procedure TSizingPanel.ArrangeControls;
begin
  Codebot.Controls.ArrangeControls(Self, ClientRect, Padding.Left);
end;

procedure TSizingPanel.SplitterSized(Size: Integer);
begin
  if Parent = nil then
    Exit;
  if FSplitter.Enabled then
  case Align of
    alTop, alBottom:
    begin
      if Parent.ClientHeight - Size < FSplitter.MinRemain then
        Size := Parent.ClientHeight - FSplitter.MinRemain;
      if Size < FSplitter.MinSize then
        Size := FSplitter.MinSize;
      Height := Size;
    end;
    alLeft, alRight:
    begin
      if Parent.ClientWidth - Size < FSplitter.MinRemain then
        Size := Parent.ClientWidth - FSplitter.MinRemain;
      if Size < FSplitter.MinSize then
        Size := FSplitter.MinSize;
      Width := Size;
    end;
  end;
end;

procedure TSizingPanel.SplitterChanged(Sender: TObject);
begin
  if FSplitter.Enabled then
  case Align of
    alTop, alBottom: SplitterSized(Height);
    alLeft, alRight: SplitterSized(Width);
  end;
end;

procedure TSizingPanel.PaddingChanged(Sender: TObject);
begin
  ReAlign;
  Invalidate;
end;

procedure TSizingPanel.ImageChanged(Sender: TObject);
begin
  if FBackground = pbImage then
    Invalidate;
end;

procedure TSizingPanel.SetBackground(Value: TPanelBackground);
begin
  if FBackground = Value then Exit;
  FBackground := Value;
  Invalidate;
end;

procedure TSizingPanel.SetBorders(Value: TEdges);
begin
  if FBorders = Value then Exit;
  FBorders := Value;
  ReAlign;
  Invalidate;
end;

procedure TSizingPanel.SetImage(Value: TSurfaceBitmap);
begin
  if FImage = Value then Exit;
  FImage.Assign(Value);
end;

procedure TSizingPanel.SetPadding(Value: TEdgeOffset);
begin
  if FPadding = Value then Exit;
  FPadding.Assign(Value);
end;

procedure TSizingPanel.SetShadows(Value: TEdges);
begin
  if FShadows = Value then Exit;
  FShadows := Value;
  Invalidate;
end;

procedure TSizingPanel.Resize;
begin
  inherited Resize;
  { Resize can be called by the inherited constructor before the splitter
    is created, or by the inherited destructor after it is freed }
  if FSplitter = nil then
    Exit;
  if FSplitter.Enabled then
  case Align of
    alTop, alBottom: SplitterSized(Height);
    alLeft, alRight: SplitterSized(Width);
  end;
end;

procedure TSizingPanel.Draw;
const
  Pad = 1;
var
  R: TRectI;
  A, B: TRectI;
begin
  R := ClientRect;
  if (FBackground = pbImage) and (not FImage.Empty) then
  begin
    Surface.FillRect(NewBrush(CurrentColor), R);
    FImage.Draw(Surface, 0, 0);
    if FImage.Width < R.Width then
    begin
      A := FImage.ClientRect;
      A.X := A.Width - 1;
      A.Width := 1;
      B := R;
      B.X := FImage.Width;
      B.Height := FImage.Height;
      FImage.Draw(Surface, A, B);
    end;
    if FImage.Height < R.Height then
    begin
      A := FImage.ClientRect;
      A.Y := A.Height - 1;
      A.Height := 1;
      B := R;
      B.Y := FImage.Height;
      B.Width := FImage.Width;
      FImage.Draw(Surface, A, B);
    end;
    if (FImage.Width < R.Width) or (FImage.Height < R.Height) then
    begin
      A := FImage.ClientRect;
      A.X := A.Width - 1;
      A.Y := A.Height - 1;
      A.Width := 1;
      A.Height := 1;
      B := R;
      B.Left := FImage.Width;
      B.Top := FImage.Height;
      FImage.Draw(Surface, A, B);
    end;
  end
  else if FBackground = pbToolbar then
  begin
    Surface.FillRect(NewBrush(CurrentColor), R);
    Theme.DrawHeader(Height);
  end
  else if FBackground = pbPattern then
    Surface.FillRect(Brushes.Transparent, R)
  else
    Surface.FillRect(NewBrush(CurrentColor), R);
  inherited Draw;
  R.Inflate(Pad, Pad);
  if BorderStyle = bsNone then
  begin
    if edLeft in FBorders then
      R.Left := R.Left + Pad;
    if edTop in FBorders then
      R.Top := R.Top + Pad;
    if edRight in FBorders then
      R.Right := R.Right - Pad;
    if edBottom in FBorders then
      R.Bottom := R.Bottom - Pad;
    Surface.StrokeRect(NewPen(CurrentColor.Darken(0.2)), R);
  end;
  R.Inflate(-Pad, -Pad);
  if edLeft in FShadows then
    DrawShadow(Surface, R, drLeft);
  if edTop in FShadows then
    DrawShadow(Surface, R, drUp);
  if edRight in FShadows then
    DrawShadow(Surface, R, drRight);
  if edBottom in FShadows then
    DrawShadow(Surface, R, drDown);
end;

procedure TSizingPanel.SetSplitter(Value: TSplitter);
begin
  if FSplitter = Value then Exit;
  FSplitter.Assign(Value);
end;

function TSizingPanel.SplitterArea: TRectI;
var
  R: TRectI;
begin
  R := ClientRect;
  if FSplitter.Enabled then
  case Align of
    alTop: R.Top := R.Bottom - FSplitter.Margin;
    alBottom: R.Bottom := R.Top + FSplitter.Margin;
    alLeft: R.Left := R.Right - FSplitter.Margin;
    alRight: R.Right := R.Left + FSplitter.Margin;
  end
  else
  begin
    R.Width := 0;
    R.Height := 0;
  end;
  Result := R;
end;

function TSizingPanel.GetLogicalClientRect: TRect;
var
  R: TRectI;
  M: Integer;
begin
  R := ClientRect;
  { The client rect is used while aligning, which can happen before the
    splitter and padding are created or after they are freed }
  if (FSplitter = nil) or (FPadding = nil) then
    Exit(R);
  M := FSplitter.Margin;
  if not FSplitter.Visible then
    M := 0;
  if FSplitter.Enabled then
  case Align of
    alTop: R.Bottom := R.Bottom - M;
    alBottom: R.Top := R.Top + M;
    alLeft: R.Right := R.Right - M;
    alRight: R.Left := R.Left + M;
  end;
  if FPadding.Left > R.X then
    R.X := FPadding.Left;
  if FPadding.Top > R.Y then
    R.Y := FPadding.Top;
  if R.Right > ClientWidth - FPadding.Right then
    R.Right := ClientWidth - FPadding.Right;
  if R.Bottom > ClientHeight - FPadding.Bottom then
    R.Bottom := ClientHeight - FPadding.Bottom;
  if BorderStyle = bsNone then
  begin
    if (R.Left = 0) and (edLeft in FBorders) then
      R.Left := 1;
    if (R.Top = 0) and (edTop in FBorders) then
      R.Top := 1;
    if (R.Right = Width) and (edRight in FBorders) then
      R.Right := R.Right - 1;
    if (R.Bottom = Height) and (edBottom in FBorders) then
      R.Bottom := R.Bottom - 1;
  end;
  Result := R;
end;

procedure TSizingPanel.MouseDown(Button: TMouseButton; Shift: TShiftState;
  X, Y: Integer);
var
  R: TRectI;
begin
  inherited MouseDown(Button, Shift, X, Y);
  if Button = mbLeft then
  begin
    R := SplitterArea;
    FDragging := R.Contains(X, Y);
  end;
end;

procedure TSizingPanel.MouseMove(Shift: TShiftState; X, Y: Integer);
var
  R: TRectI;
begin
  inherited MouseMove(Shift, X, Y);
  R := SplitterArea;
  if (Cursor <> crHSplit) and (Cursor <> crVSplit) then
    FPriorCursor := Cursor;
  if R.Contains(X, Y) then
    if Align in [alLeft, alRight] then
      Cursor := crHSplit
    else
      Cursor := crVSplit
  else
    Cursor := FPriorCursor;
  if FDragging and FSplitter.Enabled  then
  begin
    case Align of
      alRight: X := ClientWidth - X;
      alBottom: Y := ClientHeight - Y;
    end;
    case Align of
      alTop, alBottom: SplitterSized(Y);
      alLeft, alRight: SplitterSized(X);
    end;
  end;
end;

procedure TSizingPanel.MouseUp(Button: TMouseButton; Shift: TShiftState; X,
  Y: Integer);
begin
  inherited MouseUp(Button, Shift, X, Y);
  if Button = mbLeft then
    FDragging := False;
end;

{ TCaptionBox }

{ The close icon is close $F0156 from the Material Design Icons font encoded
  as utf8 }

const
  CloseFont = 'Material Design Icons';
  CloseGlyph = #$F3#$B0#$85#$96;
  CaptionMargin = 8;

constructor TCaptionBox.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  ControlStyle := ControlStyle + [csAcceptsControls];
  FCaptionHeight := 28;
  Width := 200;
  Height := 150;
end;

procedure TCaptionBox.Close;
begin
  Hide;
  if Assigned(FOnClose) then
    FOnClose(Self);
end;

function TCaptionBox.CaptionRect: TRect;
begin
  Result := ClientRect;
  Result.Bottom := Result.Top + FCaptionHeight;
end;

function TCaptionBox.CloseRect: TRect;
begin
  Result := CaptionRect;
  Result.Left := Result.Right - FCaptionHeight;
end;

function TCaptionBox.CloseHit(X, Y: Integer): Boolean;
var
  R: TRect;
begin
  R := CloseRect;
  Result := FShowClose and (X >= R.Left) and (X < R.Right) and (Y >= R.Top) and
    (Y < R.Bottom);
end;

{ Child controls are placed below the caption area and inside the border }

procedure TCaptionBox.AdjustClientRect(var ARect: TRect);
begin
  inherited AdjustClientRect(ARect);
  Inc(ARect.Top, FCaptionHeight);
  Inc(ARect.Left);
  Dec(ARect.Right);
  Dec(ARect.Bottom);
end;

{ DoEnter and DoExit are called when the input focus moves into or out of the
  box, including when it moves to or from a control inside the box }

procedure TCaptionBox.DoEnter;
begin
  inherited DoEnter;
  SetActive(True);
end;

procedure TCaptionBox.DoExit;
begin
  inherited DoExit;
  SetActive(False);
end;

procedure TCaptionBox.FontChanged(Sender: TObject);
begin
  inherited FontChanged(Sender);
  Invalidate;
end;

procedure TCaptionBox.TextChanged;
begin
  inherited TextChanged;
  Invalidate;
end;

{ The focus is given to the first control in tab order which can take it }

procedure TCaptionBox.FocusChild;
var
  List: TFPList;
  Control: TWinControl;
  I: Integer;
begin
  List := TFPList.Create;
  try
    GetTabOrderList(List);
    for I := 0 to List.Count - 1 do
    begin
      Control := TWinControl(List[I]);
      if Control.CanFocus then
      begin
        Control.SetFocus;
        Break;
      end;
    end;
  finally
    List.Free;
  end;
end;

procedure TCaptionBox.MouseDown(Button: TMouseButton; Shift: TShiftState;
  X, Y: Integer);
begin
  if Button = mbLeft then
    if CloseHit(X, Y) then
      SetCloseState(True, True)
    else if (Y < FCaptionHeight) and (not FActive) then
      FocusChild;
  inherited MouseDown(Button, Shift, X, Y);
end;

procedure TCaptionBox.MouseMove(Shift: TShiftState; X, Y: Integer);
begin
  SetCloseState(CloseHit(X, Y), FCloseDown);
  inherited MouseMove(Shift, X, Y);
end;

procedure TCaptionBox.MouseUp(Button: TMouseButton; Shift: TShiftState;
  X, Y: Integer);
var
  Clicked: Boolean;
begin
  if Button = mbLeft then
  begin
    Clicked := FCloseDown and CloseHit(X, Y);
    SetCloseState(FCloseHot, False);
    if Clicked then
      Close;
  end;
  inherited MouseUp(Button, Shift, X, Y);
end;

procedure TCaptionBox.MouseLeave;
begin
  SetCloseState(False, FCloseDown);
  inherited MouseLeave;
end;

{ MixColors returns color A blended with an amount of color B from 0 to 255 }

function MixColors(A, B: TColor; Amount: Integer): TColor;
begin
  A := ColorToRGB(A);
  B := ColorToRGB(B);
  Result := RGBToColor(
    (Red(A) * (255 - Amount) + Red(B) * Amount) div 255,
    (Green(A) * (255 - Amount) + Green(B) * Amount) div 255,
    (Blue(A) * (255 - Amount) + Blue(B) * Amount) div 255);
end;

procedure TCaptionBox.Paint;
var
  Body, Back, Fore: TColor;
  Style: TTextStyle;
  R: TRect;
begin
  Body := GetRGBColorResolvingParent;
  if FActive then
  begin
    Back := clActiveCaption;
    Fore := clCaptionText;
  end
  else
  begin
    Back := clInactiveCaption;
    Fore := clInactiveCaptionText;
  end;
  { Some themes use the color of a window for a caption, most often for an
    inactive one. The caption area would then not be seen, so in that case
    its color is shifted towards the color of its text. }
  if ColorToRGB(Back) = Body then
    Back := MixColors(Back, Fore, 48);
  { The body and a border in the caption color }
  R := ClientRect;
  Canvas.Brush.Style := bsSolid;
  Canvas.Brush.Color := Body;
  Canvas.Pen.Style := psSolid;
  Canvas.Pen.Color := Back;
  Canvas.Rectangle(R);
  { The caption area }
  R := CaptionRect;
  Canvas.Brush.Color := Back;
  Canvas.FillRect(R);
  Style := Canvas.TextStyle;
  Style.SingleLine := True;
  Style.Clipping := True;
  Style.Layout := tlCenter;
  Canvas.Font := Font;
  Canvas.Font.Color := Fore;
  Canvas.Brush.Style := bsClear;
  Inc(R.Left, CaptionMargin);
  if FShowClose then
    R.Right := CloseRect.Left
  else
    Dec(R.Right, CaptionMargin);
  Style.Alignment := taLeftJustify;
  Style.EndEllipsis := True;
  Canvas.TextRect(R, R.Left, R.Top, Caption, Style);
  if not FShowClose then
    Exit;
  { The close button swaps the caption colors while it is pressed and is
    framed while the mouse is over it }
  R := CloseRect;
  Inc(R.Left, 3);
  Inc(R.Top, 3);
  Dec(R.Right, 3);
  Dec(R.Bottom, 3);
  if FCloseHot and FCloseDown then
  begin
    Canvas.Brush.Style := bsSolid;
    Canvas.Brush.Color := Fore;
    Canvas.FillRect(R);
    Canvas.Font.Color := Back;
  end
  else if FCloseHot then
  begin
    Canvas.Pen.Color := Fore;
    Canvas.Brush.Style := bsClear;
    Canvas.Rectangle(R);
  end;
  Canvas.Brush.Style := bsClear;
  Canvas.Font.Name := CloseFont;
  Canvas.Font.Style := [];
  Canvas.Font.Height := -((R.Bottom - R.Top) * 3 div 4);
  Style.Alignment := taCenter;
  Style.EndEllipsis := False;
  Canvas.TextRect(R, R.Left, R.Top, CloseGlyph, Style);
end;

procedure TCaptionBox.SetActive(Value: Boolean);
begin
  if Value = FActive then
    Exit;
  FActive := Value;
  Invalidate;
end;

procedure TCaptionBox.SetCaptionHeight(Value: Integer);
begin
  if Value < 8 then
    Value := 8;
  if Value = FCaptionHeight then
    Exit;
  FCaptionHeight := Value;
  { Aligned child controls are arranged again below the resized caption area }
  DoAdjustClientRectChange;
  ReAlign;
  Invalidate;
end;

procedure TCaptionBox.SetCloseState(Hot, Down: Boolean);
begin
  if (Hot = FCloseHot) and (Down = FCloseDown) then
    Exit;
  FCloseHot := Hot;
  FCloseDown := Down;
  Invalidate;
end;

procedure TCaptionBox.SetShowClose(Value: Boolean);
begin
  if Value = FShowClose then
    Exit;
  FShowClose := Value;
  Invalidate;
end;

{ TFolderItem }

constructor TFolderItem.Create(ACollection: TCollection);
begin
  inherited Create(ACollection);
  FEnabled := True;
  FVisible := True;
  FImageIndex := -1;
end;

procedure TFolderItem.Assign(Source: TPersistent);
var
  Item: TFolderItem;
begin
  if Source is TFolderItem then
  begin
    Item := TFolderItem(Source);
    FCaption := Item.Caption;
    FEnabled := Item.Enabled;
    FGlyph := Item.Glyph;
    FImageIndex := Item.ImageIndex;
    FVisible := Item.Visible;
    Changed(False);
  end
  else
    inherited Assign(Source);
end;

procedure TFolderItem.Click;
begin
  if (Collection is TFolderItems) and (TFolderItems(Collection).View <> nil) then
    TFolderItems(Collection).View.DoItemClick(Self);
end;

function TFolderItem.GetFolder: TFolderBar;
begin
  if Collection is TFolderItems then
    Result := TFolderItems(Collection).Folder
  else
    Result := nil;
end;

function TFolderItem.GetDisplayRect: TRectI;
begin
  if (Collection is TFolderItems) and (TFolderItems(Collection).View <> nil) then
    Result := TFolderItems(Collection).View.ItemRect(Self)
  else
    Result := TRectI.Create(0, 0, 0, 0);
end;

procedure TFolderItem.SetCaption(const Value: string);
begin
  if FCaption = Value then Exit;
  FCaption := Value;
  Changed(False);
end;

procedure TFolderItem.SetEnabled(Value: Boolean);
begin
  if FEnabled = Value then Exit;
  FEnabled := Value;
  Changed(False);
end;

procedure TFolderItem.SetGlyph(Value: Integer);
begin
  if Value < 0 then
    Value := 0;
  if FGlyph = Value then Exit;
  FGlyph := Value;
  Changed(False);
end;

procedure TFolderItem.SetImageIndex(Value: Integer);
begin
  if Value < 0 then
    Value := -1;
  if FImageIndex = Value then Exit;
  FImageIndex := Value;
  Changed(False);
end;

procedure TFolderItem.SetVisible(Value: Boolean);
begin
  if FVisible = Value then Exit;
  FVisible := Value;
  Changed(False);
end;

{ TFolderItems }

constructor TFolderItems.Create(View: TCustomFolderView; Folder: TFolderBar);
begin
  inherited Create(TFolderItem);
  FView := View;
  FFolder := Folder;
end;

function TFolderItems.Add: TFolderItem;
begin
  Result := TFolderItem(inherited Add);
end;

function TFolderItems.Insert(Index: Integer): TFolderItem;
begin
  Result := TFolderItem(inherited Insert(Index));
end;

function TFolderItems.GetOwner: TPersistent;
begin
  Result := FFolder;
end;

procedure TFolderItems.Notify(Item: TCollectionItem; Action: TCollectionNotification);
begin
  inherited Notify(Item, Action);
  if (FView <> nil) and (Action in [cnExtracting, cnDeleting]) then
    FView.FolderRemoving(Item);
end;

procedure TFolderItems.Update(Item: TCollectionItem);
begin
  inherited Update(Item);
  if FView <> nil then
    FView.FoldersChanged;
end;

function TFolderItems.Get(Index: Integer): TFolderItem;
begin
  Result := TFolderItem(GetItem(Index));
end;

procedure TFolderItems.Put(Index: Integer; Value: TFolderItem);
begin
  SetItem(Index, Value);
end;

{ TFolderBar }

constructor TFolderBar.Create(ACollection: TCollection);
var
  V: TCustomFolderView;
begin
  { The items are created before the folder is added to the collection, as
    adding it tells the folder view, which looks at the items }
  V := nil;
  if ACollection is TFolderBars then
    V := TFolderBars(ACollection).View;
  FItems := TFolderItems.Create(V, Self);
  FVisible := True;
  FImageIndex := -1;
  FSelectedIndex := -1;
  inherited Create(ACollection);
end;

destructor TFolderBar.Destroy;
begin
  { The folder is removed from its collection before its items are freed, so
    the folder view does not look at the items while they are freed }
  Collection := nil;
  FreeAndNil(FItems);
  inherited Destroy;
end;

procedure TFolderBar.Assign(Source: TPersistent);
var
  Folder: TFolderBar;
begin
  if Source is TFolderBar then
  begin
    Folder := TFolderBar(Source);
    FCaption := Folder.Caption;
    FGlyph := Folder.Glyph;
    FImageIndex := Folder.ImageIndex;
    FSelectedIndex := Folder.SelectedIndex;
    FVisible := Folder.Visible;
    FItems.Assign(Folder.Items);
    Changed(False);
  end
  else
    inherited Assign(Source);
end;

function TFolderBar.GetView: TCustomFolderView;
begin
  if Collection is TFolderBars then
    Result := TFolderBars(Collection).View
  else
    Result := nil;
end;

function TFolderBar.GetDisplayRect: TRectI;
begin
  if View <> nil then
    Result := View.FolderRect(Self)
  else
    Result := TRectI.Create(0, 0, 0, 0);
end;

procedure TFolderBar.SetCaption(const Value: string);
begin
  if FCaption = Value then Exit;
  FCaption := Value;
  Changed(False);
end;

procedure TFolderBar.SetGlyph(Value: Integer);
begin
  if Value < 0 then
    Value := 0;
  if FGlyph = Value then Exit;
  FGlyph := Value;
  Changed(False);
end;

procedure TFolderBar.SetImageIndex(Value: Integer);
begin
  if Value < 0 then
    Value := -1;
  if FImageIndex = Value then Exit;
  FImageIndex := Value;
  Changed(False);
end;

procedure TFolderBar.SetItems(Value: TFolderItems);
begin
  if FItems = Value then Exit;
  FItems.Assign(Value);
end;

procedure TFolderBar.SetSelectedIndex(Value: Integer);
begin
  if Value < 0 then
    Value := -1;
  if FSelectedIndex = Value then Exit;
  FSelectedIndex := Value;
  Changed(False);
end;

procedure TFolderBar.SetTopIndex(Value: Integer);
var
  V: TCustomFolderView;
begin
  { The top index stops once the last item fits. It is not stored, so it does
    not tell the collection it has changed. }
  V := View;
  if (V <> nil) and not (csLoading in V.ComponentState) then
  begin
    if Value > V.MaxTopIndex(Self) then
      Value := V.MaxTopIndex(Self);
  end;
  if Value < 0 then
    Value := 0;
  if FTopIndex = Value then Exit;
  FTopIndex := Value;
  if V <> nil then
    V.Invalidate;
end;

procedure TFolderBar.SetVisible(Value: Boolean);
begin
  if FVisible = Value then Exit;
  FVisible := Value;
  Changed(False);
end;

{ TFolderBars }

constructor TFolderBars.Create(View: TCustomFolderView);
begin
  inherited Create(TFolderBar);
  FView := View;
end;

function TFolderBars.Add: TFolderBar;
begin
  Result := TFolderBar(inherited Add);
end;

function TFolderBars.Insert(Index: Integer): TFolderBar;
begin
  Result := TFolderBar(inherited Insert(Index));
end;

function TFolderBars.GetOwner: TPersistent;
begin
  Result := FView;
end;

procedure TFolderBars.Notify(Item: TCollectionItem; Action: TCollectionNotification);
begin
  inherited Notify(Item, Action);
  if (FView <> nil) and (Action in [cnExtracting, cnDeleting]) then
    FView.FolderRemoving(Item);
end;

procedure TFolderBars.Update(Item: TCollectionItem);
begin
  inherited Update(Item);
  if FView <> nil then
    FView.FoldersChanged;
end;

function TFolderBars.Get(Index: Integer): TFolderBar;
begin
  if (Index > -1) and (Index < Count) then
    Result := TFolderBar(GetItem(Index))
  else
    Result := nil;
end;

procedure TFolderBars.Put(Index: Integer; Value: TFolderBar);
begin
  SetItem(Index, Value);
end;

{ TCustomFolderView }

const
  { The glyphs are chevron down $F0140, chevron right $F0142, and chevron up
    $F0143 from the Material Design Icons font encoded as utf8 }
  FolderGlyphFont = 'Material Design Icons';
  FolderGlyphDown = #$F3#$B0#$85#$80;
  FolderGlyphRight = #$F3#$B0#$85#$82;
  FolderGlyphUp = #$F3#$B0#$85#$83;
  { The space on each side of the contents of a header }
  FolderPadding = 8;
  { The space between an image and the text beside or below it }
  FolderImageGap = 4;
  { The space above and below the contents of an item, and on each side of
    its highlight }
  ItemPadding = 6;
  { The space between the highlight of an item and the edges of the items }
  ItemMargin = 4;
  { The color blended evenly with the color of the control behind the headers,
    the same as the header of a pane control }
  FolderTint = TColor($B3DEF5);

constructor TCustomFolderView.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  ControlStyle := ControlStyle + [csClickEvents, csOpaque];
  FFolders := TFolderBars.Create(Self);
  FActiveIndex := -1;
  FBorderStyle := bsSingle;
  FItemGlyphSize := 32;
  Color := clWindow;
  TabStop := True;
  Width := 150;
  Height := 250;
end;

destructor TCustomFolderView.Destroy;
begin
  FolderImages := nil;
  ItemImages := nil;
  FSelected := nil;
  FHotFolder := nil;
  FHotItem := nil;
  FDownItem := nil;
  { The folders tell the folder view as they are freed, which it ignores once
    the field is nil }
  FreeAndNil(FFolders);
  inherited Destroy;
end;

procedure TCustomFolderView.Modified;
var
  Form: TCustomForm;
begin
  if not (csDesigning in ComponentState) then
    Exit;
  Form := GetParentForm(Self);
  if (Form <> nil) and (Form.Designer <> nil) then
    Form.Designer.Modified;
end;

function TCustomFolderView.BorderSize: Integer;
begin
  if FBorderStyle = bsSingle then
    Result := 1
  else
    Result := 0;
end;

{ The client area inside the border }

function TCustomFolderView.InnerRect: TRectI;
begin
  Result := ClientRect;
  Result.Inflate(-BorderSize, -BorderSize);
end;

function TCustomFolderView.VisibleCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FFolders.Count - 1 do
    if FFolders[I].Visible then
      Inc(Result);
end;

{ The size of the images in the headers, which is the size of the folder
  images, or a little taller than the text when there are no folder images
  and a folder has a glyph, or 0 for no images }

function TCustomFolderView.FolderImageSize: Integer;
var
  I: Integer;
begin
  Result := 0;
  if FFolderImages <> nil then
    Exit(FFolderImages.Size);
  for I := 0 to FFolders.Count - 1 do
    if FFolders[I].Visible and (FFolders[I].Glyph > 0) then
      Exit(TextHeight + 4);
end;

{ The size of the images in the items, which is the size of the item images,
  or ItemGlyphSize when there are no item images and an item has a glyph, or
  0 for no images. It is the same for every folder so the items do not change
  height when another folder is selected. }

function TCustomFolderView.ItemImageSize: Integer;
var
  Items: TFolderItems;
  I, J: Integer;
begin
  Result := 0;
  if FItemImages <> nil then
    Exit(FItemImages.Size);
  for I := 0 to FFolders.Count - 1 do
  begin
    Items := FFolders[I].Items;
    if Items = nil then
      Continue;
    for J := 0 to Items.Count - 1 do
      if Items[J].Glyph > 0 then
        Exit(FItemGlyphSize);
  end;
end;

function TCustomFolderView.FolderHeight: Integer;
begin
  Result := TextHeight + 12;
  if FolderImageSize + 10 > Result then
    Result := FolderImageSize + 10;
end;

function TCustomFolderView.ItemHeight: Integer;
var
  S: Integer;
begin
  { Room is left for two lines of caption }
  Result := ItemPadding * 2 + TextHeight * 2;
  S := ItemImageSize;
  if S > 0 then
    Inc(Result, S + FolderImageGap);
end;

{ The visible folder after a folder, or before it if there is none after it,
  or nil if no other folder is visible }

function TCustomFolderView.NearestFolder(Folder: TFolderBar): TFolderBar;
var
  I: Integer;
begin
  Result := nil;
  if (FFolders = nil) or (Folder = nil) or (Folder.Collection <> FFolders) then
    Exit;
  for I := Folder.Index + 1 to FFolders.Count - 1 do
    if FFolders[I].Visible then
      Exit(FFolders[I]);
  for I := Folder.Index - 1 downto 0 do
    if FFolders[I].Visible then
      Exit(FFolders[I]);
end;

{ The largest top index which still fills the item area, which is the same
  height whichever folder is selected }

function TCustomFolderView.MaxTopIndex(Folder: TFolderBar): Integer;
var
  Count, Page, I: Integer;
begin
  Result := 0;
  if (FFolders = nil) or (Folder = nil) or (Folder.Items = nil) then
    Exit;
  Count := 0;
  for I := 0 to Folder.Items.Count - 1 do
    if Folder.Items[I].Visible then
      Inc(Count);
  Page := (InnerRect.Height - VisibleCount * FolderHeight) div ItemHeight;
  if Page < 1 then
    Page := 1;
  Result := Count - Page;
  if Result < 0 then
    Result := 0;
end;

procedure TCustomFolderView.FoldersChanged;
begin
  if (FFolders = nil) or (csLoading in ComponentState) or
    (csDestroying in ComponentState) then
    Exit;
  { A folder which is hidden can not stay selected }
  if (FSelected <> nil) and (not FSelected.Visible) then
  begin
    FSelected := NearestFolder(FSelected);
    FHotItem := nil;
    FDownItem := nil;
    Modified;
    DoChange;
  end;
  if FSelected <> nil then
    FSelected.TopIndex := FSelected.TopIndex;
  Invalidate;
end;

procedure TCustomFolderView.FolderRemoving(Item: TCollectionItem);
begin
  if Item = FHotItem then
    FHotItem := nil;
  if Item = FDownItem then
    FDownItem := nil;
  if Item = FHotFolder then
    FHotFolder := nil;
  if (FHotItem <> nil) and (FHotItem.Folder = Item) then
    FHotItem := nil;
  if (FDownItem <> nil) and (FDownItem.Folder = Item) then
    FDownItem := nil;
  if Item <> FSelected then
    Exit;
  { A selected folder which is removed passes the selection to the nearest
    visible folder }
  if (FFolders = nil) or (csDestroying in ComponentState) then
  begin
    FSelected := nil;
    Exit;
  end;
  FSelected := NearestFolder(FSelected);
  if not (csLoading in ComponentState) then
  begin
    Modified;
    DoChange;
  end;
end;

procedure TCustomFolderView.DoChange;
begin
  if Assigned(FOnChange) then
    FOnChange(Self);
end;

procedure TCustomFolderView.DoItemClick(Item: TFolderItem);
begin
  if Assigned(FOnItemClick) then
    FOnItemClick(Self, Item);
end;

function TCustomFolderView.FolderRect(Folder: TFolderBar): TRectI;
var
  R: TRectI;
  F: TFolderBar;
  After: Boolean;
  H, Y, Top, Below, I: Integer;
begin
  Result := TRectI.Create(0, 0, 0, 0);
  if (FFolders = nil) or (Folder = nil) or (not Folder.Visible) or
    (Folder.Collection <> FFolders) then
    Exit;
  R := InnerRect;
  H := FolderHeight;
  { Count the visible folders after the selected folder, which are placed at
    the bottom }
  Below := 0;
  After := False;
  if FSelected <> nil then
    for I := 0 to FFolders.Count - 1 do
    begin
      F := FFolders[I];
      if After and F.Visible then
        Inc(Below);
      if F = FSelected then
        After := True;
    end;
  { Folders up to the selected folder are placed from the top. When the
    control is too short the folders at the bottom are pushed down so they do
    not cover the folders at the top. }
  Y := R.Top;
  After := False;
  for I := 0 to FFolders.Count - 1 do
  begin
    F := FFolders[I];
    if not F.Visible then
      Continue;
    if After then
    begin
      Top := R.Bottom - Below * H;
      if Top < Y then
        Top := Y;
      Dec(Below);
    end
    else
      Top := Y;
    if F = Folder then
      Exit(TRectI.Create(R.Left, Top, R.Width, H));
    Y := Top + H;
    if F = FSelected then
      After := True;
  end;
end;

function TCustomFolderView.ItemArea: TRectI;
var
  R: TRectI;
  F: TFolderBar;
  After: Boolean;
  Above, Below, I: Integer;
begin
  Result := TRectI.Create(0, 0, 0, 0);
  if (FFolders = nil) or (FSelected = nil) then
    Exit;
  Above := 0;
  Below := 0;
  After := False;
  for I := 0 to FFolders.Count - 1 do
  begin
    F := FFolders[I];
    if F.Visible then
      if After then
        Inc(Below)
      else
        Inc(Above);
    if F = FSelected then
      After := True;
  end;
  R := InnerRect;
  Above := R.Top + Above * FolderHeight;
  Below := R.Bottom - Below * FolderHeight;
  if Below > Above then
    Result := TRectI.Create(R.Left, Above, R.Width, Below - Above);
end;

function TCustomFolderView.ItemRect(Item: TFolderItem): TRectI;
var
  A: TRectI;
  C: TFolderItem;
  Row, Y, I: Integer;
begin
  Result := TRectI.Create(0, 0, 0, 0);
  if (FSelected = nil) or (Item = nil) or (not Item.Visible) or
    (Item.Collection <> FSelected.Items) then
    Exit;
  A := ItemArea;
  if A.Empty then
    Exit;
  Row := -FSelected.TopIndex;
  for I := 0 to FSelected.Items.Count - 1 do
  begin
    C := FSelected.Items[I];
    if not C.Visible then
      Continue;
    if C = Item then
    begin
      if Row < 0 then
        Exit;
      Y := A.Top + Row * ItemHeight;
      if Y >= A.Bottom then
        Exit;
      Exit(TRectI.Create(A.Left, Y, A.Width, ItemHeight));
    end;
    Inc(Row);
  end;
end;

{ The highlight of an item is as wide as its image or caption and centered in
  the bounds of the item. A caption too wide to fit is wrapped. }

function TCustomFolderView.ItemBox(Item: TFolderItem; const Rect: TRectI): TRectI;
var
  Avail, W, T: Integer;
begin
  Avail := Rect.Width - ItemMargin * 2;
  { Text is measured with a surface as it is drawn with one, and the canvas of
    the control measures it narrower. Surface is only valid in Draw, so a small
    bitmap is kept for measuring. }
  if FMeasure = nil then
    FMeasure := NewBitmap(1, 1);
  T := Round(FMeasure.Surface.TextSize(NewFont(Font), Item.Caption).X) + 1;
  if T > Avail - ItemPadding * 2 then
    T := Avail - ItemPadding * 2;
  W := T;
  if ItemImageSize > W then
    W := ItemImageSize;
  Inc(W, ItemPadding * 2);
  if W > Avail then
    W := Avail;
  Result := TRectI.Create(Rect.Left + (Rect.Width - W) div 2, Rect.Top + 2,
    W, Rect.Height - 4);
end;

function TCustomFolderView.GetButtonRect(Button: TFolderScrollButton): TRectI;
var
  A: TRectI;
  S: Integer;
begin
  Result := TRectI.Create(0, 0, 0, 0);
  if (FSelected = nil) or (Button = fbNone) then
    Exit;
  A := ItemArea;
  S := TextHeight + 8;
  { The buttons are only shown when there is room for both of them }
  if A.Height < S * 2 + 12 then
    Exit;
  case Button of
    fbScrollUp:
      if FSelected.TopIndex > 0 then
        Result := TRectI.Create(A.Right - S - 4, A.Top + 4, S, S);
    fbScrollDown:
      if FSelected.TopIndex < MaxTopIndex(FSelected) then
        Result := TRectI.Create(A.Right - S - 4, A.Bottom - S - 4, S, S);
  end;
end;

function TCustomFolderView.ButtonFromPoint(X, Y: Integer): TFolderScrollButton;
var
  B: TFolderScrollButton;
  R: TRectI;
begin
  for B := fbScrollUp to High(TFolderScrollButton) do
  begin
    R := ButtonRect[B];
    if (not R.Empty) and R.Contains(X, Y) then
      Exit(B);
  end;
  Result := fbNone;
end;

function TCustomFolderView.FolderFromPoint(X, Y: Integer): TFolderBar;
var
  R: TRectI;
  I: Integer;
begin
  Result := nil;
  for I := 0 to FFolders.Count - 1 do
  begin
    R := FolderRect(FFolders[I]);
    if (not R.Empty) and R.Contains(X, Y) then
      Exit(FFolders[I]);
  end;
end;

function TCustomFolderView.ItemFromPoint(X, Y: Integer): TFolderItem;
var
  A: TRectI;
  C: TFolderItem;
  Row, I: Integer;
begin
  Result := nil;
  if FSelected = nil then
    Exit;
  A := ItemArea;
  if A.Empty or (not A.Contains(X, Y)) or (ButtonFromPoint(X, Y) <> fbNone) then
    Exit;
  Row := (Y - A.Top) div ItemHeight + FSelected.TopIndex;
  for I := 0 to FSelected.Items.Count - 1 do
  begin
    C := FSelected.Items[I];
    if not C.Visible then
      Continue;
    if Row = 0 then
      Exit(C);
    Dec(Row);
  end;
end;

procedure TCustomFolderView.NextFolder;
var
  I: Integer;
begin
  if FSelected = nil then
    I := 0
  else
    I := FSelected.Index + 1;
  while I < FFolders.Count do
  begin
    if FFolders[I].Visible then
    begin
      Selected := FFolders[I];
      Exit;
    end;
    Inc(I);
  end;
end;

procedure TCustomFolderView.PriorFolder;
var
  I: Integer;
begin
  if FSelected = nil then
    I := FFolders.Count - 1
  else
    I := FSelected.Index - 1;
  while I > -1 do
  begin
    if FFolders[I].Visible then
    begin
      Selected := FFolders[I];
      Exit;
    end;
    Dec(I);
  end;
end;

procedure TCustomFolderView.Scroll(Button: TFolderScrollButton);
var
  P: TPoint;
begin
  if FSelected = nil then
    Exit;
  case Button of
    fbScrollUp: FSelected.TopIndex := FSelected.TopIndex - 1;
    fbScrollDown: FSelected.TopIndex := FSelected.TopIndex + 1;
  end;
  { The item under the mouse changes as the items scroll }
  if FDownButton = fbNone then
  begin
    P := ScreenToClient(Mouse.CursorPos);
    SetHotItem(ItemFromPoint(P.X, P.Y));
  end;
end;

procedure TCustomFolderView.TimerExpired(Sender: TObject);
begin
  { A held scroll button repeats while the mouse is over it, and stops when
    the button is no longer shown }
  if (FDownButton = fbNone) or ButtonRect[FDownButton].Empty then
  begin
    FTimer.Enabled := False;
    Exit;
  end;
  FTimer.Interval := 100;
  if FHotButton = FDownButton then
    Scroll(FDownButton);
end;

function TCustomFolderView.GetActiveIndex: Integer;
begin
  if csLoading in ComponentState then
    Result := FActiveIndex
  else if FSelected = nil then
    Result := -1
  else
    Result := FSelected.Index;
end;

procedure TCustomFolderView.SetActiveIndex(Value: Integer);
begin
  { While loading the folders may not be read yet, so the index is kept until
    the folder view is loaded }
  if csLoading in ComponentState then
  begin
    FActiveIndex := Value;
    Exit;
  end;
  Selected := FFolders[Value];
end;

procedure TCustomFolderView.SetSelected(Value: TFolderBar);
begin
  { A folder of another folder view or a hidden folder is ignored }
  if (Value <> nil) and ((Value.Collection <> FFolders) or (not Value.Visible)) then
    Exit;
  if FSelected = Value then Exit;
  FSelected := Value;
  FHotItem := nil;
  FDownItem := nil;
  if FSelected <> nil then
    FSelected.TopIndex := FSelected.TopIndex;
  Invalidate;
  Modified;
  DoChange;
end;

procedure TCustomFolderView.SetFolderBorderStyle(Value: TBorderStyle);
begin
  if FBorderStyle = Value then Exit;
  FBorderStyle := Value;
  Invalidate;
end;

procedure TCustomFolderView.SetFolders(Value: TFolderBars);
begin
  if FFolders = Value then Exit;
  FFolders.Assign(Value);
end;

procedure TCustomFolderView.SetFolderImages(Value: TImageStrip);
begin
  if FFolderImages = Value then Exit;
  if FFolderImages <> nil then
  begin
    FFolderImages.RemoveFreeNotification(Self);
    FFolderImages.OnChange.Remove(ImagesChanged);
  end;
  FFolderImages := Value;
  if FFolderImages <> nil then
  begin
    FFolderImages.FreeNotification(Self);
    FFolderImages.OnChange.Add(ImagesChanged);
  end;
  if not (csDestroying in ComponentState) then
    ImagesChanged(Self);
end;

procedure TCustomFolderView.SetItemImages(Value: TImageStrip);
begin
  if FItemImages = Value then Exit;
  if FItemImages <> nil then
  begin
    FItemImages.RemoveFreeNotification(Self);
    FItemImages.OnChange.Remove(ImagesChanged);
  end;
  FItemImages := Value;
  if FItemImages <> nil then
  begin
    FItemImages.FreeNotification(Self);
    FItemImages.OnChange.Add(ImagesChanged);
  end;
  if not (csDestroying in ComponentState) then
    ImagesChanged(Self);
end;

procedure TCustomFolderView.SetItemGlyphSize(Value: Integer);
begin
  if Value < 8 then
    Value := 8;
  if FItemGlyphSize = Value then Exit;
  FItemGlyphSize := Value;
  ImagesChanged(Self);
end;

procedure TCustomFolderView.ImagesChanged(Sender: TObject);
begin
  { The heights of the headers and items follow the size of the images }
  if (FSelected <> nil) and not (csLoading in ComponentState) then
    FSelected.TopIndex := FSelected.TopIndex;
  Invalidate;
end;

procedure TCustomFolderView.SetHotFolder(Value: TFolderBar);
begin
  if FHotFolder = Value then Exit;
  FHotFolder := Value;
  Invalidate;
end;

procedure TCustomFolderView.SetHotItem(Value: TFolderItem);
begin
  { Items are not hot while a scroll button is held, or when disabled }
  if (FDownButton <> fbNone) or ((Value <> nil) and (not Value.Enabled)) then
    Value := nil;
  if FHotItem = Value then Exit;
  FHotItem := Value;
  Invalidate;
end;

procedure TCustomFolderView.SetHotButton(Value: TFolderScrollButton);
begin
  if FHotButton = Value then Exit;
  FHotButton := Value;
  Invalidate;
end;

procedure TCustomFolderView.CMDesignHitTest(var Message: TCMDesignHitTest);
begin
  { Let the headers and the scroll buttons be clicked in the form designer }
  Message.Result := Ord((FolderFromPoint(Message.XPos, Message.YPos) <> nil) or
    (ButtonFromPoint(Message.XPos, Message.YPos) <> fbNone));
end;

procedure TCustomFolderView.WMGetDlgCode(var Message: TLMNoParams);
begin
  Message.Result := DLGC_WANTARROWS;
end;

procedure TCustomFolderView.DoEnter;
begin
  inherited DoEnter;
  Invalidate;
end;

procedure TCustomFolderView.DoExit;
begin
  inherited DoExit;
  Invalidate;
end;

function TCustomFolderView.DoMouseWheel(Shift: TShiftState; WheelDelta: Integer;
  MousePos: TPoint): Boolean;
begin
  Result := inherited DoMouseWheel(Shift, WheelDelta, MousePos);
  if Result or (FSelected = nil) then
    Exit;
  if WheelDelta > 0 then
    Scroll(fbScrollUp)
  else if WheelDelta < 0 then
    Scroll(fbScrollDown);
  Result := True;
end;

procedure TCustomFolderView.EnabledChanged;
begin
  inherited EnabledChanged;
  Invalidate;
end;

procedure TCustomFolderView.FontChanged(Sender: TObject);
begin
  inherited FontChanged(Sender);
  { The heights of the headers and items follow the height of the font }
  if (FSelected <> nil) and not (csLoading in ComponentState) then
    FSelected.TopIndex := FSelected.TopIndex;
  Invalidate;
end;

procedure TCustomFolderView.KeyDown(var Key: Word; Shift: TShiftState);
begin
  inherited KeyDown(Key, Shift);
  case Key of
    VK_UP:
      begin
        PriorFolder;
        Key := 0;
      end;
    VK_DOWN:
      begin
        NextFolder;
        Key := 0;
      end;
  end;
end;

procedure TCustomFolderView.Loaded;
var
  F: TFolderBar;
begin
  inherited Loaded;
  { The folder is selected without invoking OnChange, as nothing has changed }
  F := FFolders[FActiveIndex];
  if (F <> nil) and (not F.Visible) then
    F := nil;
  FSelected := F;
  if FSelected <> nil then
    FSelected.TopIndex := FSelected.TopIndex;
  Invalidate;
end;

procedure TCustomFolderView.MouseDown(Button: TMouseButton; Shift: TShiftState;
  X, Y: Integer);
var
  B: TFolderScrollButton;
  F: TFolderBar;
  I: TFolderItem;
begin
  inherited MouseDown(Button, Shift, X, Y);
  if Button <> mbLeft then
    Exit;
  if (not (csDesigning in ComponentState)) and CanFocus then
    SetFocus;
  { A scroll button scrolls at once and repeats while it is held }
  B := ButtonFromPoint(X, Y);
  if B <> fbNone then
  begin
    FDownButton := B;
    FHotButton := B;
    FHotItem := nil;
    Scroll(B);
    if FTimer = nil then
    begin
      FTimer := TTimer.Create(Self);
      FTimer.OnTimer := TimerExpired;
    end;
    FTimer.Interval := 400;
    FTimer.Enabled := True;
    Invalidate;
    Exit;
  end;
  F := FolderFromPoint(X, Y);
  if F <> nil then
  begin
    Selected := F;
    Exit;
  end;
  I := ItemFromPoint(X, Y);
  if (I <> nil) and I.Enabled and Enabled then
  begin
    FDownItem := I;
    FHotItem := I;
    Invalidate;
  end;
end;

procedure TCustomFolderView.MouseMove(Shift: TShiftState; X, Y: Integer);
begin
  inherited MouseMove(Shift, X, Y);
  SetHotButton(ButtonFromPoint(X, Y));
  SetHotFolder(FolderFromPoint(X, Y));
  SetHotItem(ItemFromPoint(X, Y));
end;

procedure TCustomFolderView.MouseUp(Button: TMouseButton; Shift: TShiftState;
  X, Y: Integer);
var
  I: TFolderItem;
begin
  inherited MouseUp(Button, Shift, X, Y);
  if Button <> mbLeft then
    Exit;
  if FTimer <> nil then
    FTimer.Enabled := False;
  FDownButton := fbNone;
  I := FDownItem;
  FDownItem := nil;
  SetHotItem(ItemFromPoint(X, Y));
  Invalidate;
  { An item is clicked when the mouse is let go over the item it was pressed
    on }
  if (I <> nil) and (ItemFromPoint(X, Y) = I) then
    DoItemClick(I);
end;

procedure TCustomFolderView.MouseLeave;
begin
  inherited MouseLeave;
  SetHotButton(fbNone);
  SetHotFolder(nil);
  SetHotItem(nil);
end;

procedure TCustomFolderView.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited Notification(AComponent, Operation);
  if Operation <> opRemove then
    Exit;
  if AComponent = FFolderImages then
    FolderImages := nil;
  if AComponent = FItemImages then
    ItemImages := nil;
end;

procedure TCustomFolderView.Resize;
begin
  inherited Resize;
  { Resize can be called by the inherited constructor before the folders are
    created }
  if (FFolders <> nil) and (FSelected <> nil) and not (csLoading in ComponentState) then
    FSelected.TopIndex := FSelected.TopIndex;
end;

{ GlyphText returns a character code encoded as utf8 }

function GlyphText(Glyph: Integer): string;
begin
  if Glyph < $80 then
    Result := Chr(Glyph)
  else if Glyph < $800 then
    Result := Chr($C0 or (Glyph shr 6)) + Chr($80 or (Glyph and $3F))
  else if Glyph < $10000 then
    Result := Chr($E0 or (Glyph shr 12)) + Chr($80 or ((Glyph shr 6) and $3F)) +
      Chr($80 or (Glyph and $3F))
  else
    Result := Chr($F0 or (Glyph shr 18)) + Chr($80 or ((Glyph shr 12) and $3F)) +
      Chr($80 or ((Glyph shr 6) and $3F)) + Chr($80 or (Glyph and $3F));
end;

{ Draw an image from an image strip in a square, or the glyph when there is no
  image strip or no image at the index }

procedure TCustomFolderView.DrawPicture(Images: TImageStrip; Index, Glyph, X, Y,
  Size: Integer; Color: TColorB; State: TDrawState);
var
  G: IFont;
begin
  if (Images <> nil) and (Index > -1) and (Index < Images.Count) then
    Images.Draw(Surface, Index, X, Y, State)
  else if Glyph > 0 then
  begin
    G := NewFont(Font);
    G.Name := FolderGlyphFont;
    G.Style := [];
    G.Size := Size * 72 / Screen.PixelsPerInch;
    G.Color := Color;
    { The text is centered in a larger square so the line height of the font
      does not shorten it }
    Surface.TextOut(G, GlyphText(Glyph),
      TRectI.Create(X - Size div 2, Y - Size div 2, Size * 2, Size * 2), drCenter);
  end;
end;

procedure TCustomFolderView.Draw;
const
  Arrows: array[TFolderScrollButton] of string = ('', FolderGlyphUp, FolderGlyphDown);
var
  Body, Back, Line, Tint, Hot: TColorB;
  A, R, T, C: TRectI;
  F, G: IFont;
  Folder: TFolderBar;
  Item: TFolderItem;
  B: TFolderScrollButton;
  State: TDrawState;
  Live, Usable, Down: Boolean;
  Index, S, Y, I: Integer;
begin
  Live := Enabled;
  Body := CurrentColor;
  Tint := FolderTint;
  Back := Body.Blend(Tint, 0.5);
  Line := Body.Darken(0.25);
  FillRectColor(Surface, ClientRect, Body);
  { The headers of the folders. The header of the selected folder is in the
    color of the items below it, and the others are tinted. }
  for I := 0 to FFolders.Count - 1 do
  begin
    Folder := FFolders[I];
    R := FolderRect(Folder);
    if R.Empty then
      Continue;
    if Folder = FSelected then
      FillRectColor(Surface, R, Body)
    else if (Folder = FHotFolder) and Live then
      FillRectColor(Surface, R, Back.Darken(0.06))
    else
      FillRectColor(Surface, R, Back);
    T := R;
    T.Height := 1;
    FillRectColor(Surface, T, Line);
    T.Top := R.Bottom - 1;
    T.Height := 1;
    FillRectColor(Surface, T, Line);
    { The selected folder shows an accent along its left edge while the
      control has the focus }
    if (Folder = FSelected) and Focused then
    begin
      T := R;
      T.Width := 3;
      FillRectColor(Surface, T, clHighlight);
    end;
    if Live then
      State := []
    else
      State := [dsDisabled];
    T := R;
    T.Inflate(-FolderPadding, 0);
    { The text of a folder which is not selected is black, as it is on a tint }
    F := NewFont(Font);
    if not Live then
      F.Color := clGrayText
    else if Folder <> FSelected then
      F.Color := clBlack;
    { Space is kept for an image in every header so the captions line up }
    S := FolderImageSize;
    if S > 0 then
    begin
      Index := Folder.ImageIndex;
      if (Folder = FSelected) and (Folder.SelectedIndex > -1) then
        Index := Folder.SelectedIndex;
      DrawPicture(FFolderImages, Index, Folder.Glyph, T.Left,
        T.Top + (T.Height - S) div 2, S, F.Color, State);
      T.Left := T.Left + S + FolderImageGap;
    end;
    G := NewFont(Font);
    G.Name := FolderGlyphFont;
    G.Color := F.Color;
    C := T;
    C.Left := C.Right - TextHeight;
    if Folder = FSelected then
      Surface.TextOut(G, FolderGlyphDown, C, drCenter)
    else
      Surface.TextOut(G, FolderGlyphRight, C, drCenter);
    T.Right := C.Left - FolderImageGap;
    Surface.TextOut(F, Folder.Caption, T, drLeft);
  end;
  { The items of the selected folder, clipped to the area between the
    headers }
  A := ItemArea;
  if (FSelected <> nil) and (not A.Empty) then
  begin
    Surface.Save;
    Surface.Rectangle(A);
    Surface.Path.Clip;
    for I := 0 to FSelected.Items.Count - 1 do
    begin
      Item := FSelected.Items[I];
      R := ItemRect(Item);
      if R.Empty then
        Continue;
      Usable := Live and Item.Enabled;
      Down := Usable and (Item = FHotItem) and (Item = FDownItem);
      T := ItemBox(Item, R);
      { A hot item has a soft rounded highlight, which is darker while it is
        pressed }
      if Usable and (Item = FHotItem) then
      begin
        if Down then
          Hot := Body.Blend(Tint, 0.6)
        else
          Hot := Body.Blend(Tint, 0.35);
        FillRectColor(Surface, T, Hot, 4);
        StrokeRectColor(Surface, T, Hot.Darken(0.15), 4);
      end;
      { The image and caption of a pressed item move down a pixel }
      Y := R.Top + ItemPadding + Ord(Down);
      if Usable then
        State := []
      else
        State := [dsDisabled];
      F := NewFont(Font);
      if not Usable then
        F.Color := clGrayText;
      S := ItemImageSize;
      if S > 0 then
      begin
        DrawPicture(FItemImages, Item.ImageIndex, Item.Glyph,
          T.Left + (T.Width - S) div 2, Y, S, F.Color, State);
        Inc(Y, S + FolderImageGap);
      end;
      C := TRectI.Create(T.Left + ItemPadding, Y, T.Width - ItemPadding * 2,
        TextHeight * 2 + 2);
      Surface.TextOut(F, Item.Caption, C, drUp);
    end;
    Surface.Restore;
    { The scroll buttons float over the items. They are framed while hot and
      pressed while held down. }
    for B := fbScrollUp to High(TFolderScrollButton) do
    begin
      R := ButtonRect[B];
      if R.Empty then
        Continue;
      FillRectColor(Surface, R, Body, 3);
      State := [];
      if Live and (B = FHotButton) then
        Include(State, dsHot);
      if Live and (B = FHotButton) and (B = FDownButton) then
        Include(State, dsPressed);
      if State <> [] then
      begin
        Theme.Select(State);
        Theme.DrawButtonThin(R);
      end
      else
        StrokeRectColor(Surface, R, Line, 3);
      G := NewFont(Font);
      G.Name := FolderGlyphFont;
      if not Live then
        G.Color := clGrayText;
      Surface.TextOut(G, Arrows[B], R, drCenter);
    end;
  end;
  { The border around the control }
  if FBorderStyle = bsSingle then
    StrokeRectColor(Surface, ClientRect, Line);
end;

end.
