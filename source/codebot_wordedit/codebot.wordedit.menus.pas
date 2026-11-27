(********************************************************)
(*                                                      *)
(*  Codebot Pascal Library                              *)
(*  http://cross.codebot.org                            *)
(*  Modified October 2026                               *)
(*                                                      *)
(********************************************************)

unit Codebot.WordEdit.Menus;

{$i wordedit.inc}

interface

uses
  Classes, SysUtils, Graphics, Controls, Forms, Dialogs, Menus,
  Codebot.WordEdit.Controls;

type
  { The commands of the menu used inside the editor. The menus which hold
    commands are included, so their items can be found too. wcNone is not
    an item. }

  TWordEditCommand = (
    wcNone, wcFileMenu, wcEditMenu, wcViewMenu, wcInsertMenu, wcFormatMenu,
    wcToolsMenu, wcTableMenu, wcHelpMenu, wcDateTimeMenu, wcBlocksMenu,
    wcFontsMenu, wcFontSizesMenu, wcAlignMenu, wcLineHeightMenu, wcCellMenu,
    wcRowMenu, wcColumnMenu, wcRecentMenu, wcNew, wcOpen, wcSave, wcSaveAs,
    wcRecentFile, wcClearRecent, wcExit,
    wcPreview, wcPrint, wcUndo, wcRedo, wcCut, wcCopy, wcPaste,
    wcPasteAsText, wcSelectAll, wcFind, wcReplace, wcSourceCode,
    wcVisualAids, wcShowInvisible, wcShowBlocks, wcImage, wcLink, wcMedia,
    wcCodeSample, wcInsertTable, wcAccordion, wcSpecialCharacter, wcEmojis,
    wcHorizontalLine, wcPageBreak, wcNonbreakingSpace, wcAnchor, wcTime24,
    wcDate, wcTime12, wcDateShort, wcBold, wcItalic, wcUnderline,
    wcStrikethrough, wcSuperscript, wcSubscript, wcCode, wcParagraph,
    wcHeading1, wcHeading2, wcHeading3, wcHeading4, wcHeading5, wcHeading6,
    wcPreformatted, wcFontSerif, wcFontSansSerif, wcFontMonospace,
    wcFontArial, wcFontCourierNew, wcFontGeorgia, wcFontTahoma,
    wcFontTimesNewRoman, wcFontTrebuchetMS, wcFontVerdana, wcFontSize8,
    wcFontSize9, wcFontSize10, wcFontSize11, wcFontSize12, wcFontSize14,
    wcFontSize16, wcFontSize18, wcFontSize20, wcFontSize24, wcFontSize28,
    wcFontSize36, wcFontSize48, wcFontSize72, wcAlignLeft, wcAlignCenter,
    wcAlignRight, wcAlignJustify, wcLineHeight100, wcLineHeight110,
    wcLineHeight120, wcLineHeight130, wcLineHeight140, wcLineHeight150,
    wcLineHeight200, wcFont, wcTextColor, wcBackgroundColor, wcClearFormatting,
    wcWordCount, wcCellProperties, wcMergeCells, wcSplitCell,
    wcInsertRowBefore, wcInsertRowAfter, wcDeleteRow, wcRowProperties,
    wcCutRow, wcCopyRow, wcPasteRowBefore, wcPasteRowAfter,
    wcInsertColumnBefore, wcInsertColumnAfter, wcDeleteColumn, wcCutColumn,
    wcCopyColumn, wcPasteColumnBefore, wcPasteColumnAfter, wcTableProperties,
    wcDeleteTable, wcHelp);

  { The top level menus a word edit menu can build }

  TWordEditMenuPart = (wmpFile, wmpEdit, wmpView, wmpInsert, wmpFormat,
    wmpTools, wmpTable, wmpHelp);
  TWordEditMenuParts = set of TWordEditMenuPart;

const
  AllWordEditMenuParts = [Low(TWordEditMenuPart)..High(TWordEditMenuPart)];

{ TWordEditMenu is a main menu with the commands of the menu used inside
  the editor. The items are built at runtime and are owned by the menu, so
  they are not stored with the form and do not become fields of it. Items
  added to the menu in the designer are kept, and a top level menu with the
  same caption as one of the built menus, such as File, receives its items
  after a separator.

  The File menu creates, opens, and saves documents in the editor, as html
  or OpenDocument text, and keeps the name of the file in FileName. Open
  recent lists the files opened or saved most recently. Before
  a document is replaced, or the form owning the menu closes, the user is
  asked to save changes. Exit closes the form owning the menu.

  The icons of the items are drawn from the Material Design Icons font into
  an image list owned by the menu, which becomes the Images of the menu. An
  item added in the designer shows an icon when its Tag is the code point
  of one, such as 985582 for file-document-outline $F09EE. }

type
  TWordEditMenu = class(TMainMenu)
  private
    FEditor: TCustomWordEdit;
    FParts: TWordEditMenuParts;
    FIcons: Boolean;
    FBuilt: TList;
    FItems: array[TWordEditCommand] of TMenuItem;
    FImages: TImageList;
    FDeferImages: Boolean;
    FFileName: string;
    FForm: TCustomForm;
    FRecentFiles: TStringList;
    FRecentItems: TList;
    FRecentLoaded: Boolean;
    FMaxRecentFiles: Integer;
    FRecentFilesFile: string;
    FOnFileChange: TNotifyEvent;
    procedure SetEditor(Value: TCustomWordEdit);
    procedure SetIcons(Value: Boolean);
    procedure SetParts(Value: TWordEditMenuParts);
    function GetItem(Command: TWordEditCommand): TMenuItem;
    function CanBuild: Boolean;
    procedure Clear;
    procedure Build;
    procedure BuildImages;
    procedure BuildImagesAsync(Data: PtrInt);
    procedure ItemClick(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure SetFileName(const Value: string);
    function LoadDocument(const FileName: string): Boolean;
    function SaveDocument(const FileName: string): Boolean;
    function GetRecentFiles: TStrings;
    function GetRecentFilesFile: string;
    procedure SetMaxRecentFiles(Value: Integer);
    procedure LoadRecentFiles;
    procedure SaveRecentFiles;
    procedure AddRecentFile(const FileName: string);
    procedure UpdateRecentMenu;
    procedure RecentClick(Sender: TObject);
    procedure UpdateRecentAsync(Data: PtrInt);
  protected
    procedure Loaded; override;
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    { Build the items again, such as after the theme of the system changes
      the color of menu text }
    procedure Rebuild;
    { Run a command on the editor }
    procedure Execute(Command: TWordEditCommand); virtual;
    { Start an empty document. The result is false when the user kept the
      current document. }
    function NewDocument: Boolean;
    { Show an open dialog and load the file chosen. The result is false when
      the user cancelled or the file could not be loaded. }
    function OpenDocument: Boolean;
    { Load FileName, asking the user to save changes first. The result is
      false when the user cancelled or the file could not be loaded. }
    function OpenFile(const FileName: string): Boolean;
    { Save to FileName, or ask for a name when there is none }
    function Save: Boolean;
    { Show a save dialog and save to the file chosen }
    function SaveAs: Boolean;
    { Ask the user to save changes, when there are any. The result is false
      when the user cancelled or saving failed. }
    function CanDiscard: Boolean;
    { Empty the list of recent files }
    procedure ClearRecentFiles;
    { The file of the document, or an empty string for a new document }
    property FileName: string read FFileName write SetFileName;
    { The files opened or saved most recently, newest first. They are kept in
      RecentFilesFile. }
    property RecentFiles: TStrings read GetRecentFiles;
    { The item built for a command, or nil when it was not built. A command
      which is in two menus, such as Preview, returns its first item. }
    property Item[Command: TWordEditCommand]: TMenuItem read GetItem;
  published
    { The editor the commands are run on }
    property Editor: TCustomWordEdit read FEditor write SetEditor;
    { Show icons beside the items }
    property Icons: Boolean read FIcons write SetIcons default True;
    { OnFileChange is invoked when FileName changes }
    property OnFileChange: TNotifyEvent read FOnFileChange write FOnFileChange;
    { The top level menus which are built }
    property Parts: TWordEditMenuParts read FParts write SetParts default AllWordEditMenuParts;
    { The number of files Open recent lists, or 0 to hide it }
    property MaxRecentFiles: Integer read FMaxRecentFiles write SetMaxRecentFiles default 10;
    { The file where the recent files are saved. When empty a file named
      recentfiles.txt in the application config directory is used. }
    property RecentFilesFile: string read GetRecentFilesFile write FRecentFilesFile;
  end;

implementation

uses
  Types, Math, FPImage, GraphType, IntfGraphics, LCLType;

type
  TMenuCommand = record
    Caption: string;
    { The editor command an item runs, or an empty string when the item runs
      a method of the editor or holds other items }
    Command: string;
    Value: string;
    { A code point of the Material Design Icons font, or 0 for no icon }
    Glyph: LongWord;
  end;

  TMenuLayoutItem = record
    { Depth 0 is the menu bar }
    Depth: Integer;
    { A separator is wcNone }
    Command: TWordEditCommand;
  end;

const
  GlyphFont = 'Material Design Icons';
  { The size of icons at 96 pixels per inch }
  GlyphSize = 16;
  { The code points of the icons of the font }
  GlyphFirst = $F0000;
  GlyphLast = $FFFFF;
  { The part each top level menu belongs to }
  MenuParts: array[TWordEditMenuPart] of TWordEditCommand = (wcFileMenu,
    wcEditMenu, wcViewMenu, wcInsertMenu, wcFormatMenu, wcToolsMenu,
    wcTableMenu, wcHelpMenu);

  MenuCommands: array[TWordEditCommand] of TMenuCommand = (
    (Caption: ''; Command: ''; Value: ''; Glyph: 0),
    (Caption: '&File'; Command: ''; Value: ''; Glyph: 0),
    (Caption: '&Edit'; Command: ''; Value: ''; Glyph: 0),
    (Caption: '&View'; Command: ''; Value: ''; Glyph: 0),
    (Caption: '&Insert'; Command: ''; Value: ''; Glyph: 0),
    (Caption: 'F&ormat'; Command: ''; Value: ''; Glyph: 0),
    (Caption: '&Tools'; Command: ''; Value: ''; Glyph: 0),
    (Caption: 'T&able'; Command: ''; Value: ''; Glyph: 0),
    (Caption: '&Help'; Command: ''; Value: ''; Glyph: 0),
    (Caption: 'Date/time'; Command: ''; Value: ''; Glyph: $F00F0),
    (Caption: 'Blocks'; Command: ''; Value: ''; Glyph: $F0274),
    (Caption: 'Fonts'; Command: ''; Value: ''; Glyph: $F06D6),
    (Caption: 'Font sizes'; Command: ''; Value: ''; Glyph: $F027F),
    (Caption: 'Align'; Command: ''; Value: ''; Glyph: $F0262),
    (Caption: 'Line height'; Command: ''; Value: ''; Glyph: $F0278),
    (Caption: 'Cell'; Command: ''; Value: ''; Glyph: 0),
    (Caption: 'Row'; Command: ''; Value: ''; Glyph: $F0837),
    (Caption: 'Column'; Command: ''; Value: ''; Glyph: $F0835),
    (Caption: 'Open &recent'; Command: ''; Value: ''; Glyph: $F02DA),
    (Caption: '&New'; Command: ''; Value: ''; Glyph: $F09EE),
    (Caption: '&Open...'; Command: ''; Value: ''; Glyph: $F0DCF),
    (Caption: '&Save'; Command: ''; Value: ''; Glyph: $F0818),
    (Caption: 'Save &As...'; Command: ''; Value: ''; Glyph: $F0CFC),
    (Caption: ''; Command: ''; Value: ''; Glyph: 0),
    (Caption: 'Clear recent files'; Command: ''; Value: ''; Glyph: $F05E9),
    (Caption: 'E&xit'; Command: ''; Value: ''; Glyph: $F0206),
    (Caption: 'Preview'; Command: 'mcePreview'; Value: ''; Glyph: $F06D0),
    (Caption: 'Print...'; Command: ''; Value: ''; Glyph: $F042A),
    (Caption: 'Undo'; Command: ''; Value: ''; Glyph: $F054C),
    (Caption: 'Redo'; Command: ''; Value: ''; Glyph: $F044E),
    (Caption: 'Cut'; Command: ''; Value: ''; Glyph: $F0190),
    (Caption: 'Copy'; Command: ''; Value: ''; Glyph: $F018F),
    (Caption: 'Paste'; Command: ''; Value: ''; Glyph: $F0192),
    (Caption: 'Paste as text'; Command: 'mceTogglePlainTextPaste'; Value: ''; Glyph: $F0A38),
    (Caption: 'Select all'; Command: ''; Value: ''; Glyph: $F0486),
    (Caption: 'Find...'; Command: ''; Value: ''; Glyph: $F0349),
    (Caption: 'Replace...'; Command: ''; Value: ''; Glyph: $F06D4),
    (Caption: 'Source code'; Command: 'mceCodeEditor'; Value: ''; Glyph: $F0174),
    (Caption: 'Visual aids'; Command: 'mceToggleVisualAid'; Value: ''; Glyph: $F0A1D),
    (Caption: 'Show invisible characters'; Command: 'mceVisualChars'; Value: ''; Glyph: $F027D),
    (Caption: 'Show blocks'; Command: 'mceVisualBlocks'; Value: ''; Glyph: $F09ED),
    (Caption: 'Image...'; Command: 'mceImage'; Value: ''; Glyph: $F02E9),
    (Caption: 'Link...'; Command: 'mceLink'; Value: ''; Glyph: $F0339),
    (Caption: 'Media...'; Command: 'mceMedia'; Value: ''; Glyph: $F0FCF),
    (Caption: 'Code sample...'; Command: 'codesample'; Value: ''; Glyph: $F0169),
    (Caption: 'Table...'; Command: 'mceInsertTableDialog'; Value: ''; Glyph: $F04EB),
    (Caption: 'Accordion'; Command: 'InsertAccordion'; Value: ''; Glyph: $F11D8),
    (Caption: 'Special character...'; Command: 'mceShowCharmap'; Value: ''; Glyph: $F03C9),
    (Caption: 'Emojis...'; Command: 'mceEmoticons'; Value: ''; Glyph: $F01F2),
    (Caption: 'Horizontal line'; Command: 'InsertHorizontalRule'; Value: ''; Glyph: $F0374),
    (Caption: 'Page break'; Command: 'mcePageBreak'; Value: ''; Glyph: $F06D7),
    (Caption: 'Nonbreaking space'; Command: 'mceNonBreaking'; Value: ''; Glyph: $F1050),
    (Caption: 'Anchor...'; Command: 'mceAnchor'; Value: ''; Glyph: $F0031),
    (Caption: 'Time (13:30:00)'; Command: 'mceInsertDate'; Value: '%H:%M:%S'; Glyph: 0),
    (Caption: 'Date (2026-01-31)'; Command: 'mceInsertDate'; Value: '%Y-%m-%d'; Glyph: 0),
    (Caption: 'Time (01:30:00 PM)'; Command: 'mceInsertDate'; Value: '%I:%M:%S %p'; Glyph: 0),
    (Caption: 'Date (01/31/26)'; Command: 'mceInsertDate'; Value: '%D'; Glyph: 0),
    (Caption: 'Bold'; Command: 'Bold'; Value: ''; Glyph: $F0264),
    (Caption: 'Italic'; Command: 'Italic'; Value: ''; Glyph: $F0277),
    (Caption: 'Underline'; Command: 'Underline'; Value: ''; Glyph: $F0287),
    (Caption: 'Strikethrough'; Command: 'Strikethrough'; Value: ''; Glyph: $F0281),
    (Caption: 'Superscript'; Command: 'Superscript'; Value: ''; Glyph: $F0283),
    (Caption: 'Subscript'; Command: 'Subscript'; Value: ''; Glyph: $F0282),
    (Caption: 'Code'; Command: 'mceToggleFormat'; Value: 'code'; Glyph: $F0171),
    (Caption: 'Paragraph'; Command: 'FormatBlock'; Value: 'p'; Glyph: 0),
    (Caption: 'Heading 1'; Command: 'FormatBlock'; Value: 'h1'; Glyph: 0),
    (Caption: 'Heading 2'; Command: 'FormatBlock'; Value: 'h2'; Glyph: 0),
    (Caption: 'Heading 3'; Command: 'FormatBlock'; Value: 'h3'; Glyph: 0),
    (Caption: 'Heading 4'; Command: 'FormatBlock'; Value: 'h4'; Glyph: 0),
    (Caption: 'Heading 5'; Command: 'FormatBlock'; Value: 'h5'; Glyph: 0),
    (Caption: 'Heading 6'; Command: 'FormatBlock'; Value: 'h6'; Glyph: 0),
    (Caption: 'Preformatted'; Command: 'FormatBlock'; Value: 'pre'; Glyph: 0),
    (Caption: 'Serif'; Command: 'FontName'; Value: 'Liberation Serif,Times New Roman,serif'; Glyph: 0),
    (Caption: 'Sans Serif'; Command: 'FontName'; Value: 'Liberation Sans,Arial,sans-serif'; Glyph: 0),
    (Caption: 'Monospace'; Command: 'FontName'; Value: 'Liberation Mono,Courier New,monospace'; Glyph: 0),
    (Caption: 'Arial'; Command: 'FontName'; Value: 'arial,helvetica,sans-serif'; Glyph: 0),
    (Caption: 'Courier New'; Command: 'FontName'; Value: 'courier new,courier,monospace'; Glyph: 0),
    (Caption: 'Georgia'; Command: 'FontName'; Value: 'georgia,palatino,serif'; Glyph: 0),
    (Caption: 'Tahoma'; Command: 'FontName'; Value: 'tahoma,arial,helvetica,sans-serif'; Glyph: 0),
    (Caption: 'Times New Roman'; Command: 'FontName'; Value: 'times new roman,times,serif'; Glyph: 0),
    (Caption: 'Trebuchet MS'; Command: 'FontName'; Value: 'trebuchet ms,geneva,sans-serif'; Glyph: 0),
    (Caption: 'Verdana'; Command: 'FontName'; Value: 'verdana,geneva,sans-serif'; Glyph: 0),
    (Caption: '8pt'; Command: 'FontSize'; Value: '8pt'; Glyph: 0),
    (Caption: '9pt'; Command: 'FontSize'; Value: '9pt'; Glyph: 0),
    (Caption: '10pt'; Command: 'FontSize'; Value: '10pt'; Glyph: 0),
    (Caption: '11pt'; Command: 'FontSize'; Value: '11pt'; Glyph: 0),
    (Caption: '12pt'; Command: 'FontSize'; Value: '12pt'; Glyph: 0),
    (Caption: '14pt'; Command: 'FontSize'; Value: '14pt'; Glyph: 0),
    (Caption: '16pt'; Command: 'FontSize'; Value: '16pt'; Glyph: 0),
    (Caption: '18pt'; Command: 'FontSize'; Value: '18pt'; Glyph: 0),
    (Caption: '20pt'; Command: 'FontSize'; Value: '20pt'; Glyph: 0),
    (Caption: '24pt'; Command: 'FontSize'; Value: '24pt'; Glyph: 0),
    (Caption: '28pt'; Command: 'FontSize'; Value: '28pt'; Glyph: 0),
    (Caption: '36pt'; Command: 'FontSize'; Value: '36pt'; Glyph: 0),
    (Caption: '48pt'; Command: 'FontSize'; Value: '48pt'; Glyph: 0),
    (Caption: '72pt'; Command: 'FontSize'; Value: '72pt'; Glyph: 0),
    (Caption: 'Left'; Command: 'JustifyLeft'; Value: ''; Glyph: $F0262),
    (Caption: 'Center'; Command: 'JustifyCenter'; Value: ''; Glyph: $F0260),
    (Caption: 'Right'; Command: 'JustifyRight'; Value: ''; Glyph: $F0263),
    (Caption: 'Justify'; Command: 'JustifyFull'; Value: ''; Glyph: $F0261),
    (Caption: '1'; Command: 'LineHeight'; Value: '1'; Glyph: 0),
    (Caption: '1.1'; Command: 'LineHeight'; Value: '1.1'; Glyph: 0),
    (Caption: '1.2'; Command: 'LineHeight'; Value: '1.2'; Glyph: 0),
    (Caption: '1.3'; Command: 'LineHeight'; Value: '1.3'; Glyph: 0),
    (Caption: '1.4'; Command: 'LineHeight'; Value: '1.4'; Glyph: 0),
    (Caption: '1.5'; Command: 'LineHeight'; Value: '1.5'; Glyph: 0),
    (Caption: '2'; Command: 'LineHeight'; Value: '2'; Glyph: 0),
    (Caption: 'Font...'; Command: ''; Value: ''; Glyph: $F06D6),
    (Caption: 'Text color...'; Command: ''; Value: ''; Glyph: $F069E),
    (Caption: 'Background color...'; Command: ''; Value: ''; Glyph: $F0266),
    (Caption: 'Clear formatting'; Command: 'RemoveFormat'; Value: ''; Glyph: $F0265),
    (Caption: 'Word count'; Command: 'mceWordCount'; Value: ''; Glyph: $F0199),
    (Caption: 'Cell properties'; Command: 'mceTableCellProps'; Value: ''; Glyph: $F04F0),
    (Caption: 'Merge cells'; Command: 'mceTableMergeCells'; Value: ''; Glyph: $F09A6),
    (Caption: 'Split cell'; Command: 'mceTableSplitCells'; Value: ''; Glyph: $F142A),
    (Caption: 'Insert row before'; Command: 'mceTableInsertRowBefore'; Value: ''; Glyph: $F04F4),
    (Caption: 'Insert row after'; Command: 'mceTableInsertRowAfter'; Value: ''; Glyph: $F04F3),
    (Caption: 'Delete row'; Command: 'mceTableDeleteRow'; Value: ''; Glyph: $F04F5),
    (Caption: 'Row properties'; Command: 'mceTableRowProps'; Value: ''; Glyph: 0),
    (Caption: 'Cut row'; Command: 'mceTableCutRow'; Value: ''; Glyph: 0),
    (Caption: 'Copy row'; Command: 'mceTableCopyRow'; Value: ''; Glyph: 0),
    (Caption: 'Paste row before'; Command: 'mceTablePasteRowBefore'; Value: ''; Glyph: 0),
    (Caption: 'Paste row after'; Command: 'mceTablePasteRowAfter'; Value: ''; Glyph: 0),
    (Caption: 'Insert column before'; Command: 'mceTableInsertColBefore'; Value: ''; Glyph: $F04ED),
    (Caption: 'Insert column after'; Command: 'mceTableInsertColAfter'; Value: ''; Glyph: $F04EC),
    (Caption: 'Delete column'; Command: 'mceTableDeleteCol'; Value: ''; Glyph: $F04EE),
    (Caption: 'Cut column'; Command: 'mceTableCutCol'; Value: ''; Glyph: 0),
    (Caption: 'Copy column'; Command: 'mceTableCopyCol'; Value: ''; Glyph: 0),
    (Caption: 'Paste column before'; Command: 'mceTablePasteColBefore'; Value: ''; Glyph: 0),
    (Caption: 'Paste column after'; Command: 'mceTablePasteColAfter'; Value: ''; Glyph: 0),
    (Caption: 'Table properties'; Command: 'mceTableProps'; Value: ''; Glyph: $F13C2),
    (Caption: 'Delete table'; Command: 'mceTableDelete'; Value: ''; Glyph: $F0A76),
    (Caption: 'Help'; Command: 'mceHelp'; Value: ''; Glyph: $F0625));

  MenuLayout: array[0..150] of TMenuLayoutItem = (
    (Depth: 0; Command: wcFileMenu),
      (Depth: 1; Command: wcNew),
      (Depth: 1; Command: wcOpen),
      (Depth: 1; Command: wcRecentMenu),
        { The recent files are added above this item when the menu is built }
        (Depth: 2; Command: wcClearRecent),
      (Depth: 1; Command: wcSave),
      (Depth: 1; Command: wcSaveAs),
      (Depth: 1; Command: wcNone),
      (Depth: 1; Command: wcPreview),
      (Depth: 1; Command: wcPrint),
      (Depth: 1; Command: wcNone),
      (Depth: 1; Command: wcExit),
    (Depth: 0; Command: wcEditMenu),
      (Depth: 1; Command: wcUndo),
      (Depth: 1; Command: wcRedo),
      (Depth: 1; Command: wcNone),
      (Depth: 1; Command: wcCut),
      (Depth: 1; Command: wcCopy),
      (Depth: 1; Command: wcPaste),
      (Depth: 1; Command: wcPasteAsText),
      (Depth: 1; Command: wcNone),
      (Depth: 1; Command: wcSelectAll),
      (Depth: 1; Command: wcNone),
      (Depth: 1; Command: wcFind),
      (Depth: 1; Command: wcReplace),
    (Depth: 0; Command: wcViewMenu),
      (Depth: 1; Command: wcSourceCode),
      (Depth: 1; Command: wcNone),
      (Depth: 1; Command: wcVisualAids),
      (Depth: 1; Command: wcShowInvisible),
      (Depth: 1; Command: wcShowBlocks),
      (Depth: 1; Command: wcNone),
      (Depth: 1; Command: wcPreview),
    (Depth: 0; Command: wcInsertMenu),
      (Depth: 1; Command: wcImage),
      (Depth: 1; Command: wcLink),
      (Depth: 1; Command: wcMedia),
      (Depth: 1; Command: wcCodeSample),
      (Depth: 1; Command: wcInsertTable),
      (Depth: 1; Command: wcAccordion),
      (Depth: 1; Command: wcNone),
      (Depth: 1; Command: wcSpecialCharacter),
      (Depth: 1; Command: wcEmojis),
      (Depth: 1; Command: wcHorizontalLine),
      (Depth: 1; Command: wcNone),
      (Depth: 1; Command: wcPageBreak),
      (Depth: 1; Command: wcNonbreakingSpace),
      (Depth: 1; Command: wcAnchor),
      (Depth: 1; Command: wcNone),
      (Depth: 1; Command: wcDateTimeMenu),
        (Depth: 2; Command: wcTime24),
        (Depth: 2; Command: wcDate),
        (Depth: 2; Command: wcTime12),
        (Depth: 2; Command: wcDateShort),
    (Depth: 0; Command: wcFormatMenu),
      (Depth: 1; Command: wcBold),
      (Depth: 1; Command: wcItalic),
      (Depth: 1; Command: wcUnderline),
      (Depth: 1; Command: wcStrikethrough),
      (Depth: 1; Command: wcSuperscript),
      (Depth: 1; Command: wcSubscript),
      (Depth: 1; Command: wcCode),
      (Depth: 1; Command: wcNone),
      (Depth: 1; Command: wcBlocksMenu),
        (Depth: 2; Command: wcParagraph),
        (Depth: 2; Command: wcHeading1),
        (Depth: 2; Command: wcHeading2),
        (Depth: 2; Command: wcHeading3),
        (Depth: 2; Command: wcHeading4),
        (Depth: 2; Command: wcHeading5),
        (Depth: 2; Command: wcHeading6),
        (Depth: 2; Command: wcPreformatted),
      (Depth: 1; Command: wcFontsMenu),
        (Depth: 2; Command: wcFontSerif),
        (Depth: 2; Command: wcFontSansSerif),
        (Depth: 2; Command: wcFontMonospace),
        (Depth: 2; Command: wcFontArial),
        (Depth: 2; Command: wcFontCourierNew),
        (Depth: 2; Command: wcFontGeorgia),
        (Depth: 2; Command: wcFontTahoma),
        (Depth: 2; Command: wcFontTimesNewRoman),
        (Depth: 2; Command: wcFontTrebuchetMS),
        (Depth: 2; Command: wcFontVerdana),
      (Depth: 1; Command: wcFontSizesMenu),
        (Depth: 2; Command: wcFontSize8),
        (Depth: 2; Command: wcFontSize9),
        (Depth: 2; Command: wcFontSize10),
        (Depth: 2; Command: wcFontSize11),
        (Depth: 2; Command: wcFontSize12),
        (Depth: 2; Command: wcFontSize14),
        (Depth: 2; Command: wcFontSize16),
        (Depth: 2; Command: wcFontSize18),
        (Depth: 2; Command: wcFontSize20),
        (Depth: 2; Command: wcFontSize24),
        (Depth: 2; Command: wcFontSize28),
        (Depth: 2; Command: wcFontSize36),
        (Depth: 2; Command: wcFontSize48),
        (Depth: 2; Command: wcFontSize72),
      (Depth: 1; Command: wcAlignMenu),
        (Depth: 2; Command: wcAlignLeft),
        (Depth: 2; Command: wcAlignCenter),
        (Depth: 2; Command: wcAlignRight),
        (Depth: 2; Command: wcAlignJustify),
      (Depth: 1; Command: wcLineHeightMenu),
        (Depth: 2; Command: wcLineHeight100),
        (Depth: 2; Command: wcLineHeight110),
        (Depth: 2; Command: wcLineHeight120),
        (Depth: 2; Command: wcLineHeight130),
        (Depth: 2; Command: wcLineHeight140),
        (Depth: 2; Command: wcLineHeight150),
        (Depth: 2; Command: wcLineHeight200),
      (Depth: 1; Command: wcNone),
      (Depth: 1; Command: wcFont),
      (Depth: 1; Command: wcTextColor),
      (Depth: 1; Command: wcBackgroundColor),
      (Depth: 1; Command: wcNone),
      (Depth: 1; Command: wcClearFormatting),
    (Depth: 0; Command: wcToolsMenu),
      (Depth: 1; Command: wcSourceCode),
      (Depth: 1; Command: wcWordCount),
    (Depth: 0; Command: wcTableMenu),
      (Depth: 1; Command: wcInsertTable),
      (Depth: 1; Command: wcNone),
      (Depth: 1; Command: wcCellMenu),
        (Depth: 2; Command: wcCellProperties),
        (Depth: 2; Command: wcMergeCells),
        (Depth: 2; Command: wcSplitCell),
      (Depth: 1; Command: wcRowMenu),
        (Depth: 2; Command: wcInsertRowBefore),
        (Depth: 2; Command: wcInsertRowAfter),
        (Depth: 2; Command: wcDeleteRow),
        (Depth: 2; Command: wcRowProperties),
        (Depth: 2; Command: wcNone),
        (Depth: 2; Command: wcCutRow),
        (Depth: 2; Command: wcCopyRow),
        (Depth: 2; Command: wcPasteRowBefore),
        (Depth: 2; Command: wcPasteRowAfter),
      (Depth: 1; Command: wcColumnMenu),
        (Depth: 2; Command: wcInsertColumnBefore),
        (Depth: 2; Command: wcInsertColumnAfter),
        (Depth: 2; Command: wcDeleteColumn),
        (Depth: 2; Command: wcNone),
        (Depth: 2; Command: wcCutColumn),
        (Depth: 2; Command: wcCopyColumn),
        (Depth: 2; Command: wcPasteColumnBefore),
        (Depth: 2; Command: wcPasteColumnAfter),
      (Depth: 1; Command: wcNone),
      (Depth: 1; Command: wcTableProperties),
      (Depth: 1; Command: wcDeleteTable),
    (Depth: 0; Command: wcHelpMenu),
      (Depth: 1; Command: wcHelp));

{ Captions are compared without their accelerator keys }

function PlainCaption(const S: string): string;
begin
  Result := LowerCase(StringReplace(S, '&', '', [rfReplaceAll]));
end;

function GlyphText(Code: LongWord): string;
begin
  if Code < $80 then
    Result := Chr(Code)
  else if Code < $800 then
    Result := Chr($C0 or (Code shr 6)) + Chr($80 or (Code and $3F))
  else if Code < $10000 then
    Result := Chr($E0 or (Code shr 12)) + Chr($80 or ((Code shr 6) and $3F)) +
      Chr($80 or (Code and $3F))
  else
    Result := Chr($F0 or (Code shr 18)) + Chr($80 or ((Code shr 12) and $3F)) +
      Chr($80 or ((Code shr 6) and $3F)) + Chr($80 or (Code and $3F));
end;

{ A glyph is drawn white on black, and the brightness of each pixel becomes
  the alpha of an image filled with the color. This works the same with the
  text drawing of every platform. }

function GlyphBitmap(Code: LongWord; Size: Integer; Color: TColor): TBitmap;
var
  Mask: TBitmap;
  Source, Dest: TLazIntfImage;
  Desc: TRawImageDescription;
  Text: string;
  Extent: TSize;
  Pixel, Fill: TFPColor;
  X, Y: Integer;
begin
  Text := GlyphText(Code);
  Color := ColorToRGB(Color);
  Fill.Red := Red(Color) * 257;
  Fill.Green := Green(Color) * 257;
  Fill.Blue := Blue(Color) * 257;
  Mask := TBitmap.Create;
  Source := nil;
  Dest := nil;
  try
    Mask.PixelFormat := pf24bit;
    Mask.SetSize(Size, Size);
    Mask.Canvas.Brush.Style := bsSolid;
    Mask.Canvas.Brush.Color := clBlack;
    Mask.Canvas.FillRect(0, 0, Size, Size);
    Mask.Canvas.Font.Name := GlyphFont;
    Mask.Canvas.Font.Height := -Size;
    Mask.Canvas.Font.Color := clWhite;
    Mask.Canvas.Font.Quality := fqAntialiased;
    Mask.Canvas.Brush.Style := bsClear;
    Extent := Mask.Canvas.TextExtent(Text);
    Mask.Canvas.TextOut((Size - Extent.cx) div 2, (Size - Extent.cy) div 2, Text);
    Source := Mask.CreateIntfImage;
    Desc.Init_BPP32_B8G8R8A8_BIO_TTB(Size, Size);
    Dest := TLazIntfImage.Create(0, 0);
    Dest.DataDescription := Desc;
    for Y := 0 to Size - 1 do
      for X := 0 to Size - 1 do
      begin
        Pixel := Source.Colors[X, Y];
        Fill.Alpha := Max(Pixel.Red, Max(Pixel.Green, Pixel.Blue));
        Dest.Colors[X, Y] := Fill;
      end;
    Result := TBitmap.Create;
    Result.LoadFromIntfImage(Dest);
  finally
    Dest.Free;
    Source.Free;
    Mask.Free;
  end;
end;

{ TWordEditMenu }

constructor TWordEditMenu.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FBuilt := TList.Create;
  FRecentFiles := TStringList.Create;
  FRecentItems := TList.Create;
  FMaxRecentFiles := 10;
  FParts := AllWordEditMenuParts;
  FIcons := True;
  { A menu read with its form is built in Loaded, once the items of the
    designer have been read }
  if (AOwner = nil) or (not (csLoading in AOwner.ComponentState)) then
    Build;
end;

destructor TWordEditMenu.Destroy;
begin
  Application.RemoveAsyncCalls(Self);
  if (FForm <> nil) and not (csDestroying in FForm.ComponentState) then
    FForm.RemoveHandlerClose(FormClose);
  Editor := nil;
  Clear;
  FreeAndNil(FBuilt);
  FreeAndNil(FRecentItems);
  FreeAndNil(FRecentFiles);
  inherited Destroy;
end;

{ Menu items do not update their images while they are loading, and the
  items of the designer are read after the menu, so they are still loading
  here. The images are added once the whole form has loaded. }

procedure TWordEditMenu.Loaded;
begin
  inherited Loaded;
  if CanBuild and (Owner is TCustomForm) then
  begin
    FForm := TCustomForm(Owner);
    FForm.AddHandlerClose(FormClose);
  end;
  Clear;
  FDeferImages := True;
  try
    Build;
  finally
    FDeferImages := False;
  end;
  if CanBuild and FIcons then
    Application.QueueAsyncCall(BuildImagesAsync, 0);
end;

procedure TWordEditMenu.BuildImagesAsync(Data: PtrInt);
begin
  if FIcons and (FImages = nil) and CanBuild then
    BuildImages;
end;

{ Built items can be freed by others, such as when the form frees a menu of
  the designer holding built items, which frees them with it. Those menus
  are watched too, so no item is freed twice or used after it is gone. }

procedure TWordEditMenu.Notification(AComponent: TComponent; Operation: TOperation);
var
  C: TWordEditCommand;
begin
  inherited Notification(AComponent, Operation);
  if Operation <> opRemove then
    Exit;
  if AComponent = FEditor then
    FEditor := nil
  else if AComponent = FImages then
    FImages := nil
  else if AComponent is TMenuItem then
  begin
    if FBuilt <> nil then
      FBuilt.Remove(AComponent);
    if FRecentItems <> nil then
      FRecentItems.Remove(AComponent);
    for C := Low(FItems) to High(FItems) do
      if FItems[C] = AComponent then
        FItems[C] := nil;
  end;
end;

function TWordEditMenu.CanBuild: Boolean;
begin
  Result := not (csDesigning in ComponentState);
end;

procedure TWordEditMenu.Rebuild;
begin
  Clear;
  Build;
end;

{ Items are freed in the reverse order they were built, so the items of a
  menu are freed before the menu }

procedure TWordEditMenu.Clear;
var
  C: TWordEditCommand;
begin
  { Freeing an item removes it from the lists in Notification }
  while FRecentItems.Count > 0 do
    TObject(FRecentItems.Last).Free;
  while FBuilt.Count > 0 do
    TObject(FBuilt.Last).Free;
  for C := Low(FItems) to High(FItems) do
  begin
    if (FItems[C] <> nil) and (FItems[C].Owner <> Self) then
      FItems[C].RemoveFreeNotification(Self);
    FItems[C] := nil;
  end;
  if (FImages <> nil) and (Images = FImages) then
    Images := nil;
  FreeAndNil(FImages);
end;

procedure TWordEditMenu.Build;
var
  Parents: array[0..2] of TMenuItem;
  Parent, Item: TMenuItem;
  Part: TWordEditMenuPart;
  Skip: Boolean;
  Layout: TMenuLayoutItem;
  I, J: Integer;

  function NewItem(Parent: TMenuItem; Command: TWordEditCommand): TMenuItem;
  begin
    Result := TMenuItem.Create(Self);
    if Command = wcNone then
      Result.Caption := '-'
    else
    begin
      Result.Caption := MenuCommands[Command].Caption;
      Result.Tag := Ord(Command);
      { ssModifier is Ctrl, or Command on macOS }
      case Command of
        wcNew: Result.ShortCut := ShortCut(VK_N, [ssModifier]);
        wcOpen: Result.ShortCut := ShortCut(VK_O, [ssModifier]);
        wcSave: Result.ShortCut := ShortCut(VK_S, [ssModifier]);
        wcSaveAs: Result.ShortCut := ShortCut(VK_S, [ssModifier, ssShift]);
        wcFind: Result.ShortCut := ShortCut(VK_F, [ssModifier]);
        wcReplace: Result.ShortCut := ShortCut(VK_H, [ssModifier]);
        wcFont: Result.ShortCut := ShortCut(VK_D, [ssModifier]);
      end;
      if FItems[Command] = nil then
        FItems[Command] := Result;
    end;
    Parent.Add(Result);
    FBuilt.Add(Result);
  end;

begin
  if (not CanBuild) or (FBuilt.Count > 0) then
    Exit;
  Skip := False;
  for I := Low(MenuLayout) to High(MenuLayout) do
  begin
    Layout := MenuLayout[I];
    if Layout.Depth = 0 then
    begin
      Skip := True;
      for Part := Low(MenuParts) to High(MenuParts) do
        if (MenuParts[Part] = Layout.Command) and (Part in FParts) then
          Skip := False;
      if Skip then
        Continue;
      { A top level menu of the designer with the same caption is used }
      Item := nil;
      for J := 0 to Items.Count - 1 do
        if (FBuilt.IndexOf(Items[J]) < 0) and (PlainCaption(Items[J].Caption) =
          PlainCaption(MenuCommands[Layout.Command].Caption)) then
        begin
          Item := Items[J];
          Break;
        end;
      if Item = nil then
        Item := NewItem(Items, Layout.Command)
      else
      begin
        FItems[Layout.Command] := Item;
        Item.FreeNotification(Self);
        if Item.Count > 0 then
          NewItem(Item, wcNone);
      end;
      Parents[0] := Item;
      Continue;
    end;
    if Skip then
      Continue;
    Parent := Parents[Layout.Depth - 1];
    Item := NewItem(Parent, Layout.Command);
    Parents[Layout.Depth] := Item;
    if (Layout.Command <> wcNone) and ((I = High(MenuLayout)) or
      (MenuLayout[I + 1].Depth <= Layout.Depth)) then
      Item.OnClick := ItemClick;
  end;
  UpdateRecentMenu;
  if FIcons and not FDeferImages then
    BuildImages;
end;

{ Built items use the icon of their command. Items of the designer use the
  icon whose code point is their Tag, when it is one of the font. }

procedure TWordEditMenu.BuildImages;
var
  Size: Integer;

  procedure AddImages(Parent: TMenuItem);
  var
    Item: TMenuItem;
    Bitmap: TBitmap;
    Glyph: LongWord;
    I: Integer;
  begin
    for I := 0 to Parent.Count - 1 do
    begin
      Item := Parent.Items[I];
      Glyph := 0;
      if FBuilt.IndexOf(Item) > -1 then
        Glyph := MenuCommands[TWordEditCommand(Item.Tag)].Glyph
      else if (Item.Tag >= GlyphFirst) and (Item.Tag <= GlyphLast) then
        Glyph := Item.Tag;
      if Glyph <> 0 then
      begin
        Bitmap := GlyphBitmap(Glyph, Size, clMenuText);
        try
          Item.ImageIndex := FImages.Add(Bitmap, nil);
        finally
          Bitmap.Free;
        end;
      end;
      AddImages(Item);
    end;
  end;

begin
  Size := MulDiv(GlyphSize, Screen.PixelsPerInch, 96);
  FImages := TImageList.Create(Self);
  FImages.Width := Size;
  FImages.Height := Size;
  AddImages(Items);
  Images := FImages;
end;

procedure TWordEditMenu.ItemClick(Sender: TObject);
begin
  Execute(TWordEditCommand(TMenuItem(Sender).Tag));
end;

procedure TWordEditMenu.Execute(Command: TWordEditCommand);
begin
  case Command of
    wcNew: NewDocument;
    wcOpen: OpenDocument;
    wcSave: Save;
    wcSaveAs: SaveAs;
    wcClearRecent: ClearRecentFiles;
    wcExit:
      if FForm <> nil then
        FForm.Close
      else
        Application.Terminate;
  end;
  if (FEditor = nil) or (not FEditor.Ready) then
    Exit;
  case Command of
    wcPrint: FEditor.Print;
    wcUndo: FEditor.Undo;
    wcRedo: FEditor.Redo;
    wcCut: FEditor.CutToClipboard;
    wcCopy: FEditor.CopyToClipboard;
    wcPaste: FEditor.PasteFromClipboard;
    wcSelectAll: FEditor.SelectAll;
    wcFind: FEditor.ShowFindDialog(False);
    wcReplace: FEditor.ShowFindDialog(True);
    wcTextColor: FEditor.ChooseColor(False);
    wcBackgroundColor: FEditor.ChooseColor(True);
    wcFont: FEditor.ChooseFont;
  else
    if MenuCommands[Command].Command <> '' then
      FEditor.ExecCommand(MenuCommands[Command].Command, MenuCommands[Command].Value);
  end;
end;

{ File commands }

const
  OpenFilter = 'Documents (*.odt;*.html;*.htm)|*.odt;*.html;*.htm|' +
    'OpenDocument text (*.odt)|*.odt|HTML documents (*.html;*.htm)|*.html;*.htm|' +
    'All files (*)|*';
  SaveFilter = 'OpenDocument text (*.odt)|*.odt|HTML document (*.html)|*.html';

procedure TWordEditMenu.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  if (CloseAction <> caNone) and not CanDiscard then
    CloseAction := caNone;
end;

procedure TWordEditMenu.SetFileName(const Value: string);
begin
  if Value = FFileName then
    Exit;
  FFileName := Value;
  if FFileName <> '' then
    AddRecentFile(FFileName);
  if Assigned(FOnFileChange) then
    FOnFileChange(Self);
end;

function TWordEditMenu.CanDiscard: Boolean;
begin
  Result := True;
  if (FEditor = nil) or (not FEditor.Modified) then
    Exit;
  case MessageDlg('Save changes to the document?', mtConfirmation,
    [mbYes, mbNo, mbCancel], 0) of
    mrYes: Result := Save;
    mrNo: Result := True;
  else
    Result := False;
  end;
end;

function TWordEditMenu.NewDocument: Boolean;
begin
  Result := (FEditor <> nil) and CanDiscard;
  if not Result then
    Exit;
  FEditor.Clear;
  FileName := '';
end;

function TWordEditMenu.OpenDocument: Boolean;
var
  Dialog: TOpenDialog;
begin
  Result := False;
  if (FEditor = nil) or (not CanDiscard) then
    Exit;
  Dialog := TOpenDialog.Create(nil);
  try
    Dialog.Title := 'Open Document';
    Dialog.Filter := OpenFilter;
    Dialog.Options := [ofFileMustExist, ofEnableSizing, ofViewDetail];
    if FFileName <> '' then
      Dialog.InitialDir := ExtractFileDir(FFileName);
    if Dialog.Execute then
      Result := LoadDocument(Dialog.FileName);
  finally
    Dialog.Free;
  end;
end;

function TWordEditMenu.OpenFile(const FileName: string): Boolean;
begin
  Result := (FEditor <> nil) and CanDiscard and LoadDocument(FileName);
end;

function TWordEditMenu.LoadDocument(const FileName: string): Boolean;
begin
  Result := False;
  if FEditor = nil then
    Exit;
  try
    FEditor.LoadFromFile(FileName);
  except
    on E: Exception do
    begin
      MessageDlg('The document could not be opened.' + LineEnding + E.Message,
        mtError, [mbOK], 0);
      Exit;
    end;
  end;
  Self.FileName := FileName;
  Result := True;
end;

function TWordEditMenu.SaveDocument(const FileName: string): Boolean;
begin
  Result := False;
  if FEditor = nil then
    Exit;
  try
    FEditor.SaveToFile(FileName);
  except
    on E: Exception do
    begin
      MessageDlg('The document could not be saved.' + LineEnding + E.Message,
        mtError, [mbOK], 0);
      Exit;
    end;
  end;
  FEditor.Modified := False;
  Self.FileName := FileName;
  Result := True;
end;

function TWordEditMenu.Save: Boolean;
begin
  if FFileName = '' then
    Result := SaveAs
  else
    Result := SaveDocument(FFileName);
end;

function TWordEditMenu.SaveAs: Boolean;
var
  Dialog: TSaveDialog;
begin
  Result := False;
  if FEditor = nil then
    Exit;
  Dialog := TSaveDialog.Create(nil);
  try
    Dialog.Title := 'Save Document';
    Dialog.Filter := SaveFilter;
    Dialog.DefaultExt := '.odt';
    Dialog.Options := [ofOverwritePrompt, ofEnableSizing, ofViewDetail];
    if FFileName <> '' then
    begin
      Dialog.InitialDir := ExtractFileDir(FFileName);
      Dialog.FileName := ExtractFileName(FFileName);
    end;
    if Dialog.Execute then
      Result := SaveDocument(Dialog.FileName);
  finally
    Dialog.Free;
  end;
end;

{ Recent files }

function TWordEditMenu.GetRecentFiles: TStrings;
begin
  LoadRecentFiles;
  Result := FRecentFiles;
end;

function TWordEditMenu.GetRecentFilesFile: string;
begin
  Result := FRecentFilesFile;
  if Result = '' then
    Result := IncludeTrailingPathDelimiter(GetAppConfigDir(False)) + 'recentfiles.txt';
end;

procedure TWordEditMenu.SetMaxRecentFiles(Value: Integer);
begin
  Value := Max(Value, 0);
  if Value = FMaxRecentFiles then
    Exit;
  FMaxRecentFiles := Value;
  if FRecentLoaded then
    while FRecentFiles.Count > FMaxRecentFiles do
      FRecentFiles.Delete(FRecentFiles.Count - 1);
  if not (csLoading in ComponentState) then
    UpdateRecentMenu;
end;

{ The list is read the first time it is needed, so RecentFilesFile can be
  set before then. Nothing is read or written at design time. }

procedure TWordEditMenu.LoadRecentFiles;
var
  S: string;
begin
  if FRecentLoaded or not CanBuild then
    Exit;
  FRecentLoaded := True;
  S := GetRecentFilesFile;
  if FileExists(S) then
  try
    FRecentFiles.LoadFromFile(S);
  except
    FRecentFiles.Clear;
  end;
  while FRecentFiles.Count > FMaxRecentFiles do
    FRecentFiles.Delete(FRecentFiles.Count - 1);
end;

procedure TWordEditMenu.SaveRecentFiles;
var
  S: string;
begin
  if not FRecentLoaded then
    Exit;
  S := GetRecentFilesFile;
  try
    ForceDirectories(ExtractFileDir(S));
    FRecentFiles.SaveToFile(S);
  except
    { The list is a convenience, so failing to save it is ignored }
  end;
end;

procedure TWordEditMenu.AddRecentFile(const FileName: string);
var
  S: string;
  I: Integer;
begin
  if (FMaxRecentFiles < 1) or not CanBuild then
    Exit;
  LoadRecentFiles;
  S := ExpandFileName(FileName);
  I := FRecentFiles.IndexOf(S);
  if I = 0 then
    Exit;
  if I > 0 then
    FRecentFiles.Delete(I);
  FRecentFiles.Insert(0, S);
  while FRecentFiles.Count > FMaxRecentFiles do
    FRecentFiles.Delete(FRecentFiles.Count - 1);
  SaveRecentFiles;
  { A file is often added from the click of a recent item, which must not
    be freed while it runs }
  Application.QueueAsyncCall(UpdateRecentAsync, 0);
end;

procedure TWordEditMenu.ClearRecentFiles;
begin
  LoadRecentFiles;
  FRecentFiles.Clear;
  SaveRecentFiles;
  UpdateRecentMenu;
end;

{ The recent files are items above Clear recent files, numbered for
  keyboard access, with a separator between them. The folder of each file
  follows its name, with the home folder shown as ~. }

procedure TWordEditMenu.UpdateRecentMenu;
var
  Menu, Item: TMenuItem;
  Home, Dir: string;
  I: Integer;
begin
  Menu := FItems[wcRecentMenu];
  if Menu = nil then
    Exit;
  while FRecentItems.Count > 0 do
    TObject(FRecentItems.Last).Free;
  LoadRecentFiles;
  Menu.Visible := FMaxRecentFiles > 0;
  Menu.Enabled := FRecentFiles.Count > 0;
  if FRecentFiles.Count = 0 then
    Exit;
  Home := ExcludeTrailingPathDelimiter(GetUserDir);
  for I := 0 to FRecentFiles.Count - 1 do
  begin
    Dir := ExtractFileDir(FRecentFiles[I]);
    if (Home <> '') and ((Dir = Home) or (Copy(Dir, 1, Length(Home) + 1) = Home + PathDelim)) then
      Dir := '~' + Copy(Dir, Length(Home) + 1, Length(Dir));
    Item := TMenuItem.Create(Self);
    Item.Caption := '&' + IntToStr((I + 1) mod 10) + '  ' +
      StringReplace(ExtractFileName(FRecentFiles[I]), '&', '&&', [rfReplaceAll]) +
      '   ' + StringReplace(Dir, '&', '&&', [rfReplaceAll]);
    Item.Hint := FRecentFiles[I];
    Item.Tag := Ord(wcRecentFile);
    Item.OnClick := RecentClick;
    Menu.Insert(I, Item);
    FRecentItems.Add(Item);
  end;
  Item := TMenuItem.Create(Self);
  Item.Caption := '-';
  Menu.Insert(FRecentFiles.Count, Item);
  FRecentItems.Add(Item);
end;

{ A file which no longer exists is removed from the list }

procedure TWordEditMenu.RecentClick(Sender: TObject);
var
  S: string;
  I: Integer;
begin
  I := FRecentItems.IndexOf(Sender);
  if (I < 0) or (I >= FRecentFiles.Count) then
    Exit;
  S := FRecentFiles[I];
  if FileExists(S) then
  begin
    OpenFile(S);
    Exit;
  end;
  MessageDlg('The document could not be found.' + LineEnding + S, mtError, [mbOK], 0);
  FRecentFiles.Delete(I);
  SaveRecentFiles;
  { The items are rebuilt after the click has finished with them }
  Application.QueueAsyncCall(UpdateRecentAsync, 0);
end;

procedure TWordEditMenu.UpdateRecentAsync(Data: PtrInt);
begin
  UpdateRecentMenu;
end;

function TWordEditMenu.GetItem(Command: TWordEditCommand): TMenuItem;
begin
  Result := FItems[Command];
end;

procedure TWordEditMenu.SetEditor(Value: TCustomWordEdit);
begin
  if Value = FEditor then
    Exit;
  if FEditor <> nil then
    FEditor.RemoveFreeNotification(Self);
  FEditor := Value;
  if FEditor <> nil then
    FEditor.FreeNotification(Self);
end;

procedure TWordEditMenu.SetIcons(Value: Boolean);
begin
  if Value = FIcons then
    Exit;
  FIcons := Value;
  if not (csLoading in ComponentState) then
    Rebuild;
end;

procedure TWordEditMenu.SetParts(Value: TWordEditMenuParts);
begin
  if Value = FParts then
    Exit;
  FParts := Value;
  if not (csLoading in ComponentState) then
    Rebuild;
end;

end.
