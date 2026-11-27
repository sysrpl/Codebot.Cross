(********************************************************)
(*                                                      *)
(*  Codebot Pascal Library                              *)
(*  http://cross.codebot.org                            *)
(*  Modified September 2013                             *)
(*                                                      *)
(********************************************************)

{ <include docs/codebot.design.registration.txt> }
unit Codebot.Design.Registration;

{$i ../codebot/codebot.inc}

interface

uses
  Classes, Graphics, PropEdits, ComponentEditors,
  Codebot.Design.Editors,
  Codebot.Design.Forms,
  Codebot.Graphics,
  Codebot.Animation,
  Codebot.Controls,
  Codebot.Controls.Edits,
  Codebot.Controls.Extras,
  Codebot.Controls.Grids,
  Codebot.Controls.Banner,
  Codebot.Controls.Buttons,
  Codebot.Controls.Containers,
  Codebot.Controls.Colors,
  Codebot.Controls.ColorEdit,
  Codebot.Controls.Scrolling,
  Codebot.Controls.Sliders,
  Codebot.Controls.Calendar,
  Codebot.Controls.Inspector,
  Codebot.Controls.Inspector.Properties,
  Codebot.Controls.Panes,
  Codebot.Forms.ColorDialog,
  Codebot.Text.Store,
  Codebot.Process;

procedure Register;

implementation

{$R palette_icons.res}

procedure Register;
begin
  { Components }
  // TDrawImage, TDrawBox,
  RegisterComponents('Codebot Controls', [TImageStrip, TSlideBar, TThinButton,
    TDrawImage, TDrawBox, TDrawPanel,
    TIndeterminateProgress, TStepBubbles,
    THuePicker, TSaturationPicker, TAlphaPicker, TAnglePicker, TBanner, TContentGrid,
    TSizingPanel, TCaptionBox, THeaderBar, TDrawList, TDrawTextList, TDetailsList, TAnimationTimer,
    TTextStorage, TSlideEdit, TColorSlideEdit,
    TAdvancedColorDialog, TExternalCommand]);
  { Components ported from the old library, kept on their own tab while they
    are being checked }
  RegisterComponents('Codebot New', [TListEdit, TCheckListEdit, TColorEdit,
    TDatePicker, TDatePopupEdit, TInspector, TPropertyInspector, TPaneControl,
    TFolderView]);
  { Panes are added from the context menu of a pane control, so they have no
    icon on the palette }
  RegisterNoIcon([TPaneSheet]);
  { Property editors }
  {$ifndef lclgtk2}
  RegisterPropertyEditor(TypeInfo(Integer), TThinButton, 'ImageIndex',
    TImageStripIndexPropertyEditor);
  {$endif}
  RegisterPropertyEditor(TypeInfo(string), nil, 'ThemeName',
    TThemeNamePropertyEditor);
  RegisterPropertyEditor(TSurfaceBitmap.ClassInfo, nil, '',
    TSurfaceBitmapPropertyEditor);
  RegisterPropertyEditor(TypeInfo(TTextItems), TTextStorage, 'Items',
    TTextItemsPropertyEditor);
  RegisterPropertyEditor(TypeInfo(TInspectorEditors), TCustomInspector, 'Editors',
    TInspectorEditorsPropertyEditor);
  RegisterPropertyEditor(TypeInfo(TFolderBars), TCustomFolderView, 'Folders',
    TFolderBarsPropertyEditor);
  { Registered after the LCL color editor, so it is used for every TColor }
  RegisterPropertyEditor(TypeInfo(Graphics.TColor), nil, '',
    TAdvancedColorPropertyEditor);
  { Component editors }
  RegisterComponentEditor(TSizingPanel, TSizingPanelEditor);
  RegisterComponentEditor(TDrawImage, TRenderImageEditor);
  RegisterComponentEditor(TImageStrip, TImageStripEditor);
  RegisterComponentEditor(TTextStorage, TTextStorageComponentEditor);
  RegisterComponentEditor(TInspector, TInspectorComponentEditor);
  RegisterComponentEditor(TCustomPaneControl, TPaneControlEditor);
  RegisterComponentEditor(TPaneSheet, TPaneControlEditor);
  RegisterComponentEditor(TCustomFolderView, TFolderViewEditor);
  { Move the selection off a pane when it is hidden in the form designer }
  PaneDesignChange := PaneDesignChanged;
  { Component requirements }
  RegisterComponentRequirements(TInspector, TInspectorRequirements);
  { Custom forms }
  RegisterForm(TSurfaceForm, 'Render Form', 'A form with surface and theme support',
    'Codebot.Controls');
  RegisterForm(TBannerForm, 'Banner Form', 'A form a customizable header and footer',
    'Codebot.Controls.Banner');
end;

end.
