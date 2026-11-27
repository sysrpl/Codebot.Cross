The Codebot Controls Design package adds the components of the [Codebot Controls](../codebot_controls) package to the Lazarus IDE, along with editors that make them easier to set up in the form designer and two new kinds of form you can add to your projects. The package is only used by the IDE, so you never need to add it to your own programs.

The package requires the codebot_controls package and IDEIntf.

## Component Palette

You will find the components on the Codebot Controls tab of the component palette:

| Component | Description |
| --- | --- |
| TImageStrip | Holds a strip of images for your controls to share. |
| TSlideBar | A track bar. |
| TThinButton | A flat button that can show an image. |
| TDrawImage | Shows an image. |
| TDrawBox, TDrawPanel | Controls you draw on yourself using a surface. |
| TIndeterminateProgress | An animated busy indicator. |
| TStepBubbles | Shows the steps of a process, such as the pages of a wizard. |
| THuePicker, TSaturationPicker, TAlphaPicker, TAnglePicker | Pick the parts of a color, or an angle. |
| TColorSlideEdit | An edit for one part of a color, with a slide bar. |
| TBanner | A header with a title and a description. |
| TContentGrid | A grid of cells you draw yourself. |
| TSizingPanel | A panel the user can resize by dragging. |
| TCaptionBox | A panel with a caption. |
| THeaderBar | A row of column headers. |
| TDrawList, TDrawTextList, TDetailsList | Lists that scroll and are drawn using a surface. |
| TSlideEdit | An edit with a slide bar that pops up. |
| TAnimationTimer | A timer for animation. |
| TTextStorage | Holds named blocks of text in your form. |
| TAdvancedColorDialog | A dialog for choosing a color and its opacity. |
| TExternalCommand | Runs another program and reads its output. |

The components carried over from the old Codebot library are on the Codebot New tab while they are being checked: TListEdit, TCheckListEdit, TColorEdit, TDatePicker, TDatePopupEdit, TInspector, TPropertyInspector, TPaneControl, and TFolderView.

## Editors

The package adds editors to the object inspector and the form designer for several of the components.

### Image strips

You can double click a TImageStrip, or right click it and choose Edit images, to open the image strip editor. The editor shows the images in a grid, and lets you add, remove, save, and clear them.

When a TThinButton is linked to an image strip, its ImageIndex property shows a drop down list of the images in the strip, so you can pick an image by sight rather than by number. This drop down is not available with the GTK2 widgetset.

### Images

Any TSurfaceBitmap property, such as the image of a TDrawImage, has an ellipsis button that opens the image editor. The editor shows the image, and lets you load it from a file, save it, or clear it. You can also double click a TDrawImage, or right click it and choose Edit render image, to open the same editor.

### Text storage

You can double click a TTextStorage, or right click it and choose Edit items, to open the text storage editor. You can also click the ellipsis button of its Items property. The editor lists the names of your items, lets you add and delete them, and lets you edit the name and text of the item you select. Your changes are only kept if you click OK.

### Inspectors

You can double click a TInspector, or right click it and choose Editors Designer, to open the inspector editor. It lists the rows of the inspector, lets you add, remove, and reorder them, and edits the kind, name, and value of each row. The Editors property in the object inspector opens the same editor.

### Pane controls

Right click a TPaneControl, or one of its panes, and choose New Pane to add a pane, Next Pane or Previous Pane to show another pane, Move Pane Left or Move Pane Right to move the active pane, or Delete Pane to delete it. You can also click the tabs and the arrows of the header to show a pane. When a control you have selected is on a pane which becomes hidden, the pane which is shown is selected instead.

### Folder views

You can double click a TFolderView, or right click it and choose Folder View Designer, to open the folder view designer. The Folders property in the object inspector opens the same designer. It shows the folders and the items inside them in a tree, lets you add, remove, and reorder them, and edits the caption, glyph, image index, and visibility of each one, the selected image of a folder, and whether an item is enabled. A preview shows the folder view as it will look. Your changes are only kept if you click OK. Right click a TFolderView and choose Next Folder or Previous Folder to show another folder, or click the headers of its folders.

### Sizing panels

You can double click a TSizingPanel, or right click it and choose Arrange controls, to arrange the controls inside it in a single row.

### Theme names

Any property named ThemeName shows a drop down list of the themes available to the controls, so you don't need to remember their names.

### Colors

Every TColor property in the object inspector uses TAdvancedColorDialog when you click its ellipsis button, in place of the color dialog of the system. The dialog lets you pick a color using hue, saturation, and lightness or red, green, and blue, choose from a grid of common colors, and type the color as text. The row of custom colors along the bottom is saved in the configuration folder of the IDE, so your favorite colors are there every time you need them.

## New Forms

The package adds two kinds of form you can add to your projects. Choose File, New, and you will find them in the Codebot Form category:

| Form | Description |
| --- | --- |
| Render Form | A TSurfaceForm, which can draw on a surface and supports themes. |
| Banner Form | A TBannerForm, which has a header and footer you can customize. |

If you want to add your own kinds of form to the IDE in the same way, you can call RegisterForm from Codebot.Design.Forms in the Register procedure of your own design time package.

## Units

| Unit | Description |
| --- | --- |
| Codebot.Design.Registration | Registers the components, their editors, and the new kinds of form. |
| Codebot.Design.Editors | Contains the property and component editors. |
| Codebot.Design.Forms | Contains RegisterForm, which adds a kind of form to the IDE. |
| Codebot.Design.ImageListEditor | Contains the image strip editor. |
| Codebot.Design.SurfaceBitmapEditor | Contains the image editor. |
| Codebot.Design.TextStorageEditor | Contains the text storage editor. |
| Codebot.Design.InspectorEditor | Contains the editor of the rows of an inspector. |
| Codebot.Design.FolderViewEditor | Contains the folder view designer. |
