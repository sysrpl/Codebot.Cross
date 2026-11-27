{ This file was automatically created by Lazarus. Do not edit!
  This source is only used to compile and install the package.
  }

unit CodebotControlsDesignPackage;

{$warn 5023 off : no warning about unused units}
interface

uses
  Codebot.Design.Registration, Codebot.Design.Editors, Codebot.Design.Forms,
  Codebot.Design.ImageListEditor, Codebot.Design.SurfaceBitmapEditor,
  Codebot.Design.TextStorageEditor, Codebot.Design.InspectorEditor,
  Codebot.Design.FolderViewEditor, LazarusPackageIntf;

implementation

procedure Register;
begin
  RegisterUnit('Codebot.Design.Registration',
    @Codebot.Design.Registration.Register);
end;

initialization
  RegisterPackage('codebot_controls_design', @Register);
end.
