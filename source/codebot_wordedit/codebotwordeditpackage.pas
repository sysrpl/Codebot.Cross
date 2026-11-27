{ This file was automatically created by Lazarus. Do not edit!
  This source is only used to compile and install the package.
  }

unit CodebotWordEditPackage;

{$warn 5023 off : no warning about unused units}
interface

uses
  Codebot.WordEdit.Controls, Codebot.WordEdit.Converters, Codebot.WordEdit.Dialogs,
  Codebot.WordEdit.Menus,
  LazarusPackageIntf;

implementation

procedure Register;
begin
end;

initialization
  RegisterPackage('codebot_wordedit', @Register);
end.
