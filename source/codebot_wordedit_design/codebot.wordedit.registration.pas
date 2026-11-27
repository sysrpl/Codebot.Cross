(********************************************************)
(*                                                      *)
(*  Codebot Pascal Library                              *)
(*  http://cross.codebot.org                            *)
(*  Modified October 2026                               *)
(*                                                      *)
(********************************************************)

unit Codebot.WordEdit.Registration;

{$i ../codebot_wordedit/wordedit.inc}

interface

uses
  Classes,
  Codebot.WordEdit.Controls,
  Codebot.WordEdit.Menus;

procedure Register;

implementation

{$r palette_icons.res}

procedure Register;
begin
  { Components }
  RegisterComponents('Codebot Word Edit', [TWordEdit, TWordEditMenu]);
end;

end.
