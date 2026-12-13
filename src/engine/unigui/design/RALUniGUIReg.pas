{ Registers the UniGUI engine in the Delphi IDE (UniGUIRALDsgn, design time only:
  DesignIntf is the IDE's). UniGUI is Delphi only: no Lazarus package. }
unit RALUniGUIReg;

interface

uses
  Classes, DesignIntf,
  RALUniGUIServer;

{ Registers TRALUniGUIServer and hides Port, SessionTimeout and IPConfig, which
  the UniGUI application's server owns. }
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  UnlistPublishedProperty(TRALUniGUIServer, 'Port');
  UnlistPublishedProperty(TRALUniGUIServer, 'SessionTimeout');
  UnlistPublishedProperty(TRALUniGUIServer, 'IPConfig');
  RegisterComponents(cRALTabServer, [TRALUniGUIServer]);
end;

end.
