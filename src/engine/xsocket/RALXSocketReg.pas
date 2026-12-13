/// Registers the XSocket engine components in the IDE.
unit RALXSocketReg;

interface

uses
  Classes,
  RALXSocketServer, RALXSocketClient;

/// Registers the XSocket components.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabServer, [TRALXSocketServer]);
end;

end.
