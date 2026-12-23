/// Registers the ISAPI and Apache module engine components in the IDE.
unit RALWebBrokerReg;

interface

uses
  {$IFDEF FPC}
  LResources,
  {$ENDIF}
  Classes,
  {$IFDEF FPC}
  RALWebModuleServer,
  {$ENDIF}
  RALWebBrokerServer;

/// Registers the WebBroker components.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabServer, [TRALWebBrokerServer{$IFDEF FPC}, TRALWebModuleServer{$ENDIF}]);
end;

{$IFDEF FPC}
initialization
{$I webbrokerral.lrs}
{$ENDIF}

end.
