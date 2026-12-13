/// Registers the WebSocket components in the IDE.
unit RALModuleWebSocketReg;

{$I ..\..\core\PascalRAL.inc}

interface

uses
  {$IFDEF FPC}
  LResources,
  {$ENDIF}
  Classes,
  RALWebSocketServer, RALWebSocketClient, RALWebSocketHub, RALWebSocketHubClient;

/// Registers the components of the package.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabModules, [TRALWebSocketModule, TRALHubModule]);
  RegisterComponents(cRALTabClient, [TRALWebSocketClient, TRALHubClient]);
end;

{$IFDEF FPC}
initialization
{$I ralmodulewebsocketpackage.lrs}
{$ENDIF}

end.
