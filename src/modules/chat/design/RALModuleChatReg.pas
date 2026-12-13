/// Registers the chat components in the IDE.
unit RALModuleChatReg;

{$I ..\..\..\core\PascalRAL.inc}

interface

uses
  {$IFDEF FPC}
  LResources,
  {$ENDIF}
  Classes,
  RALChatStore, RALChatBot, RALChatWebhook, RALChatGateway, RALChatFlow;

/// Registers the components of the package.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabStandalone, [TRALChatBot, TRALChatStore, TRALChatFlow]);
  RegisterComponents(cRALTabModules, [TRALChatWebhookModule]);
  RegisterComponents(cRALTabClientPlugins, [TRALChatGateway]);
end;

{$IFDEF FPC}
initialization
{$I ralmodulechatdsgn.lrs}
{$ENDIF}

end.
