/// Registers the Redis client, Sentinel, subscriber and store in the IDE.
unit RALStoreRedisReg;

{$I ..\..\core\PascalRAL.inc}

interface

uses
  {$IFDEF FPC}
  LResources,
  {$ENDIF}
  Classes,
  RALRedisClient, RALRedisSentinel, RALRedisSubscriber, RALRedisStore;

/// Registers the components of the package.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabClient, [TRALRedisClient]);
  RegisterComponents(cRALTabClientPlugins, [TRALRedisSubscriber]);
  RegisterComponents(cRALTabStandalone, [TRALRedisStore, TRALRedisSentinel]);
end;

{$IFDEF FPC}
initialization
{$I ralstoreredispackage.lrs}
{$ENDIF}

end.
