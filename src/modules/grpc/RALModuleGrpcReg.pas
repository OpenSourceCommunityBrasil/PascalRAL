/// Registers the gRPC components in the IDE.
unit RALModuleGrpcReg;

{$I ..\..\core\PascalRAL.inc}

interface

uses
  {$IFDEF FPC}
  LResources,
  {$ENDIF}
  Classes,
  RALGrpcModule, RALGrpcClient;

/// Registers the components of the package.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabModules, [TRALGrpcModule]);
  RegisterComponents(cRALTabClientPlugins, [TRALGrpcClient]);
end;

{$IFDEF FPC}
initialization
{$I ralmodulegrpcpackage.lrs}
{$ENDIF}

end.
