/// Registers the Swagger module in the IDE.
unit RALModuleSwaggerReg;

{$I ..\..\core\PascalRAL.inc}

interface

uses
  {$IFDEF FPC}
  LResources,
  {$ENDIF}
  Classes,
  RALSwaggerModule;

/// Registers the components of the package.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabModules, [TRALSwaggerModule]);
end;

{$IFDEF FPC}
initialization
{$I ralmoduleswaggerpackage.lrs}
{$ENDIF}

end.
