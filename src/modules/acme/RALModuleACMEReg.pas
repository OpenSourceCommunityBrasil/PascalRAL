/// Registers the ACME module in the IDE.
unit RALModuleACMEReg;

{$I ..\..\core\PascalRAL.inc}

interface

uses
  {$IFDEF FPC}
  LResources,
  {$ENDIF}
  Classes,
  RALACMEModule;

/// Registers the components of the package.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabModules, [TRALACMEModule]);
end;

{$IFDEF FPC}
initialization
{$I ralmoduleacmepackage.lrs}
{$ENDIF}

end.
