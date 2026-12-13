/// Registers the ACME module in the IDE.
unit RALModuleACMEReg;

{$I ..\..\core\PascalRAL.inc}

interface

uses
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

end.
