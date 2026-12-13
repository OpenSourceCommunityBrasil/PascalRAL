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

procedure Register;
begin
  RegisterComponents('RAL - Modules', [TRALACMEModule]);
end;

end.
