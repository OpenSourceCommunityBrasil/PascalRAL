/// Registers the LiveBindings components in the IDE (Delphi XE3 and later).
unit RALClientLiveBindingsReg;

interface

uses
  System.Classes,
  RALLiveBindings;

/// Registers the components of the package.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabClientPlugins, [TRALJSONBindSourceAdapter]);
end;

end.
