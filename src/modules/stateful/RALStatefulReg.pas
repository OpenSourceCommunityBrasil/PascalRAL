/// Registers the stateful module in the IDE.
unit RALStatefulReg;

interface

uses
  {$IFDEF FPC}
  LResources,
  {$ENDIF}
  Classes,
  RALStatefulModule;

/// Registers TRALStatefulModule on the palette.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabModules, [TRALStatefulModule]);
end;

{$IFDEF FPC}
initialization
{$I ralmodulestatefulpackage.lrs}
{$ENDIF}

end.
