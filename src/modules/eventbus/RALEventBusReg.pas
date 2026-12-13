/// Registers the event bus in the IDE.
unit RALEventBusReg;

interface

uses
  {$IFDEF FPC}
  LResources,
  {$ENDIF}
  Classes,
  RALEventBus;

/// Registers TRALEventBus on the palette.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabStandalone, [TRALEventBus]);
end;

{$IFDEF FPC}
initialization
{$I ralmoduleeventbuspackage.lrs}
{$ENDIF}

end.
