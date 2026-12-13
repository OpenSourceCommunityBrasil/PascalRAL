/// Registers the bridge between the event bus and MQTT in the IDE.
unit RALEventBusMQTTReg;

interface

uses
  {$IFDEF FPC}
  LResources,
  {$ENDIF}
  Classes,
  RALEventBusMQTT;

/// Registers TRALEventBusMQTT on the palette.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabClientPlugins, [TRALEventBusMQTT]);
end;

{$IFDEF FPC}
initialization
{$I ralmoduleeventbusmqttpackage.lrs}
{$ENDIF}

end.
