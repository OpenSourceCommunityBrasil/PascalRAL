/// Registers the uwsgi engine components in the IDE.
unit RALUwsgiReg;

interface

uses
  {$IFDEF FPC}
  LResources,
  {$ENDIF}
  Classes,
  RALUwsgiServer;

/// Registers the uwsgi components.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabServer, [TRALUwsgiServer]);
end;

{$IFDEF FPC}
initialization
{$I uwsgiral.lrs}
{$ENDIF}

end.
