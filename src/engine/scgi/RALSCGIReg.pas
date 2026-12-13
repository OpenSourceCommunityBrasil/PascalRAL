/// Registers the SCGI engine components in the IDE.
unit RALSCGIReg;

interface

uses
  {$IFDEF FPC}
  LResources,
  {$ENDIF}
  Classes,
  RALSCGIServer;

/// Registers the SCGI components.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabServer, [TRALSCGIServer]);
end;

{$IFDEF FPC}
initialization
{$I scgiral.lrs}
{$ENDIF}

end.
