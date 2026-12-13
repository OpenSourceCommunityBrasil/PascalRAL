/// Registers the FastCGI engine components in the IDE.
unit RALFastCGIReg;

interface

uses
  {$IFDEF FPC}
  LResources,
  {$ENDIF}
  Classes,
  RALFastCGIServer;

/// Registers the FastCGI components.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabServer, [TRALFastCGIServer]);
end;

{$IFDEF FPC}
initialization
{$I fastcgiral.lrs}
{$ENDIF}

end.
