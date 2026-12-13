/// Registers the in-memory engine components in the IDE.
unit RALInProcReg;

interface

uses
  {$IFDEF FPC}
  LResources,
  {$ENDIF}
  Classes,
  RALInProc;

/// Registers the InProc components.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabServer, [TRALInProcServer]);
end;

{$IFDEF FPC}
initialization
{$I inprocral.lrs}
{$ENDIF}

end.
