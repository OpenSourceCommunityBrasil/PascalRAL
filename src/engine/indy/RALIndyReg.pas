/// Unit that register RAL Indy Engine components in the IDE
unit RALIndyReg;

interface

uses
  {$IFDEF FPC}
  LResources,
  {$ENDIF}
  Classes,
  RALIndyServer, RALIndyClient;

/// Registers the Indy components.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabServer, [TRALIndyServer]);
end;

{$IFDEF FPC}
initialization
{$I IndyRAL.lrs}
{$ENDIF}

end.
