/// Unit that register RAL Sagui Engine components in the IDE
unit RALSaguiReg;

interface

uses
  {$IFDEF FPC}
  LResources,
  {$ENDIF}
  Classes,
  RALSaguiServer;

/// Registers the Sagui components.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabServer, [TRALSaguiServer]);
end;

{$IFDEF FPC}
initialization
{$I SaguiRAL.lrs}
{$ENDIF}

end.
