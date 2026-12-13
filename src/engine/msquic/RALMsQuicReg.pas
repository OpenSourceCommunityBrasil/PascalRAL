/// Unit that register RAL QUIC Engine components in the IDE
unit RALMsQuicReg;

interface

uses
  {$IFDEF FPC}
  LResources,
  {$ENDIF}
  Classes,
  RALMsQuicServer;

/// Registers the MsQuic components.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabServer, [TRALMsQuicServer]);
end;

{$IFDEF FPC}
initialization
{$I MsQuicRAL.lrs}
{$ENDIF}

end.
