/// Registers the job queue component in the IDE.
unit RALJobQueueReg;

interface

uses
  {$IFDEF FPC}
  LResources,
  {$ENDIF}
  Classes,
  RALJobQueue;

/// Registers TRALJobQueue on the palette.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabServerPlugins, [TRALJobQueue]);
end;

{$IFDEF FPC}
initialization
{$I ralhostingjobqueuepackage.lrs}
{$ENDIF}

end.
