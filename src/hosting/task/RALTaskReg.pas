/// Registers TRALTask in the IDE.
unit RALTaskReg;

interface

uses
  {$IFDEF FPC}
  LResources,
  {$ENDIF}
  Classes,
  RALTask;

/// Registers TRALTask on the palette.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabStandalone, [TRALTask]);
end;

{$IFDEF FPC}
initialization
{$I ralhostingtaskpackage.lrs}
{$ENDIF}

end.
