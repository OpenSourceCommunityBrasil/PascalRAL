/// Registers the SignalR components in the IDE.
unit RALModuleSignalRReg;

{$I ..\..\core\PascalRAL.inc}

interface

uses
  {$IFDEF FPC}
  LResources,
  {$ENDIF}
  Classes,
  RALSignalR;

/// Registers the components of the package.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabModules, [TRALSignalRModule]);
end;

{$IFDEF FPC}
initialization
{$I ralmodulesignalrpackage.lrs}
{$ENDIF}

end.
