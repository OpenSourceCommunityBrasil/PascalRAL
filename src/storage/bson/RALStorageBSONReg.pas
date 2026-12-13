/// Unit that register BSON Storage component in the IDE
unit RALStorageBSONReg;

{$I ..\..\core\PascalRAL.inc}

interface

uses
  {$IFDEF FPC}
  LResources,
  {$ENDIF}
  Classes, SysUtils,
  RALStorageBSON;

/// Registers the BSON storage on the palette.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabStorage, [TRALStorageBSONLink]);
end;

{$IFDEF FPC}
initialization
{$I ralstoragebsonpackage.lrs}
{$ENDIF}

end.
