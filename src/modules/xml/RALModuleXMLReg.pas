/// Registers the XML storage link in the IDE.
unit RALModuleXMLReg;

{$I ..\..\core\PascalRAL.inc}

interface

uses
  {$IFDEF FPC}
  LResources,
  {$ENDIF}
  Classes, SysUtils,
  RALStorageXML;

/// Puts TRALStorageXMLLink on the RAL - Storage palette.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabStorage, [TRALStorageXMLLink]);
end;

{$IFDEF FPC}
initialization
{$I ralmodulexmlpackage.lrs}
{$ENDIF}

end.
