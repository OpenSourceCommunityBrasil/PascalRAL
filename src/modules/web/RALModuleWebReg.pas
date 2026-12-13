/// Registers the components of the web package in the IDE.
unit RALModuleWebReg;

{$I ..\..\core\PascalRAL.inc}

interface

uses
  {$IFDEF FPC}
  LResources,
  {$ENDIF}
  Classes,
  RALWebModule, RALTemplate, RALViewModule, RALCSRF, RALUploadScan, RALClamAV;

/// Registers the components of the package.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabModules, [TRALWebModule, TRALViewModule]);
  RegisterComponents(cRALTabStandalone, [TRALMustacheEngine, TRALClamAVScanner]);
  RegisterComponents(cRALTabServerPlugins, [TRALCSRFPlugin, TRALUploadScanPlugin]);
end;

{$IFDEF FPC}
initialization
{$I ralmodulewebpackage.lrs}
{$ENDIF}

end.
