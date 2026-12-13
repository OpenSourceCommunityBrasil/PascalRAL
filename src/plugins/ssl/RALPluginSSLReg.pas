/// Registers the TLS plugin in the IDE.
unit RALPluginSSLReg;

{$I ..\..\core\PascalRAL.inc}

interface

uses
  {$IFDEF FPC}
  LResources,
  {$ENDIF}
  Classes,
  RALSSLPlugin;

/// Registers the components of the package.
procedure Register;

implementation

procedure Register;
begin
  RegisterComponents('RAL - Plugins', [TRALSSLPlugin, TRALSSLClientPlugin]);
end;

{$IFDEF FPC}
initialization
{$I ralpluginsslpackage.lrs}
{$ENDIF}

end.
