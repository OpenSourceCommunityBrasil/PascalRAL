/// Registers the authentication components in the IDE.
unit RALPluginAuthReg;

{$I ..\..\core\PascalRAL.inc}

interface

uses
  {$IFDEF FPC}
  LResources,
  {$ENDIF}
  Classes,
  RALAuthentication, RALDigest, RALOAuth2, RALAuthorization, RALOIDC;

/// Registers the components of the package.
procedure Register;

implementation

uses
  RALConsts;

procedure Register;
begin
  RegisterComponents(cRALTabServerPlugins, [TRALServerBasicAuth, TRALServerJWTAuth,
    TRALServerDigest, TRALServerOAuth2, TRALAuthorizationPlugin, TRALOIDCLogin]);
  RegisterComponents(cRALTabClientPlugins, [TRALClientBasicAuth, TRALClientJWTAuth,
    TRALClientDigest, TRALClientOAuth2, TRALOAuth2Loopback, TRALClientOIDCAuth]);
end;

{$IFDEF FPC}
initialization
{$I ralpluginauthpackage.lrs}
{$ENDIF}

end.
