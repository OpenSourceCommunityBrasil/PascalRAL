{ RALMigRDWTLS - written by the PascalRAL migrator.

  The certificate of the REST DataWare server is in properties of the server; in
  RAL it is a TRALSSLPlugin, the same for every engine. RDWTLS(Server) keeps the
  properties your code sets and moves them to the plugin, which is on while there
  are a certificate and a key. Set them before activating the server. }
unit RALMigRDWTLS;

{$IFDEF FPC}
  {$MODE DELPHI}
  {$H+}
{$ENDIF}

interface

uses
  Classes, SysUtils,
  RALServer, RALSSLPlugin;

type
  /// The certificate of one server.
  TRALMigRDWTLS = class(TComponent)
  private
    FRootCertFile: string;
    function GetCertFile: string;
    function GetPrivateKeyFile: string;
    function GetPrivateKeyPassword: string;
    function GetSecure: Boolean;
    procedure SetCertFile(const AValue: string);
    procedure SetPrivateKeyFile(const AValue: string);
    procedure SetPrivateKeyPassword(const AValue: string);
    procedure Switch;
  public
    /// The TLS plugin of the server, created switched off when there is none.
    function Plugin: TRALSSLPlugin;
    /// Whether the server answers https.
    property Secure: Boolean read GetSecure;
    property SSLCertFile: string read GetCertFile write SetCertFile;
    property SSLPrivateKeyFile: string read GetPrivateKeyFile write SetPrivateKeyFile;
    property SSLPrivateKeyPassword: string read GetPrivateKeyPassword write SetPrivateKeyPassword;
    { Kept for the code that reads it. The certificates between yours and the root
      go in SSLCertFile, after yours. }
    property SSLRootCertFile: string read FRootCertFile write FRootCertFile;
  end;

/// The certificate of AServer.
function RDWTLS(AServer: TRALServer): TRALMigRDWTLS;

implementation

function RDWTLS(AServer: TRALServer): TRALMigRDWTLS;
var
  vInt: Integer;
begin
  for vInt := 0 to AServer.ComponentCount - 1 do
    if AServer.Components[vInt] is TRALMigRDWTLS then
    begin
      Result := TRALMigRDWTLS(AServer.Components[vInt]);
      Exit;
    end;
  Result := TRALMigRDWTLS.Create(AServer);
end;

{ TRALMigRDWTLS }

function TRALMigRDWTLS.Plugin: TRALSSLPlugin;

  function FindIn(AOwner: TComponent): TRALSSLPlugin;
  var
    vInt: Integer;
  begin
    Result := nil;
    if AOwner = nil then
      Exit;
    for vInt := 0 to AOwner.ComponentCount - 1 do
      if (AOwner.Components[vInt] is TRALSSLPlugin) and
         (TRALSSLPlugin(AOwner.Components[vInt]).Server = Owner) then
      begin
        Result := TRALSSLPlugin(AOwner.Components[vInt]);
        Exit;
      end;
  end;

begin
  Result := FindIn(Owner.Owner);
  if Result = nil then
    Result := FindIn(Self);
  if Result = nil then
  begin
    Result := TRALSSLPlugin.Create(Self);
    Result.Enabled := False;
    Result.Server := TRALServer(Owner);
  end;
end;

procedure TRALMigRDWTLS.Switch;
var
  vPlugin: TRALSSLPlugin;
begin
  vPlugin := Plugin;
  vPlugin.Enabled := (vPlugin.CertFile <> '') and (vPlugin.KeyFile <> '');
end;

function TRALMigRDWTLS.GetCertFile: string;
begin
  Result := string(Plugin.CertFile);
end;

function TRALMigRDWTLS.GetPrivateKeyFile: string;
begin
  Result := string(Plugin.KeyFile);
end;

function TRALMigRDWTLS.GetPrivateKeyPassword: string;
begin
  Result := string(Plugin.KeyPassword);
end;

function TRALMigRDWTLS.GetSecure: Boolean;
begin
  Result := Plugin.Enabled;
end;

procedure TRALMigRDWTLS.SetCertFile(const AValue: string);
begin
  Plugin.CertFile := AValue;
  Switch;
end;

procedure TRALMigRDWTLS.SetPrivateKeyFile(const AValue: string);
begin
  Plugin.KeyFile := AValue;
  Switch;
end;

procedure TRALMigRDWTLS.SetPrivateKeyPassword(const AValue: string);
begin
  Plugin.KeyPassword := AValue;
end;

end.
