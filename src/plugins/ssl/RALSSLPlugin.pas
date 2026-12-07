{ The TLS plugin: one TLS profile for the servers of RAL (PLANO_SSL_UNIFICADO).
  Linked to a server, it is the server's TLS: the engine that finds it asks it
  for its context and ignores its own SSL properties; Enabled False turns the
  engine's HTTPS off whatever the engine was given. A server with no plugin
  serves what its own SSL says, as before. This first step serves the engines
  that already run on RAL's own TLS (NgHttp2); the adapters of the others
  follow in their packages. }
unit RALSSLPlugin;

{$I ..\..\core\PascalRAL.inc}

interface

uses
  Classes, SysUtils,
  RALTypes, RALServer, RALPlugin, RALTLSLayer, RALTLS;

type
  /// The error of the plugin, with the reason in the text.
  ERALSSLPlugin = class(ERALTLSError);

  { A server's TLS profile: certificate (files or PEM text), lowest version
    and key exchange groups. }
  TRALSSLPlugin = class(TRALPlugin, IRALTLSLayer)
  private
    FCertFile: StringRAL;
    FCertPEM: StringRAL;
    FGroups: StringRAL;
    FKeyFile: StringRAL;
    FKeyPassword: StringRAL;
    FKeyPEM: StringRAL;
    FMinVersion: TRALTLSVersion;

    procedure AttachTo(ALayer: IRALTLSLayer);
    procedure CheckLibrary;
  protected
    procedure ServerActivating; override;
    procedure ServerDeactivating; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    { A new server context of this profile that offers AALPN; the caller frees
      it. nil while the plugin is off }
    function CreateNativeContext(const AALPN: StringRAL): TObject;
    /// IRALTLSLayer: the plugin's switch.
    function TLSLayerEnabled: boolean;
    /// IRALTLSLayer: the profile as files, False for PEM text.
    function TLSLayerFiles(out ACertFile, AKeyFile,
      AKeyPassword: StringRAL; out AMinTLS13: boolean): boolean;
    /// IRALTLSLayer: the profile as PEM text.
    function TLSLayerPEM(out ACertPEM, AKeyPEM,
      AKeyPassword: StringRAL): boolean;
  published
    /// Certificate chain in PEM, as a file (with KeyFile).
    property CertFile: StringRAL read FCertFile write FCertFile;
    /// Certificate chain as PEM text (with KeyPEM); wins over the files.
    property CertPEM: StringRAL read FCertPEM write FCertPEM;
    { Key exchange groups in order of preference ('X25519MLKEM768:X25519');
      empty keeps the library's own list }
    property Groups: StringRAL read FGroups write FGroups;
    /// Private key in PEM, as a file.
    property KeyFile: StringRAL read FKeyFile write FKeyFile;
    /// Password of an encrypted KeyFile.
    property KeyPassword: StringRAL read FKeyPassword write FKeyPassword;
    /// Private key as PEM text.
    property KeyPEM: StringRAL read FKeyPEM write FKeyPEM;
    /// Lowest TLS version accepted (TLS 1.2 by default).
    property MinVersion: TRALTLSVersion read FMinVersion write FMinVersion default mtv12;
  end;

implementation

{ TRALSSLPlugin }

constructor TRALSSLPlugin.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FMinVersion := mtv12;
end;

destructor TRALSSLPlugin.Destroy;
begin
  AttachTo(nil);
  inherited Destroy;
end;

procedure TRALSSLPlugin.AttachTo(ALayer: IRALTLSLayer);
begin
  if Server is TRALServer then
    TRALServer(Server).TLSLayer := ALayer;
end;

procedure TRALSSLPlugin.CheckLibrary;
begin
  if not RALTLSAvailable then
    raise ERALSSLPlugin.Create('TLS plugin: OpenSSL was not found (' +
      string(RALTLSLibraryInfo) + ')');
end;

procedure TRALSSLPlugin.ServerActivating;
begin
  inherited ServerActivating;
  if Enabled then
  begin
    CheckLibrary;
    if (FCertPEM = '') and (FCertFile = '') then
      raise ERALSSLPlugin.Create('TLS plugin: no certificate (CertFile or CertPEM)');
  end;
  AttachTo(Self);
end;

procedure TRALSSLPlugin.ServerDeactivating;
begin
  { stays attached: a switch turned off while stopped must still be heard
    when the server starts again (a disabled plugin is not notified) }
  inherited ServerDeactivating;
end;

function TRALSSLPlugin.TLSLayerEnabled: boolean;
begin
  Result := Enabled;
end;

function TRALSSLPlugin.TLSLayerFiles(out ACertFile, AKeyFile,
  AKeyPassword: StringRAL; out AMinTLS13: boolean): boolean;
begin
  ACertFile := FCertFile;
  AKeyFile := FKeyFile;
  AKeyPassword := FKeyPassword;
  AMinTLS13 := FMinVersion = mtv13;
  Result := (FCertPEM = '') and (FCertFile <> '');
end;

function TRALSSLPlugin.TLSLayerPEM(out ACertPEM, AKeyPEM,
  AKeyPassword: StringRAL): boolean;

  function ReadText(const AFile: StringRAL): StringRAL;
  var
    vStream: TFileStream;
  begin
    vStream := TFileStream.Create(string(AFile), fmOpenRead or fmShareDenyNone);
    try
      SetLength(Result, vStream.Size);
      if Length(Result) > 0 then
        vStream.ReadBuffer(Pointer(Result)^, Length(Result));
    finally
      vStream.Free;
    end;
  end;

begin
  AKeyPassword := FKeyPassword;
  if FCertPEM <> '' then
  begin
    ACertPEM := FCertPEM;
    AKeyPEM := FKeyPEM;
  end
  else if FCertFile <> '' then
  begin
    ACertPEM := ReadText(FCertFile);
    AKeyPEM := ReadText(FKeyFile);
  end
  else
  begin
    ACertPEM := '';
    AKeyPEM := '';
  end;
  Result := ACertPEM <> '';
end;

function TRALSSLPlugin.CreateNativeContext(const AALPN: StringRAL): TObject;
var
  vContext: TRALTLSContext;
begin
  Result := nil;
  if not Enabled then
    Exit;
  CheckLibrary;
  vContext := TRALTLSContext.Create(mtrServer);
  try
    vContext.SetMinVersion(FMinVersion);
    if FGroups <> '' then
      vContext.Groups := FGroups;
    vContext.ALPN := AALPN;
    if FCertPEM <> '' then
      vContext.UseCertificatePEM(FCertPEM, FKeyPEM)
    else
      vContext.UseCertificateFiles(FCertFile, FKeyFile, FKeyPassword);
  except
    vContext.Free;
    raise;
  end;
  Result := vContext;
end;

end.
