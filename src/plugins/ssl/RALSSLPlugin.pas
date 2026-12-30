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
  Classes, SysUtils, TypInfo,
  RALTypes, RALServer, RALPlugin, RALClient, RALTLSLayer, RALTLS, RALTLSTerminator, RALRSA;

type
  /// The error of the plugin, with the reason in the text.
  ERALSSLPlugin = class(ERALTLSError);

  { A server's TLS profile: certificate (files or PEM text), lowest version
    and key exchange groups. }
  TRALSSLPlugin = class(TRALPlugin, IRALTLSLayer)
  private
    FClientCAFile: StringRAL;
    FRequireClientCert: boolean;
    FSNICertificates: TStrings;
    FCertFile: StringRAL;
    FCertPEM: StringRAL;
    FGroups: StringRAL;
    FKeyFile: StringRAL;
    FKeyPassword: StringRAL;
    FKeyPEM: StringRAL;
    FMinVersion: TRALTLSVersion;
    FTerminator: TRALTLSTerminator;

    procedure AttachTo(ALayer: IRALTLSLayer);
    procedure CheckLibrary;
    procedure SetSNICertificates(AValue: TStrings);
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    procedure ServerActivating; override;
    procedure ServerDeactivating; override;

    { A new server context of this profile that offers AALPN; the caller frees
      it. nil while the plugin is off }
    function CreateNativeContext(const AALPN: StringRAL): TObject;
    /// IRALTLSLayer: the plugin's switch.
    function TLSLayerEnabled: boolean;
    /// IRALTLSLayer: the client behind a terminated connection.
    function TLSLayerPeer(ABackendPort: IntegerRAL; out AAddress: StringRAL;
      out APort: IntegerRAL): boolean;
    /// IRALTLSLayer: ends TLS on APort and forwards to the engine on ABackendPort.
    function TLSLayerTerminate(APort, ABackendPort: IntegerRAL;
      const AALPN: StringRAL): boolean;
    /// IRALTLSLayer: stops the terminator.
    procedure TLSLayerUnterminate;
    /// IRALTLSLayer: the terminator takes the profile of now for new connections.
    procedure TLSLayerReload;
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
    { Mutual TLS: the PEM file of the CAs the client certificates must come
      from. With it the server asks the client for a certificate (refusing
      the handshake without one when RequireClientCert). Served by the TLS of
      RALNetPackage (NgHttp2, the terminator, MQTT, mail, balancer); the
      engines that take files only (Indy, fpHTTP, mORMot2) do not ask }
    property ClientCAFile: StringRAL read FClientCAFile write FClientCAFile;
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
    /// Whether a client without a certificate is refused (with ClientCAFile).
    property RequireClientCert: boolean read FRequireClientCert write FRequireClientCert default False;
    { More identities by SNI, one per line: name=certfile,keyfile ('*.example.com'
      covers one level). The certificate of CertFile answers every other name.
      Same engines as ClientCAFile }
    property SNICertificates: TStrings read FSNICertificates write SetSNICertificates;
  end;

  { A client's TLS profile: the CAs it trusts, the certificate it shows (mutual
    TLS) and the lowest version. Linked to a client (Client), it is the client's
    TLS for the engines that support it (Indy, fpHTTP, mORMot2, NgHttp2): the
    server certificate is checked against these CAs and the host name, unless a
    pin or OnValidateServerCert decides. Enabled False leaves the engine with
    its own rules. }
  TRALSSLClientPlugin = class(TComponent, IRALTLSClientLayer)
  private
    FCAFile: StringRAL;
    FCAPEM: StringRAL;
    FCertFile: StringRAL;
    FCertPEM: StringRAL;
    FClient: TComponent;
    FClientSSL: TRALClientSSL;
    FEnabled: boolean;
    FKeyFile: StringRAL;
    FKeyPassword: StringRAL;
    FKeyPEM: StringRAL;
    FMinVersion: TRALTLSVersion;
    FUseSystemCAs: boolean;

    procedure SetClient(AValue: TComponent);
  protected
    procedure Notification(AComponent: TComponent; AOperation: TOperation); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    /// IRALTLSClientLayer: gives a client context the CAs, certificate and version.
    procedure ConfigureClientContext(AContext: TObject);
    /// IRALTLSClientLayer: the plugin's switch.
    function TLSClientEnabled: boolean;
    /// IRALTLSClientLayer: the profile as files, False for PEM text.
    function TLSClientFiles(out ACAFile, ACertFile, AKeyFile,
      AKeyPassword: StringRAL; out AMinTLS13: boolean): boolean;
    /// IRALTLSClientLayer: changes when the profile changes.
    function TLSClientKey: StringRAL;
  published
    /// CA certificates to trust, PEM file (besides the system's when UseSystemCAs).
    property CAFile: StringRAL read FCAFile write FCAFile;
    /// CA certificates to trust, as PEM text.
    property CAPEM: StringRAL read FCAPEM write FCAPEM;
    /// Client certificate chain in PEM, as a file (with KeyFile).
    property CertFile: StringRAL read FCertFile write FCertFile;
    /// Client certificate chain as PEM text (with KeyPEM); wins over the files.
    property CertPEM: StringRAL read FCertPEM write FCertPEM;
    { The component this plugin is the TLS of: a TRALClient or a client of
      RALNetPackage (MQTT, WebSocket, mail, Redis), anything with an SSL property. }
    property Client: TComponent read FClient write SetClient;
    /// Whether the plugin is the client's TLS.
    property Enabled: boolean read FEnabled write FEnabled default True;
    /// Private key of the client certificate, PEM file.
    property KeyFile: StringRAL read FKeyFile write FKeyFile;
    /// Password of an encrypted KeyFile.
    property KeyPassword: StringRAL read FKeyPassword write FKeyPassword;
    /// Private key of the client certificate as PEM text.
    property KeyPEM: StringRAL read FKeyPEM write FKeyPEM;
    /// Lowest TLS version accepted (TLS 1.2 by default).
    property MinVersion: TRALTLSVersion read FMinVersion write FMinVersion default mtv12;
    /// Trusts the system's CAs too (default), not only CAFile and CAPEM.
    property UseSystemCAs: boolean read FUseSystemCAs write FUseSystemCAs default True;
  end;

implementation

{ TRALSSLPlugin }

constructor TRALSSLPlugin.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FMinVersion := mtv12;
  FSNICertificates := TStringList.Create;
end;

destructor TRALSSLPlugin.Destroy;
begin
  TLSLayerUnterminate;
  AttachTo(nil);
  inherited Destroy;
  FSNICertificates.Free;
end;

procedure TRALSSLPlugin.SetSNICertificates(AValue: TStrings);
begin
  FSNICertificates.Assign(AValue);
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
  TLSLayerUnterminate;
  { stays attached: a switch turned off while stopped must still be heard
    when the server starts again (a disabled plugin is not notified) }
  inherited ServerDeactivating;
end;

function TRALSSLPlugin.TLSLayerEnabled: boolean;
begin
  Result := Enabled;
end;

function TRALSSLPlugin.TLSLayerPeer(ABackendPort: IntegerRAL;
  out AAddress: StringRAL; out APort: IntegerRAL): boolean;
var
  vTerminator: TRALTLSTerminator;
begin
  vTerminator := FTerminator;
  Result := (vTerminator <> nil) and
    vTerminator.PeerOf(ABackendPort, AAddress, APort);
end;

function TRALSSLPlugin.TLSLayerTerminate(APort, ABackendPort: IntegerRAL;
  const AALPN: StringRAL): boolean;
begin
  Result := False;
  if not Enabled then
    Exit;
  TLSLayerUnterminate;
  CheckLibrary;
  FTerminator := TRALTLSTerminator.Create(Self);
  try
    FTerminator.ALPN := AALPN;
    FTerminator.BackendHost := '127.0.0.1';
    FTerminator.Start('', APort, ABackendPort);
    Result := True;
  except
    FreeAndNil(FTerminator);
    raise;
  end;
end;

procedure TRALSSLPlugin.TLSLayerReload;
begin
  if FTerminator <> nil then
    FTerminator.ReloadContext;
end;

procedure TRALSSLPlugin.TLSLayerUnterminate;
begin
  FreeAndNil(FTerminator);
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
    Result := '';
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
  vInt, vPos: Integer;
  vLine, vValue: string;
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
    for vInt := 0 to FSNICertificates.Count - 1 do
    begin
      vLine := FSNICertificates.Names[vInt];
      vValue := FSNICertificates.ValueFromIndex[vInt];
      vPos := Pos(',', vValue);
      if (vLine = '') or (vPos = 0) then
        raise ERALSSLPlugin.Create('SNICertificates: use name=certfile,keyfile');
      vContext.AddCertificate(StringRAL(Trim(vLine)), StringRAL(Trim(Copy(vValue, 1, vPos - 1))),
        StringRAL(Trim(Copy(vValue, vPos + 1, MaxInt))), FKeyPassword);
    end;
    if FClientCAFile <> '' then
      vContext.RequestClientCertificate(FRequireClientCert, FClientCAFile)
    else if FRequireClientCert then
      raise ERALSSLPlugin.Create('RequireClientCert needs ClientCAFile');
  except
    vContext.Free;
    raise;
  end;
  Result := vContext;
end;

{ TRALSSLClientPlugin }

constructor TRALSSLClientPlugin.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FEnabled := True;
  FMinVersion := mtv12;
  FUseSystemCAs := True;
end;

destructor TRALSSLClientPlugin.Destroy;
begin
  SetClient(nil);
  inherited Destroy;
end;

procedure TRALSSLClientPlugin.ConfigureClientContext(AContext: TObject);
var
  vContext: TRALTLSContext;
begin
  vContext := AContext as TRALTLSContext;
  vContext.SetMinVersion(FMinVersion);
  if FUseSystemCAs or ((FCAFile = '') and (FCAPEM = '')) then
    vContext.LoadSystemCAs;
  if FCAFile <> '' then
    vContext.LoadCAFile(FCAFile);
  vContext.LoadCAPEM(FCAPEM);
  if FCertPEM <> '' then
    vContext.UseCertificatePEM(FCertPEM, FKeyPEM)
  else if FCertFile <> '' then
    vContext.UseCertificateFiles(FCertFile, FKeyFile, FKeyPassword);
end;

procedure TRALSSLClientPlugin.Notification(AComponent: TComponent;
  AOperation: TOperation);
begin
  inherited Notification(AComponent, AOperation);
  if (AOperation = opRemove) and (AComponent = FClient) then
  begin
    FClient := nil;
    FClientSSL := nil;
  end;
end;

procedure TRALSSLClientPlugin.SetClient(AValue: TComponent);
begin
  if AValue = FClient then
    Exit;
  if FClient <> nil then
  begin
    FClientSSL.TLSLayer := nil;
    FClientSSL := nil;
    FClient.RemoveFreeNotification(Self);
  end;
  FClient := AValue;
  if FClient <> nil then
  begin
    { every client component keeps its TLS options in a published SSL property }
    if IsPublishedProp(FClient, 'SSL') then
      FClientSSL := GetObjectProp(FClient, 'SSL', TRALClientSSL) as TRALClientSSL;
    if FClientSSL = nil then
    begin
      FClient := nil;
      raise ERALSSLPlugin.Create('TLS plugin: the component has no SSL property');
    end;
    FClient.FreeNotification(Self);
    FClientSSL.TLSLayer := Self;
  end;
end;

function TRALSSLClientPlugin.TLSClientEnabled: boolean;
begin
  Result := FEnabled;
end;

function TRALSSLClientPlugin.TLSClientFiles(out ACAFile, ACertFile, AKeyFile,
  AKeyPassword: StringRAL; out AMinTLS13: boolean): boolean;
begin
  ACAFile := FCAFile;
  ACertFile := FCertFile;
  AKeyFile := FKeyFile;
  AKeyPassword := FKeyPassword;
  AMinTLS13 := FMinVersion = mtv13;
  Result := (FCAPEM = '') and (FCertPEM = '') and (FKeyPEM = '');
end;

function TRALSSLClientPlugin.TLSClientKey: StringRAL;
var
  vBytes, vHash: TBytes;
  vText: UTF8String;
  vInt: Integer;
begin
  { what a connection was made under: the whole profile, hashed, since a
    reused connection must never carry the trust of another CA or the
    certificate of another client (PEM texts of the same length, or another
    key behind the same file name, must not look alike) }
  vText := UTF8Encode(FCAFile + '|' + FCAPEM + '|' + FCertFile + '|' + FCertPEM +
    '|' + FKeyFile + '|' + FKeyPEM + '|' + FKeyPassword + '|' +
    StringRAL(IntToStr(Ord(FMinVersion)) + '|' + IntToStr(Ord(FUseSystemCAs))));
  SetLength(vBytes, Length(vText));
  if Length(vText) > 0 then
    Move(vText[1], vBytes[0], Length(vText));
  vHash := RALSHA256Bytes(vBytes);
  Result := '';
  for vInt := 0 to High(vHash) do
    Result := Result + StringRAL(IntToHex(vHash[vInt], 2));
end;

end.
