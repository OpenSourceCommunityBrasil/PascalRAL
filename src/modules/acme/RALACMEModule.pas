unit RALACMEModule;

{$I ..\..\core\PascalRAL.inc}
{$IFDEF CPUX86_64}
{$DEFINE CPUX64}
{$ENDIF}

interface

uses
  Classes,
  SysUtils,
  RALACMECommon,
  RALACMECrypto,
  RALACMEHttp, RALTypes, RALExceptions, RALClient, RALServer, RALRoutes, RALRequest,
  RALResponse, RALParams, RALMIMETypes, RALSSLPlugin, SyncObjs;

type
  TRALACMEEnvironment = (aeStaging, aeProduction);
  TRALACMELogEvent = procedure(
    Sender: TObject;
    const Text: string
  ) of object;
  { Gets and renews the certificate of a server from an ACME authority (Let's
    Encrypt) by itself: the module answers the HTTP-01 challenge on
    /.well-known/acme-challenge/<token> of the linked Server (which must be
    reachable on port 80), asks the CA through a TRALClient, and points the TLS
    plugin at the new files. }
  TRALACMEModule = class(TRALModuleRoutes)
  private
    FEmail: string;
    FStoragePath: string;
    FClient: TRALClient;
    FEngineType: string;
    FTLSPlugin: TRALSSLPlugin;
    FChallenges: TStringList;
    FLock: TCriticalSection;
    FOnCertificate: TNotifyEvent;
    FDomains: TStringList;
    FEnvironment: TRALACMEEnvironment;
    FAcceptTerms: Boolean;
    FBusy: Boolean;
    FTimeoutSeconds: Integer;
    FOnLog: TRALACMELogEvent;
    FLastOutput: string;
    FCertificateFile: string;
    FPrivateKeyFile: string;
    Crypto: TRALACMECrypto;
    Http: TRALACMEHttp;
    AccountKey: RawByteString;
    AccountURL: string;
    NewNonceURL: string;
    Nonce: string;
    Started: UInt64;
    procedure SetClient(Value: TRALClient);
    procedure SetTLSPlugin(Value: TRALSSLPlugin);
    procedure ChallengeReply(ARequest: TRALRequest; AResponse: TRALResponse);
    procedure CreateRoutes;
    procedure SetDomains(Value: TStrings);
    function GetDomains: TStrings;
    procedure SetDomain(const AValue: StringRAL); override;
    procedure Validate;
    procedure Log(const Text: string);
    function RemainingMs: Integer;
    function SignedRequest(
      const URL: string;
      const Payload: string;
      WithJWK: Boolean = False
    ): TRALACMEResponse;
    function Poll(
      const URL: string;
      const TargetStatus: string
    ): TRALACMEResponse;
    procedure WaitRetry(const Value: string);
    procedure Authorize(const URL: string);
    procedure Issue(
      RenewOnly: Boolean;
      Days: Integer
    );
  protected
    /// Makes AToken answer AContent on the challenge route until it is withdrawn.
    procedure PublishChallenge(const AToken, AContent: string);
    procedure WithdrawChallenge(const AToken: string);
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    { Override only for tests/custom transports; production transport verifies TLS. }
    function Request(
      const Method: string;
      const URL: string;
      const Body: string
    ): TRALACMEResponse; virtual;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure ObtainCertificate;
    procedure RenewCertificate(DaysBeforeExpiry: Integer = 30);
    property LastOutput: string read FLastOutput;
    property CertificateFile: string read FCertificateFile;
    property PrivateKeyFile: string read FPrivateKeyFile;
  published
    property Email: string read FEmail write FEmail;
    property Domains: TStrings read GetDomains write SetDomains;
    property StoragePath: string read FStoragePath write FStoragePath;
    property Environment: TRALACMEEnvironment read FEnvironment write FEnvironment default aeStaging;
    property AcceptTerms: Boolean read FAcceptTerms write FAcceptTerms default False;
    property TimeoutSeconds: Integer read FTimeoutSeconds write FTimeoutSeconds default 300;
    { The HTTP client the ACME calls go through, with its engine and its TLS
      plugin; empty makes one of EngineType, or of the first engine linked in. }
    property Client: TRALClient read FClient write SetClient;
    property EngineType: string read FEngineType write FEngineType;
    { The TLS plugin that serves the certificate: each ObtainCertificate or
      RenewCertificate that issues a new one points it at the new files and
      reloads its context, with no restart. }
    property TLSPlugin: TRALSSLPlugin read FTLSPlugin write SetTLSPlugin;
    /// Runs after a certificate was issued or renewed and saved.
    property OnCertificate: TNotifyEvent read FOnCertificate write FOnCertificate;
    property OnLog: TRALACMELogEvent read FOnLog write FOnLog;
  end;

implementation

uses
  DateUtils;

const
  StagingURL = 'https://acme-staging-v02.api.letsencrypt.org/directory';
  ProductionURL = 'https://acme-v02.api.letsencrypt.org/directory';

constructor TRALACMEModule.Create(AOwner: TComponent);
begin
  inherited;
  // before the routes: the setter of Domain creates them
  Domain := '/.well-known/acme-challenge';
  FDomains := TStringList.Create;
  FEnvironment := aeStaging;
  FTimeoutSeconds := 300;
  FChallenges := TStringList.Create;
  FLock := TCriticalSection.Create;
end;

destructor TRALACMEModule.Destroy;
begin
  FreeAndNil(Http);
  FDomains.Free;
  FChallenges.Free;
  FLock.Free;
  inherited;
end;

function TRALACMEModule.GetDomains: TStrings;
begin
  Result := FDomains;
end;

procedure TRALACMEModule.SetDomains(Value: TStrings);
begin
  FDomains.Assign(Value);
end;

procedure TRALACMEModule.Validate;
var
  I: Integer;
begin
  if not FAcceptTerms then
    raise ERALException.Create('AcceptTerms must explicitly accept the CA terms of service.');
  if (Pos('@', FEmail) < 2) or (Trim(FEmail) <> FEmail) then
    raise ERALException.Create('Set a valid account Email.');
  if (FTimeoutSeconds < 1) or (FTimeoutSeconds > 2147483) then
    raise ERALException.Create('Invalid TimeoutSeconds.');
  if Trim(FStoragePath) = '' then
    raise ERALException.Create('Set StoragePath to a persistent private directory.');
  if FDomains.Count = 0 then
    raise ERALException.Create('Add at least one domain.');
  for I := 0 to FDomains.Count - 1 do
    ValidateDomain(FDomains[I]);
  if Server = nil then
    raise ERALException.Create('Link the module to the Server that answers on port 80.');
end;

procedure TRALACMEModule.Log(const Text: string);
begin
  FLastOutput := FLastOutput + Text + sLineBreak;
  if Assigned(FOnLog) then
    FOnLog(Self, Text);
end;

procedure TRALACMEModule.SetClient(Value: TRALClient);
begin
  if Value = FClient then
    Exit;
  // the transport was built on the old client
  FreeAndNil(Http);
  FClient := Value;
  if FClient <> nil then
    FClient.FreeNotification(Self);
end;

procedure TRALACMEModule.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited;
  if Operation <> opRemove then
    Exit;
  if AComponent = FClient then
  begin
    FreeAndNil(Http);
    FClient := nil;
  end
  else if AComponent = FTLSPlugin then
    FTLSPlugin := nil;
end;

procedure TRALACMEModule.SetTLSPlugin(Value: TRALSSLPlugin);
begin
  FTLSPlugin := Value;
  if FTLSPlugin <> nil then
    FTLSPlugin.FreeNotification(Self);
end;

{ The route answers only a token that an authorization is waiting on, with the
  key authorization the CA expects; any other path under it is a 404. }
procedure TRALACMEModule.ChallengeReply(ARequest: TRALRequest; AResponse: TRALResponse);
var
  vParam: TRALParam;
  vToken, vContent: string;
begin
  vToken := '';
  vParam := ARequest.Params.GetKind['token', rpkQUERY];
  if vParam <> nil then
    vToken := string(vParam.AsString);
  FLock.Enter;
  try
    vContent := FChallenges.Values[vToken];
  finally
    FLock.Leave;
  end;
  if (vToken = '') or (vContent = '') then
    AResponse.Answer(404)
  else
    AResponse.Answer(200, StringRAL(vContent), rctTEXTPLAIN);
end;

procedure TRALACMEModule.CreateRoutes;
var
  vRoute: TRALRoute;
begin
  Routes.Clear;
  vRoute := CreateRoute('/*token', {$IFDEF FPC}@{$ENDIF}ChallengeReply,
    'ACME HTTP-01 challenge');
  vRoute.AllowedMethods := [amGET];
  vRoute.SkipAuthMethods := [amALL];
end;

procedure TRALACMEModule.SetDomain(const AValue: StringRAL);
begin
  inherited;
  CreateRoutes;
end;

procedure TRALACMEModule.PublishChallenge(const AToken, AContent: string);
begin
  FLock.Enter;
  try
    FChallenges.Values[AToken] := AContent;
  finally
    FLock.Leave;
  end;
end;

procedure TRALACMEModule.WithdrawChallenge(const AToken: string);
var
  vIdx: Integer;
begin
  FLock.Enter;
  try
    vIdx := FChallenges.IndexOfName(AToken);
    if vIdx >= 0 then
      FChallenges.Delete(vIdx);
  finally
    FLock.Leave;
  end;
end;

function TRALACMEModule.RemainingMs: Integer;
var
  Elapsed: UInt64;
  Limit: UInt64;
begin
  Elapsed := TickMilliseconds - Started;
  Limit := UInt64(FTimeoutSeconds) * 1000;
  if Elapsed >= Limit then
    raise ERALException.Create('ACME operation timed out.');
  Result := Integer(Limit - Elapsed);
end;

function TRALACMEModule.Request(
  const Method: string;
  const URL: string;
  const Body: string
): TRALACMEResponse;
begin
  if Http = nil then
    Http := TRALACMEHttp.Create(FClient, FEngineType);
  Result := Http.Request(Method, URL, Body, RemainingMs);
end;

function TRALACMEModule.SignedRequest(
  const URL: string;
  const Payload: string;
  WithJWK: Boolean
): TRALACMEResponse;
var
  Header: string;
  EncHeader: string;
  EncPayload: string;
  JWS: string;
  Attempt: Integer;
  R: TRALACMEResponse;
begin
  for Attempt := 0 to 2 do
  begin
    RemainingMs;
    if Nonce = '' then
    begin
      R := Request('HEAD', NewNonceURL, '');
      if (R.Status <> 200) and (R.Status <> 204) then
        raise ERALException.Create('Cannot obtain ACME nonce.');
      Nonce := R.Nonce;
    end;
    if Nonce = '' then
      raise ERALException.Create('Missing Replay-Nonce.');
    Header := '{"alg":"RS256","nonce":' + JsonQuote(Nonce) + ',"url":' + JsonQuote(URL);
    if WithJWK then
      Header := Header + ',"jwk":' + Crypto.JWK(AccountKey)
    else
      Header := Header + ',"kid":' + JsonQuote(AccountURL);
    Header := Header + '}';
    EncHeader := Base64Url(UTF8Encode(Header));
    EncPayload := Base64Url(UTF8Encode(Payload));
    JWS := '{"protected":' + JsonQuote(EncHeader) + ',"payload":' + JsonQuote(EncPayload) +
      ',"signature":' + JsonQuote(Base64Url(Crypto.Sign(AccountKey, UTF8Encode(EncHeader + '.' + EncPayload)))) + '}';
    Nonce := '';
    Result := Request('POST', URL, JWS);
    Nonce := Result.Nonce;
    if (Result.Status >= 200) and (Result.Status < 300) then
      Exit;
    if (Result.Status = 400) and (JsonField(Result.Body, 'type') = 'urn:ietf:params:acme:error:badNonce') and (Attempt < 2) then
      Continue;
    raise ERALException.CreateFmt('ACME HTTP %d: %s', [Result.Status, Copy(Result.Body, 1, 2048)]);
  end;
end;

procedure TRALACMEModule.WaitRetry(const Value: string);
var
  Seconds: Int64;
  Delay: Integer;
  Remaining: Integer;
  Y: Integer;
  M: Integer;
  D: Integer;
  H: Integer;
  N: Integer;
  S: Integer;
  DatePart: TDateTime;
  TimePart: TDateTime;
  UTCNow: TDateTime;
  MonthName: string;
const
  Months = 'JanFebMarAprMayJunJulAugSepOctNovDec';
begin
  if not TryStrToInt64(Value, Seconds) then
  begin
    Seconds := 2;
    { IMF-fixdate, e.g. Wed, 21 Oct 2015 07:28:00 GMT. }
    if (Length(Value) = 29) and (Copy(Value, 26, 4) = ' GMT') then
    begin
      MonthName := Copy(Value, 9, 3);
      M := Pos(MonthName, Months);
      if (Length(MonthName) = 3) and (M > 0) and ((M - 1) mod 3 = 0) and
         TryStrToInt(Copy(Value, 6, 2), D) and TryStrToInt(Copy(Value, 13, 4), Y) and
         TryStrToInt(Copy(Value, 18, 2), H) and TryStrToInt(Copy(Value, 21, 2), N) and
         TryStrToInt(Copy(Value, 24, 2), S) then
        if TryEncodeDate(Y, (M - 1) div 3 + 1, D, DatePart) and TryEncodeTime(H, N, S, 0, TimePart) then
        begin
          {$IFDEF FPC}
          UTCNow := LocalTimeToUniversal(Now);
          {$ELSE}
          UTCNow := TTimeZone.Local.ToUniversalTime(Now);
          {$ENDIF}
          Seconds := Trunc((DatePart + TimePart - UTCNow) * 86400) + 1;
        end;
    end;
  end;
  if Seconds < 1 then
    Seconds := 1;
  Remaining := RemainingMs;
  if Seconds > Remaining div 1000 then
    raise ERALException.Create('Retry-After exceeds operation deadline.');
  Delay := Integer(Seconds * 1000);
  Sleep(Delay);
  RemainingMs;
end;

function TRALACMEModule.Poll(
  const URL: string;
  const TargetStatus: string
): TRALACMEResponse;
var
  Status: string;
begin
  repeat
    Result := SignedRequest(URL, '');
    Status := JsonField(Result.Body, 'status');
    if Status = TargetStatus then
      Exit;
    if (Status <> 'pending') and (Status <> 'processing') and (Status <> 'ready') then
      raise ERALException.Create('Unexpected ACME status: ' + Status + '. ' + Copy(Result.Body, 1, 2048));
    WaitRetry(Result.RetryAfter);
  until False;
end;

procedure TRALACMEModule.Authorize(const URL: string);
var
  R: TRALACMEResponse;
  Challenges: TStringList;
  I: Integer;
  J: Integer;
  ChallengeURL: string;
  Token: string;
  Content: string;
  DomainName: string;
  Found: Boolean;
begin
  R := SignedRequest(URL, '');
  DomainName := JsonField(JsonField(R.Body, 'identifier'), 'value');
  Found := False;
  for I := 0 to FDomains.Count - 1 do
    if SameText(FDomains[I], DomainName) then
      Found := True;
  if not Found then
    raise ERALException.Create('Unexpected authorization domain.');
  if JsonField(R.Body, 'status') = 'valid' then
    Exit;
  if JsonField(R.Body, 'status') <> 'pending' then
    raise ERALException.Create('Authorization is not pending.');
  Challenges := JsonItems(R.Body, 'challenges');
  try
    ChallengeURL := '';
    Token := '';
    for I := 0 to Challenges.Count - 1 do
      if JsonField(Challenges[I], 'type') = 'http-01' then
      begin
        ChallengeURL := JsonField(Challenges[I], 'url');
        Token := JsonField(Challenges[I], 'token');
        Break;
      end;
    if (ChallengeURL = '') or (Length(Token) < 22) or (Length(Token) > 256) then
      raise ERALException.Create('Missing/invalid HTTP-01 challenge.');
    for J := 1 to Length(Token) do
      if (Ord(Token[J]) > 127) or not CharInSet(Token[J], ['A'..'Z','a'..'z','0'..'9','-','_']) then
        raise ERALException.Create('Invalid challenge token.');
    Content := Token + '.' + Base64Url(Crypto.SHA256(UTF8Encode(Crypto.JWK(AccountKey))));
    PublishChallenge(Token, Content);
    try
      Log('Validating HTTP-01: ' + DomainName);
      SignedRequest(ChallengeURL, '{}');
      Poll(URL, 'valid');
    finally
      WithdrawChallenge(Token);
    end;
  finally
    Challenges.Free;
  end;
end;

procedure TRALACMEModule.Issue(
  RenewOnly: Boolean;
  Days: Integer
);
var
  Root: string;
  CertPath: string;
  AccountPath: string;
  DirectoryURL: string;
  NewAccountURL: string;
  NewOrderURL: string;
  OrderURL: string;
  FinalizeURL: string;
  CertificateURL: string;
  Payload: string;
  Key: RawByteString;
  Chain: RawByteString;
  R: TRALACMEResponse;
  Auths: TStringList;
  I: Integer;
begin
  FLastOutput := '';
  FCertificateFile := '';
  FPrivateKeyFile := '';
  Validate;
  Started := TickMilliseconds;
  Nonce := '';
  AccountURL := '';
  Crypto := TRALACMECrypto.Create;
  try
  except
    Crypto.Free;
    raise;
  end;
  Root := IncludeTrailingPathDelimiter(ExpandFileName(FStoragePath));
  if FEnvironment = aeStaging then
  begin
    Root := Root + 'staging';
    DirectoryURL := StagingURL;
  end
  else
  begin
    Root := Root + 'production';
    DirectoryURL := ProductionURL;
  end;
  Root := IncludeTrailingPathDelimiter(Root);
  CertPath := Root + LowerCase(FDomains[0]) + PathDelim;
  if not ForceDirectories(CertPath) then
    raise ERALException.Create('Cannot create certificate storage.');
  FCertificateFile := CertPath + 'fullchain.pem';
  FPrivateKeyFile := CertPath + 'privatekey.pem';
  if FileExists(FCertificateFile) and not FileExists(FPrivateKeyFile) then
    raise ERALException.Create('Certificate exists without its private key. Restore the key before continuing.');
  if FileExists(FPrivateKeyFile) then
    Key := ReadBytes(FPrivateKeyFile)
  else
  begin
    Key := Crypto.GenerateKey;
    SaveBytes(FPrivateKeyFile, Key);
  end;
  if RenewOnly and FileExists(FCertificateFile) then
    if Crypto.CertificateDays(ReadBytes(FCertificateFile), Key, FDomains) > Days then
    begin
      Log('Certificate is outside the renewal window.');
      Exit;
    end;
  AccountPath := Root + 'account.key';
  if FileExists(AccountPath) then
    AccountKey := ReadBytes(AccountPath)
  else
  begin
    AccountKey := Crypto.GenerateKey;
    SaveBytes(AccountPath, AccountKey);
  end;
  R := Request('GET', DirectoryURL, '');
  if R.Status <> 200 then
    raise ERALException.Create('Cannot read ACME directory.');
  NewNonceURL := JsonField(R.Body, 'newNonce');
  NewAccountURL := JsonField(R.Body, 'newAccount');
  NewOrderURL := JsonField(R.Body, 'newOrder');
  if (NewNonceURL = '') or (NewAccountURL = '') or (NewOrderURL = '') then
    raise ERALException.Create('Incomplete ACME directory.');
  Log('Registering or locating ACME account.');
  R := SignedRequest(NewAccountURL, '{"termsOfServiceAgreed":true,"contact":[' + JsonQuote('mailto:' + FEmail) + ']}', True);
  AccountURL := R.Location;
  if (AccountURL = '') or (JsonField(R.Body, 'status') <> 'valid') then
    raise ERALException.Create('Invalid ACME account response.');
  Payload := '{"identifiers":[';
  for I := 0 to FDomains.Count - 1 do
  begin
    if I > 0 then
      Payload := Payload + ',';
    Payload := Payload + '{"type":"dns","value":' + JsonQuote(LowerCase(FDomains[I])) + '}';
  end;
  Log('Creating certificate order.');
  R := SignedRequest(NewOrderURL, Payload + ']}');
  OrderURL := R.Location;
  FinalizeURL := JsonField(R.Body, 'finalize');
  if (OrderURL = '') or (FinalizeURL = '') then
    raise ERALException.Create('Incomplete ACME order.');
  Auths := JsonItems(R.Body, 'authorizations');
  try
    if Auths.Count = 0 then
      raise ERALException.Create('Order contains no authorizations.');
    for I := 0 to Auths.Count - 1 do
      Authorize(Auths[I]);
  finally
    Auths.Free;
  end;
  Poll(OrderURL, 'ready');
  SignedRequest(FinalizeURL, '{"csr":' + JsonQuote(Base64Url(Crypto.CSR(Key, FDomains))) + '}');
  R := Poll(OrderURL, 'valid');
  CertificateURL := JsonField(R.Body, 'certificate');
  if CertificateURL = '' then
    raise ERALException.Create('Missing certificate URL.');
  R := SignedRequest(CertificateURL, '');
  Chain := UTF8Encode(R.Body);
  if Crypto.CertificateDays(Chain, Key, FDomains) <= 0 then
    raise ERALException.Create('CA returned an expired certificate.');
  SaveBytes(FCertificateFile, Chain);
  Log('Certificate saved: ' + FCertificateFile);
  if FTLSPlugin <> nil then
  begin
    FTLSPlugin.CertFile := StringRAL(FCertificateFile);
    FTLSPlugin.KeyFile := StringRAL(FPrivateKeyFile);
    FTLSPlugin.TLSLayerReload;
    Log('TLS plugin reloaded.');
  end;
  if Assigned(FOnCertificate) then
    FOnCertificate(Self);
end;

procedure TRALACMEModule.ObtainCertificate;
begin
  if FBusy then
    raise ERALException.Create('This component is already executing an operation.');
  FBusy := True;
  try
    try
      Issue(False, 0);
    except
      on E: Exception do
      begin
        FLastOutput := FLastOutput + E.Message + sLineBreak;
        raise;
      end;
    end;
  finally
    FreeAndNil(Http);
    FreeAndNil(Crypto);
    AccountKey := '';
    FBusy := False;
  end;
end;

procedure TRALACMEModule.RenewCertificate(DaysBeforeExpiry: Integer);
begin
  if FBusy then
    raise ERALException.Create('This component is already executing an operation.');
  if DaysBeforeExpiry < 1 then
    raise ERALException.Create('DaysBeforeExpiry must be positive.');
  FBusy := True;
  try
    try
      Issue(True, DaysBeforeExpiry);
    except
      on E: Exception do
      begin
        FLastOutput := FLastOutput + E.Message + sLineBreak;
        raise;
      end;
    end;
  finally
    FreeAndNil(Http);
    FreeAndNil(Crypto);
    AccountKey := '';
    FBusy := False;
  end;
end;

end.
