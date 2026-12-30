/// Base unit for RALClients using Indy engine
unit RALIndyClient;

{$I ..\..\core\PascalRAL.inc}

interface

uses
  Classes, SysUtils,
  IdSSLOpenSSL, IdSSLOpenSSLHeaders, IdHTTP, IdMultipartFormData,
  IdAuthentication, IdGlobal, IdHeaderList,
  IdCookie, IdCookieManager, IdURI, IdGlobalProtocols,
  IdException, IdExceptionCore, IdStack,
  RALClient, RALParams, RALTypes, RALTools, RALConsts, RALCompress, RALRequest,
  RALResponse, RALStream, RALNetwork, RALTLSLayer;

type

  /// Indy client engine: one TIdHTTP per engine, kept between requests.
  TRALIndyClientHTTP = class(TRALClientHTTP)
  private
    { True when it was OUR validation that refused the certificate: from the
      outside the failure is indistinguishable from the one OpenSSL raises }
    FCertRefused: boolean;
    { the request being sent, for the redirect handler: the next hop's Cookie
      header is rebuilt from its params and the jar }
    FCurrent: TRALRequest;
    /// TLS handler of FHttp.
    FHandlerSSL: TIdSSLIOHandlerSocketOpenSSL;
    /// Password of the key of the client TLS plugin.
    FLayerPassword: string;
    /// The Indy client.
    FHttp: TIdHTTP;
    /// The Accept TIdHTTP was created with, sent when the request names none
    FIndyAccept: string;

    /// Takes the Set-Cookie headers of the answer into the client's cookie jar.
    procedure DoHeadersAvailable(Sender: TObject; AHeaders: TIdHeaderList;
                                 var VContinue: boolean);
    /// Stops a redirect that would leave TLS where TLS is required.
    procedure DoRedirect(Sender: TObject; var dest: string; var NumRedirect: Integer;
                         var Handled: boolean; var VMethod: TIdHTTPMethod);
    /// what the client's jar holds for AURI, as a Cookie value
    function JarCookiesFor(AURI: TIdURI): StringRAL;
    /// where a redirect to ADest lands, from the hop FHttp is on
    function RedirectURI(const ADest: string): TIdURI;
    { TIdHTTP answers every 401 itself (DoOnAuthorization, with or without
      hoInProcessAuth), creates an authenticator of its own - its Digest only
      knows MD5 - and keeps it on the reused TIdHTTP, where its Authorization
      then replaces the one RAL writes. RAL's authenticator decides; Indy's is
      refused here }
    procedure SelectAuthorization(Sender: TObject;
      var AuthenticationClass: TIdAuthenticationClass; AuthInfo: TIdHeaderList);
    /// The handler asks the key's password.
    procedure LayerPassword(var APassword: string);
    /// Judges the server certificate by the client's rule.
    function VerifyPeer(ACertificate: TIdX509; AOk: boolean;
                        ADepth, AError: Integer): boolean;
  protected
    class function NewCookieJar: TObject; override;
    /// The head TIdHTTP parsed, which it has before the first piece of the body.
    procedure ReadStreamHead(AResponse: TRALResponse); override;
  public
    constructor Create(AOwner: TRALClient); override;
    destructor Destroy; override;

    class function EngineName : StringRAL; override;
    class function EngineVersion : StringRAL; override;
    class function PackageDependency : StringRAL; override;
    procedure SendUrl(AURL: StringRAL; ARequest: TRALRequest; AResponse: TRALResponse;
                      AMethod: TRALMethod); override;
    class function SupportsCertPin: boolean; override;
    class function SupportsTLSLayer: boolean; override;
    class function SupportsMethod(AMethod: TRALMethod): boolean; override;
  end;

implementation

type
  /// Reaches TIdHTTP.DoRequest, the protected method behind Get, Post and the rest.
  TIdHTTPAccess = class(TIdHTTP);
  /// Reaches TIdX509.FX509, protected in every Indy (the Certificate property is newer).
  TIdX509Access = class(TIdX509);

  /// OpenSSL's X509_check_host (1.0.2 and later).
  TRALX509CheckHost = function(x: Pointer; chk: PAnsiChar; chklen: NativeUInt;
    flags: Cardinal; peername: Pointer): Integer; cdecl;
  /// OpenSSL's X509_check_ip_asc (1.0.2 and later).
  TRALX509CheckIPAsc = function(x: Pointer; ipasc: PAnsiChar; flags: Cardinal): Integer; cdecl;

const
  /// OpenSSL's X509_V_ERR_HOSTNAME_MISMATCH, the error a name that does not match reports.
  cHostNameMismatch = 62;

{$IF NOT DECLARED(LoadLibFunction)}
/// The function AName of the library AHandle (older Indy has no LoadLibFunction).
{$IFDEF MSWINDOWS}
/// kernel32's GetProcAddress, declared here: the Windows unit would hide RegisterClass.
function RALGetProcAddress(AModule: NativeUInt; AProcName: PAnsiChar): Pointer; stdcall;
  external 'kernel32.dll' name 'GetProcAddress';
{$ENDIF}

function LoadLibFunction(AHandle: NativeUInt; const AName: string): Pointer;
begin
  {$IFDEF MSWINDOWS}
  Result := RALGetProcAddress(AHandle, PAnsiChar(AnsiString(AName)));
  {$ELSE}
  Result := GetProcAddress(AHandle, PChar(AName));
  {$ENDIF}
end;
{$IFEND}

{ True when the certificate ACert names AHost (an IP address in its own
  field), by the OpenSSL Indy loaded; False when that OpenSSL cannot tell. }
function CertMatchesHost(ACert: PX509; const AHost: string): boolean;
var
  vHost: AnsiString;
  vCheckHost: TRALX509CheckHost;
  vCheckIP: TRALX509CheckIPAsc;
begin
  Result := False;
  vHost := AnsiString(AHost);
  if (Length(vHost) > 1) and (vHost[1] = '[') and (vHost[Length(vHost)] = ']') then
    vHost := Copy(vHost, 2, Length(vHost) - 2);
  if (ACert = nil) or (vHost = '') then
    Exit;
  {$IF DECLARED(GetCryptLibHandle)}
  if RALIsIPAddress(StringRAL(vHost), rimIPv4) or RALIsIPAddress(StringRAL(vHost), rimIPv6) then
  begin
    vCheckIP := TRALX509CheckIPAsc(LoadLibFunction(GetCryptLibHandle, 'X509_check_ip_asc'));
    Result := Assigned(vCheckIP) and (vCheckIP(ACert, PAnsiChar(vHost), 0) = 1);
  end
  else
  begin
    vCheckHost := TRALX509CheckHost(LoadLibFunction(GetCryptLibHandle, 'X509_check_host'));
    Result := Assigned(vCheckHost) and
      (vCheckHost(ACert, PAnsiChar(vHost), Length(vHost), 0, nil) = 1);
  end;
  {$IFEND}
  { else Indy links OpenSSL statically (iOS devices, STATICLOAD_OPENSSL): there is
    no library handle to look the functions up in, so this OpenSSL cannot tell }
end;

{ TRALIndyClientHTTP }

class function TRALIndyClientHTTP.SupportsCertPin: boolean;
begin
  Result := True;
end;

procedure TRALIndyClientHTTP.SelectAuthorization(Sender: TObject;
  var AuthenticationClass: TIdAuthenticationClass; AuthInfo: TIdHeaderList);
begin
  AuthenticationClass := nil;
end;

{ Not followed off TLS - see TRALClientHTTP.LeavesTLS. Declined, Indy hands the
  3xx back as it came, Location included. URL is the hop being redirected, set
  for each request of the chain }
procedure TRALIndyClientHTTP.DoRedirect(Sender: TObject; var dest: string;
  var NumRedirect: Integer; var Handled: boolean; var VMethod: TIdHTTPMethod);
var
  vURI: TIdURI;
  vCookies: StringRAL;
  vSame: boolean;
begin
  if Handled and TLSRequired and
     LeavesTLS(SameText(FHttp.URL.Protocol, 'https'), StringRAL(dest)) then
    Handled := False;

  { the next hop goes to another URL, and the jar may hold other cookies for
    it - this answer's among them, stored by DoHeadersAvailable. CustomHeaders
    is copied into every hop's headers, so rewriting it here is enough. To
    another origin go the jar's cookies for it alone: neither the token nor
    the application's cookies }
  if not Handled then
    Exit;
  vSame := SameOrigin(StringRAL(FHttp.URL.URI), StringRAL(dest));
  if not vSame then
    DropCredentials(FHttp.Request.CustomHeaders);
  vURI := RedirectURI(dest);
  try
    vCookies := JarCookiesFor(vURI);
    if vSame and (FCurrent <> nil) then
      vCookies := FCurrent.Params.CookieHeaderText(vCookies);
    FHttp.Request.CustomHeaders.Values['Cookie'] := string(vCookies);
  finally
    FreeAndNil(vURI);
  end;
end;

{ Fires on every answer of the exchange that is not 1xx - each hop of a
  redirect, a 401 before the retry, the final one - with FHttp.URL on the hop
  that answered: the same answers TIdHTTP's own ProcessCookies stores, which
  AllowCookies = False turned off }
procedure TRALIndyClientHTTP.DoHeadersAvailable(Sender: TObject;
  AHeaders: TIdHeaderList; var VContinue: boolean);
var
  vLines: TStringList;
  vJar: TObject;
begin
  vLines := TStringList.Create;
  try
    AHeaders.Extract('Set-Cookie', vLines);
    if vLines.Count = 0 then
      Exit;
    LockCookieJar;
    try
      vJar := CookieJar;
      if vJar <> nil then
        TIdCookieManager(vJar).AddServerCookies(vLines, FHttp.URL);
    finally
      UnlockCookieJar;
    end;
  finally
    FreeAndNil(vLines);
  end;
end;

function TRALIndyClientHTTP.JarCookiesFor(AURI: TIdURI): StringRAL;
var
  vHeaders: TIdHeaderList;
  vJar: TObject;
begin
  Result := '';
  vHeaders := TIdHeaderList.Create(QuoteHTTP);
  try
    LockCookieJar;
    try
      vJar := CookieJar;
      if vJar <> nil then
        TIdCookieManager(vJar).GenerateClientCookies(AURI,
          TextIsSame(AURI.Protocol, 'https'), vHeaders);
    finally
      UnlockCookieJar;
    end;
    Result := StringRAL(vHeaders.Values['Cookie']);
  finally
    FreeAndNil(vHeaders);
  end;
end;

{ Only what the jar matches on matters here - scheme, host, port and path -
  so a relative Location is resolved against the current hop the simple way }
function TRALIndyClientHTTP.RedirectURI(const ADest: string): TIdURI;
var
  vBase: TIdURI;
  vOrigin: string;
begin
  vBase := FHttp.URL;
  if Pos('://', ADest) > 0 then
    Result := TIdURI.Create(ADest)
  else if Copy(ADest, 1, 2) = '//' then
    Result := TIdURI.Create(vBase.Protocol + ':' + ADest)
  else
  begin
    vOrigin := vBase.Protocol + '://' + vBase.Host;
    if vBase.Port <> '' then
      vOrigin := vOrigin + ':' + vBase.Port;
    if Copy(ADest, 1, 1) = '/' then
      Result := TIdURI.Create(vOrigin + ADest)
    else
      Result := TIdURI.Create(vOrigin + vBase.Path + ADest);
  end;
end;

class function TRALIndyClientHTTP.NewCookieJar: TObject;
begin
  Result := TIdCookieManager.Create(nil);
end;

function TRALIndyClientHTTP.VerifyPeer(ACertificate: TIdX509; AOk: boolean;
  ADepth, AError: Integer): boolean;
var
  vCert: TRALCertInfo;
begin
  { OpenSSL walks the chain from the root down and calls this for every link.
    Only the leaf (depth zero) identifies the server, so the ones above it are
    let through - rejecting them here would refuse the certificate before the
    one that matters is even seen. }
  if ADepth > 0 then
    Exit(True);

  vCert := RALEmptyCertInfo;
  vCert.Fingerprint := RALNormalizeFingerprint(
    StringRAL(ACertificate.Fingerprints.SHA256AsString));
  vCert.Subject := StringRAL(ACertificate.Subject.OneLine);
  vCert.Issuer := StringRAL(ACertificate.Issuer.OneLine);
  vCert.SerialNumber := StringRAL(ACertificate.SerialNumber);
  vCert.NotBefore := ACertificate.notBefore;
  vCert.NotAfter := ACertificate.notAfter;
  { AOk alone describes this link only. An error higher up the chain - a root
    nobody trusts, an intermediate sent by whoever sits in the middle - is let
    through above, and OpenSSL then reaches the leaf with ok set and that
    error still in AError ("the last error (if any) is still in the error
    value", its own source). Trusted is the chain's verdict, so both count,
    and the host name: neither Indy nor OpenSSL checks it unless asked }
  vCert.Trusted := AOk and (AError = 0);
  if not vCert.Trusted then
    vCert.Error := StringRAL(Format(wmCertOpenSSLVerify, [AError]))
  else if not CertMatchesHost(TIdX509Access(ACertificate).FX509, FHttp.URL.Host) then
  begin
    vCert.Trusted := False;
    vCert.Error := StringRAL(Format(wmCertOpenSSLVerify, [cHostNameMismatch]));
  end;

  Result := AcceptServerCert(vCert);
  FCertRefused := not Result;
end;

procedure TRALIndyClientHTTP.LayerPassword(var APassword: string);
begin
  APassword := FLayerPassword;
end;

class function TRALIndyClientHTTP.SupportsTLSLayer: boolean;
begin
  Result := True;
end;

constructor TRALIndyClientHTTP.Create(AOwner: TRALClient);
begin
  inherited Create(AOwner);

  FHttp := TIdHTTP.Create(nil);
  { hoWantProtocolErrorContent on FPC too: without it Indy discards the body
    of every 4xx/5xx, so the AnswerException message never reached the
    Lazarus client - status 500 with an empty body. Indy 10.6.x, the one the
    Online Package Manager ships, has the option. }
  FHttp.HTTPOptions := [hoKeepOrigProtocol,
                        {$IF DEFINED(DELPHI10_1UP) OR DEFINED(FPC)}hoWantProtocolErrorContent,{$IFEND}
                        hoNoProtocolErrorException];

  { Same reason as the server: a request carrying a body leaves as two sends,
    headers then content, and Nagle would hold the content back until the
    server acknowledges the headers - a fixed ~40 ms on every POST, PUT and
    PATCH. TIdTCPClientCustom.Connect copies this onto the socket, so it also
    survives the IOHandler being swapped for the SSL one. }
  FHttp.UseNagle := False;
  FIndyAccept := FHttp.Request.Accept;
  FHttp.OnSelectAuthorization := {$IFDEF FPC}@{$ENDIF}SelectAuthorization;
  FHttp.OnRedirect := {$IFDEF FPC}@{$ENDIF}DoRedirect;

  { TIdHTTP's own jar wrote a second Cookie line after RAL's, and the server
    kept the last one - the application's cookies were lost as soon as an
    answer had set one. The cookies go to the client's jar instead (see
    TRALClientHTTP.CookieJar), stored by DoHeadersAvailable and merged into
    the one header in SendUrl and DoRedirect }
  FHttp.AllowCookies := False;
  FHttp.OnHeadersAvailable := {$IFDEF FPC}@{$ENDIF}DoHeadersAvailable;

  FHandlerSSL := TIdSSLIOHandlerSocketOpenSSL.Create(nil);
  FHandlerSSL.SSLOptions.SSLVersions := [sslvTLSv1, sslvTLSv1_1, sslvTLSv1_2];
end;

destructor TRALIndyClientHTTP.Destroy;
begin
  FreeAndNil(FHttp);
  FreeAndNil(FHandlerSSL);
  inherited;
end;

procedure TRALIndyClientHTTP.ReadStreamHead(AResponse: TRALResponse);
begin
  AResponse.StatusCode := FHttp.ResponseCode;
  AResponse.ContentType := StringRAL(FHttp.Response.ContentType);
  AResponse.ContentEncoding := StringRAL(FHttp.Response.ContentEncoding);
  AResponse.ContentEncription := StringRAL(FHttp.Response.RawHeaders.Values['Content-Encription']);
  // the headers and cookies too: who reads the pieces may need them now
  AResponse.Params.AppendParams(FHttp.Response.RawHeaders, rpkHEADER);
  AResponse.Params.AppendParams(FHttp.Response.CustomHeaders, rpkHEADER);
end;

procedure TRALIndyClientHTTP.SendUrl(AURL: StringRAL; ARequest: TRALRequest;
  AResponse: TRALResponse; AMethod: TRALMethod);
var
  vSource: TStream;
  vResult: TRALBodyStream;
  vSink: TRALClientStreamSink;
  vDest: TStream;
  vCookieText: StringRAL;
  vURI: TIdURI;
  vAcceptPos: Integer;
  vLayerOn, vMin13: boolean;
  vCA, vCert, vKey, vPass: StringRAL;

  { Winsock codes that mean the request never reached a server: connection
    refused, timed out, network or host unreachable, host not found. Anything
    else happened with a live peer and is not safe to replay. }
  function IsSocketError(ALastError: IntegerRAL): TRALTransportError;
  begin
    case ALastError of
      10051, 10060, 10061, 10065, 11001:
        Result := rteConnect;
    else
      Result := rteOther;
    end;
  end;

begin
  AResponse.Clear;
  AResponse.AddHeader('RALEngine', ENGINEINDY);
  FCertRefused := False;

  FHttp.Request.Clear;
  FHttp.Request.CustomHeaders.Clear;
  FHttp.Request.CustomHeaders.FoldLines := False;
  FHttp.ConnectTimeout := Parent.ConnectTimeout;
  FHttp.ReadTimeout := Parent.RequestTimeout;
  FHttp.Request.UserAgent := string(Parent.UserAgent);
  FHttp.RedirectMaximum := Parent.MaxRedirects;
  // 0: the 3xx is the answer, never followed
  FHttp.HandleRedirects := Parent.MaxRedirects > 0;

  { the IOHandler is what holds the socket: resetting it to nil on every call
    made TIdHTTP build a new one, and open a new connection, per request.
    It is only swapped when the scheme changes }
  if RALSameName(Copy(AURL, 1, 5), 'https') then
  begin
    { Verification is turned on only when the client asked to control the
      certificate (SSL.Pin or OnValidateServerCert). Indy leaves VerifyMode
      empty, which is SSL_VERIFY_NONE - so today this engine accepts any
      certificate - and switching that on for everyone would break plain HTTPS
      on Windows, where the OpenSSL Indy loads has no certificate store.
      Set here, not in Create: the engine is built before the client is
      configured, and this reflects whatever is set at request time. }
    { nobody asking to decide, SSL.Verify does: svAlways is OpenSSL's chain
      check plus the host name, which OpenSSL leaves to the caller (see
      VerifyPeer), and anything else leaves VerifyMode empty, which is
      SSL_VERIFY_NONE and what this engine has always done }
    vLayerOn := (Parent.TLSLayer <> nil) and Parent.TLSLayer.TLSClientEnabled;
    if vLayerOn then
    begin
      { the client's TLS plugin rules: its CAs (the system's when none),
        its certificate and its lowest version }
      if not Parent.TLSLayer.TLSClientFiles(vCA, vCert, vKey, vPass, vMin13) then
        raise Exception.Create('Indy uses the TLS plugin of the client only from ' +
          'files: give it CAFile, CertFile and KeyFile');
      FLayerPassword := string(vPass);
      FHandlerSSL.OnGetPassword := {$IFDEF FPC}@{$ENDIF}LayerPassword;
      FHandlerSSL.SSLOptions.RootCertFile := string(vCA);
      FHandlerSSL.SSLOptions.CertFile := string(vCert);
      FHandlerSSL.SSLOptions.KeyFile := string(vKey);
      FHandlerSSL.SSLOptions.SSLVersions := [sslvTLSv1_2];
    end
    else
    begin
      FHandlerSSL.OnGetPassword := nil;
      FHandlerSSL.SSLOptions.RootCertFile := '';
      FHandlerSSL.SSLOptions.CertFile := '';
      FHandlerSSL.SSLOptions.KeyFile := '';
      FHandlerSSL.SSLOptions.SSLVersions := [sslvTLSv1, sslvTLSv1_1, sslvTLSv1_2];
    end;
    { Verify = svNever still turns the check off with the plugin, whose CAs
      are then only offered }
    if CertCheckWanted or (vLayerOn and (Parent.SSL.Verify <> svNever)) or
       (Parent.SSL.Verify = svAlways) then
    begin
      FHandlerSSL.SSLOptions.VerifyMode := [sslvrfPeer];
      FHandlerSSL.SSLOptions.VerifyDepth := 9;
      FHandlerSSL.OnVerifyPeer := {$IFDEF FPC}@{$ENDIF}VerifyPeer;
    end
    else
    begin
      FHandlerSSL.OnVerifyPeer := nil;
      FHandlerSSL.SSLOptions.VerifyMode := [];
    end;

    if FHttp.IOHandler <> FHandlerSSL then
    begin
      FHttp.Disconnect;
      FHttp.IOHandler := FHandlerSSL;
    end;
  end
  else if FHttp.IOHandler = FHandlerSSL then
  begin
    FHttp.Disconnect;
    FHttp.IOHandler := nil;
  end;

  FHttp.Response.Clear;

  // "close" is explicit now that the socket survives between calls
  if Parent.KeepAlive then
    FHttp.Request.Connection := 'keep-alive'
  else
    FHttp.Request.Connection := 'close';

  // cookies
  { Sent as a plain Cookie header, the way RALSynopseClient already does it:
    the jar's cookies for this URL and the application's, in one header.

    Adding the application's cookies to the jar instead did not work: a cookie
    added without domain and path never matches the URL in
    GenerateClientCookies and silently goes nowhere, and one that did would
    stay in the jar for every request after this one. }
  vURI := TIdURI.Create(string(AURL));
  try
    vCookieText := ARequest.Params.CookieHeaderText(JarCookiesFor(vURI));
  finally
    FreeAndNil(vURI);
  end;
  { goes in as a header param so it rides the same AssignParams below }
  if vCookieText <> '' then
    ARequest.Params.AddParam('Cookie', vCookieText, rpkHEADER);

  { What to compress is decided here; what was ACTUALLY compressed is only
    known after the body is encoded, so the Content-Encoding header is copied
    further down, next to the content type. EncodeBody declines to compress a
    multipart request, and copying the header here announced gzip over a body
    that was never deflated - the server then inflated a plain multipart and
    fell over. }
  ARequest.ContentCompress := Parent.CompressType;

  // Accept-Encoding states what the client is able to READ, which does not
  // depend on whether it is compressing what it SENDS - hence it sits
  // outside the CompressType check. Content-Encoding stays inside, since
  // that one describes the request body. GetAcceptCompress returns an empty
  // string when no compression unit is linked, and then the server answers
  // uncompressed.

  FHttp.Request.AcceptEncoding := string(AcceptEncodingFor(ARequest));

  ARequest.CriptoKey := Parent.CriptoOptions.Key;
  ARequest.ContentCripto := Parent.CriptoOptions.CriptType;
  if Parent.CriptoOptions.CriptType <> crNone then
  begin
    ARequest.Params.AddParam('Content-Encription', ARequest.ContentEncription, rpkHEADER);
    ARequest.Params.AddParam('Accept-Encription', SupportedEncriptKind, rpkHEADER);
  end;

  ARequest.Params.AssignParams(FHttp.Request.CustomHeaders, rpkHEADER, ': ');

  { TIdHTTP writes its own Accept (text/html, */*) before the custom headers,
    and a server reads the first one: the request's goes into that property }
  vAcceptPos := FHttp.Request.CustomHeaders.IndexOfName('Accept');
  if vAcceptPos >= 0 then
  begin
    FHttp.Request.Accept := FHttp.Request.CustomHeaders.Values['Accept'];
    FHttp.Request.CustomHeaders.Delete(vAcceptPos);
  end
  else
    FHttp.Request.Accept := FIndyAccept;

  { built once for this attempt, with no copy of a body that has nothing to
    transform; the params stay, a retry sends them again }
  vSource := ARequest.TakeWireStream;
  { where Indy writes the answer: memory, blocks above RALChunkAbove, a file
    above SpoolAbove - and the response adopts it, no copy }
  vResult := NewResponseBody;
  { read in pieces: TIdHTTP writes each chunk into the sink as it reads it }
  vSink := NewResponseSink(AResponse, vResult);
  vDest := vResult;
  if vSink <> nil then
    vDest := vSink;
  try
    { These three are state of the TIdHTTP OBJECT, not of this call, and they
      survive until the next one overwrites them. Harmless while each engine
      instance owns its own TIdHTTP, which is the case here - but it is exactly
      what had to be undone in the netHTTP engine when clients started sharing
      a transport, where one client's ContentType became another's. Anyone
      giving this engine a shared TIdHTTP has to move them into the per-request
      headers first. }
    FHttp.Request.ContentType := string(ARequest.ContentType);
    FHttp.Request.ContentDisposition := string(ARequest.ContentDisposition);
    { after TakeWireStream: only now ContentEncoding says what was done to the
      body }
    if ARequest.ContentCompress <> ctNone then
      FHttp.Request.ContentEncoding := string(ARequest.ContentEncoding);

    FCurrent := ARequest;
    try
      case AMethod of
        amGET:
          FHttp.Get(string(AURL), vDest);
        amPOST:
          FHttp.Post(string(AURL), vSource, vDest);
        amPUT:
          FHttp.Put(string(AURL), vSource, vDest);
        amPATCH:
          FHttp.Patch(string(AURL), vSource, vDest);
        amDELETE:
          FHttp.Delete(string(AURL), vDest);
        amTRACE:
          FHttp.Trace(string(AURL), vDest);
        amHEAD:
          FHttp.Head(string(AURL));
        amOPTIONS:
          FHttp.Options(string(AURL), vDest);
        amQUERY:
          // TIdHTTP has no QUERY of its own: the method it uses for all of them
          TIdHTTPAccess(FHttp).DoRequest('QUERY', string(AURL), vSource, vDest, []);
      end;
      if not HeadRead then
      begin
        AResponse.Params.AppendParams(FHttp.Response.RawHeaders, rpkHEADER);
        AResponse.Params.AppendParams(FHttp.Response.CustomHeaders, rpkHEADER);
      end;

      AResponse.ContentEncoding := StringRAL(FHttp.Response.ContentEncoding);
      AResponse.Params.CompressType := AResponse.ContentCompress;

      AResponse.ContentEncription := AResponse.ParamByName('Content-Encription').AsString;
      AResponse.Params.CriptoOptions.CriptType := AResponse.ContentCripto;
      AResponse.Params.CriptoOptions.Key := Parent.CriptoOptions.Key;

      AResponse.ContentType := StringRAL(FHttp.Response.ContentType);
      AResponse.ContentDisposition := StringRAL(FHttp.Response.ContentDisposition);
      AResponse.StatusCode := FHttp.ResponseCode;

      { Which version answered. Indy parsed it out of the status line, and this
        engine is HTTP/1.x only, so the answer is always 1.0 or 1.1 - which is
        the point: every engine fills ProtocolVersion, so an application never
        has to know which one is running in order to ask. }
      case FHttp.Response.ResponseVersion of
        pv1_0: AResponse.ProtocolVersion := rhv10;
        pv1_1: AResponse.ProtocolVersion := rhv11;
      end;

      { the end of a body read in pieces: the decoder checks it, and what was
        kept is decoded already }
      if vSink <> nil then
        vSink.Finish;
      AResponse.SetWireBody(vResult.Detach, boOwned);
    except
      { the timeouts come first: Indy reports both as 10060, and only the read one
        means the server has the request }
      // a stream handler cancelled: the socket is dropped below
      on e: ERALStreamCancelled do
        SetTransportError(AResponse, rteCancelled, -1, StringRAL(e.Message));
      on e: EIdConnectTimeout do
        SetTransportError(AResponse, rteConnect, 10060, StringRAL(e.Message));
      on e: EIdReadTimeout do
        SetTransportError(AResponse, rteTimeout, 10060, StringRAL(e.Message));
      on e: EIdSocketError do
        SetTransportError(AResponse, IsSocketError(e.LastError), e.LastError,
                          StringRAL(e.Message));
      { the handshake did not get past the certificate. Two ways in, and the
        class alone does not tell them apart: when OpenSSL refuses, the error
        is SSL_ERROR_SSL and Indy raises EIdOSSLUnderlyingCryptoError
        (IdSSLOpenSSLHeaders, RaiseExceptionCode) - and when it was our own
        VerifyPeer that returned False, the failure looks exactly the same from
        outside, which is what FCertRefused is for. A library that failed to
        load is a different class and stays rteOther, because it is not a
        certificate problem. }
      on e: EIdOSSLUnderlyingCryptoError do
        SetTransportError(AResponse, rteCertificate, -1, StringRAL(e.Message));
      on e: Exception do
        if FCertRefused then
          SetTransportError(AResponse, rteCertificate, -1, StringRAL(e.Message))
        else
          SetTransportError(AResponse, rteOther, -1, StringRAL(e.Message));
    end;

    { a failed exchange drops the connection (a late answer would be read as the
      next request's); closing a broken TLS socket may raise, and the error to
      report is the one above }
    if AResponse.TransportError <> rteNone then
      try
        FHttp.Disconnect;
      except
      end;
  finally
    FCurrent := nil;
    FreeAndNil(vSink);
    FreeAndNil(vResult);
    FreeAndNil(vSource);
  end;
end;

class function TRALIndyClientHTTP.SupportsMethod(AMethod: TRALMethod): boolean;
begin
  // QUERY goes through DoRequest, which takes any method name
  Result := (AMethod > amALL) and (AMethod < amUNKNOWN);
end;

class function TRALIndyClientHTTP.EngineName: StringRAL;
begin
  Result := 'Indy';
end;

class function TRALIndyClientHTTP.EngineVersion: StringRAL;
begin
  Result := gsIdVersion;
end;

class function TRALIndyClientHTTP.PackageDependency: StringRAL;
begin
  Result := 'IndyRAL';
end;

initialization
  RegisterClass(TRALIndyClientHTTP);
  RegisterEngine(TRALIndyClientHTTP);

finalization
  UnregisterEngine(TRALIndyClientHTTP);

end.
