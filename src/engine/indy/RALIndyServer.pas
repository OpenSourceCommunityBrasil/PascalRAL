/// Base unit for RALServer component using Indy Engine
unit RALIndyServer;

interface

uses
  Classes, SysUtils, DateUtils,
  IdSSLOpenSSL, IdHTTPServer, IdCustomHTTPServer, IdContext, IdMessageCoder,
  IdGlobalProtocols, IdGlobal, IdCookie, IdHeaderList, IdStackConsts,
  {$IFDEF FPC}IdSchedulerOfThreadPool,{$ENDIF}
  RALServer, RALTypes, RALConsts, RALMIMETypes, RALRequest, RALResponse,
  RALParams, RALTools, RALStream, RALPlugin, RALContent, RALResponseStream,
  RALCustomObjects, RALUpgrade;

type
  /// Indy TLS options with the key password.
  TIdSSLOptionsRAL = class(TIdSSLOptions)
  private
    FKeyPassword: StringRAL;
  public
    /// Gives Key to OpenSSL as the key password.
    procedure GetPassword(var Password: string);
  published
    /// Password of the private key.
    property Key: StringRAL read FKeyPassword write FKeyPassword;
  end;

  /// TLS settings of the Indy server.
  TRALIndySSL = class(TRALSSL)
  private
    FSSLOptions: TIdSSLOptionsRAL;

    procedure SetSSLOptions(const AValue: TIdSSLOptionsRAL);
  public
    constructor Create;
    destructor Destroy; override;
  published
    /// Certificate files and TLS versions.
    property SSLOptions: TIdSSLOptionsRAL read FSSLOptions write SetSSLOptions;
  end;

  { Indy's server TLS handler that takes a new certificate while the server runs:
    each connection gets the context of the moment it is accepted. }
  TRALIdServerIOHandlerSSL = class(TIdServerIOHandlerSSLOpenSSL)
  private
    /// Contexts replaced, freed when the server stops.
    FRetired: TList;

    /// Frees the replaced contexts.
    procedure FreeRetired;
  public
    destructor Destroy; override;

    { A new context with these files, then published. Raises, and keeps the
      current one, when OpenSSL refuses them. }
    procedure ReplaceCertificate(const ACertFile, AKeyFile: string);
    procedure Shutdown; override;
  end;

  /// Indy server engine (TIdHTTPServer).
  TRALIndyServer = class(TRALServer)
  private
    /// TLS handler of FHttp.
    FHandlerSSL: TRALIdServerIOHandlerSSL;
    /// The Indy server.
    FHttp: TIdHTTPServer;
  protected
    function CreateRALSSL: TRALSSL; override;
    { The status, headers and cookies of AResponse into Indy's response, after
      TakeWireStream said what was done to the body }
    procedure FillHeaders(AResponse: TRALResponse; AResponseInfo: TIdHTTPResponseInfo;
      AKeepAlive: boolean);
    function GetListenQueue: IntegerRAL;
    function GetMaxConnections: IntegerRAL;
    function GetSSL: TRALIndySSL;
    function IPv6IsImplemented: Boolean; override;
    /// Says Indy the server's port speaks TLS.
    procedure QuerySSLPort(APort: TIdPort; var VUseSSL: Boolean);
    procedure SetActive(const AValue: Boolean); override;
    procedure SetListenQueue(const AValue: IntegerRAL);
    procedure SetMaxConnections(const AValue: IntegerRAL);
    procedure SetPort(const AValue: IntegerRAL); override;
    procedure SetSSL(const AValue: TRALIndySSL);
    { Handles a request: turns it into a TRALRequest, runs the server, writes the
      answer. }
    procedure OnCommandProcess(AContext: TIdContext; ARequestInfo: TIdHTTPRequestInfo;
      AResponseInfo: TIdHTTPResponseInfo);
    { A connection opened: every read on it waits at most SessionTimeout, so a
      silent client gives its thread back. }
    procedure OnConnect(AContext: TIdContext);
    { Where Indy writes the body it receives. Left to Indy (a TMemoryStream)
      for an ordinary body; a large one, or one of unknown size, goes into a
      TRALBodyStream - blocks above RALChunkAbove, a temporary file above the
      limits plugin's SpoolAbove - so it is never one contiguous buffer }
    procedure OnCreatePostStream(AContext: TIdContext; AHeaders: TIdHeaderList;
      var VPostStream: TStream);
    /// Files the Authorization of the request for RAL to decode; Indy decodes nothing.
    procedure OnParseAuthentication(AContext: TIdContext;
      const AAuthType, AAuthData: String; var VUsername, VPassword: String;
      var VHandled: Boolean);
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    { The writer of a stream: headers by Indy with Transfer-Encoding: chunked (no
      Content-Length), the pieces on the connection's IOHandler; the connection is
      kept alive after the last chunk }
    function CreateStreamWriter(ARequest: TRALRequest; AResponse: TRALResponse): TRALStreamWriter; override;
    function GetTLSCertificate(out ACertificate: TRALTLSCertificate): boolean; override;
    function SetTLSCertificate(const ACertificate: TRALTLSCertificate): TRALTLSApplyResult; override;
    class function SupportsLiveStream: boolean; override;
    /// True: a WebSocket keeps one thread of the scheduler's pool until it ends.
    class function SupportsWebSocket: boolean; override;
    function TLSProvisioning: TRALTLSProvisioning; override;
  published
    /// Listen backlog.
    property ListenQueue: IntegerRAL read GetListenQueue write SetListenQueue;
    { Most connections open at once, 1000 by default (each holds a thread); past
      it a new connection is refused, no open one is dropped. 0 is no limit. }
    property MaxConnections: IntegerRAL read GetMaxConnections write SetMaxConnections
      default RALDefaultMaxConnections;
    /// TLS settings.
    property SSL: TRALIndySSL read GetSSL write SetSSL;
  end;

implementation

uses
  RALTLSLayer, IdStack, IdIOHandler,
  {$IFDEF FPC}
  sockets;
  {$ELSE}
  {$IFDEF MSWINDOWS}WinSock{$ELSE}Posix.SysSocket{$ENDIF};
  {$ENDIF}

{ shutdown() of a socket Indy owns: a read waiting on it returns, the handle
  stays Indy's to close }
procedure ShutdownSocket(AHandle: TIdStackSocketHandle);
begin
  {$IFDEF FPC}
  fpshutdown(AHandle, 2);
  {$ELSE}
  shutdown(AHandle, 2);
  {$ENDIF}
end;

type
  /// What the stream writer needs of one request, kept for as long as its callback runs.
  TRALIndyStreamContext = class
  public
    /// Indy connection.
    Context: TIdContext;
    /// The connection stays open after the stream.
    KeepAlive: boolean;
    /// Indy response.
    ResponseInfo: TIdHTTPResponseInfo;
    /// The RAL server.
    Server: TRALIndyServer;
  end;

  { TRALIndyStreamWriter }

  /// Writer of a streamed response straight on the Indy connection.
  TRALIndyStreamWriter = class(TRALStreamWriter)
  private
    /// Connection the stream goes to.
    FContext: TRALIndyStreamContext;
  public
    /// A writer for AContext.
    constructor Create(AContext: TRALIndyStreamContext);

    function Alive: boolean; override;
    procedure WriteEnd(AAborted: boolean); override;
    procedure WriteHead(AResponse: TRALHTTPHeaderInfo; AStatusCode: IntegerRAL); override;
    function WriteRaw(const ABuffer; ASize: IntegerRAL): boolean; override;
  end;

{ TRALIndyStreamWriter }

constructor TRALIndyStreamWriter.Create(AContext: TRALIndyStreamContext);
begin
  inherited Create;
  FContext := AContext;
end;

function TRALIndyStreamWriter.Alive: boolean;
begin
  try
    Result := FContext.Context.Connection.Connected;
  except
    Result := False;
  end;
end;

procedure TRALIndyStreamWriter.WriteEnd(AAborted: boolean);
begin
  { a body cut short must end with the connection, and HTTP/1.0 has no other
    way to end it; a chunked one that ended as asked keeps it alive }
  if AAborted or not Chunked then
    FContext.ResponseInfo.CloseConnection := True;
end;

procedure TRALIndyStreamWriter.WriteHead(AResponse: TRALHTTPHeaderInfo; AStatusCode: IntegerRAL);
begin
  FContext.Server.FillHeaders(TRALResponse(AResponse), FContext.ResponseInfo, FContext.KeepAlive);
  FContext.ResponseInfo.ResponseNo := AStatusCode;
  if Chunked then
    FContext.ResponseInfo.TransferEncoding := 'chunked'
  else
  begin
    { HTTP/1.0: no Content-Length, and the end of the connection ends the
      body. -2 and not -1: with -1 and no content Indy counts a length, and
      writes a page of its own as the body }
    FContext.ResponseInfo.ContentLength := -2;
    FContext.ResponseInfo.CloseConnection := True;
  end;
  {$IFDEF MSWINDOWS}
  // a client that stops reading cannot hold a Send for good
  if SendTimeout > 0 then
    FContext.Context.Binding.SetSockOpt(Id_SOL_SOCKET, Id_SO_SNDTIMEO, SendTimeout);
  {$ENDIF}
  FContext.ResponseInfo.WriteHeader;
end;

function TRALIndyStreamWriter.WriteRaw(const ABuffer; ASize: IntegerRAL): boolean;
begin
  Result := True;
  try
    FContext.Context.Connection.IOHandler.Write(RawToBytes(ABuffer, ASize));
  except
    Result := False;
  end;
end;

type
  { An upgraded connection on the IOHandler of its context (TLS included): the
    thread of the context runs it until it ends }
  TRALIndyUpgradeTransport = class(TRALBlockingUpgradeTransport)
  private
    /// The Indy connection.
    FContext: TIdContext;
  protected
    procedure DoClose; override;
    function DoRead(var ABuffer; ACount: IntegerRAL): IntegerRAL; override;
    function DoWrite(const ABuffer; ASize: IntegerRAL): boolean; override;
    function WaitReadable(ATimeout: IntegerRAL): boolean; override;
  public
    /// A transport over the connection of AContext, which Indy keeps.
    constructor Create(AContext: TIdContext);

    procedure SetSendTimeout(AMilliseconds: IntegerRAL); override;
  end;

{ TRALIndyUpgradeTransport }

constructor TRALIndyUpgradeTransport.Create(AContext: TIdContext);
begin
  inherited Create;
  FContext := AContext;
end;

procedure TRALIndyUpgradeTransport.DoClose;
begin
  // the wait of the context returns; Indy closes the socket itself
  if (FContext.Binding <> nil) and (FContext.Binding.HandleAllocated) then
    ShutdownSocket(FContext.Binding.Handle);
end;

function TRALIndyUpgradeTransport.DoRead(var ABuffer; ACount: IntegerRAL): IntegerRAL;
var
  vIO: TIdIOHandler;
  vBytes: TIdBytes;
begin
  try
    vIO := FContext.Connection.IOHandler;
    if vIO.InputBufferIsEmpty then
    begin
      vIO.CheckForDataOnSource(0);
      vIO.CheckForDisconnect(True, True);
    end;
    Result := vIO.InputBuffer.Size;
    if Result <= 0 then
    begin
      // readable and nothing came: the peer closed
      Result := -1;
      Exit;
    end;
    if Result > ACount then
      Result := ACount;
    vIO.ReadBytes(vBytes, Result, False);
    Move(vBytes[0], ABuffer, Result);
  except
    Result := -1;
  end;
end;

function TRALIndyUpgradeTransport.DoWrite(const ABuffer; ASize: IntegerRAL): boolean;
begin
  Result := True;
  try
    FContext.Connection.IOHandler.Write(RawToBytes(ABuffer, ASize));
  except
    Result := False;
  end;
end;

function TRALIndyUpgradeTransport.WaitReadable(ATimeout: IntegerRAL): boolean;
begin
  try
    Result := (not FContext.Connection.IOHandler.InputBufferIsEmpty) or
      FContext.Binding.Readable(ATimeout);
  except
    Result := True;
  end;
end;

procedure TRALIndyUpgradeTransport.SetSendTimeout(AMilliseconds: IntegerRAL);
begin
  {$IFDEF MSWINDOWS}
  // a client that stops reading cannot hold a Send for good
  if AMilliseconds > 0 then
    FContext.Binding.SetSockOpt(Id_SOL_SOCKET, Id_SO_SNDTIMEO, AMilliseconds);
  {$ENDIF}
end;

{ Answers a request whose handling raised outside ProcessCommands with the
  server's error rules, dropping the headers set on the answer. }
procedure AnswerFailure(AResponseInfo: TIdHTTPResponseInfo; const AMessage: string);
begin
  if AResponseInfo.HeaderHasBeenWritten then
    Exit;
  AResponseInfo.ContentStream.Free; // this request's, whatever FreeContentStream says
  AResponseInfo.ContentStream := nil;
  AResponseInfo.CustomHeaders.Clear;
  AResponseInfo.Cookies.Clear;
  AResponseInfo.WWWAuthenticate.Clear;
  AResponseInfo.ContentEncoding := '';
  AResponseInfo.ContentDisposition := '';
  AResponseInfo.ResponseNo := HTTP_InternalError;
  AResponseInfo.ContentType := rctTEXTPLAIN;
  AResponseInfo.ContentText := AMessage;
end;

{ TRALIndyServer }

constructor TRALIndyServer.Create(AOwner: TComponent);
begin
  inherited;
  SetEngine('Indy ' + gsIdVersion);

  FHttp := TIdHTTPServer.Create(nil);
  FHttp.SessionState := False;
  FHttp.AutoStartSession := True;

  { Indy defaults UseNagle to True, and it writes a response as two sends -
    header, then content. Nagle holds the second one back until the client
    acknowledges the first, and the client delays that acknowledgement by its
    own timer (~40 ms), so every request pays a fixed floor of about 40 ms and
    a single connection tops out near 10 requests per second. Indy applies
    this to each listening socket right after Bind, and an accepted socket
    inherits TCP_NODELAY from the one that accepted it. mORMot2 does the same
    thing on its own, in TCrtSocket.SetupConnection. }
  FHttp.UseNagle := False;

  { RAL parses QueryParams and FormParams itself: Indy's Params decoding is not
    needed }
  FHttp.ParseParams := False;

{$IFDEF FPC}
  { on FPC the thread of an ended connection waits for the next one (up to
    PoolSize idle); Delphi keeps Indy's default scheduler }
  FHttp.Scheduler := TIdSchedulerOfThreadPool.Create(FHttp);
  TIdSchedulerOfThreadPool(FHttp.Scheduler).PoolSize := 2 * RALCPUCount;
{$ENDIF}

  { a ceiling by default: each connection holds a thread. 0 is none, and Indy
    reads anything <= 0 as none all the same }
  MaxConnections := RALDefaultMaxConnections;
  ListenQueue := -1;
  FHandlerSSL := TRALIdServerIOHandlerSSL.Create(nil);

{$IFDEF FPC}
  FHttp.OnCommandGet := @OnCommandProcess;
  FHttp.OnCommandOther := @OnCommandProcess;
  FHttp.OnConnect := @OnConnect;
  FHttp.OnCreatePostStream := @OnCreatePostStream;
  FHttp.OnParseAuthentication := @OnParseAuthentication;
  FHandlerSSL.OnGetPassword := @Self.SSL.FSSLOptions.GetPassword;
  FHttp.OnQuerySSLPort := @QuerySSLPort;
{$ELSE}
  FHttp.OnCommandGet := OnCommandProcess;
  FHttp.OnCommandOther := OnCommandProcess;
  FHttp.OnConnect := OnConnect;
  FHttp.OnCreatePostStream := OnCreatePostStream;
  FHttp.OnParseAuthentication := OnParseAuthentication;
  FHttp.OnQuerySSLPort := QuerySSLPort;
  FHandlerSSL.OnGetPassword := Self.SSL.FSSLOptions.GetPassword;
{$ENDIF}
end;

function TRALIndyServer.CreateRALSSL: TRALSSL;
begin
  Result := TRALIndySSL.Create;
end;

destructor TRALIndyServer.Destroy;
begin
  if FHttp.Active then
    FHttp.Active := False;
  FreeAndNil(FHttp);
  FreeAndNil(FHandlerSSL);
  inherited;
end;

function TRALIndyServer.GetListenQueue: IntegerRAL;
begin
  Result := FHttp.ListenQueue
end;

function TRALIndyServer.GetMaxConnections: IntegerRAL;
begin
  Result := FHttp.MaxConnections;
end;

function TRALIndyServer.GetSSL: TRALIndySSL;
begin
  Result := TRALIndySSL(GetDefaultSSL);
end;

class function TRALIndyServer.SupportsWebSocket: boolean;
begin
  Result := True;
end;

class function TRALIndyServer.SupportsLiveStream: boolean;
begin
  Result := True;
end;

function TRALIndyServer.CreateStreamWriter(ARequest: TRALRequest;
  AResponse: TRALResponse): TRALStreamWriter;
begin
  Result := nil;
  if not (AResponse.EngineContext is TRALIndyStreamContext) then
    Exit;
  Result := TRALIndyStreamWriter.Create(TRALIndyStreamContext(AResponse.EngineContext));
  // HTTP/1.0 knows no chunked: the end of the body is the end of the connection
  Result.Chunked := ARequest.ProtocolVersion <> rhv10;
  Result.HeadOnly := ARequest.Method = amHEAD;
  Result.SendTimeout := StreamSendTimeout;
end;

procedure TRALIndyServer.FillHeaders(AResponse: TRALResponse;
  AResponseInfo: TIdHTTPResponseInfo; AKeepAlive: boolean);
var
  vInt: IntegerRAL;
  vCookies: TStringList;
  vParam: TRALParam;
begin
  with AResponse do
  begin
    AResponseInfo.ResponseNo := StatusCode;
    AResponseInfo.Server := 'RAL_Indy';
    AResponseInfo.ContentEncoding := string(ContentEncoding);

    vParam := Params.GetKind['WWW-Authenticate', rpkHEADER];
    if vParam <> nil then
    begin
      AResponseInfo.WWWAuthenticate.Add(string(RALSafeHeaderText(vParam.AsString)));
      AResponse.Params.DelParam('WWW-Authenticate');
    end;

    if AResponse.AcceptEncoding <> '' then
      Params.AddParam('Accept-Encoding', AResponse.AcceptEncoding, rpkHEADER);

    if AResponse.ContentEncription <> '' then
      Params.AddParam('Content-Encription', AResponse.ContentEncription, rpkHEADER);

    Params.AssignParams(AResponseInfo.CustomHeaders, rpkHEADER, ': ');

    { every cookie whole, on its own Set-Cookie line, from the builder all
      engines share - a TIdCookie made a cookie CALLED Set-Cookie out of an
      AddCookie(TRALCookie) one, which is why that case went out raw }
    vCookies := TStringList.Create;
    try
      GetParamsCookies(vCookies, IncMinute(Now, CookieLife));
      for vInt := 0 to Pred(vCookies.Count) do
        AResponseInfo.CustomHeaders.AddValue('Set-Cookie', vCookies[vInt]);
    finally
      FreeAndNil(vCookies);
    end;

    AResponseInfo.ContentType := string(ContentType);
    AResponseInfo.ContentDisposition := string(ContentDisposition);
    AResponseInfo.CloseConnection := not AKeepAlive;
  end;
end;

procedure TRALIndyServer.OnCommandProcess(AContext: TIdContext;
  ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo);
var
  vRequest: TRALRequest;
  vResponse: TRALResponse;
  vInt: IntegerRAL;
  vKeepAlive: boolean;
  vContext: TRALIndyStreamContext;
  vUpgrade: TRALUpgradeHandler;
  vTransport: TRALIndyUpgradeTransport;
  vHead: StringRAL;
begin
  vContext := nil;
  vRequest := CreateRequest;
  vResponse := CreateResponse;

  try
    try
      with vRequest do
      begin
        AddHeader('RALEngine', ENGINEINDY);
        ClientInfo.IP := StringRAL(ARequestInfo.RemoteIP);
        ClientInfo.Port := AContext.Binding.PeerPort;
        { the socket of this connection with the peer's port above it: the system
          hands a closed socket's handle to the next connection }
        ClientInfo.ConnectionID := (Int64RAL(AContext.Binding.PeerPort) shl 48) xor
          Int64RAL(AContext.Binding.Handle);
        ClientInfo.MACAddress := '';
        ClientInfo.UserAgent := StringRAL(ARequestInfo.UserAgent);

        ContentType := StringRAL(ARequestInfo.ContentType);
        // the request's own, not the empty response's
        ContentDisposition := StringRAL(ARequestInfo.ContentDisposition);
        ContentEncoding := StringRAL(ARequestInfo.ContentEncoding);
        AcceptEncoding := StringRAL(ARequestInfo.AcceptEncoding);
        ContentSize := ARequestInfo.ContentLength;

        // Indy decoded the path, the query string came apart (QueryParams)
        SetDecodedPath(StringRAL(ARequestInfo.Document));
        Method := HTTPMethodToRALMethod(StringRAL(ARequestInfo.Command));

        if AContext.Data is TRALAuthorization then
        begin
          Authorization.AuthType := TRALAuthorization(AContext.Data).AuthType;
          Authorization.AuthString := TRALAuthorization(AContext.Data).AuthString;
          AContext.Data.Free;
          AContext.Data := nil;
        end;

        Params.AppendParams(ARequestInfo.RawHeaders, rpkHEADER);
        Params.AppendParams(ARequestInfo.CustomHeaders, rpkHEADER);

        ContentEncription := ParamByName('Content-Encription').AsString;
        AcceptEncription := ParamByName('Accept-Encription').AsString;

        { HTTP/1.1 is persistent by default (RFC 7230 6.3): only an explicit
          "close" ends it. Requiring the keep-alive token closed every
          connection of every 1.1 client that, correctly, does not send it }
        vKeepAlive := SameText(ARequestInfo.Connection, 'keep-alive') or
          ((Pos('1.1', ARequestInfo.Version) > 0) and
           not SameText(ARequestInfo.Connection, 'close'));

        { the query, decoded once, before the validation: a ppValidate plugin reads it.
          Indy's Params mixes the query string with a urlencoded form, both already
          decoded - and AppendParamLine decoded them again, so a '%2B' turned into a
          space: the raw text goes through the one parser }
        Params.AppendParamsText(StringRAL(ARequestInfo.QueryParams), rpkQUERY);

        ValidateRequest(vRequest, vResponse);
        if vResponse.StatusCode < HTTP_BadRequest then
        begin
          Params.AppendParamsText(StringRAL(ARequestInfo.FormParams), rpkFIELD);
          AddCookies(StringRAL(Params.GetKind['Cookie', rpkHEADER].AsString));

          { Indy parsed the Authorization header in OnParseAuthentication;
            without one, the JWT may still be in the raltoken cookie, which
            this engine never looked at (UseCookie did nothing here) }
          if Authorization.AuthType = ratNone then
            DecodeAuth(vRequest);

          { lent, not copied: Indy frees PostStream only after this callback
            returns, and it is a stream of Indy's own making (or ours, from
            OnCreatePostStream) that nobody reads again - so the cipher may
            work on it in place }
          SetWireBody(ARequestInfo.PostStream, boBorrowedWritable);

          Host := StringRAL(ARequestInfo.Host);
          { HttpVersion is the scheme, which the request line does not carry (it
            says HTTP/1.1 over TLS too) }
          if Self.SSLEnabled then
            HttpVersion := 'HTTPS'
          else
            HttpVersion := 'HTTP';
          vInt := Pos('/', ARequestInfo.Version);
          if vInt > 0 then
            Protocol := StringRAL(Copy(ARequestInfo.Version, vInt + 1, 3))
          else
            Protocol := '1.0';

          { PostStream is not emptied: it is the body, and the params read from it
            until the request is freed }
          ARequestInfo.RawHeaders.Clear;
          ARequestInfo.CustomHeaders.Clear;
          ARequestInfo.Cookies.Clear;
          ARequestInfo.Params.Clear;
        end;
      end;

      { what a stream writer needs, should the handler call Send }
      vContext := TRALIndyStreamContext.Create;
      vContext.Context := AContext;
      vContext.KeepAlive := vKeepAlive;
      vContext.ResponseInfo := AResponseInfo;
      vContext.Server := Self;
      vResponse.EngineContext := vContext;
      ProcessCommands(vRequest, vResponse);
      { a stream already went out: it ends now, or waits here while a Detach
        holds it; Indy then finds the headers written and nothing to send }
      if FinishStream(vRequest, vResponse) then
        Exit;
      { a 101: the 101 goes out, and this thread serves the connection until it
        ends; Indy then finds the headers written, nothing to send, and closes }
      vUpgrade := TakeUpgrade(vRequest, vResponse);
      if vUpgrade <> nil then
      begin
        try
          vHead := UpgradeHead(vResponse);
          AResponseInfo.HeaderHasBeenWritten := True;
          AResponseInfo.CloseConnection := True;
          AContext.Connection.IOHandler.Write(RawToBytes(Pointer(vHead)^, Length(vHead)));
          vTransport := TRALIndyUpgradeTransport.Create(AContext);
          try
            vTransport.RemoteIP := vRequest.ClientInfo.IP;
            vTransport.Run(vUpgrade);
          finally
            vTransport.Free;
          end;
        finally
          vUpgrade.Release;
        end;
        Exit;
      end;

      { the body first, handed to Indy at once so nothing can leak it: only
        after TakeWireStream do ContentEncoding and ContentType say what
        was really done (a JPEG goes out uncompressed) }
      AResponseInfo.ContentStream := vResponse.TakeWireStream;
      if AResponseInfo.ContentStream = nil then
        AResponseInfo.ContentStream := TMemoryStream.Create;
      AResponseInfo.FreeContentStream := True;

      { the answer is built: what a plugin took for the request - a slot of
        the concurrency limit - goes back now, before the bytes go out }
      vRequest.Finish;
      FillHeaders(vResponse, AResponseInfo, vKeepAlive);

      { Indy sends no body for a HEAD and leaves its length uncounted, then
        writes Content-Length: 0 - which RFC 9110 9.3.2 forbids unless the
        GET would send nothing. The size of what a GET would send goes
        instead; Indy still keeps the body itself back }
      if ARequestInfo.CommandType = hcHEAD then
        AResponseInfo.ContentLength := AResponseInfo.ContentStream.Size;

      AResponseInfo.WriteContent;
    except
      on e: exception do
      begin
        AnswerFailure(AResponseInfo, string(ErrorText(e)));
        if Assigned(OnServerError) then
          OnServerError(e)
        else if RaiseError then
          raise;
      end;
    end;
  finally
    FreeAndNil(vResponse);
    FreeAndNil(vRequest);
    FreeAndNil(vContext);
  end;
end;

procedure TRALIndyServer.OnCreatePostStream(AContext: TIdContext;
  AHeaders: TIdHeaderList; var VPostStream: TStream);
var
  vSize, vSpool: Int64RAL;
  vLimits: TRALServerPlugin;
begin
  vSize := StrToInt64Def(Trim(AHeaders.Values['Content-Length']), -1);
  vSpool := 0;
  vLimits := FindPlugin(TRALLimitsPlugin);
  if vLimits <> nil then
    vSpool := TRALLimitsPlugin(vLimits).SpoolAbove;

  if (vSize < 0) or (vSize > RALChunkAbove) or ((vSpool > 0) and (vSize > vSpool)) then
    VPostStream := TRALBodyStream.Create(vSize, vSpool);
end;

procedure TRALIndyServer.OnParseAuthentication(AContext: TIdContext;
  const AAuthType, AAuthData: String; var VUsername, VPassword: String;
  var VHandled: Boolean);
var
  vAuth: TRALAuthorization;
  vType: TRALAuthTypes;
begin
  { the scheme the client sent decides, not the one of Authentication: a
    server may have several authenticators (Basic and Digest together), and
    one linked as a plugin only has no Authentication at all. Handled either
    way, so Indy never tries a decoding of its own }
  VHandled := True;
  if not HasAuthentication then
    Exit;
  vType := AuthTypeOf(StringRAL(AAuthType));
  if vType = ratNone then
    Exit;
  vAuth := TRALAuthorization.Create;
  vAuth.AuthType := vType;
  vAuth.AuthString := StringRAL(AAuthData);
  AContext.Data := vAuth;
end;

function TRALIndyServer.TLSProvisioning: TRALTLSProvisioning;
begin
  Result := tpPEMFiles;
end;

function TRALIndyServer.GetTLSCertificate(out ACertificate: TRALTLSCertificate): boolean;
begin
  RALClearTLSCertificate(ACertificate);
  ACertificate.CertificateFile := StringRAL(SSL.SSLOptions.CertFile);
  ACertificate.PrivateKeyFile := StringRAL(SSL.SSLOptions.KeyFile);
  ACertificate.PrivateKeyPassword := SSL.SSLOptions.Key;
  Result := ACertificate.CertificateFile <> '';
end;

function TRALIndyServer.SetTLSCertificate(
  const ACertificate: TRALTLSCertificate): TRALTLSApplyResult;
begin
  SSL.SSLOptions.CertFile := string(ACertificate.CertificateFile);
  SSL.SSLOptions.KeyFile := string(ACertificate.PrivateKeyFile);
  SSL.SSLOptions.Key := ACertificate.PrivateKeyPassword;
  { Indy's own default is TLS 1.0 alone, which nothing current accepts - and
    OpenSSL 3 refuses to negotiate at its default security level. Left at
    that default the certificate would be served to nobody, so the versions
    that still count take its place; a choice of the application stays }
  if SSL.SSLOptions.SSLVersions = [sslvTLSv1] then
    SSL.SSLOptions.SSLVersions := [sslvTLSv1_1, sslvTLSv1_2];
  SSL.Enabled := True;
  Result := tarApplied;

  if not FHttp.Active then
    Exit;
  { a listener opened on plain http cannot turn TLS on; the SSL of the engine
    is not read, the handler tells whether the listener serves TLS }
  if FHttp.IOHandler <> FHandlerSSL then
  begin
    Result := tarRestartNeeded;
    Exit;
  end;
  SSL.SSLOptions.AssignTo(FHandlerSSL.SSLOptions);
  FHandlerSSL.ReplaceCertificate(string(ACertificate.CertificateFile),
    string(ACertificate.PrivateKeyFile));
end;

procedure TRALIndyServer.QuerySSLPort(APort: TIdPort; var VUseSSL: Boolean);
begin
  if APort = Self.Port then
    VUseSSL := True;
end;

procedure TRALIndyServer.SetActive(const AValue: Boolean);
var
  vActive: boolean;
  vUseTLS: boolean;
  vCert, vKey, vPass: StringRAL;
  vMin13: boolean;
begin
  vActive := Active;

  inherited;

  if AValue = vActive then
    Exit;

  FHttp.Active := False;

  { TLS is the TLS plugin's alone: the engine's own SSL.Enabled is not read }
  vUseTLS := AValue and Assigned(TLSLayer) and TLSLayer.TLSLayerEnabled;

  if vUseTLS then
  begin
    if not TLSLayer.TLSLayerFiles(vCert, vKey, vPass, vMin13) then
      raise Exception.Create('Indy serves TLS only from certificate files: ' +
        'give the TLS plugin CertFile and KeyFile');
    SSL.SSLOptions.CertFile := string(vCert);
    SSL.SSLOptions.KeyFile := string(vKey);
    SSL.SSLOptions.Key := vPass;
    { Indy's OpenSSL has no TLS 1.3 switch: 1.2 is the lowest it serves }
    SSL.SSLOptions.SSLVersions := [sslvTLSv1_2];
    SSL.SSLOptions.AssignTo(FHandlerSSL.SSLOptions);

    FHttp.IOHandler := FHandlerSSL;
  end
  else
    FHttp.IOHandler := nil;

  FHttp.Bindings.Clear;
  if IPConfig.IPv6Enabled then
  begin
    with FHttp.Bindings.Add do
    begin
      IP := string(Self.IPConfig.IPv6Bind);
      Port := Self.Port;
      IPVersion := Id_IPv6;
    end;
  end;

  with FHttp.Bindings.Add do
  begin
    IP := string(Self.IPConfig.IPv4Bind);
    Port := Self.Port;
    IPVersion := Id_IPv4;
  end;

  { a bind that fails - port in use, no rights - must leave Active False: the
    base already wrote True, and a server that says it is active while nothing
    listens cannot even be started again, since SetActive(True) is then a
    no-op. Same guard on every engine. }
  try
    FHttp.Active := AValue;
  except
    if AValue then
      inherited SetActive(False);
    raise;
  end;
end;

procedure TRALIndyServer.SetListenQueue(const AValue: IntegerRAL);
begin
  FHttp.ListenQueue := AValue;
end;

procedure TRALIndyServer.SetMaxConnections(const AValue: IntegerRAL);
begin
  FHttp.MaxConnections := AValue;
end;

procedure TRALIndyServer.OnConnect(AContext: TIdContext);
begin
  { Indy reads with no time limit by default: a client that sends nothing, or
    a byte now and then, held its thread for ever }
  if SessionTimeout > 0 then
    AContext.Connection.IOHandler.ReadTimeout := SessionTimeout;
end;

procedure TRALIndyServer.SetSSL(const AValue: TRALIndySSL);
begin
  TRALIndySSL(GetDefaultSSL).Assign(AValue);
end;

procedure TRALIndyServer.SetPort(const AValue: IntegerRAL);
var
  vActive: Boolean;
begin
  if AValue = Port then
    Exit;

  vActive := Self.Active;
  Active := False;

  FHttp.DefaultPort := AValue;

  { inherited before reactivating: SetActive binds Port, which the base class
    stores }
  inherited;
  Active := vActive;
end;

function TRALIndyServer.IPv6IsImplemented: Boolean;
begin
  Result := True;
end;

{ TRALIndySSL }

constructor TRALIndySSL.Create;
begin
  inherited;
  FSSLOptions := TIdSSLOptionsRAL.Create;
end;

destructor TRALIndySSL.Destroy;
begin
  FreeAndNil(FSSLOptions);
  inherited;
end;

procedure TRALIndySSL.SetSSLOptions(const AValue: TIdSSLOptionsRAL);
begin
  RALAssignOwned(FSSLOptions, AValue);
end;

{ TRALIdServerIOHandlerSSL }

type
  /// InitContext is protected in TIdSSLContext.
  TIdSSLContextAccess = class(TIdSSLContext);

destructor TRALIdServerIOHandlerSSL.Destroy;
begin
  FreeRetired;
  FreeAndNil(FRetired);
  inherited;
end;

procedure TRALIdServerIOHandlerSSL.FreeRetired;
var
  vInt: IntegerRAL;
begin
  if FRetired = nil then
    Exit;
  for vInt := 0 to FRetired.Count - 1 do
    TObject(FRetired.Items[vInt]).Free;
  FRetired.Clear;
end;

procedure TRALIdServerIOHandlerSSL.ReplaceCertificate(const ACertFile, AKeyFile: string);
var
  vOld, vNew: TIdSSLContext;
begin
  vOld := fSSLContext;
  { not started yet: Init builds the context from SSLOptions }
  if vOld = nil then
    Exit;

  vNew := vOld.Clone;
  try
    vNew.Parent := Self;
    vNew.CertFile := ACertFile;
    vNew.KeyFile := AKeyFile;
    vNew.DHParamsFile := vOld.DHParamsFile;
    vNew.CipherList := vOld.CipherList;
    vNew.VerifyDirs := vOld.VerifyDirs;
    TIdSSLContextAccess(vNew).InitContext(sslCtxServer);
  except
    vNew.Free;
    raise;
  end;

  if FRetired = nil then
    FRetired := TList.Create;
  FRetired.Add(vOld);
  { a pointer write: Accept reads the field once per connection }
  fSSLContext := vNew;
end;

procedure TRALIdServerIOHandlerSSL.Shutdown;
begin
  { the server closed its connections before shutting its handler down }
  FreeRetired;
  inherited;
end;

{ TIdSSLOptionsRAL }

procedure TIdSSLOptionsRAL.GetPassword(var Password: string);
begin
  Password := string(FKeyPassword);
end;

end.
