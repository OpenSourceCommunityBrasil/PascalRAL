/// fpHTTP server engine: TRALServer over fcl-web's HTTP server (FPC).
unit RALfpHTTPServer;

{$I ..\..\core\PascalRAL.inc}

interface

uses
  Classes, SysUtils, SyncObjs,
  fphttpserver, sslbase, fpHTTP, httpprotocol, fphttpclient, opensslsockets,
  ssockets, HTTPDefs, DateUtils,
  RALServer, RALTypes, RALConsts, RALRequest, RALResponse,
  RALParams, RALTools, RALResponseStream, RALCustomObjects,
  RALExceptions, RALTLSLayer;

{ fcl-web 3.3 gives each connection to a TFPHTTPServerConnectionHandler, where 3.2
  asks CreateConnectionThread for a thread. It also keeps the request body as TBytes
  (ContentBytes), Content being a copy: no unit-level name marks that, and
  DefaultMaxHeaderCount marks a later fcl-web, so it stands for it }
{$IF DECLARED(TFPHTTPServerConnectionHandler)}
  {$DEFINE RALFPHTTPHANDLER}
{$IFEND}
{$IF DECLARED(DefaultMaxHeaderCount)}
  {$DEFINE RALFPHTTPBYTES}
{$IFEND}
{ fcl-web 3.2 (no connection handler) reads a head line with no bound, and its
  HandleRequest is virtual: RAL reads the head itself there. A fcl-web with the
  handler but without the 3.3 limits (FPC Unleashed) keeps its own reading }
{$IF NOT DEFINED(RALFPHTTPBYTES) AND NOT DEFINED(RALFPHTTPHANDLER)}
  {$DEFINE RALFPHTTPHEAD}
{$IFEND}

type

  /// Certificate files of the fpHTTP server.
  TRALfpHTTPCertData = class(TCertificateData)
  private
    function GetFileName(AIndex: Integer) : string;
    procedure SetFileName(AIndex: Integer; AValue : string);
  published
    /// File of the CA chain.
    property CertCAFile: string Index 4 read GetFileName write SetFileName;
    /// Certificate file (PEM).
    property CertificateFile: string Index 0 read GetFileName write SetFileName;
    property CipherList;
    Property HostName;
    property KeyPassword;
    /// PFX file, in place of certificate and key.
    property PFXFile: string Index 3 read GetFileName write SetFileName;
    /// Private key file (PEM).
    property PrivateKeyFile: string Index 2 read GetFileName write SetFileName;
    /// Trusted certificates for client authentication.
    property TrustCertificateFile: string Index 1 read GetFileName write SetFileName;
  end;

  /// TLS settings of the fpHTTP server.
  TRALfpHTTPSSL = class(TRALSSL)
  private
    FSSLOptions: TRALfpHTTPCertData;

    procedure SetSSLOptions(const AValue: TRALfpHTTPCertData);
  public
    constructor Create;
    destructor Destroy; override;
  published
    /// Certificate files.
    property SSLOptions: TRALfpHTTPCertData read FSSLOptions write SetSSLOptions;
  end;

  TRALfpHttpServer = class;

  TRALfpHttpServerCore = class;

  { A thread of the server's pool: takes the connections the accept loop queues,
    one at a time, and ends after WorkerIdleTimeout without work. }
  TRALfpHttpWorker = class(TThread)
  private
    /// Server whose queue it serves.
    FCore: TRALfpHttpServerCore;
  protected
    procedure Execute; override;
  public
    /// A worker of ACore, started.
    constructor Create(ACore: TRALfpHttpServerCore);
  end;

  /// fcl-web's server with the RAL worker pool and connection count.
  TRALfpHttpServerCore = class(TFPHttpServer)
  private
    /// Connections being served.
    FActive: TList;
    /// Guards the certificate while it is swapped.
    FCertLock: TCriticalSection;
    /// Workers waiting for a connection.
    FIdle: Integer;
    { the pool: connections accepted and not taken yet, the ones being
      handled, how many workers wait for one and how many are alive }
    FPoolLock: TCriticalSection;
    /// Accepted connections waiting for a worker.
    FQueue: TList;
    { workers created and not waiting yet: each will take a queued connection,
      so they count as waiting when the queue decides to start another }
    FStarting: Integer;
    /// The server stops: workers end.
    FStopping: Boolean;
    /// Wakes a waiting worker.
    FWake: TEvent;
    /// Workers alive.
    FWorkers: Integer;

    /// Closes the socket of every connection queued or being handled.
    procedure CloseConnections;
    /// Takes AConnection out of the list and frees it.
    procedure ConnectionDone(AConnection: TFPHTTPConnection);
    /// How many connections are queued or being handled.
    function PoolCount: Integer;
    { queues the connection for a worker of the pool, starting one only when
      none is waiting }
    procedure QueueConnection(AConnection: TFPHTTPConnection);
    { the next connection for a worker, or nil when it waited
      WorkerIdleTimeout for nothing or the server is stopping. AFirst: the
      worker's first call, when it stops counting as starting }
    function TakeConnection(AFirst: Boolean): TFPHTTPConnection;
  protected
    /// Turns Nagle off on the accepted socket - see the implementation.
    function CreateConnection(Data: TSocketStream): TFPHTTPConnection; override;
    { a response that can be told to write nothing more: the 101 of an upgrade
      goes straight on the socket, and fcl-web must add nothing after it }
    function CreateResponse(ARequest: TFPHTTPConnectionRequest): TFPHTTPConnectionResponse; override;
    { every TLS connection copies CertificateData into a socket handler of its
      own (CreateSSLSocketHandler): under the lock, so a certificate replaced
      meanwhile is copied whole, never half }
    function GetSocketHandler(const AUseSSL: Boolean): TSocketHandler; override;
    { the accept loop; when it raises (the port cannot be opened, a client's
      socket handler cannot be built) the listening socket is freed, so the
      server is inactive again instead of a port that accepts nothing }
    procedure StartServerSocket; override;
  {$IFDEF RALFPHTTPHANDLER}
    /// Answers the handler that gives every connection to the pool.
    function CreateConnectionHandler: TFPHTTPServerConnectionHandler; override;
  {$ELSE}
    { queues the connection for the pool instead of starting a thread for it.
      fcl-web ignores what this returns }
    function CreateConnectionThread(Conn: TFPHTTPConnection): TFPHTTPConnectionThread; override;
  {$ENDIF}
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    { the limits of the request head where fcl-web reads it with limits of its own
      (3.3: each line to ASize, ACount header lines); on 3.2 the connection reads
      the head itself (TRALfpHttpConnection) }
    procedure ApplyHeadLimits(ASize, ACount: Integer);
    { the ceiling on open connections, 0 for none, where fcl-web applies it
      itself instead of asking OnAllowConnect }
    procedure ApplyMaxConnections(AValue: Integer);
    { the certificate of the connections accepted from now on: fcl-web builds
      an OpenSSL context per connection from CertificateData, so replacing it
      is the whole swap, with the server running }
    procedure ReplaceCertificateData(ASource: TCertificateData);
    { waits until every connection has been handled and every worker has
      ended. Past ATimeoutMs it closes the sockets still open (a client that
      connected and never sent a request would otherwise hold a worker
      forever) and waits again }
    procedure WaitHandlers(ATimeoutMs: Integer);
  end;

  /// Thread of the accept loop.
  TRALfpHttpServerThread = class(TThread)
  private
    /// The fcl-web server.
    FHttp: TRALfpHttpServerCore;
    /// Why the port could not be opened; empty when it listens.
    FListenError: string;
    { set once the port listens (or failed to): Active := True waits for it,
      so a client connecting right after finds the port open }
    FListening: TEvent;
    /// The RAL server.
    FParent: TRALfpHttpServer;
    /// Accept idle timeout configured, put back once the socket listens.
    FUserIdleTimeout: Integer;

    { The socket listens (first idle call or first connection of the accept loop):
      the configured idle timeout goes back. }
    procedure ListenConfirmed(Sender: TObject);
    /// Idle call of the accept loop: confirms the socket listens.
    procedure OnAcceptIdle(Sender: TObject);
  protected
    /// Files the Authorization header of ARequest into AResult.
    procedure DecodeAuth(ARequest: TFPHTTPConnectionRequest; AResult: TRALRequest);
    procedure Execute; override;
    { The status, headers and cookies of AResponse into fcl-web's response, after
      TakeWireStream said what was done to the body }
    procedure FillHeaders(ARequest: TRALRequest; AResponse: TRALResponse;
      AHttpResponse: TFPHTTPConnectionResponse);
    function GetActive: boolean;
    function GetPort: IntegerRAL;
    function GetQueueSize: Word;
    /// Base URL of the server.
    function GetURLServer: StringRAL;
    procedure SetActive(AValue: boolean);
    procedure SetPort(AValue: IntegerRAL);
    procedure SetQueueSize(const AValue: Word);
    {$IFDEF RALHasThreadTerminatedSet}
    procedure TerminatedSet; override;
    {$ENDIF}
    { one bounded GET to the server itself: fcl-web's accept loop only
      notices it was stopped when a connection arrives }
    procedure WakeUpAccept;
    { fcl-web asks before it accepts, which is where a connection ceiling has
      to be answered - see TRALfpHttpServer.MaxConnections }
    procedure OnAllowConnect(Sender: TObject; ASocket: Longint; var AAllow: Boolean);
    { Handles a request: turns it into a TRALRequest, runs the server, writes the
      answer. }
    procedure OnCommandProcess(Sender: TObject; var ARequest: TFPHTTPConnectionRequest;
                               var AResponse: TFPHTTPConnectionResponse);
  public
    /// The thread of AOwner.
    constructor Create(AOwner: TRALfpHttpServer);
    destructor Destroy; override;
  published
    /// The server listens.
    property Active: boolean read GetActive write SetActive;
    /// Port listened.
    property Port: IntegerRAL read GetPort write SetPort;
    /// Listen backlog.
    property QueueSize: Word read GetQueueSize write SetQueueSize;
  end;

  /// fpHTTP server engine (fcl-web), one request per connection.
  TRALfpHttpServer = class(TRALServer)
  private
    /// Thread of the accept loop.
    FHttpThread: TRALfpHttpServerThread;
    FMaxConnections: IntegerRAL;
    FMaxHeaderCount: IntegerRAL;
    FMaxHeaderSize: IntegerRAL;
  protected
    function CreateRALSSL: TRALSSL; override;
    function GetQueueSize: Word;
    function GetSSL: TRALfpHTTPSSL;
    procedure SetActive(const AValue: boolean); override;
    procedure SetMaxConnections(const AValue: IntegerRAL);
    procedure SetPort(const AValue: IntegerRAL); override;
    procedure SetQueueSize(const AValue: Word);
    procedure SetSSL(const AValue: TRALfpHTTPSSL);
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    { The writer of a stream: headers by fcl-web, without Content-Length, then the
      body straight on the socket, chunked on HTTP/1.1 }
    function CreateStreamWriter(ARequest: TRALRequest; AResponse: TRALResponse): TRALStreamWriter; override;
    function GetTLSCertificate(out ACertificate: TRALTLSCertificate): boolean; override;
    function SetTLSCertificate(const ACertificate: TRALTLSCertificate): TRALTLSApplyResult; override;
    class function SupportsLiveStream: boolean; override;
    { True: an upgraded connection stays on the worker thread that answered its
      handshake (the pool grows as needed), TLS included }
    class function SupportsWebSocket: boolean; override;
    function TLSProvisioning: TRALTLSProvisioning; override;
  published
    { Most connections open at once, 1000 by default (each holds a worker thread);
      past it a new connection is refused, no open one is dropped. 0 is no limit. }
    property MaxConnections: IntegerRAL read FMaxConnections write SetMaxConnections
      default RALDefaultMaxConnections;
    { Most header lines of a request, 1000 by default; past it the answer is 431.
      0 is no limit. Read when the server starts }
    property MaxHeaderCount: IntegerRAL read FMaxHeaderCount write FMaxHeaderCount
      default DEFAULTREQUESTHEADLINES;
    { Largest head of a request in bytes, request line and header lines, 64 KB by
      default; past it the answer is 431. On fcl-web 3.3, which reads the head
      itself, each line is held to it. 0 is no limit. Read when the server starts }
    property MaxHeaderSize: IntegerRAL read FMaxHeaderSize write FMaxHeaderSize
      default DEFAULTREQUESTHEADSIZE;
    /// Listen backlog (SOMAXCONN by default).
    property QueueSize : Word read GetQueueSize write SetQueueSize;
    /// TLS settings.
    property SSL: TRALfpHTTPSSL read GetSSL write SetSSL;
  end;

implementation

uses
  // the SOMAXCONN constant
  {$IFDEF RALWINDOWS}
    WinSock2,
  {$ELSE}
    // select and recv of the stream writer - before sockets, whose names must win
    BaseUnix,
  {$ENDIF}
  // CloseSocket for the handlers still open past the wait
  sockets,
  RALMIMETypes, RALUpgrade, RALContent, RALErrorCodes,
  // RALfpOpenSSLAvailable
  RALfpHTTPClient;

{$IFDEF RALFPHTTPHEAD}
threadvar
  { the status the head of the request this thread handles was refused with
    (TRALfpHttpConnection.HandleRequest), 0 when it was not: fcl-web 3.2 calls
    the request handler on the thread that read the head }
  gfpHeadRefused: IntegerRAL;
{$ENDIF}

type
  { The connection fcl-web makes for each socket, reading the body as it
    arrives: a declared Content-Length reserves nothing ahead, and one above
    RALRequestBodyLimit (the limits plugin's MaxRequestSize, else
    RALMaxRequestBody) is not read at all (the answer is 413). On fcl-web 3.2,
    which reads a head line with no bound, it reads the head first, held to
    the server's MaxHeaderSize and MaxHeaderCount. It has no field of its own:
    CreateConnection turns fcl-web's object into it. }
  TRALfpHttpConnection = class(TFPHTTPConnection)
  {$IFDEF RALFPHTTPHEAD}
  private
    { Reads the head into fcl-web's buffer, where fcl-web takes it from. 0: read
      (or the peer closed after part of it, which fcl-web reads as it did);
      431: refused, the buffer holds a stand-in head the request handler answers
      with that status; -1: nothing to answer (a failed read, or no byte) }
    function ReadHead: IntegerRAL;
    { After a refused head: reads what the client still sends, for a while, so
      closing does not reset the connection before the answer is read }
    procedure Linger;
  {$ENDIF}
  protected
    procedure ReadRequestContent(ARequest: TFPHTTPConnectionRequest); override;
  {$IFDEF RALFPHTTPHEAD}
  public
    /// The head by ReadHead, then fcl-web's handling.
    procedure HandleRequest; override;
  {$ENDIF}
  end;

  /// Reaches the protected TRequest.InitContent.
  TRALfpRequestAccess = class(TFPHTTPConnectionRequest);

{$IFNDEF RALFPHTTPBYTES}
  { The fields of fcl-web 3.2's TFPHTTPConnection, in its order: what it read
    past the head waits in FBuffer, which is private. Read only after FServer
    and FSocket are found where this says. }
  TRALfpConnectionFields = class(TObject)
  public
    /// fcl-web's FOnError.
    FOnError: TRequestErrorHandler;
    /// fcl-web's FServer.
    FServer: TFPCustomHTTPServer;
    /// fcl-web's FSocket.
    FSocket: TSocketStream;
    /// fcl-web's FBuffer.
    FBuffer: AnsiString;
  end;
{$ENDIF}

  /// What the stream writer needs of one request, kept for as long as its callback runs.
  TRALfpHttpStreamContext = class
  public
    /// The fcl-web request.
    HttpRequest: TFPHTTPConnectionRequest;
    /// The fcl-web response.
    HttpResponse: TFPHTTPConnectionResponse;
    /// The RAL request.
    Request: TRALRequest;
    /// Thread that serves it.
    Thread: TRALfpHttpServerThread;
  end;

  { TRALfpHttpStreamWriter }

  /// Writer of a streamed response straight on the connection socket.
  TRALfpHttpStreamWriter = class(TRALStreamWriter)
  private
    /// Request and connection the stream belongs to.
    FContext: TRALfpHttpStreamContext;
  public
    /// A writer for AContext.
    constructor Create(AContext: TRALfpHttpStreamContext);

    function Alive: boolean; override;
    procedure WriteHead(AResponse: TRALHTTPHeaderInfo; AStatusCode: IntegerRAL); override;
    function WriteRaw(const ABuffer; ASize: IntegerRAL): boolean; override;
  end;

{ TRALfpHttpStreamWriter }

constructor TRALfpHttpStreamWriter.Create(AContext: TRALfpHttpStreamContext);
begin
  inherited Create;
  FContext := AContext;
end;

function TRALfpHttpStreamWriter.Alive: boolean;
var
  vHandle: LongInt;
  vByte: Byte;
  {$IFDEF RALWindows}
  vSet: WinSock2.TFDSet;
  vTime: WinSock2.TTimeVal;
  {$ELSE}
  vPoll: pollfd;
  {$ENDIF}
begin
  Result := True;
  if (FContext.HttpRequest.Connection = nil) or
     (FContext.HttpRequest.Connection.Socket = nil) then
    Exit;
  vHandle := FContext.HttpRequest.Connection.Socket.Handle;
  { the client sends nothing more on this connection: readable means it closed
    (recv answers 0) or broke }
  {$IFDEF RALWindows}
  vTime.tv_sec := 0;
  vTime.tv_usec := 0;
  WinSock2.FD_ZERO(vSet);
  WinSock2.FD_SET(WinSock2.TSocket(vHandle), vSet);
  if WinSock2.select(0, @vSet, nil, nil, @vTime) > 0 then
    Result := WinSock2.recv(WinSock2.TSocket(vHandle), vByte, 1, MSG_PEEK) > 0;
  {$ELSE}
  // poll, not select: a descriptor past FD_SETSIZE (1024) breaks select
  vPoll.fd := vHandle;
  vPoll.events := POLLIN;
  vPoll.revents := 0;
  if fpPoll(@vPoll, 1, 0) > 0 then
    Result := fpRecv(vHandle, @vByte, 1, MSG_PEEK) > 0;
  {$ENDIF}
end;

procedure TRALfpHttpStreamWriter.WriteHead(AResponse: TRALHTTPHeaderInfo;
  AStatusCode: IntegerRAL);
var
  vMs: LongInt;
  {$IFNDEF RALWindows}
  vTime: TTimeVal;
  {$ENDIF}
begin
  FContext.Thread.FillHeaders(FContext.Request, TRALResponse(AResponse), FContext.HttpResponse);
  FContext.HttpResponse.Code := AStatusCode;
  if Chunked then
    FContext.HttpResponse.CustomHeaders.Add('Transfer-Encoding=chunked');
  // a client that stops reading cannot hold a Send for good
  if (SendTimeout > 0) and (FContext.HttpRequest.Connection <> nil) and
     (FContext.HttpRequest.Connection.Socket <> nil) then
  begin
    vMs := SendTimeout;
    {$IFDEF RALWindows}
    fpsetsockopt(FContext.HttpRequest.Connection.Socket.Handle, SOL_SOCKET, SO_SNDTIMEO,
      @vMs, SizeOf(vMs));
    {$ELSE}
    vTime.tv_sec := vMs div 1000;
    vTime.tv_usec := (vMs mod 1000) * 1000;
    fpsetsockopt(FContext.HttpRequest.Connection.Socket.Handle, SOL_SOCKET, SO_SNDTIMEO,
      @vTime, SizeOf(vTime));
    {$ENDIF}
  end;
  // no ContentStream was given, so fcl-web writes no Content-Length
  FContext.HttpResponse.SendHeaders;
end;

function TRALfpHttpStreamWriter.WriteRaw(const ABuffer; ASize: IntegerRAL): boolean;
begin
  Result := (FContext.HttpRequest.Connection <> nil) and
    (FContext.HttpRequest.Connection.Socket <> nil);
  if not Result then
    Exit;
  try
    FContext.HttpRequest.Connection.Socket.WriteBuffer(ABuffer, ASize);
  except
    Result := False;
  end;
end;

type
  { fcl-web's response, silent once an upgrade wrote its own 101: what fcl-web
    sends when the handler returns would land after the last WebSocket frame }
  TRALfpHttpResponse = class(TFPHTTPConnectionResponse)
  private
    FSilent: boolean;
  protected
    procedure DoSendContent; override;
    procedure DoSendHeaders(Headers: TStrings); override;
  public
    /// Nothing more goes out.
    property Silent: boolean read FSilent write FSilent;
  end;

  { The connection of an upgraded request on fcl-web's socket stream (TLS
    included): the worker thread of the request runs it until it ends }
  TRALfpHttpUpgradeTransport = class(TRALBlockingUpgradeTransport)
  private
    /// The socket stream of the connection.
    FSocket: TSocketStream;
  protected
    procedure DoClose; override;
    function DoRead(var ABuffer; ACount: IntegerRAL): IntegerRAL; override;
    function DoWrite(const ABuffer; ASize: IntegerRAL): boolean; override;
    function WaitReadable(ATimeout: IntegerRAL): boolean; override;
  public
    /// A transport over ASocket, which fcl-web keeps and frees.
    constructor Create(ASocket: TSocketStream);

    procedure SetSendTimeout(AMilliseconds: IntegerRAL); override;
  end;

{ TRALfpHttpResponse }

procedure TRALfpHttpResponse.DoSendContent;
begin
  if not FSilent then
    inherited DoSendContent;
end;

procedure TRALfpHttpResponse.DoSendHeaders(Headers: TStrings);
begin
  if not FSilent then
    inherited DoSendHeaders(Headers);
end;

{ TRALfpHttpUpgradeTransport }

constructor TRALfpHttpUpgradeTransport.Create(ASocket: TSocketStream);
begin
  inherited Create;
  FSocket := ASocket;
end;

procedure TRALfpHttpUpgradeTransport.DoClose;
begin
  // the read waiting on the socket returns; fcl-web closes the handle (2: both ways)
  fpshutdown(FSocket.Handle, 2);
end;

function TRALfpHttpUpgradeTransport.DoRead(var ABuffer; ACount: IntegerRAL): IntegerRAL;
begin
  try
    Result := FSocket.Read(ABuffer, ACount);
  except
    Result := -1;
  end;
end;

function TRALfpHttpUpgradeTransport.DoWrite(const ABuffer; ASize: IntegerRAL): boolean;
var
  vData: PByte;
  vSent: LongInt;
begin
  Result := False;
  vData := @ABuffer;
  while ASize > 0 do
  begin
    vSent := FSocket.Write(vData^, ASize);
    if vSent <= 0 then
      Exit;
    Inc(vData, vSent);
    Dec(ASize, vSent);
  end;
  Result := True;
end;

function TRALfpHttpUpgradeTransport.WaitReadable(ATimeout: IntegerRAL): boolean;
var
  vHandle: LongInt;
  {$IFDEF RALWindows}
  vSet: WinSock2.TFDSet;
  vTime: WinSock2.TTimeVal;
  {$ELSE}
  vPoll: pollfd;
  {$ENDIF}
begin
  vHandle := FSocket.Handle;
  { a whole TLS record is read at once (16 KB at most), so nothing waits inside
    OpenSSL that the socket does not show }
  {$IFDEF RALWindows}
  vTime.tv_sec := ATimeout div 1000;
  vTime.tv_usec := (ATimeout mod 1000) * 1000;
  WinSock2.FD_ZERO(vSet);
  WinSock2.FD_SET(WinSock2.TSocket(vHandle), vSet);
  Result := WinSock2.select(0, @vSet, nil, nil, @vTime) <> 0;
  {$ELSE}
  // poll, not select: a descriptor past FD_SETSIZE (1024) breaks select
  vPoll.fd := vHandle;
  vPoll.events := POLLIN;
  vPoll.revents := 0;
  Result := fpPoll(@vPoll, 1, ATimeout) <> 0;
  {$ENDIF}
end;

procedure TRALfpHttpUpgradeTransport.SetSendTimeout(AMilliseconds: IntegerRAL);
var
  vMs: LongInt;
  {$IFNDEF RALWindows}
  vTime: TTimeVal;
  {$ENDIF}
begin
  if AMilliseconds <= 0 then
    Exit;
  vMs := AMilliseconds;
  {$IFDEF RALWindows}
  fpsetsockopt(FSocket.Handle, SOL_SOCKET, SO_SNDTIMEO, @vMs, SizeOf(vMs));
  {$ELSE}
  vTime.tv_sec := vMs div 1000;
  vTime.tv_usec := (vMs mod 1000) * 1000;
  fpsetsockopt(FSocket.Handle, SOL_SOCKET, SO_SNDTIMEO, @vTime, SizeOf(vTime));
  {$ENDIF}
end;

{$IFDEF RALFPHTTPHANDLER}
type
  { Gives every connection fcl-web accepts to the server's pool, whatever
    ThreadMode says: the pool's workers handle it and free it }
  TRALfpHttpConnectionHandler = class(TFPHTTPServerConnectionHandler)
  private
    /// The server this handler belongs to.
    function Core: TRALfpHttpServerCore;
  protected
    /// Takes the connection out of the pool and frees it.
    procedure RemoveConnection(aConnection: TFPHTTPConnection); override;
  public
    /// Does nothing: a worker takes each connection as soon as it is queued.
    procedure CheckRequests; override;
    /// Closes the socket of every connection queued or being handled.
    procedure CloseSockets; override;
    /// How many connections are queued or being handled.
    function GetActiveConnectionCount: Integer; override;
    /// Queues the connection for a worker of the pool.
    procedure HandleConnection(aConnection: TFPHTTPConnection); override;
  end;
{$ENDIF}

{ The listen backlog, as large as the system allows and fcl-web can keep: it
  holds QueueSize in a Word, and Windows' SOMAXCONN is $7FFFFFFF. Assigned
  straight, the constant was cut to 65535 by the assignment itself - and a
  build with range checks (-Cr) refused to compile it }
function ListenBacklog: Word;
var
  vMax: Int64;
begin
  vMax := SOMAXCONN;
  if vMax > High(Word) then
    vMax := High(Word);
  Result := vMax;
end;

{ Answers a request whose handling raised outside ProcessCommands with the
  server's error rules, dropping the headers set on the answer. }
procedure AnswerFailure(AResponse: TFPHTTPConnectionResponse; const AMessage: string);
begin
  if AResponse.HeadersSent then
    Exit;
  AResponse.FreeContentStream := True; // this request's, assigned or not yet owned
  AResponse.ContentStream := nil;
  AResponse.CustomHeaders.Clear;
  AResponse.Cookies.Clear;
  AResponse.WWWAuthenticate := '';
  AResponse.ContentEncoding := '';
  AResponse.Code := HTTP_InternalError;
  AResponse.ContentType := rctTEXTPLAIN;
  AResponse.Content := AMessage;
  AResponse.Connection := 'close'; // one request per connection - see OnCommandProcess
end;

{ TRALfpHTTPCertData }

function TRALfpHTTPCertData.GetFileName(AIndex: Integer): string;
begin
  case AIndex of
    0 : Result := Certificate.FileName;
    1 : Result := TrustedCertificate.FileName;
    2 : Result := PrivateKey.FileName;
    3 : Result := PFX.FileName;
    4 : Result := CertCA.FileName;
  end;
end;

procedure TRALfpHTTPCertData.SetFileName(AIndex: Integer; AValue: string);
begin
  case AIndex of
    0 : Certificate.FileName := AValue;
    1 : TrustedCertificate.FileName := AValue;
    2 : PrivateKey.FileName := AValue;
    3 : PFX.FileName := AValue;
    4 : CertCA.FileName := AValue;
  end;
end;

const
  { how long a worker of the pool waits for the next connection before it
    ends: the pool follows the load down, and a burst finds the threads of
    the previous one still there }
  WorkerIdleTimeout = 10000;
  { a wait is never longer than this: a signal two connections collapsed into
    one costs at most this much, never a whole idle timeout }
  WorkerWaitStep = 1000;

{ TRALfpHttpWorker }

constructor TRALfpHttpWorker.Create(ACore: TRALfpHttpServerCore);
begin
  FCore := ACore;
  FreeOnTerminate := True;
  inherited Create(False);
end;

procedure TRALfpHttpWorker.Execute;
var
  vConnection: TFPHTTPConnection;
  vCore: TRALfpHttpServerCore;
  vFirst: Boolean;
begin
  vCore := FCore;
  vFirst := True;
  try
    repeat
      vConnection := vCore.TakeConnection(vFirst);
      vFirst := False;
      if vConnection = nil then
        Break;
      try
        try
          vConnection.HandleRequest;
        finally
          { out of the list first, then the connection (and the server's count):
            WaitHandlers frees the server only once both are gone }
          vCore.ConnectionDone(vConnection);
          vConnection.Free;
        end;
      except
        // silently ignore errors, as fcl-web does
      end;
    until False;
  finally
    { the last thing this thread does to the server: WaitHandlers frees it
      once the count of workers is zero }
    InterLockedDecrement(vCore.FWorkers);
  end;
end;

{ TRALfpHttpServerCore }

constructor TRALfpHttpServerCore.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FCertLock := TCriticalSection.Create;
  FPoolLock := TCriticalSection.Create;
  FWake := TEvent.Create(nil, False, False, '');
  FQueue := TList.Create;
  FActive := TList.Create;
  { of the limits fcl-web 3.3 added, the connection ceiling is MaxConnections
    (ApplyMaxConnections), the time limit SessionTimeout (CreateConnection),
    the head's the server's MaxHeaderSize and MaxHeaderCount (ApplyHeadLimits)
    and the body's size the plugins'. KeepConnections stays off - one request
    per connection }
  {$IF DECLARED(DefaultMaxLiveConnectionCount)}
  MaxLiveConnectionCount := 0;
  Send503OnMaxConnections := False;
  {$IFEND}
  ApplyHeadLimits(DEFAULTREQUESTHEADSIZE, DEFAULTREQUESTHEADLINES);
  {$IF DECLARED(DefaultRequestReadTimeout)}
  RequestReadTimeout := 0;
  StrictASCIIURL := False;
  {$IFEND}
end;

procedure TRALfpHttpServerCore.ApplyHeadLimits(ASize, ACount: Integer);
begin
  {$IF DECLARED(DefaultMaxHeaderCount)}
  MaxLineLength := ASize;
  MaxHeaderCount := ACount;
  {$IFEND}
end;

procedure TRALfpHttpServerCore.ApplyMaxConnections(AValue: Integer);
begin
  { fcl-web asks OnAllowConnect where it has no ceiling of its own, and stops
    asking where it has one: read on every accept, like OnAllowConnect }
  {$IF DECLARED(DefaultMaxLiveConnectionCount)}
  MaxLiveConnectionCount := AValue;
  {$IFEND}
end;

destructor TRALfpHttpServerCore.Destroy;
begin
  inherited Destroy;
  FreeAndNil(FCertLock);
  FreeAndNil(FQueue);
  FreeAndNil(FActive);
  FreeAndNil(FWake);
  FreeAndNil(FPoolLock);
end;

function TRALfpHttpServerCore.TakeConnection(AFirst: Boolean): TFPHTTPConnection;
var
  vDeadline, vNow: QWord;
  vWait: QWord;
begin
  Result := nil;
  vDeadline := GetTickCount64 + WorkerIdleTimeout;
  FPoolLock.Acquire;
  try
    if AFirst then
      Dec(FStarting);
    Inc(FIdle);
    repeat
      if FQueue.Count > 0 then
      begin
        Result := TFPHTTPConnection(FQueue[0]);
        FQueue.Delete(0);
        FActive.Add(Result);
        Break;
      end;
      vNow := GetTickCount64;
      if FStopping or (vNow >= vDeadline) then
        Break;
      vWait := vDeadline - vNow;
      if vWait > WorkerWaitStep then
        vWait := WorkerWaitStep;
      FPoolLock.Release;
      try
        FWake.WaitFor(vWait);
      finally
        FPoolLock.Acquire;
      end;
    until False;
    Dec(FIdle);
    { the event wakes one worker: pass it on while there is still work, or a
      stop, and someone else waiting }
    if ((FQueue.Count > 0) or FStopping) and (FIdle > 0) then
      FWake.SetEvent;
  finally
    FPoolLock.Release;
  end;
end;

procedure TRALfpHttpServerCore.ConnectionDone(AConnection: TFPHTTPConnection);
begin
  FPoolLock.Acquire;
  try
    FActive.Remove(AConnection);
  finally
    FPoolLock.Release;
  end;
end;

function TRALfpHttpServerCore.GetSocketHandler(const AUseSSL: Boolean): TSocketHandler;
begin
  if not AUseSSL then
  begin
    Result := inherited GetSocketHandler(AUseSSL);
    Exit;
  end;

  FCertLock.Acquire;
  try
    Result := inherited GetSocketHandler(AUseSSL);
  finally
    FCertLock.Release;
  end;
end;

procedure TRALfpHttpServerCore.StartServerSocket;
begin
  try
    inherited StartServerSocket;
  except
    { fcl-web frees its server socket only after a loop that returned:
      without this, Active stayed True with the port listening and nobody
      accepting, clients hung, and the Port of the stop raised }
    FreeServerSocket;
    raise;
  end;
end;

procedure TRALfpHttpServerCore.ReplaceCertificateData(ASource: TCertificateData);
begin
  FCertLock.Acquire;
  try
    CertificateData.Assign(ASource);
  finally
    FCertLock.Release;
  end;
end;

function TRALfpHttpServerCore.CreateConnection(Data: TSocketStream): TFPHTTPConnection;
var
  vNoDelay: LongInt;
begin
  { fcl-web never sets TCP_NODELAY, and it answers with two sends -
    DoSendHeaders writes the status line and the headers, DoSendContent the
    body. Nagle holds the second one back until the client acknowledges the
    first, and the client delays that acknowledgement by its own timer
    (~40 ms), so every request pays a fixed floor and a single connection tops
    out near 10 requests per second. Every other HTTP server disables it:
    mORMot2 in TCrtSocket.SetupConnection, Indy through
    TIdCustomTCPServer.UseNagle. This is the accepted socket, so it is the one
    that carries the answer. }
  vNoDelay := 1;
  fpsetsockopt(Data.Handle, IPPROTO_TCP, TCP_NODELAY, @vNoDelay, SizeOf(vNoDelay));
  { a client silent for SessionTimeout - before its request, in the middle of
    it - loses the connection, and the worker it held goes back to the pool }
  if (Owner is TRALServer) and (TRALServer(Owner).SessionTimeout > 0) then
    Data.IOTimeout := TRALServer(Owner).SessionTimeout;

  Result := inherited CreateConnection(Data);
  // only the exact class: the subclass adds no field, so the object fits it
  if Result.ClassType = TFPHTTPConnection then
    PPointer(Result)^ := Pointer(TRALfpHttpConnection);
end;

{ TRALfpHttpConnection }

procedure TRALfpHttpConnection.ReadRequestContent(ARequest: TFPHTTPConnectionRequest);
var
  vLimit: Int64RAL;
  vLength: Int64RAL;
{$IFNDEF RALFPHTTPBYTES}
  vFields: TRALfpConnectionFields;
  vBody: string;
  vGot, vRead: Integer;
  vRoom: Int64RAL;
{$ENDIF}
begin
  vLength := ARequest.ContentLength;
  // not read at all past it: the request handler answers 413
  if Server.Owner is TRALServer then
    vLimit := RALRequestBodyLimit(TRALServer(Server.Owner))
  else
    vLimit := RALMaxRequestBody;
  if (vLimit > 0) and (vLength > vLimit) then
    Exit;
  {$IFNDEF RALFPHTTPBYTES}
  vFields := TRALfpConnectionFields(Pointer(Self));
  if (vFields.FSocket = Socket) and (vFields.FServer = Server) then
  begin
    { what came with the head, never past the declared length (fcl-web copied
      all of it into a string of that length), then the rest into room that
      doubles as it fills }
    vGot := Length(vFields.FBuffer);
    if vGot > vLength then
      vGot := vLength;
    vRoom := 65536;
    if vRoom < vGot then
      vRoom := vGot;
    if vRoom > vLength then
      vRoom := vLength;
    SetLength(vBody, vRoom);
    if vGot > 0 then
      Move(Pointer(vFields.FBuffer)^, Pointer(vBody)^, vGot);
    vFields.FBuffer := '';
    while vGot < vLength do
    begin
      if vGot = Length(vBody) then
      begin
        vRoom := 2 * Int64RAL(vGot);
        if vRoom > vLength then
          vRoom := vLength;
        SetLength(vBody, vRoom);
      end;
      vRead := Socket.Read(vBody[vGot + 1], Length(vBody) - vGot);
      // as fcl-web: a failed read ends the connection, a closed one the body
      if vRead < 0 then
        Abort;
      if vRead = 0 then
        Break;
      Inc(vGot, vRead);
    end;
    SetLength(vBody, vGot);
    TRALfpRequestAccess(ARequest).InitContent(vBody);
    Exit;
  end;
  {$ENDIF}
  inherited ReadRequestContent(ARequest);
end;

{$IFDEF RALFPHTTPHEAD}
procedure TRALfpHttpConnection.HandleRequest;
var
  vFields: TRALfpConnectionFields;
  vStatus: IntegerRAL;
begin
  // only where the fields are where the mirror says, under a RAL server
  vFields := TRALfpConnectionFields(Pointer(Self));
  if (vFields.FSocket <> Socket) or (vFields.FServer <> Server) or
     not (Server.Owner is TRALfpHttpServer) then
  begin
    inherited HandleRequest;
    Exit;
  end;
  SetupSocket;
  vStatus := ReadHead;
  if vStatus < 0 then
    Exit;
  gfpHeadRefused := vStatus;
  try
    inherited HandleRequest;
  finally
    gfpHeadRefused := 0;
  end;
  if vStatus <> 0 then
    Linger;
end;

function TRALfpHttpConnection.ReadHead: IntegerRAL;
const
  cReadSize = 4096;
  // what fcl-web parses for a refused head: nothing of the real one reaches it
  cStandIn: AnsiString = 'GET / HTTP/1.1'#13#10#13#10;
var
  vFields: TRALfpConnectionFields;
  vServer: TRALfpHttpServer;
  vHead: AnsiString;
  vLen, vScan, vLineStart, vLines, vRead, vMaxSize, vMaxCount: IntegerRAL;
  vEnd: boolean;
begin
  vFields := TRALfpConnectionFields(Pointer(Self));
  vServer := TRALfpHttpServer(Server.Owner);
  vMaxSize := vServer.MaxHeaderSize;
  vMaxCount := vServer.MaxHeaderCount;
  vHead := vFields.FBuffer;
  vLen := Length(vHead);
  vScan := 1;
  vLineStart := 1;
  vLines := 0;
  vEnd := False;
  Result := 0;
  repeat
    { the lines ended in what came since the last look, split at CRLF as
      fcl-web splits them; a CR at the end waits for the next read }
    while (vScan < vLen) and (Result = 0) and not vEnd do
      if (vHead[vScan] = #13) and (vHead[vScan + 1] = #10) then
      begin
        // an empty line after the request line ends the head
        if (vScan = vLineStart) and (vLines > 0) then
          vEnd := True
        else
        begin
          Inc(vLines);
          // the request line is no header line
          if (vMaxCount > 0) and (vLines - 1 > vMaxCount) then
            Result := HTTP_HeaderFieldsTooLarge;
          vLineStart := vScan + 2;
        end;
        Inc(vScan, 2);
      end
      else
        Inc(vScan);
    if (Result = 0) and (vMaxSize > 0) and
       ((vEnd and (vScan - 1 > vMaxSize)) or ((not vEnd) and (vLen > vMaxSize))) then
      Result := HTTP_HeaderFieldsTooLarge;
    if (Result <> 0) or vEnd then
      Break;
    if Length(vHead) - vLen < cReadSize then
      SetLength(vHead, 2 * Length(vHead) + cReadSize);
    vRead := Socket.Read(vHead[vLen + 1], cReadSize);
    if vRead <= 0 then
    begin
      { a failed read or no byte at all: nothing to answer. Part of a head and
        the end of the connection: fcl-web reads that part, as it did }
      if (vRead < 0) or (vLen = 0) then
        Result := -1;
      Break;
    end;
    Inc(vLen, vRead);
  until False;
  if Result = HTTP_HeaderFieldsTooLarge then
    vFields.FBuffer := cStandIn
  else if Result = 0 then
  begin
    // the head and what came after it (the start of the body): fcl-web's to read
    SetLength(vHead, vLen);
    vFields.FBuffer := vHead;
  end;
end;

procedure TRALfpHttpConnection.Linger;
var
  vBuf: array[0..4095] of Byte;
  vDeadline: QWord;
begin
  try
    // a FIN after the answer, where TLS does not end the connection its own way
    if not TRALfpHttpServer(Server.Owner).SSL.Enabled then
      fpshutdown(Socket.Handle, 1);
    Socket.IOTimeout := 500;
    vDeadline := GetTickCount64 + 2000;
    while (Socket.Read(vBuf, SizeOf(vBuf)) > 0) and (GetTickCount64 < vDeadline) do
      ;
  except
    // the client is gone
  end;
end;
{$ENDIF}

function TRALfpHttpServerCore.CreateResponse(ARequest: TFPHTTPConnectionRequest): TFPHTTPConnectionResponse;
begin
  Result := TRALfpHttpResponse.Create(ARequest);
end;

{$IFDEF RALFPHTTPHANDLER}
function TRALfpHttpServerCore.CreateConnectionHandler: TFPHTTPServerConnectionHandler;
begin
  Result := TRALfpHttpConnectionHandler.Create(Self);
end;
{$ELSE}
function TRALfpHttpServerCore.CreateConnectionThread(Conn: TFPHTTPConnection): TFPHTTPConnectionThread;
begin
  Result := nil;
  QueueConnection(Conn);
end;
{$ENDIF}

procedure TRALfpHttpServerCore.QueueConnection(AConnection: TFPHTTPConnection);
var
  vStart: Boolean;
begin
  FPoolLock.Acquire;
  try
    FQueue.Add(AConnection);
    { a new worker only when every one waiting already has a connection to
      take: a route that blocks never holds up the next connection, the same
      as with a thread per connection. The workers still starting count as
      waiting: with the CPU busy a new thread takes a while to run, and
      counting only FIdle started one more per connection meanwhile - 4454
      threads and 7 GB in one second of one-request connections on a two-core
      Windows machine, until the heap failed }
    vStart := FIdle + FStarting < FQueue.Count;
    if vStart then
    begin
      Inc(FStarting);
      InterLockedIncrement(FWorkers);
    end;
    FWake.SetEvent;
  finally
    FPoolLock.Release;
  end;
  if vStart then
    try
      TRALfpHttpWorker.Create(Self);
    except
      FPoolLock.Acquire;
      try
        Dec(FStarting);
      finally
        FPoolLock.Release;
      end;
      InterLockedDecrement(FWorkers);
      raise;
    end;
end;

function TRALfpHttpServerCore.PoolCount: Integer;
begin
  FPoolLock.Acquire;
  try
    Result := FQueue.Count + FActive.Count;
  finally
    FPoolLock.Release;
  end;
end;

procedure TRALfpHttpServerCore.CloseConnections;
var
  vInt: Integer;
begin
  FPoolLock.Acquire;
  try
    for vInt := FActive.Count - 1 downto 0 do
      CloseSocket(TFPHTTPConnection(FActive[vInt]).Socket.Handle);
    for vInt := FQueue.Count - 1 downto 0 do
      CloseSocket(TFPHTTPConnection(FQueue[vInt]).Socket.Handle);
  finally
    FPoolLock.Release;
  end;
end;

procedure TRALfpHttpServerCore.WaitHandlers(ATimeoutMs: Integer);
var
  vStart: TDateTime;

  function Pending: Boolean;
  begin
    { fcl-web 3.2 counts the connection objects alive, one created and not
      queued yet included; 3.3 asks the pool (PoolCount) }
    Result := (PoolCount > 0) or (ConnectionCount > 0);
  end;

begin
  vStart := Now;
  while Pending and (MilliSecondsBetween(Now, vStart) < ATimeoutMs) do
    Sleep(10);
  if Pending then
  begin
    CloseConnections;
    while Pending do
      Sleep(10);
  end;

  { and the workers, which hold the server: told to stop, woken, and waited
    for until the last one has let go of it }
  FPoolLock.Acquire;
  try
    FStopping := True;
    FWake.SetEvent;
  finally
    FPoolLock.Release;
  end;
  while FWorkers > 0 do
  begin
    FWake.SetEvent;
    Sleep(10);
  end;
  FStopping := False;
end;

{$IFDEF RALFPHTTPHANDLER}

{ TRALfpHttpConnectionHandler }

function TRALfpHttpConnectionHandler.Core: TRALfpHttpServerCore;
begin
  Result := TRALfpHttpServerCore(Server);
end;

procedure TRALfpHttpConnectionHandler.RemoveConnection(aConnection: TFPHTTPConnection);
begin
  Core.ConnectionDone(aConnection);
  aConnection.Free;
end;

procedure TRALfpHttpConnectionHandler.CheckRequests;
begin
  // nothing waits here for a poll
end;

procedure TRALfpHttpConnectionHandler.CloseSockets;
begin
  Core.CloseConnections;
end;

function TRALfpHttpConnectionHandler.GetActiveConnectionCount: Integer;
begin
  Result := Core.PoolCount;
end;

procedure TRALfpHttpConnectionHandler.HandleConnection(aConnection: TFPHTTPConnection);
begin
  Core.QueueConnection(aConnection);
end;

{$ENDIF}

{ TRALfpHttpServerThread }

function TRALfpHttpServerThread.GetPort: IntegerRAL;
begin
  Result := FParent.Port;
end;

function TRALfpHttpServerThread.GetQueueSize: Word;
begin
  Result := FHttp.QueueSize;
end;

procedure TRALfpHttpServerThread.SetPort(AValue: IntegerRAL);
var
  vActive: boolean;
  vDeadline: QWord;
begin
  vActive := Self.Active;
  Active := False;

  { fcl-web's Active turns False only once its accept loop, on its own thread,
    saw the stop: a Port set right after Active := False raised "Operation not
    allowed while server is active" now and then }
  vDeadline := GetTickCount64 + 5000;
  while FHttp.Active and (GetTickCount64 < vDeadline) do
    Sleep(10);
  FHttp.Port := AValue;

  Active := vActive;
end;

procedure TRALfpHttpServerThread.SetQueueSize(const AValue: Word);
begin
  if (AValue <= 0) or (AValue > ListenBacklog) then
    FHttp.QueueSize := ListenBacklog
  else
    FHttp.QueueSize := AValue;
end;

procedure TRALfpHttpServerThread.DecodeAuth(ARequest: TFPHTTPConnectionRequest; AResult: TRALRequest);
begin
  if not FParent.HasAuthentication then
    Exit;
  FParent.DecodeAuthValue(AResult, ARequest.GetHeader(hhAuthorization));
end;

procedure TRALfpHttpServerThread.OnCommandProcess(Sender: TObject;
                                 var ARequest: TFPHTTPConnectionRequest;
                                 var AResponse: TFPHTTPConnectionResponse);
var
  vRequest: TRALRequest;
  vResponse: TRALResponse;
  vInt: integer;
  vContext: TRALfpHttpStreamContext;
  {$IFDEF RALFPHTTPBYTES}
  vBody: TBytes;
  {$ENDIF}
  vUpgrade: TRALUpgradeHandler;
  vTransport: TRALfpHttpUpgradeTransport;
  vHead: RawByteString;
  vLimit: Int64RAL;
begin
  vContext := nil;
  vRequest := FParent.CreateRequest;
  vResponse := FParent.CreateResponse;
  try
    try
      {$IFDEF RALFPHTTPHEAD}
      { a head refused before fcl-web read it (TRALfpHttpConnection): what came
        stands in for nothing, so nothing judges the request by it }
      if gfpHeadRefused <> 0 then
      begin
        vRequest.ClientInfo.IP := ARequest.RemoteAddress;
        vResponse.Answer(gfpHeadRefused);
      end
      else
      {$ENDIF}
      with vRequest do
      begin
        AddHeader('RALEngine', ENGINEFPHTTP);
        ClientInfo.IP := ARequest.RemoteAddress;
        if ClientInfo.IP = '' then
          ClientInfo.IP := ARequest.RemoteHost;

        { the socket of this connection with the peer's port above it: the system
          hands a closed socket's handle to the next connection }
        if (ARequest.Connection <> nil) and (ARequest.Connection.Socket <> nil) then
        begin
          ClientInfo.Port := NToHs(ARequest.Connection.Socket.RemoteAddress.sin_port);
          ClientInfo.ConnectionID := (Int64RAL(ClientInfo.Port) shl 48) xor
            Int64RAL(ARequest.Connection.Socket.Handle);
        end;

        ClientInfo.MACAddress := '';
        ClientInfo.UserAgent := ARequest.UserAgent;

        ContentType := ARequest.ContentType;
        ContentSize := ARequest.ContentLength;

        Query := ARequest.URI; // parses the query string too

        Method := HTTPMethodToRALMethod(ARequest.Method);

        ContentEncoding := ARequest.ContentEncoding;
        AcceptEncoding := ARequest.AcceptEncoding;

        DecodeAuth(ARequest, vRequest);
        Params.AppendParams(ARequest.CustomHeaders, rpkHEADER);
        { fcl-web's "fields" are the request headers it knows by name - Host,
          Authorization, Content-Length, User-Agent, Referer - and they were
          filed as form fields, so AssignParamsUrl(rpkFIELD) handed back the
          client's credentials. They are headers, filed before ValidateRequest
          as on every other engine: a validating plugin reads them too }
        {$PUSH}{$WARN 5043 OFF} // deprecated in fcl-web, with no replacement in FPC 3.2
        for vInt := 0 to ARequest.FieldCount - 1 do
          Params.AddParam(ARequest.FieldNames[vInt], ARequest.FieldValues[vInt], rpkHEADER);
        {$POP}

        { Only take what the params actually carry. FPC parses the standard
          headers into TRequest's own properties and leaves just the unknown
          ones in CustomHeaders, so these lookups find nothing for
          Content-Encoding and Accept-Encoding - assigning them unconditionally
          wiped the values read from ARequest a few lines above, left
          ContentCompress at ctNone, and a gzipped body reached the decoder
          still compressed. }
        if Params.Get['Content-Disposition'] <> nil then
          ContentDisposition := Params.Get['Content-Disposition'].AsString;
        if Params.Get['Content-Encoding'] <> nil then
          ContentEncoding := Params.Get['Content-Encoding'].AsString;
        if Params.Get['Accept-Encoding'] <> nil then
          AcceptEncoding := Params.Get['Accept-Encoding'].AsString;

        ContentEncription := ParamByName('Content-Encription').AsString;
        AcceptEncription := ParamByName('Accept-Encription').AsString;

        FParent.ValidateRequest(vRequest, vResponse);
        { a body above RALRequestBodyLimit was never read (ReadRequestContent):
          413 even with no limits plugin to say it }
        if vResponse.StatusCode < HTTP_BadRequest then
        begin
          vLimit := RALRequestBodyLimit(FParent);
          if (vLimit > 0) and (ContentSize > vLimit) then
            vResponse.Answer(HTTP_RequestEntityTooLarge);
        end;
        if vResponse.StatusCode < HTTP_BadRequest then
        begin
          { the query string was parsed off the URI by Query above, and the
            cookies come from their header as on every engine: QueryFields and
            CookieFields arrive decoded by fcl-web, and AppendParamLine decoded
            them again }
          AddCookies(Params.GetKind['Cookie', rpkHEADER].AsString);

          { the Authorization header is a known one and never reaches the
            params here, so the thread's DecodeAuth above reads it straight
            from the request; without it, the JWT may still be in the
            raltoken cookie, which only the server's decoder looks at }
          if Authorization.AuthType = ratNone then
            FParent.DecodeAuth(vRequest);

          { a view over fcl-web's own body, never a copy: its string, or its
            bytes held by vBody until this method returns - after vRequest.
            Clearing it below only drops fcl-web's reference }
          {$IFDEF RALFPHTTPBYTES}
          vBody := ARequest.ContentBytes;
          SetWireBody(Pointer(vBody), Length(vBody));
          {$ELSE}
          SetWireBody(ARequest.Content);
          {$ENDIF}

          Host := ARequest.Host;
          { HttpVersion is the scheme, which the request line does not carry -
            it says HTTP/1.1 over TLS too }
          if FParent.SSLEnabled then
            HttpVersion := 'HTTPS'
          else
            HttpVersion := 'HTTP';
          { fcl-web hands the version over WITHOUT its 'HTTP/' (fphttpserver,
            Delete(S, 1, 5)), so the '/' looked for here was never there and
            every request was taken for HTTP/1.0 - ProtocolVersion rhv10 and
            Connection: close on all of them }
          vInt := Pos('/', ARequest.ProtocolVersion);
          if vInt > 0 then
            Protocol := Copy(ARequest.ProtocolVersion, vInt + 1, 3)
          else if ARequest.ProtocolVersion <> '' then
            Protocol := ARequest.ProtocolVersion
          else
            Protocol := '1.0';

          {$IFDEF RALFPHTTPBYTES}
          ARequest.ContentBytes := nil;
          {$ELSE}
          ARequest.Content := '';
          {$ENDIF}
          ARequest.QueryFields.Clear;
          ARequest.CustomHeaders.Clear;
          ARequest.CookieFields.Clear;
          ARequest.Files.Clear;
        end;
      end;

      { what a stream writer needs, should the handler call Send }
      vContext := TRALfpHttpStreamContext.Create;
      vContext.HttpRequest := ARequest;
      vContext.HttpResponse := AResponse;
      vContext.Request := vRequest;
      vContext.Thread := Self;
      vResponse.EngineContext := vContext;
      FParent.ProcessCommands(vRequest, vResponse);
      { a stream already went out: it ends now, or waits here while a Detach
        holds it; fcl-web then finds the headers sent and adds nothing }
      if FParent.FinishStream(vRequest, vResponse) then
        Exit;
      { a 101: the 101 goes out, and this worker serves the connection until it
        ends; fcl-web then writes nothing and closes it }
      vUpgrade := FParent.TakeUpgrade(vRequest, vResponse);
      if vUpgrade <> nil then
      begin
        try
          vHead := RawByteString(FParent.UpgradeHead(vResponse));
          if AResponse is TRALfpHttpResponse then
            TRALfpHttpResponse(AResponse).Silent := True;
          ARequest.Connection.Socket.WriteBuffer(vHead[1], Length(vHead));
          vTransport := TRALfpHttpUpgradeTransport.Create(ARequest.Connection.Socket);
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
      with vResponse do
      begin
        { the body first, handed to fcl-web at once so nothing can leak it:
          only after TakeWireStream do ContentEncoding and ContentType say
          what was really done (a JPEG goes out uncompressed) }
        AResponse.ContentStream := TakeWireStream;
        AResponse.FreeContentStream := True;
        { the answer is built: what a plugin took for the request - a slot of
          the concurrency limit - goes back now, before the bytes go out }
        vRequest.Finish;
      end;
      FillHeaders(vRequest, vResponse, AResponse);

      if vRequest.Method = amHEAD then
      begin
        { the headers alone, with the length the GET would send - fcl-web
          sent the body with them. Its stream is let go once they are out,
          so what fcl-web sends as the content afterwards is nothing }
        AResponse.SendHeaders;
        AResponse.ContentStream := nil;
        AResponse.SendContent;
      end
      else
        AResponse.SendContent;
    except
      on e: exception do
      begin
        AnswerFailure(AResponse, string(FParent.ErrorText(e)));
        if Assigned(FParent.OnServerError) then
          FParent.OnServerError(e)
        else if FParent.RaiseError then
          raise;
      end;
    end;
  finally
    FreeAndNil(vResponse);
    FreeAndNil(vRequest);
    FreeAndNil(vContext);
  end;
end;

procedure TRALfpHttpServerThread.FillHeaders(ARequest: TRALRequest;
  AResponse: TRALResponse; AHttpResponse: TFPHTTPConnectionResponse);
var
  vInt: integer;
  vCookies: TStringList;
  vParam: TRALParam;
begin
  with AResponse do
  begin
    AHttpResponse.Code := StatusCode;

    if ContentEncoding <> '' then
      AHttpResponse.ContentEncoding := ContentEncoding;

    if AcceptEncoding <> '' then
      Params.AddParam('Accept-Encoding', AcceptEncoding, rpkHEADER);

    if ContentEncription <> '' then
      Params.AddParam('Content-Encription', ContentEncription, rpkHEADER);

    vParam := Params.GetKind['WWW-Authenticate', rpkHEADER];
    if vParam <> nil then
    begin
      AHttpResponse.WWWAuthenticate := RALSafeHeaderText(vParam.AsString);
      AResponse.Params.DelParam('WWW-Authenticate');
    end;

    AHttpResponse.Server := 'RAL_fpHTTP';
    { always: one request per connection (RFC 9112 9.6), set after
      ProcessCommands so a refused request says it too }
    AHttpResponse.Connection := 'close';

    { every cookie whole, on its own Set-Cookie line, from the builder all
      engines share. fcl-web's TCookie writes Expires through FormatDateTime
      with the colons unquoted (HTTPDateFmt), so a locale whose time
      separator is not ':' sent an invalid date; and a TCookie made a cookie
      CALLED Set-Cookie out of an AddCookie(TRALCookie) one }
    vCookies := TStringList.Create;
    try
      GetParamsCookies(vCookies, IncMinute(Now, FParent.CookieLife));
      for vInt := 0 to Pred(vCookies.Count) do
        AHttpResponse.CustomHeaders.Add('Set-Cookie=' + vCookies[vInt]);
    finally
      FreeAndNil(vCookies);
    end;

    AHttpResponse.ContentType := ContentType;

    if ContentDisposition <> '' then
      Params.AddParam('Content-Disposition', ContentDisposition, rpkHEADER);

    { '=' and not ': ': TResponse.CustomHeaders is a name=value list, and
      FPC writes each entry out as Names[i] + ': ' + Values[i]. Storing a
      ready-made 'Name: Value' line here left no '=' for it to split on, so
      the whole line landed in the value and every custom header went out
      prefixed with a stray ': ' - which is why the client never found
      Content-Encription and handed still-encrypted bodies to the multipart
      decoder. }
    Params.AssignParams(AHttpResponse.CustomHeaders, rpkHEADER, '=');
  end;
end;

function TRALfpHttpServerThread.GetActive: boolean;
begin
  Result := FParent.Active;
end;

procedure TRALfpHttpServerThread.SetActive(AValue: boolean);
begin
  if AValue then begin
    FHttp.ApplyHeadLimits(FParent.MaxHeaderSize, FParent.MaxHeaderCount);
    FHttp.UseSSL := False;
    if FParent.SSL.Enabled then begin
      FHttp.UseSSL := True;
      FHttp.CertificateData.Assign(FParent.SSL.SSLOptions);
    end;
  end
  else if (not AValue) and (FHttp.Active) then begin
    FHttp.Active := False;
    { fcl-web only clears a flag here: the accept loop, and the port with
      it, stay until the next connection arrives. Making that connection
      now is what turns Active := False into a stopped server }
    WakeUpAccept;
  end;
end;

procedure TRALfpHttpServerThread.WakeUpAccept;
var
  vFP : TFPHTTPClient;
begin
  { a connection to the server's own port wakes the thread blocked in accept(),
    so it sees it was terminated }
  vFP := TFPHTTPClient.Create(nil);
  try
    try
      { bounded: this GET only exists to wake accept() up. Without a
        timeout a server that accepted but did not answer kept the
        destructor waiting forever }
      vFP.ConnectTimeout := 2000;
      vFP.IOTimeout := 2000;
      {$warnings off}
      vFP.Get(GetURLServer);
      {$warnings on}
    except

    end;
  finally
    FreeAndNil(vFP);
  end;
end;

function TRALfpHttpServerThread.GetURLServer: StringRAL;
begin
  Result := 'http';
  if FParent.SSL.Enabled then
    Result := Result + 's';
  { the server never binds to one interface (fcl-web's Address stays
    empty), so the loopback always reaches the listening socket }
  Result := Result + '://127.0.0.1:' + IntToStr(Port);
end;

procedure TRALfpHttpServerThread.Execute;
begin
  while not Terminated do
  begin
    { FHttp.Active := True only returns when the server is deactivated, so
      the loop is idle-only: without the Sleep it spun at 100% of a core
      the whole time the server was inactive and the thread alive (a server
      created and not yet started, or stopped and not freed) }
    if FParent.Active and not Terminated and (FListenError = '') then
    begin
      FUserIdleTimeout := FHttp.AcceptIdleTimeout;
      FHttp.AcceptIdleTimeout := 1;
      try
        FHttp.Active := FParent.Active;
      except
        { the port could not be opened: SetActive raises it }
        on E: Exception do
        begin
          FListenError := E.Message;
          FHttp.AcceptIdleTimeout := FUserIdleTimeout;
          FListening.SetEvent;
        end;
      end;
    end
    else
      Sleep(50);
  end;
end;

{$IFDEF RALHasThreadTerminatedSet}
{ without it (FPC 3.2.0) Destroy wakes accept() up itself, in its wait loop }
procedure TRALfpHttpServerThread.TerminatedSet;
begin
  { still listening: stop it and wake accept() up so Execute can end }
  if FHttp.Active then begin
    FHttp.Active := False;
    WakeUpAccept;
  end;
  inherited TerminatedSet;
end;
{$ENDIF}

procedure TRALfpHttpServerThread.ListenConfirmed(Sender: TObject);
begin
  if Sender is TSocketServer then
    TSocketServer(Sender).AcceptIdleTimeOut := FUserIdleTimeout;
  FHttp.AcceptIdleTimeout := FUserIdleTimeout;
  FListening.SetEvent;
end;

procedure TRALfpHttpServerThread.OnAcceptIdle(Sender: TObject);
begin
  if FListening.WaitFor(0) <> wrSignaled then
    ListenConfirmed(Sender);
end;

procedure TRALfpHttpServerThread.OnAllowConnect(Sender: TObject; ASocket: Longint;
  var AAllow: Boolean);
begin
  if FListening.WaitFor(0) <> wrSignaled then
    ListenConfirmed(Sender);
  { the connection asked about is not in ConnectionCount yet: "<" makes
    MaxConnections the number that may be open }
  AAllow := (FParent.MaxConnections <= 0) or
            (FHttp.ConnectionCount < FParent.MaxConnections);
end;

constructor TRALfpHttpServerThread.Create(AOwner: TRALfpHttpServer);
begin
  FParent := AOwner;

  FreeOnTerminate := False;

  FHttp := TRALfpHttpServerCore.Create(AOwner);
  FHttp.QueueSize := ListenBacklog;
  {$IFDEF RALFPHTTPHANDLER}
  FHttp.ThreadMode := tmThread;
  {$ELSE}
  FHttp.Threaded := True;
  {$ENDIF}
  FHttp.OnRequest := @OnCommandProcess;
  FHttp.OnAllowConnect := @OnAllowConnect;
  FHttp.OnAcceptIdle := @OnAcceptIdle;
  FListening := TEvent.Create(nil, True, False, '');
  { AcceptIdleTimeout stays at fcl-web's default (a blocking accept): stopping
    relies on the wake-up connection of TerminatedSet }

  inherited Create(True);
end;

destructor TRALfpHttpServerThread.Destroy;
begin
  { the thread ends first, and only then does anything it touches go away }
  if not Finished then
  begin
    { TerminatedSet wakes accept() up when the server is still listening }
    Terminate;
    { created suspended and never started: Start lets it run to its end,
      Execute is skipped once Terminated is set }
    if Suspended then
      Start;
    { a server freed right after activation may have the thread on its way into
      accept(): whatever it opens is closed and woken until it has ended }
    while not Finished do
    begin
      if FHttp.Active then
      begin
        FHttp.Active := False;
        WakeUpAccept;
      end;
      Sleep(20);
    end;
    WaitFor;
  end;
  if FHttp.Active then
    FHttp.Active := False;
  { the connection threads still handling a request - the wake-up GET of
    TerminatedSet among them - read FParent (CreateRequest,
    ProcessCommands...) and the server itself, so both outlive them: the
    RAL's own wait (see TRALfpHttpWorker) comes before the free.
    Ten seconds is more than any request in flight needs; whatever is still
    open then is a client that never sent its request, and gets its socket
    closed }
  FHttp.WaitHandlers(10000);
  FreeAndNil(FHttp);
  FreeAndNil(FListening);
  FParent := nil;
  inherited Destroy;
end;

{ TRALfpHTTPSSL }

constructor TRALfpHTTPSSL.Create;
begin
  inherited;
  FSSLOptions := TRALfpHTTPCertData.Create;
end;

destructor TRALfpHTTPSSL.Destroy;
begin
  FSSLOptions.Free;
  inherited;
end;

procedure TRALfpHTTPSSL.SetSSLOptions(const AValue: TRALfpHTTPCertData);
begin
  RALAssignOwned(FSSLOptions, AValue);
end;


{ TRALfpHttpServer }

constructor TRALfpHttpServer.Create(AOwner: TComponent);
begin
  inherited;
  SetEngine('fpHTTP ' + {$I %FPCVERSION%});
  FHttpThread := TRALfpHttpServerThread.Create(Self);
  FHttpThread.Port := Port;
  // a ceiling by default: each connection holds a worker thread
  MaxConnections := RALDefaultMaxConnections;
  FMaxHeaderCount := DEFAULTREQUESTHEADLINES;
  FMaxHeaderSize := DEFAULTREQUESTHEADSIZE;
end;

procedure TRALfpHttpServer.SetMaxConnections(const AValue: IntegerRAL);
begin
  { Nothing to restart: OnAllowConnect, or fcl-web's own ceiling on an fcl-web
    that does not ask, reads it on every accept, so it takes effect on a
    running server too }
  if AValue < 0 then
    FMaxConnections := 0
  else
    FMaxConnections := AValue;
  if FHttpThread <> nil then
    FHttpThread.FHttp.ApplyMaxConnections(FMaxConnections);
end;

function TRALfpHttpServer.TLSProvisioning: TRALTLSProvisioning;
begin
  Result := tpPEMFiles;
end;

function TRALfpHttpServer.GetTLSCertificate(out ACertificate: TRALTLSCertificate): boolean;
begin
  RALClearTLSCertificate(ACertificate);
  ACertificate.CertificateFile := StringRAL(SSL.SSLOptions.CertificateFile);
  ACertificate.PrivateKeyFile := StringRAL(SSL.SSLOptions.PrivateKeyFile);
  ACertificate.PrivateKeyPassword := StringRAL(SSL.SSLOptions.KeyPassword);
  ACertificate.PfxFile := StringRAL(SSL.SSLOptions.PFXFile);
  if ACertificate.PfxFile <> '' then
    ACertificate.PfxPassword := ACertificate.PrivateKeyPassword;
  Result := (ACertificate.CertificateFile <> '') or (ACertificate.PfxFile <> '');
end;

function TRALfpHttpServer.SetTLSCertificate(
  const ACertificate: TRALTLSCertificate): TRALTLSApplyResult;
var
  vCore: TRALfpHttpServerCore;
begin
  SSL.SSLOptions.CertificateFile := string(ACertificate.CertificateFile);
  SSL.SSLOptions.PrivateKeyFile := string(ACertificate.PrivateKeyFile);
  SSL.SSLOptions.KeyPassword := string(ACertificate.PrivateKeyPassword);
  { no PFX on top of the files; bytes in Value win over a file name (fcl-web loads
    the certificate for every connection) }
  SSL.SSLOptions.PFXFile := '';
  SSL.SSLOptions.Certificate.Value := ACertificate.CertificateDER;
  SSL.SSLOptions.PrivateKey.Value := ACertificate.PrivateKeyDER;
  SSL.Enabled := True;
  Result := tarApplied;

  vCore := FHttpThread.FHttp;
  if (vCore = nil) or not vCore.Active then
    Exit;
  { the SSL of the engine is not read: the core tells whether it serves TLS }
  if not vCore.UseSSL then
  begin
    Result := tarRestartNeeded;
    Exit;
  end;
  vCore.ReplaceCertificateData(SSL.SSLOptions);
end;

class function TRALfpHttpServer.SupportsLiveStream: boolean;
begin
  Result := True;
end;

class function TRALfpHttpServer.SupportsWebSocket: boolean;
begin
  Result := True;
end;

function TRALfpHttpServer.CreateStreamWriter(ARequest: TRALRequest;
  AResponse: TRALResponse): TRALStreamWriter;
begin
  Result := nil;
  if not (AResponse.EngineContext is TRALfpHttpStreamContext) then
    Exit;
  Result := TRALfpHttpStreamWriter.Create(TRALfpHttpStreamContext(AResponse.EngineContext));
  // HTTP/1.0 knows no chunked: the end of the body is the end of the connection
  Result.Chunked := ARequest.ProtocolVersion <> rhv10;
  Result.HeadOnly := ARequest.Method = amHEAD;
  Result.SendTimeout := StreamSendTimeout;
end;

function TRALfpHttpServer.CreateRALSSL: TRALSSL;
begin
  Result := TRALfpHTTPSSL.Create;
end;

destructor TRALfpHttpServer.Destroy;
begin
  { the thread's destructor terminates and waits for it, active or not }
  FreeAndNil(FHttpThread);
  inherited;
end;

function TRALfpHttpServer.GetQueueSize: Word;
begin
  Result := FHttpThread.QueueSize;
end;

function TRALfpHttpServer.GetSSL: TRALfpHTTPSSL;
begin
  Result := TRALfpHTTPSSL(GetDefaultSSL);
end;

procedure TRALfpHttpServer.SetActive(const AValue: boolean);
var
  vActive: boolean;
  vError: string;
  vCert, vKey, vPass: StringRAL;
  vMin13: boolean;
begin
  vActive := Active;
  { cleared before the thread can see Active: it signals when the port listens }
  if AValue and not vActive then
  begin
    FHttpThread.FListenError := '';
    FHttpThread.FListening.ResetEvent;
  end;

  inherited;

  if AValue = vActive then
    Exit;

  { a TLS plugin on the server rules over the engine's own SSL: its switch and
    its certificate files become the SSL the rest of the unit reads }
  if AValue then
  begin
    SSL.Enabled := Assigned(TLSLayer) and TLSLayer.TLSLayerEnabled;
    if SSL.Enabled then
    begin
      if not TLSLayer.TLSLayerFiles(vCert, vKey, vPass, vMin13) then
        raise Exception.Create('fpHTTP serves TLS only from certificate files: '
          + 'give the TLS plugin CertFile and KeyFile');
      SSL.SSLOptions.CertificateFile := string(vCert);
      SSL.SSLOptions.PrivateKeyFile := string(vKey);
      SSL.SSLOptions.KeyPassword := string(vPass);
      SSL.SSLOptions.PFXFile := '';
    end;
  end;

  { checked after the plugins started (a certificate plugin turns TLS on
    there) and before listening: fcl-web would load OpenSSL only at the first
    connection, inside the accept loop }
  if AValue and SSL.Enabled and not RALfpOpenSSLAvailable then
  begin
    Active := False;
    raise ERALException.Create(ecOpenSSLNotLoaded);
  end;

  FHttpThread.Active := AValue;

  if AValue then
  begin
    if FHttpThread.Suspended then
      FHttpThread.Start;
    { Active := True returns with the port open: a client that connected
      right after it was refused (at once, on loopback) while the thread had
      not reached listen yet }
    FHttpThread.FListening.WaitFor(10000);
    vError := FHttpThread.FListenError;
    if vError <> '' then
    begin
      Active := False;
      FHttpThread.FListenError := '';
      raise ERALException.Create(vError);
    end;
  end;
end;

procedure TRALfpHttpServer.SetPort(const AValue: IntegerRAL);
begin
  if AValue = Port then
    Exit;

  FHttpThread.Port := AValue;
  inherited;
end;

procedure TRALfpHttpServer.SetQueueSize(const AValue: Word);
begin
  FHttpThread.QueueSize := AValue;
end;

procedure TRALfpHttpServer.SetSSL(const AValue: TRALfpHTTPSSL);
begin
  TRALfpHTTPSSL(GetDefaultSSL).Assign(AValue);
end;

end.
