/// Base unit for RALServer component using Sagui Engine
unit RALSaguiServer;

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}

{$I ..\..\core\PascalRAL.inc}

interface

uses
  Classes, SysUtils, DateUtils, SyncObjs,
  libsagui,
  RALExceptions, RALErrorCodes, RALTLSLayer, RALServer, RALTypes, RALConsts, RALMIMETypes, RALRequest,
  RALResponse, RALParams, RALTools, RALCompress, RALResponseStream, RALCustomObjects,
  RALRoutes, RALStream, RALContent, RALNetwork;

type

  /// TLS settings of the Sagui server.
  TRALSaguiSSL = class(TRALSSL)
  private
    FCertificate: StringRAL;
    FDHParams: StringRAL;
    FPriorities: StringRAL;
    FPrivateKey: StringRAL;
    FPrivatePassword: StringRAL;
    FTrust: StringRAL;
  published
    /// Content of the certificate (cert.pem) to be used by the HTTPS server.
    property Certificate: StringRAL read FCertificate write FCertificate;
    { Content of the Diffie-Hellman parameters (dh.pem) to be used by the HTTPS
       server for key exchange. }
    property DHParams: StringRAL read FDHParams write FDHParams;
    /// Content of the cipher algorithm. Default: @code(NORMAL).
    property Priorities: StringRAL read FPriorities write FPriorities;
    /// Content of the private key (key.pem) to be used by the HTTPS server.
    property PrivateKey: StringRAL read FPrivateKey write FPrivateKey;
    /// { Password of the private key.
    property PrivatePassword: StringRAL read FPrivatePassword write FPrivatePassword;
    { Content of the certificate (ca.pem) to be used by the HTTPS server for
       client authentication. }
    property Trust: StringRAL read FTrust write FTrust;
  end;

  { Sagui server engine (libsagui over libmicrohttpd). RaiseError does nothing
    here: requests run in callbacks called from C, where an exception kills the
    process, so a failure answers 500 and goes to OnServerError only. }
  TRALSaguiServer = class(TRALServer)
  private
    /// The libsagui server.
    FHandle: Psg_httpsrv;
    FLibPath: TFileName;
    FMaxConnections: IntegerRAL;
    /// Threads of the pool mode.
    FPoolCount: IntegerRAL;
    FThreadPerConnection: boolean;

    /// libsagui callback: a client connected or disconnected.
    class procedure DoClientConnectionCallback(Acls: Pcvoid; const Aclient: Pcvoid;
      Aclosed: Pcbool); cdecl; static;
    /// libsagui callback: an error of the library.
    class procedure DoErrorCallback(Acls: Pcvoid; const Aerr: Pcchar); cdecl; static;
    /// libmicrohttpd is done with a stream (sent or the client left).
    class procedure DoQueueFree(Acls: Pcvoid); cdecl; static;
    { libmicrohttpd pulls a stream's pieces here, as they come; it blocks the
      connection's thread until there is something, or the end }
    class function DoQueueRead(Acls: Pcvoid; Aoffset: cuint64_t; Abuf: Pcchar;
      Asize: csize_t): cssize_t; cdecl; static;
    /// libsagui callback: handles a request through the RAL server.
    class procedure DoRequestCallback(Acls: Pcvoid; Areq: Psg_httpreq; Ares: Psg_httpres);
      cdecl; static;
    /// libsagui callback: the stream of a response ended.
    class procedure DoStreamFree(Acls: Pcvoid); cdecl; static;
    /// libsagui callback: the next bytes of a streamed response.
    class function DoStreamRead(Acls: Pcvoid; Aoffset: cuint64_t; Abuf: Pcchar;
      Asize: csize_t): cssize_t; cdecl; static;
    /// libsagui callback: frees an upload.
    class procedure DoUploadFree(Ahandle: Pcvoid); cdecl; static;
    { Uploads backed by a TMemoryStream instead of the library's default, which
      writes every part to a temporary file. TRALSaguiUploadMap.AppendToParams
      already casts the upload handle to TStream - these callbacks are what
      makes that cast true. }
    class function DoUploadNew(Acls: Pcvoid; Ahandle: PPcvoid; const Adir: Pcchar;
      const Afield: Pcchar; const Aname: Pcchar; const Amime: Pcchar;
      const Aencoding: Pcchar): cint; cdecl; static;
    /// libsagui callback: keeps an upload.
    class function DoUploadSave(Ahandle: Pcvoid; Aoverwritten: cbool): cint;
      cdecl; static;
    /// libsagui callback: keeps an upload under APath.
    class function DoUploadSaveAs(Ahandle: Pcvoid; const Apath: Pcchar;
      Aoverwritten: cbool): cint; cdecl; static;
    /// libsagui callback: writes a piece of an upload.
    class function DoUploadWrite(Ahandle: Pcvoid; Aoffset: cuint64_t;
      const Abuf: Pcchar; Asize: csize_t): cssize_t; cdecl; static;
    { The headers of AResponse into libsagui's response, after TakeWireStream
      said what was done to the body }
    class procedure FillHeaders(AServer: TRALSaguiServer; AResponse: TRALResponse;
      Ares: Psg_httpres);
    /// Client address of AReq.
    class function GetSaguiIP(AReq: Psg_httpreq): StringRAL;
  protected
    function CreateRALSSL: TRALSSL; override;
    /// Creates the libsagui server with the callbacks.
    procedure CreateServerHandle;
    /// Frees the libsagui server.
    procedure FreeServerHandle;
    function GetPoolCount: IntegerRAL;
    function GetSSL: TRALSaguiSSL;
    /// Loads libsagui and creates the server; False when the library is missing.
    function InitializeServer: boolean;
    function IPv6IsImplemented: boolean; override;
    { Creates the libsagui server and listens - the part of SetActive(True)
      that a new certificate has to repeat. Raises when it does not listen. }
    procedure OpenListener;
    /// Streaming-only reader for the old ConnectionLimit - see DefineProperties
    procedure ReadOldConnectionLimit(Reader: TReader);
    procedure SetActive(const AValue: boolean); override;
    procedure SetLibPath(const AValue: TFileName);
    procedure SetMaxConnections(const AValue: IntegerRAL);
    procedure SetPoolCount(const AValue: IntegerRAL);
    procedure SetPort(const AValue: IntegerRAL); override;
    procedure SetSessionTimeout(const AValue: IntegerRAL); override;
    procedure SetSSL(const AValue: TRALSaguiSSL);
    /// Stops listening.
    procedure ShutdownServerHandle;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    { The writer of a stream: the pieces wait in a queue of up to StreamMaxPending
      bytes that libmicrohttpd pulls once the callback returns. On a route marked
      Streaming the handler runs on a thread of its own, so its pieces leave as
      it sends them; on any other, they leave when it returns }
    function CreateStreamWriter(ARequest: TRALRequest; AResponse: TRALResponse): TRALStreamWriter; override;
    { Reads a ConnectionLimit written by a .dfm/.lfm from before the rename, so
      no existing project stops loading. It never WRITES it - nil writer and
      HasData False - so the old name dies out with the next save. }
    procedure DefineProperties(Filer: TFiler); override;
    function GetTLSCertificate(out ACertificate: TRALTLSCertificate): boolean; override;
    { libsagui takes the certificate only when it starts listening
      (sg_httpsrv_tls_listen3) and has no call to replace it, so on a running
      server this is the one engine that closes and reopens its listener: the
      connections open at that moment are dropped, the next ones use the new
      certificate. Every other engine swaps it without closing anything }
    function SetTLSCertificate(const ACertificate: TRALTLSCertificate): TRALTLSApplyResult; override;
    class function SupportsLiveStream: boolean; override;
    function TLSProvisioning: TRALTLSProvisioning; override;

    { DEPRECATED, use MaxConnections - the old name of the same property,
      kept so existing code still compiles. It is not published, so the
      Object Inspector shows the new name only, and it carries no
      "deprecated" directive because Delphi 12 does not accept one on a
      property (FPC does, and a hint on one compiler only is worse than a
      comment on both). }
    property ConnectionLimit: IntegerRAL read FMaxConnections write SetMaxConnections;
  published
    /// File or folder of libsagui; empty uses the system search.
    property LibPath: TFileName read FLibPath write SetLibPath;
    { Most connections open at once; past it a new connection is refused, no open
      one is dropped. 0 is no limit. }
    property MaxConnections: IntegerRAL read FMaxConnections write SetMaxConnections default 0;
    { Size of libmicrohttpd's thread pool. Used only when ThreadPerConnection
      is False. Takes effect on the next activation. }
    property PoolCount: IntegerRAL read GetPoolCount write SetPoolCount;
    /// TLS settings.
    property SSL: TRALSaguiSSL read GetSSL write SetSSL;
    { True: a thread per connection (PoolCount ignored, MaxConnections is also the
      thread limit). False: PoolCount threads, a connection stays on the one that
      accepted it, so a blocking route stalls the others there. Next activation. }
    property ThreadPerConnection: boolean read FThreadPerConnection
      write FThreadPerConnection default True;
  end;

implementation

const
  /// What the constructor uses, and where any invalid value goes back to.
  DEFAULTPOOLCOUNT = 32;
  { what a content reader answers for the end of the body, and for a failure that
    cuts it (libmicrohttpd's MHD_CONTENT_READER_END_OF_STREAM and _END_WITH_ERROR).
    libsagui's sg_eor stands for them, and answered garbage on Linux x86-64: the
    body never ended }
  cSaguiEndOfStream = -1;
  /// Read callback result that ends the stream with an error.
  cSaguiEndWithError = -2;

type
  { TRALSaguiQueue }

  { The pieces of one stream between the thread that sends and libmicrohttpd,
    which pulls them. Held by reference by the writer and by libmicrohttpd: it
    outlives either }
  TRALSaguiQueue = class
  private
    /// The stream was cut: nothing more goes out.
    FAborted: boolean;
    /// Bytes waiting to be pulled.
    FBuffer: RawByteString;
    /// Signalled when bytes arrive or the stream ends.
    FData: TEvent;
    /// The handler finished the stream.
    FEnded: boolean;
    /// Guards the buffer and the flags.
    FLock: TCriticalSection;
    /// Most bytes waiting before the writer blocks.
    FMaxPending: Int64RAL;
    /// Bytes of FBuffer already pulled.
    FPos: IntegerRAL;
    FReaderGone: boolean;
    /// Holders of the queue: writer and libsagui.
    FRefs: IntegerRAL;
    /// Signalled when the reader makes room.
    FRoom: TEvent;
  public
    /// A queue holding AMaxPending bytes at most.
    constructor Create(AMaxPending: Int64RAL);
    destructor Destroy; override;

    /// Takes a reference.
    procedure AddRef;
    /// The end of the stream; AAborted ends it as an error.
    procedure Finish(AAborted: boolean);
    { Takes up to ASize bytes; waits up to a second while there is nothing and it
      did not end (0, nothing yet).
      The end and an error are cSaguiEndOfStream and cSaguiEndWithError }
    function Pull(ABuf: Pointer; ASize: csize_t): cssize_t;
    { Queues ASize bytes; waits while more than the limit is pending, up to
      ATimeout milliseconds (0 waits for good). False when the reader is gone }
    function Push(const ABuffer; ASize: IntegerRAL; ATimeout: IntegerRAL): boolean;
    /// libmicrohttpd let go: the client left or all was sent.
    procedure ReaderGone;
    /// Drops a reference; the last frees the queue.
    procedure Release;

    /// True once libmicrohttpd let go.
    property IsReaderGone: boolean read FReaderGone;
  end;

  { What a stream needs of the request being answered. Counted by reference:
    the callback and the thread of a route marked Streaming each hold one, so
    neither frees what the other still reads (the callback reads it after the
    handler committed, while the thread goes on) }
  TRALSaguiStreamContext = class
  private
    /// Holders: the callback, and the handler thread of a Streaming route.
    FRefs: IntegerRAL;
  public
    { set once the handler ended or committed: the callback waits on it for a
      route marked Streaming }
    Done: TEvent;
    /// Status and headers went out.
    Headed: boolean;
    /// Queue of the stream.
    Queue: TRALSaguiQueue;
    /// libsagui response.
    Res: Psg_httpres;
    /// The RAL server.
    Server: TRALSaguiServer;
    /// Status of the response.
    Status: IntegerRAL;

    /// A context of AServer for the response ARes, with one reference.
    constructor Create(AServer: TRALSaguiServer; ARes: Psg_httpres);
    destructor Destroy; override;

    /// Takes a reference.
    procedure AddRef;
    /// Drops a reference; the last frees the context.
    procedure Release;
  end;

  { TRALSaguiStreamWriter }

  /// Writer of a streamed response into the queue libmicrohttpd pulls from.
  TRALSaguiStreamWriter = class(TRALStreamWriter)
  private
    /// Response the stream belongs to.
    FContext: TRALSaguiStreamContext;
    /// Queue the bytes go to.
    FQueue: TRALSaguiQueue;
  public
    /// A writer for AContext.
    constructor Create(AContext: TRALSaguiStreamContext);
    destructor Destroy; override;

    function Alive: boolean; override;
    procedure WriteEnd(AAborted: boolean); override;
    procedure WriteHead(AResponse: TRALHTTPHeaderInfo; AStatusCode: IntegerRAL); override;
    function WriteRaw(const ABuffer; ASize: IntegerRAL): boolean; override;
  end;

  { TRALSaguiHandlerThread }

  { Runs the handler of a route marked Streaming away from libsagui's callback,
    which waits only until it commits: libmicrohttpd then pulls the pieces while
    the handler goes on sending }
  TRALSaguiHandlerThread = class(TThread)
  private
    /// Stream of the request.
    FContext: TRALSaguiStreamContext;
    /// Request it answers.
    FRequest: TRALRequest;
    /// Response it writes.
    FResponse: TRALResponse;
  protected
    procedure Execute; override;
  public
    /// A thread that runs the streaming route of ARequest.
    constructor Create(AContext: TRALSaguiStreamContext; ARequest: TRALRequest;
      AResponse: TRALResponse);
  end;

  { TRALSaguiStringMap }

{ TRALSaguiStringMap }

  /// A libsagui string map (headers, fields, cookies) as a list.
  TRALSaguiStringMap = class(TPersistent)
  private
    /// Pair being read.
    FCurrent: PPsg_strmap;
    FFreeOnDestroy: boolean;
    /// The libsagui map.
    FHandle: PPsg_strmap;
  protected
    function GetCount: integer;
  public
    /// A list over the libsagui map AHandle.
    constructor Create(AHandle: Pointer);
    destructor Destroy; override;

    /// Adds the pair AName, AValue.
    procedure Add(const AName, AValue: StringRAL);
    /// Adds every pair to AParams as AKind.
    procedure AppendToParams(AParams: TRALParams; AKind: TRALParamKind);
    /// Fills the map with the params of AKind.
    procedure AssignFromParams(AParams: TRALParams; AKind: TRALParamKind);
    /// Moves to the first pair; False when empty.
    function First: boolean;
    /// Name and value of the current pair.
    procedure GetPair(var AName, AValue: StringRAL);
    /// Every pair as name=value lines; the caller frees the list.
    function MapList: TStringList;
    /// Moves to the next pair; False at the end.
    function Next: boolean;

    /// Counts the total pairs present in the map.
    property Count: integer read GetCount;
    /// Frees the libsagui map with the object.
    property FreeOnDestroy: boolean read FFreeOnDestroy write FFreeOnDestroy;
  end;

  { TRALSaguiUploadFile }

  /// One uploaded file of a multipart request.
  TRALSaguiUploadFile = class(TPersistent)
  private
    FDirectory: StringRAL;
    FEncoding: StringRAL;
    FField: StringRAL;
    /// The libsagui upload.
    FHandle: Psg_httpupld;
    FMime: StringRAL;
    FName: StringRAL;
    FSize: uint64;
    FStreamHandle: Pointer;
  protected
    function GetHandle: Pointer;
  public
    /// The upload AHandle.
    constructor Create(AHandle: Pointer);

    /// Handle of an upload.
    property Handle: Pointer read GetHandle;
    /// Stream handle of the upload. }
    property StreamHandle: Pointer read FStreamHandle;
  published
    /// Directory of the uploaded file.
    property Directory: StringRAL read FDirectory;
    /// Encoding (transfer-encoding) of the upload.
    property Encoding: StringRAL read FEncoding;
    /// Field name of the upload.
    property Field: StringRAL read FField;
    /// MIME (content-type) of the upload.
    property Mime: StringRAL read FMime;
    /// Name of the uploaded file.
    property Name: StringRAL read FName;
    /// Size of the upload.
    property Size: uint64 read FSize;
  end;

  { TRALSaguiUploadMap }

  /// The uploaded files of a multipart request.
  TRALSaguiUploadMap = class(TPersistent)
  private
    /// Upload being read.
    FCurrent: Psg_httpupld;
    /// First upload.
    FHandle: Psg_httpupld;
  protected
    function GetCount: integer;
  public
    /// The uploads starting at AHandle.
    constructor Create(AHandle: Pointer);
    destructor Destroy; override;

    /// Adds every upload to AParams as file params.
    procedure AppendToParams(AParams: TRALParams);
    /// Moves to the first upload; False when none.
    function First: boolean;
    /// The current upload.
    function GetFile: TRALSaguiUploadFile;
    /// Moves to the next upload; False at the end.
    function Next: boolean;

    /// Number of pairs in the map.
    property Count: integer read GetCount;
  end;

  { TRALSaguiServer }

constructor TRALSaguiServer.Create(AOwner: TComponent);
begin
  inherited;
  FHandle := nil;
  FLibPath := '';

  if SgLib.Handle <> 0 then
    SetEngine('Sagui ' + sg_version_str)
  else
    SetEngine('Sagui');

  {$IFDEF RALWINDOWS}
    if SgLib.Handle <> 0 then
      FLibPath := GetModuleName(SgLib.Handle);
  {$ELSE}
    FLibPath := SgLib.GetLastName;
  {$ENDIF}

  PoolCount := DEFAULTPOOLCOUNT;
  FThreadPerConnection := True;
end;

function TRALSaguiServer.CreateRALSSL: TRALSSL;
begin
  Result := TRALSaguiSSL.Create;
end;

procedure TRALSaguiServer.CreateServerHandle;
var
  e: exception;
begin
  FHandle := sg_httpsrv_new2(nil, DoRequestCallback, DoErrorCallback, Self);
  if Assigned(FHandle) then
    { Without this the library keeps its own upload handling: every part of a
      multipart body goes to a temporary file and the handle it reports is its
      own, not a TStream, so AppendToParams cast a foreign handle to a Delphi
      object. Keeping the parts in memory also spares a disk write per request. }
    sg_httpsrv_set_upld_cbs(FHandle, DoUploadNew, Self, DoUploadWrite,
      DoUploadFree, DoUploadSave, DoUploadSaveAs);
  if not Assigned(FHandle) then
  begin
    e := ERALException.Create(ecSaguiServerCreateError);
    if assigned(OnServerError) then
      OnServerError(e);
  end;
end;

destructor TRALSaguiServer.Destroy;
begin
  Active := False;
  inherited;
end;

class procedure TRALSaguiServer.DoClientConnectionCallback(Acls: Pcvoid;
  const Aclient: Pcvoid; Aclosed: Pcbool);
begin

end;

class procedure TRALSaguiServer.DoErrorCallback(Acls: Pcvoid; const Aerr: Pcchar);
begin
  // required by CreateServerHandle
end;

{ One TMemoryStream per part of a multipart body. The library owns the lifetime:
  it calls the free callback for every handle it asked us to create. }
class function TRALSaguiServer.DoUploadNew(Acls: Pcvoid; Ahandle: PPcvoid;
  const Adir: Pcchar; const Afield: Pcchar; const Aname: Pcchar;
  const Amime: Pcchar; const Aencoding: Pcchar): cint;
begin
  try
    Ahandle^ := TMemoryStream.Create;
    Result := 0;
  except
    Ahandle^ := nil;
    { non-zero aborts this upload, which is what should happen when there is no
      memory to hold it }
    Result := -1;
  end;
end;

{ Offset is where the library wants the bytes. It fills a part in order, but the
  contract lets it say otherwise, and a stream that ignored it would corrupt a
  body that ever arrived out of order. }
class function TRALSaguiServer.DoUploadWrite(Ahandle: Pcvoid;
  Aoffset: cuint64_t; const Abuf: Pcchar; Asize: csize_t): cssize_t;
begin
  Result := -1;
  if (Ahandle = nil) or (Abuf = nil) then
    Exit;
  try
    TMemoryStream(Ahandle).Position := Aoffset;
    TMemoryStream(Ahandle).WriteBuffer(Abuf^, Asize);
    Result := Asize;
  except
    Result := -1;
  end;
end;

class procedure TRALSaguiServer.DoUploadFree(Ahandle: Pcvoid);
begin
  if Ahandle <> nil then
    TMemoryStream(Ahandle).Free;
end;

{ Saving to disk is what the default handling did, and nothing here asks for it:
  the parts are read straight from memory into the request params. Answering
  "not supported" is honest - pretending success would lose data quietly. The
  library reads these as errno values, where zero means success, and ENOSYS is
  spelled out because neither Delphi nor FPC declares it on Windows. }
class function TRALSaguiServer.DoUploadSave(Ahandle: Pcvoid;
  Aoverwritten: cbool): cint;
begin
  Result := 38;
end;

class function TRALSaguiServer.DoUploadSaveAs(Ahandle: Pcvoid;
  const Apath: Pcchar; Aoverwritten: cbool): cint;
begin
  Result := 38;
end;

class procedure TRALSaguiServer.DoRequestCallback(Acls: Pcvoid; Areq: Psg_httpreq;
  Ares: Psg_httpres);
var
  vRequest: TRALRequest;
  vResponse: TRALResponse;
  vServer: TRALSaguiServer;
  vStrMap: TRALSaguiStringMap;
  vFileMap: TRALSaguiUploadMap;
  vPayLoad: Psg_str;
  vStr: StringRAL;
  vInt: IntegerRAL;
  vParam: TRALParam;
  vRespStream: TStream;
  vPayloadLen: integer;
  vClient: Pcvoid;
  vLayerIP: StringRAL;
  vLayerPort: IntegerRAL;
  vContext: TRALSaguiStreamContext;
  vRoute: TRALRoute;
  vCopy: TMemoryStream;
  vFileName: UTF8String;
  vOffset, vSize: Int64;
begin
  vContext := nil;
  vServer := TRALSaguiServer(Acls);
  vRequest := vServer.CreateRequest;
  vResponse := vServer.CreateResponse;
  { the finally below frees vStrMap, and the block that first assigns it is
    skipped whenever ValidateRequest already answered 4xx - so a raise before
    the response headers are built would hand FreeAndNil whatever the stack
    happened to hold. In a cdecl callback invoked from C that is a silent
    process death, not an exception }
  vStrMap := nil;
  vRespStream := nil;
  try
    try
      with vRequest do
      begin
        AddHeader('RALEngine', ENGINESAGUI);
        // headers
        vStrMap := TRALSaguiStringMap.Create(sg_httpreq_headers(Areq));
        try
          vStrMap.AppendToParams(Params, rpkHEADER);
        finally
          FreeAndNil(vStrMap);
        end;

        ContentType := ParamByName('Content-Type').AsString;
        { Content-Disposition of the REQUEST, which Indy, fpHTTP and Synopse all
          read and this one did not - it only ever set the one on the response.
          SetRequestStream hands it to Params.DecodeBody along with the content
          type, so leaving it empty makes the body decode with half the
          information the other engines give it. }
        ContentDisposition := ParamByName('Content-Disposition').AsString;
        ContentEncoding := ParamByName('Content-Encoding').AsString;
        AcceptEncoding := ParamByName('Accept-Encoding').AsString;
        ContentEncription := ParamByName('Content-Encription').AsString;
        AcceptEncription := ParamByName('Accept-Encription').AsString;
        Host := ParamByName('Host').AsString;

        { no key here: the crypto plugin, when linked, hands it to the params
          in ValidateRequest, before the payload is decoded below (SetWireBody
          takes the compression and the cipher from the headers). Without a
          key the params named the cipher and DecodeBody left the body as
          ciphertext }

        { the server's own decoder, as on the other engines (raltoken cookie included) }
        vServer.DecodeAuth(vRequest);

        ClientInfo.IP := GetSaguiIP(Areq);
        { libmicrohttpd's client handle, which is per CONNECTION - the
          sockaddr GetSaguiIP reads the address from. A kept-alive client's
          requests all report it; nil (no client) stays 0, meaning unknown.
          The pointer of a closed connection is handed to the next one, so
          the client's port goes above it, as http.sys is keyed - and the
          port is reported, which it was not: both families keep it in the
          third and fourth bytes of the sockaddr, in network order }
        vClient := sg_httpreq_client(Areq);
        if vClient <> nil then
        begin
          ClientInfo.Port := (PByte(vClient)[2] shl 8) or PByte(vClient)[3];
          ClientInfo.ConnectionID := (Int64RAL(ClientInfo.Port) shl 48) xor
            Int64RAL(NativeUInt(vClient));
          { behind the TLS terminator the connection comes from the loopback:
            the layer knows the client it forwards }
          if Assigned(vServer.TLSLayer) and
             vServer.TLSLayer.TLSLayerPeer(ClientInfo.Port, vLayerIP, vLayerPort) then
          begin
            ClientInfo.IP := vLayerIP;
            ClientInfo.Port := vLayerPort;
          end;
        end;
        ClientInfo.MACAddress := '';
        ClientInfo.UserAgent := ParamByName('User-Agent').AsString;

        // the library cut the query string off the path (sg_httpreq_params)
        SetDecodedPath(sg_httpreq_path(Areq));
        Method := HTTPMethodToRALMethod(sg_httpreq_method(Areq));

        { the real size, read before ValidateRequest; a form or multipart reaches the
          fields, not the payload, so it is the declared length }
        vPayloadLen := 0;
        vPayLoad := sg_httpreq_payload(Areq);
        if Assigned(vPayLoad) then
          vPayloadLen := sg_str_length(vPayLoad);
        ContentSize := vPayloadLen;
        if ContentSize = 0 then
          ContentSize := StrToInt64Def(string(ParamByName('Content-Length').AsString), 0);

        // query, before the validation: a ppValidate plugin reads it
        vStrMap := TRALSaguiStringMap.Create(sg_httpreq_params(Areq));
        try
          vStrMap.AppendToParams(Params, rpkQUERY);
        finally
          FreeAndNil(vStrMap);
        end;

        vServer.ValidateRequest(vRequest, vResponse);
        if vResponse.StatusCode < HTTP_BadRequest then
        begin
          // fields
          vStrMap := TRALSaguiStringMap.Create(sg_httpreq_fields(Areq));
          try
            vStrMap.AppendToParams(Params, rpkFIELD);
          finally
            FreeAndNil(vStrMap);
          end;

          // cookies
          vStrMap := TRALSaguiStringMap.Create(sg_httpreq_cookies(Areq));
          try
            vStrMap.AppendToParams(Params, rpkCOOKIE);
          finally
            FreeAndNil(vStrMap);
          end;

          // body - stream (files)
          vFileMap := TRALSaguiUploadMap.Create(sg_httpreq_uploads(Areq));
          try
            vFileMap.AppendToParams(Params);
          finally
            FreeAndNil(vFileMap);
          end;

          { a read-only view over the library's buffer, alive until this callback
            returns }
          if vPayloadLen > 0 then
            SetWireBody(sg_str_content(vPayLoad), vPayloadLen);

          { HttpVersion is the scheme, which the request line does not carry }
          if vServer.SSLEnabled then
            HttpVersion := 'HTTPS'
          else
            HttpVersion := 'HTTP';
          vStr := sg_httpreq_version(Areq);
          vInt := Pos('/', vStr);
          if vInt > 0 then
            Protocol := Copy(vStr, vInt + 1, 3)
          else
            Protocol := '1.0';
        end;
      end;

      vContext := TRALSaguiStreamContext.Create(vServer, Ares);
      vResponse.EngineContext := vContext;
      vRoute := nil;
      if vResponse.StatusCode < HTTP_BadRequest then
        vRoute := vServer.FindRoute(vRequest, vResponse);

      if (vRoute <> nil) and vRoute.Streaming then
      begin
        { the handler goes on after this callback returns, and the payload
          is libsagui's only until then: it is copied }
        if vPayloadLen > 0 then
        begin
          vCopy := TMemoryStream.Create;
          vCopy.Write(sg_str_content(vPayLoad)^, vPayloadLen);
          vRequest.SetWireBody(vCopy, boOwned);
        end;
        TRALSaguiHandlerThread.Create(vContext, vRequest, vResponse);
        vContext.Done.WaitFor(INFINITE);
        if vContext.Headed then
        begin
          // the thread owns them now, and frees them when the stream ends
          vRequest := nil;
          vResponse := nil;
          { the queue's reference for libmicrohttpd, taken while this
            callback's reference on the context keeps the queue alive }
          vContext.Queue.AddRef;
          sg_httpres_sendstream(Ares, 0, DoQueueRead, vContext.Queue, DoQueueFree,
            vContext.Status);
          Exit;
        end;
        // ended without a stream: answered as always below
      end
      else
      begin
        vServer.ProcessCommands(vRequest, vResponse);
        { a stream: its pieces wait in the queue, pulled once this returns;
          a detached one goes on being written from other threads }
        if vServer.FinishStream(vRequest, vResponse, False) then
        begin
          vContext.Queue.AddRef;
          sg_httpres_sendstream(Ares, 0, DoQueueRead, vContext.Queue, DoQueueFree,
            vContext.Status);
          Exit;
        end;
      end;

      { before the headers: only after it do ContentType and ContentEncoding
        say what was really done. The params give their streams away - the
        body is sent after this callback returns, when the response is gone }
      vRespStream := vResponse.TakeWireStream;
      { the answer is built: what a plugin took for the request - a slot of
        the concurrency limit - goes back now, before the bytes go out }
      vRequest.Finish;
      FillHeaders(vServer, vResponse, Ares);

      if (vRespStream is TRALFileStream) and (vRespStream.Size > 0) then
      begin
        { a file goes out from the file itself: libmicrohttpd sends it with
          sendfile(2) where the system has it (not over TLS), without a copy }
        vFileName := UTF8String(TRALFileStream(vRespStream).FileName);
        vOffset := TRALFileStream(vRespStream).Offset;
        vSize := vRespStream.Size;
        FreeAndNil(vRespStream);
        if sg_httpres_sendfile2(Ares, vSize, 0, vOffset, PAnsiChar(vFileName),
             'inline', vResponse.StatusCode) <> 0 then
          raise ERALException.Create('the file to send cannot be opened');
      end
      else if vRespStream <> nil then
        sg_httpres_sendstream(Ares, vRespStream.Size, DoStreamRead, vRespStream,
                              DoStreamFree, vResponse.StatusCode)
      else
        sg_httpres_sendstream(Ares, 0, DoStreamRead, nil, DoStreamFree,
                              vResponse.StatusCode)
    except
      on e: exception do
      begin
        { the request failed before its response was queued: a 500 over cleared
          headers and cookies, and the stream that never reached libsagui is freed }
        if sg_httpres_is_empty(Ares) then
        begin
          FreeAndNil(vRespStream);
          sg_httpres_clear(Ares);
          vStr := vServer.ErrorText(e);
          sg_httpres_sendbinary(Ares, PAnsiChar(vStr), Length(vStr),
                                PAnsiChar(StringRAL(rctTEXTPLAIN)), HTTP_InternalError);
        end;
        { never raised again, RaiseError or not: this callback is called from
          C, and an exception unwinding through libsagui's frames kills the
          process. The 500 above is the answer; OnServerError still hears it }
        if assigned(vServer.OnServerError) then
          vServer.OnServerError(e);
      end;
    end;
  finally
    FreeAndNil(vStrMap);
    FreeAndNil(vResponse);
    FreeAndNil(vRequest);
    // the thread of a Streaming route may still hold it
    if vContext <> nil then
      vContext.Release;
  end;
end;

{ TRALSaguiQueue }

constructor TRALSaguiQueue.Create(AMaxPending: Int64RAL);
begin
  inherited Create;
  FLock := TCriticalSection.Create;
  FData := TEvent.Create(nil, True, False, '');
  FRoom := TEvent.Create(nil, True, True, '');
  FMaxPending := AMaxPending;
  FRefs := 1;
  FPos := 1;
end;

destructor TRALSaguiQueue.Destroy;
begin
  FreeAndNil(FRoom);
  FreeAndNil(FData);
  FreeAndNil(FLock);
  inherited Destroy;
end;

procedure TRALSaguiQueue.AddRef;
begin
  FLock.Enter;
  try
    Inc(FRefs);
  finally
    FLock.Leave;
  end;
end;

procedure TRALSaguiQueue.Release;
var
  vFree: boolean;
begin
  FLock.Enter;
  try
    Dec(FRefs);
    vFree := FRefs = 0;
  finally
    FLock.Leave;
  end;
  if vFree then
    Free;
end;

procedure TRALSaguiQueue.Finish(AAborted: boolean);
begin
  FLock.Enter;
  try
    FEnded := True;
    FAborted := FAborted or AAborted;
    FData.SetEvent;
    FRoom.SetEvent;
  finally
    FLock.Leave;
  end;
end;

procedure TRALSaguiQueue.ReaderGone;
begin
  FLock.Enter;
  try
    FReaderGone := True;
    FRoom.SetEvent;
  finally
    FLock.Leave;
  end;
end;

function TRALSaguiQueue.Push(const ABuffer; ASize: IntegerRAL; ATimeout: IntegerRAL): boolean;
var
  vOld: IntegerRAL;
  vWait: Cardinal;
begin
  vWait := INFINITE;
  if ATimeout > 0 then
    vWait := ATimeout;
  // a client that reads slowly makes the sender wait, up to the timeout
  if FRoom.WaitFor(vWait) <> wrSignaled then
  begin
    Result := False;
    Exit;
  end;
  FLock.Enter;
  try
    Result := not (FReaderGone or FEnded);
    if not Result then
      Exit;
    vOld := Length(FBuffer);
    SetLength(FBuffer, vOld + ASize);
    Move(ABuffer, FBuffer[vOld + 1], ASize);
    FData.SetEvent;
    if (FMaxPending > 0) and (Length(FBuffer) - FPos + 1 >= FMaxPending) then
      FRoom.ResetEvent;
  finally
    FLock.Leave;
  end;
end;

function TRALSaguiQueue.Pull(ABuf: Pointer; ASize: csize_t): cssize_t;
var
  vCount: IntegerRAL;
begin
  { nothing for a second: 0 hands control back to libmicrohttpd, which looks at
    the socket and calls again - a client that left is found that way (the
    free callback); blocking for good it never would be }
  if FData.WaitFor(1000) <> wrSignaled then
  begin
    Result := 0;
    Exit;
  end;
  FLock.Enter;
  try
    vCount := Length(FBuffer) - FPos + 1;
    if vCount <= 0 then
    begin
      // nothing left: the end, or an error that cuts the body
      if FAborted then
        Result := cSaguiEndWithError
      else
        Result := cSaguiEndOfStream;
      Exit;
    end;
    if vCount > IntegerRAL(ASize) then
      vCount := ASize;
    Move(FBuffer[FPos], ABuf^, vCount);
    Inc(FPos, vCount);
    // what was read goes, once it is all of the buffer or a good part of it
    if FPos > Length(FBuffer) then
    begin
      FBuffer := '';
      FPos := 1;
      if not FEnded then
        FData.ResetEvent;
    end
    else if FPos > 65536 then
    begin
      Delete(FBuffer, 1, FPos - 1);
      FPos := 1;
    end;
    if (FMaxPending <= 0) or (Length(FBuffer) - FPos + 1 < FMaxPending) then
      FRoom.SetEvent;
    Result := vCount;
  finally
    FLock.Leave;
  end;
end;

{ TRALSaguiStreamContext }

constructor TRALSaguiStreamContext.Create(AServer: TRALSaguiServer; ARes: Psg_httpres);
begin
  inherited Create;
  Server := AServer;
  Res := ARes;
  Done := TEvent.Create(nil, True, False, '');
  Queue := TRALSaguiQueue.Create(AServer.StreamMaxPending);
  FRefs := 1;
end;

destructor TRALSaguiStreamContext.Destroy;
begin
  Queue.Release;
  FreeAndNil(Done);
  inherited Destroy;
end;

procedure TRALSaguiStreamContext.AddRef;
begin
  RALAtomicInc(FRefs);
end;

procedure TRALSaguiStreamContext.Release;
begin
  if RALAtomicDec(FRefs) = 0 then
    Free;
end;

{ TRALSaguiStreamWriter }

constructor TRALSaguiStreamWriter.Create(AContext: TRALSaguiStreamContext);
begin
  inherited Create;
  FContext := AContext;
  FQueue := AContext.Queue;
  FQueue.AddRef;
end;

destructor TRALSaguiStreamWriter.Destroy;
begin
  FQueue.Release;
  inherited Destroy;
end;

function TRALSaguiStreamWriter.Alive: boolean;
begin
  Result := not FQueue.IsReaderGone;
end;

procedure TRALSaguiStreamWriter.WriteEnd(AAborted: boolean);
begin
  FQueue.Finish(AAborted);
end;

procedure TRALSaguiStreamWriter.WriteHead(AResponse: TRALHTTPHeaderInfo;
  AStatusCode: IntegerRAL);
begin
  // the response is queued by the callback, which reads these
  TRALSaguiServer.FillHeaders(FContext.Server, TRALResponse(AResponse), FContext.Res);
  FContext.Status := AStatusCode;
  FContext.Headed := True;
  FContext.Done.SetEvent;
end;

function TRALSaguiStreamWriter.WriteRaw(const ABuffer; ASize: IntegerRAL): boolean;
begin
  Result := FQueue.Push(ABuffer, ASize, SendTimeout);
end;

{ TRALSaguiHandlerThread }

constructor TRALSaguiHandlerThread.Create(AContext: TRALSaguiStreamContext;
  ARequest: TRALRequest; AResponse: TRALResponse);
begin
  FContext := AContext;
  // the thread's own reference: the callback keeps reading the context
  FContext.AddRef;
  FRequest := ARequest;
  FResponse := AResponse;
  FreeOnTerminate := True;
  inherited Create(False);
end;

procedure TRALSaguiHandlerThread.Execute;
begin
  try
    FContext.Server.ProcessCommands(FRequest, FResponse);
  except
    // ProcessCommands answers its own errors; nothing may leave a thread
  end;
  try
    if not FContext.Headed then
    begin
      { no stream: the callback, still waiting, answers as always and frees
        what it lent }
      FContext.Done.SetEvent;
      Exit;
    end;
    try
      try
        FContext.Server.FinishStream(FRequest, FResponse);
      except
        // the stream is closed by now, one way or the other
      end;
    finally
      FResponse.Free;
      FRequest.Free;
    end;
  finally
    FContext.Release;
  end;
end;

class function TRALSaguiServer.SupportsLiveStream: boolean;
begin
  Result := True;
end;

function TRALSaguiServer.CreateStreamWriter(ARequest: TRALRequest;
  AResponse: TRALResponse): TRALStreamWriter;
begin
  Result := nil;
  if not (AResponse.EngineContext is TRALSaguiStreamContext) then
    Exit;
  Result := TRALSaguiStreamWriter.Create(TRALSaguiStreamContext(AResponse.EngineContext));
  // libmicrohttpd frames a body of unknown size itself (chunked)
  Result.FramesItself := True;
  Result.HeadOnly := ARequest.Method = amHEAD;
  Result.SendTimeout := StreamSendTimeout;
end;

class function TRALSaguiServer.DoQueueRead(Acls: Pcvoid; Aoffset: cuint64_t;
  Abuf: Pcchar; Asize: csize_t): cssize_t;
begin
  // called from C: an exception cuts the body instead of the process
  try
    Result := TRALSaguiQueue(Acls).Pull(Abuf, Asize);
  except
    Result := cSaguiEndWithError;
  end;
end;

class procedure TRALSaguiServer.DoQueueFree(Acls: Pcvoid);
begin
  TRALSaguiQueue(Acls).ReaderGone;
  TRALSaguiQueue(Acls).Release;
end;

class procedure TRALSaguiServer.FillHeaders(AServer: TRALSaguiServer;
  AResponse: TRALResponse; Ares: Psg_httpres);
var
  vStrMap: TRALSaguiStringMap;
  vCookies: TStringList;
  vInt: IntegerRAL;
begin
  vStrMap := TRALSaguiStringMap.Create(sg_httpres_headers(Ares));
  try
    vStrMap.FreeOnDestroy := False;
    vStrMap.AssignFromParams(AResponse.Params, rpkHEADER);

    vStrMap.Add('Server', 'RAL_Sagui');
    vStrMap.Add('Content-Type', AResponse.ContentType);
    vStrMap.Add('Content-Encoding', AResponse.ContentEncoding);
    vStrMap.Add('Content-Disposition', AResponse.ContentDisposition);
    vStrMap.Add('Accept-Encoding', AResponse.AcceptEncoding);
    vStrMap.Add('Content-Encription', AResponse.ContentEncription);

    vCookies := TStringList.Create;
    try
      AResponse.GetParamsCookies(vCookies, IncMinute(Now, AServer.CookieLife));
      for vInt := 0 to Pred(vCookies.Count) do
        vStrMap.Add('Set-Cookie', vCookies.Strings[vInt]);
    finally
      FreeAndNil(vCookies);
    end;
  finally
    FreeAndNil(vStrMap);
  end;
end;

class procedure TRALSaguiServer.DoStreamFree(Acls: Pcvoid);
begin
  TStream(Acls).Free;
end;

class function TRALSaguiServer.DoStreamRead(Acls: Pcvoid; Aoffset: cuint64_t;
  Abuf: Pcchar; Asize: csize_t): cssize_t;
begin
  { no body: a normal end of stream }
  if Acls = nil then
    Exit(cSaguiEndOfStream);

  // called from C: a read that raises (a spooled file) cuts the body, not the process
  try
    Result := TStream(Acls).Read(Abuf^, Asize);
  except
    Result := cSaguiEndWithError;
    Exit;
  end;
  if Result = 0 then
    Exit(cSaguiEndOfStream);
  if Result < 0 then
    Result := cSaguiEndWithError;
end;

procedure TRALSaguiServer.FreeServerHandle;
begin
  if FHandle <> nil then
    sg_httpsrv_free(FHandle);
  FHandle := nil;
end;

function TRALSaguiServer.GetPoolCount: IntegerRAL;
begin
  Result := FPoolCount;
end;

class function TRALSaguiServer.GetSaguiIP(AReq: Psg_httpreq): StringRAL;
var
  vIP: array[0..45] of cchar;
  vClient: Pcvoid;
  vLen: IntegerRAL;
begin
  Result := '';

  SgLib.Check;
  vClient := sg_httpreq_client(AReq);
  if not Assigned(vClient) then
    Exit;

  FillChar(vIP, SizeOf(vIP), 0);
  SgLib.CheckLastError(sg_ip(vClient, @vIP[0], Length(vIP)));
  { up to the first NUL, not the whole buffer: an IPv4-mapped address comes
    back as "::ffff:127.0.0.1" rewritten in place to "127.0.0.1", NUL, and
    the tail of the longer text after it - Trim does not cut at a NUL in the
    middle, and the address the IP lists compared was "127.0.0.1"#0".0.1" }
  vLen := 0;
  while (vLen < Length(vIP)) and (vIP[vLen] <> 0) do
    Inc(vLen);
  SetLength(Result, vLen);
  if vLen > 0 then
    Move(vIP[0], Result[PosIniStr], vLen);
  Result := Trim(Result);
end;

function TRALSaguiServer.GetSSL: TRALSaguiSSL;
begin
  Result := TRALSaguiSSL(GetDefaultSSL);
end;

procedure TRALSaguiServer.SetActive(const AValue: boolean);
var
  vActive: boolean;
  e: exception;
begin
  vActive := Active;

  inherited;

  if AValue = vActive then
    Exit;

  if (AValue) and (FLibPath <> '') then
  begin
    try
      SgLib.Load(FLibPath);
    except
      e := ERALException.Create(ecSaguiLibraryLoadError);
      if assigned(OnServerError) then
        OnServerError(e);
    end;
  end;

  try
    SgLib.Check;
  except
    if AValue then
      inherited SetActive(False);
    raise;
  end;
  if AValue then
  begin
    try
      OpenListener;
    except
      { the base already wrote Active := True; a server that says it is
        active while nothing listens cannot even be started again, since
        SetActive(True) is then a no-op. Same guard on every engine. }
      inherited SetActive(False);
      raise;
    end;
  end
  else
  begin
    ShutdownServerHandle;
    FreeServerHandle;
  end;
end;

procedure TRALSaguiServer.OpenListener;
var
  vLimit: Int64RAL;
begin
  { Every worker thread of this engine is created inside libmicrohttpd, so
    BeginThread never runs and IsMultiThread stays False - and that flag is
    what the memory manager reads to decide whether to lock at all:
    LockAllSmallBlockTypes and LockMediumBlocks (getmem.inc) both open with
    "if IsMultiThread then", and so does the assembler path of FastGetMem.
    A hundred foreign threads then allocate and free on unlocked free lists,
    the heap corrupts, and the process dies with no exception and no dialog.
    One connection at a time never overlaps, which is why it only appears
    under load. Every other engine gets this for free - Indy, mORMot2 and
    fpHTTP all start their workers through TThread. Never set back to False:
    threads already handed out keep running after a deactivation. }
  IsMultiThread := True;

  SetEngine('Sagui ' + sg_version_str);
  CreateServerHandle;
  { before listening: libmicrohttpd only reads the pool size and the connection
    limit while the server is set up }
  if FHandle <> nil then
  begin
    SetMaxConnections(FMaxConnections);
    { libmicrohttpd refuses to start thread-per-connection with a pool
      size, and sg_httpsrv_listen passes one whenever it is above 0 }
    if FThreadPerConnection then
      sg_httpsrv_set_thr_pool_size(FHandle, 0)
    else
      SetPoolCount(PoolCount);
    { the library holds the whole body (and every multipart part) in memory
      before the request callback: its limits are RAL's (RALRequestBodyLimit,
      read here, at activation), in place of its own 4 MB body and 64 MB
      uploads. 0 opens them to half the range }
    vLimit := RALRequestBodyLimit(Self);
    if (vLimit <= 0) or (vLimit > Int64RAL(High(csize_t) div 2)) then
      vLimit := Int64RAL(High(csize_t) div 2);
    sg_httpsrv_set_payld_limit(FHandle, csize_t(vLimit));
    sg_httpsrv_set_uplds_limit(FHandle, cuint64_t(vLimit));
  end;
  if not InitializeServer then
  begin
    FreeServerHandle;
    raise ERALException.CreateFmt(ecServerListenFailed, ['Sagui', Port]);
  end;
end;

procedure TRALSaguiServer.SetMaxConnections(const AValue: IntegerRAL);
begin
  if AValue < 0 then
    FMaxConnections := 0
  else
    FMaxConnections := AValue;

  if FHandle = nil then
    Exit;

  if FMaxConnections > 0 then
    sg_httpsrv_set_con_limit(FHandle, FMaxConnections)
  else
    { 0 is no limit for RAL, and libmicrohttpd reads a literal 0 as "accept nothing" }
    sg_httpsrv_set_con_limit(FHandle, 9999999);
end;

procedure TRALSaguiServer.DefineProperties(Filer: TFiler);
begin
  inherited;
  Filer.DefineProperty('ConnectionLimit', ReadOldConnectionLimit, nil, False);
end;

procedure TRALSaguiServer.ReadOldConnectionLimit(Reader: TReader);
var
  vOld: Int64RAL;
begin
  { ReadInt64 and not ReadInteger: the old property was Int64RAL, and it falls
    back to the 32-bit read for the values that were really written }
  vOld := Reader.ReadInt64;
  if (vOld <= 0) or (vOld >= 9999999) then
    MaxConnections := 0 // the old default, which is what 0 means now
  else
    MaxConnections := IntegerRAL(vOld);
end;

procedure TRALSaguiServer.SetLibPath(const AValue: TFileName);
begin
  if AValue = FLibPath then
    Exit;

  if FileExists(AValue) then
    FLibPath := AValue;
end;

procedure TRALSaguiServer.SetSessionTimeout(const AValue: IntegerRAL);
begin
  inherited;
end;

procedure TRALSaguiServer.SetSSL(const AValue: TRALSaguiSSL);
begin
  TRALSaguiSSL(GetDefaultSSL).Assign(AValue);
end;

function TRALSaguiServer.TLSProvisioning: TRALTLSProvisioning;
begin
  Result := tpPEMText;
end;

function TRALSaguiServer.GetTLSCertificate(out ACertificate: TRALTLSCertificate): boolean;
begin
  RALClearTLSCertificate(ACertificate);
  ACertificate.CertificatePEM := SSL.Certificate;
  ACertificate.PrivateKeyPEM := SSL.PrivateKey;
  ACertificate.PrivateKeyPassword := SSL.PrivatePassword;
  Result := ACertificate.CertificatePEM <> '';
end;

function TRALSaguiServer.SetTLSCertificate(
  const ACertificate: TRALTLSCertificate): TRALTLSApplyResult;
begin
  { the TLS plugin's terminator takes the new profile for the connections to
    come, without stopping the listener }
  if Assigned(TLSLayer) and TLSLayer.TLSLayerEnabled then
  begin
    TLSLayer.TLSLayerReload;
    Result := tarApplied;
    Exit;
  end;
  SSL.Certificate := ACertificate.CertificatePEM;
  SSL.PrivateKey := ACertificate.PrivateKeyPEM;
  SSL.PrivatePassword := ACertificate.PrivateKeyPassword;
  SSL.Enabled := True;
  Result := tarApplied;

  if FHandle = nil then
    Exit;
  ShutdownServerHandle;
  FreeServerHandle;
  try
    OpenListener;
  except
    { nothing listens: the server says so }
    inherited SetActive(False);
    raise;
  end;
end;

procedure TRALSaguiServer.ShutdownServerHandle;
begin
  { a terminator the plugin left running (it was switched off meanwhile) }
  if Assigned(TLSLayer) then
    TLSLayer.TLSLayerUnterminate;
  if FHandle <> nil then
    sg_httpsrv_shutdown(FHandle);
end;

{ Negative or zero goes back to the default, and not out of a taste for
  rounding: FPoolCount ends up in sg_httpsrv_set_thr_pool_size, which takes a
  cuint - so -1 does not mean "automatic" there, it means 4294967295 threads
  asked of libmicrohttpd, and 0 means a server with nobody to answer. Three
  samples in the examples repository carried exactly that -1 in a form file,
  typed meaning "automatic", which is another library's convention and not
  this one's.

  Same rule as MaxConnections right above: a value the layer below cannot
  keep never reaches it. }
procedure TRALSaguiServer.SetPoolCount(const AValue: IntegerRAL);
begin
  if AValue <= 0 then
    FPoolCount := DEFAULTPOOLCOUNT
  else
    FPoolCount := AValue;
  { the sanitised value: a zero or negative AValue reached the library as it
    came, while the property already read DEFAULTPOOLCOUNT }
  if FHandle <> nil then
    sg_httpsrv_set_thr_pool_size(FHandle, FPoolCount);
end;

procedure TRALSaguiServer.SetPort(const AValue: IntegerRAL);
var
  vActive: boolean;
begin
  if AValue = Port then
    Exit;

  vActive := Self.Active;
  Active := False;

  { inherited before reactivating: sg_httpsrv_listen reads Port, which the base
    class stores }
  inherited;
  Active := vActive;
end;

function TRALSaguiServer.InitializeServer: boolean;
var
  e: exception;
  vBackend: IntegerRAL;
begin
  { a TLS plugin on the server rules over the engine's own SSL: libsagui is
    given the loopback only, and the plugin ends TLS on the public port and
    forwards (the library needs no TLS of its own, which many builds lack) }
  if Assigned(TLSLayer) and TLSLayer.TLSLayerEnabled then
  begin
    SSL.Enabled := False;
    vBackend := RALFreeTCPPort(rimIPv4);
    Result := Assigned(sg_httpsrv_listen2) and
      sg_httpsrv_listen2(FHandle, '127.0.0.1', vBackend, 1024, FThreadPerConnection);
    if Result and not TLSLayer.TLSLayerTerminate(Port, vBackend, 'http/1.1') then
    begin
      Result := False;
      sg_httpsrv_shutdown(FHandle);
    end;
    Exit;
  end;
  if Assigned(TLSLayer) then
    SSL.Enabled := False;

  if SSL.Enabled then
  begin
    if not Assigned(sg_httpsrv_tls_listen3) then
    begin
      { no TLS in this libsagui build: the error goes out, nothing else is called }
      e := ERALException.Create(ecSaguiServerUnsupportedTLS);
      if assigned(OnServerError) then
        OnServerError(e);
      raise e;
    end;

    Result := sg_httpsrv_tls_listen3(FHandle, pansichar(SSL.PrivateKey),
      pansichar(SSL.PrivatePassword), pansichar(SSL.Certificate),
      pansichar(SSL.Trust), pansichar(SSL.DHParams), pansichar(SSL.Priorities), Port,
      FThreadPerConnection);
  end
  else
  begin
    Result := sg_httpsrv_listen(FHandle, Port, FThreadPerConnection);
  end;
end;

function TRALSaguiServer.IPv6IsImplemented: boolean;
begin
  Result := True;
end;

{ TRALSaguiStringMap }

procedure TRALSaguiStringMap.Add(const AName, AValue: StringRAL);
begin
  if AValue = '' then
    Exit;

  SgLib.Check;
  SgLib.CheckLastError(sg_strmap_add(FHandle, PAnsiChar(AnsiString(AName)),
                       PAnsiChar(AnsiString(AValue))));
end;

procedure TRALSaguiStringMap.AppendToParams(AParams: TRALParams; AKind: TRALParamKind);
var
  vName, vValue: StringRAL;
begin
  if not Assigned(FHandle^) then
    Exit;

  First;
  repeat
    GetPair(vName, vValue);
    { a query or form name the client repeated keeps every value }
    if AKind in [rpkQUERY, rpkFIELD] then
      AParams.AddReceivedParam(vName, vValue, AKind)
    else
      AParams.AddParam(vName, vValue, AKind);
  until not Next;
end;

procedure TRALSaguiStringMap.AssignFromParams(AParams: TRALParams; AKind: TRALParamKind);
var
  vInt: integer;
  vParam: TRALParam;
begin
  { what this fills is the response's header map, and each entry becomes one
    header line: no CR or LF in it, as on every engine }
  for vInt := 0 to Pred(AParams.Count) do
  begin
    vParam := AParams.Index[vInt];
    if vParam.Kind = AKind then
      Add(RALSafeHeaderText(vParam.ParamName), RALSafeHeaderText(vParam.AsString));
  end;
end;

constructor TRALSaguiStringMap.Create(AHandle: Pointer);
begin
  inherited Create;
  FHandle := AHandle;
  FCurrent := AHandle;
  FFreeOnDestroy := True;
end;

destructor TRALSaguiStringMap.Destroy;
begin
  FCurrent := nil;
  if FFreeOnDestroy then
  begin
    SgLib.Check;
    sg_strmap_cleanup(FHandle);
  end;
  FHandle := nil;
  inherited;
end;

function TRALSaguiStringMap.First: boolean;
begin
  FCurrent := FHandle;
  Result := True;
end;

function TRALSaguiStringMap.GetCount: integer;
begin
  SgLib.Check;
  Result := sg_strmap_count(FHandle^);
end;

procedure TRALSaguiStringMap.GetPair(var AName, AValue: StringRAL);
begin
  SgLib.Check;
  AName := sg_strmap_name(FCurrent^);
  AValue := sg_strmap_val(FCurrent^);
end;

function TRALSaguiStringMap.MapList: TStringList;
var
  vName, vValue: StringRAL;
begin
  Result := TStringList.Create;

  First;
  repeat
    GetPair(vName, vValue);
    Result.Add(vName + '=' + vValue);
  until not Next;
end;

function TRALSaguiStringMap.Next: boolean;
begin
  SgLib.Check;
  SgLib.CheckLastError(sg_strmap_next(FCurrent));
  Result := Assigned(FCurrent^);
end;

{ TRALSaguiUploadMap }

procedure TRALSaguiUploadMap.AppendToParams(AParams: TRALParams);
var
  vFile: TRALSaguiUploadFile;
  vParam: TRALParam;
begin
  First;
  repeat
    vFile := GetFile;
  try
    if Assigned(vFile.StreamHandle) then
    begin
      vParam := AParams.NewParam;
      vParam.ParamName := vFile.Field;
      vParam.FileName := vFile.Name;
      { lent, not copied: the library frees the part (DoUploadFree) when it
        cleans the request up, after the callback that owns these params }
      vParam.BorrowStream(TStream(vFile.StreamHandle));
      vParam.ContentType := vFile.Mime;
      vParam.Kind := rpkBODY;
    end;
  finally
    vFile.Free;
  end;
  until not Next;
end;

constructor TRALSaguiUploadMap.Create(AHandle: Pointer);
begin
  inherited Create;
  FHandle := AHandle;
  FCurrent := AHandle;
end;

destructor TRALSaguiUploadMap.Destroy;
begin
  FCurrent := nil;
  FHandle := nil;
  inherited;
end;

function TRALSaguiUploadMap.First: boolean;
begin
  FCurrent := FHandle;
  Result := True;
end;

function TRALSaguiUploadMap.GetCount: integer;
begin
  SgLib.Check;
  Result := sg_httpuplds_count(FHandle);
end;

function TRALSaguiUploadMap.GetFile: TRALSaguiUploadFile;
begin
  Result := TRALSaguiUploadFile.Create(FCurrent);
end;

function TRALSaguiUploadMap.Next: boolean;
begin
  SgLib.Check;
  SgLib.CheckLastError(sg_httpuplds_next(@FCurrent));
  Result := Assigned(FCurrent);
end;

{ TRALSaguiUploadFile }

constructor TRALSaguiUploadFile.Create(AHandle: Pointer);
begin
  FHandle := AHandle;

  SgLib.Check;
  FStreamHandle := sg_httpupld_handle(FHandle);
  FDirectory := sg_httpupld_dir(FHandle);
  FField := sg_httpupld_field(FHandle);
  FName := sg_httpupld_name(FHandle);
  FMime := sg_httpupld_mime(FHandle);
  FEncoding := sg_httpupld_encoding(FHandle);
  FSize := sg_httpupld_size(FHandle);
end;

function TRALSaguiUploadFile.GetHandle: Pointer;
begin
  Result := FHandle;
end;

end.
