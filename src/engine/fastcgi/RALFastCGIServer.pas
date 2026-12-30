{ FastCGI 1.0 server engine (the protocol written here, the same on Delphi and
  FPC): nginx (fastcgi_pass) or Apache (mod_proxy_fcgi) hand requests to it
  over TCP; connections are kept (FCGI_KEEP_CONN) and a streamed response
  goes out live, record by record. }
unit RALFastCGIServer;

{$I ..\..\core\PascalRAL.inc}

interface

uses
  Classes, SysUtils, SyncObjs, DateUtils,
  RALTypes, RALConsts, RALTools, RALServer, RALRequest, RALResponse, RALParams,
  RALCustomObjects, RALResponseStream, RALResponsePages, RALStream, RALSocket, RALNetwork,
  RALContent;

const
  /// FastCGI record types (the specification, section 8).
  FCGI_BEGIN_REQUEST = 1;
  /// Record type: web server aborts a request.
  FCGI_ABORT_REQUEST = 2;
  /// Record type: end of a request.
  FCGI_END_REQUEST = 3;
  /// Record type: request params.
  FCGI_PARAMS = 4;
  /// Record type: request body.
  FCGI_STDIN = 5;
  /// Record type: response bytes.
  FCGI_STDOUT = 6;
  /// Record type: error output.
  FCGI_STDERR = 7;
  /// Record type: extra data (filter role).
  FCGI_DATA = 8;
  /// Record type: query of the application's values.
  FCGI_GET_VALUES = 9;
  /// Record type: answer to it.
  FCGI_GET_VALUES_RESULT = 10;
  /// Record type: answer to an unknown record type.
  FCGI_UNKNOWN_TYPE = 11;
  /// The responder role, the only one served.
  FCGI_RESPONDER = 1;
  /// BEGIN_REQUEST flag: keep the connection after the request.
  FCGI_KEEP_CONN = 1;

type
  TRALFastCGIServer = class;

  { One connection from the web server: records are read, one request at a
    time (nginx and Apache do not multiplex), answered, and the connection is
    kept while the web server asks for it. }
  TRALFastCGIConnection = class(TThread)
  private
    /// Socket to the web server.
    FChannel: TRALSocketChannel;
    /// Records built and not sent yet.
    FOut: TBytes;
    /// Bytes of FOut in use.
    FOutSize: IntegerRAL;
    /// The RAL server.
    FServer: TRALFastCGIServer;
    /// Serialises the records written.
    FWriteLock: TCriticalSection;

    /// Appends one record to the output; the caller holds FWriteLock.
    procedure AddRecord(AType: Byte; ARequestId: Word; AData: PByte; ASize: IntegerRAL);
    { Appends ASize bytes as STDOUT records, sending whenever a whole record
      no longer fits; the caller holds FWriteLock. }
    function AddStdout(ARequestId: Word; AData: PByte; ASize: IntegerRAL): boolean;
    /// Sends what was appended; the caller holds FWriteLock. False when the connection broke.
    function SendOut: boolean;
  protected
    procedure Execute; override;
  public
    /// A connection over ASocket (owned) for AServer.
    constructor Create(AServer: TRALFastCGIServer; ASocket: TRALSocket);
    destructor Destroy; override;

    { Ends ARequestId: the empty STDOUT that closes the body (when
      ACloseStdout) and END_REQUEST with AAppStatus, sent with what waits. }
    function WriteEnd(ARequestId: Word; AAppStatus: Integer; ACloseStdout: boolean): boolean;
    /// Writes one record of AType for ARequestId (empty content allowed), with what waits.
    function WriteRecord(AType: Byte; ARequestId: Word; const AData; ASize: IntegerRAL): boolean;
    { Writes ASize bytes as STDOUT records; with AFlush they go now, else they
      wait for the next write that sends. }
    function WriteStdout(ARequestId: Word; const AData; ASize: IntegerRAL;
      AFlush: boolean): boolean;
  end;

  { The listener: accepts the web server's connections and gives each a
    thread. Port is the TCP port nginx's fastcgi_pass points at; it listens
    on 127.0.0.1 unless IPConfig.IPv4Bind says otherwise. }
  TRALFastCGIServer = class(TRALServer)
  private
    /// Thread that accepts connections.
    FAcceptThread: TThread;
    FAllowedPeers: TStrings;
    /// Open connections.
    FConnections: TList;
    /// Guards FConnections.
    FConnLock: TCriticalSection;
    /// Listening socket.
    FListener: TRALSocket;
    FMaxConnections: IntegerRAL;
    /// AllowedPeers as the server started, read by the accept thread.
    FPeers: TStringList;
    FReadTimeout: IntegerRAL;

    /// Takes AConnection out of the list.
    procedure ConnectionDone(AConnection: TRALFastCGIConnection);
    procedure SetAllowedPeers(const AValue: TStrings);
  protected
    function CreateStreamWriter(ARequest: TRALRequest; AResponse: TRALResponse): TRALStreamWriter; override;
    procedure SetActive(const AValue: boolean); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    /// The header block of a CGI response: Status line, headers, cookies, blank line.
    function ResponseHead(AResponse: TRALResponse; AStatusCode: IntegerRAL): RawByteString;
    class function SupportsLiveStream: boolean; override;
  published
    { Addresses of the web servers that may connect, one per line ('*' is any
      address, 'loopback' any loopback one); empty, only this machine. The
      peer is trusted with REMOTE_ADDR and HTTPS. Read when the server starts. }
    property AllowedPeers: TStrings read FAllowedPeers write SetAllowedPeers;
    /// Most connections from the web server at once; 0 is no limit.
    property MaxConnections: IntegerRAL read FMaxConnections write FMaxConnections default 0;
    /// Milliseconds a connection may stay silent in the middle of a request.
    property ReadTimeout: IntegerRAL read FReadTimeout write FReadTimeout default 30000;
  end;

implementation

type
  /// What a streamed answer writes through: the connection and the request id.
  TRALFastCGIContext = class
  public
    /// Connection of the request.
    Connection: TRALFastCGIConnection;
    /// FCGI_END_REQUEST was sent.
    Ended: boolean;
    /// Status and headers went out.
    HeadSent: boolean;
    /// FastCGI request id.
    RequestId: Word;
    /// The RAL server.
    Server: TRALFastCGIServer;
  end;

  /// Writer of a streamed response as STDOUT records.
  TRALFastCGIStreamWriter = class(TRALStreamWriter)
  private
    /// Request the stream belongs to.
    FContext: TRALFastCGIContext;
  public
    /// A writer for AContext.
    constructor Create(AContext: TRALFastCGIContext);

    function Alive: boolean; override;
    procedure WriteEnd(AAborted: boolean); override;
    procedure WriteHead(AResponse: TRALHTTPHeaderInfo; AStatusCode: IntegerRAL); override;
    function WriteRaw(const ABuffer; ASize: IntegerRAL): boolean; override;
  end;

  /// Thread that accepts the web server's connections.
  TRALFastCGIAccept = class(TThread)
  private
    /// Server it accepts for.
    FServer: TRALFastCGIServer;
  protected
    procedure Execute; override;
  public
    /// The accept thread of AServer, started.
    constructor Create(AServer: TRALFastCGIServer);
  end;

{ TRALFastCGIStreamWriter }

constructor TRALFastCGIStreamWriter.Create(AContext: TRALFastCGIContext);
begin
  inherited Create;
  FContext := AContext;
  FramesItself := True; // FastCGI records delimit the body; no chunks
end;

function TRALFastCGIStreamWriter.Alive: boolean;
begin
  Result := not FContext.Connection.Terminated;
end;

procedure TRALFastCGIStreamWriter.WriteHead(AResponse: TRALHTTPHeaderInfo; AStatusCode: IntegerRAL);
var
  vHead: RawByteString;
begin
  vHead := FContext.Server.ResponseHead(TRALResponse(AResponse), AStatusCode);
  FContext.HeadSent := True;
  FContext.Connection.WriteStdout(FContext.RequestId, Pointer(vHead)^, Length(vHead), True);
end;

function TRALFastCGIStreamWriter.WriteRaw(const ABuffer; ASize: IntegerRAL): boolean;
begin
  Result := FContext.Connection.WriteStdout(FContext.RequestId, ABuffer, ASize, True);
end;

procedure TRALFastCGIStreamWriter.WriteEnd(AAborted: boolean);
begin
  FContext.Ended := True;
  FContext.Connection.WriteEnd(FContext.RequestId, Ord(AAborted), True);
end;

{ TRALFastCGIAccept }

constructor TRALFastCGIAccept.Create(AServer: TRALFastCGIServer);
begin
  FServer := AServer;
  inherited Create(False);
end;

procedure TRALFastCGIAccept.Execute;
var
  vSocket: TRALSocket;
  vConn: TRALFastCGIConnection;
begin
  while not Terminated do
  begin
    try
      if (FServer.FListener.WaitFor(RALPollIn, 200) and RALPollIn) = 0 then
        Continue;
      vSocket := FServer.FListener.Accept;
      if vSocket = nil then
        Continue;
      // the peer vouches for REMOTE_ADDR and HTTPS: only the web servers allowed
      if not RALPeerAllowed(vSocket.PeerAddress, FServer.FPeers) then
      begin
        vSocket.Free;
        Continue;
      end;
      FServer.FConnLock.Acquire;
      try
        if (FServer.FMaxConnections > 0) and
           (FServer.FConnections.Count >= FServer.FMaxConnections) then
        begin
          vSocket.Free;
          Continue;
        end;
        vConn := TRALFastCGIConnection.Create(FServer, vSocket);
        FServer.FConnections.Add(vConn);
      finally
        FServer.FConnLock.Release;
      end;
      vConn.Start;
    except
      // a refused accept must not end the listener
      if not Terminated then
        Sleep(10);
    end;
  end;
end;

{ TRALFastCGIConnection }

constructor TRALFastCGIConnection.Create(AServer: TRALFastCGIServer; ASocket: TRALSocket);
begin
  FServer := AServer;
  FChannel := TRALSocketChannel.Create(ASocket, True);
  FWriteLock := TCriticalSection.Create;
  FreeOnTerminate := True;
  inherited Create(True);
end;

destructor TRALFastCGIConnection.Destroy;
begin
  FServer.ConnectionDone(Self);
  FreeAndNil(FChannel);
  FreeAndNil(FWriteLock);
  inherited;
end;

const
  /// The most content one record carries: a multiple of 8, so it needs no padding.
  cRecordMax = 65528;
  /// What the output holds before it is sent: one whole record.
  cOutMax = cRecordMax + 8;

procedure TRALFastCGIConnection.AddRecord(AType: Byte; ARequestId: Word; AData: PByte;
  ASize: IntegerRAL);
var
  vPad, vNeed, vRoom: IntegerRAL;
  vPtr: PByte;
begin
  vPad := (8 - (ASize mod 8)) mod 8;
  vNeed := FOutSize + 8 + ASize + vPad;
  if vNeed > Length(FOut) then
  begin
    // doubles from 4 KB up to a whole record and the two that end a request
    vRoom := 2 * vNeed;
    if vRoom < 4096 then
      vRoom := 4096
    else if vRoom > cOutMax + 32 then
      vRoom := cOutMax + 32;
    if vRoom < vNeed then
      vRoom := vNeed;
    SetLength(FOut, vRoom);
  end;
  vPtr := @FOut[FOutSize];
  vPtr[0] := 1; // version
  vPtr[1] := AType;
  vPtr[2] := Byte(ARequestId shr 8);
  vPtr[3] := Byte(ARequestId);
  vPtr[4] := Byte(ASize shr 8);
  vPtr[5] := Byte(ASize);
  vPtr[6] := Byte(vPad);
  vPtr[7] := 0;
  if ASize > 0 then
    Move(AData^, vPtr[8], ASize);
  if vPad > 0 then
    FillChar(vPtr[8 + ASize], vPad, 0);
  FOutSize := vNeed;
end;

function TRALFastCGIConnection.AddStdout(ARequestId: Word; AData: PByte;
  ASize: IntegerRAL): boolean;
var
  vPiece: IntegerRAL;
begin
  Result := True;
  while Result and (ASize > 0) do
  begin
    vPiece := ASize;
    if vPiece > cRecordMax then
      vPiece := cRecordMax;
    if FOutSize + 8 + vPiece + 7 > cOutMax then
    begin
      Result := SendOut;
      if not Result then
        Exit;
    end;
    AddRecord(FCGI_STDOUT, ARequestId, AData, vPiece);
    Inc(AData, vPiece);
    Dec(ASize, vPiece);
  end;
end;

function TRALFastCGIConnection.SendOut: boolean;
begin
  Result := True;
  if FOutSize = 0 then
    Exit;
  try
    FChannel.WriteAll(FOut[0], FOutSize, FServer.ReadTimeout);
  except
    Result := False;
  end;
  FOutSize := 0;
end;

function TRALFastCGIConnection.WriteRecord(AType: Byte; ARequestId: Word; const AData;
  ASize: IntegerRAL): boolean;
begin
  FWriteLock.Acquire;
  try
    AddRecord(AType, ARequestId, @AData, ASize);
    Result := SendOut;
  finally
    FWriteLock.Release;
  end;
end;

function TRALFastCGIConnection.WriteStdout(ARequestId: Word; const AData; ASize: IntegerRAL;
  AFlush: boolean): boolean;
begin
  FWriteLock.Acquire;
  try
    Result := AddStdout(ARequestId, @AData, ASize);
    if Result and AFlush then
      Result := SendOut;
  finally
    FWriteLock.Release;
  end;
end;

function TRALFastCGIConnection.WriteEnd(ARequestId: Word; AAppStatus: Integer;
  ACloseStdout: boolean): boolean;
var
  vBody: array[0..7] of Byte;
begin
  FillChar(vBody, SizeOf(vBody), 0);
  vBody[0] := Byte(AAppStatus shr 24);
  vBody[1] := Byte(AAppStatus shr 16);
  vBody[2] := Byte(AAppStatus shr 8);
  vBody[3] := Byte(AAppStatus);
  vBody[4] := 0; // FCGI_REQUEST_COMPLETE
  FWriteLock.Acquire;
  try
    if ACloseStdout then
      AddRecord(FCGI_STDOUT, ARequestId, nil, 0);
    AddRecord(FCGI_END_REQUEST, ARequestId, @vBody[0], 8);
    Result := SendOut;
  finally
    FWriteLock.Release;
  end;
end;

/// Reads a name-value length: one byte below 128, else four.
function ReadLength(const AData: RawByteString; var APos: IntegerRAL; out ALen: IntegerRAL): boolean;
begin
  Result := False;
  if APos > Length(AData) then
    Exit;
  if Ord(AData[APos]) < 128 then
  begin
    ALen := Ord(AData[APos]);
    Inc(APos);
  end
  else
  begin
    if APos + 3 > Length(AData) then
      Exit;
    ALen := ((Ord(AData[APos]) and $7F) shl 24) or (Ord(AData[APos + 1]) shl 16) or
      (Ord(AData[APos + 2]) shl 8) or Ord(AData[APos + 3]);
    Inc(APos, 4);
  end;
  Result := True;
end;

/// Reads the name-value pairs of FCGI_PARAMS into AVars, as the bytes they are.
procedure ParseParams(const AData: RawByteString; AVars: TRALCGIVariables);
var
  vPos, vNameLen, vValueLen, vLeft: IntegerRAL;
  vData: PAnsiChar;
begin
  vData := PAnsiChar(Pointer(AData));
  vPos := 1;
  while vPos <= Length(AData) do
  begin
    if not ReadLength(AData, vPos, vNameLen) or not ReadLength(AData, vPos, vValueLen) then
      Exit;
    // each length against what is left, never their sum: two of 2^30 overflow it
    vLeft := Length(AData) - vPos + 1;
    if (vNameLen > vLeft) or (vValueLen > vLeft - vNameLen) then
      Exit;
    AVars.Add(vData + vPos - 1, vNameLen, vData + vPos - 1 + vNameLen, vValueLen);
    Inc(vPos, vNameLen + vValueLen);
  end;
end;

procedure TRALFastCGIConnection.Execute;
var
  vHead: array[0..7] of Byte;
  vType: Byte;
  vId, vActiveId: Word;
  vLen, vPad, vPos: IntegerRAL;
  vContent, vParams, vBody, vScratch: RawByteString;
  vKeep, vKeepAfter, vInRequest, vParamsDone: boolean;
  vEnv: TRALCGIVariables;
  vRequest: TRALRequest;
  vResponse: TRALResponse;
  vContext: TRALFastCGIContext;
  vStream: TStream;
  vHeadText: RawByteString;
  vAnswer: array[0..7] of Byte;
  vPairs: RawByteString;
  vBodySize, vBodyLimit: Int64RAL;
  vOversized: boolean;

  { all ACount bytes: ReadWait gives what is there, and a record larger than
    one TCP segment (a body nginx sends in 64 KB records) arrives in pieces }
  function ReadExact(var ABuffer; ACount: IntegerRAL): boolean;
  var
    vGot, vRead: IntegerRAL;
  begin
    Result := False;
    vGot := 0;
    while vGot < ACount do
    begin
      vRead := FChannel.ReadWait(PByte(NativeUInt(@ABuffer) + NativeUInt(vGot))^,
        ACount - vGot, FServer.ReadTimeout);
      if vRead <= 0 then
        Exit;
      Inc(vGot, vRead);
    end;
    Result := True;
  end;

  procedure AddPair(const AName, AValue: RawByteString);
  begin
    vPairs := vPairs + AnsiChar(Length(AName)) + AnsiChar(Length(AValue)) + AName + AValue;
  end;

begin
  vEnv := TRALCGIVariables.Create;
  vKeep := True;
  vKeepAfter := True;
  vInRequest := False;
  vActiveId := 0;
  vBodySize := 0;
  vBodyLimit := 0;
  vOversized := False;
  try
    while vKeep and not Terminated do
    begin
      if not ReadExact(vHead, 8) then
        Break;
      vType := vHead[1];
      vId := (vHead[2] shl 8) or vHead[3];
      vLen := (vHead[4] shl 8) or vHead[5];
      vPad := vHead[6];
      SetLength(vContent, vLen);
      if (vLen > 0) and not ReadExact(vContent[1], vLen) then
        Break;
      if vPad > 0 then
      begin
        SetLength(vScratch, vPad);
        if not ReadExact(vScratch[1], vPad) then
          Break;
      end;

      case vType of
        FCGI_GET_VALUES:
        begin
          vPairs := '';
          AddPair('FCGI_MPXS_CONNS', '0');
          AddPair('FCGI_MAX_CONNS', RawByteString(IntToStr(FServer.MaxConnections)));
          AddPair('FCGI_MAX_REQS', RawByteString(IntToStr(FServer.MaxConnections)));
          WriteRecord(FCGI_GET_VALUES_RESULT, 0, Pointer(vPairs)^, Length(vPairs));
        end;
        FCGI_BEGIN_REQUEST:
        begin
          if (vLen < 8) or (((Ord(vContent[1]) shl 8) or Ord(vContent[2])) <> FCGI_RESPONDER) then
          begin
            { another role: FCGI_UNKNOWN_ROLE }
            FillChar(vAnswer, SizeOf(vAnswer), 0);
            vAnswer[4] := 3;
            WriteRecord(FCGI_END_REQUEST, vId, vAnswer, 8);
            Continue;
          end;
          { without FCGI_KEEP_CONN the connection closes when this request ends }
          vKeepAfter := (Ord(vContent[3]) and FCGI_KEEP_CONN) <> 0;
          vActiveId := vId;
          vInRequest := True;
          vParamsDone := False;
          vParams := '';
          vBody := '';
          vBodySize := 0;
          vOversized := False;
          vBodyLimit := RALRequestBodyLimit(FServer);
          vEnv.Clear;
        end;
        FCGI_ABORT_REQUEST:
        begin
          if vInRequest and (vId = vActiveId) then
          begin
            vInRequest := False;
            WriteEnd(vId, 0, False);
            vKeep := vKeepAfter;
          end;
        end;
        FCGI_PARAMS:
          if vInRequest and (vId = vActiveId) then
          begin
            if vLen = 0 then
            begin
              vParamsDone := True;
              ParseParams(vParams, vEnv);
            end
            else
              vParams := vParams + vContent;
          end;
        FCGI_STDIN:
          if vInRequest and (vId = vActiveId) then
          begin
            if vLen > 0 then
            begin
              { kept only up to RALRequestBodyLimit: past it the rest is
                read and dropped, and the request answers 413 }
              Inc(vBodySize, vLen);
              if not vOversized and (vBodyLimit > 0) and (vBodySize > vBodyLimit) then
              begin
                vOversized := True;
                vBody := '';
              end;
              if not vOversized then
                vBody := vBody + vContent;
            end
            else
            begin
              { the body is whole: the request runs }
              vInRequest := False;
              vRequest := FServer.CreateRequest;
              vResponse := FServer.CreateResponse;
              vContext := TRALFastCGIContext.Create;
              try
                vEnv.FillRequest(vRequest);
                // what came, when no CONTENT_LENGTH said it (or it said less)
                if vBodySize > vRequest.ContentSize then
                  vRequest.ContentSize := vBodySize;
                FServer.DecodeAuth(vRequest);

                FServer.ValidateRequest(vRequest, vResponse);
                if vOversized and (vResponse.StatusCode < HTTP_BadRequest) then
                  vResponse.Answer(HTTP_RequestEntityTooLarge);
                if vResponse.StatusCode < HTTP_BadRequest then
                  vRequest.SetWireBody(vBody);
                vContext.Connection := Self;
                vContext.RequestId := vActiveId;
                vContext.Server := FServer;
                vResponse.EngineContext := vContext;
                try
                FServer.ProcessCommands(vRequest, vResponse);
                if not FServer.FinishStream(vRequest, vResponse) then
                begin
                  vStream := vResponse.TakeWireStream;
                  try
                    vRequest.Finish;
                    { head, body and the two records that end the request go
                      out together, a whole record at a time }
                    vHeadText := FServer.ResponseHead(vResponse, vResponse.StatusCode);
                    vContext.HeadSent := True;
                    WriteStdout(vActiveId, Pointer(vHeadText)^, Length(vHeadText), False);
                    if (vStream <> nil) and (vRequest.Method <> amHEAD) then
                    begin
                      vStream.Position := 0;
                      SetLength(vScratch, RALWorkBufferSize(vStream));
                      repeat
                        vPos := vStream.Read(vScratch[1], Length(vScratch));
                      until (vPos <= 0) or not WriteStdout(vActiveId, vScratch[1], vPos, False);
                    end;
                  finally
                    vStream.Free;
                  end;
                  WriteEnd(vActiveId, 0, True);
                end
                else if not vContext.Ended then
                  WriteEnd(vActiveId, 0, True);
                except
                  on E: Exception do
                  begin
                    { nothing sent yet: a 500; else the request ends cut }
                    if not vContext.HeadSent then
                    begin
                      vHeadText := 'Status: 500'#13#10'Content-Type: text/plain'#13#10#13#10;
                      WriteStdout(vActiveId, Pointer(vHeadText)^, Length(vHeadText), False);
                    end;
                    if not vContext.Ended then
                      WriteEnd(vActiveId, 1, True);
                  end;
                end;
              finally
                vRequest.Free;
                vResponse.Free;
                vContext.Free;
              end;
              vBody := '';
              vKeep := vKeepAfter;
            end;
          end;
      else
        if vType > FCGI_UNKNOWN_TYPE then
        begin
          FillChar(vAnswer, SizeOf(vAnswer), 0);
          vAnswer[0] := vType;
          WriteRecord(FCGI_UNKNOWN_TYPE, 0, vAnswer, 8);
        end;
      end;
    end;
  finally
    vEnv.Free;
    FChannel.Close;
  end;
end;

{ TRALFastCGIServer }

constructor TRALFastCGIServer.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FAllowedPeers := TStringList.Create;
  FConnections := TList.Create;
  FConnLock := TCriticalSection.Create;
  FPeers := TStringList.Create;
  FReadTimeout := 30000;
  { the web server tells who the client is and whether it came over TLS:
    only this machine reaches the port unless the bind says otherwise }
  IPConfig.IPv4Bind := '127.0.0.1';
  Port := 9000;
  SetEngine('FastCGI ' + StringRAL(RALVERSION));
end;

destructor TRALFastCGIServer.Destroy;
begin
  Active := False;
  FreeAndNil(FConnections);
  FreeAndNil(FConnLock);
  FreeAndNil(FPeers);
  FreeAndNil(FAllowedPeers);
  inherited;
end;

procedure TRALFastCGIServer.SetAllowedPeers(const AValue: TStrings);
begin
  FAllowedPeers.Assign(AValue);
end;

class function TRALFastCGIServer.SupportsLiveStream: boolean;
begin
  Result := True;
end;

function TRALFastCGIServer.CreateStreamWriter(ARequest: TRALRequest;
  AResponse: TRALResponse): TRALStreamWriter;
begin
  if AResponse.EngineContext is TRALFastCGIContext then
    Result := TRALFastCGIStreamWriter.Create(TRALFastCGIContext(AResponse.EngineContext))
  else
    Result := nil;
end;

procedure TRALFastCGIServer.ConnectionDone(AConnection: TRALFastCGIConnection);
begin
  if FConnLock = nil then
    Exit;
  FConnLock.Acquire;
  try
    FConnections.Remove(AConnection);
  finally
    FConnLock.Release;
  end;
end;

function TRALFastCGIServer.ResponseHead(AResponse: TRALResponse; AStatusCode: IntegerRAL): RawByteString;
var
  vInt: IntegerRAL;
  vParam: TRALParam;
  vCookies: TStringList;
begin
  { with the reason phrase: nginx copies the line, and HTTP/1.1 wants the
    space after the code even when the phrase is empty }
  Result := RawByteString('Status: ' + IntToStr(AStatusCode) + ' ' +
    string(RALHTTPReason(AStatusCode))) + #13#10;
  if AResponse.ContentType <> '' then
    Result := Result + 'Content-Type: ' + RawByteString(AResponse.ContentType) + #13#10;
  if AResponse.ContentEncoding <> '' then
    Result := Result + 'Content-Encoding: ' + RawByteString(AResponse.ContentEncoding) + #13#10;
  if AResponse.ContentDisposition <> '' then
    Result := Result + 'Content-Disposition: ' + RawByteString(AResponse.ContentDisposition) + #13#10;
  if AResponse.ContentEncription <> '' then
    Result := Result + 'Content-Encription: ' + RawByteString(AResponse.ContentEncription) + #13#10;
  for vInt := 0 to AResponse.Params.Count - 1 do
  begin
    vParam := AResponse.Params.Index[vInt];
    if (vParam.Kind = rpkHEADER) and (vParam.ParamName <> '') then
      Result := Result + RawByteString(RALSafeHeaderText(vParam.ParamName)) + ': ' +
        RawByteString(RALSafeHeaderText(vParam.AsString)) + #13#10;
  end;
  vCookies := TStringList.Create;
  try
    AResponse.GetParamsCookies(vCookies, IncMinute(Now, CookieLife));
    for vInt := 0 to vCookies.Count - 1 do
      Result := Result + 'Set-Cookie: ' + RawByteString(vCookies[vInt]) + #13#10;
  finally
    vCookies.Free;
  end;
  Result := Result + #13#10;
end;

procedure TRALFastCGIServer.SetActive(const AValue: boolean);
var
  vInt: IntegerRAL;
begin
  if AValue = Active then
    Exit;
  inherited;
  if AValue then
  begin
    FPeers.Assign(FAllowedPeers);
    FListener := TRALSocket.Create;
    try
      if IPConfig.IPv4Bind <> '' then
        FListener.Listen(IPConfig.IPv4Bind, Port)
      else
        FListener.Listen('', Port);
    except
      FreeAndNil(FListener);
      inherited SetActive(False);
      raise;
    end;
    FAcceptThread := TRALFastCGIAccept.Create(Self);
  end
  else
  begin
    if FAcceptThread <> nil then
    begin
      FAcceptThread.Terminate;
      FAcceptThread.WaitFor;
      FreeAndNil(FAcceptThread);
    end;
    FreeAndNil(FListener);
    { the open connections end; each frees itself, and leaves the list (under
      the lock) before its channel goes, so closing it here is safe }
    FConnLock.Acquire;
    try
      for vInt := 0 to FConnections.Count - 1 do
      begin
        TRALFastCGIConnection(FConnections[vInt]).Terminate;
        TRALFastCGIConnection(FConnections[vInt]).FChannel.Close;
      end;
    finally
      FConnLock.Release;
    end;
    { until the last one is gone, however long its handler takes: each uses
      the server until it leaves the list, and the server may be freed next.
      Read under the lock, so the one leaving has released it }
    repeat
      FConnLock.Acquire;
      try
        vInt := FConnections.Count;
      finally
        FConnLock.Release;
      end;
      if vInt > 0 then
        Sleep(10);
    until vInt = 0;
  end;
end;

end.
