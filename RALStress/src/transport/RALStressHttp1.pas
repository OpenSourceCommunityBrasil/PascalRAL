{ HTTP/1.1, with and without TLS, on RAL's own network (RALNetPackage):
  each user is one kept-alive connection of a TRALSocketLoop with one
  request in flight; an answer with Connection: close is followed by a new
  connection. The request is built once; the answer is read by
  TStressHttpParser. Errors are told apart: what the server did (refused,
  reset, timeout, status, body) from what this machine ran out of
  (descriptors, ports, memory). }
unit RALStressHttp1;

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes,
  RALTypes, RALSocket, RALSocketLoop, RALTLS,
  RALStressTypes, RALStressLoad, RALStressClock, RALStressHttpParser;

type
  TStressHttp1Load = class;

  TStressHttp1State = (hsConnecting, hsHandshake, hsIdle, hsBusy, hsDone);

  /// One user: a connection with at most one request in flight.
  TStressHttp1Conn = class(TRALSocketLoopConnection)
  private
    FConnectStartUs: Int64;
    FCounted: boolean;
    /// Requests answered on the current socket.
    FServed: Integer;
    FDeadline: Int64RAL;
    FLoad: TStressHttp1Load;
    { RALSocketNow of the pass being served: on FPC it is a real system call
      (no vDSO), too dear once per request }
    FNow: Int64RAL;
    FOutPos: Integer;
    FParser: TStressHttpParser;
    FPhase: Integer;
    FSentUs: Int64;
    FState: TStressHttp1State;
    FTLS: TRALTLSChannel;
    FWorker: TStressWorker;

    /// Connects (again) with a new socket; False when it failed (reported).
    function Connect: boolean;
    /// The connection is open (and TLS done): count it, start a request.
    procedure Connected;
    /// The connection failed or broke: report AKind, close for good.
    procedure Fail(AKind: TStressErrorKind; const AText: string);
    /// Reads what arrived and parses it.
    procedure ReadAnswer;
    /// The answer is whole: count it, go on.
    procedure Answered;
    /// Sends the next request.
    procedure StartRequest;
    /// Frees the channel stack and the socket.
    procedure FreeChannel;
    /// Writes what is left of the request; False when the link broke.
    function WriteRequest: boolean;
  protected
    procedure Closed; override;
  public
    constructor Create(ALoad: TStressHttp1Load);
    destructor Destroy; override;

    function FlushOutput: boolean; override;
    procedure HandleError(AError: Exception); override;
    function HasOutput: boolean; override;
    function PollEvents: Word; override;
    procedure Serve(ANow: Int64RAL); override;
  end;

  TStressHttp1Load = class(TStressLoad)
  private
    FAddress: TRALSocketAddress;
    FBodyLimit: Integer;
    FLoop: TRALSocketLoop;
    FRequest: AnsiString;
    FServerName: string;
    FTLS: TRALTLSContext;
    FHeadRequest: boolean;
    { the configuration the hot path reads, copied once: reading the record
      property copies its strings, an atomic count shared by every thread }
    FCheckBody: boolean;
    FExpected: AnsiString;
    FInsecure: boolean;
    FTimeoutMs: Integer;
  public
    constructor Create(const AConfig: TStressConfig); override;
    destructor Destroy; override;

    procedure Probe; override;
    procedure Start; override;
    procedure AddUsers(ACount: Integer); override;
    procedure Shutdown; override;

    /// The request, as sent.
    property Request: AnsiString read FRequest;
  end;

{ The kind of a socket error ACode: the client's own limits (descriptors,
  ports, memory) or, otherwise, AServerKind }
function StressSocketErrorKind(ACode: Integer; AServerKind: TStressErrorKind): TStressErrorKind;
/// The request of AConfig, as bytes.
function StressBuildRequest(const AConfig: TStressConfig): AnsiString;

implementation

{$IFDEF UNIX}
uses
  dynlibs;
{$ENDIF}

const
  {$IFDEF WINDOWS}
  cEMFILE = 10024;
  cEADDRINUSE = 10048;
  cEADDRNOTAVAIL = 10049;
  cENOBUFS = 10055;
  cENOMEM = 8;
  cENFILE = 10024;
  {$ELSE}
  cEMFILE = 24;
  cENFILE = 23;
  cENOMEM = 12;
  cEADDRINUSE = 98;
  cEADDRNOTAVAIL = 99;
  cENOBUFS = 105;
  {$ENDIF}
  /// Bytes read per call.
  cReadSize = 16384;

function StressSocketErrorKind(ACode: Integer; AServerKind: TStressErrorKind): TStressErrorKind;
begin
  if (ACode = cEMFILE) or (ACode = cENFILE) or (ACode = cENOMEM) or
    (ACode = cEADDRINUSE) or (ACode = cEADDRNOTAVAIL) or (ACode = cENOBUFS) then
    Result := sekClientLimit
  else
    Result := AServerKind;
end;

function StressBuildRequest(const AConfig: TStressConfig): AnsiString;
var
  vHost: string;
  vList: TStringList;
  vInt: Integer;
  vHeaders: string;
begin
  vHost := AConfig.Host;
  if Pos(':', vHost) > 0 then
    vHost := '[' + vHost + ']';
  if not (((AConfig.Protocol = sp11) and (AConfig.Port = 80)) or
    ((AConfig.Protocol = sp11TLS) and (AConfig.Port = 443))) then
    vHost := vHost + ':' + IntToStr(AConfig.Port);
  vHeaders := '';
  vList := TStringList.Create;
  try
    vList.Text := AConfig.Headers;
    for vInt := 0 to vList.Count - 1 do
      if Trim(vList[vInt]) <> '' then
        vHeaders := vHeaders + Trim(vList[vInt]) + #13#10;
  finally
    vList.Free;
  end;
  { only Host, as wrk and h2load send: on a RAL server each header is a param
    to build, and two more headers cost Indy 17% of its throughput (measured).
    Anything else goes in AConfig.Headers }
  Result := AnsiString(UpperCase(AConfig.Method) + ' ' + AConfig.Path + ' HTTP/1.1'#13#10 +
    'Host: ' + vHost + #13#10 + vHeaders + #13#10);
end;

{ TStressHttp1Conn }

constructor TStressHttp1Conn.Create(ALoad: TStressHttp1Load);
begin
  inherited Create;
  FLoad := ALoad;
  FParser := TStressHttpParser.Create;
end;

destructor TStressHttp1Conn.Destroy;
begin
  FreeChannel;
  FParser.Free;
  inherited Destroy;
end;

procedure TStressHttp1Conn.FreeChannel;
begin
  // the channel stack owns the socket
  FreeAndNil(FChannel);
  FTLS := nil;
  FSocket := nil;
end;

function TStressHttp1Conn.Connect: boolean;
begin
  Result := False;
  FreeChannel;
  FConnectStartUs := StressNowUs;
  FServed := 0;
  FSocket := TRALSocket.Create;
  FChannel := TRALSocketChannel.Create(FSocket, True);
  try
    FSocket.ConnectStart(FLoad.FAddress);
  except
    on e: ERALSocketError do
    begin
      Fail(StressSocketErrorKind(e.Code, sekConnect), 'connect: ' + e.Message);
      Exit;
    end;
    on e: Exception do
    begin
      Fail(sekConnect, 'connect: ' + e.Message);
      Exit;
    end;
  end;
  FState := hsConnecting;
  FDeadline := RALSocketNow + FLoad.FTimeoutMs;
  Result := True;
end;

procedure TStressHttp1Conn.Connected;
begin
  if FWorker = nil then
  begin
    if Thread.Context = nil then
      Thread.Context := FLoad.NewWorker(False);
    FWorker := TStressWorker(Thread.Context);
  end;
  FLoad.ConnectDone(FWorker, StressNowUs - FConnectStartUs);
  FState := hsIdle;
  if FLoad.Sending then
    StartRequest;
end;

procedure TStressHttp1Conn.Fail(AKind: TStressErrorKind; const AText: string);
begin
  if FState = hsDone then
    Exit;
  if (FState = hsBusy) and (FWorker <> nil) then
    FLoad.EndRequest(FWorker, FPhase, StressNowUs - FSentUs, AKind, AText)
  else
    FLoad.ReportError(AKind, AText);
  FState := hsDone;
  Close;
end;

procedure TStressHttp1Conn.Closed;
begin
  // closed by the loop (a write that broke, the loop stopping) with a request in flight
  if FState = hsBusy then
  begin
    if FLoad.ShuttingDown then
    begin
      FLoad.EndRequest(FWorker, FPhase, StressNowUs - FSentUs, sekNone, '');
      FState := hsDone;
    end
    else
      Fail(sekClosed, 'connection closed during a request');
  end;
  FState := hsDone;
end;

procedure TStressHttp1Conn.StartRequest;
begin
  FPhase := FLoad.BeginRequest(FWorker);
  FParser.Reset(FLoad.FBodyLimit, FLoad.FHeadRequest);
  FOutPos := 0;
  FState := hsBusy;
  FDeadline := FNow + FLoad.FTimeoutMs;
  FSentUs := StressNowUs;
  if not WriteRequest then
    Fail(sekClosed, 'connection closed while sending');
end;

function TStressHttp1Conn.WriteRequest: boolean;
var
  vRes: Integer;
begin
  Result := True;
  while FOutPos < Length(FLoad.FRequest) do
  begin
    try
      vRes := FChannel.Write(FLoad.FRequest[FOutPos + 1], Length(FLoad.FRequest) - FOutPos);
    except
      Result := False;
      Exit;
    end;
    if vRes <= 0 then
      Break;
    Inc(FOutPos, vRes);
  end;
end;

function TStressHttp1Conn.HasOutput: boolean;
begin
  Result := (FState = hsBusy) and (FOutPos < Length(FLoad.FRequest));
end;

function TStressHttp1Conn.FlushOutput: boolean;
begin
  Result := True;
  if FState = hsDone then
    Exit;
  if HasOutput then
    Result := WriteRequest;
  if Result and (FChannel <> nil) then
    try
      FChannel.Flush;
    except
      Result := False;
    end;
end;

procedure TStressHttp1Conn.HandleError(AError: Exception);
var
  vText: string;
begin
  vText := AError.Message;
  if FState = hsBusy then
    vText := Format('%s (request %d of this connection, %d bytes of answer read, %d ms after sending)',
      [vText, FServed + 1, FParser.Received, (StressNowUs - FSentUs) div 1000]);
  if AError is ERALSocketError then
    Fail(StressSocketErrorKind(ERALSocketError(AError).Code, sekClosed), vText)
  else
    Fail(sekProtocol, vText);
end;

function TStressHttp1Conn.PollEvents: Word;
begin
  case FState of
    hsConnecting: Result := RALPollOut;
    hsHandshake: Result := FChannel.WantedEvents;
    hsIdle: Result := RALPollIn;
    hsBusy:
      begin
        Result := FChannel.WantedEvents;
        if HasOutput then
          Result := Result or RALPollOut;
      end;
  else
    Result := 0;
  end;
end;

procedure TStressHttp1Conn.Answered;
var
  vKind: TStressErrorKind;
  vText: string;
  vClose: boolean;
begin
  vKind := StressStatusKind(FParser.Status);
  vText := '';
  if vKind <> sekNone then
    vText := 'status ' + IntToStr(FParser.Status)
  else if FLoad.FCheckBody and not FParser.BodyIs(FLoad.FExpected) then
  begin
    vKind := sekBody;
    vText := 'unexpected body: ' + Copy(string(FParser.Body), 1, 40);
  end;
  vClose := FParser.CloseAfter;
  FLoad.EndRequest(FWorker, FPhase, StressNowUs - FSentUs, vKind, vText);
  Inc(FServed);
  { a user is ready at its first answer, not at the connect: the client side
    of a connect completes while the server may not have accepted it yet (a
    full accept queue drops the last ACK and the request waits for TCP
    retransmissions), so opening the next batch would only pile up more }
  if not FCounted then
  begin
    FCounted := True;
    FLoad.UserReady;
  end;
  FState := hsIdle;
  if vClose then
  begin
    // Connection: close: the user goes on over a new connection
    if not Connect then
      Exit;
    Exit;
  end;
  if FLoad.Sending then
    StartRequest;
end;

procedure TStressHttp1Conn.ReadAnswer;
var
  vBuffer: array[0..cReadSize - 1] of AnsiChar;
  vRes: Integer;
begin
  while FState = hsBusy do
  begin
    vRes := FChannel.Read(vBuffer, cReadSize);
    if vRes = RALSocketWouldBlock then
      Exit;
    if vRes = 0 then
    begin
      if FParser.FeedClose then
        Answered
      else
        Fail(sekClosed, Format('connection closed by the server during a request ' +
          '(request %d of this connection, %d bytes of answer read, %d ms after sending)',
          [FServed + 1, FParser.Received, (StressNowUs - FSentUs) div 1000]));
      Exit;
    end;
    FParser.Feed(@vBuffer[0], vRes);
    if FParser.Failed then
    begin
      Fail(sekProtocol, FParser.Error);
      Exit;
    end;
    if FParser.Done then
    begin
      // the next request went out: its answer comes with a later poll
      Answered;
      Exit;
    end;
    { a short read emptied the socket: asking again would only give EAGAIN
      (one system call per request for nothing); TLS may still hold bytes }
    if (vRes < cReadSize) and not FChannel.HasBuffered then
      Exit;
  end;
end;

procedure TStressHttp1Conn.Serve(ANow: Int64RAL);
var
  vError: Integer;
begin
  FNow := ANow;
  case FState of
    hsConnecting:
      begin
        vError := FSocket.PendingError;
        if (vError <> 0) or ((Returned and (RALPollErr or RALPollHup)) <> 0) then
        begin
          if vError = 0 then
            Fail(sekConnect, 'connection refused')
          else
            Fail(StressSocketErrorKind(vError, sekConnect), 'connect: ' +
              RALSocketErrorText(vError));
          Exit;
        end;
        if (Returned and RALPollOut) <> 0 then
        begin
          if FLoad.FTLS <> nil then
          begin
            FTLS := TRALTLSChannel.Create(FChannel, FLoad.FTLS, True);
            FChannel := FTLS;
            FTLS.BeginHandshake(FLoad.FServerName);
            FState := hsHandshake;
          end
          else
          begin
            Connected;
            Exit;
          end;
        end
        else
        begin
          if ANow >= FDeadline then
            Fail(sekTimeout, 'connect timeout');
          Exit;
        end;
      end;
    hsIdle:
      begin
        if (Returned and (RALPollIn or RALPollErr or RALPollHup)) <> 0 then
        begin
          // a server that closes a kept-alive connection between requests
          if not Connect then
            Exit;
        end
        else if FLoad.Sending then
          StartRequest;
        Exit;
      end;
    hsBusy:
      begin
        if ((Returned and (RALPollIn or RALPollErr or RALPollHup)) <> 0) or
          FChannel.HasBuffered then
          ReadAnswer;
        if (FState = hsBusy) and (ANow >= FDeadline) then
          Fail(sekTimeout, Format('no answer in %d ms', [FLoad.FTimeoutMs]));
        Exit;
      end;
    hsDone:
      Exit;
  end;
  // the TLS handshake (hsConnecting falls here once connected)
  if FState = hsHandshake then
  begin
    try
      if not FTLS.HandshakeStep then
      begin
        if ANow >= FDeadline then
          Fail(sekTimeout, 'TLS handshake timeout');
        Exit;
      end;
    except
      on e: Exception do
      begin
        Fail(sekProtocol, 'TLS handshake: ' + e.Message);
        Exit;
      end;
    end;
    if not FLoad.FInsecure and not FTLS.PeerCertificate.Trusted then
    begin
      Fail(sekProtocol, 'certificate not trusted: ' + FTLS.PeerCertificate.Error);
      Exit;
    end;
    Connected;
  end;
end;

{ TStressHttp1Load }

constructor TStressHttp1Load.Create(const AConfig: TStressConfig);
begin
  inherited Create(AConfig);
  FRequest := StressBuildRequest(AConfig);
  FHeadRequest := SameText(AConfig.Method, 'HEAD');
  FCheckBody := AConfig.CheckBody;
  FExpected := AnsiString(AConfig.ExpectedBody);
  FInsecure := AConfig.Insecure;
  FTimeoutMs := AConfig.TimeoutMs;
  if AConfig.CheckBody then
    FBodyLimit := Length(AnsiString(AConfig.ExpectedBody)) + 1
  else
    FBodyLimit := 0;
  FServerName := AConfig.ServerName;
  if FServerName = '' then
    FServerName := AConfig.Host;
end;

destructor TStressHttp1Load.Destroy;
begin
  Shutdown;
  FreeAndNil(FTLS);
  inherited Destroy;
end;

procedure TStressHttp1Load.Probe;
var
  vSocket: TRALSocket;
  vChannel: TRALChannel;
  vTLS: TRALTLSChannel;
  vParser: TStressHttpParser;
  vBuffer: array[0..cReadSize - 1] of AnsiChar;
  vRes: Integer;
  vDeadline: Int64RAL;
  vTLSInfo: string;
begin
  if not RALResolve(Config.Host, Config.Port, mifAny, FAddress) then
    raise EStressConfig.CreateFmt('cannot resolve %s', [Config.Host]);
  if Config.Protocol = sp11TLS then
  begin
    if not RALTLSAvailable then
      raise EStressConfig.Create('OpenSSL not found: ' + RALTLSLibraryInfo);
    FLibraries := RALTLSLibraryInfo;
    if FTLS = nil then
    begin
      FTLS := TRALTLSContext.Create(mtrClient);
      if not Config.Insecure then
        FTLS.LoadSystemCAs;
    end;
  end
  else
    FLibraries := 'none (RAL sockets)';
  vSocket := TRALSocket.Create;
  vChannel := TRALSocketChannel.Create(vSocket, True);
  vParser := TStressHttpParser.Create;
  try
    try
      vSocket.Connect(RALAddressText(FAddress), Config.Port, Config.TimeoutMs);
    except
      on e: Exception do
        raise EStressConfig.CreateFmt('probe: cannot connect to %s:%d: %s',
          [Config.Host, Config.Port, e.Message]);
    end;
    vTLSInfo := '';
    if FTLS <> nil then
    begin
      vTLS := TRALTLSChannel.Create(vChannel, FTLS, True);
      vChannel := vTLS;
      try
        vTLS.Handshake(FServerName, Config.TimeoutMs);
      except
        on e: Exception do
          raise EStressConfig.Create('probe: TLS handshake failed: ' + e.Message);
      end;
      if not Config.Insecure and not vTLS.PeerCertificate.Trusted then
        raise EStressConfig.Create('probe: certificate not trusted (' +
          vTLS.PeerCertificate.Error + '); use --insecure for a self-signed one');
      vTLSInfo := ' over ' + vTLS.VersionName;
      if vTLS.SelectedALPN <> '' then
        vTLSInfo := vTLSInfo + ', ALPN ' + vTLS.SelectedALPN;
    end;
    vParser.KeepHeaders := True;
    vParser.Reset(FBodyLimit, FHeadRequest);
    vChannel.WriteAll(FRequest[1], Length(FRequest), Config.TimeoutMs);
    vDeadline := RALSocketNow + Config.TimeoutMs;
    repeat
      vRes := vChannel.ReadWait(vBuffer, cReadSize, vDeadline - RALSocketNow);
      if vRes = RALSocketWouldBlock then
        raise EStressConfig.CreateFmt('probe: no answer in %d ms', [Config.TimeoutMs]);
      if vRes = 0 then
      begin
        if not vParser.FeedClose then
          raise EStressConfig.Create('probe: the server closed the connection without answering');
        Break;
      end;
      vParser.Feed(@vBuffer[0], vRes);
      if vParser.Failed then
        raise EStressConfig.Create('probe: ' + vParser.Error);
    until vParser.Done;
    FServerHeader := vParser.Server;
    FNegotiated := vParser.Version + vTLSInfo;
    if StressStatusKind(vParser.Status) <> sekNone then
      raise EStressConfig.CreateFmt('probe: %s answered status %d',
        [StressTargetURL(Config), vParser.Status]);
    if Config.CheckBody and (vParser.Body <> AnsiString(Config.ExpectedBody)) then
      raise EStressConfig.CreateFmt('probe: the body is not "%s": "%s"',
        [Config.ExpectedBody, Copy(string(vParser.Body), 1, 60)]);
  finally
    vParser.Free;
    vChannel.Free;
  end;
end;

procedure TStressHttp1Load.Start;
var
  vThreads: Integer;
begin
  vThreads := Config.Threads;
  if vThreads <= 0 then
    vThreads := StressCPUCount;
  FLoop := TRALSocketLoop.Create;
  // a pass waits at most this long: the timeouts are checked once per pass
  FLoop.PollSlice := 50;
  FLoop.StartThreads(vThreads);
end;

procedure TStressHttp1Load.AddUsers(ACount: Integer);
const
  { connections opened at once: a burst of thousands overflows the accept
    queue of the server (nginx listens with 511) and comes back as resets
    that a ramp of +100 never causes }
  cBatch = 256;
var
  vInt, vErrors: Integer;
  vConn: TStressHttp1Conn;
  vEnd: Int64;
begin
  vErrors := ServerErrors + ClientErrors;
  for vInt := 1 to ACount do
  begin
    if (vInt > 1) and ((vInt - 1) mod cBatch = 0) then
    begin
      // the batch before connects first (outside the clock anyway)
      vEnd := StressNowUs + Int64(FTimeoutMs) * 1000;
      while (ReadyUsers < Users) and (ServerErrors + ClientErrors = vErrors) and
        (StressNowUs < vEnd) do
        Sleep(1);
      if ServerErrors + ClientErrors <> vErrors then
        Exit;
    end;
    vConn := TStressHttp1Conn.Create(Self);
    if not vConn.Connect then
    begin
      // reported by Fail: the descriptors or the server ran out
      vConn.Free;
      Exit;
    end;
    AddUserCount(1);
    FLoop.Adopt(vConn);
  end;
end;

procedure TStressHttp1Load.Shutdown;
begin
  inherited Shutdown;
  if FLoop <> nil then
  begin
    // the threads free the connections and their workers
    FLoop.StopThreads;
    ForgetWorkers;
    FreeAndNil(FLoop);
  end;
end;

{$IFDEF UNIX}
initialization
  { glibc loads libgcc_s when a thread exits (pthread_exit unwinds): with every
    descriptor taken by connections (EMFILE, the client limit) that load fails
    and the process aborts. Loaded once here, while descriptors are free }
  LoadLibrary('libgcc_s.so.1');
{$ENDIF}

end.
