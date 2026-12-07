{ The QUIC of RAL (ALPN "ralq1") on msquic, the transport of the protocol
  ralquic: one request frame per bidirectional stream, built by hand (the
  format is in RALQuicFrame), the answer read until the stream ends. Only RAL
  servers speak it.

  Users are streams: K connections each keep up to M streams in flight, one
  user per stream, a closed loop: the callback of the stream that ended
  starts the next one, so nothing waits and no thread is created here (msquic
  runs the callbacks on its own threads). Each connection owns a worker of
  statistics, used under the connection's lock (the callbacks of one
  connection run on one thread of msquic, the controller only adds users).
  A monitor thread aborts the streams that outlive the timeout. }
unit RALStressQuic;

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, SyncObjs,
  MsQuic,
  RALStressTypes, RALStressLoad, RALStressClock;

type
  TStressQuicLoad = class;
  TStressQuicConn = class;

  /// One request in flight.
  TStressQuicStream = class
  public
    Conn: TStressQuicConn;
    Handle: HQUIC;
    Phase: Integer;
    SentUs: Int64;
    DeadlineUs: Int64;
    Received: AnsiString;
    ReceivedLen: Integer;
    Failed: boolean;
    TimedOut: boolean;
    /// The probe waits on it.
    Done: TEvent;
  end;

  /// One connection and its streams.
  TStressQuicConn = class
  public
    Load: TStressQuicLoad;
    Handle: HQUIC;
    Lock: TCriticalSection;
    Worker: TStressWorker;
    ConnectStartUs: Int64;
    Connected: boolean;
    Dead: boolean;
    Closed: boolean;
    /// Streams this connection should keep in flight (atomic).
    Slots: Integer;
    Active: Integer;
    ReadyCount: Integer;
    Streams: TList;
    Status: QUIC_STATUS;
    ConnectedEvent: TEvent;
    constructor Create(ALoad: TStressQuicLoad);
    destructor Destroy; override;
  end;

  TStressQuicLoad = class(TStressLoad)
  private
    FConns: TList;
    FConfiguration: HQUIC;
    FRegistration: HQUIC;
    FFrame: TBytes;
    FFrameBuffer: QUIC_BUFFER;
    FExpected: AnsiString;
    FCheckBody: boolean;
    FPerConn: Integer;
    FTimeoutMs: Integer;
    FMonitor: TThread;
    FLock: TCriticalSection;
    FProbeOnly: boolean;

    procedure OpenApi;
    function OpenConnection: TStressQuicConn;
    procedure StartStream(AConn: TStressQuicConn);
    procedure EndStream(AStream: TStressQuicStream);
    procedure FailConn(AConn: TStressQuicConn; AKind: TStressErrorKind; const AText: string);
    procedure BuildFrame;
  public
    constructor Create(const AConfig: TStressConfig); override;
    destructor Destroy; override;
    procedure Probe; override;
    procedure Start; override;
    procedure AddUsers(ACount: Integer); override;
    procedure Shutdown; override;
  end;

implementation

const
  cAlpn = 'ralq1';
  cMaxFrame = 1 shl 20;

type
  TStressQuicMonitor = class(TThread)
  private
    FLoad: TStressQuicLoad;
  protected
    procedure Execute; override;
  public
    constructor Create(ALoad: TStressQuicLoad);
  end;

function ConnCallback(Connection: HQUIC; Context: Pointer;
  Event: PQUIC_CONNECTION_EVENT): QUIC_STATUS; cdecl; forward;
function StreamCallback(Stream: HQUIC; Context: Pointer;
  Event: PQUIC_STREAM_EVENT): QUIC_STATUS; cdecl; forward;

const
  cMethods: array[0..9] of string = ('ALL', 'GET', 'POST', 'PUT', 'PATCH', 'DELETE',
    'OPTIONS', 'HEAD', 'TRACE', 'QUERY');

{ TStressQuicConn }

constructor TStressQuicConn.Create(ALoad: TStressQuicLoad);
begin
  inherited Create;
  Load := ALoad;
  Lock := TCriticalSection.Create;
  Streams := TList.Create;
  ConnectedEvent := TEvent.Create(nil, True, False, '');
  Worker := ALoad.NewWorker(True);
end;

destructor TStressQuicConn.Destroy;
begin
  ConnectedEvent.Free;
  Streams.Free;
  Lock.Free;
  inherited Destroy;
end;

{ TStressQuicMonitor }

constructor TStressQuicMonitor.Create(ALoad: TStressQuicLoad);
begin
  FLoad := ALoad;
  inherited Create(False);
end;

procedure TStressQuicMonitor.Execute;
var
  vInt, vIdx: Integer;
  vConn: TStressQuicConn;
  vStream: TStressQuicStream;
  vNow: Int64;
begin
  while not Terminated do
  begin
    Sleep(100);
    vNow := StressNowUs;
    FLoad.FLock.Enter;
    try
      for vInt := 0 to FLoad.FConns.Count - 1 do
      begin
        vConn := TStressQuicConn(FLoad.FConns[vInt]);
        vConn.Lock.Enter;
        try
          for vIdx := 0 to vConn.Streams.Count - 1 do
          begin
            vStream := TStressQuicStream(vConn.Streams[vIdx]);
            if (not vStream.TimedOut) and (vNow >= vStream.DeadlineUs) then
            begin
              vStream.TimedOut := True;
              MsQuicApi^.StreamShutdown(vStream.Handle,
                QUIC_STREAM_SHUTDOWN_FLAG_ABORT, 0);
            end;
          end;
        finally
          vConn.Lock.Leave;
        end;
      end;
    finally
      FLoad.FLock.Leave;
    end;
  end;
end;

{ callbacks }

function ConnCallback(Connection: HQUIC; Context: Pointer;
  Event: PQUIC_CONNECTION_EVENT): QUIC_STATUS; cdecl;
var
  vConn: TStressQuicConn;
  vInt, vSlots: Integer;
begin
  Result := QUIC_STATUS_SUCCESS;
  vConn := TStressQuicConn(Context);
  try
    case Event^.EventType of
      QUIC_CONNECTION_EVENT_CONNECTED:
        begin
          vConn.Connected := True;
          vConn.Load.ConnectDone(vConn.Worker, StressNowUs - vConn.ConnectStartUs);
          vConn.ConnectedEvent.SetEvent;
          if not vConn.Load.FProbeOnly then
          begin
            vSlots := InterlockedExchangeAdd(vConn.Slots, 0);
            for vInt := 1 to vSlots do
              vConn.Load.StartStream(vConn);
          end;
        end;
      QUIC_CONNECTION_EVENT_SHUTDOWN_INITIATED_BY_TRANSPORT:
        begin
          vConn.Status := PQuicShutdownByTransportData(@Event^.Data[0])^.Status;
          vConn.Dead := True;
        end;
      QUIC_CONNECTION_EVENT_SHUTDOWN_INITIATED_BY_PEER:
        vConn.Dead := True;
      QUIC_CONNECTION_EVENT_SHUTDOWN_COMPLETE:
        begin
          vConn.Dead := True;
          if (not vConn.Connected) and (not vConn.Load.ShuttingDown) then
            vConn.Load.ReportError(sekConnect, 'connect: ' + QuicStatusToStr(vConn.Status));
          vConn.ConnectedEvent.SetEvent;
          vConn.Lock.Enter;
          try
            vConn.Closed := True;
          finally
            vConn.Lock.Leave;
          end;
        end;
    end;
  except
    Result := QUIC_STATUS_INTERNAL_ERROR;
  end;
end;

function StreamCallback(Stream: HQUIC; Context: Pointer;
  Event: PQUIC_STREAM_EVENT): QUIC_STATUS; cdecl;
var
  vCtx: TStressQuicStream;
  vRecv: PQuicReceiveData;
  vInt: Cardinal;
  vLen: Integer;
begin
  Result := QUIC_STATUS_SUCCESS;
  vCtx := TStressQuicStream(Context);
  try
    case Event^.EventType of
      QUIC_STREAM_EVENT_RECEIVE:
        begin
          vRecv := PQuicReceiveData(@Event^.Data[0]);
          if vRecv^.BufferCount > 0 then
            for vInt := 0 to vRecv^.BufferCount - 1 do
            begin
              vLen := vRecv^.Buffers^[vInt].Length;
              if (vLen > 0) and (vCtx.ReceivedLen + vLen <= cMaxFrame) then
              begin
                if Length(vCtx.Received) < vCtx.ReceivedLen + vLen then
                  SetLength(vCtx.Received, (vCtx.ReceivedLen + vLen) * 2);
                Move(vRecv^.Buffers^[vInt].Buffer^, vCtx.Received[vCtx.ReceivedLen + 1], vLen);
                Inc(vCtx.ReceivedLen, vLen);
              end;
            end;
        end;
      QUIC_STREAM_EVENT_PEER_SEND_ABORTED,
      QUIC_STREAM_EVENT_PEER_RECEIVE_ABORTED:
        vCtx.Failed := True;
      QUIC_STREAM_EVENT_SHUTDOWN_COMPLETE:
        begin
          MsQuicApi^.StreamClose(Stream);
          vCtx.Handle := nil;
          vCtx.Conn.Load.EndStream(vCtx);
        end;
    end;
  except
    Result := QUIC_STATUS_INTERNAL_ERROR;
  end;
end;

{ TStressQuicLoad }

constructor TStressQuicLoad.Create(const AConfig: TStressConfig);
begin
  inherited Create(AConfig);
  FConns := TList.Create;
  FLock := TCriticalSection.Create;
  FTimeoutMs := AConfig.TimeoutMs;
  FCheckBody := AConfig.CheckBody;
  FExpected := AnsiString(AConfig.ExpectedBody);
end;

destructor TStressQuicLoad.Destroy;
begin
  Shutdown;
  FConns.Free;
  FLock.Free;
  inherited Destroy;
end;

procedure TStressQuicLoad.BuildFrame;
var
  vRoute: AnsiString;
  vHeaders: TStringList;
  vNames, vValues: array of AnsiString;
  vInt, vPos, vMethod, vSize: Integer;
  vDest: PByte;

  procedure PutBlock(const AText: AnsiString);
  var
    vLen: Cardinal;
  begin
    vLen := Length(AText);
    Move(vLen, vDest^, 4);
    Inc(vDest, 4);
    if vLen > 0 then
    begin
      Move(AText[1], vDest^, vLen);
      Inc(vDest, vLen);
    end;
  end;

begin
  vMethod := 1;
  for vInt := 0 to High(cMethods) do
    if SameText(cMethods[vInt], Config.Method) then
      vMethod := vInt;
  vRoute := AnsiString(Config.Path);
  if vRoute = '' then
    vRoute := '/';
  vHeaders := TStringList.Create;
  try
    vHeaders.Text := Config.Headers;
    for vInt := 0 to vHeaders.Count - 1 do
    begin
      vPos := Pos(':', vHeaders[vInt]);
      if vPos > 1 then
      begin
        SetLength(vNames, Length(vNames) + 1);
        SetLength(vValues, Length(vValues) + 1);
        vNames[High(vNames)] := AnsiString(Trim(Copy(vHeaders[vInt], 1, vPos - 1)));
        vValues[High(vValues)] := AnsiString(Trim(Copy(vHeaders[vInt], vPos + 1, MaxInt)));
      end;
    end;
  finally
    vHeaders.Free;
  end;
  vSize := 1 + 4 + Length(vRoute) + 4 + 4;
  for vInt := 0 to High(vNames) do
    Inc(vSize, 8 + Length(vNames[vInt]) + Length(vValues[vInt]));
  SetLength(FFrame, vSize);
  vDest := PByte(FFrame);
  vDest^ := vMethod;
  Inc(vDest);
  PutBlock(vRoute);
  PCardinal(vDest)^ := Length(vNames);
  Inc(vDest, 4);
  for vInt := 0 to High(vNames) do
  begin
    PutBlock(vNames[vInt]);
    PutBlock(vValues[vInt]);
  end;
  PCardinal(vDest)^ := 0; // no body
  FFrameBuffer.Length := Length(FFrame);
  FFrameBuffer.Buffer := PByte(FFrame);
end;

procedure TStressQuicLoad.OpenApi;
var
  vRegCfg: QUIC_REGISTRATION_CONFIG;
  vSettings: QUIC_SETTINGS;
  vAlpn: QUIC_BUFFER;
  vCred: QUIC_CREDENTIAL_CONFIG;
  vStatus: QUIC_STATUS;
  vAppName: AnsiString;
begin
  if FRegistration <> nil then
    Exit;
  if not MsQuicIsLoaded then
    if QUIC_FAILED(MsQuicLoad(GetEnvironmentVariable('RALSTRESS_MSQUIC'))) then
      raise EStressConfig.Create('msquic not found: ' + MsQuicLoadError +
        ' (set RALSTRESS_MSQUIC to the library)');
  FLibraries := 'msquic ' + MsQuicVersionStr;
  FillChar(vRegCfg, SizeOf(vRegCfg), 0);
  vAppName := 'ralstress';
  vRegCfg.AppName := PAnsiChar(vAppName);
  vRegCfg.ExecutionProfile := QUIC_EXECUTION_PROFILE_LOW_LATENCY;
  vStatus := MsQuicApi^.RegistrationOpen(@vRegCfg, FRegistration);
  if QUIC_FAILED(vStatus) then
    raise EStressConfig.Create('RegistrationOpen: ' + QuicStatusToStr(vStatus));
  FillChar(vSettings, SizeOf(vSettings), 0);
  vSettings.IdleTimeoutMs := 120000;
  vSettings.HandshakeIdleTimeoutMs := FTimeoutMs;
  vSettings.IsSetFlags := QUIC_SETTING_IdleTimeoutMs or QUIC_SETTING_HandshakeIdleTimeoutMs;
  QuicSetAlpn(vAlpn, cAlpn);
  vStatus := MsQuicApi^.ConfigurationOpen(FRegistration, @vAlpn, 1, @vSettings,
    SizeOf(vSettings), nil, FConfiguration);
  if QUIC_FAILED(vStatus) then
    raise EStressConfig.Create('ConfigurationOpen: ' + QuicStatusToStr(vStatus));
  FillChar(vCred, SizeOf(vCred), 0);
  vCred.CredType := QUIC_CREDENTIAL_TYPE_NONE;
  vCred.Flags := QUIC_CREDENTIAL_FLAG_CLIENT;
  if Config.Insecure then
    vCred.Flags := vCred.Flags or QUIC_CREDENTIAL_FLAG_NO_CERTIFICATE_VALIDATION
  {$IFNDEF MSWINDOWS}
  else
    vCred.Flags := vCred.Flags or QUIC_CREDENTIAL_FLAG_USE_TLS_BUILTIN_CERTIFICATE_VALIDATION
  {$ENDIF};
  vStatus := MsQuicApi^.ConfigurationLoadCredential(FConfiguration, @vCred);
  if QUIC_FAILED(vStatus) then
    raise EStressConfig.Create('ConfigurationLoadCredential: ' + QuicStatusToStr(vStatus));
  BuildFrame;
end;

function TStressQuicLoad.OpenConnection: TStressQuicConn;
var
  vHost: AnsiString;
  vName: string;
  vStatus: QUIC_STATUS;
begin
  Result := TStressQuicConn.Create(Self);
  Result.ConnectStartUs := StressNowUs;
  FLock.Enter;
  try
    FConns.Add(Result);
  finally
    FLock.Leave;
  end;
  vStatus := MsQuicApi^.ConnectionOpen(FRegistration, ConnCallback, Result, Result.Handle);
  if QUIC_FAILED(vStatus) then
  begin
    Result.Dead := True;
    Result.Closed := True;
    ReportError(sekClientLimit, 'ConnectionOpen: ' + QuicStatusToStr(vStatus));
    Exit;
  end;
  vName := Config.ServerName;
  if vName = '' then
    vName := Config.Host;
  vHost := AnsiString(vName);
  vStatus := MsQuicApi^.ConnectionStart(Result.Handle, FConfiguration,
    QUIC_ADDRESS_FAMILY_UNSPEC, PAnsiChar(vHost), Word(Config.Port));
  if QUIC_FAILED(vStatus) then
  begin
    Result.Dead := True;
    ReportError(sekConnect, 'ConnectionStart: ' + QuicStatusToStr(vStatus));
  end;
end;

procedure TStressQuicLoad.StartStream(AConn: TStressQuicConn);
var
  vStream: TStressQuicStream;
  vStatus: QUIC_STATUS;
begin
  if (not Sending) or AConn.Dead then
    Exit;
  vStream := TStressQuicStream.Create;
  vStream.Conn := AConn;
  SetLength(vStream.Received, 256);
  AConn.Lock.Enter;
  try
    vStream.Phase := BeginRequest(AConn.Worker);
    vStream.SentUs := StressNowUs;
    vStream.DeadlineUs := vStream.SentUs + Int64(FTimeoutMs) * 1000;
    AConn.Streams.Add(vStream);
    Inc(AConn.Active);
  finally
    AConn.Lock.Leave;
  end;
  vStatus := MsQuicApi^.StreamOpen(AConn.Handle, QUIC_STREAM_OPEN_FLAG_NONE,
    StreamCallback, vStream, vStream.Handle);
  if QUIC_FAILED(vStatus) then
  begin
    vStream.Failed := True;
    EndStream(vStream);
    Exit;
  end;
  vStatus := MsQuicApi^.StreamStart(vStream.Handle,
    QUIC_STREAM_START_FLAG_SHUTDOWN_ON_FAIL);
  if QUIC_FAILED(vStatus) then
  begin
    vStream.Failed := True; // the shutdown event ends it
    Exit;
  end;
  vStatus := MsQuicApi^.StreamSend(vStream.Handle, @FFrameBuffer, 1, QUIC_SEND_FLAG_FIN, nil);
  if QUIC_FAILED(vStatus) then
  begin
    vStream.Failed := True;
    MsQuicApi^.StreamShutdown(vStream.Handle, QUIC_STREAM_SHUTDOWN_FLAG_ABORT, 0);
  end;
end;

procedure TStressQuicLoad.EndStream(AStream: TStressQuicStream);
var
  vConn: TStressQuicConn;
  vKind: TStressErrorKind;
  vText: string;
  vStatus: Word;
  vPos: Integer;
  vLen: Cardinal;
  vBody: AnsiString;
  vCount, vInt: Cardinal;
  vReady: boolean;

  function Block(var AOut: AnsiString): boolean;
  begin
    Result := False;
    AOut := '';
    if vPos + 4 > AStream.ReceivedLen then
      Exit;
    Move(AStream.Received[vPos + 1], vLen, 4);
    Inc(vPos, 4);
    if vPos + Integer(vLen) > AStream.ReceivedLen then
      Exit;
    SetLength(AOut, vLen);
    if vLen > 0 then
      Move(AStream.Received[vPos + 1], AOut[1], vLen);
    Inc(vPos, vLen);
    Result := True;
  end;

var
  vTmp: AnsiString;
begin
  vConn := AStream.Conn;
  vKind := sekNone;
  vText := '';
  if AStream.TimedOut then
  begin
    vKind := sekTimeout;
    vText := Format('no answer in %d ms', [FTimeoutMs]);
  end
  else if AStream.Failed or (AStream.ReceivedLen < 2) then
  begin
    vKind := sekClosed;
    vText := 'stream aborted or closed without an answer';
  end
  else
  begin
    Move(AStream.Received[1], vStatus, 2);
    vPos := 2;
    vBody := '';
    if not (Block(vTmp) and (vPos + 4 <= AStream.ReceivedLen)) then
    begin
      vKind := sekProtocol;
      vText := 'malformed answer frame';
    end
    else
    begin
      Move(AStream.Received[vPos + 1], vCount, 4);
      Inc(vPos, 4);
      vInt := 0;
      while (vInt < vCount) and (vKind = sekNone) do
      begin
        if not (Block(vTmp) and Block(vTmp)) then
        begin
          vKind := sekProtocol;
          vText := 'malformed answer frame';
        end;
        Inc(vInt);
      end;
      if (vKind = sekNone) and not Block(vBody) then
      begin
        vKind := sekProtocol;
        vText := 'malformed answer frame';
      end;
    end;
    if vKind = sekNone then
    begin
      vKind := StressStatusKind(vStatus);
      if vKind <> sekNone then
        vText := Format('status %d', [vStatus])
      else if FCheckBody and (vBody <> FExpected) then
      begin
        vKind := sekBody;
        vText := 'the body is not the expected one';
      end;
    end;
  end;
  vConn.Lock.Enter;
  try
    EndRequest(vConn.Worker, AStream.Phase, StressNowUs - AStream.SentUs, vKind, vText);
    vConn.Streams.Remove(AStream);
    Dec(vConn.Active);
    vReady := (vKind = sekNone) and (vConn.ReadyCount < InterlockedExchangeAdd(vConn.Slots, 0));
    if vReady then
      Inc(vConn.ReadyCount);
  finally
    vConn.Lock.Leave;
  end;
  if vReady then
    UserReady;
  if AStream.Done <> nil then
    AStream.Done.SetEvent;
  if (not FProbeOnly) and not vConn.Dead then
    StartStream(vConn);
  if not FProbeOnly then
    AStream.Free;
end;

procedure TStressQuicLoad.FailConn(AConn: TStressQuicConn; AKind: TStressErrorKind;
  const AText: string);
begin
  ReportError(AKind, AText);
end;

procedure TStressQuicLoad.Probe;
var
  vConn: TStressQuicConn;
  vStream: TStressQuicStream;
  vStatus: QUIC_STATUS;
  vWait: Integer;
  vCode: Word;
begin
  OpenApi;
  FProbeOnly := True;
  vConn := OpenConnection;
  if vConn.Dead and not vConn.Connected then
    raise EStressConfig.Create('probe: ' + QuicStatusToStr(vConn.Status));
  vWait := FTimeoutMs + 1000;
  if vConn.ConnectedEvent.WaitFor(vWait) <> wrSignaled then
    raise EStressConfig.CreateFmt('probe: no handshake in %d ms', [FTimeoutMs]);
  if not vConn.Connected then
    raise EStressConfig.Create('probe: cannot connect to ' + Config.Host + ':' +
      IntToStr(Config.Port) + ': ' + QuicStatusToStr(vConn.Status));
  vStream := TStressQuicStream.Create;
  vStream.Conn := vConn;
  vStream.Done := TEvent.Create(nil, True, False, '');
  SetLength(vStream.Received, 256);
  vStream.SentUs := StressNowUs;
  vStream.DeadlineUs := vStream.SentUs + Int64(FTimeoutMs) * 1000;
  vStream.Phase := BeginRequest(vConn.Worker);
  vConn.Streams.Add(vStream);
  Inc(vConn.Active);
  vStatus := MsQuicApi^.StreamOpen(vConn.Handle, QUIC_STREAM_OPEN_FLAG_NONE,
    StreamCallback, vStream, vStream.Handle);
  if QUIC_SUCCEEDED(vStatus) then
    vStatus := MsQuicApi^.StreamStart(vStream.Handle, QUIC_STREAM_START_FLAG_SHUTDOWN_ON_FAIL);
  if QUIC_SUCCEEDED(vStatus) then
    vStatus := MsQuicApi^.StreamSend(vStream.Handle, @FFrameBuffer, 1, QUIC_SEND_FLAG_FIN, nil);
  if QUIC_FAILED(vStatus) then
    raise EStressConfig.Create('probe: ' + QuicStatusToStr(vStatus));
  if vStream.Done.WaitFor(FTimeoutMs) <> wrSignaled then
    raise EStressConfig.CreateFmt('probe: no answer in %d ms', [FTimeoutMs]);
  if vStream.ReceivedLen < 2 then
    raise EStressConfig.Create('probe: the server closed the stream without an answer ' +
      '(does it speak the RAL QUIC, ALPN ralq1?)');
  Move(vStream.Received[1], vCode, 2);
  if StressStatusKind(vCode) <> sekNone then
    raise EStressConfig.CreateFmt('probe: %s answered status %d',
      [StressTargetURL(Config), vCode]);
  if FCheckBody then
  begin
    // the body is the last block of the frame
    if Pos(FExpected, vStream.Received) = 0 then
      raise EStressConfig.CreateFmt('probe: the body is not "%s"', [string(FExpected)]);
  end;
  FPerConn := Config.Streams;
  if FPerConn <= 0 then
    FPerConn := 100;
  FNegotiated := Format('RAL QUIC (ALPN %s), %d streams per connection', [cAlpn, FPerConn]);
  // the probe's connection and stream are left to Shutdown's cleaning
  vStream.Done.Free;
  vStream.Done := nil;
  vStream.Free;
  FProbeOnly := False;
  // the probe connection is dropped: the load opens its own
  vConn.Slots := 0;
  FLock.Enter;
  try
    FConns.Remove(vConn);
  finally
    FLock.Leave;
  end;
  MsQuicApi^.ConnectionShutdown(vConn.Handle, QUIC_CONNECTION_SHUTDOWN_FLAG_SILENT, 0);
  Sleep(50);
  MsQuicApi^.ConnectionClose(vConn.Handle);
  vConn.Free;
end;

procedure TStressQuicLoad.Start;
begin
  FMonitor := TStressQuicMonitor.Create(Self);
end;

procedure TStressQuicLoad.AddUsers(ACount: Integer);
var
  vInt, vRoom, vTake: Integer;
  vConn: TStressQuicConn;
begin
  FLock.Enter;
  try
    for vInt := 0 to FConns.Count - 1 do
    begin
      if ACount <= 0 then
        Break;
      vConn := TStressQuicConn(FConns[vInt]);
      if vConn.Dead then
        Continue;
      vRoom := FPerConn - InterlockedExchangeAdd(vConn.Slots, 0);
      if vRoom <= 0 then
        Continue;
      vTake := vRoom;
      if vTake > ACount then
        vTake := ACount;
      InterlockedExchangeAdd(vConn.Slots, vTake);
      AddUserCount(vTake);
      Dec(ACount, vTake);
      if vConn.Connected then
        while vTake > 0 do
        begin
          StartStream(vConn);
          Dec(vTake);
        end;
    end;
  finally
    FLock.Leave;
  end;
  while ACount > 0 do
  begin
    vTake := FPerConn;
    if vTake > ACount then
      vTake := ACount;
    vConn := OpenConnection;
    vConn.Slots := vTake;
    AddUserCount(vTake);
    Dec(ACount, vTake);
  end;
end;

procedure TStressQuicLoad.Shutdown;
var
  vInt: Integer;
  vConn: TStressQuicConn;
  vTries: Integer;
begin
  inherited Shutdown;
  if FMonitor <> nil then
  begin
    FMonitor.Terminate;
    FMonitor.WaitFor;
    FreeAndNil(FMonitor);
  end;
  if FConfiguration = nil then
    Exit;
  for vInt := 0 to FConns.Count - 1 do
  begin
    vConn := TStressQuicConn(FConns[vInt]);
    if vConn.Handle <> nil then
      MsQuicApi^.ConnectionShutdown(vConn.Handle, QUIC_CONNECTION_SHUTDOWN_FLAG_SILENT, 0);
  end;
  vTries := 0;
  repeat
    Sleep(20);
    Inc(vTries);
    vInt := 0;
    while (vInt < FConns.Count) and
          (TStressQuicConn(FConns[vInt]).Closed or (TStressQuicConn(FConns[vInt]).Handle = nil)) do
      Inc(vInt);
  until (vInt >= FConns.Count) or (vTries > 150);
  for vInt := 0 to FConns.Count - 1 do
  begin
    vConn := TStressQuicConn(FConns[vInt]);
    if vConn.Handle <> nil then
      MsQuicApi^.ConnectionClose(vConn.Handle);
    vConn.Free;
  end;
  FConns.Clear;
  MsQuicApi^.ConfigurationClose(FConfiguration);
  FConfiguration := nil;
  MsQuicApi^.RegistrationClose(FRegistration);
  FRegistration := nil;
end;

end.
