{ HTTP/2 on RAL's own network: h2 (TLS with ALPN "h2") and h2c (prior
  knowledge, no TLS), with nghttp2 on memory buffers over the TRALSocketLoop
  of the HTTP/1.1 transport. Users are streams: K connections each carry up
  to M streams in flight, M = the --streams asked, capped by the
  SETTINGS_MAX_CONCURRENT_STREAMS the server announced (read by the probe).
  GOAWAY and RST_STREAM are errors of the server. }
unit RALStressHttp2;

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes,
  RALTypes, RALSocket, RALSocketLoop, RALTLS, nghttp2,
  RALStressTypes, RALStressLoad, RALStressClock;

type
  TStressHttp2Load = class;

  /// One stream in flight.
  TStressH2Stream = record
    Used: boolean;
    Phase: Integer;
    SentUs: Int64;
    Deadline: Int64;
    Status: Integer;
    BodyLen: Integer;
    Body: array[0..63] of AnsiChar;
  end;
  PStressH2Stream = ^TStressH2Stream;

  TStressH2State = (h2Connecting, h2Handshake, h2Open, h2Done);

  /// One connection with its streams.
  TStressHttp2Conn = class(TRALSocketLoopConnection)
  private
    FConnectStartUs: Int64;
    FLoad: TStressHttp2Load;
    /// Bytes nghttp2 gave to send that the channel did not take yet.
    FOut: AnsiString;
    FOutPos: Integer;
    FSession: pnghttp2_session;
    FState: TStressH2State;
    FDeadline: Int64RAL;
    FStreams: array of TStressH2Stream;
    /// Streams this connection should keep in flight (raised by AddUsers, atomic).
    FSlots: Integer;
    /// Streams in flight now.
    FActive: Integer;
    /// Slots that already got their first answer (ready users).
    FReadyCount: Integer;
    FTLS: TRALTLSChannel;
    FWorker: TStressWorker;
    FFailed: boolean;

    procedure Fail(AKind: TStressErrorKind; const AText: string);
    procedure Opened;
    procedure StartStreams(ANow: Int64RAL);
    procedure Pump;
    procedure EndStream(AStream: PStressH2Stream; AKind: TStressErrorKind; const AText: string);
  protected
    procedure Closed; override;
  public
    constructor Create(ALoad: TStressHttp2Load);
    destructor Destroy; override;
    function FlushOutput: boolean; override;
    procedure HandleError(AError: Exception); override;
    function HasOutput: boolean; override;
    function PollEvents: Word; override;
    procedure Serve(ANow: Int64RAL); override;
  end;

  TStressHttp2Load = class(TStressLoad)
  private
    FAddress: TRALSocketAddress;
    FCallbacks: pnghttp2_session_callbacks;
    FConns: TList;
    FExpected: AnsiString;
    FCheckBody: boolean;
    FLoop: TRALSocketLoop;
    FPerConn: Integer;
    FNames, FValues: array of AnsiString;
    FNV: array of nghttp2_nv;
    FServerName: string;
    FTimeoutMs: Integer;
    FTLS: TRALTLSContext;
    FUseTLS: boolean;
  public
    constructor Create(const AConfig: TStressConfig); override;
    destructor Destroy; override;
    procedure Probe; override;
    procedure Start; override;
    procedure AddUsers(ACount: Integer); override;
    procedure Shutdown; override;
    /// Streams per connection used (after the probe).
    property PerConnection: Integer read FPerConn;
  end;

{ Asks the server over TLS with ALPN "h2,http/1.1" what it speaks: 'h2',
  'http/1.1' (or empty: no ALPN). Raises when it cannot connect }
function StressNegotiateALPN(const AConfig: TStressConfig): string;

implementation

uses
  {$IFDEF UNIX}dynlibs,{$ENDIF}
  RALStressHttp1;

const
  cReadSize = 16384;

type
  TGetRemoteSettings = function(session: pnghttp2_session; id: Integer): Cardinal; cdecl;

var
  GGetRemoteSettings: TGetRemoteSettings = nil;

{ nghttp2_session_get_remote_settings, which the binding of the 2.0 does not
  declare: looked up in the library the binding loaded }
function GetRemoteMaxStreams(ASession: pnghttp2_session): Cardinal;
var
  vLib: TLibHandle;
  vInt: Integer;
const
  cNames: array[0..3] of string = ('libnghttp2.so.14', 'libnghttp2.so', 'libnghttp2-14.dll', 'nghttp2.dll');
begin
  if not Assigned(GGetRemoteSettings) then
    for vInt := 0 to High(cNames) do
    begin
      vLib := LoadLibrary(cNames[vInt]);
      if vLib <> NilHandle then
      begin
        GGetRemoteSettings := TGetRemoteSettings(GetProcAddress(vLib, 'nghttp2_session_get_remote_settings'));
        if Assigned(GGetRemoteSettings) then
          Break;
      end;
    end;
  if Assigned(GGetRemoteSettings) then
    Result := GGetRemoteSettings(ASession, NGHTTP2_SETTINGS_MAX_CONCURRENT_STREAMS)
  else
    Result := 100;
end;

{ --- callbacks (user_data is the connection; for the probe, a TProbe) --- }

type
  TProbe = class
    Status: Integer;
    Body: AnsiString;
    Done: boolean;
    Error: string;
    Server: string;
  end;

function OnHeader(session: pnghttp2_session; frame: Pointer; name: PByte;
  namelen: nghttp2_size_t; value: PByte; valuelen: nghttp2_size_t; flags: Byte;
  user_data: Pointer): Integer; cdecl;
var
  vStream: PStressH2Stream;
  vInt, vStatus: Integer;
  vName: AnsiString;
begin
  Result := 0;
  if (namelen = 7) and CompareMem(name, PAnsiChar(':status'), 7) then
  begin
    vStatus := 0;
    for vInt := 0 to Integer(valuelen) - 1 do
      vStatus := vStatus * 10 + PByte(value)[vInt] - Ord('0');
    if TObject(user_data) is TProbe then
      TProbe(user_data).Status := vStatus
    else
    begin
      vStream := nghttp2_session_get_stream_user_data(session,
        pnghttp2_headers_frame(frame)^.hd.stream_id);
      if vStream <> nil then
        vStream^.Status := vStatus;
    end;
  end
  else if TObject(user_data) is TProbe then
  begin
    SetString(vName, PAnsiChar(name), namelen);
    if vName = 'server' then
      SetString(TProbe(user_data).Server, PAnsiChar(value), valuelen);
  end;
end;

function OnData(session: pnghttp2_session; flags: Byte; stream_id: Integer;
  data: PByte; len: nghttp2_size_t; user_data: Pointer): Integer; cdecl;
var
  vStream: PStressH2Stream;
  vKeep: Integer;
  vText: AnsiString;
begin
  Result := 0;
  if TObject(user_data) is TProbe then
  begin
    SetString(vText, PAnsiChar(data), len);
    TProbe(user_data).Body := TProbe(user_data).Body + vText;
    Exit;
  end;
  vStream := nghttp2_session_get_stream_user_data(session, stream_id);
  if vStream = nil then
    Exit;
  vKeep := SizeOf(vStream^.Body) - vStream^.BodyLen;
  if vKeep > Integer(len) then
    vKeep := len;
  if vKeep > 0 then
    Move(data^, vStream^.Body[vStream^.BodyLen], vKeep);
  Inc(vStream^.BodyLen, len);
end;

function OnClose(session: pnghttp2_session; stream_id: Integer; error_code: Cardinal;
  user_data: Pointer): Integer; cdecl;
var
  vStream: PStressH2Stream;
  vConn: TStressHttp2Conn;
  vKind: TStressErrorKind;
  vText: string;
begin
  Result := 0;
  if TObject(user_data) is TProbe then
  begin
    TProbe(user_data).Done := True;
    if error_code <> 0 then
      TProbe(user_data).Error := 'RST_STREAM ' + string(nghttp2_http2_strerror(error_code));
    Exit;
  end;
  vConn := TStressHttp2Conn(user_data);
  vStream := nghttp2_session_get_stream_user_data(session, stream_id);
  if vStream = nil then
    Exit;
  vKind := sekNone;
  vText := '';
  if error_code <> 0 then
  begin
    vKind := sekProtocol;
    vText := 'RST_STREAM ' + string(nghttp2_http2_strerror(error_code));
  end
  else
  begin
    vKind := StressStatusKind(vStream^.Status);
    if vKind <> sekNone then
      vText := 'status ' + IntToStr(vStream^.Status)
    else if vConn.FLoad.FCheckBody and ((vStream^.BodyLen <> Length(vConn.FLoad.FExpected)) or
      ((vStream^.BodyLen > 0) and not CompareMem(@vStream^.Body[0],
        @vConn.FLoad.FExpected[1], vStream^.BodyLen))) then
    begin
      vKind := sekBody;
      vText := 'unexpected body';
    end;
  end;
  vConn.EndStream(vStream, vKind, vText);
end;

function OnFrameRecv(session: pnghttp2_session; frame: Pointer; user_data: Pointer): Integer; cdecl;
begin
  Result := 0;
  if pnghttp2_frame_hd(frame)^.type_ = NGHTTP2_GOAWAY then
  begin
    if TObject(user_data) is TProbe then
      TProbe(user_data).Error := 'GOAWAY ' +
        string(nghttp2_http2_strerror(pnghttp2_goaway_frame(frame)^.error_code))
    else
      TStressHttp2Conn(user_data).Fail(sekProtocol, 'GOAWAY ' +
        string(nghttp2_http2_strerror(pnghttp2_goaway_frame(frame)^.error_code)));
  end;
end;

{ TStressHttp2Conn }

constructor TStressHttp2Conn.Create(ALoad: TStressHttp2Load);
begin
  inherited Create;
  FLoad := ALoad;
  SetLength(FStreams, ALoad.FPerConn);
end;

destructor TStressHttp2Conn.Destroy;
begin
  if FSession <> nil then
    nghttp2_session_del(FSession);
  FreeAndNil(FChannel);
  inherited Destroy;
end;

procedure TStressHttp2Conn.Fail(AKind: TStressErrorKind; const AText: string);
var
  vInt: Integer;
begin
  if FState = h2Done then
    Exit;
  FFailed := True;
  // every stream in flight ends with the error, the first one reports it
  if FWorker <> nil then
    for vInt := 0 to High(FStreams) do
      if FStreams[vInt].Used then
      begin
        FStreams[vInt].Used := False;
        FLoad.EndRequest(FWorker, FStreams[vInt].Phase, StressNowUs - FStreams[vInt].SentUs,
          AKind, AText);
      end;
  FLoad.ReportError(AKind, AText);
  FState := h2Done;
  Close;
end;

procedure TStressHttp2Conn.Closed;
var
  vInt: Integer;
begin
  if FState = h2Done then
    Exit;
  if FLoad.ShuttingDown then
  begin
    if FWorker <> nil then
      for vInt := 0 to High(FStreams) do
        if FStreams[vInt].Used then
        begin
          FStreams[vInt].Used := False;
          FLoad.EndRequest(FWorker, FStreams[vInt].Phase, 0, sekNone, '');
        end;
    FState := h2Done;
  end
  else
    Fail(sekClosed, 'connection closed');
end;

procedure TStressHttp2Conn.EndStream(AStream: PStressH2Stream; AKind: TStressErrorKind;
  const AText: string);
begin
  if not AStream^.Used then
    Exit;
  AStream^.Used := False;
  Dec(FActive);
  FLoad.EndRequest(FWorker, AStream^.Phase, StressNowUs - AStream^.SentUs, AKind, AText);
  if FReadyCount < InterlockedExchangeAdd(FSlots, 0) then
  begin
    Inc(FReadyCount);
    FLoad.UserReady;
  end;
end;

procedure TStressHttp2Conn.Opened;
var
  vSettings: array[0..1] of nghttp2_settings_entry;
begin
  if Thread.Context = nil then
    Thread.Context := FLoad.NewWorker(False);
  FWorker := TStressWorker(Thread.Context);
  FLoad.ConnectDone(FWorker, StressNowUs - FConnectStartUs);
  if nghttp2_session_client_new2(FSession, FLoad.FCallbacks, Self, nil) <> 0 then
  begin
    Fail(sekProtocol, 'nghttp2_session_client_new2 failed');
    Exit;
  end;
  vSettings[0].settings_id := NGHTTP2_SETTINGS_MAX_CONCURRENT_STREAMS;
  vSettings[0].value := 100;
  vSettings[1].settings_id := NGHTTP2_SETTINGS_INITIAL_WINDOW_SIZE;
  vSettings[1].value := 1 shl 20;
  nghttp2_submit_settings(FSession, NGHTTP2_FLAG_NONE, @vSettings[0], 2);
  FState := h2Open;
  StartStreams(RALSocketNow);
end;

procedure TStressHttp2Conn.StartStreams(ANow: Int64RAL);
var
  vInt, vId, vSlots: Integer;
begin
  if not FLoad.Sending or FFailed then
    Exit;
  vSlots := InterlockedExchangeAdd(FSlots, 0);
  if vSlots > Length(FStreams) then
    vSlots := Length(FStreams);
  vInt := 0;
  while (FActive < vSlots) and (vInt <= High(FStreams)) do
  begin
    if not FStreams[vInt].Used then
    begin
      FStreams[vInt].Used := True;
      FStreams[vInt].Status := 0;
      FStreams[vInt].BodyLen := 0;
      FStreams[vInt].Phase := FLoad.BeginRequest(FWorker);
      FStreams[vInt].SentUs := StressNowUs;
      FStreams[vInt].Deadline := ANow + FLoad.FTimeoutMs;
      vId := nghttp2_submit_request(FSession, nil, @FLoad.FNV[0], Length(FLoad.FNV), nil,
        @FStreams[vInt]);
      if vId < 0 then
      begin
        Fail(sekProtocol, 'nghttp2_submit_request: ' + string(nghttp2_strerror(vId)));
        Exit;
      end;
      Inc(FActive);
    end;
    Inc(vInt);
  end;
end;

procedure TStressHttp2Conn.Pump;
var
  vData: PByte;
  vLen: nghttp2_ssize_t;
  vRes, vUsed: Integer;
begin
  // what was left first
  while FOutPos < Length(FOut) do
  begin
    vRes := FChannel.Write(FOut[FOutPos + 1], Length(FOut) - FOutPos);
    if vRes <= 0 then
      Exit;
    Inc(FOutPos, vRes);
  end;
  if FSession = nil then
    Exit;
  { nghttp2 gives one frame per call: they are joined and written at once
    (one write per frame was one system call per request) }
  if Length(FOut) < 65536 then
    SetLength(FOut, 65536);
  vUsed := 0;
  repeat
    vLen := nghttp2_session_mem_send(FSession, vData);
    if vLen < 0 then
    begin
      Fail(sekProtocol, 'nghttp2_session_mem_send: ' + string(nghttp2_strerror(vLen)));
      Exit;
    end;
    if vLen = 0 then
      Break;
    if vUsed + vLen > Length(FOut) then
      SetLength(FOut, (vUsed + vLen) * 2);
    Move(vData^, FOut[vUsed + 1], vLen);
    Inc(vUsed, vLen);
  until False;
  FOutPos := 0;
  if vUsed = 0 then
  begin
    FOutPos := Length(FOut);
    Exit;
  end;
  vRes := FChannel.Write(FOut[1], vUsed);
  if vRes < 0 then
    vRes := 0;
  if vRes >= vUsed then
    FOutPos := Length(FOut)
  else
  begin
    // the rest waits for POLLOUT: keep only it
    FOut := Copy(FOut, vRes + 1, vUsed - vRes);
    FOutPos := 0;
  end;
end;

function TStressHttp2Conn.HasOutput: boolean;
begin
  Result := (FState = h2Open) and ((FOutPos < Length(FOut)) or
    ((FSession <> nil) and (nghttp2_session_want_write(FSession) <> 0)));
end;

function TStressHttp2Conn.FlushOutput: boolean;
begin
  Result := True;
  if FState <> h2Open then
    Exit;
  try
    Pump;
    FChannel.Flush;
  except
    Result := False;
  end;
end;

procedure TStressHttp2Conn.HandleError(AError: Exception);
begin
  if AError is ERALSocketError then
    Fail(StressSocketErrorKind(ERALSocketError(AError).Code, sekClosed), AError.Message)
  else
    Fail(sekProtocol, AError.Message);
end;

function TStressHttp2Conn.PollEvents: Word;
begin
  case FState of
    h2Connecting: Result := RALPollOut;
    h2Handshake: Result := FChannel.WantedEvents;
    h2Open:
      begin
        Result := FChannel.WantedEvents;
        if FOutPos < Length(FOut) then
          Result := Result or RALPollOut;
      end;
  else
    Result := 0;
  end;
end;

procedure TStressHttp2Conn.Serve(ANow: Int64RAL);
var
  vError, vRes, vInt: Integer;
  vBuffer: array[0..cReadSize - 1] of Byte;
  vUsed: nghttp2_ssize_t;
begin
  case FState of
    h2Connecting:
      begin
        vError := FSocket.PendingError;
        if (vError <> 0) or ((Returned and (RALPollErr or RALPollHup)) <> 0) then
        begin
          Fail(StressSocketErrorKind(vError, sekConnect), 'connect: ' + RALSocketErrorText(vError));
          Exit;
        end;
        if (Returned and RALPollOut) = 0 then
        begin
          if ANow >= FDeadline then
            Fail(sekTimeout, 'connect timeout');
          Exit;
        end;
        if FLoad.FUseTLS then
        begin
          FTLS := TRALTLSChannel.Create(FChannel, FLoad.FTLS, True);
          FChannel := FTLS;
          FTLS.BeginHandshake(FLoad.FServerName);
          FState := h2Handshake;
        end
        else
        begin
          Opened;
          Exit;
        end;
      end;
    h2Done:
      Exit;
  end;
  if FState = h2Handshake then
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
    if FTLS.SelectedALPN <> 'h2' then
    begin
      Fail(sekProtocol, 'the server did not take h2 by ALPN');
      Exit;
    end;
    Opened;
    Exit;
  end;
  // h2Open
  if ((Returned and (RALPollIn or RALPollErr or RALPollHup)) <> 0) or FChannel.HasBuffered then
    repeat
      vRes := FChannel.Read(vBuffer, cReadSize);
      if vRes = RALSocketWouldBlock then
        Break;
      if vRes = 0 then
      begin
        Fail(sekClosed, 'connection closed by the server');
        Exit;
      end;
      vUsed := nghttp2_session_mem_recv(FSession, @vBuffer[0], vRes);
      if FState = h2Done then
        Exit;
      if vUsed < 0 then
      begin
        Fail(sekProtocol, 'nghttp2: ' + string(nghttp2_strerror(vUsed)));
        Exit;
      end;
      { a short read of the socket means it is empty; through TLS a read gives one
        record, so it goes on until the channel would block (one write for many
        answers, as h2load does, instead of one write per answer) }
      if (FTLS = nil) and (vRes < cReadSize) then
        Break;
    until False;
  StartStreams(ANow);
  // timeouts, about every pass
  for vInt := 0 to High(FStreams) do
    if FStreams[vInt].Used and (ANow >= FStreams[vInt].Deadline) then
    begin
      Fail(sekTimeout, Format('no answer in %d ms', [FLoad.FTimeoutMs]));
      Exit;
    end;
end;

{ TStressHttp2Load }

constructor TStressHttp2Load.Create(const AConfig: TStressConfig);
var
  vList: TStringList;
  vInt, vPos: Integer;
  vAuthority: string;

  procedure AddNV(const AName, AValue: AnsiString);
  begin
    SetLength(FNames, Length(FNames) + 1);
    SetLength(FValues, Length(FValues) + 1);
    FNames[High(FNames)] := AName;
    FValues[High(FValues)] := AValue;
  end;

begin
  inherited Create(AConfig);
  FConns := TList.Create;
  FUseTLS := AConfig.Protocol = spH2;
  FTimeoutMs := AConfig.TimeoutMs;
  FCheckBody := AConfig.CheckBody;
  FExpected := AnsiString(AConfig.ExpectedBody);
  FServerName := AConfig.ServerName;
  if FServerName = '' then
    FServerName := AConfig.Host;
  vAuthority := AConfig.Host;
  if Pos(':', vAuthority) > 0 then
    vAuthority := '[' + vAuthority + ']';
  vAuthority := vAuthority + ':' + IntToStr(AConfig.Port);
  AddNV(':method', AnsiString(UpperCase(AConfig.Method)));
  if FUseTLS then
    AddNV(':scheme', 'https')
  else
    AddNV(':scheme', 'http');
  AddNV(':authority', AnsiString(vAuthority));
  AddNV(':path', AnsiString(AConfig.Path));
  vList := TStringList.Create;
  try
    vList.Text := AConfig.Headers;
    for vInt := 0 to vList.Count - 1 do
    begin
      vPos := Pos(':', vList[vInt]);
      if vPos > 1 then
        AddNV(AnsiString(LowerCase(Trim(Copy(vList[vInt], 1, vPos - 1)))),
          AnsiString(Trim(Copy(vList[vInt], vPos + 1, MaxInt))));
    end;
  finally
    vList.Free;
  end;
  SetLength(FNV, Length(FNames));
  for vInt := 0 to High(FNames) do
  begin
    FNV[vInt].name := PByte(PAnsiChar(FNames[vInt]));
    FNV[vInt].namelen := Length(FNames[vInt]);
    FNV[vInt].value := PByte(PAnsiChar(FValues[vInt]));
    FNV[vInt].valuelen := Length(FValues[vInt]);
    FNV[vInt].flags := NGHTTP2_NV_FLAG_NO_COPY_NAME or NGHTTP2_NV_FLAG_NO_COPY_VALUE;
  end;
end;

destructor TStressHttp2Load.Destroy;
begin
  Shutdown;
  if FCallbacks <> nil then
    nghttp2_session_callbacks_del(FCallbacks);
  FreeAndNil(FTLS);
  FConns.Free;
  inherited Destroy;
end;

procedure TStressHttp2Load.Probe;
var
  vSocket: TRALSocket;
  vChannel: TRALChannel;
  vTLS: TRALTLSChannel;
  vProbe: TProbe;
  vSession: pnghttp2_session;
  vBuffer: array[0..cReadSize - 1] of Byte;
  vData: PByte;
  vLen: nghttp2_ssize_t;
  vRes: Integer;
  vDeadline: Int64RAL;
  vMax: Cardinal;
  vInfo: string;
  vSettings: nghttp2_settings_entry;
begin
  if not NGHTTP2IsLoaded and not NGHTTP2Load then
    raise EStressConfig.Create('nghttp2 not found: ' + NGHTTP2LoadError);
  FLibraries := 'nghttp2 ' + NGHTTP2VersionStr;
  if nghttp2_session_callbacks_new(FCallbacks) <> 0 then
    raise EStressConfig.Create('nghttp2_session_callbacks_new failed');
  nghttp2_session_callbacks_set_on_header_callback(FCallbacks, @OnHeader);
  nghttp2_session_callbacks_set_on_data_chunk_recv_callback(FCallbacks, @OnData);
  nghttp2_session_callbacks_set_on_stream_close_callback(FCallbacks, @OnClose);
  nghttp2_session_callbacks_set_on_frame_recv_callback(FCallbacks, @OnFrameRecv);
  if not RALResolve(Config.Host, Config.Port, mifAny, FAddress) then
    raise EStressConfig.CreateFmt('cannot resolve %s', [Config.Host]);
  if FUseTLS then
  begin
    if not RALTLSAvailable then
      raise EStressConfig.Create('OpenSSL not found: ' + RALTLSLibraryInfo);
    FLibraries := FLibraries + ', ' + RALTLSLibraryInfo;
    FTLS := TRALTLSContext.Create(mtrClient);
    FTLS.ALPN := 'h2';
    if not Config.Insecure then
      FTLS.LoadSystemCAs;
  end;
  vSocket := TRALSocket.Create;
  vChannel := TRALSocketChannel.Create(vSocket, True);
  vProbe := TProbe.Create;
  vSession := nil;
  try
    try
      vSocket.Connect(RALAddressText(FAddress), Config.Port, Config.TimeoutMs);
    except
      on e: Exception do
        raise EStressConfig.CreateFmt('probe: cannot connect to %s:%d: %s',
          [Config.Host, Config.Port, e.Message]);
    end;
    vInfo := 'HTTP/2 (h2c, prior knowledge)';
    if FUseTLS then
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
      if vTLS.SelectedALPN <> 'h2' then
        raise EStressConfig.Create('probe: the server did not take h2 by ALPN');
      vInfo := 'HTTP/2 over ' + vTLS.VersionName + ', ALPN h2';
    end;
    nghttp2_session_client_new2(vSession, FCallbacks, vProbe, nil);
    vSettings.settings_id := NGHTTP2_SETTINGS_MAX_CONCURRENT_STREAMS;
    vSettings.value := 100;
    nghttp2_submit_settings(vSession, NGHTTP2_FLAG_NONE, @vSettings, 1);
    if nghttp2_submit_request(vSession, nil, @FNV[0], Length(FNV), nil, nil) < 0 then
      raise EStressConfig.Create('probe: nghttp2_submit_request failed');
    vDeadline := RALSocketNow + Config.TimeoutMs;
    repeat
      repeat
        vLen := nghttp2_session_mem_send(vSession, vData);
        if vLen > 0 then
          vChannel.WriteAll(vData^, vLen, Config.TimeoutMs);
      until vLen <= 0;
      if vProbe.Done or (vProbe.Error <> '') then
        Break;
      vRes := vChannel.ReadWait(vBuffer, cReadSize, vDeadline - RALSocketNow);
      if vRes = RALSocketWouldBlock then
        raise EStressConfig.CreateFmt('probe: no answer in %d ms', [Config.TimeoutMs]);
      if vRes = 0 then
        raise EStressConfig.Create('probe: the server closed the connection (does it speak HTTP/2?)');
      if nghttp2_session_mem_recv(vSession, @vBuffer[0], vRes) < 0 then
        raise EStressConfig.Create('probe: the server does not speak HTTP/2');
    until False;
    if vProbe.Error <> '' then
      raise EStressConfig.Create('probe: ' + vProbe.Error);
    FServerHeader := vProbe.Server;
    if StressStatusKind(vProbe.Status) <> sekNone then
      raise EStressConfig.CreateFmt('probe: %s answered status %d',
        [StressTargetURL(Config), vProbe.Status]);
    if FCheckBody and (vProbe.Body <> FExpected) then
      raise EStressConfig.CreateFmt('probe: the body is not "%s": "%s"',
        [string(FExpected), Copy(string(vProbe.Body), 1, 60)]);
    vMax := GetRemoteMaxStreams(vSession);
    FPerConn := Config.Streams;
    if FPerConn <= 0 then
      FPerConn := 100;
    if (vMax > 0) and (Cardinal(FPerConn) > vMax) then
      FPerConn := vMax;
    FNegotiated := Format('%s, %d streams per connection (server max %d)',
      [vInfo, FPerConn, Int64(vMax)]);
  finally
    if vSession <> nil then
      nghttp2_session_del(vSession);
    vProbe.Free;
    vChannel.Free;
  end;
end;

procedure TStressHttp2Load.Start;
var
  vThreads: Integer;
begin
  vThreads := Config.Threads;
  if vThreads <= 0 then
    vThreads := StressCPUCount;
  FLoop := TRALSocketLoop.Create;
  FLoop.PollSlice := 50;
  FLoop.StartThreads(vThreads);
end;

procedure TStressHttp2Load.AddUsers(ACount: Integer);
var
  vInt, vRoom, vTake: Integer;
  vConn: TStressHttp2Conn;
  vSocket: TRALSocket;
begin
  // fill the connections that have room, then open new ones
  for vInt := 0 to FConns.Count - 1 do
  begin
    if ACount <= 0 then
      Break;
    vConn := TStressHttp2Conn(FConns[vInt]);
    vRoom := FPerConn - InterlockedExchangeAdd(vConn.FSlots, 0);
    if vRoom <= 0 then
      Continue;
    vTake := vRoom;
    if vTake > ACount then
      vTake := ACount;
    InterlockedExchangeAdd(vConn.FSlots, vTake);
    AddUserCount(vTake);
    Dec(ACount, vTake);
    vConn.Wake;
  end;
  while ACount > 0 do
  begin
    vTake := FPerConn;
    if vTake > ACount then
      vTake := ACount;
    vConn := TStressHttp2Conn.Create(Self);
    vSocket := TRALSocket.Create;
    vConn.FSocket := vSocket;
    vConn.FChannel := TRALSocketChannel.Create(vSocket, True);
    vConn.FConnectStartUs := StressNowUs;
    vConn.FDeadline := RALSocketNow + FTimeoutMs;
    try
      vSocket.ConnectStart(FAddress);
    except
      on e: ERALSocketError do
      begin
        ReportError(StressSocketErrorKind(e.Code, sekConnect), 'connect: ' + e.Message);
        vConn.Free;
        Exit;
      end;
    end;
    vConn.FSlots := vTake;
    AddUserCount(vTake);
    Dec(ACount, vTake);
    FConns.Add(vConn);
    FLoop.Adopt(vConn);
  end;
end;

procedure TStressHttp2Load.Shutdown;
begin
  inherited Shutdown;
  if FLoop <> nil then
  begin
    FLoop.StopThreads;
    ForgetWorkers;
    FreeAndNil(FLoop);
    FConns.Clear;
  end;
end;

function StressNegotiateALPN(const AConfig: TStressConfig): string;
var
  vSocket: TRALSocket;
  vChannel: TRALChannel;
  vTLS: TRALTLSChannel;
  vContext: TRALTLSContext;
  vName: string;
begin
  vName := AConfig.ServerName;
  if vName = '' then
    vName := AConfig.Host;
  vContext := TRALTLSContext.Create(mtrClient);
  vSocket := TRALSocket.Create;
  vChannel := TRALSocketChannel.Create(vSocket, True);
  try
    vContext.ALPN := 'h2,http/1.1';
    vSocket.Connect(AConfig.Host, AConfig.Port, AConfig.TimeoutMs);
    vTLS := TRALTLSChannel.Create(vChannel, vContext, True);
    vChannel := vTLS;
    vTLS.Handshake(vName, AConfig.TimeoutMs);
    Result := vTLS.SelectedALPN;
  finally
    vChannel.Free;
    vContext.Free;
  end;
end;

end.
