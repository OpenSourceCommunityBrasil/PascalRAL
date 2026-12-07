{ HTTP/3 through libcurl (the build with ngtcp2 and nghttp3), loaded at run
  time: nothing here links against it. Each worker thread owns one
  curl_multi that carries up to --streams transfers at once on one QUIC
  connection (one connection per host, multiplexed), so K threads are K
  connections, as the h2 and ralquic transports have them. Users are
  transfers: a closed loop, the transfer that ends is started again.
  RALSTRESS_LIBCURL names the library when its name is not the default. }
unit RALStressH3;

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, SyncObjs, dynlibs, ctypes,
  RALStressTypes, RALStressLoad, RALStressClock;

type
  TStressH3Load = class;

  /// One transfer.
  TStressH3Req = class
  public
    Easy: Pointer;
    Phase: Integer;
    SentUs: Int64;
    Body: AnsiString;
    BodyLen: Integer;
    Ready: boolean;
    Err: array[0..255] of AnsiChar;
  end;

  /// A thread: one multi handle, one connection.
  TStressH3Thread = class(TThread)
  private
    FLoad: TStressH3Load;
    FMulti: Pointer;
    FWorker: TStressWorker;
    /// Transfers asked for and running (atomic).
    FWanted: Integer;
    FRunning: Integer;
    FList: TList;
    procedure Fill;
    procedure Finish(AReq: TStressH3Req; AResult: Integer);
  protected
    procedure Execute; override;
  public
    constructor Create(ALoad: TStressH3Load);
    destructor Destroy; override;
  end;

  TStressH3Load = class(TStressLoad)
  private
    FThreads: TList;
    FPerConn: Integer;
    FCheckBody: boolean;
    FExpected: AnsiString;
    FHeaders: Pointer;
    FURL: AnsiString;
    FHost: AnsiString;
    function NewEasy(AReq: TStressH3Req): boolean;
    procedure LoadCurl;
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
  CURLOPT_WRITEDATA = 10001;
  CURLOPT_URL = 10002;
  CURLOPT_WRITEFUNCTION = 20011;
  CURLOPT_HTTPHEADER = 10023;
  CURLOPT_CUSTOMREQUEST = 10036;
  CURLOPT_PRIVATE = 10103;
  CURLOPT_ERRORBUFFER = 10010;
  CURLOPT_SSL_VERIFYPEER = 64;
  CURLOPT_SSL_VERIFYHOST = 81;
  CURLOPT_HTTP_VERSION = 84;
  CURLOPT_NOSIGNAL = 99;
  CURLOPT_TIMEOUT_MS = 155;
  CURLOPT_CONNECTTIMEOUT_MS = 156;
  CURLOPT_PIPEWAIT = 237;
  CURLOPT_SSL_SNI = 0;
  CURL_HTTP_VERSION_3ONLY = 31;
  CURL_HTTP_VERSION_3 = 30;
  CURLINFO_RESPONSE_CODE = $200002;
  CURLINFO_PRIVATE = $100015;
  CURLINFO_HTTP_VERSION = $20002E;
  CURLMSG_DONE = 1;
  CURLMOPT_PIPELINING = 3;
  CURLMOPT_MAX_HOST_CONNECTIONS = 7;
  CURLE_COULDNT_RESOLVE_HOST = 6;
  CURLE_COULDNT_CONNECT = 7;
  CURLE_OPERATION_TIMEDOUT = 28;

type
  TCurlMsg = record
    msg: cint;
    easy: Pointer;
    data: Pointer;
  end;
  PCurlMsg = ^TCurlMsg;

  TWriteFn = function(ptr: PAnsiChar; size, nmemb: csize_t; user: Pointer): csize_t; cdecl;

var
  GLib: TLibHandle = NilHandle;
  curl_global_init: function(flags: clong): cint; cdecl;
  curl_easy_init: function: Pointer; cdecl;
  curl_easy_cleanup: procedure(easy: Pointer); cdecl;
  curl_easy_setopt_p: function(easy: Pointer; opt: cint; value: Pointer): cint; cdecl;
  curl_easy_setopt_l: function(easy: Pointer; opt: cint; value: clong): cint; cdecl;
  curl_easy_getinfo_l: function(easy: Pointer; info: cint; var value: clong): cint; cdecl;
  curl_easy_getinfo_p: function(easy: Pointer; info: cint; var value: Pointer): cint; cdecl;
  curl_slist_append: function(list: Pointer; value: PAnsiChar): Pointer; cdecl;
  curl_slist_free_all: procedure(list: Pointer); cdecl;
  curl_multi_init: function: Pointer; cdecl;
  curl_multi_cleanup: function(multi: Pointer): cint; cdecl;
  curl_multi_setopt_l: function(multi: Pointer; opt: cint; value: clong): cint; cdecl;
  curl_multi_add_handle: function(multi, easy: Pointer): cint; cdecl;
  curl_multi_remove_handle: function(multi, easy: Pointer): cint; cdecl;
  curl_multi_perform: function(multi: Pointer; var running: cint): cint; cdecl;
  curl_multi_poll: function(multi: Pointer; extra: Pointer; nextra: cuint;
    timeout_ms: cint; ret: Pointer): cint; cdecl;
  curl_multi_info_read: function(multi: Pointer; var queued: cint): PCurlMsg; cdecl;
  curl_version: function: PAnsiChar; cdecl;
  GCurlVersion: string = '';

function Bind(const AName: string): Pointer;
begin
  Result := GetProcedureAddress(GLib, AName);
  if Result = nil then
    raise EStressConfig.Create('libcurl: ' + AName + ' not found');
end;

procedure LoadLibCurl;
var
  vName: string;
  vNames: array[0..3] of string;
  vInt: Integer;
begin
  if GLib <> NilHandle then
    Exit;
  vName := GetEnvironmentVariable('RALSTRESS_LIBCURL');
  if vName <> '' then
    GLib := LoadLibrary(vName)
  else
  begin
    vNames[0] := 'libcurl.so.4';
    vNames[1] := 'libcurl.4.dylib';
    vNames[2] := 'libcurl.dll';
    vNames[3] := 'libcurl-x64.dll';
    for vInt := 0 to 3 do
      if GLib = NilHandle then
        GLib := LoadLibrary(vNames[vInt]);
  end;
  if GLib = NilHandle then
    raise EStressConfig.Create('libcurl not found (set RALSTRESS_LIBCURL to a build with HTTP/3)');
  @curl_global_init := Bind('curl_global_init');
  @curl_easy_init := Bind('curl_easy_init');
  @curl_easy_cleanup := Bind('curl_easy_cleanup');
  @curl_easy_setopt_p := Bind('curl_easy_setopt');
  @curl_easy_setopt_l := Bind('curl_easy_setopt');
  @curl_easy_getinfo_l := Bind('curl_easy_getinfo');
  @curl_easy_getinfo_p := Bind('curl_easy_getinfo');
  @curl_slist_append := Bind('curl_slist_append');
  @curl_slist_free_all := Bind('curl_slist_free_all');
  @curl_multi_init := Bind('curl_multi_init');
  @curl_multi_cleanup := Bind('curl_multi_cleanup');
  @curl_multi_setopt_l := Bind('curl_multi_setopt');
  @curl_multi_add_handle := Bind('curl_multi_add_handle');
  @curl_multi_remove_handle := Bind('curl_multi_remove_handle');
  @curl_multi_perform := Bind('curl_multi_perform');
  @curl_multi_poll := Bind('curl_multi_poll');
  @curl_multi_info_read := Bind('curl_multi_info_read');
  @curl_version := Bind('curl_version');
  curl_global_init(3);
  GCurlVersion := string(curl_version());
end;

function WriteBody(ptr: PAnsiChar; size, nmemb: csize_t; user: Pointer): csize_t; cdecl;
var
  vReq: TStressH3Req;
  vLen: Integer;
begin
  Result := size * nmemb;
  vReq := TStressH3Req(user);
  vLen := Integer(Result);
  if (vReq <> nil) and (vReq.BodyLen + vLen <= 256) and (vLen > 0) then
  begin
    SetLength(vReq.Body, vReq.BodyLen + vLen);
    Move(ptr^, vReq.Body[vReq.BodyLen + 1], vLen);
    Inc(vReq.BodyLen, vLen);
  end;
end;

function KindOfResult(AResult: Integer): TStressErrorKind;
begin
  case AResult of
    CURLE_COULDNT_RESOLVE_HOST, CURLE_COULDNT_CONNECT: Result := sekConnect;
    CURLE_OPERATION_TIMEDOUT: Result := sekTimeout;
    35, 51, 58, 60, 83, 95: Result := sekProtocol;
  else
    Result := sekClosed;
  end;
end;

{ TStressH3Thread }

constructor TStressH3Thread.Create(ALoad: TStressH3Load);
begin
  FLoad := ALoad;
  FList := TList.Create;
  FWorker := ALoad.NewWorker(True);
  inherited Create(False);
end;

destructor TStressH3Thread.Destroy;
var
  vInt: Integer;
begin
  for vInt := 0 to FList.Count - 1 do
  begin
    curl_easy_cleanup(TStressH3Req(FList[vInt]).Easy);
    TStressH3Req(FList[vInt]).Free;
  end;
  FList.Free;
  inherited Destroy;
end;

procedure TStressH3Thread.Fill;
var
  vReq: TStressH3Req;
begin
  while (InterlockedExchangeAdd(FRunning, 0) < InterlockedExchangeAdd(FWanted, 0)) and
        FLoad.Sending do
  begin
    vReq := TStressH3Req.Create;
    if not FLoad.NewEasy(vReq) then
    begin
      vReq.Free;
      FLoad.ReportError(sekClientLimit, 'curl_easy_init failed');
      Exit;
    end;
    FList.Add(vReq);
    vReq.Phase := FLoad.BeginRequest(FWorker);
    vReq.SentUs := StressNowUs;
    curl_multi_add_handle(FMulti, vReq.Easy);
    InterlockedIncrement(FRunning);
  end;
end;

procedure TStressH3Thread.Finish(AReq: TStressH3Req; AResult: Integer);
var
  vCode: clong;
  vKind: TStressErrorKind;
  vText: string;
begin
  vKind := sekNone;
  vText := '';
  if AResult <> 0 then
  begin
    vKind := KindOfResult(AResult);
    vText := 'curl error ' + IntToStr(AResult) + ': ' + string(PAnsiChar(@AReq.Err[0]));
  end
  else
  begin
    vCode := 0;
    curl_easy_getinfo_l(AReq.Easy, CURLINFO_RESPONSE_CODE, vCode);
    vKind := StressStatusKind(vCode);
    if vKind <> sekNone then
      vText := Format('status %d', [vCode])
    else if FLoad.FCheckBody and (AReq.Body <> FLoad.FExpected) then
    begin
      vKind := sekBody;
      vText := 'the body is not the expected one';
    end;
  end;
  FLoad.EndRequest(FWorker, AReq.Phase, StressNowUs - AReq.SentUs, vKind, vText);
  if (vKind = sekNone) and not AReq.Ready then
  begin
    AReq.Ready := True;
    FLoad.UserReady;
  end;
  // the transfer is started again by Fill (same easy handle reused)
  curl_multi_remove_handle(FMulti, AReq.Easy);
  if FLoad.Sending and not Terminated then
  begin
    AReq.Body := '';
    AReq.BodyLen := 0;
    AReq.Err[0] := #0;
    AReq.Phase := FLoad.BeginRequest(FWorker);
    AReq.SentUs := StressNowUs;
    curl_multi_add_handle(FMulti, AReq.Easy);
  end
  else
  begin
    InterlockedDecrement(FRunning);
    FList.Remove(AReq);
    curl_easy_cleanup(AReq.Easy);
    AReq.Free;
  end;
end;

procedure TStressH3Thread.Execute;
var
  vRunning, vQueued: cint;
  vMsg: PCurlMsg;
  vReq: TStressH3Req;
  vPtr: Pointer;
  vInt: Integer;
  vAgain: boolean;
begin
  FMulti := curl_multi_init();
  curl_multi_setopt_l(FMulti, CURLMOPT_MAX_HOST_CONNECTIONS, 1);
  curl_multi_setopt_l(FMulti, CURLMOPT_PIPELINING, 2);
  try
    while not Terminated do
    begin
      Fill;
      vRunning := 0;
      curl_multi_perform(FMulti, vRunning);
      vAgain := False;
      repeat
        vQueued := 0;
        vMsg := curl_multi_info_read(FMulti, vQueued);
        if vMsg = nil then
          Break;
        if vMsg^.msg = CURLMSG_DONE then
        begin
          vPtr := nil;
          curl_easy_getinfo_p(vMsg^.easy, CURLINFO_PRIVATE, vPtr);
          vReq := TStressH3Req(vPtr);
          if vReq <> nil then
          begin
            Finish(vReq, PtrInt(vMsg^.data) and $FFFFFFFF);
            vAgain := True;
          end;
        end;
      until vQueued = 0;
      if vAgain then
        Continue;
      if vRunning = 0 then
        Sleep(5)
      else
        curl_multi_poll(FMulti, nil, 0, 20, nil);
    end;
  finally
    for vInt := 0 to FList.Count - 1 do
      curl_multi_remove_handle(FMulti, TStressH3Req(FList[vInt]).Easy);
    curl_multi_cleanup(FMulti);
  end;
end;

{ TStressH3Load }

constructor TStressH3Load.Create(const AConfig: TStressConfig);
var
  vList: TStringList;
  vInt: Integer;
  vHost: string;
begin
  inherited Create(AConfig);
  FThreads := TList.Create;
  FCheckBody := AConfig.CheckBody;
  FExpected := AnsiString(AConfig.ExpectedBody);
  vHost := AConfig.Host;
  if Pos(':', vHost) > 0 then
    vHost := '[' + vHost + ']';
  FURL := AnsiString('https://' + vHost + ':' + IntToStr(AConfig.Port) + AConfig.Path);
  vList := TStringList.Create;
  try
    vList.Text := AConfig.Headers;
    LoadLibCurl;
    for vInt := 0 to vList.Count - 1 do
      if Pos(':', vList[vInt]) > 1 then
        FHeaders := curl_slist_append(FHeaders, PAnsiChar(AnsiString(vList[vInt])));
  finally
    vList.Free;
  end;
end;

destructor TStressH3Load.Destroy;
begin
  Shutdown;
  FThreads.Free;
  if FHeaders <> nil then
    curl_slist_free_all(FHeaders);
  inherited Destroy;
end;

procedure TStressH3Load.LoadCurl;
begin
  LoadLibCurl;
  FLibraries := GCurlVersion;
end;

function TStressH3Load.NewEasy(AReq: TStressH3Req): boolean;
begin
  AReq.Easy := curl_easy_init();
  Result := AReq.Easy <> nil;
  if not Result then
    Exit;
  curl_easy_setopt_p(AReq.Easy, CURLOPT_URL, PAnsiChar(FURL));
  curl_easy_setopt_l(AReq.Easy, CURLOPT_HTTP_VERSION, CURL_HTTP_VERSION_3ONLY);
  curl_easy_setopt_l(AReq.Easy, CURLOPT_NOSIGNAL, 1);
  curl_easy_setopt_l(AReq.Easy, CURLOPT_PIPEWAIT, 1);
  curl_easy_setopt_l(AReq.Easy, CURLOPT_TIMEOUT_MS, Config.TimeoutMs);
  curl_easy_setopt_l(AReq.Easy, CURLOPT_CONNECTTIMEOUT_MS, Config.TimeoutMs);
  if Config.Insecure then
  begin
    curl_easy_setopt_l(AReq.Easy, CURLOPT_SSL_VERIFYPEER, 0);
    curl_easy_setopt_l(AReq.Easy, CURLOPT_SSL_VERIFYHOST, 0);
  end;
  curl_easy_setopt_p(AReq.Easy, CURLOPT_WRITEFUNCTION, @WriteBody);
  curl_easy_setopt_p(AReq.Easy, CURLOPT_WRITEDATA, AReq);
  curl_easy_setopt_p(AReq.Easy, CURLOPT_PRIVATE, AReq);
  curl_easy_setopt_p(AReq.Easy, CURLOPT_ERRORBUFFER, @AReq.Err[0]);
  if FHeaders <> nil then
    curl_easy_setopt_p(AReq.Easy, CURLOPT_HTTPHEADER, FHeaders);
  if not SameText(Config.Method, 'GET') then
    curl_easy_setopt_p(AReq.Easy, CURLOPT_CUSTOMREQUEST, PAnsiChar(AnsiString(UpperCase(Config.Method))));
end;

procedure TStressH3Load.Probe;
var
  vReq: TStressH3Req;
  vMulti: Pointer;
  vRunning, vQueued: cint;
  vMsg: PCurlMsg;
  vCode, vVersion: clong;
  vDeadline: Int64;
  vDone: boolean;
  vResult: Integer;
begin
  LoadCurl;
  vReq := TStressH3Req.Create;
  vMulti := curl_multi_init();
  try
    if not NewEasy(vReq) then
      raise EStressConfig.Create('probe: curl_easy_init failed');
    curl_multi_add_handle(vMulti, vReq.Easy);
    vDeadline := StressNowUs + Int64(Config.TimeoutMs) * 1000;
    vDone := False;
    vResult := 0;
    repeat
      vRunning := 0;
      curl_multi_perform(vMulti, vRunning);
      vQueued := 0;
      vMsg := curl_multi_info_read(vMulti, vQueued);
      if (vMsg <> nil) and (vMsg^.msg = CURLMSG_DONE) then
      begin
        vResult := PtrInt(vMsg^.data) and $FFFFFFFF;
        vDone := True;
      end
      else if vRunning = 0 then
        vDone := True
      else
        curl_multi_poll(vMulti, nil, 0, 50, nil);
    until vDone or (StressNowUs > vDeadline);
    if not vDone then
      raise EStressConfig.CreateFmt('probe: no answer in %d ms', [Config.TimeoutMs]);
    if vResult <> 0 then
      raise EStressConfig.CreateFmt('probe: cannot get %s by HTTP/3 (curl error %d; ' +
        'does this libcurl have HTTP/3? set RALSTRESS_LIBCURL)', [StressTargetURL(Config), vResult]);
    vCode := 0;
    curl_easy_getinfo_l(vReq.Easy, CURLINFO_RESPONSE_CODE, vCode);
    vVersion := 0;
    curl_easy_getinfo_l(vReq.Easy, CURLINFO_HTTP_VERSION, vVersion);
    if vVersion <> CURL_HTTP_VERSION_3 then
      raise EStressConfig.Create('probe: the server did not answer by HTTP/3');
    if StressStatusKind(vCode) <> sekNone then
      raise EStressConfig.CreateFmt('probe: %s answered status %d', [StressTargetURL(Config), vCode]);
    if FCheckBody and (vReq.Body <> FExpected) then
      raise EStressConfig.CreateFmt('probe: the body is not "%s": "%s"',
        [string(FExpected), Copy(string(vReq.Body), 1, 60)]);
    FPerConn := Config.Streams;
    if FPerConn <= 0 then
      FPerConn := 100;
    FNegotiated := Format('HTTP/3, %d streams per connection', [FPerConn]);
  finally
    if vReq.Easy <> nil then
    begin
      curl_multi_remove_handle(vMulti, vReq.Easy);
      curl_easy_cleanup(vReq.Easy);
    end;
    curl_multi_cleanup(vMulti);
    vReq.Free;
  end;
end;

procedure TStressH3Load.Start;
begin
  // the threads are made as users arrive
end;

procedure TStressH3Load.AddUsers(ACount: Integer);
var
  vInt, vRoom, vTake: Integer;
  vThread: TStressH3Thread;
begin
  for vInt := 0 to FThreads.Count - 1 do
  begin
    if ACount <= 0 then
      Break;
    vThread := TStressH3Thread(FThreads[vInt]);
    vRoom := FPerConn - InterlockedExchangeAdd(vThread.FWanted, 0);
    if vRoom <= 0 then
      Continue;
    vTake := vRoom;
    if vTake > ACount then
      vTake := ACount;
    InterlockedExchangeAdd(vThread.FWanted, vTake);
    AddUserCount(vTake);
    Dec(ACount, vTake);
  end;
  while ACount > 0 do
  begin
    vTake := FPerConn;
    if vTake > ACount then
      vTake := ACount;
    vThread := TStressH3Thread.Create(Self);
    vThread.FWanted := vTake;
    AddUserCount(vTake);
    Dec(ACount, vTake);
    FThreads.Add(vThread);
  end;
end;

procedure TStressH3Load.Shutdown;
var
  vInt: Integer;
begin
  inherited Shutdown;
  for vInt := 0 to FThreads.Count - 1 do
    TStressH3Thread(FThreads[vInt]).Terminate;
  for vInt := 0 to FThreads.Count - 1 do
  begin
    TStressH3Thread(FThreads[vInt]).WaitFor;
    TStressH3Thread(FThreads[vInt]).Free;
  end;
  FThreads.Clear;
end;

end.
