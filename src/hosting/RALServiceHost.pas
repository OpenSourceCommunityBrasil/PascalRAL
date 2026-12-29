{ Runs a server as a Windows service (the Service Control Manager API
  itself, no SvcMgr and no VCL) or as a Linux daemon under systemd
  (Type=notify, SIGTERM stops gracefully, SIGHUP reloads), or in the
  foreground of a console. The same executable installs and removes itself. }
unit RALServiceHost;

{$I ..\core\PascalRAL.inc}

interface

uses
  Classes, SysUtils, SyncObjs,
  {$IFDEF RALWindows}
  Windows,
  {$ELSE}
  {$IFDEF FPC}
  ctypes, BaseUnix, Sockets,
  {$ELSE}
  Posix.Base, Posix.Signal, Posix.SysSocket, Posix.SysUn, Posix.Unistd, Posix.Stdlib, Posix.Fcntl,
  {$ENDIF}
  {$ENDIF}
  RALTypes, RALCustomObjects, RALServer, RALExceptions, RALErrorCodes;

type
  /// What the command line asked.
  TRALServiceCommand = (scNone, scInstall, scUninstall, scStart, scStop, scConsole, scRun);

  { The host of one server: Run reads the command line (install, uninstall,
    start, stop, console) and, without one, runs as the service or daemon the
    system started. Stopping is TRALServer.Shutdown: running requests finish.
    The server, OnStart, OnReload and OnStop always run on the thread that
    called Run, as a Windows service too. }
  TRALServiceHost = class(TRALComponent)
  private
    FDescription: string;
    FDisplayName: string;
    FOnLog: TGetStrProc;
    FOnReload: TNotifyEvent;
    FOnStart: TNotifyEvent;
    FOnStop: TNotifyEvent;
    /// Whether a reload was asked (SIGHUP, parameter change, RequestReload).
    FReloadAsked: boolean;
    FServer: TRALServer;
    FServiceName: string;
    FShutdownTimeout: IntegerRAL;
    FStartArgs: string;
    /// Whether a stop was asked; it wins over a reload asked with it.
    FStopAsked: boolean;
    FUnitDir: string;
    {$IFDEF RALWindows}
    /// Wakes the host's wait (elsewhere a pipe of the process does).
    FWakeEvent: TEvent;
    {$ENDIF}

    {$IFDEF RALWindows}
    { Runs as the service the service manager started; False when it did not
      start this program. }
    function RunService: boolean;
    {$ENDIF}
    procedure SetServer(const AValue: TRALServer);
  protected
    /// Passes AText to OnLog.
    procedure Log(const AText: string);
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    /// Starts the server and waits until a stop is asked; True when it ran.
    function RunUntilStopped(ADaemon: boolean): boolean;
    /// Activates the server and fires OnStart; raises without a server.
    procedure StartServer;
    /// Shuts the server down (ShutdownTimeout) and fires OnStop.
    procedure StopServer;
    { Wakes the host's wait to read the flags; async-signal-safe off Windows (one
      write() to a pipe), so a signal handler may call it. }
    procedure Wake;
    /// Waits ATimeout milliseconds at most for Wake; False when the time ran out.
    function WaitWake(ATimeout: Cardinal): boolean;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    /// The command of the command line (first argument).
    class function CommandOf(const AArg: string): TRALServiceCommand;
    /// Installs the service (Windows) or writes the systemd unit (Linux).
    function Install: boolean;
    { Asks the running host to reload (OnReload), as SIGHUP or the service
      manager's parameter change do; a stop asked with it wins. }
    procedure RequestReload;
    /// Asks the running host to stop (as the service manager or a signal does).
    procedure RequestStop;
    { Does what the command line asks and returns True; False when the program
      was not started by the service manager and got no command (a VCL or LCL
      program then opens its window). On Linux, no command is the daemon. }
    function Run: boolean;
    /// Runs in the foreground until Ctrl+C (SIGINT/SIGTERM on Linux).
    procedure RunConsole;
    /// Asks the system to start the service.
    function StartService: boolean;
    /// Asks the system to stop the service.
    function StopService: boolean;
    /// Removes the service or the unit.
    function Uninstall: boolean;
  published
    /// Text of the service in the system's list.
    property Description: string read FDescription write FDescription;
    /// Name shown by the service manager ('' = ServiceName).
    property DisplayName: string read FDisplayName write FDisplayName;
    /// Lines about what the host does (installed, started, stopping...).
    property OnLog: TGetStrProc read FOnLog write FOnLog;
    /// SIGHUP on Linux, "paramchange" on Windows: reload the configuration.
    property OnReload: TNotifyEvent read FOnReload write FOnReload;
    /// The server is up.
    property OnStart: TNotifyEvent read FOnStart write FOnStart;
    /// The server stopped.
    property OnStop: TNotifyEvent read FOnStop write FOnStop;
    /// The server the host starts and stops.
    property Server: TRALServer read FServer write SetServer;
    /// Name of the service or the systemd unit.
    property ServiceName: string read FServiceName write FServiceName;
    /// Milliseconds a stop waits for running requests.
    property ShutdownTimeout: IntegerRAL read FShutdownTimeout write FShutdownTimeout default 30000;
    /// Arguments the installed service is started with (ExecStart, binary path).
    property StartArgs: string read FStartArgs write FStartArgs;
    /// Linux: folder of the unit file; empty = /etc/systemd/system.
    property UnitDir: string read FUnitDir write FUnitDir;
  end;

{ Sends a systemd notification ('READY=1', 'STOPPING=1', 'WATCHDOG=1'); False outside
  systemd. }
function RALSystemdNotify(const AState: string): boolean;

implementation

{$IFDEF RALWindows}
const
  /// The Windows library of the service API.
  cAdvapi = 'advapi32.dll';
  /// Full access to the service control manager.
  SC_MANAGER_ALL_ACCESS = $F003F;
  /// Full access to a service.
  SERVICE_ALL_ACCESS_ = $F01FF;
  /// A service that runs in its own process.
  SERVICE_WIN32_OWN_PROCESS_ = $10;
  /// A service started at boot.
  SERVICE_AUTO_START_ = 2;
  /// A start failure is logged and the boot goes on.
  SERVICE_ERROR_NORMAL_ = 1;
  /// Service state: stopped.
  SERVICE_STOPPED_ = 1;
  /// Service state: starting.
  SERVICE_START_PENDING_ = 2;
  /// Service state: stopping.
  SERVICE_STOP_PENDING_ = 3;
  /// Service state: running.
  SERVICE_RUNNING_ = 4;
  /// The service accepts stop.
  SERVICE_ACCEPT_STOP_ = 1;
  /// The service accepts system shutdown.
  SERVICE_ACCEPT_SHUTDOWN_ = 4;
  /// The service accepts parameter change (reload).
  SERVICE_ACCEPT_PARAMCHANGE_ = 8;
  /// Control: stop.
  SERVICE_CONTROL_STOP_ = 1;
  /// Control: report the status.
  SERVICE_CONTROL_INTERROGATE_ = 4;
  /// Control: the system shuts down.
  SERVICE_CONTROL_SHUTDOWN_ = 5;
  /// Control: the parameters changed.
  SERVICE_CONTROL_PARAMCHANGE_ = 6;
  { The exit code of a service that failed; the service-specific code says how
    (cServiceFailed) }
  ERROR_SERVICE_SPECIFIC_ERROR_ = 1066;
  /// Service-specific exit code: the server did not start, or the run raised.
  cServiceFailed = 1;
  /// The process was not started by the service control manager.
  ERROR_FAILED_SERVICE_CONTROLLER_CONNECT_ = 1063;
  /// ChangeServiceConfig2 level: the description.
  SERVICE_CONFIG_DESCRIPTION_ = 1;

type
  /// SERVICE_STATUS.
  TRALServiceStatus = record
    /// The service type.
    dwServiceType: DWORD;
    /// The state.
    dwCurrentState: DWORD;
    /// The controls accepted.
    dwControlsAccepted: DWORD;
    /// The exit code.
    dwWin32ExitCode: DWORD;
    /// The service-specific exit code.
    dwServiceSpecificExitCode: DWORD;
    /// Progress counter of a pending state.
    dwCheckPoint: DWORD;
    /// Milliseconds until the next report of a pending state.
    dwWaitHint: DWORD;
  end;
  /// SERVICE_TABLE_ENTRYW.
  TRALServiceTableEntry = record
    /// The service name.
    lpServiceName: PWideChar;
    /// Its ServiceMain.
    lpServiceProc: Pointer;
  end;
  /// SERVICE_DESCRIPTIONW.
  TRALServiceDescription = record
    /// The description.
    lpDescription: PWideChar;
  end;

/// The Windows OpenSCManagerW.
function OpenSCManagerW(AMachine, ADatabase: PWideChar; AAccess: DWORD): THandle; stdcall;
  external cAdvapi;
/// The Windows CreateServiceW.
function CreateServiceW(AManager: THandle; AName, ADisplay: PWideChar; AAccess, AType,
  AStart, AError: DWORD; APath, AGroup: PWideChar; ATag: Pointer; ADeps, AUser,
  APassword: PWideChar): THandle; stdcall; external cAdvapi;
/// The Windows OpenServiceW.
function OpenServiceW(AManager: THandle; AName: PWideChar; AAccess: DWORD): THandle; stdcall;
  external cAdvapi;
/// The Windows DeleteService.
function DeleteService(AService: THandle): BOOL; stdcall; external cAdvapi;
/// The Windows StartServiceW.
function StartServiceW(AService: THandle; AArgCount: DWORD; AArgs: Pointer): BOOL; stdcall;
  external cAdvapi;
/// The Windows ControlService.
function ControlService(AService: THandle; AControl: DWORD; var AStatus: TRALServiceStatus): BOOL;
  stdcall; external cAdvapi;
/// The Windows CloseServiceHandle.
function CloseServiceHandle(AHandle: THandle): BOOL; stdcall; external cAdvapi;
/// The Windows StartServiceCtrlDispatcherW.
function StartServiceCtrlDispatcherW(ATable: Pointer): BOOL; stdcall; external cAdvapi;
/// The Windows RegisterServiceCtrlHandlerExW.
function RegisterServiceCtrlHandlerExW(AName: PWideChar; AHandler, AContext: Pointer): THandle;
  stdcall; external cAdvapi;
/// The Windows SetServiceStatus.
function SetServiceStatus(AHandle: THandle; var AStatus: TRALServiceStatus): BOOL; stdcall;
  external cAdvapi;
/// The Windows ChangeServiceConfig2W.
function ChangeServiceConfig2W(AService: THandle; ALevel: DWORD; AInfo: Pointer): BOOL; stdcall;
  external cAdvapi;
{$ENDIF}

{$IFNDEF RALWindows}
type
  /// struct pollfd.
  TRALHostPollFd = record
    /// The descriptor.
    fd: Integer;
    /// The events asked for.
    events: SmallInt;
    /// The events that came.
    revents: SmallInt;
  end;

const
  /// POLLIN: data to read.
  cHostPollIn = 1;
  {$IFDEF FPC}
  { FD_CLOEXEC, 1 on every POSIX system: FPC 3.2 declares it only for the BSDs,
    not in BaseUnix on Linux }
  cHostFdCloExec = 1;
  {$ENDIF}

{$IFNDEF FPC}
/// The system poll.
function sys_poll(AFds: Pointer; ACount: Cardinal; ATimeout: Integer): Integer; cdecl;
  external libc name _PU + 'poll';
{$ENDIF}
{$ENDIF}

var
  /// The host of this process: a service manager or a signal reaches it.
  gHost: TRALServiceHost;
  {$IFNDEF RALWindows}
  { The pipe that wakes the host's wait: the host reads [0], Wake and the signal
    handler write [1] (non-blocking). Made once, never closed, so a signal that
    comes while a host is freed never writes into a reused descriptor. }
  gWakePipe: array[0..1] of Integer = (-1, -1);
  {$ENDIF}
  {$IFDEF RALWindows}
  /// The status handle of the running service.
  gStatusHandle: THandle;
  /// The status last reported.
  gStatus: TRALServiceStatus;
  /// The name of the running service.
  gName: WideString;
  /// Set by ServiceMain when the service manager started the service.
  gServiceEntered: boolean;
  /// The service-specific exit code reported with SERVICE_STOPPED (0 = none).
  gServiceError: DWORD;
  /// Wakes Run: ServiceMain was called, or the dispatcher ended without it.
  gServiceStart: TEvent;
  /// Wakes ServiceMain: the server stopped.
  gServiceEnd: TEvent;
  {$ENDIF}

{$IFDEF RALWindows}
/// Reports AState to the service control manager.
procedure ReportStatus(AState, AWaitHint: DWORD);
begin
  gStatus.dwServiceType := SERVICE_WIN32_OWN_PROCESS_;
  gStatus.dwCurrentState := AState;
  if AState = SERVICE_START_PENDING_ then
    gStatus.dwControlsAccepted := 0
  else
    gStatus.dwControlsAccepted := SERVICE_ACCEPT_STOP_ or SERVICE_ACCEPT_SHUTDOWN_ or
      SERVICE_ACCEPT_PARAMCHANGE_;
  gStatus.dwWin32ExitCode := 0;
  gStatus.dwServiceSpecificExitCode := 0;
  if (AState = SERVICE_STOPPED_) and (gServiceError <> 0) then
  begin
    gStatus.dwWin32ExitCode := ERROR_SERVICE_SPECIFIC_ERROR_;
    gStatus.dwServiceSpecificExitCode := gServiceError;
  end;
  gStatus.dwWaitHint := AWaitHint;
  if (AState = SERVICE_RUNNING_) or (AState = SERVICE_STOPPED_) then
    gStatus.dwCheckPoint := 0
  else
    Inc(gStatus.dwCheckPoint);
  if gStatusHandle <> 0 then
    SetServiceStatus(gStatusHandle, gStatus);
end;

/// Handles the controls the service control manager sends.
function ServiceHandler(AControl, AEventType: DWORD; AEventData, AContext: Pointer): DWORD; stdcall;
begin
  Result := 0; // NO_ERROR
  case AControl of
    SERVICE_CONTROL_STOP_, SERVICE_CONTROL_SHUTDOWN_:
    begin
      ReportStatus(SERVICE_STOP_PENDING_, gHost.ShutdownTimeout + 5000);
      gHost.RequestStop;
    end;
    SERVICE_CONTROL_PARAMCHANGE_:
      gHost.RequestReload;
    SERVICE_CONTROL_INTERROGATE_:
      SetServiceStatus(gStatusHandle, gStatus);
  else
    Result := 120; // ERROR_CALL_NOT_IMPLEMENTED
  end;
end;

{ The service entry point the dispatcher calls, on a thread Windows made: it
  only talks to the service manager, and the thread that called Run runs the
  server meanwhile. }
procedure ServiceMain(AArgCount: DWORD; AArgs: Pointer); stdcall;
begin
  gStatusHandle := RegisterServiceCtrlHandlerExW(PWideChar(gName), @ServiceHandler, nil);
  ReportStatus(SERVICE_START_PENDING_, 30000);
  gServiceEntered := True;
  gServiceStart.SetEvent;
  gServiceEnd.WaitFor(INFINITE);
  ReportStatus(SERVICE_STOPPED_, 0);
end;

type
  { Holds the process's connection to the service manager, which keeps its
    thread until the service stops: the thread that called Run stays free for
    the server, and for what other threads Synchronize to it while it stops. }
  TRALServiceDispatcher = class(TThread)
  private
    /// Why the dispatcher ended without the service (GetLastError).
    FError: DWORD;
  protected
    procedure Execute; override;
  end;

procedure TRALServiceDispatcher.Execute;
var
  vTable: array[0..1] of TRALServiceTableEntry;
begin
  vTable[0].lpServiceName := PWideChar(gName);
  vTable[0].lpServiceProc := @ServiceMain;
  vTable[1].lpServiceName := nil;
  vTable[1].lpServiceProc := nil;
  { returns when the service stopped; fails at once outside the SCM }
  if not StartServiceCtrlDispatcherW(@vTable) then
    FError := GetLastError;
  gServiceStart.SetEvent;
end;

/// Handles Ctrl+C and console close in console mode.
function ConsoleHandler(ACtrlType: DWORD): BOOL; stdcall;
begin
  Result := True;
  if gHost <> nil then
    gHost.RequestStop;
end;
{$ENDIF}

{$IFNDEF RALWindows}
/// Makes gWakePipe once; without it the host still reads the flags at every timeout.
procedure MakeWakePipe;
var
  {$IFDEF FPC}
  vFds: TFilDes;
  {$ELSE}
  vFds: TPipeDescriptors;
  {$ENDIF}
begin
  if gWakePipe[0] >= 0 then
    Exit;
  {$IFDEF FPC}
  if fpPipe(vFds) <> 0 then
    Exit;
  fpFcntl(vFds[1], F_SETFL, fpFcntl(vFds[1], F_GETFL) or O_NONBLOCK);
  fpFcntl(vFds[0], F_SETFD, cHostFdCloExec);
  fpFcntl(vFds[1], F_SETFD, cHostFdCloExec);
  gWakePipe[1] := vFds[1];
  gWakePipe[0] := vFds[0];
  {$ELSE}
  if pipe(vFds) <> 0 then
    Exit;
  fcntl(vFds.WriteDes, F_SETFL, fcntl(vFds.WriteDes, F_GETFL) or O_NONBLOCK);
  fcntl(vFds.ReadDes, F_SETFD, FD_CLOEXEC);
  fcntl(vFds.WriteDes, F_SETFD, FD_CLOEXEC);
  gWakePipe[1] := vFds.WriteDes;
  gWakePipe[0] := vFds.ReadDes;
  {$ENDIF}
end;

{ Only async-signal-safe work: a flag of its own per request (a SIGTERM right
  after a SIGHUP is not lost) and one write() to the pipe; everything else runs
  on the host's thread. }
procedure RALSignalHandler(ASignal: {$IFDEF FPC}cint{$ELSE}Integer{$ENDIF}); cdecl;
var
  vHost: TRALServiceHost;
begin
  vHost := gHost;
  if vHost = nil then
    Exit;
  if ASignal = SIGHUP then
    vHost.FReloadAsked := True
  else
    vHost.FStopAsked := True;
  vHost.Wake;
end;
{$ENDIF}

function RALSystemdNotify(const AState: string): boolean;
{$IFNDEF RALWindows}
var
  vPath, vMsg: AnsiString;
  vSock, vLen: Integer;
  {$IFDEF FPC}
  vAddr: TUnixSockAddr;
  {$ELSE}
  vAddr: sockaddr_un;
  {$ENDIF}
begin
  Result := False;
  vPath := AnsiString(GetEnvironmentVariable('NOTIFY_SOCKET'));
  if (vPath = '') or (Length(vPath) > 107) then
    Exit;
  {$IFDEF FPC}
  vSock := fpSocket(AF_UNIX, SOCK_DGRAM, 0);
  {$ELSE}
  vSock := socket(AF_UNIX, SOCK_DGRAM, 0);
  {$ENDIF}
  if vSock < 0 then
    Exit;
  try
    FillChar(vAddr, SizeOf(vAddr), 0);
    {$IFDEF FPC}
    vAddr.family := AF_UNIX;
    Move(vPath[1], vAddr.path[0], Length(vPath));
    { a leading at sign is the abstract namespace: a zero byte in front }
    if vPath[1] = '@' then
      vAddr.path[0] := #0;
    {$ELSE}
    vAddr.sun_family := AF_UNIX;
    Move(vPath[1], vAddr.sun_path[0], Length(vPath));
    if vPath[1] = '@' then
      FillChar(vAddr.sun_path[0], 1, 0); // a Byte from XE3 on, an AnsiChar in XE2
    {$ENDIF}
    vLen := 2 + Length(vPath);
    vMsg := AnsiString(AState);
    {$IFDEF FPC}
    Result := fpSendTo(vSock, PAnsiChar(vMsg), Length(vMsg), 0, PSockAddr(@vAddr), vLen) = Length(vMsg);
    {$ELSE}
    Result := sendto(vSock, PAnsiChar(vMsg)^, Length(vMsg), 0, PSockAddr(@vAddr)^, vLen) = Length(vMsg);
    {$ENDIF}
  finally
    {$IFDEF FPC}
    CloseSocket(vSock);
    {$ELSE}
    __close(vSock);
    {$ENDIF}
  end;
end;
{$ELSE}
begin
  Result := False;
end;
{$ENDIF}

{ TRALServiceHost }

constructor TRALServiceHost.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FShutdownTimeout := 30000;
  FServiceName := 'RALService';
  {$IFDEF RALWindows}
  FWakeEvent := TEvent.Create(nil, False, False, '');
  {$ENDIF}
end;

destructor TRALServiceHost.Destroy;
begin
  if gHost = Self then
    gHost := nil;
  {$IFDEF RALWindows}
  FreeAndNil(FWakeEvent);
  {$ENDIF}
  inherited;
end;

procedure TRALServiceHost.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited;
  if (Operation = opRemove) and (AComponent = FServer) then
    FServer := nil;
end;

procedure TRALServiceHost.SetServer(const AValue: TRALServer);
begin
  if FServer = AValue then
    Exit;
  if FServer <> nil then
    FServer.RemoveFreeNotification(Self);
  FServer := AValue;
  if FServer <> nil then
    FServer.FreeNotification(Self);
end;

procedure TRALServiceHost.Log(const AText: string);
begin
  if Assigned(FOnLog) then
    FOnLog(AText);
end;

class function TRALServiceHost.CommandOf(const AArg: string): TRALServiceCommand;
var
  vArg: string;
begin
  vArg := LowerCase(AArg);
  while (vArg <> '') and CharInSet(vArg[1], ['-', '/']) do
    Delete(vArg, 1, 1);
  if vArg = 'install' then
    Result := scInstall
  else if vArg = 'uninstall' then
    Result := scUninstall
  else if vArg = 'start' then
    Result := scStart
  else if vArg = 'stop' then
    Result := scStop
  else if vArg = 'console' then
    Result := scConsole
  else if vArg = 'run' then
    Result := scRun
  else
    Result := scNone;
end;

procedure TRALServiceHost.RequestReload;
begin
  FReloadAsked := True;
  Wake;
end;

procedure TRALServiceHost.RequestStop;
begin
  FStopAsked := True;
  Wake;
end;

procedure TRALServiceHost.Wake;
{$IFNDEF RALWindows}
var
  vByte: Byte;
{$ENDIF}
begin
  {$IFDEF RALWindows}
  FWakeEvent.SetEvent;
  {$ELSE}
  { a full pipe already holds a wake, and the host drains it at every wake; a
    write() that succeeds leaves errno alone }
  vByte := 1;
  if gWakePipe[1] >= 0 then
    {$IFDEF FPC}
    fpWrite(gWakePipe[1], vByte, 1);
    {$ELSE}
    __write(gWakePipe[1], @vByte, 1);
    {$ENDIF}
  {$ENDIF}
end;

function TRALServiceHost.WaitWake(ATimeout: Cardinal): boolean;
{$IFNDEF RALWindows}
var
  vPoll: TRALHostPollFd;
  vBuf: array[0..63] of Byte;
{$ENDIF}
begin
  {$IFDEF RALWindows}
  Result := FWakeEvent.WaitFor(ATimeout) = wrSignaled;
  {$ELSE}
  vPoll.fd := gWakePipe[0];
  vPoll.events := cHostPollIn;
  vPoll.revents := 0;
  // a signal that interrupts the wait (EINTR) is read in the flags all the same
  {$IFDEF FPC}
  Result := fpPoll(ppollfd(@vPoll), 1, ATimeout) > 0;
  if Result then
    fpRead(gWakePipe[0], vBuf, SizeOf(vBuf));
  {$ELSE}
  Result := sys_poll(@vPoll, 1, ATimeout) > 0;
  if Result then
    __read(gWakePipe[0], @vBuf, SizeOf(vBuf));
  {$ENDIF}
  {$ENDIF}
end;

procedure TRALServiceHost.StartServer;
begin
  if FServer = nil then
    raise ERALException.Create(ecServiceNoServer);
  FServer.Active := True;
  Log(Format('%s listening on port %d', [FServiceName, FServer.BoundPort]));
  if Assigned(FOnStart) then
    FOnStart(Self);
end;

procedure TRALServiceHost.StopServer;
begin
  if (FServer <> nil) and FServer.Active then
  begin
    Log(FServiceName + ' stopping');
    FServer.Shutdown(FShutdownTimeout);
  end;
  if Assigned(FOnStop) then
    FOnStop(Self);
end;

function TRALServiceHost.RunUntilStopped(ADaemon: boolean): boolean;
var
  vWatchdog: Int64;
  vWait: Cardinal;
begin
  Result := True;
  gHost := Self;
  {$IFNDEF RALWindows}
  MakeWakePipe;
  {$ENDIF}
  StartServer;
  {$IFDEF RALWindows}
  if ADaemon then
    ReportStatus(SERVICE_RUNNING_, 0);
  {$ENDIF}
  RALSystemdNotify('READY=1');
  { systemd's watchdog: pinged at half the interval it asks for }
  vWatchdog := StrToInt64Def(SysUtils.GetEnvironmentVariable('WATCHDOG_USEC'), 0) div 2000;
  if vWatchdog > 0 then
    vWait := vWatchdog
  else
    vWait := 1000;
  { the flags are read before each wait, so one asked before the run is not
    lost; a stop wins over a reload asked with it }
  repeat
    if FStopAsked then
      Break;
    if FReloadAsked then
    begin
      FReloadAsked := False;
      RALSystemdNotify('RELOADING=1');
      Log(FServiceName + ' reloading');
      if Assigned(FOnReload) then
        FOnReload(Self);
      RALSystemdNotify('READY=1');
    end
    else if (not WaitWake(vWait)) and (vWatchdog > 0) then
      RALSystemdNotify('WATCHDOG=1');
  until False;
  FStopAsked := False;
  FReloadAsked := False;
  RALSystemdNotify('STOPPING=1');
  StopServer;
end;

procedure TRALServiceHost.RunConsole;
begin
  gHost := Self;
  {$IFDEF RALWindows}
  SetConsoleCtrlHandler(@ConsoleHandler, True);
  {$ELSE}
  {$IFDEF FPC}
  fpSignal(SIGTERM, @RALSignalHandler);
  fpSignal(SIGINT, @RALSignalHandler);
  fpSignal(SIGHUP, @RALSignalHandler);
  {$ELSE}
  signal(SIGTERM, RALSignalHandler);
  signal(SIGINT, RALSignalHandler);
  signal(SIGHUP, RALSignalHandler);
  {$ENDIF}
  {$ENDIF}
  RunUntilStopped(False);
end;

{$IFNDEF RALWindows}
{ runs systemctl with AArgs; True on exit code 0 }
function Systemctl(const AArgs: string): boolean;
begin
  {$IFDEF FPC}
  Result := ExecuteProcess('/bin/systemctl', AArgs) = 0;
  {$ELSE}
  Result := _system(MarshaledAString(UTF8String('/bin/systemctl ' + AArgs))) = 0;
  {$ENDIF}
end;
{$ENDIF}

function ExePath: string;
begin
  Result := ExpandFileName(ParamStr(0));
end;

function TRALServiceHost.Install: boolean;
{$IFDEF RALWindows}
var
  vManager, vService: THandle;
  vPath, vDisplay, vDesc: WideString;
  vInfo: TRALServiceDescription;
begin
  Result := False;
  vManager := OpenSCManagerW(nil, nil, SC_MANAGER_ALL_ACCESS);
  if vManager = 0 then
  begin
    Log('install: no access to the service manager (run as administrator)');
    Exit;
  end;
  try
    vPath := '"' + WideString(ExePath) + '"';
    if FStartArgs <> '' then
      vPath := vPath + ' ' + WideString(FStartArgs);
    vDisplay := WideString(FDisplayName);
    if vDisplay = '' then
      vDisplay := WideString(FServiceName);
    gName := WideString(FServiceName);
    vService := CreateServiceW(vManager, PWideChar(gName), PWideChar(vDisplay),
      SERVICE_ALL_ACCESS_, SERVICE_WIN32_OWN_PROCESS_, SERVICE_AUTO_START_,
      SERVICE_ERROR_NORMAL_, PWideChar(vPath), nil, nil, nil, nil, nil);
    Result := vService <> 0;
    if Result then
    begin
      if FDescription <> '' then
      begin
        vDesc := WideString(FDescription);
        vInfo.lpDescription := PWideChar(vDesc);
        ChangeServiceConfig2W(vService, SERVICE_CONFIG_DESCRIPTION_, @vInfo);
      end;
      CloseServiceHandle(vService);
      Log(FServiceName + ' installed');
    end
    else
      Log('install failed: ' + SysErrorMessage(GetLastError));
  finally
    CloseServiceHandle(vManager);
  end;
end;
{$ELSE}
var
  vUnit: TStringList;
  vDir: string;
begin
  vDir := FUnitDir;
  if vDir = '' then
    vDir := '/etc/systemd/system';
  vUnit := TStringList.Create;
  try
    vUnit.Add('[Unit]');
    if FDescription <> '' then
      vUnit.Add('Description=' + FDescription)
    else
      vUnit.Add('Description=' + FServiceName);
    vUnit.Add('After=network.target');
    vUnit.Add('');
    vUnit.Add('[Service]');
    vUnit.Add('Type=notify');
    vUnit.Add('ExecStart=' + Trim(ExePath + ' ' + FStartArgs));
    vUnit.Add('ExecReload=/bin/kill -HUP $MAINPID');
    vUnit.Add('Restart=on-failure');
    vUnit.Add('TimeoutStopSec=' + IntToStr(FShutdownTimeout div 1000 + 10));
    vUnit.Add('');
    vUnit.Add('[Install]');
    { a user unit (~/.config/systemd/user) has no multi-user.target }
    if Pos('/systemd/user', vDir) > 0 then
      vUnit.Add('WantedBy=default.target')
    else
      vUnit.Add('WantedBy=multi-user.target');
    try
      vUnit.SaveToFile(IncludeTrailingPathDelimiter(vDir) + FServiceName + '.service');
      Result := True;
      Log(Format('%s.service written to %s; run: systemctl daemon-reload && systemctl enable --now %s',
        [FServiceName, vDir, FServiceName]));
    except
      on E: Exception do
      begin
        Result := False;
        Log('install failed: ' + E.Message);
      end;
    end;
  finally
    vUnit.Free;
  end;
end;
{$ENDIF}

function TRALServiceHost.Uninstall: boolean;
{$IFDEF RALWindows}
var
  vManager, vService: THandle;
begin
  Result := False;
  vManager := OpenSCManagerW(nil, nil, SC_MANAGER_ALL_ACCESS);
  if vManager = 0 then
    Exit;
  try
    gName := WideString(FServiceName);
    vService := OpenServiceW(vManager, PWideChar(gName), SERVICE_ALL_ACCESS_);
    if vService = 0 then
      Exit;
    try
      Result := DeleteService(vService);
      if Result then
        Log(FServiceName + ' uninstalled');
    finally
      CloseServiceHandle(vService);
    end;
  finally
    CloseServiceHandle(vManager);
  end;
end;
{$ELSE}
var
  vDir: string;
begin
  vDir := FUnitDir;
  if vDir = '' then
    vDir := '/etc/systemd/system';
  Result := DeleteFile(IncludeTrailingPathDelimiter(vDir) + FServiceName + '.service');
  if Result then
    Log(FServiceName + '.service removed');
end;
{$ENDIF}

function TRALServiceHost.StartService: boolean;
{$IFDEF RALWindows}
var
  vManager, vService: THandle;
begin
  Result := False;
  vManager := OpenSCManagerW(nil, nil, SC_MANAGER_ALL_ACCESS);
  if vManager = 0 then
    Exit;
  try
    gName := WideString(FServiceName);
    vService := OpenServiceW(vManager, PWideChar(gName), SERVICE_ALL_ACCESS_);
    if vService = 0 then
      Exit;
    try
      Result := StartServiceW(vService, 0, nil);
    finally
      CloseServiceHandle(vService);
    end;
  finally
    CloseServiceHandle(vManager);
  end;
end;
{$ELSE}
begin
  Result := Systemctl('start ' + FServiceName);
end;
{$ENDIF}

function TRALServiceHost.StopService: boolean;
{$IFDEF RALWindows}
var
  vManager, vService: THandle;
  vStatus: TRALServiceStatus;
begin
  Result := False;
  vManager := OpenSCManagerW(nil, nil, SC_MANAGER_ALL_ACCESS);
  if vManager = 0 then
    Exit;
  try
    gName := WideString(FServiceName);
    vService := OpenServiceW(vManager, PWideChar(gName), SERVICE_ALL_ACCESS_);
    if vService = 0 then
      Exit;
    try
      Result := ControlService(vService, SERVICE_CONTROL_STOP_, vStatus);
    finally
      CloseServiceHandle(vService);
    end;
  finally
    CloseServiceHandle(vManager);
  end;
end;
{$ELSE}
begin
  Result := Systemctl('stop ' + FServiceName);
end;
{$ENDIF}

{$IFDEF RALWindows}
function TRALServiceHost.RunService: boolean;
var
  vDispatcher: TRALServiceDispatcher;
begin
  Result := True;
  gHost := Self;
  gName := WideString(FServiceName);
  gServiceEntered := False;
  gServiceError := 0;
  gServiceStart := TEvent.Create(nil, True, False, '');
  gServiceEnd := TEvent.Create(nil, True, False, '');
  vDispatcher := TRALServiceDispatcher.Create(False);
  try
    gServiceStart.WaitFor(INFINITE);
    if gServiceEntered then
      try
        RunUntilStopped(True);
      except
        on E: Exception do
        begin
          { reported as an error: with code 0 the service manager would take
            it for a normal stop }
          gServiceError := cServiceFailed;
          Log('service failed: ' + E.Message);
        end;
      end;
  finally
    // ServiceMain reports the stop and returns, and the dispatcher with it
    gServiceEnd.SetEvent;
    vDispatcher.WaitFor;
    if not gServiceEntered then
      Result := vDispatcher.FError <> ERROR_FAILED_SERVICE_CONTROLLER_CONNECT_;
    vDispatcher.Free;
    FreeAndNil(gServiceEnd);
    FreeAndNil(gServiceStart);
  end;
end;
{$ENDIF}

function TRALServiceHost.Run: boolean;
begin
  Result := True;
  case CommandOf(ParamStr(1)) of
    scInstall: Install;
    scUninstall: Uninstall;
    scStart: StartService;
    scStop: StopService;
    scConsole, scRun: RunConsole;
  else
    {$IFDEF RALWindows}
    Result := RunService;
    {$ELSE}
    { under systemd (or any supervisor) the daemon is the foreground process }
    RunConsole;
    {$ENDIF}
  end;
end;

end.
