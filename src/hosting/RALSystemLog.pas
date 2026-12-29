{ Sends lines to the system's log: syslog (the journal under systemd) on
  Linux and macOS, the Event Log on Windows. Linked to a TRALLogPlugin it
  writes the request lines; the service host's OnLog and the application
  use Write or WriteText directly. }
unit RALSystemLog;

{$I ..\core\PascalRAL.inc}

interface

uses
  Classes, SysUtils, SyncObjs,
  RALTypes, RALCustomObjects, RALRequest, RALObservability;

type
  /// How serious a line is (syslog's levels; the Event Log has three).
  TRALSystemLogLevel = (sllDebug, sllInfo, sllNotice, sllWarning, sllError, sllCritical);

  { A source of the system log. Ident names the program in syslog and the
    source in the Event Log (an unregistered source still writes; the viewer
    then shows a note before the text). }
  TRALSystemLog = class(TRALComponent)
  private
    FIdent: string;
    FLevel: TRALSystemLogLevel;
    /// Guards opening, closing and writing.
    FLock: TCriticalSection;
    FLogPlugin: TRALLogPlugin;
    /// Whether the log is open.
    FOpened: boolean;
    {$IFDEF RALWindows}
    /// The event source handle (Windows).
    FHandle: THandle;
    {$ENDIF}
    FRequestLevel: TRALSystemLogLevel;

    procedure SetIdent(const AValue: string);
    procedure SetLogPlugin(const AValue: TRALLogPlugin);
  protected
    /// Closes the log when it is open.
    procedure CloseLog;
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    /// Opens the log when it is closed.
    procedure OpenLog;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    /// Writes AText at ALevel; lines below Level are dropped.
    procedure Write(ALevel: TRALSystemLogLevel; const AText: string);
    { The TRALOnLogLevelLine of a log plugin: the level of the line in the system
      log; a llInfo request line goes at RequestLevel. }
    procedure WriteLogLine(Sender: TObject; ARequest: TRALRequest;
      ALevel: TRALLogLevel; const ALine: StringRAL);
    /// The TRALOnLogLine of a log plugin: a 5xx is an error, a 4xx a warning.
    procedure WriteRequestLine(Sender: TObject; ARequest: TRALRequest;
      const ALine: StringRAL);
    /// Writes AText at the Level (a TGetStrProc: the service host's OnLog).
    procedure WriteText(const AText: string);
  published
    /// The program's name in syslog, the source in the Event Log.
    property Ident: string read FIdent write SetIdent;
    /// Lines below this level are not written.
    property Level: TRALSystemLogLevel read FLevel write FLevel default sllInfo;
    /// The plugin whose lines go to the system log (sets its OnLogLevel).
    property LogPlugin: TRALLogPlugin read FLogPlugin write SetLogPlugin;
    /// The level of a llInfo request line (one answered below 400).
    property RequestLevel: TRALSystemLogLevel read FRequestLevel write FRequestLevel default sllInfo;
  end;

implementation

{$IFDEF RALWindows}
const
  /// The Windows library of the event log.
  cAdvapi = 'advapi32.dll';
  /// Event log type: error.
  EVENTLOG_ERROR_TYPE_ = 1;
  /// Event log type: warning.
  EVENTLOG_WARNING_TYPE_ = 2;
  /// Event log type: information.
  EVENTLOG_INFORMATION_TYPE_ = 4;

/// Opens an event log source (Windows).
function RegisterEventSourceW(AServer, ASource: PWideChar): THandle; stdcall; external cAdvapi;
/// Closes an event log source (Windows).
function DeregisterEventSource(AHandle: THandle): LongBool; stdcall; external cAdvapi;
/// Writes an entry to the event log (Windows).
function ReportEventW(AHandle: THandle; AType, ACategory: Word; AEventID: Cardinal;
  AUserSid: Pointer; ANumStrings: Word; ADataSize: Cardinal; AStrings: Pointer;
  AData: Pointer): LongBool; stdcall; external cAdvapi;
{$ELSE}
const
  {$IFDEF FPC}
  /// The C library, for syslog.
  cLibC = 'c';
  {$ELSE}
  /// The C library, for syslog.
  cLibC = 'libc.so.6';
  {$ENDIF}
  /// openlog option: write the process id.
  LOG_PID_ = $01;
  /// syslog facility: system daemons.
  LOG_DAEMON_ = 3 shl 3;
  /// The syslog priority of each level.
  cSyslogPriority: array[TRALSystemLogLevel] of Integer = (7, 6, 5, 4, 3, 2);

/// libc openlog.
procedure libc_openlog(AIdent: PAnsiChar; AOption, AFacility: Integer); cdecl; external cLibC name 'openlog';
/// libc closelog.
procedure libc_closelog; cdecl; external cLibC name 'closelog';
/// libc syslog, with a %s format.
procedure libc_syslog(APriority: Integer; AFormat: PAnsiChar; AText: PAnsiChar); cdecl; external cLibC name 'syslog';
{$ENDIF}

{ TRALSystemLog }

constructor TRALSystemLog.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FLock := TCriticalSection.Create;
  FIdent := ChangeFileExt(ExtractFileName(ParamStr(0)), '');
  FLevel := sllInfo;
  FRequestLevel := sllInfo;
end;

destructor TRALSystemLog.Destroy;
begin
  SetLogPlugin(nil);
  CloseLog;
  FreeAndNil(FLock);
  inherited;
end;

procedure TRALSystemLog.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited;
  if (Operation = opRemove) and (AComponent = FLogPlugin) then
    FLogPlugin := nil;
end;

procedure TRALSystemLog.SetIdent(const AValue: string);
begin
  if AValue = FIdent then
    Exit;
  CloseLog;
  FIdent := AValue;
end;

procedure TRALSystemLog.SetLogPlugin(const AValue: TRALLogPlugin);
begin
  if FLogPlugin = AValue then
    Exit;
  if FLogPlugin <> nil then
  begin
    FLogPlugin.OnLogLevel := nil;
    FLogPlugin.RemoveFreeNotification(Self);
  end;
  FLogPlugin := AValue;
  if FLogPlugin <> nil then
  begin
    FLogPlugin.FreeNotification(Self);
    FLogPlugin.OnLogLevel := {$IFDEF FPC}@{$ENDIF}WriteLogLine;
  end;
end;

{$IFNDEF RALWindows}
var
  /// Syslog keeps the pointer it gets: the text lives as long as the process.
  gIdent: AnsiString;
{$ENDIF}

procedure TRALSystemLog.OpenLog;
begin
  if FOpened then
    Exit;
  {$IFDEF RALWindows}
  FHandle := RegisterEventSourceW(nil, PWideChar(WideString(FIdent)));
  FOpened := FHandle <> 0;
  {$ELSE}
  gIdent := AnsiString(FIdent);
  libc_openlog(PAnsiChar(gIdent), LOG_PID_, LOG_DAEMON_);
  FOpened := True;
  {$ENDIF}
end;

procedure TRALSystemLog.CloseLog;
begin
  if not FOpened then
    Exit;
  {$IFDEF RALWindows}
  DeregisterEventSource(FHandle);
  FHandle := 0;
  {$ELSE}
  libc_closelog;
  {$ENDIF}
  FOpened := False;
end;

procedure TRALSystemLog.Write(ALevel: TRALSystemLogLevel; const AText: string);
{$IFDEF RALWindows}
var
  vText: WideString;
  vPtr: PWideChar;
  vType: Word;
{$ELSE}
var
  vText: AnsiString;
{$ENDIF}
begin
  if (ALevel < FLevel) or (AText = '') then
    Exit;
  FLock.Acquire;
  try
    OpenLog;
    if not FOpened then
      Exit;
    {$IFDEF RALWindows}
    case ALevel of
      sllWarning: vType := EVENTLOG_WARNING_TYPE_;
      sllError, sllCritical: vType := EVENTLOG_ERROR_TYPE_;
    else
      vType := EVENTLOG_INFORMATION_TYPE_;
    end;
    vText := WideString(AText);
    vPtr := PWideChar(vText);
    ReportEventW(FHandle, vType, 0, 0, nil, 1, 0, @vPtr, nil);
    {$ELSE}
    vText := {$IFDEF FPC}AnsiString(AText){$ELSE}UTF8Encode(AText){$ENDIF};
    libc_syslog(LOG_DAEMON_ or cSyslogPriority[ALevel], '%s', PAnsiChar(vText));
    {$ENDIF}
  finally
    FLock.Release;
  end;
end;

procedure TRALSystemLog.WriteText(const AText: string);
begin
  Write(FLevel, AText);
end;

procedure TRALSystemLog.WriteLogLine(Sender: TObject; ARequest: TRALRequest;
  ALevel: TRALLogLevel; const ALine: StringRAL);
var
  vLevel: TRALSystemLogLevel;
begin
  case ALevel of
    llNone: Exit;
    llCritical: vLevel := sllCritical;
    llError: vLevel := sllError;
    llWarning: vLevel := sllWarning;
    llInfo:
      if ARequest <> nil then
        vLevel := FRequestLevel
      else
        vLevel := sllInfo;
  else
    vLevel := sllDebug;
  end;
  Write(vLevel, string(ALine));
end;

procedure TRALSystemLog.WriteRequestLine(Sender: TObject; ARequest: TRALRequest;
  const ALine: StringRAL);
var
  vLevel: TRALSystemLogLevel;
begin
  vLevel := FRequestLevel;
  if ARequest <> nil then
  begin
    if ARequest.ResponseStatus >= 500 then
      vLevel := sllError
    else if ARequest.ResponseStatus >= 400 then
      vLevel := sllWarning;
  end;
  Write(vLevel, string(ALine));
end;

end.
