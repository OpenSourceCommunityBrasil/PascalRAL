{ Observability plugins: a log line per request (TRALLogPlugin), the W3C trace
  context (TRALTracePlugin), Prometheus metrics (TRALMetricsPlugin) and health
  routes (TRALHealthPlugin). Each one is a component linked to the server; none
  of them changes the answer of a route. }
unit RALObservability;

{$I ..\..\core\PascalRAL.inc}

interface

uses
  Classes, SysUtils, SyncObjs, DateUtils,
  RALTypes, RALConsts, RALTools, RALMIMETypes, RALPlugin, RALRequest, RALResponse,
  RALRoutes, RALJson, RALClient, RALParams;

const
  /// Priority of the log: before every other plugin, so it sees every request.
  RALPriorityLog = 990;
  /// Priority of the trace: right after the log, so the log line has the trace id.
  RALPriorityTrace = 985;
  /// TRALLogPlugin.MaxQueuedSize by default: 8 MB of lines waiting for the writer.
  RALLogDefaultMaxQueuedSize = 8388608;

type
  /// Format of a log line.
  TRALLogFormat = (
    /// Apache common: host ident user [date] "request" status bytes
    lfCommon,
    /// Apache combined: common plus "referer" "user agent"
    lfCombined,
    /// One JSON object per line, for Loki, ELK and the like
    lfJSON,
    /// Date, level and text, to be read by people: 'date [   ERROR] text'
    lfText);

  { How serious a line is, the most serious first. As the Level of a log it
    writes that level and the ones before it; llNone writes nothing. }
  TRALLogLevel = (llNone, llCritical, llError, llWarning, llInfo, llVerbose, llDebug);

  /// A log line is ready; ALine is the text of the format, without the line break.
  TRALOnLogLine = procedure(Sender: TObject; ARequest: TRALRequest;
    const ALine: StringRAL) of object;

  { A log line is ready, with its level. ARequest is nil for a line the
    application wrote with TRALLogPlugin.Log. }
  TRALOnLogLevelLine = procedure(Sender: TObject; ARequest: TRALRequest;
    ALevel: TRALLogLevel; const ALine: StringRAL) of object;

  { The level of the line of ARequest, before it is written: ALevel comes as the
    status says (5xx llError, 4xx llWarning, else llInfo); llNone drops the line. }
  TRALOnLogRequestLevel = procedure(Sender: TObject; ARequest: TRALRequest;
    var ALevel: TRALLogLevel) of object;

  { What a log line needs from a request, taken when the request arrives: the
    server clears the request params before the answer goes out. }
  TRALLogSnapshot = class
  public
    /// The decoded request body, up to MaxBodyLog bytes (LogBodies).
    Body: StringRAL;
    /// The request headers as a JSON object, redacted (LogHeaders).
    Headers: StringRAL;
    /// The Referer header.
    Referer: StringRAL;
    /// The authenticated user, or '-'.
    User: StringRAL;
    /// The User-Agent header.
    UserAgent: StringRAL;
  end;

  { Where the lines of a TRALLogPlugin go (the OnLog event, the console, a file
    with rotation), and its settings. Counted by reference: a request finishes
    after the plugin may have gone (a form frees its components in any order),
    and the finish handler is a method of the sink, not of the plugin. A
    request only queues its line: a thread of the sink writes the console and
    the file, so no request waits for either (a console paused by a selection
    on Windows stalls the log, never the server). }
  TRALLogSink = class
  private
    /// Writes the lines to the console.
    FConsole: boolean;
    /// Lines lost: past FMaxQueued, or in a write that failed.
    FDropped: Int64RAL;
    /// Log file; empty writes none.
    FFileName: string;
    /// Milliseconds the lines may wait in the queue; 0 writes them at once.
    FFlushInterval: IntegerRAL;
    /// Text or JSON lines.
    FFormat: TRALLogFormat;
    /// The least serious level written.
    FLevel: TRALLogLevel;
    /// Serialises the queue, the settings and the snapshots.
    FLock: TCriticalSection;
    /// Logs the bodies, up to FMaxBodyLog.
    FLogBodies: boolean;
    /// Logs the headers.
    FLogHeaders: boolean;
    /// Bytes of a body logged.
    FMaxBodyLog: IntegerRAL;
    /// Rotated files kept.
    FMaxFiles: IntegerRAL;
    /// Bytes the queue may hold; 0 = no limit.
    FMaxQueued: IntegerRAL;
    /// Bytes of the file before it rotates; 0 = no limit.
    FMaxSize: Int64RAL;
    /// Event that receives each line.
    FOnLog: TRALOnLogLine;
    /// Event that receives each line with its level.
    FOnLogLevel: TRALOnLogLevelLine;
    /// Event that changes the level of a request line.
    FOnRequestLevel: TRALOnLogRequestLevel;
    /// The plugin; nil once it went away.
    FOwner: TObject;
    /// Lines waiting for the writer, each ended by #10; FQueueLen bytes used.
    FQueue: StringRAL;
    /// Bytes of FQueue in use.
    FQueueLen: IntegerRAL;
    /// Header and field names whose values are hidden.
    FRedact: TStringList;
    /// Holders of the sink; the last one frees it.
    FReferences: IntegerRAL;
    /// FFileName changed: the writer closes the file it has open.
    FReopen: boolean;
    /// Starts a new file every day.
    FRotateDaily: boolean;
    /// What each request in flight carried, by its address.
    FSnapshots: TStringList;
    /// The open log file; only the writer thread touches it.
    FStream: TFileStream;
    /// Day FStream was opened, for daily rotation.
    FStreamDay: IntegerRAL;
    /// Wakes the writer: lines to write, or the end.
    FWake: TEvent;
    /// The thread that writes the console and the file, made by the first line.
    FWriter: TThread;

    { Writer thread: opens (or rotates) the file AFileName for lines written
      now, closing first the one open when AReopen. }
    procedure OpenFile(const AFileName: string; AReopen: boolean);
    /// Writer thread: moves name.log to name.1.log and so on, keeping MaxFiles.
    procedure Rotate(const AFileName: string);
    /// Takes the snapshot of ARequest out of the list, or nil.
    function TakeSnapshot(ARequest: TRALRequest): TRALLogSnapshot;
    { Writer thread: takes the lines queued and writes them out; False when
      there were none. }
    function WriteQueued: boolean;
  public
    /// A sink of AOwner, held once.
    constructor Create(AOwner: TObject);
    destructor Destroy; override;

    /// One more user; Release drops it and the last frees the sink.
    procedure AddRef;
    { The line of a finished request; ASnapshot is what the request carried.
      The Apache formats have no place for ALevel. }
    function FormatLine(ARequest: TRALRequest; ASnapshot: TRALLogSnapshot;
      ALevel: TRALLogLevel): StringRAL;
    { The line of a message of the application: an object in lfJSON, else as in
      lfText. }
    function FormatMessage(ALevel: TRALLogLevel; const AMessage: StringRAL): StringRAL;
    /// Whether Level lets a line of ALevel through.
    function IsWritten(ALevel: TRALLogLevel): boolean;
    /// Keeps what the line of ARequest needs; called when the request arrives.
    procedure Keep(ARequest: TRALRequest);
    /// Adds the decoded body to the snapshot of ARequest (LogBodies).
    procedure KeepBody(ARequest: TRALRequest);
    /// Drops a user; the last one frees the sink.
    procedure Release;
    /// The finish handler: writes the line and drops the reference of the request.
    procedure RequestDone(ARequest: TRALRequest);
    /// The level of the line of a finished request.
    function RequestLevel(ARequest: TRALRequest): TRALLogLevel;
    { Writes ALine: fires the events, then queues the line for the console and
      the file, which the writer thread writes. }
    procedure Write(ARequest: TRALRequest; ALevel: TRALLogLevel; const ALine: StringRAL);
  end;

  { One line per request, written when the answer is ready (status, bytes and
    duration known), and the application's own messages (Log), each with a level
    that Level filters. Headers named in RedactHeaders appear as '***'. }
  TRALLogPlugin = class(TRALPlugin)
  private
    FRedactHeaders: TStrings;
    /// Where the lines go, shared with the requests in flight.
    FSink: TRALLogSink;

    function GetConsole: boolean;
    function GetDroppedLines: Int64RAL;
    function GetFileName: string;
    function GetFlushInterval: IntegerRAL;
    function GetFormat: TRALLogFormat;
    function GetLevel: TRALLogLevel;
    function GetLogBodies: boolean;
    function GetLogHeaders: boolean;
    function GetMaxBodyLog: IntegerRAL;
    function GetMaxFiles: IntegerRAL;
    function GetMaxFileSize: Int64RAL;
    function GetMaxQueuedSize: IntegerRAL;
    function GetOnLog: TRALOnLogLine;
    function GetOnLogLevel: TRALOnLogLevelLine;
    function GetOnRequestLevel: TRALOnLogRequestLevel;
    function GetRotateDaily: boolean;
    /// Copies Redact to the sink.
    procedure RedactChanged(Sender: TObject);
    procedure SetConsole(const AValue: boolean);
    procedure SetFileName(const AValue: string);
    procedure SetFlushInterval(const AValue: IntegerRAL);
    procedure SetFormat(const AValue: TRALLogFormat);
    procedure SetLevel(const AValue: TRALLogLevel);
    procedure SetLogBodies(const AValue: boolean);
    procedure SetLogHeaders(const AValue: boolean);
    procedure SetMaxBodyLog(const AValue: IntegerRAL);
    procedure SetMaxFiles(const AValue: IntegerRAL);
    procedure SetMaxFileSize(const AValue: Int64RAL);
    procedure SetMaxQueuedSize(const AValue: IntegerRAL);
    procedure SetOnLog(const AValue: TRALOnLogLine);
    procedure SetOnLogLevel(const AValue: TRALOnLogLevelLine);
    procedure SetOnRequestLevel(const AValue: TRALOnLogRequestLevel);
    procedure SetRedactHeaders(const AValue: TStrings);
    procedure SetRotateDaily(const AValue: boolean);
  protected
    class function DefaultPriority: IntegerRAL; override;
    function Phases: TRALPluginPhases; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    { Writes a message of the application at ALevel, where and as the request
      lines go; nothing when Level leaves ALevel out. Any thread may call it, in
      or out of a request, and with no server linked. }
    procedure Log(ALevel: TRALLogLevel; const AMessage: StringRAL); overload;
    /// The same, with the arguments of a SysUtils.Format, only run if it is written.
    procedure Log(ALevel: TRALLogLevel; const AFormat: string;
      const AArgs: array of const); overload;
    procedure ProcessRequest(ARequest: TRALRequest; AResponse: TRALResponse;
      var AHandled: boolean); override;
    procedure ValidateRequest(ARequest: TRALRequest; AResponse: TRALResponse); override;

    { Lines the console and the file never got: queued past MaxQueuedSize, or in
      a write that failed (a full disk, a file another process locked). }
    property DroppedLines: Int64RAL read GetDroppedLines;
  published
    { Writes each line to the console (standard output) too, from the log's own
      thread: a request never waits for the console. }
    property Console: boolean read GetConsole write SetConsole default False;
    /// File the lines go to; empty = none. Rotated by MaxFileSize and RotateDaily.
    property FileName: string read GetFileName write SetFileName;
    /// Format of the lines.
    property Format: TRALLogFormat read GetFormat write SetFormat default lfCommon;
    { The least serious level written: llWarning writes critical, error and
      warning lines. A request line is an error on a 5xx, a warning on a 4xx and
      info otherwise (OnRequestLevel changes it); llNone turns the log off. }
    property Level: TRALLogLevel read GetLevel write SetLevel default llInfo;
    /// JSON lines carry the request body, up to MaxBodyLog bytes.
    property LogBodies: boolean read GetLogBodies write SetLogBodies default False;
    /// JSON lines carry the request headers (RedactHeaders hidden).
    property LogHeaders: boolean read GetLogHeaders write SetLogHeaders default False;
    /// Most bytes of a body LogBodies writes.
    property MaxBodyLog: IntegerRAL read GetMaxBodyLog write SetMaxBodyLog default 1024;
    /// Rotated files kept (name.1.log ...).
    property MaxFiles: IntegerRAL read GetMaxFiles write SetMaxFiles default 7;
    { Milliseconds the lines wait before the log's thread writes them, all in
      one write: at most FlushInterval, or until 64 KB wait, or the plugin goes.
      0, the default, writes them as soon as they come, as many as came while
      the thread was writing. A request never writes the file itself. }
    property FlushInterval: IntegerRAL read GetFlushInterval write SetFlushInterval default 0;
    /// Bytes from which the file rotates; 0 = no limit.
    property MaxFileSize: Int64RAL read GetMaxFileSize write SetMaxFileSize;
    { Bytes of lines that may wait for the log's thread (8 MB): with the
      console or the disk stalled, a line past it is dropped and counted in
      DroppedLines instead of holding memory. 0 = no limit. }
    property MaxQueuedSize: IntegerRAL read GetMaxQueuedSize write SetMaxQueuedSize
      default RALLogDefaultMaxQueuedSize;
    { Fired for each line, on the thread that served the request, outside the
      log's lock: requests of other threads may fire it at the same time }
    property OnLog: TRALOnLogLine read GetOnLog write SetOnLog;
    /// As OnLog, fired right after it, with the level of the line.
    property OnLogLevel: TRALOnLogLevelLine read GetOnLogLevel write SetOnLogLevel;
    { Changes the level of a request line before it is written, on the thread
      that served the request: a slow answer made a warning, say. }
    property OnRequestLevel: TRALOnLogRequestLevel read GetOnRequestLevel
      write SetOnRequestLevel;
    /// Headers written as '***'.
    property RedactHeaders: TStrings read FRedactHeaders write SetRedactHeaders;
    /// Rotates the file when the day changes.
    property RotateDaily: boolean read GetRotateDaily write SetRotateDaily default False;
  end;

  /// A finished span of TRALTracePlugin.
  TRALTraceSpan = record
    /// Microseconds since the Unix epoch.
    EndUnixMicro: Int64RAL;
    /// HTTP method.
    Method: StringRAL;
    /// Span name: method and route.
    Name: StringRAL;
    /// Span of the caller, from traceparent; empty for a root.
    ParentSpanId: StringRAL;
    /// Id of the span.
    SpanId: StringRAL;
    /// Microseconds since the Unix epoch.
    StartUnixMicro: Int64RAL;
    /// Status of the answer.
    StatusCode: IntegerRAL;
    /// Id of the trace.
    TraceId: StringRAL;
  end;

  /// A span of a request ended (ASpan is the server span).
  TRALOnTraceSpan = procedure(Sender: TObject; const ASpan: TRALTraceSpan) of object;

  { The spans of a TRALTracePlugin: those in flight, by request, and those
    waiting for the export. Counted by reference like TRALLogSink, and the
    finish handler is its method. }
  TRALTraceCollector = class
  private
    /// Spans are queued for ExportURL.
    FExport: boolean;
    /// Guards the states and the queue.
    FLock: TCriticalSection;
    /// Event that receives each finished span.
    FOnSpan: TRALOnTraceSpan;
    /// The plugin; nil once it went away.
    FOwner: TObject;
    /// Finished spans waiting for the export.
    FPending: TList;
    /// Holders of the collector; the last one frees it.
    FReferences: IntegerRAL;
    /// Spans of the requests in flight, by their address.
    FStates: TStringList;
  public
    /// A collector of AOwner, held once.
    constructor Create(AOwner: TObject);
    destructor Destroy; override;

    /// One more user; Release drops it and the last frees the collector.
    procedure AddRef;
    /// Keeps the span AObject (a TRALTraceState) of ARequest until it finishes.
    procedure Keep(ARequest: TRALRequest; AObject: TObject);
    /// Drops a user; the last one frees the collector.
    procedure Release;
    /// The finish handler: ends the span of ARequest and drops its reference.
    procedure RequestDone(ARequest: TRALRequest);
    /// The spans waiting for the export (the caller frees the list and them).
    function TakePending: TList;
  end;

  { The W3C trace context (traceparent, tracestate): reads it from the request
    or starts a trace, puts the trace id in TRALRequest.TraceId (the log and the
    problem details carry it), answers traceresponse, and makes a TRALClient
    called from the handler carry the trace on. With ExportURL, the spans go to
    an OpenTelemetry collector (OTLP/HTTP, JSON) in batches, from a thread. }
  TRALTracePlugin = class(TRALPlugin)
  private
    /// The spans, shared with the requests in flight.
    FCollector: TRALTraceCollector;
    FExportEngine: StringRAL;
    /// Thread that sends the spans to ExportURL.
    FExporter: TThread;
    FExportInterval: IntegerRAL;
    FExportURL: StringRAL;
    FServiceName: StringRAL;

    function GetOnSpan: TRALOnTraceSpan;
    procedure SetExportURL(const AValue: StringRAL);
    procedure SetOnSpan(const AValue: TRALOnTraceSpan);
  protected
    class function DefaultPriority: IntegerRAL; override;
    function Phases: TRALPluginPhases; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    { Sends the pending spans to ExportURL now; the thread calls it every
      ExportInterval. }
    procedure Flush;
    procedure ServerActivating; override;
    procedure ServerDeactivating; override;
    procedure ValidateRequest(ARequest: TRALRequest; AResponse: TRALResponse); override;
  published
    /// Engine of the TRALClient that exports (empty = the first registered).
    property ExportEngine: StringRAL read FExportEngine write FExportEngine;
    /// Milliseconds between two exports.
    property ExportInterval: IntegerRAL read FExportInterval write FExportInterval default 5000;
    { OTLP/HTTP endpoint of a collector ('http://collector:4318/v1/traces');
      empty = no export (OnSpan only). }
    property ExportURL: StringRAL read FExportURL write SetExportURL;
    /// Fired for each finished server span, on the thread that served the request.
    property OnSpan: TRALOnTraceSpan read GetOnSpan write SetOnSpan;
    /// service.name of the exported spans.
    property ServiceName: StringRAL read FServiceName write FServiceName;
  end;

  { The numbers of a TRALMetricsPlugin, counted by reference like TRALLogSink:
    requests by method, route and status, the duration histogram by method and
    route, the phase histogram (PhaseTimes) and the requests in flight. }
  TRALMetricsRegistry = class
  private
    /// Upper bounds of the duration histogram, in seconds.
    FBuckets: array of Double;
    /// Request counters by route, method and status.
    FCounts: TStringList;
    /// Duration histograms by route and method.
    FDurations: TStringList;
    /// Requests being answered.
    FInFlight: IntegerRAL;
    /// Guards the counters.
    FLock: TCriticalSection;
    /// Phase histograms by route, method and phase.
    FPhases: TStringList;
    /// Holders of the registry; the last one frees it.
    FReferences: IntegerRAL;

    /// Adds ASeconds to the histogram AKey of AList (under FLock).
    procedure Observe(AList: TStringList; const AKey: string; ASeconds: Double);
  public
    constructor Create;
    destructor Destroy; override;

    /// One more user; Release drops it and the last frees the registry.
    procedure AddRef;
    /// Counts a finished request of AMethod on ARoute with AStatus, in ASeconds.
    procedure Done(const AMethod, ARoute: StringRAL; AStatus: IntegerRAL; ASeconds: Double);
    { Counts the phases of a request whose handler ran: before it (plugins,
      authentication, the module's and route's before events), the handler,
      and after it until the answer was built and handed to the engine }
    procedure DonePhases(const AMethod, ARoute: StringRAL; ABefore, AHandler,
      AAfter: Double);
    /// Drops a user; the last one frees the registry.
    procedure Release;
    /// The metrics in the Prometheus text format 0.0.4.
    function Render: StringRAL;
    /// The finish handler: counts the request and drops its reference.
    procedure RequestDone(ARequest: TRALRequest);
    /// One more request in flight.
    procedure Started;
  end;

  /// Lines a TRALMetricsPlugin adds to its output (each a full sample or a # comment).
  TRALOnMetricsCollect = procedure(Sender: TObject; AOutput: TStrings) of object;

  { Prometheus metrics at Path (GET; behind the server's authentication unless
    PublicPath): request counts, duration histograms
    and requests in flight, labelled by method, route (the route path such as
    /users/:id, never the URL) and status; PhaseTimes adds the phase histogram. }
  TRALMetricsPlugin = class(TRALPlugin)
  private
    FOnCollect: TRALOnMetricsCollect;
    FPath: StringRAL;
    FPhaseTimes: boolean;
    FPublicPath: boolean;
    /// The counters, shared with the requests in flight.
    FRegistry: TRALMetricsRegistry;
    /// The metrics route.
    FRoutes: TRALRoutes;

    procedure SetPath(const AValue: StringRAL);
    procedure SetPublicPath(const AValue: boolean);
  protected
    function Phases: TRALPluginPhases; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    procedure ProcessRequest(ARequest: TRALRequest; AResponse: TRALResponse;
      var AHandled: boolean); override;
    /// The text /metrics answers.
    function Render: StringRAL;
    function ResolveRoute(ARequest: TRALRequest; AResponse: TRALResponse): TRALRoute; override;
    procedure ValidateRequest(ARequest: TRALRequest; AResponse: TRALResponse); override;
  published
    /// Adds lines of the application's own metrics.
    property OnCollect: TRALOnMetricsCollect read FOnCollect write FOnCollect;
    /// Path of the metrics.
    property Path: StringRAL read FPath write SetPath;
    { Times the before, handler and after phases of each request whose handler ran,
      in ral_http_request_phase_seconds; costs two clock reads per request. }
    property PhaseTimes: boolean read FPhaseTimes write FPhaseTimes default False;
    { Answers Path without authentication (a scraper without credentials). Off,
      the default, the server's authentication applies: the route names and
      error counts tell an attacker where to look }
    property PublicPath: boolean read FPublicPath write SetPublicPath default False;
  end;

  TRALHealthCheck = class;

  /// Runs a check: set AHealthy (True by default) and an AOutput that says why.
  TRALOnHealthCheck = procedure(ACheck: TRALHealthCheck; var AHealthy: boolean;
    var AOutput: StringRAL) of object;

  /// One check of /health/ready.
  TRALHealthCheck = class(TCollectionItem)
  private
    FName: StringRAL;
    FOnCheck: TRALOnHealthCheck;
  protected
    procedure AssignTo(Dest: TPersistent); override;
    function GetDisplayName: string; override;
  published
    /// Name of the check in the answer ('database').
    property Name: StringRAL read FName write FName;
    /// Runs the check.
    property OnCheck: TRALOnHealthCheck read FOnCheck write FOnCheck;
  end;

  /// The checks of a TRALHealthPlugin.
  TRALHealthChecks = class(TOwnedCollection)
  public
    /// Adds a check named AName.
    function AddCheck(const AName: StringRAL; AOnCheck: TRALOnHealthCheck): TRALHealthCheck;
  end;

  { Health routes, public: LivePath answers 200 while the process answers at
    all; ReadyPath runs Checks and answers 200 when every one passes, 503
    otherwise, in the health check response format (application/health+json). }
  TRALHealthPlugin = class(TRALPlugin)
  private
    FChecks: TRALHealthChecks;
    FLivePath: StringRAL;
    FReadyPath: StringRAL;
    /// The liveness and readiness routes.
    FRoutes: TRALRoutes;

    /// Builds the routes of LivePath and ReadyPath.
    procedure Rebuild;
    procedure SetChecks(const AValue: TRALHealthChecks);
    procedure SetLivePath(const AValue: StringRAL);
    procedure SetReadyPath(const AValue: StringRAL);
  protected
    function Phases: TRALPluginPhases; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    procedure ProcessRequest(ARequest: TRALRequest; AResponse: TRALResponse;
      var AHandled: boolean); override;
    { Runs the checks: the health+json body, and whether all passed. A check
      that raises fails with the server's ErrorText: its message only where the
      server shows error details (HideErrorDetails off). }
    function Ready(out ABody: StringRAL): boolean;
    function ResolveRoute(ARequest: TRALRequest; AResponse: TRALResponse): TRALRoute; override;
  published
    /// The checks of ReadyPath.
    property Checks: TRALHealthChecks read FChecks write SetChecks;
    /// Path of the liveness route.
    property LivePath: StringRAL read FLivePath write SetLivePath;
    /// Path of the readiness route.
    property ReadyPath: StringRAL read FReadyPath write SetReadyPath;
  end;

/// A random lower-case hexadecimal text of ABytes bytes (trace and span ids).
function RALRandomHex(ABytes: IntegerRAL): StringRAL;

implementation

uses
  RALServer;

{$IFNDEF FPC}
type
  /// Unsigned integer the size of a pointer.
  PtrUInt = NativeUInt;
{$ENDIF}

const
  /// Lowercase hexadecimal digits.
  cHexDigits = '0123456789abcdef';

function RALRandomHex(ABytes: IntegerRAL): StringRAL;
var
  vBytes: TBytes;
  vInt: IntegerRAL;
begin
  vBytes := RandomBytes(ABytes);
  Result := '';
  for vInt := 0 to High(vBytes) do
    Result := Result + StringRAL(Copy(cHexDigits, (vBytes[vInt] shr 4) + 1, 1)) +
      StringRAL(Copy(cHexDigits, (vBytes[vInt] and 15) + 1, 1));
end;

/// Header AName of ARequest, or ''.
function HeaderOf(ARequest: TRALRequest; const AName: StringRAL): StringRAL;
var
  vParam: TRALParam;
begin
  Result := '';
  vParam := ARequest.Params.GetKind[AName, rpkHEADER];
  if vParam <> nil then
    Result := vParam.AsString;
end;

/// The path of the route of ARequest ('/users/:id'), or 'unmatched'.
function RouteLabel(ARequest: TRALRequest): StringRAL;
begin
  if ARequest.Route is TRALBaseRoute then
    Result := TRALBaseRoute(ARequest.Route).GetFullRoute
  else
    Result := 'unmatched';
end;

/// The user a request claims: the Basic user name, or '-'.
function UserOf(ARequest: TRALRequest): StringRAL;
begin
  Result := '-';
  if (ARequest.Authorization <> nil) and (ARequest.Authorization.AuthType = ratBasic) and
     (ARequest.Authorization.AsAuthBasic <> nil) and
     (ARequest.Authorization.AsAuthBasic.UserName <> '') then
    Result := ARequest.Authorization.AsAuthBasic.UserName;
end;

/// The HTTP version of ARequest ('1.1' when the engine did not say).
function ProtocolOf(ARequest: TRALRequest): StringRAL;
begin
  Result := ARequest.Protocol;
  if Result = '' then
    Result := '1.1';
end;

/// Microseconds since the Unix epoch, now.
function UnixMicroNow: Int64RAL;
begin
  Result := MilliSecondsBetween(RALDateTimeToGMT(Now), UnixDateDelta) * 1000;
end;

type
  { The thread of a TRALLogSink that writes its console and its file: woken by
    a line when FlushInterval is 0, else every FlushInterval milliseconds (or
    at 64 KB), it writes what was queued and waits again. The sink writes what
    is left once it stopped. }
  TRALLogWriter = class(TThread)
  private
    /// The sink, which frees this thread before it goes.
    FSink: TRALLogSink;
  protected
    procedure Execute; override;
  public
    /// A writer of ASink, started at once.
    constructor Create(ASink: TRALLogSink);
  end;

constructor TRALLogWriter.Create(ASink: TRALLogSink);
begin
  FSink := ASink;
  inherited Create(False);
end;

procedure TRALLogWriter.Execute;
var
  vWait: IntegerRAL;
begin
  while not Terminated do
  begin
    vWait := FSink.FFlushInterval;
    if vWait <= 0 then
      vWait := 1000;
    // a wake is a line (or 64 KB of them) or the end; the timeout is the interval
    FSink.FWake.WaitFor(vWait);
    // until the queue is empty: lines may come while the last ones are written
    while FSink.WriteQueued do
      ;
  end;
end;

{ TRALLogSink }

constructor TRALLogSink.Create(AOwner: TObject);
begin
  inherited Create;
  FOwner := AOwner;
  FLock := TCriticalSection.Create;
  FWake := TEvent.Create(nil, False, False, '');
  FReferences := 1;
  FMaxFiles := 7;
  FMaxQueued := RALLogDefaultMaxQueuedSize;
  FStreamDay := -1;
  FFormat := lfCommon;
  FLevel := llInfo;
  FMaxBodyLog := 1024;
  FRedact := TStringList.Create;
  FRedact.CaseSensitive := False;
  FSnapshots := TStringList.Create;
  FSnapshots.Sorted := True;
  FSnapshots.OwnsObjects := True;
end;

destructor TRALLogSink.Destroy;
begin
  if FWriter <> nil then
  begin
    FWriter.Terminate;
    FWake.SetEvent;
    FWriter.WaitFor;
    FreeAndNil(FWriter);
    { the rest here, on this thread: a writer terminated before it started never
      runs Execute at all }
    while WriteQueued do
      ;
  end;
  FreeAndNil(FStream);
  FreeAndNil(FWake);
  FreeAndNil(FSnapshots);
  FreeAndNil(FRedact);
  FreeAndNil(FLock);
  inherited Destroy;
end;

procedure TRALLogSink.AddRef;
begin
  RALAtomicInc(FReferences);
end;

procedure TRALLogSink.Release;
begin
  if RALAtomicDec(FReferences) = 0 then
    Free;
end;

procedure TRALLogSink.Keep(ARequest: TRALRequest);
var
  vSnap: TRALLogSnapshot;
  vHeaders: TRALJSONObject;
  vInt: IntegerRAL;
  vParam: TRALParam;
begin
  vSnap := TRALLogSnapshot.Create;
  vSnap.UserAgent := HeaderOf(ARequest, 'User-Agent');
  if vSnap.UserAgent = '' then
    vSnap.UserAgent := ARequest.ClientInfo.UserAgent;
  vSnap.Referer := HeaderOf(ARequest, 'Referer');
  vSnap.User := UserOf(ARequest);
  if FLogHeaders then
  begin
    vHeaders := TRALJSONObject.Create;
    try
      for vInt := 0 to ARequest.Params.Count - 1 do
      begin
        vParam := ARequest.Params.Index[vInt];
        if vParam.Kind <> rpkHEADER then
          Continue;
        if FRedact.IndexOf(string(vParam.ParamName)) >= 0 then
          vHeaders.Add(vParam.ParamName, '***')
        else
          vHeaders.Add(vParam.ParamName, vParam.AsString);
      end;
      vSnap.Headers := vHeaders.ToJSON;
    finally
      vHeaders.Free;
    end;
  end;
  FLock.Enter;
  try
    FSnapshots.AddObject(IntToHex(PtrUInt(ARequest), 16), vSnap);
  finally
    FLock.Leave;
  end;
end;

procedure TRALLogSink.KeepBody(ARequest: TRALRequest);
var
  vIdx: Integer;
begin
  FLock.Enter;
  try
    if FSnapshots.Find(IntToHex(PtrUInt(ARequest), 16), vIdx) then
      TRALLogSnapshot(FSnapshots.Objects[vIdx]).Body := Copy(ARequest.RequestText, 1, FMaxBodyLog);
  finally
    FLock.Leave;
  end;
end;

function TRALLogSink.TakeSnapshot(ARequest: TRALRequest): TRALLogSnapshot;
var
  vIdx: Integer;
begin
  Result := nil;
  FLock.Enter;
  try
    if FSnapshots.Find(IntToHex(PtrUInt(ARequest), 16), vIdx) then
    begin
      Result := TRALLogSnapshot(FSnapshots.Objects[vIdx]);
      FSnapshots.Objects[vIdx] := nil;
      FSnapshots.Delete(vIdx);
    end;
  finally
    FLock.Leave;
  end;
end;

procedure TRALLogSink.RequestDone(ARequest: TRALRequest);
var
  vSnap: TRALLogSnapshot;
  vLevel: TRALLogLevel;
begin
  try
    vSnap := TakeSnapshot(ARequest);
    try
      if FOwner <> nil then
      begin
        vLevel := RequestLevel(ARequest);
        if IsWritten(vLevel) then
          Write(ARequest, vLevel, FormatLine(ARequest, vSnap, vLevel));
      end;
    finally
      vSnap.Free;
    end;
  finally
    Release;
  end;
end;

function TRALLogSink.IsWritten(ALevel: TRALLogLevel): boolean;
begin
  Result := (ALevel <> llNone) and (ALevel <= FLevel);
end;

function TRALLogSink.RequestLevel(ARequest: TRALRequest): TRALLogLevel;
begin
  if ARequest.ResponseStatus >= 500 then
    Result := llError
  else if ARequest.ResponseStatus >= 400 then
    Result := llWarning
  else
    Result := llInfo;
  if Assigned(FOnRequestLevel) then
    FOnRequestLevel(FOwner, ARequest, Result);
end;

procedure TRALLogSink.Rotate(const AFileName: string);
var
  vInt: IntegerRAL;
  vBase, vExt: string;

  function NameOf(AIndex: IntegerRAL): string;
  begin
    if AIndex = 0 then
      Result := AFileName
    else
      Result := vBase + '.' + IntToStr(AIndex) + vExt;
  end;

begin
  FreeAndNil(FStream);
  vExt := ExtractFileExt(AFileName);
  vBase := Copy(AFileName, 1, Length(AFileName) - Length(vExt));
  if FileExists(NameOf(FMaxFiles)) then
    DeleteFile(NameOf(FMaxFiles));
  for vInt := FMaxFiles - 1 downto 0 do
    if FileExists(NameOf(vInt)) then
      RenameFile(NameOf(vInt), NameOf(vInt + 1));
end;

procedure TRALLogSink.OpenFile(const AFileName: string; AReopen: boolean);
var
  vToday: IntegerRAL;
begin
  if AReopen then
    FreeAndNil(FStream);
  vToday := Trunc(Date);
  if (FStream <> nil) and FRotateDaily and (FStreamDay <> vToday) then
    Rotate(AFileName)
  else if (FStream <> nil) and (FMaxSize > 0) and (FStream.Size >= FMaxSize) then
    Rotate(AFileName);
  if FStream = nil then
  begin
    if FileExists(AFileName) then
    begin
      FStream := TFileStream.Create(AFileName, fmOpenReadWrite or fmShareDenyWrite);
      FStream.Seek(0, soEnd);
    end
    else
    begin
      ForceDirectories(ExtractFilePath(ExpandFileName(AFileName)));
      FStream := TFileStream.Create(AFileName, fmCreate or fmShareDenyWrite);
    end;
    FStreamDay := vToday;
  end;
end;

function TRALLogSink.WriteQueued: boolean;
var
  vText, vLine: StringRAL;
  vFileName: string;
  vConsole, vReopen: boolean;
  vStart, vInt: IntegerRAL;
  vChars: PAnsiChar;
begin
  // the lines and the settings they go out with, in one step under the lock
  FLock.Enter;
  try
    Result := FQueueLen > 0;
    if not Result then
      Exit;
    SetLength(FQueue, FQueueLen);
    vText := FQueue;
    FQueue := '';
    FQueueLen := 0;
    vFileName := FFileName;
    vConsole := FConsole;
    vReopen := FReopen;
    FReopen := False;
  finally
    FLock.Leave;
  end;

  { the console and the disk outside the lock: the requests queue meanwhile. A
    line written to neither is lost, never the thread }
  vChars := PAnsiChar(Pointer(vText));
  try
    if vConsole then
    begin
      vStart := 0;
      for vInt := 0 to Length(vText) - 1 do
        if vChars[vInt] = #10 then
        begin
          SetString(vLine, vChars + vStart, vInt - vStart);
          WriteLn(string(vLine));
          vStart := vInt + 1;
        end;
    end;
    if vFileName <> '' then
    begin
      OpenFile(vFileName, vReopen);
      FStream.WriteBuffer(Pointer(vText)^, Length(vText));
    end
    else
      FreeAndNil(FStream);
  except
    FreeAndNil(FStream);
    vStart := 0;
    for vInt := 0 to Length(vText) - 1 do
      if vChars[vInt] = #10 then
        Inc(vStart);
    FLock.Enter;
    try
      Inc(FDropped, vStart);
    finally
      FLock.Leave;
    end;
  end;
end;

procedure TRALLogSink.Write(ARequest: TRALRequest; ALevel: TRALLogLevel;
  const ALine: StringRAL);
var
  vOld, vLen, vNeed: IntegerRAL;
  vWake: boolean;
begin
  // the application's code runs outside the lock: a slow handler stalls only its request
  if Assigned(FOnLog) then
    FOnLog(FOwner, ARequest, ALine);
  if Assigned(FOnLogLevel) then
    FOnLogLevel(FOwner, ARequest, ALevel, ALine);
  FLock.Enter;
  try
    if (not FConsole) and (FFileName = '') then
      Exit;
    vOld := FQueueLen;
    vLen := Length(ALine);
    vNeed := vOld + vLen + 1;
    // a console or a disk that stopped holds the lines up to MaxQueuedSize, no more
    if (FMaxQueued > 0) and (vNeed > FMaxQueued) then
    begin
      Inc(FDropped);
      Exit;
    end;
    if vNeed > Length(FQueue) then
    begin
      if 2 * Length(FQueue) > vNeed then
        vNeed := 2 * Length(FQueue);
      if vNeed < 4096 then
        vNeed := 4096;
      SetLength(FQueue, vNeed);
    end;
    if vLen > 0 then
      Move(Pointer(ALine)^, (PAnsiChar(Pointer(FQueue)) + vOld)^, vLen);
    (PAnsiChar(Pointer(FQueue)) + vOld + vLen)^ := #10;
    FQueueLen := vOld + vLen + 1;
    if FWriter = nil then
      FWriter := TRALLogWriter.Create(Self);
    { one wake when the queue starts, which the writer empties whole; with an
      interval, also when 64 KB wait }
    if FFlushInterval <= 0 then
      vWake := vOld = 0
    else
      vWake := (vOld < 65536) and (FQueueLen >= 65536);
  finally
    FLock.Leave;
  end;
  if vWake then
    FWake.SetEvent;
end;

{ AText inside a field of a common or combined line: '"', '\', control bytes
  and DEL as \xHH, as NGINX writes them, and with ABlank (a field without
  quotes) the space too, so no value can end a field or the line early }
function LogEscaped(const AText: StringRAL; ABlank: boolean): StringRAL;
var
  vInt: IntegerRAL;
  vChar: AnsiChar;
  vPlain: boolean;
begin
  vPlain := True;
  for vInt := POSINISTR to RALHighStr(AText) do
  begin
    vChar := AText[vInt];
    if (vChar < ' ') or (vChar = '"') or (vChar = '\') or (vChar = #127) or
       (ABlank and (vChar = ' ')) then
    begin
      vPlain := False;
      Break;
    end;
  end;
  if vPlain then
  begin
    Result := AText;
    Exit;
  end;
  Result := '';
  for vInt := POSINISTR to RALHighStr(AText) do
  begin
    vChar := AText[vInt];
    if (vChar < ' ') or (vChar = '"') or (vChar = '\') or (vChar = #127) or
       (ABlank and (vChar = ' ')) then
      Result := Result + '\x' + StringRAL(IntToHex(Ord(vChar), 2))
    else
      Result := Result + StringRAL(vChar);
  end;
end;

{ AText on one line: control bytes and DEL as \xHH, so a message (the text of an
  exception, what a client sent) never forges another line }
function LogOneLine(const AText: StringRAL): StringRAL;
var
  vInt: IntegerRAL;
  vChar: AnsiChar;
begin
  Result := '';
  for vInt := POSINISTR to RALHighStr(AText) do
  begin
    vChar := AText[vInt];
    if (vChar < ' ') or (vChar = #127) then
      Result := Result + '\x' + StringRAL(IntToHex(Ord(vChar), 2))
    else
      Result := Result + StringRAL(vChar);
  end;
end;

const
  /// The level in a lfText line, all of one width.
  cLogLevelText: array[TRALLogLevel] of StringRAL = ('[    NONE]', '[CRITICAL]',
    '[   ERROR]', '[ WARNING]', '[    INFO]', '[ VERBOSE]', '[   DEBUG]');
  /// The level in a JSON line.
  cLogLevelName: array[TRALLogLevel] of StringRAL = ('none', 'critical', 'error',
    'warning', 'info', 'verbose', 'debug');

/// A lfText line, dated ATime (UTC).
function LogTextLine(ATime: TDateTime; ALevel: TRALLogLevel; const AText: StringRAL): StringRAL;
begin
  Result := RALDateTimeToISO8601(ATime, True) + ' ' + cLogLevelText[ALevel] + ' ' +
    LogOneLine(AText);
end;

function TRALLogSink.FormatMessage(ALevel: TRALLogLevel; const AMessage: StringRAL): StringRAL;
var
  vJson: TRALJSONObject;
  vNow: TDateTime;
begin
  vNow := RALDateTimeToGMT(Now);
  if FFormat <> lfJSON then
  begin
    Result := LogTextLine(vNow, ALevel, AMessage);
    Exit;
  end;
  vJson := TRALJSONObject.Create;
  try
    vJson.Add('time', RALDateTimeToISO8601(vNow, True));
    vJson.Add('level', cLogLevelName[ALevel]);
    vJson.Add('message', AMessage);
    Result := vJson.ToJSON;
  finally
    vJson.Free;
  end;
end;

function TRALLogSink.FormatLine(ARequest: TRALRequest; ASnapshot: TRALLogSnapshot;
  ALevel: TRALLogLevel): StringRAL;
const
  cMonths: array[1..12] of string = ('Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul',
    'Aug', 'Sep', 'Oct', 'Nov', 'Dec');
var
  vJson: TRALJSONObject;
  vNow: TDateTime;
  vBytes: StringRAL;
  vMs: Double;
  vUser, vAgent, vReferer: StringRAL;
begin
  vNow := RALDateTimeToGMT(Now);
  if ARequest.BytesSent >= 0 then
    vBytes := StringRAL(IntToStr(ARequest.BytesSent))
  else
    vBytes := '-';
  vMs := 0;
  if ARequest.StartTick > 0 then
    vMs := (RALTickMicro - ARequest.StartTick) / 1000;
  vUser := '-';
  vAgent := '';
  vReferer := '';
  if ASnapshot <> nil then
  begin
    vUser := ASnapshot.User;
    vAgent := ASnapshot.UserAgent;
    vReferer := ASnapshot.Referer;
  end;
  case FFormat of
    lfCommon, lfCombined:
      begin
        Result := ARequest.ClientInfo.IP + ' - ' + LogEscaped(vUser, True) + ' [' +
          StringRAL(FormatDateTime('dd', vNow) + '/' + cMonths[MonthOf(vNow)] + '/' +
          FormatDateTime('yyyy:hh:nn:ss', vNow)) + ' +0000] "' +
          RALMethodToHTTPMethod(ARequest.Method) + ' ' + LogEscaped(ARequest.Query, False) + ' HTTP/' +
          ProtocolOf(ARequest) + '" ' + StringRAL(IntToStr(ARequest.ResponseStatus)) + ' ' + vBytes;
        if FFormat = lfCombined then
        begin
          // an absent header is '-', as Apache writes it
          if vReferer = '' then
            vReferer := '-';
          if vAgent = '' then
            vAgent := '-';
          Result := Result + ' "' + LogEscaped(vReferer, False) + '" "' +
            LogEscaped(vAgent, False) + '"';
        end;
      end;
    lfText:
      Result := LogTextLine(vNow, ALevel, ARequest.ClientInfo.IP + ' ' +
        LogEscaped(vUser, True) + ' ' + RALMethodToHTTPMethod(ARequest.Method) + ' ' +
        ARequest.Query + ' ' + StringRAL(IntToStr(ARequest.ResponseStatus)) + ' ' +
        vBytes + ' ' + StringRAL(IntToStr(Round(vMs))) + 'ms');
  else
    vJson := TRALJSONObject.Create;
    try
      vJson.Add('time', RALDateTimeToISO8601(vNow, True));
      vJson.Add('level', cLogLevelName[ALevel]);
      vJson.Add('remote', ARequest.ClientInfo.IP);
      vJson.Add('method', RALMethodToHTTPMethod(ARequest.Method));
      vJson.Add('path', ARequest.Query);
      vJson.Add('route', RouteLabel(ARequest));
      vJson.Add('status', ARequest.ResponseStatus);
      vJson.Add('bytes', ARequest.BytesSent);
      vJson.Add('duration_ms', Round(vMs * 1000) / 1000);
      vJson.Add('user', vUser);
      vJson.Add('user_agent', vAgent);
      if ARequest.TraceId <> '' then
        vJson.Add('trace_id', ARequest.TraceId);
      Result := vJson.ToJSON;
      // the headers and the body go in as they were kept, already JSON
      if (ASnapshot <> nil) and FLogHeaders and (ASnapshot.Headers <> '') then
        Result := Copy(Result, 1, Length(Result) - 1) + ', "headers": ' + ASnapshot.Headers + '}';
    finally
      vJson.Free;
    end;
    if (ASnapshot <> nil) and FLogBodies then
    begin
      vJson := TRALJSONObject.Create;
      try
        vJson.Add('body', ASnapshot.Body);
        Result := Copy(Result, 1, Length(Result) - 1) + ', ' +
          Copy(vJson.ToJSON, 2, MaxInt);
      finally
        vJson.Free;
      end;
    end;
  end;
end;

{ TRALLogPlugin }

constructor TRALLogPlugin.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FSink := TRALLogSink.Create(Self);
  FRedactHeaders := TStringList.Create;
  TStringList(FRedactHeaders).OnChange := {$IFDEF FPC}@{$ENDIF}RedactChanged;
  FRedactHeaders.Add('Authorization');
  FRedactHeaders.Add('Cookie');
  FRedactHeaders.Add('Set-Cookie');
  FRedactHeaders.Add('Proxy-Authorization');
end;

destructor TRALLogPlugin.Destroy;
begin
  // the requests still running keep the sink: it writes nothing more
  FSink.FLock.Enter;
  try
    FSink.FOnLog := nil;
    FSink.FOnLogLevel := nil;
    FSink.FOnRequestLevel := nil;
    FSink.FOwner := nil;
  finally
    FSink.FLock.Leave;
  end;
  FSink.Release;
  FreeAndNil(FRedactHeaders);
  inherited Destroy;
end;

class function TRALLogPlugin.DefaultPriority: IntegerRAL;
begin
  Result := RALPriorityLog;
end;

function TRALLogPlugin.Phases: TRALPluginPhases;
begin
  Result := [ppValidate];
  if FSink.FLogBodies then
    Result := Result + [ppProcess];
end;

procedure TRALLogPlugin.ValidateRequest(ARequest: TRALRequest; AResponse: TRALResponse);
begin
  FSink.AddRef;
  FSink.Keep(ARequest);
  ARequest.AddFinishHandler({$IFDEF FPC}@{$ENDIF}FSink.RequestDone);
end;

procedure TRALLogPlugin.Log(ALevel: TRALLogLevel; const AMessage: StringRAL);
begin
  if FSink.IsWritten(ALevel) then
    FSink.Write(nil, ALevel, FSink.FormatMessage(ALevel, AMessage));
end;

procedure TRALLogPlugin.Log(ALevel: TRALLogLevel; const AFormat: string;
  const AArgs: array of const);
begin
  if FSink.IsWritten(ALevel) then
    Log(ALevel, StringRAL(SysUtils.Format(AFormat, AArgs)));
end;

procedure TRALLogPlugin.ProcessRequest(ARequest: TRALRequest; AResponse: TRALResponse;
  var AHandled: boolean);
begin
  // the body is decoded by now
  FSink.KeepBody(ARequest);
end;

procedure TRALLogPlugin.RedactChanged(Sender: TObject);
begin
  FSink.FLock.Enter;
  try
    FSink.FRedact.Assign(FRedactHeaders);
  finally
    FSink.FLock.Leave;
  end;
end;

function TRALLogPlugin.GetConsole: boolean;
begin
  Result := FSink.FConsole;
end;

function TRALLogPlugin.GetDroppedLines: Int64RAL;
begin
  FSink.FLock.Enter;
  try
    Result := FSink.FDropped;
  finally
    FSink.FLock.Leave;
  end;
end;

function TRALLogPlugin.GetFileName: string;
begin
  Result := FSink.FFileName;
end;

function TRALLogPlugin.GetFormat: TRALLogFormat;
begin
  Result := FSink.FFormat;
end;

function TRALLogPlugin.GetLevel: TRALLogLevel;
begin
  Result := FSink.FLevel;
end;

function TRALLogPlugin.GetLogBodies: boolean;
begin
  Result := FSink.FLogBodies;
end;

function TRALLogPlugin.GetLogHeaders: boolean;
begin
  Result := FSink.FLogHeaders;
end;

function TRALLogPlugin.GetMaxBodyLog: IntegerRAL;
begin
  Result := FSink.FMaxBodyLog;
end;

function TRALLogPlugin.GetFlushInterval: IntegerRAL;
begin
  Result := FSink.FFlushInterval;
end;

procedure TRALLogPlugin.SetFlushInterval(const AValue: IntegerRAL);
begin
  if AValue >= 0 then
    FSink.FFlushInterval := AValue;
end;

function TRALLogPlugin.GetMaxFiles: IntegerRAL;
begin
  Result := FSink.FMaxFiles;
end;

function TRALLogPlugin.GetMaxFileSize: Int64RAL;
begin
  Result := FSink.FMaxSize;
end;

function TRALLogPlugin.GetMaxQueuedSize: IntegerRAL;
begin
  Result := FSink.FMaxQueued;
end;

function TRALLogPlugin.GetOnLog: TRALOnLogLine;
begin
  Result := FSink.FOnLog;
end;

function TRALLogPlugin.GetOnLogLevel: TRALOnLogLevelLine;
begin
  Result := FSink.FOnLogLevel;
end;

function TRALLogPlugin.GetOnRequestLevel: TRALOnLogRequestLevel;
begin
  Result := FSink.FOnRequestLevel;
end;

function TRALLogPlugin.GetRotateDaily: boolean;
begin
  Result := FSink.FRotateDaily;
end;

procedure TRALLogPlugin.SetConsole(const AValue: boolean);
begin
  FSink.FConsole := AValue;
end;

procedure TRALLogPlugin.SetFileName(const AValue: string);
begin
  // the file is the writer thread's: it closes the old one before the next lines
  FSink.FLock.Enter;
  try
    FSink.FFileName := AValue;
    FSink.FReopen := True;
  finally
    FSink.FLock.Leave;
  end;
end;

procedure TRALLogPlugin.SetMaxQueuedSize(const AValue: IntegerRAL);
begin
  if AValue >= 0 then
    FSink.FMaxQueued := AValue;
end;

procedure TRALLogPlugin.SetFormat(const AValue: TRALLogFormat);
begin
  FSink.FFormat := AValue;
end;

procedure TRALLogPlugin.SetLevel(const AValue: TRALLogLevel);
begin
  FSink.FLevel := AValue;
end;

procedure TRALLogPlugin.SetLogBodies(const AValue: boolean);
begin
  if AValue = FSink.FLogBodies then
    Exit;
  FSink.FLogBodies := AValue;
  // the process phase is only asked for when the body is logged
  Changed;
end;

procedure TRALLogPlugin.SetLogHeaders(const AValue: boolean);
begin
  FSink.FLogHeaders := AValue;
end;

procedure TRALLogPlugin.SetMaxBodyLog(const AValue: IntegerRAL);
begin
  FSink.FMaxBodyLog := AValue;
end;

procedure TRALLogPlugin.SetMaxFiles(const AValue: IntegerRAL);
begin
  if AValue >= 1 then
    FSink.FMaxFiles := AValue;
end;

procedure TRALLogPlugin.SetMaxFileSize(const AValue: Int64RAL);
begin
  FSink.FMaxSize := AValue;
end;

procedure TRALLogPlugin.SetOnLog(const AValue: TRALOnLogLine);
begin
  FSink.FOnLog := AValue;
end;

procedure TRALLogPlugin.SetOnLogLevel(const AValue: TRALOnLogLevelLine);
begin
  FSink.FOnLogLevel := AValue;
end;

procedure TRALLogPlugin.SetOnRequestLevel(const AValue: TRALOnLogRequestLevel);
begin
  FSink.FOnRequestLevel := AValue;
end;

procedure TRALLogPlugin.SetRedactHeaders(const AValue: TStrings);
begin
  FRedactHeaders.Assign(AValue);
end;

procedure TRALLogPlugin.SetRotateDaily(const AValue: boolean);
begin
  FSink.FRotateDaily := AValue;
end;

{ trace context }

threadvar
  /// The traceparent the request on this thread passes on (a new span of it).
  gTraceParent: StringRAL;

/// The traceparent of the request this thread is answering; empty when none.
function CurrentTraceParent: StringRAL;
begin
  Result := gTraceParent;
end;

type
  /// The span a TRALTracePlugin keeps in the request until it finishes.
  TRALTraceState = class
  public
    /// Span name.
    Name: StringRAL;
    /// Span of the caller.
    ParentSpanId: StringRAL;
    /// Id of the span.
    SpanId: StringRAL;
    /// Start, in microseconds since the Unix epoch.
    StartUnixMicro: Int64RAL;
  end;

  /// The thread that exports the spans every ExportInterval.
  TRALTraceExporter = class(TThread)
  private
    /// The plugin whose spans it sends.
    FPlugin: TRALTracePlugin;
    /// Wakes the thread early (flush or stop).
    FWake: TEvent;
  protected
    procedure Execute; override;
  public
    /// The export thread of APlugin, started.
    constructor Create(APlugin: TRALTracePlugin);
    destructor Destroy; override;
  end;

  /// Pointer to a TRALTraceSpan.
  PRALTraceSpan = ^TRALTraceSpan;

/// Whether AValue is ALength lower-case hexadecimal digits, not all zero.
function IsTraceHex(const AValue: StringRAL; ALength: IntegerRAL): boolean;
var
  vInt: IntegerRAL;
  vZero: boolean;
begin
  Result := Length(AValue) = ALength;
  if not Result then
    Exit;
  vZero := True;
  for vInt := 1 to ALength do
  begin
    if not (AValue[POSINISTR - 1 + vInt] in ['0'..'9', 'a'..'f']) then
    begin
      Result := False;
      Exit;
    end;
    if AValue[POSINISTR - 1 + vInt] <> '0' then
      vZero := False;
  end;
  Result := not vZero;
end;

constructor TRALTraceExporter.Create(APlugin: TRALTracePlugin);
begin
  FPlugin := APlugin;
  FWake := TEvent.Create(nil, False, False, '');
  inherited Create(False);
end;

destructor TRALTraceExporter.Destroy;
begin
  Terminate;
  FWake.SetEvent;
  inherited Destroy;
  FreeAndNil(FWake);
end;

procedure TRALTraceExporter.Execute;
begin
  while not Terminated do
  begin
    FWake.WaitFor(Cardinal(FPlugin.ExportInterval));
    try
      FPlugin.Flush;
    except
      // a collector that is down loses the batch, never the server
    end;
  end;
end;

{ TRALTraceCollector }

constructor TRALTraceCollector.Create(AOwner: TObject);
begin
  inherited Create;
  FOwner := AOwner;
  FReferences := 1;
  FLock := TCriticalSection.Create;
  FPending := TList.Create;
  FStates := TStringList.Create;
  FStates.Sorted := True;
  FStates.OwnsObjects := True;
end;

destructor TRALTraceCollector.Destroy;
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to FPending.Count - 1 do
    Dispose(PRALTraceSpan(FPending[vInt]));
  FreeAndNil(FPending);
  FreeAndNil(FStates);
  FreeAndNil(FLock);
  inherited Destroy;
end;

procedure TRALTraceCollector.AddRef;
begin
  RALAtomicInc(FReferences);
end;

procedure TRALTraceCollector.Release;
begin
  if RALAtomicDec(FReferences) = 0 then
    Free;
end;

procedure TRALTraceCollector.Keep(ARequest: TRALRequest; AObject: TObject);
begin
  FLock.Enter;
  try
    FStates.AddObject(IntToHex(PtrUInt(ARequest), 16), AObject);
  finally
    FLock.Leave;
  end;
end;

function TRALTraceCollector.TakePending: TList;
begin
  FLock.Enter;
  try
    Result := FPending;
    FPending := TList.Create;
  finally
    FLock.Leave;
  end;
end;

procedure TRALTraceCollector.RequestDone(ARequest: TRALRequest);
var
  vState: TRALTraceState;
  vSpan: PRALTraceSpan;
  vIdx: Integer;
begin
  gTraceParent := '';
  try
    vState := nil;
    FLock.Enter;
    try
      if FStates.Find(IntToHex(PtrUInt(ARequest), 16), vIdx) then
      begin
        vState := TRALTraceState(FStates.Objects[vIdx]);
        FStates.Objects[vIdx] := nil;
        FStates.Delete(vIdx);
      end;
    finally
      FLock.Leave;
    end;
    if vState = nil then
      Exit;
    try
      New(vSpan);
      vSpan^.TraceId := ARequest.TraceId;
      vSpan^.SpanId := vState.SpanId;
      vSpan^.ParentSpanId := vState.ParentSpanId;
      vSpan^.Name := RALMethodToHTTPMethod(ARequest.Method) + ' ' + RouteLabel(ARequest);
      vSpan^.Method := RALMethodToHTTPMethod(ARequest.Method);
      vSpan^.StartUnixMicro := vState.StartUnixMicro;
      vSpan^.EndUnixMicro := UnixMicroNow;
      vSpan^.StatusCode := ARequest.ResponseStatus;
      FLock.Enter;
      try
        if Assigned(FOnSpan) and (FOwner <> nil) then
          FOnSpan(FOwner, vSpan^);
        if FExport and (FOwner <> nil) then
        begin
          FPending.Add(vSpan);
          vSpan := nil;
        end;
      finally
        FLock.Leave;
      end;
      if vSpan <> nil then
        Dispose(vSpan);
    finally
      vState.Free;
    end;
  finally
    Release;
  end;
end;

{ TRALTracePlugin }

constructor TRALTracePlugin.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FCollector := TRALTraceCollector.Create(Self);
  FExportInterval := 5000;
  FServiceName := 'ralserver';
end;

destructor TRALTracePlugin.Destroy;
begin
  FreeAndNil(FExporter);
  // the requests still running keep the collector: it reports nothing more
  FCollector.FLock.Enter;
  try
    FCollector.FOnSpan := nil;
    FCollector.FOwner := nil;
  finally
    FCollector.FLock.Leave;
  end;
  FCollector.Release;
  inherited Destroy;
end;

class function TRALTracePlugin.DefaultPriority: IntegerRAL;
begin
  Result := RALPriorityTrace;
end;

function TRALTracePlugin.GetOnSpan: TRALOnTraceSpan;
begin
  Result := FCollector.FOnSpan;
end;

procedure TRALTracePlugin.SetOnSpan(const AValue: TRALOnTraceSpan);
begin
  FCollector.FOnSpan := AValue;
end;

procedure TRALTracePlugin.SetExportURL(const AValue: StringRAL);
begin
  FExportURL := AValue;
  FCollector.FExport := AValue <> '';
end;

function TRALTracePlugin.Phases: TRALPluginPhases;
begin
  Result := [ppValidate];
end;

procedure TRALTracePlugin.ServerActivating;
begin
  inherited;
  RALTraceParentProvider := {$IFDEF FPC}@{$ENDIF}CurrentTraceParent;
  if (FExportURL <> '') and (FExporter = nil) then
    FExporter := TRALTraceExporter.Create(Self);
end;

procedure TRALTracePlugin.ServerDeactivating;
begin
  FreeAndNil(FExporter);
  try
    if FExportURL <> '' then
      Flush;
  except
  end;
  inherited;
end;

procedure TRALTracePlugin.ValidateRequest(ARequest: TRALRequest; AResponse: TRALResponse);
var
  vParent, vTraceId, vParentSpan, vSpan: StringRAL;
  vState: TRALTraceState;
begin
  // traceparent: version-traceid-parentid-flags (W3C Trace Context)
  vParent := RALTrim(HeaderOf(ARequest, 'traceparent'));
  vTraceId := '';
  vParentSpan := '';
  if (Length(vParent) = 55) and (vParent[POSINISTR + 2] = '-') and
     (vParent[POSINISTR + 35] = '-') and (vParent[POSINISTR + 52] = '-') and
     (Copy(vParent, 1, 2) <> 'ff') and IsTraceHex(Copy(vParent, 4, 32), 32) and
     IsTraceHex(Copy(vParent, 37, 16), 16) then
  begin
    vTraceId := Copy(vParent, 4, 32);
    vParentSpan := Copy(vParent, 37, 16);
  end;
  if vTraceId = '' then
    vTraceId := RALRandomHex(16);
  vSpan := RALRandomHex(8);
  ARequest.TraceId := vTraceId;
  AResponse.AddHeader('traceresponse', '00-' + vTraceId + '-' + vSpan + '-01');

  vState := TRALTraceState.Create;
  vState.ParentSpanId := vParentSpan;
  vState.SpanId := vSpan;
  vState.StartUnixMicro := UnixMicroNow;
  vState.Name := RALMethodToHTTPMethod(ARequest.Method) + ' ' + ARequest.Query;
  // a client called from the handler, on this thread, carries this span on
  gTraceParent := '00-' + vTraceId + '-' + vSpan + '-01';
  FCollector.AddRef;
  FCollector.Keep(ARequest, vState);
  ARequest.AddFinishHandler({$IFDEF FPC}@{$ENDIF}FCollector.RequestDone);
end;

procedure TRALTracePlugin.Flush;
var
  vList: TList;
  vInt: IntegerRAL;
  vSpan: PRALTraceSpan;
  vRoot, vResource, vAttr, vScope, vSpanJson, vStatus, vKV, vValue: TRALJSONObject;
  vResourceSpans, vAttrs, vScopeSpans, vSpans, vSpanAttrs: TRALJSONArray;
  vClient: TRALClient;
  vResp: TRALResponse;
begin
  vList := FCollector.TakePending;
  if vList.Count = 0 then
  begin
    vList.Free;
    Exit;
  end;
  vRoot := TRALJSONObject.Create;
  try
    // OTLP/HTTP JSON: resourceSpans[ { resource, scopeSpans[ { scope, spans[] } ] } ]
    vResourceSpans := TRALJSONArray.Create;
    vResource := TRALJSONObject.Create;
    vAttrs := TRALJSONArray.Create;
    vKV := TRALJSONObject.Create;
    vKV.Add('key', 'service.name');
    vValue := TRALJSONObject.Create;
    vValue.Add('stringValue', FServiceName);
    vKV.Add('value', vValue);
    vAttrs.Add(vKV);
    vAttr := TRALJSONObject.Create;
    vAttr.Add('attributes', vAttrs);
    vResource.Add('resource', vAttr);
    vScopeSpans := TRALJSONArray.Create;
    vScope := TRALJSONObject.Create;
    vValue := TRALJSONObject.Create;
    vValue.Add('name', 'PascalRAL');
    vScope.Add('scope', vValue);
    vSpans := TRALJSONArray.Create;
    for vInt := 0 to vList.Count - 1 do
    begin
      vSpan := PRALTraceSpan(vList[vInt]);
      vSpanJson := TRALJSONObject.Create;
      vSpanJson.Add('traceId', vSpan^.TraceId);
      vSpanJson.Add('spanId', vSpan^.SpanId);
      if vSpan^.ParentSpanId <> '' then
        vSpanJson.Add('parentSpanId', vSpan^.ParentSpanId);
      vSpanJson.Add('name', vSpan^.Name);
      vSpanJson.Add('kind', 2); // SPAN_KIND_SERVER
      vSpanJson.Add('startTimeUnixNano', StringRAL(IntToStr(vSpan^.StartUnixMicro) + '000'));
      vSpanJson.Add('endTimeUnixNano', StringRAL(IntToStr(vSpan^.EndUnixMicro) + '000'));
      vSpanAttrs := TRALJSONArray.Create;
      vKV := TRALJSONObject.Create;
      vKV.Add('key', 'http.response.status_code');
      vValue := TRALJSONObject.Create;
      vValue.Add('intValue', StringRAL(IntToStr(vSpan^.StatusCode)));
      vKV.Add('value', vValue);
      vSpanAttrs.Add(vKV);
      vKV := TRALJSONObject.Create;
      vKV.Add('key', 'http.request.method');
      vValue := TRALJSONObject.Create;
      vValue.Add('stringValue', vSpan^.Method);
      vKV.Add('value', vValue);
      vSpanAttrs.Add(vKV);
      vSpanJson.Add('attributes', vSpanAttrs);
      vStatus := TRALJSONObject.Create;
      if vSpan^.StatusCode >= 500 then
        vStatus.Add('code', 2)
      else
        vStatus.Add('code', 0);
      vSpanJson.Add('status', vStatus);
      vSpans.Add(vSpanJson);
      Dispose(vSpan);
    end;
    vList.Free;
    vScope.Add('spans', vSpans);
    vScopeSpans.Add(vScope);
    vResource.Add('scopeSpans', vScopeSpans);
    vResourceSpans.Add(vResource);
    vRoot.Add('resourceSpans', vResourceSpans);

    vClient := TRALClient.Create(nil);
    try
      if FExportEngine <> '' then
        vClient.EngineType := string(FExportEngine);
      vClient.BaseURL.Text := string(FExportURL);
      vClient.Request.AddBody(vRoot.ToJSON, rctAPPLICATIONJSON);
      vResp := nil;
      try
        vClient.Post('', vResp);
      finally
        vResp.Free;
      end;
    finally
      vClient.Free;
    end;
  finally
    vRoot.Free;
  end;
end;

{ TRALMetricsRegistry }

constructor TRALMetricsRegistry.Create;
const
  cBuckets: array[0..10] of Double = (0.005, 0.01, 0.025, 0.05, 0.1, 0.25, 0.5, 1,
    2.5, 5, 10);
var
  vInt: IntegerRAL;
begin
  inherited Create;
  FLock := TCriticalSection.Create;
  FCounts := TStringList.Create;
  FCounts.Sorted := True;
  FDurations := TStringList.Create;
  FDurations.Sorted := True;
  FDurations.OwnsObjects := False;
  FPhases := TStringList.Create;
  FPhases.Sorted := True;
  FPhases.OwnsObjects := False;
  FReferences := 1;
  SetLength(FBuckets, Length(cBuckets));
  for vInt := 0 to High(cBuckets) do
    FBuckets[vInt] := cBuckets[vInt];
end;

type
  /// The histogram of one method and route: counts per bucket, sum and count.
  TRALHistogram = class
  public
    /// Count per bucket.
    Buckets: array of Int64RAL;
    /// Observations.
    Count: Int64RAL;
    /// Sum of the observed seconds.
    Sum: Double;
  end;

destructor TRALMetricsRegistry.Destroy;
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to FDurations.Count - 1 do
    FDurations.Objects[vInt].Free;
  FreeAndNil(FDurations);
  for vInt := 0 to FPhases.Count - 1 do
    FPhases.Objects[vInt].Free;
  FreeAndNil(FPhases);
  FreeAndNil(FCounts);
  FreeAndNil(FLock);
  inherited Destroy;
end;

procedure TRALMetricsRegistry.AddRef;
begin
  RALAtomicInc(FReferences);
end;

procedure TRALMetricsRegistry.Release;
begin
  if RALAtomicDec(FReferences) = 0 then
    Free;
end;

procedure TRALMetricsRegistry.RequestDone(ARequest: TRALRequest);
var
  vSeconds: Double;
  vNow: Int64RAL;
  vMethod, vRoute: StringRAL;
begin
  try
    vSeconds := 0;
    vNow := RALTickMicro;
    if ARequest.StartTick > 0 then
      vSeconds := (vNow - ARequest.StartTick) / 1000000;
    vMethod := RALMethodToHTTPMethod(ARequest.Method);
    vRoute := RouteLabel(ARequest);
    Done(vMethod, vRoute, ARequest.ResponseStatus, vSeconds);
    if (ARequest.StartTick > 0) and (ARequest.HandlerStartTick >= ARequest.StartTick) and
       (ARequest.HandlerEndTick >= ARequest.HandlerStartTick) then
      DonePhases(vMethod, vRoute,
        (ARequest.HandlerStartTick - ARequest.StartTick) / 1000000,
        (ARequest.HandlerEndTick - ARequest.HandlerStartTick) / 1000000,
        (vNow - ARequest.HandlerEndTick) / 1000000);
  finally
    Release;
  end;
end;

procedure TRALMetricsRegistry.Started;
begin
  RALAtomicInc(FInFlight);
end;

/// A label value as Prometheus escapes it: backslash, double quote, line feed.
function LabelValue(const AValue: StringRAL): StringRAL;
begin
  Result := StringRAL(StringReplace(StringReplace(StringReplace(string(AValue), '\', '\\',
    [rfReplaceAll]), '"', '\"', [rfReplaceAll]), #10, '\n', [rfReplaceAll]));
end;

procedure TRALMetricsRegistry.Done(const AMethod, ARoute: StringRAL; AStatus: IntegerRAL;
  ASeconds: Double);
var
  vKey: string;
  vIdx: Integer;
begin
  RALAtomicDec(FInFlight);
  FLock.Enter;
  try
    vKey := 'method="' + string(LabelValue(AMethod)) + '",route="' +
      string(LabelValue(ARoute)) + '",status="' + IntToStr(AStatus) + '"';
    if FCounts.Find(vKey, vIdx) then
      FCounts.Objects[vIdx] := TObject(PtrUInt(FCounts.Objects[vIdx]) + 1)
    else
      FCounts.AddObject(vKey, TObject(PtrUInt(1)));
    Observe(FDurations, 'method="' + string(LabelValue(AMethod)) + '",route="' +
      string(LabelValue(ARoute)) + '"', ASeconds);
  finally
    FLock.Leave;
  end;
end;

procedure TRALMetricsRegistry.DonePhases(const AMethod, ARoute: StringRAL; ABefore,
  AHandler, AAfter: Double);
var
  vKey: string;
begin
  vKey := 'method="' + string(LabelValue(AMethod)) + '",route="' +
    string(LabelValue(ARoute)) + '",phase="';
  FLock.Enter;
  try
    Observe(FPhases, vKey + 'before"', ABefore);
    Observe(FPhases, vKey + 'handler"', AHandler);
    Observe(FPhases, vKey + 'after"', AAfter);
  finally
    FLock.Leave;
  end;
end;

procedure TRALMetricsRegistry.Observe(AList: TStringList; const AKey: string;
  ASeconds: Double);
var
  vIdx, vInt: Integer;
  vHist: TRALHistogram;
begin
  if AList.Find(AKey, vIdx) then
    vHist := TRALHistogram(AList.Objects[vIdx])
  else
  begin
    vHist := TRALHistogram.Create;
    SetLength(vHist.Buckets, Length(FBuckets));
    AList.AddObject(AKey, vHist);
  end;
  Inc(vHist.Count);
  vHist.Sum := vHist.Sum + ASeconds;
  for vInt := 0 to High(FBuckets) do
    if ASeconds <= FBuckets[vInt] then
      Inc(vHist.Buckets[vInt]);
end;

/// Writes the histograms of AList as the Prometheus histogram AName.
procedure RenderHistograms(AOut: TStrings; const AName: string; AList: TStringList;
  const ABuckets: array of Double);
var
  vInt, vB: Integer;
  vHist: TRALHistogram;
begin
  for vInt := 0 to AList.Count - 1 do
  begin
    vHist := TRALHistogram(AList.Objects[vInt]);
    for vB := 0 to High(ABuckets) do
      AOut.Add(AName + '_bucket{' + AList[vInt] + ',le="' +
        FloatToStr(ABuckets[vB], RALInvariantFormat) + '"} ' + IntToStr(vHist.Buckets[vB]));
    AOut.Add(AName + '_bucket{' + AList[vInt] + ',le="+Inf"} ' + IntToStr(vHist.Count));
    AOut.Add(AName + '_sum{' + AList[vInt] + '} ' + FloatToStr(vHist.Sum, RALInvariantFormat));
    AOut.Add(AName + '_count{' + AList[vInt] + '} ' + IntToStr(vHist.Count));
  end;
end;

function TRALMetricsRegistry.Render: StringRAL;
var
  vOut: TStringList;
  vInt: Integer;
begin
  vOut := TStringList.Create;
  try
    FLock.Enter;
    try
      vOut.Add('# HELP ral_http_requests_total Requests answered, by method, route and status.');
      vOut.Add('# TYPE ral_http_requests_total counter');
      for vInt := 0 to FCounts.Count - 1 do
        vOut.Add('ral_http_requests_total{' + FCounts[vInt] + '} ' +
          IntToStr(PtrUInt(FCounts.Objects[vInt])));
      vOut.Add('# HELP ral_http_request_duration_seconds Time to answer, by method and route.');
      vOut.Add('# TYPE ral_http_request_duration_seconds histogram');
      RenderHistograms(vOut, 'ral_http_request_duration_seconds', FDurations, FBuckets);
      if FPhases.Count > 0 then
      begin
        vOut.Add('# HELP ral_http_request_phase_seconds Time of each phase (before the ' +
          'handler, the handler, after it), by method, route and phase.');
        vOut.Add('# TYPE ral_http_request_phase_seconds histogram');
        RenderHistograms(vOut, 'ral_http_request_phase_seconds', FPhases, FBuckets);
      end;
    finally
      FLock.Leave;
    end;
    vOut.Add('# HELP ral_http_requests_in_flight Requests being answered now.');
    vOut.Add('# TYPE ral_http_requests_in_flight gauge');
    vOut.Add('ral_http_requests_in_flight ' + IntToStr(FInFlight));
    vOut.LineBreak := #10;
    Result := StringRAL(vOut.Text);
  finally
    vOut.Free;
  end;
end;

{ TRALMetricsPlugin }

constructor TRALMetricsPlugin.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FRegistry := TRALMetricsRegistry.Create;
  FRoutes := TRALRoutes.Create(Self);
  SetPath('/metrics');
end;

destructor TRALMetricsPlugin.Destroy;
begin
  FreeAndNil(FRoutes);
  FRegistry.Release;
  inherited Destroy;
end;

function TRALMetricsPlugin.Phases: TRALPluginPhases;
begin
  Result := [ppValidate, ppProcess, ppResolveRoute];
end;

procedure TRALMetricsPlugin.SetPath(const AValue: StringRAL);
var
  vRoute: TRALRoute;
begin
  FPath := FixRoute(AValue);
  FRoutes.Clear;
  vRoute := TRALRoute(FRoutes.Add);
  vRoute.Route := FPath;
  vRoute.AllowedMethods := [amGET, amHEAD];
  if FPublicPath then
    vRoute.SkipAuthMethods := [amALL];
end;

procedure TRALMetricsPlugin.SetPublicPath(const AValue: boolean);
begin
  FPublicPath := AValue;
  SetPath(FPath);
end;

procedure TRALMetricsPlugin.ValidateRequest(ARequest: TRALRequest; AResponse: TRALResponse);
begin
  if FPhaseTimes then
    ARequest.TimePhases := True;
  FRegistry.AddRef;
  FRegistry.Started;
  ARequest.AddFinishHandler({$IFDEF FPC}@{$ENDIF}FRegistry.RequestDone);
end;

function TRALMetricsPlugin.ResolveRoute(ARequest: TRALRequest;
  AResponse: TRALResponse): TRALRoute;
begin
  Result := FRoutes.CanAnswerRoute(ARequest);
end;

function TRALMetricsPlugin.Render: StringRAL;
var
  vExtra: TStringList;
begin
  Result := FRegistry.Render;
  if Assigned(FOnCollect) then
  begin
    vExtra := TStringList.Create;
    try
      FOnCollect(Self, vExtra);
      vExtra.LineBreak := #10;
      Result := Result + StringRAL(vExtra.Text);
    finally
      vExtra.Free;
    end;
  end;
end;

procedure TRALMetricsPlugin.ProcessRequest(ARequest: TRALRequest; AResponse: TRALResponse;
  var AHandled: boolean);
begin
  if ARequest.RouteOwner <> Self then
    Exit;
  AHandled := True;
  if not (ARequest.Method in [amGET, amHEAD]) then
  begin
    AResponse.Answer(HTTP_MethodNotAllowed);
    AResponse.AddHeader('Allow', 'GET, HEAD');
    Exit;
  end;
  AResponse.Answer(HTTP_OK, Render, 'text/plain; version=0.0.4; charset=utf-8');
end;

{ TRALHealthCheck }

procedure TRALHealthCheck.AssignTo(Dest: TPersistent);
begin
  if Dest is TRALHealthCheck then
  begin
    TRALHealthCheck(Dest).Name := FName;
    TRALHealthCheck(Dest).OnCheck := FOnCheck;
  end
  else
    inherited AssignTo(Dest);
end;

function TRALHealthCheck.GetDisplayName: string;
begin
  Result := string(FName);
end;

{ TRALHealthChecks }

function TRALHealthChecks.AddCheck(const AName: StringRAL;
  AOnCheck: TRALOnHealthCheck): TRALHealthCheck;
begin
  Result := TRALHealthCheck(Add);
  Result.Name := AName;
  Result.OnCheck := AOnCheck;
end;

{ TRALHealthPlugin }

constructor TRALHealthPlugin.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FChecks := TRALHealthChecks.Create(Self, TRALHealthCheck);
  FRoutes := TRALRoutes.Create(Self);
  FLivePath := '/health/live';
  FReadyPath := '/health/ready';
  Rebuild;
end;

destructor TRALHealthPlugin.Destroy;
begin
  FreeAndNil(FRoutes);
  FreeAndNil(FChecks);
  inherited Destroy;
end;

function TRALHealthPlugin.Phases: TRALPluginPhases;
begin
  Result := [ppProcess, ppResolveRoute];
end;

procedure TRALHealthPlugin.Rebuild;
var
  vRoute: TRALRoute;
begin
  FRoutes.Clear;
  vRoute := TRALRoute(FRoutes.Add);
  vRoute.Name := 'live';
  vRoute.Route := FLivePath;
  vRoute.AllowedMethods := [amGET, amHEAD];
  vRoute.SkipAuthMethods := [amALL];
  vRoute := TRALRoute(FRoutes.Add);
  vRoute.Name := 'ready';
  vRoute.Route := FReadyPath;
  vRoute.AllowedMethods := [amGET, amHEAD];
  vRoute.SkipAuthMethods := [amALL];
end;

procedure TRALHealthPlugin.SetChecks(const AValue: TRALHealthChecks);
begin
  FChecks.Assign(AValue);
end;

procedure TRALHealthPlugin.SetLivePath(const AValue: StringRAL);
begin
  FLivePath := FixRoute(AValue);
  Rebuild;
end;

procedure TRALHealthPlugin.SetReadyPath(const AValue: StringRAL);
begin
  FReadyPath := FixRoute(AValue);
  Rebuild;
end;

function TRALHealthPlugin.ResolveRoute(ARequest: TRALRequest;
  AResponse: TRALResponse): TRALRoute;
begin
  Result := FRoutes.CanAnswerRoute(ARequest);
end;

function TRALHealthPlugin.Ready(out ABody: StringRAL): boolean;
var
  vJson, vChecks, vItem: TRALJSONObject;
  vArr: TRALJSONArray;
  vInt: IntegerRAL;
  vCheck: TRALHealthCheck;
  vHealthy: boolean;
  vOutput: StringRAL;
begin
  Result := True;
  vJson := TRALJSONObject.Create;
  try
    vChecks := TRALJSONObject.Create;
    for vInt := 0 to FChecks.Count - 1 do
    begin
      vCheck := TRALHealthCheck(FChecks.Items[vInt]);
      vHealthy := True;
      vOutput := '';
      try
        if Assigned(vCheck.OnCheck) then
          vCheck.OnCheck(vCheck, vHealthy, vOutput);
      except
        on e: Exception do
        begin
          { the message (hosts, users, paths) goes out on a public route only
            where the server shows error details }
          vHealthy := False;
          if Server is TRALServer then
            vOutput := TRALServer(Server).ErrorText(e)
          else
            vOutput := StringRAL(SError500);
        end;
      end;
      Result := Result and vHealthy;
      vItem := TRALJSONObject.Create;
      if vHealthy then
        vItem.Add('status', 'pass')
      else
        vItem.Add('status', 'fail');
      if vOutput <> '' then
        vItem.Add('output', vOutput);
      vArr := TRALJSONArray.Create;
      vArr.Add(vItem);
      vChecks.Add(vCheck.Name, vArr);
    end;
    if Result then
      vJson.Add('status', 'pass')
    else
      vJson.Add('status', 'fail');
    vJson.Add('checks', vChecks);
    ABody := vJson.ToJSON;
  finally
    vJson.Free;
  end;
end;

procedure TRALHealthPlugin.ProcessRequest(ARequest: TRALRequest; AResponse: TRALResponse;
  var AHandled: boolean);
var
  vBody: StringRAL;
begin
  if ARequest.RouteOwner <> Self then
    Exit;
  AHandled := True;
  if not (ARequest.Method in [amGET, amHEAD]) then
  begin
    AResponse.Answer(HTTP_MethodNotAllowed);
    AResponse.AddHeader('Allow', 'GET, HEAD');
    Exit;
  end;
  AResponse.AddHeader('Cache-Control', 'no-store');
  if TRALRoute(ARequest.ResolvedRoute).Name = 'live' then
    AResponse.Answer(HTTP_OK, '{"status":"pass"}', 'application/health+json')
  else if Ready(vBody) then
    AResponse.Answer(HTTP_OK, vBody, 'application/health+json')
  else
    AResponse.Answer(HTTP_ServiceUnavailable, vBody, 'application/health+json');
end;

end.
