{ The types the whole stress tool shares: the configuration of a run, the
  kinds of error and how each one stops the ramp, the result of a step and the
  summary, with the score. No LCL, no RAL. }
unit RALStressTypes;

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes;

const
  /// Version of the tool, written in every report.
  cStressVersion = '0.3.0';

type
  /// What went wrong with a request or a connection.
  TStressErrorKind = (
    /// No error.
    sekNone,
    /// The connection was refused or could not be made (server).
    sekConnect,
    /// The connection closed or was reset during a request (server).
    sekClosed,
    /// No answer within the timeout (server).
    sekTimeout,
    /// A 4xx status (server).
    sekStatus4xx,
    /// A 5xx status (server).
    sekStatus5xx,
    /// Any other status outside 2xx: 1xx left over, 3xx (server).
    sekStatusOther,
    /// The body is not the one expected (server).
    sekBody,
    /// The answer is not valid HTTP, or TLS failed (server).
    sekProtocol,
    /// Out of descriptors, ephemeral ports or memory on this machine (client).
    sekClientLimit,
    /// This process used more CPU than allowed during a step (client).
    sekClientCPU);

  /// Why a run ended.
  TStressStopReason = (
    /// Still running.
    ssrNone,
    /// The server failed a request (TStressErrorKind of the server).
    ssrServerError,
    /// This machine hit a limit first: the capacity measured is a minimum.
    ssrClientLimit,
    /// The ceiling was held for the hold time without error.
    ssrCeiling,
    /// Stopped by the user (Ctrl+C, the Stop button).
    ssrInterrupted,
    /// The configuration is invalid or the first probe failed.
    ssrConfig);

  /// The protocol the load speaks.
  TStressProtocol = (
    /// HTTP/1.1 without TLS.
    sp11,
    /// HTTP/1.1 over TLS.
    sp11TLS,
    /// HTTP/2 over TLS, negotiated by ALPN.
    spH2,
    /// HTTP/2 without TLS, prior knowledge.
    spH2C,
    /// The QUIC of RAL (ALPN ralq1; only RAL servers speak it).
    spRALQuic,
    /// HTTP/3 (QUIC), through libcurl.
    spH3,
    /// A simulated server, for the tests and demonstrations.
    spFake);

  /// Everything a run needs; the defaults are the owner's (PLANO_STRESS D2, D4).
  TStressConfig = record
    /// Host name or address of the server.
    Host: string;
    /// TCP port.
    Port: Integer;
    /// Path and query of the endpoint ('/ping').
    Path: string;
    /// Protocol.
    Protocol: TStressProtocol;
    /// HTTP method.
    Method: string;
    /// Extra request headers, one 'Name: value' per line.
    Headers: string;
    /// Expected body of each answer; empty with CheckBody accepts any.
    ExpectedBody: string;
    /// Compare the body with ExpectedBody.
    CheckBody: boolean;
    /// Concurrency of the first step.
    StartConcurrency: Integer;
    /// Added concurrency per step, absolute.
    Increment: Integer;
    /// Added concurrency per step, in percent of the current; used when > 0.
    IncrementPercent: Double;
    /// Highest concurrency (the ceiling).
    MaxConcurrency: Integer;
    /// Length of a measured step, in milliseconds.
    StepMs: Integer;
    /// Length of the step at the ceiling, in milliseconds.
    HoldMs: Integer;
    /// Timeout of a request and of a connection, in milliseconds.
    TimeoutMs: Integer;
    /// Worker threads; 0 is one per processor.
    Threads: Integer;
    /// Server errors tolerated in a step before it fails (0: the first fails).
    Tolerance: Integer;
    /// CPU of this process (percent of the machine) above which a step is a client limit; 0 never.
    CPULimit: Double;
    /// Accept any server certificate (self-signed).
    Insecure: boolean;
    /// Name for SNI and the certificate check; empty is Host.
    ServerName: string;
    { Streams in flight per connection (HTTP/2, QUIC, HTTP/3): K connections =
      ceil(N / Streams), capped by what the server announces }
    Streams: Integer;
  end;

  /// The result of one step of the ramp.
  TStressStep = record
    /// Order of the step, from 1.
    Index: Integer;
    /// Concurrent requests in flight (users) during the step.
    Concurrency: Integer;
    /// Requests started in the measured window and finished (ok or not).
    Requests: Int64;
    /// Requests of the window that failed.
    Errors: Int64;
    /// Length of the measured window, us.
    WindowUs: Int64;
    /// Requests per second of the window.
    RPS: Double;
    /// Mean latency, us.
    AvgUs: Double;
    /// Latency percentiles, us.
    P50Us, P95Us, P99Us, MaxUs: Int64;
    /// CPU of this process during the step, percent of the machine.
    ClientCPU: Double;
    /// CPU of the whole machine during the step, percent.
    MachineCPU: Double;
    /// Connections opened for the step and the mean time each took (connect + TLS), us.
    Connects: Int64;
    ConnectAvgUs: Double;
    /// The step failed: the ramp stops here.
    Failed: boolean;
    /// The error that failed it.
    ErrorKind: TStressErrorKind;
    /// Text of that error.
    ErrorText: string;
    /// The step ran at the ceiling (hold).
    Hold: boolean;
  end;
  TStressSteps = array of TStressStep;

  /// What the run measured, in the owner's terms (PLANO_STRESS D3, D5).
  TStressSummary = record
    /// The server, as asked ('http://host:port/path').
    Target: string;
    /// The protocol asked for.
    Protocol: string;
    /// What the server answered with (HTTP version, TLS version, ALPN).
    Negotiated: string;
    /// The Server header of the first answer.
    ServerHeader: string;
    /// Why the run ended.
    StopReason: TStressStopReason;
    /// The error that ended it, in words.
    StopDetail: string;
    /// The kind of that error.
    StopKind: TStressErrorKind;
    /// Concurrency of the last step that finished without error (0: none did).
    Concurrency: Integer;
    /// Requests of every step, the failed one included.
    TotalRequests: Int64;
    /// Errors of every step.
    TotalErrors: Int64;
    /// Throughput, mean, percentiles of the last good step.
    RPS: Double;
    AvgMs: Double;
    P50Ms, P95Ms, P99Ms, MaxMs: Double;
    /// Highest throughput of any good step, and its concurrency.
    PeakRPS: Double;
    PeakConcurrency: Integer;
    /// Score S1 = sqrt(Concurrency x RPS) (PLANO_STRESS D5).
    Score: Double;
    /// The ceiling was held for the hold time.
    HeldCeiling: boolean;
    /// The run was stopped by the user.
    Interrupted: boolean;
    /// Start of the run (local time) and its length, s.
    Started: TDateTime;
    DurationS: Double;
    /// The steps.
    Steps: TStressSteps;
    /// The configuration of the run.
    Config: TStressConfig;
    /// Where it ran: system, processor, processors, libraries, tool version.
    OSName, CPUName, Libraries, ToolVersion: string;
    CPUCount: Integer;
    /// Warnings given before the run (server on this machine, descriptors).
    Warnings: string;
  end;

/// The defaults of the owner: 100 to 10 000 by 100, 30 s steps, 60 s hold, 30 s timeout.
function StressDefaultConfig: TStressConfig;
/// True for the kinds the server is to blame for.
function StressIsServerError(AKind: TStressErrorKind): boolean;
/// True for the kinds this machine is to blame for.
function StressIsClientLimit(AKind: TStressErrorKind): boolean;
/// The kind of an HTTP status: sekNone for 2xx.
function StressStatusKind(AStatus: Integer): TStressErrorKind;
/// Short name of a kind ('timeout', '5xx').
function StressKindName(AKind: TStressErrorKind): string;
/// Kind from its short name; sekNone when unknown.
function StressKindFromName(const AName: string): TStressErrorKind;
/// Short name of a stop reason ('server-error').
function StressReasonName(AReason: TStressStopReason): string;
/// Stop reason from its short name.
function StressReasonFromName(const AName: string): TStressStopReason;
/// Short name of a protocol ('http1', 'https1').
function StressProtocolName(AProtocol: TStressProtocol): string;
/// Protocol from its short name; False when unknown.
function StressProtocolFromName(const AName: string; out AProtocol: TStressProtocol): boolean;
/// The score S1 = sqrt(N x req/s).
function StressScore(AConcurrency: Integer; ARPS: Double): Double;
/// The concurrency of the step after one at ACurrent.
function StressNextConcurrency(const AConfig: TStressConfig; ACurrent: Integer): Integer;
{ Fills the figures of ASummary from its Steps (D3): concurrency, throughput and
  times of the last good step, totals of every step, the peak and the score }
procedure StressComputeSummary(var ASummary: TStressSummary);
/// The URL of the target ('http://host:port/path').
function StressTargetURL(const AConfig: TStressConfig): string;
{ Splits a URL ('http://host:port/path') into AConfig (Host, Port, Path,
  Protocol); False when it is not one }
function StressParseURL(const AURL: string; var AConfig: TStressConfig): boolean;
/// Empty when AConfig can run; else what is wrong.
function StressValidateConfig(const AConfig: TStressConfig): string;

implementation

uses
  Math;

const
  cKindNames: array[TStressErrorKind] of string = ('none', 'connect', 'closed',
    'timeout', '4xx', '5xx', 'status', 'body', 'protocol', 'client-limit', 'client-cpu');
  cReasonNames: array[TStressStopReason] of string = ('running', 'server-error',
    'client-limit', 'ceiling', 'interrupted', 'config');
  cProtocolNames: array[TStressProtocol] of string = ('http1', 'https1', 'h2', 'h2c',
    'ralquic', 'h3', 'fake');

function StressDefaultConfig: TStressConfig;
begin
  Result.Host := '';
  Result.Port := 0;
  Result.Path := '/ping';
  Result.Protocol := sp11;
  Result.Method := 'GET';
  Result.Headers := '';
  Result.ExpectedBody := 'pong';
  Result.CheckBody := True;
  Result.StartConcurrency := 100;
  Result.Increment := 100;
  Result.IncrementPercent := 0;
  Result.MaxConcurrency := 10000;
  Result.StepMs := 30000;
  Result.HoldMs := 60000;
  Result.TimeoutMs := 30000;
  Result.Threads := 0;
  Result.Tolerance := 0;
  Result.CPULimit := 90;
  Result.Insecure := False;
  Result.ServerName := '';
  Result.Streams := 100;
end;

function StressIsServerError(AKind: TStressErrorKind): boolean;
begin
  Result := AKind in [sekConnect, sekClosed, sekTimeout, sekStatus4xx, sekStatus5xx,
    sekStatusOther, sekBody, sekProtocol];
end;

function StressIsClientLimit(AKind: TStressErrorKind): boolean;
begin
  Result := AKind in [sekClientLimit, sekClientCPU];
end;

function StressStatusKind(AStatus: Integer): TStressErrorKind;
begin
  case AStatus div 100 of
    2: Result := sekNone;
    4: Result := sekStatus4xx;
    5: Result := sekStatus5xx;
  else
    Result := sekStatusOther;
  end;
end;

function StressKindName(AKind: TStressErrorKind): string;
begin
  Result := cKindNames[AKind];
end;

function StressKindFromName(const AName: string): TStressErrorKind;
var
  vKind: TStressErrorKind;
begin
  for vKind := Low(TStressErrorKind) to High(TStressErrorKind) do
    if SameText(cKindNames[vKind], AName) then
    begin
      Result := vKind;
      Exit;
    end;
  Result := sekNone;
end;

function StressReasonName(AReason: TStressStopReason): string;
begin
  Result := cReasonNames[AReason];
end;

function StressReasonFromName(const AName: string): TStressStopReason;
var
  vReason: TStressStopReason;
begin
  for vReason := Low(TStressStopReason) to High(TStressStopReason) do
    if SameText(cReasonNames[vReason], AName) then
    begin
      Result := vReason;
      Exit;
    end;
  Result := ssrNone;
end;

function StressProtocolName(AProtocol: TStressProtocol): string;
begin
  Result := cProtocolNames[AProtocol];
end;

function StressProtocolFromName(const AName: string; out AProtocol: TStressProtocol): boolean;
var
  vProtocol: TStressProtocol;
begin
  for vProtocol := Low(TStressProtocol) to High(TStressProtocol) do
    if SameText(cProtocolNames[vProtocol], AName) then
    begin
      AProtocol := vProtocol;
      Result := True;
      Exit;
    end;
  // the scheme names too
  Result := True;
  if SameText(AName, 'http') then
    AProtocol := sp11
  else if SameText(AName, 'https') then
    AProtocol := sp11TLS
  else if SameText(AName, 'ralq') then
    AProtocol := spRALQuic
  else
    Result := False;
end;

function StressScore(AConcurrency: Integer; ARPS: Double): Double;
begin
  if (AConcurrency <= 0) or (ARPS <= 0) then
    Result := 0
  else
    Result := Sqrt(AConcurrency * ARPS);
end;

function StressNextConcurrency(const AConfig: TStressConfig; ACurrent: Integer): Integer;
var
  vStep: Integer;
begin
  if AConfig.IncrementPercent > 0 then
    vStep := Ceil(ACurrent * AConfig.IncrementPercent / 100)
  else
    vStep := AConfig.Increment;
  if vStep < 1 then
    vStep := 1;
  Result := ACurrent + vStep;
  if Result > AConfig.MaxConcurrency then
    Result := AConfig.MaxConcurrency;
end;

procedure StressComputeSummary(var ASummary: TStressSummary);
var
  vInt, vGood: Integer;
begin
  ASummary.TotalRequests := 0;
  ASummary.TotalErrors := 0;
  ASummary.PeakRPS := 0;
  ASummary.PeakConcurrency := 0;
  vGood := -1;
  for vInt := 0 to High(ASummary.Steps) do
  begin
    Inc(ASummary.TotalRequests, ASummary.Steps[vInt].Requests);
    Inc(ASummary.TotalErrors, ASummary.Steps[vInt].Errors);
    if ASummary.Steps[vInt].Failed then
      Continue;
    vGood := vInt;
    if ASummary.Steps[vInt].RPS > ASummary.PeakRPS then
    begin
      ASummary.PeakRPS := ASummary.Steps[vInt].RPS;
      ASummary.PeakConcurrency := ASummary.Steps[vInt].Concurrency;
    end;
  end;
  if vGood < 0 then
  begin
    ASummary.Concurrency := 0;
    ASummary.RPS := 0;
    ASummary.AvgMs := 0;
    ASummary.P50Ms := 0;
    ASummary.P95Ms := 0;
    ASummary.P99Ms := 0;
    ASummary.MaxMs := 0;
  end
  else
    with ASummary.Steps[vGood] do
    begin
      ASummary.Concurrency := Concurrency;
      ASummary.RPS := RPS;
      ASummary.AvgMs := AvgUs / 1000;
      ASummary.P50Ms := P50Us / 1000;
      ASummary.P95Ms := P95Us / 1000;
      ASummary.P99Ms := P99Us / 1000;
      ASummary.MaxMs := MaxUs / 1000;
    end;
  ASummary.HeldCeiling := (vGood >= 0) and ASummary.Steps[vGood].Hold;
  ASummary.Score := StressScore(ASummary.Concurrency, ASummary.RPS);
end;

function StressTargetURL(const AConfig: TStressConfig): string;
var
  vScheme, vHost: string;
begin
  case AConfig.Protocol of
    sp11TLS, spH2, spH3: vScheme := 'https';
    spRALQuic: vScheme := 'ralq';
    spFake: vScheme := 'fake';
  else
    vScheme := 'http';
  end;
  vHost := AConfig.Host;
  if Pos(':', vHost) > 0 then
    vHost := '[' + vHost + ']';
  Result := Format('%s://%s:%d%s', [vScheme, vHost, AConfig.Port, AConfig.Path]);
end;

function StressParseURL(const AURL: string; var AConfig: TStressConfig): boolean;
var
  vRest, vHostPort: string;
  vPos: Integer;
  vProtocol: TStressProtocol;
begin
  Result := False;
  vPos := Pos('://', AURL);
  if vPos < 2 then
    Exit;
  if not StressProtocolFromName(Copy(AURL, 1, vPos - 1), vProtocol) then
    Exit;
  vRest := Copy(AURL, vPos + 3, MaxInt);
  vPos := Pos('/', vRest);
  if vPos > 0 then
  begin
    vHostPort := Copy(vRest, 1, vPos - 1);
    AConfig.Path := Copy(vRest, vPos, MaxInt);
  end
  else
  begin
    vHostPort := vRest;
    AConfig.Path := '/';
  end;
  if vHostPort = '' then
    Exit;
  if vProtocol in [sp11TLS, spH2, spH3, spRALQuic] then
    AConfig.Port := 443
  else
    AConfig.Port := 80;
  if vHostPort[1] = '[' then
  begin
    // [IPv6]:port
    vPos := Pos(']', vHostPort);
    if vPos = 0 then
      Exit;
    AConfig.Host := Copy(vHostPort, 2, vPos - 2);
    vHostPort := Copy(vHostPort, vPos + 1, MaxInt);
    if (vHostPort <> '') and (vHostPort[1] = ':') then
      AConfig.Port := StrToIntDef(Copy(vHostPort, 2, MaxInt), -1);
  end
  else
  begin
    vPos := Pos(':', vHostPort);
    if vPos > 0 then
    begin
      AConfig.Host := Copy(vHostPort, 1, vPos - 1);
      AConfig.Port := StrToIntDef(Copy(vHostPort, vPos + 1, MaxInt), -1);
    end
    else
      AConfig.Host := vHostPort;
  end;
  AConfig.Protocol := vProtocol;
  Result := (AConfig.Host <> '') and (AConfig.Port > 0) and (AConfig.Port < 65536);
end;

function StressValidateConfig(const AConfig: TStressConfig): string;
begin
  Result := '';
  if (AConfig.Protocol <> spFake) and (AConfig.Host = '') then
    Result := 'no host'
  else if (AConfig.Protocol <> spFake) and ((AConfig.Port <= 0) or (AConfig.Port > 65535)) then
    Result := 'invalid port'
  else if (AConfig.Path = '') or (AConfig.Path[1] <> '/') then
    Result := 'the endpoint must start with /'
  else if AConfig.StartConcurrency < 1 then
    Result := 'the starting concurrency must be at least 1'
  else if AConfig.MaxConcurrency < AConfig.StartConcurrency then
    Result := 'the ceiling is below the starting concurrency'
  else if (AConfig.Increment < 1) and (AConfig.IncrementPercent <= 0) then
    Result := 'the increment must be at least 1'
  else if AConfig.StepMs < 100 then
    Result := 'a step must last at least 0.1 s'
  else if AConfig.HoldMs < 0 then
    Result := 'invalid hold time'
  else if AConfig.TimeoutMs < 10 then
    Result := 'the timeout must be at least 10 ms'
  else if AConfig.Threads < 0 then
    Result := 'invalid number of threads'
  else if AConfig.Tolerance < 0 then
    Result := 'invalid tolerance'
  else if AConfig.Method = '' then
    Result := 'no method'
  else if AConfig.Streams < 1 then
    Result := 'at least one stream per connection';
end;

end.
