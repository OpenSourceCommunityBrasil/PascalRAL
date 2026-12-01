{ The load a ramp drives, whatever the protocol: users (one request in flight
  each, a closed loop), the statistics of the workers and the first error.
  A transport descends from TStressLoad and gives Probe, Start, AddUsers and
  Shutdown; its worker threads call BeginRequest/EndRequest.

  Statistics never take a lock on the hot path: each worker thread owns a
  TStressWorker with a few slots, one per phase of the ramp (opening the
  connections of a step, its measured window, ...). A request is counted in
  the phase in which it started; the controller merges a phase once every
  request of it finished (InFlight = 0). No LCL, no RAL. }
unit RALStressLoad;

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, SyncObjs,
  RALStressTypes, RALStressHistogram, RALStressClock;

const
  /// Phases kept at once; a phase is collected before its slot comes round again.
  cStressSlots = 4;

type
  /// The configuration is invalid or the first request failed.
  EStressConfig = class(Exception);

  /// The figures of one phase in one worker.
  TStressSlot = class
  public
    /// Requests finished.
    Requests: Int64;
    /// Requests that failed, in total and by kind.
    Errors: Int64;
    Kinds: array[TStressErrorKind] of Int64;
    /// Latency of every request finished (failed ones included).
    Hist: TStressHistogram;
    /// Requests started and not finished; changed atomically.
    InFlight: Integer;
    /// Connections opened, and their time (connect + TLS), us.
    Connects: Int64;
    ConnectUs: Int64;

    constructor Create;
    destructor Destroy; override;
    /// Forgets the figures (InFlight stays).
    procedure Reset;
  end;

  /// The statistics of one worker thread.
  TStressWorker = class
  public
    Slots: array[0..cStressSlots - 1] of TStressSlot;

    constructor Create;
    destructor Destroy; override;
  end;

  /// The figures of one phase, merged from every worker.
  TStressPhaseStats = record
    Requests: Int64;
    Errors: Int64;
    Kinds: array[TStressErrorKind] of Int64;
    Connects: Int64;
    ConnectUs: Int64;
  end;

  TStressLoad = class
  private
    FConfig: TStressConfig;
    /// First error since ResetError, under FErrorLock.
    FErrorKind: TStressErrorKind;
    FErrorLock: TCriticalSection;
    FErrorText: string;
    /// Errors of the server and of the client, ever (atomic).
    FClientErrors: Integer;
    FServerErrors: Integer;
    /// The phase requests started now belong to.
    FPhase: Integer;
    FSending: boolean;
    FShuttingDown: boolean;
    /// Users ready (connected) and users asked for.
    FReady: Integer;
    FUsers: Integer;
    /// Every worker, and which of them this object frees.
    FWorkers: TList;
    FOwnedWorkers: TList;
    FWorkersLock: TCriticalSection;
  protected
    FLibraries: string;
    FNegotiated: string;
    FServerHeader: string;

    /// Adds AValue to the users asked for (AddUsers of a descendant).
    procedure AddUserCount(AValue: Integer);
    { Forgets the workers not owned (their threads are about to free them):
      nothing may be collected afterwards }
    procedure ForgetWorkers;
  public
    constructor Create(const AConfig: TStressConfig); virtual;
    destructor Destroy; override;

    { --- the transport side (worker threads) --- }

    { A new worker: AOwned frees it with the load, otherwise its thread does
      (and must outlive the last Collect) }
    function NewWorker(AOwned: boolean): TStressWorker;
    /// A request starts on AWorker: the phase it belongs to.
    function BeginRequest(AWorker: TStressWorker): Integer;
    { The request of phase APhase ended after ALatencyUs, with AKind (sekNone
      for success); an error is also reported }
    procedure EndRequest(AWorker: TStressWorker; APhase: Integer; ALatencyUs: Int64;
      AKind: TStressErrorKind; const AText: string);
    /// A connection opened in AUs microseconds (connect + TLS).
    procedure ConnectDone(AWorker: TStressWorker; AUs: Int64);
    /// A user became ready (open, and served once: it really takes part).
    procedure UserReady;
    /// An error outside a request (a connection that failed): counted and kept if first.
    procedure ReportError(AKind: TStressErrorKind; const AText: string);

    { --- the controller side --- }

    { Checks the target with one request and fills Negotiated and
      ServerHeader; raises EStressConfig when it fails }
    procedure Probe; virtual; abstract;
    /// Starts the workers.
    procedure Start; virtual; abstract;
    { Opens ACount more users (connections, or streams); returns at once, the
      users become ready later (ReadyUsers) or fail (ReportError) }
    procedure AddUsers(ACount: Integer); virtual; abstract;
    { Stops the workers and closes every connection; call after the last
      Collect }
    procedure Shutdown; virtual;
    /// CPU of the client between two samples, percent of the machine.
    function ClientCPU(const ABefore, AAfter: TStressCPUSample): Double; virtual;

    /// Requests started from now on belong to APhase.
    procedure SetPhase(APhase: Integer);
    /// Requests of APhase still in flight, every worker.
    function InFlight(APhase: Integer): Int64;
    /// Requests in flight of every phase.
    function InFlightAll: Int64;
    { Merges the figures of APhase into AHist and AStats and clears the slot
      for the phase that reuses it; call when InFlight(APhase) = 0 }
    procedure Collect(APhase: Integer; AHist: TStressHistogram; out AStats: TStressPhaseStats);
    /// Forgets the first error (a new step starts).
    procedure ResetError;
    /// The first error since ResetError; sekNone when there was none.
    function FirstError(out AText: string): TStressErrorKind;
    /// Users stop starting requests; the ones in flight finish.
    procedure StopSending;

    /// Errors of the client so far.
    function ClientErrors: Integer;
    /// Errors of the server so far.
    function ServerErrors: Integer;
    /// Users ready.
    function ReadyUsers: Integer;

    property Config: TStressConfig read FConfig;
    /// The libraries used, with versions.
    property Libraries: string read FLibraries;
    /// What the server answered the probe with.
    property Negotiated: string read FNegotiated;
    /// Users keep starting requests.
    property Sending: boolean read FSending;
    /// The Server header of the probe.
    property ServerHeader: string read FServerHeader;
    /// Shutdown runs: connections closing now are not errors.
    property ShuttingDown: boolean read FShuttingDown;
    /// Users asked for.
    property Users: Integer read FUsers;
  end;

implementation

{ TStressSlot }

constructor TStressSlot.Create;
begin
  inherited Create;
  Hist := TStressHistogram.Create;
end;

destructor TStressSlot.Destroy;
begin
  Hist.Free;
  inherited Destroy;
end;

procedure TStressSlot.Reset;
begin
  Requests := 0;
  Errors := 0;
  FillChar(Kinds, SizeOf(Kinds), 0);
  Hist.Clear;
  Connects := 0;
  ConnectUs := 0;
end;

{ TStressWorker }

constructor TStressWorker.Create;
var
  vInt: Integer;
begin
  inherited Create;
  for vInt := 0 to cStressSlots - 1 do
    Slots[vInt] := TStressSlot.Create;
end;

destructor TStressWorker.Destroy;
var
  vInt: Integer;
begin
  for vInt := 0 to cStressSlots - 1 do
    Slots[vInt].Free;
  inherited Destroy;
end;

{ TStressLoad }

constructor TStressLoad.Create(const AConfig: TStressConfig);
begin
  inherited Create;
  FConfig := AConfig;
  FErrorLock := TCriticalSection.Create;
  FWorkersLock := TCriticalSection.Create;
  FWorkers := TList.Create;
  FOwnedWorkers := TList.Create;
  FSending := True;
end;

destructor TStressLoad.Destroy;
var
  vInt: Integer;
begin
  for vInt := 0 to FOwnedWorkers.Count - 1 do
    TObject(FOwnedWorkers[vInt]).Free;
  FOwnedWorkers.Free;
  FWorkers.Free;
  FWorkersLock.Free;
  FErrorLock.Free;
  inherited Destroy;
end;

procedure TStressLoad.AddUserCount(AValue: Integer);
begin
  InterlockedExchangeAdd(FUsers, AValue);
end;

procedure TStressLoad.ForgetWorkers;
begin
  FWorkersLock.Acquire;
  try
    FWorkers.Assign(FOwnedWorkers);
  finally
    FWorkersLock.Release;
  end;
end;

function TStressLoad.NewWorker(AOwned: boolean): TStressWorker;
begin
  Result := TStressWorker.Create;
  FWorkersLock.Acquire;
  try
    FWorkers.Add(Result);
    if AOwned then
      FOwnedWorkers.Add(Result);
  finally
    FWorkersLock.Release;
  end;
end;

function TStressLoad.BeginRequest(AWorker: TStressWorker): Integer;
begin
  Result := FPhase;
  InterlockedIncrement(AWorker.Slots[Result mod cStressSlots].InFlight);
end;

procedure TStressLoad.EndRequest(AWorker: TStressWorker; APhase: Integer;
  ALatencyUs: Int64; AKind: TStressErrorKind; const AText: string);
var
  vSlot: TStressSlot;
begin
  vSlot := AWorker.Slots[APhase mod cStressSlots];
  Inc(vSlot.Requests);
  vSlot.Hist.Add(ALatencyUs);
  if AKind <> sekNone then
  begin
    Inc(vSlot.Errors);
    Inc(vSlot.Kinds[AKind]);
  end;
  // the figures above are visible before the count drops (full barrier)
  InterlockedDecrement(vSlot.InFlight);
  if AKind <> sekNone then
    ReportError(AKind, AText);
end;

procedure TStressLoad.ConnectDone(AWorker: TStressWorker; AUs: Int64);
var
  vSlot: TStressSlot;
begin
  vSlot := AWorker.Slots[FPhase mod cStressSlots];
  Inc(vSlot.Connects);
  Inc(vSlot.ConnectUs, AUs);
end;

procedure TStressLoad.UserReady;
begin
  InterlockedIncrement(FReady);
end;

procedure TStressLoad.ReportError(AKind: TStressErrorKind; const AText: string);
begin
  if FShuttingDown or (AKind = sekNone) then
    Exit;
  if StressIsClientLimit(AKind) then
    InterlockedIncrement(FClientErrors)
  else
    InterlockedIncrement(FServerErrors);
  FErrorLock.Acquire;
  try
    if FErrorKind = sekNone then
    begin
      FErrorKind := AKind;
      FErrorText := AText;
    end;
  finally
    FErrorLock.Release;
  end;
end;

procedure TStressLoad.Shutdown;
begin
  FShuttingDown := True;
  FSending := False;
end;

function TStressLoad.ClientCPU(const ABefore, AAfter: TStressCPUSample): Double;
begin
  Result := StressProcessCPU(ABefore, AAfter);
end;

procedure TStressLoad.SetPhase(APhase: Integer);
begin
  InterlockedExchange(FPhase, APhase);
end;

function TStressLoad.InFlight(APhase: Integer): Int64;
var
  vInt: Integer;
begin
  Result := 0;
  FWorkersLock.Acquire;
  try
    for vInt := 0 to FWorkers.Count - 1 do
      Inc(Result, InterlockedExchangeAdd(
        TStressWorker(FWorkers[vInt]).Slots[APhase mod cStressSlots].InFlight, 0));
  finally
    FWorkersLock.Release;
  end;
end;

function TStressLoad.InFlightAll: Int64;
var
  vInt: Integer;
begin
  Result := 0;
  for vInt := 0 to cStressSlots - 1 do
    Inc(Result, InFlight(vInt));
end;

procedure TStressLoad.Collect(APhase: Integer; AHist: TStressHistogram;
  out AStats: TStressPhaseStats);
var
  vInt: Integer;
  vKind: TStressErrorKind;
  vSlot: TStressSlot;
begin
  FillChar(AStats, SizeOf(AStats), 0);
  FWorkersLock.Acquire;
  try
    for vInt := 0 to FWorkers.Count - 1 do
    begin
      vSlot := TStressWorker(FWorkers[vInt]).Slots[APhase mod cStressSlots];
      ReadBarrier;
      Inc(AStats.Requests, vSlot.Requests);
      Inc(AStats.Errors, vSlot.Errors);
      for vKind := Low(TStressErrorKind) to High(TStressErrorKind) do
        Inc(AStats.Kinds[vKind], vSlot.Kinds[vKind]);
      Inc(AStats.Connects, vSlot.Connects);
      Inc(AStats.ConnectUs, vSlot.ConnectUs);
      if AHist <> nil then
        AHist.Merge(vSlot.Hist);
      vSlot.Reset;
    end;
  finally
    FWorkersLock.Release;
  end;
end;

procedure TStressLoad.ResetError;
begin
  FErrorLock.Acquire;
  try
    FErrorKind := sekNone;
    FErrorText := '';
  finally
    FErrorLock.Release;
  end;
end;

function TStressLoad.FirstError(out AText: string): TStressErrorKind;
begin
  FErrorLock.Acquire;
  try
    Result := FErrorKind;
    AText := FErrorText;
  finally
    FErrorLock.Release;
  end;
end;

procedure TStressLoad.StopSending;
begin
  FSending := False;
end;

function TStressLoad.ClientErrors: Integer;
begin
  Result := InterlockedExchangeAdd(FClientErrors, 0);
end;

function TStressLoad.ServerErrors: Integer;
begin
  Result := InterlockedExchangeAdd(FServerErrors, 0);
end;

function TStressLoad.ReadyUsers: Integer;
begin
  Result := InterlockedExchangeAdd(FReady, 0);
end;

end.
