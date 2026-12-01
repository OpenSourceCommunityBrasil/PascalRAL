{ A simulated server for the tests of the core and for trying the tool
  without a network: each user waits LatencyUs (plus up to JitterUs) for
  each answer, and errors come at the concurrency asked for. No sockets, no
  RAL. }
unit RALStressFake;

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, SyncObjs,
  RALStressTypes, RALStressLoad, RALStressClock;

type
  TStressFakeLoad = class;

  /// One simulated user: the time its answer is due.
  TStressFakeUser = record
    Busy: boolean;
    Phase: Integer;
    SentUs: Int64;
    DueUs: Int64;
  end;

  TStressFakeThread = class(TThread)
  private
    FIncoming: Integer;
    FLoad: TStressFakeLoad;
    FLock: TCriticalSection;
    FUsers: array of TStressFakeUser;
    FWorker: TStressWorker;
  protected
    procedure Execute; override;
  public
    constructor Create(ALoad: TStressFakeLoad);
    destructor Destroy; override;
    /// ACount more users for this thread.
    procedure Add(ACount: Integer);
  end;

  TStressFakeLoad = class(TStressLoad)
  private
    FThreads: TList;
    FRandom: Cardinal;
    FRandomLock: TCriticalSection;
  public
    /// Latency of every answer, us.
    LatencyUs: Integer;
    /// Extra latency, up to this many us at random.
    JitterUs: Integer;
    /// From this concurrency on, answers fail with FailKind (0: never).
    FailAt: Integer;
    FailKind: TStressErrorKind;
    { From this concurrency on, opening a user fails with ConnectFailKind
      (sekConnect: refused; sekClientLimit: out of descriptors); 0 never }
    ConnectFailAt: Integer;
    ConnectFailKind: TStressErrorKind;
    { From this concurrency on, the client CPU reads 99% (to test the
      client limit); 0 never }
    CPUAt: Integer;
    /// The probe fails (an invalid target).
    ProbeFails: boolean;
    /// Threads simulating the users.
    ThreadCount: Integer;

    constructor Create(const AConfig: TStressConfig); override;
    destructor Destroy; override;

    procedure Probe; override;
    procedure Start; override;
    procedure AddUsers(ACount: Integer); override;
    procedure Shutdown; override;
    function ClientCPU(const ABefore, AAfter: TStressCPUSample): Double; override;
    /// A random number below AMax (thread safe, repeatable).
    function NextRandom(AMax: Integer): Integer;
  end;

implementation

{ TStressFakeThread }

constructor TStressFakeThread.Create(ALoad: TStressFakeLoad);
begin
  FLoad := ALoad;
  FLock := TCriticalSection.Create;
  FWorker := ALoad.NewWorker(True);
  inherited Create(False);
end;

destructor TStressFakeThread.Destroy;
begin
  FLock.Free;
  inherited Destroy;
end;

procedure TStressFakeThread.Add(ACount: Integer);
begin
  FLock.Acquire;
  try
    Inc(FIncoming, ACount);
  finally
    FLock.Release;
  end;
end;

procedure TStressFakeThread.Execute;
var
  vInt, vNew, vOld: Integer;
  vNow: Int64;
  vKind: TStressErrorKind;
  vText: string;
begin
  while not Terminated do
  begin
    FLock.Acquire;
    try
      vNew := FIncoming;
      FIncoming := 0;
    finally
      FLock.Release;
    end;
    if vNew > 0 then
    begin
      vOld := Length(FUsers);
      SetLength(FUsers, vOld + vNew);
      for vInt := vOld to High(FUsers) do
      begin
        FUsers[vInt].Busy := False;
        FLoad.ConnectDone(FWorker, 0);
        FLoad.UserReady;
      end;
    end;
    vNow := StressNowUs;
    for vInt := 0 to High(FUsers) do
    begin
      if FUsers[vInt].Busy and (vNow >= FUsers[vInt].DueUs) then
      begin
        FUsers[vInt].Busy := False;
        vKind := sekNone;
        vText := '';
        if (FLoad.FailAt > 0) and (FLoad.Users >= FLoad.FailAt) then
        begin
          vKind := FLoad.FailKind;
          vText := 'simulated ' + StressKindName(vKind);
        end;
        FLoad.EndRequest(FWorker, FUsers[vInt].Phase, vNow - FUsers[vInt].SentUs, vKind, vText);
      end;
      if not FUsers[vInt].Busy and FLoad.Sending then
      begin
        FUsers[vInt].Busy := True;
        FUsers[vInt].Phase := FLoad.BeginRequest(FWorker);
        FUsers[vInt].SentUs := vNow;
        FUsers[vInt].DueUs := vNow + FLoad.LatencyUs;
        if FLoad.JitterUs > 0 then
          Inc(FUsers[vInt].DueUs, FLoad.NextRandom(FLoad.JitterUs));
      end;
    end;
    Sleep(1);
  end;
  // users still waiting end as they are: no answer comes
  for vInt := 0 to High(FUsers) do
    if FUsers[vInt].Busy then
      FLoad.EndRequest(FWorker, FUsers[vInt].Phase, StressNowUs - FUsers[vInt].SentUs,
        sekNone, '');
end;

{ TStressFakeLoad }

constructor TStressFakeLoad.Create(const AConfig: TStressConfig);
begin
  inherited Create(AConfig);
  FThreads := TList.Create;
  FRandomLock := TCriticalSection.Create;
  FRandom := 12345;
  LatencyUs := 2000;
  ThreadCount := 2;
  FailKind := sekStatus5xx;
  ConnectFailKind := sekConnect;
  FNegotiated := 'simulated';
  FLibraries := 'none (fake transport)';
end;

destructor TStressFakeLoad.Destroy;
begin
  Shutdown;
  FThreads.Free;
  FRandomLock.Free;
  inherited Destroy;
end;

function TStressFakeLoad.NextRandom(AMax: Integer): Integer;
begin
  FRandomLock.Acquire;
  try
    FRandom := FRandom * 1103515245 + 12345;
    Result := (FRandom shr 8) mod Cardinal(AMax);
  finally
    FRandomLock.Release;
  end;
end;

procedure TStressFakeLoad.Probe;
begin
  if ProbeFails then
    raise EStressConfig.Create('probe: simulated failure');
end;

procedure TStressFakeLoad.Start;
var
  vInt: Integer;
begin
  if ThreadCount < 1 then
    ThreadCount := 1;
  for vInt := 1 to ThreadCount do
    FThreads.Add(TStressFakeThread.Create(Self));
end;

procedure TStressFakeLoad.AddUsers(ACount: Integer);
var
  vInt, vThreads: Integer;
begin
  if (ConnectFailAt > 0) and (Users + ACount >= ConnectFailAt) then
  begin
    // the users below the limit open, the rest fail
    ACount := ConnectFailAt - 1 - Users;
    ReportError(ConnectFailKind, 'simulated ' + StressKindName(ConnectFailKind) +
      ' opening user ' + IntToStr(ConnectFailAt));
  end;
  if ACount <= 0 then
    Exit;
  AddUserCount(ACount);
  vThreads := FThreads.Count;
  for vInt := 0 to vThreads - 1 do
    TStressFakeThread(FThreads[vInt]).Add(ACount div vThreads +
      Ord(vInt < ACount mod vThreads));
end;

procedure TStressFakeLoad.Shutdown;
var
  vInt: Integer;
begin
  inherited Shutdown;
  for vInt := 0 to FThreads.Count - 1 do
    TStressFakeThread(FThreads[vInt]).Terminate;
  for vInt := 0 to FThreads.Count - 1 do
  begin
    TStressFakeThread(FThreads[vInt]).WaitFor;
    TStressFakeThread(FThreads[vInt]).Free;
  end;
  FThreads.Clear;
end;

function TStressFakeLoad.ClientCPU(const ABefore, AAfter: TStressCPUSample): Double;
begin
  if (CPUAt > 0) and (Users >= CPUAt) then
    Result := 99
  else
    Result := inherited ClientCPU(ABefore, AAfter);
end;

end.
