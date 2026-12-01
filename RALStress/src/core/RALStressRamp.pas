{ The ramp: opens the users of a step (outside the clock), measures a window,
  raises the concurrency and repeats until the server fails, this machine
  hits a limit, the ceiling is held, or the user stops it. Then the summary
  (PLANO_STRESS: Desenho, D2-D5). No LCL, no RAL. }
unit RALStressRamp;

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes,
  RALStressTypes, RALStressLoad, RALStressHistogram, RALStressClock;

type
  TStressStepEvent = procedure(Sender: TObject; const AStep: TStressStep) of object;
  TStressLogEvent = procedure(Sender: TObject; const AText: string) of object;

  TStressRamp = class
  private
    FConfig: TStressConfig;
    FInterrupted: boolean;
    FLoad: TStressLoad;
    FOnLog: TStressLogEvent;
    FOnStep: TStressStepEvent;
    FPhase: Integer;
    FWarnings: string;

    procedure Log(const AText: string);
    /// The next phase number; requests started from now on belong to it.
    function NextPhase: Integer;
    { Waits until no request of APhase is in flight, up to AMaxMs; False when
      some are still there }
    function Drain(APhase: Integer; AMaxMs: Integer): boolean;
    /// Waits until every request in flight finished, up to AMaxMs.
    procedure DrainAll(AMaxMs: Integer);
    /// The error that fails the step now, if any (tolerance applied).
    function StepError(AServerBase: Integer; out AText: string): TStressErrorKind;
  public
    { A ramp over ALoad (owned: freed with the ramp) with the load's
      configuration }
    constructor Create(ALoad: TStressLoad);
    destructor Destroy; override;

    { Runs the whole ramp and returns the summary. Blocks: a screen runs it
      on a thread of its own }
    function Run: TStressSummary;
    /// Stops the run at once (any thread): the summary comes out "interrupted".
    procedure Interrupt;

    property Load: TStressLoad read FLoad;
    /// A step ended (on the thread of Run).
    property OnStep: TStressStepEvent read FOnStep write FOnStep;
    /// A line of progress (on the thread of Run).
    property OnLog: TStressLogEvent read FOnLog write FOnLog;
    /// Warnings to put in the summary (given before Run).
    property Warnings: string read FWarnings write FWarnings;
  end;

/// Fills the environment of a summary (system, processor, tool version).
procedure StressFillEnvironment(var ASummary: TStressSummary);

implementation

var
  /// Numbers with a dot whatever the locale.
  cStressDot: TFormatSettings;

procedure StressFillEnvironment(var ASummary: TStressSummary);
begin
  ASummary.OSName := StressOSName;
  ASummary.CPUName := StressCPUName;
  ASummary.CPUCount := StressCPUCount;
  ASummary.ToolVersion := cStressVersion + ' (FPC ' + {$I %FPCVERSION%} + ' ' +
    {$I %FPCTARGETCPU%} + '-' + {$I %FPCTARGETOS%} + ')';
end;

{ TStressRamp }

constructor TStressRamp.Create(ALoad: TStressLoad);
begin
  inherited Create;
  FLoad := ALoad;
  FConfig := ALoad.Config;
end;

destructor TStressRamp.Destroy;
begin
  FLoad.Free;
  inherited Destroy;
end;

procedure TStressRamp.Interrupt;
begin
  FInterrupted := True;
end;

procedure TStressRamp.Log(const AText: string);
begin
  if Assigned(FOnLog) then
    FOnLog(Self, AText);
end;

function TStressRamp.NextPhase: Integer;
begin
  Inc(FPhase);
  FLoad.SetPhase(FPhase);
  Result := FPhase;
end;

function TStressRamp.Drain(APhase: Integer; AMaxMs: Integer): boolean;
var
  vEnd: Int64;
begin
  vEnd := StressNowUs + Int64(AMaxMs) * 1000;
  repeat
    Result := FLoad.InFlight(APhase) = 0;
    if Result or (StressNowUs >= vEnd) then
      Exit;
    Sleep(5);
  until False;
end;

procedure TStressRamp.DrainAll(AMaxMs: Integer);
var
  vEnd: Int64;
begin
  vEnd := StressNowUs + Int64(AMaxMs) * 1000;
  while (FLoad.InFlightAll > 0) and (StressNowUs < vEnd) do
    Sleep(10);
end;

function TStressRamp.StepError(AServerBase: Integer; out AText: string): TStressErrorKind;
begin
  AText := '';
  Result := sekNone;
  if FLoad.ClientErrors > 0 then
    Result := FLoad.FirstError(AText)
  else if FLoad.ServerErrors - AServerBase > FConfig.Tolerance then
    Result := FLoad.FirstError(AText);
  // the first error kept may be a tolerated one of the server: still the step's
  if (Result = sekNone) and ((FLoad.ClientErrors > 0) or
    (FLoad.ServerErrors - AServerBase > FConfig.Tolerance)) then
  begin
    Result := sekProtocol;
    AText := 'error';
  end;
end;

function TStressRamp.Run: TStressSummary;
var
  vSummary: TStressSummary;
  vStep: TStressStep;
  vHist: TStressHistogram;
  vStats, vOpenStats: TStressPhaseStats;
  vN, vIndex, vPhaseOpen, vPhaseWin, vPhaseNext, vServerBase, vDurMs: Integer;
  vKind: TStressErrorKind;
  vText: string;
  vT0, vTWin0, vTWin1, vWaitEnd: Int64;
  vCPU0, vCPU1: TStressCPUSample;
  vMessage: string;
  vStopped, vOpenFailed: boolean;
begin
  Finalize(vSummary);
  FillChar(vSummary, SizeOf(vSummary), 0);
  vSummary.Config := FConfig;
  vSummary.Target := StressTargetURL(FConfig);
  vSummary.Protocol := StressProtocolName(FConfig.Protocol);
  vSummary.Started := Now;
  vSummary.Warnings := FWarnings;
  StressFillEnvironment(vSummary);
  vT0 := StressNowUs;

  vMessage := StressValidateConfig(FConfig);
  if vMessage <> '' then
  begin
    vSummary.StopReason := ssrConfig;
    vSummary.StopDetail := vMessage;
    Result := vSummary;
    Exit;
  end;

  try
    FLoad.Probe;
  except
    on e: Exception do
    begin
      vSummary.StopReason := ssrConfig;
      vSummary.StopDetail := e.Message;
      vSummary.Libraries := FLoad.Libraries;
      vSummary.DurationS := (StressNowUs - vT0) / 1e6;
      Result := vSummary;
      Exit;
    end;
  end;
  vSummary.Negotiated := FLoad.Negotiated;
  vSummary.ServerHeader := FLoad.ServerHeader;
  vSummary.Libraries := FLoad.Libraries;
  Log(Format('target %s, negotiated %s', [vSummary.Target, vSummary.Negotiated]));

  vHist := TStressHistogram.Create;
  try
    FPhase := 0;
    FLoad.SetPhase(0);
    FLoad.Start;
    vN := FConfig.StartConcurrency;
    vIndex := 0;
    vStopped := False;
    vPhaseOpen := NextPhase;
    while not vStopped do
    begin
      Inc(vIndex);
      FillChar(vStep, SizeOf(vStep), 0);
      vStep.Index := vIndex;
      vStep.Concurrency := vN;
      vStep.Hold := vN >= FConfig.MaxConcurrency;
      FLoad.ResetError;
      vServerBase := FLoad.ServerErrors;

      // 1. the users the step lacks, outside the clock
      if vN > FLoad.Users then
        FLoad.AddUsers(vN - FLoad.Users);
      vWaitEnd := StressNowUs + Int64(FConfig.TimeoutMs) * 1000;
      vKind := sekNone;
      while (FLoad.ReadyUsers < vN) and not FInterrupted do
      begin
        vKind := StepError(vServerBase, vText);
        if vKind <> sekNone then
          Break;
        if StressNowUs >= vWaitEnd then
        begin
          vKind := sekTimeout;
          vText := Format('%d of %d connections open after %d ms',
            [FLoad.ReadyUsers, vN, FConfig.TimeoutMs]);
          Break;
        end;
        Sleep(5);
      end;

      // 2. the measured window
      vOpenFailed := (vKind <> sekNone) or FInterrupted;
      vPhaseWin := NextPhase;
      vCPU0 := StressCPUSample;
      vTWin0 := StressNowUs;
      if vStep.Hold then
        vDurMs := FConfig.HoldMs
      else
        vDurMs := FConfig.StepMs;
      if vDurMs < 100 then
        vDurMs := 100;
      if (vKind = sekNone) and not FInterrupted then
        Log(Format('step %d: %d concurrent', [vIndex, vN]));
      while (vKind = sekNone) and not FInterrupted and
        (StressNowUs - vTWin0 < Int64(vDurMs) * 1000) do
      begin
        Sleep(10);
        vKind := StepError(vServerBase, vText);
      end;
      vTWin1 := StressNowUs;
      vCPU1 := StressCPUSample;

      // 3. close the window: what starts now belongs to the next step's opening
      vPhaseNext := NextPhase;
      if (vKind <> sekNone) or FInterrupted then
      begin
        FLoad.StopSending;
        vStopped := True;
      end;
      // the requests of the window finish (or time out: an error of this step)
      Drain(vPhaseWin, FConfig.TimeoutMs + 2000);
      Drain(vPhaseOpen, 1000);
      if vKind = sekNone then
        vKind := StepError(vServerBase, vText);
      vHist.Clear;
      FLoad.Collect(vPhaseWin, vHist, vStats);
      FLoad.Collect(vPhaseOpen, nil, vOpenStats);

      vStep.Requests := vStats.Requests;
      vStep.Errors := vStats.Errors + vOpenStats.Errors;
      vStep.WindowUs := vTWin1 - vTWin0;
      // failed while opening: there was no window, so no throughput either
      if vOpenFailed then
        vStep.WindowUs := 0;
      if vStep.WindowUs > 0 then
        vStep.RPS := vStats.Requests * 1e6 / vStep.WindowUs;
      vStep.AvgUs := vHist.Mean;
      vStep.P50Us := vHist.Percentile(50);
      vStep.P95Us := vHist.Percentile(95);
      vStep.P99Us := vHist.Percentile(99);
      vStep.MaxUs := vHist.Max;
      vStep.ClientCPU := FLoad.ClientCPU(vCPU0, vCPU1);
      vStep.MachineCPU := StressMachineCPU(vCPU0, vCPU1);
      vStep.Connects := vOpenStats.Connects + vStats.Connects;
      if vStep.Connects > 0 then
        vStep.ConnectAvgUs := (vOpenStats.ConnectUs + vStats.ConnectUs) / vStep.Connects;

      // this process saturated the machine: the numbers are the client's
      if (vKind = sekNone) and not FInterrupted and (FConfig.CPULimit > 0) and
        (vStep.ClientCPU > FConfig.CPULimit) then
      begin
        vKind := sekClientCPU;
        vText := Format('the client used %.0f%% of the CPU (limit %.0f%%)',
          [vStep.ClientCPU, FConfig.CPULimit]);
        FLoad.StopSending;
        vStopped := True;
      end;

      if vKind <> sekNone then
      begin
        vStep.Failed := True;
        vStep.ErrorKind := vKind;
        vStep.ErrorText := vText;
        vSummary.StopKind := vKind;
        vSummary.StopDetail := vText;
        if StressIsClientLimit(vKind) then
          vSummary.StopReason := ssrClientLimit
        else
          vSummary.StopReason := ssrServerError;
      end
      else if FInterrupted then
      begin
        // a window cut short is no sustained step
        vStep.Failed := True;
        vStep.ErrorText := 'interrupted';
        vSummary.StopReason := ssrInterrupted;
        vSummary.StopDetail := 'interrupted by the user';
      end
      else if vStep.Hold then
      begin
        vSummary.StopReason := ssrCeiling;
        vSummary.StopDetail := Format('held %d concurrent for %s s',
          [vN, FloatToStr(FConfig.HoldMs / 1000, cStressDot)]);
        vStopped := True;
      end;

      SetLength(vSummary.Steps, Length(vSummary.Steps) + 1);
      vSummary.Steps[High(vSummary.Steps)] := vStep;
      if Assigned(FOnStep) then
        FOnStep(Self, vStep);
      if not vStopped then
        vN := StressNextConcurrency(FConfig, vN);
      vPhaseOpen := vPhaseNext;
    end;

    FLoad.StopSending;
    DrainAll(FConfig.TimeoutMs + 2000);
    FLoad.Shutdown;
  finally
    vHist.Free;
  end;
  vSummary.Interrupted := vSummary.StopReason = ssrInterrupted;
  vSummary.DurationS := (StressNowUs - vT0) / 1e6;
  StressComputeSummary(vSummary);
  Result := vSummary;
end;

initialization
  cStressDot := DefaultFormatSettings;
  cStressDot.DecimalSeparator := '.';

end.
