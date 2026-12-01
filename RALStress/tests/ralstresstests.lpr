program ralstresstests;

{ Tests of the RALStress core with the fake transport: the histogram against
  the exact order of the samples, the ramp stopping at the right step for
  each kind of error, server errors apart from client limits, the summary
  computed by hand, the HTTP/1.x parser and the reports. Exit code 0 when
  every check passed. No network, no RAL. }

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils, Classes, Math,
  RALStressTypes, RALStressClock, RALStressHistogram, RALStressLoad, RALStressRamp,
  RALStressReport, RALStressFake, RALStressHttpParser;

var
  GChecks, GFailures: Integer;

procedure Check(ACondition: boolean; const AWhat: string);
begin
  Inc(GChecks);
  if not ACondition then
  begin
    Inc(GFailures);
    WriteLn('  FAIL: ', AWhat);
  end;
end;

procedure Section(const AName: string);
begin
  WriteLn('- ', AName);
end;

{ --- histogram --- }

function CompareInt64(A, B: Pointer): Integer;
begin
  Result := CompareValue(PInt64(A)^, PInt64(B)^);
end;

procedure SortInt64(var AValues: array of Int64);

  procedure QSort(L, R: Integer);
  var
    I, J: Integer;
    P, T: Int64;
  begin
    repeat
      I := L;
      J := R;
      P := AValues[(L + R) shr 1];
      repeat
        while AValues[I] < P do Inc(I);
        while AValues[J] > P do Dec(J);
        if I <= J then
        begin
          T := AValues[I]; AValues[I] := AValues[J]; AValues[J] := T;
          Inc(I); Dec(J);
        end;
      until I > J;
      if L < J then QSort(L, J);
      L := I;
    until I >= R;
  end;

begin
  if Length(AValues) > 1 then
    QSort(0, High(AValues));
end;

function ExactPercentile(const ASorted: array of Int64; APercent: Double): Int64;
var
  vRank: Int64;
begin
  vRank := Ceil(APercent / 100 * Length(ASorted));
  if vRank < 1 then
    vRank := 1;
  Result := ASorted[vRank - 1];
end;

procedure TestHistogram;
const
  cPercents: array[0..5] of Double = (50, 90, 95, 99, 99.9, 100);
var
  vHist, vHalf1, vHalf2: TStressHistogram;
  vValues: array of Int64;
  vInt, vRound: Integer;
  vSum: Int64;
  vExact, vGot: Int64;
  vErr: Double;
  vPercent: Double;
begin
  Section('histogram');
  vHist := TStressHistogram.Create;
  vHalf1 := TStressHistogram.Create;
  vHalf2 := TStressHistogram.Create;
  try
    // exact below 256 us
    for vInt := 1 to 100 do
      vHist.Add(vInt);
    Check(vHist.Percentile(50) = 50, 'p50 of 1..100 = 50, got ' + IntToStr(vHist.Percentile(50)));
    Check(vHist.Percentile(95) = 95, 'p95 of 1..100 = 95, got ' + IntToStr(vHist.Percentile(95)));
    Check(vHist.Percentile(100) = 100, 'p100 = max');
    Check(Abs(vHist.Mean - 50.5) < 1e-9, 'mean of 1..100 = 50.5');
    Check((vHist.Min = 1) and (vHist.Max = 100), 'min and max exact');

    // random samples, 4 distributions, against the exact order (+-1%)
    RandSeed := 20261130;
    for vRound := 0 to 3 do
    begin
      vHist.Clear;
      vHalf1.Clear;
      vHalf2.Clear;
      SetLength(vValues, 200000);
      vSum := 0;
      for vInt := 0 to High(vValues) do
      begin
        case vRound of
          0: vValues[vInt] := 50 + Random(5000);                          // 50 us - 5 ms, flat
          1: vValues[vInt] := Round(Exp(Ln(50) + Random * Ln(60e6 / 50))); // log-flat up to 60 s
          2: vValues[vInt] := 1000 + Round(Abs(RandG(0, 1)) * 20000);     // half normal
        else
          // a long tail: 99% fast, 1% very slow
          if Random(100) = 0 then
            vValues[vInt] := 2000000 + Random(28000000)
          else
            vValues[vInt] := 300 + Random(700);
        end;
        Inc(vSum, vValues[vInt]);
        vHist.Add(vValues[vInt]);
        if vInt mod 2 = 0 then
          vHalf1.Add(vValues[vInt])
        else
          vHalf2.Add(vValues[vInt]);
      end;
      SortInt64(vValues);
      Check(vHist.Count = Length(vValues), 'count');
      Check(Abs(vHist.Mean - vSum / Length(vValues)) < 1e-6, 'mean exact');
      vHalf1.Merge(vHalf2);
      for vInt := 0 to High(cPercents) do
      begin
        vPercent := cPercents[vInt];
        vExact := ExactPercentile(vValues, vPercent);
        vGot := vHist.Percentile(vPercent);
        vErr := Abs(vGot - vExact) / Max(1, vExact);
        Check(vErr <= 0.01, Format('round %d p%g: exact %d, histogram %d (%.3f%%)',
          [vRound, vPercent, vExact, vGot, vErr * 100]));
        Check(vHalf1.Percentile(vPercent) = vGot, Format('round %d p%g merged = whole',
          [vRound, vPercent]));
        if vPercent = 95 then
          WriteLn(Format('    round %d: p95 exact %d us, histogram %d us, error %.3f%%',
            [vRound, vExact, vGot, vErr * 100]));
      end;
      Check(vHist.Max = vValues[High(vValues)], 'max exact');
      Check(vHist.Min = vValues[0], 'min exact');
    end;
    // beyond 67 s: last bucket, max kept
    vHist.Clear;
    vHist.Add(100000000);
    Check(vHist.Max = 100000000, 'max beyond the range kept');
    Check(vHist.Percentile(50) = 100000000, 'percentile beyond the range clamps to max');
  finally
    vHist.Free;
    vHalf1.Free;
    vHalf2.Free;
  end;
end;

{ --- summary and score --- }

procedure TestSummary;
var
  vSummary: TStressSummary;
  vConfig: TStressConfig;
begin
  Section('summary computed by hand');
  FillChar(vSummary, SizeOf(vSummary), 0);
  SetLength(vSummary.Steps, 3);
  with vSummary.Steps[0] do
  begin
    Index := 1; Concurrency := 100; Requests := 3000; Errors := 0; WindowUs := 3000000;
    RPS := 1000; AvgUs := 100000; P50Us := 90000; P95Us := 150000; P99Us := 180000; MaxUs := 200000;
  end;
  with vSummary.Steps[1] do
  begin
    Index := 2; Concurrency := 200; Requests := 5400; Errors := 0; WindowUs := 3000000;
    RPS := 1800; AvgUs := 111111; P50Us := 100000; P95Us := 250000; P99Us := 300000; MaxUs := 400000;
  end;
  with vSummary.Steps[2] do
  begin
    Index := 3; Concurrency := 300; Requests := 100; Errors := 1; WindowUs := 200000;
    RPS := 500; Failed := True; ErrorKind := sekStatus5xx;
  end;
  StressComputeSummary(vSummary);
  // by hand: the last good step is the second; totals of the three steps
  Check(vSummary.Concurrency = 200, 'concurrency held = 200');
  Check(vSummary.TotalRequests = 3000 + 5400 + 100, 'total requests = 8500');
  Check(vSummary.TotalErrors = 1, 'total errors = 1');
  Check(Abs(vSummary.RPS - 1800) < 1e-9, 'req/s of the last good step = 1800');
  Check(Abs(vSummary.AvgMs - 111.111) < 1e-9, 'avg = 111.111 ms');
  Check(Abs(vSummary.P95Ms - 250) < 1e-9, 'p95 = 250 ms');
  Check(Abs(vSummary.PeakRPS - 1800) < 1e-9, 'peak 1800');
  Check(vSummary.PeakConcurrency = 200, 'peak at 200');
  Check(Abs(vSummary.Score - 600) < 1e-9, 'score = sqrt(200 x 1800) = 600');
  Check(not vSummary.HeldCeiling, 'ceiling not held');

  // the first step failed: nothing sustained
  vSummary.Steps[0].Failed := True;
  SetLength(vSummary.Steps, 1);
  StressComputeSummary(vSummary);
  Check((vSummary.Concurrency = 0) and (vSummary.Score = 0), 'first step failed: 0');

  // the owner's example (D5): B; D close to C; A; E
  Check(StressScore(5000, 10000) > StressScore(5000, 5000), 'B > D');
  Check(StressScore(5000, 5000) > StressScore(10000, 2000), 'D > C');
  Check(StressScore(10000, 2000) > StressScore(200, 20000), 'C > A');
  Check(StressScore(200, 20000) > StressScore(200, 5000), 'A > E');
  Check(Abs(StressScore(5000, 10000) - 7071.07) < 0.01, 'B = 7071');

  Section('ramp increments and URL');
  vConfig := StressDefaultConfig;
  Check(StressNextConcurrency(vConfig, 100) = 200, '+100');
  Check(StressNextConcurrency(vConfig, 9950) = 10000, 'clamped to the ceiling');
  vConfig.IncrementPercent := 50;
  Check(StressNextConcurrency(vConfig, 100) = 150, '+50% of 100');
  Check(StressNextConcurrency(vConfig, 150) = 225, '+50% of 150');
  vConfig := StressDefaultConfig;
  Check(StressParseURL('http://127.0.0.1:8000/ping', vConfig) and (vConfig.Host = '127.0.0.1') and
    (vConfig.Port = 8000) and (vConfig.Path = '/ping') and (vConfig.Protocol = sp11), 'http URL');
  Check(StressParseURL('https://example.com/a?b=1', vConfig) and (vConfig.Port = 443) and
    (vConfig.Path = '/a?b=1') and (vConfig.Protocol = sp11TLS), 'https URL');
  Check(StressParseURL('http://[::1]:9000', vConfig) and (vConfig.Host = '::1') and
    (vConfig.Port = 9000) and (vConfig.Path = '/'), 'IPv6 URL');
  Check(not StressParseURL('ftp://x/y', vConfig), 'unknown scheme refused');
  Check(StressTargetURL(vConfig) = 'http://[::1]:9000/', 'URL written back');
end;

{ --- the ramp over the fake transport --- }

type
  TFakeSetup = procedure(ALoad: TStressFakeLoad);

  TInterrupter = class(TThread)
  private
    FRamp: TStressRamp;
    FDelay: Integer;
  protected
    procedure Execute; override;
  public
    constructor Create(ARamp: TStressRamp; ADelay: Integer);
  end;

constructor TInterrupter.Create(ARamp: TStressRamp; ADelay: Integer);
begin
  FRamp := ARamp;
  FDelay := ADelay;
  inherited Create(False);
end;

procedure TInterrupter.Execute;
begin
  Sleep(FDelay);
  FRamp.Interrupt;
end;

function FakeConfig: TStressConfig;
begin
  Result := StressDefaultConfig;
  Result.Protocol := spFake;
  Result.Host := 'fake';
  Result.Port := 1;
  Result.StartConcurrency := 10;
  Result.Increment := 10;
  Result.MaxConcurrency := 60;
  Result.StepMs := 300;
  Result.HoldMs := 300;
  Result.TimeoutMs := 1000;
  Result.CPULimit := 90;
end;

function RunFake(const AConfig: TStressConfig; AFailAt: Integer; AKind: TStressErrorKind;
  AConnectFailAt: Integer; AConnectKind: TStressErrorKind; ACPUAt: Integer;
  AProbeFails: boolean = False; AInterruptMs: Integer = 0): TStressSummary;
var
  vLoad: TStressFakeLoad;
  vRamp: TStressRamp;
  vInterrupter: TInterrupter;
begin
  vLoad := TStressFakeLoad.Create(AConfig);
  vLoad.LatencyUs := 2000;
  vLoad.JitterUs := 500;
  vLoad.FailAt := AFailAt;
  vLoad.FailKind := AKind;
  vLoad.ConnectFailAt := AConnectFailAt;
  vLoad.ConnectFailKind := AConnectKind;
  vLoad.CPUAt := ACPUAt;
  vLoad.ProbeFails := AProbeFails;
  vRamp := TStressRamp.Create(vLoad);
  vInterrupter := nil;
  try
    if AInterruptMs > 0 then
      vInterrupter := TInterrupter.Create(vRamp, AInterruptMs);
    Result := vRamp.Run;
  finally
    if vInterrupter <> nil then
    begin
      vInterrupter.WaitFor;
      vInterrupter.Free;
    end;
    vRamp.Free;
  end;
end;

procedure CheckStop(const ASummary: TStressSummary; const AName: string; ASteps, AHeld: Integer;
  AReason: TStressStopReason; AKind: TStressErrorKind);
var
  vInt: Integer;
begin
  Check(Length(ASummary.Steps) = ASteps, Format('%s: %d steps, got %d',
    [AName, ASteps, Length(ASummary.Steps)]));
  Check(ASummary.Concurrency = AHeld, Format('%s: held %d, got %d',
    [AName, AHeld, ASummary.Concurrency]));
  Check(ASummary.StopReason = AReason, Format('%s: reason %s, got %s (%s)',
    [AName, StressReasonName(AReason), StressReasonName(ASummary.StopReason), ASummary.StopDetail]));
  Check(ASummary.StopKind = AKind, Format('%s: kind %s, got %s',
    [AName, StressKindName(AKind), StressKindName(ASummary.StopKind)]));
  if Length(ASummary.Steps) > 0 then
  begin
    for vInt := 0 to High(ASummary.Steps) - 1 do
      Check(not ASummary.Steps[vInt].Failed, AName + ': only the last step fails');
    if AReason in [ssrServerError, ssrClientLimit, ssrInterrupted] then
      Check(ASummary.Steps[High(ASummary.Steps)].Failed, AName + ': the last step failed');
  end;
  WriteLn(Format('    %-24s steps %d, held %d, %s/%s, %d requests, score %.1f',
    [AName, Length(ASummary.Steps), ASummary.Concurrency, StressReasonName(ASummary.StopReason),
     StressKindName(ASummary.StopKind), ASummary.TotalRequests, ASummary.Score]));
end;

procedure TestRamp;
var
  vConfig: TStressConfig;
  vSummary: TStressSummary;
  vKind: TStressErrorKind;
begin
  Section('ramp over the fake transport');
  vConfig := FakeConfig;

  // the ceiling held: 10, 20 ... 60 (hold), no error
  vSummary := RunFake(vConfig, 0, sekNone, 0, sekNone, 0);
  CheckStop(vSummary, 'ceiling', 6, 60, ssrCeiling, sekNone);
  Check(vSummary.HeldCeiling, 'ceiling: held');
  Check(vSummary.Steps[5].Hold, 'ceiling: last step is the hold');
  Check(vSummary.TotalRequests > 0, 'ceiling: requests counted');
  // closed loop, Little's law: req/s = N / mean latency (within 15%)
  Check(Abs(vSummary.RPS - 60 / (vSummary.AvgMs / 1000)) < 0.15 * vSummary.RPS, Format(
    'ceiling: req/s %.0f matches N / avg = %.0f', [vSummary.RPS, 60 / (vSummary.AvgMs / 1000)]));

  // every server error stops at the step where it starts (30)
  for vKind in [sekStatus5xx, sekStatus4xx, sekTimeout, sekBody, sekClosed, sekStatusOther] do
  begin
    vSummary := RunFake(vConfig, 30, vKind, 0, sekNone, 0);
    CheckStop(vSummary, 'error ' + StressKindName(vKind), 3, 20, ssrServerError, vKind);
  end;

  // a refused connection is the server's
  vSummary := RunFake(vConfig, 0, sekNone, 30, sekConnect, 0);
  CheckStop(vSummary, 'refused at 30', 3, 20, ssrServerError, sekConnect);

  // out of descriptors is this machine's: a client limit
  vSummary := RunFake(vConfig, 0, sekNone, 40, sekClientLimit, 0);
  CheckStop(vSummary, 'descriptors at 40', 4, 30, ssrClientLimit, sekClientLimit);

  // the client CPU over the limit is this machine's too
  vSummary := RunFake(vConfig, 0, sekNone, 0, sekNone, 50);
  CheckStop(vSummary, 'client CPU at 50', 5, 40, ssrClientLimit, sekClientCPU);

  // the first step fails: nothing held
  vSummary := RunFake(vConfig, 10, sekStatus5xx, 0, sekNone, 0);
  CheckStop(vSummary, 'first step fails', 1, 0, ssrServerError, sekStatus5xx);

  // a tolerance above the errors lets the ramp go on to the ceiling
  vConfig.Tolerance := 100000000;
  vSummary := RunFake(vConfig, 30, sekStatus5xx, 0, sekNone, 0);
  CheckStop(vSummary, 'tolerated errors', 6, 60, ssrCeiling, sekNone);
  Check(vSummary.TotalErrors > 0, 'tolerated errors: counted');
  vConfig.Tolerance := 0;

  // the probe fails: invalid configuration, no step
  vSummary := RunFake(vConfig, 0, sekNone, 0, sekNone, 0, True);
  CheckStop(vSummary, 'probe fails', 0, 0, ssrConfig, sekNone);

  // invalid configuration
  vConfig.MaxConcurrency := 5;
  vSummary := RunFake(vConfig, 0, sekNone, 0, sekNone, 0);
  CheckStop(vSummary, 'ceiling below start', 0, 0, ssrConfig, sekNone);
  vConfig := FakeConfig;

  // interrupted in the third step (0.3 s steps; the opening is near instant)
  vSummary := RunFake(vConfig, 0, sekNone, 0, sekNone, 0, False, 750);
  CheckStop(vSummary, 'interrupted', 3, 20, ssrInterrupted, sekNone);
  Check(vSummary.Interrupted, 'interrupted: marked');
end;

{ --- the HTTP/1.x parser --- }

function FeedAll(AParser: TStressHttpParser; const AText: AnsiString; AChunk: Integer): Integer;
var
  vPos, vTake: Integer;
begin
  vPos := 1;
  Result := 0;
  while (vPos <= Length(AText)) and not (AParser.Done or AParser.Failed) do
  begin
    vTake := AChunk;
    if vTake > Length(AText) - vPos + 1 then
      vTake := Length(AText) - vPos + 1;
    Inc(Result, AParser.Feed(@AText[vPos], vTake));
    Inc(vPos, vTake);
  end;
end;

procedure TestParser;
const
  cLength = 'HTTP/1.1 200 OK'#13#10'Server: test'#13#10'Content-Length: 4'#13#10#13#10'pong';
  cChunked = 'HTTP/1.1 200 OK'#13#10'Transfer-Encoding: chunked'#13#10#13#10 +
    '2'#13#10'po'#13#10'2;ext=1'#13#10'ng'#13#10'0'#13#10'X-Trailer: 1'#13#10#13#10;
  cClose = 'HTTP/1.1 200 OK'#13#10'Content-Type: text/plain'#13#10#13#10'pong';
  cContinue = 'HTTP/1.1 100 Continue'#13#10#13#10'HTTP/1.1 503 Busy'#13#10 +
    'Content-Length: 0'#13#10'Connection: close'#13#10#13#10;
  cOld = 'HTTP/1.0 200 OK'#13#10'Content-Length: 4'#13#10#13#10'pong';
  cOldKeep = 'HTTP/1.0 200 OK'#13#10'Connection: Keep-Alive'#13#10'Content-Length: 4'#13#10#13#10'pong';
var
  cChunks: array[0..2] of Integer = (1, 3, 1000);
var
  vParser: TStressHttpParser;
  vChunk: Integer;
begin
  Section('HTTP/1.x parser');
  vParser := TStressHttpParser.Create;
  try
    for vChunk in cChunks do
    begin
      vParser.KeepHeaders := True;
      vParser.Reset(5);
      FeedAll(vParser, cLength + 'NEXT', vChunk);
      Check(vParser.Done and (vParser.Status = 200) and (vParser.Body = 'pong') and
        not vParser.CloseAfter and (vParser.Server = 'test') and (vParser.Version = 'HTTP/1.1'),
        'Content-Length, chunk ' + IntToStr(vChunk));

      vParser.Reset(5);
      FeedAll(vParser, cChunked, vChunk);
      Check(vParser.Done and (vParser.Body = 'pong') and (vParser.BodyLength = 4),
        'chunked with extension and trailer, chunk ' + IntToStr(vChunk));

      vParser.Reset(5);
      FeedAll(vParser, cClose, vChunk);
      Check(not vParser.Done and vParser.CloseAfter, 'no length: waits for the close');
      Check(vParser.FeedClose and (vParser.Body = 'pong'), 'no length: the close ends it');

      vParser.Reset(5);
      FeedAll(vParser, cContinue, vChunk);
      Check(vParser.Done and (vParser.Status = 503) and vParser.CloseAfter,
        '100 Continue skipped, 503 with close, chunk ' + IntToStr(vChunk));
    end;
    vParser.Reset(5);
    FeedAll(vParser, cOld, 1000);
    Check(vParser.Done and vParser.CloseAfter, 'HTTP/1.0 closes by default');
    vParser.Reset(5);
    FeedAll(vParser, cOldKeep, 1000);
    Check(vParser.Done and not vParser.CloseAfter, 'HTTP/1.0 with keep-alive');
    vParser.Reset(5, True);
    FeedAll(vParser, 'HTTP/1.1 200 OK'#13#10'Content-Length: 4'#13#10#13#10, 1000);
    Check(vParser.Done and (vParser.BodyLength = 0), 'HEAD has no body');
    vParser.Reset(5);
    FeedAll(vParser, 'HTTP/1.1 200 OK'#13#10'Content-Length: 8'#13#10#13#10'pongpong', 1000);
    Check(vParser.Done and (vParser.Body = 'pongp'), 'body kept up to the limit');
    vParser.Reset(5);
    FeedAll(vParser, 'SSH-2.0-OpenSSH'#13#10#13#10, 1000);
    Check(vParser.Failed, 'not HTTP');
    vParser.Reset(5);
    FeedAll(vParser, 'HTTP/1.1 200 OK'#13#10'Transfer-Encoding: chunked'#13#10#13#10'zz'#13#10, 1000);
    Check(vParser.Failed, 'invalid chunk size');
    vParser.Reset(0);
    FeedAll(vParser, 'HTTP/1.1 204 No Content'#13#10#10, 1);
    Check(vParser.Done and (vParser.Status = 204), '204 with a bare LF');
  finally
    vParser.Free;
  end;
end;

{ --- reports --- }

procedure TestReports;
var
  vSummary, vBack: TStressSummary;
  vJSON, vBase: string;
  vList: TStringList;
begin
  Section('reports');
  vSummary := RunFake(FakeConfig, 30, sekStatus5xx, 0, sekNone, 0);
  vSummary.Warnings := 'line one' + sLineBreak + 'line "two"';
  vJSON := StressSummaryJSON(vSummary);
  vBack := StressSummaryFromJSON(vJSON);
  Check(vBack.Concurrency = vSummary.Concurrency, 'JSON: concurrency');
  Check(vBack.TotalRequests = vSummary.TotalRequests, 'JSON: total');
  Check(Abs(vBack.RPS - vSummary.RPS) < 1e-6, 'JSON: req/s');
  Check(Abs(vBack.Score - vSummary.Score) < 1e-6, 'JSON: score');
  Check(vBack.StopReason = vSummary.StopReason, 'JSON: reason');
  Check(vBack.StopKind = vSummary.StopKind, 'JSON: kind');
  Check(Length(vBack.Steps) = Length(vSummary.Steps), 'JSON: steps');
  Check(vBack.Steps[High(vBack.Steps)].Failed, 'JSON: failed step');
  Check(vBack.Steps[0].P95Us = vSummary.Steps[0].P95Us, 'JSON: p95 of a step');
  Check(vBack.Config.MaxConcurrency = 60, 'JSON: configuration');
  Check(vBack.Warnings = vSummary.Warnings, 'JSON: text with quotes and lines');
  Check(StressSummaryJSON(vBack) = vJSON, 'JSON: written back the same');

  vList := TStringList.Create;
  try
    vList.Text := StressSummaryCSV(vSummary);
    Check(vList.Count = Length(vSummary.Steps) + 1, 'CSV: header + one line per step');
    vList.Text := StressSummaryMarkdown(vSummary);
    Check(Pos('| Step | N |', vList.Text) > 0, 'Markdown: table of steps');
    Check(Pos('score', LowerCase(StressSummaryText(vSummary))) > 0, 'text: score');
  finally
    vList.Free;
  end;

  vBase := IncludeTrailingPathDelimiter(GetTempDir) + 'ralstress-test';
  StressWriteReports(vSummary, vBase);
  Check(FileExists(vBase + '.txt') and FileExists(vBase + '.json') and
    FileExists(vBase + '.csv') and FileExists(vBase + '.md'), 'four files written');
  vBack := StressSummaryFromJSON(StressLoadText(vBase + '.json'));
  Check(vBack.TotalRequests = vSummary.TotalRequests, 'JSON file read back');
  DeleteFile(vBase + '.txt');
  DeleteFile(vBase + '.json');
  DeleteFile(vBase + '.csv');
  DeleteFile(vBase + '.md');
end;

begin
  WriteLn('RALStress tests ', cStressVersion);
  TestHistogram;
  TestSummary;
  TestParser;
  TestRamp;
  TestReports;
  WriteLn(Format('%d checks, %d failures', [GChecks, GFailures]));
  if GFailures > 0 then
    Halt(1);
end.
