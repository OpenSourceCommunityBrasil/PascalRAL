{ The reports of a run: the line of a step, the summary as text, JSON, CSV
  and Markdown, and the JSON read back (to compare two runs). Numbers are
  written with a dot whatever the locale. No LCL, no RAL. }
unit RALStressReport;

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes,
  RALStressTypes;

/// The header of the step lines.
function StressStepHeader: string;
/// One line per step: N, requests, errors, req/s, avg, p50, p95, p99, max, CPU.
function StressStepLine(const AStep: TStressStep): string;
/// The summary as text, for a terminal.
function StressSummaryText(const ASummary: TStressSummary): string;
/// The summary as JSON (the steps, the configuration and the environment included).
function StressSummaryJSON(const ASummary: TStressSummary): string;
/// The steps as CSV, one line per step, with a header.
function StressSummaryCSV(const ASummary: TStressSummary): string;
/// The summary and the steps as Markdown.
function StressSummaryMarkdown(const ASummary: TStressSummary): string;
/// Reads back what StressSummaryJSON wrote; raises when it is not one.
function StressSummaryFromJSON(const AText: string): TStressSummary;
{ Writes the four formats as ABase + '.txt', '.json', '.csv', '.md'; returns
  the files written, one per line }
function StressWriteReports(const ASummary: TStressSummary; const ABase: string): string;
/// Writes AText to AFile (UTF-8).
procedure StressSaveText(const AFile, AText: string);
/// Reads AFile (UTF-8).
function StressLoadText(const AFile: string): string;

implementation

uses
  fpjson, jsonparser;

var
  GFormat: TFormatSettings;

function F1(AValue: Double): string;
begin
  Result := FormatFloat('0.0', AValue, GFormat);
end;

function F2(AValue: Double): string;
begin
  Result := FormatFloat('0.00', AValue, GFormat);
end;

function Ms(AUs: Double): string;
begin
  Result := FormatFloat('0.00', AUs / 1000, GFormat);
end;

function StressStepHeader: string;
begin
  Result := Format('%4s %7s %10s %6s %10s %9s %9s %9s %9s %9s %5s  %s',
    ['step', 'N', 'requests', 'errors', 'req/s', 'avg ms', 'p50 ms', 'p95 ms',
     'p99 ms', 'max ms', 'cpu%', 'state']);
end;

function StepState(const AStep: TStressStep): string;
begin
  if AStep.Failed then
  begin
    if AStep.ErrorKind = sekNone then
      Result := AStep.ErrorText
    else
      Result := 'FAILED ' + StressKindName(AStep.ErrorKind) + ': ' + AStep.ErrorText;
  end
  else if AStep.Hold then
    Result := 'ok (ceiling)'
  else
    Result := 'ok';
end;

function StressStepLine(const AStep: TStressStep): string;
begin
  Result := Format('%4d %7d %10d %6d %10s %9s %9s %9s %9s %9s %5s  %s',
    [AStep.Index, AStep.Concurrency, AStep.Requests, AStep.Errors, F1(AStep.RPS),
     Ms(AStep.AvgUs), Ms(AStep.P50Us), Ms(AStep.P95Us), Ms(AStep.P99Us),
     Ms(AStep.MaxUs), FormatFloat('0', AStep.ClientCPU, GFormat), StepState(AStep)]);
end;

function ReasonText(const ASummary: TStressSummary): string;
begin
  case ASummary.StopReason of
    ssrServerError: Result := 'the server failed (' + StressKindName(ASummary.StopKind) +
      '): ' + ASummary.StopDetail;
    ssrClientLimit: Result := 'CLIENT LIMIT (' + StressKindName(ASummary.StopKind) +
      '): ' + ASummary.StopDetail + ' - the capacity measured is a minimum, not the server''s';
    ssrCeiling: Result := 'the server held the ceiling: ' + ASummary.StopDetail;
    ssrInterrupted: Result := 'INTERRUPTED by the user';
    ssrConfig: Result := 'invalid configuration: ' + ASummary.StopDetail;
  else
    Result := 'running';
  end;
end;

function StressSummaryText(const ASummary: TStressSummary): string;
var
  vList: TStringList;
  vInt: Integer;
begin
  vList := TStringList.Create;
  try
    vList.Add('RALStress ' + ASummary.ToolVersion);
    vList.Add('target       : ' + ASummary.Target + ' (' + ASummary.Protocol + ')');
    vList.Add('negotiated   : ' + ASummary.Negotiated);
    if ASummary.ServerHeader <> '' then
      vList.Add('server       : ' + ASummary.ServerHeader);
    vList.Add('started      : ' + FormatDateTime('yyyy-mm-dd hh:nn:ss', ASummary.Started) +
      ', ' + F1(ASummary.DurationS) + ' s');
    vList.Add('machine      : ' + ASummary.OSName + ', ' + ASummary.CPUName + ', ' +
      IntToStr(ASummary.CPUCount) + ' processors');
    if ASummary.Libraries <> '' then
      vList.Add('libraries    : ' + ASummary.Libraries);
    if ASummary.Warnings <> '' then
      vList.Add('warnings     : ' + StringReplace(Trim(ASummary.Warnings), sLineBreak,
        sLineBreak + '               ', [rfReplaceAll]));
    if Length(ASummary.Steps) > 0 then
    begin
      vList.Add('');
      vList.Add(StressStepHeader);
      for vInt := 0 to High(ASummary.Steps) do
        vList.Add(StressStepLine(ASummary.Steps[vInt]));
    end;
    vList.Add('');
    vList.Add('stopped      : ' + ReasonText(ASummary));
    vList.Add('concurrency  : ' + IntToStr(ASummary.Concurrency) +
      ' (last step without error)');
    vList.Add('requests     : ' + IntToStr(ASummary.TotalRequests) + ' (' +
      IntToStr(ASummary.TotalErrors) + ' errors)');
    vList.Add('throughput   : ' + F1(ASummary.RPS) + ' req/s (peak ' + F1(ASummary.PeakRPS) +
      ' at ' + IntToStr(ASummary.PeakConcurrency) + ')');
    vList.Add('avg          : ' + F2(ASummary.AvgMs) + ' ms');
    vList.Add('p95          : ' + F2(ASummary.P95Ms) + ' ms (p50 ' + F2(ASummary.P50Ms) +
      ', p99 ' + F2(ASummary.P99Ms) + ', max ' + F2(ASummary.MaxMs) + ')');
    vList.Add('score        : ' + F1(ASummary.Score) + ' = sqrt(concurrency x req/s)');
    Result := vList.Text;
  finally
    vList.Free;
  end;
end;

function ConfigJSON(const AConfig: TStressConfig): TJSONObject;
begin
  Result := TJSONObject.Create;
  Result.Add('host', AConfig.Host);
  Result.Add('port', AConfig.Port);
  Result.Add('path', AConfig.Path);
  Result.Add('protocol', StressProtocolName(AConfig.Protocol));
  Result.Add('method', AConfig.Method);
  Result.Add('headers', AConfig.Headers);
  Result.Add('expected_body', AConfig.ExpectedBody);
  Result.Add('check_body', AConfig.CheckBody);
  Result.Add('start', AConfig.StartConcurrency);
  Result.Add('increment', AConfig.Increment);
  Result.Add('increment_percent', AConfig.IncrementPercent);
  Result.Add('max', AConfig.MaxConcurrency);
  Result.Add('step_ms', AConfig.StepMs);
  Result.Add('hold_ms', AConfig.HoldMs);
  Result.Add('timeout_ms', AConfig.TimeoutMs);
  Result.Add('threads', AConfig.Threads);
  Result.Add('tolerance', AConfig.Tolerance);
  Result.Add('cpu_limit', AConfig.CPULimit);
  Result.Add('insecure', AConfig.Insecure);
  Result.Add('server_name', AConfig.ServerName);
  Result.Add('streams', AConfig.Streams);
end;

function StepJSON(const AStep: TStressStep): TJSONObject;
begin
  Result := TJSONObject.Create;
  Result.Add('index', AStep.Index);
  Result.Add('concurrency', AStep.Concurrency);
  Result.Add('requests', AStep.Requests);
  Result.Add('errors', AStep.Errors);
  Result.Add('window_us', AStep.WindowUs);
  Result.Add('rps', AStep.RPS);
  Result.Add('avg_us', AStep.AvgUs);
  Result.Add('p50_us', AStep.P50Us);
  Result.Add('p95_us', AStep.P95Us);
  Result.Add('p99_us', AStep.P99Us);
  Result.Add('max_us', AStep.MaxUs);
  Result.Add('client_cpu', AStep.ClientCPU);
  Result.Add('machine_cpu', AStep.MachineCPU);
  Result.Add('connects', AStep.Connects);
  Result.Add('connect_avg_us', AStep.ConnectAvgUs);
  Result.Add('failed', AStep.Failed);
  Result.Add('error_kind', StressKindName(AStep.ErrorKind));
  Result.Add('error_text', AStep.ErrorText);
  Result.Add('hold', AStep.Hold);
end;

function StressSummaryJSON(const ASummary: TStressSummary): string;
var
  vRoot, vResult, vEnv: TJSONObject;
  vSteps: TJSONArray;
  vInt: Integer;
begin
  vRoot := TJSONObject.Create;
  try
    vRoot.Add('tool', 'RALStress');
    vRoot.Add('version', cStressVersion);
    vRoot.Add('target', ASummary.Target);
    vRoot.Add('protocol', ASummary.Protocol);
    vRoot.Add('negotiated', ASummary.Negotiated);
    vRoot.Add('server', ASummary.ServerHeader);
    vRoot.Add('started', FormatDateTime('yyyy-mm-dd"T"hh:nn:ss', ASummary.Started));
    vRoot.Add('duration_s', ASummary.DurationS);
    vResult := TJSONObject.Create;
    vResult.Add('stop_reason', StressReasonName(ASummary.StopReason));
    vResult.Add('stop_kind', StressKindName(ASummary.StopKind));
    vResult.Add('stop_detail', ASummary.StopDetail);
    vResult.Add('interrupted', ASummary.Interrupted);
    vResult.Add('held_ceiling', ASummary.HeldCeiling);
    vResult.Add('concurrency', ASummary.Concurrency);
    vResult.Add('total_requests', ASummary.TotalRequests);
    vResult.Add('total_errors', ASummary.TotalErrors);
    vResult.Add('rps', ASummary.RPS);
    vResult.Add('avg_ms', ASummary.AvgMs);
    vResult.Add('p50_ms', ASummary.P50Ms);
    vResult.Add('p95_ms', ASummary.P95Ms);
    vResult.Add('p99_ms', ASummary.P99Ms);
    vResult.Add('max_ms', ASummary.MaxMs);
    vResult.Add('peak_rps', ASummary.PeakRPS);
    vResult.Add('peak_concurrency', ASummary.PeakConcurrency);
    vResult.Add('score', ASummary.Score);
    vRoot.Add('result', vResult);
    vSteps := TJSONArray.Create;
    for vInt := 0 to High(ASummary.Steps) do
      vSteps.Add(StepJSON(ASummary.Steps[vInt]));
    vRoot.Add('steps', vSteps);
    vRoot.Add('config', ConfigJSON(ASummary.Config));
    vEnv := TJSONObject.Create;
    vEnv.Add('os', ASummary.OSName);
    vEnv.Add('cpu', ASummary.CPUName);
    vEnv.Add('cpu_count', ASummary.CPUCount);
    vEnv.Add('libraries', ASummary.Libraries);
    vEnv.Add('tool', ASummary.ToolVersion);
    vEnv.Add('warnings', ASummary.Warnings);
    vRoot.Add('environment', vEnv);
    Result := vRoot.FormatJSON;
  finally
    vRoot.Free;
  end;
end;

function CSVText(const AText: string): string;
begin
  if (Pos(',', AText) > 0) or (Pos('"', AText) > 0) or (Pos(#10, AText) > 0) then
    Result := '"' + StringReplace(AText, '"', '""', [rfReplaceAll]) + '"'
  else
    Result := AText;
end;

function StressSummaryCSV(const ASummary: TStressSummary): string;
var
  vList: TStringList;
  vInt: Integer;
  vStep: TStressStep;
begin
  vList := TStringList.Create;
  try
    vList.Add('step,concurrency,requests,errors,window_s,rps,avg_ms,p50_ms,p95_ms,p99_ms,' +
      'max_ms,client_cpu,machine_cpu,connects,connect_avg_ms,failed,error_kind,error_text,hold');
    for vInt := 0 to High(ASummary.Steps) do
    begin
      vStep := ASummary.Steps[vInt];
      vList.Add(Format('%d,%d,%d,%d,%s,%s,%s,%s,%s,%s,%s,%s,%s,%d,%s,%s,%s,%s,%s',
        [vStep.Index, vStep.Concurrency, vStep.Requests, vStep.Errors,
         FormatFloat('0.000', vStep.WindowUs / 1e6, GFormat), F2(vStep.RPS),
         FormatFloat('0.000', vStep.AvgUs / 1000, GFormat),
         FormatFloat('0.000', vStep.P50Us / 1000, GFormat),
         FormatFloat('0.000', vStep.P95Us / 1000, GFormat),
         FormatFloat('0.000', vStep.P99Us / 1000, GFormat),
         FormatFloat('0.000', vStep.MaxUs / 1000, GFormat),
         F1(vStep.ClientCPU), F1(vStep.MachineCPU), vStep.Connects,
         FormatFloat('0.000', vStep.ConnectAvgUs / 1000, GFormat),
         BoolToStr(vStep.Failed, 'true', 'false'), StressKindName(vStep.ErrorKind),
         CSVText(vStep.ErrorText), BoolToStr(vStep.Hold, 'true', 'false')]));
    end;
    Result := vList.Text;
  finally
    vList.Free;
  end;
end;

function MDText(const AText: string): string;
begin
  Result := StringReplace(AText, '|', '\|', [rfReplaceAll]);
end;

function StressSummaryMarkdown(const ASummary: TStressSummary): string;
var
  vList: TStringList;
  vInt: Integer;
  vStep: TStressStep;
begin
  vList := TStringList.Create;
  try
    vList.Add('# RALStress: ' + MDText(ASummary.Target));
    vList.Add('');
    vList.Add('| | |');
    vList.Add('|---|---|');
    vList.Add('| Protocol | ' + ASummary.Protocol + ' (negotiated: ' + MDText(ASummary.Negotiated) + ') |');
    if ASummary.ServerHeader <> '' then
      vList.Add('| Server | ' + MDText(ASummary.ServerHeader) + ' |');
    vList.Add('| Stopped | ' + MDText(ReasonText(ASummary)) + ' |');
    vList.Add('| Concurrency held | **' + IntToStr(ASummary.Concurrency) + '** |');
    vList.Add('| Requests | ' + IntToStr(ASummary.TotalRequests) + ' (' +
      IntToStr(ASummary.TotalErrors) + ' errors) |');
    vList.Add('| Throughput | ' + F1(ASummary.RPS) + ' req/s (peak ' + F1(ASummary.PeakRPS) +
      ' at ' + IntToStr(ASummary.PeakConcurrency) + ') |');
    vList.Add('| avg | ' + F2(ASummary.AvgMs) + ' ms |');
    vList.Add('| p95 | ' + F2(ASummary.P95Ms) + ' ms |');
    vList.Add('| Score | **' + F1(ASummary.Score) + '** |');
    vList.Add('| Duration | ' + F1(ASummary.DurationS) + ' s |');
    vList.Add('| Machine | ' + MDText(ASummary.OSName + ', ' + ASummary.CPUName + ', ' +
      IntToStr(ASummary.CPUCount) + ' processors') + ' |');
    vList.Add('| Tool | ' + MDText(ASummary.ToolVersion) + ' |');
    if ASummary.Libraries <> '' then
      vList.Add('| Libraries | ' + MDText(ASummary.Libraries) + ' |');
    if ASummary.Warnings <> '' then
      vList.Add('| Warnings | ' + MDText(StringReplace(Trim(ASummary.Warnings), sLineBreak,
        '<br>', [rfReplaceAll])) + ' |');
    vList.Add('');
    vList.Add('| Step | N | Requests | Errors | req/s | avg ms | p50 ms | p95 ms | p99 ms | max ms | CPU % | State |');
    vList.Add('|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---|');
    for vInt := 0 to High(ASummary.Steps) do
    begin
      vStep := ASummary.Steps[vInt];
      vList.Add(Format('| %d | %d | %d | %d | %s | %s | %s | %s | %s | %s | %s | %s |',
        [vStep.Index, vStep.Concurrency, vStep.Requests, vStep.Errors, F1(vStep.RPS),
         Ms(vStep.AvgUs), Ms(vStep.P50Us), Ms(vStep.P95Us), Ms(vStep.P99Us), Ms(vStep.MaxUs),
         FormatFloat('0', vStep.ClientCPU, GFormat), MDText(StepState(vStep))]));
    end;
    Result := vList.Text;
  finally
    vList.Free;
  end;
end;

function StressSummaryFromJSON(const AText: string): TStressSummary;
var
  vData: TJSONData;
  vRoot, vResult, vEnv, vConfig, vStep: TJSONObject;
  vSteps: TJSONArray;
  vInt: Integer;
  vProtocol: TStressProtocol;
  vStarted: string;
begin
  Finalize(Result);
  FillChar(Result, SizeOf(Result), 0);
  vData := GetJSON(AText);
  try
    if not (vData is TJSONObject) then
      raise Exception.Create('not a RALStress report');
    vRoot := TJSONObject(vData);
    if vRoot.Get('tool', '') <> 'RALStress' then
      raise Exception.Create('not a RALStress report');
    Result.Target := vRoot.Get('target', '');
    Result.Protocol := vRoot.Get('protocol', '');
    Result.Negotiated := vRoot.Get('negotiated', '');
    Result.ServerHeader := vRoot.Get('server', '');
    Result.DurationS := vRoot.Get('duration_s', 0.0);
    vStarted := vRoot.Get('started', '');
    if Length(vStarted) >= 19 then
      Result.Started := EncodeDate(StrToInt(Copy(vStarted, 1, 4)), StrToInt(Copy(vStarted, 6, 2)),
        StrToInt(Copy(vStarted, 9, 2))) + EncodeTime(StrToInt(Copy(vStarted, 12, 2)),
        StrToInt(Copy(vStarted, 15, 2)), StrToInt(Copy(vStarted, 18, 2)), 0);
    vResult := vRoot.Get('result', TJSONObject(nil));
    if vResult <> nil then
    begin
      Result.StopReason := StressReasonFromName(vResult.Get('stop_reason', ''));
      Result.StopKind := StressKindFromName(vResult.Get('stop_kind', ''));
      Result.StopDetail := vResult.Get('stop_detail', '');
      Result.Interrupted := vResult.Get('interrupted', False);
      Result.HeldCeiling := vResult.Get('held_ceiling', False);
      Result.Concurrency := vResult.Get('concurrency', 0);
      Result.TotalRequests := vResult.Get('total_requests', Int64(0));
      Result.TotalErrors := vResult.Get('total_errors', Int64(0));
      Result.RPS := vResult.Get('rps', 0.0);
      Result.AvgMs := vResult.Get('avg_ms', 0.0);
      Result.P50Ms := vResult.Get('p50_ms', 0.0);
      Result.P95Ms := vResult.Get('p95_ms', 0.0);
      Result.P99Ms := vResult.Get('p99_ms', 0.0);
      Result.MaxMs := vResult.Get('max_ms', 0.0);
      Result.PeakRPS := vResult.Get('peak_rps', 0.0);
      Result.PeakConcurrency := vResult.Get('peak_concurrency', 0);
      Result.Score := vResult.Get('score', 0.0);
    end;
    vSteps := vRoot.Get('steps', TJSONArray(nil));
    if vSteps <> nil then
    begin
      SetLength(Result.Steps, vSteps.Count);
      for vInt := 0 to vSteps.Count - 1 do
      begin
        vStep := vSteps.Objects[vInt];
        with Result.Steps[vInt] do
        begin
          Index := vStep.Get('index', 0);
          Concurrency := vStep.Get('concurrency', 0);
          Requests := vStep.Get('requests', Int64(0));
          Errors := vStep.Get('errors', Int64(0));
          WindowUs := vStep.Get('window_us', Int64(0));
          RPS := vStep.Get('rps', 0.0);
          AvgUs := vStep.Get('avg_us', 0.0);
          P50Us := vStep.Get('p50_us', Int64(0));
          P95Us := vStep.Get('p95_us', Int64(0));
          P99Us := vStep.Get('p99_us', Int64(0));
          MaxUs := vStep.Get('max_us', Int64(0));
          ClientCPU := vStep.Get('client_cpu', 0.0);
          MachineCPU := vStep.Get('machine_cpu', 0.0);
          Connects := vStep.Get('connects', Int64(0));
          ConnectAvgUs := vStep.Get('connect_avg_us', 0.0);
          Failed := vStep.Get('failed', False);
          ErrorKind := StressKindFromName(vStep.Get('error_kind', ''));
          ErrorText := vStep.Get('error_text', '');
          Hold := vStep.Get('hold', False);
        end;
      end;
    end;
    Result.Config := StressDefaultConfig;
    vConfig := vRoot.Get('config', TJSONObject(nil));
    if vConfig <> nil then
      with Result.Config do
      begin
        Host := vConfig.Get('host', '');
        Port := vConfig.Get('port', 0);
        Path := vConfig.Get('path', '/');
        if StressProtocolFromName(vConfig.Get('protocol', ''), vProtocol) then
          Protocol := vProtocol;
        Method := vConfig.Get('method', 'GET');
        Headers := vConfig.Get('headers', '');
        ExpectedBody := vConfig.Get('expected_body', '');
        CheckBody := vConfig.Get('check_body', True);
        StartConcurrency := vConfig.Get('start', 100);
        Increment := vConfig.Get('increment', 100);
        IncrementPercent := vConfig.Get('increment_percent', 0.0);
        MaxConcurrency := vConfig.Get('max', 10000);
        StepMs := vConfig.Get('step_ms', 30000);
        HoldMs := vConfig.Get('hold_ms', 60000);
        TimeoutMs := vConfig.Get('timeout_ms', 30000);
        Threads := vConfig.Get('threads', 0);
        Tolerance := vConfig.Get('tolerance', 0);
        CPULimit := vConfig.Get('cpu_limit', 90.0);
        Insecure := vConfig.Get('insecure', False);
        ServerName := vConfig.Get('server_name', '');
        Streams := vConfig.Get('streams', 100);
      end;
    vEnv := vRoot.Get('environment', TJSONObject(nil));
    if vEnv <> nil then
    begin
      Result.OSName := vEnv.Get('os', '');
      Result.CPUName := vEnv.Get('cpu', '');
      Result.CPUCount := vEnv.Get('cpu_count', 0);
      Result.Libraries := vEnv.Get('libraries', '');
      Result.ToolVersion := vEnv.Get('tool', '');
      Result.Warnings := vEnv.Get('warnings', '');
    end;
  finally
    vData.Free;
  end;
end;

procedure StressSaveText(const AFile, AText: string);
var
  vStream: TFileStream;
  vText: UTF8String;
begin
  vText := UTF8String(AText);
  vStream := TFileStream.Create(AFile, fmCreate);
  try
    if Length(vText) > 0 then
      vStream.WriteBuffer(vText[1], Length(vText));
  finally
    vStream.Free;
  end;
end;

function StressLoadText(const AFile: string): string;
var
  vStream: TFileStream;
  vText: UTF8String;
begin
  vStream := TFileStream.Create(AFile, fmOpenRead or fmShareDenyWrite);
  try
    SetLength(vText, vStream.Size);
    if Length(vText) > 0 then
      vStream.ReadBuffer(vText[1], Length(vText));
  finally
    vStream.Free;
  end;
  Result := string(vText);
end;

function StressWriteReports(const ASummary: TStressSummary; const ABase: string): string;
begin
  StressSaveText(ABase + '.txt', StressSummaryText(ASummary));
  StressSaveText(ABase + '.json', StressSummaryJSON(ASummary));
  StressSaveText(ABase + '.csv', StressSummaryCSV(ASummary));
  StressSaveText(ABase + '.md', StressSummaryMarkdown(ASummary));
  Result := ABase + '.txt' + sLineBreak + ABase + '.json' + sLineBreak +
    ABase + '.csv' + sLineBreak + ABase + '.md';
end;

initialization
  GFormat := DefaultFormatSettings;
  GFormat.DecimalSeparator := '.';
  GFormat.ThousandSeparator := #0;

end.
