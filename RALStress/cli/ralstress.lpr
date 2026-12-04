program ralstress;

{ RALStress, the command line: a stress test of an HTTP server (ping/pong),
  agnostic of the framework that serves it (PLANO_STRESS). A closed loop of N
  concurrent requests, raised step by step until the server fails, this
  machine hits a limit, or the ceiling is held; then the summary and the
  score.

  Exit codes: 0 ended by a stop criterion, 1 interrupted (Ctrl+C), 2 invalid
  configuration, 3 client limit. }

{$MODE DELPHI}{$H+}

uses
  {$IFDEF UNIX}cthreads, BaseUnix,{$ENDIF}
  {$IFDEF WINDOWS}Windows,{$ENDIF}
  SysUtils, Classes, IniFiles,
  RALStressTypes, RALStressLoad, RALStressRamp, RALStressReport, RALStressClock,
  RALStressLoads;

type
  TStressCLI = class
  private
    FQuiet: boolean;
  public
    procedure OnStep(Sender: TObject; const AStep: TStressStep);
    procedure OnLog(Sender: TObject; const AText: string);
  end;

var
  GRamp: TStressRamp = nil;

procedure Usage;
begin
  WriteLn('RALStress ', cStressVersion, ' - stress test of an HTTP server (closed loop, ramp)');
  WriteLn;
  WriteLn('usage: ralstress <url> [options]');
  WriteLn('       ralstress --host=H --port=P [--path=/ping] [--protocol=P] [options]');
  WriteLn('  --protocol=http1|https1|h2|h2c|ralquic|h3|fake   (default: from the URL scheme)');
  WriteLn('  --streams=100        streams in flight per connection (h2, h2c, ralquic, h3)');
  WriteLn('       ralstress --read-json=file.json      (prints a report saved before)');
  WriteLn;
  WriteLn('  --start=100          concurrency of the first step');
  WriteLn('  --step=100 | --step=50%   added per step (absolute or percent)');
  WriteLn('  --max=10000          ceiling; held for --hold seconds');
  WriteLn('  --step-time=30       seconds of each step (decimals allowed)');
  WriteLn('  --hold=60            seconds at the ceiling');
  WriteLn('  --timeout=30         seconds a request (or a connection) may take');
  WriteLn('  --threads=N          worker threads (default: one per processor)');
  WriteLn('  --expect=pong        expected body; --no-check-body accepts any');
  WriteLn('  --method=GET  --header="Name: value" (repeatable)');
  WriteLn('  --insecure           accept any certificate (self-signed)');
  WriteLn('  --server-name=NAME   SNI and certificate name (default: the host)');
  WriteLn('  --tolerance=0        server errors tolerated per step');
  WriteLn('  --cpu-limit=90       client CPU (% of the machine) that makes a step a client limit; 0 off');
  WriteLn('  --out=base           writes base.txt, .json, .csv, .md');
  WriteLn('  --json= --csv= --md= --txt=   one file each');
  WriteLn('  --profile=file.ini   reads the options from a profile; --save-profile=file.ini saves them');
  WriteLn('  --quiet              only the summary');
  WriteLn;
  WriteLn('exit: 0 stop criterion, 1 interrupted, 2 invalid configuration, 3 client limit');
end;

{ TStressCLI }

procedure TStressCLI.OnLog(Sender: TObject; const AText: string);
begin
  if not FQuiet then
  begin
    WriteLn(StdErr, '# ', AText);
    Flush(StdErr);
  end;
end;

procedure TStressCLI.OnStep(Sender: TObject; const AStep: TStressStep);
begin
  if not FQuiet then
  begin
    WriteLn(StressStepLine(AStep));
    Flush(Output);
  end;
end;

{$IFDEF UNIX}
procedure OnSignal(ASignal: cint); cdecl;
begin
  if GRamp <> nil then
    GRamp.Interrupt;
end;
{$ENDIF}
{$IFDEF WINDOWS}
function OnCtrl(ACtrl: DWORD): BOOL; stdcall;
begin
  if GRamp <> nil then
    GRamp.Interrupt;
  Result := True;
end;
{$ENDIF}

function ParseSeconds(const AText: string; out AMs: Integer): boolean;
var
  vValue: Double;
  vFormat: TFormatSettings;
begin
  vFormat := DefaultFormatSettings;
  vFormat.DecimalSeparator := '.';
  Result := TryStrToFloat(StringReplace(AText, ',', '.', []), vValue, vFormat) and (vValue >= 0);
  if Result then
    AMs := Round(vValue * 1000);
end;

{ Applies one option NAME=VALUE to AConfig; False when it is unknown or invalid }
function ApplyOption(const AName, AValue: string; var AConfig: TStressConfig;
  out AError: string): boolean;
var
  vInt: Integer;
  vFloat: Double;
  vFormat: TFormatSettings;
  vProtocol: TStressProtocol;
begin
  AError := '';
  vFormat := DefaultFormatSettings;
  vFormat.DecimalSeparator := '.';
  Result := True;
  if AName = 'host' then
    AConfig.Host := AValue
  else if AName = 'port' then
    AConfig.Port := StrToIntDef(AValue, -1)
  else if (AName = 'path') or (AName = 'endpoint') then
  begin
    AConfig.Path := AValue;
    if (AConfig.Path = '') or (AConfig.Path[1] <> '/') then
      AConfig.Path := '/' + AConfig.Path;
  end
  else if AName = 'url' then
  begin
    if not StressParseURL(AValue, AConfig) then
      AError := 'invalid URL: ' + AValue;
  end
  else if AName = 'protocol' then
  begin
    if StressProtocolFromName(AValue, vProtocol) then
      AConfig.Protocol := vProtocol
    else
      AError := 'unknown protocol: ' + AValue;
  end
  else if AName = 'start' then
    AConfig.StartConcurrency := StrToIntDef(AValue, -1)
  else if AName = 'step' then
  begin
    if (AValue <> '') and (AValue[Length(AValue)] = '%') then
    begin
      if TryStrToFloat(Copy(AValue, 1, Length(AValue) - 1), vFloat, vFormat) and (vFloat > 0) then
        AConfig.IncrementPercent := vFloat
      else
        AError := 'invalid step: ' + AValue;
    end
    else
    begin
      AConfig.Increment := StrToIntDef(AValue, -1);
      AConfig.IncrementPercent := 0;
    end;
  end
  else if AName = 'max' then
    AConfig.MaxConcurrency := StrToIntDef(AValue, -1)
  else if AName = 'step-time' then
  begin
    if not ParseSeconds(AValue, vInt) then
      AError := 'invalid step time: ' + AValue
    else
      AConfig.StepMs := vInt;
  end
  else if AName = 'hold' then
  begin
    if not ParseSeconds(AValue, vInt) then
      AError := 'invalid hold: ' + AValue
    else
      AConfig.HoldMs := vInt;
  end
  else if AName = 'timeout' then
  begin
    if not ParseSeconds(AValue, vInt) then
      AError := 'invalid timeout: ' + AValue
    else
      AConfig.TimeoutMs := vInt;
  end
  else if AName = 'threads' then
    AConfig.Threads := StrToIntDef(AValue, -1)
  else if AName = 'expect' then
  begin
    AConfig.ExpectedBody := AValue;
    AConfig.CheckBody := True;
  end
  else if AName = 'check-body' then
    AConfig.CheckBody := AValue <> '0'
  else if AName = 'no-check-body' then
    AConfig.CheckBody := False
  else if AName = 'method' then
    AConfig.Method := UpperCase(AValue)
  else if AName = 'header' then
    AConfig.Headers := AConfig.Headers + AValue + sLineBreak
  else if AName = 'headers' then
    AConfig.Headers := StringReplace(AValue, '\n', sLineBreak, [rfReplaceAll])
  else if AName = 'insecure' then
    AConfig.Insecure := AValue <> '0'
  else if AName = 'server-name' then
    AConfig.ServerName := AValue
  else if AName = 'streams' then
    AConfig.Streams := StrToIntDef(AValue, -1)
  else if AName = 'tolerance' then
    AConfig.Tolerance := StrToIntDef(AValue, -1)
  else if AName = 'cpu-limit' then
  begin
    if TryStrToFloat(AValue, vFloat, vFormat) and (vFloat >= 0) then
      AConfig.CPULimit := vFloat
    else
      AError := 'invalid CPU limit: ' + AValue;
  end
  else
    Result := False;
  if AError <> '' then
    Result := True;
end;

procedure LoadProfile(const AFile: string; var AConfig: TStressConfig; out AError: string);
var
  vIni: TIniFile;
  vKeys: TStringList;
  vInt: Integer;
begin
  AError := '';
  if not FileExists(AFile) then
  begin
    AError := 'profile not found: ' + AFile;
    Exit;
  end;
  vIni := TIniFile.Create(AFile);
  vKeys := TStringList.Create;
  try
    vIni.ReadSection('ralstress', vKeys);
    for vInt := 0 to vKeys.Count - 1 do
    begin
      if not ApplyOption(LowerCase(vKeys[vInt]), vIni.ReadString('ralstress', vKeys[vInt], ''),
        AConfig, AError) then
        AError := 'unknown option in the profile: ' + vKeys[vInt];
      if AError <> '' then
        Exit;
    end;
  finally
    vKeys.Free;
    vIni.Free;
  end;
end;

procedure SaveProfile(const AFile: string; const AConfig: TStressConfig);
var
  vIni: TIniFile;
  vFormat: TFormatSettings;
begin
  vFormat := DefaultFormatSettings;
  vFormat.DecimalSeparator := '.';
  vIni := TIniFile.Create(AFile);
  try
    vIni.WriteString('ralstress', 'url', StressTargetURL(AConfig));
    vIni.WriteString('ralstress', 'method', AConfig.Method);
    vIni.WriteString('ralstress', 'headers', StringReplace(Trim(AConfig.Headers), sLineBreak, '\n',
      [rfReplaceAll]));
    vIni.WriteString('ralstress', 'expect', AConfig.ExpectedBody);
    vIni.WriteString('ralstress', 'check-body', IntToStr(Ord(AConfig.CheckBody)));
    vIni.WriteInteger('ralstress', 'start', AConfig.StartConcurrency);
    if AConfig.IncrementPercent > 0 then
      vIni.WriteString('ralstress', 'step', FormatFloat('0.##', AConfig.IncrementPercent, vFormat) + '%')
    else
      vIni.WriteInteger('ralstress', 'step', AConfig.Increment);
    vIni.WriteInteger('ralstress', 'max', AConfig.MaxConcurrency);
    vIni.WriteString('ralstress', 'step-time', FormatFloat('0.###', AConfig.StepMs / 1000, vFormat));
    vIni.WriteString('ralstress', 'hold', FormatFloat('0.###', AConfig.HoldMs / 1000, vFormat));
    vIni.WriteString('ralstress', 'timeout', FormatFloat('0.###', AConfig.TimeoutMs / 1000, vFormat));
    vIni.WriteInteger('ralstress', 'threads', AConfig.Threads);
    vIni.WriteInteger('ralstress', 'tolerance', AConfig.Tolerance);
    vIni.WriteString('ralstress', 'cpu-limit', FormatFloat('0.##', AConfig.CPULimit, vFormat));
    vIni.WriteString('ralstress', 'insecure', IntToStr(Ord(AConfig.Insecure)));
    vIni.WriteString('ralstress', 'server-name', AConfig.ServerName);
    vIni.WriteString('ralstress', 'protocol', StressProtocolName(AConfig.Protocol));
    vIni.WriteInteger('ralstress', 'streams', AConfig.Streams);
    vIni.UpdateFile;
  finally
    vIni.Free;
  end;
end;

{ Warnings before the run: a server on this machine, too few descriptors
  (raised to the hard limit when possible) }
function CheckEnvironment(const AConfig: TStressConfig): string;
var
  vHost: string;
  {$IFDEF UNIX}
  vLimit: TRLimit;
  vNeed: Int64;
  {$ENDIF}
begin
  Result := '';
  vHost := LowerCase(AConfig.Host);
  if (vHost = 'localhost') or (Pos('127.', vHost) = 1) or (vHost = '::1') or
    (vHost = '0.0.0.0') or (vHost = LowerCase(GetEnvironmentVariable('HOSTNAME'))) then
    Result := Result + 'the server runs on this machine: the client competes with it for the CPU, ' +
      'and a comparison between frameworks loses value' + sLineBreak;
  {$IFDEF UNIX}
  vNeed := AConfig.MaxConcurrency + 256;
  if FpGetRLimit(RLIMIT_NOFILE, @vLimit) = 0 then
  begin
    if vLimit.rlim_cur < vNeed then
    begin
      if vLimit.rlim_max >= vNeed then
        vLimit.rlim_cur := vNeed
      else
        vLimit.rlim_cur := vLimit.rlim_max;
      FpSetRLimit(RLIMIT_NOFILE, @vLimit);
      FpGetRLimit(RLIMIT_NOFILE, @vLimit);
    end;
    if vLimit.rlim_cur < vNeed then
      Result := Result + Format('ulimit -n is %d, below the %d descriptors the ceiling needs: ' +
        'raise it (ulimit -n %d) or the run ends as a client limit',
        [Int64(vLimit.rlim_cur), vNeed, vNeed]) + sLineBreak;
  end;
  {$ENDIF}
end;

function ReadJSON(const AFile: string): Integer;
var
  vSummary: TStressSummary;
begin
  try
    vSummary := StressSummaryFromJSON(StressLoadText(AFile));
  except
    on e: Exception do
    begin
      WriteLn(StdErr, 'cannot read ', AFile, ': ', e.Message);
      Result := 2;
      Exit;
    end;
  end;
  Write(StressSummaryText(vSummary));
  Result := 0;
end;

function Run: Integer;
var
  vConfig: TStressConfig;
  vInt, vPos: Integer;
  vArg, vName, vValue, vError, vOut, vJson, vCsv, vMd, vTxt, vSaveProfile: string;
  vCLI: TStressCLI;
  vLoad: TStressLoad;
  vSummary: TStressSummary;
  vWarnings, vProtocolArg, vLoadWarning: string;
begin
  Result := 2;
  vProtocolArg := '';
  if ParamCount = 0 then
  begin
    Usage;
    Exit;
  end;
  vConfig := StressDefaultConfig;
  vCLI := TStressCLI.Create;
  try
    vOut := '';
    vJson := '';
    vCsv := '';
    vMd := '';
    vTxt := '';
    vSaveProfile := '';
    // a profile first, so the command line overrides it
    for vInt := 1 to ParamCount do
      if Pos('--profile=', ParamStr(vInt)) = 1 then
      begin
        LoadProfile(Copy(ParamStr(vInt), 11, MaxInt), vConfig, vError);
        if vError <> '' then
        begin
          WriteLn(StdErr, vError);
          Exit;
        end;
      end;
    for vInt := 1 to ParamCount do
    begin
      vArg := ParamStr(vInt);
      if (vArg = '-h') or (vArg = '--help') or (vArg = '/?') then
      begin
        Usage;
        Result := 0;
        Exit;
      end;
      if Copy(vArg, 1, 2) <> '--' then
      begin
        if not StressParseURL(vArg, vConfig) then
        begin
          WriteLn(StdErr, 'invalid URL: ', vArg);
          Exit;
        end;
        Continue;
      end;
      vPos := Pos('=', vArg);
      if vPos > 0 then
      begin
        vName := LowerCase(Copy(vArg, 3, vPos - 3));
        vValue := Copy(vArg, vPos + 1, MaxInt);
      end
      else
      begin
        vName := LowerCase(Copy(vArg, 3, MaxInt));
        vValue := '1';
      end;
      if vName = 'protocol' then
      begin
        vProtocolArg := vValue;
        Continue;
      end
      else if vName = 'profile' then
        Continue
      else if vName = 'read-json' then
      begin
        Result := ReadJSON(vValue);
        Exit;
      end
      else if vName = 'quiet' then
        vCLI.FQuiet := True
      else if vName = 'out' then
        vOut := vValue
      else if vName = 'json' then
        vJson := vValue
      else if vName = 'csv' then
        vCsv := vValue
      else if vName = 'md' then
        vMd := vValue
      else if vName = 'txt' then
        vTxt := vValue
      else if vName = 'save-profile' then
        vSaveProfile := vValue
      else if not ApplyOption(vName, vValue, vConfig, vError) then
      begin
        WriteLn(StdErr, 'unknown option: ', vArg, ' (--help lists them)');
        Exit;
      end
      else if vError <> '' then
      begin
        WriteLn(StdErr, vError);
        Exit;
      end;
    end;
    if vProtocolArg <> '' then
      if not ApplyOption('protocol', vProtocolArg, vConfig, vError) or (vError <> '') then
      begin
        WriteLn(StdErr, vError);
        Exit;
      end;
    if vConfig.Protocol = spFake then
    begin
      vConfig.Host := 'fake';
      if vConfig.Port <= 0 then
        vConfig.Port := 1;
    end;
    vError := StressValidateConfig(vConfig);
    if vError <> '' then
    begin
      WriteLn(StdErr, 'invalid configuration: ', vError);
      Exit;
    end;
    if vSaveProfile <> '' then
      SaveProfile(vSaveProfile, vConfig);

    vWarnings := CheckEnvironment(vConfig);
    if (vWarnings <> '') and not vCLI.FQuiet then
      WriteLn(StdErr, 'warning: ', StringReplace(Trim(vWarnings), sLineBreak,
        sLineBreak + 'warning: ', [rfReplaceAll]));
    try
      vLoad := StressCreateLoad(vConfig, vLoadWarning);
    except
      on e: Exception do
      begin
        WriteLn(StdErr, 'invalid configuration: ', e.Message);
        Exit;
      end;
    end;
    if vLoadWarning <> '' then
    begin
      vWarnings := vWarnings + vLoadWarning + sLineBreak;
      if not vCLI.FQuiet then
        WriteLn(StdErr, 'warning: ', vLoadWarning);
    end;
    GRamp := TStressRamp.Create(vLoad);
    try
      GRamp.Warnings := vWarnings;
      GRamp.OnStep := vCLI.OnStep;
      GRamp.OnLog := vCLI.OnLog;
      {$IFDEF UNIX}
      FpSignal(SIGINT, @OnSignal);
      FpSignal(SIGTERM, @OnSignal);
      FpSignal(SIGPIPE, SignalHandler(SIG_IGN));
      {$ENDIF}
      {$IFDEF WINDOWS}
      SetConsoleCtrlHandler(@OnCtrl, True);
      {$ENDIF}
      if not vCLI.FQuiet then
        WriteLn(StressStepHeader);
      vSummary := GRamp.Run;
    finally
      FreeAndNil(GRamp);
    end;
    WriteLn;
    Write(StressSummaryText(vSummary));
    if vOut <> '' then
      StressWriteReports(vSummary, vOut);
    if vJson <> '' then
      StressSaveText(vJson, StressSummaryJSON(vSummary));
    if vCsv <> '' then
      StressSaveText(vCsv, StressSummaryCSV(vSummary));
    if vMd <> '' then
      StressSaveText(vMd, StressSummaryMarkdown(vSummary));
    if vTxt <> '' then
      StressSaveText(vTxt, StressSummaryText(vSummary));
    case vSummary.StopReason of
      ssrInterrupted: Result := 1;
      ssrConfig: Result := 2;
      ssrClientLimit: Result := 3;
    else
      Result := 0;
    end;
  finally
    vCLI.Free;
  end;
end;

begin
  ExitCode := Run;
end.
