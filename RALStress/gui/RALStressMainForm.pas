unit RALStressMainForm;

{ The main form of RALStress (PLANO_STRESS F8): the request in front (address,
  port, endpoint, protocol), the ramp below, a chart per step (requests per
  second and p95 against the concurrency), the live log and the summary. The
  ramp runs in a thread of its own and tells the form through Queue; the
  controls are made in code. The core is the one of the command line. }

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, IniFiles, Forms, Controls, StdCtrls, ExtCtrls, Dialogs, Graphics,
  TAGraph, TASeries,
  RALStressTypes, RALStressLoad, RALStressRamp, RALStressLoads, RALStressReport;

type
  TfrmStressMain = class;

  /// Runs the ramp off the main thread.
  TStressRunThread = class(TThread)
  private
    FForm: TfrmStressMain;
    FConfig: TStressConfig;
    FRamp: TStressRamp;
    FSummary: TStressSummary;
    FStep: TStressStep;
    FText: string;
    procedure DoStep;
    procedure DoLog;
    procedure DoDone;
    procedure RampStep(Sender: TObject; const AStep: TStressStep);
    procedure RampLog(Sender: TObject; const AText: string);
  protected
    procedure Execute; override;
  public
    constructor Create(AForm: TfrmStressMain; const AConfig: TStressConfig);
    procedure Interrupt;
  end;

  TfrmStressMain = class(TForm)
    lblVersion: TLabel;
    procedure FormCreate(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
  private
    edtHost, edtPort, edtPath, edtStart, edtStep, edtMax, edtStepTime, edtHold,
      edtStreams, edtTimeout: TEdit;
    cboProtocol: TComboBox;
    chkInsecure: TCheckBox;
    btnStart, btnStop, btnSave, btnOpenProfile, btnSaveProfile: TButton;
    memLog, memSummary: TMemo;
    chartRPS, chartP95: TChart;
    serRPS, serP95: TLineSeries;
    FThread: TStressRunThread;
    FLastSummary: TStressSummary;
    FHaveSummary: boolean;
    function AddEdit(AParent: TWinControl; const ACaption, ADefault: string;
      ALeft, ATop, AWidth: Integer): TEdit;
    function ReadConfig(out AConfig: TStressConfig): string;
    procedure StartClick(Sender: TObject);
    procedure StopClick(Sender: TObject);
    procedure SaveClick(Sender: TObject);
    procedure OpenProfileClick(Sender: TObject);
    procedure SaveProfileClick(Sender: TObject);
    procedure StepDone(const AStep: TStressStep);
    procedure LogLine(const AText: string);
    procedure RunDone(const ASummary: TStressSummary);
  end;

var
  frmStressMain: TfrmStressMain;

implementation

{$R *.lfm}

{ TStressRunThread }

constructor TStressRunThread.Create(AForm: TfrmStressMain; const AConfig: TStressConfig);
begin
  FForm := AForm;
  FConfig := AConfig;
  FreeOnTerminate := False;
  inherited Create(False);
end;

procedure TStressRunThread.RampStep(Sender: TObject; const AStep: TStressStep);
begin
  FStep := AStep;
  Synchronize(DoStep);
end;

procedure TStressRunThread.RampLog(Sender: TObject; const AText: string);
begin
  FText := AText;
  Synchronize(DoLog);
end;

procedure TStressRunThread.DoStep;
begin
  FForm.StepDone(FStep);
end;

procedure TStressRunThread.DoLog;
begin
  FForm.LogLine(FText);
end;

procedure TStressRunThread.DoDone;
begin
  FForm.RunDone(FSummary);
end;

procedure TStressRunThread.Interrupt;
begin
  if FRamp <> nil then
    FRamp.Interrupt;
end;

procedure TStressRunThread.Execute;
var
  vLoad: TStressLoad;
  vWarning: string;
begin
  FillChar(FSummary, SizeOf(FSummary), 0);
  try
    vLoad := StressCreateLoad(FConfig, vWarning);
    FRamp := TStressRamp.Create(vLoad);
    try
      FRamp.Warnings := vWarning;
      FRamp.OnStep := RampStep;
      FRamp.OnLog := RampLog;
      FSummary := FRamp.Run;
    finally
      FreeAndNil(FRamp);
    end;
  except
    on e: Exception do
    begin
      FSummary.StopReason := ssrConfig;
      FSummary.StopDetail := e.Message;
    end;
  end;
  Synchronize(DoDone);
end;

{ TfrmStressMain }

function TfrmStressMain.AddEdit(AParent: TWinControl; const ACaption, ADefault: string;
  ALeft, ATop, AWidth: Integer): TEdit;
var
  vLabel: TLabel;
begin
  vLabel := TLabel.Create(Self);
  vLabel.Parent := AParent;
  vLabel.Caption := ACaption;
  vLabel.SetBounds(ALeft, ATop, 80, 15);
  Result := TEdit.Create(Self);
  Result.Parent := AParent;
  Result.Text := ADefault;
  Result.SetBounds(ALeft, ATop + 16, AWidth, 23);
end;

procedure TfrmStressMain.FormCreate(Sender: TObject);
var
  vConfig: TStressConfig;
  vProt: TStressProtocol;
begin
  Width := 980;
  Height := 760;
  Caption := 'RALStress ' + cStressVersion;
  lblVersion.Visible := False;
  vConfig := StressDefaultConfig;
  edtHost := AddEdit(Self, 'Address', 'localhost', 8, 4, 150);
  edtPort := AddEdit(Self, 'Port', '8000', 166, 4, 60);
  edtPath := AddEdit(Self, 'Endpoint', '/ping', 234, 4, 120);
  cboProtocol := TComboBox.Create(Self);
  cboProtocol.Parent := Self;
  cboProtocol.Style := csDropDownList;
  for vProt := Low(TStressProtocol) to High(TStressProtocol) do
    cboProtocol.Items.Add(StressProtocolName(vProt));
  cboProtocol.ItemIndex := Ord(sp11);
  cboProtocol.SetBounds(362, 20, 90, 23);
  chkInsecure := TCheckBox.Create(Self);
  chkInsecure.Parent := Self;
  chkInsecure.Caption := 'Accept any certificate';
  chkInsecure.SetBounds(462, 22, 170, 19);
  edtStart := AddEdit(Self, 'Start', IntToStr(vConfig.StartConcurrency), 8, 48, 60);
  edtStep := AddEdit(Self, 'Step', IntToStr(vConfig.Increment), 76, 48, 60);
  edtMax := AddEdit(Self, 'Max', IntToStr(vConfig.MaxConcurrency), 144, 48, 70);
  edtStepTime := AddEdit(Self, 'Step (s)', FloatToStr(vConfig.StepMs / 1000), 222, 48, 60);
  edtHold := AddEdit(Self, 'Hold (s)', FloatToStr(vConfig.HoldMs / 1000), 290, 48, 60);
  edtTimeout := AddEdit(Self, 'Timeout (s)', FloatToStr(vConfig.TimeoutMs / 1000), 358, 48, 70);
  edtStreams := AddEdit(Self, 'Streams', IntToStr(vConfig.Streams), 436, 48, 60);
  btnStart := TButton.Create(Self);
  btnStart.Parent := Self;
  btnStart.Caption := 'Start';
  btnStart.SetBounds(660, 18, 80, 28);
  btnStart.OnClick := StartClick;
  btnStop := TButton.Create(Self);
  btnStop.Parent := Self;
  btnStop.Caption := 'Stop';
  btnStop.Enabled := False;
  btnStop.SetBounds(746, 18, 80, 28);
  btnStop.OnClick := StopClick;
  btnSave := TButton.Create(Self);
  btnSave.Parent := Self;
  btnSave.Caption := 'Save report...';
  btnSave.Enabled := False;
  btnSave.SetBounds(832, 18, 120, 28);
  btnSave.OnClick := SaveClick;
  btnOpenProfile := TButton.Create(Self);
  btnOpenProfile.Parent := Self;
  btnOpenProfile.Caption := 'Open profile...';
  btnOpenProfile.SetBounds(660, 56, 120, 28);
  btnOpenProfile.OnClick := OpenProfileClick;
  btnSaveProfile := TButton.Create(Self);
  btnSaveProfile.Parent := Self;
  btnSaveProfile.Caption := 'Save profile...';
  btnSaveProfile.SetBounds(786, 56, 120, 28);
  btnSaveProfile.OnClick := SaveProfileClick;

  chartRPS := TChart.Create(Self);
  chartRPS.Parent := Self;
  chartRPS.SetBounds(8, 96, 470, 250);
  chartRPS.Title.Text.Text := 'Requests per second x concurrency';
  chartRPS.Title.Visible := True;
  serRPS := TLineSeries.Create(chartRPS);
  serRPS.ShowPoints := True;
  chartRPS.AddSeries(serRPS);
  chartP95 := TChart.Create(Self);
  chartP95.Parent := Self;
  chartP95.SetBounds(486, 96, 480, 250);
  chartP95.Title.Text.Text := 'p95 latency (ms) x concurrency';
  chartP95.Title.Visible := True;
  serP95 := TLineSeries.Create(chartP95);
  serP95.ShowPoints := True;
  serP95.SeriesColor := clRed;
  chartP95.AddSeries(serP95);

  memLog := TMemo.Create(Self);
  memLog.Parent := Self;
  memLog.ReadOnly := True;
  memLog.ScrollBars := ssAutoBoth;
  memLog.Font.Name := 'Monospace';
  memLog.SetBounds(8, 354, 958, 190);
  memSummary := TMemo.Create(Self);
  memSummary.Parent := Self;
  memSummary.ReadOnly := True;
  memSummary.ScrollBars := ssAutoBoth;
  memSummary.Font.Name := 'Monospace';
  memSummary.SetBounds(8, 552, 958, 170);
  memLog.Anchors := [akLeft, akTop, akRight];
  memSummary.Anchors := [akLeft, akTop, akRight, akBottom];
end;

procedure TfrmStressMain.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  if FThread <> nil then
  begin
    FThread.Interrupt;
    FThread.WaitFor;
    FreeAndNil(FThread);
  end;
end;

function TfrmStressMain.ReadConfig(out AConfig: TStressConfig): string;
var
  vProt: TStressProtocol;
  vFS: TFormatSettings;
begin
  vFS := DefaultFormatSettings;
  vFS.DecimalSeparator := '.';
  AConfig := StressDefaultConfig;
  AConfig.Host := Trim(edtHost.Text);
  AConfig.Port := StrToIntDef(edtPort.Text, 0);
  AConfig.Path := Trim(edtPath.Text);
  if StressProtocolFromName(cboProtocol.Text, vProt) then
    AConfig.Protocol := vProt;
  AConfig.Insecure := chkInsecure.Checked;
  AConfig.StartConcurrency := StrToIntDef(edtStart.Text, AConfig.StartConcurrency);
  AConfig.Increment := StrToIntDef(edtStep.Text, AConfig.Increment);
  AConfig.MaxConcurrency := StrToIntDef(edtMax.Text, AConfig.MaxConcurrency);
  AConfig.StepMs := Round(StrToFloatDef(StringReplace(edtStepTime.Text, ',', '.', []), AConfig.StepMs / 1000, vFS) * 1000);
  AConfig.HoldMs := Round(StrToFloatDef(StringReplace(edtHold.Text, ',', '.', []), AConfig.HoldMs / 1000, vFS) * 1000);
  AConfig.TimeoutMs := Round(StrToFloatDef(StringReplace(edtTimeout.Text, ',', '.', []), AConfig.TimeoutMs / 1000, vFS) * 1000);
  AConfig.Streams := StrToIntDef(edtStreams.Text, AConfig.Streams);
  if AConfig.Protocol = spFake then
  begin
    AConfig.Host := 'fake';
    if AConfig.Port <= 0 then
      AConfig.Port := 1;
  end;
  Result := StressValidateConfig(AConfig);
end;

procedure TfrmStressMain.StartClick(Sender: TObject);
var
  vConfig: TStressConfig;
  vError: string;
begin
  vError := ReadConfig(vConfig);
  if vError <> '' then
  begin
    ShowMessage('Invalid configuration: ' + vError);
    Exit;
  end;
  if FThread <> nil then
    FreeAndNil(FThread);
  serRPS.Clear;
  serP95.Clear;
  memLog.Clear;
  memSummary.Clear;
  memLog.Lines.Add(StressStepHeader);
  btnStart.Enabled := False;
  btnStop.Enabled := True;
  btnSave.Enabled := False;
  FHaveSummary := False;
  FThread := TStressRunThread.Create(Self, vConfig);
end;

procedure TfrmStressMain.StopClick(Sender: TObject);
begin
  if FThread <> nil then
    FThread.Interrupt;
end;

procedure TfrmStressMain.StepDone(const AStep: TStressStep);
begin
  memLog.Lines.Add(StressStepLine(AStep));
  if not AStep.Failed then
  begin
    serRPS.AddXY(AStep.Concurrency, AStep.RPS);
    serP95.AddXY(AStep.Concurrency, AStep.P95Us / 1000);
  end;
end;

procedure TfrmStressMain.LogLine(const AText: string);
begin
  memLog.Lines.Add(AText);
end;

procedure TfrmStressMain.RunDone(const ASummary: TStressSummary);
begin
  FLastSummary := ASummary;
  FHaveSummary := True;
  memSummary.Text := StressSummaryText(ASummary);
  btnStart.Enabled := True;
  btnStop.Enabled := False;
  btnSave.Enabled := True;
end;

procedure TfrmStressMain.SaveClick(Sender: TObject);
var
  vDialog: TSaveDialog;
begin
  if not FHaveSummary then
    Exit;
  vDialog := TSaveDialog.Create(Self);
  try
    vDialog.Title := 'Base name of the report (.txt, .json, .csv and .md are written)';
    vDialog.FileName := 'ralstress';
    if vDialog.Execute then
      ShowMessage(StressWriteReports(FLastSummary, ChangeFileExt(vDialog.FileName, '')));
  finally
    vDialog.Free;
  end;
end;

{ The profile is the one of the command line (--profile / --save-profile): the
  [ralstress] section of an ini, keys named like the options. The form shows
  only part of them; the others of a profile opened here are kept as they are
  in the file and not applied. }
procedure TfrmStressMain.SaveProfileClick(Sender: TObject);
var
  vDialog: TSaveDialog;
  vConfig: TStressConfig;
  vError: string;
  vIni: TIniFile;
begin
  vError := ReadConfig(vConfig);
  if vError <> '' then
  begin
    ShowMessage('Invalid configuration: ' + vError);
    Exit;
  end;
  vDialog := TSaveDialog.Create(Self);
  try
    vDialog.Title := 'Save the profile';
    vDialog.FileName := 'ralstress.ini';
    if not vDialog.Execute then
      Exit;
    vIni := TIniFile.Create(vDialog.FileName);
    try
      vIni.WriteString('ralstress', 'url', StressTargetURL(vConfig));
      vIni.WriteString('ralstress', 'protocol', StressProtocolName(vConfig.Protocol));
      vIni.WriteInteger('ralstress', 'start', vConfig.StartConcurrency);
      vIni.WriteInteger('ralstress', 'step', vConfig.Increment);
      vIni.WriteInteger('ralstress', 'max', vConfig.MaxConcurrency);
      vIni.WriteString('ralstress', 'step-time', StringReplace(FloatToStr(vConfig.StepMs / 1000), ',', '.', []));
      vIni.WriteString('ralstress', 'hold', StringReplace(FloatToStr(vConfig.HoldMs / 1000), ',', '.', []));
      vIni.WriteString('ralstress', 'timeout', StringReplace(FloatToStr(vConfig.TimeoutMs / 1000), ',', '.', []));
      vIni.WriteInteger('ralstress', 'streams', vConfig.Streams);
      vIni.WriteString('ralstress', 'insecure', IntToStr(Ord(vConfig.Insecure)));
      vIni.UpdateFile;
    finally
      vIni.Free;
    end;
  finally
    vDialog.Free;
  end;
end;

procedure TfrmStressMain.OpenProfileClick(Sender: TObject);
var
  vDialog: TOpenDialog;
  vConfig: TStressConfig;
  vProt: TStressProtocol;
  vIni: TIniFile;
  vFS: TFormatSettings;
  vValue: string;

  function Num(const AKey: string; ADefault: Double): Double;
  begin
    Result := StrToFloatDef(vIni.ReadString('ralstress', AKey, ''), ADefault, vFS);
  end;

begin
  vDialog := TOpenDialog.Create(Self);
  try
    vDialog.Title := 'Open a profile';
    if not vDialog.Execute then
      Exit;
    vFS := DefaultFormatSettings;
    vFS.DecimalSeparator := '.';
    vIni := TIniFile.Create(vDialog.FileName);
    try
      vConfig := StressDefaultConfig;
      vValue := vIni.ReadString('ralstress', 'url', '');
      if (vValue <> '') and StressParseURL(vValue, vConfig) then
      begin
        edtHost.Text := vConfig.Host;
        edtPort.Text := IntToStr(vConfig.Port);
        edtPath.Text := vConfig.Path;
      end;
      if StressProtocolFromName(vIni.ReadString('ralstress', 'protocol', ''), vProt) then
        cboProtocol.ItemIndex := Ord(vProt)
      else
        cboProtocol.ItemIndex := Ord(vConfig.Protocol);
      edtStart.Text := IntToStr(Round(Num('start', vConfig.StartConcurrency)));
      edtStep.Text := IntToStr(Round(Num('step', vConfig.Increment)));
      edtMax.Text := IntToStr(Round(Num('max', vConfig.MaxConcurrency)));
      edtStepTime.Text := FloatToStr(Num('step-time', vConfig.StepMs / 1000));
      edtHold.Text := FloatToStr(Num('hold', vConfig.HoldMs / 1000));
      edtTimeout.Text := FloatToStr(Num('timeout', vConfig.TimeoutMs / 1000));
      edtStreams.Text := IntToStr(Round(Num('streams', vConfig.Streams)));
      chkInsecure.Checked := vIni.ReadString('ralstress', 'insecure', '0') = '1';
    finally
      vIni.Free;
    end;
  finally
    vDialog.Free;
  end;
end;

end.
