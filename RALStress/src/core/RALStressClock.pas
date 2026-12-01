{ The clocks of the stress tool: a monotonic clock in microseconds (latency is
  measured from the first byte sent to the last byte received) and the CPU
  time of the process and of the machine, to tell a client limit from a
  server limit. No LCL, no RAL. }
unit RALStressClock;

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes;

type
  /// Two readings of CPU counters, in microseconds of CPU time.
  TStressCPUSample = record
    /// Wall clock of the reading (StressNowUs).
    WallUs: Int64;
    /// CPU time of this process (user + kernel), all threads.
    ProcessUs: Int64;
    /// Busy time of the whole machine (all processors).
    MachineBusyUs: Int64;
    /// Total time of the whole machine (busy + idle, all processors).
    MachineTotalUs: Int64;
  end;

/// Microseconds of a clock that only goes forward.
function StressNowUs: Int64;
/// Reads the CPU counters now.
function StressCPUSample: TStressCPUSample;
{ CPU of this process between two samples, in percent of the whole machine
  (100 = every processor busy with this process) }
function StressProcessCPU(const ABefore, AAfter: TStressCPUSample): Double;
/// CPU of the whole machine between two samples, in percent.
function StressMachineCPU(const ABefore, AAfter: TStressCPUSample): Double;
/// Logical processors of the machine.
function StressCPUCount: Integer;
/// The processor model, as the system names it.
function StressCPUName: string;
/// The operating system, name and version.
function StressOSName: string;

implementation

uses
  {$IFDEF WINDOWS}
  Windows, Registry
  {$ELSE}
  BaseUnix, Unix
  {$ENDIF};

{$IFDEF WINDOWS}
var
  GFrequency: Int64;

/// GetSystemTimes of kernel32 (the Windows unit of FPC 3.2 does not declare it).
function StressGetSystemTimes(AIdle, AKernel, AUser: PFileTime): BOOL; stdcall;
  external 'kernel32.dll' name 'GetSystemTimes';

function StressNowUs: Int64;
var
  vCount: Int64;
begin
  QueryPerformanceCounter(vCount);
  // split to avoid overflow of vCount * 1e6 on long uptimes
  Result := (vCount div GFrequency) * 1000000 +
    ((vCount mod GFrequency) * 1000000) div GFrequency;
end;

/// A FILETIME (100 ns units) in microseconds.
function FileTimeUs(const AValue: TFileTime): Int64;
begin
  Result := ((Int64(AValue.dwHighDateTime) shl 32) or AValue.dwLowDateTime) div 10;
end;

function StressCPUSample: TStressCPUSample;
var
  vCreation, vExit, vKernel, vUser, vIdle: TFileTime;
begin
  Result.WallUs := StressNowUs;
  Result.ProcessUs := 0;
  Result.MachineBusyUs := 0;
  Result.MachineTotalUs := 0;
  if GetProcessTimes(GetCurrentProcess, vCreation, vExit, vKernel, vUser) then
    Result.ProcessUs := FileTimeUs(vKernel) + FileTimeUs(vUser);
  // the kernel time of GetSystemTimes includes the idle time
  if StressGetSystemTimes(@vIdle, @vKernel, @vUser) then
  begin
    Result.MachineTotalUs := FileTimeUs(vKernel) + FileTimeUs(vUser);
    Result.MachineBusyUs := Result.MachineTotalUs - FileTimeUs(vIdle);
  end;
end;

function StressCPUName: string;
var
  vReg: TRegistry;
begin
  Result := '';
  vReg := TRegistry.Create(KEY_READ);
  try
    vReg.RootKey := HKEY_LOCAL_MACHINE;
    if vReg.OpenKeyReadOnly('HARDWARE\DESCRIPTION\System\CentralProcessor\0') then
      Result := Trim(vReg.ReadString('ProcessorNameString'));
  finally
    vReg.Free;
  end;
end;

function StressOSName: string;
begin
  Result := Format('Windows %d.%d build %d', [Win32MajorVersion, Win32MinorVersion,
    Win32BuildNumber]);
end;
{$ELSE}
type
  TTimeSpec64 = record
    tv_sec: Int64;
    tv_nsec: Int64;
  end;

const
  cCLOCK_MONOTONIC = 1;
  cCLOCK_PROCESS_CPUTIME_ID = 2;

const
  cSC_NPROCESSORS_ONLN = 84;

function sysconf(AName: Integer): Integer; cdecl; external 'c' name 'sysconf';
function clock_gettime(AClock: Integer; ATime: Pointer): Integer; cdecl;
  external 'c' name 'clock_gettime';

function StressNowUs: Int64;
var
  vTime: TTimeSpec64;
begin
  clock_gettime(cCLOCK_MONOTONIC, @vTime);
  Result := vTime.tv_sec * 1000000 + vTime.tv_nsec div 1000;
end;

/// The first line of /proc/stat: the jiffies of the whole machine.
procedure ReadProcStat(out ABusy, ATotal: Int64);
var
  vFile: TextFile;
  vLine: string;
  vList: TStringList;
  vInt: Integer;
  vValue, vIdle: Int64;
begin
  ABusy := 0;
  ATotal := 0;
  if not FileExists('/proc/stat') then
    Exit;
  AssignFile(vFile, '/proc/stat');
  {$I-}
  Reset(vFile);
  {$I+}
  if IOResult <> 0 then
    Exit;
  try
    ReadLn(vFile, vLine);
  finally
    CloseFile(vFile);
  end;
  vList := TStringList.Create;
  try
    vList.Delimiter := ' ';
    vList.StrictDelimiter := False;
    vList.DelimitedText := vLine;
    vIdle := 0;
    // cpu user nice system idle iowait irq softirq steal ...
    for vInt := 1 to vList.Count - 1 do
    begin
      vValue := StrToInt64Def(vList[vInt], 0);
      if vInt > 8 then
        Break; // guest times are already inside user
      Inc(ATotal, vValue);
      if (vInt = 4) or (vInt = 5) then
        Inc(vIdle, vValue);
    end;
    ABusy := ATotal - vIdle;
  finally
    vList.Free;
  end;
  // jiffies are 1/100 s on every Linux userland (USER_HZ)
  ABusy := ABusy * 10000;
  ATotal := ATotal * 10000;
end;

function StressCPUSample: TStressCPUSample;
var
  vTime: TTimeSpec64;
begin
  Result.WallUs := StressNowUs;
  clock_gettime(cCLOCK_PROCESS_CPUTIME_ID, @vTime);
  Result.ProcessUs := vTime.tv_sec * 1000000 + vTime.tv_nsec div 1000;
  ReadProcStat(Result.MachineBusyUs, Result.MachineTotalUs);
end;

function StressCPUName: string;
var
  vList: TStringList;
  vInt, vPos: Integer;
begin
  Result := '';
  if not FileExists('/proc/cpuinfo') then
    Exit;
  vList := TStringList.Create;
  try
    try
      vList.LoadFromFile('/proc/cpuinfo');
    except
      Exit;
    end;
    for vInt := 0 to vList.Count - 1 do
      if Pos('model name', vList[vInt]) = 1 then
      begin
        vPos := Pos(':', vList[vInt]);
        Result := Trim(Copy(vList[vInt], vPos + 1, MaxInt));
        Exit;
      end;
  finally
    vList.Free;
  end;
end;

function StressOSName: string;
var
  vName: UtsName;
begin
  if fpUname(vName) = 0 then
    Result := string(PChar(@vName.Sysname[0])) + ' ' + string(PChar(@vName.Release[0]))
  else
    Result := {$I %FPCTARGETOS%};
end;
{$ENDIF}

function StressProcessCPU(const ABefore, AAfter: TStressCPUSample): Double;
var
  vWall: Int64;
begin
  vWall := (AAfter.WallUs - ABefore.WallUs) * StressCPUCount;
  if vWall <= 0 then
    Result := 0
  else
    Result := 100.0 * (AAfter.ProcessUs - ABefore.ProcessUs) / vWall;
end;

function StressMachineCPU(const ABefore, AAfter: TStressCPUSample): Double;
var
  vTotal: Int64;
begin
  vTotal := AAfter.MachineTotalUs - ABefore.MachineTotalUs;
  if vTotal <= 0 then
    Result := 0
  else
    Result := 100.0 * (AAfter.MachineBusyUs - ABefore.MachineBusyUs) / vTotal;
end;

function StressCPUCount: Integer;
begin
  {$IFDEF WINDOWS}
  Result := TThread.ProcessorCount;
  {$ELSE}
  // TThread.ProcessorCount and GetCPUCount answer 1 on FPC 3.2/Linux
  Result := sysconf(cSC_NPROCESSORS_ONLN);
  {$ENDIF}
  if Result < 1 then
    Result := 1;
end;

{$IFDEF WINDOWS}
initialization
  QueryPerformanceFrequency(GFrequency);
  if GFrequency <= 0 then
    GFrequency := 1;
{$ENDIF}

end.
