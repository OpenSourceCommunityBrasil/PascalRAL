{ Generates the Delphi package folders of every Delphi version (pkg/Delphi/D<version>)
  from the master folder pkg/Delphi/D130, or checks (-check) that they are what the
  master and the version table make of them. A copy differs from the master only in
  the LIBSUFFIX directive of each .dpk, the DllSuffix (the same suffix, the one the IDE reads:
  it ignores and erases a LIBSUFFIX the project lacks), ProjectVersion, output folder and
  platforms of each .dproj, and the packages that do not exist in that version (left out, also from the
  .groupproj). It also fails when a package is left out of the group files a manual install
  opens: the master's .groupproj (its Projects, its targets and the Build, Clean and Make
  lists - the IDE only shows what Build lists) and pkg/Lazarus/PascalRALGroup.lpg. }
program pkgversions;

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}
{$APPTYPE CONSOLE}

uses
  Classes, SysUtils, StrUtils;

type
  /// One Delphi version: its folder and what its copy of the packages changes.
  TDelphiVersion = record
    /// Folder under pkg/Delphi, the DPM's D$compilershortversion$.
    Folder: string;
    /// Product name, as the installer's DelphiProdutos table spells it.
    Name: string;
    /// Embarcadero package suffix, written into {$LIBSUFFIX}.
    Suffix: string;
    /// ProjectVersion of the .dproj (what the DPM reads to tell the Delphi).
    ProjectVersion: string;
    /// False: in the table, but no folder is generated (below the floor).
    Enabled: Boolean;
    /// Platforms of the master .dproj that this Delphi has; the others become False.
    Platforms: string;
    /// Packages that do not exist in this version (comma separated).
    Absent: string;
  end;

const
  /// Folder of the master, edited by hand or by the newest IDE.
  cMaster = 'D130';
  /// FireDAC packages: no FireDAC in XE and XE2, and no FireDAC.Stan.StorageJSON/StorageBin
  /// before XE6 (the B12b builds of XE5).
  cNoFireDAC = 'RALDBFireDACPackage,RALDBFireDACDAOPackage,RALDBFireDACDsgn';
  /// Android-only packages (no Android compiler before XE5).
  cAndroidOnly = 'KwikRAL,OkHttpRAL';
  /// Lazarus packages left out of PascalRALGroup.lpg on purpose: AdvancedHTTP needs FPC 3.3.
  cNoLazarusGroup = 'advancedhttpral';
  /// Every Delphi the RAL 2.0 knows, oldest first. Absent packages come from the
  /// installer's manifesto/ral.json (XSocketRAL 11+, RALClientLiveBindingsPackage XE3+),
  /// what the installer deduces (FireDAC, NetHttpRAL's System.Net.HttpClient from XE8),
  /// the compilation of every package on each Delphi (FireDAC storages from XE6) and the
  /// platforms each Delphi has (KwikRAL/OkHttpRAL need Android).
  cVersions: array[0..17] of TDelphiVersion = (
    (Folder: 'D7'; Name: 'Delphi 7'; Suffix: '70'; ProjectVersion: '';
     Enabled: False; Platforms: 'Win32'; Absent: ''),
    (Folder: 'D2010'; Name: 'Delphi 2010'; Suffix: '140'; ProjectVersion: '12.0';
     Enabled: False; Platforms: 'Win32'; Absent: ''),
    (Folder: 'DXE'; Name: 'Delphi XE'; Suffix: '150'; ProjectVersion: '12.3';
     Enabled: True; Platforms: 'Win32';
     Absent: cNoFireDAC + ',RALClientLiveBindingsPackage,NetHttpRAL,XSocketRAL,' + cAndroidOnly),
    (Folder: 'DXE2'; Name: 'Delphi XE2'; Suffix: '160'; ProjectVersion: '13.4';
     Enabled: True; Platforms: 'Win32,Win64';
     Absent: cNoFireDAC + ',RALClientLiveBindingsPackage,NetHttpRAL,XSocketRAL,' + cAndroidOnly),
    (Folder: 'DXE3'; Name: 'Delphi XE3'; Suffix: '170'; ProjectVersion: '14.4';
     Enabled: True; Platforms: 'Win32,Win64';
     Absent: cNoFireDAC + ',NetHttpRAL,XSocketRAL,' + cAndroidOnly),
    (Folder: 'DXE4'; Name: 'Delphi XE4'; Suffix: '180'; ProjectVersion: '14.6';
     Enabled: True; Platforms: 'Win32,Win64';
     Absent: cNoFireDAC + ',NetHttpRAL,XSocketRAL,' + cAndroidOnly),
    (Folder: 'DXE5'; Name: 'Delphi XE5'; Suffix: '190'; ProjectVersion: '15.3';
     Enabled: True; Platforms: 'Win32,Win64,Android'; Absent: cNoFireDAC + ',NetHttpRAL,XSocketRAL'),
    (Folder: 'DXE6'; Name: 'Delphi XE6'; Suffix: '200'; ProjectVersion: '15.4';
     Enabled: True; Platforms: 'Win32,Win64,Android'; Absent: 'NetHttpRAL,XSocketRAL'),
    (Folder: 'DXE7'; Name: 'Delphi XE7'; Suffix: '210'; ProjectVersion: '16.1';
     Enabled: True; Platforms: 'Win32,Win64,Android'; Absent: 'NetHttpRAL,XSocketRAL'),
    (Folder: 'DXE8'; Name: 'Delphi XE8'; Suffix: '220'; ProjectVersion: '17.2';
     Enabled: True; Platforms: 'Win32,Win64,Android,iOSDevice64'; Absent: 'XSocketRAL'),
    (Folder: 'D100'; Name: 'Delphi 10 Seattle'; Suffix: '230'; ProjectVersion: '18.0';
     Enabled: True; Platforms: 'Win32,Win64,Android,iOSDevice64'; Absent: 'XSocketRAL'),
    (Folder: 'D101'; Name: 'Delphi 10.1 Berlin'; Suffix: '240'; ProjectVersion: '18.2';
     Enabled: True; Platforms: 'Win32,Win64,Android,iOSDevice64'; Absent: 'XSocketRAL'),
    (Folder: 'D102'; Name: 'Delphi 10.2 Tokyo'; Suffix: '250'; ProjectVersion: '18.4';
     Enabled: True; Platforms: 'Win32,Win64,Android,iOSDevice64,Linux64'; Absent: 'XSocketRAL'),
    (Folder: 'D103'; Name: 'Delphi 10.3 Rio'; Suffix: '260'; ProjectVersion: '18.8';
     Enabled: True; Platforms: 'Win32,Win64,Android,Android64,iOSDevice64,Linux64,OSX64';
     Absent: 'XSocketRAL'),
    (Folder: 'D104'; Name: 'Delphi 10.4 Sydney'; Suffix: '270'; ProjectVersion: '19.2';
     Enabled: True; Platforms: 'Win32,Win64,Android,Android64,iOSDevice64,Linux64,OSX64';
     Absent: 'XSocketRAL'),
    (Folder: 'D110'; Name: 'Delphi 11 Alexandria'; Suffix: '280'; ProjectVersion: '19.5';
     Enabled: True;
     Platforms: 'Win32,Win64,Android,Android64,iOSDevice64,iOSSimARM64,Linux64,OSX64,OSXARM64';
     Absent: ''),
    (Folder: 'D120'; Name: 'Delphi 12 Athens'; Suffix: '290'; ProjectVersion: '20.3';
     Enabled: True;
     Platforms: 'Win32,Win64,Win64x,Android,Android64,iOSDevice64,iOSSimARM64,Linux64,OSX64,OSXARM64';
     Absent: ''),
    (Folder: 'D130'; Name: 'Delphi 13 Florence'; Suffix: '370'; ProjectVersion: '20.4';
     Enabled: True;
     Platforms: 'Win32,Win64,Win64x,Android,Android64,iOSDevice64,iOSSimARM64,Linux64,OSX64,OSXARM64';
     Absent: '')
  );

var
  /// Root folder of the RAL checkout (--repo, default the current folder).
  vRepo: string;
  /// Number of problems found so far.
  vProblems: Integer;
  /// True with -check: compare instead of writing.
  vCheck: Boolean;

/// Reports one problem.
procedure Problem(const AText: string);
begin
  Inc(vProblems);
  WriteLn(AText);
end;

/// Reads a file as a string of one character per byte (lossless for any content).
function ReadRaw(const AFile: string): string;
var
  vStream: TFileStream;
  vBytes: TBytes;
  vIndex: Integer;
begin
  vStream := TFileStream.Create(AFile, fmOpenRead or fmShareDenyWrite);
  try
    SetLength(vBytes, vStream.Size);
    if Length(vBytes) > 0 then
      vStream.ReadBuffer(vBytes[0], Length(vBytes));
  finally
    vStream.Free;
  end;
  SetLength(Result, Length(vBytes));
  for vIndex := 0 to High(vBytes) do
    Result[vIndex + 1] := Char(vBytes[vIndex]);
end;

/// Writes a string made by ReadRaw back as bytes.
procedure WriteRaw(const AFile, AText: string);
var
  vStream: TFileStream;
  vBytes: TBytes;
  vIndex: Integer;
begin
  SetLength(vBytes, Length(AText));
  for vIndex := 1 to Length(AText) do
    vBytes[vIndex - 1] := Byte(AText[vIndex]);
  ForceDirectories(ExtractFileDir(AFile));
  vStream := TFileStream.Create(AFile, fmCreate);
  try
    if Length(vBytes) > 0 then
      vStream.WriteBuffer(vBytes[0], Length(vBytes));
  finally
    vStream.Free;
  end;
end;

/// Tells whether AFile is one of the package files the tool owns.
function IsPackageFile(const AFile: string): Boolean;
var
  vExt: string;
begin
  vExt := LowerCase(ExtractFileExt(AFile));
  Result := (vExt = '.dpk') or (vExt = '.dproj') or (vExt = '.dcr') or (vExt = '.groupproj');
end;

/// Adds to AList the package files below ADir, relative to ABase.
procedure ListFiles(const ABase, ADir: string; AList: TStrings);
var
  vRec: TSearchRec;
  vPath: string;
begin
  vPath := IncludeTrailingPathDelimiter(ABase + ADir);
  if FindFirst(vPath + '*', faAnyFile, vRec) = 0 then
  try
    repeat
      if (vRec.Name = '.') or (vRec.Name = '..') then
        Continue;
      if vRec.Attr and faDirectory <> 0 then
        ListFiles(ABase, ADir + vRec.Name + PathDelim, AList)
      else if IsPackageFile(vRec.Name) then
        AList.Add(ADir + vRec.Name);
    until FindNext(vRec) <> 0;
  finally
    FindClose(vRec);
  end;
end;

/// Tells whether AName is in the comma separated AList (case insensitive).
function InList(const AName, AList: string): Boolean;
begin
  Result := Pos(',' + LowerCase(AName) + ',', ',' + LowerCase(AList) + ',') > 0;
end;

/// Package name of a project path ('Engine\IndyRAL.dproj' -> 'IndyRAL').
function ProjectName(const APath: string): string;
var
  vIndex: Integer;
begin
  Result := APath;
  for vIndex := Length(Result) downto 1 do
    if (Result[vIndex] = '\') or (Result[vIndex] = '/') then
    begin
      Result := Copy(Result, vIndex + 1, MaxInt);
      Break;
    end;
  Result := ChangeFileExt(Result, '');
end;

/// Removes the whole lines from the one holding AStart to the one holding AEnd.
procedure CutLines(var AText: string; AStart, AEnd: Integer);
begin
  while (AStart > 1) and (AText[AStart - 1] <> #10) do
    Dec(AStart);
  while (AEnd <= Length(AText)) and (AText[AEnd] <> #10) do
    Inc(AEnd);
  Delete(AText, AStart, AEnd - AStart + 1);
end;

/// Replaces the one occurrence of AOld that the master must have; reports it otherwise.
function ReplaceOnce(const AText, AOld, ANew, AFile: string): string;
begin
  if Pos(AOld, AText) = 0 then
  begin
    Problem(AFile + ': master has no ' + AOld);
    Exit(AText);
  end;
  Result := StringReplace(AText, AOld, ANew, []);
end;

/// Turns off in a .dproj every platform the version does not have.
function FixPlatforms(const AText: string; const AVersion: TDelphiVersion): string;
const
  cTag = '<Platform value="';
var
  vPos, vQuote, vEnd: Integer;
  vName: string;
begin
  Result := AText;
  vPos := Pos(cTag, Result);
  while vPos > 0 do
  begin
    vQuote := PosEx('"', Result, vPos + Length(cTag));
    vName := Copy(Result, vPos + Length(cTag), vQuote - vPos - Length(cTag));
    vEnd := PosEx('</Platform>', Result, vQuote);
    if (vEnd > 0) and (Copy(Result, vQuote, 2) = '">') and
      (Copy(Result, vQuote + 2, vEnd - vQuote - 2) = 'True') and
      not InList(vName, AVersion.Platforms) then
    begin
      Delete(Result, vQuote + 2, 4);
      Insert('False', Result, vQuote + 2);
    end;
    vPos := PosEx(cTag, Result, vQuote);
  end;
end;

/// Drops from a ';' list of projects or targets the absent packages.
function FilterList(const AList, AAbsent: string): string;
var
  vItems: TStringList;
  vIndex, vColon: Integer;
  vName: string;
begin
  vItems := TStringList.Create;
  try
    vItems.StrictDelimiter := True;
    vItems.Delimiter := ';';
    vItems.DelimitedText := AList;
    for vIndex := vItems.Count - 1 downto 0 do
    begin
      vName := ProjectName(vItems[vIndex]);
      vColon := Pos(':', vName);
      if vColon > 0 then
        vName := Copy(vName, 1, vColon - 1);
      if InList(vName, AAbsent) then
        vItems.Delete(vIndex);
    end;
    Result := vItems.DelimitedText;
  finally
    vItems.Free;
  end;
end;

/// Rewrites every value between AOpen and AClose with FilterList.
function FilterValues(const AText, AOpen, AClose, AAbsent: string): string;
var
  vPos, vEnd: Integer;
  vValue: string;
begin
  Result := AText;
  vPos := Pos(AOpen, Result);
  while vPos > 0 do
  begin
    Inc(vPos, Length(AOpen));
    vEnd := PosEx(AClose, Result, vPos);
    if vEnd = 0 then
      Break;
    vValue := FilterList(Copy(Result, vPos, vEnd - vPos), AAbsent);
    Delete(Result, vPos, vEnd - vPos);
    Insert(vValue, Result, vPos);
    vPos := PosEx(AOpen, Result, vPos + Length(vValue));
  end;
end;

/// Leaves out of the group project the absent packages.
function FixGroup(const AText, AAbsent: string): string;
const
  cProject = '<Projects Include="';
  cTarget = '<Target Name="';
var
  vPos, vQuote, vEnd: Integer;
  vName: string;
begin
  Result := AText;
  if AAbsent = '' then
    Exit;
  vPos := Pos(cProject, Result);
  while vPos > 0 do
  begin
    vQuote := PosEx('"', Result, vPos + Length(cProject));
    vName := ProjectName(Copy(Result, vPos + Length(cProject), vQuote - vPos - Length(cProject)));
    if InList(vName, AAbsent) then
    begin
      vEnd := PosEx('</Projects>', Result, vQuote);
      CutLines(Result, vPos, vEnd);
      vPos := Pos(cProject, Result);
    end
    else
      vPos := PosEx(cProject, Result, vQuote);
  end;
  vPos := Pos(cTarget, Result);
  while vPos > 0 do
  begin
    vQuote := PosEx('"', Result, vPos + Length(cTarget));
    vName := Copy(Result, vPos + Length(cTarget), vQuote - vPos - Length(cTarget));
    if Pos(':', vName) > 0 then
      vName := Copy(vName, 1, Pos(':', vName) - 1);
    if InList(vName, AAbsent) then
    begin
      vEnd := PosEx('</Target>', Result, vQuote);
      CutLines(Result, vPos, vEnd);
      vPos := Pos(cTarget, Result);
    end
    else
      vPos := PosEx(cTarget, Result, vQuote);
  end;
  Result := FilterValues(Result, '<Dependencies>', '</Dependencies>', AAbsent);
  Result := FilterValues(Result, 'DependsOnTargets="', '"', AAbsent);
  Result := FilterValues(Result, 'Targets="', '"', AAbsent);
end;

/// What the master file AFile becomes in AVersion.
function Transform(const AFile, AText: string; const AVersion, AMaster: TDelphiVersion): string;
var
  vExt: string;
begin
  Result := AText;
  vExt := LowerCase(ExtractFileExt(AFile));
  if vExt = '.dpk' then
    Result := ReplaceOnce(Result, '{$LIBSUFFIX ''' + AMaster.Suffix + '''}',
      '{$LIBSUFFIX ''' + AVersion.Suffix + '''}', AFile)
  else if vExt = '.dproj' then
  begin
    Result := ReplaceOnce(Result, '<ProjectVersion>' + AMaster.ProjectVersion + '</ProjectVersion>',
      '<ProjectVersion>' + AVersion.ProjectVersion + '</ProjectVersion>', AFile);
    Result := ReplaceOnce(Result, '<DllSuffix>' + AMaster.Suffix + '</DllSuffix>',
      '<DllSuffix>' + AVersion.Suffix + '</DllSuffix>', AFile);
    Result := StringReplace(Result, 'compiled\' + AMaster.Folder + '\',
      'compiled\' + AVersion.Folder + '\', [rfReplaceAll]);
    Result := FixPlatforms(Result, AVersion);
  end
  else if vExt = '.groupproj' then
    Result := FixGroup(Result, AVersion.Absent);
end;

/// The requires clause of a .dpk, comma separated, comments left out.
function DpkRequires(const AText: string): string;
var
  vLower: string;
  vPos, vEnd, vIndex: Integer;
begin
  Result := '';
  vLower := LowerCase(AText);
  vPos := Pos(#10'requires', vLower);
  if vPos = 0 then
    Exit;
  Inc(vPos, Length(#10'requires'));
  vEnd := PosEx(';', vLower, vPos);
  for vIndex := vPos to vEnd - 1 do
    if not CharInSet(AText[vIndex], [' ', #9, #13, #10]) then
      Result := Result + AText[vIndex];
end;

/// Tells whether AText holds a drive-letter or UNC path ('C:\', '\\server').
function AbsolutePathIn(const AText: string): string;
var
  vIndex: Integer;
begin
  Result := '';
  for vIndex := 2 to Length(AText) - 2 do
    if (AText[vIndex + 1] = ':') and (AText[vIndex + 2] = '\') and
      CharInSet(AText[vIndex], ['A'..'Z', 'a'..'z']) and
      not CharInSet(AText[vIndex - 1], ['A'..'Z', 'a'..'z', '0'..'9', '_']) then
      Exit(Copy(AText, vIndex, 40));
  vIndex := Pos('"\\', AText);
  if vIndex > 0 then
    Result := Copy(AText, vIndex + 1, 40);
end;

/// Compares the suffixes of the table with the installer's DelphiProdutos.
procedure CheckInstaller(const AFile: string);
var
  vText, vName, vSuffix: string;
  vPos, vEnd, vIndex, vFound: Integer;
begin
  if not FileExists(AFile) then
  begin
    WriteLn('installer not found (', AFile, '): suffixes not compared; use --installer=');
    Exit;
  end;
  vText := ReadRaw(AFile);
  vFound := 0;
  for vIndex := Low(cVersions) to High(cVersions) do
  begin
    vPos := Pos('Nome: ''' + cVersions[vIndex].Name + '''', vText);
    if vPos = 0 then
    begin
      Problem('installer: no ' + cVersions[vIndex].Name + ' in DelphiProdutos');
      Continue;
    end;
    vPos := PosEx('Sufixo: ''', vText, vPos) + Length('Sufixo: ''');
    vEnd := PosEx('''', vText, vPos);
    vSuffix := Copy(vText, vPos, vEnd - vPos);
    vName := cVersions[vIndex].Name;
    if vSuffix <> cVersions[vIndex].Suffix then
      Problem(Format('installer: %s has suffix %s, the table %s',
        [vName, vSuffix, cVersions[vIndex].Suffix]))
    else
      Inc(vFound);
  end;
  WriteLn(Format('installer: %d suffixes match DelphiProdutos', [vFound]));
end;

/// Checks the master: suffix, ProjectVersion, absolute paths, the absent names.
procedure CheckMaster(const AMasterDir: string; AFiles: TStrings; const AMaster: TDelphiVersion);
var
  vIndex, vVersion, vItem: Integer;
  vText, vExt, vName, vPath: string;
  vPackages, vAbsent: TStringList;
begin
  vPackages := TStringList.Create;
  vAbsent := TStringList.Create;
  try
    for vIndex := 0 to AFiles.Count - 1 do
    begin
      vExt := LowerCase(ExtractFileExt(AFiles[vIndex]));
      if vExt = '.dcr' then
        Continue;
      vText := ReadRaw(AMasterDir + AFiles[vIndex]);
      vPath := AbsolutePathIn(vText);
      if vPath <> '' then
        Problem(AFiles[vIndex] + ': absolute path ' + vPath);
      if vExt = '.dpk' then
      begin
        vPackages.Values[ProjectName(AFiles[vIndex])] := DpkRequires(vText);
        if Pos('{$LIBSUFFIX ''' + AMaster.Suffix + '''}', vText) = 0 then
          Problem(AFiles[vIndex] + ': no {$LIBSUFFIX ''' + AMaster.Suffix + '''}');
      end
      else if vExt = '.dproj' then
      begin
        if Pos('<ProjectVersion>' + AMaster.ProjectVersion + '</ProjectVersion>', vText) = 0 then
          Problem(AFiles[vIndex] + ': ProjectVersion is not ' + AMaster.ProjectVersion);
        if Pos('<DllSuffix>' + AMaster.Suffix + '</DllSuffix>', vText) = 0 then
          Problem(AFiles[vIndex] + ': no <DllSuffix>' + AMaster.Suffix +
            '</DllSuffix>: the IDE would drop the LIBSUFFIX of the .dpk');
      end;
    end;
    for vVersion := Low(cVersions) to High(cVersions) do
    begin
      vAbsent.CommaText := cVersions[vVersion].Absent;
      for vItem := 0 to vAbsent.Count - 1 do
        if vPackages.IndexOfName(vAbsent[vItem]) < 0 then
          Problem(cVersions[vVersion].Folder + ': absent package ' + vAbsent[vItem] +
            ' is not in the master');
      for vItem := 0 to vPackages.Count - 1 do
      begin
        vName := vPackages.Names[vItem];
        if InList(vName, cVersions[vVersion].Absent) then
          Continue;
        vAbsent.CommaText := vPackages.ValueFromIndex[vItem];
        for vIndex := 0 to vAbsent.Count - 1 do
          if InList(vAbsent[vIndex], cVersions[vVersion].Absent) then
            Problem(Format('%s: %s requires %s, which is absent there',
              [cVersions[vVersion].Folder, vName, vAbsent[vIndex]]));
      end;
    end;
  finally
    vAbsent.Free;
    vPackages.Free;
  end;
end;

/// The Targets="..." list of the group target AName, between ';'.
function GroupList(const AText, AName: string): string;
var
  vPos, vEnd: Integer;
begin
  Result := '';
  vPos := Pos('<Target Name="' + AName + '">', AText);
  if vPos = 0 then
    Exit;
  vPos := PosEx('<CallTarget Targets="', AText, vPos);
  if vPos = 0 then
    Exit;
  Inc(vPos, Length('<CallTarget Targets="'));
  vEnd := PosEx('"', AText, vPos);
  Result := ';' + LowerCase(Copy(AText, vPos, vEnd - vPos)) + ';';
end;

/// Checks that every package is in the master's .groupproj and in the Lazarus .lpg.
procedure CheckGroups(const AMasterDir, ALazarusDir: string; AFiles: TStrings);
const
  cGroup = 'PascalRALComponents.groupproj';
  cLazarusGroup = 'PascalRALGroup.lpg';
var
  vText, vLower, vName, vBuild, vClean, vMake: string;
  vIndex: Integer;
  vRec: TSearchRec;
  vFolders, vLazarus: TStringList;
begin
  vText := ReadRaw(AMasterDir + cGroup);
  vLower := LowerCase(vText);
  vBuild := GroupList(vText, 'Build');
  vClean := GroupList(vText, 'Clean');
  vMake := GroupList(vText, 'Make');
  for vIndex := 0 to AFiles.Count - 1 do
    if LowerCase(ExtractFileExt(AFiles[vIndex])) = '.dproj' then
    begin
      vName := LowerCase(ProjectName(AFiles[vIndex]));
      if Pos('<projects include="' + LowerCase(StringReplace(AFiles[vIndex], '/', '\',
        [rfReplaceAll])) + '"', vLower) = 0 then
        Problem(cGroup + ': no <Projects> of ' + AFiles[vIndex]);
      if (Pos('<target name="' + vName + '"', vLower) = 0) or
        (Pos('<target name="' + vName + ':clean"', vLower) = 0) or
        (Pos('<target name="' + vName + ':make"', vLower) = 0) then
        Problem(cGroup + ': a <Target> of ' + AFiles[vIndex] + ' is missing');
      if (Pos(';' + vName + ';', vBuild) = 0) or (Pos(';' + vName + ':clean;', vClean) = 0) or
        (Pos(';' + vName + ':make;', vMake) = 0) then
        Problem(cGroup + ': ' + AFiles[vIndex] + ' is not in the Build, Clean and Make lists');
    end;
  vLower := LowerCase(ReadRaw(ALazarusDir + cLazarusGroup));
  vFolders := TStringList.Create;
  vLazarus := TStringList.Create;
  try
    vFolders.Add('');
    if FindFirst(ALazarusDir + '*', faAnyFile, vRec) = 0 then
    try
      repeat
        if (vRec.Attr and faDirectory <> 0) and (vRec.Name <> '.') and (vRec.Name <> '..') then
          vFolders.Add(vRec.Name + PathDelim);
      until FindNext(vRec) <> 0;
    finally
      FindClose(vRec);
    end;
    for vIndex := 0 to vFolders.Count - 1 do
      if FindFirst(ALazarusDir + vFolders[vIndex] + '*.lpk', faAnyFile, vRec) = 0 then
      try
        repeat
          vLazarus.Add(StringReplace(vFolders[vIndex] + vRec.Name, '/', '\', [rfReplaceAll]));
        until FindNext(vRec) <> 0;
      finally
        FindClose(vRec);
      end;
    for vIndex := 0 to vLazarus.Count - 1 do
      if not InList(ProjectName(vLazarus[vIndex]), cNoLazarusGroup) and
        (Pos('filename="' + LowerCase(vLazarus[vIndex]) + '"', vLower) = 0) then
        Problem(cLazarusGroup + ': no <Target> of ' + vLazarus[vIndex]);
  finally
    vLazarus.Free;
    vFolders.Free;
  end;
end;

/// Generates or checks the folder of one version; answers the files written or differing.
function DoVersion(const ABase, AMasterDir: string; AFiles: TStrings;
  const AVersion, AMaster: TDelphiVersion): Integer;
var
  vDir, vTarget, vText: string;
  vExisting: TStringList;
  vIndex, vSkipped: Integer;
begin
  Result := 0;
  vSkipped := 0;
  vDir := ABase + AVersion.Folder + PathDelim;
  vExisting := TStringList.Create;
  try
    if DirectoryExists(vDir) then
      ListFiles(vDir, '', vExisting);
    if not AVersion.Enabled then
    begin
      if vExisting.Count > 0 then
        Problem(AVersion.Folder + ': folder of a disabled version');
      Exit;
    end;
    for vIndex := 0 to AFiles.Count - 1 do
    begin
      if InList(ProjectName(AFiles[vIndex]), AVersion.Absent) then
      begin
        Inc(vSkipped);
        Continue;
      end;
      vText := Transform(AFiles[vIndex], ReadRaw(AMasterDir + AFiles[vIndex]), AVersion, AMaster);
      vTarget := vDir + AFiles[vIndex];
      if vExisting.IndexOf(AFiles[vIndex]) >= 0 then
        vExisting.Delete(vExisting.IndexOf(AFiles[vIndex]));
      if FileExists(vTarget) and (ReadRaw(vTarget) = vText) then
        Continue;
      Inc(Result);
      if vCheck then
        Problem(AVersion.Folder + PathDelim + AFiles[vIndex] +
          IfThen(FileExists(vTarget), ': differs from the master', ': missing'))
      else
        WriteRaw(vTarget, vText);
    end;
    for vIndex := 0 to vExisting.Count - 1 do
    begin
      Inc(Result);
      if vCheck then
        Problem(AVersion.Folder + PathDelim + vExisting[vIndex] + ': not in the master for this version')
      else
        DeleteFile(vDir + vExisting[vIndex]);
    end;
    if not vCheck then
      WriteLn(Format('%-6s %-22s suffix %-4s %d file(s) written or removed, %d package file(s) left out',
        [AVersion.Folder, AVersion.Name, AVersion.Suffix, Result, vSkipped]));
  finally
    vExisting.Free;
  end;
end;

/// Prints how to call the program.
procedure ShowUsage;
begin
  WriteLn('usage: pkgversions [--repo=<RAL root>] [-check] [--installer=<RALInst.IDE.pas>] [-list]');
  WriteLn('  Generates pkg/Delphi/D<version> for every enabled version from the master');
  WriteLn('  pkg/Delphi/' + cMaster + '. -check writes nothing and exits 1 when a folder differs');
  WriteLn('  from what the master makes, the master breaks a rule, or a suffix differs from');
  WriteLn('  the installer''s (default: ..\PascalRAL-Instalador next to the checkout).');
  WriteLn('  -list prints the version table.');
end;

var
  vArg, vBase, vInstaller, vMasterDir: string;
  vFiles: TStringList;
  vIndex, vMaster: Integer;
  vList: Boolean;

begin
  vFiles := TStringList.Create;
  try
    try
      vRepo := GetCurrentDir;
      vInstaller := '';
      vList := False;
      for vIndex := 1 to ParamCount do
      begin
        vArg := ParamStr(vIndex);
        if Pos('--repo=', vArg) = 1 then
          vRepo := ExpandFileName(Copy(vArg, 8, MaxInt))
        else if Pos('--installer=', vArg) = 1 then
          vInstaller := ExpandFileName(Copy(vArg, 13, MaxInt))
        else if (vArg = '-check') or (vArg = '--check') then
          vCheck := True
        else if (vArg = '-list') or (vArg = '--list') then
          vList := True
        else
        begin
          ShowUsage;
          ExitCode := 2;
          Exit;
        end;
      end;
      vMaster := -1;
      for vIndex := Low(cVersions) to High(cVersions) do
      begin
        if cVersions[vIndex].Folder = cMaster then
          vMaster := vIndex;
        if vList then
          WriteLn(Format('%-6s %-22s %-4s %-5s %-8s %s | absent: %s',
            [cVersions[vIndex].Folder, cVersions[vIndex].Name, cVersions[vIndex].Suffix,
             cVersions[vIndex].ProjectVersion, IfThen(cVersions[vIndex].Enabled, 'on', 'off'),
             cVersions[vIndex].Platforms, cVersions[vIndex].Absent]));
      end;
      if vList then
        Exit;
      vRepo := IncludeTrailingPathDelimiter(vRepo);
      vBase := vRepo + 'pkg' + PathDelim + 'Delphi' + PathDelim;
      vMasterDir := vBase + cMaster + PathDelim;
      if not DirectoryExists(vMasterDir) then
        raise Exception.Create('no master folder ' + vMasterDir + '; use --repo=');
      ListFiles(vMasterDir, '', vFiles);
      vFiles.Sort;
      CheckMaster(vMasterDir, vFiles, cVersions[vMaster]);
      CheckGroups(vMasterDir, vRepo + 'pkg' + PathDelim + 'Lazarus' + PathDelim, vFiles);
      if vInstaller = '' then
        vInstaller := ExpandFileName(vRepo + '..' + PathDelim + 'PascalRAL-Instalador' + PathDelim +
          'src' + PathDelim + 'classes' + PathDelim + 'RALInst.IDE.pas');
      CheckInstaller(vInstaller);
      if (vProblems > 0) and not vCheck then
      begin
        WriteLn(Format('%d problem(s) in the master: nothing written', [vProblems]));
        ExitCode := 1;
        Exit;
      end;
      for vIndex := Low(cVersions) to High(cVersions) do
        if vIndex <> vMaster then
          DoVersion(vBase, vMasterDir, vFiles, cVersions[vIndex], cVersions[vMaster]);
      if vProblems > 0 then
      begin
        WriteLn(Format('%d problem(s)', [vProblems]));
        ExitCode := 1;
      end
      else if vCheck then
        WriteLn(Format('OK: %d master file(s), every version folder up to date', [vFiles.Count]));
    except
      on E: Exception do
      begin
        WriteLn('pkgversions: ', E.Message);
        ExitCode := 2;
      end;
    end;
  finally
    vFiles.Free;
  end;
end.
