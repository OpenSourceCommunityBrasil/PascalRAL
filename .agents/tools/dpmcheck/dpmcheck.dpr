{ Checks the DPM package specs (pkg/DPM/*.dspec) against the master Delphi packages
  (pkg/Delphi/D130): every package has a spec or a reason to stay out, every unit, include
  and form a package needs is in its spec's sources, every RAL package in a requires is a
  dependency, every third-party unit a package uses comes from a package in its requires,
  every compiler a spec declares has the package in its version folder, no absolute path,
  and the version copies are up to date (runs pkgversions -check). With -pack=<feed> it
  also packs every spec with "dpm pack" and checks that no .dpkg came out empty or without
  the units of its packages. }
program dpmcheck;

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}
{$APPTYPE CONSOLE}

uses
  {$IFNDEF FPC}
  {$IFDEF MSWINDOWS}
  Winapi.Windows,
  {$ENDIF}
  {$ENDIF}
  Classes, SysUtils, StrUtils;

type
  /// One package of the master folder.
  TMasterPackage = class
  public
    /// Package name ('IndyRAL').
    Name: string;
    /// Path below the version folder, without extension ('Engine/IndyRAL').
    Rel: string;
    /// The requires clause, one name per item.
    Requires: TStringList;
    /// The units of the contains clause, as paths relative to the repository root.
    Units: TStringList;
    /// True for a {$DESIGNONLY} package.
    DesignOnly: Boolean;
    /// True when the master folder has the package's .dcr.
    HasDcr: Boolean;
    /// Text of the master .dproj.
    Dproj: string;
    /// Id of the spec that builds it ('' when none).
    Owner: string;
    constructor Create;
    destructor Destroy; override;
  end;

  /// One source entry of a spec.
  TSourceEntry = record
    Src: string;
    Dest: string;
    Exclude: string;
  end;

  /// One package spec (.dspec), read with the subset of YAML the specs use.
  TSpec = class
  public
    /// File name, without folder.
    FileName: string;
    Id: string;
    Version: string;
    Description: string;
    License: string;
    PackageSource: string;
    /// One line per compiler: 'compiler=Platform1,Platform2'.
    Targets: TStringList;
    /// One line per dependency: 'id=version'.
    Dependencies: TStringList;
    Sources: array of TSourceEntry;
    /// Projects, as written ('pkg/Delphi/$packageSource$/Engine/IndyRAL.dproj').
    Build: TStringList;
    Design: TStringList;
    Templates: Integer;
    constructor Create;
    destructor Destroy; override;
  end;

const
  /// Folder of the master packages.
  cMaster = 'D130';
  /// Prefix of every RAL id.
  cPrefix = 'OpenSourceCommunityBrasil.PascalRAL';
  /// The value of the packageSource variable every spec with projects declares.
  cPackageSource = 'D$compilershortversion$';
  /// Compilers a spec may name (the DPM's list from XE2) and their version folders.
  cCompilers: array[0..14] of array[0..1] of string = (
    ('XE2', 'DXE2'), ('XE3', 'DXE3'), ('XE4', 'DXE4'), ('XE5', 'DXE5'), ('XE6', 'DXE6'),
    ('XE7', 'DXE7'), ('XE8', 'DXE8'), ('10.0', 'D100'), ('10.1', 'D101'), ('10.2', 'D102'),
    ('10.3', 'D103'), ('10.4', 'D104'), ('11.0', 'D110'), ('12.0', 'D120'), ('13.0', 'D130'));
  /// Platforms the DPM knows.
  cPlatforms = 'Win32,Win64,WinARM64EC,MacOS32,MacOS64,MacOSARM64,Android,Android64,' +
    'iOS32,iOS64,iOSSimulator,iOSSimARM64,Linux64';
  /// Packages kept out of the DPM, with the reason (name=reason).
  cOutside: array[0..7] of string = (
    'SynopseRAL=needs mORMot2, which has no DPM package (wave 2, PLANO_DPM F6)',
    'RALDBZeosPackage=needs Zeos, which has no DPM package (wave 2, PLANO_DPM F6)',
    'RALDBZeosDsgn=needs Zeos, which has no DPM package (wave 2, PLANO_DPM F6)',
    'UniGUIRAL=needs uniGUI (commercial): installer only',
    'UniGUIRALDsgn=needs uniGUI (commercial): installer only',
    'XSocketRAL=needs Delphi-Cross-Socket, which has no DPM package',
    'KwikRAL=Android only, no Android build proven yet (PLANO_DPM F2)',
    'OkHttpRAL=Android only, no Android build proven yet (PLANO_DPM F2)');
  /// Packages that come with the IDE and what each brings along (name=requires).
  cIDEPackages: array[0..19] of string = (
    'rtl=', 'dbrtl=rtl', 'vcl=rtl', 'vclx=vcl', 'inet=rtl', 'designide=vcl,rtl', 'dcldb=designide,dbrtl,vcl',
    'bindengine=rtl', 'bindcomp=bindengine', 'IndySystem=rtl', 'IndyCore=IndySystem',
    'IndyProtocols=IndyCore', 'FireDAC=dbrtl', 'FireDACCommon=dbrtl',
    'FireDACCommonDriver=FireDACCommon', 'FireDACIBDriver=FireDACCommonDriver',
    'FireDACMySQLDriver=FireDACCommonDriver', 'FireDACPgDriver=FireDACCommonDriver',
    'FireDACSqliteDriver=FireDACCommonDriver', 'vclFireDAC=vcl,FireDAC');
  /// Indy packages and the bundled DPM ids that stand for them.
  cIndyIds = 'Indy.System,Indy.Core,Indy.Protocols';

var
  /// Root folder of the RAL checkout, with a trailing delimiter.
  vRepo: string;
  /// Number of problems found so far.
  vProblems: Integer;
  /// Master packages, by name (objects are TMasterPackage).
  vPackages: TStringList;
  /// Specs, by id (objects are TSpec).
  vSpecs: TStringList;
  /// RALVERSION of src/core/RALConsts.pas.
  vVersion: string;
  /// Every unit of a master package: 'unit=package', lower case unit names.
  vUnitOwners: TStringList;

constructor TMasterPackage.Create;
begin
  inherited Create;
  Requires := TStringList.Create;
  Units := TStringList.Create;
end;

destructor TMasterPackage.Destroy;
begin
  Requires.Free;
  Units.Free;
  inherited Destroy;
end;

constructor TSpec.Create;
begin
  inherited Create;
  Targets := TStringList.Create;
  Dependencies := TStringList.Create;
  Build := TStringList.Create;
  Design := TStringList.Create;
end;

destructor TSpec.Destroy;
begin
  Targets.Free;
  Dependencies.Free;
  Build.Free;
  Design.Free;
  inherited Destroy;
end;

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

/// Copies a file byte for byte.
procedure CopyRaw(const ASource, ATarget: string);
var
  vIn, vOut: TFileStream;
begin
  vIn := TFileStream.Create(ASource, fmOpenRead or fmShareDenyWrite);
  try
    vOut := TFileStream.Create(ATarget, fmCreate);
    try
      vOut.CopyFrom(vIn, 0);
    finally
      vOut.Free;
    end;
  finally
    vIn.Free;
  end;
end;

/// Path with '/' separators.
function Slashes(const APath: string): string;
begin
  Result := StringReplace(APath, '\', '/', [rfReplaceAll]);
end;

/// Native path of a repository-relative path.
function Native(const APath: string): string;
begin
  Result := vRepo + StringReplace(APath, '/', PathDelim, [rfReplaceAll]);
end;

/// Resolves '.' and '..' in a relative path; '/' separators in and out.
function Normalize(const APath: string): string;
var
  vParts: TStringList;
  vIndex: Integer;
begin
  vParts := TStringList.Create;
  try
    vParts.StrictDelimiter := True;
    vParts.Delimiter := '/';
    vParts.DelimitedText := Slashes(APath);
    vIndex := 0;
    while vIndex < vParts.Count do
      if (vParts[vIndex] = '.') or (vParts[vIndex] = '') then
        vParts.Delete(vIndex)
      else if (vParts[vIndex] = '..') and (vIndex > 0) and (vParts[vIndex - 1] <> '..') then
      begin
        vParts.Delete(vIndex);
        vParts.Delete(vIndex - 1);
        Dec(vIndex);
      end
      else
        Inc(vIndex);
    Result := vParts.DelimitedText;
  finally
    vParts.Free;
  end;
end;

/// Folder part of a '/' path ('' for a bare name).
function DirOf(const APath: string): string;
var
  vIndex: Integer;
begin
  Result := '';
  for vIndex := Length(APath) downto 1 do
    if APath[vIndex] = '/' then
      Exit(Copy(APath, 1, vIndex - 1));
end;

/// Name part of a '/' path.
function NameOf(const APath: string): string;
var
  vIndex: Integer;
begin
  Result := APath;
  for vIndex := Length(APath) downto 1 do
    if APath[vIndex] = '/' then
      Exit(Copy(APath, vIndex + 1, MaxInt));
end;

/// Joins a folder and a relative path, resolving '..'.
function JoinPath(const ADir, APath: string): string;
begin
  if ADir = '' then
    Result := Normalize(APath)
  else
    Result := Normalize(ADir + '/' + Slashes(APath));
end;

/// Tells whether AName is in the comma separated AList (case insensitive).
function InList(const AName, AList: string): Boolean;
begin
  Result := Pos(',' + LowerCase(AName) + ',', ',' + LowerCase(AList) + ',') > 0;
end;

/// Wildcard match ('*' and '?'), case insensitive, as Windows names compare.
function MatchMask(const AName, AMask: string): Boolean;

  function Match(ANameIndex, AMaskIndex: Integer): Boolean;
  begin
    while AMaskIndex <= Length(AMask) do
    begin
      if AMask[AMaskIndex] = '*' then
      begin
        while ANameIndex <= Length(AName) + 1 do
        begin
          if Match(ANameIndex, AMaskIndex + 1) then
            Exit(True);
          Inc(ANameIndex);
        end;
        Exit(False);
      end;
      if ANameIndex > Length(AName) then
        Exit(False);
      if (AMask[AMaskIndex] <> '?') and
        (UpCase(AMask[AMaskIndex]) <> UpCase(AName[ANameIndex])) then
        Exit(False);
      Inc(ANameIndex);
      Inc(AMaskIndex);
    end;
    Result := ANameIndex > Length(AName);
  end;

begin
  Result := Match(1, 1);
end;

/// Removes comments (but not compiler directives) from Pascal text.
function StripComments(const AText: string): string;
var
  vIndex: Integer;
begin
  Result := '';
  vIndex := 1;
  while vIndex <= Length(AText) do
  begin
    if (AText[vIndex] = '/') and (vIndex < Length(AText)) and (AText[vIndex + 1] = '/') then
    begin
      while (vIndex <= Length(AText)) and (AText[vIndex] <> #10) do
        Inc(vIndex);
    end
    else if (AText[vIndex] = '{') and ((vIndex = Length(AText)) or (AText[vIndex + 1] <> '$')) then
    begin
      while (vIndex <= Length(AText)) and (AText[vIndex] <> '}') do
        Inc(vIndex);
      Inc(vIndex);
      Result := Result + ' ';
    end
    else if (AText[vIndex] = '(') and (vIndex < Length(AText)) and (AText[vIndex + 1] = '*') then
    begin
      Inc(vIndex, 2);
      while (vIndex < Length(AText)) and not ((AText[vIndex] = '*') and (AText[vIndex + 1] = ')')) do
        Inc(vIndex);
      Inc(vIndex, 2);
      Result := Result + ' ';
    end
    else if AText[vIndex] = '''' then
    begin
      repeat
        Result := Result + AText[vIndex];
        Inc(vIndex);
      until (vIndex > Length(AText)) or (AText[vIndex] = '''') or (AText[vIndex] = #10);
      if vIndex <= Length(AText) then
      begin
        Result := Result + AText[vIndex];
        Inc(vIndex);
      end;
    end
    else
    begin
      Result := Result + AText[vIndex];
      Inc(vIndex);
    end;
  end;
end;

/// Text of the clause that starts with the word AWord and ends at the next ';'.
function ClauseOf(const AText, AWord: string): string;
var
  vLower: string;
  vPos, vEnd: Integer;
begin
  Result := '';
  vLower := LowerCase(AText);
  vPos := Pos(LowerCase(AWord), vLower);
  while vPos > 0 do
  begin
    if ((vPos = 1) or CharInSet(vLower[vPos - 1], [' ', #9, #10, #13])) and
      CharInSet(vLower[vPos + Length(AWord)], [' ', #9, #10, #13]) then
    begin
      vEnd := PosEx(';', AText, vPos);
      Exit(Copy(AText, vPos + Length(AWord), vEnd - vPos - Length(AWord)));
    end;
    vPos := PosEx(LowerCase(AWord), vLower, vPos + 1);
  end;
end;

/// Drops compiler directives from a clause, keeping what is between them.
function DropDirectives(const AText: string): string;
var
  vIndex: Integer;
begin
  Result := '';
  vIndex := 1;
  while vIndex <= Length(AText) do
    if AText[vIndex] = '{' then
    begin
      while (vIndex <= Length(AText)) and (AText[vIndex] <> '}') do
        Inc(vIndex);
      Inc(vIndex);
      Result := Result + ' ';
    end
    else
    begin
      Result := Result + AText[vIndex];
      Inc(vIndex);
    end;
end;

/// Splits a comma separated clause into trimmed items.
procedure SplitItems(const AText: string; AList: TStrings);
var
  vItems: TStringList;
  vIndex: Integer;
begin
  vItems := TStringList.Create;
  try
    vItems.StrictDelimiter := True;
    vItems.Delimiter := ',';
    vItems.DelimitedText := StringReplace(StringReplace(StringReplace(AText, #13, ' ', [rfReplaceAll]),
      #10, ' ', [rfReplaceAll]), #9, ' ', [rfReplaceAll]);
    for vIndex := 0 to vItems.Count - 1 do
      if Trim(vItems[vIndex]) <> '' then
        AList.Add(Trim(vItems[vIndex]));
  finally
    vItems.Free;
  end;
end;

/// Tells whether AText holds a drive-letter or UNC path; answers a piece of it.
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

/// Reads one master package.
procedure LoadPackage(const ADir, ARel: string);
var
  vPackage: TMasterPackage;
  vText, vClause, vItem, vPath: string;
  vItems: TStringList;
  vIndex, vPos: Integer;
begin
  vPackage := TMasterPackage.Create;
  vPackage.Rel := Slashes(ChangeFileExt(ARel, ''));
  vPackage.Name := NameOf(vPackage.Rel);
  vPackages.AddObject(vPackage.Name, vPackage);
  vText := ReadRaw(ADir + ARel);
  vPath := AbsolutePathIn(vText);
  if vPath <> '' then
    Problem(cMaster + '/' + Slashes(ARel) + ': absolute path ' + vPath);
  vPackage.DesignOnly := Pos('{$DESIGNONLY}', UpperCase(vText)) > 0;
  vPackage.HasDcr := FileExists(ADir + ChangeFileExt(ARel, '.dcr'));
  if FileExists(ADir + ChangeFileExt(ARel, '.dproj')) then
  begin
    vPackage.Dproj := ReadRaw(ADir + ChangeFileExt(ARel, '.dproj'));
    vPath := AbsolutePathIn(vPackage.Dproj);
    if vPath <> '' then
      Problem(cMaster + '/' + Slashes(ChangeFileExt(ARel, '.dproj')) + ': absolute path ' + vPath);
  end
  else
    Problem(cMaster + '/' + Slashes(ARel) + ': no .dproj');
  vText := StripComments(vText);
  SplitItems(DropDirectives(ClauseOf(vText, 'requires')), vPackage.Requires);
  vItems := TStringList.Create;
  try
    vClause := ClauseOf(vText, 'contains');
    SplitItems(DropDirectives(vClause), vItems);
    for vIndex := 0 to vItems.Count - 1 do
    begin
      vItem := vItems[vIndex];
      vPos := Pos('''', vItem);
      if vPos = 0 then
      begin
        Problem(cMaster + '/' + Slashes(ARel) + ': unit without a path: ' + vItem);
        Continue;
      end;
      vItem := Copy(vItem, vPos + 1, MaxInt);
      vItem := Copy(vItem, 1, Pos('''', vItem) - 1);
      vPackage.Units.Add(JoinPath('pkg/Delphi/' + cMaster + '/' + DirOf(vPackage.Rel), vItem));
      vUnitOwners.Add(LowerCase(ChangeFileExt(NameOf(Slashes(vItem)), '')) + '=' + vPackage.Name);
    end;
  finally
    vItems.Free;
  end;
end;

/// Reads every master package below ADir + ASub.
procedure LoadPackages(const ADir, ASub: string);
var
  vRec: TSearchRec;
begin
  if FindFirst(ADir + ASub + '*', faAnyFile, vRec) = 0 then
  try
    repeat
      if (vRec.Name = '.') or (vRec.Name = '..') then
        Continue;
      if vRec.Attr and faDirectory <> 0 then
        LoadPackages(ADir, ASub + vRec.Name + PathDelim)
      else if SameText(ExtractFileExt(vRec.Name), '.dpk') then
        LoadPackage(ADir, ASub + vRec.Name);
    until FindNext(vRec) <> 0;
  finally
    FindClose(vRec);
  end;
end;

/// Value of a YAML scalar, quotes taken off.
function Unquote(const AValue: string): string;
begin
  Result := Trim(AValue);
  if (Length(Result) >= 2) and (Result[1] = '''') and (Result[Length(Result)] = '''') then
    Result := StringReplace(Copy(Result, 2, Length(Result) - 2), '''''', '''', [rfReplaceAll])
  else if (Length(Result) >= 2) and (Result[1] = '"') and (Result[Length(Result)] = '"') then
    Result := Copy(Result, 2, Length(Result) - 2);
end;

/// A YAML flow list ('[a, b]') as a comma separated list ('a,b').
function FlowList(const AValue: string): string;
var
  vItems: TStringList;
  vIndex: Integer;
begin
  Result := Trim(AValue);
  if (Result <> '') and (Result[1] = '[') then
    Result := Copy(Result, 2, Length(Result) - 2);
  vItems := TStringList.Create;
  try
    SplitItems(Result, vItems);
    for vIndex := 0 to vItems.Count - 1 do
      vItems[vIndex] := Unquote(vItems[vIndex]);
    vItems.StrictDelimiter := True;
    vItems.Delimiter := ',';
    Result := vItems.DelimitedText;
  finally
    vItems.Free;
  end;
end;

/// Reads one .dspec.
function LoadSpec(const AFile: string): TSpec;
var
  vLines: TStringList;
  vIndex, vColon, vCount: Integer;
  vLine, vKey, vValue, vSection, vCompilers, vPlatforms, vDepId: string;
  vItem: Boolean;

  procedure FlushTarget;
  var
    vList: TStringList;
    vNumber: Integer;
  begin
    if vCompilers = '' then
      Exit;
    vList := TStringList.Create;
    try
      vList.CommaText := vCompilers;
      for vNumber := 0 to vList.Count - 1 do
        Result.Targets.Add(vList[vNumber] + '=' + vPlatforms);
    finally
      vList.Free;
    end;
    vCompilers := '';
    vPlatforms := '';
  end;

begin
  Result := TSpec.Create;
  Result.FileName := ExtractFileName(AFile);
  vLines := TStringList.Create;
  try
    vLines.Text := ReadRaw(AFile);
    vSection := '';
    vCompilers := '';
    vPlatforms := '';
    vDepId := '';
    for vIndex := 0 to vLines.Count - 1 do
    begin
      vLine := vLines[vIndex];
      if (Trim(vLine) = '') or (Trim(vLine)[1] = '#') then
        Continue;
      vItem := Copy(TrimLeft(vLine), 1, 2) = '- ';
      vLine := Trim(vLine);
      if vItem then
        vLine := Trim(Copy(vLine, 3, MaxInt));
      vColon := Pos(':', vLine);
      if (vColon = 0) or ((vColon < Length(vLine)) and (vLine[vColon + 1] <> ' ')) then
        Continue;
      vKey := Copy(vLine, 1, vColon - 1);
      vValue := Trim(Copy(vLine, vColon + 1, MaxInt));
      if ((vSection = 'authors') or (vSection = 'tags')) and not vItem then
        vSection := 'metadata';
      if (vValue = '') and not vItem then
      begin
        if (vKey = 'metadata') or (vKey = 'variables') or (vKey = 'targetPlatforms') or
          (vKey = 'templates') or (vKey = 'dependencies') or (vKey = 'source') or
          (vKey = 'build') or (vKey = 'design') or (vKey = 'tags') or (vKey = 'authors') then
        begin
          if vSection = 'targetPlatforms' then
            FlushTarget;
          vSection := vKey;
        end;
        Continue;
      end;
      if vSection = 'targetPlatforms' then
      begin
        if vItem then
          FlushTarget;
        if (vKey = 'compiler') or (vKey = 'compilers') then
          vCompilers := FlowList(vValue)
        else if vKey = 'platforms' then
          vPlatforms := FlowList(vValue);
      end
      else if (vSection = 'templates') and vItem and (vKey = 'name') then
        Inc(Result.Templates)
      else if vSection = 'dependencies' then
      begin
        if vKey = 'id' then
        begin
          vDepId := Unquote(vValue);
          Result.Dependencies.Add(vDepId + '=');
        end
        else if (vKey = 'version') and (vDepId <> '') then
          Result.Dependencies.Values[vDepId] := Unquote(vValue);
      end
      else if vSection = 'source' then
      begin
        vCount := Length(Result.Sources);
        if vItem and (vKey = 'src') then
        begin
          SetLength(Result.Sources, vCount + 1);
          Result.Sources[vCount].Src := Slashes(Unquote(vValue));
          Result.Sources[vCount].Dest := '';
          Result.Sources[vCount].Exclude := '';
        end
        else if (vCount > 0) and (vKey = 'dest') then
          Result.Sources[vCount - 1].Dest := Slashes(Unquote(vValue))
        else if (vCount > 0) and (vKey = 'exclude') then
          Result.Sources[vCount - 1].Exclude := FlowList(vValue);
      end
      else if (vSection = 'build') and (vKey = 'project') then
        Result.Build.Add(Slashes(Unquote(vValue)))
      else if (vSection = 'design') and (vKey = 'project') then
        Result.Design.Add(Slashes(Unquote(vValue)))
      else if (vSection = 'variables') and (vKey = 'packageSource') then
        Result.PackageSource := Unquote(vValue)
      else if vSection = 'metadata' then
      begin
        if vKey = 'id' then
          Result.Id := Unquote(vValue)
        else if vKey = 'version' then
          Result.Version := Unquote(vValue)
        else if vKey = 'description' then
          Result.Description := Unquote(vValue)
        else if vKey = 'license' then
          Result.License := Unquote(vValue);
      end;
    end;
    if vSection = 'targetPlatforms' then
      FlushTarget;
  finally
    vLines.Free;
  end;
end;

/// Version folder of a compiler name ('' when the DPM does not know it).
function FolderOf(const ACompiler: string): string;
var
  vIndex: Integer;
begin
  Result := '';
  for vIndex := Low(cCompilers) to High(cCompilers) do
    if SameText(cCompilers[vIndex][0], ACompiler) then
      Exit(cCompilers[vIndex][1]);
end;

/// The master package of a spec project ('pkg/Delphi/$packageSource$/Engine/IndyRAL.dproj').
function ProjectPackage(ASpec: TSpec; const AProject: string): TMasterPackage;
const
  cHead = 'pkg/Delphi/$packageSource$/';
var
  vIndex: Integer;
begin
  Result := nil;
  if (Pos(cHead, AProject) <> 1) or not SameText(ExtractFileExt(AProject), '.dproj') then
  begin
    Problem(ASpec.FileName + ': project ' + AProject + ' is not ' + cHead + '<package>.dproj');
    Exit;
  end;
  vIndex := vPackages.IndexOf(NameOf(ChangeFileExt(AProject, '')));
  if (vIndex < 0) or (TMasterPackage(vPackages.Objects[vIndex]).Rel <>
    ChangeFileExt(Copy(AProject, Length(cHead) + 1, MaxInt), '')) then
  begin
    Problem(ASpec.FileName + ': project ' + AProject + ' is not a package of ' + cMaster);
    Exit;
  end;
  Result := TMasterPackage(vPackages.Objects[vIndex]);
end;

/// Answers the entry of ASpec that packs the repository path APath ('' when none);
/// $packageSource$ is read as the master folder.
function Covered(ASpec: TSpec; const APath: string; out AEntry: Integer): Boolean;
var
  vIndex: Integer;
  vSrc: string;
begin
  Result := False;
  AEntry := -1;
  for vIndex := 0 to High(ASpec.Sources) do
  begin
    vSrc := StringReplace(ASpec.Sources[vIndex].Src, '$packageSource$', cMaster, [rfReplaceAll]);
    if SameText(DirOf(vSrc), DirOf(APath)) and MatchMask(NameOf(APath), NameOf(vSrc)) and
      not ((ASpec.Sources[vIndex].Exclude <> '') and InList(NameOf(APath), ASpec.Sources[vIndex].Exclude)) then
    begin
      AEntry := vIndex;
      Exit(True);
    end;
  end;
end;

/// Reports APath when no source entry of ASpec packs it, or packs it out of its place.
procedure NeedFile(ASpec: TSpec; const APath, AWhy: string);
var
  vEntry: Integer;
  vDest: string;
begin
  if not Covered(ASpec, APath, vEntry) then
    Problem(ASpec.FileName + ': ' + APath + ' (' + AWhy + ') is in no source entry')
  else
  begin
    vDest := StringReplace(ASpec.Sources[vEntry].Dest, '$packageSource$', cMaster, [rfReplaceAll]);
    if not SameText(vDest, DirOf(APath)) then
      Problem(ASpec.FileName + ': ' + ASpec.Sources[vEntry].Src + ' goes to "' +
        ASpec.Sources[vEntry].Dest + '": relative paths need it in the same folder');
  end;
end;

/// Checks the files a unit (or include) pulls in by {$I} and {$R}: each must be packed.
procedure NeedIncludes(ASpec: TSpec; const AUnit: string; ASeen: TStrings);
var
  vText, vUpper, vName, vPath: string;
  vPos, vEnd, vStart: Integer;
begin
  if (ASeen.IndexOf(LowerCase(AUnit)) >= 0) or not FileExists(Native(AUnit)) then
    Exit;
  ASeen.Add(LowerCase(AUnit));
  vText := ReadRaw(Native(AUnit));
  vUpper := UpperCase(vText);
  vPos := Pos('{$', vUpper);
  while vPos > 0 do
  begin
    vEnd := PosEx('}', vUpper, vPos);
    if vEnd = 0 then
      Break;
    vStart := 0;
    if (Copy(vUpper, vPos + 2, 2) = 'I ') then
      vStart := vPos + 4
    else if (Copy(vUpper, vPos + 2, 8) = 'INCLUDE ') then
      vStart := vPos + 10
    else if (Copy(vUpper, vPos + 2, 2) = 'R ') then
      vStart := vPos + 4;
    if vStart > 0 then
    begin
      vName := Unquote(Trim(Copy(vText, vStart, vEnd - vStart)));
      if (vName <> '') and (vName[1] <> '%') and (vName[1] <> '+') and (vName[1] <> '-') and
        not SameText(ExtractFileExt(vName), '.lrs') and not SameText(ExtractFileExt(vName), '.lfm') and
        not SameText(ExtractFileExt(vName), '.res') then
      begin
        if Copy(vName, 1, 2) = '*.' then
          vName := ChangeFileExt(NameOf(AUnit), Copy(vName, 2, MaxInt));
        vPath := JoinPath(DirOf(AUnit), vName);
        if FileExists(Native(vPath)) then
        begin
          NeedFile(ASpec, vPath, 'used by ' + NameOf(AUnit));
          if SameText(ExtractFileExt(vPath), '.inc') then
            NeedIncludes(ASpec, vPath, ASeen);
        end
        else if Copy(vUpper, vPos + 2, 2) <> 'R ' then
          Problem(ASpec.FileName + ': ' + AUnit + ' includes ' + vName + ', which is not in the repository');
      end;
    end;
    vPos := PosEx('{$', vUpper, vEnd);
  end;
end;

/// Every relative folder of the DCC_UnitSearchPath of a .dproj must be packed.
procedure NeedSearchPaths(ASpec: TSpec; APackage: TMasterPackage);
const
  cOpen = '<DCC_UnitSearchPath>';
  cClose = '</DCC_UnitSearchPath>';
var
  vPos, vEnd, vIndex, vEntry: Integer;
  vItems: TStringList;
  vDir: string;
  vFound: Boolean;
begin
  vItems := TStringList.Create;
  try
    vItems.StrictDelimiter := True;
    vItems.Delimiter := ';';
    vPos := Pos(cOpen, APackage.Dproj);
    while vPos > 0 do
    begin
      vEnd := PosEx(cClose, APackage.Dproj, vPos);
      vItems.DelimitedText := Copy(APackage.Dproj, vPos + Length(cOpen), vEnd - vPos - Length(cOpen));
      for vIndex := 0 to vItems.Count - 1 do
      begin
        if (Trim(vItems[vIndex]) = '') or (Pos('$(', vItems[vIndex]) > 0) or
          (Pos(':', vItems[vIndex]) > 0) or (Pos('\\', vItems[vIndex]) = 1) then
          Continue; // empty, a macro, or an absolute path (reported on its own)
        vDir := JoinPath('pkg/Delphi/' + cMaster + '/' + DirOf(APackage.Rel), Trim(vItems[vIndex]));
        vFound := False;
        for vEntry := 0 to High(ASpec.Sources) do
          if SameText(DirOf(StringReplace(ASpec.Sources[vEntry].Src, '$packageSource$', cMaster,
            [rfReplaceAll])), vDir) then
            vFound := True;
        if not vFound then
          Problem(ASpec.FileName + ': ' + APackage.Name + '.dproj searches ' + vDir +
            ', which no source entry packs');
      end;
      vPos := PosEx(cOpen, APackage.Dproj, vEnd);
    end;
  finally
    vItems.Free;
  end;
end;

/// Adds to AClosure the packages APackage requires, directly or through others.
procedure AddClosure(const AName: string; AClosure: TStrings);
var
  vIndex: Integer;
  vList: TStringList;
begin
  if AClosure.IndexOf(AName) >= 0 then
    Exit;
  AClosure.Add(AName);
  vIndex := vPackages.IndexOf(AName);
  if vIndex >= 0 then
  begin
    for vIndex := 0 to TMasterPackage(vPackages.Objects[vIndex]).Requires.Count - 1 do
      AddClosure(TMasterPackage(vPackages.Objects[vPackages.IndexOf(AName)]).Requires[vIndex], AClosure);
    Exit;
  end;
  vList := TStringList.Create;
  try
    for vIndex := Low(cIDEPackages) to High(cIDEPackages) do
      if SameText(Copy(cIDEPackages[vIndex], 1, Pos('=', cIDEPackages[vIndex]) - 1), AName) then
        vList.CommaText := Copy(cIDEPackages[vIndex], Pos('=', cIDEPackages[vIndex]) + 1, MaxInt);
    for vIndex := 0 to vList.Count - 1 do
      AddClosure(vList[vIndex], AClosure);
  finally
    vList.Free;
  end;
end;

/// The IDE packages a unit name belongs to ('' when the check does not know it).
function UnitPackages(const AUnit: string): string;
var
  vUpper: string;
begin
  Result := '';
  vUpper := UpperCase(AUnit);
  if (Length(AUnit) > 2) and (Copy(AUnit, 1, 2) = 'Id') and CharInSet(AUnit[3], ['A'..'Z']) then
    Result := 'IndySystem,IndyCore,IndyProtocols'
  else if Pos('FIREDAC.', vUpper) = 1 then
    Result := 'FireDAC,FireDACCommon,FireDACCommonDriver'
  else if Pos('DATA.BIND.', vUpper) = 1 then
    Result := 'bindengine,bindcomp'
  else if (Pos('DATA.', vUpper) = 1) or (vUpper = 'DB') or (vUpper = 'FMTBCD') then
    Result := 'dbrtl'
  else if (Pos('WEB.', vUpper) = 1) or (vUpper = 'HTTPAPP') or (vUpper = 'WEBREQ') then
    Result := 'inet'
  else if (Pos('VCL.', vUpper) = 1) then
    Result := 'vcl'
  else if (vUpper = 'DESIGNINTF') or (vUpper = 'DESIGNEDITORS') or (vUpper = 'TOOLSAPI') then
    Result := 'designide';
end;

/// Every unit a package's units use from an IDE package must come from its requires closure.
procedure NeedRequires(ASpec: TSpec; APackage: TMasterPackage);
var
  vClosure, vUses, vOwn: TStringList;
  vIndex, vItem, vPos, vPos2: Integer;
  vText, vLower, vClause, vName, vNeed: string;
  vFound: Boolean;
  vNeeds, vReported: TStringList;
begin
  vReported := TStringList.Create;
  vClosure := TStringList.Create;
  vUses := TStringList.Create;
  vOwn := TStringList.Create;
  vNeeds := TStringList.Create;
  try
    vClosure.CaseSensitive := False;
    for vIndex := 0 to APackage.Requires.Count - 1 do
      AddClosure(APackage.Requires[vIndex], vClosure);
    for vIndex := 0 to APackage.Units.Count - 1 do
      vOwn.Add(LowerCase(ChangeFileExt(NameOf(APackage.Units[vIndex]), '')));
    for vIndex := 0 to APackage.Units.Count - 1 do
    begin
      if not FileExists(Native(APackage.Units[vIndex])) then
      begin
        Problem(cMaster + '/' + APackage.Rel + '.dpk: ' + APackage.Units[vIndex] + ' does not exist');
        Continue;
      end;
      vText := StripComments(ReadRaw(Native(APackage.Units[vIndex])));
      vLower := LowerCase(vText);
      vPos := Pos('uses', vLower);
      while vPos > 0 do
      begin
        if ((vPos = 1) or CharInSet(vLower[vPos - 1], [' ', #9, #10, #13, ';'])) and
          CharInSet(vLower[vPos + 4], [' ', #9, #10, #13]) then
        begin
          vClause := Copy(vText, vPos + 4, PosEx(';', vText, vPos) - vPos - 4);
          vUses.Clear;
          SplitItems(DropDirectives(vClause), vUses);
          for vItem := 0 to vUses.Count - 1 do
          begin
            vName := Trim(vUses[vItem]);
            if Pos(' ', vName) > 0 then
              vName := Copy(vName, 1, Pos(' ', vName) - 1);
            if vOwn.IndexOf(LowerCase(vName)) >= 0 then
              Continue;
            vNeed := vUnitOwners.Values[LowerCase(vName)];
            if (vNeed <> '') and (vClosure.IndexOf(vNeed) < 0) then
            begin
              if vReported.IndexOf(vNeed) >= 0 then
                Continue;
              vReported.Add(vNeed);
              Problem(Format('%s: %s uses %s of %s, which %s does not require (it would be linked in)',
                [ASpec.FileName, NameOf(APackage.Units[vIndex]), vName, vNeed, APackage.Name]));
              Continue;
            end;
            vNeed := UnitPackages(vName);
            if vNeed = '' then
              Continue;
            vNeeds.CommaText := vNeed;
            vFound := False;
            for vPos2 := 0 to vNeeds.Count - 1 do
              if vClosure.IndexOf(vNeeds[vPos2]) >= 0 then
                vFound := True;
            if not vFound and (vReported.IndexOf(vNeeds.CommaText) < 0) then
            begin
              vReported.Add(vNeeds.CommaText);
              Problem(Format('%s: %s uses %s, but %s requires none of %s (the DPM ignores DCC_UsePackage: ' +
                'the units would be linked in)', [ASpec.FileName, NameOf(APackage.Units[vIndex]), vName,
                APackage.Name, vNeeds.CommaText]));
            end;
          end;
        end;
        vPos := PosEx('uses', vLower, vPos + 4);
      end;
    end;
  finally
    vNeeds.Free;
    vReported.Free;
    vOwn.Free;
    vUses.Free;
    vClosure.Free;
  end;
end;

/// Tells whether a package name comes with the IDE.
function IsIDEPackage(const AName: string): Boolean;
var
  vIndex: Integer;
begin
  Result := False;
  for vIndex := Low(cIDEPackages) to High(cIDEPackages) do
    if SameText(Copy(cIDEPackages[vIndex], 1, Pos('=', cIDEPackages[vIndex]) - 1), AName) then
      Exit(True);
end;

/// Reason a package stays out of the DPM ('' when it does not).
function OutsideReason(const AName: string): string;
var
  vIndex: Integer;
begin
  Result := '';
  for vIndex := Low(cOutside) to High(cOutside) do
    if SameText(Copy(cOutside[vIndex], 1, Pos('=', cOutside[vIndex]) - 1), AName) then
      Exit(Copy(cOutside[vIndex], Pos('=', cOutside[vIndex]) + 1, MaxInt));
end;

/// Checks the id rules of the DPM.
procedure CheckId(ASpec: TSpec);
var
  vIndex: Integer;
  vFirst: string;
begin
  if ASpec.Id = '' then
  begin
    Problem(ASpec.FileName + ': no metadata id');
    Exit;
  end;
  if not SameText(ASpec.FileName, ASpec.Id + '.dspec') then
    Problem(ASpec.FileName + ': the file is not named after its id ' + ASpec.Id);
  vFirst := Copy(ASpec.Id, 1, Pos('.', ASpec.Id) - 1);
  if (Pos('.', ASpec.Id) = 0) or (Length(vFirst) < 3) or not CharInSet(vFirst[1], ['A'..'Z', 'a'..'z']) or
    (Length(ASpec.Id) > 100) then
    Problem(ASpec.FileName + ': id ' + ASpec.Id + ' breaks the DPM rules (a dot, first segment a letter ' +
      'and 3+ characters, at most 100)');
  for vIndex := 1 to Length(ASpec.Id) do
    if not CharInSet(ASpec.Id[vIndex], ['A'..'Z', 'a'..'z', '0'..'9', '_', '.']) then
      Problem(ASpec.FileName + ': id ' + ASpec.Id + ' has "' + ASpec.Id[vIndex] + '"');
  if (Pos(cPrefix, ASpec.Id) <> 1) then
    Problem(ASpec.FileName + ': id outside ' + cPrefix);
end;

/// The id of the spec that builds a master package ('' when none).
function OwnerOf(const AName: string): string;
var
  vIndex: Integer;
begin
  Result := '';
  vIndex := vPackages.IndexOf(AName);
  if vIndex >= 0 then
    Result := TMasterPackage(vPackages.Objects[vIndex]).Owner;
end;

/// Checks one spec against the master.
procedure CheckSpec(ASpec: TSpec);
var
  vProjects, vNeeded, vSeen, vPlatforms: TStringList;
  vIndex, vItem, vTarget: Integer;
  vPackage: TMasterPackage;
  vName, vFolder, vVersionDir, vSrc: string;
  vMatched: Boolean;
  vRec: TSearchRec;
begin
  CheckId(ASpec);
  if ASpec.Version <> vVersion then
    Problem(ASpec.FileName + ': version ' + ASpec.Version + ', RALVERSION is ' + vVersion);
  if (ASpec.Description = '') or (ASpec.License = '') then
    Problem(ASpec.FileName + ': description and license are required');
  if ASpec.Templates <> 1 then
    Problem(ASpec.FileName + ': one template expected, found ' + IntToStr(ASpec.Templates));
  if ASpec.Targets.Count = 0 then
    Problem(ASpec.FileName + ': no targetPlatforms');
  vProjects := TStringList.Create;
  vNeeded := TStringList.Create;
  vSeen := TStringList.Create;
  vPlatforms := TStringList.Create;
  try
    vProjects.AddStrings(ASpec.Build);
    vProjects.AddStrings(ASpec.Design);
    if (vProjects.Count > 0) and (ASpec.PackageSource <> cPackageSource) then
      Problem(ASpec.FileName + ': variables.packageSource must be ' + cPackageSource);
    // compilers and platforms
    for vTarget := 0 to ASpec.Targets.Count - 1 do
    begin
      vFolder := FolderOf(ASpec.Targets.Names[vTarget]);
      if vFolder = '' then
      begin
        Problem(ASpec.FileName + ': compiler ' + ASpec.Targets.Names[vTarget] + ' unknown to the DPM');
        Continue;
      end;
      vPlatforms.CommaText := ASpec.Targets.ValueFromIndex[vTarget];
      if vPlatforms.Count = 0 then
        Problem(ASpec.FileName + ': ' + ASpec.Targets.Names[vTarget] + ' has no platforms');
      for vItem := 0 to vPlatforms.Count - 1 do
        if not InList(vPlatforms[vItem], cPlatforms) then
          Problem(ASpec.FileName + ': platform ' + vPlatforms[vItem] + ' unknown to the DPM');
      for vItem := 0 to vProjects.Count - 1 do
      begin
        vVersionDir := StringReplace(vProjects[vItem], '$packageSource$', vFolder, [rfReplaceAll]);
        if not FileExists(Native(vVersionDir)) or not FileExists(Native(ChangeFileExt(vVersionDir, '.dpk'))) then
          Problem(Format('%s: declares %s, but %s does not exist (package absent in that version?)',
            [ASpec.FileName, ASpec.Targets.Names[vTarget], vVersionDir]));
      end;
    end;
    // projects
    for vIndex := 0 to vProjects.Count - 1 do
    begin
      vPackage := ProjectPackage(ASpec, vProjects[vIndex]);
      if vPackage = nil then
        Continue;
      if (vPackage.Owner <> '') and (vPackage.Owner <> ASpec.Id) then
        Problem(ASpec.FileName + ': ' + vPackage.Name + ' is also built by ' + vPackage.Owner)
      else
        vPackage.Owner := ASpec.Id;
      if vPackage.DesignOnly and (vIndex < ASpec.Build.Count) then
        Problem(ASpec.FileName + ': ' + vPackage.Name + ' is {$DESIGNONLY}: it goes under design, not build');
      if not vPackage.DesignOnly and (vIndex >= ASpec.Build.Count) then
        Problem(ASpec.FileName + ': ' + vPackage.Name + ' is a runtime package: it goes under build');
      if OutsideReason(vPackage.Name) <> '' then
        Problem(ASpec.FileName + ': ' + vPackage.Name + ' is kept out of the DPM: ' + OutsideReason(vPackage.Name));
      NeedFile(ASpec, 'pkg/Delphi/' + cMaster + '/' + vPackage.Rel + '.dpk', 'package');
      NeedFile(ASpec, 'pkg/Delphi/' + cMaster + '/' + vPackage.Rel + '.dproj', 'project');
      NeedFile(ASpec, 'pkg/Delphi/' + cMaster + '/' + vPackage.Rel + '.res', '{$R *.res}');
      if vPackage.HasDcr then
        NeedFile(ASpec, 'pkg/Delphi/' + cMaster + '/' + vPackage.Rel + '.dcr', 'icons');
      for vItem := 0 to vPackage.Units.Count - 1 do
      begin
        NeedFile(ASpec, vPackage.Units[vItem], 'unit of ' + vPackage.Name);
        NeedIncludes(ASpec, vPackage.Units[vItem], vSeen);
      end;
      NeedSearchPaths(ASpec, vPackage);
      NeedRequires(ASpec, vPackage);
      for vItem := 0 to vPackage.Requires.Count - 1 do
      begin
        vName := vPackage.Requires[vItem];
        if vPackages.IndexOf(vName) >= 0 then
        begin
          if OutsideReason(vName) <> '' then
            Problem(ASpec.FileName + ': ' + vPackage.Name + ' requires ' + vName + ', which is out of the DPM')
          else if vNeeded.IndexOf(vName) < 0 then
            vNeeded.Add(vName);
        end
        else if SameText(Copy(vName, 1, 4), 'Indy') then
        begin
          if vNeeded.IndexOf('Indy') < 0 then
            vNeeded.Add('Indy');
        end
        else if not IsIDEPackage(vName) then
          Problem(ASpec.FileName + ': ' + vPackage.Name + ' requires ' + vName +
            ', neither a RAL package nor an IDE package this tool knows');
      end;
    end;
    // every source entry packs something
    for vIndex := 0 to High(ASpec.Sources) do
    begin
      vSrc := StringReplace(ASpec.Sources[vIndex].Src, '$packageSource$', cMaster, [rfReplaceAll]);
      vMatched := False;
      if FindFirst(Native(vSrc), faAnyFile, vRec) = 0 then
      try
        repeat
          if vRec.Attr and faDirectory = 0 then
            vMatched := True;
        until vMatched or (FindNext(vRec) <> 0);
      finally
        FindClose(vRec);
      end;
      if not vMatched and not SameText(ExtractFileExt(vSrc), '.res') then
        Problem(ASpec.FileName + ': source ' + ASpec.Sources[vIndex].Src + ' matches no file');
    end;
  finally
    vPlatforms.Free;
    vSeen.Free;
    vProjects.Free;
    vNeeded.Free;
  end;
end;

/// Second pass, once every spec has claimed its packages: dependencies.
procedure CheckDependencies(ASpec: TSpec);
var
  vNeeded, vPlatforms, vDepPlatforms: TStringList;
  vIndex, vItem, vTarget, vDepTarget: Integer;
  vPackage: TMasterPackage;
  vOwner, vId, vVersion2: string;
  vDepSpec: TSpec;
begin
  vNeeded := TStringList.Create;
  vPlatforms := TStringList.Create;
  vDepPlatforms := TStringList.Create;
  try
    for vIndex := 0 to vPackages.Count - 1 do
    begin
      vPackage := TMasterPackage(vPackages.Objects[vIndex]);
      if vPackage.Owner <> ASpec.Id then
        Continue;
      for vItem := 0 to vPackage.Requires.Count - 1 do
      begin
        vOwner := OwnerOf(vPackage.Requires[vItem]);
        if (vPackages.IndexOf(vPackage.Requires[vItem]) >= 0) and (vOwner = '') and
          (OutsideReason(vPackage.Requires[vItem]) = '') then
          Problem(ASpec.FileName + ': ' + vPackage.Name + ' requires ' + vPackage.Requires[vItem] +
            ', which no spec builds')
        else if (vOwner <> '') and (vOwner <> ASpec.Id) and (vNeeded.IndexOf(vOwner) < 0) then
          vNeeded.Add(vOwner)
        else if SameText(Copy(vPackage.Requires[vItem], 1, 4), 'Indy') then
        begin
          vNeeded.Add('Indy.System');
          vNeeded.Add('Indy.Core');
          vNeeded.Add('Indy.Protocols');
        end;
      end;
    end;
    for vItem := 0 to vNeeded.Count - 1 do
      if ASpec.Dependencies.IndexOfName(vNeeded[vItem]) < 0 then
        Problem(Format('%s: a package requires what %s builds, but the spec has no such dependency',
          [ASpec.FileName, vNeeded[vItem]]));
    for vIndex := 0 to ASpec.Dependencies.Count - 1 do
    begin
      vId := ASpec.Dependencies.Names[vIndex];
      vVersion2 := ASpec.Dependencies.ValueFromIndex[vIndex];
      if InList(vId, cIndyIds) then
      begin
        if vVersion2 <> 'bundled' then
          Problem(ASpec.FileName + ': ' + vId + ' must be "bundled" (the Indy of the IDE)');
        if (ASpec.Build.Count + ASpec.Design.Count > 0) and (vNeeded.IndexOf(vId) < 0) then
          Problem(ASpec.FileName + ': dependency ' + vId + ' is required by none of its packages');
        Continue;
      end;
      if vVersion2 <> '$version$' then
        Problem(ASpec.FileName + ': dependency ' + vId + ' must be $version$ (RAL ids move together)');
      if vSpecs.IndexOf(vId) < 0 then
      begin
        Problem(ASpec.FileName + ': dependency ' + vId + ' has no spec');
        Continue;
      end;
      if (ASpec.Build.Count + ASpec.Design.Count > 0) and (vNeeded.IndexOf(vId) < 0) then
        Problem(ASpec.FileName + ': dependency ' + vId + ' is required by none of its packages');
      vDepSpec := TSpec(vSpecs.Objects[vSpecs.IndexOf(vId)]);
      for vTarget := 0 to ASpec.Targets.Count - 1 do
      begin
        vDepTarget := vDepSpec.Targets.IndexOfName(ASpec.Targets.Names[vTarget]);
        if vDepTarget < 0 then
        begin
          Problem(Format('%s: declares %s, which its dependency %s does not',
            [ASpec.FileName, ASpec.Targets.Names[vTarget], vId]));
          Continue;
        end;
        vPlatforms.CommaText := ASpec.Targets.ValueFromIndex[vTarget];
        vDepPlatforms.CommaText := vDepSpec.Targets.ValueFromIndex[vDepTarget];
        for vItem := 0 to vPlatforms.Count - 1 do
          if vDepPlatforms.IndexOf(vPlatforms[vItem]) < 0 then
            Problem(Format('%s: declares %s %s, which its dependency %s does not',
              [ASpec.FileName, ASpec.Targets.Names[vTarget], vPlatforms[vItem], vId]));
      end;
    end;
  finally
    vDepPlatforms.Free;
    vPlatforms.Free;
    vNeeded.Free;
  end;
end;

/// RALVERSION of src/core/RALConsts.pas.
function ReadVersion: string;
var
  vText: string;
  vPos: Integer;
begin
  Result := '';
  vText := ReadRaw(Native('src/core/RALConsts.pas'));
  vPos := Pos('RALVERSION = ''', vText);
  if vPos = 0 then
    raise Exception.Create('no RALVERSION in src/core/RALConsts.pas');
  Inc(vPos, Length('RALVERSION = '''));
  Result := Copy(vText, vPos, PosEx('''', vText, vPos) - vPos);
end;

/// Runs a program and waits; answers its exit code (-1 when it does not start).
function Run(const AExe, AParams, ADir: string): Integer;
{$IFNDEF FPC}
var
  vStartup: TStartupInfo;
  vProcess: TProcessInformation;
  vCode: DWORD;
  vLine: string;
{$ENDIF}
begin
  Flush(Output);
  {$IFDEF FPC}
  SetCurrentDir(ADir);
  try
    Result := ExecuteProcess(AExe, AParams);
  except
    Result := -1;
  end;
  {$ELSE}
  FillChar(vStartup, SizeOf(vStartup), 0);
  vStartup.cb := SizeOf(vStartup);
  vLine := '"' + AExe + '" ' + AParams;
  UniqueString(vLine);
  if not CreateProcess(nil, PChar(vLine), nil, nil, False, 0, nil, PChar(ADir), vStartup, vProcess) then
    Exit(-1);
  WaitForSingleObject(vProcess.hProcess, INFINITE);
  GetExitCodeProcess(vProcess.hProcess, vCode);
  CloseHandle(vProcess.hThread);
  CloseHandle(vProcess.hProcess);
  Result := Integer(vCode);
  {$ENDIF}
end;

/// Runs pkgversions -check (the version copies must be what the master makes).
procedure CheckCopies(const AExe: string);
var
  vExe: string;
begin
  vExe := AExe;
  if vExe = '' then
    vExe := ExtractFilePath(ParamStr(0)) + 'pkgversions' + ExtractFileExt(ParamStr(0));
  if not FileExists(vExe) then
  begin
    Problem('pkgversions not found (' + vExe + '): build it next to dpmcheck or use --pkgversions=');
    Exit;
  end;
  WriteLn('--- pkgversions -check');
  if Run(vExe, '-check "--repo=' + ExcludeTrailingPathDelimiter(vRepo) + '"', vRepo) <> 0 then
    Problem('pkgversions -check failed: run pkgversions after changing the master');
end;

/// Names of the entries of a zip file ('/' separators).
procedure ZipNames(const AFile: string; AList: TStrings);
var
  vStream: TFileStream;
  vTail: TBytes;
  vSize, vIndex, vCount, vEntry, vNameLen, vExtraLen, vCommentLen: Integer;
  vOffset: Int64;
  vHead: array[0..45] of Byte;
  vName: string;
  vChar: Integer;
begin
  vStream := TFileStream.Create(AFile, fmOpenRead or fmShareDenyWrite);
  try
    vSize := vStream.Size;
    if vSize > 65557 then
      vSize := 65557;
    SetLength(vTail, vSize);
    vStream.Position := vStream.Size - vSize;
    vStream.ReadBuffer(vTail[0], vSize);
    vIndex := vSize - 22;
    while (vIndex >= 0) and not ((vTail[vIndex] = $50) and (vTail[vIndex + 1] = $4B) and
      (vTail[vIndex + 2] = 5) and (vTail[vIndex + 3] = 6)) do
      Dec(vIndex);
    if vIndex < 0 then
      raise Exception.Create(AFile + ' is not a zip');
    vCount := vTail[vIndex + 10] or (vTail[vIndex + 11] shl 8);
    vOffset := Int64(vTail[vIndex + 16]) or (Int64(vTail[vIndex + 17]) shl 8) or
      (Int64(vTail[vIndex + 18]) shl 16) or (Int64(vTail[vIndex + 19]) shl 24);
    vStream.Position := vOffset;
    for vEntry := 1 to vCount do
    begin
      vStream.ReadBuffer(vHead[0], 46);
      if not ((vHead[0] = $50) and (vHead[1] = $4B) and (vHead[2] = 1) and (vHead[3] = 2)) then
        raise Exception.Create(AFile + ': damaged central directory');
      vNameLen := vHead[28] or (vHead[29] shl 8);
      vExtraLen := vHead[30] or (vHead[31] shl 8);
      vCommentLen := vHead[32] or (vHead[33] shl 8);
      SetLength(vTail, vNameLen);
      if vNameLen > 0 then
        vStream.ReadBuffer(vTail[0], vNameLen);
      SetLength(vName, vNameLen);
      for vChar := 0 to vNameLen - 1 do
        vName[vChar + 1] := Char(vTail[vChar]);
      AList.Add(Slashes(vName));
      vStream.Position := vStream.Position + vExtraLen + vCommentLen;
    end;
  finally
    vStream.Free;
  end;
end;

/// Writes an empty .res where a package of a version folder has none ({$R *.res}).
procedure EnsureRes(ASpec: TSpec);
const
  cEmpty: array[0..31] of Byte = (0, 0, 0, 0, $20, 0, 0, 0, $FF, $FF, 0, 0, $FF, $FF, 0, 0,
    0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
var
  vTarget, vItem: Integer;
  vFile: string;
  vStream: TFileStream;
  vProjects: TStringList;
begin
  vProjects := TStringList.Create;
  try
    vProjects.AddStrings(ASpec.Build);
    vProjects.AddStrings(ASpec.Design);
    for vTarget := 0 to ASpec.Targets.Count - 1 do
      for vItem := 0 to vProjects.Count - 1 do
      begin
        vFile := Native(ChangeFileExt(StringReplace(vProjects[vItem], '$packageSource$',
          FolderOf(ASpec.Targets.Names[vTarget]), [rfReplaceAll]), '.res'));
        if FileExists(vFile) or not FileExists(ChangeFileExt(vFile, '.dpk')) then
          Continue;
        vStream := TFileStream.Create(vFile, fmCreate);
        try
          vStream.WriteBuffer(cEmpty[0], SizeOf(cEmpty));
        finally
          vStream.Free;
        end;
      end;
  finally
    vProjects.Free;
  end;
end;

/// Checks one .dpkg: the files of every project of its compiler folder are in it.
procedure CheckPackage(ASpec: TSpec; const AFile, AFolder: string);
var
  vNames, vProjects: TStringList;
  vIndex, vItem: Integer;
  vPackage: TMasterPackage;
  vPath: string;

  procedure Need(const APath: string);
  var
    vAt: Integer;
    vFound: Boolean;
  begin
    vFound := False;
    for vAt := 0 to vNames.Count - 1 do
      if SameText(vNames[vAt], APath) then
        vFound := True;
    if not vFound then
      Problem(ExtractFileName(AFile) + ': ' + APath + ' is missing');
  end;

begin
  vNames := TStringList.Create;
  vProjects := TStringList.Create;
  try
    ZipNames(AFile, vNames);
    vProjects.AddStrings(ASpec.Build);
    vProjects.AddStrings(ASpec.Design);
    if (vProjects.Count > 0) and (vNames.Count <= 4) then
      Problem(ExtractFileName(AFile) + ': empty (' + IntToStr(vNames.Count) + ' entries)');
    for vIndex := 0 to vProjects.Count - 1 do
    begin
      vPackage := ProjectPackage(ASpec, vProjects[vIndex]);
      if vPackage = nil then
        Continue;
      vPath := 'pkg/Delphi/' + AFolder + '/' + vPackage.Rel;
      Need(vPath + '.dpk');
      Need(vPath + '.dproj');
      for vItem := 0 to vPackage.Units.Count - 1 do
        Need(vPackage.Units[vItem]);
    end;
  finally
    vProjects.Free;
    vNames.Free;
  end;
end;

/// Packs every spec with dpm into a temporary folder, checks each .dpkg and copies it to AFeed.
procedure Pack(const AFeed, ADpm: string);
var
  vTemp, vName, vCompiler, vFolder: string;
  vIndex, vCount, vCode: Integer;
  vSpec: TSpec;
  vRec: TSearchRec;
  vParts: TStringList;
  vTotal: Integer;
begin
  // dpm 0.9.313 cannot write a .dpkg on a mapped disk (System Error 31): pack into the
  // temporary folder and copy.
  vTemp := IncludeTrailingPathDelimiter(GetEnvironmentVariable('TEMP'));
  {$IFDEF FPC}
  if vTemp = PathDelim then
    vTemp := IncludeTrailingPathDelimiter(GetTempDir);
  {$ENDIF}
  vTemp := vTemp + 'dpmcheck-pack' + PathDelim;
  ForceDirectories(vTemp);
  ForceDirectories(AFeed);
  vParts := TStringList.Create;
  try
    vParts.StrictDelimiter := True;
    vParts.Delimiter := '-';
    vTotal := 0;
    for vIndex := 0 to vSpecs.Count - 1 do
    begin
      vSpec := TSpec(vSpecs.Objects[vIndex]);
      if FindFirst(vTemp + '*.dpkg', faAnyFile, vRec) = 0 then
      try
        repeat
          DeleteFile(vTemp + vRec.Name);
        until FindNext(vRec) <> 0;
      finally
        FindClose(vRec);
      end;
      EnsureRes(vSpec);
      vCode := Run(ADpm, Format('pack "%spkg%sDPM%s%s" -version=%s "-b=%s" "-o=%s"',
        [vRepo, PathDelim, PathDelim, vSpec.FileName, vVersion, ExcludeTrailingPathDelimiter(vRepo),
         ExcludeTrailingPathDelimiter(vTemp)]), vRepo);
      if vCode <> 0 then
      begin
        Problem(vSpec.FileName + ': dpm pack exit code ' + IntToStr(vCode));
        Continue;
      end;
      vCount := 0;
      if FindFirst(vTemp + '*.dpkg', faAnyFile, vRec) = 0 then
      try
        repeat
          vName := ChangeFileExt(vRec.Name, '');
          vParts.DelimitedText := vName;
          if (vParts.Count < 4) or not SameText(vParts[0], vSpec.Id) then
          begin
            Problem(vRec.Name + ': not a package of ' + vSpec.Id);
            Continue;
          end;
          vCompiler := LowerCase(vParts[1]);
          if Pos('delphi', vCompiler) = 1 then
            vCompiler := Copy(vCompiler, 7, MaxInt);
          vFolder := FolderOf(vCompiler);
          if vFolder = '' then
            Problem(vRec.Name + ': compiler ' + vParts[1] + ' unknown')
          else
            CheckPackage(vSpec, vTemp + vRec.Name, vFolder);
          CopyRaw(vTemp + vRec.Name, IncludeTrailingPathDelimiter(AFeed) + vRec.Name);
          Inc(vCount);
        until FindNext(vRec) <> 0;
      finally
        FindClose(vRec);
      end;
      if vCount <> vSpec.Targets.Count then
        Problem(Format('%s: %d .dpkg for %d compilers', [vSpec.FileName, vCount, vSpec.Targets.Count]));
      Inc(vTotal, vCount);
    end;
    WriteLn(Format('pack: %d .dpkg in %s', [vTotal, AFeed]));
  finally
    vParts.Free;
  end;
end;

/// Prints how to call the program.
procedure ShowUsage;
begin
  WriteLn('usage: dpmcheck [--repo=<RAL root>] [--pkgversions=<exe>] [-pack=<feed> [--dpm=<dpm.exe>]]');
  WriteLn('  Checks pkg/DPM/*.dspec against the master pkg/Delphi/' + cMaster + ' and runs');
  WriteLn('  pkgversions -check (looked for next to dpmcheck). Exits 1 on any problem.');
  WriteLn('  -pack=<feed> also runs "dpm pack" for every spec (version = RALVERSION), checks');
  WriteLn('  every .dpkg and copies it to <feed>. --dpm defaults to dpm on the PATH.');
end;

var
  vArg, vFeed, vDpm, vPkgVersions, vSpecDir: string;
  vIndex: Integer;
  vRec: TSearchRec;
  vSpec: TSpec;
  vPackage: TMasterPackage;
  vOutside: Integer;

begin
  vPackages := TStringList.Create;
  vSpecs := TStringList.Create;
  vUnitOwners := TStringList.Create;
  try
    try
      vRepo := GetCurrentDir;
      vFeed := '';
      vDpm := 'dpm';
      vPkgVersions := '';
      for vIndex := 1 to ParamCount do
      begin
        vArg := ParamStr(vIndex);
        if Pos('--repo=', vArg) = 1 then
          vRepo := ExpandFileName(Copy(vArg, 8, MaxInt))
        else if Pos('-pack=', vArg) = 1 then
          vFeed := ExpandFileName(Copy(vArg, 7, MaxInt))
        else if Pos('--pack=', vArg) = 1 then
          vFeed := ExpandFileName(Copy(vArg, 8, MaxInt))
        else if Pos('--dpm=', vArg) = 1 then
          vDpm := Copy(vArg, 7, MaxInt)
        else if Pos('--pkgversions=', vArg) = 1 then
          vPkgVersions := ExpandFileName(Copy(vArg, 15, MaxInt))
        else
        begin
          ShowUsage;
          ExitCode := 2;
          Exit;
        end;
      end;
      vRepo := IncludeTrailingPathDelimiter(vRepo);
      if not DirectoryExists(vRepo + 'pkg' + PathDelim + 'Delphi' + PathDelim + cMaster) then
        raise Exception.Create('no pkg/Delphi/' + cMaster + ' in ' + vRepo + '; use --repo=');
      vVersion := ReadVersion;
      vPackages.Sorted := True;
      vPackages.CaseSensitive := False;
      LoadPackages(vRepo + 'pkg' + PathDelim + 'Delphi' + PathDelim + cMaster + PathDelim, '');
      vSpecDir := vRepo + 'pkg' + PathDelim + 'DPM' + PathDelim;
      if FindFirst(vSpecDir + '*.dspec', faAnyFile, vRec) = 0 then
      try
        repeat
          vSpec := LoadSpec(vSpecDir + vRec.Name);
          if vSpecs.IndexOf(vSpec.Id) >= 0 then
            Problem(vRec.Name + ': id ' + vSpec.Id + ' repeated');
          vSpecs.AddObject(vSpec.Id, vSpec);
        until FindNext(vRec) <> 0;
      finally
        FindClose(vRec);
      end;
      vSpecs.Sort;
      for vIndex := 0 to vSpecs.Count - 1 do
        CheckSpec(TSpec(vSpecs.Objects[vIndex]));
      for vIndex := 0 to vSpecs.Count - 1 do
        CheckDependencies(TSpec(vSpecs.Objects[vIndex]));
      vOutside := 0;
      for vIndex := 0 to vPackages.Count - 1 do
      begin
        vPackage := TMasterPackage(vPackages.Objects[vIndex]);
        if vPackage.Owner <> '' then
          Continue;
        if OutsideReason(vPackage.Name) = '' then
          Problem(vPackage.Name + ': package without a spec in pkg/DPM (or a reason in dpmcheck''s cOutside)')
        else
          Inc(vOutside);
      end;
      for vIndex := Low(cOutside) to High(cOutside) do
        if vPackages.IndexOf(Copy(cOutside[vIndex], 1, Pos('=', cOutside[vIndex]) - 1)) < 0 then
          Problem('cOutside names ' + Copy(cOutside[vIndex], 1, Pos('=', cOutside[vIndex]) - 1) +
            ', which is not in the master');
      CheckCopies(vPkgVersions);
      if (vFeed <> '') and (vProblems = 0) then
        Pack(vFeed, vDpm)
      else if vFeed <> '' then
        WriteLn('pack skipped: fix the problems first');
      if vProblems > 0 then
      begin
        WriteLn(Format('%d problem(s)', [vProblems]));
        ExitCode := 1;
      end
      else
        WriteLn(Format('OK: %d spec(s), %d package(s), %d kept out of the DPM, RALVERSION %s',
          [vSpecs.Count, vPackages.Count, vOutside, vVersion]));
    except
      on E: Exception do
      begin
        WriteLn('dpmcheck: ', E.Message);
        ExitCode := 2;
      end;
    end;
  finally
    for vIndex := 0 to vSpecs.Count - 1 do
      vSpecs.Objects[vIndex].Free;
    for vIndex := 0 to vPackages.Count - 1 do
      vPackages.Objects[vIndex].Free;
    vUnitOwners.Free;
    vSpecs.Free;
    vPackages.Free;
  end;
end.
