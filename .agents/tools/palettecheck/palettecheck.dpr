{ Checks the component palette: every class that a RegisterComponents call of src/ puts
  in a tab must be in palette.txt (next to this program) under that same tab constant,
  every class of palette.txt must be registered, and no RegisterComponents may take a
  literal tab name (the names are the cRALTab* constants of RALConsts). Prints one line
  per problem; the exit code is 1 when there is any.
  Usage: palettecheck [--repo=<repository root>] }
program palettecheck;

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}
{$APPTYPE CONSOLE}

uses
  Classes, SysUtils;

var
  GMap: TStringList;
  GSeen: TStringList;
  GErrors: Integer;

procedure Problem(const AText: string);
begin
  WriteLn(AText);
  Inc(GErrors);
end;

function ReadAll(const AFile: string): string;
var
  vList: TStringList;
begin
  vList := TStringList.Create;
  try
    vList.LoadFromFile(AFile);
    Result := vList.Text;
  finally
    vList.Free;
  end;
end;

{ Checks the RegisterComponents calls of one unit. }
procedure CheckUnit(const AFile, ARoot: string);
const
  cCall = 'RegisterComponents(';
var
  vText, vTab, vList, vClass, vWant, vShort: string;
  vPos, vEnd, vOpen, vClose: Integer;
  vItems: TStringList;
  i: Integer;
begin
  vText := ReadAll(AFile);
  vShort := Copy(AFile, Length(ARoot) + 2, MaxInt);
  vPos := Pos(cCall, vText);
  while vPos > 0 do
  begin
    vOpen := vPos + Length(cCall);
    vEnd := Pos(';', Copy(vText, vOpen, MaxInt));
    vList := Copy(vText, vOpen, vEnd);
    vClose := Pos(',', vList);
    vTab := Trim(Copy(vList, 1, vClose - 1));
    vList := Copy(vList, vClose + 1, MaxInt);
    if (vTab <> '') and (vTab[1] = '''') then
      Problem(vShort + ': literal tab name ' + vTab + ' (use a cRALTab constant)');
    vOpen := Pos('[', vList);
    vClose := Pos(']', vList);
    vItems := TStringList.Create;
    try
      vItems.CommaText := StringReplace(Copy(vList, vOpen + 1, vClose - vOpen - 1),
        #13#10, ' ', [rfReplaceAll]);
      for i := 0 to vItems.Count - 1 do
      begin
        vClass := Trim(vItems[i]);
        if vClass = '' then
          Continue;
        GSeen.Add(vClass);
        vWant := GMap.Values[vClass];
        if vWant = '' then
          Problem(vShort + ': ' + vClass + ' is not in palette.txt')
        else if not SameText(vWant, vTab) then
          Problem(vShort + ': ' + vClass + ' is in ' + vTab + ', palette.txt says ' + vWant);
      end;
    finally
      vItems.Free;
    end;
    vText := Copy(vText, vPos + Length(cCall), MaxInt);
    vPos := Pos(cCall, vText);
  end;
end;

procedure Walk(const ADir, ARoot: string);
var
  vRec: TSearchRec;
begin
  if FindFirst(ADir + PathDelim + '*', faAnyFile, vRec) = 0 then
  try
    repeat
      if (vRec.Name = '.') or (vRec.Name = '..') or (vRec.Name = '__history') then
        Continue;
      if (vRec.Attr and faDirectory) <> 0 then
        Walk(ADir + PathDelim + vRec.Name, ARoot)
      else if SameText(ExtractFileExt(vRec.Name), '.pas') then
        if Pos('RegisterComponents(', ReadAll(ADir + PathDelim + vRec.Name)) > 0 then
          CheckUnit(ADir + PathDelim + vRec.Name, ARoot);
    until FindNext(vRec) <> 0;
  finally
    FindClose(vRec);
  end;
end;

var
  vRoot, vMapFile, vArg: string;
  i: Integer;
begin
  vRoot := GetCurrentDir;
  for i := 1 to ParamCount do
  begin
    vArg := ParamStr(i);
    if Copy(vArg, 1, 7) = '--repo=' then
      vRoot := ExpandFileName(Copy(vArg, 8, MaxInt));
  end;
  vMapFile := ExtractFilePath(ParamStr(0)) + 'palette.txt';
  if not FileExists(vMapFile) then
    vMapFile := vRoot + PathDelim + '.agents' + PathDelim + 'tools' + PathDelim +
      'palettecheck' + PathDelim + 'palette.txt';
  GMap := TStringList.Create;
  GSeen := TStringList.Create;
  try
    GSeen.Sorted := True;
    GSeen.Duplicates := dupIgnore;
    GMap.LoadFromFile(vMapFile);
    for i := GMap.Count - 1 downto 0 do
      if (Trim(GMap[i]) = '') or (Copy(Trim(GMap[i]), 1, 1) = '#') then
        GMap.Delete(i);
    Walk(vRoot + PathDelim + 'src', vRoot);
    for i := 0 to GMap.Count - 1 do
      if GSeen.IndexOf(GMap.Names[i]) < 0 then
        Problem('palette.txt: ' + GMap.Names[i] + ' is not registered by any RegisterComponents');
    if GErrors = 0 then
      WriteLn('palettecheck: ' + IntToStr(GMap.Count) + ' components, every one in its tab')
    else
      WriteLn('palettecheck: ' + IntToStr(GErrors) + ' problem(s)');
  finally
    GSeen.Free;
    GMap.Free;
  end;
  if GErrors > 0 then
    Halt(1);
end.
