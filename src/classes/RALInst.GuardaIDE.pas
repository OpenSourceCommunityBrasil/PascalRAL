/// Files that leave the IDE folder and can come back (F23). Replacing something
/// the IDE brings (the Indy) deletes nothing: the old files are moved to
/// <IDE>\RALInstaller-guardado\<name>, with the path they had below it, and the
/// uninstall moves them back. The same volume makes each move a rename.
/// guardados.json lists them, and it is written BEFORE the first move, as
/// em-andamento.json: a run that fell in the middle leaves that name behind and
/// the next one puts everything back (RecuperarGuardas). Confirmar gives it the
/// final name.
unit RALInst.GuardaIDE;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils,
  RALInst.Processo;

type
  /// The files one run takes out of an IDE folder.
  TGuardaIDE = class
  private
    FErro: string;
    FLog: TLogLinha;
    FNome: string;
    FPasta: string;
    FRaizIDE: string;
  public
    constructor Create(const ARaizIDE, ANome: string);
    /// The run worked: what was moved stays out until the uninstall
    function Confirmar: boolean;
    /// Moves the files (relative to the IDE folder) out of it; on the first
    /// failure everything goes back and it returns False (Erro says why)
    function Guardar(AArquivos: TStrings): boolean;
    /// Puts back what Guardar moved
    function Restaurar: boolean;

    /// Why Guardar failed
    property Erro: string read FErro;
    property Log: TLogLinha read FLog write FLog;
    /// Where the files are ('' before Guardar)
    property Pasta: string read FPasta;
  end;

const
  /// The folder, inside the IDE's, of what the installer took out of it
  PastaGuardados = 'RALInstaller-guardado';

/// The files of a folder that match one of the masks ('Id*.dcu'; relative to
/// ARaiz, '/' accepted) and whose name without extension is not in AMenos; they
/// enter ALista relative to ARaiz, without repeating
procedure ListarArquivosDaIDE(const ARaiz, AMascara: string; AMenos, ALista: TStrings);
/// Can the installer write in the folders of these files (relative to ARaiz)?
/// False = the first folder that refused comes in APasta
function PodeMexer(const ARaiz: string; AArquivos: TStrings; out APasta: string): boolean;
/// The backups inside an IDE folder; AEmAndamento: those of a run that did not
/// finish, else the confirmed ones
procedure ListarGuardas(const ARaizIDE: string; AEmAndamento: boolean; ALista: TStrings);
/// Puts back what a run that fell in the middle had taken out of the IDE
function RecuperarGuardas(const ARaizIDE: string; ALog: TLogLinha): boolean;
/// Moves the files of a backup back to the IDE. A file that exists again in the
/// IDE (repaired by its installer) stays, and the backup copy with it
function RestaurarGuarda(const APasta: string; ALog: TLogLinha): boolean;
/// Can RestaurarGuarda write in the IDE folder?
function PodeRestaurar(const APasta: string; out ARecusou: string): boolean;

implementation

uses
  fpjson, jsonparser,
  RALInst.Mensagens, RALInst.Promocao;

const
  ArquivoLista = 'guardados.json';
  ArquivoEmAndamento = 'em-andamento.json';

procedure Logar(ALog: TLogLinha; const ALinha: string);
begin
  if Assigned(ALog) then
    ALog(ALinha);
end;

// <IDE>\RALInstaller-guardado\<nome> -> <IDE>\
function RaizDaGuarda(const APasta: string): string;
begin
  Result := IncludeTrailingPathDelimiter(ExtractFileDir(ExtractFileDir(
              ExcludeTrailingPathDelimiter(APasta))));
end;

function LerLista(const APasta: string; ALista: TStrings): boolean;
var
  vTexto: TStringList;
  vDados: TJSONData;
  vItens: TJSONArray;
  vInt: integer;
  vNome: string;
begin
  Result := False;
  ALista.Clear;
  vNome := IncludeTrailingPathDelimiter(APasta) + ArquivoLista;
  if not FileExists(vNome) then
    vNome := IncludeTrailingPathDelimiter(APasta) + ArquivoEmAndamento;
  if not FileExists(vNome) then
    Exit;
  vTexto := TStringList.Create;
  vDados := nil;
  try
    try
      vTexto.LoadFromFile(vNome);
      vDados := GetJSON(vTexto.Text);
      if not (vDados is TJSONObject) then
        Exit;
      vItens := TJSONObject(vDados).Get('arquivos', TJSONArray(nil));
      if vItens = nil then
        Exit;
      for vInt := 0 to Pred(vItens.Count) do
        // so caminhos de dentro da pasta da IDE
        if (Pos('..', vItens.Items[vInt].AsString) = 0) and
           (Pos(':', vItens.Items[vInt].AsString) = 0) and
           (Copy(vItens.Items[vInt].AsString, 1, 1) <> '/') then
          ALista.Add(SetDirSeparators(vItens.Items[vInt].AsString));
      Result := True;
    except
      on E: Exception do
        Result := False;
    end;
  finally
    vDados.Free;
    vTexto.Free;
  end;
end;

function GravarLista(const APasta: string; AArquivos: TStrings): boolean;
var
  vRaiz: TJSONObject;
  vItens: TJSONArray;
  vTexto: TStringList;
  vArquivo: string;
begin
  Result := False;
  vRaiz := TJSONObject.Create;
  vTexto := TStringList.Create;
  try
    try
      vRaiz.Add('instalador', 'RALInstaller');
      vRaiz.Add('data', FormatDateTime('yyyy"-"mm"-"dd"T"hh":"nn":"ss', Now));
      vItens := TJSONArray.Create;
      for vArquivo in AArquivos do
        vItens.Add(StringReplace(vArquivo, '\', '/', [rfReplaceAll]));
      vRaiz.Add('arquivos', vItens);
      vTexto.Text := vRaiz.FormatJSON;
      if ForceDirectories(APasta) then
      begin
        vTexto.SaveToFile(IncludeTrailingPathDelimiter(APasta) + ArquivoEmAndamento);
        Result := True;
      end;
    except
      on E: Exception do
        Result := False;
    end;
  finally
    vTexto.Free;
    vRaiz.Free;
  end;
end;

// as pastas que ficaram vazias, de dentro para fora; nada com arquivo sai
procedure ApagarVazias(const APasta: string);
var
  vBusca: TSearchRec;
  vPasta: string;
begin
  vPasta := IncludeTrailingPathDelimiter(APasta);
  if FindFirst(vPasta + AllFilesMask, faAnyFile, vBusca) = 0 then
  try
    repeat
      if ((vBusca.Attr and faDirectory) <> 0) and (vBusca.Name <> '.') and
         (vBusca.Name <> '..') then
        ApagarVazias(vPasta + vBusca.Name);
    until FindNext(vBusca) <> 0;
  finally
    SysUtils.FindClose(vBusca);
  end;
  RemoveDir(ExcludeTrailingPathDelimiter(vPasta));
end;

function MesmoArquivo(const A, B: string): boolean;
var
  vA, vB: TSearchRec;
begin
  Result := False;
  if FindFirst(A, faAnyFile, vA) <> 0 then
    Exit;
  SysUtils.FindClose(vA);
  if FindFirst(B, faAnyFile, vB) <> 0 then
    Exit;
  SysUtils.FindClose(vB);
  Result := (vA.Size = vB.Size) and (vA.TimeStamp = vB.TimeStamp);
end;

// '*' no nome, sem diferenciar maiusculas (o Masks e do LazUtils, que a linha
// de comando nao usa)
function CasaMascara(const ANome, AMascara: string): boolean;
var
  vPos: integer;
begin
  if AMascara = '' then
    Exit(ANome = '');
  if AMascara[1] <> '*' then
    Exit((ANome <> '') and SameText(ANome[1], AMascara[1]) and
         CasaMascara(Copy(ANome, 2, MaxInt), Copy(AMascara, 2, MaxInt)));
  Result := False;
  for vPos := 1 to Length(ANome) + 1 do
    if CasaMascara(Copy(ANome, vPos, MaxInt), Copy(AMascara, 2, MaxInt)) then
      Exit(True);
end;

procedure ListarArquivosDaIDE(const ARaiz, AMascara: string; AMenos, ALista: TStrings);
var
  vBusca: TSearchRec;
  vPasta, vMascara: string;
begin
  vMascara := SetDirSeparators(AMascara);
  vPasta := ExtractFilePath(vMascara);
  vMascara := ExtractFileName(vMascara);
  // o * do Windows casa tambem o nome curto (8.3): a mascara e conferida de novo
  if FindFirst(IncludeTrailingPathDelimiter(ARaiz) + vPasta + AllFilesMask,
               faAnyFile, vBusca) = 0 then
  try
    repeat
      if ((vBusca.Attr and faDirectory) <> 0) or
         not CasaMascara(vBusca.Name, vMascara) then
        Continue;
      if (AMenos <> nil) and
         (AMenos.IndexOf(ChangeFileExt(vBusca.Name, '')) >= 0) then
        Continue;
      if ALista.IndexOf(vPasta + vBusca.Name) < 0 then
        ALista.Add(vPasta + vBusca.Name);
    until FindNext(vBusca) <> 0;
  finally
    SysUtils.FindClose(vBusca);
  end;
end;

function PastaGravavel(const APasta: string): boolean;
var
  vTeste: string;
  vArquivo: THandle;
begin
  vTeste := IncludeTrailingPathDelimiter(APasta) + '~ral' + IntToStr(GetProcessID) + '.tmp';
  vArquivo := FileCreate(vTeste);
  Result := vArquivo <> THandle(-1);
  if Result then
  begin
    FileClose(vArquivo);
    SysUtils.DeleteFile(vTeste);
  end;
end;

function PodeMexer(const ARaiz: string; AArquivos: TStrings; out APasta: string): boolean;
var
  vPastas: TStringList;
  vNome, vPasta: string;
begin
  APasta := '';
  vPastas := TStringList.Create;
  try
    vPastas.Sorted := True;
    vPastas.Duplicates := dupIgnore;
    // a raiz tambem: e nela que a pasta dos guardados nasce
    vPastas.Add(IncludeTrailingPathDelimiter(ARaiz));
    for vNome in AArquivos do
      vPastas.Add(IncludeTrailingPathDelimiter(ARaiz) + ExtractFilePath(vNome));
    for vPasta in vPastas do
      if DirectoryExists(vPasta) and not PastaGravavel(vPasta) then
      begin
        APasta := ExcludeTrailingPathDelimiter(vPasta);
        Break;
      end;
  finally
    vPastas.Free;
  end;
  Result := APasta = '';
end;

procedure ListarGuardas(const ARaizIDE: string; AEmAndamento: boolean; ALista: TStrings);
var
  vBusca: TSearchRec;
  vRaiz: string;
begin
  ALista.Clear;
  vRaiz := IncludeTrailingPathDelimiter(ARaizIDE) + PastaGuardados + PathDelim;
  if FindFirst(vRaiz + AllFilesMask, faDirectory, vBusca) = 0 then
  try
    repeat
      if ((vBusca.Attr and faDirectory) = 0) or (vBusca.Name = '.') or
         (vBusca.Name = '..') then
        Continue;
      if (AEmAndamento and FileExists(vRaiz + vBusca.Name + PathDelim + ArquivoEmAndamento)) or
         (not AEmAndamento and FileExists(vRaiz + vBusca.Name + PathDelim + ArquivoLista)) then
        ALista.Add(vRaiz + vBusca.Name);
    until FindNext(vBusca) <> 0;
  finally
    SysUtils.FindClose(vBusca);
  end;
end;

function RecuperarGuardas(const ARaizIDE: string; ALog: TLogLinha): boolean;
var
  vPastas: TStringList;
  vPasta: string;
begin
  Result := True;
  vPastas := TStringList.Create;
  try
    ListarGuardas(ARaizIDE, True, vPastas);
    for vPasta in vPastas do
    begin
      Logar(ALog, Format(cmGuardaRecuperando, [vPasta]));
      if not RestaurarGuarda(vPasta, ALog) then
        Result := False;
    end;
  finally
    vPastas.Free;
  end;
end;

function PodeRestaurar(const APasta: string; out ARecusou: string): boolean;
var
  vArquivos: TStringList;
begin
  ARecusou := '';
  vArquivos := TStringList.Create;
  try
    Result := not LerLista(APasta, vArquivos) or
              PodeMexer(RaizDaGuarda(APasta), vArquivos, ARecusou);
  finally
    vArquivos.Free;
  end;
end;

function RestaurarGuarda(const APasta: string; ALog: TLogLinha): boolean;
var
  vArquivos: TStringList;
  vPasta, vRaiz, vArquivo: string;
  vInt, vVoltaram, vFicaram: integer;
begin
  vPasta := IncludeTrailingPathDelimiter(APasta);
  vRaiz := RaizDaGuarda(APasta);
  // ja voltou (ou a IDE foi desinstalada com a pasta)
  if not DirectoryExists(vPasta) then
    Exit(True);
  Result := True;
  vVoltaram := 0;
  vFicaram := 0;
  vArquivos := TStringList.Create;
  try
    if not LerLista(vPasta, vArquivos) then
    begin
      Logar(ALog, Format(emGuardaLista, [ExcludeTrailingPathDelimiter(vPasta)]));
      Exit(False);
    end;
    for vInt := 0 to Pred(vArquivos.Count) do
    begin
      vArquivo := vArquivos[vInt];
      if not FileExists(vPasta + vArquivo) then
        Continue;
      if FileExists(vRaiz + vArquivo) then
      begin
        if MesmoArquivo(vPasta + vArquivo, vRaiz + vArquivo) then
          SysUtils.DeleteFile(vPasta + vArquivo)
        else
        begin
          Logar(ALog, Format(cmGuardaJaExiste, [vRaiz + vArquivo]));
          Inc(vFicaram);
        end;
        Continue;
      end;
      if MoverArquivo(vPasta + vArquivo, vRaiz + vArquivo) then
        Inc(vVoltaram)
      else
      begin
        Logar(ALog, Format(emGuardaVoltar, [vRaiz + vArquivo]));
        Result := False;
      end;
    end;
  finally
    vArquivos.Free;
  end;
  Logar(ALog, Format(cmGuardaVoltou, [vVoltaram, vRaiz]));
  // com algo por voltar, a lista fica: da para tentar de novo
  if Result and (vFicaram = 0) then
  begin
    SysUtils.DeleteFile(vPasta + ArquivoLista);
    SysUtils.DeleteFile(vPasta + ArquivoEmAndamento);
  end
  else if Result and FileExists(vPasta + ArquivoEmAndamento) then
    RenameFile(vPasta + ArquivoEmAndamento, vPasta + ArquivoLista);
  ApagarVazias(vPasta);
  RemoveDir(vRaiz + PastaGuardados);
end;

{ TGuardaIDE }

constructor TGuardaIDE.Create(const ARaizIDE, ANome: string);
begin
  inherited Create;
  FRaizIDE := IncludeTrailingPathDelimiter(ARaizIDE);
  FNome := ANome;
end;

function TGuardaIDE.Guardar(AArquivos: TStrings): boolean;
var
  vPasta, vArquivo: string;
  vInt: integer;
begin
  Result := False;
  FErro := '';
  if AArquivos.Count = 0 then
    Exit(True);

  // uma guarda de antes (a IDE foi reparada depois dela) continua valendo
  vPasta := FRaizIDE + PastaGuardados + PathDelim + FNome;
  vInt := 1;
  while DirectoryExists(vPasta) do
  begin
    Inc(vInt);
    vPasta := FRaizIDE + PastaGuardados + PathDelim + FNome + '_' + IntToStr(vInt);
  end;
  if not GravarLista(vPasta, AArquivos) then
  begin
    FErro := Format(emGuardaCriar, [vPasta]);
    ApagarVazias(vPasta);
    RemoveDir(FRaizIDE + PastaGuardados);
    Exit;
  end;
  FPasta := vPasta;
  vPasta := IncludeTrailingPathDelimiter(vPasta);
  for vArquivo in AArquivos do
    if not MoverArquivo(FRaizIDE + vArquivo, vPasta + vArquivo) or
       FileExists(FRaizIDE + vArquivo) then
    begin
      FErro := Format(emGuardaTirar, [FRaizIDE + vArquivo]);
      Break;
    end;
  if FErro <> '' then
  begin
    if Assigned(FLog) then
      FLog(cmPrefixoErro + FErro);
    Restaurar;
    Exit;
  end;
  if Assigned(FLog) then
    FLog(Format(cmGuardaTirou, [AArquivos.Count, FPasta]));
  Result := True;
end;

function TGuardaIDE.Restaurar: boolean;
begin
  Result := True;
  if FPasta = '' then
    Exit;
  Result := RestaurarGuarda(FPasta, FLog);
  if Result then
    FPasta := '';
end;

function TGuardaIDE.Confirmar: boolean;
begin
  Result := (FPasta = '') or
            RenameFile(IncludeTrailingPathDelimiter(FPasta) + ArquivoEmAndamento,
                       IncludeTrailingPathDelimiter(FPasta) + ArquivoLista);
end;

end.
