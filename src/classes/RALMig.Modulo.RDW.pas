/// The REST DataWare module of the migrator (PLANO_MIGRADOR_RDW.md). Here: the
/// fingerprint that tells the three origins apart (R1), taken from the units,
/// the component classes of the forms and the package names of each source
/// (RDW 1.4.3 on GitHub, the 2.x of SourceForge, a project already converted by
/// RESTDW2RAL). The lists carry only names: nothing of the framework's code.
/// RDW has no semantic versioning, so a "version" here is a generation:
///   rdw-1.4   TRESTServicePooler, TDWServerEvents, uRESTDWBase...
///   rdw-2.1   TRESTDWIdServicePooler, TRESTDWServerEvents, uRESTDWBasic...
///   restdw2ral  RALRESTDWCompat, TRALRESTDW* (RDW-style names on the RAL engine)
unit RALMig.Modulo.RDW;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils,
  RALMig.Tipos, RALMig.Modulos;

const
  ModuloRDW = 'rdw';
  OrigemRDW14 = 'rdw-1.4';
  OrigemRDW21 = 'rdw-2.1';
  OrigemRESTDW2RAL = 'restdw2ral';

type
  { TModuloRDW }

  TModuloRDW = class(TModuloMigracao)
  private
    procedure Unit_(ADet: TDeteccaoFramework; const AArq, ANome: string);
    procedure Classe(ADet: TDeteccaoFramework; const AArq, ANome: string);
    procedure Pacote(ADet: TDeteccaoFramework; const AArq, ANome: string);
    procedure LerUnits(ADet: TDeteccaoFramework; AArq: TArquivoMigrado);
    procedure LerPacotes(ADet: TDeteccaoFramework; AArq: TArquivoMigrado);
    procedure LerFormulario(ADet: TDeteccaoFramework; AArq: TArquivoMigrado);
  public
    function Id: string; override;
    function Nome: string; override;
    procedure ListarVersoes(ADest: TStrings); override;
    function Detectar(AConjunto: TConjuntoArquivos): TDeteccaoFramework; override;
  end;

/// Generation a unit name points to: 'rdw-1.4', 'rdw-2.1', 'restdw2ral', 'rdw'
/// (in both generations) or '' (not of RDW)
function VersaoDaUnit(const ANome: string): string;
/// The same for a component class name
function VersaoDaClasse(const ANome: string): string;
/// The same for a package name (suffix of the Delphi version, 'D12', ignored)
function VersaoDoPacote(const ANome: string): string;

implementation

uses
  RALMig.Formulario, RALMig.ProjetoXML, RALMig.&Uses;

const
  // names only, taken from the sources (RDW143GitHub/CORE/Source and
  // sf/branch/dev/CORE/Source); a unit in both is in UnitsAmbas
  Units14: array[0..28] of string = (
    'uRESTDWBase', 'uRESTDWPoolerDB', 'uRESTDWReg', 'uRESTDWSynBase',
    'uRESTDWHTTPServer', 'uRESTDWBaseIDQX', 'uRESTDWQuickX',
    'uRESTDWProcessThread', 'uRESTDWAssets',
    'uDWDatamodule', 'uDWConsts', 'uDWConstsData', 'uDWConstsCharset',
    'uDWJSONObject', 'uDWJSON', 'uDWJSONInterface', 'uDWJSONTools',
    'uDWMassiveBuffer', 'uDWPoolerMethod', 'uDWDataset', 'uDWDataSync',
    'uDWResponseTranslator', 'uDWAbout', 'uDWExprParser',
    'uRESTDWDriverFD', 'uRESTDWDriverRDW', 'uRESTDWDriverZEOS',
    'dwCGIRunner', 'dwISAPIRunner');
  UnitsAmbas: array[0..5] of string = (
    'uRESTDWServerEvents', 'uRESTDWServerContext', 'uRESTDWBufferDb',
    'uRESTDWDataJSON', 'uRESTDWDynamic', 'uRESTDWMasterDetailData');
  // the 2.x units are the uRESTDW* ones that are not in the lists above (checked
  // by prefix, see VersaoDaUnit); these are the ones worth naming
  Units21: array[0..11] of string = (
    'uRESTDWBasic', 'uRESTDWConsts', 'uRESTDWDatamodule', 'uRESTDWIdBase',
    'uRESTDWBasicDB', 'uRESTDWBasicTypes', 'uRESTDWBasicClass',
    'uRESTDWMemoryDataset', 'uRESTDWDriverBase', 'uRESTDWAuthenticators',
    'uRESTDWMassiveBuffer', 'uRESTDWDataUtils');
  Classes14: array[0..16] of string = (
    'TRESTServicePooler', 'TRESTDWServiceSynPooler', 'TDWISAPIRunner',
    'TDWCGIRunner', 'TRESTServiceCGI', 'TDWServerEvents',
    'TRESTDWServiceNotification', 'TDWClientREST', 'TDWClientEvents',
    'TRESTClientPooler', 'TRESTDWClientNotification', 'TDWServerContext',
    'TDWContextRules', 'TDWResponseTranslator', 'TDWMemtable',
    'TDWMassiveSQLCache', 'TDWMassiveCache');
  Classes21: array[0..18] of string = (
    'TRESTDWIdServicePooler', 'TRESTDWIdProxyRequest', 'TRESTDWIdPoolerList',
    'TRESTDWIdServerRoutes', 'TRESTDWIdClientREST', 'TRESTDWIdClientPooler',
    'TRESTDWIdClientRoutes', 'TRESTDWIdFirebaseCloudMessaging',
    'TRESTDWIdDatabase', 'TRESTDWServerEvents', 'TRESTDWClientEvents',
    'TRESTDWMemTable', 'TRESTDWAuthBasic', 'TRESTDWAuthToken',
    'TRESTDWAuthOAuth', 'TRESTDWfpHttpServicePooler',
    'TRESTDWHttpDefServicePooler', 'TRESTDWIcsServicePooler',
    'TRESTDWShellService');
  // in both generations (the DB layer and the data module keep their names)
  ClassesAmbas: array[0..8] of string = (
    'TRESTDWPoolerDB', 'TRESTDWDataBase', 'TRESTDWClientSQL', 'TRESTDWTable',
    'TRESTDWUpdateSQL', 'TRESTDWStoredProc', 'TRESTDWBufferDB',
    'TRESTDWPoolerList', 'TServerMethodDataModule');
  Pacotes14: array[0..10] of string = (
    'restdatawarecore', 'resteasyobjectscore', 'restdwdriverad',
    'restdwdriverapollodb', 'restdwdriverfd', 'restdwdrivermydac',
    'restdwdriverrdw', 'restdwdriverunidac', 'restdwdriverzeos',
    'restdwlazdriver', 'dwhtmleditor');
  // prefixes of the 2.x packages (RESTDWCore, RESTDWIndySockets, RESTDWNative*,
  // RESTDWFireDACDriver, RESTDataWareComponents...)
  Prefixos21: array[0..25] of string = (
    'restdwcore', 'restdwindy', 'restdwsocket', 'restdwfphttp',
    'restdwhttpdef', 'restdwnative', 'restdwshell', 'restdatawarecomponents',
    'restdatawarecoreeditor', 'restdwselfsigned', 'restdwvideo',
    'restdwjclient', 'restdwsqldb', 'restdwlazarusdriver',
    'restdwfiredacdriver', 'restdwadodriver', 'restdwadophys',
    'restdwanydac', 'restdwapollodbdriver', 'restdwdbexpress',
    'restdwibdac', 'restdwinterbase', 'restdwmydacdriver',
    'restdwunidacdriver', 'restdwzeos8driver', 'restdwzeosdriver');
  PacotesAmbos: array[0..0] of string = ('restdwwizards');

function EmLista(const ANome: string; const ALista: array of string): boolean;
var
  vInt: integer;
begin
  Result := False;
  for vInt := Low(ALista) to High(ALista) do
    if SameText(ANome, ALista[vInt]) then
      Exit(True);
end;

function VersaoDaUnit(const ANome: string): string;
begin
  Result := '';
  if SameText(Copy(ANome, 1, 9), 'RALRESTDW') then
    Exit(OrigemRESTDW2RAL);
  if EmLista(ANome, Units14) then
    Exit(OrigemRDW14);
  if EmLista(ANome, UnitsAmbas) then
    Exit('');
  if EmLista(ANome, Units21) then
    Exit(OrigemRDW21);
  // the rest of uRESTDW* is the 2.x (the 1.4 ones are all named above)
  if SameText(Copy(ANome, 1, 7), 'uRESTDW') or SameText(Copy(ANome, 1, 7), 'RESTDW.') then
    Exit(OrigemRDW21);
end;

function VersaoDaClasse(const ANome: string): string;
begin
  Result := '';
  if SameText(Copy(ANome, 1, 10), 'TRALRESTDW') then
    Exit(OrigemRESTDW2RAL);
  if EmLista(ANome, Classes14) then
    Exit(OrigemRDW14);
  if EmLista(ANome, Classes21) then
    Exit(OrigemRDW21);
end;

function NomeDoPacote(const ANome: string): string;
var
  vFim: integer;
begin
  Result := LowerCase(Trim(ANome));
  if (Length(Result) > 4) and ((Copy(Result, Length(Result) - 3, 4) = '.dpk') or
     (Copy(Result, Length(Result) - 3, 4) = '.lpk')) then
    Delete(Result, Length(Result) - 3, 4);
  // suffix of the IDE: d7, d12, d27 (a name has at most two digits there)
  vFim := Length(Result);
  while (vFim > 0) and (Result[vFim] in ['0'..'9']) do
    Dec(vFim);
  if (vFim > 0) and (vFim < Length(Result)) and (Result[vFim] = 'd') and
     (Length(Result) - vFim <= 2) and (vFim > 6) then
    Result := Copy(Result, 1, vFim - 1);
  if (Length(Result) > 0) and (Result[Length(Result)] = '_') then
    Delete(Result, Length(Result), 1);
end;

function VersaoDoPacote(const ANome: string): string;
var
  vNome: string;
  vInt: integer;
begin
  Result := '';
  vNome := NomeDoPacote(ANome);
  if Copy(vNome, 1, 9) = 'ralrestdw' then
    Exit(OrigemRESTDW2RAL);
  if EmLista(vNome, Pacotes14) then
    Exit(OrigemRDW14);
  if EmLista(vNome, PacotesAmbos) then
    Exit('');
  for vInt := Low(Prefixos21) to High(Prefixos21) do
    if Copy(vNome, 1, Length(Prefixos21[vInt])) = Prefixos21[vInt] then
      Exit(OrigemRDW21);
end;

function EDoRDW(const AVersao, ANome: string; AAmbas: array of string): boolean;
begin
  Result := (AVersao <> '') or EmLista(ANome, AAmbas);
end;

{ TModuloRDW }

function TModuloRDW.Id: string;
begin
  Result := ModuloRDW;
end;

function TModuloRDW.Nome: string;
begin
  Result := 'REST DataWare';
end;

procedure TModuloRDW.ListarVersoes(ADest: TStrings);
begin
  ADest.Add(OrigemRDW14);
  ADest.Add(OrigemRDW21);
  ADest.Add(OrigemRESTDW2RAL);
end;

procedure TModuloRDW.Unit_(ADet: TDeteccaoFramework; const AArq, ANome: string);
var
  vVer: string;
begin
  vVer := VersaoDaUnit(ANome);
  if EDoRDW(vVer, ANome, UnitsAmbas) then
    ADet.Adicionar(vVer, AArq, 'unit', ANome);
end;

procedure TModuloRDW.Classe(ADet: TDeteccaoFramework; const AArq, ANome: string);
var
  vVer: string;
begin
  vVer := VersaoDaClasse(ANome);
  if EDoRDW(vVer, ANome, ClassesAmbas) then
    ADet.Adicionar(vVer, AArq, 'classe', ANome);
end;

procedure TModuloRDW.Pacote(ADet: TDeteccaoFramework; const AArq, ANome: string);
var
  vVer: string;
begin
  vVer := VersaoDoPacote(ANome);
  if (vVer <> '') or EmLista(NomeDoPacote(ANome), PacotesAmbos) then
    ADet.Adicionar(vVer, AArq, 'pacote', ANome);
end;

procedure TModuloRDW.LerUnits(ADet: TDeteccaoFramework; AArq: TArquivoMigrado);
var
  vEd: TEditorUses;
  vCl, vIt: integer;
begin
  vEd := TEditorUses.Create(AArq.Texto);
  try
    for vCl := 0 to vEd.Count - 1 do
      for vIt := 0 to vEd.Clausulas[vCl].Count - 1 do
        Unit_(ADet, AArq.Relativo, vEd.Clausulas[vCl].Item(vIt).Nome);
  finally
    vEd.Free;
  end;
end;

procedure TModuloRDW.LerPacotes(ADet: TDeteccaoFramework; AArq: TArquivoMigrado);
var
  vXml: TProjetoXML;
  vLista: TList;
  vItens: TStringList;
  vInt, vCl, vAntes: integer;
  vEd: TEditorUses;
begin
  if AArq.Tipo = taDpk then
  begin
    vEd := TEditorUses.Create(AArq.Texto);
    try
      if vEd.Clausula(suRequires) <> nil then
        for vInt := 0 to vEd.Clausula(suRequires).Count - 1 do
          Pacote(ADet, AArq.Relativo, vEd.Clausula(suRequires).Item(vInt).Nome);
    finally
      vEd.Free;
    end;
    Exit;
  end;
  vXml := TProjetoXML.Create(AArq.Texto);
  vItens := TStringList.Create;
  try
    if AArq.Tipo = taDproj then
    begin
      vAntes := ADet.Count;
      vLista := vXml.Buscar('//DCC_UsePackage');
      try
        vItens.Delimiter := ';';
        vItens.StrictDelimiter := True;
        for vCl := 0 to vLista.Count - 1 do
        begin
          vItens.DelimitedText := vXml.ValorTexto(TElementoXML(vLista[vCl]));
          for vInt := 0 to vItens.Count - 1 do
            if Pos('$', vItens[vInt]) = 0 then
              Pacote(ADet, AArq.Relativo, vItens[vInt]);
        end;
        for vInt := vAntes to ADet.Count - 1 do
          ADet[vInt].DaIDE := True;
      finally
        vLista.Free;
      end;
    end
    else
    begin
      vXml.ListarPacotes(vXml.ContainerDePacotes, vItens);
      for vInt := 0 to vItens.Count - 1 do
        Pacote(ADet, AArq.Relativo, vItens[vInt]);
    end;
  finally
    vItens.Free;
    vXml.Free;
  end;
end;

procedure TModuloRDW.LerFormulario(ADet: TDeteccaoFramework; AArq: TArquivoMigrado);

  procedure Objeto(ANo: TNoFormulario);
  var
    vInt: integer;
  begin
    Classe(ADet, AArq.Relativo, ANo.Classe);
    for vInt := 0 to ANo.FilhoCount - 1 do
      Objeto(ANo.Filhos[vInt]);
  end;

var
  vForm: TFormulario;
  vInt: integer;
begin
  try
    vForm := TFormulario.Create(AArq.Texto);
  except
    on EFormularioInvalido do
      Exit;
  end;
  try
    for vInt := 0 to vForm.RaizCount - 1 do
      Objeto(vForm.Raizes[vInt]);
  finally
    vForm.Free;
  end;
end;

function TModuloRDW.Detectar(AConjunto: TConjuntoArquivos): TDeteccaoFramework;
var
  vLista: TList;
  vInt: integer;
  vArq: TArquivoMigrado;
  vVers: TStringList;
begin
  Result := TDeteccaoFramework.Create;
  Result.ModuloId := ModuloRDW;
  vLista := TList.Create;
  try
    AConjunto.Listar([taDproj, taDpk, taLpi, taLpk, taPas, taDpr, taLpr, taForm], vLista);
    for vInt := 0 to vLista.Count - 1 do
    begin
      vArq := TArquivoMigrado(vLista[vInt]);
      try
        case vArq.Tipo of
          taDproj, taDpk, taLpi, taLpk: LerPacotes(Result, vArq);
          taPas, taDpr, taLpr: LerUnits(Result, vArq);
          taForm: LerFormulario(Result, vArq);
        end;
        if vArq.Tipo = taDpk then
          LerUnits(Result, vArq);
      except
        on Exception do
          ; // a file that does not parse gives no clue
      end;
    end;
  finally
    vLista.Free;
  end;
  // an RAL project saved by an IDE with REST DataWare installed is not of RDW
  Result.DescartarDaIDE;
  vVers := TStringList.Create;
  try
    Result.Versoes(vVers);
    if vVers.Count > 0 then
      Result.Versao := vVers[0];
    // a RESTDW2RAL shell may wrap a project whose forms are still 1.4 or 2.1:
    // the restdw2ral rules hold both generations, so that one wins
    if vVers.IndexOf(OrigemRESTDW2RAL) >= 0 then
      Result.Versao := OrigemRESTDW2RAL;
    Result.Misto := vVers.Count > 1;
  finally
    vVers.Free;
  end;
end;

initialization
  RegistrarModulo(TModuloRDW.Create);
end.
