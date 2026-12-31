/// Installation in a Lazarus IDE: lazbuild with that installation's
/// configuration, in the catalog graph order, and a single --build-ide at the
/// end:
///   0. the RAL the run does not keep (a package not chosen, a link to another
///      RAL folder) leaves the configuration;
///   1. --add-package-link with the .lpk of the run: Lazarus learns each
///      package, including those that only exist as a dependency;
///   2. --add-package with the design ones (or runtime+design): they enter the
///      IDE's installed package list;
///   3. --build-ide=, once: compiles everything the IDE now requires.
/// F14: before any of that, the run's packages are compiled with lazbuild
/// against a COPY of the configuration; the real one only changes when what
/// compiled makes a working RAL (core, design package, an engine). An optional
/// package that fails stays out with its first error.
/// F18: only runtime is step 1 alone: the user's projects can require the
/// packages, nothing goes into the IDE and the IDE is not rebuilt.
/// It first compares the IDE with the run (RALInst.Situacao): with the same
/// sources only what is missing is linked or installed, and the IDE is rebuilt
/// only when its package list changes; the same packages are nothing to do.
unit RALInst.Instalar.Lazarus;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils,
  RALInst.Catalogo, RALInst.Compatibilidade, RALInst.Existente, RALInst.Falhas,
  RALInst.IDE, RALInst.Processo, RALInst.Receitas, RALInst.Situacao;

type
  /// Installs the chosen RAL packages (and their dependencies) in one Lazarus.
  TInstalacaoLazarus = class
  private
    FAvisos: TStringList;
    FCatalogo: TCatalogo;
    FCommitNovo: string;
    FCompat: TCompatibilidade;
    FConstruirIDE: boolean;
    /// name=encontrada|where or name=instalada|folder (version)
    FDepsRecibo: TStringList;
    FExigirIDEFechada: boolean;
    /// What went wrong, in words (the block before the summary)
    FFalhas: TFalhas;
    /// Names of the run's packages that enter the IDE list
    FFaltamIDE: TStringList;
    /// Names of the run's packages whose link is written
    FFaltamLinks: TStringList;
    FFontesAtuais: TFontesRAL;
    FFontesNovas: TFontesRAL;
    FIDE: TIDEInstance;
    FIgnorarExistentes: boolean;
    FInstaladosAntes: TStringList;
    FLinksAntes: TStringList;
    FLog: TLogLinha;
    /// Output of the last lazbuild run
    FUltimaSaida: TStringList;
    FManifesto: TManifesto;
    FManterInstalados: boolean;
    FMotivoNadaMudou: string;
    FMudanca: TMudancaRAL;
    FNadaMudou: boolean;
    FPacotes: TStringList;
    FPastaRecibos: string;
    /// F20: where the recipes copy runtime files; empty = beside dependencias
    FPastaRedist: string;
    FPastasDependencias: TStringList;
    FRaizFontes: string;
    FReceitas: TReceitas;
    FRecibo: string;
    /// The IDE changes: it has to be rebuilt
    FReconstruir: boolean;
    /// F20: runtime files the recipes copied ('win64: <file>')
    FRedist: TStringList;
    FReinstalar: boolean;
    FRelatorio: TStringList;
    /// RAL names that leave the IDE list (name=reason)
    FSaemIDE: TStringList;
    /// RAL names whose link leaves the configuration (name=reason)
    FSaemLinks: TStringList;
    /// name=reason of the run's packages that are only registered (manifest
    /// "sem-ide"): they link libraries that the IDE does not have
    FSemIDE: TStringList;
    FSimular: boolean;
    FSoRuntime: boolean;
    FVersaoNova: string;
    /// Compares the IDE with the run (AInstalar: what the run keeps, AFora:
    /// what does not fit, 'name: reason'): FMudanca, what is missing, what
    /// leaves
    procedure Analisar(AInstalar: TList; AFora: TStrings);
    /// The .lpk file of a package in the sources folder
    function Arquivo(APacote: TPacote): string;
    /// The compatibility check, created on first use
    function Compat: TCompatibilidade;
    /// F14: compiles the run's packages against a copy of the configuration
    /// (with ALinks added there): False when what compiled does not make a
    /// working RAL out of APedidos (NadaMudou says why); an optional package
    /// that fails leaves AInstalar (and ALinks, AAdd) with its reason in AFora
    function CompilarNaCopia(APedidos, AInstalar: TList; ALinks, AAdd,
      AFora: TStrings): boolean;
    /// TDetectarDependencia for the compatibility check
    function DetectarNaIDE(AIDE: TIDEInstance; AReceita: TReceita): string;
    /// A link file as a path ($(LazarusDir) expanded)
    function ExpandirLink(const AArquivo: string): string;

    /// The dependencies (downloaded) a package uses, for the failure block:
    /// 'mORMot2 master 18b2c46'
    function DescricaoDependencias(APacote: TPacote): string;
    /// Runs lazbuild; False when it failed
    function Lazbuild(AParams: TStrings): boolean;
    /// The IDE rebuild failed at the link: puts out of the IDE's list the
    /// packages that pull the missing libraries and rebuilds once more; True
    /// when that worked (the packages stay registered)
    function RefazerSemCulpados(AAdd: TStrings; AInstalar: TList): boolean;
    /// Passes the line to Log when assigned
    procedure Logar(const ALinha: string);
    /// The packages this IDE already knows: those shipped with it
    /// (packager/globallinks) and those registered in the configuration
    procedure PacotesConhecidos(AConhecidos: TStrings);
    /// --primary-config-path and --lazarusdir of this installation
    procedure ParametrosBase(AParams: TStrings);
    /// TPastaDependencia for the compatibility check
    function PastaNaIDE(AIDE: TIDEInstance; AReceita: TReceita): string;
    /// For each required dependency, uses the one already there, or puts its
    /// .lpk files before RAL's; what depends on a missing one goes to AFora
    /// A package left out of the run (AFora: 'name: reason') that the IDE has
    /// installed leaves the IDE list too
    procedure TirarForaDaIDE(AFora: TStrings);
    procedure PrepararDependencias(AInstalar: TList; ALinks, AAdd, AFornecidos,
      AFora: TStrings);
    /// The configuration goes back to what it was before this run (lazbuild
    /// failed)
    procedure Reverter;
    /// Writes the undo record of an uninstall (the configuration before)
    function SalvarDesinstalacao: string;
    /// Writes the receipt of the run; returns its file
    function SalvarRecibo(AInstalar: TList; AReconstruiu: boolean): string;
    /// Splits what can be installed from what must stay out (missing source or
    /// submodule, or dependency of something left out)
    procedure Separar(ALista, AInstalar: TList; AFora: TStrings);
    procedure SetRaizFontes(const AValor: string);
    /// Takes FSaemLinks and FSaemIDE out of the configuration (before
    /// lazbuild reads it); False when it could not write
    function TirarDaConfiguracao: boolean;
    /// F15: a package requiring one from outside RAL that the IDE does not
    /// know (and no dependency of this run provides, AFornecidos) stays out,
    /// and whoever depends on it: lazbuild would only fail later
    procedure TirarSemExterno(AInstalar: TList; AFora, AFornecidos: TStrings);
    /// F18: only runtime leaves out the design-only packages nothing kept
    /// requires (AFora gets 'name: reason')
    procedure TirarSoDesign(AInstalar: TList; AFora: TStrings);
  public
    constructor Create(AIDE: TIDEInstance; ACatalogo: TCatalogo);
    destructor Destroy; override;
    /// Where the dependency already is in this IDE ('' if it is not)
    function DependenciaInstalada(AReceita: TReceita): string;
    /// Removes RAL from the IDE: undoes the installer's receipts, then takes out
    /// what is left of a hand installation (package links, packages built into
    /// the IDE) and rebuilds the IDE when its package list changed. An undo
    /// record of the configuration goes to <receipts>\desinstalacoes
    function Desinstalar: boolean;
    /// What RAL the IDE already has, by hand or by the installer (the caller
    /// frees it)
    function Existente: TInstalacaoExistente;
    /// Returns False when something failed; the report says what entered
    function Executar: boolean;
    /// ManterInstalados: the RAL packages the IDE has join the asked ones; a 1.x
    /// package 2.0 renamed or split comes back as its 2.0 heirs
    procedure IncluirInstalados;
    /// Root of the dependency copy registered in this IDE (the .lpk link in
    /// packagefiles.xml, minus the recipe's .lpk path); '' if unknown
    function PastaDependencia(AReceita: TReceita): string;
    /// What the run will do, without doing anything
    function Plano: string;
    /// What Desinstalar will do, without doing anything
    function PlanoDesinstalar: string;
    /// One line on what the last Plano or Executar found: 'Atualizar o RAL
    /// 1.1 -> dev', 'Nada a fazer...'
    function TextoMudanca: string;
    /// The dependency version this IDE asks; '' and AMotivo when none works
    /// (Zeos on FPC 3.2.3)
    function VersaoDependencia(AReceita: TReceita; out AMotivo: string): string;
    function RevisaoDependencia(AReceita: TReceita; out AArquivo: string): string;

    property Avisos: TStringList read FAvisos;
    /// Commit of the sources the run installs, when the folder does not have
    /// them yet (the plan comes before the download); '' = the folder's mark
    property CommitNovo: string read FCommitNovo write FCommitNovo;
    /// False registers the packages without rebuilding the IDE (it asks when
    /// it opens)
    property ConstruirIDE: boolean read FConstruirIDE write FConstruirIDE;
    /// Refuses to touch the configuration with Lazarus open (it rewrites it on
    /// close)
    property ExigirIDEFechada: boolean read FExigirIDEFechada write FExigirIDEFechada;
    /// The RAL sources the IDE uses (after Plano or Executar)
    property FontesAtuais: TFontesRAL read FFontesAtuais;
    /// The RAL sources the run installs (after Plano or Executar)
    property FontesNovas: TFontesRAL read FFontesNovas;
    property IDE: TIDEInstance read FIDE;
    property IgnorarExistentes: boolean read FIgnorarExistentes write FIgnorarExistentes;
    property Log: TLogLinha read FLog write FLog;
    /// The RAL version manifest (not owned)
    property Manifesto: TManifesto read FManifesto write FManifesto;
    /// The RAL packages the IDE already has stay, besides the asked ones (the
    /// command line); False = what was not asked leaves the IDE (the screens,
    /// where the installed ones come checked)
    property ManterInstalados: boolean read FManterInstalados write FManterInstalados;
    /// F14: why the last Executar left the configuration as it was
    property MotivoNadaMudou: string read FMotivoNadaMudou;
    /// What the last Plano or Executar found
    property Mudanca: TMudancaRAL read FMudanca;
    /// F14: the last Executar left the configuration exactly as it was, because
    /// what it compiled in the copy does not make a working RAL
    property NadaMudou: boolean read FNadaMudou;
    property Pacotes: TStringList read FPacotes;
    /// Where to write the receipt (what changed in the configuration)
    property PastaRecibos: string read FPastaRecibos write FPastaRecibos;
    /// F20: where the recipes copy runtime files (DLLs) for the user's
    /// executables: <installation folder>/redist
    property PastaRedist: string read FPastaRedist write FPastaRedist;
    /// Where each dependency was downloaded (name@version=folder)
    property PastasDependencias: TStringList read FPastasDependencias;
    /// Where the sources are (or will be, after download)
    property RaizFontes: string read FRaizFontes write SetRaizFontes;
    /// The known recipes (not owned)
    property Receitas: TReceitas read FReceitas write FReceitas;
    /// Receipt file of this run ('' when none was written)
    property Recibo: string read FRecibo;
    /// Links, installs and rebuilds everything even with the same sources and
    /// packages
    property Reinstalar: boolean read FReinstalar write FReinstalar;
    /// What went wrong, in words: FALHA / CAUSA / O QUE FAZER
    property Falhas: TFalhas read FFalhas;
    property Relatorio: TStringList read FRelatorio;
    property Simular: boolean read FSimular write FSimular;
    /// F18: only links the packages (--add-package-link): the user's projects
    /// can require them, nothing goes into the IDE, no rebuild
    property SoRuntime: boolean read FSoRuntime write FSoRuntime;
    /// Version of the sources the run installs ('1.1', 'dev'), when the
    /// folder does not have them yet; '' = the folder's mark
    property VersaoNova: string read FVersaoNova write FVersaoNova;
  end;

const
  /// Executables of an open Lazarus
  {$IFDEF MSWINDOWS}
  ExecutaveisLazarus: array[0..1] of string = ('lazarus.exe', 'startlazarus.exe');
  {$ELSE}
  ExecutaveisLazarus: array[0..1] of string = ('lazarus', 'startlazarus');
  {$ENDIF}

implementation

uses
  StrUtils, RegExpr, fpjson,
  RALInst.Config.Lazarus, RALInst.Dependencias, RALInst.Fontes, RALInst.Heranca,
  RALInst.Mensagens, RALInst.Motores, RALInst.Promocao, RALInst.Recibos;

// 'x.pas(12,3) Error: Identifier not found' -> 'x.pas(12,3): Identifier not found'
function PrimeiroErroFPC(ASaida: TStrings): string;
var
  vInt, vPos: integer;
  vLinha, vMarca: string;
begin
  Result := '';
  for vInt := 0 to Pred(ASaida.Count) do
  begin
    vLinha := ASaida[vInt];
    for vMarca in TStringArray.Create(' Error: ', ' Fatal: ') do
    begin
      vPos := Pos(vMarca, vLinha);
      if vPos > 0 then
        Exit(ExtractFileName(Trim(Copy(vLinha, 1, vPos - 1))) + ': ' +
             Trim(Copy(vLinha, vPos + Length(vMarca), MaxInt)));
    end;
    if (Copy(vLinha, 1, 7) = 'Error: ') or (Copy(vLinha, 1, 7) = 'Fatal: ') then
      Exit(Trim(Copy(vLinha, 8, MaxInt)));
  end;
end;

{ TInstalacaoLazarus }

// nome=arquivo dos links; o packagefiles.xml pode repetir um nome (duas copias
// do mesmo pacote), e o JSON nao aceita: fica o primeiro, que e o que o
// Lazarus usa
function ObjetoDe(ALista: TStrings): TJSONObject;
var
  vInt: integer;
begin
  Result := TJSONObject.Create;
  for vInt := 0 to Pred(ALista.Count) do
    if Result.IndexOfName(ALista.Names[vInt]) < 0 then
      Result.Add(ALista.Names[vInt], ALista.ValueFromIndex[vInt]);
end;

function ListaDe(ALista: TStrings): TJSONArray;
var
  vInt: integer;
begin
  Result := TJSONArray.Create;
  for vInt := 0 to Pred(ALista.Count) do
    Result.Add(ALista[vInt]);
end;

procedure TInstalacaoLazarus.SetRaizFontes(const AValor: string);
begin
  FRaizFontes := '';
  if AValor <> '' then
    FRaizFontes := IncludeTrailingPathDelimiter(AValor);
end;

constructor TInstalacaoLazarus.Create(AIDE: TIDEInstance; ACatalogo: TCatalogo);
begin
  inherited Create;
  FIDE := AIDE;
  FCatalogo := ACatalogo;
  if (FCatalogo <> nil) and (FCatalogo.Origem is TOrigemLocal) then
    FRaizFontes := IncludeTrailingPathDelimiter(TOrigemLocal(FCatalogo.Origem).Raiz);
  FPacotes := TStringList.Create;
  FPacotes.CaseSensitive := False;
  FRelatorio := TStringList.Create;
  FAvisos := TStringList.Create;
  FConstruirIDE := True;
  FPastasDependencias := TStringList.Create;
  FPastasDependencias.CaseSensitive := False;
  FPastaRecibos := PastaDadosInstalador + 'recibos';
  FExigirIDEFechada := True;
  FLinksAntes := TStringList.Create;
  FLinksAntes.CaseSensitive := False;
  FInstaladosAntes := TStringList.Create;
  FInstaladosAntes.CaseSensitive := False;
  FDepsRecibo := TStringList.Create;
  FFalhas := TFalhas.Create;
  FUltimaSaida := TStringList.Create;
  FFaltamIDE := TStringList.Create;
  FFaltamIDE.CaseSensitive := False;
  FFaltamLinks := TStringList.Create;
  FFaltamLinks.CaseSensitive := False;
  FSaemIDE := TStringList.Create;
  FSaemIDE.CaseSensitive := False;
  FSaemLinks := TStringList.Create;
  FSaemLinks.CaseSensitive := False;
  FSemIDE := TStringList.Create;
  FSemIDE.CaseSensitive := False;
  FRedist := TStringList.Create;
end;

destructor TInstalacaoLazarus.Destroy;
begin
  FRedist.Free;
  FSemIDE.Free;
  FSaemLinks.Free;
  FSaemIDE.Free;
  FFaltamLinks.Free;
  FFaltamIDE.Free;
  FUltimaSaida.Free;
  FFalhas.Free;
  FDepsRecibo.Free;
  FInstaladosAntes.Free;
  FLinksAntes.Free;
  FCompat.Free;
  FPastasDependencias.Free;
  FAvisos.Free;
  FRelatorio.Free;
  FPacotes.Free;
  inherited Destroy;
end;

function TInstalacaoLazarus.Compat: TCompatibilidade;
begin
  if FCompat = nil then
  begin
    FCompat := TCompatibilidade.Create(FCatalogo, FManifesto, FReceitas);
    FCompat.Detectar := @DetectarNaIDE;
    FCompat.PastaInstalada := @PastaNaIDE;
  end;
  Result := FCompat;
end;

function TInstalacaoLazarus.PastaNaIDE(AIDE: TIDEInstance;
  AReceita: TReceita): string;
begin
  Result := PastaDependencia(AReceita);
end;

function TInstalacaoLazarus.PastaDependencia(AReceita: TReceita): string;
var
  vTexto, vLinks: TStringList;
  vRegex: TRegExpr;
  vInt: integer;
  vRel, vNome, vArquivo: string;
begin
  Result := '';
  if (FIDE.ConfigDir = '') or not FileExists(FIDE.ConfigDir + 'packagefiles.xml') then
    Exit;
  vTexto := TStringList.Create;
  vLinks := TStringList.Create;
  vRegex := TRegExpr.Create('<Name Value="([^"]+)"/>.*?<Filename Value="([^"]+)"/>');
  try
    vLinks.CaseSensitive := False;
    vTexto.LoadFromFile(FIDE.ConfigDir + 'packagefiles.xml');
    // nome=arquivo de cada link (Item1, Item2...)
    vRegex.ModifierS := True;
    vRegex.ModifierG := False;
    if vRegex.Exec(vTexto.Text) then
      repeat
        vLinks.Values[vRegex.Match[1]] := StringReplace(vRegex.Match[2],
          '$(LazarusDir)', ExcludeTrailingPathDelimiter(FIDE.RootDir),
          [rfReplaceAll, rfIgnoreCase]);
      until not vRegex.ExecNext;

    // um .lpk da receita que esteja registrado diz onde fica a raiz
    for vInt := 0 to Pred(AReceita.Lazarus.Acoes.Count) do
    begin
      if AReceita.Lazarus.Acao(vInt).Tipo <> taLpk then
        Continue;
      vRel := StringReplace(AReceita.Lazarus.Acao(vInt).Arquivo, '/', PathDelim,
                            [rfReplaceAll]);
      vNome := ChangeFileExt(ExtractFileName(vRel), '');
      vArquivo := SetDirSeparators(vLinks.Values[vNome]);
      if (vArquivo <> '') and
         SameFileName(Copy(vArquivo, Length(vArquivo) - Length(vRel) + 1, MaxInt),
                      vRel) then
        Exit(Copy(vArquivo, 1, Length(vArquivo) - Length(vRel)));
    end;
  finally
    vRegex.Free;
    vLinks.Free;
    vTexto.Free;
  end;
end;

function TInstalacaoLazarus.DetectarNaIDE(AIDE: TIDEInstance;
  AReceita: TReceita): string;
begin
  Result := DependenciaInstalada(AReceita);
end;

function TInstalacaoLazarus.VersaoDependencia(AReceita: TReceita;
  out AMotivo: string): string;
begin
  Result := Compat.VersaoDependencia(AReceita, FIDE, AMotivo);
end;

function TInstalacaoLazarus.RevisaoDependencia(AReceita: TReceita;
  out AArquivo: string): string;
begin
  Result := Compat.RevisaoDependencia(AReceita, FIDE, AArquivo);
end;

procedure TInstalacaoLazarus.Logar(const ALinha: string);
begin
  if Assigned(FLog) then
    FLog(ALinha);
end;

procedure TInstalacaoLazarus.ParametrosBase(AParams: TStrings);
begin
  // cada Lazarus tem a sua configuracao; sem ela o lazbuild usa a padrao do
  // sistema e instala no Lazarus errado
  if FIDE.ConfigDir <> '' then
    AParams.Add('--primary-config-path=' + ExcludeTrailingPathDelimiter(FIDE.ConfigDir));
  AParams.Add('--lazarusdir=' + ExcludeTrailingPathDelimiter(FIDE.RootDir));
end;

function TInstalacaoLazarus.Lazbuild(AParams: TStrings): boolean;
var
  vExec: TExecucao;
begin
  vExec := TExecucao.Create;
  try
    vExec.Executavel := FIDE.BuildFile;
    vExec.Parametros.Assign(AParams);
    vExec.Log := FLog;
    if FSimular then
    begin
      Logar(Format(cmSimulacaoComando, [vExec.LinhaComando]));
      Exit(True);
    end;
    Result := vExec.Executar;
    FUltimaSaida.Assign(vExec.Saida);
    if not Result and (vExec.Erro = '') then
      Logar(Format(emLazbuildCodigo, [vExec.CodigoSaida]));
  finally
    vExec.Free;
  end;
end;

function TInstalacaoLazarus.RefazerSemCulpados(AAdd: TStrings;
  AInstalar: TList): boolean;
var
  vSaida: TStringList;
  vPacotes, vUnidades, vSimbolos, vCulpados, vInstalados, vParams: TStringList;
  vInt, vOutro, vDep: integer;
  vPacote: TPacote;
  vMudou: boolean;
  vErro: string;
begin
  Result := False;
  if FSimular then
    Exit;
  vSaida := TStringList.Create;
  vPacotes := TStringList.Create;
  vUnidades := TStringList.Create;
  vSimbolos := TStringList.Create;
  vCulpados := TStringList.Create;
  vCulpados.CaseSensitive := False;
  vInstalados := TStringList.Create;
  vInstalados.CaseSensitive := False;
  vParams := TStringList.Create;
  try
    vSaida.Assign(FUltimaSaida);
    if not FalhaDeLink(vSaida) then
    begin
      FFalhas.AdicionarGenerica(cmFalhaReconstruirIDE, vSaida,
                                cmFalhaLinkCausaGenerica, cmFalhaLinkAcao);
      Exit;
    end;
    CulpadosDoLink(vSaida, FCatalogo, vPacotes, vUnidades, vSimbolos);
    // so o que esta rodada pos na lista da IDE
    for vInt := 0 to Pred(vPacotes.Count) do
      if FFaltamIDE.IndexOf(vPacotes[vInt]) >= 0 then
        vCulpados.Add(vPacotes[vInt]);
    // e quem exige um deles (a IDE o ligaria junto)
    repeat
      vMudou := False;
      for vInt := 0 to Pred(AInstalar.Count) do
      begin
        vPacote := TPacote(AInstalar[vInt]);
        if (vCulpados.IndexOf(vPacote.Nome) >= 0) or
           (FFaltamIDE.IndexOf(vPacote.Nome) < 0) then
          Continue;
        for vDep := 0 to Pred(vPacote.Internos.Count) do
          if vCulpados.IndexOf(vPacote.Internos[vDep]) >= 0 then
          begin
            vCulpados.Add(vPacote.Nome);
            vMudou := True;
            Break;
          end;
      end;
    until not vMudou;
    if vCulpados.Count = 0 then
    begin
      FFalhas.AdicionarLink(vSaida, vPacotes, vUnidades, False);
      Exit;
    end;

    Logar(Format(cmLinkRefeito, [vCulpados.CommaText]));
    // fora da lista da IDE (o link continua: so registrado)
    LerInstalados(FIDE.ConfigDir, vInstalados);
    for vInt := 0 to Pred(vCulpados.Count) do
    begin
      vOutro := vInstalados.IndexOf(vCulpados[vInt]);
      if vOutro >= 0 then
        vInstalados.Delete(vOutro);
      for vOutro := 0 to Pred(AInstalar.Count) do
        if SameText(TPacote(AInstalar[vOutro]).Nome, vCulpados[vInt]) then
        begin
          vPacote := TPacote(AInstalar[vOutro]);
          if AAdd.IndexOf(Arquivo(vPacote)) >= 0 then
            AAdd.Delete(AAdd.IndexOf(Arquivo(vPacote)));
        end;
      if FFaltamIDE.IndexOf(vCulpados[vInt]) >= 0 then
        FFaltamIDE.Delete(FFaltamIDE.IndexOf(vCulpados[vInt]));
    end;
    if not GravarInstalados(FIDE.ConfigDir, vInstalados, vErro) then
    begin
      Logar(Format(emDevolverConfiguracao, [vErro]));
      FFalhas.AdicionarLink(vSaida, vPacotes, vUnidades, False);
      Exit;
    end;
    vParams.Clear;
    ParametrosBase(vParams);
    vParams.Add('--build-ide=');
    if Lazbuild(vParams) then
    begin
      Result := True;
      FFalhas.AdicionarLink(vSaida, vCulpados, vUnidades, True);
      FAvisos.Add(Format(cmLinkRefeito, [vCulpados.CommaText]));
    end
    else
      FFalhas.AdicionarLink(vSaida, vPacotes, vUnidades, False);
  finally
    vParams.Free;
    vInstalados.Free;
    vCulpados.Free;
    vSimbolos.Free;
    vUnidades.Free;
    vPacotes.Free;
    vSaida.Free;
  end;
end;

function TInstalacaoLazarus.DescricaoDependencias(APacote: TPacote): string;
var
  vInt: integer;
  vReceita: TReceita;
  vInfo, vRaiz, vRepo, vVersao, vCommit: string;
begin
  Result := '';
  if FReceitas = nil then
    Exit;
  for vInt := 0 to Pred(FReceitas.Count) do
  begin
    vReceita := FReceitas[vInt];
    if not vReceita.Atende(APacote) then
      Continue;
    vInfo := FDepsRecibo.Values[vReceita.Nome];
    if vInfo = '' then
      Continue;
    // 'instalada|<pasta> (<versao>)': a marca da pasta diz a versao e o commit
    vRaiz := Copy(vInfo, Pos('|', vInfo) + 1, MaxInt);
    if Pos(' (', vRaiz) > 0 then
      vRaiz := Copy(vRaiz, 1, Pos(' (', vRaiz) - 1);
    vVersao := '';
    vCommit := '';
    if Copy(vInfo, 1, 8) = 'instalada' then
      LerMarca(vRaiz, vRepo, vVersao, vCommit);
    if Result <> '' then
      Result := Result + ', ';
    Result := Result + vReceita.Nome;
    if vVersao <> '' then
      Result := Result + ' ' + vVersao;
    if vCommit <> '' then
      Result := Result + ' ' + Copy(vCommit, 1, 7);
  end;
end;

function TInstalacaoLazarus.Arquivo(APacote: TPacote): string;
begin
  Result := FRaizFontes + StringReplace(APacote.ArquivoRelativo, '/', PathDelim,
                                        [rfReplaceAll]);
end;

function TInstalacaoLazarus.ExpandirLink(const AArquivo: string): string;
begin
  Result := SetDirSeparators(StringReplace(AArquivo, '$(LazarusDir)',
    ExcludeTrailingPathDelimiter(FIDE.RootDir), [rfReplaceAll, rfIgnoreCase]));
end;

procedure TInstalacaoLazarus.IncluirInstalados;
var
  vExistente: TInstalacaoExistente;
  vNomes: TStringList;
  vInt: integer;
  vPacote: TPacote;

  procedure Incluir(const ANome: string);
  begin
    vNomes.Add(ANome);
    vPacote := FCatalogo.Buscar(tpLazarus, ANome);
    if (vPacote <> nil) and (FPacotes.IndexOf(vPacote.Nome) < 0) then
      FPacotes.Add(vPacote.Nome);
  end;

begin
  if not FManterInstalados or (FCatalogo = nil) then
    Exit;
  vNomes := TStringList.Create;
  vExistente := Existente;
  try
    for vInt := 0 to Pred(vExistente.Links.Count) do
      Incluir(vExistente.Links.Names[vInt]);
    for vInt := 0 to Pred(vExistente.Pacotes.Count) do
      Incluir(vExistente.Pacotes.Names[vInt]);
    // de uma 1.x: o que a 2.0 tirou dos pacotes que ela tinha entra tambem
    IncluirHerdeiros(vExistente.Fontes, vNomes, FCatalogo, tpLazarus, FPacotes);
  finally
    vExistente.Free;
    vNomes.Free;
  end;
end;

procedure TInstalacaoLazarus.Analisar(AInstalar: TList; AFora: TStrings);
var
  vExistente: TInstalacaoExistente;
  vLinks, vInstalados, vNomes, vDesign: TStringList;
  vInt, vIdx: integer;
  vPacote: TPacote;
  vNome: string;
  vCompleta, vRepontou: boolean;

  function Motivo(const ANome: string): string;
  var
    vLinha: integer;
  begin
    // o que ficou de fora diz por que ('nome: motivo')
    for vLinha := 0 to Pred(AFora.Count) do
      if SameText(Copy(AFora[vLinha], 1, Length(ANome) + 2), ANome + ': ') then
        Exit(Copy(AFora[vLinha], Length(ANome) + 3, MaxInt));
    if (FCatalogo.Buscar(tpLazarus, ANome) = nil) and (TrocadoPor(ANome) <> '') then
      Result := Format(cmSaiTrocado, [TrocadoPor(ANome)])
    else if FCatalogo.Buscar(tpLazarus, ANome) = nil then
      Result := Format(cmSaiNaoExiste, [DescreverFontes(FFontesNovas)])
    else
      Result := cmSaiNaoMarcado;
  end;

begin
  FFaltamIDE.Clear;
  FFaltamLinks.Clear;
  FSaemIDE.Clear;
  FSaemLinks.Clear;
  FSemIDE.Clear;
  vExistente := Existente;
  vLinks := TStringList.Create;
  vLinks.CaseSensitive := False;
  vInstalados := TStringList.Create;
  vInstalados.CaseSensitive := False;
  vNomes := TStringList.Create;
  vNomes.CaseSensitive := False;
  vDesign := TStringList.Create;
  vDesign.CaseSensitive := False;
  try
    FFontesAtuais := FontesDaIDE(FIDE.RootDir, vExistente, FPastaRecibos);
    FFontesNovas := FontesDaPasta(FRaizFontes, FVersaoNova, FCommitNovo);
    FMudanca := MudancaDeFontes(FFontesAtuais, FFontesNovas);
    if FReinstalar and (FMudanca <> mrInstalar) then
      FMudanca := mrReinstalar;
    vCompleta := MudancaCompleta(FMudanca);

    if FIDE.ConfigDir <> '' then
    begin
      LerLinks(FIDE.ConfigDir, vLinks);
      LerInstalados(FIDE.ConfigDir, vInstalados);
    end;
    for vInt := 0 to Pred(AInstalar.Count) do
    begin
      vPacote := TPacote(AInstalar[vInt]);
      vNomes.AddObject(vPacote.Nome, vPacote);
      // F18: so runtime nao poe nada na lista da IDE
      if vPacote.Instalavel and not vPacote.LazRuntimeOnly and not FSoRuntime then
      begin
        // o manifesto ("sem-ide"): liga bibliotecas que a IDE nao tem; so link
        vNome := Compat.MotivoSemIDE(vPacote, FIDE);
        if vNome <> '' then
          FSemIDE.Values[vPacote.Nome] := vNome
        else
          vDesign.Add(vPacote.Nome);
      end;
    end;

    // links do RAL que nao ficam: de pacote que a rodada nao mantem, ou para
    // outra pasta (a versao anterior) — o Lazarus poderia escolher o antigo
    vRepontou := False;
    for vInt := 0 to Pred(vExistente.Links.Count) do
    begin
      vNome := vExistente.Links.Names[vInt];
      vIdx := vNomes.IndexOf(vNome);
      if vIdx < 0 then
        FSaemLinks.Values[vNome] := Motivo(vNome)
      else if not SameFileName(ExpandirLink(vExistente.Links.ValueFromIndex[vInt]),
                               Arquivo(TPacote(vNomes.Objects[vIdx]))) then
      begin
        FSaemLinks.Values[vNome] := cmSaiOutraPasta;
        vRepontou := True;
      end;
    end;
    // pacotes do RAL na IDE que a rodada nao mantem
    for vInt := 0 to Pred(vExistente.Pacotes.Count) do
    begin
      vNome := vExistente.Pacotes.Names[vInt];
      if vDesign.IndexOf(vNome) >= 0 then
        Continue;
      if FSoRuntime and (vNomes.IndexOf(vNome) >= 0) then
        FSaemIDE.Values[vNome] := cmSaiSoRuntime
      else if FSemIDE.IndexOfName(vNome) >= 0 then
        FSaemIDE.Values[vNome] := Format(cmSaiSemIDE, [FSemIDE.Values[vNome]])
      else
        FSaemIDE.Values[vNome] := Motivo(vNome);
    end;
    // o que falta: o link para estes fontes e, os de design, na lista da IDE.
    // Outros fontes registram e instalam tudo de novo
    for vInt := 0 to Pred(AInstalar.Count) do
    begin
      vPacote := TPacote(AInstalar[vInt]);
      if vCompleta or (FSaemLinks.IndexOfName(vPacote.Nome) >= 0) or
         not SameFileName(ExpandirLink(vLinks.Values[vPacote.Nome]),
                          Arquivo(vPacote)) then
        FFaltamLinks.Add(vPacote.Nome);
      if (vDesign.IndexOf(vPacote.Nome) >= 0) and
         (vCompleta or (vInstalados.IndexOf(vPacote.Nome) < 0)) then
        FFaltamIDE.Add(vPacote.Nome);
    end;

    if (FMudanca = mrNada) and
       ((FFaltamLinks.Count > 0) or (FFaltamIDE.Count > 0) or
        (FSaemLinks.Count > 0) or (FSaemIDE.Count > 0)) then
      FMudanca := mrModificar;
    // a IDE so muda reconstruindo: pacote que entra ou sai da lista dela, ou
    // fontes novos para o que ela carrega
    FReconstruir := (FFaltamIDE.Count > 0) or (FSaemIDE.Count > 0) or
                    ((vDesign.Count > 0) and (vCompleta or vRepontou));
  finally
    vDesign.Free;
    vNomes.Free;
    vInstalados.Free;
    vLinks.Free;
    vExistente.Free;
  end;
end;

function TInstalacaoLazarus.TirarDaConfiguracao: boolean;
var
  vLinks, vInstalados: TStringList;
  vInt, vPos: integer;
  vErro: string;
begin
  Result := True;
  vLinks := TStringList.Create;
  vLinks.CaseSensitive := False;
  vInstalados := TStringList.Create;
  vInstalados.CaseSensitive := False;
  try
    vLinks.Assign(FLinksAntes);
    vInstalados.Assign(FInstaladosAntes);
    for vInt := 0 to Pred(FSaemLinks.Count) do
    begin
      // o packagefiles.xml pode ter o mesmo nome duas vezes
      vPos := vLinks.IndexOfName(FSaemLinks.Names[vInt]);
      while vPos >= 0 do
      begin
        Logar(Format(cmLinkRemovido, [vLinks[vPos]]));
        vLinks.Delete(vPos);
        vPos := vLinks.IndexOfName(FSaemLinks.Names[vInt]);
      end;
    end;
    for vInt := 0 to Pred(FSaemIDE.Count) do
    begin
      vPos := vInstalados.IndexOf(FSaemIDE.Names[vInt]);
      if vPos >= 0 then
      begin
        Logar(Format(cmPacoteRemovidoLazarus, [vInstalados[vPos]]));
        vInstalados.Delete(vPos);
      end;
    end;
    if FSimular then
      Exit;
    if not (GravarLinks(FIDE.ConfigDir, vLinks, vErro) and
            GravarInstalados(FIDE.ConfigDir, vInstalados, vErro)) then
    begin
      Logar(Format(emDevolverConfiguracao, [vErro]));
      Result := False;
    end;
  finally
    vInstalados.Free;
    vLinks.Free;
  end;
end;

function TInstalacaoLazarus.TextoMudanca: string;
begin
  Result := DescreverMudanca(FMudanca, FFontesAtuais, FFontesNovas);
end;

procedure TInstalacaoLazarus.TirarSemExterno(AInstalar: TList; AFora,
  AFornecidos: TStrings);
var
  vConhecidos, vForaNomes: TStringList;
  vInt, vItem: integer;
  vPacote: TPacote;
  vMotivo: string;
begin
  vConhecidos := TStringList.Create;
  vForaNomes := TStringList.Create;
  try
    vConhecidos.CaseSensitive := False;
    vConhecidos.Sorted := True;
    vConhecidos.Duplicates := dupIgnore;
    vForaNomes.CaseSensitive := False;
    PacotesConhecidos(vConhecidos);
    if AFornecidos <> nil then
      vConhecidos.AddStrings(AFornecidos);
    // em ordem de dependencia: uma passada basta
    for vInt := 0 to Pred(AInstalar.Count) do
    begin
      vPacote := TPacote(AInstalar[vInt]);
      vMotivo := '';
      for vItem := 0 to Pred(vPacote.Externos.Count) do
        if vConhecidos.IndexOf(vPacote.Externos[vItem]) < 0 then
        begin
          vMotivo := Format(cmMotivoSemPacote, [FIDE.Nome, vPacote.Externos[vItem]]);
          Break;
        end;
      if vMotivo = '' then
        for vItem := 0 to Pred(vPacote.Internos.Count) do
          if vForaNomes.IndexOf(vPacote.Internos[vItem]) >= 0 then
          begin
            vMotivo := Format(cmDependeDeFora, [vPacote.Internos[vItem]]);
            Break;
          end;
      if vMotivo <> '' then
      begin
        vForaNomes.Add(vPacote.Nome);
        AFora.Add(vPacote.Nome + ': ' + vMotivo);
      end;
    end;
    for vInt := Pred(AInstalar.Count) downto 0 do
      if vForaNomes.IndexOf(TPacote(AInstalar[vInt]).Nome) >= 0 then
        AInstalar.Delete(vInt);
  finally
    vForaNomes.Free;
    vConhecidos.Free;
  end;
end;

procedure TInstalacaoLazarus.TirarSoDesign(AInstalar: TList; AFora: TStrings);
var
  vInt, vOutro: integer;
  vPacote: TPacote;
  vExigido: boolean;
begin
  for vInt := Pred(AInstalar.Count) downto 0 do
  begin
    vPacote := TPacote(AInstalar[vInt]);
    if vPacote.Uso <> upDesign then
      Continue;
    vExigido := False;
    for vOutro := 0 to Pred(AInstalar.Count) do
      if (vOutro <> vInt) and
         (TPacote(AInstalar[vOutro]).Internos.IndexOf(vPacote.Nome) >= 0) then
        vExigido := True;
    if vExigido then
      Continue;
    AFora.Add(vPacote.Nome + ': ' + cmForaSoRuntime);
    AInstalar.Delete(vInt);
  end;
end;

function TInstalacaoLazarus.CompilarNaCopia(APedidos, AInstalar: TList; ALinks, AAdd,
  AFora: TStrings): boolean;
var
  vCopia, vErro, vMotivo, vNome: string;
  vBusca: TSearchRec;
  vParams, vLinks, vOk, vMotivos, vFalhou: TStringList;
  vExec: TExecucao;
  vInt, vDep: integer;
  vPacote: TPacote;
  vCompilar: boolean;

  procedure ParametrosCopia;
  begin
    vParams.Clear;
    vParams.Add('--primary-config-path=' + ExcludeTrailingPathDelimiter(vCopia));
    vParams.Add('--lazarusdir=' + ExcludeTrailingPathDelimiter(FIDE.RootDir));
  end;

begin
  Result := True;
  if (FIDE.ConfigDir = '') or (AInstalar.Count = 0) then
    Exit;
  // uma pasta por IDE: duas rodadas seguidas nao se misturam
  vCopia := PastaPreparo('lazarus-' + IntToHex(HashTexto(LowerCase(FIDE.RootDir)), 8)) +
            'config' + PathDelim;
  Logar(Format(cmCompilandoNaCopia, [ExcludeTrailingPathDelimiter(vCopia)]));
  vParams := TStringList.Create;
  vLinks := TStringList.Create;
  vOk := TStringList.Create;
  vOk.CaseSensitive := False;
  vMotivos := TStringList.Create;
  vMotivos.CaseSensitive := False;
  vFalhou := TStringList.Create;
  vFalhou.CaseSensitive := False;
  try
    // a copia: so os arquivos da configuracao (os .xml), nao as pastas (o OPM
    // guarda pacotes inteiros ali, e eles continuam onde os links apontam)
    if DirectoryExists(vCopia) then
      ApagarPasta(vCopia);
    if not ForceDirectories(vCopia) then
    begin
      FMotivoNadaMudou := Format(emCopiaConfiguracao, [vCopia]);
      Exit(False);
    end;
    if FindFirst(FIDE.ConfigDir + AllFilesMask, faAnyFile, vBusca) = 0 then
    try
      repeat
        if (vBusca.Attr and faDirectory) = 0 then
          CopiarArquivo(FIDE.ConfigDir + vBusca.Name, vCopia + vBusca.Name);
      until FindNext(vBusca) <> 0;
    finally
      SysUtils.FindClose(vBusca);
    end;
    // a copia ja sem os links que saem (a versao anterior em outra pasta)
    if FSaemLinks.Count > 0 then
    begin
      LerLinks(vCopia, vLinks);
      for vInt := 0 to Pred(FSaemLinks.Count) do
        while vLinks.IndexOfName(FSaemLinks.Names[vInt]) >= 0 do
          vLinks.Delete(vLinks.IndexOfName(FSaemLinks.Names[vInt]));
      GravarLinks(vCopia, vLinks, vErro);
    end;

    vExec := TExecucao.Create;
    try
      vExec.Executavel := FIDE.BuildFile;
      vExec.Log := FLog;
      // 1. os links, como na configuracao verdadeira
      if ALinks.Count > 0 then
      begin
        ParametrosCopia;
        vParams.Add('--add-package-link');
        vParams.AddStrings(ALinks);
        vExec.Parametros.Assign(vParams);
        if not vExec.Executar then
        begin
          vMotivo := PrimeiroErroFPC(vExec.Saida);
          if vMotivo = '' then
            vMotivo := Format(emLazbuildCodigo, [vExec.CodigoSaida]);
          FMotivoNadaMudou := vMotivo;
          Exit(False);
        end;
      end;

      // 2. cada pacote do RAL, na ordem: o que depende de um que falhou nem
      // e tentado
      for vInt := 0 to Pred(AInstalar.Count) do
      begin
        vPacote := TPacote(AInstalar[vInt]);
        vNome := vPacote.Nome;
        // com os mesmos fontes, so o que muda e compilado
        vCompilar := MudancaCompleta(FMudanca) or
                     (FFaltamLinks.IndexOf(vNome) >= 0) or
                     (FFaltamIDE.IndexOf(vNome) >= 0);
        vMotivo := '';
        for vDep := 0 to Pred(vPacote.Internos.Count) do
          if vFalhou.IndexOf(vPacote.Internos[vDep]) >= 0 then
          begin
            vMotivo := Format(cmDependeDeFora, [vPacote.Internos[vDep]]);
            Break;
          end;
        if (vMotivo = '') and vCompilar then
        begin
          Logar(Format(cmCompilandoPacoteLazarus, [vNome]));
          ParametrosCopia;
          vParams.Add(Arquivo(vPacote));
          vExec.Parametros.Assign(vParams);
          if not vExec.Executar then
          begin
            vMotivo := PrimeiroErroFPC(vExec.Saida);
            if vMotivo = '' then
              vMotivo := Format(emLazbuildCodigo, [vExec.CodigoSaida]);
            FFalhas.AdicionarCompilacao(vNome, vExec.Saida, DescricaoDependencias(vPacote));
          end;
        end;
        if vMotivo = '' then
          vOk.Add(vNome)
        else
        begin
          vFalhou.Add(vNome);
          vMotivos.Values[vNome] := vMotivo;
          Logar(Format(cmFicaDeForaLinha, [vNome + ': ' + vMotivo]));
        end;
      end;
    finally
      vExec.Free;
    end;

    // 3. o conjunto funcional: sem ele a configuracao verdadeira nem e tocada
    for vInt := 0 to Pred(AFora.Count) do
      if Pos(': ', AFora[vInt]) > 0 then
        vMotivos.Values[Copy(AFora[vInt], 1, Pos(': ', AFora[vInt]) - 1)] :=
          Copy(AFora[vInt], Pos(': ', AFora[vInt]) + 2, MaxInt);
    vMotivo := FaltaConjunto(APedidos, vOk, vMotivos, not FSoRuntime);
    if vMotivo <> '' then
    begin
      FMotivoNadaMudou := vMotivo;
      Exit(False);
    end;

    // 4. o opcional que falhou fica de fora, sozinho
    for vInt := Pred(AInstalar.Count) downto 0 do
    begin
      vPacote := TPacote(AInstalar[vInt]);
      if vFalhou.IndexOf(vPacote.Nome) < 0 then
        Continue;
      AFora.Add(vPacote.Nome + ': ' + vMotivos.Values[vPacote.Nome]);
      if ALinks.IndexOf(Arquivo(vPacote)) >= 0 then
        ALinks.Delete(ALinks.IndexOf(Arquivo(vPacote)));
      if AAdd.IndexOf(Arquivo(vPacote)) >= 0 then
        AAdd.Delete(AAdd.IndexOf(Arquivo(vPacote)));
      if FFaltamIDE.IndexOf(vPacote.Nome) >= 0 then
        FFaltamIDE.Delete(FFaltamIDE.IndexOf(vPacote.Nome));
      if FFaltamLinks.IndexOf(vPacote.Nome) >= 0 then
        FFaltamLinks.Delete(FFaltamLinks.IndexOf(vPacote.Nome));
      AInstalar.Delete(vInt);
    end;
  finally
    vFalhou.Free;
    vMotivos.Free;
    vOk.Free;
    vLinks.Free;
    vParams.Free;
    if DirectoryExists(ExcludeTrailingPathDelimiter(ExtractFileDir(
         ExcludeTrailingPathDelimiter(vCopia)))) then
      ApagarPasta(ExtractFileDir(ExcludeTrailingPathDelimiter(vCopia)));
  end;
end;

procedure TInstalacaoLazarus.Separar(ALista, AInstalar: TList; AFora: TStrings);
var
  vInt, vDep: integer;
  vPacote: TPacote;
  vMotivo: string;
  vForaNomes: TStringList;
begin
  AInstalar.Clear;
  AFora.Clear;
  vForaNomes := TStringList.Create;
  try
    vForaNomes.CaseSensitive := False;
    for vInt := 0 to Pred(ALista.Count) do
    begin
      vPacote := TPacote(ALista[vInt]);
      vMotivo := '';
      // de uma origem que baixa os submodulos (o zip da versao), ausente
      // quer dizer "ainda nao baixado"
      if (vPacote.SubmodulosAusentes.Count > 0) and
         not FCatalogo.Origem.BaixaSubmodulos then
        vMotivo := Format(cmSubmoduloAusente, [vPacote.SubmodulosAusentes.CommaText])
      else if vPacote.FontesAusentes.Count > 0 then
        vMotivo := Format(cmFonteAusente, [vPacote.FontesAusentes[0]])
      else
        for vDep := 0 to Pred(vPacote.Internos.Count) do
          if vForaNomes.IndexOf(vPacote.Internos[vDep]) >= 0 then
          begin
            vMotivo := Format(cmDependeDeFora, [vPacote.Internos[vDep]]);
            Break;
          end;

      // F6: faixa do manifesto, dependencia sem versao para este FPC
      if vMotivo = '' then
        vMotivo := Compat.Motivo(vPacote, FIDE);

      if vMotivo = '' then
        AInstalar.Add(vPacote)
      else
      begin
        vForaNomes.Add(vPacote.Nome);
        AFora.Add(vPacote.Nome + ': ' + vMotivo);
      end;
    end;
  finally
    vForaNomes.Free;
  end;
end;

procedure TInstalacaoLazarus.PacotesConhecidos(AConhecidos: TStrings);
var
  vRegex: TRegExpr;
  vLinhas: TStringList;
  vBusca: TSearchRec;
  vNome, vArquivo: string;
  vInt, vPos: integer;
begin
  vLinhas := TStringList.Create;
  try
    // os que vem com o Lazarus: packager/globallinks/<nome>-<versao>.lpl
    if FindFirst(FIDE.RootDir + 'packager' + PathDelim + 'globallinks' + PathDelim +
                 '*.lpl', faAnyFile, vBusca) = 0 then
    try
      repeat
        vNome := ChangeFileExt(vBusca.Name, '');
        vPos := RPos('-', vNome);
        if vPos > 0 then
          vNome := Copy(vNome, 1, vPos - 1);
        AConhecidos.Add(vNome);
      until FindNext(vBusca) <> 0;
    finally
      SysUtils.FindClose(vBusca);
    end;

    // os que o usuario registrou (OPM, --add-package-link): packagefiles.xml.
    // Link para um .lpk que nao existe mais (pasta apagada, drive desmontado)
    // nao conta: a IDE nao consegue compilar o pacote
    vArquivo := FIDE.ConfigDir + 'packagefiles.xml';
    if (FIDE.ConfigDir <> '') and FileExists(vArquivo) then
    begin
      vLinhas.LoadFromFile(vArquivo);
      vRegex := TRegExpr.Create('<Name Value="([^"]+)"/>.*?<Filename Value="([^"]+)"/>');
      try
        vRegex.ModifierS := True;
        if vRegex.Exec(vLinhas.Text) then
          repeat
            vNome := StringReplace(vRegex.Match[2], '$(LazarusDir)',
              ExcludeTrailingPathDelimiter(FIDE.RootDir), [rfReplaceAll, rfIgnoreCase]);
            if FileExists(SetDirSeparators(vNome)) then
              AConhecidos.Add(vRegex.Match[1]);
          until not vRegex.ExecNext;
      finally
        vRegex.Free;
      end;
    end;
  finally
    vLinhas.Free;
  end;
end;

function TInstalacaoLazarus.DependenciaInstalada(AReceita: TReceita): string;
var
  vConhecidos: TStringList;
  vInt: integer;
  vVersao, vMotivo, vRevisao, vArquivoRevisao: string;
begin
  Result := '';
  if not AReceita.Lazarus.Existe then
    Exit;
  vConhecidos := TStringList.Create;
  try
    vConhecidos.CaseSensitive := False;
    PacotesConhecidos(vConhecidos);
    for vInt := 0 to Pred(AReceita.Lazarus.Deteccao.Count) do
      if (AReceita.Lazarus.Deteccao.Names[vInt] = 'pacote') and
         (vConhecidos.IndexOf(AReceita.Lazarus.Deteccao.ValueFromIndex[vInt]) >= 0) then
      begin
        Result := Format(cmPacoteJaRegistrado,
                         [AReceita.Lazarus.Deteccao.ValueFromIndex[vInt]]);
        Break;
      end;
  finally
    vConhecidos.Free;
  end;
  if Result = '' then
    Exit;
  // a versao do RAL pode exigir um commit exato (o mORMot2 do 2.0): a copia
  // que a IDE ja tem so serve se for esse. Senao a certa e baixada, e o link
  // do pacote passa a apontar para ela (a copia antiga nao e tocada)
  vVersao := VersaoDependencia(AReceita, vMotivo);
  vRevisao := RevisaoDependencia(AReceita, vArquivoRevisao);
  if (vMotivo = '') and
     not DependenciaServe(AReceita.Nome, PastaDependencia(AReceita), vVersao, vMotivo,
                          vRevisao, vArquivoRevisao) then
  begin
    Logar(vMotivo);
    Result := '';
  end;
end;

procedure TInstalacaoLazarus.TirarForaDaIDE(AFora: TStrings);
var
  vInstalados: TStringList;
  vInt: integer;
  vNome: string;
begin
  if AFora.Count = 0 then
    Exit;
  vInstalados := TStringList.Create;
  vInstalados.CaseSensitive := False;
  try
    LerInstalados(FIDE.ConfigDir, vInstalados);
    for vInt := 0 to Pred(AFora.Count) do
    begin
      vNome := Trim(Copy(AFora[vInt], 1, Pos(':', AFora[vInt]) - 1));
      if (vNome <> '') and (vInstalados.IndexOf(vNome) >= 0) and
         (FSaemIDE.IndexOfName(vNome) < 0) then
      begin
        FSaemIDE.Values[vNome] := cmSaiFicaDeFora;
        FReconstruir := True;
        if FMudanca = mrNada then
          FMudanca := mrModificar;
      end;
    end;
  finally
    vInstalados.Free;
  end;
end;

procedure TInstalacaoLazarus.PrepararDependencias(AInstalar: TList; ALinks, AAdd,
  AFornecidos, AFora: TStrings);
var
  vExigidas, vFaltando, vForaNomes, vNomes: TStringList;
  vInt, vAcao, vRec, vDep: integer;
  vReceita: TReceita;
  vRaiz, vOnde, vMotivo, vArquivo, vVersao, vMotivoVersao, vNomePacote: string;
  vPacote: TPacote;
  vLinksAtuais: TStringList;
  vLink: integer;
begin
  if FReceitas = nil then
    Exit;
  vLinksAtuais := TStringList.Create;
  vLinksAtuais.CaseSensitive := False;
  LerLinks(FIDE.ConfigDir, vLinksAtuais);
  vExigidas := TStringList.Create;
  vFaltando := TStringList.Create;
  vForaNomes := TStringList.Create;
  vForaNomes.CaseSensitive := False;
  // so o que sobrou da separacao (fonte ausente, compatibilidade)
  vNomes := TStringList.Create;
  vNomes.CaseSensitive := False;
  try
    for vInt := 0 to Pred(AInstalar.Count) do
      vNomes.Add(TPacote(AInstalar[vInt]).Nome);
    FReceitas.Exigidas(FCatalogo, tpLazarus, vNomes, vExigidas);
    for vInt := 0 to Pred(vExigidas.Count) do
    begin
      vReceita := TReceita(vExigidas.Objects[vInt]);
      Logar(Format(cmDependenciaPara, [vReceita.Nome, vExigidas[vInt]]));
      vVersao := VersaoDependencia(vReceita, vMotivoVersao);
      vRaiz := '';
      if vMotivoVersao = '' then
        vRaiz := FPastasDependencias.Values[ChaveDependencia(vReceita.Nome, vVersao)];
      vOnde := '';
      if not (FIgnorarExistentes and (vRaiz <> '')) then
        vOnde := DependenciaInstalada(vReceita);
      if vOnde <> '' then
      begin
        Logar(Format(cmDepJaInstalada, [vOnde]));
        // o recibo diz que ela foi encontrada: desinstalar nao a leva junto
        FDepsRecibo.Values[vReceita.Nome] := 'encontrada|' + vOnde;
        Continue;
      end;

      vMotivo := '';
      if vReceita.Pago then
        vMotivo := Format(cmDepComercial, [vReceita.Nome, vReceita.Site])
      else if vMotivoVersao <> '' then
        vMotivo := vMotivoVersao
      else if vRaiz = '' then
        vMotivo := Format(cmDepNaoBaixada, [vReceita.Nome, vVersao])
      else
        for vAcao := 0 to Pred(vReceita.Lazarus.Acoes.Count) do
          if vReceita.Lazarus.Acao(vAcao).Tipo = taLpk then
          begin
            vArquivo := ExpandirRaiz('{raiz}/' + vReceita.Lazarus.Acao(vAcao).Arquivo,
                                     vRaiz);
            if not FileExists(vArquivo) then
            begin
              vMotivo := Format(cmLpkNaoExiste, [vReceita.Nome, vArquivo]);
              Break;
            end;
            ALinks.Add(vArquivo);
            // o link de outra copia do mesmo pacote (o mORMot2 do RAL 1.x) sai
            // da configuracao: dois links com o nome, e a IDE ficaria com a
            // copia velha. So o link sai, a pasta do usuario nao e tocada
            vNomePacote := ChangeFileExt(ExtractFileName(vArquivo), '');
            for vLink := 0 to Pred(vLinksAtuais.Count) do
              if SameText(vLinksAtuais.Names[vLink], vNomePacote) and
                 not SameFileName(ExpandirLink(vLinksAtuais.ValueFromIndex[vLink]),
                                  vArquivo) then
                FSaemLinks.Values[vNomePacote] := cmSaiOutraPasta;
            if vReceita.Lazarus.Acao(vAcao).Instalar then
              AAdd.Add(vArquivo);
          end
          // F20: as DLLs de tempo de execucao vao para <instalacao>/redist
          else if (vReceita.Lazarus.Acao(vAcao).Tipo = taCopiarArquivo) and
                  not FSimular then
            CopiarArquivosDep(vReceita, vReceita.Lazarus.Acao(vAcao), FIDE, vRaiz,
                              PastaRedistDe(vRaiz, FPastaRedist), nil, FLog, FRedist);

      if vMotivo = '' then
      begin
        Logar(Format(cmDepInstalandoDe, [vRaiz]));
        AFornecidos.AddStrings(vReceita.Lazarus.FornecePacotes);
        FDepsRecibo.Values[vReceita.Nome] := 'instalada|' + vRaiz + ' (' + vVersao +
                                             ')';
      end
      else
      begin
        Logar('  ' + vMotivo);
        vFaltando.AddObject(vMotivo, vReceita);
      end;
    end;

    // quem precisava do que faltou fica de fora, e quem depende dele tambem
    for vInt := 0 to Pred(AInstalar.Count) do
    begin
      vPacote := TPacote(AInstalar[vInt]);
      vMotivo := '';
      for vRec := 0 to Pred(vFaltando.Count) do
        if TReceita(vFaltando.Objects[vRec]).Atende(vPacote) then
          vMotivo := vFaltando[vRec];
      if vMotivo = '' then
        for vDep := 0 to Pred(vPacote.Internos.Count) do
          if vForaNomes.IndexOf(vPacote.Internos[vDep]) >= 0 then
            vMotivo := Format(cmDependeDeFora, [vPacote.Internos[vDep]]);
      if vMotivo <> '' then
      begin
        vForaNomes.Add(vPacote.Nome);
        AFora.Add(vPacote.Nome + ': ' + vMotivo);
      end;
    end;
    for vInt := Pred(AInstalar.Count) downto 0 do
      if vForaNomes.IndexOf(TPacote(AInstalar[vInt]).Nome) >= 0 then
        AInstalar.Delete(vInt);
  finally
    vNomes.Free;
    vLinksAtuais.Free;
    vForaNomes.Free;
    vFaltando.Free;
    vExigidas.Free;
  end;
end;


function TInstalacaoLazarus.Plano: string;
var
  vLista, vInstalar, vCopia: TList;
  vFora, vPlano, vExternos, vExigidas, vFornecidos: TStringList;
  vInt, vAcao: integer;
  vDepNaIDE: boolean;
  vPacote: TPacote;
  vReceita: TReceita;
  vRaiz, vOnde, vVersao, vMotivo: string;
  vNomes: TStringList;
begin
  vLista := TList.Create;
  vInstalar := TList.Create;
  vFora := TStringList.Create;
  vPlano := TStringList.Create;
  vExternos := TStringList.Create;
  vExigidas := TStringList.Create;
  vFornecidos := TStringList.Create;
  vDepNaIDE := False;
  try
    IncluirInstalados;
    FCatalogo.Fechamento(tpLazarus, FPacotes, vLista);
    Separar(vLista, vInstalar, vFora);
    // F18: so runtime deixa de fora o que so serve a IDE
    if FSoRuntime then
      TirarSoDesign(vInstalar, vFora);
    // o que a IDE ja tem decide o que a rodada faz
    Analisar(vInstalar, vFora);

    vPlano.Add(FIDE.Nome + '  (' + ExcludeTrailingPathDelimiter(FIDE.RootDir) + ')');
    if FIDE.ConfigDir <> '' then
      vPlano.Add(Format(cmPlanoConfiguracao, [FIDE.ConfigDir]));
    vPlano.Add('  ' + TextoMudanca);
    if FMudanca = mrNada then
      Exit(vPlano.Text);
    if FSoRuntime then
      vPlano.Add(cmPlanoSoRuntimeLazarus);
    // F14: compila antes numa copia da configuracao
    vPlano.Add(Format(cmPlanoConjuntoCopia,
                      [DescreverConjunto(vLista, not FSoRuntime)]));
    vPlano.Add(cmPlanoPacotes);
    for vInt := 0 to Pred(vInstalar.Count) do
    begin
      vPacote := TPacote(vInstalar[vInt]);
      if FFaltamIDE.IndexOf(vPacote.Nome) >= 0 then
        vPlano.Add(Format(cmPlanoInstalarNaIDE, [vPacote.Nome]))
      else if FFaltamLinks.IndexOf(vPacote.Nome) >= 0 then
      begin
        if FSemIDE.IndexOfName(vPacote.Nome) >= 0 then
          vPlano.Add(Format(cmPlanoSoRegistrarSemIDE,
                            [vPacote.Nome, FSemIDE.Values[vPacote.Nome]]))
        else
          vPlano.Add(Format(cmPlanoSoRegistrar, [vPacote.Nome]));
      end
      else
        vPlano.Add(Format(cmPlanoJaInstalado, [vPacote.Nome]));
    end;
    for vInt := 0 to Pred(vFora.Count) do
      vPlano.Add(Format(cmPlanoFicaDeForaLinha, [vFora[vInt]]));
    for vInt := 0 to Pred(FSaemIDE.Count) do
      vPlano.Add(Format(cmPlanoSaiDaIDE,
                        [FSaemIDE.Names[vInt], FSaemIDE.ValueFromIndex[vInt]]));
    for vInt := 0 to Pred(FSaemLinks.Count) do
      if FSaemIDE.IndexOfName(FSaemLinks.Names[vInt]) < 0 then
        vPlano.Add(Format(cmPlanoTirarLink,
                          [FSaemLinks.Names[vInt], FSaemLinks.ValueFromIndex[vInt]]));

    // dependencias de terceiros: o que ja esta, o que entra e o que falta
    vFornecidos.Clear;
    if FReceitas <> nil then
    begin
      vNomes := TStringList.Create;
      try
        for vInt := 0 to Pred(vInstalar.Count) do
          vNomes.Add(TPacote(vInstalar[vInt]).Nome);
        FReceitas.Exigidas(FCatalogo, tpLazarus, vNomes, vExigidas);
      finally
        vNomes.Free;
      end;
      for vInt := 0 to Pred(vExigidas.Count) do
      begin
        vReceita := TReceita(vExigidas.Objects[vInt]);
        vVersao := VersaoDependencia(vReceita, vMotivo);
        vRaiz := '';
        if vMotivo = '' then
          vRaiz := FPastasDependencias.Values[ChaveDependencia(vReceita.Nome, vVersao)];
        vOnde := '';
        if not (FIgnorarExistentes and (vRaiz <> '')) then
          vOnde := DependenciaInstalada(vReceita);
        if vOnde <> '' then
          vPlano.Add(Format(cmPlanoDepJaInstalada,
                            [vReceita.Nome, vExigidas[vInt], vOnde]))
        else if (vRaiz <> '') and not vReceita.Pago and
                (vReceita.Lazarus.Acoes.Count > 0) then
        begin
          vPlano.Add(Format(cmPlanoDepInstalar,
                            [vReceita.Nome, vVersao, vExigidas[vInt], vRaiz]));
          vFornecidos.AddStrings(vReceita.Lazarus.FornecePacotes);
          for vAcao := 0 to Pred(vReceita.Lazarus.Acoes.Count) do
            if (vReceita.Lazarus.Acao(vAcao).Tipo = taLpk) and
               vReceita.Lazarus.Acao(vAcao).Instalar then
              vDepNaIDE := True;
        end
        else
          vPlano.Add(Format(cmPlanoDepFalta,
                            [vReceita.Nome, vExigidas[vInt], vExigidas[vInt]]));
      end;
    end;

    // F15: o que exige um pacote que a IDE nao tem fica de fora (nao e mais
    // so um aviso)
    vExternos.Clear;
    vCopia := TList.Create;
    try
      vCopia.Assign(vInstalar);
      TirarSemExterno(vCopia, vExternos, vFornecidos);
      for vInt := 0 to Pred(vExternos.Count) do
        vPlano.Add(Format(cmPlanoFicaDeForaLinha, [vExternos[vInt]]));
    finally
      vCopia.Free;
    end;
    if FConstruirIDE and (FReconstruir or vDepNaIDE) and not FSoRuntime then
      vPlano.Add(cmPlanoReconstroi);
    Result := vPlano.Text;
  finally
    vFornecidos.Free;
    vExigidas.Free;
    vExternos.Free;
    vPlano.Free;
    vFora.Free;
    vInstalar.Free;
    vLista.Free;
  end;
end;

procedure TInstalacaoLazarus.Reverter;
var
  vLinks, vInstalados, vLinksDepois, vInstaladosDepois: TStringList;
  vErro: string;
begin
  if FSimular then
    Exit;
  vLinks := TStringList.Create;
  vInstalados := TStringList.Create;
  vLinksDepois := TStringList.Create;
  vInstaladosDepois := TStringList.Create;
  try
    LerLinks(FIDE.ConfigDir, vLinksDepois);
    LerInstalados(FIDE.ConfigDir, vInstaladosDepois);
    vLinks.Assign(vLinksDepois);
    vInstalados.Assign(vInstaladosDepois);
    DesfazerMudanca(vLinks, FLinksAntes, vLinksDepois, True);
    DesfazerMudanca(vInstalados, FInstaladosAntes, vInstaladosDepois, False);
    if GravarLinks(FIDE.ConfigDir, vLinks, vErro) and
       GravarInstalados(FIDE.ConfigDir, vInstalados, vErro) then
      Logar(cmConfiguracaoDevolvida)
    else
      Logar(Format(emDevolverConfiguracao, [vErro]));
  finally
    vInstaladosDepois.Free;
    vLinksDepois.Free;
    vInstalados.Free;
    vLinks.Free;
  end;
end;

function TInstalacaoLazarus.SalvarRecibo(AInstalar: TList;
  AReconstruiu: boolean): string;
var
  vRaiz, vIDE, vRAL, vLaz, vObj: TJSONObject;
  vLista: TJSONArray;
  vDepois: TStringList;
  vInt: integer;
  vArquivo: TStringList;
  vRepo, vVersao, vCommit: string;

begin
  vRaiz := TJSONObject.Create;
  vDepois := TStringList.Create;
  try
    vRaiz.Add('instalador', 'RALInstaller');
    vRaiz.Add('data', FormatDateTime('yyyy"-"mm"-"dd"T"hh":"nn":"ss', Now));
    vIDE := TJSONObject.Create;
    vIDE.Add('tipo', 'lazarus');
    vIDE.Add('nome', FIDE.Nome);
    vIDE.Add('versao', FIDE.Versao);
    vIDE.Add('fpc', FIDE.VersaoCompilador);
    vIDE.Add('raiz', FIDE.RootDir);
    vIDE.Add('config', FIDE.ConfigDir);
    vIDE.Add('lazbuild', FIDE.BuildFile);
    vRaiz.Add('ide', vIDE);

    vRaiz.Add('fontes', FRaizFontes);
    LerMarca(FRaizFontes, vRepo, vVersao, vCommit);
    vRAL := TJSONObject.Create;
    vRAL.Add('repositorio', vRepo);
    vRAL.Add('versao', vVersao);
    vRAL.Add('commit', vCommit);
    vRaiz.Add('ral', vRAL);

    vLista := TJSONArray.Create;
    for vInt := 0 to Pred(AInstalar.Count) do
      vLista.Add(TPacote(AInstalar[vInt]).Nome);
    vRaiz.Add('pacotes', vLista);

    // o que o instalador instalou e o que ele so encontrou: desinstalar nao
    // leva junto a dependencia que ja era do usuario
    vLista := TJSONArray.Create;
    for vInt := 0 to Pred(FDepsRecibo.Count) do
    begin
      vObj := TJSONObject.Create;
      vObj.Add('nome', FDepsRecibo.Names[vInt]);
      vObj.Add('origem', Copy(FDepsRecibo.ValueFromIndex[vInt], 1,
                              Pos('|', FDepsRecibo.ValueFromIndex[vInt]) - 1));
      vObj.Add('onde', Copy(FDepsRecibo.ValueFromIndex[vInt],
                            Pos('|', FDepsRecibo.ValueFromIndex[vInt]) + 1, MaxInt));
      vLista.Add(vObj);
    end;
    vRaiz.Add('dependencias', vLista);
    vRaiz.Add('reconstruiu-ide', AReconstruiu);
    // F18: so runtime (so os links) ou com a IDE
    if FSoRuntime then
      vRaiz.Add('modo', 'runtime')
    else
      vRaiz.Add('modo', 'design');
    // F20: o que as receitas copiaram para junto dos executaveis do usuario
    vLista := TJSONArray.Create;
    for vInt := 0 to Pred(FRedist.Count) do
      vLista.Add(Copy(FRedist[vInt], Pos(': ', FRedist[vInt]) + 2, MaxInt));
    vRaiz.Add('redist', vLista);

    vLaz := TJSONObject.Create;
    vLaz.Add('links-antes', ObjetoDe(FLinksAntes));
    LerLinks(FIDE.ConfigDir, vDepois);
    vLaz.Add('links-depois', ObjetoDe(vDepois));
    vLaz.Add('instalados-antes', ListaDe(FInstaladosAntes));
    LerInstalados(FIDE.ConfigDir, vDepois);
    vLaz.Add('instalados-depois', ListaDe(vDepois));
    vRaiz.Add('lazarus', vLaz);

    ForceDirectories(FPastaRecibos);
    Result := ArquivoReciboLivre(FPastaRecibos, Format('lazarus-%s-%s',
      [ReplaceStr(FIDE.Versao, '.', '_'), FormatDateTime('yyyymmdd-hhnnss', Now)]));
    vArquivo := TStringList.Create;
    try
      vArquivo.Text := vRaiz.FormatJSON;
      vArquivo.SaveToFile(Result);
    finally
      vArquivo.Free;
    end;
  finally
    vDepois.Free;
    vRaiz.Free;
  end;
end;

function TInstalacaoLazarus.Executar: boolean;
var
  vLista, vInstalar: TList;
  vFora, vLinks, vAdd, vDesconhecidos, vFornecidos: TStringList;
  vInt: integer;
  vPacote: TPacote;
  vEstado: string;
  vReconstruir: boolean;
begin
  Result := False;
  FRelatorio.Clear;
  FFalhas.Limpar;
  // avisos do compilador sobre as fontes da propria IDE nao interessam
  AcrescentarRaizDeRuido(FIDE.RootDir);
  FAvisos.Clear;
  FNadaMudou := False;
  FMotivoNadaMudou := '';
  FRedist.Clear;

  if FRaizFontes = '' then
  begin
    Logar(emInstalarSemFontes);
    Exit;
  end;
  if not FileExists(FIDE.BuildFile) then
  begin
    Logar(Format(emLazbuildAusente, [FIDE.BuildFile]));
    Exit;
  end;
  FRecibo := '';
  FDepsRecibo.Clear;

  vLista := TList.Create;
  vInstalar := TList.Create;
  vFora := TStringList.Create;
  vLinks := TStringList.Create;
  vAdd := TStringList.Create;
  vDesconhecidos := TStringList.Create;
  vFornecidos := TStringList.Create;
  try
    IncluirInstalados;
    FCatalogo.Fechamento(tpLazarus, FPacotes, vLista, vDesconhecidos);
    if vDesconhecidos.Count > 0 then
    begin
      Logar(Format(emPacotesDesconhecidos, [vDesconhecidos.CommaText]));
      Exit;
    end;

    Separar(vLista, vInstalar, vFora);
    // F18: so runtime deixa de fora o que so serve a IDE
    if FSoRuntime then
      TirarSoDesign(vInstalar, vFora);

    // o que a IDE ja tem: com os mesmos fontes e pacotes nao ha o que fazer,
    // nem reconstruir a IDE
    Analisar(vInstalar, vFora);
    Logar(Format(cmSituacao, [TextoMudanca]));
    if FMudanca = mrNada then
    begin
      FRelatorio.Add(TextoMudanca);
      Exit(True);
    end;
    // F10: daqui em diante a configuracao muda; com a IDE aberta, ela a
    // regrava ao fechar e a instalacao se perde
    if FExigirIDEFechada and not FSimular and
       ProgramaEmExecucao(ExecutaveisLazarus, FIDE.RootDir) then
    begin
      Logar(Format(emLazarusAberto, [FIDE.Nome]));
      Exit;
    end;

    // F7: os .lpk das dependencias vem antes dos do RAL, na mesma chamada do
    // lazbuild — continua havendo um --build-ide so
    PrepararDependencias(vInstalar, vLinks, vAdd, vFornecidos, vFora);

    // F15: o que exige um pacote que a IDE nao tem (e nenhuma dependencia
    // desta rodada traz) fica de fora, com o motivo
    TirarSemExterno(vInstalar, vFora, vFornecidos);
    for vInt := 0 to Pred(vFora.Count) do
    begin
      Logar(Format(cmFicaDeForaLinha, [vFora[vInt]]));
      FAvisos.Add(vFora[vInt]);
    end;
    // o que ficou de fora nao pode continuar na lista da IDE: o RAL antigo
    // (1.x) que a IDE carrega, sem o link, faria o --build-ide abortar com
    // "Unable to open the package"
    TirarForaDaIDE(vFora);
    if vInstalar.Count = 0 then
    begin
      Logar(cmNadaAInstalarLazarus);
      Exit;
    end;

    // do RAL, so o que falta: com outros fontes, tudo
    for vInt := 0 to Pred(vInstalar.Count) do
    begin
      vPacote := TPacote(vInstalar[vInt]);
      if FFaltamLinks.IndexOf(vPacote.Nome) >= 0 then
        vLinks.Add(Arquivo(vPacote));
      if FFaltamIDE.IndexOf(vPacote.Nome) >= 0 then
        vAdd.Add(Arquivo(vPacote));
    end;

    // F14: tudo compila antes numa copia da configuracao; a verdadeira so muda
    // se o que compilou fecha um RAL que funciona
    if not FSimular and not CompilarNaCopia(vLista, vInstalar, vLinks, vAdd, vFora) then
    begin
      FNadaMudou := True;
      Logar(Format(cmNadaMudou, [FMotivoNadaMudou]));
      FRelatorio.Insert(0, Format(cmNadaMudou, [FMotivoNadaMudou]));
      Exit(False);
    end;

    Result := True;

    // F10: as duas listas da configuracao antes de mexer: e o que o recibo
    // guarda, e para onde a configuracao volta se o lazbuild falhar no meio
    LerLinks(FIDE.ConfigDir, FLinksAntes);
    LerInstalados(FIDE.ConfigDir, FInstaladosAntes);

    // 0. o RAL que a rodada nao mantem (e o link para a versao anterior) sai
    // da configuracao antes que o lazbuild a leia
    if (FSaemLinks.Count > 0) or (FSaemIDE.Count > 0) then
      if not TirarDaConfiguracao then
      begin
        Reverter;
        Exit(False);
      end;

    // 1. todos conhecidos pela IDE
    if vLinks.Count > 0 then
    begin
      vDesconhecidos.Clear;
      ParametrosBase(vDesconhecidos);
      vDesconhecidos.Add('--add-package-link');
      vDesconhecidos.AddStrings(vLinks);
      if not Lazbuild(vDesconhecidos) then
      begin
        Logar(emLazbuildRegistrar);
        Reverter;
        Exit(False);
      end;
    end;

    // 2. os de design na lista de instalados
    if vAdd.Count > 0 then
    begin
      vDesconhecidos.Clear;
      ParametrosBase(vDesconhecidos);
      vDesconhecidos.Add('--add-package');
      vDesconhecidos.AddStrings(vAdd);
      if not Lazbuild(vDesconhecidos) then
      begin
        Logar(emLazbuildMarcar);
        Reverter;
        Exit(False);
      end;
    end;

    // 3. uma reconstrucao so, e so quando a IDE muda. Falhou: o executavel
    // da IDE continua o de antes, e a configuracao volta ao que era — sem
    // isso a IDE abriria pedindo para reconstruir com os pacotes que nao
    // compilam
    vReconstruir := FReconstruir or (vAdd.Count > 0);
    if FConstruirIDE and vReconstruir then
    begin
      vDesconhecidos.Clear;
      ParametrosBase(vDesconhecidos);
      vDesconhecidos.Add('--build-ide=');
      if not Lazbuild(vDesconhecidos) then
      begin
        // falhou no link por causa de uma biblioteca que a IDE nao tem: refaz
        // sem os pacotes que a puxam, que ficam so registrados
        if not RefazerSemCulpados(vAdd, vInstalar) then
        begin
          Logar(emLazbuildReconstruir);
          Reverter;
          Result := False;
        end;
      end;
    end;

    // 4. recibo: so do que ficou na configuracao
    if Result and not FSimular then
      try
        FRecibo := SalvarRecibo(vInstalar, FConstruirIDE and vReconstruir);
        Logar(Format(cmRecibo, [FRecibo]));
      except
        on E: Exception do
          FAvisos.Add(Format(emGravarRecibo, [E.Message]));
      end;

    for vInt := 0 to Pred(vInstalar.Count) do
    begin
      vPacote := TPacote(vInstalar[vInt]);
      if not Result and (FRecibo = '') then
        vEstado := cmLazarusNaoInstalado
      else if vAdd.IndexOf(Arquivo(vPacote)) >= 0 then
        vEstado := IfThen(Result and FConstruirIDE, cmLazarusInstalado, cmLazarusMarcado)
      else if vLinks.IndexOf(Arquivo(vPacote)) >= 0 then
        vEstado := cmLazarusRegistrado
      else
        vEstado := cmLazarusJaInstalado;
      FRelatorio.Add(Format('%-24s %s', [vPacote.Nome, vEstado]));
    end;
    for vInt := 0 to Pred(FSaemIDE.Count) do
      FRelatorio.Add(Format(cmPlanoSaiDaIDE,
                            [FSaemIDE.Names[vInt], FSaemIDE.ValueFromIndex[vInt]]));
    for vInt := 0 to Pred(vFora.Count) do
      FRelatorio.Add(Format(cmForaLinha, [vFora[vInt]]));
    if not FConstruirIDE and vReconstruir then
      FAvisos.Add(wmIDENaoReconstruida);
    for vInt := 0 to Pred(FRedist.Count) do
      FAvisos.Add(Format(wmRedistCopiado, [FRedist[vInt]]));
    for vInt := 0 to Pred(FAvisos.Count) do
      FRelatorio.Add(cmPrefixoAvisoRelatorio + FAvisos[vInt]);
    if vFora.Count > 0 then
      Result := False;
  finally
    vFornecidos.Free;
    vDesconhecidos.Free;
    vAdd.Free;
    vLinks.Free;
    vFora.Free;
    vInstalar.Free;
    vLista.Free;
  end;
end;

function TInstalacaoLazarus.Existente: TInstalacaoExistente;
var
  vLista: TList;
  vNomes: TStringList;
  vInt: integer;
begin
  vNomes := TStringList.Create;
  vLista := TList.Create;
  try
    vNomes.CaseSensitive := False;
    if FCatalogo <> nil then
    begin
      FCatalogo.Listar(tpLazarus, vLista);
      for vInt := 0 to Pred(vLista.Count) do
        vNomes.Add(TPacote(vLista[vInt]).Nome);
    end;
    Result := DetectarLazarus(FIDE, vNomes);
  finally
    vLista.Free;
    vNomes.Free;
  end;
end;

function TInstalacaoLazarus.PlanoDesinstalar: string;
var
  vExistente: TInstalacaoExistente;
  vPlano, vNomes: TStringList;
  vRecibos: TRecibos;
  vLista: TList;
  vInt: integer;
begin
  vPlano := TStringList.Create;
  vNomes := TStringList.Create;
  vRecibos := TRecibos.Create(True);
  vLista := TList.Create;
  vExistente := Existente;
  try
    vPlano.Add(FIDE.Nome + '  (' + ExcludeTrailingPathDelimiter(FIDE.RootDir) + ')');
    if FIDE.ConfigDir <> '' then
      vPlano.Add(Format(cmPlanoConfiguracao, [FIDE.ConfigDir]));
    vRecibos.Carregar(FPastaRecibos);
    vRecibos.DaIDE(FIDE.RootDir, vLista);
    if (vLista.Count = 0) and not vExistente.Existe then
    begin
      vPlano.Add(cmDesinstalarNadaAFazer);
      Exit(vPlano.Text);
    end;
    vPlano.Add(cmPlanoDesinstalar);
    if vLista.Count > 0 then
      vPlano.Add(Format(cmDesfazerRecibos, [vLista.Count]));
    for vInt := 0 to Pred(vExistente.Pacotes.Count) do
      vNomes.Add(vExistente.Pacotes.Names[vInt]);
    if vNomes.Count > 0 then
      vPlano.Add(Format(cmTirarDaIDE, [StringReplace(vNomes.CommaText, ',', ', ',
                                                     [rfReplaceAll])]));
    vNomes.Clear;
    for vInt := 0 to Pred(vExistente.Links.Count) do
      vNomes.Add(vExistente.Links.Names[vInt]);
    if vNomes.Count > 0 then
      vPlano.Add(Format(cmTirarLinks, [StringReplace(vNomes.CommaText, ',', ', ',
                                                     [rfReplaceAll])]));
    if FConstruirIDE and (vExistente.Pacotes.Count > 0) then
      vPlano.Add(cmPlanoReconstroi);
    Result := vPlano.Text;
  finally
    vExistente.Free;
    vLista.Free;
    vRecibos.Free;
    vNomes.Free;
    vPlano.Free;
  end;
end;

function TInstalacaoLazarus.SalvarDesinstalacao: string;
var
  vRaiz, vIDE, vLaz: TJSONObject;
  vDepois, vArquivo: TStringList;
  vPasta: string;

begin
  vRaiz := TJSONObject.Create;
  vDepois := TStringList.Create;
  try
    vRaiz.Add('instalador', 'RALInstaller');
    vRaiz.Add('acao', 'desinstalacao');
    vRaiz.Add('data', FormatDateTime('yyyy"-"mm"-"dd"T"hh":"nn":"ss', Now));
    vIDE := TJSONObject.Create;
    vIDE.Add('tipo', 'lazarus');
    vIDE.Add('nome', FIDE.Nome);
    vIDE.Add('raiz', FIDE.RootDir);
    vIDE.Add('config', FIDE.ConfigDir);
    vRaiz.Add('ide', vIDE);
    // desfazer devolve pacotes a lista: a IDE pede para ser reconstruida
    vRaiz.Add('reconstruiu-ide', FConstruirIDE);
    vLaz := TJSONObject.Create;
    vLaz.Add('links-antes', ObjetoDe(FLinksAntes));
    LerLinks(FIDE.ConfigDir, vDepois);
    vLaz.Add('links-depois', ObjetoDe(vDepois));
    vLaz.Add('instalados-antes', ListaDe(FInstaladosAntes));
    LerInstalados(FIDE.ConfigDir, vDepois);
    vLaz.Add('instalados-depois', ListaDe(vDepois));
    vRaiz.Add('lazarus', vLaz);
    // fora da pasta dos recibos: nao e uma instalacao
    vPasta := IncludeTrailingPathDelimiter(FPastaRecibos) + 'desinstalacoes';
    ForceDirectories(vPasta);
    Result := ArquivoReciboLivre(vPasta, Format('lazarus-%s-%s',
      [ReplaceStr(FIDE.Versao, '.', '_'), FormatDateTime('yyyymmdd-hhnnss', Now)]));
    vArquivo := TStringList.Create;
    try
      vArquivo.Text := vRaiz.FormatJSON;
      vArquivo.SaveToFile(Result);
    finally
      vArquivo.Free;
    end;
  finally
    vDepois.Free;
    vRaiz.Free;
  end;
end;

function TInstalacaoLazarus.Desinstalar: boolean;
var
  vExistente: TInstalacaoExistente;
  vRecibos: TRecibos;
  vLista: TList;
  vLinks, vInstalados, vParams: TStringList;
  vInt, vPos: integer;
  vErro: string;
  vMudouInstalados, vPendente: boolean;
begin
  Result := True;
  vPendente := False;
  FRelatorio.Clear;
  FAvisos.Clear;
  if FIDE.ConfigDir = '' then
    Exit;
  if FExigirIDEFechada and not FSimular and
     ProgramaEmExecucao(ExecutaveisLazarus, FIDE.RootDir) then
  begin
    Logar(Format(emLazarusAberto, [FIDE.Nome]));
    Exit(False);
  end;

  // 1. o que o instalador fez: os recibos. A IDE e reconstruida uma vez so, no
  // fim: desfeito o recibo, volta o RAL que havia antes, e um link quebrado dele
  // (que sai no passo 2) faria a reconstrucao falhar a toa
  vRecibos := TRecibos.Create(True);
  vLista := TList.Create;
  try
    vRecibos.Carregar(FPastaRecibos);
    vRecibos.DaIDE(FIDE.RootDir, vLista);
    if (vLista.Count > 0) and not FSimular then
      if not DesinstalarIDE(FPastaRecibos, FIDE.RootDir, FLog, False,
                            FExigirIDEFechada, @vPendente) then
        Result := False;
  finally
    vLista.Free;
    vRecibos.Free;
  end;

  // 2. o que sobrou, feito a mao (Install Packages, o OPM, uma copia do lpk)
  vExistente := Existente;
  vLinks := TStringList.Create;
  vInstalados := TStringList.Create;
  vParams := TStringList.Create;
  try
    if not vExistente.Existe then
    begin
      if vPendente and not FConstruirIDE then
        FAvisos.Add(wmIDENaoReconstruida)
      else if vPendente then
      begin
        ParametrosBase(vParams);
        vParams.Add('--build-ide=');
        if not Lazbuild(vParams) then
        begin
          Logar(emReconstrucaoFalhou);
          Result := False;
        end;
      end;
      for vInt := 0 to Pred(FAvisos.Count) do
        FRelatorio.Add(cmPrefixoAvisoRelatorio + FAvisos[vInt]);
      Logar(cmDesinstaladoSemResto);
      Exit;
    end;
    LerLinks(FIDE.ConfigDir, FLinksAntes);
    LerInstalados(FIDE.ConfigDir, FInstaladosAntes);
    vLinks.Assign(FLinksAntes);
    vInstalados.Assign(FInstaladosAntes);
    for vInt := 0 to Pred(vExistente.Links.Count) do
    begin
      vPos := vLinks.IndexOfName(vExistente.Links.Names[vInt]);
      if vPos >= 0 then
      begin
        Logar(Format(cmLinkRemovido, [vExistente.Links[vInt]]));
        vLinks.Delete(vPos);
      end;
    end;
    vMudouInstalados := vPendente;
    for vInt := 0 to Pred(vExistente.Pacotes.Count) do
    begin
      vPos := vInstalados.IndexOf(vExistente.Pacotes.Names[vInt]);
      if vPos >= 0 then
      begin
        Logar(Format(cmPacoteRemovidoLazarus, [vInstalados[vPos]]));
        vInstalados.Delete(vPos);
        vMudouInstalados := True;
      end;
    end;
    if FSimular then
      Exit;
    if not (GravarLinks(FIDE.ConfigDir, vLinks, vErro) and
            GravarInstalados(FIDE.ConfigDir, vInstalados, vErro)) then
    begin
      Logar(Format(emDevolverConfiguracao, [vErro]));
      Reverter;
      Exit(False);
    end;

    // 3. sem os pacotes na lista, a IDE so se livra deles reconstruindo
    if vMudouInstalados and FConstruirIDE then
    begin
      ParametrosBase(vParams);
      vParams.Add('--build-ide=');
      if not Lazbuild(vParams) then
      begin
        Logar(emLazbuildReconstruir);
        Reverter;
        Exit(False);
      end;
    end
    else if vMudouInstalados then
      FAvisos.Add(wmIDENaoReconstruida);

    try
      Logar(Format(cmDesfazerDesinstalacao, [SalvarDesinstalacao]));
    except
      on E: Exception do
        FAvisos.Add(Format(emGravarRecibo, [E.Message]));
    end;
    for vInt := 0 to Pred(FAvisos.Count) do
      FRelatorio.Add(cmPrefixoAvisoRelatorio + FAvisos[vInt]);
  finally
    vParams.Free;
    vInstalados.Free;
    vLinks.Free;
    vExistente.Free;
  end;
end;

end.