/// Complete installation in a Delphi IDE: compiles, writes the registry and
/// saves the receipt. The same run for the GUI, the CLI and the tests. Order:
/// check everything that can be checked before touching anything (IDE closed,
/// key exists, known packages), compile, and only then register, and register
/// only what compiled.
unit RALInst.Instalar.Delphi;

{$mode ObjFPC}{$H+}

{$IFNDEF MSWINDOWS}
  {$FATAL RALInst.Instalar.Delphi so compila no Windows}
{$ENDIF}

interface

uses
  Classes, SysUtils,
  RALInst.Build.Delphi, RALInst.Catalogo, RALInst.Compatibilidade, RALInst.Existente,
  RALInst.Falhas, RALInst.GuardaIDE, RALInst.IDE,
  RALInst.Processo, RALInst.Promocao, RALInst.Receitas, RALInst.Registro.Delphi,
  RALInst.Situacao;

type
  /// Installs the chosen RAL packages (and their dependencies) in one Delphi.
  /// It first compares the IDE with the run (RALInst.Situacao): with the same
  /// sources it compiles and registers only what is missing, and the same
  /// packages are nothing to do; with other sources everything is compiled
  /// again. RAL packages the run does not keep leave the IDE.
  TInstalacaoDelphi = class
  private
    /// What the receipt keeps besides the registry: written files
    /// (file=size|date)
    FArquivosRecibo: TStringList;
    FAvisos: TStringList;
    /// F23: what the replacement of a dependency the IDE brings changes there,
    /// for the plan and the report
    FAvisosTroca: TStringList;
    /// F23: the IDE's files that give way to the newer copy (nil = no swap)
    FGuarda: TGuardaIDE;
    /// F23: those files, relative to the IDE folder
    FTirarDaIDE: TStringList;
    FTrocaFeita: boolean;
    /// F23: the design packages of the swap (bpl|description|x64): they enter
    /// the IDE whatever the mode of the run, in the place of the ones it had
    FRegistrarTroca: TStringList;
    /// F23: which modules of the IDE reach the old dependency (name=0|1)
    FModulosIDE: TStringList;
    /// The recipe FModulosIDE speaks of
    FModulosDe: string;
    FCaminhosExtras: TStringList;
    /// F23: platform=folder searched before the IDE's own
    FCaminhosPrimeiro: TStringList;
    /// 'win64=folder' of the .dcp files of what the user installed, when it is
    /// not where the build already looks
    FCaminhosPlataforma: TStringList;
    /// 'win64|package=reason': what waits for a library of someone else that is
    /// not compiled for the platform
    FSemDependencia: TStringList;
    /// The same, one warning per library: it is not an error of the run
    FAvisosPlataforma: TStringList;
    /// RAL package names known before an uninstall undid the receipts
    FNomesAntes: TStringList;
    /// The catalog of this IDE (F22: its folder in a 2.0 tree)
    FCatalogo: TCatalogo;
    /// The catalog the run was given (F22: the whole tree)
    FCatalogoArvore: TCatalogo;
    FChaveRegistro: string;
    /// What went wrong, in words (the block before the summary)
    FFalhas: TFalhas;
    FCommitNovo: string;
    FCompat: TCompatibilidade;
    /// Run with the same sources: 'win32 IndyRAL' of what is compiled
    FCompilar: TStringList;
    /// Dependencies for the receipt (name=instalada|... or name=encontrada|...)
    FDepsRecibo: TStringList;
    FExigirIDEFechada: boolean;
    FFontesAtuais: TFontesRAL;
    FFontesNovas: TFontesRAL;
    /// F22: asked for, but the tree has no such package for this Delphi
    /// (name=reason)
    FForaVersao: TStringList;
    FIDE: TIDEInstance;
    /// The 64-bit IDE gets the design packages in this run
    FIDE64: boolean;
    FIgnorarExistentes: boolean;
    FLog: TLogLinha;
    FManifesto: TManifesto;
    FManterInstalados: boolean;
    FMotivoNadaMudou: string;
    FMudanca: TMudancaRAL;
    FNadaMudou: boolean;
    FNomeVariavel: string;
    FPacotes: TStringList;
    /// Dependency .dcp files for -LU (the recipes' pacotes-ligados)
    FPacotesLigados: TStringList;
    FPastaBpl: string;
    FPastaDcp: string;
    /// F14: where this run compiles before anything reaches the IDE
    FPastaPreparo: string;
    FPastaRecibos: string;
    FPastasDependencias: TStringList;
    /// F17: installed platforms with no Library key yet (the IDE was not
    /// opened after the platform was installed)
    FPlataformasSemChave: TStringList;
    FPlataformas: TStringList;
    /// F14: the compiled files that go from staging to the IDE folders
    FPromocao: TPromocao;
    FRaizFontes: string;
    FReceitas: TReceitas;
    FRecibo: string;
    /// F20: runtime files the recipes copied ('win32: <file>'), for the report
    FRedist: TStringList;
    /// Where the recipes copy runtime files (<installation>\redist); empty =
    /// beside the dependencies (<installation>\dependencias\..\redist)
    FPastaRedist: string;
    /// F14: design packages of the dependencies, registered only after the
    /// promotion (bpl|description|x64)
    FRegistrarDeps: TStringList;
    /// Run with the same sources: names already compiled that are not (or
    /// not rightly) in the IDE list
    FRegistrar: TStringList;
    FRegistro: TRegistroDelphi;
    FReinstalar: boolean;
    FRelatorio: TStringList;
    /// What the installer compiled here from these sources ('win32 X=ok')
    FResultadosAntes: TStringList;
    /// RAL registrations that leave the IDE: 'Known Packages|<bpl>'
    FSaem: TStringList;
    /// The names of FSaem, with the reason (name=reason)
    FSaemNomes: TStringList;
    FSimular: boolean;
    FSomenteLibraryPath: boolean;
    FSoRuntime: boolean;
    FUsarIDE64: boolean;
    /// Variables the recipes defined in this run: they expand the paths even
    /// when simulating (when the registry was not written)
    FVariaveisDeps: TStringList;
    FVersaoNova: string;
    /// Is the package compiled on some platform in this run?
    function AlgumaCompilacao(APacote: TPacote): boolean;
    /// Compares the IDE with the run (ALista: what the run keeps, AFora: what
    /// does not fit, name=reason): FMudanca, FCompilar, FSaem
    procedure Analisar(ALista: TList; AFora: TStrings);
    /// Notes a written .bpl/.dcp (size and date) for the receipt
    procedure AnotarArquivo(const AArquivo: string);
    /// A package that failed on a platform goes to the block of failures
    procedure AnotarFalha(const AResultado: TResultadoPacote;
      const APlataforma: string);
    /// F14: the staging copies of a result go to the IDE folders (ABpl, ADcp)
    procedure AnotarPromocao(const AResultado: TResultadoPacote;
      const ABpl, ADcp: string);
    /// The .dcp of a recipe name (ANome may have a wildcard) in a folder, with
    /// or without the IDE's package suffix; '' = not there
    function AcharDcp(const APasta, ANome: string): string;
    /// Is a dependency the IDE already has, found by its .dcp in Win32, there
    /// for the platform too? APasta: the folder of that .dcp
    function DcpNaPlataforma(AReceita: TReceita; const APlataforma: string;
      out APasta: string): boolean;
    /// The folder of the installed dependency that has the .dpk files of this
    /// Delphi ('' = the sources are not on this machine)
    function RaizInstalada(AReceita: TReceita; out APastaDpk: string): string;
    /// The installed dependency lacks one of the run's platforms: compiles it
    /// from its own sources; without them, who uses it is left out there
    procedure CompletarPlataformas(AReceita: TReceita; ALista: TList);
    /// Runs the recipe actions for this IDE
    function AplicarDependencia(AReceita: TReceita; const ARaiz: string): boolean;
    /// The .bpl the build writes for the package on the platform
    function BplEsperado(APacote: TPacote; const APlataforma: string): string;
    /// Library path folders of a recipe that exist
    procedure CaminhosDaReceita(AReceita: TReceita; const ARaiz: string;
      ALista: TStrings);
    /// F17: the packages of ALista whose .dproj enables the platform and whose
    /// units find there the RTL units they use
    procedure CabemNaPlataforma(ALista, AResultado: TList; const APlataforma: string);
    /// F17: library path entries of one platform: the compiled ones take all of
    /// ARegistrar, the others what fits them (CabemNaPlataforma)
    procedure CaminhosDaPlataforma(ARegistrar: TList; const APlataforma: string;
      ACaminhos, AUnidades: TStrings);
    /// $(PascalRAL)\base, as the wiki teaches to do by hand
    function CaminhoParaRegistro(const ARelativo: string): string;
    /// The compatibility check, created on first use
    function Compat: TCompatibilidade;
    /// Compiles the .dpk files of a recipe action
    function CompilarDpk(AReceita: TReceita; AAcao: TAcaoReceita;
      const ARaiz: string): boolean;
    /// Everything that can be checked before touching anything
    function Conferir(APacotes: TList): boolean;
    /// The .dcp the build writes for the package on the platform
    function DcpEsperado(APacote: TPacote; const APlataforma: string): string;
    /// F14: nothing of the run reaches the IDE: the registry goes back, the
    /// promoted files go back, the staging folder goes away
    procedure DesfazerRodada(const AMotivo: string);
    /// F23: compiles the newer copy of what the IDE brings, with the names the
    /// IDE gives to its own, and lists what leaves the IDE folder; the files
    /// only move after everything compiled
    function CompilarSubstituicao(AReceita: TReceita; AAcao: TAcaoReceita;
      const ARaiz: string): boolean;
    /// F23: writes in AOnde the .dpk files of the copy (named as the IDE's), or
    /// of the IDE's own packages that use it (ADaIDE)
    function GerarDpkTroca(AReceita: TReceita; ALista: TStrings; const ARaiz,
      AOnde: string; ADaIDE: boolean): boolean;
    /// F23: the IDE's files the recipe takes out, relative to its folder, on
    /// the platforms that get the new copy
    procedure ArquivosDaTroca(AAcao: TAcaoReceita; ALista: TStrings);
    /// F23: every platform of the action with a library path: the whole IDE
    /// changes, not only what RAL uses. The others keep the IDE's copy
    procedure PlataformasDaTroca(AAcao: TAcaoReceita; ALista: TStrings);
    /// F23: copies to the dependency folder the source of the IDE units that use
    /// the replaced packages; returns that folder, '' when there is none. The
    /// IDE's own source folders stay out of the library path: a full build would
    /// recompile everything in them
    function CopiarUnidadesDaIDE(AAcao: TAcaoReceita; const ARaiz: string): string;
    /// F23: the action of a recipe that replaces packages (nil = none)
    function AcaoTroca(AReceita: TReceita): TAcaoReceita;
    /// F23: does a run of these packages change files of the IDE, and may it?
    /// APasta: the folder that refused ('' = it may, or there is no swap)
    function PastaSemPermissao(ALista: TList): string;
    /// F23: the IDE was repaired and has the replaced files again
    function TrocaVoltou(ALista: TList): boolean;
    /// F23: the browsing path follows the new sources, not the IDE's old ones
    function TrocarNavegacao(AReceita: TReceita; const ARaiz: string): boolean;
    /// F23: other copies of the replaced .bpl files that Windows could load
    /// first (PATH and system folders)
    procedure OutrasCopias(AReceita: TReceita; AResultado: TStrings);
    /// F23: where the .dcp files of that copy go: one folder per Delphi and
    /// platform, in the dependency folder
    function PastaDcpTroca(const ARaiz, APlataforma: string): string;
    /// F23: the design packages the IDE loads that need its own copy of the
    /// dependency (registry value names)
    procedure PacotesComAntigo(AReceita: TReceita; const ALista: string;
      AResultado: TStrings);
    /// F23: does the IDE itself need its own copy? Then it cannot be replaced
    function IDEUsaAntigo(AReceita: TReceita): string;
    /// F23: those packages stop loading (they stay in Component > Install
    /// Packages, unchecked)
    function DesligarPacotesComAntigo(AReceita: TReceita): boolean;
    /// F23: what the replacement changes in this IDE, one line per remark
    procedure DescreverTroca(AReceita: TReceita; AResultado: TStrings);
    /// F23: the copy of the dependency the platform uses: its version, the
    /// folder of the units ('' = none) and the one of the .dcp files outside
    /// the IDE ('' = none there)
    procedure CopiaEmUso(AReceita: TReceita; const APlataforma: string;
      out AVersao, APastaUnidade, APastaDcp: string);
    /// F23: DependenciaInstalada for a dependency the IDE brings
    function DependenciaDaIDE(AReceita: TReceita): string;
    /// F23: the recipe replaces packages of the IDE, and speaks of this one
    function Substitui(AReceita: TReceita): boolean;
    /// Compiles the packages of a folder of the dependency; ARaizDcp: where the
    /// .dcp files go ('' = where the IDE keeps them); ASoPlataforma: only that
    /// one, all or nothing, leaving no file in the source folder
    function CompilarPasta(AReceita: TReceita; const ARaiz, APasta: string;
      AInstalar, ASubstitui: boolean; const ASoPlataforma: string = ''): boolean;
    /// TDetectarDependencia for the compatibility check
    function DetectarNaIDE(AIDE: TIDEInstance; AReceita: TReceita): string;
    /// Library path of the run on every platform that gets it (F17): the
    /// compiled ones use what compiled (ARegistrar), the others what fits them;
    /// AConflitos gets the warnings of another RAL copy in the path
    function EscreverCaminhos(ARegistrar: TList; AConflitos: TStrings): boolean;
    /// {raiz}, this run's variables and the IDE's
    function ExpandirDep(const ACaminho, ARaiz: string): string;
    /// Removes from the list what does not fit this IDE; AFora gets name=reason
    procedure FiltrarCompativeis(ALista: TList; AFora: TStrings);
    /// Creates FRegistro when needed
    procedure GarantirRegistro;
    /// Passes the line to Log when assigned
    procedure Logar(const ALinha: string);
    /// Library path entries and one unit per folder (to spot another RAL copy)
    procedure MontarCaminhos(APacotes: TList; ACaminhos, AUnidades: TStrings);
    /// Names of the Delphi packages of the catalog
    function NomesDoCatalogo: TStringList;
    /// F22: the requested packages the tree has, but not in this Delphi's
    /// folder, leave Pacotes for ForaVersao
    procedure SepararForaDaVersao;
    /// F22: the RAL the DPM keeps for this Delphi, as a warning ('' = none)
    function AvisoDPM: string;
    /// F23: the folders of FCaminhosPrimeiro for a platform
    procedure ListarPrimeiro(const APlataforma: string; ALista: TStrings);
    /// Names of the packages of a list
    function NomesDaLista(ALista: TList): TStringList;
    /// Where the build writes the .bpl of the platform
    function PastaBplDe(const APlataforma: string): string;
    /// Where the build writes the .dcp of the platform
    function PastaDcpDe(const APlataforma: string): string;
    /// F20: the platforms a recipe's libpath actions write to, for the plan
    /// ('Win32, Win64, Linux64'); '' when it has no libpath
    function PlataformasDaReceita(AReceita: TReceita): string;
    /// F17: every platform that gets the library path: the compiled ones and
    /// the installed ones the core's .dproj enables and whose Library key
    /// exists (the others go to FPlataformasSemChave)
    procedure PlataformasDoPath(AResultado: TStrings);
    /// Output folder the IDE asks (Tools > Options > Library), else APadrao
    function PastaSaida(const APlataforma, AValor, APadrao: string): string;
    /// Library path folders holding the file; expanded
    procedure PastasNoLibraryPath(const AArquivo: string; APastas: TStrings;
      const APlataforma: string = 'win32');
    /// Installs or finds each required dependency; leaves out what lacks one
    /// (AFora: name=reason, when given)
    procedure PrepararDependencias(ALista: TList; AResultados: TStrings;
      AFora: TStrings = nil);
    /// Decides whether the 64-bit IDE is served (and Win64 enters the run)
    procedure PrepararIDE64;
    /// Compiled from these sources and still the same files (or skipped by
    /// the build on that platform, which skips it again)
    function Presente(APacote: TPacote; const APlataforma: string;
      AArquivos: TStrings): boolean;
    /// Where the dependency already is (variable, unit, .dcp), whatever its version
    function DependenciaNaIDE(AReceita: TReceita): string;
    /// The folder an IDE variable of the recipe's detection points to ('' if none)
    function PastaDaVariavel(AReceita: TReceita): string;
    /// The .bpl is in the IDE list once, from that folder, and not disabled
    function Registrado(const ABpl: string; AX64: boolean): boolean;
    /// The .dcp files matching a recipe's pacotes-ligados
    procedure ResolverLigados(AReceita: TReceita);
    /// Writes the undo record of an uninstall (the registry values before)
    function SalvarDesinstalacao: string;
    /// Writes the receipt of the run; returns its file
    function SalvarRecibo(APacotes: TList; AResultados: TStrings): string;
    procedure SetRaizFontes(const AValor: string);
    /// Takes out of the library path the entries written in full inside
    /// another RAL tree: they would come before the new sources
    procedure TirarCaminhosDe(const APasta: string);
    /// Removes the $(PascalRAL) entries whose folder the new sources do not have
    /// ($(PascalRAL)\base after an update from 1.x to 2.0)
    procedure TirarCaminhosQueSumiram;
    /// F18: only runtime leaves out the design-only packages nothing kept
    /// requires (AFora gets name=reason)
    procedure TirarSoDesign(ALista: TList; AFora: TStrings);
  public
    constructor Create(AIDE: TIDEInstance; ACatalogo: TCatalogo);
    destructor Destroy; override;
    /// Where the dependency already is in this IDE ('' if it is not): IDE
    /// variable, unit in the library path or .dcp; a copy that is not the commit
    /// the RAL version pins does not count
    function DependenciaInstalada(AReceita: TReceita): string;
    /// Removes RAL from the IDE: undoes the installer's receipts, then takes out
    /// what is left of a hand installation (Known Packages of both IDEs,
    /// library path, $(PascalRAL)). The .bpl files of a hand installation stay
    /// on disk; an undo record of the registry goes to <receipts>\desinstalacoes
    function Desinstalar: boolean;
    /// Returns False when something failed; the report says what entered and
    /// what did not
    function Executar: boolean;
    /// What RAL the IDE already has, by hand or by the installer (the caller
    /// frees it)
    function Existente: TInstalacaoExistente;
    /// ManterInstalados: the RAL packages the IDE has join the asked ones; a 1.x
    /// package 2.0 renamed or split comes back as its 2.0 heirs
    procedure IncluirInstalados;
    /// What the run will do, without doing anything
    function Plano: string;
    /// What Desinstalar will do, without doing anything
    function PlanoDesinstalar: string;
    /// One line on what the last Plano or Executar found: 'Atualizar o RAL
    /// 1.1 -> dev', 'Nada a fazer...'
    function TextoMudanca: string;
    /// The dependency version this IDE asks (manifest, recipe range or the
    /// default); '' and AMotivo when none works
    function VersaoDependencia(AReceita: TReceita; out AMotivo: string): string;
    /// What the version file of a copy must say for this IDE (see
    /// DependenciaServe); '' when the rule asks none
    function RevisaoDependencia(AReceita: TReceita; out AArquivo: string): string;

    property Avisos: TStringList read FAvisos;
    property CaminhosExtras: TStringList read FCaminhosExtras;
    /// Relative to HKCU; empty = the IDE's. The tests point it to a copy
    property ChaveRegistro: string read FChaveRegistro write FChaveRegistro;
    /// Commit of the sources the run installs, when the folder does not have
    /// them yet (the plan comes before the download); '' = the folder's mark
    property CommitNovo: string read FCommitNovo write FCommitNovo;
    /// Refuses to write with the IDE open (it rewrites everything on close)
    property ExigirIDEFechada: boolean read FExigirIDEFechada write FExigirIDEFechada;
    /// The RAL sources the IDE uses (after Plano or Executar)
    property FontesAtuais: TFontesRAL read FFontesAtuais;
    /// The RAL sources the run installs (after Plano or Executar)
    property FontesNovas: TFontesRAL read FFontesNovas;
    property IDE: TIDEInstance read FIDE;
    /// Installs the downloaded dependency even if the IDE already has one
    property IgnorarExistentes: boolean read FIgnorarExistentes write FIgnorarExistentes;
    property Log: TLogLinha read FLog write FLog;
    /// The RAL version manifest (not owned; nil = only what the disk tells)
    property Manifesto: TManifesto read FManifesto write FManifesto;
    /// The RAL packages the IDE already has stay, besides the asked ones (the
    /// command line); False = what was not asked leaves the IDE (the screens,
    /// where the installed ones come checked)
    property ManterInstalados: boolean read FManterInstalados write FManterInstalados;
    /// F14: why the last Executar left the IDE as it was ('' when it did not)
    property MotivoNadaMudou: string read FMotivoNadaMudou;
    /// What the last Plano or Executar found
    property Mudanca: TMudancaRAL read FMudanca;
    /// F14: the last Executar left the IDE exactly as it was, because what it
    /// compiled does not make a working RAL (or the swap failed)
    property NadaMudou: boolean read FNadaMudou;
    /// The IDE variable pointing to <root>\src ('PascalRAL', as in the wiki)
    property NomeVariavel: string read FNomeVariavel write FNomeVariavel;
    /// Names the user asked; internal dependencies enter by themselves
    property Pacotes: TStringList read FPacotes;
    /// Empty = what the IDE uses (Package DPL/DCP Output, or
    /// <BDSCOMMONDIR>\Bpl)
    property PastaBpl: string read FPastaBpl write FPastaBpl;
    property PastaDcp: string read FPastaDcp write FPastaDcp;
    property PastaRecibos: string read FPastaRecibos write FPastaRecibos;
    /// Where each dependency was downloaded (name@version=folder)
    property PastasDependencias: TStringList read FPastasDependencias;
    /// 'win32' always; 'win64' compiles the runtime and sets the Win64 path
    property Plataformas: TStringList read FPlataformas;
    /// Where the sources are (or will be, after download); by default the
    /// catalog root, when it comes from disk
    property RaizFontes: string read FRaizFontes write SetRaizFontes;
    /// The known recipes (not owned)
    property Receitas: TReceitas read FReceitas write FReceitas;
    /// Receipt file of this run ('' when none was written)
    property Recibo: string read FRecibo;
    /// F20: where the recipes copy runtime files (DLLs) for the user's
    /// executables: <installation folder>\redist; empty = beside the
    /// dependencies folder
    property PastaRedist: string read FPastaRedist write FPastaRedist;
    /// Compiles and registers everything even with the same sources and
    /// packages
    property Reinstalar: boolean read FReinstalar write FReinstalar;
    /// What went wrong, in words: FALHA / CAUSA / O QUE FAZER
    property Falhas: TFalhas read FFalhas;
    property Relatorio: TStringList read FRelatorio;
    property Simular: boolean read FSimular write FSimular;
    /// Only points the sources in the library path, compiling nothing
    property SomenteLibraryPath: boolean read FSomenteLibraryPath
      write FSomenteLibraryPath;
    /// F18: compiles the runtime packages (whoever builds with runtime packages
    /// needs the .bpl/.dcp) and writes the library path, but registers nothing
    /// in the IDE: no Known Packages, no design-only package
    property SoRuntime: boolean read FSoRuntime write FSoRuntime;
    /// Also serves the 64-bit IDE when there is one (default)
    property UsarIDE64: boolean read FUsarIDE64 write FUsarIDE64;
    /// Version of the sources the run installs ('1.1', 'dev'), when the
    /// folder does not have them yet; '' = the folder's mark
    property VersaoNova: string read FVersaoNova write FVersaoNova;
  end;

implementation

uses
  StrUtils, RegExpr, fpjson,
  RALInst.Dependencias, RALInst.Fontes, RALInst.Heranca, RALInst.ImportsPE,
  RALInst.Mensagens,
  RALInst.Motores, RALInst.Recibos, RALInst.Versao;

const
  // os .dpk gerados e os .dcp da copia mais nova de um pacote da IDE, na pasta
  // da dependencia, por sufixo de pacote do Delphi
  PastaDpkTroca = 'pacotes';
  PastaDcpDaTroca = 'dcp';

// 'a, b, c' (os nomes de uma lista nome=valor quando ANomes)
function Juntar(ALista: TStrings; ANomes: boolean): string;
var
  vInt: integer;
begin
  Result := '';
  for vInt := 0 to Pred(ALista.Count) do
  begin
    if Result <> '' then
      Result := Result + ', ';
    if ANomes then
      Result := Result + ALista.Names[vInt]
    else
      Result := Result + ALista[vInt];
  end;
end;

function TemPas(const APasta: string): boolean;
var
  vBusca: TSearchRec;
begin
  Result := FindFirst(IncludeTrailingPathDelimiter(APasta) + '*.pas', faAnyFile,
                      vBusca) = 0;
  if Result then
    SysUtils.FindClose(vBusca);
end;

// como o recibo guarda: 'pulado' e definitivo, a rodada seguinte nem tenta; o
// que so espera uma biblioteca de terceiro e tentado de novo
function EstadoResultado(const AResultado: TResultadoPacote): string;
begin
  if AResultado.Ok then
    Result := 'ok'
  else if AResultado.SemDependencia then
    Result := 'aguarda'
  else if AResultado.Pulado then
    Result := 'pulado'
  else
    Result := 'falhou';
end;

{ TInstalacaoDelphi }

procedure TInstalacaoDelphi.SetRaizFontes(const AValor: string);
begin
  FRaizFontes := '';
  if AValor <> '' then
    FRaizFontes := IncludeTrailingPathDelimiter(AValor);
end;

constructor TInstalacaoDelphi.Create(AIDE: TIDEInstance; ACatalogo: TCatalogo);
begin
  inherited Create;
  FIDE := AIDE;
  FCatalogoArvore := ACatalogo;
  FCatalogo := ACatalogo;
  // F22: numa arvore 2.0, os pacotes da pasta deste Delphi
  if FCatalogo <> nil then
    FCatalogo := FCatalogo.ParaIDE(AIDE);
  FForaVersao := TStringList.Create;
  FForaVersao.CaseSensitive := False;
  if (FCatalogo <> nil) and (FCatalogo.Origem is TOrigemLocal) then
    FRaizFontes := IncludeTrailingPathDelimiter(TOrigemLocal(FCatalogo.Origem).Raiz);
  FPacotes := TStringList.Create;
  FPacotes.CaseSensitive := False;
  FPlataformas := TStringList.Create;
  FPlataformas.Add('win32');
  FUsarIDE64 := True;
  FCaminhosExtras := TStringList.Create;
  FCaminhosPrimeiro := TStringList.Create;
  FCaminhosPlataforma := TStringList.Create;
  FSemDependencia := TStringList.Create;
  FAvisosPlataforma := TStringList.Create;
  FNomesAntes := TStringList.Create;
  FAvisosTroca := TStringList.Create;
  FRegistrarTroca := TStringList.Create;
  FTirarDaIDE := TStringList.Create;
  FTirarDaIDE.CaseSensitive := False;
  FModulosIDE := TStringList.Create;
  FRelatorio := TStringList.Create;
  FFalhas := TFalhas.Create;
  FAvisos := TStringList.Create;
  FExigirIDEFechada := True;
  FNomeVariavel := 'PascalRAL';
  FPastaRecibos := PastaDadosInstalador + 'recibos';
  FPastasDependencias := TStringList.Create;
  FPastasDependencias.CaseSensitive := False;
  FVariaveisDeps := TStringList.Create;
  FVariaveisDeps.CaseSensitive := False;
  FPacotesLigados := TStringList.Create;
  FPacotesLigados.CaseSensitive := False;
  FArquivosRecibo := TStringList.Create;
  FDepsRecibo := TStringList.Create;
  FCompilar := TStringList.Create;
  FCompilar.CaseSensitive := False;
  FResultadosAntes := TStringList.Create;
  FResultadosAntes.CaseSensitive := False;
  FSaem := TStringList.Create;
  FSaemNomes := TStringList.Create;
  FSaemNomes.CaseSensitive := False;
  FRegistrar := TStringList.Create;
  FRegistrar.CaseSensitive := False;
  FRegistrarDeps := TStringList.Create;
  FRedist := TStringList.Create;
  FPlataformasSemChave := TStringList.Create;
end;

function TInstalacaoDelphi.Compat: TCompatibilidade;
begin
  if FCompat = nil then
  begin
    FCompat := TCompatibilidade.Create(FCatalogoArvore, FManifesto, FReceitas);
    FCompat.Detectar := @DetectarNaIDE;
  end;
  Result := FCompat;
end;

function TInstalacaoDelphi.DetectarNaIDE(AIDE: TIDEInstance;
  AReceita: TReceita): string;
begin
  Result := DependenciaInstalada(AReceita);
end;

function TInstalacaoDelphi.VersaoDependencia(AReceita: TReceita;
  out AMotivo: string): string;
begin
  Result := Compat.VersaoDependencia(AReceita, FIDE, AMotivo);
end;

function TInstalacaoDelphi.RevisaoDependencia(AReceita: TReceita;
  out AArquivo: string): string;
begin
  Result := Compat.RevisaoDependencia(AReceita, FIDE, AArquivo);
end;

procedure TInstalacaoDelphi.FiltrarCompativeis(ALista: TList; AFora: TStrings);
begin
  AFora.Clear;
  Compat.Filtrar(ALista, FIDE, AFora);
end;

procedure TInstalacaoDelphi.PastasNoLibraryPath(const AArquivo: string;
  APastas: TStrings; const APlataforma: string);
var
  vItens: TStringList;
  vPasta, vValor: string;
begin
  GarantirRegistro;
  vItens := TStringList.Create;
  try
    vItens.StrictDelimiter := True;
    vItens.Delimiter := ';';
    vItens.DelimitedText := FRegistro.LerValor(FRegistro.ChaveLibrary(APlataforma),
                                               'Search Path');
    for vPasta in vItens do
    begin
      vValor := ExcludeTrailingPathDelimiter(FRegistro.Expandir(Trim(vPasta),
                                                                APlataforma));
      if (vValor <> '') and (Pos('$(', vValor) = 0) and
         FileExists(IncludeTrailingPathDelimiter(vValor) + AArquivo) and
         (APastas.IndexOf(vValor) < 0) then
        APastas.Add(vValor);
    end;
  finally
    vItens.Free;
  end;
end;

procedure TInstalacaoDelphi.AnotarArquivo(const AArquivo: string);
var
  vBusca: TSearchRec;
begin
  if (AArquivo <> '') and (FindFirst(AArquivo, faAnyFile, vBusca) = 0) then
  begin
    // tamanho e data: desinstalar so apaga o que ainda e o que foi gerado
    FArquivosRecibo.Values[AArquivo] := IntToStr(vBusca.Size) + '|' +
      FormatDateTime('yyyy"-"mm"-"dd"T"hh":"nn":"ss', vBusca.TimeStamp);
    SysUtils.FindClose(vBusca);
  end;
end;

procedure TInstalacaoDelphi.AnotarFalha(const AResultado: TResultadoPacote;
  const APlataforma: string);
var
  vCausa, vAcao: string;
begin
  vCausa := cmFalhaCompilador;
  vAcao := cmFalhaAcaoCompilador;
  if AResultado.Pulado then
  begin
    vCausa := AResultado.Motivo;
    vAcao := cmFalhaAcaoDependente;
  end
  else if AResultado.Faltando <> '' then
  begin
    vCausa := Format(cmFalhaSemUnit, [AResultado.Faltando]);
    vAcao := cmFalhaAcaoSemUnit;
  end;
  FFalhas.Adicionar(Format(cmFalhaPacoteFora, [AResultado.Nome + ' (' +
                                               PlataformaRegistro(APlataforma) + ')']),
                    vCausa, vAcao, IfThen(AResultado.Pulado, '', AResultado.Motivo));
end;

procedure TInstalacaoDelphi.AnotarPromocao(const AResultado: TResultadoPacote;
  const ABpl, ADcp: string);
begin
  if not AResultado.Ok or AResultado.Pulado or (FPromocao = nil) then
    Exit;
  FPromocao.Adicionar(AResultado.Bpl, ABpl);
  FPromocao.Adicionar(AResultado.Dcp, ADcp);
end;

procedure TInstalacaoDelphi.ResolverLigados(AReceita: TReceita);
var
  vPastas: TStringList;
  vPasta, vPadrao, vNome: string;
  vBusca: TSearchRec;
begin
  if AReceita.Delphi.PacotesLigados.Count = 0 then
    Exit;
  vPastas := TStringList.Create;
  try
    vPastas.Add(PastaSaida('win32', 'Package DCP Output', ''));
    vPastas.Add(FIDE.CommonDir + 'Dcp');
    vPastas.Add(FIDE.RootDir + 'lib' + PathDelim + 'win32' + PathDelim + 'release');
    for vPadrao in AReceita.Delphi.PacotesLigados do
      for vPasta in vPastas do
      begin
        if (vPasta = '') or not DirectoryExists(vPasta) then
          Continue;
        if FindFirst(IncludeTrailingPathDelimiter(vPasta) + vPadrao + '.dcp',
                     faAnyFile, vBusca) = 0 then
        try
          repeat
            vNome := ChangeFileExt(vBusca.Name, '');
            if FPacotesLigados.IndexOf(vNome) < 0 then
              FPacotesLigados.Add(vNome);
          until FindNext(vBusca) <> 0;
        finally
          SysUtils.FindClose(vBusca);
        end;
      end;
  finally
    vPastas.Free;
  end;
  if FPacotesLigados.Count > 0 then
    Logar(Format(cmCompilaContra, [FPacotesLigados.CommaText]));
end;

procedure TInstalacaoDelphi.ListarPrimeiro(const APlataforma: string; ALista: TStrings);
var
  vInt: integer;
begin
  for vInt := 0 to Pred(FCaminhosPrimeiro.Count) do
    if SameText(FCaminhosPrimeiro.Names[vInt], APlataforma) then
      ALista.Add(FCaminhosPrimeiro.ValueFromIndex[vInt]);
end;

function TInstalacaoDelphi.NomesDaLista(ALista: TList): TStringList;
var
  vInt: integer;
begin
  Result := TStringList.Create;
  Result.CaseSensitive := False;
  for vInt := 0 to Pred(ALista.Count) do
    Result.Add(TPacote(ALista[vInt]).Nome);
end;

procedure TInstalacaoDelphi.GarantirRegistro;
begin
  if FRegistro <> nil then
    Exit;
  FRegistro := TRegistroDelphi.Create(FIDE);
  FRegistro.Log := FLog;
  FRegistro.Simular := FSimular;
  if FChaveRegistro <> '' then
    FRegistro.Chave := FChaveRegistro;
end;

function TInstalacaoDelphi.PastaDaVariavel(AReceita: TReceita): string;
var
  vInt: integer;
  vValor: string;
begin
  Result := '';
  if not AReceita.Delphi.Existe then
    Exit;
  GarantirRegistro;
  for vInt := 0 to Pred(AReceita.Delphi.Deteccao.Count) do
    if AReceita.Delphi.Deteccao.Names[vInt] = 'variavel' then
    begin
      vValor := FRegistro.LerValor('Environment Variables',
                                   AReceita.Delphi.Deteccao.ValueFromIndex[vInt]);
      if vValor <> '' then
        Exit(FRegistro.Expandir(vValor));
    end;
end;

function TInstalacaoDelphi.DependenciaInstalada(AReceita: TReceita): string;
var
  vVersao, vMotivo, vRevisao, vArquivoRevisao: string;
begin
  if AReceita.Delphi.Existe and (AReceita.Delphi.Minimo <> nil) then
    Exit(DependenciaDaIDE(AReceita));
  Result := DependenciaNaIDE(AReceita);
  if Result = '' then
    Exit;
  // a versao do RAL pode exigir um commit exato (o mORMot2 do 2.0): a copia que
  // a IDE ja tem so serve se for esse; senao a certa e baixada e a variavel
  // passa a apontar para ela (a copia antiga nao e tocada)
  vVersao := VersaoDependencia(AReceita, vMotivo);
  vRevisao := RevisaoDependencia(AReceita, vArquivoRevisao);
  if (vMotivo = '') and
     not DependenciaServe(AReceita.Nome, PastaDaVariavel(AReceita), vVersao, vMotivo,
                          vRevisao, vArquivoRevisao) then
  begin
    Logar(vMotivo);
    Result := '';
  end;
end;

function TInstalacaoDelphi.AcaoTroca(AReceita: TReceita): TAcaoReceita;
var
  vInt: integer;
begin
  Result := nil;
  if (AReceita.Delphi.Minimo = nil) or
     not AReceita.Delphi.Minimo.Condicao.Satisfaz(FIDE, False) then
    Exit;
  for vInt := 0 to Pred(AReceita.Delphi.Acoes.Count) do
    if AReceita.Delphi.Acao(vInt).Tipo = taSubstituir then
      Exit(AReceita.Delphi.Acao(vInt));
end;

function TInstalacaoDelphi.Substitui(AReceita: TReceita): boolean;
begin
  Result := AcaoTroca(AReceita) <> nil;
end;

procedure TInstalacaoDelphi.PlataformasDaTroca(AAcao: TAcaoReceita;
  ALista: TStrings);
var
  vPlat: string;
begin
  ALista.Clear;
  GarantirRegistro;
  // antes do XE2 ha um library path so
  if FRegistro.ChaveLibrary('win64') = 'Library' then
  begin
    ALista.Add('win32');
    Exit;
  end;
  // a plataforma sem chave fica como esta, com o antigo inteiro: sem o path do
  // novo ela ficaria sem nenhum
  for vPlat in FIDE.Plataformas do
    if ((AAcao.Plataformas.Count = 0) or (AAcao.Plataformas.IndexOf(LowerCase(vPlat)) >= 0)) and
       FRegistro.ExisteSubchave(FRegistro.ChaveLibrary(vPlat)) then
      ALista.Add(LowerCase(vPlat));
end;

function TInstalacaoDelphi.CopiarUnidadesDaIDE(AAcao: TAcaoReceita;
  const ARaiz: string): string;
var
  vInt: integer;
  vPasta, vUnidade: string;
  vBusca: TSearchRec;
begin
  Result := '';
  for vInt := 0 to Pred(AAcao.Recompilar.Count) do
  begin
    vPasta := FIDE.RootDir + SetDirSeparators(AAcao.Recompilar.Names[vInt]) + PathDelim;
    for vUnidade in AAcao.Recompilar.ValueFromIndex[vInt].Split([',']) do
    begin
      if not FileExists(vPasta + vUnidade + '.pas') then
        Continue;
      Result := IncludeTrailingPathDelimiter(ARaiz) + PastaDpkTroca + PathDelim +
                FIDE.SufixoPacote + '-unidades';
      ForceDirectories(Result);
      // o .dfm e o .res vao junto do .pas
      if FindFirst(vPasta + vUnidade + '.*', faAnyFile, vBusca) = 0 then
      try
        repeat
          if (vBusca.Attr and faDirectory) = 0 then
            if not CopiarArquivo(vPasta + vBusca.Name, Result + PathDelim + vBusca.Name) then
              Logar(Format(emPromoverGravar, [Result + PathDelim + vBusca.Name]));
        until FindNext(vBusca) <> 0;
      finally
        SysUtils.FindClose(vBusca);
      end;
    end;
  end;
end;

procedure TInstalacaoDelphi.ArquivosDaTroca(AAcao: TAcaoReceita; ALista: TStrings);
var
  vPlataformas: TStringList;
  vPlat, vPasta, vMascara, vUnidade, vConfig: string;
  vInt: integer;

  procedure Listar(const AMascara: string);
  begin
    ListarArquivosDaIDE(FIDE.RootDir, AMascara, AAcao.TirarMenos, ALista);
  end;

  function PastaBin: string;
  begin
    // bin, bin64, binosx32, binlinux64...
    if vPlat = 'win32' then
      Result := 'bin'
    else if vPlat = 'win64' then
      Result := 'bin64'
    else
      Result := 'bin' + vPlat;
  end;

begin
  ALista.Clear;
  vPlataformas := TStringList.Create;
  try
    PlataformasDaTroca(AAcao, vPlataformas);
    for vMascara in AAcao.TirarDaIDE do
      if Pos('{', vMascara) = 0 then
        Listar(vMascara)
      else
        for vPlat in vPlataformas do
          if Pos('{lib}', vMascara) > 0 then
          begin
            for vConfig in TStringArray.Create('release', 'debug') do
              Listar(StringReplace(vMascara, '{lib}', 'lib/' + vPlat + '/' + vConfig, []));
          end
          else
            Listar(StringReplace(StringReplace(vMascara, '{bin}', PastaBin, []),
                                 '{redist}', 'Redist/' + vPlat, []));

    // a unidade da IDE que usa o antigo so sai se o fonte dela esta la
    for vInt := 0 to Pred(AAcao.Recompilar.Count) do
    begin
      vPasta := FIDE.RootDir + SetDirSeparators(AAcao.Recompilar.Names[vInt]) + PathDelim;
      for vUnidade in AAcao.Recompilar.ValueFromIndex[vInt].Split([',']) do
        if FileExists(vPasta + vUnidade + '.pas') then
          for vPlat in vPlataformas do
            for vConfig in TStringArray.Create('release', 'debug') do
            begin
              Listar('lib/' + vPlat + '/' + vConfig + '/' + vUnidade + '.dcu');
              Listar('lib/' + vPlat + '/' + vConfig + '/' + vUnidade + '.o*');
            end;
    end;
  finally
    vPlataformas.Free;
  end;
end;

procedure TInstalacaoDelphi.OutrasCopias(AReceita: TReceita; AResultado: TStrings);
var
  vPastas: TStringList;
  vPasta, vNome, vArquivo, vWindows: string;
begin
  AResultado.Clear;
  vPastas := TStringList.Create;
  try
    vPastas.CaseSensitive := False;
    vPastas.StrictDelimiter := True;
    vPastas.Delimiter := ';';
    vPastas.DelimitedText := StringReplace(SysUtils.GetEnvironmentVariable('PATH'), '"', '',
                                           [rfReplaceAll]);
    vWindows := SysUtils.GetEnvironmentVariable('SystemRoot');
    if vWindows <> '' then
    begin
      vPastas.Add(IncludeTrailingPathDelimiter(vWindows) + 'SysWOW64');
      vPastas.Add(IncludeTrailingPathDelimiter(vWindows) + 'System32');
    end;
    for vPasta in vPastas do
    begin
      // as da IDE saem, e a pasta do novo e a certa
      if (Trim(vPasta) = '') or
         SameText(Copy(IncludeTrailingPathDelimiter(vPasta), 1, Length(FIDE.RootDir)),
                  FIDE.RootDir) or MesmaPasta(vPasta, PastaBplDe('win32')) or
         MesmaPasta(vPasta, PastaBplDe('win64')) then
        Continue;
      for vNome in AReceita.Delphi.FornecePacotes do
      begin
        vArquivo := IncludeTrailingPathDelimiter(Trim(vPasta)) + vNome +
                    FIDE.SufixoPacote + '.bpl';
        if FileExists(vArquivo) and (AResultado.IndexOf(vArquivo) < 0) then
          AResultado.Add(vArquivo);
      end;
    end;
  finally
    vPastas.Free;
  end;
end;

function TInstalacaoDelphi.PastaSemPermissao(ALista: TList): string;
var
  vNomes, vExigidas, vArquivos: TStringList;
  vReceita: TReceita;
  vInt: integer;
  vVersao, vMotivo: string;
  vLog: TLogLinha;
begin
  Result := '';
  if FReceitas = nil then
    Exit;
  vNomes := NomesDaLista(ALista);
  vExigidas := TStringList.Create;
  vArquivos := TStringList.Create;
  // o que a rodada vai dizer de novo quando chegar na dependencia
  vLog := FLog;
  FLog := nil;
  try
    FReceitas.Exigidas(FCatalogo, tpDelphi, vNomes, vExigidas);
    for vInt := 0 to Pred(vExigidas.Count) do
    begin
      vReceita := TReceita(vExigidas.Objects[vInt]);
      if not Substitui(vReceita) then
        Continue;
      vVersao := VersaoDependencia(vReceita, vMotivo);
      if (vMotivo <> '') or
         (FPastasDependencias.Values[ChaveDependencia(vReceita.Nome, vVersao)] = '') or
         (not FIgnorarExistentes and (DependenciaInstalada(vReceita) <> '')) or
         (IDEUsaAntigo(vReceita) <> '') then
        Continue;
      ArquivosDaTroca(AcaoTroca(vReceita), vArquivos);
      if (vArquivos.Count > 0) and not PodeMexer(FIDE.RootDir, vArquivos, Result) then
        Exit;
    end;
  finally
    FLog := vLog;
    vArquivos.Free;
    vExigidas.Free;
    vNomes.Free;
  end;
end;

function TInstalacaoDelphi.TrocaVoltou(ALista: TList): boolean;
var
  vNomes, vExigidas, vArquivos: TStringList;
  vReceita: TReceita;
  vInt: integer;
  vLog: TLogLinha;
begin
  Result := False;
  if FReceitas = nil then
    Exit;
  vNomes := NomesDaLista(ALista);
  vExigidas := TStringList.Create;
  vArquivos := TStringList.Create;
  vLog := FLog;
  FLog := nil;
  try
    FReceitas.Exigidas(FCatalogo, tpDelphi, vNomes, vExigidas);
    for vInt := 0 to Pred(vExigidas.Count) do
    begin
      vReceita := TReceita(vExigidas.Objects[vInt]);
      if not Substitui(vReceita) or (IDEUsaAntigo(vReceita) <> '') then
        Continue;
      ArquivosDaTroca(AcaoTroca(vReceita), vArquivos);
      if (vArquivos.Count > 0) and (DependenciaInstalada(vReceita) = '') then
        Exit(True);
    end;
  finally
    FLog := vLog;
    vArquivos.Free;
    vExigidas.Free;
    vNomes.Free;
  end;
end;

procedure TInstalacaoDelphi.CopiaEmUso(AReceita: TReceita; const APlataforma: string;
  out AVersao, APastaUnidade, APastaDcp: string);
var
  vItens, vPastas: TStringList;
  vPasta, vValor: string;
  vMinimo: TVersaoMinima;
  vProduto: integer;

  function DaIDE(const ACaminho: string): boolean;
  begin
    Result := SameText(Copy(IncludeTrailingPathDelimiter(ACaminho), 1,
                            Length(FIDE.RootDir)), FIDE.RootDir);
  end;

  function TemDcp(const ACaminho: string): boolean;
  var
    vNome: string;
  begin
    Result := False;
    for vNome in AReceita.Delphi.FornecePacotes do
      if not FileExists(IncludeTrailingPathDelimiter(ACaminho) + vNome + '.dcp') and
         not FileExists(IncludeTrailingPathDelimiter(ACaminho) + vNome +
                        FIDE.SufixoPacote + '.dcp') then
        Exit;
    Result := True;
  end;

begin
  AVersao := '';
  APastaUnidade := '';
  APastaDcp := '';
  vMinimo := AReceita.Delphi.Minimo;
  GarantirRegistro;
  vItens := TStringList.Create;
  vPastas := TStringList.Create;
  try
    vItens.StrictDelimiter := True;
    vItens.Delimiter := ';';
    vItens.DelimitedText := FRegistro.LerValor(FRegistro.ChaveLibrary(APlataforma),
                                               'Search Path');
    for vPasta in vItens do
    begin
      vValor := FRegistro.Expandir(Trim(vPasta), APlataforma);
      if (vValor <> '') and (Pos('$(', vValor) = 0) then
        vPastas.Add(IncludeTrailingPathDelimiter(vValor));
    end;
    // a biblioteca da IDE vale mesmo fora do path (num registro sem ela)
    vPastas.Add(FIDE.RootDir + 'lib' + PathDelim + LowerCase(APlataforma) + PathDelim +
                'release' + PathDelim);

    // a primeira pasta que tem a unidade e a que o compilador usa
    for vPasta in vPastas do
      if FileExists(vPasta + vMinimo.Arquivo) or
         FileExists(vPasta + vMinimo.Unidade + '.dcu') or
         FileExists(vPasta + vMinimo.Unidade + '.pas') then
      begin
        APastaUnidade := vPasta;
        Break;
      end;
    if APastaUnidade = '' then
      Exit;

    AVersao := vMinimo.LerVersao(APastaUnidade + vMinimo.Arquivo);
    if DaIDE(APastaUnidade) then
    begin
      if AVersao = '' then
        AVersao := vMinimo.LerVersao(IncludeTrailingPathDelimiter(FIDE.RootDir +
                     SetDirSeparators(vMinimo.PastaIDE)) + vMinimo.Arquivo);
      // a IDE sem os fontes: o que se sabe daquele Delphi
      vProduto := ProdutoPorNome(vMinimo.IDETraz);
      if (AVersao = '') and (vProduto >= 0) and
         (CompararVersoes(FIDE.Versao, DelphiProdutos[vProduto].VersaoNum) >= 0) then
        AVersao := vMinimo.Versao;
      Exit;
    end;

    vPastas.Add(IncludeTrailingPathDelimiter(PastaDcpDe(APlataforma)));
    if FIDE.CommonDir <> '' then
      vPastas.Add(FIDE.CommonDir + 'Dcp' + PathDelim);
    for vPasta in vPastas do
      if not DaIDE(vPasta) and TemDcp(vPasta) then
      begin
        APastaDcp := vPasta;
        Break;
      end;
  finally
    vPastas.Free;
    vItens.Free;
  end;
end;

function TInstalacaoDelphi.DependenciaDaIDE(AReceita: TReceita): string;
var
  vVersao, vUnidade, vDcp, vPlat, vRaiz, vRepo, vRef, vCommit: string;
  vAntigos: TStringList;
begin
  Result := '';
  // fora da faixa da regra, fica como a IDE tem
  if not Substitui(AReceita) then
    Exit(Format(cmDepDaIDE, [AReceita.Nome, FIDE.Nome]));

  CopiaEmUso(AReceita, 'win32', vVersao, vUnidade, vDcp);
  if vUnidade = '' then
  begin
    Logar(Format(cmDepIDESem, [AReceita.Nome, FIDE.Nome]));
    Exit;
  end;
  // copia do usuario que nao diz a versao: nao se troca o que nao se conhece
  if ((vVersao <> '') or SameText(Copy(vUnidade, 1, Length(FIDE.RootDir)),
                                  FIDE.RootDir)) and
     (CompararVersoes(vVersao, AReceita.Delphi.Minimo.Versao) < 0) then
  begin
    Logar(Format(cmDepIDEAntiga, [AReceita.Nome, vVersao, FIDE.Nome,
                                  AReceita.Delphi.Minimo.Versao]));
    Exit;
  end;
  Result := Trim(AReceita.Nome + ' ' + vVersao) + ' (' +
            ExcludeTrailingPathDelimiter(vUnidade) + ')';
  if SameText(Copy(vUnidade, 1, Length(FIDE.RootDir)), FIDE.RootDir) then
    Exit;
  if vDcp = '' then
  begin
    Logar(Format(cmDepIDESemDcp, [AReceita.Nome, vUnidade]));
    Exit('');
  end;

  // a copia que o instalador pos: falta terminar quando uma plataforma desta
  // rodada nao a tem
  vRaiz := ExpandFileName(vDcp + '..' + PathDelim + '..' + PathDelim + '..');
  LerMarca(vRaiz, vRepo, vRef, vCommit);
  if vRepo = '' then
    Exit;
  for vPlat in FPlataformas do
    if (FIDE.Plataformas.IndexOf(LowerCase(vPlat)) >= 0) and not SameText(vPlat, 'win32') then
    begin
      CopiaEmUso(AReceita, vPlat, vVersao, vUnidade, vDcp);
      if vDcp = '' then
        Exit('');
    end;
  // a IDE reparada pelo instalador dela traz os antigos de volta: saem de novo
  vAntigos := TStringList.Create;
  try
    ArquivosDaTroca(AcaoTroca(AReceita), vAntigos);
    if vAntigos.Count > 0 then
    begin
      Logar(Format(cmDepIDEVoltou, [AReceita.Nome, FIDE.Nome]));
      Result := '';
    end;
  finally
    vAntigos.Free;
  end;
end;

procedure TInstalacaoDelphi.PacotesComAntigo(AReceita: TReceita; const ALista: string;
  AResultado: TStrings);
var
  vValores, vDesligados, vAlvos, vPastas, vVisitados, vLidos, vNovos: TStringList;
  vValor, vArquivo, vNome: string;
  vAcao: TAcaoReceita;
  vExistente: TInstalacaoExistente;
  vInt: integer;
begin
  AResultado.Clear;
  GarantirRegistro;
  vValores := TStringList.Create;
  vDesligados := TStringList.Create;
  vAlvos := TStringList.Create;
  vPastas := TStringList.Create;
  vVisitados := TStringList.Create;
  vNovos := TStringList.Create;
  try
    // os que a troca poe de novo nao deixam de carregar
    vNovos.CaseSensitive := False;
    vAcao := AcaoTroca(AReceita);
    if vAcao <> nil then
    begin
      for vNome in vAcao.Arquivos do
        vNovos.Add(ExtractFileName(SetDirSeparators(vNome)) + FIDE.SufixoPacote + '.bpl');
      if vAcao.CondicaoIDE.Satisfaz(FIDE, True) then
        for vNome in vAcao.PacotesIDE do
          if FileExists(FIDE.RootDir + SetDirSeparators(vNome) + '.dpk') then
            vNovos.Add(ExtractFileName(SetDirSeparators(vNome)) + FIDE.SufixoPacote +
                       '.bpl');
    end;
    if FModulosDe <> AReceita.Nome then
      FModulosIDE.Clear;
    FModulosDe := AReceita.Nome;
    // nem os do RAL: a rodada os recompila, ou os tira por conta propria
    vExistente := Existente;
    try
      for vInt := 0 to Pred(vExistente.Pacotes.Count) do
        vNovos.Add(ExtractFileName(FRegistro.Expandir(vExistente.Pacotes.ValueFromIndex[vInt])));
    finally
      vExistente.Free;
    end;
    vAlvos.CaseSensitive := False;
    for vNome in AReceita.Delphi.FornecePacotes do
      vAlvos.Add(vNome + FIDE.SufixoPacote + '.bpl');
    vPastas.Add(FIDE.RootDir + 'bin');
    vPastas.Add(PastaBplDe('win32'));
    if FIDE.CommonDir <> '' then
      vPastas.Add(FIDE.CommonDir + 'Bpl');

    FRegistro.ListarValores('Disabled Packages', vDesligados);
    for vInt := 0 to Pred(vDesligados.Count) do
      vDesligados[vInt] := LowerCase(ExtractFileName(FRegistro.Expandir(vDesligados[vInt])));
    FRegistro.ListarValores(ALista, vValores);
    for vValor in vValores do
    begin
      vArquivo := FRegistro.Expandir(vValor);
      if (vDesligados.IndexOf(LowerCase(ExtractFileName(vArquivo))) >= 0) or
         (vNovos.IndexOf(ExtractFileName(vArquivo)) >= 0) then
        Continue;
      // os da IDE nao mudam numa rodada: o que se leu deles vale para a proxima
      if SameText(Copy(vArquivo, 1, Length(FIDE.RootDir)), FIDE.RootDir) then
        vLidos := FModulosIDE
      // com o novo ja em uso, os do usuario foram compilados contra ele: o nome
      // do .bpl e o mesmo
      else if FTrocaFeita then
        Continue
      else
        vLidos := vVisitados;
      if DependeDe(vArquivo, vAlvos, vPastas, vLidos) then
        AResultado.Add(vValor);
    end;
  finally
    vNovos.Free;
    vVisitados.Free;
    vPastas.Free;
    vAlvos.Free;
    vDesligados.Free;
    vValores.Free;
  end;
end;

function TInstalacaoDelphi.IDEUsaAntigo(AReceita: TReceita): string;
var
  vPacotes: TStringList;
begin
  Result := '';
  vPacotes := TStringList.Create;
  try
    PacotesComAntigo(AReceita, 'Known IDE Packages', vPacotes);
    if vPacotes.Count > 0 then
      Result := Format(cmDepIDEUsa, [AReceita.Nome, FIDE.Nome,
                                     ExtractFileName(vPacotes[0])]);
  finally
    vPacotes.Free;
  end;
end;

function TInstalacaoDelphi.DesligarPacotesComAntigo(AReceita: TReceita): boolean;
var
  vPacotes: TStringList;
  vValor: string;
begin
  Result := True;
  vPacotes := TStringList.Create;
  try
    PacotesComAntigo(AReceita, 'Known Packages', vPacotes);
    // Disabled Packages e o que a IDE escreve quando se desmarca o pacote em
    // Component > Install Packages: ele continua na lista
    for vValor in vPacotes do
      if FTirarDaIDE.IndexOf(Copy(FRegistro.Expandir(vValor), Length(FIDE.RootDir) + 1,
                                  MaxInt)) >= 0 then
      begin
        // o arquivo dele sai da IDE junto com o antigo
        Logar('  Known Packages -= ' + vValor);
        if not FRegistro.Remover('Known Packages', vValor) then
          Result := False;
      end
      else if FRegistro.Escrever('Disabled Packages', vValor,
                            FRegistro.LerValor('Known Packages', vValor)) then
        Logar('  Disabled Packages += ' + vValor)
      else
        Result := False;
  finally
    vPacotes.Free;
  end;
end;

procedure TInstalacaoDelphi.DescreverTroca(AReceita: TReceita; AResultado: TStrings);
var
  vPacotes: TStringList;
  vVersao, vUnidade, vDcp, vValor, vIDE, vOutros: string;

  procedure Juntar(var ATexto: string);
  begin
    if ATexto <> '' then
      ATexto := ATexto + ', ';
    ATexto := ATexto + ChangeFileExt(ExtractFileName(vValor), '');
  end;

begin
  if not Substitui(AReceita) then
    Exit;
  CopiaEmUso(AReceita, 'win32', vVersao, vUnidade, vDcp);
  FTrocaFeita := (vUnidade <> '') and
                 (CompararVersoes(vVersao, AReceita.Delphi.Minimo.Versao) >= 0);
  if vUnidade = '' then
    AResultado.Add(Format(cmTrocaSemAntiga, [FIDE.Nome, AReceita.Nome]))
  // o novo ja esta em uso e a IDE foi reparada
  else if FTrocaFeita then
    AResultado.Add(Trim(Format(cmDepIDEVoltou, [AReceita.Nome, FIDE.Nome])))
  else
    AResultado.Add(Format(cmTrocaVersao, [AReceita.Nome, vVersao, FIDE.Nome,
                                          AReceita.Delphi.Minimo.Versao]));
  // cada plataforma tem as pastas dela: onde o novo nao compila fica o da IDE
  vIDE := '';
  for vValor in FIDE.Plataformas do
    if (AcaoTroca(AReceita).Plataformas.Count > 0) and
       (AcaoTroca(AReceita).Plataformas.IndexOf(LowerCase(vValor)) < 0) then
      vIDE := vIDE + IfThen(vIDE <> '', ', ', '') + PlataformaRegistro(vValor);
  if vIDE <> '' then
    AResultado.Add(Format(cmTrocaPlataformas, [AReceita.Nome, vIDE]));
  // o DataSnap do XE foi compilado contra o Indy dele e nao tem conserto; do XE2
  // em diante ele passa por uma camada a parte
  if CompararVersoes(FIDE.Versao, DelphiProdutos[ProdutoPorNome('XE2')].VersaoNum) < 0 then
    AResultado.Add(Format(cmTrocaDataSnap, [FIDE.Nome, AReceita.Nome]))
  // e no XE2 os fontes dessa camada nao compilam com o novo
  else if not AcaoTroca(AReceita).CondicaoIDE.Satisfaz(FIDE, True) then
    AResultado.Add(Format(cmTrocaDataSnapHTTP, [FIDE.Nome, AReceita.Nome]));
  vIDE := '';
  vOutros := '';
  vPacotes := TStringList.Create;
  try
    PacotesComAntigo(AReceita, 'Known Packages', vPacotes);
    for vValor in vPacotes do
      if SameText(Copy(FRegistro.Expandir(vValor), 1, Length(FIDE.RootDir)),
                  FIDE.RootDir) then
        Juntar(vIDE)
      else
        Juntar(vOutros);
  finally
    vPacotes.Free;
  end;
  if vIDE <> '' then
    AResultado.Add(Format(cmTrocaDaIDE, [AReceita.Nome, vIDE]));
  if vOutros <> '' then
    AResultado.Add(Format(cmTrocaOutros, [AReceita.Nome, vOutros]));
  // mais de uma copia com o mesmo nome: o Windows pode carregar a errada
  vPacotes := TStringList.Create;
  try
    OutrasCopias(AReceita, vPacotes);
    for vValor in vPacotes do
      AResultado.Add(Format(cmTrocaOutraCopia, [AReceita.Nome, vValor]));
  finally
    vPacotes.Free;
  end;
end;

function TInstalacaoDelphi.AcharDcp(const APasta, ANome: string): string;
var
  vBusca: TSearchRec;
  vPasta: string;
begin
  Result := '';
  if (APasta = '') or not DirectoryExists(APasta) then
    Exit;
  vPasta := IncludeTrailingPathDelimiter(APasta);
  if Pos('*', ANome) > 0 then
  begin
    if FindFirst(vPasta + ANome + '.dcp', faAnyFile, vBusca) = 0 then
    begin
      Result := vPasta + vBusca.Name;
      SysUtils.FindClose(vBusca);
    end;
  end
  else if FileExists(vPasta + ANome + '.dcp') then
    Result := vPasta + ANome + '.dcp'
  else if FileExists(vPasta + ANome + FIDE.SufixoPacote + '.dcp') then
    Result := vPasta + ANome + FIDE.SufixoPacote + '.dcp';
end;

function TInstalacaoDelphi.DcpNaPlataforma(AReceita: TReceita;
  const APlataforma: string; out APasta: string): boolean;
var
  vPastas, vItens: TStringList;
  vInt: integer;
  vPasta, vValor: string;
  vPorDcp: boolean;
begin
  APasta := '';
  Result := False;
  vPorDcp := False;
  GarantirRegistro;
  vPastas := TStringList.Create;
  vItens := TStringList.Create;
  try
    vPastas.Add(PastaSaida(APlataforma, 'Package DCP Output', ''));
    if SameText(APlataforma, 'win32') then
      vPastas.Add(FIDE.CommonDir + 'Dcp')
    else
      vPastas.Add(FIDE.CommonDir + 'Dcp' + PathDelim + APlataforma);
    vPastas.Add(FIDE.RootDir + 'lib' + PathDelim + LowerCase(APlataforma) + PathDelim +
                'release');
    vItens.StrictDelimiter := True;
    vItens.Delimiter := ';';
    vItens.DelimitedText := FRegistro.LerValor(FRegistro.ChaveLibrary(APlataforma),
                                               'Search Path');
    for vPasta in vItens do
    begin
      vValor := FRegistro.Expandir(Trim(vPasta), APlataforma);
      if (vValor <> '') and (Pos('$(', vValor) = 0) then
        vPastas.Add(vValor);
    end;
    for vInt := 0 to Pred(AReceita.Delphi.Deteccao.Count) do
    begin
      if AReceita.Delphi.Deteccao.Names[vInt] <> 'dcp' then
        Continue;
      vPorDcp := True;
      for vPasta in vPastas do
      begin
        // a pasta do Win32 no path de outra plataforma: o .dcp dela nao serve
        if not SameText(APlataforma, 'win32') and
           (MesmaPasta(vPasta, FIDE.CommonDir + 'Dcp') or
            MesmaPasta(vPasta, PastaSaida('win32', 'Package DCP Output', ''))) then
          Continue;
        if AcharDcp(vPasta, AReceita.Delphi.Deteccao.ValueFromIndex[vInt]) <> '' then
        begin
          APasta := ExcludeTrailingPathDelimiter(vPasta);
          Exit(True);
        end;
      end;
    end;
    // achada pelos fontes (variavel, unidade): serve a qualquer plataforma
    Result := not vPorDcp;
  finally
    vItens.Free;
    vPastas.Free;
  end;
end;

function TInstalacaoDelphi.RaizInstalada(AReceita: TReceita;
  out APastaDpk: string): string;
var
  vPastas: TStringList;
  vArquivo, vPasta, vRaiz: string;
  vInt, vNivel: integer;
  vBusca: TSearchRec;
begin
  Result := '';
  APastaDpk := '';
  for vInt := 0 to Pred(AReceita.Delphi.Acoes.Count) do
    if AReceita.Delphi.Acao(vInt).Tipo = taDpk then
      APastaDpk := AReceita.Delphi.Acao(vInt).Pastas.Values[FIDE.BDSVersao];
  if APastaDpk = '' then
    Exit;
  vPastas := TStringList.Create;
  try
    for vArquivo in AReceita.Delphi.Busca do
      PastasNoLibraryPath(vArquivo, vPastas);
    // <raiz>\src\component -> <raiz>
    for vPasta in vPastas do
    begin
      vRaiz := vPasta;
      for vNivel := 1 to 4 do
      begin
        vRaiz := ExcludeTrailingPathDelimiter(ExtractFilePath(vRaiz));
        if (vRaiz = '') or (Pos(PathDelim, vRaiz) = 0) then
          Break;
        if FindFirst(IncludeTrailingPathDelimiter(vRaiz) + SetDirSeparators(APastaDpk) +
                     PathDelim + '*.dpk', faAnyFile, vBusca) = 0 then
        begin
          SysUtils.FindClose(vBusca);
          Exit(IncludeTrailingPathDelimiter(vRaiz));
        end;
      end;
    end;
  finally
    vPastas.Free;
  end;
end;

procedure TInstalacaoDelphi.CompletarPlataformas(AReceita: TReceita; ALista: TList);
var
  vPlat, vPasta, vPastaDpk, vRaiz, vMotivo, vNomes: string;
  vCaminhos: TStringList;
  vInt: integer;
  vInstalar: boolean;
begin
  if FSomenteLibraryPath then
    Exit;
  for vPlat in FPlataformas do
  begin
    if FIDE.Plataformas.IndexOf(LowerCase(vPlat)) < 0 then
      Continue;
    if DcpNaPlataforma(AReceita, vPlat, vPasta) then
    begin
      if vPasta <> '' then
        FCaminhosPlataforma.Add(vPlat + '=' + vPasta);
      Continue;
    end;

    vRaiz := RaizInstalada(AReceita, vPastaDpk);
    if vRaiz <> '' then
    begin
      Logar(Format(cmDepCompletando, [AReceita.Nome, PlataformaRegistro(vPlat), vRaiz]));
      vInstalar := False;
      for vInt := 0 to Pred(AReceita.Delphi.Acoes.Count) do
        if AReceita.Delphi.Acao(vInt).Tipo = taDpk then
          vInstalar := AReceita.Delphi.Acao(vInt).Instalar;
      if CompilarPasta(AReceita, vRaiz, vPastaDpk, vInstalar, False, vPlat) then
      begin
        // os fontes dela entram no path da plataforma, como ja estao no Win32
        vCaminhos := TStringList.Create;
        try
          for vPasta in AReceita.Delphi.Busca do
            PastasNoLibraryPath(vPasta, vCaminhos, vPlat);
          if vCaminhos.Count = 0 then
          begin
            CaminhosDaReceita(AReceita, vRaiz, vCaminhos);
            if FRegistro.AdicionarCaminhos(vPlat, 'Search Path', vCaminhos) < 0 then
              FAvisos.Add(Format(cmDepFalhou, [AReceita.Nome]));
          end;
        finally
          vCaminhos.Free;
        end;
        Continue;
      end;
    end;

    // so o que a usa fica de fora, e so nesta plataforma
    vNomes := '';
    vMotivo := Format(cmDepSemPlataforma, [AReceita.Nome, PlataformaRegistro(vPlat)]);
    for vInt := 0 to Pred(ALista.Count) do
      if AReceita.Atende(TPacote(ALista[vInt])) then
      begin
        FSemDependencia.Add(vPlat + '|' + TPacote(ALista[vInt]).Nome + '=' + vMotivo);
        vNomes := vNomes + IfThen(vNomes <> '', ', ', '') + TPacote(ALista[vInt]).Nome;
      end;
    Logar('  ' + vMotivo);
    FAvisosPlataforma.Add(Format(wmDepSemPlataforma,
      [AReceita.Nome, PlataformaRegistro(vPlat), vNomes]));
  end;
end;

function TInstalacaoDelphi.DependenciaNaIDE(AReceita: TReceita): string;
var
  vInt: integer;
  vTipo, vNome, vValor, vPasta: string;
  vPastas, vItens: TStringList;
begin
  Result := '';
  if not AReceita.Delphi.Existe then
    Exit;
  GarantirRegistro;
  vPastas := TStringList.Create;
  vItens := TStringList.Create;
  try
    for vInt := 0 to Pred(AReceita.Delphi.Deteccao.Count) do
    begin
      vTipo := AReceita.Delphi.Deteccao.Names[vInt];
      vNome := AReceita.Delphi.Deteccao.ValueFromIndex[vInt];

      if vTipo = 'variavel' then
      begin
        // a variavel da IDE existe e aponta para uma pasta que existe
        vValor := FRegistro.LerValor('Environment Variables', vNome);
        if (vValor <> '') and DirectoryExists(FRegistro.Expandir(vValor)) then
          Exit(Format('$(%s) = %s', [vNome, vValor]));
      end
      else if vTipo = 'unidade' then
      begin
        // a unidade esta numa pasta do library path (Win32)
        vItens.StrictDelimiter := True;
        vItens.Delimiter := ';';
        vItens.DelimitedText := FRegistro.LerValor(FRegistro.ChaveLibrary('win32'),
                                                   'Search Path');
        for vPasta in vItens do
        begin
          vValor := FRegistro.Expandir(Trim(vPasta));
          if (vValor <> '') and (Pos('$(', vValor) = 0) and
             FileExists(IncludeTrailingPathDelimiter(vValor) + vNome) then
            Exit(Format(cmNoLibraryPath, [vNome, Trim(vPasta)]));
        end;
      end
      else if vTipo = 'dcp' then
      begin
        // o .dcp onde a IDE procura pacotes de terceiros: com o sufixo da IDE,
        // sem ele, ou pelo curinga da receita (uniGUI*Core)
        vPastas.Clear;
        vPastas.Add(PastaSaida('win32', 'Package DCP Output', ''));
        vPastas.Add(FIDE.CommonDir + 'Dcp');
        vPastas.Add(FIDE.RootDir + 'lib' + PathDelim + 'win32' + PathDelim + 'release');
        for vPasta in vPastas do
        begin
          vValor := AcharDcp(vPasta, vNome);
          if vValor <> '' then
            Exit(vValor);
        end;
      end;
    end;
  finally
    vItens.Free;
    vPastas.Free;
  end;
end;

function TInstalacaoDelphi.ExpandirDep(const ACaminho, ARaiz: string): string;
var
  vInt: integer;
begin
  Result := ExpandirRaiz(ACaminho, ARaiz);
  // primeiro o que esta rodada definiu (vale simulando), depois a IDE
  for vInt := 0 to Pred(FVariaveisDeps.Count) do
    Result := StringReplace(Result, '$(' + FVariaveisDeps.Names[vInt] + ')',
                            ExcludeTrailingPathDelimiter(
                              FVariaveisDeps.ValueFromIndex[vInt]),
                            [rfReplaceAll, rfIgnoreCase]);
  Result := FRegistro.Expandir(Result);
end;

procedure TInstalacaoDelphi.CaminhosDaReceita(AReceita: TReceita;
  const ARaiz: string; ALista: TStrings);
var
  vInt: integer;
  vAcao: TAcaoReceita;
  vCaminho, vPasta: string;
begin
  for vInt := 0 to Pred(AReceita.Delphi.Acoes.Count) do
  begin
    vAcao := AReceita.Delphi.Acao(vInt);
    if (vAcao.Tipo <> taLibPath) or not vAcao.Condicao.Satisfaz(FIDE, True) then
      Continue;
    for vCaminho in vAcao.Caminhos do
    begin
      vPasta := ExcludeTrailingPathDelimiter(ExpandirDep(vCaminho, ARaiz));
      if (Pos('$(', vPasta) = 0) and DirectoryExists(vPasta) and
         (ALista.IndexOf(vPasta) < 0) then
        ALista.Add(vPasta);
    end;
  end;
end;

function TInstalacaoDelphi.PastaDcpTroca(const ARaiz, APlataforma: string): string;
begin
  Result := IncludeTrailingPathDelimiter(ARaiz) + PastaDcpDaTroca + PathDelim +
            FIDE.SufixoPacote + PathDelim + LowerCase(APlataforma);
end;

function TInstalacaoDelphi.GerarDpkTroca(AReceita: TReceita; ALista: TStrings;
  const ARaiz, AOnde: string; ADaIDE: boolean): boolean;
var
  vTexto: TStringList;
  vRegex: TRegExpr;
  vItem, vNomes, vOrigem, vDestino, vConteudo, vFontes: string;
begin
  Result := False;
  vNomes := '';
  for vItem in ALista do
    vNomes := vNomes + IfThen(vNomes <> '', '|', '') + ExtractFileName(SetDirSeparators(vItem));

  // os .dpk com o nome dos da IDE (IndyCore, e nao IndyCore190): e por ele que
  // "requires IndyCore" acha o .dcp, e o sufixo da ao .bpl o nome do antigo
  vTexto := TStringList.Create;
  vRegex := TRegExpr.Create;
  try
    vRegex.ModifierI := True;
    for vItem in ALista do
    begin
      if ADaIDE then
        vOrigem := FIDE.RootDir + SetDirSeparators(vItem)
      else
        vOrigem := IncludeTrailingPathDelimiter(ARaiz) + SetDirSeparators(vItem) +
                   FIDE.SufixoPacote;
      if not FileExists(vOrigem + '.dpk') then
      begin
        // cada Delphi traz os seus
        if ADaIDE then
          Continue;
        Logar(Format(emDepSemDpk, [AReceita.Nome, vOrigem + '.dpk']));
        Exit;
      end;
      vTexto.LoadFromFile(vOrigem + '.dpk');
      vConteudo := vTexto.Text;
      if not ADaIDE then
      begin
        vRegex.Expression := '\b(' + vNomes + ')' + FIDE.SufixoPacote + '\b';
        vConteudo := vRegex.Replace(vConteudo, '$1', True);
      end;
      vRegex.Expression := '\{\$LIBSUFFIX[^}]*\}';
      vConteudo := vRegex.Replace(vConteudo, '', False);
      vRegex.Expression := '(\bpackage\s+\w+\s*;)';
      vConteudo := vRegex.Replace(vConteudo, '$1' + LineEnding + '{\$LIBSUFFIX ''' +
                                  FIDE.SufixoPacote + '''}', True);
      vRegex.Expression := '(\bin\s+'')([^'']+'')';
      if not ADaIDE then
        vConteudo := vRegex.Replace(vConteudo, '$1..\\..\\' +
          StringReplace(ExtractFilePath(StringReplace(vItem, '/', '\', [rfReplaceAll])),
                        '\', '\\', [rfReplaceAll]) + '$2', True);
      Result := True;
      if FSimular then
        Continue;
      // os da IDE compilam de uma copia dos fontes dela, ao lado do .dpk: nada
      // e escrito na pasta dela
      if ADaIDE then
      begin
        vFontes := vConteudo;
        ForceDirectories(IncludeTrailingPathDelimiter(ARaiz) + SetDirSeparators(AOnde));
        if vRegex.Exec(vFontes) then
          repeat
            vDestino := Copy(vRegex.Match[2], 1, Length(vRegex.Match[2]) - 1);
            if (ExtractFileName(vDestino) = vDestino) and
               not CopiarArquivo(ExtractFilePath(vOrigem) + vDestino,
                                 IncludeTrailingPathDelimiter(ARaiz) +
                                 SetDirSeparators(AOnde) + PathDelim + vDestino) then
              Logar(Format(emPromoverGravar, [vDestino]));
          until not vRegex.ExecNext;
      end;
      vDestino := IncludeTrailingPathDelimiter(ARaiz) + SetDirSeparators(AOnde) +
                  PathDelim + ExtractFileName(SetDirSeparators(vItem));
      ForceDirectories(ExtractFilePath(vDestino));
      vTexto.Text := vConteudo;
      vTexto.SaveToFile(vDestino + '.dpk');
      if FileExists(vOrigem + '.res') then
        CopiarArquivo(vOrigem + '.res', vDestino + '.res');
    end;
  finally
    vRegex.Free;
    vTexto.Free;
  end;
end;

function TInstalacaoDelphi.TrocarNavegacao(AReceita: TReceita; const ARaiz: string): boolean;
var
  vPlataformas, vCaminhos: TStringList;
  vPlat, vItem, vPasta: string;
begin
  Result := True;
  vPlataformas := TStringList.Create;
  vCaminhos := TStringList.Create;
  try
    for vItem in AcaoTroca(AReceita).Arquivos do
    begin
      vPasta := ExcludeTrailingPathDelimiter(IncludeTrailingPathDelimiter(ARaiz) +
                  ExtractFilePath(SetDirSeparators(vItem)));
      if vCaminhos.IndexOf(vPasta) < 0 then
        vCaminhos.Add(vPasta);
    end;
    // source\Indy10\System -> source\Indy10
    vPasta := ExtractFileDir(FIDE.RootDir + SetDirSeparators(AReceita.Delphi.Minimo.PastaIDE));
    PlataformasDaTroca(AcaoTroca(AReceita), vPlataformas);
    for vPlat in vPlataformas do
      if FRegistro.TrocarCaminhos(vPlat, 'Browsing Path', vPasta, vCaminhos) < 0 then
        Result := False;
    vCaminhos.Clear;
    for vPlat in vPlataformas do
      if FRegistro.TrocarCaminhos(vPlat, 'Search Path', vPasta, vCaminhos) < 0 then
        Result := False;
  finally
    vCaminhos.Free;
    vPlataformas.Free;
  end;
end;

function TInstalacaoDelphi.CompilarSubstituicao(AReceita: TReceita;
  AAcao: TAcaoReceita; const ARaiz: string): boolean;
var
  vCaminhos, vPlataformas: TStringList;
  vItem, vPasta, vPlat, vCaminho, vNomes, vUnidades: string;
begin
  Result := False;
  vPasta := PastaDpkTroca + '/' + FIDE.SufixoPacote;
  if not GerarDpkTroca(AReceita, AAcao.Arquivos, ARaiz, vPasta, False) then
    Exit;
  ArquivosDaTroca(AAcao, FTirarDaIDE);
  if FSimular then
    Exit(True);

  // o RAL compila contra estes, e nao contra os da IDE, que so saem dela depois
  // de tudo compilado
  for vPlat in FPlataformas do
  begin
    FCaminhosPrimeiro.Add(vPlat + '=' + FPastaPreparo + vPlat + PathDelim + 'dcp');
    for vItem in AAcao.Arquivos do
    begin
      vCaminho := ExcludeTrailingPathDelimiter(IncludeTrailingPathDelimiter(ARaiz) +
                    ExtractFilePath(SetDirSeparators(vItem)));
      if FCaminhosPrimeiro.IndexOf(vPlat + '=' + vCaminho) < 0 then
        FCaminhosPrimeiro.Add(vPlat + '=' + vCaminho);
    end;
  end;
  Result := CompilarPasta(AReceita, ARaiz, vPasta, True, True);
  if not Result then
    Exit;

  // os pacotes da IDE que usam o antigo e cujo fonte ela traz; o que nao
  // compila contra o novo so deixa de carregar
  if AAcao.CondicaoIDE.Satisfaz(FIDE, True) and
     GerarDpkTroca(AReceita, AAcao.PacotesIDE, ARaiz, vPasta + '-ide', True) then
    if not CompilarPasta(AReceita, ARaiz, vPasta + '-ide', True, True) then
    begin
      vNomes := '';
      vPlataformas := TStringList.Create;
      try
        FRegistro.ListarValores('Known Packages', vPlataformas);
        for vItem in AAcao.PacotesIDE do
          for vCaminho in vPlataformas do
            if SameText(ExtractFileName(FRegistro.Expandir(vCaminho)),
                        ExtractFileName(SetDirSeparators(vItem)) + FIDE.SufixoPacote +
                        '.bpl') then
            begin
              vNomes := vNomes + IfThen(vNomes <> '', ', ', '') +
                        ExtractFileName(SetDirSeparators(vItem));
              Logar('  Known Packages -= ' + vCaminho);
              if not FRegistro.Remover('Known Packages', vCaminho) then
                Result := False;
            end;
      finally
        vPlataformas.Free;
      end;
      if vNomes <> '' then
        FAvisosTroca.Add(Format(cmTrocaDaIDESai, [AReceita.Nome, vNomes]));
    end;

  // os .dcp na frente do path: quem recompilar um pacote com "requires
  // IndyCore" acha o novo; e as unidades da IDE que usavam o antigo, no fim
  vUnidades := CopiarUnidadesDaIDE(AAcao, ARaiz);
  vCaminhos := TStringList.Create;
  vPlataformas := TStringList.Create;
  try
    PlataformasDaTroca(AAcao, vPlataformas);
    for vPlat in vPlataformas do
    begin
      vCaminhos.Clear;
      if FPlataformas.IndexOf(vPlat) >= 0 then
      begin
        vCaminhos.Add(PastaDcpTroca(ARaiz, vPlat));
        if FRegistro.CaminhosNoInicio(vPlat, 'Search Path', vCaminhos) < 0 then
          Result := False;
      end;
      vCaminhos.Clear;
      if vUnidades <> '' then
        vCaminhos.Add(vUnidades);
      if FRegistro.AdicionarCaminhos(vPlat, 'Search Path', vCaminhos) < 0 then
        Result := False;
    end;
  finally
    vPlataformas.Free;
    vCaminhos.Free;
  end;
  if Result then
    Result := TrocarNavegacao(AReceita, ARaiz);
  if Result then
    Result := DesligarPacotesComAntigo(AReceita);
end;

function TInstalacaoDelphi.CompilarDpk(AReceita: TReceita; AAcao: TAcaoReceita;
  const ARaiz: string): boolean;
var
  vPasta: string;
begin
  vPasta := AAcao.Pastas.Values[FIDE.BDSVersao];
  Result := vPasta <> '';
  if Result then
    Result := CompilarPasta(AReceita, ARaiz, vPasta, AAcao.Instalar, False)
  else
    Logar(Format(emDepSemPacotesBDS, [AReceita.Nome, FIDE.Nome, FIDE.BDSVersao]));
end;

function TInstalacaoDelphi.CompilarPasta(AReceita: TReceita; const ARaiz,
  APasta: string; AInstalar, ASubstitui: boolean; const ASoPlataforma: string): boolean;
var
  vPlat, vBpl, vPastaDcp: string;
  vCatalogo: TCatalogo;
  vLista: TList;
  vBuild: TBuildDelphi;
  vInt: integer;
  vResultado: TResultadoPacote;
  vBpls, vBpls64, vRegistrar: TStringList;
  vPacote: TPacote;
begin
  Result := False;
  vCatalogo := TCatalogo.Create;
  vLista := TList.Create;
  vBpls := TStringList.Create;
  vBpls64 := TStringList.Create;
  try
    vCatalogo.PastaDelphi := APasta;
    // F22: um pacote com uma pasta por Delphi (D130...) le a desta IDE
    vCatalogo.VersaoDelphi := PastaPacotesDaIDE(FIDE);
    if not vCatalogo.Carregar(ARaiz) then
    begin
      Logar(Format(emDepSemDpk, [AReceita.Nome, ARaiz + APasta]));
      Exit;
    end;
    vCatalogo.Listar(tpDelphi, vLista);
    Result := True;

    for vPlat in FPlataformas do
    begin
      if FIDE.Plataformas.IndexOf(LowerCase(vPlat)) < 0 then
        Continue;
      if (ASoPlataforma <> '') and not SameText(vPlat, ASoPlataforma) then
        Continue;
      vBuild := TBuildDelphi.Create(FIDE, vCatalogo);
      try
        vBuild.Plataforma := vPlat;
        vBuild.Log := FLog;
        vBuild.Simular := FSimular;
        // a IDE de 64 bits carrega os de design de Win64, como os do RAL
        vBuild.Design64 := FIDE64 and SameText(vPlat, 'win64');
        // F14: compila no preparo; a pasta da IDE so recebe depois de o RAL
        // inteiro conferir
        vBuild.PastaBpl := FPastaPreparo + vPlat + PathDelim + 'bpl';
        vBuild.PastaDcp := FPastaPreparo + vPlat + PathDelim + 'dcp';
        vBuild.CaminhosExtras.Add(PastaDcpDe(vPlat));
        vPastaDcp := PastaDcpDe(vPlat);
        if ASubstitui then
        begin
          ListarPrimeiro(vPlat, vBuild.CaminhosPrimeiro);
          vPastaDcp := PastaDcpTroca(ARaiz, vPlat);
        end;
        // a pasta de fontes e do usuario: nada compilado fica nela
        if ASoPlataforma <> '' then
          vBuild.PastaDcu := FPastaPreparo + vPlat + PathDelim + 'dcu-' +
                             AReceita.Nome;
        if not vBuild.Compilar(vLista) then
          Result := False;
        if (ASoPlataforma <> '') and Result and not FSimular then
        begin
          // o .dproj pode desligar a plataforma: compilou tudo o que havia, e
          // o pacote que o RAL exige nao saiu
          Result := False;
          for vInt := 0 to Pred(AReceita.Delphi.Deteccao.Count) do
            if (AReceita.Delphi.Deteccao.Names[vInt] = 'dcp') and
               (AcharDcp(vBuild.PastaDcp,
                         AReceita.Delphi.Deteccao.ValueFromIndex[vInt]) <> '') then
              Result := True;
        end;
        FRelatorio.Add('== ' + AReceita.Nome + ' ' + PlataformaRegistro(vPlat) + ' ==');
        FRelatorio.Add(vBuild.Relatorio);
        if (ASoPlataforma <> '') and not Result then
          Continue;
        for vInt := 0 to Pred(vBuild.Total) do
        begin
          vResultado := vBuild.Resultados[vInt];
          vBpl := IncludeTrailingPathDelimiter(PastaBplDe(vPlat)) +
                  ExtractFileName(vResultado.Bpl);
          AnotarPromocao(vResultado, vBpl, IncludeTrailingPathDelimiter(vPastaDcp) +
                         ExtractFileName(vResultado.Dcp));
          if vResultado.Ok and not vResultado.Pulado and SameText(vPlat, 'win32') then
            vBpls.Values[vResultado.Nome] := vBpl;
          if FIDE64 and vResultado.Ok and not vResultado.Pulado and
             SameText(vPlat, 'win64') then
            vBpls64.Values[vResultado.Nome] := vBpl;
        end;
      finally
        vBuild.Free;
      end;
    end;

    // os de design vao para a IDE, como os do RAL — depois da promocao (F14)
    if AInstalar and (Result or not ASubstitui) and (ASubstitui or not FSoRuntime) then
    begin
      // o que troca um pacote da IDE entra nela em qualquer modo da rodada
      vRegistrar := FRegistrarDeps;
      if ASubstitui then
        vRegistrar := FRegistrarTroca;
      for vInt := 0 to Pred(vLista.Count) do
      begin
        vPacote := TPacote(vLista[vInt]);
        if vPacote.Instalavel and (vBpls.Values[vPacote.Nome] <> '') then
          vRegistrar.Add(vBpls.Values[vPacote.Nome] + '|' +
            IfThen(vPacote.Descricao <> '', vPacote.Descricao, vPacote.Nome) + '|0');
        if vPacote.Instalavel and (vBpls64.Values[vPacote.Nome] <> '') then
          vRegistrar.Add(vBpls64.Values[vPacote.Nome] + '|' +
            IfThen(vPacote.Descricao <> '', vPacote.Descricao, vPacote.Nome) + '|1');
      end;
    end;
  finally
    vBpls64.Free;
    vBpls.Free;
    vLista.Free;
    vCatalogo.Free;
  end;
end;

function TInstalacaoDelphi.AplicarDependencia(AReceita: TReceita;
  const ARaiz: string): boolean;
var
  vInt, vAdicionados: integer;
  vAcao: TAcaoReceita;
  vPlat, vValor: string;
  vCaminhos, vPlataformas: TStringList;
begin
  Result := True;
  vCaminhos := TStringList.Create;
  vPlataformas := TStringList.Create;
  try
    // F17: o path da dependencia vai para toda plataforma que recebe o do RAL,
    // ou so para as que a acao da receita lista (F20)
    // e o que substitui o da IDE, para todas as dela (F23)
    if Substitui(AReceita) then
      PlataformasDaTroca(AcaoTroca(AReceita), vPlataformas)
    else
      PlataformasDoPath(vPlataformas);
    for vInt := 0 to Pred(AReceita.Delphi.Acoes.Count) do
    begin
      vAcao := AReceita.Delphi.Acao(vInt);
      case vAcao.Tipo of
        taVariavel:
          begin
            vValor := ExcludeTrailingPathDelimiter(ExpandirRaiz(vAcao.Valor, ARaiz));
            FVariaveisDeps.Values[vAcao.Nome] := vValor;
            if not FRegistro.AceitaVariaveis then
              Continue;
            if not FRegistro.DefinirVariavel(vAcao.Nome, vValor) then
              Result := False;
          end;
        taLibPath:
          begin
            if not vAcao.Condicao.Satisfaz(FIDE, True) then
              Continue;
            vCaminhos.Clear;
            for vValor in vAcao.Caminhos do
              // uma pasta da propria IDE pode nao existir (sem os fontes)
              if (Copy(vValor, 1, 6) = '$(BDS)') and
                 not DirectoryExists(ExpandirDep(vValor, ARaiz)) then
                Continue
              else if FRegistro.AceitaVariaveis then
                vCaminhos.Add(ExpandirRaiz(vValor, ARaiz))
              else
                vCaminhos.Add(ExpandirDep(vValor, ARaiz));
            for vPlat in vPlataformas do
            begin
              if (vAcao.Plataformas.Count > 0) and
                 (vAcao.Plataformas.IndexOf(vPlat) < 0) then
                Continue;
              if vAcao.Inicio then
                vAdicionados := FRegistro.CaminhosNoInicio(vPlat, 'Search Path',
                                                           vCaminhos)
              else
                vAdicionados := FRegistro.AdicionarCaminhos(vPlat, 'Search Path',
                                                            vCaminhos);
              if vAdicionados < 0 then
                Result := False;
            end;
          end;
        taSubstituir:
          // e a primeira acao da receita: o que nao compilou nao deixa a IDE
          // apontando para ele. Vale tambem para a rodada que so escreve o
          // library path: a IDE nao fica com duas copias
          if not CompilarSubstituicao(AReceita, vAcao, ARaiz) then
            Exit(False);
        taDpk:
          if not FSomenteLibraryPath then
            if not CompilarDpk(AReceita, vAcao, ARaiz) then
              Result := False;
        taCopiarArquivo:
          if not CopiarArquivosDep(AReceita, vAcao, FIDE, ARaiz,
                                   PastaRedistDe(ARaiz, FPastaRedist), vPlataformas,
                                   FLog, FRedist) then
            Result := False;
      end;
    end;
  finally
    vPlataformas.Free;
    vCaminhos.Free;
  end;
end;

procedure TInstalacaoDelphi.PrepararDependencias(ALista: TList; AResultados: TStrings;
  AFora: TStrings);
var
  vExigidas, vFaltando, vFora, vNomes: TStringList;
  vInt, vDep, vRec, vAntes: integer;
  vArquivo: string;
  vReceita: TReceita;
  vOnde, vRaiz, vMotivo, vVersao, vMotivoVersao, vPlat, vUnidade, vDcp: string;
  vPacote: TPacote;
  vTroca: TStringList;
  vInstalou: boolean;
begin
  FCaminhosPrimeiro.Clear;
  FCaminhosPlataforma.Clear;
  FSemDependencia.Clear;
  FAvisosPlataforma.Clear;
  FAvisosTroca.Clear;
  FTirarDaIDE.Clear;
  FRegistrarTroca.Clear;
  if FReceitas = nil then
    Exit;
  vExigidas := TStringList.Create;
  // nome da receita que faltou = por que
  vFaltando := TStringList.Create;
  vFaltando.CaseSensitive := False;
  // pacotes do RAL que ficam de fora
  vFora := TStringList.Create;
  vFora.CaseSensitive := False;
  // so o que sobrou da conferencia de compatibilidade (F6)
  vNomes := NomesDaLista(ALista);
  try
    FReceitas.Exigidas(FCatalogo, tpDelphi, vNomes, vExigidas);
    for vInt := 0 to Pred(vExigidas.Count) do
    begin
      vReceita := TReceita(vExigidas.Objects[vInt]);
      Logar(Format(cmDependenciaPara, [vReceita.Nome, vExigidas[vInt]]));
      // F6: a versao que esta IDE pede; a pasta e a daquela versao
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
        if vReceita.Delphi.Minimo <> nil then
        begin
          // F23: a da IDE ja esta onde o compilador procura; outra vai na frente
          if Substitui(vReceita) then
            for vPlat in FPlataformas do
            begin
              CopiaEmUso(vReceita, vPlat, vVersao, vUnidade, vDcp);
              if vDcp <> '' then
              begin
                FCaminhosPrimeiro.Add(vPlat + '=' + ExcludeTrailingPathDelimiter(vDcp));
                FCaminhosPrimeiro.Add(vPlat + '=' + ExcludeTrailingPathDelimiter(vUnidade));
              end;
            end;
        end
        else
          CaminhosDaReceita(vReceita, '', FCaminhosExtras);
        ResolverLigados(vReceita);
        // o que o RAL inclui dela (ZComponent.inc) vem de onde a IDE a acha
        for vArquivo in vReceita.Delphi.Busca do
        begin
          vAntes := FCaminhosExtras.Count;
          PastasNoLibraryPath(vArquivo, FCaminhosExtras);
          if FCaminhosExtras.Count = vAntes then
            Logar(Format(wmBuscaForaDoPath, [vArquivo]))
          else
            Logar(Format(cmArquivoEm,
                         [vArquivo, FCaminhosExtras[Pred(FCaminhosExtras.Count)]]));
        end;
        // a deteccao olha o Win32; quem a instalou na IDE quase nunca a compilou
        // para as outras plataformas
        if vReceita.Delphi.Minimo = nil then
          CompletarPlataformas(vReceita, ALista);
        // encontrada: desinstalar nao a leva junto
        FDepsRecibo.Values[vReceita.Nome] := 'encontrada|' + vOnde;
        Continue;
      end;

      if vReceita.Pago then
        vMotivo := Format(cmDepComercial, [vReceita.Nome, vReceita.Site])
      else if vMotivoVersao <> '' then
        vMotivo := vMotivoVersao
      else if vRaiz = '' then
        vMotivo := Format(cmDepNaoBaixada, [vReceita.Nome, vVersao])
      else if vReceita.Delphi.Acoes.Count = 0 then
        vMotivo := Format(cmDepSemAcoes, [vReceita.Nome, 'Delphi'])
      else if Substitui(vReceita) and (IDEUsaAntigo(vReceita) <> '') then
        vMotivo := IDEUsaAntigo(vReceita)
      else
      begin
        Logar(Format(cmDepInstalandoDe, [vRaiz]));
        // antes de mudar o registro, que e de onde a descricao vem
        vTroca := TStringList.Create;
        try
          DescreverTroca(vReceita, vTroca);
          vInstalou := AplicarDependencia(vReceita, vRaiz);
          if vInstalou then
            FAvisosTroca.AddStrings(vTroca)
          else
          begin
            FCaminhosPrimeiro.Clear;
            FTirarDaIDE.Clear;
            FRegistrarTroca.Clear;
            FAvisosTroca.Clear;
          end;
        finally
          vTroca.Free;
        end;
        if vInstalou then
        begin
          CaminhosDaReceita(vReceita, vRaiz, FCaminhosExtras);
          ResolverLigados(vReceita);
          FDepsRecibo.Values[vReceita.Nome] := 'instalada|' + vRaiz + ' (' + vVersao +
                                               ')';
          Continue;
        end;
        vMotivo := Format(cmDepFalhou, [vReceita.Nome]);
      end;
      Logar('  ' + vMotivo);
      vFaltando.Values[vReceita.Nome] := vMotivo;
    end;

    if vFaltando.Count = 0 then
      Exit;

    // quem precisava do que faltou fica de fora, e quem depende dele tambem;
    // a lista esta em ordem de dependencia, entao uma passada basta
    for vInt := 0 to Pred(ALista.Count) do
    begin
      vPacote := TPacote(ALista[vInt]);
      vMotivo := '';
      for vRec := 0 to Pred(vFaltando.Count) do
        if FReceitas.Buscar(vFaltando.Names[vRec]).Atende(vPacote) then
          vMotivo := vFaltando.ValueFromIndex[vRec];
      if vMotivo = '' then
        for vDep := 0 to Pred(vPacote.Internos.Count) do
          if vFora.IndexOf(vPacote.Internos[vDep]) >= 0 then
            vMotivo := Format(cmDependeDeFora, [vPacote.Internos[vDep]]);
      if vMotivo <> '' then
      begin
        vFora.Add(vPacote.Nome);
        FAvisos.Add(Format(cmFicaDeFora, [vPacote.Nome, vMotivo]));
        AResultados.Add(vPacote.Nome + ': pulado — ' + vMotivo);
        if AFora <> nil then
          AFora.Values[vPacote.Nome] := vMotivo;
      end;
    end;
    for vInt := Pred(ALista.Count) downto 0 do
      if vFora.IndexOf(TPacote(ALista[vInt]).Nome) >= 0 then
        ALista.Delete(vInt);
  finally
    vNomes.Free;
    vFora.Free;
    vFaltando.Free;
    vExigidas.Free;
  end;
end;

destructor TInstalacaoDelphi.Destroy;
begin
  FForaVersao.Free;
  FPromocao.Free;
  FPlataformasSemChave.Free;
  FRedist.Free;
  FRegistrarDeps.Free;
  FRegistrar.Free;
  FSaemNomes.Free;
  FSaem.Free;
  FResultadosAntes.Free;
  FCompilar.Free;
  FCompat.Free;
  FDepsRecibo.Free;
  FArquivosRecibo.Free;
  FPacotesLigados.Free;
  FVariaveisDeps.Free;
  FPastasDependencias.Free;
  FRegistro.Free;
  FAvisos.Free;
  FFalhas.Free;
  FRelatorio.Free;
  FCaminhosExtras.Free;
  FModulosIDE.Free;
  FAvisosTroca.Free;
  FNomesAntes.Free;
  FAvisosPlataforma.Free;
  FSemDependencia.Free;
  FCaminhosPlataforma.Free;
  FGuarda.Free;
  FRegistrarTroca.Free;
  FTirarDaIDE.Free;
  FCaminhosPrimeiro.Free;
  FPlataformas.Free;
  FPacotes.Free;
  inherited Destroy;
end;

procedure TInstalacaoDelphi.Logar(const ALinha: string);
begin
  if Assigned(FLog) then
    FLog(ALinha);
end;

function TInstalacaoDelphi.PastaSaida(const APlataforma, AValor,
  APadrao: string): string;
begin
  // a IDE diz onde quer os pacotes (Tools > Options > Library); o padrao so
  // vale quando ela nao diz
  Result := Trim(FRegistro.LerValor(FRegistro.ChaveLibrary(APlataforma), AValor));
  if Result <> '' then
    Result := FRegistro.Expandir(Result, APlataforma);
  if (Result = '') or (Pos('$(', Result) > 0) then
    Result := APadrao;
end;

function TInstalacaoDelphi.PastaBplDe(const APlataforma: string): string;
begin
  // o mesmo que Executar entrega ao motor de build, e o padrao dele
  if FPastaBpl <> '' then
    Result := FPastaBpl + IfThen(SameText(APlataforma, 'win32'), '', '\' + APlataforma)
  else
    Result := PastaSaida(APlataforma, 'Package DPL Output', '');
  if (Result = '') and (FIDE.CommonDir <> '') then
  begin
    Result := FIDE.CommonDir + 'Bpl';
    if not SameText(APlataforma, 'win32') then
      Result := Result + PathDelim + APlataforma;
  end;
end;

function TInstalacaoDelphi.PastaDcpDe(const APlataforma: string): string;
begin
  if FPastaDcp <> '' then
    Result := FPastaDcp + IfThen(SameText(APlataforma, 'win32'), '', '\' + APlataforma)
  else
    Result := PastaSaida(APlataforma, 'Package DCP Output', '');
  if (Result = '') and (FIDE.CommonDir <> '') then
  begin
    Result := FIDE.CommonDir + 'Dcp';
    if not SameText(APlataforma, 'win32') and
       DirectoryExists(Result + PathDelim + APlataforma) then
      Result := Result + PathDelim + APlataforma;
  end;
end;

function TInstalacaoDelphi.BplEsperado(APacote: TPacote;
  const APlataforma: string): string;
var
  vSufixo: string;
begin
  // {$LIBSUFFIX AUTO} (o Zeos) poe o sufixo da IDE no nome do .bpl
  vSufixo := APacote.LibSuffix;
  if SameText(vSufixo, 'AUTO') then
    vSufixo := FIDE.SufixoPacote;
  Result := IncludeTrailingPathDelimiter(PastaBplDe(APlataforma)) +
            ChangeFileExt(ExtractFileName(APacote.Arquivo), '') + vSufixo + '.bpl';
end;

function TInstalacaoDelphi.DcpEsperado(APacote: TPacote;
  const APlataforma: string): string;
begin
  Result := IncludeTrailingPathDelimiter(PastaDcpDe(APlataforma)) +
            ChangeFileExt(ExtractFileName(APacote.Arquivo), '.dcp');
end;

function TInstalacaoDelphi.Presente(APacote: TPacote; const APlataforma: string;
  AArquivos: TStrings): boolean;
var
  vEstado: string;
begin
  vEstado := FResultadosAntes.Values[APlataforma + ' ' + APacote.Nome];
  // a compilacao pula o que a plataforma nao aceita (o .dproj, so de design):
  // pularia de novo
  if vEstado = 'pulado' then
    Exit(True);
  Result := (vEstado = 'ok') and
            IgualAoCompilado(BplEsperado(APacote, APlataforma), AArquivos) and
            IgualAoCompilado(DcpEsperado(APacote, APlataforma), AArquivos);
end;

function TInstalacaoDelphi.Registrado(const ABpl: string; AX64: boolean): boolean;
var
  vValores: TStringList;
  vValor, vSufixo: string;
  vAchou: boolean;
begin
  Result := False;
  vSufixo := IfThen(AX64, ' x64', '');
  vValores := TStringList.Create;
  try
    FRegistro.ListarValores('Known Packages' + vSufixo, vValores);
    vAchou := False;
    for vValor in vValores do
      if SameText(ExtractFileName(FRegistro.Expandir(vValor)), ExtractFileName(ABpl)) then
      begin
        // o mesmo .bpl de outra pasta: registrar tira o de la
        if not SameFileName(ExpandFileName(FRegistro.Expandir(vValor)),
                            ExpandFileName(ABpl)) then
          Exit;
        vAchou := True;
      end;
    if not vAchou then
      Exit;
    // desabilitado numa vez que falhou: registrar o habilita de novo
    FRegistro.ListarValores('Disabled Packages' + vSufixo, vValores);
    for vValor in vValores do
      if SameText(ExtractFileName(FRegistro.Expandir(vValor)), ExtractFileName(ABpl)) then
        Exit;
    Result := True;
  finally
    vValores.Free;
  end;
end;

function TInstalacaoDelphi.AlgumaCompilacao(APacote: TPacote): boolean;
var
  vPlat: string;
begin
  Result := False;
  for vPlat in FPlataformas do
    if FCompilar.IndexOf(vPlat + ' ' + APacote.Nome) >= 0 then
      Exit(True);
end;

procedure TInstalacaoDelphi.IncluirInstalados;
var
  vExistente: TInstalacaoExistente;
  vNomes: TStringList;
  vNome: string;

  procedure Incluir(const ANome: string);
  var
    vPacote: TPacote;
  begin
    vPacote := FCatalogo.Buscar(tpDelphi, ANome);
    if (vPacote <> nil) and (FPacotes.IndexOf(vPacote.Nome) < 0) then
      FPacotes.Add(vPacote.Nome);
  end;

begin
  if not FManterInstalados or (FCatalogo = nil) then
    Exit;
  vNomes := TStringList.Create;
  vExistente := Existente;
  try
    vExistente.ListarNomes(vNomes);
    for vNome in vNomes do
      Incluir(vNome);
    // de uma 1.x: o que a 2.0 tirou dos pacotes que ela tinha entra tambem
    IncluirHerdeiros(vExistente.Fontes, vNomes, FCatalogo, tpDelphi, FPacotes);
  finally
    vExistente.Free;
    vNomes.Free;
  end;
end;

procedure TInstalacaoDelphi.Analisar(ALista: TList; AFora: TStrings);
var
  vExistente: TInstalacaoExistente;
  vArquivos, vNomes, vCaminhos, vUnidades, vPlataformas: TStringList;
  vSimulado: TRegistroDelphi;
  vPlat: string;
  vInt, vDep: integer;
  vPacote: TPacote;
  vPrecisa, vMudaRegistro: boolean;

  procedure Sai(const AListaRegistro: string; AItens: TStrings);
  var
    vItem: integer;
    vNome, vMotivo: string;
  begin
    for vItem := 0 to Pred(AItens.Count) do
    begin
      vNome := AItens.Names[vItem];
      // F18: so runtime nao deixa nada do RAL na IDE, nem o que fica
      if (vNomes.IndexOf(vNome) >= 0) and not FSoRuntime then
        Continue;
      FSaem.Add(AListaRegistro + '|' + AItens.ValueFromIndex[vItem]);
      if FSaemNomes.IndexOfName(vNome) >= 0 then
        Continue;
      vMotivo := AFora.Values[vNome];
      if (vMotivo = '') and (vNomes.IndexOf(vNome) >= 0) then
        vMotivo := cmSaiSoRuntime;
      if (vMotivo = '') and (FCatalogo.Buscar(tpDelphi, vNome) = nil) then
        if TrocadoPor(vNome) <> '' then
          vMotivo := Format(cmSaiTrocado, [TrocadoPor(vNome)])
        else
          vMotivo := Format(cmSaiNaoExiste, [DescreverFontes(FFontesNovas)]);
      if vMotivo = '' then
        vMotivo := cmSaiNaoMarcado;
      FSaemNomes.Values[vNome] := vMotivo;
    end;
  end;

  // F22: o pacote que fica, registrado com outra bpl (PascalRALDsgn.bpl de uma
  // 1.x ou de uma 2.0 de antes das pastas por versao), sai antes de a nova
  // entrar: a IDE carregaria as duas e recusaria a segunda
  procedure SaiBplTrocado(const AListaRegistro, APlataforma: string; AItens: TStrings);
  var
    vItem: integer;
    vEsperados, vTrocados: TStringList;
    vNome: string;
  begin
    if FSoRuntime then
      Exit;
    vEsperados := TStringList.Create;
    vTrocados := TStringList.Create;
    try
      vEsperados.CaseSensitive := False;
      for vItem := 0 to Pred(ALista.Count) do
        vEsperados.Values[TPacote(ALista[vItem]).Nome] :=
          ExtractFileName(BplEsperado(TPacote(ALista[vItem]), APlataforma));
      BplsTrocados(AItens, vEsperados, vTrocados);
      for vItem := 0 to Pred(vTrocados.Count) do
      begin
        FSaem.Add(AListaRegistro + '|' + vTrocados.ValueFromIndex[vItem]);
        vNome := ExtractFileName(vTrocados.ValueFromIndex[vItem]);
        if FSaemNomes.IndexOfName(vNome) < 0 then
          FSaemNomes.Values[vNome] :=
            Format(cmSaiBplTrocado, [vEsperados.Values[vTrocados.Names[vItem]]]);
      end;
    finally
      vTrocados.Free;
      vEsperados.Free;
    end;
  end;

begin
  FCompilar.Clear;
  FRegistrar.Clear;
  FResultadosAntes.Clear;
  FSaem.Clear;
  FSaemNomes.Clear;
  GarantirRegistro;
  vExistente := Existente;
  vNomes := NomesDaLista(ALista);
  vArquivos := TStringList.Create;
  vArquivos.CaseSensitive := False;
  vCaminhos := TStringList.Create;
  vUnidades := TStringList.Create;
  vPlataformas := TStringList.Create;
  vSimulado := nil;
  try
    FFontesAtuais := FontesDaIDE(FIDE.RootDir, vExistente, FPastaRecibos);
    FFontesNovas := FontesDaPasta(FRaizFontes, FVersaoNova, FCommitNovo);
    FMudanca := MudancaDeFontes(FFontesAtuais, FFontesNovas);
    if FReinstalar and (FMudanca <> mrInstalar) then
      FMudanca := mrReinstalar;
    // F23: a IDE reparada voltou a ter os arquivos trocados: refaz tudo
    if (FMudanca = mrNada) and TrocaVoltou(ALista) then
      FMudanca := mrReinstalar;

    // o RAL registrado que a rodada nao mantem sai: o nucleo que ele exige
    // e recompilado (ou trocado) e a IDE nao o carregaria mais. So o library
    // path nao compila nada, e os pacotes ficam como estao
    if not FSomenteLibraryPath then
    begin
      Sai('Known Packages', vExistente.Pacotes);
      Sai('Known Packages x64', vExistente.Pacotes64);
      SaiBplTrocado('Known Packages', 'win32', vExistente.Pacotes);
      SaiBplTrocado('Known Packages x64', 'win64', vExistente.Pacotes64);
    end;
    if FMudanca <> mrNada then
      Exit;

    // os mesmos fontes: o que ja foi compilado deles fica; quem depende de
    // algo que vai ser compilado compila junto
    if not FSomenteLibraryPath then
    begin
      CompiladoDasFontes(FPastaRecibos, FIDE.RootDir, FFontesNovas, FResultadosAntes,
                         vArquivos);
      for vPlat in FPlataformas do
      begin
        if FIDE.Plataformas.IndexOf(LowerCase(vPlat)) < 0 then
          Continue;
        for vInt := 0 to Pred(ALista.Count) do
        begin
          vPacote := TPacote(ALista[vInt]);
          vPrecisa := not Presente(vPacote, vPlat, vArquivos);
          for vDep := 0 to Pred(vPacote.Internos.Count) do
            if FCompilar.IndexOf(vPlat + ' ' + vPacote.Internos[vDep]) >= 0 then
              vPrecisa := True;
          if vPrecisa then
            FCompilar.Add(vPlat + ' ' + vPacote.Nome);
        end;
      end;
    end;

    // o registro: pacote de design compilado e fora da lista da IDE (ou nela
    // duas vezes, ou desabilitado); library path e variavel, pelo que uma
    // escrita simulada mudaria
    vMudaRegistro := False;
    if not FSomenteLibraryPath and not FSoRuntime then
      for vInt := 0 to Pred(ALista.Count) do
      begin
        vPacote := TPacote(ALista[vInt]);
        if not vPacote.Instalavel then
          Continue;
        if ((FCompilar.IndexOf('win32 ' + vPacote.Nome) < 0) and
            (FResultadosAntes.Values['win32 ' + vPacote.Nome] = 'ok') and
            not Registrado(BplEsperado(vPacote, 'win32'), False)) or
           (FIDE64 and (FCompilar.IndexOf('win64 ' + vPacote.Nome) < 0) and
            (FResultadosAntes.Values['win64 ' + vPacote.Nome] = 'ok') and
            not Registrado(BplEsperado(vPacote, 'win64'), True)) then
        begin
          FRegistrar.Add(vPacote.Nome);
          vMudaRegistro := True;
        end;
      end;
    vSimulado := TRegistroDelphi.Create(FIDE);
    vSimulado.Chave := FRegistro.Chave;
    vSimulado.Simular := True;
    if vSimulado.AceitaVariaveis then
      vSimulado.DefinirVariavel(FNomeVariavel, FRaizFontes + 'src');
    // F17: todas as plataformas que recebem o path; uma instalada depois
    // (Manage Platforms) muda so o path dela
    PlataformasDoPath(vPlataformas);
    for vPlat in vPlataformas do
    begin
      CaminhosDaPlataforma(ALista, vPlat, vCaminhos, vUnidades);
      vSimulado.AdicionarCaminhos(vPlat, 'Search Path', vCaminhos);
    end;
    if vSimulado.TotalAlteracoes > 0 then
      vMudaRegistro := True;

    if (FCompilar.Count > 0) or (FSaem.Count > 0) or vMudaRegistro then
      FMudanca := mrModificar;
  finally
    vPlataformas.Free;
    vSimulado.Free;
    vUnidades.Free;
    vCaminhos.Free;
    vArquivos.Free;
    vNomes.Free;
    vExistente.Free;
  end;
end;

procedure TInstalacaoDelphi.TirarCaminhosQueSumiram;
var
  vSubchaves, vItens: TStringList;
  vSub, vEntrada, vNovo, vMarca, vResto: string;
  vInt: integer;
  vTirou: boolean;
begin
  if not FRegistro.AceitaVariaveis then
    Exit;
  vMarca := '$(' + FNomeVariavel + ')';
  vSubchaves := TStringList.Create;
  vItens := TStringList.Create;
  try
    if FRegistro.ChaveLibrary('win64') = 'Library' then
      vSubchaves.Add('Library')
    else
    begin
      FRegistro.ListarSubchaves('Library', vSubchaves);
      for vInt := 0 to Pred(vSubchaves.Count) do
        vSubchaves[vInt] := 'Library\' + vSubchaves[vInt];
    end;
    for vSub in vSubchaves do
    begin
      vItens.StrictDelimiter := True;
      vItens.Delimiter := ';';
      vItens.DelimitedText := FRegistro.LerValor(vSub, 'Search Path');
      vNovo := '';
      vTirou := False;
      for vInt := 0 to Pred(vItens.Count) do
      begin
        vEntrada := Trim(vItens[vInt]);
        if SameText(Copy(vEntrada, 1, Length(vMarca)), vMarca) then
        begin
          vResto := Copy(vEntrada, Length(vMarca) + 1, MaxInt);
          if not DirectoryExists(FRaizFontes + 'src' + vResto) then
          begin
            Logar(Format(cmCaminhoRemovido, [vSub, vEntrada]));
            vTirou := True;
            Continue;
          end;
        end;
        if vNovo <> '' then
          vNovo := vNovo + ';';
        vNovo := vNovo + vItens[vInt];
      end;
      if vTirou then
        FRegistro.Escrever(vSub, 'Search Path', vNovo);
    end;
  finally
    vItens.Free;
    vSubchaves.Free;
  end;
end;

procedure TInstalacaoDelphi.TirarCaminhosDe(const APasta: string);
var
  vSubchaves, vItens: TStringList;
  vSub, vEntrada, vNovo, vExpandido, vAntiga, vNova: string;
  vInt: integer;
  vTirou: boolean;

  function Dentro(const ACaminho, ARaiz: string): boolean;
  begin
    Result := (ARaiz <> '') and SameText(Copy(ACaminho, 1, Length(ARaiz)), ARaiz);
  end;

begin
  vAntiga := IncludeTrailingPathDelimiter(ExpandFileName(APasta));
  vNova := IncludeTrailingPathDelimiter(ExpandFileName(FRaizFontes));
  vSubchaves := TStringList.Create;
  vItens := TStringList.Create;
  try
    if FRegistro.ChaveLibrary('win64') = 'Library' then
      vSubchaves.Add('Library')
    else
    begin
      FRegistro.ListarSubchaves('Library', vSubchaves);
      for vInt := 0 to Pred(vSubchaves.Count) do
        vSubchaves[vInt] := 'Library\' + vSubchaves[vInt];
    end;
    for vSub in vSubchaves do
    begin
      vItens.StrictDelimiter := True;
      vItens.Delimiter := ';';
      vItens.DelimitedText := FRegistro.LerValor(vSub, 'Search Path');
      vNovo := '';
      vTirou := False;
      for vInt := 0 to Pred(vItens.Count) do
      begin
        vEntrada := vItens[vInt];
        // com $(PascalRAL) a entrada ja segue a variavel para a pasta nova
        if (Trim(vEntrada) <> '') and (Pos('$(', vEntrada) = 0) then
        begin
          vExpandido := IncludeTrailingPathDelimiter(ExpandFileName(Trim(vEntrada)));
          if Dentro(vExpandido, vAntiga) and not Dentro(vExpandido, vNova) then
          begin
            Logar(Format(cmCaminhoRemovido, [vSub, Trim(vEntrada)]));
            vTirou := True;
            Continue;
          end;
        end;
        if vNovo <> '' then
          vNovo := vNovo + ';';
        vNovo := vNovo + vEntrada;
      end;
      if vTirou then
        FRegistro.Escrever(vSub, 'Search Path', vNovo);
    end;
  finally
    vItens.Free;
    vSubchaves.Free;
  end;
end;

function TInstalacaoDelphi.TextoMudanca: string;
begin
  Result := DescreverMudanca(FMudanca, FFontesAtuais, FFontesNovas);
end;

function TInstalacaoDelphi.CaminhoParaRegistro(const ARelativo: string): string;
var
  vRel: string;
begin
  // $(PascalRAL)\base, como a wiki ensina a fazer a mao: trocar a pasta do RAL
  // depois e mudar uma variavel, nao reescrever o library path
  vRel := StringReplace(ExcludeTrailingPathDelimiter(ARelativo), '/', '\',
                        [rfReplaceAll]);
  if FRegistro.AceitaVariaveis and SameText(Copy(vRel, 1, 4), 'src\') then
    Result := '$(' + FNomeVariavel + ')\' + Copy(vRel, 5, MaxInt)
  else if SameText(vRel, 'src') and FRegistro.AceitaVariaveis then
    Result := '$(' + FNomeVariavel + ')'
  else
    Result := FRaizFontes + vRel;
end;

procedure TInstalacaoDelphi.MontarCaminhos(APacotes: TList;
  ACaminhos, AUnidades: TStrings);
var
  vInt, vSub: integer;
  vPacote: TPacote;
  vUnidade, vRel, vCaminho, vSubmodulo: string;
  vVariante: string;
begin
  ACaminhos.Clear;
  AUnidades.Clear;
  begin
    for vInt := 0 to Pred(APacotes.Count) do
    begin
      vPacote := TPacote(APacotes[vInt]);
      for vUnidade in vPacote.Unidades do
      begin
        vRel := ExtractFilePath(StringReplace(vUnidade, '/', '\', [rfReplaceAll]));
        vCaminho := CaminhoParaRegistro(vRel);
        if ACaminhos.IndexOf(vCaminho) < 0 then
        begin
          ACaminhos.Add(vCaminho);
          // uma unidade por pasta basta para achar outra copia do RAL
          AUnidades.Add(ExtractFileName(StringReplace(vUnidade, '/', '\',
                                                      [rfReplaceAll])));
        end;
      end;
    end;

    // o que o .dproj poe no caminho de busca (src\others do SaguiRAL)
    for vInt := 0 to Pred(APacotes.Count) do
      for vSub := 0 to Pred(TPacote(APacotes[vInt]).CaminhosBusca.Count) do
      begin
        vCaminho := CaminhoParaRegistro(TPacote(APacotes[vInt]).CaminhosBusca[vSub]);
        if ACaminhos.IndexOf(vCaminho) < 0 then
          ACaminhos.Add(vCaminho);
      end;

    // submodulos que os pacotes usam (kxBSON, ZSTD, brotli): o catalogo ja
    // soma os que o .dpk nao lista mas o .lpk irmao lista. A pasta com .pas
    // (a raiz, Source ou src) e a que entra no path
    for vInt := 0 to Pred(APacotes.Count) do
      for vSub := 0 to Pred(TPacote(APacotes[vInt]).Submodulos.Count) do
      begin
        vSubmodulo := StringReplace(TPacote(APacotes[vInt]).Submodulos[vSub], '/', '\',
                                    [rfReplaceAll]);
        for vVariante in TStringArray.Create('', '\Source', '\src') do
          if DirectoryExists(FRaizFontes + vSubmodulo + vVariante) and
             TemPas(FRaizFontes + vSubmodulo + vVariante) then
          begin
            vCaminho := CaminhoParaRegistro(vSubmodulo + vVariante);
            if ACaminhos.IndexOf(vCaminho) < 0 then
              ACaminhos.Add(vCaminho);
          end;
      end;
  end;
end;

function TInstalacaoDelphi.PlataformasDaReceita(AReceita: TReceita): string;
var
  vPlataformas, vNomes: TStringList;
  vInt: integer;
  vAcao: TAcaoReceita;
  vPlat: string;
begin
  Result := '';
  vPlataformas := TStringList.Create;
  vNomes := TStringList.Create;
  try
    // e o que substitui o da IDE, para todas as dela (F23)
    if Substitui(AReceita) then
      PlataformasDaTroca(AcaoTroca(AReceita), vPlataformas)
    else
      PlataformasDoPath(vPlataformas);
    for vInt := 0 to Pred(AReceita.Delphi.Acoes.Count) do
    begin
      vAcao := AReceita.Delphi.Acao(vInt);
      if vAcao.Tipo <> taLibPath then
        Continue;
      for vPlat in vPlataformas do
        if ((vAcao.Plataformas.Count = 0) or (vAcao.Plataformas.IndexOf(vPlat) >= 0)) and
           (vNomes.IndexOf(PlataformaRegistro(vPlat)) < 0) then
          vNomes.Add(PlataformaRegistro(vPlat));
    end;
    Result := StringReplace(vNomes.CommaText, ',', ', ', [rfReplaceAll]);
  finally
    vNomes.Free;
    vPlataformas.Free;
  end;
end;

procedure TInstalacaoDelphi.PlataformasDoPath(AResultado: TStrings);
var
  vPlat: string;
  vNucleo: TPacote;
begin
  AResultado.Clear;
  FPlataformasSemChave.Clear;
  // as compiladas primeiro: recebem tudo o que compilou
  for vPlat in FPlataformas do
    if (FIDE.Plataformas.IndexOf(LowerCase(vPlat)) >= 0) and
       (AResultado.IndexOf(LowerCase(vPlat)) < 0) then
      AResultado.Add(LowerCase(vPlat));
  // antes do XE2 ha um library path so
  if (FRegistro = nil) or (FRegistro.ChaveLibrary('win64') = 'Library') then
    Exit;
  // F17: plataforma instalada (lib\<plat> e o dcc dela) que o .dproj do nucleo
  // daquela versao do RAL habilita. O registro mente: tem chave de plataforma
  // que saiu do produto (iOSDevice32, OSX32) e de plataforma so do C++
  // (Win64x), e nao tem a de uma instalada depois, ate a IDE abrir
  vNucleo := nil;
  if FCatalogo <> nil then
    vNucleo := FCatalogo.Buscar(tpDelphi, 'PascalRAL');
  for vPlat in FIDE.Plataformas do
  begin
    if AResultado.IndexOf(vPlat) >= 0 then
      Continue;
    if (vNucleo <> nil) and (vNucleo.PlataformasDproj.Count > 0) and
       (vNucleo.PlataformasDproj.IndexOf(vPlat) < 0) then
      Continue;
    // criar a chave antes da IDE a faz pular os padroes daquela plataforma
    if not FRegistro.ExisteSubchave(FRegistro.ChaveLibrary(vPlat)) then
    begin
      FPlataformasSemChave.Add(vPlat);
      Continue;
    end;
    AResultado.Add(vPlat);
  end;
end;

procedure TInstalacaoDelphi.CabemNaPlataforma(ALista, AResultado: TList;
  const APlataforma: string);
var
  vInt, vDep: integer;
  vPacote: TPacote;
  vNomes, vSoIDE: TStringList;
  vCabe: boolean;
begin
  AResultado.Clear;
  vNomes := TStringList.Create;
  vSoIDE := TStringList.Create;
  try
    vNomes.CaseSensitive := False;
    vSoIDE.CaseSensitive := False;
    // a lista esta em ordem de dependencia: quem depende de um que nao cabe
    // tambem nao cabe
    for vInt := 0 to Pred(ALista.Count) do
    begin
      vPacote := TPacote(ALista[vInt]);
      // o que so serve a IDE (design, designide) nao vai para o path de uma
      // plataforma em que nada se compila — e nao tira quem depende dele (na
      // 1.x os motores exigem o PascalRALDsgn, e as unidades deles servem)
      if (vPacote.Uso = upDesign) or (vPacote.Externos.IndexOf('designide') >= 0) then
      begin
        vSoIDE.Add(vPacote.Nome);
        Continue;
      end;
      vCabe := (vPacote.PlataformasDproj.Count = 0) or
               (vPacote.PlataformasDproj.IndexOf(APlataforma) >= 0);
      for vDep := 0 to Pred(vPacote.Internos.Count) do
        if vCabe and (vNomes.IndexOf(vPacote.Internos[vDep]) < 0) and
           (vSoIDE.IndexOf(vPacote.Internos[vDep]) < 0) and
           (FCatalogo.Buscar(tpDelphi, vPacote.Internos[vDep]) <> nil) and
           (ALista.IndexOf(FCatalogo.Buscar(tpDelphi, vPacote.Internos[vDep])) >= 0) then
          vCabe := False;
      if vCabe and (Compat.MotivoPlataforma(vPacote, FIDE, APlataforma) <> '') then
        vCabe := False;
      if vCabe then
      begin
        AResultado.Add(vPacote);
        vNomes.Add(vPacote.Nome);
      end;
    end;
  finally
    vSoIDE.Free;
    vNomes.Free;
  end;
end;

procedure TInstalacaoDelphi.CaminhosDaPlataforma(ARegistrar: TList;
  const APlataforma: string; ACaminhos, AUnidades: TStrings);
var
  vLista: TList;
begin
  if FPlataformas.IndexOf(APlataforma) >= 0 then
  begin
    MontarCaminhos(ARegistrar, ACaminhos, AUnidades);
    Exit;
  end;
  vLista := TList.Create;
  try
    CabemNaPlataforma(ARegistrar, vLista, APlataforma);
    MontarCaminhos(vLista, ACaminhos, AUnidades);
  finally
    vLista.Free;
  end;
end;

function TInstalacaoDelphi.EscreverCaminhos(ARegistrar: TList;
  AConflitos: TStrings): boolean;
var
  vPlataformas, vCaminhos, vUnidades, vConflitos: TStringList;
  vPlat: string;
  vInt, vAdicionados: integer;
begin
  Result := True;
  AConflitos.Clear;
  vPlataformas := TStringList.Create;
  vCaminhos := TStringList.Create;
  vUnidades := TStringList.Create;
  vConflitos := TStringList.Create;
  try
    if FRegistro.AceitaVariaveis then
      if not FRegistro.DefinirVariavel(FNomeVariavel, FRaizFontes + 'src') then
        Result := False;
    PlataformasDoPath(vPlataformas);
    for vPlat in vPlataformas do
    begin
      CaminhosDaPlataforma(ARegistrar, vPlat, vCaminhos, vUnidades);
      if vCaminhos.Count = 0 then
        Continue;
      FRegistro.CaminhosConflitantes(vPlat, vCaminhos, vUnidades, vConflitos);
      for vInt := 0 to Pred(vConflitos.Count) do
        AConflitos.Add(Format(cmOutraCopiaRAL,
                              [PlataformaRegistro(vPlat), vConflitos[vInt]]));
      vAdicionados := FRegistro.AdicionarCaminhos(vPlat, 'Search Path', vCaminhos);
      if vAdicionados < 0 then
        Result := False
      else if vAdicionados = 0 then
        Logar(Format(cmJaTinhaCaminhos, [PlataformaRegistro(vPlat)]));
    end;
    for vPlat in FPlataformasSemChave do
      FAvisos.Add(Format(wmPlataformaSemChave, [PlataformaRegistro(vPlat)]));
  finally
    vConflitos.Free;
    vUnidades.Free;
    vCaminhos.Free;
    vPlataformas.Free;
  end;
end;

procedure TInstalacaoDelphi.TirarSoDesign(ALista: TList; AFora: TStrings);
var
  vInt, vOutro: integer;
  vPacote: TPacote;
  vExigido: boolean;
begin
  // do fim para o comeco: quem depende vem depois, e sai antes de quem ele
  // exige ser conferido
  for vInt := Pred(ALista.Count) downto 0 do
  begin
    vPacote := TPacote(ALista[vInt]);
    if vPacote.Uso <> upDesign then
      Continue;
    vExigido := False;
    for vOutro := 0 to Pred(ALista.Count) do
      if (vOutro <> vInt) and
         (TPacote(ALista[vOutro]).Internos.IndexOf(vPacote.Nome) >= 0) then
        vExigido := True;
    if vExigido then
      Continue;
    AFora.Values[vPacote.Nome] := cmForaSoRuntime;
    ALista.Delete(vInt);
  end;
end;

function TInstalacaoDelphi.Conferir(APacotes: TList): boolean;
var
  vDesconhecidos: TStringList;
begin
  Result := False;

  if FRaizFontes = '' then
  begin
    Logar(emInstalarSemFontes);
    Exit;
  end;

  vDesconhecidos := TStringList.Create;
  try
    FCatalogo.Fechamento(tpDelphi, FPacotes, APacotes, vDesconhecidos);
    if vDesconhecidos.Count > 0 then
    begin
      Logar(Format(emPacotesDesconhecidos, [vDesconhecidos.CommaText]));
      Exit;
    end;
  finally
    vDesconhecidos.Free;
  end;
  if APacotes.Count = 0 then
  begin
    Logar(emNenhumPacote);
    Exit;
  end;

  if not FRegistro.ChaveExiste then
  begin
    Logar(Format(emDelphiNuncaAberto, [FIDE.Nome, FRegistro.Chave]));
    Exit;
  end;

  // a IDE aberta so atrapalha quem vai escrever: Executar confere depois de
  // saber se ha o que fazer
  Result := True;
end;

function TInstalacaoDelphi.Plano: string;
var
  vLista, vPedidos, vCabem: TList;
  vPlano, vCaminhos, vUnidades, vPlataformas, vNaoCabem: TStringList;
  vInt: integer;
  vPlat, vAtual, vRaiz, vVersao, vMotivo, vPasta: string;
  vExigidas, vFora, vNomes, vTroca: TStringList;
  vReceita: TReceita;
begin
  vPedidos := TList.Create;
  vCabem := TList.Create;
  vPlataformas := TStringList.Create;
  vNaoCabem := TStringList.Create;
  vLista := TList.Create;
  vPlano := TStringList.Create;
  vCaminhos := TStringList.Create;
  vUnidades := TStringList.Create;
  vFora := TStringList.Create;
  vNomes := nil;
  FreeAndNil(FRegistro);
  FRegistro := TRegistroDelphi.Create(FIDE);
  PrepararIDE64;
  try
    if FChaveRegistro <> '' then
      FRegistro.Chave := FChaveRegistro;
    IncluirInstalados;
    SepararForaDaVersao;
    FCatalogo.Fechamento(tpDelphi, FPacotes, vLista);
    vPedidos.Assign(vLista);
    // F6: o que nao cabe nesta IDE sai antes de tudo, com o motivo
    FiltrarCompativeis(vLista, vFora);
    vFora.AddStrings(FForaVersao);
    // F18: so runtime deixa de fora o que so serve a IDE
    if FSoRuntime then
      TirarSoDesign(vLista, vFora);
    vNomes := NomesDaLista(vLista);
    // o que a IDE ja tem decide o que a rodada faz
    Analisar(vLista, vFora);

    vPlano.Add(FIDE.Nome + '  (' + ExcludeTrailingPathDelimiter(FIDE.RootDir) + ')');
    vPlano.Add('  ' + TextoMudanca);
    // F22: a pasta de pacotes deste Delphi e o RAL que o DPM ja tem para ele
    if FCatalogo.PastaVersao <> '' then
      vPlano.Add(Format(cmPlanoPastaVersao,
                        [FCatalogo.PastaDelphi + '/' + FCatalogo.PastaVersao]));
    if AvisoDPM <> '' then
      vPlano.Add('  ' + AvisoDPM);
    if FMudanca = mrNada then
      Exit(vPlano.Text);
    if not FRegistro.ChaveExiste then
      vPlano.Add(cmPlanoNuncaAberta)
    else if FExigirIDEFechada and FRegistro.IDEEmExecucao then
      vPlano.Add(cmPlanoAberta);
    if FSomenteLibraryPath then
      vPlano.Add(cmPlanoSomenteLibraryPath)
    else
    begin
      if FSoRuntime then
        vPlano.Add(cmPlanoSoRuntime);
      // F14: o que tem de compilar para a IDE mudar
      vPlano.Add(Format(cmPlanoConjunto, [DescreverConjunto(vPedidos, not FSoRuntime)]));
      if FMudanca = mrModificar then
        vPlano.Add(cmPlanoPacotesParcial)
      else
        vPlano.Add(cmPlanoCompilar);
      for vInt := 0 to Pred(vLista.Count) do
        with TPacote(vLista[vInt]) do
          if (FMudanca = mrModificar) and not AlgumaCompilacao(TPacote(vLista[vInt])) and
             (FRegistrar.IndexOf(Nome) >= 0) then
            vPlano.Add(Format(cmPlanoSoRegistrarNaIDE, [Nome]))
          else if (FMudanca = mrModificar) and
                  not AlgumaCompilacao(TPacote(vLista[vInt])) then
            vPlano.Add(Format(cmPlanoJaInstalado, [Nome]))
          else if Instalavel and not FSoRuntime then
            vPlano.Add(Format(cmPlanoInstalarNaIDE, [Nome]))
          else
            vPlano.Add(Format(cmPlanoRuntime, [Nome]));
      for vInt := 0 to Pred(vFora.Count) do
        if FSaemNomes.IndexOfName(vFora.Names[vInt]) < 0 then
          vPlano.Add(Format(cmPlanoFicaDeFora,
                            [vFora.Names[vInt], vFora.ValueFromIndex[vInt]]));
      for vInt := 0 to Pred(FSaemNomes.Count) do
        vPlano.Add(Format(cmPlanoSaiDaIDE,
                          [FSaemNomes.Names[vInt], FSaemNomes.ValueFromIndex[vInt]]));
      if FIDE64 then
        vPlano.Add(cmPlanoIDE64);
      for vPlat in FPlataformas do
        vPlano.Add(Format(cmPlanoBplEm, [vPlat, PastaBplDe(vPlat)]));
    end;

    // dependencias de terceiros: o que ja esta, o que vai ser instalado e o
    // que falta (e deixa pacote do RAL de fora)
    if FReceitas <> nil then
    begin
      vExigidas := TStringList.Create;
      try
        FReceitas.Exigidas(FCatalogo, tpDelphi, vNomes, vExigidas);
        for vInt := 0 to Pred(vExigidas.Count) do
        begin
          vReceita := TReceita(vExigidas.Objects[vInt]);
          vVersao := VersaoDependencia(vReceita, vMotivo);
          vRaiz := '';
          if vMotivo = '' then
            vRaiz := FPastasDependencias.Values[ChaveDependencia(vReceita.Nome, vVersao)];
          vAtual := '';
          if not (FIgnorarExistentes and (vRaiz <> '')) then
            vAtual := DependenciaInstalada(vReceita);
          if vAtual <> '' then
          begin
            vPlano.Add(Format(cmPlanoDepJaInstalada,
                              [vReceita.Nome, vExigidas[vInt], vAtual]));
            if (vReceita.Delphi.Minimo = nil) and not FSomenteLibraryPath then
              for vPlat in FPlataformas do
                if (FIDE.Plataformas.IndexOf(LowerCase(vPlat)) >= 0) and
                   not DcpNaPlataforma(vReceita, vPlat, vPasta) then
                begin
                  vRaiz := RaizInstalada(vReceita, vPasta);
                  if vRaiz <> '' then
                    vPlano.Add(Format(cmPlanoDepCompletar,
                                      [PlataformaRegistro(vPlat), vRaiz]))
                  else
                    vPlano.Add(Format(cmPlanoDepSemPlataforma,
                                      [PlataformaRegistro(vPlat), vExigidas[vInt]]));
                end;
          end
          else if vReceita.Pago then
            vPlano.Add(Format(cmPlanoDepComercial,
                              [vReceita.Nome, vExigidas[vInt], vReceita.Site,
                               vExigidas[vInt]]))
          else if (vRaiz <> '') and (vReceita.Delphi.Acoes.Count > 0) then
          begin
            vPlano.Add(Format(cmPlanoDepInstalar,
                              [vReceita.Nome, vVersao, vExigidas[vInt], vRaiz]));
            // F17/F20: em quais plataformas o path dela entra
            vAtual := PlataformasDaReceita(vReceita);
            if vAtual <> '' then
              vPlano.Add(Format(cmPlanoDepPlataformas, [vAtual]));
            // F23: o que muda no que veio com a IDE
            vTroca := TStringList.Create;
            try
              if Substitui(vReceita) and (IDEUsaAntigo(vReceita) <> '') then
                vTroca.Add(IDEUsaAntigo(vReceita))
              else
                DescreverTroca(vReceita, vTroca);
              for vAtual in vTroca do
                vPlano.Add('      ' + vAtual);
              // o Delphi em Arquivos de Programas pede administrador
              vAtual := PastaSemPermissao(vLista);
              if vAtual <> '' then
                vPlano.Add('      ' + Format(emTrocaPermissao, [FIDE.Nome, vAtual]));
            finally
              vTroca.Free;
            end;
          end
          else
            vPlano.Add(Format(cmPlanoDepFalta,
                              [vReceita.Nome, vExigidas[vInt], vExigidas[vInt]]));
        end;
      finally
        vExigidas.Free;
      end;
    end;

    MontarCaminhos(vLista, vCaminhos, vUnidades);
    PlataformasDoPath(vPlataformas);
    if FRegistro.AceitaVariaveis then
    begin
      vPlano.Add(Format(cmRegistroVariavel, [FNomeVariavel, FRaizFontes + 'src']));
      // a variavel e da IDE, nao do instalador: os projetos do usuario que usam
      // $(PascalRAL) passam a ver a pasta nova
      vAtual := FRegistro.LerValor('Environment Variables', FNomeVariavel);
      if (vAtual <> '') and
         not SameText(ExcludeTrailingPathDelimiter(vAtual),
                      ExcludeTrailingPathDelimiter(FRaizFontes + 'src')) then
        vPlano.Add(Format(cmPlanoVariavelMuda, [FNomeVariavel, vAtual]));
    end;
    // F17: o library path vai para toda plataforma instalada que o RAL aceita
    vAtual := '';
    for vPlat in vPlataformas do
      vAtual := vAtual + IfThen(vAtual <> '', ', ', '') + PlataformaRegistro(vPlat);
    vPlano.Add(Format(cmPlanoLibraryPath, [vAtual]));
    for vInt := 0 to Pred(vCaminhos.Count) do
      vPlano.Add('    ' + vCaminhos[vInt]);
    // o que nao vai para o path de uma plataforma em que nada se compila
    for vPlat in vPlataformas do
    begin
      if FPlataformas.IndexOf(vPlat) >= 0 then
        Continue;
      CabemNaPlataforma(vLista, vCabem, vPlat);
      vNaoCabem.Clear;
      // o que so serve a IDE nao e citado: nunca foi para estas plataformas
      for vInt := 0 to Pred(vLista.Count) do
        if (vCabem.IndexOf(vLista[vInt]) < 0) and
           (TPacote(vLista[vInt]).Uso <> upDesign) and
           (TPacote(vLista[vInt]).Externos.IndexOf('designide') < 0) then
          vNaoCabem.Add(TPacote(vLista[vInt]).Nome);
      if vNaoCabem.Count > 0 then
        vPlano.Add(Format(cmPlanoForaDaPlataforma,
                          [PlataformaRegistro(vPlat),
                           StringReplace(vNaoCabem.CommaText, ',', ', ',
                                         [rfReplaceAll])]));
    end;
    for vPlat in FPlataformasSemChave do
      vPlano.Add(Format(cmPlanoPlataformaSemChave, [PlataformaRegistro(vPlat)]));
    Result := vPlano.Text;
  finally
    vNaoCabem.Free;
    vPlataformas.Free;
    vCabem.Free;
    vPedidos.Free;
    vNomes.Free;
    vFora.Free;
    vUnidades.Free;
    vCaminhos.Free;
    vPlano.Free;
    vLista.Free;
  end;
end;

function TInstalacaoDelphi.SalvarRecibo(APacotes: TList;
  AResultados: TStrings): string;
var
  vRaiz, vIDE, vRAL, vObj: TJSONObject;
  vLista: TJSONArray;
  vInt: integer;
  vArquivo: TStringList;
  vRepo, vVersao, vCommit: string;
begin
  Result := '';
  vRaiz := TJSONObject.Create;
  try
    vRaiz.Add('instalador', 'RALInstaller');
    vRaiz.Add('versao-instalador', VersaoInstalador);
    vRaiz.Add('data', FormatDateTime('yyyy"-"mm"-"dd"T"hh":"nn":"ss', Now));
    vIDE := TJSONObject.Create;
    vIDE.Add('tipo', 'delphi');
    vIDE.Add('nome', FIDE.Nome);
    vIDE.Add('versao', FIDE.Versao);
    vIDE.Add('bds', FIDE.BDSVersao);
    vIDE.Add('raiz', FIDE.RootDir);
    vIDE.Add('chave', 'HKCU' + FRegistro.Chave);
    vRaiz.Add('ide', vIDE);
    vRaiz.Add('fontes', FRaizFontes);
    // F22: a pasta dos pacotes deste Delphi numa arvore 2.0 ('' na 1.x)
    vRaiz.Add('pasta-pacotes', FCatalogo.PastaVersao);
    LerMarca(FRaizFontes, vRepo, vVersao, vCommit);
    vRAL := TJSONObject.Create;
    vRAL.Add('repositorio', vRepo);
    vRAL.Add('versao', vVersao);
    vRAL.Add('commit', vCommit);
    vRaiz.Add('ral', vRAL);
    vRaiz.Add('somente-library-path', FSomenteLibraryPath);
    // F18: com design (na IDE), so runtime ou so library path
    if FSomenteLibraryPath then
      vRaiz.Add('modo', 'library-path')
    else if FSoRuntime then
      vRaiz.Add('modo', 'runtime')
    else
      vRaiz.Add('modo', 'design');
    // F20: o que as receitas copiaram para junto dos executaveis do usuario
    vLista := TJSONArray.Create;
    for vInt := 0 to Pred(FRedist.Count) do
      vLista.Add(Copy(FRedist[vInt], Pos(': ', FRedist[vInt]) + 2, MaxInt));
    vRaiz.Add('redist', vLista);

    // o que o instalador instalou e o que so encontrou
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

    // os .bpl e .dcp gravados, com tamanho e data
    vLista := TJSONArray.Create;
    for vInt := 0 to Pred(FArquivosRecibo.Count) do
    begin
      vObj := TJSONObject.Create;
      vObj.Add('arquivo', FArquivosRecibo.Names[vInt]);
      vObj.Add('tamanho', StrToInt64Def(Copy(FArquivosRecibo.ValueFromIndex[vInt], 1,
        Pos('|', FArquivosRecibo.ValueFromIndex[vInt]) - 1), 0));
      vObj.Add('data', Copy(FArquivosRecibo.ValueFromIndex[vInt],
        Pos('|', FArquivosRecibo.ValueFromIndex[vInt]) + 1, MaxInt));
      vLista.Add(vObj);
    end;
    vRaiz.Add('arquivos', vLista);
    // F23: a pasta do que saiu da IDE, que a desinstalacao poe de volta
    if (FGuarda <> nil) and (FGuarda.Pasta <> '') then
      vRaiz.Add('guardado', FGuarda.Pasta);

    vLista := TJSONArray.Create;
    for vInt := 0 to Pred(AResultados.Count) do
      vLista.Add(AResultados[vInt]);
    vRaiz.Add('pacotes', vLista);
    vRaiz.Add('registro', FRegistro.AlteracoesJSON);

    ForceDirectories(FPastaRecibos);
    Result := ArquivoReciboLivre(FPastaRecibos, Format('delphi-%s-%s',
      [FIDE.BDSVersao, FormatDateTime('yyyymmdd-hhnnss', Now)]));
    vArquivo := TStringList.Create;
    try
      vArquivo.Text := vRaiz.FormatJSON;
      vArquivo.SaveToFile(Result);
    finally
      vArquivo.Free;
    end;
  finally
    vRaiz.Free;
  end;
end;

function TInstalacaoDelphi.Executar: boolean;
var
  vLista, vPedidos, vRegistrar, vCompilar, vAntes, vDaPlataforma: TList;
  vBuild: TBuildDelphi;
  vPlat, vSub, vValor, vBpl, vMotivo: string;
  vInt, vRes: integer;
  vOkWin32, vOkWin64, vResultados, vConflitos, vFora, vNomesOk, vMotivos,
    vPartes: TStringList;
  vResultado: TResultadoPacote;
  vPacote: TPacote;
  vParcial, vRegistroOk: boolean;
begin
  Result := False;
  FNadaMudou := False;
  FMotivoNadaMudou := '';
  PrepararIDE64;
  FRelatorio.Clear;
  FFalhas.Limpar;
  FAvisos.Clear;
  FRecibo := '';
  FreeAndNil(FRegistro);
  FRegistro := TRegistroDelphi.Create(FIDE);
  FRegistro.Log := FLog;
  FRegistro.Simular := FSimular;
  if FChaveRegistro <> '' then
    FRegistro.Chave := FChaveRegistro;
  IncluirInstalados;
  SepararForaDaVersao;
  FreeAndNil(FPromocao);
  FPromocao := TPromocao.Create;
  FPromocao.Log := FLog;
  FreeAndNil(FGuarda);
  FRegistrarDeps.Clear;
  FRedist.Clear;

  vLista := TList.Create;
  vPedidos := TList.Create;
  vRegistrar := TList.Create;
  vCompilar := TList.Create;
  vAntes := TList.Create;
  vDaPlataforma := TList.Create;
  vOkWin32 := TStringList.Create;
  vOkWin32.CaseSensitive := False;
  vOkWin64 := TStringList.Create;
  vOkWin64.CaseSensitive := False;
  vResultados := TStringList.Create;
  vConflitos := TStringList.Create;
  vFora := TStringList.Create;
  vNomesOk := TStringList.Create;
  vNomesOk.CaseSensitive := False;
  vMotivos := TStringList.Create;
  vMotivos.CaseSensitive := False;
  vPartes := TStringList.Create;
  try
    // F22: o que esta arvore nao tem para este Delphi
    for vInt := 0 to Pred(FForaVersao.Count) do
    begin
      Logar(Format(cmFicaDeFora, [FForaVersao.Names[vInt],
                                  FForaVersao.ValueFromIndex[vInt]]));
      FAvisos.Add(Format(cmFicaDeFora, [FForaVersao.Names[vInt],
                                        FForaVersao.ValueFromIndex[vInt]]));
    end;
    if AvisoDPM <> '' then
      Logar(cmPrefixoAviso + AvisoDPM);
    if not Conferir(vLista) then
      Exit;
    // F14: o que a rodada pediu, antes de qualquer filtro: o conjunto
    // funcional e conferido contra isto
    vPedidos.Assign(vLista);

    Result := True;

    // F6: o que nao cabe nesta IDE (unidade ou pacote que ela nao tem, faixa
    // do manifesto, dependencia sem versao para ela) sai antes de compilar
    FiltrarCompativeis(vLista, vConflitos);
    // F18: so runtime deixa de fora o que so serve a IDE
    if FSoRuntime then
      TirarSoDesign(vLista, vConflitos);
    for vInt := 0 to Pred(vConflitos.Count) do
    begin
      Logar(Format(cmFicaDeFora,
                   [vConflitos.Names[vInt], vConflitos.ValueFromIndex[vInt]]));
      FAvisos.Add(Format(cmFicaDeFora,
                         [vConflitos.Names[vInt], vConflitos.ValueFromIndex[vInt]]));
      vResultados.Add(vConflitos.Names[vInt] + ': pulado — ' +
                      vConflitos.ValueFromIndex[vInt]);
    end;
    vFora.Assign(vConflitos);
    vFora.AddStrings(FForaVersao);
    vMotivos.AddStrings(vConflitos);
    vMotivos.AddStrings(FForaVersao);
    vConflitos.Clear;
    if vLista.Count = 0 then
    begin
      Logar(cmNenhumCabeDelphi);
      Exit(False);
    end;

    // o que a IDE ja tem: com os mesmos fontes e pacotes nao ha o que fazer,
    // e com os mesmos fontes so o que falta e compilado
    Analisar(vLista, vFora);
    Logar(Format(cmSituacao, [TextoMudanca]));
    if FMudanca = mrNada then
    begin
      FRelatorio.Add(TextoMudanca);
      Exit(True);
    end;
    // daqui em diante o registro muda: com a IDE aberta, ela regravaria tudo
    // ao fechar
    if FExigirIDEFechada and FRegistro.IDEEmExecucao then
    begin
      Logar(Format(emDelphiAberto, [FIDE.Nome]));
      Exit(False);
    end;
    // F23: a rodada que caiu com os arquivos da IDE fora dela
    if not FSimular then
    begin
      ListarGuardas(FIDE.RootDir, True, vPartes);
      // o que se leu dos pacotes da IDE foi com os arquivos fora
      if vPartes.Count > 0 then
        FModulosIDE.Clear;
      if not RecuperarGuardas(FIDE.RootDir, FLog) then
        Exit(False);
    end;
    // e a que vai mexer na pasta da IDE precisa poder: o Delphi em Arquivos de
    // Programas pede administrador
    vMotivo := PastaSemPermissao(vLista);
    if vMotivo <> '' then
    begin
      vMotivo := Format(emTrocaPermissao, [FIDE.Nome, vMotivo]);
      Logar(cmPrefixoErro + vMotivo);
      FFalhas.Adicionar(FIDE.Nome, cmFalhaPermissao, cmFalhaAcaoPermissao, '');
      if not FSimular then
        Exit(False);
    end;
    vParcial := FMudanca = mrModificar;

    // F14: tudo compila aqui; a pasta da IDE so recebe o que fecha um RAL que
    // funciona
    FPastaPreparo := PastaPreparo('delphi-' + IfThen(FIDE.BDSVersao <> '',
                                                      FIDE.BDSVersao, '7'));
    if DirectoryExists(FPastaPreparo) then
      ApagarPasta(FPastaPreparo);

    // 0. dependencias de terceiros (F7): antes de compilar, porque o RAL
    // compila contra elas; o que depende do que faltou sai da lista. Com os
    // mesmos fontes, so as do que vai ser compilado
    FVariaveisDeps.Clear;
    FPacotesLigados.Clear;
    FArquivosRecibo.Clear;
    FDepsRecibo.Clear;
    for vInt := 0 to Pred(vLista.Count) do
      if not vParcial or FSomenteLibraryPath or
         AlgumaCompilacao(TPacote(vLista[vInt])) or
         // o que so entra na IDE agora tambem precisa da dependencia nela
         (FRegistrar.IndexOf(TPacote(vLista[vInt]).Nome) >= 0) then
        vCompilar.Add(vLista[vInt]);
    vAntes.Assign(vCompilar);
    PrepararDependencias(vCompilar, vResultados, vMotivos);
    for vInt := 0 to Pred(vAntes.Count) do
      if vCompilar.IndexOf(vAntes[vInt]) < 0 then
        vLista.Remove(vAntes[vInt]);
    if (vLista.Count = 0) or (not vParcial and (vCompilar.Count = 0)) then
    begin
      Logar(cmNenhumSobrou);
      DesfazerRodada(cmNenhumSobrou);
      Exit(False);
    end;
    if FAvisos.Count > 0 then
      Result := False;
    // a dependencia do usuario que so existe em Win32 nao e erro da rodada
    FAvisos.AddStrings(FAvisosPlataforma);
    // o aviso do DPM vai para o relatorio sem marcar a IDE como erro: a
    // instalacao segue certa, so a convivencia com o DPM pede atencao
    if AvisoDPM <> '' then
      FAvisos.Add(AvisoDPM);

    // 1. compilar, uma plataforma por vez, na pasta de preparo; so o que
    // compilou em Win32 vai para a IDE (design-time e sempre Win32, e Win64 na
    // IDE de 64 bits)
    if FSomenteLibraryPath then
    begin
      for vInt := 0 to Pred(vLista.Count) do
        vRegistrar.Add(vLista[vInt]);
    end
    else
    begin
      for vPlat in FPlataformas do
      begin
        if FIDE.Plataformas.IndexOf(LowerCase(vPlat)) < 0 then
        begin
          FAvisos.Add(Format(cmPlataformaIgnorada, [FIDE.Nome, vPlat]));
          Continue;
        end;
        vDaPlataforma.Clear;
        for vInt := 0 to Pred(vCompilar.Count) do
          if not vParcial or
             (FCompilar.IndexOf(vPlat + ' ' + TPacote(vCompilar[vInt]).Nome) >= 0) then
            vDaPlataforma.Add(vCompilar[vInt]);
        if vDaPlataforma.Count = 0 then
          Continue;

        vBuild := TBuildDelphi.Create(FIDE, FCatalogo);
        try
          vBuild.Plataforma := vPlat;
          vBuild.Log := FLog;
          vBuild.Simular := FSimular;
          // a IDE de 64 bits carrega os pacotes de design de Win64
          vBuild.Design64 := FIDE64 and SameText(vPlat, 'win64');
          vBuild.CaminhosExtras.AddStrings(FCaminhosExtras);
          ListarPrimeiro(vPlat, vBuild.CaminhosPrimeiro);
          // o que nao e recompilado (mesmos fontes) e procurado onde a IDE o tem
          vBuild.CaminhosExtras.Add(PastaDcpDe(vPlat));
          for vInt := 0 to Pred(FCaminhosPlataforma.Count) do
            if SameText(FCaminhosPlataforma.Names[vInt], vPlat) then
              vBuild.CaminhosExtras.Add(FCaminhosPlataforma.ValueFromIndex[vInt]);
          for vInt := 0 to Pred(FSemDependencia.Count) do
            if SameText(Copy(FSemDependencia[vInt], 1, Length(vPlat) + 1),
                        vPlat + '|') then
              vBuild.PacotesSemDependencia.Add(Copy(FSemDependencia[vInt],
                                                    Length(vPlat) + 2, MaxInt));
          vBuild.PacotesExtras.AddStrings(FPacotesLigados);
          vBuild.PastaBpl := FPastaPreparo + vPlat + PathDelim + 'bpl';
          vBuild.PastaDcp := FPastaPreparo + vPlat + PathDelim + 'dcp';

          if not vBuild.Compilar(vDaPlataforma) then
            Result := False;

          FRelatorio.Add('== ' + PlataformaRegistro(vPlat) + ' ==');
          FRelatorio.Add(vBuild.Relatorio);
          for vRes := 0 to Pred(vBuild.Total) do
          begin
            vResultado := vBuild.Resultados[vRes];
            vResultados.Add(Format('%s %s: %s%s', [vPlat, vResultado.Nome,
              EstadoResultado(vResultado),
              IfThen(vResultado.Motivo <> '', ' — ' + vResultado.Motivo, '')]));
            // o .bpl final e o da pasta da IDE: o do preparo vai para la
            vBpl := IncludeTrailingPathDelimiter(PastaBplDe(vPlat)) +
                    ExtractFileName(vResultado.Bpl);
            AnotarPromocao(vResultado, vBpl, IncludeTrailingPathDelimiter(
                             PastaDcpDe(vPlat)) + ExtractFileName(vResultado.Dcp));
            if vResultado.Ok and SameText(vPlat, 'win32') then
              vOkWin32.Values[vResultado.Nome] := vBpl;
            if vResultado.Ok and not vResultado.Pulado and SameText(vPlat, 'win64') then
              vOkWin64.Values[vResultado.Nome] := vBpl;
            if not vResultado.Ok and (vResultado.Motivo <> '') and
               not vResultado.Ausente and not vResultado.SemDependencia and
               (vMotivos.IndexOfName(vResultado.Nome) < 0) then
              AnotarFalha(vResultado, vPlat);
            if not vResultado.Ok and (vResultado.Motivo <> '') and
               (vMotivos.IndexOfName(vResultado.Nome) < 0) then
              vMotivos.Values[vResultado.Nome] := IfThen(SameText(vPlat, 'win32'),
                vResultado.Motivo, Format(cmConjuntoPlataforma,
                                          [vResultado.Motivo, PlataformaRegistro(vPlat)]));
          end;
        finally
          vBuild.Free;
        end;
      end;

      // com os mesmos fontes, o que ja estava compilado continua valendo (e o
      // recibo diz que ficou)
      if vParcial then
        for vInt := 0 to Pred(vLista.Count) do
        begin
          vPacote := TPacote(vLista[vInt]);
          for vPlat in FPlataformas do
            if (FCompilar.IndexOf(vPlat + ' ' + vPacote.Nome) < 0) and
               (FResultadosAntes.Values[vPlat + ' ' + vPacote.Nome] = 'ok') then
            begin
              if SameText(vPlat, 'win32') then
                vOkWin32.Values[vPacote.Nome] := BplEsperado(vPacote, vPlat)
              else if SameText(vPlat, 'win64') then
                vOkWin64.Values[vPacote.Nome] := BplEsperado(vPacote, vPlat);
              vResultados.Add(Format('%s %s: ok — %s',
                                     [vPlat, vPacote.Nome, cmLazarusJaInstalado]));
            end;
        end;

      for vInt := 0 to Pred(vLista.Count) do
        if vOkWin32.IndexOfName(TPacote(vLista[vInt]).Nome) >= 0 then
          vRegistrar.Add(vLista[vInt]);

      // F14: o conjunto funcional, em cada plataforma que vai para a IDE. Nao
      // fecha: nada do que compilou chega a ela
      if not FSimular then
      begin
        vNomesOk.Clear;
        for vInt := 0 to Pred(vOkWin32.Count) do
          vNomesOk.Add(vOkWin32.Names[vInt]);
        vMotivo := FaltaConjunto(vPedidos, vNomesOk, vMotivos, not FSoRuntime);
        if (vMotivo = '') and FIDE64 and (FPlataformas.IndexOf('win64') >= 0) then
        begin
          vNomesOk.Clear;
          for vInt := 0 to Pred(vOkWin64.Count) do
            vNomesOk.Add(vOkWin64.Names[vInt]);
          vMotivo := FaltaConjunto(vPedidos, vNomesOk, vMotivos, True);
          // o Win32 fechou: so falta motor na IDE de 64 bits, e isso nao
          // desfaz a de 32
          if (vMotivo <> '') and NucleoCompleto(vPedidos, vNomesOk, True) then
          begin
            FAvisos.Add(Format(wmSemMotorNaIDE64, [vMotivo]));
            Logar(FAvisos[Pred(FAvisos.Count)]);
            vMotivo := '';
          end;
          if vMotivo <> '' then
            vMotivo := Format(cmConjuntoPlataforma, [vMotivo, 'Win64']);
        end;
        if vMotivo <> '' then
        begin
          DesfazerRodada(vMotivo);
          Exit(False);
        end;
      end;
    end;

    if vRegistrar.Count = 0 then
    begin
      Logar(cmNadaCompilou);
      DesfazerRodada(cmNadaCompilou);
      Exit(False);
    end;

    // F14: os arquivos compilados trocam os da IDE (o de antes vira
    // .anterior); falhou a troca, tudo volta
    // F23: antes, os arquivos do antigo saem da IDE para a pasta guardada
    if not FSimular and (FTirarDaIDE.Count > 0) then
    begin
      FGuarda := TGuardaIDE.Create(FIDE.RootDir, 'Indy');
      FGuarda.Log := FLog;
      if not FGuarda.Guardar(FTirarDaIDE) then
      begin
        DesfazerRodada(FGuarda.Erro);
        Exit(False);
      end;
    end;
    if not FPromocao.Promover then
    begin
      DesfazerRodada(FPromocao.Erro);
      Exit(False);
    end;

    // 2. o RAL que a rodada nao mantem sai da IDE; vindo de outra arvore do
    // RAL, as entradas dela escritas por extenso saem do library path
    vRegistroOk := True;
    Logar(Format(cmRegistro, [FRegistro.Chave]));
    for vInt := 0 to Pred(FSaem.Count) do
    begin
      vSub := Copy(FSaem[vInt], 1, Pos('|', FSaem[vInt]) - 1);
      vValor := Copy(FSaem[vInt], Pos('|', FSaem[vInt]) + 1, MaxInt);
      Logar(Format(cmSaiDaIDE, [vSub, vValor]));
      if not FRegistro.Remover(vSub, vValor) then
        vRegistroOk := False;
    end;
    if MudancaCompleta(FMudanca) and (FFontesAtuais.Pasta <> '') and
       not MesmaPasta(FFontesAtuais.Pasta, FRaizFontes) then
      TirarCaminhosDe(FFontesAtuais.Pasta);
    // outra versao pode nao ter as pastas da anterior: a 1.x tinha src\base
    if MudancaCompleta(FMudanca) then
      TirarCaminhosQueSumiram;

    // 3. library path e variavel, so do que vai ficar utilizavel, em toda
    // plataforma instalada que o RAL aceita (F17)
    if not EscreverCaminhos(vRegistrar, vConflitos) then
      vRegistroOk := False;
    FAvisos.AddStrings(vConflitos);

    // 4. pacotes na IDE: os que trocam os dela (F23), os de design das
    // dependencias, depois os do RAL — so design-time (ou runtime+design) que
    // compilou. So runtime nao registra
    for vValor in FRegistrarTroca do
    begin
      vPartes.StrictDelimiter := True;
      vPartes.Delimiter := '|';
      vPartes.DelimitedText := vValor;
      if vPartes.Count >= 3 then
        if not FRegistro.RegistrarPacote(vPartes[0], vPartes[1], vPartes[2] = '1') then
          vRegistroOk := False;
    end;
    if not FSomenteLibraryPath and not FSoRuntime then
    begin
      for vInt := 0 to Pred(FRegistrarDeps.Count) do
      begin
        vPartes.StrictDelimiter := True;
        vPartes.Delimiter := '|';
        vPartes.DelimitedText := FRegistrarDeps[vInt];
        if vPartes.Count < 3 then
          Continue;
        if not FRegistro.RegistrarPacote(vPartes[0], vPartes[1], vPartes[2] = '1') then
          vRegistroOk := False;
      end;
      for vInt := 0 to Pred(vRegistrar.Count) do
      begin
        vPacote := TPacote(vRegistrar[vInt]);
        if not vPacote.Instalavel then
          Continue;
        if not FRegistro.RegistrarPacote(vOkWin32.Values[vPacote.Nome],
             IfThen(vPacote.Descricao <> '', vPacote.Descricao, vPacote.Nome)) then
          vRegistroOk := False;
        // e na IDE de 64 bits, o que compilou em Win64
        if FIDE64 and (vOkWin64.Values[vPacote.Nome] <> '') then
          if not FRegistro.RegistrarPacote(vOkWin64.Values[vPacote.Nome],
               IfThen(vPacote.Descricao <> '', vPacote.Descricao, vPacote.Nome),
               True) then
            vRegistroOk := False;
      end;
    end;

    // F14: uma escrita que falhou no meio deixaria a IDE pela metade: volta
    // o registro e os arquivos
    if not vRegistroOk then
    begin
      DesfazerRodada(emRegistroIncompleto);
      Exit(False);
    end;

    // F14: deu certo; os .anterior e o preparo saem, e o recibo anota os
    // arquivos que ficaram na pasta da IDE
    FPromocao.Confirmar;
    // F23: o que a troca do que vem com a IDE mudou nela; so agora, porque uma
    // rodada desfeita nao trocou nada
    FAvisos.AddStrings(FAvisosTroca);
    vPartes.Clear;
    FPromocao.ListarDestinos(vPartes);
    for vValor in vPartes do
      AnotarArquivo(vValor);
    if DirectoryExists(FPastaPreparo) then
      ApagarPasta(FPastaPreparo);

    for vInt := 0 to Pred(vLista.Count) do
      if vRegistrar.IndexOf(vLista[vInt]) < 0 then
        FAvisos.Add(Format(cmNaoCompilouNaoRegistrado, [TPacote(vLista[vInt]).Nome]));
    // F18 na 1.x: o PascalRALDsgn exige o designide, que nao e redistribuivel
    if FSoRuntime then
      for vInt := 0 to Pred(vRegistrar.Count) do
        if TPacote(vRegistrar[vInt]).Externos.IndexOf('designide') >= 0 then
        begin
          FAvisos.Add(Format(wmSoRuntimeDesignide, [TPacote(vRegistrar[vInt]).Nome]));
          Break;
        end;
    // F20: as DLLs vao junto do executavel do usuario
    for vInt := 0 to Pred(FRedist.Count) do
      FAvisos.Add(Format(wmRedistCopiado, [FRedist[vInt]]));

    // 5. recibo: o que mudou, com o valor de antes
    if not FSimular then
    begin
      try
        FRecibo := SalvarRecibo(vLista, vResultados);
        Logar(Format(cmRecibo, [FRecibo]));
      except
        on E: Exception do
          FAvisos.Add(Format(emGravarRecibo, [E.Message]));
      end;
      if FGuarda <> nil then
        FGuarda.Confirmar;
    end;

    FRelatorio.Add(Format(cmRegistroAlteracoes,
      [FRegistro.TotalAlteracoes, FRegistro.Chave, IfThen(FSimular, cmSimulado, '')]));
    for vInt := 0 to Pred(FAvisos.Count) do
      FRelatorio.Add(cmPrefixoAvisoRelatorio + FAvisos[vInt]);
  finally
    vPartes.Free;
    vMotivos.Free;
    vNomesOk.Free;
    vFora.Free;
    vConflitos.Free;
    vResultados.Free;
    vOkWin64.Free;
    vOkWin32.Free;
    vDaPlataforma.Free;
    vAntes.Free;
    vCompilar.Free;
    vRegistrar.Free;
    vPedidos.Free;
    vLista.Free;
  end;
end;

procedure TInstalacaoDelphi.DesfazerRodada(const AMotivo: string);
var
  vAviso: string;
begin
  // nada do que a rodada fez fica: arquivos, registro e o preparo
  if FPromocao <> nil then
    FPromocao.Desfazer;
  if FGuarda <> nil then
    FGuarda.Restaurar;
  if FRegistro <> nil then
    FRegistro.Reverter;
  if (FPastaPreparo <> '') and DirectoryExists(FPastaPreparo) then
    ApagarPasta(FPastaPreparo);
  FNadaMudou := True;
  FMotivoNadaMudou := AMotivo;
  Logar(Format(cmNadaMudou, [AMotivo]));
  FRelatorio.Insert(0, Format(cmNadaMudou, [AMotivo]));
  for vAviso in FAvisos do
    FRelatorio.Add(cmPrefixoAvisoRelatorio + vAviso);
  FRecibo := '';
end;

procedure TInstalacaoDelphi.SepararForaDaVersao;
var
  vInt: integer;
  vMotivo: string;
begin
  if (FCatalogo = nil) or (FCatalogoArvore = nil) or (FCatalogo = FCatalogoArvore) then
    Exit;
  vMotivo := Compat.MotivoVersao(FIDE);
  if vMotivo = '' then
    vMotivo := Format(cmMotivoSemPacoteNaVersao,
                      [FIDE.Nome, FCatalogo.PastaDelphi + '/' + PastaPacotesDaIDE(FIDE)]);
  for vInt := Pred(FPacotes.Count) downto 0 do
    if (FCatalogo.Buscar(tpDelphi, FPacotes[vInt]) = nil) and
       (FCatalogoArvore.Buscar(tpDelphi, FPacotes[vInt]) <> nil) then
    begin
      if FForaVersao.IndexOfName(FPacotes[vInt]) < 0 then
        FForaVersao.Values[FPacotes[vInt]] := vMotivo;
      FPacotes.Delete(vInt);
    end;
end;

function TInstalacaoDelphi.AvisoDPM: string;
begin
  Result := RALNoCacheDPM(FIDE);
  if Result <> '' then
    Result := Format(wmRALNoDPM, [FIDE.Nome,
                                  StringReplace(Result, LineEnding, '; ', [rfReplaceAll])]);
end;

function TInstalacaoDelphi.NomesDoCatalogo: TStringList;
var
  vLista: TList;
  vInt: integer;
begin
  Result := TStringList.Create;
  Result.CaseSensitive := False;
  if FCatalogo = nil then
    Exit;
  vLista := TList.Create;
  try
    FCatalogo.Listar(tpDelphi, vLista);
    for vInt := 0 to Pred(vLista.Count) do
      Result.Add(TPacote(vLista[vInt]).Nome);
  finally
    vLista.Free;
  end;
end;

procedure TInstalacaoDelphi.PrepararIDE64;
begin
  // a IDE de 64 bits (Delphi 12 em diante) carrega pacotes de design de Win64:
  // o Win64 entra na rodada sozinho, e so modo library path nao compila nada.
  // So runtime (F18) nao poe nada na IDE, de 32 ou de 64 bits
  FIDE64 := FUsarIDE64 and FIDE.IDE64 and not FSomenteLibraryPath and
            not FSoRuntime and (FIDE.Plataformas.IndexOf('win64') >= 0);
  if FIDE64 and (FPlataformas.IndexOf('win64') < 0) then
    FPlataformas.Add('win64');
  // so runtime numa IDE de 64 bits: o runtime de Win64 compila do mesmo jeito
  // (serve a quem gera Win64 com pacotes), e trocar depois para "com design"
  // so registra
  if FSoRuntime and FUsarIDE64 and FIDE.IDE64 and
     (FIDE.Plataformas.IndexOf('win64') >= 0) and (FPlataformas.IndexOf('win64') < 0) then
    FPlataformas.Add('win64');
end;

function TInstalacaoDelphi.Existente: TInstalacaoExistente;
var
  vNomes: TStringList;
begin
  vNomes := NomesDoCatalogo;
  try
    vNomes.AddStrings(FNomesAntes);
    Result := DetectarDelphi(FIDE, FChaveRegistro, vNomes);
  finally
    vNomes.Free;
  end;
end;

// os pacotes registrados que parecem usar o RAL e nao sao dele (RALRESTDW):
// continuam na IDE depois de desinstalar, e sem o RAL nao carregam
procedure OutrosComRAL(ARegistro: TRegistroDelphi; AExistente: TInstalacaoExistente;
  ALista: TStrings);
var
  vValores: TStringList;
  vValor, vNome, vLista: string;
begin
  ALista.Clear;
  vValores := TStringList.Create;
  try
    for vLista in TStringArray.Create('Known Packages', 'Known Packages x64') do
    begin
      ARegistro.ListarValores(vLista, vValores);
      for vValor in vValores do
      begin
        vNome := ChangeFileExt(ExtractFileName(vValor), '');
        if (Pos('RAL', UpperCase(vNome)) > 0) and
           not AExistente.DoRAL(NomeDoBpl(vValor, AExistente.Nomes)) and
           (ALista.IndexOf(vNome) < 0) then
          ALista.Add(vNome);
      end;
    end;
  finally
    vValores.Free;
  end;
end;

function TInstalacaoDelphi.PlanoDesinstalar: string;
var
  vExistente: TInstalacaoExistente;
  vPlano, vOutros: TStringList;
  vRecibos: TRecibos;
  vLista: TList;
  vPasta, vRecusou: string;
begin
  GarantirRegistro;
  vPlano := TStringList.Create;
  vOutros := TStringList.Create;
  vRecibos := TRecibos.Create(True);
  vLista := TList.Create;
  vExistente := Existente;
  try
    vPlano.Add(FIDE.Nome + '  (' + ExcludeTrailingPathDelimiter(FIDE.RootDir) + ')');
    if FExigirIDEFechada and FRegistro.IDEEmExecucao then
      vPlano.Add(cmPlanoAberta);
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
    // F23: o que o instalador tirou da pasta da IDE
    ListarGuardas(FIDE.RootDir, False, vOutros);
    for vPasta in vOutros do
    begin
      vPlano.Add(Format(cmGuardaVaiVoltar, [ExtractFileName(vPasta)]));
      if not PodeRestaurar(vPasta, vRecusou) then
        vPlano.Add('  ' + Format(emTrocaPermissao, [FIDE.Nome, vRecusou]));
    end;
    vOutros.Clear;
    if vExistente.Pacotes.Count > 0 then
      vPlano.Add(Format(cmTirarDaIDE, [Juntar(vExistente.Pacotes, True)]));
    if vExistente.Pacotes64.Count > 0 then
      vPlano.Add(Format(cmTirarDaIDE64, [Juntar(vExistente.Pacotes64, True)]));
    if vExistente.Caminhos.Count > 0 then
      vPlano.Add(Format(cmTirarCaminhos, [vExistente.Caminhos.Count]));
    if vExistente.Variavel <> '' then
      vPlano.Add(Format(cmApagarVariavel, [vExistente.Variavel]));
    if (vExistente.Pacotes.Count > 0) or (vExistente.Pacotes64.Count > 0) then
      vPlano.Add(cmBplsFicam);
    OutrosComRAL(FRegistro, vExistente, vOutros);
    if vOutros.Count > 0 then
      vPlano.Add(Format(cmOutrosUsamRAL, [Juntar(vOutros, False)]));
    Result := vPlano.Text;
  finally
    vExistente.Free;
    vLista.Free;
    vRecibos.Free;
    vOutros.Free;
    vPlano.Free;
  end;
end;

function TInstalacaoDelphi.SalvarDesinstalacao: string;
var
  vRaiz, vIDE: TJSONObject;
  vArquivo: TStringList;
  vPasta: string;
begin
  Result := '';
  vRaiz := TJSONObject.Create;
  try
    vRaiz.Add('instalador', 'RALInstaller');
    vRaiz.Add('acao', 'desinstalacao');
    vRaiz.Add('data', FormatDateTime('yyyy"-"mm"-"dd"T"hh":"nn":"ss', Now));
    vIDE := TJSONObject.Create;
    vIDE.Add('tipo', 'delphi');
    vIDE.Add('nome', FIDE.Nome);
    vIDE.Add('raiz', FIDE.RootDir);
    vIDE.Add('chave', 'HKCU' + FRegistro.Chave);
    vRaiz.Add('ide', vIDE);
    vRaiz.Add('registro', FRegistro.AlteracoesJSON);
    // fora da pasta dos recibos: nao e uma instalacao
    vPasta := IncludeTrailingPathDelimiter(FPastaRecibos) + 'desinstalacoes';
    ForceDirectories(vPasta);
    Result := ArquivoReciboLivre(vPasta, Format('delphi-%s-%s',
      [FIDE.BDSVersao, FormatDateTime('yyyymmdd-hhnnss', Now)]));
    vArquivo := TStringList.Create;
    try
      vArquivo.Text := vRaiz.FormatJSON;
      vArquivo.SaveToFile(Result);
    finally
      vArquivo.Free;
    end;
  finally
    vRaiz.Free;
  end;
end;

function TInstalacaoDelphi.Desinstalar: boolean;
var
  vExistente: TInstalacaoExistente;
  vRecibos: TRecibos;
  vLista: TList;
  vValores, vItens, vSubchaves: TStringList;
  vInt, vPos: integer;
  vSub, vEntrada, vValor, vNovo: string;
begin
  Result := True;
  FRelatorio.Clear;
  FAvisos.Clear;
  FreeAndNil(FRegistro);
  GarantirRegistro;
  if not FRegistro.ChaveExiste then
  begin
    Logar(Format(emDelphiNuncaAberto, [FIDE.Nome, FRegistro.Chave]));
    Exit(False);
  end;
  if FExigirIDEFechada and FRegistro.IDEEmExecucao then
  begin
    Logar(Format(emIDEAbertaDesinstalar, [FIDE.Nome]));
    Exit(False);
  end;

  if not FSimular and not RecuperarGuardas(FIDE.RootDir, FLog) then
    Exit(False);

  // desfazer os recibos tira $(PascalRAL), e com ela a arvore que diz quais
  // pacotes sao do RAL: os nomes sao colhidos antes
  vExistente := Existente;
  try
    FNomesAntes.Assign(vExistente.Nomes);
  finally
    vExistente.Free;
  end;

  // 1. o que o instalador fez: os recibos, do mais novo ao mais velho
  vRecibos := TRecibos.Create(True);
  vLista := TList.Create;
  try
    vRecibos.Carregar(FPastaRecibos);
    vRecibos.DaIDE(FIDE.RootDir, vLista);
    if (vLista.Count > 0) and not FSimular then
      if not DesinstalarIDE(FPastaRecibos, FIDE.RootDir, FLog, False,
                            FExigirIDEFechada) then
        Result := False;
    // F23: guardado sem recibo que fale dele (nao deu para grava-lo)
    if Result and not FSimular then
    begin
      vItens := TStringList.Create;
      try
        ListarGuardas(FIDE.RootDir, False, vItens);
        for vValor in vItens do
          if not RestaurarGuarda(vValor, FLog) then
            Result := False;
      finally
        vItens.Free;
      end;
    end;
  finally
    vLista.Free;
    vRecibos.Free;
  end;

  // 2. o que sobrou, feito a mao (ou antes do instalador)
  FreeAndNil(FRegistro);
  GarantirRegistro;
  vExistente := Existente;
  vValores := TStringList.Create;
  vItens := TStringList.Create;
  vSubchaves := TStringList.Create;
  try
    if not vExistente.Existe then
    begin
      Logar(cmDesinstaladoSemResto);
      Exit;
    end;
    for vInt := 0 to Pred(vExistente.Pacotes.Count) do
    begin
      vValor := vExistente.Pacotes.ValueFromIndex[vInt];
      Logar('  Known Packages -= ' + vValor);
      if not FRegistro.Remover('Known Packages', vValor) then
        Result := False;
    end;
    for vInt := 0 to Pred(vExistente.Pacotes64.Count) do
    begin
      vValor := vExistente.Pacotes64.ValueFromIndex[vInt];
      Logar('  Known Packages x64 -= ' + vValor);
      if not FRegistro.Remover('Known Packages x64', vValor) then
        Result := False;
    end;
    // o mesmo pacote desabilitado numa vez que falhou
    for vSub in TStringArray.Create('Disabled Packages', 'Disabled Packages x64') do
    begin
      FRegistro.ListarValores(vSub, vValores);
      for vValor in vValores do
        if vExistente.DoRAL(NomeDoBpl(FRegistro.Expandir(vValor), vExistente.Nomes)) then
        begin
          Logar('  ' + vSub + ' -= ' + vValor);
          FRegistro.Remover(vSub, vValor);
        end;
    end;

    // library path: cada plataforma perde so as entradas do RAL
    for vInt := 0 to Pred(vExistente.Caminhos.Count) do
    begin
      vSub := Copy(vExistente.Caminhos[vInt], 1, Pos('|', vExistente.Caminhos[vInt]) - 1);
      if vSubchaves.IndexOf(vSub) < 0 then
        vSubchaves.Add(vSub);
    end;
    for vSub in vSubchaves do
    begin
      vItens.StrictDelimiter := True;
      vItens.Delimiter := ';';
      vItens.DelimitedText := FRegistro.LerValor(vSub, 'Search Path');
      vNovo := '';
      for vPos := 0 to Pred(vItens.Count) do
      begin
        vEntrada := vItens[vPos];
        if vExistente.Caminhos.IndexOf(vSub + '|' + Trim(vEntrada)) >= 0 then
        begin
          Logar(Format(cmCaminhoRemovido, [vSub, Trim(vEntrada)]));
          Continue;
        end;
        if vNovo <> '' then
          vNovo := vNovo + ';';
        vNovo := vNovo + vEntrada;
      end;
      if not FRegistro.Escrever(vSub, 'Search Path', vNovo) then
        Result := False;
    end;

    if vExistente.Variavel <> '' then
    begin
      Logar(Format(cmVariavelRemovida, [vExistente.Variavel]));
      if not FRegistro.Remover('Environment Variables', 'PascalRAL') then
        Result := False;
    end;
    if (FRegistro.LerValor(cVariaveisIDE64, 'PascalRAL') <> '') and
       not FRegistro.Remover(cVariaveisIDE64, 'PascalRAL') then
      Result := False;

    OutrosComRAL(FRegistro, vExistente, vItens);
    if vItens.Count > 0 then
      FAvisos.Add(Format(cmOutrosUsamRALAviso, [Juntar(vItens, False)]));

    if not FSimular and (FRegistro.TotalAlteracoes > 0) then
      try
        Logar(Format(cmDesfazerDesinstalacao, [SalvarDesinstalacao]));
      except
        on E: Exception do
          FAvisos.Add(Format(emGravarRecibo, [E.Message]));
      end;
    FRelatorio.Add(Format(cmRegistroAlteracoes,
      [FRegistro.TotalAlteracoes, FRegistro.Chave, IfThen(FSimular, cmSimulado, '')]));
    for vInt := 0 to Pred(FAvisos.Count) do
      FRelatorio.Add(cmPrefixoAvisoRelatorio + FAvisos[vInt]);
  finally
    vSubchaves.Free;
    vItens.Free;
    vValores.Free;
    vExistente.Free;
  end;
end;

end.