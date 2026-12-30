/// What each IDE can install, before trying. Most of it comes from the disk,
/// with no manifest at all, so that a new package does not depend on someone
/// remembering to write a rule:
/// - Delphi, packages: what requires asks (and the Indy/FireDAC the .dproj uses)
///   must exist as a .dcp in the IDE. XE2 has no FireDAC.dcp.
/// - Delphi, units: the RTL units the package units use must exist as .dcu in
///   lib\win32\release. NetHttpRAL uses System.Net.HttpClient, which only exists
///   from XE8 on. {$IFDEF}s are evaluated with that IDE's symbols (DELPHIXE4UP
///   of PascalRAL.inc, VER230, MSWINDOWS). Unknown symbols and {$IF expression}
///   leave the block out: when in doubt, nothing is blamed.
/// - Dependency: the version per compiler comes from the recipe
///   ("fonte.versoes"); when no version works, the package that needs it stays
///   out, unless the IDE already has the dependency.
/// What cannot be deduced comes from the manifest: an IDE range per package,
/// the IDEs a RAL version is known not to work in, and the dependency version
/// *this* RAL version requires. The manifest belongs to the RAL version: a
/// ralinstaller.json at its root wins; without it, the copy embedded in the
/// installer (RCDATA MANIFESTO_RAL, from manifesto/ral.json). The embedded copy
/// speaks of every RAL version at once, so its rules may carry a RAL range
/// (ral-min, ral-max): a published tag cannot gain a ralinstaller.json. A
/// branch matches by the version its RALConsts.pas declares (RALVERSION).
///
///   {
///     "formato": 1,
///     "pacotes": [ { "pacote": "SynopseRAL", "delphi-min": "2009",
///                    "motivo": "..." } ],
///     "bloqueios": [ { "ral-max": "1.1.x", "delphi-min": "XE2",
///                      "delphi-max": "XE2", "motivo": "..." },
///                    { "delphi-max": "2010", "motivo": "minimo: Delphi XE" } ],
///     "dependencias": [ { "receita": "mORMot2", "versao": "master" } ]
///   }
///
/// "pacotes" say where a package holds (outside the range it stays out);
/// "bloqueios" say where something is known broken (inside the range it is
/// refused): without "pacote", the whole RAL version for that IDE.
unit RALInst.Compatibilidade;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Contnrs, fpjson,
  RALInst.Catalogo, RALInst.IDE, RALInst.Receitas, RALInst.Verificadas;

type
  /// The package only holds inside the range ("pacotes"), or something is
  /// refused inside it ("bloqueios").
  TRegraPacote = class
  public
    /// From "bloqueios": the range is where it does NOT work
    Bloqueio: boolean;
    Condicao: TCondicaoIDE;
    Motivo: string;
    /// Empty in a block: the whole RAL version
    Pacote: string;
    /// RAL versions the rule speaks of ('' = any); 'x' matches any number
    RALMax: string;
    RALMin: string;
    constructor Create;
    destructor Destroy; override;
    /// The rule speaks of this RAL version (unknown version: only rules with
    /// no RAL range)
    function ValeParaRAL(const AVersaoRAL: string): boolean;
  end;

  /// Rules of one RAL version that cannot be read from its packages.
  TManifesto = class
  private
    FDependencias: TObjectList;
    FErros: TStringList;
    FOrigem: string;
    FRegras: TObjectList;
    FSemIDE: TObjectList;
    FVersaoRAL: string;
    function GetRegra(AIndex: integer): TRegraPacote;
    function GetSemIDE(AIndex: integer): TRegraPacote;
    function GetTotalRegras: integer;
    function GetTotalSemIDE: integer;
  public
    constructor Create;
    destructor Destroy; override;
    /// F16: what the project's sweep found broken becomes a block of the
    /// whole version for that exact IDE, with the first error as the reason
    procedure AcrescentarFalhas(AVerificadas: TVerificadas);
    /// A file on disk (the test tools, which have no resource)
    function CarregarArquivo(const AArquivo: string): boolean;
    /// The RAL version's own (ralinstaller.json at its root), else the
    /// embedded; plus the failures of the project's sweep (verificadas.json)
    procedure CarregarPadrao(AOrigem: TOrigemArquivos);
    /// The embedded copy (RCDATA MANIFESTO_RAL)
    procedure CarregarRecurso;
    /// False (and the reason in Erros) when it is not a valid manifest; nothing
    /// of a refused manifest is kept
    function CarregarTexto(const ATexto, AOrigem: string): boolean;
    procedure Limpar;
    /// Version rules of this recipe, in order (TRegraVersao)
    procedure RegrasDependencia(const AReceita: string; ALista: TList);

    property Erros: TStringList read FErros;
    /// Where it came from: 'ralinstaller.json of the version', 'embedded'
    property Origem: string read FOrigem;
    property Regras[AIndex: integer]: TRegraPacote read GetRegra;
    /// "sem-ide": packages that are only compiled and registered (the link),
    /// never put in the IDE's list: they link libraries the IDE does not have
    property SemIDE[AIndex: integer]: TRegraPacote read GetSemIDE;
    property TotalRegras: integer read GetTotalRegras;
    property TotalSemIDE: integer read GetTotalSemIDE;
    /// The RAL version the rules are matched against ('1.1.0', '2.0.0'):
    /// RALVERSION of the tree, read by CarregarPadrao; '' when unknown
    property VersaoRAL: string read FVersaoRAL write FVersaoRAL;
  end;

  /// Where the dependency already is in this IDE ('' if it is not): the
  /// detection of each kind of IDE's engine.
  TDetectarDependencia = function(AIDE: TIDEInstance;
    AReceita: TReceita): string of object;
  /// Root of the installed copy of the dependency in this IDE ('' if unknown).
  TPastaDependencia = function(AIDE: TIDEInstance; AReceita: TReceita): string of object;

  /// Decides what fits in each IDE and which dependency version it takes.
  TCompatibilidade = class
  private
    /// file -> exists (FileExists cache per IDE)
    FArquivos: TStringList;
    FCatalogo: TCatalogo;
    FDetectar: TDetectarDependencia;
    FManifesto: TManifesto;
    FPastaInstalada: TPastaDependencia;
    FReceitas: TReceitas;
    /// unit file -> RTL units used outside {$IFDEF}
    FUsos: TStringList;
    /// FileExists with a cache
    function Existe(const AArquivo: string): boolean;
    /// The first version rule (manifest, then recipe) that holds for the IDE;
    /// nil when none does
    function RegraDependencia(AReceita: TReceita; AIDE: TIDEInstance): TRegraVersao;
    /// Does a recipe provide this package name to this Delphi?
    function FornecidoPorReceita(AIDE: TIDEInstance; const ANome: string): boolean;
    /// Missing .dcp or RTL .dcu in a Delphi (APlataforma: the lib\<plat> the
    /// units are checked against; the .dcp only for Win32)
    function MotivoDelphi(APacote: TPacote; AIDE: TIDEInstance;
      const APlataforma: string = 'win32'): string;
    /// A dependency that no version satisfies, or an unusable installed copy
    function MotivoDependencias(APacote: TPacote; AIDE: TIDEInstance): string;
    /// RTL units a unit uses with this IDE's (and platform's) symbols (cached)
    function UsosDaUnidade(const AArquivo: string; AIDE: TIDEInstance;
      const APlataforma: string = 'win32'): TStrings;
  public
    /// Owns nothing; manifest and recipes may be nil
    constructor Create(ACatalogo: TCatalogo; AManifesto: TManifesto;
      AReceitas: TReceitas);
    destructor Destroy; override;
    /// Does the installed copy (in APasta) work in this IDE? '' when it does,
    /// or no check blames it; else the recipe's warning
    function AvisoInstalada(AReceita: TReceita; AIDE: TIDEInstance;
      const APasta: string): string;
    /// Removes from the list (in dependency order) what does not fit the IDE
    /// and whoever depends on it; AFora gets name=reason
    procedure Filtrar(ALista: TList; AIDE: TIDEInstance; AFora: TStrings);
    /// '' when the package itself fits the IDE; else why not. What it
    /// requires from RAL itself is Filtrar's business
    function Motivo(APacote: TPacote; AIDE: TIDEInstance): string;
    /// F17: '' when the package units find, on another Delphi platform, the
    /// RTL units they use with that platform's symbols; only the library path
    /// of that platform depends on it (nothing is compiled there)
    function MotivoPlataforma(APacote: TPacote; AIDE: TIDEInstance;
      const APlataforma: string): string;
    /// '' when the package may be put in the IDE's list; else why it is only
    /// registered (the manifest's "sem-ide" rule: it links libraries that the
    /// IDE does not have, so linking it into the IDE would break the build)
    function MotivoSemIDE(APacote: TPacote; AIDE: TIDEInstance): string;
    /// F15: '' when this RAL version may go to the IDE; else why not (a block
    /// with no package matches the IDE: "minimo Delphi XE", "1.1 no XE2")
    function MotivoVersao(AIDE: TIDEInstance): string;
    /// The dependency version for this IDE: the manifest's (of this RAL
    /// version), the recipe's by range, or the recipe default. '' and AMotivo
    /// set when no version works
    function VersaoDependencia(AReceita: TReceita; AIDE: TIDEInstance;
      out AMotivo: string): string;
    /// The revision the rule that VersaoDependencia picks asks of the copy's
    /// version file (AArquivo); '' when the rule asks none
    function RevisaoDependencia(AReceita: TReceita; AIDE: TIDEInstance;
      out AArquivo: string): string;

    property Detectar: TDetectarDependencia read FDetectar write FDetectar;
    property PastaInstalada: TPastaDependencia read FPastaInstalada write FPastaInstalada;
  end;

/// Key of PastasDependencias: the same dependency may be downloaded in two
/// versions (stable Zeos for Delphi, 8.0-patches for FPC 3.3)
function ChaveDependencia(const AReceita, AVersao: string): string;
/// F15: why NO RAL version goes to this IDE, by the embedded manifest's blocks
/// that speak of every version (the minimum Delphi XE, FPC 3.2.0); '' when
/// some may. The IDE list uses it before a version is chosen
function MotivoMinimoIDE(AIDE: TIDEInstance): string;
/// The symbols PascalRAL.inc and the compiler define for this Delphi IDE
/// (DELPHIXE4UP, VER360, MSWINDOWS...), for a platform (Win32 by default)
procedure SimbolosDelphi(AIDE: TIDEInstance; ADefinidos, ANaoDefinidos: TStrings;
  const APlataforma: string = 'win32');
/// F15: the RAL version a tree declares (RALVERSION of RALConsts.pas, in
/// src/core or src/base), without the build suffix: '1.2.0-108' -> '1.2.0'; ''
/// when it does not say
function VersaoRALDaOrigem(AOrigem: TOrigemArquivos): string;
/// '1.2.0-108' -> '1.2.0', 'v1.1' -> '1.1'; '' when it is not a number
function VersaoRALNumerica(const AVersao: string): string;
/// The units the source uses with the known symbols: {$IFDEF X} with X in
/// ADefinidos counts, in ANaoDefinidos does not (and its {$ELSE} counts); a
/// symbol in neither, and {$IF expression}, leave the block out
procedure UsosEfetivos(const AFonte: string; ADefinidos, ANaoDefinidos: TStrings;
  ALista: TStrings);
/// The units the source uses outside any {$IF...}: comments, strings and
/// directives are respected
procedure UsosIncondicionais(const AFonte: string; ALista: TStrings);

implementation

uses
  jsonparser, StrUtils,
  RALInst.Mensagens;

const
  // so unidades destes namespaces sao conferidas contra a IDE: o resto e do
  // RAL ou de terceiros (mormot.*, Z*, Id*), e isso e assunto da F7
  NamespacesRTL: array[0..14] of string = (
    'System', 'Winapi', 'Vcl', 'Data', 'FireDAC', 'Xml', 'Web', 'Soap', 'REST',
    'Datasnap', 'FMX', 'Posix', 'Androidapi', 'Macapi', 'iOSapi'
  );

function ChaveDependencia(const AReceita, AVersao: string): string;
begin
  Result := AReceita + '@' + AVersao;
end;

var
  GManifestoEmbutido: TManifesto = nil;

function MotivoMinimoIDE(AIDE: TIDEInstance): string;
var
  vCompat: TCompatibilidade;
begin
  if GManifestoEmbutido = nil then
  begin
    GManifestoEmbutido := TManifesto.Create;
    GManifestoEmbutido.CarregarRecurso;
  end;
  // sem versao do RAL, so casam os bloqueios sem faixa de versao
  vCompat := TCompatibilidade.Create(nil, GManifestoEmbutido, nil);
  try
    Result := vCompat.MotivoVersao(AIDE);
  finally
    vCompat.Free;
  end;
end;

procedure UsosIncondicionais(const AFonte: string; ALista: TStrings);
begin
  UsosEfetivos(AFonte, nil, nil, ALista);
end;

procedure UsosEfetivos(const AFonte: string; ADefinidos, ANaoDefinidos: TStrings;
  ALista: TStrings);
var
  vPos, vTam, vInicio: integer;
  vEmUses: boolean;
  vToken, vDiretiva, vArgumento: string;
  // um caractere por {$IF...} aberto: A ativo, I inativo, D desconhecido
  vPilha: string;
  vDef, vNaoDef: TStringList;

  function Estado(const ASimbolo: string; ANegado: boolean): char;
  begin
    if vDef.IndexOf(ASimbolo) >= 0 then
      Result := 'A'
    else if vNaoDef.IndexOf(ASimbolo) >= 0 then
      Result := 'I'
    else
      Exit('D');
    if ANegado then
      if Result = 'A' then
        Result := 'I'
      else
        Result := 'A';
  end;

  function Ativo: boolean;
  begin
    Result := StringReplace(vPilha, 'A', '', [rfReplaceAll]) = '';
  end;

begin
  vTam := Length(AFonte);
  vPos := 1;
  vPilha := '';
  vEmUses := False;
  vDef := TStringList.Create;
  vNaoDef := TStringList.Create;
  try
    vDef.CaseSensitive := False;
    vNaoDef.CaseSensitive := False;
    if ADefinidos <> nil then
      vDef.AddStrings(ADefinidos);
    if ANaoDefinidos <> nil then
      vNaoDef.AddStrings(ANaoDefinidos);
  while vPos <= vTam do
  begin
    case AFonte[vPos] of
      '{':
        begin
          vInicio := vPos;
          while (vPos <= vTam) and (AFonte[vPos] <> '}') do
            Inc(vPos);
          if (vInicio < vTam) and (AFonte[vInicio + 1] = '$') then
          begin
            // {$IFDEF X}, {$IF Defined(X)}, {$ENDIF}: nome e primeiro argumento
            vDiretiva := Trim(StringReplace(Copy(AFonte, vInicio + 2,
                                                 vPos - vInicio - 2),
                                            #9, ' ', [rfReplaceAll]));
            vArgumento := Trim(Copy(vDiretiva, Pos(' ', vDiretiva + ' ') + 1, MaxInt));
            vArgumento := Copy(vArgumento, 1, Pos(' ', vArgumento + ' ') - 1);
            vDiretiva := UpperCase(Copy(vDiretiva, 1, Pos(' ', vDiretiva + ' ') - 1));
            if vDiretiva = 'IFDEF' then
              vPilha := vPilha + Estado(vArgumento, False)
            else if vDiretiva = 'IFNDEF' then
              vPilha := vPilha + Estado(vArgumento, True)
            else if (vDiretiva = 'IF') or (vDiretiva = 'IFOPT') then
              // expressao: o instalador nao avalia
              vPilha := vPilha + 'D'
            else if (vDiretiva = 'ELSE') and (vPilha <> '') then
            begin
              case vPilha[Length(vPilha)] of
                'A': vPilha[Length(vPilha)] := 'I';
                'I': vPilha[Length(vPilha)] := 'A';
              end;
            end
            else if (vDiretiva = 'ELSEIF') and (vPilha <> '') then
              vPilha[Length(vPilha)] := 'D'
            else if ((vDiretiva = 'ENDIF') or (vDiretiva = 'IFEND')) and
                    (vPilha <> '') then
              Delete(vPilha, Length(vPilha), 1)
            else if (vDiretiva = 'DEFINE') and Ativo and (vArgumento <> '') then
            begin
              vDef.Add(vArgumento);
              if vNaoDef.IndexOf(vArgumento) >= 0 then
                vNaoDef.Delete(vNaoDef.IndexOf(vArgumento));
            end
            else if (vDiretiva = 'UNDEF') and Ativo and (vArgumento <> '') then
            begin
              vNaoDef.Add(vArgumento);
              if vDef.IndexOf(vArgumento) >= 0 then
                vDef.Delete(vDef.IndexOf(vArgumento));
            end;
          end;
          Inc(vPos);
        end;
      '(':
        if (vPos < vTam) and (AFonte[vPos + 1] = '*') then
        begin
          vPos := PosEx('*)', AFonte, vPos + 2);
          if vPos = 0 then
            Exit;
          Inc(vPos, 2);
        end
        else
          Inc(vPos);
      '/':
        if (vPos < vTam) and (AFonte[vPos + 1] = '/') then
        begin
          while (vPos <= vTam) and not (AFonte[vPos] in [#10, #13]) do
            Inc(vPos);
        end
        else
          Inc(vPos);
      '''':
        begin
          Inc(vPos);
          while (vPos <= vTam) and (AFonte[vPos] <> '''') do
            Inc(vPos);
          Inc(vPos);
        end;
      ';':
        begin
          vEmUses := False;
          Inc(vPos);
        end;
      'A'..'Z', 'a'..'z', '_':
        begin
          vInicio := vPos;
          while (vPos <= vTam) and
                (AFonte[vPos] in ['A'..'Z', 'a'..'z', '0'..'9', '_', '.']) do
            Inc(vPos);
          vToken := Copy(AFonte, vInicio, vPos - vInicio);
          if SameText(vToken, 'uses') then
            vEmUses := True
          else if vEmUses and Ativo and not SameText(vToken, 'in') and
                  (ALista.IndexOf(vToken) < 0) then
            ALista.Add(vToken);
        end;
    else
      Inc(vPos);
    end;
  end;
  finally
    vNaoDef.Free;
    vDef.Free;
  end;
end;

function VersaoRALNumerica(const AVersao: string): string;
begin
  Result := Trim(AVersao);
  if (Result <> '') and (Result[1] in ['v', 'V']) then
    Delete(Result, 1, 1);
  if Pos('-', Result) > 0 then
    Result := Copy(Result, 1, Pos('-', Result) - 1);
  if (Result = '') or not (Result[1] in ['0'..'9']) then
    Result := '';
end;

function VersaoRALDaOrigem(AOrigem: TOrigemArquivos): string;
var
  vArquivo, vTexto: string;
  vPos, vFim: integer;
begin
  Result := '';
  if AOrigem = nil then
    Exit;
  for vArquivo in TStringArray.Create('src/core/RALConsts.pas',
                                      'src/base/RALConsts.pas') do
  begin
    if not AOrigem.Existe(vArquivo) then
      Continue;
    try
      vTexto := AOrigem.Ler(vArquivo);
    except
      Continue;
    end;
    // RALVERSION = '1.2.0-108';
    vPos := Pos('RALVERSION', UpperCase(vTexto));
    if vPos = 0 then
      Continue;
    vPos := PosEx('''', vTexto, vPos);
    vFim := PosEx('''', vTexto, vPos + 1);
    if (vPos > 0) and (vFim > vPos) then
      Exit(VersaoRALNumerica(Copy(vTexto, vPos + 1, vFim - vPos - 1)));
  end;
end;

procedure SimbolosDelphi(AIDE: TIDEInstance; ADefinidos, ANaoDefinidos: TStrings;
  const APlataforma: string);
var
  vInt: integer;
  vNome, vPlat: string;
begin
  // os DELPHI<x>UP do PascalRAL.inc, pela versao da IDE: 'Delphi 10 Seattle'
  // -> DELPHI10_0UP, 'Delphi 10.1 Berlin' -> DELPHI10_1UP, 'Delphi XE2' ->
  // DELPHIXE2UP. O Delphi 8 (.NET) nao esta na tabela, mas o .inc o define do
  // 2005 em diante
  for vInt := Low(DelphiProdutos) to High(DelphiProdutos) do
  begin
    vNome := Copy(DelphiProdutos[vInt].Nome, 8, MaxInt);
    vNome := Copy(vNome, 1, Pos(' ', vNome + ' ') - 1);
    vNome := StringReplace(vNome, '.', '_', [rfReplaceAll]);
    if vNome = '10' then
      vNome := '10_0';
    if CompararVersoes(DelphiProdutos[vInt].VersaoNum, AIDE.Versao) <= 0 then
      ADefinidos.Add('DELPHI' + vNome + 'UP')
    else
      ANaoDefinidos.Add('DELPHI' + vNome + 'UP');
  end;
  if CompararVersoes(AIDE.Versao, '17.0') >= 0 then
    ADefinidos.Add('DELPHI8UP')
  else
    ANaoDefinidos.Add('DELPHI8UP');
  if CompararVersoes(AIDE.Versao, '20.0') >= 0 then
    ADefinidos.Add('UNICODE')
  else
    ANaoDefinidos.Add('UNICODE');
  if AIDE.VersaoCompilador <> '' then
    ADefinidos.Add(AIDE.VersaoCompilador);
  ADefinidos.Add('CONDITIONALEXPRESSIONS');
  ANaoDefinidos.AddStrings(['FPC', 'CLR', 'LAZARUS']);
  // F17: os simbolos de cada plataforma; o que o Delphi talvez defina (LINUX
  // no Android) fica de fora das duas listas: na duvida, nao se acusa
  vPlat := LowerCase(APlataforma);
  if vPlat = 'win64' then
  begin
    ADefinidos.AddStrings(['MSWINDOWS', 'WINDOWS', 'WIN64', 'CPUX64', 'CPU64',
                           'CPU64BITS']);
    ANaoDefinidos.AddStrings(['WIN32', 'CPUX86', 'CPU386', 'LINUX', 'UNIX', 'POSIX',
                              'DARWIN', 'MACOS', 'ANDROID', 'IOS']);
  end
  else if vPlat = 'linux64' then
  begin
    ADefinidos.AddStrings(['LINUX', 'LINUX64', 'POSIX', 'POSIX64', 'CPUX64', 'CPU64',
                           'CPU64BITS']);
    ANaoDefinidos.AddStrings(['MSWINDOWS', 'WINDOWS', 'WIN32', 'WIN64', 'MACOS',
                              'ANDROID', 'IOS', 'CPUX86', 'CPU386']);
  end
  else if (vPlat = 'osx64') or (vPlat = 'osxarm64') or (vPlat = 'osx32') then
  begin
    ADefinidos.AddStrings(['MACOS', 'POSIX', 'OSX']);
    if vPlat <> 'osx32' then
      ADefinidos.AddStrings(['MACOS64', 'CPU64', 'CPU64BITS']);
    ANaoDefinidos.AddStrings(['MSWINDOWS', 'WINDOWS', 'WIN32', 'WIN64', 'LINUX',
                              'ANDROID', 'IOS']);
  end
  else if (vPlat = 'android') or (vPlat = 'android64') then
  begin
    ADefinidos.AddStrings(['ANDROID', 'POSIX']);
    ANaoDefinidos.AddStrings(['MSWINDOWS', 'WINDOWS', 'WIN32', 'WIN64', 'MACOS',
                              'IOS', 'CPUX86', 'CPU386', 'CPUX64']);
  end
  else if Copy(vPlat, 1, 3) = 'ios' then
  begin
    ADefinidos.AddStrings(['IOS', 'MACOS', 'POSIX']);
    ANaoDefinidos.AddStrings(['MSWINDOWS', 'WINDOWS', 'WIN32', 'WIN64', 'LINUX',
                              'ANDROID', 'CPUX86', 'CPU386', 'CPUX64']);
  end
  else
  begin
    // Win32: a do design-time
    ADefinidos.AddStrings(['MSWINDOWS', 'WINDOWS', 'WIN32', 'CPUX86', 'CPU386',
                           'CPU32BITS']);
    ANaoDefinidos.AddStrings(['LINUX', 'UNIX', 'POSIX', 'DARWIN', 'MACOS', 'ANDROID',
                              'IOS', 'WIN64', 'CPUX64', 'CPU64']);
  end;
end;

function DaRTL(const AUnidade: string): boolean;
var
  vPrefixo: string;
begin
  Result := False;
  if Pos('.', AUnidade) = 0 then
    Exit;
  vPrefixo := Copy(AUnidade, 1, Pos('.', AUnidade) - 1);
  Result := AnsiIndexText(vPrefixo, NamespacesRTL) >= 0;
end;

{ TRegraPacote }

constructor TRegraPacote.Create;
begin
  inherited Create;
  Condicao := TCondicaoIDE.Create;
end;

function TRegraPacote.ValeParaRAL(const AVersaoRAL: string): boolean;
begin
  Result := True;
  if (RALMin = '') and (RALMax = '') then
    Exit;
  // versao do RAL desconhecida (pasta sem RALConsts): regra com faixa nao casa
  if AVersaoRAL = '' then
    Exit(False);
  if (RALMin <> '') and (CompararVersoes(AVersaoRAL, RALMin) < 0) then
    Exit(False);
  if (RALMax <> '') and (CompararVersoes(AVersaoRAL, RALMax) > 0) then
    Exit(False);
end;

destructor TRegraPacote.Destroy;
begin
  Condicao.Free;
  inherited Destroy;
end;

{ TManifesto }

constructor TManifesto.Create;
begin
  inherited Create;
  FRegras := TObjectList.Create(True);
  FSemIDE := TObjectList.Create(True);
  FDependencias := TObjectList.Create(True);
  FErros := TStringList.Create;
end;

destructor TManifesto.Destroy;
begin
  FErros.Free;
  FDependencias.Free;
  FSemIDE.Free;
  FRegras.Free;
  inherited Destroy;
end;

function TManifesto.GetRegra(AIndex: integer): TRegraPacote;
begin
  Result := TRegraPacote(FRegras[AIndex]);
end;

function TManifesto.GetSemIDE(AIndex: integer): TRegraPacote;
begin
  Result := TRegraPacote(FSemIDE[AIndex]);
end;

function TManifesto.GetTotalSemIDE: integer;
begin
  Result := FSemIDE.Count;
end;

function TManifesto.GetTotalRegras: integer;
begin
  Result := FRegras.Count;
end;

procedure TManifesto.Limpar;
begin
  FRegras.Clear;
  FSemIDE.Clear;
  FDependencias.Clear;
  FOrigem := '';
  FVersaoRAL := '';
end;

function TManifesto.CarregarTexto(const ATexto, AOrigem: string): boolean;
var
  vJSON: TJSONData;
  vRaiz, vItem: TJSONObject;
  vLista: TJSONArray;
  vInt, vCampo, vSemIDEPassada: integer;
  vErro, vNome: string;
  vRegra: TRegraPacote;
  vVersao: TRegraVersao;
  vRegras, vDeps, vSemIDE: TObjectList;
  vAchou, vBloqueio: boolean;
  vSecao: string;
begin
  Result := False;
  vErro := '';
  vJSON := nil;
  vSemIDE := TObjectList.Create(True);
  vRegras := TObjectList.Create(True);
  vDeps := TObjectList.Create(True);
  try
    try
      vJSON := GetJSON(ATexto);
    except
      on E: Exception do
      begin
        FErros.Add(Format(emJSONInvalido, [AOrigem, E.Message]));
        Exit;
      end;
    end;
    if not (vJSON is TJSONObject) then
    begin
      FErros.Add(Format(emManifestoNaoObjeto, [AOrigem]));
      Exit;
    end;
    vRaiz := TJSONObject(vJSON);
    for vInt := 0 to Pred(vRaiz.Count) do
      if AnsiIndexStr(vRaiz.Names[vInt],
                      ['formato', 'pacotes', 'bloqueios', 'sem-ide', 'dependencias',
                       'comentario']) < 0 then
        vErro := Format(emCampoDesconhecido, [vRaiz.Names[vInt], 'manifesto']);
    if (vErro = '') and (vRaiz.Get('formato', 0) <> 1) then
      vErro := Format(emManifestoFormato, [vRaiz.Get('formato', 0)]);

    // "pacotes": onde o pacote vale; "bloqueios": onde algo nao funciona;
    // "sem-ide": o pacote so e compilado e registrado, nunca ligado a IDE
    for vSemIDEPassada := 0 to 2 do
    begin
      vBloqueio := vSemIDEPassada = 1;
      vSecao := IfThen(vSemIDEPassada = 2, 'sem-ide',
                       IfThen(vBloqueio, 'bloqueios', 'pacotes'));
      vLista := vRaiz.Get(vSecao, TJSONArray(nil));
      if vLista <> nil then
        for vInt := 0 to Pred(vLista.Count) do
        begin
          if vErro <> '' then
            Break;
          if not (vLista.Items[vInt] is TJSONObject) then
          begin
            vErro := Format(emReceitaItemObjeto, [vSecao]);
            Break;
          end;
          vItem := vLista.Objects[vInt];
          for vCampo := 0 to Pred(vItem.Count) do
          begin
            vNome := vItem.Names[vCampo];
            vAchou := AnsiIndexStr(vNome, ['pacote', 'motivo', 'comentario',
                                           'ral-min', 'ral-max']) >= 0;
            vAchou := vAchou or (AnsiIndexStr(vNome, CamposCondicao) >= 0);
            if not vAchou then
              vErro := Format(emCampoDesconhecido, [vNome, vSecao]);
          end;
          vRegra := TRegraPacote.Create;
          if vSemIDEPassada = 2 then
            vSemIDE.Add(vRegra)
          else
            vRegras.Add(vRegra);
          vRegra.Bloqueio := vBloqueio;
          vRegra.Pacote := vItem.Get('pacote', '');
          vRegra.Motivo := vItem.Get('motivo', '');
          vRegra.RALMin := vItem.Get('ral-min', '');
          vRegra.RALMax := vItem.Get('ral-max', '');
          // um bloqueio sem pacote vale para a versao inteira
          if (vRegra.Pacote = '') and not vBloqueio then
            vErro := emManifestoSemPacote
          else if (vBloqueio or (vSemIDEPassada = 2)) and (vRegra.Motivo = '') then
            vErro := IfThen(vSemIDEPassada = 2, emManifestoSemIDESemMotivo,
                            emManifestoBloqueioSemMotivo)
          else if vErro = '' then
            vRegra.Condicao.Ler(vItem, vErro);
        end;
    end;

    vLista := vRaiz.Get('dependencias', TJSONArray(nil));
    if vLista <> nil then
      for vInt := 0 to Pred(vLista.Count) do
      begin
        if vErro <> '' then
          Break;
        if not (vLista.Items[vInt] is TJSONObject) then
        begin
          vErro := Format(emReceitaItemObjeto, ['dependencias']);
          Break;
        end;
        vItem := vLista.Objects[vInt];
        vVersao := LerRegraVersao(vItem, 'dependencias',
                                  ['receita', 'ral-min', 'ral-max'], vErro);
        if vVersao = nil then
          Break;
        vVersao.RALMin := vItem.Get('ral-min', '');
        vVersao.RALMax := vItem.Get('ral-max', '');
        // a receita a que a regra se refere vai no campo Origem da regra
        vVersao.Origem := vItem.Get('receita', '');
        vDeps.Add(vVersao);
        if vVersao.Origem = '' then
          vErro := emManifestoSemReceita;
      end;

    if vErro <> '' then
    begin
      FErros.Add(Format(emManifestoRecusado, [AOrigem, vErro]));
      Exit;
    end;

    FRegras.Clear;
    FSemIDE.Clear;
    FDependencias.Clear;
    FOrigem := AOrigem;
    vSemIDE.OwnsObjects := False;
    for vInt := 0 to Pred(vSemIDE.Count) do
      FSemIDE.Add(vSemIDE[vInt]);
    vRegras.OwnsObjects := False;
    for vInt := 0 to Pred(vRegras.Count) do
      FRegras.Add(vRegras[vInt]);
    vDeps.OwnsObjects := False;
    for vInt := 0 to Pred(vDeps.Count) do
      FDependencias.Add(vDeps[vInt]);
    Result := True;
  finally
    vDeps.Free;
    vRegras.Free;
    vSemIDE.Free;
    vJSON.Free;
  end;
end;

const
  RecursoDados = PChar(10);

procedure TManifesto.CarregarRecurso;
var
  vStream: TResourceStream;
  vTexto: TStringList;
begin
  if FindResource(HINSTANCE, 'MANIFESTO_RAL', RecursoDados) = 0 then
    Exit;
  vStream := TResourceStream.Create(HINSTANCE, 'MANIFESTO_RAL', RecursoDados);
  vTexto := TStringList.Create;
  try
    vTexto.LoadFromStream(vStream);
    CarregarTexto(vTexto.Text, cmManifestoEmbutido);
  finally
    vTexto.Free;
    vStream.Free;
  end;
end;

function TManifesto.CarregarArquivo(const AArquivo: string): boolean;
var
  vTexto: TStringList;
begin
  Result := False;
  if not FileExists(AArquivo) then
  begin
    FErros.Add(Format(emArquivoNaoExiste, [AArquivo]));
    Exit;
  end;
  vTexto := TStringList.Create;
  try
    vTexto.LoadFromFile(AArquivo);
    Result := CarregarTexto(vTexto.Text, AArquivo);
  finally
    vTexto.Free;
  end;
end;

procedure TManifesto.CarregarPadrao(AOrigem: TOrigemArquivos);
begin
  Limpar;
  // F15: as regras com faixa de versao do RAL casam pelo que a arvore declara
  FVersaoRAL := VersaoRALDaOrigem(AOrigem);
  if (AOrigem <> nil) and AOrigem.Existe('ralinstaller.json') then
    try
      if not CarregarTexto(AOrigem.Ler('ralinstaller.json'),
                           Format(cmManifestoDaVersao, [AOrigem.Descricao])) then
        CarregarRecurso;
    except
      on E: Exception do
      begin
        FErros.Add('ralinstaller.json: ' + E.Message);
        CarregarRecurso;
      end;
    end
  else
    CarregarRecurso;
  // F16: o que a varredura do projeto achou quebrado
  AcrescentarFalhas(VerificadasPadrao);
end;

procedure TManifesto.AcrescentarFalhas(AVerificadas: TVerificadas);
var
  vInt, vProd: integer;
  vVerif: TVerificacaoIDE;
  vRegra: TRegraPacote;
begin
  if AVerificadas = nil then
    Exit;
  for vInt := 0 to Pred(AVerificadas.Count) do
  begin
    vVerif := AVerificadas[vInt];
    if vVerif.Ok then
      Continue;
    vRegra := TRegraPacote.Create;
    vRegra.Bloqueio := True;
    vRegra.RALMin := vVerif.RAL;
    vRegra.RALMax := vVerif.RAL;
    vRegra.Motivo := Format(cmFalhouNaVarredura, [vVerif.Motivo]);
    if vVerif.Tipo = 'delphi' then
    begin
      // o Delphi do manifesto e pelo nome (XE2, 12); BDS que a tabela nao
      // conhece nao tem como ser dito
      vProd := ProdutoPorBDS(vVerif.Versao);
      if vProd < 0 then
      begin
        vRegra.Free;
        Continue;
      end;
      vRegra.Condicao.DelphiMin := Copy(DelphiProdutos[vProd].Nome, 8, MaxInt);
      vRegra.Condicao.DelphiMax := vRegra.Condicao.DelphiMin;
    end
    else
    begin
      vRegra.Condicao.LazarusMin := vVerif.Versao;
      vRegra.Condicao.LazarusMax := vVerif.Versao + '.x';
      vRegra.Condicao.FPCMin := vVerif.FPC;
      vRegra.Condicao.FPCMax := vVerif.FPC;
      vRegra.Condicao.FPCVariante := vVerif.Variante;
    end;
    FRegras.Add(vRegra);
  end;
end;

procedure TManifesto.RegrasDependencia(const AReceita: string; ALista: TList);
var
  vInt: integer;
  vRegra: TRegraVersao;
begin
  for vInt := 0 to Pred(FDependencias.Count) do
  begin
    vRegra := TRegraVersao(FDependencias[vInt]);
    if not SameText(vRegra.Origem, AReceita) then
      Continue;
    // faixa de versao do RAL: de versao desconhecida, so as regras sem faixa
    if (vRegra.RALMin <> '') or (vRegra.RALMax <> '') then
    begin
      if FVersaoRAL = '' then
        Continue;
      if (vRegra.RALMin <> '') and (CompararVersoes(FVersaoRAL, vRegra.RALMin) < 0) then
        Continue;
      if (vRegra.RALMax <> '') and (CompararVersoes(FVersaoRAL, vRegra.RALMax) > 0) then
        Continue;
    end;
    ALista.Add(vRegra);
  end;
end;

{ TCompatibilidade }

constructor TCompatibilidade.Create(ACatalogo: TCatalogo; AManifesto: TManifesto;
  AReceitas: TReceitas);
begin
  inherited Create;
  FCatalogo := ACatalogo;
  FManifesto := AManifesto;
  FReceitas := AReceitas;
  FUsos := TStringList.Create;
  FUsos.OwnsObjects := True;
  FUsos.Sorted := True;
  FArquivos := TStringList.Create;
  FArquivos.Sorted := True;
end;

destructor TCompatibilidade.Destroy;
begin
  FArquivos.Free;
  FUsos.Free;
  inherited Destroy;
end;

function TCompatibilidade.Existe(const AArquivo: string): boolean;
var
  vIdx: integer;
begin
  vIdx := FArquivos.IndexOf(AArquivo);
  if vIdx >= 0 then
    Exit(FArquivos.Objects[vIdx] <> nil);
  Result := FileExists(AArquivo);
  FArquivos.AddObject(AArquivo, TObject(PtrInt(Ord(Result))));
end;

function TCompatibilidade.UsosDaUnidade(const AArquivo: string;
  AIDE: TIDEInstance; const APlataforma: string): TStrings;
var
  vIdx: integer;
  vLista, vTodos, vDef, vNaoDef: TStringList;
  vNome, vChave: string;
begin
  // o resultado depende da versao e da plataforma: {$IFDEF DELPHIXE4UP} e
  // {$IFDEF MSWINDOWS} escolhem outro uses
  vChave := AIDE.Versao + '|' + LowerCase(APlataforma) + '|' + AArquivo;
  vIdx := FUsos.IndexOf(vChave);
  if vIdx >= 0 then
    Exit(TStrings(FUsos.Objects[vIdx]));
  vLista := TStringList.Create;
  vLista.CaseSensitive := False;
  FUsos.AddObject(vChave, vLista);
  Result := vLista;
  // unidade de submodulo ainda nao baixado: sem fonte, sem conferencia
  if not FCatalogo.Origem.Existe(AArquivo) then
    Exit;
  vTodos := TStringList.Create;
  vDef := TStringList.Create;
  vNaoDef := TStringList.Create;
  try
    vTodos.CaseSensitive := False;
    SimbolosDelphi(AIDE, vDef, vNaoDef, APlataforma);
    try
      UsosEfetivos(FCatalogo.Origem.Ler(AArquivo), vDef, vNaoDef, vTodos);
    except
      Exit;
    end;
    for vNome in vTodos do
      if DaRTL(vNome) then
        vLista.Add(vNome);
  finally
    vNaoDef.Free;
    vDef.Free;
    vTodos.Free;
  end;
end;

function TCompatibilidade.FornecidoPorReceita(AIDE: TIDEInstance;
  const ANome: string): boolean;
var
  vInt: integer;
  vBloco: TBlocoIDE;
begin
  Result := False;
  if FReceitas = nil then
    Exit;
  for vInt := 0 to Pred(FReceitas.Count) do
  begin
    vBloco := FReceitas[vInt].Bloco(tpDelphi);
    if vBloco.FornecePacotes.IndexOf(ANome) < 0 then
      Continue;
    // F23: fora da faixa da regra (o Indy antes do XE), vale o que a IDE tem
    if (vBloco.Minimo = nil) or vBloco.Minimo.Condicao.Satisfaz(AIDE, False) then
      Exit(True);
  end;
end;

function TCompatibilidade.MotivoDelphi(APacote: TPacote; AIDE: TIDEInstance;
  const APlataforma: string): string;
var
  vLib, vDcp, vNome, vUnidade: string;
  vPastas: array of string;

  function TemDcp(const ANome: string): boolean;
  var
    vPasta: string;
  begin
    Result := False;
    for vPasta in vPastas do
      if (vPasta <> '') and
         (Existe(vPasta + ANome + '.dcp') or
          ((AIDE.SufixoPacote <> '') and
           Existe(vPasta + ANome + AIDE.SufixoPacote + '.dcp'))) then
        Exit(True);
  end;

begin
  Result := '';
  // as bibliotecas da propria IDE: lib\<plataforma>\release do XE em diante,
  // lib\ antes
  vLib := AIDE.RootDir + 'lib' + PathDelim + LowerCase(APlataforma) + PathDelim +
          'release' + PathDelim;
  if not DirectoryExists(vLib) and SameText(APlataforma, 'win32') then
    vLib := AIDE.RootDir + 'lib' + PathDelim;
  if not DirectoryExists(vLib) then
    Exit;
  vDcp := '';
  if AIDE.CommonDir <> '' then
    vDcp := AIDE.CommonDir + 'Dcp' + PathDelim;
  SetLength(vPastas, 2);
  vPastas[0] := vLib;
  vPastas[1] := vDcp;

  // pacotes que o requires exige, e o Indy/FireDAC que o .dproj usa: o que
  // uma receita fornece e assunto da F7 (baixa, ou diz que falta). So no
  // Win32: nas outras plataformas so vai o library path (F17), sem compilar
  if SameText(APlataforma, 'win32') then
  begin
    for vNome in APacote.Externos do
      if not FornecidoPorReceita(AIDE, vNome) and not TemDcp(vNome) then
        Exit(Format(cmMotivoSemPacote, [AIDE.Nome, vNome]));
    for vNome in APacote.Implicitos do
      if (AnsiStartsText('Indy', vNome) or AnsiStartsText('FireDAC', vNome)) and
         not FornecidoPorReceita(AIDE, vNome) and not TemDcp(vNome) then
        Exit(Format(cmMotivoSemPacote, [AIDE.Nome, vNome]));
  end;

  // as unidades da RTL que o pacote usa sem {$IFDEF}
  for vUnidade in APacote.Unidades do
    for vNome in UsosDaUnidade(vUnidade, AIDE, APlataforma) do
      if not Existe(vLib + vNome + '.dcu') then
        Exit(Format(cmMotivoSemUnidade, [vNome, AIDE.Nome]));
end;

function TCompatibilidade.MotivoPlataforma(APacote: TPacote; AIDE: TIDEInstance;
  const APlataforma: string): string;
begin
  Result := '';
  if (APacote.Tipo = tpDelphi) and (AIDE.Tipo = tiDelphi) then
    Result := MotivoDelphi(APacote, AIDE, APlataforma);
end;

function TCompatibilidade.MotivoVersao(AIDE: TIDEInstance): string;
var
  vInt: integer;
  vRegra: TRegraPacote;
  vPasta: string;
begin
  Result := '';
  if FManifesto <> nil then
    for vInt := 0 to Pred(FManifesto.TotalRegras) do
    begin
      vRegra := FManifesto.Regras[vInt];
      if not vRegra.Bloqueio or (vRegra.Pacote <> '') or
         not vRegra.ValeParaRAL(FManifesto.VersaoRAL) or
         not vRegra.Condicao.Relevante(AIDE) then
        Continue;
      // dentro da faixa e o bloqueio; IDE de versao desconhecida nao e bloqueada
      if vRegra.Condicao.Satisfaz(AIDE, False) then
        Exit(vRegra.Motivo);
    end;

  // F22: numa arvore com uma pasta por Delphi, a IDE sem pasta nao tem pacote
  // nenhum (o Delphi 2005-2009, um Delphi mais novo que a arvore)
  if (FCatalogo <> nil) and (AIDE <> nil) and (AIDE.Tipo = tiDelphi) and
     FCatalogo.PorVersao then
  begin
    vPasta := PastaPacotesDaIDE(AIDE);
    if vPasta = '' then
      Result := Format(cmMotivoSemPastaDelphi, [AIDE.Nome, FCatalogo.PastaDelphi])
    else if FCatalogo.PastasVersao.IndexOf(vPasta) < 0 then
      Result := Format(cmMotivoSemPastaVersao,
                       [AIDE.Nome, FCatalogo.PastaDelphi + '/' + vPasta]);
  end;
end;

function TCompatibilidade.AvisoInstalada(AReceita: TReceita; AIDE: TIDEInstance;
  const APasta: string): string;
var
  vInt: integer;
  vVerif: TVerificacao;
  vBloco: TBlocoIDE;
  vArquivo: string;
  vTexto: TStringList;
begin
  Result := '';
  if APasta = '' then
    Exit;
  if AIDE.Tipo = tiDelphi then
    vBloco := AReceita.Delphi
  else
    vBloco := AReceita.Lazarus;
  for vInt := 0 to Pred(vBloco.Verificacoes.Count) do
  begin
    vVerif := TVerificacao(vBloco.Verificacoes[vInt]);
    // FPC de versao desconhecida nao acusa: na duvida, nao se acusa nada
    if not vVerif.Condicao.Relevante(AIDE) or
       not vVerif.Condicao.Satisfaz(AIDE, False) then
      Continue;
    vArquivo := ExpandirRaiz('{raiz}/' + vVerif.Arquivo, APasta);
    if not FileExists(vArquivo) then
      Continue;
    vTexto := TStringList.Create;
    try
      vTexto.LoadFromFile(vArquivo);
      if CasaExpressao(vTexto.Text, vVerif.Expressao) then
        Exit(vVerif.Aviso);
    finally
      vTexto.Free;
    end;
  end;
end;

function TCompatibilidade.MotivoDependencias(APacote: TPacote;
  AIDE: TIDEInstance): string;
var
  vInt: integer;
  vReceita: TReceita;
  vTipo: TTipoPacote;
  vPasta: string;
begin
  Result := '';
  if FReceitas = nil then
    Exit;
  if AIDE.Tipo = tiDelphi then
    vTipo := tpDelphi
  else
    vTipo := tpLazarus;
  for vInt := 0 to Pred(FReceitas.Count) do
  begin
    vReceita := FReceitas[vInt];
    if not vReceita.Bloco(vTipo).Existe or not vReceita.Atende(APacote) then
      Continue;
    // a que ja esta na IDE vale, seja qual for a versao (§8) — a menos que a
    // receita saiba que aquela copia nao compila nesta IDE
    if Assigned(FDetectar) and (FDetectar(AIDE, vReceita) <> '') then
    begin
      if Assigned(FPastaInstalada) then
      begin
        vPasta := FPastaInstalada(AIDE, vReceita);
        Result := AvisoInstalada(vReceita, AIDE, vPasta);
        if Result <> '' then
          Exit(Format(cmMotivoInstaladaNaoCompila,
                      [vReceita.Nome, ExcludeTrailingPathDelimiter(vPasta), Result]));
      end;
      Continue;
    end;
    // comercial (uniGUI, AnyDAC) e sem download: nao estando, nao ha o que
    // fazer. Sem deteccao nao da para saber, e nao se acusa
    if Assigned(FDetectar) and not vReceita.PodeBaixar then
      Exit(Format(cmMotivoComercial, [vReceita.Nome, AIDE.Nome]));
    VersaoDependencia(vReceita, AIDE, Result);
    if Result <> '' then
      Exit;
  end;
end;

function TCompatibilidade.MotivoSemIDE(APacote: TPacote; AIDE: TIDEInstance): string;
var
  vInt: integer;
  vRegra: TRegraPacote;
begin
  Result := '';
  if (FManifesto = nil) or (AIDE.Tipo <> tiLazarus) then
    Exit;
  for vInt := 0 to Pred(FManifesto.TotalSemIDE) do
  begin
    vRegra := FManifesto.SemIDE[vInt];
    if SameText(vRegra.Pacote, APacote.Nome) and
       vRegra.ValeParaRAL(FManifesto.VersaoRAL) and
       vRegra.Condicao.Relevante(AIDE) and vRegra.Condicao.Satisfaz(AIDE, False) then
      Exit(vRegra.Motivo);
  end;
end;

function TCompatibilidade.Motivo(APacote: TPacote; AIDE: TIDEInstance): string;
var
  vInt: integer;
  vRegra: TRegraPacote;
  vFaixa: string;
  vDaIDE: TPacote;
begin
  Result := '';
  // F15: a versao inteira do RAL nao vai para esta IDE
  Result := MotivoVersao(AIDE);
  if Result <> '' then
    Exit(Format(cmMotivoVersaoBloqueada, [Result]));
  // F22: o que vale para esta IDE e o pacote da pasta dela, que pode nao
  // existir ali (o XSocketRAL antes do Delphi 11) ou exigir outra coisa
  if (APacote.Tipo = tpDelphi) and (AIDE.Tipo = tiDelphi) and (FCatalogo <> nil) and
     FCatalogo.PorVersao then
  begin
    vDaIDE := FCatalogo.ParaIDE(AIDE).Buscar(tpDelphi, APacote.Nome);
    if vDaIDE = nil then
      Exit(Format(cmMotivoSemPacoteNaVersao,
                  [AIDE.Nome, FCatalogo.PastaDelphi + '/' + PastaPacotesDaIDE(AIDE)]));
    APacote := vDaIDE;
  end;
  if FManifesto <> nil then
    for vInt := 0 to Pred(FManifesto.TotalRegras) do
    begin
      vRegra := FManifesto.Regras[vInt];
      if not SameText(vRegra.Pacote, APacote.Nome) or
         not vRegra.ValeParaRAL(FManifesto.VersaoRAL) then
        Continue;
      if vRegra.Bloqueio then
      begin
        // sabido quebrado nesta faixa
        if vRegra.Condicao.Relevante(AIDE) and vRegra.Condicao.Satisfaz(AIDE, False) then
          Exit(vRegra.Motivo);
        Continue;
      end;
      if vRegra.Condicao.Satisfaz(AIDE, True) then
        Continue;
      vFaixa := vRegra.Condicao.Descrever(AIDE);
      Result := Format(cmMotivoExige, [vFaixa]);
      if vRegra.Motivo <> '' then
        Result := Result + ' (' + vRegra.Motivo + ')';
      Exit;
    end;

  if (APacote.Tipo = tpDelphi) and (AIDE.Tipo = tiDelphi) then
    Result := MotivoDelphi(APacote, AIDE);
  if Result = '' then
    Result := MotivoDependencias(APacote, AIDE);
end;

procedure TCompatibilidade.Filtrar(ALista: TList; AIDE: TIDEInstance; AFora: TStrings);
var
  vInt, vDep: integer;
  vPacote: TPacote;
  vMotivo: string;
begin
  // a lista esta em ordem de dependencia: quem depende de algo que saiu vem
  // depois, e uma passada basta
  for vInt := 0 to Pred(ALista.Count) do
  begin
    vPacote := TPacote(ALista[vInt]);
    vMotivo := '';
    for vDep := 0 to Pred(vPacote.Internos.Count) do
      if AFora.IndexOfName(vPacote.Internos[vDep]) >= 0 then
      begin
        vMotivo := Format(cmMotivoDepende, [vPacote.Internos[vDep]]);
        Break;
      end;
    if vMotivo = '' then
      vMotivo := Motivo(vPacote, AIDE);
    if vMotivo <> '' then
      AFora.Values[vPacote.Nome] := vMotivo;
  end;
  for vInt := Pred(ALista.Count) downto 0 do
    if AFora.IndexOfName(TPacote(ALista[vInt]).Nome) >= 0 then
      ALista.Delete(vInt);
end;

function TCompatibilidade.VersaoDependencia(AReceita: TReceita; AIDE: TIDEInstance;
  out AMotivo: string): string;
var
  vRegra: TRegraVersao;
begin
  AMotivo := '';
  Result := AReceita.Versao;
  vRegra := RegraDependencia(AReceita, AIDE);
  if vRegra = nil then
    Exit;
  if vRegra.Incompativel <> '' then
  begin
    AMotivo := AReceita.Nome + ': ' + vRegra.Incompativel;
    Exit('');
  end;
  // outro repositorio para esta faixa: 'dono/repo:ref'
  Result := VersaoComFonte(vRegra.Github, vRegra.Versao);
end;

function TCompatibilidade.RevisaoDependencia(AReceita: TReceita; AIDE: TIDEInstance;
  out AArquivo: string): string;
var
  vRegra: TRegraVersao;
begin
  Result := '';
  AArquivo := '';
  vRegra := RegraDependencia(AReceita, AIDE);
  if (vRegra <> nil) and (vRegra.Incompativel = '') then
  begin
    Result := vRegra.Revisao;
    AArquivo := vRegra.RevisaoArquivo;
  end;
end;

function TCompatibilidade.RegraDependencia(AReceita: TReceita;
  AIDE: TIDEInstance): TRegraVersao;
var
  vRegras: TList;
  vInt: integer;
  vRegra: TRegraVersao;
begin
  Result := nil;
  vRegras := TList.Create;
  try
    // primeiro o que esta versao do RAL exige, depois o que a dependencia diz
    // de si mesma
    if FManifesto <> nil then
      FManifesto.RegrasDependencia(AReceita.Nome, vRegras);
    for vInt := 0 to Pred(AReceita.Versoes.Count) do
      vRegras.Add(AReceita.Versoes[vInt]);

    for vInt := 0 to Pred(vRegras.Count) do
    begin
      vRegra := TRegraVersao(vRegras[vInt]);
      // FPC de versao desconhecida nao entra em regra nenhuma: fica a padrao
      if vRegra.Condicao.Relevante(AIDE) and vRegra.Condicao.Satisfaz(AIDE, False) then
        Exit(vRegra);
    end;
  finally
    vRegras.Free;
  end;
end;

finalization
  FreeAndNil(GManifestoEmbutido);

end.
