/// Modules of the migrator (PLANO_MIGRADOR_MODULAR.md): each module knows one
/// source framework (REST DataWare, Horse, DMVC...), detects it in a project
/// and carries its own rules. The modules are compiled in and register
/// themselves at start-up, as the rule actions do. This unit holds the
/// contract, the registry and the answer of a detection.
unit RALMig.Modulos;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils,
  RALMig.Tipos;

type
  /// One clue that a file belongs to a framework (and to which generation)
  TEvidenciaFramework = class
  public
    /// Id of the generation the clue points to ('rdw-1.4', 'rdw-2.1'...); ''
    /// when it fits every generation of the framework
    Versao: string;
    /// Project file, relative
    Arquivo: string;
    /// 'unit', 'classe' or 'pacote'
    Tipo: string;
    Nome: string;
    /// From DCC_UsePackage: the IDE lists there every package it has installed,
    /// used by the project or not
    DaIDE: boolean;
  end;

  { TDeteccaoFramework }

  /// What a module found in a project
  TDeteccaoFramework = class
  private
    FEvidencias: TList;
    function GetCount: integer;
    function GetItem(AIndex: integer): TEvidenciaFramework;
  public
    ModuloId: string;
    /// The generation with the most clues ('' when only generic clues)
    Versao: string;
    /// More than one generation found in the project (reported per file)
    Misto: boolean;
    constructor Create;
    destructor Destroy; override;
    function Adicionar(const AVersao, AArquivo, ATipo, ANome: string): TEvidenciaFramework;
    /// Drops the clues of DCC_UsePackage when nothing else in the project is of
    /// the framework, or when something else already tells the generation
    procedure DescartarDaIDE;
    /// Number of clues of a generation
    function Contar(const AVersao: string): integer;
    /// Generations found, most clues first (not owned by the caller's list)
    procedure Versoes(ADest: TStrings);
    /// One line per clue, 'file: kind name -> generation'
    procedure Linhas(ADest: TStrings);
    property Count: integer read GetCount;
    property Itens[AIndex: integer]: TEvidenciaFramework read GetItem; default;
  end;

  { TModuloMigracao }

  /// A source framework the migrator knows
  TModuloMigracao = class
  public
    /// Short id, lower case ('rdw')
    function Id: string; virtual; abstract;
    /// Name for the user ('REST DataWare')
    function Nome: string; virtual; abstract;
    /// Generations the module understands ('rdw-1.4', 'rdw-2.1'...)
    procedure ListarVersoes(ADest: TStrings); virtual; abstract;
    /// Looks for the framework in the project files. The answer has no clue
    /// (Count = 0) when the framework is not there; the caller frees it.
    function Detectar(AConjunto: TConjuntoArquivos): TDeteccaoFramework; virtual; abstract;
  end;

/// Registers a module (the registry owns it); the same id twice is ignored
procedure RegistrarModulo(AModulo: TModuloMigracao);
function QuantidadeModulos: integer;
function ModuloPorIndice(AIndex: integer): TModuloMigracao;
/// By id, nil when there is none
function BuscarModulo(const AId: string): TModuloMigracao;
/// Runs every module over the project; the answers with clues are added to
/// ADest (objects, the caller frees them)
procedure DetectarFrameworks(AConjunto: TConjuntoArquivos; ADest: TList);

implementation

var
  GModulos: TList = nil;

procedure RegistrarModulo(AModulo: TModuloMigracao);
begin
  if GModulos = nil then
    GModulos := TList.Create;
  if BuscarModulo(AModulo.Id) <> nil then
  begin
    AModulo.Free;
    Exit;
  end;
  GModulos.Add(AModulo);
end;

function QuantidadeModulos: integer;
begin
  if GModulos = nil then
    Result := 0
  else
    Result := GModulos.Count;
end;

function ModuloPorIndice(AIndex: integer): TModuloMigracao;
begin
  Result := TModuloMigracao(GModulos[AIndex]);
end;

function BuscarModulo(const AId: string): TModuloMigracao;
var
  vInt: integer;
begin
  Result := nil;
  for vInt := 0 to QuantidadeModulos - 1 do
    if SameText(ModuloPorIndice(vInt).Id, AId) then
      Exit(ModuloPorIndice(vInt));
end;

procedure DetectarFrameworks(AConjunto: TConjuntoArquivos; ADest: TList);
var
  vInt: integer;
  vDet: TDeteccaoFramework;
begin
  for vInt := 0 to QuantidadeModulos - 1 do
  begin
    vDet := ModuloPorIndice(vInt).Detectar(AConjunto);
    if (vDet <> nil) and (vDet.Count > 0) then
      ADest.Add(vDet)
    else
      vDet.Free;
  end;
end;

{ TDeteccaoFramework }

constructor TDeteccaoFramework.Create;
begin
  inherited Create;
  FEvidencias := TList.Create;
end;

destructor TDeteccaoFramework.Destroy;
var
  vInt: integer;
begin
  for vInt := 0 to FEvidencias.Count - 1 do
    TObject(FEvidencias[vInt]).Free;
  FEvidencias.Free;
  inherited Destroy;
end;

function TDeteccaoFramework.GetCount: integer;
begin
  Result := FEvidencias.Count;
end;

function TDeteccaoFramework.GetItem(AIndex: integer): TEvidenciaFramework;
begin
  Result := TEvidenciaFramework(FEvidencias[AIndex]);
end;

function TDeteccaoFramework.Adicionar(const AVersao, AArquivo, ATipo,
  ANome: string): TEvidenciaFramework;
begin
  Result := TEvidenciaFramework.Create;
  Result.Versao := AVersao;
  Result.Arquivo := AArquivo;
  Result.Tipo := ATipo;
  Result.Nome := ANome;
  FEvidencias.Add(Result);
end;

procedure TDeteccaoFramework.DescartarDaIDE;
var
  vInt: integer;
  vOutra, vComVersao: boolean;
begin
  vOutra := False;
  vComVersao := False;
  for vInt := 0 to Count - 1 do
    if not Itens[vInt].DaIDE then
    begin
      vOutra := True;
      vComVersao := vComVersao or (Itens[vInt].Versao <> '');
    end;
  if vOutra and not vComVersao then
    Exit;
  for vInt := Count - 1 downto 0 do
    if Itens[vInt].DaIDE then
    begin
      Itens[vInt].Free;
      FEvidencias.Delete(vInt);
    end;
end;

function TDeteccaoFramework.Contar(const AVersao: string): integer;
var
  vInt: integer;
begin
  Result := 0;
  for vInt := 0 to Count - 1 do
    if SameText(Itens[vInt].Versao, AVersao) then
      Inc(Result);
end;

procedure TDeteccaoFramework.Versoes(ADest: TStrings);
var
  vInt, vOut: integer;
  vNum: array of integer;
  vNomes: TStringList;
  vTmp: integer;
  vTrocou: boolean;
  vNome: string;
begin
  vNomes := TStringList.Create;
  try
    for vInt := 0 to Count - 1 do
      if (Itens[vInt].Versao <> '') and (vNomes.IndexOf(Itens[vInt].Versao) < 0) then
        vNomes.Add(Itens[vInt].Versao);
    SetLength(vNum, vNomes.Count);
    for vInt := 0 to vNomes.Count - 1 do
      vNum[vInt] := Contar(vNomes[vInt]);
    // by number of clues, biggest first (a handful of items)
    repeat
      vTrocou := False;
      for vOut := 0 to vNomes.Count - 2 do
        if vNum[vOut] < vNum[vOut + 1] then
        begin
          vNome := vNomes[vOut];
          vNomes[vOut] := vNomes[vOut + 1];
          vNomes[vOut + 1] := vNome;
          vTmp := vNum[vOut];
          vNum[vOut] := vNum[vOut + 1];
          vNum[vOut + 1] := vTmp;
          vTrocou := True;
        end;
    until not vTrocou;
    for vInt := 0 to vNomes.Count - 1 do
      ADest.Add(vNomes[vInt]);
  finally
    vNomes.Free;
  end;
end;

procedure TDeteccaoFramework.Linhas(ADest: TStrings);
var
  vInt: integer;
  vVer: string;
begin
  for vInt := 0 to Count - 1 do
  begin
    vVer := Itens[vInt].Versao;
    if vVer = '' then
      vVer := ModuloId;
    ADest.Add(Itens[vInt].Arquivo + ': ' + Itens[vInt].Tipo + ' ' +
              Itens[vInt].Nome + ' -> ' + vVer);
  end;
end;

procedure LiberarModulos;
var
  vInt: integer;
begin
  if GModulos = nil then
    Exit;
  for vInt := 0 to GModulos.Count - 1 do
    TObject(GModulos[vInt]).Free;
  FreeAndNil(GModulos);
end;

finalization
  LiberarModulos;
end.
