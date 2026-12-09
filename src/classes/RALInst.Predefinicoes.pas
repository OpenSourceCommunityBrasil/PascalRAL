/// Quick feature presets of the features page ("Web", "REST", "DBWare"...):
/// a named set of packages that the page checks in one choice. The table is
/// the RCDATA PREDEFINICOES (manifesto/predefinicoes.json); a predefinicoes.json
/// beside the executable adds presets or replaces the ones with the same id.
/// A preset names only what it is about (engine, plugins, modules); the
/// packages those need are added by the catalog's closure, like for a feature
/// the user checks by hand.
unit RALInst.Predefinicoes;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, contnrs,
  RALInst.Catalogo;

type
  /// The kinds of IDE of a run
  TTiposPacotePre = set of TTipoPacote;

  /// One package of a preset: the same name in both IDE kinds, or one name
  /// for each (the native DAC is SQLdb in Lazarus and FireDAC in Delphi)
  TRecursoPredefinicao = class
  private
    FDelphi: string;
    FLazarus: string;
  public
    /// The name in a kind of IDE; '' when the preset has nothing there
    function NomeDoTipo(ATipo: TTipoPacote): string;
    property Delphi: string read FDelphi;
    property Lazarus: string read FLazarus;
  end;

  /// A preset
  TPredefinicao = class
  private
    FDescricoes: TStringList;
    FId: string;
    FNomes: TStringList;
    FNucleo: TObjectList;
    FRecursos: TObjectList;
    FTodos: boolean;
    function GetRecurso(AIndex: integer): TRecursoPredefinicao;
    function GetNucleo(AIndex: integer): TRecursoPredefinicao;
    function GetTotalNucleo: integer;
    function GetTotalRecursos: integer;
    function Traduzido(ALista: TStringList): string;
  public
    constructor Create;
    destructor Destroy; override;
    /// The description in the language of the screen
    function Descricao: string;
    /// The name in the language of the screen
    function Nome: string;
    property Id: string read FId;
    /// The core every preset checks (PascalRAL and its design package)
    property Nucleo[AIndex: integer]: TRecursoPredefinicao read GetNucleo;
    property Recursos[AIndex: integer]: TRecursoPredefinicao read GetRecurso;
    property TotalNucleo: integer read GetTotalNucleo;
    property TotalRecursos: integer read GetTotalRecursos;
    /// Every feature the IDEs of the run accept (the "select all")
    property Todos: boolean read FTodos;
  end;

  /// The presets of the installer
  TPredefinicoes = class
  private
    FLista: TObjectList;
    function GetCount: integer;
    function GetItem(AIndex: integer): TPredefinicao;
    function LerObjeto(AObjeto: TObject): boolean;
  public
    constructor Create;
    destructor Destroy; override;
    /// The embedded table, then the file beside the executable
    procedure CarregarPadrao;
    /// Adds the presets of a JSON text (same id replaces); False on bad JSON
    function CarregarTexto(const ATexto: string): boolean;
    function Buscar(const AId: string): TPredefinicao;
    /// The preset has something in this catalog besides the core (a preset
    /// whose packages the version does not have is not offered)
    function Aplicavel(APre: TPredefinicao; ACatalogo: TCatalogo;
      ATipos: TTiposPacotePre): boolean;
    /// The package names the preset checks in the catalog, in the kinds of
    /// the run (what the catalog has, with its own spelling); AAusentes gets
    /// the names the preset asks for and the catalog does not have
    procedure Resolver(APre: TPredefinicao; ACatalogo: TCatalogo;
      ATipos: TTiposPacotePre; ANomes, AAusentes: TStrings);
    property Count: integer read GetCount;
    property Items[AIndex: integer]: TPredefinicao read GetItem; default;
  end;

implementation

uses
  {$IFDEF MSWINDOWS} Windows, {$ENDIF}
  fpjson, jsonparser,
  RALInst.Traducao;

const
  RecursoDados = PChar(10);

{ TRecursoPredefinicao }

function TRecursoPredefinicao.NomeDoTipo(ATipo: TTipoPacote): string;
begin
  if ATipo = tpDelphi then
    Result := FDelphi
  else
    Result := FLazarus;
end;

{ TPredefinicao }

constructor TPredefinicao.Create;
begin
  inherited Create;
  FDescricoes := TStringList.Create;
  FNomes := TStringList.Create;
  FNucleo := TObjectList.Create(True);
  FRecursos := TObjectList.Create(True);
end;

destructor TPredefinicao.Destroy;
begin
  FDescricoes.Free;
  FNomes.Free;
  FNucleo.Free;
  FRecursos.Free;
  inherited Destroy;
end;

function TPredefinicao.Traduzido(ALista: TStringList): string;
begin
  Result := ALista.Values[IdiomaAtual];
  if Result = '' then
    Result := ALista.Values['en-US'];
  if Result = '' then
    Result := ALista.Values['pt-BR'];
  if Result = '' then
    Result := FId;
end;

function TPredefinicao.Descricao: string;
begin
  Result := Traduzido(FDescricoes);
end;

function TPredefinicao.Nome: string;
begin
  Result := Traduzido(FNomes);
end;

function TPredefinicao.GetNucleo(AIndex: integer): TRecursoPredefinicao;
begin
  Result := TRecursoPredefinicao(FNucleo[AIndex]);
end;

function TPredefinicao.GetRecurso(AIndex: integer): TRecursoPredefinicao;
begin
  Result := TRecursoPredefinicao(FRecursos[AIndex]);
end;

function TPredefinicao.GetTotalNucleo: integer;
begin
  Result := FNucleo.Count;
end;

function TPredefinicao.GetTotalRecursos: integer;
begin
  Result := FRecursos.Count;
end;

{ TPredefinicoes }

constructor TPredefinicoes.Create;
begin
  inherited Create;
  FLista := TObjectList.Create(True);
end;

destructor TPredefinicoes.Destroy;
begin
  FLista.Free;
  inherited Destroy;
end;

function TPredefinicoes.GetCount: integer;
begin
  Result := FLista.Count;
end;

function TPredefinicoes.GetItem(AIndex: integer): TPredefinicao;
begin
  Result := TPredefinicao(FLista[AIndex]);
end;

function TPredefinicoes.Buscar(const AId: string): TPredefinicao;
var
  vInt: integer;
begin
  Result := nil;
  for vInt := 0 to Pred(FLista.Count) do
    if SameText(Items[vInt].Id, AId) then
      Exit(Items[vInt]);
end;

procedure LerTextos(AObjeto: TJSONObject; const AChave: string; ADestino: TStringList);
var
  vTextos: TJSONObject;
  vInt: integer;
begin
  vTextos := AObjeto.Find(AChave, jtObject) as TJSONObject;
  if vTextos = nil then
    Exit;
  for vInt := 0 to Pred(vTextos.Count) do
    ADestino.Values[vTextos.Names[vInt]] := vTextos.Items[vInt].AsString;
end;

procedure LerRecursos(AMatriz: TJSONArray; ADestino: TObjectList);
var
  vInt: integer;
  vItem: TJSONData;
  vRecurso: TRecursoPredefinicao;
begin
  if AMatriz = nil then
    Exit;
  for vInt := 0 to Pred(AMatriz.Count) do
  begin
    vItem := AMatriz.Items[vInt];
    vRecurso := TRecursoPredefinicao.Create;
    if vItem is TJSONObject then
    begin
      vRecurso.FLazarus := TJSONObject(vItem).Get('lazarus', '');
      vRecurso.FDelphi := TJSONObject(vItem).Get('delphi', '');
    end
    else
    begin
      vRecurso.FLazarus := vItem.AsString;
      vRecurso.FDelphi := vItem.AsString;
    end;
    ADestino.Add(vRecurso);
  end;
end;

function TPredefinicoes.LerObjeto(AObjeto: TObject): boolean;
var
  vObj: TJSONObject;
  vPre: TPredefinicao;
  vAntiga: TPredefinicao;
begin
  Result := False;
  vObj := AObjeto as TJSONObject;
  vPre := TPredefinicao.Create;
  vPre.FId := vObj.Get('id', '');
  if vPre.FId = '' then
  begin
    vPre.Free;
    Exit;
  end;
  vPre.FTodos := vObj.Get('todos', False);
  LerTextos(vObj, 'nome', vPre.FNomes);
  LerTextos(vObj, 'descricao', vPre.FDescricoes);
  LerRecursos(vObj.Find('nucleo', jtArray) as TJSONArray, vPre.FNucleo);
  LerRecursos(vObj.Find('recursos', jtArray) as TJSONArray, vPre.FRecursos);
  vAntiga := Buscar(vPre.FId);
  if vAntiga <> nil then
    FLista.Remove(vAntiga);
  FLista.Add(vPre);
  Result := True;
end;

function TPredefinicoes.CarregarTexto(const ATexto: string): boolean;
var
  vDados: TJSONData;
  vLista: TJSONArray;
  vInt: integer;
begin
  Result := False;
  try
    vDados := GetJSON(ATexto);
  except
    Exit;
  end;
  try
    if not (vDados is TJSONObject) then
      Exit;
    vLista := TJSONObject(vDados).Find('predefinicoes', jtArray) as TJSONArray;
    if vLista = nil then
      Exit;
    for vInt := 0 to Pred(vLista.Count) do
      if vLista.Items[vInt] is TJSONObject then
        LerObjeto(vLista.Items[vInt]);
    Result := True;
  finally
    vDados.Free;
  end;
end;

procedure TPredefinicoes.CarregarPadrao;
var
  vStream: TResourceStream;
  vTexto: TStringList;
  vArquivo: string;
begin
  vTexto := TStringList.Create;
  try
    if FindResource(HINSTANCE, 'PREDEFINICOES', RecursoDados) <> 0 then
    begin
      vStream := TResourceStream.Create(HINSTANCE, 'PREDEFINICOES', RecursoDados);
      try
        vTexto.LoadFromStream(vStream);
        CarregarTexto(vTexto.Text);
      finally
        vStream.Free;
      end;
    end;
    vArquivo := ExtractFilePath(ParamStr(0)) + 'predefinicoes.json';
    if FileExists(vArquivo) then
    begin
      vTexto.LoadFromFile(vArquivo);
      CarregarTexto(vTexto.Text);
    end;
  finally
    vTexto.Free;
  end;
end;

procedure TPredefinicoes.Resolver(APre: TPredefinicao; ACatalogo: TCatalogo;
  ATipos: TTiposPacotePre; ANomes, AAusentes: TStrings);

  procedure Um(ARecurso: TRecursoPredefinicao);
  var
    vTipo: TTipoPacote;
    vNome, vPrimeiro: string;
    vPacote: TPacote;
    vAchou: boolean;
  begin
    vAchou := False;
    vPrimeiro := '';
    for vTipo in ATipos do
    begin
      vNome := ARecurso.NomeDoTipo(vTipo);
      if vNome = '' then
        Continue;
      if vPrimeiro = '' then
        vPrimeiro := vNome;
      vPacote := ACatalogo.Buscar(vTipo, vNome);
      if vPacote <> nil then
      begin
        vAchou := True;
        if ANomes.IndexOf(vPacote.Nome) < 0 then
          ANomes.Add(vPacote.Nome);
      end;
    end;
    // sem nome em nenhum tipo da rodada: o recurso nao existe nessa IDE
    // (o DAC do Delphi numa rodada so de Lazarus), nao e falta
    if (not vAchou) and (vPrimeiro <> '') and Assigned(AAusentes) and
       (AAusentes.IndexOf(vPrimeiro) < 0) then
      AAusentes.Add(vPrimeiro);
  end;

var
  vInt: integer;
begin
  for vInt := 0 to Pred(APre.TotalNucleo) do
    Um(APre.Nucleo[vInt]);
  for vInt := 0 to Pred(APre.TotalRecursos) do
    Um(APre.Recursos[vInt]);
end;

function TPredefinicoes.Aplicavel(APre: TPredefinicao; ACatalogo: TCatalogo;
  ATipos: TTiposPacotePre): boolean;
var
  vInt: integer;
  vRecurso: TRecursoPredefinicao;
  vTp: TTipoPacote;
begin
  if APre.Todos then
    Exit(ACatalogo.Count > 0);
  Result := False;
  // so o nucleo ("Minimo"): vale quando o catalogo tem o nucleo
  if APre.TotalRecursos = 0 then
    Exit(ACatalogo.Count > 0);
  for vInt := 0 to Pred(APre.TotalRecursos) do
  begin
    vRecurso := APre.Recursos[vInt];
    for vTp in ATipos do
      if (vRecurso.NomeDoTipo(vTp) <> '') and
         (ACatalogo.Buscar(vTp, vRecurso.NomeDoTipo(vTp)) <> nil) then
        Exit(True);
  end;
end;

end.
