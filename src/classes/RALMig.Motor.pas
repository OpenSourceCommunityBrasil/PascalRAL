/// The migration engine (stage M2): finds the files of a folder, builds the
/// chain of steps from one RAL version to another, applies every rule in memory
/// through the registered actions, and writes the result (with the safety copy
/// when asked). Nothing reaches the disk before Gravar. Running Simular over a
/// folder that was already migrated changes nothing.
unit RALMig.Motor;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils,
  RALMig.API, RALMig.Regras, RALMig.Tipos, RALMig.Projeto, RALMig.Deteccao,
  RALMig.Formulario, RALMig.Modulos, RALMig.Modulo.RDW;

const
  /// Exit codes of the command line (M7)
  SAIDA_OK = 0;
  SAIDA_MANUAL = 1;
  SAIDA_ERRO = 2;
  SAIDA_RECUSADO = 3;

type
  /// Progress of Simular: AAtual of ATotal units done, and what is being done
  TProgressoMigracao = procedure(AAtual, ATotal: integer; const ATexto: string) of object;

  { TMotorMigracao }

  TMotorMigracao = class
  private
    FApis: TStringList;
    FConfianca: TConfianca;
    FConjunto: TConjuntoArquivos;
    FConverterBinarios: boolean;
    FDe: string;
    FOrigem: string;
    FErroGravacao: string;
    FExtras: TStringList;
    FIdioma: string;
    FLocalizador: TLocalizadorArquivos;
    FPara: string;
    FPasta: string;
    FPastaApi: string;
    FOnProgresso: TProgressoMigracao;
    FPastaDestino: string;
    FPastaRegras: string;
    FProgressoAtual: integer;
    FProgressoTotal: integer;
    FRaizRAL: string;
    FRecusado: boolean;
    FRegras: TConjuntoRegras;
    FRegrasCarregadas: boolean;
    FSemPassos: boolean;
    /// the last CarregarRegras worked (a refused ralmigracao.json stops Simular)
    FRegrasOk: boolean;
    FForcarDe: boolean;
    FResultado: TResultadoMigracao;
    FZipCopia: string;
    function GetRegras: TConjuntoRegras;
    function ApiDaVersao(const AVersao: string): TApi;
    function IdiomaEfetivo: string;
    procedure AplicarPasso(APasso: TPassoMigracao; AAcoes: TStringList);
    procedure AplicarRegra(ARegra: TRegraMigracao; APasso: TPassoMigracao;
      AAcoes: TStringList);
    procedure AdicionarComportamentos(APasso: TPassoMigracao);
    procedure AdicionarIgnorados;
    /// Another run over a project that already has the units of src/modelos
    procedure MarcarUnitsDeApoio;
    procedure PularPassosJaFeitos(ACadeia: TListaPassos);
    { A project on a framework may use RAL too (RESTDW2RAL always does) and be on RAL 1.x: the
      steps up to the target go before the framework's. True when there were any }
    function PassosDoRAL(ACadeia: TListaPassos): boolean;
    procedure Progredir(const ATexto: string);
    procedure Reiniciar;
    function ListaParaCopia(out AForaDaPasta: string): TStringList;
    function GravarArquivos(ALista: TList): boolean;
    function GravarEmCopia(ALista: TList): boolean;
    procedure CopiarRelatoriosExistentes(ALista: TStrings);
  public
    constructor Create;
    destructor Destroy; override;
    /// Loads the embedded rules; without the resources, the files of
    /// PastaRegras or of src/regras above the executable. Plus the
    /// ralmigracao.json of RaizRAL when it is set. True when all loaded
    function CarregarRegras: boolean;
    /// Applies the chain De -> Para in memory. The result belongs to the
    /// engine and is replaced by the next call
    function Simular: TResultadoMigracao;
    /// Writes the changed and new files; with ACopia, the safety copy first
    /// (ZipCopia) and RegistrarDepois after. False with ErroGravacao
    function Gravar(ACopia: boolean): boolean;
    /// Exit code of the last Simular: 3 refused, 2 error, 1 manual items, 0
    function CodigoSaida: integer;
    /// Detects the version of the folder (see RALMig.Deteccao)
    function Detectar(out AEvidencias: TStrings): string;
    /// Looks for a framework other than RAL (the modules): when one is found
    /// sets Origem and De, adds the clues to AEvidencias and returns True
    function DetectarFramework(AEvidencias: TStrings): boolean;
    /// Projects and units outside the folder (to ask the user); they only
    /// enter the set through Incluir
    function ProjetosFora: TStrings;
    function UnitsFora: TStrings;
    procedure Incluir(const ACaminho: string);

    /// Folder (or project file) being migrated
    property Pasta: string read FPasta write FPasta;
    property De: string read FDe write FDe;
    /// Whose steps run: 'RAL' (the default) or a framework module's origin ('RDW')
    property Origem: string read FOrigem write FOrigem;
    property Para: string read FPara write FPara;
    /// Applies every step from De even when the detection proves (high
    /// confidence) that the project is already newer; by default those steps
    /// are skipped, so running again changes nothing
    property ForcarDe: boolean read FForcarDe write FForcarDe;
    /// 'pt-BR', 'en-US', 'es-ES'; empty = the system's
    property Idioma: string read FIdioma write FIdioma;
    /// D-M6: convert binary forms to text instead of leaving them out
    property ConverterBinarios: boolean read FConverterBinarios write FConverterBinarios;
    /// Root of the target RAL (reads its ralmigracao.json); optional
    property RaizRAL: string read FRaizRAL write FRaizRAL;
    /// Folder of the rule files when they are not embedded (tests)
    property PastaRegras: string read FPastaRegras write FPastaRegras;
    /// Folder of the api-*.json when they are not embedded (tests)
    property PastaApi: string read FPastaApi write FPastaApi;
    property Regras: TConjuntoRegras read GetRegras;
    property Conjunto: TConjuntoArquivos read FConjunto;
    /// Folder of the modified copy of the project (empty = write over the
    /// project): Gravar then leaves the project alone, copies it here and
    /// writes the changed files only here
    property PastaDestino: string read FPastaDestino write FPastaDestino;
    /// Called while Simular works (the window keeps itself alive and shows a
    /// progress bar there); the units are the files search, one per rule and a
    /// last one the caller fills in with ProgressoTotal
    property OnProgresso: TProgressoMigracao read FOnProgresso write FOnProgresso;
    /// Units of the last Simular (0 before it knows the chain)
    property ProgressoTotal: integer read FProgressoTotal;
    /// Confidence of the last Detectar
    property Confianca: TConfianca read FConfianca;
    property Resultado: TResultadoMigracao read FResultado;
    /// Last Simular found no step to apply (source already equals target, or
    /// every step already done): there is no report to write. When steps do apply,
    /// Resultado.De is the version they really start from
    property SemPassos: boolean read FSemPassos;
    /// Last Simular was refused because the target is older (D-M8)
    property Recusado: boolean read FRecusado;
    property ZipCopia: string read FZipCopia;
    property ErroGravacao: string read FErroGravacao;
  end;

implementation

uses
  RALInst.Traducao, RALMig.Copia, RALMig.Inventario, RALMig.Modelos, RALMig.Relatorio,
  // as acoes se registram no initialization: o motor traz todas
  RALMig.Acoes.Projeto, RALMig.Acoes.Formulario, RALMig.Acoes.Codigo,
  RALMig.Acoes.Servidor, RALMig.Acoes.Apoio, RALMig.Acoes.Banco;

resourcestring
  cmMotorProgBuscando = 'Procurando os arquivos do projeto...';
  cmMotorProgPasso = 'Analisando o código (passo %s, regra %d de %d)...';
  emMotorSemClasse = 'Regra %s: a ação %s não tem implementação nesta versão do migrador.';
  emMotorFalhaRegra = 'Regra %s: %s';
  emMotorRegras = 'Regras inválidas ou ausentes: %s';
  cmMotorRALAntigo = 'O projeto também usa o RAL %s: os passos do RAL até a %s foram aplicados antes.';
  cmMotorRALAntigoFazer = 'Confira também o que mudou de comportamento entre essas versões do RAL.';
  cmMotorJaEm = 'O projeto já está no RAL %s (detectado com segurança): os passos ' +
    'a partir da %s que ele já tinha foram pulados.';
  cmMotorJaEmFazer = 'Nada a fazer. Se o projeto ainda não está nessa versão, rode ' +
    'de novo com --forcar-de (na janela: "aplicar desde a versão escolhida").';
  emMotorSemPasta = 'Informe a pasta (ou o projeto) a migrar.';
  emMotorForaDaPasta = 'Arquivo fora da pasta do projeto, sem cópia de segurança possível: %s';
  emMotorGravar = 'Não foi possível gravar %s: %s';
  emMotorDestinoExiste = 'A pasta da cópia já existe e não está vazia: %s';
  emMotorDestinoDentro = 'A pasta da cópia não pode ficar dentro da pasta do projeto: %s';
  emMotorCopiar = 'Não foi possível copiar o projeto para %s: %s';
  wmMotorIgnorado = 'O arquivo %s não foi migrado: %s';
  cmMotorIgnoradoFazer = 'Converta o formulário para texto e rode o migrador de novo.';
  cmMotorIgnoradoCorrigir = 'Abra %s na IDE ou num editor, corrija o que o motivo aponta (linha %d) e rode o migrador de novo.';

{ TMotorMigracao }

constructor TMotorMigracao.Create;
begin
  inherited Create;
  FOrigem := OrigemRAL;
  FApis := TStringList.Create;
  FApis.OwnsObjects := True;
  FApis.CaseSensitive := False;
  FExtras := TStringList.Create;
  FResultado := TResultadoMigracao.Create;
end;

destructor TMotorMigracao.Destroy;
begin
  FResultado.Free;
  FLocalizador.Free;
  FRegras.Free;
  FApis.Free;
  FExtras.Free;
  inherited Destroy;
end;

procedure TMotorMigracao.Reiniciar;
begin
  FreeAndNil(FResultado);
  FResultado := TResultadoMigracao.Create;
  FreeAndNil(FLocalizador);
  FConjunto := nil;
  FRecusado := False;
  FSemPassos := False;
  FZipCopia := '';
  FErroGravacao := '';
  FProgressoAtual := 0;
  FProgressoTotal := 0;
end;

function TMotorMigracao.IdiomaEfetivo: string;
begin
  Result := NormalizarIdioma(FIdioma);
  if Result = '' then
    Result := IdiomaDoSistema;
end;

function TMotorMigracao.CarregarRegras: boolean;
var
  vPasta: string;
begin
  FreeAndNil(FRegras);
  FRegras := TConjuntoRegras.Create;
  Result := FRegras.CarregarEmbutidas;
  if not Result then
  begin
    FreeAndNil(FRegras);
    FRegras := TConjuntoRegras.Create;
    vPasta := FPastaRegras;
    if vPasta = '' then
    begin
      vPasta := AcharPastaMigrador;
      if vPasta <> '' then
        vPasta := vPasta + PathDelim + 'regras';
    end;
    Result := (vPasta <> '') and FRegras.CarregarDePasta(vPasta, True);
  end;
  if Result and (FRaizRAL <> '') then
    Result := FRegras.AplicarSobreposicaoDaRaiz(FRaizRAL);
  FRegrasCarregadas := True;
  FRegrasOk := Result;
end;

function TMotorMigracao.GetRegras: TConjuntoRegras;
begin
  if not FRegrasCarregadas then
    CarregarRegras;
  Result := FRegras;
end;

function TMotorMigracao.ApiDaVersao(const AVersao: string): TApi;
var
  vInd: integer;
begin
  vInd := FApis.IndexOf(AVersao);
  if vInd >= 0 then
    Exit(TApi(FApis.Objects[vInd]));
  Result := CarregarApiDaVersao(AVersao, FPastaApi);
  FApis.AddObject(AVersao, Result);
end;

procedure TMotorMigracao.AdicionarComportamentos(APasso: TPassoMigracao);
var
  vInt: integer;
  vComp: TComportamentoMigracao;
  vIdioma: string;
begin
  vIdioma := IdiomaEfetivo;
  for vInt := 0 to APasso.CompCount - 1 do
  begin
    vComp := APasso.Comportamento[vInt];
    FResultado.AdicionarComportamento(vComp.Id, APasso.Rotulo,
      vComp.Texto('descricao', vIdioma), vComp.Texto('fazer', vIdioma), vComp.Wiki,
      vComp.Topico);
  end;
end;

procedure TMotorMigracao.AplicarRegra(ARegra: TRegraMigracao; APasso: TPassoMigracao;
  AAcoes: TStringList);
var
  vClasse: TClasseAcaoMigracao;
  vInd: integer;
  vAcao: TAcaoMigracao;
  vCtx: TContextoMigracao;
begin
  vClasse := ClasseDaAcao(ARegra.Acao);
  if vClasse = nil then
  begin
    FResultado.Erros.Add(Format(emMotorSemClasse, [ARegra.Id, ARegra.NomeAcao]));
    Exit;
  end;
  vInd := AAcoes.IndexOf(ARegra.NomeAcao);
  if vInd < 0 then
    vInd := AAcoes.AddObject(ARegra.NomeAcao, vClasse.Create);
  vAcao := TAcaoMigracao(AAcoes.Objects[vInd]);
  vCtx := TContextoMigracao.Create;
  try
    vCtx.Conjunto := FConjunto;
    vCtx.Resultado := FResultado;
    vCtx.Passo := APasso;
    vCtx.ApiDe := ApiDaVersao(APasso.De);
    vCtx.ApiPara := ApiDaVersao(APasso.Para);
    vCtx.Idioma := IdiomaEfetivo;
    vCtx.ConverterBinarios := FConverterBinarios;
    try
      vAcao.Aplicar(ARegra, vCtx);
    except
      on E: Exception do
        FResultado.Erros.Add(Format(emMotorFalhaRegra, [ARegra.Id, E.Message]));
    end;
  finally
    vCtx.Free;
  end;
  FConjunto.Consolidar;
end;

procedure TMotorMigracao.Progredir(const ATexto: string);
begin
  if Assigned(FOnProgresso) then
    FOnProgresso(FProgressoAtual, FProgressoTotal, ATexto);
end;

procedure TMotorMigracao.AplicarPasso(APasso: TPassoMigracao; AAcoes: TStringList);
var
  vInt: integer;
begin
  for vInt := 0 to APasso.RegraCount - 1 do
  begin
    Progredir(Format(cmMotorProgPasso, [APasso.Rotulo, vInt + 1, APasso.RegraCount]));
    AplicarRegra(APasso.Regras[vInt], APasso, AAcoes);
    Inc(FProgressoAtual);
  end;
  AdicionarComportamentos(APasso);
end;

/// Line where a text form stops being readable (0 when it is another problem,
/// like a binary form, which has no line)
function LinhaDoFormularioInvalido(AArq: TArquivoMigrado): integer;
begin
  Result := 0;
  if AArq.Tipo <> taForm then
    Exit;
  try
    TFormulario.Create(AArq.Texto).Free;
  except
    on E: EFormularioInvalido do
      Result := E.Linha;
    on E: Exception do
      Result := 0;
  end;
end;

procedure TMotorMigracao.MarcarUnitsDeApoio;
var
  vInt: integer;
  vNome: string;
begin
  for vInt := 0 to FConjunto.Count - 1 do
  begin
    vNome := ChangeFileExt(ExtractFileName(FConjunto[vInt].Caminho), '');
    if (FConjunto[vInt].Tipo = taPas) and (ModeloDeUnit(vNome) <> '') and
       (Pos('written by the PascalRAL migrator', FConjunto[vInt].Texto.Bytes) > 0) then
      FConjunto[vInt].Apoio := True;
  end;
end;

procedure TMotorMigracao.AdicionarIgnorados;
var
  vInt, vLinha: integer;
  vFazer: string;
begin
  for vInt := 0 to FConjunto.Count - 1 do
    if FConjunto[vInt].Ignorado then
    begin
      vLinha := LinhaDoFormularioInvalido(FConjunto[vInt]);
      vFazer := cmMotorIgnoradoFazer;
      if vLinha > 0 then
        vFazer := Format(cmMotorIgnoradoCorrigir, [FConjunto[vInt].Relativo, vLinha]);
      FResultado.AdicionarManual('ignorado', FConjunto[vInt].Relativo, vLinha,
        Format(wmMotorIgnorado, [FConjunto[vInt].Relativo, FConjunto[vInt].Motivo]),
        vFazer, '', '');
    end;
end;

procedure TMotorMigracao.PularPassosJaFeitos(ACadeia: TListaPassos);
var
  vEvid: TStrings;
  vConf: TConfianca;
  vVersao: string;
  vInt: integer;
begin
  // idempotencia: rodar de novo com o mesmo --de sobre um projeto ja migrado
  // nao pode reaplicar os passos antigos (a regra de CORS da 1.2 escreveria
  // de novo o que o passo da 2.0 levou para o plugin). So a confianca alta
  // pula: pular por engano um passo de um projeto 1.x seria pior
  if FForcarDe or not SameText(FOrigem, OrigemRAL) then
    Exit;
  vVersao := DetectarVersaoEx(FConjunto, vEvid, vConf);
  try
    if (vConf <> cfAlta) or (vVersao = '') or
       (CompararVersoes(NormalizarVersao(vVersao), NormalizarVersao(FDe)) <= 0) then
      Exit;
    vInt := 0;
    while vInt < ACadeia.Count do
      if CompararVersoes(ACadeia[vInt].Para, NormalizarVersao(vVersao)) <= 0 then
        ACadeia.Remover(vInt)
      else
        Inc(vInt);
    FResultado.AdicionarComportamento('deteccao', '',
      Format(cmMotorJaEm, [NormalizarVersao(vVersao), NormalizarVersao(FDe)]),
      cmMotorJaEmFazer, '');
  finally
    vEvid.Free;
  end;
end;

function TMotorMigracao.PassosDoRAL(ACadeia: TListaPassos): boolean;
var
  vEvid: TStrings;
  vConf: TConfianca;
  vVersao, vMsg: string;
  vErro: TCadeiaErro;
  vPassos: TListaPassos;
  vInt: integer;
begin
  Result := False;
  if SameText(FOrigem, OrigemRAL) then
    Exit;
  vVersao := NormalizarVersao(DetectarVersaoEx(FConjunto, vEvid, vConf));
  vEvid.Free;
  if GetEnvironmentVariable('RALMIG_DEBUG') <> '' then
    Writeln(ErrOutput, 'RAL-DO-PROJETO ', vVersao, ' ', Ord(vConf));
  if (vVersao = '') or (vConf = cfNenhuma) or (CompararVersoes(vVersao, NormalizarVersao(FPara)) >= 0) then
    Exit;
  vPassos := FRegras.Cadeia(OrigemRAL, vVersao, FPara, vErro, vMsg);
  try
    if (vErro <> ceNenhum) or (vPassos.Count = 0) then
      Exit;
    for vInt := 0 to vPassos.Count - 1 do
      ACadeia.Inserir(vInt, vPassos[vInt]);
  finally
    vPassos.Free;
  end;
  FResultado.AdicionarComportamento('deteccao', '', Format(cmMotorRALAntigo, [vVersao, NormalizarVersao(FPara)]),
    cmMotorRALAntigoFazer, '');
  Result := True;
end;

function TMotorMigracao.Simular: TResultadoMigracao;
var
  vCadeia: TListaPassos;
  vComRAL: boolean;
  vErro: TCadeiaErro;
  vMsg: string;
  vAcoes: TStringList;
  vInt: integer;
begin
  Reiniciar;
  Result := FResultado;
  FResultado.Origem := FOrigem;
  FResultado.De := NormalizarVersao(FDe);
  FResultado.Para := NormalizarVersao(FPara);
  FResultado.Idioma := IdiomaEfetivo;
  if FPasta = '' then
  begin
    FResultado.Erros.Add(emMotorSemPasta);
    Exit;
  end;
  if not FRegrasCarregadas then
    CarregarRegras;
  // regra recusada (arquivo embutido ou ralmigracao.json do RAL de destino):
  // migrar com parte das regras seria pior do que nao migrar
  if not FRegrasOk then
  begin
    FResultado.Erros.Add(Format(emMotorRegras, [FRegras.Erros.Text]));
    Exit;
  end;
  if FRegras.PassoCount = 0 then
    Exit;
  vCadeia := FRegras.Cadeia(FOrigem, FDe, FPara, vErro, vMsg);
  try
    if vErro <> ceNenhum then
    begin
      FRecusado := vErro = ceRetrocesso;
      FResultado.Erros.Add(vMsg);
      Exit;
    end;
    // uma unidade para a busca dos arquivos, uma por regra e uma para o que o
    // chamador faz depois (a validacao contra a API)
    FProgressoAtual := 0;
    FProgressoTotal := 2;
    for vInt := 0 to vCadeia.Count - 1 do
      Inc(FProgressoTotal, vCadeia[vInt].RegraCount);
    Progredir(cmMotorProgBuscando);
    FLocalizador := TLocalizadorArquivos.Create(FPasta, FConverterBinarios);
    FLocalizador.Executar;
    Inc(FProgressoAtual);
    for vInt := 0 to FExtras.Count - 1 do
      FLocalizador.IncluirFora(FExtras[vInt]);
    FConjunto := FLocalizador.Conjunto;
    GObjetosRemovidos.Clear;
    GEventosCliente.Clear;
    GEventosRota.Clear;
    FResultado.Erros.AddStrings(FLocalizador.Erros);
    MarcarUnitsDeApoio;
    AdicionarIgnorados;
    PularPassosJaFeitos(vCadeia);
    vComRAL := PassosDoRAL(vCadeia);
    // os passos pulados nao contam
    FProgressoTotal := 2;
    for vInt := 0 to vCadeia.Count - 1 do
      Inc(FProgressoTotal, vCadeia[vInt].RegraCount);
    FSemPassos := (vErro = ceNenhum) and (vCadeia.Count = 0);
    // the report carries the real source: steps already done were skipped
    if (vCadeia.Count > 0) and not vComRAL then
      FResultado.De := vCadeia[0].De;
    vAcoes := TStringList.Create;
    try
      vAcoes.OwnsObjects := True;
      for vInt := 0 to vCadeia.Count - 1 do
        AplicarPasso(vCadeia[vInt], vAcoes);
    finally
      vAcoes.Free;
    end;
  finally
    vCadeia.Free;
  end;
end;

function TMotorMigracao.CodigoSaida: integer;
begin
  if FRecusado then
    Result := SAIDA_RECUSADO
  else if (FResultado.Erros.Count > 0) then
    Result := SAIDA_ERRO
  else if FResultado.ManualCount > 0 then
    Result := SAIDA_MANUAL
  else
    Result := SAIDA_OK;
end;

function TMotorMigracao.ListaParaCopia(out AForaDaPasta: string): TStringList;
var
  vAlterados: TList;
  vInt: integer;
  vArq: TArquivoMigrado;
begin
  Result := TStringList.Create;
  AForaDaPasta := '';
  vAlterados := TList.Create;
  try
    FConjunto.ListarAlterados(vAlterados);
    for vInt := 0 to vAlterados.Count - 1 do
    begin
      vArq := TArquivoMigrado(vAlterados[vInt]);
      if not CaminhoDentro(FConjunto.Pasta, vArq.Caminho) then
        AForaDaPasta := vArq.Caminho
      else
        Result.Add(vArq.Relativo);
    end;
  finally
    vAlterados.Free;
  end;
end;

function TMotorMigracao.GravarArquivos(ALista: TList): boolean;
var
  vInt: integer;
  vArq: TArquivoMigrado;
begin
  Result := True;
  for vInt := 0 to ALista.Count - 1 do
  begin
    vArq := TArquivoMigrado(ALista[vInt]);
    try
      ForceDirectories(ExtractFilePath(vArq.Caminho));
      vArq.Texto.Gravar(vArq.Caminho, True);
    except
      on E: Exception do
      begin
        FErroGravacao := Format(emMotorGravar, [vArq.Relativo, E.Message]);
        Exit(False);
      end;
    end;
  end;
end;

/// Folders that do not go to the modified copy (history, version control and
/// the safety copies of earlier runs)
function PastaNaoCopiada(const ANome: string): boolean;
begin
  Result := SameText(ANome, '__history') or SameText(ANome, '__recovery') or
    SameText(ANome, PASTA_COPIAS) or SameText(ANome, '.git') or
    SameText(ANome, '.svn') or SameText(ANome, '.hg');
end;

/// Copies the tree ADe to APara (APara itself is never entered again)
procedure CopiarArvore(const ADe, APara: string);
var
  vBusca: TSearchRec;
  vOrigem, vDestino: string;
  vFonte, vSaida: TFileStream;
  vData: longint;
begin
  ForceDirectories(APara);
  if FindFirst(ADe + '*', faAnyFile, vBusca) <> 0 then
    Exit;
  try
    repeat
      if (vBusca.Name = '.') or (vBusca.Name = '..') or
         ((vBusca.Attr and faSymLink) <> 0) then
        Continue;
      vOrigem := ADe + vBusca.Name;
      vDestino := APara + vBusca.Name;
      if (vBusca.Attr and faDirectory) <> 0 then
      begin
        if not PastaNaoCopiada(vBusca.Name) then
          CopiarArvore(vOrigem + PathDelim, vDestino + PathDelim);
      end
      else
      begin
        vFonte := TFileStream.Create(vOrigem, fmOpenRead or fmShareDenyNone);
        vData := FileGetDate(vFonte.Handle);
        try
          vSaida := TFileStream.Create(vDestino, fmCreate);
          try
            vSaida.CopyFrom(vFonte, 0);
          finally
            vSaida.Free;
          end;
        finally
          vFonte.Free;
        end;
        FileSetDate(vDestino, vData);
      end;
    until FindNext(vBusca) <> 0;
  finally
    FindClose(vBusca);
  end;
end;

function TMotorMigracao.GravarEmCopia(ALista: TList): boolean;
var
  vInt: integer;
  vArq: TArquivoMigrado;
  vDestino, vCaminho: string;
  vBusca: TSearchRec;
  vVazia: boolean;
begin
  Result := False;
  vDestino := IncludeTrailingPathDelimiter(FPastaDestino);
  if CaminhoDentro(FConjunto.Pasta, vDestino) or
     SameText(vDestino, FConjunto.Pasta) then
  begin
    FErroGravacao := Format(emMotorDestinoDentro, [vDestino]);
    Exit;
  end;
  // so um arquivo dentro da pasta tem lugar na copia
  for vInt := 0 to ALista.Count - 1 do
    if not CaminhoDentro(FConjunto.Pasta, TArquivoMigrado(ALista[vInt]).Caminho) then
    begin
      FErroGravacao := Format(emMotorForaDaPasta, [TArquivoMigrado(ALista[vInt]).Caminho]);
      Exit;
    end;
  vVazia := True;
  if DirectoryExists(vDestino) then
  begin
    if FindFirst(vDestino + '*', faAnyFile, vBusca) = 0 then
    begin
      try
        repeat
          if (vBusca.Name <> '.') and (vBusca.Name <> '..') then
            vVazia := False;
        until (not vVazia) or (FindNext(vBusca) <> 0);
      finally
        FindClose(vBusca);
      end;
    end;
  end;
  if not vVazia then
  begin
    FErroGravacao := Format(emMotorDestinoExiste, [vDestino]);
    Exit;
  end;
  try
    CopiarArvore(FConjunto.Pasta, vDestino);
  except
    on E: Exception do
    begin
      FErroGravacao := Format(emMotorCopiar, [vDestino, E.Message]);
      Exit;
    end;
  end;
  for vInt := 0 to ALista.Count - 1 do
  begin
    vArq := TArquivoMigrado(ALista[vInt]);
    vCaminho := vDestino + Copy(vArq.Caminho, Length(FConjunto.Pasta) + 1, MaxInt);
    try
      ForceDirectories(ExtractFilePath(vCaminho));
      vArq.Texto.Gravar(vCaminho, True);
    except
      on E: Exception do
      begin
        FErroGravacao := Format(emMotorGravar, [vArq.Relativo, E.Message]);
        Exit;
      end;
    end;
  end;
  Result := True;
end;

/// A report of an earlier run with the name this run will write is overwritten:
/// it goes into the copy too, so that undoing brings it back
procedure TMotorMigracao.CopiarRelatoriosExistentes(ALista: TStrings);
var
  vNome: string;
begin
  if FSemPassos or (FResultado = nil) then
    Exit;
  vNome := NomeRelatorio(FResultado.De, FResultado.Para, 'html');
  if FileExists(FConjunto.Pasta + vNome) and (ALista.IndexOf(vNome) < 0) then
    ALista.Add(vNome);
end;

function TMotorMigracao.Gravar(ACopia: boolean): boolean;
var
  vLista: TList;
  vCopiar: TStringList;
  vFora, vErro: string;
begin
  Result := False;
  FErroGravacao := '';
  FZipCopia := '';
  if FConjunto = nil then
    Exit;
  vCopiar := ListaParaCopia(vFora);
  vLista := TList.Create;
  try
    FConjunto.ListarAlterados(vLista);
    // a copia modificada do projeto: o original nao e tocado, nem a copia de
    // seguranca faz falta; a pasta nova nasce mesmo sem arquivo alterado
    if FPastaDestino <> '' then
      Exit(GravarEmCopia(vLista));
    if vLista.Count = 0 then
      Exit(True);
    if ACopia then
    begin
      CopiarRelatoriosExistentes(vCopiar);
      if vFora <> '' then
      begin
        FErroGravacao := Format(emMotorForaDaPasta, [vFora]);
        Exit;
      end;
      if not CriarCopia(FConjunto.Pasta, NormalizarVersao(FDe), NormalizarVersao(FPara),
                        vCopiar, FZipCopia, FErroGravacao) then
        Exit;
    end;
    if not GravarArquivos(vLista) then
      Exit;
    if ACopia and not RegistrarDepois(FZipCopia, FConjunto.Pasta, vErro) then
    begin
      FErroGravacao := vErro;
      Exit;
    end;
    Result := True;
  finally
    vLista.Free;
    vCopiar.Free;
  end;
end;

function TMotorMigracao.Detectar(out AEvidencias: TStrings): string;
var
  vLoc: TLocalizadorArquivos;
begin
  if FPastaApi <> '' then
    PastaApiAlternativa := FPastaApi;
  vLoc := TLocalizadorArquivos.Create(FPasta, FConverterBinarios);
  try
    vLoc.Executar;
    Result := DetectarVersaoEx(vLoc.Conjunto, AEvidencias, FConfianca);
  finally
    vLoc.Free;
  end;
end;

function TMotorMigracao.DetectarFramework(AEvidencias: TStrings): boolean;
var
  vLoc: TLocalizadorArquivos;
  vLista: TList;
  vDet: TDeteccaoFramework;
  vInt: integer;
  vVersao: string;
begin
  Result := False;
  vLoc := TLocalizadorArquivos.Create(FPasta, FConverterBinarios);
  vLista := TList.Create;
  try
    vLoc.Executar;
    DetectarFrameworks(vLoc.Conjunto, vLista);
    for vInt := 0 to vLista.Count - 1 do
    begin
      vDet := TDeteccaoFramework(vLista[vInt]);
      if AEvidencias <> nil then
        vDet.Linhas(AEvidencias);
      vVersao := vDet.Versao;
      // 'rdw-1.4' -> origin RDW, version 1.4 (the rules of the module)
      if (not Result) and (vVersao <> '') then
      begin
        FOrigem := UpperCase(vDet.ModuloId);
        if Pos('-', vVersao) > 0 then
          FDe := Copy(vVersao, Pos('-', vVersao) + 1, MaxInt)
        else
          FDe := vVersao;  // restdw2ral
        Result := True;
      end;
    end;
  finally
    for vInt := 0 to vLista.Count - 1 do
      TObject(vLista[vInt]).Free;
    vLista.Free;
    vLoc.Free;
  end;
end;

function TMotorMigracao.ProjetosFora: TStrings;
begin
  Result := nil;
  if FLocalizador <> nil then
    Result := FLocalizador.ProjetosFora;
end;

function TMotorMigracao.UnitsFora: TStrings;
begin
  Result := nil;
  if FLocalizador <> nil then
    Result := FLocalizador.UnitsFora;
end;

procedure TMotorMigracao.Incluir(const ACaminho: string);
begin
  if FExtras.IndexOf(ACaminho) < 0 then
    FExtras.Add(ACaminho);
  if FLocalizador <> nil then
    FLocalizador.IncluirFora(ACaminho);
end;

end.
