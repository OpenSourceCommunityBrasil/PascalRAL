/// Form rules of the RAL migrator (stage M4): rename a property, remove a
/// property (a value other than the discardable one becomes a manual item),
/// turn properties of a server into a plugin component (new object in the
/// form, field and unit in the unit next to it), write a default that changed
/// and point at objects with no equivalent. Works on .dfm/.lfm/.fmx text, in
/// memory, through RALMig.Formulario; form inheritance (inherited), frames
/// (inline) and data modules are handled. The code side of the same rules
/// (renaming in code, a server created in code) belongs to RALMig.Acoes.Codigo,
/// called from CodigoRenomearPropriedade and CodigoPluginEmCodigo.
unit RALMig.Acoes.Formulario;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Contnrs, StrUtils,
  RALMig.Texto, RALMig.Tokens, RALMig.Regras, RALMig.API, RALMig.Tipos,
  RALMig.Formulario, RALMig.&Uses;

type
  /// The user classes declared in the .pas of the set: name -> ancestor
  TIndiceClasses = class
  private
    FAncestral: TStringList;
    FArquivo: TStringList;
    procedure LerUnidade(AArq: TArquivoMigrado);
  public
    constructor Create(AConjunto: TConjuntoArquivos);
    destructor Destroy; override;
    /// Ancestor of a class declared in the set, '' when it is not there
    function Ancestral(const AClasse: string): string;
    /// The .pas that declares the class, nil when it is not in the set
    function Arquivo(const AClasse: string): TArquivoMigrado;
  end;

  { TAcaoFormBase }

  /// What the form actions share: the cache of parsed forms, matching of
  /// classes (glob, user descendants), conditions and the report helpers
  TAcaoFormBase = class(TAcaoMigracao)
  private
    FForms: TStringList;
    FIndice: TIndiceClasses;
    FUses: TStringList;
    FUsesFeitos: TStringList;
  protected
    FCtx: TContextoMigracao;
    FRegra: TRegraMigracao;
    procedure Executar; virtual; abstract;
    function Formulario(AArq: TArquivoMigrado): TFormulario;
    procedure ListarFormularios(ALista: TList);
    procedure ColetarNos(ANo: TNoFormulario; ALista: TList);
    function Indice: TIndiceClasses;
    function ClasseConhecida(const AClasse: string): boolean;
    function ClasseCasa(const AGlob, AClasse: string): boolean;
    function Descende(const AClasse, AAlvo: string): boolean;
    function Avaliar(ACond: TCondicaoRegra; ANo: TNoFormulario;
      AArq: TArquivoMigrado): boolean;
    function EditorUses(APas: TArquivoMigrado): TEditorUses;
    procedure AcrescentarUses(APas: TArquivoMigrado; const AUnit: string);
    function NoInline(ANo: TNoFormulario): TNoFormulario;
    function ArquivoDoAncestral(AArq: TArquivoMigrado; ANo: TNoFormulario): TArquivoMigrado;
    procedure Feito(AArq: TArquivoMigrado; ALinha: integer; const ATexto: string);
    procedure Manual(AArq: TArquivoMigrado; ALinha: integer; const AProblema,
      ANome, AClasse, APropriedade, AValor, AComponente, ATrecho: string);
    /// The object leaves the form and its field leaves the class
    procedure RemoverObjetoESeuCampo(AArq: TArquivoMigrado; AFrm: TFormulario; AObj: TNoFormulario;
      AVaiParaCodigo: boolean = False);
  public
    destructor Destroy; override;
    function Aplicar(ARegra: TRegraMigracao; AContexto: TContextoMigracao): boolean; override;
  end;

  /// propriedade-renomear
  TAcaoPropriedadeRenomear = class(TAcaoFormBase)
  protected
    procedure Executar; override;
  end;

  /// classe-substituir: a component of another framework becomes a RAL one
  /// (class, mapped properties; what the new class does not publish is taken
  /// out and reported; the unit is added to the form's uses)
  TAcaoClasseSubstituir = class(TAcaoFormBase)
  protected
    /// True when the client's Basic authentication became a plugin object
    FAutenticacaoFeita: boolean;
    /// The authentication components already linked to a server, `file|name`
    FAutenticadores: TStringList;
    /// Lines the form runs when it finished loading: what the new class only has
    /// in code, through the support unit of the rule
    FCodigo: TStringList;
    /// The object of the form, or of the other form `Form.Object` names
    function AcharNoProjeto(AFrm: TFormulario; const ANome: string): TNoFormulario;
    /// Writes FCodigo to a method of the form class called by its Loaded
    procedure EscreverCodigo(AArq: TArquivoMigrado; AFrm: TFormulario);
    /// `em-codigo`: the object leaves the form and RALMigRDWLoaded creates it
    procedure ObjetoEmCodigo(AArq: TArquivoMigrado; AFrm: TFormulario; AObj: TNoFormulario);
    /// `X.Prop := value;` for a property of the list `por-codigo`
    procedure PropriedadeEmCodigo(AArq: TArquivoMigrado; AObj: TNoFormulario; AProp: TPropriedadeForm);
    /// The parts of the server route (`rota-partes`), as one property
    function RotaDoModulo(AObj: TNoFormulario): string;
    /// The storage component of a connection, and its link on the datasets
    procedure LigarArmazenamento(AArq: TArquivoMigrado; AFrm: TFormulario; AObj: TNoFormulario);
    /// A component created in the form file needs its field in the form class, or
    /// the form cannot load it
    procedure DeclararCampoNoForm(AArq: TArquivoMigrado; AFrm: TFormulario;
      const ANome, ATipo: string);
    /// `AuthenticationOptions` with Basic -> a TRALClientBasicAuth object; its name,
    /// or '' when there is nothing to convert
    function AutenticacaoParaPlugin(AArq: TArquivoMigrado; AFrm: TFormulario;
      AObj: TNoFormulario): string;
    { The token login of a client (Bearer, Token, or OnBeforeGetToken): a
      TRALClientJWTAuth named after the TRALClient, where RALMigRDWClientAuth looks
      for it; '' when the client has none }
    function TokenParaPlugin(AArq: TArquivoMigrado; AFrm: TFormulario;
      AObj: TNoFormulario): string;
    /// ServerEvents `Events` collection -> `Routes` of a TRALModuleRoutes
    /// The authentication component the server names (`Authenticator = X`): the RAL
    /// plugin X gets `Server`. False when the property is not that one
    function LigarAutenticador(AArq: TArquivoMigrado; AFrm: TFormulario;
      AObj: TNoFormulario; AProp: TPropriedadeForm): boolean;
    function EnderecoParaBaseUrl(AArq: TArquivoMigrado; AFrm: TFormulario;
      AObj: TNoFormulario; const APara: string): boolean;
    function EventosParaRotas(AArq: TArquivoMigrado; AFrm: TFormulario;
      AObj: TNoFormulario; AProp: TPropriedadeForm): boolean;
    procedure Executar; override;
  end;

  /// base-substituir: the ancestor of a user form class (RDW's server
  /// DataModule) becomes another one and the properties only the old
  /// ancestor published leave the form
  TAcaoBaseSubstituir = class(TAcaoFormBase)
  protected
    procedure Executar; override;
  end;

  /// propriedade-remover
  TAcaoPropriedadeRemover = class(TAcaoFormBase)
  protected
    procedure Executar; override;
  end;

  /// valor-padrao-materializar
  TAcaoValorPadraoMaterializar = class(TAcaoFormBase)
  protected
    procedure Executar; override;
  end;

  /// objeto-sem-equivalente
  TAcaoObjetoSemEquivalente = class(TAcaoFormBase)
  protected
    procedure Executar; override;
  end;

  /// propriedade-para-componente
  TAcaoPropriedadeParaComponente = class(TAcaoFormBase)
  private
    FNovos: TStringList;
    FPosicoes: TStringList;
    function ExistentePlugin(AForm: TFormulario; AServ: TNoFormulario): TNoFormulario;
    function Presentes(ANo: TNoFormulario; ALista: TStrings): TStringList;
    procedure RemoverPropriedades(ANo: TNoFormulario; AForm: TFormulario;
      ANomes: TStrings);
    function Parentes(AA, AB: TArquivoMigrado): boolean;
    function AncestralDoArquivo(AArq: TArquivoMigrado): TArquivoMigrado;
    function NomeEmUso(AArq: TArquivoMigrado; const ANome: string): boolean;
    function NomeLivre(AArq: TArquivoMigrado): string;
    function Ocupado(APai: TNoFormulario; AX, AY: integer): boolean;
    procedure PosicaoLivre(AServ: TNoFormulario; out AX, AY: integer);
    function Ancora(AServ: TNoFormulario): TNoFormulario;
    function TextoDoObjeto(ASrv: TNoFormulario; const ANome: string;
      AX, AY: integer; out AValor: string; out AAscii: boolean;
      AAnsi: boolean): string;
    procedure ConsumirOpcoes(ASrv: TNoFormulario; AForm: TFormulario;
      ACond: TCondicaoRegra; ARemovidas: TStrings);
    procedure EditarPas(AArq: TArquivoMigrado; ASrv, AAncora: TNoFormulario;
      const ANome: string);
    procedure Criar(AArq: TArquivoMigrado; AForm: TFormulario; ASrv: TNoFormulario;
      ANomesRemover: TStringList);
    procedure TratarServidor(AArq: TArquivoMigrado; AForm: TFormulario;
      ASrv: TNoFormulario);
    procedure TratarDelegado(AArq: TArquivoMigrado; AForm: TFormulario;
      ASrv: TNoFormulario);
  protected
    procedure Executar; override;
  public
    constructor Create; override;
    destructor Destroy; override;
  end;

{ what the other action units use to write into a class of the project }

/// Label of the step being applied, for the report; '' outside of one
function RotuloDoPasso(AContexto: TContextoMigracao): string;
/// Offset of the line of the `end;` that closes the class declaration; 0 without it
function FimDaDeclaracao(const ABytes, AClasse: string): integer;
/// Lines the form class runs when the form finished loading, in the method RALMigRDWLoaded
procedure LinhasNoLoaded(APas: TArquivoMigrado; AContexto: TContextoMigracao; const AClasse, ALinhas: string);
/// Where new routines go: before initialization, finalization or the final end
function PontoDaImplementacao(const ABytes: string): integer;
/// Declares ADeclaracao as public at the end of the class AClasse of the unit and
/// adds ACorpo at the end of its implementation; False when the class is not there
function AcrescentarMetodo(APas: TArquivoMigrado; const AClasse, ADeclaracao, ACorpo: string): boolean;

implementation

uses
  RALMig.Acoes.Codigo;

resourcestring
  SSendEventRecusa = 'No RESTDW2RAL o SendEvent respondia True mesmo quando o servidor recusava (401, 403, 404, 500), com o texto do erro no resultado. No projeto migrado ele responde False e o erro vem no parâmetro de erro.';
  SSendEventRecusaFazer = 'Nada a fazer se o código já trata o False. Se ele lia o texto da recusa no resultado, leia o parâmetro de erro.';
  SErroForm = 'Formulário %s não pôde ser lido (linha %d): %s';
  SFeitoCriado = 'Criado %s (%s) ligado a %s';
  SFeitoRemovidas = '%s: removidas %s';
  SFeitoAutenticador = '%s: %s = %s virou a propriedade Server de %s';
  SFeitoEventosCliente = '%s saiu do formulário: as chamadas de evento passam pelo cliente %s';
  SFeitoRenomeada = '%s: propriedade %s renomeada para %s';
  SFeitoMaterializada = '%s: %s = %s escrito explicitamente';
  SFeitoCampo = 'Campo %s: %s acrescentado à classe do formulário';
  SFeitoUses = 'Unit %s acrescentada ao uses';
  SProbDestinoExiste = 'A propriedade %s já existe em %s: não foi renomeada.';
  SProbDescartavel = 'A propriedade %s de %s tem o valor %s, que não é o padrão: não foi removida.';
  SProbSemAncestral = 'O formulário ancestral de %s não está no conjunto: a propriedade não foi tocada.';
  SProbValorDiferente = 'Em %s a propriedade %s (%s) difere da do formulário ancestral e foi removida.';
  SProbChaveCGI = 'O servidor %s atende dentro de um módulo web. Num CGI o programa começa de novo a cada pedido, e a chave que o plugin %s cria sozinho se perde: escreva um segredo seu em SignSecretKey, senão o token dado num pedido é recusado no seguinte.';
  SProbSemAutenticacao = 'SEGURANÇA: o servidor %s usava autenticação do REST DataWare que não pôde ser convertida. Ele agora recusa todos os pedidos (TRALServerJWTAuth sem chave). Configure a autenticação antes de usá-lo.';
  SProbPluginExiste = 'O servidor %s já tem um plugin %s e ainda tem propriedades antigas: nada foi movido.';
  SProbClasseNaoProvada = 'Não foi possível provar que a classe %s de %s descende de um servidor RAL.';
  SFeitoClasse = '%s: classe %s trocada por %s';
  SFeitoRotas = '%s: %d evento(s) viraram rotas, criadas em %s';
  SProbRotaEnvelope = 'Os eventos %s de %s respondiam dentro do envelope do RDW ({"PARAMS": [...], "RESULT": [...]}). A rota do RAL responde só o conteúdo, sem o envelope.';
  SFazerRotaEnvelope = 'O cliente migrado já lê a resposta assim. Se houver outro programa que chama esses eventos, ajuste a leitura da resposta nele.';
  SProbRotaRecusa = 'O evento %s de %s tinha uma verificação própria de acesso (OnAuthRequest), sem conversão automática. Por segurança a rota recusa tudo (403).';
  SFazerRotaRecusa = 'Leve a verificação para o início do handler do evento e tire mroRefuse da linha dele em %s.';
  SProbRotaAntes = 'O evento %s de %s tinha OnBeforeExecute, que a rota do RAL não chama.';
  SFazerRotaAntes = 'Leve o que o OnBeforeExecute faz para o início do handler do evento.';
  SProbRotaTag = 'Os eventos de %s só respondiam a quem mandava o AccessTag %s. O RAL não tem esse conceito: quem passa pela autenticação do servidor chama as rotas.';
  SFazerRotaTag = 'Confira se a autenticação do servidor basta para proteger essas rotas.';
  SFeitoBase = '%s: o ancestral %s passou a %s';
  SFeitoBaseProps = '%s: saíram as propriedades do ancestral antigo: %s';
  SFeitoBaseUrl = '%s: o endereço do servidor virou BaseURL = %s';
  SFeitoAutenticacao = '%s: a autenticação Basic virou o plugin %s (%s)';
  SProbSemPropriedade = 'A propriedade %s de %s (valor %s) não tem equivalente em %s: foi removida do formulário.';
  SProbAnsi = 'O valor de %s tem caracteres fora do ASCII num arquivo ANSI: o plugin não foi criado.';
  SFeitoRota = '%s: o pooler %s virou %s = %s';
  SFeitoCodigo = '%s: %s passou a ser definido em código, em %s';
  SFeitoCliente = '%s: %s foi para o TRALClient %s';
  SFeitoSemEfeito = '%s: saíram as propriedades sem efeito no RAL: %s';
  SFeitoTabela = '%s: a tabela %s virou SQL (%s)';
  SFeitoArmazenamento = '%s: criado %s (%s), o formato em que os dados viajam';
  SProbCodigoSemUnit = 'O formulário não tem a unit par no conjunto: estas linhas não foram escritas: %s';
  SFazerCodigoSemUnit = 'Escreva as linhas no Loaded da classe do formulário, com a unit %s no uses.';
  SProbSemClasse = 'A classe %s não foi achada na unit do formulário: acrescente o campo à mão.';
  SProbSemUnit = 'O formulário %s não tem a unit par no conjunto: acrescente o campo e a unit à mão.';

{ code side of the same rules (RALMig.Acoes.Codigo) }

procedure CodigoRenomearPropriedade(ARegra: TRegraMigracao; AContexto: TContextoMigracao);
begin
  RenomearPropriedadeNoCodigo(ARegra, AContexto);
end;

procedure CodigoPluginEmCodigo(ARegra: TRegraMigracao; AContexto: TContextoMigracao);
begin
  PluginEmCodigo(ARegra, AContexto);
end;

{ Whether AClasse is a server inside a web module, whose program (a CGI) may be started
  again for each request }
function ServidorDeModuloWeb(const AClasse: string): boolean;
begin
  Result := SameText(AClasse, 'TRESTServiceCGI') or SameText(AClasse, 'TRESTDWShellService') or
    SameText(AClasse, 'TRALWebBrokerServer') or SameText(AClasse, 'TRALWebModuleServer');
end;

{ Whether a DataModule of the project decides who gets a token (OnGetToken) }
function TemLoginDeToken(AContexto: TContextoMigracao): boolean;
var
  vForms: TList;
  vFrm: TFormulario;
  vInt: integer;
begin
  Result := False;
  vForms := TList.Create;
  try
    AContexto.Conjunto.Listar([taForm], vForms);
    for vInt := 0 to vForms.Count - 1 do
      try
        vFrm := TFormulario.Create(TArquivoMigrado(vForms[vInt]).Texto);
        try
          if (vFrm.RaizCount > 0) and (Trim(vFrm.Raiz.Valor('OnGetToken')) <> '') then
            Exit(True);
        finally
          vFrm.Free;
        end;
      except
        on EFormularioInvalido do
          ;
      end;
  finally
    vForms.Free;
  end;
end;

function RotuloDoPasso(AContexto: TContextoMigracao): string;
begin
  Result := '';
  if AContexto.Passo <> nil then
    Result := AContexto.Passo.Rotulo;
end;

const
  PASSO_POSICAO = 56;
  FOLGA_POSICAO = 32;
  PALAVRAS_SECAO = ';private;protected;public;published;strict;automated;';

{ helpers }

function GlobCasa(const AGlob, ATexto: string): boolean;

  function Casa(AG, AT: integer): boolean;
  begin
    while AG <= Length(AGlob) do
    begin
      if AGlob[AG] = '*' then
      begin
        while AT <= Length(ATexto) + 1 do
        begin
          if Casa(AG + 1, AT) then
            Exit(True);
          Inc(AT);
        end;
        Exit(False);
      end;
      if (AT > Length(ATexto)) or
         ((AGlob[AG] <> '?') and (UpCase(AGlob[AG]) <> UpCase(ATexto[AT]))) then
        Exit(False);
      Inc(AG);
      Inc(AT);
    end;
    Result := AT > Length(ATexto);
  end;

begin
  Result := Casa(1, 1);
end;

function SemEspacos(const AValor: string): string;
var
  vInt: integer;
begin
  Result := '';
  for vInt := 1 to Length(AValor) do
    if not (AValor[vInt] in [' ', #9, #10, #13]) then
      Result := Result + AValor[vInt];
end;

function MesmoValor(const AA, AB: string): boolean;
begin
  Result := SameText(SemEspacos(AA), SemEspacos(AB));
end;

function ValorVazio(const AValor: string): boolean;
var
  vVal: string;
begin
  vVal := SemEspacos(AValor);
  Result := (vVal = '') or (vVal = '''''') or (vVal = '[]') or (vVal = '()') or
            (vVal = '<>');
end;

/// The elements of a set value '[a, b]'
procedure ElementosDoConjunto(const AValor: string; ALista: TStrings);
var
  vTxt: string;
  vInt, vIni: integer;
begin
  vTxt := SemEspacos(AValor);
  if (vTxt <> '') and (vTxt[1] = '[') then
    Delete(vTxt, 1, 1);
  if (vTxt <> '') and (vTxt[Length(vTxt)] = ']') then
    Delete(vTxt, Length(vTxt), 1);
  vIni := 1;
  for vInt := 1 to Length(vTxt) + 1 do
    if (vInt > Length(vTxt)) or (vTxt[vInt] = ',') then
    begin
      if vInt > vIni then
        ALista.Add(Copy(vTxt, vIni, vInt - vIni));
      vIni := vInt + 1;
    end;
end;

function ConjuntoContem(const AValor, AOpcao: string): boolean;
var
  vLista: TStringList;
  vInt: integer;
begin
  Result := False;
  vLista := TStringList.Create;
  try
    ElementosDoConjunto(AValor, vLista);
    for vInt := 0 to vLista.Count - 1 do
      if SameText(vLista[vInt], AOpcao) then
        Exit(True);
  finally
    vLista.Free;
  end;
end;

function ConjuntoSem(const AValor, AOpcao: string): string;
var
  vLista: TStringList;
  vInt: integer;
begin
  vLista := TStringList.Create;
  try
    ElementosDoConjunto(AValor, vLista);
    Result := '';
    for vInt := 0 to vLista.Count - 1 do
      if not SameText(vLista[vInt], AOpcao) then
      begin
        if Result <> '' then
          Result := Result + ', ';
        Result := Result + vLista[vInt];
      end;
    Result := '[' + Result + ']';
  finally
    vLista.Free;
  end;
end;

function TemNaoAscii(const ATexto: string): boolean;
var
  vInt: integer;
begin
  Result := False;
  for vInt := 1 to Length(ATexto) do
    if ATexto[vInt] > #127 then
      Exit(True);
end;

function LinhasDoValor(const AValor: string): TStringList;
begin
  Result := TStringList.Create;
  Result.Text := StringReplace(AValor, #13#10, #10, [rfReplaceAll]);
end;

{ class body in a .pas }

/// Finds `ANome = class(...) ... end;` ; AIni = token of `class`, AFim = token
/// of the closing `end`
function AcharCorpoClasse(ATok: TListaTokens; const ANome: string;
  out AIni, AFim: integer): boolean;
var
  vInt, vDepth, vParen, vAdi: integer;
begin
  Result := False;
  for vInt := 0 to ATok.Count - 1 do
  begin
    if not ATok.EhNomeIgual(vInt, ANome) then
      Continue;
    vAdi := ATok.Proximo(vInt);
    if (vAdi >= ATok.Count) or not ATok.EhSimbolo(vAdi, '=') then
      Continue;
    vAdi := ATok.Proximo(vAdi);
    if (vAdi >= ATok.Count) or not ATok.EhNomeIgual(vAdi, 'class') then
      Continue;
    AIni := vAdi;
    vAdi := ATok.Proximo(vAdi);
    if (vAdi < ATok.Count) and ATok.EhSimbolo(vAdi, '(') then
    begin
      vParen := 1;
      while (vParen > 0) and (vAdi + 1 < ATok.Count) do
      begin
        Inc(vAdi);
        if ATok.EhSimbolo(vAdi, '(') then
          Inc(vParen)
        else if ATok.EhSimbolo(vAdi, ')') then
          Dec(vParen);
      end;
      vAdi := ATok.Proximo(vAdi);
    end;
    if (vAdi < ATok.Count) and ATok.EhSimbolo(vAdi, ';') then
      Continue;
    vDepth := 0;
    vParen := AIni;
    while vParen < ATok.Count - 1 do
    begin
      Inc(vParen);
      if ATok.EhNomeIgual(vParen, 'record') then
        Inc(vDepth)
      else if ATok.EhNomeIgual(vParen, 'end') then
      begin
        if vDepth = 0 then
        begin
          AFim := vParen;
          Exit(True);
        end;
        Dec(vDepth);
      end;
    end;
    Exit(False);
  end;
end;

/// Token of the `;` that ends the field declaration, -1 when there is none.
/// With AAteSecao only the part before the first visibility word is searched.
function AcharCampo(ATok: TListaTokens; AIni, AFim: integer;
  const ANome: string; AAteSecao: boolean): integer;
var
  vInt, vParen, vProx, vFim: integer;
begin
  Result := -1;
  vParen := 0;
  for vInt := AIni + 1 to AFim - 1 do
  begin
    if ATok.EhSimbolo(vInt, '(') then
      Inc(vParen)
    else if ATok.EhSimbolo(vInt, ')') then
      Dec(vParen)
    else if (vParen = 0) and (ATok[vInt].Tipo = ttIdentificador) then
    begin
      if AAteSecao and (Pos(';' + LowerCase(ATok.Texto(vInt)) + ';', PALAVRAS_SECAO) > 0) then
        Exit;
      if ATok.EhNomeIgual(vInt, ANome) then
      begin
        vProx := ATok.Proximo(vInt);
        if (vProx < ATok.Count) and (ATok.EhSimbolo(vProx, ':') or ATok.EhSimbolo(vProx, ',')) then
        begin
          vFim := vProx;
          while (vFim < AFim) and not ATok.EhSimbolo(vFim, ';') do
            Inc(vFim);
          if vFim < AFim then
            Exit(vFim);
        end;
      end;
    end;
  end;
end;

/// Token where the first visibility section starts (AFim when none)
function AcharPrimeiraSecao(ATok: TListaTokens; AIni, AFim: integer): integer;
var
  vInt: integer;
begin
  Result := AFim;
  for vInt := AIni + 1 to AFim - 1 do
    if (ATok[vInt].Tipo = ttIdentificador) and
       (Pos(';' + LowerCase(ATok.Texto(vInt)) + ';', PALAVRAS_SECAO) > 0) then
      Exit(vInt);
end;

{ TIndiceClasses }

constructor TIndiceClasses.Create(AConjunto: TConjuntoArquivos);
var
  vLista: TList;
  vInt: integer;
begin
  inherited Create;
  FAncestral := TStringList.Create;
  FArquivo := TStringList.Create;
  FArquivo.CaseSensitive := False;
  vLista := TList.Create;
  try
    AConjunto.Listar([taPas], vLista);
    for vInt := 0 to vLista.Count - 1 do
      LerUnidade(TArquivoMigrado(vLista[vInt]));
  finally
    vLista.Free;
  end;
end;

destructor TIndiceClasses.Destroy;
begin
  FAncestral.Free;
  FArquivo.Free;
  inherited Destroy;
end;

procedure TIndiceClasses.LerUnidade(AArq: TArquivoMigrado);
var
  vTok: TListaTokens;
  vInt, vProx: integer;
  vNome, vAnc: string;
begin
  vTok := TokenizarPascal(AArq.Texto.Bytes, AArq.Texto.InicioConteudo);
  try
    for vInt := 0 to vTok.Count - 1 do
    begin
      if vTok[vInt].Tipo <> ttIdentificador then
        Continue;
      vNome := vTok.Texto(vInt);
      vProx := vTok.Proximo(vInt);
      if (vProx >= vTok.Count) or not vTok.EhSimbolo(vProx, '=') then
        Continue;
      vProx := vTok.Proximo(vProx);
      if (vProx >= vTok.Count) or not vTok.EhNomeIgual(vProx, 'class') then
        Continue;
      vProx := vTok.Proximo(vProx);
      vAnc := '';
      if (vProx < vTok.Count) and vTok.EhSimbolo(vProx, '(') then
      begin
        vProx := vTok.Proximo(vProx);
        while (vProx < vTok.Count) and vTok.EhNome(vProx) do
        begin
          vAnc := vTok.Texto(vProx);
          vProx := vTok.Proximo(vProx);
          if (vProx < vTok.Count) and vTok.EhSimbolo(vProx, '.') then
            vProx := vTok.Proximo(vProx)
          else
            Break;
        end;
      end;
      if (vAnc <> '') and (FAncestral.IndexOfName(vNome) < 0) then
      begin
        FAncestral.Add(vNome + '=' + vAnc);
        FArquivo.AddObject(vNome, AArq);
      end;
    end;
  finally
    vTok.Free;
  end;
end;

function TIndiceClasses.Ancestral(const AClasse: string): string;
var
  vInt: integer;
begin
  Result := '';
  for vInt := 0 to FAncestral.Count - 1 do
    if SameText(FAncestral.Names[vInt], AClasse) then
      Exit(FAncestral.ValueFromIndex[vInt]);
end;

function TIndiceClasses.Arquivo(const AClasse: string): TArquivoMigrado;
var
  vInd: integer;
begin
  Result := nil;
  vInd := FArquivo.IndexOf(AClasse);
  if vInd >= 0 then
    Result := TArquivoMigrado(FArquivo.Objects[vInd]);
end;

{ TAcaoFormBase }

destructor TAcaoFormBase.Destroy;
begin
  FForms.Free;
  FIndice.Free;
  FUses.Free;
  FUsesFeitos.Free;
  inherited Destroy;
end;

function TAcaoFormBase.Aplicar(ARegra: TRegraMigracao; AContexto: TContextoMigracao): boolean;
begin
  FRegra := ARegra;
  FCtx := AContexto;
  FreeAndNil(FForms);
  FreeAndNil(FIndice);
  FreeAndNil(FUses);
  FreeAndNil(FUsesFeitos);
  FForms := TStringList.Create;
  FForms.OwnsObjects := True;
  FForms.CaseSensitive := False;
  FUses := TStringList.Create;
  FUses.OwnsObjects := True;
  FUsesFeitos := TStringList.Create;
  Executar;
  Result := True;
end;

function TAcaoFormBase.Formulario(AArq: TArquivoMigrado): TFormulario;
var
  vInd: integer;
begin
  vInd := FForms.IndexOf(AArq.Caminho);
  if vInd >= 0 then
    Exit(TFormulario(FForms.Objects[vInd]));
  Result := nil;
  try
    Result := TFormulario.Create(AArq.Texto);
  except
    on E: EFormularioInvalido do
      FCtx.Resultado.Erros.Add(Format(SErroForm, [AArq.Relativo, E.Linha, E.Message]));
  end;
  FForms.AddObject(AArq.Caminho, Result);
end;

procedure TAcaoFormBase.ListarFormularios(ALista: TList);
begin
  if taForm in TiposDaRegra(FRegra) then
    FCtx.Conjunto.Listar([taForm], ALista);
end;

procedure TAcaoFormBase.ColetarNos(ANo: TNoFormulario; ALista: TList);
var
  vInt: integer;
begin
  ALista.Add(ANo);
  for vInt := 0 to ANo.FilhoCount - 1 do
    ColetarNos(ANo.Filhos[vInt], ALista);
end;

function TAcaoFormBase.Indice: TIndiceClasses;
begin
  if FIndice = nil then
    FIndice := TIndiceClasses.Create(FCtx.Conjunto);
  Result := FIndice;
end;

function TAcaoFormBase.ClasseConhecida(const AClasse: string): boolean;
begin
  Result := ((FCtx.ApiDe <> nil) and (FCtx.ApiDe.BuscarClasse(AClasse) <> nil)) or
            ((FCtx.ApiPara <> nil) and (FCtx.ApiPara.BuscarClasse(AClasse) <> nil));
end;

function TAcaoFormBase.ClasseCasa(const AGlob, AClasse: string): boolean;
var
  vClasse, vAnc: string;
  vInt: integer;
begin
  // a list: A;B;C
  vInt := Pos(';', AGlob);
  if vInt > 0 then
    Exit(ClasseCasa(Copy(AGlob, 1, vInt - 1), AClasse) or
         ClasseCasa(Copy(AGlob, vInt + 1, MaxInt), AClasse));
  Result := GlobCasa(AGlob, AClasse);
  if Result or ClasseConhecida(AClasse) then
    Exit;
  vClasse := AClasse;
  for vInt := 1 to 20 do
  begin
    vAnc := Indice.Ancestral(vClasse);
    if vAnc = '' then
      Exit(False);
    if ClasseConhecida(vAnc) then
      Exit(GlobCasa(AGlob, vAnc));
    vClasse := vAnc;
  end;
end;

function TAcaoFormBase.Descende(const AClasse, AAlvo: string): boolean;
var
  vClasse, vAnc: string;
  vInt: integer;
  vCls: TApiClasse;

  function Buscar(const ANome: string): TApiClasse;
  begin
    Result := nil;
    if FCtx.ApiPara <> nil then
      Result := FCtx.ApiPara.BuscarClasse(ANome);
    if (Result = nil) and (FCtx.ApiDe <> nil) then
      Result := FCtx.ApiDe.BuscarClasse(ANome);
  end;

begin
  vClasse := AClasse;
  for vInt := 1 to 40 do
  begin
    if SameText(vClasse, AAlvo) then
      Exit(True);
    vCls := Buscar(vClasse);
    if vCls <> nil then
      vAnc := vCls.Ancestral
    else
      vAnc := Indice.Ancestral(vClasse);
    if vAnc = '' then
      Exit(False);
    vClasse := vAnc;
  end;
  Result := False;
end;

function TAcaoFormBase.EditorUses(APas: TArquivoMigrado): TEditorUses;
var
  vInd: integer;
begin
  vInd := FUses.IndexOf(APas.Caminho);
  if vInd < 0 then
    vInd := FUses.AddObject(APas.Caminho, TEditorUses.Create(APas.Texto));
  Result := TEditorUses(FUses.Objects[vInd]);
end;

procedure TAcaoFormBase.AcrescentarUses(APas: TArquivoMigrado; const AUnit: string);
var
  vChave: string;
  vEd: TEditorUses;
begin
  vChave := LowerCase(APas.Caminho + '|' + AUnit);
  if FUsesFeitos.IndexOf(vChave) >= 0 then
    Exit;
  FUsesFeitos.Add(vChave);
  vEd := EditorUses(APas);
  if vEd.ContemEm(AUnit, suInterface) then
    Exit;
  // o lado do codigo da mesma regra pode pedir a mesma unit antes de o motor
  // consolidar: os dois passam por UsesUmaVez para sair uma entrada so
  UsesUmaVez(APas.Texto, AUnit, suInterface);
  Feito(APas, 1, Format(SFeitoUses, [AUnit]));
end;

function TAcaoFormBase.Avaliar(ACond: TCondicaoRegra; ANo: TNoFormulario;
  AArq: TArquivoMigrado): boolean;
var
  vProp: TPropriedadeForm;
  vInt: integer;
  vPas: TArquivoMigrado;
begin
  if ACond = nil then
    Exit(True);
  vProp := ANo.Propriedade(ACond.Propriedade);
  case ACond.Tipo of
    tcSempre: Result := True;
    tcTemPropriedade: Result := vProp <> nil;
    tcValorIgual: Result := (vProp <> nil) and MesmoValor(vProp.ValorBruto, ACond.Valor);
    tcValorDiferente: Result := (vProp <> nil) and not MesmoValor(vProp.ValorBruto, ACond.Valor);
    tcValorNaoVazio: Result := (vProp <> nil) and not ValorVazio(vProp.ValorBruto);
    tcSetContem: Result := (vProp <> nil) and ConjuntoContem(vProp.ValorBruto, ACond.Opcao);
    tcClasseDescendeDe: Result := Descende(ANo.Classe, ACond.Classe);
    tcUnitNoUses:
      begin
        vPas := FCtx.Conjunto.UnidadeDe(AArq);
        Result := (vPas <> nil) and EditorUses(vPas).Contem(ACond.NomeUnit);
      end;
    tcAlguma, tcTodas:
      begin
        Result := ACond.Tipo = tcTodas;
        for vInt := 0 to ACond.FilhoCount - 1 do
          if Avaliar(ACond.Filhos[vInt], ANo, AArq) = (ACond.Tipo = tcAlguma) then
          begin
            Result := ACond.Tipo = tcAlguma;
            Break;
          end;
      end;
  { alguma: true at the first true child; todas: false at the first false one }
  else
    Result := False;
  end;
  if ACond.Negar then
    Result := not Result;
end;

function TAcaoFormBase.NoInline(ANo: TNoFormulario): TNoFormulario;
begin
  Result := ANo.Pai;
  while (Result <> nil) and (Result.Tipo <> tnInline) do
    Result := Result.Pai;
end;

function TAcaoFormBase.ArquivoDoAncestral(AArq: TArquivoMigrado;
  ANo: TNoFormulario): TArquivoMigrado;
var
  vInl, vRaiz: TNoFormulario;
  vPas, vPasAnc: TArquivoMigrado;
  vAnc: string;
begin
  Result := nil;
  vInl := NoInline(ANo);
  if vInl <> nil then
  begin
    vPasAnc := Indice.Arquivo(vInl.Classe);
    if vPasAnc <> nil then
      Result := FCtx.Conjunto.FormularioDe(vPasAnc);
    Exit;
  end;
  vRaiz := ANo;
  while vRaiz.Pai <> nil do
    vRaiz := vRaiz.Pai;
  if vRaiz.Tipo <> tnInherited then
    Exit;
  vPas := FCtx.Conjunto.UnidadeDe(AArq);
  if vPas = nil then
    Exit;
  vAnc := Indice.Ancestral(vRaiz.Classe);
  vPasAnc := Indice.Arquivo(vAnc);
  if vPasAnc <> nil then
    Result := FCtx.Conjunto.FormularioDe(vPasAnc);
end;

procedure TAcaoFormBase.Feito(AArq: TArquivoMigrado; ALinha: integer; const ATexto: string);
begin
  FCtx.Resultado.AdicionarFeito(FRegra.Id, AArq.Relativo, ALinha, ATexto);
end;

procedure TAcaoFormBase.Manual(AArq: TArquivoMigrado; ALinha: integer; const AProblema,
  ANome, AClasse, APropriedade, AValor, AComponente, ATrecho: string);
var
  vProblema, vFazer: string;
begin
  vFazer := TextoRegra(FRegra, 'manual', FCtx, ['arquivo', AArq.Relativo, 'linha',
    IntToStr(ALinha), 'nome', ANome, 'classe', AClasse, 'propriedade', APropriedade,
    'valor', AValor, 'componente', AComponente, 'unit', FRegra.Param('unit'),
    'alternativa', FRegra.Param('alternativa'), 'para', FRegra.Param('para')]);
  vProblema := AProblema;
  if vProblema = '' then
    vProblema := TextoRegra(FRegra, 'descricao', FCtx, ['nome', ANome, 'classe', AClasse,
      'propriedade', APropriedade, 'valor', AValor, 'arquivo', AArq.Relativo,
      'linha', IntToStr(ALinha)]);
  FCtx.Resultado.AdicionarManual(FRegra.Id, AArq.Relativo, ALinha, vProblema, vFazer,
    ATrecho, FRegra.Wiki);
end;

{ propriedade-renomear }

procedure TAcaoPropriedadeRenomear.Executar;
var
  vForms, vNos: TList;
  vInt, vNo: integer;
  vArq: TArquivoMigrado;
  vFrm: TFormulario;
  vProp: TPropriedadeForm;
  vObj: TNoFormulario;
begin
  vForms := TList.Create;
  vNos := TList.Create;
  try
    ListarFormularios(vForms);
    for vInt := 0 to vForms.Count - 1 do
    begin
      vArq := TArquivoMigrado(vForms[vInt]);
      vFrm := Formulario(vArq);
      if vFrm = nil then
        Continue;
      vNos.Clear;
      ColetarNos(vFrm.Raiz, vNos);
      for vNo := 0 to vNos.Count - 1 do
      begin
        vObj := TNoFormulario(vNos[vNo]);
        vProp := vObj.Propriedade(FRegra.Param('propriedade'));
        if (vProp = nil) or not ClasseCasa(FRegra.Param('classe'), vObj.Classe) then
          Continue;
        if vObj.Propriedade(FRegra.Param('para')) <> nil then
        begin
          Manual(vArq, vProp.LinhaInicio, Format(SProbDestinoExiste,
            [FRegra.Param('para'), vObj.Nome]), vObj.Nome, vObj.Classe, vProp.Nome,
            vProp.ValorBruto, '', '');
          Continue;
        end;
        vFrm.RenomearPropriedade(vProp, FRegra.Param('para'));
        Feito(vArq, vProp.LinhaInicio, Format(SFeitoRenomeada,
          [vObj.Nome, vProp.Nome, FRegra.Param('para')]));
      end;
    end;
  finally
    vNos.Free;
    vForms.Free;
  end;
  CodigoRenomearPropriedade(FRegra, FCtx);
end;

{ propriedade-remover }

procedure TAcaoPropriedadeRemover.Executar;
var
  vForms, vNos: TList;
  vInt, vNo, vP: integer;
  vArq: TArquivoMigrado;
  vFrm: TFormulario;
  vObj: TNoFormulario;
  vProp: TPropriedadeForm;
  vRemovidas, vLista: TStringList;
  vMapa: TStringList;
  vIdx, vK: integer;
  vOk: boolean;
begin
  vForms := TList.Create;
  vNos := TList.Create;
  vRemovidas := TStringList.Create;
  vLista := TStringList.Create;
  try
    vMapa := FRegra.Mapa('valores-descartaveis');
    ListarFormularios(vForms);
    for vInt := 0 to vForms.Count - 1 do
    begin
      vArq := TArquivoMigrado(vForms[vInt]);
      vFrm := Formulario(vArq);
      if vFrm = nil then
        Continue;
      vNos.Clear;
      ColetarNos(vFrm.Raiz, vNos);
      for vNo := 0 to vNos.Count - 1 do
      begin
        vObj := TNoFormulario(vNos[vNo]);
        if not ClasseCasa(FRegra.Param('classe'), vObj.Classe) then
          Continue;
        vRemovidas.Clear;
        for vP := 0 to FRegra.Lista('propriedades').Count - 1 do
        begin
          vProp := vObj.Propriedade(FRegra.Lista('propriedades')[vP]);
          if vProp = nil then
            Continue;
          vIdx := vMapa.IndexOfName(vProp.Nome);
          vOk := vIdx < 0;
          if not vOk then
          begin
            vLista.CommaText := vMapa.ValueFromIndex[vIdx];
            for vK := 0 to vLista.Count - 1 do
              if MesmoValor(vLista[vK], vProp.ValorBruto) then
                vOk := True;
          end;
          if vOk then
          begin
            vFrm.TirarPropriedade(vProp);
            vRemovidas.Add(vProp.Nome);
          end
          else
            Manual(vArq, vProp.LinhaInicio, Format(SProbDescartavel,
              [vProp.Nome, vObj.Nome, vProp.ValorBruto]), vObj.Nome, vObj.Classe,
              vProp.Nome, vProp.ValorBruto, '', '');
        end;
        if vRemovidas.Count > 0 then
          Feito(vArq, vObj.LinhaInicio, Format(SFeitoRemovidas,
            [vObj.Nome, StringReplace(vRemovidas.CommaText, ',', ', ', [rfReplaceAll])]));
      end;
    end;
  finally
    vLista.Free;
    vRemovidas.Free;
    vNos.Free;
    vForms.Free;
  end;
end;

{ valor-padrao-materializar }

/// Se um componente de AClasse já está ligado ao servidor (Server = nome): um formulário
/// da 2.0, em que o valor padrão pertence ao plugin e não ao servidor.
function JaTemComponenteLigado(ANos: TList; AServ: TNoFormulario; const AClasse: string): boolean;
var
  vInt: integer;
begin
  Result := False;
  for vInt := 0 to ANos.Count - 1 do
    if (AClasse <> '') and SameText(TNoFormulario(ANos[vInt]).Classe, AClasse) and
       SameText(Trim(TNoFormulario(ANos[vInt]).Valor('Server')), AServ.Nome) then
    begin
      Result := True;
      Exit;
    end;
end;

procedure TAcaoValorPadraoMaterializar.Executar;
var
  vForms, vNos: TList;
  vInt, vNo: integer;
  vArq: TArquivoMigrado;
  vFrm: TFormulario;
  vObj: TNoFormulario;
  vModo, vProp, vValor, vTxt: string;
begin
  vForms := TList.Create;
  vNos := TList.Create;
  try
    vModo := FRegra.Param('modo', 'escrever');
    vProp := FRegra.Param('propriedade');
    vValor := FRegra.Param('valor');
    ListarFormularios(vForms);
    for vInt := 0 to vForms.Count - 1 do
    begin
      vArq := TArquivoMigrado(vForms[vInt]);
      vFrm := Formulario(vArq);
      if vFrm = nil then
        Continue;
      vNos.Clear;
      ColetarNos(vFrm.Raiz, vNos);
      for vNo := 0 to vNos.Count - 1 do
      begin
        vObj := TNoFormulario(vNos[vNo]);
        if (vObj.Tipo = tnInherited) or (NoInline(vObj) <> nil) or
           (vObj.Propriedade(vProp) <> nil) or
           not ClasseCasa(FRegra.Param('classe'), vObj.Classe) or
           not Avaliar(FRegra.Condicao, vObj, vArq) or
           JaTemComponenteLigado(vNos, vObj, FRegra.Param('ja-migrado')) then
          Continue;
        if vModo = 'perguntar' then
          Manual(vArq, vObj.LinhaInicio, '', vObj.Nome, vObj.Classe, vProp, vValor, '', '')
        else if vModo = 'so-relatar' then
        begin
          vTxt := TextoRegra(FRegra, 'manual', FCtx, ['arquivo', vArq.Relativo, 'nome', vObj.Nome]);
          FCtx.Resultado.AdicionarComportamento(FRegra.Id, RotuloDoPasso(FCtx),
            TextoRegra(FRegra, 'descricao', FCtx, []), vTxt, FRegra.Wiki, FRegra.Topico);
        end
        else
        begin
          vFrm.InserirPropriedade(vObj, vProp + ' = ' + vValor);
          Feito(vArq, vObj.LinhaInicio, Format(SFeitoMaterializada, [vObj.Nome, vProp, vValor]));
          vTxt := TextoRegra(FRegra, 'comportamento', FCtx, ['nome', vObj.Nome]);
          if vTxt <> '' then
            FCtx.Resultado.AdicionarComportamento(FRegra.Id, RotuloDoPasso(FCtx), vTxt,
              '', FRegra.Wiki, FRegra.Topico);
        end;
      end;
    end;
  finally
    vNos.Free;
    vForms.Free;
  end;
end;

{ objeto-sem-equivalente }

procedure TAcaoFormBase.RemoverObjetoESeuCampo(AArq: TArquivoMigrado;
  AFrm: TFormulario; AObj: TNoFormulario; AVaiParaCodigo: boolean);
var
  vPas: TArquivoMigrado;
  vBytes, vBaixo, vAlvo: string;
  vPos, vIni, vFim: integer;
begin
  // the client an events object (ClientEvents) called through
  if Pos('clientevents', LowerCase(AObj.Classe)) > 0 then
    for vPos := 0 to AObj.PropriedadeCount - 1 do
      if (Pos('client', LowerCase(AObj.Propriedades[vPos].Nome)) > 0) and
         (Pos('.', AObj.Propriedades[vPos].Nome) = 0) and
         (Pos('events', LowerCase(AObj.Propriedades[vPos].Nome)) = 0) and
         (GEventosCliente.IndexOfName(AObj.Nome) < 0) then
      begin
        GEventosCliente.Add(AObj.Nome + '=' + Trim(AObj.Propriedades[vPos].ValorBruto));
        if AObj.Classe = 'TRALRESTDWClientEvents' then
          FCtx.Resultado.AdicionarComportamento('restdw2ral-sendevent', '', SSendEventRecusa, SSendEventRecusaFazer, FRegra.Wiki);
        // the route of the module that answers, without the bars around it
        vAlvo := AObj.Valor('ModuleRoute');
        vAlvo := Trim(Copy(vAlvo, 2, Length(vAlvo) - 2));
        while (vAlvo <> '') and (vAlvo[1] = '/') do
          Delete(vAlvo, 1, 1);
        while (vAlvo <> '') and (vAlvo[Length(vAlvo)] = '/') do
          SetLength(vAlvo, Length(vAlvo) - 1);
        if vAlvo <> '' then
          GEventosRota.Add(AObj.Nome + '=' + vAlvo);
      end;
  AFrm.TirarObjeto(AObj);
  // the methods that use it stay: the code creates it
  if not AVaiParaCodigo and (GObjetosRemovidos.IndexOf(AObj.Nome) < 0) then
    GObjetosRemovidos.Add(AObj.Nome);
  vPas := FCtx.Conjunto.UnidadeDe(AArq);
  if vPas = nil then
    Exit;
  vBytes := vPas.Texto.Bytes;
  vBaixo := LowerCase(vBytes);
  vAlvo := LowerCase(AObj.Nome);
  vPos := 1;
  while True do
  begin
    vPos := PosEx(vAlvo, vBaixo, vPos);
    if vPos = 0 then
      Exit;
    // a whole line: `  Name: TClass;`
    vIni := vPos;
    while (vIni > 1) and (vBytes[vIni - 1] in [' ', #9]) do
      Dec(vIni);
    if ((vIni = 1) or (vBytes[vIni - 1] = #10)) and
       (not (vBaixo[vPos + Length(vAlvo)] in ['a'..'z', '0'..'9', '_'])) then
    begin
      vFim := vPos + Length(vAlvo);
      while (vFim <= Length(vBytes)) and (vBytes[vFim] in [' ', #9]) do
        Inc(vFim);
      if (vFim <= Length(vBytes)) and (vBytes[vFim] = ':') then
      begin
        while (vFim <= Length(vBytes)) and not (vBytes[vFim] in [#10, ';']) do
          Inc(vFim);
        if (vFim <= Length(vBytes)) and (vBytes[vFim] = ';') then
        begin
          Inc(vFim);
          while (vFim <= Length(vBytes)) and (vBytes[vFim] in [' ', #9, #13]) do
            Inc(vFim);
          if (vFim <= Length(vBytes)) and (vBytes[vFim] = #10) then
            Inc(vFim);
          vPas.Texto.AdicionarEdicao(vIni, vFim - vIni, '');
          Exit;
        end;
      end;
    end;
    Inc(vPos);
  end;
end;

procedure TAcaoObjetoSemEquivalente.Executar;
var
  vForms, vNos: TList;
  vInt, vNo, vC: integer;
  vArq: TArquivoMigrado;
  vFrm: TFormulario;
  vObj: TNoFormulario;
  vTok: TListaTokens;
  vIdx: integer;
  vPai: TNoFormulario;
  vRemovidos: TList;
begin
  vForms := TList.Create;
  vNos := TList.Create;
  vRemovidos := TList.Create;
  try
    ListarFormularios(vForms);
    for vInt := 0 to vForms.Count - 1 do
    begin
      vArq := TArquivoMigrado(vForms[vInt]);
      vFrm := Formulario(vArq);
      if vFrm = nil then
        Continue;
      vNos.Clear;
      ColetarNos(vFrm.Raiz, vNos);
      for vNo := 0 to vNos.Count - 1 do
      begin
        vObj := TNoFormulario(vNos[vNo]);
        vPai := vObj.Pai;
        while (vPai <> nil) and (vRemovidos.IndexOf(vPai) < 0) do
          vPai := vPai.Pai;
        if vPai <> nil then
          Continue;  // it left the form with its parent
        for vC := 0 to FRegra.Lista('classes').Count - 1 do
          if GlobCasa(FRegra.Lista('classes')[vC], vObj.Classe) then
          begin
            // the class does not exist any more: the object leaves the form
            // and its field the unit, or neither would open or compile
            RemoverObjetoESeuCampo(vArq, vFrm, vObj);
            // the calls of a client events component go to the RAL client; the ones
            // that could not are listed where they are
            if GEventosCliente.IndexOfName(vObj.Nome) >= 0 then
              Feito(vArq, vObj.LinhaInicio, Format(SFeitoEventosCliente, [vObj.Nome,
                GEventosCliente.Values[vObj.Nome]]))
            else
              Manual(vArq, vObj.LinhaInicio, '', vObj.Classe, vObj.Classe, '', '', vObj.Nome, '');
            vRemovidos.Add(vObj);
            Break;
          end;
      end;
    end;
    vForms.Clear;
    if (taPas in TiposDaRegra(FRegra)) and (FRegra.Lista('identificadores').Count > 0) then
    begin
      FCtx.Conjunto.Listar([taPas], vForms);
      for vInt := 0 to vForms.Count - 1 do
      begin
        vArq := TArquivoMigrado(vForms[vInt]);
        vTok := TokenizarPascal(vArq.Texto.Bytes, vArq.Texto.InicioConteudo);
        try
          for vC := 0 to FRegra.Lista('identificadores').Count - 1 do
          begin
            vIdx := vTok.AcharIdentificador(FRegra.Lista('identificadores')[vC]);
            while vIdx >= 0 do
            begin
              // what is disabled was listed by who disabled it
              if not DentroDeDesativado(vArq, vTok[vIdx].Inicio) then
                Manual(vArq, vArq.Texto.LinhaDoOffset(vTok[vIdx].Inicio), '',
                  FRegra.Lista('identificadores')[vC], '', '', '', '', '');
              vIdx := vTok.AcharIdentificador(FRegra.Lista('identificadores')[vC], vIdx + 1);
            end;
          end;
        finally
          vTok.Free;
        end;
      end;
    end;
  finally
    vRemovidos.Free;
    vNos.Free;
    vForms.Free;
  end;
end;

{ propriedade-para-componente }

constructor TAcaoPropriedadeParaComponente.Create;
begin
  inherited Create;
  FNovos := TStringList.Create;
  FPosicoes := TStringList.Create;
end;

destructor TAcaoPropriedadeParaComponente.Destroy;
begin
  FNovos.Free;
  FPosicoes.Free;
  inherited Destroy;
end;

function TAcaoPropriedadeParaComponente.ExistentePlugin(AForm: TFormulario;
  AServ: TNoFormulario): TNoFormulario;
var
  vNos: TList;
  vInt: integer;
  vNo: TNoFormulario;
begin
  Result := nil;
  vNos := TList.Create;
  try
    ColetarNos(AForm.Raiz, vNos);
    for vInt := 0 to vNos.Count - 1 do
    begin
      vNo := TNoFormulario(vNos[vInt]);
      if SameText(vNo.Classe, FRegra.Param('componente')) and
         SameText(Trim(vNo.Valor(FRegra.Param('ligacao', 'Server'))), AServ.Nome) then
        Exit(vNo);
    end;
  finally
    vNos.Free;
  end;
end;

/// The names of ALista that the object has, in the order of the object
function TAcaoPropriedadeParaComponente.Presentes(ANo: TNoFormulario;
  ALista: TStrings): TStringList;
var
  vInt: integer;
begin
  Result := TStringList.Create;
  for vInt := 0 to ANo.PropriedadeCount - 1 do
    if ALista.IndexOf(ANo.Propriedades[vInt].Nome) >= 0 then
      Result.Add(ANo.Propriedades[vInt].Nome);
end;

procedure TAcaoPropriedadeParaComponente.RemoverPropriedades(ANo: TNoFormulario;
  AForm: TFormulario; ANomes: TStrings);
var
  vInt: integer;
  vProp: TPropriedadeForm;
begin
  for vInt := 0 to ANomes.Count - 1 do
  begin
    vProp := ANo.Propriedade(ANomes[vInt]);
    if vProp <> nil then
      AForm.TirarPropriedade(vProp);
  end;
end;

function TAcaoPropriedadeParaComponente.AncestralDoArquivo(AArq: TArquivoMigrado): TArquivoMigrado;
var
  vFrm: TFormulario;
begin
  Result := nil;
  vFrm := Formulario(AArq);
  if (vFrm <> nil) and (vFrm.RaizCount > 0) and (vFrm.Raiz.Tipo = tnInherited) then
    Result := ArquivoDoAncestral(AArq, vFrm.Raiz);
end;

function TAcaoPropriedadeParaComponente.Parentes(AA, AB: TArquivoMigrado): boolean;
var
  vX: TArquivoMigrado;
  vInt: integer;
begin
  if AA = AB then
    Exit(True);
  vX := AA;
  for vInt := 1 to 8 do
  begin
    if vX <> nil then
      vX := AncestralDoArquivo(vX);
    if (vX <> nil) and (vX = AB) then
      Exit(True);
  end;
  vX := AB;
  for vInt := 1 to 8 do
  begin
    if vX <> nil then
      vX := AncestralDoArquivo(vX);
    if (vX <> nil) and (vX = AA) then
      Exit(True);
  end;
  Result := False;
end;

function TAcaoPropriedadeParaComponente.NomeEmUso(AArq: TArquivoMigrado;
  const ANome: string): boolean;
var
  vForms: TList;
  vInt: integer;
  vFrm: TFormulario;
begin
  // os nomes criados nesta rodada valem so no formulario e nos parentes dele:
  // a IDE numera por formulario, e um projeto com 18 telas nao ganha RALCORSPlugin18
  for vInt := 0 to FNovos.Count - 1 do
    if SameText(FNovos[vInt], ANome) and
       Parentes(AArq, TArquivoMigrado(FNovos.Objects[vInt])) then
      Exit(True);
  Result := False;
  vForms := TList.Create;
  try
    FCtx.Conjunto.Listar([taForm], vForms);
    for vInt := 0 to vForms.Count - 1 do
      if Parentes(AArq, TArquivoMigrado(vForms[vInt])) then
      begin
        vFrm := Formulario(TArquivoMigrado(vForms[vInt]));
        if (vFrm <> nil) and (vFrm.AcharObjeto(ANome) <> nil) then
          Exit(True);
      end;
  finally
    vForms.Free;
  end;
end;

function TAcaoPropriedadeParaComponente.NomeLivre(AArq: TArquivoMigrado): string;
var
  vNum: integer;
begin
  vNum := 1;
  repeat
    Result := FRegra.Param('nome-base') + IntToStr(vNum);
    Inc(vNum);
  until not NomeEmUso(AArq, Result);
end;

function TAcaoPropriedadeParaComponente.Ocupado(APai: TNoFormulario; AX, AY: integer): boolean;
var
  vInt: integer;
  vFil: TNoFormulario;
begin
  Result := FPosicoes.IndexOf(IntToStr(PtrInt(APai)) + ',' + IntToStr(AX) + ',' + IntToStr(AY)) >= 0;
  if Result then
    Exit;
  for vInt := 0 to APai.FilhoCount - 1 do
  begin
    vFil := APai.Filhos[vInt];
    if (vFil.Propriedade('Width') <> nil) or (vFil.Propriedade('Height') <> nil) then
      Continue;
    if (Abs(StrToIntDef(Trim(vFil.Valor('Left')), 0) - AX) < FOLGA_POSICAO) and
       (Abs(StrToIntDef(Trim(vFil.Valor('Top')), 0) - AY) < FOLGA_POSICAO) then
      Exit(True);
  end;
end;

procedure TAcaoPropriedadeParaComponente.PosicaoLivre(AServ: TNoFormulario;
  out AX, AY: integer);
var
  vInt, vTop: integer;
begin
  AX := StrToIntDef(Trim(AServ.Valor('Left')), 0);
  vTop := StrToIntDef(Trim(AServ.Valor('Top')), 0);
  AY := vTop;
  for vInt := 1 to 500 do
  begin
    AY := vTop + vInt * PASSO_POSICAO;
    if not Ocupado(AServ.Pai, AX, AY) then
      Break;
  end;
  FPosicoes.Add(IntToStr(PtrInt(AServ.Pai)) + ',' + IntToStr(AX) + ',' + IntToStr(AY));
end;

/// The sibling after which the plugin goes: the server, or the last of the
/// plugins that follow it already linked to it
function TAcaoPropriedadeParaComponente.Ancora(AServ: TNoFormulario): TNoFormulario;
var
  vPai: TNoFormulario;
  vInt, vPos: integer;
begin
  Result := AServ;
  vPai := AServ.Pai;
  vPos := -1;
  for vInt := 0 to vPai.FilhoCount - 1 do
    if vPai.Filhos[vInt] = AServ then
      vPos := vInt;
  for vInt := vPos + 1 to vPai.FilhoCount - 1 do
    if SameText(Trim(vPai.Filhos[vInt].Valor(FRegra.Param('ligacao', 'Server'))), AServ.Nome) then
      Result := vPai.Filhos[vInt]
    else
      Break;
end;

function TAcaoPropriedadeParaComponente.TextoDoObjeto(ASrv: TNoFormulario;
  const ANome: string; AX, AY: integer; out AValor: string; out AAscii: boolean;
  AAnsi: boolean): string;
var
  vInt, vL: integer;
  vProp: TPropriedadeForm;
  vDest, vVal, vPrim: string;
  vLin: TStringList;
  vRecuo: integer;
begin
  AAscii := True;
  AValor := '';
  Result := 'object ' + ANome + ': ' + FRegra.Param('componente') + #10 + '  ' +
            FRegra.Param('ligacao', 'Server') + ' = ' + ASrv.Nome;
  for vInt := 0 to ASrv.PropriedadeCount - 1 do
  begin
    vProp := ASrv.Propriedades[vInt];
    vDest := FRegra.Mapa('mapeamento').Values[vProp.Nome];
    if (FRegra.Lista('propriedades').IndexOf(vProp.Nome) < 0) or (vDest = '') then
      Continue;
    if AValor = '' then
      AValor := vProp.ValorBruto;
    vVal := FRegra.Mapa('omitir-valores').Values[vDest];
    if (vVal <> '') and MesmoValor(vVal, vProp.ValorBruto) then
      Continue;
    if AAnsi and TemNaoAscii(vProp.ValorBruto) then
      AAscii := False;
    vLin := LinhasDoValor(vProp.ValorBruto);
    try
      vPrim := vLin[0];
      Result := Result + #10 + '  ' + vDest + ' = ' + vPrim;
      vRecuo := Length(vProp.Pai.Indentacao) + 2;
      for vL := 1 to vLin.Count - 1 do
        Result := Result + #10 + '  ' + Copy(vLin[vL], vRecuo + 1, MaxInt);
    finally
      vLin.Free;
    end;
  end;
  // values the plugin needs that no old property carried (rule "fixos")
  for vInt := 0 to FRegra.Mapa('fixos').Count - 1 do
    Result := Result + #10 + '  ' + FRegra.Mapa('fixos').Names[vInt] + ' = ' +
      FRegra.Mapa('fixos').ValueFromIndex[vInt];
  Result := Result + #10 + '  Left = ' + IntToStr(AX) + #10 + '  Top = ' + IntToStr(AY) +
            #10 + 'end';
end;

procedure TAcaoPropriedadeParaComponente.ConsumirOpcoes(ASrv: TNoFormulario;
  AForm: TFormulario; ACond: TCondicaoRegra; ARemovidas: TStrings);

  procedure Coletar(ACd: TCondicaoRegra; AProps, AOpcoes: TStrings);
  var
    vI: integer;
  begin
    if ACd = nil then
      Exit;
    if (ACd.Tipo = tcSetContem) and not ACd.Negar then
    begin
      AProps.Add(ACd.Propriedade);
      AOpcoes.Add(ACd.Opcao);
    end;
    for vI := 0 to ACd.FilhoCount - 1 do
      Coletar(ACd.Filhos[vI], AProps, AOpcoes);
  end;

var
  vProps, vOpcoes, vValores: TStringList;
  vInt, vIdx: integer;
  vProp: TPropriedadeForm;
  vVal: string;
begin
  vProps := TStringList.Create;
  vOpcoes := TStringList.Create;
  vValores := TStringList.Create;
  try
    Coletar(ACond, vProps, vOpcoes);
    for vInt := 0 to vProps.Count - 1 do
    begin
      vProp := ASrv.Propriedade(vProps[vInt]);
      if (vProp = nil) or (ARemovidas.IndexOf(vProp.Nome) >= 0) then
        Continue;
      vIdx := vValores.IndexOfName(vProp.Nome);
      if vIdx >= 0 then
        vVal := vValores.ValueFromIndex[vIdx]
      else
        vVal := vProp.ValorBruto;
      if ConjuntoContem(vVal, vOpcoes[vInt]) then
        vVal := ConjuntoSem(vVal, vOpcoes[vInt]);
      vValores.Values[vProp.Nome] := vVal;
    end;
    for vInt := 0 to vValores.Count - 1 do
    begin
      vProp := ASrv.Propriedade(vValores.Names[vInt]);
      if not MesmoValor(vProp.ValorBruto, vValores.ValueFromIndex[vInt]) then
        AForm.TrocarValor(vProp, vValores.ValueFromIndex[vInt]);
    end;
  finally
    vValores.Free;
    vOpcoes.Free;
    vProps.Free;
  end;
end;

procedure TAcaoPropriedadeParaComponente.EditarPas(AArq: TArquivoMigrado;
  ASrv, AAncora: TNoFormulario; const ANome: string);
var
  vPas: TArquivoMigrado;
  vTok: TListaTokens;
  vRaiz: TNoFormulario;
  vIni, vFim, vFim2, vLinha, vL, vSec, vInt: integer;
  vNomes: TStringList;
  vIndent, vCampo: string;
begin
  vPas := FCtx.Conjunto.UnidadeDe(AArq);
  vCampo := ANome + ': ' + FRegra.Param('componente') + ';';
  if vPas = nil then
  begin
    Manual(AArq, ASrv.LinhaInicio, Format(SProbSemUnit, [AArq.Relativo]), ASrv.Nome,
      FRegra.Param('componente'), '', '', ANome, vCampo);
    Exit;
  end;
  vRaiz := ASrv;
  while vRaiz.Pai <> nil do
    vRaiz := vRaiz.Pai;
  vTok := TokenizarPascal(vPas.Texto.Bytes, vPas.Texto.InicioConteudo);
  vNomes := TStringList.Create;
  try
    if not AcharCorpoClasse(vTok, vRaiz.Classe, vIni, vFim) then
    begin
      Manual(AArq, ASrv.LinhaInicio, Format(SProbSemClasse, [vRaiz.Classe]), ASrv.Nome,
        FRegra.Param('componente'), '', '', ANome, vCampo);
      Exit;
    end;
    vNomes.Add(ASrv.Nome);
    vInt := 0;
    while (vInt < ASrv.Pai.FilhoCount) and (ASrv.Pai.Filhos[vInt] <> ASrv) do
      Inc(vInt);
    for vInt := vInt + 1 to ASrv.Pai.FilhoCount - 1 do
    begin
      vNomes.Add(ASrv.Pai.Filhos[vInt].Nome);
      if ASrv.Pai.Filhos[vInt] = AAncora then
        Break;
    end;
    vLinha := -1;
    vIndent := '';
    for vInt := 0 to vNomes.Count - 1 do
    begin
      vFim2 := AcharCampo(vTok, vIni, vFim, vNomes[vInt], False);
      if vFim2 >= 0 then
      begin
        vL := vPas.Texto.LinhaDoOffset(vTok[vFim2].Inicio);
        if vL > vLinha then
          vLinha := vL;
        if vIndent = '' then
          vIndent := vPas.Texto.Indentacao(vL);
      end;
    end;
    if vLinha >= 0 then
      vLinha := vLinha + 1
    else
    begin
      vSec := AcharPrimeiraSecao(vTok, vIni, vFim);
      vLinha := vPas.Texto.LinhaDoOffset(vTok[vSec].Inicio);
      vIndent := vPas.Texto.Indentacao(vPas.Texto.LinhaDoOffset(vTok[vIni].Inicio)) + '    ';
    end;
    vPas.Texto.InserirAntesDaLinha(vLinha, vIndent + vCampo);
    Feito(vPas, vLinha, Format(SFeitoCampo, [ANome, FRegra.Param('componente')]));
  finally
    vNomes.Free;
    vTok.Free;
  end;
  AcrescentarUses(vPas, FRegra.Param('unit'));
end;

/// Whether a data module of the project has OnGetToken, which RALMigRDWAuth links
procedure TAcaoPropriedadeParaComponente.Criar(AArq: TArquivoMigrado; AForm: TFormulario;
  ASrv: TNoFormulario; ANomesRemover: TStringList);
var
  vNome, vTexto, vValor, vTxt: string;
  vX, vY: integer;
  vAscii: boolean;
  vAnc: TNoFormulario;
begin
  vNome := NomeLivre(AArq);
  PosicaoLivre(ASrv, vX, vY);
  vTexto := TextoDoObjeto(ASrv, vNome, vX, vY, vValor, vAscii,
    AArq.Texto.Codificacao = cdAnsi);
  if not vAscii then
  begin
    Manual(AArq, ASrv.LinhaInicio, Format(SProbAnsi, [ASrv.Nome]), ASrv.Nome,
      ASrv.Classe, '', vValor, vNome, '');
    Exit;
  end;
  FNovos.AddObject(vNome, AArq);
  vAnc := Ancora(ASrv);
  AForm.InserirObjeto(ASrv.Pai, vAnc, vTexto);
  RemoverPropriedades(ASrv, AForm, ANomesRemover);
  ConsumirOpcoes(ASrv, AForm, FRegra.CriarQuando, ANomesRemover);
  Feito(AArq, ASrv.LinhaInicio, Format(SFeitoCriado,
    [vNome, FRegra.Param('componente'), ASrv.Nome]));
  if ANomesRemover.Count > 0 then
    Feito(AArq, ASrv.LinhaInicio, Format(SFeitoRemovidas, [ASrv.Nome,
      StringReplace(ANomesRemover.CommaText, ',', ', ', [rfReplaceAll])]));
  vTxt := TextoRegra(FRegra, 'comportamento', FCtx, ['nome', ASrv.Nome, 'componente', vNome]);
  if vTxt <> '' then
    FCtx.Resultado.AdicionarComportamento(FRegra.Id, RotuloDoPasso(FCtx), vTxt, '', FRegra.Wiki,
      FRegra.Topico);
  if SameText(FRegra.Param('componente'), 'TRALServerJWTAuth') and not TemLoginDeToken(FCtx) then
    Manual(AArq, ASrv.LinhaInicio, Format(SProbSemAutenticacao, [ASrv.Nome]), ASrv.Nome, ASrv.Classe, '', '', vNome, '');
  if SameText(FRegra.Param('componente'), 'TRALServerJWTAuth') and ServidorDeModuloWeb(ASrv.Classe) and
     (Pos('SignSecretKey = ', vTexto) = 0) then
    Manual(AArq, ASrv.LinhaInicio, Format(SProbChaveCGI, [ASrv.Nome, vNome]), ASrv.Nome, ASrv.Classe, '', '', vNome, '');
  if taPas in TiposDaRegra(FRegra) then
    EditarPas(AArq, ASrv, vAnc, vNome);
end;

{ The code sets `Server.<param> :=` while the form carries nothing that was converted: what the code
  chose at run time is not known here, so the server must not end up open. Only when no
  authentication plugin is linked to it yet. }

procedure TAcaoPropriedadeParaComponente.TratarServidor(AArq: TArquivoMigrado;
  AForm: TFormulario; ASrv: TNoFormulario);
var
  vPres, vDesc, vRemover: TStringList;
  vInt: integer;
begin
  vPres := Presentes(ASrv, FRegra.Lista('propriedades'));
  vDesc := Presentes(ASrv, FRegra.Lista('descartar'));
  vRemover := TStringList.Create;
  vRemover.Sorted := True;
  vRemover.Duplicates := dupIgnore;
  try
    for vInt := 0 to vDesc.Count - 1 do
      vRemover.Add(vDesc[vInt]);
    if ExistentePlugin(AForm, ASrv) <> nil then
    begin
      if vPres.Count > 0 then
        Manual(AArq, ASrv.LinhaInicio, Format(SProbPluginExiste,
          [ASrv.Nome, FRegra.Param('componente')]), ASrv.Nome, ASrv.Classe, '', '', '', '');
    end
    else if (FRegra.CriarQuando = nil) or Avaliar(FRegra.CriarQuando, ASrv, AArq) then
    begin
      for vInt := 0 to vPres.Count - 1 do
        vRemover.Add(vPres[vInt]);
      Criar(AArq, AForm, ASrv, vRemover);
      Exit;
    end;
    if vRemover.Count > 0 then
    begin
      RemoverPropriedades(ASrv, AForm, vRemover);
      Feito(AArq, ASrv.LinhaInicio, Format(SFeitoRemovidas, [ASrv.Nome,
        StringReplace(vRemover.CommaText, ',', ', ', [rfReplaceAll])]));
    end;
  finally
    vRemover.Free;
    vDesc.Free;
    vPres.Free;
  end;
end;

procedure TAcaoPropriedadeParaComponente.TratarDelegado(AArq: TArquivoMigrado;
  AForm: TFormulario; ASrv: TNoFormulario);
var
  vPres, vDesc, vTodos: TStringList;
  vAnc: TArquivoMigrado;
  vAncForm: TFormulario;
  vAncNo: TNoFormulario;
  vInt: integer;
begin
  vPres := Presentes(ASrv, FRegra.Lista('propriedades'));
  vDesc := Presentes(ASrv, FRegra.Lista('descartar'));
  vTodos := TStringList.Create;
  vTodos.Sorted := True;
  vTodos.Duplicates := dupIgnore;
  try
    vTodos.AddStrings(vPres);
    vTodos.AddStrings(vDesc);
    if vTodos.Count = 0 then
      Exit;
    vAnc := ArquivoDoAncestral(AArq, ASrv);
    if vAnc = nil then
    begin
      Manual(AArq, ASrv.LinhaInicio, Format(SProbSemAncestral, [AArq.Relativo]),
        ASrv.Nome, ASrv.Classe, '', '', '', '');
      Exit;
    end;
    vAncForm := Formulario(vAnc);
    vAncNo := nil;
    if vAncForm <> nil then
      vAncNo := vAncForm.AcharObjeto(ASrv.Nome);
    for vInt := 0 to vPres.Count - 1 do
      if (vAncNo = nil) or not MesmoValor(vAncNo.Valor(vPres[vInt]), ASrv.Valor(vPres[vInt])) then
        Manual(AArq, ASrv.LinhaInicio, Format(SProbValorDiferente,
          [ASrv.Nome, vPres[vInt], ASrv.Valor(vPres[vInt])]), ASrv.Nome, ASrv.Classe,
          vPres[vInt], ASrv.Valor(vPres[vInt]), '', '');
    RemoverPropriedades(ASrv, AForm, vTodos);
    Feito(AArq, ASrv.LinhaInicio, Format(SFeitoRemovidas, [ASrv.Nome,
      StringReplace(vTodos.CommaText, ',', ', ', [rfReplaceAll])]));
  finally
    vTodos.Free;
    vDesc.Free;
    vPres.Free;
  end;
end;

procedure TAcaoPropriedadeParaComponente.Executar;
var
  vForms, vNos: TList;
  vInt, vNo: integer;
  vArq: TArquivoMigrado;
  vFrm: TFormulario;
  vObj: TNoFormulario;
  vTemProp: boolean;
  vPres: TStringList;
begin
  FNovos.Clear;
  FPosicoes.Clear;
  vForms := TList.Create;
  vNos := TList.Create;
  try
    ListarFormularios(vForms);
    for vInt := 0 to vForms.Count - 1 do
    begin
      vArq := TArquivoMigrado(vForms[vInt]);
      vFrm := Formulario(vArq);
      if (vFrm = nil) or (vFrm.RaizCount = 0) then
        Continue;
      vNos.Clear;
      ColetarNos(vFrm.Raiz, vNos);
      for vNo := 0 to vNos.Count - 1 do
      begin
        vObj := TNoFormulario(vNos[vNo]);
        if not ClasseCasa(FRegra.Param('classe-dona'), vObj.Classe) then
        begin
          vPres := Presentes(vObj, FRegra.Lista('propriedades'));
          vTemProp := (vPres.Count > 0) and not ClasseConhecida(vObj.Classe) and
                      (Pos('client', LowerCase(vObj.Classe)) = 0) and (Pos('database', LowerCase(vObj.Classe)) = 0) and
                      (Indice.Ancestral(vObj.Classe) = '');
          vPres.Free;
          if vTemProp then
            Manual(vArq, vObj.LinhaInicio, Format(SProbClasseNaoProvada,
              [vObj.Classe, vObj.Nome]), vObj.Nome, vObj.Classe, '', '', '', '');
          Continue;
        end;
        if (FRegra.Condicao <> nil) and not Avaliar(FRegra.Condicao, vObj, vArq) then
          Continue;
        if (vObj.Tipo = tnInherited) or (NoInline(vObj) <> nil) then
          TratarDelegado(vArq, vFrm, vObj)
        else
          TratarServidor(vArq, vFrm, vObj);
      end;
    end;
  finally
    vNos.Free;
    vForms.Free;
  end;
  CodigoPluginEmCodigo(FRegra, FCtx);
end;

{ TAcaoClasseSubstituir }

/// Items of a collection value (`<` item ... end>): the properties at the
/// first level of each item as Name=Value lines (nested collections skipped).
{ 'a' + 'b' of two quoted literals: one literal when both are plain }
function JuntarLiterais(const A, B: string): string;
begin
  if A = '' then
    Exit(B);
  if B = '' then
    Exit(A);
  if (A[Length(A)] = #39) and (B[1] = #39) then
    Result := Copy(A, 1, Length(A) - 1) + Copy(B, 2, MaxInt)
  else
    Result := A + ' + ' + B;
end;

/// The items of a collection as Name=Value lists. The parameters an item declares
/// (a collection inside it) come as lines `@param=<literal>`, in order, the literal
/// being 'name', 'name|alias' or 'name=default'
procedure LerItensColecao(const AValor: string; AItens: TObjectList);
var
  vLinhas, vItem: TStringList;
  i, vProf, vIgual: integer;
  vL, vNome, vValor, vParam, vAlias, vPadrao: string;

  procedure FecharParam;
  begin
    if (vParam <> '') and (vItem <> nil) then
    begin
      if (vAlias <> '') and not SameText(vAlias, vParam) and (vAlias <> #39#39) then
        vParam := JuntarLiterais(JuntarLiterais(vParam, #39 + '|' + #39), vAlias);
      if (vPadrao <> '') and (vPadrao <> #39#39) and (vPadrao[1] in [#39, '#']) then
        vParam := JuntarLiterais(JuntarLiterais(vParam, #39 + '=' + #39), vPadrao);
      vItem.Add('@param=' + vParam);
    end;
    vParam := '';
    vAlias := '';
    vPadrao := '';
  end;

begin
  vLinhas := TStringList.Create;
  try
    vLinhas.Text := StringReplace(AValor, #13#10, #10, [rfReplaceAll]);
    vProf := 0;
    vItem := nil;
    vParam := '';
    vAlias := '';
    vPadrao := '';
    for i := 0 to vLinhas.Count - 1 do
    begin
      vL := Trim(vLinhas[i]);
      if SameText(vL, 'item') then
      begin
        Inc(vProf);
        if vProf = 1 then
        begin
          vItem := TStringList.Create;
          AItens.Add(vItem);
        end;
        Continue;
      end;
      if (SameText(vL, 'end') or SameText(vL, 'end>')) and (vProf > 0) then
      begin
        if vProf = 2 then
          FecharParam;
        Dec(vProf);
        Continue;
      end;
      vIgual := Pos(' = ', vL);
      if (vIgual = 0) or (vItem = nil) then
        Continue;
      vNome := Copy(vL, 1, vIgual - 1);
      vValor := Copy(vL, vIgual + 3, MaxInt);
      if vProf = 2 then
      begin
        if SameText(vNome, 'ParamName') then
          vParam := vValor
        else if SameText(vNome, 'Alias') then
          vAlias := vValor
        else if SameText(vNome, 'DefaultValue') then
          vPadrao := vValor;
      end
      else if (vProf = 1) and ((Pos('.', vNome) = 0) or (Pos('Routes.', vNome) = 1)) then
        vItem.Add(vNome + '=' + vValor);
    end;
  finally
    vLinhas.Free;
  end;
end;

const
  /// Method of an RDW route -> TRALMethod
  CMetodosRota: array[0..5, 0..1] of string = (('Get', 'amGET'), ('Post', 'amPOST'),
    ('Put', 'amPUT'), ('Patch', 'amPATCH'), ('Delete', 'amDELETE'), ('Option', 'amOPTIONS'));

/// The methods an event answers (AMetodos) and the ones that need no authentication
/// (APublicos), as the elements of a TRALMethods set; '' is every one in the first
/// and none in the second
procedure MetodosDoEvento(AItem: TStringList; out AMetodos, APublicos: string);
var
  i: integer;
  vRotas, vNome: string;
  vPorMetodo, vTodas: boolean;

  procedure Juntar(var ALista: string; const AValor: string);
  begin
    if ALista <> '' then
      ALista := ALista + ', ';
    ALista := ALista + AValor;
  end;

begin
  AMetodos := '';
  APublicos := '';
  // 1.4: Routes = [crGet, crPost] and one NeedAuthorization
  vRotas := LowerCase(StringReplace(AItem.Values['Routes'], ' ', '', [rfReplaceAll]));
  if (vRotas <> '') and (vRotas <> '[]') and (Pos('crall', vRotas) = 0) then
    for i := 0 to High(CMetodosRota) do
      if (Pos('cr' + LowerCase(CMetodosRota[i, 0]) + ',', vRotas) > 0) or
         (Pos('cr' + LowerCase(CMetodosRota[i, 0]) + ']', vRotas) > 0) then
        Juntar(AMetodos, CMetodosRota[i, 1]);
  if SameText(Trim(AItem.Values['NeedAuthorization']), 'False') then
    APublicos := 'amALL';
  // 2.1: Routes.Get.Active, Routes.Get.NeedAuthorization
  vPorMetodo := False;
  for i := 0 to High(CMetodosRota) do
    if SameText(AItem.Values['Routes.' + CMetodosRota[i, 0] + '.Active'], 'True') then
      vPorMetodo := True;
  vTodas := not SameText(AItem.Values['Routes.All.Active'], 'False');
  if SameText(AItem.Values['Routes.All.NeedAuthorization'], 'False') and vTodas then
    APublicos := 'amALL';
  if vPorMetodo and not vTodas then
    for i := 0 to High(CMetodosRota) do
    begin
      vNome := 'Routes.' + CMetodosRota[i, 0];
      if not SameText(AItem.Values[vNome + '.Active'], 'True') then
        Continue;
      Juntar(AMetodos, CMetodosRota[i, 1]);
      if SameText(AItem.Values[vNome + '.NeedAuthorization'], 'False') then
        Juntar(APublicos, CMetodosRota[i, 1]);
    end;
  // an event with no method on never answered
  if (AMetodos = '') and not vTodas then
    AMetodos := '-';
  // the browser's preflight reaches the route too
  if (AMetodos <> '') and (AMetodos <> '-') and (Pos('amOPTIONS', AMetodos) = 0) then
    Juntar(AMetodos, 'amOPTIONS');
end;

/// Offset of the line that closes the declaration of AClasse (its `end;`), 0 if
/// the declaration is not in the text
function FimDaDeclaracao(const ABytes, AClasse: string): integer;
var
  vBaixo: string;
  vPos, vLinha, vFim: integer;
  vTxt: string;
begin
  Result := 0;
  vBaixo := LowerCase(ABytes);
  vPos := Pos(LowerCase(AClasse) + ' = class', vBaixo);
  if vPos = 0 then
    Exit;
  vLinha := vPos;
  while vLinha <= Length(ABytes) do
  begin
    while (vLinha <= Length(ABytes)) and (ABytes[vLinha] <> #10) do
      Inc(vLinha);
    Inc(vLinha);
    if vLinha > Length(ABytes) then
      Exit;
    vFim := vLinha;
    while (vFim <= Length(ABytes)) and not (ABytes[vFim] in [#10, #13]) do
      Inc(vFim);
    vTxt := LowerCase(Trim(Copy(ABytes, vLinha, vFim - vLinha)));
    if vTxt = 'end;' then
      Exit(vLinha);
  end;
end;

/// Offset where the new routine goes: before initialization/finalization or
/// the closing `end.`
function PontoDaImplementacao(const ABytes: string): integer;
var
  vBaixo: string;
  vPos, vMenor: integer;
begin
  vBaixo := LowerCase(ABytes);
  vMenor := 0;
  vPos := Pos(#10 + 'initialization', vBaixo);
  if vPos > 0 then
    vMenor := vPos + 1;
  vPos := Pos(#10 + 'finalization', vBaixo);
  if (vPos > 0) and ((vMenor = 0) or (vPos + 1 < vMenor)) then
    vMenor := vPos + 1;
  if vMenor = 0 then
  begin
    vPos := Length(vBaixo);
    while (vPos > 0) and (Copy(vBaixo, vPos, 5) <> #10 + 'end.') do
      Dec(vPos);
    if vPos > 0 then
      vMenor := vPos + 1;
  end;
  Result := vMenor;
end;

/// First of the property names that exists in the object; '' when none
function PrimeiraPresente(AObj: TNoFormulario; ANomes: TStrings): string;
var
  vInt: integer;
begin
  Result := '';
  for vInt := 0 to ANomes.Count - 1 do
    if AObj.Propriedade(ANomes[vInt]) <> nil then
      Exit(ANomes[vInt]);
end;

/// True when the text of the class (from its declaration up to AFim) has a field
/// `ANome: ...` at the start of a line
function ClasseTemCampo(const ABytes, AClasse: string; AFim: integer; const ANome: string): boolean;
var
  vBaixo, vAlvo: string;
  vPos, vIni, vFimNome, vComeco: integer;
begin
  Result := False;
  vBaixo := LowerCase(Copy(ABytes, 1, AFim));
  vAlvo := LowerCase(ANome);
  vComeco := Pos(LowerCase(AClasse) + ' = class', vBaixo);
  if vComeco = 0 then
    vComeco := 1;
  vPos := vComeco;
  while True do
  begin
    vPos := PosEx(vAlvo, vBaixo, vPos);
    if vPos = 0 then
      Exit;
    vIni := vPos;
    while (vIni > 1) and (vBaixo[vIni - 1] in [' ', #9]) do
      Dec(vIni);
    vFimNome := vPos + Length(vAlvo);
    while (vFimNome <= Length(vBaixo)) and (vBaixo[vFimNome] in [' ', #9]) do
      Inc(vFimNome);
    if ((vIni = 1) or (vBaixo[vIni - 1] = #10)) and (vFimNome <= Length(vBaixo)) and
       (vBaixo[vFimNome] = ':') and (vFimNome > vPos + Length(vAlvo) - 1) then
      Exit(True);
    Inc(vPos);
  end;
end;

function AcrescentarMetodo(APas: TArquivoMigrado; const AClasse, ADeclaracao, ACorpo: string): boolean;
var
  vBytes, vBaixo, vRecuo, vLinha, vTexto: string;
  vFimDecl, vPonto, vIni, vFim, vP: integer;
  vPublica: boolean;
begin
  vBytes := APas.Texto.Bytes;
  vFimDecl := FimDaDeclaracao(vBytes, AClasse);
  vPonto := PontoDaImplementacao(vBytes);
  Result := (vFimDecl > 0) and (vPonto > 0);
  if not Result then
    Exit;
  vFim := vFimDecl;
  while (vFim <= Length(vBytes)) and (vBytes[vFim] in [' ', #9]) do
    Inc(vFim);
  vRecuo := Copy(vBytes, vFimDecl, vFim - vFimDecl);
  // the last visibility section of the class
  vPublica := False;
  vBaixo := LowerCase(vBytes);
  vIni := Pos(LowerCase(AClasse) + ' = class', vBaixo);
  vP := vFimDecl - 1;
  while vP > vIni do
  begin
    vFim := vP;
    while (vP > vIni) and (vBaixo[vP - 1] <> #10) do
      Dec(vP);
    vLinha := Trim(Copy(vBaixo, vP, vFim - vP + 1));
    if (Pos('private', vLinha) = 1) or (Pos('protected', vLinha) = 1) or
       (Pos('published', vLinha) = 1) or (Pos('strict', vLinha) = 1) then
      Break;
    if Pos('public', vLinha) = 1 then
    begin
      vPublica := True;
      Break;
    end;
    Dec(vP);
  end;
  vTexto := vRecuo + '  ' + ADeclaracao + #10;
  if not vPublica then
    vTexto := vRecuo + 'public' + #10 + vTexto;
  APas.Texto.AdicionarEdicao(vFimDecl, 0, APas.Texto.NormalizarFimDeLinha(vTexto));
  APas.Texto.AdicionarEdicao(vPonto, 0, APas.Texto.NormalizarFimDeLinha(ACorpo + #10));
end;

procedure TAcaoClasseSubstituir.DeclararCampoNoForm(AArq: TArquivoMigrado; AFrm: TFormulario;
  const ANome, ATipo: string);
var
  vPas: TArquivoMigrado;
  vBytes, vRecuo: string;
  vFimDecl: integer;
begin
  vPas := FCtx.Conjunto.UnidadeDe(AArq);
  if (vPas = nil) or (AFrm.RaizCount = 0) then
    Exit;
  vBytes := vPas.Texto.Bytes;
  vFimDecl := FimDaDeclaracao(vBytes, AFrm.Raiz.Classe);
  if (vFimDecl <= 0) or ClasseTemCampo(vBytes, AFrm.Raiz.Classe, vFimDecl, ANome) then
    Exit;
  vRecuo := '';
  while (vFimDecl + Length(vRecuo) <= Length(vBytes)) and (vBytes[vFimDecl + Length(vRecuo)] in [' ', #9]) do
    vRecuo := vRecuo + vBytes[vFimDecl + Length(vRecuo)];
  vPas.Texto.AdicionarEdicao(vFimDecl, 0, vPas.Texto.NormalizarFimDeLinha(
    vRecuo + 'published' + #10 + vRecuo + '  ' + ANome + ': ' + ATipo + ';' + #10));
end;

function TAcaoClasseSubstituir.TokenParaPlugin(AArq: TArquivoMigrado; AFrm: TFormulario;
  AObj: TNoFormulario): string;
const
  COpcoes = 'AuthenticationOptions.OptionParams.';
var
  vEvento, vOpcao, vRota, vTexto: string;
  vPas: TArquivoMigrado;
begin
  Result := '';
  vOpcao := AObj.Valor('AuthenticationOptions.AuthorizationOption');
  vEvento := Trim(AObj.Valor('OnBeforeGetToken'));
  if (vEvento = '') and not SameText(vOpcao, 'rdwAOBearer') and not SameText(vOpcao, 'rdwAOToken') then
    Exit;
  vRota := AObj.Valor(COpcoes + 'GetTokenEvent');
  if (vRota = '') or (vRota = #39#39) then
    vRota := #39 + 'GetToken' + #39;
  Result := AObj.Nome + FRegra.Param('url-cliente') + 'Token';
  vTexto := 'object ' + Result + ': TRALClientJWTAuth' + #10 + '  Route = ' + vRota + #10;
  if SameText(AObj.Valor(COpcoes + 'AutoGetToken'), 'False') then
    vTexto := vTexto + '  AutoGetToken = False' + #10;
  if vEvento <> '' then
    vTexto := vTexto + '  OnBeforeGetToken = ' + vEvento + #10;
  AFrm.InserirObjeto(AObj.Pai, AObj, vTexto + 'end');
  vPas := FCtx.Conjunto.UnidadeDe(AArq);
  if vPas <> nil then
    AcrescentarUses(vPas, 'RALAuthentication');
  DeclararCampoNoForm(AArq, AFrm, Result, 'TRALClientJWTAuth');
  Feito(AArq, AObj.LinhaInicio, Format(SFeitoAutenticacao, [AObj.Nome, Result, 'TRALClientJWTAuth']));
end;

function TAcaoClasseSubstituir.AutenticacaoParaPlugin(AArq: TArquivoMigrado; AFrm: TFormulario;
  AObj: TNoFormulario): string;
var
  vUser, vSenha, vNome, vTexto: string;
  vPas: TArquivoMigrado;
begin
  // it stays on the form even when another login is on: the code may choose it later
  Result := TokenParaPlugin(AArq, AFrm, AObj);
  if SameText(AObj.Valor('AuthenticationOptions.AuthorizationOption'), 'rdwAOBearer') or
     SameText(AObj.Valor('AuthenticationOptions.AuthorizationOption'), 'rdwAOToken') then
  begin
    FAutenticacaoFeita := True;
    Exit;
  end;
  Result := '';
  if SameText(AObj.Valor('AuthenticationOptions.AuthorizationOption'), 'rdwAOBasic') then
  begin
    vUser := AObj.Valor('AuthenticationOptions.OptionParams.Username');
    vSenha := AObj.Valor('AuthenticationOptions.OptionParams.Password');
  end
  else
  begin
    // the older versions kept them in properties of the component itself
    if AObj.Propriedade('AuthenticationOptions.AuthorizationOption') <> nil then
      Exit;
    vUser := AObj.Valor(PrimeiraPresente(AObj, FRegra.Lista('auth-usuario')));
    vSenha := AObj.Valor(PrimeiraPresente(AObj, FRegra.Lista('auth-senha')));
    if (vUser = '') or (vUser = #39#39) then
      Exit;
  end;
  vNome := AObj.Nome + 'Auth';
  vTexto := 'object ' + vNome + ': TRALClientBasicAuth' + #10;
  if vUser <> '' then
    vTexto := vTexto + '  UserName = ' + vUser + #10;
  if vSenha <> '' then
    vTexto := vTexto + '  Password = ' + vSenha + #10;
  vTexto := vTexto + 'end';
  AFrm.InserirObjeto(AObj.Pai, AObj, vTexto);
  vPas := FCtx.Conjunto.UnidadeDe(AArq);
  if vPas <> nil then
    AcrescentarUses(vPas, 'RALAuthentication');
  DeclararCampoNoForm(AArq, AFrm, vNome, 'TRALClientBasicAuth');
  FAutenticacaoFeita := True;
  Result := vNome;
  Feito(AArq, AObj.LinhaInicio, Format(SFeitoAutenticacao, [AObj.Nome, vNome, 'TRALClientBasicAuth']));
end;

function TAcaoClasseSubstituir.AcharNoProjeto(AFrm: TFormulario; const ANome: string): TNoFormulario;
var
  vForms: TList;
  vInt, vPonto: integer;
  vFrm: TFormulario;
begin
  Result := nil;
  vPonto := Pos('.', ANome);
  if ANome = '' then
    Exit;
  if vPonto = 0 then
    Exit(AFrm.AcharObjeto(ANome));
  vForms := TList.Create;
  try
    ListarFormularios(vForms);
    for vInt := 0 to vForms.Count - 1 do
    begin
      vFrm := Formulario(TArquivoMigrado(vForms[vInt]));
      if (vFrm <> nil) and (vFrm.RaizCount > 0) and SameText(vFrm.Raiz.Nome, Copy(ANome, 1, vPonto - 1)) then
        Result := vFrm.AcharObjeto(Copy(ANome, vPonto + 1, MaxInt));
      if Result <> nil then
        Exit;
    end;
  finally
    vForms.Free;
  end;
end;

{ the lines of a string list of the form, ( 'a' 'b' ), as one Pascal expression }
function TextoDaLista(const AValor: string): string;
var
  vLinhas: TStringList;
  vLinha: string;
  vInt: integer;
begin
  Result := '';
  vLinhas := LinhasDoValor(Copy(AValor, 2, Length(AValor) - 2));
  try
    for vInt := 0 to vLinhas.Count - 1 do
    begin
      vLinha := Trim(vLinhas[vInt]);
      if vLinha = '' then
        Continue;
      if Result = '' then
        Result := vLinha
      else if Result[Length(Result)] = '+' then
        // a long line goes on in the next one
        Result := Result + ' ' + vLinha
      else
        Result := Result + ' + sLineBreak + ' + vLinha;
    end;
  finally
    FreeAndNil(vLinhas);
  end;
  if Result = '' then
    Result := '''''';
end;

procedure TAcaoClasseSubstituir.PropriedadeEmCodigo(AArq: TArquivoMigrado; AObj: TNoFormulario;
  AProp: TPropriedadeForm);
var
  vValor, vPrefixo, vNome: string;
  vPas: TArquivoMigrado;
begin
  vValor := Trim(AProp.ValorBruto);
  vNome := AProp.Nome;
  if AProp.EhLista then
  begin
    // 'X.Strings = (...)' is X.Text in code
    vNome := Copy(vNome, 1, Pos('.', vNome + '.') - 1) + '.Text';
    vValor := TextoDaLista(vValor);
  end;
  if SameText(Copy(AProp.Nome, 1, 2), 'On') then
  begin
    // the ObjFPC mode of Lazarus takes the address of a method with @
    vPas := FCtx.Conjunto.UnidadeDe(AArq);
    if SameText(ExtractFileExt(AArq.Relativo), '.lfm') and ((vPas = nil) or
       (Pos('{$mode delphi', LowerCase(vPas.Texto.Bytes)) = 0)) then
      vValor := '@' + vValor;
  end;
  vPrefixo := '';
  if TemNaLista(FRegra.Lista('ligacoes'), AProp.Nome) and (Pos('.', vValor) > 0) then
    vPrefixo := 'if ' + Copy(vValor, 1, Pos('.', vValor) - 1) + ' <> nil then ';
  FCodigo.Add(vPrefixo + AObj.Nome + '.' + vNome + ' := ' + vValor + ';');
  // RESTDW2RAL raised nothing when the project had the event; REST DataWare did both
  if SameText(AProp.Nome, 'OnGetDataError') and SameText(Copy(AObj.Classe, 1, 10), 'TRALRESTDW') then
    FCodigo.Add(AObj.Nome + '.RaiseErrors := False;');
  Feito(AArq, AProp.LinhaInicio, Format(SFeitoCodigo, [AObj.Nome, AProp.Nome, 'RALMigRDWLoaded']));
end;

function ValorPadrao(AMapa: TStrings; AProp: TPropriedadeForm): boolean; forward;

procedure TAcaoClasseSubstituir.ObjetoEmCodigo(AArq: TArquivoMigrado; AFrm: TFormulario; AObj: TNoFormulario);
var
  vPas: TArquivoMigrado;
  vProp: TPropriedadeForm;
  vInt, vFim: integer;
begin
  FCodigo.Add(AObj.Nome + ' := ' + FRegra.Param('para') + '.Create(Self);');
  for vInt := 0 to AObj.PropriedadeCount - 1 do
  begin
    vProp := AObj.Propriedades[vInt];
    if TemNaLista(FRegra.Lista('por-codigo'), vProp.Nome) and not ValorPadrao(FRegra.Mapa('padroes'), vProp) then
      PropriedadeEmCodigo(AArq, AObj, vProp);
  end;
  RemoverObjetoESeuCampo(AArq, AFrm, AObj, True);
  Feito(AArq, AObj.LinhaInicio, Format(SFeitoCodigo, [AObj.Nome, FRegra.Param('para'), 'RALMigRDWLoaded']));
  vPas := FCtx.Conjunto.UnidadeDe(AArq);
  if vPas = nil then
    Exit;
  // public, not published: the IDE looks in the form for every published field
  vFim := FimDaDeclaracao(vPas.Texto.Bytes, AFrm.Raiz.Classe);
  if vFim > 0 then
    vPas.Texto.AdicionarEdicao(vFim, 0, vPas.Texto.NormalizarFimDeLinha(
      '  public' + #10 + '    ' + AObj.Nome + ': ' + FRegra.Param('para') + ';' + #10));
end;

procedure LinhasNoLoaded(APas: TArquivoMigrado; AContexto: TContextoMigracao; const AClasse, ALinhas: string);
const
  CMetodo = 'RALMigRDWLoaded';
var
  vAn: TAnalise;
  vDecl, vCorpo: string;
  vNosso, vDele, vFim, k: integer;
begin
  vAn := NovaAnalise(APas, AContexto);
  try
    vNosso := InicioDoMetodo(vAn, AClasse, CMetodo);
    vDele := InicioDoMetodo(vAn, AClasse, 'Loaded');
    if vNosso >= 0 then
    begin
      // another rule already made the method: before its end
      vFim := vAn.FimDaRotina(vNosso);
      while (vFim > vNosso) and not vAn.EhPal(vFim, 'end') do
        Dec(vFim);
      APas.Texto.AdicionarEdicao(vAn.Toks[vFim].Inicio, 0, APas.Texto.NormalizarFimDeLinha(ALinhas));
    end
    else
    begin
      vDecl := 'procedure ' + CMetodo + ';';
      vCorpo := '{ what the REST DataWare components had in the form and RAL has in code }' + #10 +
        'procedure ' + AClasse + '.' + CMetodo + ';' + #10 + 'begin' + #10 + ALinhas + 'end;' + #10;
      if vDele < 0 then
      begin
        vDecl := 'procedure Loaded; override;' + #10 + '    ' + vDecl;
        vCorpo := 'procedure ' + AClasse + '.Loaded;' + #10 + 'begin' + #10 + '  inherited Loaded;' + #10 +
          '  ' + CMetodo + ';' + #10 + 'end;' + #10 + #10 + vCorpo;
      end
      else
      begin
        // after the inherited of the Loaded the class has, or before its end
        vFim := vAn.FimDaRotina(vDele);
        k := vDele;
        while (k < vFim) and not vAn.EhPal(k, 'inherited') do
          Inc(k);
        if k < vFim then
        begin
          k := vAn.FimDoComando(k);
          if vAn.EhSimb(vAn.Toks.Proximo(k), ';') then
            k := vAn.Toks.Proximo(k);
          APas.Texto.AdicionarEdicao(vAn.Toks[k].Fim, 0, APas.Texto.NormalizarFimDeLinha(#10 + '  ' + CMetodo + ';'));
        end
        else
        begin
          while (vFim > vDele) and not vAn.EhPal(vFim, 'end') do
            Dec(vFim);
          APas.Texto.AdicionarEdicao(vAn.Toks[vFim].Inicio, 0, APas.Texto.NormalizarFimDeLinha('  ' + CMetodo + ';' + #10));
        end;
      end;
      AcrescentarMetodo(APas, AClasse, vDecl, vCorpo);
    end;
  finally
    vAn.Free;
  end;
end;

procedure TAcaoClasseSubstituir.EscreverCodigo(AArq: TArquivoMigrado; AFrm: TFormulario);
var
  vPas: TArquivoMigrado;
  vClasse, vLinhas: string;
  vInt: integer;
begin
  if FCodigo.Count = 0 then
    Exit;
  vPas := FCtx.Conjunto.UnidadeDe(AArq);
  vClasse := AFrm.Raiz.Classe;
  vLinhas := '';
  for vInt := 0 to FCodigo.Count - 1 do
    vLinhas := vLinhas + '  ' + FCodigo[vInt] + #10;
  if (vPas = nil) or (FimDaDeclaracao(vPas.Texto.Bytes, vClasse) <= 0) then
  begin
    FCtx.Resultado.AdicionarManual(FRegra.Id, AArq.Relativo, AFrm.Raiz.LinhaInicio,
      Format(SProbCodigoSemUnit, [Trim(StringReplace(vLinhas, #10, ' ', [rfReplaceAll]))]),
      Format(SFazerCodigoSemUnit, [FRegra.Param('apoio')]), Trim(vLinhas), FRegra.Wiki);
    Exit;
  end;
  LinhasNoLoaded(vPas, FCtx, vClasse, vLinhas);
  if FRegra.Param('apoio') <> '' then
  begin
    AcrescentarUses(vPas, FRegra.Param('apoio'));
    GerarUnitDeApoio(FCtx, FRegra.Param('apoio'), vPas);
  end;
end;

function TAcaoClasseSubstituir.RotaDoModulo(AObj: TNoFormulario): string;
var
  vInt: integer;
  vParte: string;
  vPartes: TStringList;
begin
  Result := '';
  vPartes := FRegra.Lista('rota-partes');
  // the last part is the name of the module: without it the code sets the rest
  if (vPartes.Count = 0) or (Length(AObj.Valor(vPartes[vPartes.Count - 1])) < 3) then
    Exit;
  for vInt := 0 to vPartes.Count - 1 do
  begin
    vParte := AObj.Valor(vPartes[vInt]);
    if (Length(vParte) < 3) or (vParte[1] <> #39) then
      Continue;
    vParte := Copy(vParte, 2, Length(vParte) - 2);
    while (vParte <> '') and (vParte[1] = '/') do
      Delete(vParte, 1, 1);
    while (vParte <> '') and (vParte[Length(vParte)] = '/') do
      SetLength(vParte, Length(vParte) - 1);
    if vParte <> '' then
      Result := Result + '/' + vParte;
  end;
end;

function TAcaoClasseSubstituir.LigarAutenticador(AArq: TArquivoMigrado; AFrm: TFormulario;
  AObj: TNoFormulario; AProp: TPropriedadeForm): boolean;
var
  vPlugin: TNoFormulario;
  vNome, vChave: string;
  vPas: TArquivoMigrado;
begin
  Result := (FRegra.Param('autenticador') <> '') and SameText(AProp.Nome, FRegra.Param('autenticador')) and
    (Trim(AProp.ValorBruto) <> '') and not SameText(Trim(AProp.ValorBruto), 'nil');
  if not Result then
    Exit;
  AFrm.TirarPropriedade(AProp);
  vNome := Trim(AProp.ValorBruto);
  vPlugin := AFrm.AcharObjeto(vNome);
  // in RAL the link is on the plugin, and a plugin serves one server
  if (vPlugin <> nil) and (TemNaLista(FRegra.Lista('autenticador-classes'), vPlugin.Classe)) and
     (FAutenticadores.IndexOf(AArq.Relativo + '|' + LowerCase(vNome)) < 0) then
  begin
    FAutenticadores.Add(AArq.Relativo + '|' + LowerCase(vNome));
    AFrm.InserirPropriedade(vPlugin, 'Server = ' + AObj.Nome);
    Feito(AArq, AProp.LinhaInicio, Format(SFeitoAutenticador, [AObj.Nome, AProp.Nome, vNome, vNome]));
    // the login events give the tokens; with nobody to give them it refuses all
    if SameText(vPlugin.Classe, 'TRESTDWAuthToken') or SameText(vPlugin.Classe, 'TRALServerJWTAuth') then
    begin
      if TemLoginDeToken(FCtx) then
        FCtx.Resultado.AdicionarComportamento(FRegra.Id, RotuloDoPasso(FCtx),
          TextoRegra(FRegra, 'comportamento', FCtx, ['nome', AObj.Nome, 'componente', vNome]), '',
          FRegra.Wiki, FRegra.Topico)
      else
        Manual(AArq, AProp.LinhaInicio, Format(SProbSemAutenticacao, [AObj.Nome]), AObj.Nome,
          FRegra.Param('de'), AProp.Nome, AProp.ValorBruto, vNome, '');
      vChave := vPlugin.Valor('SignSecretKey');
      if vChave = '' then
        vChave := vPlugin.Valor('TokenHash');
      if ServidorDeModuloWeb(FRegra.Param('de')) and ((vChave = '') or SameText(vChave, QuotedStr('RDWTS_HASH0011'))) then
        Manual(AArq, AProp.LinhaInicio, Format(SProbChaveCGI, [AObj.Nome, vNome]), AObj.Nome,
          FRegra.Param('de'), AProp.Nome, '', vNome, '');
    end;
    Exit;
  end;
  // nothing to link: the server must not open what was closed
  vNome := AObj.Nome + 'JWTAuth';
  AFrm.InserirObjeto(AObj.Pai, AObj, 'object ' + vNome + ': TRALServerJWTAuth' + #10 +
    '  Server = ' + AObj.Nome + #10 + 'end');
  DeclararCampoNoForm(AArq, AFrm, vNome, 'TRALServerJWTAuth');
  vPas := FCtx.Conjunto.UnidadeDe(AArq);
  if vPas <> nil then
    AcrescentarUses(vPas, 'RALAuthentication');
  Manual(AArq, AProp.LinhaInicio, Format(SProbSemAutenticacao, [AObj.Nome]), AObj.Nome,
    FRegra.Param('de'), AProp.Nome, AProp.ValorBruto, vNome, '');
end;

procedure TAcaoClasseSubstituir.LigarArmazenamento(AArq: TArquivoMigrado; AFrm: TFormulario; AObj: TNoFormulario);
var
  vNome: string;
  vPas: TArquivoMigrado;
begin
  if FRegra.Param('armazenamento-classe') <> '' then
  begin
    vNome := AObj.Nome + 'Storage';
    if AFrm.AcharObjeto(vNome) <> nil then
      Exit;
    AFrm.InserirObjeto(AObj.Pai, AObj, 'object ' + vNome + ': ' + FRegra.Param('armazenamento-classe') + #10 + 'end');
    DeclararCampoNoForm(AArq, AFrm, vNome, FRegra.Param('armazenamento-classe'));
    vPas := FCtx.Conjunto.UnidadeDe(AArq);
    if vPas <> nil then
      AcrescentarUses(vPas, FRegra.Param('armazenamento-unit'));
    Feito(AArq, AObj.LinhaInicio, Format(SFeitoArmazenamento, [AObj.Nome, vNome, FRegra.Param('armazenamento-classe')]));
  end;
  if FRegra.Param('armazenamento-de') <> '' then
  begin
    vNome := Trim(AObj.Valor(FRegra.Param('armazenamento-de')));
    if vNome = '' then
      Exit;
    if AcharNoProjeto(AFrm, vNome + 'Storage') <> nil then
      AFrm.InserirPropriedade(AObj, 'Storage = ' + vNome + 'Storage')
    else if FRegra.Param('apoio') <> '' then
      // the helper links the storage of the connection
      FCodigo.Add(AObj.Nome + '.' + FRegra.Param('armazenamento-de') + ' := ' + vNome + ';');
  end;
end;

function TAcaoClasseSubstituir.EnderecoParaBaseUrl(AArq: TArquivoMigrado; AFrm: TFormulario;
  AObj: TNoFormulario; const APara: string): boolean;
var
  vHost, vPorta, vSsl, vValor, vUrl, vNomeCli, vAuth, vLigaAuth, vMais: string;
  vPas: TArquivoMigrado;
  vMapa: TStringList;
  vInt: integer;
begin
  Result := False;
  vHost := PrimeiraPresente(AObj, FRegra.Lista('url-host'));
  if vHost <> '' then
    vValor := AObj.Valor(vHost)
  else if (FRegra.Param('url-host-padrao') <> '') and (AObj.Tipo <> tnInherited) then
    // the code sets it: the client still has to exist
    vValor := #39 + FRegra.Param('url-host-padrao') + #39
  else
    Exit;
  if (Length(vValor) < 3) or (vValor[1] <> #39) or (vValor[Length(vValor)] <> #39) then
    Exit;  // not a literal: stays as a manual item
  vUrl := Copy(vValor, 2, Length(vValor) - 2);
  vSsl := PrimeiraPresente(AObj, FRegra.Lista('url-ssl'));
  if (vSsl <> '') and (SameText(AObj.Valor(vSsl), 'True') or SameText(AObj.Valor(vSsl), 'trHttps')) then
    vUrl := 'https://' + vUrl
  else
    vUrl := 'http://' + vUrl;
  vPorta := PrimeiraPresente(AObj, FRegra.Lista('url-porta'));
  if vPorta <> '' then
    vUrl := vUrl + ':' + AObj.Valor(vPorta)
  else if FRegra.Param('url-porta-padrao') <> '' then
    vUrl := vUrl + ':' + FRegra.Param('url-porta-padrao');
  vAuth := AutenticacaoParaPlugin(AArq, AFrm, AObj);
  if FRegra.Param('url-cliente') = '' then
  begin
    // BaseURL is a TStrings: its text form is the list
    AFrm.InserirPropriedade(AObj, 'BaseURL.Strings = (' + #10 + '  ' + #39 + vUrl + #39 + #10 + ')');
    if vAuth <> '' then
      AFrm.InserirPropriedade(AObj, 'Authentication = ' + vAuth);
  end
  else
  begin
    vNomeCli := AObj.Nome + FRegra.Param('url-cliente');
    vLigaAuth := '';
    if vAuth <> '' then
      vLigaAuth := '  Authentication = ' + vAuth + #10;
    vMais := '';
    vMapa := FRegra.Mapa('cliente-fixas');
    for vInt := 0 to vMapa.Count - 1 do
      vMais := vMais + '  ' + vMapa.Names[vInt] + ' = ' + vMapa.ValueFromIndex[vInt] + #10;
    vMapa := FRegra.Mapa('cliente-propriedades');
    for vInt := 0 to vMapa.Count - 1 do
      if AObj.Propriedade(vMapa.Names[vInt]) <> nil then
      begin
        vMais := vMais + '  ' + vMapa.ValueFromIndex[vInt] + ' = ' + AObj.Valor(vMapa.Names[vInt]) + #10;
        Feito(AArq, AObj.Propriedade(vMapa.Names[vInt]).LinhaInicio, Format(SFeitoCliente,
          [AObj.Nome, vMapa.Names[vInt], vNomeCli]));
      end;
    DeclararCampoNoForm(AArq, AFrm, vNomeCli, 'TRALClient');
    AFrm.InserirObjeto(AObj.Pai, AObj, 'object ' + vNomeCli + ': TRALClient' + #10 + vLigaAuth +
      '  BaseURL.Strings = (' + #10 + '    ' + #39 + vUrl + #39 + #10 + '  )' + #10 + vMais + 'end');
    AFrm.InserirPropriedade(AObj, FRegra.Param('url-ligacao', 'Client') + ' = ' + vNomeCli);
    vPas := FCtx.Conjunto.UnidadeDe(AArq);
    if vPas <> nil then
      AcrescentarUses(vPas, 'RALClient');
  end;
  Feito(AArq, AObj.LinhaInicio, Format(SFeitoBaseUrl, [AObj.Nome, vUrl]));
  Result := True;
end;

function TAcaoClasseSubstituir.EventosParaRotas(AArq: TArquivoMigrado; AFrm: TFormulario;
  AObj: TNoFormulario; AProp: TPropriedadeForm): boolean;
var
  vItens: TObjectList;
  vItem: TStringList;
  vInt, vK, vTotal: integer;
  vNome, vEvento, vClasseForm, vMetodo, vCorpo, vParams, vMetodos, vPublicos, vOpcoes: string;
  vContexto, vEnvelope, vLinha, vPorta, vBase, vCriar: string;
  vNomes, vEventos: TStringList;
  vPas: TArquivoMigrado;

  procedure Avisar(ALinha: integer; const AProblema, AFazer: string);
  begin
    FCtx.Resultado.AdicionarManual(FRegra.Id, AArq.Relativo, ALinha, AProblema, AFazer, '',
      FRegra.Wiki);
  end;

begin
  Result := False;
  vPas := FCtx.Conjunto.UnidadeDe(AArq);
  if (vPas = nil) or (AFrm.RaizCount = 0) then
    Exit;
  vClasseForm := AFrm.Raiz.Classe;
  vItens := TObjectList.Create(True);
  vNomes := FRegra.Lista('item-nome');
  vEventos := FRegra.Lista('item-evento');
  try
    LerItensColecao(AProp.ValorBruto, vItens);
    vMetodo := 'CriarRotas' + AObj.Nome;
    // another name the component answers by
    vContexto := AObj.Valor('ContextName');
    if vContexto = '' then
      vContexto := #39#39;
    vCorpo := 'class procedure ' + vClasseForm + '.' + vMetodo +
      '(AServidor: TRALServer; const APrefixos: string);' + #10 +
      'var' + #10 + '  vRotas: TRALMigRDWRoutes;' + #10 + 'begin' + #10 +
      '  vRotas := RALMigRDWLink(AServidor, Self, ' + #39 + AObj.Nome + #39 + ', ' + vContexto +
      ', APrefixos);' + #10;
    // the component's OnCreate prepares what the events use
    vCriar := AObj.Valor('OnCreate');
    if vCriar <> '' then
      vCorpo := vCorpo + '  vRotas.CreateHandler := ' + #39 + vCriar + #39 + ';' + #10;
    vTotal := 0;
    vEnvelope := '';
    for vInt := 0 to vItens.Count - 1 do
    begin
      vItem := TStringList(vItens[vInt]);
      vNome := '';
      for vK := 0 to vNomes.Count - 1 do
        if vNome = '' then
          vNome := vItem.Values[vNomes[vK]];
      vEvento := '';
      for vK := 0 to vEventos.Count - 1 do
        if vEvento = '' then
          vEvento := vItem.Values[vEventos[vK]];
      if (vNome = '') or (vEvento = '') then
        Continue;
      vParams := '';
      for vK := 0 to vItem.Count - 1 do
        if Pos('@param=', vItem[vK]) = 1 then
        begin
          if vParams <> '' then
            vParams := vParams + ', ';
          vParams := vParams + Copy(vItem[vK], 8, MaxInt);
        end;
      // only what was public in RDW (NeedAuthorization = False) stays public; the rest
      // keeps the server's authentication
      MetodosDoEvento(vItem, vMetodos, vPublicos);
      if vMetodos = '-' then
        Continue;
      vOpcoes := '';
      if SameText(vItem.Values['JsonMode'], 'jmPureJSON') or SameText(vItem.Values['DataMode'], 'dmRAW') then
        vOpcoes := 'mroPureJSON'
      // RESTDW2RAL never had the envelope
      else if Pos('tralrestdw', LowerCase(AObj.Classe)) <> 1 then
      begin
        if vEnvelope <> '' then
          vEnvelope := vEnvelope + ', ';
        vEnvelope := vEnvelope + StringReplace(vNome, #39, '', [rfReplaceAll]);
      end;
      vPorta := vItem.Values['OnAuthRequest'];
      if (vPorta <> '') and not PortaConhecida(vPas, FCtx, vClasseForm, vPorta) then
      begin
        vPorta := '';
        if vOpcoes <> '' then
          vOpcoes := vOpcoes + ', ';
        vOpcoes := vOpcoes + 'mroRefuse';
        Avisar(AProp.LinhaInicio, Format(SProbRotaRecusa, [vNome, AObj.Nome]),
          Format(SFazerRotaRecusa, [vClasseForm + '.' + vMetodo]));
      end;
      if vItem.Values['OnBeforeExecute'] <> '' then
        Avisar(AProp.LinhaInicio, Format(SProbRotaAntes, [vNome, AObj.Nome]), SFazerRotaAntes);
      if (vMetodos = '') and ((vOpcoes <> '') or (vPublicos <> '')) then
        vMetodos := 'amALL';
      vLinha := '  vRotas.AddEvent(' + vNome + ', ' + #39 + vEvento + #39 + ', [' + vParams + ']';
      if vMetodos <> '' then
      begin
        vMetodos := ', [' + vMetodos + ']';
        if (vOpcoes <> '') or (vPublicos <> '') then
          vMetodos := vMetodos + ', [' + vOpcoes + ']';
        if vPublicos <> '' then
          vMetodos := vMetodos + ', [' + vPublicos + ']';
        if Length(vLinha) + Length(vMetodos) > 100 then
          vLinha := vLinha + ',' + #10 + '   ' + Copy(vMetodos, 2, MaxInt)
        else
          vLinha := vLinha + vMetodos;
      end;
      vCorpo := vCorpo + vLinha + ');' + #10;
      if vPorta <> '' then
        vCorpo := vCorpo + '  vRotas.AddAuthRequest(' + vNome + ', ' + #39 + vPorta + #39 + ');' + #10;
      // the event under a route of its own answers there too
      vBase := vItem.Values['BaseURL'];
      vBase := Trim(Copy(vBase, 2, Length(vBase) - 2));
      while (vBase <> '') and (vBase[1] = '/') do
        Delete(vBase, 1, 1);
      while (vBase <> '') and (vBase[Length(vBase)] = '/') do
        SetLength(vBase, Length(vBase) - 1);
      if (vBase <> '') and (vNome[1] = #39) then
      begin
        vBase := #39 + vBase + '/' + Copy(vNome, 2, MaxInt);
        vCorpo := vCorpo + StringReplace(vLinha, 'AddEvent(' + vNome, 'AddEvent(' + vBase, []) + ');' + #10;
        if vPorta <> '' then
          vCorpo := vCorpo + '  vRotas.AddAuthRequest(' + vBase + ', ' + #39 + vPorta + #39 + ');' + #10;
      end;
      Inc(vTotal);
    end;
    vCorpo := vCorpo + 'end;' + #10;
    if not AcrescentarMetodo(vPas, vClasseForm, 'class procedure ' + vMetodo +
       '(AServidor: TRALServer; const APrefixos: string = ''/'');', vCorpo) then
      Exit;
    AcrescentarUses(vPas, 'RALServer');
    AcrescentarUses(vPas, 'RALTypes');
    UsesUmaVez(vPas.Texto, 'RALMigRDW', suImplementation);
    GerarUnitDeApoio(FCtx, 'RALMigRDW', vPas);
    AFrm.TirarObjeto(AObj);
    Feito(AArq, AProp.LinhaInicio, Format(SFeitoRotas, [AObj.Nome, vTotal, vClasseForm + '.' + vMetodo]));
    if vEnvelope <> '' then
      Avisar(AProp.LinhaInicio, Format(SProbRotaEnvelope, [vEnvelope, AObj.Nome]), SFazerRotaEnvelope);
    if (AObj.Valor('AccessTag') <> '') and (AObj.Valor('AccessTag') <> #39#39) then
      Avisar(AObj.LinhaInicio, Format(SProbRotaTag, [AObj.Nome, AObj.Valor('AccessTag')]), SFazerRotaTag);
    Result := True;
  finally
    vItens.Free;
  end;
end;

/// Whether the property has one of the values the rule says are the default ones,
/// separated by `|`; `*` is any value
function ValorPadrao(AMapa: TStrings; AProp: TPropriedadeForm): boolean;
begin
  Result := (AMapa.IndexOfName(AProp.Nome) >= 0) and
    ((AMapa.Values[AProp.Nome] = '*') or
     (Pos('|' + LowerCase(Trim(AProp.ValorBruto)) + '|', '|' + LowerCase(AMapa.Values[AProp.Nome]) + '|') > 0));
end;

procedure TAcaoClasseSubstituir.Executar;
var
  vForms, vNos, vProps: TList;
  vInt, vNo, vP: integer;
  vArq, vPas: TArquivoMigrado;
  vFrm: TFormulario;
  vObj: TNoFormulario;
  vProp: TPropriedadeForm;
  vMapa, vPublicadas: TStringList;
  vClasse: TApiClasse;
  vNome, vPrimeiro: string;
  vPonto: integer;
  vTem: boolean;
  vPara, vUnit, vRota, vTirou, vTabela, vTxtOmitir: string;
  vUrlFeito: boolean;
  vK: integer;
begin
  vForms := TList.Create;
  vNos := TList.Create;
  vProps := TList.Create;
  vPublicadas := CriarListaMembros;
  FCodigo := TStringList.Create;
  FAutenticadores := TStringList.Create;
  try
    vMapa := FRegra.Mapa('propriedades');
    vClasse := nil;
    if FCtx.ApiPara <> nil then
      vClasse := FCtx.ApiPara.BuscarClasse(FRegra.Param('para'));
    if vClasse <> nil then
      FCtx.ApiPara.Publicadas(vClasse, vPublicadas);
    ListarFormularios(vForms);
    for vInt := 0 to vForms.Count - 1 do
    begin
      vArq := TArquivoMigrado(vForms[vInt]);
      vFrm := Formulario(vArq);
      if vFrm = nil then
        Continue;
      // Lazarus forms may name another target class (a dataset, for one)
      vPara := FRegra.Param('para');
      vUnit := FRegra.Param('unit');
      if SameText(ExtractFileExt(vArq.Relativo), '.lfm') and (FRegra.Param('para-lfm') <> '') then
      begin
        vPara := FRegra.Param('para-lfm');
        vUnit := FRegra.Param('unit-lfm');
      end;
      vClasse := nil;
      if FCtx.ApiPara <> nil then
        vClasse := FCtx.ApiPara.BuscarClasse(vPara);
      vPublicadas.Clear;
      if vClasse <> nil then
        FCtx.ApiPara.Publicadas(vClasse, vPublicadas);
      vNos.Clear;
      FCodigo.Clear;
      ColetarNos(vFrm.Raiz, vNos);
      for vNo := 0 to vNos.Count - 1 do
      begin
        vObj := TNoFormulario(vNos[vNo]);
        if not SameText(vObj.Classe, FRegra.Param('de')) then
          Continue;
        // events become code: the object leaves the form
        if (FRegra.Param('colecao-de') <> '') and (vObj.Propriedade(FRegra.Param('colecao-de')) <> nil) and
           EventosParaRotas(vArq, vFrm, vObj, vObj.Propriedade(FRegra.Param('colecao-de'))) then
          Continue;
        if FRegra.Param('em-codigo') <> '' then
        begin
          ObjetoEmCodigo(vArq, vFrm, vObj);
          Continue;
        end;
        FAutenticacaoFeita := False;
        vUrlFeito := (FRegra.Lista('url-host').Count > 0) and EnderecoParaBaseUrl(vArq, vFrm, vObj, vPara);
        vProps.Clear;
        for vP := 0 to vObj.PropriedadeCount - 1 do
          vProps.Add(vObj.Propriedades[vP]);
        vFrm.TrocarClasse(vObj, vPara);
        Feito(vArq, vObj.LinhaInicio, Format(SFeitoClasse,
          [vObj.Nome, FRegra.Param('de'), vPara]));
        for vK := 0 to FRegra.Mapa('fixas').Count - 1 do
          if vObj.Tipo <> tnInherited then
            vFrm.InserirPropriedade(vObj, FRegra.Mapa('fixas').Names[vK] + ' = ' + FRegra.Mapa('fixas').ValueFromIndex[vK]);
        vRota := RotaDoModulo(vObj);
        if vRota <> '' then
        begin
          vFrm.InserirPropriedade(vObj, FRegra.Param('rota-para') + ' = ' + #39 + vRota + #39);
          Feito(vArq, vObj.LinhaInicio, Format(SFeitoRota, [vObj.Nome,
            vObj.Valor(FRegra.Lista('rota-partes')[FRegra.Lista('rota-partes').Count - 1]), FRegra.Param('rota-para'), vRota]));
        end;
        if vObj.Tipo <> tnInherited then
          LigarArmazenamento(vArq, vFrm, vObj);
        if FRegra.Param('sql-da-tabela') <> '' then
        begin
          vTabela := vObj.Valor(FRegra.Param('sql-da-tabela'));
          if (Length(vTabela) > 2) and (vTabela[1] = #39) then
          begin
            vTabela := 'select * from ' + Trim(Copy(vTabela, 2, Length(vTabela) - 2));
            vFrm.InserirPropriedade(vObj, 'SQL.Strings = (' + #10 + '  ' + #39 + vTabela + #39 + ')');
            Feito(vArq, vObj.LinhaInicio, Format(SFeitoTabela, [vObj.Nome, vObj.Valor(FRegra.Param('sql-da-tabela')), vTabela]));
          end;
        end;
        vTirou := '';
        for vP := 0 to vProps.Count - 1 do
        begin
          vProp := TPropriedadeForm(vProps[vP]);
          if LigarAutenticador(vArq, vFrm, vObj, vProp) then
            Continue;
          // the address properties became the BaseURL
          if vUrlFeito and ((FRegra.Lista('url-host').IndexOf(vProp.Nome) >= 0) or
             (FRegra.Lista('url-porta').IndexOf(vProp.Nome) >= 0) or
             (FRegra.Lista('url-ssl').IndexOf(vProp.Nome) >= 0)) then
          begin
            vFrm.TirarPropriedade(vProp);
            Continue;
          end;
          // the Basic authentication became its own plugin object
          if FAutenticacaoFeita and ((Pos('authenticationoptions.', LowerCase(vProp.Nome)) = 1) or
             TemNaLista(FRegra.Lista('auth-usuario'), vProp.Nome) or TemNaLista(FRegra.Lista('auth-senha'), vProp.Nome)) then
          begin
            vFrm.TirarPropriedade(vProp);
            Continue;
          end;
          // went to the client of the connection, or to the route of the module
          if (vUrlFeito and (FRegra.Mapa('cliente-propriedades').IndexOfName(vProp.Nome) >= 0)) or
             ((vRota <> '') and TemNaLista(FRegra.Lista('rota-partes'), vProp.Nome)) then
          begin
            vFrm.TirarPropriedade(vProp);
            Continue;
          end;
          // the support unit has it, in code
          if TemNaLista(FRegra.Lista('por-codigo'), vProp.Nome) then
          begin
            if not ValorPadrao(FRegra.Mapa('padroes'), vProp) then
              PropriedadeEmCodigo(vArq, vObj, vProp);
            vFrm.TirarPropriedade(vProp);
            Continue;
          end;
          if vMapa.IndexOfName(vProp.Nome) >= 0 then
          begin
            vNome := vMapa.Values[vProp.Nome];
            // a value that must not be carried over
            vTxtOmitir := FRegra.Mapa('omitir-valores').Values[vNome];
            if (vTxtOmitir <> '') and MesmoValor(vTxtOmitir, vProp.ValorBruto) then
            begin
              vFrm.TirarPropriedade(vProp);
              Continue;
            end;
            vFrm.RenomearPropriedade(vProp, vNome);
            Feito(vArq, vProp.LinhaInicio, Format(SFeitoRenomeada,
              [vObj.Nome, vProp.Nome, vNome]));
            Continue;
          end;
          // what the new class does not publish cannot stay: the form would
          // not open
          vPrimeiro := vProp.Nome;
          vPonto := Pos('.', vPrimeiro);
          if vPonto > 0 then
            vPrimeiro := Copy(vPrimeiro, 1, vPonto - 1);
          vTem := (vClasse = nil) or (vPublicadas.IndexOf(vPrimeiro) >= 0) or
                  (vPublicadas.IndexOf(vPrimeiro + '=') >= 0);
          // the design position of a non-visual component is kept by the IDE
          if SameText(vPrimeiro, 'Left') or SameText(vPrimeiro, 'Top') then
            vTem := True
          else if FRegra.Lista('manter').Count > 0 then
            vTem := TemNaLista(FRegra.Lista('manter'), vPrimeiro)
          // published by the VCL/LCL ancestor, which the API of RAL does not list
          else if not vTem then
            vTem := TemNaLista(FRegra.Lista('herdadas'), vPrimeiro);
          // a value that asked nothing of the old component asks nothing here
          if not vTem and ValorPadrao(FRegra.Mapa('padroes'), vProp) then
          begin
            vFrm.TirarPropriedade(vProp);
            Continue;
          end;
          if not vTem and (TemNaLista(FRegra.Lista('sem-efeito'), vProp.Nome) or
             TemNaLista(FRegra.Lista('sem-efeito'), vPrimeiro + '.*')) then
          begin
            if vTirou <> '' then
              vTirou := vTirou + ', ';
            vTirou := vTirou + vProp.Nome;
            vFrm.TirarPropriedade(vProp);
            Continue;
          end;
          if not vTem then
          begin
            vTem := False;
            vNome := vProp.Nome;
            Manual(vArq, vProp.LinhaInicio, Format(SProbSemPropriedade,
              [vNome, vObj.Nome, vProp.ValorBruto, vPara]), vObj.Nome,
              FRegra.Param('de'), vNome, vProp.ValorBruto, vPara, '');
            vFrm.TirarPropriedade(vProp);
          end;
        end;
        if vTirou <> '' then
          Feito(vArq, vObj.LinhaInicio, Format(SFeitoSemEfeito, [vObj.Nome, vTirou]));
        vPas := FCtx.Conjunto.UnidadeDe(vArq);
        if vPas <> nil then
        begin
          AcrescentarUses(vPas, vUnit);
          for vK := 0 to FRegra.Lista('unidades').Count - 1 do
            AcrescentarUses(vPas, FRegra.Lista('unidades')[vK]);
        end;
      end;
      EscreverCodigo(vArq, vFrm);
    end;
  finally
    FreeAndNil(FCodigo);
    FreeAndNil(FAutenticadores);
    vPublicadas.Free;
    vProps.Free;
    vNos.Free;
    vForms.Free;
  end;
end;

procedure TAcaoBaseSubstituir.Executar;
var
  vForms: TList;
  vInt, vK, vP, vIni, vFim, vLen: integer;
  vArq, vPas: TArquivoMigrado;
  vFrm: TFormulario;
  vRaiz: TNoFormulario;
  vProp: TPropriedadeForm;
  vBytes, vBaixo, vHeranca, vNome, vAlvo, vTirou: string;
  vDe: TStringList;
  vRemover: boolean;
begin
  vForms := TList.Create;
  try
    vDe := FRegra.Lista('de');
    ListarFormularios(vForms);
    for vInt := 0 to vForms.Count - 1 do
    begin
      vArq := TArquivoMigrado(vForms[vInt]);
      vFrm := Formulario(vArq);
      vPas := FCtx.Conjunto.UnidadeDe(vArq);
      if (vFrm = nil) or (vPas = nil) or (vFrm.RaizCount = 0) then
        Continue;
      vRaiz := vFrm.Raiz;
      vBytes := vPas.Texto.Bytes;
      vBaixo := LowerCase(vBytes);
      // `TClasse = class(TAncestral...)`
      vIni := Pos(LowerCase(vRaiz.Classe) + ' = class(', vBaixo);
      if vIni = 0 then
        Continue;
      vIni := vIni + Length(vRaiz.Classe) + Length(' = class(');
      vFim := vIni;
      while (vFim <= Length(vBytes)) and not (vBytes[vFim] in [',', ')']) do
        Inc(vFim);
      vNome := Trim(Copy(vBytes, vIni, vFim - vIni));
      vAlvo := '';
      for vK := 0 to vDe.Count - 1 do
        if SameText(vNome, vDe[vK]) then
          vAlvo := vDe[vK];
      if vAlvo = '' then
        Continue;
      vLen := vFim - vIni;
      vPas.Texto.AdicionarEdicao(vIni, vLen, FRegra.Param('para'));
      Feito(vArq, vRaiz.LinhaInicio, Format(SFeitoBase, [vRaiz.Classe, vNome, FRegra.Param('para')]));
      vTirou := '';
      for vP := vRaiz.PropriedadeCount - 1 downto 0 do
      begin
        vProp := vRaiz.Propriedades[vP];
        vRemover := FRegra.Lista('propriedades').IndexOf(vProp.Nome) >= 0;
        for vK := 0 to FRegra.Lista('prefixos').Count - 1 do
          if SameText(Copy(vProp.Nome, 1, Length(FRegra.Lista('prefixos')[vK])),
             FRegra.Lista('prefixos')[vK]) then
            vRemover := True;
        if vRemover then
        begin
          if vTirou <> '' then
            vTirou := ', ' + vTirou;
          vTirou := vProp.Nome + vTirou;
          vFrm.TirarPropriedade(vProp);
        end;
      end;
      if vTirou <> '' then
        Feito(vArq, vRaiz.LinhaInicio, Format(SFeitoBaseProps, [vRaiz.Nome, vTirou]));
    end;
  finally
    vForms.Free;
  end;
end;

initialization
  RegistrarAcao(arBaseSubstituir, TAcaoBaseSubstituir);
  RegistrarAcao(arClasseSubstituir, TAcaoClasseSubstituir);
  RegistrarAcao(arPropriedadeRenomear, TAcaoPropriedadeRenomear);
  RegistrarAcao(arPropriedadeParaComponente, TAcaoPropriedadeParaComponente);
  RegistrarAcao(arPropriedadeRemover, TAcaoPropriedadeRemover);
  RegistrarAcao(arValorPadraoMaterializar, TAcaoValorPadraoMaterializar);
  RegistrarAcao(arObjetoSemEquivalente, TAcaoObjetoSemEquivalente);

end.
