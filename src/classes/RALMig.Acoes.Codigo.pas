/// Rule actions that work on Pascal code (stage M5): `identificador-renomear`
/// (tokens of .pas/.dpr/.lpr, and the class of `object X: TClass` in forms),
/// `padrao-avisar` (one manual item per occurrence, with the line and the code
/// to paste) and the code half of two actions the form unit registers:
/// RenomearPropriedadeNoCodigo (`propriedade-renomear`) and PluginEmCodigo
/// (`propriedade-para-componente`).
///
/// Nothing here searches text: every decision is made over the tokens of
/// RALMig.Tokens, so names inside comments, strings and directives are never
/// touched. A rewrite happens only when it is proved: the type of the variable
/// comes from a declaration the scanner finds in the same unit (class field,
/// local variable, global variable, parameter) and is a RAL class or a
/// descendant of one (ApiDe/ApiPara of the context). What is not proved becomes
/// a manual item with the exact code to paste.
///
/// Code written into the user's project compiles on Delphi XE and FPC 3.2
/// (Delphi and ObjFPC modes): no inline var, no generics, no multi-line strings.
unit RALMig.Acoes.Codigo;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Contnrs, StrUtils,
  RALMig.Texto, RALMig.Tokens, RALMig.&Uses, RALMig.Formulario, RALMig.API,
  RALMig.Regras, RALMig.Tipos, RALMig.Modelos;

type
  /// `identificador-renomear`: type, constant, enum value and class names in
  /// the code (identifier tokens only) and the class of `object X: TClass` in
  /// forms when the rule acts on forms.
  TAcaoIdentificadorRenomear = class(TAcaoMigracao)
  public
    function Aplicar(ARegra: TRegraMigracao; AContexto: TContextoMigracao): boolean; override;
  end;

  /// `handler-reescrever`: the handlers of another framework (a procedure with
  /// a parameter of one of the `tipos`) become `(ARequest: TRALRequest;
  /// AResponse: TRALResponse)` and the parameters used in the body are
  /// rewritten (`Params.ItemsString['x'].AsString` ->
  /// `ARequest.Params.Get['x'].AsString`, `Result` -> `AResponse.ResponseText`,
  /// `ContentType`, `StatusCode`); what is not provable is a manual item.
  TAcaoHandlerReescrever = class(TAcaoMigracao)
  public
    function Aplicar(ARegra: TRegraMigracao; AContexto: TContextoMigracao): boolean; override;
  end;

  /// `metodo-desativar`: a method with a parameter of one of the listed types
  /// (an RDW event) is wrapped in {$IFDEF RALMIG_RDW}, declaration and body,
  /// and each one is a manual item
  TAcaoMetodoDesativar = class(TAcaoMigracao)
  public
    function Aplicar(ARegra: TRegraMigracao; AContexto: TContextoMigracao): boolean; override;
  end;

  /// `chamada-rest-url`: the REST client calls of the other framework that take a
  /// full URL (`Client.Get(Url, Headers, False)` and the stream forms of Get,
  /// Post, Put, Patch and Delete) become calls of the generated unit RALMigRest,
  /// which splits the URL into BaseURL and route, calls the RAL client and
  /// gives back the status code and the body the original gave
  TAcaoChamadaRestUrl = class(TAcaoMigracao)
  public
    function Aplicar(ARegra: TRegraMigracao; AContexto: TContextoMigracao): boolean; override;
  end;

  /// `atribuicao-remover`: removes `obj.Prop := expr;` statements for the
  /// properties of the rule, each one a manual item
  TAcaoAtribuicaoRemover = class(TAcaoMigracao)
  public
    function Aplicar(ARegra: TRegraMigracao; AContexto: TContextoMigracao): boolean; override;
  end;

  /// `padrao-avisar`: a manual item per occurrence of the pattern.
  TAcaoPadraoAvisar = class(TAcaoMigracao)
  public
    function Aplicar(ARegra: TRegraMigracao; AContexto: TContextoMigracao): boolean; override;
  end;

const
  CTiposCodigo = [taPas, taDpr, taLpr];
  /// Member names too common to be reported when the receiver type is unknown
  CMembrosComuns = ',get,post,put,patch,delete,domain,body,content,add,free,create,open,close,' +
    'execute,execsql,applyupdates,value,text,count,items,clear,insert,remove,read,write,' +
    'send,stop,start,active,name,';
  CDiretivas = ',overload,override,virtual,abstract,reintroduce,dynamic,inline,stdcall,' +
    'cdecl,register,safecall,pascal,forward,external,deprecated,platform,experimental,' +
    'static,final,message,assembler,varargs,export,far,near,local,unsafe,delayed,';

type
  TMarcas = array of string;

  TDecl = class
  public
    Nome: string;
    Tipo: string;
    Dono: string;
    Tok: integer;
    /// Index in Rotinas, -1 for a field or a global
    Rotina: integer;
  end;

  TClasseLocal = class
  public
    Nome: string;
    Ancestral: string;
    Ini: integer;
    Fim: integer;
  end;

  TRotina = class
  public
    Ini: integer;
    Fim: integer;
    Dono: string;
    Nome: string;
    ResultTipo: string;
  end;

  TMetodoDecl = class
  public
    Classe: string;
    Nome: string;
    Tok: integer;
    Sobrescreve: boolean;
  end;

  { TAnalise }

  /// The tokens of one file plus the declarations, classes and routines the
  /// scanner found, and the questions the actions ask about them.
  TAnalise = class
  private
    FApiDe: TApi;
    FApiPara: TApi;
    FArq: TArquivoMigrado;
    FClasses: TObjectList;
    FDecls: TObjectList;
    FEhUnit: boolean;
    FImplTok: integer;
    FInit: boolean;
    FMetodos: TObjectList;
    FNomesNovos: TStringList;
    FPilha: TList;
    FPilhaClasse: TList;
    FRotinas: TObjectList;
    FRotPend: TList;
    FTexto: TTextoOriginal;
    FToks: TListaTokens;
    procedure Escanear;
    function TratarChave(i: integer): integer;
    function TratarIdent(i: integer): integer;
    function TratarClasse(i: integer): integer;
    function TratarCabecalho(i: integer): integer;
    function TratarPropriedade(i: integer): integer;
    function TentarDecl(i: integer): integer;
    function LerTipo(q: integer; out ATipo: string): integer;
    procedure Empilhar(AKind, AClasse: integer);
    procedure Desempilhar(i: integer);
    function EmCodigo: boolean;
    function DeclPermitida(i: integer): boolean;
    function DonoAtual: string;
    function RotinaAtual: integer;
    procedure AddDecl(const ANome, ATipo, ADono: string; ATok, ARotina: integer);
    procedure LerParametros(a, b, ARotina: integer);
    procedure VerDiretivas(k: integer; out ASobrescreve, ASemCorpo: boolean);
    function ChamadaClasseEhBloco(i: integer; out ANome, AAnc: string; out ASemCorpo: boolean): boolean;
    function Contem(AIni, ATok: integer): boolean;
    function GetClasseCount: integer;
    function GetMetodoCount: integer;
    function GetMetodo(AIndex: integer): TMetodoDecl;
    function GetClasse(AIndex: integer): TClasseLocal;
  public
    constructor Create(AArq: TArquivoMigrado; AApiDe, AApiPara: TApi);
    destructor Destroy; override;
    // token helpers
    function N(i: integer): string;
    function EhId(i: integer): boolean;
    function EhSimb(i: integer; const S: string): boolean;
    function EhPal(i: integer; const S: string): boolean;
    function IdIs(i: integer; const ANome: string): boolean;
    function Fecha(i: integer): integer;
    function FechaAntes(i: integer): integer;
    function ProxPV(i: integer): integer;
    function Bruto(AIni, ATam: integer): string;
    function Fatia(a, b: integer): string;
    function Linha(i: integer): integer;
    function IniciaLinha(i: integer): boolean;
    function FimDeLinhaDepois(i: integer): boolean;
    // semantic helpers
    function RotinaDe(ATok: integer): integer;
    /// Last token of the routine whose header starts at token AIni (-1: no body here)
    function FimDaRotina(AIni: integer): integer;
    { The routine the local routine that starts at AIni is declared in, when nothing in it
      but the local routine itself names it; -1 when it is not local or somebody calls it }
    function DonaDeLocalSemUso(AArq: TArquivoMigrado; AIni: integer): integer;
    /// The name of the routine that starts at AIni, with its class
    function NomeDaRotina(AIni: integer): string;
    /// Class of the method that contains the token ('' outside a method)
    function DonoDaRotina(ATok: integer): string;
    function BuscarDecl(const ANome: string; ATok: integer): TDecl;
    function BuscarClasseLocal(const ANome: string): TClasseLocal;
    function CampoDe(const AClasse, ANome: string): TDecl;
    function AncestralDe(const ATipo: string): string;
    function ClasseConhecida(const ATipo: string): boolean;
    function TipoCasa(const ATipo: string; APadroes: TStrings): boolean;
    function MembroTipo(const ATipo, AMembro: string): string;
    function InicioDesignador(AMembro: integer): integer;
    function TipoDesignador(a, b: integer): string;
    function ValorDoTipo(const AParam, AValor: string): boolean;
    function UltimoArgumento(AAbre: integer; out AIni, AFim: integer): boolean;
    function Veredito(AMembro: integer; APadroes: TStrings): integer;
    function ChamadaViaVar(AMembro: integer; AClasses: TStrings): boolean;
    function IdentUsado(const ANome: string): boolean;
    function FimDoComando(i: integer): integer;
    /// The `;` of the last directive (overload, virtual...) after the `;` APv of a declaration
    function FimDasDiretivas(APv: integer): integer;
    function ComandoSimples(a: integer): boolean;
    /// a statement starts at a, also as the only one of a then, an else or a do
    function ComecaComando(a: integer): boolean;
    property ApiDe: TApi read FApiDe;
    property ApiPara: TApi read FApiPara;
    property Arq: TArquivoMigrado read FArq;
    property Texto: TTextoOriginal read FTexto;
    property Toks: TListaTokens read FToks;
    property ImplTok: integer read FImplTok;
    property EhUnit: boolean read FEhUnit;
    property NomesNovos: TStringList read FNomesNovos;
    property ClasseCount: integer read GetClasseCount;
    property Classes[AIndex: integer]: TClasseLocal read GetClasse;
    property MetodoCount: integer read GetMetodoCount;
    property Metodos[AIndex: integer]: TMetodoDecl read GetMetodo;
  end;

  { TIndiceComponentes }

  /// The components of the project's forms, for `OtherForm.Component.Member`,
  /// which the analysis of one unit cannot follow
  TIndiceComponentes = class
  private
    FItens: TStringList;
    procedure Ler(ANo: TNoFormulario; const AForm, AClasse: string);
  public
    constructor Create(AContexto: TContextoMigracao);
    destructor Destroy; override;
    /// Class of the component of the form (its name or its class), '' when unknown
    function Tipo(const AForm, AComponente: string): string;
    /// Class of the designator at the tokens a..b
    function TipoDesignador(AAn: TAnalise; a, b: integer): string;
  end;

const
  /// Verdicts of TAnalise.Veredito
  vSim = 1;
  vNao = 0;
  vDesconhecido = -1;

/// Code half of `propriedade-renomear` (the form unit registers the action and
/// calls this for the code files the rule acts on). Renames
/// `<expr>.<propriedade>` when the type of <expr> is proved to be the class of
/// the rule (or a descendant); when it is not found, one manual item with the
/// text of the rule. Returns how many renames and manual items were made.
function RenomearPropriedadeNoCodigo(ARegra: TRegraMigracao;
  AContexto: TContextoMigracao): integer;

/// Code half of `propriedade-para-componente`. For a server variable declared
/// in the unit and created in it (`V := TRALxServer.Create(owner)`), the
/// plugin is created at the creation point (new field/variable declared next
/// to the one of V, `Plugin := TComp.Create(owner); Plugin.Server := V;` after
/// the creation statement, unit added to the right `uses`) and every use of
/// the moved properties (`V.CompressType`, `V.CORSOptions.AllowOrigin`...) is
/// rewritten to the plugin (`Plugin.CompressType`, `Plugin.Options.AllowOrigin`).
/// The plugin is created only when the code writes one of the properties of the
/// rule (or of its `criar-quando`) and the condition holds on those values.
/// Properties that just disappear are removed (statement); what cannot be
/// proved (type not found, no creation in the unit, complex statement) becomes
/// a manual item with the code to paste. Idempotent: a plugin already linked
/// to V (`P.Server := V`) is reused. Returns how many changes and manual items.
function PluginEmCodigo(ARegra: TRegraMigracao; AContexto: TContextoMigracao): integer;

/// Adds the unit to the uses of the text once per round of edits: two callers
/// (the code half and the form half of a rule) asking for the same unit before
/// the engine consolidates produce a single entry.
procedure UsesUmaVez(ATexto: TTextoOriginal; const AUnit: string; ASecao: TSecaoUses;
  const AArquivo: string = '');
/// Writes the unit AUnit of src/modelos next to each project that has AArq (the
/// file that now uses it) and lists it there; a folder may hold several projects
procedure GerarUnitDeApoio(AContexto: TContextoMigracao; const AUnit: string;
  AArq: TArquivoMigrado);

{ what the other action units use of the analysis }

/// The analysis of the file; the caller frees it
function NovaAnalise(AArq: TArquivoMigrado; AContexto: TContextoMigracao): TAnalise;
/// A conversion done, at the line of the token
procedure AddFeito(AContexto: TContextoMigracao; ARegra: TRegraMigracao;
  AAnalise: TAnalise; ATok: integer; const ADescricao: string);
/// Something left to the user, at the line of the token
procedure AddManual(AContexto: TContextoMigracao; ARegra: TRegraMigracao;
  AAnalise: TAnalise; ATok: integer; var AMarcas: TMarcas; const ATrechoModelo: string;
  const AFazerPadrao: string; AFazerFixo: boolean = False; const AChave: string = '');
/// Whether the offset sits inside a stretch already under the RALMIG_RDW define
function DentroDeDesativado(AArq: TArquivoMigrado; AOffset: integer): boolean;
function EmLocalSemUso(k: integer): boolean;
/// Whether AMetodo of AClasse is an OnAuthRequest the handlers rule knows how to rewrite
function PortaConhecida(AArq: TArquivoMigrado; AContexto: TContextoMigracao; const AClasse, AMetodo: string): boolean;
/// The first token of the method in the implementation, -1 when it is not there
function InicioDoMetodo(AAn: TAnalise; const AClasse, ANome: string): integer;
function Marcas(const APares: array of string): TMarcas;
/// A copy of the list ANome of the rule; the caller frees it
function ListaDeRegra(ARegra: TRegraMigracao; const ANome: string): TStringList;
/// Whether the token names something of the other framework: it is in the list
/// AParam of the rule and is not a type of the same name that belongs to Delphi or
/// to a support unit the migrator wrote
function DoOutro(ARegra: TRegraMigracao; const AParam: string; AAn: TAnalise; ATok: integer): boolean;
/// Whether an unqualified TJSONValue in this file is Delphi's own (System.JSON)
function JsonNativo(AArq: TArquivoMigrado): boolean;
/// Whether the list has the name, in any case
function TemNaLista(ALista: TStrings; const ANome: string): boolean;
/// The spaces before the text at the offset; '' when something else comes first
function RecuoEm(ATexto: TTextoOriginal; AOffset: integer): string;

implementation

resourcestring
  SProbLoginVazio = 'O evento de login usa %s, que chega sempre vazio: o cliente do RAL não manda a mensagem de boas-vindas nem o AccessTag.';
  SFazerLoginVazio = 'Confira o que o evento decide sem %s; se ele precisa do valor, mande-o do cliente como parâmetro do pedido e leia com ARequest.Params.';
  rsCodRenomeado = '%de% agora é %para%.';
  rsCodRestUrl = 'A chamada com a URL completa (%de%) agora passa por %para% (unit RALMigRest, criada no seu projeto), que separa a URL no BaseURL e na rota do cliente do RAL.';
  rsCodClasseForm = 'A classe de %nome% passou de %de% para %para%.';
  rsCodMovido = '%de% agora é %para%.';
  rsCodSemEfeito = 'Removido: %nome% (o RAL não precisa dele).';
  rsCodLocalSemUso = 'A função local %nome%, que usa tipos do RDW e não é chamada por ninguém, ficou desativada com {$IFDEF RALMIG_RDW}; o método %metodo% segue ativo.';
  rsCodRemovido = '%nome% não existe mais no servidor; a linha foi removida.';
  rsCodFazerPlugin = 'Em %arquivo%, linha %linha%: %variavel% não tem mais estas propriedades; crie %componente% (unit %unit%) perto de onde o servidor é criado, defina o Server dele como %variavel%, passe os valores para ele e apague as linhas antigas.';
  rsCodFazerRemover = 'Em %arquivo%, linha %linha%: %nome% não existe mais no servidor; apague este uso.';
  rsCodFazerRenomear = 'Em %arquivo%, linha %linha%: troque %de% por %para% se %variavel% for um %classe%.';
  rsCodEscrito = 'Escrito logo depois da criação do objeto: %trecho%';
  rsCodSemTexto = 'Veja as notas de migração do RAL.';
  rsCodSomenteRelatorio = 'Veja o relatório.';

{ helpers }

{$HINTS OFF}
function IntDe(AValor: Pointer): integer;
begin
  Result := integer(PtrUInt(AValor));
end;

function PtrDe(AValor: integer): Pointer;
begin
  Result := Pointer(PtrUInt(AValor));
end;
{$HINTS ON}

function SemE(const ANome: string): string;
begin
  Result := ANome;
  if (Result <> '') and (Result[1] = '&') then
    Delete(Result, 1, 1);
end;

/// Glob with `*` only, no case
function CasaGlob(const ANome, APadrao: string): boolean;
var
  vN, vP: string;

  function Casa(ni, pi: integer): boolean;
  begin
    while pi <= Length(vP) do
    begin
      if vP[pi] = '*' then
      begin
        while (pi < Length(vP)) and (vP[pi + 1] = '*') do
          Inc(pi);
        if pi = Length(vP) then
          Exit(True);
        while ni <= Length(vN) + 1 do
        begin
          if Casa(ni, pi + 1) then
            Exit(True);
          Inc(ni);
        end;
        Exit(False);
      end;
      if (ni > Length(vN)) or (vN[ni] <> vP[pi]) then
        Exit(False);
      Inc(ni);
      Inc(pi);
    end;
    Result := ni > Length(vN);
  end;

begin
  vN := LowerCase(ANome);
  vP := LowerCase(APadrao);
  Result := Casa(1, 1);
end;

function Latin1ParaUtf8(const AText: string): string;
var
  i: integer;
  vAlto: boolean;
begin
  vAlto := False;
  for i := 1 to Length(AText) do
    if AText[i] >= #128 then
      vAlto := True;
  if not vAlto then
    Exit(AText);
  Result := '';
  for i := 1 to Length(AText) do
    if AText[i] < #128 then
      Result := Result + AText[i]
    else
      Result := Result + Chr($C0 or (Ord(AText[i]) shr 6)) + Chr($80 or (Ord(AText[i]) and $3F));
end;

procedure Dividir(const ATexto: string; ALista: TStrings);
var
  vPos: integer;
  vRest, vItem: string;
begin
  ALista.Clear;
  vRest := ATexto;
  while vRest <> '' do
  begin
    vPos := Pos(',', vRest);
    if vPos = 0 then
    begin
      vItem := vRest;
      vRest := '';
    end
    else
    begin
      vItem := Copy(vRest, 1, vPos - 1);
      vRest := Copy(vRest, vPos + 1, MaxInt);
    end;
    vItem := Trim(vItem);
    if vItem <> '' then
      ALista.Add(vItem);
  end;
end;

/// A field of the "padrao" map or a list parameter as a list the caller frees
function CampoLista(ARegra: TRegraMigracao; const AChave: string): TStringList;
begin
  Result := TStringList.Create;
  Dividir(ARegra.Mapa('padrao').Values[AChave], Result);
end;

function NaLista(const AItem: string; ALista: TStrings): boolean;
var
  i: integer;
begin
  Result := False;
  for i := 0 to ALista.Count - 1 do
    if SameText(ALista[i], AItem) then
      Exit(True);
end;

/// True when the text just before the offset is already `{$IFDEF RALMIG_RDW}`
function JaDesativado(AArq: TArquivoMigrado; AOffset: integer): boolean;
var
  vAntes: string;
begin
  vAntes := TrimRight(Copy(AArq.Texto.Bytes, 1, AOffset - 1));
  Result := (Length(vAntes) >= 19) and SameText(Copy(vAntes, Length(vAntes) - 18, 19), '{$IFDEF RALMIG_RDW}');
end;

var
  /// the local routines TAcaoMetodoDesativar disabled in the file at hand (token ranges)
  GLocalIni, GLocalFim: array of integer;

/// Whether the token is in a local routine disabled because nobody calls it
function EmLocalSemUso(k: integer): boolean;
var
  vInt: integer;
begin
  Result := False;
  for vInt := 0 to High(GLocalIni) do
    if (k >= GLocalIni[vInt]) and (k <= GLocalFim[vInt]) then
      Exit(True);
end;

{ Whether the offset sits inside a stretch an earlier run (or this one) already wrapped in {$IFDEF RALMIG_RDW}. }
function DentroDeDesativado(AArq: TArquivoMigrado; AOffset: integer): boolean;
var
  vAntes: string;
  vIf, vEnd: integer;
begin
  vAntes := UpperCase(Copy(AArq.Texto.Bytes, 1, AOffset - 1));
  vIf := RPos('{$IFDEF RALMIG_RDW}', vAntes);
  vEnd := RPos('{$ENDIF}', vAntes);
  Result := vIf > vEnd;
end;

function TemNaLista(ALista: TStrings; const ANome: string): boolean;
var
  i: integer;
begin
  Result := False;
  for i := 0 to ALista.Count - 1 do
    if SameText(ALista[i], ANome) then
      Exit(True);
end;

function ListaDeRegra(ARegra: TRegraMigracao; const ANome: string): TStringList;
begin
  Result := TStringList.Create;
  Result.Assign(ARegra.Lista(ANome));
end;

function Marcas(const APares: array of string): TMarcas;
var
  i: integer;
begin
  Result := nil;
  SetLength(Result, Length(APares));
  for i := 0 to High(APares) do
    Result[i] := APares[i];
end;

procedure AcrescentarMarca(var AMarcas: TMarcas; const ANome, AValor: string);
var
  vLen: integer;
begin
  vLen := Length(AMarcas);
  SetLength(AMarcas, vLen + 2);
  AMarcas[vLen] := ANome;
  AMarcas[vLen + 1] := AValor;
end;

function TextoOuPadrao(const ATexto, APadrao: string): string;
begin
  if ATexto = '' then
    Result := APadrao
  else
    Result := ATexto;
end;

type
  { a unit pedida a um texto que ainda nao foi consolidado: o editor de uses le'
    o original e nao a ve. O texto e' identificado pelo Id e pela geracao, nunca
    pelo endereco - um texto novo pode nascer no endereco de um liberado, e a
    unit pedida ao antigo fazia o novo parecer servido (no Windows, o .pas de um
    frame saia sem o RALCORS) }
  TRegistroUses = class
  public
    Id: QWord;
    Geracao: integer;
    Nome: string;
    Secao: TSecaoUses;
    /// the edit that created the clause of the section; -1 when it already existed
    Edicao: integer;
  end;

var
  GUsesPedidas: TObjectList = nil;

function RecuoEm(ATexto: TTextoOriginal; AOffset: integer): string;
var
  vIni: integer;
begin
  vIni := AOffset;
  while (vIni > 1) and (ATexto.Bytes[vIni - 1] in [' ', #9]) do
    Dec(vIni);
  if (vIni > 1) and not (ATexto.Bytes[vIni - 1] in [#10, #13]) then
    Exit('');
  Result := Copy(ATexto.Bytes, vIni, AOffset - vIni);
end;

function JsonNativo(AArq: TArquivoMigrado): boolean;
var
  vOriginal: string;
  vNativa, vOutra: integer;

  /// Last place the unit is listed, 0 for none
  function Lugar(const AUnit: string): integer;
  var
    vPos: integer;
  begin
    Result := 0;
    vPos := Pos(AUnit, vOriginal);
    while vPos > 0 do
    begin
      if ((vPos = 1) or not (vOriginal[vPos - 1] in ['a'..'z', '0'..'9', '_', '.'])) and
         ((vPos + Length(AUnit) > Length(vOriginal)) or
          (vOriginal[vPos + Length(AUnit)] in [',', ';', ' ', #9, #10, #13, '{'])) then
        Result := vPos;
      vPos := PosEx(AUnit, vOriginal, vPos + 1);
    end;
  end;

begin
  // the rules already took the units of the other framework out: the file on disk
  // still has the order they were in, and the last one that has the name wins
  vOriginal := '';
  if FileExists(AArq.Caminho) then
    with TStringList.Create do
    try
      LoadFromFile(AArq.Caminho);
      vOriginal := LowerCase(Text);
    finally
      Free;
    end;
  vNativa := Lugar('system.json');
  if vNativa = 0 then
    vNativa := Lugar('dbxjson');
  if vNativa = 0 then
    vNativa := Lugar('data.dbxjson');
  vOutra := Lugar('udwjsonobject');
  if vOutra = 0 then
    vOutra := Lugar('urestdwjsonobject');
  Result := (vNativa > 0) and (vNativa > vOutra);
end;

function DoOutro(ARegra: TRegraMigracao; const AParam: string; AAn: TAnalise; ATok: integer): boolean;
const
  /// Types of the support unit RALMigRDWAuth, which keeps the names
  CDaUnitAuth = ',trdwauthoption,trdwtokentype,trdwauthoptionparam,trdwauthoptionbasic,' +
    'trdwauthtokenparam,trdwauthoptionbearerserver,trdwauthoptiontokenserver,trestdwauthoption,' +
    'trestdwtokentype,trestdwauthoptionbasic,trestdwauthoptionbearerserver,' +
    'trestdwauthoptiontokenserver,rdwaonone,rdwaobasic,rdwaobearer,rdwaotoken,rdwoauth,' +
    'rdwts,rdwjwt,rdwpersonal,';
var
  vNome: string;
  vEd: TEditorUses;
  vAnt: integer;
begin
  vNome := AAn.Fatia(ATok, ATok);
  Result := TemNaLista(ARegra.Lista(AParam), vNome);
  if not Result then
    Exit;
  vNome := LowerCase(vNome);
  if vNome = 'tjsonvalue' then
  begin
    vAnt := AAn.Toks.Anterior(ATok);
    if (vAnt >= 0) and AAn.EhSimb(vAnt, '.') then
      Result := AAn.IdIs(AAn.Toks.Anterior(vAnt), 'uDWJSONObject')
    else
      Result := not JsonNativo(AAn.Arq);
  end
  else if Pos(',' + vNome + ',', CDaUnitAuth) > 0 then
  begin
    vEd := TEditorUses.Create(AAn.Texto);
    try
      Result := not vEd.Contem('RALMigRDWAuth');
    finally
      vEd.Free;
    end;
  end;
end;

procedure UsesUmaVez(ATexto: TTextoOriginal; const AUnit: string; ASecao: TSecaoUses;
  const AArquivo: string);
var
  vEd: TEditorUses;
  vInt: integer;
  vReg: TRegistroUses;
  vCriada: TRegistroUses;
  vTexto: string;
begin
  vCriada := nil;
  if GUsesPedidas = nil then
    GUsesPedidas := TObjectList.Create(True);
  { o que foi pedido a uma geracao anterior deste texto ja' foi consolidado }
  for vInt := GUsesPedidas.Count - 1 downto 0 do
    if (TRegistroUses(GUsesPedidas[vInt]).Id = ATexto.Id) and
       (TRegistroUses(GUsesPedidas[vInt]).Geracao <> ATexto.Geracao) then
      GUsesPedidas.Delete(vInt);
  for vInt := 0 to GUsesPedidas.Count - 1 do
  begin
    vReg := TRegistroUses(GUsesPedidas[vInt]);
    if vReg.Id <> ATexto.Id then
      Continue;
    if SameText(vReg.Nome, AUnit) then
      Exit;
    if (vReg.Edicao >= 0) and (vReg.Secao = ASecao) then
      vCriada := vReg;
  end;
  vEd := TEditorUses.Create(ATexto);
  try
    if not vEd.Contem(AUnit) then
    begin
      vReg := TRegistroUses.Create;
      vReg.Secao := ASecao;
      vReg.Edicao := -1;
      if vCriada <> nil then
      begin
        // the clause was created a moment ago and is not in the text yet: one more item in it
        vTexto := AUnit;
        if AArquivo <> '' then
          vTexto := vTexto + ' in ''' + AArquivo + '''';
        ATexto.EmendarEdicao(vCriada.Edicao, ';', ', ' + vTexto);
      end
      else
      begin
        if (vEd.Clausula(ASecao) = nil) and (ASecao in [suInterface, suImplementation, suPrograma]) then
          vReg.Edicao := ATexto.ProximaOrdem;
        vEd.Acrescentar(AUnit, ASecao, AArquivo);
      end;
      vReg.Id := ATexto.Id;
      vReg.Geracao := ATexto.Geracao;
      vReg.Nome := AUnit;
      GUsesPedidas.Add(vReg);
    end;
  finally
    vEd.Free;
  end;
end;

{ The conversions of a value to text the migrator writes are in SysUtils, which a unit that
  only used the params of the other framework may not have. }
procedure GarantirSysUtils(ATexto: TTextoOriginal);
const
  CFuncoes: array[0..4] of string = ('inttostr(', 'booltostr(', 'floattostr(', 'formatdatetime(', 'freeandnil(');
var
  vEd: TEditorUses;
  vTexto: string;
  vInt: integer;
  vTem: boolean;
begin
  vTexto := LowerCase(string(ATexto.Resultado));
  vTem := False;
  for vInt := 0 to High(CFuncoes) do
    vTem := vTem or (Pos(CFuncoes[vInt], vTexto) > 0);
  if not vTem then
    Exit;
  vEd := TEditorUses.Create(ATexto);
  try
    vTem := vEd.Contem('SysUtils') or vEd.Contem('System.SysUtils');
  finally
    vEd.Free;
  end;
  if not vTem then
    UsesUmaVez(ATexto, 'SysUtils', suImplementation);
end;

{ RAL uses threads (events, pools, plugins), and on Unix an FPC program only has them
  with cthreads as its first unit. A CGI of REST DataWare ran without it. }
procedure GarantirThreads(ATexto: TTextoOriginal);
var
  vEd: TEditorUses;
  vReg: TRegistroUses;
  vInt: integer;
begin
  for vInt := 0 to GUsesPedidas.Count - 1 do
  begin
    vReg := TRegistroUses(GUsesPedidas[vInt]);
    if (vReg.Id = ATexto.Id) and (vReg.Geracao = ATexto.Geracao) and SameText(vReg.Nome, 'cthreads') then
      Exit;
  end;
  vEd := TEditorUses.Create(ATexto);
  try
    if vEd.Contem('cthreads') or (vEd.Clausula(suPrograma) = nil) or
       (Pos('cthreads', LowerCase(ATexto.Bytes)) > 0) then
      Exit;
    ATexto.Inserir(vEd.Clausula(suPrograma).PalavraFim, #10 + '  {$IFDEF UNIX}cthreads,{$ENDIF}');
    vReg := TRegistroUses.Create;
    vReg.Id := ATexto.Id;
    vReg.Geracao := ATexto.Geracao;
    vReg.Nome := 'cthreads';
    vReg.Secao := suPrograma;
    vReg.Edicao := -1;
    GUsesPedidas.Add(vReg);
  finally
    vEd.Free;
  end;
end;

{ TAnalise }

constructor TAnalise.Create(AArq: TArquivoMigrado; AApiDe, AApiPara: TApi);
begin
  inherited Create;
  FArq := AArq;
  FTexto := AArq.Texto;
  FApiDe := AApiDe;
  FApiPara := AApiPara;
  FImplTok := -1;
  FClasses := TObjectList.Create(True);
  FDecls := TObjectList.Create(True);
  FMetodos := TObjectList.Create(True);
  FRotinas := TObjectList.Create(True);
  FNomesNovos := TStringList.Create;
  FNomesNovos.CaseSensitive := False;
  FPilha := TList.Create;
  FPilhaClasse := TList.Create;
  FRotPend := TList.Create;
  FToks := TokenizarPascal(FTexto.Bytes, FTexto.InicioConteudo);
  Escanear;
end;

destructor TAnalise.Destroy;
begin
  FToks.Free;
  FClasses.Free;
  FDecls.Free;
  FMetodos.Free;
  FRotinas.Free;
  FNomesNovos.Free;
  FPilha.Free;
  FPilhaClasse.Free;
  FRotPend.Free;
  inherited Destroy;
end;

/// Whether the project lists the file: same unit name and, with `in '...'`, same path
function ProjetoTem(AProjeto, AArq: TArquivoMigrado): boolean;
var
  vEd: TEditorUses;
  vItem: TItemUses;
begin
  Result := AProjeto = AArq;
  if Result then
    Exit;
  vEd := TEditorUses.Create(AProjeto.Texto);
  try
    vItem := vEd.Achar(ChangeFileExt(ExtractFileName(AArq.Caminho), ''));
    if vItem = nil then
      Exit;
    if vItem.Arquivo = '' then
      Exit(SameText(ExtractFilePath(AProjeto.Caminho), ExtractFilePath(AArq.Caminho)));
    Result := SameText(AArq.Caminho, ExpandFileName(ExtractFilePath(AProjeto.Caminho) +
      StringReplace(vItem.Arquivo, '\', PathDelim, [rfReplaceAll])));
  finally
    vEd.Free;
  end;
end;

procedure GerarUnitDeApoio(AContexto: TContextoMigracao; const AUnit: string;
  AArq: TArquivoMigrado);
const
  // the support units that use another one
  CUsa: array[0..1] of array[0..1] of string = (('RALMigRDWClient', 'RALMigRDWAddress'),
    ('RALMigRDWAuth', 'RALMigRDW'));
var
  vDpr: TList;
  vInt: integer;
  vFez: boolean;

  function Modelo: string;
  begin
    Result := ModeloDeUnit(AUnit);
    if SameText(AUnit, 'RALMigRDWClient') and SameText(AContexto.Passo.De, 'restdw2ral') then
      Result := StringReplace(Result, 'RDWRaisesWithError = True', 'RDWRaisesWithError = False', []);
  end;

  procedure Gerar(AProjeto: TArquivoMigrado);
  begin
    vFez := True;
    if AContexto.Conjunto.Buscar(ExtractFilePath(AProjeto.Caminho) + AUnit + '.pas') = nil then
      AContexto.Conjunto.CriarArquivo(ExtractFilePath(AProjeto.Relativo) + AUnit + '.pas',
        Modelo).Apoio := True;
    if AProjeto.Tipo = taDpr then
      UsesUmaVez(AProjeto.Texto, AUnit, suPrograma, AUnit + '.pas')
    else
      UsesUmaVez(AProjeto.Texto, AUnit, suPrograma);
    if AProjeto.Tipo = taLpr then
      GarantirThreads(AProjeto.Texto);
  end;

begin
  for vInt := 0 to High(CUsa) do
    if SameText(AUnit, CUsa[vInt][0]) then
      GerarUnitDeApoio(AContexto, CUsa[vInt][1], AArq);
  vFez := False;
  vDpr := TList.Create;
  try
    AContexto.Conjunto.Listar([taDpr, taLpr], vDpr);
    for vInt := 0 to vDpr.Count - 1 do
      if ProjetoTem(TArquivoMigrado(vDpr[vInt]), AArq) then
        Gerar(TArquivoMigrado(vDpr[vInt]));
    // a unit no project lists, found by the search path: the projects of its
    // folder or of a folder above it
    if not vFez then
      for vInt := 0 to vDpr.Count - 1 do
        if SameText(Copy(AArq.Caminho, 1, Length(ExtractFilePath(TArquivoMigrado(vDpr[vInt]).Caminho))),
           ExtractFilePath(TArquivoMigrado(vDpr[vInt]).Caminho)) then
          Gerar(TArquivoMigrado(vDpr[vInt]));
    if not vFez then
      for vInt := 0 to vDpr.Count - 1 do
        Gerar(TArquivoMigrado(vDpr[vInt]));
  finally
    vDpr.Free;
  end;
end;

function TAnalise.GetClasseCount: integer;
begin
  Result := FClasses.Count;
end;

function TAnalise.GetClasse(AIndex: integer): TClasseLocal;
begin
  Result := TClasseLocal(FClasses[AIndex]);
end;

function TAnalise.GetMetodoCount: integer;
begin
  Result := FMetodos.Count;
end;

function TAnalise.GetMetodo(AIndex: integer): TMetodoDecl;
begin
  Result := TMetodoDecl(FMetodos[AIndex]);
end;

function TAnalise.N(i: integer): string;
begin
  if (i < 0) or (i >= FToks.Count) then
    Exit('');
  Result := SemE(FToks.Texto(i));
end;

function TAnalise.EhId(i: integer): boolean;
begin
  Result := (i >= 0) and (i < FToks.Count) and (FToks[i].Tipo = ttIdentificador);
end;

function TAnalise.EhSimb(i: integer; const S: string): boolean;
begin
  Result := (i >= 0) and (i < FToks.Count) and FToks.EhSimbolo(i, S);
end;

function TAnalise.EhPal(i: integer; const S: string): boolean;
begin
  Result := (i >= 0) and (i < FToks.Count) and (FToks[i].Tipo = ttPalavraChave) and
    SameText(FToks.Texto(i), S);
end;

function TAnalise.IdIs(i: integer; const ANome: string): boolean;
begin
  Result := EhId(i) and SameText(N(i), ANome);
end;

function TAnalise.Fecha(i: integer): integer;
var
  vDepth, j: integer;
begin
  vDepth := 0;
  for j := i to FToks.Count - 1 do
  begin
    if EhSimb(j, '(') or EhSimb(j, '[') then
      Inc(vDepth)
    else if EhSimb(j, ')') or EhSimb(j, ']') then
    begin
      Dec(vDepth);
      if vDepth = 0 then
        Exit(j);
    end;
  end;
  Result := FToks.Count;
end;

function TAnalise.FechaAntes(i: integer): integer;
var
  vDepth, j: integer;
begin
  vDepth := 0;
  for j := i downto 0 do
  begin
    if EhSimb(j, ')') or EhSimb(j, ']') then
      Inc(vDepth)
    else if EhSimb(j, '(') or EhSimb(j, '[') then
    begin
      Dec(vDepth);
      if vDepth = 0 then
        Exit(j);
    end;
  end;
  Result := -1;
end;

function TAnalise.ProxPV(i: integer): integer;
var
  vDepth, j: integer;
begin
  vDepth := 0;
  j := i;
  while j < FToks.Count do
  begin
    if EhSimb(j, '(') or EhSimb(j, '[') then
      Inc(vDepth)
    else if EhSimb(j, ')') or EhSimb(j, ']') then
      Dec(vDepth)
    else if (vDepth <= 0) and EhSimb(j, ';') then
      Exit(j);
    Inc(j);
  end;
  Result := FToks.Count;
end;

function TAnalise.Bruto(AIni, ATam: integer): string;
begin
  SetString(Result, PAnsiChar(Pointer(FTexto.Bytes)) + AIni - 1, ATam);
  if FTexto.Codificacao = cdAnsi then
    Result := Latin1ParaUtf8(Result);
end;

function TAnalise.Fatia(a, b: integer): string;
begin
  if (a < 0) or (b < a) or (b >= FToks.Count) then
    Exit('');
  Result := Bruto(FToks[a].Inicio, FToks[b].Fim - FToks[a].Inicio);
end;

function TAnalise.Linha(i: integer): integer;
begin
  Result := FTexto.LinhaDoOffset(FToks[i].Inicio);
end;

function TAnalise.IniciaLinha(i: integer): boolean;
var
  vLin: integer;
  vOff: integer;
begin
  vLin := Linha(i);
  vOff := FTexto.LinhaInicio(vLin);
  Result := Trim(Bruto(vOff, FToks[i].Inicio - vOff)) = '';
end;

function TAnalise.FimDeLinhaDepois(i: integer): boolean;
var
  vLin: integer;
  vOff: integer;
begin
  vLin := FTexto.LinhaDoOffset(FToks[i].Fim - 1);
  vOff := FTexto.LinhaFim(vLin);
  Result := Trim(Bruto(FToks[i].Fim, vOff - FToks[i].Fim)) = '';
end;

{ scanner }

function TAnalise.EmCodigo: boolean;
begin
  if FPilha.Count > 0 then
    Result := IntDe(FPilha[FPilha.Count - 1]) = 1
  else
    Result := FInit;
end;

procedure TAnalise.Empilhar(AKind, AClasse: integer);
begin
  FPilha.Add(PtrDe(AKind));
  FPilhaClasse.Add(PtrDe(AClasse));
end;

procedure TAnalise.Desempilhar(i: integer);
var
  vKind, vCls: integer;
begin
  if FPilha.Count = 0 then
    Exit;
  vKind := IntDe(FPilha[FPilha.Count - 1]);
  vCls := IntDe(FPilhaClasse[FPilhaClasse.Count - 1]);
  FPilha.Delete(FPilha.Count - 1);
  FPilhaClasse.Delete(FPilhaClasse.Count - 1);
  if (vKind = 2) and (vCls >= 0) then
    TClasseLocal(FClasses[vCls]).Fim := i;
  if (vKind = 1) and (FPilha.Count = 0) and (FRotPend.Count > 0) then
  begin
    TRotina(FRotinas[IntDe(FRotPend[FRotPend.Count - 1])]).Fim := i;
    FRotPend.Delete(FRotPend.Count - 1);
  end;
end;

function TAnalise.DonoAtual: string;
var
  vCls: integer;
begin
  Result := '';
  if (FPilha.Count > 0) and (IntDe(FPilha[FPilha.Count - 1]) = 2) then
  begin
    vCls := IntDe(FPilhaClasse[FPilhaClasse.Count - 1]);
    if vCls >= 0 then
      Result := TClasseLocal(FClasses[vCls]).Nome;
  end;
end;

function TAnalise.RotinaAtual: integer;
begin
  Result := -1;
  if (FPilha.Count > 0) and (IntDe(FPilha[FPilha.Count - 1]) = 2) then
    Exit;
  if FRotPend.Count > 0 then
    Result := IntDe(FRotPend[FRotPend.Count - 1]);
end;

procedure TAnalise.AddDecl(const ANome, ATipo, ADono: string; ATok, ARotina: integer);
var
  vDecl: TDecl;
begin
  vDecl := TDecl.Create;
  vDecl.Nome := ANome;
  vDecl.Tipo := ATipo;
  vDecl.Dono := ADono;
  vDecl.Tok := ATok;
  vDecl.Rotina := ARotina;
  FDecls.Add(vDecl);
end;

procedure TAnalise.Escanear;
var
  i: integer;
begin
  i := 0;
  while i < FToks.Count do
  begin
    case FToks[i].Tipo of
      ttPalavraChave: i := TratarChave(i);
      ttIdentificador: i := TratarIdent(i);
    else
      Inc(i);
    end;
  end;
end;

function TAnalise.TratarChave(i: integer): integer;
var
  vTxt: string;
begin
  Result := i + 1;
  vTxt := LowerCase(FToks.Texto(i));
  if vTxt = 'unit' then
  begin
    if FToks.Anterior(i) < 0 then
      FEhUnit := True;
  end
  else if vTxt = 'implementation' then
  begin
    if FPilha.Count = 0 then
      FImplTok := i;
  end
  else if (vTxt = 'initialization') or (vTxt = 'finalization') then
    FInit := True
  else if (vTxt = 'begin') or (vTxt = 'try') or (vTxt = 'asm') then
    Empilhar(1, -1)
  else if vTxt = 'case' then
  begin
    if EmCodigo then
      Empilhar(1, -1);
  end
  else if vTxt = 'record' then
    Empilhar(2, -1)
  else if vTxt = 'end' then
    Desempilhar(i)
  else if vTxt = 'class' then
    Result := TratarClasse(i)
  else if (vTxt = 'object') or (vTxt = 'interface') then
  begin
    if EhSimb(FToks.Anterior(i), '=') then
      Empilhar(2, -1);
  end
  else if (vTxt = 'procedure') or (vTxt = 'function') or (vTxt = 'constructor') or
    (vTxt = 'destructor') or (vTxt = 'operator') then
    Result := TratarCabecalho(i)
  else if vTxt = 'property' then
    Result := TratarPropriedade(i);
end;

function TAnalise.TratarIdent(i: integer): integer;
begin
  Result := i + 1;
  if not DeclPermitida(i) then
    Exit;
  if EhSimb(FToks.Anterior(i), '.') then
    Exit;
  Result := TentarDecl(i);
end;

function TAnalise.DeclPermitida(i: integer): boolean;
var
  vAnt: integer;
begin
  if FPilha.Count = 0 then
    Exit(not FInit);
  if IntDe(FPilha[FPilha.Count - 1]) = 2 then
    Exit(True);
  vAnt := FToks.Anterior(i);
  Result := EhPal(vAnt, 'var') or EhPal(vAnt, 'const');
end;

function TAnalise.LerTipo(q: integer; out ATipo: string): integer;
var
  k: integer;
begin
  ATipo := '';
  if EhSimb(q, '^') then
    q := FToks.Proximo(q);
  if (q < FToks.Count) and (EhId(q) or EhPal(q, 'string')) then
  begin
    ATipo := N(q);
    k := q;
    while EhSimb(FToks.Proximo(k), '.') and EhId(FToks.Proximo(FToks.Proximo(k))) do
    begin
      k := FToks.Proximo(FToks.Proximo(k));
      ATipo := N(k);
    end;
    Result := FToks.Proximo(k);
  end
  else
    Result := q;
end;

function TAnalise.TentarDecl(i: integer): integer;
var
  vNomes: TList;
  j, p, q, vInt: integer;
  vTipo, vDono: string;
  vRot: integer;
begin
  Result := i + 1;
  vNomes := TList.Create;
  try
    vNomes.Add(PtrDe(i));
    j := i;
    while True do
    begin
      p := FToks.Proximo(j);
      if not EhSimb(p, ',') then
        Break;
      q := FToks.Proximo(p);
      if not EhId(q) then
        Exit;
      vNomes.Add(PtrDe(q));
      j := q;
    end;
    p := FToks.Proximo(j);
    if not EhSimb(p, ':') then
      Exit;
    Result := LerTipo(FToks.Proximo(p), vTipo);
    vDono := DonoAtual;
    vRot := RotinaAtual;
    for vInt := 0 to vNomes.Count - 1 do
      AddDecl(N(IntDe(vNomes[vInt])), vTipo, vDono, IntDe(vNomes[vInt]), vRot);
  finally
    vNomes.Free;
  end;
end;

function TAnalise.TratarPropriedade(i: integer): integer;
var
  j, p: integer;
  vTipo: string;
begin
  Result := i + 1;
  j := FToks.Proximo(i);
  if not EhId(j) then
    Exit;
  Result := j + 1;
  p := FToks.Proximo(j);
  if EhSimb(p, '[') then
    p := FToks.Proximo(Fecha(p));
  if EhSimb(p, ':') then
  begin
    Result := LerTipo(FToks.Proximo(p), vTipo);
    AddDecl(N(j), vTipo, DonoAtual, j, -1);
  end;
end;

function TAnalise.ChamadaClasseEhBloco(i: integer; out ANome, AAnc: string;
  out ASemCorpo: boolean): boolean;
var
  vPrev, vNxt, vFim, p, q: integer;
  vTmp: string;
begin
  Result := False;
  ANome := '';
  AAnc := '';
  ASemCorpo := False;
  vPrev := FToks.Anterior(i);
  if not EhSimb(vPrev, '=') then
    Exit;
  vNxt := FToks.Proximo(i);
  if EhPal(vNxt, 'of') then
    Exit;
  while IdIs(vNxt, 'sealed') or IdIs(vNxt, 'abstract') do
    vNxt := FToks.Proximo(vNxt);
  p := FToks.Anterior(vPrev);
  if EhSimb(p, '>') then
  begin
    while (p >= 0) and not EhSimb(p, '<') do
      p := FToks.Anterior(p);
    p := FToks.Anterior(p);
  end;
  ANome := N(p);
  if EhSimb(vNxt, '(') then
  begin
    q := FToks.Proximo(vNxt);
    LerTipo(q, vTmp);
    AAnc := vTmp;
    vFim := Fecha(vNxt);
    if EhSimb(FToks.Proximo(vFim), ';') then
      ASemCorpo := True;
  end
  else if EhSimb(vNxt, ';') then
    ASemCorpo := True;
  Result := True;
end;

function TAnalise.TratarClasse(i: integer): integer;
var
  vNome, vAnc: string;
  vSemCorpo: boolean;
  vCls: TClasseLocal;
  vIdx: integer;
begin
  Result := i + 1;
  if not ChamadaClasseEhBloco(i, vNome, vAnc, vSemCorpo) then
    Exit;
  vIdx := -1;
  if vNome <> '' then
  begin
    vCls := TClasseLocal.Create;
    vCls.Nome := vNome;
    vCls.Ancestral := vAnc;
    vCls.Ini := i;
    vCls.Fim := -1;
    if vSemCorpo then
      vCls.Fim := i;
    vIdx := FClasses.Add(vCls);
  end;
  if not vSemCorpo then
    Empilhar(2, vIdx);
end;

procedure TAnalise.VerDiretivas(k: integer; out ASobrescreve, ASemCorpo: boolean);
var
  p, q: integer;
  vNome: string;
begin
  ASobrescreve := False;
  ASemCorpo := False;
  p := ProxPV(k);
  while p < FToks.Count do
  begin
    q := FToks.Proximo(p);
    if (q >= FToks.Count) or not (FToks[q].Tipo in [ttIdentificador, ttPalavraChave]) then
      Break;
    vNome := LowerCase(N(q));
    if Pos(',' + vNome + ',', CDiretivas) = 0 then
      Break;
    if vNome = 'override' then
      ASobrescreve := True
    else if (vNome = 'forward') or (vNome = 'external') then
      ASemCorpo := True;
    p := ProxPV(q);
  end;
end;

function TAnalise.FimDasDiretivas(APv: integer): integer;
var
  p, q: integer;
begin
  Result := APv;
  while EhSimb(Result, ';') do
  begin
    q := FToks.Proximo(Result);
    if (q < 0) or (q >= FToks.Count) or not (FToks[q].Tipo in [ttIdentificador, ttPalavraChave]) or
       (Pos(',' + LowerCase(N(q)) + ',', CDiretivas) = 0) then
      Break;
    p := ProxPV(q);
    if p >= FToks.Count then
      Break;
    Result := p;
  end;
end;

procedure TAnalise.LerParametros(a, b, ARotina: integer);
var
  k, j, p: integer;
  vNomes: TList;
  vTipo: string;
  vInt: integer;
begin
  k := a + 1;
  vNomes := TList.Create;
  try
    while k < b do
    begin
      while EhPal(k, 'var') or EhPal(k, 'const') or EhPal(k, 'out') do
        k := FToks.Proximo(k);
      vNomes.Clear;
      j := k;
      while EhId(j) do
      begin
        vNomes.Add(PtrDe(j));
        p := FToks.Proximo(j);
        if EhSimb(p, ',') then
          j := FToks.Proximo(p)
        else
        begin
          j := p;
          Break;
        end;
      end;
      if EhSimb(j, ':') then
      begin
        LerTipo(FToks.Proximo(j), vTipo);
        for vInt := 0 to vNomes.Count - 1 do
          AddDecl(N(IntDe(vNomes[vInt])), vTipo, '', IntDe(vNomes[vInt]), ARotina);
      end;
      k := ProxPV(j);
      if k >= b then
        Break;
      k := FToks.Proximo(k);
    end;
  finally
    vNomes.Free;
  end;
end;

function TAnalise.TratarCabecalho(i: integer): integer;
var
  j, vFimNome, vParIni, vParFim, p, vCls, vRot: integer;
  vDono, vNome: string;
  vOvr, vSem: boolean;
  vMet: TMetodoDecl;
  vRotina: TRotina;
  vTop: integer;
begin
  Result := i + 1;
  j := FToks.Proximo(i);
  if not EhId(j) then
    Exit;
  vNome := N(j);
  vDono := '';
  vFimNome := j;
  while EhSimb(FToks.Proximo(vFimNome), '.') and EhId(FToks.Proximo(FToks.Proximo(vFimNome))) do
  begin
    if vDono = '' then
      vDono := vNome
    else
      vDono := vDono + '.' + vNome;
    vFimNome := FToks.Proximo(FToks.Proximo(vFimNome));
    vNome := N(vFimNome);
  end;
  Result := vFimNome + 1;
  p := FToks.Proximo(vFimNome);
  vParIni := -1;
  vParFim := -1;
  if EhSimb(p, '(') then
  begin
    vParIni := p;
    vParFim := Fecha(p);
    Result := vParFim + 1;
  end;
  if (vParFim >= 0) then
    p := vParFim
  else
    p := vFimNome;
  if FPilha.Count > 0 then
  begin
    vTop := IntDe(FPilha[FPilha.Count - 1]);
    if vTop = 2 then
    begin
      VerDiretivas(p + 1, vOvr, vSem);
      vCls := IntDe(FPilhaClasse[FPilhaClasse.Count - 1]);
      vMet := TMetodoDecl.Create;
      if vCls >= 0 then
        vMet.Classe := TClasseLocal(FClasses[vCls]).Nome;
      vMet.Nome := vNome;
      vMet.Tok := vFimNome;
      vMet.Sobrescreve := vOvr;
      FMetodos.Add(vMet);
    end;
    Exit;
  end;
  if FInit or (FEhUnit and (FImplTok < 0)) then
    Exit;
  VerDiretivas(p + 1, vOvr, vSem);
  if vSem then
    Exit;
  vRotina := TRotina.Create;
  vRotina.Ini := i;
  vRotina.Fim := -1;
  vRotina.Dono := vDono;
  vRotina.Nome := vNome;
  if EhSimb(FToks.Proximo(p), ':') then
    LerTipo(FToks.Proximo(FToks.Proximo(p)), vRotina.ResultTipo);
  vRot := FRotinas.Add(vRotina);
  FRotPend.Add(PtrDe(vRot));
  if vParIni >= 0 then
    LerParametros(vParIni, vParFim, vRot);
end;

{ lookups }

function TAnalise.Contem(AIni, ATok: integer): boolean;
var
  vRot: TRotina;
  vFim: integer;
begin
  vRot := TRotina(FRotinas[AIni]);
  vFim := vRot.Fim;
  if vFim < 0 then
    vFim := FToks.Count;
  Result := (ATok >= vRot.Ini) and (ATok <= vFim);
end;

function TAnalise.FimDaRotina(AIni: integer): integer;
var
  vInt: integer;
begin
  Result := -1;
  for vInt := 0 to FRotinas.Count - 1 do
    if TRotina(FRotinas[vInt]).Ini = AIni then
      Exit(TRotina(FRotinas[vInt]).Fim);
end;

function TAnalise.DonaDeLocalSemUso(AArq: TArquivoMigrado; AIni: integer): integer;
var
  vInt, vLocal, vDona, k: integer;
begin
  Result := -1;
  vLocal := -1;
  vDona := -1;
  for vInt := 0 to FRotinas.Count - 1 do
    if TRotina(FRotinas[vInt]).Ini = AIni then
      vLocal := vInt;
  if (vLocal < 0) or (TRotina(FRotinas[vLocal]).Fim < 0) then
    Exit;
  for vInt := 0 to FRotinas.Count - 1 do
    if (vInt <> vLocal) and (TRotina(FRotinas[vInt]).Fim > TRotina(FRotinas[vLocal]).Fim) and
       (TRotina(FRotinas[vInt]).Ini < AIni) and
       ((vDona < 0) or (TRotina(FRotinas[vInt]).Ini > TRotina(FRotinas[vDona]).Ini)) then
      vDona := vInt;
  if vDona < 0 then
    Exit;
  for k := TRotina(FRotinas[vDona]).Ini to TRotina(FRotinas[vDona]).Fim do
    if ((k < AIni) or (k > TRotina(FRotinas[vLocal]).Fim)) and
       EhId(k) and SameText(Fatia(k, k), TRotina(FRotinas[vLocal]).Nome) and
       not EmLocalSemUso(k) and not DentroDeDesativado(AArq, FToks[k].Inicio) then
      Exit;
  Result := TRotina(FRotinas[vDona]).Ini;
end;

function TAnalise.NomeDaRotina(AIni: integer): string;
var
  vInt: integer;
begin
  Result := '';
  for vInt := 0 to FRotinas.Count - 1 do
    if TRotina(FRotinas[vInt]).Ini = AIni then
    begin
      Result := TRotina(FRotinas[vInt]).Nome;
      if TRotina(FRotinas[vInt]).Dono <> '' then
        Result := TRotina(FRotinas[vInt]).Dono + '.' + Result;
      Exit;
    end;
end;

function TAnalise.RotinaDe(ATok: integer): integer;
var
  vInt: integer;
begin
  Result := -1;
  for vInt := 0 to FRotinas.Count - 1 do
    if Contem(vInt, ATok) then
      if (Result < 0) or (TRotina(FRotinas[vInt]).Ini > TRotina(FRotinas[Result]).Ini) then
        Result := vInt;
end;

function TAnalise.DonoDaRotina(ATok: integer): string;
var
  vRot: integer;
begin
  Result := '';
  vRot := RotinaDe(ATok);
  if vRot >= 0 then
    Result := TRotina(FRotinas[vRot]).Dono;
end;

function TAnalise.BuscarClasseLocal(const ANome: string): TClasseLocal;
var
  vInt: integer;
begin
  Result := nil;
  for vInt := 0 to FClasses.Count - 1 do
    if SameText(TClasseLocal(FClasses[vInt]).Nome, ANome) then
      Exit(TClasseLocal(FClasses[vInt]));
end;

function TAnalise.CampoDe(const AClasse, ANome: string): TDecl;
var
  vInt, vProf: integer;
  vDecl: TDecl;
  vClasse: string;
  vCls: TClasseLocal;
begin
  Result := nil;
  vClasse := AClasse;
  vProf := 0;
  while (vClasse <> '') and (vProf < 20) do
  begin
    for vInt := 0 to FDecls.Count - 1 do
    begin
      vDecl := TDecl(FDecls[vInt]);
      if (vDecl.Rotina < 0) and SameText(vDecl.Dono, vClasse) and SameText(vDecl.Nome, ANome) then
        Exit(vDecl);
    end;
    vCls := BuscarClasseLocal(vClasse);
    if vCls = nil then
      Break;
    vClasse := vCls.Ancestral;
    Inc(vProf);
  end;
end;

function TAnalise.BuscarDecl(const ANome: string; ATok: integer): TDecl;
var
  vInt, vRot, vMelhor: integer;
  vDecl: TDecl;
  vRotina: TRotina;
begin
  Result := nil;
  vMelhor := -1;
  vRot := RotinaDe(ATok);
  // locals and parameters of the routine and of the ones that contain it
  for vInt := 0 to FRotinas.Count - 1 do
    if Contem(vInt, ATok) then
      if (vMelhor < 0) or (TRotina(FRotinas[vInt]).Ini > TRotina(FRotinas[vMelhor]).Ini) then
        vMelhor := vInt;
  while vMelhor >= 0 do
  begin
    for vInt := 0 to FDecls.Count - 1 do
    begin
      vDecl := TDecl(FDecls[vInt]);
      if (vDecl.Rotina = vMelhor) and SameText(vDecl.Nome, ANome) then
        Exit(vDecl);
    end;
    // next outer routine
    vRotina := TRotina(FRotinas[vMelhor]);
    vRot := -1;
    for vInt := 0 to FRotinas.Count - 1 do
      if (vInt <> vMelhor) and Contem(vInt, ATok) and (TRotina(FRotinas[vInt]).Ini < vRotina.Ini) then
        if (vRot < 0) or (TRotina(FRotinas[vInt]).Ini > TRotina(FRotinas[vRot]).Ini) then
          vRot := vInt;
    vMelhor := vRot;
  end;
  // fields of the class of the routine
  vRot := RotinaDe(ATok);
  if (vRot >= 0) and (TRotina(FRotinas[vRot]).Dono <> '') then
  begin
    Result := CampoDe(TRotina(FRotinas[vRot]).Dono, ANome);
    if Result <> nil then
      Exit;
  end;
  for vInt := 0 to FDecls.Count - 1 do
  begin
    vDecl := TDecl(FDecls[vInt]);
    if (vDecl.Rotina < 0) and (vDecl.Dono = '') and SameText(vDecl.Nome, ANome) then
      Exit(vDecl);
  end;
end;

function TAnalise.AncestralDe(const ATipo: string): string;
var
  vCls: TClasseLocal;
  vApi: TApiClasse;
begin
  Result := '';
  vCls := BuscarClasseLocal(ATipo);
  if vCls <> nil then
    Exit(vCls.Ancestral);
  vApi := nil;
  if FApiDe <> nil then
    vApi := FApiDe.BuscarClasse(ATipo);
  if (vApi = nil) and (FApiPara <> nil) then
    vApi := FApiPara.BuscarClasse(ATipo);
  if vApi <> nil then
    Result := vApi.Ancestral;
end;

function TAnalise.ClasseConhecida(const ATipo: string): boolean;
begin
  Result := (BuscarClasseLocal(ATipo) <> nil) or
    ((FApiDe <> nil) and (FApiDe.BuscarClasse(ATipo) <> nil)) or
    ((FApiPara <> nil) and (FApiPara.BuscarClasse(ATipo) <> nil));
end;

function TAnalise.TipoCasa(const ATipo: string; APadroes: TStrings): boolean;
var
  vAtual: string;
  vProf, vInt: integer;
begin
  Result := False;
  vAtual := ATipo;
  vProf := 0;
  while (vAtual <> '') and (vProf < 25) do
  begin
    for vInt := 0 to APadroes.Count - 1 do
      if CasaGlob(vAtual, APadroes[vInt]) then
        Exit(True);
    vAtual := AncestralDe(vAtual);
    Inc(vProf);
  end;
end;

function TAnalise.MembroTipo(const ATipo, AMembro: string): string;
var
  vAtual: string;
  vProf: integer;
  vDecl: TDecl;
  vCls: TApiClasse;
  vMem: TApiMembro;
  vApi: integer;
begin
  Result := '';
  if ATipo = '' then
    Exit;
  vAtual := ATipo;
  vProf := 0;
  while (vAtual <> '') and (vProf < 25) do
  begin
    vDecl := CampoDe(vAtual, AMembro);
    if vDecl <> nil then
      Exit(vDecl.Tipo);
    for vApi := 0 to 1 do
    begin
      if vApi = 0 then
        vCls := nil
      else
        vCls := nil;
      if (vApi = 0) and (FApiDe <> nil) then
        vCls := FApiDe.BuscarClasse(vAtual)
      else if (vApi = 1) and (FApiPara <> nil) then
        vCls := FApiPara.BuscarClasse(vAtual);
      if vCls <> nil then
      begin
        vMem := vCls.Buscar(AMembro);
        if (vMem <> nil) and (vMem.Tipo <> '') then
          Exit(vMem.Tipo);
      end;
    end;
    vAtual := AncestralDe(vAtual);
    Inc(vProf);
  end;
end;

function TAnalise.InicioDesignador(AMembro: integer): integer;
var
  p, e, q, r: integer;
begin
  Result := -1;
  p := FToks.Anterior(AMembro);
  if not EhSimb(p, '.') then
    Exit;
  e := FToks.Anterior(p);
  while e >= 0 do
  begin
    if EhSimb(e, ')') or EhSimb(e, ']') then
    begin
      q := FechaAntes(e);
      if q < 0 then
        Exit;
      r := FToks.Anterior(q);
      if EhId(r) or EhSimb(r, ')') or EhSimb(r, ']') then
      begin
        e := r;
        Continue;
      end;
      Exit(q);
    end
    else if EhId(e) or EhPal(e, 'inherited') then
    begin
      r := FToks.Anterior(e);
      if EhSimb(r, '.') then
      begin
        e := FToks.Anterior(r);
        Continue;
      end;
      Exit(e);
    end
    else
      Exit;
  end;
end;

function TAnalise.TipoDesignador(a, b: integer): string;
var
  p, q, vRot, k: integer;
  vNome, vMem: string;
  vDecl: TDecl;
begin
  Result := '';
  if (a < 0) or (a >= FToks.Count) then
    Exit;
  p := a;
  if EhSimb(p, '(') then
  begin
    q := Fecha(p);
    k := p + 1;
    while k < q do
    begin
      if EhPal(k, 'as') then
      begin
        LerTipo(FToks.Proximo(k), Result);
        Break;
      end;
      Inc(k);
    end;
    p := FToks.Proximo(q);
  end
  else if EhId(p) then
  begin
    vNome := N(p);
    q := FToks.Proximo(p);
    if EhSimb(q, '(') and (q <= b) then
    begin
      if ClasseConhecida(vNome) and (BuscarDecl(vNome, p) = nil) then
        Result := vNome;
      p := FToks.Proximo(Fecha(q));
    end
    else
    begin
      if SameText(vNome, 'Self') or SameText(vNome, 'Result') then
      begin
        vRot := RotinaDe(p);
        if vRot >= 0 then
          if SameText(vNome, 'Self') then
            Result := TRotina(FRotinas[vRot]).Dono
          else
            Result := TRotina(FRotinas[vRot]).ResultTipo;
      end
      else
      begin
        vDecl := BuscarDecl(vNome, p);
        if vDecl <> nil then
          Result := vDecl.Tipo;
      end;
      p := q;
    end;
  end
  else
    Exit;
  while (p >= 0) and (p <= b) do
  begin
    if EhSimb(p, '[') then
    begin
      p := FToks.Proximo(Fecha(p));
      Result := '';
    end
    else if EhSimb(p, '.') and EhId(FToks.Proximo(p)) then
    begin
      vMem := N(FToks.Proximo(p));
      Result := MembroTipo(Result, vMem);
      p := FToks.Proximo(FToks.Proximo(p));
      if (p <= b) and EhSimb(p, '(') then
      begin
        p := FToks.Proximo(Fecha(p));
        Result := '';
      end;
    end
    else
      Break;
  end;
end;

function TAnalise.Veredito(AMembro: integer; APadroes: TStrings): integer;
var
  vIni, vFim: integer;
  vTipo: string;
begin
  vIni := InicioDesignador(AMembro);
  if vIni < 0 then
    Exit(vDesconhecido);
  vFim := FToks.Anterior(FToks.Anterior(AMembro));
  vTipo := TipoDesignador(vIni, vFim);
  if vTipo = '' then
    Exit(vDesconhecido);
  if TipoCasa(vTipo, APadroes) then
    Result := vSim
  else
    Result := vNao;
end;

/// Text of the last parameter of a normalized signature ('procedure(A; var B)' -> 'var B')
function UltimoParametro(const AAssinatura: string): string;
var
  vAbre, vFecha, vPos: integer;
begin
  vAbre := Pos('(', AAssinatura);
  vFecha := Length(AAssinatura);
  while (vFecha > 0) and (AAssinatura[vFecha] <> ')') do
    Dec(vFecha);
  if (vAbre = 0) or (vFecha <= vAbre) then
    Exit('');
  Result := Trim(Copy(AAssinatura, vAbre + 1, vFecha - vAbre - 1));
  vPos := Length(Result);
  while (vPos > 0) and (Result[vPos] <> ';') do
    Dec(vPos);
  Result := Trim(Copy(Result, vPos + 1, MaxInt));
end;

/// True when AValor is one of the values of the enum type named by AParam
function TAnalise.ValorDoTipo(const AParam, AValor: string): boolean;
var
  vTipo: TApiTipo;
begin
  Result := False;
  vTipo := nil;
  if FApiDe <> nil then
    vTipo := FApiDe.BuscarTipo(AParam);
  if (vTipo = nil) and (FApiPara <> nil) then
    vTipo := FApiPara.BuscarTipo(AParam);
  if (vTipo <> nil) and (vTipo.Forma = 'enum') then
    Result := vTipo.Valores.IndexOf(AValor) >= 0;
end;

/// Start and end tokens of the last argument of the call that opens at AAbre
function TAnalise.UltimoArgumento(AAbre: integer; out AIni, AFim: integer): boolean;
var
  j, vFecha: integer;
begin
  vFecha := Fecha(AAbre);
  AIni := FToks.Proximo(AAbre);
  AFim := FToks.Anterior(vFecha);
  Result := (vFecha < FToks.Count) and (AIni < vFecha);
  j := AIni;
  while Result and (j < vFecha) do
  begin
    if EhSimb(j, '(') or EhSimb(j, '[') then
      j := Fecha(j)
    else if EhSimb(j, ',') then
      AIni := FToks.Proximo(j);
    j := FToks.Proximo(j);
  end;
  Result := Result and (AIni <= AFim);
end;

/// True when the call already says what the rule is about: the last argument is
/// a value of the enum the signature ends with (behavior written out), or has a
/// type the scanner finds and an overload of the method in the API takes exactly that type in
/// a `var` parameter: the call picks the overload that hands the value back
/// (the synchronous form), not the one with callback and default behavior.
function TAnalise.ChamadaViaVar(AMembro: integer; AClasses: TStrings): boolean;
var
  vAbre, vIni, vFim, vIniRec, vProf, vInt, vApi: integer;
  vTipoArg, vClasse, vParam: string;
  vCls: TApiClasse;
  vMem: TApiMembro;
  vLista: TStringList;
begin
  Result := False;
  vAbre := FToks.Proximo(AMembro);
  if not (EhSimb(vAbre, '(') and UltimoArgumento(vAbre, vIni, vFim)) then
    Exit;
  vTipoArg := TipoDesignador(vIni, vFim);
  vIniRec := InicioDesignador(AMembro);
  if vIniRec < 0 then
    Exit;
  vClasse := TipoDesignador(vIniRec, FToks.Anterior(FToks.Anterior(AMembro)));
  vLista := TStringList.Create;
  try
    vProf := 0;
    while (vClasse <> '') and (vProf < 25) do
    begin
      for vApi := 0 to 1 do
      begin
        vCls := nil;
        if (vApi = 0) and (FApiDe <> nil) then
          vCls := FApiDe.BuscarClasse(vClasse)
        else if (vApi = 1) and (FApiPara <> nil) then
          vCls := FApiPara.BuscarClasse(vClasse);
        if vCls = nil then
          Continue;
        vMem := vCls.Buscar(N(AMembro));
        if vMem = nil then
          Continue;
        for vInt := 0 to vMem.Assinaturas.Count - 1 do
        begin
          vParam := UltimoParametro(vMem.Assinaturas[vInt]);
          if ValorDoTipo(vParam, N(vIni)) and (vIni = vFim) then
            Exit(True);
          if (vTipoArg <> '') and SameText(Copy(vParam, 1, 4), 'var ') then
          begin
            vLista.Clear;
            vLista.Add(Trim(Copy(vParam, 5, MaxInt)));
            if TipoCasa(vTipoArg, vLista) then
              Exit(True);
          end;
        end;
      end;
      vClasse := AncestralDe(vClasse);
      Inc(vProf);
    end;
  finally
    vLista.Free;
  end;
end;

function TAnalise.IdentUsado(const ANome: string): boolean;
var
  i: integer;
begin
  Result := FNomesNovos.IndexOf(ANome) >= 0;
  if Result then
    Exit;
  for i := 0 to FToks.Count - 1 do
    if IdIs(i, ANome) then
      Exit(True);
end;

/// Index of the last token of the statement that starts at token i (the one
/// before the `;`, or before end/else/until/except/finally at depth 0)
function TAnalise.FimDoComando(i: integer): integer;
var
  j, vDepth: integer;
begin
  vDepth := 0;
  j := i;
  while j < FToks.Count do
  begin
    if FToks.EhIgnoravel(j) then
    begin
      Inc(j);
      Continue;
    end;
    if EhSimb(j, '(') or EhSimb(j, '[') then
      Inc(vDepth)
    else if EhSimb(j, ')') or EhSimb(j, ']') then
      Dec(vDepth)
    else if vDepth <= 0 then
    begin
      if EhSimb(j, ';') or EhPal(j, 'end') or EhPal(j, 'else') or EhPal(j, 'until') or
        EhPal(j, 'except') or EhPal(j, 'finally') then
        Exit(FToks.Anterior(j));
    end;
    Inc(j);
  end;
  Result := FToks.Count - 1;
end;

/// True when the statement that starts at a follows `;`, begin, try, finally,
/// except or repeat (so a statement can be put after it or removed)
function TAnalise.ComandoSimples(a: integer): boolean;
var
  p: integer;
begin
  p := FToks.Anterior(a);
  Result := (p < 0) or EhSimb(p, ';') or EhPal(p, 'begin') or EhPal(p, 'try') or
    EhPal(p, 'finally') or EhPal(p, 'except') or EhPal(p, 'repeat');
end;

function TAnalise.ComecaComando(a: integer): boolean;
var
  p: integer;
begin
  p := FToks.Anterior(a);
  Result := ComandoSimples(a) or EhPal(p, 'then') or EhPal(p, 'else') or EhPal(p, 'do') or EhSimb(p, ':');
end;

{ rule helpers }

procedure ArquivosDeCodigo(ARegra: TRegraMigracao; AContexto: TContextoMigracao; ALista: TList);
begin
  AContexto.Conjunto.Listar(TiposDaRegra(ARegra) * CTiposCodigo, ALista);
end;

function NovaAnalise(AArq: TArquivoMigrado; AContexto: TContextoMigracao): TAnalise;
begin
  Result := TAnalise.Create(AArq, AContexto.ApiDe, AContexto.ApiPara);
end;

procedure AddFeito(AContexto: TContextoMigracao; ARegra: TRegraMigracao;
  AAnalise: TAnalise; ATok: integer; const ADescricao: string);
begin
  AContexto.Resultado.AdicionarFeito(ARegra.Id, AAnalise.Arq.Relativo,
    AAnalise.Linha(ATok), ADescricao);
end;

procedure AddManual(AContexto: TContextoMigracao; ARegra: TRegraMigracao;
  AAnalise: TAnalise; ATok: integer; var AMarcas: TMarcas; const ATrechoModelo: string;
  const AFazerPadrao: string; AFazerFixo: boolean = False; const AChave: string = '');
var
  vTrecho, vProblema, vFazer: string;
  vLinha, vInt: integer;
begin
  vLinha := AAnalise.Linha(ATok);
  for vInt := 0 to AContexto.Resultado.ManualCount - 1 do
    if (AContexto.Resultado.Manuais[vInt].Regra = ARegra.Id) and
      (AContexto.Resultado.Manuais[vInt].Arquivo = AAnalise.Arq.Relativo) and
      (AContexto.Resultado.Manuais[vInt].Linha = vLinha) then
      Exit;
  AcrescentarMarca(AMarcas, 'arquivo', AAnalise.Arq.Relativo);
  AcrescentarMarca(AMarcas, 'linha', IntToStr(vLinha));
  vTrecho := PreencherMarcas(ATrechoModelo, AMarcas);
  AcrescentarMarca(AMarcas, 'trecho', vTrecho);
  vProblema := TextoRegra(ARegra, 'descricao' + AChave, AContexto, AMarcas);
  vFazer := TextoRegra(ARegra, 'manual' + AChave, AContexto, AMarcas);
  if AFazerFixo or (vFazer = '') then
    vFazer := PreencherMarcas(AFazerPadrao, AMarcas);
  AContexto.Resultado.AdicionarManual(ARegra.Id, AAnalise.Arq.Relativo, vLinha,
    TextoOuPadrao(vProblema, rsCodSemTexto), vFazer, vTrecho, ARegra.Wiki);
end;

{ identificador-renomear }

function ParteAntesDoPonto(AAn: TAnalise; i: integer; AMapa: TStringList): boolean;
var
  p: integer;
  vNome: string;
  vInt: integer;
begin
  Result := False;
  p := AAn.Toks.Anterior(AAn.Toks.Anterior(i));
  if not AAn.EhId(p) then
    Exit;
  vNome := AAn.N(p);
  for vInt := 0 to AMapa.Count - 1 do
    if SameText(AMapa.Names[vInt], vNome) or SameText(AMapa.ValueFromIndex[vInt], vNome) then
      Exit(True);
  if (AAn.ApiDe <> nil) and (AAn.ApiDe.Unidades.IndexOf(vNome) >= 0) then
    Exit(True);
  if (AAn.ApiPara <> nil) and (AAn.ApiPara.Unidades.IndexOf(vNome) >= 0) then
    Exit(True);
end;

function NovoValidoNaApi(ARegra: TRegraMigracao; AContexto: TContextoMigracao;
  const ANovo: string): boolean;
var
  vEnum: string;
  vTipo: TApiTipo;
begin
  Result := True;
  vEnum := ARegra.Param('enumerado');
  if (vEnum = '') or (AContexto.ApiPara = nil) then
    Exit;
  vTipo := AContexto.ApiPara.BuscarTipo(vEnum);
  if (vTipo = nil) or (vTipo.Valores = nil) then
    Exit;
  Result := vTipo.Valores.IndexOf(ANovo) >= 0;
  if not Result then
    AContexto.Resultado.Erros.Add(ARegra.Id + ': ' + ANovo + ' is not a value of ' + vEnum);
end;

/// proved (vSim) or unknown and not a common name; vNao never matches
function AceitaReceptor(AAn: TAnalise; AMembro: integer; AClasses: TStrings;
  const ANome: string): boolean; forward;

function RenomearEmCodigo(ARegra: TRegraMigracao; AContexto: TContextoMigracao;
  AArq: TArquivoMigrado): integer;
var
  vAn: TAnalise;
  vMapa, vLaz, vRecept: TStringList;
  vForm: TArquivoMigrado;
  i, vInd: integer;
  vNome, vNovo: string;
  vIni: integer;
begin
  Result := 0;
  vMapa := ARegra.Mapa('mapa');
  if vMapa.Count = 0 then
    Exit;
  vLaz := nil;
  vForm := AContexto.Conjunto.FormularioDe(AArq);
  if (vForm <> nil) and SameText(ExtractFileExt(vForm.Relativo), '.lfm') and
     (ARegra.Mapa('mapa-lazarus').Count > 0) then
  begin
    // a Lazarus unit takes the Lazarus names where the rule gives them
    vLaz := TStringList.Create;
    vLaz.Assign(vMapa);
    for i := 0 to ARegra.Mapa('mapa-lazarus').Count - 1 do
      vLaz.Values[ARegra.Mapa('mapa-lazarus').Names[i]] := ARegra.Mapa('mapa-lazarus').ValueFromIndex[i];
    vMapa := vLaz;
  end;
  vRecept := ARegra.Lista('receptores');
  vAn := NovaAnalise(AArq, AContexto);
  try
    for i := 0 to vAn.Toks.Count - 1 do
    begin
      if vAn.Toks[i].Tipo <> ttIdentificador then
        Continue;
      vNome := vAn.N(i);
      vInd := vMapa.IndexOfName(vNome);
      if vInd < 0 then
        Continue;
      vNovo := vMapa.ValueFromIndex[vInd];
      vIni := i;
      if vAn.EhSimb(vAn.Toks.Anterior(i), '.') then
      begin
        // OldUnit.Name: the unit is gone with the name
        if TemNaLista(ARegra.Lista('qualificadores'), vAn.N(vAn.Toks.Anterior(vAn.Toks.Anterior(i)))) then
          vIni := vAn.Toks.Anterior(vAn.Toks.Anterior(i))
        else if not ParteAntesDoPonto(vAn, i, vMapa) and
           not ((vRecept.Count > 0) and AceitaReceptor(vAn, i, vRecept, vNome)) then
          Continue;
      end;
      if not NovoValidoNaApi(ARegra, AContexto, vNovo) then
        Continue;
      if vAn.Toks.Texto(i)[1] = '&' then
        vNovo := '&' + vNovo;
      AArq.Texto.AdicionarEdicao(vAn.Toks[vIni].Inicio, vAn.Toks[i].Fim - vAn.Toks[vIni].Inicio, vNovo);
      AddFeito(AContexto, ARegra, vAn, i,
        PreencherMarcas(rsCodRenomeado, ['de', vAn.Fatia(vIni, i), 'para', vNovo]));
      Inc(Result);
    end;
  finally
    vAn.Free;
    vLaz.Free;
  end;
end;

function RenomearEmFormulario(ARegra: TRegraMigracao; AContexto: TContextoMigracao;
  AArq: TArquivoMigrado): integer;
var
  vForm: TFormulario;
  vMapa: TStringList;
  vLista: TList;
  vInt, vNo: integer;
  vNode: TNoFormulario;
begin
  Result := 0;
  vMapa := ARegra.Mapa('mapa');
  try
    vForm := TFormulario.Create(AArq.Texto);
  except
    on EFormularioInvalido do
      Exit;
  end;
  try
    for vInt := 0 to vMapa.Count - 1 do
    begin
      vLista := vForm.ObjetosDaClasse(vMapa.Names[vInt]);
      try
        for vNo := 0 to vLista.Count - 1 do
        begin
          vNode := TNoFormulario(vLista[vNo]);
          vForm.TrocarClasse(vNode, vMapa.ValueFromIndex[vInt]);
          AContexto.Resultado.AdicionarFeito(ARegra.Id, AArq.Relativo, vNode.LinhaInicio,
            PreencherMarcas(rsCodClasseForm, ['nome', vNode.Nome, 'de', vMapa.Names[vInt],
              'para', vMapa.ValueFromIndex[vInt]]));
          Inc(Result);
        end;
      finally
        vLista.Free;
      end;
    end;
  finally
    vForm.Free;
  end;
end;

function TAcaoIdentificadorRenomear.Aplicar(ARegra: TRegraMigracao;
  AContexto: TContextoMigracao): boolean;
var
  vArqs: TList;
  vInt: integer;
  vArq: TArquivoMigrado;
begin
  Result := True;
  vArqs := TList.Create;
  try
    AContexto.Conjunto.Listar(TiposDaRegra(ARegra), vArqs);
    for vInt := 0 to vArqs.Count - 1 do
    begin
      vArq := TArquivoMigrado(vArqs[vInt]);
      try
        if vArq.Tipo in CTiposCodigo then
          RenomearEmCodigo(ARegra, AContexto, vArq)
        else if vArq.Tipo = taForm then
          RenomearEmFormulario(ARegra, AContexto, vArq);
      except
        on E: Exception do
        begin
          AContexto.Resultado.Erros.Add(ARegra.Id + ': ' + vArq.Relativo + ': ' + E.Message);
          Result := False;
        end;
      end;
    end;
  finally
    vArqs.Free;
  end;
end;

{ padrao-avisar }

function Receptor(AAn: TAnalise; AMembro: integer): string;
var
  vIni, vFim: integer;
begin
  vIni := AAn.InicioDesignador(AMembro);
  vFim := AAn.Toks.Anterior(AAn.Toks.Anterior(AMembro));
  if vIni < 0 then
    Result := ''
  else
    Result := AAn.Fatia(vIni, vFim);
end;

function MembroComum(const ANome: string): boolean;
begin
  Result := Pos(',' + LowerCase(ANome) + ',', CMembrosComuns) > 0;
end;

/// proved (vSim) or unknown and not a common name; vNao never matches
function AceitaReceptor(AAn: TAnalise; AMembro: integer; AClasses: TStrings;
  const ANome: string): boolean;
var
  vVer: integer;
begin
  vVer := AAn.Veredito(AMembro, AClasses);
  Result := (vVer = vSim) or ((vVer = vDesconhecido) and not MembroComum(ANome));
end;

procedure PadraoIdentificador(ARegra: TRegraMigracao; AContexto: TContextoMigracao;
  AAn: TAnalise);
var
  vNomes, vClasse: TStringList;
  vInt, i, vPonto: integer;
  vCls, vMem, vRec: string;
  vMarcas: TMarcas;
begin
  vNomes := CampoLista(ARegra, 'nomes');
  vClasse := TStringList.Create;
  try
    for vInt := 0 to vNomes.Count - 1 do
    begin
      vPonto := Pos('.', vNomes[vInt]);
      if vPonto = 0 then
      begin
        for i := 0 to AAn.Toks.Count - 1 do
          if AAn.IdIs(i, vNomes[vInt]) then
          begin
            vMarcas := Marcas(['nome', AAn.N(i), 'valor', AAn.N(i)]);
            AddManual(AContexto, ARegra, AAn, i, vMarcas, ARegra.Param('trecho'), rsCodSemTexto);
          end;
        Continue;
      end;
      vCls := Copy(vNomes[vInt], 1, vPonto - 1);
      vMem := Copy(vNomes[vInt], vPonto + 1, MaxInt);
      vClasse.Clear;
      vClasse.Add(vCls);
      for i := 0 to AAn.Toks.Count - 1 do
      begin
        if not (AAn.IdIs(i, vMem) and AAn.EhSimb(AAn.Toks.Anterior(i), '.')) then
          Continue;
        if not AceitaReceptor(AAn, i, vClasse, vMem) then
          Continue;
        vRec := Receptor(AAn, i);
        vMarcas := Marcas(['nome', vMem, 'valor', vRec + '.' + vMem, 'variavel', vRec,
          'classe', vCls]);
        AddManual(AContexto, ARegra, AAn, i, vMarcas, ARegra.Param('trecho'), rsCodSemTexto);
      end;
    end;
  finally
    vNomes.Free;
    vClasse.Free;
  end;
end;

/// `Get(url, cb)` -> `Get(url, cb, ebMultiThread)`: appends the rule's `acrescentar`
/// as the last argument when the call is provably the callback overload (receiver
/// proved, exactly two arguments, the second `nil`, `@Handler` or of a known type).
/// False leaves the call to the manual item
function AcrescentarArgumento(ARegra: TRegraMigracao; AContexto: TContextoMigracao;
  AAn: TAnalise; AMembro: integer; AClasses: TStrings): boolean;
var
  vAbre, vFecha, vIni, vFim, j, vVirgulas: integer;
  vMarcas: TMarcas;
begin
  Result := False;
  if (ARegra.Param('acrescentar') = '') or (AAn.Veredito(AMembro, AClasses) <> vSim) then
    Exit;
  vAbre := AAn.Toks.Proximo(AMembro);
  if not (AAn.EhSimb(vAbre, '(') and AAn.UltimoArgumento(vAbre, vIni, vFim)) then
    Exit;
  vFecha := AAn.Fecha(vAbre);
  vVirgulas := 0;
  j := AAn.Toks.Proximo(vAbre);
  while j < vFecha do
  begin
    if AAn.EhPal(j, 'begin') or AAn.EhPal(j, 'procedure') or AAn.EhPal(j, 'function') then
      Exit;
    if AAn.EhSimb(j, '(') or AAn.EhSimb(j, '[') then
      j := AAn.Fecha(j)
    else if AAn.EhSimb(j, ',') then
      Inc(vVirgulas);
    j := AAn.Toks.Proximo(j);
  end;
  if vVirgulas <> 1 then
    Exit;
  if not (AAn.EhSimb(vIni, '@') or AAn.IdIs(vIni, 'nil') or AAn.EhPal(vIni, 'nil') or
    (AAn.TipoDesignador(vIni, vFim) <> '')) then
    Exit;
  AAn.Texto.AdicionarEdicao(AAn.Toks[vFim].Fim, 0, ', ' + ARegra.Param('acrescentar'));
  if ARegra.Param('acrescentar-unit') <> '' then
  begin
    if AAn.EhUnit then
      UsesUmaVez(AAn.Texto, ARegra.Param('acrescentar-unit'), suImplementation)
    else
      UsesUmaVez(AAn.Texto, ARegra.Param('acrescentar-unit'), suPrograma);
  end;
  vMarcas := Marcas(['nome', AAn.N(AMembro), 'variavel', Receptor(AAn, AMembro)]);
  AddFeito(AContexto, ARegra, AAn, AMembro, TextoRegra(ARegra, 'feito', AContexto, vMarcas));
  Result := True;
end;

procedure PadraoChamada(ARegra: TRegraMigracao; AContexto: TContextoMigracao; AAn: TAnalise);
var
  vClasses, vMetodos: TStringList;
  i, vFim: integer;
  vRec, vAnt: string;
  vMarcas: TMarcas;
  p: integer;
begin
  vClasses := CampoLista(ARegra, 'classe');
  vMetodos := CampoLista(ARegra, 'metodos');
  try
    for i := 0 to AAn.Toks.Count - 1 do
    begin
      if not (AAn.EhId(i) and NaLista(AAn.N(i), vMetodos) and
        AAn.EhSimb(AAn.Toks.Anterior(i), '.')) then
        Continue;
      if AAn.EhSimb(AAn.Toks.Proximo(i), ':=') then
        Continue;
      p := AAn.InicioDesignador(i);
      if (p >= 0) and (AAn.EhPal(AAn.Toks.Anterior(p), 'procedure') or
        AAn.EhPal(AAn.Toks.Anterior(p), 'function') or AAn.EhPal(AAn.Toks.Anterior(p), 'constructor') or
        AAn.EhPal(AAn.Toks.Anterior(p), 'destructor')) then
        Continue;
      if not AceitaReceptor(AAn, i, vClasses, AAn.N(i)) then
        Continue;
      // the overload that hands the value back through a var parameter
      // (synchronous, no callback) is not the call the rule is about
      if AAn.ChamadaViaVar(i, vClasses) then
        Continue;
      if AcrescentarArgumento(ARegra, AContexto, AAn, i, vClasses) then
        Continue;
      vRec := Receptor(AAn, i);
      vFim := i;
      if AAn.EhSimb(AAn.Toks.Proximo(i), '(') then
        vFim := AAn.Fecha(AAn.Toks.Proximo(i));
      vAnt := AAn.Fatia(i, vFim);
      vMarcas := Marcas(['nome', AAn.N(i), 'variavel', vRec, 'valor', vRec + '.' + vAnt]);
      AddManual(AContexto, ARegra, AAn, i, vMarcas, ARegra.Param('trecho'), rsCodSemTexto);
    end;
  finally
    vClasses.Free;
    vMetodos.Free;
  end;
end;

procedure PadraoAtribuicao(ARegra: TRegraMigracao; AContexto: TContextoMigracao; AAn: TAnalise);
var
  vClasses, vProps: TStringList;
  i, vFim, vRhs: integer;
  vRec, vValor: string;
  vMarcas: TMarcas;
begin
  vClasses := CampoLista(ARegra, 'classe');
  vProps := CampoLista(ARegra, 'propriedade');
  try
    for i := 0 to AAn.Toks.Count - 1 do
    begin
      if not (AAn.EhId(i) and NaLista(AAn.N(i), vProps) and
        AAn.EhSimb(AAn.Toks.Anterior(i), '.')) then
        Continue;
      vRhs := AAn.Toks.Proximo(i);
      if not AAn.EhSimb(vRhs, ':=') then
        Continue;
      if not AceitaReceptor(AAn, i, vClasses, AAn.N(i)) then
        Continue;
      vFim := AAn.FimDoComando(AAn.Toks.Proximo(vRhs));
      vValor := AAn.Fatia(AAn.Toks.Proximo(vRhs), vFim);
      vRec := Receptor(AAn, i);
      vMarcas := Marcas(['nome', AAn.N(i), 'variavel', vRec, 'valor', vValor]);
      AddManual(AContexto, ARegra, AAn, i, vMarcas, ARegra.Param('trecho'), rsCodSemTexto);
    end;
  finally
    vClasses.Free;
    vProps.Free;
  end;
end;

procedure AtribuicaoEmFormulario(ARegra: TRegraMigracao; AContexto: TContextoMigracao;
  AArq: TArquivoMigrado; ANo: TNoFormulario; AClasses, AProps: TStrings; AAn: TAnalise);
var
  vInt: integer;
  vProp: TPropriedadeForm;
  vMarcas: TMarcas;
  vTrecho, vProblema, vFazer: string;
begin
  if AAn.TipoCasa(ANo.Classe, AClasses) then
    for vInt := 0 to AProps.Count - 1 do
    begin
      vProp := ANo.Propriedade(AProps[vInt]);
      if vProp = nil then
        Continue;
      vMarcas := Marcas(['nome', AProps[vInt], 'variavel', ANo.Nome, 'valor', vProp.ValorBruto,
        'arquivo', AArq.Relativo, 'linha', IntToStr(vProp.LinhaInicio)]);
      vTrecho := PreencherMarcas(ARegra.Param('trecho'), vMarcas);
      AcrescentarMarca(vMarcas, 'trecho', vTrecho);
      vProblema := TextoRegra(ARegra, 'descricao', AContexto, vMarcas);
      vFazer := TextoRegra(ARegra, 'manual', AContexto, vMarcas);
      AContexto.Resultado.AdicionarManual(ARegra.Id, AArq.Relativo, vProp.LinhaInicio,
        TextoOuPadrao(vProblema, rsCodSemTexto), TextoOuPadrao(vFazer, rsCodSemTexto),
        vTrecho, ARegra.Wiki);
    end;
  for vInt := 0 to ANo.FilhoCount - 1 do
    AtribuicaoEmFormulario(ARegra, AContexto, AArq, ANo.Filhos[vInt], AClasses, AProps, AAn);
end;

procedure PadraoAtribuicaoFormulario(ARegra: TRegraMigracao; AContexto: TContextoMigracao;
  AArq: TArquivoMigrado);
var
  vForm: TFormulario;
  vClasses, vProps: TStringList;
  vAn: TAnalise;
  vInt: integer;
begin
  try
    vForm := TFormulario.Create(AArq.Texto);
  except
    on EFormularioInvalido do
      Exit;
  end;
  vClasses := CampoLista(ARegra, 'classe');
  vProps := CampoLista(ARegra, 'propriedade');
  // only the type helpers of TAnalise are used; a form has no Pascal tokens of
  // interest, so the analysis runs on the unit-less text of the form
  vAn := TAnalise.Create(AArq, AContexto.ApiDe, AContexto.ApiPara);
  try
    for vInt := 0 to vForm.RaizCount - 1 do
      AtribuicaoEmFormulario(ARegra, AContexto, AArq, vForm.Raizes[vInt], vClasses, vProps, vAn);
  finally
    vAn.Free;
    vClasses.Free;
    vProps.Free;
    vForm.Free;
  end;
end;

procedure PadraoConversao(ARegra: TRegraMigracao; AContexto: TContextoMigracao; AAn: TAnalise);
var
  vAlvo, vMembro: string;
  i, vFim, vUlt, vIni, vPonto: integer;
  vRec: string;
  vMarcas: TMarcas;
begin
  vAlvo := ARegra.Mapa('padrao').Values['tipo-alvo'];
  vMembro := ARegra.Mapa('padrao').Values['membro'];
  for i := 0 to AAn.Toks.Count - 1 do
  begin
    if not AAn.IdIs(i, vAlvo) then
      Continue;
    vUlt := -1;
    vIni := -1;
    if AAn.EhSimb(AAn.Toks.Proximo(i), '(') then
    begin
      vFim := AAn.Fecha(AAn.Toks.Proximo(i));
      vUlt := AAn.Toks.Anterior(vFim);
      vIni := AAn.Toks.Proximo(AAn.Toks.Proximo(i));
    end
    else if AAn.EhPal(AAn.Toks.Anterior(i), 'as') then
    begin
      vUlt := AAn.Toks.Anterior(AAn.Toks.Anterior(i));
      vIni := AAn.InicioDesignador(vUlt);
    end;
    if (vUlt < 0) or not AAn.IdIs(vUlt, vMembro) or not AAn.EhSimb(AAn.Toks.Anterior(vUlt), '.') then
      Continue;
    vPonto := AAn.Toks.Anterior(vUlt);
    if vIni < 0 then
      vIni := AAn.InicioDesignador(vUlt);
    if vIni < 0 then
      vRec := ''
    else
      vRec := AAn.Fatia(vIni, AAn.Toks.Anterior(vPonto));
    if AAn.EhPal(AAn.Toks.Anterior(i), 'as') and (vIni >= 0) then
      vRec := AAn.Fatia(vIni, AAn.Toks.Anterior(vPonto));
    vMarcas := Marcas(['nome', vMembro, 'variavel', vRec, 'classe', vAlvo,
      'valor', vRec + '.' + vMembro]);
    AddManual(AContexto, ARegra, AAn, i, vMarcas, ARegra.Param('trecho'), rsCodSemTexto);
  end;
end;

function ExisteCaminho(AAn: TAnalise; const AVar: string; ACaminho: TStrings): boolean;
var
  i, p, vSeg, vIni: integer;
  vOk: boolean;
begin
  Result := False;
  for i := 0 to AAn.Toks.Count - 1 do
  begin
    if not (AAn.IdIs(i, ACaminho[0]) and AAn.EhSimb(AAn.Toks.Anterior(i), '.')) then
      Continue;
    vIni := AAn.InicioDesignador(i);
    if vIni < 0 then
      Continue;
    if not SameText(StringReplace(AAn.Fatia(vIni, AAn.Toks.Anterior(AAn.Toks.Anterior(i))), ' ', '', [rfReplaceAll]), AVar) then
      Continue;
    p := i;
    vOk := True;
    for vSeg := 1 to ACaminho.Count - 1 do
    begin
      p := AAn.Toks.Proximo(p);
      if not AAn.EhSimb(p, '.') then
      begin
        vOk := False;
        Break;
      end;
      p := AAn.Toks.Proximo(p);
      if not AAn.IdIs(p, ACaminho[vSeg]) then
      begin
        vOk := False;
        Break;
      end;
    end;
    if vOk then
      Exit(True);
  end;
end;

/// False when the API knows the class and the class has no member called
/// AMembro (e.g. an authentication class that only inherits from a name that
/// matches TRAL*Server); true when there is no API to ask
function ClasseTemCaminho(AAn: TAnalise; const AClasse, AMembro: string): boolean;
begin
  Result := ((AAn.ApiDe = nil) and (AAn.ApiPara = nil)) or
    (AAn.MembroTipo(AClasse, AMembro) <> '');
end;

/// Whether the code gives AVar one of the properties of the list
function ExisteAlgum(AAn: TAnalise; const AVar: string; AProps: TStrings): boolean;
var
  vInt: integer;
  vCaminho: TStringList;
begin
  Result := False;
  vCaminho := TStringList.Create;
  try
    for vInt := 0 to AProps.Count - 1 do
    begin
      vCaminho.Clear;
      Dividir(StringReplace(AProps[vInt], '.', ',', [rfReplaceAll]), vCaminho);
      if (vCaminho.Count > 0) and ExisteCaminho(AAn, AVar, vCaminho) then
        Exit(True);
    end;
  finally
    vCaminho.Free;
  end;
end;

/// The same item may come from two steps (RAL 1.x and then RESTDW2RAL)
function JaAvisado(ARegra: TRegraMigracao; AContexto: TContextoMigracao; const AArquivo, AProblema: string): boolean;
var
  vInt: integer;
begin
  Result := False;
  for vInt := 0 to AContexto.Resultado.ManualCount - 1 do
    if SameText(AContexto.Resultado.Manuais[vInt].Arquivo, AArquivo) and
       (AContexto.Resultado.Manuais[vInt].Regra = ARegra.Id) and
       (AContexto.Resultado.Manuais[vInt].Problema = AProblema) then
      Exit(True);
end;

/// The objects of the form that have none of the properties, when no unit of the
/// project gives them one either
procedure AusenciaEmFormulario(ARegra: TRegraMigracao; AContexto: TContextoMigracao;
  AArq: TArquivoMigrado);
var
  vForm: TFormulario;
  vClasses, vProps: TStringList;
  vAn: TAnalise;
  vArqs: TList;
  vInt: integer;

  function NoCodigo(const ANome: string): boolean;
  var
    k: integer;
    vCod: TAnalise;
  begin
    Result := False;
    for k := 0 to vArqs.Count - 1 do
    begin
      vCod := NovaAnalise(TArquivoMigrado(vArqs[k]), AContexto);
      try
        if ExisteAlgum(vCod, ANome, vProps) then
          Exit(True);
      finally
        vCod.Free;
      end;
    end;
  end;

  procedure Ver(ANo: TNoFormulario);
  var
    k: integer;
    vTem: boolean;
    vMarcas: TMarcas;
    vTexto: string;
  begin
    if vAn.TipoCasa(ANo.Classe, vClasses) then
    begin
      vTem := False;
      for k := 0 to vProps.Count - 1 do
        vTem := vTem or (Trim(ANo.Valor(vProps[k])) <> '');
      if not vTem and not NoCodigo(ANo.Nome) then
      begin
        vMarcas := Marcas(['arquivo', AArq.Relativo, 'linha', IntToStr(ANo.LinhaInicio), 'variavel', ANo.Nome,
          'nome', ANo.Nome, 'classe', ANo.Classe]);
        vTexto := TextoRegra(ARegra, 'descricao', AContexto, vMarcas);
        if not JaAvisado(ARegra, AContexto, AArq.Relativo, vTexto) then
          AContexto.Resultado.AdicionarManual(ARegra.Id, AArq.Relativo, ANo.LinhaInicio, vTexto,
            TextoRegra(ARegra, 'manual', AContexto, vMarcas), ARegra.Param('trecho'), ARegra.Wiki);
      end;
    end;
    for k := 0 to ANo.FilhoCount - 1 do
      Ver(ANo.Filhos[k]);
  end;

begin
  try
    vForm := TFormulario.Create(AArq.Texto);
  except
    on EFormularioInvalido do
      Exit;
  end;
  vClasses := CampoLista(ARegra, 'criacao-de');
  vProps := CampoLista(ARegra, 'propriedade');
  vAn := TAnalise.Create(AArq, AContexto.ApiDe, AContexto.ApiPara);
  vArqs := TList.Create;
  try
    AContexto.Conjunto.Listar([taPas, taDpr, taLpr], vArqs);
    for vInt := 0 to vForm.RaizCount - 1 do
      Ver(vForm.Raizes[vInt]);
  finally
    vArqs.Free;
    vAn.Free;
    vClasses.Free;
    vProps.Free;
    vForm.Free;
  end;
end;

/// The statement that creates the object (`V := TClass.Create(..);` alone on
/// its line) gets the rule's `trecho` right below it: the project depended on
/// what the old version did when nothing was written, so the new version has to
/// be told explicitly (D-M5). Anything less sure than that stays a manual item.
function EscreverAposCriacao(ARegra: TRegraMigracao; AContexto: TContextoMigracao;
  AAn: TAnalise; AIni, ACreate: integer; var AMarcas: TMarcas): boolean;
var
  vFim, vPv: integer;
  vTrecho: string;
begin
  Result := False;
  vTrecho := ARegra.Param('trecho');
  if (vTrecho = '') or (Pos(#10, vTrecho) > 0) then
    Exit;
  vFim := AAn.FimDoComando(ACreate);
  vPv := AAn.Toks.Proximo(vFim);
  if not (AAn.EhSimb(vPv, ';') and AAn.ComandoSimples(AIni) and AAn.IniciaLinha(AIni) and
    AAn.FimDeLinhaDepois(vPv)) then
    Exit;
  vTrecho := PreencherMarcas(vTrecho, AMarcas);
  AAn.Texto.InserirAntesDaLinha(AAn.Linha(vPv) + 1,
    AAn.Texto.Indentacao(AAn.Linha(AIni)) + vTrecho);
  AddFeito(AContexto, ARegra, AAn, AIni, PreencherMarcas(rsCodEscrito, ['trecho', vTrecho]));
  Result := True;
end;

procedure PadraoAusencia(ARegra: TRegraMigracao; AContexto: TContextoMigracao; AAn: TAnalise);
var
  vCriacao, vCaminho, vProps: TStringList;
  i, vIni, vAtrib, vCls, vNomeCls: integer;
  vVar, vClasse: string;
  vMarcas: TMarcas;
begin
  vCriacao := CampoLista(ARegra, 'criacao-de');
  vProps := CampoLista(ARegra, 'propriedade');
  vCaminho := TStringList.Create;
  try
    if vProps.Count = 0 then
      Exit;
    // any of the properties will do; the first one is what the rule is about
    Dividir(StringReplace(vProps[0], '.', ',', [rfReplaceAll]), vCaminho);
    if vCaminho.Count = 0 then
      Exit;
    for i := 0 to AAn.Toks.Count - 1 do
    begin
      if not (AAn.IdIs(i, 'Create') and AAn.EhSimb(AAn.Toks.Anterior(i), '.')) then
        Continue;
      vNomeCls := AAn.Toks.Anterior(AAn.Toks.Anterior(i));
      if not AAn.EhId(vNomeCls) then
        Continue;
      vClasse := AAn.N(vNomeCls);
      if not AAn.TipoCasa(vClasse, vCriacao) then
        Continue;
      vCls := AAn.Toks.Anterior(vNomeCls);
      if not AAn.EhSimb(vCls, ':=') then
        Continue;
      vAtrib := AAn.Toks.Anterior(vCls);
      vIni := vAtrib;
      while AAn.EhSimb(AAn.Toks.Anterior(vIni), '.') and AAn.EhId(AAn.Toks.Anterior(AAn.Toks.Anterior(vIni))) do
        vIni := AAn.Toks.Anterior(AAn.Toks.Anterior(vIni));
      vVar := StringReplace(AAn.Fatia(vIni, vAtrib), ' ', '', [rfReplaceAll]);
      if not ClasseTemCaminho(AAn, vClasse, vCaminho[0]) then
        Continue;
      if ExisteAlgum(AAn, vVar, vProps) then
        Continue;
      vMarcas := Marcas(['variavel', vVar, 'classe', vClasse, 'nome', vVar]);
      if EscreverAposCriacao(ARegra, AContexto, AAn, vIni, i, vMarcas) then
        Continue;
      AddManual(AContexto, ARegra, AAn, vIni, vMarcas, ARegra.Param('trecho'), rsCodSemTexto);
    end;
  finally
    vCriacao.Free;
    vCaminho.Free;
    vProps.Free;
  end;
end;

procedure PadraoSobrescrita(ARegra: TRegraMigracao; AContexto: TContextoMigracao; AAn: TAnalise);
var
  vAnc, vMet: TStringList;
  vInt: integer;
  vMarcas: TMarcas;
  vCls: TClasseLocal;
begin
  vAnc := CampoLista(ARegra, 'ancestral');
  vMet := CampoLista(ARegra, 'metodo');
  try
    for vInt := 0 to AAn.MetodoCount - 1 do
    begin
      if not (AAn.Metodos[vInt].Sobrescreve and NaLista(AAn.Metodos[vInt].Nome, vMet)) then
        Continue;
      vCls := AAn.BuscarClasseLocal(AAn.Metodos[vInt].Classe);
      if (vCls = nil) or not AAn.TipoCasa(vCls.Ancestral, vAnc) then
        Continue;
      vMarcas := Marcas(['nome', AAn.Metodos[vInt].Nome, 'classe', vCls.Nome]);
      AddManual(AContexto, ARegra, AAn, AAn.Metodos[vInt].Tok, vMarcas, ARegra.Param('trecho'),
        rsCodSemTexto);
    end;
  finally
    vAnc.Free;
    vMet.Free;
  end;
end;

{ handler-reescrever }

type
  THandlerInfo = record
    ParamsNome: string;
    ResultNome: string;
    ResultTipo: string;  // 'string', 'tstringlist', 'stream' or ''
    ContentTypeNome: string;
    StatusCodeNome: string;
    RequestTypeNome: string;
    OutrosNomes: TStringList;  // RequestType, dJsonMode, RequestHeader (no equivalent)
    // a login event (OnUserBasicAuth, OnGetToken, OnUserTokenAuth): it keeps its other
    // parameters, and only these tokens of the signature change
    Login: boolean;
    /// OnBeforeGetToken of a client: the params are the ones of the login request
    Cliente: boolean;
    /// OnAuthRequest: decides whether the event runs; its own signature
    Porta: boolean;
    /// The handler answers params besides the text of the result
    Misto: boolean;
    ParamsIni, ParamsFim: integer;
    OpcoesNome: string;
    OpcoesTipo: integer;
    AceitaNome: string;
    SemValor: TStringList;  // Welcomemsg and AccessTag: they come empty
  end;

const
  CHandlerSemEquivalente = ',djsonmode,requestheader,';

/// The name of a handler parameter as RDW has it: RESTDW2RAL puts an A in front
function NomeDeParametroRDW(const ANome: string): string;
begin
  Result := LowerCase(ANome);
  if Pos(',' + Result + ',', ',aresult,acontenttype,astatuscode,arequesttype,arequestheader,adjsonmode,') > 0 then
    Delete(Result, 1, 1);
end;

/// The index of ItemsString between two tokens: RESTDW2RAL and RDW have a constant for the
/// name of the text of the result
function IndiceDoParametro(AAn: TAnalise; AIni, AFim: integer): string;
begin
  if (AIni = AFim) and AAn.IdIs(AIni, 'cUndefined') then
    Result := '''undefined'''
  else
    Result := AAn.Fatia(AIni, AFim);
end;

/// Reads the parameter list between the tokens AAbre and AFecha. True when it
/// is a handler of the other framework: a parameter of one of the types and
/// every other parameter one this action knows.
function LerAssinaturaHandler(AAn: TAnalise; AAbre, AFecha: integer; ATipos: TStrings;
  var AInfo: THandlerInfo): boolean;
var
  vNomes: TStringList;
  i, vTipoIni: integer;
  vTipo, vN: string;
  vTemParams: boolean;

  function ClasseGrupo: boolean;
  var
    vInt: integer;
  begin
    Result := True;
    vTipo := LowerCase(vTipo);
    for vInt := 0 to vNomes.Count - 1 do
    begin
      vN := NomeDeParametroRDW(vNomes[vInt]);
      if ATipos.IndexOf(vTipo) >= 0 then
      begin
        AInfo.ParamsNome := vNomes[vInt];
        vTemParams := True;
      end
      else if vN = 'result' then
      begin
        AInfo.ResultNome := vNomes[vInt];
        if (vTipo = 'string') or (vTipo = 'stringral') then
          AInfo.ResultTipo := 'string'
        else if vTipo = 'tstringlist' then
          AInfo.ResultTipo := 'tstringlist'
        else if (vTipo = 'tmemorystream') or (vTipo = 'tstream') then
          AInfo.ResultTipo := 'stream'
        else
          Exit(False);
      end
      else if vN = 'contenttype' then
        AInfo.ContentTypeNome := vNomes[vInt]
      else if vN = 'statuscode' then
        AInfo.StatusCodeNome := vNomes[vInt]
      else if vN = 'requesttype' then
        AInfo.RequestTypeNome := vNomes[vInt]
      else if Pos(',' + vN + ',', CHandlerSemEquivalente) > 0 then
        AInfo.OutrosNomes.Add(vNomes[vInt])
      else
        Exit(False);
    end;
  end;

begin
  Result := False;
  vTemParams := False;
  vNomes := TStringList.Create;
  try
    i := AAn.Toks.Proximo(AAbre);
    while (i >= 0) and (i < AFecha) do
    begin
      // [var|const|out] name {, name} : type [= default] ;
      vNomes.Clear;
      while (i < AFecha) and (AAn.EhPal(i, 'var') or AAn.EhPal(i, 'const') or AAn.EhPal(i, 'out')) do
        i := AAn.Toks.Proximo(i);
      while (i < AFecha) and AAn.EhId(i) do
      begin
        vNomes.Add(AAn.N(i));
        i := AAn.Toks.Proximo(i);
        if AAn.EhSimb(i, ',') then
          i := AAn.Toks.Proximo(i)
        else
          Break;
      end;
      if (vNomes.Count = 0) or not AAn.EhSimb(i, ':') then
        Exit;
      vTipoIni := AAn.Toks.Proximo(i);
      if not AAn.EhId(vTipoIni) then
        if not (AAn.Toks[vTipoIni].Tipo = ttPalavraChave) then
          Exit;
      vTipo := AAn.N(vTipoIni);
      i := AAn.Toks.Proximo(vTipoIni);
      if not (AAn.EhSimb(i, ';') or (i >= AFecha)) then
        Exit;  // default values and qualified types: not a handler we know
      if not ClasseGrupo then
        Exit;
      if i < AFecha then
        i := AAn.Toks.Proximo(i);
    end;
    Result := vTemParams;
  finally
    vNomes.Free;
  end;
end;

/// The parameter list of a login event of a data module, recognised by the types of its
/// parameters and their order, which RDW fixes
function LerAssinaturaLogin(AAn: TAnalise; AAbre, AFecha: integer; ATipos: TStrings;
  var AInfo: THandlerInfo): boolean;
const
  // s string, P the params, O the options of the token; v before what is var
  CBasic = 'ssssPvivsvb';
  CToken = 'ssPOvivsvsvb';
  CAntes = 'ssP';
var
  i, k, vIni: integer;
  vNomes: TStringList;
  vForma, vLetra, vTipo: string;
  vVar: boolean;
begin
  Result := False;
  AInfo.Cliente := False;
  vForma := '';
  AInfo.OpcoesNome := '';
  AInfo.SemValor.Clear;
  vNomes := TStringList.Create;
  try
    i := AAn.Toks.Proximo(AAbre);
    while (i >= 0) and (i < AFecha) do
    begin
      vNomes.Clear;
      vIni := i;
      vVar := AAn.EhPal(i, 'var');
      if vVar or AAn.EhPal(i, 'const') then
        i := AAn.Toks.Proximo(i);
      while (i < AFecha) and AAn.EhId(i) do
      begin
        vNomes.Add(AAn.N(i));
        i := AAn.Toks.Proximo(i);
        if not AAn.EhSimb(i, ',') then
          Break;
        i := AAn.Toks.Proximo(i);
      end;
      if (vNomes.Count = 0) or not AAn.EhSimb(i, ':') then
        Exit;
      i := AAn.Toks.Proximo(i);
      vTipo := LowerCase(AAn.Fatia(i, i));
      if vTipo = 'string' then
        vLetra := 's'
      else if vTipo = 'integer' then
        vLetra := 'i'
      else if vTipo = 'boolean' then
        vLetra := 'b'
      else if ATipos.IndexOf(vTipo) >= 0 then
      begin
        vLetra := 'P';
        vVar := False;
        AInfo.ParamsNome := vNomes[0];
        AInfo.ParamsIni := vIni;
        AInfo.ParamsFim := i;
      end
      else
      begin
        vLetra := 'O';
        AInfo.OpcoesNome := vNomes[0];
        AInfo.OpcoesTipo := i;
      end;
      for k := 0 to vNomes.Count - 1 do
      begin
        if (vLetra = 's') and not vVar and (AInfo.SemValor.Count < 2) then
          AInfo.SemValor.Add(vNomes[k]);
        if vVar then
          vForma := vForma + 'v';
        vForma := vForma + vLetra;
      end;
      AInfo.AceitaNome := vNomes[vNomes.Count - 1];
      i := AAn.Toks.Proximo(i);
      if not (AAn.EhSimb(i, ';') or (i >= AFecha)) then
        Exit;
      if i < AFecha then
        i := AAn.Toks.Proximo(i);
    end;
    // two strings and the params are also how other events begin: this one is known by the names
    AInfo.Cliente := (vForma = CAntes) and (AInfo.SemValor.IndexOf('AccessTag') >= 0);
    Result := (vForma = CBasic) or (vForma = CToken) or AInfo.Cliente;
  finally
    vNomes.Free;
  end;
end;

/// OnAuthRequest, the check an event has of its own, recognised by the types of its
/// parameters: the params, var Boolean, var string, var Integer and a TStringList
function LerAssinaturaPorta(AAn: TAnalise; AAbre, AFecha: integer; ATipos: TStrings;
  var AInfo: THandlerInfo): boolean;
var
  i, vN: integer;
  vNome, vTipo: string;
  vVar: boolean;
begin
  Result := False;
  vN := 0;
  i := AAn.Toks.Proximo(AAbre);
  while (i >= 0) and (i < AFecha) do
  begin
    vVar := AAn.EhPal(i, 'var');
    if vVar or AAn.EhPal(i, 'const') then
      i := AAn.Toks.Proximo(i);
    if not AAn.EhId(i) or not AAn.EhSimb(AAn.Toks.Proximo(i), ':') then
      Exit;
    vNome := AAn.N(i);
    i := AAn.Toks.Proximo(AAn.Toks.Proximo(i));
    vTipo := LowerCase(AAn.Fatia(i, i));
    case vN of
      0:
        begin
          if ATipos.IndexOf(vTipo) < 0 then
            Exit;
          AInfo.ParamsNome := vNome;
          AInfo.OutrosNomes.Clear;
        end;
      1: if not vVar or (vTipo <> 'boolean') then Exit;
      2: if not vVar or ((vTipo <> 'string') and (vTipo <> 'stringral')) then Exit;
      3: if not vVar or ((vTipo <> 'integer') and (vTipo <> 'integerral')) then Exit;
      4: if vTipo <> 'tstringlist' then Exit;
    else
      Exit;
    end;
    // the names go on in the signature the body is compiled with
    if vN > 0 then
      AInfo.OutrosNomes.Add(vNome);
    Inc(vN);
    i := AAn.Toks.Proximo(i);
    if not (AAn.EhSimb(i, ';') or (i >= AFecha)) then
      Exit;
    if i < AFecha then
      i := AAn.Toks.Proximo(i);
  end;
  Result := vN = 5;
end;

function AssinaturaDaPorta(const AInfo: THandlerInfo): string;
begin
  Result := Format('(ARequest: TRALRequest; var %s: Boolean; var %s: string; var %s: Integer; %s: TStringList)',
    [AInfo.OutrosNomes[0], AInfo.OutrosNomes[1], AInfo.OutrosNomes[2], AInfo.OutrosNomes[3]]);
end;

/// The signature of a login event with the RAL request in the place of the params
function AssinaturaDoLogin(AAn: TAnalise; AAbre, AFecha: integer; const AInfo: THandlerInfo): string;
const
  CParams = 'ARequest: TRALRequest; AResponse: TRALResponse';
begin
  if AInfo.Cliente then
    Exit('(ARequest: TRALRequest)');
  Result := AAn.Fatia(AAbre, AAn.Toks.Anterior(AInfo.ParamsIni));
  if AInfo.OpcoesNome = '' then
    Result := Result + ' ' + CParams + AAn.Fatia(AAn.Toks.Proximo(AInfo.ParamsFim), AFecha)
  else
    Result := Result + ' ' + CParams + '; ' + AInfo.OpcoesNome + ': TRALMigRDWToken' +
      AAn.Fatia(AAn.Toks.Proximo(AInfo.OpcoesTipo), AFecha);
end;

var
  /// handler-reescrever dry run: nothing is written or reported, only counted
  GHandlerSeco: boolean = False;
  GHandlerProblemas: integer = 0;

procedure ManualHandler(ARegra: TRegraMigracao; AContexto: TContextoMigracao; AAn: TAnalise;
  ATok, AFim: integer; const ANome: string);
var
  vMarcas: TMarcas;
begin
  if GHandlerSeco then
  begin
    Inc(GHandlerProblemas);
    if GetEnvironmentVariable('RALMIG_DEBUG') <> '' then
      Writeln(ErrOutput, 'HANDLER-PROBLEMA ', ANome, ' :: ', Copy(AAn.Fatia(ATok, AFim), 1, 70));
    Exit;
  end;
  vMarcas := Marcas(['nome', ANome, 'trecho', AAn.Fatia(ATok, AFim)]);
  AddManual(AContexto, ARegra, AAn, ATok, vMarcas, ARegra.Param('trecho'), rsCodSemTexto);
end;

/// The body of the stub of an OnAuthRequest that could not be converted: it refuses
function RecusaDaPorta(const AInfo: THandlerInfo): string;
begin
  Result := '';
  if AInfo.Porta then
    Result := '  ' + AInfo.OutrosNomes[0] + ' := True;' + #10;
end;

/// The text-conversion wrapper that lets a value of the RDW param kind go into a
/// RAL param, which holds text: the opening call (AAbre) or its closing (not AAbre)
function ConversaoParaTexto(const AMembro: string; AAbre: boolean): string;
var
  vFn: string;
begin
  vFn := '';
  if SameText(AMembro, 'AsInteger') or SameText(AMembro, 'AsLargeInt') then
    vFn := 'IntToStr('
  else if SameText(AMembro, 'AsBoolean') then
    vFn := 'BoolToStr('
  else if SameText(AMembro, 'AsFloat') or SameText(AMembro, 'AsCurrency') then
    vFn := 'FloatToStr('
  else if SameText(AMembro, 'AsDateTime') then
    vFn := 'FormatDateTime(''yyyy-mm-dd"T"hh:nn:ss'', ';
  if vFn = '' then
    Exit('');
  if AAbre then
    Result := vFn
  else if SameText(AMembro, 'AsBoolean') then
    Result := ', True)'
  else
    Result := ')';
end;

var
  /// token ranges a JSON conversion already took in the handler being read
  GJsonIni: array of integer;
  GJsonFim: array of integer;

function JsonConsumido(k: integer): boolean;
var
  q: integer;
begin
  Result := False;
  for q := 0 to High(GJsonIni) do
    if (k >= GJsonIni[q]) and (k <= GJsonFim[q]) then
      Exit(True);
end;

procedure JsonConsumir(AIni, AFim: integer);
var
  n: integer;
begin
  n := Length(GJsonIni);
  SetLength(GJsonIni, n + 1);
  SetLength(GJsonFim, n + 1);
  GJsonIni[n] := AIni;
  GJsonFim[n] := AFim;
end;

/// A routine that fills the other framework's JSON object from a dataset in the
/// plain (RAW) mode and reads it back as text (`J.LoadFromDataset(t, ds, False,
/// dmRAW, fmt, '.')`, `J.ToJson`) becomes RAL's RAW JSON storage: the same array
/// of records, dates by the same custom format. All or nothing: any other use of
/// the object, the framework's own document mode or an encoded value leaves the
/// routine to the caller (which disables it). True when converted (or, in a dry
/// run, convertible).
procedure DbgJson(const AMsg: string; AAn: TAnalise; ATok: integer);
begin
  if GetEnvironmentVariable('RALMIG_DEBUG') <> '' then
    Writeln(ErrOutput, 'JSON-FALHA ', AMsg, ' L', AAn.Linha(ATok));
end;

{ Result.CopyFrom(S, S.Size) with S a plain identifier: the response answers a copy of S. }
var
  GEcoLidos: TList;
  GArqAtual: TArquivoMigrado;
  /// the handlers of the unit being read, in lower case: they all get the RAL signature
  GRotinasHandler: TStringList;

function NomeDoFormulario(AContexto: TContextoMigracao; AArq: TArquivoMigrado): string;
var
  vForm: TArquivoMigrado;
begin
  Result := '';
  vForm := AContexto.Conjunto.FormularioDe(AArq);
  if vForm <> nil then
    Result := vForm.Relativo;
end;

/// RALMigRDWData in the project and in the uses of the file
procedure UsarUnitDeDados(AContexto: TContextoMigracao; AArq: TArquivoMigrado);
begin
  GerarUnitDeApoio(AContexto, 'RALMigRDW', AArq);
  GerarUnitDeApoio(AContexto, 'RALMigRDWData', AArq);
  UsesUmaVez(AArq.Texto, 'RALMigRDWData', suImplementation);
end;

/// RALMigRDWDataSet in the project and in the uses of the file
procedure UsarUnitDeDataSet(AContexto: TContextoMigracao; AArq: TArquivoMigrado);
begin
  GerarUnitDeApoio(AContexto, 'RALMigRDWDataSet', AArq);
  UsesUmaVez(AArq.Texto, 'RALMigRDWDataSet', suImplementation);
end;

function ConverterCopyFrom(ARegra: TRegraMigracao; AContexto: TContextoMigracao; AAn: TAnalise;
  AArq: TArquivoMigrado; AIni: integer; const ANome: string): boolean;
var
  vAbre, vId, vVirg, vFim: integer;
  vArg: string;
begin
  Result := False;
  vAbre := AAn.Toks.Proximo(AAn.Toks.Proximo(AIni));
  vAbre := AAn.Toks.Proximo(vAbre);
  vId := AAn.Toks.Proximo(vAbre);
  if not AAn.EhId(vId) then Exit;
  vVirg := AAn.Toks.Proximo(vId);
  if not AAn.EhSimb(vVirg, ',') then Exit;
  vFim := AAn.FimDoComando(AIni);
  vArg := AAn.N(vId);
  if not SameText(StringReplace(AAn.Fatia(AAn.Toks.Proximo(vVirg), AAn.Toks.Anterior(vFim)), ' ', '', [rfReplaceAll]),
    vArg + '.Size') then Exit;
  if not GHandlerSeco then
  begin
    AArq.Texto.AdicionarEdicao(AAn.Toks[AIni].Inicio, AAn.Toks[AAn.Toks.Anterior(vFim)].Fim - AAn.Toks[AIni].Inicio + 1,
      'AResponse.Answer(200, ' + vArg + ', AResponse.ContentType)');
    AddFeito(AContexto, ARegra, AAn, AIni,
      PreencherMarcas(rsCodRenomeado, ['de', ANome + '.CopyFrom', 'para', 'AResponse.Answer']));
  end;
  Result := True;
end;

function ConverterJsonRaw(ARegra: TRegraMigracao; AContexto: TContextoMigracao;
  AAn: TAnalise; AArq: TArquivoMigrado; AIni, AFim: integer): boolean;
type
  TEdt = record
    Pos, Len: integer;
    Txt: string;
  end;
var
  vEd: array of TEdt;
  vFeitos: TStringList;
  vNomeJ, vDsExpr, vFmt, vDsTxt, vFmtTxt: string;
  vTipoTok, vNomeTok, vCreateStmt, vCreateTipo: integer;
  vCons: array of array[0..1] of integer;
  k, j, vFim, vAbre, vFecha, vN, vD, vPonto, vMem, t: integer;
  vArgIni, vArgFim: array[0..9] of integer;
  vOk, vTemLoad, vDB: boolean;
  vTj: array of array[0..1] of integer;
  vTipoNovo: string;
  vAnt: integer;
  vNomeMem: string;

  procedure Edita(APos, ALen: integer; const ATxt: string);
  var
    n: integer;
  begin
    n := Length(vEd);
    SetLength(vEd, n + 1);
    vEd[n].Pos := APos;
    vEd[n].Len := ALen;
    vEd[n].Txt := ATxt;
  end;

  procedure Cons(AIni2, AFim2: integer);
  var
    n: integer;
  begin
    n := Length(vCons);
    SetLength(vCons, n + 1);
    vCons[n][0] := AIni2;
    vCons[n][1] := AFim2;
  end;

  /// the whole statement starting at token a goes away
  procedure TiraComando(a, b: integer);
  var
    vAte, vAntes: integer;
  begin
    vAte := b;
    if AAn.EhSimb(AAn.Toks.Proximo(b), ';') then
      vAte := AAn.Toks.Proximo(b);
    vAntes := AAn.Toks.Anterior(a);
    if (vAntes >= 0) and (AAn.EhSimb(vAntes, ';') or AAn.EhPal(vAntes, 'begin') or
       AAn.EhPal(vAntes, 'try') or AAn.EhPal(vAntes, 'finally') or AAn.EhPal(vAntes, 'except')) then
      Edita(AAn.Toks[a].Inicio, AAn.Toks[vAte].Fim - AAn.Toks[a].Inicio, '')
    else
      Edita(AAn.Toks[a].Inicio, AAn.Toks[b].Fim - AAn.Toks[a].Inicio, 'begin end');
    Cons(a, vAte);
  end;

  /// the top-level arguments of the call whose '(' is AAbre
  function Args(AAbre2, AFecha2: integer): integer;
  var
    q, d2: integer;
  begin
    Result := 0;
    vArgIni[0] := AAn.Toks.Proximo(AAbre2);
    d2 := 0;
    q := vArgIni[0];
    while (q >= 0) and (q < AFecha2) do
    begin
      if AAn.EhSimb(q, '(') or AAn.EhSimb(q, '[') then
        Inc(d2)
      else if AAn.EhSimb(q, ')') or AAn.EhSimb(q, ']') then
        Dec(d2)
      else if (d2 = 0) and AAn.EhSimb(q, ',') then
      begin
        vArgFim[Result] := AAn.Toks.Anterior(q);
        Inc(Result);
        if Result > 9 then
          Exit(100);
        vArgIni[Result] := AAn.Toks.Proximo(q);
      end;
      q := AAn.Toks.Proximo(q);
    end;
    vArgFim[Result] := AAn.Toks.Anterior(AFecha2);
    Inc(Result);
  end;

begin
  Result := False;
  vNomeJ := '';
  vDsTxt := '';
  vFmtTxt := '';
  vTemLoad := False;
  vDB := False;
  SetLength(vTj, 0);
  vCreateStmt := -1;
  vOk := True;
  vFeitos := TStringList.Create;
  try
    // the declaration `J: TRALRESTDWJSONParam;`
    vTipoTok := -1;
    for k := AIni to AFim do
      if AAn.EhId(k) and (SameText(AAn.N(k), 'TRALRESTDWJSONParam') or SameText(AAn.N(k), 'TRESTDWJSONParam') or
          SameText(AAn.N(k), 'TRESTDWJSONValue') or
          (SameText(AAn.N(k), 'TJSONValue') and not JsonNativo(AArq))) and
         AAn.EhSimb(AAn.Toks.Anterior(k), ':') and AAn.EhId(AAn.Toks.Anterior(AAn.Toks.Anterior(k))) then
      begin
        if vTipoTok >= 0 then
          Exit;  // two objects: not this shape
        vTipoTok := k;
      end;
    if vTipoTok < 0 then
      Exit;
    vNomeTok := AAn.Toks.Anterior(AAn.Toks.Anterior(vTipoTok));
    // a single name in the declaration (`A, B: T` is not handled)
    if AAn.EhSimb(AAn.Toks.Anterior(vNomeTok), ',') then
      Exit;
    vNomeJ := AAn.N(vNomeTok);
    if not AAn.EhSimb(AAn.Toks.Proximo(vTipoTok), ';') then
      Exit;
    Edita(AAn.Toks[vTipoTok].Inicio, AAn.Toks[vTipoTok].Tamanho, '@@TIPO@@');
    Cons(vNomeTok, vTipoTok);
    // the body
    k := AAn.Toks.Proximo(vTipoTok);
    while (k >= 0) and (k <= AFim) and vOk do
    begin
      if AAn.EhId(k) and SameText(AAn.N(k), vNomeJ) and not AAn.EhSimb(AAn.Toks.Anterior(k), '.') and
         (k > vTipoTok) then
      begin
        t := AAn.Toks.Proximo(k);
        // J := TRALRESTDWJSONParam.Create;
        if AAn.EhSimb(t, ':=') then
        begin
          vD := AAn.Toks.Proximo(t);
          if AAn.EhId(vD) and (SameText(AAn.N(vD), 'TRALRESTDWJSONParam') or SameText(AAn.N(vD), 'TRESTDWJSONParam') or SameText(AAn.N(vD), 'TRESTDWJSONValue') or SameText(AAn.N(vD), 'TJSONValue')) and
             AAn.EhSimb(AAn.Toks.Proximo(vD), '.') and AAn.IdIs(AAn.Toks.Proximo(AAn.Toks.Proximo(vD)), 'Create') and
             (vCreateStmt < 0) then
          begin
            vFim := AAn.FimDoComando(k);
            vCreateStmt := k;
            vCreateTipo := vD;
            Edita(AAn.Toks[vD].Inicio, AAn.Toks[vD].Tamanho, '@@TIPO@@');
            Cons(k, vFim);
            k := AAn.Toks.Proximo(vFim);
            Continue;
          end;
          vOk := False;
          DbgJson('JSON-1', AAn, k);
          Break;
        end;
        // J.Member ...
        if AAn.EhSimb(t, '.') then
        begin
          vMem := AAn.Toks.Proximo(t);
          vNomeMem := AAn.N(vMem);
          if AAn.EhSimb(AAn.Toks.Proximo(vMem), ':=') and
             (SameText(vNomeMem, 'Encoding') or SameText(vNomeMem, 'Utf8SpecialChars') or SameText(vNomeMem, 'DataMode') or SameText(vNomeMem, 'JsonMode')) then
          begin
            vFim := AAn.FimDoComando(k);
            if (SameText(vNomeMem, 'DataMode') or SameText(vNomeMem, 'JsonMode')) and
               (AAn.Fatia(AAn.Toks.Proximo(AAn.Toks.Proximo(vMem)), vFim) <> 'dmRAW') and
               (AAn.Fatia(AAn.Toks.Proximo(AAn.Toks.Proximo(vMem)), vFim) <> 'jmPureJSON') then
            begin
              vOk := False;
              DbgJson('JSON-2', AAn, k);
              Break;
            end;
            TiraComando(k, vFim);
            k := AAn.Toks.Proximo(vFim);
            Continue;
          end;
          if SameText(vNomeMem, 'ToJson') and not AAn.EhSimb(AAn.Toks.Proximo(vMem), '(') then
          begin
            // replaced once the dataset (and the document kind) is known
            vOk := vTemLoad or True;
            SetLength(vTj, Length(vTj) + 1);
            vTj[High(vTj)][0] := k;
            vTj[High(vTj)][1] := vMem;
            Cons(k, vMem);
            k := AAn.Toks.Proximo(vMem);
            Continue;
          end;
          if SameText(vNomeMem, 'Free') or SameText(vNomeMem, 'DisposeOf') then
          begin
            k := AAn.Toks.Proximo(vMem);
            Continue;
          end;
          if SameText(vNomeMem, 'LoadFromDataset') and AAn.EhSimb(AAn.Toks.Proximo(vMem), '(') then
          begin
            vAbre := AAn.Toks.Proximo(vMem);
            vFecha := AAn.Fecha(vAbre);
            vN := Args(vAbre, vFecha);
            if (vN = 2) or (vN = 3) then
            begin
              // no mode named: the document of RAL's own database module (DBWare)
              if (vN = 3) and not (SameText(AAn.Fatia(vArgIni[2], vArgFim[2]), 'True') or
                                   SameText(AAn.Fatia(vArgIni[2], vArgFim[2]), 'False')) then
              begin
                vOk := False;
                DbgJson('JSON-3b', AAn, k);
                Break;
              end;
              if vTemLoad and ((not vDB) or (vDsTxt <> AAn.Fatia(vArgIni[1], vArgFim[1]))) then
              begin
                vOk := False;
                DbgJson('JSON-8b', AAn, k);
                Break;
              end;
              vDB := True;
              vTemLoad := True;
              vDsTxt := AAn.Fatia(vArgIni[1], vArgFim[1]);
              vFmtTxt := '';
              vFim := AAn.FimDoComando(k);
              TiraComando(k, vFim);
              k := AAn.Toks.Proximo(vFim);
              Continue;
            end;
            if (vN < 4) or (vN > 6) or vDB then
            begin
              vOk := False;
              DbgJson('JSON-3', AAn, k);
              Break;
            end;
            // with a name the document is an object around the array
            if AAn.Fatia(vArgIni[0], vArgFim[0]) <> #39#39 then
            begin
              vOk := False;
              DbgJson('JSON-3c', AAn, k);
              Break;
            end;
            // not encoded, and the plain mode
            if not SameText(AAn.Fatia(vArgIni[2], vArgFim[2]), 'False') then
            begin
              vOk := False;
              DbgJson('JSON-4', AAn, k);
              Break;
            end;
            if not (SameText(AAn.Fatia(vArgIni[3], vArgFim[3]), 'dmRAW') or SameText(AAn.Fatia(vArgIni[3], vArgFim[3]), 'jmPureJSON') or
                    SameText(AAn.Fatia(vArgIni[3], vArgFim[3]), vNomeJ + '.DataMode') or
                    SameText(AAn.Fatia(vArgIni[3], vArgFim[3]), vNomeJ + '.JsonMode')) then
            begin
              vOk := False;
              DbgJson('JSON-5', AAn, k);
              Break;
            end;
            // a date format is needed (without it the other framework writes a quoted Unix time)
            if (vN < 5) or (Length(AAn.Fatia(vArgIni[4], vArgFim[4])) < 3) or
               (AAn.Fatia(vArgIni[4], vArgFim[4])[1] <> #39) then
            begin
              vOk := False;
              DbgJson('JSON-6', AAn, k);
              Break;
            end;
            if (vN = 6) and (AAn.Fatia(vArgIni[5], vArgFim[5]) <> #39 + '.' + #39) and
               (AAn.Fatia(vArgIni[5], vArgFim[5]) <> #39#39) then
            begin
              vOk := False;
              DbgJson('JSON-7', AAn, k);
              Break;
            end;
            if vTemLoad and ((vDsTxt <> AAn.Fatia(vArgIni[1], vArgFim[1])) or (vFmtTxt <> AAn.Fatia(vArgIni[4], vArgFim[4]))) then
            begin
              vOk := False;
              DbgJson('JSON-8', AAn, k);
              Break;
            end;
            vTemLoad := True;
            vDsTxt := AAn.Fatia(vArgIni[1], vArgFim[1]);
            vFmtTxt := AAn.Fatia(vArgIni[4], vArgFim[4]);
            vFim := AAn.FimDoComando(k);
            TiraComando(k, vFim);
            k := AAn.Toks.Proximo(vFim);
            Continue;
          end;
        end;
        vOk := False;
        DbgJson('JSON-9', AAn, k);
        Break;
      end;
      k := AAn.Toks.Proximo(k);
    end;
    if not vOk or not vTemLoad or (vCreateStmt < 0) then
      Exit;
    if vDB then
      vTipoNovo := 'TRALStorageJSON_DBWare'
    else
      vTipoNovo := 'TRALStorageJSON_RAW';
    for k := 0 to High(vEd) do
      if vEd[k].Txt = '@@TIPO@@' then
        vEd[k].Txt := vTipoNovo;
    if not vDB then
    begin
      // the format options go right after the creation
      vFim := AAn.FimDoComando(vCreateStmt);
      vAnt := vFim;
      if AAn.EhSimb(AAn.Toks.Proximo(vFim), ';') then
        vAnt := AAn.Toks.Proximo(vFim);
      Edita(AAn.Toks[vAnt].Fim, 0, #10 + '  ' + vNomeJ + '.FormatOptions.DateTimeFormat := dtfCustom;' + #10 + '  ' + vNomeJ +
        '.FormatOptions.CustomDateTimeFormat := ' + vFmtTxt + ';');
    end;
    // the ToJson reads
    for k := 0 to High(vTj) do
      if not vDB then
        Edita(AAn.Toks[vTj[k][0]].Inicio, AAn.Toks[vTj[k][1]].Fim - AAn.Toks[vTj[k][0]].Inicio,
          vNomeJ + '.DataSetToJSON(' + vDsTxt + ')')
      else
      begin
        // the document goes straight into the response body: the whole `X := J.ToJson` statement
        vAnt := vTj[k][0];
        while (AAn.Toks.Anterior(vAnt) > AIni) and not (AAn.EhSimb(AAn.Toks.Anterior(vAnt), ';') or
              AAn.EhPal(AAn.Toks.Anterior(vAnt), 'begin') or AAn.EhPal(AAn.Toks.Anterior(vAnt), 'then') or
              AAn.EhPal(AAn.Toks.Anterior(vAnt), 'else') or AAn.EhPal(AAn.Toks.Anterior(vAnt), 'do') or
              AAn.EhPal(AAn.Toks.Anterior(vAnt), 'try')) do
          vAnt := AAn.Toks.Anterior(vAnt);
        vFim := AAn.FimDoComando(vAnt);
        if (vFim <> vTj[k][1]) or (AAn.Toks.Anterior(vTj[k][0]) < 0) or
           not AAn.EhSimb(AAn.Toks.Anterior(vTj[k][0]), ':=') then
        begin
          DbgJson('JSON-10', AAn, vAnt);
          Exit;
        end;
        Edita(AAn.Toks[vAnt].Inicio, AAn.Toks[vFim].Fim - AAn.Toks[vAnt].Inicio,
          'vRALDoc := TMemoryStream.Create;' + #10 + 'try' + #10 +
          '  ' + vNomeJ + '.SaveToStream(' + vDsTxt + ', vRALDoc);' + #10 +
          '  AResponse.Answer(200, vRALDoc, ''application/json'');' + #10 +
          'finally' + #10 + '  vRALDoc.Free;' + #10 + 'end');
        Cons(vAnt, vFim);
      end;
    if vDB and (Length(vTj) > 0) then
      Edita(AAn.Toks[AAn.Toks.Proximo(vTipoTok)].Fim, 0, #10 + '  vRALDoc: TMemoryStream;');
    Result := True;
    if GHandlerSeco then
    begin
      for k := 0 to High(vCons) do
        JsonConsumir(vCons[k][0], vCons[k][1]);
      Exit;
    end;
    for k := 0 to High(vEd) do
      AArq.Texto.AdicionarEdicao(vEd[k].Pos, vEd[k].Len, vEd[k].Txt);
    for k := 0 to High(vCons) do
      JsonConsumir(vCons[k][0], vCons[k][1]);
    UsesUmaVez(AArq.Texto, 'RALStorageJSON', suImplementation);
    if vDB then
      AddFeito(AContexto, ARegra, AAn, vTipoTok, PreencherMarcas(rsCodRenomeado,
        ['de', 'TRALRESTDWJSONParam.LoadFromDataset(...) + ToJSON',
         'para', 'TRALStorageJSON_DBWare.SaveToStream(' + vDsTxt + ', ...); AResponse.Answer']))
    else
      AddFeito(AContexto, ARegra, AAn, vTipoTok, PreencherMarcas(rsCodRenomeado,
        ['de', 'TRALRESTDWJSONParam.LoadFromDataset(..., dmRAW, ' + vFmtTxt + ')',
         'para', 'TRALStorageJSON_RAW.DataSetToJSON']));
  finally
    vFeitos.Free;
  end;
end;

/// Whether the token is a type the dataset converter of the other framework has
function TipoJsonDoOutro(AAn: TAnalise; ATok: integer): boolean;
begin
  Result := AAn.EhId(ATok) and (SameText(AAn.N(ATok), 'TJSONValue') or
    SameText(AAn.N(ATok), 'TRESTDWJSONValue') or SameText(AAn.N(ATok), 'TRESTDWJSONParam') or
    SameText(AAn.N(ATok), 'TRALRESTDWJSONParam'));
end;

/// The class of RALMigRDWData that writes the text the type ATok wrote: RDW 2.1, whose
/// class is TRESTDWJSONValue, differs from 1.4 in the dates without a format and in the name
function TipoDosDados(AAn: TAnalise; ATok: integer): string;
begin
  if SameText(AAn.N(ATok), 'TRESTDWJSONValue') then
    Result := 'TRALMigRDW21DataValue'
  else
    Result := 'TRALMigRDWDataValue';
end;

/// What ConverterJsonRaw leaves because it is only known at run time (the mode of the
/// event, an encoded value, RDW's own document asked for by name): the object becomes
/// the TRALMigRDWDataValue of the support unit RALMigRDWData, which writes the same
/// text. Each declaration by itself, all or nothing.
procedure ConverterJsonDados(ARegra: TRegraMigracao; AContexto: TContextoMigracao;
  AAn: TAnalise; AArq: TArquivoMigrado; AIni, AFim: integer);
type
  TTrecho = record
    Ini, Fim: integer;  // tokens
    Txt: string;
  end;
var
  vTrechos: array of TTrecho;
  vNomes: TStringList;
  k, t, vMem, vFim, vAbre, vNum, vPri: integer;
  vCarrega, vLe, vOk: boolean;
  vNome: string;

  procedure Troca(AIni2, AFim2: integer; const ATxt: string);
  var
    n: integer;
  begin
    n := Length(vTrechos);
    SetLength(vTrechos, n + 1);
    vTrechos[n].Ini := AIni2;
    vTrechos[n].Fim := AFim2;
    vTrechos[n].Txt := ATxt;
  end;

  /// How many arguments the call has; the encode and mode ones have to be what they
  /// are in the overload with a single dataset
  function Argumentos(AAbre2: integer): integer;
  var
    q, d, vFecha, vArg: integer;
    vTxt: string;
  begin
    vFecha := AAn.Fecha(AAbre2);
    Result := 1;
    d := 0;
    q := AAn.Toks.Proximo(AAbre2);
    vArg := q;
    while (q >= 0) and (q <= vFecha) do
    begin
      if (q = vFecha) or ((d = 0) and AAn.EhSimb(q, ',')) then
      begin
        vTxt := LowerCase(AAn.Fatia(vArg, AAn.Toks.Anterior(q)));
        if (Pos('tdwjson', vTxt) = 1) or (Pos('trestdwjson', vTxt) = 1) or
           ((Result = 4) and (Pos('mode', vTxt) = 0) and (Pos('jm', vTxt) <> 1) and (Pos('dm', vTxt) <> 1)) then
          Exit(100);
        if q < vFecha then
        begin
          Inc(Result);
          vArg := AAn.Toks.Proximo(q);
        end;
      end
      else if AAn.EhSimb(q, '(') or AAn.EhSimb(q, '[') then
        Inc(d)
      else if AAn.EhSimb(q, ')') or AAn.EhSimb(q, ']') then
        Dec(d);
      q := AAn.Toks.Proximo(q);
    end;
  end;

begin
  vNomes := TStringList.Create;
  try
    k := AIni;
    while (k >= 0) and (k <= AFim) do
    begin
      if not (TipoJsonDoOutro(AAn, k) and AAn.EhSimb(AAn.Toks.Anterior(k), ':') and
              AAn.EhSimb(AAn.Toks.Proximo(k), ';')) or JsonConsumido(k) then
      begin
        k := AAn.Toks.Proximo(k);
        Continue;
      end;
      // A, B: TJSONValue;
      vNomes.Clear;
      SetLength(vTrechos, 0);
      t := AAn.Toks.Anterior(AAn.Toks.Anterior(k));
      vPri := t;
      while AAn.EhId(t) do
      begin
        vNomes.Add(LowerCase(AAn.N(t)));
        vPri := t;
        if not AAn.EhSimb(AAn.Toks.Anterior(t), ',') then
          Break;
        t := AAn.Toks.Anterior(AAn.Toks.Anterior(t));
      end;
      Troca(k, k, TipoDosDados(AAn, k));
      vOk := vNomes.Count > 0;
      vCarrega := False;
      vLe := False;
      vNum := 0;
      t := AAn.Toks.Proximo(k);
      while vOk and (t >= 0) and (t <= AFim) do
      begin
        if not (AAn.EhId(t) and (vNomes.IndexOf(LowerCase(AAn.N(t))) >= 0)) or
           AAn.EhSimb(AAn.Toks.Anterior(t), '.') then
        begin
          t := AAn.Toks.Proximo(t);
          Continue;
        end;
        vAbre := AAn.Toks.Proximo(t);
        vMem := AAn.Toks.Proximo(vAbre);
        if AAn.EhSimb(vAbre, ':=') then
        begin
          // J := TJSONValue.Create
          vOk := TipoJsonDoOutro(AAn, vMem) and AAn.EhSimb(AAn.Toks.Proximo(vMem), '.') and
            AAn.IdIs(AAn.Toks.Proximo(AAn.Toks.Proximo(vMem)), 'Create');
          if vOk then
            Troca(vMem, vMem, TipoDosDados(AAn, vMem));
        end
        else if AAn.EhSimb(vAbre, '.') then
        begin
          vNome := LowerCase(AAn.N(vMem));
          if (vNome = 'encoding') or (vNome = 'utf8specialchars') or (vNome = 'databasecharset') or
             ((vNome = 'encoded') and not vCarrega) then
          begin
            // the text always leaves in UTF-8, and LoadFromDataset says if it is encoded: nothing to choose
            vOk := AAn.EhSimb(AAn.Toks.Proximo(vMem), ':=');
            if vOk then
            begin
              vFim := AAn.FimDoComando(t);
              Troca(t, vFim, '');
              vMem := vFim;
            end;
          end
          else if vNome = 'loadfromdataset' then
          begin
            vCarrega := True;
            vAbre := AAn.Toks.Proximo(vMem);
            vNum := 0;
            if AAn.EhSimb(vAbre, '(') then
              vNum := Argumentos(vAbre);
            // the Lazarus version has the charset in the seventh place
            vOk := (vNum >= 2) and (vNum <= 8) and
              ((vNum < 7) or (Pos('.lfm', LowerCase(NomeDoFormulario(AContexto, AArq))) = 0));
          end
          else
          begin
            vLe := vLe or (vNome = 'tojson');
            vOk := (vNome = 'tojson') or (vNome = 'free') or (vNome = 'disposeof') or (vNome = 'jsonmode') or (vNome = 'datamode');
          end;
        end
        else
          vOk := AAn.EhSimb(vAbre, ')') and AAn.EhSimb(AAn.Toks.Anterior(t), '(') and
            AAn.IdIs(AAn.Toks.Anterior(AAn.Toks.Anterior(t)), 'FreeAndNil');
        if not vOk then
          DbgJson('DADOS', AAn, t);
        t := AAn.Toks.Proximo(vMem);
      end;
      // an object created and freed without a use converts too
      if vOk and (vCarrega or not vLe) then
      begin
        JsonConsumir(vPri, k);
        for t := 0 to High(vTrechos) do
        begin
          JsonConsumir(vTrechos[t].Ini, vTrechos[t].Fim);
          if GHandlerSeco then
            Continue;
          if (vTrechos[t].Txt = '') and not (AAn.EhSimb(AAn.Toks.Anterior(vTrechos[t].Ini), ';') or
             AAn.EhPal(AAn.Toks.Anterior(vTrechos[t].Ini), 'begin') or
             AAn.EhPal(AAn.Toks.Anterior(vTrechos[t].Ini), 'try')) then
            vTrechos[t].Txt := 'begin end'
          else if (vTrechos[t].Txt = '') and AAn.EhSimb(AAn.Toks.Proximo(vTrechos[t].Fim), ';') then
            vTrechos[t].Fim := AAn.Toks.Proximo(vTrechos[t].Fim);
          AArq.Texto.AdicionarEdicao(AAn.Toks[vTrechos[t].Ini].Inicio,
            AAn.Toks[vTrechos[t].Fim].Fim - AAn.Toks[vTrechos[t].Ini].Inicio, vTrechos[t].Txt);
        end;
        if not GHandlerSeco then
        begin
          UsarUnitDeDados(AContexto, AArq);
          AddFeito(AContexto, ARegra, AAn, k, PreencherMarcas(rsCodRenomeado,
            ['de', AAn.N(k) + '.LoadFromDataset', 'para', TipoDosDados(AAn, k) + ' (RALMigRDWData)']));
        end;
      end;
      k := AAn.Toks.Proximo(k);
    end;
  finally
    vNomes.Free;
  end;
end;

/// A call that hands the parameters of this handler on to another handler of the
/// unit - Other(Params, Params.JsonMode, Result): the token of the ')' , or -1
function RepasseAOutroHandler(AAn: TAnalise; ATok: integer; const AInfo: THandlerInfo): integer;
var
  vAbre, vFecha, q: integer;
  vParams: boolean;
  vN: string;
begin
  Result := -1;
  vAbre := AAn.Toks.Proximo(ATok);
  if (GRotinasHandler = nil) or (GRotinasHandler.IndexOf(LowerCase(AAn.N(ATok))) < 0) or
     not AAn.EhSimb(vAbre, '(') then
    Exit;
  vFecha := AAn.Fecha(vAbre);
  vParams := False;
  q := AAn.Toks.Proximo(vAbre);
  while (q >= 0) and (q < vFecha) do
  begin
    if not AAn.EhId(q) then
      Exit;
    vN := AAn.N(q);
    if SameText(vN, AInfo.ParamsNome) then
    begin
      if AAn.EhSimb(AAn.Toks.Proximo(q), '.') then
      begin
        q := AAn.Toks.Proximo(AAn.Toks.Proximo(q));
        if not (AAn.IdIs(q, 'JsonMode') or AAn.IdIs(q, 'DataMode')) then
          Exit;
      end
      else
        vParams := True;
    end
    else if not (SameText(vN, AInfo.ResultNome) or SameText(vN, AInfo.ContentTypeNome) or
       SameText(vN, AInfo.StatusCodeNome) or SameText(vN, AInfo.RequestTypeNome) or
       (AInfo.OutrosNomes.IndexOf(vN) >= 0)) then
      Exit;
    q := AAn.Toks.Proximo(q);
    if AAn.EhSimb(q, ',') then
      q := AAn.Toks.Proximo(q)
    else if q <> vFecha then
      Exit;
  end;
  if vParams then
    Result := vFecha;
end;

/// The last token of the first argument of the call whose '(' is AAbre
function PrimeiroArgumento(AAn: TAnalise; AAbre: integer): integer;
var
  q, d, vFecha: integer;
begin
  vFecha := AAn.Fecha(AAbre);
  d := 0;
  q := AAn.Toks.Proximo(AAbre);
  while q < vFecha do
  begin
    if AAn.EhSimb(q, '(') or AAn.EhSimb(q, '[') then
      Inc(d)
    else if AAn.EhSimb(q, ')') or AAn.EhSimb(q, ']') then
      Dec(d)
    else if (d = 0) and AAn.EhSimb(q, ',') then
      Break;
    q := AAn.Toks.Proximo(q);
  end;
  Result := AAn.Toks.Anterior(q);
end;

procedure CorpoDoHandler(ARegra: TRegraMigracao; AContexto: TContextoMigracao;
  AAn: TAnalise; AArq: TArquivoMigrado; AIni, AFim: integer; const AInfo: THandlerInfo);
var
  i, vPonto, vMembro, vAbre, vFecha, vPos, vFimExpr: integer;
  vNome, vMem: string;
  vAnt, vDepois: boolean;
  vAs, vDepois2: integer;

  /// The constant of the framework used as an index: its value takes its place
  procedure TrocarIndice(AAbre, AFecha: integer);
  begin
    if IndiceDoParametro(AAn, AAn.Toks.Proximo(AAbre), AAn.Toks.Anterior(AFecha)) = '''undefined''' then
      AArq.Texto.AdicionarEdicao(AAn.Toks[AAn.Toks.Proximo(AAbre)].Inicio,
        AAn.Toks[AAn.Toks.Anterior(AFecha)].Fim - AAn.Toks[AAn.Toks.Proximo(AAbre)].Inicio, '''undefined''');
  end;

begin
  SetLength(GJsonIni, 0);
  SetLength(GJsonFim, 0);
  if not ConverterJsonRaw(ARegra, AContexto, AAn, AArq, AIni, AFim) then
    ConverterJsonDados(ARegra, AContexto, AAn, AArq, AIni, AFim);
  i := AIni;
  while (i < AFim) and (i >= 0) do
  begin
    if JsonConsumido(i) then
    begin
      i := AAn.Toks.Proximo(i);
      Continue;
    end;
    if not AAn.EhId(i) then
    begin
      i := AAn.Toks.Proximo(i);
      Continue;
    end;
    vNome := AAn.N(i);
    vAnt := AAn.EhSimb(AAn.Toks.Anterior(i), '.');
    if vAnt then
    begin
      i := AAn.Toks.Proximo(i);
      Continue;
    end;
    // the other framework's MIME table: GetMIMEType(file) has the same answer in RAL
    if (SameText(vNome, 'TRALRESTDWMIMEType') or SameText(vNome, 'TRESTDWMIMEType') or
        SameText(vNome, 'TDWMIMEType')) and AAn.EhSimb(AAn.Toks.Proximo(i), '.') and
       AAn.IdIs(AAn.Toks.Proximo(AAn.Toks.Proximo(i)), 'GetMIMEType') then
    begin
      vMembro := AAn.Toks.Proximo(AAn.Toks.Proximo(i));
      if not GHandlerSeco then
      begin
        AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[vMembro].Fim - AAn.Toks[i].Inicio,
          'TRALMIMEType.GetInstance.GetMIMEType');
        UsesUmaVez(AArq.Texto, 'RALMIMETypes', suInterface);
        AddFeito(AContexto, ARegra, AAn, i,
          PreencherMarcas(rsCodRenomeado, ['de', vNome + '.GetMIMEType', 'para', 'TRALMIMEType.GetInstance.GetMIMEType']));
      end;
      i := AAn.Toks.Proximo(vMembro);
      Continue;
    end;
    // bare GetMIMEType(file) of the other framework's units; DecodeStrings(x): RAL hands the value decoded
    if (SameText(vNome, 'GetMIMEType') or SameText(vNome, 'DecodeStrings')) and
       AAn.EhSimb(AAn.Toks.Proximo(i), '(') then
    begin
      if not GHandlerSeco then
      begin
        if SameText(vNome, 'GetMIMEType') then
        begin
          AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[i].Tamanho, 'TRALMIMEType.GetInstance.GetMIMEType');
          UsesUmaVez(AArq.Texto, 'RALMIMETypes', suInterface);
        end
        else
        begin
          // the token of a login is still in base64
          AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[i].Tamanho,
            IfThen(AInfo.Login, 'RDWDecode', ''));
          // the charset, of the Lazarus version
          vAbre := AAn.Toks.Proximo(i);
          vPos := AAn.Toks.Proximo(vAbre);
          while (vPos < AAn.Fecha(vAbre)) and not AAn.EhSimb(vPos, ',') do
            if AAn.EhSimb(vPos, '(') or AAn.EhSimb(vPos, '[') then
              vPos := AAn.Toks.Proximo(AAn.Fecha(vPos))
            else
              vPos := AAn.Toks.Proximo(vPos);
          if vPos < AAn.Fecha(vAbre) then
            AArq.Texto.AdicionarEdicao(AAn.Toks[vPos].Inicio,
              AAn.Toks[AAn.Fecha(vAbre)].Inicio - AAn.Toks[vPos].Inicio, '');
        end;
        AddFeito(AContexto, ARegra, AAn, i,
          PreencherMarcas(rsCodRenomeado, ['de', vNome, 'para', IfThen(AInfo.Login, 'RDWDecode', 'RAL')]));
      end;
      i := AAn.Toks.Proximo(i);
      Continue;
    end;
    // the parameters handed on to another handler of the unit
    vPos := RepasseAOutroHandler(AAn, i, AInfo);
    if vPos >= 0 then
    begin
      vAbre := AAn.Toks.Proximo(i);
      if not GHandlerSeco then
      begin
        AArq.Texto.AdicionarEdicao(AAn.Toks[vAbre].Inicio, AAn.Toks[vPos].Fim - AAn.Toks[vAbre].Inicio,
          '(ARequest, AResponse)');
        AddFeito(AContexto, ARegra, AAn, i,
          PreencherMarcas(rsCodRenomeado, ['de', AAn.Fatia(i, vPos), 'para', vNome + '(ARequest, AResponse)']));
      end;
      i := AAn.Toks.Proximo(vPos);
      Continue;
    end;
    // how the event answers: Params.JsonMode, the parameter dJsonMode and their values
    vMembro := -1;
    if SameText(vNome, AInfo.ParamsNome) and AAn.EhSimb(AAn.Toks.Proximo(i), '.') then
      vMembro := AAn.Toks.Proximo(AAn.Toks.Proximo(i))
    else if (NomeDeParametroRDW(vNome) = 'djsonmode') and (AInfo.OutrosNomes.IndexOf(vNome) >= 0) then
      vMembro := i;
    if (vMembro >= 0) and ((vMembro = i) or AAn.IdIs(vMembro, 'JsonMode') or AAn.IdIs(vMembro, 'DataMode')) and
       not AAn.EhSimb(AAn.Toks.Proximo(vMembro), ':=') then
    begin
      if not GHandlerSeco then
      begin
        AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[vMembro].Fim - AAn.Toks[i].Inicio, 'RDWJsonMode');
        UsarUnitDeDados(AContexto, AArq);
        AddFeito(AContexto, ARegra, AAn, i,
          PreencherMarcas(rsCodRenomeado, ['de', AAn.Fatia(i, vMembro), 'para', 'RDWJsonMode (RALMigRDWData)']));
      end;
      i := AAn.Toks.Proximo(vMembro);
      Continue;
    end;
    if SameText(vNome, 'jmPureJSON') or SameText(vNome, 'jmDataware') or SameText(vNome, 'dmRAW') or
       SameText(vNome, 'dmDataware') then
    begin
      if not GHandlerSeco then
        UsarUnitDeDados(AContexto, AArq);
      i := AAn.Toks.Proximo(i);
      Continue;
    end;
    if AInfo.Login then
    begin
      // the constants of a login: the same message, and the first position of a string
      if SameText(vNome, 'cInvalidAuth') or SameText(vNome, 'InitStrPos') then
      begin
        if not GHandlerSeco then
          AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[i].Tamanho,
            IfThen(SameText(vNome, 'InitStrPos'), '1', 'cRDWInvalidAuth'));
        i := AAn.Toks.Proximo(i);
        Continue;
      end;
      if (AInfo.OpcoesNome <> '') and SameText(vNome, AInfo.OpcoesNome) then
      begin
        vMembro := AAn.Toks.Proximo(AAn.Toks.Proximo(i));
        if not AAn.EhSimb(AAn.Toks.Proximo(i), '.') or
           (Pos(',' + LowerCase(AAn.N(vMembro)) + ',', ',gettoken,fromtoken,secrets,begintime,endtime,' +
            'lifecycle,key,tokentype,tokenhash,serversignature,gettokenevent,') = 0) or
           // one request does not change the key of the server
           (AAn.EhSimb(AAn.Toks.Proximo(vMembro), ':=') and (Pos(',' + LowerCase(AAn.N(vMembro)) + ',',
            ',tokenhash,serversignature,gettokenevent,') > 0)) then
          ManualHandler(ARegra, AContexto, AAn, i, AAn.FimDoComando(i), vNome);
        i := AAn.Toks.Proximo(i);
        Continue;
      end;
      if (AInfo.SemValor.IndexOf(vNome) >= 0) and not GHandlerSeco then
      begin
        AContexto.Resultado.AdicionarManual(ARegra.Id, AArq.Relativo, AAn.Linha(i),
          Format(SProbLoginVazio, [vNome]), Format(SFazerLoginVazio, [vNome]),
          AAn.Fatia(i, AAn.FimDoComando(i)), ARegra.Wiki);
        AInfo.SemValor.Delete(AInfo.SemValor.IndexOf(vNome));
      end;
    end;
    // something only the other framework has (a type, a constant)
    if DoOutro(ARegra, 'identificadores', AAn, i) or DoOutro(ARegra, 'tipos', AAn, i) then
    begin
      ManualHandler(ARegra, AContexto, AAn, i, AAn.FimDoComando(i), vNome);
      i := AAn.Toks.Proximo(i);
      Continue;
    end;
    // Params.ItemsString[...]
    if SameText(vNome, AInfo.ParamsNome) then
    begin
      vPonto := AAn.Toks.Proximo(i);
      vMembro := AAn.Toks.Proximo(vPonto);
      // the whole set of params: ToJSON, Count and Items[I] have a RAL counterpart
      if AAn.EhSimb(vPonto, '.') and AAn.EhId(vMembro) and
         (AAn.IdIs(vMembro, 'ToJSON') or AAn.IdIs(vMembro, 'Count') or AAn.IdIs(vMembro, 'RawBody') or
          (AAn.IdIs(vMembro, 'Items') and AAn.EhSimb(AAn.Toks.Proximo(vMembro), '['))) then
      begin
        if not GHandlerSeco then
        begin
          if AAn.IdIs(vMembro, 'ToJSON') then
            AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[vMembro].Fim - AAn.Toks[i].Inicio, 'ARequest.Params.AsJSON')
          else if AAn.IdIs(vMembro, 'Count') then
            AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[vMembro].Fim - AAn.Toks[i].Inicio, 'ARequest.Params.Count')
          else if AAn.IdIs(vMembro, 'RawBody') then
          begin
            vPonto := AAn.Toks.Proximo(vMembro);
            if AAn.EhSimb(vPonto, '.') and AAn.IdIs(AAn.Toks.Proximo(vPonto), 'AsObject') then
            begin
              vMembro := AAn.Toks.Proximo(vPonto);
              AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[vMembro].Fim - AAn.Toks[i].Inicio, 'ARequest.Body.AsString');
            end
            else
              AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[vMembro].Fim - AAn.Toks[i].Inicio, 'ARequest.Body');
          end
          else
            AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[vMembro].Fim - AAn.Toks[i].Inicio, 'ARequest.Params.Index');
          AddFeito(AContexto, ARegra, AAn, i,
            PreencherMarcas(rsCodRenomeado, ['de', vNome + '.' + AAn.N(vMembro), 'para', 'ARequest.Params']));
        end;
        i := AAn.Toks.Proximo(vMembro);
        Continue;
      end;
      // Params.CreateParam('user', x) of OnBeforeGetToken: a field of the login request
      if AInfo.Login and AInfo.Cliente and AAn.EhSimb(vPonto, '.') and AAn.IdIs(vMembro, 'CreateParam') and
         AAn.EhSimb(AAn.Toks.Proximo(vMembro), '(') then
      begin
        vAbre := AAn.Toks.Proximo(vMembro);
        vFecha := AAn.Fecha(vAbre);
        if PrimeiroArgumento(AAn, vAbre) < AAn.Toks.Anterior(vFecha) then
        begin
          if not GHandlerSeco then
          begin
            AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[vMembro].Fim - AAn.Toks[i].Inicio,
              'ARequest.Params.AddParam');
            AArq.Texto.AdicionarEdicao(AAn.Toks[vFecha].Inicio, 0, ', rpkFIELD');
            AddFeito(AContexto, ARegra, AAn, i,
              PreencherMarcas(rsCodRenomeado, ['de', vNome + '.CreateParam(...)', 'para', 'ARequest.Params.AddParam(...)']));
          end;
          i := AAn.Toks.Proximo(vAbre);
          Continue;
        end;
      end;
      if AAn.EhSimb(vPonto, '.') and AAn.IdIs(vMembro, 'ItemsString') and
         AAn.EhSimb(AAn.Toks.Proximo(vMembro), '[') then
      begin
        vAbre := AAn.Toks.Proximo(vMembro);
        vFecha := AAn.Fecha(vAbre);
        vPos := AAn.Toks.Proximo(vFecha);
        // Params.ItemsString['UNDEFINED'].AsString: the body of a request that is not a
        // list of parameters
        if SameText(IndiceDoParametro(AAn, AAn.Toks.Proximo(vAbre), AAn.Toks.Anterior(vFecha)), '''UNDEFINED''') and
           AAn.EhSimb(vPos, '.') and (AAn.IdIs(AAn.Toks.Proximo(vPos), 'AsString') or
           AAn.IdIs(AAn.Toks.Proximo(vPos), 'Value') or AAn.IdIs(AAn.Toks.Proximo(vPos), 'AsWideString')) and
           not AAn.EhSimb(AAn.Toks.Proximo(AAn.Toks.Proximo(vPos)), ':=') then
        begin
          vPos := AAn.Toks.Proximo(vPos);
          if not GHandlerSeco then
          begin
            AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[vPos].Fim - AAn.Toks[i].Inicio,
              'ARequest.RequestText');
            AddFeito(AContexto, ARegra, AAn, i,
              PreencherMarcas(rsCodRenomeado, ['de', AAn.Fatia(i, vPos), 'para', 'ARequest.RequestText']));
          end;
          i := AAn.Toks.Proximo(vPos);
          Continue;
        end;
        // Params.ItemsString['x'] alone (a test against Nil, a param passed on)
        if (vPos >= 0) and not AAn.EhSimb(vPos, '.') and not AAn.EhSimb(vPos, ':=') then
        begin
          if not GHandlerSeco then
          begin
            AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio,
              AAn.Toks[vMembro].Fim - AAn.Toks[i].Inicio, 'ARequest.Params.Get');
            TrocarIndice(vAbre, vFecha);
            AddFeito(AContexto, ARegra, AAn, i,
              PreencherMarcas(rsCodRenomeado, ['de', vNome + '.ItemsString[...]',
                'para', 'ARequest.Params.Get[...]']));
          end;
          i := AAn.Toks.Proximo(vFecha);
          Continue;
        end;
        if AAn.EhSimb(vPos, '.') and AAn.EhId(AAn.Toks.Proximo(vPos)) then
        begin
          vMem := AAn.N(AAn.Toks.Proximo(vPos));
          vDepois2 := AAn.Toks.Proximo(AAn.Toks.Proximo(vPos));
          // Params.ItemsString['x'].AsXxx := value  ->  AResponse.Params.AddParam('x', value)
          if AAn.EhSimb(vDepois2, ':=') and not AInfo.Porta and
             (Pos(',' + LowerCase(vMem) + ',', ',asstring,asinteger,asboolean,asfloat,asdatetime,aslargeint,ascurrency,aswidestring,asobject,value,') > 0) then
          begin
            if not GHandlerSeco then
            begin
              vFimExpr := AAn.FimDoComando(vDepois2);
              AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[vDepois2].Fim - AAn.Toks[i].Inicio,
                IfThen(AInfo.Login and AInfo.Cliente, 'ARequest', 'AResponse') + '.Params.AddParam(' +
                IndiceDoParametro(AAn, AAn.Toks.Proximo(vAbre), AAn.Toks.Anterior(vFecha)) + ', ' +
                ConversaoParaTexto(vMem, True));
              AArq.Texto.AdicionarEdicao(AAn.Toks[vFimExpr].Fim, 0, ConversaoParaTexto(vMem, False) +
                IfThen(AInfo.Login and AInfo.Cliente, ', rpkFIELD)', ', rpkBODY)'));
              AddFeito(AContexto, ARegra, AAn, i,
                PreencherMarcas(rsCodRenomeado, ['de', vNome + '.ItemsString[...].' + vMem + ' :=',
                  'para', 'AResponse.Params.AddParam(...)']));
            end;
            i := AAn.Toks.Proximo(vDepois2);
            Continue;
          end;
          // Params.ItemsString['x'].LoadFromDataSet(D) ->  RDWAddDataSet(AResponse.Params, 'x', D)
          // Params.ItemsString['x'].SaveToDataSet(D)   ->  RDWSaveToDataSet(ARequest.Params.Get['x'], D)
          if ((SameText(vMem, 'LoadFromDataSet') and not AInfo.Porta) or SameText(vMem, 'SaveToDataSet')) and
             AAn.EhSimb(vDepois2, '(') and AAn.ComecaComando(i) and (AAn.FimDoComando(i) = AAn.Fecha(vDepois2)) and
             (PrimeiroArgumento(AAn, vDepois2) = AAn.Toks.Anterior(AAn.Fecha(vDepois2))) then
          begin
            if not GHandlerSeco then
            begin
              if SameText(vMem, 'LoadFromDataSet') then
                AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[vDepois2].Fim - AAn.Toks[i].Inicio,
                  'RDWAddDataSet(AResponse.Params, ' +
                  IndiceDoParametro(AAn, AAn.Toks.Proximo(vAbre), AAn.Toks.Anterior(vFecha)) + ', ')
              else
                AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[vDepois2].Fim - AAn.Toks[i].Inicio,
                  'RDWSaveToDataSet(ARequest.Params.Get[' +
                  IndiceDoParametro(AAn, AAn.Toks.Proximo(vAbre), AAn.Toks.Anterior(vFecha)) + '], ');
              UsarUnitDeDataSet(AContexto, AArq);
              AddFeito(AContexto, ARegra, AAn, i,
                PreencherMarcas(rsCodRenomeado, ['de', vNome + '.ItemsString[...].' + vMem,
                  'para', IfThen(SameText(vMem, 'LoadFromDataSet'), 'RDWAddDataSet', 'RDWSaveToDataSet') +
                  ' (RALMigRDWDataSet)']));
            end;
            i := AAn.Toks.Proximo(vDepois2);
            Continue;
          end;
          // Params.ItemsString['x'].LoadFromStream(S)  ->  AResponse.Params.AddParam('x', S, rpkBODY)
          // Params.ItemsString['x'].SaveToStream(S)    ->  RDWSaveToStream(ARequest.Params.Get['x'], S)
          if ((SameText(vMem, 'LoadFromStream') and not AInfo.Porta) or SameText(vMem, 'SaveToStream')) and
             AAn.EhSimb(vDepois2, '(') and AAn.ComecaComando(i) and (AAn.FimDoComando(i) = AAn.Fecha(vDepois2)) then
          begin
            vFimExpr := PrimeiroArgumento(AAn, vDepois2);
            if not GHandlerSeco then
            begin
              if SameText(vMem, 'LoadFromStream') then
                AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[vDepois2].Fim - AAn.Toks[i].Inicio,
                  'AResponse.Params.AddParam(' + IndiceDoParametro(AAn, AAn.Toks.Proximo(vAbre), AAn.Toks.Anterior(vFecha)) + ', ')
              else
              begin
                AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[vDepois2].Fim - AAn.Toks[i].Inicio,
                  'RDWSaveToStream(ARequest.Params.Get' + AAn.Fatia(vAbre, vFecha) + ', ');
                UsesUmaVez(AArq.Texto, 'RALMigRDWJSON', suImplementation);
                GerarUnitDeApoio(AContexto, 'RALMigRDWJSON', AArq);
              end;
              AArq.Texto.AdicionarEdicao(AAn.Toks[vFimExpr].Fim, AAn.Toks[AAn.Fecha(vDepois2)].Fim - AAn.Toks[vFimExpr].Fim,
                IfThen(SameText(vMem, 'LoadFromStream'), ', rpkBODY)', ')'));
              AddFeito(AContexto, ARegra, AAn, i,
                PreencherMarcas(rsCodRenomeado, ['de', vNome + '.ItemsString[...].' + vMem,
                  'para', IfThen(SameText(vMem, 'LoadFromStream'), 'AResponse.Params.AddParam(...)', 'RDWSaveToStream(...)')]));
            end;
            i := AAn.Fecha(vDepois2);
            Continue;
          end;
          if not AAn.EhSimb(vDepois2, ':=') and (SameText(vMem, 'AsString') or SameText(vMem, 'AsInteger') or
             SameText(vMem, 'IsNull') or SameText(vMem, 'IsEmpty') or
             SameText(vMem, 'AsBoolean') or SameText(vMem, 'AsStream') or
             SameText(vMem, 'AsFloat') or SameText(vMem, 'Value') or
             SameText(vMem, 'AsDateTime') or SameText(vMem, 'AsLargeInt') or
             SameText(vMem, 'AsCurrency') or SameText(vMem, 'AsWideString') or
             SameText(vMem, 'AsObject')) then
          begin
            if not GHandlerSeco then
            begin
              AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio,
                AAn.Toks[vMembro].Fim - AAn.Toks[i].Inicio,
                IfThen(SameText(vMem, 'AsDateTime'), 'RDWDateTime(', '') + 'ARequest.Params.Get');
              TrocarIndice(vAbre, vFecha);
              if SameText(vMem, 'AsDateTime') then
              begin
                AArq.Texto.AdicionarEdicao(AAn.Toks[vPos].Inicio,
                  AAn.Toks[AAn.Toks.Proximo(vPos)].Fim - AAn.Toks[vPos].Inicio, ')');
                UsesUmaVez(AArq.Texto, 'RALMigRDWJSON', suImplementation);
                GerarUnitDeApoio(AContexto, 'RALMigRDWJSON', AArq);
              end
              else if SameText(vMem, 'AsFloat') or SameText(vMem, 'AsCurrency') then
                AArq.Texto.AdicionarEdicao(AAn.Toks[AAn.Toks.Proximo(vPos)].Inicio,
                  AAn.Toks[AAn.Toks.Proximo(vPos)].Tamanho, 'AsDouble')
              else if SameText(vMem, 'AsLargeInt') then
                AArq.Texto.AdicionarEdicao(AAn.Toks[AAn.Toks.Proximo(vPos)].Inicio,
                  AAn.Toks[AAn.Toks.Proximo(vPos)].Tamanho, 'AsInt64')
              else if SameText(vMem, 'AsWideString') then
                AArq.Texto.AdicionarEdicao(AAn.Toks[AAn.Toks.Proximo(vPos)].Inicio,
                  AAn.Toks[AAn.Toks.Proximo(vPos)].Tamanho, 'AsString')
              else if SameText(vMem, 'IsNull') or SameText(vMem, 'IsEmpty') then
                AArq.Texto.AdicionarEdicao(AAn.Toks[AAn.Toks.Proximo(vPos)].Inicio,
                  AAn.Toks[AAn.Toks.Proximo(vPos)].Tamanho, 'IsNilOrEmpty')
              else if SameText(vMem, 'Value') or SameText(vMem, 'AsObject') then
                AArq.Texto.AdicionarEdicao(AAn.Toks[AAn.Toks.Proximo(vPos)].Inicio,
                  AAn.Toks[AAn.Toks.Proximo(vPos)].Tamanho, 'AsString');
            end;
            if not GHandlerSeco then AddFeito(AContexto, ARegra, AAn, i,
              PreencherMarcas(rsCodRenomeado, ['de', vNome + '.ItemsString[...].' + vMem,
                'para', 'ARequest.Params.Get[...].' + IfThen(SameText(vMem, 'AsFloat'), 'AsDouble',
                  IfThen(SameText(vMem, 'Value') or SameText(vMem, 'AsObject'), 'AsString', vMem))]));
            i := AAn.Toks.Proximo(AAn.Toks.Proximo(vPos));
            Continue;
          end;
        end;
      end;
      ManualHandler(ARegra, AContexto, AAn, i, AAn.FimDoComando(i), vNome);
      i := AAn.Toks.Proximo(i);
      Continue;
    end;
    // Result
    if (AInfo.ResultNome <> '') and SameText(vNome, AInfo.ResultNome) then
    begin
      vDepois := AAn.EhSimb(AAn.Toks.Proximo(i), '.');
      // the text goes with the params the handler answers, under the name RDW gives it: the
      // body of the response alone would take their place
      vMembro := i;
      if AInfo.ResultTipo = 'tstringlist' then
      begin
        vMembro := -1;
        if vDepois and AAn.IdIs(AAn.Toks.Proximo(AAn.Toks.Proximo(i)), 'Text') then
          vMembro := AAn.Toks.Proximo(AAn.Toks.Proximo(i));
      end;
      if AInfo.Misto and (vMembro >= 0) and (AInfo.ResultTipo <> 'stream') and
         ((AInfo.ResultTipo = 'tstringlist') or not vDepois) then
      begin
        vPos := AAn.Toks.Proximo(vMembro);
        if AAn.EhSimb(vPos, ':=') and AAn.ComecaComando(i) then
        begin
          if not GHandlerSeco then
          begin
            AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[vPos].Fim - AAn.Toks[i].Inicio,
              'AResponse.Params.AddParam(''undefined'',');
            AArq.Texto.AdicionarEdicao(AAn.Toks[AAn.FimDoComando(i)].Fim, 0, ', rpkBODY)');
          end;
        end
        else
        begin
          vPos := vMembro;
          if not GHandlerSeco then
            AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[vPos].Fim - AAn.Toks[i].Inicio,
              'AResponse.Params.Get[''undefined''].AsString');
        end;
        if not GHandlerSeco then
          AddFeito(AContexto, ARegra, AAn, i,
            PreencherMarcas(rsCodRenomeado, ['de', AAn.Fatia(i, vMembro), 'para', 'AResponse.Params (undefined)']));
        i := AAn.Toks.Proximo(vPos);
        Continue;
      end;
      vMembro := -1;
      if vDepois then
        vMembro := AAn.Toks.Proximo(AAn.Toks.Proximo(i));
      // Result.Add(x) and Result.Clear of the string list
      if (AInfo.ResultTipo = 'tstringlist') and (vMembro >= 0) and not AInfo.Misto and AAn.ComecaComando(i) and
         ((AAn.IdIs(vMembro, 'Add') and AAn.EhSimb(AAn.Toks.Proximo(vMembro), '(') and
           (AAn.Fecha(AAn.Toks.Proximo(vMembro)) = AAn.FimDoComando(i))) or
          (AAn.IdIs(vMembro, 'Clear') and (vMembro = AAn.FimDoComando(i)))) then
      begin
        vPos := vMembro;
        if not GHandlerSeco then
        begin
          if AAn.IdIs(vMembro, 'Clear') then
            AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[vMembro].Fim - AAn.Toks[i].Inicio,
              'AResponse.ResponseText := ''''')
          else
          begin
            AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[AAn.Toks.Proximo(vMembro)].Fim - AAn.Toks[i].Inicio,
              'RDWAddLine(AResponse, ');
            UsesUmaVez(AArq.Texto, 'RALMigRDWJSON', suImplementation);
            GerarUnitDeApoio(AContexto, 'RALMigRDWJSON', AArq);
          end;
          AddFeito(AContexto, ARegra, AAn, i,
            PreencherMarcas(rsCodRenomeado, ['de', AAn.Fatia(i, vMembro), 'para', 'AResponse.ResponseText']));
        end;
        i := AAn.Toks.Proximo(vPos);
        Continue;
      end;
      if (AInfo.ResultTipo = 'string') and not vDepois then
      begin
        if not GHandlerSeco then AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[i].Tamanho, 'AResponse.ResponseText');
        if not GHandlerSeco then AddFeito(AContexto, ARegra, AAn, i,
          PreencherMarcas(rsCodRenomeado, ['de', vNome, 'para', 'AResponse.ResponseText']));
      end
      else if (AInfo.ResultTipo = 'tstringlist') and vDepois and
              AAn.IdIs(AAn.Toks.Proximo(AAn.Toks.Proximo(i)), 'Text') then
      begin
        vMembro := AAn.Toks.Proximo(AAn.Toks.Proximo(i));
        if not GHandlerSeco then AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[vMembro].Fim - AAn.Toks[i].Inicio,
          'AResponse.ResponseText');
        if not GHandlerSeco then AddFeito(AContexto, ARegra, AAn, i,
          PreencherMarcas(rsCodRenomeado, ['de', vNome + '.Text', 'para', 'AResponse.ResponseText']));
        i := AAn.Toks.Proximo(vMembro);
        Continue;
      end
      else if (AInfo.ResultTipo = 'stream') and vDepois and
              AAn.IdIs(AAn.Toks.Proximo(AAn.Toks.Proximo(i)), 'LoadFromFile') and
              AAn.EhSimb(AAn.Toks.Proximo(AAn.Toks.Proximo(AAn.Toks.Proximo(i))), '(') then
      begin
        // the body is the file: the response takes it and types it by its extension
        vMembro := AAn.Toks.Proximo(AAn.Toks.Proximo(i));
        if not GHandlerSeco then
        begin
          AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[vMembro].Fim - AAn.Toks[i].Inicio,
            'AResponse.Answer');
          AddFeito(AContexto, ARegra, AAn, i,
            PreencherMarcas(rsCodRenomeado, ['de', vNome + '.LoadFromFile', 'para', 'AResponse.Answer']));
        end;
        i := AAn.Toks.Proximo(vMembro);
        Continue;
      end
      else if (AInfo.ResultTipo = 'stream') and AAn.EhSimb(AAn.Toks.Proximo(i), ':=') and
              AAn.ComandoSimples(i) and AAn.EhSimb(AAn.Toks.Proximo(AAn.FimDoComando(i)), ';') and
              SameText(StringReplace(AAn.Fatia(AAn.Toks.Proximo(AAn.Toks.Proximo(i)), AAn.FimDoComando(i)), ' ', '',
                [rfReplaceAll]), 'TMemoryStream.Create') then
      begin
        // the response has its own body
        vFimExpr := AAn.Toks.Proximo(AAn.FimDoComando(i));
        if not GHandlerSeco then
        begin
          AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[vFimExpr].Fim - AAn.Toks[i].Inicio, '');
          AddFeito(AContexto, ARegra, AAn, i,
            PreencherMarcas(rsCodRenomeado, ['de', vNome + ' := TMemoryStream.Create', 'para', '(removido)']));
        end;
        i := AAn.Toks.Proximo(vFimExpr);
        Continue;
      end
      else if (AInfo.ResultTipo = 'stream') and vDepois and
              AAn.IdIs(AAn.Toks.Proximo(AAn.Toks.Proximo(i)), 'CopyFrom') and
              AAn.EhSimb(AAn.Toks.Proximo(AAn.Toks.Proximo(AAn.Toks.Proximo(i))), '(') and
              ConverterCopyFrom(ARegra, AContexto, AAn, AArq, i, vNome) then
      begin
        i := AAn.Toks.Proximo(AAn.FimDoComando(i));
        Continue;
      end
      else if (AInfo.ResultTipo = 'stream') and vDepois and
              AAn.IdIs(AAn.Toks.Proximo(AAn.Toks.Proximo(i)), 'Position') and
              AAn.EhSimb(AAn.Toks.Proximo(AAn.Toks.Proximo(AAn.Toks.Proximo(i))), ':=') and
              (AAn.Fatia(AAn.Toks.Proximo(AAn.Toks.Proximo(AAn.Toks.Proximo(AAn.Toks.Proximo(i)))),
                 AAn.Toks.Proximo(AAn.Toks.Proximo(AAn.Toks.Proximo(AAn.Toks.Proximo(i))))) = '0') then
      begin
        // rewinding the stream: the response reads its own body from the start
        vFimExpr := AAn.FimDoComando(i);
        if not GHandlerSeco then
        begin
          vPos := AAn.Toks.Anterior(i);
          if (vPos >= 0) and (AAn.EhSimb(vPos, ';') or AAn.EhPal(vPos, 'begin')) then
          begin
            vDepois2 := vFimExpr;
            if AAn.EhSimb(AAn.Toks.Proximo(vFimExpr), ';') then
              vDepois2 := AAn.Toks.Proximo(vFimExpr);
            AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[vDepois2].Fim - AAn.Toks[i].Inicio, '');
          end
          else
            AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[AAn.Toks.Proximo(AAn.Toks.Proximo(AAn.Toks.Proximo(AAn.Toks.Proximo(i))))].Fim - AAn.Toks[i].Inicio, 'begin end');
          AddFeito(AContexto, ARegra, AAn, i,
            PreencherMarcas(rsCodRenomeado, ['de', vNome + '.Position := 0', 'para', '(removido)']));
        end;
        i := AAn.Toks.Proximo(vFimExpr);
        Continue;
      end
      else
        ManualHandler(ARegra, AContexto, AAn, i, AAn.FimDoComando(i), vNome);
      i := AAn.Toks.Proximo(i);
      Continue;
    end;
    if (AInfo.ContentTypeNome <> '') and SameText(vNome, AInfo.ContentTypeNome) then
    begin
      if not GHandlerSeco then AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[i].Tamanho, 'AResponse.ContentType');
      if not GHandlerSeco then AddFeito(AContexto, ARegra, AAn, i,
        PreencherMarcas(rsCodRenomeado, ['de', vNome, 'para', 'AResponse.ContentType']));
    end
    else if (AInfo.StatusCodeNome <> '') and SameText(vNome, AInfo.StatusCodeNome) then
    begin
      if not GHandlerSeco then AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[i].Tamanho, 'AResponse.StatusCode');
      if not GHandlerSeco then AddFeito(AContexto, ARegra, AAn, i,
        PreencherMarcas(rsCodRenomeado, ['de', vNome, 'para', 'AResponse.StatusCode']));
    end
    else if (AInfo.RequestTypeNome <> '') and SameText(vNome, AInfo.RequestTypeNome) then
    begin
      if not GHandlerSeco then AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[i].Tamanho, 'ARequest.Method');
      if not GHandlerSeco then AddFeito(AContexto, ARegra, AAn, i,
        PreencherMarcas(rsCodRenomeado, ['de', vNome, 'para', 'ARequest.Method']));
    end
    else if (AInfo.RequestTypeNome <> '') and (Length(vNome) > 2) and
            (Pos(',' + LowerCase(vNome) + ',', ',rtget,rtpost,rtput,rtpatch,rtdelete,rtoptions,rthead,') > 0) then
    begin
      if not GHandlerSeco then AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[i].Tamanho, 'am' + UpperCase(Copy(vNome, 3, MaxInt)));
      if not GHandlerSeco then AddFeito(AContexto, ARegra, AAn, i,
        PreencherMarcas(rsCodRenomeado, ['de', vNome, 'para', 'am' + UpperCase(Copy(vNome, 3, MaxInt))]));
    end
    else if (NomeDeParametroRDW(vNome) = 'requestheader') and (AInfo.OutrosNomes.IndexOf(vNome) >= 0) and not AInfo.Porta and
            AAn.EhSimb(AAn.Toks.Proximo(i), '.') and
            AAn.IdIs(AAn.Toks.Proximo(AAn.Toks.Proximo(i)), 'Values') and
            AAn.EhSimb(AAn.Toks.Proximo(AAn.Toks.Proximo(AAn.Toks.Proximo(i))), '[') then
    begin
      // RequestHeader.Values['Name']
      vMembro := AAn.Toks.Proximo(AAn.Toks.Proximo(i));
      vAbre := AAn.Toks.Proximo(vMembro);
      vFecha := AAn.Fecha(vAbre);
      vPos := AAn.Toks.Proximo(vFecha);
      if AAn.EhSimb(vPos, ':=') then
      begin
        // written: a header of the answer
        if not GHandlerSeco then
        begin
          AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[vPos].Fim - AAn.Toks[i].Inicio,
            'AResponse.Params.AddParam(' + AAn.Fatia(AAn.Toks.Proximo(vAbre), AAn.Toks.Anterior(vFecha)) + ',');
          AArq.Texto.AdicionarEdicao(AAn.Toks[AAn.FimDoComando(vPos)].Fim, 0, ', rpkHEADER)');
          AddFeito(AContexto, ARegra, AAn, i,
            PreencherMarcas(rsCodRenomeado, ['de', AAn.Fatia(i, vFecha) + ' :=', 'para', 'AResponse.Params.AddParam(...)']));
        end;
        i := vPos;
      end
      else if not GHandlerSeco then
      begin
        AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[vAbre].Fim - AAn.Toks[i].Inicio, 'ARequest.GetHeader(');
        AArq.Texto.AdicionarEdicao(AAn.Toks[vFecha].Inicio, AAn.Toks[vFecha].Tamanho, ')');
        AddFeito(AContexto, ARegra, AAn, i,
          PreencherMarcas(rsCodRenomeado, ['de', AAn.Fatia(i, vFecha), 'para', 'ARequest.GetHeader(...)']));
      end;
    end
    else if (NomeDeParametroRDW(vNome) = 'requestheader') and (AInfo.OutrosNomes.IndexOf(vNome) >= 0) and not AInfo.Porta and
            AAn.EhSimb(AAn.Toks.Proximo(i), '.') and AAn.ComecaComando(i) and
            AAn.IdIs(AAn.Toks.Proximo(AAn.Toks.Proximo(i)), 'Add') and
            AAn.EhSimb(AAn.Toks.Proximo(AAn.Toks.Proximo(AAn.Toks.Proximo(i))), '(') then
    begin
      // RequestHeader.Add('Name=value'): a header of the answer
      vAbre := AAn.Toks.Proximo(AAn.Toks.Proximo(AAn.Toks.Proximo(i)));
      if not GHandlerSeco then
      begin
        AArq.Texto.AdicionarEdicao(AAn.Toks[i].Inicio, AAn.Toks[vAbre].Fim - AAn.Toks[i].Inicio,
          'RDWAddHeader(AResponse, ');
        UsesUmaVez(AArq.Texto, 'RALMigRDWJSON', suImplementation);
        GerarUnitDeApoio(AContexto, 'RALMigRDWJSON', AArq);
        AddFeito(AContexto, ARegra, AAn, i,
          PreencherMarcas(rsCodRenomeado, ['de', vNome + '.Add', 'para', 'RDWAddHeader (RALMigRDWJSON)']));
      end;
      i := vAbre;
    end
    else if (AInfo.OutrosNomes.IndexOf(vNome) >= 0) and not AInfo.Porta then
    begin
      for vAs := 0 to AInfo.OutrosNomes.Count - 1 do
        if SameText(AInfo.OutrosNomes[vAs], vNome) then
          ManualHandler(ARegra, AContexto, AAn, i, AAn.FimDoComando(i), vNome);
    end;
    i := AAn.Toks.Proximo(i);
  end;
end;

function InicioDoMetodo(AAn: TAnalise; const AClasse, ANome: string): integer;
var
  i, vPonto: integer;
begin
  Result := -1;
  for i := 0 to AAn.Toks.Count - 1 do
    if AAn.EhPal(i, 'procedure') and AAn.IdIs(AAn.Toks.Proximo(i), AClasse) then
    begin
      vPonto := AAn.Toks.Proximo(AAn.Toks.Proximo(i));
      if AAn.EhSimb(vPonto, '.') and AAn.IdIs(AAn.Toks.Proximo(vPonto), ANome) and (AAn.FimDaRotina(i) > i) then
        Exit(i);
    end;
end;

/// Whether the token ATok, the params of a handler, starts a write: ItemsString['x'].AsXxx :=
/// or the Load of a stream or of a dataset
function EscreveParametro(AAn: TAnalise; ATok: integer): boolean;
var
  k: integer;
begin
  Result := False;
  k := AAn.Toks.Proximo(AAn.Toks.Proximo(ATok));
  if not (AAn.EhSimb(AAn.Toks.Proximo(ATok), '.') and AAn.IdIs(k, 'ItemsString')) then
    Exit;
  k := AAn.Toks.Proximo(k);
  if not AAn.EhSimb(k, '[') then
    Exit;
  k := AAn.Toks.Proximo(AAn.Fecha(k));
  if not AAn.EhSimb(k, '.') then
    Exit;
  k := AAn.Toks.Proximo(k);
  Result := AAn.EhSimb(AAn.Toks.Proximo(k), ':=') or AAn.IdIs(k, 'LoadFromStream') or
    AAn.IdIs(k, 'LoadFromDataSet');
end;

function PortaConhecida(AArq: TArquivoMigrado; AContexto: TContextoMigracao; const AClasse, AMetodo: string): boolean;
var
  vAn: TAnalise;
  vTipos: TStringList;
  vInfo: THandlerInfo;
  i, vAbre: integer;
begin
  Result := False;
  vTipos := TStringList.Create;
  vInfo.OutrosNomes := TStringList.Create;
  vAn := NovaAnalise(AArq, AContexto);
  try
    vTipos.CommaText := 'tdwparams,trestdwparams,tralrestdwparams';
    i := InicioDoMetodo(vAn, AClasse, AMetodo);
    if i < 0 then
      Exit;
    vAbre := vAn.Toks.Proximo(vAn.Toks.Proximo(vAn.Toks.Proximo(vAn.Toks.Proximo(i))));
    Result := vAn.EhSimb(vAbre, '(') and LerAssinaturaPorta(vAn, vAbre, vAn.Fecha(vAbre), vTipos, vInfo);
  finally
    vAn.Free;
    vInfo.OutrosNomes.Free;
    vTipos.Free;
  end;
end;

{ The OnGetDataError and OnConnection of RESTDW2RAL, (Boolean; const StringRAL), take a string
  in the support units; no event of RAL has that signature }
procedure TrocarStringDosAvisos(AArq: TArquivoMigrado; AAn: TAnalise);
var
  i, j, vAbre: integer;
begin
  for i := 0 to AAn.Toks.Count - 1 do
  begin
    if not AAn.EhPal(i, 'procedure') or JaDesativado(AArq, AAn.Toks[i].Inicio) then
      Continue;
    j := AAn.Toks.Proximo(i);
    while (j >= 0) and AAn.EhId(j) and AAn.EhSimb(AAn.Toks.Proximo(j), '.') do
      j := AAn.Toks.Proximo(AAn.Toks.Proximo(j));
    if (j < 0) or not AAn.EhId(j) then
      Continue;
    vAbre := AAn.Toks.Proximo(j);
    if not AAn.EhSimb(vAbre, '(') then
      Continue;
    // name : Boolean ; const name : StringRAL )
    j := AAn.Toks.Proximo(vAbre);
    if AAn.EhPal(j, 'const') then
      j := AAn.Toks.Proximo(j);
    j := AAn.Toks.Proximo(j);
    if not AAn.EhSimb(j, ':') or not AAn.IdIs(AAn.Toks.Proximo(j), 'Boolean') then
      Continue;
    j := AAn.Toks.Proximo(AAn.Toks.Proximo(j));
    if not AAn.EhSimb(j, ';') or not AAn.EhPal(AAn.Toks.Proximo(j), 'const') then
      Continue;
    j := AAn.Toks.Proximo(AAn.Toks.Proximo(AAn.Toks.Proximo(j)));
    if not AAn.EhSimb(j, ':') then
      Continue;
    j := AAn.Toks.Proximo(j);
    if AAn.IdIs(j, 'StringRAL') and AAn.EhSimb(AAn.Toks.Proximo(j), ')') then
      AArq.Texto.AdicionarEdicao(AAn.Toks[j].Inicio, AAn.Toks[j].Tamanho, 'string');
  end;
end;

function ReescreverHandlers(ARegra: TRegraMigracao; AContexto: TContextoMigracao;
  AArq: TArquivoMigrado): integer;
var
  vAn: TAnalise;
  vTipos: TStringList;
  i, j, k, vFecha, vFimRot, vProblemas, vFim: integer;
  vRespParam, vRespTexto: boolean;
  vAssina, vNomeRot: string;
  vInfo: THandlerInfo;
  vDeclarou, vEmImpl: boolean;
begin
  Result := 0;
  vTipos := TStringList.Create;
  vAn := NovaAnalise(AArq, AContexto);
  vInfo.OutrosNomes := TStringList.Create;
  vInfo.SemValor := TStringList.Create;
  try
    vTipos.AddStrings(ARegra.Lista('tipos'));
    for i := 0 to vTipos.Count - 1 do
      vTipos[i] := LowerCase(vTipos[i]);
    vDeclarou := False;
    vEmImpl := False;
    TrocarStringDosAvisos(AArq, vAn);
    GRotinasHandler.Clear;
    for i := 0 to vAn.Toks.Count - 1 do
      if vAn.EhPal(i, 'procedure') and not JaDesativado(AArq, vAn.Toks[i].Inicio) then
      begin
        j := vAn.Toks.Proximo(i);
        while vAn.EhId(j) and vAn.EhSimb(vAn.Toks.Proximo(j), '.') do
          j := vAn.Toks.Proximo(vAn.Toks.Proximo(j));
        vFecha := vAn.Toks.Proximo(j);
        if vAn.EhId(j) and vAn.EhSimb(vFecha, '(') and
           LerAssinaturaHandler(vAn, vFecha, vAn.Fecha(vFecha), vTipos, vInfo) then
          GRotinasHandler.Add(LowerCase(vAn.N(j)));
      end;
    i := 0;
    while i < vAn.Toks.Count do
    begin
      if vAn.EhPal(i, 'procedure') and not JaDesativado(AArq, vAn.Toks[i].Inicio) then
      begin
        j := vAn.Toks.Proximo(i);
        while (j >= 0) and (j < vAn.Toks.Count) and
              (vAn.EhId(j) or vAn.EhSimb(j, '.')) do
          j := vAn.Toks.Proximo(j);
        if (j >= 0) and (j < vAn.Toks.Count) and vAn.EhSimb(j, '(') then
        begin
          vFecha := vAn.Fecha(j);
          vInfo.ParamsNome := '';
          vInfo.ResultNome := '';
          vInfo.ResultTipo := '';
          vInfo.ContentTypeNome := '';
          vInfo.StatusCodeNome := '';
          vInfo.RequestTypeNome := '';
          vInfo.OutrosNomes.Clear;
          vInfo.Login := (vFecha < vAn.Toks.Count) and LerAssinaturaLogin(vAn, j, vFecha, vTipos, vInfo);
          vInfo.Misto := False;
          vInfo.Porta := not vInfo.Login and (vFecha < vAn.Toks.Count) and LerAssinaturaPorta(vAn, j, vFecha, vTipos, vInfo);
          if not vInfo.Porta then
            vInfo.OutrosNomes.Clear;
          if vInfo.Login or vInfo.Porta or ((vFecha < vAn.Toks.Count) and LerAssinaturaHandler(vAn, j, vFecha, vTipos, vInfo)) then
          begin
            vAssina := '(ARequest: TRALRequest; AResponse: TRALResponse)';
            if vInfo.Porta then
              vAssina := AssinaturaDaPorta(vInfo);
            if vInfo.Login then
            begin
              vAssina := AssinaturaDoLogin(vAn, j, vFecha, vInfo);
              // the type of the options, also when no property of the form names the event
              if vInfo.OpcoesNome <> '' then
              begin
                UsesUmaVez(AArq.Texto, 'RALMigRDWAuth', suInterface);
                GerarUnitDeApoio(AContexto, 'RALMigRDWAuth', AArq);
              end;
            end;
            vFimRot := vAn.FimDaRotina(i);
            // a body with something RAL has no equivalent for: a dry run
            // tells before anything is written
            vProblemas := 0;
            if vFimRot >= 0 then
            begin
              // params and the text of the result in the same answer
              vRespParam := False;
              vRespTexto := False;
              k := vFecha;
              while (k >= 0) and (k < vFimRot) and not vInfo.Porta and not vInfo.Login do
              begin
                if vAn.EhId(k) and not vAn.EhSimb(vAn.Toks.Anterior(k), '.') then
                begin
                  if SameText(vAn.N(k), vInfo.ParamsNome) and EscreveParametro(vAn, k) then
                    vRespParam := True
                  else if (vInfo.ResultNome <> '') and SameText(vAn.N(k), vInfo.ResultNome) then
                    vRespTexto := True;
                end;
                k := vAn.Toks.Proximo(k);
              end;
              vInfo.Misto := vRespParam and vRespTexto;
              GHandlerSeco := True;
              GHandlerProblemas := 0;
              try
                CorpoDoHandler(ARegra, AContexto, vAn, AArq, vFecha, vFimRot, vInfo);
              finally
                GHandlerSeco := False;
              end;
              vProblemas := GHandlerProblemas;
            end;
            if vProblemas > 0 then
            begin
              // the original stays, disabled; a stub with the new signature
              // takes its place so the route still compiles
              vNomeRot := vAn.Fatia(vAn.Toks.Proximo(i), vAn.Toks.Anterior(j));
              vFim := vFimRot;
              if (vAn.Toks.Proximo(vFim) >= 0) and vAn.EhSimb(vAn.Toks.Proximo(vFim), ';') then
                vFim := vAn.Toks.Proximo(vFim);
              AArq.Texto.AdicionarEdicao(vAn.Toks[i].Inicio, 0, '{$IFDEF RALMIG_RDW}' + #10);
              AArq.Texto.AdicionarEdicao(vAn.Toks[vFim].Fim, 0, #10 + '{$ENDIF}' + #10 + #10 +
                'procedure ' + vNomeRot + vAssina + ';' + #10 +
                'begin' + #10 + '  // RAL migrator: the original body is above, under RALMIG_RDW' + #10 +
                // until it is written again, the login lets nobody in
                IfThen(vInfo.Login and not vInfo.Cliente, '  ' + vInfo.AceitaNome + ' := False;' + #10, '') +
                RecusaDaPorta(vInfo) + 'end;');
              ManualHandler(ARegra, AContexto, vAn, i, i, vNomeRot);
              Inc(Result);
              vEmImpl := True;
              i := vFimRot;
            end
            else
            begin
            AArq.Texto.AdicionarEdicao(vAn.Toks[j].Inicio, vAn.Toks[vFecha].Fim - vAn.Toks[j].Inicio,
              vAssina);
            AddFeito(AContexto, ARegra, vAn, i,
              PreencherMarcas(rsCodRenomeado, ['de', 'assinatura do handler',
                'para', vAssina]));
            Inc(Result);
            if vFimRot >= 0 then
            begin
              vEmImpl := True;
              CorpoDoHandler(ARegra, AContexto, vAn, AArq, vFecha, vFimRot, vInfo);
              i := vFimRot;
            end
            else
              vDeclarou := True;
            end;
          end;
        end;
      end;
      i := vAn.Toks.Proximo(i);
      if i < 0 then
        Break;
    end;
    if Result > 0 then
    begin
      if vDeclarou or not vEmImpl then
      begin
        UsesUmaVez(AArq.Texto, 'RALRequest', suInterface);
        UsesUmaVez(AArq.Texto, 'RALResponse', suInterface);
        UsesUmaVez(AArq.Texto, 'RALTypes', suInterface);
      end
      else
      begin
        UsesUmaVez(AArq.Texto, 'RALRequest', suImplementation);
        UsesUmaVez(AArq.Texto, 'RALResponse', suImplementation);
        UsesUmaVez(AArq.Texto, 'RALTypes', suImplementation);
      end;
      GarantirSysUtils(AArq.Texto);
    end;
  finally
    vInfo.OutrosNomes.Free;
    vInfo.SemValor.Free;
    vAn.Free;
    vTipos.Free;
  end;
end;

function TAcaoHandlerReescrever.Aplicar(ARegra: TRegraMigracao;
  AContexto: TContextoMigracao): boolean;
var
  vArqs: TList;
  vInt: integer;
  vArq: TArquivoMigrado;
begin
  Result := True;
  vArqs := TList.Create;
  try
    AContexto.Conjunto.Listar(TiposDaRegra(ARegra), vArqs);
    for vInt := 0 to vArqs.Count - 1 do
    begin
      vArq := TArquivoMigrado(vArqs[vInt]);
      if not (vArq.Tipo in CTiposCodigo) then
        Continue;
      try
        ReescreverHandlers(ARegra, AContexto, vArq);
      except
        on E: Exception do
        begin
          AContexto.Resultado.Erros.Add(ARegra.Id + ': ' + vArq.Relativo + ': ' + E.Message);
          Result := False;
        end;
      end;
    end;
  finally
    vArqs.Free;
  end;
end;

function TAcaoPadraoAvisar.Aplicar(ARegra: TRegraMigracao; AContexto: TContextoMigracao): boolean;
var
  vArqs: TList;
  vInt: integer;
  vTipo: string;
  vAn: TAnalise;
  vArq: TArquivoMigrado;
  vMarcas: TMarcas;
  vRotulo: string;
begin
  Result := True;
  vTipo := ARegra.PadraoTipo;
  if vTipo = 'somente-relatorio' then
  begin
    // nao procura nada no projeto: e "comportamento que mudou" (M7), nao item
    // manual, senao toda migracao terminaria com "sobrou item manual"
    vMarcas := Marcas(['arquivo', AContexto.Conjunto.Pasta, 'linha', '0']);
    vRotulo := '';
    if AContexto.Passo <> nil then
      vRotulo := AContexto.Passo.Rotulo;
    AContexto.Resultado.AdicionarComportamento(ARegra.Id, vRotulo,
      TextoOuPadrao(TextoRegra(ARegra, 'descricao', AContexto, vMarcas), rsCodSomenteRelatorio),
      TextoRegra(ARegra, 'manual', AContexto, vMarcas), ARegra.Wiki, ARegra.Topico);
    Exit;
  end;
  vArqs := TList.Create;
  try
    AContexto.Conjunto.Listar(TiposDaRegra(ARegra), vArqs);
    for vInt := 0 to vArqs.Count - 1 do
    begin
      vArq := TArquivoMigrado(vArqs[vInt]);
      try
        if vArq.Tipo = taForm then
        begin
          if vTipo = 'atribuicao-propriedade' then
            PadraoAtribuicaoFormulario(ARegra, AContexto, vArq)
          else if vTipo = 'ausencia-atribuicao' then
            AusenciaEmFormulario(ARegra, AContexto, vArq);
          Continue;
        end;
        if not (vArq.Tipo in CTiposCodigo) then
          Continue;
        vAn := NovaAnalise(vArq, AContexto);
        try
          if vTipo = 'identificador' then
            PadraoIdentificador(ARegra, AContexto, vAn)
          else if vTipo = 'chamada-metodo' then
            PadraoChamada(ARegra, AContexto, vAn)
          else if vTipo = 'atribuicao-propriedade' then
            PadraoAtribuicao(ARegra, AContexto, vAn)
          else if vTipo = 'conversao-tipo' then
            PadraoConversao(ARegra, AContexto, vAn)
          else if vTipo = 'ausencia-atribuicao' then
            PadraoAusencia(ARegra, AContexto, vAn)
          else if vTipo = 'sobrescrita-metodo' then
            PadraoSobrescrita(ARegra, AContexto, vAn);
        finally
          vAn.Free;
        end;
      except
        on E: Exception do
        begin
          AContexto.Resultado.Erros.Add(ARegra.Id + ': ' + vArq.Relativo + ': ' + E.Message);
          Result := False;
        end;
      end;
    end;
  finally
    vArqs.Free;
  end;
end;

{ propriedade-renomear (code) }

function RenomearPropriedadeNoCodigo(ARegra: TRegraMigracao;
  AContexto: TContextoMigracao): integer;
var
  vClasses: TStringList;
  vFiles: TList;
  vInt, i: integer;
  vAn: TAnalise;
  vProp, vNovo: string;
  vVer: integer;
  vMarcas: TMarcas;
begin
  Result := 0;
  vProp := ARegra.Param('propriedade');
  vNovo := ARegra.Param('para');
  vClasses := TStringList.Create;
  vFiles := TList.Create;
  try
    vClasses.Add(ARegra.Param('classe'));
    ArquivosDeCodigo(ARegra, AContexto, vFiles);
    for vInt := 0 to vFiles.Count - 1 do
    begin
      vAn := NovaAnalise(TArquivoMigrado(vFiles[vInt]), AContexto);
      try
        for i := 0 to vAn.Toks.Count - 1 do
        begin
          if not (vAn.IdIs(i, vProp) and vAn.EhSimb(vAn.Toks.Anterior(i), '.')) then
            Continue;
          vVer := vAn.Veredito(i, vClasses);
          if vVer = vSim then
          begin
            vAn.Texto.AdicionarEdicao(vAn.Toks[i].Inicio, vAn.Toks[i].Tamanho, vNovo);
            AddFeito(AContexto, ARegra, vAn, i,
              PreencherMarcas(rsCodMovido, ['de', vProp, 'para', vNovo]));
            Inc(Result);
          end
          else if vVer = vDesconhecido then
          begin
            vMarcas := Marcas(['de', vProp, 'para', vNovo, 'variavel', Receptor(vAn, i),
              'classe', ARegra.Param('classe'), 'nome', vProp]);
            AddManual(AContexto, ARegra, vAn, i, vMarcas, '', rsCodFazerRenomear);
            Inc(Result);
          end;
        end;
      finally
        vAn.Free;
      end;
    end;
  finally
    vClasses.Free;
    vFiles.Free;
  end;
end;

{ propriedade-para-componente (code) }

type
  /// One use of `<server>.<path>` in the code
  TOcorrencia = class
  public
    Membro: integer;
    Ini: integer;
    Fim: integer;
    Caminho: string;
    Listado: string;
    Atribuicao: boolean;
    FimComando: integer;
    Rhs: string;
    Servidor: string;
    Verdito: integer;
  end;

function CaminhoSemE(AAn: TAnalise; AMembro: integer; out AFim: integer): string;
var
  p: integer;
begin
  Result := AAn.N(AMembro);
  AFim := AMembro;
  p := AAn.Toks.Proximo(AMembro);
  while AAn.EhSimb(p, '.') and AAn.EhId(AAn.Toks.Proximo(p)) do
  begin
    AFim := AAn.Toks.Proximo(p);
    Result := Result + '.' + AAn.N(AFim);
    p := AAn.Toks.Proximo(AFim);
  end;
end;

function ProprioOuPrefixo(const ACaminho, AListado: string): boolean;
begin
  Result := SameText(ACaminho, AListado) or
    (Pos(LowerCase(ACaminho) + '.', LowerCase(AListado)) = 1);
end;

/// The listed path that covers the written path: the longest listed path that
/// is a prefix of it (exact or with more segments), or one that it is a prefix
/// of. AMapeado receives the destination path ('' when it has none).
function AcharListado(const ACaminho: string; ALista: TStrings; AMapa: TStringList;
  out AMapeado: string; out ACobertos: integer): string;
var
  vInt, vSegs: integer;
  vL, vSufixo: string;
begin
  Result := '';
  AMapeado := '';
  ACobertos := 0;
  for vInt := 0 to ALista.Count - 1 do
  begin
    vL := ALista[vInt];
    if (Pos(LowerCase(vL) + '.', LowerCase(ACaminho) + '.') = 1) then
    begin
      vSegs := Length(vL);
      if vSegs > Length(Result) then
        Result := vL;
    end;
  end;
  if Result <> '' then
  begin
    AMapeado := AMapa.Values[Result];
    ACobertos := Length(Result);
    Exit;
  end;
  for vInt := 0 to ALista.Count - 1 do
  begin
    vL := ALista[vInt];
    if Pos(LowerCase(ACaminho) + '.', LowerCase(vL)) = 1 then
    begin
      vSufixo := Copy(vL, Length(ACaminho) + 1, MaxInt);
      AMapeado := AMapa.Values[vL];
      if (AMapeado <> '') and (Length(AMapeado) > Length(vSufixo)) and
        SameText(Copy(AMapeado, Length(AMapeado) - Length(vSufixo) + 1, MaxInt), vSufixo) then
      begin
        Result := vL;
        AMapeado := Copy(AMapeado, 1, Length(AMapeado) - Length(vSufixo));
        ACobertos := Length(ACaminho);
        Exit;
      end;
    end;
  end;
end;

function RhsVazio(const AValor: string): boolean;
begin
  Result := (AValor = '') or (AValor = '''''') or (AValor = '[]') or (AValor = 'nil');
end;

function TemPalavra(const AValor, APalavra: string): boolean;
var
  vTok: TListaTokens;
  i: integer;
begin
  Result := False;
  vTok := TokenizarPascal(AValor);
  try
    for i := 0 to vTok.Count - 1 do
      if vTok.EhNomeIgual(i, APalavra) then
        Exit(True);
  finally
    vTok.Free;
  end;
end;

function AvaliarCond(ACond: TCondicaoRegra; AAmb: TStringList): boolean;
var
  vInt, vInd: integer;
  vRhs: string;
begin
  if ACond = nil then
    Exit(True);
  vInd := AAmb.IndexOfName(LowerCase(ACond.Propriedade));
  if vInd >= 0 then
    vRhs := Trim(AAmb.ValueFromIndex[vInd])
  else
    vRhs := '';
  case ACond.Tipo of
    tcTemPropriedade: Result := vInd >= 0;
    tcValorIgual: Result := (vInd >= 0) and SameText(vRhs, ACond.Valor);
    tcValorDiferente: Result := (vInd >= 0) and not SameText(vRhs, ACond.Valor);
    tcValorNaoVazio: Result := (vInd >= 0) and not RhsVazio(vRhs);
    tcSetContem: Result := (vInd >= 0) and TemPalavra(vRhs, ACond.Opcao);
    tcAlguma:
      begin
        Result := False;
        for vInt := 0 to ACond.FilhoCount - 1 do
          if AvaliarCond(ACond.Filhos[vInt], AAmb) then
            Result := True;
      end;
    tcTodas:
      begin
        Result := True;
        for vInt := 0 to ACond.FilhoCount - 1 do
          if not AvaliarCond(ACond.Filhos[vInt], AAmb) then
            Result := False;
      end;
  else
    Result := True;
  end;
  if ACond.Negar then
    Result := not Result;
end;

procedure PropsDaCondicao(ACond: TCondicaoRegra; ALista: TStrings);
var
  vInt: integer;
begin
  if ACond = nil then
    Exit;
  if ACond.Propriedade <> '' then
    ALista.Add(ACond.Propriedade);
  for vInt := 0 to ACond.FilhoCount - 1 do
    PropsDaCondicao(ACond.Filhos[vInt], ALista);
end;

/// True when a rule after ARegra in the step of the same action mentions the
/// property in its condition (so this one is not the last to need it)
function OutraRegraUsa(AContexto: TContextoMigracao; ARegra: TRegraMigracao;
  const APropriedade: string): boolean;
var
  vInt: integer;
  vAchou: boolean;
  vProps: TStringList;
begin
  Result := False;
  if AContexto.Passo = nil then
    Exit;
  vAchou := False;
  vProps := TStringList.Create;
  try
    for vInt := 0 to AContexto.Passo.RegraCount - 1 do
    begin
      if AContexto.Passo.Regras[vInt] = ARegra then
      begin
        vAchou := True;
        Continue;
      end;
      if vAchou and (AContexto.Passo.Regras[vInt].Acao = ARegra.Acao) then
      begin
        vProps.Clear;
        PropsDaCondicao(AContexto.Passo.Regras[vInt].CriarQuando, vProps);
        if NaLista(APropriedade, vProps) then
          Exit(True);
      end;
    end;
  finally
    vProps.Free;
  end;
end;

function NomeBaseDoPlugin(const AComponente: string): string;
begin
  Result := AComponente;
  if SameText(Copy(Result, 1, 4), 'TRAL') then
    Delete(Result, 1, 4);
  if SameText(Copy(Result, Length(Result) - 5, 6), 'Plugin') then
    Delete(Result, Length(Result) - 5, 6);
  if Result = '' then
    Result := 'Plugin';
end;

function NovoNomeDePlugin(AAn: TAnalise; const AServidor, AComponente: string): string;
var
  vPrefixo, vBase: string;
  vNum: integer;
begin
  vPrefixo := '';
  if (Length(AServidor) > 1) and (AServidor[1] in ['F', 'f']) and (AServidor[2] in ['A'..'Z']) then
    vPrefixo := 'F';
  vBase := vPrefixo + NomeBaseDoPlugin(AComponente);
  Result := vBase;
  vNum := 1;
  while AAn.IdentUsado(Result) do
  begin
    Inc(vNum);
    Result := vBase + IntToStr(vNum);
  end;
  AAn.NomesNovos.Add(Result);
end;

type
  TGrupoServidor = class
  public
    Chave: string;
    Ocs: TObjectList;
    constructor Create;
    destructor Destroy; override;
  end;

constructor TGrupoServidor.Create;
begin
  inherited Create;
  Ocs := TObjectList.Create(True);
end;

destructor TGrupoServidor.Destroy;
begin
  Ocs.Free;
  inherited Destroy;
end;

type
  /// Everything one run of PluginEmCodigo over one file needs
  TPlugin = class
  public
    Regra: TRegraMigracao;
    Ctx: TContextoMigracao;
    An: TAnalise;
    Listadas: TStringList;
    Descartar: TStringList;
    Mapa: TStringList;
    Gatilhos: TStringList;
    Classes: TStringList;
    Componente: string;
    UnitNome: string;
    Ligacao: string;
    Total: integer;
    constructor Create(ARegra: TRegraMigracao; AContexto: TContextoMigracao; AAn: TAnalise);
    destructor Destroy; override;
    procedure Executar;
  private
    FCriacaoComplexa: boolean;
    /// pairs (first token, `;` token) of the case arms whose removal waits for
    /// the end of the run, to drop a case that ends up with nothing in it
    FBracos: TList;
    function RemoverReal(AOc: TOcorrencia): boolean;
    function EhBraco(AOc: TOcorrencia): boolean;
    function RemoverBracoComRotulo(AIni, AFim: integer): boolean;
    function CaseDoBraco(AIni: integer): integer;
    function FimDoCase(AOf: integer): integer;
    function CaseVazio(ACase: integer; out AOf, AEnd: integer): boolean;
    function ArmaRemovida(i: integer): boolean;
    procedure ResolverBracos;
    function PularLigacao(var AUlt: integer): boolean;
    function AlvoDeCriacao(ACreate: integer): integer;
    procedure ManualUm(AOc: TOcorrencia);
    procedure ColetarOcorrencias(AGrupos: TObjectList);
    function ImplicitoDoServidor(i: integer; ATodas: TStrings): TOcorrencia;
    function GrupoDe(AGrupos: TObjectList; const AChave: string): TGrupoServidor;
    procedure TratarGrupo(AGrupo: TGrupoServidor);
    procedure Ambiente(AGrupo: TGrupoServidor; AAmb: TStringList);
    function PluginExistente(const AServidor: string): string;
    procedure Reescrever(AGrupo: TGrupoServidor; const APlugin: string; ACriado: boolean);
    function RemoverComando(AOc: TOcorrencia): boolean;
    procedure ManualDoGrupo(AGrupo: TGrupoServidor; const APlugin: string; ACriar: boolean);
    function TrechoDoGrupo(AGrupo: TGrupoServidor; const APlugin: string): string;
    function CriacoesDe(const AServidor: string; ALista: TList): boolean;
    function Preparar(AGrupo: TGrupoServidor; const AServidor: string; out ADecl: TDecl;
      ACriacoes: TList): boolean;
    procedure DeclararCampo(ADecl: TDecl; const APlugin: string);
    procedure InserirCriacao(ACriacao: integer; const APlugin, AServidor: string);
    function DonoSecao(ADecl: TDecl): TSecaoUses;
    procedure AddFeitoPlugin(AOc: TOcorrencia; const AMsg: string);
  end;

constructor TPlugin.Create(ARegra: TRegraMigracao; AContexto: TContextoMigracao; AAn: TAnalise);
begin
  inherited Create;
  Regra := ARegra;
  Ctx := AContexto;
  An := AAn;
  Listadas := ListaDeRegra(ARegra, 'propriedades');
  Descartar := ListaDeRegra(ARegra, 'descartar');
  Mapa := TStringList.Create;
  Mapa.Assign(ARegra.Mapa('mapeamento'));
  Gatilhos := TStringList.Create;
  PropsDaCondicao(ARegra.CriarQuando, Gatilhos);
  Classes := TStringList.Create;
  Classes.Delimiter := ';';
  Classes.StrictDelimiter := True;
  Classes.DelimitedText := ARegra.Param('classe-dona');
  Componente := ARegra.Param('componente');
  UnitNome := ARegra.Param('unit');
  Ligacao := ARegra.Param('ligacao', 'Server');
  FBracos := TList.Create;
end;

destructor TPlugin.Destroy;
begin
  FBracos.Free;
  Listadas.Free;
  Descartar.Free;
  Mapa.Free;
  Gatilhos.Free;
  Classes.Free;
  inherited Destroy;
end;

function TPlugin.GrupoDe(AGrupos: TObjectList; const AChave: string): TGrupoServidor;
var
  vInt: integer;
begin
  for vInt := 0 to AGrupos.Count - 1 do
    if SameText(TGrupoServidor(AGrupos[vInt]).Chave, AChave) then
      Exit(TGrupoServidor(AGrupos[vInt]));
  Result := TGrupoServidor.Create;
  Result.Chave := AChave;
  AGrupos.Add(Result);
end;

procedure TPlugin.ColetarOcorrencias(AGrupos: TObjectList);
var
  i, vFim, vIni, vCob, vRhs, vNum: integer;
  vCam, vMap, vLis, vChave: string;
  vOc: TOcorrencia;
  vTodas: TStringList;
begin
  vTodas := TStringList.Create;
  try
    vTodas.AddStrings(Listadas);
    for i := 0 to Gatilhos.Count - 1 do
      if vTodas.IndexOf(Gatilhos[i]) < 0 then
        vTodas.Add(Gatilhos[i]);
    for i := 0 to An.Toks.Count - 1 do
    begin
      if An.EhId(i) and not An.EhSimb(An.Toks.Anterior(i), '.') then
      begin
        vOc := ImplicitoDoServidor(i, vTodas);
        if vOc <> nil then
          GrupoDe(AGrupos, 'self').Ocs.Add(vOc);
        Continue;
      end;
      if not (An.EhId(i) and An.EhSimb(An.Toks.Anterior(i), '.')) then
        Continue;
      vCam := CaminhoSemE(An, i, vFim);
      vLis := AcharListado(vCam, vTodas, Mapa, vMap, vCob);
      // o objeto inteiro (AServer.CriptoOptions passado como argumento) tambem nao existe mais
      if (vLis = '') and not An.EhSimb(An.Toks.Proximo(vFim), '(') then
        for vNum := 0 to vTodas.Count - 1 do
          if Pos(LowerCase(vCam) + '.', LowerCase(vTodas[vNum])) = 1 then
          begin
            vLis := vTodas[vNum];
            Break;
          end;
      if vLis = '' then
        Continue;
      vIni := An.InicioDesignador(i);
      if vIni < 0 then
        Continue;
      vOc := TOcorrencia.Create;
      vOc.Membro := i;
      vOc.Ini := vIni;
      vOc.Fim := vFim;
      vOc.Caminho := vCam;
      vOc.Listado := vLis;
      vOc.Servidor := StringReplace(An.Fatia(vIni, An.Toks.Anterior(An.Toks.Anterior(i))),
        ' ', '', [rfReplaceAll]);
      if (Length(vOc.Servidor) > 5) and SameText(Copy(vOc.Servidor, 1, 5), 'Self.') then
        Delete(vOc.Servidor, 1, 5);
      vOc.Verdito := An.Veredito(i, Classes);
      vRhs := An.Toks.Proximo(vFim);
      vOc.Atribuicao := An.EhSimb(vRhs, ':=');
      vOc.FimComando := vFim;
      if vOc.Atribuicao then
      begin
        vOc.FimComando := An.FimDoComando(An.Toks.Proximo(vRhs));
        vOc.Rhs := An.Fatia(An.Toks.Proximo(vRhs), vOc.FimComando);
      end;
      if vOc.Verdito = vNao then
      begin
        vOc.Free;
        Continue;
      end;
      vChave := LowerCase(vOc.Servidor);
      GrupoDe(AGrupos, vChave).Ocs.Add(vOc);
    end;
  finally
    vTodas.Free;
  end;
end;

/// A property of the rule written without receiver (implicit Self) in a method
/// of a class that descends from the server class of the rule, as in
/// `RALRESTDWApplyCripto(FCriptOptions, CriptoOptions)` inside a pooler that
/// inherits TRALIndyServer. There is no variable to create the plugin next to,
/// so it is only ever a manual item (Preparar fails for Self); nil when the
/// token is not that.
function TPlugin.ImplicitoDoServidor(i: integer; ATodas: TStrings): TOcorrencia;
var
  vFim, vCob, vRhs, vInt: integer;
  vCam, vMap, vLis, vDono: string;
begin
  Result := nil;
  if An.EhSimb(An.Toks.Proximo(i), ':') or An.EhSimb(An.Toks.Proximo(i), '(') then
    Exit;
  vCam := CaminhoSemE(An, i, vFim);
  vLis := AcharListado(vCam, ATodas, Mapa, vMap, vCob);
  // o objeto inteiro (CriptoOptions passado como argumento) tambem nao existe mais
  if vLis = '' then
    for vInt := 0 to ATodas.Count - 1 do
      if Pos(LowerCase(vCam) + '.', LowerCase(ATodas[vInt])) = 1 then
      begin
        vLis := ATodas[vInt];
        Break;
      end;
  if vLis = '' then
    Exit;
  vDono := An.DonoDaRotina(i);
  if (vDono = '') or not An.TipoCasa(vDono, Classes) then
    Exit;
  // a local, parameter or field of the class with the same name hides the property
  if An.BuscarDecl(An.N(i), i) <> nil then
    Exit;
  Result := TOcorrencia.Create;
  Result.Membro := i;
  Result.Ini := i;
  Result.Fim := vFim;
  Result.Caminho := vCam;
  Result.Listado := vLis;
  Result.Servidor := 'Self';
  Result.Verdito := vSim;
  vRhs := An.Toks.Proximo(vFim);
  Result.Atribuicao := An.EhSimb(vRhs, ':=');
  Result.FimComando := vFim;
  if Result.Atribuicao then
  begin
    Result.FimComando := An.FimDoComando(An.Toks.Proximo(vRhs));
    Result.Rhs := An.Fatia(An.Toks.Proximo(vRhs), Result.FimComando);
  end;
end;

procedure TPlugin.Ambiente(AGrupo: TGrupoServidor; AAmb: TStringList);
var
  vInt: integer;
  vOc: TOcorrencia;
begin
  for vInt := 0 to AGrupo.Ocs.Count - 1 do
  begin
    vOc := TOcorrencia(AGrupo.Ocs[vInt]);
    if vOc.Atribuicao then
      AAmb.Values[LowerCase(vOc.Caminho)] := vOc.Rhs;
  end;
end;

function TPlugin.PluginExistente(const AServidor: string): string;
var
  i: integer;
  vNome: string;
  vIni: integer;
begin
  Result := '';
  for i := 0 to An.Toks.Count - 1 do
  begin
    if not (An.IdIs(i, Ligacao) and An.EhSimb(An.Toks.Anterior(i), '.') and
      An.EhSimb(An.Toks.Proximo(i), ':=')) then
      Continue;
    vIni := An.InicioDesignador(i);
    if vIni < 0 then
      Continue;
    vNome := StringReplace(An.Fatia(vIni, An.Toks.Anterior(An.Toks.Anterior(i))), ' ', '', [rfReplaceAll]);
    if SameText(An.TipoDesignador(vIni, An.Toks.Anterior(An.Toks.Anterior(i))), Componente) and
      SameText(StringReplace(An.Fatia(An.Toks.Proximo(An.Toks.Proximo(i)),
        An.FimDoComando(An.Toks.Proximo(An.Toks.Proximo(i)))), ' ', '', [rfReplaceAll]), AServidor) then
      Exit(vNome);
  end;
end;

/// Start of the target of `<target> := TClass.Create`, ACreate being the
/// Create token; -1 when the statement is not that
function TPlugin.AlvoDeCriacao(ACreate: integer): integer;
var
  vCls, vNomeCls, vAtrib: integer;
begin
  Result := -1;
  vNomeCls := An.Toks.Anterior(An.Toks.Anterior(ACreate));
  if not An.EhId(vNomeCls) then
    Exit;
  if not An.TipoCasa(An.N(vNomeCls), Classes) then
    Exit;
  vCls := An.Toks.Anterior(vNomeCls);
  if not An.EhSimb(vCls, ':=') then
    Exit;
  vAtrib := An.Toks.Anterior(vCls);
  if not An.EhId(vAtrib) then
    Exit;
  Result := vAtrib;
  while An.EhSimb(An.Toks.Anterior(Result), '.') and
    An.EhId(An.Toks.Anterior(An.Toks.Anterior(Result))) do
    Result := An.Toks.Anterior(An.Toks.Anterior(Result));
end;

function TPlugin.CriacoesDe(const AServidor: string; ALista: TList): boolean;
var
  i, vIni, vAtrib: integer;
  vVar: string;
begin
  for i := 0 to An.Toks.Count - 1 do
  begin
    if not (An.IdIs(i, 'Create') and An.EhSimb(An.Toks.Anterior(i), '.')) then
      Continue;
    vIni := AlvoDeCriacao(i);
    if vIni < 0 then
      Continue;
    vAtrib := An.Toks.Anterior(An.Toks.Anterior(An.Toks.Anterior(An.Toks.Anterior(i))));
    vVar := StringReplace(An.Fatia(vIni, vAtrib), ' ', '', [rfReplaceAll]);
    if (Length(vVar) > 5) and SameText(Copy(vVar, 1, 5), 'Self.') then
      Delete(vVar, 1, 5);
    if not SameText(vVar, AServidor) then
      Continue;
    if not An.ComandoSimples(vIni) then
      FCriacaoComplexa := True;
    ALista.Add(PtrDe(i));
  end;
  Result := ALista.Count > 0;
end;

function TPlugin.DonoSecao(ADecl: TDecl): TSecaoUses;
begin
  if not An.EhUnit then
  begin
    if An.Arq.Tipo = taPas then
      Exit(suInterface);
    Exit(suPrograma);
  end;
  if (An.ImplTok >= 0) and (ADecl.Tok > An.ImplTok) then
    Result := suImplementation
  else
    Result := suInterface;
end;

procedure TPlugin.DeclararCampo(ADecl: TDecl; const APlugin: string);
var
  vFim, vLinha, vProx, vTipo: integer;
  vIndent, vTexto: string;
begin
  vFim := An.ProxPV(ADecl.Tok);
  if vFim >= An.Toks.Count then
    Exit;
  // after the plugin fields already declared right below the server
  while True do
  begin
    vProx := An.Toks.Proximo(vFim);
    vTipo := An.Toks.Proximo(An.Toks.Proximo(vProx));
    if not (An.EhId(vProx) and An.EhSimb(An.Toks.Proximo(vProx), ':') and An.EhId(vTipo)) then
      Break;
    if not SameText(Copy(An.N(vTipo), Length(An.N(vTipo)) - 5, 6), 'Plugin') then
      Break;
    vFim := An.ProxPV(vProx);
  end;
  vLinha := An.Linha(vFim);
  vIndent := An.Texto.Indentacao(An.Linha(ADecl.Tok));
  vTexto := vIndent + APlugin + ': ' + Componente + ';';
  if not An.IniciaLinha(ADecl.Tok) and An.EhPal(An.Toks.Anterior(ADecl.Tok), 'var') then
    vTexto := vIndent + 'var ' + APlugin + ': ' + Componente + ';';
  An.Texto.InserirAntesDaLinha(vLinha + 1, vTexto);
end;

/// When the two statements after AUlt are `P := T<x>Plugin.Create(..);` and
/// `P.<Ligacao> := ..;`, moves AUlt to the end of the second one
function TPlugin.PularLigacao(var AUlt: integer): boolean;
var
  s, c, e, t: integer;
  vCls: string;
begin
  Result := False;
  s := An.Toks.Proximo(AUlt);
  if not (An.EhId(s) and An.EhSimb(An.Toks.Proximo(s), ':=')) then
    Exit;
  c := An.Toks.Proximo(An.Toks.Proximo(s));
  if not (An.EhId(c) and An.EhSimb(An.Toks.Proximo(c), '.') and
    An.IdIs(An.Toks.Proximo(An.Toks.Proximo(c)), 'Create')) then
    Exit;
  vCls := An.N(c);
  if not SameText(Copy(vCls, Length(vCls) - 5, 6), 'Plugin') then
    Exit;
  e := An.ProxPV(c);
  t := An.Toks.Proximo(e);
  if not (An.IdIs(t, An.N(s)) and An.EhSimb(An.Toks.Proximo(t), '.') and
    An.IdIs(An.Toks.Proximo(An.Toks.Proximo(t)), Ligacao)) then
    Exit;
  AUlt := An.ProxPV(t);
  Result := True;
end;

procedure TPlugin.InserirCriacao(ACriacao: integer; const APlugin, AServidor: string);
var
  vFimCmd, vLinha, vAbre, vFecha, vIniStmt, vUlt: integer;
  vOwner, vIndent: string;
begin
  vIniStmt := AlvoDeCriacao(ACriacao);
  vFimCmd := An.FimDoComando(ACriacao);
  vUlt := vFimCmd;
  if An.EhSimb(An.Toks.Proximo(vFimCmd), ';') then
    vUlt := An.Toks.Proximo(vFimCmd);
  // after the plugin links already written below the creation
  while PularLigacao(vUlt) do
    ;
  vLinha := An.Linha(vUlt);
  vOwner := 'nil';
  vAbre := An.Toks.Proximo(ACriacao);
  if An.EhSimb(vAbre, '(') then
  begin
    vFecha := An.Fecha(vAbre);
    if An.Toks.Proximo(vAbre) = An.Toks.Anterior(vFecha) then
      vOwner := An.Fatia(An.Toks.Proximo(vAbre), An.Toks.Anterior(vFecha));
  end;
  vIndent := An.Texto.Indentacao(An.Linha(vIniStmt));
  An.Texto.InserirAntesDaLinha(vLinha + 1,
    vIndent + APlugin + ' := ' + Componente + '.Create(' + vOwner + ');' + #10 +
    vIndent + APlugin + '.' + Ligacao + ' := ' + AServidor + ';');
end;

/// True when the statement is the whole body of a numeric/string/enumerated labelled
/// arm (`1: X := ..;`, `tmUm: X := ..;`) or of the `else` of a case: tokens before it say so
function TPlugin.EhBraco(AOc: TOcorrencia): boolean;
var
  vPrev, vLab: integer;
begin
  vPrev := An.Toks.Anterior(AOc.Ini);
  if An.EhSimb(vPrev, ':') then
  begin
    vLab := An.Toks.Anterior(vPrev);
    if An.Toks[vLab].Tipo in [ttNumero, ttString] then
      Exit(True);
    // enumerated label: only inside a case, where `Id:` cannot be a goto label
    Exit((An.Toks[vLab].Tipo = ttIdentificador) and (CaseDoBraco(AOc.Ini) >= 0));
  end;
  Result := An.EhPal(vPrev, 'else');
end;

/// Nearest enclosing `case` of the token (-1 when the nearest block is not one)
function TPlugin.CaseDoBraco(AIni: integer): integer;
var
  j, vProf: integer;
begin
  Result := -1;
  vProf := 0;
  j := An.Toks.Anterior(AIni);
  while j >= 0 do
  begin
    if An.EhPal(j, 'end') or An.EhPal(j, 'until') then
      Inc(vProf)
    else if An.EhPal(j, 'begin') or An.EhPal(j, 'try') or An.EhPal(j, 'record') or
      An.EhPal(j, 'repeat') or An.EhPal(j, 'case') then
    begin
      if vProf = 0 then
      begin
        if An.EhPal(j, 'case') then
          Result := j;
        Exit;
      end;
      Dec(vProf);
    end;
    j := An.Toks.Anterior(j);
  end;
end;

/// The `end` that closes the case whose `of` is AOf
function TPlugin.FimDoCase(AOf: integer): integer;
var
  j, vProf: integer;
begin
  vProf := 0;
  j := An.Toks.Proximo(AOf);
  while (j >= 0) and (j < An.Toks.Count) do
  begin
    if An.EhPal(j, 'begin') or An.EhPal(j, 'try') or An.EhPal(j, 'record') or
      An.EhPal(j, 'repeat') or An.EhPal(j, 'case') then
      Inc(vProf)
    else if An.EhPal(j, 'end') or An.EhPal(j, 'until') then
    begin
      if vProf = 0 then
        Exit(j);
      Dec(vProf);
    end;
    j := An.Toks.Proximo(j);
  end;
  Result := -1;
end;

function TPlugin.ArmaRemovida(i: integer): boolean;
var
  vInt: integer;
begin
  Result := False;
  for vInt := 0 to FBracos.Count div 2 - 1 do
    if (i >= IntDe(FBracos[vInt * 2])) and (i <= IntDe(FBracos[vInt * 2 + 1])) then
      Exit(True);
end;

/// A case whose selector is a plain designator and whose arms are all removed
/// ones (or bare labels, `else` and `;`) has nothing left to do
function TPlugin.CaseVazio(ACase: integer; out AOf, AEnd: integer): boolean;
var
  j: integer;
begin
  Result := False;
  AOf := An.Toks.Proximo(ACase);
  while (AOf >= 0) and (AOf < An.Toks.Count) and not An.EhPal(AOf, 'of') do
  begin
    if not (An.EhId(AOf) or An.EhSimb(AOf, '.')) then
      Exit;
    AOf := An.Toks.Proximo(AOf);
  end;
  if (AOf < 0) or (AOf >= An.Toks.Count) then
    Exit;
  AEnd := FimDoCase(AOf);
  if AEnd < 0 then
    Exit;
  j := An.Toks.Proximo(AOf);
  while j < AEnd do
  begin
    if not (ArmaRemovida(j) or An.EhSimb(j, ':') or An.EhSimb(j, ',') or An.EhSimb(j, ';') or
      An.EhPal(j, 'else') or (An.Toks[j].Tipo in [ttNumero, ttString])) then
      Exit;
    j := An.Toks.Proximo(j);
  end;
  Result := True;
end;

/// Removes an arm (`label: stmt;`) with its labels, so no `X: ;` is left behind.
/// False when the labels are not plain (then only the statement goes)
function TPlugin.RemoverBracoComRotulo(AIni, AFim: integer): boolean;
var
  vIni, vPrev, vAnt: integer;
begin
  Result := False;
  vIni := AIni;
  vPrev := An.Toks.Anterior(vIni);
  if not An.EhSimb(vPrev, ':') then
    Exit;
  // walks back over the label list (`a, b:` and `1..3:`) up to the arm start
  vIni := An.Toks.Anterior(vPrev);
  while vIni >= 0 do
  begin
    vAnt := An.Toks.Anterior(vIni);
    if An.EhSimb(vAnt, ';') or An.EhPal(vAnt, 'of') then
      Break;
    if not (An.EhSimb(vAnt, ',') or An.EhSimb(vAnt, '..') or An.EhSimb(vAnt, '.')) then
      Exit;
    vIni := An.Toks.Anterior(vAnt);
  end;
  if vIni < 0 then
    Exit;
  if An.IniciaLinha(vIni) and An.FimDeLinhaDepois(AFim) then
    An.Texto.RemoverLinhas(An.Linha(vIni), An.Linha(AFim))
  else
    An.Texto.AdicionarEdicao(An.Toks[vIni].Inicio, An.Toks[AFim].Fim - An.Toks[vIni].Inicio, '');
  Result := True;
end;

procedure TPlugin.ResolverBracos;
var
  vInt, vCase, vOf, vEnd, vFim, vL1, vL2, vPv: integer;
  vFeitos: TList;
  vOc: TOcorrencia;
begin
  vFeitos := TList.Create;
  try
    for vInt := 0 to FBracos.Count div 2 - 1 do
    begin
      vCase := CaseDoBraco(IntDe(FBracos[vInt * 2]));
      if (vCase >= 0) and (vFeitos.IndexOf(PtrDe(vCase)) < 0) and CaseVazio(vCase, vOf, vEnd) then
      begin
        vFeitos.Add(PtrDe(vCase));
        vFim := vEnd;
        vPv := An.Toks.Proximo(vEnd);
        if An.EhSimb(vPv, ';') then
          vFim := vPv;
        if An.ComandoSimples(vCase) and An.IniciaLinha(vCase) and An.FimDeLinhaDepois(vFim) then
        begin
          vL1 := An.Linha(vCase);
          vL2 := An.Linha(vFim);
          An.Texto.RemoverLinhas(vL1, vL2);
        end
        else
          An.Texto.AdicionarEdicao(An.Toks[vCase].Inicio,
            An.Toks[vFim].Fim - An.Toks[vCase].Inicio, '');
      end;
    end;
    // arms of the cases that keep something: removed one by one
    for vInt := 0 to FBracos.Count div 2 - 1 do
    begin
      vCase := CaseDoBraco(IntDe(FBracos[vInt * 2]));
      if (vCase >= 0) and (vFeitos.IndexOf(PtrDe(vCase)) >= 0) then
        Continue;
      if (vCase >= 0) and RemoverBracoComRotulo(IntDe(FBracos[vInt * 2]), IntDe(FBracos[vInt * 2 + 1])) then
        Continue;
      vOc := TOcorrencia.Create;
      try
        vOc.Ini := IntDe(FBracos[vInt * 2]);
        vOc.FimComando := An.Toks.Anterior(IntDe(FBracos[vInt * 2 + 1]));
        vOc.Atribuicao := True;
        RemoverReal(vOc);
      finally
        vOc.Free;
      end;
    end;
  finally
    vFeitos.Free;
  end;
end;

function TPlugin.RemoverComando(AOc: TOcorrencia): boolean;
var
  vPv: integer;
begin
  vPv := An.Toks.Proximo(AOc.FimComando);
  if AOc.Atribuicao and An.EhSimb(vPv, ';') and EhBraco(AOc) then
  begin
    FBracos.Add(PtrDe(AOc.Ini));
    FBracos.Add(PtrDe(vPv));
    Exit(True);
  end;
  Result := RemoverReal(AOc);
end;

function TPlugin.RemoverReal(AOc: TOcorrencia): boolean;
var
  vPrev, vPv, vL1, vL2: integer;
begin
  Result := False;
  if not AOc.Atribuicao then
    Exit;
  vPv := An.Toks.Proximo(AOc.FimComando);
  if not An.EhSimb(vPv, ';') then
    Exit;
  if An.ComandoSimples(AOc.Ini) and An.IniciaLinha(AOc.Ini) and An.FimDeLinhaDepois(vPv) then
  begin
    vL1 := An.Linha(AOc.Ini);
    vL2 := An.Linha(vPv);
    An.Texto.RemoverLinhas(vL1, vL2);
    Exit(True);
  end;
  vPrev := An.Toks.Anterior(AOc.Ini);
  if An.EhPal(vPrev, 'then') or An.EhPal(vPrev, 'do') or An.EhPal(vPrev, 'else') or
    An.EhSimb(vPrev, ':') or An.ComandoSimples(AOc.Ini) then
  begin
    An.Texto.AdicionarEdicao(An.Toks[AOc.Ini].Inicio,
      An.Toks[AOc.FimComando].Fim - An.Toks[AOc.Ini].Inicio, '');
    Result := True;
  end;
end;

procedure TPlugin.AddFeitoPlugin(AOc: TOcorrencia; const AMsg: string);
begin
  AddFeito(Ctx, Regra, An, AOc.Membro, AMsg);
  Inc(Total);
end;

function TPlugin.TrechoDoGrupo(AGrupo: TGrupoServidor; const APlugin: string): string;
var
  vInt: integer;
  vOc: TOcorrencia;
  vMap, vDest: string;
  vCob: integer;
  vLinhas: TStringList;
begin
  vLinhas := TStringList.Create;
  try
    vLinhas.Add(APlugin + ' := ' + Componente + '.Create(nil);');
    vLinhas.Add(APlugin + '.' + Ligacao + ' := ' + TOcorrencia(AGrupo.Ocs[0]).Servidor + ';');
    for vInt := 0 to AGrupo.Ocs.Count - 1 do
    begin
      vOc := TOcorrencia(AGrupo.Ocs[vInt]);
      if not vOc.Atribuicao then
        Continue;
      if AcharListado(vOc.Caminho, Listadas, Mapa, vDest, vCob) = '' then
        Continue;
      vMap := vDest;
      if (vMap <> '') and (Pos(LowerCase(vOc.Listado), LowerCase(vOc.Caminho)) = 0) then
        vMap := vDest;
      if vMap <> '' then
        vLinhas.Add(APlugin + '.' + vMap + ' := ' + vOc.Rhs + ';');
    end;
    Result := vLinhas.Text;
    Result := Trim(StringReplace(Result, #13#10, #10, [rfReplaceAll]));
  finally
    vLinhas.Free;
  end;
end;

procedure TPlugin.ManualDoGrupo(AGrupo: TGrupoServidor; const APlugin: string; ACriar: boolean);
var
  vMarcas: TMarcas;
  vOc: TOcorrencia;
  vTrecho: string;
begin
  vOc := TOcorrencia(AGrupo.Ocs[0]);
  vTrecho := '';
  if ACriar then
    vTrecho := TrechoDoGrupo(AGrupo, APlugin);
  vMarcas := Marcas(['nome', vOc.Servidor, 'variavel', vOc.Servidor, 'valor', vOc.Rhs,
    'componente', Componente, 'unit', UnitNome]);
  if ACriar then
    AddManual(Ctx, Regra, An, vOc.Membro, vMarcas, vTrecho, rsCodFazerPlugin, True)
  else
    AddManual(Ctx, Regra, An, vOc.Membro, vMarcas, '', rsCodFazerRemover, True);
  Inc(Total);
end;

function TPlugin.Preparar(AGrupo: TGrupoServidor; const AServidor: string; out ADecl: TDecl;
  ACriacoes: TList): boolean;
var
  vOc: TOcorrencia;
begin
  Result := False;
  ADecl := nil;
  vOc := TOcorrencia(AGrupo.Ocs[0]);
  if vOc.Verdito <> vSim then
    Exit;
  if Pos('.', AServidor) > 0 then
    Exit;
  ADecl := An.BuscarDecl(AServidor, vOc.Ini);
  if (ADecl = nil) or (ADecl.Tipo = '') then
    Exit;
  FCriacaoComplexa := False;
  Result := CriacoesDe(AServidor, ACriacoes) and not FCriacaoComplexa;
end;

procedure TPlugin.Reescrever(AGrupo: TGrupoServidor; const APlugin: string; ACriado: boolean);
var
  vInt, vCob, vSegs, vFim, p, k: integer;
  vOc: TOcorrencia;
  vLis, vDest: string;
  vFeito: boolean;
begin
  for vInt := 0 to AGrupo.Ocs.Count - 1 do
  begin
    vOc := TOcorrencia(AGrupo.Ocs[vInt]);
    vLis := AcharListado(vOc.Caminho, Listadas, Mapa, vDest, vCob);
    if vLis = '' then
    begin
      // only a property of the condition (Security.Options): the last rule that
      // reads it removes the statement
      if vOc.Atribuicao and not OutraRegraUsa(Ctx, Regra, vOc.Listado) and RemoverComando(vOc) then
        AddFeitoPlugin(vOc, PreencherMarcas(rsCodRemovido, ['nome', vOc.Caminho]));
      Continue;
    end;
    if ACriado and (vDest <> '') then
    begin
      vSegs := 1;
      for k := 1 to vCob do
        if Copy(vOc.Caminho, k, 1) = '.' then
          Inc(vSegs);
      vFim := vOc.Membro;
      p := vOc.Membro;
      for k := 2 to vSegs do
      begin
        p := An.Toks.Proximo(An.Toks.Proximo(p));
        vFim := p;
      end;
      An.Texto.AdicionarEdicao(An.Toks[vOc.Ini].Inicio,
        An.Toks[vFim].Fim - An.Toks[vOc.Ini].Inicio, APlugin + '.' + vDest);
      AddFeitoPlugin(vOc, PreencherMarcas(rsCodMovido,
        ['de', vOc.Servidor + '.' + vLis, 'para', APlugin + '.' + vDest]));
    end
    else
    begin
      vFeito := RemoverComando(vOc);
      if vFeito then
        AddFeitoPlugin(vOc, PreencherMarcas(rsCodRemovido, ['nome', vOc.Servidor + '.' + vLis]))
      else
      begin
        ManualUm(vOc);
      end;
    end;
  end;
end;

procedure TPlugin.ManualUm(AOc: TOcorrencia);
var
  vMarcas: TMarcas;
begin
  vMarcas := Marcas(['nome', AOc.Servidor + '.' + AOc.Caminho, 'variavel', AOc.Servidor]);
  AddManual(Ctx, Regra, An, AOc.Membro, vMarcas, '', rsCodFazerRemover, True);
  Inc(Total);
end;

procedure TPlugin.TratarGrupo(AGrupo: TGrupoServidor);
var
  vAmb: TStringList;
  vCriacoes: TList;
  vDecl: TDecl;
  vServ, vPlugin: string;
  vInt: integer;
  vOc: TOcorrencia;
  vTemAtrib, vCriar, vOk, vDest: boolean;
  vTmp: string;
begin
  vServ := TOcorrencia(AGrupo.Ocs[0]).Servidor;
  vAmb := TStringList.Create;
  vCriacoes := TList.Create;
  try
    Ambiente(AGrupo, vAmb);
    vTemAtrib := False;
    vDest := False;
    for vInt := 0 to AGrupo.Ocs.Count - 1 do
    begin
      vOc := TOcorrencia(AGrupo.Ocs[vInt]);
      if vOc.Atribuicao then
        vTemAtrib := True;
      if NaLista(vOc.Listado, Listadas) then
        vDest := True;
    end;
    if (TOcorrencia(AGrupo.Ocs[0]).Verdito <> vSim) and not vDest then
      Exit;
    vCriar := vTemAtrib and AvaliarCond(Regra.CriarQuando, vAmb);
    vOk := Preparar(AGrupo, vServ, vDecl, vCriacoes);
    vPlugin := '';
    if vCriar and vOk then
    begin
      vPlugin := PluginExistente(vServ);
      if vPlugin = '' then
      begin
        vPlugin := NovoNomeDePlugin(An, vServ, Componente);
        DeclararCampo(vDecl, vPlugin);
        for vInt := 0 to vCriacoes.Count - 1 do
          InserirCriacao(IntDe(vCriacoes[vInt]), vPlugin, vServ);
        UsesUmaVez(An.Texto, UnitNome, DonoSecao(vDecl));
      end;
      Reescrever(AGrupo, vPlugin, True);
    end
    else if vCriar then
    begin
      vTmp := NovoNomeDePlugin(An, vServ, Componente);
      ManualDoGrupo(AGrupo, vTmp, True);
      An.NomesNovos.Delete(An.NomesNovos.IndexOf(vTmp));
    end
    else if vOk then
      Reescrever(AGrupo, '', False)
    else
      ManualDoGrupo(AGrupo, '', False);
  finally
    vAmb.Free;
    vCriacoes.Free;
  end;
end;

procedure TPlugin.Executar;
var
  vGrupos: TObjectList;
  vInt: integer;
begin
  vGrupos := TObjectList.Create(True);
  try
    ColetarOcorrencias(vGrupos);
    for vInt := 0 to vGrupos.Count - 1 do
      TratarGrupo(TGrupoServidor(vGrupos[vInt]));
    ResolverBracos;
  finally
    vGrupos.Free;
  end;
end;

function PluginEmCodigo(ARegra: TRegraMigracao; AContexto: TContextoMigracao): integer;
var
  vFiles: TList;
  vInt: integer;
  vAn: TAnalise;
  vPlug: TPlugin;
  vArq: TArquivoMigrado;
begin
  Result := 0;
  vFiles := TList.Create;
  try
    ArquivosDeCodigo(ARegra, AContexto, vFiles);
    for vInt := 0 to vFiles.Count - 1 do
    begin
      vArq := TArquivoMigrado(vFiles[vInt]);
      vAn := NovaAnalise(vArq, AContexto);
      try
        vPlug := TPlugin.Create(ARegra, AContexto, vAn);
        try
          try
            vPlug.Executar;
          except
            on E: ETextoEdicao do
              AContexto.Resultado.Erros.Add(ARegra.Id + ': ' + vArq.Relativo + ': ' + E.Message);
          end;
          Inc(Result, vPlug.Total);
        finally
          vPlug.Free;
        end;
      finally
        vAn.Free;
      end;
    end;
  finally
    vFiles.Free;
  end;
end;

function TAcaoAtribuicaoRemover.Aplicar(ARegra: TRegraMigracao;
  AContexto: TContextoMigracao): boolean;
var
  vArqs: TList;
  vInt, i, vIni, vFim, vPv: integer;
  vArq: TArquivoMigrado;
  vAn: TAnalise;
  vNome: string;
  vComps: TIndiceComponentes;
  vA, vB: integer;

  /// Whether the receiver has a class of the rule; any receiver without the list
  function DaClasse(AIni, AMembro: integer): boolean;
  begin
    Result := (ARegra.Lista('classes').Count = 0) or
      TemNaLista(ARegra.Lista('classes'), vComps.TipoDesignador(vAn, AIni, vAn.Toks.Anterior(vAn.Toks.Anterior(AMembro))));
  end;

begin
  Result := True;
  vArqs := TList.Create;
  vComps := TIndiceComponentes.Create(AContexto);
  try
    AContexto.Conjunto.Listar(TiposDaRegra(ARegra), vArqs);
    for vInt := 0 to vArqs.Count - 1 do
    begin
      vArq := TArquivoMigrado(vArqs[vInt]);
      if not (vArq.Tipo in CTiposCodigo) then
        Continue;
      vAn := NovaAnalise(vArq, AContexto);
      try
        i := 0;
        while (i >= 0) and (i < vAn.Toks.Count) do
        begin
          if vAn.EhId(i) and TemNaLista(ARegra.Lista('propriedades'), vAn.Fatia(i, i)) and
             (vAn.Toks.Anterior(i) >= 0) and (vAn.Toks.Anterior(i) < vAn.Toks.Count) and vAn.EhSimb(vAn.Toks.Anterior(i), '.') and
             (vAn.Toks.Proximo(i) >= 0) and (vAn.Toks.Proximo(i) < vAn.Toks.Count) and
             vAn.EhSimb(vAn.Toks.Proximo(i), ':=') and not DentroDeDesativado(vArq, vAn.Toks[i].Inicio) and
             DaClasse(vAn.InicioDesignador(i), i) then
          begin
            // back to the start of obj.obj.Prop
            vIni := i;
            while (vAn.Toks.Anterior(vIni) >= 0) and vAn.EhSimb(vAn.Toks.Anterior(vIni), '.') and
                  (vAn.Toks.Anterior(vAn.Toks.Anterior(vIni)) >= 0) do
              vIni := vAn.Toks.Anterior(vAn.Toks.Anterior(vIni));
            vFim := vAn.FimDoComando(i);
            vPv := vAn.Toks.Proximo(vFim);
            vNome := vAn.Fatia(i, i);
            if ARegra.ParamBool('silenciosa', False) then
              AddFeito(AContexto, ARegra, vAn, vIni, PreencherMarcas(rsCodSemEfeito, ['nome', vAn.Fatia(vIni, vFim)]))
            else
              ManualHandler(ARegra, AContexto, vAn, vIni, vFim, vNome);
            // the `;` stays when the statement hangs from a then, an else or a do
            vA := vAn.Toks.Anterior(vIni);
            if vAn.EhSimb(vPv, ';') and (vAn.EhSimb(vA, ';') or vAn.EhPal(vA, 'begin') or vAn.EhPal(vA, 'try') or
               vAn.EhPal(vA, 'finally') or vAn.EhPal(vA, 'except') or vAn.EhPal(vA, 'repeat')) then
              vFim := vPv;
            vA := vAn.Toks[vIni].Inicio;
            vB := vAn.Toks[vFim].Fim;
            // alone in its lines, the lines go too
            if vAn.IniciaLinha(vIni) and vAn.EhSimb(vFim, ';') then
            begin
              while (vB <= Length(vArq.Texto.Bytes)) and (vArq.Texto.Bytes[vB] in [' ', #9]) do
                Inc(vB);
              if (vB <= Length(vArq.Texto.Bytes)) and (vArq.Texto.Bytes[vB] in [#13, #10]) then
              begin
                if vArq.Texto.Bytes[vB] = #13 then
                  Inc(vB);
                if (vB <= Length(vArq.Texto.Bytes)) and (vArq.Texto.Bytes[vB] = #10) then
                  Inc(vB);
                while (vA > 1) and (vArq.Texto.Bytes[vA - 1] in [' ', #9]) do
                  Dec(vA);
              end
              else
                vB := vAn.Toks[vFim].Fim;
            end;
            vArq.Texto.AdicionarEdicao(vA, vB - vA, '');
            i := vFim;
          end;
          i := vAn.Toks.Proximo(i);
        end;
      finally
        vAn.Free;
      end;
    end;
  finally
    vComps.Free;
    vArqs.Free;
  end;
end;

/// RDW's `ExecSQL(var Error)` and `ApplyUpdates(var Error)` take an argument the
/// RAL dataset methods do not have
function ChamadaDeDadosRDW(AAn: TAnalise; AMembro: integer): boolean;
var
  vAbre: integer;
begin
  Result := False;
  if Pos(',' + LowerCase(AAn.Fatia(AMembro, AMembro)) + ',', ',execsql,applyupdates,') = 0 then
    Exit;
  vAbre := AAn.Toks.Proximo(AMembro);
  Result := (vAbre >= 0) and (vAbre < AAn.Toks.Count) and AAn.EhSimb(vAbre, '(') and
    (AAn.Toks.Proximo(vAbre) <> AAn.Fecha(vAbre));
end;

/// `Cliente.Get/Post/Put/Patch/Delete(route [, response])` as the RAL client has it:
/// one or two arguments. The other framework's REST client takes three or more.
/// The Post and the Delete of a dataset are not verbs: they stay
function VerboDoClienteRAL(AAn: TAnalise; const ATipo: string; AMembro: integer): boolean;
var
  vAbre, vFecha, t, d, vVirgulas: integer;
begin
  Result := False;
  if Pos(',' + LowerCase(AAn.Fatia(AMembro, AMembro)) + ',', ',get,post,put,patch,delete,') = 0 then
    Exit;
  if not SameText(ATipo, 'TRALClient') then
    Exit(True);
  vAbre := AAn.Toks.Proximo(AMembro);
  if (vAbre < 0) or (vAbre >= AAn.Toks.Count) or not AAn.EhSimb(vAbre, '(') then
    Exit;
  vFecha := AAn.Fecha(vAbre);
  d := 0;
  vVirgulas := 0;
  t := AAn.Toks.Proximo(vAbre);
  while (t >= 0) and (t < vFecha) do
  begin
    if AAn.EhSimb(t, '(') or AAn.EhSimb(t, '[') then
      Inc(d)
    else if AAn.EhSimb(t, ')') or AAn.EhSimb(t, ']') then
      Dec(d)
    else if (d = 0) and AAn.EhSimb(t, ',') then
      Inc(vVirgulas);
    t := AAn.Toks.Proximo(t);
  end;
  Result := vVirgulas <= 1;
end;

{ TIndiceComponentes }

constructor TIndiceComponentes.Create(AContexto: TContextoMigracao);
var
  vForms: TList;
  vInt: integer;
  vFrm: TFormulario;
begin
  inherited Create;
  FItens := TStringList.Create;
  FItens.CaseSensitive := False;
  vForms := TList.Create;
  try
    AContexto.Conjunto.Listar([taForm], vForms);
    for vInt := 0 to vForms.Count - 1 do
    begin
      vFrm := nil;
      try
        try
          vFrm := TFormulario.Create(TArquivoMigrado(vForms[vInt]).Texto);
          if vFrm.RaizCount > 0 then
            Ler(vFrm.Raiz, vFrm.Raiz.Nome, vFrm.Raiz.Classe);
        except
          on EFormularioInvalido do ;
        end;
      finally
        vFrm.Free;
      end;
    end;
  finally
    vForms.Free;
  end;
  FItens.Sorted := True;
end;

destructor TIndiceComponentes.Destroy;
begin
  FItens.Free;
  inherited Destroy;
end;

procedure TIndiceComponentes.Ler(ANo: TNoFormulario; const AForm, AClasse: string);
var
  vInt: integer;
begin
  for vInt := 0 to ANo.FilhoCount - 1 do
  begin
    FItens.Add(AForm + '|' + ANo.Filhos[vInt].Nome + '=' + ANo.Filhos[vInt].Classe);
    if not SameText(AForm, AClasse) then
      FItens.Add(AClasse + '|' + ANo.Filhos[vInt].Nome + '=' + ANo.Filhos[vInt].Classe);
    Ler(ANo.Filhos[vInt], AForm, AClasse);
  end;
end;

function TIndiceComponentes.Tipo(const AForm, AComponente: string): string;
begin
  Result := FItens.Values[AForm + '|' + AComponente];
end;

function TIndiceComponentes.TipoDesignador(AAn: TAnalise; a, b: integer): string;
var
  vPonto, vDono: integer;
begin
  Result := AAn.TipoDesignador(a, b);
  if (Result <> '') or (a >= b) or not AAn.EhId(b) then
    Exit;
  vPonto := AAn.Toks.Anterior(b);
  if not AAn.EhSimb(vPonto, '.') then
    Exit;
  vDono := AAn.Toks.Anterior(vPonto);
  Result := Tipo(AAn.TipoDesignador(a, vDono), AAn.N(b));
  if (Result = '') and AAn.EhId(vDono) then
    Result := Tipo(AAn.N(vDono), AAn.N(b));
end;

/// Whether the support unit of the project gives the member to the class: the map
/// `membros-apoio` of the rule. The ApplyUpdates of a connection only as
/// `ApplyUpdates([Dataset, ...], ...)`; the massive cache one has no counterpart
function TemNoApoio(ARegra: TRegraMigracao; AAn: TAnalise; const ATipo: string; AMembro: integer): boolean;
var
  vMapa: TStringList;
begin
  vMapa := ARegra.Mapa('membros-apoio');
  Result := (vMapa.IndexOfName(ATipo) >= 0) and
    (Pos(',' + LowerCase(AAn.N(AMembro)) + ',', ',' + LowerCase(vMapa.Values[ATipo]) + ',') > 0);
end;

var
  /// components of the forms, while metodo-desativar runs
  GComponentes: TIndiceComponentes;
  /// token ranges a client-event conversion takes over: the statement-level
  /// disabling leaves them alone
  GConsIni: array of integer;
  GConsFim: array of integer;

function EmConsumido(k: integer): boolean;
var
  q: integer;
begin
  Result := EmLocalSemUso(k);
  for q := 0 to High(GConsIni) do
    if (k >= GConsIni[q]) and (k <= GConsFim[q]) then
      Exit(True);
end;

procedure Consumir(AIni, AFim: integer);
var
  n: integer;
begin
  n := Length(GConsIni);
  SetLength(GConsIni, n + 1);
  SetLength(GConsFim, n + 1);
  GConsIni[n] := AIni;
  GConsFim[n] := AFim;
end;

/// True when the routine at token AIni..AFim uses `field.Member` where the
/// field is declared with one of the rule's classes and the new RAL class (or
/// its ancestors, as far as the API knows them) has no such member
function UsaMembroAusente(ARegra: TRegraMigracao; AContexto: TContextoMigracao;
  AAn: TAnalise; AIni, AFim: integer; AColetar: TList = nil): boolean;
const
  CBase = ',name,tag,owner,free,classname,components,componentcount,destroy,create,' +
    'findcomponent,componentindex,assign,inheritsfrom,tostring,gethashcode,classtype,' +
    'componentstate,designinfo,notification,removecomponent,insertcomponent,loaded,' +
    'beforedestruction,afterconstruction,freenotification,removefreenotification,';
var
  k, vM: integer;
  vDono, vTipo, vMembro: string;
  vDecl: TDecl;
  vCls: TApiClasse;
  vAchou: boolean;
  vProf: integer;
begin
  Result := False;
  if AContexto.ApiPara = nil then
    Exit;
  vDono := AAn.DonoDaRotina(AIni);
  for k := AIni to AFim do
  begin
    if not AAn.EhId(k) then
      Continue;
    vM := AAn.Toks.Proximo(k);
    if (vM < 0) or (vM >= AAn.Toks.Count) or not AAn.EhSimb(vM, '.') then
      Continue;
    vM := AAn.Toks.Proximo(vM);
    if (vM < 0) or (vM >= AAn.Toks.Count) or not AAn.EhId(vM) then
      Continue;
    if (AAn.Toks.Anterior(k) >= 0) and AAn.EhSimb(AAn.Toks.Anterior(k), '.') then
      Continue;
    if (GArqAtual <> nil) and DentroDeDesativado(GArqAtual, AAn.Toks[k].Inicio) then
      Continue;
    if EmConsumido(k) then
      Continue;
    vDecl := AAn.CampoDe(vDono, AAn.Fatia(k, k));
    if vDecl = nil then
      vDecl := AAn.BuscarDecl(AAn.Fatia(k, k), k);
    vTipo := '';
    if vDecl <> nil then
      vTipo := vDecl.Tipo;
    // `OtherForm.Component.Member`
    if (GComponentes <> nil) and AAn.EhSimb(AAn.Toks.Proximo(vM), '.') and
       AAn.EhId(AAn.Toks.Proximo(AAn.Toks.Proximo(vM))) and
       (ARegra.Lista('classes-dados').IndexOf(vTipo) < 0) and (ARegra.Lista('classes-membros').IndexOf(vTipo) < 0) then
    begin
      vTipo := GComponentes.TipoDesignador(AAn, k, vM);
      vM := AAn.Toks.Proximo(AAn.Toks.Proximo(vM));
    end;
    if vTipo = '' then
      Continue;
    vMembro := AAn.Fatia(vM, vM);
    if TemNoApoio(ARegra, AAn, vTipo, vM) then
      Continue;
    // datasets: the API does not follow their VCL/LCL ancestors, so only the
    // members the rule lists as RDW's are flagged
    if ARegra.Lista('classes-dados').IndexOf(vTipo) >= 0 then
    begin
      if ((ARegra.Lista('membros-rdw').IndexOf(vMembro) >= 0) and
          not (VerboDoClienteRAL(AAn, vTipo, vM))) or ChamadaDeDadosRDW(AAn, vM) then
      begin
        if AColetar = nil then
          Exit(True);
        Result := True;
        AColetar.Add(Pointer(PtrInt(k)));
        Continue;
      end;
      // a class in both lists is also checked against the API
      if ARegra.Lista('classes-membros').IndexOf(vTipo) < 0 then
        Continue;
    end;
    if ARegra.Lista('classes-membros').IndexOf(vTipo) < 0 then
      Continue;
    vAchou := False;
    vProf := 0;
    vCls := AContexto.ApiPara.BuscarClasse(vTipo);
    while (vCls <> nil) and (vProf < 20) do
    begin
      if vCls.Buscar(vMembro) <> nil then
      begin
        vAchou := True;
        Break;
      end;
      vCls := AContexto.ApiPara.BuscarClasse(vCls.Ancestral);
      Inc(vProf);
    end;
    if (not vAchou) and (Pos(',' + LowerCase(vMembro) + ',', CBase) = 0) then
    begin
      if AColetar = nil then
        Exit(True);
      Result := True;
      AColetar.Add(Pointer(PtrInt(k)));
    end;
  end;
end;

function ComparaPos(A, B: Pointer): integer;
begin
  Result := PtrInt(A) - PtrInt(B);
end;

/// `Id {. Id} :=` at token s: the end token of the assignment statement
function InstrucaoAtribuicao(AAn: TAnalise; s: integer; out AFim: integer): boolean;
var
  p: integer;
begin
  Result := False;
  p := s;
  if (p < 0) or not AAn.EhId(p) then
    Exit;
  p := AAn.Toks.Proximo(p);
  while (p >= 0) and (p < AAn.Toks.Count) and AAn.EhSimb(p, '.') do
  begin
    p := AAn.Toks.Proximo(p);
    if (p < 0) or (p >= AAn.Toks.Count) or not AAn.EhId(p) then
      Exit;
    p := AAn.Toks.Proximo(p);
  end;
  if (p < 0) or (p >= AAn.Toks.Count) then
    Exit;
  AFim := AAn.FimDoComando(s);
  if AAn.EhSimb(p, ':=') then
  begin
    Result := AFim >= s;
    Exit;
  end;
  // a call used as a statement: `Id.Id;` or `Id.Id(args);` (its value is not used)
  if AAn.EhSimb(p, '(') then
    Result := AAn.Fecha(p) = AFim
  else
    Result := (AFim = AAn.Toks.Anterior(p)) and (AFim >= s);
end;

/// A statement that is one assignment, or `if c then <assign> [else <assign>]`:
/// its end, and the start of each assignment
function InstrucaoIsolada(AAn: TAnalise; s: integer; out AFim: integer; AAtribs: TList): boolean;
var
  p, vThen, vF1, vEl, vB: integer;
  vDepth: integer;
begin
  Result := False;
  AAtribs.Clear;
  if InstrucaoAtribuicao(AAn, s, AFim) then
  begin
    AAtribs.Add(Pointer(PtrInt(s)));
    Exit(True);
  end;
  if not AAn.EhPal(s, 'if') then
    Exit;
  vDepth := 0;
  vThen := -1;
  p := AAn.Toks.Proximo(s);
  while (p >= 0) and (p < AAn.Toks.Count) do
  begin
    if AAn.EhSimb(p, '(') or AAn.EhSimb(p, '[') then
      Inc(vDepth)
    else if AAn.EhSimb(p, ')') or AAn.EhSimb(p, ']') then
      Dec(vDepth)
    else if (vDepth <= 0) and AAn.EhPal(p, 'then') then
    begin
      vThen := p;
      Break;
    end
    else if AAn.EhSimb(p, ';') or AAn.EhPal(p, 'begin') or AAn.EhPal(p, 'end') then
      Exit;
    p := AAn.Toks.Proximo(p);
  end;
  if vThen < 0 then
    Exit;
  vB := AAn.Toks.Proximo(vThen);
  if (vB < 0) or not InstrucaoAtribuicao(AAn, vB, vF1) then
    Exit;
  AAtribs.Add(Pointer(PtrInt(vB)));
  AFim := vF1;
  vEl := AAn.Toks.Proximo(vF1);
  if (vEl >= 0) and (vEl < AAn.Toks.Count) and AAn.EhPal(vEl, 'else') then
  begin
    vB := AAn.Toks.Proximo(vEl);
    if (vB < 0) or not InstrucaoAtribuicao(AAn, vB, AFim) then
      Exit;
    AAtribs.Add(Pointer(PtrInt(vB)));
  end;
  Result := True;
end;

type
  /// One `Dono.Membro := expr` statement, for the Host/Port -> BaseURL merge
  TAtribSimples = record
    Ini, FimStmt, ExprIni, ExprFim: integer;
    Dono, Membro: string;
    Ok: boolean;
  end;

function LerAtribSimples(AAn: TAnalise; s: integer): TAtribSimples;
var
  p, vFim: integer;
begin
  Result.Ok := False;
  Result.Ini := s;
  if (s < 0) or (s >= AAn.Toks.Count) or not AAn.EhId(s) then
    Exit;
  p := AAn.Toks.Proximo(s);
  if (p < 0) or (p >= AAn.Toks.Count) or not AAn.EhSimb(p, '.') then
    Exit;
  p := AAn.Toks.Proximo(p);
  if (p < 0) or (p >= AAn.Toks.Count) or not AAn.EhId(p) then
    Exit;
  Result.Dono := LowerCase(AAn.Fatia(s, s));
  Result.Membro := LowerCase(AAn.Fatia(p, p));
  p := AAn.Toks.Proximo(p);
  if (p < 0) or (p >= AAn.Toks.Count) or not AAn.EhSimb(p, ':=') then
    Exit;
  vFim := AAn.FimDoComando(s);
  if vFim <= p then
    Exit;
  Result.ExprIni := AAn.Toks.Proximo(p);
  Result.ExprFim := vFim;
  Result.FimStmt := vFim;
  Result.Ok := True;
end;

/// the https/http of an assignment value (`trHttps`, `TTyperequest.trHttps`): 'https', 'http' or ''
function EsquemaDe(AAn: TAnalise; const A: TAtribSimples): string;
var
  vTxt: string;
begin
  Result := '';
  vTxt := LowerCase(StringReplace(AAn.Fatia(A.ExprIni, A.ExprFim), ' ', '', [rfReplaceAll]));
  if (vTxt = 'trhttps') or (vTxt = 'ttyperequest.trhttps') then
    Result := 'https'
  else if (vTxt = 'trhttp') or (vTxt = 'ttyperequest.trhttp') then
    Result := 'http';
end;

/// Disables, one by one, the isolated assignments that carry what RAL lacks
/// (a property it has no equivalent for), when that is all the routine has of
/// the other framework and the assigned value is not read afterwards. False
/// (nothing written) when anything else is in the way: the caller disables the
/// whole routine then.
procedure DbgInstr(AN: integer; AAn: TAnalise; AIni: integer);
begin
  if GetEnvironmentVariable('RALMIG_DEBUG') <> '' then
    Writeln(ErrOutput, 'INSTR-FALHA ', AN, ' ', AAn.Fatia(AIni, AAn.Toks.Proximo(AAn.Toks.Proximo(AAn.Toks.Proximo(AIni)))), ' L', AAn.Linha(AIni));
end;

{ `if not Conn.Active then begin ... end` with nothing after the end but the next statement:
  the guard only protects the setup. An `else` (disconnect, ...) or anything but a begin block
  leaves the method as it is. K is the `not` token. }
function ProtegeSoConfiguracao(AAn: TAnalise; K, AFim: integer): boolean;
var
  vIf, vThen, p, vProf: integer;
begin
  Result := False;
  vIf := AAn.Toks.Anterior(K);
  if (vIf < 0) or not AAn.EhPal(vIf, 'if') then Exit;
  vThen := AAn.Toks.Proximo(AAn.Toks.Proximo(AAn.Toks.Proximo(AAn.Toks.Proximo(K))));
  if (vThen < 0) or not AAn.EhPal(vThen, 'then') then Exit;
  p := AAn.Toks.Proximo(vThen);
  if (p < 0) or not AAn.EhPal(p, 'begin') then Exit;
  vProf := 0;
  while (p >= 0) and (p < AAn.Toks.Count) and (p <= AFim) do
  begin
    if AAn.EhPal(p, 'begin') or AAn.EhPal(p, 'try') or AAn.EhPal(p, 'case') then
      Inc(vProf)
    else if AAn.EhPal(p, 'end') then
    begin
      Dec(vProf);
      if vProf = 0 then
      begin
        p := AAn.Toks.Proximo(p);
        Result := (p >= 0) and (p < AAn.Toks.Count) and not AAn.EhPal(p, 'else');
        Exit;
      end;
    end;
    p := AAn.Toks.Proximo(p);
  end;
end;

/// `Client.Host`, `.Port`, `.TypeRequest` and `.UseSSL` of a TRALClient, the owner being
/// the token K: the class helper of RALMigRDWAddress keeps them
function EnderecoDoCliente(AAn: TAnalise; K: integer): boolean;
var
  vM: integer;
  vDecl: TDecl;
  vTipo: string;
begin
  Result := False;
  vM := AAn.Toks.Proximo(AAn.Toks.Proximo(K));
  if not AAn.EhSimb(AAn.Toks.Proximo(K), '.') or not AAn.EhId(vM) then
    Exit;
  vDecl := AAn.CampoDe(AAn.DonoDaRotina(K), AAn.Fatia(K, K));
  if vDecl = nil then
    vDecl := AAn.BuscarDecl(AAn.Fatia(K, K), K);
  vTipo := '';
  if vDecl <> nil then
    vTipo := vDecl.Tipo;
  // `OtherForm.Client.Host`
  if not SameText(vTipo, 'TRALClient') and (GComponentes <> nil) and
     AAn.EhSimb(AAn.Toks.Proximo(vM), '.') and AAn.EhId(AAn.Toks.Proximo(AAn.Toks.Proximo(vM))) then
  begin
    vTipo := GComponentes.TipoDesignador(AAn, K, vM);
    vM := AAn.Toks.Proximo(AAn.Toks.Proximo(vM));
  end;
  Result := SameText(vTipo, 'TRALClient') and
    (Pos(',' + LowerCase(AAn.N(vM)) + ',', ',host,port,typerequest,usessl,') > 0);
end;

/// Whether the component calls an https address in some form of the project
function UsaHttps(AContexto: TContextoMigracao; const ANome: string): boolean;
var
  vForms: TList;
  vInt: integer;
  vFrm: TFormulario;
  vNo: TNoFormulario;
begin
  Result := False;
  vForms := TList.Create;
  try
    AContexto.Conjunto.Listar([taForm], vForms);
    for vInt := 0 to vForms.Count - 1 do
    begin
      vFrm := nil;
      try
        try
          vFrm := TFormulario.Create(TArquivoMigrado(vForms[vInt]).Texto);
          if vFrm.RaizCount > 0 then
          begin
            vNo := vFrm.AcharObjeto(ANome);
            Result := Result or ((vNo <> nil) and ((Pos('https://', LowerCase(vNo.Valor('BaseURL.Strings'))) > 0) or
              SameText(vNo.Valor('TypeRequest'), 'trHttps') or SameText(vNo.Valor('UseSSL'), 'True')));
          end;
        except
          on EFormularioInvalido do ;
        end;
      finally
        vFrm.Free;
      end;
    end;
  finally
    vForms.Free;
  end;
end;

function DesativarInstrucoes(ARegra: TRegraMigracao; AContexto: TContextoMigracao;
  AAn: TAnalise; AArq: TArquivoMigrado; AIni, AFimRot: integer): boolean;
var
  vTrig, vStarts, vAtr, vOk, vSeen: TList;
  k, q, vFimStmt, vPv, vA, vB, vLinhaAt, vFimTok: integer;
  vId: integer;
  vNome, vDes, vTexto: string;
  vTemEnd: boolean;
  vMarcas: TMarcas;
  vIniStmt: array of integer;
  vFimStmts: array of integer;
  vTot: integer;
  vTodas: TList;
  vEdPos, vEdLen: array of integer;
  vEdTxt: array of string;
  vMesclas: integer;
  vJaFeito: boolean;
  vDonos: TStringList;
  vH, vP: TAtribSimples;
  vTRs: array of TAtribSimples;
  vNH, vNP, vNT, vMM: integer;
  vCond, vEsq1, vEsq2, vHostTxt, vPortTxt, vNovo, vDonoTxt, vSufixo: string;
  vIfTok, vElseTok, vThenTok: integer;
  vCons: TList;
  vLidoFora, vDono2: boolean;
  vCand: TAtribSimples;
  vDecl2: TDecl;
  vEco: TList;
  vEcoJ, vEcoM: integer;

  procedure PlanejarEdicao(APos, ALen: integer; const ATxt: string);
  var
    n: integer;
  begin
    n := Length(vEdPos);
    SetLength(vEdPos, n + 1);
    SetLength(vEdLen, n + 1);
    SetLength(vEdTxt, n + 1);
    vEdPos[n] := APos;
    vEdLen[n] := ALen;
    vEdTxt[n] := ATxt;
  end;

begin
  Result := False;
  vMesclas := 0;
  vJaFeito := False;
  GEcoLidos.Clear;
  if ARegra.Texto('manual-instrucao', 'pt-BR') = '' then
    begin DbgInstr(1, AAn, AIni); Exit; end;
  vTrig := TList.Create;
  vStarts := TList.Create;
  vAtr := TList.Create;
  vOk := TList.Create;
  vSeen := TList.Create;
  vTodas := TList.Create;
  try
    // everything the routine has of the other framework, as token positions
    for k := AIni to AFimRot do
      if AAn.EhId(k) and (DoOutro(ARegra, 'identificadores', AAn, k) or
         DoOutro(ARegra, 'tipos', AAn, k) or
         TemNaLista(GObjetosRemovidos, AAn.Fatia(k, k))) then
        vTrig.Add(Pointer(PtrInt(k)));
    UsaMembroAusente(ARegra, AContexto, AAn, AIni, AFimRot, vTrig);
    if vTrig.Count = 0 then
      begin DbgInstr(2, AAn, AIni); Exit; end;
    // what an earlier run already disabled stays as it is
    for q := vTrig.Count - 1 downto 0 do
      if JaDesativado(AArq, AAn.Toks[PtrInt(vTrig[q])].Inicio) or EmConsumido(PtrInt(vTrig[q])) then
      begin
        vTrig.Delete(q);
        vJaFeito := True;
      end;
    // echo of the connection settings back into the screen (`Edit.Text := Conn.PoolerService`):
    // the screen already holds what was set, so the statement goes (disabled, listed)
    vEco := TList.Create;
    try
      for k := AIni to AFimRot do
        if AAn.EhId(k) and not ((AAn.Toks.Anterior(k) >= 0) and AAn.EhSimb(AAn.Toks.Anterior(k), '.')) and
           AAn.EhSimb(AAn.Toks.Proximo(k), '.') then
        begin
          vEcoM := AAn.Toks.Proximo(AAn.Toks.Proximo(k));
          if (vEcoM < 0) or (vEcoM >= AAn.Toks.Count) or not AAn.EhId(vEcoM) or
             (Pos(',' + LowerCase(AAn.Fatia(vEcoM, vEcoM)) + ',', ',poolerservice,poolerport,compression,accesstag,welcomemessage,') = 0) then
            Continue;
          vDecl2 := AAn.CampoDe(AAn.DonoDaRotina(AIni), AAn.Fatia(k, k));
          if (vDecl2 = nil) or not (SameText(vDecl2.Tipo, 'TRALClient') or SameText(vDecl2.Tipo, 'TRALDBConnection')) then
            Continue;
          if TemNoApoio(ARegra, AAn, vDecl2.Tipo, vEcoM) then
            Continue;
          // head of the statement it belongs to
          vEcoJ := k;
          while (AAn.Toks.Anterior(vEcoJ) > AIni) and not (AAn.EhSimb(AAn.Toks.Anterior(vEcoJ), ';') or
                AAn.EhPal(AAn.Toks.Anterior(vEcoJ), 'begin') or AAn.EhPal(AAn.Toks.Anterior(vEcoJ), 'then') or
                AAn.EhPal(AAn.Toks.Anterior(vEcoJ), 'else') or AAn.EhPal(AAn.Toks.Anterior(vEcoJ), 'do')) do
            vEcoJ := AAn.Toks.Anterior(vEcoJ);
          if (vEcoJ = k) or not AAn.EhId(vEcoJ) then
            Continue;
          vCand := LerAtribSimples(AAn, vEcoJ);
          if not vCand.Ok or (vCand.Ini <> vEcoJ) then
            Continue;
          // the reads inside it are the echo; the statement is one more thing to disable
          if vEco.IndexOf(Pointer(PtrInt(k))) < 0 then
            vEco.Add(Pointer(PtrInt(k)));
          if vTrig.IndexOf(Pointer(PtrInt(vEcoJ))) < 0 then
            vTrig.Add(Pointer(PtrInt(vEcoJ)));
        end;
      for q := 0 to vEco.Count - 1 do
        GEcoLidos.Add(vEco[q]);
    finally
      vEco.Free;
    end;
    // insertion sort by position
    for q := 1 to vTrig.Count - 1 do
    begin
      vA := PtrInt(vTrig[q]);
      vB := q - 1;
      while (vB >= 0) and (PtrInt(vTrig[vB]) > vA) do
      begin
        vTrig[vB + 1] := vTrig[vB];
        Dec(vB);
      end;
      vTrig[vB + 1] := Pointer(PtrInt(vA));
    end;
    // Host + Port (and TypeRequest) of a TRALClient -> one BaseURL assignment
    vDonos := TStringList.Create;
    vCons := TList.Create;
    try
      // a database connection has no connected state: `Not Conn.Active` is always the branch
      // that configures it, and configuring is idempotent
      for k := AIni to AFimRot - 3 do
        if AAn.EhPal(k, 'not') and AAn.EhId(AAn.Toks.Proximo(k)) and
           AAn.EhSimb(AAn.Toks.Proximo(AAn.Toks.Proximo(k)), '.') and
           AAn.IdIs(AAn.Toks.Proximo(AAn.Toks.Proximo(AAn.Toks.Proximo(k))), 'Active') then
        begin
          vDecl2 := AAn.CampoDe(AAn.DonoDaRotina(AIni), AAn.Fatia(AAn.Toks.Proximo(k), AAn.Toks.Proximo(k)));
          if (vDecl2 <> nil) and SameText(vDecl2.Tipo, 'TRALDBConnection') and
             (ARegra.Mapa('membros-apoio').IndexOfName('TRALDBConnection') < 0) and not JaDesativado(AArq, AAn.Toks[k].Inicio) and
             ProtegeSoConfiguracao(AAn, k, AFimRot) then
          begin
            vEcoM := AAn.Toks.Proximo(AAn.Toks.Proximo(AAn.Toks.Proximo(k)));
            PlanejarEdicao(AAn.Toks[k].Inicio, AAn.Toks[vEcoM].Fim - AAn.Toks[k].Inicio, 'True');
            for vEcoJ := k to vEcoM do
            begin
              vCons.Add(Pointer(PtrInt(vEcoJ)));
              GEcoLidos.Add(Pointer(PtrInt(vEcoJ)));
            end;
            Inc(vMesclas);
            AddFeito(AContexto, ARegra, AAn, k,
              PreencherMarcas(rsCodRenomeado, ['de', 'Not ' + AAn.Fatia(AAn.Toks.Proximo(k), AAn.Toks.Proximo(k)) + '.Active', 'para', 'True']));
          end;
        end;
      for q := 0 to vTrig.Count - 1 do
      begin
        vCand := LerAtribSimples(AAn, PtrInt(vTrig[q]));
        if vCand.Ok and AAn.ComandoSimples(vCand.Ini) and
           ((vCand.Membro = 'host') or (vCand.Membro = 'poolerservice')) and
           (vDonos.IndexOf(vCand.Dono) < 0) then
          vDonos.Add(vCand.Dono);
      end;
      for vNH := 0 to vDonos.Count - 1 do
      begin
        vDonoTxt := vDonos[vNH];
        vDecl2 := AAn.CampoDe(AAn.DonoDaRotina(AIni), vDonoTxt);
        if (vDecl2 = nil) or not (SameText(vDecl2.Tipo, 'TRALClient') or SameText(vDecl2.Tipo, 'TRALDBConnection')) then
          Continue;
        // a database connection reaches the server through its Client
        vSufixo := '';
        if SameText(vDecl2.Tipo, 'TRALDBConnection') then
          vSufixo := '.Client';
        vH.Ok := False;
        vP.Ok := False;
        SetLength(vTRs, 0);
        vNP := 0;
        // every assignment `dono.membro :=` of this component, in the routine
        for k := AIni to AFimRot do
        begin
          vCand := LerAtribSimples(AAn, k);
          if not vCand.Ok or (vCand.Dono <> vDonoTxt) then
            Continue;
          if (AAn.Toks.Anterior(k) >= 0) and AAn.EhSimb(AAn.Toks.Anterior(k), '.') then
            Continue;
          if (vCand.Membro = 'host') or (vCand.Membro = 'poolerservice') then
          begin
            if vH.Ok then
              vNP := -1;
            vH := vCand;
          end
          else if (vCand.Membro = 'port') or (vCand.Membro = 'poolerport') then
          begin
            if vP.Ok then
              vNP := -1;
            vP := vCand;
          end
          else if vCand.Membro = 'typerequest' then
          begin
            SetLength(vTRs, Length(vTRs) + 1);
            vTRs[High(vTRs)] := vCand;
          end;
        end;
        if (vNP < 0) or not vH.Ok or not vP.Ok or not AAn.ComandoSimples(vH.Ini) or
           not AAn.ComandoSimples(vP.Ini) or (Length(vTRs) > 2) then
          Continue;
        // https chosen on the form: one URL written here would lose it
        if (Length(vTRs) = 0) and UsaHttps(AContexto, vDonoTxt) then
          Continue;
        vHostTxt := AAn.Fatia(vH.ExprIni, vH.ExprFim);
        vPortTxt := AAn.Fatia(vP.ExprIni, vP.ExprFim);
        vEsq1 := 'http';
        vEsq2 := '';
        vCond := '';
        vIfTok := -1;
        vNovo := '';
        if Length(vTRs) = 1 then
        begin
          if not AAn.ComandoSimples(vTRs[0].Ini) or (EsquemaDe(AAn, vTRs[0]) = '') then
            Continue;
          vEsq1 := EsquemaDe(AAn, vTRs[0]);
        end
        else if Length(vTRs) = 2 then
        begin
          // if <cond> then dono.TypeRequest := a else dono.TypeRequest := b
          vThenTok := AAn.Toks.Anterior(vTRs[0].Ini);
          vElseTok := AAn.Toks.Anterior(vTRs[1].Ini);
          if (vThenTok < 0) or (vElseTok < 0) or not AAn.EhPal(vThenTok, 'then') or
             not AAn.EhPal(vElseTok, 'else') or (EsquemaDe(AAn, vTRs[0]) = '') or
             (EsquemaDe(AAn, vTRs[1]) = '') or (AAn.Toks.Proximo(vTRs[0].FimStmt) <> vElseTok) then
            Continue;
          vIfTok := vThenTok;
          while (vIfTok > AIni) and not (AAn.EhPal(vIfTok, 'if') and AAn.ComandoSimples(vIfTok)) do
            vIfTok := AAn.Toks.Anterior(vIfTok);
          if not AAn.EhPal(vIfTok, 'if') then
            Continue;
          vCond := AAn.Fatia(AAn.Toks.Proximo(vIfTok), AAn.Toks.Anterior(vThenTok));
          vEsq1 := EsquemaDe(AAn, vTRs[0]);
          vEsq2 := EsquemaDe(AAn, vTRs[1]);
        end;
        // the members must not be read anywhere else
        vLidoFora := False;
        for k := AIni to AFimRot do
          if AAn.EhId(k) and SameText(AAn.Fatia(k, k), vDonoTxt) and
             not ((AAn.Toks.Anterior(k) >= 0) and AAn.EhSimb(AAn.Toks.Anterior(k), '.')) and
             (AAn.EhSimb(AAn.Toks.Proximo(k), '.')) then
          begin
            vMM := AAn.Toks.Proximo(AAn.Toks.Proximo(k));
            if (vMM >= 0) and (vMM < AAn.Toks.Count) and AAn.EhId(vMM) and
               (Pos(',' + LowerCase(AAn.Fatia(vMM, vMM)) + ',', ',host,poolerservice,port,poolerport,typerequest,') > 0) then
            begin
              vDono2 := (k = vH.Ini) or (k = vP.Ini);
              for vNT := 0 to High(vTRs) do
                if k = vTRs[vNT].Ini then
                  vDono2 := True;
              if not vDono2 and (GEcoLidos.IndexOf(Pointer(PtrInt(k))) < 0) then
                vLidoFora := True;
            end;
          end;
        if vLidoFora then
          Continue;
        // build it (written with the owner's own spelling of the component)
        vDonoTxt := AAn.Fatia(vH.Ini, vH.Ini);
        if vCond = '' then
          vNovo := vDonoTxt + vSufixo + '.BaseURL.Text := ''' + vEsq1 + '://'' + ' + vHostTxt + ' + '':'' + IntToStr(' + vPortTxt + ');'
        else
          vNovo := 'if ' + vCond + ' then ' + vDonoTxt + vSufixo + '.BaseURL.Text := ''' + vEsq1 + '://'' + ' + vHostTxt +
            ' + '':'' + IntToStr(' + vPortTxt + ') else ' + vDonoTxt + vSufixo + '.BaseURL.Text := ''' + vEsq2 +
            '://'' + ' + vHostTxt + ' + '':'' + IntToStr(' + vPortTxt + ');';
        // Host is replaced by it; Port and TypeRequest go (with their `;`)
        vFimStmt := AAn.Toks.Proximo(vH.FimStmt);
        if (vFimStmt >= 0) and AAn.EhSimb(vFimStmt, ';') then
          PlanejarEdicao(AAn.Toks[vH.Ini].Inicio, AAn.Toks[vFimStmt].Fim - AAn.Toks[vH.Ini].Inicio, vNovo)
        else
          PlanejarEdicao(AAn.Toks[vH.Ini].Inicio, AAn.Toks[vH.FimStmt].Fim - AAn.Toks[vH.Ini].Inicio, vNovo);
        vFimStmt := AAn.Toks.Proximo(vP.FimStmt);
        if (vFimStmt >= 0) and AAn.EhSimb(vFimStmt, ';') then
          PlanejarEdicao(AAn.Toks[vP.Ini].Inicio, AAn.Toks[vFimStmt].Fim - AAn.Toks[vP.Ini].Inicio, '')
        else
          PlanejarEdicao(AAn.Toks[vP.Ini].Inicio, AAn.Toks[vP.FimStmt].Fim - AAn.Toks[vP.Ini].Inicio, '');
        if Length(vTRs) = 1 then
        begin
          vFimStmt := AAn.Toks.Proximo(vTRs[0].FimStmt);
          if (vFimStmt >= 0) and AAn.EhSimb(vFimStmt, ';') then
            PlanejarEdicao(AAn.Toks[vTRs[0].Ini].Inicio, AAn.Toks[vFimStmt].Fim - AAn.Toks[vTRs[0].Ini].Inicio, '')
          else
            PlanejarEdicao(AAn.Toks[vTRs[0].Ini].Inicio, AAn.Toks[vTRs[0].FimStmt].Fim - AAn.Toks[vTRs[0].Ini].Inicio, '');
        end
        else if Length(vTRs) = 2 then
        begin
          vFimStmt := AAn.Toks.Proximo(vTRs[1].FimStmt);
          if (vFimStmt >= 0) and AAn.EhSimb(vFimStmt, ';') then
            PlanejarEdicao(AAn.Toks[vIfTok].Inicio, AAn.Toks[vFimStmt].Fim - AAn.Toks[vIfTok].Inicio, '')
          else
            PlanejarEdicao(AAn.Toks[vIfTok].Inicio, AAn.Toks[vTRs[1].FimStmt].Fim - AAn.Toks[vIfTok].Inicio, '');
        end;
        // the triggers in the statements consumed are not to be disabled any more
        if Length(vTRs) = 2 then
          for k := vIfTok to vTRs[1].FimStmt do
            vCons.Add(Pointer(PtrInt(k)));
        for k := vH.Ini to vH.FimStmt do
          vCons.Add(Pointer(PtrInt(k)));
        for k := vP.Ini to vP.FimStmt do
          vCons.Add(Pointer(PtrInt(k)));
        for vNT := 0 to High(vTRs) do
          for k := vTRs[vNT].Ini to vTRs[vNT].FimStmt do
            vCons.Add(Pointer(PtrInt(k)));
        Inc(vMesclas);
        AddFeito(AContexto, ARegra, AAn, vH.Ini,
          PreencherMarcas(rsCodRenomeado, ['de', vDonoTxt + '.Host/Port/TypeRequest',
            'para', vDonoTxt + '.BaseURL']));
      end;
      for q := 0 to vCons.Count - 1 do
        GEcoLidos.Add(vCons[q]);
      for q := vTrig.Count - 1 downto 0 do
        if vCons.IndexOf(vTrig[q]) >= 0 then
          vTrig.Delete(q)
        else if EnderecoDoCliente(AAn, PtrInt(vTrig[q])) then
        begin
          vTrig.Delete(q);
          vJaFeito := True;
        end;
    finally
      vCons.Free;
      vDonos.Free;
    end;
    SetLength(vIniStmt, 0);
    SetLength(vFimStmts, 0);
    for q := 0 to vTrig.Count - 1 do
    begin
      k := PtrInt(vTrig[q]);
      // already inside a statement taken: it goes with it
      vB := 0;
      while vB < Length(vIniStmt) do
      begin
        if (k >= vIniStmt[vB]) and (k <= vFimStmts[vB]) then
          Break;
        Inc(vB);
      end;
      if vB < Length(vIniStmt) then
        Continue;
      // the statement that starts at k (a trigger is the head of an assignment target)
      vA := k;
      // k may sit in the head of the statement or in the head of an `if` branch
      vPv := AAn.Toks.Anterior(k);
      vB := -1;
      if (vPv >= 0) and (AAn.EhPal(vPv, 'then') or AAn.EhPal(vPv, 'else')) then
      begin
        // climb to the `if` statement
        vB := vPv;
        while (vB > AIni) and not (AAn.EhPal(vB, 'if') and AAn.ComandoSimples(vB)) do
          vB := AAn.Toks.Anterior(vB);
        if not AAn.EhPal(vB, 'if') then
          begin DbgInstr(3, AAn, AIni); Exit; end;
        vA := vB;
      end
      else if not AAn.ComandoSimples(k) then
        begin DbgInstr(4, AAn, k); Exit; end;
      if (vA <= AIni) or (vA > AFimRot) then
        begin DbgInstr(5, AAn, AIni); Exit; end;
      if vTodas.IndexOf(Pointer(PtrInt(vA))) >= 0 then
        Continue;
      if JaDesativado(AArq, AAn.Toks[vA].Inicio) then
      begin
        vJaFeito := True;
        Continue;
      end;
      if not InstrucaoIsolada(AAn, vA, vFimStmt, vAtr) then
        begin DbgInstr(6, AAn, vA); Exit; end;
      // every assignment of the statement must be one of the triggers
      for vB := 0 to vAtr.Count - 1 do
        if vTrig.IndexOf(vAtr[vB]) < 0 then
          begin DbgInstr(7, AAn, vA); Exit; end;
      vTodas.Add(Pointer(PtrInt(vA)));
      vTot := Length(vIniStmt);
      SetLength(vIniStmt, vTot + 1);
      SetLength(vFimStmts, vTot + 1);
      vIniStmt[vTot] := vA;
      vFimStmts[vTot] := vFimStmt;
      // the assigned value must not be read in the rest of the routine
      for vB := 0 to vAtr.Count - 1 do
      begin
        vId := PtrInt(vAtr[vB]);
        vDes := '';
        vFimTok := vId;
        while (vFimTok >= 0) and (vFimTok < AAn.Toks.Count) and (AAn.EhId(vFimTok) or AAn.EhSimb(vFimTok, '.')) do
        begin
          vDes := vDes + LowerCase(AAn.Fatia(vFimTok, vFimTok));
          vFimTok := AAn.Toks.Proximo(vFimTok);
        end;
        // occurrences of the same designator outside this statement (a call
        // statement has no value to protect)
        if not AAn.EhSimb(vFimTok, ':=') then
          Continue;
        for k := AIni to AFimRot do
        begin
          if (k >= vId) and (k <= vFimStmt) then
            Continue;
          if EmConsumido(k) or (GEcoLidos.IndexOf(Pointer(PtrInt(k))) >= 0) then
            Continue;
          if not AAn.EhId(k) then
            Continue;
          if (AAn.Toks.Anterior(k) >= 0) and AAn.EhSimb(AAn.Toks.Anterior(k), '.') then
            Continue;
          vTexto := '';
          vFimTok := k;
          while (vFimTok >= 0) and (vFimTok < AAn.Toks.Count) and (AAn.EhId(vFimTok) or AAn.EhSimb(vFimTok, '.')) do
          begin
            vTexto := vTexto + LowerCase(AAn.Fatia(vFimTok, vFimTok));
            vFimTok := AAn.Toks.Proximo(vFimTok);
            if (vFimTok < 0) or (vFimTok >= AAn.Toks.Count) then
              Break;
          end;
          if (vTexto = vDes) and not ((vFimTok >= 0) and (vFimTok < AAn.Toks.Count) and AAn.EhSimb(vFimTok, ':=')) then
          begin
            // a read inside a statement that is itself being disabled needs no protection
            vEcoJ := k;
            while (AAn.Toks.Anterior(vEcoJ) > AIni) and not (AAn.EhSimb(AAn.Toks.Anterior(vEcoJ), ';') or
                  AAn.EhPal(AAn.Toks.Anterior(vEcoJ), 'begin') or AAn.EhPal(AAn.Toks.Anterior(vEcoJ), 'then') or
                  AAn.EhPal(AAn.Toks.Anterior(vEcoJ), 'else') or AAn.EhPal(AAn.Toks.Anterior(vEcoJ), 'do')) do
              vEcoJ := AAn.Toks.Anterior(vEcoJ);
            if vTrig.IndexOf(Pointer(PtrInt(vEcoJ))) >= 0 then
              Continue;
          end;
          if (vTexto = vDes) and not ((vFimTok >= 0) and (vFimTok < AAn.Toks.Count) and AAn.EhSimb(vFimTok, ':=')) then
            begin DbgInstr(9, AAn, k); if GetEnvironmentVariable('RALMIG_DEBUG') <> '' then Writeln(ErrOutput, '  LIDO-DEPOIS ', vDes, ' L', AAn.Linha(vId)); Exit; end; // the value is read afterwards
        end;
      end;
    end;
    // all clear: write the edits
    for q := 0 to Length(vIniStmt) - 1 do
    begin
      vA := vIniStmt[q];
      vFimStmt := vFimStmts[q];
      vPv := AAn.Toks.Proximo(vFimStmt);
      if (vPv >= 0) and (vPv < AAn.Toks.Count) and AAn.EhSimb(vPv, ';') then
        vFimStmt := vPv;
      vMarcas := Marcas(['nome', AAn.Fatia(vA, vA),
        'trecho', AAn.Fatia(vA, AAn.FimDoComando(vA))]);
      AArq.Texto.AdicionarEdicao(AAn.Toks[vA].Inicio, 0, '{$IFDEF RALMIG_RDW}' + #10);
      AArq.Texto.AdicionarEdicao(AAn.Toks[vFimStmt].Fim, 0, #10 + '{$ENDIF}');
      AddManual(AContexto, ARegra, AAn, vA, vMarcas, ARegra.Param('trecho'), rsCodSemTexto, False, '-instrucao');
    end;
    for q := 0 to High(vEdPos) do
      AArq.Texto.AdicionarEdicao(vEdPos[q], vEdLen[q], vEdTxt[q]);
    Result := (Length(vIniStmt) > 0) or (vMesclas > 0) or vJaFeito;
  finally
    vTodas.Free;
    vSeen.Free;
    vOk.Free;
    vAtr.Free;
    vStarts.Free;
    vTrig.Free;
  end;
end;

type
  /// the edits a client-event conversion plans (written only when the whole
  /// method is understood)
  TPlanoEvento = record
    Pos, Len: array of integer;
    Txt: array of string;
    Feitos: array of string;
    FeitoTok: array of integer;
    ConsIni, ConsFim: array of integer;
    UsaResp: boolean;
    Assincrono: boolean;
    UsaDataSet: boolean;
  end;

procedure PlanoEdicao(var P: TPlanoEvento; APos, ALen: integer; const ATxt: string);
var
  n: integer;
begin
  n := Length(P.Pos);
  SetLength(P.Pos, n + 1);
  SetLength(P.Len, n + 1);
  SetLength(P.Txt, n + 1);
  P.Pos[n] := APos;
  P.Len[n] := ALen;
  P.Txt[n] := ATxt;
end;

procedure PlanoConsumo(var P: TPlanoEvento; AIni, AFim: integer);
var
  n: integer;
begin
  n := Length(P.ConsIni);
  SetLength(P.ConsIni, n + 1);
  SetLength(P.ConsFim, n + 1);
  P.ConsIni[n] := AIni;
  P.ConsFim[n] := AFim;
end;

procedure PlanoFeito(var P: TPlanoEvento; ATok: integer; const ATxt: string);
var
  n: integer;
begin
  n := Length(P.Feitos);
  SetLength(P.Feitos, n + 1);
  SetLength(P.FeitoTok, n + 1);
  P.Feitos[n] := ATxt;
  P.FeitoTok[n] := ATok;
end;

procedure DbgEvento(const AMsg: string; AAn: TAnalise; ATok: integer);
begin
  if GetEnvironmentVariable('RALMIG_DEBUG') <> '' then
    Writeln(ErrOutput, 'EVENTO-FALHA ', AMsg, ' :: ', AAn.Fatia(ATok, AAn.Toks.Proximo(AAn.Toks.Proximo(AAn.Toks.Proximo(ATok)))), ' L', AAn.Linha(ATok));
end;

/// The last token of the statement that starts at ATok, compound ones included and
/// without the `;`; -1 when it is not understood
function FimDaInstrucao(AAn: TAnalise; ATok: integer): integer;
var
  k, d: integer;

  /// The statement after the word APal of the one that starts at ATok
  function Depois(const APal: string): integer;
  var
    q: integer;
  begin
    Result := -1;
    q := AAn.Toks.Proximo(ATok);
    while (q >= 0) and (q < AAn.Toks.Count) do
    begin
      if AAn.EhPal(q, APal) then
        Exit(FimDaInstrucao(AAn, AAn.Toks.Proximo(q)));
      if AAn.EhSimb(q, ';') then
        Exit;
      q := AAn.Toks.Proximo(q);
    end;
  end;

begin
  Result := -1;
  if ATok < 0 then
    Exit;
  if AAn.EhPal(ATok, 'begin') or AAn.EhPal(ATok, 'try') or AAn.EhPal(ATok, 'case') then
  begin
    d := 0;
    k := ATok;
    while (k >= 0) and (k < AAn.Toks.Count) do
    begin
      if AAn.EhPal(k, 'begin') or AAn.EhPal(k, 'try') or AAn.EhPal(k, 'case') or AAn.EhPal(k, 'asm') then
        Inc(d)
      else if AAn.EhPal(k, 'end') then
      begin
        Dec(d);
        if d = 0 then
          Exit(k);
      end;
      k := AAn.Toks.Proximo(k);
    end;
  end
  else if AAn.EhPal(ATok, 'if') then
  begin
    Result := Depois('then');
    if (Result >= 0) and AAn.EhPal(AAn.Toks.Proximo(Result), 'else') then
      Result := FimDaInstrucao(AAn, AAn.Toks.Proximo(AAn.Toks.Proximo(Result)));
  end
  else if AAn.EhPal(ATok, 'for') or AAn.EhPal(ATok, 'while') or AAn.EhPal(ATok, 'with') then
    Result := Depois('do')
  else if not AAn.EhPal(ATok, 'repeat') then
    Result := AAn.FimDoComando(ATok);
end;

/// The client-side ways of the other framework to call a server event
/// (`Events.CreateDWParams`, `Events.SendEvent`, reads and writes of the params
/// object) turned into calls on the RAL client, in one method. False, with
/// nothing planned, when anything in the method is not understood.
function PlanejarEventoCliente(AContexto: TContextoMigracao; AAn: TAnalise;
  AIni, AFimRot: integer; out P: TPlanoEvento): boolean;
const
  CVerbosOk = ',sepost,seput,sepatch,seget,sedelete,';
var
  k, vBegin, vVar, vFirstSend, j, vAbre, vFecha, vSemi, vFimStmt, vA, vN, vPonto, vMembro, vAbreIdx, vFechaIdx, vPos: integer;
  vEvento, vCli, vPar, vErr, vNat, vRota, vVerbo, vMet, vMem, vResp, vNomeVar: string;
  vArgIni, vArgFim: array of integer;
  vDepth, vAsync, vAntes: integer;
  vEhAsync, vPrimeiro, vAchouDecl: boolean;
  vTxt, vRDWData: string;
  vCons, vExtra: integer;

  function ArgsDe(AAbre, AFecha: integer): integer;
  var
    t, d, ini: integer;
  begin
    SetLength(vArgIni, 0);
    SetLength(vArgFim, 0);
    d := 0;
    ini := AAn.Toks.Proximo(AAbre);
    t := ini;
    while (t >= 0) and (t < AFecha) do
    begin
      if AAn.EhSimb(t, '(') or AAn.EhSimb(t, '[') then
        Inc(d)
      else if AAn.EhSimb(t, ')') or AAn.EhSimb(t, ']') then
        Dec(d)
      else if (d = 0) and AAn.EhSimb(t, ',') then
      begin
        SetLength(vArgIni, Length(vArgIni) + 1);
        SetLength(vArgFim, Length(vArgFim) + 1);
        vArgIni[High(vArgIni)] := ini;
        vArgFim[High(vArgIni)] := AAn.Toks.Anterior(t);
        ini := AAn.Toks.Proximo(t);
      end;
      t := AAn.Toks.Proximo(t);
    end;
    if ini < AFecha then
    begin
      SetLength(vArgIni, Length(vArgIni) + 1);
      SetLength(vArgFim, Length(vArgFim) + 1);
      vArgIni[High(vArgIni)] := ini;
      vArgFim[High(vArgIni)] := AAn.Toks.Anterior(AFecha);
    end;
    Result := Length(vArgIni);
  end;

  /// Takes the statement or declaration out, with its line when nothing else is there
  procedure Tirar(AIni2, AFim2: integer);
  var
    vBytes: string;
    vDe, vAte: integer;
  begin
    vBytes := AAn.Texto.Bytes;
    vDe := AAn.Toks[AIni2].Inicio;
    vAte := AAn.Toks[AFim2].Fim;
    while (vDe > 1) and (vBytes[vDe - 1] in [' ', #9]) do
      Dec(vDe);
    while (vAte <= Length(vBytes)) and (vBytes[vAte] in [' ', #9, #13]) do
      Inc(vAte);
    if (vDe > 1) and (vBytes[vDe - 1] = #10) and (vAte <= Length(vBytes)) and (vBytes[vAte] = #10) then
      PlanoEdicao(P, vDe, vAte + 1 - vDe, '')
    else
      PlanoEdicao(P, AAn.Toks[AIni2].Inicio, AAn.Toks[AFim2].Fim - AAn.Toks[AIni2].Inicio, '');
  end;

  /// The test of the params against nil that starts at t, `P = nil`, `P <> nil` or
  /// Assigned(P); its last token, or -1. ASempre: what it gives now that they always exist
  function TesteDeNulo(t: integer; out ASempre: boolean): integer;
  var
    vOp, vNil: integer;
  begin
    Result := -1;
    ASempre := True;
    if AAn.IdIs(t, 'Assigned') then
    begin
      vOp := AAn.Toks.Proximo(t);
      if AAn.EhSimb(vOp, '(') and AAn.IdIs(AAn.Toks.Proximo(vOp), vPar) and
         AAn.EhSimb(AAn.Toks.Proximo(AAn.Toks.Proximo(vOp)), ')') then
        Result := AAn.Toks.Proximo(AAn.Toks.Proximo(vOp));
      Exit;
    end;
    if not AAn.IdIs(t, vPar) then
      Exit;
    vOp := AAn.Toks.Proximo(t);
    vNil := AAn.Toks.Proximo(vOp);
    if (AAn.EhSimb(vOp, '=') or AAn.EhSimb(vOp, '<>')) and (AAn.IdIs(vNil, 'nil') or AAn.EhPal(vNil, 'nil')) then
    begin
      ASempre := AAn.EhSimb(vOp, '<>');
      Result := vNil;
    end;
  end;

  /// The param between vAbreIdx and vFechaIdx: of the answer after the first call, of the
  /// request before it
  function Lido: string;
  begin
    Result := IndiceDoParametro(AAn, AAn.Toks.Proximo(vAbreIdx), AAn.Toks.Anterior(vFechaIdx));
    if k > vFirstSend then
      Result := 'RDWParam(' + vResp + ', ' + Result + ')'
    else
      Result := vCli + '.Request.Params.Get[' + Result + ']';
  end;

  function SoUmId(i: integer): string;
  begin
    Result := '';
    if (vArgIni[i] = vArgFim[i]) and AAn.EhId(vArgIni[i]) then
      Result := AAn.N(vArgIni[i]);
  end;

  /// the statement starting at s, with its `;`
  function FimComPontoVirgula(s: integer): integer;
  var
    e: integer;
  begin
    e := AAn.FimDoComando(s);
    Result := AAn.Toks.Proximo(e);
    if (Result < 0) or (Result >= AAn.Toks.Count) or not AAn.EhSimb(Result, ';') then
      Result := -1;
  end;

begin
  Result := False;
  SetLength(P.Pos, 0);
  SetLength(P.ConsIni, 0);
  SetLength(P.Feitos, 0);
  P.UsaResp := False;
  P.Assincrono := False;
  P.UsaDataSet := False;
  vResp := 'vRALResposta';
  vCli := '';
  vPar := '';
  vErr := '';
  vFirstSend := -1;
  // the body's `begin`; no nested routine
  vBegin := -1;
  k := AAn.Toks.Proximo(AIni);
  while (k >= 0) and (k <= AFimRot) do
  begin
    if AAn.EhPal(k, 'begin') then
    begin
      vBegin := k;
      Break;
    end;
    if AAn.EhPal(k, 'procedure') or AAn.EhPal(k, 'function') then
      Exit;
    k := AAn.Toks.Proximo(k);
  end;
  if vBegin < 0 then
    Exit;
  // every SendEvent of the method
  k := vBegin;
  while (k >= 0) and (k <= AFimRot) do
  begin
    if AAn.EhId(k) and not AAn.EhSimb(AAn.Toks.Anterior(k), '.') and
       (GEventosCliente.IndexOfName(AAn.N(k)) >= 0) then
    begin
      vPonto := AAn.Toks.Proximo(k);
      vMembro := AAn.Toks.Proximo(vPonto);
      if AAn.EhSimb(vPonto, '.') and AAn.IdIs(vMembro, 'SendEvent') and
         AAn.EhSimb(AAn.Toks.Proximo(vMembro), '(') then
      begin
        if vFirstSend < 0 then
          vFirstSend := k;
        vEvento := AAn.N(k);
        vAbre := AAn.Toks.Proximo(vMembro);
        vFecha := AAn.Fecha(vAbre);
        vN := ArgsDe(vAbre, vFecha);
        if (vN < 3) or (vN > 6) then
          begin DbgEvento('SendEvent com ' + IntToStr(vN) + ' argumentos', AAn, k); Exit; end;
        // the name, a literal or an expression, under the route of the module
        vRota := AAn.Fatia(vArgIni[0], vArgFim[0]);
        if GEventosRota.Values[vEvento] <> '' then
        begin
          if (vArgIni[0] = vArgFim[0]) and (vRota[1] = '''') then
            vRota := '''' + GEventosRota.Values[vEvento] + '/' + Copy(vRota, 2, MaxInt)
          else
            vRota := '''' + GEventosRota.Values[vEvento] + '/'' + ' + vRota;
        end;
        vNomeVar := SoUmId(1);
        if vNomeVar = '' then
          begin DbgEvento('parametros do evento nao e uma variavel', AAn, k); Exit; end;
        if (vPar <> '') and not SameText(vPar, vNomeVar) then
          begin DbgEvento('duas variaveis de parametros', AAn, k); Exit; end;
        vPar := vNomeVar;
        vNomeVar := SoUmId(2);
        if vNomeVar = '' then
          begin DbgEvento('erro nao e uma variavel', AAn, k); Exit; end;
        vErr := vNomeVar;
        vNat := '';
        vVerbo := 'sepost';
        if vN = 3 then
          // the event type left out is sePOST
        else if SameText(Copy(SoUmId(3), 1, 2), 'se') and (SoUmId(3) <> '') and
           (Pos(',' + LowerCase(SoUmId(3)) + ',', ',sepost,seput,sepatch,seget,sedelete,') > 0) then
          vVerbo := LowerCase(SoUmId(3))
        else
        begin
          vNat := SoUmId(3);
          if vNat = '' then
            begin DbgEvento('resultado nativo nao e uma variavel', AAn, k); Exit; end;
          if vN >= 5 then
          begin
            vVerbo := LowerCase(SoUmId(4));
            if Copy(vVerbo, 1, 2) <> 'se' then
              begin DbgEvento('verbo nao e literal', AAn, k); Exit; end;
          end;
        end;
        // where the asynchronous flag is, after the event type
        vExtra := 4;
        if vNat <> '' then
          vExtra := 5;
        if vN > vExtra + 1 then
          begin DbgEvento('SendEvent com argumentos demais', AAn, k); Exit; end;
        if Pos(',' + vVerbo + ',', CVerbosOk) = 0 then
          begin DbgEvento('verbo sem corpo', AAn, k); Exit; end;
        vEhAsync := False;
        if vN > vExtra then
        begin
          if (vArgIni[vExtra] <> vArgFim[vExtra]) or not (AAn.IdIs(vArgIni[vExtra], 'True') or AAn.IdIs(vArgIni[vExtra], 'False')) then
            begin DbgEvento('assincrono nao e literal', AAn, k); Exit; end;
          vEhAsync := AAn.IdIs(vArgIni[vExtra], 'True');
        end;
        if (vCli <> '') and not SameText(vCli, GEventosCliente.Values[vEvento]) then
          begin DbgEvento('dois clientes', AAn, k); Exit; end;
        vCli := GEventosCliente.Values[vEvento];
        vMet := '';
        if vVerbo <> 'sepost' then
          vMet := ', am' + UpperCase(Copy(vVerbo, 3, MaxInt));
        if vEhAsync then
        begin
          // nobody waits for the answer: only as a statement
          vSemi := FimComPontoVirgula(k);
          if (vSemi < 0) or not AAn.ComandoSimples(k) or (AAn.FimDoComando(k) <> vFecha) then
            begin DbgEvento('SendEvent assincrono dentro de uma expressao', AAn, k); Exit; end;
          P.Assincrono := True;
          vTxt := 'begin' + #10 + '  ' + vErr + ' := '''';' + #10 + '  RDWSendEventAsync(' + vCli + ', ' + vRota + vMet + ');' + #10 + 'end;';
          vTxt := StringReplace(vTxt, #10, #10 + AAn.Texto.Indentacao(AAn.Linha(k)), [rfReplaceAll]);
        end
        else
        begin
          P.UsaResp := True;
          vSemi := vFecha;
          vTxt := 'RDWSendEvent(' + vCli + ', ' + vRota + ', ' + vResp + ', ' + vErr + IfThen(vNat <> '', ', ' + vNat, '') + vMet + ')';
        end;
        PlanoEdicao(P, AAn.Toks[k].Inicio, AAn.Toks[vSemi].Fim - AAn.Toks[k].Inicio, vTxt);
        PlanoConsumo(P, k, vSemi);
        PlanoFeito(P, k, PreencherMarcas(rsCodRenomeado, ['de', vEvento + '.SendEvent(' + AAn.Fatia(vArgIni[0], vArgFim[0]) + ', ...)',
          'para', 'RDWSendEvent(' + vCli + ', ' + vRota + ', ...)']));
        k := vSemi;
      end;
    end;
    k := AAn.Toks.Proximo(k);
  end;
  if vFirstSend < 0 then
    Exit;
  // the declaration of the params variable goes; the response variable comes
  vAchouDecl := False;
  k := AAn.Toks.Proximo(AIni);
  while (k >= 0) and (k < vBegin) do
  begin
    if AAn.EhId(k) and SameText(AAn.N(k), vPar) and AAn.EhSimb(AAn.Toks.Proximo(k), ':') and
       not AAn.EhSimb(AAn.Toks.Anterior(k), ',') then
    begin
      vSemi := AAn.Toks.Proximo(k);
      while (vSemi >= 0) and (vSemi < vBegin) and not AAn.EhSimb(vSemi, ';') do
        vSemi := AAn.Toks.Proximo(vSemi);
      if (vSemi < 0) or (vSemi >= vBegin) then
        Exit;
      Tirar(k, vSemi);
      PlanoConsumo(P, k, vSemi);
      vAchouDecl := True;
      Break;
    end;
    k := AAn.Toks.Proximo(k);
  end;
  if not vAchouDecl then
    begin DbgEvento('declaracao de ' + vPar + ' nao achada', AAn, AIni); Exit; end;
  // the rest of the method: every use of the params variable, the events object, BinaryRequest
  k := vBegin;
  while (k >= 0) and (k <= AFimRot) do
  begin
    // already taken (a SendEvent statement)
    vCons := -1;
    for j := 0 to High(P.ConsIni) do
      if (k >= P.ConsIni[j]) and (k <= P.ConsFim[j]) then
        vCons := P.ConsFim[j];
    if vCons >= 0 then
    begin
      k := AAn.Toks.Proximo(vCons);
      Continue;
    end;
    // if P = nil then ...: the params always exist now
    if AAn.EhPal(k, 'if') then
    begin
      j := TesteDeNulo(AAn.Toks.Proximo(k), vPrimeiro);
      if (j >= 0) and not vPrimeiro and AAn.EhPal(AAn.Toks.Proximo(j), 'then') and AAn.ComandoSimples(k) then
      begin
        vSemi := FimDaInstrucao(AAn, AAn.Toks.Proximo(AAn.Toks.Proximo(j)));
        if vSemi >= 0 then
          vSemi := AAn.Toks.Proximo(vSemi);
        // with an else the test stays, as a constant
        if (vSemi >= 0) and AAn.EhSimb(vSemi, ';') then
        begin
          PlanoFeito(P, k, PreencherMarcas(rsCodSemEfeito, ['nome', AAn.Fatia(k, AAn.Toks.Proximo(j))]));
          Tirar(k, vSemi);
          PlanoConsumo(P, k, vSemi);
          k := AAn.Toks.Proximo(vSemi);
          Continue;
        end;
      end;
    end;
    if AAn.EhId(k) and not AAn.EhSimb(AAn.Toks.Anterior(k), '.') then
    begin
      j := TesteDeNulo(k, vPrimeiro);
      if j >= 0 then
      begin
        PlanoEdicao(P, AAn.Toks[k].Inicio, AAn.Toks[j].Fim - AAn.Toks[k].Inicio, IfThen(vPrimeiro, 'True', 'False'));
        PlanoConsumo(P, k, j);
        k := j;
      end
      // Events.CreateDWParams('name', P)
      else if (GEventosCliente.IndexOfName(AAn.N(k)) >= 0) and
         AAn.EhSimb(AAn.Toks.Proximo(k), '.') and
         AAn.IdIs(AAn.Toks.Proximo(AAn.Toks.Proximo(k)), 'CreateDWParams') then
      begin
        vSemi := FimComPontoVirgula(k);
        if (vSemi < 0) or not AAn.ComandoSimples(k) then
          begin DbgEvento('CreateDWParams', AAn, k); Exit; end;
        PlanoEdicao(P, AAn.Toks[k].Inicio, AAn.Toks[vSemi].Fim - AAn.Toks[k].Inicio,
          vCli + '.Request.Params.ClearParams(rpkBODY);');
        PlanoConsumo(P, k, vSemi);
        PlanoFeito(P, k, PreencherMarcas(rsCodRenomeado, ['de', AAn.N(k) + '.CreateDWParams(...)',
          'para', vCli + '.Request.Params.ClearParams(rpkBODY)']));
        k := vSemi;
      end
      // the client's BinaryRequest (read): RAL has only the binary form
      else if SameText(AAn.N(k), vCli) and AAn.EhSimb(AAn.Toks.Proximo(k), '.') and
        AAn.IdIs(AAn.Toks.Proximo(AAn.Toks.Proximo(k)), 'BinaryRequest') and
        not AAn.EhSimb(AAn.Toks.Proximo(AAn.Toks.Proximo(AAn.Toks.Proximo(k))), ':=') then
      begin
        vMembro := AAn.Toks.Proximo(AAn.Toks.Proximo(k));
        PlanoEdicao(P, AAn.Toks[k].Inicio, AAn.Toks[vMembro].Fim - AAn.Toks[k].Inicio, 'True');
        PlanoConsumo(P, k, vMembro);
        PlanoFeito(P, k, PreencherMarcas(rsCodRenomeado, ['de', AAn.N(k) + '.BinaryRequest',
          'para', 'True (RAL sends params the one way)']));
        k := vMembro;
      end
      // FreeAndNil(P);
      else if SameText(AAn.N(k), 'FreeAndNil') and AAn.EhSimb(AAn.Toks.Proximo(k), '(') and
        AAn.IdIs(AAn.Toks.Proximo(AAn.Toks.Proximo(k)), vPar) then
      begin
        vSemi := FimComPontoVirgula(k);
        if (vSemi < 0) or not AAn.ComandoSimples(k) then
          begin DbgEvento('FreeAndNil(P)', AAn, k); Exit; end;
        Tirar(k, vSemi);
        PlanoConsumo(P, k, vSemi);
        k := vSemi;
      end
      else if SameText(AAn.N(k), vPar) then
      begin
        vPonto := AAn.Toks.Proximo(k);
        // P := Nil;
        if AAn.EhSimb(vPonto, ':=') and (AAn.IdIs(AAn.Toks.Proximo(vPonto), 'nil') or AAn.EhPal(AAn.Toks.Proximo(vPonto), 'nil')) then
        begin
          vSemi := FimComPontoVirgula(k);
          if (vSemi < 0) or not AAn.ComandoSimples(k) then
            begin DbgEvento('P := nil', AAn, k); Exit; end;
          Tirar(k, vSemi);
          PlanoConsumo(P, k, vSemi);
          k := vSemi;
        end
        // P.Free;
        else if AAn.EhSimb(vPonto, '.') and (AAn.IdIs(AAn.Toks.Proximo(vPonto), 'Free') or
          AAn.IdIs(AAn.Toks.Proximo(vPonto), 'DisposeOf')) then
        begin
          vSemi := FimComPontoVirgula(k);
          if (vSemi < 0) or not AAn.ComandoSimples(k) then
            begin DbgEvento('P.Free', AAn, k); Exit; end;
          Tirar(k, vSemi);
          PlanoConsumo(P, k, vSemi);
          k := vSemi;
        end
        // P.ItemsString['x']...
        else if AAn.EhSimb(vPonto, '.') and AAn.IdIs(AAn.Toks.Proximo(vPonto), 'ItemsString') and
          AAn.EhSimb(AAn.Toks.Proximo(AAn.Toks.Proximo(vPonto)), '[') then
        begin
          vMembro := AAn.Toks.Proximo(vPonto);
          vAbreIdx := AAn.Toks.Proximo(vMembro);
          vFechaIdx := AAn.Fecha(vAbreIdx);
          vPos := AAn.Toks.Proximo(vFechaIdx);
          // P.ItemsString['x'] alone, read: a test against nil
          if (vPos >= 0) and not AAn.EhSimb(vPos, '.') then
          begin
            if AAn.EhSimb(vPos, ':=') then
              begin DbgEvento('ItemsString solto', AAn, k); Exit; end;
            PlanoEdicao(P, AAn.Toks[k].Inicio, AAn.Toks[vFechaIdx].Fim - AAn.Toks[k].Inicio, Lido);
            PlanoConsumo(P, k, vFechaIdx);
            k := vFechaIdx;
          end
          else if AAn.EhSimb(vPos, '.') and AAn.EhId(AAn.Toks.Proximo(vPos)) then
          begin
            vMem := AAn.N(AAn.Toks.Proximo(vPos));
            vA := AAn.Toks.Proximo(AAn.Toks.Proximo(vPos));
            if AAn.EhSimb(vA, ':=') and
               (Pos(',' + LowerCase(vMem) + ',', ',asstring,asinteger,asboolean,asfloat,asdatetime,aslargeint,ascurrency,aswidestring,') > 0) then
            begin
              // request param write
              vFimStmt := AAn.FimDoComando(vA);
              if not AAn.ComecaComando(k) then
                begin DbgEvento('escrita de parametro fora de comando simples', AAn, k); Exit; end;
              PlanoEdicao(P, AAn.Toks[k].Inicio, AAn.Toks[vA].Fim - AAn.Toks[k].Inicio,
                vCli + '.Request.Params.AddParam(' + IndiceDoParametro(AAn, AAn.Toks.Proximo(vAbreIdx), AAn.Toks.Anterior(vFechaIdx)) + ',' +
                IfThen(ConversaoParaTexto(vMem, True) = '', '', ' ' + ConversaoParaTexto(vMem, True)));
              PlanoEdicao(P, AAn.Toks[vFimStmt].Fim, 0, ConversaoParaTexto(vMem, False) + ', rpkBODY)');
              PlanoConsumo(P, k, vFimStmt);
              PlanoFeito(P, k, PreencherMarcas(rsCodRenomeado, ['de', vPar + '.ItemsString[...].' + vMem + ' :=',
                'para', vCli + '.Request.Params.AddParam(...)']));
              k := vFimStmt;
            end
            // P.ItemsString['x'].LoadFromStream(S): the stream goes as the value
            else if SameText(vMem, 'LoadFromStream') and AAn.EhSimb(vA, '(') and AAn.ComecaComando(k) and
              (AAn.FimDoComando(k) = AAn.Fecha(vA)) then
            begin
              ArgsDe(vA, AAn.Fecha(vA));
              if Length(vArgIni) = 0 then
                begin DbgEvento('LoadFromStream', AAn, k); Exit; end;
              vFimStmt := AAn.Fecha(vA);
              PlanoEdicao(P, AAn.Toks[k].Inicio, AAn.Toks[vFimStmt].Fim - AAn.Toks[k].Inicio,
                vCli + '.Request.Params.AddParam(' + IndiceDoParametro(AAn, AAn.Toks.Proximo(vAbreIdx), AAn.Toks.Anterior(vFechaIdx)) + ', ' +
                AAn.Fatia(vArgIni[0], vArgFim[0]) + ', rpkBODY)');
              PlanoConsumo(P, k, vFimStmt);
              PlanoFeito(P, k, PreencherMarcas(rsCodRenomeado, ['de', vPar + '.ItemsString[...].LoadFromStream',
                'para', vCli + '.Request.Params.AddParam(...)']));
              k := vFimStmt;
            end
            // P.ItemsString['x'].LoadFromDataSet(D) and SaveToDataSet(D)
            else if (SameText(vMem, 'LoadFromDataSet') or SameText(vMem, 'SaveToDataSet')) and
              AAn.EhSimb(vA, '(') and AAn.ComecaComando(k) and (AAn.FimDoComando(k) = AAn.Fecha(vA)) and
              (ArgsDe(vA, AAn.Fecha(vA)) = 1) then
            begin
              vFimStmt := AAn.Fecha(vA);
              if SameText(vMem, 'LoadFromDataSet') then
                vTxt := 'RDWAddDataSet(' + vCli + '.Request.Params, ' +
                  IndiceDoParametro(AAn, AAn.Toks.Proximo(vAbreIdx), AAn.Toks.Anterior(vFechaIdx))
              else
                vTxt := 'RDWSaveToDataSet(' + Lido;
              PlanoEdicao(P, AAn.Toks[k].Inicio, AAn.Toks[vFimStmt].Fim - AAn.Toks[k].Inicio,
                vTxt + ', ' + AAn.Fatia(vArgIni[0], vArgFim[0]) + ')');
              P.UsaDataSet := True;
              PlanoConsumo(P, k, vFimStmt);
              PlanoFeito(P, k, PreencherMarcas(rsCodRenomeado, ['de', vPar + '.ItemsString[...].' + vMem,
                'para', IfThen(SameText(vMem, 'LoadFromDataSet'), 'RDWAddDataSet', 'RDWSaveToDataSet') +
                ' (RALMigRDWDataSet)']));
              k := vFimStmt;
            end
            // P.ItemsString['x'].SaveToStream(S), after the call
            else if SameText(vMem, 'SaveToStream') and AAn.EhSimb(vA, '(') and
              AAn.ComecaComando(k) and (AAn.FimDoComando(k) = AAn.Fecha(vA)) then
            begin
              ArgsDe(vA, AAn.Fecha(vA));
              if Length(vArgIni) = 0 then
                begin DbgEvento('SaveToStream', AAn, k); Exit; end;
              vFimStmt := AAn.Fecha(vA);
              PlanoEdicao(P, AAn.Toks[k].Inicio, AAn.Toks[vFimStmt].Fim - AAn.Toks[k].Inicio,
                'RDWSaveToStream(' + Lido + ', ' +
                AAn.Fatia(vArgIni[0], vArgFim[0]) + ')');
              PlanoConsumo(P, k, vFimStmt);
              PlanoFeito(P, k, PreencherMarcas(rsCodRenomeado, ['de', vPar + '.ItemsString[...].SaveToStream',
                'para', 'RDWSaveToStream(RDWParam(' + vResp + ', ...), ...)']));
              k := vFimStmt;
            end
            else if SameText(vMem, 'Clear') then
            begin
              vSemi := FimComPontoVirgula(k);
              if (vSemi < 0) or not AAn.ComandoSimples(k) then
                begin DbgEvento('Clear', AAn, k); Exit; end;
              // an empty param is no param
              Tirar(k, vSemi);
              PlanoConsumo(P, k, vSemi);
              k := vSemi;
            end
            else if not AAn.EhSimb(vA, ':=') and
              (Pos(',' + LowerCase(vMem) + ',', ',asstring,asinteger,asboolean,asfloat,asdatetime,aslargeint,ascurrency,aswidestring,asstream,value,isnull,isempty,') > 0) then
            begin
              vTxt := '';
              vRDWData := '';
              if SameText(vMem, 'AsFloat') or SameText(vMem, 'AsCurrency') then
                vTxt := 'AsDouble'
              else if SameText(vMem, 'AsLargeInt') then
                vTxt := 'AsInt64'
              else if SameText(vMem, 'IsNull') or SameText(vMem, 'IsEmpty') then
                vTxt := 'IsNilOrEmpty'
              else if SameText(vMem, 'AsWideString') then
                vTxt := 'AsString'
              else if SameText(vMem, 'Value') then
              begin
                // DateTimeToStr(x.Value): the value is a date
                vTxt := 'AsString';
                vAntes := AAn.Toks.Anterior(k);
                if AAn.EhSimb(vAntes, '(') and AAn.IdIs(AAn.Toks.Anterior(vAntes), 'DateTimeToStr') then
                  vTxt := 'AsDateTime';
              end;
              if SameText(vMem, 'AsDateTime') or (vTxt = 'AsDateTime') then
              begin
                vRDWData := 'RDWDateTime(';
                PlanoEdicao(P, AAn.Toks[vPos].Inicio, AAn.Toks[AAn.Toks.Proximo(vPos)].Fim - AAn.Toks[vPos].Inicio, ')');
              end
              else if vTxt <> '' then
                PlanoEdicao(P, AAn.Toks[AAn.Toks.Proximo(vPos)].Inicio, AAn.Toks[AAn.Toks.Proximo(vPos)].Tamanho, vTxt);
              PlanoEdicao(P, AAn.Toks[k].Inicio, AAn.Toks[vFechaIdx].Fim - AAn.Toks[k].Inicio, vRDWData + Lido);
              PlanoConsumo(P, k, AAn.Toks.Proximo(vPos));
              PlanoFeito(P, k, PreencherMarcas(rsCodRenomeado, ['de', vPar + '.ItemsString[...].' + vMem,
                'para', Lido]));
              k := AAn.Toks.Proximo(vPos);
            end
            else
              begin DbgEvento('uso de ' + vPar + '.ItemsString[...].' + vMem, AAn, k); Exit; end;
          end
          else
            begin DbgEvento('uso de ' + vPar + '.ItemsString', AAn, k); Exit; end;
        end
        else
          begin DbgEvento('uso de ' + vPar, AAn, k); Exit; end;
      end;
    end;
    k := AAn.Toks.Proximo(k);
  end;
  // response variable, nil to begin with and freed whatever happens
  if P.UsaResp then
  begin
    vVar := -1;
    k := AAn.Toks.Proximo(AIni);
    while (k >= 0) and (k < vBegin) do
    begin
      if AAn.EhPal(k, 'var') then
      begin
        vVar := k;
        Break;
      end;
      k := AAn.Toks.Proximo(k);
    end;
    if vVar >= 0 then
      PlanoEdicao(P, AAn.Toks[vVar].Fim, 0, #10 + '  ' + vResp + ': TRALResponse;')
    else
      PlanoEdicao(P, AAn.Toks[vBegin].Inicio, 0, 'var' + #10 + '  ' + vResp + ': TRALResponse;' + #10);
    PlanoEdicao(P, AAn.Toks[vBegin].Fim, 0, #10 + '  ' + vResp + ' := nil;' + #10 + '  try');
    PlanoEdicao(P, AAn.Toks[AFimRot].Inicio, 0, '  finally' + #10 + '    FreeAndNil(' + vResp + ');' + #10 + '  end;' + #10);
  end;
  Result := True;
end;

procedure AplicarPlanoEvento(AContexto: TContextoMigracao; ARegra: TRegraMigracao;
  AAn: TAnalise; AArq: TArquivoMigrado; const P: TPlanoEvento);
var
  q: integer;
  vParam: boolean;
begin
  vParam := P.UsaResp or P.Assincrono;
  for q := 0 to High(P.Pos) do
  begin
    AArq.Texto.AdicionarEdicao(P.Pos[q], P.Len[q], P.Txt[q]);
    vParam := vParam or (Pos('RDWParam(', P.Txt[q]) = 1) or (Pos('RDWDateTime(', P.Txt[q]) = 1) or (Pos('RDWSaveToStream(', P.Txt[q]) = 1);
  end;
  for q := 0 to High(P.Feitos) do
    AddFeito(AContexto, ARegra, AAn, P.FeitoTok[q], P.Feitos[q]);
  if vParam then
  begin
    UsesUmaVez(AArq.Texto, 'RALMigRDWJSON', suImplementation);
    GerarUnitDeApoio(AContexto, 'RALMigRDWJSON', AArq);
  end;
  if P.UsaDataSet then
    UsarUnitDeDataSet(AContexto, AArq);
  // the interface section of a form unit always has its uses clause
  if P.UsaResp then
  begin
    UsesUmaVez(AArq.Texto, 'RALResponse', suInterface);
    UsesUmaVez(AArq.Texto, 'RALTypes', suInterface);
  end;
  UsesUmaVez(AArq.Texto, 'RALParams', suInterface);
  GarantirSysUtils(AArq.Texto);
end;

type
  /// the client login conversion planned for one routine: edits and the ranges it settles
  TPlanoLogin = record
    Base: TPlanoEvento;
    /// The routine chooses or reads a token: RALMigRDWClientAuth has it
    Token: boolean;
  end;

{ The client side of the other framework's authentication choice, in one routine:
  `X.AuthenticationOptions.AuthorizationOption := rdwAONone|Basic`, its comparisons and the
  casts of the options become the RAL client's Authentication: nil, a TRALClientBasicAuth
  made when it is not one yet, or a TRALClientJWTAuth for Bearer and Token, by the unit
  RALMigRDWClientAuth. False, with nothing planned, when the routine does anything else with
  the options. }
function PlanejarLoginCliente(AAn: TAnalise; AIni, AFimRot: integer; out P: TPlanoLogin): boolean;
var
  k, vC, vC2, vFim, vThen, vLast, vAbre, vE, vP, vB, vD, c0, c1: integer;
  vDono, vSrc, vSrc2, vTxt: string;
  vTemMencao: boolean;
  vTipos: string;

  procedure Zerar;
  begin
    SetLength(P.Base.Pos, 0);
    SetLength(P.Base.Len, 0);
    SetLength(P.Base.Txt, 0);
    SetLength(P.Base.ConsIni, 0);
    SetLength(P.Base.ConsFim, 0);
    SetLength(P.Base.Feitos, 0);
    SetLength(P.Base.FeitoTok, 0);
    P.Token := False;
    P.Base.UsaResp := False;
    P.Base.Assincrono := False;
  end;

  function Cliente(T: integer; const AProp: string; out AUltimo: integer): string;
  var
    vDecl: TDecl;
    a, b, c: integer;
  begin
    Result := '';
    AUltimo := T;
    if (T < 0) or (T >= AAn.Toks.Count) or not AAn.EhId(T) then Exit;
    if (AAn.Toks.Anterior(T) >= 0) and AAn.EhSimb(AAn.Toks.Anterior(T), '.') then Exit;
    a := AAn.Toks.Proximo(T);
    if (a < 0) or (a >= AAn.Toks.Count) or not AAn.EhSimb(a, '.') then Exit;
    a := AAn.Toks.Proximo(a);
    if (a < 0) or (a >= AAn.Toks.Count) or not AAn.IdIs(a, 'AuthenticationOptions') then Exit;
    b := AAn.Toks.Proximo(a);
    if (b < 0) or (b >= AAn.Toks.Count) or not AAn.EhSimb(b, '.') then Exit;
    c := AAn.Toks.Proximo(b);
    if (c < 0) or (c >= AAn.Toks.Count) or not AAn.IdIs(c, AProp) then Exit;
    vDecl := AAn.CampoDe(vDono, AAn.Fatia(T, T));
    if vDecl = nil then Exit;
    if SameText(vDecl.Tipo, 'TRALClient') then
      Result := AAn.Fatia(T, T)
    else if SameText(vDecl.Tipo, 'TRALDBConnection') then
      Result := AAn.Fatia(T, T) + '.Client';
    AUltimo := c;
  end;

  function Enumerado(T: integer): string;
  begin
    Result := '';
    if (T < 0) or (T >= AAn.Toks.Count) then Exit;
    if AAn.IdIs(T, 'rdwAONone') then Result := 'none'
    else if AAn.IdIs(T, 'rdwAOBasic') then Result := 'basic'
    else if AAn.IdIs(T, 'rdwAOBearer') then Result := 'bearer'
    else if AAn.IdIs(T, 'rdwAOToken') then Result := 'token';
  end;

  /// The test that the client uses the choice AEnum, '' when it is not one
  function Teste(const AEnum: string): string;
  begin
    Result := '';
    if AEnum = 'none' then
      Result := vSrc + '.Authentication = nil'
    else if AEnum = 'basic' then
      Result := vSrc + '.Authentication is TRALClientBasicAuth'
    else if AEnum <> '' then
    begin
      Result := vSrc + '.Authentication is TRALClientJWTAuth';
      P.Token := True;
    end;
  end;

  procedure Substituir(AIni2, AFim2: integer; const ATexto: string);
  begin
    PlanoEdicao(P.Base, AAn.Toks[AIni2].Inicio, AAn.Toks[AFim2].Fim - AAn.Toks[AIni2].Inicio, ATexto);
    PlanoConsumo(P.Base, AIni2, AFim2);
  end;

  function Falha: boolean;
  begin
    Zerar;
    Result := False;
  end;

begin
  Result := False;
  Zerar;
  vDono := AAn.DonoDaRotina(AIni);
  k := AIni;
  while (k >= 0) and (k <= AFimRot) do
  begin
    // what an earlier run wrapped stays as it is
    if (GArqAtual <> nil) and DentroDeDesativado(GArqAtual, AAn.Toks[k].Inicio) then
    begin
      k := AAn.Toks.Proximo(k);
      Continue;
    end;
    // an `if` whose condition is the authentication choice
    if AAn.EhPal(k, 'if') then
    begin
      vThen := AAn.Toks.Proximo(k);
      vD := 0;
      while (vThen >= 0) and (vThen <= AFimRot) do
      begin
        if AAn.EhSimb(vThen, '(') or AAn.EhSimb(vThen, '[') then Inc(vD)
        else if AAn.EhSimb(vThen, ')') or AAn.EhSimb(vThen, ']') then Dec(vD)
        else if (vD = 0) and AAn.EhPal(vThen, 'then') then Break;
        vThen := AAn.Toks.Proximo(vThen);
      end;
      if (vThen < 0) or (vThen > AFimRot) or not AAn.EhPal(vThen, 'then') then
        Exit(Falha);
      c0 := AAn.Toks.Proximo(k);
      c1 := AAn.Toks.Anterior(vThen);
      vTemMencao := False;
      for vP := c0 to c1 do
        if AAn.IdIs(vP, 'AuthenticationOptions') then
          vTemMencao := True;
      if not vTemMencao then
      begin
        k := AAn.Toks.Proximo(k);
        Continue;
      end;
      vSrc := Cliente(c0, 'AuthorizationOption', vC);
      if vSrc = '' then
        Exit(Falha);
      vE := AAn.Toks.Proximo(vC);
      if AAn.EhSimb(vE, '=') then
      begin
        vAbre := AAn.Toks.Proximo(vE);
        if vAbre <> c1 then
          Exit(Falha);
        vTxt := Teste(Enumerado(vAbre));
        if vTxt = '' then
          Exit(Falha);
        vTxt := '(' + vTxt + ')';
      end
      else if AAn.IdIs(vE, 'in') or AAn.EhPal(vE, 'in') then
      begin
        vAbre := AAn.Toks.Proximo(vE);
        if (vAbre < 0) or not AAn.EhSimb(vAbre, '[') or (AAn.Fecha(vAbre) <> c1) then
          Exit(Falha);
        vP := AAn.Toks.Proximo(vAbre);
        vTxt := '';
        while (vP >= 0) and (vP < c1) do
        begin
          if AAn.EhId(vP) then
          begin
            vTipos := Teste(Enumerado(vP));
            if vTipos = '' then
              Exit(Falha);
            // Bearer and Token are the same login
            if Pos('(' + vTipos + ')', vTxt) = 0 then
              vTxt := vTxt + IfThen(vTxt <> '', ' or ', '') + '(' + vTipos + ')';
          end
          else if not AAn.EhSimb(vP, ',') then
            Exit(Falha);
          vP := AAn.Toks.Proximo(vP);
        end;
      end
      else
        Exit(Falha);
      if vTxt = '' then
        Exit(Falha);
      Substituir(c0, c1, vTxt);
      k := AAn.Toks.Proximo(vThen);
      Continue;
    end;
    // `X.AuthenticationOptions.AuthorizationOption := ...`
    vSrc := Cliente(k, 'AuthorizationOption', vC);
    if vSrc <> '' then
    begin
      vFim := AAn.Toks.Proximo(vC);
      if (vFim < 0) or not AAn.EhSimb(vFim, ':=') then
        Exit(Falha);
      vLast := AAn.FimDoComando(k);
      vAbre := AAn.Toks.Proximo(vFim);
      vTipos := Enumerado(vAbre);
      if (vAbre = vLast) and (vTipos = 'none') then
        vTxt := vSrc + '.Authentication := nil'
      else if (vAbre = vLast) and (vTipos = 'basic') then
        vTxt := 'if not (' + vSrc + '.Authentication is TRALClientBasicAuth) then ' + vSrc +
          '.Authentication := TRALClientBasicAuth.Create(Self)'
      else if (vAbre = vLast) and ((vTipos = 'bearer') or (vTipos = 'token')) then
      begin
        vTxt := 'RDWUseToken(' + vSrc + ')';
        P.Token := True;
      end
      else
      begin
        vSrc2 := Cliente(vAbre, 'AuthorizationOption', vC2);
        if (vSrc2 = '') or (vC2 <> vLast) then
          Exit(Falha);
        vTxt := vSrc + '.Authentication := ' + vSrc2 + '.Authentication';
      end;
      Substituir(k, vLast, vTxt);
      PlanoFeito(P.Base, k, AAn.Fatia(k, vLast) + ' -> ' + vTxt);
      k := AAn.Toks.Proximo(vLast);
      Continue;
    end;
    // `TRDWAuthOptionBasic(X.AuthenticationOptions.OptionParams)`, TRESTDWAuthOptionBasic in 2.1
    if (AAn.IdIs(k, 'TRDWAuthOptionBasic') or AAn.IdIs(k, 'TRESTDWAuthOptionBasic') or
       AAn.IdIs(k, 'TRALRESTDWAuthOptionBasic')) and AAn.EhSimb(AAn.Toks.Proximo(k), '(') then
    begin
      vAbre := AAn.Toks.Proximo(k);
      vSrc := Cliente(AAn.Toks.Proximo(vAbre), 'OptionParams', vC);
      if (vSrc <> '') and AAn.EhSimb(AAn.Toks.Proximo(vC), ')') then
      begin
        Substituir(k, AAn.Toks.Proximo(vC), 'TRALClientBasicAuth(' + vSrc + '.Authentication)');
        k := AAn.Toks.Proximo(AAn.Toks.Proximo(vC));
        Continue;
      end;
    end;
    // the options of Bearer and Token, by every name the class had
    if AAn.EhId(k) and AAn.EhSimb(AAn.Toks.Proximo(k), '(') and
       (Pos(',' + LowerCase(AAn.N(k)) + ',', ',trdwauthoptionbearerclient,trdwauthoptiontokenclient,' +
        'trestdwauthoptionbearerclient,trestdwauthoptiontokenclient,tralrestdwauthoptionbearer,') > 0) then
    begin
      vAbre := AAn.Toks.Proximo(k);
      vSrc := Cliente(AAn.Toks.Proximo(vAbre), 'OptionParams', vC);
      if (vSrc <> '') and AAn.EhSimb(AAn.Toks.Proximo(vC), ')') then
      begin
        Substituir(k, AAn.Toks.Proximo(vC), 'TRALClientJWTAuth(' + vSrc + '.Authentication)');
        P.Token := True;
        k := AAn.Toks.Proximo(AAn.Toks.Proximo(vC));
        Continue;
      end;
    end;
    // what the options of a token are written with: the unit keeps the names
    if P.Token and AAn.EhId(k) and (Pos(',' + LowerCase(AAn.N(k)) + ',', ',trdwtokentype,trdwtokenrequest,' +
       'trestdwtokentype,trestdwtokenrequest,rdwtheader,rdwtrequest,rdwts,rdwjwt,rdwpersonal,') > 0) then
      PlanoConsumo(P.Base, k, k);
    k := AAn.Toks.Proximo(k);
  end;
  Result := Length(P.Base.Pos) > 0;
end;

procedure AplicarPlanoLogin(AContexto: TContextoMigracao; ARegra: TRegraMigracao;
  AAn: TAnalise; AArq: TArquivoMigrado; const P: TPlanoLogin);
begin
  AplicarPlanoEvento(AContexto, ARegra, AAn, AArq, P.Base);
  UsesUmaVez(AArq.Texto, 'RALAuthentication', suInterface);
  if P.Token then
  begin
    UsesUmaVez(AArq.Texto, 'RALMigRDWClientAuth', suInterface);
    GerarUnitDeApoio(AContexto, 'RALMigRDWClientAuth', AArq);
  end;
end;

/// What in a routine keeps it from compiling on RAL: the first thing of the other
/// framework it names (a type, a constant, an object removed from the form, or a
/// member the RAL class does not have)
function MotivoDoMetodo(ARegra: TRegraMigracao; AContexto: TContextoMigracao;
  AAn: TAnalise; AIni, AFim: integer): string;
var
  k, vM: integer;
  vCol: TList;
begin
  Result := '';
  for k := AIni to AFim do
    if AAn.EhId(k) and not AAn.EhSimb(AAn.Toks.Anterior(k), '.') and
       (DoOutro(ARegra, 'tipos', AAn, k) or
        DoOutro(ARegra, 'identificadores', AAn, k) or
        TemNaLista(GObjetosRemovidos, AAn.Fatia(k, k))) then
      Exit(AAn.Fatia(k, k));
  vCol := TList.Create;
  try
    if UsaMembroAusente(ARegra, AContexto, AAn, AIni, AFim, vCol) and (vCol.Count > 0) then
    begin
      k := PtrInt(vCol[0]);
      vM := AAn.Toks.Proximo(AAn.Toks.Proximo(k));
      if (vM >= 0) and (vM < AAn.Toks.Count) then
        Exit(AAn.Fatia(k, vM));
    end;
  finally
    vCol.Free;
  end;
end;

function TAcaoMetodoDesativar.Aplicar(ARegra: TRegraMigracao;
  AContexto: TContextoMigracao): boolean;
var
  vArqs: TList;
  vImplTok, vDepth, vInt, i, j, vFecha, vFimRot, vFim, vPv, k, vHe: integer;
  vArq: TArquivoMigrado;
  vAn: TAnalise;
  vAchou, vProc, vPorTipo, vTemPlano: boolean;
  vPlano: TPlanoEvento;
  vLogin: TPlanoLogin;
  vTemLogin: boolean;
  vNome, vRecuo, vUltimo, vStub, vMotivo: string;
  vMarcasM: TMarcas;
  vFuncoes: TStringList;

  { from the last to the first, so a local used only by another one already disabled goes too }
  procedure DesativarLocaisSemUso;
  var
    a, b, vFimL, vDona: integer;
    vUsa: boolean;
  begin
    for a := vAn.Toks.Count - 1 downto 0 do
    begin
      if not (vAn.EhPal(a, 'function') or vAn.EhPal(a, 'procedure')) or
         DentroDeDesativado(vArq, vAn.Toks[a].Inicio) or EmLocalSemUso(a) then
        Continue;
      vFimL := vAn.FimDaRotina(a);
      if vFimL < 0 then
        Continue;
      vDona := vAn.DonaDeLocalSemUso(vArq, a);
      if vDona < 0 then
        Continue;
      vUsa := False;
      for b := a to vFimL do
        vUsa := vUsa or (vAn.EhId(b) and (DoOutro(ARegra, 'tipos', vAn, b) or
          DoOutro(ARegra, 'identificadores', vAn, b)));
      if not vUsa then
        Continue;
      if vAn.EhSimb(vAn.Toks.Proximo(vFimL), ';') then
        vFimL := vAn.Toks.Proximo(vFimL);
      vArq.Texto.AdicionarEdicao(vAn.Toks[a].Inicio, 0, '{$IFDEF RALMIG_RDW}' + #10);
      vArq.Texto.AdicionarEdicao(vAn.Toks[vFimL].Fim, 0, #10 + '{$ENDIF}');
      SetLength(GLocalIni, Length(GLocalIni) + 1);
      SetLength(GLocalFim, Length(GLocalIni));
      GLocalIni[High(GLocalIni)] := a;
      GLocalFim[High(GLocalFim)] := vFimL;
      AddFeito(AContexto, ARegra, vAn, a, PreencherMarcas(rsCodLocalSemUso,
        ['nome', vAn.Fatia(vAn.Toks.Proximo(a), vAn.Toks.Proximo(a)),
         'metodo', vAn.NomeDaRotina(vDona)]));
    end;
  end;

begin
  Result := True;
  vArqs := TList.Create;
  vFuncoes := TStringList.Create;
  GComponentes := TIndiceComponentes.Create(AContexto);
  try
    AContexto.Conjunto.Listar(TiposDaRegra(ARegra), vArqs);
    for vInt := 0 to vArqs.Count - 1 do
    begin
      vArq := TArquivoMigrado(vArqs[vInt]);
      if not (vArq.Tipo in CTiposCodigo) then
        Continue;
      vAn := NovaAnalise(vArq, AContexto);
      vFuncoes.Clear;
      try
        // pass 0: fields declared in the interface part with a type that only the
        // other framework has go away, and their names count as removed objects
        vImplTok := -1;
        for k := 0 to vAn.Toks.Count - 1 do
          if vAn.EhPal(k, 'implementation') then
          begin
            vImplTok := k;
            Break;
          end;
        if vImplTok < 0 then
          vImplTok := vAn.Toks.Count;
        vDepth := 0;
        for k := 0 to vImplTok - 1 do
        begin
          if vAn.EhSimb(k, '(') then
            Inc(vDepth)
          else if vAn.EhSimb(k, ')') then
            Dec(vDepth)
          else if (vDepth = 0) and vAn.EhId(k) then
          begin
            j := vAn.Toks.Proximo(k);
            vPv := vAn.Toks.Anterior(k);
            if (j >= 0) and (j < vAn.Toks.Count) and vAn.EhSimb(j, ':') and
               (vPv >= 0) and (vAn.EhSimb(vPv, ';') or vAn.EhPal(vPv, 'private') or
               vAn.EhPal(vPv, 'public') or vAn.EhPal(vPv, 'protected') or
               vAn.EhPal(vPv, 'published') or vAn.EhPal(vPv, 'strict')) then
            begin
              j := vAn.Toks.Proximo(j);
              if (j >= 0) and (j < vAn.Toks.Count) and vAn.EhId(j) and
                 DoOutro(ARegra, 'tipos', vAn, j) then
              begin
                vFim := vAn.Toks.Proximo(j);
                if (vFim >= 0) and (vFim < vAn.Toks.Count) and vAn.EhSimb(vFim, ';') then
                begin
                  if GObjetosRemovidos.IndexOf(vAn.Fatia(k, k)) < 0 then
                    GObjetosRemovidos.Add(vAn.Fatia(k, k));
                  vRecuo := RecuoEm(vArq.Texto, vAn.Toks[k].Inicio);
                  vArq.Texto.AdicionarEdicao(vAn.Toks[k].Inicio, 0, '{$IFDEF RALMIG_RDW}' + #10 + vRecuo);
                  vArq.Texto.AdicionarEdicao(vAn.Toks[vFim].Fim, 0, #10 + vRecuo + '{$ENDIF}');
                end;
              end;
            end;
          end;
        end;
        // a local routine nobody calls does not take the method it is in with it
        SetLength(GLocalIni, 0);
        SetLength(GLocalFim, 0);
        DesativarLocaisSemUso;
        // functions returning a type of the other framework: callers must go too
        for k := 0 to vAn.Toks.Count - 1 do
          if vAn.EhPal(k, 'function') and not EmLocalSemUso(k) then
          begin
            j := vAn.Toks.Proximo(k);
            vNome := '';
            while (j >= 0) and (j < vAn.Toks.Count) and (vAn.EhId(j) or vAn.EhSimb(j, '.')) do
            begin
              if vAn.EhId(j) then
                vNome := vAn.Fatia(j, j);
              j := vAn.Toks.Proximo(j);
            end;
            if (j >= 0) and (j < vAn.Toks.Count) and vAn.EhSimb(j, '(') then
            begin
              vFecha := vAn.Fecha(j);
              if vFecha < vAn.Toks.Count then
                j := vAn.Toks.Proximo(vFecha)
              else
                j := -1;
            end;
            if (j >= 0) and (j < vAn.Toks.Count) and vAn.EhSimb(j, ':') then
            begin
              j := vAn.Toks.Proximo(j);
              if (j >= 0) and (j < vAn.Toks.Count) and vAn.EhId(j) and (vNome <> '') and
                 DoOutro(ARegra, 'tipos', vAn, j) and
                 (GObjetosRemovidos.IndexOf(vNome) < 0) then
                GObjetosRemovidos.Add(vNome);
            end;
          end;
        // pass 1: bodies (implementations) and declarations that carry RDW types
        i := 0;
        while (i >= 0) and (i < vAn.Toks.Count) do
        begin
          if (vAn.EhPal(i, 'procedure') or vAn.EhPal(i, 'function') or vAn.EhPal(i, 'constructor')) and
             not JaDesativado(vArq, vAn.Toks[i].Inicio) and not EmLocalSemUso(i) then
          begin
            vProc := not vAn.EhPal(i, 'function');
            j := vAn.Toks.Proximo(i);
            vNome := '';
            vUltimo := '';
            while (j >= 0) and (j < vAn.Toks.Count) and (vAn.EhId(j) or vAn.EhSimb(j, '.')) do
            begin
              vNome := vNome + vAn.Fatia(j, j);
              if vAn.EhId(j) then
                vUltimo := vAn.Fatia(j, j);
              j := vAn.Toks.Proximo(j);
            end;
            vAchou := False;
            if (j >= 0) and (j < vAn.Toks.Count) and vAn.EhSimb(j, '(') then
            begin
              vFecha := vAn.Fecha(j);
              if vFecha < vAn.Toks.Count then
                for k := j + 1 to vFecha - 1 do
                  if vAn.EhId(k) and DoOutro(ARegra, 'tipos', vAn, k) then
                    vAchou := True;
            end;
            vPorTipo := vAchou;
            vFimRot := vAn.FimDaRotina(i);
            GArqAtual := vArq;
            SetLength(GConsIni, 0);
            SetLength(GConsFim, 0);
            vTemLogin := (vFimRot >= 0) and (not vPorTipo) and PlanejarLoginCliente(vAn, i, vFimRot, vLogin);
            if vTemLogin then
              for j := 0 to High(vLogin.Base.ConsIni) do
                Consumir(vLogin.Base.ConsIni[j], vLogin.Base.ConsFim[j]);
            if (not vAchou) and (vFimRot >= 0) and (ARegra.Lista('identificadores').Count > 0) then
              for k := i to vFimRot do
                if vAn.EhId(k) and (DoOutro(ARegra, 'identificadores', vAn, k) or DoOutro(ARegra, 'tipos', vAn, k) or TemNaLista(GObjetosRemovidos, vAn.Fatia(k, k))) and
                   not DentroDeDesativado(vArq, vAn.Toks[k].Inicio) and not EmConsumido(k) then
                  vAchou := True;
            if (not vAchou) and (vFimRot >= 0) and
               ((ARegra.Lista('classes-membros').Count > 0) or (ARegra.Lista('classes-dados').Count > 0)) then
              vAchou := UsaMembroAusente(ARegra, AContexto, vAn, i, vFimRot);
            vTemPlano := vAchou and (not vPorTipo) and (vFimRot >= 0) and
              (GEventosCliente.Count > 0) and PlanejarEventoCliente(AContexto, vAn, i, vFimRot, vPlano);
            if vTemPlano then
              for j := 0 to High(vPlano.ConsIni) do
                Consumir(vPlano.ConsIni[j], vPlano.ConsFim[j]);
            if vAchou and (not vPorTipo) and (vFimRot >= 0) and
               DesativarInstrucoes(ARegra, AContexto, vAn, vArq, i, vFimRot) then
            begin
              if vTemPlano then
                AplicarPlanoEvento(AContexto, ARegra, vAn, vArq, vPlano);
              i := vFimRot;
              vAchou := False;
            end;
            SetLength(GConsIni, 0);
            SetLength(GConsFim, 0);
            if vTemLogin and not vAchou then
              AplicarPlanoLogin(AContexto, ARegra, vAn, vArq, vLogin);
            if vAchou then
            begin
              if vFimRot >= 0 then
                vFim := vFimRot
              else
                vFim := vAn.FimDoComando(i);
              vPv := vAn.Toks.Proximo(vFim);
              if (vPv >= 0) and (vPv < vAn.Toks.Count) and vAn.EhSimb(vPv, ';') then
                vFim := vPv;
              if vFimRot < 0 then
                vFim := vAn.FimDasDiretivas(vFim);
              vStub := '';
              if (vFimRot >= 0) and not vPorTipo then
              begin
                if vProc then
                begin
                  // an event or a call elsewhere still finds the method
                  vHe := vAn.FimDoComando(i);
                  vStub := #10 + #10 + vAn.Fatia(i, vHe) + ';' + #10 + 'begin' + #10 +
                    '  // RAL migrator: the original body is above, under RALMIG_RDW' + #10 + 'end;';
                end
                else if vFuncoes.IndexOf(vUltimo) < 0 then
                  vFuncoes.Add(vUltimo);
              end;
              vArq.Texto.AdicionarEdicao(vAn.Toks[i].Inicio, 0, '{$IFDEF RALMIG_RDW}' + #10);
              vArq.Texto.AdicionarEdicao(vAn.Toks[vFim].Fim, 0, #10 + '{$ENDIF}' + vStub);
              if vFimRot >= 0 then
              begin
                vMotivo := MotivoDoMetodo(ARegra, AContexto, vAn, i, vFimRot);
                vMarcasM := Marcas(['nome', vNome, 'trecho', vMotivo]);
                AddManual(AContexto, ARegra, vAn, i, vMarcasM, ARegra.Param('trecho'), rsCodSemTexto);
              end;
              i := vFim;
            end;
          end;
          i := vAn.Toks.Proximo(i);
        end;
        // pass 2: the declaration of each disabled function goes too
        if vFuncoes.Count > 0 then
        begin
          i := 0;
          while (i >= 0) and (i < vAn.Toks.Count) do
          begin
            if vAn.EhPal(i, 'function') then
            begin
              j := vAn.Toks.Proximo(i);
              if (j >= 0) and (j < vAn.Toks.Count) and vAn.EhId(j) and
                 (vFuncoes.IndexOf(vAn.Fatia(j, j)) >= 0) and
                 (vAn.Toks.Proximo(j) >= 0) and (vAn.Toks.Proximo(j) < vAn.Toks.Count) and
                 not vAn.EhSimb(vAn.Toks.Proximo(j), '.') and (vAn.FimDaRotina(i) < 0) then
              begin
                vFim := vAn.FimDoComando(i);
                vPv := vAn.Toks.Proximo(vFim);
                if (vPv >= 0) and (vPv < vAn.Toks.Count) and vAn.EhSimb(vPv, ';') then
                  vFim := vPv;
                vFim := vAn.FimDasDiretivas(vFim);
                vArq.Texto.AdicionarEdicao(vAn.Toks[i].Inicio, 0, '{$IFDEF RALMIG_RDW}' + #10);
                vArq.Texto.AdicionarEdicao(vAn.Toks[vFim].Fim, 0, #10 + '{$ENDIF}');
                i := vFim;
              end;
            end;
            i := vAn.Toks.Proximo(i);
          end;
        end;
      finally
        vAn.Free;
      end;
    end;
  finally
    FreeAndNil(GComponentes);
    vFuncoes.Free;
    vArqs.Free;
  end;
end;

{ chamada-rest-url }

function EhLiteralBool(const ATexto: string): boolean;
begin
  Result := SameText(Trim(ATexto), 'True') or SameText(Trim(ATexto), 'False');
end;

function TipoDeArgumento(AAn: TAnalise; AIni, AFim: integer): string;
var
  k: integer;
  vSoDesignador: boolean;
begin
  Result := '';
  vSoDesignador := True;
  k := AIni;
  while (k >= 0) and (k <= AFim) do
  begin
    if not (AAn.EhId(k) or AAn.EhSimb(k, '.')) then
      vSoDesignador := False;
    k := AAn.Toks.Proximo(k);
  end;
  if vSoDesignador then
    Result := AAn.TipoDesignador(AIni, AFim);
end;

function ArgumentoEhBool(AAn: TAnalise; AIni, AFim: integer): boolean;
begin
  Result := (AIni = AFim) and EhLiteralBool(AAn.Fatia(AIni, AIni));
  if not Result then
    Result := SameText(TipoDeArgumento(AAn, AIni, AFim), 'Boolean');
end;

function ArgumentoEhStream(AAn: TAnalise; AIni, AFim: integer): boolean;
var
  vTipo: string;
begin
  Result := (AIni = AFim) and AAn.EhPal(AIni, 'nil');
  if Result then
    Exit;
  vTipo := TipoDeArgumento(AAn, AIni, AFim);
  Result := (vTipo <> '') and (Pos(',' + LowerCase(vTipo) + ',',
    ',tstream,tmemorystream,tstringstream,tfilestream,tbytesstream,') > 0);
end;

function TAcaoChamadaRestUrl.Aplicar(ARegra: TRegraMigracao;
  AContexto: TContextoMigracao): boolean;
const
  CMax = 8;
var
  vArqs: TList;
  vInt, i, vAbre, vFecha, t, d, vIni, vFimCliente, vQtd: integer;
  vArq: TArquivoMigrado;
  vAn: TAnalise;
  vIniA, vFimA: array[0..CMax] of integer;
  vTipo, vVerbo, vFuncao, vCliente, vArgs, vNovo, vUnit: string;
begin
  Result := True;
  vUnit := ARegra.Param('unit');
  vArqs := TList.Create;
  try
    AContexto.Conjunto.Listar(TiposDaRegra(ARegra), vArqs);
    for vInt := 0 to vArqs.Count - 1 do
    begin
      vArq := TArquivoMigrado(vArqs[vInt]);
      if (vArq.Tipo <> taPas) then
        Continue;
      vAn := NovaAnalise(vArq, AContexto);
      try
        i := 0;
        while (i >= 0) and (i < vAn.Toks.Count) do
        begin
          vVerbo := LowerCase(vAn.Fatia(i, i));
          if vAn.EhId(i) and (Pos(',' + vVerbo + ',', ',get,post,put,patch,delete,') > 0) and
             (vAn.Toks.Anterior(i) >= 0) and vAn.EhSimb(vAn.Toks.Anterior(i), '.') and
             (vAn.Toks.Proximo(i) >= 0) and (vAn.Toks.Proximo(i) < vAn.Toks.Count) and
             vAn.EhSimb(vAn.Toks.Proximo(i), '(') and
             not DentroDeDesativado(vArq, vAn.Toks[i].Inicio) then
          begin
            vAbre := vAn.Toks.Proximo(i);
            vFecha := vAn.Fecha(vAbre);
            vIni := vAn.InicioDesignador(i);
            vTipo := '';
            if vIni >= 0 then
              vTipo := vAn.TipoDesignador(vIni, vAn.Toks.Anterior(vAn.Toks.Anterior(i)));
            if (vIni >= 0) and (vFecha < vAn.Toks.Count) and
               (ARegra.Lista('tipos').IndexOf(vTipo) >= 0) and
               not VerboDoClienteRAL(vAn, 'TRALClient', i) then
            begin
              // the arguments, split at the commas of the first level
              vQtd := 0;
              d := 0;
              vIniA[0] := vAn.Toks.Proximo(vAbre);
              t := vIniA[0];
              while (t >= 0) and (t < vFecha) do
              begin
                if vAn.EhSimb(t, '(') or vAn.EhSimb(t, '[') then
                  Inc(d)
                else if vAn.EhSimb(t, ')') or vAn.EhSimb(t, ']') then
                  Dec(d)
                else if (d = 0) and vAn.EhSimb(t, ',') then
                begin
                  vFimA[vQtd] := vAn.Toks.Anterior(t);
                  if vQtd >= CMax - 1 then
                    Break;
                  Inc(vQtd);
                  vIniA[vQtd] := vAn.Toks.Proximo(t);
                end;
                t := vAn.Toks.Proximo(t);
              end;
              if (vQtd < CMax - 1) and (vIniA[vQtd] < vFecha) then
              begin
                vFimA[vQtd] := vAn.Toks.Anterior(vFecha);
                Inc(vQtd);
              end;
              vFuncao := '';
              vArgs := '';
              if vQtd >= 3 then
              begin
                // the trailing Boolean arguments (IgnoreEvents, RawHeaders) are dropped
                while (vQtd > 3) and ArgumentoEhBool(vAn, vIniA[vQtd - 1], vFimA[vQtd - 1]) and
                      (vQtd >= 4) and
                      ((vVerbo = 'post') or (vQtd = 4) or (vQtd = 5)) do
                  Dec(vQtd);
                if vVerbo = 'get' then
                begin
                  if (vQtd = 3) and ArgumentoEhBool(vAn, vIniA[2], vFimA[2]) then
                  begin
                    vFuncao := 'RALMigRestGetText';
                    vArgs := vAn.Fatia(vIniA[0], vFimA[0]) + ', ' + vAn.Fatia(vIniA[1], vFimA[1]);
                  end
                  else if (vQtd = 3) and ArgumentoEhStream(vAn, vIniA[2], vFimA[2]) then
                  begin
                    vFuncao := 'RALMigRestGet';
                    vArgs := vAn.Fatia(vIniA[0], vFimA[0]) + ', ' + vAn.Fatia(vIniA[1], vFimA[1]) +
                      ', ' + vAn.Fatia(vIniA[2], vFimA[2]);
                  end;
                end
                else if (vVerbo = 'delete') then
                begin
                  if (vQtd = 3) and ArgumentoEhStream(vAn, vIniA[2], vFimA[2]) then
                  begin
                    vFuncao := 'RALMigRestDelete';
                    vArgs := vAn.Fatia(vIniA[0], vFimA[0]) + ', ' + vAn.Fatia(vIniA[1], vFimA[1]) +
                      ', ' + vAn.Fatia(vIniA[2], vFimA[2]);
                  end;
                end
                else if (vVerbo = 'post') then
                begin
                  if (vQtd = 3) and ArgumentoEhStream(vAn, vIniA[2], vFimA[2]) then
                  begin
                    vFuncao := 'RALMigRestPost';
                    vArgs := vAn.Fatia(vIniA[0], vFimA[0]) + ', ' + vAn.Fatia(vIniA[1], vFimA[1]) +
                      ', ' + vAn.Fatia(vIniA[2], vFimA[2]) + ', nil';
                  end;
                end
                else // put, patch
                begin
                  if vVerbo = 'put' then
                    vFuncao := 'RALMigRestPut'
                  else
                    vFuncao := 'RALMigRestPatch';
                  if (vQtd = 3) and ArgumentoEhStream(vAn, vIniA[2], vFimA[2]) then
                    vArgs := vAn.Fatia(vIniA[0], vFimA[0]) + ', ' + vAn.Fatia(vIniA[1], vFimA[1]) +
                      ', nil, ' + vAn.Fatia(vIniA[2], vFimA[2])
                  else if (vQtd = 4) and ArgumentoEhStream(vAn, vIniA[2], vFimA[2]) and
                          ArgumentoEhStream(vAn, vIniA[3], vFimA[3]) then
                    vArgs := vAn.Fatia(vIniA[0], vFimA[0]) + ', ' + vAn.Fatia(vIniA[1], vFimA[1]) +
                      ', ' + vAn.Fatia(vIniA[2], vFimA[2]) + ', ' + vAn.Fatia(vIniA[3], vFimA[3])
                  else
                    vFuncao := '';
                end;
              end;
              if (vFuncao <> '') and (vArgs <> '') then
              begin
                vFimCliente := vAn.Toks.Anterior(vAn.Toks.Anterior(i));
                vCliente := vAn.Fatia(vIni, vFimCliente);
                vNovo := vFuncao + '(' + vCliente + ', ' + vArgs + ')';
                vArq.Texto.AdicionarEdicao(vAn.Toks[vIni].Inicio,
                  vAn.Toks[vFecha].Fim - vAn.Toks[vIni].Inicio, vNovo);
                AddFeito(AContexto, ARegra, vAn, i,
                  PreencherMarcas(rsCodRestUrl, ['de', vCliente + '.' + vAn.Fatia(i, i), 'para', vFuncao]));
                UsesUmaVez(vArq.Texto, vUnit, suImplementation);
                // the unit the calls use: written next to the project file, listed in it
                GerarUnitDeApoio(AContexto, vUnit, vArq);
                i := vFecha;
              end;
            end;
          end;
          i := vAn.Toks.Proximo(i);
        end;
      finally
        vAn.Free;
      end;
    end;
  finally
    vArqs.Free;
  end;
end;


initialization
  GEcoLidos := TList.Create;
  GRotinasHandler := TStringList.Create;
  RegistrarAcao(arChamadaRestUrl, TAcaoChamadaRestUrl);
  RegistrarAcao(arMetodoDesativar, TAcaoMetodoDesativar);
  RegistrarAcao(arAtribuicaoRemover, TAcaoAtribuicaoRemover);
  RegistrarAcao(arIdentificadorRenomear, TAcaoIdentificadorRenomear);
  RegistrarAcao(arPadraoAvisar, TAcaoPadraoAvisar);
  RegistrarAcao(arHandlerReescrever, TAcaoHandlerReescrever);

finalization
  FreeAndNil(GEcoLidos);
  FreeAndNil(GRotinasHandler);
  FreeAndNil(GUsesPedidas);

end.
