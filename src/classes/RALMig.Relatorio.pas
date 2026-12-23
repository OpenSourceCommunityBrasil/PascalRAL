/// Report of a migration (M7), in three blocks: what was done (per file, and
/// inside it per rule), what needs the user (each manual item: where, the
/// problem, what to do, the code ready to paste and the wiki link) and the
/// behaviour that changed. The report is written as a
/// self-contained HTML page (Markdown is only generated for the console) (inline CSS, light and dark through
/// prefers-color-scheme, no script, user code escaped).
///
/// The fixed labels are resourcestrings of this unit (M8 translates them); the
/// text of each item already comes in the language of the result.
///
/// GravarRelatorio writes MIGRACAO-RAL-<from>-<to>.html in the project
/// folder AFTER the migration was written: they are not part of the safety copy
/// and the undo neither restores nor deletes them (the user keeps the report of
/// a migration that was undone, or deletes it by hand).
unit RALMig.Relatorio;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, contnrs,
  RALMig.Tipos;

const
  /// Where the pages named in the "wiki" field of a rule live
  URL_WIKI = 'https://github.com/OpenSourceCommunityBrasil/PascalRAL/wiki/';

type
  /// Everything the report is made of
  TDadosRelatorio = record
    Resultado: TResultadoMigracao;
    /// The files of the run (changed list, ignored files); may be nil
    Conjunto: TConjuntoArquivos;
    /// Project folder; empty = the folder of Conjunto
    Pasta: string;
    /// Safety copy made by this run, empty when there is none
    ZipCopia: string;
    Data: TDateTime;
    /// True after the files were written; False for a preview
    Gravado: boolean;
  end;

type
  /// Manual items that say the same thing (same rule, problem, what to do and
  /// snippet), gathered into one: the text once, the places as file + lines
  TGrupoManual = class
  public
    Regra: string;
    Problema: string;
    Fazer: string;
    /// The ready snippets of the items (each different one once); they are
    /// written with the user's own names, so they do not tell groups apart
    Trechos: TStringList;
    Wiki: string;
    /// Files of the group, in order (empty name = the project as a whole)
    Arquivos: TStringList;
    /// For each file, its lines already written ('10, 20, 40, 200-205'; empty
    /// when the item has no line)
    Linhas: TStringList;
    /// How many items were gathered
    Total: integer;
    constructor Create;
    destructor Destroy; override;
  end;

/// Gathers the manual items of the result into groups, by file and line
/// (TGrupoManual objects, owned by the list)
function AgruparManuais(AResultado: TResultadoMigracao): TObjectList;
/// '10, 20, 40, 200-205': the lines in order, runs of consecutive lines as
/// ranges; ALinhas holds the numbers as text
function FormatarLinhas(ALinhas: TStrings): string;
/// The group as the lines the preview shows: file, lines, problem, what to do
procedure LinhasDoGrupo(AGrupo: TGrupoManual; ASaida: TStrings);
/// The behaviours that still matter for the target: when the same subject
/// (Topico) changed in more than one step, only the last step's items stay in
/// AVisiveis (not owned); the earlier ones come back in AResumo, one block
/// of text ('' when nothing was left out)
procedure ConsolidarComportamentos(AResultado: TResultadoMigracao;
  AVisiveis: TList; out AResumo: string);
/// Fills the record (Data = now)
function DadosRelatorio(AResultado: TResultadoMigracao; AConjunto: TConjuntoArquivos;
  const APasta, AZipCopia: string; AGravado: boolean): TDadosRelatorio;
/// URL of the wiki for 'pagina.md#ancora' (a full http(s) URL is kept as it is)
function LinkDaWiki(const AWiki: string): string;
/// 'MIGRACAO-RAL-<from>-<to>.<ext>' (AExtensao without the dot)
function NomeRelatorio(const ADe, APara, AExtensao: string): string;
/// One line with the counts (changed files, done, manual, behaviours, errors)
function LinhaResumo(const ADados: TDadosRelatorio): string;
/// The same counts, one per line (the highlighted summary of the report page)
function ResumoEmLinhas(const ADados: TDadosRelatorio): string;
function GerarMarkdown(const ADados: TDadosRelatorio): string;
function GerarHTML(const ADados: TDadosRelatorio): string;
/// Writes the .html in APasta (UTF-8, no BOM), replacing the one of the same
/// versions. False (with AErro) when it could not be written
function GravarRelatorio(const APasta: string; const ADados: TDadosRelatorio;
  out AHtml, AErro: string): boolean;

implementation

resourcestring
  rmTitulo = 'Migração do %s para o RAL %s';
  rmPasta = 'Pasta';
  rmData = 'Data';
  rmVersoes = 'Versões';
  rmVersoesValor = '%s → RAL %s';
  rmArquivos = 'Arquivos alterados';
  rmContagens = 'Contagens';
  rmCopia = 'Cópia de segurança';
  rmDesfazer = 'Para desfazer';
  rmSemCopia = 'Sem cópia: não há como desfazer.';
  rmPrevia = 'Prévia: nada foi gravado.';
  rmNadaAlterado = 'Nenhum arquivo foi alterado.';
  rmResumo = '%d arquivo(s) alterado(s), %d alteração(ões), %d item(ns) para ' +
    'fazer à mão, %d comportamento(s) que mudou(aram), %d erro(s).';
  rmLinhaArquivos = '%d arquivo(s) alterado(s)';
  rmLinhaAlteracoes = '%d alteração(ões)';
  rmLinhaManuais = '%d item(ns) para fazer à mão';
  rmLinhaComportamentos = '%d comportamento(s) que mudou(aram)';
  rmLinhaErros = '%d erro(s)';
  rmSecErros = 'Erros';
  rmSecFeito = 'Feito';
  rmSecManual = 'Precisa de você';
  rmSecComportamento = 'Comportamento que mudou';
  rmSecIgnorados = 'Arquivos não migrados';
  rmNenhumFeito = 'Nenhuma alteração foi feita.';
  rmNenhumManual = 'Nada para fazer à mão.';
  rmNenhumComportamento = 'Nenhum comportamento mudou entre estas versões.';
  rmAlteracoes = '%d alteração(ões)';
  rmLinha = 'linha %d';
  rmNovo = '(arquivo novo)';
  rmSemItem = 'Arquivo alterado.';
  rmProjeto = '(projeto)';
  rmProblema = 'Problema';
  rmFazer = 'O que fazer';
  rmArquivo = 'Arquivo';
  rmLinhasDe = 'Linhas';
  rmOcorrencias = '%d ocorrência(s)';
  rmIntermediarias = 'Versões intermediárias: o que mudou no caminho e foi ' +
    'mudado de novo até a versão de destino (vale o que está nos itens acima):';
  rmIntermediariaItem = 'RAL %s: %s';
  rmTrecho = 'Trecho pronto';
  rmWiki = 'Wiki';
  rmRodape = 'Este relatório foi gravado depois da migração e não faz parte do ' +
    'desfazer: ele continua aqui depois de desfazer; apague-o à mão se quiser.';

const
  CSS_RELATORIO =
    ':root{color-scheme:light dark;--fg:#1b1f23;--bg:#fff;--mut:#586069;' +
    '--bd:#d0d7de;--cd:#f6f8fa;--ac:#0969da;--er:#cf222e;--erbg:#ffebe9}' +
    '@media (prefers-color-scheme:dark){:root{--fg:#e6edf3;--bg:#0d1117;' +
    '--mut:#9198a1;--bd:#30363d;--cd:#161b22;--ac:#4493f8;--er:#ff7b72;' +
    '--erbg:#3d1d20}}' +
    'body{margin:0;background:var(--bg);color:var(--fg);' +
    'font:15px/1.5 system-ui,-apple-system,"Segoe UI",Roboto,sans-serif}' +
    'main{max-width:60rem;margin:0 auto;padding:1.5rem 16px 3rem}' +
    'h1{font-size:1.6rem}' +
    'h2{border-bottom:1px solid var(--bd);padding-bottom:.3rem;margin-top:2rem}' +
    'h3{font-size:1.05rem;margin-top:1.4rem;overflow-wrap:anywhere}' +
    'pre{background:var(--cd);border:1px solid var(--bd);border-radius:6px;' +
    'padding:.75rem;overflow:auto}' +
    'code{font-family:ui-monospace,Consolas,monospace;font-size:.9em;' +
    'background:var(--cd);padding:.1em .3em;border-radius:4px;' +
    'overflow-wrap:anywhere}' +
    'pre code{background:none;padding:0;overflow-wrap:normal}' +
    'a{color:var(--ac)}ul{padding-left:1.4rem}' +
    '.rot{font-weight:600}.mut{color:var(--mut);font-size:.9em}' +
    '.erro{background:var(--erbg);border:1px solid var(--er);' +
    'border-radius:6px;padding:.5rem .75rem;margin:.5rem 0}';

{ Text helpers }

function QuebrasLF(const ATexto: string): string;
begin
  Result := StringReplace(ATexto, #13#10, #10, [rfReplaceAll]);
  Result := StringReplace(Result, #13, #10, [rfReplaceAll]);
end;

function EscMd(const ATexto: string): string;
var
  vInt: integer;
begin
  Result := '';
  for vInt := 1 to Length(ATexto) do
  begin
    if ATexto[vInt] in ['\', '`', '*', '_', '[', ']', '<', '>', '&', '|', '~'] then
      Result := Result + '\';
    Result := Result + ATexto[vInt];
  end;
end;

function CodigoMd(const ATexto: string): string;
begin
  if Pos('`', ATexto) > 0 then
    Result := '`` ' + ATexto + ' ``'
  else
    Result := '`' + ATexto + '`';
end;

function EscHtml(const ATexto: string): string;
var
  vInt: integer;
begin
  Result := '';
  for vInt := 1 to Length(ATexto) do
    case ATexto[vInt] of
      '&': Result := Result + '&amp;';
      '<': Result := Result + '&lt;';
      '>': Result := Result + '&gt;';
      '"': Result := Result + '&quot;';
      '''': Result := Result + '&#39;';
    else
      Result := Result + ATexto[vInt];
    end;
end;

function UmaLinha(const ATexto: string): string;
begin
  Result := Trim(StringReplace(QuebrasLF(ATexto), #10, ' ', [rfReplaceAll]));
end;

function EhHttp(const AUrl: string): boolean;
begin
  Result := (Copy(LowerCase(AUrl), 1, 8) = 'https://') or
            (Copy(LowerCase(AUrl), 1, 7) = 'http://');
end;

{ Writers: the same report goes through one of these }

type
  /// Format-neutral output of the report (headings, paragraphs, bullets...)
  TEscritor = class
  protected
    FSaida: string;
    procedure Add(const ATexto: string);
  public
    procedure Inicio(const ATitulo, AIdioma: string); virtual; abstract;
    procedure Fim; virtual; abstract;
    procedure Titulo(ANivel: integer; const ATexto: string); virtual; abstract;
    procedure Paragrafo(const ATexto: string); virtual; abstract;
    procedure ParagrafoRotulado(const ARotulo, ATexto: string); virtual; abstract;
    procedure Item(ANivel: integer; const ATexto: string); virtual; abstract;
    procedure ItemRotulado(const ARotulo, ATexto: string; AMono: boolean); virtual; abstract;
    procedure ItemMono(ANivel: integer; const AMono, ATexto: string); virtual; abstract;
    procedure Bloco(const ACodigo: string); virtual; abstract;
    procedure Ligacao(const ARotulo, AUrl: string); virtual; abstract;
    procedure Alerta(const ATexto: string); virtual; abstract;
    property Saida: string read FSaida;
  end;

  { TEscritorMarkdown }

  TEscritorMarkdown = class(TEscritor)
  private
    FNaLista: boolean;
    procedure FimLista;
  public
    procedure Inicio(const ATitulo, AIdioma: string); override;
    procedure Fim; override;
    procedure Titulo(ANivel: integer; const ATexto: string); override;
    procedure Paragrafo(const ATexto: string); override;
    procedure ParagrafoRotulado(const ARotulo, ATexto: string); override;
    procedure Item(ANivel: integer; const ATexto: string); override;
    procedure ItemRotulado(const ARotulo, ATexto: string; AMono: boolean); override;
    procedure ItemMono(ANivel: integer; const AMono, ATexto: string); override;
    procedure Bloco(const ACodigo: string); override;
    procedure Ligacao(const ARotulo, AUrl: string); override;
    procedure Alerta(const ATexto: string); override;
  end;

  { TEscritorHtml }

  TEscritorHtml = class(TEscritor)
  private
    FProfundidade: integer;
    procedure FecharListas;
    procedure AbrirItem(ANivel: integer; const AConteudo: string);
  public
    procedure Inicio(const ATitulo, AIdioma: string); override;
    procedure Fim; override;
    procedure Titulo(ANivel: integer; const ATexto: string); override;
    procedure Paragrafo(const ATexto: string); override;
    procedure ParagrafoRotulado(const ARotulo, ATexto: string); override;
    procedure Item(ANivel: integer; const ATexto: string); override;
    procedure ItemRotulado(const ARotulo, ATexto: string; AMono: boolean); override;
    procedure ItemMono(ANivel: integer; const AMono, ATexto: string); override;
    procedure Bloco(const ACodigo: string); override;
    procedure Ligacao(const ARotulo, AUrl: string); override;
    procedure Alerta(const ATexto: string); override;
  end;

procedure TEscritor.Add(const ATexto: string);
begin
  FSaida := FSaida + ATexto;
end;

{ TEscritorMarkdown }

procedure TEscritorMarkdown.FimLista;
begin
  if FNaLista then
    Add(#10);
  FNaLista := False;
end;

{$push}{$hints off}
procedure TEscritorMarkdown.Inicio(const ATitulo, AIdioma: string);
begin
  FSaida := '';
  FNaLista := False;
  Add('# ' + EscMd(UmaLinha(ATitulo)) + #10#10);
end;
{$pop}

procedure TEscritorMarkdown.Fim;
begin
  FimLista;
end;

procedure TEscritorMarkdown.Titulo(ANivel: integer; const ATexto: string);
begin
  FimLista;
  Add(StringOfChar('#', ANivel) + ' ' + EscMd(UmaLinha(ATexto)) + #10#10);
end;

procedure TEscritorMarkdown.Paragrafo(const ATexto: string);
begin
  FimLista;
  Add(StringReplace(EscMd(Trim(QuebrasLF(ATexto))), #10, '  ' + #10, [rfReplaceAll]) +
      #10#10);
end;

procedure TEscritorMarkdown.ParagrafoRotulado(const ARotulo, ATexto: string);
begin
  FimLista;
  Add('**' + EscMd(ARotulo) + ':** ' +
      StringReplace(EscMd(Trim(QuebrasLF(ATexto))), #10, '  ' + #10, [rfReplaceAll]) +
      #10#10);
end;

procedure TEscritorMarkdown.Item(ANivel: integer; const ATexto: string);
begin
  Add(StringOfChar(' ', 2 * ANivel) + '- ' + EscMd(UmaLinha(ATexto)) + #10);
  FNaLista := True;
end;

procedure TEscritorMarkdown.ItemRotulado(const ARotulo, ATexto: string; AMono: boolean);
var
  vTexto: string;
begin
  if AMono then
    vTexto := CodigoMd(UmaLinha(ATexto))
  else
    vTexto := EscMd(UmaLinha(ATexto));
  Add('- **' + EscMd(ARotulo) + ':** ' + vTexto + #10);
  FNaLista := True;
end;

procedure TEscritorMarkdown.ItemMono(ANivel: integer; const AMono, ATexto: string);
begin
  Add(StringOfChar(' ', 2 * ANivel) + '- ' + CodigoMd(UmaLinha(AMono)));
  if UmaLinha(ATexto) <> '' then
    Add(' ' + EscMd(UmaLinha(ATexto)));
  Add(#10);
  FNaLista := True;
end;

procedure TEscritorMarkdown.Bloco(const ACodigo: string);
var
  vCerca: string;
begin
  FimLista;
  vCerca := '```';
  while Pos(vCerca, ACodigo) > 0 do
    vCerca := vCerca + '`';
  Add(vCerca + 'pascal' + #10 + TrimRight(QuebrasLF(ACodigo)) + #10 + vCerca + #10#10);
end;

procedure TEscritorMarkdown.Ligacao(const ARotulo, AUrl: string);
var
  vUrl: string;
begin
  FimLista;
  if not EhHttp(AUrl) then
  begin
    Paragrafo(ARotulo + ': ' + AUrl);
    Exit;
  end;
  vUrl := StringReplace(AUrl, ' ', '%20', [rfReplaceAll]);
  vUrl := StringReplace(vUrl, '(', '%28', [rfReplaceAll]);
  vUrl := StringReplace(vUrl, ')', '%29', [rfReplaceAll]);
  Add('**' + EscMd(ARotulo) + ':** [' + EscMd(AUrl) + '](' + vUrl + ')' + #10#10);
end;

procedure TEscritorMarkdown.Alerta(const ATexto: string);
var
  vLinhas: TStringList;
  vInt: integer;
begin
  FimLista;
  vLinhas := TStringList.Create;
  try
    vLinhas.Text := Trim(QuebrasLF(ATexto));
    for vInt := 0 to vLinhas.Count - 1 do
      Add('> ' + EscMd(vLinhas[vInt]) + #10);
  finally
    vLinhas.Free;
  end;
  Add(#10);
end;

{ TEscritorHtml }

procedure TEscritorHtml.FecharListas;
begin
  while FProfundidade > 0 do
  begin
    Add('</li></ul>' + #10);
    Dec(FProfundidade);
  end;
end;

procedure TEscritorHtml.AbrirItem(ANivel: integer; const AConteudo: string);
begin
  while FProfundidade > ANivel + 1 do
  begin
    Add('</li></ul>' + #10);
    Dec(FProfundidade);
  end;
  if FProfundidade = ANivel + 1 then
    Add('</li>' + #10);
  while FProfundidade < ANivel + 1 do
  begin
    Add('<ul>' + #10);
    Inc(FProfundidade);
  end;
  Add('<li>' + AConteudo);
end;

procedure TEscritorHtml.Inicio(const ATitulo, AIdioma: string);
var
  vIdioma: string;
begin
  FSaida := '';
  FProfundidade := 0;
  vIdioma := AIdioma;
  if vIdioma = '' then
    vIdioma := 'pt-BR';
  Add('<!DOCTYPE html>' + #10 + '<html lang="' + EscHtml(vIdioma) + '">' + #10 +
      '<head>' + #10 + '<meta charset="utf-8">' + #10 +
      '<meta name="viewport" content="width=device-width, initial-scale=1">' + #10 +
      '<title>' + EscHtml(UmaLinha(ATitulo)) + '</title>' + #10 +
      '<style>' + CSS_RELATORIO + '</style>' + #10 + '</head>' + #10 +
      '<body>' + #10 + '<main>' + #10 +
      '<h1>' + EscHtml(UmaLinha(ATitulo)) + '</h1>' + #10);
end;

procedure TEscritorHtml.Fim;
begin
  FecharListas;
  Add('</main>' + #10 + '</body>' + #10 + '</html>' + #10);
end;

procedure TEscritorHtml.Titulo(ANivel: integer; const ATexto: string);
begin
  FecharListas;
  Add(Format('<h%d>%s</h%d>', [ANivel, EscHtml(UmaLinha(ATexto)), ANivel]) + #10);
end;

procedure TEscritorHtml.Paragrafo(const ATexto: string);
begin
  FecharListas;
  Add('<p>' + StringReplace(EscHtml(Trim(QuebrasLF(ATexto))), #10, '<br>' + #10,
      [rfReplaceAll]) + '</p>' + #10);
end;

procedure TEscritorHtml.ParagrafoRotulado(const ARotulo, ATexto: string);
begin
  FecharListas;
  Add('<p><span class="rot">' + EscHtml(ARotulo) + ':</span> ' +
      StringReplace(EscHtml(Trim(QuebrasLF(ATexto))), #10, '<br>' + #10,
      [rfReplaceAll]) + '</p>' + #10);
end;

procedure TEscritorHtml.Item(ANivel: integer; const ATexto: string);
begin
  AbrirItem(ANivel, EscHtml(UmaLinha(ATexto)));
end;

procedure TEscritorHtml.ItemRotulado(const ARotulo, ATexto: string; AMono: boolean);
var
  vTexto: string;
begin
  vTexto := EscHtml(UmaLinha(ATexto));
  if AMono then
    vTexto := '<code>' + vTexto + '</code>';
  AbrirItem(0, '<span class="rot">' + EscHtml(ARotulo) + ':</span> ' + vTexto);
end;

procedure TEscritorHtml.ItemMono(ANivel: integer; const AMono, ATexto: string);
var
  vConteudo: string;
begin
  vConteudo := '<code>' + EscHtml(UmaLinha(AMono)) + '</code>';
  if UmaLinha(ATexto) <> '' then
    vConteudo := vConteudo + ' ' + EscHtml(UmaLinha(ATexto));
  AbrirItem(ANivel, vConteudo);
end;

procedure TEscritorHtml.Bloco(const ACodigo: string);
begin
  FecharListas;
  Add('<pre><code>' + EscHtml(TrimRight(QuebrasLF(ACodigo))) + '</code></pre>' + #10);
end;

procedure TEscritorHtml.Ligacao(const ARotulo, AUrl: string);
begin
  FecharListas;
  if EhHttp(AUrl) then
    Add('<p><span class="rot">' + EscHtml(ARotulo) + ':</span> <a href="' +
        EscHtml(AUrl) + '">' + EscHtml(AUrl) + '</a></p>' + #10)
  else
    Paragrafo(ARotulo + ': ' + AUrl);
end;

procedure TEscritorHtml.Alerta(const ATexto: string);
begin
  FecharListas;
  Add('<div class="erro">' + StringReplace(EscHtml(Trim(QuebrasLF(ATexto))), #10,
      '<br>' + #10, [rfReplaceAll]) + '</div>' + #10);
end;

{ Data of the report }

function DadosRelatorio(AResultado: TResultadoMigracao; AConjunto: TConjuntoArquivos;
  const APasta, AZipCopia: string; AGravado: boolean): TDadosRelatorio;
begin
  Result.Resultado := AResultado;
  Result.Conjunto := AConjunto;
  Result.Pasta := APasta;
  Result.ZipCopia := AZipCopia;
  Result.Data := Now;
  Result.Gravado := AGravado;
end;

function LinkDaWiki(const AWiki: string): string;
var
  vPagina, vAncora: string;
  vPos: integer;
begin
  Result := Trim(AWiki);
  if (Result = '') or EhHttp(Result) then
    Exit;
  vPagina := Result;
  vAncora := '';
  vPos := Pos('#', vPagina);
  if vPos > 0 then
  begin
    vAncora := Copy(vPagina, vPos, MaxInt);
    vPagina := Copy(vPagina, 1, vPos - 1);
  end;
  if LowerCase(Copy(vPagina, Length(vPagina) - 2, 3)) = '.md' then
    Delete(vPagina, Length(vPagina) - 2, 3);
  Result := URL_WIKI + StringReplace(vPagina, ' ', '-', [rfReplaceAll]) + vAncora;
end;

function NomeSeguro(const ATexto: string): string;
var
  vInt: integer;
begin
  Result := '';
  for vInt := 1 to Length(ATexto) do
    if ATexto[vInt] in ['0'..'9', 'a'..'z', 'A'..'Z', '.', '_', '-'] then
      Result := Result + ATexto[vInt]
    else
      Result := Result + '_';
  if Result = '' then
    Result := 'x';
end;

function NomeRelatorio(const ADe, APara, AExtensao: string): string;
begin
  Result := 'MIGRACAO-RAL-' + NomeSeguro(ADe) + '-' + NomeSeguro(APara) + '.' + AExtensao;
end;

function PastaDoRelatorio(const ADados: TDadosRelatorio): string;
begin
  Result := ADados.Pasta;
  if (Result = '') and (ADados.Conjunto <> nil) then
    Result := ADados.Conjunto.Pasta;
end;

function ContarAlterados(const ADados: TDadosRelatorio): integer;
var
  vLista: TList;
begin
  Result := 0;
  if ADados.Conjunto = nil then
    Exit;
  vLista := TList.Create;
  try
    ADados.Conjunto.ListarAlterados(vLista);
    Result := vLista.Count;
  finally
    vLista.Free;
  end;
end;

/// Path with '/', relative to the project folder when it is inside it
function NomeRelativo(const ADados: TDadosRelatorio; const ACaminho: string): string;
var
  vPasta: string;
begin
  Result := StringReplace(ACaminho, '\', '/', [rfReplaceAll]);
  vPasta := PastaDoRelatorio(ADados);
  if vPasta = '' then
    Exit;
  vPasta := StringReplace(IncludeTrailingPathDelimiter(vPasta), '\', '/', [rfReplaceAll]);
  if SameText(Copy(Result, 1, Length(vPasta)), vPasta) then
    Result := Copy(Result, Length(vPasta) + 1, MaxInt);
end;

procedure ContagensDoResumo(const ADados: TDadosRelatorio; out AManuais,
  AComportamentos: integer);
var
  vRes: TResultadoMigracao;
  vGrupos: TObjectList;
  vVisiveis: TList;
  vResumo: string;
begin
  vRes := ADados.Resultado;
  vGrupos := AgruparManuais(vRes);
  vVisiveis := TList.Create;
  try
    AManuais := vGrupos.Count;
    ConsolidarComportamentos(vRes, vVisiveis, vResumo);
    AComportamentos := vVisiveis.Count;
  finally
    vVisiveis.Free;
    vGrupos.Free;
  end;
end;

function LinhaResumo(const ADados: TDadosRelatorio): string;
var
  vManuais, vComportamentos: integer;
begin
  ContagensDoResumo(ADados, vManuais, vComportamentos);
  Result := Format(rmResumo, [ContarAlterados(ADados), ADados.Resultado.FeitoCount,
    vManuais, vComportamentos, ADados.Resultado.Erros.Count]);
end;

function ResumoEmLinhas(const ADados: TDadosRelatorio): string;
var
  vManuais, vComportamentos: integer;
begin
  ContagensDoResumo(ADados, vManuais, vComportamentos);
  Result := Format(rmLinhaArquivos, [ContarAlterados(ADados)]) + LineEnding +
    Format(rmLinhaAlteracoes, [ADados.Resultado.FeitoCount]) + LineEnding +
    Format(rmLinhaManuais, [vManuais]) + LineEnding +
    Format(rmLinhaComportamentos, [vComportamentos]) + LineEnding +
    Format(rmLinhaErros, [ADados.Resultado.Erros.Count]);
end;

{ Sections }

/// 'RAL 1.1', 'RDW 2.1' or 'RESTDW2RAL': where the project comes from
function NomeDaOrigem(AResultado: TResultadoMigracao): string;
begin
  if SameText(AResultado.De, 'restdw2ral') then
    Result := 'RESTDW2RAL'
  else if AResultado.Origem = '' then
    Result := 'RAL ' + AResultado.De
  else
    Result := AResultado.Origem + ' ' + AResultado.De;
end;

procedure SecaoCabecalho(const ADados: TDadosRelatorio; E: TEscritor);
var
  vRes: TResultadoMigracao;
  vPasta, vZip: string;
  vAlterados: integer;
begin
  vRes := ADados.Resultado;
  vPasta := PastaDoRelatorio(ADados);
  vAlterados := ContarAlterados(ADados);
  E.ItemRotulado(rmVersoes, Format(rmVersoesValor, [NomeDaOrigem(vRes), vRes.Para]), False);
  E.ItemRotulado(rmData, FormatDateTime('yyyy-mm-dd hh:nn', ADados.Data), False);
  E.ItemRotulado(rmPasta, vPasta, True);
  E.ItemRotulado(rmArquivos, IntToStr(vAlterados), False);
  E.ItemRotulado(rmContagens, LinhaResumo(ADados), False);
  if not ADados.Gravado then
    E.Item(0, rmPrevia)
  else if ADados.ZipCopia <> '' then
  begin
    vZip := NomeRelativo(ADados, ADados.ZipCopia);
    E.ItemRotulado(rmCopia, vZip, True);
    E.ItemRotulado(rmDesfazer, 'ralmigra desfazer "' + vPasta + '"', True);
  end
  else if vAlterados = 0 then
    E.Item(0, rmNadaAlterado)
  else
    E.Item(0, rmSemCopia);
end;

procedure SecaoErros(const ADados: TDadosRelatorio; E: TEscritor);
var
  vInt: integer;
begin
  if ADados.Resultado.Erros.Count = 0 then
    Exit;
  E.Titulo(2, rmSecErros);
  for vInt := 0 to ADados.Resultado.Erros.Count - 1 do
    E.Alerta(ADados.Resultado.Erros[vInt]);
end;

/// Files with something to tell: changed ones and the ones a rule reported
function NomesDeArquivos(const ADados: TDadosRelatorio): TStringList;
var
  vLista: TList;
  vInt: integer;
begin
  Result := TStringList.Create;
  Result.Sorted := True;
  Result.Duplicates := dupIgnore;
  Result.CaseSensitive := False;
  for vInt := 0 to ADados.Resultado.FeitoCount - 1 do
    Result.Add(NomeRelativo(ADados, ADados.Resultado.Feitos[vInt].Arquivo));
  if ADados.Conjunto = nil then
    Exit;
  vLista := TList.Create;
  try
    ADados.Conjunto.ListarAlterados(vLista);
    for vInt := 0 to vLista.Count - 1 do
      Result.Add(TArquivoMigrado(vLista[vInt]).Relativo);
  finally
    vLista.Free;
  end;
end;

procedure FeitosDaRegra(const ADados: TDadosRelatorio; E: TEscritor;
  const AArquivo, ARegra: string; ACount: integer);
var
  vInt: integer;
  vFeito: TItemFeito;
  vTexto: string;
begin
  E.ItemMono(0, ARegra, Format(rmAlteracoes, [ACount]));
  for vInt := 0 to ADados.Resultado.FeitoCount - 1 do
  begin
    vFeito := ADados.Resultado.Feitos[vInt];
    if not SameText(NomeRelativo(ADados, vFeito.Arquivo), AArquivo) or
       not SameText(vFeito.Regra, ARegra) then
      Continue;
    vTexto := vFeito.Descricao;
    if vFeito.Linha > 0 then
      vTexto := Format(rmLinha, [vFeito.Linha]) + ': ' + vTexto;
    E.Item(1, vTexto);
  end;
end;

procedure FeitosDoArquivo(const ADados: TDadosRelatorio; E: TEscritor;
  const AArquivo: string);
var
  vRegras: TStringList;
  vInt, vInd: integer;
  vFeito: TItemFeito;
  vArq: TArquivoMigrado;
  vTitulo: string;
begin
  vTitulo := AArquivo;
  vArq := nil;
  if ADados.Conjunto <> nil then
    vArq := ADados.Conjunto.Buscar(AArquivo);
  if (vArq <> nil) and vArq.Novo then
    vTitulo := vTitulo + ' ' + rmNovo;
  E.Titulo(3, vTitulo);
  vRegras := TStringList.Create;
  try
    vRegras.CaseSensitive := False;
    for vInt := 0 to ADados.Resultado.FeitoCount - 1 do
    begin
      vFeito := ADados.Resultado.Feitos[vInt];
      if not SameText(NomeRelativo(ADados, vFeito.Arquivo), AArquivo) then
        Continue;
      vInd := vRegras.IndexOf(vFeito.Regra);
      if vInd < 0 then
        vInd := vRegras.AddObject(vFeito.Regra, TObject(PtrInt(0)));
      vRegras.Objects[vInd] := TObject(PtrInt(vRegras.Objects[vInd]) + 1);
    end;
    if vRegras.Count = 0 then
      E.Paragrafo(rmSemItem);
    for vInt := 0 to vRegras.Count - 1 do
      FeitosDaRegra(ADados, E, AArquivo, vRegras[vInt], PtrInt(vRegras.Objects[vInt]));
  finally
    vRegras.Free;
  end;
end;

procedure SecaoFeito(const ADados: TDadosRelatorio; E: TEscritor);
var
  vNomes: TStringList;
  vInt: integer;
begin
  E.Titulo(2, rmSecFeito);
  vNomes := NomesDeArquivos(ADados);
  try
    if vNomes.Count = 0 then
      E.Paragrafo(rmNenhumFeito);
    for vInt := 0 to vNomes.Count - 1 do
      FeitosDoArquivo(ADados, E, vNomes[vInt]);
  finally
    vNomes.Free;
  end;
end;

/// Manual items ordered by file and line (indexes into the result)
function OrdemDosManuais(AResultado: TResultadoMigracao): TStringList;
var
  vInt: integer;
  vItem: TItemManual;
begin
  Result := TStringList.Create;
  Result.Sorted := True;
  Result.Duplicates := dupAccept;
  for vInt := 0 to AResultado.ManualCount - 1 do
  begin
    vItem := AResultado.Manuais[vInt];
    Result.AddObject(LowerCase(vItem.Arquivo) + #1 + Format('%.8d', [vItem.Linha]) +
      #1 + Format('%.8d', [vInt]), TObject(PtrInt(vInt)));
  end;
end;

{ TGrupoManual }

constructor TGrupoManual.Create;
begin
  inherited Create;
  Trechos := TStringList.Create;
  Arquivos := TStringList.Create;
  Linhas := TStringList.Create;
end;

destructor TGrupoManual.Destroy;
var
  vInt: integer;
begin
  for vInt := 0 to Arquivos.Count - 1 do
    Arquivos.Objects[vInt].Free;
  Arquivos.Free;
  Linhas.Free;
  Trechos.Free;
  inherited Destroy;
end;

function FormatarLinhas(ALinhas: TStrings): string;
var
  vNums: array of integer;
  vInt, vJ, vTmp, vIni, vFim: integer;
  vParte: string;
begin
  Result := '';
  SetLength(vNums, 0);
  for vInt := 0 to ALinhas.Count - 1 do
  begin
    vTmp := StrToIntDef(ALinhas[vInt], 0);
    if vTmp <= 0 then
      Continue;
    SetLength(vNums, Length(vNums) + 1);
    vNums[High(vNums)] := vTmp;
  end;
  // ordenar (insercao: sao poucas linhas) e tirar repetidas
  for vInt := 1 to High(vNums) do
  begin
    vTmp := vNums[vInt];
    vJ := vInt - 1;
    while (vJ >= 0) and (vNums[vJ] > vTmp) do
    begin
      vNums[vJ + 1] := vNums[vJ];
      Dec(vJ);
    end;
    vNums[vJ + 1] := vTmp;
  end;
  vInt := 0;
  while vInt <= High(vNums) do
  begin
    vIni := vNums[vInt];
    vFim := vIni;
    while (vInt < High(vNums)) and (vNums[vInt + 1] <= vFim + 1) do
    begin
      Inc(vInt);
      vFim := vNums[vInt];
    end;
    if vFim > vIni then
      vParte := IntToStr(vIni) + '-' + IntToStr(vFim)
    else
      vParte := IntToStr(vIni);
    if Result <> '' then
      Result := Result + ', ';
    Result := Result + vParte;
    Inc(vInt);
  end;
end;

/// The text without its place: rules write 'In File.pas, line 13: do this'; what
/// follows the colon is the same for every place, so that is what is compared
/// and shown (the file and the lines are listed once, apart)
function TextoSemLugar(const ATexto, AArquivo: string; ALinha: integer): string;
var
  vPos: integer;
  vPrefixo: string;
begin
  Result := ATexto;
  vPos := Pos(': ', ATexto);
  if (vPos <= 0) or (vPos > 260) or (AArquivo = '') then
    Exit;
  vPrefixo := Copy(ATexto, 1, vPos - 1);
  if (Pos(ExtractFileName(StringReplace(AArquivo, '\', '/', [rfReplaceAll])), vPrefixo) = 0) and
     (Pos(AArquivo, vPrefixo) = 0) then
    Exit;
  if (ALinha > 0) and (Pos(IntToStr(ALinha), vPrefixo) = 0) then
    Exit;
  Result := Trim(Copy(ATexto, vPos + 2, MaxInt));
  if Result <> '' then
    Result[1] := UpCase(Result[1]);
end;

function ChaveDoGrupo(AItem: TItemManual): string;
begin
  Result := AItem.Regra + #1 +
    TextoSemLugar(AItem.Problema, AItem.Arquivo, AItem.Linha) + #1 +
    TextoSemLugar(AItem.Fazer, AItem.Arquivo, AItem.Linha) + #1 + AItem.Wiki;
end;

function AgruparManuais(AResultado: TResultadoMigracao): TObjectList;
var
  vOrdem, vChaves: TStringList;
  vInt, vInd, vArq: integer;
  vItem: TItemManual;
  vGrupo: TGrupoManual;
  vLista: TStringList;
begin
  Result := TObjectList.Create(True);
  vChaves := TStringList.Create;
  vOrdem := OrdemDosManuais(AResultado);
  try
    // as linhas de cada arquivo ficam em TStringList (numeros como texto)
    for vInt := 0 to vOrdem.Count - 1 do
    begin
      vItem := AResultado.Manuais[PtrInt(vOrdem.Objects[vInt])];
      vInd := vChaves.IndexOf(ChaveDoGrupo(vItem));
      if vInd < 0 then
      begin
        vGrupo := TGrupoManual.Create;
        vGrupo.Regra := vItem.Regra;
        vGrupo.Problema := TextoSemLugar(vItem.Problema, vItem.Arquivo, vItem.Linha);
        vGrupo.Fazer := TextoSemLugar(vItem.Fazer, vItem.Arquivo, vItem.Linha);
        vGrupo.Wiki := vItem.Wiki;
        Result.Add(vGrupo);
        vChaves.AddObject(ChaveDoGrupo(vItem), vGrupo);
      end
      else
        vGrupo := TGrupoManual(vChaves.Objects[vInd]);
      Inc(vGrupo.Total);
      if (Trim(vItem.Trecho) <> '') and (vGrupo.Trechos.IndexOf(vItem.Trecho) < 0) then
        vGrupo.Trechos.Add(vItem.Trecho);
      vArq := vGrupo.Arquivos.IndexOf(vItem.Arquivo);
      if vArq < 0 then
        vArq := vGrupo.Arquivos.AddObject(vItem.Arquivo, TStringList.Create);
      vLista := TStringList(vGrupo.Arquivos.Objects[vArq]);
      if vItem.Linha > 0 then
        vLista.Add(IntToStr(vItem.Linha));
    end;
    for vInt := 0 to Result.Count - 1 do
    begin
      vGrupo := TGrupoManual(Result[vInt]);
      for vArq := 0 to vGrupo.Arquivos.Count - 1 do
        vGrupo.Linhas.Add(FormatarLinhas(TStringList(vGrupo.Arquivos.Objects[vArq])));
    end;
  finally
    vOrdem.Free;
    vChaves.Free;
  end;
end;

procedure LinhasDoGrupo(AGrupo: TGrupoManual; ASaida: TStrings);
var
  vInt: integer;
begin
  for vInt := 0 to AGrupo.Arquivos.Count - 1 do
  begin
    if AGrupo.Arquivos[vInt] <> '' then
      ASaida.Add(rmArquivo + ': ' + StringReplace(AGrupo.Arquivos[vInt], '\', '/',
        [rfReplaceAll]))
    else
      ASaida.Add(rmArquivo + ': ' + rmProjeto);
    if AGrupo.Linhas[vInt] <> '' then
      ASaida.Add(rmLinhasDe + ': ' + AGrupo.Linhas[vInt]);
  end;
  ASaida.Add(rmProblema + ': ' + AGrupo.Problema);
end;

procedure ItemManual(const ADados: TDadosRelatorio; E: TEscritor; AGrupo: TGrupoManual);
var
  vInt: integer;
  vArquivo, vLink: string;
begin
  if AGrupo.Total > 1 then
    E.Titulo(3, AGrupo.Regra + ' - ' + Format(rmOcorrencias, [AGrupo.Total]))
  else
    E.Titulo(3, AGrupo.Regra);
  for vInt := 0 to AGrupo.Arquivos.Count - 1 do
  begin
    vArquivo := NomeRelativo(ADados, AGrupo.Arquivos[vInt]);
    if vArquivo = '' then
      vArquivo := rmProjeto;
    E.ItemRotulado(rmArquivo, vArquivo, True);
    if AGrupo.Linhas[vInt] <> '' then
      E.ItemRotulado(rmLinhasDe, AGrupo.Linhas[vInt], False);
  end;
  E.ParagrafoRotulado(rmProblema, AGrupo.Problema);
  E.ParagrafoRotulado(rmFazer, AGrupo.Fazer);
  if AGrupo.Trechos.Count > 0 then
    E.Paragrafo(rmTrecho + ':');
  for vInt := 0 to AGrupo.Trechos.Count - 1 do
    E.Bloco(AGrupo.Trechos[vInt]);
  vLink := LinkDaWiki(AGrupo.Wiki);
  if vLink <> '' then
    E.Ligacao(rmWiki, vLink);
end;

procedure SecaoManual(const ADados: TDadosRelatorio; E: TEscritor);
var
  vGrupos: TObjectList;
  vInt: integer;
begin
  E.Titulo(2, rmSecManual);
  if ADados.Resultado.ManualCount = 0 then
    E.Paragrafo(rmNenhumManual);
  vGrupos := AgruparManuais(ADados.Resultado);
  try
    for vInt := 0 to vGrupos.Count - 1 do
      ItemManual(ADados, E, TGrupoManual(vGrupos[vInt]));
  finally
    vGrupos.Free;
  end;
end;

/// First sentence of a text, to summarise it
function PrimeiraFrase(const ATexto: string): string;
var
  vPos: integer;
begin
  Result := Trim(UmaLinha(ATexto));
  vPos := Pos('. ', Result);
  if vPos > 0 then
    Result := Copy(Result, 1, vPos);
  if Length(Result) > 220 then
    Result := Copy(Result, 1, 217) + '...';
end;

procedure ConsolidarComportamentos(AResultado: TResultadoMigracao;
  AVisiveis: TList; out AResumo: string);
var
  vInt, vOutro: integer;
  vItem: TItemComportamento;
  vUltimo: string;
begin
  AResumo := '';
  for vInt := 0 to AResultado.ComportamentoCount - 1 do
  begin
    vItem := AResultado.Comportamentos[vInt];
    vUltimo := vItem.Passo;
    if vItem.Topico <> '' then
      // o ultimo passo que falou do assunto e o que vale para o destino
      for vOutro := AResultado.ComportamentoCount - 1 downto vInt + 1 do
        if SameText(AResultado.Comportamentos[vOutro].Topico, vItem.Topico) then
        begin
          vUltimo := AResultado.Comportamentos[vOutro].Passo;
          Break;
        end;
    if SameText(vUltimo, vItem.Passo) then
      AVisiveis.Add(vItem)
    else
    begin
      if AResumo <> '' then
        AResumo := AResumo + LineEnding;
      AResumo := AResumo + '- ' + Format(rmIntermediariaItem,
        [vItem.Passo, PrimeiraFrase(vItem.Descricao)]);
    end;
  end;
  if AResumo <> '' then
    AResumo := rmIntermediarias + LineEnding + AResumo;
end;

procedure SecaoComportamento(const ADados: TDadosRelatorio; E: TEscritor);
var
  vInt: integer;
  vItem: TItemComportamento;
  vLink, vResumo: string;
  vVisiveis: TList;
  vLinhas: TStringList;
begin
  E.Titulo(2, rmSecComportamento);
  if ADados.Resultado.ComportamentoCount = 0 then
    E.Paragrafo(rmNenhumComportamento);
  vVisiveis := TList.Create;
  try
    ConsolidarComportamentos(ADados.Resultado, vVisiveis, vResumo);
    for vInt := 0 to vVisiveis.Count - 1 do
    begin
      vItem := TItemComportamento(vVisiveis[vInt]);
      E.Titulo(3, vItem.Id);
      E.Paragrafo(vItem.Descricao);
      if Trim(vItem.Fazer) <> '' then
        E.ParagrafoRotulado(rmFazer, vItem.Fazer);
      vLink := LinkDaWiki(vItem.Wiki);
      if vLink <> '' then
        E.Ligacao(rmWiki, vLink);
    end;
  finally
    vVisiveis.Free;
  end;
  if vResumo <> '' then
  begin
    vLinhas := TStringList.Create;
    try
      vLinhas.Text := vResumo;
      E.Paragrafo(vLinhas[0]);
      for vInt := 1 to vLinhas.Count - 1 do
        E.Item(0, Copy(vLinhas[vInt], 3, MaxInt));
    finally
      vLinhas.Free;
    end;
  end;
end;

procedure SecaoIgnorados(const ADados: TDadosRelatorio; E: TEscritor);
var
  vInt: integer;
  vArq: TArquivoMigrado;
  vTitulo: boolean;
begin
  if ADados.Conjunto = nil then
    Exit;
  vTitulo := False;
  for vInt := 0 to ADados.Conjunto.Count - 1 do
  begin
    vArq := ADados.Conjunto[vInt];
    if not vArq.Ignorado then
      Continue;
    if not vTitulo then
      E.Titulo(2, rmSecIgnorados);
    vTitulo := True;
    E.ItemMono(0, vArq.Relativo, vArq.Motivo);
  end;
end;

procedure MontarRelatorio(const ADados: TDadosRelatorio; E: TEscritor);
begin
  E.Inicio(Format(rmTitulo, [NomeDaOrigem(ADados.Resultado), ADados.Resultado.Para]),
           ADados.Resultado.Idioma);
  SecaoErros(ADados, E);
  SecaoCabecalho(ADados, E);
  SecaoFeito(ADados, E);
  SecaoManual(ADados, E);
  SecaoComportamento(ADados, E);
  SecaoIgnorados(ADados, E);
  if ADados.Gravado then
    E.Paragrafo(rmRodape);
  E.Fim;
end;

function GerarComEscritor(const ADados: TDadosRelatorio; E: TEscritor): string;
begin
  try
    MontarRelatorio(ADados, E);
    Result := StringReplace(E.Saida, #10, LineEnding, [rfReplaceAll]);
  finally
    E.Free;
  end;
end;

function GerarMarkdown(const ADados: TDadosRelatorio): string;
begin
  Result := GerarComEscritor(ADados, TEscritorMarkdown.Create);
end;

function GerarHTML(const ADados: TDadosRelatorio): string;
begin
  Result := GerarComEscritor(ADados, TEscritorHtml.Create);
end;

procedure GravarTexto(const ACaminho, ATexto: string);
var
  vFluxo: TFileStream;
begin
  vFluxo := TFileStream.Create(ACaminho, fmCreate);
  try
    if ATexto <> '' then
      vFluxo.WriteBuffer(ATexto[1], Length(ATexto));
  finally
    vFluxo.Free;
  end;
end;

function GravarRelatorio(const APasta: string; const ADados: TDadosRelatorio;
  out AHtml, AErro: string): boolean;
begin
  Result := False;
  AErro := '';
  AHtml := IncludeTrailingPathDelimiter(APasta) +
    NomeRelatorio(ADados.Resultado.De, ADados.Resultado.Para, 'html');
  try
    GravarTexto(AHtml, GerarHTML(ADados));
    Result := True;
  except
    on E: Exception do
      AErro := E.Message;
  end;
end;

end.
