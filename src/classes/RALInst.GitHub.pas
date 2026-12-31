/// RAL versions on GitHub and the download of each one. The API (60 requests
/// per hour per IP, without a token) is only used to list releases, tags and
/// branches and, at run time, to learn the commit of each submodule. Every
/// answer is cached: a recent query (ValidadeCache) does not even reach the
/// network, and the tree of a tag, which never changes, is kept forever. After
/// that the request carries the ETag (If-None-Match) and a 304 saves bandwidth,
/// but without a token it still counts against the limit (checked on
/// 2026-09-22). Without network or quota the cache serves, and the warning says
/// so. Tags, branches and their commits also come from the git protocol
/// (info/refs), which does not count against the limit: it is asked first where
/// it is enough, and stands in for the API when the quota is gone.
/// The code comes from codeload.github.com (where the API zipball
/// redirects), which does not count against the limit. The zip is cached: the
/// catalog of the choice screens is read from it, and it is what goes into the
/// chosen folder, so nothing is downloaded twice.
unit RALInst.GitHub;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Contnrs, fpjson,
  RALInst.HTTP, RALInst.Processo;

type
  /// Kind of RAL version.
  TTipoVersao = (tvEstavel, tvPreLancamento, tvTag, tvRamo);

  /// One RAL version: release, tag or branch.
  TVersaoRAL = class
  public
    /// yyyy-mm-dd, when there is a release
    Data: string;
    /// The newest stable one: the screen's default
    Recomendada: boolean;
    /// As GitHub writes it: 'v1.0', '1.1', 'dev'
    Ref: string;
    Tipo: TTipoVersao;
    Titulo: string;
    /// Text for the version list
    function Descricao: string;
    /// F16: goes in the "others" group of the list: a pre-release, an old tag
    /// (before 1.0, or with a suffix: 0.9.11-alpha, 0.12.4) or a branch
    function Outra: boolean;
    /// Name of this version's folder inside <folder>/PascalRAL
    function NomePasta: string;
  end;

  /// The versions of a repository, owned by the list.
  TVersoesRAL = class(TObjectList)
  private
    function GetItem(AIndex: integer): TVersaoRAL;
  public
    /// The version with that ref; nil if none
    function Buscar(const ARef: string): TVersaoRAL;
    /// The recommended version; nil if none
    function Recomendada: TVersaoRAL;

    property Items[AIndex: integer]: TVersaoRAL read GetItem; default;
  end;

  /// Access to one GitHub repository: versions, zips and submodules.
  TRepoGitHub = class
  private
    FAviso: string;
    FDono: string;
    FErro: string;
    FLog: TLogLinha;
    FOnProgresso: TProgressoHTTP;
    FPastaCache: string;
    FRepo: string;
    FRequisicoes: integer;
    FSomenteCache: boolean;
    /// Cache file of a kind (api, zip) and key
    function ArquivoCache(const ATipo, AChave, AExtensao: string): string;
    /// Passes the line to Log when assigned
    procedure Logar(const ALinha: string);
    /// HTTP client with the API headers (and GITHUB_TOKEN, when set)
    function NovoCliente(AAPI: boolean): TClienteHTTP;
    /// The cached zip of a ref
    function ArquivoZip(const ARef: string): string;
    /// Fills the list without the API: tags and branches from ListarRefs, the
    /// stable release from the releases/latest page
    function ListarSemAPI(AVersoes: TVersoesRAL): boolean;
    /// The newest stable release, from the page GitHub redirects to; '' if none
    function ReleaseDaPagina: string;
    /// Commit of the branch's head ('' when it could not be asked; Aviso says why)
    function ShaDoRamo(const ARef: string): string;
  public
    constructor Create(const ADono, ARepo: string);
    /// The zip of the ref, in the cache; ARecarregar downloads again even with
    /// a copy (a branch changes with every commit; a tag or commit does not)
    function BaixarZip(const ARef: string; ARecarregar: boolean;
      out AArquivo: string): boolean;
    /// The version of a ref that is already downloaded and is not a branch,
    /// from the cached lists, with no request at all (a tag or a commit never
    /// changes: nothing to check). The caller owns AVersao. False when the
    /// zip, the cached lists or the ref do not allow it
    function VersaoEmCache(const ARef: string; out AVersao: TVersaoRAL): boolean;
    /// Every branch and tag with its commit, 'heads/dev=sha' and
    /// 'tags/v1.2.1=sha', by the git protocol: no API request
    function ListarRefs(ALista: TStrings): boolean;
    /// Releases, tags and branches with code, in display order
    function ListarVersoes(AVersoes: TVersoesRAL): boolean;
    /// One GitHub API query (path after /repos/<owner>/<repo>/), with the disk
    /// cache. AValidade in minutes: a cache newer than that does not reach the
    /// network; -1 = forever. Without network the cache serves (Aviso says
    /// from when)
    function ObterAPI(const ACaminho: string; AValidade: integer;
      out AJSON: TJSONData): boolean;
    /// Commit of one submodule at the ref, from the page of the folder it is
    /// in: for when the API has no quota left. '' when the page does not say
    function SubmoduloDaPagina(const ARef, ACaminho: string): string;
    /// Commit of every submodule at the ref, 'path=sha'
    function Submodulos(const ARef: string; ARamo: boolean; ALista: TStrings): boolean;

    /// The last operation worked, with a caveat (list from the cache)
    property Aviso: string read FAviso;
    property Dono: string read FDono;
    /// Why the last operation failed
    property Erro: string read FErro;
    property Log: TLogLinha read FLog write FLog;
    property PastaCache: string read FPastaCache write FPastaCache;
    property Repo: string read FRepo;
    /// Requests that really went to the network (cache hits do not count)
    property Requisicoes: integer read FRequisicoes;
    /// Never reaches the network: the cache serves, whatever its age
    property SomenteCache: boolean read FSomenteCache write FSomenteCache;
    property OnProgresso: TProgressoHTTP read FOnProgresso write FOnProgresso;
  end;

const
  DonoRAL = 'OpenSourceCommunityBrasil';
  /// Branches of the RAL repository that are not the components' code
  RamosSemCodigo: array[0..5] of string = (
    'documentation', 'external', 'installer', 'migrator', 'tests', 'gh-pages');
  RepoRAL = 'PascalRAL';
  /// Minutes an API query stays valid without asking again
  ValidadeCache = 10;
  /// Minutes the lists of releases and tags stay valid (they rarely change)
  ValidadeLista = 30;

/// Compares versions the way tags come: 'v1.10' > '1.9' > '1.9-beta'
function CompararTags(const A, B: string): integer;
/// The installer's cache folder: the "temp" beside the executable
function PastaCacheInstalador: string;
/// 'https://github.com/owner/repo(.git)' -> owner and repo; False if not GitHub
function RepoDaURL(const AURL: string; out ADono, ARepo: string): boolean;
/// A ref that is a full commit (40 hex digits): it never changes
function RefDeCommit(const ARef: string): boolean;
/// A zip that is whole enough to be reused: the zip signature and some size
function ZipValido(const AArquivo: string): boolean;

implementation

uses
  jsonparser, md5, DateUtils, Math, RegExpr, StrUtils,
  RALInst.Mensagens;

function PastaCacheInstalador: string;
begin
  Result := PastaTempInstalador;
end;

function RefDeCommit(const ARef: string): boolean;
var
  vInt: integer;
begin
  Result := Length(ARef) = 40;
  if Result then
    for vInt := 1 to 40 do
      if not (ARef[vInt] in ['0'..'9', 'a'..'f', 'A'..'F']) then
        Exit(False);
end;

function ZipValido(const AArquivo: string): boolean;
var
  vArq: TFileStream;
  vAssinatura: word;
begin
  Result := False;
  if not FileExists(AArquivo) then
    Exit;
  try
    vArq := TFileStream.Create(AArquivo, fmOpenRead or fmShareDenyNone);
    try
      // o fim do zip (22 bytes) existe em todo zip inteiro
      if vArq.Size < 22 then
        Exit;
      vAssinatura := 0;
      vArq.ReadBuffer(vAssinatura, 2);
      Result := vAssinatura = $4B50;
    finally
      vArq.Free;
    end;
  except
    Result := False;
  end;
end;

function SemV(const ATag: string): string;
begin
  Result := Trim(ATag);
  if (Result <> '') and (Result[1] in ['v', 'V']) and (Length(Result) > 1) and
     (Result[2] in ['0'..'9']) then
    Delete(Result, 1, 1);
end;

function CompararTags(const A, B: string): integer;

  procedure Separar(const ATag: string; out ANumeros: TStringArray;
    out ASufixo: string);
  var
    vTexto: string;
    vPos: integer;
  begin
    vTexto := SemV(ATag);
    vPos := 1;
    while (vPos <= Length(vTexto)) and (vTexto[vPos] in ['0'..'9', '.']) do
      Inc(vPos);
    ANumeros := Copy(vTexto, 1, vPos - 1).Split('.');
    ASufixo := Copy(vTexto, vPos, MaxInt);
  end;

var
  vNumA, vNumB: TStringArray;
  vSufA, vSufB: string;
  vInt, vA, vB: integer;
begin
  Separar(A, vNumA, vSufA);
  Separar(B, vNumB, vSufB);
  vInt := 0;
  while (vInt < Length(vNumA)) or (vInt < Length(vNumB)) do
  begin
    vA := 0;
    vB := 0;
    if vInt < Length(vNumA) then
      vA := StrToIntDef(vNumA[vInt], 0);
    if vInt < Length(vNumB) then
      vB := StrToIntDef(vNumB[vInt], 0);
    if vA <> vB then
      Exit(vA - vB);
    Inc(vInt);
  end;
  // '1.0' vem depois de '1.0-beta'
  if (vSufA = '') and (vSufB <> '') then
    Exit(1);
  if (vSufA <> '') and (vSufB = '') then
    Exit(-1);
  Result := CompareText(vSufA, vSufB);
end;

function RepoDaURL(const AURL: string; out ADono, ARepo: string): boolean;
var
  vTexto: string;
  vPartes: TStringArray;
begin
  Result := False;
  ADono := '';
  ARepo := '';
  vTexto := Trim(AURL);
  if Pos('github.com', LowerCase(vTexto)) = 0 then
    Exit;
  // https://github.com/dono/repo(.git) ou git@github.com:dono/repo.git
  vTexto := Copy(vTexto, Pos('github.com', LowerCase(vTexto)) + 11, MaxInt);
  if (vTexto <> '') and (vTexto[Length(vTexto)] = '/') then
    Delete(vTexto, Length(vTexto), 1);
  if LowerCase(ExtractFileExt(vTexto)) = '.git' then
    vTexto := ChangeFileExt(vTexto, '');
  vPartes := vTexto.Split('/');
  if Length(vPartes) < 2 then
    Exit;
  ADono := vPartes[0];
  ARepo := vPartes[1];
  Result := (ADono <> '') and (ARepo <> '');
end;

function SemCaracteresRuins(const ATexto: string): string;
var
  vInt: integer;
begin
  Result := ATexto;
  for vInt := 1 to Length(Result) do
    if not (Result[vInt] in ['A'..'Z', 'a'..'z', '0'..'9', '.', '-', '_']) then
      Result[vInt] := '_';
end;

function DataCurta(const AData: string): string;
begin
  // '2026-09-19T15:47:55Z' -> '19/09/2026'
  if Length(AData) >= 10 then
    Result := Copy(AData, 9, 2) + '/' + Copy(AData, 6, 2) + '/' + Copy(AData, 1, 4)
  else
    Result := AData;
end;

{ TVersaoRAL }

function TVersaoRAL.Descricao: string;
begin
  Result := Ref;
  case Tipo of
    tvEstavel:
      if Recomendada then
        Result := Format(cmVersaoEstavelRecente, [Ref])
      else
        Result := Format(cmVersaoEstavel, [Ref]);
    tvPreLancamento:
      Result := Format(cmVersaoPreLancamento, [Ref]);
    tvTag:
      Result := Format(cmVersaoTag, [Ref]);
    tvRamo:
      Result := Format(cmVersaoRamo, [Ref]);
  end;
  if Data <> '' then
    Result := Result + ', ' + DataCurta(Data);
end;

function TVersaoRAL.Outra: boolean;
var
  vRef: string;
begin
  case Tipo of
    tvEstavel:
      Result := False;
    tvTag:
      begin
        vRef := SemV(Ref);
        // 0.12.4, 0.9.11-alpha: de antes da 1.0, ou com sufixo
        Result := (vRef = '') or not (vRef[1] in ['1'..'9']) or (Pos('-', vRef) > 0);
      end;
  else
    Result := True;
  end;
end;

function TVersaoRAL.NomePasta: string;
begin
  Result := SemCaracteresRuins(Ref);
end;

{ TVersoesRAL }

function TVersoesRAL.GetItem(AIndex: integer): TVersaoRAL;
begin
  Result := TVersaoRAL(inherited Items[AIndex]);
end;

function TVersoesRAL.Recomendada: TVersaoRAL;
var
  vInt: integer;
begin
  Result := nil;
  for vInt := 0 to Pred(Count) do
    if Items[vInt].Recomendada then
      Exit(Items[vInt]);
end;

function TVersoesRAL.Buscar(const ARef: string): TVersaoRAL;
var
  vInt: integer;
begin
  Result := nil;
  for vInt := 0 to Pred(Count) do
    if SameText(Items[vInt].Ref, ARef) then
      Exit(Items[vInt]);
end;

function OrdemVersoes(A, B: Pointer): integer;
var
  vA, vB: TVersaoRAL;

  function RamoNumerico(AVersao: TVersaoRAL): boolean;
  begin
    Result := (AVersao.Ref <> '') and (SemV(AVersao.Ref)[1] in ['0'..'9']);
  end;

  function Peso(AVersao: TVersaoRAL): integer;
  begin
    if AVersao.Recomendada then
      Exit(0);
    // F16: estaveis (releases e tags 1.x), depois o grupo "outras"
    case AVersao.Tipo of
      tvEstavel: Result := 1;
      tvTag:
        if AVersao.Outra then
          Result := 4
        else
          Result := 2;
      tvPreLancamento: Result := 3;
    else
      // dev e master antes dos outros ramos; os de numero (o 2.0, a proxima
      // versao) logo depois, do mais novo ao mais velho
      if SameText(AVersao.Ref, 'dev') or SameText(AVersao.Ref, 'master') then
        Result := 5
      else if RamoNumerico(AVersao) then
        Result := 6
      else
        Result := 7;
    end;
  end;

begin
  vA := TVersaoRAL(A);
  vB := TVersaoRAL(B);
  Result := Peso(vA) - Peso(vB);
  if Result <> 0 then
    Exit;
  if (vA.Tipo = tvRamo) and not RamoNumerico(vA) then
    Result := CompareText(vA.Ref, vB.Ref)
  else
    Result := CompararTags(vB.Ref, vA.Ref);
end;

{ TRepoGitHub }

constructor TRepoGitHub.Create(const ADono, ARepo: string);
begin
  inherited Create;
  FDono := ADono;
  FRepo := ARepo;
  FPastaCache := PastaCacheInstalador;
end;

procedure TRepoGitHub.Logar(const ALinha: string);
begin
  if Assigned(FLog) then
    FLog(ALinha);
end;

function TRepoGitHub.NovoCliente(AAPI: boolean): TClienteHTTP;
var
  vToken: string;
begin
  Result := TClienteHTTP.Create;
  Result.OnProgresso := FOnProgresso;
  if AAPI then
  begin
    Result.Cabecalhos.Add('Accept: application/vnd.github+json');
    Result.Cabecalhos.Add('X-GitHub-Api-Version: 2022-11-28');
    // com token o limite sobe de 60 para 5000 pedidos por hora
    vToken := GetEnvironmentVariable('GITHUB_TOKEN');
    if vToken <> '' then
      Result.Cabecalhos.Add('Authorization: Bearer ' + vToken);
  end;
end;

function TRepoGitHub.ArquivoCache(const ATipo, AChave, AExtensao: string): string;
begin
  Result := FPastaCache + ATipo + PathDelim + SemCaracteresRuins(AChave) + AExtensao;
end;

function TRepoGitHub.ArquivoZip(const ARef: string): string;
begin
  Result := ArquivoCache('zip', FDono + '-' + FRepo + '-' + ARef, '.zip');
end;

function TRepoGitHub.ShaDoRamo(const ARef: string): string;
var
  vJSON: TJSONData;
  vRefs: TStringList;
begin
  Result := '';
  FAviso := '';
  // o git diz o commit do ramo sem gastar a cota da API
  vRefs := TStringList.Create;
  try
    if ListarRefs(vRefs) then
      Result := vRefs.Values['heads/' + ARef];
  finally
    vRefs.Free;
  end;
  if Result <> '' then
    Exit;
  if not ObterAPI('commits/' + ARef, ValidadeCache, vJSON) then
    Exit;
  try
    // com aviso a resposta veio do cache velho: nao diz do ramo de agora
    if (vJSON is TJSONObject) and (FAviso = '') then
      Result := TJSONObject(vJSON).Get('sha', '');
  finally
    vJSON.Free;
  end;
end;

function TRepoGitHub.ObterAPI(const ACaminho: string; AValidade: integer;
  out AJSON: TJSONData): boolean;
var
  vCli: TClienteHTTP;
  vURL, vCache, vEtagArq, vTexto, vReset: string;
  vEtag: TStringList;
  vOk: boolean;
begin
  Result := False;
  AJSON := nil;
  vURL := Format('https://api.github.com/repos/%s/%s/%s', [FDono, FRepo, ACaminho]);
  vCache := ArquivoCache('api', MD5Print(MD5String(vURL)), '.json');
  vEtagArq := ChangeFileExt(vCache, '.etag');
  if FSomenteCache then
  begin
    if not FileExists(vCache) then
    begin
      FErro := Format(emGitHubSemCache, [ACaminho]);
      Exit;
    end;
    AValidade := -1;
  end;

  vEtag := TStringList.Create;
  vCli := NovoCliente(True);
  try
    vTexto := '';
    if FileExists(vCache) and ((AValidade < 0) or
       (MinutesBetween(Now, FileDateToDateTime(FileAge(vCache))) < AValidade)) then
    begin
      with TStringList.Create do
      try
        LoadFromFile(vCache);
        vTexto := Text;
      finally
        Free;
      end;
      try
        AJSON := GetJSON(vTexto);
        Exit(True);
      except
        // cache corrompido: pergunta de novo
        FreeAndNil(AJSON);
      end;
    end;
    if FSomenteCache then
    begin
      FErro := Format(emGitHubSemCache, [ACaminho]);
      Exit;
    end;

    if FileExists(vCache) and FileExists(vEtagArq) then
    begin
      vEtag.LoadFromFile(vEtagArq);
      if Trim(vEtag.Text) <> '' then
        vCli.Cabecalhos.Add('If-None-Match: ' + Trim(vEtag.Text));
    end;

    Inc(FRequisicoes);
    vOk := vCli.ObterTexto(vURL, vTexto);
    if vOk and (vCli.Status = 200) then
    begin
      ForceDirectories(ExtractFilePath(vCache));
      vEtag.Text := vCli.Cabecalho('ETag');
      with TStringList.Create do
      try
        Text := vTexto;
        SaveToFile(vCache);
      finally
        Free;
      end;
      vEtag.SaveToFile(vEtagArq);
    end
    else if vOk and (vCli.Status = 304) then
      // nada mudou desde a ultima vez: o cache vale, e o pedido nao contou
      vTexto := ''
    else
    begin
      if (vCli.Status = 403) or (vCli.Status = 429) then
      begin
        vReset := vCli.Cabecalho('X-RateLimit-Reset');
        if vCli.Cabecalho('X-RateLimit-Remaining') = '0' then
          FErro := Format(emGitHubLimite,
            [Max(1, (StrToInt64Def(vReset, 0) - DateTimeToUnix(Now, False)) div 60 + 1)])
        else
          FErro := Format(emGitHubRecusou, [vCli.Erro]);
      end
      else if vCli.Status = 404 then
        FErro := Format(emGitHubNaoExiste, [ACaminho])
      else
        FErro := Format(emGitHubSemResposta, [vCli.Erro]);

      // 404 e resposta de verdade; o resto pode ser rede ou cota, e o cache
      // de uma consulta anterior e melhor do que nada
      if (vCli.Status = 404) or not FileExists(vCache) then
        Exit;
      FAviso := Format(wmGitHubCache, [FErro,
        FormatDateTime('dd/mm/yyyy hh:nn', FileDateToDateTime(FileAge(vCache)))]);
      FErro := '';
      vTexto := '';
    end;

    if vTexto = '' then
      with TStringList.Create do
      try
        LoadFromFile(vCache);
        vTexto := Text;
      finally
        Free;
      end;

    try
      AJSON := GetJSON(vTexto);
      Result := True;
    except
      on E: Exception do
        FErro := Format(emGitHubInvalida, [E.Message]);
    end;
  finally
    vCli.Free;
    vEtag.Free;
  end;
end;

function TRepoGitHub.ListarRefs(ALista: TStrings): boolean;
var
  vCli: TClienteHTTP;
  vCache, vTexto, vRef: string;
  vLinhas: TStringList;
  vInt, vPos: integer;
begin
  ALista.Clear;
  vCache := ArquivoCache('api', MD5Print(MD5String(FDono + '/' + FRepo)), '.refs');
  if FileExists(vCache) and (FSomenteCache or
     (MinutesBetween(Now, FileDateToDateTime(FileAge(vCache))) < ValidadeCache)) then
    ALista.LoadFromFile(vCache);
  Result := ALista.Count > 0;
  if Result or FSomenteCache then
    Exit;

  vCli := NovoCliente(False);
  vLinhas := TStringList.Create;
  try
    Inc(FRequisicoes);
    if not vCli.ObterTexto(Format('https://github.com/%s/%s/info/refs?service=git-upload-pack',
                                  [FDono, FRepo]), vTexto) then
      Exit;
    // cada linha: 4 digitos de tamanho, o commit, um espaco e o nome da ref
    vLinhas.Text := vTexto;
    for vInt := 0 to Pred(vLinhas.Count) do
    begin
      vPos := Pos(' refs/', vLinhas[vInt]);
      if vPos <= 40 then
        Continue;
      vRef := Trim(Copy(vLinhas[vInt], vPos + 6, MaxInt));
      // refs/pull e a linha '^{}' (o commit de uma tag anotada) nao interessam
      if (Pos('^', vRef) = 0) and
         ((Pos('heads/', vRef) = 1) or (Pos('tags/', vRef) = 1)) then
        ALista.Add(vRef + '=' + Copy(vLinhas[vInt], vPos - 40, 40));
    end;
    Result := ALista.Count > 0;
    if Result then
    begin
      ForceDirectories(ExtractFilePath(vCache));
      ALista.SaveToFile(vCache);
    end;
  finally
    vLinhas.Free;
    vCli.Free;
  end;
end;

function TRepoGitHub.ReleaseDaPagina: string;
var
  vCli: TClienteHTTP;
  vTexto: string;
  vTag: TRegExpr;
begin
  Result := '';
  vCli := NovoCliente(False);
  vTag := TRegExpr.Create('property="og:url" content="[^"]*/releases/tag/([^"]+)"');
  try
    Inc(FRequisicoes);
    // sem nenhum release o GitHub responde com a lista vazia, sem a tag
    if vCli.ObterTexto(Format('https://github.com/%s/%s/releases/latest',
                              [FDono, FRepo]), vTexto) and vTag.Exec(vTexto) then
      Result := vTag.Match[1];
  finally
    vTag.Free;
    vCli.Free;
  end;
end;

function TRepoGitHub.SubmoduloDaPagina(const ARef, ACaminho: string): string;
var
  vCli: TClienteHTTP;
  vTexto: string;
  vCommit: TRegExpr;
begin
  Result := '';
  if FSomenteCache then
    Exit;
  vCli := NovoCliente(False);
  vCommit := TRegExpr.Create('"path":"' + QuoteRegExprMetaChars(ACaminho) +
    '","contentType":"submodule","submoduleUrl":"[^"]*/tree/([0-9a-f]{40})"');
  try
    Inc(FRequisicoes);
    if vCli.ObterTexto(Format('https://github.com/%s/%s/tree/%s/%s', [FDono, FRepo, ARef,
         Copy(ACaminho, 1, LastDelimiter('/', ACaminho) - 1)]), vTexto) and
       vCommit.Exec(vTexto) then
      Result := vCommit.Match[1];
  finally
    vCommit.Free;
    vCli.Free;
  end;
end;

function TRepoGitHub.ListarSemAPI(AVersoes: TVersoesRAL): boolean;
var
  vRefs: TStringList;
  vInt, vRamo: integer;
  vRef, vEstavel: string;
  vVersao: TVersaoRAL;
  vRamoDoGit, vSemCodigo: boolean;
begin
  vRefs := TStringList.Create;
  try
    Result := not FSomenteCache and ListarRefs(vRefs);
    if not Result then
      Exit;
    vEstavel := ReleaseDaPagina;
    for vInt := 0 to Pred(vRefs.Count) do
    begin
      vRef := vRefs.Names[vInt];
      vRamoDoGit := Pos('heads/', vRef) = 1;
      vRef := Copy(vRef, Pos('/', vRef) + 1, MaxInt);
      vSemCodigo := False;
      if vRamoDoGit then
        for vRamo := Low(RamosSemCodigo) to High(RamosSemCodigo) do
          if SameText(vRef, RamosSemCodigo[vRamo]) then
            vSemCodigo := True;
      if vSemCodigo or (AVersoes.Buscar(vRef) <> nil) then
        Continue;
      vVersao := TVersaoRAL.Create;
      vVersao.Ref := vRef;
      if vRamoDoGit then
        vVersao.Tipo := tvRamo
      else if (vEstavel <> '') and SameText(vRef, vEstavel) then
        vVersao.Tipo := tvEstavel
      else
        vVersao.Tipo := tvTag;
      AVersoes.Add(vVersao);
    end;
  finally
    vRefs.Free;
  end;
end;

function TRepoGitHub.ListarVersoes(AVersoes: TVersoesRAL): boolean;
var
  vJSON: TJSONData;
  vInt, vRamo: integer;
  vItem: TJSONObject;
  vVersao, vMelhor: TVersaoRAL;
  vRef: string;
  vPelaAPI, vSemCodigo: boolean;
begin
  Result := False;
  FErro := '';
  FAviso := '';
  AVersoes.Clear;

  // releases: o que foi publicado de proposito, estavel ou pre-lancamento
  vPelaAPI := ObterAPI('releases?per_page=100', ValidadeLista, vJSON);
  if not vPelaAPI then
  begin
    // sem cota e sem nada guardado: o git diz as tags e os ramos
    if not ListarSemAPI(AVersoes) then
      Exit;
    FErro := '';
  end
  else
  try
    if vJSON is TJSONArray then
      for vInt := 0 to Pred(TJSONArray(vJSON).Count) do
      begin
        vItem := TJSONArray(vJSON).Objects[vInt];
        if vItem.Get('draft', False) then
          Continue;
        vVersao := TVersaoRAL.Create;
        vVersao.Ref := vItem.Get('tag_name', '');
        vVersao.Titulo := vItem.Get('name', '');
        vVersao.Data := Copy(vItem.Get('published_at', ''), 1, 10);
        if vItem.Get('prerelease', False) then
          vVersao.Tipo := tvPreLancamento
        else
          vVersao.Tipo := tvEstavel;
        AVersoes.Add(vVersao);
      end;
  finally
    vJSON.Free;
  end;

  // tags sem release
  if vPelaAPI and ObterAPI('tags?per_page=100', ValidadeLista, vJSON) then
  try
    if vJSON is TJSONArray then
      for vInt := 0 to Pred(TJSONArray(vJSON).Count) do
      begin
        vRef := TJSONArray(vJSON).Objects[vInt].Get('name', '');
        if (vRef = '') or (AVersoes.Buscar(vRef) <> nil) then
          Continue;
        vVersao := TVersaoRAL.Create;
        vVersao.Ref := vRef;
        vVersao.Tipo := tvTag;
        AVersoes.Add(vVersao);
      end;
  finally
    vJSON.Free;
  end;

  // ramos, para quem acompanha o desenvolvimento
  if vPelaAPI and ObterAPI('branches?per_page=100', ValidadeCache, vJSON) then
  try
    if vJSON is TJSONArray then
      for vInt := 0 to Pred(TJSONArray(vJSON).Count) do
      begin
        vRef := TJSONArray(vJSON).Objects[vInt].Get('name', '');
        vSemCodigo := vRef = '';
        for vRamo := Low(RamosSemCodigo) to High(RamosSemCodigo) do
          if SameText(vRef, RamosSemCodigo[vRamo]) then
            vSemCodigo := True;
        if vSemCodigo or (AVersoes.Buscar(vRef) <> nil) then
          Continue;
        vVersao := TVersaoRAL.Create;
        vVersao.Ref := vRef;
        vVersao.Tipo := tvRamo;
        AVersoes.Add(vVersao);
      end;
  finally
    vJSON.Free;
  end;

  // a recomendada: a estavel de numero mais alto
  vMelhor := nil;
  for vInt := 0 to Pred(AVersoes.Count) do
    if (AVersoes[vInt].Tipo = tvEstavel) and
       ((vMelhor = nil) or (CompararTags(AVersoes[vInt].Ref, vMelhor.Ref) > 0)) then
      vMelhor := AVersoes[vInt];
  if vMelhor <> nil then
    vMelhor.Recomendada := True;

  AVersoes.Sort(@OrdemVersoes);
  Result := AVersoes.Count > 0;
  if not Result and (FErro = '') then
    FErro := Format(emGitHubSemVersoes, [FDono, FRepo]);
end;

function TRepoGitHub.BaixarZip(const ARef: string; ARecarregar: boolean;
  out AArquivo: string): boolean;
var
  vCli: TClienteHTTP;
  vTemp, vSha, vMotivo: string;
  vArq: TFileStream;
  vRamo: boolean;

  function ShaGuardado: string;
  begin
    Result := '';
    if not FileExists(AArquivo + '.sha') then
      Exit;
    with TStringList.Create do
    try
      LoadFromFile(AArquivo + '.sha');
      Result := Trim(Text);
    finally
      Free;
    end;
  end;

  procedure GuardarSha(const ASha: string);
  begin
    if ASha = '' then
      DeleteFile(AArquivo + '.sha')
    else
      with TStringList.Create do
      try
        Text := ASha;
        SaveToFile(AArquivo + '.sha');
      finally
        Free;
      end;
  end;

begin
  Result := False;
  FErro := '';
  FAviso := '';
  AArquivo := ArquivoZip(ARef);
  // so o ramo muda; tag, release e commit ficam como foram baixados
  vRamo := ARecarregar and not RefDeCommit(ARef);

  // um zip que nao esta inteiro nunca serve: baixa de novo
  if FileExists(AArquivo) and not ZipValido(AArquivo) then
  begin
    DeleteFile(AArquivo);
    DeleteFile(AArquivo + '.sha');
  end;

  vSha := '';
  if FileExists(AArquivo) then
  begin
    if not vRamo then
    begin
      // nenhum pedido, nem para conferir
      Logar(Format(cmZipGuardado, [FDono, FRepo, ARef]));
      Exit(True);
    end;
    if FSomenteCache then
      Exit(True);
    // ramo: um pedido pequeno (que o cache de 10 minutos ainda poupa) diz se o
    // commit de agora e o do zip guardado
    vSha := ShaDoRamo(ARef);
    if vSha = '' then
    begin
      // cota, rede ou cache velho: o zip que ja esta no disco serve
      if FAviso <> '' then
        vMotivo := FAviso
      else
        vMotivo := FErro;
      FAviso := Format(wmGitHubRamoNaoConferido, [ARef, vMotivo]);
      FErro := '';
      Exit(True);
    end;
    if SameText(vSha, ShaGuardado) then
    begin
      Logar(Format(cmRamoSemMudanca, [ARef, Copy(vSha, 1, 7)]));
      FAviso := '';
      Exit(True);
    end;
  end
  else if FSomenteCache then
  begin
    FErro := Format(emGitHubSemCache, [ARef]);
    Exit;
  end
  else if vRamo then
  begin
    // o commit que sera baixado, para o proximo pedido saber o que ja tem
    vSha := ShaDoRamo(ARef);
    FErro := '';
    FAviso := '';
  end;

  ForceDirectories(ExtractFilePath(AArquivo));
  vTemp := AArquivo + '.parcial';
  Logar(Format(cmBaixando, [FDono, FRepo, ARef]));
  vCli := NovoCliente(False);
  try
    vArq := TFileStream.Create(vTemp, fmCreate);
    try
      Inc(FRequisicoes);
      Result := vCli.Obter(Format('https://codeload.github.com/%s/%s/zip/%s',
                                  [FDono, FRepo, ARef]), vArq);
    finally
      vArq.Free;
    end;
    if not Result then
    begin
      if vCli.Status = 404 then
        FErro := Format(emGitHubSemAVersao, [FDono, FRepo, ARef])
      else
        FErro := Format(emGitHubFalhaBaixar, [FDono, FRepo, ARef, vCli.Erro]);
      DeleteFile(vTemp);
      Exit;
    end;

    // download interrompido nao vira o zip do cache
    if not ZipValido(vTemp) then
    begin
      FErro := Format(emGitHubNaoZip, [FDono, FRepo, ARef]);
      DeleteFile(vTemp);
      Exit(False);
    end;

    if FileExists(AArquivo) then
      DeleteFile(AArquivo);
    Result := RenameFile(vTemp, AArquivo);
    if not Result then
      FErro := Format(emGravar, [AArquivo])
    else if vRamo then
      GuardarSha(vSha);
  finally
    vCli.Free;
  end;
end;

function TRepoGitHub.VersaoEmCache(const ARef: string; out AVersao: TVersaoRAL): boolean;
var
  vLista: TVersoesRAL;
  vAchada: TVersaoRAL;
  vSomente: boolean;
  vErro, vAviso: string;
begin
  Result := False;
  AVersao := nil;
  if (ARef = '') or not ZipValido(ArquivoZip(ARef)) then
    Exit;
  vAchada := nil;
  vLista := TVersoesRAL.Create(True);
  vSomente := FSomenteCache;
  vErro := FErro;
  vAviso := FAviso;
  try
    if not RefDeCommit(ARef) then
    begin
      FSomenteCache := True;
      ListarVersoes(vLista);
      vAchada := vLista.Buscar(ARef);
      // ramo muda: quem usa esta resposta nao pode pular a conferencia
      if (vAchada = nil) or (vAchada.Tipo = tvRamo) then
        Exit;
    end;
    AVersao := TVersaoRAL.Create;
    AVersao.Ref := ARef;
    AVersao.Tipo := tvTag;
    if vAchada <> nil then
    begin
      AVersao.Data := vAchada.Data;
      AVersao.Recomendada := vAchada.Recomendada;
      AVersao.Tipo := vAchada.Tipo;
      AVersao.Titulo := vAchada.Titulo;
    end;
    Result := True;
  finally
    FSomenteCache := vSomente;
    FErro := vErro;
    FAviso := vAviso;
    vLista.Free;
  end;
end;

function TRepoGitHub.Submodulos(const ARef: string; ARamo: boolean;
  ALista: TStrings): boolean;
var
  vJSON: TJSONData;
  vArvore: TJSONArray;
  vInt: integer;
  vItem: TJSONObject;
begin
  Result := False;
  FErro := '';
  FAviso := '';
  ALista.Clear;
  if not ObterAPI('git/trees/' + ARef + '?recursive=1', IfThen(ARamo, ValidadeCache, -1),
                  vJSON) then
    Exit;
  try
    if not (vJSON is TJSONObject) then
    begin
      FErro := Format(emGitHubArvore, [ARef]);
      Exit;
    end;
    vArvore := TJSONObject(vJSON).Get('tree', TJSONArray(nil));
    if vArvore <> nil then
      for vInt := 0 to Pred(vArvore.Count) do
      begin
        vItem := vArvore.Objects[vInt];
        // submodulo: mode 160000, type commit, sha = commit fixado
        if vItem.Get('type', '') = 'commit' then
          ALista.Add(vItem.Get('path', '') + '=' + vItem.Get('sha', ''));
      end;
    if TJSONObject(vJSON).Get('truncated', False) then
      FAviso := Format(wmGitHubArvoreTruncada, [ARef]);
    Result := True;
  finally
    vJSON.Free;
  end;
end;

end.
