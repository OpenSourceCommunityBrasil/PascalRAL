program cache_github;

{$mode ObjFPC}{$H+}

// Cache de versoes do GitHub, sem rede: uma tag/commit ja baixado nao gera
// nenhum pedido; um ramo so e conferido pelo commit; zip quebrado e baixado
// de novo; sem como conferir, o zip guardado serve. Os "pedidos" sao contados
// por TRepoGitHub.Requisicoes (so os que de fato saem para a rede).
//
//   tests/rodar.sh cache_github

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils, md5, DateUtils, RALInst.GitHub, RALInst.Fontes;

var
  GFalhas: integer = 0;
  GPasta: string;

procedure Confere(const ANome: string; AOk: boolean);
begin
  if AOk then
    WriteLn('ok   ', ANome)
  else
  begin
    WriteLn('FALHA ', ANome);
    Inc(GFalhas);
  end;
end;

procedure Grava(const AArquivo, ATexto: string);
var
  vTexto: TStringList;
begin
  ForceDirectories(ExtractFilePath(AArquivo));
  vTexto := TStringList.Create;
  try
    vTexto.Text := ATexto;
    vTexto.SaveToFile(AArquivo);
  finally
    vTexto.Free;
  end;
end;

// um zip vazio inteiro: so o fim do arquivo (PK 05 06 + 18 bytes de zeros)
procedure GravaZip(const AArquivo: string);
var
  vArq: TFileStream;
  vBytes: array[0..21] of byte;
begin
  ForceDirectories(ExtractFilePath(AArquivo));
  FillChar(vBytes, SizeOf(vBytes), 0);
  vBytes[0] := $50; vBytes[1] := $4B; vBytes[2] := 5; vBytes[3] := 6;
  vArq := TFileStream.Create(AArquivo, fmCreate);
  try
    vArq.WriteBuffer(vBytes, SizeOf(vBytes));
  finally
    vArq.Free;
  end;
end;

function ArqApi(const ACaminho: string): string;
begin
  Result := GPasta + 'api' + PathDelim +
    MD5Print(MD5String('https://api.github.com/repos/d-teste/r-teste/' + ACaminho)) + '.json';
end;

// o que o git disse dos ramos e das tags (info/refs)
function ArqRefs: string;
begin
  Result := GPasta + 'api' + PathDelim + MD5Print(MD5String('d-teste/r-teste')) + '.refs';
end;

function ArqZip(const ARef: string): string;
begin
  Result := GPasta + 'zip' + PathDelim + 'd-teste-r-teste-' + ARef + '.zip';
end;

function NovoRepo: TRepoGitHub;
begin
  Result := TRepoGitHub.Create('d-teste', 'r-teste');
  Result.PastaCache := GPasta;
end;

var
  vRepo: TRepoGitHub;
  vZip, vCommit, vOutro, vMotivo, vRaiz: string;
  vVersao: TVersaoRAL;
  vVersoes: TVersoesRAL;
begin
  // dentro de RALINSTALADOR_DADOS (tests/rodar.sh apaga a pasta no fim)
  GPasta := IncludeTrailingPathDelimiter(GetEnvironmentVariable('RALINSTALADOR_DADOS')) +
            'cache-teste' + PathDelim;
  vCommit := '0123456789abcdef0123456789abcdef01234567';
  try
    // 1. tag ja baixada: nenhum pedido
    GravaZip(ArqZip('1.0'));
    vRepo := NovoRepo;
    Confere('tag guardada serve', vRepo.BaixarZip('1.0', False, vZip));
    Confere('tag guardada: 0 pedidos', vRepo.Requisicoes = 0);
    vRepo.Free;

    // 2. commit completo, mesmo pedindo "recarregar" (como um ramo): nenhum pedido
    GravaZip(ArqZip(vCommit));
    vRepo := NovoRepo;
    Confere('commit guardado serve', vRepo.BaixarZip(vCommit, True, vZip));
    Confere('commit guardado: 0 pedidos', vRepo.Requisicoes = 0);
    vRepo.Free;

    // 3. ramo com o mesmo commit na consulta (recente): serve, 0 pedidos
    GravaZip(ArqZip('dev'));
    Grava(ArqZip('dev') + '.sha', 'aaaa1111');
    Grava(ArqRefs, 'heads/dev=aaaa1111');
    vRepo := NovoRepo;
    Confere('ramo sem mudanca serve', vRepo.BaixarZip('dev', True, vZip));
    Confere('ramo sem mudanca: 0 pedidos', vRepo.Requisicoes = 0);
    vRepo.Free;

    // 4. ramo que mudou: baixa de novo (o repositorio de teste nao existe: falha,
    // mas o pedido saiu)
    Grava(ArqRefs, 'heads/dev=bbbb2222');
    vRepo := NovoRepo;
    Confere('ramo mudado baixa de novo', not vRepo.BaixarZip('dev', True, vZip));
    Confere('ramo mudado: pediu o zip', vRepo.Requisicoes = 1);
    Confere('o zip anterior nao e apagado por falha', FileExists(ArqZip('dev')));
    vRepo.Free;

    // F24: sem resposta da API (aqui, 404), as tags e os ramos vem do git
    Grava(ArqRefs, 'heads/dev=bbbb2222' + LineEnding + 'heads/installer=cc' +
                   LineEnding + 'tags/1.0=dd');
    vRepo := NovoRepo;
    vVersoes := TVersoesRAL.Create(True);
    Confere('sem a API a lista sai do git', vRepo.ListarVersoes(vVersoes));
    Confere('do git: a tag e o ramo', (vVersoes.Count = 2) and
            (vVersoes.Buscar('1.0').Tipo = tvTag) and
            (vVersoes.Buscar('dev').Tipo = tvRamo));
    vVersoes.Free;
    vRepo.Free;
    DeleteFile(ArqRefs);

    // sem o git, o commit do ramo ainda vem da API
    Grava(ArqApi('commits/dev'), '{"sha":"aaaa1111"}');
    vRepo := NovoRepo;
    Confere('sem o git, a API diz que o ramo nao mudou',
            vRepo.BaixarZip('dev', True, vZip) and (vRepo.Aviso = ''));
    vRepo.Free;

    // 5. ramo, consulta velha e sem resposta (404): o zip guardado serve, com aviso
    FileSetDate(ArqApi('commits/dev'), DateTimeToFileDate(IncMinute(Now, -120)));
    vRepo := NovoRepo;
    Confere('ramo nao conferido serve', vRepo.BaixarZip('dev', True, vZip));
    Confere('ramo nao conferido avisa', vRepo.Aviso <> '');
    vRepo.Free;

    // 6. zip quebrado: apagado e baixado de novo (falha no repositorio de teste)
    Grava(ArqZip('2.0'), 'isso nao e um zip');
    vRepo := NovoRepo;
    Confere('zip quebrado nao serve', not vRepo.BaixarZip('2.0', False, vZip));
    Confere('zip quebrado: foi baixar', vRepo.Requisicoes = 1);
    Confere('zip quebrado apagado', not FileExists(ArqZip('2.0')));
    vRepo.Free;

    // 7. sem rede de proposito: nada sai
    vRepo := NovoRepo;
    vRepo.SomenteCache := True;
    Confere('somente cache: tag guardada', vRepo.BaixarZip('1.0', False, vZip));
    Confere('somente cache: tag ausente falha', not vRepo.BaixarZip('9.9', False, vZip));
    Confere('somente cache: 0 pedidos', vRepo.Requisicoes = 0);
    vRepo.Free;

    // 8. versao conhecida do cache, sem listar: tag sim, ramo nao, sem zip nao
    Grava(ArqApi('releases?per_page=100'),
      '[{"tag_name":"1.0","name":"Um","published_at":"2026-01-02T00:00:00Z","prerelease":false}]');
    Grava(ArqApi('tags?per_page=100'), '[{"name":"1.0"}]');
    Grava(ArqApi('branches?per_page=100'), '[{"name":"dev"}]');
    vRepo := NovoRepo;
    vVersao := nil;
    Confere('tag baixada e listada vira versao', vRepo.VersaoEmCache('1.0', vVersao));
    Confere('versao estavel com a data', (vVersao <> nil) and (vVersao.Tipo = tvEstavel) and
            (vVersao.Data = '2026-01-02'));
    FreeAndNil(vVersao);
    Confere('ramo nao e dispensado da conferencia', not vRepo.VersaoEmCache('dev', vVersao));
    Confere('sem zip nao dispensa', not vRepo.VersaoEmCache('0.9', vVersao));
    Confere('commit completo dispensa', vRepo.VersaoEmCache(vCommit, vVersao));
    FreeAndNil(vVersao);
    Confere('versao em cache: 0 pedidos', vRepo.Requisicoes = 0);
    vRepo.Free;

    // 9. a dependencia que a IDE ja tem so serve se for o commit exigido
    vOutro := 'fedcba9876543210fedcba9876543210fedcba98';
    vRaiz := GPasta + 'mormot-marca' + PathDelim;
    Grava(vRaiz + ArquivoMarca, '{"repositorio":"synopse/mORMot2","versao":"master","commit":"' +
          vOutro + '"}');
    ForceDirectories(vRaiz + 'src');
    Confere('marca com outro commit nao serve',
            not DependenciaServe('mORMot2', vRaiz + 'src', vCommit, vMotivo));
    Confere('o motivo diz os dois commits',
            (Pos('fedcba9', vMotivo) > 0) and (Pos('0123456', vMotivo) > 0));
    Grava(vRaiz + ArquivoMarca, '{"commit":"' + vCommit + '"}');
    Confere('marca com o commit exigido serve (pasta src sobe ate a raiz)',
            DependenciaServe('mORMot2', vRaiz + 'src', 'owner/repo:' + vCommit, vMotivo));
    vRaiz := GPasta + 'mormot-git' + PathDelim;
    Grava(vRaiz + '.git' + PathDelim + 'HEAD', 'ref: refs/heads/master');
    Grava(vRaiz + '.git' + PathDelim + 'refs' + PathDelim + 'heads' + PathDelim + 'master',
          vOutro);
    Confere('clone git em outro commit nao serve',
            not DependenciaServe('mORMot2', vRaiz, vCommit, vMotivo));
    Grava(vRaiz + '.git' + PathDelim + 'HEAD', vCommit);
    Confere('clone git no commit exigido serve', DependenciaServe('mORMot2', vRaiz, vCommit, vMotivo));
    ForceDirectories(GPasta + 'solta');
    Confere('pasta sem marca nem git nao serve (nao da para saber)',
            not DependenciaServe('mORMot2', GPasta + 'solta', vCommit, vMotivo));
    Confere('registrada sem pasta nao serve', not DependenciaServe('mORMot2', '', vCommit, vMotivo));
    Confere('sem commit fixado qualquer copia serve',
            DependenciaServe('mORMot2', GPasta + 'solta', 'master', vMotivo) and
            DependenciaServe('Zeos', '', 'estavel', vMotivo));

    // 10. mORMot2 2.4 stable x master: o RAL 1.2 pede a tag 2.4-stable, que nao e
    // commit, e o que distingue as copias e o src/mormot.commit.inc ("2.4.xxxxx")
    vRaiz := GPasta + 'mormot-stable' + PathDelim;
    Grava(vRaiz + 'src' + PathDelim + 'mormot.commit.inc', '''2.4.13372''');
    Confere('RevisaoDaPasta le o texto entre aspas',
            RevisaoDaPasta(vRaiz, 'src/mormot.commit.inc') = '2.4.13372');
    Confere('RevisaoDaPasta: sem arquivo e ''''',
            RevisaoDaPasta(GPasta + 'solta', 'src/mormot.commit.inc') = '');
    Confere('stable serve quando a regra pede a revisao dela',
            DependenciaServe('mORMot2', vRaiz, '2.4-stable', vMotivo, '2.4.13372',
                             'src/mormot.commit.inc'));
    vRaiz := GPasta + 'mormot-master' + PathDelim;
    Grava(vRaiz + 'src' + PathDelim + 'mormot.commit.inc', '''2.4.18232''');
    Confere('o master (tambem 2.4) nao serve', not DependenciaServe('mORMot2', vRaiz,
            '2.4-stable', vMotivo, '2.4.13372', 'src/mormot.commit.inc'));
    Confere('o motivo diz as duas revisoes',
            (Pos('2.4.18232', vMotivo) > 0) and (Pos('2.4.13372', vMotivo) > 0));
    Confere('sem arquivo de versao nao serve (nao da para saber)',
            not DependenciaServe('mORMot2', GPasta + 'solta', '2.4-stable', vMotivo,
                                 '2.4.13372', 'src/mormot.commit.inc'));
    Confere('registrada sem pasta nao serve', not DependenciaServe('mORMot2', '',
            '2.4-stable', vMotivo, '2.4.13372', 'src/mormot.commit.inc'));
    Confere('regra sem revisao: qualquer copia serve, como antes',
            DependenciaServe('mORMot2', vRaiz, '2.4-stable', vMotivo));
    // commit exigido que nao da para ler da pasta, mas a revisao confere
    vRaiz := GPasta + 'mormot-stable' + PathDelim;
    Confere('commit nao verificavel, revisao confere: serve',
            DependenciaServe('mORMot2', vRaiz, vCommit, vMotivo, '2.4.13372',
                             'src/mormot.commit.inc'));
    Confere('commit nao verificavel, revisao diferente: nao serve',
            not DependenciaServe('mORMot2', GPasta + 'mormot-master' + PathDelim, vCommit,
                                 vMotivo, '2.4.13372', 'src/mormot.commit.inc'));
  finally
  end;
  if GFalhas = 0 then
    WriteLn('todos os testes passaram')
  else
  begin
    WriteLn(GFalhas, ' falha(s)');
    Halt(1);
  end;
end.
