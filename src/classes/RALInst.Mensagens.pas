/// User-facing texts of the installer core, kept in one place for translation.
unit RALInst.Mensagens;

{$mode ObjFPC}{$H+}

{ Como no RALConsts do PascalRAL, o prefixo diz o peso da mensagem:
    em = erro: algo nao foi feito
    wm = aviso: foi feito, mas o usuario precisa saber de algo
    cm = texto comum: rotulos, plano, relatorio e log

  O texto original e o portugues; as traducoes ficam em
  languages/ralinstaller.<idioma>.po (embutidas no executavel) e entram em
  tempo de execucao por RALInst.Traducao. Nao troque os curingas '%': a
  traducao precisa dos mesmos, na mesma ordem. }

interface

resourcestring
  // RALInst.IDE
  cmOrigemDisco = 'disco';
  cmOrigemManual = 'manual';
  cmOrigemRegistro = 'registro';

  // RALInst.IDE.Delphi
  cmDelphiNaoReconhecido = 'Delphi não reconhecido';
  wmDelphiDesconhecido = 'Versão do Delphi que este instalador não conhece: atualize o ' +
    'instalador.';
  wmDelphiDivideRegistro = 'Divide a configuração do registro com %s: o que for ' +
    'instalado numa aparece na outra.';
  wmDelphiForaDoRegistro = 'Instalação fora do registro: ela usa a configuração de ' +
    'HKCU%s, que é compartilhada por toda instalação desta mesma versão.';
  wmDelphiNuncaAberta = 'Esta versão nunca foi aberta nesta conta de usuário: abra a ' +
    'IDE uma vez antes de instalar nela. Compilar os pacotes funciona.';
  wmDelphiSufixo = 'O compilador desta pasta tem sufixo %s, mas %s usa %s: confira se ' +
    'a pasta não mistura versões.';

  // gerais
  cmPrefixoAviso = '  aviso: ';
  cmPrefixoErro = 'ERRO: ';
  emArquivoNaoExiste = '%s não existe';
  emCriar = 'não foi possível criar %s';
  emLimpar = 'não foi possível limpar %s';

  // RALInst.Dependencias
  cmBaixandoArquivo = '  baixando %s';
  cmExtraindoEm = '  extraindo %s em %s';
  emExtraSemRelease = '%s: o extra %s vem de um release, e a versão %s não é um release';
  emFalhaBaixar = '%s: falha ao baixar %s: %s';
  emFormatoExtra = 'formato do extra não suportado (só .zip, .tgz, .tar.gz): %s';
  emSemDownload = '%s não tem download';
  emSemReleaseExtraMotivo = '%s: não achei release estável para o extra %s (%s)';
  emSemReleaseExtra = '%s: não achei release estável para o extra %s';
  emSemVersaoEstavel = '%s: não achei versão estável em %s';

  // RALInst.Fontes
  cmExtraindo = '  extraindo %s';
  cmFontes = 'Fontes: %s %s em %s';
  cmFontesJaNaPasta = '  já está na pasta (commit %s)';
  cmFontesPronto = '  pronto: commit %s, %d submódulo(s)';
  cmSubmodulo = '  submódulo %s: %s/%s @ %s';
  emPastaDeOutro = 'a pasta %s já existe e não foi criada pelo instalador; ' +
    'escolha outra pasta de instalação ou esvazie esta';
  emSubmoduloForaGitHub = 'submódulo %s: endereço fora do GitHub (%s)';
  emSubmoduloNaoDeclarado = 'a versão %s não declara o submódulo %s';
  emSubmodulosCommit = 'não deu para saber o commit dos submódulos: %s';
  emSubstituirPasta = 'não foi possível substituir %s (algum arquivo aberto? ' +
    'feche as IDEs). A versão nova ficou em %s';
  wmSubmoduloNaoExiste = '  submódulo %s não existe na versão %s; fica de fora';
  wmVersaoAnteriorFicou = '  aviso: a versão anterior ficou em %s; pode ser apagada ' +
    'à mão';

  // RALInst.AutoAtualizacao
  cmHashConferido = 'hash conferido: %s';
  emAtuApagar = 'não consegui apagar %s';
  emAtuDownload = 'o download falhou: %s';
  emAtuHash = 'o hash do arquivo baixado não confere com o SHA256SUMS do release';
  emAtuNenhumaVersao = 'nenhuma versão nova escolhida (chame Verificar antes)';
  emAtuNovoNaoExiste = 'o arquivo novo não existe: %s';
  emAtuReiniciar = 'não consegui reiniciar: %s';
  emAtuRenomear = 'não consegui renomear %s';
  emAtuSemBinario = 'a versão %s não tem binário para este sistema (%s)';
  emAtuSemEscrita = 'sem permissão de escrita na pasta do instalador (%s): %s';
  emAtuSomas = 'não consegui baixar o SHA256SUMS do release: %s';
  emAtuSomasSemAsset = 'o SHA256SUMS do release não tem %s';
  emAtuTamanho = 'o arquivo baixado não tem o tamanho do release';
  emAtuTrocar = 'não consegui pôr o arquivo novo no lugar; o instalador continua o de ' +
    'antes';
  emAtuVerificar = 'não foi possível verificar: %s';
  emGitHubRespostaInesperada = 'resposta inesperada da API do GitHub';

  // RALInst.Build.Delphi
  cmBuildCodigo = 'dcc terminou com código %d';
  cmBuildDependeAusente = 'depende de %s, que não existe em %s';
  cmBuildDependeFalhou = 'depende de %s, que falhou';
  cmBuildDesignWin32 = 'pacote de design-time: só existe em Win32';
  cmBuildSemDesignide = 'exige o designide, que o Delphi não tem em %s (não há IDE ' +
    'de 64 bits)';
  cmBuildErroCompilacao = 'erro de compilação: %s';
  cmBuildFalhou = '  FALHOU: %s';
  cmBuildFonteAusente = 'fonte ausente na árvore: %s';
  cmBuildPlataformaDproj = 'o .dproj não habilita %s';
  cmBuildPulado = '  pulado: %s';
  cmBuildSemArquivo = 'arquivo não encontrado: %s';
  cmBuildSemBpl = 'compilou, mas o .bpl não apareceu em %s';
  cmBuildSemRes = 'não foi possível gerar o .res';
  cmBuildSemSubmodulo = 'submódulo não baixado: %s';
  cmBuildUnidadeAusente = 'dependência externa ausente: unidade %s não foi encontrada';
  cmColunaObservacao = 'observação';
  cmColunaPacote = 'pacote';
  cmColunaResultado = 'resultado';
  cmColunaTamanho = 'tamanho';
  cmCompilando = 'Compilando %d pacote(s) em %s (%s)';
  cmEstadoFalhou = 'FALHOU';
  cmEstadoOk = 'ok';
  cmEstadoPulado = 'pulado';
  cmGerandoRes = '  gerando %s (não vem no repositório)';
  cmSimulacao = 'simulação';
  cmSimulacaoComando = '  (simulação) %s';
  emBrcc32 = '  ERRO: brcc32 não gerou %s';
  emBuildCompiladorAusente = 'ERRO: compilador não encontrado: %s';
  emBuildPlataforma = 'ERRO: %s não compila para %s';
  emBuildSemCommonDir = 'ERRO: não sei onde gravar .bpl/.dcp desta IDE (BDSCOMMONDIR ' +
    'vazio).';
  emBuildSemCompilador = 'ERRO: %s não tem compilador de linha de comando utilizável.';
  emBuildSemFontes = 'ERRO: os fontes do RAL precisam estar em disco para compilar.';
  wmBplGrande = '  AVISO: %s tem %d KB para %d unidade(s): confira o -LU, pode ter ' +
    'linkado biblioteca de terceiro dentro do pacote';
  wmBuildSemSubmodulo = '. O zip do GitHub não traz submódulo: baixe-o antes (o ' +
    'instalador faz isso na etapa de download).';
  wmBuildUnidadeAusente = '. Instale a biblioteca do recurso, aponte a pasta dela, ou ' +
    'desmarque este pacote.';
  wmSemDcp = '  AVISO: pacote exigido sem .dcp em disco: %s (o compilador vai linkar ' +
    'as unidades dele dentro do .bpl)';

  // RALInst.Catalogo
  cmCatalogoBaixar = '  (não está na origem: baixar)';
  cmCatalogoCaminhoBusca = '      caminho de busca: %s';
  cmCatalogoDepoisDe = '      depois de: %s';
  cmCatalogoDesconhecidos = 'Pedidos que o catálogo não conhece: %s';
  cmCatalogoExternos = 'Pacotes externos exigidos: %s';
  cmCatalogoFontesAusentes = '      FONTES AUSENTES: %s';
  cmCatalogoImplicitos = '      implícitos (.dproj, fora do requires): %s';
  cmCatalogoPlano = 'Plano %s: %d pacote(s), a partir de %s';
  cmCatalogoSubmodulo = '      submódulo: %s  <- %s';
  cmCatalogoSubmodulos = 'Submódulos a baixar junto com o RAL: %s';
  cmCatalogoVariaveis = '      variáveis exigidas: %s';
  cmCatalogoVazio = '      VAZIO: o pacote não contém nenhuma unidade';
  cmCompilarInstalar = 'compilar e instalar';
  cmSoCompilar = 'só compilar';
  emCatalogoCiclo = 'Dependência circular entre pacotes %s: %s';
  emCatalogoSemNoPackage = '%s: nó <Package> não encontrado';
  emCatalogoSemPackage = '%s: cláusula "package" não encontrada';
  emCatalogoSemPastaVersao = '%s não existe: valem os pacotes da pasta do Delphi mais ' +
    'novo';
  emCatalogoSufixoTrocado = '%s: o sufixo %s não é o da pasta %s (%s); pacote ignorado';

  // RALInst.Compatibilidade
  cmManifestoDaVersao = 'ralinstaller.json de %s';
  cmManifestoEmbutido = 'manifesto embutido';
  cmMotivoComercial = '%s é comercial e não está instalado no %s';
  cmMotivoDepende = 'depende de %s, que não cabe nesta IDE';
  cmMotivoExige = 'exige %s';
  cmMotivoInstaladaNaoCompila = 'o %s instalado nesta IDE (%s) não compila aqui: %s';
  cmMotivoSemPacote = 'o %s não tem o pacote %s';
  cmMotivoSemPacoteNaVersao = 'não existe para o %s nesta versão do RAL (falta em %s)';
  cmMotivoSemPastaDelphi = 'não há pacotes para o %s: esta versão do RAL tem uma ' +
    'pasta por Delphi em %s, e nenhuma é dele';
  cmMotivoSemPastaVersao = 'não há pacotes para o %s nesta versão do RAL (falta a ' +
    'pasta %s)';
  cmMotivoSemUnidade = 'usa %s, que o %s não tem';
  emManifestoFormato = 'formato %d desconhecido (este instalador lê o 1)';
  emManifestoNaoObjeto = '%s: o manifesto deveria ser um objeto JSON';
  emManifestoRecusado = '%s: manifesto recusado: %s';
  emManifestoSemPacote = 'regra de pacote sem "pacote"';
  emManifestoSemReceita = 'regra de dependência sem "receita"';

  // RALInst.Config.Lazarus
  emSemAutoInstall = '%s: sem StaticAutoInstallPackages';

  // RALInst.GitHub
  cmBaixando = 'baixando %s/%s @ %s';
  cmRamoSemMudanca = 'o ramo %s continua no commit %s: usando o zip já baixado';
  cmZipGuardado = 'usando %s/%s @ %s já baixado (nenhum pedido ao GitHub)';
  cmVersaoEstavel = '%s  —  estável';
  cmVersaoEstavelRecente = '%s  —  estável mais recente';
  cmVersaoPreLancamento = '%s  —  pré-lançamento';
  cmVersaoRamo = '%s  —  ramo (muda a cada commit)';
  cmVersaoTag = '%s  —  tag';
  emGitHubArvore = 'resposta inesperada da árvore de %s';
  emGitHubFalhaBaixar = 'falha ao baixar %s/%s @ %s: %s';
  emGitHubInvalida = 'resposta inválida do GitHub: %s';
  emGitHubLimite = 'limite de pedidos à API do GitHub esgotado (volta em %d min; ' +
    'defina GITHUB_TOKEN para um limite maior)';
  emGitHubNaoExiste = 'não existe no GitHub: %s';
  emGitHubNaoZip = 'o GitHub não devolveu um zip para %s/%s @ %s';
  emGitHubRecusou = 'a API do GitHub recusou o pedido (%s)';
  emGitHubSemCache = 'não há consulta guardada de %s para usar sem rede';
  emGitHubSemAVersao = '%s/%s não tem a versão %s';
  emGitHubSemResposta = 'sem resposta do GitHub: %s';
  emGitHubSemVersoes = 'o repositório %s/%s não tem nenhuma versão publicada';
  emGravar = 'não foi possível gravar %s';
  wmGitHubArvoreTruncada = 'a árvore de %s veio truncada pelo GitHub';
  wmGitHubRamoNaoConferido = 'não deu para conferir se o ramo %s mudou (%s); ' +
    'usando o zip já baixado';
  wmGitHubCache = '%s; usando a consulta guardada de %s';

  // RALInst.HTTP
  cmErroCodigo = '%s (erro %d)';

  // RALInst.IDE.Lazarus
  cmConfigPadraoSistema = 'padrão do sistema';
  cmLazarusVersaoDesconhecida = 'Lazarus (versão desconhecida)';
  wmLazarusConfigDeOutro = 'A configuração em %s pertence a outro Lazarus (%s).';
  wmLazarusDivideConfig = 'Divide a pasta de configuração %s com %s: pacotes ' +
    'instalados numa entram na outra.';
  wmLazarusSemEscrita = 'Sem permissão de escrita na pasta do Lazarus: reconstruir a ' +
    'IDE vai exigir executar como administrador.';
  wmLazarusSemFPC = 'Compilador FPC não identificado: o lazbuild vai usar o que ' +
    'estiver configurado no ambiente.';

  // RALInst.Instalar.Delphi e RALInst.Instalar.Lazarus
  cmArquivoEm = '  %s em %s';
  cmCompilaContra = '  compila contra %s';
  cmDepComercial = '%s é comercial e não está instalado nesta IDE; instale-o (%s) e ' +
    'rode o instalador de novo';
  cmDependeDeFora = 'depende de %s, que ficou de fora';
  cmDependenciaPara = 'Dependência %s (para %s)';
  cmDepCompletando = '  %s não está compilado para %s nesta IDE; compilando dos fontes dele, em %s';
  cmDepSemPlataforma = '%s não está compilado para %s nesta IDE';
  wmDepSemPlataforma = '%s está instalado nesta IDE, mas não compilado para %s; só nessa plataforma ficam de fora: %s. Para tê-los nela, compile os pacotes dele para essa plataforma na IDE e instale de novo';
  cmPlanoDepCompletar = '      falta em %s: compilar dos fontes dela, em %s';
  cmPlanoDepSemPlataforma = '      falta em %s, e os fontes dela não foram achados: %s fica de fora nessa plataforma';
  cmFalhaAcaoDependente = 'resolva a falha daquele pacote e instale de novo';
  cmDepFalhou = 'a instalação de %s falhou (detalhes acima)';
  cmDepInstalandoDe = '  instalando de %s';
  cmDepNaoVerificavel = '  %s em %s: não deu para saber o commit (sem marca do ' +
    'instalador nem .git); esta versão do RAL exige o %s, e a certa será baixada ' +
    'sem mexer nesta cópia';
  cmDepOutroCommit = '  %s em %s está no commit %s, mas esta versão do RAL exige o %s: ' +
    'a certa será baixada sem mexer nesta cópia';
  cmDepOutraRevisao = '  %s em %s está na revisão %s, mas esta versão do RAL exige a %s: ' +
    'a certa será baixada sem mexer nesta cópia';
  cmDepRevisaoNaoVerificavel = '  %s em %s: não deu para ler a revisão (%s); esta versão ' +
    'do RAL exige a %s, e a certa será baixada sem mexer nesta cópia';
  cmDepSemPasta = '  %s registrada na IDE sem pasta conhecida; esta versão do RAL exige ' +
    'o commit %s, e a certa será baixada';
  cmDepJaInstalada = '  já instalada, usando a que está lá: %s';
  cmDepNaoBaixada = '%s não está instalado nesta IDE e a versão %s não foi baixada';
  cmDepSemAcoes = '%s: a receita não diz como instalar no %s';
  cmFicaDeFora = '%s fica de fora: %s';
  cmJaTinhaCaminhos = '  %s Search Path: já tinha todos os caminhos';
  cmNadaCompilou = 'Nada compilou: o registro da IDE não foi alterado.';
  cmNaoCompilouNaoRegistrado = '%s não compilou e não foi registrado; se havia uma ' +
    'versão anterior registrada, ela continua lá.';
  cmNenhumCabeDelphi = 'Nenhum pacote escolhido cabe nesta IDE: o registro não foi ' +
    'alterado.';
  cmNenhumSobrou = 'Nenhum pacote sobrou para instalar: faltam as dependências acima.';
  cmNoLibraryPath = '%s no library path (%s)';
  cmOutraCopiaRAL = '%s: outra cópia do RAL no library path: %s';
  cmPlanoAberta = '  ATENÇÃO: a IDE está aberta agora; feche antes de instalar';
  cmPlanoBplEm = '  %s: .bpl em %s';
  cmPlanoCompilar = '  compilar, na ordem:';
  cmPlanoDepComercial = '  FALTA %s (%s): é comercial; instale-o antes (%s). Sem ele, ' +
    '%s fica de fora';
  cmPlanoDepFalta = '  FALTA %s (%s): não está instalado. Sem ele, %s fica de fora';
  cmPlanoDepInstalar = '  dependência %s %s (%s): instalar de %s';
  cmPlanoDepJaInstalada = '  dependência %s (%s): já instalada — %s';
  cmPlanoFicaDeFora = '    fica de fora: %s — %s';
  cmPlanoInstalarNaIDE = '    %s  (instalar na IDE)';
  cmPlanoLibraryPath = '  library path (%s):';
  cmPlanoNuncaAberta = '  ATENÇÃO: a IDE nunca foi aberta; abra e feche uma vez antes ' +
    'de instalar';
  cmPlanoRuntime = '    %s  (runtime)';
  cmPlanoSomenteLibraryPath = '  modo: somente library path (nenhum pacote compilado ' +
    'ou instalado)';
  cmPlanoVariavelMuda = '  ATENÇÃO: $(%s) hoje aponta para %s; os projetos que usam a ' +
    'variável passam a ver a pasta nova';
  cmPlataformaIgnorada = '%s não compila para %s; plataforma ignorada.';
  cmPrefixoAvisoRelatorio = 'AVISO: ';
  cmRecibo = 'Recibo: %s';
  cmRegistro = 'Registro: HKCU%s';
  cmRegistroAlteracoes = 'Registro: %d alteração(ões) em HKCU%s%s';
  cmSimulado = ' (simulado)';
  emDelphiAberto = 'ERRO: %s está aberto. Feche a IDE antes de instalar: ela regrava o ' +
    'registro ao fechar e a instalação se perderia.';
  emDelphiNuncaAberto = 'ERRO: %s nunca foi aberto (não há HKCU%s). Abra a IDE uma ' +
    'vez, feche, e rode o instalador de novo.';
  emDepSemDpk = 'ERRO: nenhum .dpk de %s em %s';
  emDepSemPacotesBDS = 'ERRO: %s não tem pacotes para %s (BDS %s)';
  emGravarRecibo = 'não foi possível gravar o recibo: %s';
  emInstalarSemFontes = 'ERRO: os fontes do RAL precisam estar em disco para instalar.';
  emNenhumPacote = 'ERRO: nenhum pacote escolhido.';
  emPacotesDesconhecidos = 'ERRO: pacotes que não existem nesta versão do RAL: %s';
  wmBuscaForaDoPath = '  AVISO: %s não está no library path da IDE; a compilação pode ' +
    'não achá-lo';

  // RALInst.Instalar.Lazarus
  cmConfiguracaoDevolvida = 'A configuração do Lazarus voltou ao que era antes desta ' +
    'rodada.';
  cmFicaDeForaLinha = 'fica de fora: %s';
  cmFonteAusente = 'fonte ausente: %s';
  cmForaLinha = 'fora: %s';
  cmLazarusInstalado = 'instalado';
  cmLazarusMarcado = 'marcado, IDE não reconstruída';
  cmLazarusNaoInstalado = 'não instalado (configuração devolvida ao que era)';
  cmLazarusRegistrado = 'registrado';
  cmLpkNaoExiste = '%s: %s não existe na versão baixada';
  cmNadaAInstalarLazarus = 'Nada a instalar: a configuração da IDE não foi alterada.';
  cmPacoteJaRegistrado = 'pacote %s já registrado nesta IDE';
  cmPlanoConfiguracao = '  configuração: %s';

  cmPlanoFicaDeForaLinha = '    fica de fora: %s';
  cmPlanoPacotes = '  pacotes, na ordem:';
  cmPlanoReconstroi = '  reconstrói a IDE no fim (lazbuild --build-ide)';
  cmPlanoSoRegistrar = '    %s  (só registrar)';
  // falhas: o bloco FALHA / CAUSA / O QUE FAZER do fim do log
  cmFalhasTitulo = '==== Falhas (o que deu errado e o que fazer)';
  cmFalhaLinha = 'FALHA: %s — CAUSA: %s — O QUE FAZER: %s';
  cmFalhaErro = '    primeira linha do erro: %s';
  cmFalhaPacoteFora = '%s ficou de fora';
  cmFalhaSemUnit = 'falta a unit %s, que o pacote usa';
  cmFalhaAcaoSemUnitDep = 'confira se a dependência (%s) foi baixada e se o pacote dela está registrado na IDE; refaça a instalação com a dependência marcada';
  cmFalhaAcaoSemUnit = 'confira se o pacote que traz essa unit está instalado e registrado na IDE';
  cmFalhaApiDependencia = 'a versão baixada de %s parece incompatível com este RAL (o código usa algo que ela não tem)';
  cmFalhaAcaoApiDependencia = 'instale a versão de %s que este RAL pede (seção dependencias do manifesto/ral.json) ou mande este bloco ao mantenedor do RAL; o resto da instalação não depende dele';
  cmFalhaSemCompilador = 'o Free Pascal configurado neste Lazarus não existe no disco';
  cmFalhaAcaoSemCompilador = 'abra este Lazarus, aponte o compilador em Ferramentas > Opções > Arquivos e instale de novo';
  cmFalhaCompilador = 'o compilador recusou o pacote';
  cmFalhaAcaoCompilador = 'veja a linha do erro: se for de uma unit do RAL, a versão do RAL ou do compilador não combina; mande este bloco ao mantenedor';
  cmFalhaReconstruirIDE = 'a reconstrução da IDE (lazbuild --build-ide)';
  cmFalhaRefSimbolo = 'referência não definida para "%s" (units: %s)';
  cmFalhaLinkCausa = 'o link da IDE não achou os símbolos %s, vindos de %s: biblioteca nativa que a IDE não tem';
  cmFalhaLinkCausaGenerica = 'o compilador não conseguiu ligar o executável da IDE';
  cmFalhaLinkCausaBiblioteca = 'o Free Pascal desta IDE não conseguiu ligar a biblioteca %s';
  cmFalhaLinkAcaoBiblioteca = 'nada a fazer para a IDE: ela foi refeita sem %s (só registrado); evite esse pacote nos projetos desta IDE, porque eles também podem não ligar';
  cmFalhaLinkSemUnit = 'units sem pacote do RAL';
  cmFalhaLinkAcaoRefeito = 'nada a fazer para a IDE: ela foi refeita sem %s (ficam só registrados, sem entrar na IDE); os projetos que os usam compilam normalmente';
  cmFalhaLinkAcaoPacotes = 'o pacote ligado à IDE que puxa a biblioteca é %s: deixe-o só registrado (manifesto/ral.json, "sem-ide") ou instale a biblioteca no sistema';
  cmFalhaLinkAcao = 'veja os símbolos acima e instale a biblioteca que os traz, ou tire do conjunto o pacote que a usa';
  cmLinkRefeito = 'A IDE não ligou com %s (bibliotecas que ela não tem): reconstruindo sem eles na lista da IDE; ficam só registrados.';
  emLazbuildSemMensagem = 'o compilador falhou em %s sem dizer o erro (veja o log)';

  cmPlanoSoRegistrarSemIDE = '    %s  (só registrar: %s)';
  cmSaiSemIDE = 'só registrar, fora da lista da IDE: %s';
  cmSubmoduloAusente = 'submódulo ausente: %s';
  emDevolverConfiguracao = 'ERRO: não consegui devolver a configuração: %s';
  emLazarusAberto = 'ERRO: %s está aberto. Feche a IDE antes de instalar: ela regrava ' +
    'a configuração ao fechar e a instalação se perderia.';
  emLazbuildAusente = 'ERRO: lazbuild não encontrado: %s';
  emLazbuildCodigo = 'ERRO: lazbuild terminou com código %d';
  emLazbuildMarcar = 'ERRO: falha ao marcar os pacotes para instalar.';
  emLazbuildReconstruir = 'ERRO: falha ao reconstruir a IDE (o erro do compilador está ' +
    'acima).';
  emLazbuildRegistrar = 'ERRO: falha ao registrar os pacotes.';

  wmIDENaoReconstruida = 'IDE não reconstruída: ela pede para reconstruir ao abrir.';

  // RALInst.Processo
  emExecutar = 'ERRO: não foi possível executar %s: %s';

  // RALInst.Receitas
  cmFaixaDeA = '%s de %s a %s';
  cmFaixaMax = '%s até %s';
  cmFaixaMin = '%s %s ou mais novo';
  cmFaixaSistemas = 'só em %s';
  cmRecurso = 'recurso %s';
  emAcaoDesconhecida = 'ação desconhecida "%s" em %s: o instalador não executa ação ' +
    'que não conhece';
  emAcaoDpk = 'acao dpk sem "pastas" (versao do BDS -> pasta dos .dpk)';
  emAcaoLpk = 'acao lpk sem arquivo';
  emAcaoVariavel = 'acao variavel sem nome ou valor';
  emCampoDesconhecido = 'campo desconhecido "%s" em %s';
  emDelphiDesconhecido = 'versão do Delphi desconhecida: %s';
  emExtraSemAsset = 'extra sem asset';
  emJSONInvalido = '%s: JSON inválido: %s';
  emReceitaBusca = 'busca só existe no Delphi (no Lazarus o .lpk da dependência já diz ' +
    'as pastas)';
  emReceitaItemObjeto = '%s: cada item e um objeto';
  emReceitaLista = '%s deveria ser uma lista';
  emReceitaNaoObjeto = '%s: a receita deveria ser um objeto JSON';
  emReceitaObjeto = '%s deveria ser um objeto';
  emReceitaPacotesLigados = 'pacotes-ligados só existe no Delphi (é o -LU do dcc32)';
  emReceitaRecusada = '%s: receita recusada: %s';
  emReceitaSemNome = 'receita sem nome';
  emRegraGithub = '%s: github deveria ser "dono/repositorio"';
  emRegraVersao = '%s: cada regra tem "versao" ou "incompativel", e só um dos dois';
  emRegraRevisao = '%s: "revisao" e "revisao-arquivo" vêm juntos ou nenhum dos dois';
  emSistemaDesconhecido = 'sistema desconhecido: %s (windows, linux, darwin)';
  emVerificacaoArquivo = 'verificacao: o arquivo e relativo a raiz da dependencia: %s';
  emVerificacaoExpressao = 'verificacao: expressao invalida: %s';
  emVerificacaoIncompleta = 'verificacao sem arquivo, expressao ou aviso';

  // RALInst.Recibos
  cmConfiguracaoLimpa = '  configuração %s: links e pacotes da instalação removidos';
  cmDesfazendo = 'Desfazendo %s';
  cmDesfeito = 'Desfeito.';
  cmIDENaoReconstruidaDesinstalar = '  a IDE não foi reconstruída: ela pede para ' +
    'reconstruir ao abrir';
  cmMantidoMudou = '  mantido (mudou depois da instalação): %s';
  cmNenhumaInstalacao = 'Nenhuma instalação do RAL registrada para %s';
  cmReciboDesfeito = ' [desfeito]';
  cmReciboJaDesfeito = 'Recibo já desfeito: %s';
  cmReciboPacotes = ' (%d pacote(s))';
  emApagarArquivo = '  ERRO: não consegui apagar %s (em uso?)';
  emIDEAbertaDesinstalar = 'ERRO: %s está aberto; feche a IDE antes de desinstalar';
  emReciboDelphiWindows = 'ERRO: recibo do Delphi só se desfaz no Windows';
  emReciboMaisNovo = 'ERRO: há uma instalação mais nova nesta IDE (%s); desfaça ela ' +
    'antes, ou desinstale a IDE inteira';
  emReciboSemListas = 'ERRO: recibo do Lazarus sem as listas da configuração';
  emReciboTipo = 'ERRO: tipo de recibo desconhecido: %s';
  emReconstrucaoFalhou = 'ERRO: a reconstrução da IDE falhou; a configuração já está ' +
    'sem os pacotes, e a IDE pede para reconstruir ao abrir';

  // RALInst.Registro.Delphi
  cmRegistroApagado = '  apagado: %s';
  cmRegistroJaRegistrado = '  %s: %s já registrado';
  cmRegistroOutraPasta = '  %s -= %s  (mesmo pacote em outra pasta)';
  cmRegistroRestaurado = '  restaurado: %s';
  cmRegistroRevertido = '  registro devolvido ao que era (%d valor(es))';
  cmRegistroVariavel = '  variável $(%s) = %s';
  cmRegistroVariavelEra = '  variável $(%s) = %s  (era %s)';
  emRegistroAbrir = 'ERRO: não foi possível abrir %s';
  emRegistroGravar = 'ERRO: não foi possível gravar %s: %s';

  // RALInst.Rodada (e o plano da tela)
  cmBaixandoDep = '== Baixando %s';
  cmBaixandoRAL = '== Baixando o PascalRAL %s';
  cmDelphiSoWindows = 'o Delphi só existe no Windows';
  cmDesinstalacaoComErro = '%s: a desinstalação terminou com erro';
  cmDesinstalado = '%s: desinstalado';
  cmNadaAInstalar = '%s: nada a instalar';
  cmNadaAFazerRodada = 'Nada a fazer: as IDEs já têm esta versão do RAL com estes ' +
    'recursos.';
  cmNenhumaIDEAlterada = 'Nenhuma IDE foi alterada.';
  cmNenhumPedidoExiste = '%s: nenhum dos pacotes pedidos existe no %s';
  cmPlanoBaixarDep = 'Baixar %s %s%s para %s (para %s)';
  cmPlanoBaixarRAL = 'Baixar o PascalRAL %s';
  cmPlanoCommit = ' (commit %s)';
  cmPlanoDe = ' de %s';
  cmPlanoErroDep = 'ERRO: %s — sem ela, %s fica de fora';
  cmPlanoFontesLocal = 'Fontes do RAL: %s (pasta local, nada é baixado)';
  cmPlanoNaoExistem = 'ATENÇÃO: não existem nesta versão do RAL: %s';
  cmPlanoPara = ' para %s';
  cmPlanoSubmodulos = '  com os submódulos: %s';
  cmRelatorioAvisos = '%s: %s; %d aviso(s): %s';
  cmTerminouComErro = 'terminou com erro';
  emBaixadosSemPacotes = 'os fontes baixados em %s não têm pacotes';
  emEscolhaVersaoOuPasta = 'escolha a versão do RAL ou uma pasta local';
  emLerVersao = 'não foi possível ler a versão %s: %s';
  emNenhumaIDE = 'nenhuma IDE escolhida';
  emSemPacotesNaPasta = 'nenhum pacote do RAL em %s (a pasta deve conter pkg e src)';
  emVersaoDesconhecida = 'versão desconhecida: %s';
  emVersaoSemPacotes = 'a versão %s não tem pacotes do RAL';

  // RALInst.Existente
  cmExistenteSoPaths = 'só o library path';

  // RALInst.Situacao
  cmFontesAMao = 'instalado à mão';
  cmFontesDaPasta = 'da pasta %s';
  cmMudancaAtualizar = 'Atualizar o RAL %s → %s';
  cmMudancaInstalar = 'Instalar o RAL %s';
  cmMudancaModificar = 'Só mudar os recursos (continua o RAL %s)';
  cmMudancaNada = 'Nada a fazer: já tem o RAL %s com estes recursos';
  cmMudancaRecompilar = 'Recompilar o RAL %s: os fontes mudaram desde a instalação';
  cmMudancaReinstalar = 'Reinstalar o RAL %s';
  cmMudancaTrocar = 'Trocar o RAL %s pelo %s';
  cmMudancaVoltar = 'Voltar o RAL %s → %s (versão anterior)';

  // RALInst.Instalar.Delphi / Lazarus: o que a IDE ja tem
  cmLazarusJaInstalado = 'já instalado';
  cmPlanoJaInstalado = '    %s  (já instalado, fica como está)';
  cmPlanoPacotesParcial = '  pacotes (só o que falta é compilado):';
  cmPlanoSaiDaIDE = '    sai da IDE: %s — %s';
  cmPlanoSoRegistrarNaIDE = '    %s  (já compilado desta versão: só entra na IDE)';
  cmPlanoTirarLink = '    tirar o link: %s — %s';
  cmSaiDaIDE = '  %s -= %s  (sai da IDE)';
  cmSaiNaoExiste = 'não existe no RAL %s';
  cmSaiNaoMarcado = 'não foi marcado';
  cmSaiTrocado = 'a 2.0 o trocou por %s';
  cmSaiOutraPasta = 'aponta para outra pasta';
  cmSaiBplTrocado = 'dá lugar a %s, com o sufixo desta versão do Delphi';
  cmPlanoPastaVersao = '  pacotes de %s';
  wmRALNoDPM = 'o DPM já tem o RAL para o %s (%s): ele carrega os pacotes por projeto, ' +
    'e a IDE recusa a mesma bpl registrada pelo instalador. Use um dos dois nesta IDE: ' +
    'remova o RAL dos projetos do DPM, ou não o instale aqui';
  cmSituacao = '== %s';

  // RALInst.Instalar.Delphi / Lazarus: desinstalar
  cmApagarVariavel = '  apagar a variável $(PascalRAL) (%s)';
  cmBplsFicam = '  os .bpl de uma instalação feita à mão ficam no disco';
  cmCaminhoRemovido = '  %s: tirado do library path %s';
  cmDesfazerDesinstalacao = '  para desfazer: %s';
  cmDesfazerRecibos = '  desfazer %d instalação(ões) feitas pelo instalador';
  cmDesinstaladoSemResto = '  nada mais do RAL na IDE';
  cmDesinstalarNadaAFazer = '  nenhum RAL instalado nesta IDE: nada a desinstalar';
  cmLinkRemovido = '  link tirado: %s';
  cmOutrosUsamRAL = '  continuam na IDE, e sem o RAL não carregam: %s';
  cmOutrosUsamRALAviso = 'continuam na IDE e sem o RAL não carregam: %s';
  cmPacoteRemovidoLazarus = '  tirado da IDE: %s';
  cmPlanoDesinstalar = 'Desinstalar o RAL:';
  cmPlanoIDE64 = '  IDE de 64 bits: os pacotes de design também em Win64 ' +
    '(Known Packages x64)';
  cmTirarCaminhos = '  tirar %d entrada(s) do RAL do library path';
  cmTirarDaIDE = '  tirar da IDE: %s';
  cmTirarDaIDE64 = '  tirar da IDE de 64 bits: %s';
  cmTirarLinks = '  tirar os links dos pacotes: %s';
  cmVariavelRemovida = '  variável $(PascalRAL) apagada (%s)';

  // RALInst.Tar
  emTarAbrir = 'não foi possível abrir %s';
  emTarTruncado = 'tar truncado';
  emTarTruncadoEm = 'tar truncado em %s';
  wmTarEntradaSuspeita = 'entrada suspeita no tar, ignorada: %s';

  // RALInst.Zip
  emZipExtrair = 'não foi possível extrair %s: %s';
  emZipNaoExiste = '%s não existe em %s';
  emZipNaoLido = '%s não pôde ser lido de %s';
  wmZipEntradaSuspeita = 'entrada suspeita no zip, ignorada: %s';

  // RALInst.Motores
  emIDESemMotorPossivel = '%s: nenhum motor do RAL cabe nesta IDE, então o RAL não ' +
    'pode ser instalado nela.';
  emSemMotor = '%s: nenhum motor escolhido. O RAL não funciona sem um; escolha ao ' +
    'menos um destes: %s.';
  cmConjuntoFuncional = '%s; o resto é opcional';
  cmConjuntoMotor = 'um motor entre %s';
  cmConjuntoNaoCompilou = '%s não compilou — %s';
  cmConjuntoNenhumMotor = 'nenhum motor compilou (%s)';
  cmConjuntoPlataforma = '%s em %s';
  cmConjuntoSemMotivo = 'veja o log';
  wmSemMotorNaIDE64 = 'A IDE de 64 bits fica sem motor do RAL: %s. A de 32 ' +
    'bits foi instalada normalmente';

  // RALInst.Promocao (F14: nunca pior do que estava)
  cmPromocaoDesfeita = '  devolvido: %s';
  cmPromovidos = '  %d arquivo(s) trocados na pasta da IDE';
  emPromocaoDesfazer = 'não foi possível devolver %s: renomeie à mão, tirando o ' +
    '".anterior"';
  emPromoverGravar = 'não foi possível gravar %s (a IDE ou outro programa está com ele ' +
    'aberto?)';
  emPromoverRenomear = 'não foi possível renomear %s (a IDE ou outro programa está com ' +
    'ele aberto?)';
  emPromoverSemArquivo = 'o compilador não gravou %s';

  // F14: o conjunto funcional
  cmNadaMudou = 'Nada mudou nesta IDE: %s';
  cmPlanoConjunto = '  instala se compilar: %s';
  cmPlanoConjuntoCopia = '  compila antes numa cópia da configuração; a verdadeira só ' +
    'muda se %s compilar';
  cmCompilandoNaCopia = '== compilando numa cópia da configuração (%s)';
  cmCompilandoPacoteLazarus = '[lazbuild] %s';
  cmPlanoSoRuntimeLazarus = '  modo: só runtime (os pacotes só são registrados: os ' +
    'projetos podem exigi-los; nada vai para a IDE, que não é reconstruída)';
  emDadosMigrados = 'Dados da versão anterior copiados de %s para %s (os originais continuam lá).';
  emPastaDadosUsuario = 'A pasta do instalador (%s) não aceita gravação: os dados ficam em %s.';
  emCopiaConfiguracao = 'não foi possível copiar a configuração para %s';
  emRegistroIncompleto = 'uma escrita no registro falhou; o registro e os arquivos ' +
    'voltaram ao que eram';

  // F17: library path em todas as plataformas do Delphi
  cmPlanoForaDaPlataforma = '    %s: sem %s (não serve nesta plataforma)';
  cmPlanoPlataformaSemChave = '  %s está instalada, mas a IDE ainda não foi aberta ' +
    'depois disso: abra a IDE uma vez e rode o instalador de novo para pôr o library ' +
    'path nela';
  wmPlataformaSemChave = '%s instalada e sem library path na IDE: abra a IDE uma vez e ' +
    'rode o instalador de novo';

  // F21: a versão que a árvore declara
  cmFontesDaPastaVersao = '%s da pasta %s';

  // F18: só runtime
  cmExistenteSoRuntime = 'só runtime (nada na IDE)';
  cmForaSoRuntime = 'só de design (instalação só runtime)';
  cmPlanoSoRuntime = '  modo: só runtime (compila os pacotes, nada vai para a IDE)';
  cmSaiFicaDeFora = 'fica de fora desta rodada (veja o motivo no aviso)';
  cmSaiSoRuntime = 'instalação só runtime: sai da IDE, o .bpl fica';
  wmSoRuntimeDesignide = '%s exige o designide, que não é redistribuível: um programa ' +
    'compilado com pacotes de runtime não roda fora da máquina de desenvolvimento ' +
    '(é da 1.x; a 2.0 separou o design)';

  // F20: arquivos de tempo de execução das dependências
  wmRedistCopiado = '%s — vai junto do executável do seu programa (o instalador não ' +
    'sabe onde ele fica)';
  cmCopiadoRedist = '  copiado para %s';
  cmPlanoDepPlataformas = '      library path dela em: %s';
  emAcaoCopiar = 'copiar-arquivo precisa de "arquivos" e "plataforma"';
  emCopiarArquivo = '%s: não foi possível copiar %s para %s';
  emCopiarSemArquivo = '%s: nenhum arquivo casa com %s';
  emLibpathPlataformas = '"plataformas" no libpath só vale no bloco do Delphi';

  // F15: o manifesto com faixa de versão do RAL
  cmMotivoVersaoBloqueada = 'esta versão do RAL não serve nesta IDE: %s';
  emVersaoNaoServe = '%s não recebe esta versão do RAL: %s';
  emManifestoBloqueioSemMotivo = 'um bloqueio precisa de "motivo"';
  emManifestoSemIDESemMotivo = 'uma regra "sem-ide" precisa de "motivo"';

  // F19: limpar o que ninguem usa
  cmSobraApagada = '  apagado: %s (%s)';
  cmSobraCache = 'cache de downloads (zips das versões e das dependências)';
  cmSobraPreparo = 'pasta de preparo de uma rodada interrompida';

  // F21: o migrador dos projetos
  emAtuSemMigrador = 'a versão %s não tem o migrador deste sistema (%s): não conta ' +
    'como atualização';
  emMigradorAbrir = 'não foi possível abrir o migrador: %s';
  emMigradorAusente = 'o migrador dos projetos não está em %s: ele vem no mesmo ' +
    'release do instalador';
  wmMigradorTrocaDepois = '%s está aberto: a versão nova fica ao lado dele e entra na ' +
    'próxima vez que o instalador abrir';

  // F16: verificadas por amostragem
  cmFalhouNaVarredura = 'não compilou na verificação do projeto (%s)';
  cmPlanoNaoVerificada = '  esta versão do RAL não foi verificada nesta IDE (o projeto ' +
    'testa por amostragem); se não compilar, nada muda na IDE';
  cmPlanoVerificada = '  verificada nesta IDE pelo projeto em %s';
  cmVerificadasEmbutida = 'lista embutida de verificadas';
  emVerificadasFormato = '%s não é uma lista de verificadas (formato 1)';

  // F16: o FPC Unleashed e o Delphi mais novo que a tabela
  cmDelphiMaisNovo = 'Delphi (BDS %s, mais novo que o %s)';
  cmLazarusUnleashed = 'Lazarus %s (FPC Unleashed %s)';
  // 5.99 e o numero do desenvolvimento (trunk, fixes, FPC 3.3): varias pastas
  // com a mesma versao se distinguem pelo FPC e pela pasta
  cmLazarusDesenvolvimento = 'Lazarus %s (desenvolvimento, FPC %s) — %s';
  cmLazarusDesenvolvimentoSemFPC = 'Lazarus %s (desenvolvimento) — %s';
  cmLazarusUnleashedPasta = '%s — %s';
  wmDelphiMaisNovo = 'Delphi mais novo que este instalador conhece: instala com o ' +
    'que o disco diz (rsvars.bat, bin\dcc*.exe); sem verificação nesta versão';
  cmFaixaVariante = 'FPC %s';
  emVarianteDesconhecida = 'fpc-variante desconhecida: %s (use oficial ou unleashed)';

  // F23: a dependencia que vem com a IDE e e antiga (o Indy ate o XE8)
  cmDepDaIDE = '%s que veio com o %s';
  cmDepIDEAntiga = '  o %s %s do %s é anterior ao %s, o mínimo do RAL';
  cmDepIDESem = '  não achei o %s no %s';
  cmDepIDESemDcp = '  o %s de %s não tem os pacotes compilados (.dcp) neste Delphi';
  cmDepIDEUsa = 'o %s do %s é usado pela própria IDE (%s) e não pode ser trocado';
  cmRegistroNoInicio = '  %s %s: %s no início';
  cmTrocaDaIDE = 'pacotes da IDE que usam o %s antigo e deixam de carregar (não ' +
    'há como recompilá-los contra o novo): %s';
  cmTrocaDaIDESai = 'pacotes da IDE que usam o %s antigo e não compilaram com o novo; ' +
    'saem da lista da IDE: %s';
  cmTrocaDataSnap = 'no %s, o DataSnap deixa de funcionar com a troca do %s: ele foi ' +
    'compilado contra o antigo';
  cmTrocaOutraCopia = 'há outra cópia do %s que o Windows pode carregar no lugar da ' +
    'nova; confira e apague se não a usa: %s';
  cmTrocaOutros = 'componentes seus que usam o %s antigo e deixam de carregar; ' +
    'recompile-os contra o novo e marque-os de novo em Component > Install Packages: %s';
  cmTrocaDataSnapHTTP = 'no %s, deixam de compilar os projetos com DataSnap por HTTP ' +
    '(IndyPeerImpl), Web App Debugger (SockApp) e a API antiga do Azure (DSAzure): os ' +
    'fontes da IDE não servem para o %s novo. O DataSnap por TCP continua funcionando';
  cmTrocaPlataformas = 'o %s continua o antigo em %s: o novo não compila nelas neste ' +
    'Delphi';
  cmTrocaSemAntiga = 'o %s está sem o %s: entra o novo';
  cmTrocaVersao = '%s %s do %s é anterior ao %s que o RAL exige: o novo entra no lugar ' +
    'dele. Os arquivos antigos saem da pasta da IDE e ficam guardados nela; desinstalar ' +
    'o RAL os traz de volta';
  cmDepIDEVoltou = '  há arquivos antigos do %s na pasta do %s de novo: a troca é refeita';
  cmFalhaPermissao = 'o instalador não pode gravar na pasta da IDE';
  cmFalhaAcaoPermissao = 'feche o instalador e abra-o de novo com "Executar como administrador"';
  cmGuardaJaExiste = '  já existe na IDE, a cópia guardada fica onde está: %s';
  cmGuardaRecuperando = 'uma instalação anterior parou no meio; devolvendo os arquivos da ' +
    'IDE guardados em %s';
  cmGuardaTirou = '%d arquivo(s) antigos saíram da pasta da IDE e estão guardados em %s';
  cmGuardaVaiVoltar = '  volta para a pasta da IDE o que o instalador tinha tirado dela: %s';
  cmGuardaVoltou = '%d arquivo(s) antigos voltaram para %s';
  cmRegistroTrocado = '  %s %s -= %s';
  emAcaoSubstituir = 'substituir-pacotes precisa de "pacotes" e de "tirar-da-ide"';
  emGuardaCriar = 'não consegui criar a pasta %s, onde ficam guardados os arquivos da IDE';
  emGuardaLista = 'ERRO: não li a lista dos arquivos guardados em %s';
  emGuardaTirar = 'não consegui tirar da pasta da IDE o arquivo %s';
  emGuardaVoltar = 'ERRO: não consegui devolver à IDE o arquivo %s';
  emTrocaPermissao = 'a troca dos arquivos do %s precisa de administrador (sem permissão ' +
    'para gravar em %s): feche o instalador e abra-o com "Executar como administrador"';
  emMinimoIncompleto = '"minimo" é só do delphi e precisa de "versao", "unidade", ' +
    '"arquivo", "expressao" e "pasta-ide"';

implementation

end.
