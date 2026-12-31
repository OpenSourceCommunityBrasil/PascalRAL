/// Texts written by the screens in code, kept in one place for translation.
unit RALInst.Tela.Mensagens;

{$mode ObjFPC}{$H+}

{ Mesmos prefixos de RALInst.Mensagens (em = erro, wm = aviso, cm = texto
  comum). O texto original e o portugues; as traducoes ficam em
  languages/ralinstaller.<idioma>.po, embutidas no executavel. }

interface

resourcestring
  // RALInst.Tela.Modelo
  cmTemaClaro = 'Claro';
  cmTemaEscuro = 'Escuro';
  cmVersaoInstalador = 'Instalador versão %s';

  // RALInst.Tela.Espera / thread de trabalho
  cmCalculandoPlano = 'Calculando o plano...';
  cmInstalando = 'Instalando...';
  cmDesinstalando = 'Desinstalando...';
  cmErroNaRodada = 'Erro: %s';
  cmFecharEmExecucaoTitulo = 'Fechar o instalador';
  cmFecharEmExecucaoPergunta = 'O instalador ainda está trabalhando. Fechar agora ' +
    'pode deixar a instalação pela metade. Fechar mesmo assim?';

  // RALInst.Tela.IDE
  cmEscolhaIDE = 'Escolha uma IDE.';

  // RALInst.Tela.ItemIDE
  cmAvisosIDE = '  (%d aviso(s))';
  cmDicaConfiguracao = 'Configuração: %s (%s)';
  cmDicaOrigem = 'Origem: %s';
  cmDicaRAL = 'RAL instalado: %s';
  cmDicaRegistro = 'Registro: HKCU%s';
  cmRALNaIDE = '  — RAL instalado';
  cmRALVersaoNaIDE = '  — RAL %s instalado';

  // RALInst.Tela.Instalacao, RALInst.Tela.Delphi e RALInst.Tela.Lazarus
  cmIDEComErro = '==== %s: terminou com erro (detalhes acima)';
  cmIDEConcluida = '==== %s: concluído';
  cmNadaAInstalarTipo = '%s: nada a instalar (os recursos escolhidos não existem no %s)';
  cmNaoSuportada = 'ERRO: instalação ainda não suportada nesta IDE: %s';
  cmNaoSuportadaPlano = '%s: instalação ainda não suportada';
  cmNenhumRecursoExiste = 'Nenhum dos recursos escolhidos existe no %s.';
  cmNenhumRecursoExistePlano = '%s: nenhum dos recursos escolhidos existe no %s';
  cmRALPorRecibos = 'pelo instalador (%d instalação(ões))';
  cmResumoComErro = '%s: terminou com erro (veja o log acima)';
  cmResumoDesinstalado = '%s: RAL desinstalado';
  cmResumoDesinstalarErro = '%s: a desinstalação terminou com erro (veja o log ' +
    'acima)';
  cmResumoInstalado = '%s: instalado';
  cmResumoMudanca = '%s: %s';
  cmResumoMudancaErro = '%s: %s — terminou com erro (veja o log acima)';
  cmResumoMudancaOk = '%s: %s — concluído';
  cmResumoRALVersao = 'RAL %s: %s';
  cmResumoSemRAL = '%s: sem RAL, nada a desinstalar';

  // RALInst.Tela.VersoesIDE
  cmAguardeBusca = 'Aguarde a busca das IDEs terminar (ou cancele a busca).';
  cmErroBusca = 'A busca das IDEs parou com erro: %s';
  cmMarqueUmaIDE = 'Marque ao menos uma IDE para instalar.';
  cmNenhumaIDENaPasta = 'Nenhuma instalação encontrada em %s';
  cmProcurandoIDEs = 'Procurando as IDEs instaladas...';

  // RALInst.Tela.Recursos
  cmAguardeCarga = 'Aguarde: a versão do PascalRAL ainda está sendo lida.';
  cmBaixandoDeMB = 'baixando... %.1f de %.1f MB';
  cmBaixandoMB = 'baixando... %.1f MB';
  cmCarregando = 'Carregando...';
  cmCatalogoAvisos = ' — %d aviso(s)';
  cmConsultandoVersoes = 'Consultando as versões no GitHub...';
  cmContinuaMarcado = '%s continua marcado: é necessário para %s.';
  cmDependenciaCircular = 'dependência circular';
  cmDependeDe = 'depende de %s, que não serve nas IDEs escolhidas';
  cmDestinoEscolha = 'Escolha a pasta onde o PascalRAL será instalado.';
  cmDestinoLocal = 'Os fontes são usados onde estão; nada é baixado.';
  cmDestinoPasta = 'O RAL fica em %s. Pasta permanente: as IDEs passam a apontar ' +
    'para ela.';
  cmEscolhaPastaFontes = 'Escolha a pasta dos fontes do PascalRAL.';
  cmEscolhaPastaInstalacao = 'Escolha a pasta de instalação.';
  cmEscolhaVersao = 'Escolha a versão do PascalRAL.';
  cmFaltaFonte = 'falta o fonte %s';
  cmFaltaSubmodulo = 'falta o submódulo %s (git submodule update --init)';
  cmFicaDeForaEm = '  [fica de fora em %s]';
  cmGrupoAssistentes = 'Assistentes de projeto';
  cmGrupoBase = 'Pacotes base';
  cmGrupoCompressao = 'Bibliotecas de compressão';
  cmGrupoDBWare = 'Módulos DBWare';
  cmGrupoModulos = 'Módulos';
  cmGrupoMotores = 'Motores (engines)';
  cmGrupoOutros = 'Outros';
  cmGrupoPlugins = 'Plugins';
  cmGrupoStorage = 'Storage';
  cmGrupoSwagger = 'Swagger';
  cmLendoVersao = 'Lendo a versão %s...';
  cmInstaladoEm = '  (instalado em %s)';
  cmInstaladoNaIDE = '  (instalado)';
  cmMarqueRecursoMinimo = 'Marque ao menos um recurso: nenhuma IDE marcada tem o RAL para ' +
    'desinstalar.';
  cmMarqueUmRecurso = 'Marque ao menos um recurso. Sem nenhum marcado, o ' +
    'instalador desinstala o RAL das IDEs que já o têm, e nenhuma das IDEs ' +
    'marcadas tem.';
  cmNadaMarcadoDesinstala = 'Nenhum recurso marcado: o RAL será desinstalado ' +
    'destas IDEs:' + LineEnding + LineEnding + '%s' + LineEnding + 'Continuar?';
  cmNecessario = '  (necessário)';
  cmOcultosDica = 'Não aparecem na lista porque nenhuma IDE escolhida os aceita:';
  cmPastaDeOutro = 'A pasta %s já existe e não foi criada pelo instalador. Escolha ' +
    'outra pasta de instalação.';
  cmPastaFontesLocal = 'Pasta dos fontes do PascalRAL (a que contém pkg e src)';
  cmPastaInstalacao = 'Pasta de instalação (os fontes do RAL e das dependências ficam ' +
    'nela)';
  cmPastaLocalFontes = 'Pasta local com os fontes (desenvolvimento do RAL)';
  cmPastaNaoEncontrada = 'Pasta não encontrada.';
  cmPastaSemPacotes = 'Nenhum pacote do RAL nesta pasta (ela deve conter pkg e src).';
  cmRecursosNaVersao = '%d recurso(s); %d marcado(s)';
  cmRecursosOcultos = '; %d oculto(s)';
  cmSemVersoes = 'Não foi possível consultar as versões do PascalRAL: %s' + LineEnding +
    LineEnding + 'Só dá para instalar a partir de uma pasta local.';
  cmSituacaoMais = ' (e mais %d; veja a dica)';
  cmSituacaoMesma = 'Já instalada: %s';
  cmSoDoTipo = '  (só %s)';

  // RALInst.Tela.Instalar
  cmAtualizarTitulo = 'Atualizar o PascalRAL';
  cmBotaoAtualizar = 'Atualizar';
  cmBotaoFinalizar = 'Finalizar';
  cmPredefinicoes = 'Predefinições';
  cmPersonalizado = 'Personalizado';
  cmPredefinicoesDica = 'Marca de uma vez os recursos de um uso comum; o que eles exigem vem junto.';
  cmPredefinicaoNota = ' (parcial)';
  cmPredefinicaoAusentes = 'Predefinição "%s": não há nesta versão ou IDE (ignorado): %s';
  cmInstalacaoConcluidaTitulo = 'Instalação concluída';
  cmMigrarPergunta = 'A instalação terminou. Você gostaria de migrar algum projeto para essa versão?';
  cmMigrarSim = 'Sim';
  cmMigrarAgoraNao = 'Agora não';
  cmBotaoDesinstalar = 'Desinstalar';
  cmBotaoInstalar = 'Instalar';
  cmCliqueDesinstalar = 'Clique em Desinstalar para executar.';
  cmCliqueInstalar = 'Clique em %s para executar.';
  cmDesinstalacaoComErros = 'Desinstalação terminou com erros — veja as linhas ERRO ' +
    'acima.';
  cmDesinstalacaoConcluida = 'Desinstalação concluída.';
  cmDesinstalarPergunta = 'Remover o RAL destas IDEs:' + LineEnding + LineEnding +
    '%s' + LineEnding + 'O que o instalador fez é desfeito: o registro, o library ' +
    'path e a configuração voltam ao que eram e os .bpl gravados são apagados. O ' +
    'que foi instalado à mão sai do registro e da configuração (os .bpl ficam no ' +
    'disco), com um registro para desfazer. O Lazarus é reconstruído sem os ' +
    'pacotes; as dependências não são tocadas. Feche as IDEs antes.' + LineEnding +
    LineEnding + 'Desinstalar agora?';
  cmDesinstalarTitulo = 'Desinstalar o PascalRAL';
  cmInstalacaoComErros = 'Instalação terminou com erros — veja o bloco Falhas e as ' +
    'linhas ERRO acima.';
  cmInstalacaoConcluida = 'Instalação concluída.';
  cmInstalarPergunta = 'O que muda em cada IDE:' + LineEnding + LineEnding + '%s' +
    LineEnding + 'A configuração delas será alterada (pacotes, library path e, no ' +
    'Delphi, o registro). Feche-as antes de continuar.' + LineEnding + LineEnding +
    'Continuar?';
  cmInstalarTitulo = 'Instalar o PascalRAL';
  cmLog = 'Log: %s';
  cmRuidoSoNoArquivo = '(%d linhas de avisos e notas do compilador estão só no arquivo de log)';
  cmNadaAFazerTodas = 'Nada a fazer: as IDEs marcadas já têm esta versão do RAL com ' +
    'estes recursos. Para compilar e registrar tudo de novo, use "Reinstalar mesmo ' +
    'assim".';
  cmOQueSeraFeito = 'O que será feito:';
  cmPlanoTitulo = 'Plano:';
  cmReinstalarPergunta = 'Compilar e registrar de novo todos os recursos marcados, ' +
    'mesmo nas IDEs que já os têm desta versão?' + LineEnding + LineEnding +
    'Feche as IDEs antes. Reinstalar agora?';
  cmReinstalarTitulo = 'Reinstalar o PascalRAL';

  // F19: limpar o que ninguém usa (RALInst.Tela.Limpeza)
  cmProcurandoSobras = 'Procurando o que ficou para trás...';
  cmLimpandoSobrasEspera = 'Apagando o que ficou para trás...';
  cmLimpandoSobras = '==== Apagando o que nenhuma IDE usa mais';
  cmLimpezaApagar = 'Apagar os marcados';
  cmLimpezaComErros = 'Algo não pôde ser apagado (veja o log acima).';
  cmLimpezaFeita = 'Limpeza feita: %s liberados.';
  cmLimpezaManterTudo = 'Manter tudo';
  cmLimpezaPergunta = 'O instalador baixou isto e nenhuma IDE usa mais. Desmarque o ' +
    'que quer manter; o resto é apagado, e não há como desfazer.';
  cmLimpezaTitulo = 'Limpar o que ficou para trás';
  cmLimpezaTotal = 'A apagar: %s';

  // F21: o migrador dos projetos
  cmMigrarDica = 'Os seus projetos usavam o RAL %s: o migrador atualiza o que mudou ' +
    'para a %s (link abaixo).';
  cmMigrarProjetos = 'Atualizar os meus projetos para a %s';

  // F15/F16 na tela de recursos
  cmNaoVerificadaEm = 'Não verificada em: %s (instala; se não compilar, nada muda)';
  cmNaoVerificadaNaIDE = 'não verificada nesta IDE (instala; se não compilar, nada muda)';
  cmOutrasVersoes = '— outras versões —';
  cmVerificadaNaIDE = 'verificada nesta IDE em %s';
  cmIDENaoSuportada = ' — o RAL não suporta esta IDE (%s)';

  // RALInst.Tela.Principal
  cmAbraDeNovo = 'Atualizado para a versão %s; abra o instalador de novo. (%s)';
  cmAtualizacaoNaoFeita = 'A atualização não foi feita: %s' + LineEnding +
    'O instalador continua na versão %s.';
  cmAtualizadoPara = 'O RAL Installer foi atualizado para a versão %s.';
  cmBaixarReiniciar = 'Baixar e reiniciar agora?';
  cmMaisInstalacoes = ' (e mais %d instalação(ões) antes)';
  cmNaoVerificouVersao = ' — não foi possível verificar se há versão nova';
  cmResumoTitulo = '==== Resumo';
  cmVersaoNovaDisponivel = 'A versão %s está disponível (esta é a %s).';
  cmVersaoNovaTitulo = 'Versão nova do RAL Installer';

implementation

end.
