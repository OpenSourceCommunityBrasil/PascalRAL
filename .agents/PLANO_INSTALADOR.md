# Plano de conclusão do RAL Installer

Levantamento do estado do instalador e plano para automatizar a instalação do
PascalRAL em **todas** as IDEs da máquina — Delphi e Lazarus no Windows, Lazarus
no Linux e no macOS — sem o usuário precisar abrir IDE nenhuma.

Escrito em 2026-09-16 a partir da árvore do branch `installer`, do repositório do
RAL (`PascalRAL-dev`) e da wiki. Os números de linha valem para o commit
`3ba7db7` mais as modificações não commitadas daquele momento (todas cosméticas).

Premissas do produto, conforme pedido:

- instalação fácil e **personalizada**: o usuário escolhe o que entra;
- instala em **várias IDEs** numa passada só;
- **versionamento independente** do pacote principal;
- **esperto o bastante** para achar pacote novo sozinho e deduzir a ordem;
- alternativa de **só apontar os fontes no library path**, sem instalar nada;
- **baixa e instala as dependências sozinho**, cada uma do jeito dela, por uma
  receita em JSON — dependência nova se configura sem recompilar o instalador;
- **escolhe a versão do RAL**: a estável mais recente por padrão, ou a tag, o
  release ou o branch que o usuário pedir;
- **se atualiza sozinho** a partir dos releases do próprio repositório.

## 0. A forma do produto

**Um executável só, compilado por FPC/Lazarus, para cada sistema.** É por isso
que a ferramenta foi escrita em Lazarus e não em Delphi: o Lazarus compila o
mesmo fonte para Windows, Linux e macOS, e o instalador precisa rodar nos três.

**Instalar no Delphi não exige projeto Delphi.** O instalador nunca abre a IDE e
nunca compila a si mesmo com o `dcc32`: ele *chama* as ferramentas de linha de
comando do Delphi — `dcc32`/`dcc64` para os pacotes, `brcc32` para os `.res` — e
escreve o registro. Tudo isso é `TProcess` e `TRegistry` a partir do binário FPC.
Nenhum `.dpr`, `.dproj` ou `.groupproj` do instalador precisa existir.

**O alcance do Delphi é o Windows, e só ele.** A IDE não existe nos outros
sistemas, então o binário de Linux e o de macOS instalam apenas em Lazarus. O
código que fala com o Delphi (registro, `dcc32`, `brcc32`, caminhos do BDS) vive
sob `{$IFDEF MSWINDOWS}`, e fora do Windows a tela de escolha de IDE nem oferece
o Delphi — não como falha, mas porque ali ele não existe.

| Binário | Delphi | Lazarus |
| --- | --- | --- |
| Windows (win32/win64) | sim — `dcc32`/`brcc32` + registro | sim — `lazbuild` |
| Linux (x86_64) | não se aplica | sim — `lazbuild` |
| macOS (x86_64/aarch64) | não se aplica | sim — `lazbuild` |

**O fluxo do usuário** (confirmado em 2026-09-17): baixa o instalador, abre,
escolhe — versão do RAL, IDEs, recursos e **uma pasta** —, e só então o
instalador baixa **tudo** para essa pasta (os fontes do RAL, os submódulos e os
fontes das dependências) e instala de acordo com a escolha, sozinho. Três
consequências que atravessam o plano:

1. **Nada é baixado antes de o usuário confirmar.** As telas de escolha precisam
   saber quais pacotes existem na versão escolhida *sem* o RAL em disco: o
   catálogo (F2) lê de uma origem abstrata, e na GUI essa origem é o GitHub —
   o **zip da versão**, baixado para o cache pelo `codeload.github.com` (fora do
   limite da API) e lido sem extrair; o mesmo zip vai para a pasta na execução
   (F8). Nada é gravado na pasta do usuário antes da confirmação.
2. **A pasta escolhida é permanente.** Library path, variáveis de ambiente,
   links de `.lpk` e o recibo apontam para ela: não é pasta temporária, e apagar
   depois quebra as IDEs. A tela tem de dizer isso, e o layout dentro dela é
   fixo e versionado (`<pasta>/PascalRAL/<versão>/`,
   `<pasta>/dependencias/<nome>/<versão>/`), para uma atualização não pisar na
   instalação que está funcionando.
3. **Baixar é uma etapa da execução, com falha própria.** Antes de compilar
   qualquer coisa, tudo o que o plano exige tem de estar na pasta; falha de rede
   no meio para a rodada sem ter tocado em IDE nenhuma.

O caso de quem desenvolve o próprio RAL continua valendo: apontar uma pasta
local já existente pula o download dos fontes do RAL (F8).

---

## 1. Estado atual

Aplicação Lazarus (LCL), wizard de 5 telas encadeadas por um `TNotebook` em
`fontes/umain.pas`: idioma → Delphi ou Lazarus → versões encontradas → recursos →
instalação. Tema claro/escuro e i18n própria, com gerador de `.po`
(`fontes/i18n_utils.pas`, botão `bTranslate` em `umain`).

| Peça | Unit | Estado |
| --- | --- | --- |
| Descoberta de Delphi | `fontes/delphiutils.pas` | Só registro: `Borland\Delphi`, `Borland\BDS`, `CodeGear\BDS`, `Embarcadero\BDS`, lendo `App`, `ProductVersion`, `Personalities` |
| Descoberta de Lazarus | `fontes/lazarusutils.pas` | Varre `A:\`…`Z:\` inteiros atrás de `lazarus.exe` + `lazbuild.exe`; botão de adicionar pasta manualmente |
| Base comum das IDEs | `fontes/ideutils.pas` | `TIDEObjectData` (nome, versão, exe, ícone, `TProcess`) e `TIDEFinder`; `Install` é **abstrato** |
| Modelo do manifesto | `fontes/installparser.pas` | `TInstaller` → `packages` (engines / databases / compression) + `depedancies`; leitura de JSON pronta, escrita não |
| Download | `fontes/githubutils.pas`, `fontes/http_client.pas`, `fontes/ralzipper.pas`, `fontes/tar_gzip.pas` | zipball da API do GitHub, unzip e `.tgz` (static do mORMot2) |
| Instalação Lazarus | `fontes/lazarusutils.pas` | Monta listas de `.lpk` e chama `lazbuild --build-ide= --add-package[-link]` |
| Instalação Delphi | — | **não existe** |

> **2026-09-25:** a tabela acima é a foto de 2026-09-16. As units das telas
> seguem hoje o padrão do RAL e moram em `fontes/telas` (ver "Revisão de
> 2026-09-25" no fim da §5): `umain` → `RALInst.Tela.Principal`, `ufrm_modelo`
> → `RALInst.Tela.Modelo`, `ufrm_idioma` → `RALInst.Tela.Idioma`, `ufrm_ide` →
> `RALInst.Tela.IDE`, `ufrm_ide_versions` → `RALInst.Tela.VersoesIDE`,
> `ufrm_ide_version` → `RALInst.Tela.ItemIDE`, `ufrm_recursos` →
> `RALInst.Tela.Recursos`, `ufrm_install` → `RALInst.Tela.Instalar`, `udm` →
> `RALInst.Tela.Imagens`, `utools` → `RALInst.Tela.Temas`, `ideutils` →
> `RALInst.Tela.Instalacao` (`TIDEObjectData` → `TIDETela`), `delphiutils` →
> `RALInst.Tela.Delphi`, `lazarusutils` → `RALInst.Tela.Lazarus`, `i18n_utils`
> → `RALInst.Tela.GeradorPO`; `tar_gzip` saiu (era `RALInst.Tar`).

Lixo a remover: `fontes/githubral.pas` (aponta para o repositório do
REST-DataWare, morto e substituído por `githubutils`), `assets_old/` (imagens
antigas) e `src/` (telas não versionadas de um desenho anterior).

---

## 2. Lacunas, em ordem de gravidade

1. **O lado Delphi é zero.** `Install` é abstrato em `fontes/ideutils.pas:29` e
   `TDelphiObjectData` não sobrescreve: marcar uma IDE Delphi e mandar instalar
   cai em *Abstract Error*. Falta compilar, registrar, library path, environment
   variable, saída de BPL/DCP e plataforma.

2. **Os `.res` não são versionados no repositório do RAL.** Nenhum `.res`
   rastreado (só os `.dcr`). Sobre um zip recém-baixado, `dcc32 PascalRAL.dpk`
   morre em `E1026 File not found: 'PascalRAL.res'`. Sem resolver isto, nenhum
   plano de compilação Delphi funciona.

3. **Nada confere erro.** `fontes/lazarusutils.pas:91` executa o `TProcess` e
   nunca lê `ExitStatus` nem a saída: falha de compilação passa como sucesso.
   Junto disso, `fontes/lazarusutils.pas:279` percorre `vNames.Count` indexando
   `vNamesRAL` (estoura ou imprime nome errado), e `--build-ide=` é disparado
   até três vezes por IDE, inclusive com lista vazia.

4. **Lazarus sem `--primary-config-path`.** Todas as instalações compartilham a
   configuração padrão. Numa máquina com uma dúzia de Lazarus (3.0, 3.2, 3.4,
   3.6, 4.0, 4.2, 4.6, …, mais o layout fpcupdeluxe com `config_lazarus` ao
   lado) o instalador escreve todas no mesmo lugar.

5. **Linux e macOS não compilam.** `fontes/lazarusutils.pas:352` chama
   `ListaDiretorios('/', AOnFind)` — um parâmetro a mais e um identificador que
   não existe; o ramo só não quebra porque ninguém compilou fora do Windows.
   Varrer `/` inteiro é inviável, a tela de IDE esconde o Delphi só em
   `{$IFDEF LINUX}` (nunca em `DARWIN`), e o `.lpi` tem build modes
   Windows32/64 e Linux32/64 — nenhum de macOS.

6. **Delphi não registrado não aparece.** O botão de adicionar pasta manual só
   existe para Lazarus (`fontes/telas/ufrm_ide_versions.pas:254`). É um caso
   real e comum: instalações inteiras em disco, com `bin\dcc32.exe` e
   `bin\rsvars.bat` perfeitamente utilizáveis, que o registro não menciona.

7. **O manifesto é rascunho.** Em `tests/Install2.json` todo `location` de DPK
   aponta para `pkg/Delphi/PascalRAL.dpk` e `version-code` é sempre `-1`; faltam
   pacotes que existem hoje no repositório (`PascalRALDsgn`, `NetHttpRAL`,
   `UniGUIRAL`, `XSocketRAL`, `RALWizard`, `RALDBFireDACLink`,
   `RALDBFireDACObjects`, `RALDBZeosLink`, `RALBSONStorage`, `cgiral`,
   `raldbbson`, `raldbsqldblink`, `raldbzeoslink`). O formato v2 também perdeu o
   que o v1 (`tests/Install.json`) tinha: `install-order`,
   `is-compile`/`is-install` e `library-paths`. E o caminho de produção nem lê
   manifesto: `fontes/installparser.pas:1197` é um comentário
   `// baixar do github` — só o `{$IFDEF INSTALL_TEST}` funciona.

8. **A ordem é a ordem do JSON.** Não há grafo. A boa notícia é que a
   dependência já está declarada nos próprios pacotes: `requires` no `.dpk`
   (`IndyRAL` → `PascalRALDsgn` → `PascalRAL`) e `RequiredPkgs` no `.lpk`
   (`indyral` → `indylaz`, `PascalRAL`).

9. **Sem matriz de capacidade por versão de IDE.** Nada impede marcar FireDAC no
   XE2 ou NetHTTP no Delphi 7. As fontes existem: `compatibilidade.md` na wiki e
   os símbolos de `src/base/PascalRAL.inc` (o cliente netHTTP, por exemplo, está
   sob `DELPHI10_1UP`).

10. **Sufixo do Indy.** Ninguém calcula `IndyCore160`/`IndySystem160`/
    `IndyProtocols160`. Hoje isso está chumbado no `Base_Win32` de
    `pkg/Delphi/Engine/IndyRAL.dproj`, certo só para XE2 com Indy atualizado.

11. **Faltam ainda:** modo "somente library path"; instalar Delphi e Lazarus na
    mesma passada (a tela zera a lista ao trocar de IDE — `fmain.IDE` é 0 ou 1);
    desinstalação e rollback; log em arquivo; CLI/silencioso; perfil salvo
    (`GetAsJSON` devolve `nil`); detecção de IDE aberta; tratamento de
    `Disabled Packages`; elevação. Mais um vazamento: `TInstaller.Destroy`
    (`fontes/installparser.pas:1214`) não libera `FDepedancies`.

---

## 3. Decisões de arquitetura

| Decisão | Escolha | Por quê |
| --- | --- | --- |
| Compilar Delphi com `msbuild` ou `dcc32`? | **`dcc32`/`dcc64` direto** | `msbuild` quebra com `MSB6003` em máquina com muitos componentes (o `DelphiLibraryPath` vira dezenas de KB de linha de comando) e os `.dproj` carregam listas podres de `DCC_UsePackage` — o `IndyCore160` é exatamente isso. Mesma conclusão a que o RALOrquestrador chegou. |
| E os `.res` que não existem? | **Gerar** um `.rc` mínimo por pacote e chamar `brcc32` antes de compilar | Não depende de mudar o repositório principal. Vale propor lá, em paralelo, que os `.res` passem a ser versionados. |
| Lista e ordem dos pacotes: manifesto ou descoberta? | **Descoberta** | Varrer `pkg/**`, fazer o parse de `requires`/`RequiredPkgs`, montar o grafo e ordenar topologicamente. O manifesto fica só com o que não é derivável: nome amigável, grupo, IDE mínima/máxima, dependência externa e library paths. É isto que faz o instalador reconhecer pacote novo sem release nova. |
| Como se ensina uma dependência nova ao instalador? | **Receita em JSON, vocabulário de ações fechado** | Cada dependência se instala de um jeito (mORMot2 é library path no Delphi e `.lpk` no Lazarus; Zeos é pacote; brotli é DLL; UniGUI é pago e só se detecta). Descrever isso em dado deixa o instalador aprender dependência nova sem release nova — e o vocabulário ser fechado, sem "rode este comando", impede que uma receita baixada da rede execute qualquer coisa na máquina. Detalhe na F7. |
| Como saber se `IndyCore` leva sufixo? | **Perguntar ao disco** | Procurar os `.dcp` em `<BDSCOMMONDIR>\Dcp` e `<BDS>\lib\<plat>\release`: existindo `IndyCore<N>.dcp`, usa o sufixado (Indy atualizado pelo usuário); só `IndyCore.dcp`, usa o nativo; nenhum dos dois, erro claro ("atualize o Indy ou desmarque o motor"), nunca um `-LU` chutado. |

Regra geral, herdada do orquestrador: **capacidade que não dá para confirmar sai
como pulada, com o motivo — nunca como sucesso silencioso.**

---

## 4. Arquitetura alvo

Núcleo sem UI, com GUI e CLI por cima — a regra mora na unit, a casca só
pergunta e mostra (mesmo desenho do conversor do `ral_restdw` e do orquestrador).

```
fontes/nucleo/
  RALInst.Tipos.pas        enums e records (tipo de IDE, plataforma, ação, resultado)
  RALInst.Log.pas          log em memo + arquivo: comando exato, saída crua, versões
  RALInst.IDE.pas          TIDEInstance (raiz, versão, plataformas, config, capacidades)
  RALInst.IDE.Delphi.pas   [MSWINDOWS] descoberta por registro + disco; tabela BDS -> produto -> sufixo
  RALInst.IDE.Lazarus.pas  descoberta por pastas; PCP por instalação; layout fpcupdeluxe
  RALInst.Catalogo.pas     parse de .dpk/.dproj/.lpk, grafo, ordenação topológica
  RALInst.Manifesto.pas    o que não é derivável (grupos, min/max IDE, deps externas, paths)
  RALInst.Fontes.pas       download de repositório, submódulos, descompactação
  RALInst.Versoes.pas      releases e tags do RAL; qual é a estável mais recente
  RALInst.Receita.pas      lê e executa a receita de instalação de uma dependência
  RALInst.AutoUpdate.pas   release do próprio instalador: comparar, baixar, trocar
  RALInst.Build.Delphi.pas [MSWINDOWS] dcc32/dcc64 + brcc32 + -LU calculado + conferência do .bpl
  RALInst.Build.Lazarus.pas lazbuild com --pcp/--lazarusdir/--cpu/--os, um --build-ide
  RALInst.Registro.Delphi.pas [MSWINDOWS] Known Packages, Disabled Packages, Search/Browsing Path, env vars
  RALInst.Plano.pas        plano de execução legível (dry-run) antes de tocar em nada
  RALInst.Recibo.pas       o que foi instalado em cada IDE -> desinstalar e atualizar
```

As units marcadas `[MSWINDOWS]` são as únicas que conhecem o Delphi, e saem do
binário nos outros sistemas: nada do núcleo comum, da UI ou da CLI depende delas.
Quem decide o que existe é `RALInst.IDE.pas` — a lista de IDEs suportadas chega
vazia de Delphi fora do Windows, e o resto do programa não precisa saber por quê.

---

## 5. Fases

Caminho crítico: **F3, F4 e F7** — compilar no Delphi, registrar no Delphi e
resolver as dependências. A F5 é ajuste sobre o que já roda; F8 e F12 dependem só
de rede e podem andar em paralelo, mas a F12 precisa da F11 pronta.

### F0 — Saneamento
Consertar o `BuscarIDE` não-Windows, esconder o Delphi fora do Windows na tela de
IDE — hoje a condição é `{$IFDEF LINUX}`, tem de ser `{$IFNDEF MSWINDOWS}`, senão
o macOS oferece uma IDE que não existe ali —, corrigir o
laço de log e o vazamento do `FDepedancies`, passar a ler `ExitStatus` e a saída
do `TProcess`, remover `githubral.pas`, `src/` e `assets_old/`, commitar o que
está solto na árvore.
**Pronto quando:** compila nos quatro alvos (win32, win64, linux64, macOS) e uma
falha de `lazbuild` aparece no log com a linha de comando e a saída do compilador.

**Estado (2026-09-17):** feito, falta commitar.
- `TIDEObjectData.Executar` (`fontes/ideutils.pas`) roda o processo com pipe,
  loga a linha de comando e a saída enquanto ele roda e devolve o `ExitStatus`;
  `Install` deixou de ser abstrato e diz "não suportado" em vez de *Abstract
  Error*. O Lazarus agora faz `--add-package-link`, `--add-package` e **um**
  `--build-ide=` no fim, pula lista vazia e para na primeira falha.
- `BuscarIDE` fora do Windows varre só raízes conhecidas (`/usr/lib/lazarus`,
  `/usr/share/lazarus`, `/opt`, `/Applications`, `$HOME`) com profundidade
  limitada. Delphi escondido com `{$IFNDEF MSWINDOWS}`; `delphiutils` só entra
  na `uses` no Windows. `tar_gzip.pas` não compilava fora do Windows (`BaseUnix`
  ausente, `Headder`, `FpLink` no lugar de `FpSymlink`).
- Corrigidos o laço de log, o vazamento de `FDepedancies` e o `Personalities`
  do `delphiutils` que gravava em `vKey` em vez de `vStr`.
- Removidos `fontes/githubral.pas`, `fontes/ralinstallparser.pas` (sem uso) e
  `assets_old/` — que **era** versionado, ao contrário do que a §1 dizia.
  `src/` **não** foi apagado: não é cópia de `fontes/`, e sim telas de um desenho
  anterior (`dmcomponents`, `frconfigrecursos`, `frinstallrecursos`) que não
  existem em lugar nenhum do git — decisão do dono.
- `.lpi`: o modo `Windows32` gerava x86_64 (não tinha `TargetCPU`); criados
  `MacOS64` e `MacOSARM64` com `cocoa` e sem `dsymutil`.
- Compilado: win32 (Lazarus 4.8), win64 e linux64 (4.6), macOS x86_64 (2.2.6 da
  raiz, a única com as units de darwin). macOS aarch64 não foi testado: nenhuma
  instalação da máquina tem o `ppca64`. A leitura de saída do processo compilou,
  mas ainda não foi exercitada com uma falha real do `lazbuild` pela tela.

### F1 — Descoberta de IDE
`TIDEInstance` com raiz, versão, plataformas disponíveis, caminho de configuração
e capacidades.
- **Delphi:** registro **e** varredura de pastas — `bin\rsvars.bat` entrega `BDS`
  e `BDSCOMMONDIR`, `bin\bds.exe` entrega o VerInfo. Tabela BDS → produto →
  sufixo em **dado**, não em `if` encadeado (o salto do 23.0 para o 37.0 mostra
  por quê). Instalação fora do registro entra na lista com aviso e com as ações
  que ela suporta.
- **Lazarus:** raízes candidatas configuráveis (pasta apontada pelo usuário,
  `%LOCALAPPDATA%`, `/usr/lib`, `/Applications`, `$HOME`) em vez de disco
  inteiro, com a varredura completa como opção explícita; PCP por instalação,
  incluindo o layout do fpcupdeluxe (`<raiz>\lazarus` com `fpc` e
  `config_lazarus` ao lado).
**Pronto quando:** a lista traz todas as IDEs da máquina, registradas ou não,
cada uma com versão, plataformas e configuração corretas.

**Estado (2026-09-17):** feito, falta commitar e testar pela tela.
- Núcleo sem LCL em `fontes/nucleo/` (não em `src/nucleo/`: `src/` é a pasta
  antiga não versionada): `RALInst.IDE` (`TIDEInstance`, `TIDEList`, base de
  varredura `TBuscaIDE`), `RALInst.IDE.Delphi` (só Windows) e
  `RALInst.IDE.Lazarus`. As units antigas viraram casca: `ideutils` embrulha
  uma `TIDEInstance`, `delphiutils` e `lazarusutils` perderam a descoberta.
- **Delphi:** registro em HKCU e em HKLM nas duas visões (o instalador da
  Embarcadero é 32 bits e grava em `WOW6432Node`), mais as pastas-mãe e avós das
  IDEs registradas, `Program Files` e as pastas que o usuário aponta. Cada pasta
  se identifica sozinha: `bin\dcc32.exe` obrigatório; versão pelo fim do
  `BDSCOMMONDIR` do `rsvars.bat`, pelo nome da pasta ou pelo sufixo de
  `bin\dcc32<N>.dll`/`DCC<N>.dll`; Delphi 7 por `delphi32.exe`. Tabela de 22
  produtos (D7 ao 13 Florence) com BDS, `VERxxx`, sufixo e chave de registro.
  Plataforma só conta com `lib\<plat>` **e** o `dcc` correspondente em `bin\`.
- Avisos do Delphi: fora do registro; nunca aberta nesta conta (sem chave em
  HKCU — aí some a capacidade de instalar na IDE, porque escrever antes da
  primeira abertura faz a IDE pular a cópia dos próprios pacotes); duas pastas
  da mesma versão dividindo a mesma chave; sufixo em disco diferente da tabela.
- **Lazarus:** PCP por `lazarus.cfg` → layout fpcupdeluxe (`config_lazarus` ao
  lado) → padrão do sistema; versão por `components/lazutils/lazversion.pas` →
  `ide/version.inc` → VerInfo; FPC pelo `environmentoptions.xml` da PCP e
  plataformas pelas pastas `units/<cpu-os>`. Avisos: PCP compartilhada, PCP que
  pertence a outro Lazarus, compilador não achado, pasta sem escrita.
  O `lazbuild` agora recebe `--primary-config-path` (antecipado da F5).
- Tela: a busca rápida roda ao escolher a IDE; o `+` vale para Delphi e Lazarus
  e aceita a pasta que contém várias IDEs; a lupa (só Lazarus) varre os discos
  inteiros. Avisos, origem, PCP e plataformas ficam na dica de cada linha.
- Verificado com `tests/descoberta/descobrir_ides.lpr` (console, win64 e win32)
  nesta máquina: 13 Delphi — os 5 registrados e os 8 só em disco, inclusive
  Delphi 7 e a cópia duplicada do XE2 — e 15 Lazarus apontando `D:\IDE\lazarus`,
  cada um com a própria PCP, em menos de 0,1 s. O nome da pasta mente em alguns
  (`3.6p` é Lazarus 2.0.13, `4.6` é 4.7): vale o que está na árvore. Programa
  compila em win32, win64, linux64 e macOS x86_64.
- Falta: a pasta apontada pelo usuário não é lembrada entre execuções (entra
  com o perfil da F9), e nenhuma raiz padrão do Lazarus existe nesta máquina —
  o caminho `C:\lazarus`/`Program Files` só foi exercitado pelo código, não por
  uma instalação real. Linux e macOS compilam, mas a descoberta não rodou neles.

### F2 — Catálogo e grafo
Parse de `.dpk` (`requires`, `{$RUNONLY}`, `LIBSUFFIX`), `.dproj`
(`DCC_UsePackage`, `DCC_Description`) e `.lpk` (`RequiredPkgs`, `Type`),
montagem do grafo, ordenação topológica e classificação compile-only × install.
Saída: um **plano** legível antes de qualquer escrita.
**Pronto quando:** um pacote novo colocado em `pkg/**` aparece na árvore de
recursos, na posição certa da ordem, sem editar o manifesto.

**Estado (2026-09-17):** núcleo feito e testado; a árvore de recursos da tela
**ainda não** usa o catálogo — falta commitar e ligar a tela.
- `fontes/nucleo/RALInst.Catalogo.pas`, sem LCL: varre `pkg/Delphi/**/*.dpk` e
  `pkg/Lazarus/**/*.lpk` (pulando `__history`, `__recovery`, `backup`, `lib`),
  lê nome, descrição, `{$RUNONLY}`/`{$DESIGNONLY}`/`{$LIBSUFFIX}`, `requires` e
  `contains` do `.dpk` (depois de tirar os três tipos de comentário) e `Name`,
  `Type`, `Description`, `RequiredPkgs` com `MinVersion` e `Files` do `.lpk`
  (DOM do FPC, não regex). Separa o `requires` em **internos** (pacotes do
  catálogo) e **externos** (`rtl`, `designide`, `FireDAC`, `indylaz`,
  `mormot2`…), ordena com Kahn (desempate: raiz antes de subpasta, depois nome)
  e oferece `Fechamento` (pedidos + dependências, em ordem) e `Plano` (texto
  legível, antes de qualquer escrita).
- **Implícitos:** o `DCC_UsePackage` do `.dproj` entra sem o sufixo numérico
  (`IndyCore160` → `IndyCore`), descontado o que o grafo já traz. No RAL real
  isso devolve exatamente `IndyCore, IndyProtocols, IndySystem` para o
  `IndyRAL` — o dado que a F3 precisa para resolver o sufixo. Mas os `.dproj`
  são sujos: aparecem também `RESTDWCore`, `uniGUI26Core`, `fmxFireDAC`…
  Implícito é **pista**, não exigência; a F3 não pode tratá-los como `-LU`
  obrigatório.
- **Avisos do plano:** fonte de `contains`/`Files` que não existe em disco
  (submódulo não baixado — a F7 entra aqui), pacote vazio (`XSocketRAL.dpk` não
  contém unidade nenhuma e hoje seria "instalado"), ciclo (fica sem ordem e vira
  erro) e pacote ilegível (vira erro sem derrubar o resto).
- Verificado com `tests/catalogo/catalogo.lpr`: `--testes` monta uma árvore
  sintética (pacote novo em subpasta com nome que ordenaria antes, `__history`,
  ciclo, `.dpk` quebrado, `RunTimeOnly`, submódulo ausente, `.dproj` com sufixo)
  e confere 32 afirmações, contra o disco e contra uma origem em memória — todas passam. Sobre o RAL real: 16 pacotes Delphi e
  14 Lazarus em `PascalRAL-dev` e em `PascalRAL-1.2`; sobre o
  `tests/PascalRAL.zip`, brotli e ZSTD saem como submódulos a baixar. Compila para
  win64, linux64 (linkado) e darwin (units).
- Diferenças que o catálogo revelou e um manifesto teria escondido:
  `RALDBFireDACObjects` não depende de `RALDBPackage`; `ralwizardpack.lpk` não
  exige `PascalRAL`; `pascalral.lpk` não declara `Type` (vale
  runtime+design); nenhum pacote de motor declara a biblioteca do motor no
  `.dpk`, só no `.lpk`.
- **Revisto pelo fluxo da §0:** o catálogo lia o disco, mas as opções são
  escolhidas antes do download. Agora ele lê uma `TOrigemArquivos` (listar,
  existe, ler, localizar; caminhos relativos com `/`), que o catálogo passa a
  possuir. `TOrigemLocal` é a árvore em disco; a origem do GitHub é da F8. O
  autoteste roda as mesmas conferências contra o disco e contra uma origem só em
  memória, que prova que o catálogo não toca o disco.
- **Submódulos pelo `.gitmodules`:** unidade que mora num submódulo não é mais
  "fonte ausente" — vira `Submodulos` do pacote (e `SubmodulosAusentes`, quando
  a origem não o tem). O plano diz quais submódulos baixar junto com o RAL e de
  onde. No `dev` real: `RALZStdCompress` → `src/others/ZSTD`,
  `ralbrotlicompress` → `pascal_brotli`, `raldbbson` → `kxBSON`.
- **Achado:** `RALBSONStorage.dpk` (Delphi) não lista a unidade do kxBSON no
  `contains`, ao contrário do `raldbbson.lpk`; o catálogo não tem como saber que
  o pacote Delphi precisa do submódulo. Ou o `.dpk` passa a listá-la, ou isso
  vira dado (F6).
- **Por que a tela ficou de fora:** a árvore de recursos (`ufrm_recursos`) e o
  motor Lazarus (`lazarusutils.Install`) leem a seleção do `TInstaller` do
  manifesto antigo. Trocar só a árvore deixaria dois modelos de seleção
  diferentes na mesma rodada. A troca entra junto com o motor que consome o
  plano (F3/F5) e com a origem remota do catálogo (F8).

### F3 — Motor de build Delphi *(só Windows)*
Tudo por linha de comando, a partir do executável FPC: `TProcess` chamando as
ferramentas que vêm com a IDE. `dcc32`/`dcc64` com `-U`/`-I`/`-LE`/`-LN`/`-NS`,
`.res` gerado via `brcc32`,
`-LU` montado a partir do `requires` mais as dependências externas resolvidas
(Indy sufixado ou não, FireDAC, mORMot2, Zeos), saída em `<BDSCOMMONDIR>\Bpl` e
`<BDSCOMMONDIR>\Dcp`. Conferência de sanidade pelo tamanho do `.bpl`: `IndyRAL`
em torno de 45 KB, `RALDBFireDACLink` em torno de 100 KB — 1,5 MB e 3 MB
significam terceiros linkados estaticamente, e a IDE vai recusar o pacote.
**Pronto quando:** compila a partir de um zip recém-baixado, em pelo menos duas
versões de Delphi diferentes, com os tamanhos dentro do esperado.

**Estado (2026-09-17):** motor pronto e exercitado contra o RAL real; falta ligar
na tela (depende da F4) e commitar.
- `fontes/nucleo/RALInst.Processo.pas`: executa e lê a saída enquanto o processo
  roda, sem LCL — serve GUI, CLI e testes. `fontes/nucleo/RALInst.Build.Delphi.pas`:
  `dcc32`/`dcc64` + `brcc32`, `--no-config`, `-B -Q`, sem informação de depuração,
  `-NS` do padrão mais o `DCC_Namespace` do `.dproj`, `-U`/`-I`/`-R` com o `lib\<plat>\release`
  da IDE, o `Dcp` da IDE, as pastas das unidades do pacote e as dos submódulos,
  `-O` para o `.obj` do brotli, `-LE`/`-LN` para `<BDSCOMMONDIR>\Bpl` e `\Dcp`.
- **`-LU`:** internas sempre (são compiladas na mesma rodada, antes); externas
  declaradas e implícitas só quando o `.dcp` existe em disco, com o sufixo da
  IDE resolvido pelo nome do arquivo. As implícitas passam por lista fechada
  (Indy, Zeos) mais o prefixo `FireDAC`, porque o `DCC_UsePackage` dos `.dproj`
  carrega lixo de outros projetos.
- **Falha não derruba a rodada inteira**, só quem depende do pacote que falhou.
  `F2613`/`F2063`/`E1026`/`E2202` viram *"dependência externa ausente: unidade X"*,
  e submódulo ausente é recusado **antes** de chamar o compilador, pelo que a F2
  já sabe.
- Verificado em `PascalRAL-dev` com Delphi 12 (BDS 23.0), saída em pasta
  temporária: **14 dos 16 pacotes compilam**, apontando mORMot2 e Zeos por
  `--caminho=`. Faltam só `SaguiRAL` (libsagui não está na máquina) e `UniGUIRAL`
  (comercial) — as duas dizem qual unidade faltou.
- Os tamanhos confirmam o que o plano previa: `IndyRAL` **47 KB** e
  `RALDBFireDACLink` **105 KB** com o `-LU` certo. Antes de o FireDAC inteiro
  entrar no `-LU`, o mesmo pacote saía com **1131 KB** — era a biblioteca
  linkada estaticamente, que a IDE recusaria.
- O aviso de tamanho só dispara quando o terceiro *deveria* ter vindo como
  pacote. `SynopseRAL` sai com 4,8 MB porque o mORMot2 é library path, sem
  pacote: ali o `.bpl` grande é o certo, e avisar seria mentira.
- Win64 compila (`IndyRAL` 84 KB). Sobre o `tests/PascalRAL.zip` (sem `.res` e
  sem submódulos), os `.res` são gerados por `brcc32` e o que depende de
  submódulo é recusado com o nome do submódulo.
- Ferramenta de verificação: `tests/build/compilar_delphi.lpr` (`--listar`,
  `--bds=`, `--plataforma=`, `--bpl=`, `--dcp=`, `--caminho=`, `--simular`).
- **Não escreve em `<BDSCOMMONDIR>\Bpl` por padrão nos testes** — todas as
  rodadas acima usaram pasta temporária, para não mexer no Delphi da máquina.
- Em aberto na F3: `PascalRALDsgn` compila também para Win64 (é
  runtime+design, sem `{$DESIGNONLY}`); instalar na IDE segue só Win32 (F4).

### F4 — Registro e paths do Delphi *(só Windows)*
`TRegistry` do FPC, sem passar por ferramenta nenhuma da IDE:
`Known Packages`, limpeza de `Disabled Packages`,
`Library\<plataforma>\Search Path` e `Browsing Path`, `Environment Variables`
(`$(PascalRAL)`), detecção de `bds.exe` em execução. O **modo "somente library
path"** é esta fase sem a F3. Todo caminho escrito aponta para a pasta que o
usuário escolheu (§0), nunca para temporário.
**Pronto quando:** abrir a IDE mostra os componentes na paleta; e, no modo
apenas-paths, um projeto compila com `uses RALServer` sem nada instalado.

**Estado (2026-09-18):** motor pronto e exercitado sobre uma **cópia** do
registro do Delphi 12; ligado na tela; falta a verificação na IDE de verdade.
- `fontes/nucleo/RALInst.Registro.Delphi.pas`: `Known Packages`, limpeza de
  `Disabled Packages`, `Library\<Plataforma>\Search Path` (só `Library` antes
  do XE2), `Environment Variables`, detecção de `bds.exe`/`delphi32.exe` **daquela
  pasta** em execução (testada com um processo falso: acusa a pasta certa e não
  a outra). Toda escrita guarda o valor de antes.
- `fontes/nucleo/RALInst.Instalar.Delphi.pas`: a rodada inteira — confere
  (chave existe, IDE fechada, pacotes conhecidos) antes de tocar em nada,
  compila (F3) por plataforma, e só então escreve, e só o que compilou. Saída
  dos `.bpl`/`.dcp` vem do `Package DPL/DCP Output` da própria IDE.
- **Library path aponta para os fontes, como a wiki ensina**: variável
  `$(PascalRAL)` = `<pasta>\src` e `$(PascalRAL)\base`, `\utils`... Trocar a
  pasta do RAL depois é mudar a variável. A pasta de cada submódulo que mora ao
  lado de uma unidade escolhida entra também (kxBSON, ZSTD, brotli). Browsing
  Path não é tocado: os fontes já estão no Search Path.
- Sem duplicar: o que já está na lista, escrito com variável ou por extenso,
  não entra de novo. Na máquina de desenvolvimento só entraram as três pastas
  de submódulo; a segunda rodada seguida faz **1** alteração (a limpeza do
  `Disabled Packages` plantado para o teste).
- O mesmo `.bpl` registrado de outra pasta sai de `Known Packages` (a IDE
  carregaria os dois). Outra cópia do RAL no library path vira aviso, com a
  unidade que denunciou.
- **Recibo** em JSON (`dados/recibos (ao lado do executável)\delphi-<bds>-<data>.json`): IDE,
  fontes, resultado por pacote e plataforma, e cada valor do registro com o
  antes e o depois. `DesfazerRecibo` volta o registro ao que era — conferido:
  instalar e desfazer na cópia dá **0** diferenças contra o registro original.
  Os `.bpl` gravados não voltam; isso fica para a F10.
- Ferramenta: `tests/instalar/instalar_delphi.lpr` (`--chave-teste` trabalha
  numa cópia em `HKCU\Software\RALInstaller-Teste`, `--reusar-chave`,
  `--somente-paths`, `--win64`, `--plano`, `--simular`, `--desfazer=<recibo>`).
- Falta: abrir o Delphi depois de uma instalação real e ver a paleta — é a
  verificação que o dono do projeto vai fazer.

### F5 — Motor Lazarus correto
`--primary-config-path` por instalação, `--lazarusdir`, `--cpu`/`--os`/`--ws`,
ordem vinda do grafo, **um** `--build-ide` no fim, erro lido do processo.
**Pronto quando:** duas instalações de Lazarus na mesma máquina recebem
conjuntos diferentes de pacotes sem uma pisar na outra.

**Estado (2026-09-18):** motor pronto e exercitado sobre uma **cópia** da
configuração do Lazarus 4.7 (`D:\IDE\lazarus\4.6`), sem `--build-ide`.
- `fontes/nucleo/RALInst.Instalar.Lazarus.pas`: `--primary-config-path` e
  `--lazarusdir` em toda chamada; `--add-package-link` com todos os `.lpk` da
  rodada, `--add-package` só com os de design, um `--build-ide=` no fim.
  Pacote com submódulo ou fonte ausente fica de fora, e quem depende dele também.
- Pacote externo que a IDE não conhece (nem em `packager/globallinks`, nem no
  `packagefiles.xml` da configuração) vira aviso no plano: nesse Lazarus,
  `indylaz` e `zcomponent`.
- **O teste real achou um erro da F2:** `.lpk` sem `<Type>` era tratado como
  runtime+design, mas o padrão do Lazarus é RunTime (ele só grava o que difere
  do padrão). O `pascalral.lpk` é assim, e o `lazbuild --add-package` o
  recusava. Corrigido no catálogo e no teste dele.
- Ferramenta: `tests/instalar/instalar_lazarus.lpr` (`--config-teste`,
  `--sem-build`, `--plano`, `--simular`).
- Falta: `--cpu`/`--os`/`--ws`, e o "pronto quando" (duas instalações com
  conjuntos diferentes) verificado de verdade com `--build-ide`.

### F6 — Manifesto real e matriz de capacidade
Manifesto v3 enxuto, publicado no repositório do RAL e baixado com cache local e
cópia embutida como reserva; matriz IDE × recurso a partir de
`compatibilidade.md` e de `PascalRAL.inc`. O manifesto tem de vir **da mesma
versão do RAL** que o usuário escolheu (é ela que descreve aqueles pacotes), com
a descoberta da F2 como rede de segurança quando os dois discordarem.
**Pronto quando:** recurso incompatível com a IDE escolhida aparece desmarcável
e explicado, em vez de falhar na compilação.

**Estado (2026-09-23):** feito; a matriz conferida contra as 13 instalações
Delphi e as 14 Lazarus desta máquina, só lendo; ligado na tela.
- **Mudança de desenho: a matriz sai do disco, não de uma tabela.** Pelo mesmo
  motivo da F2 — pacote novo não pode depender de alguém lembrar de escrever a
  regra. `RALInst.Compatibilidade`:
  - **Pacote que a IDE não tem:** o que o `requires` exige, e o Indy/FireDAC
    que o `.dproj` usa, tem de existir como `.dcp` em `lib\win32\release` ou
    `<BDSCOMMONDIR>\Dcp`. O XE2 e o 2010 não têm `FireDAC.dcp`.
  - **Unidade da RTL que a IDE não tem:** os `uses` das unidades do pacote
    (namespaces `System.`, `Vcl.`, `FireDAC.`...) têm de existir como `.dcu`
    em `lib\win32\release`. Os `{$IFDEF}` são avaliados com os símbolos daquela
    IDE (`DELPHIXE4UP` do `PascalRAL.inc`, `VER230`, `MSWINDOWS`, `UNICODE`);
    símbolo desconhecido e `{$IF expressão}` deixam o trecho de fora — na
    dúvida, não acusa. Assim o `NetHttpRAL` sai do XE8 para baixo
    (`System.Net.HttpClient`), e o `RALDBFireDACLink` sai do XE5, que entra no
    `{$IFDEF DELPHIXE4UP}` do `RALDBFireDAC.pas` e não tem
    `FireDAC.Stan.StorageBin`/`StorageJSON`.
  - **Dependência sem versão para aquele compilador:** vem da receita (abaixo).
    Se a IDE já tem a dependência, vale a que está lá (§8), seja qual for.
- **Manifesto só para o que não dá para deduzir** (`manifesto/ral.json`,
  embutido como `RCDATA MANIFESTO_RAL`; um `ralinstaller.json` na raiz da versão
  do RAL substitui — responde "onde mora o manifesto" da §8: na própria versão,
  com o embutido de reserva). Duas regras de pacote, da wiki (`SynopseRAL` e
  `SaguiRAL` a partir do 2009), e a versão de dependência que o RAL exige: o
  mORMot2 do `master` (saiu da receita, que voltou a `estavel`). Formato
  fechado como o das receitas: campo desconhecido recusa o manifesto inteiro, e
  um recusado não apaga o anterior.
- **Versão da dependência por compilador:** `fonte.versoes` na receita, regras
  com faixa (`delphi-min/max` pelo nome do produto — XE8, 10.1, 12 —,
  `lazarus-min/max`, `fpc-min/max`, `sistemas`) e `versao` ou `incompativel`;
  a primeira que vale decide. Zeos: `8.0-patches` no FPC 3.3; **nenhuma** do
  3.2.3 em diante (conferido: 3.2.3 e 3.2.4 falham nas duas; 3.3.1 compila o
  8.0-patches); a estável no resto. FPC de versão desconhecida não casa regra
  nenhuma — fica a padrão.
- **Versão do FPC:** `fpc -iV` quando o caminho não diz (o fpcupdeluxe não diz);
  antes, os Lazarus do fpcupdeluxe ficavam sem versão de compilador.
- **A mesma dependência em duas versões:** as pastas já eram
  `dependencias/<nome>/<versão>/`; `PastasDependencias` passou a ser
  `nome@versão=pasta` (`ChaveDependencia`), e cada IDE pede a sua
  (`VersaoDependencia` nos dois motores). `TBaixaDependencia.VersaoPedida`.
- **Tabela de produtos do Delphi** foi de `RALInst.IDE.Delphi` para
  `RALInst.IDE` (é dado, compila em qualquer sistema) com `ProdutoPorNome`.
- **Tela:** a árvore diz, por pacote, em quais IDEs marcadas ele fica de fora e
  por quê; fora de todas, fica indisponível e não marca. O plano de cada IDE
  lista "fica de fora: X — motivo", e só baixa a dependência na versão que
  alguma IDE marcada de fato pede. Leitura do zip da versão: ~230 ms por versão
  de IDE na primeira vez, depois em cache.
- **Rodadas reais:** XE2 (cópia do registro) — os três pacotes de fora
  anunciados no plano; Delphi 12 — 6/6 Zeos + 6/6 RAL com as dependências por
  versão (`mORMot2@master`, `Zeos@estavel`); Lazarus 4.7 (FPC 3.2.3) —
  `raldbzeoslink` fora, com o motivo, sem baixar o Zeos; Lazarus 4.99 (FPC
  3.3.1) — Zeos `8.0-patches`.
- **Achado no RAL, não no instalador:** o `dev` e o `1.2` não compilam mais no
  XE2 — `RALTools.pas:531` chama `AtomicIncrement`, que só existe do XE3 em
  diante (o `master` não tem isso). O instalador mostra o erro com a linha. Se
  for decisão do projeto subir o mínimo para XE3, é regra para o
  `ralinstaller.json` daquelas versões, não para o manifesto embutido.
- Ferramenta: `tests/compatibilidade/compatibilidade.lpr` (`--testes`: 43
  testes sem IDE; `<raiz ou .zip> [--lazarus=pasta]`: a matriz da máquina).
  `instalar_delphi` e `instalar_lazarus` ganharam `--manifesto=`.
- Falta: a checagem de unidade do lado Lazarus (hoje só faixa e dependência —
  pacote externo ausente continua aviso no plano).

**Estado (2026-09-23, segunda rodada):** Zeos, AnyDAC e plataformas.
- **Zeos: matriz de verdade** (zcore…zcomponentdesign pelo `lazbuild -B`, em
  cópias dos fontes e da configuração):

  | Zeos | FPC 3.2.2 | 3.2.3 | 3.2.4 | 3.3.1 |
  | --- | --- | --- | --- | --- |
  | 8.0.0-stable (OPM = tag do espelho) | ok | falha | falha | ok |
  | 8.0-patches (SVN do SF e espelho) | falha | falha | falha | ok |
  | trunk (espelho, 2026-08) | falha | falha | falha | ok |
  | `frones/ZeosLib` master (trunk 2025-07) | ok | ok | ok | ok |

  O defeito é **do fonte do Zeos, não do OPM**. A estável falha em
  `ZAbstractRODataset.pas(5929)` ("Expected another 1 array elements") nos
  *fixes* 3.2.3/3.2.4. O 8.0-patches e o trunk atuais: `ZeosLazarus.inc` define
  `HAVE_TFORMATSETTINGS_CREATE` no bloco `FPC_FULLVERSION>=30200`, mas
  `TFormatSettings.Create` só existe no FPC 3.3 (`ZCbor.pas(854)`). **Mover
  essa linha para o bloco `>= 30300` resolve**: conferido, o 8.0-patches passa a
  compilar nos quatro FPC. É para reportar no SourceForge.
- **Receita do Zeos:** FPC 3.3 → `8.0-patches`; FPC 3.2.3/3.2.x →
  `frones/ZeosLib:master` (regra com `github` próprio: a versão vira
  `dono/repo:ref`, a pasta `dependencias/Zeos/frones-master`); o resto →
  estável. Ponta a ponta no Lazarus 4.7 (FPC 3.2.3, configuração numa cópia):
  baixou o master do frones (commit `66c3ce2`), registrou, e o `raldbzeoslink`
  compilou contra ele.
- **Cópia já instalada que não compila (o alerta):** `verificacoes` no bloco da
  receita — arquivo da cópia, expressão, faixa e aviso. A raiz vem do link do
  `.lpk` em `packagefiles.xml`. Casou: o pacote que precisava dela fica de fora,
  com o aviso (o instalador não mexe na cópia do usuário, §8). Duas no Zeos: o
  define no lugar errado (com a correção de uma linha no aviso) e a 8.0.0
  "release" no FPC 3.2.3/3.2.x. Conferido contra as cópias desta máquina: o SVN
  acusa no 3.2.3 e não no 3.3.1; o do GitHub não acusa; o do OPM acusa no 3.2.3
  e não no 3.2.2 — igual à matriz. Link de `.lpk` que não existe mais deixou de
  contar como "já instalado".
- **AnyDAC (XE2 a XE4):** receita `firedac.json` ("FireDAC/AnyDAC", comercial,
  só detecção): vale o `FireDAC.dcp` da IDE ou o `AnyDAC_Comp_D*.dcp`. Campo
  novo `pacotes-ligados`: os `.dcp` da dependência entram no `-LU`, senão o
  `dcc32` embute as `uAD*` no `.bpl` e a IDE o recusa ao lado do AnyDAC. No XE2
  daqui, `RALDBFireDACLink` passou a caber e compilou até o código do RAL:
  **o ramo AnyDAC do RAL não compila** — `TADErrorEvent` recebe
  `AInitiator: IADStanObject`, o RAL declara `TObject` (`RALDBFireDAC.pas`).
  Dependência comercial não instalada também passou a deixar o pacote de fora
  na tela (uniGUI, AnyDAC), não só na execução.
- **O RAL no XE2:** além do `AtomicIncrement` do `dev`, o **1.1** também não
  compila: `RALClient.pas(991)` atribui `CharRAL` (Char) a um `UTF8String`.
  Com um `AnsiChar(...)` ali (só na cópia de teste), PascalRAL, PascalRALDsgn e
  RALDBPackage compilam.
- **Plataformas:** o catálogo lê do `.dproj` as plataformas habilitadas; fora
  da lista, o pacote é pulado naquela plataforma, com o motivo, e quem depende
  dele também. No Delphi 12 com Win64: `XSocketRAL` e `KwikRAL` pulados em
  Win64 ("o .dproj não habilita win64"), `IndyRAL` compilou. O relatório passou
  a dizer "pulado" (não "FALHOU") para pulado.
- `CompararVersoes` aceita `x`: `"fpc-max": "3.2.x"` é "qualquer 3.2".
- Ferramentas: `compatibilidade --testes` cobre a receita real do Zeos e as
  cópias da máquina; `instalar_lazarus --config=<pasta>` usa uma configuração
  preparada para o teste.

### F7 — Dependências: baixar e instalar sozinho
Marcar `SynopseRAL` tem de bastar: o instalador baixa o mORMot2 na versão
suportada mais recente, instala do jeito que aquela dependência pede, e só então
compila o pacote do RAL que precisava dela. O mesmo vale para Indy atualizado,
Zeos, libsagui, brotli, ZSTD e kxBSON — e cada uma se instala de um jeito
diferente, o que é exatamente o motivo de isto ser **dado, não código**.

**A receita, uma por dependência, em JSON**, publicada junto do manifesto:

```json
{
  "nome": "mORMot2",
  "fonte":     { "tipo": "github", "repo": "synopse/mORMot2", "pasta": "mormot2" },
  "versoes":   { "min": "2.1", "preferida": "estavel", "max": "" },
  "extras":    [ { "link": "https://synopse.info/files/mormot2static.tgz",
                   "formato": "tar_gzip", "pasta": "mormot2/static" } ],
  "deteccao":  [ { "acao": "envvar-existe", "nome": "mormot2" },
                 { "acao": "unidade-existe", "nome": "mormot.core.base.pas" } ],
  "requisitos":{ "ide-min": "2009", "plataformas": ["win32","win64","linux64"],
                 "pago": false },
  "delphi":    [ { "acao": "envvar", "nome": "mormot2", "valor": "{raiz}/src" },
                 { "acao": "libpath", "paths": ["$(mormot2)", "$(mormot2)/core", "..."] } ],
  "lazarus":   [ { "acao": "lpk", "arquivo": "packages/lazarus/mormot2.lpk",
                   "modo": "instalar" } ]
}
```

O vocabulário de ações é **fechado e pequeno**: `baixar-repo`, `baixar-arquivo`,
`descompactar`, `libpath`, `browsingpath`, `envvar`, `dpk` (compilar e/ou
instalar, com o sufixo da IDE resolvido pela regra da §3), `lpk`
(`--add-package` ou `--add-package-link`), `copiar-arquivo` (as DLLs da
libsagui, do brotli e do ZSTD). **Não existe ação "rode este comando"**: a
receita vem da rede, e uma receita capaz de executar qualquer coisa transformaria
o instalador num vetor de ataque. Ação que a receita pedir e o instalador não
conhecer é recusada com o nome dela no log, nunca ignorada em silêncio.

Regras que valem para toda dependência:

- **Detectar antes de baixar.** Achando a dependência já instalada (variável de
  ambiente apontando para ela, unidade no library path, `.dcp` presente, `.lpk`
  já instalado), o padrão é **usar a que está lá** e dizer isso; baixar por cima
  é escolha explícita do usuário. Ninguém quer descobrir que o instalador
  substituiu o mORMot2 de produção dele. *Em aberto (§8):* o fluxo da §0 diz
  "baixar tudo"; esta regra é a exceção proposta, a confirmar.
- **Versão suportada, não a última.** A receita declara faixa (`min`, `max`,
  `preferida`); o instalador pega a tag estável mais nova **dentro da faixa**.
  Sem faixa, a estável mais recente, e o log diz qual foi.
- **Pago é só detecção.** UniGUI e afins não têm download: a receita marca
  `"pago": true`, o instalador procura, e se não achar desmarca o recurso
  explicando que a dependência é comercial e precisa ser instalada pelo usuário.
- **Dependência entra no grafo da F2**, antes do pacote que a usa; falhar em
  instalar uma dependência derruba só os recursos que dependiam dela, não a
  rodada inteira.
- **Submódulos do RAL (ZSTD, pascal_brotli, kxBSON) não precisam de receita.** O
  zipball não os traz, mas a árvore do GitHub diz o commit exato de cada um
  (`mode 160000`, `type commit`) e o `.gitmodules` diz o repositório: baixa-se o
  zipball daquele commit direto para o caminho do submódulo. É a versão que o
  RAL fixou, sem faixa nem escolha. Receita fica para o que é dependência de
  verdade (mORMot2, Zeos, Indy, libsagui).

**Pronto quando:** numa IDE limpa, marcar `SynopseRAL` + `RALZStdCompress` baixa
e instala mORMot2 e ZSTD e compila os dois pacotes do RAL, sem o usuário apontar
pasta nenhuma; e uma dependência nova é atendida **só** acrescentando um arquivo
de receita, sem tocar no Pascal.

**Estado (2026-09-23):** feito e exercitado de ponta a ponta no Delphi 12 (registro
numa cópia) e em três Lazarus (configuração numa cópia); ligado na tela.
- **Quem precisa de qual receita sai dos próprios pacotes.** O catálogo passou a
  ler o caminho de busca de cada pacote (`DCC_UnitSearchPath` do `.dproj`,
  `OtherUnitFiles` do `.lpk`): o `SynopseRAL.dproj` declara `$(mormot2)`, e é
  assim que o Delphi diz que precisa do mORMot2, que não tem pacote. A receita
  diz o que **fornece** (variáveis e pacotes); `ZComponent`, `indylaz`,
  `zcomponent` e `mormot2` casam pelo `requires`. Só o que não é declarado em
  lugar nenhum (uniGUI) usa a lista `pacotes-ral`. O mesmo caminho de busca
  resolveu o `SaguiRAL` da F3: o `libsagui.pas` mora em `src\others`, que o
  `.dproj` declara e o `.dpk` não lista.
- `receitas/*.json` (mORMot2, Zeos, Indy, uniGUI), embutidas no `.exe` como
  `RCDATA RECEITA_*`; uma pasta `receitas` ao lado do executável ou na pasta de
  dados acrescenta ou substitui, **sem recompilar**. Vocabulário fechado —
  `variavel`, `libpath`, `dpk` (só Delphi), `lpk` (só Lazarus): ação ou campo
  desconhecido recusa a receita inteira, com o nome (testado com `executar`,
  campo estranho e `lpk` no bloco do Delphi).
- `RALInst.Receitas`, `RALInst.Dependencias` (download para
  `<pasta>/dependencias/<nome>/<versão>/`, com a marca e a troca segura da F8,
  mais os extras de release), `RALInst.Tar` (extrator `.tgz` novo: o
  `tar_gzip` antigo lia o tamanho errado e não conhecia `pax`; o novo bate
  arquivo por arquivo com o `tar` do Windows nos 108 arquivos do
  `mormot2static.tgz`).
- **Detectar antes de baixar** (resolve a pergunta da §8): variável da IDE,
  unidade no library path ou `.dcp` no Delphi; pacote registrado no Lazarus.
  Achou, usa a que está lá e diz onde; só baixa o que alguma IDE marcada não
  tem. `--ignorar-existentes` nas ferramentas força o caminho do download.
- **No Delphi:** `variavel` + `libpath` no registro, os caminhos entram no `-U`
  da compilação do RAL, e `dpk` compila e registra os pacotes da dependência com
  o mesmo motor da F3 (catálogo com `PastaDelphi` por versão do BDS). O que
  depende do que faltou fica de fora, com o motivo — e quem depende dele também.
  Rodada real: Zeos 6/6 + RAL 7/7 (IndyRAL 48 KB, RALDBFireDACLink 105,
  RALDBZeosLink 100, SynopseRAL 4947 com o mORMot2 baixado); UniGUIRAL fora,
  "comercial".
- **No Lazarus:** os `.lpk` da dependência entram antes dos do RAL nas mesmas
  chamadas do `lazbuild` (continua um `--build-ide`). Com Indy e mORMot2
  baixados, `indyral` e `synopseral` compilam (`lazbuild` do pacote sobre a
  cópia da configuração).
- **O que a rodada real ensinou** (e ficou no código):
  - `{$LIBSUFFIX}` muda o nome do `.bpl` (`ZCore280.bpl` — o pacote do Zeos
    para o Delphi 12 declara `'280'`, não o sufixo da IDE); o motor procurava
    `ZCore.bpl`.
  - O `ZPlain` do Zeos usa `Xml.*` sem exigir `xmlrtl`: a IDE resolve sozinha,
    o `dcc32` puro embute (1763 KB) e o pacote seguinte cai em `E2199`. O `-LU`
    passou a oferecer sempre os pacotes-base do Delphi (`rtl`, `vcl`,
    `xmlrtl`, `dbrtl`...) — só entra o que é usado; o `ZPlain` caiu para 581 KB
    e os tamanhos do RAL não mudaram.
  - `F2063` é erro de compilação dentro da unidade, não "dependência ausente":
    a mensagem agora cita o primeiro erro.
  - Caminho longo: exemplos do mORMot2 e documentação do Zeos passam de 260
    caracteres numa pasta funda. Extração e remoção usam `\\?\`. O **FPC não**:
    compilar do Lazarus numa pasta muito funda falha com "unidade não
    encontrada" — a pasta de instalação precisa ser curta.
  - **Versão da dependência importa.** O RAL 1.1 usa
    `mormot.core.os.security`, que a 2.4-stable do mORMot2 não tem: a receita
    usa o `master` (com os estáticos do último release). O Zeos depende do
    FPC: 8.0.0-stable compila no Delphi 12 e no FPC 3.2.2 (o do Lazarus
    oficial); 8.0-patches exige FPC 3.3; no FPC 3.2.3 (*fixes*, do
    fpcupdeluxe) nenhum dos dois compila. A receita usa a estável.
- Ferramentas: `tests/dependencias/dependencias.lpr` (`--listar`,
  `--exigidas=`, `--baixar=`); `instalar_delphi` e `instalar_lazarus` ganharam
  `--receitas=`, `--deps=` e `--ignorar-existentes`.
- Falta: libsagui (a DLL em tempo de execução); `copiar-arquivo` do
  vocabulário ainda não existe. (A versão por compilador e por versão do RAL
  veio na F6.)
### F8 — Qual versão do RAL instalar
Listar os *releases* e as *tags* do repositório do RAL e deixar o usuário
escolher; o padrão é sempre a **estável mais recente** — o release mais novo com
`draft: false` e `prerelease: false`. Também aceitar um branch (`dev`, `master`)
para quem acompanha o desenvolvimento, e uma **pasta local já baixada**, que é o
caso de quem desenvolve o próprio RAL. A versão escolhida vai para o recibo da
F10, e é ela que decide qual manifesto (F6) será usado.

Escolhida a versão, o catálogo daquela referência vem **sem baixar o RAL**
(§0): `TOrigemGitHub`, filha da `TOrigemArquivos` da F2, lista com uma chamada a
`git/trees/<ref>?recursive=1` (verificado no `dev`: 126 KB, sem truncar, com os
três submódulos e o commit de cada um) e lê os arquivos pelo
`raw.githubusercontent.com/<dono>/<repo>/<ref>/<caminho>`, fora do limite da
API. Cache em disco por SHA da árvore: a mesma versão não é consultada duas
vezes. O download de verdade (zipball da referência + zipball de cada submódulo
no commit fixado) só acontece na execução, para a pasta escolhida.
**Pronto quando:** abrir o instalador e mandar instalar, sem mexer em nada,
instala a última estável; e escolher uma tag antiga instala aquela, com a tela
dizendo qual versão está sendo instalada em cada IDE.

**Estado (2026-09-22):** feito e exercitado de ponta a ponta contra o GitHub e
o Delphi 12 (registro numa cópia); ligado na tela; falta a verificação pela GUI.
- **Mudança de desenho:** o catálogo das telas vem do **zip da versão**, não da
  árvore + arquivos crus. Uma requisição ao `codeload.github.com` (fora do
  limite da API; 2,5 MB para a 1.1) contra ~47 GETs, e o mesmo zip, guardado
  no cache, é o que vai para a pasta escolhida: nada é baixado duas vezes. A
  API fica para listar versões e, na execução, para o commit dos submódulos
  (`git/trees/<ref>`). O comentário do zip traz o commit exato.
- `RALInst.HTTP`: WinINet no Windows (TLS e proxy do sistema, sem DLL de
  OpenSSL ao lado do `.exe`), `fphttpclient` nos outros. `RALInst.GitHub`:
  releases, tags e ramos (sem os que não são código: `documentation`,
  `external`, `installer`, `tests`), a recomendada é a estável de número mais
  alto (`1.1` hoje; `v1.0` e `1.1` convivem, por isso `CompararTags`).
  `RALInst.Zip`: `TOrigemZip` (catálogo lido de dentro do zip) e a extração
  sem a pasta de topo, recusando entrada com `..`. `RALInst.Fontes`: a pasta
  `<pasta>/PascalRAL/<versão>/`.
- **Cota:** consulta com menos de 10 min no cache nem vai à rede, e a árvore de
  uma tag fica guardada para sempre. O ETag vai junto, mas **sem token o 304
  conta na cota** (conferido: 42 → 41 com `If-None-Match`) — só economiza
  banda. Sem rede ou sem cota, a lista guardada serve e o aviso diz de quando
  ela é. `GITHUB_TOKEN` no ambiente sobe o limite para 5000/h.
- **Submódulos:** só os que os pacotes escolhidos usam (o `pascal_brotli` tem
  9,3 MB). O teste real achou que o `RALBSONStorage` não trazia o kxBSON — o
  `.dpk` não lista as unidades dele. Regra nova no catálogo: **pacote que divide
  uma unidade com um pacote da outra IDE herda os submódulos dele** (o
  `raldbbson.lpk` lista o kxBSON). Com isso o library path do Delphi passa a
  usar a lista de cada pacote, em vez de todo submódulo "ao lado" (que punha o
  brotli no path de quem só pediu BSON).
- **A pasta é tratada como permanente:** extração numa pasta ao lado e troca no
  fim (falha no meio não estraga a que funciona); arquivo de marca
  `.ralinstaller.json` (versão, commit, submódulos); pasta que existe e não tem
  a marca **nunca** é tocada (testado); mesma versão já na pasta baixa só o
  submódulo que faltar; troca de versão mantém os submódulos que a anterior
  tinha.
- Ponta a ponta: `instalar_delphi github:estavel --pasta=... --chave-teste`
  baixou a 1.1 com o kxBSON, compilou 5/5 no Delphi 12 e registrou na cópia. O
  plano avisa quando `$(PascalRAL)` vai mudar de pasta — ela é da IDE, e os
  projetos do usuário que a usam passam a ver a pasta nova.
- Tela: versão (a estável mais recente já escolhida; a última opção é a pasta
  local, para quem desenvolve o RAL), pasta de instalação com o destino e o
  aviso de permanência, recursos do catálogo do zip. A execução tem duas etapas:
  **baixar** (falhou, nenhuma IDE é tocada) e **instalar**.
- Ferramentas: `tests/github/versoes_ral.lpr` (`--listar`, `--catalogo=`,
  `--baixar= --pasta=`); `instalar_delphi` aceita `github:<versão>`.
- Saíram do projeto `installparser`, `githubutils`, `ralzipper` e `http_client`
  (o manifesto de teste e o download antigo); `tar_gzip` fica para a F7.
- Em aberto: escolher a versão numa tela própria, antes das IDEs (§F9); o
  cache de zips não é limpo nunca.

### F9 — UI multi-IDE
Uma lista só, com Delphi e Lazarus juntos, seleção por IDE e por recurso, tela de
plano antes de executar, progresso real e log em arquivo por rodada.

Ordem do wizard que o fluxo da §0 pede: idioma → versão do RAL (F8) → IDEs
(F1) → recursos (catálogo remoto, F2/F8) → **pasta de destino**, com o aviso de
que ela é permanente → plano (o que será baixado, para onde, e o que será
instalado em cada IDE) → execução em duas etapas visíveis: **baixar** tudo,
depois **instalar**. Hoje a pasta está na tela de recursos (`lbedDownloadPath`)
e a execução baixa e instala sem separar as etapas.
**Pronto quando:** uma passada instala em várias IDEs de tipos diferentes e o
relatório final diz, por IDE, o que entrou, o que ficou de fora e por quê.

**Estado (2026-09-18), antecipado para dar o que verificar:** a tela de
recursos lê o **catálogo** (F2) de uma pasta local com os fontes, em vez do
manifesto de teste: pacotes agrupados como em `pkg/<IDE>` (principais, motores,
banco, compressão), marcar um pacote marca o que ele exige ("necessário"),
indisponível diz o porquê (submódulo ausente). Opções do Delphi: somente
library path e Win64. A tela de instalação mostra o **plano** de cada IDE
marcada antes de executar, pede confirmação, e grava o log da rodada em
`dados/logs` (ao lado do executável). IDE Delphi sem chave em HKCU não pode ser marcada.
Continua uma IDE de um tipo por rodada, e a origem é pasta local — baixar a
versão escolhida é a F8.

**Estado (2026-09-23):** feito o "pronto quando"; conferido pela tela de
verdade (Delphi 12 + XE2 + Lazarus 4.99, 4.7 e 3.2 numa passada, até o plano,
sem clicar em Instalar).
- **Tela de IDE:** terceira opção "Delphi e Lazarus juntos" (`IDE = 2`, os dois
  destaques acesos); fora do Windows ela some com o Delphi.
- **Lista de IDEs:** as duas buscas juntas; as pastas acrescentadas à mão são
  lembradas em `<dados>\pastas-ide.txt` e entram na busca rápida seguinte.
  Corrigido no caminho: uma `TBuscaDelphi` nova (acrescentar pasta, varredura
  completa) não lia as chaves de HKCU e marcava toda IDE como "nunca aberta",
  sem poder marcar — `Finalizar` agora chama `LerChavesHKCU`.
- **Árvore de recursos unificada:** um nó por nome de pacote sem caixa
  (`IndyRAL` = `indyral.lpk`), "(só Delphi)"/"(só Lazarus)" quando existe de um
  lado só, "[fica de fora em Delphi XE2: …]" quando o manifesto/compatibilidade
  (F6) tira de uma parte das IDEs e "[indisponível: …]" quando tira de todas.
  Cada IDE recebe só os pacotes do tipo dela (`TEscolhaInstalacao.PacotesDoTipo`).
- **Plano:** downloads com a versão por IDE (`Zeos 8.0-patches` para o FPC 3.3,
  `frones/ZeosLib:master` para o 3.2.3+, nada para quem já tem), depois o plano
  de cada IDE com o que fica de fora e por quê.
- **Execução em duas etapas:** fontes → dependências (falha deixa de fora só
  quem precisava) → cada IDE; no fim, "==== Resumo" com uma linha por IDE (o que
  entrou, o que ficou de fora, avisos).
- **Versão** na barra de título e no cabeçalho (o "Installer Version 1.0" vinha
  dos `.po`; `AjustarVersao`). Aviso de versão nova (F12) ao abrir.
- Falta: versão do RAL e pasta de destino em páginas próprias (hoje a versão e
  a pasta estão na tela de recursos); barra de progresso real (hoje é o log).

### F10 — Desinstalar e reinstalar
Recibo em JSON por IDE (o que foi instalado, onde, qual versão do RAL e de cada
dependência, quais paths) → desinstalação e upgrade determinísticos, com rollback
quando um pacote falha no meio. O recibo distingue o que o instalador **instalou**
do que ele apenas **encontrou**: desinstalar não pode levar junto o mORMot2 que
já era do usuário.
**Pronto quando:** desinstalar devolve a IDE ao estado anterior, registro e
library path incluídos.

**Estado (2026-09-23):** feito e conferido nos dois lados, sobre cópias.
- **Recibo por rodada**, nos dois motores, em `<dados>\recibos`: IDE, versão do
  RAL (a marca da pasta), pacotes, e **dependências com a origem** —
  `instalada` (de onde, que versão) ou `encontrada` (onde estava). Desinstalar
  nunca toca a encontrada.
  - Delphi: as escritas no registro com o valor de antes (já existia) e,
    novo, os `.bpl`/`.dcp` gravados, com tamanho e data.
  - Lazarus (novo): as duas listas que o `lazbuild` muda — links de `.lpk`
    (`packagefiles.xml`) e pacotes da IDE (`StaticAutoInstallPackages` em
    `miscellaneousoptions.xml`) —, antes e depois.
- **Desfazer é aplicar o inverso da mudança sobre o estado atual**
  (`RALInst.Config.Lazarus`): o que a rodada acrescentou sai, o que ela trocou
  volta, e o que o usuário mudou depois fica. `.bpl` só é apagado se ainda tem
  o tamanho e a data do recibo. Recibos de uma IDE se desfazem do mais novo ao
  mais velho (desfazer um velho antes poria de volta valores que o novo já
  tinha trocado); desfeito vira `*.desfeito.json`. No Lazarus, tirar pacote da
  IDE reconstrói a IDE uma vez no fim.
- **Rollback:** no Lazarus, `lazbuild` que falha em qualquer etapa (link,
  marcar, `--build-ide`) devolve a configuração ao que era — o executável da
  IDE não mudou, e sem isso ela abriria pedindo para reconstruir com pacotes
  que não compilam. No Delphi o registro já só recebia o que compilou (F4).
- **IDE aberta:** `ProgramaEmExecucao` (`RALInst.Processo`, Toolhelp no
  Windows, `/proc` no Linux) passou a valer para o Lazarus também, na
  instalação e na desinstalação.
- **Conferido:**
  - Lazarus 4.7, configuração numa cópia: instalou RAL 1.1 + Indy + Zeos
    (frones), desinstalou, e as duas listas ficaram **idênticas** às de antes
    (inclusive os links do Zeos que a instalação tinha trocado); o `lazbuild`
    lê a configuração regravada.
  - Delphi 12, registro numa cópia: instalou IndyRAL + RALDBZeosLink,
    desinstalou, e a cópia ficou **idêntica** à chave de verdade (os `.bpl` que
    já estavam registrados antes voltaram), e os 10 `.bpl`/`.dcp` gerados
    foram apagados.
- **Achado no caminho (F7):** dependência encontrada pelo `.dcp` não dizia onde
  estão os fontes, e o `RALDBZeos.pas` inclui `ZComponent.inc` do Zeos — o
  RALDBZeosLink não compilava contra o Zeos que o usuário já tem. Campo novo
  `busca` na receita: as pastas do library path da IDE que têm aqueles
  arquivos entram na compilação. Com isso compilou contra o Zeos desta
  máquina (`$(zeos)\component`).
- **Tela:** a última página diz o que o instalador já pôs nas IDEs marcadas, e
  o link "Desinstalar o RAL destas IDEs" desfaz (com confirmação e log em
  `<dados>\logs\desinstalacao-*.log`).
- Ferramentas: `tests/desinstalar/desinstalar.lpr` (`--listar`,
  `--desfazer=<recibo>`, `--ide=<raiz>`); `tests/recibos/recibos.lpr` (a
  semântica do desfazer e a ida e volta dos dois XML); `--recibos=` nos dois
  `instalar_*`.
- ~~Falta: "reinstalar" como ação própria~~ — feito na revisão 3 (2026-09-28):
  instalar de novo compara com o que a IDE tem, e "Reinstalar mesmo assim"
  (`--reinstalar` na CLI) refaz tudo.

### F11 — Entrega
CLI com os mesmos verbos da GUI (serve em sessão remota e em servidor de build),
versionamento próprio (hoje o `.lpi` só tem `MajorVersionNr=1`), build mode de
macOS e workflow de release — o repositório tem apenas `FUNDING.yml`, nenhum CI.
Os binários de Linux e macOS saem sem a metade Delphi, e isso é dito na página de
release e na própria tela, para ninguém procurar o que não está faltando.
**Pronto quando:** uma tag gera binários de Windows, Linux e macOS, todos do
mesmo fonte, e a versão do instalador é independente da versão do pacote.

**Estado (2026-09-23):** feito o que dá para conferir aqui; o workflow não foi
rodado (só roda no GitHub, com uma tag).
- **`RALInst.Rodada`** — a rodada inteira sem LCL: versão do RAL (GitHub ou
  pasta local) → catálogo do zip → IDEs, **Delphi e Lazarus juntas** → pacotes
  pelo nome sem caixa (`IndyRAL` vale para o `indyral.lpk`; nome de um lado só
  vale só para aquele) → plano → baixar (fontes, submódulos, dependências por
  IDE e versão) → instalar → desinstalar. Recibos e "IDE aberta" configuráveis
  (os testes apontam para cópias).
- **CLI `cli/ralcli`** (`cli/ralcli.lpi`, com as receitas e o manifesto
  embutidos como na tela): `ides`, `versoes`, `pacotes`, `plano`, `instalar`
  (pergunta antes, `--sim` não), `recibos`, `desinstalar`, `versao`,
  `atualizar`. `--ide=` aceita a raiz ou `#n` da lista. Opção desconhecida é
  erro (código 2). Conferido: plano misto Delphi 12 + Lazarus 3.2 + Lazarus 4.7
  com a dependência certa em cada um (Zeos do usuário no Delphi, o do OPM no
  3.2, o `frones` baixado no 4.7).
- **Rodada de ponta a ponta** (`tests/rodada`, configuração numa cópia): baixou
  o RAL 1.1, Indy e Zeos do GitHub, registrou, os três pacotes compilaram
  contra o baixado, e a desinstalação deixou a configuração **idêntica**.
- **Versão própria:** `RALInst.Versao` (`VersaoInstalador = '0.9.0'`) é a única
  fonte; a tela mostra na barra de título; o `.lpi` foi para 0.9.
- **Workflow** `.github/workflows/instalador.yml`, na tag
  `installer-v<versão>`: confere que a tag bate com `RALInst.Versao`, grava a
  versão no VersionInfo dos dois `.lpi`, compila Windows64, Linux64 (GTK2) e
  macOS x86_64 com o `gcarreno/setup-lazarus`, roda os testes sem IDE, e
  publica os binários + `SHA256SUMS` com o texto dizendo que Linux e macOS são
  só Lazarus. Fora do Windows, a tela de IDE também diz isso.
- Falta: rodar o workflow de verdade (e o Windows32 e o macOS ARM, que o
  `setup-lazarus` não garante); assinar o binário do macOS.

### F12 — Auto-atualização do instalador
Depende da F11: só faz sentido quando existem releases com binário publicado.

Na abertura, consultar o release mais recente do repositório do instalador e
comparar com a versão do próprio executável (o VerInfo que a F11 passa a
preencher de verdade). Sendo mais novo, oferecer: baixa, troca e reinicia
sozinho, retomando na tela em que estava. Quem acabou de baixar o binário novo
não vê nada disso — a comparação dá igual e o programa segue.

Como a troca é feita, que é onde isso costuma quebrar:

- **Baixar para arquivo temporário e só então promover.** Conferir tamanho e
  hash antes de trocar; download interrompido nunca vira o executável em uso.
- **Windows não deixa apagar um `.exe` em execução, mas deixa renomear.** Então:
  renomeia o atual para `.old`, grava o novo no lugar, reinicia, e a execução
  seguinte apaga o `.old`. Falhando a gravação do novo, desfaz o rename — nunca
  ficar sem instalador.
- **Linux e macOS:** substituir o arquivo e **repor o bit de execução**; no macOS
  o binário assinado perde a assinatura ao ser trocado assim, o que precisa ser
  testado antes de prometer auto-update nesse sistema.
- **Reiniciar preservando a escolha da rodada** (IDEs marcadas, recursos, versão
  do RAL, pastas) num perfil temporário, e voltar com um argumento tipo
  `--pos-atualizacao` para a tela dizer o que acabou de acontecer.
- **Nunca atualizar sozinho na CLI.** Em servidor de build, o binário trocar de
  versão no meio de uma rodada é defeito, não recurso: lá a atualização só
  acontece com `--atualizar` explícito.
- **Falha de rede não é "está atualizado".** Sem internet, ou com a API do GitHub
  devolvendo 403 por limite de requisições, a tela diz *não deu para verificar* —
  são coisas diferentes e não podem virar a mesma mensagem.

**Pronto quando:** um binário de versão anterior, aberto numa máquina com
internet, volta atualizado e no mesmo ponto do wizard; e o mesmo binário, sem
internet, abre normalmente dizendo que não conseguiu verificar.

**Estado (2026-09-23):** feito e testado sem release publicado (não há nenhum
ainda: a consulta real diz "atualizado").
- `RALInst.AutoAtualizacao`: releases do próprio repositório com tag
  `installer-v*` (os do RAL são `v1.0`, `1.1`...), sem rascunho nem
  pré-lançamento, o de versão mais alta; comparado com `VersaoInstalador`.
  **Falha de rede não é "atualizado"**: sem internet, sem cota, ou lista vinda
  de cache velho → `rvNaoVerificou`, e a tela diz na barra de título que não
  deu para verificar. Versão nova sem binário deste sistema também não vira
  "atualizado".
- Baixa para `<exe>.novo` ao lado do atual, confere **tamanho** e o **SHA-256**
  do `SHA256SUMS` do release (`RALInst.SHA256`, próprio: o `fpsha256` só existe
  do FPC 3.2.3 em diante), troca por rename (atual → `.old`, novo → nome; falhou
  a segunda parte, desfaz a primeira), repõe o bit de execução fora do Windows,
  reinicia com `--pos-atualizacao`; a abertura seguinte apaga o `.old`.
- Tela: consulta uma vez, depois que a janela aparece; oferece, com as notas do
  release. A consulta é no início do wizard, então "voltar no mesmo ponto" é
  voltar no começo.
- CLI: **nunca sozinha** — só `ralcli atualizar` (`--verificar` só diz).
- Testes (`tests/atualizacao`): vetores do FIPS 180-4 (inclusive 1 milhão de
  "a"); escolha do release numa lista montada (rascunho, pré-lançamento e tag
  do RAL ficam de fora); download de um servidor HTTP local de teste com hash
  certo, hash errado e tamanho errado; troca e troca que falha no meio.
- Falta: um release de verdade para o teste de ponta a ponta; conferir a troca
  no macOS (assinatura).

### F13 — Estrutura de pastas e pacotes da 2.0
Depende da reforma do RAL estar concluída: etapas P0 a P5 de
`PascalRAL-2.0/.agents/PLANO_REFORMA_2_0.md` (o branch `1.3-plugin`
vira `2.0`, e a pasta vira `PascalRAL-2.0`). Até lá nada aqui muda. É a
etapa P6 daquele plano, e a 2.0 só é lançada depois desta fase.

**O que a reforma muda e o instalador precisa saber.** O instalador continua
instalando a 1.x, então tudo abaixo vale **para as duas estruturas**:

- `src/base` + `src/utils` viram `src/core`, `common`, `compress`, `crypto`,
  `plugins`, `storage`, `modules`, `bindings`, `design`. `src/others` continua,
  agora **só com submódulos**.
- Na raiz de `pkg/<IDE>` só ficam `PascalRAL` e `PascalRALDsgn`. As subpastas
  passam a ser `Engine`, `Plugins`, `Storage`, `Database`, `Modules`,
  `Compression` e `Wizard` (o assistente sai da raiz).
- Pacotes renomeados pelo padrão `RAL<Categoria><Item>Package`/`Dsgn`
  (`RALDBFireDACLink` -> `RALDBFireDACPackage`, `RALBSONStorage` ->
  `RALStorageBSONPackage`, `RALZStdCompress` -> `RALCompressZStdPackage`,
  `RALWizard` -> `RALWizardDsgn`...; a tabela completa está no plano da
  reforma). `PascalRAL`, `PascalRALDsgn` e os `<Motor>RAL` não mudam.
- Pacotes novos, que herdam o que estava no núcleo: `RALStoragePackage`
  (BIN, JSON, CSV), `RALPluginAuthPackage` (Basic, JWT, Digest, OAuth2),
  `RALPluginTLSPackage` (SelfSigned), `RALModuleWebPackage`,
  `RALModuleSwaggerPackage`.
- Runtime e design separados: os `...Dsgn` são `{$DESIGNONLY}`, e motores,
  storages e compressão exigem `PascalRAL`, não `PascalRALDsgn`.

**O que fazer:**

1. **Categorias da árvore** (`RALInst.Tela.Recursos` `CategoriaDoPacote`):
   pela subpasta (`plugins`, `storage`, `modules`, `wizard`, além das que já
   existem). As heurísticas por nome (`bson`, `storage`, `swagger`) ficam só
   para a 1.x. Textos novos em `RALInst.Tela.Mensagens` e nos
   `src/languages/*.po`.
2. **Pelo menos um motor, ou não instala** (decisão do dono, 12/10/2026: o
   instalador não pode deixar o usuário cometer erros). O nome `<Motor>RAL`
   existe para lembrar que o RAL não funciona sem um motor. Para cada IDE
   marcada que vai **instalar** RAL, a seleção tem de ter pelo menos um pacote
   de `Engine/`:
   - **Tela:** o botão de instalar fica desabilitado enquanto faltar motor, e
     a tela diz em qual IDE falta. Não é um aviso que se fecha e segue em
     frente.
   - **`ralcli`:** recusa antes de qualquer download ou compilação, com código
     de saída de erro e a mensagem dizendo a IDE e os motores disponíveis
     para ela.
   - **IDE sem motor possível** (nenhum pacote de `Engine/` compatível com
     aquela IDE, pelo catálogo e pela `RALInst.Compatibilidade`): a IDE não
     pode ser marcada para instalar, e a tela diz o motivo.
   - **Não se aplica a desinstalar:** uma rodada sem nada marcado continua
     desinstalando.
   - **Vale também para a 1.x** (onde os motores ficam em `Engine/`, como na
     2.0): o erro é o mesmo nas duas versões.
   - Testes: seleção sem motor recusada na tela (estado do botão) e na CLI
     (código de saída), em Delphi e Lazarus; desinstalar sem nada marcado
     continua funcionando.
3. **Seleção padrão** (`RALInst.Rodada`): continua "a raiz de `pkg/<IDE>`"; o
   desvio pelo nome `wizard` fica só para a 1.x, já que na 2.0 o assistente
   está em `Wizard/`.
4. **Herança 1.x -> 2.0** (`RALInst.Situacao`, `Tela.Recursos`): numa
   atualização, o pacote novo que herdou um recurso que a versão anterior tinha
   instalado vem marcado por padrão. Exemplos: o núcleo da 1.x tinha storages,
   Web, Swagger e as autenticações; um `RALDBFireDACLink` instalado vira um
   `RALDBFireDACPackage` + `RALDBFireDACDsgn` marcados. É uma tabela pequena de
   dados, não regra espalhada pelo código, e vale só para a passagem 1.x -> 2.0.
5. **Pacotes renomeados ou que deixam de existir**: a troca de versão já
   recompila tudo e remove os pacotes RAL que não mantém. Conferir com os nomes
   da tabela, inclusive um pacote antigo em `Disabled Packages`, e o caminho
   inverso (2.0 -> 1.x).
6. **Library path** (`RALInst.Instalar.Delphi` `MontarCaminhos`): as entradas
   novas já entram sozinhas, porque são derivadas. Garantir que as que o próprio
   instalador escreveu e não existem na versão nova (`$(PascalRAL)\base`,
   `\utils`, `\base\modules`, `\base\plugins`) **saiam**, pelo recibo. O mesmo
   vale para o Lazarus (links de pacote com nome antigo).
7. **Design só onde há IDE** (`RALInst.Build.Delphi`, `ExigeDesignide`): com
   `{$DESIGNONLY}` nos `...Dsgn`, os pacotes de runtime passam a compilar para
   Win64, Android e Linux sem `designide`. A regra "o `PascalRALDsgn` exige o
   designide sem ser só de design" vale só para a 1.x; conferir que a 2.0 não
   pula plataforma que agora compila.
8. **Instalação manual malfeita** (`RALInst.Existente`, `Catalogo`
   `SubmodulosAusentes`): na 2.0 `src/others` só tem submódulos, então um
   arquivo faltando ali é sempre submódulo não baixado. A mensagem diz qual
   submódulo e o comando (`git submodule update --init --recursive`), e não
   culpa o RAL.
9. **RAL existente** (`RALInst.Existente`): `NomesBase` e
   `pkg/Lazarus/pascalral.lpk` continuam valendo (nomes mantidos). Conferir que
   um RAL 2.0 instalado à mão é reconhecido, e com a versão certa
   (`RALVERSION` = 2.0).
10. **Compatibilidade** (`RALInst.Compatibilidade`): achar o `PascalRAL.inc` em
    `src/core`; revisar o `manifesto/ral.json` para os pacotes novos.
11. **Versões** (`RALInst.GitHub`): o branch `2.0` (ou a tag `v2.0.0`) aparece
    sozinho; decidir a ordem na lista em relação às 1.x.
12. **Plano e wiki**: registrar o estado aqui; a página da wiki sobre o
    instalador cita as categorias novas.

**Testes:**

- `tests/catalogo`: um fixture da árvore 2.0 ao lado do da 1.x; categorias,
  ordem topológica, raiz = obrigatórios.
- `tests/situacao` e `tests/recibos`: 1.x -> 2.0 e 2.0 -> 1.x (pacotes
  renomeados removidos, herança marcada, library path limpo).
- `tests/instalar`, `tests/build`: um pacote de runtime da 2.0 compila em Win64
  sem `designide`; o `...Dsgn` só em Win32 (e Win64 do Delphi 12 em diante).
- `tests/existente`: RAL 2.0 instalado à mão; submódulo faltando.
- Todos sobre cópias do registro e da configuração do Lazarus, como os outros
  testes daqui: nunca na IDE de verdade.

**Pronto quando:** numa máquina limpa, o instalador instala a 2.0 e a 1.x
(Delphi e Lazarus); atualiza de uma para a outra nos dois sentidos, sem deixar
pacote nem entrada de library path da outra versão; uma seleção sem motor não
instala (tela e CLI); e uma instalação manual da 2.0 com submódulo faltando é apontada pelo
nome do submódulo.

**Prompt da tarefa** (para abrir numa sessão própria quando a reforma terminar):

> Implemente a fase F13 de `PascalRAL-Instalador/.agents/PLANO_INSTALADOR.md`:
> o instalador passa a instalar o RAL 2.0, com a nova estrutura de pastas e
> pacotes, sem deixar de instalar a 1.x. A estrutura 2.0 está descrita em
> `PascalRAL-2.0/.agents/PLANO_REFORMA_2_0.md` (seções "Nomes", "Estrutura
> alvo" e "Impacto fora do repositório > Instalador"). Leia os dois planos e o
> `CLAUDE.md` do workspace antes de começar. Use a árvore `PascalRAL-2.0` e
> uma 1.x (`PascalRAL-dev`) como fixtures. Os testes trabalham em cópias do
> registro e da configuração do Lazarus, nunca na IDE real. Verifique com
> `lazbuild -B`, rode os testes de `tests/` e deixe para o dono os comandos da
> instalação real numa máquina limpa.

**Estado (13/10/2026, sem commit):** implementada sobre a árvore da 2.0
(`PascalRAL-2.0`, branch local `2.0`); compila com `lazbuild -B`
(Lazarus 4.8, `ralcli.exe` e `ralinstaller_w64.exe`) e os testes de `tests/`
passam, inclusive o novo `tests/motores`.

- **Regra do motor** (`RALInst.Motores`): motor é pacote da pasta `Engine` de
  `pkg/<IDE>`; `FaltaMotor` diz, por IDE, por que não instala
  (`emSemMotor`, com os motores que cabem; `emIDESemMotorPossivel` quando nenhum
  cabe). Uma IDE que não recebe nenhum pacote na rodada não é cobrada: nada
  marcado continua desinstalando. A **CLI** conta o que a IDE já tem e continua
  instalado (`ManterInstalados`: `IncluirInstalados` virou público e o
  `TRodada.SemMotor` o usa), mostra o motivo no plano e, em `instalar`, recusa
  com código 1 antes de perguntar ou baixar; `Executar` recusa de novo. A
  **tela** bloqueia o Avançar da página de recursos com o motivo
  (`ValidatePageNext`) — o botão não fica desabilitado nem a IDE desmarcada
  (diferença do que o item 2 pede; o usuário não passa, mas só vê o motivo ao
  tentar).
- **Herança 1.x -> 2.0** (`RALInst.Heranca`): a tabela `HERANCAS` (nome 1.x ->
  herdeiros 2.0) e `IncluirHerdeiros`, usada pelos dois motores de instalação
  (`IncluirInstalados`) e pela tela (`DetectarRAL`). Conta como 1.x a
  instalação cuja árvore é 1.x **ou** que tem um pacote que a 2.0 não tem — o
  caso de atualizar na mesma pasta, que já tem a 2.0 enquanto a IDE ainda tem os
  nomes antigos. No Delphi só o `PascalRALDsgn` fica nos Known Packages, por
  isso ele leva os mesmos herdeiros do `PascalRAL` (storage, auth, TLS, Web,
  Swagger). Um pacote que sai por ter sido renomeado diz por qual
  (`cmSaiTrocado`). `RALInst.Existente` reconhece os nomes 1.x (`NomesDa1x`)
  depois que a árvore deles sumiu.
- **Categorias** (`Tela.Recursos`): pela pasta (`Plugins`, `Storage`,
  `Modules`, `Wizard`...), heurística por nome só para a 1.x; textos
  `cmGrupoPlugins`/`cmGrupoModulos`/`cmGrupoAssistentes` e os de cima nos três
  `.po`.
- **Library path:** `TirarCaminhosQueSumiram` (Delphi) tira as entradas
  `$(PascalRAL)\X` cuja pasta não existe na árvore nova, numa mudança completa.
- Itens 7 e 8 valem sem código novo: `ExigeDesignide` vem do `requires` (os
  runtime da 2.0 não pedem `designide`) e submódulo ausente já tem mensagem com
  o comando.
- Conferido pelo `ralcli plano` contra o Delphi 13 desta máquina (sem
  instalar): sem motor e `--remover-outros`, recusa; sem `--remover-outros`,
  mantém os motores e marca todos os herdeiros dos pacotes 1.x que a IDE tem.

**Falta:** desabilitar o botão e marcar a IDE sem motor possível na tela (hoje
é bloqueio no Avançar); Lazarus pelo `ralcli` (não conferido aqui);
`tests/catalogo` com fixture 2.0 e `tests/situacao` 1.x -> 2.0 -> 1.x; links
Lazarus com nome antigo; `RALVERSION` 2.0 no `Existente`; ordem do branch `2.0`
na lista de versões; página da wiki do instalador; e a instalação real numa
máquina limpa, com o dono.

### Revisão de 2026-09-25 — o que o dono apontou testando a tela

Conferido pela tela de verdade (captura), em português, inglês e espanhol,
nos dois temas.
- **Banner seguia sempre o tema claro:** a faixa (`Panel1`) ganhou a cor do
  tema (`TEstiloTema.CorBanner`); o logo tem fundo transparente.
- **Idioma:** todo texto escrito em código virou `resourcestring`, com prefixo
  como no `RALConsts` (em/wm/cm): o núcleo em `RALInst.Mensagens`, as telas em
  `RALInst.Tela.Mensagens`. Os `.po` (`src/languages/ralinstaller.<idioma>.po`)
  estão embutidos no executável (RCDATA `PO_PT_BR`, `PO_EN_US`, `PO_ES_ES`);
  um `.po` em `languages/` ao lado do exe vale mais (tradutor testa sem
  recompilar). `RALInst.Traducao` (sem LCL) troca as `resourcestring`;
  `RALInst.Tela.Traducao` também passa os textos dos `.lfm` pelo tradutor do
  LCL, e cada página reescreve o que ela escreve em código
  (`TTelaModelo.AtualizarTextos`). Plano, log e relatório saem no idioma
  escolhido. O idioma do sistema já vem escolhido. Traduções revisadas à mão;
  o gerador (`RALInst.Tela.GeradorPO`, botão `bTranslate`) guarda as que já
  existem e só manda ao Google os textos novos. Teste: `tests/traducao`. A CLI
  continua só em português (os textos dela e os do núcleo).
- **Tela da IDE deslocada:** os ícones e os anéis de seleção são centralizados
  em código a cada `Resize`, com o tamanho escalado (`Scale96ToForm`), e o
  texto dos botões fica ancorado sobre a figura deles — a mesma coisa vale para
  as bandeiras. Os ícones das IDEs na lista não apareciam (o `bds.exe` é 32
  bits): lidos com `LoadLibraryEx` só como recurso.
- **Busca das IDEs congelava a tela:** roda numa thread (`RALInst.Tela.Tarefa`),
  com o progresso por `TThread.Queue` e o botão de parar funcionando. Também
  saíram da thread principal a lista de versões e a leitura do zip da versão
  (tela de recursos) e a consulta de versão nova do instalador.
- **Ordem dos recursos:** grupos na ordem pacotes base → motores → módulos
  DBWare → Swagger → compressão → storage (`CategoriaDoPacote`); dentro de cada
  grupo, primeiro o que os outros exigem (PascalRAL, depois PascalRALDsgn;
  RALDBPackage antes dos links).
- **Recurso que a escolha não aceita não é oferecido:** o que não serve em
  nenhuma IDE marcada (ou exige um que não serve) some da árvore e sai do que
  estava marcado; a linha de contagem diz quantos ficaram ocultos e a dica diz
  por quê. O que serve só em parte das IDEs continua com "[fica de fora em …]".
- **Padrão de código do RAL** (wiki `padrao-codigo`): `///` em inglês nas
  classes e métodos da interface, seções private/protected/public/published,
  membros em ordem alfabética (campos, construtor, destrutor, métodos,
  eventos, propriedades), `uses` por grupo (diretivas, IDE, dependência,
  projeto), margem de 90 colunas, units `RALInst.*` na pasta do escopo. A
  seção que o designer do Lazarus mantém (componentes e seus eventos) fica no
  topo da classe, como o Lazarus exige. Identificadores e comentários de
  implementação continuam em português, como o resto do instalador.
- Falta: conferir numa tela com escala de 125%/150%; os textos das receitas e
  do manifesto (`aviso`, `descricao`, `motivo`) são dados e continuam em
  português.

### Revisão 2 de 2026-09-25 — instalação existente, desinstalar, IDE de 64 bits

- **Pastas** (pedido do dono): o que tem tela em `src/telas` (`RALInst.Tela.*`
  com `.lfm` visual), o resto em `src/classes` (o núcleo sem LCL e as units de
  apoio das telas: `Tela.Delphi`, `Tela.Lazarus`, `Tela.Instalacao`,
  `Tela.Mensagens`, `Tela.Tarefa`, `Tela.Temas`, `Tela.Traducao`,
  `Tela.GeradorPO`, `Tela.Imagens`); `.po`/`.mo` em `src/languages`; imagens em
  `Assets/images`, documentos e arquivos soltos em `Assets/docs`. `fontes/`,
  `lang/` e `languages/` saíram. Onde as seções acima dizem `fontes/nucleo`,
  hoje é `src/classes`.
- **Instalação que não foi feita pelo instalador** (`RALInst.Existente`): o
  Delphi é lido do registro — `$(PascalRAL)` (a raiz diz os nomes dos pacotes
  daquela árvore), `Known Packages` e `Known Packages x64`, e as entradas do
  library path com `$(PascalRAL)` ou dentro da raiz; o Lazarus, dos links
  (`packagefiles.xml`) e da lista da IDE (`StaticAutoInstallPackages`). Conta
  como do RAL o nome do catálogo, da pasta `pkg/` da árvore apontada ou
  PascalRAL/PascalRALDsgn; RALRESTDW e `$(RDW2RAL)` nunca. A lista de IDEs
  mostra "— RAL instalado", a tela de recursos já vem com o que está instalado
  marcado e cada recurso diz "(instalado em …)".
- **Selecionar todos / Desmarcar todos** na tela de recursos.
- **Desinstalar = nenhum recurso marcado numa IDE que tem o RAL** (pergunta
  antes; sem RAL em nenhuma IDE marcada continua "Marque ao menos um recurso").
  A última página vira "Desinstalar". Ordem: desfaz os recibos do instalador
  (do mais novo ao mais velho), depois tira o que sobrou feito à mão — Known
  Packages das duas IDEs, `Disabled Packages*`, as entradas do RAL no library
  path, a variável; no Lazarus, links e pacotes da IDE, e reconstrói. Os
  `.bpl` de instalação à mão ficam no disco. O que foi tirado vira um registro
  em `<recibos>\desinstalacoes\*.json` (mesmo formato de recibo), que
  `DesfazerDesinstalacao` / `ralcli desinstalar --desfazer=<arquivo>` devolve.
  Pacotes que usam o RAL e não são dele (RALRESTDW) ficam e geram aviso. A
  `ralcli desinstalar` faz o mesmo. `DesfazerMudanca` passou a devolver também
  o que a mudança tirou.
- **IDE de 64 bits** (Delphi 12+, `bin64\bds.exe` + `lib\win64\release\designide.dcp`):
  o Win64 entra na rodada sozinho, os pacotes de design (do RAL e das
  dependências) compilam em Win64 e vão para `Known Packages x64`. Pacote que
  exige `designide` onde a plataforma não tem o `.dcp` dele (Win64 do Seattle,
  do XE2) é pulado — não é falha — e quem depende dele também, com o motivo.
- **`-LU`**: entraram `vclFireDAC`/`fmxFireDAC` (o cursor de espera do FireDAC
  vinha estático no RALDBFireDACObjects) e `DbxCommonDriver` (o JSON do RAL no
  XE2 é o `Data.DBXJSON`; sem ele o `PascalRAL.bpl` embutia `Data.DBXPlatform`).
- **Receita do Zeos**: Delphi 13 usa o ramo `8.0-patches` (a 8.0.0-stable não
  tem `packages/Delphi13`).
- **Testes**: `tests/existente --testes <raízes>` desinstala e desfaz em
  cópias (registro em `HKCU\Software\RALInstaller-Teste`, config do Lazarus em
  pasta temporária) e confere que o original não mudou; precisa das IDEs, então
  não está no workflow.
- **Instalação prática** (2026-09-25): Delphi 13 (IDE de 32 e de 64 bits, 15
  recursos incluindo Zeos, mORMot2 e Sagui, 30 `.bpl`), Seattle, XE2 e Lazarus
  4.9 (pasta 4.8, IDE reconstruída) — todas abertas depois, com os pacotes
  carregados e nada em `Disabled Packages`. Pela tela: a 1.1 do GitHub no
  Delphi 13 (baixa RAL, submódulos, mORMot2 e Zeos) e a desinstalação completa
  do Seattle.
- **Correções no PascalRAL-dev** (sem commit): `RALDBFireDACObjects` exige o
  `RALDBPackage`; Brotli no Delphi — o `.obj` COFF só liga do 10.1 em diante e
  com o nome exato do símbolo, Win64 e versões anteriores usam as DLLs
  (submódulo `pascal_brotli`, que é outro repositório); `RALClient`
  (`AnsiChar` no lugar de `CharRAL` numa `StringRAL`, Seattle); netHTTP
  (`CERT_CONTEXT` e constantes do WinHTTP próprios, `ProtocolVersion` só do
  Delphi 11, `SerialNum` do 10.3); `RALDBFiredacDAO` (`pidAllPlatforms`);
  `RALTools` (`TInterlocked` antes do XE3); `RALDBFireDAC` (evento de erro do
  AnyDAC); `RALDBFiredacMemTable` (helper de string, XE2); `libsagui` (sobre a
  alteração local que já estava lá: `Pcchar` = `PAnsiChar` no Delphi antigo,
  `UTF8ToString` antes do Seattle, `TrimRight(S)`, e sem `inline` em
  `CheckVersion`/`CheckLastError` no XE2, que dá erro interno URW1147 no
  `RALSaguiServer`). SaguiRAL conferido no XE2, Seattle, Delphi 13 e Lazarus.
- Falta: o `ZComponentDesign` do Zeos não vai para a IDE de 64 bits (o `.dproj`
  dele não habilita Win64); a 1.1 publicada não compila o Brotli em Win64 nem o
  resto que foi corrigido no dev.

### Revisão 3 de 2026-09-28 — instalar sobre o que a IDE já tem

O dono apontou: trocar a versão numa IDE que já tem o RAL não dizia que era uma
atualização, e rodar de novo a mesma versão desinstalava e instalava por cima
(recompilava tudo, reconstruía o Lazarus e gravava outro recibo — os recibos
dele tinham quatro instalações idênticas no mesmo dia). Agora cada rodada
**compara a IDE com a escolha antes de mexer em nada** (`RALInst.Situacao`,
sem LCL) e só faz a diferença.
- **De onde vem o RAL da IDE:** o recibo mais novo daquela IDE, enquanto ele
  bate com o que a IDE aponta (`$(PascalRAL)` no Delphi, o link do
  `pascalral.lpk` no Lazarus); sem recibo que bata, a pasta apontada e a marca
  dela (instalação à mão). O recibo passou a ser lido inteiro: commit, resultado
  por plataforma (`win32 IndyRAL: ok`) e os `.bpl`/`.dcp` com tamanho e data.
- **Os mesmos fontes** são a mesma pasta com o mesmo commit (versão do GitHub)
  ou, numa pasta local, nenhum fonte (`.pas`, `.inc`, `.lpk`, `.dpk`, `.dproj`,
  `.lfm`...) mais novo que o recibo — `lib`, `compiled` e `backup` não contam.
  O commit da versão escolhida vem do zip no cache: o plano sai **antes** do
  download, quando a pasta ainda tem a versão anterior (`VersaoNova`/
  `CommitNovo` nos dois motores, `VersaoRAL`/`CommitRAL` na escolha da tela).
- **O que cada IDE recebe** (`TMudancaRAL`, uma linha no plano, na pergunta e no
  resumo):

  | situação | o que a rodada faz |
  | --- | --- |
  | sem RAL | instala, como antes |
  | mesmos fontes, mesmos pacotes | **nada**: não compila, não mexe no registro nem na configuração, não reconstrói, não grava recibo |
  | mesmos fontes, outros pacotes | compila só o que falta (e quem depende do que vai ser compilado); o que já foi compilado destes fontes e ainda é o mesmo arquivo fica; o desmarcado sai da IDE; o Lazarus só reconstrói se a lista de pacotes dele mudou |
  | outra versão | "Atualizar 1.1 → 1.2" ou "Voltar 1.2 → 1.1" pelo número (`CompararTags`); ramo, pasta local, outra pasta ou instalação à mão são "Trocar"; o mesmo ramo com outro commit é "Atualizar". Compila tudo |
  | pasta local mudada | "Recompilar": compila tudo |
  | "Reinstalar mesmo assim" | compila e registra tudo, a pedido |

- **Pacote que a rodada não mantém sai da IDE:** foi compilado contra o núcleo
  que a rodada troca e a IDE não o carregaria (no Delphi, `Known Packages` e
  `x64`; no Lazarus, a lista da IDE e o link). O link do Lazarus para outra pasta
  sai antes do `lazbuild` (senão ele podia escolher o `.lpk` antigo pela versão).
  No Delphi, as entradas do library path escritas por extenso dentro da árvore
  antiga saem (o Delphi 7 não tem `$(PascalRAL)` e compilaria contra os fontes
  velhos). Somente library path não tira pacote nenhum.
- **Tela e CLI decidem o que "não mantido" quer dizer:** na tela os pacotes
  instalados já vêm marcados, então desmarcar é tirar (`ManterInstalados =
  False`); na CLI, `instalar` sem `--pacotes` não pode arrancar o que já está lá,
  então o padrão é manter (e recompilar numa troca de versão), e
  `--remover-outros` faz como a tela. `--reinstalar` é o "Reinstalar mesmo
  assim". Com nada a fazer em nenhuma IDE, a CLI diz isso e não pergunta nada.
- **Tela:** ao lado da versão, o que ela faz com o RAL das IDEs marcadas ("Já
  instalada: 1.1 (6756f10)", "Atualizar o RAL 1.1 → 1.2", a lista por IDE na
  dica); na lista de IDEs, "— RAL 1.1 instalado". Na última página, o plano de
  cada IDE começa pela linha da situação; o botão vira **Atualizar** quando toda
  IDE que muda é troca de versão; a confirmação lista o que muda em cada IDE;
  com nada a fazer em todas, o botão diz isso e o link **Reinstalar mesmo
  assim** refaz; depois de uma rodada, clicar de novo recalcula o plano antes.
- **Recibo com nome livre:** duas rodadas no mesmo segundo gravavam o mesmo
  arquivo (o segundo apagava o primeiro, e desinstalar perdia o que ele fez). O
  teste achou isso — rodada que não compila leva menos de um segundo.
  `ArquivoReciboLivre` acrescenta `_2`, `_3`, que ficam depois do original na
  ordem dos recibos. O recibo de rodada parcial anota os pacotes que ficaram
  como `ok — já instalado` (senão a lista dizia "0 pacotes").
- **Conferido** (registro numa cópia, `.bpl`/`.dcp`/recibos em pasta temporária;
  configuração do Lazarus numa cópia, sem `--build-ide`):
  - Delphi 13, RAL 1.1 do GitHub: instalar (trocou a instalação à mão do
    `PascalRAL-dev` da cópia, tirou os 13 pacotes que não foram pedidos) → de novo
    (nada) → + IndyRAL (compila só ele, Win32 e Win64, 2 alterações) → de novo
    (nada) → − IndyRAL (sai das duas listas, nada compila) → + IndyRAL (os
    arquivos ainda são os do recibo: só registra) → `dev` (trocar, compila tudo)
    → `dev` de novo (nada) → `--reinstalar` → 1.1 com `--manter` (IndyRAL fica e
    é recompilado) → v1.0 (voltar) → plano da 1.1 (atualizar). Desfazer os
    recibos, inclusive os parciais, devolveu a cópia **idêntica** à chave
    verdadeira, e apagou os `.bpl` do teste.
  - Delphi 13, pasta local (cópia do `PascalRAL-dev`): instalar → de novo
    (nada) → um `.pas` tocado (recompilar) → de novo (nada).
  - Lazarus 4.9 (pasta 4.8): a mesma sequência, seis rodadas no mesmo segundo
    com recibos `_2`..`_4`; desfazer devolveu as duas listas idênticas às da
    configuração verdadeira (19 links, 40 pacotes).
  - `ralcli plano` contra as IDEs de verdade (só leitura), pasta
    `PascalRAL-dev`: as duas dizem "Recompilar ... os fontes mudaram desde a
    instalação" e mantêm os 15 (Delphi) e 13 (Lazarus) pacotes que já têm.
  - `tests/situacao --testes` (novo, sem IDE, no workflow): 40 de 40 —
    comparação de fontes, data dos fontes, leitura e acúmulo de recibos, fontes
    da IDE. `catalogo`, `compatibilidade`, `recibos`, `traducao` e `existente`
    continuam passando; todas as ferramentas de `tests/` compilam; o núcleo
    compila para linux64.
- Traduções: os textos novos nos três `.po` (e as duas entradas que já faltavam:
  `cmBuildDependeAusente`, `cmBuildSemDesignide`).
- Falta: conferir as telas com os olhos (o instalador abre e a janela principal
  sobe, mas o caminho das páginas não foi clicado); a IDE aberta de verdade
  depois de uma atualização.
---

## 6. Dados de referência

**Registro do Delphi** (HKCU primeiro, HKLM como reserva):
`\Software\Embarcadero\BDS\<ver>` (2010+), `\Software\CodeGear\BDS\<ver>`
(2007, 2009), `\Software\Borland\BDS\<ver>` (2005, 2006),
`\Software\Borland\Delphi\<ver>` (1 a 7). Valores úteis: `App`, `RootDir`,
`ProductVersion`, `Personalities`. Subchaves: `Known Packages`,
`Disabled Packages`, `Library\<plataforma>`, `Environment Variables`.

**Layout de uma instalação Delphi:** `bin\dcc32.exe`, `bin\dcc64.exe`,
`bin\brcc32.exe`, `bin\rsvars.bat` (dá `BDS` e `BDSCOMMONDIR`),
`lib\<plataforma>\release\*.dcp` (pacotes da própria IDE, **sem** sufixo no
`.dcp`), e `<BDSCOMMONDIR>\Bpl` / `<BDSCOMMONDIR>\Dcp` para o que o usuário
instala. O sufixo da versão aparece no nome do `.bpl`, e nos `.dcp` de terceiros
que o próprio usuário compilou — que é o caso do Indy atualizado.

**Forma do comando Delphi** (o `-LU` é o ponto):

```
dcc32 --no-config -B -Q -NS"System;System.Win;Winapi;Vcl;Data;Data.Win;Xml;Web;Soap;Datasnap"
      -U"<BDS>\lib\win32\release;<BDSCOMMONDIR>\Dcp;<src do RAL>"
      -I"<repo>\src\base;<repo>\src\languages"
      -LU"<requires resolvido>"
      -LE"<BDSCOMMONDIR>\Bpl" -LN"<BDSCOMMONDIR>\Dcp"  <pacote>.dpk
```

Caminhos sempre em forma Windows: o Git Bash reescreve `/c/...` e o compilador
morre com `F2039`.

**Forma do comando Lazarus:**

```
lazbuild --primary-config-path=<pcp> --lazarusdir=<raiz> --cpu=<x> --os=<y>
         --add-package-link <lpk...>          # dependências que só entram como link
lazbuild --primary-config-path=<pcp> --add-package <lpk...>
lazbuild --primary-config-path=<pcp> --build-ide=      # uma vez, no fim
```

**Design-time no Delphi é sempre Win32.** Win64, Linux64 e macOS só fazem
sentido para o runtime (compilar o `.dcp`/`.bpl` de runtime da plataforma alvo).

**Fontes da matriz de compatibilidade:** `PascalRAL-Wiki/compatibilidade.md`
(motores por IDE e por sistema), `PascalRAL-Wiki/instalação-Manual.md` (a ordem
manual que o instalador automatiza, e a lista de library paths por recurso) e
`src/base/PascalRAL.inc` (os símbolos `DELPHI*UP` que guardam cada recurso).

**API do GitHub** (o que a F7, a F8 e a F12 consultam):

```
GET /repos/<dono>/<repo>/releases/latest    release estável mais recente
GET /repos/<dono>/<repo>/releases           todos; filtrar draft e prerelease
GET /repos/<dono>/<repo>/tags               tags, para a lista completa de versões
GET /repos/<dono>/<repo>/zipball/<ref>      fonte de uma tag, branch ou commit
GET /repos/<dono>/<repo>/git/trees/<ref>?recursive=1
                                            árvore inteira; submódulo = mode 160000 + sha
https://raw.githubusercontent.com/<dono>/<repo>/<ref>/<caminho>
                                            arquivo cru, fora do limite da API
    release.assets[].browser_download_url   o binário publicado (auto-update)
```

Sem autenticação são 60 requisições por hora **por IP**: consulta com cache em
disco, e um 403 dessa API significa "não deu para verificar", nunca "não há
versão nova". Sem token, **o 304 de um pedido com `If-None-Match`
também conta** (conferido em 2026-09-22): o ETag economiza banda, não cota —
quem economiza cota é não perguntar (cache com validade). O zipball **não** traz submódulos — cada um é download próprio.
`tag_name` costuma vir com `v` na frente; comparar versão exige normalizar isso
antes, e comparar número a número, nunca como texto (`v1.10` > `v1.9`).

---

## 7. Armadilhas

- Escrever no registro com a IDE aberta é perdido: ela regrava tudo ao fechar.
- Pacote que falhou uma vez vai para `Disabled Packages` e continua ignorado
  mesmo depois de corrigido — limpar a entrada faz parte de instalar.
- Lazarus instalado em `Program Files` exige elevação para `--build-ide`.
- O zipball do GitHub não traz submódulos: ZSTD, pascal_brotli e kxBSON precisam
  de download próprio.
- `--no-config` no `dcc32` ignora o `.dproj`: sem `-LU` explícito, Indy e FireDAC
  são linkados estaticamente no `.bpl`, que compila limpo e a IDE recusa com erro
  de unidade duplicada.
- Motor e banco de dados são add-ons opcionais: cada um depende de biblioteca de
  terceiro. Falha de unidade não encontrada quase sempre é dependência ausente,
  não defeito do RAL — a mensagem tem que dizer isso.
- Dependência que já existe na máquina é do usuário, não do instalador: o padrão
  é usar a que está lá. Baixar por cima de um mORMot2 ou de um Zeos em uso quebra
  os projetos dele, e o instalador não tem como saber disso.
- No Windows não se apaga um `.exe` em execução — mas se renomeia. É por aí que
  a auto-atualização (F12) passa, e por isso ela nunca apaga nada antes de ter o
  binário novo gravado.

- `Select-Object -First` num pipeline com a `ralcli` mata o processo no meio
  da compilação (o PowerShell para quem está antes no pipe): grave em arquivo e
  filtre depois.
- O `.obj` de uma biblioteca C em Delphi: `external 'x'` sem `{$L}` vira import
  de DLL (o pacote compila e a IDE não carrega: "módulo não encontrado");
  `external name` para `.obj` só nos Delphi novos. Confira os imports com
  `tdump -em`.

---

## 8. Em aberto

- Versionar os `.res` no repositório do RAL, ou seguir gerando no instalador?
  (o plano segue gerando; a decisão é do projeto principal).
- O manifesto v3 mora em qual branch do RAL, e quem o atualiza quando um pacote
  novo entra? **F6 (2026-09-23):** um `ralinstaller.json` na raiz de cada
  versão do RAL, com o embutido no instalador de reserva; quase tudo é deduzido
  do disco, então pacote novo só precisa de regra quando o que o limita não
  aparece nos `uses` nem no `requires`. Falta o projeto decidir se cria o
  arquivo.
- Atualização do Indy pelo próprio instalador (baixar, compilar e instalar os
  pacotes do Indy com o sufixo da IDE) entra no escopo ou fica como
  pré-requisito documentado? **Respondido pelo dono em 30/12/2026:** atualiza,
  nas versões em que o Indy não é compatível, quando o usuário escolhe o
  `IndyRAL`. Feito na F23, trocando o da IDE por inteiro.
- As receitas de dependência ficam no repositório do RAL, junto do manifesto, ou
  num repositório próprio com ciclo de vida separado? Elas mudam quando a
  *dependência* muda, não quando o RAL muda.
- Dependência que já existe na máquina (um mORMot2 com variável de ambiente, um
  Zeos instalado): o fluxo da §0 diz "baixar tudo para a pasta"; a F7 propõe
  usar a existente por padrão e baixar por cima só a pedido. **Decidido na F7
  (2026-09-23): usa a existente**; só baixa o que alguma IDE marcada não tem.
- Layout dentro da pasta escolhida: versionado por subpasta (proposta da §0) ou
  uma pasta só por produto, sobrescrita a cada atualização?
- Conferir o download com hash publicado no release, ou basta o HTTPS? Para o
  auto-update (F12) vale a pena o hash; para o zipball, discutível.
- Auto-update no macOS: trocar o binário invalida a assinatura. Testar antes de
  prometer; pode acabar sendo "avisa que há versão nova" só nesse sistema.

---

## 9. Pedido de 13/10/2026 — fechar o produto

### Pedido do dono (13/10/2026)

"Alguns itens já funcionam", mas o plano tem de prever, se não funcionarem ou
estiverem incompletos:

1. instalar **qualquer versão** disponível no repositório;
2. detectar a **versão instalada** e os **pacotes instalados**;
3. **não permitir instalação errada**: o pacote não entra se não ficar funcional;
4. trocar pacotes **dentro da mesma versão** (tirar o Indy, pôr o Synopse e a
   compressão numa segunda rodada);
5. **atualizar ou voltar** de versão, ajustando o library path do Delphi;
6. **todas as IDEs** que o RAL suporta: Delphi XE até o mais recente, Lazarus/FPC
   3.2.x até o mais recente, e o **FPC Unleashed**;
7. library path do Delphi em **todas as plataformas** (o Delphi só roda no
   Windows, mas compila para Android, iOS, macOS e Linux); plataforma que aquela
   versão do RAL não suporta não recebe path;
8. instalar **só o runtime**, sem design-time, se o usuário preferir;
9. **desinstalar** limpando library paths e, com confirmação, as dependências
   baixadas;
10. **instalar sozinho as dependências** que a escolha exige.

Mais a ferramenta de atualizar os projetos do usuário entre versões — essa tem
plano próprio, `.agents/PLANO_MIGRADOR.md`, porque é outro programa, com outro
ciclo de vida (muda a cada quebra do RAL, não a cada mudança do instalador). O
instalador só a chama no fim (F21).

### O que existe hoje, item por item

Conferido no código em 13/10/2026 (`10df58b` + o que está sem commit):

| # | Item | Estado | Onde / evidência |
| --- | --- | --- | --- |
| 1 | qualquer versão | **parcial** | F8: releases, tags e ramos (`RALInst.GitHub`). Tags no repo: `0.9.11-alpha`, `0.12.1/2/4`, `v1.0`, `1.1` — todas com a mesma estrutura de `pkg/`. Mas não há regra **por versão do RAL**: `manifesto/ral.json` não tem faixa de versão, e as tags antigas não têm `ralinstaller.json`. Quebras conhecidas (a 1.1 não compila no XE2, `RALClient.pas(991)`) não estão em dado nenhum: o usuário só descobre compilando |
| 2 | detectar versão e pacotes | **feito**, com sobras | `RALInst.Existente` + `RALInst.Situacao` (revisões 2 e 3). Falta da F13: `RALVERSION` 2.0, links Lazarus de nome antigo. Instalação "só runtime" à mão (sem Known Packages) não é reconhecida |
| 3 | não deixar instalar errado | **parcial — defeito real** | Regra do motor feita (F13), mas só bloqueia o Avançar. Pior: `RALInst.Instalar.Delphi.pas:1739` compila **direto** na pasta `Bpl`/`Dcp` da IDE, e `:1788` só aborta se **nada** compilou. Numa atualização 1.1 → 1.2 em que o motor falha, o `PascalRAL.bpl` novo sobrescreve o antigo, o `IndyRAL.bpl` antigo (compilado contra a 1.1) continua registrado, e a IDE não o carrega. O "nunca pior do que estava" não vale para o Delphi |
| 4 | trocar pacotes na mesma versão | **feito** | Revisão 3: "mesmos fontes, outros pacotes" compila só o que falta e tira o desmarcado |
| 5 | atualizar/voltar + library path | **feito para Win32/Win64** | `TirarCaminhosQueSumiram`, `TirarCaminhosDe`; voltar 2.0 → 1.x não conferido (F13) |
| 6 | todas as IDEs | **parcial** | Tabela D7 → 13 Florence (`RALInst.IDE.pas:178-220`). **XE** (`VER220`, linha 190) está na tabela mas não existe nesta máquina: nunca rodou. O FPC Unleashed (`D:\IDE\lazarus\unleashed`) é achado como "Lazarus 4.99" com FPC 3.3.1 (`ralcli ides --buscar-em=D:\IDE\lazarus`, #14), **sem saber que é o Unleashed**; nada no código ou nas receitas fala dele. O mínimo de IDE por versão do RAL não é regra: D7, 2009 e 2010 aparecem como instaláveis |
| 7 | library path em todas as plataformas | **falta** | `FPlataformas` nasce com `win32` (`RALInst.Instalar.Delphi.pas:300`) e só ganha `win64`; o Search Path só é escrito para elas (`:1138`). A IDE já sabe quais plataformas tem (`RALInst.IDE.Delphi.pas:51-59`) e o `.dproj` do RAL declara as dele (`PascalRAL.dproj`: Android, Android64, iOSDevice64, iOSSimARM64, Linux64, OSX64, OSXARM64, Win32, Win64, Win64x). Tirar já varre todas as subchaves de `Library` — só escrever é que não |
| 8 | só runtime | **falta** | Existe "somente library path" (nada compilado), que é outra coisa. Não há opção de compilar os pacotes de runtime sem registrar os de design |
| 9 | desinstalar e limpar | **parcial** | Desfaz recibos e o que foi feito à mão (revisão 2), library path de todas as plataformas. `TRodada.Desinstalar` (`RALInst.Rodada.pas:929`) **não apaga** `<pasta>/PascalRAL/<versão>/` nem `<pasta>/dependencias/...`, nem o cache de zips (F8: "não é limpo nunca") |
| 10 | dependências automáticas | **quase feito** | F7: mORMot2, Zeos, Indy, uniGUI (só detecção), FireDAC/AnyDAC. Falta o `copiar-arquivo` (DLLs do libsagui, brotli/ZSTD em Win64 e Delphi antigo) e o path das dependências nas outras plataformas (item 7) |

### Desenho

Três ideias amarram as fases:

- **Nunca pior do que estava.** Uma rodada compila tudo **fora** da IDE,
  confere que o resultado é um conjunto funcional, e só então troca os arquivos
  e escreve o registro/configuração. Falhou qualquer coisa do conjunto mínimo: a
  IDE fica exatamente como estava, e o relatório diz por quê. É o que transforma
  "avisar" em "não deixar" (pedido 3) sem precisar prever todo erro de antemão.
- **Conjunto funcional** = núcleo (`PascalRAL`) + pelo menos um motor + o
  design-time quando o modo é com design. Pacote opcional que falha (compressão,
  banco) fica de fora com o motivo e não derruba a rodada — continua como hoje.
- **Regra por versão do RAL é dado.** O que não se deduz do disco (mínimo de
  IDE, quebra conhecida) vai para o manifesto embutido, com faixa
  `ral-min`/`ral-max`, porque as tags já publicadas não podem ganhar um
  `ralinstaller.json`. A versão que tiver `ralinstaller.json` continua mandando
  sobre o embutido (F6). Plataforma **não** é regra: sai do `.dproj` (F17).

Ordem: F14 primeiro (é segurança: hoje uma atualização pode quebrar a IDE),
depois F15 e F16 (o que impede erro), F17 e F18 (plataformas e runtime), F19 e
F20 (limpeza e dependências), F21 (fecha e chama o migrador).

### F14 — Instalação transacional *(pedido 3)*

- **Delphi:** compilar para uma pasta de preparo
  (`<dados>\preparo\<bds>\<plataforma>\`), não para o `Package DPL/DCP Output`.
  Conferido o conjunto funcional em cada plataforma que vai para a IDE (Win32, e
  Win64 na IDE de 64 bits), promover: o `.bpl`/`.dcp` que vai ser substituído
  ganha `.anterior` (renomear funciona com a IDE fechada, que já é exigida), o
  novo entra no lugar, registra; falhou a promoção ou o registro, volta os
  `.anterior` e o registro (o recibo já guarda o antes). Apagar os `.anterior` só
  no fim da rodada que deu certo.
- **Lazarus:** compilar cada `.lpk` com `lazbuild <lpk>` contra uma **cópia** da
  configuração antes de tocar na verdadeira; com o conjunto funcional compilado,
  aplica na verdadeira e faz o `--build-ide` (o rollback da F10 continua valendo
  para o `--build-ide` que falhar).
- O conjunto funcional entra no plano ("instala se compilar: PascalRAL,
  PascalRALDsgn, IndyRAL; o resto é opcional") e no resumo ("nada mudou: IndyRAL
  não compilou — <primeiro erro>").
- `ralcli`: código de saída próprio para "nada mudou porque o conjunto mínimo
  falhou".

**Pronto quando:** numa cópia do registro do Delphi 13 com a 1.1 instalada, uma
atualização para uma cópia local da `dev` com o motor forçado a falhar (fonte do
motor quebrado na cópia) termina com o registro **idêntico** ao de antes e os
`.bpl` da 1.1 intactos (tamanho e data do recibo); o mesmo no Lazarus 4.9 sobre
uma cópia da configuração; e a rodada que dá certo não deixa `.anterior` nem
pasta de preparo para trás.

### F15 — Impedir, não avisar *(pedidos 1, 3, 6)*

- **Tela:** terminar o item 2 da F13 — botão de instalar desabilitado enquanto
  faltar motor, com o motivo visível (não só ao tentar avançar); IDE sem motor
  possível não pode ser marcada, com a dica dizendo por quê.
- **Manifesto com faixa de versão do RAL:** regra nova
  `{ "ral-min", "ral-max", "delphi-min", "delphi-max", "fpc-min", "fpc-max",
  "pacote" (opcional), "motivo" }`. Sem `pacote`, vale para a versão inteira
  (aquela IDE não recebe aquela versão do RAL). Ramo (`dev`, `2.0`) casa pela
  versão que o `PascalRAL.inc` dele declara. Primeiras regras, com o que já se
  sabe: 1.1 e anteriores fora do XE2 (`RALClient.pas(991)`); FPC mínimo 3.2.0;
  **Delphi mínimo XE em todas as versões** (D-I1: o piso do Unicode). O mínimo
  é **dado** (uma regra sem `pacote` com `delphi-max` abaixo do XE e `ral-min`
  vazio), não um `if` no código: se o estudo do porte para o Delphi 7 der
  certo, a versão do RAL que o trouxer muda a regra no `ralinstaller.json`
  dela, e o instalador passa a oferecer o D7 só para aquela versão em diante,
  sem release nova. D7, 2009 e 2010 continuam na lista de IDEs, com "esta
  versão do RAL não suporta esta IDE (mínimo: Delphi XE)", sem poder marcar.
- **Lazarus:** a checagem de unidade que a F6 deixou só no Delphi (pacote
  externo ausente hoje é aviso; vira "fica de fora", como no Delphi).
- **Combinação** escolhida que não fecha: "só runtime" sem motor; pacote que
  exige um desmarcado (hoje marca sozinho — conferir que não dá para desmarcar o
  exigido deixando o dependente marcado).

**Pronto quando:** `tests/compatibilidade --testes` cobre as regras com faixa de
versão do RAL (casa, não casa, ramo sem número de tag); `ralcli plano` da 1.1 no
XE2 recusa antes de baixar, com o motivo; na tela, com o XE2 marcado e a 1.1
escolhida, a IDE aparece "não recebe esta versão: …" e o Instalar não acende.

### F16 — Todas as versões, todas as IDEs *(pedidos 1, 6)*

- **Lista de versões:** estáveis primeiro; pré-lançamentos (`0.9.11-alpha`,
  `0.12.x`) e ramos num grupo "outras", com o rótulo. A tela diz, para a versão
  escolhida, em quais IDEs marcadas ela **foi verificada** e em quais não.
- **Verificação por amostragem** (ferramenta `tests/varredura`, roda aqui, não
  no usuário; D-I5): o projeto testa por amostra, não todas as combinações. A
  amostra padrão de cada versão do RAL é **a IDE mais velha que se tem (XE2), a
  mais nova (Delphi 13) e uma sorteada no meio** — a ferramenta sorteia entre as
  que ainda não foram verificadas para aquela versão, para que as rodadas
  seguidas cubram o meio aos poucos. No Lazarus, o mesmo: o FPC 3.2.x mais
  velho, o trunk mais novo, um sorteado no meio, e o Unleashed sempre (é outro
  compilador, não uma versão). `--todas` roda a matriz inteira quando houver
  tempo. Compila numa pasta temporária (sem registro, como os testes da F3) e
  grava o resultado. O que falhar vira regra da F15 com o primeiro erro como
  motivo; o que passar entra na lista de verificadas embutida
  (`manifesto/verificadas.json`), que acumula entre as rodadas. Rodar a cada
  versão nova do RAL e a cada IDE nova. A varredura entrega o dossiê no formato
  do orquestrador, para o dono ler o que falhou.
- **Delphi XE:** não há nesta máquina. O código já o conhece (`VER220`); fica
  "não verificado" até o ambiente de testes com todas as versões do Delphi que o
  dono está montando (D-I2). Por isso a varredura tem de rodar **sozinha numa
  máquina sem nada além das IDEs** — só o executável e a pasta do RAL, sem
  depender do workspace desta máquina —, e `--todas` é o modo daquele ambiente.
  Delphi novo que a tabela não conhece (BDS acima de 37.0):
  entra como "mais nova que o Delphi 13", com o que se lê do disco
  (`rsvars.bat`, `bin\dcc*.exe`), em vez de sumir da lista.
- **FPC Unleashed:** reconhecer pela marca do instalador dele (`installer.ini`
  com "Unleashed Installer manifest", ao lado de `lazarus\` e `fpc\`), mostrar
  "Lazarus 4.99 (FPC Unleashed 3.3.1)" e dar às receitas e ao manifesto um campo
  `fpc-variante` (`oficial`, `unleashed`), porque as extensões de linguagem dele
  podem mudar o que compila. Primeiro passo: instalar o RAL numa cópia da
  configuração do Unleashed e ver o que acontece — sem isso não se sabe se ele
  precisa de regra.
- **Lazarus/FPC 3.2.x:** a varredura cobre 3.2.2, 3.2.3 e 3.2.4 (fpcupdeluxe) e
  o trunk 3.3.1; 3.2.0 se aparecer uma instalação dele.

**Pronto quando:** a varredura roda `v1.0`, `1.1` e `dev` na amostra (XE2,
Delphi 13, uma sorteada; FPC 3.2.x mais velho, trunk, um sorteado, Unleashed),
uma segunda rodada sorteia outra IDE do meio, e o arquivo de verificadas
acumula as duas; `--todas` cobre as 13 Delphi e as 15 Lazarus; o Unleashed aparece
com o nome dele e recebe a 1.1 numa cópia da configuração (ou fica de fora com o
motivo certo); uma pasta de Delphi com BDS fictício 38.0 (cópia de `bin`/`lib`
do 13) aparece na lista.

### F17 — Library path em todas as plataformas do Delphi *(pedidos 5, 7)*

- **Só o library path** (D-I3): o RAL não é compilado para as outras
  plataformas. O usuário pode configurar o SDK de cada uma quando quiser, depois
  de instalar; compilar na instalação obrigaria a ter o SDK antes, uma limitação
  sem motivo.
- **Plataforma instalada é a que tem `lib\<plat>` e o compilador dela**, não a
  que tem chave no registro. Desde o 10.3/11 o instalador da Embarcadero deixa
  escolher as plataformas, e o registro **mente**: conferido em 14/10/2026 no
  Delphi 12 e no 13 desta máquina, `Library\` tem `iOSDevice32`,
  `iOSSimulator` e `OSX32`, sem `lib\` nem compilador nenhum (plataformas que
  saíram do produto), e `Win64x` tem `lib\win64x` mas nenhum `dcc` (é do C++).
  A `RALInst.IDE.Delphi` já usa esse critério para `Plataformas`
  (`lib\<plat>` + `bin\dcc*.exe`); o Search Path segue a mesma lista.
  - Plataforma **não instalada**: não escreve nada, nem cria a chave.
  - Plataforma instalada **sem** a chave `Library\<Plataforma>` (a IDE ainda
    não foi aberta depois de instalar a plataforma): não escreve — criar a chave
    antes da IDE pode fazê-la pular os valores padrão daquela plataforma, a
    mesma armadilha da F1 —, e o plano diz "abra a IDE uma vez e rode o
    instalador de novo".
  - Plataforma instalada **depois** (pelo *Manage Platforms* da IDE): rodar o
    instalador de novo acha a plataforma nova e só escreve o path dela —
    `RALInst.Situacao` trata como "mesmos fontes, mesma escolha, plataforma
    nova", sem recompilar nada. A tela do fim diz isso para o usuário.
- **Que plataformas recebem o RAL:** as instaladas ∩ as que **o `.dproj` do pacote** daquela versão do RAL
  habilita ∩ as que a checagem de unidades aceita, avaliando os `{$IFDEF}` com
  os símbolos daquela plataforma (`ANDROID`, `IOS`, `LINUX`, `MACOS`, `POSIX`,
  `CPU64`...) — a `RALInst.Compatibilidade` já sabe avaliar; falta dar a ela os
  símbolos por plataforma. Plataforma que o `PascalRAL.dproj` daquela versão não
  habilita não recebe nada: o caso "1.0 num Windows de 128 bits" do pedido sai
  daqui sozinho, sem tabela. Um motor que não serve numa plataforma não põe a
  pasta dele no path dela.
- **O quê:** fontes, como no Win32 (`$(PascalRAL)\...`), mais o path das
  dependências que valem naquela plataforma (mORMot2 no Linux64, com os
  estáticos de Linux).
- **Recibo** por plataforma; atualizar e voltar trocam as entradas de todas
  (`TirarCaminhosQueSumiram` já varre todas as subchaves; falta escrever).

**Pronto quando:** numa cópia do registro do Delphi 13, instalar a `dev` escreve
o Search Path nas plataformas instaladas (Win32, Win64, Android, Android64,
iOSDevice64, iOSSimARM64, Linux64, OSX64, OSXARM64) e **não** toca em
`iOSDevice32`, `iOSSimulator`, `OSX32` nem `Win64x`; desinstalar devolve a
cópia **idêntica**; com `lib\linux64` escondido (renomeado numa cópia da pasta
da IDE) o Linux64 fica de fora, e ao voltar a pasta uma segunda rodada só
escreve o path do Linux64; um fixture com o `PascalRAL.dproj` sem `Android` não escreve
nada em `Library\Android*`; e um projeto console com `uses RALServer,
RALIndyServer` compila as unidades com o `dcclinux64` usando só o Search Path
escrito (a ligação depende do SDK do Linux e não faz parte do teste).

### F18 — Só runtime *(pedido 8)*

- Opção "Instalar sem componentes na IDE (só runtime)" na tela de recursos, por
  IDE; `--so-runtime` na `ralcli`. Diferente do "somente library path": aqui os
  pacotes de runtime **são compilados** (quem compila com pacotes de runtime
  precisa do `.bpl`/`.dcp`), só não vão para a IDE.
- **Delphi 2.0:** pula todo `{$DESIGNONLY}` (os `...Dsgn`), compila o resto,
  nada em `Known Packages`, library path escrito.
- **Delphi 1.x — armadilha:** os motores exigem `PascalRALDsgn` (runtime+design,
  exige `designide`). "Só runtime" compila o `PascalRALDsgn` e **não o
  registra**, e o relatório avisa que um programa com pacotes de runtime vai
  precisar do `designide.bpl`, que não é redistribuível. É da 1.x e não tem
  conserto no instalador.
- **Lazarus:** só `--add-package-link` (o projeto do usuário passa a poder
  exigir os pacotes), sem `--add-package` e sem `--build-ide`. Os `...dsgn` não
  entram.
- **Detectar e trocar de modo:** o recibo grava o modo; `RALInst.Situacao` trata
  "com design → só runtime" (e o contrário) como "mesmos fontes, outros
  pacotes": tira da IDE ou registra, sem recompilar. Instalação só runtime feita
  à mão (sem `Known Packages`, só `$(PascalRAL)` e library path) passa a ser
  reconhecida pelo `RALInst.Existente`.
- O conjunto funcional da F14 em modo só runtime é núcleo + motor, sem design.

**Pronto quando:** Delphi 13 e Lazarus 4.9 em cópias: instalar só runtime não
mexe em `Known Packages` nem em `StaticAutoInstallPackages` e não reconstrói a
IDE; um projeto de teste com "Build with runtime packages" (Delphi) e um `.lpi`
que exige `indyral` (Lazarus) compilam; trocar para "com design" só registra
(nada recompila); e desfazer tudo devolve as cópias idênticas.

### F19 — Desinstalar e limpar *(pedido 9)*

- Depois de desinstalar (e depois de uma atualização), o instalador monta a
  lista do que **ele** baixou e **ninguém mais usa**: `<pasta>/PascalRAL/<versão>/`
  (com a marca `.ralinstaller.json`) e `<pasta>/dependencias/<nome>/<versão>/` de
  origem `instalada` que nenhum recibo vivo de nenhuma IDE cita; mais o cache de
  zips. Cada linha com o tamanho.
- **Confirmação** com a lista, **tudo marcado** (D-I4): o usuário desmarca o
  que quer manter. Dependência
  `encontrada` nunca aparece. Pasta sem a marca nunca é apagada (mesma regra da
  F8). Apagar usa `\\?\` (caminho longo, F7).
- O que foi apagado vai para o registro de desinstalação, sem como desfazer — a
  confirmação diz isso.
- `ralcli desinstalar --limpar` (com `--sim` não pergunta); `ralcli limpar`
  sozinho para a sobra de atualizações antigas.
- Library path: já sai de todas as plataformas; conferir com a F17 no ar.

**Pronto quando:** numa pasta de teste com a 1.1 e a `dev` instaladas em duas
IDEs (cópias), desinstalar uma lista só o que a outra não usa; desinstalar a
segunda lista tudo, apaga o confirmado e deixa uma dependência `encontrada`
intacta; a lista de uma pasta sem a marca vem vazia.

### F20 — O que falta das dependências *(pedido 10)*

- Ação `copiar-arquivo` no vocabulário das receitas (o que a F7 deixou), para as
  DLLs de runtime: libsagui, e brotli/ZSTD em Win64 e nos Delphi sem o `.obj`
  (revisão 2). Destino: `redist/<plataforma>` dentro da pasta de instalação, e o
  relatório diz que a DLL tem de ir junto do executável do usuário — o
  instalador não sabe onde ele fica.
- Dependências nas outras plataformas do Delphi (F17): `plataformas` por ação
  `libpath` na receita.
- O Indy: resolvido na F23 (o da IDE é trocado, onde é anterior ao 10.6.2 ou não
  existe).

**Pronto quando:** marcar `SaguiRAL` num Delphi 13 sem a libsagui (cópia do
registro) baixa a libsagui, põe as DLLs em `redist\win32` e `redist\win64`, e o
relatório diz onde; o plano de um Delphi com Linux64 mostra o mORMot2 também no
path do Linux64.

### F21 — Fechar e entregar *(todos)*

- O que a F13 deixou: links Lazarus com nome antigo, `RALVERSION` 2.0 no
  `Existente`, `tests/catalogo` com fixture 2.0, `tests/situacao` 1.x → 2.0 →
  1.x, a ordem do ramo `2.0` na lista, a página da wiki.
- **Chamar o migrador** no fim de uma rodada que foi "Atualizar", "Voltar" ou
  "Trocar" em alguma IDE: link "Atualizar os meus projetos para a <versão>", que
  abre a ferramenta do `PLANO_MIGRADOR.md` já com a versão de origem e a de
  destino (vêm do recibo). O binário do migrador sai no mesmo release do
  instalador (D-M1/D-M2 do `PLANO_MIGRADOR.md`).
- **A auto-atualização (F12) passa a trocar dois executáveis**: o instalador e o
  migrador vêm do mesmo release, com o `SHA256SUMS` cobrindo os dois. Mesma
  regra da F12 para cada um (baixar ao lado, conferir, renomear o antigo para
  `.old`); o migrador aberto não pode ser trocado — se estiver em execução, o
  instalador avisa e troca na próxima abertura. Versão nova do instalador sem o
  migrador deste sistema não conta como atualizada.
- Instalação real numa máquina limpa, com o dono; workflow de release rodado de
  verdade.

**Pronto quando:** o dono instala, troca pacotes, atualiza, volta e desinstala
numa máquina limpa (Delphi e Lazarus) pela tela, sem nenhuma IDE quebrada no
caminho, e o link do migrador abre com as versões certas.

### F22 — Pacotes por versão do Delphi (RAL 2.0) *(pedido de 12/11/2026)*

Pedido do dono (D2 do `PascalRAL-2.0/.agents/local/planos/PLANO_DPM.md`): a 2.0 passa a
ter um `.dpk`/`.dproj` por versão do Delphi, com o sufixo da IDE no nome da bpl
(`PascalRAL370.bpl` no 13), para duas IDEs de versões diferentes na mesma máquina não
brigarem pelo mesmo fonte, e para o DPM, que espera um projeto por versão; "precisa
incluir um plano de ajuste do instalador para que ele consiga identificar e controlar
isso corretamente". Só a 2.0: uma árvore 1.x continua como hoje. Anda **junto com a F1
do `PLANO_DPM`** (a reforma dos pacotes): os dois saem no mesmo release.

Como fica a árvore 2.0 (seção 1 do `PLANO_DPM`): `pkg/Delphi/D<versão>/<Categoria>/`,
pastas `D7`, `D2010`, `DXE`, `DXE2`…`DXE8`, `D100`…`D104`, `D110`, `D120`, `D130`
(o esquema `D$compilershortversion$` do DPM); cada `.dpk` com `{$LIBSUFFIX '<sufixo>'}`;
nome do pacote e do `.dcp` sem sufixo (`requires PascalRAL` não muda); saídas em
`compiled\D<versão>\<pacote>`. O número do sufixo (D2a do `PLANO_DPM`, decidida
pelo dono): o padrão da Embarcadero, como o do Indy, que é o `Sufixo` de
`DelphiProdutos` (`RALInst.IDE.pas:180-224`; D7 `70` … 13 `370`), sempre escrito no
`.dpk`, nunca `{$LIBSUFFIX AUTO}` (não funciona em todas as versões). O catálogo pode,
então, conferir o sufixo lido do `.dpk` contra o da IDE e recusar uma pasta trocada.

O que muda:
- **Catálogo** (`RALInst.Catalogo.pas:2`, `:465`, hoje `pkg/Delphi/**/*.dpk`): numa
  árvore com pastas `D<versão>`, ler só a da IDE (nome da pasta tirado de
  `DelphiProdutos`); a ordem e o grafo saem do `requires` daquela pasta. Uma IDE sem
  pasta (Delphi 2005-2009) é "sem pacotes para esta versão", com o motivo, não erro.
  `RALInst.Compatibilidade` e `RALInst.Motores` passam a perguntar à pasta da IDE.
- **Build** (`RALInst.Build.Delphi.pas:721-728`): o `{$LIBSUFFIX '<n>'}` já vira o nome
  da bpl; conferir que o `.dcp` sem sufixo e a bpl com sufixo saem nas pastas do
  instalador, não em `compiled\D<versão>` (o `-LE`/`-LN` da linha do `dcc32` vence o
  `.dproj`).
- **Registro e recibo**: `Known Packages` e `Known Packages x64` com a bpl sufixada; o
  recibo guarda o nome com sufixo; a desinstalação (F10/F19) remove o nome do recibo.
- **RAL que já está lá** (`RALInst.Existente.pas:147` já tira os dígitos do fim):
  reconhecer, na mesma IDE, a bpl da 2.0 sem sufixo (de antes da reforma) e a da 1.x, e
  tratar como "Atualizar"/"Trocar" (`RALInst.Situacao`): tirar dos `Known Packages` a
  bpl sem sufixo antes de registrar a nova, senão a IDE carrega as duas e recusa a
  segunda. Um pacote de terceiro com o mesmo nome e dígitos no fim (`ZCore290`) não
  pode ser confundido com o RAL: casar com a lista do catálogo, como hoje.
- **Herança 1.x → 2.0** (`RALInst.Heranca`): os herdeiros são nomes de pacote; a bpl
  com sufixo sai do nome do pacote mais o sufixo da IDE, então a tabela não muda, e o
  teste prova isso.
- **DPM**: aviso quando o RAL está no cache do DPM daquela IDE (o caminho a F0 do
  `PLANO_DPM` confirma), porque o RAL do instalador, registrado na IDE, e o do DPM,
  carregado por projeto, levam a mesma bpl: texto novo em `resourcestring`
  (`RALInst.Mensagens`) e entrada nos `.po`.
- **Testes** (`tests/`, sobre cópias do registro): `tests/catalogo` com uma árvore 2.0
  de três pastas (`DXE2`, `D120`, `D130`); `tests/situacao` 2.0 sem sufixo → 2.0 com
  sufixo → desinstalar, e 1.x → 2.0 com sufixo.

**Pronto quando:** na VM, com o RAL 2.0 reformado, o instalador instala no 12 e no 13
juntos (cada um da sua pasta, bpls `…290`/`…370`), as duas IDEs
abrem ao mesmo tempo com a paleta do RAL, uma atualização de cima de uma 2.0 sem sufixo
não deixa a bpl velha nos `Known Packages`, a desinstalação limpa as duas, e
`tests/catalogo` e `tests/situacao` passam.

### Decisões

Tomadas pelo dono (14/10/2026):

- **D-I1 — Mínimo de IDE: Delphi XE**, para todas as versões. É o piso por
  causa do Unicode. Um porte para o Delphi 7 está em estudo de viabilidade; por
  isso o código do RAL é escrito compatível com o D7 (sem generics, sem `var`
  inline, sem string multilinha, sem nada que só as versões novas aceitam). No
  instalador: o mínimo é dado do manifesto, não código (F15), para que um RAL
  que um dia suporte o D7 só mude a regra.
- **D-I5 — Versão não verificada numa IDE: deixa instalar**, com o rótulo "não
  verificada nesta IDE"; só o sabido quebrado é bloqueado. A F14 garante que uma
  falha não muda nada. Os testes são por amostragem — XE2 (muito velha),
  Delphi 13 (muito nova) e uma no meio —, e a varredura da F16 segue esse
  desenho, sorteando a do meio.
- **D-I2 — Delphi XE (e as que faltam aqui).** Não depende da comunidade: quem
  acha que não funciona apaga o pacote e não reporta. O dono vai montar um
  ambiente de testes com todas as versões do Delphi (o jeito ainda em estudo).
  Até lá o XE fica "não verificado"; a varredura (F16) é feita para rodar
  naquele ambiente.
- **D-I3 — Outras plataformas: só o library path**, sem compilar. O usuário
  configura o SDK quando quiser, depois de instalar. E prever a IDE sem a
  plataforma instalada (do 11 em diante dá para não instalar plataformas): F17,
  com o critério `lib\` + compilador, conferido nesta máquina.
- **D-I4 — Limpeza: tudo marcado**; o usuário desmarca o que quer manter (F19).

Abertas: nenhuma.

### Estado

**13/10/2026:** só o plano. Nada desta seção foi implementado.
**14/10/2026:** todas as decisões respondidas (D-I1 a D-I5); F15, F16, F17, F19
e F21 ajustadas. Próximo passo: F14.
**18/10/2026 (sem commit):** F14 a F21 implementadas; `ralcli` e
`RALInstaller.lpi` compilam com `lazbuild -B`; todas as ferramentas de `tests/`
compilam (FPC 3.2.3). Peças novas: `RALInst.Promocao` (preparo, `.anterior`,
desfazer), `RALInst.Limpeza`, `RALInst.Verificadas` (+ `manifesto/verificadas.json`,
falha vira bloqueio), `RALInst.Migrador`, `RALInst.Tela.Limpeza`; manifesto com
`bloqueios` e `ral-min`/`ral-max` (mínimo XE, FPC 3.2.0, 1.1 fora do XE2 como
dado); `fpc-variante`; receitas `libsagui`, `brotli`, `zstd` (`copiar-arquivo`,
`fonte.codigo: false`, `{versao}` no asset, `plataformas` no `libpath`); Unleashed
reconhecido; BDS acima de 37.0 entra como "mais novo"; Lazarus: pacote externo
ausente fica de fora (não é mais aviso); `ralcli`: `--so-runtime`, `limpar`,
`desinstalar --limpar`, código de saída 3, versões agrupadas, acentuação UTF-8
corrigida, `desinstalar --desfazer` aceito; tela: Avançar apaga com o motivo,
IDE abaixo do mínimo não marca, "outras versões", verificada/não verificada,
"só runtime", limpeza após desinstalar, link do migrador. Auto-atualização troca
instalador e migrador; **release sem o migrador deste sistema não conta como
versão nova** (até existir `migrador/`, a auto-atualização não oferece release).
Workflow publica o migrador quando houver. Wiki: página `instalador`.
Testes: `catalogo` (fixture 2.0), `compatibilidade` (F15/F16/F20),
`atualizacao` (31, migrador), `traducao`, `situacao`, `recibos` passam;
`tests/fechamento` (cópias de registro/configuração, Delphi 13 + Lazarus 4.9):
F14 Delphi 14/14, F14 Lazarus 7/7, F15 4/4, F16 4/4, F17 tudo ok; F18 Delphi
achou dois defeitos (corrigidos depois: só runtime agora compila Win64 na IDE
de 64 bits; o teste do programa com pacotes listava pouco no `-LU`).
**19/10/2026 (sem commit):** F18 Delphi 9/9, F18 Lazarus 7/7, F19 tudo ok,
F20 7/7, F21 9/9. Defeitos achados e corrigidos: o plano só baixava as
dependências dos pacotes marcados, não as dos que a IDE já tinha nem as dos
herdeiros 2.0 (`TRodada.PacotesDaIDE`, usada também pelo `SemMotor`); o `.obj`
do brotli só era procurado ao lado das unidades do pacote, e na 2.0 o
`brotlilib.pas` vem pelo path (`MontarObjetos` olha também as pastas de busca);
a receita `libsagui` não casava com o zip, que traz `libsagui-<versão>/bin/`. O
zip do brotli é plano e o do zstd tem uma pasta por cima, como as receitas
dizem. F18 Lazarus: "não mexe em `StaticAutoInstallPackages`" vale para o que
entra; se a IDE tinha o RAL de outra pasta, trocar de fontes tira esses pacotes
(os links deles saem junto), e o teste confere que nada entra. Rodada inteira
de `tests/fechamento` depois das correções: 99 conferências, nenhuma falha.
Falta: rodar a `tests/varredura` (amostra e `--todas` no ambiente do dono) para
encher `verificadas.json`; instalação real numa máquina limpa pela tela; o
migrador (PLANO_MIGRADOR). (O Indy no Delphi, que faltava aqui, é a F23.)
**24/10/2026 (sem commit):** conferido no Linux (FPC 3.2.3 / Lazarus 4.6).
`RALInstaller` (Linux64) e `ralcli` compilam com `lazbuild -B`. `catalogo`, `compatibilidade`,
`recibos`, `traducao`, `situacao` (40/40) e `atualizacao` passam.
- Corrigido: os `Resource_*` do `RALInstaller.lpi` e do `ralcli.lpi` usavam `\`, e o
  release Linux/macOS saía sem imagens, `.po`, receitas e manifesto. Agora usam `/`.
- Corrigido: `tests/atualizacao` esperava que o migrador aberto não pudesse ser trocado.
  Isso só vale no Windows; fora dele a troca é imediata, e o teste confere isso. Antes, o
  job Linux do workflow falhava.
- O migrador está fechado no que esta máquina prova (ver o `PLANO_MIGRADOR.md`, 24/10).
- O resto da "Falta" de 19/10 continua: varredura no ambiente do dono, instalação real
  numa máquina limpa e o Indy no Delphi.

**22-23/11/2026 (B12i do PLANO_EXECUCAO, na 2.0 final).**
- Receita `crosssocket` (variável `$(crosssocket)` + library path, embutida no instalador e no
  `ralcli`) e, no manifesto, os pisos XSocketRAL (Delphi 11), advancedhttpral (FPC 3.3.1) e
  RALClientLiveBindingsPackage (XE3) (`5bc9d398`). `manifesto/verificadas.json` passou a ser
  versionado: o `.lpi` o embutia e um clone limpo não compilava (`56b14228`).
- Conferido contra a 2.0 real: `catalogo` lê 85 pacotes Lazarus e 89 Delphi, sem ciclo; a tabela de
  `RALInst.Heranca` bate com os nomes finais; os modelos do `ralcli novo` compilam no Lazarus 5.0L e
  no Delphi 13, e o servidor gerado responde às rotas (ping, health, metrics, CRUD).
- A janela do instalador ganhou a interface `IJanelaModelo`, que o migrador usa para rodar sobre o
  mesmo `TTelaModelo`, e o `--capturar=<pasta>` (`RALInst.Tela.Captura`); a caixa "só runtime" estava
  em português no en-US e no es-ES (`2f8edd45`).
- Falta: receita `nghttp2` (binários da A6 do `PLANO_AMBIENTE`); `advancedhttp` fica sem receita (o
  pacote é experimental e fora do grupo; a biblioteca vem pela macro `$(AdvancedHTTPServer)` ou pela
  variável `ADVANCEDHTTPSERVER`, RAL `5887442`); `tests/fechamento` contra a 2.0 final; o fluxo pela
  tela da VM.

**03/12/2026 (separação dos branches).**
- O migrador saiu deste branch: `migrador/`, o `PLANO_MIGRADOR.md` e os `MIGRADOR_*.md` vivem agora
  no branch `migrator` (checkout `PascalRAL-migrador`), que leva a sua própria cópia das units de
  `src/classes` e `src/telas` que o migrador usa (`RALInst.IDE*`, `Catalogo`, `Fontes`, `Traducao`,
  `Tela.Modelo`, `Tela.Idioma`...). Mudança numa dessas units vale para os dois branches: leve-a
  aos dois à mão.
- Aqui fica só o lado do instalador: `RALInst.Migrador` (abre o migrador), a auto-atualização que
  troca os dois executáveis e o link do F21. O workflow `instalador.yml` faz checkout do branch
  `migrator` em `_migrador/` para compilar o `ralmigrator_*` e a `ralmigra_*` do mesmo release; os
  testes e o apidiff do migrador saíram daqui para o workflow do branch `migrator`.

**04/12/2026 (F22, sem commit).**
- Feita a F22 sobre o RAL 2.0 reformado (`PLANO_DPM` F1, RAL `d14106c7`). `RALInst.IDE`:
  `ProdutoDaIDE`, `PastaPacotesDelphi`/`PastaPacotesDaIDE` (`D130`, `DXE2`...) e
  `CompiladorDPM` (`delphi13.0`, `delphixe2`). `RALInst.Catalogo`: uma árvore com pastas
  `pkg/Delphi/D<versão>` é `PorVersao`; sem pedido lê a mais nova, e `ParaIDE(IDE)` dá o
  subcatálogo da pasta daquela IDE (mesma origem, sem dono); `.dpk` com `{$LIBSUFFIX}` diferente
  do da pasta é recusado (`emCatalogoSufixoTrocado`); uma árvore 1.x continua lendo
  `pkg/Delphi` inteiro. `Compatibilidade` e `Motores` perguntam à pasta da IDE: IDE sem pasta
  ou pacote que não existe nela fica de fora com o motivo (`cmMotivoSemPastaVersao`,
  `cmMotivoSemPastaDelphi`, `cmMotivoSemPacoteNaVersao`), não erro.
- `RALInst.Instalar.Delphi`: compila da pasta da IDE, os `.dcu` em `compiled\D<versão>\<plataforma>`
  (`RALInst.Build.Delphi`), a bpl com sufixo e o `.dcp` sem sufixo nas pastas do instalador; o
  plano diz a pasta (`cmPlanoPastaVersao`) e o recibo a guarda (`pasta-pacotes`). Antes de
  registrar, os `Known Packages` (e `x64`) de um pacote mantido cujo arquivo de bpl difere (sem
  sufixo, de antes da reforma, ou da 1.x) saem (`RALInst.Situacao.BplsTrocados`, mensagem
  `cmSaiBplTrocado`); terceiros com dígitos no fim (`ZCore290`) ficam, porque o casamento é pela
  lista do catálogo. DPM: `RALInst.Existente.RALNoCacheDPM` procura
  `OpenSourceCommunityBrasil.PascalRAL*` em `DPMPACKAGECACHE`, no `packageCacheLocation` do
  `dpm.config.yaml` ou em `%APPDATA%\.dpm\package_cache`, pasta `delphi<ver>`; o aviso
  (`wmRALNoDPM`) sai no plano e no relatório, sem marcar a IDE como erro.
- 8 textos novos em `RALInst.Mensagens`, com entrada nos três `.po` (en-US e es-ES traduzidos).
  As units compartilhadas mudadas (`RALInst.IDE`, `Catalogo`, `Build.Delphi`, `Mensagens`) e as
  entradas dos `.po` foram levadas iguais ao `PascalRAL-migrador` (sem commit lá também).
- Provado: no Linux (Lazarus 5.0L), `tests/catalogo` (árvore `DXE2`/`D120`/`D130`, sufixo trocado,
  motivos), `motores` (as 16 pastas da 2.0 real carregam; herdeiro com sufixo volta ao nome),
  `situacao` (59/59, `BplsTrocados`, cache do DPM), `compatibilidade`, `recibos`, `traducao`,
  `atualizacao`, `existente`; `ralcli` e `RALInstaller` com `lazbuild -B` no Linux e na VM; o
  migrador passa os 14 testes e `ralmigra`/`ralmigrator` compilam no Linux e na VM.
  `tests/fechamento --cenarios=f22` (novo, roda sem Delphi registrado: chaves sintéticas em
  `HKCU\Software\RALInstaller-Teste-F`, cópia da árvore, cache do DPM falso) na VM: 12 e 13 na
  mesma rodada, cada um da sua pasta, `PascalRALDsgn290`/`370`, `IndyRAL`, `XSocketRAL` (CnPack e
  CrossSocket das receitas) Win32 e Win64, as bpl sem sufixo e a da 1.x fora dos `Known Packages`,
  o Zeos intacto, aviso do DPM só no 13; desfazer devolve a chave ao que era.
- Falta: com o dono, as duas IDEs abertas ao mesmo tempo com a paleta do RAL (carga real das bpl
  pela IDE) e a desinstalação pela tela; o `tests/fechamento` completo contra a 2.0 final.

### F23 — Indy antigo do Delphi *(pedido de 30/12/2026)*

**Pedido do dono:** "o Instalador deve atualizar o Indy nas versões em que ele não
esteja na versão compatível se o usuário optar por instalar o IndyRAL".

**Troca total (mesmo dia).** A primeira versão punha o novo ao lado do antigo. O dono
recusou: a equipe do Indy não recomenda, e duas versões na mesma IDE dão ambiguidade e erro
em runtime. O Indy da IDE passou a ser trocado por inteiro.

**Quais Delphi** (`IdVers.inc` de cada um): XE2 10.5.8.0 e XE5 10.6.0.5040 trocam; 10
Seattle 10.6.2.5311, Berlin 10.6.2.5341, Tokyo/Rio 10.6.2.5366, 10.4 a 12 10.6.2 e 13
10.6.3.11 ficam com o deles. A decisão é pela versão lida no disco, não por uma lista. Vale
do XE em diante: a IDE do 2010 não aceita a troca, e o 7 fica para depois.

**Desenho.**
- receita `indy.json`: `minimo`, a ação `substituir-pacotes` (`plataformas`,
  `tirar-da-ide`, `menos`, `recompilar-da-ide`) e `libpath` com `inicio`; tag testada
  `Indy-10.6.3.15`. Os `.dpk` são gerados com os nomes da IDE, no `.dcp` e no `.bpl`;
- tudo compila no preparo com a IDE intacta. Só então os arquivos antigos são **movidos**
  para `<IDE>\RALInstaller-guardado\Indy` (`RALInst.GuardaIDE`), com a lista gravada antes
  do primeiro (`em-andamento.json`, que vira `guardados.json` no fim). Falhou: voltam. Caiu
  no meio: a rodada seguinte os devolve antes de começar. O recibo (`guardado`) os devolve
  na desinstalação, sem sobrescrever o que reapareceu;
- antes de tocar em qualquer coisa: IDE fechada e escrita na pasta dela
  (`PastaSemPermissao`); sem isso, recusa e diz para executar como administrador;
- `idoc` e `idispids` não são do Indy e ficam;
- só win32, win64 e osx32: no iOS e no Android do XE5 o Indy novo não compila (`IdNTLM`) e
  cada um segue com o da IDE;
- units da IDE que usam o Indy e têm fonte (`IPPeer*`, `IndyPeerImpl`, `IndySockTransport`,
  `SockApp*`, `DSAzure`, `MetropolisUI.Tile`): o `.dcu` sai e uma **cópia** do fonte vai para
  o fim do library path. A pasta `source` da IDE não entra: um build recompilaria tudo dela;
- do XE3 em diante, `IndyIP*` e `dclIPIndyImpl` são recompilados do fonte da IDE. Os
  pacotes sem conserto (`dclWindowsAzureManagement`, `dclMetropolisUILiveTile`; no XE2,
  `dclIPIndyImpl`), achados pela tabela de imports (`RALInst.ImportsPE`), vão para
  `Disabled Packages`. Componente do usuário também, com aviso próprio;
- pacote de `Known IDE Packages` que dependa do antigo: não troca, com o motivo;
- outra cópia dos `.bpl` do Indy no PATH ou no System32 é avisada;
- IDE reparada (arquivos antigos de volta): a rodada seguinte refaz a troca
  (`TrocaVoltou`), sem desligar os componentes já recompilados;
- Só o `requires` ou o próprio `IndyRAL` (`pacotes-ral`) disparam a troca. Na 1.2.1 o
  `IndyRAL.dpk` não declara o Indy, e o `.dproj` do `RALDBFireDACObjects` o cita sem usar.

**Estado (30/12/2026): feito.** Provado na VM sobre cópias completas das pastas do XE2 e do
XE5 e do registro, com o RAL 2.0 e o 1.2.1, Win32 e Win64: a troca tira 1962 e 2037
arquivos; desinstalar os devolve idênticos (nome, tamanho e data); arquivo preso no
meio da troca, queda no meio, pasta sem permissão e IDE aberta deixam a IDE como estava; só
runtime, só library path, IDE sem Indy nenhum e IDE reparada também passam. Um programa que
imita a IDE carrega os mesmos pacotes registrados antes e depois, com um `IndySystem` só.
No XE5, REST, DataSnap, SOAP, Azure e SockApp compilam com o novo. `tests/compatibilidade
--testes` cobre a receita e a guarda.

**Limites e falta:** XE, XE3, XE4 e XE6 a XE8 não testados (não há nesta máquina), nem a IDE
de verdade aberta com a tela. No XE2 não compilam `IndyPeerImpl`, `SockAppNotify` e `DSAzure`
(o fonte da IDE não acompanha; documentado na wiki). Os outros usuários do Windows ficam com
o registro apontando para o antigo. C++Builder (`.hpp`, `.lib`) não é coberto. O `IndyRAL`
tirado sozinho, com o RAL ficando, deixa o Indy novo; o antigo volta quando o RAL é
desinstalado.

### F24 — Falhas falsas e dependência só de Win32 *(pedido de 30/12/2026)*

**Pedido do dono:** um usuário instalou a 2.0-RC2 num Delphi 13 e recebeu erros; achar a
causa, corrigir e provar numa "máquina limpa" (só o Delphi), com a RC2 e com a `dev`.

**Causas** (três logs do usuário, só em Win64):
1. `KwikRAL` e `OkHttpRAL` (Android) não habilitavam win64 no `.dproj`. **É defeito, não o
   esperado** (o dono corrigiu a primeira leitura em 31/12): Win32 e Win64 de um pacote são
   também a IDE de 32 e a de 64 bits, e o que vai para a paleta precisa das duas. Sendo um
   deles o único motor escolhido, a rodada inteira se desfazia ("nenhum motor compilou").
2. `RALDBZeosPackage`: `E2202 ZComponent`. O Zeos do usuário só tinha o `.dcp` de Win32, e a
   receita o dava por instalado olhando só essa plataforma. O `RALDBZeosDsgn` caía junto.
3. A mensagem final mandava ver "linhas ERRO" que não existiam.

A IDE de 64 bits (Delphi 12+) põe win64 sozinha, mesmo com `--so-runtime`.

**Desenho.**
- `CompletarPlataformas`: dependência já instalada sem `.dcp` numa plataforma pedida é
  compilada nela dos fontes que a IDE já usa (`RaizInstalada`), tudo ou nada. Sem fontes,
  só os pacotes que a usam ficam fora daquela plataforma, com aviso e sem erro. O plano diz
  qual dos dois casos;
- `EstadoResultado`: `ok`, `aguarda` (faltou a dependência; a próxima rodada tenta de novo),
  `pulado` (o `.dproj` não habilita) e `falhou`. Só o último é FALHA;
- `AnotarFalha` diz a plataforma e a causa certa; dependente de quem falhou aponta para ele;
- `ralcli` não extraía zip com nomes chineses (CnPack, Delphi-Cross-Socket): faltava a
  página de código dos nomes de arquivo;
- `.dproj` do `KwikRAL` e do `OkHttpRAL` com Win64 do XE5 ao 13 (`PascalRAL-dev`);
- numa IDE de 64 bits, pacote instalável que o `.dproj` só habilita em Win32 é compilado em
  Win64 mesmo assim (cobre a RC2 já publicada); se não compilar, fica como pulado;
- Win32 completo e Win64 só sem motor: a IDE de 32 bits fica instalada, com aviso
  (`wmSemMotorNaIDE64`, `NucleoCompleto`). Núcleo ou design que falhe no Win64 ainda desfaz;
- `tests/instalar/instalar_delphi --maquina-limpa=<pasta>`: cópia do registro sem nada além
  da IDE, e pasta pública própria.

**Estado (31/12/2026): feito, na 1.1.1.** Provado na VM com `--maquina-limpa` no Delphi 13, Win32
e Win64. O instalador anterior repete as três falhas do usuário com o Zeos sem os arquivos de
Win64; o corrigido compila esse Win64 e termina com saída 0, e sem os fontes do Zeos só avisa.
Instalação completa sem falha: 2.0-RC2 (76 pacotes de runtime), `dev` `a365b5f` (93, com os de
design) e 1.2.1 (runtime). `tests/` catalogo, compatibilidade, recibos, traducao, situacao,
atualizacao e falhas passam no Linux.

IDE de 64 bits (Delphi 13, só o `KwikRAL` de motor): o instalador anterior desfazia tudo; o
corrigido registra nas duas IDEs, com a RC2 e com a `dev`, e com um erro forçado no Win64
mantém a de 32 bits. `KwikRAL` e `OkHttpRAL` compilam em Win64 também no XE5, 11 e 12.
O `ZComponentDesign`, que o Zeos só habilita em Win32, também entra na IDE de 64 bits.

Junto, para o release: a tag passou a `installer-vX.Y.Z` (pedido do dono de 31/12), e
`RALInst.Tela.Dicas` voltou a compilar no Lazarus 4, que o workflow usa (`stable` = 4.4). Janela
e migrador compilados no Windows com o 4.4.

**Prova pela janela, com a IDE de verdade (31/12/2026, VM).** O dono perguntou se a instalação
estava mesmo garantida; a rodada pela janela, abrindo a IDE e compilando um projeto, achou o que
as cópias do registro não mostravam:

1. componentes cinza em projeto Win64: a paleta lê o RCDATA `PLATFORMTARGETS` da `.bpl`, que a
   IDE grava ao compilar e o `.res` gerado aqui não trazia. `GarantirRes` agora o escreve, das
   plataformas do `.dproj` (`MascaraPlataformas`), e refaz o `.res` vazio das versões ≤ 1.1.0;
2. `TRALDBFDMemTable` fora da IDE de 64 bits: `procedure register` minúsculo na unit (no Win64 o
   nome exportado diferencia maiúsculas). Corrigido no `PascalRAL-dev`; a RC2 publicada continua
   com o defeito;
3. desinstalar com a lista na 1.2.1 deixava registrados, sem arquivo, 73 pacotes da 2.0 postos à
   mão: `NOMES_2X` em `RALInst.Heranca`, e os nomes são colhidos antes de desfazer os recibos;
4. projeto com RAL não compilava na IDE de 64 bits: ela lê `Environment Variables x64`;
5. trocar a versão na lista desmarcava o que já estava instalado (`ReaproveitarEscolha`);
6. sem cota na API do GitHub (3 pedidos por dependência; esgota em duas ou três tentativas), a
   instalação perdia Indy e Zeos: `ListarRefs` (git `info/refs`) responde primeiro onde basta e
   serve de reserva, com `ReleaseDaPagina` e `SubmoduloDaPagina`;
7. no Lazarus, desinstalar reconstruía a IDE duas vezes, a primeira com o RAL manual antigo de
   volta; um link quebrado dele dava "terminou com erros". Agora é uma reconstrução, no fim
   (`APendente` em `DesinstalarIDE`);
8. no FPC 3.3.1, o `--build-ide` não achava a `libbrotli.a` e a instalação inteira era desfeita
   (o mesmo vale para o Lazarus de 32 bits, que também liga a biblioteca estática).
   `CulpadosDoLink` agora chega ao pacote pelo `$LINKLIB` da unit dele, e só o Brotli fica fora
   da IDE. No `PascalRAL-dev` o `.lpk` passou a dizer aos projetos onde está a biblioteca, o que
   resolve o Win32. No Win64 com FPC 3.3.1 a própria `libbrotli.a` foi compilada para DLL
   (`__imp_*`) e não liga em projeto nenhum: depende do submódulo `pascal_brotli`.

Junto: instalação no Delphi feita pela 1.1.0 ou anterior (recibo sem `versao-instalador`) é
refeita em vez de "nada a fazer"; FPC configurado que não existe no disco tem causa própria; o
convite para migrar projetos só aparece quando a instalação deu certo.

| IDE | instalado pela janela | IDE aberta, projeto compilado | desinstalado |
| --- | --- | --- | --- |
| Delphi 13, 32 e 64 bits | 2.0-RC2, `dev`, 1.2.1 | as três, nas duas IDEs | sim |
| Lazarus 4.4 limpo | 2.0-RC2 | sim | sim |
| Lazarus 5.0, com RAL manual | `dev` | sim | sim (achou o defeito 7) |
| Lazarus 4.8, com RAL manual | 2.0-RC2 | sim | sim |
| Lazarus 3.0 limpo (FPC 3.2.2) | `dev` | sim | sim |
| Lazarus 4.99 limpo (FPC 3.3.1) | `dev` | sim | sim (achou o defeito 8) |
| Lazarus 4.4 limpo | 1.2.1 | sim | sim |

No 4.99, o `AdvancedHTTPRAL` ficou de fora porque aquele FPC 3.3.1 é anterior ao
`AdvancedHTTPServer`.

**Não provado:** outros Delphi além do 13 pela janela (as demais IDEs da máquina são cópias de
pasta), o Lazarus de 32 bits (só o projeto Win32
com Brotli foi compilado), o Lazarus 2.2.6 e o workflow com uma tag real.

## Ajustes de usabilidade (08/12)

Teste de usabilidade do dono no Linux; onze itens corrigidos (nada testado no Windows ainda).

1. Arrastar a janela pelo banner: usa `Mouse.CursorPos` (coordenadas de tela) em vez do X/Y do evento, que anda junto com a janela (`RALInst.Tela.Modelo`).
2. Botão "X": `Close` + `Application.Terminate`; o destrutor da `TelaPrincipal` não espera mais a thread da rede.
3. Ícone do Lazarus na lista de IDEs: recurso `LAZARUSICON` embutido, `GetResourceGraphic` em `RALInst.Tela.Temas`, usado em `RALInst.Tela.Instalacao`.
4. Texto "o Delphi só existe no Windows" removido (`cmDelphiSoNoWindows` e os `.po`).
5. `HintHidePause = 30000` no `FormCreate` da `TelaPrincipal`.
6. Labels da tela de recursos realinhados (`RALInst.Tela.Recursos.lfm`: `lbDestino` com `WordWrap`, árvore menor); o rótulo do `TLabeledEdit` agora também recebe a cor do tema (estava ilegível no tema claro).
7. Descrições dos pacotes traduzidas: `RALInst.Descricoes` + `manifesto/descricoes.json` (recurso `DESCRICOES`; um `descricoes.json` ao lado do exe complementa).
8. Só runtime: os pacotes de design/assistentes saem da árvore e de `Escolha.Pacotes` (`SoDesignNoRuntime`).
9. `receitas/brotli.json` ganhou o bloco `lazarus` (como o zstd): o brotli é baixado em vez de aparecer "FALTA brotli".
10. "Próximo" só libera com o mínimo marcado; o link "Desinstalar o RAL destas IDEs" só aparece com nenhum recurso marcado.
11. Downloads (cache de zips/API e "preparo") em `temp/` ao lado do executável (`PastaTempInstalador`, com fallback para a pasta de dados; `temp/` no `.gitignore`).

Provado (Linux, Lazarus 5.0 / FPC 3.2.3): `RALInstaller.lpi` e `cli/ralcli.lpi` compilam; `tests/` traducao, catalogo, existente, situacao e atualizacao passam; `DescricaoLocalizada('PascalRAL | Core')` devolve `PascalRAL | Núcleo` em pt-BR (pelo `descricoes.json`); `--capturar` gerou as páginas e os labels da tela de recursos ficam alinhados; `ralcli plano --so-runtime` contra a 2.0 não lista pacotes de design ("fica de fora: ... só de design") e o brotli sai como "instalar de .../dependencias/brotli/...".
Não provado: arrastar e fechar com mouse real (a captura não gera eventos), hints, o fluxo completo no Windows, o download real do brotli.

## Execução em thread e máscara de espera (08/12)

O dono viu "processo não está respondendo" ao clicar em Próximo (plano) e em Instalar (rodada). Agora nenhum dos dois roda na thread principal.

- `RALInst.Tela.Espera` (`TMascaraEspera`): controle com janela própria sobre a página, abaixo do banner (o X continua alcançável): retrato escurecido da janela (`GetFormImage`, escurecido pixel a pixel; se o widgetset entregar preto, cinza pontilhado), caixa "Calculando o plano..." com spinner por `TTimer`. Engole cliques e teclado (`ntPages.Enabled := False`). `TelaPrincipal.Esperar/FimEspera`.
- `RALInst.Tela.Fila` (`LinhaNoMemo`): log da thread de trabalho entra numa lista com trava e um `TThread.Queue` despeja em lote no memo; na thread principal escreve direto. `TIDETela.LogarLinha` e `TTelaInstalar.LogarLinha` usam isso; `Application.ProcessMessages`/`AoEsperarProcesso` saíram do caminho da rodada.
- A thread nunca lê controle: `TelaPrincipal.CongelarEscolhas` (thread principal) tira `Escolha`, `Versao` e a lista de IDEs marcadas (`TTelaRecursos.Congelar`, `TTelaVersoesIDE.Congelar`) e `DescongelarEscolhas` devolve ao normal quando a tarefa acaba. `PlanejarDependencias` perdeu o `Screen.Cursor`.
- `TTelaInstalar`: `MostrarPlano`, `Executar`, `lbDesinstalarClick` e `lbReinstalarClick` criam um `TTarefa`; o `AoTerminar` (thread principal) preenche memo e botões. Erro na thread vai para o memo e a tela é liberada (a máscara nunca fica presa). Durante o trabalho `Bloquear` desliga Anterior, Próximo e os links; `mLogInstall` já era somente leitura.
- X durante o trabalho: `PodeFecharAgora` (em `RALInst.Tela.Modelo`) pergunta "Fechar mesmo assim?"; sim = `Halt(1)` (a thread e o processo filho não são esperados).

Provado (Linux, Xephyr): plano com `Sleep(8000)` temporário: máscara aparece, spinner anda (a janela segue respondendo) e a página volta com os botões; rodada simulada de 30 linhas: o memo enche em tempo real com Anterior/Próximo apagados e eles voltam no fim, com o log salvo. `RALInstaller.lpi` e `cli/ralcli.lpi` compilam; traducao, catalogo, existente, situacao e atualizacao passam.
Não provado: rodada real (lazbuild/dcc), o download real, a pergunta de fechar durante o trabalho, o Windows, e se a imagem escurecida (em vez do cinza pontilhado) sai no GTK3/Wayland do dono.

## Tudo ao lado do executável

Pedido do dono (09/12/2026): nada do instalador se espalha pela máquina; tudo que ele grava fica numa subpasta de onde ele está.

- `PastaDadosInstalador` = `<pasta do exe>/dados/` (persistente): `recibos/`, `logs/` (instalação, `atualizacao.log`, `instalador.log`), `pastas-ide.txt`, `verificadas.json`, `receitas/` do usuário.
- `PastaTempInstalador` = `<pasta do exe>/temp/` (descartável): `api/` e `zip/` (cache), `preparo/` (rodadas, cópia da configuração do Lazarus do "compilar numa cópia"), exe baixado da auto-atualização e o migrador.
- `RALINSTALADOR_DADOS=<pasta>` troca a raiz (`dados/` e `temp/` dentro dela): usada pelos testes (`tests/rodar.sh` cria uma pasta descartável) e pela CI.
- Pasta do exe sem permissão de gravação: volta ao local antigo (`~/.config/RALInstaller`) e `AvisoPastaDados` registra o aviso uma vez em `dados/logs/instalador.log`.
- Migração única: se `dados/` ainda não existe e a pasta antiga existe, COPIA (não apaga) `recibos/`, `verificadas.json` e `pastas-ide.txt`, e registra uma linha. Não roda com `RALINSTALADOR_DADOS`.
- Fica onde está de propósito, por ser o produto: configuração da IDE (Lazarus `environmentoptions`/`packagelinks`, registro do Delphi), a pasta de instalação do RAL escolhida (padrão `~/RAL`) e as DLLs redistribuíveis. O instalador só LÊ `%APPDATA%\.dpm`, `GITHUB_TOKEN` etc.
- `.gitignore`: `/dados/`, `/temp/`, `cli/dados/`, `cli/temp/`.
- Migrador: tem cópia manual de `RALInst.Processo` e `PrefixoPO`; precisa copiar `DefinirPastas`, `PastaGravavel`, `CopiarArquivo(s)`, `MigrarDadosAntigos`, `PastaDadosInstalador`, `AvisoPastaDados`, `PastaTempInstalador`, `RegistrarNoLogInstalador` e as 2 mensagens `emDadosMigrados`/`emPastaDadosUsuario` (+ `.po`).

Provado (Linux): `ralcli ides/plano/recibos/versoes` rodados de `/tmp/ralinst-teste/ralinstaller-x86_64-linux` criam só `dados/` e `temp/` ali; `find -newer` em `~/.config/RALInstaller` não achou nada novo; a migração copiou `pastas-ide.txt` (igual ao original, que ficou). Compilam `RALInstaller.lpi` e `cli/ralcli.lpi`; passam traducao, catalogo, existente, situacao, atualizacao, recibos e desinstalar (com `tests/rodar.sh`).
Não provado: Windows, a GUI exibindo o aviso/migração no log, rodada real.

## Falha de link da IDE e resumo de falhas

Pedido do dono (09/12/2026): numa IDE Lazarus 5.0.2 limpa, com tudo marcado, a instalação falhou e o log não dizia qual era o problema. Duas causas reais no log: (A) o `--build-ide` falhou no link com `undefined reference` a `apr_*`/`ap_*` (WebBrokerRAL liga `custapache24`/`httpd24`, bibliotecas do Apache que a IDE não tem); (B) SynopseRAL ficou de fora: `RALSynopseServer.pas(518) Identifier not found fInternalFlags`, porque o mORMot2 baixado era o `master`, que mudou isso em 02/12/2026 (a64a7f9de).

- **Regra "sem-ide"** (`manifesto/ral.json`, seção de topo; `TManifesto.SemIDE`, `TCompatibilidade.MotivoSemIDE`): pacote + motivo (+ `ral-min`/`ral-max` e condições). Só vale para Lazarus. O pacote compila na cópia da configuração e é registrado (link), mas não entra na lista de instalados da IDE; o plano diz "só registrar (<motivo>)". Hoje: WebBrokerRAL. Os demais candidatos (cgiral, fastcgiral, scgiral, uwsgiral, msquicral, nghttp2ral, saguiral) não ligam bibliotecas que falhem no link da IDE e ficam como estão; entram na lista se um dia falharem.
- **Rede de segurança** (`RALInst.Falhas`, `TInstalacaoLazarus.RefazerSemCulpados`): se o `--build-ide` falha no link, acha os culpados (pelo caminho `compiled/lazarus/<cpu-os>/<pacote>/` ou pela unit via catálogo; um sufixo `_FPC` é ignorado), soma quem exige um culpado, tira da lista de instalados e refaz só o `--build-ide`. Deu certo: aviso, os culpados ficam só registrados e a instalação segue. Não deu: a configuração volta ao que era.
- **Bloco de falhas** no fim do log, antes do resumo: `FALHA: <o quê> — CAUSA: <frase> — O QUE FAZER: <ação>` + a primeira linha de erro. Cobre erro de compilação de pacote (com a dependência baixada nomeada como provável incompatível), reconstrução da IDE e falha de link. Delphi usa o mesmo bloco com texto genérico.
- **Ruído só no arquivo de log:** `Hint:`/`Note:`/`Info:`, "Registering package link", contadores `(NNNN)` e avisos dentro das pastas das IDEs vão só para o arquivo; o memo mostra uma linha "(N linhas ... só no arquivo)". `Error`/`Fatal` nunca são ruído.
- **mORMot2 fixado**: regra `ral-min: 2.0.0` no manifesto aponta para o commit `2424e43f` (último compatível, 01/12/2026), antes da regra `master`. `RegrasDependencia` agora respeita `ral-min`/`ral-max` (sem versão do RAL conhecida a regra com faixa não vale). Quando o RAL acompanhar o mORMot2 novo, a faixa ganha `ral-max` e entra uma regra nova.
- Mensagens novas em `RALInst.Mensagens`/`Tela.Mensagens`, com os 3 `.po`.

Provado (Linux, IDE falsa em /tmp, nunca a real): `tests/falhas` (trecho real do log do dono: erro, link, mapeamento unit→pacote, ruído 22 de 86 linhas) e testes novos do manifesto (`sem-ide`, `ral-min`) em `tests/compatibilidade`; rodada `ralcli instalar` com um `lazbuild` falso que falha o link quando WebBrokerRAL está na lista: o instalador refez sem ele, WebBrokerRAL ficou só registrado, o bloco FALHA saiu e a configuração ficou coerente; com a regra ativa, o `--build-ide` roda uma vez só, sem retry; `mormot2.lpk` e `synopseral.lpk` compilam com o mORMot2 `2424e43f`.
Não provado: Windows/Delphi (as mudanças em `Instalar.Delphi`/`Tela.Delphi` não foram compiladas), o memo da GUI numa rodada real, um `--build-ide` real com a IDE do dono, o download do mORMot2 pelo commit pela receita (a API do GitHub estava sem cota; um ref desconhecido cai em branch/codeload, que aceita SHA curto).

## Foco perdido e tela de recursos (09/12/2026)

**Bug do dono (Linux, GTK3 sob Wayland):** com a janela perdendo o foco enquanto a versão carrega na tela de recursos, ao voltar nenhum controle respondia.

Causa: não reproduzi no X11 (Xephyr + xdotool, sem gerenciador de janelas: tarefa lenta de 15 s com `Sleep` temporário, foco roubado por um xterm antes, durante e depois do fim da tarefa, clique no combo com o mouse e com o teclado, botão pressionado quando a tarefa termina: a tela respondeu sempre). Lendo o LCL GTK3 (`gtk3procs.SetGlobalCursor`, `gtk3winapi.ReleaseCapture`, `gtk3widgets.SetCapture`) achei os caminhos que deixam a janela "viva e muda" no Wayland, e o instalador usava todos: (1) `Screen.Cursor` (ampulheta/`crAppStart` durante a carga) chama `SetGlobalCursor`, que, com um clique em andamento, abre um `gdk_seat_grab` global só desfeito no `ReleaseCapture`; (2) o `gtk_grab_add` de toda captura de mouse do LCL (um clique cortado pela perda de foco ou pelo `begin_move_drag` do banner nunca recebe o mouse-up); (3) perguntas modais abertas com a janela sem foco (a resposta da consulta de atualização chega por thread; no Wayland a janela modal nem ganha o foco e a principal fica presa por ela); (4) `ShowMessage` em `CargaTerminou` (sem versões).

O que mudou:
- `RALInst.Tela.Modelo.SoltarEntrada`: solta a captura do LCL e o `gtk_grab` corrente (menos com janela modal aberta); `TTelaPrincipal` a chama em `Application.OnActivate`/`OnDeactivate` (registradas no fim do `FormCreate`) e, ao voltar o foco, reabilita `ntPages` se não há máscara.
- Cursor de espera: nunca mais `Screen.Cursor`; é o `Cursor` da página (`Recursos`, `VersoesIDE`) ou da janela (atualização): sem `SetGlobalCursor`, sem grab.
- A pergunta "versão nova do instalador" espera a janela estar ativa (`FAtualizacaoPendente`, perguntada no `OnActivate`); "sem versões" vai para o `lbInfo` (com a dica), sem janela modal.
- A máscara de espera já sumia no fim da tarefa (`Synchronize`), com ou sem foco.

Layout da tela de recursos (`RALInst.Tela.Recursos`): a pasta de instalação (`lbedDownloadPath` + botão da pasta, centrado na vertical no campo por âncora) vem antes da versão; o texto "O RAL fica em..." (`lbDestino`) saiu, o que ele dizia agora é a dica do campo; "Selecionar todos"/"Desmarcar todos" viraram botões no canto inferior direito da caixa; o "Instalar sem componentes na IDE (só runtime...)" fica no canto inferior esquerdo, na mesma linha, com a dica "Marcar essa opção não instala componente, só aponta os caminhos no projeto" (3 idiomas nos `.po`; os nomes dos botões mudaram nas chaves `TTelaRecursos.bMarcarTodos/bDesmarcarTodos`). As opções só do Delphi descem uma linha; o aviso vermelho sobe quando elas não existem. Armadilha achada: âncoras (`AnchorSide*`) no checkbox e no rótulo do runtime, apontando para o botão ao lado, faziam o LCL girar em laço na abertura (100% de CPU, janela nunca aparece): esses dois ficam em posição fixa.

Não provado: o Wayland real (sem compositor aqui, só X11/Xephyr); a causa é a leitura do LCL, e a correção solta tudo que ele deixa preso, mas o dono precisa confirmar no Wayland. O migrador copia `RALInst.Tela.Modelo` (precisa de `SoltarEntrada`) e tem a sua janela principal: precisa registrar os dois handlers e trocar `Screen.Cursor` por `Cursor` onde houver.

## Finalizar, pergunta de migração e predefinições (09/12/2026)

Pedido do dono: o botão da última página vira **Finalizar** depois de uma rodada; ao fim de uma atualização que deu certo, o instalador pergunta se o dono quer migrar projetos; a tela de recursos ganha **predefinições** rápidas.

- **Finalizar** (`RALInst.Tela.Instalar`): `ExecutarPronto`/`DesinstalarPronto` põem `lbNext.Caption := cmBotaoFinalizar` e `FPlanoVelho := True`; `lbNextClick` com `FPlanoVelho` chama `Application.Terminate` e nunca roda o plano de novo. O "Anterior" volta; ao reentrar, `AoMostrar` → `MostrarPlano` restaura Instalar/Atualizar/Desinstalar (e um erro do plano volta o botão a Instalar). Os links reinstalar/desinstalar somem após a rodada; o do migrador fica.
- **Pergunta pós-atualização**: só com a rodada OK e `FMigrarPara <> ''` (o mesmo critério do F21: atualização, rebaixamento ou troca de versão; instalação nova e desinstalação não perguntam). Diálogo `CreateMessageDialog` com título "Instalação concluída" e botões "Sim"/"Agora não" traduzidos (3 idiomas); "Sim" abre o migrador como o link (`AbrirMigrador`) e o instalador continua aberto. Não abre com a janela inativa: `FMigrarPendente` + `TTelaInstalar.AoAtivarJanela` (chamada de `TTelaPrincipal.AoAtivar`) esperam `Application.Active`; nunca da thread de trabalho.
- **Predefinições**: `manifesto/predefinicoes.json` (RCDATA `PREDEFINICOES` em `RALInstaller.lpi`; um `predefinicoes.json` ao lado do exe soma/substitui por `id`), unit LCL-free `RALInst.Predefinicoes` (`TPredefinicoes.Resolver/Aplicavel`). Cada item tem `nucleo` (PascalRAL + PascalRALDsgn) e `recursos` (nome único ou `{lazarus, delphi}` quando o pacote muda de IDE: o DAC nativo é `raldbsqldbpackage` no Lazarus e `RALDBFireDACPackage` no Delphi); o fechamento de dependências da árvore completa o resto. Combo `cbPredefinicao` (+ `lbPredefinicao`) na linha da versão: "Personalizado" primeiro; escolher uma marca exatamente os pacotes dela (o que a IDE não aceita ou o modo só-runtime esconde fica de fora; o que a versão não tem vira nota discreta no `lbInfo` + dica); qualquer mudança manual (duplo clique, teclas, marcar/desmarcar todos, outra IDE/versão) volta o combo a "Personalizado". Predefinição sem nenhum pacote na versão some do combo. A linha de status "o que muda na IDE" (`lbInstalada`) desceu para uma linha própria sob os combos e a árvore ficou 18 px mais baixa.
- Predefinições entregues: Web, DBWare, REST (as três do dono) e Servidor leve (Indy), Microsserviços/Gateway, Tempo real, Mensageria/Chat, Mínimo, Completo.

Provado (Linux): `RALInstaller.lpi` e `cli/ralcli.lpi` compilam; `tests/predefinicoes` (nomes reais do catálogo da 2.0 em Lazarus e Delphi, DAC por IDE, idiomas, substituição por id, catálogo vazio), `tests/traducao`, `catalogo`, `falhas`, `situacao` passam; na GUI (Xephyr + xdotool, IDE falsa) o combo marca, mostra a nota "(parcial)" quando a versão não tem tudo (a 1.2 não tem os motores) e volta a "Personalizado" com um duplo clique; `--capturar` nos 3 idiomas e 2 temas.
Não provado: uma rodada real até o Finalizar e a pergunta de migração (a rodada instala de verdade; o código do botão e do diálogo compila mas não foi percorrido na GUI), Wayland, Windows/Delphi.

## Lista de IDEs: transparência, espaçamento e nomes de desenvolvimento (09/12/2026)

- `TItemIDE.AplicarTema` pinta só o texto (nome na cor do tema; caminho/anotações $404040 claro, $C8C8C8 escuro); os painéis voltaram a ser transparentes (o fundo sólido foi recusado pelo dono). Checkbox afastado do separador (painel 36 px).
- A página `VersoesIDE` tinha `BorderSpacing.Right = 20` na raiz: ficava 20 px mais estreita que as outras (a faixa à direita). Removido.
- Lazarus de desenvolvimento (minor ≥ 90, p.ex. 5.99 de trunk/fixes/FPC 3.3.1) saía todo como "Lazarus 5.99": o nome ganha o FPC e a pasta pai (`Lazarus 5.99 (desenvolvimento, FPC 3.3.1) — 0_trunk_trunk`); com FPC Unleashed detectado, acrescenta só a pasta. Compartilhado com o migrador: `RALInst.IDE.Lazarus`, `RALInst.Mensagens` e os `.po` (cópia manual lá, se quiser o mesmo).

## Limpeza pós-desinstalação sem travar a janela (09/12/2026)

Bug do dono: depois de desinstalar, o diálogo "Limpar o que ficou para trás" fazia o GNOME mostrar "não está respondendo" e nada clicava. Causas prováveis (lidas no código, não reproduzidas com folga): `OferecerLimpeza` rodava na thread da interface a varredura recursiva (`TSobras.Listar`: tamanhos de pastas e recibos) e a exclusão (`Apagar`), e abria o diálogo modal mesmo com a janela sem foco (o usuário muda de janela durante a desinstalação; sob Wayland/GNOME o modal fica escondido e a principal presa).

Agora são três passos: procurar (`TTarefa` + máscara de espera `cmProcurandoSobras`), perguntar (só na thread principal e só com `Application.Active`; senão `FSobrasPendentes` espera `AoAtivarJanela`) e apagar (`TTarefa` + máscara `cmLimpandoSobrasEspera`; log pela fila). Botões bloqueados por `Bloquear` durante cada passo.

Provado: compila; desinstalação completa na IDE falsa (Xephyr) termina em "Finalizar" sem o link antigo; `tests/traducao` e `fechamento` passam. Não provado: o diálogo com sobras de verdade na GUI (não montei sobras com a marca nesta sessão), Wayland.

## Menos pedidos ao GitHub e a dependência no commit certo (09/12/2026)

Pedidos do dono: (1) o que já está baixado não deve gerar consulta nem download; (2) atualizar do 1.2 para o 2.0 dava erro na dependência do mORMot2.

**Cache (`RALInst.GitHub`).** Tag, release e commit completo (40 hex) já baixados: zero pedidos, nem para conferir (`BaixarZip` só olha o disco). Ramo: um pedido `commits/<ref>` (cache de 10 min) compara o sha com o guardado em `<zip>.sha`; igual = reaproveita o zip, diferente = baixa; sem como conferir (cota, rede) = usa o zip que está no disco, com aviso. Zip no cache que não é zip inteiro é apagado e baixado de novo (assinatura PK + tamanho). `VersaoEmCache(ref)` reconhece uma tag baixada pelas listas guardadas (qualquer idade, `SomenteCache`) e dispensa listar: `TRodada.EscolherVersao` e `TBaixaDependencia.ResolverVersao` usam; commit completo nem consulta lista. Listas de releases/tags valem 30 min (`ValidadeLista`), ramos 10. `Requisicoes` conta só o que saiu para a rede (os testes usam). Sem token, 304 também gasta cota (medido em 22/09): por isso o que importa é não perguntar.

**Causa do erro do mORMot2.** `DependenciaInstalada` aceitava qualquer mORMot2 já registrado na IDE ("a que está na IDE vale, seja qual for a versão", §8): o 1.2 deixa o `master` registrado, e o 2.0 exige o commit 2424e43f; o SynopseRAL compilava contra o errado. Agora, quando a versão que o manifesto exige é um commit completo, só serve a cópia nesse commit (`RALInst.Fontes.DependenciaServe`: marca do instalador, senão `.git`, subindo até 3 pastas); outro commit ou não verificável = baixa a certa para `dependencias/` e o link do `.lpk` antigo sai da configuração (`FSaemLinks`), sem tocar na pasta do usuário. Tag/ramo/'estavel' continuam aceitando qualquer cópia. Lazarus: `PastaDependencia`; Delphi: variável da IDE (`PastaDaVariavel`).

**Segundo defeito achado na reprodução.** O extra `mormot2static.tgz` consulta o release estável pela API; sem cota a mensagem era só "não achei release estável". Agora usa a lista guardada (qualquer idade) antes de perguntar e, se a API recusar, a mensagem traz o motivo (limite, quando volta).

Provado: `tests/cache_github` (35 casos, sem rede); na IDE falsa um mORMot2 sem marca registrado foi recusado, o commit certo baixado e o link trocado (uma só entrada), e a segunda rodada deu "nada a fazer". Não provado: compilação do lado Delphi (VM sem ssh nesta sessão); o fluxo com a API do GitHub respondendo (cota esgotada aqui, usei a lista guardada); mORMot2 antigo com marca do instalador em outro commit só nos testes unitários.

## 1.2 → 2.0: SynopseRAL órfão na IDE (09/12/2026)

Log do dono (Lazarus 5.0.2): o plano dizia "FALTA mORMot2 ... SynopseRAL fica de fora", o link do SynopseRAL 1.2 saía e o `lazbuild --build-ide` abortava com "Unable to open the package SynopseRAL" (a IDE ainda o tinha na lista de instalados). O instalador devolveu a configuração ao que era (rollback, o log confirma): a IDE do dono ficou como antes da rodada.

Causas: (1) `TTelaRecursos.FDeteccoes` (detecção de dependência já instalada) só era limpa quando mudava a seleção de IDEs, não quando mudava a versão/manifesto: a detecção feita sob o 1.2 (qualquer mORMot2 serve) valia no 2.0 (commit fixado), o plano não baixava o mORMot2 e o motor recusava a cópia depois. Agora a detecção e o `FCompat` são refeitos ao carregar o manifesto da versão (Recursos e Rodada). (2) um pacote que fica de fora da rodada continuava na lista da IDE: `TInstalacaoLazarus.TirarForaDaIDE` o põe em `FSaemIDE` (e força a reconstrução). Assim, falhando o download da dependência, o 2.0 instala sem o motor e avisa, em vez de abortar a IDE inteira.

Também: `RALInst.Processo` não compilava no Windows (FindClose/GetEnvironmentVariable ambíguos com a unit Windows); corrigido. Compilado e testado na VM (Lazarus 5.0 win64): RALInstaller, ralcli, tests/cache_github, tests/traducao.

Provado: reprodução offline (`unshare -rn`, `tests/dependencia_fora.sh`) com SynopseRAL na lista da IDE de teste e mORMot2 fora do ar: SynopseRAL sai da lista e a rodada termina. Não provado: o `--build-ide` real depois disso (usei `--sem-reconstruir`), a tela (GUI) com troca de versão 1.2→2.0 com cópia antiga do mORMot2, o lado Delphi em execução.

## RAL 1.2 só com o mORMot2 2.4 stable (21/12/2026)

Pedido do dono: o RAL 1.2 não compila com o mORMot2 do `master` (o `master` mudou: `THttpApiServer` saiu do `mormot.net.server`, `THttpClientSocket.KeepAlive` virou milissegundos), mas o instalador tratava a stable e o master como a mesma coisa e deixava um projeto que ainda depende do 1.2 sem compilar.

Causa: a regra do manifesto para o 1.x era `"versao": "master"`, e uma versão que não é commit completo "aceita qualquer cópia" (`DependenciaServe`). Tanto a stable quanto o master dizem `2.4`, então nem pelo nome se distinguem.

Mudança: regra nova no manifesto (`ral-min` 1.2.0, `ral-max` 1.2.x) com `"versao": "2.4-stable"` (tag, commit `6dbdf74`) e **`revisao-arquivo`/`revisao`**: a cópia que já está na IDE só serve se o `src/mormot.commit.inc` dela disser `2.4.13372`; o master diz outro número (`2.4.18232` em 20/12/2026). `DependenciaServe` ganhou os dois parâmetros opcionais e `RevisaoDaPasta` lê o arquivo; sem `.git` nem marca, uma cópia da stable que confere na revisão passa (antes só a conferência por commit existia, e uma tag aceitava qualquer coisa). O 1.1 continua no `master` e o 2.0 no commit fixado.

Provado: `tests/cache_github` (24 casos novos na seção 10), `tests/compatibilidade --testes` (regra da 1.2 vem antes, 1.1 continua no master, `revisao` sem `revisao-arquivo` recusada) e a regra do manifesto real resolvendo `mORMot2: 2.4-stable` para a árvore 1.2. Não provado: download real da tag `2.4-stable` e do `mormot2static.tgz` num rodada completa (sem rede de GitHub nesta sessão para uma IDE de teste).

## Nome dos binários do release e versão 1.1 (21/12/2026)

O dono definiu o nome de saída `ralinstaller_$(TargetOS)-$(TargetCPU)` (e `ralmigrator_...`, em `bin/`). `AssetDestaPlataforma` (`RALInst.Versao`) passou a devolver o mesmo padrão (`ralinstaller_win64-x86_64.exe`, `_linux-x86_64`, `_darwin-x86_64`/`-aarch64`, `_win32-i386.exe`, `_linux-aarch64`/`-i386`) em vez de `_w64`/`_l64`/`_m64`; o workflow copia de `bin/` e publica com esses nomes (a `ralcli` e a `ralmigra` seguem o mesmo sufixo). `VersaoInstalador` = `1.1` nos dois branches (o 1.0 já foi lançado); a tag do release passa a ser `installer-v1.1`. Release 1.0 tem assets com os nomes antigos: a auto-atualização da 1.0 não acha o asset novo (procura `_w64`) e some da oferta; quem está na 1.0 baixa a 1.1 à mão.
Provado: `tests/atualizacao` (com 2 casos novos para o padrão do nome).

## Lista de IDEs no Windows, ramo `dev` lento e o Próximo sem motor (29/12/2026)

- **Lista ilegível no Delphi:** no Windows a linha (`TItemIDE`, painéis e scrollbox com janela própria) não é transparente: o texto branco ficava sobre o cinza do sistema. `TTelaModelo.PintarFundo` desenha em cada controle o pedaço do fundo da página que está atrás dele; a lista invalida as linhas ao rolar (`ScrollBy`) e ao trocar o tema. No Linux nada muda.
- **`dev` que "não baixava":** não era a VM. `RALInst.Zip` relia o diretório central do zip a cada arquivo (28 s no Windows no `dev`); agora lê uma vez e vai direto à entrada (4,5 s com o download, 0,6 s com o zip no disco; a lista de pacotes é a mesma).
- **Próximo aceso sem motor:** o aviso de fim da carga chega com a tarefa ainda viva, e `AtualizarBloqueio` testava `Carregando`; agora testa `FCarga`. O motivo passou para o espaço entre os botões, em três linhas (era cortado).
- `migrator` entrou em `RamosSemCodigo`.
- `tests/existente`: RAL 1.x a mão (`RALWizard` incluído) achado pelo nome antigo.

Provado: imagens de antes e depois no Windows, nos dois temas; testes no Linux e `existente` na VM. Captura na VM sem ninguém no desktop: tarefa agendada com `LogonType Interactive` (pela sessão do ssh a imagem sai preta). Não provado: uma instalação completa pela janela depois da mudança.
