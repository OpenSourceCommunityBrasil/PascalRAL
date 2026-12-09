/// Main window: the wizard pages (language, IDE kind, IDE list, features,
/// install) and what crosses them (language, theme, IDE kind, the plan and the
/// run).
unit RALInst.Tela.Principal;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ExtCtrls, StdCtrls, Buttons,
  RALInst.Tela.IDE, RALInst.Tela.Idioma, RALInst.Tela.Instalar, RALInst.Tela.Modelo, RALInst.Tela.Dicas, RALInst.Tela.Espera,
  RALInst.AutoAtualizacao, RALInst.Situacao, RALInst.Tela.Recursos, RALInst.Tela.Tarefa,
  RALInst.Tela.Temas, RALInst.Tela.VersoesIDE;

type
  /// The installer window.
  TTelaPrincipal = class(TForm, IJanelaModelo)
    bTranslate: TButton;
    ntPages: TNotebook;
    procedure bTranslateClick(Sender: TObject);
    procedure FormCreate(Sender: TObject);
  private
    FAtualizacao: TAtualizacao;
    /// The answer of the update check came while the window was not the active
    /// one: the question waits for the focus to come back
    FAtualizacaoPendente: boolean;
    FIDE: integer;
    FMascara: TMascaraEspera;
    FLanguage: TLanguages;
    FPage: integer;
    FPgIDE: TTelaIDE;
    FPgIDEVersions: TTelaVersoesIDE;
    FPgIdioma: TTelaIdioma;
    FPgInstall: TTelaInstalar;
    FPgRecursos: TTelaRecursos;
    FResultadoAtualizacao: TResultadoVerificacao;
    FTarefaAtualizacao: TTarefa;
    FTheme: TThemes;
    /// Translates every text into the language and tells the pages
    procedure AplicarLanguage(AValue: TLanguages);
    /// --capturar=<folder>: every page in both themes and the three languages,
    /// into PNG files, then closes
    procedure Capturar(AData: PtrInt);
    /// Main thread: the update check finished; offers the new version
    procedure AtualizacaoConsultada(Sender: TObject);
    /// The focus came back: the update question that waited is asked now
    procedure AtualizacaoPerguntar(AData: PtrInt);
    /// The application got the focus back: no grab survives, the pages answer
    procedure AoAtivar(Sender: TObject);
    /// The application lost the focus: no click is left half done
    procedure AoDesativar(Sender: TObject);
    /// Background thread: asks GitHub for a newer installer
    procedure ConsultarAtualizacao;
    /// Creates a page inside the notebook
    function CriarPagina(AClass: TTelaModeloClass): TTelaModelo;
    /// Developer tool: writes src/languages/ralinstaller.<lang>.po
    procedure GerarPO(const ALang: string);
    /// The pages, in order
    function Paginas: TList;
    /// X button: asks first while a run or a plan is on
    function ConfirmarFechar: boolean;
    procedure SetIDE(AValue: integer);
    procedure SetLanguage(AValue: TLanguages);
    procedure SetPage(AValue: integer);
    procedure SetTheme(AValue: TThemes);
    /// After the window shows, once: starts the update check
    procedure VerificarAtualizacao(AData: PtrInt);
  public
    destructor Destroy; override;
    /// A worker thread is about to read the choices: takes them from the
    /// controls now (main thread); DescongelarEscolhas when it ends
    procedure CongelarEscolhas;
    procedure DescongelarEscolhas;
    /// The wait mask over the pages (below the banner) with ATexto; the pages
    /// stop answering until FimEspera
    procedure Esperar(const ATexto: string);
    procedure FimEspera;
    /// A run or a wait is on
    function Ocupado: boolean;
    /// Removes RAL from the checked IDEs: the installer's receipts, newest first,
    /// then what was installed by hand
    function DesinstalarRAL: boolean;
    /// The RAL the checked IDEs already have (receipts or by hand), one line per
    /// IDE; empty when none has it
    function InstalacoesExistentes: string;
    /// Checked IDEs whose last plan found one of these changes
    function ContarMudancas(AMudancas: TMudancasRAL): integer;
    /// Hint of the theme button while ATema is on
    function DicaTema(ATema: TThemes): string;
    /// Downloads and installs in every checked IDE
    function InstallRAL(ALog: TMemo): boolean;
    /// No feature chosen: the run uninstalls
    function ModoDesinstalar: boolean;
    /// F19: the installation folder of the choice (<folder> of
    /// <folder>/PascalRAL/<version>)
    function PastaInstalacao: string;
    /// F21: the versions the project migrator would convert between, for a
    /// run that updates, downgrades or switches RAL in some checked IDE; both
    /// '' when no IDE changes version
    procedure VersoesMigracao(out ADe, APara: string);
    /// One line per checked IDE with what the last plan found in it
    function Mudancas: string;
    procedure NextPage;
    /// The plan of every checked IDE with the chosen features
    function PlanoInstalacao: string;
    procedure PriorPage;
    /// The next run compiles and registers everything even where nothing
    /// changed
    procedure Reinstalar(AValor: boolean);
    /// The line under the banner
    function TextoVersao: string;

  published
    /// 0 - Delphi, 1 - Lazarus, 2 - both
    property IDE: integer read FIDE write SetIDE;
    property Language: TLanguages read FLanguage write SetLanguage;
    property Page: integer read FPage write SetPage;
    property Theme: TThemes read FTheme write SetTheme;
  end;

var
  TelaPrincipal: TTelaPrincipal;

implementation

{$R *.lfm}

uses
  RALInst.Processo, RALInst.Recibos, RALInst.Tela.Captura, RALInst.Traducao,
  RALInst.Versao, RALInst.Tela.GeradorPO, RALInst.Tela.Instalacao,
  RALInst.Tela.Mensagens, RALInst.Tela.Traducao;

{ TTelaPrincipal }

procedure TTelaPrincipal.bTranslateClick(Sender: TObject);
var
  vIdioma: string;
begin
  for vIdioma in IdiomasInstalador do
    GerarPO(vIdioma);
  // coletar as mensagens devolve o portugues a elas: o idioma volta
  AplicarLanguage(FLanguage);
end;

procedure TTelaPrincipal.FormCreate(Sender: TObject);
begin
  // a dica fica na tela o tempo de ler (o padrao, 2,5 s, some antes)
  Application.HintHidePause := 30000;
  Application.HintPause := 300;
  // a dica e um painel da propria janela: a do LCL some no GTK3/Wayland
  TDicaPropria.Create(Self);
  FMascara := TMascaraEspera.Create(Self);
  // onde ficam os dados (e a migracao da pasta antiga) vai para o log
  if AvisoPastaDados <> '' then
    RegistrarNoLogInstalador(AvisoPastaDados);
  PodeFecharAgora := @ConfirmarFechar;
  FPgIdioma := TTelaIdioma(CriarPagina(TTelaIdioma));
  FPgIDE := TTelaIDE(CriarPagina(TTelaIDE));
  FPgIDEVersions := TTelaVersoesIDE(CriarPagina(TTelaVersoesIDE));
  FPgRecursos := TTelaRecursos(CriarPagina(TTelaRecursos));
  FPgInstall := TTelaInstalar(CriarPagina(TTelaInstalar));
  // a tela de recursos confere cada pacote contra as IDEs marcadas
  FPgRecursos.OnListarIDEs := @FPgIDEVersions.ListarMarcadas;

  FTheme := tLight;
  Theme := tDark;
  FIDE := 0;
  IDE := -1;
  // o idioma do sistema ja vem escolhido; a primeira tela deixa trocar
  AplicarLanguage(IdiomaDoCodigo(IdiomaDoSistema));

  // so as capturas de tela: nada de rede nem de limpeza
  if PastaCaptura <> '' then
  begin
    Application.QueueAsyncCall(@Capturar, 0);
    Exit;
  end;

  // o .old de uma atualizacao anterior sai; a consulta ao GitHub so depois
  // que a janela aparece
  LimparAtualizacaoAnterior;
  Application.QueueAsyncCall(@VerificarAtualizacao, 0);
  // a janela que perde o foco no meio de um clique nao pode ficar com o
  // mouse preso (nem a que volta); so com a tela inteira montada
  Application.AddOnActivateHandler(@AoAtivar);
  Application.AddOnDeactivateHandler(@AoDesativar);
end;

procedure TTelaPrincipal.AplicarLanguage(AValue: TLanguages);
var
  vPaginas: TList;
  vInt: integer;
begin
  FLanguage := AValue;
  AplicarIdioma(CodigoIdioma(AValue));
  Caption := 'RAL Installer ' + VersaoInstalador;
  // os textos do .lfm ja estao traduzidos; cada pagina reescreve os seus
  vPaginas := Paginas;
  try
    for vInt := 0 to Pred(vPaginas.Count) do
    begin
      TTelaModelo(vPaginas[vInt]).Language := AValue;
      TTelaModelo(vPaginas[vInt]).AtualizarTextos;
    end;
  finally
    vPaginas.Free;
  end;
end;

/// The reason the update check failed goes to <data>/logs/atualizacao.log (it
/// is technical: network, GitHub API limit), never to the screen
procedure RegistrarErroAtualizacao(const AErro: string);
var
  vArquivo: string;
  vTexto: TStringList;
begin
  vTexto := TStringList.Create;
  try
    try
      ForceDirectories(PastaDadosInstalador + 'logs');
      vArquivo := PastaDadosInstalador + 'logs' + PathDelim + 'atualizacao.log';
      if FileExists(vArquivo) then
        vTexto.LoadFromFile(vArquivo);
      vTexto.Add(FormatDateTime('yyyy-mm-dd hh:nn:ss', Now) + ' ' + AErro);
      vTexto.SaveToFile(vArquivo);
    except
      // o log e so um registro: falhar nele nao muda nada para o usuario
    end;
  finally
    vTexto.Free;
  end;
end;

procedure TTelaPrincipal.AtualizacaoConsultada(Sender: TObject);
var
  vNovo, vNovoMigrador: string;
begin
  case FResultadoAtualizacao of
    rvAtualizado:
      Exit;
    rvNaoVerificou:
      begin
        // sem internet ou sem cota nao e "esta atualizado": diz que nao deu
        Caption := 'RAL Installer ' + VersaoInstalador + cmNaoVerificouVersao;
        // o motivo (rede, limite da API do GitHub) e tecnico: vai para o log,
        // nunca para uma dica que as paginas herdariam
        RegistrarErroAtualizacao(FAtualizacao.Erro);
        Exit;
      end;
  end;

  // uma pergunta que abre com a janela sem foco fica escondida atras das
  // outras (no Wayland nem ganha o foco) e a janela, bloqueada por ela, deixa
  // de responder: espera o foco voltar
  if not Application.Active then
  begin
    FAtualizacaoPendente := True;
    Exit;
  end;
  if MessageDlg(cmVersaoNovaTitulo,
       Format(cmVersaoNovaDisponivel, [FAtualizacao.VersaoNova, VersaoInstalador]) +
       LineEnding + LineEnding + Copy(FAtualizacao.Notas, 1, 600) + LineEnding +
       LineEnding + cmBaixarReiniciar, mtInformation, [mbYes, mbNo], 0) <> mrYes then
    Exit;

  Cursor := crHourGlass;
  try
    // F21: os dois executaveis baixados e conferidos antes de trocar qualquer um
    if not FAtualizacao.Baixar(vNovo) or
       not FAtualizacao.BaixarMigrador(vNovoMigrador) or
       not FAtualizacao.Trocar(vNovo) then
    begin
      Cursor := crDefault;
      SysUtils.DeleteFile(vNovo);
      SysUtils.DeleteFile(vNovoMigrador);
      ShowMessage(Format(cmAtualizacaoNaoFeita, [FAtualizacao.Erro, VersaoInstalador]));
      Exit;
    end;
    // o migrador aberto fica para a proxima abertura (LimparAtualizacaoAnterior)
    if not FAtualizacao.TrocarMigrador(vNovoMigrador) and
       FAtualizacao.MigradorPendente then
    begin
      Cursor := crDefault;
      ShowMessage(FAtualizacao.Erro);
    end;
  finally
    Cursor := crDefault;
  end;
  if FAtualizacao.Reiniciar(['--pos-atualizacao']) then
    Application.Terminate
  else
    ShowMessage(Format(cmAbraDeNovo, [FAtualizacao.VersaoNova, FAtualizacao.Erro]));
end;

procedure TTelaPrincipal.AtualizacaoPerguntar(AData: PtrInt);
begin
  AtualizacaoConsultada(nil);
end;


procedure TTelaPrincipal.AoAtivar(Sender: TObject);
begin
  SoltarEntrada;
  if FPgInstall <> nil then
    FPgInstall.AoAtivarJanela;
  // so a mascara de espera desabilita as paginas
  if (FMascara <> nil) and not FMascara.Visivel then
    ntPages.Enabled := True;
  if FAtualizacaoPendente then
  begin
    FAtualizacaoPendente := False;
    Application.QueueAsyncCall(@AtualizacaoPerguntar, 0);
  end;
end;

procedure TTelaPrincipal.AoDesativar(Sender: TObject);
begin
  SoltarEntrada;
end;

procedure TTelaPrincipal.Capturar(AData: PtrInt);
var
  vTema: TThemes;
  vIdioma: TLanguages;
  vInt: integer;
  vPasta: string;
begin
  vPasta := PastaCaptura;
  try
    for vTema := Low(TThemes) to High(TThemes) do
    begin
      Theme := vTema;
      for vIdioma := Low(TLanguages) to High(TLanguages) do
      begin
        AplicarLanguage(vIdioma);
        // so a troca de pagina: o AoMostrar iria a rede e as IDEs
        for vInt := 0 to Pred(ntPages.PageCount) do
        begin
          ntPages.PageIndex := vInt;
          SalvarCaptura(Self, vPasta + NomeCaptura('instalador', vInt, vTema, vIdioma));
        end;
      end;
    end;
  finally
    Application.Terminate;
  end;
end;

procedure TTelaPrincipal.ConsultarAtualizacao;
begin
  FResultadoAtualizacao := FAtualizacao.Verificar;
end;

procedure TTelaPrincipal.CongelarEscolhas;
begin
  FPgRecursos.Congelar;
  FPgIDEVersions.Congelar;
end;

function TTelaPrincipal.ConfirmarFechar: boolean;
begin
  Result := True;
  if not Ocupado then
    Exit;
  // a rodada corre noutra thread: fechar a janela a interrompe (o processo
  // termina de uma vez, sem esperar a thread)
  Result := MessageDlg(cmFecharEmExecucaoTitulo, cmFecharEmExecucaoPergunta,
    mtConfirmation, [mbYes, mbNo], 0) = mrYes;
  if Result then
    Halt(1);
end;

procedure TTelaPrincipal.DescongelarEscolhas;
begin
  FPgIDEVersions.Descongelar;
  FPgRecursos.Descongelar;
end;

procedure TTelaPrincipal.Esperar(const ATexto: string);
begin
  if FMascara.Visivel then
  begin
    FMascara.TrocarTexto(ATexto);
    Exit;
  end;
  FMascara.Mostrar(Self, FPgInstall.Panel1.Height, ATexto);
  // o teclado tambem fica de fora
  ntPages.Enabled := False;
end;

procedure TTelaPrincipal.FimEspera;
begin
  ntPages.Enabled := True;
  FMascara.Esconder;
end;

function TTelaPrincipal.Ocupado: boolean;
begin
  Result := FMascara.Visivel or FPgInstall.Ocupado;
end;

destructor TTelaPrincipal.Destroy;
begin
  // a consulta pode ainda estar na rede
  // (fechar a janela nao espera a rede: o processo termina junto)
  if (FTarefaAtualizacao <> nil) and FTarefaAtualizacao.Finished then
  begin
    FreeAndNil(FTarefaAtualizacao);
    FreeAndNil(FAtualizacao);
  end;
  inherited Destroy;
end;
function TTelaPrincipal.CriarPagina(AClass: TTelaModeloClass): TTelaModelo;
var
  vPage: TPage;
begin
  vPage := TPage.Create(Self);
  vPage.Parent := ntPages;

  Result := AClass.Create(Self);
  Result.Parent := vPage;
  Result.Align := alClient;
end;

function TTelaPrincipal.DesinstalarRAL: boolean;
var
  vEscolha: TEscolhaInstalacao;
  vAntes: boolean;
begin
  // a mesma rodada da instalacao, no modo desinstalar
  vEscolha := FPgRecursos.Escolha;
  vAntes := vEscolha.Desinstalar;
  vEscolha.Desinstalar := True;
  try
    Result := FPgIDEVersions.InstallRAL(FPgInstall.mLogInstall, vEscolha);
    FPgInstall.LogarLinha(cmResumoTitulo);
    FPgInstall.LogarLinha(TrimRight(FPgIDEVersions.Resumos));
  finally
    vEscolha.Desinstalar := vAntes;
  end;
end;
procedure TTelaPrincipal.GerarPO(const ALang: string);
var
  vGerador: TGeradorPO;
begin
  vGerador := TGeradorPO.Create(ALang);
  try
    vGerador.AdicionarComponentes(Self);
    vGerador.AdicionarMensagens;
    vGerador.Salvar('src' + PathDelim + 'languages' + PathDelim + 'ralinstaller.' +
                    ALang + '.po');
  finally
    vGerador.Free;
  end;
end;

function TTelaPrincipal.InstalacoesExistentes: string;
var
  vIDEs, vDaIDE: TList;
  vRecibos: TRecibos;
  vInt: integer;
  vIDE: TIDETela;
begin
  Result := '';
  vIDEs := TList.Create;
  vDaIDE := TList.Create;
  vRecibos := TRecibos.Create(True);
  try
    vRecibos.Carregar(PastaDadosInstalador + 'recibos');
    FPgIDEVersions.ListarMarcadas(vIDEs);
    for vInt := 0 to Pred(vIDEs.Count) do
    begin
      vIDE := TIDETela(vIDEs[vInt]);
      vRecibos.DaIDE(vIDE.Instancia.RootDir, vDaIDE);
      if vDaIDE.Count > 0 then
      begin
        Result := Result + '  ' + TRecibo(vDaIDE[0]).Descricao;
        if vDaIDE.Count > 1 then
          Result := Result + Format(cmMaisInstalacoes, [vDaIDE.Count - 1]);
        Result := Result + LineEnding;
      end
      // instalado a mao (ou antes do instalador): o que a IDE diz ter
      else if vIDE.TemRAL then
        Result := Result + '  ' + vIDE.Name + ' — ' + vIDE.ResumoRAL + LineEnding;
    end;
  finally
    vRecibos.Free;
    vDaIDE.Free;
    vIDEs.Free;
  end;
end;
function TTelaPrincipal.InstallRAL(ALog: TMemo): boolean;
begin
  if ModoDesinstalar then
    Exit(DesinstalarRAL);
  // etapa 1: os fontes na pasta final; se falhar, nenhuma IDE e tocada
  Result := FPgRecursos.PrepararFontes(@FPgInstall.LogarLinha);
  if not Result then
    Exit;
  // etapa 1b: as dependencias que alguma IDE nao tem; o que falhar deixa de
  // fora so os pacotes que precisavam dela
  if not FPgRecursos.BaixarDependencias(@FPgInstall.LogarLinha) then
    Result := False;
  FPgInstall.LogarLinha('');
  // etapa 2: cada IDE marcada
  if not FPgIDEVersions.InstallRAL(ALog, FPgRecursos.Escolha) then
    Result := False;
  // o relatorio final, por IDE: o que entrou, o que ficou de fora e por que
  FPgInstall.LogarLinha(cmResumoTitulo);
  FPgInstall.LogarLinha(TrimRight(FPgIDEVersions.Resumos));
end;

procedure TTelaPrincipal.NextPage;
begin
  Page := FPage + 1;
end;

function TTelaPrincipal.Paginas: TList;
begin
  Result := TList.Create;
  Result.Add(FPgIdioma);
  Result.Add(FPgIDE);
  Result.Add(FPgIDEVersions);
  Result.Add(FPgRecursos);
  Result.Add(FPgInstall);
end;

function TTelaPrincipal.ModoDesinstalar: boolean;
begin
  Result := FPgRecursos.Escolha.Desinstalar;
end;

function TTelaPrincipal.PastaInstalacao: string;
begin
  Result := FPgRecursos.PastaInstalacao;
end;

procedure TTelaPrincipal.VersoesMigracao(out ADe, APara: string);
begin
  ADe := FPgIDEVersions.VersaoAnteriorMudada;
  APara := '';
  if ADe = '' then
    Exit;
  APara := FPgRecursos.VersaoEscolhida;
  // de uma versao sem numero conhecido nao ha o que migrar com certeza: o
  // migrador pergunta
  if APara = '' then
    ADe := '';
end;

function TTelaPrincipal.ContarMudancas(AMudancas: TMudancasRAL): integer;
begin
  Result := FPgIDEVersions.ContarMudancas(AMudancas);
end;

function TTelaPrincipal.DicaTema(ATema: TThemes): string;
begin
  if ATema = tDark then
    Result := cmTemaClaro
  else
    Result := cmTemaEscuro;
end;

function TTelaPrincipal.Mudancas: string;
begin
  Result := FPgIDEVersions.Mudancas;
end;

procedure TTelaPrincipal.Reinstalar(AValor: boolean);
begin
  FPgRecursos.Reinstalar := AValor;
end;

function TTelaPrincipal.PlanoInstalacao: string;
begin
  // desinstalar nao baixa nada: so o que sai de cada IDE
  if ModoDesinstalar then
    Exit(FPgIDEVersions.Plano(FPgRecursos.Escolha));
  // as dependencias primeiro: o plano de cada IDE precisa saber para onde
  // cada uma vai ser baixada
  Result := FPgRecursos.PlanoFontes +
            FPgRecursos.PlanejarDependencias + LineEnding +
            FPgIDEVersions.Plano(FPgRecursos.Escolha);
end;

procedure TTelaPrincipal.PriorPage;
begin
  Page := FPage - 1;
end;

procedure TTelaPrincipal.SetIDE(AValue: integer);
begin
  if FIDE = AValue then
    Exit;
  FIDE := AValue;
  FPgIDE.IDE := AValue;
  FPgIDEVersions.IDE := AValue;
  FPgRecursos.IDE := AValue;
end;

procedure TTelaPrincipal.SetLanguage(AValue: TLanguages);
begin
  if FLanguage = AValue then
    Exit;
  AplicarLanguage(AValue);
end;

procedure TTelaPrincipal.SetPage(AValue: integer);
begin
  if FPage = AValue then
    Exit;
  if (AValue >= 0) and (AValue < ntPages.PageCount) then
  begin
    FPage := AValue;
    ntPages.PageIndex := AValue;
    if (ntPages.Page[AValue].ControlCount > 0) and
       (ntPages.Page[AValue].Controls[0] is TTelaModelo) then
      TTelaModelo(ntPages.Page[AValue].Controls[0]).AoMostrar;
  end;
end;

procedure TTelaPrincipal.SetTheme(AValue: TThemes);
var
  vPaginas: TList;
  vInt: integer;
begin
  if FTheme = AValue then
    Exit;
  FTheme := AValue;
  vPaginas := Paginas;
  try
    for vInt := 0 to Pred(vPaginas.Count) do
      TTelaModelo(vPaginas[vInt]).Theme := AValue;
  finally
    vPaginas.Free;
  end;
end;

function TTelaPrincipal.TextoVersao: string;
begin
  Result := Format(cmVersaoInstalador, [VersaoInstalador]);
end;

procedure TTelaPrincipal.VerificarAtualizacao(AData: PtrInt);
var
  vInt: integer;
begin
  for vInt := 1 to ParamCount do
    if ParamStr(vInt) = '--pos-atualizacao' then
    begin
      ShowMessage(Format(cmAtualizadoPara, [VersaoInstalador]));
      Exit;
    end;
  // a consulta vai a rede: fora da thread principal, a janela nao para
  FAtualizacao := TAtualizacao.Create;
  FTarefaAtualizacao := TTarefa.Create(@ConsultarAtualizacao, @AtualizacaoConsultada);
end;
end.
