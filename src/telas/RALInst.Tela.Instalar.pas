/// Last page: shows the plan (what will be done in each checked IDE) before
/// touching anything, asks for confirmation and runs. The plan compares each
/// IDE with the choice: the button says Atualizar when every IDE that changes
/// gets another version, and with nothing to do anywhere the run does not
/// start ("Reinstalar mesmo assim" does it anyway). The run log also goes to a
/// file, which is what is sent when something goes wrong.
/// After an uninstall the page offers to delete what nobody uses any more
/// (F19); after a run that updated, downgraded or switched RAL in an IDE, a
/// link opens the project migrator with both versions (F21).
unit RALInst.Tela.Instalar;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls,
  RALInst.Limpeza, RALInst.Tela.Modelo, RALInst.Tela.Tarefa;

type
  /// Plan, installation and uninstallation page.
  TTelaInstalar = class(TTelaModelo)
    lbMigrador: TLabel;
    lbReinstalar: TLabel;
    lbSubTitle: TLabel;
    mLogInstall: TMemo;
    procedure lbDesinstalarClick(Sender: TObject);
    procedure lbMigradorClick(Sender: TObject);
    procedure lbNextClick(Sender: TObject);
    procedure lbReinstalarClick(Sender: TObject);
  private
    /// No feature chosen: the page uninstalls
    FDesinstalar: boolean;
    FExistentes: string;
    FInstalling: boolean;
    /// Result of the worker thread (read in the main thread when it ends)
    FOkRodada: boolean;
    /// A reinstall: the plan runs first (thread), then the run
    FReinstalando: boolean;
    /// What the worker thread is doing: the plan, the run or the uninstall
    FTarefa: TTarefa;
    /// Between Bloquear and Liberar: a worker is on (the task object itself
    /// is freed after its AoTerminar, never inside it)
    FEmTrabalho: boolean;
    FTarefaVelha: TTarefa;
    /// F21: the RAL versions the migrator converts the projects between
    FMigrarDe: string;
    FMigrarPara: string;
    /// Every checked IDE already has the chosen version and features
    FNadaAFazer: boolean;
    FPlano: string;
    /// A run happened since the plan was shown: the plan is old
    FPlanoVelho: boolean;
    /// The run ended well and moved the RAL between versions: the question
    /// about the migrator waits for the window to be the active one
    FMigrarPendente: boolean;
    /// The leftovers found after an uninstall wait for the question
    FSobras: TSobras;
    FBasesSobras: TStringList;
    FSobrasPendentes: boolean;
    FApagouOk: boolean;
    /// The question "migrate a project to this version?" (an update only)
    procedure PerguntarMigrar(AData: PtrInt);
    /// The button of a finished run: closes the installer
    procedure BotaoFinalizar;
    /// Main thread: the buttons and links stop answering during a worker
    procedure Bloquear;
    /// Main thread: the worker ended; frees it and gives the buttons back
    procedure Liberar;
    procedure LiberarTarefa(AData: PtrInt);
    /// Runs the plan (already shown and confirmed)
    procedure Executar;
    /// Main thread, end of the run
    procedure ExecutarPronto(Sender: TObject);
    /// Computes and shows the plan; the button and the links follow it
    procedure MostrarPlano;
    /// Main thread, end of the plan
    procedure PlanoPronto(Sender: TObject);
    /// Main thread, end of the plan of a reinstall: goes on to the run
    procedure PlanoReinstalarPronto(Sender: TObject);
    /// Main thread, end of the uninstall
    procedure DesinstalarPronto(Sender: TObject);
    /// Worker thread: only calls the engines and logs through the queue
    procedure TrabalhoDesinstalar;
    procedure TrabalhoExecutar;
    procedure TrabalhoPlano;
    procedure TrabalhoPlanoReinstalar;
    /// F19: what the installer downloaded and nobody uses any more, after an
    /// uninstall: the search (thread, wait mask), the question (main thread,
    /// only with the window active) and the deletion (thread) are three steps
    procedure OferecerLimpeza;
    procedure TrabalhoListarSobras;
    procedure ListarSobrasPronto(Sender: TObject);
    procedure PerguntarLimpeza(AData: PtrInt);
    procedure TrabalhoApagarSobras;
    procedure ApagarSobrasPronto(Sender: TObject);
    /// Saves the memo into <data>\logs\<prefix>-<date>.log; '' on failure
    /// The memo line saying how many compiler hints/notes only went to the file
    procedure AvisarRuido;
    /// Writes the log file: the memo's lines with the hints and notes it does
    /// not show put back in place
    procedure GravarLog(const AArquivo: string);
    function SalvarLog(const APrefixo: string): string;
  protected
    function ValidatePagePrior: boolean; override;
  public
    constructor Create(AOwner: TComponent); override;
    /// On entering the page: the plan, before any write
    procedure AoMostrar; override;
    destructor Destroy; override;
    /// A worker thread (plan, run or uninstall) is on
    function Ocupado: boolean;
    /// The application got the focus back: a question that waited is asked
    procedure AoAtivarJanela;
    /// One line in the run log (the download stage writes here too)
    procedure LogarLinha(const ALinha: string);
  end;

implementation

{$R *.lfm}

uses
  RALInst.Migrador, RALInst.Processo, RALInst.Situacao,
  RALInst.Tela.Fila, RALInst.Tela.Limpeza, RALInst.Tela.Mensagens,
  RALInst.Tela.Principal, RALInst.Traducao;

{ TTelaInstalar }

procedure TTelaInstalar.BotaoFinalizar;
begin
  lbNext.Caption := cmBotaoFinalizar;
end;

procedure TTelaInstalar.AoAtivarJanela;
begin
  if FSobrasPendentes then
    Application.QueueAsyncCall(@PerguntarLimpeza, 0);
  if FMigrarPendente then
    Application.QueueAsyncCall(@PerguntarMigrar, 0);
end;

procedure TTelaInstalar.PerguntarMigrar(AData: PtrInt);
var
  vDialogo: TForm;
  vInt: integer;
  vErro: string;
begin
  // aberta com a janela sem foco, a pergunta se esconde atras das outras e
  // prende a janela principal (Wayland): espera o foco voltar
  if (not FMigrarPendente) or (not Application.Active) or Ocupado then
    Exit;
  FMigrarPendente := False;
  vDialogo := CreateMessageDialog(cmMigrarPergunta, mtConfirmation, [mbYes, mbNo]);
  try
    vDialogo.Caption := cmInstalacaoConcluidaTitulo;
    for vInt := 0 to Pred(vDialogo.ComponentCount) do
      if vDialogo.Components[vInt] is TButton then
        case TButton(vDialogo.Components[vInt]).ModalResult of
          mrYes: TButton(vDialogo.Components[vInt]).Caption := cmMigrarSim;
          mrNo: TButton(vDialogo.Components[vInt]).Caption := cmMigrarAgoraNao;
        end;
    if vDialogo.ShowModal <> mrYes then
      Exit;
  finally
    vDialogo.Free;
  end;
  if not AbrirMigrador(FMigrarDe, FMigrarPara, IdiomaAtual, vErro) then
    ShowMessage(vErro);
end;

constructor TTelaInstalar.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FInstalling := False;
  mLogInstall.ScrollBars := ssAutoBoth;
  mLogInstall.WordWrap := False;
  // os relatorios sao tabelas alinhadas por coluna
  {$IFDEF MSWINDOWS}
  mLogInstall.Font.Name := 'Consolas';
  {$ELSE}{$IFDEF DARWIN}
  mLogInstall.Font.Name := 'Menlo';
  {$ELSE}
  mLogInstall.Font.Name := 'Monospace';
  {$ENDIF}{$ENDIF}
end;

procedure TTelaInstalar.lbDesinstalarClick(Sender: TObject);
begin
  if Ocupado or (FExistentes = '') then
    Exit;
  if MessageDlg(cmDesinstalarTitulo, Format(cmDesinstalarPergunta, [FExistentes]),
       mtConfirmation, [mbYes, mbNo], 0) <> mrYes then
    Exit;

  FInstalling := True;
  Bloquear;
  mLogInstall.Clear;
  LimparRuido(mLogInstall);
  // as escolhas saem dos controles aqui; a thread so le o que foi tirado
  TelaPrincipal.CongelarEscolhas;
  FTarefa := TTarefa.Create(@TrabalhoDesinstalar, @DesinstalarPronto);
end;

procedure TTelaInstalar.TrabalhoDesinstalar;
begin
  FOkRodada := TelaPrincipal.DesinstalarRAL;
end;

procedure TTelaInstalar.DesinstalarPronto(Sender: TObject);
var
  vLog: string;
begin
  DrenarLinhas;
  try
    if FTarefa.Erro <> '' then
    begin
      FOkRodada := False;
      mLogInstall.Lines.Add(Format(cmErroNaRodada, [FTarefa.Erro]));
    end;
    vLog := SalvarLog('desinstalacao');
    AvisarRuido;
    mLogInstall.Lines.Add('');
    if FOkRodada then
      mLogInstall.Lines.Add(cmDesinstalacaoConcluida)
    else
      mLogInstall.Lines.Add(cmDesinstalacaoComErros);
    if vLog <> '' then
    begin
      mLogInstall.Lines.Add(Format(cmLog, [vLog]));
      GravarLog(vLog);
    end;
    TelaPrincipal.DescongelarEscolhas;
    FExistentes := TelaPrincipal.InstalacoesExistentes;
    FPlanoVelho := True;
    BotaoFinalizar;
  finally
    FInstalling := False;
    Liberar;
    lbReinstalar.Visible := False;
    lbMigrador.Visible := False;
  end;
  // F19: o que ficou para tras (versoes, dependencias, cache) e ninguem usa
  OferecerLimpeza;
end;

procedure TTelaInstalar.OferecerLimpeza;
begin
  // a varredura das pastas (tamanhos, recibos) pode demorar: thread, com a
  // mascara de espera, nunca na thread da interface
  FreeAndNil(FSobras);
  FreeAndNil(FBasesSobras);
  FSobras := TSobras.Create(True);
  FBasesSobras := TStringList.Create;
  FBasesSobras.Add(TelaPrincipal.PastaInstalacao);
  Bloquear;
  TelaPrincipal.Esperar(cmProcurandoSobras);
  FTarefa := TTarefa.Create(@TrabalhoListarSobras, @ListarSobrasPronto);
end;

procedure TTelaInstalar.TrabalhoListarSobras;
begin
  // thread de trabalho: so le o disco
  FSobras.Listar(FBasesSobras, PastaDadosInstalador + 'recibos');
end;

procedure TTelaInstalar.ListarSobrasPronto(Sender: TObject);
begin
  TelaPrincipal.FimEspera;
  Liberar;
  if (FTarefaVelha <> nil) and (FTarefaVelha.Erro <> '') then
    FSobras.Clear;
  if FSobras.Count = 0 then
  begin
    FreeAndNil(FSobras);
    FreeAndNil(FBasesSobras);
    Exit;
  end;
  // o dialogo e modal: com a janela sem foco ficaria escondido e prenderia a
  // principal; espera o foco (AoAtivarJanela)
  FSobrasPendentes := True;
  Application.QueueAsyncCall(@PerguntarLimpeza, 0);
end;

procedure TTelaInstalar.PerguntarLimpeza(AData: PtrInt);
begin
  if (not FSobrasPendentes) or (not Application.Active) or Ocupado then
    Exit;
  FSobrasPendentes := False;
  if not ConfirmarLimpeza(FSobras) then
  begin
    FreeAndNil(FSobras);
    FreeAndNil(FBasesSobras);
    Exit;
  end;
  mLogInstall.Lines.Add('');
  mLogInstall.Lines.Add(cmLimpandoSobras);
  Bloquear;
  TelaPrincipal.Esperar(cmLimpandoSobrasEspera);
  FTarefa := TTarefa.Create(@TrabalhoApagarSobras, @ApagarSobrasPronto);
end;

procedure TTelaInstalar.TrabalhoApagarSobras;
begin
  // thread de trabalho: o log vai pela fila
  FApagouOk := FSobras.Apagar(PastaDadosInstalador + 'recibos', @LogarLinha);
end;

procedure TTelaInstalar.ApagarSobrasPronto(Sender: TObject);
var
  vTotal: int64;
begin
  DrenarLinhas;
  vTotal := FSobras.TotalBytes;
  if FTarefa.Erro <> '' then
    FApagouOk := False;
  if FApagouOk then
    mLogInstall.Lines.Add(Format(cmLimpezaFeita, [DescreverTamanho(vTotal)]))
  else
    mLogInstall.Lines.Add(cmLimpezaComErros);
  FreeAndNil(FSobras);
  FreeAndNil(FBasesSobras);
  TelaPrincipal.FimEspera;
  Liberar;
end;

procedure TTelaInstalar.lbMigradorClick(Sender: TObject);
var
  vErro: string;
begin
  if Ocupado then
    Exit;
  if not AbrirMigrador(FMigrarDe, FMigrarPara, IdiomaAtual, vErro) then
    ShowMessage(vErro);
end;

procedure TTelaInstalar.lbNextClick(Sender: TObject);
var
  vTitulo: string;
begin
  if Ocupado then
    Exit;
  // depois de uma rodada (com ou sem erro) o botao e "Finalizar": fecha o
  // instalador, nunca roda o plano de novo (o Anterior volta ao plano)
  if FPlanoVelho then
  begin
    Application.Terminate;
    Exit;
  end;
  if FDesinstalar then
  begin
    lbDesinstalarClick(Sender);
    Exit;
  end;
  if FNadaAFazer then
  begin
    ShowMessage(cmNadaAFazerTodas);
    Exit;
  end;
  if lbNext.Caption = cmBotaoAtualizar then
    vTitulo := cmAtualizarTitulo
  else
    vTitulo := cmInstalarTitulo;
  if MessageDlg(vTitulo, Format(cmInstalarPergunta, [TelaPrincipal.Mudancas]),
       mtConfirmation, [mbYes, mbNo], 0) <> mrYes then
    Exit;
  Executar;
end;

procedure TTelaInstalar.lbReinstalarClick(Sender: TObject);
begin
  if Ocupado or FDesinstalar then
    Exit;
  if MessageDlg(cmReinstalarTitulo, cmReinstalarPergunta, mtConfirmation,
       [mbYes, mbNo], 0) <> mrYes then
    Exit;
  // o plano de novo, agora pedindo tudo: e ele que vai para o log (numa
  // thread; ao fim dela a rodada comeca)
  TelaPrincipal.Reinstalar(True);
  FReinstalando := True;
  Bloquear;
  TelaPrincipal.Esperar(cmCalculandoPlano);
  TelaPrincipal.CongelarEscolhas;
  FTarefa := TTarefa.Create(@TrabalhoPlanoReinstalar, @PlanoReinstalarPronto);
end;

procedure TTelaInstalar.TrabalhoPlanoReinstalar;
begin
  FPlano := TelaPrincipal.PlanoInstalacao;
end;

procedure TTelaInstalar.PlanoReinstalarPronto(Sender: TObject);
var
  vErro: string;
begin
  vErro := FTarefa.Erro;
  TelaPrincipal.DescongelarEscolhas;
  TelaPrincipal.FimEspera;
  Liberar;
  if vErro <> '' then
  begin
    mLogInstall.Lines.Text := Format(cmErroNaRodada, [vErro]);
    FReinstalando := False;
    TelaPrincipal.Reinstalar(False);
    Exit;
  end;
  Executar;
end;

procedure TTelaInstalar.AoMostrar;
begin
  if Ocupado then
    Exit;
  MostrarPlano;
end;

procedure TTelaInstalar.Executar;
begin
  FInstalling := True;
  Bloquear;
  mLogInstall.Clear;
  LimparRuido(mLogInstall);
  mLogInstall.Lines.Add(cmPlanoTitulo);
  mLogInstall.Lines.Add(TrimRight(FPlano));
  mLogInstall.Lines.Add('');
  // F21: de qual versao para qual, antes que a rodada mude o que a IDE tem
  TelaPrincipal.VersoesMigracao(FMigrarDe, FMigrarPara);
  // as escolhas saem dos controles aqui; a thread so le o que foi tirado
  TelaPrincipal.CongelarEscolhas;
  FTarefa := TTarefa.Create(@TrabalhoExecutar, @ExecutarPronto);
end;

procedure TTelaInstalar.TrabalhoExecutar;
begin
  // thread de trabalho: nenhum controle aqui; o log vai pela fila
  FOkRodada := TelaPrincipal.InstallRAL(mLogInstall);
end;

procedure TTelaInstalar.ExecutarPronto(Sender: TObject);
var
  vLog: string;
begin
  DrenarLinhas;
  try
    if FTarefa.Erro <> '' then
    begin
      FOkRodada := False;
      mLogInstall.Lines.Add(Format(cmErroNaRodada, [FTarefa.Erro]));
    end;
    TelaPrincipal.DescongelarEscolhas;
    vLog := SalvarLog('instalacao');
    AvisarRuido;
    mLogInstall.Lines.Add('');
    // o que acabou de ser instalado passa a poder ser desfeito daqui
    FExistentes := TelaPrincipal.InstalacoesExistentes;
    FPlanoVelho := True;
    BotaoFinalizar;
    if FOkRodada then
      mLogInstall.Lines.Add(cmInstalacaoConcluida)
    else
      mLogInstall.Lines.Add(cmInstalacaoComErros);
    // F21: os projetos do usuario seguem a versao nova pelo migrador
    if FOkRodada and (FMigrarPara <> '') then
    begin
      lbMigrador.Caption := Format(cmMigrarProjetos, [FMigrarPara]);
      mLogInstall.Lines.Add(Format(cmMigrarDica, [FMigrarDe, FMigrarPara]));
    end;
    if vLog <> '' then
    begin
      mLogInstall.Lines.Add(Format(cmLog, [vLog]));
      GravarLog(vLog);
    end;
  finally
    if FReinstalando then
    begin
      FReinstalando := False;
      TelaPrincipal.Reinstalar(False);
    end;
    FInstalling := False;
    Liberar;
    lbReinstalar.Visible := False;
    lbMigrador.Visible := FOkRodada and (FMigrarPara <> '');
  end;
  // uma atualizacao que deu certo: oferece migrar os projetos
  if FOkRodada and (FMigrarPara <> '') then
  begin
    FMigrarPendente := True;
    Application.QueueAsyncCall(@PerguntarMigrar, 0);
  end;
end;

procedure TTelaInstalar.MostrarPlano;
begin
  FPlanoVelho := False;
  lbMigrador.Visible := False;
  // o plano consulta a rede (versoes das dependencias) e as IDEs: numa thread,
  // com a mascara de espera sobre a pagina
  Bloquear;
  TelaPrincipal.Esperar(cmCalculandoPlano);
  TelaPrincipal.CongelarEscolhas;
  FTarefa := TTarefa.Create(@TrabalhoPlano, @PlanoPronto);
end;

procedure TTelaInstalar.TrabalhoPlano;
begin
  // thread de trabalho: so calcula textos, nada de controle
  FDesinstalar := TelaPrincipal.ModoDesinstalar;
  FPlano := TelaPrincipal.PlanoInstalacao;
end;

procedure TTelaInstalar.PlanoPronto(Sender: TObject);
var
  vComMudanca, vAtualizacoes: integer;
  vErro: string;
begin
  vErro := FTarefa.Erro;
  TelaPrincipal.DescongelarEscolhas;
  TelaPrincipal.FimEspera;
  Liberar;
  if vErro <> '' then
  begin
    // nunca deixa a pagina presa: o erro vai para o log e o Anterior volta
    FPlano := '';
    FNadaAFazer := True;
    lbNext.Caption := cmBotaoInstalar;
    mLogInstall.Lines.Text := Format(cmErroNaRodada, [vErro]);
    lbReinstalar.Visible := False;
    Exit;
  end;
  FNadaAFazer := False;
  if FDesinstalar then
  begin
    lbNext.Caption := cmBotaoDesinstalar;
    mLogInstall.Lines.Text := cmOQueSeraFeito + LineEnding + LineEnding + FPlano +
                              LineEnding + cmCliqueDesinstalar;
  end
  else
  begin
    // o que o plano achou em cada IDE decide o botao: so atualizacoes e
    // "Atualizar"; nada em lugar nenhum nao roda
    vComMudanca := TelaPrincipal.ContarMudancas([Low(TMudancaRAL)..High(TMudancaRAL)] -
                                                [mrNada]);
    vAtualizacoes := TelaPrincipal.ContarMudancas([mrAtualizar, mrVoltar, mrTrocar,
                                                   mrRecompilar]);
    FNadaAFazer := vComMudanca = 0;
    if (vComMudanca > 0) and (vAtualizacoes = vComMudanca) then
      lbNext.Caption := cmBotaoAtualizar
    else
      lbNext.Caption := cmBotaoInstalar;
    if FNadaAFazer then
      mLogInstall.Lines.Text := cmOQueSeraFeito + LineEnding + LineEnding + FPlano +
                                LineEnding + cmNadaAFazerTodas
    else
      mLogInstall.Lines.Text := cmOQueSeraFeito + LineEnding + LineEnding + FPlano +
                                LineEnding + Format(cmCliqueInstalar, [lbNext.Caption]);
  end;
  // desinstalar: o que o instalador ja pos nestas IDEs
  FExistentes := TelaPrincipal.InstalacoesExistentes;
  // so no modo desinstalar (nenhum recurso marcado) o texto aparece; com
  // algum recurso marcado a pagina instala e o texto some
  // reinstalar so muda algo onde a versao e a mesma
  lbReinstalar.Visible := not FDesinstalar and
                          (TelaPrincipal.ContarMudancas([mrNada, mrModificar]) > 0);
  mLogInstall.SelStart := 0;
end;

procedure TTelaInstalar.Bloquear;
begin
  FEmTrabalho := True;
  PermitirAvancar(False);
  lbBack.Enabled := False;
  imBack.Enabled := False;
  imBack.Cursor := crNo;
  lbBack.Cursor := crNo;
  lbReinstalar.Enabled := False;
  lbMigrador.Enabled := False;
end;

procedure TTelaInstalar.LiberarTarefa(AData: PtrInt);
begin
  if FTarefaVelha <> nil then
  begin
    FTarefaVelha.WaitFor;
    FreeAndNil(FTarefaVelha);
  end;
end;

procedure TTelaInstalar.Liberar;
begin
  FEmTrabalho := False;
  // estamos dentro do AoTerminar da tarefa: ela e liberada logo depois
  if FTarefa <> nil then
  begin
    LiberarTarefa(0);
    FTarefaVelha := FTarefa;
    FTarefa := nil;
    Application.QueueAsyncCall(@LiberarTarefa, 0);
  end;
  PermitirAvancar(True);
  lbBack.Enabled := True;
  imBack.Enabled := True;
  imBack.Cursor := crHandPoint;
  lbBack.Cursor := crHandPoint;
  lbReinstalar.Enabled := True;
  lbMigrador.Enabled := True;
end;

destructor TTelaInstalar.Destroy;
begin
  Application.RemoveAsyncCalls(Self);
  // o processo termina com a janela: a thread, se ainda corre, e abandonada
  inherited Destroy;
end;

function TTelaInstalar.Ocupado: boolean;
begin
  Result := FInstalling or FEmTrabalho;
end;

procedure TTelaInstalar.LogarLinha(const ALinha: string);
begin
  // pode vir da thread de trabalho: pela fila
  LinhaNoMemo(mLogInstall, ALinha);
end;

procedure TTelaInstalar.AvisarRuido;
begin
  if TotalRuido(mLogInstall) > 0 then
    mLogInstall.Lines.Add(Format(cmRuidoSoNoArquivo, [TotalRuido(mLogInstall)]));
end;

procedure TTelaInstalar.GravarLog(const AArquivo: string);
var
  vLinhas: TStringList;
begin
  vLinhas := TStringList.Create;
  try
    LinhasCompletas(mLogInstall, vLinhas);
    vLinhas.SaveToFile(AArquivo);
  finally
    vLinhas.Free;
  end;
end;

function TTelaInstalar.SalvarLog(const APrefixo: string): string;
var
  vPasta: string;
begin
  Result := '';
  vPasta := PastaDadosInstalador + 'logs';
  try
    ForceDirectories(vPasta);
    Result := IncludeTrailingPathDelimiter(vPasta) +
              APrefixo + '-' + FormatDateTime('yyyymmdd-hhnnss', Now) + '.log';
    GravarLog(Result);
  except
    Result := '';
  end;
end;

function TTelaInstalar.ValidatePagePrior: boolean;
begin
  Result := not Ocupado;
end;

end.
