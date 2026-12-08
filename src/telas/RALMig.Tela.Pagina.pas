/// Base of the migrator pages, on the installer's page (RALInst.Tela.Modelo:
/// background, banner, theme switch, image buttons): the two title lines, the
/// reason a blocked Next shows, and what the window asks of a page to walk the
/// migration (skip it, may it go on, what leaving it does, the text of Next).
unit RALMig.Tela.Pagina;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, StdCtrls, ExtCtrls, Graphics, Dialogs,
  RALInst.Tela.Modelo, RALInst.Tela.Tarefa, RALMig.Tela.Estado;

type
  /// What a page asks of the window to run a slow job without freezing: the
  /// wait mask over the pages (PercentualSemBarra = only the spinner).
  IJanelaEspera = interface
    ['{5C0E7B1A-3D2F-4E86-9A41-7B6D0C52E8F3}']
    /// Shows the mask, or just changes its text and bar when it is up
    procedure Esperar(const ATexto: string; APercentual: integer);
    procedure FimEspera;
  end;

  /// Base frame of the migrator pages.
  TTelaMig = class(TTelaModelo)
    lbDescricao: TLabel;
    lbMotivo: TLabel;
    lbTitulo: TLabel;
    /// A label beside a check box or radio button (its FocusControl): a click
    /// on the text is a click on the box, as in the installer
    procedure RotuloDaCaixaClick(Sender: TObject);
  private
    FAoTerminar: TNotifyEvent;
    FErroTarefa: string;
    FProgPercentual: integer;
    FProgTexto: string;
    FSecao: TRTLCriticalSection;
    FEstado: TEstadoMig;
    FOnMudou: TNotifyEvent;
    FTarefa: TTarefa;
    FTarefaVelha: TTarefa;
    procedure AplicarProgresso;
    procedure TarefaPronta(Sender: TObject);
  protected
    /// Runs ATrabalho in another thread under the wait mask (ATexto in its box)
    /// and then AAoTerminar in the main thread, with ErroTarefa set when the job
    /// raised. The job never touches a control: it reads what the page froze
    /// before. Without a window to show the mask (or with TrabalhoSincrono) it
    /// runs at once, in the main thread. False when another job is still on.
    function Trabalhar(const ATexto: string; ATrabalho: TThreadMethod;
      AAoTerminar: TNotifyEvent): boolean;
    /// Moves the bar of the mask (0 to 100) and its text; callable from the job
    procedure ProgressoDaTarefa(APercentual: integer; const ATexto: string);
    /// Message of the exception that stopped the last job ('' when none)
    property ErroTarefa: string read FErroTarefa;
    /// Turns a link (an underlined label that acts as a button) on or off
    procedure HabilitarLink(ALink: TLabel; AValor: boolean);
    /// The page says the buttons must be recomputed
    procedure Mudou;
    /// The two lines at the top of the page
    procedure Titular(const ATitulo, ADescricao: string);
    /// Next: the page may go on and did what leaving it does
    function ValidatePageNext: boolean; override;
    function ValidatePagePrior: boolean; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    /// A job is running under the wait mask
    function Ocupada: boolean;
    /// Leaving to the next page: does what the page does (apply...); False stays
    function AoAvancar: boolean; virtual;
    /// Next and Previous of the page: text, enabled and the reason a blocked
    /// Next shows; AVoltar says whether there is a page to go back to
    procedure AtualizarNavegacao(AVoltar: boolean);
    /// May the user leave to the next page? On False, AMotivo says why (or '')
    function PodeAvancar(out AMotivo: string): boolean; virtual;
    function PodeVoltar: boolean; virtual;
    /// The page is not shown (nothing to ask)
    function Pular: boolean; virtual;
    /// Text of the Next button on this page
    function RotuloAvancar: string; virtual;

    /// The migration the window prepares (set by the window after creating)
    property Estado: TEstadoMig read FEstado write FEstado;
    property OnMudou: TNotifyEvent read FOnMudou write FOnMudou;
  end;

var
  /// Runs every job at once in the main thread (the self-test and the captures
  /// walk the pages without waiting)
  TrabalhoSincrono: boolean = False;

/// Asks a yes/no question with the window's own button texts
function Confirmar(const ATitulo, ATexto: string): boolean;
/// Monospace font of this system
function FonteMono: string;

implementation

{$R *.lfm}

uses
  RALMig.Tela.Mensagens;

function Confirmar(const ATitulo, ATexto: string): boolean;
begin
  Result := QuestionDlg(ATitulo, ATexto, mtConfirmation,
    [mrYes, cmSim, 'IsDefault', mrNo, cmNao], 0) = mrYes;
end;

function FonteMono: string;
begin
  {$IFDEF MSWINDOWS}
  Result := 'Consolas';
  {$ELSE}{$IFDEF DARWIN}
  Result := 'Menlo';
  {$ELSE}
  Result := 'Monospace';
  {$ENDIF}{$ENDIF}
end;

{ TTelaMig }

constructor TTelaMig.Create(AOwner: TComponent);
var
  vInt: integer;
begin
  inherited Create(AOwner);
  InitCriticalSection(FSecao);
  // diff, evidencias e saida do compilador sao texto alinhado por coluna
  for vInt := 0 to Pred(ComponentCount) do
    if Components[vInt] is TMemo then
    begin
      TMemo(Components[vInt]).Font.Name := FonteMono;
      TMemo(Components[vInt]).Font.Size := 9;
    end;
end;

destructor TTelaMig.Destroy;
begin
  FTarefaVelha.Free;
  DoneCriticalSection(FSecao);
  inherited Destroy;
end;

function TTelaMig.Ocupada: boolean;
begin
  Result := FTarefa <> nil;
end;

procedure TTelaMig.AplicarProgresso;
var
  vEspera: IJanelaEspera;
  vTexto: string;
  vPct: integer;
begin
  if FTarefa = nil then
    Exit;
  EnterCriticalSection(FSecao);
  try
    vTexto := FProgTexto;
    vPct := FProgPercentual;
  finally
    LeaveCriticalSection(FSecao);
  end;
  if (GetParentForm(Self) <> nil) and Supports(GetParentForm(Self), IJanelaEspera, vEspera) then
    vEspera.Esperar(vTexto, vPct);
end;

procedure TTelaMig.ProgressoDaTarefa(APercentual: integer; const ATexto: string);
begin
  EnterCriticalSection(FSecao);
  try
    FProgPercentual := APercentual;
    if ATexto <> '' then
      FProgTexto := ATexto;
  finally
    LeaveCriticalSection(FSecao);
  end;
  if GetCurrentThreadID = MainThreadID then
    AplicarProgresso
  else
    TThread.Queue(nil, @AplicarProgresso);
end;

procedure TTelaMig.TarefaPronta(Sender: TObject);
var
  vEspera: IJanelaEspera;
  vFim: TNotifyEvent;
begin
  // a thread ainda esta dentro do Synchronize: ela so e liberada no proximo
  // trabalho (ou ao destruir a pagina)
  FTarefaVelha := FTarefa;
  FTarefa := nil;
  FErroTarefa := FTarefaVelha.Erro;
  if (GetParentForm(Self) <> nil) and Supports(GetParentForm(Self), IJanelaEspera, vEspera) then
    vEspera.FimEspera;
  vFim := FAoTerminar;
  FAoTerminar := nil;
  if Assigned(vFim) then
    vFim(Self);
end;

function TTelaMig.Trabalhar(const ATexto: string; ATrabalho: TThreadMethod;
  AAoTerminar: TNotifyEvent): boolean;
var
  vEspera: IJanelaEspera;
begin
  Result := False;
  if FTarefa <> nil then
    Exit;
  Result := True;
  FErroTarefa := '';
  FAoTerminar := AAoTerminar;
  if TrabalhoSincrono or (GetParentForm(Self) = nil) or
     not Supports(GetParentForm(Self), IJanelaEspera, vEspera) then
  begin
    try
      ATrabalho();
    except
      on E: Exception do
        FErroTarefa := E.Message;
    end;
    if Assigned(AAoTerminar) then
      AAoTerminar(Self);
    Exit;
  end;
  FreeAndNil(FTarefaVelha);
  FProgTexto := ATexto;
  FProgPercentual := -1;
  vEspera.Esperar(ATexto, -1);
  FTarefa := TTarefa.Create(ATrabalho, @TarefaPronta);
end;

function TTelaMig.AoAvancar: boolean;
begin
  Result := True;
end;

procedure TTelaMig.AtualizarNavegacao(AVoltar: boolean);
var
  vMotivo: string;
begin
  lbNext.Caption := RotuloAvancar;
  PermitirAvancar(PodeAvancar(vMotivo));
  lbMotivo.Caption := vMotivo;
  lbMotivo.Visible := vMotivo <> '';
  lbBack.Caption := cmVoltar;
  lbBack.Visible := AVoltar and PodeVoltar;
  imBack.Visible := lbBack.Visible;
end;

procedure TTelaMig.HabilitarLink(ALink: TLabel; AValor: boolean);
begin
  ALink.Enabled := AValor;
  if AValor then
    ALink.Cursor := crHandPoint
  else
    ALink.Cursor := crNo;
end;

procedure TTelaMig.Mudou;
begin
  if Assigned(FOnMudou) then
    FOnMudou(Self);
end;

function TTelaMig.PodeAvancar(out AMotivo: string): boolean;
begin
  AMotivo := '';
  Result := True;
end;

function TTelaMig.PodeVoltar: boolean;
begin
  Result := True;
end;

function TTelaMig.Pular: boolean;
begin
  Result := False;
end;

function TTelaMig.RotuloAvancar: string;
begin
  Result := cmAvancar;
end;

procedure TTelaMig.RotuloDaCaixaClick(Sender: TObject);
var
  vCaixa: TWinControl;
begin
  vCaixa := TLabel(Sender).FocusControl;
  if (vCaixa = nil) or not vCaixa.Enabled or not vCaixa.Visible then
    Exit;
  if vCaixa is TCheckBox then
    TCheckBox(vCaixa).Checked := not TCheckBox(vCaixa).Checked
  else if vCaixa is TRadioButton then
    TRadioButton(vCaixa).Checked := True;
end;

procedure TTelaMig.Titular(const ATitulo, ADescricao: string);
begin
  lbTitulo.Caption := ATitulo;
  lbDescricao.Caption := ADescricao;
end;

function TTelaMig.ValidatePageNext: boolean;
var
  vMotivo: string;
begin
  Result := PodeAvancar(vMotivo) and AoAvancar;
end;

function TTelaMig.ValidatePagePrior: boolean;
begin
  Result := PodeVoltar;
end;

end.
