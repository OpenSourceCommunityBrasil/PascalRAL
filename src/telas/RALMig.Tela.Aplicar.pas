/// Apply page: the safety copy, the git warning and the confirmation; the only
/// page that writes to the disk.
unit RALMig.Tela.Aplicar;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Controls, StdCtrls, Forms, Dialogs, Graphics,
  RALMig.Tela.Estado, RALMig.Tela.Pagina;

type
  /// The only page that writes to the disk.
  TTelaAplicar = class(TTelaMig)
    cbModo: TComboBox;
    lbAvisoGit: TLabel;
    lbAvisoSemCopia: TLabel;
    lbInfoCopia: TLabel;
    lbModo: TLabel;
    lbResumo: TLabel;
    procedure cbModoChange(Sender: TObject);
  private
    FErroGravar: string;
    FGravou: boolean;
    procedure AplicarPronto(Sender: TObject);
    procedure TrabalhoAplicar;
    procedure MostrarAvisos;
    procedure PreencherModos;
  public
    procedure AoMostrar; override;
    function AoAvancar: boolean; override;
    procedure AtualizarTextos; override;
    function RotuloAvancar: string; override;
  end;

implementation

{$R *.lfm}

uses
  RALMig.Copia, RALMig.Mensagens, RALMig.Tela.Mensagens;

{ TTelaAplicar }

procedure TTelaAplicar.AoMostrar;
begin
  // a pasta da copia depende da versao de destino e do que ja existe no disco
  Estado.PastaCopia := Estado.SugerirPastaCopia;
  PreencherModos;
  MostrarAvisos;
end;

function TTelaAplicar.AoAvancar: boolean;
var
  vQuantos: integer;
  vPergunta: string;
begin
  // so segue para o relatorio quando a gravacao (em outra thread) acabar bem:
  // AplicarPronto chama NextPage
  Result := False;
  vQuantos := Estado.ContarAlterados;
  Estado.Modo := TModoAplicacao(cbModo.ItemIndex);
  case Estado.Modo of
    maBackup:
      vPergunta := Format(cmConfirmarCom, [vQuantos, Estado.PastaProjeto]);
    maCopia:
      vPergunta := Format(cmConfirmarCopia, [vQuantos, Estado.PastaCopia]);
  else
    vPergunta := Format(cmConfirmarSem, [vQuantos]);
  end;
  if not Confirmar(cmConfirmarTitulo, vPergunta) then
    Exit;
  Trabalhar(cmGravando, @TrabalhoAplicar, @AplicarPronto);
end;

procedure TTelaAplicar.TrabalhoAplicar;
begin
  FGravou := Estado.Aplicar(FErroGravar);
end;

procedure TTelaAplicar.AplicarPronto(Sender: TObject);
begin
  if ErroTarefa <> '' then
  begin
    FGravou := False;
    FErroGravar := ErroTarefa;
  end;
  if FGravou then
  begin
    if Janela <> nil then
      Janela.NextPage;
  end
  else
    MessageDlg(cmConfirmarTitulo, Format(emTelaGravar, [FErroGravar]), mtError, [mbOK], 0);
end;

procedure TTelaAplicar.AtualizarTextos;
begin
  inherited AtualizarTextos;
  Titular(cmAplicarTitulo, cmAplicarSub);
  lbModo.Caption := cmModoTitulo;
  PreencherModos;
  if Estado.Pasta <> '' then
    MostrarAvisos;
end;

procedure TTelaAplicar.cbModoChange(Sender: TObject);
begin
  Estado.Modo := TModoAplicacao(cbModo.ItemIndex);
  MostrarAvisos;
end;

procedure TTelaAplicar.MostrarAvisos;
var
  vQuantos: integer;
  vDetalhe: string;
begin
  vQuantos := Estado.ContarAlterados;
  if Estado.Modo = maCopia then
    lbResumo.Caption := Format(cmAplicarResumoCopia, [vQuantos, Estado.PastaCopia])
  else if vQuantos = 0 then
    lbResumo.Caption := cmAplicarNada
  else
    lbResumo.Caption := Format(cmAplicarResumo, [vQuantos, Estado.PastaProjeto]);
  case Estado.Modo of
    maBackup:
      lbInfoCopia.Caption := Format(cmCopiaOnde, [Estado.PastaProjeto + PASTA_COPIAS]);
    maCopia:
      lbInfoCopia.Caption := Format(cmInfoCopiaProjeto, [Estado.PastaCopia]);
  else
    lbInfoCopia.Caption := cmInfoDireto;
  end;
  lbAvisoSemCopia.Caption := cmSemCopiaAviso;
  lbAvisoSemCopia.Visible := Estado.Modo = maDireto;
  // o git so interessa quando os arquivos do projeto vao ser sobrescritos
  lbAvisoGit.Visible := (vQuantos > 0) and (Estado.Modo <> maCopia) and
    GitComMudancas(Estado.PastaProjeto, vDetalhe);
  if lbAvisoGit.Visible then
    lbAvisoGit.Caption := Format(wmGitComMudancas, [vDetalhe]);
end;

procedure TTelaAplicar.PreencherModos;
var
  vModo: integer;
begin
  // os textos da lista seguem o idioma: refeitos a cada troca, sem perder a escolha
  vModo := Ord(Estado.Modo);
  cbModo.Items.BeginUpdate;
  try
    cbModo.Items.Clear;
    cbModo.Items.Add(cmModoBackup);
    cbModo.Items.Add(cmModoCopia);
    cbModo.Items.Add(cmModoDireto);
  finally
    cbModo.Items.EndUpdate;
  end;
  cbModo.ItemIndex := vModo;
end;

function TTelaAplicar.RotuloAvancar: string;
begin
  Result := cmAplicar;
end;

end.
