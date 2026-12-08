/// Preview page: runs the migration in memory (nothing is written) and shows
/// what would change: the files with the unified diff of each, the items that
/// need the user, the behavior that changed and the errors.
unit RALMig.Tela.Previa;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, contnrs, Controls, StdCtrls, ComCtrls, Forms, Dialogs,
  RALMig.Tipos, RALMig.Tela.Pagina;

type
  /// Preview page.
  TTelaPrevia = class(TTelaMig)
    ckIgnorar: TCheckBox;
    lbIgnorar: TLabel;
    lbResumo: TLabel;
    lbxArquivos: TListBox;
    mmComportamento: TMemo;
    mmDiff: TMemo;
    mmErros: TMemo;
    mmManual: TMemo;
    pcAbas: TPageControl;
    tsArquivos: TTabSheet;
    tsComportamento: TTabSheet;
    tsErros: TTabSheet;
    tsManual: TTabSheet;
    procedure ckIgnorarClick(Sender: TObject);
    procedure lbxArquivosSelectionChange(Sender: TObject; User: boolean);
  private
    FAlterados: TList;
    FAnalisando: boolean;
    FResultado: TResultadoMigracao;
    /// Callback of the engine (worker thread): moves the bar of the mask
    procedure ProgressoMotor(AAtual, ATotal: integer; const ATexto: string);
    procedure SimularPronto(Sender: TObject);
    procedure TrabalhoSimular;
    procedure MostrarComportamento;
    procedure MostrarManual;
    procedure PreencherArquivos;
    procedure PreencherTextos;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure AoMostrar; override;
    procedure AtualizarTextos; override;
    function PodeAvancar(out AMotivo: string): boolean; override;
    function PodeVoltar: boolean; override;

    /// Result of the last simulation (owned by the engine)
    property Resultado: TResultadoMigracao read FResultado;
  end;

implementation

{$R *.lfm}

uses
  RALMig.Relatorio, RALMig.Tela.Mensagens;

{ TTelaPrevia }

constructor TTelaPrevia.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FAlterados := TList.Create;
end;

destructor TTelaPrevia.Destroy;
begin
  FAlterados.Free;
  inherited Destroy;
end;

procedure TTelaPrevia.AoMostrar;
begin
  // analisar o codigo demora: em outra thread, sob a mascara com a barra, e
  // sem Proximo nem Anterior ate acabar
  FAnalisando := True;
  Mudou;
  Trabalhar(cmAnalisando, @TrabalhoSimular, @SimularPronto);
end;

procedure TTelaPrevia.ProgressoMotor(AAtual, ATotal: integer; const ATexto: string);
begin
  // vem da thread de trabalho
  if ATotal > 0 then
    ProgressoDaTarefa(AAtual * 100 div ATotal, ATexto);
end;

procedure TTelaPrevia.TrabalhoSimular;
begin
  FResultado := Estado.Simular(@ProgressoMotor);
end;

procedure TTelaPrevia.SimularPronto(Sender: TObject);
begin
  if ErroTarefa <> '' then
    MessageDlg(cmPreviaTitulo, Format(emTelaTrabalho, [ErroTarefa]), mtError, [mbOK], 0);
  FAlterados.Clear;
  if Estado.Motor.Conjunto <> nil then
    Estado.Motor.Conjunto.ListarAlterados(FAlterados);
  if FResultado <> nil then
    PreencherTextos;
  FAnalisando := False;
  Mudou;
end;

function TTelaPrevia.PodeVoltar: boolean;
begin
  Result := not FAnalisando;
end;

procedure TTelaPrevia.AtualizarTextos;
begin
  inherited AtualizarTextos;
  Titular(cmPreviaTitulo, cmPreviaSub);
  lbIgnorar.Caption := cmIgnorarErros;
  if FResultado <> nil then
    PreencherTextos;
end;

procedure TTelaPrevia.ckIgnorarClick(Sender: TObject);
begin
  Estado.IgnorarErros := ckIgnorar.Checked;
  Mudou;
end;

procedure TTelaPrevia.lbxArquivosSelectionChange(Sender: TObject; User: boolean);
var
  vInd: integer;
begin
  vInd := lbxArquivos.ItemIndex;
  mmDiff.Clear;
  if (vInd >= 0) and (vInd < FAlterados.Count) then
    mmDiff.Text := Estado.DiffDe(TArquivoMigrado(FAlterados[vInd]));
end;

procedure TTelaPrevia.MostrarComportamento;
var
  vInt: integer;
  vItem: TItemComportamento;
  vVisiveis: TList;
  vResumo: string;
begin
  mmComportamento.Clear;
  vVisiveis := TList.Create;
  try
    // so o que vale para a versao de destino: o que uma versao do meio mudou e
    // outra mudou de novo vira um bloco de texto no fim
    ConsolidarComportamentos(FResultado, vVisiveis, vResumo);
    for vInt := 0 to vVisiveis.Count - 1 do
    begin
      vItem := TItemComportamento(vVisiveis[vInt]);
      mmComportamento.Lines.Add(vItem.Descricao);
      if vItem.Fazer <> '' then
        mmComportamento.Lines.Add('  ' + Format(cmItemFazer, [vItem.Fazer]));
      if vItem.Wiki <> '' then
        mmComportamento.Lines.Add('  ' + Format(cmItemWiki, [LinkDaWiki(vItem.Wiki)]));
      mmComportamento.Lines.Add('');
    end;
    if vResumo <> '' then
      mmComportamento.Lines.Add(vResumo);
  finally
    vVisiveis.Free;
  end;
end;

procedure TTelaPrevia.MostrarManual;
var
  vInt, vTrecho: integer;
  vGrupo: TGrupoManual;
  vGrupos: TObjectList;
begin
  mmManual.Clear;
  vGrupos := AgruparManuais(FResultado);
  try
    for vInt := 0 to vGrupos.Count - 1 do
    begin
      vGrupo := TGrupoManual(vGrupos[vInt]);
      // arquivo, linhas e problema, uma vez so, com todas as linhas em que acontece
      LinhasDoGrupo(vGrupo, mmManual.Lines);
      if vGrupo.Fazer <> '' then
        mmManual.Lines.Add(Format(cmItemFazer, [vGrupo.Fazer]));
      for vTrecho := 0 to vGrupo.Trechos.Count - 1 do
        mmManual.Lines.Add(vGrupo.Trechos[vTrecho]);
      if vGrupo.Wiki <> '' then
        mmManual.Lines.Add(Format(cmItemWiki, [LinkDaWiki(vGrupo.Wiki)]));
      mmManual.Lines.Add('');
    end;
  finally
    vGrupos.Free;
  end;
end;

function TTelaPrevia.PodeAvancar(out AMotivo: string): boolean;
begin
  AMotivo := '';
  Result := False;
  if FAnalisando then
    Exit;
  if (FResultado = nil) or (Estado.Motor.Conjunto = nil) then
  begin
    if FResultado <> nil then
      AMotivo := cmPreviaSemConjunto;
    Exit;
  end;
  Result := (FResultado.Erros.Count = 0) or Estado.IgnorarErros;
  if not Result then
    AMotivo := Format(cmPreviaErros, [FResultado.Erros.Count]);
end;

procedure TTelaPrevia.PreencherArquivos;
var
  vInt: integer;
  vArq: TArquivoMigrado;
begin
  lbxArquivos.Items.Clear;
  for vInt := 0 to FAlterados.Count - 1 do
  begin
    vArq := TArquivoMigrado(FAlterados[vInt]);
    if vArq.Novo then
      lbxArquivos.Items.Add(Format(cmArquivoNovo, [vArq.Relativo]))
    else
      lbxArquivos.Items.Add(vArq.Relativo);
  end;
  if lbxArquivos.Items.Count > 0 then
    lbxArquivos.ItemIndex := 0;
  lbxArquivosSelectionChange(lbxArquivos, False);
end;

procedure TTelaPrevia.PreencherTextos;
var
  vDados: TDadosRelatorio;
  vConjunto: TConjuntoArquivos;
  vGrupos: TObjectList;
  vVisiveis: TList;
  vResumo: string;
begin
  vConjunto := Estado.Motor.Conjunto;
  vDados := DadosRelatorio(FResultado, vConjunto, '', '', False);
  lbResumo.Caption := LinhaResumo(vDados);
  tsArquivos.Caption := Format(cmAbaArquivos, [FAlterados.Count]);
  // as abas contam o que aparece: problemas (nao ocorrencias) e comportamentos
  // que valem para o destino
  vGrupos := AgruparManuais(FResultado);
  vVisiveis := TList.Create;
  try
    ConsolidarComportamentos(FResultado, vVisiveis, vResumo);
    tsManual.Caption := Format(cmAbaManual, [vGrupos.Count]);
    tsComportamento.Caption := Format(cmAbaComportamento,
      [vVisiveis.Count + Ord(vResumo <> '')]);
  finally
    vVisiveis.Free;
    vGrupos.Free;
  end;
  tsErros.Caption := Format(cmAbaErros, [FResultado.Erros.Count]);
  tsErros.TabVisible := FResultado.Erros.Count > 0;
  mmErros.Lines.Assign(FResultado.Erros);
  ckIgnorar.Visible := FResultado.Erros.Count > 0;
  lbIgnorar.Visible := ckIgnorar.Visible;
  ckIgnorar.Checked := Estado.IgnorarErros;
  if FResultado.Erros.Count > 0 then
    pcAbas.ActivePage := tsErros
  else
    pcAbas.ActivePage := tsArquivos;
  PreencherArquivos;
  MostrarManual;
  MostrarComportamento;
  if (FAlterados.Count = 0) and (FResultado.Erros.Count = 0) then
    mmDiff.Text := cmNenhumAlterado;
end;

end.
