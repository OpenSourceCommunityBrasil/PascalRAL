/// Dicas (hints) do instalador desenhadas dentro da propria janela. No GTK3
/// sob Wayland a janela de dica do LCL e uma janela de verdade: ao aparecer a
/// janela principal perde o foco e o LCL esconde a dica na hora. Esta dica e um
/// painel filho do formulario, que nao mexe no foco e nao some sozinho antes
/// do tempo. Enquanto o mouse anda sobre o mesmo controle e o texto da dica nao
/// muda, a dica fica onde esta (nao pisca); mudou o texto (um controle que
/// troca o Hint conforme o item sob o mouse), a dica nova toma o lugar.
unit RALInst.Tela.Dicas;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Types, Controls, Forms, ExtCtrls, StdCtrls, Graphics,
  LCLType, LCLIntf, LCLVersion, LMessages;

type

  { TDicaPropria }

  TDicaPropria = class(TComponent)
  private
    FControle: TControl;
    FPainel: TPanel;
    FRotulo: TLabel;
    FTempo: TTimer;
    FTexto: string;
    FUltimoControle: TControl;
    FUltimoX: integer;
    FUltimoY: integer;
    procedure Esconder;
    /// The input event of the LCL: the message from Lazarus 5 on, only its
    /// number before (the release is built with Lazarus 4)
    {$IF LCL_FULLVERSION >= 5000000}
    procedure EntradaDoUsuario(Sender: TObject; var Msg: TLMessage);
    {$ELSE}
    procedure EntradaDoUsuario(Sender: TObject; Msg: Cardinal);
    {$ENDIF}
    procedure TratarEntrada(Sender: TObject; AMsg: Cardinal; const APonto: TPoint);
    procedure Mostrar(var HintStr: string; var CanShow: boolean;
      var HintInfo: THintInfo);
    procedure TempoEsgotado(Sender: TObject);
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
  end;

const
  /// How long a hint stays on screen, besides the time to read each character
  TempoDicaMs = 12000;
  TempoDicaPorLetraMs = 60;
  /// Widest hint, in pixels
  LarguraMaximaDica = 320;

implementation

{ TDicaPropria }

constructor TDicaPropria.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FTempo := TTimer.Create(Self);
  FTempo.Enabled := False;
  FTempo.OnTimer := @TempoEsgotado;
  Application.AddOnShowHintHandler(@Mostrar);
  Application.AddOnUserInputHandler(@EntradaDoUsuario);
end;

destructor TDicaPropria.Destroy;
begin
  if Application <> nil then
  begin
    Application.RemoveOnShowHintHandler(@Mostrar);
    Application.RemoveOnUserInputHandler(@EntradaDoUsuario);
  end;
  inherited Destroy;
end;

procedure TDicaPropria.Esconder;
begin
  FTempo.Enabled := False;
  FControle := nil;
  FTexto := '';
  if FPainel <> nil then
    FPainel.Visible := False;
end;

{$IF LCL_FULLVERSION >= 5000000}
procedure TDicaPropria.EntradaDoUsuario(Sender: TObject; var Msg: TLMessage);
begin
  TratarEntrada(Sender, Msg.Msg, Point(TLMMouse(Msg).XPos, TLMMouse(Msg).YPos));
end;
{$ELSE}
procedure TDicaPropria.EntradaDoUsuario(Sender: TObject; Msg: Cardinal);
var
  vPonto: TPoint;
begin
  vPonto := Point(0, 0);
  if (Msg = LM_MOUSEMOVE) and (Sender is TControl) then
    vPonto := TControl(Sender).ScreenToClient(Mouse.CursorPos);
  TratarEntrada(Sender, Msg, vPonto);
end;
{$ENDIF}

procedure TDicaPropria.TratarEntrada(Sender: TObject; AMsg: Cardinal;
  const APonto: TPoint);
begin
  if (AMsg = LM_MOUSEMOVE) and (Sender is TControl) then
  begin
    FUltimoControle := TControl(Sender);
    FUltimoX := APonto.X;
    FUltimoY := APonto.Y;
  end;
  if FControle = nil then
    Exit;
  // o mouse andando sobre o mesmo controle, com o mesmo texto, mantem a dica;
  // qualquer outra entrada (clique, tecla, outro controle, outro texto) a esconde
  if (AMsg = LM_MOUSEMOVE) and (Sender = FControle) and
    (FControle.Hint = FTexto) then
    Exit;
  Esconder;
end;

procedure TDicaPropria.Mostrar(var HintStr: string; var CanShow: boolean;
  var HintInfo: THintInfo);
var
  vForm: TCustomForm;
  vControle, vNo: TControl;
  vX, vY, vLargura, vAltura: integer;
  vRect: TRect;
begin
  vControle := HintInfo.HintControl;
  if vControle = nil then
    Exit;
  vForm := GetParentForm(vControle);
  if (vForm = nil) or (HintStr = '') then
    Exit;
  // a dica do LCL fica de fora
  CanShow := False;
  // o mesmo controle com o mesmo texto: so renova o tempo (nada de piscar)
  if (FPainel <> nil) and FPainel.Visible and (FControle = vControle) and
    (FTexto = HintStr) then
  begin
    FTempo.Enabled := False;
    FTempo.Enabled := True;
    Exit;
  end;

  if FPainel = nil then
  begin
    FPainel := TPanel.Create(Self);
    FPainel.BevelOuter := bvNone;
    FPainel.BorderStyle := bsSingle;
    FPainel.Color := clInfoBk;
    FPainel.ParentBackground := False;
    FRotulo := TLabel.Create(FPainel);
    FRotulo.Parent := FPainel;
    FRotulo.AutoSize := False;
    FRotulo.WordWrap := True;
    FRotulo.Font.Color := clInfoText;
  end;
  FPainel.Visible := False;
  FPainel.Parent := vForm;

  // o tamanho do texto, com quebra de linha, medido na mao (o AutoSize do
  // TLabel so recalcula depois do layout e deixava o quadro cortando o texto)
  vForm.Canvas.Font.Assign(FRotulo.Font);
  vRect := Rect(0, 0, LarguraMaximaDica, 0);
  DrawText(vForm.Canvas.Handle, PChar(HintStr), Length(HintStr), vRect,
    DT_CALCRECT or DT_WORDBREAK or DT_NOPREFIX);
  vLargura := vRect.Right - vRect.Left + 4;
  vAltura := vRect.Bottom - vRect.Top + 2;
  FRotulo.SetBounds(6, 4, vLargura, vAltura);
  FRotulo.Caption := HintStr;
  FPainel.SetBounds(0, 0, vLargura + 12, vAltura + 8);

  // posicao relativa ao formulario (sem coordenadas de tela, que o Wayland
  // nao entrega): perto do mouse num controle grande (arvore, lista), embaixo
  // do controle num pequeno
  if (FUltimoControle = HintInfo.HintControl) and
    ((vControle.Height > 60) or (vControle.Width > 320)) then
  begin
    vX := FUltimoX + 12;
    vY := FUltimoY + 22;
  end
  else
  begin
    vX := 0;
    vY := vControle.Height + 2;
  end;
  vNo := vControle;
  while (vNo <> nil) and (vNo <> vForm) do
  begin
    Inc(vX, vNo.Left);
    Inc(vY, vNo.Top);
    vNo := vNo.Parent;
  end;
  if vX + FPainel.Width > vForm.ClientWidth then
    vX := vForm.ClientWidth - FPainel.Width;
  if vX < 0 then
    vX := 0;
  if vY + FPainel.Height > vForm.ClientHeight then
    vY := vY - FPainel.Height - 44;
  if vY < 0 then
    vY := 0;
  FPainel.Left := vX;
  FPainel.Top := vY;
  FPainel.Visible := True;
  FPainel.BringToFront;

  FControle := vControle;
  FTexto := HintStr;
  FTempo.Enabled := False;
  FTempo.Interval := TempoDicaMs + TempoDicaPorLetraMs * Length(HintStr);
  FTempo.Enabled := True;
end;

procedure TDicaPropria.TempoEsgotado(Sender: TObject);
begin
  Esconder;
end;

end.
