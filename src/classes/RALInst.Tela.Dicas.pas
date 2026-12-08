/// Dicas (hints) do instalador desenhadas dentro da propria janela. No GTK3
/// sob Wayland a janela de dica do LCL e uma janela de verdade: ao aparecer a
/// janela principal perde o foco e o LCL esconde a dica na hora. Esta dica e um
/// painel filho do formulario, que nao mexe no foco e nao some sozinho antes
/// do tempo.
unit RALInst.Tela.Dicas;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Controls, Forms, ExtCtrls, StdCtrls, Graphics, LMessages;

type

  { TDicaPropria }

  TDicaPropria = class(TComponent)
  private
    FControle: TControl;
    FPainel: TPanel;
    FRotulo: TLabel;
    FTempo: TTimer;
    procedure Esconder;
    procedure EntradaDoUsuario(Sender: TObject; var Msg: TLMessage);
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
  if FPainel <> nil then
    FPainel.Visible := False;
end;

procedure TDicaPropria.EntradaDoUsuario(Sender: TObject; var Msg: TLMessage);
begin
  if FControle = nil then
    Exit;
  // o mouse andando sobre o mesmo controle mantem a dica; qualquer outra
  // entrada (clique, tecla, outro controle) a esconde
  if (Msg.Msg = LM_MOUSEMOVE) and (Sender = FControle) then
    Exit;
  Esconder;
end;

procedure TDicaPropria.Mostrar(var HintStr: string; var CanShow: boolean;
  var HintInfo: THintInfo);
var
  vForm: TCustomForm;
  vControle: TControl;
  vX, vY, vLargura: integer;
begin
  vControle := HintInfo.HintControl;
  if vControle = nil then
    Exit;
  vForm := GetParentForm(vControle);
  if (vForm = nil) or (HintStr = '') then
    Exit;
  if FPainel = nil then
  begin
    FPainel := TPanel.Create(Self);
    FPainel.BevelOuter := bvNone;
    FPainel.BorderStyle := bsSingle;
    FPainel.Color := clInfoBk;
    FPainel.ParentBackground := False;
    FRotulo := TLabel.Create(FPainel);
    FRotulo.Parent := FPainel;
    FRotulo.WordWrap := True;
    FRotulo.AutoSize := True;
    FRotulo.Font.Color := clInfoText;
    FRotulo.SetBounds(6, 4, 300, 20);
  end;
  FPainel.Visible := False;
  FPainel.Parent := vForm;
  vForm.Canvas.Font.Assign(FRotulo.Font);
  vLargura := vForm.Canvas.TextWidth(HintStr) + 4;
  if vLargura > 300 then
    vLargura := 300;
  FRotulo.AutoSize := False;
  FRotulo.Width := vLargura;
  FRotulo.Caption := HintStr;
  FRotulo.AutoSize := True;
  FPainel.SetBounds(0, 0, FRotulo.Width + 12, FRotulo.Height + 8);

  // posicao relativa ao formulario (sem coordenadas de tela, que o Wayland
  // nao entrega): embaixo do controle, dentro da janela
  vX := 0;
  vY := vControle.Height + 2;
  while (vControle <> nil) and (vControle <> vForm) do
  begin
    Inc(vX, vControle.Left);
    Inc(vY, vControle.Top);
    vControle := vControle.Parent;
  end;
  if vX + FPainel.Width > vForm.ClientWidth then
    vX := vForm.ClientWidth - FPainel.Width;
  if vX < 0 then
    vX := 0;
  if vY + FPainel.Height > vForm.ClientHeight then
    vY := vY - FPainel.Height - HintInfo.HintControl.Height - 4;
  if vY < 0 then
    vY := 0;
  FPainel.Left := vX;
  FPainel.Top := vY;
  FPainel.Visible := True;
  FPainel.BringToFront;

  FControle := HintInfo.HintControl;
  FTempo.Enabled := False;
  FTempo.Interval := TempoDicaMs + TempoDicaPorLetraMs * Length(HintStr);
  FTempo.Enabled := True;
  // a dica do LCL fica de fora
  CanShow := False;
end;

procedure TDicaPropria.TempoEsgotado(Sender: TObject);
begin
  Esconder;
end;

end.
