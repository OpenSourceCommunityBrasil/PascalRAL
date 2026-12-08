/// Wait mask: a control over the window (below the banner, so the close button
/// stays reachable) that shows the window as it was, darkened, with a box
/// "Carregando..." and a spinner. It is a windowed control, so it also takes
/// every click and key that would reach the pages below. A control cannot be
/// translucent in the LCL, so the mask paints a snapshot of the window with the
/// colors dimmed by hand.
unit RALInst.Tela.Espera;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Types, Controls, Forms, ExtCtrls, Graphics, GraphType,
  IntfGraphics, FPImage, LCLType;

type

  { TMascaraEspera }

  TMascaraEspera = class(TCustomControl)
  private
    FAngulo: integer;
    FFundo: TBitmap;
    FProgresso: integer;
    FTempo: TTimer;
    FTexto: string;
    FTopo: integer;
    /// Is the picture all black (the widgetset did not paint it)?
    function Vazio(ABitmap: TBitmap): boolean;
    /// Gray with dots, drawn once: stands in for the picture of the window
    procedure CriarVidroFosco;
    procedure Girar(Sender: TObject);
    /// After the layout of the page below: the picture of the window
    procedure Retratar(AData: PtrInt);
    procedure Escurecer(ABitmap: TBitmap);
  protected
    procedure Paint; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    /// Covers AForm from ATopo down; ATexto goes in the box
    procedure Mostrar(AForm: TCustomForm; ATopo: integer; const ATexto: string);
    procedure Esconder;
    /// Changes the text of the box while the mask is up
    procedure TrocarTexto(const ATexto: string);
    /// The bar of the box: 0 to 100, or -1 for none (only the spinner)
    procedure TrocarProgresso(APercentual: integer);
    function Visivel: boolean;
  end;

implementation

{ TMascaraEspera }

constructor TMascaraEspera.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FProgresso := -1;
  ControlStyle := ControlStyle + [csOpaque];
  Visible := False;
  FTempo := TTimer.Create(Self);
  FTempo.Enabled := False;
  FTempo.Interval := 90;
  FTempo.OnTimer := @Girar;
  Cursor := crHourGlass;
end;

destructor TMascaraEspera.Destroy;
begin
  FFundo.Free;
  inherited Destroy;
end;

procedure TMascaraEspera.Escurecer(ABitmap: TBitmap);
var
  vImg: TLazIntfImage;
  vX, vY: integer;
  vCor: TFPColor;
begin
  vImg := ABitmap.CreateIntfImage;
  try
    for vY := 0 to vImg.Height - 1 do
      for vX := 0 to vImg.Width - 1 do
      begin
        vCor := vImg.Colors[vX, vY];
        vCor.Red := vCor.Red * 55 div 100;
        vCor.Green := vCor.Green * 55 div 100;
        vCor.Blue := vCor.Blue * 55 div 100;
        vImg.Colors[vX, vY] := vCor;
      end;
    ABitmap.LoadFromIntfImage(vImg);
  finally
    vImg.Free;
  end;
end;

procedure TMascaraEspera.Esconder;
begin
  FTempo.Enabled := False;
  Visible := False;
  FreeAndNil(FFundo);
end;

procedure TMascaraEspera.Girar(Sender: TObject);
begin
  FAngulo := (FAngulo + 1) mod 12;
  Invalidate;
end;

procedure TMascaraEspera.Mostrar(AForm: TCustomForm; ATopo: integer;
  const ATexto: string);
begin
  FTexto := ATexto;
  FProgresso := -1;
  FTopo := ATopo;
  FreeAndNil(FFundo);
  Parent := AForm;
  SetBounds(0, ATopo, AForm.ClientWidth, AForm.ClientHeight - ATopo);
  Anchors := [akLeft, akTop, akRight, akBottom];
  Visible := True;
  BringToFront;
  FTempo.Enabled := True;
  Invalidate;
  // o retrato da janela espera o layout da pagina (recem trocada)
  Application.QueueAsyncCall(@Retratar, 0);
end;

procedure TMascaraEspera.CriarVidroFosco;
var
  vX, vY: integer;
begin
  FreeAndNil(FFundo);
  FFundo := TBitmap.Create;
  FFundo.SetSize(Width, Height);
  FFundo.Canvas.Brush.Color := $00585858;
  FFundo.Canvas.FillRect(0, 0, Width, Height);
  vY := 0;
  while vY < Height do
  begin
    vX := (vY div 3) mod 2 * 3;
    while vX < Width do
    begin
      FFundo.Canvas.Pixels[vX, vY] := $00787878;
      Inc(vX, 6);
    end;
    Inc(vY, 3);
  end;
end;

function TMascaraEspera.Vazio(ABitmap: TBitmap): boolean;
var
  vX, vY: integer;
begin
  Result := True;
  for vY := 1 to 8 do
    for vX := 1 to 8 do
      if ABitmap.Canvas.Pixels[ABitmap.Width * vX div 9, ABitmap.Height * vY div 9] <>
         clBlack then
        Exit(False);
end;

procedure TMascaraEspera.Retratar(AData: PtrInt);
var
  vTudo: TBitmap;
  vForm: TCustomForm;
begin
  if not Visible then
    Exit;
  vForm := GetParentForm(Self);
  if vForm = nil then
    Exit;
  try
    // fora da imagem para a mascara nao entrar nela
    Visible := False;
    try
      vTudo := vForm.GetFormImage;
    finally
      Visible := True;
    end;
    try
      FFundo := TBitmap.Create;
      FFundo.SetSize(Width, Height);
      FFundo.Canvas.CopyRect(Rect(0, 0, Width, Height), vTudo.Canvas,
        Rect(0, FTopo, Width, FTopo + Height));
    finally
      vTudo.Free;
    end;
    // algumas interfaces entregam a imagem preta: sem retrato, cor lisa
    if Vazio(FFundo) then
      CriarVidroFosco
    else
      Escurecer(FFundo);
  except
    FreeAndNil(FFundo);
  end;
  Invalidate;
end;

procedure TMascaraEspera.Paint;
var
  vCaixa: TRect;
  vInt, vCx, vCy: integer;
  vAng: double;
  vTam: TSize;
  vAltura: integer;
begin
  if FFundo <> nil then
    Canvas.Draw(0, 0, FFundo)
  else
  begin
    Canvas.Brush.Color := $00585858;
    Canvas.FillRect(0, 0, Width, Height);
  end;
  Canvas.Font.Size := 14;
  Canvas.Font.Style := [fsBold];
  vTam := Canvas.TextExtent(FTexto);
  vCaixa.Left := (Width - (vTam.cx + 90)) div 2;
  vCaixa.Right := vCaixa.Left + vTam.cx + 90;
  vAltura := 70;
  if FProgresso >= 0 then
    vAltura := 98;
  vCaixa.Top := (Height - vAltura) div 2;
  vCaixa.Bottom := vCaixa.Top + vAltura;
  Canvas.Brush.Color := clWhite;
  Canvas.Pen.Color := clSilver;
  Canvas.RoundRect(vCaixa, 16, 16);
  // spinner: doze pontos, o mais forte anda
  vCx := vCaixa.Left + 35;
  vCy := vCaixa.Top + 35;
  Canvas.Pen.Style := psClear;
  for vInt := 0 to 11 do
  begin
    vAng := vInt * Pi / 6;
    case (vInt - FAngulo + 12) mod 12 of
      0: Canvas.Brush.Color := $00606060;
      1: Canvas.Brush.Color := $00909090;
      2: Canvas.Brush.Color := $00B0B0B0;
    else
      Canvas.Brush.Color := $00E0E0E0;
    end;
    Canvas.Ellipse(vCx + Round(Sin(vAng) * 18) - 4, vCy - Round(Cos(vAng) * 18) - 4,
      vCx + Round(Sin(vAng) * 18) + 4, vCy - Round(Cos(vAng) * 18) + 4);
  end;
  Canvas.Pen.Style := psSolid;
  Canvas.Brush.Style := bsClear;
  Canvas.Font.Color := clBlack;
  Canvas.TextOut(vCaixa.Left + 70, vCaixa.Top + (70 - vTam.cy) div 2, FTexto);
  Canvas.Brush.Style := bsSolid;
  if FProgresso >= 0 then
  begin
    // a barra de progresso, sob o texto
    Canvas.Pen.Color := clSilver;
    Canvas.Brush.Color := $00F0F0F0;
    Canvas.Rectangle(vCaixa.Left + 20, vCaixa.Bottom - 26, vCaixa.Right - 20,
      vCaixa.Bottom - 12);
    Canvas.Brush.Color := $0000A000;
    Canvas.Pen.Style := psClear;
    Canvas.Rectangle(vCaixa.Left + 21, vCaixa.Bottom - 25,
      vCaixa.Left + 21 + (vCaixa.Right - vCaixa.Left - 41) * FProgresso div 100,
      vCaixa.Bottom - 11);
    Canvas.Pen.Style := psSolid;
  end;
end;

procedure TMascaraEspera.TrocarProgresso(APercentual: integer);
begin
  if APercentual > 100 then
    APercentual := 100;
  if APercentual < -1 then
    APercentual := -1;
  FProgresso := APercentual;
  Invalidate;
end;

procedure TMascaraEspera.TrocarTexto(const ATexto: string);
begin
  FTexto := ATexto;
  Invalidate;
end;

function TMascaraEspera.Visivel: boolean;
begin
  Result := Visible;
end;

end.
