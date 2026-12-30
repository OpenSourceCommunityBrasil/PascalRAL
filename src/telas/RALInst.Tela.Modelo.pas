/// Base of every installer page: banner, theme switch, Next and Previous
/// buttons, and the language, theme and IDE kind each page follows. The
/// migrator window (migrador/) builds its pages on it too: a page talks to its
/// window only through IJanelaModelo.
unit RALInst.Tela.Modelo;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Types, Forms, Controls, ExtCtrls, StdCtrls, Graphics,
  {$IFDEF LCLGTK3} Gtk3Widgets, LazGLib2, LazGtk3, LazGdk3, {$ENDIF}
  RALInst.Tela.Temas;

type
  /// Asked before the window closes by the X button: False keeps it open
  /// (while a run is on the user is asked first)
  TPodeFechar = function: boolean of object;

  /// What a page asks of the window it lives in (the installer's and the
  /// migrator's).
  IJanelaModelo = interface
    ['{AA077F63-2B52-40E9-BE4F-8A7A3F899D81}']
    /// Hint of the theme button while ATema is on: the theme it leads to
    function DicaTema(ATema: TThemes): string;
    procedure NextPage;
    procedure PriorPage;
    procedure SetLanguage(AValue: TLanguages);
    procedure SetTheme(AValue: TThemes);
    /// The line under the banner (program and version)
    function TextoVersao: string;
  end;

  /// Base frame of the installer pages.
  TTelaModelo = class(TFrame)
    imBack: TImage;
    imBanner: TImage;
    imClose: TImage;
    imFundo: TImage;
    imNext: TImage;
    imTheme: TImage;
    lbBack: TLabel;
    lbNext: TLabel;
    lVersion: TLabel;
    Panel1: TPanel;
    procedure imBannerMouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    procedure imBannerMouseMove(Sender: TObject; Shift: TShiftState; X,
      Y: Integer);
    procedure imBannerMouseUp(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    procedure imCloseClick(Sender: TObject);
    procedure imThemeClick(Sender: TObject);
    procedure lbBackClick(Sender: TObject);
    procedure lbNextClick(Sender: TObject);
  private
    FIDE: integer;
    FLanguage: TLanguages;
    /// Window drag: the cursor and the window at the mouse down, in screen
    /// coordinates (the X/Y of the event move with the window)
    FArrastando: boolean;
    FCursorInicial: TPoint;
    /// The page background as the screen shows it, for PintarFundo; nil until
    /// it is needed and after the theme changes
    FFundoPronto: TBitmap;
    FJanelaInicial: TPoint;
    FTheme: TThemes;
  protected
    /// Places the controls side by side, centered in the page, AEspaco apart
    /// (in 96-DPI pixels); invisible ones are skipped
    procedure CentralizarLadoALado(const AControles: array of TControl;
      AEspaco: integer);
    /// The theme button hint names the theme it leads to
    procedure DicaDoTema;
    /// Makes an image draw its picture scaled to its own size (AWidth x
    /// AHeight at 96 DPI), so it follows the screen scale
    procedure DimensionarImagem(AImagem: TImage; AWidth, AHeight: integer);
    /// OnPaint of a panel or scroll box over the page: draws the piece of the
    /// page background behind it, so it looks transparent. GTK already leaves
    /// them transparent; Windows fills them with the button color, where the
    /// white texts of the dark theme cannot be read
    procedure PintarFundo(Sender: TObject);
    /// F15: the next button lights up or not (a choice that would install a
    /// broken RAL leaves it off; the page says why)
    procedure PermitirAvancar(APermitido: boolean);
    /// Puts AAnel (a ring picture) centered around AAlvo
    procedure EnvolverImagem(AAnel, AAlvo: TImage);
    /// The window the page lives in; nil while it has none
    function Janela: IJanelaModelo;
    /// Keeps a text exactly over its button picture, at any screen scale
    procedure SobreporRotulo(ARotulo: TLabel; AImagem: TImage);
    procedure SetIDE(AValue: integer); virtual;
    procedure SetLanguage(AValue: TLanguages); virtual;
    procedure SetTheme(AValue: TThemes); virtual;
    /// May the user leave to the next page?
    function ValidatePageNext: boolean; virtual;
    /// May the user go back to the previous page?
    function ValidatePagePrior: boolean; virtual;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    /// The page has just appeared: time to load what depends on the previous
    /// pages (versions, plan)
    procedure AoMostrar; virtual;
    /// Rewrites the texts set in code; called after every language change,
    /// once the .lfm texts are already translated
    procedure AtualizarTextos; virtual;

  published
    /// 0 - Delphi, 1 - Lazarus, 2 - both
    property IDE: integer read FIDE write SetIDE;
    property Language: TLanguages read FLanguage write SetLanguage;
    property Theme: TThemes read FTheme write SetTheme;
  end;

  /// Class of a page, to create them all the same way.
  TTelaModeloClass = class of TTelaModelo;

var
  /// Set by the main window
  PodeFecharAgora: TPodeFechar = nil;

/// Lets go of every mouse capture and toolkit grab the window may still hold.
/// A click cut short by the focus leaving the window (or by a window-manager
/// drag, on Wayland) never gets its mouse-up, and the grab it left behind
/// swallows every later click: the window looks alive and answers nothing.
/// Called when the application loses and regains the focus.
procedure SoltarEntrada;

implementation

{$R *.lfm}

procedure SoltarEntrada;
{$IFDEF LCLGTK3}
var
  vGrab: PGtkWidget;
  vInt: integer;
  vModal: boolean;
{$ENDIF}
begin
  if GetCaptureControl <> nil then
    SetCaptureControl(nil);
  {$IFDEF LCLGTK3}
  // o grab de uma janela modal aberta nao e perdido: e ele que a prende
  vModal := False;
  for vInt := 0 to Pred(Screen.CustomFormCount) do
    if fsModal in Screen.CustomForms[vInt].FormState then
      vModal := True;
  if vModal then
    Exit;
  vGrab := gtk_grab_get_current;
  if vGrab <> nil then
    gtk_grab_remove(vGrab);
  {$ENDIF}
end;

{ TTelaModelo }

constructor TTelaModelo.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  // o banner acompanha a largura da pagina; o texto dos botoes fica sempre
  // sobre a figura deles, qualquer que seja a escala da tela
  imBanner.Align := alClient;
  imBanner.Center := True;
  // com o banner em alClient, os botoes do canto tem que ficar por cima dele,
  // senao o clique cai no banner (que arrasta a janela)
  imTheme.BringToFront;
  imClose.BringToFront;
  imNext.Stretch := True;
  imBack.Stretch := True;
  SobreporRotulo(lbNext, imNext);
  SobreporRotulo(lbBack, imBack);
end;

destructor TTelaModelo.Destroy;
begin
  FreeAndNil(FFundoPronto);
  inherited Destroy;
end;

procedure TTelaModelo.imCloseClick(Sender: TObject);
var
  vJanela: TCustomForm;
begin
  vJanela := GetParentForm(Self);
  if vJanela = nil then
    Exit;
  if Assigned(PodeFecharAgora) and not PodeFecharAgora() then
    Exit;
  vJanela.Close;
  // a janela sem borda no Linux nem sempre sai so com o Close
  Application.Terminate;
end;

procedure TTelaModelo.imBannerMouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
var
  vJanela: TCustomForm;
  vPos: TPoint;
  {$IFDEF LCLGTK3}
  vEvento: PGdkEvent;
  vRaizX, vRaizY: gdouble;
  {$ENDIF}
begin
  vJanela := GetParentForm(Self);
  if (Button <> mbLeft) or (vJanela = nil) then
    Exit;
  // o X sobre o banner: o arrasto engoliria o clique
  if PtInRect(imClose.BoundsRect, Point(X, Y)) then
  begin
    imCloseClick(imClose);
    Exit;
  end;
  vPos := imBanner.ClientToScreen(Point(X, Y));
  {$IFDEF LCLGTK3}
  // no GTK3 (e no Wayland) o programa nao posiciona a propria janela: quem
  // move e o gerenciador de janelas, a partir do clique
  vRaizX := vPos.X;
  vRaizY := vPos.Y;
  vEvento := gtk_get_current_event;
  if vEvento <> nil then
  begin
    gdk_event_get_root_coords(vEvento, @vRaizX, @vRaizY);
    gdk_event_free(vEvento);
  end;
  FArrastando := False;
  gtk_window_begin_move_drag(PGtkWindow(TGtk3Widget(vJanela.Handle).Widget), 1,
    Round(vRaizX), Round(vRaizY), gtk_get_current_event_time);
  Exit;
  {$ENDIF}
  FCursorInicial := vPos;
  FJanelaInicial := Point(vJanela.Left, vJanela.Top);
  FArrastando := True;
  SetCaptureControl(imBanner);
end;

procedure TTelaModelo.imBannerMouseMove(Sender: TObject; Shift: TShiftState; X,
  Y: Integer);
var
  vJanela: TCustomForm;
  vPos, vNovo: TPoint;
  vTela: TRect;
begin
  vJanela := GetParentForm(Self);
  if (not FArrastando) or (vJanela = nil) or not (ssLeft in Shift) then
    Exit;
  vPos := imBanner.ClientToScreen(Point(X, Y));
  vTela := Screen.DesktopRect;
  // coordenada fora da area de trabalho e lixo do widgetset: ignora
  if not PtInRect(vTela, vPos) then
    Exit;
  vNovo.X := FJanelaInicial.X + vPos.X - FCursorInicial.X;
  vNovo.Y := FJanelaInicial.Y + vPos.Y - FCursorInicial.Y;
  // sempre sobra um pedaco do banner dentro da area de trabalho
  if vNovo.X + vJanela.Width < vTela.Left + 60 then
    vNovo.X := vTela.Left + 60 - vJanela.Width;
  if vNovo.X > vTela.Right - 60 then
    vNovo.X := vTela.Right - 60;
  if vNovo.Y < vTela.Top then
    vNovo.Y := vTela.Top;
  if vNovo.Y > vTela.Bottom - 40 then
    vNovo.Y := vTela.Bottom - 40;
  if (vNovo.X <> vJanela.Left) or (vNovo.Y <> vJanela.Top) then
    vJanela.SetBounds(vNovo.X, vNovo.Y, vJanela.Width, vJanela.Height);
end;

procedure TTelaModelo.imBannerMouseUp(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
begin
  FArrastando := False;
  SetCaptureControl(nil);
end;

procedure TTelaModelo.imThemeClick(Sender: TObject);
begin
  if Janela = nil then
    Exit;
  if FTheme = tDark then
    Janela.SetTheme(tLight)
  else
    Janela.SetTheme(tDark);
end;

procedure TTelaModelo.lbBackClick(Sender: TObject);
begin
  if (Janela <> nil) and ValidatePagePrior then
    Janela.PriorPage;
end;

procedure TTelaModelo.lbNextClick(Sender: TObject);
begin
  if not lbNext.Enabled then
    Exit;
  if (Janela <> nil) and ValidatePageNext then
    Janela.NextPage;
end;

procedure TTelaModelo.PintarFundo(Sender: TObject);
var
  vControle: TCustomControl;
  vOrigem, vFundo: TPoint;
begin
  if (FFundoPronto <> nil) and ((FFundoPronto.Width <> imFundo.Width) or
     (FFundoPronto.Height <> imFundo.Height)) then
    FreeAndNil(FFundoPronto);
  if FFundoPronto = nil then
  begin
    FFundoPronto := TBitmap.Create;
    FFundoPronto.SetSize(imFundo.Width, imFundo.Height);
    // a figura do tema claro e translucida: por baixo vai a cor da pagina
    FFundoPronto.Canvas.Brush.Color := GetRGBColorResolvingParent;
    FFundoPronto.Canvas.FillRect(0, 0, imFundo.Width, imFundo.Height);
    if imFundo.Picture.Graphic <> nil then
      FFundoPronto.Canvas.StretchDraw(Rect(0, 0, imFundo.Width, imFundo.Height),
                                      imFundo.Picture.Graphic);
  end;
  vControle := TCustomControl(Sender);
  vOrigem := vControle.ClientToScreen(Point(0, 0));
  vFundo := imFundo.ClientToScreen(Point(0, 0));
  vControle.Canvas.Draw(vFundo.X - vOrigem.X, vFundo.Y - vOrigem.Y, FFundoPronto);
end;

procedure TTelaModelo.PermitirAvancar(APermitido: boolean);
begin
  lbNext.Enabled := APermitido;
  imNext.Enabled := APermitido;
  // a figura do botao nao fica cinza sozinha
  if APermitido then
    imNext.Cursor := crHandPoint
  else
    imNext.Cursor := crNo;
  lbNext.Cursor := imNext.Cursor;
end;

procedure TTelaModelo.CentralizarLadoALado(const AControles: array of TControl;
  AEspaco: integer);
var
  vInt, vTotal, vLeft, vVisiveis: integer;
begin
  vTotal := 0;
  vVisiveis := 0;
  for vInt := Low(AControles) to High(AControles) do
    if AControles[vInt].Visible then
    begin
      Inc(vTotal, AControles[vInt].Width);
      Inc(vVisiveis);
    end;
  if vVisiveis = 0 then
    Exit;
  Inc(vTotal, Scale96ToForm(AEspaco) * (vVisiveis - 1));
  vLeft := (ClientWidth - vTotal) div 2;
  for vInt := Low(AControles) to High(AControles) do
    if AControles[vInt].Visible then
    begin
      AControles[vInt].Left := vLeft;
      Inc(vLeft, AControles[vInt].Width + Scale96ToForm(AEspaco));
    end;
end;

procedure TTelaModelo.DimensionarImagem(AImagem: TImage; AWidth, AHeight: integer);
begin
  AImagem.AutoSize := False;
  AImagem.Stretch := True;
  AImagem.Proportional := True;
  AImagem.Center := True;
  AImagem.Width := Scale96ToForm(AWidth);
  AImagem.Height := Scale96ToForm(AHeight);
end;

procedure TTelaModelo.DicaDoTema;
begin
  if Janela <> nil then
    imTheme.Hint := Janela.DicaTema(FTheme);
end;

procedure TTelaModelo.EnvolverImagem(AAnel, AAlvo: TImage);
begin
  AAnel.Left := AAlvo.Left + (AAlvo.Width - AAnel.Width) div 2;
  AAnel.Top := AAlvo.Top + (AAlvo.Height - AAnel.Height) div 2;
end;

function TTelaModelo.Janela: IJanelaModelo;
var
  vForm: TCustomForm;
begin
  Result := nil;
  // a pagina fica num TPage do TNotebook da janela
  vForm := GetParentForm(Self);
  if vForm <> nil then
    Supports(vForm, IJanelaModelo, Result);
end;

procedure TTelaModelo.SobreporRotulo(ARotulo: TLabel; AImagem: TImage);
begin
  ARotulo.Anchors := [];
  ARotulo.AutoSize := False;
  ARotulo.BorderSpacing.Around := 0;
  ARotulo.AnchorSideLeft.Control := AImagem;
  ARotulo.AnchorSideLeft.Side := asrLeft;
  ARotulo.AnchorSideTop.Control := AImagem;
  ARotulo.AnchorSideTop.Side := asrTop;
  ARotulo.AnchorSideRight.Control := AImagem;
  ARotulo.AnchorSideRight.Side := asrRight;
  ARotulo.AnchorSideBottom.Control := AImagem;
  ARotulo.AnchorSideBottom.Side := asrBottom;
  ARotulo.Anchors := [akLeft, akTop, akRight, akBottom];
  ARotulo.Alignment := taCenter;
  ARotulo.Layout := tlCenter;
end;

procedure TTelaModelo.AoMostrar;
begin
end;

procedure TTelaModelo.AtualizarTextos;
begin
  DicaDoTema;
  if Janela <> nil then
    lVersion.Caption := Janela.TextoVersao;
end;

procedure TTelaModelo.SetIDE(AValue: integer);
begin
  FIDE := AValue;
end;

procedure TTelaModelo.SetLanguage(AValue: TLanguages);
begin
  FLanguage := AValue;
end;

procedure TTelaModelo.SetTheme(AValue: TThemes);
var
  vInt: integer;
begin
  FTheme := AValue;
  FreeAndNil(FFundoPronto);

  GetResourceImage(Themes[AValue].Background, imFundo);
  GetResourceImage(Themes[AValue].Button, imNext);
  GetResourceImage(Themes[AValue].Button, imBack);
  GetResourceImage(Themes[AValue].Theme, imTheme);
  // a faixa do banner acompanha o tema: o logo tem fundo transparente
  Panel1.Color := Themes[AValue].CorBanner;

  for vInt := 0 to Pred(ComponentCount) do
    if (Components[vInt] is TLabel) and (TLabel(Components[vInt]).Tag >= 0) then
      TLabel(Components[vInt]).Font.Color := Themes[AValue].FontColor
    else if Components[vInt] is TCustomLabeledEdit then
      // o rotulo do TLabeledEdit pertence ao campo, nao a tela
      TCustomLabeledEdit(Components[vInt]).EditLabel.Font.Color :=
        Themes[AValue].FontColor;
  DicaDoTema;
end;

function TTelaModelo.ValidatePageNext: boolean;
begin
  Result := True;
end;

function TTelaModelo.ValidatePagePrior: boolean;
begin
  Result := True;
end;

end.
