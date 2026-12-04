program catalogo;

{$mode ObjFPC}{$H+}

// Catalogo de pacotes sem GUI.
//   catalogo --testes                          autoteste com uma arvore sintetica
//   catalogo <raiz do RAL> [delphi|lazarus] [pacote ...]
//                                              plano de instalacao da arvore

uses
  Classes, SysUtils, RALInst.Catalogo, RALInst.Compatibilidade, RALInst.Heranca,
  RALInst.IDE, RALInst.Motores;

type

  { TOrigemMemoria }

  // origem sem disco: prova que o catalogo so fala com a TOrigemArquivos, que
  // e o que a origem do GitHub (F8) precisa
  TOrigemMemoria = class(TOrigemArquivos)
  private
    FCaminhos: TStringList;
    FConteudos: TStringList;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Gravar(const ACaminho, ATexto: string);
    /// Another source with the same files (the catalog owns and frees its own)
    function Clonar: TOrigemMemoria;
    function Descricao: string; override;
    procedure Listar(const APasta: string; ALista: TStrings); override;
    function Existe(const ACaminho: string): boolean; override;
    function Ler(const ACaminho: string): string; override;
    function Localizar(const ACaminho: string): string; override;
  end;

var
  GFalhas: integer = 0;

constructor TOrigemMemoria.Create;
begin
  inherited Create;
  FCaminhos := TStringList.Create;
  FConteudos := TStringList.Create;
end;

destructor TOrigemMemoria.Destroy;
begin
  FCaminhos.Free;
  FConteudos.Free;
  inherited Destroy;
end;

procedure TOrigemMemoria.Gravar(const ACaminho, ATexto: string);
begin
  FCaminhos.Add(ACaminho);
  FConteudos.Add(ATexto);
end;

function TOrigemMemoria.Clonar: TOrigemMemoria;
var
  vInt: integer;
begin
  Result := TOrigemMemoria.Create;
  for vInt := 0 to Pred(FCaminhos.Count) do
    Result.Gravar(FCaminhos[vInt], FConteudos[vInt]);
end;

function TOrigemMemoria.Descricao: string;
begin
  Result := 'memoria';
end;

procedure TOrigemMemoria.Listar(const APasta: string; ALista: TStrings);
var
  vInt: integer;
begin
  for vInt := 0 to Pred(FCaminhos.Count) do
    if Copy(FCaminhos[vInt], 1, Length(APasta) + 1) = APasta + '/' then
      ALista.Add(FCaminhos[vInt]);
end;

function TOrigemMemoria.Existe(const ACaminho: string): boolean;
begin
  Result := FCaminhos.IndexOf(ACaminho) >= 0;
end;

function TOrigemMemoria.Ler(const ACaminho: string): string;
begin
  if not Existe(ACaminho) then
    raise Exception.Create('nao existe: ' + ACaminho);
  Result := FConteudos[FCaminhos.IndexOf(ACaminho)];
end;

function TOrigemMemoria.Localizar(const ACaminho: string): string;
begin
  Result := 'mem://' + ACaminho;
end;

procedure Conferir(ACondicao: boolean; const ADescricao: string);
begin
  if ACondicao then
    WriteLn('  ok    ', ADescricao)
  else
  begin
    WriteLn('  FALHA ', ADescricao);
    Inc(GFalhas);
  end;
end;

function Dpk(const ANome, ARequires, AContains: string; ARunOnly: boolean = False): string;
begin
  Result := 'package ' + ANome + ';' + LineEnding +
            '{$R *.res}' + LineEnding +
            '{$DESCRIPTION ''Pacote ' + ANome + '''}' + LineEnding;
  if ARunOnly then
    Result := Result + '{$RUNONLY}' + LineEnding;
  Result := Result + '// comentario com requires falso;' + LineEnding;
  if ARequires <> '' then
    Result := Result + 'requires' + LineEnding + '  ' + ARequires + ';' + LineEnding;
  if AContains <> '' then
    Result := Result + 'contains' + LineEnding + '  ' + AContains + ';' + LineEnding;
  Result := Result + 'end.';
end;

function Lpk(const ANome, ATipo: string; ARequires: array of string;
  AArquivos: array of string): string;
var
  vInt: integer;
begin
  Result := '<?xml version="1.0" encoding="UTF-8"?><CONFIG><Package Version="5">' +
            '<Name Value="' + ANome + '"/>';
  if ATipo <> '' then
    Result := Result + '<Type Value="' + ATipo + '"/>';
  Result := Result + '<RequiredPkgs Count="' + IntToStr(Length(ARequires)) + '">';
  for vInt := 0 to High(ARequires) do
    Result := Result + '<Item' + IntToStr(vInt + 1) + '><PackageName Value="' + ARequires[vInt] +
              '"/><MinVersion Major="1" Minor="2" Valid="True"/></Item' + IntToStr(vInt + 1) + '>';
  Result := Result + '</RequiredPkgs>';
  if Length(AArquivos) > 0 then
  begin
    Result := Result + '<Files Count="' + IntToStr(Length(AArquivos)) + '">';
    for vInt := 0 to High(AArquivos) do
      Result := Result + '<Item' + IntToStr(vInt + 1) + '><Filename Value="' + AArquivos[vInt] +
                '"/><UnitName Value="x"/></Item' + IntToStr(vInt + 1) + '>';
    Result := Result + '</Files>';
  end;
  Result := Result + '</Package></CONFIG>';
end;

function Lpk(const ANome, ATipo: string; ARequires: array of string): string;
begin
  Result := Lpk(ANome, ATipo, ARequires, []);
end;

function Posicao(ACat: TCatalogo; ATipo: TTipoPacote; const ANome: string): integer;
var
  vPacote: TPacote;
begin
  vPacote := ACat.Buscar(ATipo, ANome);
  if vPacote = nil then
    Result := -99
  else
    Result := vPacote.Ordem;
end;

procedure MontarArvore(const ARaizDisco: string; AMemoria: TOrigemMemoria);

  procedure Gravar(const ACaminho, ATexto: string);
  var
    vLista: TStringList;
    vArquivo: string;
  begin
    AMemoria.Gravar(ACaminho, ATexto);
    vArquivo := ARaizDisco + SetDirSeparators(ACaminho);
    ForceDirectories(ExtractFilePath(vArquivo));
    vLista := TStringList.Create;
    try
      vLista.Text := ATexto;
      vLista.SaveToFile(vArquivo);
    finally
      vLista.Free;
    end;
  end;

begin
  Gravar('.gitmodules', '[submodule "src/others/SUB"]' + LineEnding +
                        #9'url = https://github.com/exemplo/sub' + LineEnding +
                        #9'path = src/others/SUB' + LineEnding);
  Gravar('src/base/Base.pas', 'unit Base; interface implementation end.');
  Gravar('pkg/Delphi/Base.dpk',
         Dpk('Base', 'rtl, dbrtl', 'Base in ''..\..\src\base\Base.pas''', True));
  Gravar('pkg/Delphi/BaseDsgn.dpk', Dpk('BaseDsgn', 'designide,' + LineEnding + '  Base', ''));
  // o pacote "novo": em subpasta, com nome que ordenaria antes dos outros; uma
  // unidade mora num submodulo (nao baixado), outra simplesmente falta
  Gravar('pkg/Delphi/Engine/AANovo.dpk',
         Dpk('AANovo', 'BaseDsgn', 'Sub in ''..\..\..\src\others\SUB\Sub.pas'',' + LineEnding +
                                   '  Falta in ''..\..\..\src\engine\Falta.pas'''));
  Gravar('pkg/Delphi/Engine/AANovo.dproj',
         '<Project><PropertyGroup><DCC_UsePackage>rtl;IndyCore;IndySystem160;Base;$(DCC_UsePackage)</DCC_UsePackage></PropertyGroup>' +
         '<PropertyGroup><DCC_UsePackage>IndyCore160;BaseDsgn</DCC_UsePackage></PropertyGroup>' +
         '<ProjectExtensions><BorlandProject><Platforms><Platform value="Win32">True</Platform>' +
         '<Platform value="Win64">False</Platform><Platform value="Android">True</Platform>' +
         '</Platforms></BorlandProject></ProjectExtensions></Project>');
  Gravar('pkg/Delphi/Engine/__history/AANovo.dpk', Dpk('Fantasma', 'Base', ''));
  Gravar('pkg/Delphi/Ciclo/CicloA.dpk', Dpk('CicloA', 'CicloB', ''));
  Gravar('pkg/Delphi/Ciclo/CicloB.dpk', Dpk('CicloB', 'CicloA', ''));
  Gravar('pkg/Delphi/Quebrado.dpk', 'isto nao e um pacote');

  Gravar('pkg/Lazarus/base.lpk', Lpk('Base', '', ['FCL']));
  Gravar('pkg/Lazarus/basedsgn.lpk', Lpk('basedsgn', 'DesignTime', ['base', 'IDEIntf']));
  Gravar('pkg/Lazarus/Engine/indyx.lpk', Lpk('IndyX', 'RunAndDesignTime', ['indylaz', 'Base']));
  Gravar('pkg/Lazarus/Engine/sorun.lpk', Lpk('sorun', 'RunTimeOnly', ['Base']));
  // o par que divide unidade: o .lpk lista o submodulo, o .dpk nao (RALBSONStorage)
  Gravar('src/utils/Irmao.pas', 'unit Irmao; interface implementation end.');
  Gravar('pkg/Delphi/Database/IrmaoD.dpk',
         Dpk('IrmaoD', 'Base', 'Irmao in ''..\..\..\src\utils\Irmao.pas'''));
  Gravar('pkg/Lazarus/Database/irmaol.lpk', Lpk('irmaol', 'RunAndDesignTime', ['Base'],
         ['..\..\..\src\others\SUB\Sub.pas', '..\..\..\src\utils\Irmao.pas']));
end;

procedure Verificar(AOrigem: TOrigemArquivos);
var
  vCat: TCatalogo;
  vLista: TList;
  vNomes: TStringList;
  vPacote: TPacote;
begin
  vCat := TCatalogo.Create;
  vLista := TList.Create;
  vNomes := TStringList.Create;
  try
    Conferir(vCat.Carregar(AOrigem), 'carrega a arvore de ' + AOrigem.Descricao);

    WriteLn('Delphi');
    Conferir(vCat.Buscar(tpDelphi, 'Fantasma') = nil, '__history e ignorado');
    Conferir(vCat.Buscar(tpDelphi, 'aanovo') <> nil, 'pacote novo em subpasta entra sem manifesto (nome sem caixa)');
    Conferir(Posicao(vCat, tpDelphi, 'Base') < Posicao(vCat, tpDelphi, 'BaseDsgn'), 'Base antes de BaseDsgn');
    Conferir(Posicao(vCat, tpDelphi, 'BaseDsgn') < Posicao(vCat, tpDelphi, 'AANovo'), 'AANovo depois de BaseDsgn, apesar do nome');
    Conferir((Posicao(vCat, tpDelphi, 'CicloA') = -1) and (Posicao(vCat, tpDelphi, 'CicloB') = -1), 'ciclo fica sem ordem');
    Conferir(Pos('circular', vCat.Erros.Text) > 0, 'ciclo vira erro');
    Conferir(Pos('Quebrado.dpk', vCat.Erros.Text) > 0, 'pacote ilegivel vira erro, sem derrubar o resto');
    Conferir(vCat.Submodulos.Values['src/others/SUB'] = 'https://github.com/exemplo/sub', '.gitmodules lido (url antes de path)');

    vPacote := vCat.Buscar(tpDelphi, 'Base');
    Conferir(vPacote.Uso = upRuntime, '{$RUNONLY} -> runtime');
    Conferir(not vPacote.Instalavel, 'runtime so e compilado');
    Conferir(vPacote.Descricao = 'Pacote Base', 'DESCRIPTION lido');
    Conferir(vPacote.Externos.CommaText = 'rtl,dbrtl', 'externos: rtl, dbrtl');
    Conferir(vPacote.Unidades.CommaText = 'src/base/Base.pas', 'unidade relativa a raiz, com /: ' + vPacote.Unidades.CommaText);
    Conferir(vPacote.FontesAusentes.Count = 0, 'fonte presente nao e ausente');

    vPacote := vCat.Buscar(tpDelphi, 'BaseDsgn');
    Conferir(vPacote.Requires.Count = 2, 'requires em varias linhas, comentario com "requires" ignorado');
    Conferir(vPacote.Instalavel, 'sem RUNONLY e instalavel');

    vPacote := vCat.Buscar(tpDelphi, 'AANovo');
    Conferir(vPacote.Grupo = 'Engine', 'grupo pela subpasta');
    Conferir(vPacote.ArquivoRelativo = 'pkg/Delphi/Engine/AANovo.dpk', 'arquivo relativo');
    Conferir(vPacote.Submodulos.CommaText = 'src/others/SUB', 'unidade em submodulo aponta o submodulo');
    Conferir(vPacote.SubmodulosAusentes.CommaText = 'src/others/SUB', 'submodulo nao presente na origem');
    Conferir(vPacote.FontesAusentes.CommaText = 'src/engine/Falta.pas',
             'so a unidade fora de submodulo e fonte ausente: ' + vPacote.FontesAusentes.CommaText);
    Conferir(vPacote.Implicitos.CommaText = 'IndyCore,IndySystem',
             'implicitos do .dproj sem sufixo, sem repetir e sem pacote do catalogo: ' + vPacote.Implicitos.CommaText);
    Conferir(vPacote.PlataformasDproj.CommaText = 'win32,android',
             'plataformas habilitadas no .dproj (Win64 False fica fora): ' + vPacote.PlataformasDproj.CommaText);
    Conferir(vCat.Buscar(tpDelphi, 'Base').PlataformasDproj.Count = 0, 'sem .dproj, lista vazia');

    vNomes.CommaText := 'AANovo,Inexistente';
    vCat.Fechamento(tpDelphi, vNomes, vLista, vNomes);
    Conferir((vLista.Count = 3) and (TPacote(vLista[0]).Nome = 'Base') and
             (TPacote(vLista[2]).Nome = 'AANovo'), 'fechamento de AANovo traz Base e BaseDsgn, em ordem');
    Conferir(vNomes.IndexOf('Inexistente') >= 0, 'pedido desconhecido e reportado');

    WriteLn('Lazarus');
    Conferir(Posicao(vCat, tpLazarus, 'Base') < Posicao(vCat, tpLazarus, 'basedsgn'), 'Base antes de basedsgn (caixa diferente)');
    Conferir(vCat.Buscar(tpLazarus, 'Base').Uso = upRuntime, 'Type ausente -> runtime (padrao do Lazarus)');
    Conferir(vCat.Buscar(tpLazarus, 'basedsgn').Uso = upDesign, 'DesignTime -> design');
    Conferir(vCat.Buscar(tpLazarus, 'sorun').LazRuntimeOnly, 'RunTimeOnly marcado');
    Conferir(vCat.Buscar(tpLazarus, 'IndyX').Externos.CommaText = 'indylaz', 'indylaz e externo');
    Conferir(vCat.Buscar(tpLazarus, 'IndyX').VersoesMinimas.Values['indylaz'] = '1.2', 'versao minima lida');
    Conferir(vCat.Buscar(tpLazarus, 'IndyX').Grupo = 'Engine', 'grupo Lazarus');
    Conferir(vCat.Buscar(tpLazarus, 'irmaol').Submodulos.CommaText = 'src/others/SUB',
             '.lpk lista o submodulo');
    Conferir(vCat.Buscar(tpDelphi, 'IrmaoD').Submodulos.CommaText = 'src/others/SUB',
             '.dpk herda o submodulo do .lpk que divide unidade com ele');
    Conferir(vCat.Buscar(tpDelphi, 'IrmaoD').SubmodulosAusentes.CommaText = 'src/others/SUB',
             'submodulo herdado e nao baixado conta como ausente');
    Conferir(vCat.Buscar(tpDelphi, 'Base').Submodulos.Count = 0,
             'quem nao divide unidade nao herda');

    WriteLn;
    WriteLn(vCat.Plano(tpDelphi));
  finally
    vNomes.Free;
    vLista.Free;
    // a origem pertence ao catalogo
    vCat.Free;
  end;
end;

// F21 (o que a F13 deixou): uma arvore com o desenho da 2.0 ao lado da 1.x —
// pastas por categoria, runtime e design separados, so o nucleo na raiz — e o
// conjunto funcional da F14 sobre ela
procedure Testes20;
var
  vMem: TOrigemMemoria;
  vCat: TCatalogo;
  vLista: TList;
  vOk, vMotivos, vNomes, vHerdeiros: TStringList;
  vInt: integer;
  vPacote: TPacote;
begin
  WriteLn('== arvore 2.0 (em memoria)');
  vMem := TOrigemMemoria.Create;
  vMem.Gravar('src/core/RALConsts.pas', 'unit RALConsts; interface const RALVERSION = ' +
              '''2.0.0''; implementation end.');
  vMem.Gravar('src/core/RALServer.pas', 'unit RALServer; interface implementation end.');
  vMem.Gravar('src/design/RALRegister.pas', 'unit RALRegister; interface implementation end.');
  vMem.Gravar('src/engine/indy/RALIndyServer.pas', 'unit RALIndyServer; interface implementation end.');
  vMem.Gravar('src/storage/RALStorageJSON.pas', 'unit RALStorageJSON; interface implementation end.');
  vMem.Gravar('src/plugins/RALAuthBasic.pas', 'unit RALAuthBasic; interface implementation end.');
  vMem.Gravar('src/database/RALDBFireDAC.pas', 'unit RALDBFireDAC; interface implementation end.');
  vMem.Gravar('src/design/RALDBFireDACReg.pas', 'unit RALDBFireDACReg; interface implementation end.');
  vMem.Gravar('src/design/RALWizard.pas', 'unit RALWizard; interface implementation end.');
  vMem.Gravar('pkg/Delphi/PascalRAL.dpk', Dpk('PascalRAL', 'rtl',
    '  RALServer in ''..\..\src\core\RALServer.pas'''));
  vMem.Gravar('pkg/Delphi/PascalRALDsgn.dpk', '{$DESIGNONLY}' + LineEnding +
    Dpk('PascalRALDsgn', 'designide,' + LineEnding + '  PascalRAL',
        '  RALRegister in ''..\..\src\design\RALRegister.pas'''));
  vMem.Gravar('pkg/Delphi/Engine/IndyRAL.dpk', Dpk('IndyRAL', 'PascalRAL',
    '  RALIndyServer in ''..\..\..\src\engine\indy\RALIndyServer.pas'''));
  vMem.Gravar('pkg/Delphi/Storage/RALStoragePackage.dpk', Dpk('RALStoragePackage',
    'PascalRAL', '  RALStorageJSON in ''..\..\..\src\storage\RALStorageJSON.pas'''));
  vMem.Gravar('pkg/Delphi/Plugins/RALPluginAuthPackage.dpk', Dpk('RALPluginAuthPackage',
    'PascalRAL', '  RALAuthBasic in ''..\..\..\src\plugins\RALAuthBasic.pas'''));
  vMem.Gravar('pkg/Delphi/Database/RALDBFireDACPackage.dpk', Dpk('RALDBFireDACPackage',
    'PascalRAL', '  RALDBFireDAC in ''..\..\..\src\database\RALDBFireDAC.pas'''));
  vMem.Gravar('pkg/Delphi/Database/RALDBFireDACDsgn.dpk', '{$DESIGNONLY}' + LineEnding +
    Dpk('RALDBFireDACDsgn', 'designide,' + LineEnding + '  RALDBFireDACPackage',
        '  RALDBFireDACReg in ''..\..\..\src\design\RALDBFireDACReg.pas'''));
  vMem.Gravar('pkg/Delphi/Wizard/RALWizardDsgn.dpk', '{$DESIGNONLY}' + LineEnding +
    Dpk('RALWizardDsgn', 'designide,' + LineEnding + '  PascalRALDsgn',
        '  RALWizard in ''..\..\..\src\design\RALWizard.pas'''));
  vCat := TCatalogo.Create;
  vLista := TList.Create;
  vOk := TStringList.Create;
  vMotivos := TStringList.Create;
  vNomes := TStringList.Create;
  vHerdeiros := TStringList.Create;
  try
    Conferir(vCat.Carregar(vMem), 'carrega a arvore 2.0');
    Conferir(not vCat.PorVersao and (vCat.PastaVersao = ''),
             'pkg/Delphi sem pastas D<versao>: le tudo, como antes');
    Conferir(VersaoRALDaOrigem(vCat.Origem) = '2.0.0', 'RALVERSION em src/core: 2.0.0');
    Conferir(vCat.Buscar(tpDelphi, 'IndyRAL').Grupo = 'Engine', 'motor na pasta Engine');
    Conferir(vCat.Buscar(tpDelphi, 'RALStoragePackage').Grupo = 'Storage', 'categoria Storage');
    Conferir(vCat.Buscar(tpDelphi, 'RALPluginAuthPackage').Grupo = 'Plugins',
             'categoria Plugins');
    Conferir(vCat.Buscar(tpDelphi, 'RALWizardDsgn').Grupo = 'Wizard',
             'o assistente saiu da raiz (Wizard)');
    Conferir(vCat.Buscar(tpDelphi, 'PascalRALDsgn').Uso = upDesign, '{$DESIGNONLY} -> design');
    Conferir(vCat.Buscar(tpDelphi, 'IndyRAL').Internos.CommaText = 'PascalRAL',
             'o motor exige o PascalRAL, nao o PascalRALDsgn');
    Conferir(Posicao(vCat, tpDelphi, 'PascalRAL') < Posicao(vCat, tpDelphi, 'IndyRAL'),
             'PascalRAL antes do motor');
    Conferir(Posicao(vCat, tpDelphi, 'PascalRALDsgn') < Posicao(vCat, tpDelphi,
             'RALWizardDsgn'), 'PascalRALDsgn antes do assistente');
    Conferir(Posicao(vCat, tpDelphi, 'RALDBFireDACPackage') <
             Posicao(vCat, tpDelphi, 'RALDBFireDACDsgn'), 'runtime antes do design');
    // so o nucleo na raiz: e o que a rodada pede quando nada foi pedido
    vCat.Listar(tpDelphi, vLista);
    for vInt := 0 to Pred(vLista.Count) do
      if TPacote(vLista[vInt]).Grupo = '' then
        vNomes.Add(TPacote(vLista[vInt]).Nome);
    Conferir(vNomes.CommaText = 'PascalRAL,PascalRALDsgn', 'raiz = obrigatorios: ' +
             vNomes.CommaText);

    // F13: um RALDBFireDACLink da 1.x vira o par da 2.0
    vNomes.Clear;
    vNomes.Add('RALDBFireDACLink');
    IncluirHerdeiros('', vNomes, vCat, tpDelphi, vHerdeiros);
    Conferir((vHerdeiros.IndexOf('RALDBFireDACPackage') >= 0) and
             (vHerdeiros.IndexOf('RALDBFireDACDsgn') >= 0),
             'heranca 1.x -> 2.0: ' + vHerdeiros.CommaText);

    // F14: o conjunto funcional

    vNomes.Clear;
    vNomes.CommaText := 'PascalRALDsgn,IndyRAL';
    vCat.Fechamento(tpDelphi, vNomes, vLista);
    vPacote := vCat.Buscar(tpDelphi, 'IndyRAL');
    Conferir(EhMotor(vPacote), 'IndyRAL e motor');
    vOk.CommaText := 'PascalRAL,PascalRALDsgn';
    vMotivos.Values['IndyRAL'] := 'E2003 x';
    Conferir(Pos('nenhum motor', FaltaConjunto(vLista, vOk, vMotivos, True)) > 0,
             'sem motor que compilou: nao fecha (' + FaltaConjunto(vLista, vOk, vMotivos,
             True) + ')');
    vOk.CommaText := 'PascalRAL,IndyRAL';
    Conferir(Pos('PascalRALDsgn', FaltaConjunto(vLista, vOk, vMotivos, True)) > 0,
             'com a IDE, o design e obrigatorio');
    Conferir(FaltaConjunto(vLista, vOk, vMotivos, False) = '',
             'so runtime: nucleo e motor bastam');
    vOk.CommaText := 'PascalRALDsgn,IndyRAL';
    Conferir(Pos('PascalRAL ', FaltaConjunto(vLista, vOk, vMotivos, False) + ' ') > 0,
             'sem o nucleo nunca fecha');
    Conferir(Pos('IndyRAL', DescreverConjunto(vLista, True)) > 0,
             'o plano diz: ' + DescreverConjunto(vLista, True));
  finally
    vHerdeiros.Free;
    vNomes.Free;
    vMotivos.Free;
    vOk.Free;
    vLista.Free;
    vCat.Free;
  end;
end;

// F22: a 2.0 com uma pasta por Delphi; cada IDE le a sua
procedure TestesPorVersao;
var
  vMem: TOrigemMemoria;
  vCat, vXE2, vD120: TCatalogo;
  vIDE: TIDEInstance;
  vCompat: TCompatibilidade;

  procedure Pasta(const APasta, ASufixo: string; AComXSocket: boolean);
  var
    vSufixo: string;
  begin
    vSufixo := '{$LIBSUFFIX ''' + ASufixo + '''}' + LineEnding;
    vMem.Gravar('pkg/Delphi/' + APasta + '/PascalRAL.dpk', vSufixo +
      Dpk('PascalRAL', 'rtl', '  RALServer in ''..\..\..\src\core\RALServer.pas''', True));
    vMem.Gravar('pkg/Delphi/' + APasta + '/PascalRALDsgn.dpk', '{$DESIGNONLY}' + vSufixo +
      Dpk('PascalRALDsgn', 'designide, PascalRAL',
          '  RALRegister in ''..\..\..\src\design\RALRegister.pas'''));
    vMem.Gravar('pkg/Delphi/' + APasta + '/Engine/IndyRAL.dpk', vSufixo +
      Dpk('IndyRAL', 'PascalRAL, IndySystem, IndyCore',
          '  RALIndyServer in ''..\..\..\..\src\engine\indy\RALIndyServer.pas'''));
    if AComXSocket then
      vMem.Gravar('pkg/Delphi/' + APasta + '/Engine/XSocketRAL.dpk', vSufixo +
        Dpk('XSocketRAL', 'PascalRAL',
            '  RALXSocketServer in ''..\..\..\..\src\engine\xsocket\RALXSocketServer.pas'''));
  end;

begin
  WriteLn('== arvore 2.0 com uma pasta por Delphi (F22)');
  vMem := TOrigemMemoria.Create;
  vMem.Gravar('src/core/RALServer.pas', 'unit RALServer;');
  vMem.Gravar('src/design/RALRegister.pas', 'unit RALRegister;');
  vMem.Gravar('src/engine/indy/RALIndyServer.pas', 'unit RALIndyServer;');
  vMem.Gravar('src/engine/xsocket/RALXSocketServer.pas', 'unit RALXSocketServer;');
  Pasta('DXE2', '160', False);
  Pasta('D120', '290', True);
  Pasta('D130', '370', True);
  // pasta trocada: um .dpk do 13 na pasta do 12
  vMem.Gravar('pkg/Delphi/D120/Engine/TrocadoRAL.dpk', '{$LIBSUFFIX ''370''}' + LineEnding +
    Dpk('TrocadoRAL', 'PascalRAL', ''));
  vCat := TCatalogo.Create;
  vIDE := TIDEInstance.Create(tiDelphi);
  vCompat := TCompatibilidade.Create(vCat, nil, nil);
  try
    Conferir(vCat.Carregar(vMem.Clonar), 'carrega');
    Conferir(vCat.PorVersao and (vCat.PastasVersao.CommaText = 'D120,D130,DXE2'),
             'acha as pastas: ' + vCat.PastasVersao.CommaText);
    Conferir(vCat.PastaVersao = 'D130', 'sem pedido le a do mais novo: ' + vCat.PastaVersao);
    Conferir(vCat.Count = 4, 'so os pacotes de uma pasta: ' + IntToStr(vCat.Count));
    Conferir(vCat.Buscar(tpDelphi, 'IndyRAL').Grupo = 'Engine',
             'o grupo conta da pasta da versao: ' + vCat.Buscar(tpDelphi, 'IndyRAL').Grupo);
    Conferir(vCat.Buscar(tpDelphi, 'IndyRAL').Internos.CommaText = 'PascalRAL',
             'requires da pasta: o Indy e externo');
    Conferir(vCat.Buscar(tpDelphi, 'IndyRAL').FontesAusentes.Count = 0,
             'contains resolvido a partir da pasta da versao');

    vIDE.Nome := 'Delphi XE2';
    vIDE.BDSVersao := '9.0';
    vIDE.SufixoPacote := '160';
    Conferir(PastaPacotesDaIDE(vIDE) = 'DXE2', 'XE2 -> DXE2');
    vXE2 := vCat.ParaIDE(vIDE);
    Conferir((vXE2 <> vCat) and (vXE2.PastaVersao = 'DXE2'), 'o XE2 le pkg/Delphi/DXE2');
    Conferir(vXE2.Buscar(tpDelphi, 'IndyRAL').LibSuffix = '160', 'IndyRAL do XE2: sufixo 160');
    Conferir(Pos('pkg/Delphi/DXE2/', vXE2.Buscar(tpDelphi, 'PascalRAL').ArquivoRelativo) = 1,
             'o .dpk e o da pasta dele');
    Conferir(vXE2.Buscar(tpDelphi, 'XSocketRAL') = nil, 'o DXE2 nao tem XSocketRAL');
    Conferir(vXE2.Origem = vCat.Origem, 'le a mesma origem');
    Conferir(vXE2.ParaIDE(vIDE) = vXE2, 'pedido de novo: o mesmo');
    Conferir(Pos('não existe para o Delphi XE2',
                 vCompat.Motivo(vCat.Buscar(tpDelphi, 'XSocketRAL'), vIDE)) > 0,
             'motivo: ' + vCompat.Motivo(vCat.Buscar(tpDelphi, 'XSocketRAL'), vIDE));
    Conferir(vCompat.MotivoVersao(vIDE) = '', 'o XE2 tem pasta: a versao serve');

    vIDE.Nome := 'Delphi 12 Athens';
    vIDE.BDSVersao := '23.0';
    vIDE.SufixoPacote := '290';
    vD120 := vCat.ParaIDE(vIDE);
    Conferir(vD120.PastaVersao = 'D120', 'o 12 le pkg/Delphi/D120');
    Conferir((vD120.Buscar(tpDelphi, 'TrocadoRAL') = nil) and (vD120.Erros.Count = 1),
             'sufixo 370 na pasta do 12: recusado (' + Trim(vD120.Erros.Text) + ')');
    Conferir(vXE2.ParaIDE(vIDE) = vD120, 'o catalogo de outra IDE pergunta ao da arvore');

    vIDE.Nome := 'Delphi 13 Florence';
    vIDE.BDSVersao := '37.0';
    vIDE.SufixoPacote := '370';
    Conferir(vCat.ParaIDE(vIDE) = vCat, 'o 13 le a do catalogo da arvore (D130)');

    vIDE.Nome := 'Delphi 2009';
    vIDE.BDSVersao := '6.0';
    vIDE.SufixoPacote := '120';
    Conferir(vCat.ParaIDE(vIDE).Count = 0, 'o 2009 nao tem pasta: nenhum pacote');
    Conferir(Pos('falta a pasta pkg/Delphi/D2009', vCompat.MotivoVersao(vIDE)) > 0,
             'e a versao nao serve: ' + vCompat.MotivoVersao(vIDE));

    // pedido explicito
    vCat.VersaoDelphi := 'D120';
    vCat.Carregar(vMem.Clonar);
    Conferir(vCat.PastaVersao = 'D120', 'VersaoDelphi=D120 le a D120');
    vCat.VersaoDelphi := 'D110';
    vCat.Carregar(vMem.Clonar);
    Conferir((vCat.PastaVersao = 'D130') and (vCat.Erros.Count = 1),
             'pasta pedida que nao existe: a do mais novo, com o erro: ' + vCat.PastaVersao + ' ' + vCat.Erros.Text);
  finally
    vCompat.Free;
    vIDE.Free;
    vCat.Free;
    vMem.Free;
  end;
end;

procedure Testes;
var
  vRaiz: string;
  vMemoria: TOrigemMemoria;
begin
  vRaiz := IncludeTrailingPathDelimiter(GetTempDir(False)) + 'ralinst_catalogo_' +
           IntToStr(GetTickCount64) + PathDelim;
  vMemoria := TOrigemMemoria.Create;
  MontarArvore(vRaiz, vMemoria);

  WriteLn('== origem em disco: ', vRaiz);
  Verificar(TOrigemLocal.Create(vRaiz));
  WriteLn('== origem em memoria');
  Verificar(vMemoria);
  Testes20;
  TestesPorVersao;

  if GFalhas = 0 then
    WriteLn('todos os testes passaram')
  else
    WriteLn(GFalhas, ' teste(s) falharam');
end;

var
  vCat: TCatalogo;
  vNomes: TStringList;
  vTipo: TTipoPacote;
  vInt: integer;
begin
  if (ParamCount = 0) or (ParamStr(1) = '--testes') then
  begin
    Testes;
    Halt(Ord(GFalhas > 0));
  end;

  vCat := TCatalogo.Create;
  vNomes := TStringList.Create;
  try
    if not vCat.Carregar(ParamStr(1)) then
    begin
      WriteLn('nenhum pacote em ', ParamStr(1));
      Halt(1);
    end;

    vTipo := tpDelphi;
    if (ParamCount >= 2) and SameText(ParamStr(2), 'lazarus') then
      vTipo := tpLazarus;
    for vInt := 3 to ParamCount do
      vNomes.Add(ParamStr(vInt));

    if vNomes.Count = 0 then
      WriteLn(vCat.Plano(vTipo))
    else
      WriteLn(vCat.Plano(vTipo, vNomes));
  finally
    vNomes.Free;
    vCat.Free;
  end;
end.
